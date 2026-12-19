pragma Ada_2022;
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces;
with CuBit.Interface_Declarations;
with Interface_Catalog;
with Activation_Table;

procedure Interface_Catalog_Tests is
   package ID renames CuBit.Interface_Declarations;
   package IC renames Interface_Catalog;
   package ATbl renames Activation_Table;

   use type ID.Activation_Kind;
   use type ID.Purity_Class;
   use type ID.Decode_Result;
   use type ID.Table;
   use type IC.Register_Status;
   use type IC.Default_Status;
   use type IC.Resolve_Status;
   use type IC.Bind_Outcome;
   use type IC.Graph_Status;
   use type ATbl.Slot_State;
   use type ATbl.Bind_Action;
   use type ATbl.Tick_Action;
   use type ATbl.Process_Word;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Name : String; Cond : Boolean) is
   begin
      if Cond then
         Passed := Passed + 1;
         Ada.Text_IO.Put_Line ("  [PASS] " & Name);
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("  [FAIL] " & Name);
      end if;
   end Check;

   function Make_Offer
     (Contract : String;
      Act      : ID.Activation_Kind;
      Pur      : ID.Purity_Class;
      Idle     : Natural := 60;
      RAM_MB   : Natural := 32;
      Clients  : Natural := 8) return ID.Offer
   is
   begin
      return
        (Contract       => ID.From_String (Contract),
         Activation     => Act,
         Purity         => Pur,
         Idle_Seconds   => Idle,
         RAM_Ceiling_MB => RAM_MB,
         Max_Clients    => Clients);
   end Make_Offer;

   function Make_Need
     (Contract : String;
      Binding  : String;
      Optional : Boolean := True) return ID.Need
   is
   begin
      return
        (Contract => ID.From_String (Contract),
         Binding  => ID.From_String (Binding),
         Optional => Optional);
   end Make_Need;

   --  1. Wire codec round-trip & malformed rejection tests.
   procedure Test_Wire_Codec is
      T_In   : ID.Table := (others => <>);
      T_Out  : ID.Table;
      Buf    : ID.Bytes (1 .. ID.Maximum_Table_Bytes);
      Len    : ID.Table_Length;
      Outc   : ID.Decode_Result;
   begin
      T_In.Offer_Total := 2;
      T_In.Offers (1) := Make_Offer
        ("com.cubit-os.weather.forecast@1", ID.On_Demand, ID.Read_Only_Feed,
         Idle => 60, RAM_MB => 24, Clients => 8);
      T_In.Offers (2) := Make_Offer
        ("com.cubit-os.pdf.render@1", ID.Per_Caller, ID.Pure_Worker,
         Idle => 0, RAM_MB => 48, Clients => 1);
      T_In.Need_Total := 1;
      T_In.Needs (1) := Make_Need ("com.cubit-os.notes.todos@1", "notes-todos", Optional => True);

      Check ("Valid_Table accepts well-formed offers and needs", ID.Valid_Table (T_In));
      ID.Encode (T_In, Buf, Len);
      Check ("Encoded length matches formula", Len = ID.Encoded_Length (2, 1));
      ID.Decode (Buf (1 .. Len), T_Out, Outc);
      Check ("Encode/Decode round-trip succeeds", Outc = ID.Decoded and then T_Out = T_In);

      --  Corrupt magic
      declare
         Bad : ID.Bytes (1 .. Len) := Buf (1 .. Len);
      begin
         Bad (1) := 0;
         ID.Decode (Bad, T_Out, Outc);
         Check ("Bad magic rejected", Outc = ID.Bad_Magic);
      end;

      --  Truncated buffer
      ID.Decode (Buf (1 .. 4), T_Out, Outc);
      Check ("Too-short buffer rejected", Outc = ID.Too_Short);

      --  Bad length
      ID.Decode (Buf (1 .. Len - 1), T_Out, Outc);
      Check ("Wrong length rejected", Outc = ID.Bad_Length);

      --  Per_Caller with max_clients=2 rejected
      declare
         Bad : ID.Bytes (1 .. Len) := Buf (1 .. Len);
         Off2 : constant Positive := 1 + ID.Header_Bytes + ID.Offer_Bytes;
      begin
         Bad (Off2 + ID.Offer_Clients_Offset) := 2;
         ID.Decode (Bad, T_Out, Outc);
         Check ("Per_Caller max_clients=2 rejected", Outc = ID.Bad_Limits);
      end;

      --  Reserved byte nonzero rejected
      declare
         Bad : ID.Bytes (1 .. Len) := Buf (1 .. Len);
      begin
         Bad (1 + ID.Header_Bytes + ID.Offer_Reserved_First) := 1;
         ID.Decode (Bad, T_Out, Outc);
         Check ("Nonzero reserved byte rejected", Outc = ID.Reserved_Nonzero);
      end;

      --  Self-dependency rejected on wire
      declare
         Self_T : ID.Table := (others => <>);
      begin
         Self_T.Offer_Total := 1;
         Self_T.Offers (1) := Make_Offer
           ("com.cubit-os.weather.forecast@1", ID.On_Demand, ID.Read_Only_Feed);
         Self_T.Need_Total := 1;
         Self_T.Needs (1) := Make_Need ("com.cubit-os.weather.forecast@1", "weather");
         Check ("Direct self-dependency rejected by Valid_Table", not ID.Valid_Table (Self_T));
      end;
   end Test_Wire_Codec;

   --  2. Provider resolution, multi-provider ambiguity, and per-Domain overrides.
   procedure Test_Provider_Resolution is
      Cat    : IC.Catalog := (others => <>);
      Wx_A   : IC.Component_Entry := (others => <>);
      Wx_B   : IC.Component_Entry := (others => <>);
      Cal    : IC.Component_Entry := (others => <>);
      R_St   : IC.Register_Status;
      D_St   : IC.Default_Status;
      Res_St : IC.Resolve_Status;
      Prov   : Natural;
      O_Idx  : Natural;
      Rep    : IC.Graph_Report;
      Wx_Ifc : constant ID.Interface_Name := ID.From_String ("com.cubit-os.weather.forecast@1");
   begin
      --  Calendar alone with optional weather -> Not_Available, Graph_Valid!
      Cal.Identity := ID.From_String ("com.cubit-os.calendar");
      Cal.Has_Network := False;
      Cal.Decls.Need_Total := 1;
      Cal.Decls.Needs (1) := Make_Need ("com.cubit-os.weather.forecast@1", "weather", Optional => True);
      IC.Register_Component (Cat, Cal, R_St);
      Check ("Register Calendar succeeds", R_St = IC.Registered);

      IC.Resolve_Provider (Cat, 1, Wx_Ifc, Res_St, Prov, O_Idx);
      Check ("Missing provider resolves to Not_Available", Res_St = IC.Not_Available);
      IC.Validate_Graph (Cat, 1, 128, Rep);
      Check ("Calendar degrades gracefully with zero weather providers",
             Rep.Status = IC.Graph_Valid and then Rep.Max_Depth = 0);

      --  Add Weather A -> sole provider resolves cleanly!
      Wx_A.Identity := ID.From_String ("com.cubit-os.weather");
      Wx_A.Has_Network := True;
      Wx_A.Decls.Offer_Total := 1;
      Wx_A.Decls.Offers (1) := Make_Offer
        ("com.cubit-os.weather.forecast@1", ID.On_Demand, ID.Read_Only_Feed,
         Idle => 60, RAM_MB => 24, Clients => 8);
      IC.Register_Component (Cat, Wx_A, R_St);
      Check ("Register Weather A succeeds", R_St = IC.Registered);

      IC.Resolve_Provider (Cat, 1, Wx_Ifc, Res_St, Prov, O_Idx);
      Check ("Sole provider resolves automatically to Weather A",
             Res_St = IC.Resolved and then Prov = 2 and then O_Idx = 1);
      IC.Validate_Graph (Cat, 1, 128, Rep);
      Check ("Calendar -> Weather graph valid (depth=1, chain_ram=24)",
             Rep.Status = IC.Graph_Valid
             and then Rep.Max_Depth = 1
             and then Rep.Worst_Chain_RAM_MB = 24);

      --  Add Weather B -> Ambiguous until explicit per-Domain defaults are set!
      Wx_B.Identity := ID.From_String ("org.noaa.radar-weather");
      Wx_B.Has_Network := True;
      Wx_B.Decls.Offer_Total := 1;
      Wx_B.Decls.Offers (1) := Make_Offer
        ("com.cubit-os.weather.forecast@1", ID.On_Demand, ID.Read_Only_Feed,
         Idle => 60, RAM_MB => 32, Clients => 8);
      IC.Register_Component (Cat, Wx_B, R_St);
      Check ("Register Weather B succeeds", R_St = IC.Registered);

      IC.Resolve_Provider (Cat, 1, Wx_Ifc, Res_St, Prov, O_Idx);
      Check ("Two providers without default resolves to Ambiguous", Res_St = IC.Ambiguous);
      IC.Validate_Graph (Cat, 1, 128, Rep);
      Check ("Validate_Graph rejects ambiguous provider", Rep.Status = IC.Ambiguous_Provider);

      --  Set distinct defaults for Domain 1 (Personal -> Weather A) and Domain 2 (Work -> Weather B)
      IC.Set_Default_Provider (Cat, 1, Wx_Ifc, 2, D_St);
      Check ("Set Domain 1 default to Weather A", D_St = IC.Set_OK);
      IC.Set_Default_Provider (Cat, 2, Wx_Ifc, 3, D_St);
      Check ("Set Domain 2 default to Weather B", D_St = IC.Set_OK);

      IC.Resolve_Provider (Cat, 1, Wx_Ifc, Res_St, Prov, O_Idx);
      Check ("Domain 1 resolves to Weather A", Res_St = IC.Resolved and then Prov = 2);
      IC.Resolve_Provider (Cat, 2, Wx_Ifc, Res_St, Prov, O_Idx);
      Check ("Domain 2 resolves to Weather B", Res_St = IC.Resolved and then Prov = 3);
   end Test_Provider_Resolution;

   --  3. Cycle detection, depth cap (<= 4), and RAM budget enforcement.
   procedure Test_DAG_And_Budgets is
      R_St : IC.Register_Status;
      Rep  : IC.Graph_Report;
   begin
      --  2-node cycle: A -> B -> A
      declare
         Cat  : IC.Catalog := (others => <>);
         A, B : IC.Component_Entry := (others => <>);
      begin
         A.Identity := ID.From_String ("test.comp.a");
         A.Decls.Offer_Total := 1;
         A.Decls.Offers (1) := Make_Offer ("test.ifc.a@1", ID.On_Demand, ID.Pure_Worker);
         A.Decls.Need_Total := 1;
         A.Decls.Needs (1) := Make_Need ("test.ifc.b@1", "b", Optional => False);

         B.Identity := ID.From_String ("test.comp.b");
         B.Decls.Offer_Total := 1;
         B.Decls.Offers (1) := Make_Offer ("test.ifc.b@1", ID.On_Demand, ID.Pure_Worker);
         B.Decls.Need_Total := 1;
         B.Decls.Needs (1) := Make_Need ("test.ifc.a@1", "a", Optional => False);

         IC.Register_Component (Cat, A, R_St);
         IC.Register_Component (Cat, B, R_St);
         IC.Validate_Graph (Cat, 1, 256, Rep);
         Check ("2-node cycle A -> B -> A rejected", Rep.Status = IC.Cycle_Detected);
      end;

      --  3-node cycle: A -> B -> C -> A
      declare
         Cat     : IC.Catalog := (others => <>);
         A, B, C : IC.Component_Entry := (others => <>);
      begin
         A.Identity := ID.From_String ("test.cyc.a");
         A.Decls.Offer_Total := 1;
         A.Decls.Offers (1) := Make_Offer ("test.cyc.a@1", ID.On_Demand, ID.Pure_Worker);
         A.Decls.Need_Total := 1;
         A.Decls.Needs (1) := Make_Need ("test.cyc.b@1", "b", Optional => False);

         B.Identity := ID.From_String ("test.cyc.b");
         B.Decls.Offer_Total := 1;
         B.Decls.Offers (1) := Make_Offer ("test.cyc.b@1", ID.On_Demand, ID.Pure_Worker);
         B.Decls.Need_Total := 1;
         B.Decls.Needs (1) := Make_Need ("test.cyc.c@1", "c", Optional => False);

         C.Identity := ID.From_String ("test.cyc.c");
         C.Decls.Offer_Total := 1;
         C.Decls.Offers (1) := Make_Offer ("test.cyc.c@1", ID.On_Demand, ID.Pure_Worker);
         C.Decls.Need_Total := 1;
         C.Decls.Needs (1) := Make_Need ("test.cyc.a@1", "a", Optional => False);

         IC.Register_Component (Cat, A, R_St);
         IC.Register_Component (Cat, B, R_St);
         IC.Register_Component (Cat, C, R_St);
         IC.Validate_Graph (Cat, 1, 256, Rep);
         Check ("3-node cycle A -> B -> C -> A rejected", Rep.Status = IC.Cycle_Detected);
      end;

      --  5-hop acyclic chain (depth 5 > Max_Activation_Depth=4) -> Depth_Exceeded
      declare
         Cat : IC.Catalog := (others => <>);
         Names : constant array (1 .. 6) of String (1 .. 6) :=
           ["node.1", "node.2", "node.3", "node.4", "node.5", "node.6"];
         Ifcs  : constant array (1 .. 6) of String (1 .. 7) :=
           ["ifc.1@1", "ifc.2@1", "ifc.3@1", "ifc.4@1", "ifc.5@1", "ifc.6@1"];
      begin
         for I in 1 .. 6 loop
            declare
               Node : IC.Component_Entry := (others => <>);
            begin
               Node.Identity := ID.From_String (Names (I));
               Node.Decls.Offer_Total := 1;
               Node.Decls.Offers (1) := Make_Offer (Ifcs (I), ID.On_Demand, ID.Pure_Worker, RAM_MB => 16);
               if I < 6 then
                  Node.Decls.Need_Total := 1;
                  Node.Decls.Needs (1) := Make_Need (Ifcs (I + 1), "next", Optional => False);
               end if;
               IC.Register_Component (Cat, Node, R_St);
            end;
         end loop;
         IC.Validate_Graph (Cat, 1, 256, Rep);
         Check ("5-hop acyclic chain rejected as Depth_Exceeded", Rep.Status = IC.Depth_Exceeded);
      end;

      --  Valid 4-hop chain (depth 4, 5 x 20 = 100 MB) passes at 128 MB, fails at 80 MB
      declare
         Cat : IC.Catalog := (others => <>);
         Names : constant array (1 .. 5) of String (1 .. 6) :=
           ["node.1", "node.2", "node.3", "node.4", "node.5"];
         Ifcs  : constant array (1 .. 5) of String (1 .. 7) :=
           ["ifc.1@1", "ifc.2@1", "ifc.3@1", "ifc.4@1", "ifc.5@1"];
      begin
         for I in 1 .. 5 loop
            declare
               Node : IC.Component_Entry := (others => <>);
            begin
               Node.Identity := ID.From_String (Names (I));
               Node.Decls.Offer_Total := 1;
               Node.Decls.Offers (1) := Make_Offer (Ifcs (I), ID.On_Demand, ID.Pure_Worker, RAM_MB => 20);
               if I < 5 then
                  Node.Decls.Need_Total := 1;
                  Node.Decls.Needs (1) := Make_Need (Ifcs (I + 1), "next", Optional => False);
               end if;
               IC.Register_Component (Cat, Node, R_St);
            end;
         end loop;
         IC.Validate_Graph (Cat, 1, 128, Rep);
         Check ("4-hop acyclic chain passes within 128 MB budget",
                Rep.Status = IC.Graph_Valid
                and then Rep.Max_Depth = 4
                and then Rep.Worst_Chain_RAM_MB = 100);
         IC.Validate_Graph (Cat, 1, 80, Rep);
         Check ("4-hop chain exceeds 80 MB budget -> RAM_Budget_Exceeded",
                Rep.Status = IC.RAM_Budget_Exceeded);
      end;
   end Test_DAG_And_Budgets;

   --  4. 4-tier Transitive Authority policy tests.
   procedure Test_Transitive_Authority is
      Cal   : IC.Component_Entry := (others => <>);
      PDF   : IC.Component_Entry := (others => <>);
      Notes : IC.Component_Entry := (others => <>);
      Wx    : IC.Component_Entry := (others => <>);
      Proxy : IC.Component_Entry := (others => <>);
      D     : IC.Bind_Decision;
   begin
      Cal.Identity    := ID.From_String ("com.cubit-os.calendar");
      Cal.Has_Network := False;

      PDF.Identity := ID.From_String ("com.cubit-os.docs");
      PDF.Has_Network := False;
      PDF.Decls.Offer_Total := 1;
      PDF.Decls.Offers (1) := Make_Offer
        ("com.cubit-os.pdf.render@1", ID.Per_Caller, ID.Pure_Worker, Idle => 0, RAM_MB => 48, Clients => 1);

      Notes.Identity := ID.From_String ("com.cubit-os.notes");
      Notes.Has_Network := False;
      Notes.Decls.Offer_Total := 1;
      Notes.Decls.Offers (1) := Make_Offer
        ("com.cubit-os.notes.todos@1", ID.On_Demand, ID.Domain_Local, Idle => 60, RAM_MB => 24, Clients => 8);

      Wx.Identity := ID.From_String ("com.cubit-os.weather");
      Wx.Has_Network := True;
      Wx.Decls.Offer_Total := 1;
      Wx.Decls.Offers (1) := Make_Offer
        ("com.cubit-os.weather.forecast@1", ID.On_Demand, ID.Read_Only_Feed, Idle => 60, RAM_MB => 24, Clients => 8);

      Proxy.Identity := ID.From_String ("com.example.cloud-sync");
      Proxy.Has_Network := True;
      Proxy.Decls.Offer_Total := 1;
      Proxy.Decls.Offers (1) := Make_Offer
        ("com.example.sync@1", ID.On_Demand, ID.Parameterized_Proxy, Idle => 60, RAM_MB => 32, Clients => 4);

      D := IC.Evaluate_Bind (Cal, PDF, 1, Zone_Offline => True, Explicit_Proxy_Approved => False);
      Check ("Pure_Worker allowed even in Offline zone with zero authority expansion",
             D.Outcome = IC.Allowed and then not D.Strip_Network and then not D.Authority_Expanded);

      D := IC.Evaluate_Bind (Cal, Notes, 1, Zone_Offline => True, Explicit_Proxy_Approved => False);
      Check ("Domain_Local allowed in Offline zone with zero authority expansion",
             D.Outcome = IC.Allowed and then not D.Strip_Network and then not D.Authority_Expanded);

      D := IC.Evaluate_Bind (Cal, Wx, 1, Zone_Offline => False, Explicit_Proxy_Approved => False);
      Check ("Read_Only_Feed allowed online and reports Authority_Expanded for diff UI",
             D.Outcome = IC.Allowed and then not D.Strip_Network and then D.Authority_Expanded);

      D := IC.Evaluate_Bind (Cal, Wx, 1, Zone_Offline => True, Explicit_Proxy_Approved => False);
      Check ("Read_Only_Feed in Offline/Vault zone sets Strip_Network=True",
             D.Outcome = IC.Allowed and then D.Strip_Network and then not D.Authority_Expanded);

      D := IC.Evaluate_Bind (Cal, Proxy, 1, Zone_Offline => False, Explicit_Proxy_Approved => False);
      Check ("Parameterized_Proxy denied by default for non-networked Calendar",
             D.Outcome = IC.Denied_Authority_Amplification);

      D := IC.Evaluate_Bind (Cal, Proxy, 1, Zone_Offline => False, Explicit_Proxy_Approved => True);
      Check ("Parameterized_Proxy allowed online when explicitly approved",
             D.Outcome = IC.Allowed and then D.Authority_Expanded);

      D := IC.Evaluate_Bind (Cal, Proxy, 1, Zone_Offline => True, Explicit_Proxy_Approved => True);
      Check ("Parameterized_Proxy always denied in Offline/Vault zone",
             D.Outcome = IC.Denied_Offline_Zone);
   end Test_Transitive_Authority;

   --  5. Activation_Table state machine tests (COMP-001.2).
   procedure Test_Activation_Table is
      P          : ATbl.Pool;
      Wx_Offer   : constant ID.Offer := Make_Offer
        ("com.cubit-os.weather.forecast@1", ID.On_Demand, ID.Read_Only_Feed,
         Idle => 60, RAM_MB => 32, Clients => 8);
      Notes_Off  : constant ID.Offer := Make_Offer
        ("com.cubit-os.notes.todos@1", ID.On_Demand, ID.Domain_Local,
         Idle => 60, RAM_MB => 32, Clients => 8);
      PDF_Offer  : constant ID.Offer := Make_Offer
        ("com.cubit-os.pdf.render@1", ID.Per_Caller, ID.Pure_Worker,
         Idle => 0, RAM_MB => 32, Clients => 1);
      Act        : ATbl.Bind_Action;
      S1, S2, S3 : Natural;
      Ev_Slot    : Natural;
      Ev_PID     : ATbl.Process_Word;
      Found      : Boolean;
      Drain      : Boolean;
      Reaps      : ATbl.PID_List;
      Reap_N     : ATbl.Slot_Count;
      Tracked    : Boolean;
      Had_W      : Boolean;
      Waiters    : ATbl.Client_Array;
      Wait_N     : ATbl.Client_Count;
      T_Act      : ATbl.Tick_Action;
      T_Slot     : Natural;
      T_PID      : ATbl.Process_Word;
   begin
      ATbl.Init (P, RAM_Budget_MB => 64);
      Check ("Activation_Table Init creates valid empty pool",
             ATbl.Well_Formed (P) and then P.Reserved_RAM_MB = 0);

      --  Depth cap enforced (> Max_Activation_Depth = 4 refused)
      ATbl.Request_Bind
        (P, 1, 1, Wx_Offer, 100, Depth => 5, Strip_Network => False, Now_Ms => 1_000,
         Action => Act, Slot_Idx => S1, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("Depth 5 refused with Refused_Depth_Limit", Act = ATbl.Refused_Depth_Limit);

      --  Single-flight coalescing in Domain 1
      ATbl.Request_Bind
        (P, 1, 1, Wx_Offer, 100, Depth => 1, Strip_Network => False, Now_Ms => 1_000,
         Action => Act, Slot_Idx => S1, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("First bind in Domain 1 spawns new provider",
             Act = ATbl.Spawn_New and then P.Reserved_RAM_MB = 32);
      ATbl.Mark_Spawned (P, S1, 501);

      ATbl.Request_Bind
        (P, 1, 1, Wx_Offer, 101, Depth => 1, Strip_Network => False, Now_Ms => 1_050,
         Action => Act, Slot_Idx => S2, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("Second caller in same Domain coalesces onto Spawning slot",
             Act = ATbl.Coalesce_Spawning and then S2 = S1 and then P.Slots (S1).Num_Clients = 2);

      ATbl.Mark_Ready (P, 501, As_GUI => False, Now_Ms => 1_200, Found => Found, Slot_Idx => S2);
      Check ("Mark_Ready transitions Spawning -> Ready_Headless",
             Found and then S2 = S1 and then P.Slots (S1).State = ATbl.Ready_Headless);

      --  Distinct Domain 2 gets its own isolated instance!
      ATbl.Request_Bind
        (P, 2, 1, Wx_Offer, 200, Depth => 1, Strip_Network => False, Now_Ms => 1_300,
         Action => Act, Slot_Idx => S2, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("Domain 2 spawns a separate Weather instance (zero cross-zone sharing)",
             Act = ATbl.Spawn_New and then S2 /= S1 and then P.Reserved_RAM_MB = 64);
      ATbl.Mark_Spawned (P, S2, 502);
      ATbl.Mark_Ready (P, 502, As_GUI => False, Now_Ms => 1_400, Found => Found, Slot_Idx => S3);

      --  Disconnect all clients in Domain 1 & Domain 2 so both go idle (Domain 1 older = LRU!)
      ATbl.Disconnect_Client (P, 100, Now_Ms => 2_000, Reap_PIDs => Reaps, Reap_Count => Reap_N);
      ATbl.Disconnect_Client (P, 101, Now_Ms => 2_000, Reap_PIDs => Reaps, Reap_Count => Reap_N);
      Check ("Domain 1 Weather armed idle timer at 2000 + 60000",
             P.Slots (S1).Num_Clients = 0 and then P.Slots (S1).Deadline_Ms = 62_000);
      ATbl.Disconnect_Client (P, 200, Now_Ms => 3_000, Reap_PIDs => Reaps, Reap_Count => Reap_N);

      --  RAM budget is full (64/64 MB): requesting Notes triggers LRU eviction of oldest idle (PID 501)
      ATbl.Request_Bind
        (P, 1, 2, Notes_Off, 105, Depth => 1, Strip_Network => False, Now_Ms => 4_000,
         Action => Act, Slot_Idx => S3, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("Tight RAM budget LRU-evicts oldest idle headless slot (PID 501)",
             Act = ATbl.Evict_Idle_First and then Ev_Slot = S1 and then Ev_PID = 501
             and then P.Slots (S1).State = ATbl.Draining);

      --  Simulate evicted provider 501 exiting -> RAM freed, now Notes spawns cleanly!
      ATbl.Note_Provider_Exit (P, 501, Tracked, Had_W, Waiters, Wait_N);
      Check ("Provider exit reclaims 32 MB immediately",
             Tracked and then not Had_W and then P.Reserved_RAM_MB = 32);

      --  Promote Domain 2 Weather (PID 502) to GUI -> must NOT be LRU-evicted or idle-reaped!
      ATbl.Promote_To_GUI (P, 2, Wx_Offer.Contract, Found, S3, Ev_PID);
      Check ("Promote_To_GUI promotes warm headless Weather (PID 502) to Ready_GUI",
             Found and then S3 = S2 and then Ev_PID = 502
             and then P.Slots (S2).State = ATbl.Ready_GUI);
      ATbl.Tick (P, Now_Ms => 90_000, Action => T_Act, Slot_Idx => T_Slot, Provider_PID => T_PID);
      Check ("Ready_GUI instance is never idle-reaped", T_Act = ATbl.Tick_None);

      --  Demote GUI with 0 callers -> immediately marks Draining so closing window exits!
      ATbl.Demote_From_GUI (P, 502, Now_Ms => 91_000, Found => Found, Should_Drain => Drain, Slot_Idx => S3);
      Check ("Demote_From_GUI with 0 callers drains immediately",
             Found and then Drain and then P.Slots (S2).State = ATbl.Draining);
      ATbl.Tick (P, Now_Ms => 95_000, Action => T_Act, Slot_Idx => T_Slot, Provider_PID => T_PID);
      Check ("Draining past grace window triggers Tick_Force_Reap",
             T_Act = ATbl.Tick_Force_Reap and then T_PID = 502);
      ATbl.Note_Provider_Exit (P, 502, Tracked, Had_W, Waiters, Wait_N);
      Check ("Pool returns to 0 MB reserved after exit", P.Reserved_RAM_MB = 0);

      --  Per_Caller PDF worker: 1:1 caller-lifetime reaping
      ATbl.Request_Bind
        (P, 1, 3, PDF_Offer, 300, Depth => 1, Strip_Network => False, Now_Ms => 100_000,
         Action => Act, Slot_Idx => S1, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("Per_Caller PDF worker spawns dedicated slot", Act = ATbl.Spawn_New);
      ATbl.Mark_Spawned (P, S1, 601);
      ATbl.Mark_Ready (P, 601, As_GUI => False, Now_Ms => 100_050, Found => Found, Slot_Idx => S2);
      ATbl.Disconnect_Client (P, 300, Now_Ms => 100_100, Reap_PIDs => Reaps, Reap_Count => Reap_N);
      Check ("Caller disconnect immediately schedules Per_Caller worker (PID 601) for reap",
             Reap_N = 1 and then Reaps (1) = 601 and then P.Slots (S1).State = ATbl.Draining);
      ATbl.Note_Provider_Exit (P, 601, Tracked, Had_W, Waiters, Wait_N);

      --  Spawn timeout wakes faulted waiters
      ATbl.Request_Bind
        (P, 1, 2, Notes_Off, 400, Depth => 1, Strip_Network => False, Now_Ms => 200_000,
         Action => Act, Slot_Idx => S1, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      ATbl.Mark_Spawned (P, S1, 701);
      ATbl.Tick (P, Now_Ms => 204_000, Action => T_Act, Slot_Idx => T_Slot, Provider_PID => T_PID);
      Check ("Hung Spawning slot triggers Tick_Spawn_Timeout after 3000 ms",
             T_Act = ATbl.Tick_Spawn_Timeout and then T_PID = 701);
   end Test_Activation_Table;

   procedure Test_Adversary_Torture is
      P          : ATbl.Pool;
      Wx_Offer   : constant ID.Offer := Make_Offer
        ("com.cubit-os.weather.forecast@1", ID.On_Demand, ID.Read_Only_Feed,
         Idle => 30, RAM_MB => 32, Clients => 8);
      Notes_Off  : constant ID.Offer := Make_Offer
        ("com.cubit-os.notes.todos@1", ID.On_Demand, ID.Domain_Local,
         Idle => 30, RAM_MB => 32, Clients => 8);
      Model_Off  : constant ID.Offer := Make_Offer
        ("com.cubit-os.ml.email-spam@1", ID.Per_Caller, ID.Pure_Worker,
         Idle => 0, RAM_MB => 24, Clients => 1);
      Act        : ATbl.Bind_Action;
      S          : Natural;
      Ev_Slot    : Natural;
      Ev_PID     : ATbl.Process_Word;
      Found      : Boolean;
      Tracked    : Boolean;
      Had_W      : Boolean;
      Waiters    : ATbl.Client_Array;
      Wait_N     : ATbl.Client_Count;
      Reaps      : ATbl.PID_List;
      Reap_N     : ATbl.Slot_Count;
      All_OK     : Boolean := True;
      Next_PID   : ATbl.Process_Word := 1_000;
   begin
      --  1. Activation storm: 8 concurrent callers in Personal (Domain 10) +
      --     8 concurrent callers in Work (Domain 20) binding Weather & Notes
      --     within a tight 128 MiB pool budget.
      ATbl.Init (P, RAM_Budget_MB => 128);
      for Dom_Idx in 1 .. 2 loop
         declare
            Dom : constant IC.Domain_Word := (if Dom_Idx = 1 then 10 else 20);
            First_S : Natural := 0;
            Prov_PID : ATbl.Process_Word := 0;
         begin
            for Caller in 1 .. 8 loop
               declare
                  CPID : constant ATbl.Process_Word := ATbl.Process_Word (Dom_Idx * 100 + Caller);
               begin
                  ATbl.Request_Bind
                    (P, Dom, 1, Wx_Offer, CPID, Depth => 1, Strip_Network => False,
                     Now_Ms => 1_000 + Interfaces.Unsigned_64 (Caller * 5),
                     Action => Act, Slot_Idx => S, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
                  if Caller = 1 then
                     if Act /= ATbl.Spawn_New then All_OK := False; end if;
                     First_S := S;
                     Next_PID := Next_PID + 1;
                     Prov_PID := Next_PID;
                     ATbl.Mark_Spawned (P, First_S, Prov_PID);
                  else
                     if Act /= ATbl.Coalesce_Spawning or else S /= First_S then
                        All_OK := False;
                     end if;
                  end if;
                  if not ATbl.Well_Formed (P) or else P.Reserved_RAM_MB > 128 then
                     All_OK := False;
                  end if;
               end;
            end loop;
            ATbl.Mark_Ready (P, Prov_PID, As_GUI => False, Now_Ms => 1_200, Found => Found, Slot_Idx => S);
            if not Found or else S /= First_S then All_OK := False; end if;
         end;
      end loop;
      Check ("16-caller dual-domain activation storm coalesces into 2 isolated slots (64/128 MB)",
             All_OK and then P.Reserved_RAM_MB = 64);

      --  9th caller in Domain 10 must be refused (Max_Clients = 8)!
      ATbl.Request_Bind
        (P, 10, 1, Wx_Offer, 999, Depth => 1, Strip_Network => False, Now_Ms => 1_300,
         Action => Act, Slot_Idx => S, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("9th concurrent caller rejected with Refused_Max_Clients",
             Act = ATbl.Refused_Max_Clients);

      --  Disconnect all 8 callers in Domain 10 (Personal); Domain 20 (Work) remains active!
      for Caller in 1 .. 8 loop
         ATbl.Disconnect_Client (P, ATbl.Process_Word (100 + Caller), Now_Ms => 2_000,
                                 Reap_PIDs => Reaps, Reap_Count => Reap_N);
      end loop;
      --  Disconnect all 8 callers in Domain 20 later (at t=3000) so Domain 10 is LRU.
      for Caller in 1 .. 8 loop
         ATbl.Disconnect_Client (P, ATbl.Process_Word (200 + Caller), Now_Ms => 3_000,
                                 Reap_PIDs => Reaps, Reap_Count => Reap_N);
      end loop;
      --  Fill remaining 64 MB with Notes in Domain 10 & Domain 20 (now 128/128 MB).
      for Dom_Idx in 1 .. 2 loop
         declare
            Dom : constant IC.Domain_Word := (if Dom_Idx = 1 then 10 else 20);
         begin
            ATbl.Request_Bind
              (P, Dom, 2, Notes_Off, ATbl.Process_Word (500 + Dom_Idx), Depth => 1,
               Strip_Network => False, Now_Ms => 3_500,
               Action => Act, Slot_Idx => S, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
            Next_PID := Next_PID + 1;
            ATbl.Mark_Spawned (P, S, Next_PID);
            ATbl.Mark_Ready (P, Next_PID, As_GUI => False, Now_Ms => 3_600, Found => Found, Slot_Idx => S);
         end;
      end loop;
      Check ("Pool reaches exact 128/128 MB ceiling without overflow",
             ATbl.Well_Formed (P) and then P.Reserved_RAM_MB = 128);

      --  Now a Tier 1 Model_Function Per_Caller bind at full budget triggers LRU eviction
      --  of Domain 10's idle Weather slot (PID 1001, earliest idle deadline)!
      ATbl.Request_Bind
        (P, 10, 3, Model_Off, 701, Depth => 1, Strip_Network => True, Now_Ms => 4_000,
         Action => Act, Slot_Idx => S, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("Tier 1 Model_Function bind under full budget LRU-evicts oldest idle slot (PID 1001)",
             Act = ATbl.Evict_Idle_First and then Ev_PID = 1_001);
      ATbl.Note_Provider_Exit (P, Ev_PID, Tracked, Had_W, Waiters, Wait_N);

      --  2. Worker fault storm: 20 consecutive Per_Caller crashes & immediate re-binds
      --     must never leak RAM, slots, or violate Pool_Invariant.
      All_OK := True;
      for Round in 1 .. 20 loop
         ATbl.Request_Bind
           (P, 10, 3, Model_Off, 701, Depth => 1, Strip_Network => True,
            Now_Ms => 5_000 + Interfaces.Unsigned_64 (Round * 100),
            Action => Act, Slot_Idx => S, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
         if Act /= ATbl.Spawn_New then
            All_OK := False;
            exit;
         end if;
         Next_PID := Next_PID + 1;
         ATbl.Mark_Spawned (P, S, Next_PID);
         ATbl.Mark_Ready (P, Next_PID, As_GUI => False,
                          Now_Ms => 5_020 + Interfaces.Unsigned_64 (Round * 100),
                          Found => Found, Slot_Idx => S);
         if not Found or else P.Slots (S).Num_Clients /= 1 then
            All_OK := False;
            exit;
         end if;
         --  Simulate abrupt worker crash while caller is still bound!
         ATbl.Note_Provider_Exit (P, Next_PID, Tracked, Had_W, Waiters, Wait_N);
         if not Tracked or else not ATbl.Well_Formed (P) or else P.Reserved_RAM_MB /= 96 then
            All_OK := False;
            exit;
         end if;
      end loop;
      Check ("20-round Per_Caller Tier 1 Model_Function fault storm leaks 0 slots & 0 MB",
             All_OK and then P.Reserved_RAM_MB = 96);

      --  3. Per-domain Per_Caller cap (Max_Per_Caller_Per_Domain = 6) enforced!
      ATbl.Init (P, RAM_Budget_MB => 256);
      All_OK := True;
      for K in 1 .. ATbl.Max_Per_Caller_Per_Domain loop
         ATbl.Request_Bind
           (P, 10, 3, Model_Off, ATbl.Process_Word (800 + K), Depth => 1, Strip_Network => True,
            Now_Ms => 10_000, Action => Act, Slot_Idx => S, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
         if Act /= ATbl.Spawn_New then All_OK := False; end if;
         Next_PID := Next_PID + 1;
         ATbl.Mark_Spawned (P, S, Next_PID);
         ATbl.Mark_Ready (P, Next_PID, As_GUI => False, Now_Ms => 10_010, Found => Found, Slot_Idx => S);
      end loop;
      ATbl.Request_Bind
        (P, 10, 3, Model_Off, 899, Depth => 1, Strip_Network => True,
         Now_Ms => 10_020, Action => Act, Slot_Idx => S, Evict_Slot => Ev_Slot, Evict_PID => Ev_PID);
      Check ("Per-domain Per_Caller cap (6) refuses 7th concurrent worker with Refused_Domain_Cap",
             All_OK and then Act = ATbl.Refused_Domain_Cap and then ATbl.Well_Formed (P));
   end Test_Adversary_Torture;

begin
   Ada.Text_IO.Put_Line ("=== Interface Catalog, Wire Codec & Activation Table (COMP-001.1/2/6) Tests ===");
   Test_Wire_Codec;
   Test_Provider_Resolution;
   Test_DAG_And_Budgets;
   Test_Transitive_Authority;
   Test_Activation_Table;
   Test_Adversary_Torture;
   Ada.Text_IO.Put_Line
     ("Result:" & Natural'Image (Passed) & " passed," & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Interface_Catalog_Tests;
