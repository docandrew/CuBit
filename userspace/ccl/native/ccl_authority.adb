pragma Ada_2022;
with Domain_Control_ABI;
with Domain_Identities;
with CuBit.Domain_Control_IPC;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CCL_Native_Bindings;

--  authority.* on CuBit: live 5-W Effective Authority & Trust Zone queries
--  against procmgr over the Process_Observer broker endpoint (CTX-002.6).
package body CCL_Authority is
   package A   renames CCL.Interfaces.Authority;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DI  renames Domain_Identities;
   package M   renames CuBit.Messages;

   use type DCA.Authority_Flags;
   use type DCA.Trust_Map_Flags;
   use type M.MessageTag;

   Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Loan_Tried : Boolean := False;
   Loan_OK    : Boolean := False;

   procedure Ensure_Loan is
   begin
      if Loan_Tried then
         return;
      end if;
      Loan_Tried := True;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
   end Ensure_Loan;

   function Available return Boolean is
     (CuBit.Handles.Valid (CCL_Native_Bindings.Process_Observer));

   procedure Put_Str
     (Src    : String;
      Dst    : out String;
      Length : out Natural)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Length := N;
   end Put_Str;

   function Principal_Name (Kind : Unsigned_8) return String is
     (case Kind is
         when 0      => "System",
         when 1      => "Machine Owner",
         when 2      => "Admin User",
         when 3      => "Standard User",
         when 4      => "Autonomous Agent",
         when 5      => "Ephemeral Guest",
         when others => "Unknown");

   function Auth_Name (Level : Unsigned_8) return String is
     (case Level is
         when 0      => "Unauthenticated",
         when 1      => "Password/PIN",
         when 2      => "Hardware Key",
         when 3      => "Federated MFA",
         when others => "Unknown");

   function Presence_Name (P : Unsigned_8) return String is
     (case P is
         when 0      => "Unattended",
         when 1      => "Remote",
         when 2      => "Local Keyboard",
         when 3      => "Local Touch",
         when others => "Unknown");

   function Trimmed (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trimmed;

   function Roles_Text (Mask : Unsigned_32) return String is
      Buf : String (1 .. 96) := [others => ' '];
      Len : Natural := 0;
      procedure Add (Name : String) is
         Sep  : constant String := (if Len > 0 then ", " else "");
         Need : constant Natural := Sep'Length + Name'Length;
      begin
         if Len + Need <= Buf'Length then
            if Sep'Length > 0 then
               Buf (Len + 1 .. Len + Sep'Length) := Sep;
               Len := Len + Sep'Length;
            end if;
            Buf (Len + 1 .. Len + Name'Length) := Name;
            Len := Len + Name'Length;
         end if;
      end Add;
   begin
      if (Mask and DCA.Role_Bit_Desktop) /= 0 then Add ("Desktop"); end if;
      if (Mask and DCA.Role_Bit_Filesystem) /= 0 then Add ("FS"); end if;
      if (Mask and DCA.Role_Bit_Netstack) /= 0 then Add ("Net"); end if;
      if (Mask and DCA.Role_Bit_Config) /= 0 then Add ("Config"); end if;
      if (Mask and DCA.Role_Bit_Secrets) /= 0 then Add ("Secrets"); end if;
      if (Mask and DCA.Role_Bit_Mixer) /= 0 then Add ("Audio"); end if;
      if (Mask and DCA.Role_Bit_Printer) /= 0 then Add ("Print"); end if;
      if (Mask and DCA.Role_Bit_Debug) /= 0 then Add ("Debug"); end if;
      return (if Len = 0 then "None" else Buf (1 .. Len));
   end Roles_Text;

   procedure List_Zones
     (Entries : out A.Zone_Entry_Array;
      Count   : out Natural;
      OK      : out Boolean;
      Why     : out CuBit.Failures.Failure)
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
      N   : Natural;
   begin
      Entries := [others => (others => <>)];
      Count := 0;
      OK := False;
      Why := (others => <>);

      if not Available then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "process-observer not granted");
         return;
      end if;
      Ensure_Loan;
      if not Loan_OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "loan buffer unavailable");
         return;
      end if;

      Msg.tag := (label => DCA.Op_Domain_List, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (CCL_Native_Bindings.Process_Observer, Msg, Loan, Writable => True,
         Deadline => M.Deadline_After (2_000));
      if Tag = M.NULL_TAG or else Tag.label /= DCA.Reply_Broker_OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "procmgr Op_Domain_List failed");
         return;
      end if;

      N := Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Entries'Length)));
      if N > 0 then
         declare
            Src : array (1 .. N) of DCA.Trust_Map_Entry with Import, Address => Loan.Base;
         begin
            for I in 1 .. N loop
               declare
                  E   : DCA.Trust_Map_Entry renames Src (I);
                  Idx : constant Positive := Entries'First + I - 1;
                  L   : constant Natural := Natural'Min (Natural (E.Label_Len), DCA.Max_Label_Bytes);
               begin
                  Put_Str (String (E.Label (1 .. L)), Entries (Idx).Name, Entries (Idx).Name_Len);
                  Entries (Idx).Processes := Integer_64 (E.Process_Count);
                  Entries (Idx).Shielded := (E.Flags and DCA.TM_Flag_Shielded) /= 0;
                  Entries (Idx).Frozen := (E.Flags and DCA.TM_Flag_Frozen) /= 0;
                  Entries (Idx).Network := (E.Flags and DCA.TM_Flag_Allow_Net) /= 0;
                  Entries (Idx).LAN := (E.Flags and DCA.TM_Flag_Allow_LAN) /= 0;
                  Entries (Idx).Depth := Integer_64 (E.Depth);
               end;
            end loop;
         end;
      end if;
      Count := N;
      OK := True;
   end List_Zones;

   procedure Do_Query
     (Target_PID    : Unsigned_64;
      Target_Domain : DI.Domain_Identity;
      Info          : out A.Authority_Record;
      OK            : out Boolean;
      Why           : out CuBit.Failures.Failure)
   is
      Enc  : constant DCA.Encoded_Control :=
        DCA.Encode_Authority_Query ((Target_PID => Target_PID, Target_Domain => Target_Domain));
      Msg  : M.Message := DCI.To_Message (Enc);
      Tag  : M.MessageTag;
      Snap : DCA.Authority_Snapshot;
      Ep   : constant CuBit.Handles.Endpoint :=
        (if CuBit.Handles.Valid (CCL_Native_Bindings.Domain_Control)
         then CCL_Native_Bindings.Domain_Control
         else CCL_Native_Bindings.Process_Observer);
   begin
      Info := (others => <>);
      OK := False;
      Why := (others => <>);

      if not CuBit.Handles.Valid (Ep) then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "process-observer not granted");
         return;
      end if;
      Ensure_Loan;
      if not Loan_OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "loan buffer unavailable");
         return;
      end if;

      Tag := CuBit.Memory_Loans.Call_Lending
        (Ep, Msg, Loan, Writable => True,
         Deadline => M.Deadline_After (2_000));
      if Tag = M.NULL_TAG or else Tag.label /= DCA.Reply_Broker_OK then
         Why := CuBit.Failures.Failed
           ((if Tag /= M.NULL_TAG and then Tag.label = DCA.Reply_Broker_Denied
             then CuBit.Failures.Refused else CuBit.Failures.Not_Found),
            "process or zone not found");
         return;
      end if;

      declare
         Src : DCA.Authority_Snapshot with Import, Address => Loan.Base;
      begin
         Snap := Src;
      end;

      declare
         App_N  : constant Natural := Natural'Min (Natural (Snap.App_Name_Len), DCA.Max_App_Name_Bytes);
         Zone_N : constant Natural := Natural'Min (Natural (Snap.Zone_Label_Len), DCA.Max_Label_Bytes);
         Root_N : constant Natural := Natural'Min (Natural (Snap.Storage_Root_Len), DCA.Max_Storage_Root_Bytes);
         FS_N   : constant Natural := Natural'Min (Natural (Snap.FS_Summary_Len), DCA.Max_FS_Summary_Bytes);
         Why_N  : constant Natural := Natural'Min (Natural (Snap.Basis_Len), DCA.Max_Basis_Bytes);
         App_S  : constant String := String (Snap.App_Name (1 .. App_N));
         Zone_S : constant String := String (Snap.Zone_Label (1 .. Zone_N));
         Root_S : constant String := String (Snap.Storage_Root (1 .. Root_N));
         FS_S   : constant String := String (Snap.FS_Summary (1 .. FS_N));
         Why_S  : constant String := String (Snap.Basis (1 .. Why_N));
         Net    : constant Boolean := (Snap.Flags and DCA.Auth_Flag_Allow_Net) /= 0;
         LAN    : constant Boolean := (Snap.Flags and DCA.Auth_Flag_Allow_LAN) /= 0;
         Age_S  : constant String :=
           (if Snap.Started_Ms > 0 and then Snap.Now_Ms >= Snap.Started_Ms
            then Trimmed ((Snap.Now_Ms - Snap.Started_Ms) / 1_000) & "s"
            else "0s");
         Net_S  : constant String :=
           (if not Net then "Offline (0 conns)"
            elsif LAN then "Full + LAN (max " & Trimmed (Unsigned_64 (Snap.Max_Connections)) & ")"
            else "Public Web Only (no LAN, max " & Trimmed (Unsigned_64 (Snap.Max_Connections)) & ")");
      begin
         Info.PID := Integer_64 (Snap.Process_PID);
         Put_Str (Zone_S, Info.Zone, Info.Zone_Len);
         Put_Str (App_S & " (" & Principal_Name (Snap.Principal_Kind) & ")",
                  Info.Who, Info.Who_Len);
         Put_Str (Zone_S & " Zone | Root: " & Root_S, Info.Where, Info.Where_Len);
         Put_Str ("Age " & Age_S & " | " & Auth_Name (Snap.Auth_Level) & " | " &
                  Presence_Name (Snap.Presence),
                  Info.When_Active, Info.When_Active_Len);
         Put_Str (Net_S, Info.What_Network, Info.What_Network_Len);
         Put_Str (FS_S, Info.What_FS, Info.What_FS_Len);
         Put_Str (Roles_Text (Snap.Allowed_Roles_Mask), Info.What_Brokers, Info.What_Brokers_Len);
         Put_Str (Why_S, Info.Why, Info.Why_Len);
         Info.Shielded := (Snap.Flags and DCA.Auth_Flag_Shielded) /= 0;
         Info.Frozen := (Snap.Flags and DCA.Auth_Flag_Frozen) /= 0;
      end;
      OK := True;
   end Do_Query;

   procedure Query_Self
     (Info : out A.Authority_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure)
   is
   begin
      Do_Query (0, DI.No_Domain, Info, OK, Why);
   end Query_Self;

   procedure Query_Pid
     (PID  : Integer_64;
      Info : out A.Authority_Record;
      OK   : out Boolean;
      Why  : out CuBit.Failures.Failure)
   is
   begin
      if PID <= 0 then
         Info := (others => <>);
         OK := False;
         Why := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "pid must be positive");
         return;
      end if;
      Do_Query (Unsigned_64 (PID), DI.No_Domain, Info, OK, Why);
   end Query_Pid;

   function Equal_CI (A_Str, B_Str : String) return Boolean is
      function Low (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      if A_Str'Length /= B_Str'Length then
         return False;
      end if;
      for I in 0 .. A_Str'Length - 1 loop
         if Low (A_Str (A_Str'First + I)) /= Low (B_Str (B_Str'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Equal_CI;

   procedure Find_Zone_By_Name
     (Zone_Name : String;
      Found     : out Boolean;
      Entry_Out : out DCA.Trust_Map_Entry;
      Why       : out CuBit.Failures.Failure)
   is
      Ep  : constant CuBit.Handles.Endpoint :=
        (if CuBit.Handles.Valid (CCL_Native_Bindings.Domain_Control)
         then CCL_Native_Bindings.Domain_Control
         else CCL_Native_Bindings.Process_Observer);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
      N   : Natural;
   begin
      Found := False;
      Entry_Out := (others => <>);
      Why := (others => <>);
      if not CuBit.Handles.Valid (Ep) then
         Why := CuBit.Failures.Failed (CuBit.Failures.Not_Granted, "process-observer not granted");
         return;
      end if;
      Ensure_Loan;
      if not Loan_OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "loan buffer unavailable");
         return;
      end if;
      Msg.tag := (label => DCA.Op_Domain_List, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending (Ep, Msg, Loan, Writable => True, Deadline => M.Deadline_After (2_000));
      if Tag = M.NULL_TAG or else Tag.label /= DCA.Reply_Broker_OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "procmgr Op_Domain_List failed");
         return;
      end if;
      N := Natural (Unsigned_64'Min (Msg.words (0), 32));
      if N > 0 then
         declare
            Src : array (1 .. N) of DCA.Trust_Map_Entry with Import, Address => Loan.Base;
         begin
            for I in 1 .. N loop
               declare
                  L : constant Natural := Natural'Min (Natural (Src (I).Label_Len), DCA.Max_Label_Bytes);
               begin
                  if Equal_CI (String (Src (I).Label (1 .. L)), Zone_Name) then
                     Entry_Out := Src (I);
                     Found := True;
                     return;
                  end if;
               end;
            end loop;
         end;
      end if;
      Why := CuBit.Failures.Failed (CuBit.Failures.Not_Found, "Trust Zone not found");
   end Find_Zone_By_Name;

   procedure Query_Zone
     (Zone_Name : String;
      Info      : out A.Authority_Record;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure)
   is
      Found : Boolean;
      E     : DCA.Trust_Map_Entry;
   begin
      Info := (others => <>);
      OK := False;
      Find_Zone_By_Name (Zone_Name, Found, E, Why);
      if not Found then
         return;
      end if;
      Do_Query (0, DI.From_Word (E.Domain_Word), Info, OK, Why);
   end Query_Zone;

   Next_CLI_Seg : Unsigned_32 := 300;

   procedure Create_Zone
     (Spec   : String;
      Report : out String;
      Length : out Natural;
      OK     : out Boolean;
      Why    : out CuBit.Failures.Failure)
   is
      Ctl      : constant CuBit.Handles.Endpoint := CCL_Native_Bindings.Domain_Control;
      Name_Buf : String (1 .. DCA.Max_Label_Bytes) := [others => ' '];
      Name_Len : Natural := 0;
      Net_Pol  : DCA.Net_Access_Policy := DCA.Net_Full;
      Shielded : Boolean := False;
      Ephem    : Boolean := False;
      Pos      : Integer := Spec'First;
      Tok_Idx  : Natural := 0;
   begin
      Report := [others => ' '];
      Length := 0;
      OK := False;
      Why := (others => <>);

      if not CuBit.Handles.Valid (Ctl) then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted, "domain-control role requires an Admin/Owner Trust Zone");
         return;
      end if;
      Ensure_Loan;
      if not Loan_OK then
         Why := CuBit.Failures.Failed (CuBit.Failures.Unavailable, "loan buffer unavailable");
         return;
      end if;

      --  Parse "<name> [offline|web|standard] [shielded] [ephemeral]".
      while Pos <= Spec'Last loop
         while Pos <= Spec'Last and then Spec (Pos) = ' ' loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Spec'Last;
         declare
            Start : constant Integer := Pos;
            Stop  : Integer := Pos;
         begin
            while Stop < Spec'Last and then Spec (Stop + 1) /= ' ' loop
               Stop := Stop + 1;
            end loop;
            declare
               Tok : constant String := Spec (Start .. Stop);
            begin
               Tok_Idx := Tok_Idx + 1;
               if Tok_Idx = 1 then
                  Name_Len := Natural'Min (Tok'Length, DCA.Max_Label_Bytes);
                  Name_Buf (1 .. Name_Len) := Tok (Tok'First .. Tok'First + Name_Len - 1);
               elsif Equal_CI (Tok, "offline") or else Equal_CI (Tok, "none") then
                  Net_Pol := DCA.Net_Offline;
               elsif Equal_CI (Tok, "web") or else Equal_CI (Tok, "public-web") then
                  Net_Pol := DCA.Net_Web;
               elsif Equal_CI (Tok, "standard") or else Equal_CI (Tok, "lan") then
                  Net_Pol := DCA.Net_Full;
               elsif Equal_CI (Tok, "shielded") then
                  Shielded := True;
               elsif Equal_CI (Tok, "ephemeral") then
                  Ephem := True;
               end if;
            end;
            Pos := Stop + 1;
         end;
      end loop;

      if Name_Len = 0 then
         Why := CuBit.Failures.Failed (CuBit.Failures.Invalid_Argument, "usage: zone-create <name> [offline|web|standard] [shielded]");
         return;
      end if;

      Next_CLI_Seg := Next_CLI_Seg + 1;
      declare
         Sp : constant DCA.Spawn_Sub_Spec :=
           (Parent_Domain        => DI.No_Domain,
            Principal            => DCA.Principal_Standard_User,
            Network              => Net_Pol,
            Storage              =>
              (Has_Root          => True,
               Allow_Write       => True,
               Allow_System_RO   => True,
               Ephemeral         => Ephem,
               Agent_Work_Scope  => False,
               Agent_Personal_RO => False,
               Segment_Id        => Next_CLI_Seg),
            Shielded             => Shielded,
            Headless             => False,
            Require_Hardware_Key => False,
            Rank                 => 0,
            Subdomain_Budget     => 2);
         Enc : constant DCA.Encoded_Control := DCA.Encode_Spawn_Sub (Sp);
         Msg : M.Message := DCI.To_Message (Enc);
         Tag : M.MessageTag;
      begin
         declare
            Meta : DCA.Domain_Create_Meta with Import, Address => Loan.Base;
         begin
            Meta := (others => <>);
            Meta.Accent_RGB := (if Shielded then 16#0D9488# else 16#2563EB#);
            Meta.Label_Len := Unsigned_8 (Name_Len);
            for J in 1 .. Name_Len loop
               Meta.Label (J) := Name_Buf (J);
            end loop;
         end;
         Tag := CuBit.Memory_Loans.Call_Lending
           (Ctl, Msg, Loan, Writable => False, Deadline => M.Deadline_After (2_000));
         if Tag /= M.NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
            Put_Str
              ("Created Trust Zone """ & Name_Buf (1 .. Name_Len) & """ (id=" & Trimmed (Msg.words (0)) & ")",
               Report, Length);
            OK := True;
         else
            Why := CuBit.Failures.Failed (CuBit.Failures.Refused, "procmgr refused zone creation");
         end if;
      end;
   end Create_Zone;

   procedure Lifecycle_Op
     (Zone_Name : String;
      Op        : Unsigned_32;
      Verb      : String;
      Report    : out String;
      Length    : out Natural;
      OK        : out Boolean;
      Why       : out CuBit.Failures.Failure)
   is
      Ctl   : constant CuBit.Handles.Endpoint := CCL_Native_Bindings.Domain_Control;
      Found : Boolean;
      E     : DCA.Trust_Map_Entry;
   begin
      Report := [others => ' '];
      Length := 0;
      OK := False;
      if not CuBit.Handles.Valid (Ctl) then
         Why := CuBit.Failures.Failed
           (CuBit.Failures.Not_Granted, "domain-control role requires an Admin/Owner Trust Zone");
         return;
      end if;
      Find_Zone_By_Name (Zone_Name, Found, E, Why);
      if not Found then
         return;
      end if;
      declare
         Enc : constant DCA.Encoded_Control :=
           DCA.Encode_Domain_Target (Op, DI.From_Word (E.Domain_Word));
         Msg : M.Message := DCI.To_Message (Enc);
         Tag : M.MessageTag;
      begin
         Tag := CuBit.Handles.IPC.Call (Ctl, Msg, M.Deadline_After (2_000));
         if Tag /= M.NULL_TAG and then Tag.label = DCA.Reply_Broker_OK then
            Put_Str (Verb & " Trust Zone """ & Zone_Name & """", Report, Length);
            OK := True;
         else
            Why := CuBit.Failures.Failed (CuBit.Failures.Refused, "procmgr refused " & Verb & " on " & Zone_Name);
         end if;
      end;
   end Lifecycle_Op;

   procedure Pause_Zone
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Lifecycle_Op (Zone_Name, DCA.Op_Domain_Freeze, "Paused", Report, Length, OK, Why);
   end Pause_Zone;

   procedure Resume_Zone
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Lifecycle_Op (Zone_Name, DCA.Op_Domain_Unfreeze, "Resumed", Report, Length, OK, Why);
   end Resume_Zone;

   procedure Wipe_Zone
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
   begin
      Lifecycle_Op (Zone_Name, DCA.Op_Domain_Revoke, "Wiped", Report, Length, OK, Why);
   end Wipe_Zone;

   procedure Export_CCL
     (Zone_Name : String; Report : out String; Length : out Natural;
      OK : out Boolean; Why : out CuBit.Failures.Failure)
   is
      Found : Boolean;
      E     : DCA.Trust_Map_Entry;
      Info  : A.Authority_Record;
      Q_OK  : Boolean := False;
      pragma Warnings (Off, Q_OK);
      pragma Warnings (Off, Info);
   begin
      Report := [others => ' '];
      Length := 0;
      OK := False;
      Find_Zone_By_Name (Zone_Name, Found, E, Why);
      if not Found then
         return;
      end if;
      Do_Query (0, DI.From_Word (E.Domain_Word), Info, Q_OK, Why);
      declare
         L      : constant Natural := Natural'Min (Natural (E.Label_Len), DCA.Max_Label_Bytes);
         Lbl    : constant String := String (E.Label (1 .. L));
         R_Val  : constant Unsigned_64 := Unsigned_64 (Shift_Right (E.Accent_RGB, 16) and 16#FF#);
         G_Val  : constant Unsigned_64 := Unsigned_64 (Shift_Right (E.Accent_RGB, 8) and 16#FF#);
         B_Val  : constant Unsigned_64 := Unsigned_64 (E.Accent_RGB and 16#FF#);
         Net_S  : constant String :=
           (if (E.Flags and DCA.TM_Flag_Allow_Net) = 0 then "Zone_Network_Profile.None lan => false"
            elsif (E.Flags and DCA.TM_Flag_Allow_LAN) /= 0 then "Zone_Network_Profile.Standard lan => true"
            else "Zone_Network_Profile.Public_Web lan => false");
         Sh_S   : constant String := (if (E.Flags and DCA.TM_Flag_Shielded) /= 0 then "true" else "false");
         Snippet : constant String :=
           "(setting ""trust.zone." & Lbl & """" & ASCII.LF &
           "  (Trust_Zone label => """ & Lbl & """" &
           " color => (RGB red => " & Trimmed (R_Val) & " green => " & Trimmed (G_Val) & " blue => " & Trimmed (B_Val) & ")" & ASCII.LF &
           "    network => (Zone_Network profile => " & Net_S & ")" &
           " shielded => " & Sh_S & " rank => " & Trimmed (Unsigned_64 (E.Rank)) & "))";
      begin
         Put_Str (Snippet, Report, Length);
         OK := True;
      end;
   end Export_CCL;

end CCL_Authority;
