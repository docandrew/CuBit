------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Read-only Trust Map cache implementation (CTX-001, Slice 4).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Domain_Control_IPC;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Canonical_Readers;
with CCL.Setting_Codecs.Trust_Zone;
with HWKey_Protocol;
with Desktop_Endpoints;

package body Desktop_Trust_Domains with SPARK_Mode => Off is
   package DCI renames CuBit.Domain_Control_IPC;
   use type DCA.Monotonic_Ms;
   use type DCA.Trust_Map_Flags;

   Refresh_Interval_Ms : constant Monotonic_Ms := 2_000;
   Flash_Duration_Ms   : constant Monotonic_Ms := 1_800;

   Loan        : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Loan_Tried  : Boolean := False;
   Loan_OK     : Boolean := False;

   Cache       : Cached_Array := [others => (others => <>)];
   Cache_Count : Cached_Count := 0;
   Last_Sync   : Monotonic_Ms := DCA.No_Deadline;

   --  Config-driven default Zone & category -> Zone label rules from `trust.zone.*`.
   Max_Zone_Configs : constant := 32;
   type Zone_Category_Rule is record
      Label      : String (1 .. 32) := [others => ' '];
      Label_Len  : Natural range 0 .. 32 := 0;
      Categories : String (1 .. 128) := [others => ' '];
      Cat_Len    : Natural range 0 .. 128 := 0;
      Is_Default : Boolean := False;
   end record;
   Zone_Rules       : array (1 .. Max_Zone_Configs) of Zone_Category_Rule;
   Zone_Rules_Count : Natural range 0 .. Max_Zone_Configs := 0;
   Zone_Rules_Loaded : Boolean := False;

   Flash_Src   : DI.Domain_Identity := DI.No_Domain;
   Flash_Dst   : DI.Domain_Identity := DI.No_Domain;
   Flash_Until : Monotonic_Ms := DCA.No_Deadline;

   Seat        : DSP.Seat_State := DSP.Initial_Owner_Seat;

   HWKey_Online      : Boolean := False;
   HWKey_CCID        : Boolean := False;
   HWKey_PIV         : Boolean := False;
   HWKey_FIDO2       : Boolean := False;
   HWKey_FIDO2_Ready : Boolean := False;
   HWKey_TOTP        : Boolean := False;
   HWKey_Enrolled    : Natural := 0;

   type OS_Seal_Cache is record
      Valid  : Boolean := False;
      Paired : Boolean := False;
      Code   : Unsigned_64 := 0;
      Secs   : Natural := 0;
      Sync   : Monotonic_Ms := DCA.No_Deadline;
   end record;
   OS_Verify    : OS_Seal_Cache;
   Pending_Seal : OS_Seal_Cache;

   procedure HWKey_Call
     (Op : Unsigned_32; Len : Unsigned_8 := 0; W0 : Unsigned_64 := 0;
      Timeout_Ms : Unsigned_64 := 100; Msg : out Message; OK : out Boolean)
   is
      Tag : MessageTag;
   begin
      Msg := (tag => (label => Op, length => Len, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0, words => [0 => W0, others => 0], senderDomain => <>);
      OK := False;
      if not CuBit.Handles.Valid (Desktop_Endpoints.HWKey_Service) then return; end if;
      Tag := capCall (Desktop_Endpoints.HWKey_Service, Msg, Deadline_After (Timeout_Ms));
      OK := Tag /= NULL_TAG and then Tag.label = HWKey_Protocol.Reply_OK;
   end HWKey_Call;

   procedure Poll_OS_Code
     (Op : Unsigned_32; Now_Ms : Monotonic_Ms; Force : Boolean; S : in out OS_Seal_Cache)
   is
      Msg : Message;
      OK  : Boolean;
   begin
      if not Force and then S.Sync /= DCA.No_Deadline
        and then Now_Ms >= S.Sync and then Now_Ms - S.Sync < 900
      then return; end if;
      S := (Sync => Now_Ms, others => <>);
      HWKey_Call (Op, Len => 1, Msg => Msg, OK => OK);
      if OK then
         S.Valid  := (Msg.words (0) and HWKey_Protocol.OS_Verify_Flag_Valid) /= 0;
         S.Paired := (Msg.words (0) and HWKey_Protocol.OS_Verify_Flag_Paired) /= 0;
         S.Code   := Msg.words (1) mod 1_000_000;
         S.Secs   := Natural (Unsigned_64'Min (Msg.words (2), 30));
      end if;
   end Poll_OS_Code;

   procedure Refresh_OS_Verify (Now_Ms : Monotonic_Ms; Force : Boolean := False) is
   begin
      Poll_OS_Code (HWKey_Protocol.Op_OS_Verify_Code, Now_Ms, Force, OS_Verify);
   end Refresh_OS_Verify;

   procedure Refresh_HWKey is
      Msg : Message;
      OK  : Boolean;
   begin
      HWKey_Call (HWKey_Protocol.Op_Status, Msg => Msg, OK => OK);
      HWKey_Online      := OK;
      HWKey_CCID        := OK and then (Msg.words (0) and HWKey_Protocol.Flag_CCID_Present) /= 0;
      HWKey_PIV         := OK and then (Msg.words (0) and HWKey_Protocol.Flag_PIV_Ready) /= 0;
      HWKey_FIDO2       := OK and then (Msg.words (0) and HWKey_Protocol.Flag_FIDO2_Present) /= 0;
      HWKey_FIDO2_Ready := OK and then (Msg.words (0) and HWKey_Protocol.Flag_FIDO2_Ready) /= 0;
      HWKey_TOTP        := OK and then (Msg.words (0) and HWKey_Protocol.Flag_TOTP_Ready) /= 0;
      HWKey_Enrolled    := (if OK then Natural (Shift_Right (Msg.words (0), 8) and 16#FF#) else 0);
   end Refresh_HWKey;

   procedure Ensure_Loan is
   begin
      if not Loan_Tried then
         Loan_Tried := True;
         CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      end if;
   end Ensure_Loan;

   procedure Loan_Call
     (Endpoint : CuBit.Handles.Endpoint; Expected_Reply : Unsigned_32;
      Writable : Boolean; Timeout_Ms : Unsigned_64;
      Msg : in out Message; OK : out Boolean)
   is
      Tag : MessageTag;
   begin
      OK := False;
      Ensure_Loan;
      if not Loan_OK or else not CuBit.Handles.Valid (Endpoint) then return; end if;
      Tag := CuBit.Memory_Loans.Call_Lending (Endpoint, Msg, Loan, Writable => Writable, Deadline => Deadline_After (Timeout_Ms));
      OK := Tag /= NULL_TAG and then Tag.label = Expected_Reply;
   end Loan_Call;

   procedure Copy_Fixed (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1); end if;
      Dst_Len := N;
   end Copy_Fixed;

   procedure Config_Loan_Call (Op : Unsigned_32; Key : String; Count : out Unsigned_64; OK : out Boolean) is
      Msg : Message := (tag => (label => Op, length => 4, protocol => 0, ipc => <>, reserved => 0),
                        authorityTag => 0, words => [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => 0], senderDomain => <>);
      Buf : String (1 .. 4096) with Import, Address => Loan.Base;
   begin
      Count := 0; OK := False;
      Ensure_Loan;
      if not Loan_OK then return; end if;
      Buf := [others => ASCII.NUL];
      Buf (1 .. Key'Length) := Key;
      Loan_Call (Desktop_Endpoints.Config_Service, 16#F000#, True, 250, Msg, OK);
      if OK then Count := Msg.words (0); end if;
   end Config_Loan_Call;

   procedure Refresh_Zone_Config_Rules is
      package TZ renames CCL.Setting_Codecs.Trust_Zone;
      package CR renames CuBit.Canonical_Readers;
      type Key_Item is record
         Text   : String (1 .. 64) := [others => ' '];
         Length : Natural range 0 .. 64 := 0;
      end record;
      Keys      : array (1 .. Max_Zone_Configs) of Key_Item;
      Key_Count : Natural := 0;
      Cfg_N     : Unsigned_64;
      Cfg_OK    : Boolean;
      Buf       : String (1 .. 4096) with Import, Address => Loan.Base;
   begin
      if Zone_Rules_Loaded or else not Loan_OK
        or else not CuBit.Handles.Valid (Desktop_Endpoints.Config_Service)
      then
         return;
      end if;
      Config_Loan_Call (16#0603#, "trust.zone.", Cfg_N, Cfg_OK);
      if not Cfg_OK or else Cfg_N > 256 then
         return;
      end if;
      declare
         Pos   : Positive := 1;
         First : Positive;
      begin
         for I in 1 .. Natural (Cfg_N) loop
            First := Pos;
            while Pos <= Buf'Last and then Buf (Pos) /= ASCII.NUL loop
               Pos := Pos + 1;
            end loop;
            exit when Pos > Buf'Last or else Pos = First;
            if Key_Count < Max_Zone_Configs and then Pos - First in 1 .. 64 then
               Key_Count := Key_Count + 1;
               Copy_Fixed (Keys (Key_Count).Text, Keys (Key_Count).Length, Buf (First .. Pos - 1));
            end if;
            exit when Pos = Buf'Last;
            Pos := Pos + 1;
         end loop;
      end;
      for I in 2 .. Key_Count loop
         declare
            Cur : constant Key_Item := Keys (I);
            J   : Natural := I;
         begin
            while J > 1
              and then Keys (J - 1).Text (1 .. Keys (J - 1).Length) > Cur.Text (1 .. Cur.Length)
            loop
               Keys (J) := Keys (J - 1);
               J := J - 1;
            end loop;
            Keys (J) := Cur;
         end;
      end loop;
      Zone_Rules_Count := 0;
      for I in 1 .. Key_Count loop
         Config_Loan_Call (16#0600#, Keys (I).Text (1 .. Keys (I).Length), Cfg_N, Cfg_OK);
         if Cfg_OK and then Cfg_N in 1 .. 4096 then
            declare
               Cfg : TZ.Trust_Zone_Value;
               OK  : Boolean := False;
            begin
               TZ.Decode (Buf (1 .. Positive (Cfg_N)), Cfg, OK);
               if OK and then not Cfg.template and then Zone_Rules_Count < Max_Zone_Configs then
                  declare
                     Lbl : constant String := CR.Image (Cfg.label);
                     Cat : constant String := CR.Image (Cfg.categories);
                  begin
                     if Lbl'Length > 0 then
                        Zone_Rules_Count := Zone_Rules_Count + 1;
                        Copy_Fixed (Zone_Rules (Zone_Rules_Count).Label,
                                    Zone_Rules (Zone_Rules_Count).Label_Len, Lbl);
                        Copy_Fixed (Zone_Rules (Zone_Rules_Count).Categories,
                                    Zone_Rules (Zone_Rules_Count).Cat_Len, Cat);
                        Zone_Rules (Zone_Rules_Count).Is_Default := Cfg.default;
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;
      Zone_Rules_Loaded := True;
   end Refresh_Zone_Config_Rules;

   procedure Refresh (Now_Ms : Monotonic_Ms; Force : Boolean := False) is
      Msg : Message := NULL_MESSAGE;
      OK  : Boolean;
   begin
      if not Force and then Last_Sync /= DCA.No_Deadline
        and then Now_Ms >= Last_Sync and then Now_Ms - Last_Sync < Refresh_Interval_Ms
      then return; end if;
      Ensure_Loan;
      if not Loan_OK then return; end if;
      Last_Sync := Now_Ms;
      Refresh_Zone_Config_Rules;
      Refresh_HWKey;
      Refresh_OS_Verify (Now_Ms, Force => True);
      Msg.tag := (label => DCA.Op_Domain_List, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Loan_Call (Desktop_Endpoints.Process_Manager, DCA.Reply_Broker_OK, True, 250, Msg, OK);
      if not OK then return; end if;
      Cache_Count := Cached_Count (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Max_Cached_Domains)));
      if Cache_Count > 0 then
         declare
            Wire : array (1 .. Cache_Count) of DCA.Trust_Map_Entry with Import, Address => Loan.Base;
         begin
            for I in 1 .. Cache_Count loop Cache (I) := Wire (I); end loop;
         end;
      end if;
   end Refresh;

   function Is_Non_System (Id : DI.Domain_Identity) return Boolean is
     (Id /= DI.No_Domain and then Id /= DI.System_Domain);

   function Info_Of (Id : DI.Domain_Identity) return Domain_Info is
      Res : Domain_Info;
      W   : constant Unsigned_64 := DI.To_Word (Id);
   begin
      if not Is_Non_System (Id) then
         Res.Known := True;
         Res.Is_System := True;
         Res.Label (1 .. 6) := "System";
         Res.Label_Len := 6;
         return Res;
      end if;
      for I in 1 .. Cache_Count loop
         if Cache (I).Domain_Word = W then
            Res.Known := True;
            Res.Is_System := False;
            Res.Shielded := (Cache (I).Flags and DCA.TM_Flag_Shielded) /= 0;
            Res.Frozen := (Cache (I).Flags and DCA.TM_Flag_Frozen) /= 0;
            Res.Allow_Net := (Cache (I).Flags and DCA.TM_Flag_Allow_Net) /= 0;
            Res.Allow_LAN := (Cache (I).Flags and DCA.TM_Flag_Allow_LAN) /= 0;
            if Cache (I).Rank <= Unsigned_8 (CDP.Classification_Rank'Last) then
               Res.Rank := CDP.Classification_Rank (Cache (I).Rank);
            end if;
            Res.Accent_RGB := Cache (I).Accent_RGB;
            Res.Label := Cache (I).Label;
            if Cache (I).Label_Len <= Unsigned_8 (DCA.Max_Label_Bytes) then
               Res.Label_Len := DCA.Label_Length (Cache (I).Label_Len);
            end if;
            return Res;
         end if;
      end loop;
      --  Unknown non-System domain: fail-safe visual identity (amber shielded).
      Res.Known := False;
      Res.Is_System := False;
      Res.Shielded := True;
      Res.Accent_RGB := 16#00D9_7706#;
      Res.Label (1 .. 6) := "Domain";
      Res.Label_Len := 6;
      return Res;
   end Info_Of;

   function Is_Shielded (Id : DI.Domain_Identity) return Boolean is
     (Info_Of (Id).Shielded);

   function Is_Frozen (Id : DI.Domain_Identity) return Boolean is
     (Info_Of (Id).Frozen);

   function Rank_Of (Id : DI.Domain_Identity) return CDP.Classification_Rank is
     (Info_Of (Id).Rank);

   function Accent_Color (Id : DI.Domain_Identity) return Unsigned_32 is
     (16#FF00_0000# or (Info_Of (Id).Accent_RGB and 16#00FF_FFFF#));

   function Label_Text (Id : DI.Domain_Identity) return String is
      Info : constant Domain_Info := Info_Of (Id);
   begin
      if Info.Label_Len = 0 then
         return "Domain";
      end if;
      return String (Info.Label (1 .. Info.Label_Len));
   end Label_Text;

   function Pill_Text (Id : DI.Domain_Identity) return String is
      Info : constant Domain_Info := Info_Of (Id);
   begin
      if not Needs_Boundary_Chrome (Id) then
         return "";
      end if;
      declare
         Base : constant String := Label_Text (Id);
      begin
         if Info.Frozen then
            return Base & " · Frozen";
         elsif not Info.Allow_Net then
            return Base & " · Offline";
         else
            return Base;
         end if;
      end;
   end Pill_Text;

   procedure Snapshot (Entries : out Cached_Array; Count : out Cached_Count) is
   begin
      Entries := Cache;
      Count := Cache_Count;
   end Snapshot;

   function Is_Launchable_Zone (E : DCA.Trust_Map_Entry) return Boolean is
      Dom    : constant DI.Domain_Identity := DI.From_Word (E.Domain_Word);
      Parent : constant DI.Domain_Identity := DI.From_Word (E.Parent_Word);
   begin
      if Dom = DI.No_Domain or else Dom = DI.System_Domain then
         return False;
      end if;
      if (E.Flags and DCA.TM_Flag_Frozen) /= 0 then
         return False;
      end if;
      if (E.Flags and DCA.TM_Flag_Allow_Desktop) = 0 then
         return False;
      end if;
      --  Only expose top-level interactive seat Zones belonging to the active seat.
      if Parent /= DI.No_Domain and then Parent /= DI.System_Domain then
         return False;
      end if;
      return Surface_Visible (Dom)
        and then E.Label_Len > 0
        and then E.Label_Len <= Unsigned_8 (DCA.Max_Label_Bytes);
   end Is_Launchable_Zone;

   function Find_Zone_By_Label (Label : String) return DI.Domain_Identity is
   begin
      if Label'Length = 0 then
         return DI.No_Domain;
      end if;
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone (Cache (I)) then
            declare
               L : constant DCA.Label_Length := DCA.Label_Length (Cache (I).Label_Len);
            begin
               if L = Label'Length
                 and then String (Cache (I).Label (1 .. L)) = Label
               then
                  return DI.From_Word (Cache (I).Domain_Word);
               end if;
            end;
         end if;
      end loop;
      return DI.No_Domain;
   end Find_Zone_By_Label;

   function Contains_Token (List : String; Wanted : String) return Boolean is
      Pos   : Integer := List'First;
      Start, Stop : Integer;
      function Low (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
      function Is_Sep (C : Character) return Boolean is (C in ' ' | ',' | ASCII.HT);
      function Same_CI (A, B : String) return Boolean is
        (A'Length = B'Length
         and then (for all K in 0 .. A'Length - 1 => Low (A (A'First + K)) = Low (B (B'First + K))));
   begin
      if List'Length = 0 or else Wanted'Length = 0 then return False; end if;
      while Pos <= List'Last loop
         while Pos < List'Last and then Is_Sep (List (Pos)) loop Pos := Pos + 1; end loop;
         exit when Is_Sep (List (Pos));
         Start := Pos; Stop := Pos;
         while Stop < List'Last and then not Is_Sep (List (Stop + 1)) loop Stop := Stop + 1; end loop;
         if Same_CI (List (Start .. Stop), Wanted) then return True; end if;
         exit when Stop = List'Last;
         Pos := Stop + 1;
      end loop;
      return False;
   end Contains_Token;

   function Default_Desktop_Zone return DI.Domain_Identity is
      Wildcard_Match : DI.Domain_Identity := DI.No_Domain;
      D              : DI.Domain_Identity;
   begin
      for I in 1 .. Zone_Rules_Count loop
         declare
            R   : Zone_Category_Rule renames Zone_Rules (I);
            Lbl : constant String := R.Label (1 .. R.Label_Len);
         begin
            if R.Is_Default then
               D := Find_Zone_By_Label (Lbl);
               if D /= DI.No_Domain then
                  return D;
               end if;
            end if;
         end;
      end loop;
      for I in 1 .. Zone_Rules_Count loop
         declare
            R    : Zone_Category_Rule renames Zone_Rules (I);
            Lbl  : constant String := R.Label (1 .. R.Label_Len);
            Cats : constant String := R.Categories (1 .. R.Cat_Len);
         begin
            if Wildcard_Match = DI.No_Domain and then Contains_Token (Cats, "*") then
               Wildcard_Match := Find_Zone_By_Label (Lbl);
            end if;
         end;
      end loop;
      if Wildcard_Match /= DI.No_Domain then
         return Wildcard_Match;
      end if;
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone (Cache (I)) then
            return DI.From_Word (Cache (I).Domain_Word);
         end if;
      end loop;
      return DI.No_Domain;
   end Default_Desktop_Zone;

   function Needs_Boundary_Chrome (Id : DI.Domain_Identity) return Boolean is
      Info : constant Domain_Info := Info_Of (Id);
      Def  : constant DI.Domain_Identity := Default_Desktop_Zone;
   begin
      if Info.Is_System then
         return False;
      end if;
      if not DSP.Is_Guest_Active (Seat)
        and then Def /= DI.No_Domain
        and then Id = Def
        and then not Info.Shielded
        and then not Info.Frozen
        and then Info.Allow_Net
      then
         return False;
      end if;
      return True;
   end Needs_Boundary_Chrome;

   function Default_Zone_For_Category (Category_Name : String) return DI.Domain_Identity is
      Wildcard_Match : DI.Domain_Identity := DI.No_Domain;
      D              : DI.Domain_Identity;
   begin
      for I in 1 .. Zone_Rules_Count loop
         declare
            R    : Zone_Category_Rule renames Zone_Rules (I);
            Lbl  : constant String := R.Label (1 .. R.Label_Len);
            Cats : constant String := R.Categories (1 .. R.Cat_Len);
         begin
            if Contains_Token (Cats, Category_Name) then
               D := Find_Zone_By_Label (Lbl);
               if D /= DI.No_Domain then
                  return D;
               end if;
            elsif Wildcard_Match = DI.No_Domain and then Contains_Token (Cats, "*") then
               Wildcard_Match := Find_Zone_By_Label (Lbl);
            end if;
         end;
      end loop;
      return Wildcard_Match;
   end Default_Zone_For_Category;

   function Launchable_Zone_Count return Natural is
      N : Natural := 0;
   begin
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone (Cache (I)) then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Launchable_Zone_Count;

   procedure Launchable_Zone_At
     (Index    : Positive;
      Id       : out DI.Domain_Identity;
      Label    : out DCA.Label_Text;
      Len      : out DCA.Label_Length;
      Accent   : out Unsigned_32;
      Shielded : out Boolean)
   is
      Seen : Natural := 0;
   begin
      Id := DI.No_Domain;
      Label := [others => ' '];
      Len := 0;
      Accent := 16#FF64_748B#;
      Shielded := False;
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone (Cache (I)) then
            Seen := Seen + 1;
            if Seen = Index then
               Id := DI.From_Word (Cache (I).Domain_Word);
               Label := Cache (I).Label;
               Len := DCA.Label_Length (Cache (I).Label_Len);
               Accent := 16#FF00_0000# or (Cache (I).Accent_RGB and 16#00FF_FFFF#);
               Shielded := (Cache (I).Flags and DCA.TM_Flag_Shielded) /= 0;
               return;
            end if;
         end if;
      end loop;
   end Launchable_Zone_At;

   procedure Note_Cross_Paste
     (Source : DI.Domain_Identity;
      Dest   : DI.Domain_Identity;
      Now_Ms : Monotonic_Ms)
   is
   begin
      Flash_Src := Source;
      Flash_Dst := Dest;
      Flash_Until := Now_Ms + Flash_Duration_Ms;
   end Note_Cross_Paste;

   function Flash_Active (Now_Ms : Monotonic_Ms) return Boolean is
     (Flash_Until /= DCA.No_Deadline and then Now_Ms < Flash_Until);

   function Flash_Text (Now_Ms : Monotonic_Ms) return String is
   begin
      if not Flash_Active (Now_Ms) then
         return "";
      end if;
      return "Pasted " & Label_Text (Flash_Src) & " -> " & Label_Text (Flash_Dst);
   end Flash_Text;

   function Flash_Deadline return Monotonic_Ms is (Flash_Until);

   procedure Clear_Expired_Flash (Now_Ms : Monotonic_Ms; Cleared : out Boolean) is
   begin
      if Flash_Until /= DCA.No_Deadline and then Now_Ms >= Flash_Until then
         Flash_Until := DCA.No_Deadline;
         Cleared := True;
      else
         Cleared := False;
      end if;
   end Clear_Expired_Flash;

   ---------------------------------------------------------------------------
   --  Slice B: Seat policy, subtree root resolution, and procmgr seat RPCs
   ---------------------------------------------------------------------------
   procedure Notify_Procmgr_Seat (Target : DI.Domain_Identity) is
      Msg : Message := DCI.To_Message
        (DCA.Encode_Update_Claims
           ((Principal_Id       => 0,
             Auth               => DCA.Auth_Unauthenticated,
             Presence           => DCA.Presence_Unattended,
             Confirmed_Recently => False,
             Issuer             => DCA.Issuer_None,
             Seat_Switch        => True,
             Has_Target         => True,
             Target_Domain      => Target)));
      Tag : MessageTag;
      pragma Unreferenced (Tag);
   begin
      Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (250));
   end Notify_Procmgr_Seat;

   function Root_Of (Id : DI.Domain_Identity) return DI.Domain_Identity is
      Cur : DI.Domain_Identity :=
        (if Id = DI.No_Domain then DI.System_Domain else Id);
   begin
      if Cur = DI.System_Domain then
         return DI.System_Domain;
      end if;
      for Hop in 1 .. 8 loop
         declare
            Cur_W  : constant Unsigned_64 := DI.To_Word (Cur);
            Next_W : Unsigned_64 := 0;
         begin
            for I in 1 .. Cache_Count loop
               if Cache (I).Domain_Word = Cur_W then
                  Next_W := Cache (I).Parent_Word;
                  exit;
               end if;
            end loop;
            if Next_W = 0 or else Next_W = DI.To_Word (DI.System_Domain)
              or else Next_W = Cur_W
            then
               return Cur;
            end if;
            Cur := DI.From_Word (Next_W);
         end;
      end loop;
      return Cur;
   end Root_Of;

   function Is_Locked return Boolean is (DSP.Is_Locked (Seat));

   function Is_Guest_Active return Boolean is (DSP.Is_Guest_Active (Seat));

   function Active_Seat_Root return DI.Domain_Identity is (Seat.Active_Root);

   function Surface_Visible (Owner_Domain : DI.Domain_Identity) return Boolean is
      Dom  : constant DI.Domain_Identity :=
        (if Owner_Domain = DI.No_Domain then DI.System_Domain else Owner_Domain);
      Root : constant DI.Domain_Identity := Root_Of (Dom);
   begin
      return DSP.Surface_Visible (Seat, Dom, Root);
   end Surface_Visible;

   function Clipboard_Permitted
     (Src_Domain : DI.Domain_Identity;
      Dst_Domain : DI.Domain_Identity) return Boolean
   is
      S_Dom : constant DI.Domain_Identity :=
        (if Src_Domain = DI.No_Domain then DI.System_Domain else Src_Domain);
      D_Dom : constant DI.Domain_Identity :=
        (if Dst_Domain = DI.No_Domain then DI.System_Domain else Dst_Domain);
   begin
      return DSP.Clipboard_Permitted (Seat, Root_Of (S_Dom), Root_Of (D_Dom));
   end Clipboard_Permitted;

   function Seat_Chip_Text return String is
   begin
      if DSP.Is_Guest_Active (Seat) then
         return "Guest · Exit";
      elsif DSP.Is_Locked (Seat) then
         return "Locked";
      else
         declare
            Def : constant DI.Domain_Identity := Default_Desktop_Zone;
         begin
            if Def /= DI.No_Domain then
               return Label_Text (Def);
            end if;
            return "Owner";
         end;
      end if;
   end Seat_Chip_Text;

   function Seat_Chip_Color return Unsigned_32 is
     (if DSP.Is_Guest_Active (Seat) then 16#FF08_91B2# else 16#FF47_5569#);

   procedure Lock_Seat is
   begin
      DSP.Lock (Seat);
   end Lock_Seat;

   procedure Unlock_Owner (Now_Ms : Monotonic_Ms) is
   begin
      DSP.Unlock_Owner (Seat);
      Notify_Procmgr_Seat (DI.System_Domain);
      Refresh (Now_Ms, Force => True);
   end Unlock_Owner;

   procedure Enter_Guest (Now_Ms : Monotonic_Ms; OK : out Boolean) is
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      Guest_Id : DI.Domain_Identity := DI.No_Domain;
   begin
      OK := False;
      --  Reuse an existing live Guest_Root if the user locked while in Guest
      --  and clicked Guest again, else mint a fresh Ephemeral_Guest root.
      if Seat.Guest_Root /= DI.No_Domain then
         Guest_Id := Seat.Guest_Root;
      else
         Msg := DCI.To_Message
           (DCA.Encode_Spawn_Sub
              ((Parent_Domain        => DI.No_Domain,
                Network              => DCA.Net_Web,
                Storage              =>
                  (Has_Root          => True,
                   Allow_Write       => True,
                   Allow_System_RO   => True,
                   Ephemeral         => True,
                   Agent_Work_Scope  => False,
                   Agent_Personal_RO => False,
                   Segment_Id        => 0),
                Shielded             => True,
                Headless             => False,
                Require_Hardware_Key => False,
                Rank                 => 0,
                Subdomain_Budget     => 1,
                Principal            => DCA.Principal_Ephemeral_Guest)));
         Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (500));
         if Tag.label /= DCA.Reply_Broker_OK then
            return;
         end if;
         Guest_Id := DI.From_Word (Msg.words (0));
         if Guest_Id = DI.No_Domain or else Guest_Id = DI.System_Domain then
            return;
         end if;
      end if;
      DSP.Enter_Guest (Seat, Guest_Id);
      Notify_Procmgr_Seat (Guest_Id);
      Refresh (Now_Ms, Force => True);
      OK := True;
   end Enter_Guest;

   procedure Exit_Guest (Now_Ms : Monotonic_Ms) is
      Revoke_Id : DI.Domain_Identity;
      Msg       : Message := NULL_MESSAGE;
      Tag       : MessageTag;
      pragma Unreferenced (Tag);
   begin
      DSP.Exit_Guest (Seat, Revoke_Id);
      Notify_Procmgr_Seat (DI.No_Domain);
      if Revoke_Id /= DI.No_Domain and then Revoke_Id /= DI.System_Domain then
         Msg := DCI.To_Message (DCA.Encode_Domain_Target (DCA.Op_Domain_Revoke, Revoke_Id));
         Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (500));
      end if;
      Refresh (Now_Ms, Force => True);
   end Exit_Guest;

   function HWKey_Detected return Boolean is (HWKey_CCID or else HWKey_FIDO2);

   function HWKey_Has_FIDO2 return Boolean is (HWKey_FIDO2);

   function HWKey_Has_PIV return Boolean is (HWKey_CCID);

   function HWKey_Enrolled_Count return Natural is (HWKey_Enrolled);

   function HWKey_Status_Text return String is
     (if HWKey_FIDO2 and then HWKey_CCID then
        (if HWKey_FIDO2_Ready then "USB Security Key (FIDO2 + PIV) ready"
         else "USB Security Key (FIDO2 + PIV) detected")
      elsif HWKey_FIDO2 then
        (if HWKey_FIDO2_Ready then "USB Security Key (FIDO2) ready"
         else "USB Security Key (FIDO2) detected")
      elsif HWKey_CCID and then HWKey_PIV then "USB Security Key (PIV) ready"
      elsif HWKey_CCID then "USB Security Key (PIV/CCID) detected"
      elsif HWKey_Online and then HWKey_TOTP then "No key inserted · 2FA enrolled"
      elsif HWKey_Online then "Insert USB security key or unlock locally"
      else "No security key detected");

   function HWKey_Honest_Note return String is
     (if HWKey_FIDO2 and then HWKey_CCID then "Local unlock · PIN stays on your key"
      elsif HWKey_FIDO2 then "Local unlock · PIN stays on your FIDO2 key"
      elsif HWKey_CCID then "Local unlock · PIN stays on your PIV key"
      else "Local session · Private keys never leave your device");

   procedure Unlock_Owner_With_PIN
     (Now_Ms       : Monotonic_Ms;
      PIN          : String;
      Outcome      : out PIN_Unlock_Outcome;
      Retries_Left : out Natural)
   is
      PIN_Packed : Unsigned_64 := 0;
      PIN_Len    : constant Natural := Natural'Min (PIN'Length, 8);
      Msg        : Message;
      Tag        : MessageTag;
   begin
      Outcome := PIN_Error;
      Retries_Left := 0;
      if PIN'Length = 0 then
         if HWKey_Enrolled = 0 then
            Unlock_Owner (Now_Ms);
            Outcome := PIN_Unlocked_Local_Fallback;
         else
            Outcome := PIN_Denied_Bad_PIN;
         end if;
         return;
      end if;

      if not CuBit.Handles.Valid (Desktop_Endpoints.HWKey_Service) then
         Outcome := PIN_Error;
         return;
      end if;

      if HWKey_FIDO2 then
         Ensure_Loan;
         if not Loan_OK then
            return;
         end if;
         declare
            F_Len : constant Natural := Natural'Min (PIN'Length, HWKey_Protocol.Max_FIDO2_PIN_Len);
         begin
            if F_Len < 4 then
               Outcome := PIN_Denied_Bad_PIN; return;
            end if;
            declare
               Loan_PIN : String (1 .. F_Len) with Import, Address => Loan.Base;
            begin
               Loan_PIN := PIN (PIN'First .. PIN'First + F_Len - 1);
            end;
            Msg :=
              (tag => (label => HWKey_Protocol.Op_FIDO2_Unlock, length => 2,
                       protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0, words => [0 => DI.To_Word (DI.No_Domain), 1 => Unsigned_64 (F_Len), others => 0],
               senderDomain => <>);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Desktop_Endpoints.HWKey_Service, Msg, Loan, Writable => False, Deadline => Deadline_After (15_000));
            declare
               Loan_PIN : String (1 .. F_Len) with Import, Address => Loan.Base;
            begin
               Loan_PIN := [others => ' '];
               pragma Inspection_Point (Loan_PIN);
            end;
            if Tag = NULL_TAG or else Tag.label /= HWKey_Protocol.Reply_OK then
               return;
            end if;
            Retries_Left := Natural (Unsigned_64'Min (Msg.words (1), 99));
            if Msg.words (0) = HWKey_Protocol.FIDO2_OK then
               Unlock_Owner (Now_Ms); Outcome := PIN_Unlocked_HWKey; return;
            elsif Msg.words (0) = HWKey_Protocol.FIDO2_Bad_PIN then
               Outcome := PIN_Denied_Bad_PIN; return;
            elsif Msg.words (0) = HWKey_Protocol.FIDO2_PIN_Blocked then
               Outcome := PIN_Denied_Blocked; return;
            elsif Msg.words (0) = HWKey_Protocol.FIDO2_PIN_Not_Set then
               if not HWKey_CCID then Outcome := PIN_Not_Set; return; end if;
            else
               return;
            end if;
         end;
      end if;

      if HWKey_CCID then
         for I in 0 .. PIN_Len - 1 loop
            PIN_Packed := PIN_Packed or Shift_Left (Unsigned_64 (Character'Pos (PIN (PIN'First + I))), I * 8);
         end loop;
         Msg :=
           (tag => (label => HWKey_Protocol.Op_Unlock_PIV, length => 4, protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0,
            words => [0 => DI.To_Word (DI.No_Domain), 1 => 16#9A#, 2 => Unsigned_64 (PIN_Len), 3 => PIN_Packed],
            senderDomain => <>);
         PIN_Packed := 0; pragma Inspection_Point (PIN_Packed);
         Tag := capCall (Desktop_Endpoints.HWKey_Service, Msg, Deadline_After (6_500));
         declare
            St_Pos : constant Unsigned_64 := Msg.words (0);
         begin
            Msg.words := [others => 0]; pragma Inspection_Point (Msg);
            if Tag /= NULL_TAG and then Tag.label = HWKey_Protocol.Reply_OK then
               if St_Pos = HWKey_Protocol.Unlock_Granted then
                  Unlock_Owner (Now_Ms); Outcome := PIN_Unlocked_HWKey;
               elsif St_Pos = HWKey_Protocol.Unlock_Unknown_Key then
                  Outcome := PIN_Denied_Not_Enrolled;
               else
                  Outcome := PIN_Denied_Bad_PIN;
               end if;
            end if;
         end;
      end if;
   end Unlock_Owner_With_PIN;

   function Format_Six_Digits (Code : Unsigned_64; Valid : Boolean) return String is
      V       : Unsigned_64 := Code mod 1_000_000;
      Out_Str : String (1 .. 7) := "000 000";
   begin
      if not Valid then
         return "--- ---";
      end if;
      for Pos in reverse 1 .. 7 loop
         if Pos /= 4 then
            Out_Str (Pos) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
            V := V / 10;
         end if;
      end loop;
      return Out_Str;
   end Format_Six_Digits;

   function OS_Verify_Available return Boolean is (OS_Verify.Valid);
   function OS_Verify_Paired return Boolean is (OS_Verify.Paired);
   function OS_Verify_Code_Text return String is (Format_Six_Digits (OS_Verify.Code, OS_Verify.Valid));
   function OS_Verify_Seconds_Left return Natural is (OS_Verify.Secs);

   procedure Begin_OS_Seal_Pair (Use_SHA1 : Boolean; Base32_Seed : out String; Seed_Len : out Natural; OK : out Boolean) is
      Msg : Message :=
        (tag => (label => HWKey_Protocol.Op_OS_Verify_Begin_Pair, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => (if Use_SHA1 then 1 else 0), others => 0], senderDomain => <>);
      Call_OK : Boolean;
   begin
      Base32_Seed := [others => ' ']; Seed_Len := 0; OK := False;
      Pending_Seal := (others => <>);
      Loan_Call (Desktop_Endpoints.HWKey_Service, HWKey_Protocol.Reply_OK, True, 500, Msg, Call_OK);
      if not Call_OK then return; end if;
      declare
         N   : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Base32_Seed'Length)));
         Buf : String (1 .. 64) with Import, Address => Loan.Base;
      begin
         if N in 1 .. 64 then
            Base32_Seed (Base32_Seed'First .. Base32_Seed'First + N - 1) := Buf (1 .. N);
            Seed_Len := N;
            Pending_Seal :=
              (Valid => Msg.words (3) /= 0, Paired => False,
               Code  => Msg.words (1) mod 1_000_000,
               Secs  => Natural (Unsigned_64'Min (Msg.words (2), 30)),
               Sync  => DCA.No_Deadline);
            OK := True;
         end if;
         Buf := [others => ' ']; pragma Inspection_Point (Buf);
      end;
   end Begin_OS_Seal_Pair;

   procedure Refresh_Pending_OS_Seal (Now_Ms : Monotonic_Ms; Force : Boolean := False) is
   begin
      Poll_OS_Code (HWKey_Protocol.Op_OS_Verify_Pending_Code, Now_Ms, Force, Pending_Seal);
   end Refresh_Pending_OS_Seal;

   function Pending_OS_Seal_Available return Boolean is (Pending_Seal.Valid);
   function Pending_OS_Seal_Code_Text return String is (Format_Six_Digits (Pending_Seal.Code, Pending_Seal.Valid));
   function Pending_OS_Seal_Seconds_Left return Natural is (Pending_Seal.Secs);

   procedure Confirm_OS_Seal_Pair (Now_Ms : Monotonic_Ms; OK : out Boolean) is
      Msg : Message;
   begin
      HWKey_Call (HWKey_Protocol.Op_OS_Verify_Confirm_Pair, Timeout_Ms => 250, Msg => Msg, OK => OK);
      if OK then
         Pending_Seal := (others => <>);
         Refresh_OS_Verify (Now_Ms, Force => True);
      end if;
   end Confirm_OS_Seal_Pair;

   procedure Cancel_OS_Seal_Pair is
      Msg : Message;
      OK  : Boolean;
      pragma Unreferenced (OK);
   begin
      Pending_Seal := (others => <>);
      HWKey_Call (HWKey_Protocol.Op_OS_Verify_Cancel_Pair, Timeout_Ms => 250, Msg => Msg, OK => OK);
   end Cancel_OS_Seal_Pair;

   procedure Query_Authority
     (PID : Unsigned_64; Domain : DI.Domain_Identity; Snap : out DCA.Authority_Snapshot; OK : out Boolean)
   is
      Msg : Message := DCI.To_Message (DCA.Encode_Authority_Query ((Target_PID => PID, Target_Domain => Domain)));
   begin
      Snap := (others => <>);
      Loan_Call (Desktop_Endpoints.Process_Manager, DCA.Reply_Broker_OK, True, 250, Msg, OK);
      if OK then
         declare
            Src : DCA.Authority_Snapshot with Import, Address => Loan.Base;
         begin
            Snap := Src;
         end;
      end if;
   end Query_Authority;

   function Principal_Name (Kind : Unsigned_8) return String is
     (case Kind is
         when 0      => "System",
         when 1      => "Machine Owner",
         when 2      => "Admin User",
         when 3      => "Standard User",
         when 4      => "Autonomous Agent",
         when 5      => "Ephemeral Guest",
         when others => "Unknown");

   function Auth_Level_Name (Level : Unsigned_8) return String is
     (case Level is
         when 0      => "Unauthenticated",
         when 1      => "Password / PIN",
         when 2      => "Hardware Key",
         when 3      => "Federated MFA",
         when others => "Unknown");

   function Presence_Name (Pres : Unsigned_8) return String is
     (case Pres is
         when 0      => "Unattended",
         when 1      => "Remote",
         when 2      => "Local Keyboard",
         when 3      => "Local Touch",
         when others => "Unknown");

   function Trim_U64 (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_U64;

   function Network_Summary (Snap : DCA.Authority_Snapshot) return String is
      use type DCA.Authority_Flags;
      Net : constant Boolean := (Snap.Flags and DCA.Auth_Flag_Allow_Net) /= 0;
      LAN : constant Boolean := (Snap.Flags and DCA.Auth_Flag_Allow_LAN) /= 0;
      DNS : constant Boolean := (Snap.Flags and DCA.Auth_Flag_Allow_DNS) /= 0;
      Cap : constant String := Trim_U64 (Unsigned_64 (Snap.Max_Connections));
   begin
      if not Net then
         return "Offline (0 connections)";
      elsif LAN then
         return "Full + LAN" & (if DNS then " + DNS" else "") & " (max " & Cap & " conns)";
      else
         return "Public Web Only (no LAN" & (if DNS then ", DNS ok" else "") & ", max " & Cap & ")";
      end if;
   end Network_Summary;

   function Roles_Summary (Mask : Unsigned_32) return String is
      Buf : String (1 .. 96) := [others => ' '];
      Len : Natural := 0;
      procedure Add (Bit : Unsigned_32; Name : String) is
         Sep  : constant String := (if Len > 0 then ", " else "");
         Need : constant Natural := Sep'Length + Name'Length;
      begin
         if (Mask and Bit) /= 0 and then Len + Need <= Buf'Length then
            if Sep'Length > 0 then
               Buf (Len + 1 .. Len + Sep'Length) := Sep;
               Len := Len + Sep'Length;
            end if;
            Buf (Len + 1 .. Len + Name'Length) := Name;
            Len := Len + Name'Length;
         end if;
      end Add;
   begin
      Add (DCA.Role_Bit_Desktop, "Desktop");
      Add (DCA.Role_Bit_Filesystem, "FS");
      Add (DCA.Role_Bit_Netstack, "Net");
      Add (DCA.Role_Bit_Config, "Config");
      Add (DCA.Role_Bit_Secrets, "Secrets");
      Add (DCA.Role_Bit_Mixer, "Audio");
      Add (DCA.Role_Bit_Printer, "Print");
      Add (DCA.Role_Bit_Debug, "Debug");
      return (if Len = 0 then "None" else Buf (1 .. Len));
   end Roles_Summary;

   function Age_Summary (Started_Ms, Now_Ms : Unsigned_64) return String is
      Elapsed_S : Unsigned_64;
   begin
      if Started_Ms = 0 or else Now_Ms < Started_Ms then
         return "zone snapshot";
      end if;
      Elapsed_S := (Now_Ms - Started_Ms) / 1_000;
      if Elapsed_S < 60 then
         return Trim_U64 (Elapsed_S) & "s";
      elsif Elapsed_S < 3_600 then
         return Trim_U64 (Elapsed_S / 60) & "m " & Trim_U64 (Elapsed_S mod 60) & "s";
      else
         return Trim_U64 (Elapsed_S / 3_600) & "h " & Trim_U64 ((Elapsed_S / 60) mod 60) & "m";
      end if;
   end Age_Summary;

end Desktop_Trust_Domains;
