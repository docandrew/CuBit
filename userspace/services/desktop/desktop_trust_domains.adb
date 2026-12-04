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

   Flash_Src   : DI.Domain_Identity := DI.No_Domain;
   Flash_Dst   : DI.Domain_Identity := DI.No_Domain;
   Flash_Until : Monotonic_Ms := DCA.No_Deadline;

   Seat        : DSP.Seat_State := DSP.Initial_Owner_Seat;

   HWKey_Online : Boolean := False;
   HWKey_CCID   : Boolean := False;
   HWKey_PIV    : Boolean := False;
   HWKey_TOTP   : Boolean := False;

   procedure Refresh_HWKey is
      Msg : Message;
      Tag : MessageTag;
   begin
      if not CuBit.Handles.Valid (Desktop_Endpoints.HWKey_Service) then
         HWKey_Online := False;
         HWKey_CCID := False;
         HWKey_PIV := False;
         HWKey_TOTP := False;
         return;
      end if;
      Msg :=
        (tag => (label => HWKey_Protocol.Op_Status, length => 0,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [others => 0], senderDomain => <>);
      Tag := capCall (Desktop_Endpoints.HWKey_Service, Msg, Deadline_After (100));
      if Tag /= NULL_TAG and then Tag.label = HWKey_Protocol.Reply_OK then
         HWKey_Online := True;
         HWKey_CCID := (Msg.words (0) and HWKey_Protocol.Flag_CCID_Present) /= 0;
         HWKey_PIV  := (Msg.words (0) and HWKey_Protocol.Flag_PIV_Ready) /= 0;
         HWKey_TOTP := (Msg.words (0) and HWKey_Protocol.Flag_TOTP_Ready) /= 0;
      else
         HWKey_Online := False;
         HWKey_CCID := False;
         HWKey_PIV := False;
         HWKey_TOTP := False;
      end if;
   end Refresh_HWKey;

   procedure Ensure_Loan is
   begin
      if Loan_Tried then
         return;
      end if;
      Loan_Tried := True;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
   end Ensure_Loan;

   procedure Refresh (Now_Ms : Monotonic_Ms; Force : Boolean := False) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      N   : Unsigned_64;
   begin
      if not Force and then Last_Sync /= DCA.No_Deadline
        and then Now_Ms >= Last_Sync
        and then Now_Ms - Last_Sync < Refresh_Interval_Ms
      then
         return;
      end if;
      Ensure_Loan;
      if not Loan_OK then
         return;
      end if;
      Last_Sync := Now_Ms;
      Refresh_HWKey;
      Msg.tag := (label => DCA.Op_Domain_List, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Desktop_Endpoints.Process_Manager, Msg, Loan, Writable => True,
         Deadline => Deadline_After (250));
      if Tag.label /= DCA.Reply_Broker_OK then
         return;
      end if;
      N := Msg.words (0);
      if N > Unsigned_64 (Max_Cached_Domains) then
         N := Unsigned_64 (Max_Cached_Domains);
      end if;
      Cache_Count := Cached_Count (N);
      if Cache_Count > 0 then
         declare
            Wire : array (1 .. Cache_Count) of DCA.Trust_Map_Entry
              with Import, Address => Loan.Base;
         begin
            for I in 1 .. Cache_Count loop
               Cache (I) := Wire (I);
            end loop;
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
      if Info.Is_System then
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
         return "Owner";
      end if;
   end Seat_Chip_Text;

   function Seat_Chip_Color return Unsigned_32 is
   begin
      if DSP.Is_Guest_Active (Seat) then
         return 16#FF08_91B2#; --  Cyan Guest Zone accent
      else
         return 16#FF47_5569#; --  Calm slate for Local Owner
      end if;
   end Seat_Chip_Color;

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
      Notify_Procmgr_Seat (DI.System_Domain);
      if Revoke_Id /= DI.No_Domain and then Revoke_Id /= DI.System_Domain then
         Msg := DCI.To_Message (DCA.Encode_Domain_Target (DCA.Op_Domain_Revoke, Revoke_Id));
         Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (500));
      end if;
      Refresh (Now_Ms, Force => True);
   end Exit_Guest;

   function HWKey_Detected return Boolean is (HWKey_CCID);

   function HWKey_Status_Text return String is
   begin
      if HWKey_CCID and then HWKey_PIV then
         return "Security key ready — touch to unlock";
      elsif HWKey_CCID then
         return "USB security key detected";
      elsif HWKey_Online and then HWKey_TOTP then
         return "No key inserted · 2FA enrolled";
      elsif HWKey_Online then
         return "Insert security key or press Enter";
      else
         return "No security key detected";
      end if;
   end HWKey_Status_Text;

end Desktop_Trust_Domains;
