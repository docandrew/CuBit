------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Read-only Trust Map cache implementation (CTX-001, Slice 4).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Exceptions;
with CuBit.Domain_Control_IPC;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Canonical_Readers;
with CCL.Setting_Codecs.Trust_Zone;
with HWKey_Protocol;
with Desktop_Endpoints;

package body Desktop_Trust_Domains with SPARK_Mode => Off is
   package AW  renames Desktop_Async_Worker;
   package DCI renames CuBit.Domain_Control_IPC;
   use type DCA.Monotonic_Ms;
   use type DCA.Trust_Map_Flags;

   Refresh_Interval_Ms : constant Monotonic_Ms := 2_000;
   Flash_Duration_Ms   : constant Monotonic_Ms := 1_800;

   Handlers_Registered : Boolean := False;
   Stopped             : Boolean := False;

   --  Worker-owned loan (only accessed on Desktop_Async_Worker).
   Worker_Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Worker_Loan_Tried : Boolean := False;
   Worker_Loan_OK    : Boolean := False;

   --  Interactive-call loan (only accessed on the main compositor thread).
   Inter_Loan       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Inter_Loan_Tried : Boolean := False;
   Inter_Loan_OK    : Boolean := False;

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
   type Zone_Rule_Array is array (1 .. Max_Zone_Configs) of Zone_Category_Rule;
   Zone_Rules        : Zone_Rule_Array;
   Zone_Rules_Count  : Natural range 0 .. Max_Zone_Configs := 0;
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

   --  Queued async worker requests (guarded by AW.Lock / AW.Unlock)
   Want_Refresh      : Boolean := False;
   Want_Refresh_Time : Monotonic_Ms := 0;
   Want_OS_Verify    : Boolean := False;
   Want_OS_Time      : Monotonic_Ms := 0;
   Want_Pending_Seal : Boolean := False;
   Want_Pending_Time : Monotonic_Ms := 0;
   Want_Notify_Seat  : Boolean := False;
   Seat_Notify_Dom   : DI.Domain_Identity := DI.No_Domain;
   Want_Revoke_Dom   : Boolean := False;
   Revoke_Dom_Target : DI.Domain_Identity := DI.No_Domain;
   Want_Cancel_Seal  : Boolean := False;
   Want_Unlock_PIN   : Boolean := False;
   Unlock_Req_PIN    : String (1 .. 64) := [others => ASCII.NUL];
   Unlock_Req_Len    : Natural range 0 .. 64 := 0;
   Unlock_Req_Time   : Monotonic_Ms := 0;
   Unlock_Done       : Boolean := False;
   Unlock_Outcome    : PIN_Unlock_Outcome := PIN_Error;
   Unlock_Retries    : Natural := 0;
   Want_Enter_Guest  : Boolean := False;
   Guest_Req_Time    : Monotonic_Ms := 0;
   Guest_Done        : Boolean := False;
   Guest_Result_OK   : Boolean := False;
   Want_Begin_Seal   : Boolean := False;
   Begin_Seal_SHA1   : Boolean := False;
   Begin_Seal_Done   : Boolean := False;
   Begin_Seal_Seed   : String (1 .. 64) := [others => ' '];
   Begin_Seal_Len    : Natural range 0 .. 64 := 0;
   Begin_Seal_OK     : Boolean := False;
   Want_Confirm_Seal : Boolean := False;
   Confirm_Seal_Time : Monotonic_Ms := 0;
   Confirm_Seal_Done : Boolean := False;
   Confirm_Seal_OK   : Boolean := False;
   Want_Auth_Query   : Boolean := False;
   Auth_Query_PID    : Unsigned_64 := 0;
   Auth_Query_Dom    : DI.Domain_Identity := DI.No_Domain;
   Auth_Ready        : Boolean := False;
   Auth_Snap         : DCA.Authority_Snapshot := (others => <>);
   Auth_OK           : Boolean := False;
   Update_Ready      : Boolean := False;

   --  Worker-owned incremental refresh state (only accessed on Desktop_Async_Worker).
   type Refresh_Phase is
     (Phase_Idle,
      Phase_Zone_List,
      Phase_Zone_Read,
      Phase_HWKey,
      Phase_OS_Verify,
      Phase_Domain_List);

   type Zone_Key_Item is record
      Text   : String (1 .. 64) := [others => ' '];
      Length : Natural range 0 .. 64 := 0;
   end record;
   type Zone_Key_Array is array (1 .. Max_Zone_Configs) of Zone_Key_Item;

   Ref_Phase      : Refresh_Phase := Phase_Idle;
   Ref_Active_Ms  : Monotonic_Ms := 0;
   Zone_Keys      : Zone_Key_Array;
   Zone_Key_Count : Natural range 0 .. Max_Zone_Configs := 0;
   Zone_Key_Idx   : Positive := 1;
   Zone_Tmp_Rules : Zone_Rule_Array;
   Zone_Tmp_Count : Natural range 0 .. Max_Zone_Configs := 0;

   procedure Copy_Fixed (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Fixed;

   procedure HWKey_Call
     (Op : Unsigned_32; Len : Unsigned_8 := 0; W0 : Unsigned_64 := 0;
      Timeout_Ms : Unsigned_64 := 100; Msg : out Message; OK : out Boolean)
   is
      Tag : MessageTag;
   begin
      Msg := (tag => (label => Op, length => Len, protocol => 0, ipc => <>, reserved => 0),
              authorityTag => 0, words => [0 => W0, others => 0], senderDomain => <>);
      OK := False;
      if not CuBit.Handles.Valid (Desktop_Endpoints.HWKey_Service) then
         return;
      end if;
      Tag := capCall (Desktop_Endpoints.HWKey_Service, Msg, Deadline_After (Timeout_Ms));
      OK := Tag /= NULL_TAG and then Tag.label = HWKey_Protocol.Reply_OK;
   end HWKey_Call;

   procedure Worker_Ensure_Loan is
   begin
      if not Worker_Loan_Tried then
         Worker_Loan_Tried := True;
         CuBit.Memory_Loans.Create_Mapped (1, Worker_Loan, Worker_Loan_OK);
      end if;
   end Worker_Ensure_Loan;

   procedure Worker_Loan_Call
     (Endpoint : CuBit.Handles.Endpoint; Expected_Reply : Unsigned_32;
      Writable : Boolean; Timeout_Ms : Unsigned_64;
      Msg : in out Message; OK : out Boolean)
   is
      Tag : MessageTag;
   begin
      OK := False;
      Worker_Ensure_Loan;
      if not Worker_Loan_OK or else not CuBit.Handles.Valid (Endpoint) then
         return;
      end if;
      Tag := CuBit.Memory_Loans.Call_Lending
        (Endpoint, Msg, Worker_Loan, Writable => Writable, Deadline => Deadline_After (Timeout_Ms));
      OK := Tag /= NULL_TAG and then Tag.label = Expected_Reply;
   end Worker_Loan_Call;

   procedure Worker_Config_Loan_Call
     (Op : Unsigned_32; Key : String; Count : out Unsigned_64; OK : out Boolean)
   is
      Msg : Message := (tag => (label => Op, length => 4, protocol => 0, ipc => <>, reserved => 0),
                        authorityTag => 0, words => [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => 0],
                        senderDomain => <>);
      Buf : String (1 .. 4096) with Import, Address => Worker_Loan.Base;
   begin
      Count := 0;
      OK := False;
      Worker_Ensure_Loan;
      if not Worker_Loan_OK then
         return;
      end if;
      Buf := [others => ASCII.NUL];
      Buf (1 .. Key'Length) := Key;
      Worker_Loan_Call (Desktop_Endpoints.Config_Service, 16#F000#, True, 250, Msg, OK);
      if OK then
         Count := Msg.words (0);
      end if;
   end Worker_Config_Loan_Call;

   procedure Worker_Poll_OS_Code
     (Op : Unsigned_32; Now_Ms : Monotonic_Ms; S : out OS_Seal_Cache)
   is
      Msg : Message;
      OK  : Boolean;
   begin
      S := (Sync => Now_Ms, others => <>);
      HWKey_Call (Op, Len => 1, Msg => Msg, OK => OK);
      if OK then
         S.Valid  := (Msg.words (0) and HWKey_Protocol.OS_Verify_Flag_Valid) /= 0;
         S.Paired := (Msg.words (0) and HWKey_Protocol.OS_Verify_Flag_Paired) /= 0;
         S.Code   := Msg.words (1) mod 1_000_000;
         S.Secs   := Natural (Unsigned_64'Min (Msg.words (2), 30));
      end if;
   end Worker_Poll_OS_Code;

   procedure Worker_Notify_Seat (Target : DI.Domain_Identity) is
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
      if CuBit.Handles.Valid (Desktop_Endpoints.Process_Manager) then
         Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (250));
      end if;
   end Worker_Notify_Seat;

   function Has_Interactive_Pending_Locked return Boolean is
   begin
      return not Stopped
        and then (Want_Notify_Seat
                  or else Want_Revoke_Dom
                  or else Want_Cancel_Seal
                  or else Want_Unlock_PIN
                  or else Want_Enter_Guest
                  or else Want_Begin_Seal
                  or else Want_Confirm_Seal
                  or else Want_Auth_Query);
   end Has_Interactive_Pending_Locked;

   function Any_Interactive_Ready_Locked return Boolean is
   begin
      return Auth_Ready
        or else Unlock_Done
        or else Guest_Done
        or else Begin_Seal_Done
        or else Confirm_Seal_Done;
   end Any_Interactive_Ready_Locked;

   procedure Refresh_Interactive_Ready_Locked is
   begin
      AW.Set_Ready_Locked (AW.Job_Trust_Interactive, Any_Interactive_Ready_Locked);
   end Refresh_Interactive_Ready_Locked;

   function Has_Refresh_Pending_Locked return Boolean is
   begin
      return not Stopped
        and then (Want_Refresh
                  or else Want_OS_Verify
                  or else Want_Pending_Seal);
   end Has_Refresh_Pending_Locked;

   procedure Step_Trust_Interactive
     (More_Work   : out Boolean;
      Notify_Main : out Boolean)
   is
      Do_Notify     : Boolean := False;
      Notify_Dom    : DI.Domain_Identity := DI.No_Domain;
      Do_Revoke     : Boolean := False;
      Revoke_Dom    : DI.Domain_Identity := DI.No_Domain;
      Do_Cancel     : Boolean := False;
      Do_Unlock_PIN : Boolean := False;
      PIN_Copy      : String (1 .. 64) := [others => ASCII.NUL];
      PIN_Copy_Len  : Natural range 0 .. 64 := 0;
      PIN_Time      : Monotonic_Ms := 0;
      Enrolled_Snap : Natural := 0;
      Has_F2_Snap   : Boolean := False;
      Has_CCID_Snap : Boolean := False;
      Do_Guest      : Boolean := False;
      Guest_Time    : Monotonic_Ms := 0;
      Known_Guest   : DI.Domain_Identity := DI.No_Domain;
      Do_Begin_Seal : Boolean := False;
      Local_SHA1    : Boolean := False;
      Do_Conf_Seal  : Boolean := False;
      Conf_Time     : Monotonic_Ms := 0;
      Do_Auth_Q     : Boolean := False;
      Auth_PID      : Unsigned_64 := 0;
      Auth_Dom      : DI.Domain_Identity := DI.No_Domain;
      Did_Work      : Boolean := False;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if Stopped then
         Want_Notify_Seat := False;
         Want_Revoke_Dom := False;
         Want_Cancel_Seal := False;
         Want_Unlock_PIN := False;
         Unlock_Req_PIN := [others => ASCII.NUL];
         Unlock_Req_Len := 0;
         Want_Enter_Guest := False;
         Want_Begin_Seal := False;
         Want_Confirm_Seal := False;
         Want_Auth_Query := False;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, False);
         AW.Unlock;
         return;
      end if;

      if Want_Notify_Seat then
         Do_Notify := True;
         Notify_Dom := Seat_Notify_Dom;
         Want_Notify_Seat := False;
         Did_Work := True;
      elsif Want_Revoke_Dom then
         Do_Revoke := True;
         Revoke_Dom := Revoke_Dom_Target;
         Want_Revoke_Dom := False;
         Did_Work := True;
      elsif Want_Cancel_Seal then
         Do_Cancel := True;
         Want_Cancel_Seal := False;
         Did_Work := True;
      elsif Want_Unlock_PIN then
         Do_Unlock_PIN := True;
         PIN_Copy := Unlock_Req_PIN;
         PIN_Copy_Len := Unlock_Req_Len;
         PIN_Time := Unlock_Req_Time;
         Enrolled_Snap := HWKey_Enrolled;
         Has_F2_Snap := HWKey_FIDO2;
         Has_CCID_Snap := HWKey_CCID;
         Unlock_Req_PIN := [others => ASCII.NUL];
         Unlock_Req_Len := 0;
         Want_Unlock_PIN := False;
         Did_Work := True;
      elsif Want_Enter_Guest then
         Do_Guest := True;
         Guest_Time := Guest_Req_Time;
         Known_Guest := Seat.Guest_Root;
         Want_Enter_Guest := False;
         Did_Work := True;
      elsif Want_Begin_Seal then
         Do_Begin_Seal := True;
         Local_SHA1 := Begin_Seal_SHA1;
         Want_Begin_Seal := False;
         Did_Work := True;
      elsif Want_Confirm_Seal then
         Do_Conf_Seal := True;
         Conf_Time := Confirm_Seal_Time;
         Want_Confirm_Seal := False;
         Did_Work := True;
      elsif Want_Auth_Query then
         Do_Auth_Q := True;
         Auth_PID := Auth_Query_PID;
         Auth_Dom := Auth_Query_Dom;
         Want_Auth_Query := False;
         Did_Work := True;
      end if;
      AW.Set_Pending_Locked (AW.Job_Trust_Interactive, Has_Interactive_Pending_Locked);
      AW.Unlock;

      if not Did_Work then
         return;
      end if;

      begin
         if Do_Notify then
            Worker_Notify_Seat (Notify_Dom);
         elsif Do_Revoke
           and then Revoke_Dom /= DI.No_Domain
           and then Revoke_Dom /= DI.System_Domain
         then
            declare
               Msg : Message := DCI.To_Message
                 (DCA.Encode_Domain_Target (DCA.Op_Domain_Revoke, Revoke_Dom));
               Tag : MessageTag;
               pragma Unreferenced (Tag);
            begin
               if CuBit.Handles.Valid (Desktop_Endpoints.Process_Manager) then
                  Tag := capCall (Desktop_Endpoints.Process_Manager, Msg, Deadline_After (500));
               end if;
            end;
         elsif Do_Cancel then
            declare
               Msg : Message;
               OK  : Boolean;
               pragma Warnings (Off, OK);
            begin
               HWKey_Call (HWKey_Protocol.Op_OS_Verify_Cancel_Pair, Timeout_Ms => 250, Msg => Msg, OK => OK);
            end;
         elsif Do_Unlock_PIN then
            declare
               Res_Outcome : PIN_Unlock_Outcome := PIN_Error;
               Res_Retries : Natural := 0;
               Try_PIV     : Boolean := Has_CCID_Snap;
               Msg         : Message;
               Tag         : MessageTag;
            begin
               if PIN_Copy_Len = 0 then
                  Try_PIV := False;
                  if Enrolled_Snap = 0 then
                     Res_Outcome := PIN_Unlocked_Local_Fallback;
                  else
                     Res_Outcome := PIN_Denied_Bad_PIN;
                  end if;
               elsif not CuBit.Handles.Valid (Desktop_Endpoints.HWKey_Service) then
                  Try_PIV := False;
                  Res_Outcome := PIN_Error;
               else
                  if Has_F2_Snap then
                     declare
                        F_Len : constant Natural :=
                          Natural'Min (PIN_Copy_Len, HWKey_Protocol.Max_FIDO2_PIN_Len);
                     begin
                        if F_Len < 4 then
                           Try_PIV := False;
                           Res_Outcome := PIN_Denied_Bad_PIN;
                        else
                           Worker_Ensure_Loan;
                           if not Worker_Loan_OK then
                              Try_PIV := False;
                           else
                              declare
                                 Loan_PIN : String (1 .. F_Len) with Import, Address => Worker_Loan.Base;
                              begin
                                 Loan_PIN := PIN_Copy (1 .. F_Len);
                              end;
                              Msg :=
                                (tag => (label => HWKey_Protocol.Op_FIDO2_Unlock, length => 2,
                                         protocol => 0, ipc => <>, reserved => 0),
                                 authorityTag => 0,
                                 words => [0 => DI.To_Word (DI.No_Domain),
                                           1 => Unsigned_64 (F_Len), others => 0],
                                 senderDomain => <>);
                              Tag := CuBit.Memory_Loans.Call_Lending
                                (Desktop_Endpoints.HWKey_Service, Msg, Worker_Loan,
                                 Writable => False, Deadline => Deadline_After (15_000));
                              declare
                                 Loan_PIN : String (1 .. F_Len) with Import, Address => Worker_Loan.Base;
                              begin
                                 Loan_PIN := [others => ' '];
                                 pragma Inspection_Point (Loan_PIN);
                              end;
                              if Tag = NULL_TAG or else Tag.label /= HWKey_Protocol.Reply_OK then
                                 Try_PIV := False;
                              else
                                 Res_Retries := Natural (Unsigned_64'Min (Msg.words (1), 99));
                                 if Msg.words (0) = HWKey_Protocol.FIDO2_OK then
                                    Try_PIV := False;
                                    Res_Outcome := PIN_Unlocked_HWKey;
                                 elsif Msg.words (0) = HWKey_Protocol.FIDO2_Bad_PIN then
                                    Try_PIV := False;
                                    Res_Outcome := PIN_Denied_Bad_PIN;
                                 elsif Msg.words (0) = HWKey_Protocol.FIDO2_PIN_Blocked then
                                    Try_PIV := False;
                                    Res_Outcome := PIN_Denied_Blocked;
                                 elsif Msg.words (0) = HWKey_Protocol.FIDO2_PIN_Not_Set then
                                    if not Has_CCID_Snap then
                                       Try_PIV := False;
                                       Res_Outcome := PIN_Not_Set;
                                    end if;
                                 else
                                    Try_PIV := False;
                                 end if;
                              end if;
                           end if;
                        end if;
                     end;
                  end if;

                  if Try_PIV then
                     declare
                        PIN_Packed : Unsigned_64 := 0;
                        P_Len      : constant Natural := Natural'Min (PIN_Copy_Len, 8);
                     begin
                        for I in 0 .. P_Len - 1 loop
                           PIN_Packed := PIN_Packed or Shift_Left
                             (Unsigned_64 (Character'Pos (PIN_Copy (1 + I))), I * 8);
                        end loop;
                        Msg :=
                          (tag => (label => HWKey_Protocol.Op_Unlock_PIV, length => 4,
                                   protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0,
                           words => [0 => DI.To_Word (DI.No_Domain), 1 => 16#9A#,
                                     2 => Unsigned_64 (P_Len), 3 => PIN_Packed],
                           senderDomain => <>);
                        PIN_Packed := 0;
                        pragma Inspection_Point (PIN_Packed);
                        Tag := capCall (Desktop_Endpoints.HWKey_Service, Msg, Deadline_After (6_500));
                        declare
                           St_Pos : constant Unsigned_64 := Msg.words (0);
                        begin
                           Msg.words := [others => 0];
                           pragma Inspection_Point (Msg);
                           if Tag /= NULL_TAG and then Tag.label = HWKey_Protocol.Reply_OK then
                              if St_Pos = HWKey_Protocol.Unlock_Granted then
                                 Res_Outcome := PIN_Unlocked_HWKey;
                              elsif St_Pos = HWKey_Protocol.Unlock_Unknown_Key then
                                 Res_Outcome := PIN_Denied_Not_Enrolled;
                              else
                                 Res_Outcome := PIN_Denied_Bad_PIN;
                              end if;
                           end if;
                        end;
                     end;
                  end if;
               end if;

               PIN_Copy := [others => ASCII.NUL];
               PIN_Copy_Len := 0;
               pragma Inspection_Point (PIN_Copy);

               AW.Lock;
               if not Stopped then
                  if Res_Outcome = PIN_Unlocked_HWKey
                    or else Res_Outcome = PIN_Unlocked_Local_Fallback
                  then
                     DSP.Unlock_Owner (Seat);
                     Last_Sync := PIN_Time;
                     Seat_Notify_Dom := DI.System_Domain;
                     Want_Notify_Seat := True;
                     Want_Refresh := True;
                     Want_Refresh_Time := PIN_Time;
                     AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
                  end if;
                  Unlock_Outcome := Res_Outcome;
                  Unlock_Retries := Res_Retries;
                  Unlock_Done := True;
                  Update_Ready := True;
                  Refresh_Interactive_Ready_Locked;
                  Notify_Main := True;
               end if;
               AW.Unlock;
            end;
         elsif Do_Guest then
            declare
               Guest_Id : DI.Domain_Identity := DI.No_Domain;
               Guest_OK : Boolean := False;
               Msg      : Message := NULL_MESSAGE;
               Tag      : MessageTag;
            begin
               if Known_Guest /= DI.No_Domain then
                  Guest_Id := Known_Guest;
                  Guest_OK := True;
               elsif CuBit.Handles.Valid (Desktop_Endpoints.Process_Manager) then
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
                  if Tag.label = DCA.Reply_Broker_OK then
                     Guest_Id := DI.From_Word (Msg.words (0));
                     if Guest_Id /= DI.No_Domain and then Guest_Id /= DI.System_Domain then
                        Guest_OK := True;
                     end if;
                  end if;
               end if;

               AW.Lock;
               if not Stopped then
                  if Guest_OK then
                     DSP.Enter_Guest (Seat, Guest_Id);
                     Last_Sync := Guest_Time;
                     Seat_Notify_Dom := Guest_Id;
                     Want_Notify_Seat := True;
                     Want_Refresh := True;
                     Want_Refresh_Time := Guest_Time;
                     AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
                  end if;
                  Guest_Result_OK := Guest_OK;
                  Guest_Done := True;
                  Update_Ready := True;
                  Refresh_Interactive_Ready_Locked;
                  Notify_Main := True;
               end if;
               AW.Unlock;
            end;
         elsif Do_Begin_Seal then
            declare
               Msg        : Message :=
                 (tag => (label => HWKey_Protocol.Op_OS_Verify_Begin_Pair, length => 1,
                          protocol => 0, ipc => <>, reserved => 0),
                  authorityTag => 0, words => [0 => (if Local_SHA1 then 1 else 0), others => 0],
                  senderDomain => <>);
               Call_OK    : Boolean := False;
               Local_Seed : String (1 .. 64) := [others => ' '];
               Local_Len  : Natural range 0 .. 64 := 0;
               Local_OK   : Boolean := False;
               New_Pend   : OS_Seal_Cache := (others => <>);
            begin
               Worker_Loan_Call
                 (Desktop_Endpoints.HWKey_Service, HWKey_Protocol.Reply_OK, True, 500, Msg, Call_OK);
               if Call_OK then
                  declare
                     N_Len : constant Natural :=
                       Natural (Unsigned_64'Min (Msg.words (0), 64));
                     Buf : String (1 .. 64) with Import, Address => Worker_Loan.Base;
                  begin
                     if N_Len in 1 .. 64 then
                        Local_Seed (1 .. N_Len) := Buf (1 .. N_Len);
                        Local_Len := N_Len;
                        New_Pend :=
                          (Valid  => Msg.words (3) /= 0,
                           Paired => False,
                           Code   => Msg.words (1) mod 1_000_000,
                           Secs   => Natural (Unsigned_64'Min (Msg.words (2), 30)),
                           Sync   => DCA.No_Deadline);
                        Local_OK := True;
                     end if;
                     Buf := [others => ' '];
                     pragma Inspection_Point (Buf);
                  end;
               end if;

               AW.Lock;
               if not Stopped then
                  Begin_Seal_Seed := Local_Seed;
                  Begin_Seal_Len := Local_Len;
                  Begin_Seal_OK := Local_OK;
                  if Local_OK then
                     Pending_Seal := New_Pend;
                  else
                     Pending_Seal := (others => <>);
                  end if;
                  Begin_Seal_Done := True;
                  Update_Ready := True;
                  Refresh_Interactive_Ready_Locked;
                  Notify_Main := True;
               end if;
               AW.Unlock;
               Local_Seed := [others => ' '];
               pragma Inspection_Point (Local_Seed);
            end;
         elsif Do_Conf_Seal then
            declare
               Msg     : Message;
               Call_OK : Boolean := False;
            begin
               HWKey_Call
                 (HWKey_Protocol.Op_OS_Verify_Confirm_Pair,
                  Timeout_Ms => 250, Msg => Msg, OK => Call_OK);
               AW.Lock;
               if not Stopped then
                  if Call_OK then
                     Pending_Seal := (others => <>);
                     OS_Verify.Sync := Conf_Time;
                     Want_OS_Verify := True;
                     Want_OS_Time := Conf_Time;
                     AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
                  end if;
                  Confirm_Seal_OK := Call_OK;
                  Confirm_Seal_Done := True;
                  Update_Ready := True;
                  Refresh_Interactive_Ready_Locked;
                  Notify_Main := True;
               end if;
               AW.Unlock;
            end;
         elsif Do_Auth_Q then
            declare
               Msg  : Message := DCI.To_Message
                 (DCA.Encode_Authority_Query ((Target_PID => Auth_PID, Target_Domain => Auth_Dom)));
               OK   : Boolean := False;
               Snap : DCA.Authority_Snapshot := (others => <>);
            begin
               Worker_Loan_Call
                 (Desktop_Endpoints.Process_Manager, DCA.Reply_Broker_OK, True, 250, Msg, OK);
               if OK then
                  declare
                     Src : DCA.Authority_Snapshot with Import, Address => Worker_Loan.Base;
                  begin
                     Snap := Src;
                  end;
               end if;
               AW.Lock;
               if not Stopped then
                  Auth_Snap := Snap;
                  Auth_OK := OK;
                  Auth_Ready := True;
                  Update_Ready := True;
                  Refresh_Interactive_Ready_Locked;
                  Notify_Main := True;
               end if;
               AW.Unlock;
            end;
         end if;
      exception
         when E : others =>
            PIN_Copy := [others => ASCII.NUL];
            pragma Inspection_Point (PIN_Copy);
            begin
               debugPrint
                 ("desktop: trust interactive worker exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;

      AW.Lock;
      More_Work := Has_Interactive_Pending_Locked;
      AW.Set_Pending_Locked (AW.Job_Trust_Interactive, More_Work);
      AW.Unlock;
   end Step_Trust_Interactive;

   procedure Step_Trust_Refresh
     (More_Work   : out Boolean;
      Notify_Main : out Boolean)
   is
      Do_Pend_Seal : Boolean := False;
      Pend_Time    : Monotonic_Ms := 0;
      Do_OS_Verify : Boolean := False;
      OS_Time      : Monotonic_Ms := 0;
      Need_Zones   : Boolean := False;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      if Stopped then
         Want_Refresh := False;
         Want_OS_Verify := False;
         Want_Pending_Seal := False;
         AW.Set_Pending_Locked (AW.Job_Trust_Refresh, False);
         AW.Unlock;
         Ref_Phase := Phase_Idle;
         return;
      end if;

      if Want_Pending_Seal then
         Do_Pend_Seal := True;
         Pend_Time := Want_Pending_Time;
         Want_Pending_Seal := False;
      elsif Ref_Phase = Phase_Idle then
         if Want_Refresh then
            Want_Refresh := False;
            Want_OS_Verify := False;
            Need_Zones := not Zone_Rules_Loaded;
            Ref_Active_Ms := Want_Refresh_Time;
            Ref_Phase := (if Need_Zones then Phase_Zone_List else Phase_HWKey);
         elsif Want_OS_Verify then
            Do_OS_Verify := True;
            OS_Time := Want_OS_Time;
            Want_OS_Verify := False;
         end if;
      end if;
      AW.Unlock;

      begin
         if Do_Pend_Seal then
            declare
               Pend_Snap : OS_Seal_Cache;
            begin
               Worker_Poll_OS_Code (HWKey_Protocol.Op_OS_Verify_Pending_Code, Pend_Time, Pend_Snap);
               AW.Lock;
               if not Stopped then
                  Pending_Seal := Pend_Snap;
                  Update_Ready := True;
                  AW.Set_Ready_Locked (AW.Job_Trust_Refresh, True);
                  Notify_Main := True;
               end if;
               AW.Unlock;
            end;
         elsif Do_OS_Verify then
            declare
               OS_Snap : OS_Seal_Cache;
            begin
               Worker_Poll_OS_Code (HWKey_Protocol.Op_OS_Verify_Code, OS_Time, OS_Snap);
               AW.Lock;
               if not Stopped then
                  OS_Verify := OS_Snap;
                  Update_Ready := True;
                  AW.Set_Ready_Locked (AW.Job_Trust_Refresh, True);
                  Notify_Main := True;
               end if;
               AW.Unlock;
            end;
         else
            case Ref_Phase is
               when Phase_Idle =>
                  null;

               when Phase_Zone_List =>
                  Zone_Key_Count := 0;
                  Zone_Key_Idx := 1;
                  Zone_Tmp_Count := 0;
                  Worker_Ensure_Loan;
                  if Worker_Loan_OK
                    and then CuBit.Handles.Valid (Desktop_Endpoints.Config_Service)
                  then
                     declare
                        Buf    : String (1 .. 4096) with Import, Address => Worker_Loan.Base;
                        Cfg_N  : Unsigned_64 := 0;
                        Cfg_OK : Boolean := False;
                        Pos    : Positive := 1;
                        First  : Positive;
                     begin
                        Worker_Config_Loan_Call (16#0603#, "trust.zone.", Cfg_N, Cfg_OK);
                        if Cfg_OK and then Cfg_N <= 256 then
                           for I in 1 .. Natural (Cfg_N) loop
                              First := Pos;
                              while Pos <= Buf'Last and then Buf (Pos) /= ASCII.NUL loop
                                 Pos := Pos + 1;
                              end loop;
                              exit when Pos > Buf'Last or else Pos = First;
                              if Zone_Key_Count < Max_Zone_Configs and then Pos - First in 1 .. 64 then
                                 Zone_Key_Count := Zone_Key_Count + 1;
                                 Copy_Fixed
                                   (Zone_Keys (Zone_Key_Count).Text,
                                    Zone_Keys (Zone_Key_Count).Length,
                                    Buf (First .. Pos - 1));
                              end if;
                              exit when Pos = Buf'Last;
                              Pos := Pos + 1;
                           end loop;
                           for I in 2 .. Zone_Key_Count loop
                              declare
                                 Cur : constant Zone_Key_Item := Zone_Keys (I);
                                 J   : Natural := I;
                              begin
                                 while J > 1
                                   and then Zone_Keys (J - 1).Text (1 .. Zone_Keys (J - 1).Length) >
                                            Cur.Text (1 .. Cur.Length)
                                 loop
                                    Zone_Keys (J) := Zone_Keys (J - 1);
                                    J := J - 1;
                                 end loop;
                                 Zone_Keys (J) := Cur;
                              end;
                           end loop;
                           if Zone_Key_Count > 0 then
                              Ref_Phase := Phase_Zone_Read;
                           else
                              AW.Lock;
                              if not Stopped then
                                 Zone_Rules_Count := 0;
                                 Zone_Rules_Loaded := True;
                              end if;
                              AW.Unlock;
                              Ref_Phase := Phase_HWKey;
                           end if;
                        else
                           Ref_Phase := Phase_HWKey;
                        end if;
                     end;
                  else
                     Ref_Phase := Phase_HWKey;
                  end if;

               when Phase_Zone_Read =>
                  if Zone_Key_Idx <= Zone_Key_Count then
                     Worker_Ensure_Loan;
                     if Worker_Loan_OK
                       and then CuBit.Handles.Valid (Desktop_Endpoints.Config_Service)
                     then
                        declare
                           package TZ renames CCL.Setting_Codecs.Trust_Zone;
                           package CR renames CuBit.Canonical_Readers;
                           Buf    : String (1 .. 4096) with Import, Address => Worker_Loan.Base;
                           Cfg_N  : Unsigned_64 := 0;
                           Cfg_OK : Boolean := False;
                        begin
                           Worker_Config_Loan_Call
                             (16#0600#,
                              Zone_Keys (Zone_Key_Idx).Text (1 .. Zone_Keys (Zone_Key_Idx).Length),
                              Cfg_N, Cfg_OK);
                           if Cfg_OK and then Cfg_N in 1 .. 4096 then
                              declare
                                 Cfg : TZ.Trust_Zone_Value;
                                 OK  : Boolean := False;
                              begin
                                 TZ.Decode (Buf (1 .. Positive (Cfg_N)), Cfg, OK);
                                 if OK and then not Cfg.template
                                   and then Zone_Tmp_Count < Max_Zone_Configs
                                 then
                                    declare
                                       Lbl : constant String := CR.Image (Cfg.label);
                                       Cat : constant String := CR.Image (Cfg.categories);
                                    begin
                                       if Lbl'Length > 0 then
                                          Zone_Tmp_Count := Zone_Tmp_Count + 1;
                                          Copy_Fixed
                                            (Zone_Tmp_Rules (Zone_Tmp_Count).Label,
                                             Zone_Tmp_Rules (Zone_Tmp_Count).Label_Len, Lbl);
                                          Copy_Fixed
                                            (Zone_Tmp_Rules (Zone_Tmp_Count).Categories,
                                             Zone_Tmp_Rules (Zone_Tmp_Count).Cat_Len, Cat);
                                          Zone_Tmp_Rules (Zone_Tmp_Count).Is_Default := Cfg.default;
                                       end if;
                                    end;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;
                     Zone_Key_Idx := Zone_Key_Idx + 1;
                  end if;
                  if Zone_Key_Idx > Zone_Key_Count then
                     AW.Lock;
                     if not Stopped then
                        Zone_Rules := Zone_Tmp_Rules;
                        Zone_Rules_Count := Zone_Tmp_Count;
                        Zone_Rules_Loaded := True;
                     end if;
                     AW.Unlock;
                     Ref_Phase := Phase_HWKey;
                  end if;

               when Phase_HWKey =>
                  declare
                     HW_Msg : Message;
                     HW_OK  : Boolean;
                  begin
                     HWKey_Call (HWKey_Protocol.Op_Status, Msg => HW_Msg, OK => HW_OK);
                     AW.Lock;
                     if not Stopped then
                        HWKey_Online := HW_OK;
                        HWKey_CCID := HW_OK and then (HW_Msg.words (0) and HWKey_Protocol.Flag_CCID_Present) /= 0;
                        HWKey_PIV := HW_OK and then (HW_Msg.words (0) and HWKey_Protocol.Flag_PIV_Ready) /= 0;
                        HWKey_FIDO2 := HW_OK and then (HW_Msg.words (0) and HWKey_Protocol.Flag_FIDO2_Present) /= 0;
                        HWKey_FIDO2_Ready := HW_OK and then (HW_Msg.words (0) and HWKey_Protocol.Flag_FIDO2_Ready) /= 0;
                        HWKey_TOTP := HW_OK and then (HW_Msg.words (0) and HWKey_Protocol.Flag_TOTP_Ready) /= 0;
                        HWKey_Enrolled := (if HW_OK then Natural (Shift_Right (HW_Msg.words (0), 8) and 16#FF#) else 0);
                     end if;
                     AW.Unlock;
                     Ref_Phase := Phase_OS_Verify;
                  end;

               when Phase_OS_Verify =>
                  declare
                     OS_Snap : OS_Seal_Cache;
                  begin
                     Worker_Poll_OS_Code (HWKey_Protocol.Op_OS_Verify_Code, Ref_Active_Ms, OS_Snap);
                     AW.Lock;
                     if not Stopped then
                        OS_Verify := OS_Snap;
                     end if;
                     AW.Unlock;
                     Ref_Phase := Phase_Domain_List;
                  end;

               when Phase_Domain_List =>
                  declare
                     Dom_Msg   : Message := NULL_MESSAGE;
                     Dom_OK    : Boolean := False;
                     New_Cache : Cached_Array := [others => (others => <>)];
                     New_Count : Cached_Count := 0;
                  begin
                     Dom_Msg.tag := (label => DCA.Op_Domain_List, length => 0,
                                     protocol => 0, ipc => <>, reserved => 0);
                     Worker_Loan_Call
                       (Desktop_Endpoints.Process_Manager, DCA.Reply_Broker_OK, True, 250, Dom_Msg, Dom_OK);
                     if Dom_OK then
                        New_Count := Cached_Count
                          (Unsigned_64'Min (Dom_Msg.words (0), Unsigned_64 (Max_Cached_Domains)));
                        if New_Count > 0 then
                           declare
                              Wire : array (1 .. New_Count) of DCA.Trust_Map_Entry
                                with Import, Address => Worker_Loan.Base;
                           begin
                              for I in 1 .. New_Count loop
                                 New_Cache (I) := Wire (I);
                              end loop;
                           end;
                        end if;
                     end if;
                     AW.Lock;
                     if not Stopped then
                        if Dom_OK then
                           Cache := New_Cache;
                           Cache_Count := New_Count;
                        end if;
                        Update_Ready := True;
                        AW.Set_Ready_Locked (AW.Job_Trust_Refresh, True);
                        Notify_Main := True;
                     end if;
                     AW.Unlock;
                     Ref_Phase := Phase_Idle;
                  end;
            end case;
         end if;
      exception
         when E : others =>
            Ref_Phase := Phase_Idle;
            begin
               debugPrint
                 ("desktop: trust domains worker exception: " &
                  Ada.Exceptions.Exception_Information (E) & ASCII.LF);
            exception
               when others =>
                  null;
            end;
      end;

      AW.Lock;
      if Stopped then
         Ref_Phase := Phase_Idle;
         More_Work := False;
      else
         More_Work := Ref_Phase /= Phase_Idle or else Has_Refresh_Pending_Locked;
      end if;
      AW.Set_Pending_Locked (AW.Job_Trust_Refresh, More_Work);
      AW.Unlock;
   end Step_Trust_Refresh;

   procedure Ensure_Registered_Locked is
   begin
      if not Handlers_Registered then
         AW.Register_Handler_Locked (AW.Job_Trust_Interactive, Step_Trust_Interactive'Access);
         AW.Register_Handler_Locked (AW.Job_Trust_Refresh, Step_Trust_Refresh'Access);
         Handlers_Registered := True;
      end if;
      Stopped := False;
   end Ensure_Registered_Locked;

   procedure Start_Worker is
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      AW.Unlock;
      AW.Start;
   end Start_Worker;

   procedure Stop_Worker is
   begin
      AW.Lock;
      Stopped := True;
      Want_Refresh := False;
      Want_OS_Verify := False;
      Want_Pending_Seal := False;
      Want_Notify_Seat := False;
      Want_Revoke_Dom := False;
      Want_Cancel_Seal := False;
      Want_Unlock_PIN := False;
      Unlock_Req_PIN := [others => ASCII.NUL];
      Unlock_Req_Len := 0;
      Unlock_Done := False;
      Want_Enter_Guest := False;
      Guest_Done := False;
      Want_Begin_Seal := False;
      Begin_Seal_Seed := [others => ' '];
      Begin_Seal_Len := 0;
      Begin_Seal_Done := False;
      Want_Confirm_Seal := False;
      Confirm_Seal_Done := False;
      Want_Auth_Query := False;
      Update_Ready := False;
      Auth_Ready := False;
      AW.Set_Pending_Locked (AW.Job_Trust_Interactive, False);
      AW.Set_Pending_Locked (AW.Job_Trust_Refresh, False);
      AW.Set_Ready_Locked (AW.Job_Trust_Interactive, False);
      AW.Set_Ready_Locked (AW.Job_Trust_Refresh, False);
      AW.Unlock;
   end Stop_Worker;

   function Has_Ready return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Update_Ready or else Any_Interactive_Ready_Locked;
      AW.Unlock;
      return Result;
   end Has_Ready;

   function Take_Update return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Update_Ready;
      Update_Ready := False;
      AW.Set_Ready_Locked (AW.Job_Trust_Refresh, False);
      AW.Unlock;
      return Result;
   end Take_Update;

   procedure Refresh (Now_Ms : Monotonic_Ms; Force : Boolean := False) is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      if not Stopped then
         if Force
           or else Last_Sync = DCA.No_Deadline
           or else Now_Ms < Last_Sync
           or else Now_Ms - Last_Sync >= Refresh_Interval_Ms
         then
            Last_Sync := Now_Ms;
            Want_Refresh := True;
            Want_Refresh_Time := Now_Ms;
            AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
            Need_Sig := True;
         end if;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Refresh;

   procedure Refresh_OS_Verify (Now_Ms : Monotonic_Ms; Force : Boolean := False) is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      if not Stopped then
         if Force
           or else OS_Verify.Sync = DCA.No_Deadline
           or else Now_Ms < OS_Verify.Sync
           or else Now_Ms - OS_Verify.Sync >= 900
         then
            OS_Verify.Sync := Now_Ms;
            Want_OS_Verify := True;
            Want_OS_Time := Now_Ms;
            AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
            Need_Sig := True;
         end if;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Refresh_OS_Verify;

   procedure Refresh_Pending_OS_Seal (Now_Ms : Monotonic_Ms; Force : Boolean := False) is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      if not Stopped then
         if Force
           or else Pending_Seal.Sync = DCA.No_Deadline
           or else Now_Ms < Pending_Seal.Sync
           or else Now_Ms - Pending_Seal.Sync >= 900
         then
            Pending_Seal.Sync := Now_Ms;
            Want_Pending_Seal := True;
            Want_Pending_Time := Now_Ms;
            AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
            Need_Sig := True;
         end if;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Refresh_Pending_OS_Seal;

   ---------------------------------------------------------------------------
   --  Internal _Locked readers (caller holds AW.Lock)
   ---------------------------------------------------------------------------
   function Is_Non_System (Id : DI.Domain_Identity) return Boolean is
     (Id /= DI.No_Domain and then Id /= DI.System_Domain);

   function Info_Of_Locked (Id : DI.Domain_Identity) return Domain_Info is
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
      Res.Known := False;
      Res.Is_System := False;
      Res.Shielded := True;
      Res.Accent_RGB := 16#00D9_7706#;
      Res.Label (1 .. 6) := "Domain";
      Res.Label_Len := 6;
      return Res;
   end Info_Of_Locked;

   function Root_Of_Locked (Id : DI.Domain_Identity) return DI.Domain_Identity is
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
   end Root_Of_Locked;

   function Surface_Visible_Locked (Owner_Domain : DI.Domain_Identity) return Boolean is
      Dom  : constant DI.Domain_Identity :=
        (if Owner_Domain = DI.No_Domain then DI.System_Domain else Owner_Domain);
      Root : constant DI.Domain_Identity := Root_Of_Locked (Dom);
   begin
      return DSP.Surface_Visible (Seat, Dom, Root);
   end Surface_Visible_Locked;

   function Is_Launchable_Zone_Locked (E : DCA.Trust_Map_Entry) return Boolean is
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
      if Parent /= DI.No_Domain and then Parent /= DI.System_Domain then
         return False;
      end if;
      return Surface_Visible_Locked (Dom)
        and then E.Label_Len > 0
        and then E.Label_Len <= Unsigned_8 (DCA.Max_Label_Bytes);
   end Is_Launchable_Zone_Locked;

   function Find_Zone_By_Label_Locked (Label : String) return DI.Domain_Identity is
   begin
      if Label'Length = 0 then
         return DI.No_Domain;
      end if;
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone_Locked (Cache (I)) then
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
   end Find_Zone_By_Label_Locked;

   function Contains_Token (List : String; Wanted : String) return Boolean is
      Pos         : Integer := List'First;
      Start, Stop : Integer;
      function Low (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
      function Is_Sep (C : Character) return Boolean is (C in ' ' | ',' | ASCII.HT);
      function Same_CI (A, B : String) return Boolean is
        (A'Length = B'Length
         and then (for all K in 0 .. A'Length - 1 => Low (A (A'First + K)) = Low (B (B'First + K))));
   begin
      if List'Length = 0 or else Wanted'Length = 0 then
         return False;
      end if;
      while Pos <= List'Last loop
         while Pos < List'Last and then Is_Sep (List (Pos)) loop
            Pos := Pos + 1;
         end loop;
         exit when Is_Sep (List (Pos));
         Start := Pos;
         Stop := Pos;
         while Stop < List'Last and then not Is_Sep (List (Stop + 1)) loop
            Stop := Stop + 1;
         end loop;
         if Same_CI (List (Start .. Stop), Wanted) then
            return True;
         end if;
         exit when Stop = List'Last;
         Pos := Stop + 1;
      end loop;
      return False;
   end Contains_Token;

   function Default_Desktop_Zone_Locked return DI.Domain_Identity is
      Wildcard_Match : DI.Domain_Identity := DI.No_Domain;
      D              : DI.Domain_Identity;
   begin
      for I in 1 .. Zone_Rules_Count loop
         declare
            R   : Zone_Category_Rule renames Zone_Rules (I);
            Lbl : constant String := R.Label (1 .. R.Label_Len);
         begin
            if R.Is_Default then
               D := Find_Zone_By_Label_Locked (Lbl);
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
               Wildcard_Match := Find_Zone_By_Label_Locked (Lbl);
            end if;
         end;
      end loop;
      if Wildcard_Match /= DI.No_Domain then
         return Wildcard_Match;
      end if;
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone_Locked (Cache (I)) then
            return DI.From_Word (Cache (I).Domain_Word);
         end if;
      end loop;
      return DI.No_Domain;
   end Default_Desktop_Zone_Locked;

   function Needs_Boundary_Chrome_Locked (Id : DI.Domain_Identity) return Boolean is
      Info : constant Domain_Info := Info_Of_Locked (Id);
      Def  : constant DI.Domain_Identity := Default_Desktop_Zone_Locked;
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
   end Needs_Boundary_Chrome_Locked;

   function Label_Text_Locked (Id : DI.Domain_Identity) return String is
      Info : constant Domain_Info := Info_Of_Locked (Id);
   begin
      if Info.Label_Len = 0 then
         return "Domain";
      end if;
      return String (Info.Label (1 .. Info.Label_Len));
   end Label_Text_Locked;

   ---------------------------------------------------------------------------
   --  Public O(1) non-blocking read queries (AW.Lock-guarded)
   ---------------------------------------------------------------------------
   function Info_Of (Id : DI.Domain_Identity) return Domain_Info is
      Res : Domain_Info;
   begin
      AW.Lock;
      Res := Info_Of_Locked (Id);
      AW.Unlock;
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
      Need : Boolean;
      Info : Domain_Info;
   begin
      AW.Lock;
      Need := Needs_Boundary_Chrome_Locked (Id);
      Info := Info_Of_Locked (Id);
      AW.Unlock;
      if not Need then
         return "";
      end if;
      declare
         Base : constant String :=
           (if Info.Label_Len = 0 then "Domain" else String (Info.Label (1 .. Info.Label_Len)));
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
      AW.Lock;
      Entries := Cache;
      Count := Cache_Count;
      AW.Unlock;
   end Snapshot;

   function Find_Zone_By_Label (Label : String) return DI.Domain_Identity is
      Res : DI.Domain_Identity;
   begin
      AW.Lock;
      Res := Find_Zone_By_Label_Locked (Label);
      AW.Unlock;
      return Res;
   end Find_Zone_By_Label;

   function Default_Desktop_Zone return DI.Domain_Identity is
      Res : DI.Domain_Identity;
   begin
      AW.Lock;
      Res := Default_Desktop_Zone_Locked;
      AW.Unlock;
      return Res;
   end Default_Desktop_Zone;

   function Needs_Boundary_Chrome (Id : DI.Domain_Identity) return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Needs_Boundary_Chrome_Locked (Id);
      AW.Unlock;
      return Res;
   end Needs_Boundary_Chrome;

   function Default_Zone_For_Category (Category_Name : String) return DI.Domain_Identity is
      Wildcard_Match : DI.Domain_Identity := DI.No_Domain;
      D              : DI.Domain_Identity;
   begin
      AW.Lock;
      for I in 1 .. Zone_Rules_Count loop
         declare
            R    : Zone_Category_Rule renames Zone_Rules (I);
            Lbl  : constant String := R.Label (1 .. R.Label_Len);
            Cats : constant String := R.Categories (1 .. R.Cat_Len);
         begin
            if Contains_Token (Cats, Category_Name) then
               D := Find_Zone_By_Label_Locked (Lbl);
               if D /= DI.No_Domain then
                  AW.Unlock;
                  return D;
               end if;
            elsif Wildcard_Match = DI.No_Domain and then Contains_Token (Cats, "*") then
               Wildcard_Match := Find_Zone_By_Label_Locked (Lbl);
            end if;
         end;
      end loop;
      AW.Unlock;
      return Wildcard_Match;
   end Default_Zone_For_Category;

   function Launchable_Zone_Count return Natural is
      N_Count : Natural := 0;
   begin
      AW.Lock;
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone_Locked (Cache (I)) then
            N_Count := N_Count + 1;
         end if;
      end loop;
      AW.Unlock;
      return N_Count;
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
      AW.Lock;
      for I in 1 .. Cache_Count loop
         if Is_Launchable_Zone_Locked (Cache (I)) then
            Seen := Seen + 1;
            if Seen = Index then
               Id := DI.From_Word (Cache (I).Domain_Word);
               Label := Cache (I).Label;
               Len := DCA.Label_Length (Cache (I).Label_Len);
               Accent := 16#FF00_0000# or (Cache (I).Accent_RGB and 16#00FF_FFFF#);
               Shielded := (Cache (I).Flags and DCA.TM_Flag_Shielded) /= 0;
               AW.Unlock;
               return;
            end if;
         end if;
      end loop;
      AW.Unlock;
   end Launchable_Zone_At;

   procedure Note_Cross_Paste
     (Source : DI.Domain_Identity;
      Dest   : DI.Domain_Identity;
      Now_Ms : Monotonic_Ms)
   is
   begin
      AW.Lock;
      Flash_Src := Source;
      Flash_Dst := Dest;
      Flash_Until := Now_Ms + Flash_Duration_Ms;
      AW.Unlock;
   end Note_Cross_Paste;

   function Flash_Active (Now_Ms : Monotonic_Ms) return Boolean is
      Result : Boolean;
   begin
      AW.Lock;
      Result := Flash_Until /= DCA.No_Deadline and then Now_Ms < Flash_Until;
      AW.Unlock;
      return Result;
   end Flash_Active;

   function Flash_Text (Now_Ms : Monotonic_Ms) return String is
      Active : Boolean;
      S_Dom  : DI.Domain_Identity;
      D_Dom  : DI.Domain_Identity;
   begin
      AW.Lock;
      Active := Flash_Until /= DCA.No_Deadline and then Now_Ms < Flash_Until;
      S_Dom := Flash_Src;
      D_Dom := Flash_Dst;
      if not Active then
         AW.Unlock;
         return "";
      end if;
      declare
         Res : constant String :=
           "Pasted " & Label_Text_Locked (S_Dom) & " -> " & Label_Text_Locked (D_Dom);
      begin
         AW.Unlock;
         return Res;
      end;
   end Flash_Text;

   function Flash_Deadline return Monotonic_Ms is
      Result : Monotonic_Ms;
   begin
      AW.Lock;
      Result := Flash_Until;
      AW.Unlock;
      return Result;
   end Flash_Deadline;

   procedure Clear_Expired_Flash (Now_Ms : Monotonic_Ms; Cleared : out Boolean) is
   begin
      AW.Lock;
      if Flash_Until /= DCA.No_Deadline and then Now_Ms >= Flash_Until then
         Flash_Until := DCA.No_Deadline;
         Cleared := True;
      else
         Cleared := False;
      end if;
      AW.Unlock;
   end Clear_Expired_Flash;

   function Root_Of (Id : DI.Domain_Identity) return DI.Domain_Identity is
      Res : DI.Domain_Identity;
   begin
      AW.Lock;
      Res := Root_Of_Locked (Id);
      AW.Unlock;
      return Res;
   end Root_Of;

   function Is_Locked return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := DSP.Is_Locked (Seat);
      AW.Unlock;
      return Res;
   end Is_Locked;

   function Is_Guest_Active return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := DSP.Is_Guest_Active (Seat);
      AW.Unlock;
      return Res;
   end Is_Guest_Active;

   function Active_Seat_Root return DI.Domain_Identity is
      Res : DI.Domain_Identity;
   begin
      AW.Lock;
      Res := Seat.Active_Root;
      AW.Unlock;
      return Res;
   end Active_Seat_Root;

   function Surface_Visible (Owner_Domain : DI.Domain_Identity) return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Surface_Visible_Locked (Owner_Domain);
      AW.Unlock;
      return Res;
   end Surface_Visible;

   function Clipboard_Permitted
     (Src_Domain : DI.Domain_Identity;
      Dst_Domain : DI.Domain_Identity) return Boolean
   is
      S_Dom : constant DI.Domain_Identity :=
        (if Src_Domain = DI.No_Domain then DI.System_Domain else Src_Domain);
      D_Dom : constant DI.Domain_Identity :=
        (if Dst_Domain = DI.No_Domain then DI.System_Domain else Dst_Domain);
      Res   : Boolean;
   begin
      AW.Lock;
      Res := DSP.Clipboard_Permitted (Seat, Root_Of_Locked (S_Dom), Root_Of_Locked (D_Dom));
      AW.Unlock;
      return Res;
   end Clipboard_Permitted;

   function Seat_Chip_Text return String is
   begin
      AW.Lock;
      if DSP.Is_Guest_Active (Seat) then
         AW.Unlock;
         return "Guest · Exit";
      elsif DSP.Is_Locked (Seat) then
         AW.Unlock;
         return "Locked";
      else
         declare
            Def : constant DI.Domain_Identity := Default_Desktop_Zone_Locked;
         begin
            if Def /= DI.No_Domain then
               declare
                  Txt : constant String := Label_Text_Locked (Def);
               begin
                  AW.Unlock;
                  return Txt;
               end;
            end if;
            AW.Unlock;
            return "Owner";
         end;
      end if;
   end Seat_Chip_Text;

   function Seat_Chip_Color return Unsigned_32 is
      Guest : Boolean;
   begin
      AW.Lock;
      Guest := DSP.Is_Guest_Active (Seat);
      AW.Unlock;
      return (if Guest then 16#FF08_91B2# else 16#FF47_5569#);
   end Seat_Chip_Color;

   procedure Lock_Seat is
   begin
      AW.Lock;
      DSP.Lock (Seat);
      AW.Unlock;
   end Lock_Seat;

   procedure Unlock_Owner (Now_Ms : Monotonic_Ms) is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      DSP.Unlock_Owner (Seat);
      Last_Sync := Now_Ms;
      if not Stopped then
         Seat_Notify_Dom := DI.System_Domain;
         Want_Notify_Seat := True;
         Want_Refresh := True;
         Want_Refresh_Time := Now_Ms;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Unlock_Owner;

   procedure Enter_Guest (Now_Ms : Monotonic_Ms; OK : out Boolean) is
      Msg         : Message := NULL_MESSAGE;
      Tag         : MessageTag;
      Guest_Id    : DI.Domain_Identity := DI.No_Domain;
      Known_Guest : DI.Domain_Identity := DI.No_Domain;
      Need_Sig    : Boolean := False;
   begin
      OK := False;
      AW.Lock;
      Ensure_Registered_Locked;
      Known_Guest := Seat.Guest_Root;
      AW.Unlock;

      if Known_Guest /= DI.No_Domain then
         Guest_Id := Known_Guest;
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

      AW.Lock;
      DSP.Enter_Guest (Seat, Guest_Id);
      Last_Sync := Now_Ms;
      if not Stopped then
         Seat_Notify_Dom := Guest_Id;
         Want_Notify_Seat := True;
         Want_Refresh := True;
         Want_Refresh_Time := Now_Ms;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
      OK := True;
   end Enter_Guest;

   procedure Request_Enter_Guest (Now_Ms : Monotonic_Ms) is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      if not Stopped then
         Guest_Done := False;
         Guest_Result_OK := False;
         Guest_Req_Time := Now_Ms;
         Want_Enter_Guest := True;
         Refresh_Interactive_Ready_Locked;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Request_Enter_Guest;

   function Enter_Guest_Ready return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Guest_Done;
      AW.Unlock;
      return Res;
   end Enter_Guest_Ready;

   procedure Take_Enter_Guest (OK : out Boolean) is
   begin
      AW.Lock;
      OK := Guest_Done and then Guest_Result_OK;
      Guest_Done := False;
      Guest_Result_OK := False;
      Refresh_Interactive_Ready_Locked;
      AW.Unlock;
   end Take_Enter_Guest;

   procedure Exit_Guest (Now_Ms : Monotonic_Ms) is
      Revoke_Id : DI.Domain_Identity;
      Need_Sig  : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      DSP.Exit_Guest (Seat, Revoke_Id);
      Last_Sync := Now_Ms;
      if not Stopped then
         Seat_Notify_Dom := DI.No_Domain;
         Want_Notify_Seat := True;
         if Revoke_Id /= DI.No_Domain and then Revoke_Id /= DI.System_Domain then
            Revoke_Dom_Target := Revoke_Id;
            Want_Revoke_Dom := True;
         end if;
         Want_Refresh := True;
         Want_Refresh_Time := Now_Ms;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         AW.Set_Pending_Locked (AW.Job_Trust_Refresh, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Exit_Guest;

   function HWKey_Detected return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := HWKey_CCID or else HWKey_FIDO2;
      AW.Unlock;
      return Res;
   end HWKey_Detected;

   function HWKey_Has_FIDO2 return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := HWKey_FIDO2;
      AW.Unlock;
      return Res;
   end HWKey_Has_FIDO2;

   function HWKey_Has_PIV return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := HWKey_CCID;
      AW.Unlock;
      return Res;
   end HWKey_Has_PIV;

   function HWKey_Enrolled_Count return Natural is
      Res : Natural;
   begin
      AW.Lock;
      Res := HWKey_Enrolled;
      AW.Unlock;
      return Res;
   end HWKey_Enrolled_Count;

   function HWKey_Status_Text return String is
      Online, CCID, PIV, F2, F2R, TOTP : Boolean;
   begin
      AW.Lock;
      Online := HWKey_Online;
      CCID := HWKey_CCID;
      PIV := HWKey_PIV;
      F2 := HWKey_FIDO2;
      F2R := HWKey_FIDO2_Ready;
      TOTP := HWKey_TOTP;
      AW.Unlock;
      if F2 and then CCID then
         return (if F2R then "USB Security Key (FIDO2 + PIV) ready"
                 else "USB Security Key (FIDO2 + PIV) detected");
      elsif F2 then
         return (if F2R then "USB Security Key (FIDO2) ready"
                 else "USB Security Key (FIDO2) detected");
      elsif CCID and then PIV then
         return "USB Security Key (PIV) ready";
      elsif CCID then
         return "USB Security Key (PIV/CCID) detected";
      elsif Online and then TOTP then
         return "No key inserted · 2FA enrolled";
      elsif Online then
         return "Insert USB security key or unlock locally";
      else
         return "No security key detected";
      end if;
   end HWKey_Status_Text;

   function HWKey_Honest_Note return String is
      CCID, F2 : Boolean;
   begin
      AW.Lock;
      CCID := HWKey_CCID;
      F2 := HWKey_FIDO2;
      AW.Unlock;
      if F2 and then CCID then
         return "Local unlock · PIN stays on your key";
      elsif F2 then
         return "Local unlock · PIN stays on your FIDO2 key";
      elsif CCID then
         return "Local unlock · PIN stays on your PIV key";
      else
         return "Local session · Private keys never leave your device";
      end if;
   end HWKey_Honest_Note;

   procedure Inter_Ensure_Loan is
   begin
      if not Inter_Loan_Tried then
         Inter_Loan_Tried := True;
         CuBit.Memory_Loans.Create_Mapped (1, Inter_Loan, Inter_Loan_OK);
      end if;
   end Inter_Ensure_Loan;

   procedure Inter_Loan_Call
     (Endpoint : CuBit.Handles.Endpoint; Expected_Reply : Unsigned_32;
      Writable : Boolean; Timeout_Ms : Unsigned_64;
      Msg : in out Message; OK : out Boolean)
   is
      Tag : MessageTag;
   begin
      OK := False;
      Inter_Ensure_Loan;
      if not Inter_Loan_OK or else not CuBit.Handles.Valid (Endpoint) then
         return;
      end if;
      Tag := CuBit.Memory_Loans.Call_Lending
        (Endpoint, Msg, Inter_Loan, Writable => Writable, Deadline => Deadline_After (Timeout_Ms));
      OK := Tag /= NULL_TAG and then Tag.label = Expected_Reply;
   end Inter_Loan_Call;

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
      Enrolled   : Natural;
      Has_F2     : Boolean;
      Has_CCID   : Boolean;
   begin
      Outcome := PIN_Error;
      Retries_Left := 0;

      AW.Lock;
      Enrolled := HWKey_Enrolled;
      Has_F2 := HWKey_FIDO2;
      Has_CCID := HWKey_CCID;
      AW.Unlock;

      if PIN'Length = 0 then
         if Enrolled = 0 then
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

      if Has_F2 then
         declare
            F_Len : constant Natural := Natural'Min (PIN'Length, HWKey_Protocol.Max_FIDO2_PIN_Len);
         begin
            if F_Len < 4 then
               Outcome := PIN_Denied_Bad_PIN;
               return;
            end if;
            Inter_Ensure_Loan;
            if not Inter_Loan_OK then
               return;
            end if;
            declare
               Loan_PIN : String (1 .. F_Len) with Import, Address => Inter_Loan.Base;
            begin
               Loan_PIN := PIN (PIN'First .. PIN'First + F_Len - 1);
            end;
            Msg :=
              (tag => (label => HWKey_Protocol.Op_FIDO2_Unlock, length => 2,
                       protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0, words => [0 => DI.To_Word (DI.No_Domain), 1 => Unsigned_64 (F_Len), others => 0],
               senderDomain => <>);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Desktop_Endpoints.HWKey_Service, Msg, Inter_Loan, Writable => False,
               Deadline => Deadline_After (15_000));
            declare
               Loan_PIN : String (1 .. F_Len) with Import, Address => Inter_Loan.Base;
            begin
               Loan_PIN := [others => ' '];
               pragma Inspection_Point (Loan_PIN);
            end;

            if Tag = NULL_TAG or else Tag.label /= HWKey_Protocol.Reply_OK then
               return;
            end if;
            Retries_Left := Natural (Unsigned_64'Min (Msg.words (1), 99));
            if Msg.words (0) = HWKey_Protocol.FIDO2_OK then
               Unlock_Owner (Now_Ms);
               Outcome := PIN_Unlocked_HWKey;
               return;
            elsif Msg.words (0) = HWKey_Protocol.FIDO2_Bad_PIN then
               Outcome := PIN_Denied_Bad_PIN;
               return;
            elsif Msg.words (0) = HWKey_Protocol.FIDO2_PIN_Blocked then
               Outcome := PIN_Denied_Blocked;
               return;
            elsif Msg.words (0) = HWKey_Protocol.FIDO2_PIN_Not_Set then
               if not Has_CCID then
                  Outcome := PIN_Not_Set;
                  return;
               end if;
            else
               return;
            end if;
         end;
      end if;

      if Has_CCID then
         for I in 0 .. PIN_Len - 1 loop
            PIN_Packed := PIN_Packed or Shift_Left (Unsigned_64 (Character'Pos (PIN (PIN'First + I))), I * 8);
         end loop;
         Msg :=
           (tag => (label => HWKey_Protocol.Op_Unlock_PIV, length => 4, protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0,
            words => [0 => DI.To_Word (DI.No_Domain), 1 => 16#9A#, 2 => Unsigned_64 (PIN_Len), 3 => PIN_Packed],
            senderDomain => <>);
         PIN_Packed := 0;
         pragma Inspection_Point (PIN_Packed);
         Tag := capCall (Desktop_Endpoints.HWKey_Service, Msg, Deadline_After (6_500));
         declare
            St_Pos : constant Unsigned_64 := Msg.words (0);
         begin
            Msg.words := [others => 0];
            pragma Inspection_Point (Msg);
            if Tag /= NULL_TAG and then Tag.label = HWKey_Protocol.Reply_OK then
               if St_Pos = HWKey_Protocol.Unlock_Granted then
                  Unlock_Owner (Now_Ms);
                  Outcome := PIN_Unlocked_HWKey;
               elsif St_Pos = HWKey_Protocol.Unlock_Unknown_Key then
                  Outcome := PIN_Denied_Not_Enrolled;
               else
                  Outcome := PIN_Denied_Bad_PIN;
               end if;
            end if;
         end;
      end if;
   end Unlock_Owner_With_PIN;

   procedure Request_Unlock_Owner_With_PIN
     (Now_Ms : Monotonic_Ms;
      PIN    : String)
   is
      N_Len    : constant Natural := Natural'Min (PIN'Length, Unlock_Req_PIN'Length);
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      if not Stopped then
         Unlock_Done := False;
         Unlock_Outcome := PIN_Error;
         Unlock_Retries := 0;
         Unlock_Req_PIN := [others => ASCII.NUL];
         if N_Len > 0 then
            Unlock_Req_PIN (1 .. N_Len) := PIN (PIN'First .. PIN'First + N_Len - 1);
         end if;
         Unlock_Req_Len := N_Len;
         Unlock_Req_Time := Now_Ms;
         Want_Unlock_PIN := True;
         Refresh_Interactive_Ready_Locked;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Request_Unlock_Owner_With_PIN;

   function Unlock_Owner_Ready return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Unlock_Done;
      AW.Unlock;
      return Res;
   end Unlock_Owner_Ready;

   procedure Take_Unlock_Owner
     (Outcome      : out PIN_Unlock_Outcome;
      Retries_Left : out Natural)
   is
   begin
      AW.Lock;
      Outcome := (if Unlock_Done then Unlock_Outcome else PIN_Error);
      Retries_Left := (if Unlock_Done then Unlock_Retries else 0);
      Unlock_Done := False;
      Unlock_Outcome := PIN_Error;
      Unlock_Retries := 0;
      Refresh_Interactive_Ready_Locked;
      AW.Unlock;
   end Take_Unlock_Owner;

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

   function OS_Verify_Available return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := OS_Verify.Valid;
      AW.Unlock;
      return Res;
   end OS_Verify_Available;

   function OS_Verify_Paired return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := OS_Verify.Paired;
      AW.Unlock;
      return Res;
   end OS_Verify_Paired;

   function OS_Verify_Code_Text return String is
      Snap : OS_Seal_Cache;
   begin
      AW.Lock;
      Snap := OS_Verify;
      AW.Unlock;
      return Format_Six_Digits (Snap.Code, Snap.Valid);
   end OS_Verify_Code_Text;

   function OS_Verify_Seconds_Left return Natural is
      Res : Natural;
   begin
      AW.Lock;
      Res := OS_Verify.Secs;
      AW.Unlock;
      return Res;
   end OS_Verify_Seconds_Left;

   procedure Begin_OS_Seal_Pair
     (Use_SHA1    : Boolean;
      Base32_Seed : out String;
      Seed_Len    : out Natural;
      OK          : out Boolean)
   is
      Msg : Message :=
        (tag => (label => HWKey_Protocol.Op_OS_Verify_Begin_Pair, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => (if Use_SHA1 then 1 else 0), others => 0],
         senderDomain => <>);
      Call_OK : Boolean;
      New_Pend : OS_Seal_Cache := (others => <>);
   begin
      Base32_Seed := [others => ' '];
      Seed_Len := 0;
      OK := False;

      AW.Lock;
      Pending_Seal := (others => <>);
      AW.Unlock;

      Inter_Loan_Call (Desktop_Endpoints.HWKey_Service, HWKey_Protocol.Reply_OK, True, 500, Msg, Call_OK);
      if Call_OK then
         declare
            N_Len : constant Natural :=
              Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Base32_Seed'Length)));
            Buf : String (1 .. 64) with Import, Address => Inter_Loan.Base;
         begin
            if N_Len in 1 .. 64 then
               Base32_Seed (Base32_Seed'First .. Base32_Seed'First + N_Len - 1) := Buf (1 .. N_Len);
               Seed_Len := N_Len;
               New_Pend :=
                 (Valid => Msg.words (3) /= 0, Paired => False,
                  Code  => Msg.words (1) mod 1_000_000,
                  Secs  => Natural (Unsigned_64'Min (Msg.words (2), 30)),
                  Sync  => DCA.No_Deadline);
               OK := True;
            end if;
            Buf := [others => ' '];
            pragma Inspection_Point (Buf);
         end;
      end if;

      if OK then
         AW.Lock;
         Pending_Seal := New_Pend;
         AW.Unlock;
      end if;
   end Begin_OS_Seal_Pair;

   procedure Request_Begin_OS_Seal_Pair (Use_SHA1 : Boolean) is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      Pending_Seal := (others => <>);
      Begin_Seal_Seed := [others => ' '];
      Begin_Seal_Len := 0;
      Begin_Seal_OK := False;
      Begin_Seal_Done := False;
      if not Stopped then
         Begin_Seal_SHA1 := Use_SHA1;
         Want_Begin_Seal := True;
         Refresh_Interactive_Ready_Locked;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Request_Begin_OS_Seal_Pair;

   function Begin_OS_Seal_Pair_Ready return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Begin_Seal_Done;
      AW.Unlock;
      return Res;
   end Begin_OS_Seal_Pair_Ready;

   procedure Take_Begin_OS_Seal_Pair
     (Base32_Seed : out String;
      Seed_Len    : out Natural;
      OK          : out Boolean)
   is
      N_Len : Natural;
   begin
      Base32_Seed := [others => ' '];
      Seed_Len := 0;
      OK := False;
      AW.Lock;
      if Begin_Seal_Done and then Begin_Seal_OK then
         N_Len := Natural'Min (Begin_Seal_Len, Base32_Seed'Length);
         if N_Len > 0 then
            Base32_Seed (Base32_Seed'First .. Base32_Seed'First + N_Len - 1) :=
              Begin_Seal_Seed (1 .. N_Len);
         end if;
         Seed_Len := N_Len;
         OK := True;
      end if;
      Begin_Seal_Seed := [others => ' '];
      Begin_Seal_Len := 0;
      Begin_Seal_OK := False;
      Begin_Seal_Done := False;
      Refresh_Interactive_Ready_Locked;
      AW.Unlock;
   end Take_Begin_OS_Seal_Pair;

   function Pending_OS_Seal_Available return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Pending_Seal.Valid;
      AW.Unlock;
      return Res;
   end Pending_OS_Seal_Available;

   function Pending_OS_Seal_Code_Text return String is
      Snap : OS_Seal_Cache;
   begin
      AW.Lock;
      Snap := Pending_Seal;
      AW.Unlock;
      return Format_Six_Digits (Snap.Code, Snap.Valid);
   end Pending_OS_Seal_Code_Text;

   function Pending_OS_Seal_Seconds_Left return Natural is
      Res : Natural;
   begin
      AW.Lock;
      Res := Pending_Seal.Secs;
      AW.Unlock;
      return Res;
   end Pending_OS_Seal_Seconds_Left;

   procedure Confirm_OS_Seal_Pair (Now_Ms : Monotonic_Ms; OK : out Boolean) is
      Msg : Message;
   begin
      HWKey_Call (HWKey_Protocol.Op_OS_Verify_Confirm_Pair, Timeout_Ms => 250, Msg => Msg, OK => OK);
      if OK then
         AW.Lock;
         Pending_Seal := (others => <>);
         AW.Unlock;
         Refresh_OS_Verify (Now_Ms, Force => True);
      end if;
   end Confirm_OS_Seal_Pair;

   procedure Request_Confirm_OS_Seal_Pair (Now_Ms : Monotonic_Ms) is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      if not Stopped then
         Confirm_Seal_Done := False;
         Confirm_Seal_OK := False;
         Confirm_Seal_Time := Now_Ms;
         Want_Confirm_Seal := True;
         Refresh_Interactive_Ready_Locked;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Request_Confirm_OS_Seal_Pair;

   function Confirm_OS_Seal_Pair_Ready return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Confirm_Seal_Done;
      AW.Unlock;
      return Res;
   end Confirm_OS_Seal_Pair_Ready;

   procedure Take_Confirm_OS_Seal_Pair (OK : out Boolean) is
   begin
      AW.Lock;
      OK := Confirm_Seal_Done and then Confirm_Seal_OK;
      Confirm_Seal_Done := False;
      Confirm_Seal_OK := False;
      Refresh_Interactive_Ready_Locked;
      AW.Unlock;
   end Take_Confirm_OS_Seal_Pair;

   procedure Cancel_OS_Seal_Pair is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      Pending_Seal := (others => <>);
      if not Stopped then
         Want_Cancel_Seal := True;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Cancel_OS_Seal_Pair;

   procedure Query_Authority
     (PID : Unsigned_64; Domain : DI.Domain_Identity; Snap : out DCA.Authority_Snapshot; OK : out Boolean)
   is
      Msg : Message := DCI.To_Message (DCA.Encode_Authority_Query ((Target_PID => PID, Target_Domain => Domain)));
   begin
      Snap := (others => <>);
      Inter_Loan_Call (Desktop_Endpoints.Process_Manager, DCA.Reply_Broker_OK, True, 250, Msg, OK);
      if OK then
         declare
            Src : DCA.Authority_Snapshot with Import, Address => Inter_Loan.Base;
         begin
            Snap := Src;
         end;
      end if;
   end Query_Authority;

   procedure Request_Query_Authority
     (PID    : Unsigned_64;
      Domain : DI.Domain_Identity)
   is
      Need_Sig : Boolean := False;
   begin
      AW.Lock;
      Ensure_Registered_Locked;
      if not Stopped then
         Auth_Ready := False;
         Auth_Query_PID := PID;
         Auth_Query_Dom := Domain;
         Want_Auth_Query := True;
         Refresh_Interactive_Ready_Locked;
         AW.Set_Pending_Locked (AW.Job_Trust_Interactive, True);
         Need_Sig := True;
      end if;
      AW.Unlock;
      if Need_Sig then
         AW.Start;
         AW.Signal_Work;
      end if;
   end Request_Query_Authority;

   function Query_Authority_Ready return Boolean is
      Res : Boolean;
   begin
      AW.Lock;
      Res := Auth_Ready;
      AW.Unlock;
      return Res;
   end Query_Authority_Ready;

   procedure Take_Authority
     (Snap : out DCA.Authority_Snapshot;
      OK   : out Boolean)
   is
   begin
      AW.Lock;
      Snap := Auth_Snap;
      OK := Auth_OK;
      Auth_Ready := False;
      Refresh_Interactive_Ready_Locked;
      AW.Unlock;
   end Take_Authority;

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
