------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Block_Ring_Channel;
with CuBit.Block_Ring_Layout; use CuBit.Block_Ring_Layout;
with CuBit.Block_Driver_Runtime; use CuBit.Block_Driver_Runtime;

package body CuBit.Block_Driver is

   package Ring_Ch renames CuBit.Block_Ring_Channel;

   No_Ring : constant Ring_Count := 0;

   Busy_Poll_Window_Microseconds : constant := 50;
   Max_Drain_Per_Ring            : constant := 16;

   type Ring_Session is limited record
      Active          : Boolean := False;
      Owner           : Process_ID := No_Process;
      Client_Base     : System.Address := System.Null_Address;
      Server_Base     : System.Address := System.Null_Address;
      Arena_Bytes     : Unsigned_64 := 0;
      Client_Mem_Word : Unsigned_64 := 0;
      Server_Mem_Word : Unsigned_64 := 0;
      Peer_Waker_Word : Unsigned_64 := 0;
      Authority       : Write_Authority := Read_Only_Access;
      Channel         : Ring_Ch.Server;
   end record;

   type Request_Record is record
      Busy      : Boolean := False;
      Work      : Work_Order;
      Reply     : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
      Started   : Unsigned_64 := 0;
      From_Ring : Ring_Count := No_Ring;
      Ring_Tag  : Ring_Ch.Token := 0;
   end record;

   Requests          : array (Slot) of Request_Record;
   Rings             : array (Ring_Index) of Ring_Session;
   Active_Ring_Count : Ring_Count := 0;
   Next_Drain_Ring   : Ring_Index := Ring_Index'First;
   Last_Ring_Work    : Unsigned_64 := 0;
   Device            : Device_State := (Presence => Faulted);
   Device_Identity   : CuBit.Device_Identities.Identity;
   Expired           : Unsigned_64 := 0;
   Refused           : Unsigned_64 := 0;
   Custom_Handler    : Control_Handler := null;
   Quiesced          : Boolean := False;

   procedure Reset_Session (Session : in out Ring_Session);
   procedure Count (Event : Driver_Event; Counter : in out Unsigned_64);
   function Result_Reply (Work : Work_Order; Outcome : Work_Outcome) return Message;
   procedure Post_Ring_Completion
     (Ring_Idx : Ring_Index;
      Tag      : Ring_Ch.Token;
      Moved    : Unsigned_64;
      Status   : Unsigned_32);
   procedure Finish (Item : Slot; Outcome : Work_Outcome);
   procedure Complete (Item : Slot);
   procedure Expire (Item : Slot);
   procedure Identify
     (Sender : Process_ID; Item : Transfer_Request; Identity : CuBit.Device_Identities.Identity);
   procedure Begin_Work (Free : Slot; Sender : Process_ID; Work : Work_Order);
   procedure Begin_Ring_Work
     (Free : Slot; Ring_Idx : Ring_Index; Tag : Ring_Ch.Token; Work : Work_Order);
   procedure Handle_Open_Ring
     (Sender : Process_ID; Request : Message; State : Device_State; Authority : Write_Authority);
   procedure Handle_Close_Ring (Sender : Process_ID; Request : Message);
   procedure Reap_Dead_Rings;
   procedure Take (Free : Slot; Sender : Process_ID; Request : Message);
   procedure Take_As
     (Free       : Slot;
      Sender     : Process_ID;
      Request    : Message;
      State      : Device_State;
      Identity   : CuBit.Device_Identities.Identity;
      Authority  : Write_Authority;
      Allow_Ring : Boolean);
   procedure Accept_Request (Free : Slot; Found : out Boolean);
   function First_Free_Slot (Found : out Boolean) return Slot;
   procedure Drain_Rings (Progressed : out Boolean);
   function Active_Ring_Mask return Slot_Mask;
   procedure Arm_All_Rings (Guard : out Wait_Guard; Armed : out Boolean);
   procedure Disarm_All_Rings;
   procedure Sleep_Once
     (Deadline       : Unsigned_64;
      Consume_Events : Boolean;
      Dispatched     : out Boolean);

   procedure Reset_Session (Session : in out Ring_Session) is
   begin
      Ring_Ch.Detach_Server (Session.Channel);
      Session.Active := False;
      Session.Owner := No_Process;
      Session.Client_Base := System.Null_Address;
      Session.Server_Base := System.Null_Address;
      Session.Arena_Bytes := 0;
      Session.Client_Mem_Word := 0;
      Session.Server_Mem_Word := 0;
      Session.Peer_Waker_Word := 0;
      Session.Authority := Read_Only_Access;
   end Reset_Session;

   --  Counted, not flooded: the first, then each doubling.
   procedure Count (Event : Driver_Event; Counter : in out Unsigned_64) is
   begin
      Counter := Counter + 1;
      if (Counter and (Counter - 1)) = 0 then
         Note (Event, Counter);
      end if;
   end Count;

   procedure Start
     (State    : Device_State;
      Identity : CuBit.Device_Identities.Identity) is
   begin
      Device := State;
      Device_Identity := Identity;
   end Start;

   function Outstanding return Boolean is
     (for some Item of Requests => Item.Busy);

   function Expired_Commands return Unsigned_64 is (Expired);
   function Refused_Writes return Unsigned_64 is (Refused);

   procedure Set_Control_Handler (Handler : Control_Handler) is
   begin
      Custom_Handler := Handler;
   end Set_Control_Handler;

   procedure Set_Quiesced (Value : Boolean) is
   begin
      Quiesced := Value;
   end Set_Quiesced;

   --  The reply for a collected command; a transfer's grant goes back.
   function Result_Reply (Work : Work_Order; Outcome : Work_Outcome)
     return Message
   is
      Response : Message;
   begin
      case Work.Kind is
         when Cache_Flush =>
            Response := Status_Reply (Outcome.Passed, 0);
         when Block_Transfer =>
            Settle
              (Work.Granted,
               (if Outcome.Passed or else Outcome.Moved < Bytes (Work.Granted.Item)
                then Outcome.Moved else 0),
               Response);
      end case;
      return Response;
   end Result_Reply;

   procedure Post_Ring_Completion
     (Ring_Idx : Ring_Index;
      Tag      : Ring_Ch.Token;
      Moved    : Unsigned_64;
      Status   : Unsigned_32)
   is
      Session   : Ring_Session renames Rings (Ring_Idx);
      Answer    : constant Completion_Result :=
        (Moved => Moved, Status => Status, Reserved_Lo => 0, Reserved_Hi => 0);
      Ring_Peer : Boolean := False;
   begin
      if not Session.Active or else Ring_Ch.Owed (Session.Channel) = 0 then
         return;
      end if;
      Ring_Ch.Complete (Session.Channel, Tag, Answer, Ring_Peer);
      if Ring_Peer then
         Wake_Ring_Peer (Session.Peer_Waker_Word);
      end if;
   end Post_Ring_Completion;

   procedure Finish (Item : Slot; Outcome : Work_Outcome) is
      Ring_Idx : constant Ring_Count := Requests (Item).From_Ring;
      Work     : constant Work_Order := Requests (Item).Work;
      Tag      : constant Ring_Ch.Token := Requests (Item).Ring_Tag;
      Moved    : Unsigned_64 := 0;
      Status   : Unsigned_32 := Status_Error;
   begin
      if Ring_Idx /= No_Ring then
         case Work.Kind is
            when Cache_Flush =>
               Status := (if Outcome.Passed then Status_OK else Status_Error);
            when Block_Transfer =>
               if Outcome.Passed and then Outcome.Moved = Bytes (Work.Granted.Item) then
                  Moved := Outcome.Moved;
                  Status := Status_OK;
               else
                  Moved := (if Outcome.Moved < Bytes (Work.Granted.Item)
                            then Outcome.Moved else 0);
                  Status := Status_Error;
               end if;
         end case;
         Post_Ring_Completion (Ring_Idx, Tag, Moved, Status);
      else
         Answer (Requests (Item).Reply, Result_Reply (Work, Outcome));
      end if;
      Requests (Item) := (others => <>);
   end Finish;

   procedure Complete (Item : Slot) is
      Outcome : Work_Outcome;
   begin
      Collect (Item, Requests (Item).Work, Outcome);
      Finish (Item, Outcome);
   end Complete;

   procedure Expire (Item : Slot) is
   begin
      Cancel (Item);
      Count (Command_Expired, Expired);
      Finish (Item, (Passed => False, Moved => 0));
   end Expire;

   --  OP_IDENTIFY_DEVICE: the identity record into the caller's grant at
   --  once (no device command), the rest of the block zero.
   procedure Identify
     (Sender : Process_ID; Item : Transfer_Request; Identity : CuBit.Device_Identities.Identity) is
      package DId renames CuBit.Device_Identities;
      Granted  : Loan;
      Admitted : Boolean;
      Response : Message;
   begin
      Admit (Sender, Item, Granted, Admitted);
      if not Admitted then
         Respond (Sender, Status_Reply (False, 0));
         return;
      end if;
      declare
         Block : DId.Byte_Array (1 .. Natural (Bytes (Item)))
           with Import, Address => Granted.Buffer;
      begin
         Block := [others => 0];
         Block (1 .. DId.Record_Bytes) := DId.Encode (Identity);
      end;
      Settle (Granted, Bytes (Item), Response);
      Respond (Sender, Response);
   end Identify;

   --  Starts Work on Free. Finished at once: answered now. Otherwise the
   --  sender's reply is kept for later; if it cannot be, the command is
   --  cancelled and the request answered as failed.
   procedure Begin_Work (Free : Slot; Sender : Process_ID; Work : Work_Order) is
      Kept     : Boolean;
      Outcome  : Work_Outcome;
      Response : Message;
   begin
      Requests (Free).Work := Work;
      Requests (Free).Started := Now;
      Requests (Free).From_Ring := No_Ring;
      Requests (Free).Ring_Tag := 0;
      Post (Free, Work);
      if Finished (Free) then
         Collect (Free, Work, Outcome);
         Respond (Sender, Result_Reply (Work, Outcome));
         Requests (Free) := (others => <>);
         return;
      end if;
      Keep_Reply (Requests (Free).Reply, Kept);
      if Kept then
         Requests (Free).Busy := True;
      else
         Cancel (Free);
         if Work.Kind = Block_Transfer then
            Settle (Work.Granted, 0, Response);
         end if;
         Respond (Sender, Status_Reply (False, 0));
         Requests (Free) := (others => <>);
      end if;
   end Begin_Work;

   procedure Begin_Ring_Work
     (Free : Slot; Ring_Idx : Ring_Index; Tag : Ring_Ch.Token; Work : Work_Order)
   is
      Outcome : Work_Outcome;
      Moved   : Unsigned_64 := 0;
      Status  : Unsigned_32 := Status_Error;
   begin
      Requests (Free).Work := Work;
      Requests (Free).Started := Now;
      Requests (Free).From_Ring := Ring_Idx;
      Requests (Free).Ring_Tag := Tag;
      Post (Free, Work);
      if Finished (Free) then
         Collect (Free, Work, Outcome);
         case Work.Kind is
            when Cache_Flush =>
               Status := (if Outcome.Passed then Status_OK else Status_Error);
            when Block_Transfer =>
               if Outcome.Passed and then Outcome.Moved = Bytes (Work.Granted.Item) then
                  Moved := Outcome.Moved;
                  Status := Status_OK;
               else
                  Moved := (if Outcome.Moved < Bytes (Work.Granted.Item)
                            then Outcome.Moved else 0);
                  Status := Status_Error;
               end if;
         end case;
         Post_Ring_Completion (Ring_Idx, Tag, Moved, Status);
         Requests (Free) := (others => <>);
         return;
      end if;
      Requests (Free).Busy := True;
   end Begin_Ring_Work;

   procedure Reap_Dead_Rings is
   begin
      if Active_Ring_Count = 0 then
         return;
      end if;
      for Idx in Ring_Index loop
         if Rings (Idx).Active
           and then Ring_Ch.Owed (Rings (Idx).Channel) = 0
           and then not Ring_Peer_Alive (Rings (Idx).Client_Mem_Word)
         then
            Close_Ring
              (Rings (Idx).Client_Mem_Word,
               Rings (Idx).Server_Mem_Word,
               Rings (Idx).Peer_Waker_Word);
            Reset_Session (Rings (Idx));
            Active_Ring_Count := Active_Ring_Count - 1;
         end if;
      end loop;
   end Reap_Dead_Rings;

   procedure Handle_Open_Ring
     (Sender : Process_ID; Request : Message; State : Device_State; Authority : Write_Authority)
   is
      Existing_Idx    : Ring_Count := No_Ring;
      Target_Idx      : Ring_Count := No_Ring;
      Data_Pages      : Unsigned_64;
      Client_Base     : System.Address;
      Server_Base     : System.Address;
      Arena_Bytes     : Unsigned_64;
      Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64;
      Accepted        : Boolean;
      Sent            : Boolean;
   begin
      if State.Presence /= Available
        or else Request.tag.length /= 4
        or else Request.tag.protocol /= 0
        or else Request.tag.reserved /= 0
        or else Request.words (0) = 0
        or else Request.words (0) > Unsigned_64 (Max_Data_Pages)
        or else Request.words (1) /= 0
        or else Request.words (2) /= 0
        or else Request.words (3) /= 0
      then
         Respond (Sender, Status_Reply (False, 0));
         return;
      end if;

      Data_Pages := Request.words (0);

      for Idx in Ring_Index loop
         if Rings (Idx).Active and then Rings (Idx).Owner = Sender then
            if Ring_Ch.Owed (Rings (Idx).Channel) > 0 then
               Respond (Sender, Status_Reply (False, 0));
               return;
            end if;
            Existing_Idx := Idx;
            Target_Idx := Idx;
            exit;
         elsif Target_Idx = No_Ring and then not Rings (Idx).Active then
            Target_Idx := Idx;
         end if;
      end loop;

      --  Reclaim slots left behind by crashed/exited clients before refusing.
      if Target_Idx = No_Ring then
         Reap_Dead_Rings;
         for Idx in Ring_Index loop
            if not Rings (Idx).Active then
               Target_Idx := Idx;
               exit;
            end if;
         end loop;
      end if;

      if Target_Idx = No_Ring then
         Respond (Sender, Status_Reply (False, 0));
         return;
      end if;

      --  Validate and accept the new ring BEFORE closing any existing ring
      --  of Sender so a failed reopen leaves the live ring intact.
      Accept_Ring
        (Sender          => Sender,
         Data_Pages      => Data_Pages,
         Client_Base     => Client_Base,
         Server_Base     => Server_Base,
         Arena_Bytes     => Arena_Bytes,
         Client_Mem_Word => Client_Mem_Word,
         Server_Mem_Word => Server_Mem_Word,
         Peer_Waker_Word => Peer_Waker_Word,
         Accepted        => Accepted);
      if not Accepted then
         Respond (Sender, Status_Reply (False, 0));
         return;
      end if;

      Reply_Ring_Open (Sender, Server_Mem_Word, Arena_Bytes, Sent);
      if not Sent then
         Close_Ring (Client_Mem_Word, Server_Mem_Word, Peer_Waker_Word);
         return;
      end if;

      if Existing_Idx /= No_Ring then
         Close_Ring
           (Rings (Existing_Idx).Client_Mem_Word,
            Rings (Existing_Idx).Server_Mem_Word,
            Rings (Existing_Idx).Peer_Waker_Word);
         Reset_Session (Rings (Existing_Idx));
         Active_Ring_Count := Active_Ring_Count - 1;
      end if;

      declare
         Session : Ring_Session renames Rings (Target_Idx);
      begin
         Session.Active := True;
         Session.Owner := Sender;
         Session.Client_Base := Client_Base;
         Session.Server_Base := Server_Base;
         Session.Arena_Bytes := Arena_Bytes;
         Session.Client_Mem_Word := Client_Mem_Word;
         Session.Server_Mem_Word := Server_Mem_Word;
         Session.Peer_Waker_Word := Peer_Waker_Word;
         Session.Authority := Authority;
         Ring_Ch.Attach_Server
           (Session.Channel,
            Own_Region    => Server_Base,
            Client_Region => Client_Base);
      end;
      Active_Ring_Count := Active_Ring_Count + 1;
      Last_Ring_Work := Now;
   end Handle_Open_Ring;

   procedure Handle_Close_Ring (Sender : Process_ID; Request : Message) is
   begin
      if Request.tag.length /= 0
        or else Request.tag.protocol /= 0
        or else Request.tag.reserved /= 0
      then
         Respond (Sender, Status_Reply (False, 0));
         return;
      end if;
      for Idx in Ring_Index loop
         if Rings (Idx).Active and then Rings (Idx).Owner = Sender then
            if Ring_Ch.Owed (Rings (Idx).Channel) > 0 then
               Respond (Sender, Status_Reply (False, 0));
               return;
            end if;
            Close_Ring
              (Rings (Idx).Client_Mem_Word,
               Rings (Idx).Server_Mem_Word,
               Rings (Idx).Peer_Waker_Word);
            Reset_Session (Rings (Idx));
            Active_Ring_Count := Active_Ring_Count - 1;
            Respond (Sender, Status_Reply (True, 0));
            return;
         end if;
      end loop;
      Respond (Sender, Status_Reply (False, 0));
   end Handle_Close_Ring;

   --  Handles Request from Sender, using slot Free if it needs the device.
   procedure Take (Free : Slot; Sender : Process_ID; Request : Message) is
   begin
      --  The device as this sender may use it: writes only through the
      --  write grant's badge (the kernel stamps authorityTag).
      Take_As (Free, Sender, Request, Device, Device_Identity,
               (case Writes is
                  when Write_Grant_Required => Authority_Of (Request.authorityTag),
                  when Any_Client_Writes => Writes_Granted),
               Allow_Ring => True);
   end Take;

   --  Handles Request against State, as a sender with Authority sees it.
   procedure Take_As
     (Free       : Slot;
      Sender     : Process_ID;
      Request    : Message;
      State      : Device_State;
      Identity   : CuBit.Device_Identities.Identity;
      Authority  : Write_Authority;
      Allow_Ring : Boolean) is
      Handled : Boolean := False;
   begin
      if Custom_Handler /= null then
         Custom_Handler (Sender, Request, Handled);
         if Handled then
            return;
         end if;
      end if;
      if Quiesced then
         Respond (Sender, Status_Reply (False, 0));
         return;
      end if;
      declare
         View : constant Device_State := Granted_View (State, Authority);
      begin
         if Request.tag.label = OP_OPEN_RING then
            if Allow_Ring then
               Handle_Open_Ring (Sender, Request, State, Authority);
            else
               Respond (Sender, Status_Reply (False, 0));
            end if;
            return;
         elsif Request.tag.label = OP_CLOSE_RING then
            if Allow_Ring then
               Handle_Close_Ring (Sender, Request);
            else
               Respond (Sender, Status_Reply (False, 0));
            end if;
            return;
         end if;

         declare
            Decoded : constant Decoded_Request := Decode (Request, View);
            Identity_Request : constant Identify_Request :=
              Decode_Identify (Request, View);
         begin
            if Identity_Request.Valid then
               Identify (Sender, Identity_Request.Data, Identity);
               return;
            end if;
            case Decoded.Kind is
               when Describe =>
                  Respond (Sender, Describe_Reply (View));
               when Rejected =>
                  if Request.tag.label = OP_WRITE_BLOCKS
                    and then Authority = Read_Only_Access
                  then
                     Count (Write_Refused, Refused);
                  end if;
                  Respond (Sender, Status_Reply (False, 0));
               when Flush =>
                  Begin_Work (Free, Sender, (Kind => Cache_Flush));
               when Transfer =>
                  declare
                     Granted  : Loan;
                     Admitted : Boolean;
                  begin
                     Admit (Sender, Decoded.Data, Granted, Admitted);
                     if Admitted then
                        Begin_Work
                          (Free, Sender, (Kind => Block_Transfer, Granted => Granted));
                     else
                        Respond (Sender, Status_Reply (False, 0));
                     end if;
                  end;
            end case;
         end;
      end;
   end Take_As;

   function First_Free_Slot (Found : out Boolean) return Slot is
   begin
      for Item in Slot loop
         if not Requests (Item).Busy then
            Found := True;
            return Item;
         end if;
      end loop;
      Found := False;
      return Slot'First;
   end First_Free_Slot;

   procedure Drain_Rings (Progressed : out Boolean) is
      Free_Slot  : Slot;
      Has_Slot   : Boolean;
      Submission : Ring_Ch.Queues.Submission;
      Got        : Boolean;
      Ring_Peer  : Boolean;
      Start_Idx  : constant Ring_Index := Next_Drain_Ring;
      Idx        : Ring_Index;
      Drained    : Natural;
   begin
      Progressed := False;
      if Active_Ring_Count = 0 or else Quiesced then
         return;
      end if;

      --  Rotate starting ring round-robin and bound submissions drained per
      --  ring per call so a client flooding invalid SQEs cannot starve sibling
      --  rings, completions, timeouts, or control RPCs.
      Next_Drain_Ring :=
        (if Next_Drain_Ring = Ring_Index'Last then Ring_Index'First
         else Next_Drain_Ring + 1);

      for Offset in 0 .. Max_Rings - 1 loop
         Idx := Ring_Index (((Natural (Start_Idx) - 1 + Offset) mod Max_Rings) + 1);
         if Rings (Idx).Active then
            declare
               Session   : Ring_Session renames Rings (Idx);
               Live_View : constant Device_State := Granted_View (Device, Session.Authority);
            begin
               Drained := 0;
               while Drained < Max_Drain_Per_Ring
                 and then Ring_Ch.Can_Take (Session.Channel)
               loop
                  Free_Slot := First_Free_Slot (Has_Slot);
                  exit when not Has_Slot;

                  Ring_Ch.Take (Session.Channel, Submission, Got, Ring_Peer);
                  exit when not Got;
                  if Ring_Peer then
                     Wake_Ring_Peer (Session.Peer_Waker_Word);
                  end if;

                  declare
                     Decoded : constant Decoded_Submission :=
                       Decode_Submission (Submission.Item, Live_View, Session.Arena_Bytes);
                     Buffer_Addr : System.Address;
                  begin
                     case Decoded.Kind is
                        when Flush =>
                           Begin_Ring_Work
                             (Free_Slot, Idx, Submission.Tag, (Kind => Cache_Flush));
                        when Transfer =>
                           --  Producer owns: driver reads writes from Client_Base (RO)
                           --  and writes reads into Server_Base (RW).
                           if Decoded.Data.Direction = Device_Write then
                              Buffer_Addr := Session.Client_Base + Client_Arena_Offset
                                + Storage_Offset (Decoded.Arena_Offset);
                           else
                              Buffer_Addr := Session.Server_Base + Server_Arena_Offset
                                + Storage_Offset (Decoded.Arena_Offset);
                           end if;
                           Begin_Ring_Work
                             (Free_Slot, Idx, Submission.Tag,
                              (Kind    => Block_Transfer,
                               Granted =>
                                 (Item     => Decoded.Data,
                                  Buffer   => Buffer_Addr,
                                  Mem_Word => 0)));
                        when Refused_Read_Only =>
                           Count (Write_Refused, Refused);
                           Post_Ring_Completion
                             (Idx, Submission.Tag, 0, Status_Read_Only);
                        when Rejected =>
                           Post_Ring_Completion (Idx, Submission.Tag, 0, Status_Error);
                     end case;
                  end;
                  Drained := Drained + 1;
                  Progressed := True;
                  Last_Ring_Work := Now;
               end loop;
            end;
         end if;
      end loop;
   end Drain_Rings;

   function Active_Ring_Mask return Slot_Mask is
      Mask : Slot_Mask := [others => False];
   begin
      for Idx in Ring_Index loop
         Mask (Idx) := Rings (Idx).Active;
      end loop;
      return Mask;
   end Active_Ring_Mask;

   procedure Arm_All_Rings (Guard : out Wait_Guard; Armed : out Boolean) is
   begin
      Guard := Begin_Arm (Active_Ring_Mask);
      Armed := True;
      for Idx in Ring_Index loop
         if Is_Active (Guard, Idx) then
            if Ring_Ch.Arm_For_Requests (Rings (Idx).Channel) then
               Note_Ring_Armed (Guard, Idx);
            else
               for Prev in Ring_Index'First .. Idx - 1 loop
                  if Is_Active (Guard, Prev) then
                     Ring_Ch.Disarm_For_Requests (Rings (Prev).Channel);
                  end if;
               end loop;
               Abort_Arm (Guard);
               Armed := False;
               return;
            end if;
         end if;
      end loop;
   end Arm_All_Rings;

   procedure Disarm_All_Rings is
   begin
      for Idx in Ring_Index loop
         if Rings (Idx).Active then
            Ring_Ch.Disarm_For_Requests (Rings (Idx).Channel);
         end if;
      end loop;
   end Disarm_All_Rings;

   procedure Sleep_Once
     (Deadline       : Unsigned_64;
      Consume_Events : Boolean;
      Dispatched     : out Boolean)
   is
      Guard     : Wait_Guard;
      Armed     : Boolean;
      Permit    : Armed_Wait;
      Free_Slot : Slot;
      Has_Slot  : Boolean;
      Sender    : Process_ID;
      Request   : Message;
      Found     : Boolean;
   begin
      Dispatched := False;
      Reap_Dead_Rings;
      Arm_All_Rings (Guard, Armed);
      if not Armed then
         return;
      end if;

      Free_Slot := First_Free_Slot (Has_Slot);
      if Has_Slot then
         Next_Request (Sender, Request, Found);
         if Found then
            Disarm_All_Rings;
            Abort_Arm (Guard);
            Take (Free_Slot, Sender, Request);
            Dispatched := True;
            return;
         end if;
      end if;

      Note_Control_Checked (Guard);
      Authorize_Wait (Guard, Permit);
      Wait_Activity_Until (Permit, Deadline, Consume_Events => Consume_Events);
      Disarm_All_Rings;
      Complete_Sleep (Guard);
   end Sleep_Once;

   --  Takes one request into Free. Found: there was one.
   procedure Accept_Request (Free : Slot; Found : out Boolean) is
      Sender  : Process_ID;
      Request : Message;
   begin
      Next_Request (Sender, Request, Found);
      if Found then
         Take (Free, Sender, Request);
      end if;
   end Accept_Request;

   procedure Wait_For_Work (Deadline : Unsigned_64) is
      Dispatched : Boolean;
      pragma Warnings (Off, Dispatched);
   begin
      Sleep_Once (Deadline, Consume_Events => False, Dispatched => Dispatched);
   end Wait_For_Work;

   procedure Wait_And_Serve is
      Sender          : Process_ID;
      Request         : Message;
      Found           : Boolean;
      Ring_Progressed : Boolean;
      Dispatched      : Boolean;
   begin
      if Active_Ring_Count = 0 then
         Wait_Request (Sender, Request);
         Take (Slot'First, Sender, Request);
         return;
      end if;

      loop
         Drain_Rings (Ring_Progressed);
         if Ring_Progressed then
            return;
         end if;

         Next_Request (Sender, Request, Found);
         if Found then
            Take (Slot'First, Sender, Request);
            return;
         end if;

         if Within (Last_Ring_Work, Busy_Poll_Window_Microseconds) then
            Relax;
         else
            Sleep_Once
              (Deadline       => Wait_Forever,
               Consume_Events => True,
               Dispatched     => Dispatched);
            if Dispatched then
               return;
            end if;
         end if;
      end loop;
   end Wait_And_Serve;

   procedure Collect_Finished (Progressed : out Boolean) is
   begin
      Progressed := False;
      for Item in Slot loop
         if Requests (Item).Busy then
            if Finished (Item) then
               Complete (Item);
               Progressed := True;
            elsif not Within (Requests (Item).Started, Deadline_Microseconds)
            then
               Expire (Item);
               Progressed := True;
            end if;
         end if;
      end loop;
   end Collect_Finished;

   function Slot_Free return Boolean is
     (for some Item of Requests => not Item.Busy);

   procedure Serve (Sender : Process_ID; Request : Message) is
   begin
      for Item in Slot loop
         if not Requests (Item).Busy then
            Take (Item, Sender, Request);
            return;
         end if;
      end loop;
   end Serve;

   procedure Serve_As
     (Sender    : Process_ID;
      Request   : Message;
      State     : Device_State;
      Identity  : CuBit.Device_Identities.Identity;
      Authority : Write_Authority) is
   begin
      for Item in Slot loop
         if not Requests (Item).Busy then
            Take_As (Item, Sender, Request, State, Identity, Authority,
                     Allow_Ring => False);
            return;
         end if;
      end loop;
   end Serve_As;

   procedure Poll (Progressed : out Boolean) is
      Ring_Progressed : Boolean := False;
      Found           : Boolean;
   begin
      Collect_Finished (Progressed);
      Drain_Rings (Ring_Progressed);
      if Ring_Progressed then
         Progressed := True;
      end if;
      for Item in Slot loop
         if not Requests (Item).Busy then
            Accept_Request (Item, Found);
            exit when not Found;
            Progressed := True;
         end if;
      end loop;
   end Poll;
end CuBit.Block_Driver;
