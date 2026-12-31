------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements;
with CuBit.Block_Devices;
with CuBit.Block_Ring_Channel;
with CuBit.Block_Ring_Layout;

package body CuBit.Foundation.Block_Driver is

   use System.Storage_Elements;
   package BD      renames CuBit.Block_Devices;
   package BR      renames CuBit.Block_Requests;
   package BRL     renames CuBit.Block_Ring_Layout;
   package BW      renames CuBit.Block_Work;
   package DId     renames CuBit.Device_Identities;
   package LC      renames CuBit.Foundation.Lifecycle;
   package Ring_Ch renames CuBit.Block_Ring_Channel;
   package RT      renames CuBit.Foundation.Runtime;

   use type BR.Availability;
   use type BR.Request_Kind;
   use type BR.Transfer_Direction;
   use type BR.Write_Authority;
   use type BW.Work_Kind;
   use type BW.Write_Admission;
   use type CuBit.Messages.Activity_Result;
   use type LC.Configure_Policy;
   use type LC.Missing_Device_Policy;
   use type LC.Readiness_Mode;

   No_Ring : constant BRL.Ring_Count := 0;

   Busy_Poll_Window_Microseconds : constant RT.Microseconds := 400;
   Max_Drain_Per_Ring            : constant := 16;

   type Ring_Session is limited record
      Active          : Boolean := False;
      Owner           : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Client_Base     : System.Address := System.Null_Address;
      Server_Base     : System.Address := System.Null_Address;
      Arena_Bytes     : Unsigned_64 := 0;
      Client_Mem_Word : Unsigned_64 := 0;
      Server_Mem_Word : Unsigned_64 := 0;
      Peer_Waker_Word : Unsigned_64 := 0;
      Authority       : BR.Write_Authority := BR.Read_Only_Access;
      Channel         : Ring_Ch.Server;
   end record;

   type Request_Record is record
      Busy      : Boolean := False;
      Work      : BW.Work_Order;
      Reply     : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
      Started   : RT.TSC_Ticks := 0;
      From_Ring : BRL.Ring_Count := No_Ring;
      Ring_Tag  : Ring_Ch.Token := 0;
   end record;

   Requests          : array (Slot) of Request_Record;
   Rings             : array (BRL.Ring_Index) of Ring_Session;
   Active_Ring_Count : BRL.Ring_Count := 0;
   Next_Drain_Ring   : BRL.Ring_Index := BRL.Ring_Index'First;
   Last_Ring_Work    : RT.TSC_Ticks := 0;
   Device            : BR.Device_State := (Presence => BR.Faulted);
   Device_Identity   : DId.Identity := DId.No_Identity;
   Expired           : Unsigned_64 := 0;
   Refused           : Unsigned_64 := 0;
   Custom_Handler    : Control_Handler := null;
   Quiesced_IO       : Boolean := False;

   Quiesced_Flag     : Unsigned_32 := 0 with Atomic;
   Active_IRQ        : RT.IRQ_Handle := RT.No_IRQ_Handle;

   procedure Reset_Session (Session : in out Ring_Session) is
   begin
      Ring_Ch.Detach_Server (Session.Channel);
      Session.Active := False;
      Session.Owner := CuBit.Messages.No_Process;
      Session.Client_Base := System.Null_Address;
      Session.Server_Base := System.Null_Address;
      Session.Arena_Bytes := 0;
      Session.Client_Mem_Word := 0;
      Session.Server_Mem_Word := 0;
      Session.Peer_Waker_Word := 0;
      Session.Authority := BR.Read_Only_Access;
   end Reset_Session;

   procedure Close_All_Rings is
   begin
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active then
            RT.Close_Block_Ring
              (Rings (Idx).Client_Mem_Word,
               Rings (Idx).Server_Mem_Word,
               Rings (Idx).Peer_Waker_Word);
            Reset_Session (Rings (Idx));
         end if;
      end loop;
      Active_Ring_Count := 0;
   end Close_All_Rings;

   procedure Run_Quiesce_Once is
   begin
      if Quiesced_Flag = 0 then
         Quiesced_Flag := 1;
         Quiesced_IO := True;
         Quiesce;
         Close_All_Rings;
         RT.Close_IRQ (Active_IRQ);
      end if;
   end Run_Quiesce_Once;

   procedure Count (Event : BW.Driver_Event; Counter : in out Unsigned_64) is
   begin
      Counter := Counter + 1;
      if (Counter and (Counter - 1)) = 0 then
         Note (Event, Counter);
      end if;
   end Count;

   procedure Set_State
     (State    : BR.Device_State;
      Identity : DId.Identity)
   is
   begin
      Device := State;
      Device_Identity := Identity;
   end Set_State;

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
      Quiesced_IO := Value;
   end Set_Quiesced;

   function Is_Quiesced return Boolean is (Quiesced_IO);

   function Result_Reply
     (Work    : BW.Work_Order;
      Outcome : BW.Work_Outcome) return CuBit.Messages.Message
   is
      Response : CuBit.Messages.Message;
   begin
      case Work.Kind is
         when BW.Cache_Flush =>
            return BR.Status_Reply (Outcome.Passed, 0);
         when BW.Block_Transfer =>
            RT.Block_Settle
              (Work.Granted,
               (if Outcome.Passed or else Outcome.Moved < BR.Bytes (Work.Granted.Item)
                then Outcome.Moved else 0),
               Response);
            return Response;
      end case;
   end Result_Reply;

   procedure Post_Ring_Completion
     (Ring_Idx : BRL.Ring_Index;
      Tag      : Ring_Ch.Token;
      Moved    : Unsigned_64;
      Status   : Unsigned_32)
   is
      Session   : Ring_Session renames Rings (Ring_Idx);
      Answer    : constant BRL.Completion_Result :=
        (Moved => Moved, Status => Status, Reserved_Lo => 0, Reserved_Hi => 0);
      Ring_Peer : Boolean := False;
   begin
      if not Session.Active or else Ring_Ch.Owed (Session.Channel) = 0 then
         return;
      end if;
      Ring_Ch.Complete (Session.Channel, Tag, Answer, Ring_Peer);
      if Ring_Peer then
         RT.Wake_Block_Ring_Peer (Session.Peer_Waker_Word);
      end if;
   end Post_Ring_Completion;

   procedure Finish (Item : Slot; Outcome : BW.Work_Outcome) is
      Ring_Idx : constant BRL.Ring_Count := Requests (Item).From_Ring;
      Work     : constant BW.Work_Order := Requests (Item).Work;
      Tag      : constant Ring_Ch.Token := Requests (Item).Ring_Tag;
      Moved    : Unsigned_64 := 0;
      Status   : Unsigned_32 := BRL.Status_Error;
   begin
      if Ring_Idx /= No_Ring then
         case Work.Kind is
            when BW.Cache_Flush =>
               Status := (if Outcome.Passed then BRL.Status_OK else BRL.Status_Error);
            when BW.Block_Transfer =>
               if Outcome.Passed and then Outcome.Moved = BR.Bytes (Work.Granted.Item) then
                  Moved := Outcome.Moved;
                  Status := BRL.Status_OK;
               else
                  Moved := (if Outcome.Moved < BR.Bytes (Work.Granted.Item)
                            then Outcome.Moved else 0);
                  Status := BRL.Status_Error;
               end if;
         end case;
         Post_Ring_Completion (Ring_Idx, Tag, Moved, Status);
      else
         RT.Answer_Saved (Requests (Item).Reply, Result_Reply (Work, Outcome));
      end if;
      Requests (Item) := (others => <>);
   end Finish;

   procedure Complete_Transfer
     (Item    : Slot;
      Outcome : BW.Work_Outcome)
   is
   begin
      if Requests (Item).Busy then
         Finish (Item, Outcome);
      end if;
   end Complete_Transfer;

   procedure Complete_Flush
     (Item   : Slot;
      Passed : Boolean)
   is
   begin
      if Requests (Item).Busy then
         Finish (Item, (Passed => Passed, Moved => 0));
      end if;
   end Complete_Flush;

   procedure Complete (Item : Slot) is
      Outcome : BW.Work_Outcome;
   begin
      Collect (Item, Requests (Item).Work, Outcome);
      Finish (Item, Outcome);
   end Complete;

   procedure Expire (Item : Slot) is
   begin
      Cancel (Item);
      Count (BW.Command_Expired, Expired);
      Finish (Item, (Passed => False, Moved => 0));
   end Expire;

   procedure Identify
     (Sender   : CuBit.Messages.Process_ID;
      Item     : BR.Transfer_Request;
      Identity : DId.Identity)
   is
      Granted  : BR.Loan;
      Admitted : Boolean;
      Response : CuBit.Messages.Message;
   begin
      if not DId.Well_Formed (Identity.Model)
        or else not DId.Well_Formed (Identity.Serial)
      then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;
      RT.Block_Admit (Sender, Item, Granted, Admitted);
      if not Admitted then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;
      declare
         Block : DId.Byte_Array (1 .. Natural (BR.Bytes (Item)))
           with Import, Address => Granted.Buffer;
      begin
         Block := [others => 0];
         if Block'Length >= DId.Record_Bytes then
            Block (1 .. DId.Record_Bytes) := DId.Encode (Identity);
         end if;
      end;
      RT.Block_Settle (Granted, BR.Bytes (Item), Response);
      RT.Send_Reply (Sender, Response);
   end Identify;

   procedure Begin_Work
     (Free   : Slot;
      Sender : CuBit.Messages.Process_ID;
      Work   : BW.Work_Order)
   is
      Kept     : Boolean;
      Outcome  : BW.Work_Outcome;
      Response : CuBit.Messages.Message;
   begin
      Requests (Free).Work := Work;
      Requests (Free).Started := RT.Busy_Now;
      Requests (Free).From_Ring := No_Ring;
      Requests (Free).Ring_Tag := 0;
      Post (Free, Work);
      if Finished (Free) then
         Collect (Free, Work, Outcome);
         RT.Send_Reply (Sender, Result_Reply (Work, Outcome));
         Requests (Free) := (others => <>);
         return;
      end if;
      RT.Keep_Reply (Requests (Free).Reply, Kept);
      if Kept then
         Requests (Free).Busy := True;
      else
         Cancel (Free);
         if Work.Kind = BW.Block_Transfer then
            RT.Block_Settle (Work.Granted, 0, Response);
         end if;
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         Requests (Free) := (others => <>);
      end if;
   end Begin_Work;

   procedure Begin_Ring_Work
     (Free     : Slot;
      Ring_Idx : BRL.Ring_Index;
      Tag      : Ring_Ch.Token;
      Work     : BW.Work_Order)
   is
      Outcome : BW.Work_Outcome;
      Moved   : Unsigned_64 := 0;
      Status  : Unsigned_32 := BRL.Status_Error;
   begin
      Requests (Free).Work := Work;
      Requests (Free).Started := RT.Busy_Now;
      Requests (Free).From_Ring := Ring_Idx;
      Requests (Free).Ring_Tag := Tag;
      Post (Free, Work);
      if Finished (Free) then
         Collect (Free, Work, Outcome);
         case Work.Kind is
            when BW.Cache_Flush =>
               Status := (if Outcome.Passed then BRL.Status_OK else BRL.Status_Error);
            when BW.Block_Transfer =>
               if Outcome.Passed and then Outcome.Moved = BR.Bytes (Work.Granted.Item) then
                  Moved := Outcome.Moved;
                  Status := BRL.Status_OK;
               else
                  Moved := (if Outcome.Moved < BR.Bytes (Work.Granted.Item)
                            then Outcome.Moved else 0);
                  Status := BRL.Status_Error;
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
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active
           and then Ring_Ch.Owed (Rings (Idx).Channel) = 0
           and then not RT.Block_Ring_Peer_Alive (Rings (Idx).Client_Mem_Word)
         then
            RT.Close_Block_Ring
              (Rings (Idx).Client_Mem_Word,
               Rings (Idx).Server_Mem_Word,
               Rings (Idx).Peer_Waker_Word);
            Reset_Session (Rings (Idx));
            Active_Ring_Count := Active_Ring_Count - 1;
         end if;
      end loop;
   end Reap_Dead_Rings;

   procedure Handle_Open_Ring
     (Sender    : CuBit.Messages.Process_ID;
      Request   : CuBit.Messages.Message;
      State     : BR.Device_State;
      Authority : BR.Write_Authority)
   is
      use type CuBit.Messages.Protocol_Flags;
      Existing_Idx    : BRL.Ring_Count := No_Ring;
      Target_Idx      : BRL.Ring_Count := No_Ring;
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
      if State.Presence /= BR.Available
        or else Request.tag.length /= 4
        or else Request.tag.protocol /= 0
        or else Request.tag.reserved /= 0
        or else Request.words (0) = 0
        or else Request.words (0) > Unsigned_64 (BRL.Max_Data_Pages)
        or else Request.words (1) /= 0
        or else Request.words (2) /= 0
        or else Request.words (3) /= 0
      then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;

      Data_Pages := Request.words (0);

      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active and then CuBit.Messages."=" (Rings (Idx).Owner, Sender) then
            if Ring_Ch.Owed (Rings (Idx).Channel) > 0 then
               RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
               return;
            end if;
            Existing_Idx := Idx;
            Target_Idx := Idx;
            exit;
         elsif Target_Idx = No_Ring and then not Rings (Idx).Active then
            Target_Idx := Idx;
         end if;
      end loop;

      if Target_Idx = No_Ring then
         Reap_Dead_Rings;
         for Idx in BRL.Ring_Index loop
            if not Rings (Idx).Active then
               Target_Idx := Idx;
               exit;
            end if;
         end loop;
      end if;

      if Target_Idx = No_Ring then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;

      RT.Accept_Block_Ring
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
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;

      RT.Reply_Block_Ring_Open (Sender, Server_Mem_Word, Arena_Bytes, Sent);
      if not Sent then
         RT.Close_Block_Ring (Client_Mem_Word, Server_Mem_Word, Peer_Waker_Word);
         return;
      end if;

      if Existing_Idx /= No_Ring then
         RT.Close_Block_Ring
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
      Last_Ring_Work := RT.Busy_Now;
   end Handle_Open_Ring;

   procedure Handle_Close_Ring
     (Sender  : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message)
   is
      use type CuBit.Messages.Protocol_Flags;
   begin
      if Request.tag.length /= 0
        or else Request.tag.protocol /= 0
        or else Request.tag.reserved /= 0
      then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active and then CuBit.Messages."=" (Rings (Idx).Owner, Sender) then
            if Ring_Ch.Owed (Rings (Idx).Channel) > 0 then
               RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
               return;
            end if;
            RT.Close_Block_Ring
              (Rings (Idx).Client_Mem_Word,
               Rings (Idx).Server_Mem_Word,
               Rings (Idx).Peer_Waker_Word);
            Reset_Session (Rings (Idx));
            Active_Ring_Count := Active_Ring_Count - 1;
            RT.Send_Reply (Sender, BR.Status_Reply (True, 0));
            return;
         end if;
      end loop;
      RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
   end Handle_Close_Ring;

   procedure Dispatch_Request
     (Free    : Slot;
      Sender  : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      Handled   : Boolean := False;
      Authority : BR.Write_Authority;
   begin
      if Hot_Swap_Stop_Label /= No_Operation
        and then Request.tag.label = Raw_Label (Hot_Swap_Stop_Label)
        and then (Hot_Swap_Stop_Badge = No_Badge
                  or else Request.authorityTag = Raw_Badge (Hot_Swap_Stop_Badge))
      then
         Run_Quiesce_Once;
         RT.Reply_Message (Sender, Label => Reply_OK_Label, Length => 0);
         Done := True;
         return;
      end if;

      Handle_Other_Request (Sender, Request, Done, Handled);
      if Handled then
         return;
      end if;

      if Custom_Handler /= null then
         Custom_Handler (Sender, Request, Handled);
         if Handled then
            return;
         end if;
      end if;

      if Quiesced_IO then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;

      Authority :=
        (case Writes is
           when BW.Write_Grant_Required => BR.Authority_Of (Request.authorityTag),
           when BW.Any_Client_Writes    => BR.Writes_Granted);

      declare
         View : constant BR.Device_State := BR.Granted_View (Device, Authority);
      begin
         if Request.tag.label = BD.OP_OPEN_RING then
            Handle_Open_Ring (Sender, Request, Device, Authority);
            return;
         elsif Request.tag.label = BD.OP_CLOSE_RING then
            Handle_Close_Ring (Sender, Request);
            return;
         end if;

         declare
            Decoded          : constant BR.Decoded_Request := BR.Decode (Request, View);
            Identity_Request : constant BR.Identify_Request := BR.Decode_Identify (Request, View);
         begin
            if Identity_Request.Valid then
               Identify (Sender, Identity_Request.Data, Device_Identity);
               return;
            end if;
            case Decoded.Kind is
               when BR.Describe =>
                  RT.Send_Reply (Sender, BR.Describe_Reply (View));
               when BR.Rejected =>
                  if Request.tag.label = BD.OP_WRITE_BLOCKS
                    and then Authority = BR.Read_Only_Access
                  then
                     Count (BW.Write_Refused, Refused);
                  end if;
                  RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
               when BR.Flush =>
                  Begin_Work (Free, Sender, (Kind => BW.Cache_Flush));
               when BR.Transfer =>
                  declare
                     Granted  : BR.Loan;
                     Admitted : Boolean;
                  begin
                     RT.Block_Admit (Sender, Decoded.Data, Granted, Admitted);
                     if Admitted then
                        Begin_Work
                          (Free, Sender, (Kind => BW.Block_Transfer, Granted => Granted));
                     else
                        RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
                     end if;
                  end;
            end case;
         end;
      end;
   end Dispatch_Request;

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
      Start_Idx  : constant BRL.Ring_Index := Next_Drain_Ring;
      Idx        : BRL.Ring_Index;
      Drained    : Natural;
   begin
      Progressed := False;
      if Active_Ring_Count = 0 or else Quiesced_IO then
         return;
      end if;

      Next_Drain_Ring :=
        (if Next_Drain_Ring = BRL.Ring_Index'Last then BRL.Ring_Index'First
         else Next_Drain_Ring + 1);

      for Offset in 0 .. BRL.Max_Rings - 1 loop
         Idx := BRL.Ring_Index (((Natural (Start_Idx) - 1 + Offset) mod BRL.Max_Rings) + 1);
         if Rings (Idx).Active then
            declare
               Session     : Ring_Session renames Rings (Idx);
               Live_View   : constant BR.Device_State := BR.Granted_View (Device, Session.Authority);
               Arena_Bound : constant Unsigned_64 :=
                 Unsigned_64'Min (Session.Arena_Bytes, BRL.Max_Arena_Bytes);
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
                     RT.Wake_Block_Ring_Peer (Session.Peer_Waker_Word);
                  end if;

                  declare
                     Decoded     : constant BRL.Decoded_Submission :=
                       BRL.Decode_Submission (Submission.Item, Live_View, Arena_Bound);
                     Buffer_Addr : System.Address;
                  begin
                     case Decoded.Kind is
                        when BRL.Flush =>
                           Begin_Ring_Work
                             (Free_Slot, Idx, Submission.Tag, (Kind => BW.Cache_Flush));
                        when BRL.Transfer =>
                           if Decoded.Data.Direction = BR.Device_Write then
                              Buffer_Addr := Session.Client_Base + BRL.Client_Arena_Offset
                                + Storage_Offset (Decoded.Arena_Offset);
                           else
                              Buffer_Addr := Session.Server_Base + BRL.Server_Arena_Offset
                                + Storage_Offset (Decoded.Arena_Offset);
                           end if;
                           Begin_Ring_Work
                             (Free_Slot, Idx, Submission.Tag,
                              (Kind    => BW.Block_Transfer,
                               Granted =>
                                 (Item     => Decoded.Data,
                                  Buffer   => Buffer_Addr,
                                  Mem_Word => 0)));
                        when BRL.Refused_Read_Only =>
                           Count (BW.Write_Refused, Refused);
                           Post_Ring_Completion
                             (Idx, Submission.Tag, 0, BRL.Status_Read_Only);
                        when BRL.Rejected =>
                           Post_Ring_Completion (Idx, Submission.Tag, 0, BRL.Status_Error);
                     end case;
                  end;
                  Drained := Drained + 1;
                  Progressed := True;
                  Last_Ring_Work := RT.Busy_Now;
               end loop;
            end;
         end if;
      end loop;
   end Drain_Rings;

   function Active_Ring_Mask return BRL.Slot_Mask is
      Mask : BRL.Slot_Mask := [others => False];
   begin
      for Idx in BRL.Ring_Index loop
         Mask (Idx) := Rings (Idx).Active;
      end loop;
      return Mask;
   end Active_Ring_Mask;

   procedure Arm_All_Rings (Guard : out BRL.Wait_Guard; Armed : out Boolean) is
   begin
      Guard := BRL.Begin_Arm (Active_Ring_Mask);
      Armed := True;
      for Idx in BRL.Ring_Index loop
         if BRL.Is_Active (Guard, Idx) then
            if Ring_Ch.Arm_For_Requests (Rings (Idx).Channel) then
               BRL.Note_Ring_Armed (Guard, Idx);
            else
               for Prev in BRL.Ring_Index'First .. Idx - 1 loop
                  if BRL.Is_Active (Guard, Prev) then
                     Ring_Ch.Disarm_For_Requests (Rings (Prev).Channel);
                  end if;
               end loop;
               BRL.Abort_Arm (Guard);
               Armed := False;
               return;
            end if;
         end if;
      end loop;
   end Arm_All_Rings;

   procedure Disarm_All_Rings is
   begin
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active then
            Ring_Ch.Disarm_For_Requests (Rings (Idx).Channel);
         end if;
      end loop;
   end Disarm_All_Rings;

   procedure Collect_Finished (Progressed : out Boolean) is
   begin
      Progressed := False;
      for Item in Slot loop
         if Requests (Item).Busy then
            if Finished (Item) then
               Complete (Item);
               Progressed := True;
            elsif not RT.Busy_Within (Requests (Item).Started, Deadline_Microseconds) then
               Expire (Item);
               Progressed := True;
            end if;
         end if;
      end loop;
   end Collect_Finished;

   procedure Drain_Events (Done : in out Boolean) is
   begin
      if Deliver_Control_Events then
         declare
            Evt       : CuBit.Control_Events.Event;
            Evt_Found : Boolean;
         begin
            loop
               RT.Next_Control_Event (Evt, Evt_Found);
               exit when not Evt_Found or else Done or else RT.Stop_Requested;
               On_Event (Evt, Done);
            end loop;
         end;
      else
         RT.Serve_Control_Events;
      end if;
   end Drain_Events;

   procedure Emit_Readiness
     (Devmgr : CuBit.Handles.Endpoint;
      Ready  : Boolean)
   is
   begin
      case Readiness is
         when LC.Immediate_Zero_Word =>
            if CuBit.Handles.Valid (Devmgr) then
               RT.Report_Driver_Ready (Devmgr, Ready => Ready);
            end if;
         when LC.Custom_Report =>
            Send_Readiness (Ready);
         when LC.Deferred_From_Loop | LC.No_Ready_Endpoint =>
            null;
      end case;
   end Emit_Readiness;

   procedure Sleep_Once
     (Deadline   : Milliseconds;
      Done       : in out Boolean;
      Dispatched : out Boolean)
   is
      Guard     : BRL.Wait_Guard;
      Armed     : Boolean;
      Permit    : RT.Armed_Wait;
      Free_Slot : Slot;
      Has_Slot  : Boolean;
      Sender    : CuBit.Messages.Process_ID;
      Request   : CuBit.Messages.Message;
      Found     : Boolean;
      Activity  : CuBit.Messages.Activity_Result;
   begin
      Dispatched := False;
      Reap_Dead_Rings;
      Arm_All_Rings (Guard, Armed);
      if not Armed then
         return;
      end if;

      Free_Slot := First_Free_Slot (Has_Slot);
      if Has_Slot then
         RT.Poll_Request (Sender, Request, Found);
         if Found then
            Disarm_All_Rings;
            BRL.Abort_Arm (Guard);
            Dispatch_Request (Free_Slot, Sender, Request, Done);
            if Max_Carried_Handles > 0 then
               RT.Drain_Carried_Handles (Sender, Max_Carried_Handles);
            end if;
            Dispatched := True;
            return;
         end if;
      end if;

      BRL.Note_Control_Checked (Guard);
      RT.Authorize_Wait (Guard, Permit);
      Activity := RT.Wait_Block_Activity_Until (Permit, Deadline);
      Disarm_All_Rings;
      BRL.Complete_Sleep (Guard);
      if Activity = CuBit.Messages.Unavailable then
         RT.Sleep_Fallback (10);
      end if;
   end Sleep_Once;

   procedure Run_Retained_Wait_Loop is
      Now      : Milliseconds;
      Deadline : Milliseconds;
      Activity : CuBit.Messages.Activity_Result;
      Done     : Boolean := False;
   begin
      while not Done and then not RT.Stop_Requested loop
         Drain_Events (Done);
         exit when Done or else RT.Stop_Requested;
         Now := RT.Now_Ms;
         Deadline :=
           (if Now <= Milliseconds'Last - 5_000 then Now + 5_000
            else Milliseconds'Last);
         Activity := RT.Wait_Activity_Until (Deadline);
         if Activity = CuBit.Messages.Unavailable then
            RT.Sleep_Fallback (50);
         end if;
      end loop;
   end Run_Retained_Wait_Loop;

   procedure Run
     (Devmgr       : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification)
   is
      Present     : Boolean := False;
      IRQ_Cap     : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
      IRQ_Count   : Positive := 1;
      Init_State  : BR.Device_State := (Presence => BR.Faulted);
      Init_Ident  : DId.Identity := DId.No_Identity;
      Reg_OK      : Boolean := False;
      Done        : Boolean := False;
      From        : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Request     : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Found       : Boolean;
      IRQ_Bits    : Unsigned_64;
      Progressed  : Boolean;
      Ring_Work   : Boolean;
      Free_Slot   : Slot;
      Has_Slot    : Boolean;
      Now         : Milliseconds;
      Deadline    : Milliseconds;
      Activity    : CuBit.Messages.Activity_Result;
      Dispatched  : Boolean;
   begin
      Quiesced_Flag := 0;
      Quiesced_IO := False;
      Active_IRQ := RT.No_IRQ_Handle;
      Requests := [others => <>];
      Active_Ring_Count := 0;
      Next_Drain_Ring := BRL.Ring_Index'First;
      Expired := 0;
      Refused := 0;

      if Route_Console_To_Logstore then
         RT.Route_Logstore;
      end if;

      RT.Register_Stop (Run_Quiesce_Once'Unrestricted_Access);

      if Max_Carried_Handles > 0 then
         RT.Accept_Carried_Handles (Max_Carried_Handles);
      end if;

      RT.Calibrate_Busy_Poll;

      if Configure_Mode = LC.Wait_Configure_IPC then
         declare
            Has_Cfg          : Boolean := False;
            Cfg_Deadline     : Milliseconds := RT.Wait_Forever_Ms;
            Cfg_OK           : Boolean := False;
            Cfg_IRQ          : CuBit.Handles.Interrupt := CuBit.Handles.No_Interrupt;
            Cfg_IRQ_Count    : Positive := 1;
            Bind_Thread      : Boolean := True;
            Send_Reply       : Boolean := False;
            Reply_Label      : Operation_Label := Reply_OK_Label;
            IRQ_Before_Reply : Boolean := False;
         begin
            if Configure_Timeout_Ms /= RT.Wait_Forever_Ms then
               Now := RT.Now_Ms;
               Cfg_Deadline :=
                 (if Now <= Milliseconds'Last - Configure_Timeout_Ms
                  then Now + Configure_Timeout_Ms
                  else Milliseconds'Last);
            end if;

            loop
               Drain_Events (Done);
               exit when Done or else RT.Stop_Requested;

               RT.Poll_Request (From, Request, Found);
               if Found then
                  Has_Cfg := True;
                  exit;
               end if;

               if Cfg_Deadline /= RT.Wait_Forever_Ms
                 and then RT.Now_Ms >= Cfg_Deadline
               then
                  exit;
               end if;

               Activity := RT.Wait_Activity_Until (Cfg_Deadline);
               if Activity = CuBit.Messages.Unavailable then
                  RT.Sleep_Fallback (10);
               end if;
            end loop;

            if Done or else RT.Stop_Requested then
               Run_Quiesce_Once;
               return;
            end if;

            Configure_And_Bind
              (Has_Config            => Has_Cfg,
               From                  => From,
               Request               => Request,
               Config_OK             => Cfg_OK,
               IRQ                   => Cfg_IRQ,
               IRQ_Count             => Cfg_IRQ_Count,
               Bind_IRQ_To_Thread    => Bind_Thread,
               Send_Reply            => Send_Reply,
               Reply_Label           => Reply_Label,
               Bind_IRQ_Before_Reply => IRQ_Before_Reply);

            if Has_Cfg and then Max_Carried_Handles > 0 then
               RT.Drain_Carried_Handles (From, Max_Carried_Handles);
            end if;

            if IRQ_Before_Reply and then CuBit.Handles.Valid (Cfg_IRQ) then
               Active_IRQ := RT.Open_IRQ
                 (Cfg_IRQ, Count => Cfg_IRQ_Count, Bind_To_Thread => Bind_Thread);
            end if;

            if Has_Cfg and then Send_Reply then
               RT.Reply_Message (From, Label => Reply_Label, Length => 0);
            end if;

            if not IRQ_Before_Reply
              and then not RT.Is_IRQ_Open (Active_IRQ)
              and then CuBit.Handles.Valid (Cfg_IRQ)
            then
               Active_IRQ := RT.Open_IRQ
                 (Cfg_IRQ, Count => Cfg_IRQ_Count, Bind_To_Thread => Bind_Thread);
            end if;

            if not Cfg_OK and then Missing_Policy = LC.Exit_On_Missing then
               Emit_Readiness (Devmgr, Ready => False);
               Run_Quiesce_Once;
               return;
            end if;
         end;
      end if;

      Probe_And_Init (Present, IRQ_Cap, IRQ_Count, Init_State, Init_Ident);
      Device := Init_State;
      Device_Identity := Init_Ident;

      if RT.Stop_Requested then
         Run_Quiesce_Once;
         return;
      end if;

      if not Present then
         case Missing_Policy is
            when LC.Exit_On_Missing =>
               Emit_Readiness (Devmgr, Ready => False);
               Run_Quiesce_Once;
               return;
            when LC.Wait_Retained =>
               Emit_Readiness (Devmgr, Ready => False);
               Run_Retained_Wait_Loop;
               Run_Quiesce_Once;
               return;
            when LC.Serve_Faulted_State =>
               null;
         end case;
      end if;

      if Present
        and then not RT.Is_IRQ_Open (Active_IRQ)
        and then CuBit.Handles.Valid (IRQ_Cap)
      then
         Active_IRQ := RT.Open_IRQ (IRQ_Cap, Count => IRQ_Count, Bind_To_Thread => True);
      end if;

      if Service_Role /= No_Role then
         RT.Register_Service (Service_Role, Registration, Reg_OK);
         if not Reg_OK then
            Emit_Readiness (Devmgr, Ready => False);
            Run_Quiesce_Once;
            return;
         end if;
      end if;

      Emit_Readiness (Devmgr, Ready => True);

      loop
         exit when Done or else RT.Stop_Requested;

         Drain_Events (Done);
         exit when Done or else RT.Stop_Requested;

         Progressed := False;

         if RT.Is_IRQ_Open (Active_IRQ) then
            IRQ_Bits := RT.Poll_IRQ (Active_IRQ);
            if IRQ_Bits /= 0 then
               Progressed := True;
               On_IRQ (IRQ_Bits, Done);
               exit when Done or else RT.Stop_Requested;
            end if;
         end if;

         declare
            Comp_Progressed : Boolean;
         begin
            Collect_Finished (Comp_Progressed);
            if Comp_Progressed then
               Progressed := True;
            end if;
         end;

         Drain_Rings (Ring_Work);
         if Ring_Work then
            Progressed := True;
         end if;

         loop
            Free_Slot := First_Free_Slot (Has_Slot);
            exit when not Has_Slot;
            RT.Poll_Request (From, Request, Found);
            exit when not Found;
            Progressed := True;
            Dispatch_Request (Free_Slot, From, Request, Done);
            if Max_Carried_Handles > 0 then
               RT.Drain_Carried_Handles (From, Max_Carried_Handles);
            end if;
            exit when Done or else RT.Stop_Requested;
         end loop;
         exit when Done or else RT.Stop_Requested;

         if not Progressed then
            if Active_Ring_Count > 0
              and then not Quiesced_IO
              and then RT.Busy_Within (Last_Ring_Work, Busy_Poll_Window_Microseconds)
            then
               RT.Relax;
            else
               if Outstanding then
                  Now := RT.Now_Ms;
                  declare
                     Step_Ms : constant Milliseconds :=
                       (if RT.Is_IRQ_Open (Active_IRQ) then IRQ_Safety_Ms
                        else Poll_Interval_Ms);
                  begin
                     Deadline :=
                       (if Now <= Milliseconds'Last - Step_Ms then Now + Step_Ms
                        else Milliseconds'Last);
                  end;
               else
                  Deadline := RT.Wait_Forever_Ms;
               end if;
               Sleep_Once (Deadline, Done, Dispatched);
               exit when Done or else RT.Stop_Requested;
               if Dispatched then
                  Last_Ring_Work := RT.Busy_Now;
               end if;
            end if;
         end if;
      end loop;

      Run_Quiesce_Once;
   end Run;

end CuBit.Foundation.Block_Driver;
