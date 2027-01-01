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
with CuBit.Handles;

package body CuBit.Foundation.Block_Endpoint is

   use System.Storage_Elements;
   package BD      renames CuBit.Block_Devices;
   package BR      renames CuBit.Block_Requests;
   package BRL     renames CuBit.Block_Ring_Layout;
   package BW      renames CuBit.Block_Work;
   package DId     renames CuBit.Device_Identities;
   package Ring_Ch renames CuBit.Block_Ring_Channel;
   package RT      renames CuBit.Foundation.Runtime;
   use type BR.Availability;
   use type BR.Request_Kind;
   use type BR.Transfer_Direction;
   use type BR.Write_Authority;
   use type BW.Work_Kind;
   use type BW.Write_Admission;

   No_Ring : constant BRL.Ring_Count := 0;

   Data_Page_Limit : constant Unsigned_64 :=
     Unsigned_64'Min (Max_Ring_Data_Pages, Unsigned_64 (BRL.Max_Data_Pages));

   type Ring_Session is limited record
      Active            : Boolean := False;
      Owner             : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Authority_Badge   : Unsigned_64 := 0;
      Client_Base       : System.Address := System.Null_Address;
      Server_Base       : System.Address := System.Null_Address;
      Arena_Bytes       : Unsigned_64 := 0;
      Client_Mem_Word   : Unsigned_64 := 0;
      Server_Mem_Word   : Unsigned_64 := 0;
      Peer_Waker_Word   : Unsigned_64 := 0;
      Authority         : BR.Write_Authority := BR.Read_Only_Access;
      Device_Snapshot   : BR.Device_State := (Presence => BR.Faulted);
      Uses_Device_State : Boolean := False;
      Channel           : Ring_Ch.Server;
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
   Next_Poll_Ring    : BRL.Ring_Index := BRL.Ring_Index'First;
   Device            : BR.Device_State := (Presence => BR.Faulted);
   Device_Identity   : DId.Identity := DId.No_Identity;
   Expired           : Unsigned_64 := 0;
   Refused           : Unsigned_64 := 0;

   procedure Count (Event : BW.Driver_Event; Counter : in out Unsigned_64) is
   begin
      Counter := Counter + 1;
      if (Counter and (Counter - 1)) = 0 then
         Note (Event, Counter);
      end if;
   end Count;

   procedure Reset_Session (Session : in out Ring_Session) is
   begin
      Ring_Ch.Detach_Server (Session.Channel);
      Session.Active := False;
      Session.Owner := CuBit.Messages.No_Process;
      Session.Authority_Badge := 0;
      Session.Client_Base := System.Null_Address;
      Session.Server_Base := System.Null_Address;
      Session.Arena_Bytes := 0;
      Session.Client_Mem_Word := 0;
      Session.Server_Mem_Word := 0;
      Session.Peer_Waker_Word := 0;
      Session.Authority := BR.Read_Only_Access;
      Session.Device_Snapshot := (Presence => BR.Faulted);
      Session.Uses_Device_State := False;
   end Reset_Session;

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

   procedure Close_Ring_At (Idx : BRL.Ring_Index) is
      Submission : Ring_Ch.Queues.Submission;
      Got        : Boolean;
      Ring_Peer  : Boolean;
   begin
      if not Rings (Idx).Active then
         return;
      end if;
      for Item in Slot loop
         if Requests (Item).Busy and then Requests (Item).From_Ring = Idx then
            Cancel (Item);
            Post_Ring_Completion (Idx, Requests (Item).Ring_Tag, 0, BRL.Status_Error);
            Requests (Item) := (others => <>);
         end if;
      end loop;
      --  Drain any queued-but-unclaimed SQ entries before revoking the ring
      --  so a peer sleeping in Submit_And_Wait sees an error completion.
      while Ring_Ch.Can_Take (Rings (Idx).Channel) loop
         Ring_Ch.Take (Rings (Idx).Channel, Submission, Got, Ring_Peer);
         if Ring_Peer then
            RT.Wake_Block_Ring_Peer (Rings (Idx).Peer_Waker_Word);
         end if;
         exit when not Got;
         Post_Ring_Completion (Idx, Submission.Tag, 0, BRL.Status_Error);
      end loop;
      RT.Close_Block_Ring
        (Rings (Idx).Client_Mem_Word,
         Rings (Idx).Server_Mem_Word,
         Rings (Idx).Peer_Waker_Word);
      Reset_Session (Rings (Idx));
      if Active_Ring_Count > 0 then
         Active_Ring_Count := Active_Ring_Count - 1;
      end if;
   end Close_Ring_At;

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
            Close_Ring_At (Idx);
         end if;
      end loop;
   end Reap_Dead_Rings;

   procedure Handle_Open_Ring
     (Sender            : CuBit.Messages.Process_ID;
      Request           : CuBit.Messages.Message;
      State             : BR.Device_State;
      Authority         : BR.Write_Authority;
      Authority_Badge   : Unsigned_64;
      Uses_Device_State : Boolean)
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
      if not Enable_Ring
        or else Data_Page_Limit = 0
        or else State.Presence /= BR.Available
        or else Request.tag.length /= 4
        or else Request.tag.protocol /= 0
        or else Request.tag.reserved /= 0
        or else not Request.tag.ipc.Capability_Offered
        or else Request.words (0) = 0
        or else Request.words (0) > Data_Page_Limit
        or else Request.words (1) /= 0
        or else Request.words (2) /= 0
        or else Request.words (3) /= 0
      then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;

      Data_Pages := Request.words (0);

      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active
           and then CuBit.Messages."=" (Rings (Idx).Owner, Sender)
           and then Rings (Idx).Authority_Badge = Authority_Badge
         then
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
         Close_Ring_At (Existing_Idx);
      end if;

      declare
         Session : Ring_Session renames Rings (Target_Idx);
      begin
         Session.Active := True;
         Session.Owner := Sender;
         Session.Authority_Badge := Authority_Badge;
         Session.Client_Base := Client_Base;
         Session.Server_Base := Server_Base;
         Session.Arena_Bytes := Arena_Bytes;
         Session.Client_Mem_Word := Client_Mem_Word;
         Session.Server_Mem_Word := Server_Mem_Word;
         Session.Peer_Waker_Word := Peer_Waker_Word;
         Session.Authority := Authority;
         Session.Device_Snapshot := State;
         Session.Uses_Device_State := Uses_Device_State;
         Ring_Ch.Attach_Server
           (Session.Channel,
            Own_Region    => Server_Base,
            Client_Region => Client_Base);
      end;
      Active_Ring_Count := Active_Ring_Count + 1;
   end Handle_Open_Ring;

   procedure Handle_Close_Ring
     (Sender          : CuBit.Messages.Process_ID;
      Request         : CuBit.Messages.Message;
      Authority_Badge : Unsigned_64)
   is
      use type CuBit.Messages.Protocol_Flags;
   begin
      if not Enable_Ring
        or else Request.tag.length /= 0
        or else Request.tag.protocol /= 0
        or else Request.tag.reserved /= 0
      then
         RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
         return;
      end if;

      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active
           and then CuBit.Messages."=" (Rings (Idx).Owner, Sender)
           and then Rings (Idx).Authority_Badge = Authority_Badge
         then
            if Ring_Ch.Owed (Rings (Idx).Channel) > 0 then
               RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
               return;
            end if;
            Close_Ring_At (Idx);
            RT.Send_Reply (Sender, BR.Status_Reply (True, 0));
            return;
         end if;
      end loop;

      RT.Send_Reply (Sender, BR.Status_Reply (False, 0));
   end Handle_Close_Ring;

   procedure Identify
     (Sender   : CuBit.Messages.Process_ID;
      Item     : BR.Transfer_Request;
      Identity : DId.Identity)
   is
      Granted  : BR.Loan;
      Admitted : Boolean;
      Response : CuBit.Messages.Message;
   begin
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
      Requests (Free).Work      := Work;
      Requests (Free).Started   := RT.Busy_Now;
      Requests (Free).From_Ring := No_Ring;
      Requests (Free).Ring_Tag  := 0;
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
   begin
      Requests (Free).Work      := Work;
      Requests (Free).Started   := RT.Busy_Now;
      Requests (Free).Reply     := CuBit.Handles.No_Reply;
      Requests (Free).From_Ring := Ring_Idx;
      Requests (Free).Ring_Tag  := Tag;
      Select_Ring_Unit (Rings (Ring_Idx).Authority_Badge);
      Post (Free, Work);
      if Finished (Free) then
         Collect (Free, Work, Outcome);
         Finish (Free, Outcome);
         return;
      end if;
      Requests (Free).Busy := True;
   end Begin_Ring_Work;

   procedure Process_Ring_Submission
     (Free_Slot  : Slot;
      Idx        : BRL.Ring_Index;
      Submission : Ring_Ch.Queues.Submission)
   is
      Session     : Ring_Session renames Rings (Idx);
      Base_State  : constant BR.Device_State :=
        (if Session.Uses_Device_State then Device else Session.Device_Snapshot);
      Live_View   : constant BR.Device_State :=
        BR.Granted_View (Base_State, Session.Authority);
      Arena_Bound : constant Unsigned_64 :=
        Unsigned_64'Min (Session.Arena_Bytes, BRL.Max_Arena_Bytes);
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
            if Session.Authority = BR.Read_Only_Access then
               Count (BW.Write_Refused, Refused);
            end if;
            Post_Ring_Completion (Idx, Submission.Tag, 0, BRL.Status_Read_Only);
         when BRL.Rejected =>
            Post_Ring_Completion (Idx, Submission.Tag, 0, BRL.Status_Error);
      end case;
   end Process_Ring_Submission;

   procedure Take_As
     (Free              : Slot;
      Sender            : CuBit.Messages.Process_ID;
      Request           : CuBit.Messages.Message;
      State             : BR.Device_State;
      Identity          : DId.Identity;
      Authority         : BR.Write_Authority;
      Authority_Badge   : Unsigned_64;
      Uses_Device_State : Boolean)
   is
      View             : constant BR.Device_State := BR.Granted_View (State, Authority);
      Decoded          : constant BR.Decoded_Request := BR.Decode (Request, View);
      Identity_Request : constant BR.Identify_Request := BR.Decode_Identify (Request, View);
   begin
      if Request.tag.label = BD.OP_OPEN_RING then
         Handle_Open_Ring
           (Sender, Request, State, Authority, Authority_Badge, Uses_Device_State);
         return;
      elsif Request.tag.label = BD.OP_CLOSE_RING then
         Handle_Close_Ring (Sender, Request, Authority_Badge);
         return;
      end if;

      if Identity_Request.Valid then
         Identify (Sender, Identity_Request.Data, Identity);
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
   end Take_As;

   procedure Start
     (State    : BR.Device_State;
      Identity : DId.Identity)
   is
   begin
      RT.Calibrate_Busy_Poll;
      Device := State;
      Device_Identity := Identity;
   end Start;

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

   procedure Poll_Rings (Progressed : out Boolean) is
      Free_Slot  : Slot;
      Has_Slot   : Boolean;
      Submission : Ring_Ch.Queues.Submission;
      Got        : Boolean;
      Ring_Peer  : Boolean;
      Start_Idx  : constant BRL.Ring_Index := Next_Poll_Ring;
      Idx        : BRL.Ring_Index;
   begin
      Progressed := False;
      if not Enable_Ring or else Active_Ring_Count = 0 then
         return;
      end if;

      Free_Slot := First_Free_Slot (Has_Slot);
      if not Has_Slot then
         return;
      end if;

      for Offset in 0 .. BRL.Max_Rings - 1 loop
         Idx := BRL.Ring_Index (((Natural (Start_Idx) - 1 + Offset) mod BRL.Max_Rings) + 1);
         if Rings (Idx).Active and then Ring_Ch.Can_Take (Rings (Idx).Channel) then
            Ring_Ch.Take (Rings (Idx).Channel, Submission, Got, Ring_Peer);
            if Ring_Peer then
               RT.Wake_Block_Ring_Peer (Rings (Idx).Peer_Waker_Word);
            end if;
            if Got then
               Next_Poll_Ring :=
                 (if Idx = BRL.Ring_Index'Last then BRL.Ring_Index'First else Idx + 1);
               Process_Ring_Submission (Free_Slot, Idx, Submission);
               Progressed := True;
               return;
            end if;
         end if;
      end loop;
   end Poll_Rings;

   function Any_Ring_Work_Pending return Boolean is
   begin
      if not Enable_Ring or else Active_Ring_Count = 0 then
         return False;
      end if;
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active and then Ring_Ch.Can_Take (Rings (Idx).Channel) then
            return True;
         end if;
      end loop;
      return False;
   end Any_Ring_Work_Pending;

   procedure Arm_Rings (Work_Pending : out Boolean) is
   begin
      Work_Pending := False;
      if not Enable_Ring or else Active_Ring_Count = 0 then
         return;
      end if;
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active then
            if not Ring_Ch.Arm_For_Requests (Rings (Idx).Channel) then
               for Prev in BRL.Ring_Index'First .. Idx - 1 loop
                  if Rings (Prev).Active then
                     Ring_Ch.Disarm_For_Requests (Rings (Prev).Channel);
                  end if;
               end loop;
               Work_Pending := True;
               return;
            end if;
         end if;
      end loop;
   end Arm_Rings;

   procedure Disarm_Rings is
   begin
      if not Enable_Ring or else Active_Ring_Count = 0 then
         return;
      end if;
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active then
            Ring_Ch.Disarm_For_Requests (Rings (Idx).Channel);
         end if;
      end loop;
   end Disarm_Rings;

   procedure Close_Rings_For_Badge (Authority_Badge : Unsigned_64) is
   begin
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active and then Rings (Idx).Authority_Badge = Authority_Badge then
            Close_Ring_At (Idx);
         end if;
      end loop;
   end Close_Rings_For_Badge;

   procedure Close_All_Rings is
   begin
      for Idx in BRL.Ring_Index loop
         Close_Ring_At (Idx);
      end loop;
   end Close_All_Rings;

   function Slot_Free return Boolean is
     (for some Item of Requests => not Item.Busy);

   function Outstanding return Boolean is
     (for some Item of Requests => Item.Busy);

   procedure Serve
     (Sender  : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message)
   is
      Authority : constant BR.Write_Authority :=
        (case Writes is
           when BW.Write_Grant_Required => BR.Authority_Of (Request.authorityTag),
           when BW.Any_Client_Writes    => BR.Writes_Granted);
   begin
      for Item in Slot loop
         if not Requests (Item).Busy then
            Take_As
              (Item, Sender, Request, Device, Device_Identity, Authority,
               Authority_Badge => Request.authorityTag, Uses_Device_State => True);
            return;
         end if;
      end loop;
   end Serve;

   procedure Serve_As
     (Sender          : CuBit.Messages.Process_ID;
      Request         : CuBit.Messages.Message;
      State           : BR.Device_State;
      Identity        : DId.Identity;
      Authority       : BR.Write_Authority;
      Authority_Badge : Unsigned_64 := 0)
   is
      Effective_Badge : constant Unsigned_64 :=
        (if Authority_Badge /= 0 then Authority_Badge else Request.authorityTag);
   begin
      for Idx in BRL.Ring_Index loop
         if Rings (Idx).Active
           and then not Rings (Idx).Uses_Device_State
           and then Rings (Idx).Authority_Badge = Effective_Badge
         then
            Rings (Idx).Device_Snapshot := State;
         end if;
      end loop;

      for Item in Slot loop
         if not Requests (Item).Busy then
            Take_As
              (Item, Sender, Request, State, Identity, Authority,
               Authority_Badge => Effective_Badge, Uses_Device_State => False);
            return;
         end if;
      end loop;
   end Serve_As;

   function Expired_Commands return Unsigned_64 is (Expired);
   function Refused_Writes return Unsigned_64 is (Refused);

end CuBit.Foundation.Block_Endpoint;
