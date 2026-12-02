------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Block_Ring_Channel;
with CuBit.Block_Ring_Layout; use CuBit.Block_Ring_Layout;
with CuBit.Busy_Poll;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with Notification_ABI;

package body CuBit.Block_Ring_Client is

   package HIPC renames CuBit.Handles.IPC;
   package MO renames CuBit.Handles.Memory_Objects;
   package N renames CuBit.Handles.Notifications;
   package Ring_Ch renames CuBit.Block_Ring_Channel;
   use type Ring_Ch.Token;

   Max_Client_Rings : constant := 16;
   subtype Slot_Index is Unsigned_32 range 1 .. Max_Client_Rings;

   Busy_Poll_Window_Microseconds : constant := 50;
   Close_Timeout_Ms              : constant := 2_000;

   type Client_Ring is limited record
      Active       : Boolean := False;
      Poisoned     : Boolean := False;
      Endpoint     : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Server_Mem   : MO.Memory := MO.No_Memory;
      Write_Base   : System.Address := System.Null_Address;
      Read_Base    : System.Address := System.Null_Address;
      Arena_Bytes  : Unsigned_64 := 0;
      Client_Wait  : N.Waitable := N.No_Waitable;
      Driver_Waker : N.Waker := N.No_Waker;
      Channel      : Ring_Ch.Client;
      Next_Tag     : Ring_Ch.Token := 1;
   end record;

   Slots : array (Slot_Index) of Client_Ring;

   procedure Reset_Ring (Ring : in out Client_Ring);
   function To_Wait_Deadline (Deadline : Unsigned_64) return Unsigned_64;
   procedure Submit_And_Wait
     (Ring_Slot : Slot_Index;
      Tag       : Ring_Ch.Token;
      Req       : Submission_Request;
      Deadline  : Unsigned_64;
      Answer    : out Completion_Result;
      Got_CQE   : out Boolean;
      Timed_Out : out Boolean);

   procedure Reset_Ring (Ring : in out Client_Ring) is
   begin
      Ring_Ch.Detach_Client (Ring.Channel);
      Ring.Active := False;
      Ring.Poisoned := False;
      Ring.Endpoint := CuBit.Handles.No_Endpoint;
      Ring.Server_Mem := MO.No_Memory;
      Ring.Write_Base := System.Null_Address;
      Ring.Read_Base := System.Null_Address;
      Ring.Arena_Bytes := 0;
      Ring.Client_Wait := N.No_Waitable;
      Ring.Driver_Waker := N.No_Waker;
      Ring.Next_Tag := 1;
   end Reset_Ring;

   --  Convert a CuBit.Messages millisecond deadline (Wait_Forever or ms clock)
   --  to a Notification_ABI microsecond deadline.
   function To_Wait_Deadline (Deadline : Unsigned_64) return Unsigned_64 is
      Now_Ms : Unsigned_64;
      Now_Us : Unsigned_64;
      Rem_Ms : Unsigned_64;
   begin
      if Deadline = Wait_Forever then
         return N.Forever;
      end if;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Now_Us := CuBit.Monotonic.Microseconds;
      if Now_Us = CuBit.Monotonic.Unavailable_Us then
         return N.Forever;
      elsif Deadline <= Now_Ms then
         return N.Now;
      end if;
      Rem_Ms := Deadline - Now_Ms;
      if Rem_Ms > (N.Forever - 1 - Now_Us) / 1_000 then
         return N.Forever;
      end if;
      return Now_Us + Rem_Ms * 1_000;
   end To_Wait_Deadline;

   function Slot_For (Endpoint : CuBit.Handles.Endpoint) return Unsigned_32 is
   begin
      if not CuBit.Handles.Valid (Endpoint) then
         return 0;
      end if;
      for Idx in Slot_Index loop
         if Slots (Idx).Active
           and then CuBit.Handles."=" (Slots (Idx).Endpoint, Endpoint)
         then
            return Idx;
         end if;
      end loop;
      return 0;
   end Slot_For;

   function Read_Buffer_For
     (Ring_Slot : Unsigned_32;
      Fallback  : System.Address) return System.Address
   is
   begin
      if Ring_Slot in Slot_Index and then Slots (Ring_Slot).Active then
         return Slots (Ring_Slot).Read_Base;
      end if;
      return Fallback;
   end Read_Buffer_For;

   procedure Close_Slot (Ring_Slot : in out Unsigned_32) is
      Msg          : Message := NULL_MESSAGE;
      Ignore_Tag   : MessageTag;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Tag, Ignore_Close);
   begin
      if Ring_Slot not in Slot_Index then
         Ring_Slot := 0;
         return;
      end if;
      declare
         Ring : Client_Ring renames Slots (Ring_Slot);
      begin
         if Ring.Active then
            if CuBit.Handles.Valid (Ring.Endpoint) then
               Msg.tag := (label => OP_CLOSE_RING, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               Ignore_Tag := capCall (Ring.Endpoint, Msg, Deadline_After (Close_Timeout_Ms));
            end if;
            Ring_Ch.Detach_Client (Ring.Channel);
            if MO.Valid (Ring.Server_Mem) then
               CuBit.Memory_Loans.Close_Mapped (Ring.Server_Mem);
            end if;
            if N.Valid (Ring.Driver_Waker) then
               Ignore_Close := N.Close (Ring.Driver_Waker);
            end if;
            if N.Valid (Ring.Client_Wait) then
               Ignore_Close := N.Close (Ring.Client_Wait);
            end if;
            Reset_Ring (Ring);
         end if;
      end;
      Ring_Slot := 0;
   end Close_Slot;

   procedure Close_For_Endpoint (Endpoint : CuBit.Handles.Endpoint) is
      Idx : Unsigned_32 := Slot_For (Endpoint);
   begin
      if Idx /= 0 then
         Close_Slot (Idx);
      end if;
   end Close_For_Endpoint;

   procedure Open_For_Endpoint
     (Endpoint   : CuBit.Handles.Endpoint;
      Data_Pages : Unsigned_64;
      Loan       : in out CuBit.Memory_Loans.Buffer;
      Write_Base : out System.Address;
      Read_Base  : out System.Address;
      Ring_Slot  : out Unsigned_32;
      OK         : out Boolean;
      Deadline   : Unsigned_64 := CuBit.Messages.Wait_Forever)
   is
      use type N.ABI.Outcome;

      Free_Slot    : Unsigned_32 := 0;
      Loan_OK      : Boolean := False;
      Client_Wait  : N.Waitable := N.No_Waitable;
      Client_Waker : N.Waker := N.No_Waker;
      Server_Mem   : MO.Memory := MO.No_Memory;
      Server_Base  : System.Address := System.Null_Address;
      Mapped_Bytes : Unsigned_64 := 0;
      Mapped_OK    : Boolean := False;
      Min_Server   : constant Unsigned_64 :=
        (Server_Ring_Pages + Data_Pages) * Page_Bytes;
      Msg          : Message := NULL_MESSAGE;
      Call_Res     : HIPC.Call_Result;
      Driver_Wake  : HIPC.Accepted_Waker;
      Ignore_Close : Boolean;
      Ignore_HC    : HIPC.Close_Result;
      pragma Unreferenced (Ignore_Close, Ignore_HC);

      procedure Fallback_Legacy;
      procedure Fallback_Legacy is
      begin
         if MO.Valid (Server_Mem) then
            CuBit.Memory_Loans.Close_Mapped (Server_Mem);
         end if;
         if N.Valid (Client_Waker) then
            Ignore_Close := N.Close (Client_Waker);
         end if;
         if N.Valid (Client_Wait) then
            Ignore_Close := N.Close (Client_Wait);
         end if;
         Write_Base := Loan.Base;
         Read_Base := Loan.Base;
         Ring_Slot := 0;
         OK := True;
      end Fallback_Legacy;
   begin
      Write_Base := System.Null_Address;
      Read_Base := System.Null_Address;
      Ring_Slot := 0;
      OK := False;

      if Data_Pages = 0 or else Data_Pages > Unsigned_64 (Max_Data_Pages) then
         return;
      end if;

      Close_For_Endpoint (Endpoint);

      if not CuBit.Memory_Loans.Ready (Loan) then
         CuBit.Memory_Loans.Create_Mapped (Client_Ring_Pages + Data_Pages, Loan, Loan_OK);
         if not Loan_OK then
            return;
         end if;
      end if;

      for Idx in Slot_Index loop
         if not Slots (Idx).Active then
            Free_Slot := Idx;
            exit;
         end if;
      end loop;

      if Free_Slot = 0 or else Loan.Pages < Client_Ring_Pages + Data_Pages then
         Fallback_Legacy;
         return;
      end if;

      if N.Create (N.Own_Process, Client_Wait) /= N.ABI.Ok then
         Fallback_Legacy;
         return;
      end if;
      if N.Mint_Waker (Client_Wait, Badge => 1, Grant => False, Result => Client_Waker)
        /= N.ABI.Ok
      then
         Fallback_Legacy;
         return;
      end if;

      --  Zero page 0 header before handing a read-only mapping to the driver.
      declare
         type Header_Page is array (0 .. Page_Bytes - 1) of Unsigned_8;
         Header : Header_Page with Import, Address => Loan.Base;
      begin
         Header := [others => 0];
      end;

      Msg.tag := (label => OP_OPEN_RING, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Data_Pages, others => 0];
      --  Producer owns: driver maps client SQ + write arena strictly read-only.
      Call_Res := HIPC.Call_With
        (Target   => Endpoint,
         Msg      => Msg,
         Deadline => Deadline,
         Handles  =>
           [1 => CuBit.Memory_Loans.Lend (Loan, Writable => False),
            2 => HIPC.Moved (Client_Waker)],
         Capacity => 2);
      if Call_Res.Sent_Taken then
         Client_Waker := N.No_Waker;
      end if;

      if not Call_Res.Answered
        or else Msg.tag.label /= REPLY_OK
        or else Msg.tag.length /= 1
        or else Msg.words (0) /= Data_Pages * Page_Bytes
        or else Call_Res.Received.Count /= 2
      then
         for I in 1 .. Call_Res.Received.Count loop
            Ignore_HC := HIPC.Close (HIPC.Carried_At (Call_Res.Received, I));
         end loop;
         --  If the driver accepted OP_OPEN_RING but our reply validation
         --  rejected it, tell the driver to release the slot immediately.
         if Call_Res.Answered and then Msg.tag.label = REPLY_OK then
            declare
               Close_Msg  : Message := NULL_MESSAGE;
               Ignore_Tag : MessageTag;
               pragma Unreferenced (Ignore_Tag);
            begin
               Close_Msg.tag := (label => OP_CLOSE_RING, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0);
               Ignore_Tag := capCall (Endpoint, Close_Msg, Deadline_After (Close_Timeout_Ms));
            end;
         end if;
         Fallback_Legacy;
         return;
      end if;

      --  Producer owns: client maps driver CQ + read arena strictly read-only.
      CuBit.Memory_Loans.Map_Carried
        (Item         => HIPC.Carried_At (Call_Res.Received, 1),
         Min_Bytes    => Min_Server,
         Writable     => False,
         Mem          => Server_Mem,
         Base         => Server_Base,
         Mapped_Bytes => Mapped_Bytes,
         OK           => Mapped_OK);
      if not Mapped_OK or else Mapped_Bytes < Min_Server then
         Ignore_HC := HIPC.Close (HIPC.Carried_At (Call_Res.Received, 2));
         declare
            Close_Msg  : Message := NULL_MESSAGE;
            Ignore_Tag : MessageTag;
            pragma Unreferenced (Ignore_Tag);
         begin
            Close_Msg.tag := (label => OP_CLOSE_RING, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
            Ignore_Tag := capCall (Endpoint, Close_Msg, Deadline_After (Close_Timeout_Ms));
         end;
         Fallback_Legacy;
         return;
      end if;

      Driver_Wake := HIPC.Accept_Waker (HIPC.Carried_At (Call_Res.Received, 2));
      if not Driver_Wake.OK then
         Ignore_HC := HIPC.Close (HIPC.Carried_At (Call_Res.Received, 2));
         declare
            Close_Msg  : Message := NULL_MESSAGE;
            Ignore_Tag : MessageTag;
            pragma Unreferenced (Ignore_Tag);
         begin
            Close_Msg.tag := (label => OP_CLOSE_RING, length => 0,
                              protocol => 0, ipc => <>, reserved => 0);
            Ignore_Tag := capCall (Endpoint, Close_Msg, Deadline_After (Close_Timeout_Ms));
         end;
         Fallback_Legacy;
         return;
      end if;

      declare
         Ring : Client_Ring renames Slots (Free_Slot);
      begin
         Ring.Active := True;
         Ring.Poisoned := False;
         Ring.Endpoint := Endpoint;
         Ring.Server_Mem := Server_Mem;
         Ring.Write_Base := Loan.Base + Client_Arena_Offset;
         Ring.Read_Base := Server_Base + Server_Arena_Offset;
         Ring.Arena_Bytes := Data_Pages * Page_Bytes;
         Ring.Client_Wait := Client_Wait;
         Ring.Driver_Waker := Driver_Wake.Value;
         Ring.Next_Tag := 1;
         Ring_Ch.Attach_Client
           (Ring.Channel,
            Own_Region    => Loan.Base,
            Server_Region => Server_Base);
         Write_Base := Ring.Write_Base;
         Read_Base := Ring.Read_Base;
      end;
      Ring_Slot := Free_Slot;
      OK := True;
   end Open_For_Endpoint;

   procedure Submit_And_Wait
     (Ring_Slot : Slot_Index;
      Tag       : Ring_Ch.Token;
      Req       : Submission_Request;
      Deadline  : Unsigned_64;
      Answer    : out Completion_Result;
      Got_CQE   : out Boolean;
      Timed_Out : out Boolean)
   is
      Ring        : Client_Ring renames Slots (Ring_Slot);
      Submitted   : Boolean := False;
      Ring_Peer   : Boolean := False;
      Completion  : Ring_Ch.Queues.Completion;
      Got         : Boolean := False;
      Start_TSC   : Unsigned_64;
      Wait_Result : Unsigned_64;
      Ignore_Wake : Unsigned_64;
      pragma Unreferenced (Ignore_Wake);
   begin
      Answer := (others => <>);
      Got_CQE := False;
      Timed_Out := False;

      if not Ring.Active or else Ring.Poisoned then
         return;
      end if;

      Ring_Ch.Submit (Ring.Channel, Tag, Req, Submitted, Ring_Peer);
      if not Submitted then
         return;
      end if;
      if Ring_Peer then
         Ignore_Wake := N.Wake (Ring.Driver_Waker);
      end if;

      --  Poll briefly in userspace before sleeping on our dedicated Waitable.
      Start_TSC := CuBit.Busy_Poll.Now;
      loop
         Ring_Ch.Reap (Ring.Channel, Completion, Got);
         if Got then
            Answer := Completion.Answer;
            Got_CQE := Completion.Tag = Tag;
            if not Got_CQE then
               Ring.Poisoned := True;
            end if;
            return;
         end if;

         if CuBit.Busy_Poll.Within (Start_TSC, Busy_Poll_Window_Microseconds) then
            CuBit.Busy_Poll.Relax;
         else
            --  Dekker-ordered sleep via Request_Channels.
            if Ring_Ch.Arm_For_Completions (Ring.Channel) then
               Wait_Result := N.Wait (Ring.Client_Wait, To_Wait_Deadline (Deadline));
               Ring_Ch.Disarm_For_Completions (Ring.Channel);
               if Wait_Result = 0
                 and then not Ring_Ch.Completions_Waiting (Ring.Channel)
               then
                  --  Poison the ring so subsequent calls cannot reuse the
                  --  shared arena or desync CQEs while this I/O is still in
                  --  flight on the driver; caller must Close_Slot to recover.
                  Ring.Poisoned := True;
                  Timed_Out := True;
                  return;
               elsif Notification_ABI.Is_Status (Wait_Result) then
                  Ring.Poisoned := True;
                  return;
               end if;
            end if;
            Start_TSC := CuBit.Busy_Poll.Now;
         end if;
      end loop;
   end Submit_And_Wait;

   procedure Transfer
     (Endpoint          : CuBit.Handles.Endpoint;
      Ring_Slot         : Unsigned_32;
      Loan              : CuBit.Memory_Loans.Buffer;
      Write             : Boolean;
      First_Block       : Unsigned_64;
      Block_Count       : Unsigned_64;
      Logical_Size      : Logical_Block_Size;
      Arena_Offset      : Unsigned_64 := 0;
      Force_Unit_Access : Boolean := False;
      Moved             : out Unsigned_64;
      OK                : out Boolean;
      Timed_Out         : out Boolean;
      Deadline          : Unsigned_64 := CuBit.Messages.Wait_Forever)
   is
      Expected : Unsigned_64;
   begin
      Moved := 0;
      OK := False;
      Timed_Out := False;

      if Block_Count = 0
        or else Block_Count > Unsigned_64'Last / Unsigned_64 (Logical_Size)
      then
         return;
      end if;
      Expected := Block_Count * Unsigned_64 (Logical_Size);

      if Ring_Slot in Slot_Index and then Slots (Ring_Slot).Poisoned then
         return;
      end if;

      if Ring_Slot in Slot_Index and then Slots (Ring_Slot).Active then
         if Block_Count > Unsigned_64 (Unsigned_32'Last)
           or else Arena_Offset > Unsigned_64 (Unsigned_32'Last)
         then
            return;
         end if;
         declare
            Ring    : Client_Ring renames Slots (Ring_Slot);
            Tag     : constant Ring_Ch.Token := Ring.Next_Tag;
            Req     : constant Submission_Request :=
              (First_Block  => First_Block,
               Block_Count  => Unsigned_32 (Block_Count),
               Arena_Offset => Unsigned_32 (Arena_Offset),
               Opcode       => (if Write then Op_Write else Op_Read),
               Flags        => (if Write and then Force_Unit_Access then Flag_FUA else Flag_None),
               Reserved     => 0);
            Answer  : Completion_Result;
            Got_CQE : Boolean;
         begin
            Ring.Next_Tag := Ring.Next_Tag + 1;
            Submit_And_Wait (Ring_Slot, Tag, Req, Deadline, Answer, Got_CQE, Timed_Out);
            if Got_CQE then
               Moved := Answer.Moved;
               OK := Answer.Status = Status_OK and then Answer.Moved = Expected;
            end if;
            return;
         end;
      end if;

      --  Legacy per-request CAP_MEMORY loan fallback (for drivers without
      --  persistent rings, such as multi-unit xhci). Legacy requests address
      --  offset 0 of Loan only.
      if Arena_Offset /= 0 then
         return;
      end if;
      declare
         Msg : Message := NULL_MESSAGE;
         Tag : MessageTag;
      begin
         Msg.tag :=
           (label    => (if Write then OP_WRITE_BLOCKS else OP_READ_BLOCKS),
            length   => 4,
            protocol => (if Write and then Force_Unit_Access then WRITE_FLAG_FUA else 0),
            ipc      => <>,
            reserved => 0);
         Msg.words := [0 => First_Block, 1 => 0, 2 => Block_Count, 3 => 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Target   => Endpoint,
            Msg      => Msg,
            Item     => Loan,
            Writable => not Write,
            Deadline => Deadline);
         if Tag.label = REPLY_TIMEOUT then
            Timed_Out := True;
         elsif Tag.label = REPLY_OK and then Tag.length = 1 then
            Moved := Msg.words (0);
            OK := Moved = Expected;
         elsif Tag.length = 1 then
            Moved := Msg.words (0);
         end if;
      end;
   end Transfer;

   procedure Flush
     (Endpoint  : CuBit.Handles.Endpoint;
      Ring_Slot : Unsigned_32;
      Durable   : out Boolean;
      Timed_Out : out Boolean;
      Deadline  : Unsigned_64 := CuBit.Messages.Wait_Forever)
   is
   begin
      Durable := False;
      Timed_Out := False;

      if Ring_Slot in Slot_Index and then Slots (Ring_Slot).Poisoned then
         return;
      end if;

      if Ring_Slot in Slot_Index and then Slots (Ring_Slot).Active then
         declare
            Ring    : Client_Ring renames Slots (Ring_Slot);
            Tag     : constant Ring_Ch.Token := Ring.Next_Tag;
            Req     : constant Submission_Request :=
              (First_Block  => 0,
               Block_Count  => 0,
               Arena_Offset => 0,
               Opcode       => Op_Flush,
               Flags        => Flag_None,
               Reserved     => 0);
            Answer  : Completion_Result;
            Got_CQE : Boolean;
         begin
            Ring.Next_Tag := Ring.Next_Tag + 1;
            Submit_And_Wait (Ring_Slot, Tag, Req, Deadline, Answer, Got_CQE, Timed_Out);
            Durable := Got_CQE and then Answer.Status = Status_OK;
            return;
         end;
      end if;

      declare
         Msg : Message := NULL_MESSAGE;
         Tag : MessageTag;
      begin
         Msg.tag := (label => OP_FLUSH_DEVICE, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Tag := capCall (Endpoint, Msg, Deadline);
         if Tag.label = REPLY_TIMEOUT then
            Timed_Out := True;
         else
            Durable := Tag.label = REPLY_OK
              and then Tag.length = 1
              and then Msg.words (0) = 0;
         end if;
      end;
   end Flush;

end CuBit.Block_Ring_Client;
