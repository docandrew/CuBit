------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2021 Jon Andrew
--
--  @summary
--  IPC Messages / Syscalls
--
--  Full multi-word IPC wrappers matching kernel Process.IPC.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements;
with System.Machine_Code; use System.Machine_Code;
with CuBit.Call_Census;
with CuBit.Published_Clock;
with CuBit.Bootstrap_Client;
with CuBit.Waits;
with CuBit.Readiness;
with CuBit.Channel_Bells;
with Endpoint_ABI;
with Channel_Wake_ABI;
with Notification_ABI;
with Readiness_Publication;
with CuBit.System_Facts;
with CuBit.Handles.Control;
with CuBit.Handles.Devices;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;

package body CuBit.Messages is

   --  syscall
   --  Ada interface to syscall instruction (x86_64)
   --
   --  Note: The syscall instruction clobbers RCX (return address) and
   --  R11 (RFLAGS). The kernel entry moves R10 -> RCX for arg3, so arg3
   --  must go into R10 from userspace.
   --  CuBit's kernel preserves all other general-purpose registers, including
   --  RDI/RSI/RDX (input-only operands below). R10/R8/R9 are clobbers here
   --  because this wrapper itself loads them before entering the kernel.

   function syscall
     (call : Unsigned_64; arg0 : Unsigned_64 := 0; arg1 : Unsigned_64 := 0;
      arg2 : Unsigned_64 := 0; arg3 : Unsigned_64 := 0;
      arg4 : Unsigned_64 := 0; arg5 : Unsigned_64 := 0) return Unsigned_64
   is
      use ASCII;

      ret : Unsigned_64;
   begin
      CuBit.Call_Census.Note (call);
      --  Use proper register constraints so the compiler places call in rax,
      --  arg0 in rdi, arg1 in rsi, arg2 in rdx.  For r10/r8/r9, which lack
      --  single-letter constraints, we use explicit mov from "rm" operands.
      --  The "=a" output captures the return value from rax in the same asm
      --  block, avoiding the split-block bug where rax could be clobbered
      --  between two separate Asm statements.
      Asm
        ("mov %5, %%r10" & LF &
         "mov %6, %%r8" & LF &
         "mov %7, %%r9" & LF &
         "syscall",
         Outputs => (Unsigned_64'Asm_Output ("=a", ret)),
         Inputs =>
           (Unsigned_64'Asm_Input ("a", call),
            Unsigned_64'Asm_Input ("D", arg0),
            Unsigned_64'Asm_Input ("S", arg1),
            Unsigned_64'Asm_Input ("d", arg2),
            Unsigned_64'Asm_Input ("rm", arg3),
            Unsigned_64'Asm_Input ("rm", arg4),
            Unsigned_64'Asm_Input ("rm", arg5)),
         Clobber => "r10, rcx, r8, r9, r11, memory",
         Volatile => True);

      return ret;
   end syscall;

   --  The kernel's results (Notification_ABI.Activity_*).
   Activity_Deadline : constant Unsigned_64 := Notification_ABI.Activity_Deadline;
   Activity_Work     : constant Unsigned_64 := Notification_ABI.Activity_Work;
   Activity_Event    : constant Unsigned_64 := Notification_ABI.Activity_Event;

   --  A wait took an entry for this process (a notice or doorbell wake):
   --  every readiness tracker counts it consumed, and a wake tells the
   --  channels to look.
   procedure Took_By_Wait (Word : Unsigned_64);
   procedure Took_By_Wait (Word : Unsigned_64) is
   begin
      if Word = Activity_Event then
         CuBit.Readiness.Note_Taken (CuBit.Readiness.Events);
      elsif Word = Activity_Work then
         CuBit.Channel_Bells.Note_Wake;
      end if;
   end Took_By_Wait;

   --  Stop (see the spec). Set once at startup, before the first receive.
   Disposition : Stop_Disposition := Program_Reads_Stop;
   Quiesce_Step : Quiesce_Procedure := null;
   --  The Stop is being answered: a receive inside Quiesce_Step that sees
   --  another Stop leaves it to the answer already running.
   Answering_Stop : Boolean := False;

   procedure Exit_On_Stop is
   begin
      Quiesce_Step := null;
      Disposition := Exit_At_Once;
   end Exit_On_Stop;

   procedure On_Stop (Quiesce : not null Quiesce_Procedure) is
   begin
      Quiesce_Step := Quiesce;
      Disposition := Quiesce_Then_Exit;
   end On_Stop;

   function Stop_Answer return Stop_Disposition is (Disposition);

   procedure Answer_Stop (Msg : Message; From : Process_ID) is
      Ignore : Unsigned_64;
   begin
      if Disposition = Program_Reads_Stop or else Answering_Stop
        or else not Is_Kernel_Stop (Msg.tag.label, Msg.tag.length, From, Msg.words (0))
      then
         return;
      end if;
      Answering_Stop := True;
      if Disposition = Quiesce_Then_Exit and then Quiesce_Step /= null then
         Quiesce_Step.all;
      end if;
      Ignore := syscall (SYSCALL_EXIT, Stopped_Exit_Code);
   end Answer_Stop;

   --  IPC revision 2, E3: controls and exit/fault reports are fetched via
   --  CAP_PROCESS Calls only when Readiness.Events advances (kernel
   --  Wake_Process_Event / Process.Reports), never on channel-ring wakes.
   --  Bound-notification root badges from Wait_For_Activity_Or_Event let
   --  subsystems (launch notices, display GPU watch) poll their leaf
   --  notification only when its badge actually fired.
   Drain_Kernel_Events  : Boolean := False;
   Last_Events_Produced : CuBit.Readiness.Count := 0;
   Pending_Wake_Badges  : Unsigned_64 := 0;
   Unclassified_Wake    : Boolean := False;

   function Take_Wake_Badge (Mask : Unsigned_64) return Boolean is
      Hit : constant Boolean := (Pending_Wake_Badges and Mask) /= 0;
   begin
      if Hit then
         Pending_Wake_Badges := Pending_Wake_Badges and (not Mask);
      end if;
      return Hit;
   end Take_Wake_Badge;

   procedure Refresh_Process_Events;
   procedure Refresh_Process_Events is
      use type CuBit.Readiness.Count;
      Now_Produced : constant CuBit.Readiness.Count :=
        CuBit.Readiness.Produced (CuBit.Readiness.Events);
   begin
      if Now_Produced /= Last_Events_Produced then
         Last_Events_Produced := Now_Produced;
         Drain_Kernel_Events := True;
      end if;
   end Refresh_Process_Events;

   function Should_Poll_Exit_Notices (From_Wake : out Boolean) return Boolean;
   function Should_Poll_Exit_Notices (From_Wake : out Boolean) return Boolean is
      package Ctl renames CuBit.Handles.Control;
      package N renames CuBit.Handles.Notifications;
   begin
      From_Wake := False;
      if Ctl.Launch_Notices_Deferred or else not Ctl.Has_Launch_Notices then
         return False;
      end if;
      if not Ctl.Launch_Notice_Wake_Bound then
         return True;
      end if;
      if Take_Wake_Badge (N.Notice_Root_Badge) then
         From_Wake := True;
         return True;
      end if;
      if Ctl.Launch_Notice_Drain_Pending then
         return True;
      end if;
      if Unclassified_Wake then
         Unclassified_Wake := False;
         return True;
      end if;
      return False;
   end Should_Poll_Exit_Notices;

   procedure Take_Process_Event (Msg : out Message; Found : out Boolean);
   procedure Take_Process_Event (Msg : out Message; Found : out Boolean) is
      Kind   : Unsigned_64;
      Sender : Process_ID;
      Label  : Unsigned_32;
      Length : Unsigned_8;
      Tag    : Unsigned_64;
      W0, W1, W2, W3 : Unsigned_64;
      From_Wake : Boolean;
   begin
      Msg := NULL_MESSAGE;
      Found := False;
      if Drain_Kernel_Events then
         CuBit.Handles.Control.Take_Control (Kind, Sender, Found);
         if Found then
            Msg.tag := (label => Control_Event_Label, length => Control_Event_Length,
                        protocol => 0, ipc => No_IPC_Flags, reserved => 0);
            Msg.words := [Kind, To_Word (Sender), 0, 0];
            return;
         end if;
         CuBit.Handles.Control.Take_Next_Report (Label, Length, W0, W1, W2, W3, Found);
         if Found then
            Msg.tag := (label => Label, length => Length,
                        protocol => 0, ipc => No_IPC_Flags, reserved => 0);
            Msg.words := [W0, W1, W2, W3];
            return;
         end if;
         Drain_Kernel_Events := False;
      end if;
      if Should_Poll_Exit_Notices (From_Wake) then
         CuBit.Handles.Control.Take_Exit_Notice
           (Label, Length, Tag, W0, W1, W2, Found, From_Wake_Badge => From_Wake);
         if Found then
            Msg.tag := (label => Label, length => Length,
                        protocol => 0, ipc => No_IPC_Flags, reserved => 0);
            Msg.authorityTag := Tag;
            Msg.words := [W0, W1, W2, 0];
            return;
         end if;
      end if;
   end Take_Process_Event;

   procedure Promote_Wake_Event (Msg : in out Message; From : in out Process_ID);
   procedure Promote_Wake_Event (Msg : in out Message; From : in out Process_ID) is
      PE_Msg   : Message;
      PE_Found : Boolean;
   begin
      if From = No_Process and then Msg.tag.label = Channel_Wake_ABI.Wake_Label then
         Pending_Wake_Badges := Pending_Wake_Badges or Msg.words (0);
         Refresh_Process_Events;
         Take_Process_Event (PE_Msg, PE_Found);
         if PE_Found then
            Msg := PE_Msg;
         end if;
      end if;
   end Promote_Wake_Event;

   function Wait_For_Activity_Until (Deadline : Unsigned_64)
      return Activity_Result
   is
      Result : Unsigned_64;
   begin
      if CuBit.Bootstrap_Client.Has_Deferred then
         return Work_Available;
      end if;
      Result := CuBit.Waits.Wait_Activity (CuBit.Waits.Milliseconds (Deadline));
      Took_By_Wait (Result);
      case Result is
         when Activity_Work =>
            Unclassified_Wake := True;
            return Work_Available;
         when Activity_Deadline => return Deadline_Reached;
         when others => return Unavailable;
      end case;
   end Wait_For_Activity_Until;

   procedure Wait_For_Activity_Or_Event
     (Deadline : Unsigned_64; Event : aliased out Message; Result : out Wake_Result)
   is
      Word : Unsigned_64;
   begin
      Event := NULL_MESSAGE;
      Word := CuBit.Waits.Wait_Activity
        (CuBit.Waits.Milliseconds (Deadline),
         Unsigned_64 (System.Storage_Elements.To_Integer (Event'Address)));
      Took_By_Wait (Word);
      Result := (case Word is
                   when Activity_Event    => Event_Taken,
                   when Activity_Work     => Work_Available,
                   when Activity_Deadline => Deadline_Reached,
                   when others            => Unavailable);
      if Result = Event_Taken then
         declare
            From : Process_ID := No_Process;
         begin
            Promote_Wake_Event (Event, From);
         end;
         if Event.tag.label = Channel_Wake_ABI.Wake_Label then
            Event := NULL_MESSAGE;
            Result := Work_Available;
         else
            Answer_Stop (Event, No_Process);   --  only kernel notices are taken
         end if;
      end if;
   end Wait_For_Activity_Or_Event;

   --  The receive family is REPLY_RECV (Endpoint_ABI), through
   --  CuBit.Handles.IPC: callers waiting at this process's endpoint are
   --  taken one process at a time, with queued messages, events and
   --  kernel notices in the mailbox's fair order.

   --  The sender of what a receive took: a process, No_Process for the
   --  kernel's notice or event, and No_Process too when nothing was received
   --  (Nothing, Refused): no sender is ever built from those.
   function Sender_Of (Result : Unsigned_64) return Process_ID is
     (if Endpoint_ABI.Received (Result) then From_Word (Result) else No_Process);

   procedure receive (from : out Process_ID; msg : out Message) is
      Found : Boolean;
   begin
      if Drain_Kernel_Events or else CuBit.Handles.Control.Launch_Notice_Drain_Pending then
         Take_Process_Event (msg, Found);
         if Found then
            from := No_Process;
            Answer_Stop (msg, No_Process);
            return;
         end if;
      end if;
      declare
         result : constant Unsigned_64 := CuBit.Handles.IPC.Receive_Request (msg, Wait_Forever);
      begin
         if result = Endpoint_ABI.Notification_Woken then
            from := No_Process;
            Unclassified_Wake := True;
            Refresh_Process_Events;
            Take_Process_Event (msg, Found);
            if Found then
               Answer_Stop (msg, No_Process);
               return;
            end if;
            msg := NULL_MESSAGE;
            msg.tag := (label => Channel_Wake_ABI.Wake_Label,
                        length => Channel_Wake_ABI.Notice_Words, protocol => 0,
                        ipc => No_IPC_Flags, reserved => 0);
            msg.words (0) := Channel_Wake_ABI.Wake_Word_Notice;
            return;
         end if;
         from := Sender_Of (result);
         if Endpoint_ABI.Received (result) then
            Promote_Wake_Event (msg, from);
            Answer_Stop (msg, from);
         else
            msg := NULL_MESSAGE;
         end if;
      end;
   end receive;

   procedure receiveUntil
     (deadlineMs : Unsigned_64;
      from       : out Process_ID;
      msg        : out Message;
      received   : out Boolean)
   is
      Found : Boolean;
   begin
      if Drain_Kernel_Events or else CuBit.Handles.Control.Launch_Notice_Drain_Pending then
         Take_Process_Event (msg, Found);
         if Found then
            from := No_Process;
            received := True;
            Answer_Stop (msg, No_Process);
            return;
         end if;
      end if;
      declare
         result : constant Unsigned_64 :=
           CuBit.Handles.IPC.Receive_Request (msg, deadlineMs);
      begin
         if result = Endpoint_ABI.Notification_Woken then
            from := No_Process;
            received := True;
            Unclassified_Wake := True;
            Refresh_Process_Events;
            Take_Process_Event (msg, Found);
            if Found then
               Answer_Stop (msg, No_Process);
               return;
            end if;
            msg := NULL_MESSAGE;
            msg.tag := (label => Channel_Wake_ABI.Wake_Label,
                        length => Channel_Wake_ABI.Notice_Words, protocol => 0,
                        ipc => No_IPC_Flags, reserved => 0);
            msg.words (0) := Channel_Wake_ABI.Wake_Word_Notice;
         elsif not Endpoint_ABI.Received (result) then
            from := No_Process;
            received := False;
         else
            from := From_Word (result);
            received := True;
            Promote_Wake_Event (msg, from);
            Answer_Stop (msg, from);
         end if;
      end;
   end receiveUntil;

   function reply
     (replyTo : Process_ID; msg : Message) return Unsigned_64 is
     (if CuBit.Handles.IPC.Answer_Current (replyTo, msg) then 1 else 0);

   function replyCap
     (saved : CuBit.Handles.Reply; msg : Message) return Unsigned_64 is
     (if CuBit.Handles.IPC.Answer (saved, msg) then 1 else 0);

   procedure replyWait
     (replyTo  : Process_ID;
      replyMsg : Message;
      from     : out Process_ID;
      msg      : in out Message)
   is
      result : constant Unsigned_64 :=
        CuBit.Handles.IPC.Reply_And_Receive (replyTo, replyMsg, msg);
      Found : Boolean;
   begin
      if result = Endpoint_ABI.Notification_Woken then
         from := No_Process;
         Unclassified_Wake := True;
         Refresh_Process_Events;
         Take_Process_Event (msg, Found);
         if Found then
            Answer_Stop (msg, No_Process);
            return;
         end if;
         msg := NULL_MESSAGE;
         msg.tag := (label => Channel_Wake_ABI.Wake_Label,
                     length => Channel_Wake_ABI.Notice_Words, protocol => 0,
                     ipc => No_IPC_Flags, reserved => 0);
         msg.words (0) := Channel_Wake_ABI.Wake_Word_Notice;
         return;
      end if;
      from := Sender_Of (result);
      if Endpoint_ABI.Received (result) then
         Promote_Wake_Event (msg, from);
         Answer_Stop (msg, from);
      else
         msg := NULL_MESSAGE;
      end if;
   end replyWait;

   --  Requests only: never an event.
   procedure Poll_Service_Request
     (from  : out Process_ID;
      msg   : out Message;
      found : out Boolean)
   is
      ret : constant Unsigned_64 :=
        CuBit.Handles.IPC.Receive_Request (msg, 0, Requests_Only => True);
   begin
      --  A request always has a sender (identity word nonzero).
      found := Endpoint_ABI.Received (ret) and then ret /= 0;
      from := (if found then From_Word (ret) else No_Process);
   end Poll_Service_Request;

   --  The mixed look: it can consume events, so call sites should look
   --  unusual on purpose.
   procedure Poll_Any_Ipc
     (from  : out Process_ID;
      msg   : out Message;
      found : out Boolean)
   is
      ret : constant Unsigned_64 := CuBit.Handles.IPC.Receive_Request (msg, 0);
   begin
      --  found: a message with a sender. A kernel notice (sender word 0)
      --  is reported as before: not found, the message filled in.
      found := Endpoint_ABI.Received (ret) and then ret /= 0;
      from := (if found then From_Word (ret) else No_Process);
      if found then
         Answer_Stop (msg, from);
      elsif ret = 0 then
         Answer_Stop (msg, No_Process);
      end if;
   end Poll_Any_Ipc;

   --  capSend
   --  CAP_SEND: RDI=cap_slot, RSI=tag, RDX=w0, R10=w1, R8=w2, R9=w3
   --  Returns: reply tag in RAX

   function Deadline_After (Milliseconds : Unsigned_64) return Unsigned_64 is
      Now : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds;
   begin
      return (if Milliseconds >= Wait_Forever - Now then Wait_Forever else Now + Milliseconds);
   end Deadline_After;

   function capSend
     (target : CuBit.Handles.Endpoint; msg : Message; Deadline : Unsigned_64)
      return MessageTag is (CuBit.Handles.IPC.Send (target, msg, Deadline));

   --  capCall
   --  CAP_CALL: RDI=cap_slot, RSI=pointer to Message struct (in/out)
   --  Returns: reply tag in RAX

   function capCall
     (target : CuBit.Handles.Endpoint; msg : in out Message; Deadline : Unsigned_64)
      return MessageTag is
   begin
      return CuBit.Handles.IPC.Call (target, msg, Deadline);
   end capCall;

   --  Poll_Event
   --  POLL_EVENT: RDI=pointer to Message struct
   --  Returns: RAX=1 if event found, 0 if not

   function Poll_Event (msg : out Message) return Boolean is
      Found : Boolean;
   begin
      Refresh_Process_Events;
      Take_Process_Event (msg, Found);
      if Found then
         Answer_Stop (msg, No_Process);
         return True;
      end if;
      msg := NULL_MESSAGE;
      return False;
   end Poll_Event;

   function Poll_Event (msg : out Message; publisher : out Process_ID) return Boolean is
      Found : Boolean;
   begin
      publisher := No_Process;
      Refresh_Process_Events;
      Take_Process_Event (msg, Found);
      if Found then
         Answer_Stop (msg, No_Process);
         return True;
      end if;
      msg := NULL_MESSAGE;
      return False;
   end Poll_Event;

   function Registered_Driver (Driver : Unsigned_64) return Process_ID is
     (From_Word (CuBit.System_Facts.Registered (Driver)));

   Own_Identity : Unsigned_64
     with Import, Volatile, Atomic,
          Address => System.Storage_Elements.To_Address
            (Readiness_Publication.Identity_Address);

   function Own_Process_Word return Unsigned_64 is (Own_Identity);

   function Own_Process return Process_ID is (From_Word (Own_Identity));

   function killProcess
     (pid : Process_ID; authority : CuBit.Handles.Process) return Unsigned_64 is
     (if CuBit.Handles.Control.Kill (pid, authority) then 0 else Unsigned_64'Last);

   function registerDriver
     (driver : Unsigned_64; authority : CuBit.Handles.Notification) return Unsigned_64 is
     (CuBit.Handles.Devices.Register (driver, authority));

   Sink : Console_Sink := null;

   procedure Set_Console_Sink (Sink : not null Console_Sink) is
   begin
      Messages.Sink := Sink;
   end Set_Console_Sink;

   function Console_Routed return Boolean is (Sink /= null);

   procedure debugPrint (str : String) is
   begin
      if Sink /= null then
         Sink (str);
      end if;
   end debugPrint;

   procedure Console_Put (Text : System.Address; Length : Unsigned_64) is
      Bounded : constant Natural :=
        (if Length > Unsigned_64 (Natural'Last) then Natural'Last else Natural (Length));
      Item : constant String (1 .. Bounded) with Import, Address => Text;
   begin
      if Bounded > 0 then
         debugPrint (Item);
      end if;
   end Console_Put;

   --  saveReplyCap
   --  SAVE_REPLY_CAP: RDI=destSlot
   --  Returns: RAX=1 on success, 0 on failure

   --  Port I/O wrappers

   function portInp8 (ports : CuBit.Handles.IO_Ports; port : Unsigned_16) return Unsigned_64 is
     (CuBit.Handles.Devices.In_8 (ports, port));

   function portOutp8
     (ports : CuBit.Handles.IO_Ports; port : Unsigned_16; val : Unsigned_8) return Unsigned_64 is
     (if CuBit.Handles.Devices.Out_8 (ports, port, val) then 0 else Unsigned_64'Last);

   function portInp16 (ports : CuBit.Handles.IO_Ports; port : Unsigned_16) return Unsigned_64 is
     (CuBit.Handles.Devices.In_16 (ports, port));

   function portOutp16
     (ports : CuBit.Handles.IO_Ports; port : Unsigned_16; val : Unsigned_16) return Unsigned_64 is
     (if CuBit.Handles.Devices.Out_16 (ports, port, val) then 0 else Unsigned_64'Last);

   function portInp32 (ports : CuBit.Handles.IO_Ports; port : Unsigned_16) return Unsigned_64 is
     (CuBit.Handles.Devices.In_32 (ports, port));

   function portOutp32
     (ports : CuBit.Handles.IO_Ports; port : Unsigned_16; val : Unsigned_32) return Unsigned_64 is
     (if CuBit.Handles.Devices.Out_32 (ports, port, val) then 0 else Unsigned_64'Last);

   --  Device manager wrappers

   function mapInto
     (targetPID : Process_ID;
      physAddr  : Unsigned_64;
      virtAddr  : Unsigned_64;
      numPages  : Unsigned_64;
      flags     : Unsigned_64;
      authority : CuBit.Handles.Process;
      region    : CuBit.Handles.Device_Memory) return Unsigned_64 is
     (if CuBit.Handles.Control.Map_Into
           (targetPID, authority, region, physAddr, virtAddr, numPages, flags)
      then 0 else Unsigned_64'Last);

   function setLatencyContract
     (latencyClass : Unsigned_64;
      periodUs     : Unsigned_64;
      budgetUs     : Unsigned_64;
      flags        : Unsigned_64 := 0) return Unsigned_64
   is
   begin
      return syscall (SYSCALL_SET_LATENCY_CONTRACT,
                      latencyClass, periodUs, budgetUs, flags);
   end setLatencyContract;

end CuBit.Messages;
