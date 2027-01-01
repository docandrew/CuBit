------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Thin OS/IPC runtime seam for CuBit.Foundation.{Service,Driver,App}
--  and specialized driver generics (FOUND-001.2 / FOUND-001.3).
--
--  @description
--  The native body under userspace/lib/foundation/native/ calls kernel IPC,
--  Process_Events, Handles, Monotonic, Busy_Poll, Waits, Memory_Loans,
--  Block_Requests, and Device_Interrupts; hosted tests under
--  tests/foundation/mock/ substitute a deterministic Linux fixture verifying
--  Stop latency, Quiesce execution, automatic carried-handle cleanup,
--  bounded monotonic MMIO probes, IRQ wakes, and block ring sleep-arming
--  without QEMU.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.Block_Requests;
with CuBit.Block_Ring_Layout;
with CuBit.Control_Events;
with CuBit.Foundation.Sleep_Guard;
with CuBit.Handles;
with CuBit.Messages;

package CuBit.Foundation.Runtime is

   subtype Process_ID      is CuBit.Messages.Process_ID;
   subtype Message         is CuBit.Messages.Message;
   subtype Activity_Result is CuBit.Messages.Activity_Result;

   type Microseconds is new Unsigned_64;
   type TSC_Ticks    is new Unsigned_64;
   type IRQ_Badge    is new Unsigned_64 range 1 .. 2 ** 63 - 1;

   Default_IRQ_Badge : constant IRQ_Badge := 1;

   type Stop_Callback is access procedure;

   Wait_Forever_Ms : constant Milliseconds := Milliseconds'Last;

   --  Route console output to logstore (ABI-002).
   procedure Route_Logstore (Service_Name : String := "logstore");

   --  Configure maximum carried handles accepted per received IPC request.
   procedure Accept_Carried_Handles (Capacity : Natural);

   --  Drain and close any carried handles left unaccepted by a request handler.
   procedure Drain_Carried_Handles (From : Process_ID; Max_Handles : Natural);

   --  Register a process-wide Stop/Quiesce handler (invoked on Control_Events.Stop).
   procedure Register_Stop (Handler : not null Stop_Callback);

   --  Returns True once Stop has been delivered to this process.
   function Stop_Requested return Boolean;

   --  Register this service's role with procmgr via its startup notification.
   procedure Register_Service
     (Role         : Role_ID;
      Registration : CuBit.Handles.Notification;
      OK           : out Boolean);

   --  Drain kernel control events / grant revokes / Stop via Process_Events.
   procedure Serve_Control_Events;

   --  Pop the next non-Stop control/grant event (still runs Stop & ring defaults).
   procedure Next_Control_Event
     (Item  : out CuBit.Control_Events.Event;
      Found : out Boolean);

   --  Opt-in unconsumed raw-report retention (e.g. shell scancodes / cap faults).
   procedure Enable_Raw_Reports (Enabled : Boolean := True);
   procedure Next_Raw_Report
     (Report : out Message;
      Found  : out Boolean);

   --  Non-blocking poll for the next pending service request.
   procedure Poll_Request
     (Sender  : out Process_ID;
      Request : out Message;
      Found   : out Boolean);

   --  Block until Deadline (absolute monotonic ms) or an incoming IPC
   --  request/wake. Received is False on deadline expiry.
   procedure Receive_Request_Until
     (Deadline : Milliseconds;
      Sender   : out Process_ID;
      Request  : out Message;
      Received : out Boolean);

   --  Block until Deadline (absolute monotonic ms), IPC work, IRQ, or wake.
   function Wait_Activity_Until (Deadline : Milliseconds) return Activity_Result;

   --  Bounded fallback sleep when Wait_Activity_Until returns Unavailable
   --  or clock-backed deadline calculation is unavailable.
   procedure Sleep_Fallback (Duration_Ms : Milliseconds := 10);

   --  Current monotonic clock in milliseconds.
   function Now_Ms return Milliseconds;

   --  CPU pause hint for bounded busy/MMIO probes.
   procedure Relax;

   --  TSC-based microsecond busy-poll helpers (Block_Driver / Net_Driver).
   procedure Calibrate_Busy_Poll;
   function Busy_Now return TSC_Ticks;
   function Busy_Within
     (Since  : TSC_Ticks;
      Window : Microseconds) return Boolean;

   --  Send a short reply to the current caller.
   procedure Reply_Message
     (To     : Process_ID;
      Label  : Operation_Label;
      Length : Unsigned_8 := 0;
      W0     : Unsigned_64 := 0;
      W1     : Unsigned_64 := 0;
      W2     : Unsigned_64 := 0;
      W3     : Unsigned_64 := 0);

   --  Saved reply and full-message reply helpers.
   procedure Keep_Reply (Saved : out CuBit.Handles.Reply; Kept : out Boolean);
   procedure Answer_Saved (Saved : CuBit.Handles.Reply; Response : Message);
   procedure Send_Reply (To : Process_ID; Response : Message);

   --  Initialize and bind a thread-safe wake notification on the main loop
   --  thread, and signal it from worker/pump threads to wake Wait_Activity_Until.
   procedure Init_Main_Wake;
   procedure Wake_Main;

   --  Driver lifecycle helpers.
   procedure Report_Driver_Ready
     (Devmgr : CuBit.Handles.Endpoint;
      Ready  : Boolean);

   --  Scheduling reservations shared by audio and input drivers/apps.
   procedure Reserve_Realtime
     (Period_Us : Microseconds;
      Budget_Us : Microseconds;
      Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean);

   procedure Reserve_Interactive_Input
     (Authority : CuBit.Handles.Scheduling;
      OK        : out Boolean);

   --  Opaque IRQ receiver handle (avoids leaking native Device_Interrupts body
   --  into Linux hosted fixtures).
   type IRQ_Handle is private;
   No_IRQ_Handle : constant IRQ_Handle;

   function Open_IRQ
     (Item           : CuBit.Handles.Interrupt;
      Count          : Positive := 1;
      Bind_To_Thread : Boolean := True) return IRQ_Handle;

   function Attach_IRQ
     (H      : IRQ_Handle;
      Item   : CuBit.Handles.Interrupt;
      Offset : Natural   := 0;
      Badge  : IRQ_Badge := Default_IRQ_Badge) return Boolean;

   function Is_IRQ_Open (H : IRQ_Handle) return Boolean;
   function Poll_IRQ (H : IRQ_Handle) return Unsigned_64;
   procedure Close_IRQ (H : in out IRQ_Handle);

   --  Persistent zero-copy block ring transport & loan hooks (Block_Driver).
   procedure Accept_Block_Ring
     (Sender          : Process_ID;
      Data_Pages      : Unsigned_64;
      Client_Base     : out System.Address;
      Server_Base     : out System.Address;
      Arena_Bytes     : out Unsigned_64;
      Client_Mem_Word : out Unsigned_64;
      Server_Mem_Word : out Unsigned_64;
      Peer_Waker_Word : out Unsigned_64;
      Accepted        : out Boolean);

   procedure Reply_Block_Ring_Open
     (To              : Process_ID;
      Server_Mem_Word : Unsigned_64;
      Arena_Bytes     : Unsigned_64;
      Sent            : out Boolean);

   procedure Close_Block_Ring
     (Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64);

   procedure Wake_Block_Ring_Peer (Peer_Waker_Word : Unsigned_64);

   function Block_Ring_Peer_Alive (Client_Mem_Word : Unsigned_64) return Boolean;

   procedure Block_Admit
     (Sender  : Process_ID;
      Item    : CuBit.Block_Requests.Transfer_Request;
      Granted : out CuBit.Block_Requests.Loan;
      Success : out Boolean);

   procedure Block_Settle
     (Granted  : CuBit.Block_Requests.Loan;
      Moved    : Unsigned_64;
      Response : out Message);

   --  Type-enforced Dekker sleep permit for Block_Driver.
   type Armed_Wait is limited private;

   procedure Authorize_Wait
     (Guard  : CuBit.Block_Ring_Layout.Wait_Guard;
      Permit : out Armed_Wait)
     with Pre => CuBit.Block_Ring_Layout.Sleep_Allowed (Guard);

   function Wait_Block_Activity_Until
     (Permit   : Armed_Wait;
      Deadline : Milliseconds) return Activity_Result;

   --  Type-enforced Dekker sleep permit for CuBit.Foundation.Service.
   type Service_Sleep_Permit is limited private;

   procedure Authorize_Service_Sleep
     (Guard  : CuBit.Foundation.Sleep_Guard.Guard;
      Permit : out Service_Sleep_Permit)
     with Pre => CuBit.Foundation.Sleep_Guard.Sleep_Ready (Guard);

   procedure Receive_Request_Armed
     (Permit   : Service_Sleep_Permit;
      Deadline : Milliseconds;
      Sender   : out Process_ID;
      Request  : out Message;
      Received : out Boolean);

   function Wait_Activity_Armed
     (Permit   : Service_Sleep_Permit;
      Deadline : Milliseconds) return Activity_Result;

private
   type IRQ_Handle is record
      Open : Boolean := False;
      Slot : Natural := 0;
   end record;

   No_IRQ_Handle : constant IRQ_Handle := (Open => False, Slot => 0);

   type Armed_Wait is limited record
      Authorized : Boolean := False;
   end record;

   type Service_Sleep_Permit is limited record
      Authorized : Boolean := False;
   end record;

end CuBit.Foundation.Runtime;
