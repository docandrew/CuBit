------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Universal Ada 2022 generic for network drivers (igc, virtio-net, rtw89)
--  preserving hot-path isolation (RT.Now_Ms and RT.Poll_Request strictly
--  off the Poll_Data_Plane + Poll_While_Busy loop), TSC Poll_While_Busy
--  window, and Dekker Arm_Doorbell_And_Recheck sleep-arming (SPEC §2.4).
--
--  @description
--  Uses a NAPI-style hybrid interrupt-when-idle / poll-when-busy model:
--    * During packet or TX bursts, Poll_While_Busy_Window_Us (default 50 us)
--      keeps the driver spinning cheaply in userspace via Quick_Work_Pending
--      (checking RX rings, netstack TX rings, and TX completion descriptors)
--      + Poll_Data_Plane, suppressing hardware DMA interrupt storms, VM-exits,
--      and cross-CPU IPIs/syscalls.
--    * Once the burst goes quiet for Poll_While_Busy_Window_Us,
--      Arm_Doorbell_And_Recheck masks/re-arms hardware interrupts and ring
--      doorbells with a Full_Barrier + final recheck before sleeping at 0% CPU
--      in Wait_Activity_Until when idle.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Control_Events;
with CuBit.Handles;
with CuBit.Messages;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;

generic
   Service_Role              : Role_ID         := No_Role;
   Max_Carried_Handles       : Natural         := 4;
   Route_Console_To_Logstore : Boolean         := True;
   Deliver_Control_Events    : Boolean         := False;
   Poll_While_Busy_Window_Us : CuBit.Foundation.Runtime.Microseconds := 50;
   Use_Quick_Work_Pending    : Boolean         := False;
   Hot_Swap_Stop_Label       : Operation_Label := No_Operation;
   Hot_Swap_Stop_Badge       : Authority_Badge := No_Badge;
   Reply_OK_Label            : Operation_Label := 16#F000#;
   Readiness                 : CuBit.Foundation.Lifecycle.Readiness_Mode
     := CuBit.Foundation.Lifecycle.Immediate_Zero_Word;
   Missing_Policy            : CuBit.Foundation.Lifecycle.Missing_Device_Policy
     := CuBit.Foundation.Lifecycle.Exit_On_Missing;
   Configure_Mode            : CuBit.Foundation.Lifecycle.Configure_Policy
     := CuBit.Foundation.Lifecycle.No_Configure_Handshake;
   Configure_Timeout_Ms      : Milliseconds
     := CuBit.Foundation.Runtime.Wait_Forever_Ms;
   with procedure Configure_And_Bind
     (Has_Config            : Boolean;
      From                  : CuBit.Messages.Process_ID;
      Request               : CuBit.Messages.Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean) is CuBit.Foundation.Lifecycle.No_Configure;
   with procedure Probe_And_Init
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive);
   with procedure Send_Readiness (Ready : Boolean)
     is CuBit.Foundation.Lifecycle.No_Readiness;
   with procedure On_IRQ
     (Bits : Unsigned_64;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_IRQ_Work;
   with procedure Poll_Data_Plane
     (Did_Work : out Boolean;
      Done     : in out Boolean);
   --  Fast, lock/syscall-free check run inside the Poll_While_Busy spin loop
   --  when Use_Quick_Work_Pending is True; inspects RX rings, TX rings, and
   --  TX completion descriptors so bursts drain without hardware IRQs.
   with function Quick_Work_Pending return Boolean
     is CuBit.Foundation.Lifecycle.Always_False;
   with procedure Arm_Doorbell_And_Recheck
     (Work_Found : out Boolean)
     is CuBit.Foundation.Lifecycle.No_Pending_Work;
   with procedure Slow_Tick
     (Now  : Milliseconds;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Tick;
   with procedure Handle_Request
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean) is CuBit.Foundation.Lifecycle.Refuse_Unexpected_Request;
   with procedure On_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean) is CuBit.Foundation.Lifecycle.No_Event;
   with function Needs_Deadline_Clock return Boolean
     is CuBit.Foundation.Lifecycle.Always_False;
   with function Next_Deadline (Now : Milliseconds) return Milliseconds
     is CuBit.Foundation.Lifecycle.Forever_Deadline;
   with procedure Quiesce;
package CuBit.Foundation.Net_Driver is

   procedure Run
     (Devmgr       : CuBit.Handles.Endpoint     := CuBit.Handles.No_Endpoint;
      Registration : CuBit.Handles.Notification := CuBit.Handles.No_Notification);

end CuBit.Foundation.Net_Driver;
