------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Intel Alder Lake-N DesignWare I2C controller driver (i2c-dw.drv) built
--  on CuBit.Foundation.Driver.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Messages;
with CuBit.Process_IDs;
with CuBit.Launch_Configurations;
with CuBit.Control_Events;
with CuBit.Channels;
with CuBit.Handles;
with CuBit.Kernel_ABI;
with CuBit.Foundation;
with CuBit.Foundation.Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Device_Interrupts;
with Launch_Configuration;
with Startup;
with DW_I2C_Transfer;
with Intel_LPSS_I2C_Profile;
with Intel_LPSS_I2C_Reset;
with I2C_Channel_Controller;
with I2C_Native_Channel_Service;
with I2C_Native_Clock;
with I2C_Native_Registers;
with I2C_Mapping_Policy;
with I2C_Work_Policy;
with I2C_Interrupt_Binding;
with I2C_Log;

procedure Main is
   package M          renames CuBit.Messages;
   package PID        renames CuBit.Process_IDs;
   package LC         renames Launch_Configuration;
   package E          renames CuBit.Control_Events;
   package F          renames CuBit.Foundation;
   package RT         renames CuBit.Foundation.Runtime;
   package T          renames DW_I2C_Transfer;
   package P          renames Intel_LPSS_I2C_Profile;
   package L          renames Intel_LPSS_I2C_Reset;
   package Interrupts renames CuBit.Device_Interrupts;
   package IRQ_Bind   is new I2C_Interrupt_Binding (1);
   package Registers  renames I2C_Native_Registers.Window;
   package Device     is new I2C_Channel_Controller
     (I2C_Native_Clock.Read, Registers.Reset_Read, Registers.Reset_Write,
      Registers.Config_Read, Registers.Config_Write, Registers.Data_Read, Registers.Data_Write);
   package C          renames Device.Controller;
   package Service    is new I2C_Native_Channel_Service (Device);

   use type Interfaces.Unsigned_64;
   use type C.Phase, C.Admission, Registers.Outcome, E.Event_Kind;
   use type IRQ_Bind.Mode, C.Interrupt_Result, T.Tick;
   use type F.Milliseconds;

   Register_Virtual : constant I2C_Mapping_Policy.Address := 16#6000_0000_0000#;
   Register_Bytes   : constant LC.Byte_Count := 4_096;
   I2C_Role         : constant F.Role_ID := 32;
   Unknown_Request_Label : constant Interfaces.Unsigned_32 := CuBit.Kernel_ABI.Reply_Error;

   Reset_Steps                    : constant T.Limit := 4_096;
   Configuration_Steps            : constant T.Limit := 4_096;
   Startup_Steps                  : constant := 16_384;
   Poll_Milliseconds              : constant Interfaces.Unsigned_64 := I2C_Work_Policy.Poll_Milliseconds;
   Health_Milliseconds            : constant Interfaces.Unsigned_64 := 5_000;
   Interrupt_Prepare_Milliseconds : constant T.Tick := 1_000;

   Config             : LC.Generic_PCI_Configuration;
   Configured         : Boolean := False;
   Service_Configured : Boolean := False;
   Binding            : IRQ_Bind.Selection;
   IRQ_Result         : C.Interrupt_Result;
   IRQ_Notices        : Interfaces.Unsigned_64 := 0;
   IRQ_Ignored        : Interfaces.Unsigned_64 := 0;
   Next_Health        : Interfaces.Unsigned_64 := 0;
   Clock_Warning      : Boolean := False;
   Retained_Logged    : Boolean := False;
   Health_Logged      : Boolean := False;
   Events_Seen        : Interfaces.Unsigned_64 := 0;
   Requests_Seen      : Interfaces.Unsigned_64 := 0;
   Last_Health_Phase  : C.Phase := C.Cold;
   Last_Health_Requests : Interfaces.Unsigned_64 := 0;
   Last_Health_Events   : Interfaces.Unsigned_64 := 0;
   Last_Health_IRQ      : Interfaces.Unsigned_64 := 0;
   Last_Health_Ignored  : Interfaces.Unsigned_64 := 0;
   IRQ_Seen_This_Turn     : Boolean := False;
   Request_Seen_This_Turn : Boolean := False;

   procedure Count (Value : in out Interfaces.Unsigned_64) is
   begin
      if Value < Interfaces.Unsigned_64'Last then
         Value := Value + 1;
      end if;
   end Count;

   procedure Probe_I2C
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
      Mapping    : Registers.Report;
      IRQ_Block  : Interrupts.Interrupt_Block;
      Admission  : C.Admission;
      Ready      : Boolean := False;
      Urgency_OK : Boolean := False;
   begin
      Present   := False;
      IRQ       := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;

      CuBit.Launch_Configurations.Get (Config, Configured);
      if not Configured
        or else Config.Window_Total /= 1
        or else Config.Windows (1).Bytes < Register_Bytes
        or else not P.Supported (P.PCI_ID (Config.Vendor), P.PCI_ID (Config.Device))
      then
         I2C_Log.Stage ("identify", False, "launch-config");
         I2C_Log.Summary (False);
         I2C_Log.Disable ("launch-refused");
         return;
      end if;

      if Startup.Controller.Present then
         IRQ_Block := Interrupts.Block_Of (Startup.Controller.Value);
      end if;
      Binding := IRQ_Bind.Select_Mode
        (Config.Delivery, Config.Vectors, Startup.Controller.Present,
         IRQ_Block.Valid, IRQ_Block.Head, IRQ_Block.Count);
      if Binding.Delivery = IRQ_Bind.Invalid then
         I2C_Log.Stage ("interrupt", False, "launch-binding-refused");
         I2C_Log.Summary (False);
         I2C_Log.Disable ("interrupt-binding");
         return;
      end if;

      if Startup.Urgency.Present then
         RT.Reserve_Realtime
           (Period_Us => 4_000,
            Budget_Us => 500,
            Authority => Startup.Urgency.Value,
            OK        => Urgency_OK);
      end if;

      I2C_Log.Stage
        ("identify", True,
         (if Binding.Delivery = IRQ_Bind.MSI then "msi-channel" else "polled-channel"),
         I2C_Log.Hex ("vendor", Config.Vendor) &
         I2C_Log.Hex ("device", Config.Device) &
         I2C_Log.Hex ("rev", Config.Revision) &
         I2C_Log.Hex ("location", Config.Location) &
         I2C_Log.Hex ("bar-bytes", Config.Windows (1).Bytes) &
         I2C_Log.Hex ("irq-vector",
           (if Binding.Delivery = IRQ_Bind.MSI
            then Interfaces.Unsigned_64 (Binding.Head)
            else 0)) &
         " urgency=" & (if Urgency_OK then "realtime" else "none"));

      Registers.Bind
        (Startup.Registers,
         I2C_Mapping_Policy.Address (Config.Windows (1).First),
         I2C_Mapping_Policy.Address (Config.Windows (1).Bytes),
         Register_Virtual,
         Mapping);
      if Mapping.Status /= Registers.Bound or else not Registers.Ready then
         I2C_Log.Stage ("mapping", False, Registers.Outcome'Image (Mapping.Status));
         I2C_Log.Summary (False);
         I2C_Log.Disable ("mapping-refused");
         return;
      end if;

      Device.Start
        ((P.PCI_ID (Config.Vendor),
          P.PCI_ID (Config.Device),
          Config.Windows (1).First,
          Config.Windows (1).Bytes,
          Reset_Steps,
          Configuration_Steps,
          Startup_Steps),
         Admission);
      if Admission /= C.Accepted then
         I2C_Log.Stage ("retained", False, C.Admission'Image (Admission));
         I2C_Log.Summary (False);
         I2C_Log.Disable ("retained-supervision");
         return;
      end if;

      for N in 1 .. Startup_Steps + 1 loop
         exit when RT.Stop_Requested;
         exit when Device.Observe.At_Phase in C.Available | C.Faulted;
         declare
            Before : constant C.Phase := Device.Observe.At_Phase;
         begin
            Device.Advance;
            if Before /= Device.Observe.At_Phase
              and then Device.Observe.At_Phase /= C.Faulted
            then
               I2C_Log.Stage (C.Phase'Image (Before), True, "complete");
            end if;
         end;
      end loop;

      if RT.Stop_Requested then
         return;
      end if;

      if Device.Observe.At_Phase /= C.Available then
         declare
            Obs : constant C.Report := Device.Observe;
         begin
            I2C_Log.Stage
              ("startup", False, C.Failure'Image (Obs.Reason),
               " phase=" & C.Phase'Image (Obs.Failed_At) &
               " reset-stage=" & L.Stage'Image (Obs.Reset.Failed_At) &
               " reset-reason=" & L.Failure'Image (Obs.Reset.Reason) &
               " reset-reg=" & L.Register_ID'Image (Obs.Reset.Last_Register) &
               I2C_Log.Hex ("reset-val", Interfaces.Unsigned_64 (Obs.Reset.Last_Value)));
         end;
         I2C_Log.Stage ("retained", False, "startup-not-quiescent");
         I2C_Log.Summary (False);
         I2C_Log.Disable ("retained-supervision");
         return;
      end if;

      if Binding.Delivery = IRQ_Bind.MSI then
         declare
            Now       : T.Tick;
            Available : Boolean;
         begin
            I2C_Native_Clock.Read (Now, Available);
            if not Available or else Now >= T.Tick'Last - Interrupt_Prepare_Milliseconds then
               I2C_Log.Stage ("retained", False, "interrupt-clock");
               I2C_Log.Summary (False);
               I2C_Log.Disable ("retained-supervision");
               return;
            end if;
            Device.Prepare_Interrupt_Mode (Now + Interrupt_Prepare_Milliseconds, IRQ_Result);
            if IRQ_Result /= C.Quiet then
               I2C_Log.Stage ("interrupt", False, "source-mask-unconfirmed");
               I2C_Log.Stage ("retained", False, "interrupt-prepare");
               I2C_Log.Summary (False);
               I2C_Log.Disable ("retained-supervision");
               return;
            end if;
            I2C_Log.Stage ("interrupt", True, "msi-masked-ready");
            IRQ := Startup.Controller.Value;
         end;
      else
         I2C_Log.Stage
           ("interrupt", True, "polling-fallback",
            " interval-ms=" & Poll_Milliseconds'Image);
      end if;

      Service.Configure
        (Startup.Channels.Com_Cubit_Os_I2C_Transfer_Per_Client,
         Startup.Channels.Com_Cubit_Os_I2C_Transfer_Total,
         Startup.Channels.Com_Cubit_Os_I2C_Transfer_Class,
         Ready);
      if not Ready then
         I2C_Log.Stage ("channels", False, "configuration-refused");
         I2C_Log.Summary (False);
         I2C_Log.Disable ("channel-table-refused");
         return;
      end if;

      Service_Configured := True;
      if Startup.Registration.Present then
         I2C_Log.Stage ("registration", True, "primary");
      end if;
      I2C_Log.Summary (True);
      Present := True;
   end Probe_I2C;

   procedure On_I2C_IRQ
     (Bits : Interfaces.Unsigned_64;
      Done : in out Boolean)
   is
      pragma Unreferenced (Bits, Done);
   begin
      Count (IRQ_Notices);
      IRQ_Seen_This_Turn := True;
   end On_I2C_IRQ;

   procedure Handle_I2C_Request
     (From    : PID.Process_ID;
      Request : M.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Is_Open, Opened : Boolean;
      Reply_Msg       : M.Message;
      Ignored         : Interfaces.Unsigned_64;
      pragma Unreferenced (Ignored);
   begin
      Count (Requests_Seen);
      Request_Seen_This_Turn := True;
      Service.Handle_Open (From, Request, Is_Open, Reply_Msg, Opened);
      if Is_Open then
         Ignored := CuBit.Channels.Reply_Open (From, Reply_Msg);
      else
         Reply_Msg := M.NULL_MESSAGE;
         Reply_Msg.tag.label := Unknown_Request_Label;
         Reply_Msg.tag.length := 1;
         Reply_Msg.words (0) := Interfaces.Unsigned_64 (Request.tag.label);
         Ignored := M.reply (From, Reply_Msg);
      end if;
   end Handle_I2C_Request;

   procedure On_I2C_Event
     (Item : E.Event;
      Done : in out Boolean)
   is
   begin
      Count (Events_Seen);
      Service.On_Event (PID.No_Process, Item);
      if Item.Kind in E.Grant_Revoked | E.Grant_Returned then
         --  Preserve the existing logger's conservative grant-lifetime handling.
         --  Client channel mapping retirement is separately mediated by Service.
         I2C_Log.Disable ("grant-lifetime-event");
      end if;
      if Service.Stopped then
         I2C_Log.Stage ("stop", True, "quiescent");
         I2C_Log.Disable ("stop");
         Done := True;
      end if;
   end On_I2C_Event;

   procedure Tick_I2C
     (Now      : F.Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      Now_U64      : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (Now);
      Work_Waiting : Boolean := False;
      Skip_Arm_HW  : constant Boolean := IRQ_Seen_This_Turn or else Request_Seen_This_Turn;
   begin
      Did_Work := False;
      IRQ_Seen_This_Turn := False;
      Request_Seen_This_Turn := False;

      Service.Turn;
      if Service.Stopped then
         I2C_Log.Stage ("stop", True, "quiescent");
         I2C_Log.Disable ("stop");
         Done := True;
         return;
      end if;

      if Service.Retained and then not Retained_Logged then
         I2C_Log.Stage ("runtime", False, "retained " & C.Failure'Image (Device.Observe.Reason));
         Retained_Logged := True;
      end if;

      if Now_U64 = Interfaces.Unsigned_64'Last then
         if not Clock_Warning then
            I2C_Log.Note ("health clock=unavailable");
            Clock_Warning := True;
         end if;
      else
         declare
            Cur_Phase : constant C.Phase := Device.Observe.At_Phase;
            Changed   : constant Boolean :=
              not Health_Logged
              or else Cur_Phase /= Last_Health_Phase
              or else Requests_Seen /= Last_Health_Requests
              or else Events_Seen /= Last_Health_Events
              or else IRQ_Notices /= Last_Health_IRQ
              or else IRQ_Ignored /= Last_Health_Ignored;
         begin
            if Changed and then Now_U64 >= Next_Health then
               I2C_Log.Note
                 ("health phase=" & C.Phase'Image (Cur_Phase) &
                  " requests=" & Requests_Seen'Image &
                  " events=" & Events_Seen'Image &
                  " irq=" & IRQ_Notices'Image &
                  " ignored-irq=" & IRQ_Ignored'Image);
               Health_Logged := True;
               Last_Health_Phase := Cur_Phase;
               Last_Health_Requests := Requests_Seen;
               Last_Health_Events := Events_Seen;
               Last_Health_IRQ := IRQ_Notices;
               Last_Health_Ignored := IRQ_Ignored;
               Next_Health :=
                 (if Now_U64 < Interfaces.Unsigned_64'Last - Health_Milliseconds
                  then Now_U64 + Health_Milliseconds
                  else Interfaces.Unsigned_64'Last - 1);
            end if;
         end;
      end if;

      if Service.Retained then
         --  Ready rings must not spin a retained supervisor wait.
         return;
      end if;

      if Device.Has_Payload and then Binding.Delivery = IRQ_Bind.MSI then
         if not Device.Observe.Waiting_For_Hardware then
            --  Software configuration/FIFO progress continues next bounded turn.
            Did_Work := True;
            return;
         end if;
         if Skip_Arm_HW then
            return;
         end if;
         Service.Prepare_Sleep (Work_Waiting);
         Device.Arm_Interrupt_Wait (IRQ_Result);
         if IRQ_Result not in C.Armed | C.Already_Armed then
            Device.Reject_Interrupt_Wait;
            Service.Turn;
            if Service.Retained and then not Retained_Logged then
               I2C_Log.Stage ("runtime", False, "retained " & C.Failure'Image (Device.Observe.Reason));
               Retained_Logged := True;
            end if;
         end if;
         return;
      end if;

      if Device.Has_Payload then
         Service.Prepare_Sleep (Work_Waiting);
         if Now_U64 = Interfaces.Unsigned_64'Last then
            RT.Sleep_Fallback (F.Milliseconds (Poll_Milliseconds));
            Did_Work := True;
         end if;
         return;
      end if;

      Service.Prepare_Sleep (Work_Waiting);
      if Work_Waiting then
         Did_Work := True;
      end if;
   end Tick_I2C;

   function I2C_Next_Deadline (Now : F.Milliseconds) return F.Milliseconds is
      Now_U64 : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (Now);
   begin
      if Service.Retained then
         if Now_U64 = Interfaces.Unsigned_64'Last then
            return RT.Wait_Forever_Ms;
         elsif Now_U64 < Interfaces.Unsigned_64'Last - Health_Milliseconds then
            return F.Milliseconds (Now_U64 + Health_Milliseconds);
         else
            return F.Milliseconds (Interfaces.Unsigned_64'Last - 1);
         end if;
      elsif Device.Has_Payload and then Binding.Delivery = IRQ_Bind.MSI then
         declare
            Raw_DL : constant Interfaces.Unsigned_64 :=
              Interfaces.Unsigned_64 (Device.Waiting_Deadline);
         begin
            if Raw_DL = Interfaces.Unsigned_64 (RT.Wait_Forever_Ms) then
               return F.Milliseconds (Interfaces.Unsigned_64 (RT.Wait_Forever_Ms) - 1);
            else
               return F.Milliseconds (Raw_DL);
            end if;
         end;
      elsif Device.Has_Payload then
         if Now_U64 = Interfaces.Unsigned_64'Last then
            return RT.Wait_Forever_Ms;
         elsif Now_U64 < Interfaces.Unsigned_64'Last - Poll_Milliseconds then
            return F.Milliseconds (Now_U64 + Poll_Milliseconds);
         else
            return F.Milliseconds (Interfaces.Unsigned_64'Last - 1);
         end if;
      else
         return CuBit.Foundation.Lifecycle.Forever_Deadline (Now);
      end if;
   end I2C_Next_Deadline;

   procedure Quiesce_I2C is
      Drain_Budget : constant Positive := Startup_Steps + 1;
   begin
      if not Service_Configured then
         I2C_Log.Stage ("stop", True, "quiescent");
         I2C_Log.Disable ("stop");
         return;
      end if;

      if not Service.Stopped and then not Service.Retained then
         Service.On_Event
           (PID.No_Process, (Kind => E.Control, Control => E.Stop, Sender => PID.No_Process));
         for Step in 1 .. Drain_Budget loop
            Service.Turn;
            exit when Service.Stopped or else Service.Retained;
            if Device.Observe.Waiting_For_Hardware
              or else (Device.Has_Payload and then Binding.Delivery /= IRQ_Bind.MSI)
            then
               RT.Sleep_Fallback (F.Milliseconds (Poll_Milliseconds));
            end if;
         end loop;
      end if;

      if Service.Stopped then
         I2C_Log.Stage ("stop", True, "quiescent");
         I2C_Log.Disable ("stop");
      else
         I2C_Log.Stage ("stop", False, "retained-fault");
         I2C_Log.Disable ("retained-supervision");
      end if;
   end Quiesce_I2C;

   package I2C_Driver is new CuBit.Foundation.Driver
     (Service_Role              => (if Startup.Registration.Present
                                    then I2C_Role
                                    else F.No_Role),
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => True,
      Deliver_Control_Events    => True,
      Missing_Policy            => CuBit.Foundation.Lifecycle.Wait_Retained,
      Readiness                 => CuBit.Foundation.Lifecycle.Immediate_Zero_Word,
      Probe_And_Init            => Probe_I2C,
      On_IRQ                    => On_I2C_IRQ,
      Handle_Request            => Handle_I2C_Request,
      On_Event                  => On_I2C_Event,
      Tick                      => Tick_I2C,
      Next_Deadline             => I2C_Next_Deadline,
      Quiesce                   => Quiesce_I2C);
begin
   I2C_Driver.Run
     (Devmgr       => Startup.Ready,
      Registration => (if Startup.Registration.Present
                       then Startup.Registration.Value
                       else CuBit.Handles.No_Notification));
end Main;
