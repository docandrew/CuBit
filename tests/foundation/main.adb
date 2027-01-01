------------------------------------------------------------------------------
--  CuBit Foundation Hosted Unit & Audit Test Suite (FOUND-001)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Verifies:
--    1. CuBit.Foundation.Audit manifest-to-server authorization matrix
--    2. CuBit.Foundation.Service lifecycle (Stop latency, exact-once Quiesce,
--       Serve_Defaults every turn, automatic carried-handle cleanup, handoff)
--    3. CuBit.Foundation.Driver lifecycle (bounded monotonic MMIO Poll_Until,
--       Ready/Not_Present reporting, bound IRQ wake, unified shutdown + hot-swap
--       Quiesce, Hot_Swap_Stop_Badge enforcement, Can_Poll_Request gating,
--       Deliver_Control_Events/On_Event)
--    4. CuBit.Foundation.App lifecycle (immediate Stop wake, Skip_Activity_Wait,
--       Deliver_Control_Events, Deliver_Raw_Reports/On_Raw_Report)
--    5. Specialized driver generics: Block_Driver (sync/ring/Authorize_Wait/
--       Hot_Swap_Stop_Badge), Block_Endpoint, Net_Driver, GPU_Driver,
--       Input_Driver (2-line IRQ, Before_Sleep, urgency), Audio_Driver
--    6. All 12 CuBit.Foundation.Contracts.* tables & Authority_Policy
--       unified Policies (1 .. 30) invariants
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Block_Devices;
with CuBit.Block_Requests;
with CuBit.Block_Work;
with CuBit.Control_Events;
with CuBit.CPU_Power;
with CuBit.Device_Identities;
with CuBit.Handles;
with CuBit.Handles.Foundation_Fixture;
with CuBit.Messages;
with CuBit.Power_Requests;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Foundation.Audio_Driver;
with CuBit.Foundation.Audit;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Block_Driver;
with CuBit.Foundation.Block_Endpoint;
with CuBit.Foundation.Contracts.ACPI;
with CuBit.Foundation.Contracts.Config;
with CuBit.Foundation.Contracts.Desktop;
with CuBit.Foundation.Contracts.Display;
with CuBit.Foundation.Contracts.Filesystem;
with CuBit.Foundation.Contracts.HWKey;
with CuBit.Foundation.Contracts.Installer;
with CuBit.Foundation.Contracts.Mixer;
with CuBit.Foundation.Contracts.Netmgr;
with CuBit.Foundation.Contracts.Power;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Foundation.Contracts.TLS;
with CuBit.Foundation.Driver;
with CuBit.Foundation.GPU_Driver;
with CuBit.Foundation.Input_Driver;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Net_Driver;
with CuBit.Foundation.Poll_Until;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Foundation.Sleep_Guard;
with CuBit.Process_IDs;
with Domain_Policy;
with Foundation_Mock_Control;
with Launch_Attenuation;
with Session_Launch;

procedure Main is
   package BD  renames CuBit.Block_Devices;
   package BR  renames CuBit.Block_Requests;
   package BW  renames CuBit.Block_Work;
   package CE  renames CuBit.Control_Events;
   package DId renames CuBit.Device_Identities;
   package F   renames CuBit.Foundation;
   package AP  renames CuBit.Foundation.Authority_Policy;
   package LC  renames CuBit.Foundation.Lifecycle;
   package RT  renames CuBit.Foundation.Runtime;
   package MC  renames Foundation_Mock_Control;

   use type BR.Availability;
   use type CE.Event_Kind;
   use type F.Authority_Badge;
   use type F.Authority_Level;
   use type F.Role_ID;
   use type F.Milliseconds;
   use type F.Operation_Label;
   use type AP.Policy_Tier;
   use type AP.Role_Policy;
   use type AP.Policy_Index;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   ---------------------------------------------------------------------------
   --  1. Service Host Lifecycle Tests
   ---------------------------------------------------------------------------
   Svc_Inited   : Boolean := False;
   Svc_Handled  : Natural := 0;
   Svc_Handoffs : Natural := 0;
   Svc_Quiesced : Natural := 0;

   procedure Test_Svc_Init (OK : out Boolean) is
   begin
      Svc_Inited := True;
      OK := True;
   end Test_Svc_Init;

   procedure Test_Svc_Handle
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (From, Done);
   begin
      Svc_Handled := Svc_Handled + 1;
      if Request.tag.label = 16#6402# then
         --  Simulate refusal path leaving carried handles unaccepted.
         null;
      end if;
   end Test_Svc_Handle;

   function Test_Svc_Handoff
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean) return Boolean
   is
      pragma Unreferenced (From);
   begin
      if Request.tag.label = 16#9999# then
         Svc_Handoffs := Svc_Handoffs + 1;
         Done := True;
         return True;
      end if;
      return False;
   end Test_Svc_Handoff;

   procedure Test_Svc_Quiesce is
   begin
      Svc_Quiesced := Svc_Quiesced + 1;
   end Test_Svc_Quiesce;

   package Test_Service is new F.Service
     (Service_Role        => AP.Role_Camera_Client,
      Max_Carried_Handles => 4,
      Enable_Main_Wake    => True,
      Init                => Test_Svc_Init,
      Handle_Request      => Test_Svc_Handle,
      Quiesce             => Test_Svc_Quiesce,
      Handle_Handoff      => Test_Svc_Handoff);

   --  Direct-receive NAPI service exercising Sleep_Guard, Before_Sleep
   --  Skip_Sleep (1st turn) -> armed sleep + After_Sleep (2nd turn).
   Napi_Before_Calls : Natural := 0;
   Napi_After_Calls  : Natural := 0;
   Napi_Quiesced     : Natural := 0;

   procedure Napi_Handle
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (From, Request, Done);
   begin
      null;
   end Napi_Handle;

   procedure Napi_Before_Sleep
     (Skip_Sleep : out Boolean;
      Done       : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Napi_Before_Calls := Napi_Before_Calls + 1;
      Skip_Sleep := (Napi_Before_Calls = 1);
   end Napi_Before_Sleep;

   procedure Napi_After_Sleep is
   begin
      Napi_After_Calls := Napi_After_Calls + 1;
   end Napi_After_Sleep;

   procedure Napi_Quiesce is
   begin
      Napi_Quiesced := Napi_Quiesced + 1;
   end Napi_Quiesce;

   package Test_Napi_Service is new F.Service
     (Service_Role              => AP.Role_Camera_Client,
      Max_Carried_Handles       => 2,
      Poll_While_Busy_Window_Us => 20,
      Direct_Receive_On_Sleep   => True,
      Handle_Request            => Napi_Handle,
      Quiesce                   => Napi_Quiesce,
      Before_Sleep              => Napi_Before_Sleep,
      After_Sleep               => Napi_After_Sleep);

   ---------------------------------------------------------------------------
   --  2. Driver Host Lifecycle & Bounded MMIO Probe Tests
   ---------------------------------------------------------------------------
   Drv_Present  : Boolean := True;
   Drv_IRQ_Hits : Unsigned_64 := 0;
   Drv_Quiesced : Natural := 0;
   Drv_Handled  : Natural := 0;
   Probe_Polls  : Natural := 0;

   function Never_Ready return Boolean is
   begin
      Probe_Polls := Probe_Polls + 1;
      return False;
   end Never_Ready;

   function Ready_On_Fifth return Boolean is
   begin
      Probe_Polls := Probe_Polls + 1;
      return Probe_Polls >= 5;
   end Ready_On_Fifth;

   procedure Poll_Never is new F.Poll_Until (Never_Ready);
   procedure Poll_Fifth is new F.Poll_Until (Ready_On_Fifth);

   procedure Test_Drv_Init
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      Present := Drv_Present;
      IRQ := CuBit.Handles.Foundation_Fixture.Mock_Interrupt;
      IRQ_Count := 1;
   end Test_Drv_Init;

   procedure Test_Drv_IRQ (Bits : Unsigned_64; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      Drv_IRQ_Hits := Drv_IRQ_Hits + Bits;
   end Test_Drv_IRQ;

   procedure Test_Drv_Handle
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (From, Request, Done);
   begin
      Drv_Handled := Drv_Handled + 1;
   end Test_Drv_Handle;

   procedure Test_Drv_Quiesce is
   begin
      Drv_Quiesced := Drv_Quiesced + 1;
   end Test_Drv_Quiesce;

   Hot_Swap_Label : constant F.Operation_Label := 16#0243#;

   package Test_Driver is new F.Driver
     (Service_Role        => 63,
      Hot_Swap_Stop_Label => Hot_Swap_Label,
      Probe_And_Init      => Test_Drv_Init,
      On_IRQ              => Test_Drv_IRQ,
      Handle_Request      => Test_Drv_Handle,
      Quiesce             => Test_Drv_Quiesce);

   --  Driver with Hot_Swap_Stop_Badge, Can_Poll_Request, and Deliver_Control_Events
   Gated_Can_Poll   : Boolean := False;
   Gated_Events     : Natural := 0;
   Gated_Handled    : Natural := 0;
   Gated_Ticks      : Natural := 0;
   Gated_Quiesced   : Natural := 0;
   Gated_Badge      : constant F.Authority_Badge := 16#BEEF#;

   function Check_Gated_Poll return Boolean is (Gated_Can_Poll);

   procedure Gated_On_Event (Item : CE.Event; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      if Item.Kind = CE.Grant_Revoked then
         Gated_Events := Gated_Events + 1;
      end if;
   end Gated_On_Event;

   procedure Gated_Handle
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (From, Request, Done);
   begin
      Gated_Handled := Gated_Handled + 1;
   end Gated_Handle;

   procedure Gated_Tick
     (Now      : F.Milliseconds;
      Did_Work : out Boolean;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      Gated_Ticks := Gated_Ticks + 1;
      Did_Work := False;
      --  Open the request gate after the first turn.
      Gated_Can_Poll := True;
   end Gated_Tick;

   procedure Gated_Quiesce is
   begin
      Gated_Quiesced := Gated_Quiesced + 1;
   end Gated_Quiesce;

   package Test_Gated_Driver is new F.Driver
     (Service_Role           => 63,
      Deliver_Control_Events => True,
      Hot_Swap_Stop_Label    => Hot_Swap_Label,
      Hot_Swap_Stop_Badge    => Gated_Badge,
      Probe_And_Init         => Test_Drv_Init,
      Can_Poll_Request       => Check_Gated_Poll,
      Handle_Request         => Gated_Handle,
      On_Event               => Gated_On_Event,
      Tick                   => Gated_Tick,
      Quiesce                => Gated_Quiesce);

   ---------------------------------------------------------------------------
   --  3. Headless App Host Lifecycle Tests (Basic + Raw Reports + Skip Wait)
   ---------------------------------------------------------------------------
   App_Steps    : Natural := 0;
   App_Quiesced : Natural := 0;

   procedure Test_App_Step (Now : F.Milliseconds; Done : in out Boolean) is
      pragma Unreferenced (Now, Done);
   begin
      App_Steps := App_Steps + 1;
   end Test_App_Step;

   procedure Test_App_Quiesce is
   begin
      App_Quiesced := App_Quiesced + 1;
   end Test_App_Quiesce;

   package Test_App is new F.App
     (Step    => Test_App_Step,
      Quiesce => Test_App_Quiesce);

   Raw_Events_Seen  : Natural := 0;
   Raw_Reports_Seen : Natural := 0;
   Raw_Last_Label   : Unsigned_32 := 0;
   Raw_Quiesced     : Natural := 0;

   procedure Raw_On_Event (Item : CE.Event; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      if Item.Kind = CE.Control then
         Raw_Events_Seen := Raw_Events_Seen + 1;
      end if;
   end Raw_On_Event;

   procedure Raw_On_Report (Report : CuBit.Messages.Message; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      Raw_Reports_Seen := Raw_Reports_Seen + 1;
      Raw_Last_Label := Report.tag.label;
   end Raw_On_Report;

   procedure Raw_Step (Now : F.Milliseconds; Done : in out Boolean) is
      pragma Unreferenced (Now);
   begin
      Done := True;
   end Raw_Step;

   procedure Raw_Quiesce is
   begin
      Raw_Quiesced := Raw_Quiesced + 1;
   end Raw_Quiesce;

   package Test_Raw_App is new F.App
     (Route_Console_To_Logstore => False,
      Deliver_Control_Events    => True,
      Deliver_Raw_Reports       => True,
      Skip_Activity_Wait        => True,
      Step                      => Raw_Step,
      On_Event                  => Raw_On_Event,
      On_Raw_Report             => Raw_On_Report,
      Quiesce                   => Raw_Quiesce);

   ---------------------------------------------------------------------------
   --  4. Block_Driver & Block_Endpoint Tests
   ---------------------------------------------------------------------------
   type Blk_Slot is range 1 .. 4;
   Blk_Present    : Boolean := True;
   Blk_Posts      : Natural := 0;
   Blk_Cancels    : Natural := 0;
   Blk_Other      : Natural := 0;
   Blk_Events     : Natural := 0;
   Blk_Quiesced   : Natural := 0;
   Blk_Badge      : constant F.Authority_Badge := 16#B10C#;
   Blk_Stop_Label : constant F.Operation_Label := 16#0244#;

   procedure Blk_Probe
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive;
      State     : out BR.Device_State;
      Identity  : out DId.Identity)
   is
   begin
      Present := Blk_Present;
      IRQ := CuBit.Handles.Foundation_Fixture.Mock_Interrupt;
      IRQ_Count := 1;
      if Blk_Present then
         State :=
           (Presence      => BR.Available,
            Blocks        => 64,
            Logical_Size  => 512,
            Physical_Size => 512,
            Max_Transfer  => 8,
            Features      => BD.FEATURE_FLUSH,
            Media         => BD.Fixed_Media);
      else
         State := (Presence => BR.No_Device);
      end if;
      Identity :=
        (Model  => DId.To_Text ("CuBit-Mock-Block"),
         Serial => DId.To_Text ("BLK-0001"));
   end Blk_Probe;

   procedure Blk_On_Event (Item : CE.Event; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      if Item.Kind = CE.Grant_Returned then
         Blk_Events := Blk_Events + 1;
      end if;
   end Blk_On_Event;

   procedure Blk_Post (Item : Blk_Slot; Work : BW.Work_Order) is
      pragma Unreferenced (Item, Work);
   begin
      Blk_Posts := Blk_Posts + 1;
   end Blk_Post;

   function Blk_Finished (Item : Blk_Slot) return Boolean is
      pragma Unreferenced (Item);
   begin
      return True;
   end Blk_Finished;

   procedure Blk_Collect
     (Item    : Blk_Slot;
      Work    : BW.Work_Order;
      Outcome : out BW.Work_Outcome)
   is
      pragma Unreferenced (Item);
   begin
      case Work.Kind is
         when BW.Block_Transfer =>
            Outcome := (Passed => True, Moved => BR.Bytes (Work.Granted.Item));
         when BW.Cache_Flush =>
            Outcome := (Passed => True, Moved => 0);
      end case;
   end Blk_Collect;

   procedure Blk_Cancel (Item : Blk_Slot) is
      pragma Unreferenced (Item);
   begin
      Blk_Cancels := Blk_Cancels + 1;
   end Blk_Cancel;

   procedure Blk_Note (Event : BW.Driver_Event; Count : Unsigned_64) is
      pragma Unreferenced (Event, Count);
   begin
      null;
   end Blk_Note;

   procedure Blk_Other_Req
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean;
      Handled : out Boolean)
   is
      pragma Unreferenced (From, Done);
   begin
      if Request.tag.label = F.Raw_Label (Blk_Stop_Label) then
         Blk_Other := Blk_Other + 1;
         Handled := True;
      else
         Handled := False;
      end if;
   end Blk_Other_Req;

   procedure Blk_Quiesce is
   begin
      Blk_Quiesced := Blk_Quiesced + 1;
   end Blk_Quiesce;

   package Test_Block_Driver is new F.Block_Driver
     (Slot                   => Blk_Slot,
      Writes                 => BW.Write_Grant_Required,
      Service_Role           => 63,
      Deliver_Control_Events => True,
      Hot_Swap_Stop_Label    => Blk_Stop_Label,
      Hot_Swap_Stop_Badge    => Blk_Badge,
      Missing_Policy         => LC.Serve_Faulted_State,
      Probe_And_Init         => Blk_Probe,
      On_Event               => Blk_On_Event,
      Post                   => Blk_Post,
      Finished               => Blk_Finished,
      Collect                => Blk_Collect,
      Cancel                 => Blk_Cancel,
      Note                   => Blk_Note,
      Handle_Other_Request   => Blk_Other_Req,
      Quiesce                => Blk_Quiesce);

   --  Block_Endpoint (async multi-slot)
   type Ep_Slot is range 1 .. 2;
   Ep_Slot_Done : array (Ep_Slot) of Boolean := [others => False];
   Ep_Posts     : Natural := 0;

   procedure Ep_Post (Item : Ep_Slot; Work : BW.Work_Order) is
      pragma Unreferenced (Work);
   begin
      Ep_Posts := Ep_Posts + 1;
      Ep_Slot_Done (Item) := False;
   end Ep_Post;

   function Ep_Finished (Item : Ep_Slot) return Boolean is (Ep_Slot_Done (Item));

   procedure Ep_Collect
     (Item    : Ep_Slot;
      Work    : BW.Work_Order;
      Outcome : out BW.Work_Outcome)
   is
      pragma Unreferenced (Item);
   begin
      case Work.Kind is
         when BW.Block_Transfer =>
            Outcome := (Passed => True, Moved => BR.Bytes (Work.Granted.Item));
         when BW.Cache_Flush =>
            Outcome := (Passed => True, Moved => 0);
      end case;
   end Ep_Collect;

   procedure Ep_Cancel (Item : Ep_Slot) is
   begin
      Ep_Slot_Done (Item) := False;
   end Ep_Cancel;

   procedure Ep_Note (Event : BW.Driver_Event; Count : Unsigned_64) is
      pragma Unreferenced (Event, Count);
   begin
      null;
   end Ep_Note;

   package Test_Block_Endpoint is new F.Block_Endpoint
     (Slot                  => Ep_Slot,
      Writes                => BW.Write_Grant_Required,
      Deadline_Microseconds => 1_000_000,
      Post                  => Ep_Post,
      Finished              => Ep_Finished,
      Collect               => Ep_Collect,
      Cancel                => Ep_Cancel,
      Note                  => Ep_Note);

   ---------------------------------------------------------------------------
   --  5. Net_Driver Tests
   ---------------------------------------------------------------------------
   Net_Polls    : Natural := 0;
   Net_Arms     : Natural := 0;
   Net_Handled  : Natural := 0;
   Net_Events   : Natural := 0;
   Net_Quiesced : Natural := 0;
   Net_Badge    : constant F.Authority_Badge := 16#4E45#;
   Net_Stop_Lbl : constant F.Operation_Label := 16#0245#;

   procedure Net_Poll (Did_Work : out Boolean; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      Net_Polls := Net_Polls + 1;
      Did_Work := False;
   end Net_Poll;

   procedure Net_Arm (Work_Found : out Boolean) is
   begin
      Net_Arms := Net_Arms + 1;
      --  First arming finds late work (skips sleep); second lets driver sleep.
      Work_Found := (Net_Arms = 1);
   end Net_Arm;

   procedure Net_Handle
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (From, Request, Done);
   begin
      Net_Handled := Net_Handled + 1;
   end Net_Handle;

   procedure Net_On_Event (Item : CE.Event; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      if Item.Kind = CE.Grant_Revoked then
         Net_Events := Net_Events + 1;
      end if;
   end Net_On_Event;

   procedure Net_Quiesce is
   begin
      Net_Quiesced := Net_Quiesced + 1;
   end Net_Quiesce;

   package Test_Net_Driver is new F.Net_Driver
     (Service_Role              => 63,
      Deliver_Control_Events    => True,
      Poll_While_Busy_Window_Us => 30,
      Hot_Swap_Stop_Label    => Net_Stop_Lbl,
      Hot_Swap_Stop_Badge    => Net_Badge,
      Probe_And_Init         => Test_Drv_Init,
      Poll_Data_Plane        => Net_Poll,
      Arm_Doorbell_And_Recheck => Net_Arm,
      Handle_Request         => Net_Handle,
      On_Event               => Net_On_Event,
      Quiesce                => Net_Quiesce);

   ---------------------------------------------------------------------------
   --  6. GPU_Driver Tests
   ---------------------------------------------------------------------------
   GPU_Cfg_Done     : Boolean := False;
   GPU_Work_Polls   : Natural := 0;
   GPU_Before_Sleeps : Natural := 0;
   GPU_Handled      : Natural := 0;
   GPU_Events       : Natural := 0;
   GPU_Quiesced     : Natural := 0;
   GPU_Badge        : constant F.Authority_Badge := 16#4750#;
   GPU_Stop_Lbl     : constant F.Operation_Label := 16#0246#;

   procedure GPU_Configure
     (Has_Config            : Boolean;
      From                  : CuBit.Messages.Process_ID;
      Request               : CuBit.Messages.Message;
      Config_OK             : out Boolean;
      IRQ                   : out CuBit.Handles.Interrupt;
      IRQ_Count             : out Positive;
      Bind_IRQ_To_Thread    : out Boolean;
      Send_Reply            : out Boolean;
      Reply_Label           : out F.Operation_Label;
      Bind_IRQ_Before_Reply : out Boolean)
   is
      pragma Unreferenced (From, Request);
   begin
      GPU_Cfg_Done := Has_Config;
      Config_OK := Has_Config;
      IRQ := CuBit.Handles.Foundation_Fixture.Mock_Interrupt;
      IRQ_Count := 1;
      Bind_IRQ_To_Thread := True;
      Send_Reply := True;
      Reply_Label := 16#F000#;
      Bind_IRQ_Before_Reply := True;
   end GPU_Configure;

   procedure GPU_Probe
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      Present := True;
      IRQ := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
   end GPU_Probe;

   procedure GPU_Handle
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (From, Request, Done);
   begin
      GPU_Handled := GPU_Handled + 1;
   end GPU_Handle;

   procedure GPU_On_Event (Item : CE.Event; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      if Item.Kind = CE.Grant_Revoked then
         GPU_Events := GPU_Events + 1;
      end if;
   end GPU_On_Event;

   procedure GPU_Poll_Work
     (Now           : F.Milliseconds;
      Did_Work      : out Boolean;
      Sleep_Allowed : out Boolean;
      Done          : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      GPU_Work_Polls := GPU_Work_Polls + 1;
      Did_Work := False;
      Sleep_Allowed := True;
   end GPU_Poll_Work;

   procedure GPU_Before_Sleep (Work_Pending : out Boolean) is
   begin
      GPU_Before_Sleeps := GPU_Before_Sleeps + 1;
      --  First Before_Sleep detects pending work and skips Wait_Activity_Until.
      Work_Pending := (GPU_Before_Sleeps = 1);
   end GPU_Before_Sleep;

   procedure GPU_Quiesce is
   begin
      GPU_Quiesced := GPU_Quiesced + 1;
   end GPU_Quiesce;

   package Test_GPU_Driver is new F.GPU_Driver
     (Service_Role           => 63,
      Deliver_Control_Events => True,
      Hot_Swap_Stop_Label    => GPU_Stop_Lbl,
      Hot_Swap_Stop_Badge    => GPU_Badge,
      Readiness              => LC.No_Ready_Endpoint,
      Configure_Mode         => LC.Wait_Configure_IPC,
      Configure_And_Bind     => GPU_Configure,
      Probe_And_Init         => GPU_Probe,
      Handle_Request         => GPU_Handle,
      On_Event               => GPU_On_Event,
      Poll_Work              => GPU_Poll_Work,
      Before_Sleep           => GPU_Before_Sleep,
      Quiesce                => GPU_Quiesce);

   ---------------------------------------------------------------------------
   --  7. Input_Driver Tests
   ---------------------------------------------------------------------------
   Inp_Polls        : Natural := 0;
   Inp_Before_Sleeps : Natural := 0;
   Inp_Events       : Natural := 0;
   Inp_Quiesced     : Natural := 0;
   Inp_Clock_Backoff : Boolean := True;

   procedure Inp_Probe
     (Present     : out Boolean;
      IRQ_1       : out CuBit.Handles.Interrupt;
      IRQ_1_Count : out Positive;
      IRQ_2       : out CuBit.Handles.Interrupt;
      IRQ_2_Badge : out RT.IRQ_Badge)
   is
   begin
      Present := True;
      IRQ_1 := CuBit.Handles.Foundation_Fixture.Mock_Interrupt (16#0000_0001_0000_0001#);
      IRQ_1_Count := 1;
      IRQ_2 := CuBit.Handles.Foundation_Fixture.Mock_Interrupt (16#0000_0001_0000_0002#);
      IRQ_2_Badge := 2;
   end Inp_Probe;

   procedure Inp_Poll (Did_Work : out Boolean; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      Inp_Polls := Inp_Polls + 1;
      Did_Work := False;
   end Inp_Poll;

   procedure Inp_On_Event (Item : CE.Event; Done : in out Boolean) is
      pragma Unreferenced (Done);
   begin
      if Item.Kind = CE.Grant_Revoked then
         Inp_Events := Inp_Events + 1;
      end if;
   end Inp_On_Event;

   procedure Inp_Before_Sleep (Sleep_Allowed : out Boolean) is
   begin
      Inp_Before_Sleeps := Inp_Before_Sleeps + 1;
      --  First pass forbids sleep (pending reply), second allows sleep.
      Sleep_Allowed := (Inp_Before_Sleeps >= 2);
   end Inp_Before_Sleep;

   function Inp_Use_Backoff return Boolean is (Inp_Clock_Backoff);

   procedure Inp_Quiesce is
   begin
      Inp_Quiesced := Inp_Quiesced + 1;
   end Inp_Quiesce;

   package Test_Input_Driver is new F.Input_Driver
     (Service_Role           => 63,
      Deliver_Control_Events => True,
      Reserve_Urgency        => True,
      Urgency_Required       => True,
      Sleep_Fallback_Ms      => 7,
      Probe_And_Init         => Inp_Probe,
      Poll_Input             => Inp_Poll,
      On_Event               => Inp_On_Event,
      Before_Sleep           => Inp_Before_Sleep,
      Use_Clock_Backoff      => Inp_Use_Backoff,
      Quiesce                => Inp_Quiesce);

   ---------------------------------------------------------------------------
   --  8. Audio_Driver Tests
   ---------------------------------------------------------------------------
   Aud_Active   : Boolean := True;
   Aud_Polled   : Natural := 0;
   Aud_Handled  : Natural := 0;
   Aud_Quiesced : Natural := 0;

   procedure Aud_Probe
     (Present   : out Boolean;
      IRQ       : out CuBit.Handles.Interrupt;
      IRQ_Count : out Positive)
   is
   begin
      Present := True;
      IRQ := CuBit.Handles.No_Interrupt;
      IRQ_Count := 1;
   end Aud_Probe;

   function Aud_Stream_Active return Boolean is (Aud_Active);

   procedure Aud_On_Polled_Period (Now : F.Milliseconds; Done : in out Boolean) is
      pragma Unreferenced (Now, Done);
   begin
      Aud_Polled := Aud_Polled + 1;
   end Aud_On_Polled_Period;

   procedure Aud_Handle
     (From    : CuBit.Messages.Process_ID;
      Request : CuBit.Messages.Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (From, Request, Done);
   begin
      Aud_Handled := Aud_Handled + 1;
   end Aud_Handle;

   procedure Aud_Quiesce is
   begin
      Aud_Quiesced := Aud_Quiesced + 1;
   end Aud_Quiesce;

   package Test_Audio_Driver is new F.Audio_Driver
     (Service_Role     => 63,
      Reserve_Realtime => True,
      Realtime_Required => True,
      Period_Us        => 5_000,
      Budget_Us        => 250,
      Fallback_Period  => 5,
      Probe_And_Init   => Aud_Probe,
      Stream_Active    => Aud_Stream_Active,
      On_Polled_Period => Aud_On_Polled_Period,
      Handle_Request   => Aud_Handle,
      Quiesce          => Aud_Quiesce);

   ---------------------------------------------------------------------------
   --  9. Contract Table & Authority_Policy Verification Helpers
   ---------------------------------------------------------------------------
   generic
      type Op_Kind is (<>);
      type Table_Type is array (Op_Kind) of F.Operation_Contract;
      Table : Table_Type;
      with procedure Lookup
        (Label : F.Operation_Label;
         Found : out Boolean;
         Op    : out Op_Kind);
      Name : String;
   procedure Verify_Contract_Package;

   procedure Verify_Contract_Package is
      Found    : Boolean;
      Resolved : Op_Kind;
   begin
      for Op in Op_Kind loop
         Check (F.Contract_Valid (Table (Op)),
                Name & " Contract_Valid (" & Op_Kind'Image (Op) & ")");
         Lookup (Table (Op).Label, Found, Resolved);
         Check (Found and then Resolved = Op,
                Name & " Lookup_Op unique (" & Op_Kind'Image (Op) & ")");
      end loop;
      Lookup (F.No_Operation, Found, Resolved);
      Check (not Found, Name & " Lookup_Op rejects No_Operation");
   end Verify_Contract_Package;

   procedure Check_ACPI_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.ACPI.Op_Kind,
      CuBit.Foundation.Contracts.ACPI.Contract_Table,
      CuBit.Foundation.Contracts.ACPI.Contract,
      CuBit.Foundation.Contracts.ACPI.Lookup_Op,
      "Contracts.ACPI");
   procedure Check_Config_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Config.Op_Kind,
      CuBit.Foundation.Contracts.Config.Contract_Table,
      CuBit.Foundation.Contracts.Config.Contract,
      CuBit.Foundation.Contracts.Config.Lookup_Op,
      "Contracts.Config");
   procedure Check_Desktop_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Desktop.Op_Kind,
      CuBit.Foundation.Contracts.Desktop.Contract_Table,
      CuBit.Foundation.Contracts.Desktop.Contract,
      CuBit.Foundation.Contracts.Desktop.Lookup_Op,
      "Contracts.Desktop");
   procedure Check_Display_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Display.Op_Kind,
      CuBit.Foundation.Contracts.Display.Contract_Table,
      CuBit.Foundation.Contracts.Display.Contract,
      CuBit.Foundation.Contracts.Display.Lookup_Op,
      "Contracts.Display");
   procedure Check_Filesystem_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Filesystem.Op_Kind,
      CuBit.Foundation.Contracts.Filesystem.Contract_Table,
      CuBit.Foundation.Contracts.Filesystem.Contract,
      CuBit.Foundation.Contracts.Filesystem.Lookup_Op,
      "Contracts.Filesystem");
   procedure Check_HWKey_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.HWKey.Op_Kind,
      CuBit.Foundation.Contracts.HWKey.Contract_Table,
      CuBit.Foundation.Contracts.HWKey.Contract,
      CuBit.Foundation.Contracts.HWKey.Lookup_Op,
      "Contracts.HWKey");
   procedure Check_Installer_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Installer.Op_Kind,
      CuBit.Foundation.Contracts.Installer.Contract_Table,
      CuBit.Foundation.Contracts.Installer.Contract,
      CuBit.Foundation.Contracts.Installer.Lookup_Op,
      "Contracts.Installer");
   procedure Check_Mixer_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Mixer.Op_Kind,
      CuBit.Foundation.Contracts.Mixer.Contract_Table,
      CuBit.Foundation.Contracts.Mixer.Contract,
      CuBit.Foundation.Contracts.Mixer.Lookup_Op,
      "Contracts.Mixer");
   procedure Check_Netmgr_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Netmgr.Op_Kind,
      CuBit.Foundation.Contracts.Netmgr.Contract_Table,
      CuBit.Foundation.Contracts.Netmgr.Contract,
      CuBit.Foundation.Contracts.Netmgr.Lookup_Op,
      "Contracts.Netmgr");
   procedure Check_Power_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Power.Op_Kind,
      CuBit.Foundation.Contracts.Power.Contract_Table,
      CuBit.Foundation.Contracts.Power.Contract,
      CuBit.Foundation.Contracts.Power.Lookup_Op,
      "Contracts.Power");
   procedure Check_Secrets_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.Secrets.Op_Kind,
      CuBit.Foundation.Contracts.Secrets.Contract_Table,
      CuBit.Foundation.Contracts.Secrets.Contract,
      CuBit.Foundation.Contracts.Secrets.Lookup_Op,
      "Contracts.Secrets");
   procedure Check_TLS_Contracts is new Verify_Contract_Package
     (CuBit.Foundation.Contracts.TLS.Op_Kind,
      CuBit.Foundation.Contracts.TLS.Contract_Table,
      CuBit.Foundation.Contracts.TLS.Contract,
      CuBit.Foundation.Contracts.TLS.Lookup_Op,
      "Contracts.TLS");

   Repo_Root : constant String :=
     (if Ada.Command_Line.Argument_Count >= 1
      then Ada.Command_Line.Argument (1)
      else "../..");

   Audit_Res : F.Audit.Audit_Report;
   Req       : CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
   Timed_Out : Boolean := False;
   Start_Ms  : F.Milliseconds;
   Test_State : constant BR.Device_State :=
     (Presence      => BR.Available,
      Blocks        => 64,
      Logical_Size  => 512,
      Physical_Size => 512,
      Max_Transfer  => 8,
      Features      => BD.FEATURE_FLUSH,
      Media         => BD.Fixed_Media);
   Test_Ident : constant DId.Identity :=
     (Model  => DId.To_Text ("CuBit-Endpoint"),
      Serial => DId.To_Text ("EP-0001"));
   Progressed : Boolean := False;
begin
   --  1. Full Manifest-to-Server Authorization & Contract Matrix Audit
   F.Audit.Run_All (Repo_Root, Audit_Res);
   Check (F.Audit.Healthy (Audit_Res),
          "CuBit.Foundation.Audit (" & Natural'Image (Audit_Res.Checks_Run) & " checks)");

   --  2. Service Host: Stop latency, Quiesce once, Serve_Defaults, carried-handle drain
   MC.Reset;
   Svc_Inited := False;
   Svc_Handled := 0;
   Svc_Handoffs := 0;
   Svc_Quiesced := 0;
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := 16#6402#;
   MC.Enqueue_Request (CuBit.Messages.From_Word (42), Req, Carried_Handles => 2);
   MC.Inject_Stop_On_Wait := 1;
   MC.Clock_Step_On_Wait := 5;
   Start_Ms := MC.Clock_Ms;
   Test_Service.Run;
   Check (MC.Logstore_Routed, "Service routes console to logstore");
   Check (MC.Accepted_Handles = 4, "Service configures Accept_Handles");
   Check (MC.Main_Wake_Init, "Service initializes thread Wake_Main");
   Check (Svc_Inited and then MC.Registered_Role = AP.Role_Camera_Client,
          "Service runs Init and registers Service_Role");
   Check (Svc_Handled = 1, "Service dispatches queued request");
   Check (MC.Carried_Drains = 1 and then MC.Carried_Closed = 2,
          "Service closes unaccepted carried handles automatically after handler returns");
   Check (MC.Control_Polls >= 2, "Service drains Serve_Defaults on every loop iteration");
   Check (Svc_Quiesced = 1, "Service runs Quiesce exactly once on Stop");
   Check (MC.Service_Armed_Waits >= 1,
          "Service Wait_Activity path sleeps only through Sleep_Guard permit");
   Check (MC.Clock_Ms - Start_Ms <= 20, "Service exits within 20 ms on Stop");

   --  Service Host: Sleep_Guard + Direct_Receive_On_Sleep + Before_Sleep/After_Sleep
   declare
      package SG renames CuBit.Foundation.Sleep_Guard;
      use type SG.Sleep_Phase;
      G : SG.Guard := SG.Begin_Prepare;
   begin
      Check (SG.Phase (G) = SG.Preparing and then not SG.Sleep_Ready (G),
             "Sleep_Guard Begin_Prepare enters Preparing");
      SG.Mark_Armed (G);
      Check (SG.Sleep_Ready (G), "Sleep_Guard Mark_Armed reaches Sleep_Ready");
      SG.Enter_Sleep (G);
      Check (SG.Phase (G) = SG.Sleeping, "Sleep_Guard Enter_Sleep enters Sleeping");
      SG.Finish_Sleep (G);
      Check (SG.Is_Idle (G), "Sleep_Guard Finish_Sleep restores Idle");
   end;

   MC.Reset;
   Napi_Before_Calls := 0;
   Napi_After_Calls  := 0;
   Napi_Quiesced     := 0;
   MC.Inject_Stop_On_Wait := 1;
   Test_Napi_Service.Run;
   Check (Napi_Before_Calls = 2,
          "Direct-receive Service skips sleep once then arms on second turn");
   Check (MC.Service_Armed_Receives = 1,
          "Direct-receive Service sleeps only through Receive_Request_Armed permit");
   Check (Napi_After_Calls = 1,
          "Service After_Sleep disarms rings exactly once per armed sleep (even on Stop)");
   Check (Napi_Quiesced = 1, "Direct-receive Service runs Quiesce once on Stop");

   --  Service Host: live-swap handoff path
   MC.Reset;
   Svc_Handoffs := 0;
   Svc_Quiesced := 0;
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := 16#9999#;
   MC.Enqueue_Request (CuBit.Messages.From_Word (7), Req, Carried_Handles => 1);
   Test_Service.Run;
   Check (Svc_Handoffs = 1 and then Svc_Quiesced = 1 and then MC.Carried_Closed = 1,
          "Service Handle_Handoff cleanly exits, closes carried handles, and runs Quiesce once");

   --  3. Driver Host: bounded monotonic MMIO Poll_Until
   MC.Reset;
   Probe_Polls := 0;
   MC.Clock_Step_On_Relax := 1;
   Start_Ms := MC.Clock_Ms;
   Poll_Never (Budget_Ms => 25, Timed_Out => Timed_Out, Check_Interval => 4);
   Check (Timed_Out and then MC.Clock_Ms - Start_Ms >= 25 and then MC.Clock_Ms - Start_Ms <= 35,
          "Poll_Until bounds missing-hardware MMIO probe to monotonic ms budget");

   MC.Reset;
   Probe_Polls := 0;
   MC.Clock_Step_On_Relax := 1;
   Poll_Fifth (Budget_Ms => 100, Timed_Out => Timed_Out, Check_Interval => 4);
   Check (not Timed_Out and then Probe_Polls = 5,
          "Poll_Until returns immediately when hardware condition becomes true");

   --  Driver Host: Not_Present reporting
   MC.Reset;
   Drv_Present := False;
   Drv_Quiesced := 0;
   Test_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (MC.Not_Present_Reports = 1 and then MC.Ready_Reports = 0 and then Drv_Quiesced = 1,
          "Driver reports Not_Present to devmgr and runs Quiesce when hardware absent");

   --  Driver Host: Ready + IRQ + live hot-swap unified Quiesce
   MC.Reset;
   Drv_Present := True;
   Drv_IRQ_Hits := 0;
   Drv_Quiesced := 0;
   Drv_Handled := 0;
   MC.Pending_IRQ_Bits := 16#01#;
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := F.Raw_Label (Hot_Swap_Label);
   MC.Enqueue_Request (CuBit.Messages.From_Word (9), Req, Carried_Handles => 0);
   Test_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (MC.Busy_Calibrated and then MC.Ready_Reports = 1
          and then MC.IRQ_Opened = 1 and then MC.IRQ_Closed = 1,
          "Driver calibrates busy poll, reports Ready, opens bound IRQ, and closes IRQ on exit");
   Check (Drv_IRQ_Hits = 16#01#, "Driver delivers bound IRQ bits to On_IRQ");
   Check (Drv_Quiesced = 1 and then MC.Replies_Sent = 1
          and then MC.Last_Reply_Label = 16#F000#,
          "Driver hot-swap Stop invokes unified Quiesce once and replies OK");

   --  Driver Host: shutdown Stop invokes same unified Quiesce
   MC.Reset;
   Drv_Present := True;
   Drv_Quiesced := 0;
   MC.Inject_Stop_On_Wait := 1;
   Test_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (Drv_Quiesced = 1 and then MC.IRQ_Closed = 1,
          "Driver shutdown Stop invokes unified Quiesce once and closes IRQ");

   --  Driver Host: Can_Poll_Request gating, Deliver_Control_Events, Hot_Swap_Stop_Badge
   MC.Reset;
   Gated_Can_Poll := False;
   Gated_Events := 0;
   Gated_Handled := 0;
   Gated_Ticks := 0;
   Gated_Quiesced := 0;
   MC.Enqueue_Control_Event
     ((Kind => CE.Grant_Revoked, Slot => 1, Generation => 1,
       Peer => CuBit.Process_IDs.From_Word (5)));
   --  Unbadged hot-swap stop must NOT stop the driver when Hot_Swap_Stop_Badge is set!
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := F.Raw_Label (Hot_Swap_Label);
   Req.authorityTag := 16#1234#;
   MC.Enqueue_Request (CuBit.Messages.From_Word (10), Req);
   --  Authorized hot-swap stop on next turn once Can_Poll_Request becomes True.
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := F.Raw_Label (Hot_Swap_Label);
   Req.authorityTag := F.Raw_Badge (Gated_Badge);
   MC.Enqueue_Request (CuBit.Messages.From_Word (11), Req);
   Test_Gated_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (Gated_Events = 1,
          "Driver Deliver_Control_Events dispatches On_Event");
   Check (Gated_Ticks >= 1 and then Gated_Handled = 1,
          "Driver Can_Poll_Request gates Poll_Request and rejects wrong Hot_Swap_Stop_Badge");
   Check (Gated_Quiesced = 1 and then MC.Last_Reply_Label = 16#F000#,
          "Driver Hot_Swap_Stop_Badge accepts authorized badge and Quiesces once");

   --  4. Headless App Host: immediate Stop wake in standby loop
   MC.Reset;
   App_Steps := 0;
   App_Quiesced := 0;
   MC.Inject_Stop_On_Wait := 1;
   Test_App.Run;
   Check (MC.Logstore_Routed and then App_Steps = 1 and then App_Quiesced = 1
          and then MC.Control_Polls >= 1,
          "Foundation.App routes logstore, drains Serve_Defaults, and runs Quiesce once on Stop");

   --  App Host: Deliver_Control_Events, Deliver_Raw_Reports, Skip_Activity_Wait
   MC.Reset;
   Raw_Events_Seen := 0;
   Raw_Reports_Seen := 0;
   Raw_Last_Label := 0;
   Raw_Quiesced := 0;
   MC.Enqueue_Control_Event
     ((Kind => CE.Control, Control => CE.Reload,
       Sender => CuBit.Process_IDs.From_Word (2)));
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := 1;
   MC.Enqueue_Raw_Report (Req);
   Test_Raw_App.Run;
   Check (not MC.Logstore_Routed and then Raw_Events_Seen = 1,
          "App Route_Console_To_Logstore=>False skips logstore and delivers Control_Events");
   Check (Raw_Reports_Seen = 1 and then Raw_Last_Label = 1
          and then not MC.Raw_Reports_Enabled,
          "App Deliver_Raw_Reports dispatches On_Raw_Report and disables retention on exit");
   Check (MC.Wait_Calls = 0 and then Raw_Quiesced = 1,
          "App Skip_Activity_Wait skips Wait_Activity_Until and Quiesces once");

   --  5. Block_Driver: describe/read/write refusal/identify/ring open + Authorize_Wait + hot-swap
   MC.Reset;
   Blk_Present := True;
   Blk_Posts := 0;
   Blk_Other := 0;
   Blk_Events := 0;
   Blk_Quiesced := 0;
   MC.Enqueue_Control_Event
     ((Kind => CE.Grant_Returned, Slot => 2, Generation => 1,
       Peer => CuBit.Process_IDs.From_Word (8)));
   --  5a. OP_DESCRIBE_DEVICE without write grant -> FEATURE_READ_ONLY advertised
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := BD.OP_DESCRIBE_DEVICE;
   MC.Enqueue_Request (CuBit.Messages.From_Word (20), Req);
   --  5b. OP_WRITE_BLOCKS without write grant -> refused
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := BD.OP_WRITE_BLOCKS;
   Req.tag.length := 4;
   Req.words (0) := 0;
   Req.words (2) := 1;
   MC.Enqueue_Request (CuBit.Messages.From_Word (20), Req);
   --  5c. OP_READ_BLOCKS -> sync Post + Collect + Block_Admit + Block_Settle
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := BD.OP_READ_BLOCKS;
   Req.tag.length := 4;
   Req.words (0) := 0;
   Req.words (2) := 1;
   MC.Enqueue_Request (CuBit.Messages.From_Word (20), Req);
   --  5d. OP_IDENTIFY_DEVICE -> Block_Admit + Encode + Block_Settle
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := BD.OP_IDENTIFY_DEVICE;
   Req.tag.length := 4;
   Req.words (0) := 0;
   Req.words (2) := 1;
   MC.Enqueue_Request (CuBit.Messages.From_Word (20), Req);
   --  5e. OP_OPEN_RING -> opens ring with carried-handle IPC flags, then idle Wait uses Authorize_Wait
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := BD.OP_OPEN_RING;
   Req.tag.length := 4;
   Req.tag.ipc := (Capability_Offered => True, Accepts_Capability => True, others => False);
   Req.words (0) := 1;
   MC.Enqueue_Request (CuBit.Messages.From_Word (21), Req);
   --  5f. Wrong hot-swap badge falls through to Handle_Other_Request
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := F.Raw_Label (Blk_Stop_Label);
   Req.authorityTag := 16#BAD#;
   MC.Enqueue_Request (CuBit.Messages.From_Word (22), Req);
   MC.Inject_Stop_On_Wait := 1;
   Test_Block_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (Blk_Events = 1 and then MC.Ready_Reports = 1,
          "Block_Driver delivers Control_Events and reports Ready");
   Check (Test_Block_Driver.Refused_Writes = 1,
          "Block_Driver Write_Grant_Required refuses unbadged write");
   Check (Blk_Posts = 1 and then MC.Block_Admits = 2 and then MC.Block_Settles = 2,
          "Block_Driver completes sync Read and Identify via Block_Admit/Block_Settle");
   Check (MC.Block_Rings_Accepted = 1 and then MC.Block_Rings_Replied = 1
          and then MC.Block_Wait_Calls >= 1 and then MC.Block_Rings_Closed = 1,
          "Block_Driver opens ring, sleeps via Authorize_Wait, and closes rings on Quiesce");
   Check (Blk_Other = 1 and then Blk_Quiesced = 1,
          "Block_Driver rejects wrong Hot_Swap_Stop_Badge and Quiesces once on Stop");

   --  Block_Driver Serve_Faulted_State when Present = False + Hot-swap authorized stop
   MC.Reset;
   Blk_Present := False;
   Blk_Quiesced := 0;
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := F.Raw_Label (Blk_Stop_Label);
   Req.authorityTag := F.Raw_Badge (Blk_Badge);
   MC.Enqueue_Request (CuBit.Messages.From_Word (23), Req);
   Test_Block_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (MC.Ready_Reports = 1 and then Blk_Quiesced = 1 and then MC.Last_Reply_Label = 16#F000#,
          "Block_Driver Serve_Faulted_State enters loop and accepts authorized Hot_Swap_Stop_Badge");

   --  Block_Endpoint: multi-unit dispatcher + write authority + async Collect_Finished
   MC.Reset;
   Ep_Posts := 0;
   Ep_Slot_Done := [others => False];
   Test_Block_Endpoint.Start (Test_State, Test_Ident);
   Check (MC.Busy_Calibrated and then Test_Block_Endpoint.Slot_Free
          and then not Test_Block_Endpoint.Outstanding,
          "Block_Endpoint Start calibrates busy poll and initializes free non-outstanding slots");
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := BD.OP_WRITE_BLOCKS;
   Req.tag.length := 4;
   Req.words (0) := 0;
   Req.words (2) := 1;
   Test_Block_Endpoint.Serve_As
     (Sender    => CuBit.Messages.From_Word (30),
      Request   => Req,
      State     => Test_State,
      Identity  => Test_Ident,
      Authority => BR.Read_Only_Access);
   Check (Test_Block_Endpoint.Refused_Writes = 1 and then not Test_Block_Endpoint.Outstanding,
          "Block_Endpoint Serve_As refuses ungranted write");
   Test_Block_Endpoint.Serve_As
     (Sender    => CuBit.Messages.From_Word (31),
      Request   => Req,
      State     => Test_State,
      Identity  => Test_Ident,
      Authority => BR.Writes_Granted);
   Check (Ep_Posts = 1 and then Test_Block_Endpoint.Outstanding
          and then MC.Saved_Replies_Kept = 1,
          "Block_Endpoint Serve_As posts granted write and keeps reply");
   Ep_Slot_Done (1) := True;
   Test_Block_Endpoint.Collect_Finished (Progressed);
   Check (Progressed and then not Test_Block_Endpoint.Outstanding
          and then MC.Saved_Answers_Sent = 1
          and then MC.Last_Reply_Label = F.Operation_Label (BD.REPLY_OK),
          "Block_Endpoint Collect_Finished settles and answers saved reply");

   --  6. Net_Driver: hot-path Busy_Poll, Arm_Doorbell_And_Recheck, Hot_Swap_Stop_Badge
   MC.Reset;
   Net_Polls := 0;
   Net_Arms := 0;
   Net_Handled := 0;
   Net_Events := 0;
   Net_Quiesced := 0;
   MC.Enqueue_Control_Event
     ((Kind => CE.Grant_Revoked, Slot => 3, Generation => 1,
       Peer => CuBit.Process_IDs.From_Word (4)));
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := F.Raw_Label (Net_Stop_Lbl);
   Req.authorityTag := 16#DEAD#;
   MC.Enqueue_Request (CuBit.Messages.From_Word (40), Req);
   MC.Inject_Stop_On_Wait := 1;
   Test_Net_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (MC.Busy_Calibrated and then Net_Events = 1 and then Net_Handled = 1,
          "Net_Driver calibrates busy poll, delivers Control_Events, rejects wrong hot-swap badge");
   Check (Net_Arms = 2 and then MC.Wait_Calls = 1 and then Net_Quiesced = 1,
          "Net_Driver Arm_Doorbell_And_Recheck skips sleep once when work found, then sleeps and Quiesces");

   --  7. GPU_Driver: Wait_Configure_IPC + Bind_IRQ_Before_Reply + No_Ready_Endpoint + Before_Sleep
   MC.Reset;
   GPU_Cfg_Done := False;
   GPU_Work_Polls := 0;
   GPU_Before_Sleeps := 0;
   GPU_Handled := 0;
   GPU_Events := 0;
   GPU_Quiesced := 0;
   --  Configure IPC request
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := 16#0101#;
   MC.Enqueue_Request (CuBit.Messages.From_Word (50), Req, Carried_Handles => 1);
   MC.Enqueue_Control_Event
     ((Kind => CE.Grant_Revoked, Slot => 4, Generation => 1,
       Peer => CuBit.Process_IDs.From_Word (5)));
   --  Wrong badge falls through to Handle_Request
   Req := CuBit.Messages.NULL_MESSAGE;
   Req.tag.label := F.Raw_Label (GPU_Stop_Lbl);
   Req.authorityTag := 16#1111#;
   MC.Enqueue_Request (CuBit.Messages.From_Word (51), Req);
   --  Wait once after Before_Sleep returns False on second turn
   MC.Inject_Stop_On_Wait := 1;
   Test_GPU_Driver.Run (Devmgr => CuBit.Handles.Foundation_Fixture.Mock_Endpoint);
   Check (MC.Busy_Calibrated and then GPU_Cfg_Done
          and then MC.IRQ_Opened = 1 and then MC.Ready_Reports = 0,
          "GPU_Driver calibrates busy poll, runs Wait_Configure_IPC, binds IRQ, and honors No_Ready_Endpoint");
   Check (GPU_Events = 1 and then GPU_Handled = 1 and then GPU_Work_Polls >= 2,
          "GPU_Driver delivers Control_Events, polls work, and rejects wrong Hot_Swap_Stop_Badge");
   Check (GPU_Before_Sleeps = 2 and then MC.Wait_Calls = 1 and then GPU_Quiesced = 1,
          "GPU_Driver Before_Sleep skips sleep when Work_Pending, then sleeps and Quiesces");

   --  8. Input_Driver: urgency reservation, 2-line IRQ attach, Before_Sleep, Clock_Backoff
   MC.Reset;
   Inp_Polls := 0;
   Inp_Before_Sleeps := 0;
   Inp_Events := 0;
   Inp_Quiesced := 0;
   Inp_Clock_Backoff := True;
   MC.Enqueue_Control_Event
     ((Kind => CE.Grant_Revoked, Slot => 5, Generation => 1,
       Peer => CuBit.Process_IDs.From_Word (6)));
   MC.Inject_Stop_On_Wait := 1;
   Test_Input_Driver.Run
     (Devmgr            => CuBit.Handles.Foundation_Fixture.Mock_Endpoint,
      Urgency_Authority => CuBit.Handles.Foundation_Fixture.Mock_Scheduling);
   Check (MC.Busy_Calibrated and then MC.Input_Urgency_Reserved and then MC.IRQ_Opened = 1
          and then MC.IRQ_Attached = 1 and then MC.Last_IRQ_Badge = 2,
          "Input_Driver calibrates busy poll, reserves urgency, and attaches 2nd IRQ line with badge 2");
   Check (Inp_Events = 1 and then Inp_Before_Sleeps = 2
          and then MC.Sleep_Calls = 1 and then MC.Wait_Calls = 0 and then Inp_Quiesced = 1,
          "Input_Driver Before_Sleep gates sleep and Use_Clock_Backoff calls Sleep_Fallback(7)");

   --  9. Audio_Driver: Reserve_Realtime + polled period fallback + Quiesce
   MC.Reset;
   Aud_Active := True;
   Aud_Polled := 0;
   Aud_Handled := 0;
   Aud_Quiesced := 0;
   MC.Inject_Stop_On_Wait := 2;
   Test_Audio_Driver.Run
     (Devmgr             => CuBit.Handles.Foundation_Fixture.Mock_Endpoint,
      Realtime_Authority => CuBit.Handles.Foundation_Fixture.Mock_Scheduling);
   Check (MC.Busy_Calibrated and then MC.Realtime_Reserved and then MC.Reserved_Period_Us = 5_000
          and then MC.Reserved_Budget_Us = 250,
          "Audio_Driver calibrates busy poll and reserves RT scheduling (5000 us / 250 us)");
   Check (Aud_Polled = 1 and then Aud_Quiesced = 1,
          "Audio_Driver runs On_Polled_Period when no IRQ bound and Quiesces once on Stop");

   --  10. All 12 Contracts.* Tables + Unified Authority_Policy.Policies (1 .. 30)
   Check_ACPI_Contracts;
   Check_Config_Contracts;
   Check_Desktop_Contracts;
   Check_Display_Contracts;
   Check_Filesystem_Contracts;
   Check_HWKey_Contracts;
   Check_Installer_Contracts;
   Check_Mixer_Contracts;
   Check_Netmgr_Contracts;
   Check_Power_Contracts;
   Check_Secrets_Contracts;
   Check_TLS_Contracts;

   for I in AP.Policy_Index loop
      declare
         P : constant AP.Role_Policy := AP.Policies (I);
      begin
         Check (P.Issued_By_FAP
                and then P.Role /= F.No_Role
                and then P.Provider /= F.No_Role
                and then P.Badge /= F.No_Badge
                and then (if P.Tier = AP.Tier_TCB then P.System_Only),
                "Policy(" & AP.Policy_Index'Image (I) & ") well-formed");
         Check (AP.Has_Policy (P.Role)
                and then AP.Policy_For (P.Role) = P,
                "Policy(" & AP.Policy_Index'Image (I) & ") lookup");
         for J in AP.Policy_Index loop
            if I /= J then
               Check (P.Role /= AP.Policies (J).Role
                      and then P.Badge /= AP.Policies (J).Badge,
                      "Policy unique pair");
            end if;
         end loop;
      end;
   end loop;

   Check (AP.Badge_Satisfies (AP.Badge_Power_Sources, AP.Provider_Power, F.Auth_Observer)
          and then not AP.Badge_Satisfies (AP.Badge_Power_Sources, AP.Provider_Power, F.Auth_Admin)
          and then AP.Badge_Satisfies (AP.Badge_Secrets_Builder, AP.Provider_Secrets, F.Auth_Builder)
          and then not AP.Badge_Satisfies (AP.Badge_Secrets_Builder, AP.Provider_Secrets, F.Auth_Admin)
          and then not AP.Badge_Satisfies (F.No_Badge, AP.Provider_Secrets, F.Auth_Client),
          "Authority_Policy.Badge_Satisfies enforces exact levels and denies No_Badge");

   Check (AP.Resolve_Mint_Role (AP.Provider_Secrets, "com.cubit.desktop", False) = AP.Role_Secrets_Builder
          and then AP.Resolve_Mint_Role (AP.Provider_Secrets, "com.cubit.ccl-console", False) = AP.Role_Secrets_Admin
          and then AP.Resolve_Mint_Role (AP.Provider_Secrets, "com.cubit.agent", False) = AP.Role_Secrets_Admin
          and then AP.Policy_For (AP.Role_Secrets_Admin).Tier = AP.Tier_Admin
          and then AP.Resolve_Mint_Role (AP.Provider_TLS, "com.cubit.imap-login", True) = AP.Role_TLS_Login_Helper
          and then AP.Resolve_Mint_Role (AP.Provider_Secrets, "com.cubit.imap-login", True) = AP.Role_Secrets_Login_Help
          and then AP.Resolve_Mint_Role (AP.Provider_TPM, "com.cubit.secrets", False) = AP.Role_TPM_Vault
          and then AP.Resolve_Mint_Role (AP.Provider_Secrets, "com.cubit.mail", False) = AP.Provider_Secrets,
          "Authority_Policy.Resolve_Mint_Role resolves pkgId & Login_Helper roles cleanly");

   --  Gate 2 Regression (C1 Bug 2): Power profile vs shutdown/TCB badge & level separation.
   Check (AP.Policy_For (AP.Role_Power_Profile).Level = F.Auth_Client
          and then AP.Policy_For (AP.Role_Power_Profile).Tier = AP.Tier_Standard
          and then AP.Badge_Satisfies (AP.Badge_Power_Profile, AP.Provider_Power, F.Auth_Client)
          and then not AP.Badge_Satisfies (AP.Badge_Power_Profile, AP.Provider_Power, F.Auth_Admin)
          and then not CuBit.Foundation.Contracts.Power.Badge_Matches_Level
            (CuBit.CPU_Power.Profile_Tag, F.Auth_Admin)
          and then not CuBit.Foundation.Contracts.Power.Badge_Matches_Level
            (CuBit.CPU_Power.Profile_Tag, F.Auth_System_TCB)
          and then CuBit.Foundation.Contracts.Power.Badge_Matches_Level
            (CuBit.CPU_Power.Profile_Tag, F.Auth_Client)
          and then CuBit.Foundation.Contracts.Power.Badge_Matches_Level
            (CuBit.Power_Requests.Desktop_Tag, F.Auth_Client)
          and then CuBit.Foundation.Contracts.Power.Badge_Matches_Level
            (CuBit.Power_Requests.Console_Tag, F.Auth_Client)
          and then CuBit.Foundation.Contracts.Power.Badge_Matches_Level
            (CuBit.Power_Requests.Desktop_Tag, F.Auth_System_TCB),
          "Contracts.Power separates Auth_Client (Profile_Tag + Desktop/Console), Auth_Admin, and Auth_System_TCB");

   --  Gate 2 Regression (C1 Bug 1): Resolve_Mint_Role promotion to Role_Secrets_Admin (Tier_Admin)
   --  must be denied in Standard_User / Autonomous_Agent zones.
   declare
      package DP   renames Domain_Policy;
      package LAtt renames Launch_Attenuation;
      package SL   renames Session_Launch;
      use type DP.Role_Tier;
      Permissive_Spec : DP.Domain_Spec;
      Promoted_Role   : constant F.Role_ID :=
        AP.Resolve_Mint_Role (AP.Provider_Secrets, "com.cubit.agent", False);
      Promoted_Tier   : constant DP.Role_Tier :=
        (case AP.Policy_For (Promoted_Role).Tier is
            when AP.Tier_Standard => DP.Standard_Role,
            when AP.Tier_Admin    => DP.Admin_Control,
            when AP.Tier_TCB      => DP.TCB_Hardware);
   begin
      Permissive_Spec.Envelope.Kinds := [others => True];
      Permissive_Spec.Envelope.Service_Rights := LAtt.Read_Right + LAtt.Write_Right;
      Permissive_Spec.Envelope.Allowed_Roles := [others => True];
      Check (Promoted_Role = AP.Role_Secrets_Admin
             and then Promoted_Tier = DP.Admin_Control
             and then not DP.Session_Role_Admitted
               (DP.Standard_User, Permissive_Spec, DP.Password_Admin_Policy,
                SL.Service, DP.Service_Role_Index (Promoted_Role),
                Promoted_Tier, LAtt.Read_Right + LAtt.Write_Right, False)
             and then not DP.Session_Role_Admitted
               (DP.Autonomous_Agent, Permissive_Spec, DP.Password_Admin_Policy,
                SL.Service, DP.Service_Role_Index (Promoted_Role),
                Promoted_Tier, LAtt.Read_Right + LAtt.Write_Right, False),
             "Promoted Role_Secrets_Admin (Tier_Admin) denied in Standard_User and Autonomous_Agent");
   end;

   Ada.Text_IO.Put_Line
     ("foundation: " & Natural'Image (Passed + Audit_Res.Checks_Run) &
      " checks (" & Natural'Image (Audit_Res.Checks_Run) & " audit + " &
      Natural'Image (Passed) & " lifecycle), " &
      Natural'Image (Failed + Audit_Res.Checks_Failed) & " failed");

   if Failed > 0 or else Audit_Res.Checks_Failed > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Main;
