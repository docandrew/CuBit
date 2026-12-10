pragma Ada_2022;
with CuBit.Readiness;
with CuBit.Waits;
with Desktop_Log_IO;
with GNAT.Source_Info;
with CuBit.Boot_Milestone_Codes;
with Desktop_Bootstrap_Logs;
with Desktop_Bootstrap_Notes;
with Desktop_Startup_Clock;
with CuBit.Boot_Milestones;
with Compositor_Transfer_Delta;
with Desktop_Renderer_Startup;
with Desktop_Renderer_Report;
with Desktop_Renderer_Worker;
with Desktop_Startup_Progress;
with Desktop_Input_Overlay;
with Compositor_Frame_Replacement;
with Desktop_Input_Diagnostic;
with Desktop_Breadcrumbs;
with Compositor_Backend_Selection;
with Compositor_Pacing;
with Desktop_Display_Timing;
with CuBit.Display_Frame_Damage;
with Desktop_Composition_Settings;
with Compositor_Focus;
with Compositor_Source_Damage;
with Compositor_Source_Content;
with Vulkan_Submission;
with Compositor_Stall_Watch;
with Compositor_Surface_State;
with Compositor_Source_Loans;
with Compositor_Density;
with Compositor_Density_Selection;
with CuBit.Desktop_Protocol.Publication;
with Compositor_Gradient;
with Compositor_Workspace;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Desktop compositor/session service prototype
------------------------------------------------------------------------------
with Desktop_Timing_Policy;
with Desktop_Key_Policy;
with Desktop_Metrics;
with Compositor_Stream_Copy;
with Desktop_Logs;
with Desktop_Storage_Policy;
with Compositor_Text;
with Client_Glyph_Blend;
with Glyph_Gamma;
with Glyph_Pen;
with Compositor_Sampling;
with Compositor_Pointer_Over;
with Client_Raster;
with Client_Text_Encoding;
with Compositor_Row_Copy;
with Compositor_Elapsed;
with Compositor_Latency;
with Desktop_Latency_Report;
with CuBit.Present_Timing;
with Compositor_Stage_Metrics;
with Compositor_Work_Metrics;
with Compositor_Frame_Trace;
with Compositor_Source_Trace;
with Compositor_Render_Trace;
with Compositor_Input_Trace;
with Compositor_Input_Queue;
with Compositor_Input_Batches;
with Compositor_Input_Batch_Wire;
with Compositor_Input_Protocol;
with Compositor_Input_Acknowledgment;
with Compositor_Input_Delivery_Pool;
with CuBit.Published_Clock;
with Desktop_Input_Transfer;
with Desktop_Surface_Rings;
with Desktop_Input_Sources;
with Desktop_Frame_Ring;
with Desktop_Path_Timing;
with Desktop_Memory_Bench;
with CuBit.Call_Census;
with Compositor_Close_Request;
with Compositor_Dispatch_Budget;
with CuBit.Monotonic;
with CuBit.Process_List;
with CuBit.Process_Observer_Lists;
with CuBit.Timing_Histograms;
with Compositor_Requests;
with Compositor_Presentation;
with Compositor_Pool;
with Compositor_Repaint;
with Compositor_Output_Retirement;
with Compositor_Lease_Request;
with Compositor_Layout_Restore;
with Compositor_Layout_Resize;
with CuBit.Output_Discovery;
with CuBit.Output_Modes;
with Compositor_Storage;
with CuBit.Display_Pool_Protocol;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Owned_Reservations;
with CuBit.System_Facts;
with CuBit.CPU_Times;
with CuBit.CPU_Load;
with CuBit.Display_Protocol;
with CuBit.Display_Capture;
with CuBit.Display_Layouts;
with CuBit.Display_Arrangement;
with CuBit.Desktop_Messages;
with CuBit.Input;
with CuBit.Channel_Protocol;
with Absolute_Pointer;
with CuBit.Audio_Control;
with CuBit.Clocks;
with CuBit.Click_Sequences;
with CuBit.Theme;
with Desktop_Cursors;
with Desktop_Pointer_Plane;
with CuBit.Display_Plane_Protocol;
with CuBit.Display_Planes;
with Compositor_Cursor;
with Desktop_Icons;
with Desktop_Icon_Pixels;
with CuBit.Fonts;
with CuBit.UI_Metrics;
with Desktop_Agent_Consent;
with Text_Fit;
with CuBit.UI.Window_Chrome;
with Desktop_Wallpaper;
with Desktop_Wallpaper_Assets;
with Desktop_Icon_Assets;
with Icon_Edge_Choice;
with Desktop_Wallpaper_Layers;
with Desktop_Window_Placement;
with Desktop_Settings;
with Desktop_Snapshots;
with Desktop_Time_Zone_Setting;
with Time_Zones;
with Desktop_Launch;
with Desktop_Launch_Notice;
with Desktop_Launch_Request;
with CCL.Configurations;
with Desktop_Notifications;
with Desktop_Task_Groups;
with Desktop_Surface_Limits;
with Desktop_Heap_Objects;
with Desktop_Deskbar_Layout;
with Desktop_Deskbar_Style;
with Desktop_Status_Items;
with Desktop_Launch_Refresh;
with Desktop_Procmgr_Worker;
with CuBit.Child_Exits;
with CuBit.Control_Events;
with CuBit.Launch_Arguments;
with CuBit.Launch_Grants;
with Desktop_Status_Refresh;
with Desktop_Network_Refresh;
with Desktop_Power_Refresh;
with Desktop_Power_Text;
with Desktop_Battery_Glyph;
with CuBit.Power_Sources;
with Desktop_Network_Model;
with Desktop_Network_Rows;
with Auth_QR;
with Desktop_Address_Editor;
with Desktop_Net_Address;
with Desktop_Status_Panel;
with Desktop_Network_Glyphs;
with CuBit.UI.Editor;
with Desktop_Load_Bars;
with CuBit.Wifi_Control;
with CuBit.Wifi_Report;
with CuBit.Net_Manager_Report;
with CuBit.Net_Link;
with Desktop_GPU_Wake;
with Desktop_Launch_Menus;
with Desktop_CPU_Power;
with Desktop_Shutdown;
with Desktop_Clipboard;
with Desktop_Capture;
with Desktop_Capture_Policy;
with Desktop_Trust_Domains;
with Domain_Identities;
with Clipboard_Store;
with Clipboard_Menu;
with Key_Repeat;
with Desktop_Display_Scale_Settings;
with Desktop_Appearance_Settings;
with Desktop_Backdrop_Style;
with Desktop_Display_Modeset_Settings;
with Desktop_Display_Mode_Settings;
with Desktop_Mode_Trial;
with Desktop_Auto_Scale;
with Desktop_GPU_Power_Settings;
with Client_Popup_Layout;
with Client_Tooltip_Policy;
with Desktop_Tooltips;
with Desktop_Super_Keys;
with CuBit.Keys;
with CuBit.Keys.Labels;
with CuBit.UI.Keycaps;
with CuBit.UI.Keycap_Renderer;
with CuBit.UI.Modifier_Reveal;
with Desktop_App_Describe;
with Desktop_Task_Card;
with Desktop_Task_Cards;
with CuBit.App_Names;
with CCL.Interfaces.Desktop_Launch;
with CuBit.Appearance;
with CuBit.Settings;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Theme_CCL;
with CuBit.UI.Theme_Data;
with CuBit.Desktop_Protocol;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Notifications;
with CuBit.Memory_Loans;
with CuBit.Channels;
with CuBit.Handles.Devices;
with CuBit.Handles.Control;
with CuBit.Handles.Startup;
with CuBit.Startup_Tables;
with Startup;
with Desktop_Endpoints;
with CuBit.Graphics_Metrics;
with CuBit.Graphics_Metrics_IO;
with Presentation_Test_Policy;
with Desktop_Fault_Policy;
with Desktop_Composition;
with Compositor_Damage;
with Compositor_Transition;
with Desktop_Compositor;
with CuBit.Console_Route;

procedure main is
   procedure debugPrint (Text : String) renames Desktop_Logs.Write;
   package DM renames Desktop_Metrics;
   use type Desktop_Composition_Settings.Scanout_Use;
   package Close_Policy renames Compositor_Close_Request;
   package DSP renames CuBit.Display_Protocol;
   package DL renames CuBit.Display_Layouts;
   package DG renames DL.G;
   use type DSP.Output_Number, DL.Admission_Status;
   use type DG.Pixel_Edge;
   use type DG.Logical_Coordinate;
   use type Desktop_Settings.Page;
   package GM renames CuBit.Graphics_Metrics;
   stagingCopies : GM.Counter;
   stagingReporter : CuBit.Graphics_Metrics_IO.Reporter;
   use ASCII;
   package DP renames CuBit.Desktop_Protocol;
   package Publication renames CuBit.Desktop_Protocol.Publication;
   package Surface_Policy is new Compositor_Surface_State;
   use type Publication.Configuration;
   use type DP.Status_Code;
   use type DP.Damage_Mode;
   use type CuBit.Input.Device_Class;
   use type CuBit.Input.Delivery_Class;
   use type CuBit.Keys.Key;


   --  The urgency reservation the manifest's "urgency" grant covers.
   --  Split Desktop's 2500/10000 us RT grant across the compositor main thread
   --  (2000/10000 us) and Desktop_Pointer_Plane's Band-0 cursor worker (500/10000 us).
   Urgency_Budget_Us : constant := 2_000;
   Urgency_Period_Us : constant := 10_000;
   EVENT_KEYBOARD : constant Unsigned_32 := 1;
   EVENT_MOUSE    : constant Unsigned_32 := 2;

   OP_DESKTOP_HELLO    : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Hello);
   OP_DESKTOP_BYE      : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Goodbye);
   OP_DESKTOP_GET_INFO : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Get_Information);
   OP_SURFACE_CREATE   : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Create_Surface);
   OP_SURFACE_DESTROY  : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Destroy_Surface);
   OP_SURFACE_PRESENT  : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Present_Surface);
   OP_SURFACE_RESIZE   : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Resize_Surface);
   OP_SURFACE_ATTACH_BUFFER : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Attach_Buffer);
   OP_SURFACE_SET_POINTER_CURSOR : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Set_Pointer_Cursor);
   OP_WINDOW_SET_LIMITS : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Set_Window_Limits);
   OP_WINDOW_SET_TITLE  : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Set_Window_Title);
   OP_WINDOW_APPEND_TITLE : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Append_Window_Title);
   OP_INPUT_POLL       : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Poll_Input);
   OP_INPUT_WAIT       : constant Unsigned_32 := DP.Operation'Enum_Rep (DP.Wait_Input);
   INPUT_REPLY_MORE_PENDING : constant Protocol_Flags := 1;

   OP_DISPLAY_GET_INFO      : constant Unsigned_32 := DSP.Operation'Enum_Rep (DSP.Get_Information);
   OP_DISPLAY_CLEAR         : constant Unsigned_32 := DSP.Operation'Enum_Rep (DSP.Clear);
   OP_DISPLAY_GET_STATUS    : constant Unsigned_32 := DSP.Operation'Enum_Rep (DSP.Get_Status);
   --  Get_Status word 1: Display lends its scanout buffers (UI-020).
   Display_Lends_Scanout : constant Unsigned_64 := 16#0010#;
   OP_DISPLAY_ACQUIRE       : constant Unsigned_32 := DSP.Operation'Enum_Rep (DSP.Acquire_Display);
   OP_DISPLAY_RELEASE       : constant Unsigned_32 := DSP.Operation'Enum_Rep (DSP.Release_Display);

   UI_OK              : constant Unsigned_64 := 0;
   UI_ERR_DENIED      : constant Unsigned_64 := 1;
   UI_ERR_BAD_OBJECT  : constant Unsigned_64 := 2;
   UI_ERR_BAD_STATE   : constant Unsigned_64 := 3;
   UI_ERR_UNSUPPORTED : constant Unsigned_64 := 5;

   SURFACE_FLAG_SHELL  : constant Unsigned_64 := 1;
   SURFACE_FLAG_WINDOW : constant Unsigned_64 := 2;

   WINDOW_FLAG_DECORATED      : constant Unsigned_64 := 1;
   WINDOW_FLAG_RESIZABLE      : constant Unsigned_64 := 2;
   WINDOW_FLAG_MINIMIZABLE    : constant Unsigned_64 := 4;
   WINDOW_FLAG_MAXIMIZABLE    : constant Unsigned_64 := 8;
   WINDOW_FLAG_CLOSEABLE      : constant Unsigned_64 := 16;
   WINDOW_FLAG_FIXED_SIZE     : constant Unsigned_64 := 128;
   WINDOW_FLAGS_DEFAULT : constant Unsigned_64 :=
      WINDOW_FLAG_DECORATED or WINDOW_FLAG_RESIZABLE or
      WINDOW_FLAG_MINIMIZABLE or WINDOW_FLAG_MAXIMIZABLE or
      WINDOW_FLAG_CLOSEABLE;

   INPUT_NONE      : constant Unsigned_64 := 0;
   INPUT_KEY_DOWN  : constant Unsigned_64 := 1;
   INPUT_KEY_UP    : constant Unsigned_64 := 2;
   INPUT_POINTER_MOVE : constant Unsigned_64 := 3;
   INPUT_POINTER_DOWN : constant Unsigned_64 := 4;
   INPUT_POINTER_UP   : constant Unsigned_64 := 5;
   INPUT_TEXT      : constant Unsigned_64 := 6;
   INPUT_POINTER_WHEEL : constant Unsigned_64 := 7;
   INPUT_CONFIGURE : constant Unsigned_64 := 8;
   INPUT_RESYNC    : constant Unsigned_64 := 9;

   SET1_EXTENDED_PREFIX : constant Unsigned_8 := 16#E0#;

   PIXEL_FORMAT_BGRA8888 : constant Unsigned_64 :=
     DP.Pixel_Format'Enum_Rep (DP.BGRA_8888);
   PS_BUF_SIZE : constant Unsigned_64 := 8192;

   -- Current logical drawing canvas: an owned output slot for direct rendering,
   -- otherwise the compatibility scene. Output-local storage lives below.
   fbWidth  : Natural := 0;
   fbHeight : Natural := 0;
   fbPitch  : Natural := 0;
   fbBpp    : Natural := 0;
   backBufferAddr : System.Address := System.Null_Address;
   privateSceneAddr : System.Address := System.Null_Address;
   directOutput : Boolean := False;
   repairingTarget : Boolean := False;
   sceneCapacityBytes : Natural := 0;
   package CR renames Compositor_Requests;
   package CP renames Compositor_Presentation;
   package BP renames Compositor_Pool;
   package RP renames Compositor_Repaint;
   package FD renames CuBit.Display_Frame_Damage;
   pragma Compile_Time_Error (FD.Maximum_Boxes /= Compositor_Damage.Capacity,
     "a frame's damage record must hold every box of a frame");
   package PS is new Compositor_Storage;
   use type PS.Ticket, PS.Phase;
   -- Two outputs with three targets each, one scene reserve and one drag layer.
   pixelStorage : PS.State := PS.Open
     (Positive (Unsigned_64'Min (Unsigned_64 (Desktop_Storage_Policy.Maximum_Bytes),
       8 * DP.Maximum_Buffer_Bytes)));
   type Pixel_Allocation is record
      Ticket : PS.Ticket := PS.No_Ticket;
      Address : Unsigned_64 := 0;
   end record;
   pixelAllocations : array (PS.Slot) of Pixel_Allocation;
   sceneAllocation, dragAllocation : PS.Ticket := PS.No_Ticket;
   package PW renames CuBit.Display_Pool_Protocol;
   use type BP.Ticket;
   use type CP.Phase;
   requestSequence : Unsigned_64 := 0;
   asyncAnnounced, releaseAnnounced : Boolean := False;
   --  Desktop_Fault_Policy: this desktop leased the display from an owner
   --  that ended (it is a restart), so it does not fail on purpose.
   faultChecked, tookOverDisplay : Boolean := False;
   sparseCopyAnnounced : Boolean := False;
   retiredThrough : Unsigned_64 := 0;
   dragBaseBufferAddr : System.Address := System.Null_Address;
   dragBaseReady : Boolean := False;
   dragCacheAnnounced : Boolean := False;
   compositionExcludedSurface : Unsigned_64 := 0;
   spawnLoan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   spawnGrantReady : Boolean := False;
   launchRequest : CR.State;
   launchName : String (1 .. 255) := [others => ' '];
   launchNameLength : Natural range 0 .. 255 := 0;
   --  The menu label of the pending launch: what a launch notice names.
   launchLabel : Desktop_Launch_Notice.Name_Text := [others => ' '];
   launchLabelLength : Desktop_Launch_Notice.Name_Length := 0;
   --  The launched children not yet showing a window (Desktop_Launch_Notice);
   --  a failure to start is posted to the Deskbar's notification centre.
   launchWatch : Desktop_Launch_Notice.Watch_Table;
   launchInputAnnounced : Boolean := False;
   --  When the pending launch was submitted (monotonic ms), and the
   --  launches Desktop stopped waiting for (Desktop_Launch_Request).
   launchSubmittedMs : Unsigned_64 := 0;
   launchStale : Desktop_Launch_Request.Stale_Tokens;
   --  procmgr may park a launch up to a provider's ready deadline: Desktop
   --  must wait longer than that before it stops waiting.
   pragma Compile_Time_Error
     (Desktop_Launch_Request.Answer_Limit_Ms <= CCL.Configurations.MAX_READY_DEADLINE_MS,
      "Desktop_Launch_Request.Answer_Limit_Ms must exceed procmgr's longest park");
   doomPid : Process_ID := No_Process;
   psBufAddr : System.Address := System.Null_Address;

   -- The current canvas is always privately writable. Completed output slots
   -- remain immutable until Display confirms the matching frame acquisition ended.
   -- One software-rendering line per process, carrying its actual cause.
   mesaAnnounced, softwareAnnounced : Boolean := False;
   mesaTextAnnounced, mesaTextFallbackAnnounced, retainedTextAnnounced : Boolean := False;
   textSceneRetry : Boolean := False;
   physicalClientAnnounced : Boolean := False;
   procedure exitProcess (Status : Integer)
     with Import, Convention => C, External_Name => "_exit", No_Return;
   --  Every exit says why first (a Warning naming the exit's source
   --  location, flushed to logstore): Desktop never exits silently (NUC
   --  freeze 2026-10-12: a silent _exit left the screen on its last frame
   --  and nothing in Logs).
   procedure exitCompositor
     (Status : Integer;
      Where : String := GNAT.Source_Info.Source_Location;
      Unit : String := GNAT.Source_Info.Enclosing_Entity) with No_Return;
   procedure exitCompositor
     (Status : Integer;
      Where : String := GNAT.Source_Info.Source_Location;
      Unit : String := GNAT.Source_Info.Enclosing_Entity) is
   begin
      Desktop_Logs.Warn ("desktop: exiting (code" & Status'Image & ") at " & Where & " in " & Unit);
      Desktop_Log_IO.Flush;
      exitProcess (Status);
   end exitCompositor;
   Bootstrap_CPU : Boolean := False;
   --  The bootstrap screen's stage line (drawBootstrapDiagnostics).
   Stage_Presenting : aliased constant String := "bootstrap frame (Display)";
   Waiting_Display  : aliased constant String := "Display to show this frame";
   Stage_Renderer   : aliased constant String := "renderer startup next";
   Waiting_GPU      : aliased constant String :=
     "the render service (intel-gpu) to create the Vulkan device; " &
     "if this stays, Desktop is blocked there";
   bootstrapStage   : access constant String := Stage_Presenting'Access;
   bootstrapWaiting : access constant String := Waiting_Display'Access;
   --  While the renderer worker runs (Wait_For_Renderer), the bootstrap
   --  screen is redrawn every Bootstrap_Tick_Ms with the step in progress,
   --  so a photo shows whether Desktop is alive and where startup stands.
   --  Renderer_Startup_Budget_Ms bounds the whole startup, whatever the GPU
   --  stack does (it may block outside IPC too). Each GPU-service call is
   --  bounded separately (5 s, Desktop_Renderer_Startup) and a stalled
   --  service fails the rest at once (Native_GPU_Calls), so a service that
   --  never answers ends startup by the bound; the budget is that plus 1 s.
   Bootstrap_Tick_Ms          : constant := 500;
   Renderer_Startup_Budget_Ms : constant := 6_000;
   rendererWorkerActive : Boolean := False;
   rendererStartedMs    : Unsigned_64 := 0;
   bootstrapFrames      : Unsigned_64 := 0;
   bootstrapReleased    : Boolean := False;
   Diagnostic_Loops, Diagnostic_Keys, Diagnostic_Mouse,
     Diagnostic_Requests, Diagnostic_Frames, Diagnostic_Buttons : Unsigned_64 := 0;
   package DI renames Desktop_Input_Diagnostic;
   Input_Diagnostic : DI.State;
   Diagnostic_Last_Us : Unsigned_64 := Unsigned_64'Last;
   Diagnostic_Pipeline_Valid : Boolean := False;
   Diagnostic_Pipeline_Stage, Diagnostic_Pipeline_Index : Unsigned_32 := 0;
   Diagnostic_Pipeline_Result : Integer_32 := 0;
   backBufferReady : Boolean := False;
   outputDrainRequested, outputReopenPending, shutdownRequested : Boolean := False;
   drawingBackBuffer : Boolean := False;

   type Rect is record
      x : Natural := 0;
      y : Natural := 0;
      w : Natural := 0;
      h : Natural := 0;
   end record;
   function damageRectangle (B : Compositor_Damage.Box) return Rect is
     (if Compositor_Damage.Valid (B) then
        (B.Left, B.Top, B.Right - B.Left, B.Bottom - B.Top)
      else (others => 0));

   procedure addOutputDamage (S : in out Compositor_Damage.State; R : Rect) is
   begin
      if R.w > 0 and then R.h > 0 then
         Compositor_Damage.Add (S, (R.x, R.y, R.x + R.w, R.y + R.h));
      end if;
   end addOutputDamage;

   --  Initial native arrangement: adjacent, mixed-size, unit-scale outputs.
   --  Each output registers three root-owned targets and tracks one held frame.
   --  A pool writer stays distinct from the immutable Display-held slot.
   --  The Mesa selection renders scene state directly at each output density;
   --  the legacy backend retains its logical-canvas copy path. Native-density
   --  client allocations, Settings toolkit drawing and rotation remain work.
   subtype Output_Index is DSP.Output_Number range 0 .. 1;
   --  DESKTOP-FIRST-SCENE was printed for the output.
   firstSceneReported : array (Output_Index) of Boolean := [others => False];
   type Target_Storage is record
      Slot_Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      Address : System.Address := System.Null_Address;
      Granted : Boolean := False;
      --  UI-020: Address is the backend's scanout buffer, lent (Loan_Mem,
      --  closed at output close); Slot_Loan is the client's own slot buffer.
      Lent : Boolean := False;
      Loan_Mem : CuBit.Handles.Memory_Objects.Memory :=
        CuBit.Handles.Memory_Objects.No_Memory;
   end record;
   type Target_Array is array (BP.Live_Slot) of Target_Storage;
   type Output_Presentation is record
      Trace_Output : Output_Index := 0;
      Enabled, Leased : Boolean := False;
      Geometry : DG.Output := (Width => 1, Height => 1, others => <>);
      Pitch : Natural := 0;
      Buffer : System.Address := System.Null_Address;
      Targets : Target_Array;
      Pool : BP.State;
      --  UI-020: the targets are the scanout buffers themselves (lent):
      --  a published frame stays on screen until the next one latches.
      Lent : Boolean := False;
      Repaint : RP.State;
      Started : Unsigned_64 := 0;
      Started_Us : Unsigned_64 := Compositor_Elapsed.Unavailable;
      Transfer : CP.State;
      Damage, Frame_Damage : Compositor_Damage.State;
      --  Frames Display dropped in a row (CP.Drops); bounded below.
      Dropped_In_Row : Natural := 0;
      --  LAT-002: when to compose against the next latch (Compositor_Pacing),
      --  and when the newest frame's composition began (its cost to arm).
      Pacing : Compositor_Pacing.State;
      Compose_Start_Us : Unsigned_64 := 0;
      --  LAT-003: damage as drawing reported it since the last capture,
      --  and the frame being composed's cost breakdown (Desktop_Metrics).
      Raw_Boxes, Raw_Pixels : Unsigned_64 := 0;
      Breakdown : Desktop_Metrics.Frame_Breakdown;
      --  LAT-003 staged lending: compose into Composed (slot 1's own rows,
      --  the same cache-hot lines every frame), then stream each frame's
      --  boxes to the lent scanout buffer (Compositor_Stream_Copy).
      Staged : Boolean := False;
      Composed : System.Address := System.Null_Address;
   end record;
   presentations : array (Output_Index) of Output_Presentation;
   --  The target slot of each output's newest presented frame (0: none
   --  yet): what a display-capture request copies (Desktop_Capture). It
   --  is never the writer: the next writer is acquired after a present.
   lastPresented : array (Output_Index) of BP.Slot := [others => 0];
   --  Consecutive dropped frames tolerated on one output before the
   --  transfer counts as broken; and all dropped frames, for the log.
   Max_Dropped_In_Row : constant := 8;
   droppedFrames : Unsigned_64 := 0;

   --  Output mode changes (a resized VM window; docs/vm-guide.md). Display
   --  answers the watch when its catalog changes; an output whose host
   --  preference changed is re-laid out: release every output, ask Display
   --  for the mode (Set_Mode), reopen, carry the scale over. The preference
   --  last acted on is remembered, so a mode the backend could only
   --  approximate (OM.Fit) is not requested again and again.
   package OM renames CuBit.Output_Modes;
   use type OM.Mode, OM.Mode_Count, OM.Rate_Choice, Desktop_Mode_Trial.Phase, Desktop_Mode_Trial.Time,
     Desktop_Settings.Monitor_Mode_List, Desktop_Settings.Mode_Status;
   MODE_CALL_DEADLINE_MS : constant := 15_000;
   outputRevisionSeen : OM.Revision := 1;
   outputWatchNotif : CuBit.Handles.Notifications.Waitable :=
     CuBit.Handles.Notifications.No_Waitable;
   outputWatchArmed : Boolean := False;
   --  The first pass runs at startup: an Intel output's best admitted mode
   --  is in Display's catalog from discovery, before this watch exists, so
   --  no change would ever announce it.
   outputChangeNoticed : Boolean := True;
   firstOutputPass : Boolean := True;
   type Wanted_Mode is record
      Pending : Boolean := False;
      Mode : OM.Mode_Request;
   end record;
   wantedModes : array (Output_Index) of Wanted_Mode;
   --  Settings > Monitor (DISP-016): a chosen mode on its way to the
   --  primary output (Switching: asked for, the outputs reopening), then on
   --  trial until the user keeps it or the question times out
   --  (Desktop_Mode_Trial). Revert_Switch: going back, no question.
   type Switch_Kind is (No_Switch, Trial_Switch, Revert_Switch);
   type Mode_Switch is record
      Kind : Switch_Kind := No_Switch;
      Output : Output_Index := 0;
      Previous, Trial : OM.Mode_Request;
      Auto : Boolean := False;
      Accepted : Boolean := False;
   end record;
   modeSwitch : Mode_Switch;
   modeTrial : Desktop_Mode_Trial.State;
   --  The countdown Settings shows (redrawn when it changes).
   trialSecondsShown : Natural := 0;
   --  The Monitor page needs re-reading once the outputs reopen.
   monitorRefreshPending : Boolean := False;
   --  DISP-009: Display's catalog changed (a monitor attached or removed):
   --  an open Monitor page re-reads its attached-monitor lines.
   catalogRefreshPending : Boolean := False;
   actedPreference : array (Output_Index) of OM.Mode;
   modeChangePending : Boolean := False;
   --  False once Display (or its GPU) answered that it has no mode watch.
   outputWatchUsable : Boolean := True;
   -- Bounded process-lifetime diagnostics, independent of output reconfiguration.
   type GPU_Progress is record
      Completed, Published : Boolean := False;
      Submitted : BP.Ticket := BP.None;
   end record;
   gpuProgress : array (Output_Index) of GPU_Progress;
   Renderer_Recovery : Boolean := False;
   Renderer_Recovery_Key : Compositor_Backend_Selection.Recovery_Key;
   -- GPU stall judgement by time and progress, never by frame counts: the
   -- renderer is stalled only when no GPU frame has completed and no upload
   -- has been accepted for this long while repaints keep being retried.
   -- Cold uploads (serialized, one writer) are progress, not a stall.
   GPU_Stall_Deadline_Ms : constant := 2_000;
   gpuStallWatch : Compositor_Stall_Watch.State;
   gpuStallCause : Desktop_Compositor.Retry_Cause := Desktop_Compositor.No_Retry;
   -- Evidence for the stats line: retried captures by cause this period and
   -- the backing allocation/free counters at the last report.
   type Retry_Counts is array (Desktop_Compositor.Retry_Cause) of Unsigned_64;
   statsRetries : Retry_Counts := [others => 0];
   type Backing_Counts is array (Vulkan_Submission.Source_Class, Boolean) of Unsigned_64;
   reportedBackings : Backing_Counts := [others => [others => 0]];
   reportedPlaceholders : Natural := 0;
   package Output_Retirement is new Compositor_Output_Retirement
     (Positive (BP.Live_Slot'Last));
   use type Output_Retirement.Phase, Output_Retirement.Grant_Phase;
   outputRetirement : array (Output_Index) of Output_Retirement.State;
   package LR renames Compositor_Lease_Request;
   use type LR.Phase;
   outputLeaseRequests : array (Output_Index) of LR.State;
   primaryOutput : Output_Index := 0;
   -- Scene layout stays logical. Only this synchronous drawing scope selects
   -- a physical output; it never changes input/window coordinates.
   nativeOutputPass : Boolean := False;
   activeOutput : Output_Index := 0;
   outputDamage : DG.Physical_Rectangle := (others => 0);
   function nativeScene return Boolean is (Desktop_Compositor.Selected);
   procedure renderOutput (Output : Output_Index; Area : Rect; With_Cursor : Boolean := True);
   procedure previewHardwareCursor;
   procedure renderOutputBanded (Output : Output_Index; Area : Rect);
   --  The frame's area, which the backdrop covers (per-path attribution).
   backdropPixels : Unsigned_64 := 0;
   --  The lent buffers' memory type was logged (once).
   lentMappingReported : Boolean := False;
   procedure Paint_Diagnostic (Output : Output_Index);
   function physicalClip (Area : Rect) return DG.Physical_Rectangle is
     (Compositor_Text.Clip
       (presentations (activeOutput).Geometry,
        (DG.Logical_Coordinate (Area.x), DG.Logical_Coordinate (Area.y),
         DG.Logical_Coordinate (Area.x + Area.w),
         DG.Logical_Coordinate (Area.y + Area.h)), outputDamage));

   desktopLayout : DL.Layout;
   --  Desktop preference, not a property of the display/GPU service. Config
   --  publication and named-monitor matching will replace this initial value.
   preferredPrimary : DL.Named_Display_ID := 1;

   function logicalBounds (Geometry : DG.Output) return Rect is
      B : constant DG.Logical_Rectangle := DG.Bounds (Geometry);
   begin
      return (Natural (B.Left), Natural (B.Top),
              Natural (B.Right - B.Left), Natural (B.Bottom - B.Top));
   end logicalBounds;

   function primaryBounds return Rect is
     (if presentations (primaryOutput).Enabled then
        logicalBounds (presentations (primaryOutput).Geometry)
      else (0, 0, fbWidth, fbHeight));

   --  Damage clipping for compositor redraws. A full scene redraw with a clip
   --  rectangle lets existing drawing code repaint correct background/window
   --  ordering while touching only the region that changed.
   clipEnabled : Boolean := False;
   clipRect    : Rect;
   framePending : Boolean := False;
   --  The scene damage of the next frame, as separate boxes (logical
   --  pixels): an animating window and a caret stay apart (LAT-002); only
   --  past Compositor_Damage.Capacity, the named ceiling, do they fall back
   --  to their envelope. frameDamage is their bounding rectangle.
   frameRegions : Compositor_Damage.State;
   function boxOf (r : Rect) return Compositor_Damage.Box is
     ((r.x, r.y, r.x + r.w, r.y + r.h));
   function rectOf (b : Compositor_Damage.Box) return Rect is
     ((b.Left, b.Top, b.Right - b.Left, b.Bottom - b.Top));
   function frameDamage return Rect is
     (if Compositor_Damage.Count (frameRegions) = 0 then (others => 0)
      else rectOf (Compositor_Damage.Bounds (frameRegions)));
   procedure addRegion (Regions : in out Compositor_Damage.State; r : Rect) is
   begin
      if r.w > 0 and then r.h > 0 then
         Compositor_Damage.Add (Regions, boxOf (r));
      end if;
   end addRegion;
   --  Coalesce pointer motion during each bounded event-loop pass. Painting
   --  happens after input dispatch, with no timer delay and no per-report
   --  display IPC. Output retirement still governs transfer-buffer writes.
   cursorPresentPending : Boolean := False;


   function memcpy
      (dest : System.Address;
       src  : System.Address;
       len  : Storage_Count)
      return System.Address with
      Import => True,
      Convention => C,
      External_Name => "memcpy";

   type App_Kind is (APP_CLIENT, APP_DOOM, APP_SETTINGS);
   for App_Kind use
     (APP_CLIENT => 0, APP_DOOM => 1, APP_SETTINGS => 2);
   for App_Kind'Size use 8;

   type Pointer_Cursor_Style is
     (POINTER_DEFAULT, POINTER_TEXT, POINTER_RESIZE_HORIZONTAL,
      POINTER_RESIZE_VERTICAL, POINTER_RESIZE_DIAGONAL);
   for Pointer_Cursor_Style use
     (POINTER_DEFAULT => 0, POINTER_TEXT => 1,
      POINTER_RESIZE_HORIZONTAL => 2, POINTER_RESIZE_VERTICAL => 3,
      POINTER_RESIZE_DIAGONAL => 4);
   for Pointer_Cursor_Style'Size use 8;

   --  The surface table starts at INITIAL_SURFACES and doubles whenever a
   --  new surface finds it full (growSurfaceTables), with memory from
   --  CuAlloc; the protocol's surface capacity type is the only bound.
   MAX_SURFACES : constant := Desktop_Surface_Limits.Maximum_Surfaces;
   pragma Compile_Time_Error
     (MAX_SURFACES /= Natural (DP.Surface_Capacity'Last), "the surface table's bound is the protocol's");
   INITIAL_SURFACES : constant := 8;
   --  Source loans per surface: its publication slots and one replacement
   --  acquisition. The loan table grows with the surface table.
   --  A window's frame buffers stay mapped across frames: a retired
   --  publication's acquisition is parked for the same buffer's next stage
   --  instead of being returned and acquired again (two system calls a
   --  frame). At most this many per window; the client double-buffers.
   PARKED_LOANS_PER_SURFACE : constant := 3;
   LOANS_PER_SURFACE : constant := Surface_Policy.Slot'Last + 1 + PARKED_LOANS_PER_SURFACE;
   package Source_Loans renames Compositor_Source_Loans;
   package MO renames CuBit.Handles.Memory_Objects;
   use type Source_Loans.Phase;
   use type Source_Loans.Ticket;
   type Source_Loan is record
      Mem : MO.Memory := MO.No_Memory;
      Address : System.Address := System.Null_Address;
   end record;
   type Source_Loan_Table is array (Source_Loans.Slot range <>) of Source_Loan;
   type Loan_Store (Capacity : Source_Loans.Slot) is record
      Policy : Source_Loans.State (Capacity);
      Loans  : Source_Loan_Table (1 .. Capacity);
   end record;
   package Loan_Heap is new Desktop_Heap_Objects (Loan_Store);
   loans : Loan_Heap.Reference;
   use type Surface_Policy.Phase;
   type Publication_Buffer is record
      Acquired : Boolean := False;
      Loan : Source_Loans.Ticket := Source_Loans.No_Ticket;
      Buffer_Id : Unsigned_64 := 0;
      Address : System.Address := System.Null_Address;
      Configuration : Publication.Configuration;
      Retired : Publication.Receipt;
   end record;
   type Publication_Buffers is array (Surface_Policy.Slot) of Publication_Buffer;
   --  A parked mapping: still mapped read-only, renderer references gone.
   type Parked_Loan is record
      Used : Boolean := False;
      Loan : Source_Loans.Ticket := Source_Loans.No_Ticket;
      Buffer_Id : Unsigned_64 := 0;
      Address : System.Address := System.Null_Address;
      Bytes : Unsigned_64 := 0;
   end record;
   type Parked_Loans is array (1 .. PARKED_LOANS_PER_SURFACE) of Parked_Loan;

   package Window_Chrome renames CuBit.UI.Window_Chrome;

   type Surface is record
      used        : Boolean := False;
      owner       : Process_ID := No_Process;
      ownerDomain : Domain_Identities.Domain_Identity := Domain_Identities.System_Domain;
      id          : Unsigned_64 := 0;
      x         : Natural := 0;
      y         : Natural := 0;
      w         : Natural := 0;
      h         : Natural := 0;
      flags     : Unsigned_64 := 0;
      serial    : Unsigned_64 := 0;
      dirty     : Boolean := True;
      minimized : Boolean := False;
      appKind   : App_Kind := APP_CLIENT;
      maximized : Boolean := False;
      restoreX  : Natural := 0;
      restoreY  : Natural := 0;
      restoreW  : Natural := 0;
      restoreH  : Natural := 0;
      minW      : Natural := 120;
      minH      : Natural := 80;
      maxW      : Natural := 0;
      maxH      : Natural := 0;
      windowFlags : Unsigned_64 := WINDOW_FLAGS_DEFAULT;
      titleLen   : Natural range 0 .. DP.Maximum_Window_Title := 0;
      titleBytes : String (1 .. DP.Maximum_Window_Title) := [others => ' '];
      -- Configuration is independent of the currently visible source. Merely
      -- querying it never attaches or withdraws a buffer.
      publicationMode : Boolean := False;
      publicationInputAfter : Unsigned_64 := 0;
      publicationBuffers : Publication_Buffers;
      parkedLoans : Parked_Loans;
      --  The window publishes through its surface ring (cooperative seal):
      --  only then may a retired buffer's mapping be parked. A synchronous
      --  publisher's buffer is writable only once Desktop has let go of it.
      ringFrames : Boolean := False;
      publicationPolicy : Surface_Policy.State;
      publicationConfiguration : Publication.Configuration_Result;
      bufferAttached : Boolean := False;
      bufferLoan : Source_Loans.Ticket := Source_Loans.No_Ticket;
      bufferId       : Unsigned_64 := 0;
      bufferAddr     : System.Address := System.Null_Address;
      bufferLogicalW : Natural := 0;
      bufferLogicalH : Natural := 0;
      bufferW        : Natural := 0;
      bufferH        : Natural := 0;
      bufferPitch    : Natural := 0;
      bufferFormat   : Unsigned_64 := 0;
      -- Version of the pixels behind bufferAddr; the surface id is the
      -- renderer's persistent source key. Bumped with every content change
      -- together with Note_Source_Change.
      contentVersion : Compositor_Source_Content.Content_Version :=
        Compositor_Source_Content.No_Version;
      pointerCursor  : Pointer_Cursor_Style := POINTER_DEFAULT;
      -- The app's identity colour (its launcher entry's, else the theme
      -- accent) and the stripe colours precomputed from it (refreshStripe).
      appColor : Desktop_Launch.App_Color := Desktop_Launch.Theme_Accent;
      stripe   : Window_Chrome.Window_Colors;
      --  The Deskbar (Desktop_Task_Groups): the app this window belongs to
      --  (its launcher entry, else its own process), the entry's icon and
      --  label, and when the window opened (buttons stand in that order).
      appKey   : Desktop_Task_Groups.Group_Key := 0;
      appIcon  : Desktop_Icons.Icon_ID := Desktop_Icons.Start;
      appLabel : String (1 .. Desktop_Launch.Maximum_Label) := [others => ' '];
      appLabelLength : Natural range 0 .. Desktop_Launch.Maximum_Label := 0;
      --  UI-061: where appLabel came from (the manifest's declared name,
      --  signed with the executable, once procmgr has answered; until then
      --  the launcher entry's label), and the owner's manifest identity.
      --  Nothing the window sends changes either: its title is separate.
      nameSource : Desktop_Task_Card.Name_Source := Desktop_Task_Card.Unknown;
      appIdentity : String (1 .. CuBit.App_Names.Maximum_Identity_Bytes) := [others => ' '];
      appIdentityLength : Natural range 0 .. CuBit.App_Names.Maximum_Identity_Bytes := 0;
      --  procmgr is still to be asked who the owner is.
      describeWanted : Boolean := False;
      --  procmgr answered (or could not be asked).
      described : Boolean := False;
      taskOrder : Unsigned_64 := 0;
      --  The task button's label width in the taskbar's font, measured
      --  once whenever the app's name changes (not per frame).
      labelsMeasured : Boolean := False;
      appLabelWidth : Natural := 0;
   end record;

   package Focus_Policy renames Compositor_Focus;
   subtype SurfaceIndex is Natural range 0 .. MAX_SURFACES - 1;
   type SurfaceTable is array (SurfaceIndex range <>) of Surface;

   nextSurfaceId : Unsigned_64 := 1;
   focusSurface  : Unsigned_64 := 0;
   internalShellSurface : Unsigned_64 := 0;
   inputOwned : Boolean := False;

   package IQ renames Compositor_Input_Queue;
   subtype PendingInput is IQ.Event;
   subtype PendingInputQueue is IQ.Queue;


   type InputSnapshot is record
      pointerPosition : Unsigned_64 := 0;
      buttons         : Unsigned_64 := 0;
      modifiers       : Unsigned_64 := 0;
      generation      : Unsigned_64 := 0;
   end record;

   --  A client blocks in OP_INPUT_WAIT while desktop retains its saved
   --  one-use reply. One per surface makes waiter ownership explicit and
   --  prevents one client from consuming another client's wake.
   type InputWaiter is record
      active      : Boolean := False;
      owner       : Process_ID := No_Process;
      target      : Unsigned_64 := 0;
      afterSerial : Unsigned_64 := 0;
      deadline    : Unsigned_64 := 0;
      saved       : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   end record;

   --  Input channels are keyed by stable surface ID, not z-order table index.
   --  Raising a window reorders Surface records; it must not move a pending
   --  reply capability or accidentally attach queued input to another window.
   type SurfaceInputChannel is record
      target   : Unsigned_64 := 0;
      nextSerial : Unsigned_64 := 1;
      -- Any possibly exposed event is immutable until acknowledged or resynced.
      exposedThrough : Unsigned_64 := 0;
      pendingClose : Unsigned_64 := 0;
      events   : PendingInputQueue := [others => (others => <>)];
      snapshot : InputSnapshot;
      waiter   : InputWaiter;
   end record;
   type SurfaceInputChannelTable is
     array (SurfaceIndex range <>) of SurfaceInputChannel;

   --  What the task buttons look like (Desktop_Task_Groups), by place
   --  (from 0): a frame repaints only the buttons that changed since the
   --  last one (opened, closed, regrouped, focused, minimized, moved).
   type Task_Look is record
      Box       : Rect := (others => 0);
      Key       : Desktop_Task_Groups.Group_Key := 0;
      First     : Unsigned_64 := 0;
      Members   : Desktop_Task_Groups.Window_Count := 0;
      Active    : Boolean := False;
      Minimized : Boolean := False;
   end record;
   type Task_Looks is array (Natural range <>) of Task_Look;

   --  The surface table (back to front), each surface's input channel and
   --  the task buttons drawn last, all one size (Last + 1 entries).
   type Surface_Store (Last : SurfaceIndex) is record
      Surfaces : SurfaceTable (0 .. Last);
      Channels : SurfaceInputChannelTable (0 .. Last);
      Tasks    : Task_Looks (0 .. Last);
   end record;
   package Store_Heap is new Desktop_Heap_Objects (Surface_Store);
   use type Store_Heap.Reference;
   store : Store_Heap.Reference;
   function surfaceLast return SurfaceIndex is (store.Last);

   -- These states survive channel clearing and surface destruction. Each
   -- maintenance turn retries one exact retained acquisition at most once.
   package Input_Transfers is new Compositor_Input_Delivery_Pool
     (Desktop_Input_Transfer.Engine);
   package Transfer_Heap is new Desktop_Heap_Objects (Input_Transfers.State);
   inputTransfers : Transfer_Heap.Reference;

   --  Make the surface table Count surfaces large, with the tables sized by
   --  it (input channels, task buttons, source loans, input transfers),
   --  keeping every entry where it is. All or nothing: Grown is False when
   --  the heap cannot hold the larger tables, and nothing changes.
   procedure resizeSurfaceTables (Count : Positive; Grown : out Boolean)
     with Pre => Count <= MAX_SURFACES and then (store = null or else Count > store.Last + 1);
   procedure resizeSurfaceTables (Count : Positive; Grown : out Boolean) is
      subtype New_Store is Surface_Store (Count - 1);
      subtype New_Loans is Loan_Store (Count * LOANS_PER_SURFACE);
      subtype New_Transfers is Input_Transfers.State (Count);
      storeAt : constant System.Address :=
        Store_Heap.Allocate (New_Store'Max_Size_In_Storage_Elements);
      loansAt : constant System.Address :=
        (if storeAt = System.Null_Address then System.Null_Address
         else Loan_Heap.Allocate (New_Loans'Max_Size_In_Storage_Elements));
      transfersAt : constant System.Address :=
        (if loansAt = System.Null_Address then System.Null_Address
         else Transfer_Heap.Allocate (New_Transfers'Max_Size_In_Storage_Elements));
   begin
      Grown := False;
      if transfersAt = System.Null_Address then
         Loan_Heap.Free (loansAt);
         Store_Heap.Free (storeAt);
         return;
      end if;
      declare
         --  Declared without Import: every entry starts empty.
         pragma Warnings (Off, "*may modify overlaid storage*");
         pragma Warnings (Off, "*to suppress initialization*");
         newStore : New_Store with Address => storeAt;
         newLoans : New_Loans with Address => loansAt;
         newTransfers : New_Transfers with Address => transfersAt;
         pragma Warnings (On, "*to suppress initialization*");
         pragma Warnings (On, "*may modify overlaid storage*");
      begin
         if store /= null then
            newStore.Surfaces (store.Surfaces'Range) := store.Surfaces;
            newStore.Channels (store.Channels'Range) := store.Channels;
            newStore.Tasks (store.Tasks'Range) := store.Tasks;
            Source_Loans.Grow (loans.Policy, newLoans.Policy);
            newLoans.Loans (loans.Loans'Range) := loans.Loans;
            Input_Transfers.Grow (inputTransfers.all, newTransfers);
         end if;
      end;
      Store_Heap.Free (store);
      Loan_Heap.Free (loans);
      Transfer_Heap.Free (inputTransfers);
      store := Store_Heap.To_Reference (storeAt);
      loans := Loan_Heap.To_Reference (loansAt);
      inputTransfers := Transfer_Heap.To_Reference (transfersAt);
      Grown := True;
   end resizeSurfaceTables;

   --  A free slot for a new surface, growing the table (doubling) when every
   --  slot is used. Slot is -1 when the table cannot grow: it is at the
   --  protocol's bound, or the heap is out of memory.
   procedure freeSurfaceSlot (Slot : out Integer) is
      Grown : Boolean;
      Used : constant Positive := store.Last + 1;
   begin
      for I in store.Surfaces'Range loop
         if not store.Surfaces (I).used then
            Slot := I;
            return;
         end if;
      end loop;
      Slot := -1;
      if Used < MAX_SURFACES then
         resizeSurfaceTables (Natural'Min (2 * Used, MAX_SURFACES), Grown);
         if Grown then
            Slot := Used;
            debugPrint ("desktop: surface table grown to" & Natural'Image (store.Last + 1) & LF);
         end if;
      end if;
   end freeSurfaceSlot;
   inputQueueOverflows : Unsigned_64 := 0;

   cursorX : Natural := 80;
   cursorY : Natural := 80;
   cursorStyle : Pointer_Cursor_Style := POINTER_DEFAULT;
   lastButtons : Unsigned_64 := 0;

   MAX_INPUT_SOURCES : constant Natural := 8;
   subtype InputSourceIndex is Natural range 0 .. MAX_INPUT_SOURCES - 1;
   type InputSourceState is record
      used       : Boolean := False;
      identity   : Unsigned_64 := 0;  --  the publisher, as the kernel names it
      device     : CuBit.Input.Device_Class := CuBit.Input.KEYBOARD;
      generation : CuBit.Input.Source_Generation := 0;
      sequence   : CuBit.Input.Source_Sequence := 0;
      buttons    : Unsigned_64 := 0;
   end record;
   type InputSourceTable is array (InputSourceIndex) of InputSourceState;
   inputSources : InputSourceTable := [others => (others => <>)];

   pointerSurfaceId : Unsigned_64 := 0;
   launchMenuOpen   : Boolean := False;
   --  Right-click "Open in Zone" popup attached to an Apps submenu entry.
   launchZoneOpen    : Boolean := False;
   launchZoneEntry   : Natural := 0;
   launchZoneSubItem : Natural := 0;
   launchZoneHover   : Natural := 0;
   masterAudio : CuBit.Audio_Control.State;
   --  The Battery item (PWR-004): power.svc's summary while it answers.
   powerSummary : CuBit.Power_Sources.Summary;
   powerHave : Boolean := False;
   --  The integrated Deskbar (docs/development-backlog.md UI-027): the
   --  panel above the status button, the notification centre, one app's
   --  window list, and keyboard focus on the taskbar.
   package DN renames Desktop_Notifications;
   package TG renames Desktop_Task_Groups;
   package DBL renames Desktop_Deskbar_Layout;
   package DBS renames Desktop_Deskbar_Style;
   package DSI renames Desktop_Status_Items;
   package DT renames Desktop_Tooltips;
   package TTP renames Client_Tooltip_Policy;
   use type DT.Target_Kind;
   use type DN.Serial, DN.Count, DN.Urgency, TG.Group_Count, TG.Window_Count, TG.Group_Key;
   notifications : DN.History;
   deskbarPanelOpen : Boolean := False;
   --  A press on the status button, panel, window list or toast keeps its
   --  release; a press on the volume slider drags it.
   deskbarPointerCapture : Boolean := False;
   --  The app whose window list is open (by app, so restacking keeps it)
   --  and its selected row.
   groupListOpen : Boolean := False;
   groupListKey : TG.Group_Key := 0;
   groupListRow : TG.Window_Count := 0;
   --  Keyboard focus on the taskbar (Super+T): Apps, a task button (by
   --  place) or the status button.
   type Deskbar_Focus is (No_Focus, Apps_Focus, Task_Focus, Status_Focus);
   deskbarFocus : Deskbar_Focus := No_Focus;
   deskbarFocusTask : TG.Group_Count := 0;
   --  The panel's Network section and the status area's network and load
   --  items (UI-027): the last reports from netmgr and wifi.svc (taken as
   --  completions, Desktop_Network_Refresh), the Wi-Fi list, a join under
   --  way, the passphrase field (Desktop's own, never logged or shown) and
   --  the addressing editor.
   package DNM renames Desktop_Network_Model;
   package DNR renames Desktop_Network_Rows;
   package DAE renames Desktop_Address_Editor;
   package DNA renames Desktop_Net_Address;
   package SP renames Desktop_Status_Panel;
   package NG renames Desktop_Network_Glyphs;
   package DLB renames Desktop_Load_Bars;
   package NRF renames Desktop_Network_Refresh;
   package NMR renames CuBit.Net_Manager_Report;
   use type DNM.Phase, DNM.Request, DNA.Problem, CuBit.Wifi_Control.State, NRF.Wifi_Command,
     CuBit.Net_Link.Link_Kind, CuBit.Net_Link.Link_Condition, CuBit.Net_Link.Interface_Name, DNM.Failure;
   wifiReport : CuBit.Wifi_Report.Report;
   wifiHave : Boolean := False;
   netReport : NMR.Report;
   netHave : Boolean := False;
   wifiNetworks : DNM.Network_List;
   wifiNetworkCount : DNM.Network_Count := 0;
   wifiJoin : DNM.Join_State;
   --  A join step waiting for wifi.svc's command flight, and a Forget.
   joinPending : DNM.Request := DNM.Nothing;
   forgetPending : Boolean := False;
   forgetName : CuBit.Wifi_Control.SSID;
   addressEditor : DAE.Editor;
   memoryUsed : DLB.Percent := 0;
   memoryKnown : Boolean := False;
   cpuPowerInfo : Desktop_Settings.Power_Info;
   cpuPowerNextRefreshMs : Unsigned_64 := 0;
   CPU_Power_Idle_Refresh_Ms : constant := 5_000;
   --  The CPU bars (CuBit.CPU_Times): the last reading, and busy over all
   --  CPUs and per CPU since the one before.
   package CL renames CuBit.CPU_Load;
   cpuReading : CL.Snapshot;
   cpuAll : CL.Load;
   cpuLoads : SP.CPU_Loads := [others => CL.Unknown];
   cpuCount : Natural range 0 .. CL.CTP.Maximum_Processors := 0;
   --  When the load bars are read next, when the open panel asks wifi.svc
   --  to look at the scan again, and the earliest of those and a join's
   --  address wait (the event loop's wake-up).
   loadDueMs : Unsigned_64 := 0;
   scanDueMs : Unsigned_64 := 0;
   trayDueMs : Unsigned_64 := 0;
   --  How often the open panel refreshes the scan list: wifi.svc has no
   --  scan doorbell from the driver, so only an open list asks.
   Scan_Refresh_Ms : constant := 3_000;
   --  The network items' presence last logged (one line per change).
   type Presence_Note is (Not_Logged, Hidden_No_Service, Hidden_No_Adapter, Shown);
   wiredNoted, wifiNoted : Presence_Note := Not_Logged;
   --  The panel drawn last (its height follows the history), for damage.
   panelShown : Rect := (others => 0);
   --  The panel as the toolkit drew it (Desktop_Status_Panel), presented
   --  as a retained layer through the client-surface path: its own source
   --  key (a new one whenever the buffer moves or resizes) and version.
   --  It is drawn again only when what it shows changed.
   Panel_Source_Base : constant Unsigned_64 := 16#5354_4154_5553_0000#;   --  "STATUS"
   panelSurface : Surface;
   panelSourceSerial : Unsigned_64 := 0;
   panelDirty : Boolean := True;
   --  The panel's place was logged since it last opened (renderPanel).
   panelPlaceLogged : Boolean := True;
   --  Every window gets the next opening order.
   nextTaskOrder : Unsigned_64 := 1;
   --  The date and minute under the panel's clock, from the clock service.
   clockDateKnown : Boolean := False;
   clockDate : CuBit.Clocks.Snapshot;
   --  The volume keys and panel slider move in these steps.
   Volume_Step : constant := 5;
   --  Clipboard manager popup (docs/clipboard.md), toggled by Super+V.
   clipboardMenuOpen : Boolean := False;
   --  The surface the last routed key press went to (queueKey).
   keysRoutedTo : Unsigned_64 := 0;
   clipboardMenu : Clipboard_Menu.Menu_State;
   --  Super is a modifier: the Apps menu opens when Super is released
   --  without having been part of a chord such as Super+V.
   desktopSuperDown : Boolean := False;
   desktopSuperChord : Boolean := False;
   clockText : String (1 .. 5) := "--:--";
   --  The clock service's last reported quality, logged when it changes
   --  (why the Deskbar shows "--:--" is then in the boot log).
   clockQualityLogged : Boolean := False;
   clockQuality : CuBit.Clocks.Time_Quality := CuBit.Clocks.Unknown_Time;
   statusDueMs : Unsigned_64 := 0;
   --  Status area clock and volume refresh period (and the latest next read).
   Status_Interval_Ms : constant := 10_000;
   desktopExtendedPrefix : Boolean := False;
   desktopShiftDown : Boolean := False;
   desktopCtrlDown  : Boolean := False;
   desktopAltDown   : Boolean := False;
   desktopCapsLockOn : Boolean := False;
   desktopNumLockOn : Boolean := False;
   desktopScrollLockOn : Boolean := False;
   --  Keyboard auto-repeat (Key_Repeat): Desktop synthesizes repeats for
   --  every keyboard and application, and drops the devices' own.
   package KR renames Key_Repeat;
   use type KR.Destination, KR.Press_Outcome;
   keyRepeat : KR.State;
   keyRepeatKey : CuBit.Keys.Key := CuBit.Keys.Unknown;
   keyRepeatChar : Character := Character'Val (0);
   keyRepeatSettings : KR.Settings := KR.DEFAULT_SETTINGS;
   --  Settings > Input: live pointer sensitivity (%), scroll direction,
   --  two-finger touchpad scrolling, and keyboard repeat mirror.
   --  POINTER_FLAG_TOUCHPAD matches Pointer_Pending.Flag_Touchpad (bit 1 of
   --  the relative-pointer Device_Flags byte at bits 40..47).
   POINTER_FLAG_TOUCHPAD : constant Unsigned_64 := 2;
   inputPrefs : Desktop_Settings.Input_Preferences := (others => <>);
   mouseRemX, mouseRemY : Integer := 0;
   touchpadRemX, touchpadRemY : Integer := 0;

   function Scale_Pointer_Axis
     (Delta_In : Integer; Percent : Natural; Rem_Carry : in out Integer) return Integer
   is
      Total  : Integer;
      Out_Px : Integer;
   begin
      if Percent = 100 then
         Rem_Carry := 0;
         return Delta_In;
      end if;
      Total := Delta_In * Percent + Rem_Carry;
      Out_Px := Total / 100;
      Rem_Carry := Total rem 100;
      return Out_Px;
   end Scale_Pointer_Axis;
   package DKP renames Desktop_Key_Policy;
   use type DKP.Attention_Action;
   keyPolicy : DKP.State := DKP.Empty_State;
   --  desktop.display.scale (Load_Display_Scale): Auto until the user picks
   --  a scale in Settings > Displays.
   displayScale : Desktop_Display_Scale_Settings.Preference := Desktop_Display_Scale_Settings.Default;

   type ScanTable is array (Unsigned_8 range 0 .. 16#39#) of Unsigned_8;
   scancodeNormal : constant ScanTable :=
     [16#02# => Character'Pos ('1'),
      16#03# => Character'Pos ('2'),
      16#04# => Character'Pos ('3'),
      16#05# => Character'Pos ('4'),
      16#06# => Character'Pos ('5'),
      16#07# => Character'Pos ('6'),
      16#08# => Character'Pos ('7'),
      16#09# => Character'Pos ('8'),
      16#0A# => Character'Pos ('9'),
      16#0B# => Character'Pos ('0'),
      16#0C# => Character'Pos ('-'),
      16#0D# => Character'Pos ('='),
      16#0E# => 8,
      16#10# => Character'Pos ('q'),
      16#11# => Character'Pos ('w'),
      16#12# => Character'Pos ('e'),
      16#13# => Character'Pos ('r'),
      16#14# => Character'Pos ('t'),
      16#15# => Character'Pos ('y'),
      16#16# => Character'Pos ('u'),
      16#17# => Character'Pos ('i'),
      16#18# => Character'Pos ('o'),
      16#19# => Character'Pos ('p'),
      16#1A# => Character'Pos ('['),
      16#1B# => Character'Pos (']'),
      16#1C# => 10,
      16#1E# => Character'Pos ('a'),
      16#1F# => Character'Pos ('s'),
      16#20# => Character'Pos ('d'),
      16#21# => Character'Pos ('f'),
      16#22# => Character'Pos ('g'),
      16#23# => Character'Pos ('h'),
      16#24# => Character'Pos ('j'),
      16#25# => Character'Pos ('k'),
      16#26# => Character'Pos ('l'),
      16#27# => Character'Pos (';'),
      16#28# => Character'Pos ('''),
      16#29# => Character'Pos ('`'),
      16#2B# => Character'Pos ('\'),
      16#2C# => Character'Pos ('z'),
      16#2D# => Character'Pos ('x'),
      16#2E# => Character'Pos ('c'),
      16#2F# => Character'Pos ('v'),
      16#30# => Character'Pos ('b'),
      16#31# => Character'Pos ('n'),
      16#32# => Character'Pos ('m'),
      16#33# => Character'Pos (','),
      16#34# => Character'Pos ('.'),
      16#35# => Character'Pos ('/'),
      16#39# => Character'Pos (' '),
      others => 0];

   scancodeShifted : constant ScanTable :=
     [16#02# => Character'Pos ('!'),
      16#03# => Character'Pos ('@'),
      16#04# => Character'Pos ('#'),
      16#05# => Character'Pos ('$'),
      16#06# => Character'Pos ('%'),
      16#07# => Character'Pos ('^'),
      16#08# => Character'Pos ('&'),
      16#09# => Character'Pos ('*'),
      16#0A# => Character'Pos ('('),
      16#0B# => Character'Pos (')'),
      16#0C# => Character'Pos ('_'),
      16#0D# => Character'Pos ('+'),
      16#0E# => 8,
      16#10# => Character'Pos ('Q'),
      16#11# => Character'Pos ('W'),
      16#12# => Character'Pos ('E'),
      16#13# => Character'Pos ('R'),
      16#14# => Character'Pos ('T'),
      16#15# => Character'Pos ('Y'),
      16#16# => Character'Pos ('U'),
      16#17# => Character'Pos ('I'),
      16#18# => Character'Pos ('O'),
      16#19# => Character'Pos ('P'),
      16#1A# => Character'Pos ('{'),
      16#1B# => Character'Pos ('}'),
      16#1C# => 10,
      16#1E# => Character'Pos ('A'),
      16#1F# => Character'Pos ('S'),
      16#20# => Character'Pos ('D'),
      16#21# => Character'Pos ('F'),
      16#22# => Character'Pos ('G'),
      16#23# => Character'Pos ('H'),
      16#24# => Character'Pos ('J'),
      16#25# => Character'Pos ('K'),
      16#26# => Character'Pos ('L'),
      16#27# => Character'Pos (':'),
      16#28# => Character'Pos ('"'),
      16#29# => Character'Pos ('~'),
      16#2B# => Character'Pos ('|'),
      16#2C# => Character'Pos ('Z'),
      16#2D# => Character'Pos ('X'),
      16#2E# => Character'Pos ('C'),
      16#2F# => Character'Pos ('V'),
      16#30# => Character'Pos ('B'),
      16#31# => Character'Pos ('N'),
      16#32# => Character'Pos ('M'),
      16#33# => Character'Pos ('<'),
      16#34# => Character'Pos ('>'),
      16#35# => Character'Pos ('?'),
      16#39# => Character'Pos (' '),
      others => 0];

   --  The Apps menu: entries from Config (desktop.launch.*; Desktop_Launch),
   --  then Power, which is always last.
   launchMenu : Desktop_Launch.Menu := Desktop_Launch.Defaults;
   LAUNCH_NONE  : constant := 0;
   LAUNCH_POWER : constant := Desktop_Launch.Maximum_Entries + 1;
   subtype Launch_Action is Natural range LAUNCH_NONE .. LAUNCH_POWER;

   type Launch_PID_Array is array (1 .. Desktop_Launch.Maximum_Entries) of Process_ID;
   launchPids : Launch_PID_Array :=
     [others => No_Process];

   --  The menu's two levels (UI-013): category rows, then Power; a
   --  category's submenu lists its entries (Desktop_Launch_Menus).
   launchMenuState : Desktop_Launch_Menus.Menu_State;
   package LM renames Desktop_Launch_Menus;
   use type Desktop_Shutdown.Phase;
   function launchRows return Natural is (LM.Rows (launchMenu));
   --  The power rows under the separator: Restart... (disabled until there
   --  is a platform reset path) and Shut Down... (PWR-003).
   function launchRestartRow return Natural is (LM.Restart_Row (launchMenu));
   function launchShutDownRow return Natural is (LM.Shut_Down_Row (launchMenu));

   type Pointer_Action is
     (DRAG_NONE, DRAG_MOVE, DRAG_RESIZE_E, DRAG_RESIZE_S, DRAG_RESIZE_SE,
      HIT_MINIMIZE, HIT_CLOSE, HIT_MAXIMIZE, HIT_DOMAIN_PILL);
   for Pointer_Action use
     (DRAG_NONE => 0, DRAG_MOVE => 1, DRAG_RESIZE_E => 2,
      DRAG_RESIZE_S => 3, DRAG_RESIZE_SE => 4, HIT_MINIMIZE => 5,
      HIT_CLOSE => 6, HIT_MAXIMIZE => 7, HIT_DOMAIN_PILL => 8);
   for Pointer_Action'Size use 8;
   dragMode         : Pointer_Action := DRAG_NONE;
   titleClicks : CuBit.Click_Sequences.State;
   titleClockFromSource : Boolean := False;
   dragSurfaceId    : Unsigned_64 := 0;
   dragOffsetX      : Natural := 0;
   dragOffsetY      : Natural := 0;
   dragPreviewValid : Boolean := False;
   dragPreviewRect  : Rect;
   --  The preview visible in the last completed compositor frame can lag the
   --  latest pointer report.  Keep it separately so a burst of reports only
   --  erases the outline that was actually scanned out, not every
   --  intermediate position in the burst.
   dragPresentedValid : Boolean := False;
   dragPresentedRect  : Rect;

   --  The caption (border, app stripe, title bar) grabs moves; the client
   --  starts below the title/menu rule (CuBit.UI.Window_Chrome).
   TITLE_HEIGHT : constant Natural := Window_Chrome.Client_Top - Window_Chrome.Rule_Height;
   BORDER_SIZE  : constant Natural := 6;
   CLIENT_INSET_X : constant Natural := Window_Chrome.Border_Width;
   CLIENT_INSET_TOP : constant Natural := Window_Chrome.Client_Top;
   CLIENT_INSET_BOTTOM : constant Natural := Window_Chrome.Border_Width;
   DROP_SHADOW_DEPTH : constant Positive := 3;
   --  Compositor decorations extend beyond the client-visible window
   --  geometry. Damage retains one extra pixel beyond the shadow so every
   --  pixel painted by the old geometry is restored during movement.
   WINDOW_VISUAL_MARGIN : constant Natural := DROP_SHADOW_DEPTH + 1;
   TASKBAR_H    : constant Natural := DBS.Bar_Height;
   MENU_W       : constant Natural := 16 * CuBit.UI_Metrics.Base_Em;
   --  Menu layout: category rows every LAUNCH_STEP pixels (a large icon
   --  and Space_M + Space_XS) below the header, a separator, then Power; a
   --  submenu beside the open category, rows every LAUNCH_STEP.
   LAUNCH_STEP    : constant Natural :=
     CuBit.UI_Metrics.Large_Icon_Edge + CuBit.UI_Metrics.Space_M + CuBit.UI_Metrics.Space_XS;
   LAUNCH_FIRST_Y : constant Natural := LAUNCH_STEP + CuBit.UI_Metrics.Space_M;
   SUBMENU_PAD    : constant Natural := CuBit.UI_Metrics.Space_S + CuBit.UI_Metrics.Space_XS;

   function MENU_H return Natural is
     (LAUNCH_FIRST_Y + launchRows * LAUNCH_STEP - 2 + 8 + LM.POWER_ROWS * LAUNCH_STEP);
   pragma Compile_Time_Error
     (MAX_SURFACES /= TG.Max_Windows, "Desktop_Task_Groups covers the surface table");
   pragma Compile_Time_Error
     (MAX_SURFACES /= DBL.Max_Buttons, "Desktop_Deskbar_Layout covers the surface table");
   pragma Compile_Time_Error
     (MAX_SURFACES /= DT.MAXIMUM_WINDOWS, "Desktop_Tooltips covers the surface table");
   CURSOR_SAVE_STRIDE : constant Positive := Desktop_Cursors.MAX_WIDTH;
   CURSOR_PIXELS : constant Positive :=
      Desktop_Cursors.MAX_WIDTH * Desktop_Cursors.MAX_HEIGHT;
   MIN_WIN_W    : constant Natural := 120;
   MIN_WIN_H    : constant Natural := 80;

   type CursorSaveBuffer is array (Natural range 0 .. CURSOR_PIXELS - 1)
      of Unsigned_32;
   cursorSave      : CursorSaveBuffer := [others => 0];
   cursorSaveValid : Boolean := False;
   cursorSaveRect  : Rect;

   appearance : CuBit.Appearance.Preferences := CuBit.Appearance.Default;
   settingsView : Desktop_Settings.State;
   --  The Settings window's layout sizes (client area), measured when it opens.
   settingsMinimum, settingsNatural : CuBit.UI.Boxes.Size;
   themeRevision : Unsigned_64 := 1;
   chromePalette : Window_Chrome.Palette := Window_Chrome.Alloy_Light;
   --  The window button under the pointer (hover feedback), if any.
   chromeHoverId     : Unsigned_64 := 0;
   chromeHoverButton : Pointer_Action := DRAG_NONE;
   --  Tooltips on the window buttons and the Deskbar's status icons
   --  (Desktop_Tooltips): when (the policy), where it is drawn, and the
   --  focused control a keyboard tip hangs off (empty: it follows the
   --  pointer).
   tipState   : TTP.Tooltip_State;
   --  The client window the pointer last hovered inside (0: none). When the
   --  pointer leaves it, the window gets one last move just past its
   --  client area's right edge, so its own hover state and tooltips end.
   hoverInsideId : Unsigned_64 := 0;
   tipBox     : Rect := (others => 0);
   tipControl : Rect := (others => 0);
   --  UI-061: windows whose owner procmgr has still to be asked about
   --  (assignApp sets it; pumpDescribe asks).
   describePending : Boolean := False;

   --  A window's launcher entry: the one that started its owner (or the
   --  Settings entry for the built-in Settings window); 0 for none.
   function launchEntryOf (Owner : Process_ID; Kind : App_Kind) return Natural is
      use type Desktop_Launch.Entry_Kind;
   begin
      for I in 1 .. launchMenu.Count loop
         if (Kind = APP_SETTINGS and then launchMenu.Entries (I).Kind = Desktop_Launch.Internal_Settings)
           or else (Owner /= No_Process and then launchPids (I) = Owner)
         then
            return I;
         end if;
      end loop;
      return 0;
   end launchEntryOf;

   --  An app's Deskbar group: FNV-1a over its program (its label for a
   --  built-in entry), so every window of one app shares a button whatever
   --  process opened it, and a menu refresh never changes it.
   function appKeyOf (Item : Desktop_Launch.Entry_Info) return TG.Group_Key is
      FNV_Offset : constant Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
      FNV_Prime  : constant Unsigned_64 := 16#0000_0100_0000_01B3#;
      Hash : Unsigned_64 := FNV_Offset;
      Name : constant String :=
        (if Item.Program_Length > 0 then Desktop_Launch.Program_Of (Item)
         else Desktop_Launch.Label_Of (Item));
   begin
      for C of Name loop
         Hash := (Hash xor Unsigned_64 (Character'Pos (C))) * FNV_Prime;
      end loop;
      return TG.Group_Key (Hash);
   end appKeyOf;

   procedure refreshStripe (S : in out Surface) is
   begin
      S.stripe := Window_Chrome.For_App
        ((if S.appColor.Declared then CuBit.UI.Theme_Color (S.appColor.Value)
          else CuBit.UI.Current_Theme.accent), chromePalette);
   end refreshStripe;

   --  The launcher entry whose program Owner runs, however it was started
   --  (by init, another app or the launcher); 0 for none.
   function launchEntryByProgram (Owner : Process_ID) return Natural;

   --  A new window's app: its entry's colour (window stripe and task
   --  button), icon, label and group, and its opening order. The entry is
   --  the one that started the owner, else the one for the program it runs.
   --  A window of a program with no entry is its own process's app, drawn
   --  with the CuBit logo.
   procedure assignApp (S : in out Surface; Owner : Process_ID) is
      Started_By : constant Natural := launchEntryOf (Owner, S.appKind);
      Index : constant Natural :=
        (if Started_By > 0 then Started_By else launchEntryByProgram (Owner));
   begin
      if Index in 1 .. launchMenu.Count then
         S.appColor := launchMenu.Entries (Index).Color;
         S.appIcon := launchMenu.Entries (Index).Icon;
         S.appLabel := launchMenu.Entries (Index).Label;
         S.appLabelLength := launchMenu.Entries (Index).Label_Length;
         S.appKey := appKeyOf (launchMenu.Entries (Index));
         S.nameSource :=
           (if Owner = No_Process then Desktop_Task_Card.Desktop_Itself else Desktop_Task_Card.Launcher);
      else
         S.appColor := Desktop_Launch.Theme_Accent;
         S.appIcon := Desktop_Icons.Start;
         S.appLabelLength := 0;
         S.appKey := TG.Group_Key (To_Word (Owner));
         S.nameSource := Desktop_Task_Card.Unknown;
      end if;
      --  The manifest's own name replaces the launcher's when procmgr
      --  answers (pumpDescribe, applyDescribe).
      S.appIdentityLength := 0;
      S.described := Owner = No_Process;
      S.describeWanted := Owner /= No_Process;
      describePending := describePending or else S.describeWanted;
      S.taskOrder := nextTaskOrder;
      nextTaskOrder := nextTaskOrder + 1;
      S.labelsMeasured := False;
      refreshStripe (S);
   end assignApp;

   procedure Load_Theme is
      use type CuBit.Appearance.Color_Scheme;
      use all type CuBit.Settings.Outcome;
      --  One scheme's theme: the stored CCL source (Present), else the
      --  built-in Alloy palette.
      procedure Install (Scheme : CuBit.Appearance.Color_Scheme; Kind : CuBit.Settings.Outcome;
                         Source : String) is
         Fallback : constant CuBit.UI.Theme := CuBit.UI.Default_Palette (Scheme);
         Loaded : CuBit.UI.Theme_CCL.Result;
      begin
         CuBit.UI.Install_Palette (Scheme, Fallback);
         if Kind = Present and then Source'Length in 1 .. CuBit.UI.Theme_CCL.Maximum_Source then
            CuBit.UI.Theme_CCL.Load (Source, Fallback, Loaded);
            if Loaded.Success then
               CuBit.UI.Install_Palette (Scheme, Loaded.Value);
               debugPrint ("desktop: CCL theme loaded" & LF);
            else
               debugPrint ("desktop: invalid CCL theme; using built-in Alloy" & LF);
            end if;
         elsif Kind /= Absent then
            debugPrint ("desktop: theme " & CuBit.Settings.Outcome'Image (Kind) &
                        " or oversized; using built-in Alloy" & LF);
         end if;
      end Install;
   begin
      declare
         Light : constant Startup.Settings.Desktop_Appearance_Theme_Light.Reading :=
           Startup.Settings.Desktop_Appearance_Theme_Light.Read;
      begin
         Install (CuBit.Appearance.Alloy_Light, Light.Kind,
                  (if Light.Kind = Present then CuBit.Settings.Image (Light.Item) else ""));
      end;
      declare
         Dark : constant Startup.Settings.Desktop_Appearance_Theme_Dark.Reading :=
           Startup.Settings.Desktop_Appearance_Theme_Dark.Read;
      begin
         Install (CuBit.Appearance.Alloy_Dark, Dark.Kind,
                  (if Dark.Kind = Present then CuBit.Settings.Image (Dark.Item) else ""));
      end;
      CuBit.UI.Set_Theme (CuBit.UI.Palette (appearance.Scheme));
      chromePalette := Window_Chrome.Colors (appearance.Scheme);
      for S of store.Surfaces loop
         if S.used then refreshStripe (S); end if;
      end loop;
   end Load_Theme;

   --  desktop.appearance.v2 (Desktop_Appearance_Settings). Absent means the
   --  default; an invalid value is reported and keeps it. A wallpaper the
   --  catalog no longer holds is settled to the default one, with a warning
   --  (Desktop_Wallpaper_Assets.Settle), so the catalog is read first.
   procedure Read_Appearance is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Desktop_Appearance_V2;
      Stored : constant Setting.Reading := Setting.Read;
   begin
      if Stored.Kind = Present then
         appearance := Stored.Item;
      elsif Stored.Kind /= Absent then
         Desktop_Logs.Warn ("desktop: " & Setting.Setting_Key & " " & CuBit.Settings.Outcome'Image (Stored.Kind) &
                            "; using the default appearance");
      end if;
      Desktop_Wallpaper_Assets.Settle (appearance);
      debugPrint ("desktop: appearance " & Desktop_Appearance_Settings.Encode (appearance) &
                  (if Stored.Kind = Present then " (configured)" else " (default)") & LF);
      Load_Theme;
   end Read_Appearance;

   --  The Apps menu entries from Config: every desktop.launch.* setting, in
   --  key order. Invalid entries are skipped and reported; without a valid
   --  one the built-in list stays.
   procedure Load_Launch_Menu is
      use all type CuBit.Settings.Outcome;
      package Entries renames Startup.Settings.Desktop_Launch;
      Loaded : Desktop_Launch.Menu;
      MAX_KEY : constant := 64;
      type Key_Text is record
         Text   : String (1 .. MAX_KEY) := [others => ' '];
         Length : Natural range 0 .. MAX_KEY := 0;
      end record;
      Names : array (1 .. Desktop_Launch.Maximum_Entries) of Key_Text;
      Named : Natural := 0;
      Listed : CuBit.Settings.Outcome;
      --  Keep at most Maximum_Entries members.
      procedure Note (Member : String) is
      begin
         if Named < Names'Last and then Member'Length in 1 .. MAX_KEY then
            Named := Named + 1;
            Names (Named).Text (1 .. Member'Length) := Member;
            Names (Named).Length := Member'Length;
         end if;
      end Note;
      procedure List_Entries is new Entries.For_Each (Note);
   begin
      List_Entries (Listed);
      if Listed /= Present or else Named = 0 then
         debugPrint ("desktop: launch menu not listed " & CuBit.Settings.Outcome'Image (Listed) &
                     " entries=" & Natural'Image (Named) & LF);
         return;
      end if;
      --  Key order (insertion sort; at most Maximum_Entries names).
      for I in 2 .. Named loop
         declare
            Item : constant Key_Text := Names (I);
            J    : Natural := I - 1;
         begin
            while J >= 1 and then
              Names (J).Text (1 .. Names (J).Length) > Item.Text (1 .. Item.Length)
            loop
               Names (J + 1) := Names (J);
               J := J - 1;
            end loop;
            Names (J + 1) := Item;
         end;
      end loop;
      for I in 1 .. Named loop
         declare
            Member : constant String := Names (I).Text (1 .. Names (I).Length);
            Stored : constant Entries.Reading := Entries.Read (Member);
         begin
            if Stored.Kind = Present then
               Desktop_Launch.Append (Loaded, Stored.Item);
            else
               debugPrint ("desktop: launch entry " & Entries.Setting_Prefix & Member & " " &
                           CuBit.Settings.Outcome'Image (Stored.Kind) & LF);
            end if;
         end;
      end loop;
      if Loaded.Count > 0 then
         launchMenu := Loaded;
      end if;
      debugPrint ("desktop: launch menu entries=" & Natural'Image (launchMenu.Count) & LF);
   end Load_Launch_Menu;
   function C_BG return Unsigned_32 is (CuBit.UI.Current_Theme.desktop);
   function C_PANEL return Unsigned_32 is (CuBit.UI.Current_Theme.panel);
   function C_TEXT return Unsigned_32 is (CuBit.UI.Current_Theme.text);
   function C_MUTED return Unsigned_32 is (CuBit.UI.Current_Theme.muted);
   function C_ACCENT return Unsigned_32 is (CuBit.UI.Current_Theme.selection);
   C_WHITE  : constant Unsigned_32 := CuBit.Theme.White;
   C_BLACK  : constant Unsigned_32 := CuBit.Theme.Black;
   function C_WIN return Unsigned_32 is (CuBit.UI.Current_Theme.face);
   function C_EDGE return Unsigned_32 is (CuBit.UI.Current_Theme.edge);
   function C_SHADOW return Unsigned_32 is (CuBit.UI.Current_Theme.shadow);
   function deskbarColors return DBS.Palette is (DBS.Colors (appearance.Scheme));

   statsStartMs      : Unsigned_64 := 0;
   statsEvents       : Unsigned_64 := 0;
   --  KERN-013: what this loop consumed of each queue class, against the
   --  kernel's readiness page; a class is polled only when it moved on.
   deskReady : CuBit.Readiness.Tracker;
   statsKeyboardEvents : Unsigned_64 := 0;
   --  Auto-repeats delivered, and skipped because the client had not taken
   --  the previous one; device repeats (PS/2 typematic) dropped.
   statsKeyRepeats : Unsigned_64 := 0;
   statsKeyRepeatsSkipped : Unsigned_64 := 0;
   statsDeviceRepeats : Unsigned_64 := 0;
   statsMouseEvents  : Unsigned_64 := 0;
   statsButtonTransitions : Unsigned_64 := 0;
   statsWheelEvents  : Unsigned_64 := 0;
   statsRequests     : Unsigned_64 := 0;
   statsFrames       : Unsigned_64 := 0;
   statsFastFrames   : Unsigned_64 := 0;
   statsFullFrames   : Unsigned_64 := 0;
   statsPresentReq   : Unsigned_64 := 0;
   statsInputReq     : Unsigned_64 := 0;
   statsOtherReq     : Unsigned_64 := 0;
   statsDrawMs       : Unsigned_64 := 0;
   statsPresentOps   : Unsigned_64 := 0;
   statsCompletionMs : Unsigned_64 := 0;
   statsDamagePixels : Unsigned_64 := 0;
   statsRepairPixels : Unsigned_64 := 0;
   statsScenePixels  : Unsigned_64 := 0;
   statsSourceGaps   : Unsigned_64 := 0;
   statsSourceRejects : Unsigned_64 := 0;
   --  Invalid source reports printed so far (the first few only).
   rejectsPrinted : Natural := 0;
   -- Timing builds only (microseconds): the longest output pass that
   -- published a frame, and the longest wait from the first unpresented
   -- pointer motion until the next accepted frame submission.
   statsMaxFrameUs   : Unsigned_64 := 0;
   statsMaxMotionUs  : Unsigned_64 := 0;
   --  Pointer source age at intake: driver acquisition (GETTIME ms, carried
   --  in the report snapshot) to desktop dispatch. Includes driver retention
   --  and kernel queueing; timing builds only.
   statsSourceAgeMaxMs : Unsigned_64 := 0;
   statsSourceAgeSumMs : Unsigned_64 := 0;
   statsSourceAgeCount : Unsigned_64 := 0;
   lastThreadCalls : Unsigned_64 := 0;
   --  Timing builds: calls by loop phase this period. Each mark reads the
   --  thread's count (one call, not charged to any phase).
   type Call_Phase is (Phase_Wait, Phase_Collect, Phase_Events, Phase_Requests, Phase_Rings,
                       Phase_Status, Phase_Frame, Phase_Retire, Phase_Report);
   type Phase_Counts is array (Call_Phase) of Unsigned_64;
   phaseCalls : Phase_Counts := [others => 0];
   phaseMarkAt : Unsigned_64 := 0;
   --  The same calls by call number (CuBit.Call_Census): which calls each
   --  phase makes. The marks read their counts from a page (no call).
   type Phase_Census is array (Call_Phase) of CuBit.Call_Census.Counts;
   phaseCensus : Phase_Census := [others => [others => 0]];
   censusAt : CuBit.Call_Census.Counts := [others => 0];
   function phaseName (P : Call_Phase) return String is
     (case P is
        when Phase_Wait => "wait", when Phase_Collect => "collect", when Phase_Events => "events",
        when Phase_Requests => "requests", when Phase_Rings => "rings", when Phase_Status => "status",
        when Phase_Frame => "frame", when Phase_Retire => "retire", when Phase_Report => "report");
   --  Calls the timing report made this period (subtracted from DESKTOP-CALLS).
   reportCalls : Unsigned_64 := 0;
   function threadCalls return Unsigned_64 is
     (CuBit.System_Facts.Thread_System_Calls);
   --  The phase that just ended was Ended.
   procedure phaseMark (Ended : Call_Phase) is
      Now : Unsigned_64;
   begin
      if not Desktop_Timing_Policy.Enabled then return; end if;
      Now := threadCalls;
      if phaseMarkAt /= 0 and then Now > phaseMarkAt then
         phaseCalls (Ended) := phaseCalls (Ended) + (Now - phaseMarkAt);
         declare
            Taken : constant CuBit.Call_Census.Counts := CuBit.Call_Census.Census;
         begin
            for N in CuBit.Call_Census.Number loop
               phaseCensus (Ended) (N) := phaseCensus (Ended) (N) + (Taken (N) - censusAt (N));
            end loop;
         end;
      end if;
      censusAt := CuBit.Call_Census.Census;
      phaseMarkAt := Now;
   end phaseMark;
   pendingMotionUs   : Unsigned_64 := Compositor_Elapsed.Unavailable;
   --  Intake of the oldest input not yet shown by a submitted frame
   --  (Input_To_Present metric); Unavailable when none is waiting.
   pendingInputUs    : Unsigned_64 := Compositor_Elapsed.Unavailable;
   --  LAT-002: key presses followed to their photon (Compositor_Latency),
   --  the press being dispatched now, and the interval's statistics.
   latencyLedger : Compositor_Latency.Ledger;
   latencyStats : Compositor_Latency.Stats;
   latencyInput : Compositor_Latency.Slot := Compositor_Latency.No_Slot;
   use type Compositor_Latency.Slot;
   MICROSECONDS_PER_MILLISECOND : constant := 1_000;
   lastEventDrops    : Unsigned_64 := 0;
   lastInputQueueOverflows : Unsigned_64 := 0;
   inputTraceBudget  : Natural := 64;

   function Decimal (Value : Unsigned_64) return String is
      Text : constant String := Value'Image;
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Decimal;

   package FT renames Compositor_Frame_Trace;
   frameTrace : FT.State;
   package ST renames Compositor_Source_Trace;
   sourceTrace : ST.State;
   package IT renames Compositor_Input_Trace;
   inputDequeueTrace : IT.State;
   package RT renames Compositor_Render_Trace;
   renderTrace : RT.State;
   function Trace_Enabled return Boolean is (Desktop_Timing_Policy.Enabled);


   --  desktop.input.key-repeat (Desktop_Key_Repeat_Settings). Absent keeps
   --  the defaults; an invalid value is reported and keeps them too. The
   --  effective settings are logged either way.
   --  gpu.power.waitboost (Desktop_GPU_Power_Settings): logged either way,
   --  handed to the GPU driver once its queue is open.
   --  desktop.composition (Desktop_Composition_Settings): which processor
   --  composes the UI, the LAT-002 A/B arm; read once, logged either way.
   uiComposition : Compositor_Backend_Selection.Composition :=
     Desktop_Composition_Settings.Default_Composition;
   procedure Load_Composition is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Desktop_Composition;
      Stored : constant Setting.Reading := Setting.Read;
   begin
      uiComposition :=
        (if Stored.Kind = Present then Stored.Item.Path else Desktop_Composition_Settings.Default_Composition);
      Desktop_Composition_Settings.Scanout :=
        (if Stored.Kind = Present then Stored.Item.Scanout else Desktop_Composition_Settings.Direct);
      if Stored.Kind not in Present | Absent then
         debugPrint ("desktop: " & Setting.Setting_Key & " " & CuBit.Settings.Outcome'Image (Stored.Kind) &
                     "; using the default" & LF);
      end if;
      debugPrint ("desktop: composition " &
                  (case uiComposition is
                     when Compositor_Backend_Selection.CPU_Composition => "cpu",
                     when Compositor_Backend_Selection.GPU_Composition => "gpu") &
                  (case Desktop_Composition_Settings.Scanout is
                     when Desktop_Composition_Settings.Staged => ", scanout staged",
                     when Desktop_Composition_Settings.Direct => ", scanout direct",
                     when Desktop_Composition_Settings.Copied => ", scanout copied by Display") &
                  (if Stored.Kind = Present then " (configured)" else " (default)") & LF);
   end Load_Composition;
   procedure Load_GPU_Power is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Gpu_Power_Waitboost;
      Stored : constant Setting.Reading := Setting.Read;
      On : constant Boolean :=
        (if Stored.Kind = Present then Stored.Item else Desktop_GPU_Power_Settings.Default_Waitboost);
   begin
      if Stored.Kind not in Present | Absent then
         debugPrint ("desktop: " & Setting.Setting_Key & " " & CuBit.Settings.Outcome'Image (Stored.Kind) &
                     "; using the default" & LF);
      end if;
      Desktop_GPU_Wake.Set_Waitboost (On);
      debugPrint ("desktop: gpu waitboost " & (if On then "on" else "off") &
                  (if Stored.Kind = Present then " (configured)" else " (default)") & LF);
   end Load_GPU_Power;
   --  desktop.display.modeset (Desktop_Display_Modeset_Settings): whether
   --  to ask for an Intel output's best admitted mode; logged either way.
   displayModeset : Boolean := Desktop_Display_Modeset_Settings.Default_Enabled;
   procedure Load_Display_Modeset is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Desktop_Display_Modeset;
      Stored : constant Setting.Reading := Setting.Read;
   begin
      displayModeset :=
        (if Stored.Kind = Present then Stored.Item else Desktop_Display_Modeset_Settings.Default_Enabled);
      if Stored.Kind not in Present | Absent then
         debugPrint ("desktop: " & Setting.Setting_Key & " " & CuBit.Settings.Outcome'Image (Stored.Kind) &
                     "; using the default" & LF);
      end if;
      debugPrint ("desktop: display modeset " & (if displayModeset then "on" else "off") &
                  (if Stored.Kind = Present then " (configured)" else " (default)") & LF);
   end Load_Display_Modeset;
   procedure Load_Key_Repeat is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Desktop_Input_Key_Repeat;
      Stored : constant Setting.Reading := Setting.Read;
   begin
      if Stored.Kind = Present then
         keyRepeatSettings := Stored.Item;
      elsif Stored.Kind /= Absent then
         debugPrint ("desktop: " & Setting.Setting_Key & " " & CuBit.Settings.Outcome'Image (Stored.Kind) &
                     "; using the default key repeat" & LF);
      end if;
      debugPrint ("desktop: key repeat " &
                  (if keyRepeatSettings.Enabled then "on" else "off") &
                  " delay_ms=" & Decimal (keyRepeatSettings.Initial_Delay) &
                  " rate_hz=" & Decimal (keyRepeatSettings.Rate) &
                  (if Stored.Kind = Present then " (configured)" else " (default)") & LF);
   end Load_Key_Repeat;

   procedure Load_Input_Settings is
      use all type CuBit.Settings.Outcome;
      function Parse_Sensitivity
        (S : CuBit.Settings.Text; Default : Desktop_Settings.Sensitivity_Percent)
         return Desktop_Settings.Sensitivity_Percent
      is
         Raw   : constant String := CuBit.Settings.Image (S);
         Value : Natural := 0;
      begin
         if Raw'Length = 0 or else Raw'Length > 4 then
            return Default;
         end if;
         for C of Raw loop
            if C not in '0' .. '9' then
               return Default;
            end if;
            Value := Value * 10 + (Character'Pos (C) - Character'Pos ('0'));
         end loop;
         if Value in Desktop_Settings.Sensitivity_Percent then
            return Desktop_Settings.Sensitivity_Percent (Value);
         end if;
         return Default;
      end Parse_Sensitivity;

      function Parse_Bool (S : CuBit.Settings.Text; Default : Boolean) return Boolean is
         Raw : constant String := CuBit.Settings.Image (S);
      begin
         if Raw = "true" or else Raw = "1" or else Raw = "on" then
            return True;
         elsif Raw = "false" or else Raw = "0" or else Raw = "off" then
            return False;
         else
            return Default;
         end if;
      end Parse_Bool;

      Mouse_Read : constant Startup.Settings.Desktop_Input_Mouse_Sensitivity.Reading :=
        Startup.Settings.Desktop_Input_Mouse_Sensitivity.Read;
      Pad_Read : constant Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Reading :=
        Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Read;
      Inv_Read : constant Startup.Settings.Desktop_Input_Invert_Scroll.Reading :=
        Startup.Settings.Desktop_Input_Invert_Scroll.Read;
      Two_Read : constant Startup.Settings.Desktop_Input_Two_Finger_Scroll.Reading :=
        Startup.Settings.Desktop_Input_Two_Finger_Scroll.Read;
      Delay_Clamped : constant Desktop_Settings.Repeat_Delay_Ms :=
        Desktop_Settings.Repeat_Delay_Ms
          (Natural'Max (Desktop_Settings.Repeat_Delay_Min,
                        Natural'Min (Desktop_Settings.Repeat_Delay_Max,
                                     Natural (keyRepeatSettings.Initial_Delay))));
      Rate_Clamped : constant Desktop_Settings.Repeat_Rate_Hz :=
        Desktop_Settings.Repeat_Rate_Hz
          (Natural'Max (Desktop_Settings.Repeat_Rate_Min,
                        Natural'Min (Desktop_Settings.Repeat_Rate_Max,
                                     Natural (keyRepeatSettings.Rate))));
   begin
      if Mouse_Read.Kind = Present then
         inputPrefs.Mouse_Sensitivity :=
           Parse_Sensitivity (Mouse_Read.Item, Desktop_Settings.Sensitivity_Default);
      end if;
      if Pad_Read.Kind = Present then
         inputPrefs.Touchpad_Sensitivity :=
           Parse_Sensitivity (Pad_Read.Item, Desktop_Settings.Sensitivity_Default);
      end if;
      if Inv_Read.Kind = Present then
         inputPrefs.Invert_Scroll := Parse_Bool (Inv_Read.Item, False);
      end if;
      if Two_Read.Kind = Present then
         inputPrefs.Two_Finger_Scroll := Parse_Bool (Two_Read.Item, True);
      end if;
      inputPrefs.Key_Repeat_Enabled := keyRepeatSettings.Enabled;
      inputPrefs.Key_Repeat_Delay_Ms := Delay_Clamped;
      inputPrefs.Key_Repeat_Rate_Hz := Rate_Clamped;
      debugPrint ("desktop: input prefs mouse=" & Decimal (Unsigned_64 (inputPrefs.Mouse_Sensitivity)) &
                  "% touchpad=" & Decimal (Unsigned_64 (inputPrefs.Touchpad_Sensitivity)) &
                  "% invert_scroll=" & (if inputPrefs.Invert_Scroll then "on" else "off") &
                  " two_finger_scroll=" & (if inputPrefs.Two_Finger_Scroll then "on" else "off") & LF);
   end Load_Input_Settings;

   --  desktop.display.scale (Desktop_Display_Scale_Settings). Absent means
   --  Auto; an invalid value is reported and keeps Auto. Logged either way.
   procedure Load_Display_Scale is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Desktop_Display_Scale;
      Stored : constant Setting.Reading := Setting.Read;
   begin
      if Stored.Kind = Present then
         displayScale := Stored.Item;
      elsif Stored.Kind /= Absent then
         debugPrint ("desktop: " & Setting.Setting_Key & " " & CuBit.Settings.Outcome'Image (Stored.Kind) &
                     "; using the automatic scale" & LF);
      end if;
      debugPrint ("desktop: display scale " & Desktop_Display_Scale_Settings.Encode (displayScale) &
                  (if Stored.Kind = Present then " (configured)" else " (default)") & LF);
   end Load_Display_Scale;

   --  The scale an output starts at: the configured one, or (Auto, or a
   --  configured scale that would leave it less than the arrangement
   --  minimum) the one its size asks for (Desktop_Auto_Scale).
   function startupScale (Screen : DG.Output) return DG.UI_Scale is
      package LR renames Compositor_Layout_Resize;
      Width : constant DG.Physical_Extent := LR.Upright_Width (Screen);
      Height : constant DG.Physical_Extent := LR.Upright_Height (Screen);
   begin
      if not displayScale.Auto and then
        LR.Logical_Extent (Width, displayScale.Scale) >= CuBit.Display_Arrangement.Minimum_Width and then
        LR.Logical_Extent (Height, displayScale.Scale) >= CuBit.Display_Arrangement.Minimum_Height
      then
         return displayScale.Scale;
      end if;
      return CuBit.Display_Arrangement.Factor (Desktop_Auto_Scale.Choose (Width, Height));
   end startupScale;

   --  The Settings Monitor page's contents (body after callDisplay).
   function monitorInfo return Desktop_Settings.Monitor_Info;
   --  Settings > Monitor: switch the primary output to the chosen row
   --  (then ask "Keep this display mode?"), and take the answer.
   procedure applyMonitorChoice;
   procedure pumpModeTrial;

   procedure recordFrameTrace (Value : FT.Record_Value) is
   begin
      if Desktop_Timing_Policy.Enabled then FT.Add (frameTrace, Value); end if;
   end recordFrameTrace;
   procedure recordSourceTrace (Value : ST.Record_Value) is
   begin
      if Desktop_Timing_Policy.Enabled then ST.Add (sourceTrace, Value); end if;
   end recordSourceTrace;
   procedure recordInputTrace (Value : IT.Record_Value) is
   begin
      if Desktop_Timing_Policy.Enabled then IT.Add (inputDequeueTrace, Value); end if;
   end recordInputTrace;
   procedure recordRenderTrace (Value : RT.Record_Value) is
   begin
      if Desktop_Timing_Policy.Enabled then RT.Add (renderTrace, Value); end if;
   end recordRenderTrace;
   procedure recordUnsupportedTrace is
   begin
      if Desktop_Timing_Policy.Enabled then RT.Note_Unsupported (renderTrace); end if;
   end recordUnsupportedTrace;

   package TH renames CuBit.Timing_Histograms;
   package DB renames Compositor_Dispatch_Budget;
   type Timing_Stage is (Input_Dispatch, Request_Dispatch, Scene_Draw,
                        Submit_Call, Submit_To_Completion,
                        --  Timing builds only: where one native output pass
                        --  of the shell scene spends its time.
                        Shell_Wallpaper, Shell_Windows, Shell_Overlays);
   subtype Shell_Stage is Timing_Stage range Shell_Wallpaper .. Shell_Overlays;
   type Stage_Histograms is array (Timing_Stage) of TH.Histogram;
   type Stage_Counts is array (Timing_Stage) of Unsigned_64;
   Timing : Stage_Histograms := [others => TH.Empty];
   Timing_Invalid, Timing_Dropped : Stage_Counts := [others => 0];
   function dispatchNow return Unsigned_64 is
      R : constant CuBit.Monotonic.Reading := CuBit.Monotonic.Read;
   begin
      Diagnostic_Last_Us := (if R.Available then R.Microseconds else DB.Unavailable);
      return Diagnostic_Last_Us;
   end dispatchNow;

   function timingNow return Unsigned_64 is
   begin
      if Desktop_Timing_Policy.Enabled or else (DM.Enabled and then not DM.Disabled) then
         declare R : constant CuBit.Monotonic.Reading := CuBit.Monotonic.Read;
         begin
            if R.Available then return R.Microseconds; end if;
         end;
      end if;
      return Compositor_Elapsed.Unavailable;
   end timingNow;
   Last_Transfer_Work : Desktop_Compositor.Transfer_Counters;
   Transfer_Metrics_Invalid : Boolean := False;
   procedure recordTransferWork is
      Current : Desktop_Compositor.Transfer_Counters;
      Work : Compositor_Transfer_Delta.Sample;
      use type Compositor_Transfer_Delta.Action;
      Stamp : Unsigned_64;
   begin
      if not DM.Enabled or else DM.Disabled or else Transfer_Metrics_Invalid then return; end if;
      Current := Desktop_Compositor.Readback_Work;
      Work := Compositor_Transfer_Delta.Prepare
        (Last_Transfer_Work.GPU_Submitted, Last_Transfer_Work.CPU_Copied,
         Current.GPU_Submitted, Current.CPU_Copied, Current.Saturated);
      if Work.Kind = Compositor_Transfer_Delta.Invalid_Counters then
         Transfer_Metrics_Invalid := True;
         debugPrint ("desktop: transfer metrics unavailable; counter saturated or reset" & LF);
         return;
      elsif Work.Kind = Compositor_Transfer_Delta.No_Work then return;
      end if;
      Stamp := timingNow;
      if Stamp = Compositor_Elapsed.Unavailable then return; end if;
      if Work.GPU > 0 then
         DM.Record_Work (Compositor_Work_Metrics.GPU_Readback_Bytes,
           Work.GPU, Stamp);
      end if;
      if Work.CPU > 0 then
         DM.Record_Work (Compositor_Work_Metrics.CPU_Copy_Bytes,
           Work.CPU, Stamp);
      end if;
      -- Publisher refusal is represented by its existing bounded loss counters.
      -- Never retry a sample that may already have been accepted.
      Last_Transfer_Work := Current;
   end recordTransferWork;
   function presentationNow return Unsigned_64 is
     (if DM.Enabled then dispatchNow else timingNow);
   --  The full-repaint oracle is drawing (checkFullRepaint): its pass is
   --  not a frame and stays out of every timing series, and it culls
   --  nothing (passSees, wallpaper occlusion), so it is the naive scene.
   repaintChecking : Boolean := False;
   --  Frames handed to Display since Desktop started (never reset).
   framesSubmittedTotal : Unsigned_64 := 0;
   procedure noteTiming (Stage : Timing_Stage; First : Unsigned_64) is
      Last : Unsigned_64;
   begin
      if repaintChecking then return; end if;
      if not Desktop_Timing_Policy.Enabled and then
        (Stage = Submit_To_Completion or else Stage in Shell_Stage or else not DM.Enabled or else DM.Disabled)
      then return; end if;
      Last := timingNow;
      if DM.Enabled and then not DM.Disabled then
         case Stage is
            when Input_Dispatch => DM.Record_Stage (Compositor_Stage_Metrics.Input_Dispatch, First, Last);
            when Request_Dispatch => DM.Record_Stage (Compositor_Stage_Metrics.Request_Dispatch, First, Last);
            when Scene_Draw => DM.Record_Stage (Compositor_Stage_Metrics.Scene_Draw, First, Last);
            when Submit_Call => DM.Record_Stage (Compositor_Stage_Metrics.Submit_Call, First, Last);
            when Submit_To_Completion => null; -- Per-output release spans already published.
            when Shell_Stage => null;
         end case;
      end if;
      if Desktop_Timing_Policy.Enabled then
         declare V : constant Compositor_Elapsed.Sample :=
           Compositor_Elapsed.Measure (First, Last);
         begin
            if not V.Valid then
               if Timing_Invalid (Stage) /= Unsigned_64'Last then
                  Timing_Invalid (Stage) := Timing_Invalid (Stage) + 1;
               end if;
            elsif TH.Count (Timing (Stage)) = TH.Maximum_Samples then
               if Timing_Dropped (Stage) /= Unsigned_64'Last then
                  Timing_Dropped (Stage) := Timing_Dropped (Stage) + 1;
               end if;
            else TH.Add (Timing (Stage), V.Microseconds);
            end if;
         end;
      end if;
   end noteTiming;
   ---------------------------------------------------------------------------
   -- Periodic report. The period boundary (maybePrintStats) only captures
   -- it: counter values and copies of the bounded trace rings, then resets
   -- them. Its text is housekeeping: formatted and written one line at a
   -- time by runHousekeeping, only while no input, request or completion is
   -- pending, for at most Housekeeping_Slice_Us per loop turn. A report still
   -- unwritten at the next boundary is finished there first (counted in
   -- report_forced=), so no line is lost. Serial and log text never runs
   -- between taking input and presenting it.
   ---------------------------------------------------------------------------
   Housekeeping_Slice_Us : constant := 250;
   type Period_Counters is record
      Events, Keyboard, Mouse, Buttons, Wheel, Event_Busy, Input_Resync,
      Source_Gaps, Source_Rejects, Age_Max_Ms, Age_Avg_Ms, Requests, Frames,
      Fast_Frames, Full_Frames, Present_Req, Input_Req, Other_Req, Draw_Ms,
      Present_Ops, Completion_Ms, Damage_Px, Repair_Px, Scene_Px,
      Cursor_X, Cursor_Y, Max_Frame_Us, Max_Motion_Us, Forced,
      Key_Repeats, Key_Repeats_Skipped, Device_Repeats : Unsigned_64 := 0;
   end record;
   type Report_Step is
     (Stats_Line, Frames_Line, GPU_Sources_Line, Stage_Lines,
      Frame_Records, Frame_Summary, Source_Records, Source_Summary,
      Input_Records, Input_Summary, Render_Records, Render_Summary,
      Graphics_Line, Report_Done);
   type Period_Report is record
      Counters : Period_Counters;
      Stages : Stage_Histograms;
      Stage_Invalid, Stage_Dropped : Stage_Counts;
      Frames : FT.State;
      Sources : ST.State;
      Inputs : IT.State;
      Renders : RT.State;
      GPU_Changed : Boolean := False;
      Backings : Backing_Counts := [others => [others => 0]];
      Retries : Retry_Counts := [others => 0];
      Resident, Uploads, Peak_Layers, Placeholders : Unsigned_64 := 0;
      Staging : GM.Counter;
   end record;
   report : Period_Report;
   reportStep : Report_Step := Report_Done;
   reportItem : Natural := 0;
   reportsForced : Unsigned_64 := 0;

   function Stage_Name (Stage : Timing_Stage) return String is
     (case Stage is
        when Input_Dispatch => "input_dispatch",
        when Request_Dispatch => "request_dispatch",
        when Scene_Draw => "scene_draw",
        when Submit_Call => "submit_call",
        when Submit_To_Completion => "submit_to_completion",
        when Shell_Wallpaper => "shell_wallpaper",
        when Shell_Windows => "shell_windows",
        when Shell_Overlays => "shell_overlays");

   --  Write the report's next line, skipping steps with nothing to say.
   --  Opt-in trace batches belong to the serial test transport (they stay
   --  out of logsvc); the frames and GPU source lines also go to the log.
   procedure writeReportLine is
      C : Period_Counters renames report.Counters;
      Written : Boolean := False;
      procedure Next (Step : Report_Step) is
      begin
         reportStep := Step;
         reportItem := 0;
      end Next;
   begin
      while not Written and then reportStep /= Report_Done loop
         case reportStep is
            when Stats_Line =>
               if Desktop_Timing_Policy.Enabled and then (C.Frames > 0 or else C.Events > 0) then
                  CuBit.Messages.debugPrint
                    ("desktop: stats ev=" & Decimal (C.Events) &
                     " key=" & Decimal (C.Keyboard) &
                     " key_repeat=" & Decimal (C.Key_Repeats) &
                     " key_repeat_skip=" & Decimal (C.Key_Repeats_Skipped) &
                     " device_repeat=" & Decimal (C.Device_Repeats) &
                     " mouse=" & Decimal (C.Mouse) &
                     " button=" & Decimal (C.Buttons) &
                     " wheel=" & Decimal (C.Wheel) &
                     " event_busy=" & Decimal (C.Event_Busy) &
                     " input_resync=" & Decimal (C.Input_Resync) &
                     " source_gap=" & Decimal (C.Source_Gaps) &
                     " source_reject=" & Decimal (C.Source_Rejects) &
                     " src_age_max_ms=" & Decimal (C.Age_Max_Ms) &
                     " src_age_avg_ms=" & Decimal (C.Age_Avg_Ms) &
                     " req=" & Decimal (C.Requests) &
                     " frames=" & Decimal (C.Frames) &
                     " fast=" & Decimal (C.Fast_Frames) &
                     " full=" & Decimal (C.Full_Frames) &
                     " present_req=" & Decimal (C.Present_Req) &
                     " input_req=" & Decimal (C.Input_Req) &
                     " other_req=" & Decimal (C.Other_Req) &
                     " draw_ms=" & Decimal (C.Draw_Ms) &
                     " submit=" & Decimal (C.Present_Ops) &
                     " completion_ms=" & Decimal (C.Completion_Ms) &
                     " px=" & Decimal (C.Damage_Px) &
                     " repair_px=" & Decimal (C.Repair_Px) &
                     " scene_px=" & Decimal (C.Scene_Px) &
                     " cursor_x=" & Decimal (C.Cursor_X) &
                     " cursor_y=" & Decimal (C.Cursor_Y) &
                     " report_forced=" & Decimal (C.Forced) & LF);
                  Written := True;
               end if;
               Next (Frames_Line);
            when Frames_Line =>
               -- Hardware evidence for the on-screen Logs viewer: at most one
               -- record per period, and only while frames are published.
               if Desktop_Timing_Policy.Enabled and then C.Present_Ops > 0 then
                  debugPrint
                    ("desktop: frames=" & Decimal (C.Present_Ops) &
                     " draw_ms=" & Decimal (C.Draw_Ms) &
                     " present_ms=" & Decimal (C.Completion_Ms) &
                     " max_frame_ms=" & Decimal (C.Max_Frame_Us / MICROSECONDS_PER_MILLISECOND) &
                     " max_motion_ms=" & Decimal (C.Max_Motion_Us / MICROSECONDS_PER_MILLISECOND) &
                     " motion_events=" & Decimal (C.Mouse) &
                     " scene_px=" & Decimal (C.Scene_Px) & LF);
                  Written := True;
               end if;
               Next (GPU_Sources_Line);
            when GPU_Sources_Line =>
               -- Printed only when backings were allocated or freed, or
               -- captures retried, that period (steady state is silent).
               if report.GPU_Changed then
                  declare
                     package VS renames Vulkan_Submission;
                     B : Backing_Counts renames report.Backings;
                     R : Retry_Counts renames report.Retries;
                  begin
                     debugPrint
                       ("desktop: gpu sources alloc glyph=" & Decimal (B (VS.Glyph_Cell, False)) &
                        " client=" & Decimal (B (VS.Client_Image, False)) &
                        " atlas=" & Decimal (B (VS.Icon_Atlas, False)) &
                        " backdrop=" & Decimal (B (VS.Backdrop_Image, False)) &
                        " free glyph=" & Decimal (B (VS.Glyph_Cell, True)) &
                        " client=" & Decimal (B (VS.Client_Image, True)) &
                        " atlas=" & Decimal (B (VS.Icon_Atlas, True)) &
                        " backdrop=" & Decimal (B (VS.Backdrop_Image, True)) &
                        " resident=" & Decimal (report.Resident) &
                        " uploads=" & Decimal (report.Uploads) &
                        " retry cold=" & Decimal (R (Desktop_Compositor.Cold_Upload)) &
                        " layers=" & Decimal (R (Desktop_Compositor.Layer_Limit)) &
                        " glyphs=" & Decimal (R (Desktop_Compositor.Glyph_Limit)) &
                        " images=" & Decimal (R (Desktop_Compositor.Image_Limit)) &
                        " draw=" & Decimal (R (Desktop_Compositor.Rejected_Draw)) &
                        " readback=" & Decimal (R (Desktop_Compositor.Readback_Failed)) &
                        " peak_layers=" & Decimal (report.Peak_Layers) &
                        " placeholders=" & Decimal (report.Placeholders) & LF);
                  end;
                  Written := True;
               end if;
               Next (Stage_Lines);
            when Stage_Lines =>
               if not Desktop_Timing_Policy.Enabled or else
                 reportItem > Timing_Stage'Pos (Timing_Stage'Last)
               then
                  Next (Frame_Records);
               else
                  declare
                     Stage : constant Timing_Stage := Timing_Stage'Val (reportItem);
                  begin
                     reportItem := reportItem + 1;
                     if TH.Count (report.Stages (Stage)) > 0 or else
                       report.Stage_Invalid (Stage) > 0 or else report.Stage_Dropped (Stage) > 0
                     then
                        CuBit.Messages.debugPrint
                          ("COMPOSITOR-TIMING: stage=" & Stage_Name (Stage) &
                           " count=" & Decimal (Unsigned_64 (TH.Count (report.Stages (Stage)))) &
                           " min_us=" & Decimal (TH.Minimum (report.Stages (Stage))) &
                           " max_us=" & Decimal (TH.Maximum (report.Stages (Stage))) &
                           " p50_upper_us=" & Decimal (TH.Quantile_Upper (report.Stages (Stage), 50)) &
                           " p99_upper_us=" & Decimal (TH.Quantile_Upper (report.Stages (Stage), 99)) &
                           " invalid=" & Decimal (report.Stage_Invalid (Stage)) &
                           " dropped=" & Decimal (report.Stage_Dropped (Stage)) & LF);
                        Written := True;
                     end if;
                  end;
               end if;
            when Frame_Records =>
               if reportItem >= FT.Count (report.Frames) then
                  Next (Frame_Summary);
               else
                  reportItem := reportItem + 1;
                  declare V : constant FT.Record_Value := FT.Item (report.Frames, reportItem);
                  begin
                     CuBit.Messages.debugPrint
                       ("COMPOSITOR-FRAME: output=" & Decimal (Unsigned_64 (V.Output_ID)) &
                        " session=" & Decimal (V.Session) & " frame=" & Decimal (V.Frame) &
                        " submit_us=" & Decimal (V.Submitted) & " complete_us=" & Decimal (V.Completed) & LF);
                  end;
                  Written := True;
               end if;
            when Frame_Summary =>
               if FT.Count (report.Frames) > 0 or else FT.Invalid (report.Frames) > 0 or else
                 FT.Lost (report.Frames) > 0
               then
                  CuBit.Messages.debugPrint
                    ("COMPOSITOR-FRAME-STATS: count=" & Decimal (Unsigned_64 (FT.Count (report.Frames))) &
                     " invalid=" & Decimal (Unsigned_64 (FT.Invalid (report.Frames))) &
                     " dropped=" & Decimal (Unsigned_64 (FT.Lost (report.Frames))) & LF);
                  Written := True;
               end if;
               Next (Source_Records);
            when Source_Records =>
               if reportItem >= ST.Count (report.Sources) then
                  Next (Source_Summary);
               else
                  reportItem := reportItem + 1;
                  declare V : constant ST.Record_Value := ST.Item (report.Sources, reportItem);
                  begin
                     CuBit.Messages.debugPrint
                       ("COMPOSITOR-SOURCE: surface=" & Decimal (V.Surface) &
                        " epoch=" & Decimal (V.Epoch) & " ticket=" & Decimal (V.Ticket) &
                        " input_after=" & Decimal (V.Input_After) &
                        " accepted_us=" & Decimal (V.Accepted) & LF);
                  end;
                  Written := True;
               end if;
            when Source_Summary =>
               if ST.Count (report.Sources) > 0 or else ST.Invalid (report.Sources) > 0 or else
                 ST.Lost (report.Sources) > 0
               then
                  CuBit.Messages.debugPrint
                    ("COMPOSITOR-SOURCE-STATS: count=" & Decimal (Unsigned_64 (ST.Count (report.Sources))) &
                     " invalid=" & Decimal (Unsigned_64 (ST.Invalid (report.Sources))) &
                     " dropped=" & Decimal (Unsigned_64 (ST.Lost (report.Sources))) & LF);
                  Written := True;
               end if;
               Next (Input_Records);
            when Input_Records =>
               if reportItem >= IT.Count (report.Inputs) then
                  Next (Input_Summary);
               else
                  reportItem := reportItem + 1;
                  declare V : constant IT.Record_Value := IT.Item (report.Inputs, reportItem);
                  begin
                     CuBit.Messages.debugPrint
                       ("COMPOSITOR-INPUT: surface=" & Decimal (V.Surface) &
                        " serial=" & Decimal (V.Serial) & " kind=" & Decimal (V.Kind) &
                        " dequeued_us=" & Decimal (V.Dequeued) & LF);
                  end;
                  Written := True;
               end if;
            when Input_Summary =>
               if IT.Count (report.Inputs) > 0 or else IT.Invalid (report.Inputs) > 0 or else
                 IT.Lost (report.Inputs) > 0
               then
                  CuBit.Messages.debugPrint
                    ("COMPOSITOR-INPUT-STATS: count=" & Decimal (Unsigned_64 (IT.Count (report.Inputs))) &
                     " invalid=" & Decimal (Unsigned_64 (IT.Invalid (report.Inputs))) &
                     " dropped=" & Decimal (Unsigned_64 (IT.Lost (report.Inputs))) & LF);
                  Written := True;
               end if;
               Next (Render_Records);
            when Render_Records =>
               if reportItem >= RT.Count (report.Renders) then
                  Next (Render_Summary);
               else
                  reportItem := reportItem + 1;
                  declare V : constant RT.Record_Value := RT.Item (report.Renders, reportItem);
                  begin
                     CuBit.Messages.debugPrint
                       ("COMPOSITOR-RENDER: kind=" & Decimal (RT.Phase'Pos (V.Kind) + 1) &
                        " output=" & Decimal (Unsigned_64 (V.Output_ID)) &
                        " buffer=" & Decimal (V.Buffer) & " writer_epoch=" & Decimal (V.Writer_Epoch) &
                        " writer_serial=" & Decimal (V.Writer_Serial) & " surface=" & Decimal (V.Surface) &
                        " source_epoch=" & Decimal (V.Source_Epoch) & " source_ticket=" & Decimal (V.Source_Ticket) &
                        " session=" & Decimal (V.Session) & " frame=" & Decimal (V.Frame) &
                        " observed_us=" & Decimal (V.Observed) & LF);
                  end;
                  Written := True;
               end if;
            when Render_Summary =>
               if RT.Count (report.Renders) > 0 or else RT.Invalid (report.Renders) > 0 or else
                 RT.Lost (report.Renders) > 0 or else RT.Unsupported (report.Renders) > 0
               then
                  CuBit.Messages.debugPrint
                    ("COMPOSITOR-RENDER-STATS: count=" & Decimal (Unsigned_64 (RT.Count (report.Renders))) &
                     " invalid=" & Decimal (Unsigned_64 (RT.Invalid (report.Renders))) &
                     " dropped=" & Decimal (Unsigned_64 (RT.Lost (report.Renders))) &
                     " unsupported=" & Decimal (Unsigned_64 (RT.Unsupported (report.Renders))) & LF);
                  Written := True;
               end if;
               Next (Graphics_Line);
            when Graphics_Line =>
               CuBit.Graphics_Metrics_IO.Publish
                 (GM.Desktop_Staging, report.Staging, stagingReporter);
               Next (Report_Done);
            when Report_Done =>
               null;
         end case;
      end loop;
   end writeReportLine;

   --  Housekeeping slice, at the end of a loop turn: report lines while no
   --  work is pending (a nonblocking activity check before each line), for
   --  at most Housekeeping_Slice_Us.
   procedure runHousekeeping is
      Started : Unsigned_64;
      Wrote : Boolean := False;
   begin
      if reportStep = Report_Done then return; end if;
      Started := dispatchNow;
      while reportStep /= Report_Done loop
         exit when Wait_For_Activity_Until (0) /= Deadline_Reached;
         writeReportLine;
         Wrote := True;
         declare Spent : constant Compositor_Elapsed.Sample :=
           Compositor_Elapsed.Measure (Started, dispatchNow);
         begin
            exit when not Spent.Valid or else Spent.Microseconds >= Housekeeping_Slice_Us;
         end;
      end loop;
      --  As before, Diagnostic_Output measures the timing builds' text.
      if Wrote and then Desktop_Timing_Policy.Enabled and then DM.Enabled and then not DM.Disabled then
         DM.Record_Stage (Compositor_Stage_Metrics.Diagnostic_Output, Started, dispatchNow);
      end if;
   end runHousekeeping;

   --  The period boundary: capture the report and reset the period's
   --  counters and traces. Cheap (copies of bounded records, no text).
   procedure capturePeriod (Event_Busy, Input_Resync : Unsigned_64) is
   begin
      if reportStep /= Report_Done then
         --  Housekeeping never found a quiet moment for the whole period.
         while reportStep /= Report_Done loop writeReportLine; end loop;
         if reportsForced < Unsigned_64'Last then reportsForced := reportsForced + 1; end if;
      end if;
      report.Counters :=
        (Events => statsEvents, Keyboard => statsKeyboardEvents, Mouse => statsMouseEvents,
         Buttons => statsButtonTransitions, Wheel => statsWheelEvents,
         Event_Busy => Event_Busy, Input_Resync => Input_Resync,
         Source_Gaps => statsSourceGaps, Source_Rejects => statsSourceRejects,
         Age_Max_Ms => statsSourceAgeMaxMs,
         Age_Avg_Ms => (if statsSourceAgeCount = 0 then 0 else statsSourceAgeSumMs / statsSourceAgeCount),
         Requests => statsRequests, Frames => statsFrames, Fast_Frames => statsFastFrames,
         Full_Frames => statsFullFrames, Present_Req => statsPresentReq, Input_Req => statsInputReq,
         Other_Req => statsOtherReq, Draw_Ms => statsDrawMs, Present_Ops => statsPresentOps,
         Completion_Ms => statsCompletionMs, Damage_Px => statsDamagePixels,
         Repair_Px => statsRepairPixels, Scene_Px => statsScenePixels,
         Cursor_X => Unsigned_64 (cursorX), Cursor_Y => Unsigned_64 (cursorY),
         Max_Frame_Us => statsMaxFrameUs, Max_Motion_Us => statsMaxMotionUs,
         Forced => reportsForced, Key_Repeats => statsKeyRepeats,
         Key_Repeats_Skipped => statsKeyRepeatsSkipped, Device_Repeats => statsDeviceRepeats);
      report.Stages := Timing;
      report.Stage_Invalid := Timing_Invalid;
      report.Stage_Dropped := Timing_Dropped;
      Timing := [others => TH.Empty];
      Timing_Invalid := [others => 0];
      Timing_Dropped := [others => 0];
      report.Frames := frameTrace; FT.Reset (frameTrace);
      report.Sources := sourceTrace; ST.Reset (sourceTrace);
      report.Inputs := inputDequeueTrace; IT.Reset (inputDequeueTrace);
      report.Renders := renderTrace; RT.Reset (renderTrace);
      report.GPU_Changed := False;
      for Class in Vulkan_Submission.Source_Class loop
         for Freed in Boolean loop
            report.Backings (Class, Freed) := Desktop_Compositor.Backing_Events (Class, Freed);
            if report.Backings (Class, Freed) /= reportedBackings (Class, Freed) then
               report.GPU_Changed := True;
               reportedBackings (Class, Freed) := report.Backings (Class, Freed);
            end if;
         end loop;
      end loop;
      for Cause in Desktop_Compositor.Retry_Cause loop
         report.GPU_Changed := report.GPU_Changed or else statsRetries (Cause) /= 0;
      end loop;
      report.Retries := statsRetries;
      statsRetries := [others => 0];
      report.Resident := Unsigned_64 (Desktop_Compositor.Resident_Sources);
      report.Uploads := Desktop_Compositor.Upload_Progress;
      report.Peak_Layers := Unsigned_64 (Desktop_Compositor.Peak_Scene_Layers);
      report.Placeholders := Unsigned_64 (Desktop_Compositor.Placeholder_Draws);
      if Desktop_Compositor.Placeholder_Draws /= reportedPlaceholders then
         -- Placeholders only follow a refused allocation after every idle
         -- source was evicted; say so once, then count it in the line.
         if reportedPlaceholders = 0 then
            debugPrint ("desktop: GPU source memory exhausted; surface drawn as placeholder" & LF);
         end if;
         reportedPlaceholders := Desktop_Compositor.Placeholder_Draws;
         report.GPU_Changed := True;
      end if;
      report.Staging := stagingCopies;
      reportStep := Stats_Line;
      reportItem := 0;
   end capturePeriod;

   type Turn_Work is record
      Events, Requests, Presents : Unsigned_64 := 0;
   end record;
   turnStartedUs : Unsigned_64 := 0;
   turnWork : Turn_Work;

   procedure maybePrintStats is
      now : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds;
      eventDrops : Unsigned_64;
      eventDropsThisPeriod : Unsigned_64 := 0;
      inputOverflowsThisPeriod : Unsigned_64 := 0;
   begin
      if now = Unsigned_64'Last then
         return;
      end if;

      if statsStartMs = 0 then
         statsStartMs := now;
         return;
      end if;

      if now < statsStartMs or else now - statsStartMs < 1000 then
         return;
      end if;
      --  This process's mailbox drops (its readiness page).
      eventDrops := CuBit.System_Facts.Event_Drops;
      DI.Observe_Drops (Input_Diagnostic, eventDrops);

      if eventDrops >= lastEventDrops then
         eventDropsThisPeriod := eventDrops - lastEventDrops;
      else
         --  Unsigned telemetry wrapped between observations.
         eventDropsThisPeriod := eventDrops;
      end if;
      lastEventDrops := eventDrops;

      if inputQueueOverflows >= lastInputQueueOverflows then
         inputOverflowsThisPeriod :=
           inputQueueOverflows - lastInputQueueOverflows;
      else
         inputOverflowsThisPeriod := inputQueueOverflows;
      end if;
      lastInputQueueOverflows := inputQueueOverflows;

      capturePeriod (eventDropsThisPeriod, inputOverflowsThisPeriod);
      if Desktop_Timing_Policy.Enabled then
         declare
            Calls : constant Unsigned_64 := CuBit.System_Facts.Thread_System_Calls;
         begin
            debugPrint ("DESKTOP-CALLS: calls=" &
              Decimal (Calls - lastThreadCalls - reportCalls) &
              " report_calls=" & Decimal (reportCalls) &
              " frames=" & Decimal (statsPresentOps) & " requests=" & Decimal (statsRequests) &
              " present_requests=" & Decimal (statsPresentReq) & " input_requests=" &
              Decimal (statsInputReq) & " events=" & Decimal (statsEvents) & LF);
            lastThreadCalls := Calls;
            reportCalls := 0;
            declare
               Line : String (1 .. 400) := [others => ' '];
               Used : Natural := 0;
            begin
               for P in Call_Phase loop
                  declare Item : constant String := " " & phaseName (P) & "=" & Decimal (phaseCalls (P));
                  begin
                     Line (Used + 1 .. Used + Item'Length) := Item;
                     Used := Used + Item'Length;
                  end;
               end loop;
               debugPrint ("DESKTOP-CALL-PHASES:" & Line (1 .. Used) & LF);
               --  Where the period's drawing time went, by path: pixels/us.
               declare
                  T : Desktop_Path_Timing.Frame_Paths;
                  Frames : Unsigned_64;
                  Text : String (1 .. 1024);
                  N : Natural := 0;
                  procedure Add (Item : String) is
                  begin
                     if N + Item'Length <= Text'Length then
                        Text (N + 1 .. N + Item'Length) := Item;
                        N := N + Item'Length;
                     end if;
                  end Add;
               begin
                  Desktop_Path_Timing.Take_Period (T, Frames);
                  if Frames > 0 then
                     for P in Desktop_Path_Timing.Path loop
                        if T.Pixels (P) /= 0 or else T.Micros (P) /= 0 then
                           Add (" " & Desktop_Path_Timing.Name (P) & "=" & Decimal (T.Pixels (P)) &
                                "/" & Decimal (T.Micros (P)) &
                                (if T.Items (P) /= 0 then "/" & Decimal (T.Items (P)) else ""));
                        end if;
                     end loop;
                     for R in Desktop_Path_Timing.Sampler_Reason loop
                        if T.Sampler_Pixels (R) /= 0 then
                           Add (" sampler_" & Desktop_Path_Timing.Name (R) & "_px=" & Decimal (T.Sampler_Pixels (R)));
                        end if;
                     end loop;
                     debugPrint ("DESKTOP-PATHS: frames=" & Decimal (Frames) & " total_us=" &
                                 Decimal (T.Total_Micros) & " other_us=" & Decimal (T.Other_Micros) &
                                 " overdraw_px=" & Decimal (T.Overdraw_Pixels) & " (px/us)" &
                                 Text (1 .. N) & LF);
                  end if;
               end;
               phaseCalls := [others => 0];
               --  By call number: "phase number:count ...".
               for P in Call_Phase loop
                  declare
                     Sites : String (1 .. 1024);
                     Count : Natural := 0;
                  begin
                     for N in CuBit.Call_Census.Number loop
                        if phaseCensus (P) (N) /= 0 then
                           declare
                              Item : constant String :=
                                " " & Decimal (Unsigned_64 (N)) & ":" & Decimal (phaseCensus (P) (N));
                           begin
                              if Count + Item'Length <= Sites'Length then
                                 Sites (Count + 1 .. Count + Item'Length) := Item;
                                 Count := Count + Item'Length;
                              end if;
                           end;
                        end if;
                     end loop;
                     if Count /= 0 then
                        debugPrint ("DESKTOP-CALL-SITES: phase=" & phaseName (P) &
                                    Sites (1 .. Count) & LF);
                     end if;
                  end;
               end loop;
               phaseCensus := [others => [others => 0]];
            end;
         end;
      end if;

      -- Reuse the existing reporting clock. The store sums Counter deltas;
      -- submit each interval once, before resetting the local work counters.
      if DM.Enabled and then not DM.Disabled and then
        now < Unsigned_64'Last / 1000 and then
        (statsScenePixels > 0 or else statsRepairPixels > 0)
      then
         DM.Record_Work (Compositor_Work_Metrics.Scene_Pixels, statsScenePixels, now * 1000);
         DM.Record_Work (Compositor_Work_Metrics.Repair_Pixels, statsRepairPixels, now * 1000);
      end if;
      statsStartMs := now;
      statsEvents := 0;
      statsKeyboardEvents := 0;
      statsKeyRepeats := 0;
      statsKeyRepeatsSkipped := 0;
      statsDeviceRepeats := 0;
      statsMouseEvents := 0;
      statsButtonTransitions := 0;
      statsWheelEvents := 0;
      statsRequests := 0;
      statsFrames := 0;
      statsFastFrames := 0;
      statsFullFrames := 0;
      statsPresentReq := 0;
      statsInputReq := 0;
      statsOtherReq := 0;
      statsDrawMs := 0;
      statsPresentOps := 0;
      statsCompletionMs := 0;
      statsDamagePixels := 0;
      statsRepairPixels := 0;
      statsScenePixels := 0;
      statsSourceGaps := 0;
      statsSourceRejects := 0;
      statsMaxFrameUs := 0;
      statsMaxMotionUs := 0;
      statsSourceAgeMaxMs := 0;
      statsSourceAgeSumMs := 0;
      statsSourceAgeCount := 0;
   end maybePrintStats;

   procedure tracePointer
      (label : String;
       a, b, c : Unsigned_64 := 0)
   is
   begin
      if inputTraceBudget = 0 then
         return;
      end if;

      inputTraceBudget := inputTraceBudget - 1;
      debugPrint ("desktop: ptr " & label & " " & Decimal (a) &
        " " & Decimal (b) & " " & Decimal (c) & LF);
   end tracePointer;

   --  GET_TIME's clock from the published page: no system call where the
   --  kernel publishes it (an invariant TSC).
   function nowMs return Unsigned_64 is
   begin
      return CuBit.Published_Clock.Milliseconds;
   end nowMs;

   function nowMonotonic return Desktop_Trust_Domains.Monotonic_Ms is
     (Desktop_Trust_Domains.Monotonic_Ms (nowMs));

   procedure fillRect (x, y, w, h : Natural; color : Unsigned_32;
                       Use_Compositor : Boolean := True);

   procedure putPixel (x, y : Natural; color : Unsigned_32) is
      offset : Storage_Offset;
   begin
      if nativeOutputPass then
         -- Deferred output must capture pixels; readback overwrites CPU writes.
         -- Keep synchronous software pixel drawing local.
         fillRect (x, y, 1, 1, color,
                   Use_Compositor => Desktop_Compositor.Full_Output);
         return;
      end if;
      if x < fbWidth and then y < fbHeight then
         offset := Storage_Offset (y * fbPitch + x * 4);
         if clipEnabled and then
            (x < clipRect.x or else y < clipRect.y or else
             x >= clipRect.x + clipRect.w or else
             y >= clipRect.y + clipRect.h)
         then
            return;
         end if;

         if drawingBackBuffer then
            declare
               pixel : Unsigned_32 with
                  Import, Address => backBufferAddr + offset;
            begin
               pixel := color;
            end;
         elsif backBufferAddr /= System.Null_Address then
            declare
               pixel : Unsigned_32 with
                  Import, Address => backBufferAddr + offset;
            begin
               pixel := color;
            end;
         else
            --  No display buffer is attached yet. This should only happen if
            --  desktop.svc was started before display.svc or grant setup
            --  failed; keep the compositor alive so bring-up remains debuggable.
            null;
         end if;
      end if;
   end putPixel;

   function readBackPixel (x, y : Natural) return Unsigned_32 is
      offset : Storage_Offset;
   begin
      if backBufferAddr = System.Null_Address or else
         x >= fbWidth or else y >= fbHeight
      then
         return 0;
      end if;

      offset := Storage_Offset (y * fbPitch + x * 4);
      declare
         pixel : Unsigned_32 with
            Import, Address => backBufferAddr + offset;
      begin
         return pixel;
      end;
   end readBackPixel;

   procedure writeBackPixel (x, y : Natural; color : Unsigned_32) is
      offset : Storage_Offset;
   begin
      if backBufferAddr = System.Null_Address or else
         x >= fbWidth or else y >= fbHeight
      then
         return;
      end if;

      offset := Storage_Offset (y * fbPitch + x * 4);
      declare
         pixel : Unsigned_32 with
            Import, Address => backBufferAddr + offset;
      begin
         pixel := color;
      end;
   end writeBackPixel;

   function cursorAsset return Desktop_Cursors.Cursor_ID is
   begin
      case cursorStyle is
         when POINTER_DEFAULT =>
            return Desktop_Cursors.Arrow;
         when POINTER_TEXT =>
            return Desktop_Cursors.Text;
         when POINTER_RESIZE_HORIZONTAL =>
            return Desktop_Cursors.Horizontal_Resize;
         when POINTER_RESIZE_VERTICAL =>
            return Desktop_Cursors.Vertical_Resize;
         when POINTER_RESIZE_DIAGONAL =>
            return Desktop_Cursors.Diagonal_Resize;
      end case;
   end cursorAsset;

   function cursorWidth return Positive is
     (Desktop_Cursors.Metadata (cursorAsset).Width);

   function cursorHeight return Positive is
     (Desktop_Cursors.Metadata (cursorAsset).Height);

   function isEmpty (r : Rect) return Boolean is
   begin
      return r.w = 0 or else r.h = 0;
   end isEmpty;

   function clampRect (r : Rect) return Rect is
      x2 : Natural := r.x + r.w;
      y2 : Natural := r.y + r.h;
   begin
      if r.w = 0 or else r.h = 0 or else
         r.x >= fbWidth or else r.y >= fbHeight
      then
         return (others => 0);
      end if;

      if x2 > fbWidth then
         x2 := fbWidth;
      end if;
      if y2 > fbHeight then
         y2 := fbHeight;
      end if;

      return (x => r.x, y => r.y, w => x2 - r.x, h => y2 - r.y);
   end clampRect;

   function cursorShape return DG.Logical_Rectangle is
      M : constant Desktop_Cursors.Cursor_Metadata := Desktop_Cursors.Metadata (cursorAsset);
      Shape : constant Compositor_Cursor.Plan := Compositor_Cursor.Build
        ((DG.Logical_Coordinate (cursorX), DG.Logical_Coordinate (cursorY)),
         M.Width, M.Height, M.Hotspot_X, M.Hotspot_Y);
   begin
      if not Shape.Valid then exitCompositor (1); end if;
      return Shape.Surface;
   end cursorShape;

   function cursorOriginX return Integer is (Integer (cursorShape.Left));
   function cursorOriginY return Integer is (Integer (cursorShape.Top));

   function cursorRect return Rect is
      originX : constant Integer := cursorOriginX;
      originY : constant Integer := cursorOriginY;
      left : constant Natural := Natural (Integer'Max (0, originX));
      top : constant Natural := Natural (Integer'Max (0, originY));
      right : constant Natural := Natural'Min
        (fbWidth,
         Natural (Integer'Max (0, originX + Integer (cursorWidth))));
      bottom : constant Natural := Natural'Min
        (fbHeight,
         Natural (Integer'Max (0, originY + Integer (cursorHeight))));
   begin
      if right <= left or else bottom <= top then
         return (others => 0);
      end if;
      return (x => left, y => top, w => right - left, h => bottom - top);
   end cursorRect;

   function taskbarY return Natural is
      Bounds : constant Rect := primaryBounds;
   begin
      if Bounds.h > TASKBAR_H then
         return Bounds.y + Bounds.h - TASKBAR_H;
      else
         return Bounds.y;
      end if;
   end taskbarY;

   function taskbarRect return Rect is
     (primaryBounds.x, taskbarY, primaryBounds.w, TASKBAR_H);

   function launchButtonRect return Rect is
   begin
      return clampRect ((x => primaryBounds.x + DBS.Bar_Inset, y => taskbarY + DBS.Button_Top,
                         w => DBS.Apps_Width, h => DBS.Button_Height));
   end launchButtonRect;

   function launchMenuRect return Rect is
      y : Natural := 0;
   begin
      if taskbarY > MENU_H then
         y := taskbarY - MENU_H;
      end if;

      return clampRect ((x => primaryBounds.x + 6, y => y,
                         w => MENU_W, h => MENU_H));
   end launchMenuRect;

   --  A top row: a category (1 .. launchRows), then Restart... and Shut
   --  Down... under the separator.
   function launchItemRect (row : Natural) return Rect is
      menu : constant Rect := launchMenuRect;
      y    : Natural;
   begin
      if isEmpty (menu) or else row = 0 or else menu.w <= 16 then
         return (others => 0);
      end if;

      if row in launchRestartRow | launchShutDownRow then
         y := menu.y + LAUNCH_FIRST_Y + launchRows * LAUNCH_STEP - 2 + 8
              + (row - launchRestartRow) * LAUNCH_STEP;
      elsif row <= launchRows then
         y := menu.y + LAUNCH_FIRST_Y + (row - 1) * LAUNCH_STEP;
      else
         return (others => 0);
      end if;

      return clampRect ((x => menu.x + 8, y => y,
                         w => menu.w - 16, h => 30));
   end launchItemRect;

   --  The open category's submenu, beside its row and kept on the output
   --  above the taskbar (Client_Popup_Layout).
   function launchSubmenuRect return Rect is
      package PL renames Client_Popup_Layout;
      menu : constant Rect := launchMenuRect;
      open : constant Natural := launchMenuState.Open;
      items : constant Natural := LM.Items (launchMenu, open);
      row : constant Rect := launchItemRect (open);
      areaHeight : constant Natural :=
        (if taskbarY > primaryBounds.y then taskbarY - primaryBounds.y else primaryBounds.h);
      placed : PL.Box;
   begin
      if not launchMenuOpen or else open = 0 or else items = 0 or else isEmpty (menu) or else isEmpty (row) then
         return (others => 0);
      end if;
      placed := PL.Place_Beside
        ((Natural'Min (menu.x, PL.MAXIMUM_COORDINATE), Natural'Min (menu.y, PL.MAXIMUM_COORDINATE),
          Natural'Min (menu.w, PL.MAXIMUM_COORDINATE), Natural'Min (menu.h, PL.MAXIMUM_COORDINATE)),
         Natural'Min ((if row.y > SUBMENU_PAD then row.y - SUBMENU_PAD else row.y), PL.MAXIMUM_COORDINATE),
         MENU_W, 2 * SUBMENU_PAD + items * LAUNCH_STEP - 4,
         (Natural'Min (primaryBounds.x, PL.MAXIMUM_COORDINATE), Natural'Min (primaryBounds.y, PL.MAXIMUM_COORDINATE),
          Natural'Min (primaryBounds.w, PL.MAXIMUM_COORDINATE), Natural'Min (areaHeight, PL.MAXIMUM_COORDINATE)));
      return clampRect ((x => placed.X, y => placed.Y, w => placed.W, h => placed.H));
   end launchSubmenuRect;

   function launchSubItemRect (index : Natural) return Rect is
      sub : constant Rect := launchSubmenuRect;
   begin
      if isEmpty (sub) or else index = 0 or else sub.w <= 16 then
         return (others => 0);
      end if;
      return clampRect ((x => sub.x + 8, y => sub.y + SUBMENU_PAD + (index - 1) * LAUNCH_STEP,
                         w => sub.w - 16, h => 30));
   end launchSubItemRect;

   LAUNCH_ZONE_W      : constant Natural := 176;
   LAUNCH_ZONE_HDR_H  : constant Natural := 24;
   LAUNCH_ZONE_ROW_H  : constant Natural := 28;

   function launchZoneMenuRect return Rect is
      sub   : constant Rect := launchSubmenuRect;
      anchor : constant Rect := launchSubItemRect (launchZoneSubItem);
      cnt   : constant Natural := Desktop_Trust_Domains.Launchable_Zone_Count;
      h     : Natural;
      x, y  : Natural;
      pb    : constant Rect := primaryBounds;
   begin
      if not launchMenuOpen or else not launchZoneOpen or else cnt = 0
        or else isEmpty (sub) or else isEmpty (anchor)
      then
         return (others => 0);
      end if;
      h := LAUNCH_ZONE_HDR_H + cnt * LAUNCH_ZONE_ROW_H + 8;
      x := sub.x + sub.w + 2;
      if x + LAUNCH_ZONE_W > pb.x + pb.w then
         if sub.x > pb.x + LAUNCH_ZONE_W + 2 then
            x := sub.x - LAUNCH_ZONE_W - 2;
         elsif pb.w > LAUNCH_ZONE_W then
            x := pb.x + pb.w - LAUNCH_ZONE_W;
         else
            x := pb.x;
         end if;
      end if;
      y := anchor.y;
      if y + h > pb.y + pb.h then
         if pb.y + pb.h > h + TASKBAR_H then
            y := pb.y + pb.h - TASKBAR_H - h;
         else
            y := pb.y;
         end if;
      end if;
      return clampRect ((x => x, y => y, w => LAUNCH_ZONE_W, h => h));
   end launchZoneMenuRect;

   function launchZoneItemRect (index : Natural) return Rect is
      zm : constant Rect := launchZoneMenuRect;
   begin
      if isEmpty (zm) or else index = 0 or else zm.w <= 12 then
         return (others => 0);
      end if;
      return clampRect
        ((x => zm.x + 6,
          y => zm.y + LAUNCH_ZONE_HDR_H + (index - 1) * LAUNCH_ZONE_ROW_H,
          w => zm.w - 12,
          h => LAUNCH_ZONE_ROW_H - 2));
   end launchZoneItemRect;

   --  Everything the open menu covers (for damage).
   function launchMenuArea return Rect is
      menu : constant Rect := launchMenuRect;
      sub  : constant Rect := launchSubmenuRect;
      zm   : constant Rect := launchZoneMenuRect;
      function join (a, b : Rect) return Rect is
         left, top, right, bottom : Natural;
      begin
         if isEmpty (b) then
            return a;
         elsif isEmpty (a) then
            return b;
         end if;
         left := Natural'Min (a.x, b.x);
         top := Natural'Min (a.y, b.y);
         right := Natural'Max (a.x + a.w, b.x + b.w);
         bottom := Natural'Max (a.y + a.h, b.y + b.h);
         return (x => left, y => top, w => right - left, h => bottom - top);
      end join;
   begin
      return join (join (menu, sub), zm);
   end launchMenuArea;

   function launchSeparatorRect return Rect is
      menu : constant Rect := launchMenuRect;
      y    : Natural := 0;
   begin
      if isEmpty (menu) or else menu.w <= 24 then
         return (others => 0);
      end if;
      y := menu.y + LAUNCH_FIRST_Y + launchRows * LAUNCH_STEP - 2;
      return clampRect ((x => menu.x + 12, y => y,
                         w => menu.w - 24, h => 1));
   end launchSeparatorRect;

   function uiTextWidth (s : String; face : CuBit.Fonts.Face := CuBit.Fonts.Sans) return Natural;
   function fitText (s : String; width : Natural;
                     face : CuBit.Fonts.Face := CuBit.Fonts.Sans) return String;
   function surfaceTitle (s : Surface) return String;
   --  Whether the notification toast shows (defined with the drawing).
   function toastShown return Boolean;
   --  The tooltip, drawn over everything (defined with its targets).
   procedure drawTooltip;
   --  Holding Super: the environment's keycaps over Desktop's controls.
   procedure drawSuperHints;
   function superHintsShown return Boolean;

   package SK renames Desktop_Super_Keys;
   package UIK renames CuBit.Keys;
   package MR renames CuBit.UI.Modifier_Reveal;
   superKeys : SK.Map.Keymap;
   superKeysLoaded : Boolean := False;
   superReveal : MR.State;
   superShown : Boolean := False;
   SUPER_ONLY : constant UIK.Modifier_Set := [UIK.Super => True, others => False];
   --  Gap between a hint and the control under it.
   SUPER_HINT_GAP : constant := CuBit.UI_Metrics.Space_S;
   --  The taskbar's hint sits over its first task button's width.
   SUPER_TASK_ANCHOR : constant := 10 * CuBit.UI_Metrics.Base_Em;

   procedure loadSuperKeys is
      refused : Natural;
   begin
      if not superKeysLoaded then
         SK.Map.Load (superKeys, SK.Defaults, refused);
         superKeysLoaded := True;
         if refused > 0 then
            debugPrint ("desktop: " & Decimal (Unsigned_64 (refused)) & " Super keys conflict" & LF);
         end if;
      end if;
   end loadSuperKeys;

   --  UI-061 (defined after the tooltips): the task buttons' hover card,
   --  its box for the tip system, a change in what it shows, and procmgr's
   --  answer about a window's owner.
   procedure drawTaskCard;
   function cardTipBox (First : DT.Window_Slot) return Rect;
   procedure cardContentChanged;
   procedure applyDescribe (A : Desktop_App_Describe.Answer);

   --  The Deskbar's task buttons (Desktop_Task_Groups): one per app, in
   --  the order its first window opened, whatever the stacking.
   function taskWindows return TG.Windows is
      W : TG.Windows (0 .. TG.Window_Slot (surfaceLast));
   begin
      for I in store.Surfaces'Range loop
         W (TG.Window_Slot (I)) :=
           (Present   => store.Surfaces (I).used and then
                         (store.Surfaces (I).flags and SURFACE_FLAG_WINDOW) /= 0 and then
                         Desktop_Trust_Domains.Surface_Visible (store.Surfaces (I).ownerDomain),
            Key       => store.Surfaces (I).appKey,
            Order     => store.Surfaces (I).taskOrder,
            Minimized => store.Surfaces (I).minimized,
            Focused   => store.Surfaces (I).id = focusSurface);
      end loop;
      return W;
   end taskWindows;

   function taskModel (W : TG.Windows) return TG.Model is
      M : TG.Model (W'Last, TG.Group_Index (W'Length));
   begin
      TG.Build (W, M);
      return M;
   end taskModel;

   --  The group of app Key (0 if it has no window).
   function groupOfKey (M : TG.Model; Key : TG.Group_Key) return TG.Group_Count is
   begin
      for G in 1 .. M.Count loop
         if M.Groups (G).Key = Key then
            return G;
         end if;
      end loop;
      return 0;
   end groupOfKey;

   --  What the status button shows (Desktop_Status_Items): an item only
   --  while Desktop holds the granted service behind it. Volume: the mixer
   --  (Desktop's "mixer" startup handle) answered. Network, Bluetooth,
   --  Battery, Power_Profile and Brightness have no service yet.
   --  Wired and Wi-Fi: while netmgr reports an Ethernet interface, and
   --  while a Wi-Fi adapter is bound to wifi.svc (Desktop_Network_Model).
   --  Battery: while power.svc (Desktop's "power-sources" handle) reports
   --  a battery (Desktop_Power_Refresh, PWR-004).
   --  Screen_Capture: for Desktop_Capture_Policy.Mark_Ms after each
   --  display-capture copy (who is acting: the remote session).
   function batteryShown return Boolean is (powerHave and then Desktop_Power_Text.Shown (powerSummary));

   function statusShown return DSI.Presence is
     ([DSI.Volume => masterAudio.Available,
       DSI.Battery => batteryShown,
       DSI.Wired => DNM.Wired_Present (netHave, netReport),
       DSI.Wifi => DNM.Wifi_Present (wifiHave, wifiReport),
       DSI.Screen_Capture => Desktop_Capture.Marked,
       others => False]);

   --  The Deskbar CPU grid + RAM gauge monitor (native CuBit.UI widgets;
   --  click opens Settings > Power).
   function cpuMonitorCount return Natural is
     (if cpuCount > 0 then Natural'Min (cpuCount, DLB.Maximum_Grid_CPUs)
      elsif cpuAll.Known then 1
      else 0);

   function cpuGroupWidth return Natural is
     (if not cpuAll.Known or else cpuMonitorCount = 0 then 0
      else CuBit.UI.Measure_Activity_Grid (cpuMonitorCount));

   function ramGroupWidth return Natural is
     (if not memoryKnown then 0
      else CuBit.UI.Measure_Level_Meter);

   function loadBarsWidth return Natural is
      cw : constant Natural := cpuGroupWidth;
      rw : constant Natural := ramGroupWidth;
   begin
      if cw = 0 and then rw = 0 then
         return 0;
      elsif cw > 0 and then rw > 0 then
         return cw + DLB.Group_Gap + rw + DBS.Status_Item_Gap;
      else
         return cw + rw + DBS.Status_Item_Gap;
      end if;
   end loadBarsWidth;

   --  The panel's System section: while the CPU-times page is readable.
   function systemShown return Boolean is (cpuCount > 0);

   --  The status button: notification count (when unread), the load
   --  bars, the shown items, then the clock.
   function statusWidth return Natural is
     (2 * DBS.Status_Padding +
      (if DN.Unread (notifications) > 0 then DBS.Badge_Size + DBS.Status_Item_Gap else 0) +
      loadBarsWidth +
      DSI.Count (statusShown) * (Desktop_Icons.ICON_SIZE + DBS.Status_Item_Gap) +
      uiTextWidth ("00:00"));

   function statusRect return Rect is
      width : constant Natural := statusWidth;
   begin
      if primaryBounds.w < width + 2 * DBS.Bar_Inset then
         return (others => 0);
      end if;
      return clampRect
        ((x => primaryBounds.x + primaryBounds.w - DBS.Bar_Inset - width,
          y => taskbarY + DBS.Status_Top, w => width, h => DBS.Status_Height));
   end statusRect;

   function loadMonitorStartX (r : Rect) return Natural is
     (r.x + DBS.Status_Padding +
      (if DN.Unread (notifications) > 0 then DBS.Badge_Size + DBS.Status_Item_Gap else 0));

   function cpuMonitorRect return Rect is
      r  : constant Rect := statusRect;
      cw : constant Natural := cpuGroupWidth;
   begin
      if isEmpty (r) or else cw = 0 then
         return (others => 0);
      end if;
      return (x => loadMonitorStartX (r), y => r.y + 1, w => cw,
              h => (if r.h > 2 then r.h - 2 else r.h));
   end cpuMonitorRect;

   function ramMonitorRect return Rect is
      r  : constant Rect := statusRect;
      cw : constant Natural := cpuGroupWidth;
      rw : constant Natural := ramGroupWidth;
      x0 : constant Natural :=
        loadMonitorStartX (r) + (if cw > 0 then cw + DLB.Group_Gap else 0);
   begin
      if isEmpty (r) or else rw = 0 then
         return (others => 0);
      end if;
      return (x => x0, y => r.y + 1, w => rw,
              h => (if r.h > 2 then r.h - 2 else r.h));
   end ramMonitorRect;

   function loadMonitorRect return Rect is
      cR : constant Rect := cpuMonitorRect;
      mR : constant Rect := ramMonitorRect;
   begin
      if isEmpty (cR) then
         return mR;
      elsif isEmpty (mR) then
         return cR;
      else
         return (x => cR.x, y => cR.y, w => (mR.x + mR.w) - cR.x, h => cR.h);
      end if;
   end loadMonitorRect;

   function seatChipRect return Rect;
   function agentPillRect return Rect;
   function ambientZoneChipRect return Rect;
   function rightTrayRect return Rect;

   --  Task buttons share the bar between Apps (and its separator) and the
   --  leftmost right-side Deskbar chip (ambient zone/flash, Agent pill, Seat
   --  chip, or status button).
   function taskAreaLeft return Natural is
     (primaryBounds.x + DBS.Bar_Inset + DBS.Apps_Width + 2 * DBS.Separator_Margin + 1);
   function taskAreaRight return Natural is
      rightEdge : Natural := statusRect.x;
      sR : constant Rect := seatChipRect;
      aR : constant Rect := agentPillRect;
      zR : constant Rect := ambientZoneChipRect;
   begin
      if not isEmpty (sR) and then sR.x < rightEdge then
         rightEdge := sR.x;
      end if;
      if not isEmpty (aR) and then aR.x < rightEdge then
         rightEdge := aR.x;
      end if;
      if not isEmpty (zR) and then zR.x < rightEdge then
         rightEdge := zR.x;
      end if;
      if rightEdge > taskAreaLeft + DBS.Button_Gap then
         return rightEdge - DBS.Button_Gap;
      else
         return taskAreaLeft;
      end if;
   end taskAreaRight;

   --  What a task button says (UI-061): the app's name, never a window's
   --  title, so no window can name its button after another app. The
   --  manifest's declared name once procmgr has answered, else the
   --  launcher entry's label; with neither, the manifest identity; nothing
   --  (the icon alone) until procmgr answers, then "Unknown app".
   function taskLabel (S : Surface) return String is
     (if S.appLabelLength > 0 then S.appLabel (1 .. S.appLabelLength)
      elsif S.appIdentityLength > 0 then S.appIdentity (1 .. S.appIdentityLength)
      elsif S.described then "Unknown app"
      else "");

   --  Each window's label width, measured where it changed.
   procedure measureTaskLabels is
   begin
      for I in store.Surfaces'Range loop
         if store.Surfaces (I).used and then not store.Surfaces (I).labelsMeasured then
            --  In the emphasis face, the wider one a label is drawn in
            --  (the focused window's button), so focus never resizes it.
            store.Surfaces (I).appLabelWidth :=
              uiTextWidth (taskLabel (store.Surfaces (I)), CuBit.Fonts.Sans_Semibold);
            store.Surfaces (I).labelsMeasured := True;
         end if;
      end loop;
   end measureTaskLabels;

   --  A group's button as wide as its content (as drawTaskButtons lays it
   --  out): icon, the app's name (taskLabel), the count badge, padding;
   --  between Task_Minimum and Task_Maximum.
   function taskContentWidth (G : TG.Group) return DBL.Button_Width_Range is
      S : Surface renames store.Surfaces (SurfaceIndex (G.First));
      label : constant Natural := S.appLabelWidth;
   begin
      return Natural'Max
        (DBS.Task_Minimum,
         Natural'Min
           (DBS.Task_Maximum,
            DBS.Icon_Left + Desktop_Icons.ICON_SIZE + DBS.Icon_Label_Gap + label +
            (if G.Members > 1 then DBS.Count_Gap + DBS.Count_Width else 0) + DBS.Label_Right));
   end taskContentWidth;

   --  A task button that shows only its app's icon: the last step before
   --  buttons no longer fit.
   TASK_ICON_ONLY : constant := DBS.Icon_Left + Desktop_Icons.ICON_SIZE + DBS.Icon_Left;

   --  Every task button's place on the bar (Desktop_Deskbar_Layout.Spans):
   --  content-wide, shrinking to Task_Minimum with their labels cut when
   --  crowded, then to icons only when even that does not fit.
   --  W and M: the table's windows and their model, computed once by the
   --  caller, which then places every button from these spans (placeRect).
   function spansOf (W : TG.Windows; M : TG.Model) return DBL.Span_List is
      left  : constant Natural := taskAreaLeft;
      right : constant Natural := taskAreaRight;
      wanted : DBL.Width_List (1 .. Natural (M.Count)) := [others => DBS.Task_Minimum];
      active : DBL.Button_Count := 0;
   begin
      if right <= left or else right > DBL.Max_Coordinate then
         return [1 .. Natural (M.Count) => (X => 0, W => 0)];
      end if;
      measureTaskLabels;
      for G in 1 .. M.Count loop
         declare
            P : constant TG.Group_Index := TG.Position (W, M, G);
         begin
            wanted (Natural (P)) := taskContentWidth (M.Groups (G));
            if M.Groups (G).Active then
               active := Natural (P);
            end if;
         end;
      end loop;
      declare
         readable : constant DBL.Span_List :=
           DBL.Spans (left, right, wanted, DBS.Task_Minimum, DBS.Button_Gap, active);
      begin
         if (for all P in readable'Range => readable (P).W /= 0) then
            return readable;
         end if;
         return DBL.Spans (left, right, wanted, TASK_ICON_ONLY, DBS.Button_Gap, active);
      end;
   end spansOf;

   --  The button at place P, of these spans.
   function placeRect (spans : DBL.Span_List; P : TG.Group_Index) return Rect is
      span : DBL.Span;
   begin
      if Natural (P) > spans'Last then
         return (others => 0);
      end if;
      span := spans (Natural (P));
      if span.W = 0 then
         return (others => 0);
      end if;
      return clampRect ((x => span.X, y => taskbarY + DBS.Button_Top,
                         w => span.W, h => DBS.Button_Height));
   end placeRect;


   --  A window's task button: its app's.
   function taskButtonRect (slot : SurfaceIndex) return Rect is
      W : constant TG.Windows := taskWindows;
      M : constant TG.Model := taskModel (W);
      G : constant TG.Group_Count := M.Of_Window (TG.Window_Slot (slot));
   begin
      if G = 0 then
         return (others => 0);
      end if;
      return placeRect (spansOf (W, M), TG.Position (W, M, G));
   end taskButtonRect;

   --  The Deskbar panel, right-aligned above the status button: a header
   --  (clock, date), quick settings (volume, do not disturb), then the
   --  newest notifications and a hint line.
   --  The network the passphrase field is open for (its place in the
   --  list; 0: none).
   function passphraseNetwork return Natural is
   begin
      if wifiJoin.Current = DNM.Entering_Passphrase then
         for N in 1 .. wifiNetworkCount loop
            if DNM.Same (wifiNetworks (N).Name, wifiJoin.Target) then
               return N;
            end if;
         end loop;
      end if;
      return 0;
   end passphraseNetwork;

   --  The interface the addressing editor is open for (its place in
   --  netmgr's report; 0: closed, or the interface went).
   function editorInterface return NMR.Record_Count is
   begin
      if addressEditor.Open and then netHave then
         for I in 1 .. netReport.Count loop
            if netReport.Interfaces (I).Name = addressEditor.Name then
               return I;
            end if;
         end loop;
      end if;
      return 0;
   end editorInterface;

   --  Everything but the notification rows.
   --  The Remote access section: while a remote session announced itself.
   function remoteShown return Boolean is
     (Desktop_Capture_Policy."/=" (Desktop_Capture.Session, Desktop_Capture_Policy.No_Session));

   function netLayout return DNR.Layout is
      Base_Layout : constant DNR.Layout :=
        DNR.Build (netReport, netHave, DNM.Wifi_Present (wifiHave, wifiReport), 0, 0, editorInterface, 0);
      Base_H : constant Natural :=
        Desktop_Status_Panel.Height (Base_Layout, 0, systemShown, remoteShown, batteryShown);
      Budget : constant Natural :=
        (if taskbarY > Base_H + 2 * DBS.Panel_Margin
         then taskbarY - Base_H - 2 * DBS.Panel_Margin else 0);
      Pass_Extra : constant Natural := (if passphraseNetwork /= 0 then DNR.Row_Height else 0);
      Net_Budget : constant Natural := (if Budget > Pass_Extra then Budget - Pass_Extra else 0);
      Fit_Nets : constant Natural :=
        Natural'Min (DNR.Visible_Networks, Natural'Max (1, Net_Budget / DNR.Row_Height));
   begin
      return DNR.Build (netReport, netHave, DNM.Wifi_Present (wifiHave, wifiReport), wifiNetworkCount,
                        passphraseNetwork, editorInterface, Fit_Nets);
   end netLayout;

   function panelFixedHeight return Natural is
     (Desktop_Status_Panel.Height (netLayout, 0, systemShown, remoteShown, batteryShown) - DBS.Panel_Row);

   --  The newest notifications, as many as fit above the taskbar.
   function panelNoteRows return Natural is
      fixed : constant Natural := panelFixedHeight;
      room : constant Natural :=
        (if taskbarY > fixed + 2 * DBS.Panel_Margin then taskbarY - fixed - 2 * DBS.Panel_Margin else 0);
   begin
      return Natural'Min (Natural'Min (Natural (DN.Length (notifications)), DBS.Panel_Visible_Notes),
                          room / DBS.Panel_Note_Row);
   end panelNoteRows;

   function panelHeight return Natural is
     (Desktop_Status_Panel.Height (netLayout, panelNoteRows, systemShown, remoteShown, batteryShown));

   --  Panel and toast share the right edge and width. Never collapse to an
   --  empty rect solely because a tall panel exceeds taskbarY - Panel_Margin
   --  (UI-063.1): clamp vertically to the available work area instead.
   function deskbarPopupRect (height : Natural) return Rect is
      right : constant Natural := primaryBounds.x + primaryBounds.w;
      avail : constant Natural :=
        (if taskbarY > DBS.Panel_Margin then taskbarY - DBS.Panel_Margin else 0);
      h     : constant Natural := Natural'Min (height, avail);
   begin
      if right < DBS.Panel_Width + DBS.Bar_Inset or else h = 0 then
         return (others => 0);
      end if;
      return clampRect ((x => right - DBS.Bar_Inset - DBS.Panel_Width,
                         y => taskbarY - DBS.Panel_Margin - h,
                         w => DBS.Panel_Width, h => h));
   end deskbarPopupRect;

   function panelRect return Rect is (deskbarPopupRect (panelHeight));
   function toastRect return Rect is (deskbarPopupRect (DBS.Toast_Height));

   --  How many windows the open list shows (its app's).
   function groupListMembers return TG.Window_Count is
      M : constant TG.Model := taskModel (taskWindows);
      G : constant TG.Group_Count := groupOfKey (M, groupListKey);
   begin
      return (if G = 0 then 0 else M.Groups (G).Members);
   end groupListMembers;

   --  One app's window list, above its button.
   function groupListRect return Rect is
      W : constant TG.Windows := taskWindows;
      M : constant TG.Model := taskModel (W);
      G : constant TG.Group_Count := groupOfKey (M, groupListKey);
      button : Rect;
      height, x : Natural;
   begin
      if not groupListOpen or else G = 0 then
         return (others => 0);
      end if;
      button := placeRect (spansOf (W, M), TG.Position (W, M, G));
      height := 2 * DBS.List_Padding + Natural (M.Groups (G).Members) * DBS.List_Row;
      if isEmpty (button) or else taskbarY < height + DBS.Panel_Margin then
         return (others => 0);
      end if;
      x := Natural'Min (button.x, primaryBounds.x + primaryBounds.w - DBS.Bar_Inset - DBS.List_Width);
      return clampRect ((x => x, y => taskbarY - DBS.Panel_Margin - height,
                         w => DBS.List_Width, h => height));
   end groupListRect;

   function groupListRowRect (row : TG.Window_Rank) return Rect is
     ((x => groupListRect.x + DBS.List_Padding,
       y => groupListRect.y + DBS.List_Padding + (Natural (row) - 1) * DBS.List_Row,
       w => (if groupListRect.w > 2 * DBS.List_Padding then groupListRect.w - 2 * DBS.List_Padding else 0),
       h => DBS.List_Row));

   function pointInRect (x, y : Natural; r : Rect) return Boolean is
   begin
      return not isEmpty (r) and then
         x >= r.x and then y >= r.y and then
         x < r.x + r.w and then y < r.y + r.h;
   end pointInRect;

   --  The top row under (x, y), 0 for none.
   function hitLaunchItem (x, y : Natural) return Natural is
   begin
      for row in 1 .. launchShutDownRow loop
         if pointInRect (x, y, launchItemRect (row)) then
            return row;
         end if;
      end loop;
      return 0;
   end hitLaunchItem;

   --  The open submenu's entry under (x, y), 0 for none.
   function hitLaunchSubItem (x, y : Natural) return Natural is
   begin
      for index in 1 .. LM.Items (launchMenu, launchMenuState.Open) loop
         if pointInRect (x, y, launchSubItemRect (index)) then
            return index;
         end if;
      end loop;
      return 0;
   end hitLaunchSubItem;

   function hitLaunchZoneItem (x, y : Natural) return Natural is
      cnt : constant Natural := Desktop_Trust_Domains.Launchable_Zone_Count;
   begin
      if not launchZoneOpen then
         return 0;
      end if;
      for I in 1 .. cnt loop
         if pointInRect (x, y, launchZoneItemRect (I)) then
            return I;
         end if;
      end loop;
      return 0;
   end hitLaunchZoneItem;

   --  The task button under (x, y): its app's first window, -1 for none.
   function hitTaskButton (x, y : Natural) return Integer is
      W : constant TG.Windows := taskWindows;
      M : constant TG.Model := taskModel (W);
      spans : constant DBL.Span_List := spansOf (W, M);
   begin
      if not pointInRect (x, y, taskbarRect) then
         return -1;
      end if;
      for G in 1 .. M.Count loop
         if pointInRect (x, y, placeRect (spans, TG.Position (W, M, G))) then
            return Integer (M.Groups (G).First);
         end if;
      end loop;
      return -1;
   end hitTaskButton;

   --  The window list row under (x, y), 0 for none.
   function hitGroupListRow (x, y : Natural) return TG.Window_Count is
   begin
      if not pointInRect (x, y, groupListRect) then
         return 0;
      end if;
      for R in 1 .. groupListMembers loop
         if pointInRect (x, y, groupListRowRect (R)) then
            return R;
         end if;
      end loop;
      return 0;
   end hitGroupListRow;

   function unionRect (a, b : Rect) return Rect is
      ax2 : constant Natural := a.x + a.w;
      ay2 : constant Natural := a.y + a.h;
      bx2 : constant Natural := b.x + b.w;
      by2 : constant Natural := b.y + b.h;
      x1  : Natural;
      y1  : Natural;
      x2  : Natural;
      y2  : Natural;
   begin
      if isEmpty (a) then
         return b;
      elsif isEmpty (b) then
         return a;
      end if;

      x1 := Natural'Min (a.x, b.x);
      y1 := Natural'Min (a.y, b.y);
      x2 := Natural'Max (ax2, bx2);
      y2 := Natural'Max (ay2, by2);
      return (x => x1, y => y1, w => x2 - x1, h => y2 - y1);
   end unionRect;

   function rectContains (outer, inner : Rect) return Boolean is
   begin
      return not isEmpty (outer) and then
         not isEmpty (inner) and then
         inner.x >= outer.x and then
         inner.y >= outer.y and then
         inner.x + inner.w <= outer.x + outer.w and then
         inner.y + inner.h <= outer.y + outer.h;
   end rectContains;

   function rectIntersects (a, b : Rect) return Boolean is
   begin
      return not isEmpty (a) and then
         not isEmpty (b) and then
         a.x < b.x + b.w and then
         b.x < a.x + a.w and then
         a.y < b.y + b.h and then
         b.y < a.y + a.h;
   end rectIntersects;

   --  Whether drawing into r (logical) can change any pixel of the current
   --  pass: inside the clip, and in a native output pass inside the
   --  output's damage. Drawing that cannot is skipped whole: a scene pass
   --  for a small damage rectangle used to walk every window's shadow
   --  pixel by pixel and lay out every text on the screen.
   function passSees (r : Rect) return Boolean is
     (repaintChecking or else
      (not isEmpty (r) and then
       (not clipEnabled or else rectIntersects (r, clipRect)) and then
       (not nativeOutputPass or else
          (declare Seen : constant DG.Physical_Rectangle := physicalClip (r);
           begin Seen.Left < Seen.Right and then Seen.Top < Seen.Bottom))));

   function inflateRect (r : Rect; amount : Natural) return Rect is
      x1 : Natural := r.x;
      y1 : Natural := r.y;
      x2 : Natural := r.x + r.w;
      y2 : Natural := r.y + r.h;
   begin
      if isEmpty (r) then
         return r;
      end if;

      if x1 > amount then
         x1 := x1 - amount;
      else
         x1 := 0;
      end if;

      if y1 > amount then
         y1 := y1 - amount;
      else
         y1 := 0;
      end if;

      x2 := Natural'Min (fbWidth, x2 + amount);
      y2 := Natural'Min (fbHeight, y2 + amount);

      return (x => x1, y => y1, w => x2 - x1, h => y2 - y1);
   end inflateRect;

   function surfaceRect (s : Surface) return Rect is
   begin
      return clampRect ((x => s.x, y => s.y, w => s.w, h => s.h));
   end surfaceRect;

   function windowVisualRect (r : Rect) return Rect is
   begin
      return inflateRect (r, WINDOW_VISUAL_MARGIN);
   end windowVisualRect;

   function transitionDamage
     (Old_Bounds, New_Bounds, Presented : Rect;
      Has_Presented : Boolean) return Rect
   is
      function Box_Of (R : Rect) return Compositor_Damage.Box is
        (R.x, R.y, R.x + R.w, R.y + R.h);
   begin
      -- The pure policy covers all three footprints. In particular, a small
      -- resize outline never substitutes for the old, still-visible window.
      return windowVisualRect (damageRectangle
        (Compositor_Transition.Cover
           (Box_Of (Old_Bounds), Box_Of (New_Bounds),
            Box_Of (Presented), Has_Presented)));
   end transitionDamage;

   function clientRect (s : Surface) return Rect is
   begin
      if s.w <= CLIENT_INSET_X * 2 or else
         s.h <= CLIENT_INSET_TOP + CLIENT_INSET_BOTTOM
      then
         return (others => 0);
      end if;

      return clampRect
        ((x => s.x + CLIENT_INSET_X,
          y => s.y + CLIENT_INSET_TOP,
          w => s.w - CLIENT_INSET_X * 2,
          h => s.h - CLIENT_INSET_TOP - CLIENT_INSET_BOTTOM));
   end clientRect;

   function packU32Pair (lo, hi : Natural) return Unsigned_64 is
   begin
      return Unsigned_64 (lo) or Shift_Left (Unsigned_64 (hi), 32);
   end packU32Pair;

   --  A window's surface ring ended since dead clients' windows were last
   --  looked for (reapDeadClientSurfaces).
   clientEndNoticed : Boolean := True;
   --  A window whose owner holds no ring: nothing reliably signals its end
   --  (an ending owner's buffer grant brings no notice), so it is looked
   --  for every Ringless_Reap_Interval_Ms even when no frame is drawn (0:
   --  no such window, no timer).
   Ringless_Reap_Interval_Ms : constant := 1_000;
   ringlessReapDueMs : Unsigned_64 := 0;
   cachedPsCount : Unsigned_64 := 0;

   function ensureProcessListBuffer return Boolean is
      raw : Unsigned_64;
   begin
      if psBufAddr /= System.Null_Address then
         return True;
      end if;

      raw := CuBit.Owned_Reservations.Allocate (PS_BUF_SIZE);
      if raw = 0 then
         debugPrint ("desktop: ps buffer alloc failed" & LF);
         return False;
      end if;

      psBufAddr := To_Address (Integer_Address (raw));
      return True;
   end ensureProcessListBuffer;

   --  The process list once, for several questions: Count entries (0 when
   --  it could not be read: then every owner counts as alive, fail open).
   procedure listProcesses (Count : out Unsigned_64) is
   begin
      Count := 0;
      if not ensureProcessListBuffer then
         return;
      end if;
      Count := CuBit.Process_Observer_Lists.Read
        (Startup.Process_Observer, psBufAddr, PS_BUF_SIZE);
      if Count = Unsigned_64'Last then
         Count := 0;
      end if;
   end listProcesses;

   function listed (pid : Process_ID; Count : Unsigned_64) return Boolean is
   begin
      if Count = 0 then
         return True;
      end if;
      for i in 0 .. Count - 1 loop
         if CuBit.Process_List.Get (psBufAddr, Natural (i)).Identity = pid then
            return True;
         end if;
      end loop;
      return False;
   end listed;

   function processAlive (pid : Process_ID) return Boolean is
      count : Unsigned_64;
   begin
      if pid = No_Process then
         return True;
      end if;
      if not ensureProcessListBuffer then
         --  Fail open: losing the process list should not destroy a valid
         --  client window just because the diagnostic buffer could not grow.
         return True;
      end if;

      if Desktop_Procmgr_Worker.Ready then
         Desktop_Procmgr_Worker.Request_List;
         if cachedPsCount = 0 then
            return True;
         end if;
         count := cachedPsCount;
      else
         --  procmgr's process-observer role lists them (only procmgr holds
         --  the kernel's process-list object).
         count := CuBit.Process_Observer_Lists.Read
           (Startup.Process_Observer, psBufAddr, PS_BUF_SIZE);
         if count = Unsigned_64'Last then
            return True;
         end if;
         cachedPsCount := count;
      end if;

      for i in 0 .. count - 1 loop
         if CuBit.Process_List.Get (psBufAddr, Natural (i)).Identity = pid then
            return True;
         end if;
      end loop;

      return False;
   end processAlive;

   function launchEntryByProgram (Owner : Process_ID) return Natural is
      count : Unsigned_64;
   begin
      if Owner = No_Process or else not ensureProcessListBuffer then
         return 0;
      end if;
      if Desktop_Procmgr_Worker.Ready then
         Desktop_Procmgr_Worker.Request_List;
         count := cachedPsCount;
      else
         count := CuBit.Process_Observer_Lists.Read
           (Startup.Process_Observer, psBufAddr, PS_BUF_SIZE);
         if count = Unsigned_64'Last then
            return 0;
         end if;
         cachedPsCount := count;
      end if;
      if count = 0 then
         return 0;
      end if;
      for i in 0 .. count - 1 loop
         declare
            Item : constant CuBit.Process_List.Process_Entry := CuBit.Process_List.Get (psBufAddr, Natural (i));
         begin
            if Item.Identity = Owner then
               declare
                  --  The kernel keeps the first Name_Bytes of the program name.
                  Name : constant String := CuBit.Process_List.Name_Of (Item);
               begin
                  for E in 1 .. launchMenu.Count loop
                     declare
                        Program : constant String := Desktop_Launch.Program_Of (launchMenu.Entries (E));
                        Kept : constant Natural := Natural'Min (Program'Length, CuBit.Process_List.Name_Bytes);
                     begin
                        if Name'Length > 0 and then Kept = Name'Length
                          and then Program (Program'First .. Program'First + Kept - 1) = Name
                        then
                           return E;
                        end if;
                     end;
                  end loop;
               end;
               return 0;
            end if;
         end;
      end loop;
      return 0;
   end launchEntryByProgram;

   function hasWindowFlag (s : Surface; flag : Unsigned_64) return Boolean is
   begin
      return (s.windowFlags and flag) /= 0;
   end hasWindowFlag;

   procedure clampSurfaceSize
      (s : Surface;
       w : in out Natural;
       h : in out Natural)
   is
   begin
      if w < s.minW then
         w := s.minW;
      end if;
      if h < s.minH then
         h := s.minH;
      end if;

      if s.maxW /= 0 and then w > s.maxW then
         w := s.maxW;
      end if;
      if s.maxH /= 0 and then h > s.maxH then
         h := s.maxH;
      end if;
   end clampSurfaceSize;

   --  Window buttons sit in fixed slots, right to left: close, maximize,
   --  minimize (Window_Chrome geometry), vertically centred in the title bar.
   type Chrome_Button is (Close_Button, Maximize_Button, Minimize_Button);

   function chromeButtonRect (s : Surface; b : Chrome_Button) return Rect is
      Slot : constant Natural := Chrome_Button'Pos (b);
      Right : constant Natural :=
        Window_Chrome.Border_Width + Window_Chrome.Button_Right_Inset +
        (Slot + 1) * Window_Chrome.Button_Width + Slot * Window_Chrome.Button_Gap;
   begin
      if s.w < Right + Window_Chrome.Title_Left then
         return (others => 0);
      end if;
      return clampRect
        ((x => s.x + s.w - Right,
          y => s.y + Window_Chrome.Bar_Top +
                 (Window_Chrome.Bar_Height - Window_Chrome.Button_Height) / 2,
          w => Window_Chrome.Button_Width,
          h => Window_Chrome.Button_Height));
   end chromeButtonRect;

   function minimizeButtonRect (s : Surface) return Rect is
     (if hasWindowFlag (s, WINDOW_FLAG_MINIMIZABLE)
      then chromeButtonRect (s, Minimize_Button) else (others => 0));

   --  Always drawn (greyed when unavailable) so the buttons never shift;
   --  only a window that may maximize hit-tests it (maximizeAvailable).
   function maximizeButtonRect (s : Surface) return Rect is
     (chromeButtonRect (s, Maximize_Button));

   function maximizeAvailable (s : Surface) return Boolean is
     (hasWindowFlag (s, WINDOW_FLAG_MAXIMIZABLE) and then
      not hasWindowFlag (s, WINDOW_FLAG_FIXED_SIZE));

   function closeButtonRect (s : Surface) return Rect is
     (if hasWindowFlag (s, WINDOW_FLAG_CLOSEABLE)
      then chromeButtonRect (s, Close_Button) else (others => 0));

   --  Clickable title-bar Trust Zone pill (CTX-002.6): shared geometry used by
   --  both drawSurfaceFrame and hitMode so drawing and hit-testing never drift.
   function domainPillRect (s : Surface) return Rect is
      nonSys : constant Boolean :=
        Desktop_Trust_Domains.Is_Non_System (s.ownerDomain);
      lbl    : constant String := Desktop_Trust_Domains.Pill_Text (s.ownerDomain);
      minBtn : constant Rect := minimizeButtonRect (s);
      titleX : constant Natural := s.x + Window_Chrome.Title_Left;
   begin
      if not nonSys or else lbl'Length = 0 or else isEmpty (minBtn) then
         return (others => 0);
      end if;
      declare
         shieldW  : constant Natural :=
           (if Desktop_Trust_Domains.Is_Shielded (s.ownerDomain) then 13 else 0);
         textW    : constant Natural := uiTextWidth (lbl, CuBit.Fonts.Sans_Semibold);
         pillW    : constant Natural := shieldW + textW + 16;
         pillH    : constant Natural := 21;
         pillY    : constant Natural :=
           s.y + Window_Chrome.Bar_Top + (Window_Chrome.Bar_Height - pillH) / 2;
      begin
         if minBtn.x > titleX + pillW + 24 then
            return (x => minBtn.x - pillW - 8, y => pillY, w => pillW, h => pillH);
         end if;
      end;
      return (others => 0);
   end domainPillRect;

   function signed12 (x : Unsigned_64) return Integer is
      v : constant Unsigned_64 := x and 16#FFF#;
   begin
      if (v and 16#800#) /= 0 then
         return Integer (v) - 4096;
      else
         return Integer (v);
      end if;
   end signed12;

   function signed8 (x : Unsigned_64) return Integer is
      v : constant Unsigned_64 := x and 16#FF#;
   begin
      if (v and 16#80#) /= 0 then
         return Integer (v) - 256;
      else
         return Integer (v);
      end if;
   end signed8;

   function packI32Buttons
      (value : Integer;
       buttons : Unsigned_64) return Unsigned_64
   is
      low : Unsigned_64;
   begin
      if value < 0 then
         low := 16#1_0000_0000# - Unsigned_64 (-value);
      else
         low := Unsigned_64 (value);
      end if;

      return (low and 16#FFFF_FFFF#) or
             Shift_Left (buttons and 16#FFFF_FFFF#, 32);
   end packI32Buttons;

   function shellSurfaceVisible return Boolean;

   --  The topmost shown window at (x, y), -1 for none. The Deskbar is above
   --  every window, so a point on it is never a window's.
   function hitSurface (x, y : Natural) return Integer is
   begin
      if shellSurfaceVisible and then pointInRect (x, y, taskbarRect) then
         return -1;
      end if;
      for i in reverse store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            not store.Surfaces (i).minimized and then
            (store.Surfaces (i).flags and SURFACE_FLAG_WINDOW) /= 0 and then
            Desktop_Trust_Domains.Surface_Visible (store.Surfaces (i).ownerDomain) and then
            x >= store.Surfaces (i).x and then y >= store.Surfaces (i).y and then
            x < store.Surfaces (i).x + store.Surfaces (i).w and then
            y < store.Surfaces (i).y + store.Surfaces (i).h
         then
            return Integer (i);
         end if;
      end loop;

      return -1;
   end hitSurface;

   function hitMode (s : Surface; x, y : Natural) return Pointer_Action is
      onRight  : constant Boolean :=
         x + BORDER_SIZE >= s.x + s.w;
      onBottom : constant Boolean :=
         y + BORDER_SIZE >= s.y + s.h;
      inTitle  : constant Boolean :=
         y >= s.y and then y < s.y + TITLE_HEIGHT;
   begin
      if pointInRect (x, y, closeButtonRect (s)) then
         return HIT_CLOSE;
      elsif maximizeAvailable (s) and then pointInRect (x, y, maximizeButtonRect (s)) then
         return HIT_MAXIMIZE;
      elsif pointInRect (x, y, minimizeButtonRect (s)) then
         return HIT_MINIMIZE;
      elsif pointInRect (x, y, domainPillRect (s)) then
         return HIT_DOMAIN_PILL;
      elsif s.maximized then
         return DRAG_NONE;
      elsif not hasWindowFlag (s, WINDOW_FLAG_RESIZABLE) or else
         hasWindowFlag (s, WINDOW_FLAG_FIXED_SIZE)
      then
         if inTitle then
            return DRAG_MOVE;
         else
            return DRAG_NONE;
         end if;
      elsif onRight and then onBottom then
         return DRAG_RESIZE_SE;
      elsif onRight then
         return DRAG_RESIZE_E;
      elsif onBottom then
         return DRAG_RESIZE_S;
      elsif inTitle then
         return DRAG_MOVE;
      else
         return DRAG_NONE;
      end if;
   end hitMode;

   function cursorStyleAtPointer return Pointer_Cursor_Style is
      idx : constant Integer := hitSurface (cursorX, cursorY);
      action : Pointer_Action := DRAG_NONE;
   begin
      if dragMode /= DRAG_NONE then
         action := dragMode;
      elsif idx >= 0 then
         action := hitMode
           (store.Surfaces (SurfaceIndex (idx)), cursorX, cursorY);
      end if;

      case action is
         when DRAG_RESIZE_E => return POINTER_RESIZE_HORIZONTAL;
         when DRAG_RESIZE_S => return POINTER_RESIZE_VERTICAL;
         when DRAG_RESIZE_SE => return POINTER_RESIZE_DIAGONAL;
         when others => null;
      end case;

      if idx >= 0 and then
        pointInRect
          (cursorX, cursorY, clientRect (store.Surfaces (SurfaceIndex (idx))))
      then
         return store.Surfaces (SurfaceIndex (idx)).pointerCursor;
      end if;
      return POINTER_DEFAULT;
   end cursorStyleAtPointer;

   function localDamage (Output : Output_Index; Area : Rect) return Rect is
      R : constant DG.Physical_Rectangle := DG.Damage
        (presentations (Output).Geometry,
         (DG.Logical_Coordinate (Area.x), DG.Logical_Coordinate (Area.y),
          DG.Logical_Coordinate (Area.x + Area.w),
          DG.Logical_Coordinate (Area.y + Area.h)));
   begin
      return (Natural (R.Left), Natural (R.Top),
              Natural (R.Right - R.Left), Natural (R.Bottom - R.Top));
   end localDamage;

   function localLogicalDamage (Output : Output_Index; Area : Rect) return Rect is
      B : constant Rect := logicalBounds (presentations (Output).Geometry);
      Left : constant Natural := Natural'Max (Area.x, B.x);
      Top : constant Natural := Natural'Max (Area.y, B.y);
      Right : constant Natural := Natural'Min (Area.x + Area.w, B.x + B.w);
      Bottom : constant Natural := Natural'Min (Area.y + Area.h, B.y + B.h);
   begin
      if Left >= Right or Top >= Bottom then return (others => 0); end if;
      return (Left - B.x, Top - B.y, Right - Left, Bottom - Top);
   end localLogicalDamage;

   function windowWorkArea (Bounds : Rect) return Rect is
      Winner : Output_Index := primaryOutput;
      Largest : Unsigned_64 := 0;
      Result : Rect;
   begin
      for Output in Output_Index loop
         if presentations (Output).Enabled then
            declare
               R : constant Rect := localLogicalDamage (Output, Bounds);
               Area : constant Unsigned_64 :=
                 Unsigned_64 (R.w) * Unsigned_64 (R.h);
            begin
               if Area > Largest or else
                 (Area = Largest and then Output = primaryOutput)
               then
                  Winner := Output;
                  Largest := Area;
               end if;
            end;
         end if;
      end loop;
      Result := logicalBounds (presentations (Winner).Geometry);
      if Winner = primaryOutput and then Result.h > TASKBAR_H then
         Result.h := Result.h - TASKBAR_H;
      end if;
      return Result;
   end windowWorkArea;

   procedure flushBackBufferRect (dirty : Rect) is
      r : constant Rect := clampRect (dirty);
   begin
      if not repairingTarget and then backBufferReady and then fbBpp = 32 and then not isEmpty (r) then
         for Output in Output_Index loop
            if presentations (Output).Enabled then
               declare
                  P : Output_Presentation renames presentations (Output);
                  Area : constant Rect := localDamage (Output, r);
                  Ignored : Compositor_Damage.State;
               begin
                  addOutputDamage (P.Damage, Area);
                  if not isEmpty (Area) then
                     P.Raw_Boxes := P.Raw_Boxes + 1;
                     P.Raw_Pixels := P.Raw_Pixels + Unsigned_64 (Area.w) * Unsigned_64 (Area.h);
                     RP.Invalidate (P.Repaint, (Area.x, Area.y, Area.x + Area.w, Area.y + Area.h));
                     if directOutput then
                        -- The current writer has already painted these pixels.
                        RP.Take (P.Repaint, BP.Writer (P.Pool).Buffer, Ignored);
                     end if;
                  end if;
               end;
            end if;
         end loop;
      end if;
   end flushBackBufferRect;

   procedure quarantinePresentations is
   begin
      for P of presentations loop
         CP.Quarantine (P.Transfer);
      end loop;
      -- No buffer whose release is uncertain may become a future writer.
      exitCompositor (1);
   end quarantinePresentations;

   --  Log a launch failure and post it to the notification centre
   --  (defined with the drawing). Process: the child, if one started.
   procedure postLaunchNotice
     (Notice : Desktop_Launch_Notice.Notice; Process : Process_ID);

   --  Desktop's own launch request failed for Name: log it and post it
   --  (Desktop_Launch_Notice.Show_Problem).
   procedure postLaunchProblem
     (Name : String; Why : Desktop_Launch_Notice.Problem; Other : String := "")
   is
      Problem : Desktop_Launch_Notice.Notice;
   begin
      Desktop_Launch_Notice.Show_Problem (Problem, Name, Why, Other);
      postLaunchNotice (Problem, No_Process);
   end postLaunchProblem;

   --  Stop waiting for the launch request (BUG-008): procmgr's hold on the
   --  request's grant is revoked and that page is never written again (the
   --  next launch makes a new one, ensureSpawnGrant), and when an answer
   --  can still come (Answerable), its token is remembered so the answer is
   --  dropped. Released is False only when too many unanswered launches
   --  are remembered already; the request then stays as it is.
   procedure abandonLaunch (Answerable : Boolean; Released : out Boolean) is
      package LQ renames Desktop_Launch_Request;
      Token : constant Unsigned_64 := CR.Token (launchRequest);
      Fresh : CR.State;
   begin
      if Answerable and then Token /= 0 then
         if LQ.Full (launchStale) then
            debugPrint ("desktop: launch token=" & Decimal (Token) &
              " kept: too many unanswered launches" & LF);
            Released := False;
            return;
         end if;
         LQ.Remember (launchStale, Token);
      end if;
      if spawnGrantReady then
         CuBit.Memory_Loans.Close (spawnLoan);
         spawnGrantReady := False;
      end if;
      launchRequest := Fresh;
      launchSubmittedMs := 0;
      debugPrint ("desktop: launch token=" & Decimal (Token) &
        " released; grant revoked=pending" & LF);
      Released := True;
   end abandonLaunch;

   --  The pending launch had no answer within its bound: release it and
   --  say so. Called when a launch is asked for and from the main loop.
   procedure checkLaunchDeadline is
      Released : Boolean;
   begin
      if CR.Busy (launchRequest) and then
        Desktop_Launch_Request.Overdue (launchSubmittedMs, nowMs)
      then
         debugPrint ("desktop: launch unanswered token=" & Decimal (CR.Token (launchRequest)) &
           " after" & Natural'Image (Desktop_Launch_Request.Answer_Limit_Ms) & " ms" & LF);
         abandonLaunch (Answerable => True, Released => Released);
         if Released then
            postLaunchProblem (launchLabel (1 .. launchLabelLength), Desktop_Launch_Notice.Unanswered);
         end if;
      end if;
   end checkLaunchDeadline;

   procedure scheduleRedrawRect (dirty : Rect);

   procedure collectLaunch (Token : Unsigned_64; Delivered : Boolean; M : Message) is
      package LQ renames Desktop_Launch_Request;
      use type LQ.Reply_Kind;
      Kind : constant LQ.Reply_Kind :=
        LQ.Classify
          (Delivered => Delivered and then
                        M.tag.protocol = 0 and then M.tag.reserved = 0,
           Label => M.tag.label, Length => M.tag.length,
           Words => [M.words (0), M.words (1), M.words (2), M.words (3)]);
      Released : Boolean;
   begin
      CR.Complete (launchRequest, Token, Kind /= LQ.Unreadable);
      if Kind = LQ.Unreadable then
         --  It may have started; nothing of this request is reused.
         debugPrint ("desktop: launch reply unreadable token=" & Decimal (Token) &
           " label=" & Decimal (Unsigned_64 (M.tag.label)) &
           " length=" & Decimal (Unsigned_64 (M.tag.length)) & LF);
         abandonLaunch (Answerable => False, Released => Released);
         postLaunchProblem (launchLabel (1 .. launchLabelLength), Desktop_Launch_Notice.Unreadable);
         return;
      end if;
      launchSubmittedMs := 0;
      if Kind = LQ.Started then
         for I in 1 .. launchMenu.Count loop
            if Desktop_Launch.Program_Of (launchMenu.Entries (I)) = launchName (1 .. launchNameLength) then
               launchPids (I) := From_Word (M.words (0));
            end if;
         end loop;
         if launchName (1 .. launchNameLength) = "doom.elf" then doomPid := From_Word (M.words (0)); end if;
         Desktop_Launch_Notice.Watch
           (launchWatch, From_Word (M.words (0)), launchLabel (1 .. launchLabelLength));
         debugPrint ("desktop: launch complete token=" & Decimal (Token) &
           " pid=" & Decimal (M.words (0)) & LF);
      else
         debugPrint ("desktop: launch rejected token=" & Decimal (Token) & LF);
         declare
            Refusal : Desktop_Launch_Notice.Notice;
         begin
            Desktop_Launch_Notice.Show_Refusal
              (Refusal, launchLabel (1 .. launchLabelLength),
               CuBit.Launch_Arguments.Failure_Of (M.words (0)));
            postLaunchNotice (Refusal, No_Process);
         end;
      end if;
   end collectLaunch;

   procedure collectPresentations is
      answer : Desktop_Frame_Ring.Answer;
      Started : constant Unsigned_64 := dispatchNow;
      Batch : DB.Completion_Batch := DB.New_Completions (Started);
      Non_Metric_Work : Boolean := False;
      use type DSP.Frame_Outcome, DSP.Buffer_Disposition;

      procedure dispatch (completion : Desktop_Frame_Ring.Answer) is
         matched : Boolean;
      begin
      if completion.Token > retiredThrough then
         matched := False;
         for P of presentations loop
            if P.Enabled and then completion.Token = CP.Token (P.Transfer) then
               matched := True;
               declare
                  GPU_Frame : constant BP.Ticket := BP.Displayed (P.Pool);
                  result : constant PW.Completion_Decoding :=
                    PW.Decode_Completion
                      (CuBit.Desktop_Messages.To_Wire (completion.Msg));
                  Reply : constant CP.Completion :=
                    (Kernel_Valid => completion.Valid,
                     Kernel_OK => completion.OK,
                     Payload_Valid => result.Valid and then result.Value.Buffer = BP.Displayed (P.Pool).Buffer,
                     Kernel_Token => completion.Token,
                     Payload_Session => (if result.Valid then result.Value.Result.Session else 0),
                     Payload_Frame => (if result.Valid then result.Value.Result.Frame else 0),
                     Published => result.Valid and then result.Value.Result.Outcome = DSP.Published,
                     Released => result.Valid and then result.Value.Result.Buffer_State = DSP.Released);
                  Expected_Token : constant Unsigned_64 := CP.Token (P.Transfer);
                  Dropped : constant Boolean := CP.Drops (P.Transfer, Reply);
               begin
                  if Dropped then
                     CP.Complete_Dropped (P.Transfer, Reply);
                     if P.Dropped_In_Row < Natural'Last then P.Dropped_In_Row := P.Dropped_In_Row + 1; end if;
                     if droppedFrames < Unsigned_64'Last then droppedFrames := droppedFrames + 1; end if;
                     if P.Dropped_In_Row = 1 or else droppedFrames mod 64 = 0 then
                        Desktop_Logs.Warn ("desktop: Display dropped frame" & Reply.Payload_Frame'Image &
                          " (not shown, buffer released); full redraw, in a row" &
                          P.Dropped_In_Row'Image & ", total" & droppedFrames'Image);
                     end if;
                     framePending := True;
                     Compositor_Damage.Clear (frameRegions);
                     addRegion (frameRegions, (0, 0, fbWidth, fbHeight));
                     Compositor_Latency.Dropped (latencyLedger, latencyStats, Expected_Token);
                  else
                     CP.Complete (P.Transfer, Reply);
                     if CP.Writable (P.Transfer) then P.Dropped_In_Row := 0; end if;
                     declare
                        Seen : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
                        Timing : constant CuBit.Present_Timing.Timing :=
                          (if result.Valid and then result.Value.Result.Outcome = DSP.Published and then
                              Seen /= CuBit.Monotonic.Unavailable_Us
                           then CuBit.Present_Timing.Expand (result.Value.Result.Timing, Seen)
                           else CuBit.Present_Timing.No_Timing);
                        use type CuBit.Present_Timing.Latch_Source;
                     begin
                        Compositor_Latency.Completed
                          (latencyLedger, latencyStats, Expected_Token, Timing, Seen);
                        if Timing.Source = CuBit.Present_Timing.Hardware_Latch then
                           Compositor_Pacing.Latched (P.Pacing, Timing.Latched_Us, Timing.Period);
                           Compositor_Pacing.Frame_Cost (P.Pacing, P.Compose_Start_Us, Timing.Armed_Us);
                        end if;
                        --  For renderers in other processes (a virtual GPU's
                        --  fence too, with no period: they then start at once).
                        if Timing.Source /= CuBit.Present_Timing.None then
                           Desktop_Display_Timing.Latched (Natural (P.Trace_Output), Timing.Latched_Us, Timing.Period,
                                                           P.Pacing.Cost_Us + Compositor_Pacing.Margin_Us);
                        end if;
                     end;
                  end if;
                  if P.Lent and then not Dropped and then Reply.Published then
                     BP.Latch_Display (P.Pool, BP.Displayed (P.Pool), BP.Front (P.Pool),
                                       CP.Writable (P.Transfer));
                  else
                     BP.Retire_Display (P.Pool, BP.Displayed (P.Pool), CP.Writable (P.Transfer));
                  end if;
                  if not CP.Writable (P.Transfer) or else BP.Faulted (P.Pool) or else
                    P.Dropped_In_Row > Max_Dropped_In_Row
                  then
                     Desktop_Logs.Warn ("desktop: asynchronous transfer quarantined: kernel_valid=" &
                       Reply.Kernel_Valid'Image & " kernel_ok=" & Reply.Kernel_OK'Image &
                       " payload_valid=" & Reply.Payload_Valid'Image &
                       " decoded=" & result.Valid'Image &
                       " token=" & Reply.Kernel_Token'Image & "/" & Expected_Token'Image &
                       " frame=" & Reply.Payload_Frame'Image &
                       " session=" & Reply.Payload_Session'Image & "/" & CP.Session (P.Transfer)'Image &
                       " published=" & Reply.Published'Image & " released=" & Reply.Released'Image &
                       " pool_faulted=" & BP.Faulted (P.Pool)'Image &
                       " dropped_in_row=" & P.Dropped_In_Row'Image);
                     exitCompositor (1);
                  elsif Dropped then
                     null;
                  else
                     if result.Valid and then result.Value.Result.Outcome = DSP.Published then
                        CuBit.Boot_Milestones.Mark (CuBit.Boot_Milestone_Codes.First_Frame_Presented, Startup.Registration);
                     end if;
                     if not gpuProgress (P.Trace_Output).Published and then
                       GPU_Frame /= BP.None and then
                       GPU_Frame = gpuProgress (P.Trace_Output).Submitted
                     then
                        gpuProgress (P.Trace_Output).Published := True;
                        if not Bootstrap_CPU then Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Released); end if;
                        debugPrint ("DESKTOP-VULKAN: frame=PUBLISHED output=" & P.Trace_Output'Image &
                          " epoch=" & GPU_Frame.Epoch'Image &
                          " frame=" & GPU_Frame.Serial'Image &
                          " buffer=" & GPU_Frame.Buffer'Image &
                          " session=" & CP.Session (P.Transfer)'Image &
                          " token=" & completion.Token'Image & LF);
                     end if;
                     if Desktop_Timing_Policy.Enabled or DM.Enabled then
                        declare Finished_Us : constant Unsigned_64 := presentationNow;
                        begin
                           if Trace_Enabled then
                              recordFrameTrace (
                                (Natural (P.Trace_Output), CP.Session (P.Transfer),
                                 CP.Token (P.Transfer), P.Started_Us, Finished_Us));
                           end if;
                           if DM.Enabled then
                              DM.Record_Completion
                                ((Natural (P.Trace_Output), CP.Session (P.Transfer),
                                  CP.Token (P.Transfer), P.Started_Us, Finished_Us));
                           end if;
                        end;
                     end if;
                     noteTiming (Submit_To_Completion, P.Started_Us);
                     declare Finished : constant Unsigned_64 := nowMs;
                     begin
                        if Finished /= Unsigned_64'Last and P.Started /= Unsigned_64'Last and
                          Finished >= P.Started
                        then statsCompletionMs := statsCompletionMs + Finished - P.Started;
                        end if;
                     end;
                     if not releaseAnnounced then
                        releaseAnnounced := True;
                        debugPrint ("desktop: asynchronous frame released" & LF);
                        if Desktop_Fault_Policy.Exit_After_First_Frame and then
                          not tookOverDisplay
                        then
                           debugPrint ("DESKTOP-TEST-FAULT: exiting after the first frame" & LF);
                           exitCompositor (1);
                        end if;
                     end if;
                  end if;
               end;
               exit;
            end if;
         end loop;
         if not matched then
            debugPrint ("desktop: unknown presentation completion" & LF);
            quarantinePresentations;
         end if;
      end if;
      end dispatch;

      Got : Boolean;
   begin
      --  Display's answers from the shared-memory frame ring (no kernel completion queue).
      while DB.Can_Complete (Batch, dispatchNow) loop
         Desktop_Frame_Ring.Reap (answer, Got);
         exit when not Got;
         DB.Charge_Completion (Batch);
         Non_Metric_Work := True;
         dispatch (answer);
      end loop;
      if Non_Metric_Work and then DM.Enabled and then not DM.Disabled then
         DM.Record_Stage (Compositor_Stage_Metrics.Completion_Dispatch,
           Started, dispatchNow);
      end if;
   end collectPresentations;

   procedure submitPreparedOutput (Output : Output_Index) is
      P : Output_Presentation renames presentations (Output);
      Held : constant BP.Ticket := BP.Displayed (P.Pool);
      Attempt_Time : constant Unsigned_64 := nowMs;
      r : constant Rect := damageRectangle (Compositor_Damage.Bounds (P.Frame_Damage));
      request : Message;
      Damage : FD.Word_Array := [others => 0];
      Accepted : Boolean;
   begin
      if not CP.Can_Attempt (P.Transfer, Attempt_Time) then return; end if;
      if Held = BP.None or else isEmpty (r) then exitCompositor (1); end if;
      --  The frame's damage boxes travel in its present: display.svc copies
      --  only these (LAT-002 multi-rect submit). A lent frame is not
      --  copied: its area is what the backend uploads.
      if not P.Lent then declare
         Item : FD.Damage;
      begin
         for I in 1 .. Compositor_Damage.Count (P.Frame_Damage) loop
            declare
               B : constant Rect := damageRectangle (Compositor_Damage.Item (P.Frame_Damage, I));
            begin
               if not isEmpty (B) then
                  Item.Count := Item.Count + 1;
                  Item.Boxes (Item.Count) :=
                    (DP.Pixel_Coordinate (B.x), DP.Pixel_Coordinate (B.y),
                     DP.Pixel_Extent (B.w), DP.Pixel_Extent (B.h));
               end if;
            end;
         end loop;
         Damage := FD.Encode (CP.Token (P.Transfer), Item);
      end; end if;
      declare
         use type CuBit.Display_Planes.Plan_Epoch;
         Item : constant PW.Frame :=
           (Held.Buffer, (CP.Session (P.Transfer), CP.Token (P.Transfer),
             (DP.Pixel_Coordinate (r.x), DP.Pixel_Coordinate (r.y),
              DP.Pixel_Extent (r.w), DP.Pixel_Extent (r.h))));
         Epoch : constant CuBit.Display_Planes.Plan_Epoch :=
           Desktop_Pointer_Plane.Frame_Epoch;
      begin
         --  Tag the frame with the plane plan whose pointer composition it
         --  shows; display swaps plane and composite with this frame.
         request := CuBit.Desktop_Messages.From_Wire (DSP.With_Output
           ((if Epoch = CuBit.Display_Planes.No_Epoch then PW.Encode (Item)
             else CuBit.Display_Plane_Protocol.Encode
               (CuBit.Display_Plane_Protocol.Plan_Frame'(Item, Epoch))), Output));
      end;
      P.Started := Attempt_Time;
      P.Started_Us := presentationNow;
      if not Bootstrap_CPU then Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Submit); end if;
      --  Through the frame ring (opened on the first frame, again after
      --  Display's end): no call unless Display sleeps.
      Desktop_Frame_Ring.Open (Desktop_Endpoints.Display_Service, Accepted);
      if Accepted then
         Desktop_Frame_Ring.Submit
           ((Frame => CuBit.Desktop_Messages.To_Wire (request), Damage => Damage,
             Submitted_Us => P.Started_Us),
            Token => CP.Token (P.Transfer), Frame => CP.Token (P.Transfer), Accepted => Accepted);
      end if;
      CP.Submitted (P.Transfer, Accepted, Attempt_Time);
      if Accepted then
         Compositor_Latency.Submitted
           (latencyLedger, Compositor_Latency.Output_Number (Output), CP.Token (P.Transfer),
            CuBit.Monotonic.Microseconds);
         if Desktop_Compositor.Full_Output and then not gpuProgress (Output).Published then
            gpuProgress (Output).Submitted := Held;
         end if;
         if Trace_Enabled then
            recordRenderTrace (
              (RT.Submit, Natural (Output), Unsigned_64 (Held.Buffer), Held.Epoch, Held.Serial,
               0, 0, 0, CP.Session (P.Transfer), CP.Token (P.Transfer), P.Started_Us));
         end if;
         noteTiming (Submit_Call, P.Started_Us);
         if pendingInputUs /= Compositor_Elapsed.Unavailable then
            if DM.Enabled and then not DM.Disabled then
               DM.Record_Stage (Compositor_Stage_Metrics.Input_To_Present, pendingInputUs, dispatchNow);
            end if;
            pendingInputUs := Compositor_Elapsed.Unavailable;
         end if;
         declare Waited : constant Compositor_Elapsed.Sample :=
           Compositor_Elapsed.Measure (pendingMotionUs, timingNow);
         begin
            if Waited.Valid then
               statsMaxMotionUs := Unsigned_64'Max (statsMaxMotionUs, Waited.Microseconds);
            end if;
            pendingMotionUs := Compositor_Elapsed.Unavailable;
         end;
         Compositor_Damage.Clear (P.Frame_Damage);
         statsPresentOps := statsPresentOps + 1;
         framesSubmittedTotal := framesSubmittedTotal + 1;
         if not asyncAnnounced then
            asyncAnnounced := True;
            debugPrint ("desktop: asynchronous presentation active" & LF);
         end if;
      else
         -- False confirms non-publication; retain the immutable frame and
         -- captured damage until a later attempt admitted by the deadline.
         noteTiming (Submit_Call, P.Started_Us);
      end if;
   end submitPreparedOutput;

   --  LAT-002: Output's damage was captured for a new frame.
   procedure latencyCompose (Output : Output_Index; Damage : Compositor_Damage.State) is
      Pixels : Unsigned_64 := 0;
   begin
      presentations (Output).Compose_Start_Us := CuBit.Monotonic.Microseconds;
      for I in 1 .. Compositor_Damage.Count (Damage) loop
         declare
            B : constant Compositor_Damage.Box := Compositor_Damage.Item (Damage, I);
         begin
            if Compositor_Damage.Valid (B) then
               Pixels := Pixels + Unsigned_64 (B.Right - B.Left) * Unsigned_64 (B.Bottom - B.Top);
            end if;
         end;
      end loop;
      Compositor_Latency.Compose
        (latencyLedger, Compositor_Latency.Output_Number (Output),
         --  The GPU renders full output frames (Vulkan); the CPU software
         --  renderer behind the native scene, the direct back buffer and the
         --  bootstrap frame are the CPU path (desktop.render.gpu false).
         (if nativeScene and then Desktop_Compositor.Full_Output and then not Bootstrap_CPU
          then Compositor_Latency.GPU else Compositor_Latency.CPU),
         Pixels, Unsigned_64 (Compositor_Damage.Count (Damage)), CuBit.Monotonic.Microseconds);
   end latencyCompose;

   procedure pumpOutput (Output : Output_Index) is
      P : Output_Presentation renames presentations (Output);
      r : Rect := (others => 0);
      Completion : Desktop_Compositor.Render_Completion;
      Captured : Boolean;
      use type Desktop_Compositor.Render_Completion;
      Repair, Capture_Repair, Writer_Repair : Compositor_Damage.State;
      Held, Next_Writer : BP.Ticket;
      copiedBytes : Unsigned_64 := 0;
      envelopeBytes : Unsigned_64 := 0;
      Frame_Started : constant Unsigned_64 := timingNow;
      use type DG.Scale_Component;
      procedure copyRegion (r : Rect) is
         ignored : System.Address;
      begin
         if P.Geometry.Scale.Numerator = P.Geometry.Scale.Denominator then
            -- Preserve the bulk-copy fast path for unscaled outputs.
            for row in r.y .. r.y + r.h - 1 loop
            ignored := memcpy
              (P.Buffer + Storage_Offset (row * P.Pitch + r.x * 4),
               backBufferAddr + Storage_Offset
                 ((row + Natural (P.Geometry.Y)) * fbPitch +
                  (r.x + Natural (P.Geometry.X)) * 4),
               Storage_Count (r.w * 4));
            end loop;
         else
            -- Compatibility sampling of logical-pixel surfaces. Map each column
            -- once per damage rectangle, not once per pixel. This writes directly
            -- into the existing transfer buffer; no extra intermediate image.
            declare
               Columns : array (r.x .. r.x + r.w - 1) of Natural;
               Source : array (0 .. sceneCapacityBytes / 4 - 1) of Unsigned_32
                 with Import, Address => backBufferAddr;
            begin
               for X in Columns'Range loop
                  declare M : constant DG.Point_Mapping := DG.To_Desktop
                    (P.Geometry, (DG.Pixel_Index (X), 0));
                  begin
                     if not M.Valid then quarantinePresentations; return; end if;
                     Columns (X) := Natural (M.Value.X);
                  end;
               end loop;
               for Y in r.y .. r.y + r.h - 1 loop
                  declare
                     M : constant DG.Point_Mapping := DG.To_Desktop
                       (P.Geometry, (0, DG.Pixel_Index (Y)));
                     Target_Row : array (0 .. Natural (P.Geometry.Width) - 1) of Unsigned_32
                       with Import, Address => P.Buffer + Storage_Offset (Y * P.Pitch),
                       Alignment => 1;
                     Row : Natural;
                  begin
                     if not M.Valid then quarantinePresentations; return; end if;
                     Row := Natural (M.Value.Y) * (fbPitch / 4);
                     for X in Columns'Range loop
                        Target_Row (X) := Source (Row + Columns (X));
                     end loop;
                  end;
               end loop;
            end;
         end if;
         copiedBytes := copiedBytes + Unsigned_64 (r.w) * Unsigned_64 (r.h) * 4;
         GM.Add (stagingCopies, Unsigned_64 (r.w) * Unsigned_64 (r.h) * 4);
      end copyRegion;

   begin
      if P.Enabled and then CP.Current (P.Transfer) = CP.Prepared then
         declare Replaced : Boolean; begin
            Compositor_Frame_Replacement.Replace
              (P.Transfer, P.Pool, P.Damage, P.Frame_Damage, nowMs, Replaced);
            if not Replaced then
               submitPreparedOutput (Output);
               return;
            end if;
         end;
         -- Preserve all undelivered damage, then render the latest scene into
         -- the already separate writer. No copying or in-flight cancellation.
      end if;
      if not P.Enabled or else not CP.Writable (P.Transfer) then
         return;
      end if;
      if requestSequence >= Unsigned_64'Last - 1 then
         debugPrint ("desktop: frame identifiers exhausted" & LF);
         quarantinePresentations;
      end if;
      if BP.Rendering (P.Pool) then
         -- Pending GPU work owns this writer; only poll, never draw or submit
         -- it again. New scene/input damage remains in the separate live set.
         Desktop_Compositor.Complete_Output (P.Buffer, BP.Writer (P.Pool), Output = 1, True, Completion);
      else
         if Compositor_Damage.Count (P.Damage) = 0 then return; end if;
         --  LAT-002: compose at the last moment that still makes the next
         --  latch, so input arriving until then is in it (Compositor_Pacing;
         --  without a known refresh, at once). The loop looks again within
         --  a millisecond while damage is pending.
         if not Bootstrap_CPU then
            declare
               Now_Us : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
            begin
               if Now_Us /= CuBit.Monotonic.Unavailable_Us and then
                 Compositor_Pacing.Compose_At (P.Pacing, Now_Us) > Now_Us
               then
                  return;
               end if;
            end;
         end if;
         if not BP.Writable (P.Pool, BP.Writer (P.Pool)) then exitCompositor (1); end if;
         -- Optional diagnostics piggyback on damage; production adds no HUD area.
         if Desktop_Input_Overlay.Enabled and then not Bootstrap_CPU then
            Compositor_Damage.Add (P.Damage,
              (0, 0, Natural'Min (900, Natural (P.Geometry.Width)),
               Natural'Min (128, Natural (P.Geometry.Height))));
         end if;
         Capture_Repair := P.Damage;
         -- Retain the output writer's history independently of GPU target repair.
         Writer_Repair := RP.Pending (P.Repaint, BP.Writer (P.Pool).Buffer);
         if nativeScene and then not Bootstrap_CPU then
            declare
               Started : Desktop_Compositor.Output_Start;
            begin
               Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Begin_Before);
               Desktop_Compositor.Begin_Output
                 ((P.Buffer, Unsigned_32 (P.Geometry.Width), Unsigned_32 (P.Geometry.Height),
                   Unsigned_32 (P.Pitch), 1), Unsigned_64 (P.Pitch) * Unsigned_64 (P.Geometry.Height),
                  BP.Writer (P.Pool), P.Geometry, Output = 1, Started, Capture_Repair, Writer_Repair);
               Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Begin_After);
               case Started is
                  when Desktop_Compositor.Deferred =>
                     Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Deferred); return;
                  when Desktop_Compositor.Start_Unsafe =>
                     Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Unsafe);
                     debugPrint ("desktop: renderer begin uncertain; writer retained" & LF);
                     exitCompositor (1);
                  when Desktop_Compositor.Started => null;
               end case;
            end;
         end if;
         Compositor_Damage.Capture (P.Damage, P.Frame_Damage, Captured);
         if not Captured then exitCompositor (1); end if;
         declare
            Merged : Unsigned_64 := 0;
         begin
            for I in 1 .. Compositor_Damage.Count (P.Frame_Damage) loop
               declare B : constant Rect := damageRectangle (Compositor_Damage.Item (P.Frame_Damage, I));
               begin Merged := Merged + Unsigned_64 (B.w) * Unsigned_64 (B.h); end;
            end loop;
            P.Breakdown := (Raw_Boxes => P.Raw_Boxes, Raw_Pixels => P.Raw_Pixels,
                            Rects => Unsigned_64 (Compositor_Damage.Count (P.Frame_Damage)),
                            Pixels => Merged, others => 0);
            P.Raw_Boxes := 0;
            P.Raw_Pixels := 0;
         end;
         latencyCompose (Output, P.Frame_Damage);
         if Bootstrap_CPU then
            renderOutput (Output, (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
         elsif not directOutput then
            RP.Take (P.Repaint, BP.Writer (P.Pool).Buffer, Repair);
            -- Render both histories into the command snapshot. GPU replay
            -- scissors to its own target repair; CPU paths retain their writer
            -- repair. Historical repair must not dirty other targets again.
            if Desktop_Compositor.Full_Output then
               for I in 1 .. Compositor_Damage.Count (Capture_Repair) loop
                  Compositor_Damage.Add (Repair, Compositor_Damage.Item (Capture_Repair, I));
               end loop;
            end if;
            P.Breakdown.Draw_Us := CuBit.Monotonic.Microseconds;
            if P.Staged then
               --  Staged: the private buffer has every earlier frame, so
               --  only this frame's damage is drawn; the scanout buffer's
               --  older repair is only copied out (with the damage).
               declare
                  Drawn : constant Compositor_Damage.State := P.Frame_Damage;
               begin
                  for I in 1 .. Compositor_Damage.Count (Drawn) loop
                     declare B : constant Rect := damageRectangle (Compositor_Damage.Item (Drawn, I));
                     begin
                        P.Breakdown.Repair_Pixels := P.Breakdown.Repair_Pixels + Unsigned_64 (B.w) * Unsigned_64 (B.h);
                        if nativeScene then renderOutputBanded (Output, B); else copyRegion (B); end if;
                     end;
                  end loop;
                  for I in 1 .. Compositor_Damage.Count (Repair) loop
                     Compositor_Damage.Add (P.Frame_Damage, Compositor_Damage.Item (Repair, I));
                  end loop;
               end;
            end if;
            for I in 1 .. (if P.Staged then 0 else Compositor_Damage.Count (Repair)) loop
               declare B : constant Rect := damageRectangle (Compositor_Damage.Item (Repair, I));
               begin P.Breakdown.Repair_Pixels := P.Breakdown.Repair_Pixels + Unsigned_64 (B.w) * Unsigned_64 (B.h); end;
               if nativeScene then
                  renderOutputBanded (Output, damageRectangle (Compositor_Damage.Item (Repair, I)));
               else
                  copyRegion (damageRectangle (Compositor_Damage.Item (Repair, I)));
               end if;
               --  A lent target is the scanout buffer: what its repair
               --  changed must reach the screen too (tests/compositor
               --  lent-scanout checks this rule).
               if P.Lent then
                  Compositor_Damage.Add (P.Frame_Damage, Compositor_Damage.Item (Repair, I));
               end if;
            end loop;
         end if;
         declare Done : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
         begin
            P.Breakdown.Draw_Us :=
              (if P.Breakdown.Draw_Us /= 0 and then Done /= CuBit.Monotonic.Unavailable_Us and then
                  Done >= P.Breakdown.Draw_Us
               then Done - P.Breakdown.Draw_Us else 0);
         end;
         if Bootstrap_CPU and then P.Lent then
            Compositor_Damage.Add (P.Frame_Damage, (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
         end if;
         BP.Start_Render (P.Pool, BP.Writer (P.Pool));
         if Bootstrap_CPU then
            Completion := Desktop_Compositor.Complete;
         else
            Desktop_Compositor.Complete_Output (P.Buffer, BP.Writer (P.Pool), Output = 1, False, Completion);
         end if;
      end if;
      case Completion is
         when Desktop_Compositor.Pending =>
            Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Pending);
            if not nativeScene then exitCompositor (1); end if;
            return;
         when Desktop_Compositor.Unsafe =>
            Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Unsafe);
            debugPrint ("desktop: renderer completion uncertain; writer retained" & LF);
            exitCompositor (1);
         when Desktop_Compositor.Retry =>
            -- The renderer has retired every reader/writer, but has no frame
            -- to publish (for example, a cold glyph upload needs recapture).
            -- Preserve fresh damage and mark this possibly partial target for
            -- full repair before reusing it; never send it to Display.
            if not nativeScene then exitCompositor (1); end if;
            Held := BP.Writer (P.Pool);
            if Held = BP.None then exitCompositor (1); end if;
            declare
               Cause : constant Desktop_Compositor.Retry_Cause := Desktop_Compositor.Last_Retry_Cause;
               Stalled : Boolean;
            begin
               if statsRetries (Cause) < Unsigned_64'Last then
                  statsRetries (Cause) := statsRetries (Cause) + 1;
               end if;
               Compositor_Stall_Watch.Retried (gpuStallWatch, nowMs,
                 Desktop_Compositor.Upload_Progress, GPU_Stall_Deadline_Ms, Stalled);
               if Stalled and then Desktop_Compositor.Full_Output then
                  gpuStallCause := Cause;
                  Renderer_Recovery := True;
                  Renderer_Recovery_Key := (Unsigned_64 (Output), Held.Epoch, Held.Serial, Unsigned_64 (Held.Buffer));
               end if;
            end;
            BP.Finish_Render (P.Pool, Held, BP.Failed_Quiescent);
            if BP.Faulted (P.Pool) then exitCompositor (1); end if;
            RP.Failed_Render (P.Repaint, Held.Buffer);
            Compositor_Damage.Restore (P.Damage, P.Frame_Damage);
            BP.Acquire (P.Pool, Next_Writer);
            if Next_Writer = BP.None then exitCompositor (1); end if;
            P.Buffer := (if P.Staged then P.Composed else P.Targets (Next_Writer.Buffer).Address);
            if Renderer_Recovery then
               RP.Invalidate (P.Repaint, (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
               Compositor_Damage.Add (P.Damage, (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
            end if;
            return;
         when Desktop_Compositor.Complete =>
            if not Bootstrap_CPU then Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Complete); end if;
            Compositor_Stall_Watch.Completed (gpuStallWatch);
      end case;
      if Desktop_Compositor.Full_Output and then not gpuProgress (Output).Completed then
         gpuProgress (Output).Completed := True;
         debugPrint ("DESKTOP-VULKAN: frame=COMPLETE output=" & Output'Image &
           " epoch=" & BP.Writer (P.Pool).Epoch'Image &
           " frame=" & BP.Writer (P.Pool).Serial'Image &
           " buffer=" & BP.Writer (P.Pool).Buffer'Image & LF);
      end if;
      -- Complete includes retirement of GPU readback before these CPU writes.
      -- Pool writer is still owned here; BP.Present below hands it to Display.
      if Desktop_Input_Overlay.Enabled and then not Bootstrap_CPU then
         Paint_Diagnostic (Output);
      end if;
      r := damageRectangle (Compositor_Damage.Bounds (P.Frame_Damage));
      if isEmpty (r) then exitCompositor (1); end if;
      --  Display copies only a frame's damage: the first scene frame after
      --  the bootstrap screen must cover the whole output (headless check).
      if not Bootstrap_CPU and then not firstSceneReported (Output) then
         firstSceneReported (Output) := True;
         debugPrint ("DESKTOP-FIRST-SCENE: output=" & Output'Image &
           " damage=" & Natural'Image (r.x) & Natural'Image (r.y) &
           Natural'Image (r.w) & Natural'Image (r.h) &
           " size=" & Natural'Image (Natural (P.Geometry.Width)) &
           Natural'Image (Natural (P.Geometry.Height)) & LF);
      end if;
      envelopeBytes := Unsigned_64 (r.w) * Unsigned_64 (r.h) * 4;
      --  Staged lending: the frame's boxes (its damage and the buffer-age
      --  repair) from the private buffer to the lent scanout buffer.
      if P.Staged then
         declare
            Started_Us : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
            Done_Us : Unsigned_64;
         begin
            for I in 1 .. Compositor_Damage.Count (P.Frame_Damage) loop
               declare B : constant Rect := damageRectangle (Compositor_Damage.Item (P.Frame_Damage, I));
               begin
                  Compositor_Stream_Copy.Copy_Box
                    (P.Targets (BP.Writer (P.Pool).Buffer).Address, P.Pitch, P.Composed, P.Pitch,
                     B.x, B.y, B.w, B.h);
               end;
            end loop;
            Compositor_Stream_Copy.Fence;
            Done_Us := CuBit.Monotonic.Microseconds;
            if Started_Us /= CuBit.Monotonic.Unavailable_Us and then Done_Us /= CuBit.Monotonic.Unavailable_Us
              and then Done_Us >= Started_Us
            then
               P.Breakdown.Write_Out_Us := Done_Us - Started_Us;
            end if;
         end;
      end if;
      BP.Finish_Render (P.Pool, BP.Writer (P.Pool), BP.Completed);
      DM.Record_Breakdown (P.Breakdown, CuBit.Monotonic.Microseconds);
      BP.Present (P.Pool, Held);
      if Held = BP.None then exitCompositor (1); end if;
      lastPresented (Output) := Held.Buffer;
      declare Frame : constant Compositor_Elapsed.Sample :=
        Compositor_Elapsed.Measure (Frame_Started, timingNow);
      begin
         if Frame.Valid then
            statsMaxFrameUs := Unsigned_64'Max (statsMaxFrameUs, Frame.Microseconds);
         end if;
      end;
      if not nativeScene and then not directOutput and then not sparseCopyAnnounced and then
        copiedBytes < envelopeBytes
      then
         sparseCopyAnnounced := True;
         debugPrint ("desktop: sparse output copy bytes=" & copiedBytes'Image &
           " envelope=" & envelopeBytes'Image & LF);
      end if;
      declare
         Started : Boolean;
         New_Token : Unsigned_64;
      begin
         CR.Allocate (requestSequence, New_Token);
         CP.Prepare (P.Transfer, New_Token, Started);
         if not Started then
            debugPrint ("desktop: invalid presentation transition" & LF);
            exitCompositor (1);
         end if;
      end;
      BP.Acquire (P.Pool, Next_Writer);
      if Next_Writer = BP.None then exitCompositor (1); end if;
      P.Buffer := (if P.Staged then P.Composed else P.Targets (Next_Writer.Buffer).Address);
      if directOutput then
         -- Switch write authority now, but leave missing pixels queued until
         -- visible work exists. In particular, input-time cursor restoration
         -- must never use the underlay belonging to the submitted slot.
         backBufferAddr := P.Buffer;
         cursorSaveValid := False;
      end if;
      Compositor_Latency.Frame_Ready
        (latencyLedger, Compositor_Latency.Output_Number (Output), CuBit.Monotonic.Microseconds);
      -- A refused IPC must not leave input drawing into the held target.
      submitPreparedOutput (Output);
   end pumpOutput;

   function renderingPending return Boolean is
     -- Pending begin work also needs a bounded retry: it has not entered
     -- BP.Rendering yet, and no completion event is guaranteed to wake us.
     (for some P of presentations => P.Enabled and then
        (CP.Current (P.Transfer) = CP.Prepared or else BP.Rendering (P.Pool) or else
         (nativeScene and then CP.Writable (P.Transfer) and then
          Compositor_Damage.Count (P.Damage) > 0)));

   procedure pumpPresentation is
   begin
      if Renderer_Recovery then
         declare
            P : Output_Presentation renames presentations (Output_Index (Renderer_Recovery_Key.Output));
            Result : Desktop_Compositor.Recovery_Result;
            use type Desktop_Compositor.Recovery_Result;
            Writer_Retired : constant Boolean := not BP.Faulted (P.Pool) and then
              not BP.Rendering (P.Pool) and then CP.Writable (P.Transfer) and then
              BP.Epoch (P.Pool) = Renderer_Recovery_Key.Epoch and then
              BP.Writer (P.Pool).Serial > Renderer_Recovery_Key.Frame;
         begin
            if BP.Epoch (P.Pool) /= Renderer_Recovery_Key.Epoch then
               debugPrint ("desktop: recovery output epoch changed; backing retained" & LF);
               exitCompositor (1);
            end if;
            -- Establish actual full repaint coverage; its bounding box alone
            -- cannot establish that disjoint damage covers every pixel.
            RP.Invalidate (P.Repaint,
              (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
            Compositor_Damage.Add (P.Damage,
              (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
            Desktop_Compositor.Recover_Renderer
              (Renderer_Recovery_Key, Writer_Retired, True, Result);
            case Result is
               when Desktop_Compositor.Recovery_Complete =>
                  Renderer_Recovery := False;
                  softwareAnnounced := True;
                  debugPrint ("desktop: software rendering (GPU scene stalled" & Natural'Image (GPU_Stall_Deadline_Ms) &
                    " ms, cause=" & Desktop_Compositor.Retry_Cause'Image (gpuStallCause) &
                    " peak_layers=" & Natural'Image (Desktop_Compositor.Peak_Scene_Layers) &
                    "; switched at runtime)" & LF);
                  Desktop_Renderer_Report.Post (Desktop_Renderer_Report.Fallback_Entry
                    (Desktop_Renderer_Report.GR.Scene_Stalled, 0, Desktop_Renderer_Report.GR.Milliseconds (nowMs)));
               when Desktop_Compositor.Recovery_Pending => null;
               when Desktop_Compositor.Recovery_Unsafe =>
                  debugPrint ("desktop: renderer recovery uncertain; backing retained" & LF);
                  exitCompositor (1);
            end case;
         end;
         return;
      end if;
      if backBufferReady and then not outputDrainRequested and then not shutdownRequested then
         for Output in Output_Index loop
            pumpOutput (Output);
         end loop;
      end if;
   end pumpPresentation;

   procedure fillRectUntimed (x, y, w, h : Natural; color : Unsigned_32;
                       Use_Compositor : Boolean := True) is
      minX : Natural := x;
      minY : Natural := y;
      maxX : Natural := x + w;
      maxY : Natural := y + h;
      Target : System.Address := backBufferAddr;
      Pitch : Natural := fbPitch;
   begin
      if w = 0 or else h = 0 or else x >= fbWidth or else y >= fbHeight then
         return;
      end if;

      if clipEnabled then
         if minX < clipRect.x then
            minX := clipRect.x;
         end if;
         if minY < clipRect.y then
            minY := clipRect.y;
         end if;
         if maxX > clipRect.x + clipRect.w then
            maxX := clipRect.x + clipRect.w;
         end if;
         if maxY > clipRect.y + clipRect.h then
            maxY := clipRect.y + clipRect.h;
         end if;
      end if;

      if maxX > fbWidth then
         maxX := fbWidth;
      end if;
      if maxY > fbHeight then
         maxY := fbHeight;
      end if;
      if minX >= maxX or else minY >= maxY then
         return;
      end if;

      if nativeOutputPass then
         declare
            R : constant DG.Physical_Rectangle := physicalClip
              ((minX, minY, maxX - minX, maxY - minY));
            O : Output_Presentation renames presentations (activeOutput);
            Drawn, Must_Restart : Boolean;
         begin
            if Use_Compositor and then not Bootstrap_CPU then
               Desktop_Compositor.Draw_Fill
                 ((O.Buffer, Unsigned_32 (O.Geometry.Width), Unsigned_32 (O.Geometry.Height), Unsigned_32 (O.Pitch), 1),
                  Unsigned_64 (O.Pitch) * Unsigned_64 (O.Geometry.Height), R, color,
                  activeOutput = 1, Drawn, Must_Restart);
               if Must_Restart then exitCompositor (1); end if;
               if Drawn then return; end if;
            end if;
            minX := Natural (R.Left); minY := Natural (R.Top);
            maxX := Natural (R.Right); maxY := Natural (R.Bottom);
            Target := presentations (activeOutput).Buffer;
            Pitch := presentations (activeOutput).Pitch;
         end;
         if minX >= maxX or else minY >= maxY then return; end if;
      end if;
      if Target = System.Null_Address then
         return;
      end if;

      --  Rect fills dominate compositor redraws. Clip and pick the target
      --  once, then fill the rows through the proved Client_Raster.Fill
      --  (built without run-time checks, at -O3).
      if Pitch mod 4 /= 0 or else maxX > Pitch / 4 then
         return;
      end if;
      declare
         Row_Words : constant Positive := Pitch / 4;
         --  SEC-025: own: the frame Desktop is drawing (its private target or scene, or a
         --  scanout buffer display.svc lent it); no peer writes it while Desktop draws.
         Rows : Client_Raster.Pixels (0 .. (maxY - minY - 1) * Row_Words + maxX - 1)
           with Import, Address => Target + Storage_Offset (minY * Pitch);
      begin
         Client_Raster.Fill (Rows, Row_Words, (minX, 0, maxX - minX, maxY - minY), color);
      end;
   end fillRectUntimed;

   --  The pixels of x, y, w, h inside the clip and the frame buffer: what a
   --  primitive drawing that rectangle covers (timing builds' per-path
   --  attribution).
   function clippedPixels (x, y, w, h : Natural) return Unsigned_64 is
      L : Natural := x;
      T : Natural := y;
      R : Natural := x + w;
      B : Natural := y + h;
   begin
      if not Desktop_Timing_Policy.Enabled then
         return 0;
      end if;
      if clipEnabled then
         L := Natural'Max (L, clipRect.x); T := Natural'Max (T, clipRect.y);
         R := Natural'Min (R, clipRect.x + clipRect.w); B := Natural'Min (B, clipRect.y + clipRect.h);
      end if;
      R := Natural'Min (R, fbWidth); B := Natural'Min (B, fbHeight);
      --  Drawing an output, the frame's damage clips (unscaled outputs:
      --  logical and physical pixels are the same).
      if nativeOutputPass then
         L := Natural'Max (L, Natural (outputDamage.Left)); T := Natural'Max (T, Natural (outputDamage.Top));
         R := Natural'Min (R, Natural (outputDamage.Right)); B := Natural'Min (B, Natural (outputDamage.Bottom));
      end if;
      return (if L < R and then T < B then Unsigned_64 (R - L) * Unsigned_64 (B - T) else 0);
   end clippedPixels;

   procedure fillRect (x, y, w, h : Natural; color : Unsigned_32;
                       Use_Compositor : Boolean := True) is
   begin
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Fill);
      fillRectUntimed (x, y, w, h, color, Use_Compositor);
      Desktop_Path_Timing.Leave (clippedPixels (x, y, w, h));
   end fillRect;

   wallpaperCullAnnounced : Boolean := False;
   procedure drawWallpaper (Cull_Windows : Boolean := False) is
      use type DG.Physical_Rectangle;
      Area : Rect := (0, 0, fbWidth, fbHeight);
      --  The appearance's backdrop, or its flat colour while its image file
      --  is unavailable (loaded on first use; docs/assets.md).
      shown : Desktop_Backdrop_Style.Backdrop;
   begin
      Desktop_Wallpaper_Assets.Resolve (appearance, shown);
      if nativeOutputPass then
         -- The shell subsequently fills every visible window body opaquely.
         -- Only skip a complete damage rectangle: no fragmentation, allocation
         -- or assumption about client opacity. Match fillRect's logical clamp
         -- and its proved physical clip, including fractional DPI/rotation.
         if Cull_Windows and then not clipEnabled and then not repaintChecking then
            for I in store.Surfaces'Range loop
               if store.Surfaces (I).used and then not store.Surfaces (I).minimized and then
                 store.Surfaces (I).id /= compositionExcludedSurface and then
                 (store.Surfaces (I).flags and SURFACE_FLAG_WINDOW) /= 0
               then
                  declare
                     Body_Area : constant Rect := clampRect
                       ((store.Surfaces (I).x, store.Surfaces (I).y, store.Surfaces (I).w, store.Surfaces (I).h));
                  begin
                     if not isEmpty (Body_Area) and then physicalClip (Body_Area) = outputDamage then
                        if not wallpaperCullAnnounced then
                           debugPrint ("desktop: fully covered wallpaper skipped" & LF);
                           wallpaperCullAnnounced := True;
                        end if;
                        return;
                     end if;
                  end;
               end if;
            end loop;
         end if;
         declare P : Output_Presentation renames presentations (activeOutput); begin
            declare Drawn, Must_Restart : Boolean; begin
               Desktop_Compositor.Draw_Backdrop
                 ((P.Buffer, Unsigned_32 (P.Geometry.Width),
                   Unsigned_32 (P.Geometry.Height), Unsigned_32 (P.Pitch), 1),
                  Unsigned_64 (P.Pitch) * Unsigned_64 (P.Geometry.Height),
                  outputDamage, shown, activeOutput = 1, Drawn, Must_Restart);
               if Must_Restart then exitCompositor (1); end if;
               if Drawn then return; end if;
            end;
            --  Occlusion: window bodies are filled opaquely afterwards, so the
            --  wallpaper is painted only outside the largest body in this
            --  damage (at most four strips, Compositor_Repaint.Before_Draw).
            --  A window repaint used to copy every wallpaper row under it
            --  first, then overwrite them.
            declare
               Damage_Box : constant Compositor_Damage.Box :=
                 (Natural (outputDamage.Left), Natural (outputDamage.Top),
                  Natural (outputDamage.Right), Natural (outputDamage.Bottom));
               Covered : Compositor_Damage.Box := (0, 0, 0, 0);
               Best : Unsigned_64 := 0;
            begin
               if Cull_Windows and then not clipEnabled and then not repaintChecking then
                  for I in store.Surfaces'Range loop
                     if store.Surfaces (I).used and then not store.Surfaces (I).minimized and then
                       store.Surfaces (I).id /= compositionExcludedSurface and then
                       (store.Surfaces (I).flags and SURFACE_FLAG_WINDOW) /= 0
                     then
                        declare
                           Body_Area : constant Rect := clampRect
                             ((store.Surfaces (I).x, store.Surfaces (I).y,
                               store.Surfaces (I).w, store.Surfaces (I).h));
                           Seen : constant DG.Physical_Rectangle :=
                             (if isEmpty (Body_Area) then DG.Empty else physicalClip (Body_Area));
                        begin
                           if Seen.Left < Seen.Right and then Seen.Top < Seen.Bottom and then
                             Unsigned_64 (Seen.Right - Seen.Left) * Unsigned_64 (Seen.Bottom - Seen.Top) > Best
                           then
                              Best := Unsigned_64 (Seen.Right - Seen.Left) * Unsigned_64 (Seen.Bottom - Seen.Top);
                              Covered := (Natural (Seen.Left), Natural (Seen.Top),
                                          Natural (Seen.Right), Natural (Seen.Bottom));
                           end if;
                        end;
                     end if;
                  end loop;
               end if;
               if Compositor_Damage.Valid (Damage_Box) then
                  for Region of RP.Before_Draw (Damage_Box, Covered, (0, 0, 0, 0), Best > 0) loop
                     if Compositor_Damage.Valid (Region) then
                        Desktop_Wallpaper_Layers.Paint
                          (Natural (activeOutput),
                           P.Buffer, Natural (P.Geometry.Width), Natural (P.Geometry.Height),
                           P.Pitch, Region.Left, Region.Top,
                           Region.Right - Region.Left, Region.Bottom - Region.Top, shown);
                     end if;
                  end loop;
               end if;
            end;
         end;
         return;
      end if;
      if clipEnabled then Area := clipRect; end if;
      if backBufferAddr = System.Null_Address or else isEmpty (Area) then
         return;
      end if;
      -- Aspect-fill each monitor independently. The backing scene has a
      -- wider row pitch, but this call touches only its clipped local pixels.
      for Output in Output_Index loop
         if presentations (Output).Enabled then
            declare
               P : Output_Presentation renames presentations (Output);
               R : constant Rect := localLogicalDamage (Output, Area);
               B : constant Rect := logicalBounds (P.Geometry);
            begin
               if not isEmpty (R) then
                  Desktop_Wallpaper_Layers.Paint
                    (Natural (Output), backBufferAddr + Storage_Offset
                       (Natural (P.Geometry.Y) * fbPitch +
                        Natural (P.Geometry.X) * 4),
                     B.w, B.h,
                     fbPitch, R.x, R.y, R.w, R.h, shown);
               end if;
            end;
         end if;
      end loop;
   end drawWallpaper;

   procedure drawDappledShadowUntimed (x, y, w, h : Natural) is
   begin
      if w = 0 or else h = 0 then
         return;
      end if;

      if nativeOutputPass and then Desktop_Compositor.Full_Output then
         declare
            O : Output_Presentation renames presentations (activeOutput);
            Drawn, Must_Restart : Boolean;
         begin
            Desktop_Compositor.Draw_Shadow
              ((O.Buffer, Unsigned_32 (O.Geometry.Width),
                Unsigned_32 (O.Geometry.Height), Unsigned_32 (O.Pitch), 1),
               Unsigned_64 (O.Pitch) * Unsigned_64 (O.Geometry.Height),
               (DG.Logical_Coordinate (x), DG.Logical_Coordinate (y),
                DG.Logical_Coordinate (x + w), DG.Logical_Coordinate (y + h)),
               physicalClip ((x, y, w + DROP_SHADOW_DEPTH, h + DROP_SHADOW_DEPTH)),
               C_BLACK, activeOutput = 1, Drawn, Must_Restart);
            if Must_Restart then exitCompositor (1); end if;
            if Drawn then return; end if;
         end;
      end if;

      --  A screen-anchored checker leaves half of the underlying scene
      --  visible. Besides looking lighter than a solid slab, keeping parity
      --  anchored to absolute coordinates prevents the pattern itself from
      --  crawling as a window moves.
      --  Each strip only when the pass can see it (passSees).
      if passSees ((x + w, y + DROP_SHADOW_DEPTH, DROP_SHADOW_DEPTH, h)) then
         for yy in y + DROP_SHADOW_DEPTH .. y + h + DROP_SHADOW_DEPTH - 1 loop
            for xx in x + w .. x + w + DROP_SHADOW_DEPTH - 1 loop
               if (xx + yy) mod 2 = 0 then
                  putPixel (xx, yy, C_BLACK);
               end if;
            end loop;
         end loop;
      end if;

      if w > DROP_SHADOW_DEPTH and then passSees ((x + DROP_SHADOW_DEPTH, y + h, w - DROP_SHADOW_DEPTH, DROP_SHADOW_DEPTH)) then
         for yy in y + h .. y + h + DROP_SHADOW_DEPTH - 1 loop
            for xx in x + DROP_SHADOW_DEPTH .. x + w - 1 loop
               if (xx + yy) mod 2 = 0 then
                  putPixel (xx, yy, C_BLACK);
               end if;
            end loop;
         end loop;
      end if;
   end drawDappledShadowUntimed;

   procedure drawDappledShadow (x, y, w, h : Natural) is
   begin
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Blend);
      drawDappledShadowUntimed (x, y, w, h);
      Desktop_Path_Timing.Leave (clippedPixels (x, y, w, h));
   end drawDappledShadow;

   procedure strokeRect
      (x, y, w, h : Natural; light : Unsigned_32; dark : Unsigned_32)
   is
   begin
      if w < 2 or else h < 2 then
         return;
      end if;

      fillRect (x, y, w, 1, light);
      fillRect (x, y, 1, h, light);
      fillRect (x, y + h - 1, w, 1, dark);
      fillRect (x + w - 1, y, 1, h, dark);
   end strokeRect;


   function blendPixel
      (src : Unsigned_32;
       dst : Unsigned_32;
       alpha : Natural) return Unsigned_32
   is
      inv  : constant Natural := 255 - alpha;
      sr   : constant Natural := Natural (Shift_Right (src, 16) and 16#FF#);
      sg   : constant Natural := Natural (Shift_Right (src, 8) and 16#FF#);
      sb   : constant Natural := Natural (src and 16#FF#);
      dr   : constant Natural := Natural (Shift_Right (dst, 16) and 16#FF#);
      dg   : constant Natural := Natural (Shift_Right (dst, 8) and 16#FF#);
      db   : constant Natural := Natural (dst and 16#FF#);
      rr   : constant Natural := (sr * alpha + dr * inv + 127) / 255;
      rg   : constant Natural := (sg * alpha + dg * inv + 127) / 255;
      rb   : constant Natural := (sb * alpha + db * inv + 127) / 255;
   begin
      return Shift_Left (Unsigned_32 (rr), 16) or
             Shift_Left (Unsigned_32 (rg), 8) or
             Unsigned_32 (rb);
   end blendPixel;

   function iconPixelOver
      (srcARGB : Unsigned_32;
       bg      : Unsigned_32) return Unsigned_32
   is
      alpha : constant Natural :=
         Natural (Shift_Right (srcARGB, 24) and 16#FF#);
      src   : constant Unsigned_32 := srcARGB and 16#00FF_FFFF#;
   begin
      if alpha = 0 then
         return bg;
      elsif alpha = 255 then
         return src;
      else
         return blendPixel (src, bg, alpha);
      end if;
   end iconPixelOver;

   function premultipliedPixelOver
      (srcARGB : Unsigned_32;
       bg      : Unsigned_32) return Unsigned_32
   is
      alpha : constant Natural :=
         Natural (Shift_Right (srcARGB, 24) and 16#FF#);
      inv   : constant Natural := 255 - alpha;
      sr    : constant Natural :=
         Natural (Shift_Right (srcARGB, 16) and 16#FF#);
      sg    : constant Natural :=
         Natural (Shift_Right (srcARGB, 8) and 16#FF#);
      sb    : constant Natural := Natural (srcARGB and 16#FF#);
      dr    : constant Natural := Natural (Shift_Right (bg, 16) and 16#FF#);
      dg    : constant Natural := Natural (Shift_Right (bg, 8) and 16#FF#);
      db    : constant Natural := Natural (bg and 16#FF#);
      rr    : constant Natural := sr + (dr * inv + 127) / 255;
      rg    : constant Natural := sg + (dg * inv + 127) / 255;
      rb    : constant Natural := sb + (db * inv + 127) / 255;
   begin
      if alpha = 0 then
         return bg;
      elsif alpha = 255 then
         return srcARGB and 16#00FF_FFFF#;
      else
         return Shift_Left (Unsigned_32 (Natural'Min (rr, 255)), 16) or
                Shift_Left (Unsigned_32 (Natural'Min (rg, 255)), 8) or
                Unsigned_32 (Natural'Min (rb, 255));
      end if;
   end premultipliedPixelOver;

   --  Application icons are drawn 1:1 from the exported edge nearest the
   --  output's density (Icon_Edge_Choice), centred in the physical span of
   --  their logical box, never resampled: crisp at 100%, 125% or 200%.
   Exported_Edges : constant Icon_Edge_Choice.Edge_List :=
     [for I in 1 .. Desktop_Icons.Edges'Length => Desktop_Icons.Edges (Desktop_Icons.Edge_Index (I))];

   --  A logical coordinate's physical pixel edge on Screen, before rotation,
   --  rounded as Compositor_Affine rounds surface edges (half down).
   function unrotatedEdge (Logical : Integer; Origin : DG.Output_Origin; Scale : DG.UI_Scale)
     return Integer
   is
      Numerator : constant Long_Long_Integer :=
        2 * Long_Long_Integer (Scale.Numerator) * (Long_Long_Integer (Logical) - Long_Long_Integer (Origin)) -
        Long_Long_Integer (Scale.Denominator);
      Denominator : constant Long_Long_Integer := 2 * Long_Long_Integer (Scale.Denominator);
   begin
      --  Ceiling division; Ada's "/" truncates toward zero.
      return Integer (if Numerator <= 0 then Numerator / Denominator
                      else (Numerator + Denominator - 1) / Denominator);
   end unrotatedEdge;

   --  One native-storage pixel of the active output, through the selected
   --  renderer when it captures the output (putPixel's rule), else written.
   procedure putNativePixel (px, py : DG.Pixel_Index; color : Unsigned_32) is
      O : Output_Presentation renames presentations (activeOutput);
      Drawn, Must_Restart : Boolean;
   begin
      if Desktop_Compositor.Full_Output and then not Bootstrap_CPU then
         Desktop_Compositor.Draw_Fill
           ((O.Buffer, Unsigned_32 (O.Geometry.Width), Unsigned_32 (O.Geometry.Height), Unsigned_32 (O.Pitch), 1),
            Unsigned_64 (O.Pitch) * Unsigned_64 (O.Geometry.Height), (px, py, px + 1, py + 1), color,
            activeOutput = 1, Drawn, Must_Restart);
         if Must_Restart then exitCompositor (1); end if;
         if Drawn then return; end if;
      end if;
      if O.Buffer = System.Null_Address then return; end if;
      declare
         pixel : Unsigned_32 with
           Import, Address => O.Buffer + Storage_Offset (Natural (py) * O.Pitch + Natural (px) * 4);
      begin
         pixel := color;
      end;
   end putNativePixel;

   --  Icon id, designed design logical pixels square at (x, y), over bg.
   procedure drawIconUntimed
      (id : Desktop_Icons.Icon_ID;
       x, y : Natural;
       bg   : Unsigned_32;
       design : Icon_Edge_Choice.Edge := Desktop_Icons.ICON_SIZE)
   is
      pixel : Unsigned_32;
   begin
      if not nativeOutputPass then
         --  The legacy direct framebuffer is 1x: the design edge's export
         --  if there is one, else the nearest.
         declare
            Edge : constant Desktop_Icons.Edge_Index :=
              Desktop_Icons.Edge_Index (Icon_Edge_Choice.Nearest (Exported_Edges, design, 1, 1));
            Item : constant Desktop_Icon_Pixels.Asset := (Desktop_Icon_Pixels.Application, id, Edge);
            Size : constant Positive := Desktop_Icons.Edges (Edge);
            Left : constant Integer := Icon_Edge_Choice.Centered (x, x + design, Size);
            Top : constant Integer := Icon_Edge_Choice.Centered (y, y + design, Size);
         begin
            for yy in 0 .. Size - 1 loop
               for xx in 0 .. Size - 1 loop
                  pixel := Desktop_Icon_Pixels.Pixel (Item, xx, yy);
                  if Shift_Right (pixel, 24) /= 0 and then Left + xx >= 0 and then Top + yy >= 0 then
                     putPixel (Left + xx, Top + yy, iconPixelOver (pixel, bg));
                  end if;
               end loop;
            end loop;
         end;
         return;
      end if;
      declare
         O : Output_Presentation renames presentations (activeOutput);
         Screen : constant DG.Output := O.Geometry;
         Rotated : constant Boolean := Screen.Rotation in DG.Clockwise_90 | DG.Clockwise_270;
         --  The output's extent before rotation.
         Wide : constant Natural := Natural (if Rotated then Screen.Height else Screen.Width);
         High : constant Natural := Natural (if Rotated then Screen.Width else Screen.Height);
         Edge : constant Desktop_Icons.Edge_Index := Desktop_Icons.Edge_Index
           (Icon_Edge_Choice.Nearest (Exported_Edges, design,
              Icon_Edge_Choice.Scale_Part (Screen.Scale.Numerator),
              Icon_Edge_Choice.Scale_Part (Screen.Scale.Denominator)));
         Item : constant Desktop_Icon_Pixels.Asset := (Desktop_Icon_Pixels.Application, id, Edge);
         Size : constant Positive := Desktop_Icons.Edges (Edge);
         Box_Left : constant Integer := unrotatedEdge (x, Screen.X, Screen.Scale);
         Box_Top : constant Integer := unrotatedEdge (y, Screen.Y, Screen.Scale);
         Box_Right : constant Integer := unrotatedEdge (x + design, Screen.X, Screen.Scale);
         Box_Bottom : constant Integer := unrotatedEdge (y + design, Screen.Y, Screen.Scale);
         Left : constant Integer := Icon_Edge_Choice.Centered (Box_Left, Box_Right, Size);
         Top : constant Integer := Icon_Edge_Choice.Centered (Box_Top, Box_Bottom, Size);
         --  The square's part on the output (it may hang over an edge).
         First_X : constant Natural := Natural (Integer'Max (0, -Left));
         First_Y : constant Natural := Natural (Integer'Max (0, -Top));
         Last_X : constant Integer := Integer'Min (Size, Wide - Left) - 1;
         Last_Y : constant Integer := Integer'Min (Size, High - Top) - 1;
         --  Logical clip and damage, as native-storage pixels.
         Clip : constant DG.Physical_Rectangle :=
           (if clipEnabled then physicalClip (clipRect) else outputDamage);
         Drawn, Must_Restart : Boolean;
         px, py : Natural;
      begin
         if Last_X < Integer (First_X) or else Last_Y < Integer (First_Y) then return; end if;
         Desktop_Compositor.Draw_Icon
           ((O.Buffer, Unsigned_32 (Screen.Width), Unsigned_32 (Screen.Height), Unsigned_32 (O.Pitch), 1),
            Unsigned_64 (O.Pitch) * Unsigned_64 (Screen.Height), Screen, Item,
            (DG.Pixel_Edge (Left + Integer (First_X)), DG.Pixel_Edge (Top + Integer (First_Y)),
             DG.Pixel_Edge (Left + Last_X + 1), DG.Pixel_Edge (Top + Last_Y + 1)),
            First_X, First_Y, Clip, activeOutput = 1, Drawn, Must_Restart);
         if Must_Restart then exitCompositor (1); end if;
         if Drawn then return; end if;
         --  Software renderers: the same square, pixel for pixel, rotated
         --  into native storage as Compositor_Affine rotates surfaces.
         for yy in First_Y .. Last_Y loop
            for xx in First_X .. Last_X loop
               pixel := Desktop_Icon_Pixels.Pixel (Item, xx, yy);
               if Shift_Right (pixel, 24) /= 0 then
                  case Screen.Rotation is
                     when DG.Unrotated => px := Left + xx; py := Top + yy;
                     when DG.Clockwise_90 => px := Natural (Screen.Width) - 1 - (Top + yy); py := Left + xx;
                     when DG.Clockwise_180 =>
                        px := Natural (Screen.Width) - 1 - (Left + xx);
                        py := Natural (Screen.Height) - 1 - (Top + yy);
                     when DG.Clockwise_270 => px := Top + yy; py := Natural (Screen.Height) - 1 - (Left + xx);
                  end case;
                  if px >= Natural (Clip.Left) and then px < Natural (Clip.Right) and then
                    py >= Natural (Clip.Top) and then py < Natural (Clip.Bottom)
                  then
                     putNativePixel (DG.Pixel_Index (px), DG.Pixel_Index (py), iconPixelOver (pixel, bg));
                  end if;
               end if;
            end loop;
         end loop;
      end;
   end drawIconUntimed;

   procedure drawIcon
      (id : Desktop_Icons.Icon_ID;
       x, y : Natural;
       bg   : Unsigned_32;
       design : Icon_Edge_Choice.Edge := Desktop_Icons.ICON_SIZE)
   is
   begin
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Icon);
      drawIconUntimed (id, x, y, bg, design);
      Desktop_Path_Timing.Leave (0);
   end drawIcon;

   --  The toolkit's one measure (CuBit.Fonts.Width): kerned, unrounded
   --  advances, the pen positions drawUIText places glyphs at. Converts
   --  UTF-8 into the face's Windows-1252 encoding first (Client_Text_Encoding).
   function uiTextWidth (s : String; face : CuBit.Fonts.Face := CuBit.Fonts.Sans) return Natural is
     (CuBit.Fonts.Width (face, Client_Text_Encoding.Face_Text (s)));

   --  CPU text (bootstrap and fallback): blend ch's ink with its pen at Pen
   --  (quarter-pixel phase), coverage through the ink's Glyph_Gamma row like
   --  every other glyph path. The run's background is already drawn.
   procedure drawUIGlyphUntimed
      (Pen  : Glyph_Pen.Position;
       y    : Natural;
       ch   : Character;
       fg   : Unsigned_32;
       face : CuBit.Fonts.Face)
   is
      glyph : constant CuBit.Fonts.Glyph_Access :=
        CuBit.Fonts.Get (face, ch, CuBit.Fonts.Normal, Glyph_Pen.Phase_Of (Pen));
      Ink_Row : constant Glyph_Gamma.Bucket := Glyph_Gamma.Bucket_Of (fg);
      --  The ink box in logical coordinates; it may start left of 0.
      Left : constant Integer := Glyph_Pen.Pixel_Of (Pen) - CuBit.Fonts.Origin + Natural (glyph.Ink_Left);
      Top : constant Natural := y + Natural (glyph.Ink_Top);
      Width : constant Natural := Natural (glyph.Ink_Width);
      Height : constant Natural := Natural (glyph.Ink_Height);
      Column0 : constant Natural := Natural (glyph.Ink_Left);
      Row0 : constant Natural := Natural (glyph.Ink_Top);
   begin
      if Width = 0 or else Height = 0 or else Column0 + Width > CuBit.Fonts.Max_Width or else
        Row0 + Height > CuBit.Fonts.Coverage'Length (1)
      then return; end if;

      if nativeOutputPass then
         declare
            O : Output_Presentation renames presentations (activeOutput);
            Visible_Left : constant Natural := Natural (Integer'Max (0, Left));
            Damage : constant DG.Physical_Rectangle :=
              (if Left + Width <= 0 then DG.Empty
               else physicalClip ((Visible_Left, Top, Left + Width - Visible_Left, Height)));
            Cell : constant DG.Logical_Rectangle :=
              (DG.Logical_Coordinate (Left), DG.Logical_Coordinate (Top),
               DG.Logical_Coordinate (Left + Width), DG.Logical_Coordinate (Top + Height));
         begin
            if Damage.Left >= Damage.Right or else Damage.Top >= Damage.Bottom then return; end if;
            for Y in Natural (Damage.Top) .. Natural (Damage.Bottom) - 1 loop
               for X in Natural (Damage.Left) .. Natural (Damage.Right) - 1 loop
                  declare
                     M : constant Compositor_Sampling.Sample := Compositor_Sampling.Map
                       (O.Geometry, (DG.Pixel_Index (X), DG.Pixel_Index (Y)), Cell,
                        DG.Physical_Extent (Width), DG.Physical_Extent (Height));
                  begin
                     if M.Valid then
                        declare
                           Target : Unsigned_32 with Import, Address => O.Buffer + Storage_Offset (Y * O.Pitch + X * 4);
                           Coverage : constant Unsigned_8 :=
                             glyph.Alpha (Row0 + Natural (M.Y), Column0 + Natural (M.X));
                        begin
                           if Coverage /= 0 then
                              Target := Client_Glyph_Blend.Ink (fg, Target, Ink_Row, Coverage);
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end loop;
         end;
         return;
      end if;
      for yy in 0 .. Height - 1 loop
         for xx in 0 .. Width - 1 loop
            declare
               Coverage : constant Unsigned_8 := glyph.Alpha (Row0 + yy, Column0 + xx);
            begin
               if Coverage /= 0 and then Left + xx >= 0 then
                  putPixel (Left + xx, Top + yy, Client_Glyph_Blend.Ink
                    (fg, readBackPixel (Left + xx, Top + yy), Ink_Row, Coverage));
               end if;
            end;
         end loop;
      end loop;
   end drawUIGlyphUntimed;

   procedure drawUIGlyph
      (Pen  : Glyph_Pen.Position;
       y    : Natural;
       ch   : Character;
       fg   : Unsigned_32;
       face : CuBit.Fonts.Face)
   is
   begin
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Text);
      drawUIGlyphUntimed (Pen, y, ch, fg, face);
      Desktop_Path_Timing.Leave (0);
   end drawUIGlyph;

   procedure Paint_Diagnostic (Output : Output_Index) is
      O : Output_Presentation renames presentations (Output);
      W : constant Natural := Natural'Min (900, Natural (O.Geometry.Width));
      H : constant Natural := Natural'Min (128, Natural (O.Geometry.Height));
      procedure Pixel (X, Y : Natural; Color : Unsigned_32) is
      begin
         if X >= W or else Y >= H then return; end if;
         declare Target : Unsigned_32 with Import,
           Address => O.Buffer + Storage_Offset (Y * O.Pitch + X * 4), Alignment => 1;
         begin Target := Color; end;
      end Pixel;
      procedure Line (Y : Natural; Text : String) is
         procedure Place (Index : Positive; C : Character; Pen : Glyph_Pen.Position) is
            pragma Unreferenced (Index);
            Glyph : constant CuBit.Fonts.Glyph_Access := CuBit.Fonts.Get (CuBit.Fonts.Sans, C);
            Left : constant Integer := Glyph_Pen.Nearest (Pen) - CuBit.Fonts.Origin;
         begin
            for YY in 0 .. CuBit.Fonts.Line_Height - 1 loop
               for XX in 0 .. CuBit.Fonts.Max_Width - 1 loop
                  if Glyph.Alpha (YY, XX) >= 128 and then Left + XX >= 0 then
                     Pixel (Left + XX, Y + YY, 16#00FFFFFF#);
                  end if;
               end loop;
            end loop;
         end Place;
         procedure Each is new CuBit.Fonts.Lay_Out (Place);
      begin
         Each (CuBit.Fonts.Sans, Text, 8);
      end Line;
   begin
      if not BP.Rendering (O.Pool) or else not CP.Writable (O.Transfer) or else
        BP.Writer (O.Pool) = BP.None or else O.Buffer = System.Null_Address
      then exitCompositor (1); end if;
      if Diagnostic_Frames < Unsigned_64'Last then Diagnostic_Frames := Diagnostic_Frames + 1; end if;
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop Pixel (X, Y, 16#00203648#); end loop;
      end loop;
      Line (2, "IN1 selected " & (if Desktop_Compositor.Full_Output then "GPU" else "CPU") &
        " loop=" & Decimal (Diagnostic_Loops) & " frame=" & Decimal (Diagnostic_Frames) &
        " pipe=" & (if Diagnostic_Pipeline_Valid then
          Diagnostic_Pipeline_Stage'Image & "/" & Diagnostic_Pipeline_Index'Image & "/" & Diagnostic_Pipeline_Result'Image
          else "unavailable"));
      Line (22, "raw key/mouse=" & Decimal (Input_Diagnostic.Raw_Key) & "/" & Decimal (Input_Diagnostic.Raw_Pointer) &
        " legacy key/mouse=" & Decimal (Input_Diagnostic.Legacy_Key) & "/" & Decimal (Input_Diagnostic.Legacy_Pointer));
      Line (42, "key=" & Decimal (Diagnostic_Keys) & " mouse=" & Decimal (Diagnostic_Mouse) &
        " button=" & Decimal (Diagnostic_Buttons) & " request=" & Decimal (Diagnostic_Requests));
      Line (62, "reject wire/delivery/duplicate/full=" & Decimal (Input_Diagnostic.Invalid_Wire) & "/" & Decimal (Input_Diagnostic.Bad_Delivery) &
        "/" & Decimal (Input_Diagnostic.Duplicate) & "/" & Decimal (Input_Diagnostic.Full) & " sources=" & Decimal (Input_Diagnostic.Sources));
      Line (82, "raw bits payload/snapshot=" & Decimal (Input_Diagnostic.Payload_Buttons) & "/" & Decimal (Input_Diagnostic.Snapshot_Buttons) &
        " seat=" & Decimal (Input_Diagnostic.Seat_Buttons) & " gaps=" & Decimal (Input_Diagnostic.Gaps) & " drops=" &
        (if Input_Diagnostic.Drops_Valid then Decimal (Input_Diagnostic.Drops) else "unavailable"));
      Line (102, "pointer age ms last/max=" & Decimal (Input_Diagnostic.Last_Age) & "/" & Decimal (Input_Diagnostic.Max_Age) &
        " " & (case Input_Diagnostic.Age_Status is
          when DI.No_Time => "NO_TIME", when DI.Backward => "BACKWARD", when DI.OK => "OK"));
   end Paint_Diagnostic;

   slowTextReports : Natural := 0;
   procedure drawUITextUntimed
      (x, y : Natural;
       s    : String;
       fg   : Unsigned_32;
       bg   : Unsigned_32;
       transparent : Boolean := False;
       face : CuBit.Fonts.Face := CuBit.Fonts.Sans)
   is
      package T renames Compositor_Text;
      pragma Compile_Time_Error
        (CuBit.Fonts.Face'Pos (CuBit.Fonts.Face'Last) /= T.L.Face_Index'Last,
         "the compositor's face numbers must be CuBit.Fonts.Face'Pos");
      Batch : T.Glyphs;
      Pens : array (T.Index) of Glyph_Pen.Position := [others => 0];
      Chars : String (T.Index) := [others => ' '];
      Count : T.Count := 0;
      Stopped : Boolean := False;
      Target : System.Address := backBufferAddr;
      Target_W : Natural := fbWidth;
      Target_H : Natural := fbHeight;
      Target_Pitch : Natural := fbPitch;
      Screen : DG.Output := (DG.Physical_Extent (fbWidth),
        DG.Physical_Extent (fbHeight), DG.Unrotated, (1, 1), 0, 0);
      Damage : DG.Physical_Rectangle;
      Area : Rect;
      Glyph_Pixels : Unsigned_64 := 0;
      Batch_From : Unsigned_64 := 0;

      --  One compositor batch: each glyph's cell is the whole raster (its
      --  pen origin CuBit.Fonts.Origin in), never clipped to the advance, at
      --  the pen's whole pixel; the pen's fraction picks the mask's phase.
      procedure Flush is
         Drawn, Repaint, Must_Restart : Boolean;
      begin
         if Count = 0 or else Stopped then Count := 0; return; end if;
         if Desktop_Timing_Policy.Enabled then
            --  The glyph cells inside the damage (timing builds).
            Glyph_Pixels := 0;
            for I in 1 .. Count loop
               declare
                  C : constant DG.Physical_Rectangle := T.Clip (Screen, Batch (I).Cell, Damage);
               begin
                  if C.Left < C.Right and then C.Top < C.Bottom then
                     Glyph_Pixels := Glyph_Pixels +
                       Unsigned_64 (C.Right - C.Left) * Unsigned_64 (C.Bottom - C.Top);
                  end if;
               end;
            end loop;
            Desktop_Path_Timing.Add_Items (Desktop_Path_Timing.Text_Glyphs, Unsigned_64 (Count));
         end if;
         Desktop_Path_Timing.Enter (Desktop_Path_Timing.Text_Glyphs);
         Batch_From := (if Desktop_Timing_Policy.Enabled then CuBit.Monotonic.Microseconds else 0);
         Desktop_Compositor.Draw_Text
           ((Target, Unsigned_32 (Target_W), Unsigned_32 (Target_H), Unsigned_32 (Target_Pitch), 1),
            Unsigned_64 (Target_Pitch) * Unsigned_64 (Target_H), Screen,
            Batch, Count, Damage, fg or 16#FF00_0000#, CuBit.Fonts.Face'Pos (face),
            (if nativeOutputPass then activeOutput = 1
             else backBufferAddr = dragBaseBufferAddr),
            Drawn, Repaint, Must_Restart);
         Desktop_Path_Timing.Leave (Glyph_Pixels);
         --  Timing builds: say which batches were slow (a glyph cache miss
         --  rasterizes), the first few times.
         if Desktop_Timing_Policy.Enabled and then slowTextReports < 24 and then
           CuBit.Monotonic.Microseconds - Batch_From >= 100
         then
            slowTextReports := slowTextReports + 1;
            debugPrint ("DESKTOP-TEXT-SLOW: us=" & Decimal (CuBit.Monotonic.Microseconds - Batch_From) &
                        " glyphs=" & Decimal (Unsigned_64 (Count)) & " face=" & CuBit.Fonts.Face'Image (face) &
                        " text=" & Chars (1 .. Count) & LF);
         end if;
         if Must_Restart then
            debugPrint ("desktop: text completion uncertain; restarting" & LF);
            exitCompositor (1);
         end if;
         if Repaint then
            textSceneRetry := True;
            debugPrint ("desktop: text batch failed; repainting scene in software" & LF);
            Stopped := True;
         elsif not Drawn then
            if not mesaTextFallbackAnnounced then
               debugPrint ("desktop: CPU text fallback active" & LF); mesaTextFallbackAnnounced := True;
            end if;
            for I in 1 .. Count loop
               drawUIGlyph (Pens (I), y, Chars (I), fg, face);
            end loop;
         elsif Desktop_Compositor.Software_Text then
            if not retainedTextAnnounced then
               debugPrint ("desktop: retained software text active" & LF); retainedTextAnnounced := True;
            end if;
         elsif not mesaTextAnnounced then
            debugPrint ("desktop: Mesa retained-mask text active" & LF); mesaTextAnnounced := True;
         end if;
         Count := 0;
      end Flush;

      pragma Compile_Time_Error (Glyph_Pen.Unit /= T.L.Pen_Unit or else Glyph_Pen.Phases /= T.L.Phases,
                                 "toolkit pens and compositor masks must share pen units and phases");
      procedure Add (Index : Positive; Ch : Character; Pen : Glyph_Pen.Position) is
         pragma Unreferenced (Index);
         Whole : constant Natural := Pen / Glyph_Pen.Unit;
         Left : constant Integer := Whole - CuBit.Fonts.Origin;
      begin
         if Stopped or else Whole >= fbWidth then return; end if;
         Count := Count + 1;
         Pens (Count) := Pen; Chars (Count) := Ch;
         Batch (Count) :=
           (Code => T.L.Code_Of (Ch),
            Cell => (T.G.Logical_Coordinate (Left), T.G.Logical_Coordinate (y),
                     T.G.Logical_Coordinate (Left + CuBit.Fonts.Max_Width),
                     T.G.Logical_Coordinate (y + CuBit.Fonts.Line_Height)),
            Offset => Pen mod Glyph_Pen.Unit);
         if Count = T.Count'Last then Flush; end if;
      end Add;

      procedure CPU_Glyph (Index : Positive; Ch : Character; Pen : Glyph_Pen.Position) is
         pragma Unreferenced (Index);
      begin
         if Glyph_Pen.Pixel_Of (Pen) < fbWidth then drawUIGlyph (Pen, y, Ch, fg, face); end if;
      end CPU_Glyph;
      Text : constant String := Client_Text_Encoding.Face_Text (s);
      procedure Each_CPU is new CuBit.Fonts.Lay_Out (CPU_Glyph);
      procedure Each_Batched is new CuBit.Fonts.Lay_Out (Add);
   begin
      if x >= fbWidth or else y >= fbHeight or else Text'Length = 0 then return; end if;
      --  A run whose line band misses the pass's damage draws nothing (the
      --  background and every glyph cell lie in [y, y + Line_Height), from
      --  CuBit.Fonts.Origin left of x rightwards): skip its layout. Every
      --  scene draw used to lay out every text on the screen, clipped or not.
      declare
         Left : constant Natural := Natural'Max (x, CuBit.Fonts.Origin) - CuBit.Fonts.Origin;
      begin
         if not passSees ((Left, y, fbWidth - Left, Natural'Min (CuBit.Fonts.Line_Height, fbHeight - y))) then
            return;
         end if;
      end;
      --  One background for the run; glyphs overlap their neighbours' cells
      --  (kerning, ink past the advance), so none paints its own.
      if not transparent then
         fillRect (x, y, CuBit.Fonts.Width (face, Text), CuBit.Fonts.Line_Height, bg);
      end if;
      -- Bootstrap must not create a Mesa owner before renderer selection.
      if Bootstrap_CPU or else not Desktop_Compositor.Selected or else textSceneRetry or else
        (not nativeOutputPass and then backBufferAddr = System.Null_Address) or else fbBpp /= 32
      then
         Each_CPU (face, Text, x);
         return;
      end if;
      Area := (if clipEnabled then clampRect (clipRect) else (0, 0, fbWidth, fbHeight));
      if isEmpty (Area) then return; end if;
      if nativeOutputPass then
         Screen := presentations (activeOutput).Geometry;
         Target := presentations (activeOutput).Buffer;
         Target_W := Natural (Screen.Width); Target_H := Natural (Screen.Height);
         Target_Pitch := presentations (activeOutput).Pitch;
         Damage := physicalClip (Area);
      else
         Damage := (DG.Pixel_Edge (Area.x), DG.Pixel_Edge (Area.y),
                    DG.Pixel_Edge (Area.x + Area.w), DG.Pixel_Edge (Area.y + Area.h));
      end if;
      Each_Batched (face, Text, x);
      Flush;
   end drawUITextUntimed;

   procedure drawUIText
      (x, y : Natural;
       s    : String;
       fg   : Unsigned_32;
       bg   : Unsigned_32;
       transparent : Boolean := False;
       face : CuBit.Fonts.Face := CuBit.Fonts.Sans)
   is
   begin
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Text);
      Desktop_Path_Timing.Add_Items (Desktop_Path_Timing.Text, 1);
      drawUITextUntimed (x, y, s, fg, bg, transparent, face);
      Desktop_Path_Timing.Leave (0);
   end drawUIText;

   --  The decoded window title (empty when unset).
   function surfaceRawTitle (s : Surface) return String is
     (if s.titleLen > 0
      then Client_Text_Encoding.Face_Text (s.titleBytes (1 .. s.titleLen))
      else "");

   --  What a window is called (title bar and task button).
   function surfaceTitle (s : Surface) return String is
     (case s.appKind is
         when APP_DOOM     => "DOOM",
         when APP_SETTINGS => "Settings",
         when others       =>
           (if s.titleLen > 0 then surfaceRawTitle (s) else "Application"));

   procedure noteClientDraw (S : Surface) is
      Output : Output_Index;
   begin
      if not Trace_Enabled then return; end if;
      if not S.publicationMode then
         recordUnsupportedTrace; return;
      end if;
      if nativeOutputPass then
         Output := activeOutput;
      elsif directOutput and then backBufferAddr = presentations (primaryOutput).Buffer then
         Output := primaryOutput;
      else
         -- The logical compatibility/retained-scene path needs a separate
         -- copy-region bridge. Do not attribute it to an arbitrary writer.
         recordUnsupportedTrace;
         return;
      end if;
      declare
         P : Output_Presentation renames presentations (Output);
         Writer : constant BP.Ticket := BP.Writer (P.Pool);
      begin
         if not BP.Writable (P.Pool, Writer) then
            recordRenderTrace ( (others => <>)); return;
         end if;
         for I in Surface_Policy.Slot loop
            if S.publicationPolicy.Buffers (I).Status = Surface_Policy.Visible and then
              S.publicationBuffers (I).Acquired and then
              S.publicationBuffers (I).Address = S.bufferAddr
            then
               recordRenderTrace (
                 (RT.Draw, Natural (Output), Unsigned_64 (Writer.Buffer), Writer.Epoch, Writer.Serial,
                  S.id, Unsigned_64 (S.publicationPolicy.Buffers (I).Epoch),
                  Unsigned_64 (S.publicationPolicy.Buffers (I).Ticket), 0, 0, timingNow));
               return;
            end if;
         end loop;
         -- A draw with no matching acquired publication identity is not
         -- trustworthy trace evidence, even if the rasterizer returned.
         recordRenderTrace ( (others => <>));
      end;
   end noteClientDraw;

   procedure drawClientBuffer (s : Surface; x, y, w, h : Natural) is
      use type DG.Orientation;
      P : Desktop_Composition.Blit_Plan;
      Logical_W : constant Natural :=
        (if S.publicationMode then S.bufferLogicalW else S.bufferW);
      Logical_H : constant Natural :=
        (if S.publicationMode then S.bufferLogicalH else S.bufferH);
      drawn, mustRestart : Boolean;
      Sampled : Boolean := False;
      --  The sampler's pixels (timing builds' per-path attribution).
      samplerPixels : Unsigned_64 := 0;
   begin
      if not s.bufferAttached or else
         s.bufferAddr = System.Null_Address or else
         (not nativeOutputPass and then backBufferAddr = System.Null_Address) or else
         s.bufferFormat /= PIXEL_FORMAT_BGRA8888 or else
         s.bufferPitch < s.bufferW * 4
      then
         return;
      end if;

      P := Desktop_Composition.Plan
        (fbWidth, fbHeight, Logical_W, Logical_H,
         (x, y, w, h), clipEnabled,
         (clipRect.x, clipRect.y, clipRect.w, clipRect.h));
      if P.Width = 0 or else P.Height = 0 then
         return;
      end if;

      if nativeOutputPass then
         declare
            O : Output_Presentation renames presentations (activeOutput);
            Surface_Bounds : constant DG.Logical_Rectangle :=
              (DG.Logical_Coordinate (x), DG.Logical_Coordinate (y),
               DG.Logical_Coordinate (x + Logical_W), DG.Logical_Coordinate (y + Logical_H));
            Damage : constant DG.Physical_Rectangle := physicalClip
              ((P.Target_X, P.Target_Y, P.Width, P.Height));
         begin
            if Damage.Left >= Damage.Right or else Damage.Top >= Damage.Bottom then return; end if;
            drawn := False; mustRestart := False;
            Desktop_Compositor.Draw_Output
              ((O.Buffer, Unsigned_32 (O.Geometry.Width), Unsigned_32 (O.Geometry.Height), Unsigned_32 (O.Pitch), 1),
               (s.bufferAddr, Unsigned_32 (s.bufferW), Unsigned_32 (s.bufferH), Unsigned_32 (s.bufferPitch), 0),
               Unsigned_64 (O.Pitch) * Unsigned_64 (O.Geometry.Height),
               Unsigned_64 (s.bufferPitch) * Unsigned_64 (s.bufferH),
               O.Geometry, Surface_Bounds, Damage,
               Compositor_Source_Content.Source_Key (s.id), s.contentVersion,
               activeOutput = 1, drawn, mustRestart);
            if mustRestart then exitCompositor (1); end if;
            if drawn then
               noteClientDraw (S);
               if not physicalClientAnnounced then
                  debugPrint ("desktop: physical output client drawing active" & LF);
                  physicalClientAnnounced := True;
               end if;
               if not mesaAnnounced then
                  debugPrint ("desktop: Mesa imported-surface compositor active" & LF);
                  mesaAnnounced := True;
               end if;
               return;
            end if;
            if not softwareAnnounced then
               -- Startup and runtime selections announce their own cause.
               debugPrint ("desktop: software rendering (renderer declined client surface)" & LF);
               softwareAnnounced := True;
               Desktop_Renderer_Report.Post (Desktop_Renderer_Report.Fallback_Entry
                 (Desktop_Renderer_Report.GR.Surface_Declined, 0, Desktop_Renderer_Report.GR.Milliseconds (nowMs)));
            end if;
            -- Opaque 1:1 client pixels need no per-pixel division. The SPARK
            -- planner clips both mappings; grants and nonaliasing remain the
            -- same trusted mapping boundary as the general sampler below.
            declare
               Rows : constant Compositor_Row_Copy.Region := Compositor_Row_Copy.Plan
                 (O.Geometry, Surface_Bounds, DG.Physical_Extent (s.bufferW),
                  DG.Physical_Extent (s.bufferH), Damage);
               Ignore : System.Address;
            begin
               if Rows.Width > 0 then
                  Desktop_Path_Timing.Enter (Desktop_Path_Timing.Client_Row_Copy);
                  for Row in 0 .. Rows.Height - 1 loop
                     Ignore := memcpy
                       (O.Buffer + Storage_Offset
                          ((Rows.Target_Y + Row) * O.Pitch + Rows.Target_X * 4),
                        s.bufferAddr + Storage_Offset
                          ((Rows.Source_Y + Row) * s.bufferPitch + Rows.Source_X * 4),
                        Storage_Count (Rows.Width * 4));
                  end loop;
                  Desktop_Path_Timing.Leave (Unsigned_64 (Rows.Width) * Unsigned_64 (Rows.Height));
                  noteClientDraw (S);
                  return;
               end if;
            end;
            --  The sampler, and why the row copy declined (timing builds).
            if Desktop_Timing_Policy.Enabled then
               declare
                  Area : constant Unsigned_64 :=
                    Unsigned_64 (Damage.Right - Damage.Left) * Unsigned_64 (Damage.Bottom - Damage.Top);
               begin
                  Desktop_Path_Timing.Sampler_Because
                    ((if O.Geometry.Rotation /= DG.Unrotated then Desktop_Path_Timing.Rotated
                      elsif DG."/=" (O.Geometry.Scale.Numerator, O.Geometry.Scale.Denominator)
                      then Desktop_Path_Timing.Scaled
                      elsif s.bufferW /= Logical_W or else s.bufferH /= Logical_H
                      then Desktop_Path_Timing.Size_Differs
                      else Desktop_Path_Timing.Other_Reason), Area);
                  Desktop_Path_Timing.Enter (Desktop_Path_Timing.Client_Sampler);
                  samplerPixels := Area;
               end;
            end if;
            -- On unrotated outputs the two sampling axes are independent.
            -- Hoist Y out of the pixel loop; keep the same proved centre-based
            -- Axis operation for fractional DPI and density-aware clients.
            if O.Geometry.Rotation = DG.Unrotated then
               for Y in Natural (Damage.Top) .. Natural (Damage.Bottom) - 1 loop
                  declare
                     MY : constant Compositor_Sampling.Axis_Result := Compositor_Sampling.Axis
                       (DG.Pixel_Index (Y), O.Geometry.Scale, O.Geometry.Y,
                        Surface_Bounds.Top, Compositor_Sampling.Logical_Size (Logical_H),
                        DG.Physical_Extent (s.bufferH));
                  begin
                     if MY.Valid then
                        for X in Natural (Damage.Left) .. Natural (Damage.Right) - 1 loop
                           declare
                              MX : constant Compositor_Sampling.Axis_Result := Compositor_Sampling.Axis
                                (DG.Pixel_Index (X), O.Geometry.Scale, O.Geometry.X,
                                 Surface_Bounds.Left, Compositor_Sampling.Logical_Size (Logical_W),
                                 DG.Physical_Extent (s.bufferW));
                           begin
                              if MX.Valid then
                                 if Desktop_Timing_Policy.Enabled then Sampled := True; end if;
                                 declare
                                    Source : Unsigned_32 with Import, Address => s.bufferAddr +
                                      Storage_Offset (Natural (MY.Index) * s.bufferPitch + Natural (MX.Index) * 4);
                                    Target : Unsigned_32 with Import, Address => O.Buffer +
                                      Storage_Offset (Y * O.Pitch + X * 4);
                                 begin Target := Source; end;
                              end if;
                           end;
                        end loop;
                     end if;
                  end;
               end loop;
               Desktop_Path_Timing.Leave (samplerPixels);
               if Sampled then noteClientDraw (S); end if;
               return;
            end if;
            -- Synchronous memory bridge. The proved sampler bounds each source
            -- coordinate; mapped source/target authority remains an FFI assumption.
            for Y in Natural (Damage.Top) .. Natural (Damage.Bottom) - 1 loop
               for X in Natural (Damage.Left) .. Natural (Damage.Right) - 1 loop
                  declare
                     M : constant Compositor_Sampling.Sample := Compositor_Sampling.Map
                       (O.Geometry, (DG.Pixel_Index (X), DG.Pixel_Index (Y)), Surface_Bounds,
                        DG.Physical_Extent (s.bufferW), DG.Physical_Extent (s.bufferH));
                  begin
                     if M.Valid then
                        if Desktop_Timing_Policy.Enabled then Sampled := True; end if;
                        declare
                           Source : Unsigned_32 with Import, Address => s.bufferAddr +
                             Storage_Offset (Natural (M.Y) * s.bufferPitch + Natural (M.X) * 4);
                           Target : Unsigned_32 with Import, Address => O.Buffer +
                             Storage_Offset (Y * O.Pitch + X * 4);
                        begin Target := Source; end;
                     end if;
                  end;
               end loop;
            end loop;
         end;
         Desktop_Path_Timing.Leave (samplerPixels);
         if Sampled then noteClientDraw (S); end if;
         return;
      end if;

      if Logical_W /= S.bufferW or else Logical_H /= S.bufferH then
         --  Also preserve density-correct software drawing if a retained
         --  publication reaches the legacy unit-scale target.
         declare
            Screen : constant DG.Output :=
              (DG.Physical_Extent (fbWidth), DG.Physical_Extent (fbHeight),
               DG.Unrotated, (1, 1), 0, 0);
            Bounds : constant DG.Logical_Rectangle :=
              (DG.Logical_Coordinate (X), DG.Logical_Coordinate (Y),
               DG.Logical_Coordinate (X + Logical_W), DG.Logical_Coordinate (Y + Logical_H));
         begin
            for Row in P.Target_Y .. P.Target_Y + P.Height - 1 loop
               for Column in P.Target_X .. P.Target_X + P.Width - 1 loop
                  declare
                     M : constant Compositor_Sampling.Sample := Compositor_Sampling.Map
                       (Screen, (DG.Pixel_Index (Column), DG.Pixel_Index (Row)), Bounds,
                        DG.Physical_Extent (S.bufferW), DG.Physical_Extent (S.bufferH));
                  begin
                     if M.Valid then
                        if Desktop_Timing_Policy.Enabled then Sampled := True; end if;
                        declare
                           Source : Unsigned_32 with Import, Address => S.bufferAddr +
                             Storage_Offset (Natural (M.Y) * S.bufferPitch + Natural (M.X) * 4);
                           Target : Unsigned_32 with Import, Address => backBufferAddr +
                             Storage_Offset (Row * fbPitch + Column * 4);
                        begin Target := Source; end;
                     end if;
                  end;
               end loop;
            end loop;
         end;
         if Sampled then noteClientDraw (S); end if;
         return;
      end if;

      --  Preserve the existing opaque BGRA row-copy renderer. The SPARK plan
      --  bounds both images and clips while preserving source coordinates.
      for Row in 0 .. P.Height - 1 loop
         declare
            ignore : System.Address;
         begin
            ignore := memcpy
              (backBufferAddr + Storage_Offset
                 ((P.Target_Y + Row) * fbPitch + P.Target_X * 4),
               s.bufferAddr + Storage_Offset
                 ((P.Source_Y + Row) * s.bufferPitch + P.Source_X * 4),
               Storage_Count (P.Width * 4));
         end;
      end loop;
      noteClientDraw (S);
   end drawClientBuffer;

   procedure restoreCursorOverlay is
   begin
      if outputDrainRequested or else outputReopenPending then cursorSaveValid := False; return; end if;
      if not cursorSaveValid then
         return;
      end if;
      if nativeScene then
         flushBackBufferRect (cursorSaveRect);
         cursorSaveValid := False;
         return;
      end if;

      --  The cursor is an overlay, not part of the scene. Restore the saved
      --  pixels before repainting scene damage or moving the cursor, so window
      --  redraws never have to know where the pointer was.
      for yy in 0 .. cursorSaveRect.h - 1 loop
         for xx in 0 .. cursorSaveRect.w - 1 loop
            writeBackPixel
              (cursorSaveRect.x + xx,
               cursorSaveRect.y + yy,
               cursorSave (yy * CURSOR_SAVE_STRIDE + xx));
         end loop;
      end loop;

      --  Scanout also needs the restored pixels, even outside scene damage
      --  and the new pointer position. All repaint paths share this rule.
      flushBackBufferRect (cursorSaveRect);
      cursorSaveValid := False;
   end restoreCursorOverlay;

   procedure drawCursorOverlay is
      r : constant Rect := cursorRect;
      originX : constant Integer := cursorOriginX;
      originY : constant Integer := cursorOriginY;
      asset : constant Desktop_Cursors.Cursor_ID := cursorAsset;
      metadata : constant Desktop_Cursors.Cursor_Metadata :=
         Desktop_Cursors.Metadata (asset);
      shapeX, shapeY : Integer;
      pixel : Unsigned_32;
      background : Unsigned_32;
   begin
      if outputDrainRequested or else outputReopenPending or else isEmpty (r) then
         return;
      end if;
      --  A hardware cursor plane shows the pointer: frames never contain it.
      if Desktop_Pointer_Plane.Composed_Hardware then
         return;
      end if;

      if nativeOutputPass then
         declare
            O : Output_Presentation renames presentations (activeOutput);
            Damage : constant DG.Physical_Rectangle := physicalClip (r);
            Shape : constant DG.Logical_Rectangle := cursorShape;
            Drawn, Must_Restart : Boolean;
         begin
            if Damage.Left >= Damage.Right or else Damage.Top >= Damage.Bottom then return; end if;
            -- Cursor styles share one immutable atlas image that outlives every
            -- frame. Keep the cursor in scene order through the renderer
            -- facade; the CPU loop remains the known-quiescent software path.
            Desktop_Compositor.Draw_Cursor
              ((O.Buffer, Unsigned_32 (O.Geometry.Width), Unsigned_32 (O.Geometry.Height), Unsigned_32 (O.Pitch), 1),
               Unsigned_64 (O.Pitch) * Unsigned_64 (O.Geometry.Height),
               O.Geometry, asset, Shape, Damage, activeOutput = 1, Drawn, Must_Restart);
            if Must_Restart then exitCompositor (1); end if;
            if Drawn then return; end if;
            --  Unrotated, the sampling axes are independent (Compositor_Sampling
            --  Map = Axis x Axis, tests/compositor/test-separable-sampling.py):
            --  each column's source index once per call, each row's once per
            --  row, instead of mapping every pixel.
            if DG."=" (O.Geometry.Rotation, DG.Unrotated) and then
              DG."<" (Shape.Left, Shape.Right) and then DG."<" (Shape.Top, Shape.Bottom)
            then
               declare
                  package PO renames Compositor_Pointer_Over;
                  Left : constant Natural := Natural (Damage.Left);
                  Width : constant Natural := Natural (Damage.Right) - Left;
                  --  Each frame column's pointer image column (PO.No_Column: none).
                  Columns : PO.Column_Map (0 .. Width - 1);
                  Shape_W : constant Compositor_Sampling.Logical_Size :=
                    Compositor_Sampling.Logical_Size (DG."-" (Shape.Right, Shape.Left));
                  Shape_H : constant Compositor_Sampling.Logical_Size :=
                    Compositor_Sampling.Logical_Size (DG."-" (Shape.Bottom, Shape.Top));
               begin
                  for X in Columns'Range loop
                     declare
                        MX : constant Compositor_Sampling.Axis_Result := Compositor_Sampling.Axis
                          (DG.Pixel_Index (Left + X), O.Geometry.Scale, O.Geometry.X, Shape.Left, Shape_W,
                           DG.Physical_Extent (metadata.Width));
                     begin
                        Columns (X) := (if MX.Valid then Natural (MX.Index) else PO.No_Column);
                     end;
                  end loop;
                  for Y in Natural (Damage.Top) .. Natural (Damage.Bottom) - 1 loop
                     declare
                        MY : constant Compositor_Sampling.Axis_Result := Compositor_Sampling.Axis
                          (DG.Pixel_Index (Y), O.Geometry.Scale, O.Geometry.Y, Shape.Top, Shape_H,
                           DG.Physical_Extent (metadata.Height));
                     begin
                        if MY.Valid then
                           declare
                              --  SEC-025: own: the frame Desktop is drawing (its private target, or a scanout
                              --  buffer display.svc lent it); no peer writes it while Desktop draws.
                              Frame_Row : PO.Words (0 .. Width - 1) with Import, Address =>
                                O.Buffer + Storage_Offset (Y * O.Pitch + Left * 4);
                              --  SEC-025: own: Desktop's compiled-in pointer images (constant data).
                              Source_Row : PO.Words (0 .. metadata.Width - 1) with Import, Address =>
                                Desktop_Cursors.Pixels (metadata.Offset + Natural (MY.Index) * metadata.Width)'Address;
                           begin
                              PO.Over_Row (Frame_Row, Source_Row, Columns);
                           end;
                        end if;
                     end;
                  end loop;
               end;
               return;
            end if;
            for Y in Natural (Damage.Top) .. Natural (Damage.Bottom) - 1 loop
               for X in Natural (Damage.Left) .. Natural (Damage.Right) - 1 loop
                  declare
                     M : constant Compositor_Sampling.Sample := Compositor_Sampling.Map
                       (O.Geometry, (DG.Pixel_Index (X), DG.Pixel_Index (Y)), Shape,
                        DG.Physical_Extent (metadata.Width), DG.Physical_Extent (metadata.Height));
                  begin
                     if M.Valid then
                        declare
                           Target : Unsigned_32 with Import, Address => O.Buffer + Storage_Offset (Y * O.Pitch + X * 4);
                           Source : constant Unsigned_32 := Desktop_Cursors.Pixels
                             (metadata.Offset + Natural (M.Y) * metadata.Width + Natural (M.X));
                        begin Target := premultipliedPixelOver (Source, Target); end;
                     end if;
                  end;
               end loop;
            end loop;
         end;
         return;
      elsif nativeScene then
         cursorSaveRect := r;
         cursorSaveValid := True;
         flushBackBufferRect (r);
         return;
      end if;

      --  Save the clean scene pixels under the cursor before drawing it. This
      --  is the software version of a hardware cursor plane: motion restores a
      --  tiny old rectangle and draws a tiny new one instead of repainting the
      --  full compositor scene.
      for yy in 0 .. r.h - 1 loop
         for xx in 0 .. r.w - 1 loop
            cursorSave (yy * CURSOR_SAVE_STRIDE + xx) :=
               readBackPixel (r.x + xx, r.y + yy);
         end loop;
      end loop;

      cursorSaveRect := r;
      cursorSaveValid := True;

      for yy in 0 .. r.h - 1 loop
         for xx in 0 .. r.w - 1 loop
            shapeX := Integer (r.x + xx) - originX;
            shapeY := Integer (r.y + yy) - originY;
            if shapeX >= 0 and then shapeY >= 0 and then
              shapeX < Integer (metadata.Width) and then
              shapeY < Integer (metadata.Height)
            then
               pixel := Desktop_Cursors.Pixels
                 (metadata.Offset + Natural (shapeY) * metadata.Width +
                    Natural (shapeX));
               if Shift_Right (pixel, 24) /= 0 then
                  background := cursorSave (yy * CURSOR_SAVE_STRIDE + xx);
                  writeBackPixel
                    (r.x + xx, r.y + yy,
                     premultipliedPixelOver (pixel, background));
               end if;
            end if;
         end loop;
      end loop;
      flushBackBufferRect (r);
   end drawCursorOverlay;

   procedure noteCursorPresented is
   begin
      cursorPresentPending := False;
   end noteCursorPresented;

   procedure presentCursorOverlay is
      Started : constant Unsigned_64 := timingNow;
   begin
      if outputDrainRequested or else outputReopenPending then return; end if;
      -- Both helpers queue their exact written footprints. Keep them separate
      -- so a pointer jump does not copy the unchanged rectangle between them.
      --  Switch between plane and composite here, where both pointer
      --  footprints join the frame damage, so the tagged frame shows it.
      Desktop_Pointer_Plane.Note_Composed;
      restoreCursorOverlay;
      drawCursorOverlay;
      noteCursorPresented;
      noteTiming (Scene_Draw, Started);
   end presentCursorOverlay;

   uploadedCursor : Desktop_Cursors.Cursor_ID := Desktop_Cursors.Arrow;
   --  The first shape has been handed to the plane (it submits it, and any
   --  later one, without waiting).
   pointerShapeSent : Boolean := False;
   --  Coalesce hardware-cursor plane updates across a drained input batch so
   --  high-rate mice/touchpads issue one Move_Request per batch, not one per raw report.
   deferPointerPlane : Boolean := False;
   pointerPlaneDirty : Boolean := False;

   --  Hand the current shape and position to the pointer plane request.
   procedure updatePointerPlane is
      use type Desktop_Cursors.Cursor_ID;
      Asset : constant Desktop_Cursors.Cursor_ID := cursorAsset;
      M : constant Desktop_Cursors.Cursor_Metadata := Desktop_Cursors.Metadata (Asset);
   begin
      if not Desktop_Pointer_Plane.Active then return; end if;
      if deferPointerPlane then
         pointerPlaneDirty := True;
         return;
      end if;
      if not pointerShapeSent or else Asset /= uploadedCursor then
         Desktop_Pointer_Plane.Set_Shape
           (Desktop_Cursors.Pixels (M.Offset)'Address, M.Width, M.Height,
            M.Hotspot_X, M.Hotspot_Y, requestSequence);
         uploadedCursor := Asset;
         pointerShapeSent := True;
      end if;
      Desktop_Pointer_Plane.Move (cursorX, cursorY, requestSequence);
   end updatePointerPlane;

   procedure flushPointerPlane is
   begin
      deferPointerPlane := False;
      if pointerPlaneDirty then
         pointerPlaneDirty := False;
         updatePointerPlane;
      end if;
   end flushPointerPlane;

   --  Declare every output's place in pointer space (logical coordinates;
   --  only unscaled, unrotated outputs can show a hardware pointer).
   procedure syncPointerPlane is
      use type DG.Scale_Component, DG.Orientation;
   begin
      Desktop_Pointer_Plane.Start;
      for I in 1 .. desktopLayout.Count loop
         declare
            G : DG.Output renames desktopLayout.Items (I).Geometry;
         begin
            Desktop_Pointer_Plane.Place
              (I - 1, Integer (G.X), Integer (G.Y),
               G.Scale.Numerator = G.Scale.Denominator and then
               G.Rotation = DG.Unrotated);
         end;
      end loop;
      updatePointerPlane;
   end syncPointerPlane;

   procedure scheduleCursorPresent is
   begin
      updatePointerPlane;
      --  A hardware pointer needs no frame unless a composited one must be
      --  erased (presentCursorOverlay restores only a drawn footprint).
      cursorPresentPending := True;
   end scheduleCursorPresent;

   procedure flushCursorPresent is
   begin
      Desktop_Pointer_Plane.Retry (requestSequence);
      if Desktop_Pointer_Plane.Take_Change then
         cursorPresentPending := True;
      end if;
      if cursorPresentPending and then not outputReopenPending and then not shutdownRequested then
         presentCursorOverlay;
      end if;
   end flushCursorPresent;

   function tryFastClientRedraw (dirty : Rect) return Boolean is
      r : constant Rect := clampRect (dirty);
      c : Rect;
      occluded : Boolean;
   begin
      if isEmpty (r) or else launchMenuOpen or else deskbarPanelOpen or else
         groupListOpen or else clipboardMenuOpen or else toastShown or else TTP.Showing (tipState) or else
         superHintsShown or else not backBufferReady or else backBufferAddr = System.Null_Address
      then
         return False;
      end if;

      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            not store.Surfaces (i).minimized and then
            store.Surfaces (i).bufferAttached and then
            store.Surfaces (i).bufferAddr /= System.Null_Address and then
            store.Surfaces (i).bufferFormat = PIXEL_FORMAT_BGRA8888 and then
            store.Surfaces (i).bufferW > 0 and then store.Surfaces (i).bufferH > 0 and then
            store.Surfaces (i).bufferW <= store.Surfaces (i).bufferPitch / 4 and then
            (store.Surfaces (i).flags and SURFACE_FLAG_WINDOW) /= 0
         then
            c := clientRect (store.Surfaces (i));
            -- A partial/smaller source cannot replace all client pixels;
            -- route it through drawWindow's complete background fill instead.
            if rectContains (c, r) and then
              (if store.Surfaces (i).publicationMode then store.Surfaces (i).bufferLogicalW else store.Surfaces (i).bufferW) >= c.w and then
              (if store.Surfaces (i).publicationMode then store.Surfaces (i).bufferLogicalH else store.Surfaces (i).bufferH) >= c.h
            then
               occluded := False;

               if i < surfaceLast then
                  for j in i + 1 .. surfaceLast loop
                     if store.Surfaces (j).used and then
                        not store.Surfaces (j).minimized and then
                        (store.Surfaces (j).flags and SURFACE_FLAG_WINDOW) /= 0
                        and then rectIntersects (r, surfaceRect (store.Surfaces (j)))
                     then
                        occluded := True;
                        exit;
                     end if;
                  end loop;
               end if;

               --  The Deskbar is above every window.
               if shellSurfaceVisible and then rectIntersects (r, taskbarRect) then
                  occluded := True;
               end if;

               if not occluded then
                  declare Draw_Started : constant Unsigned_64 := timingNow;
                     Latency_Draw_Started : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
                  begin
                  statsFastFrames := statsFastFrames + 1;
                  restoreCursorOverlay;
                  declare
                     savedClip : constant Rect := clipRect;
                     savedEnabled : constant Boolean := clipEnabled;
                  begin
                     --  Keep the private scene and scanout consistent outside
                     --  a partial present, including saved cursor backgrounds.
                     clipRect := r;
                     clipEnabled := True;
                     drawClientBuffer (store.Surfaces (i), c.x, c.y, c.w, c.h);
                     clipRect := savedClip;
                     clipEnabled := savedEnabled;
                  end;
                  drawCursorOverlay;
                  noteCursorPresented;

                  flushBackBufferRect (r);
                  Compositor_Latency.Drew (latencyLedger, Latency_Draw_Started, CuBit.Monotonic.Microseconds);
                  noteTiming (Scene_Draw, Draw_Started);
                  return True;
                  end;
               end if;
            end if;
         end if;
      end loop;

      return False;
   end tryFastClientRedraw;

   -- Settings uses logical layout and clip coordinates; all control pixels
   -- are emitted into the currently owned physical output writer.
   procedure settingsFill (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Fill : CuBit.UI.Color) is
      P : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, R);
   begin
      fillRect (P.x, P.y, P.w, P.h, Fill);
   end settingsFill;

   procedure settingsStroke
     (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Light, Dark : CuBit.UI.Color) is
   begin
      if R.w < 2 or else R.h < 2 then return; end if;
      settingsFill (C, (R.x, R.y, R.w, 1), Light);
      settingsFill (C, (R.x, R.y, 1, R.h), Light);
      settingsFill (C, (R.x, R.y + R.h - 1, R.w, 1), Dark);
      settingsFill (C, (R.x + R.w - 1, R.y, 1, R.h), Dark);
   end settingsStroke;

   procedure settingsGradient
     (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; TopColor, BottomColor : CuBit.UI.Color)
   is
      P : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, R);
   begin
      if P.w = 0 or else P.h = 0 then return; end if;
      if R.h = 1 then settingsFill (C, R, TopColor); return; end if;
      -- Preserve the original gradient origin. Equal-color rows form one
      -- fill, bounding a complete gradient to at most 256 backend operations.
      declare
         Y : Natural := P.y;
         Last : Natural;
      begin
         while Y < P.y + P.h loop
            Last := Natural'Min (P.y + P.h - 1,
              R.y + Compositor_Gradient.Color_Run_Last
                (TopColor, BottomColor, Y - R.y, R.h));
            settingsFill (C, (P.x, Y, P.w, Last - Y + 1),
              Compositor_Gradient.At_Row (TopColor, BottomColor, Y - R.y, R.h));
            Y := Last + 1;
         end loop;
      end;
   end settingsGradient;

   procedure settingsText
     (C : CuBit.UI.Canvas; X, Y : Natural; Text : String; FG, BG : CuBit.UI.Color)
   is
      Saved_Enabled : constant Boolean := clipEnabled;
      Saved_Clip : constant Rect := clipRect;
      P : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, (0, 0, C.width, C.height));
   begin
      clipEnabled := True;
      clipRect := (P.x, P.y, P.w, P.h);
      drawUIText (X, Y, Text, FG, BG);
      clipEnabled := Saved_Enabled;
      clipRect := Saved_Clip;
   end settingsText;

   package Settings_Controls is new CuBit.UI.Control_Renderer
     (settingsFill, settingsStroke, settingsText);

   function desktopUICanvas return CuBit.UI.Canvas is
     ((addr => (if nativeOutputPass then System.Null_Address else backBufferAddr),
       width => fbWidth, height => fbHeight, pitch => fbPitch,
       clipEnabled => clipEnabled,
       clip => (if clipEnabled then (clipRect.x, clipRect.y, clipRect.w, clipRect.h)
                else (0, 0, fbWidth, fbHeight)),
       others => <>));

   --  Desktop draws keycap shortcut hints with its own fill and text (its
   --  output may be a GPU scene), through the toolkit's one keycap renderer.
   procedure hintFill (S : Boolean; R : CuBit.UI.Rect; Ink : CuBit.UI.Color) is
      pragma Unreferenced (S);
   begin
      fillRect (R.x, R.y, R.w, R.h, Unsigned_32 (Ink));
   end hintFill;
   function hintLabelWidth (Text : String) return Natural is (uiTextWidth (Text, CuBit.Fonts.Sans_Semibold));
   function hintLabelHeight return Natural is (CuBit.Fonts.Line_Height);
   procedure hintLabelText (S : Boolean; X, Y : Natural; Text : String; Ink : CuBit.UI.Color) is
      pragma Unreferenced (S);
   begin
      drawUIText (X, Y, Text, Unsigned_32 (Ink), 0, transparent => True, face => CuBit.Fonts.Sans_Semibold);
   end hintLabelText;
   function hintCaptionWidth (Text : String) return Natural is (uiTextWidth (Text));
   procedure hintCaptionText (S : Boolean; X, Y : Natural; Text : String; Ink : CuBit.UI.Color) is
      pragma Unreferenced (S);
   begin
      drawUIText (X, Y, Text, Unsigned_32 (Ink), 0, transparent => True);
   end hintCaptionText;
   package Hints is new CuBit.UI.Keycap_Renderer
     (Boolean, hintFill, hintLabelWidth, hintLabelHeight, hintLabelText, hintCaptionWidth, hintLabelHeight,
      hintCaptionText);

   procedure settingsWallpaper
     (C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect; Style : CuBit.Appearance.Preferences)
   is
      P : constant CuBit.UI.Rect := CuBit.UI.Clamp_Rect (C, Bounds);
      O : Output_Presentation renames presentations (activeOutput);
      Drawn, Must_Restart : Boolean;
      Shown : Desktop_Backdrop_Style.Backdrop;
   begin
      if P.w = 0 or else P.h = 0 then return; end if;
      Desktop_Wallpaper_Assets.Resolve (Style, Shown);
      if Desktop_Compositor.Full_Output then
         Desktop_Compositor.Draw_Preview
           ((O.Buffer, Unsigned_32 (O.Geometry.Width), Unsigned_32 (O.Geometry.Height), Unsigned_32 (O.Pitch), 1),
            Unsigned_64 (O.Pitch) * Unsigned_64 (O.Geometry.Height),
            (DG.Logical_Coordinate (Bounds.x), DG.Logical_Coordinate (Bounds.y),
             DG.Logical_Coordinate (Bounds.x + Bounds.w), DG.Logical_Coordinate (Bounds.y + Bounds.h)),
            physicalClip ((P.x, P.y, P.w, P.h)), Shown, activeOutput = 1, Drawn, Must_Restart);
         if Must_Restart then exitCompositor (1); end if;
         if Drawn then return; end if;
      end if;
      Desktop_Wallpaper.Paint_Output
        (O.Buffer, O.Pitch, O.Geometry,
         (DG.Logical_Coordinate (Bounds.x), DG.Logical_Coordinate (Bounds.y),
          DG.Logical_Coordinate (Bounds.x + Bounds.w), DG.Logical_Coordinate (Bounds.y + Bounds.h)),
         physicalClip ((P.x, P.y, P.w, P.h)), Shown);
   end settingsWallpaper;

   procedure renderSettings is new Desktop_Settings.Render
     (settingsFill, settingsStroke, settingsGradient, settingsText,
      Settings_Controls.Draw_Button, Settings_Controls.Draw_Tab, settingsWallpaper);

   --  UI-033: tests address Settings' widgets by identity. When its page,
   --  question or place changes, its layout goes to the log, one line per
   --  widget ("desktop: Settings layout APPLY x y w h", logical desktop
   --  coordinates; Desktop_Settings.Publish_Layout).
   settingsPublished : Rect := (others => 0);
   settingsPublishedPage : Desktop_Settings.Page := Desktop_Settings.Appearance;
   settingsPublishedTrial : Boolean := False;
   settingsPublishedSnapTry : Boolean := False;
   procedure settingsLogLine (Line : String) is
   begin
      debugPrint ("desktop: " & Line & LF);
   end settingsLogLine;
   procedure publishSettingsLayout is new Desktop_Settings.Publish_Layout (settingsLogLine);
   procedure noteSettingsLayout (Bounds : Rect) is
   begin
      if Bounds /= settingsPublished or else settingsView.Current_Page /= settingsPublishedPage
        or else settingsView.Trial_Open /= settingsPublishedTrial
        or else settingsView.Snap_Try_Active /= settingsPublishedSnapTry
      then
         publishSettingsLayout (settingsView, (Bounds.x, Bounds.y, Bounds.w, Bounds.h));
         settingsPublished := Bounds;
         settingsPublishedPage := settingsView.Current_Page;
         settingsPublishedTrial := settingsView.Trial_Open;
         settingsPublishedSnapTry := settingsView.Snap_Try_Active;
      end if;
   end noteSettingsLayout;

   --  One window button: a square, bordered tile with a Glyph_Size stroke
   --  glyph, all solid fills (Window_Chrome geometry and palette).
   type Button_Glyph is (Minimize_Glyph, Maximize_Glyph, Restore_Glyph, Close_Glyph);

   procedure drawChromeButton
      (r     : Rect;
       look  : Window_Chrome.Button_Colors;
       glyph : Button_Glyph)
   is
      G  : constant Natural := Window_Chrome.Glyph_Size;
      --  A window too narrow for its buttons has empty button rects
      --  (minimizeButtonRect and the others): nothing to draw, and no
      --  glyph offset to compute.
      gx : constant Natural := r.x + (if r.w > G then (r.w - G) / 2 else 0);
      gy : constant Natural := r.y + (if r.h > G then (r.h - G) / 2 else 0);
   begin
      if isEmpty (r) or else r.w < G or else r.h < G then
         return;
      end if;
      fillRect (r.x, r.y, r.w, r.h, look.Fill);
      strokeRect (r.x, r.y, r.w, r.h, look.Edge, look.Edge);
      case glyph is
         when Minimize_Glyph =>
            fillRect (gx + 1, gy + G - 3, G - 2, 1, look.Glyph);
         when Maximize_Glyph =>
            strokeRect (gx + 1, gy + 1, G - 2, G - 2, look.Glyph, look.Glyph);
         when Restore_Glyph =>
            --  A back square behind a filled front square.
            strokeRect (gx + 3, gy + 1, G - 4, G - 4, look.Glyph, look.Glyph);
            fillRect (gx + 1, gy + 3, G - 4, G - 4, look.Fill);
            strokeRect (gx + 1, gy + 3, G - 4, G - 4, look.Glyph, look.Glyph);
         when Close_Glyph =>
            for I in 0 .. G - 4 loop
               fillRect (gx + 2 + I, gy + 2 + I, 1, 1, look.Glyph);
               fillRect (gx + G - 2 - I, gy + 2 + I, 1, 1, look.Glyph);
            end loop;
      end case;
   end drawChromeButton;

   --  Option A trusted domain chrome helpers (CTX-001, Slice 4):
   --  Draws a crisp tiny shield icon and a flat-or-themed domain pill inside
   --  the compositor-owned title bar or Deskbar (impossible for apps to spoof).
   procedure drawDomainShield (x, y : Natural; color : Unsigned_32) is
   begin
      fillRect (x + 2, y, 5, 1, color);
      fillRect (x, y + 1, 9, 4, color);
      fillRect (x + 1, y + 5, 7, 2, color);
      fillRect (x + 2, y + 7, 5, 2, color);
      fillRect (x + 3, y + 9, 3, 1, color);
      fillRect (x + 4, y + 10, 1, 1, color);
      --  Subtle center highlight line inside shield
      fillRect (x + 4, y + 2, 1, 6, C_WHITE);
   end drawDomainShield;

   --  Tiny 9x10 person silhouette ("you" / Local Owner seat indicator).
   procedure drawUserGlyph (x, y : Natural; color : Unsigned_32) is
   begin
      fillRect (x + 3, y, 3, 1, color);
      fillRect (x + 2, y + 1, 5, 2, color);
      fillRect (x + 3, y + 3, 3, 1, color);
      fillRect (x + 2, y + 5, 5, 1, color);
      fillRect (x + 1, y + 6, 7, 2, color);
      fillRect (x,     y + 8, 9, 2, color);
   end drawUserGlyph;

   --  Tiny 10x10 IEC power symbol for the shutdown modal title bar.
   procedure drawPowerGlyph (x, y : Natural; color : Unsigned_32) is
   begin
      fillRect (x + 4, y,     2, 5, color);
      fillRect (x + 1, y + 2, 2, 1, color);
      fillRect (x + 7, y + 2, 2, 1, color);
      fillRect (x,     y + 3, 2, 4, color);
      fillRect (x + 8, y + 3, 2, 4, color);
      fillRect (x + 1, y + 7, 2, 1, color);
      fillRect (x + 7, y + 7, 2, 1, color);
      fillRect (x + 2, y + 8, 6, 1, color);
      fillRect (x + 3, y + 9, 4, 1, color);
   end drawPowerGlyph;

   --  18x12 USB Hardware Security Key icon (metallic USB connector, beveled
   --  matte token body, gold touch-contact ring, glowing emerald LED when
   --  active, and lanyard eyelet).
   procedure drawHardwareKeyGlyph
     (x, y : Natural; active : Boolean; bg : Unsigned_32)
   is
      Plug_Body  : constant Unsigned_32 :=
        (if active then 16#FFCB_D5E1# else 16#FF94_A3B8#);
      Plug_Hi    : constant Unsigned_32 :=
        (if active then 16#FFF1_F5F9# else 16#FFCB_D5E1#);
      Plug_Slot  : constant Unsigned_32 :=
        (if active then 16#FF47_5569# else 16#FF64_748B#);
      Body_Fill  : constant Unsigned_32 :=
        (if active then 16#FF1E_293B# else 16#FF64_748B#);
      Body_Hi    : constant Unsigned_32 :=
        (if active then 16#FF47_5569# else 16#FF94_A3B8#);
      Body_Edge  : constant Unsigned_32 :=
        (if active then 16#FF0F_172A# else 16#FF47_5569#);
      Ring_Color : constant Unsigned_32 :=
        (if active then 16#FFF5_9E0B# else 16#FFCB_D5E1#);
      Ring_Hi    : constant Unsigned_32 :=
        (if active then 16#FFFDE047# else 16#FFE2_E8F0#);
      Core_Color : constant Unsigned_32 :=
        (if active then 16#FF10_B981# else 16#FF94_A3B8#);
   begin
      --  USB connector tip (x+0 .. x+4, y+2 .. y+9)
      fillRect (x,     y + 2, 5, 8, Plug_Body);
      fillRect (x,     y + 2, 5, 1, Plug_Hi);
      fillRect (x,     y + 9, 5, 1, Plug_Slot);
      fillRect (x + 1, y + 4, 2, 1, Plug_Slot);
      fillRect (x + 1, y + 7, 2, 1, Plug_Slot);

      --  Chamfered dark security-key body (x+5 .. x+17, y+0 .. y+11)
      fillRect (x + 6, y,      11, 1, Body_Hi);
      fillRect (x + 5, y + 1,  13, 10, Body_Fill);
      fillRect (x + 6, y + 11, 11, 1, Body_Edge);
      fillRect (x + 5, y + 1,  1,  10, Body_Edge);
      fillRect (x + 17, y + 1, 1,  10, Body_Edge);

      --  Gold metallic touch-contact ring (centered at x+8..13, y+3..8)
      fillRect (x + 9,  y + 3, 4, 1, Ring_Hi);
      fillRect (x + 8,  y + 4, 1, 4, Ring_Color);
      fillRect (x + 13, y + 4, 1, 4, Ring_Color);
      fillRect (x + 9,  y + 8, 4, 1, Ring_Color);
      --  Active emerald LED / muted center
      fillRect (x + 10, y + 5, 2, 2, Core_Color);

      --  Lanyard cutout on right edge
      fillRect (x + 15, y + 5, 1, 2, bg);
   end drawHardwareKeyGlyph;

   function blendColor (a, b : Unsigned_32; weightA : Natural) return Unsigned_32 is
      wa : constant Natural := Natural'Min (weightA, 100);
      wb : constant Natural := 100 - wa;
      ar : constant Natural := Natural (Shift_Right (a, 16) and 16#FF#);
      ag : constant Natural := Natural (Shift_Right (a, 8) and 16#FF#);
      ab : constant Natural := Natural (a and 16#FF#);
      br : constant Natural := Natural (Shift_Right (b, 16) and 16#FF#);
      bg : constant Natural := Natural (Shift_Right (b, 8) and 16#FF#);
      bb : constant Natural := Natural (b and 16#FF#);
      rr : constant Unsigned_32 := Unsigned_32 ((ar * wa + br * wb) / 100);
      rg : constant Unsigned_32 := Unsigned_32 ((ag * wa + bg * wb) / 100);
      rb : constant Unsigned_32 := Unsigned_32 ((ab * wa + bb * wb) / 100);
   begin
      return 16#FF00_0000# or Shift_Left (rr, 16) or Shift_Left (rg, 8) or rb;
   end blendColor;

   --  Tactile pill box (1px colored frame + subtle top inner bevel highlight)
   --  for title-bar and Deskbar Trust Domain pills (CTX-001).
   procedure drawDomainPillBox
     (x, y, w, h : Natural; fill, edge : Unsigned_32)
   is
      hi : constant Unsigned_32 := blendColor (C_WHITE, fill, 45);
   begin
      if w < 3 or else h < 3 then
         return;
      end if;
      fillRect (x, y, w, h, fill);
      fillRect (x, y, w, 1, edge);
      fillRect (x, y + h - 1, w, 1, edge);
      fillRect (x, y, 1, h, edge);
      fillRect (x + w - 1, y, 1, h, edge);
      fillRect (x + 1, y + 1, w - 2, 1, hi);
   end drawDomainPillBox;

   procedure drawWindow (s : Surface) is
      minW   : constant Natural := 80;
      minH   : constant Natural := 60;
      active  : constant Boolean := s.id = focusSurface;
      frame   : Surface := s;
      chrome  : Window_Chrome.Palette renames chromePalette;
      bar     : constant Unsigned_32 :=
        (if active then CuBit.UI.Current_Theme.titleBar else chrome.Inactive_Bar);
      nonSysDomain : constant Boolean :=
        Desktop_Trust_Domains.Is_Non_System (s.ownerDomain);
      domColor : constant Unsigned_32 :=
        Desktop_Trust_Domains.Accent_Color (s.ownerDomain);
      domShielded : constant Boolean :=
        nonSysDomain and then Desktop_Trust_Domains.Is_Shielded (s.ownerDomain);
      stripe  : constant Unsigned_32 :=
        (if nonSysDomain then
            (if active then domColor else blendColor (domColor, chrome.Inactive_Bar, 55))
         elsif active then s.stripe.Stripe
         else s.stripe.Muted_Stripe);
      borderColor : constant Unsigned_32 :=
        (if domShielded then
            (if active then domColor else blendColor (domColor, chrome.Inactive_Border, 55))
         elsif active then chrome.Active_Border
         else chrome.Inactive_Border);
      titleText : constant Unsigned_32 :=
        (if active then chrome.Active_Title else chrome.Inactive_Title);
      idle    : constant Window_Chrome.Button_Colors :=
        (chrome.Button.Fill, chrome.Button.Edge,
         (if active then chrome.Button.Glyph else chrome.Inactive_Glyph));
      x      : constant Natural := s.x;
      y      : constant Natural := s.y;
      w      : Natural := s.w;
      h      : Natural := s.h;
      inner  : Natural;

      function look (b : Pointer_Action) return Window_Chrome.Button_Colors is
        (if s.id /= chromeHoverId or else b /= chromeHoverButton then idle
         elsif b = HIT_CLOSE then chrome.Close_Hover
         else chrome.Button_Hover);
   begin
      if s.minimized then
         return;
      end if;

      if w < minW then
         w := minW;
      end if;
      if h < minH then
         h := minH;
      end if;

      if x >= fbWidth or else y >= fbHeight then
         return;
      end if;

      frame.w := w;
      frame.h := h;
      inner := w - 2 * Window_Chrome.Border_Width;

      --  Nothing of the window (frame, shadow, client) in this pass: skip it.
      --  Settings is drawn regardless (its layout is noted while drawing).
      if s.appKind /= APP_SETTINGS and then
        not passSees ((x, y, w + DROP_SHADOW_DEPTH, h + DROP_SHADOW_DEPTH))
      then
         return;
      end if;

      drawDappledShadow (x, y, w, h);
      strokeRect (x, y, w, h, borderColor, borderColor);
      fillRect (x + Window_Chrome.Border_Width, y + Window_Chrome.Border_Width,
                inner, Window_Chrome.Stripe_Height, stripe);
      fillRect (x + Window_Chrome.Border_Width, y + Window_Chrome.Bar_Top,
                inner, Window_Chrome.Bar_Height, bar);
      fillRect (x + Window_Chrome.Border_Width,
                y + Window_Chrome.Bar_Top + Window_Chrome.Bar_Height,
                inner, Window_Chrome.Rule_Height, chrome.Rule);
      --  The title tile: the app's icon (its launcher entry's).
      drawIcon (s.appIcon, x + Window_Chrome.Tile_Left,
                y + Window_Chrome.Bar_Top + (Window_Chrome.Bar_Height - Window_Chrome.Tile_Size) / 2,
                bar, Window_Chrome.Tile_Size);
      declare
         textY : constant Natural :=
           y + Window_Chrome.Bar_Top + (Window_Chrome.Bar_Height - CuBit.Fonts.Line_Height) / 2;
         titleX : constant Natural := x + Window_Chrome.Title_Left;
         minBtn : constant Rect := minimizeButtonRect (frame);
         titleFace : constant CuBit.Fonts.Face :=
           (if active then CuBit.Fonts.Sans_Semibold else CuBit.Fonts.Sans);
         pillLabel : constant String := Desktop_Trust_Domains.Pill_Text (s.ownerDomain);
         pillReserved : Natural := 0;
      begin
         if nonSysDomain and then pillLabel'Length > 0 then
            declare
               pr       : constant Rect := domainPillRect (frame);
               shieldW  : constant Natural := (if domShielded then 13 else 0);
               textW    : constant Natural := uiTextWidth (pillLabel, CuBit.Fonts.Sans_Semibold);
               contentW : constant Natural := shieldW + textW;
               hot      : constant Boolean :=
                 chromeHoverId = s.id and then chromeHoverButton = HIT_DOMAIN_PILL;
               pillBg   : constant Unsigned_32 :=
                 blendColor (domColor, bar, (if hot then 30 else 16));
               pillFg   : constant Unsigned_32 := blendColor (domColor, titleText, 40);
            begin
               if not isEmpty (pr) then
                  declare
                     tx : Natural := pr.x + (if pr.w > contentW then (pr.w - contentW) / 2 else 6);
                     ty : constant Natural :=
                       pr.y + (if pr.h > CuBit.Fonts.Line_Height
                               then (pr.h - CuBit.Fonts.Line_Height) / 2 else 0);
                  begin
                     drawDomainPillBox (pr.x, pr.y, pr.w, pr.h, pillBg, stripe);
                     if domShielded then
                        drawDomainShield (tx, pr.y + (pr.h - 11) / 2, stripe);
                        tx := tx + 13;
                     end if;
                     drawUIText (tx, ty, pillLabel, pillFg, pillBg, True,
                                 CuBit.Fonts.Sans_Semibold);
                     pillReserved := pr.w + 12;
                  end;
               end if;
            end;
         end if;
         declare
            titleRoom : constant Natural :=
              (if minBtn.x > titleX + 8 + pillReserved
               then minBtn.x - titleX - 8 - pillReserved else 0);
         begin
            --  The active window's title in the emphasis face, fitted before the pill & buttons.
            drawUIText (titleX, textY, fitText (surfaceTitle (s), titleRoom, titleFace),
                        titleText, bar, True, titleFace);
         end;
      end;

      --  Window controls are compositor-owned because they mutate focus,
      --  visibility, and eventually client lifecycle authority.
      drawChromeButton (minimizeButtonRect (frame), look (HIT_MINIMIZE), Minimize_Glyph);
      drawChromeButton
        (maximizeButtonRect (frame),
         (if maximizeAvailable (frame) then look (HIT_MAXIMIZE) else chrome.Unavailable),
         (if s.maximized then Restore_Glyph else Maximize_Glyph));
      drawChromeButton (closeButtonRect (frame), look (HIT_CLOSE), Close_Glyph);

      --  Before the first client buffer, the client area keeps the neutral
      --  window fill; afterwards the buffer covers it (see below).
      if s.appKind /= APP_SETTINGS and then not s.bufferAttached then
         declare
            c : constant Rect := clientRect (frame);
         begin
            fillRect (c.x, c.y, c.w, c.h, C_WIN);
         end;
      end if;

      case s.appKind is
         when APP_SETTINGS =>
            declare
               bounds : constant Rect := clientRect (frame);
               C : constant CuBit.UI.Canvas := CuBit.UI.With_Clip
                 ((addr => (if nativeOutputPass then System.Null_Address else backBufferAddr),
                   width => fbWidth, height => fbHeight, pitch => fbPitch,
                   clipEnabled => True,
                   clip => (if clipEnabled then (clipRect.x, clipRect.y, clipRect.w, clipRect.h)
                            else (0, 0, fbWidth, fbHeight)), others => <>),
                  (bounds.x, bounds.y, bounds.w, bounds.h));
            begin
               noteSettingsLayout (bounds);
               if nativeOutputPass then
                  renderSettings (settingsView, C, (bounds.x, bounds.y, bounds.w, bounds.h));
               else
                  declare
                     Preview : Desktop_Backdrop_Style.Backdrop;
                  begin
                     Desktop_Wallpaper_Assets.Resolve (settingsView.Pending, Preview);
                     Desktop_Settings.Draw (settingsView, C, (bounds.x, bounds.y, bounds.w, bounds.h), Preview);
                  end;
               end if;
            end;
         when others =>
            if s.bufferAttached then
               declare
                  c : constant Rect := clientRect (frame);
               begin
                  if not isEmpty (c) then
                     if (if S.publicationMode then S.bufferLogicalW else S.bufferW) < C.w or else
                       (if S.publicationMode then S.bufferLogicalH else S.bufferH) < C.h
                     then
                        fillRect (c.x, c.y, c.w, c.h, C_WIN);
                     end if;
                     drawClientBuffer (s, c.x, c.y, c.w, c.h);
                  end if;
               end;
            end if;
      end case;
   end drawWindow;

   --  Where a taskbar button's label goes: its line box centred in the
   --  button, the same for the Apps button and every window button, so the
   --  baselines line up.
   function taskbarTextY (r : Rect) return Natural is
     (r.y + (if r.h > CuBit.Fonts.Line_Height then (r.h - CuBit.Fonts.Line_Height) / 2 else 0));

   --  Square, flat and bordered (the window chrome's look): one fill, one edge.
   procedure drawBox (r : Rect; fill, edge : Unsigned_32) is
   begin
      if isEmpty (r) then
         return;
      end if;
      fillRect (r.x, r.y, r.w, r.h, fill);
      strokeRect (r.x, r.y, r.w, r.h, edge, edge);
   end drawBox;

   --  The emphasis face, IBM Plex Sans SemiBold.
   procedure drawBoldTextUntimed (x, y : Natural; s : String; fg, bg : Unsigned_32) is
   begin
      drawUIText (x, y, s, fg, bg, face => CuBit.Fonts.Sans_Semibold);
   end drawBoldTextUntimed;

   procedure drawBoldText (x, y : Natural; s : String; fg, bg : Unsigned_32) is
   begin
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Text);
      drawBoldTextUntimed (x, y, s, fg, bg);
      Desktop_Path_Timing.Leave (0);
   end drawBoldText;

   --  s cut to fit width pixels, ending in "..." when cut.
   --  The toolkit's proved fit (Text_Fit), one instance per face: s, its
   --  longest prefix that fits followed by "...", or "" when not even the
   --  ellipsis fits.
   function uiSansWidth (s : String) return Natural is (uiTextWidth (s, CuBit.Fonts.Sans));
   function uiSansBoundaryAt (s : String; x : Natural) return Natural is
     (CuBit.Fonts.Boundary_At (CuBit.Fonts.Sans, s, x));
   function uiSemiboldWidth (s : String) return Natural is (uiTextWidth (s, CuBit.Fonts.Sans_Semibold));
   function uiSemiboldBoundaryAt (s : String; x : Natural) return Natural is
     (CuBit.Fonts.Boundary_At (CuBit.Fonts.Sans_Semibold, s, x));
   package Sans_Fit is new Text_Fit (uiSansWidth, uiSansBoundaryAt);
   package Semibold_Fit is new Text_Fit (uiSemiboldWidth, uiSemiboldBoundaryAt);
   function fitText (s : String; width : Natural;
                     face : CuBit.Fonts.Face := CuBit.Fonts.Sans) return String is
     (if s'Last > Sans_Fit.Last_Index then s
      elsif CuBit.Fonts."=" (face, CuBit.Fonts.Sans_Semibold) then Semibold_Fit.Fitted (s, width)
      else Sans_Fit.Fitted (s, width));

   --  A count without Natural'Image's leading space.
   function countText (n : Natural) return String is
      image : constant String := Natural'Image (n);
   begin
      return image (image'First + 1 .. image'Last);
   end countText;

   --  The keyboard focus ring, inside a button or row.
   procedure drawFocusRing (r : Rect) is
   begin
      if r.w > 2 * DBS.Focus_Inset and then r.h > 2 * DBS.Focus_Inset then
         strokeRect (r.x + DBS.Focus_Inset, r.y + DBS.Focus_Inset,
                     r.w - 2 * DBS.Focus_Inset, r.h - 2 * DBS.Focus_Inset,
                     deskbarColors.Focus, deskbarColors.Focus);
      end if;
   end drawFocusRing;

   --  An icon centred vertically in r, Left in from its left edge.
   procedure drawIconIn (id : Desktop_Icons.Icon_ID; r : Rect; left : Natural; bg : Unsigned_32) is
   begin
      drawIcon (id, r.x + left,
                r.y + (if r.h > Desktop_Icons.ICON_SIZE then (r.h - Desktop_Icons.ICON_SIZE) / 2 else 0),
                bg);
   end drawIconIn;

   --  One task button per app: its app-colour stripe (muted when every
   --  window is minimized), icon and label; the active window's button is
   --  white and semibold; a group shows its window count.
   procedure drawTaskButtons is
      W : constant TG.Windows := taskWindows;
      M : constant TG.Model := taskModel (W);
      spans : constant DBL.Span_List := spansOf (W, M);
      C : constant DBS.Palette := deskbarColors;
   begin
      for G in 1 .. M.Count loop
         declare
            Group : constant TG.Group := M.Groups (G);
            Place : constant TG.Group_Index := TG.Position (W, M, G);
            r     : constant Rect := placeRect (spans, Place);
            S     : Surface renames store.Surfaces (SurfaceIndex (Group.First));
            fill  : constant Unsigned_32 := (if Group.Active then C.Active else C.Button);
            edge  : constant Unsigned_32 := (if Group.Active then C.Active_Edge else C.Button_Edge);
            ink   : constant Unsigned_32 :=
              (if Group.Active then C.Active_Text
               elsif Group.Minimized then C.Dimmed_Text else C.Button_Text);
            textX : constant Natural := r.x + DBS.Icon_Left + Desktop_Icons.ICON_SIZE + DBS.Icon_Label_Gap;
            --  An icon-only button (crowded bar) has no room for the count.
            counted : constant Boolean := Group.Members > 1 and then r.w >= DBS.Task_Minimum;
            countW : constant Natural :=
              (if counted then DBS.Count_Width + DBS.Count_Gap else 0);
            room  : constant Natural :=
              (if r.x + r.w > textX + DBS.Label_Right + countW
               then r.x + r.w - textX - DBS.Label_Right - countW else 0);
            label : constant String := fitText
              (taskLabel (S), room,
               (if Group.Active then CuBit.Fonts.Sans_Semibold else CuBit.Fonts.Sans));
         begin
            if not isEmpty (r) then
               drawBox (r, fill, edge);
               declare
                  taskStripe : constant Unsigned_32 :=
                    (if Desktop_Trust_Domains.Is_Non_System (S.ownerDomain) then
                        (if Group.Minimized
                         then blendColor (Desktop_Trust_Domains.Accent_Color (S.ownerDomain), fill, 55)
                         else Desktop_Trust_Domains.Accent_Color (S.ownerDomain))
                     elsif Group.Minimized then S.stripe.Muted_Stripe
                     else S.stripe.Stripe);
               begin
                  fillRect (r.x, r.y, r.w, DBS.Stripe_Height, taskStripe);
               end;
               drawIconIn (S.appIcon, r, DBS.Icon_Left, fill);
               if Group.Active then
                  drawBoldText (textX, taskbarTextY (r), label, ink, fill);
               else
                  drawUIText (textX, taskbarTextY (r), label, ink, fill);
               end if;
               if counted then
                  declare
                     box : constant Rect :=
                       (x => r.x + r.w - DBS.Label_Right - DBS.Count_Width,
                        y => r.y + (r.h - DBS.Count_Height) / 2, w => DBS.Count_Width,
                        h => DBS.Count_Height);
                     text : constant String := countText (Natural (Group.Members));
                  begin
                     drawBox (box, fill, edge);
                     drawUIText (box.x + (if box.w > uiTextWidth (text) then (box.w - uiTextWidth (text)) / 2 else 0),
                                 taskbarTextY (r), text, ink, fill);
                  end;
               end if;
               if deskbarFocus = Task_Focus and then deskbarFocusTask = Place then
                  drawFocusRing (r);
               end if;
            end if;
         end;
      end loop;
   end drawTaskButtons;

   procedure drawDragOutline is
      r : constant Rect := clampRect (dragPreviewRect);
   begin
      if not dragPreviewValid or else isEmpty (r) then
         return;
      end if;

      --  Classic low-cost shell behavior: during move/resize we draw a
      --  compositor-owned preview rectangle and commit the real surface only
      --  when the button is released. That keeps interactive drag latency from
      --  depending on repainting and copying the entire window every tick.
      strokeRect (r.x, r.y, r.w, r.h, C_WHITE, C_BLACK);
      if r.w > 4 and then r.h > 4 then
         strokeRect (r.x + 2, r.y + 2, r.w - 4, r.h - 4, C_BLACK, C_WHITE);
      end if;
   end drawDragOutline;

   --  A category's icon in the Apps menu.
   function categoryIcon (group : Desktop_Launch.Category) return Desktop_Icons.Icon_ID is
     (case group is
         when CCL.Interfaces.Desktop_Launch.System => Desktop_Icons.Category_System,
         when CCL.Interfaces.Desktop_Launch.Development => Desktop_Icons.Category_Development,
         when CCL.Interfaces.Desktop_Launch.Web => Desktop_Icons.Category_Web,
         when CCL.Interfaces.Desktop_Launch.Games => Desktop_Icons.Category_Games,
         when CCL.Interfaces.Desktop_Launch.Media => Desktop_Icons.Category_Media,
         when CCL.Interfaces.Desktop_Launch.Tools => Desktop_Icons.Category_Tools,
         when CCL.Interfaces.Desktop_Launch.Reference => Desktop_Icons.Category_Reference);

   ---------------------------------------------------------------------------
   --  The shutdown confirmation (Desktop_Shutdown): a compositor-owned 3D
   --  beveled toolkit modal matching the Unlock CuBit dialog, dynamically
   --  sized to fit its caption and buttons, with arrow-key/Tab navigation,
   --  raised shortcut keycaps, and Enter = confirm / Escape = cancel.
   ---------------------------------------------------------------------------
   SHUTDOWN_PAD_X   : constant Natural := 20;
   SHUTDOWN_TITLE_H : constant Natural := Natural'Max (30, CuBit.Fonts.Line_Height + 12);
   SHUTDOWN_BODY_Y  : constant Natural := SHUTDOWN_TITLE_H + 16;
   SHUTDOWN_BTN_H   : constant Natural := Natural'Max (34, CuBit.Fonts.Line_Height + 14);
   SHUTDOWN_BTN_GAP : constant Natural := 10;

   --  Keyboard focus (0=Cancel, 1=Shut Down / OK) & pointer hover/press.
   shutdownFocused  : Natural range 0 .. 1 := 1;
   shutdownHover    : Natural range 0 .. 2 := 0; --  0=none, 1=Cancel, 2=Confirm/OK
   shutdownPressing : Natural range 0 .. 2 := 0;

   function shutdownTitleText return String is
   begin
      case Desktop_Shutdown.Current is
         when Desktop_Shutdown.Shutting_Down =>
            return Desktop_Shutdown.Progress_Title_Text;
         when Desktop_Shutdown.Refused =>
            return Desktop_Shutdown.Refused_Title_Text;
         when others =>
            return Desktop_Shutdown.Title_Text;
      end case;
   end shutdownTitleText;

   function shutdownBodyText return String is
   begin
      case Desktop_Shutdown.Current is
         when Desktop_Shutdown.Shutting_Down =>
            return Desktop_Shutdown.Progress_Text;
         when Desktop_Shutdown.Refused =>
            return Desktop_Shutdown.Note;
         when others =>
            return Desktop_Shutdown.Body_Text;
      end case;
   end shutdownBodyText;

   function shutdownButtonWidth (default : Boolean) return Natural is
      Label : constant String :=
        (if not default then Desktop_Shutdown.Cancel_Text
         elsif Desktop_Shutdown.Current = Desktop_Shutdown.Refused then "OK"
         else Desktop_Shutdown.Confirm_Text);
      Key_W : constant Natural :=
        Hints.Key_Width (if default then UIK.Enter else UIK.Escape);
      Min_W : constant Natural := (if default then 128 else 108);
   begin
      return Natural'Max
        (Min_W, uiTextWidth (Label, CuBit.Fonts.Sans_Semibold) + 8 + Key_W + 28);
   end shutdownButtonWidth;

   function shutdownDialogRect return Rect is
      B         : constant Rect := primaryBounds;
      Line_H    : constant Natural := CuBit.Fonts.Line_Height;
      Title_W   : constant Natural :=
        34 + uiTextWidth (shutdownTitleText, CuBit.Fonts.Sans_Semibold) + SHUTDOWN_PAD_X;
      Body_Face : constant CuBit.Fonts.Face :=
        (if Desktop_Shutdown.Current = Desktop_Shutdown.Shutting_Down
         then CuBit.Fonts.Sans_Semibold else CuBit.Fonts.Sans);
      Body_Pad  : constant Natural :=
        (if Desktop_Shutdown.Current = Desktop_Shutdown.Shutting_Down then 24 else 0);
      Body_W    : constant Natural :=
        2 * SHUTDOWN_PAD_X + Body_Pad + uiTextWidth (shutdownBodyText, Body_Face);
      Btns_W    : constant Natural :=
        (case Desktop_Shutdown.Current is
            when Desktop_Shutdown.Confirming =>
               2 * SHUTDOWN_PAD_X + shutdownButtonWidth (False) + SHUTDOWN_BTN_GAP +
               shutdownButtonWidth (True),
            when Desktop_Shutdown.Refused =>
               2 * SHUTDOWN_PAD_X + shutdownButtonWidth (True),
            when others =>
               0);
      Need_W    : constant Natural :=
        Natural'Max (360, Natural'Max (Natural'Max (Title_W, Body_W), Btns_W));
      Need_H    : constant Natural :=
        (if Desktop_Shutdown.Current = Desktop_Shutdown.Shutting_Down
         then SHUTDOWN_BODY_Y + (Line_H + 14) + 18
         else SHUTDOWN_BODY_Y + Line_H + 30 + SHUTDOWN_BTN_H + 18);
      W, H      : Natural;
   begin
      if Desktop_Shutdown.Current = Desktop_Shutdown.Closed
        or else B.w <= 64
        or else B.h <= 64
      then
         return (others => 0);
      end if;
      W := Natural'Min (B.w - 32, Need_W);
      H := Natural'Min (B.h - 32, Need_H);
      return clampRect
        ((x => B.x + (B.w - W) / 2,
          y => B.y + (B.h - H) / 3,
          w => W,
          h => H));
   end shutdownDialogRect;

   --  The default (Shut Down / OK) button, or Cancel to its left.
   function shutdownButtonRect (default : Boolean) return Rect is
      D  : constant Rect := shutdownDialogRect;
      BW : constant Natural := shutdownButtonWidth (default);
      DW : constant Natural := shutdownButtonWidth (True);
      BX : Natural;
   begin
      if isEmpty (D)
        or else Desktop_Shutdown.Current = Desktop_Shutdown.Shutting_Down
        or else (not default and then Desktop_Shutdown.Current = Desktop_Shutdown.Refused)
      then
         return (others => 0);
      end if;
      if default then
         if D.w <= SHUTDOWN_PAD_X + BW then
            return (others => 0);
         end if;
         BX := D.x + D.w - SHUTDOWN_PAD_X - BW;
      else
         if D.w <= SHUTDOWN_PAD_X + DW + SHUTDOWN_BTN_GAP + BW then
            return (others => 0);
         end if;
         BX := D.x + D.w - SHUTDOWN_PAD_X - DW - SHUTDOWN_BTN_GAP - BW;
      end if;
      if D.h <= 18 + SHUTDOWN_BTN_H then
         return (others => 0);
      end if;
      return clampRect
        ((x => BX,
          y => D.y + D.h - 18 - SHUTDOWN_BTN_H,
          w => BW,
          h => SHUTDOWN_BTN_H));
   end shutdownButtonRect;

   procedure drawShutdownDialog is
      D      : constant Rect := shutdownDialogRect;
      Th     : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      UC     : constant CuBit.UI.Canvas := desktopUICanvas;
      Line_H : constant Natural := CuBit.Fonts.Line_Height;
      Cap_H  : constant Natural := Hints.Cap_Height;

      procedure Draw_Dialog_Button
        (Default  : Boolean;
         Index    : Positive;
         Label    : String;
         Key_Hint : UIK.Key)
      is
         R          : constant Rect := shutdownButtonRect (Default);
         Is_Focused : constant Boolean :=
           (if Desktop_Shutdown.Current = Desktop_Shutdown.Refused
            then Default
            else shutdownFocused = (if Default then 1 else 0));
         Is_Pressed : constant Boolean := shutdownPressing = Index;
         Is_Hot     : constant Boolean := shutdownHover = Index or else Is_Focused;
         Style      : constant CuBit.UI.Button_Style :=
           (if Is_Pressed then CuBit.UI.Button_Pressed
            elsif Is_Hot then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         Shift      : constant Natural := (if Is_Pressed then 1 else 0);
         LW         : constant Natural := uiTextWidth (Label, CuBit.Fonts.Sans_Semibold);
         Cap_W      : constant Natural := Hints.Key_Width (Key_Hint);
         Tot_W      : constant Natural := LW + 8 + Cap_W;
         SX         : constant Natural :=
           R.x + (if R.w > Tot_W then (R.w - Tot_W) / 2 else 8) + Shift;
      begin
         if isEmpty (R) then
            return;
         end if;
         Settings_Controls.Draw_Button_Frame (UC, (R.x, R.y, R.w, R.h), Th, Style);
         drawUIText (SX, R.y + (R.h - Line_H) / 2 + Shift, Label,
                     Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
         Hints.Draw_Key
           (False, SX + LW + 8,
            R.y + (if R.h > Cap_H then (R.h - Cap_H) / 2 else 0) + Shift,
            Key_Hint, Th,
            Shade => (if Is_Focused then CuBit.UI.Keycaps.Accent else CuBit.UI.Keycaps.Neutral));
         if Is_Focused and then not Is_Pressed then
            drawFocusRing (R);
         end if;
      end Draw_Dialog_Button;
   begin
      if isEmpty (D) then
         return;
      end if;
      drawDappledShadow (D.x, D.y, D.w, D.h);
      fillRect (D.x, D.y, D.w, D.h, Th.panel);
      Settings_Controls.Stroke_Raised (UC, (D.x, D.y, D.w, D.h), Th);
      --  Non-flat CuBit gradient title bar matching Unlock CuBit.
      settingsGradient
        (UC, (D.x + 2, D.y + 2, D.w - 4, SHUTDOWN_TITLE_H - 2),
         Th.activeTitleTop, Th.activeTitleBottom);
      drawPowerGlyph (D.x + 14, D.y + (SHUTDOWN_TITLE_H - 10) / 2, Th.selectionText);
      drawUIText (D.x + 32, D.y + (SHUTDOWN_TITLE_H - Line_H) / 2, shutdownTitleText,
                  Th.selectionText, Th.activeTitleTop, True, CuBit.Fonts.Sans_Semibold);
      case Desktop_Shutdown.Current is
         when Desktop_Shutdown.Shutting_Down =>
            declare
               Well : constant CuBit.UI.Rect :=
                 (D.x + SHUTDOWN_PAD_X, D.y + SHUTDOWN_BODY_Y,
                  D.w - 2 * SHUTDOWN_PAD_X, Line_H + 14);
            begin
               fillRect (Well.x, Well.y, Well.w, Well.h, Th.face);
               Settings_Controls.Stroke_Sunken (UC, Well, Th);
               drawUIText (Well.x + 12, Well.y + (Well.h - Line_H) / 2,
                           Desktop_Shutdown.Progress_Text,
                           Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
            end;
         when Desktop_Shutdown.Refused =>
            drawUIText (D.x + SHUTDOWN_PAD_X, D.y + SHUTDOWN_BODY_Y,
                        Desktop_Shutdown.Note, Th.text, Th.panel, True);
            fillRect (D.x + SHUTDOWN_PAD_X, D.y + SHUTDOWN_BODY_Y + Line_H + 14,
                      D.w - 2 * SHUTDOWN_PAD_X, 1, Th.shadow);
            fillRect (D.x + SHUTDOWN_PAD_X, D.y + SHUTDOWN_BODY_Y + Line_H + 15,
                      D.w - 2 * SHUTDOWN_PAD_X, 1, Th.highlight);
            Draw_Dialog_Button (True, 2, "OK", UIK.Enter);
         when others =>
            drawUIText (D.x + SHUTDOWN_PAD_X, D.y + SHUTDOWN_BODY_Y,
                        Desktop_Shutdown.Body_Text, Th.text, Th.panel, True);
            fillRect (D.x + SHUTDOWN_PAD_X, D.y + SHUTDOWN_BODY_Y + Line_H + 14,
                      D.w - 2 * SHUTDOWN_PAD_X, 1, Th.shadow);
            fillRect (D.x + SHUTDOWN_PAD_X, D.y + SHUTDOWN_BODY_Y + Line_H + 15,
                      D.w - 2 * SHUTDOWN_PAD_X, 1, Th.highlight);
            Draw_Dialog_Button (False, 1, Desktop_Shutdown.Cancel_Text, UIK.Escape);
            Draw_Dialog_Button (True, 2, Desktop_Shutdown.Confirm_Text, UIK.Enter);
      end case;
   end drawShutdownDialog;

   ---------------------------------------------------------------------------
   --  Slice B/C: Deskbar Seat button & unspoofable compositor-owned Greeter/Lock
   ---------------------------------------------------------------------------
   type Greeter_Button_Kind is (Greeter_Owner, Greeter_Guest);
   type Greeter_Focus_Kind is (Greeter_PIN, Greeter_Owner, Greeter_Guest);
   greeterFocused     : Greeter_Focus_Kind := Greeter_Owner;
   greeterHover       : Natural range 0 .. 3 := 0; --  0=none, 1=Owner, 2=Guest, 3=PIN
   greeterPressing    : Natural range 0 .. 2 := 0; --  0=none, 1=Owner, 2=Guest
   greeterPIN         : CuBit.UI.Editor.Edit_State;
   greeterPINInited   : Boolean := False;
   greeterPINNote     : String (1 .. 96) := [others => ' '];
   greeterPINNoteLen  : Natural := 0;
   greeterPINNoteWarn : Boolean := False;

   procedure setGreeterNote (Text : String; Warn : Boolean) is
      N : constant Natural := Natural'Min (Text'Length, greeterPINNote'Length);
   begin
      greeterPINNote := [others => ' '];
      if N > 0 then
         greeterPINNote (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
      greeterPINNoteLen := N;
      greeterPINNoteWarn := Warn;
   end setGreeterNote;

   procedure ensureGreeterPIN is
      Accepted : Boolean;
   begin
      if not greeterPINInited then
         CuBit.UI.Editor.Initialize (greeterPIN, "", Accepted, Kind => CuBit.UI.Editor.Sensitive);
         greeterPINInited := True;
      end if;
   end ensureGreeterPIN;

   procedure wipeGreeterPIN is
   begin
      ensureGreeterPIN;
      CuBit.UI.Editor.Wipe (greeterPIN);
   end wipeGreeterPIN;

   procedure resetGreeterState is
   begin
      wipeGreeterPIN;
      setGreeterNote ("", False);
      greeterHover := 0;
      greeterPressing := 0;
      greeterFocused :=
        (if Desktop_Trust_Domains.HWKey_Detected then Greeter_PIN else Greeter_Owner);
   end resetGreeterState;

   seatButtonHover  : Boolean := False;
   agentPauseHover  : Boolean := False;
   agentWipeHover   : Boolean := False;

   --  Agent Consent Card keyboard focus (0=Deny, 1=Approve) & pointer hover.
   consentFocused   : Natural range 0 .. 1 := 1;
   consentHover     : Natural range 0 .. 3 := 0; --  0=none, 1=Life, 2=Deny, 3=Approve
   consentPressing  : Natural range 0 .. 3 := 0;

   function seatChipRect return Rect is
      r   : constant Rect := statusRect;
      lbl : constant String := Desktop_Trust_Domains.Seat_Chip_Text;
      cw  : constant Natural := 14 + uiTextWidth (lbl, CuBit.Fonts.Sans_Semibold) + 16;
      ch  : constant Natural := 24;
   begin
      if isEmpty (r) or else r.x <= primaryBounds.x + cw + 120 then
         return (others => 0);
      end if;
      return clampRect
        ((x => r.x - cw - 8,
          y => r.y + (r.h - ch) / 2,
          w => cw,
          h => ch));
   end seatChipRect;

   Greeter_Title_Text            : constant String := "Unlock CuBit";
   Greeter_Subtitle_Text         : constant String := "Choose a session";
   Greeter_Key_Subtitle_Text     : constant String := "Prove your identity or choose a session";
   Greeter_Owner_Title_Text      : constant String := "Owner";
   Greeter_Owner_Sub_Text        : constant String := "Resume your session";
   Greeter_Owner_Key_Title_Text  : constant String := "Unlock with Security Key";
   Greeter_Owner_Key_Sub_Text    : constant String := "Verify PIN on key & resume Owner";
   Greeter_Owner_Fall_Sub_Text   : constant String := "Resume local Owner session";
   Greeter_Guest_Title_Text      : constant String := "Guest";
   Greeter_Guest_Sub_Text        : constant String := "Temporary, wiped on exit";
   Greeter_PIN_Label_Text        : constant String := "Security Key PIN";
   Greeter_PIN_Hint_Text         : constant String := "Enter PIN (or leave blank for local Owner)";

   GREETER_PAD_X    : constant Natural := 20;
   GREETER_TITLE_H  : constant Natural := Natural'Max (30, CuBit.Fonts.Line_Height + 12);
   GREETER_SUB_Y    : constant Natural := GREETER_TITLE_H + 14;
   GREETER_BTN_H    : constant Natural := 2 * CuBit.Fonts.Line_Height + 18;
   GREETER_BTN_GAP  : constant Natural := 10;
   GREETER_PIN_H    : constant Natural := Natural'Max (28, CuBit.Fonts.Line_Height + 12);
   GREETER_FOOT_H   : constant Natural := CuBit.Fonts.Line_Height + 12;
   GREETER_SEAL_H   : constant Natural := CuBit.Fonts.Line_Height + 14;
   GREETER_SEAL_GAP : constant Natural := 8;

   function greeterShowPIN return Boolean is
     (Desktop_Trust_Domains.HWKey_Detected);

   function greeterPINBoxY return Natural is
     (GREETER_SUB_Y + CuBit.Fonts.Line_Height + 12);

   function greeterPINBoxH return Natural is
      Line_H : constant Natural := CuBit.Fonts.Line_Height;
      Base_H : constant Natural :=
        10 + Line_H + 4 + Line_H + 10 + Line_H + 6 + GREETER_PIN_H + 10;
   begin
      if greeterPINNoteLen > 0 then
         return Base_H + Line_H + 6;
      else
         return Base_H;
      end if;
   end greeterPINBoxH;

   function greeterBtn1Y return Natural is
   begin
      if greeterShowPIN then
         return greeterPINBoxY + greeterPINBoxH + 12;
      else
         return GREETER_SUB_Y + CuBit.Fonts.Line_Height + 14;
      end if;
   end greeterBtn1Y;

   function greeterBtn2Y return Natural is
     (greeterBtn1Y + GREETER_BTN_H + GREETER_BTN_GAP);

   function greeterFootY return Natural is
     (greeterBtn2Y + GREETER_BTN_H + 12);

   function greeterSealY return Natural is
   begin
      if greeterShowPIN then
         return greeterFootY;
      else
         return greeterFootY + GREETER_FOOT_H + GREETER_SEAL_GAP;
      end if;
   end greeterSealY;

   function greeterCardHeight return Natural is
     (greeterSealY + GREETER_SEAL_H + 16);

   function greeterOSVerifyText return String is
   begin
      if Desktop_Trust_Domains.OS_Verify_Available then
         declare
            Secs : constant Natural := Desktop_Trust_Domains.OS_Verify_Seconds_Left;
            S_Img : constant String := Decimal (Unsigned_64 (Secs));
         begin
            if Desktop_Trust_Domains.OS_Verify_Paired then
               return "OS Check " & Desktop_Trust_Domains.OS_Verify_Code_Text
                      & " · Match phone (" & S_Img & "s)";
            else
               return "OS Seal " & Desktop_Trust_Domains.OS_Verify_Code_Text
                      & " · Unpaired (" & S_Img & "s)";
            end if;
         end;
      else
         return "CuBit OS Seal active · Syncing clock";
      end if;
   end greeterOSVerifyText;

   function greeterCardRect return Rect is
      B             : constant Rect := primaryBounds;
      H             : constant Natural := greeterCardHeight;
      Show_PIN      : constant Boolean := greeterShowPIN;
      Sub_Txt       : constant String :=
        (if Show_PIN then Greeter_Key_Subtitle_Text else Greeter_Subtitle_Text);
      Footer_Txt    : constant String := Desktop_Trust_Domains.HWKey_Status_Text;
      Honest_Txt    : constant String := Desktop_Trust_Domains.HWKey_Honest_Note;
      Seal_Txt      : constant String := greeterOSVerifyText;
      PIN_Len       : constant Natural :=
        (if greeterPINInited then CuBit.UI.Editor.Length (greeterPIN) else 0);
      Owner_T       : constant String :=
        (if Show_PIN and then PIN_Len > 0 then Greeter_Owner_Key_Title_Text
         else Greeter_Owner_Title_Text);
      Owner_S       : constant String :=
        (if Show_PIN and then PIN_Len > 0 then Greeter_Owner_Key_Sub_Text
         elsif Show_PIN then Greeter_Owner_Fall_Sub_Text
         else Greeter_Owner_Sub_Text);
      Enter_Cap_W   : constant Natural := Hints.Key_Width (UIK.Enter);
      Guest_Cap_W   : constant Natural := Hints.Key_Width (UIK.G);
      Title_W       : constant Natural :=
        38 + uiTextWidth (Greeter_Title_Text, CuBit.Fonts.Sans_Semibold) + GREETER_PAD_X;
      Sub_W         : constant Natural :=
        GREETER_PAD_X + uiTextWidth (Sub_Txt) + GREETER_PAD_X;
      Owner_Text_W  : constant Natural :=
        Natural'Max (uiTextWidth (Owner_T, CuBit.Fonts.Sans_Semibold), uiTextWidth (Owner_S));
      Guest_Text_W  : constant Natural :=
        Natural'Max
          (uiTextWidth (Greeter_Guest_Title_Text, CuBit.Fonts.Sans_Semibold),
           uiTextWidth (Greeter_Guest_Sub_Text));
      Owner_Inner_W : constant Natural := 36 + Owner_Text_W + 18 + Enter_Cap_W + 14;
      Guest_Inner_W : constant Natural := 36 + Guest_Text_W + 18 + Guest_Cap_W + 14;
      Btn_W         : constant Natural :=
        2 * GREETER_PAD_X + Natural'Max (Owner_Inner_W, Guest_Inner_W);
      Key_W         : constant Natural :=
        2 * GREETER_PAD_X + 24
        + Natural'Max
            (26 + uiTextWidth (Footer_Txt, CuBit.Fonts.Sans_Semibold),
             Natural'Max
               (uiTextWidth (Honest_Txt),
                (if greeterPINNoteLen > 0
                 then uiTextWidth (greeterPINNote (1 .. greeterPINNoteLen))
                 else uiTextWidth (Greeter_PIN_Hint_Text))));
      Seal_W        : constant Natural :=
        2 * GREETER_PAD_X + 26 + uiTextWidth (Seal_Txt, CuBit.Fonts.Sans_Semibold) + 54;
      Need_W        : constant Natural :=
        Natural'Max
          (380,
           Natural'Max
             (Natural'Max (Title_W, Sub_W),
              Natural'Max (Btn_W, Natural'Max (Key_W, Seal_W))));
      W             : Natural;
   begin
      if not Desktop_Trust_Domains.Is_Locked
        or else B.w <= 64
        or else B.h < H + 24
      then
         return (others => 0);
      end if;
      W := Natural'Min (B.w - 32, Need_W);
      return clampRect
        ((x => B.x + (B.w - W) / 2,
          y => B.y + (B.h - H) / 2,
          w => W,
          h => H));
   end greeterCardRect;

   function greeterPINFieldRect return Rect is
      C      : constant Rect := greeterCardRect;
      Line_H : constant Natural := CuBit.Fonts.Line_Height;
      Box_Y  : constant Natural := greeterPINBoxY;
      Fld_Y  : constant Natural :=
        Box_Y + 10 + Line_H + 4 + Line_H + 10 + Line_H + 6;
   begin
      if not greeterShowPIN or else isEmpty (C) or else C.w <= 2 * GREETER_PAD_X + 24 then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + GREETER_PAD_X + 12,
          y => C.y + Fld_Y,
          w => C.w - 2 * GREETER_PAD_X - 24,
          h => GREETER_PIN_H));
   end greeterPINFieldRect;

   function greeterOwnerButtonRect return Rect is
      C : constant Rect := greeterCardRect;
   begin
      if isEmpty (C) or else C.w <= 2 * GREETER_PAD_X then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + GREETER_PAD_X,
          y => C.y + greeterBtn1Y,
          w => C.w - 2 * GREETER_PAD_X,
          h => GREETER_BTN_H));
   end greeterOwnerButtonRect;

   function greeterGuestButtonRect return Rect is
      C : constant Rect := greeterCardRect;
   begin
      if isEmpty (C) or else C.w <= 2 * GREETER_PAD_X then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + GREETER_PAD_X,
          y => C.y + greeterBtn2Y,
          w => C.w - 2 * GREETER_PAD_X,
          h => GREETER_BTN_H));
   end greeterGuestButtonRect;

   procedure drawOSSealStrip
     (R      : Rect;
      Has_T  : Boolean;
      Paired : Boolean;
      Label  : String;
      Secs   : Natural)
   is
      Th     : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      UC     : constant CuBit.UI.Canvas := desktopUICanvas;
      Line_H : constant Natural := CuBit.Fonts.Line_Height;
      TY     : constant Natural := R.y + (if R.h > Line_H then (R.h - Line_H) / 2 else 0);
      Blue   : constant Unsigned_32 := 16#FF25_63EB#;
      Green  : constant Unsigned_32 := 16#FF05_9669#;
      Accent : constant Unsigned_32 :=
        (if Paired then Green elsif Has_T then Blue else Th.muted);
      Bar_W  : constant Natural := 36;
      Bar_H  : constant Natural := 6;
      Fill_W : constant Natural := (if Has_T then (Natural'Min (Secs, 30) * Bar_W) / 30 else 0);
   begin
      if isEmpty (R) then
         return;
      end if;
      fillRect (R.x, R.y, R.w, R.h, Th.face);
      Settings_Controls.Stroke_Sunken (UC, (R.x, R.y, R.w, R.h), Th);
      drawDomainShield (R.x + 8, R.y + (if R.h > 11 then (R.h - 11) / 2 else 0), Accent);
      drawUIText
        (R.x + 24, TY, Label,
         (if Has_T then Th.text else Th.muted), Th.face, True,
         (if Has_T then CuBit.Fonts.Sans_Semibold else CuBit.Fonts.Sans));
      if Has_T and then R.w > Bar_W + 24 then
         declare
            BX : constant Natural := R.x + R.w - Bar_W - 10;
            BY : constant Natural := R.y + (if R.h > Bar_H then (R.h - Bar_H) / 2 else 0);
         begin
            fillRect (BX, BY, Bar_W, Bar_H, Th.panel);
            Settings_Controls.Stroke_Sunken (UC, (BX, BY, Bar_W, Bar_H), Th);
            if Fill_W > 2 then
               fillRect (BX + 1, BY + 1, Fill_W - 2, Bar_H - 2, Accent);
            end if;
         end;
      end if;
   end drawOSSealStrip;

   procedure drawSeatGreeter is
      B        : constant Rect := primaryBounds;
      C        : constant Rect := greeterCardRect;
      Owner    : constant Rect := greeterOwnerButtonRect;
      Guest    : constant Rect := greeterGuestButtonRect;
      PIN_R    : constant Rect := greeterPINFieldRect;
      Show_PIN : constant Boolean := greeterShowPIN;
      Th       : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      UC       : constant CuBit.UI.Canvas := desktopUICanvas;
      Bg       : constant Unsigned_32 := blendColor (Th.darkShadow, Th.desktop, 55);
      Blue     : constant Unsigned_32 := 16#FF25_63EB#;
      Cyan     : constant Unsigned_32 := 16#FF08_91B2#;
      Green    : constant Unsigned_32 := 16#FF05_9669#;
      Amber    : constant Unsigned_32 := 16#FFD9_7706#;
      Line_H   : constant Natural := CuBit.Fonts.Line_Height;
      Cap_H    : constant Natural := Hints.Cap_Height;
      PIN_Len  : Natural := 0;

      procedure Draw_Greeter_Button
        (R        : Rect;
         Kind     : Greeter_Button_Kind;
         Index    : Positive;
         Accent   : Unsigned_32;
         Title    : String;
         Subtitle : String;
         Key_Hint : UIK.Key)
      is
         Match_Focus : constant Greeter_Focus_Kind :=
           (if Kind = Greeter_Owner then Greeter_Owner else Greeter_Guest);
         Is_Focused  : constant Boolean := greeterFocused = Match_Focus;
         Is_Pressed  : constant Boolean := greeterPressing = Index;
         Is_Hot      : constant Boolean := greeterHover = Index or else Is_Focused;
         Style       : constant CuBit.UI.Button_Style :=
           (if Is_Pressed then CuBit.UI.Button_Pressed
            elsif Is_Hot then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         Shift       : constant Natural := (if Is_Pressed then 1 else 0);
         Cap_W       : constant Natural := Hints.Key_Width (Key_Hint);
         Cap_X       : constant Natural :=
           (if R.w > Cap_W + 14 then R.x + R.w - Cap_W - 14 + Shift else R.x + 8);
         Cap_Y       : constant Natural :=
           R.y + (if R.h > Cap_H then (R.h - Cap_H) / 2 else 0) + Shift;
      begin
         if isEmpty (R) then
            return;
         end if;
         Settings_Controls.Draw_Button_Frame (UC, (R.x, R.y, R.w, R.h), Th, Style);
         if Kind = Greeter_Owner and then Show_PIN and then PIN_Len > 0 then
            drawHardwareKeyGlyph (R.x + 10 + Shift, R.y + 11 + Shift, True, Th.face);
         elsif Kind = Greeter_Owner then
            drawUserGlyph (R.x + 14 + Shift, R.y + 11 + Shift, Accent);
         else
            drawDomainShield (R.x + 14 + Shift, R.y + 11 + Shift, Accent);
         end if;
         drawUIText (R.x + 34 + Shift, R.y + 8 + Shift, Title,
                     Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
         drawUIText (R.x + 34 + Shift, R.y + 8 + Line_H + 2 + Shift, Subtitle,
                     Th.muted, Th.face, True);
         Hints.Draw_Key
           (False, Cap_X, Cap_Y, Key_Hint, Th,
            Shade => (if Is_Focused then CuBit.UI.Keycaps.Accent else CuBit.UI.Keycaps.Neutral));
         if Is_Focused and then not Is_Pressed then
            drawFocusRing (R);
         end if;
      end Draw_Greeter_Button;
   begin
      if not Desktop_Trust_Domains.Is_Locked or else isEmpty (B) then
         return;
      end if;
      ensureGreeterPIN;
      PIN_Len := CuBit.UI.Editor.Length (greeterPIN);
      fillRect (B.x, B.y, B.w, B.h, Bg);
      if isEmpty (C) then
         return;
      end if;
      drawDappledShadow (C.x, C.y, C.w, C.h);
      fillRect (C.x, C.y, C.w, C.h, Th.panel);
      Settings_Controls.Stroke_Raised (UC, (C.x, C.y, C.w, C.h), Th);
      --  Non-flat CuBit gradient title bar.
      settingsGradient
        (UC, (C.x + 2, C.y + 2, C.w - 4, GREETER_TITLE_H - 2),
         Th.activeTitleTop, Th.activeTitleBottom);
      drawDomainShield (C.x + 14, C.y + (GREETER_TITLE_H - 11) / 2, Th.selectionText);
      drawUIText (C.x + 32, C.y + (GREETER_TITLE_H - Line_H) / 2, Greeter_Title_Text,
                  Th.selectionText, Th.activeTitleTop, True, CuBit.Fonts.Sans_Semibold);
      drawUIText
        (C.x + GREETER_PAD_X, C.y + GREETER_SUB_Y,
         (if Show_PIN then Greeter_Key_Subtitle_Text else Greeter_Subtitle_Text),
         Th.muted, Th.panel, True);

      --  When a USB Security Key is present, show an honest 3D sunken hardware
      --  key panel with native masked CuBit.UI.Editor PIN input.
      if Show_PIN then
         declare
            Box : constant CuBit.UI.Rect :=
              (C.x + GREETER_PAD_X, C.y + greeterPINBoxY,
               C.w - 2 * GREETER_PAD_X, greeterPINBoxH);
            Y1  : constant Natural := Box.y + 10;
            Y2  : constant Natural := Y1 + Line_H + 4;
            Y3  : constant Natural := Y2 + Line_H + 10;
         begin
            fillRect (Box.x, Box.y, Box.w, Box.h, Th.face);
            Settings_Controls.Stroke_Sunken (UC, Box, Th);
            drawHardwareKeyGlyph (Box.x + 12, Y1 + (Line_H - 12) / 2, True, Th.face);
            drawUIText
              (Box.x + 36, Y1, Desktop_Trust_Domains.HWKey_Status_Text,
               Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
            drawUIText
              (Box.x + 12, Y2, Desktop_Trust_Domains.HWKey_Honest_Note,
               Th.muted, Th.face, True);
            drawUIText
              (Box.x + 12, Y3, Greeter_PIN_Label_Text,
               Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
            if not isEmpty (PIN_R) then
               declare
                  Is_PIN_Focused : constant Boolean := greeterFocused = Greeter_PIN;
                  Is_PIN_Hot     : constant Boolean := greeterHover = 3;
                  Text_X         : constant Natural := PIN_R.x + 8;
                  Text_Y         : constant Natural := PIN_R.y + (PIN_R.h - Line_H) / 2;
                  Mask_Str       : constant String (1 .. PIN_Len) := [others => '*'];
                  Cur_Pos        : constant Natural :=
                    Natural'Min (CuBit.UI.Editor.Cursor (greeterPIN) - 1, PIN_Len);
                  Sel_A          : constant Natural :=
                    Natural'Min (CuBit.UI.Editor.Selection_First (greeterPIN) - 1, PIN_Len);
                  Sel_B          : constant Natural :=
                    Natural'Min (CuBit.UI.Editor.Selection_Last (greeterPIN) - 1, PIN_Len);
                  Caret_X        : constant Natural :=
                    Text_X + (if Cur_Pos > 0 then uiTextWidth (Mask_Str (1 .. Cur_Pos)) else 0);
               begin
                  --  Retained-scene 3D sunken text field (works on both CPU & GPU scenes).
                  fillRect (PIN_R.x, PIN_R.y, PIN_R.w, PIN_R.h, Th.field);
                  Settings_Controls.Stroke_Sunken
                    (UC, (PIN_R.x, PIN_R.y, PIN_R.w, PIN_R.h), Th);
                  if Is_PIN_Focused or else Is_PIN_Hot then
                     settingsStroke
                       (UC, (PIN_R.x, PIN_R.y, PIN_R.w, PIN_R.h), Th.accent, Th.highlight);
                     if PIN_R.w > 2 and then PIN_R.h > 2 then
                        settingsStroke
                          (UC, (PIN_R.x + 1, PIN_R.y + 1, PIN_R.w - 2, PIN_R.h - 2),
                           blendColor (Th.accent, Th.field, 100), Th.field);
                     end if;
                  end if;
                  if PIN_Len = 0 then
                     drawUIText
                       (Text_X + 3, Text_Y, Greeter_PIN_Hint_Text, Th.muted, Th.field, True);
                  else
                     if Is_PIN_Focused and then Sel_A < Sel_B then
                        declare
                           From_X : constant Natural :=
                             Text_X + (if Sel_A > 0 then uiTextWidth (Mask_Str (1 .. Sel_A)) else 0);
                           To_X   : constant Natural :=
                             Text_X + uiTextWidth (Mask_Str (1 .. Sel_B));
                        begin
                           if To_X > From_X then
                              fillRect (From_X, Text_Y, To_X - From_X, Line_H, Th.selection);
                           end if;
                        end;
                     end if;
                     drawUIText (Text_X, Text_Y, Mask_Str, Th.text, Th.field, True);
                  end if;
                  if Is_PIN_Focused and then Caret_X + 2 < PIN_R.x + PIN_R.w - 4 then
                     fillRect (Caret_X, PIN_R.y + 5, 2, PIN_R.h - 10, Th.text);
                  end if;
               end;
            end if;
            if greeterPINNoteLen > 0 then
               drawUIText
                 (Box.x + 12, PIN_R.y + PIN_R.h + 6,
                  greeterPINNote (1 .. greeterPINNoteLen),
                  (if greeterPINNoteWarn then Amber else Th.muted),
                  Th.face, True);
            end if;
         end;
      end if;

      Draw_Greeter_Button
        (Owner, Greeter_Owner, 1, Blue,
         (if Show_PIN and then PIN_Len > 0 then Greeter_Owner_Key_Title_Text
          else Greeter_Owner_Title_Text),
         (if Show_PIN and then PIN_Len > 0 then Greeter_Owner_Key_Sub_Text
          elsif Show_PIN then Greeter_Owner_Fall_Sub_Text
          else Greeter_Owner_Sub_Text),
         UIK.Enter);
      Draw_Greeter_Button
        (Guest, Greeter_Guest, 2, Cyan,
         Greeter_Guest_Title_Text, Greeter_Guest_Sub_Text, UIK.G);

      --  Sunken 3D hardware key status well (when no key is inserted).
      if not Show_PIN then
         declare
            Foot : constant CuBit.UI.Rect :=
              (C.x + GREETER_PAD_X, C.y + greeterFootY,
               C.w - 2 * GREETER_PAD_X, GREETER_FOOT_H);
            TY   : constant Natural := Foot.y + (Foot.h - Line_H) / 2;
         begin
            fillRect (Foot.x, Foot.y, Foot.w, Foot.h, Th.face);
            Settings_Controls.Stroke_Sunken (UC, Foot, Th);
            drawHardwareKeyGlyph (Foot.x + 10, Foot.y + (Foot.h - 12) / 2, False, Th.face);
            drawUIText (Foot.x + 34, TY, Desktop_Trust_Domains.HWKey_Status_Text,
                        Th.muted, Th.face, True);
         end;
      end if;

      --  Mutual OS -> User Anti-Phishing Verification Strip (Reverse-TOTP).
      --  Always drawn by desktop.svc in System_Domain and capture-redacted.
      drawOSSealStrip
        ((x => C.x + GREETER_PAD_X,
          y => C.y + greeterSealY,
          w => C.w - 2 * GREETER_PAD_X,
          h => GREETER_SEAL_H),
         Desktop_Trust_Domains.OS_Verify_Available,
         Desktop_Trust_Domains.OS_Verify_Paired,
         greeterOSVerifyText,
         Desktop_Trust_Domains.OS_Verify_Seconds_Left);
   end drawSeatGreeter;

   ---------------------------------------------------------------------------
   --  Compositor-Owned "Pair OS Verification Seal" Modal (System_Domain only)
   ---------------------------------------------------------------------------
   osSealPairOpen     : Boolean := False;
   osSealPairUseSHA1  : Boolean := False; --  Default False = FIPS 140-3 HMAC-SHA256
   osSealPairSeed     : String (1 .. 64) := [others => ' '];
   osSealPairSeedLen  : Natural := 0;
   osSealPairQR       : Auth_QR.Module_Matrix := Auth_QR.Empty_Matrix;
   osSealPairQROK     : Boolean := False;
   osSealPairFocused  : Natural range 0 .. 1 := 1; --  0=Cancel, 1=Confirm Match
   osSealPairHover    : Natural range 0 .. 3 := 0; --  0=none, 1=Algo, 2=Cancel, 3=Confirm
   osSealPairPressing : Natural range 0 .. 3 := 0;

   procedure wipeOSSealPairSecrets is
   begin
      osSealPairSeed := [others => ' '];
      osSealPairSeedLen := 0;
      osSealPairQR := Auth_QR.Empty_Matrix;
      osSealPairQROK := False;
      pragma Inspection_Point (osSealPairSeed);
      pragma Inspection_Point (osSealPairQR);
   end wipeOSSealPairSecrets;

   procedure regenerateOSSealPair (Use_SHA1 : Boolean) is
      OK : Boolean := False;
   begin
      osSealPairUseSHA1 := Use_SHA1;
      wipeOSSealPairSecrets;
      Desktop_Trust_Domains.Begin_OS_Seal_Pair
        (Use_SHA1    => Use_SHA1,
         Base32_Seed => osSealPairSeed,
         Seed_Len    => osSealPairSeedLen,
         OK          => OK);
      if OK and then osSealPairSeedLen > 0 then
         declare
            Algo_Str : constant String := (if Use_SHA1 then "SHA1" else "SHA256");
            URI      : constant String :=
              "otpauth://totp/CuBit:OS?secret="
              & osSealPairSeed (1 .. osSealPairSeedLen)
              & "&issuer=CuBit&algorithm=" & Algo_Str
              & "&digits=6&period=30";
         begin
            Auth_QR.Encode (URI, osSealPairQR, osSealPairQROK);
         end;
      end if;
   end regenerateOSSealPair;

   procedure openOSSealPair is
   begin
      if Desktop_Trust_Domains.Is_Locked
        or else Desktop_Trust_Domains.Is_Guest_Active
      then
         return;
      end if;
      osSealPairOpen := True;
      osSealPairFocused := 1;
      osSealPairHover := 0;
      osSealPairPressing := 0;
      regenerateOSSealPair (Use_SHA1 => False);
      debugPrint ("desktop: opened OS Verification Seal pairing modal" & LF);
   end openOSSealPair;

   procedure closeOSSealPair (Confirmed : Boolean) is
      OK : Boolean := False;
   begin
      if not osSealPairOpen then
         return;
      end if;
      if Confirmed then
         Desktop_Trust_Domains.Confirm_OS_Seal_Pair (nowMonotonic, OK);
         if OK then
            debugPrint ("desktop: OS Verification Seal paired" & LF);
         end if;
      else
         Desktop_Trust_Domains.Cancel_OS_Seal_Pair;
         debugPrint ("desktop: OS Verification Seal pairing cancelled" & LF);
      end if;
      wipeOSSealPairSecrets;
      osSealPairOpen := False;
      osSealPairHover := 0;
      osSealPairPressing := 0;
      settingsView.OS_Seal_Paired := Desktop_Trust_Domains.OS_Verify_Paired;
      settingsView.HWKey_Status :=
        Desktop_Settings.Line_Of
          (Desktop_Trust_Domains.HWKey_Status_Text, Desktop_Trust_Domains.HWKey_Detected);
   end closeOSSealPair;

   OS_Seal_Title_Text   : constant String := "Pair OS Verification Seal";
   OS_Seal_Sub1_Text    : constant String := "Scan with any authenticator app (1Password, Aegis, Yubico, Google/Apple).";
   OS_Seal_Sub2_Text    : constant String := "Only CuBit's System compositor knows this key — apps cannot fake your code.";
   OS_Seal_Cancel_Text  : constant String := "Cancel";
   OS_Seal_Confirm_Text : constant String := "Confirm Match";

   SEAL_PAD_X      : constant Natural := 20;
   SEAL_TITLE_H    : constant Natural := Natural'Max (30, CuBit.Fonts.Line_Height + 12);
   SEAL_QR_SCALE   : constant Natural := 4;
   SEAL_QR_QUIET   : constant Natural := 12;
   SEAL_QR_BOX     : constant Natural :=
     Auth_QR.Matrix_Size * SEAL_QR_SCALE + 2 * SEAL_QR_QUIET; --  188 px
   SEAL_SUB1_Y     : constant Natural := SEAL_TITLE_H + 12;
   SEAL_SUB2_Y     : constant Natural := SEAL_SUB1_Y + CuBit.Fonts.Line_Height + 3;
   SEAL_QR_Y       : constant Natural := SEAL_SUB2_Y + CuBit.Fonts.Line_Height + 12;
   SEAL_SEED_Y     : constant Natural := SEAL_QR_Y + SEAL_QR_BOX + 8;
   SEAL_ALGO_Y     : constant Natural := SEAL_SEED_Y + CuBit.Fonts.Line_Height + 10;
   SEAL_ALGO_H     : constant Natural := Natural'Max (28, CuBit.Fonts.Line_Height + 10);
   SEAL_PREV_Y     : constant Natural := SEAL_ALGO_Y + SEAL_ALGO_H + 10;
   SEAL_PREV_H     : constant Natural := CuBit.Fonts.Line_Height + 14;
   SEAL_BTNS_Y     : constant Natural := SEAL_PREV_Y + SEAL_PREV_H + 14;
   SEAL_BTN_H      : constant Natural := Natural'Max (34, CuBit.Fonts.Line_Height + 14);
   SEAL_CARD_H     : constant Natural := SEAL_BTNS_Y + SEAL_BTN_H + 16;

   function osSealAlgoLabel return String is
     (if osSealPairUseSHA1
      then "Algorithm: SHA-1 (Google / Apple Authenticator)"
      else "Algorithm: SHA-256 (FIPS 140-3 default)");

   function osSealPreviewLabel return String is
   begin
      if Desktop_Trust_Domains.Pending_OS_Seal_Available then
         return "Your phone should show:  "
                & Desktop_Trust_Domains.Pending_OS_Seal_Code_Text
                & "  ("
                & Decimal (Unsigned_64 (Desktop_Trust_Domains.Pending_OS_Seal_Seconds_Left))
                & "s)";
      else
         return "Syncing wall clock for live preview code...";
      end if;
   end osSealPreviewLabel;

   function osSealFormattedSeed return String is
      Out_Buf : String (1 .. 48) := [others => ' '];
      Pos     : Natural := 0;
   begin
      if osSealPairSeedLen = 0 then
         return "(unavailable)";
      end if;
      for I in 1 .. Natural'Min (osSealPairSeedLen, 32) loop
         if I > 1 and then ((I - 1) mod 4) = 0 then
            Pos := Pos + 1;
            Out_Buf (Pos) := ' ';
         end if;
         Pos := Pos + 1;
         Out_Buf (Pos) := osSealPairSeed (I);
      end loop;
      return Out_Buf (1 .. Pos);
   end osSealFormattedSeed;

   function osSealPairCardRect return Rect is
      B       : constant Rect := primaryBounds;
      Sub1_W  : constant Natural := 2 * SEAL_PAD_X + uiTextWidth (OS_Seal_Sub1_Text);
      Sub2_W  : constant Natural := 2 * SEAL_PAD_X + uiTextWidth (OS_Seal_Sub2_Text);
      Seed_W  : constant Natural :=
        2 * SEAL_PAD_X + uiTextWidth ("Manual key: " & osSealFormattedSeed);
      Algo_W  : constant Natural :=
        2 * SEAL_PAD_X + 24 + uiTextWidth (osSealAlgoLabel, CuBit.Fonts.Sans_Semibold)
        + Hints.Key_Width (UIK.A) + 16;
      Prev_W  : constant Natural :=
        2 * SEAL_PAD_X + 26 + uiTextWidth (osSealPreviewLabel, CuBit.Fonts.Sans_Semibold) + 56;
      Need_W  : constant Natural :=
        Natural'Max
          (420,
           Natural'Max
             (Natural'Max (Sub1_W, Sub2_W),
              Natural'Max (Seed_W, Natural'Max (Algo_W, Prev_W))));
      W       : Natural;
   begin
      if not osSealPairOpen or else Desktop_Trust_Domains.Is_Locked
        or else B.w <= 64 or else B.h < SEAL_CARD_H + 24
      then
         return (others => 0);
      end if;
      W := Natural'Min (B.w - 32, Need_W);
      return clampRect
        ((x => B.x + (B.w - W) / 2,
          y => B.y + (B.h - SEAL_CARD_H) / 2,
          w => W,
          h => SEAL_CARD_H));
   end osSealPairCardRect;

   function osSealAlgoButtonRect return Rect is
      C : constant Rect := osSealPairCardRect;
   begin
      if isEmpty (C) or else C.w <= 2 * SEAL_PAD_X then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + SEAL_PAD_X, y => C.y + SEAL_ALGO_Y,
          w => C.w - 2 * SEAL_PAD_X, h => SEAL_ALGO_H));
   end osSealAlgoButtonRect;

   function osSealCancelButtonRect return Rect is
      C  : constant Rect := osSealPairCardRect;
      CW : constant Natural :=
        Natural'Max
          (126,
           uiTextWidth (OS_Seal_Cancel_Text, CuBit.Fonts.Sans_Semibold)
           + Hints.Key_Width (UIK.Escape) + 34);
   begin
      if isEmpty (C) or else C.w <= 2 * SEAL_PAD_X + CW then
         return (others => 0);
      end if;
      return clampRect ((x => C.x + SEAL_PAD_X, y => C.y + SEAL_BTNS_Y, w => CW, h => SEAL_BTN_H));
   end osSealCancelButtonRect;

   function osSealConfirmButtonRect return Rect is
      C    : constant Rect := osSealPairCardRect;
      CR   : constant Rect := osSealCancelButtonRect;
      Left : constant Natural := (if isEmpty (CR) then SEAL_PAD_X else (CR.x - C.x) + CR.w + 12);
   begin
      if isEmpty (C) or else C.w <= Left + SEAL_PAD_X then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + Left, y => C.y + SEAL_BTNS_Y,
          w => C.w - Left - SEAL_PAD_X, h => SEAL_BTN_H));
   end osSealConfirmButtonRect;

   procedure drawOSSealPairModal is
      B      : constant Rect := primaryBounds;
      C      : constant Rect := osSealPairCardRect;
      Th     : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      UC     : constant CuBit.UI.Canvas := desktopUICanvas;
      Line_H : constant Natural := CuBit.Fonts.Line_Height;
      Cap_H  : constant Natural := Hints.Cap_Height;
      Green  : constant Unsigned_32 := 16#FF05_9669#;
   begin
      if not osSealPairOpen or else isEmpty (C) or else Desktop_Trust_Domains.Is_Locked then
         return;
      end if;
      --  Compositor-exclusive backdrop dim over viewport & Deskbar.
      if not isEmpty (B) then
         fillRect (B.x, B.y, B.w, B.h, blendColor (Th.darkShadow, Th.desktop, 55));
      end if;
      drawDappledShadow (C.x, C.y, C.w, C.h);
      fillRect (C.x, C.y, C.w, C.h, Th.panel);
      Settings_Controls.Stroke_Raised (UC, (C.x, C.y, C.w, C.h), Th);
      settingsGradient
        (UC, (C.x + 2, C.y + 2, C.w - 4, SEAL_TITLE_H - 2),
         Th.activeTitleTop, Th.activeTitleBottom);
      drawDomainShield (C.x + 14, C.y + (SEAL_TITLE_H - 11) / 2, Th.selectionText);
      drawUIText (C.x + 32, C.y + (SEAL_TITLE_H - Line_H) / 2, OS_Seal_Title_Text,
                  Th.selectionText, Th.activeTitleTop, True, CuBit.Fonts.Sans_Semibold);
      drawUIText (C.x + SEAL_PAD_X, C.y + SEAL_SUB1_Y, OS_Seal_Sub1_Text,
                  Th.text, Th.panel, True);
      drawUIText (C.x + SEAL_PAD_X, C.y + SEAL_SUB2_Y, OS_Seal_Sub2_Text,
                  Th.muted, Th.panel, True);

      --  Crisp Version 6-L QR Code centered inside a white sunken frame.
      declare
         QR_X : constant Natural := C.x + (C.w - SEAL_QR_BOX) / 2;
         QR_Y : constant Natural := C.y + SEAL_QR_Y;
         M_X0 : constant Natural := QR_X + SEAL_QR_QUIET;
         M_Y0 : constant Natural := QR_Y + SEAL_QR_QUIET;
      begin
         fillRect (QR_X, QR_Y, SEAL_QR_BOX, SEAL_QR_BOX, C_WHITE);
         Settings_Controls.Stroke_Sunken (UC, (QR_X, QR_Y, SEAL_QR_BOX, SEAL_QR_BOX), Th);
         if osSealPairQROK then
            for Row in Auth_QR.Coord loop
               for Col in Auth_QR.Coord loop
                  if osSealPairQR (Row, Col) then
                     fillRect
                       (M_X0 + Col * SEAL_QR_SCALE,
                        M_Y0 + Row * SEAL_QR_SCALE,
                        SEAL_QR_SCALE, SEAL_QR_SCALE, 16#FF0F_172A#);
                  end if;
               end loop;
            end loop;
         else
            drawUIText (QR_X + 24, QR_Y + SEAL_QR_BOX / 2 - Line_H / 2,
                        "QR unavailable", Th.muted, C_WHITE, True);
         end if;
      end;

      --  Manual Base32 key centered below QR.
      declare
         Seed_Line : constant String := "Manual key: " & osSealFormattedSeed;
         SW        : constant Natural := uiTextWidth (Seed_Line);
         SX        : constant Natural :=
           (if C.w > SW + 2 * SEAL_PAD_X then C.x + (C.w - SW) / 2 else C.x + SEAL_PAD_X);
      begin
         drawUIText (SX, C.y + SEAL_SEED_Y, Seed_Line, Th.muted, Th.panel, True);
      end;

      --  Algorithm selector button (FIPS 140-3 SHA-256 default vs SHA-1 legacy).
      declare
         AR    : constant Rect := osSealAlgoButtonRect;
         Style : constant CuBit.UI.Button_Style :=
           (if osSealPairPressing = 1 then CuBit.UI.Button_Pressed
            elsif osSealPairHover = 1 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         Cap_W : constant Natural := Hints.Key_Width (UIK.A);
      begin
         if not isEmpty (AR) then
            Settings_Controls.Draw_Button_Frame (UC, (AR.x, AR.y, AR.w, AR.h), Th, Style);
            drawUIText (AR.x + 12, AR.y + (AR.h - Line_H) / 2, osSealAlgoLabel,
                        Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
            if AR.w > Cap_W + 12 then
               Hints.Draw_Key
                 (False, AR.x + AR.w - Cap_W - 10,
                  AR.y + (if AR.h > Cap_H then (AR.h - Cap_H) / 2 else 0),
                  UIK.A, Th, Shade => CuBit.UI.Keycaps.Neutral);
            end if;
         end if;
      end;

      --  Live Reverse-TOTP preview strip for the pending key.
      drawOSSealStrip
        ((x => C.x + SEAL_PAD_X,
          y => C.y + SEAL_PREV_Y,
          w => C.w - 2 * SEAL_PAD_X,
          h => SEAL_PREV_H),
         Desktop_Trust_Domains.Pending_OS_Seal_Available,
         Paired => True,
         Label  => osSealPreviewLabel,
         Secs   => Desktop_Trust_Domains.Pending_OS_Seal_Seconds_Left);

      --  Cancel [Esc] and Confirm Match [Enter] buttons.
      declare
         CR      : constant Rect := osSealCancelButtonRect;
         MR      : constant Rect := osSealConfirmButtonRect;
         CW      : constant Natural := uiTextWidth (OS_Seal_Cancel_Text, CuBit.Fonts.Sans_Semibold);
         MW      : constant Natural := uiTextWidth (OS_Seal_Confirm_Text, CuBit.Fonts.Sans_Semibold);
         Esc_W   : constant Natural := Hints.Key_Width (UIK.Escape);
         Ent_W   : constant Natural := Hints.Key_Width (UIK.Enter);
         C_Style : constant CuBit.UI.Button_Style :=
           (if osSealPairPressing = 2 then CuBit.UI.Button_Pressed
            elsif osSealPairHover = 2 or else osSealPairFocused = 0 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         M_Style : constant CuBit.UI.Button_Style :=
           (if osSealPairPressing = 3 then CuBit.UI.Button_Pressed
            elsif osSealPairHover = 3 or else osSealPairFocused = 1 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
      begin
         if not isEmpty (CR) then
            Settings_Controls.Draw_Button_Frame (UC, (CR.x, CR.y, CR.w, CR.h), Th, C_Style);
            declare
               Tot : constant Natural := CW + 8 + Esc_W;
               SX  : constant Natural := CR.x + (if CR.w > Tot then (CR.w - Tot) / 2 else 8);
            begin
               drawUIText (SX, CR.y + (CR.h - Line_H) / 2, OS_Seal_Cancel_Text,
                           Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
               Hints.Draw_Key
                 (False, SX + CW + 8,
                  CR.y + (if CR.h > Cap_H then (CR.h - Cap_H) / 2 else 0),
                  UIK.Escape, Th, Shade => CuBit.UI.Keycaps.Neutral);
            end;
            if osSealPairFocused = 0 then
               drawFocusRing (CR);
            end if;
         end if;
         if not isEmpty (MR) then
            Settings_Controls.Draw_Button_Frame (UC, (MR.x, MR.y, MR.w, MR.h), Th, M_Style);
            if MR.h > 8 then
               fillRect (MR.x + 4, MR.y + 4, 3, MR.h - 8, Green);
            end if;
            declare
               Tot : constant Natural := MW + 8 + Ent_W;
               SX  : constant Natural := MR.x + (if MR.w > Tot then (MR.w - Tot) / 2 else 10);
            begin
               drawUIText (SX, MR.y + (MR.h - Line_H) / 2, OS_Seal_Confirm_Text,
                           Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
               Hints.Draw_Key
                 (False, SX + MW + 8,
                  MR.y + (if MR.h > Cap_H then (MR.h - Cap_H) / 2 else 0),
                  UIK.Enter, Th, Shade => CuBit.UI.Keycaps.Accent);
            end;
            if osSealPairFocused = 1 then
               drawFocusRing (MR);
            end if;
         end if;
      end;
   end drawOSSealPairModal;

   ---------------------------------------------------------------------------
   --  5-W Effective Authority Inspector Modal (CTX-002.6)
   --  Opened by clicking any window's titlebar Zone pill. Dynamically sized
   --  with themed 3D beveled CuBit.UI controls and full keyboard navigation.
   ---------------------------------------------------------------------------
   authorityModalOpen     : Boolean := False;
   authorityModalOK       : Boolean := False;
   authorityModalPID      : Process_ID := No_Process;
   authorityModalDomain   : Domain_Identities.Domain_Identity := Domain_Identities.System_Domain;
   authorityModalSnap     : Desktop_Trust_Domains.DCA.Authority_Snapshot;
   authorityModalHover    : Natural range 0 .. 2 := 0; --  1=Refresh, 2=Close
   authorityModalPressing : Natural range 0 .. 2 := 0;
   authorityModalFocused  : Natural range 0 .. 1 := 0; --  0=Close, 1=Refresh

   AUTH_PAD_X    : constant Natural := 18;
   AUTH_TITLE_H  : constant Natural := 30;
   AUTH_ROW_H    : constant Natural := 24;
   AUTH_BTN_H    : constant Natural := 32;
   AUTH_Refresh_Label : constant String := "Refresh";
   AUTH_Close_Label   : constant String := "Close";

   procedure refreshAuthorityModal is
   begin
      Desktop_Trust_Domains.Query_Authority
        (To_Word (authorityModalPID), authorityModalDomain,
         authorityModalSnap, authorityModalOK);
   end refreshAuthorityModal;

   procedure openAuthorityModal
     (PID    : Process_ID;
      Domain : Domain_Identities.Domain_Identity)
   is
   begin
      authorityModalPID := PID;
      authorityModalDomain := Domain;
      refreshAuthorityModal;
      authorityModalOpen := True;
      authorityModalHover := 0;
      authorityModalPressing := 0;
      authorityModalFocused := 0;
   end openAuthorityModal;

   procedure closeAuthorityModal is
   begin
      authorityModalOpen := False;
      authorityModalHover := 0;
      authorityModalPressing := 0;
   end closeAuthorityModal;

   function authTrimmedU64 (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end authTrimmedU64;

   function authAppName return String is
      N : constant Natural :=
        Natural'Min (Natural (authorityModalSnap.App_Name_Len),
                     Desktop_Trust_Domains.DCA.Max_App_Name_Bytes);
   begin
      if N = 0 then
         return "PID " & authTrimmedU64 (To_Word (authorityModalPID));
      end if;
      return String (authorityModalSnap.App_Name (1 .. N));
   end authAppName;

   function authZoneName return String is
      N : constant Natural :=
        Natural'Min (Natural (authorityModalSnap.Zone_Label_Len),
                     Desktop_Trust_Domains.DCA.Max_Label_Bytes);
   begin
      if N = 0 then
         return Desktop_Trust_Domains.Label_Text (authorityModalDomain);
      end if;
      return String (authorityModalSnap.Zone_Label (1 .. N));
   end authZoneName;

   function authStorageRoot return String is
      N : constant Natural :=
        Natural'Min (Natural (authorityModalSnap.Storage_Root_Len),
                     Desktop_Trust_Domains.DCA.Max_Storage_Root_Bytes);
   begin
      if N = 0 then
         return "(none)";
      end if;
      return String (authorityModalSnap.Storage_Root (1 .. N));
   end authStorageRoot;

   function authFSSummary return String is
      N : constant Natural :=
        Natural'Min (Natural (authorityModalSnap.FS_Summary_Len),
                     Desktop_Trust_Domains.DCA.Max_FS_Summary_Bytes);
   begin
      if N = 0 then
         return "(none)";
      end if;
      return String (authorityModalSnap.FS_Summary (1 .. N));
   end authFSSummary;

   function authBasis return String is
      N : constant Natural :=
        Natural'Min (Natural (authorityModalSnap.Basis_Len),
                     Desktop_Trust_Domains.DCA.Max_Basis_Bytes);
   begin
      if N = 0 then
         return "procmgr effective authority snapshot unavailable";
      end if;
      return String (authorityModalSnap.Basis (1 .. N));
   end authBasis;

   function authWhoLine return String is
     (authAppName & "  (PID " & authTrimmedU64 (authorityModalSnap.Process_PID) &
      ", Principal: " & Desktop_Trust_Domains.Principal_Name (authorityModalSnap.Principal_Kind) & ")");

   function authWhereLine return String is
      use type Desktop_Trust_Domains.DCA.Authority_Flags;
      Sh : constant Boolean :=
        (authorityModalSnap.Flags and Desktop_Trust_Domains.DCA.Auth_Flag_Shielded) /= 0;
      Fr : constant Boolean :=
        (authorityModalSnap.Flags and Desktop_Trust_Domains.DCA.Auth_Flag_Frozen) /= 0;
   begin
      return authZoneName & " Zone" &
             (if Sh then " [Shielded]" else "") &
             (if Fr then " [FROZEN]" else "") &
             "  |  Root: " & authStorageRoot;
   end authWhereLine;

   function authWhenLine return String is
      use type Desktop_Trust_Domains.DCA.Authority_Flags;
      Conf : constant Boolean :=
        (authorityModalSnap.Flags and Desktop_Trust_Domains.DCA.Auth_Flag_Confirmed) /= 0;
   begin
      return "Age: " & Desktop_Trust_Domains.Age_Summary
                         (authorityModalSnap.Started_Ms, authorityModalSnap.Now_Ms) &
             "  |  Auth: " & Desktop_Trust_Domains.Auth_Level_Name (authorityModalSnap.Auth_Level) &
             "  |  " & Desktop_Trust_Domains.Presence_Name (authorityModalSnap.Presence) &
             (if Conf then " (confirmed)" else "");
   end authWhenLine;

   function authWhatNetLine return String is
     ("Network: " & Desktop_Trust_Domains.Network_Summary (authorityModalSnap));

   function authWhatBrokersLine return String is
     ("Brokers: " & Desktop_Trust_Domains.Roles_Summary (authorityModalSnap.Allowed_Roles_Mask));

   function authWhatFSLine return String is
     ("FS: " & authFSSummary);

   function authWhyLine return String is (authBasis);

   function authorityModalCardRect return Rect is
      B      : constant Rect := primaryBounds;
      Lbl_W  : constant Natural := 68;
      Max_VW : Natural := 360;
      Card_H : constant Natural := AUTH_TITLE_H + 14 + 7 * AUTH_ROW_H + 22 + AUTH_BTN_H + 18;
      Need_W : Natural;
      W      : Natural;

      procedure Measure (S : String) is
         TW : constant Natural := uiTextWidth (S);
      begin
         if TW > Max_VW then
            Max_VW := TW;
         end if;
      end Measure;
   begin
      if not authorityModalOpen or else Desktop_Trust_Domains.Is_Locked
        or else B.w <= 96 or else B.h < Card_H + 24
      then
         return (others => 0);
      end if;
      Measure (authWhoLine);
      Measure (authWhereLine);
      Measure (authWhenLine);
      Measure (authWhatNetLine);
      Measure (authWhatBrokersLine);
      Measure (authWhatFSLine);
      Measure (authWhyLine);
      Need_W := 2 * AUTH_PAD_X + 24 + Lbl_W + Max_VW;
      W := Natural'Min (B.w - 32, Natural'Max (480, Natural'Min (Need_W, 860)));
      return clampRect
        ((x => B.x + (B.w - W) / 2,
          y => B.y + (B.h - Card_H) / 2,
          w => W,
          h => Card_H));
   end authorityModalCardRect;

   function authorityRefreshButtonRect return Rect is
      C  : constant Rect := authorityModalCardRect;
      RW : constant Natural :=
        Natural'Max (118, uiTextWidth (AUTH_Refresh_Label, CuBit.Fonts.Sans_Semibold)
                          + Hints.Key_Width (UIK.R) + 34);
   begin
      if isEmpty (C) or else C.w <= 2 * AUTH_PAD_X + RW then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + AUTH_PAD_X,
          y => C.y + C.h - AUTH_BTN_H - 14,
          w => RW, h => AUTH_BTN_H));
   end authorityRefreshButtonRect;

   function authorityCloseButtonRect return Rect is
      C  : constant Rect := authorityModalCardRect;
      CW : constant Natural :=
        Natural'Max (118, uiTextWidth (AUTH_Close_Label, CuBit.Fonts.Sans_Semibold)
                          + Hints.Key_Width (UIK.Escape) + 34);
   begin
      if isEmpty (C) or else C.w <= 2 * AUTH_PAD_X + CW then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + C.w - AUTH_PAD_X - CW,
          y => C.y + C.h - AUTH_BTN_H - 14,
          w => CW, h => AUTH_BTN_H));
   end authorityCloseButtonRect;

   procedure drawAuthorityModal is
      B      : constant Rect := primaryBounds;
      C      : constant Rect := authorityModalCardRect;
      Th     : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      UC     : constant CuBit.UI.Canvas := desktopUICanvas;
      Line_H : constant Natural := CuBit.Fonts.Line_Height;
      Cap_H  : constant Natural := Hints.Cap_Height;
      DomCol : constant Unsigned_32 :=
        (if authorityModalSnap.Accent_RGB /= 0
         then 16#FF00_0000# or authorityModalSnap.Accent_RGB
         else Desktop_Trust_Domains.Accent_Color (authorityModalDomain));
      Box_X  : Natural;
      Box_Y  : Natural;
      Box_W  : Natural;
      Box_H  : Natural;
      Lbl_W  : constant Natural := 62;

      procedure Draw_W_Row (Idx : Natural; Tag_Label : String; Value : String) is
         RY   : constant Natural := Box_Y + 8 + Idx * AUTH_ROW_H;
         ValX : constant Natural := Box_X + 12 + Lbl_W;
         Room : constant Natural :=
           (if Box_X + Box_W > ValX + 10 then Box_X + Box_W - ValX - 10 else 0);
      begin
         if Tag_Label'Length > 0 then
            drawUIText (Box_X + 10, RY + (AUTH_ROW_H - Line_H) / 2, Tag_Label,
                        DomCol, Th.face, True, CuBit.Fonts.Sans_Semibold);
         end if;
         drawUIText (ValX, RY + (AUTH_ROW_H - Line_H) / 2,
                     fitText (Value, Room, CuBit.Fonts.Sans),
                     Th.text, Th.face, True);
      end Draw_W_Row;
   begin
      if not authorityModalOpen or else isEmpty (C) or else Desktop_Trust_Domains.Is_Locked then
         return;
      end if;
      --  Keep the live desktop and inspected window visible behind the
      --  shadowed 3D-beveled Authority Inspector modal.
      drawDappledShadow (C.x, C.y, C.w, C.h);
      fillRect (C.x, C.y, C.w, C.h, Th.panel);
      Settings_Controls.Stroke_Raised (UC, (C.x, C.y, C.w, C.h), Th);
      --  Zone-accented gradient title bar with shield icon.
      settingsGradient
        (UC, (C.x + 2, C.y + 2, C.w - 4, AUTH_TITLE_H - 2),
         blendColor (DomCol, Th.activeTitleTop, 45),
         blendColor (DomCol, Th.activeTitleBottom, 35));
      fillRect (C.x + 2, C.y + 2, C.w - 4, 3, DomCol);
      drawDomainShield (C.x + 12, C.y + (AUTH_TITLE_H - 11) / 2, Th.selectionText);
      drawUIText
        (C.x + 30, C.y + (AUTH_TITLE_H - Line_H) / 2,
         fitText ("Effective Authority - " & authZoneName & " Zone",
                  (if C.w > 44 then C.w - 44 else 0), CuBit.Fonts.Sans_Semibold),
         Th.selectionText, DomCol, True, CuBit.Fonts.Sans_Semibold);

      --  Sunken 5-W panel (WHO / WHERE / WHEN / WHAT / WHY).
      Box_X := C.x + AUTH_PAD_X;
      Box_Y := C.y + AUTH_TITLE_H + 10;
      Box_W := (if C.w > 2 * AUTH_PAD_X then C.w - 2 * AUTH_PAD_X else 0);
      Box_H := 7 * AUTH_ROW_H + 16;
      if Box_W > 8 then
         fillRect (Box_X, Box_Y, Box_W, Box_H, Th.face);
         Settings_Controls.Stroke_Sunken (UC, (Box_X, Box_Y, Box_W, Box_H), Th);
         Draw_W_Row (0, "WHO",   authWhoLine);
         Draw_W_Row (1, "WHERE", authWhereLine);
         Draw_W_Row (2, "WHEN",  authWhenLine);
         Draw_W_Row (3, "WHAT",  authWhatNetLine);
         Draw_W_Row (4, "",      authWhatBrokersLine);
         Draw_W_Row (5, "",      authWhatFSLine);
         Draw_W_Row (6, "WHY",   authWhyLine);
      end if;

      --  Raised 3D Refresh [R] and Close [Esc] buttons.
      declare
         RR      : constant Rect := authorityRefreshButtonRect;
         CR      : constant Rect := authorityCloseButtonRect;
         RW      : constant Natural := uiTextWidth (AUTH_Refresh_Label, CuBit.Fonts.Sans_Semibold);
         CW      : constant Natural := uiTextWidth (AUTH_Close_Label, CuBit.Fonts.Sans_Semibold);
         R_Key_W : constant Natural := Hints.Key_Width (UIK.R);
         E_Key_W : constant Natural := Hints.Key_Width (UIK.Escape);
         R_Style : constant CuBit.UI.Button_Style :=
           (if authorityModalPressing = 1 then CuBit.UI.Button_Pressed
            elsif authorityModalHover = 1 or else authorityModalFocused = 1 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         C_Style : constant CuBit.UI.Button_Style :=
           (if authorityModalPressing = 2 then CuBit.UI.Button_Pressed
            elsif authorityModalHover = 2 or else authorityModalFocused = 0 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
      begin
         if not isEmpty (RR) then
            Settings_Controls.Draw_Button_Frame (UC, (RR.x, RR.y, RR.w, RR.h), Th, R_Style);
            declare
               Tot : constant Natural := RW + 8 + R_Key_W;
               SX  : constant Natural := RR.x + (if RR.w > Tot then (RR.w - Tot) / 2 else 8);
            begin
               drawUIText (SX, RR.y + (RR.h - Line_H) / 2, AUTH_Refresh_Label,
                           Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
               Hints.Draw_Key
                 (False, SX + RW + 8,
                  RR.y + (if RR.h > Cap_H then (RR.h - Cap_H) / 2 else 0),
                  UIK.R, Th, Shade => CuBit.UI.Keycaps.Neutral);
            end;
            if authorityModalFocused = 1 then
               drawFocusRing (RR);
            end if;
         end if;
         if not isEmpty (CR) then
            Settings_Controls.Draw_Button_Frame (UC, (CR.x, CR.y, CR.w, CR.h), Th, C_Style);
            declare
               Tot : constant Natural := CW + 8 + E_Key_W;
               SX  : constant Natural := CR.x + (if CR.w > Tot then (CR.w - Tot) / 2 else 8);
            begin
               drawUIText (SX, CR.y + (CR.h - Line_H) / 2, AUTH_Close_Label,
                           Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
               Hints.Draw_Key
                 (False, SX + CW + 8,
                  CR.y + (if CR.h > Cap_H then (CR.h - Cap_H) / 2 else 0),
                  UIK.Escape, Th, Shade => CuBit.UI.Keycaps.Accent);
            end;
            if authorityModalFocused = 0 then
               drawFocusRing (CR);
            end if;
         end if;
      end;
   end drawAuthorityModal;

   ---------------------------------------------------------------------------
   --  mTLS Remote Agent Consent Card & Deskbar Violet Agent Button
   ---------------------------------------------------------------------------
   Agent_Title_Text   : constant String := "Agent Access Request";
   Agent_Row_1_Text   : constant String := "Build & test (@system/work)";
   Agent_Row_2_Text   : constant String := "Upgrade apps";
   Agent_Row_3_Text   : constant String := "Capture screen (redacted)";
   Agent_Row_4_Text   : constant String := "Network access";
   Agent_Row_5_Text   : constant String := "Read personal documents";
   Agent_Deny_Text    : constant String := "Deny";
   Agent_Approve_Text : constant String := "Approve";

   AGENT_PAD_X      : constant Natural := 20;
   AGENT_TITLE_H    : constant Natural := Natural'Max (30, CuBit.Fonts.Line_Height + 12);
   AGENT_SUB_Y      : constant Natural := AGENT_TITLE_H + 12;
   AGENT_ROW_H      : constant Natural := Natural'Max (26, CuBit.Fonts.Line_Height + 8);
   AGENT_ROW_STRIDE : constant Natural := AGENT_ROW_H + 4;
   AGENT_ROWS_Y     : constant Natural := AGENT_SUB_Y + CuBit.Fonts.Line_Height + 18;
   AGENT_LIFE_Y     : constant Natural := AGENT_ROWS_Y + 5 * AGENT_ROW_STRIDE + 10;
   AGENT_LIFE_H     : constant Natural := Natural'Max (30, CuBit.Fonts.Line_Height + 12);
   AGENT_BTNS_Y     : constant Natural := AGENT_LIFE_Y + AGENT_LIFE_H + 16;
   AGENT_BTN_H      : constant Natural := Natural'Max (36, CuBit.Fonts.Line_Height + 16);
   AGENT_SEAL_Y     : constant Natural := AGENT_BTNS_Y + AGENT_BTN_H + 12;
   AGENT_CARD_H     : constant Natural := AGENT_SEAL_Y + GREETER_SEAL_H + 16;

   function agentPeerSubtitle return String is
     (Desktop_Agent_Consent.Agent_Name & "  ·  mTLS " & Desktop_Agent_Consent.Cert_FP_Short_Hex);

   function agentLifetimeLine return String is
     ("Duration:  " & Desktop_Agent_Consent.Lifetime_Label);

   function agentDenyButtonWidth return Natural is
     (Natural'Max
        (132,
         uiTextWidth (Agent_Deny_Text, CuBit.Fonts.Sans_Semibold)
         + Hints.Key_Width (UIK.Escape) + 34));

   function agentApproveMinWidth return Natural is
     (uiTextWidth (Agent_Approve_Text, CuBit.Fonts.Sans_Semibold)
      + Hints.Key_Width (UIK.Enter) + 38);

   function agentConsentCardRect return Rect is
      B : constant Rect := primaryBounds;
      Title_W : constant Natural :=
        38 + uiTextWidth (Agent_Title_Text, CuBit.Fonts.Sans_Semibold) + AGENT_PAD_X;
      Sub_W   : constant Natural :=
        AGENT_PAD_X + uiTextWidth (agentPeerSubtitle) + AGENT_PAD_X;
      Rows_Text_W : constant Natural :=
        Natural'Max
          (Natural'Max (uiTextWidth (Agent_Row_1_Text), uiTextWidth (Agent_Row_2_Text)),
           Natural'Max
             (Natural'Max (uiTextWidth (Agent_Row_3_Text), uiTextWidth (Agent_Row_4_Text)),
              uiTextWidth (Agent_Row_5_Text)));
      Digit_Cap_W : constant Natural := Hints.Key_Width (UIK.Digit_1);
      Rows_W  : constant Natural := 2 * AGENT_PAD_X + 28 + Rows_Text_W + 14 + Digit_Cap_W + 8;
      Life_W  : constant Natural :=
        2 * AGENT_PAD_X + 12 + uiTextWidth (agentLifetimeLine, CuBit.Fonts.Sans_Semibold)
        + 14 + Hints.Key_Width (UIK.T) + 12;
      Btns_W  : constant Natural :=
        2 * AGENT_PAD_X + agentDenyButtonWidth + 12 + agentApproveMinWidth;
      Seal_W  : constant Natural :=
        2 * AGENT_PAD_X + 26 + uiTextWidth (greeterOSVerifyText, CuBit.Fonts.Sans_Semibold) + 54;
      Need_W  : constant Natural :=
        Natural'Max
          (380,
           Natural'Max
             (Natural'Max (Title_W, Sub_W),
              Natural'Max (Rows_W, Natural'Max (Life_W, Natural'Max (Btns_W, Seal_W)))));
      W : Natural;
   begin
      if not Desktop_Agent_Consent.Prompt_Visible
        or else B.w <= 64 or else B.h < AGENT_CARD_H + 32
      then
         return (others => 0);
      end if;
      W := Natural'Min (B.w - 32, Need_W);
      return clampRect
        ((x => B.x + (B.w - W) / 2,
          y => B.y + (B.h - AGENT_CARD_H) / 2,
          w => W,
          h => AGENT_CARD_H));
   end agentConsentCardRect;

   function agentCheckboxRect (Row : Positive) return Rect is
      C : constant Rect := agentConsentCardRect;
   begin
      if isEmpty (C) or else Row > 5 or else C.w <= 2 * AGENT_PAD_X then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + AGENT_PAD_X,
          y => C.y + AGENT_ROWS_Y + (Row - 1) * AGENT_ROW_STRIDE,
          w => C.w - 2 * AGENT_PAD_X,
          h => AGENT_ROW_H));
   end agentCheckboxRect;

   function agentLifetimeRect return Rect is
      C : constant Rect := agentConsentCardRect;
   begin
      if isEmpty (C) or else C.w <= 2 * AGENT_PAD_X then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + AGENT_PAD_X,
          y => C.y + AGENT_LIFE_Y,
          w => C.w - 2 * AGENT_PAD_X,
          h => AGENT_LIFE_H));
   end agentLifetimeRect;

   function agentDenyButtonRect return Rect is
      C  : constant Rect := agentConsentCardRect;
      DW : constant Natural := agentDenyButtonWidth;
   begin
      if isEmpty (C) or else C.w <= 2 * AGENT_PAD_X + DW then
         return (others => 0);
      end if;
      return clampRect ((x => C.x + AGENT_PAD_X, y => C.y + AGENT_BTNS_Y, w => DW, h => AGENT_BTN_H));
   end agentDenyButtonRect;

   function agentApproveButtonRect return Rect is
      C     : constant Rect := agentConsentCardRect;
      Left  : constant Natural := AGENT_PAD_X + agentDenyButtonWidth + 12;
   begin
      if isEmpty (C) or else C.w <= Left + AGENT_PAD_X then
         return (others => 0);
      end if;
      return clampRect
        ((x => C.x + Left,
          y => C.y + AGENT_BTNS_Y,
          w => C.w - Left - AGENT_PAD_X,
          h => AGENT_BTN_H));
   end agentApproveButtonRect;

   function agentPillActionLabel return String is
     (if Desktop_Agent_Consent.Pill_Paused then "Resume" else "Pause");

   function agentPillRect return Rect is
      seatR : constant Rect := seatChipRect;
      baseX : constant Natural := (if isEmpty (seatR) then statusRect.x else seatR.x);
      lbl   : constant String :=
        Desktop_Agent_Consent.Pill_Text & "  |  " & agentPillActionLabel & "  |  Wipe";
      cw    : constant Natural := 14 + uiTextWidth (lbl, CuBit.Fonts.Sans_Semibold) + 16;
      ch    : constant Natural := 24;
   begin
      if not Desktop_Agent_Consent.Pill_Visible or else baseX <= primaryBounds.x + cw + 96 then
         return (others => 0);
      end if;
      return clampRect
        ((x => baseX - cw - 6,
          y => taskbarRect.y + (TASKBAR_H - ch) / 2,
          w => cw,
          h => ch));
   end agentPillRect;

   function agentWipeRect return Rect is
      P : constant Rect := agentPillRect;
      prefixW : constant Natural :=
        22 + uiTextWidth
          (Desktop_Agent_Consent.Pill_Text & "  |  " & agentPillActionLabel & "  |  ",
           CuBit.Fonts.Sans_Semibold);
   begin
      if isEmpty (P) or else P.w <= prefixW then
         return (others => 0);
      end if;
      return clampRect ((x => P.x + prefixW - 4, y => P.y, w => P.w - prefixW + 4, h => P.h));
   end agentWipeRect;

   function agentPauseRect return Rect is
      P : constant Rect := agentPillRect;
      startW : constant Natural :=
        24 + uiTextWidth (Desktop_Agent_Consent.Pill_Text & "  |  ", CuBit.Fonts.Sans_Semibold);
      endW : constant Natural :=
        24 + uiTextWidth
          (Desktop_Agent_Consent.Pill_Text & "  |  " & agentPillActionLabel & "  |  ",
           CuBit.Fonts.Sans_Semibold);
   begin
      if isEmpty (P) or else endW <= startW or else P.w <= startW then
         return (others => 0);
      end if;
      return clampRect
        ((x => P.x + startW - 4,
          y => P.y,
          w => Natural'Min (P.w - startW + 4, endW - startW),
          h => P.h));
   end agentPauseRect;

   function ambientZoneChipRect return Rect is
      r          : constant Rect := statusRect;
      seatR      : constant Rect := seatChipRect;
      agR        : constant Rect := agentPillRect;
      chipRightX : Natural := r.x;
      flashTxt   : constant String := Desktop_Trust_Domains.Flash_Text (nowMonotonic);
      focusDom   : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;
      chipShield : Boolean := False;
      textW      : Natural := 0;
   begin
      if isEmpty (r) then
         return (others => 0);
      end if;
      if not isEmpty (seatR) then
         chipRightX := seatR.x;
      end if;
      if not isEmpty (agR) then
         chipRightX := agR.x;
      end if;
      if flashTxt'Length > 0 then
         textW := uiTextWidth (flashTxt (flashTxt'First .. flashTxt'First + Natural'Min (flashTxt'Length, 64) - 1),
                               CuBit.Fonts.Sans_Semibold);
         chipShield := True;
      else
         if focusSurface /= 0 then
            for i in SurfaceIndex loop
               if store.Surfaces (i).used and then store.Surfaces (i).id = focusSurface then
                  focusDom := store.Surfaces (i).ownerDomain;
                  exit;
               end if;
            end loop;
         end if;
         if Desktop_Trust_Domains.Is_Non_System (focusDom) then
            declare
               lbl : constant String := Desktop_Trust_Domains.Pill_Text (focusDom);
            begin
               if lbl'Length > 0 then
                  textW := uiTextWidth (lbl (lbl'First .. lbl'First + Natural'Min (lbl'Length, 64) - 1),
                                        CuBit.Fonts.Sans_Semibold);
                  chipShield := Desktop_Trust_Domains.Is_Shielded (focusDom);
               end if;
            end;
         end if;
      end if;
      if textW = 0 then
         return (others => 0);
      end if;
      declare
         cw : constant Natural := (if chipShield then 13 else 0) + textW + 16;
         ch : constant Natural := 24;
      begin
         if chipRightX <= primaryBounds.x + cw + 120 then
            return (others => 0);
         end if;
         return clampRect
           ((x => chipRightX - cw - 8,
             y => r.y + (r.h - ch) / 2,
             w => cw,
             h => ch));
      end;
   end ambientZoneChipRect;

   --  Full bounding span of the right-side Deskbar tray (status button plus
   --  the Owner/Guest seat chip, Agent pill, and ambient zone chip anchored
   --  to its left). Whenever the status tray grows or shrinks (network,
   --  CPU/memory bars, battery, audio, notifications), damaging old+new
   --  rightTrayRect repaints shifted chips cleanly instead of clobbering them.
   function rightTrayRect return Rect is
      res : Rect := statusRect;
      sR  : constant Rect := seatChipRect;
      aR  : constant Rect := agentPillRect;
      zR  : constant Rect := ambientZoneChipRect;
   begin
      if not isEmpty (sR) then
         res := unionRect (res, sR);
      end if;
      if not isEmpty (aR) then
         res := unionRect (res, aR);
      end if;
      if not isEmpty (zR) then
         res := unionRect (res, zR);
      end if;
      if not isEmpty (res) then
         res := clampRect ((x => res.x, y => taskbarY, w => res.w, h => TASKBAR_H));
      end if;
      return res;
   end rightTrayRect;

   procedure drawAgentConsentCard is
      C      : constant Rect := agentConsentCardRect;
      Th     : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      UC     : constant CuBit.UI.Canvas := desktopUICanvas;
      Violet : constant Unsigned_32 := 16#FF7C_3AED#;
      VioletDark : constant Unsigned_32 := 16#FF4C_1D95#;
      Amber  : constant Unsigned_32 := 16#FFD9_7706#;
      Line_H : constant Natural := CuBit.Fonts.Line_Height;
      Cap_H  : constant Natural := Hints.Cap_Height;
      use type Desktop_Agent_Consent.Scope_Mask;
      Req    : constant Desktop_Agent_Consent.Scope_Mask := Desktop_Agent_Consent.Requested_Scopes;
      Chk    : constant Desktop_Agent_Consent.Scope_Mask := Desktop_Agent_Consent.Checked_Scopes;

      procedure Draw_Scope_Row
        (Row      : Positive;
         Bit      : Desktop_Agent_Consent.Scope_Mask;
         Key_Hint : UIK.Key;
         Text     : String;
         Warn     : Boolean := False) is
         R      : constant Rect := agentCheckboxRect (Row);
         Asked  : constant Boolean := (Req and Bit) /= Desktop_Agent_Consent.Scope_None;
         On     : constant Boolean := (Chk and Bit) /= Desktop_Agent_Consent.Scope_None;
         Box_Y  : constant Natural := R.y + (if R.h > 16 then (R.h - 16) / 2 else 0);
         RowBg  : constant Unsigned_32 :=
           (if On and Warn then blendColor (Amber, Th.panel, 22) else Th.panel);
         TxtCol : constant Unsigned_32 := (if Asked then Th.text else Th.muted);
         Cap_W  : constant Natural := Hints.Key_Width (Key_Hint);
      begin
         if isEmpty (R) then
            return;
         end if;
         fillRect (R.x, R.y, R.w, R.h, RowBg);
         --  Sunken 3D checkbox well matching CuBit toolkit style.
         fillRect (R.x + 4, Box_Y, 16, 16, (if Asked then Th.field else Th.face));
         Settings_Controls.Stroke_Sunken (UC, (R.x + 4, Box_Y, 16, 16), Th);
         if On then
            fillRect (R.x + 8, Box_Y + 4, 8, 8, (if Warn then Amber else Violet));
         end if;
         drawUIText (R.x + 26, R.y + (R.h - Line_H) / 2, Text, TxtCol, RowBg, True);
         if R.w > Cap_W + 8 then
            Hints.Draw_Key
              (False, R.x + R.w - Cap_W - 4,
               R.y + (if R.h > Cap_H then (R.h - Cap_H) / 2 else 0),
               Key_Hint, Th,
               Shade => (if On and Warn then CuBit.UI.Keycaps.Danger
                         elsif On then CuBit.UI.Keycaps.Accent
                         else CuBit.UI.Keycaps.Neutral),
               Style => (if Asked then CuBit.UI.Keycaps.Normal else CuBit.UI.Keycaps.Disabled));
         end if;
      end Draw_Scope_Row;
   begin
      if isEmpty (C) or else Desktop_Trust_Domains.Is_Locked then
         return;
      end if;
      drawDappledShadow (C.x, C.y, C.w, C.h);
      fillRect (C.x, C.y, C.w, C.h, Th.panel);
      Settings_Controls.Stroke_Raised (UC, (C.x, C.y, C.w, C.h), Th);
      --  Violet gradient title bar for Autonomous Agent consent.
      settingsGradient (UC, (C.x + 2, C.y + 2, C.w - 4, AGENT_TITLE_H - 2), Violet, VioletDark);
      drawDomainShield (C.x + 14, C.y + (AGENT_TITLE_H - 11) / 2, Th.selectionText);
      drawUIText (C.x + 32, C.y + (AGENT_TITLE_H - Line_H) / 2, Agent_Title_Text,
                  Th.selectionText, Violet, True, CuBit.Fonts.Sans_Semibold);
      drawUIText (C.x + AGENT_PAD_X, C.y + AGENT_SUB_Y, agentPeerSubtitle,
                  Th.muted, Th.panel, True);
      fillRect (C.x + AGENT_PAD_X, C.y + AGENT_ROWS_Y - 8, C.w - 2 * AGENT_PAD_X, 1, Th.shadow);
      fillRect (C.x + AGENT_PAD_X, C.y + AGENT_ROWS_Y - 7, C.w - 2 * AGENT_PAD_X, 1, Th.highlight);

      Draw_Scope_Row (1, Desktop_Agent_Consent.Scope_Build_Test, UIK.Digit_1, Agent_Row_1_Text);
      Draw_Scope_Row (2, Desktop_Agent_Consent.Scope_Upgrade_Apps, UIK.Digit_2, Agent_Row_2_Text);
      Draw_Scope_Row (3, Desktop_Agent_Consent.Scope_Capture_Screen, UIK.Digit_3, Agent_Row_3_Text);
      Draw_Scope_Row (4, Desktop_Agent_Consent.Scope_Network_LAN, UIK.Digit_4, Agent_Row_4_Text);
      Draw_Scope_Row (5, Desktop_Agent_Consent.Scope_Read_Personal, UIK.Digit_5, Agent_Row_5_Text,
                      Warn => True);

      declare
         LR    : constant Rect := agentLifetimeRect;
         Style : constant CuBit.UI.Button_Style :=
           (if consentPressing = 1 then CuBit.UI.Button_Pressed
            elsif consentHover = 1 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         Cap_W : constant Natural := Hints.Key_Width (UIK.T);
      begin
         if not isEmpty (LR) then
            Settings_Controls.Draw_Button_Frame (UC, (LR.x, LR.y, LR.w, LR.h), Th, Style);
            drawUIText (LR.x + 12, LR.y + (LR.h - Line_H) / 2,
                        agentLifetimeLine, Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
            if LR.w > Cap_W + 12 then
               Hints.Draw_Key
                 (False, LR.x + LR.w - Cap_W - 10,
                  LR.y + (if LR.h > Cap_H then (LR.h - Cap_H) / 2 else 0),
                  UIK.T, Th, Shade => CuBit.UI.Keycaps.Neutral);
            end if;
         end if;
      end;

      declare
         DR       : constant Rect := agentDenyButtonRect;
         AR       : constant Rect := agentApproveButtonRect;
         DW       : constant Natural := uiTextWidth (Agent_Deny_Text, CuBit.Fonts.Sans_Semibold);
         AW       : constant Natural := uiTextWidth (Agent_Approve_Text, CuBit.Fonts.Sans_Semibold);
         Esc_W    : constant Natural := Hints.Key_Width (UIK.Escape);
         Ent_W    : constant Natural := Hints.Key_Width (UIK.Enter);
         D_Style  : constant CuBit.UI.Button_Style :=
           (if consentPressing = 2 then CuBit.UI.Button_Pressed
            elsif consentHover = 2 or else consentFocused = 0 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         A_Style  : constant CuBit.UI.Button_Style :=
           (if consentPressing = 3 then CuBit.UI.Button_Pressed
            elsif consentHover = 3 or else consentFocused = 1 then CuBit.UI.Button_Hot
            else CuBit.UI.Button_Normal);
         D_Tot    : constant Natural := DW + 8 + Esc_W;
         A_Tot    : constant Natural := AW + 8 + Ent_W;
      begin
         if not isEmpty (DR) then
            Settings_Controls.Draw_Button_Frame (UC, (DR.x, DR.y, DR.w, DR.h), Th, D_Style);
            declare
               SX : constant Natural := DR.x + (if DR.w > D_Tot then (DR.w - D_Tot) / 2 else 8);
            begin
               drawUIText (SX, DR.y + (DR.h - Line_H) / 2, Agent_Deny_Text,
                           Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
               Hints.Draw_Key
                 (False, SX + DW + 8,
                  DR.y + (if DR.h > Cap_H then (DR.h - Cap_H) / 2 else 0),
                  UIK.Escape, Th, Shade => CuBit.UI.Keycaps.Neutral);
            end;
            if consentFocused = 0 then
               drawFocusRing (DR);
            end if;
         end if;
         if not isEmpty (AR) then
            Settings_Controls.Draw_Button_Frame (UC, (AR.x, AR.y, AR.w, AR.h), Th, A_Style);
            if AR.h > 8 then
               fillRect (AR.x + 4, AR.y + 4, 3, AR.h - 8, Violet);
            end if;
            declare
               SX : constant Natural := AR.x + (if AR.w > A_Tot then (AR.w - A_Tot) / 2 else 10);
            begin
               drawUIText (SX, AR.y + (AR.h - Line_H) / 2, Agent_Approve_Text,
                           Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
               Hints.Draw_Key
                 (False, SX + AW + 8,
                  AR.y + (if AR.h > Cap_H then (AR.h - Cap_H) / 2 else 0),
                  UIK.Enter, Th, Shade => CuBit.UI.Keycaps.Accent);
            end;
            if consentFocused = 1 then
               drawFocusRing (AR);
            end if;
         end if;
      end;
      --  Live OS -> User Reverse-TOTP verification strip on Agent Consent Card.
      drawOSSealStrip
        ((x => C.x + AGENT_PAD_X,
          y => C.y + AGENT_SEAL_Y,
          w => C.w - 2 * AGENT_PAD_X,
          h => GREETER_SEAL_H),
         Desktop_Trust_Domains.OS_Verify_Available,
         Desktop_Trust_Domains.OS_Verify_Paired,
         greeterOSVerifyText,
         Desktop_Trust_Domains.OS_Verify_Seconds_Left);
   end drawAgentConsentCard;

   --  The Apps menu's rows (or, with a category open, its entries) as
   --  drawn, logged whenever that changes: tests click them through the
   --  tablet (tests/desktop-launch). Natural'Last: the menu is closed.
   loggedMenuOpen : Natural := Natural'Last;

   procedure logMenuGeometry is
      function Place (Item : Rect) return String is
        (" at" & Natural'Image (Item.x) & "," & Natural'Image (Item.y) &
         " size" & Natural'Image (Item.w) & " x" & Natural'Image (Item.h));
   begin
      if launchMenuState.Open = 0 then
         for row in 1 .. launchRows loop
            debugPrint ("desktop: apps menu row" & Natural'Image (row) & " " &
              LM.Category_Name (LM.Category_Of (launchMenu, row)) & Place (launchItemRect (row)) & LF);
         end loop;
      else
         for index in 1 .. LM.Items (launchMenu, launchMenuState.Open) loop
            declare
               entryIndex : constant Natural := LM.Entry_Of (launchMenu, launchMenuState.Open, index);
            begin
               if entryIndex in 1 .. launchMenu.Count then
                  debugPrint ("desktop: apps menu entry" & Natural'Image (index) & " " &
                    Desktop_Launch.Label_Of (launchMenu.Entries (entryIndex)) &
                    Place (launchSubItemRect (index)) & LF);
               end if;
            end;
         end loop;
      end if;
   end logMenuGeometry;

   procedure drawLaunchMenu is
      r : constant Rect := launchMenuRect;

      procedure drawRow
         (item     : Rect;
          selected : Boolean;
          icon     : Desktop_Icons.Icon_ID;
          label    : String;
          fg       : Unsigned_32;
          arrow    : Boolean;
          open     : Boolean := False)
      is
         --  A category whose submenu is open while the keyboard is in that
         --  submenu: the Deskbar's active look (as the Apps button).
         D : constant DBS.Palette := deskbarColors;
         bg : constant Unsigned_32 :=
           (if selected then C_ACCENT elsif open then D.Active else C_PANEL);
         textColor : constant Unsigned_32 :=
           (if selected then C_WHITE elsif open then D.Active_Text else fg);
      begin
         if isEmpty (item) then
            return;
         end if;
         if selected or else open then
            fillRect (item.x, item.y, item.w, item.h, bg);
         end if;
         drawIcon (icon, item.x + 8, item.y + (item.h - Desktop_Icons.ICON_SIZE) / 2, bg);
         drawUIText (item.x + 40, item.y + (item.h - CuBit.Fonts.Line_Height) / 2, label, textColor, bg);
         if arrow and then item.w > 24 then
            drawUIText (item.x + item.w - 18, item.y + (item.h - CuBit.Fonts.Line_Height) / 2, ">",
                        textColor, bg);
         end if;
      end drawRow;
   begin
      if not launchMenuOpen or else isEmpty (r) then
         loggedMenuOpen := Natural'Last;
         return;
      end if;
      if loggedMenuOpen /= launchMenuState.Open then
         loggedMenuOpen := launchMenuState.Open;
         logMenuGeometry;
      end if;

      drawDappledShadow (r.x, r.y, r.w, r.h);
      fillRect (r.x, r.y, r.w, r.h, C_PANEL);
      strokeRect (r.x, r.y, r.w, r.h, C_EDGE, C_SHADOW);
      fillRect (r.x, r.y, 4, r.h, C_ACCENT);

      drawIcon (Desktop_Icons.Start, r.x + 12, r.y + 10, C_PANEL);
      drawUIText (r.x + 44, r.y + 10 + (Desktop_Icons.ICON_SIZE - CuBit.Fonts.Line_Height) / 2, "CuBit",
                  C_TEXT, C_PANEL);
      for row in 1 .. launchRows loop
         drawRow
           (launchItemRect (row),
            launchMenuState.Row = row and then not launchMenuState.In_Submenu,
            categoryIcon (LM.Category_Of (launchMenu, row)),
            LM.Category_Name (LM.Category_Of (launchMenu, row)),
            C_TEXT, True, open => launchMenuState.Open = row);
      end loop;
      declare
         sep : constant Rect := launchSeparatorRect;
      begin
         fillRect (sep.x, sep.y, sep.w, sep.h, C_EDGE);
      end;
      --  Restart... is shown greyed (LM.Restart_Enabled): no platform reset
      --  path yet. Shut Down... asks for one confirmation.
      drawRow (launchItemRect (launchRestartRow),
               LM.Restart_Enabled and then launchMenuState.Row = launchRestartRow
                 and then not launchMenuState.In_Submenu,
               Desktop_Icons.Power, "Restart...", (if LM.Restart_Enabled then C_TEXT else C_MUTED), False);
      drawRow (launchItemRect (launchShutDownRow),
               launchMenuState.Row = launchShutDownRow and then not launchMenuState.In_Submenu,
               Desktop_Icons.Power, "Shut Down...", C_TEXT, False);

      --  The open category's submenu, in the same look.
      declare
         sub : constant Rect := launchSubmenuRect;
      begin
         if not isEmpty (sub) then
            drawDappledShadow (sub.x, sub.y, sub.w, sub.h);
            fillRect (sub.x, sub.y, sub.w, sub.h, C_PANEL);
            strokeRect (sub.x, sub.y, sub.w, sub.h, C_EDGE, C_SHADOW);
            for index in 1 .. LM.Items (launchMenu, launchMenuState.Open) loop
               declare
                  entryIndex : constant Natural := LM.Entry_Of (launchMenu, launchMenuState.Open, index);
               begin
                  if entryIndex in 1 .. launchMenu.Count then
                     drawRow
                       (launchSubItemRect (index),
                        (launchMenuState.In_Submenu and then launchMenuState.Item = index)
                          or else (launchZoneOpen and then launchZoneSubItem = index),
                        launchMenu.Entries (entryIndex).Icon,
                        Desktop_Launch.Label_Of (launchMenu.Entries (entryIndex)),
                        C_TEXT,
                        launchZoneOpen and then launchZoneSubItem = index);
                  end if;
               end;
            end loop;
         end if;
      end;

      --  Right-click "Open in Zone" popup: lets the user launch any app into
      --  any active non-System Trust Domain (Personal, Work, Web, Vault, ...).
      declare
         zm  : constant Rect := launchZoneMenuRect;
         cnt : constant Natural := Desktop_Trust_Domains.Launchable_Zone_Count;
      begin
         if not isEmpty (zm) and then cnt > 0 then
            drawDappledShadow (zm.x, zm.y, zm.w, zm.h);
            fillRect (zm.x, zm.y, zm.w, zm.h, C_PANEL);
            strokeRect (zm.x, zm.y, zm.w, zm.h, C_EDGE, C_SHADOW);
            drawUIText
              (zm.x + 10, zm.y + (LAUNCH_ZONE_HDR_H - CuBit.Fonts.Line_Height) / 2,
               "Open in Zone", C_MUTED, C_PANEL);
            fillRect (zm.x + 8, zm.y + LAUNCH_ZONE_HDR_H - 2, zm.w - 16, 1, C_EDGE);
            for I in 1 .. cnt loop
               declare
                  zId    : Domain_Identities.Domain_Identity;
                  zLbl   : Desktop_Trust_Domains.DCA.Label_Text;
                  zLen   : Desktop_Trust_Domains.DCA.Label_Length;
                  zColor : Unsigned_32;
                  zShld  : Boolean;
                  ir     : constant Rect := launchZoneItemRect (I);
                  hot    : constant Boolean := launchZoneHover = I;
                  bg     : constant Unsigned_32 := (if hot then C_ACCENT else C_PANEL);
                  fg     : constant Unsigned_32 := (if hot then C_WHITE else C_TEXT);
               begin
                  Desktop_Trust_Domains.Launchable_Zone_At (I, zId, zLbl, zLen, zColor, zShld);
                  if not isEmpty (ir) and then zLen > 0 then
                     if hot then
                        fillRect (ir.x, ir.y, ir.w, ir.h, bg);
                     end if;
                     --  3D beveled Zone color badge swatch
                     fillRect (ir.x + 6, ir.y + (ir.h - 10) / 2, 10, 10, zColor);
                     strokeRect (ir.x + 6, ir.y + (ir.h - 10) / 2, 10, 10,
                                 blendColor (zColor, C_WHITE, 180),
                                 blendColor (zColor, C_SHADOW, 140));
                     declare
                        Base : constant String := Desktop_Trust_Domains.Label_Text (zId);
                        Text : constant String :=
                          (if zShld then Base & " · Shielded" else Base);
                     begin
                        drawUIText
                          (ir.x + 22, ir.y + (ir.h - CuBit.Fonts.Line_Height) / 2,
                           fitText (Text, (if ir.w > 26 then ir.w - 26 else 0)),
                           fg, bg);
                     end;
                  end if;
               end;
            end loop;
         end if;
      end;
   end drawLaunchMenu;

   --  Apps: the CuBit logo and "Apps", then the separator before the tasks.
   procedure drawAppsButton is
      r : constant Rect := launchButtonRect;
      C : constant DBS.Palette := deskbarColors;
      fill : constant Unsigned_32 := (if launchMenuOpen then C.Active else C.Button);
   begin
      if isEmpty (r) then
         return;
      end if;
      drawBox (r, fill, (if launchMenuOpen then C.Active_Edge else C.Button_Edge));
      drawIconIn (Desktop_Icons.Start, r, DBS.Icon_Left, fill);
      drawBoldText (r.x + DBS.Icon_Left + Desktop_Icons.ICON_SIZE + DBS.Icon_Label_Gap,
                    taskbarTextY (r), "Apps", C.Active_Text, fill);
      if deskbarFocus = Apps_Focus then
         drawFocusRing (r);
      end if;
      fillRect (r.x + r.w + DBS.Separator_Margin,
                taskbarY + (TASKBAR_H - DBS.Separator_Height) / 2,
                1, DBS.Separator_Height, C.Separator);
   end drawAppsButton;

   ---------------------------------------------------------------------------
   --  Network glyphs (square, drawn, not icons: they change with the link).
   ---------------------------------------------------------------------------
   procedure drawGlyphPart (x, y : Natural; P : NG.Part; ink : Unsigned_32) is
   begin
      if P.Outline then
         strokeRect (x + P.X, y + P.Y, P.W, P.H, ink, ink);
      else
         fillRect (x + P.X, y + P.Y, P.W, P.H, ink);
      end if;
   end drawGlyphPart;

   --  Signal strength: four rising bars, Bars of them in Ink.
   procedure drawSignalGlyph (x, y : Natural; Bars : DNM.Signal_Bars; Ink, Faint : Unsigned_32) is
   begin
      for B in NG.Bar_Index loop
         drawGlyphPart (x, y, NG.Bar (B), (if B <= Natural (Bars) then Ink else Faint));
      end loop;
   end drawSignalGlyph;

   --  A wired port; Ink while the link is up.
   procedure drawWiredGlyph (x, y : Natural; Up : Boolean; Ink, Faint : Unsigned_32) is
   begin
      for P in NG.Port_Index loop
         drawGlyphPart (x, y, NG.Port (P), (if Up then Ink else Faint));
      end loop;
   end drawWiredGlyph;

   --  Any Ethernet interface's link is up.
   function wiredUp return Boolean is
     (netHave and then
      (for some I in 1 .. netReport.Count =>
         netReport.Interfaces (I).Kind = CuBit.Net_Link.Ethernet
         and then netReport.Interfaces (I).Condition = CuBit.Net_Link.Up));

   --  The Wi-Fi interface's address while its link is up (0: none).
   function wifiAddress return Unsigned_32 is
      W : constant NMR.Record_Count :=
        (if netHave then DNM.Interface_Of (netReport, CuBit.Net_Link.Wireless) else 0);
   begin
      if W = 0 or else netReport.Interfaces (W).Condition /= CuBit.Net_Link.Up then
         return 0;
      end if;
      return netReport.Interfaces (W).Settings.Address;
   end wifiAddress;

   --  The bars of the network joined (0 when none).
   function wifiBars return DNM.Signal_Bars is
   begin
      if wifiReport.State = CuBit.Wifi_Control.Connected then
         for N in 1 .. wifiNetworkCount loop
            if wifiNetworks (N).Current then
               return DNM.Bars_Of (wifiNetworks (N).Signal);
            end if;
         end loop;
      end if;
      return 0;
   end wifiBars;

   function toUITier (Tier : DLB.Activity_Tier) return CuBit.UI.Activity_Tier is
     (case Tier is
        when DLB.Idle     => CuBit.UI.Activity_Idle,
        when DLB.Low      => CuBit.UI.Activity_Low,
        when DLB.Moderate => CuBit.UI.Activity_Moderate,
        when DLB.High     => CuBit.UI.Activity_High);

   --  Render the Deskbar CPU activity grid via the native CuBit.UI toolkit widget.
   procedure drawCPUMonitor (x : Natural; r : Rect) is
      Count : constant Natural := cpuMonitorCount;
      cw    : constant Natural := cpuGroupWidth;
      C     : constant DBS.Palette := deskbarColors;
      UC    : constant CuBit.UI.Canvas := desktopUICanvas;
      Th    : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Hot   : constant Boolean := pointInRect (cursorX, cursorY, cpuMonitorRect);
   begin
      if Count = 0 or else cw = 0 then
         return;
      end if;
      declare
         Cells : CuBit.UI.Activity_Tier_Array (0 .. Count - 1);
      begin
         for Idx in Cells'Range loop
            declare
               Busy : constant DLB.Percent :=
                 (if cpuCount > 0 and then Idx < cpuCount and then cpuLoads (Idx).Known
                  then cpuLoads (Idx).Busy
                  else cpuAll.Busy);
            begin
               Cells (Idx) := toUITier (DLB.Tier_Of (Busy));
            end;
         end loop;
         Settings_Controls.Draw_Activity_Grid
           (UC, (x => x, y => r.y, w => cw, h => r.h), Th, Cells,
            Background => C.Status, Use_Background => True, Hot => Hot);
      end;
   end drawCPUMonitor;

   --  Render the Deskbar RAM vertical gauge via the native CuBit.UI toolkit widget.
   procedure drawRAMMonitor (x : Natural; r : Rect) is
      rw  : constant Natural := ramGroupWidth;
      C   : constant DBS.Palette := deskbarColors;
      UC  : constant CuBit.UI.Canvas := desktopUICanvas;
      Th  : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Hot : constant Boolean := pointInRect (cursorX, cursorY, ramMonitorRect);
   begin
      if rw = 0 then
         return;
      end if;
      Settings_Controls.Draw_Level_Meter
        (UC, (x => x, y => r.y, w => rw, h => r.h), Th,
         Percent => memoryUsed, Tier => toUITier (DLB.Memory_Tier (memoryUsed)),
         Background => C.Status, Use_Background => True, Hot => Hot);
   end drawRAMMonitor;

   --  The "screen captured" mark (who is acting: the remote session took a
   --  frame): a screen outline in the item's ink with a recording dot in
   --  the badge colour, ICON_SIZE square like the other items.
   procedure drawCaptureGlyph (x, y : Natural; Ink, Dot : Unsigned_32) is
      S : constant Natural := Desktop_Icons.ICON_SIZE;
      Inset : constant := 1;
      Screen_H : constant Natural := S * 2 / 3;
      Dot_Size : constant Natural := S / 3;
      Stand : constant Natural := S / 4;
   begin
      fillRect (x + Inset, y + Inset, S - 2 * Inset, 1, Ink);
      fillRect (x + Inset, y + Inset + Screen_H - 1, S - 2 * Inset, 1, Ink);
      fillRect (x + Inset, y + Inset, 1, Screen_H, Ink);
      fillRect (x + S - Inset - 1, y + Inset, 1, Screen_H, Ink);
      fillRect (x + (S - Stand) / 2, y + Inset + Screen_H + 1, Stand, 2, Ink);
      fillRect (x + (S - Dot_Size) / 2, y + Inset + (Screen_H - Dot_Size) / 2, Dot_Size, Dot_Size, Dot);
   end drawCaptureGlyph;

   --  The battery (PWR-004, Desktop_Battery_Glyph): an outline and its
   --  terminal, filled as far as the charge goes (Track when unknown; the
   --  alarm colour while low); a bolt cut into the fill while charging, an
   --  exclamation mark while low. Drawn, never blinking; the item's name
   --  says the same in words.
   procedure drawBatteryGlyph (x, y : Natural; Ink, Faint, Alarm, Cut : Unsigned_32) is
      package BG renames Desktop_Battery_Glyph;
      fill : constant Natural := Desktop_Power_Text.Fill_Width (powerSummary.Charge, BG.Fill_Width);
      low : constant Boolean := Desktop_Power_Text.Low_Mark (powerSummary);
   begin
      strokeRect (x + BG.Body_X, y + BG.Body_Y, BG.Body_W, BG.Body_H, Ink, Ink);
      fillRect (x + BG.Terminal_X, y + BG.Terminal_Y, BG.Terminal_W, BG.Terminal_H, Ink);
      if not powerSummary.Charge.Known then
         fillRect (x + BG.Fill_X, y + BG.Fill_Y, BG.Fill_Width, BG.Fill_H, Faint);
      elsif fill > 0 then
         fillRect (x + BG.Fill_X, y + BG.Fill_Y, fill, BG.Fill_H, (if low then Alarm else Ink));
      end if;
      if Desktop_Power_Text.Mains_Mark (powerSummary) then
         for P in BG.Bolt_Index loop
            fillRect (x + BG.Bolt (P).X, y + BG.Bolt (P).Y, BG.Bolt (P).W, BG.Bolt (P).H, Cut);
         end loop;
      elsif low then
         fillRect (x + BG.Mark_X, y + BG.Mark_Y, BG.Mark_W, BG.Mark_H, Ink);
         fillRect (x + BG.Mark_X, y + BG.Dot_Y, BG.Mark_W, BG.Dot_H, Ink);
      end if;
   end drawBatteryGlyph;

   --  The status button: unread notifications, the load bars, the shown
   --  status items and the clock. It opens the Deskbar panel.
   procedure drawStatusButton is
      r : constant Rect := statusRect;
      C : constant DBS.Palette := deskbarColors;
      shown : constant DSI.Presence := statusShown;
      unread : constant Natural := Natural (DN.Unread (notifications));
      x : Natural := r.x + DBS.Status_Padding;
      Badge_Limit : constant := 9;
      glyphY : constant Natural :=
        r.y + (if r.h > Desktop_Icons.ICON_SIZE then (r.h - Desktop_Icons.ICON_SIZE) / 2 else 0);
   begin
      if isEmpty (r) then
         return;
      end if;
      drawBox (r, C.Status, (if deskbarPanelOpen then C.Status_Open else C.Status_Edge));
      if unread > 0 then
         declare
            badge : constant Rect :=
              (x => x, y => r.y + (r.h - DBS.Badge_Size) / 2, w => DBS.Badge_Size, h => DBS.Badge_Size);
            text : constant String := (if unread > Badge_Limit then "9+" else countText (unread));
         begin
            fillRect (badge.x, badge.y, badge.w, badge.h, C.Badge);
            drawUIText (badge.x + (if badge.w > uiTextWidth (text) then (badge.w - uiTextWidth (text)) / 2 else 0),
                        taskbarTextY (r), text, C.Badge_Text, C.Badge);
            x := x + DBS.Badge_Size + DBS.Status_Item_Gap;
         end;
      end if;
      declare
         cw : constant Natural := cpuGroupWidth;
         rw : constant Natural := ramGroupWidth;
      begin
         if cw > 0 then
            drawCPUMonitor (x, r);
            x := x + cw;
            if rw > 0 then
               x := x + DLB.Group_Gap;
            else
               x := x + DBS.Status_Item_Gap;
            end if;
         end if;
         if rw > 0 then
            drawRAMMonitor (x, r);
            x := x + rw + DBS.Status_Item_Gap;
         end if;
      end;
      for I in DSI.Item loop
         if shown (I) then
            case I is
               when DSI.Wired => drawWiredGlyph (x, glyphY, wiredUp, C.Active_Text, C.Muted);
               when DSI.Wifi  => drawSignalGlyph (x, glyphY, wifiBars, C.Active_Text, C.Track);
               when DSI.Screen_Capture => drawCaptureGlyph (x, glyphY, C.Active_Text, C.Badge);
               when DSI.Battery => drawBatteryGlyph (x, glyphY, C.Active_Text, C.Track, C.Badge, C.Status);
               when others    => drawIconIn (DSI.Icon (I, masterAudio.Muted), r, x - r.x, C.Status);
            end case;
            x := x + Desktop_Icons.ICON_SIZE + DBS.Status_Item_Gap;
         end if;
      end loop;
      drawUIText (x, taskbarTextY (r), clockText, C.Active_Text, C.Status);
      if deskbarFocus = Status_Focus then
         drawFocusRing (r);
      end if;

      --  Slice B: Seat chip ("Owner" / "Guest · Exit") just left of status tray,
      --  followed to its left by the ambient cross-domain paste flash (1.8 s)
      --  or active non-System Zone chip.
      declare
         seatR      : constant Rect := seatChipRect;
         chipRightX : Natural := r.x;
         flashTxt   : constant String := Desktop_Trust_Domains.Flash_Text (nowMonotonic);
         focusDom   : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;
         showChip   : Boolean := False;
         chipTxt    : String (1 .. 64) := [others => ' '];
         chipLen    : Natural := 0;
         chipCol    : Unsigned_32 := 16#FF5B_3FC4#;
         chipShield : Boolean := False;
      begin
         if not isEmpty (seatR) then
            declare
               Th    : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
               UC    : constant CuBit.UI.Canvas := desktopUICanvas;
               sLbl  : constant String := Desktop_Trust_Domains.Seat_Chip_Text;
               Guest : constant Boolean := Desktop_Trust_Domains.Is_Guest_Active;
               nCol  : constant Unsigned_32 :=
                 (if Guest then 16#FF08_91B2# else 16#FF10_B981#); --  Cyan Guest / Emerald "safe / you"
               St       : constant CuBit.UI.Button_Style :=
                 (if seatButtonHover then CuBit.UI.Button_Hot else CuBit.UI.Button_Normal);
               contentW : constant Natural :=
                 14 + uiTextWidth (sLbl, CuBit.Fonts.Sans_Semibold);
               ix       : constant Natural :=
                 seatR.x + (if seatR.w > contentW then (seatR.w - contentW) / 2 else 0);
            begin
               Settings_Controls.Draw_Button_Frame
                 (UC, (seatR.x, seatR.y, seatR.w, seatR.h), Th, St);
               if Guest then
                  drawDomainShield (ix, seatR.y + (seatR.h - 11) / 2, nCol);
               else
                  drawUserGlyph (ix, seatR.y + (seatR.h - 10) / 2, nCol);
               end if;
               drawUIText (ix + 14, taskbarTextY (seatR), sLbl, Th.text, Th.face, True,
                           CuBit.Fonts.Sans_Semibold);
               chipRightX := seatR.x;
            end;
         end if;
         declare
            agR : constant Rect := agentPillRect;
         begin
            if not isEmpty (agR) then
               declare
                  Th   : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
                  UC   : constant CuBit.UI.Canvas := desktopUICanvas;
                  aCol : constant Unsigned_32 :=
                    (if Desktop_Agent_Consent.Pill_Paused then 16#FFD9_7706# else 16#FF7C_3AED#);
                  St       : constant CuBit.UI.Button_Style :=
                    (if agentPauseHover or else agentWipeHover then CuBit.UI.Button_Hot
                     else CuBit.UI.Button_Normal);
                  aLbl     : constant String :=
                    Desktop_Agent_Consent.Pill_Text & "  |  " &
                    (if Desktop_Agent_Consent.Pill_Paused then "Resume" else "Pause") &
                    "  |  Wipe";
                  contentW : constant Natural :=
                    14 + uiTextWidth (aLbl, CuBit.Fonts.Sans_Semibold);
                  ix       : constant Natural :=
                    agR.x + (if agR.w > contentW then (agR.w - contentW) / 2 else 0);
               begin
                  Settings_Controls.Draw_Button_Frame
                    (UC, (agR.x, agR.y, agR.w, agR.h), Th, St);
                  drawDomainShield (ix, agR.y + (agR.h - 11) / 2, aCol);
                  drawUIText (ix + 14, taskbarTextY (agR), aLbl,
                              Th.text, Th.face, True, CuBit.Fonts.Sans_Semibold);
                  chipRightX := agR.x;
               end;
            end if;
         end;
         if focusSurface /= 0 then
            for i in SurfaceIndex loop
               if store.Surfaces (i).used and then store.Surfaces (i).id = focusSurface then
                  focusDom := store.Surfaces (i).ownerDomain;
                  exit;
               end if;
            end loop;
         end if;
         if flashTxt'Length > 0 then
            chipLen := Natural'Min (flashTxt'Length, chipTxt'Length);
            chipTxt (1 .. chipLen) := flashTxt (flashTxt'First .. flashTxt'First + chipLen - 1);
            chipCol := 16#FFD9_7706#;
            chipShield := True;
            showChip := True;
         elsif Desktop_Trust_Domains.Is_Non_System (focusDom) then
            declare
               dom : constant Domain_Identities.Domain_Identity := focusDom;
               lbl : constant String := Desktop_Trust_Domains.Pill_Text (dom);
            begin
               if lbl'Length > 0 then
                  chipLen := Natural'Min (lbl'Length, chipTxt'Length);
                  chipTxt (1 .. chipLen) := lbl (lbl'First .. lbl'First + chipLen - 1);
                  chipCol := Desktop_Trust_Domains.Accent_Color (dom);
                  chipShield := Desktop_Trust_Domains.Is_Shielded (dom);
                  showChip := True;
               end if;
            end;
         end if;
         if showChip and then chipLen > 0 then
            declare
               shieldW  : constant Natural := (if chipShield then 13 else 0);
               textW    : constant Natural :=
                 uiTextWidth (chipTxt (1 .. chipLen), CuBit.Fonts.Sans_Semibold);
               contentW : constant Natural := shieldW + textW;
               cw       : constant Natural := contentW + 16;
               ch       : constant Natural := 24;
               cy       : constant Natural := r.y + (r.h - ch) / 2;
               cbg      : constant Unsigned_32 := blendColor (chipCol, C.Status, 18);
               cfg      : constant Unsigned_32 := blendColor (chipCol, C.Active_Text, 40);
            begin
               if chipRightX > primaryBounds.x + cw + 120 then
                  declare
                     cx : constant Natural := chipRightX - cw - 8;
                     tx : Natural := cx + (cw - contentW) / 2;
                  begin
                     drawDomainPillBox (cx, cy, cw, ch, cbg, chipCol);
                     if chipShield then
                        drawDomainShield (tx, cy + (ch - 11) / 2, chipCol);
                        tx := tx + 13;
                     end if;
                     drawUIText (tx, taskbarTextY ((cx, cy, cw, ch)), chipTxt (1 .. chipLen),
                                 cfg, cbg, True, CuBit.Fonts.Sans_Semibold);
                  end;
               end if;
            end;
         end if;
      end;
   end drawStatusButton;


   function noteAccent (N : DN.Notification) return Unsigned_32 is
     (if N.Accent.Declared then Unsigned_32 (N.Accent.Value) else CuBit.UI.Current_Theme.accent);

   --  The joined network's name ("" when none).
   function joinedText return String is
   begin
      for N in 1 .. wifiNetworkCount loop
         if wifiNetworks (N).Current then
            return DNM.Text_Of (wifiNetworks (N).Name);
         end if;
      end loop;
      return "";
   end joinedText;

   function panelView return SP.View is
     ((Clock      => clockText,
       Date       => SP.To_Short
         (if clockDateKnown
          then DBL.Weekday_Name (DBL.Day_Of_Week (clockDate.Year, clockDate.Month, clockDate.Day)) &
               Natural'Image (clockDate.Day) & " " & DBL.Month_Name (clockDate.Month)
          else ""),
       Audio      => masterAudio.Available,
       Level      => masterAudio.Level,
       Muted      => masterAudio.Muted,
       Quiet      => DN.Quiet (notifications),
       Note_Rows  => panelNoteRows,
       Wifi_Shown => DNM.Wifi_Present (wifiHave, wifiReport),
       Wifi_State => wifiReport.State,
       Joined     => SP.To_Short (joinedText),
       Wifi_Address => wifiAddress,
       Wifi_Bars  => wifiBars,
       System_Shown => systemShown,
       CPU_Count  => cpuCount,
       CPU_All    => cpuAll,
       CPUs       => cpuLoads,
       Memory_Known => memoryKnown,
       Memory_Used  => memoryUsed,
       Remote_Shown => remoteShown,
       Remote_Paired => Desktop_Capture_Policy."=" (Desktop_Capture.Session, Desktop_Capture_Policy.Paired),
       Remote_Peer => SP.To_Short (Desktop_Capture.Peer),
       Capture_Allowed => Desktop_Capture.Allowed,
       Replacement_Allowed => Desktop_Status_Refresh.Replacement_Shown,
       Power_Shown => batteryShown,
       Power_Row => SP.To_Row (Desktop_Power_Text.Row_Text (powerSummary))));

   --  Render the panel (the toolkit's pass), reporting what the user did.
   procedure renderPanel (acts : in out SP.Action_List) is
   begin
      SP.Render (panelView, notifications, netLayout, netReport, wifiNetworks, wifiNetworkCount,
                 wifiJoin, addressEditor, acts);
      panelDirty := False;
      --  Where the panel and its app replacement switch are, once per
      --  opening (the log reader, and a test's pointer, find them).
      if not panelPlaceLogged then
         declare
            r : constant Rect := panelRect;
            sx, sy : Natural;
            drawn : Boolean;
         begin
            SP.Replacement_Switch (sx, sy, drawn);
            debugPrint ("desktop: status panel open at " & Decimal (Unsigned_64 (r.x)) & "," &
                        Decimal (Unsigned_64 (r.y)) & " (" & Decimal (Unsigned_64 (r.w)) & "x" &
                        Decimal (Unsigned_64 (r.h)) & ")" &
                        (if drawn then "; Allow app replacement switch at " &
                           Decimal (Unsigned_64 (r.x + sx)) & "," & Decimal (Unsigned_64 (r.y + sy))
                         else "") & LF);
         end;
         panelPlaceLogged := True;
      end if;
      --  New pixels: a new source when the buffer moved or resized, else a
      --  new version of the same one.
      if panelSurface.bufferAddr /= SP.Buffer or else panelSurface.bufferH /= SP.Buffer_Height then
         if panelSurface.id /= 0 then
            Desktop_Compositor.Retire_Source (Compositor_Source_Content.Source_Key (panelSurface.id));
         end if;
         panelSourceSerial := panelSourceSerial + 1;
         panelSurface := (others => <>);
         panelSurface.id := Panel_Source_Base + panelSourceSerial;
         panelSurface.bufferAttached := SP.Buffer /= System.Null_Address;
         panelSurface.bufferAddr := SP.Buffer;
         panelSurface.bufferW := SP.Buffer_Width;
         panelSurface.bufferH := SP.Buffer_Height;
         panelSurface.bufferPitch := SP.Buffer_Pitch;
         panelSurface.bufferFormat := PIXEL_FORMAT_BGRA8888;
      end if;
      panelSurface.contentVersion := Compositor_Source_Content."+" (panelSurface.contentVersion, 1);
      Desktop_Compositor.Note_Source_Change
        (Compositor_Source_Content.Source_Key (panelSurface.id),
         Compositor_Source_Content.Whole
           (Natural'Min (SP.Buffer_Height, Compositor_Source_Content.Maximum_Rows)));
   end renderPanel;

   --  The panel's layer: rendered again only when marked (input, a model
   --  change), then composed like a client surface.
   procedure drawDeskbarPanel is
      r : constant Rect := panelRect;
   begin
      if not deskbarPanelOpen or else isEmpty (r) then
         return;
      end if;
      if panelDirty or else SP.Buffer_Height < r.h then
         declare
            ignored : SP.Action_List;
         begin
            --  A passive pass: no input is pending, so nothing is reported.
            renderPanel (ignored);
         end;
      end if;
      drawDappledShadow (r.x, r.y, r.w, r.h);
      if panelSurface.bufferAttached and then r.h > 0 and then SP.Buffer_Height >= r.h then
         drawClientBuffer (panelSurface, r.x, r.y, r.w, r.h);
      end if;
   end drawDeskbarPanel;

   --  The toasted notification: shown briefly above the status button.
   function toastPosition return DN.Count is
     (if deskbarPanelOpen or else DN.Toast (notifications) = DN.No_Notification then 0
      else DN.Find (notifications, DN.Toast (notifications)));
   function toastShown return Boolean is (toastPosition /= 0);

   procedure drawToast is
      r : constant Rect := toastRect;
      C : constant DBS.Palette := deskbarColors;
      P : constant DN.Count := toastPosition;
   begin
      if P = 0 or else isEmpty (r) then
         return;
      end if;
      declare
         N : constant DN.Notification := DN.Item (notifications, P);
         textX : constant Natural := r.x + DBS.Panel_Padding + Desktop_Icons.ICON_SIZE + DBS.Icon_Label_Gap;
         room : constant Natural := (if r.x + r.w > textX + DBS.Panel_Padding then r.x + r.w - textX - DBS.Panel_Padding else 0);
         top : constant Natural := r.y + DBS.Panel_Stripe + DBS.Panel_Padding - 2;
      begin
         drawDappledShadow (r.x, r.y, r.w, r.h);
         drawBox (r, C.Row, C.Panel_Edge);
         fillRect (r.x, r.y, r.w, DBS.Panel_Stripe, noteAccent (N));
         drawIcon (N.Icon, r.x + DBS.Panel_Padding, top, C.Row);
         drawBoldText (textX, top, fitText (DN.Title_Of (N), room, CuBit.Fonts.Sans_Semibold),
                       (if N.Level = DN.Critical then C.Badge else C.Active_Text), C.Row);
         drawUIText (textX, top + CuBit.Fonts.Line_Height + 2, fitText (DN.Detail_Of (N), room), C.Muted, C.Row);
      end;
   end drawToast;

   --  One app's windows, in the order they opened.
   procedure drawGroupList is
      r : constant Rect := groupListRect;
      C : constant DBS.Palette := deskbarColors;
      W : constant TG.Windows := taskWindows;
      found : Boolean;
      slot : TG.Window_Slot;
   begin
      if isEmpty (r) then
         return;
      end if;
      drawDappledShadow (r.x, r.y, r.w, r.h);
      drawBox (r, C.Row, C.Panel_Edge);
      for R in TG.Window_Rank loop
         TG.Member_At (W, groupListKey, R, found, slot);
         exit when not found;
         declare
            S : Surface renames store.Surfaces (SurfaceIndex (slot));
            row : constant Rect := groupListRowRect (R);
            selected : constant Boolean := groupListRow = R;
            fill : constant Unsigned_32 := (if selected then C.Section else C.Row);
            textX : constant Natural := row.x + DBS.Icon_Left + Desktop_Icons.ICON_SIZE + DBS.Icon_Label_Gap;
            label : constant String := fitText
              (surfaceTitle (S), (if row.x + row.w > textX + DBS.Label_Right then row.x + row.w - textX - DBS.Label_Right else 0),
               (if S.id = focusSurface and then not S.minimized then CuBit.Fonts.Sans_Semibold else CuBit.Fonts.Sans));
            textY : constant Natural := row.y + (row.h - CuBit.Fonts.Line_Height) / 2;
         begin
            fillRect (row.x, row.y, row.w, row.h, fill);
            drawIconIn (S.appIcon, row, DBS.Icon_Left, fill);
            if S.id = focusSurface and then not S.minimized then
               drawBoldText (textX, textY, label, C.Active_Text, fill);
            else
               drawUIText (textX, textY, label, (if S.minimized then C.Dimmed_Text else C.Button_Text), fill);
            end if;
            if selected then
               drawFocusRing (row);
            end if;
         end;
      end loop;
   end drawGroupList;

   --  Clipboard manager geometry: a fixed-size panel centred above the
   --  taskbar, Clipboard_Menu.Visible_Rows rows of two text lines each.
   CLIP_MENU_W : constant := 30 * CuBit.UI_Metrics.Base_Em;
   CLIP_HEADER_H : constant := CuBit.UI_Metrics.Line_Height + 2 * CuBit.UI_Metrics.Space_L;
   CLIP_ROW_H : constant := 2 * CuBit.UI_Metrics.Line_Height + CuBit.UI_Metrics.Space_M;
   CLIP_FOOTER_H : constant := CuBit.UI_Metrics.Section_Height;
   CLIP_PREVIEW_CHARS : constant := 52;

   function clipboardMenuRect return Rect is
      h : constant Natural :=
        CLIP_HEADER_H + Clipboard_Menu.Visible_Rows * CLIP_ROW_H + CLIP_FOOTER_H;
   begin
      return clampRect
        ((x => primaryBounds.x +
                (if primaryBounds.w > CLIP_MENU_W
                 then (primaryBounds.w - CLIP_MENU_W) / 2 else 0),
          y => (if taskbarY > h + 12 then taskbarY - h - 12 else 0),
          w => CLIP_MENU_W, h => h));
   end clipboardMenuRect;

   function clipboardRowRect (offset : Natural) return Rect is
      r : constant Rect := clipboardMenuRect;
   begin
      return (x => r.x + 6, y => r.y + CLIP_HEADER_H + offset * CLIP_ROW_H,
              w => (if r.w > 12 then r.w - 12 else 0), h => CLIP_ROW_H - 2);
   end clipboardRowRect;

   --  The window title of the copying app (any of its surfaces), for the
   --  manager's second line. The source is the kernel-authenticated sender.
   function clipboardSourceName (source : Clipboard_Store.Source_Identity)
     return String is
   begin
      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
           To_Word (store.Surfaces (i).owner) = Unsigned_64 (source) and then
           store.Surfaces (i).titleLen > 0
         then
            return surfaceRawTitle (store.Surfaces (i));
         end if;
      end loop;
      return "closed app";
   end clipboardSourceName;

   procedure reloadClipboardMenu is
      use type Clipboard_Store.Slot_Count;
      rows : Clipboard_Menu.Row_Slots := [others => 0];
      count : Clipboard_Menu.Row_Count := 0;
      below : Clipboard_Store.Entry_Name := Clipboard_Store.No_Entry;
      slot : Clipboard_Store.Slot_Count;
   begin
      loop
         slot := Clipboard_Store.Older (Desktop_Clipboard.History, below);
         exit when slot = 0 or else count = Clipboard_Menu.Row_Count'Last;
         if Desktop_Trust_Domains.Clipboard_Permitted
           (Desktop_Clipboard.Slot_Domain (slot), Desktop_Trust_Domains.Active_Seat_Root)
         then
            count := count + 1;
            rows (count) := slot;
         end if;
         below := Clipboard_Store.Info (Desktop_Clipboard.History, slot).Name;
      end loop;
      Clipboard_Menu.Reload (clipboardMenu, rows, count);
   end reloadClipboardMenu;

   procedure drawClipboardMenu is
      use type Clipboard_Store.Slot_Count, Clipboard_Store.Sensitivity,
        Clipboard_Store.Entry_Phase, Clipboard_Store.Payload_Length;
      package CS renames Clipboard_Store;
      r : constant Rect := clipboardMenuRect;

      --  Printable ASCII only; line breaks and tabs show as spaces.
      function previewText (slot : CS.Slot_Index) return String is
         length : constant CS.Payload_Length := CS.Preview_Length
           (Desktop_Clipboard.History, slot, CLIP_PREVIEW_CHARS);
         text : String (1 .. Natural (length));
         b : Unsigned_8;
      begin
         for i in text'Range loop
            b := CS.Preview_Byte (Desktop_Clipboard.History, slot,
                                  CS.Payload_Index (i));
            text (i) := (if b in 32 .. 126 then Character'Val (b) else ' ');
         end loop;
         return text;
      end previewText;

      function typeName (slot : CS.Slot_Index) return String is
         meta : constant CS.Metadata := CS.Info (Desktop_Clipboard.History, slot);
         text : String (1 .. Natural'Min (Natural (meta.Shape.Type_Length), 32));
      begin
         for i in text'Range loop
            text (i) := Character'Val
              (CS.Byte (Desktop_Clipboard.History, slot, CS.Payload_Index (i)));
         end loop;
         return text;
      end typeName;
   begin
      if not clipboardMenuOpen or else isEmpty (r) then
         return;
      end if;
      drawDappledShadow (r.x, r.y, r.w, r.h);
      fillRect (r.x, r.y, r.w, r.h, C_PANEL);
      strokeRect (r.x, r.y, r.w, r.h, C_EDGE, C_SHADOW);
      fillRect (r.x, r.y, 4, r.h, C_ACCENT);
      drawIcon (Desktop_Icons.Clipboard, r.x + 12, r.y + 7, C_PANEL);
      drawUIText (r.x + 44, r.y + 11, "Clipboard", C_TEXT, C_PANEL);
      if clipboardMenu.Count = 0 then
         drawUIText (r.x + 44, r.y + CLIP_HEADER_H + 14,
                     "Nothing copied yet. Ctrl+C copies, Ctrl+V pastes.",
                     C_MUTED, C_PANEL);
      end if;
      for offset in 0 .. Clipboard_Menu.Visible_Rows - 1 loop
         declare
            row : constant Natural := Natural (clipboardMenu.First) + offset;
         begin
            exit when row > Natural (clipboardMenu.Count);
            declare
               slot : constant CS.Slot_Index :=
                 clipboardMenu.Slots (Clipboard_Menu.Row_Index (row));
               meta : constant CS.Metadata :=
                 CS.Info (Desktop_Clipboard.History, slot);
               item : constant Rect := clipboardRowRect (offset);
               selected : constant Boolean :=
                 Natural (clipboardMenu.Selected) = row;
               bg : constant Unsigned_32 := (if selected then C_ACCENT else C_PANEL);
               fg : constant Unsigned_32 := (if selected then C_WHITE else C_TEXT);
               dim : constant Unsigned_32 := (if selected then C_WHITE else C_MUTED);
               secret : constant Boolean := meta.Kind = CS.Sensitive;
               typed : constant Boolean := meta.Shape.CCL_Length > 0;
               hint : constant String :=
                 (if row <= 9 then Natural'Image (row) else "");
            begin
               if selected then
                  fillRect (item.x, item.y, item.w, item.h, bg);
               end if;
               declare
                  slotDom : constant Domain_Identities.Domain_Identity :=
                    Desktop_Clipboard.Slot_Domain (slot);
                  domBar  : constant Unsigned_32 :=
                    Desktop_Trust_Domains.Accent_Color (slotDom);
                  domTag  : constant String :=
                    "[" & Desktop_Trust_Domains.Label_Text (slotDom) & "] ";
               begin
                  --  4 px left domain-identity bar on every clipboard entry row.
                  fillRect (item.x, item.y + 2, 4, item.h - 4, domBar);
                  drawIcon ((if secret then Desktop_Icons.Clip_Mask
                             elsif typed then Desktop_Icons.Clip_Value
                             else Desktop_Icons.Clip_Text),
                            item.x + 10, item.y + 10, bg);
                  --  A secret never shows content, length or type: the mask
                  --  and its state are all the manager knows how to say.
                  drawUIText (item.x + 44, item.y + 5,
                              (if secret then "Secret" else previewText (slot)),
                              fg, bg);
                  drawUIText
                    (item.x + 44, item.y + 23,
                     domTag & clipboardSourceName (meta.Source) & " - " &
                     (if secret then
                        (case meta.Phase is
                           when CS.Available => "paste once (same domain only)",
                           when CS.Consumed => "pasted, wiped",
                           when CS.Expired => "expired, wiped",
                           when CS.Vacant => "")
                      elsif typed then "CCL " & typeName (slot)
                      else "text," & meta.Shape.Text_Length'Image & " bytes"),
                     dim, bg);
               end;
               if meta.Pinned then
                  drawIcon (Desktop_Icons.Clip_Pin, item.x + item.w - 52,
                            item.y + 10, bg);
               end if;
               if hint'Length > 0 then
                  drawUIText (item.x + item.w - 22, item.y + 14, hint, dim, bg);
               end if;
            end;
         end;
      end loop;
      drawUIText (r.x + 14, r.y + r.h - CLIP_FOOTER_H + 6,
                  "Enter paste  1-9 quick  P pin  Del delete  Shift+Del clear",
                  C_MUTED, C_PANEL);
   end drawClipboardMenu;

   --  Deskbar state changes. Each adds what it changes to damage.
   procedure damagePanel (damage : in out Rect) is
   begin
      panelDirty := True;
      damage := unionRect (damage, unionRect (panelShown, panelRect));
   end damagePanel;

   procedure closeDeskbarPanel (damage : in out Rect) is
   begin
      if deskbarPanelOpen then
         damagePanel (damage);
         damage := unionRect (damage, statusRect);
         deskbarPanelOpen := False;
         --  A passphrase being typed goes with the panel, wiped.
         if wifiJoin.Current = DNM.Entering_Passphrase then
            DNM.Cancel (wifiJoin);
         end if;
         SP.Wipe_Passphrase;
         --  A toast still due shows again.
         damage := unionRect (damage, toastRect);
      end if;
   end closeDeskbarPanel;

   procedure closeGroupList (damage : in out Rect) is
   begin
      if groupListOpen then
         damage := unionRect (damage, groupListRect);
         groupListOpen := False;
         groupListRow := 0;
      end if;
   end closeGroupList;

   procedure releaseHeldSurfaceKeys;
   procedure setFocusSurface (newFocus : Unsigned_64; emitToOld : Boolean := True);

   procedure openDeskbarPanel (damage : in out Rect) is
      oldTray : constant Rect := rightTrayRect;
   begin
      releaseHeldSurfaceKeys;
      closeGroupList (damage);
      if launchMenuOpen then
         damage := unionRect (damage, inflateRect (unionRect (launchButtonRect, launchMenuArea), 4));
         launchMenuOpen := False;
      end if;
      --  The panel shows the toasted notice too: the toast is done.
      damage := unionRect (damage, toastRect);
      DN.Hide_Toast (notifications);
      deskbarPanelOpen := True;
      panelDirty := True;
      panelPlaceLogged := False;
      SP.Opened;
      --  An open list asks for the newest scan at once.
      scanDueMs := 0;
      --  And the power sources are read again (query on read, PWR-004).
      Desktop_Power_Refresh.Read_Now (requestSequence);
      --  Opening the panel shows every notification: none is unread now.
      DN.Mark_Read (notifications);
      damage := unionRect (damage, unionRect (oldTray, rightTrayRect));
      damagePanel (damage);
   end openDeskbarPanel;

   procedure toggleDeskbarPanel (damage : in out Rect) is
   begin
      if deskbarPanelOpen then
         closeDeskbarPanel (damage);
      else
         openDeskbarPanel (damage);
      end if;
   end toggleDeskbarPanel;

   procedure toggleGroupList (Key : TG.Group_Key; damage : in out Rect) is
   begin
      if groupListOpen and then groupListKey = Key then
         closeGroupList (damage);
         return;
      end if;
      closeGroupList (damage);
      closeDeskbarPanel (damage);
      releaseHeldSurfaceKeys;
      groupListOpen := True;
      groupListKey := Key;
      groupListRow := 1;
      damage := unionRect (damage, groupListRect);
   end toggleGroupList;

   --  The Deskbar (Desktop_Deskbar_Style): flat bar, its top rule, Apps,
   --  the task buttons and the status button.
   procedure drawDeskbar is
      barY : constant Natural := taskbarY;
      C    : constant DBS.Palette := deskbarColors;
   begin
      --  Only damage is repainted: skip the task-button layout when the
      --  pass (its clip, or a native output pass's damage) misses the bar.
      if not passSees (taskbarRect) then
         return;
      end if;
      fillRect (primaryBounds.x, barY, primaryBounds.w, TASKBAR_H, C.Bar);
      fillRect (primaryBounds.x, barY, primaryBounds.w, DBS.Bar_Edge, C.Bar_Edge);
      drawAppsButton;
      drawTaskButtons;
      drawStatusButton;
   end drawDeskbar;

   procedure drawDesktopShell is
      Timed : constant Boolean := Desktop_Timing_Policy.Enabled and then nativeOutputPass;
      Started : Unsigned_64 := (if Timed then timingNow else 0);
   begin
      if fbWidth = 0 or else fbHeight = 0 then
         return;
      end if;

      if Desktop_Trust_Domains.Is_Locked then
         drawSeatGreeter;
         return;
      end if;

      --  First shell renderer: deliberately Win95-simple. The compositor owns
      --  pixels for now; the shell owns policy and talks through the protocol.
      --  Shared client buffers can replace this drawing path later without
      --  changing the surface/session shape.
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Backdrop);
      drawWallpaper (Cull_Windows => True);
      Desktop_Path_Timing.Leave (backdropPixels);
      if Timed then noteTiming (Shell_Wallpaper, Started); Started := timingNow; end if;

      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            not store.Surfaces (i).minimized and then
            store.Surfaces (i).id /= compositionExcludedSurface and then
            (store.Surfaces (i).flags and SURFACE_FLAG_WINDOW) /= 0 and then
            Desktop_Trust_Domains.Surface_Visible (store.Surfaces (i).ownerDomain)
         then
            Desktop_Path_Timing.Enter (Desktop_Path_Timing.Chrome);
            drawWindow (store.Surfaces (i));
            Desktop_Path_Timing.Leave;
         end if;
      end loop;
      if Timed then noteTiming (Shell_Windows, Started); Started := timingNow; end if;

      --  The Deskbar is the top layer under popups, menus and tooltips.
      Desktop_Path_Timing.Enter (Desktop_Path_Timing.Deskbar);
      drawDeskbar;
      drawLaunchMenu;
      drawGroupList;
      drawDeskbarPanel;
      panelShown := (if deskbarPanelOpen then panelRect else (others => 0));
      drawClipboardMenu;
      drawShutdownDialog;
      drawAgentConsentCard;
      drawOSSealPairModal;
      drawAuthorityModal;
      drawToast;
      drawTooltip;
      drawSuperHints;
      Desktop_Path_Timing.Leave;
      if Timed then noteTiming (Shell_Overlays, Started); end if;
   end drawDesktopShell;

   procedure drawCurrentScene is
      shellVisible : Boolean := False;
   begin
      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            (store.Surfaces (i).flags and SURFACE_FLAG_SHELL) /= 0
         then
            shellVisible := True;
         end if;
      end loop;

      -- A quiescent source-over failure can leave partial text in this
      -- clip. Reconstruct it from scene state before any cursor/presentation.
      -- The backend disables itself on that failure, so the second pass uses
      -- the software fallback and cannot request another text retry.
      for Pass in Compositor_Text.Attempt loop
         textSceneRetry := False;
         if shellVisible then
            drawDesktopShell;
         else
            Desktop_Path_Timing.Enter (Desktop_Path_Timing.Backdrop);
            drawWallpaper;
            Desktop_Path_Timing.Leave (backdropPixels);
         end if;
         drawDragOutline;
         case Compositor_Text.Finish (Pass, textSceneRetry) is
            when Compositor_Text.Complete => exit;
            when Compositor_Text.Replay => null;
            when Compositor_Text.Restart => exitCompositor (1);
         end case;
      end loop;
   end drawCurrentScene;

   --  Below the bootstrap text (CAP-001 NUC diagnostics): what Desktop does
   --  next and since when, the latest Warning-or-worse log records
   --  (device-memory denials, intel-gpu startup failures) and the kernel's
   --  physical map, as gathered just before this frame (Desktop_Bootstrap_Logs).
   procedure drawBootstrapDiagnostics is
      package Notes renames Desktop_Bootstrap_Notes;
      Fg     : constant Unsigned_32 := 16#00FFFFFF#;
      Dim    : constant Unsigned_32 := 16#00B0C4D8#;
      Warn   : constant Unsigned_32 := 16#00FFD060#;
      Bg     : constant Unsigned_32 := 16#00203648#;
      Left   : constant := 24;
      First_Row : constant := 140;
      Row_Height : constant := CuBit.UI_Metrics.Row_Height;
      Section_Gap : constant := 10;
      Kept   : constant Notes.Notes := Desktop_Bootstrap_Logs.Current;
      Y      : Natural := First_Row;
      procedure Row (Text : String; Color : Unsigned_32) is
      begin
         if Y + Row_Height <= fbHeight then
            drawUIText (Left, Y, Text, Color, Bg);
         end if;
         Y := Y + Row_Height;
      end Row;
   begin
      Row ("Stage: " & bootstrapStage.all & "  (t=" &
           Unsigned_64'Image (Desktop_Startup_Clock.Elapsed_Ms) & " ms since Desktop started)", Fg);
      Row ("Waiting on: " & bootstrapWaiting.all, Fg);
      if rendererWorkerActive then
         declare
            Now : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds;
            Running : constant Unsigned_64 :=
              (if Now >= rendererStartedMs then Now - rendererStartedMs else 0);
         begin
            Row ("Renderer startup step " &
                 Desktop_Breadcrumbs.Name (Desktop_Startup_Progress.Current) & " for" &
                 Unsigned_64'Image (Running) & " ms; software at" &
                 Unsigned_64'Image (Unsigned_64'(Renderer_Startup_Budget_Ms)) &
                 " ms if not done", Fg);
         end;
      end if;
      Row ("Frame" & Unsigned_64'Image (bootstrapFrames) & "; redrawn every" &
           Unsigned_64'Image (Unsigned_64'(Bootstrap_Tick_Ms)) &
           " ms while startup runs (t= frozen: Desktop or Display stopped)", Dim);
      if Kept.Driver.Length > 0 then
         Row ("intel-gpu latest: " & Notes.Text_Of (Kept.Driver), Fg);
      else
         Row ("intel-gpu latest: no line in the log yet", Dim);
      end if;
      Row ("Logs as of t=" & Unsigned_64'Image (Desktop_Bootstrap_Logs.Gathered_At_Ms) &
           " ms; kernel device-memory denials:" &
           Unsigned_64'Image (Desktop_Bootstrap_Logs.Kernel_Denials) &
           (if Unsigned_64 (Kept.Highest_Denial) >= Desktop_Bootstrap_Logs.Kernel_Denials
            then " (all in the log)"
            else " (" & Natural'Image (Kept.Highest_Denial) & " reached the log)"), Fg);
      --  Processes the kernel killed for a fault (count read directly; the
      --  lines come through logstore), shown apart from other warnings.
      Row ("Kernel process kills:" & Unsigned_64'Image (Desktop_Bootstrap_Logs.Kernel_Kills) &
           (if Unsigned_64 (Kept.Highest_Kill) >= Desktop_Bootstrap_Logs.Kernel_Kills
            then " (all in the log)"
            else " (" & Natural'Image (Kept.Highest_Kill) & " reached the log)"),
           (if Desktop_Bootstrap_Logs.Kernel_Kills = 0 then Fg else Warn));
      for I in 1 .. Kept.Kills_Used loop
         Row (Notes.Text_Of (Kept.Kills (I)), Warn);
      end loop;
      Y := Y + Section_Gap;
      if Kept.Recent_Used = 0 then
         Row ("Recent warnings: none (or logstore unavailable)", Dim);
      else
         Row ("Recent warnings (latest" & Natural'Image (Kept.Recent_Used) & " of" &
              Natural'Image (Kept.Shown_Total) & "):", Fg);
         for I in 1 .. Kept.Recent_Used loop
            Row (Notes.Text_Of (Kept.Recent (I)), Warn);
         end loop;
      end if;
      if Kept.Map_Used > 0 then
         Y := Y + Section_Gap;
         for I in 1 .. Kept.Map_Used loop
            Row (Notes.Text_Of (Kept.Map (I)), Dim);
         end loop;
      end if;
   end drawBootstrapDiagnostics;

   procedure renderOutputBanded (Output : Output_Index; Area : Rect) is
      Band_Height : constant := 256;
      Y           : Natural := Area.y;
      Bottom      : constant Natural := Area.y + Area.h;
   begin
      if Area.h <= Band_Height or else repaintChecking
        or else not Desktop_Pointer_Plane.Hardware
        or else dragMode /= DRAG_NONE or else lastButtons /= 0
      then
         renderOutput (Output, Area);
         return;
      end if;
      while Y < Bottom loop
         declare
            H : constant Natural := Natural'Min (Band_Height, Bottom - Y);
         begin
            renderOutput (Output, (Area.x, Y, Area.w, H));
            Y := Y + H;
            if Y < Bottom then
               previewHardwareCursor;
            end if;
         end;
      end loop;
   end renderOutputBanded;

   procedure renderOutput (Output : Output_Index; Area : Rect; With_Cursor : Boolean := True) is
      Saved_Clip : constant Rect := clipRect;
      Saved_Backdrop : constant Unsigned_64 := backdropPixels;
      Saved_Enabled : constant Boolean := clipEnabled;
      Saved_Excluded : constant Unsigned_64 := compositionExcludedSurface;
      Started : constant Unsigned_64 := timingNow;
      Start_Ms : constant Unsigned_64 := nowMs;
      Pixels : constant Unsigned_64 := Unsigned_64 (Area.w) * Unsigned_64 (Area.h);
   begin
      if isEmpty (Area) then return; end if;
      backdropPixels := Unsigned_64 (Area.w) * Unsigned_64 (Area.h);
      activeOutput := Output;
      outputDamage := (DG.Pixel_Edge (Area.x), DG.Pixel_Edge (Area.y),
        DG.Pixel_Edge (Area.x + Area.w), DG.Pixel_Edge (Area.y + Area.h));
      nativeOutputPass := True;
      clipEnabled := False;
      compositionExcludedSurface := 0;
      if Bootstrap_CPU then
         fillRect (0, 0, fbWidth, fbHeight, 16#00203648#, False);
         drawUIText (24, 32, "CuBit Desktop reached", 16#00FFFFFF#, 16#00203648#);
         drawUIText (24, 68, "Preparing renderer startup", 16#00FFFFFF#, 16#00203648#);
         drawUIText (24, 104, "If this remains visible, photograph this screen.", 16#00FFFFFF#, 16#00203648#);
         drawBootstrapDiagnostics;
      else
         --  The full-repaint oracle's private redraw is not a frame: it is
         --  left out of the per-path attribution.
         if not repaintChecking then
            Desktop_Path_Timing.Begin_Frame;
         end if;
         drawCurrentScene;
         if With_Cursor then
            Desktop_Path_Timing.Enter (Desktop_Path_Timing.Cursor);
            drawCursorOverlay;
            declare
               C : constant Rect := cursorRect;
            begin
               Desktop_Path_Timing.Leave
                 (if Desktop_Pointer_Plane.Composed_Hardware then 0
                  else clippedPixels (C.x, C.y, C.w, C.h));
            end;
         end if;
         if not repaintChecking then
            Desktop_Path_Timing.End_Frame (Pixels);
            if Desktop_Timing_Policy.Enabled then
               DM.Record_Paths (Desktop_Path_Timing.Last_Frame, CuBit.Monotonic.Microseconds);
            end if;
         end if;
      end if;
      nativeOutputPass := False;
      clipRect := Saved_Clip; clipEnabled := Saved_Enabled;
      compositionExcludedSurface := Saved_Excluded;
      backdropPixels := Saved_Backdrop;
      statsScenePixels := Unsigned_64'Min (statsScenePixels, Unsigned_64'Last - Pixels) + Pixels;
      declare Finished : constant Unsigned_64 := nowMs; begin
         if Start_Ms /= Unsigned_64'Last and then Finished /= Unsigned_64'Last and then Finished >= Start_Ms then
            statsDrawMs := statsDrawMs + (Finished - Start_Ms);
         end if;
      end;
      noteTiming (Scene_Draw, Started);
   end renderOutput;

   ---------------------------------------------------------------------------
   --  Full-repaint oracle (timing builds; LAT-002 regression check). While
   --  nothing is pending, at most every Repaint_Check_Period_Ms after a new
   --  frame, each output's newest presented frame (composed damage-only,
   --  with culling and occlusion) is compared with the whole scene drawn
   --  again into a private image. Every difference is a damage-tracking or
   --  culling bug: "COMPOSITOR-REPAINT-CHECK: ... mismatched_px=N" (the
   --  headless desktop-display and display-latency tests fail on N > 0).
   ---------------------------------------------------------------------------
   Repaint_Check_Period_Ms : constant := 2_000;
   type Pixel_Words is array (Natural range <>) of Unsigned_32;
   type Pixel_Words_Access is access Pixel_Words;
   repaintScratch : Pixel_Words_Access := null;
   repaintCheckDueMs : Unsigned_64 := 0;
   repaintCheckedOps : Unsigned_64 := 0;
   repaintChecks, repaintMismatches : Unsigned_64 := 0;
   --  The oracle's redraw goes in bands of this many rows; between bands it
   --  yields to any waiting work.
   Repaint_Check_Band_Rows : constant := 64;
   repaintYields : Unsigned_64 := 0;
   function oracleShouldYield return Boolean;

   procedure checkFullRepaint is
      Now : constant Unsigned_64 := nowMs;
   begin
      if not Desktop_Timing_Policy.Enabled then
         return;
      end if;
      if not nativeScene or else Bootstrap_CPU or else
        Desktop_Compositor.Full_Output or else not backBufferReady or else
        framePending or else cursorPresentPending or else renderingPending or else
        outputDrainRequested or else outputReopenPending or else shutdownRequested or else
        Now = Unsigned_64'Last or else Now < repaintCheckDueMs or else
        framesSubmittedTotal = repaintCheckedOps
      then
         return;
      end if;
      repaintCheckDueMs := Now + Repaint_Check_Period_Ms;
      repaintCheckedOps := framesSubmittedTotal;
      for Output in Output_Index loop
         declare
            P : Output_Presentation renames presentations (Output);
            Slot : constant BP.Slot := lastPresented (Output);
            Width : constant Natural := Natural (P.Geometry.Width);
            Height : constant Natural := Natural (P.Geometry.Height);
            Row_Words : constant Natural := P.Pitch / 4;
         begin
            if P.Enabled and then Slot in BP.Live_Slot and then
              Slot /= BP.Writer (P.Pool).Buffer and then
              P.Targets (Slot).Address /= System.Null_Address and then
              Compositor_Damage.Count (P.Damage) = 0 and then
              Width > 0 and then Height > 0 and then Row_Words >= Width
            then
               if repaintScratch = null or else repaintScratch'Length < Row_Words * Height then
                  repaintScratch := new Pixel_Words (0 .. Row_Words * Height - 1);
               end if;
               declare
                  Saved : constant System.Address := P.Buffer;
                  Presented : Pixel_Words (0 .. Row_Words * Height - 1)
                    with Import, Address => P.Targets (Slot).Address;
                  Mismatched : Unsigned_64 := 0;
                  First_X, First_Y : Natural := 0;
                  Yielded : Boolean := False;
                  Drawn_From : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
                  Drawn_Us : Unsigned_64;
               begin
                  repaintChecking := True;
                  P.Buffer := repaintScratch.all'Address;
                  --  In bands, yielding to any work that arrives (a key, a
                  --  window's request): the oracle is the timing build's own
                  --  check and must not stand between input and its frame.
                  --  A check that yields is dropped and tried again later.
                  declare
                     Row : Natural := 0;
                     Rows : Natural;
                     C : constant Rect := cursorRect;
                  begin
                     while Row < Height loop
                        if oracleShouldYield then
                           Yielded := True;
                           exit;
                        end if;
                        Rows := Natural'Min (Repaint_Check_Band_Rows, Height - Row);
                        renderOutput (Output, (0, Row, Width, Rows), With_Cursor => False);
                        Row := Row + Rows;
                     end loop;
                     if not Yielded and then not isEmpty (C) then
                        renderOutput (Output, C);
                     end if;
                  end;
                  P.Buffer := Saved;
                  repaintChecking := False;
                  if Yielded then
                     repaintYields := repaintYields + 1;
                     repaintCheckDueMs := Now;
                     repaintCheckedOps := 0;
                     return;
                  end if;
                  --  A warm, naive (no culling) full-output CPU repaint.
                  Drawn_Us := CuBit.Monotonic.Microseconds - Drawn_From;
                  for Y in 0 .. Height - 1 loop
                     for X in 0 .. Width - 1 loop
                        if Presented (Y * Row_Words + X) /= repaintScratch (Y * Row_Words + X) then
                           if Mismatched = 0 then First_X := X; First_Y := Y; end if;
                           Mismatched := Mismatched + 1;
                        end if;
                     end loop;
                  end loop;
                  repaintChecks := repaintChecks + 1;
                  if Mismatched > 0 then repaintMismatches := repaintMismatches + 1; end if;
                  CuBit.Messages.debugPrint
                    ("COMPOSITOR-REPAINT-CHECK: output=" & Decimal (Unsigned_64 (Output)) &
                     " check=" & Decimal (repaintChecks) & " mismatched_px=" & Decimal (Mismatched) &
                     " full_px=" & Decimal (Unsigned_64 (Width) * Unsigned_64 (Height)) &
                     " full_us=" & Decimal (Drawn_Us) & " yielded=" & Decimal (repaintYields) &
                     (if Mismatched = 0 then ""
                      else " first=" & Decimal (Unsigned_64 (First_X)) & "," & Decimal (Unsigned_64 (First_Y))) & LF);
               end;
            end if;
         end;
      end loop;
   end checkFullRepaint;

   procedure repairDirectWriter is
      P : Output_Presentation renames presentations (primaryOutput);
      Areas : Compositor_Damage.State;
      C : constant Rect := cursorRect;
      Upcoming : constant Rect := clampRect (frameDamage);
      Guaranteed_Draw : constant Boolean := framePending and then
        not dragPresentedValid and then not dragPreviewValid;
      Started : constant Unsigned_64 := timingNow;
   begin
      if not BP.Writable (P.Pool, BP.Writer (P.Pool)) then exitCompositor (1); end if;
      backBufferAddr := P.Buffer;
      -- Repairing the reused target also removes its old cursor, but Display
      -- updates only submitted damage. Preserve the previous overlay footprint
      -- before drawCursorOverlay replaces it, even when its saved underlay
      -- belongs to the previously submitted slot and is no longer writable.
      addOutputDamage (P.Damage, cursorSaveRect);
      if not isEmpty (cursorSaveRect) then
         RP.Invalidate (P.Repaint,
           (cursorSaveRect.x, cursorSaveRect.y,
            cursorSaveRect.x + cursorSaveRect.w,
            cursorSaveRect.y + cursorSaveRect.h));
      end if;
      cursorSaveValid := False;
      RP.Take (P.Repaint, BP.Writer (P.Pool).Buffer, Areas);
      -- Retained slots may contain a prior cursor. Always repaint the current
      -- cursor footprint before saving its clean underlay and blending once.
      addOutputDamage (Areas, C);
      --  A lent target is the scanout buffer: its repair goes to the screen.
      if P.Lent then
         for I in 1 .. Compositor_Damage.Count (Areas) loop
            Compositor_Damage.Add (P.Damage, Compositor_Damage.Item (Areas, I));
         end loop;
      end if;
      repairingTarget := True;
      drawingBackBuffer := True;
      for I in 1 .. Compositor_Damage.Count (Areas) loop
         -- flushFrame follows without input dispatch or submission between.
         -- It redraws Upcoming completely except in the excluded drag paths.
         -- Keep the current cursor footprint clean before saving its underlay.
         for Region of RP.Before_Draw
           (Compositor_Damage.Item (Areas, I),
            (Upcoming.x, Upcoming.y, Upcoming.x + Upcoming.w, Upcoming.y + Upcoming.h),
            (C.x, C.y, C.x + C.w, C.y + C.h), Guaranteed_Draw)
         loop
            clipRect := damageRectangle (Region);
            if not isEmpty (clipRect) then
               declare Pixels : constant Unsigned_64 := Unsigned_64 (clipRect.w) * Unsigned_64 (clipRect.h);
               begin
                  statsRepairPixels := Unsigned_64'Min (statsRepairPixels, Unsigned_64'Last - Pixels) + Pixels;
               end;
               clipEnabled := True;
               drawCurrentScene;
            end if;
         end loop;
      end loop;
      clipEnabled := False;
      drawCursorOverlay;
      drawingBackBuffer := False;
      repairingTarget := False;
      noteTiming (Scene_Draw, Started);
   end repairDirectWriter;

   procedure redraw is
   begin
      if fbBpp /= 32 then
         return;
      end if;

      if nativeScene then
         restoreCursorOverlay;
         drawCursorOverlay;
         flushBackBufferRect ((0, 0, fbWidth, fbHeight));
         return;
      end if;
      restoreCursorOverlay;
      clipEnabled := False;
      drawingBackBuffer := backBufferReady;

      drawCurrentScene;
      drawCursorOverlay;

      if drawingBackBuffer then
         drawingBackBuffer := False;
         flushBackBufferRect ((x => 0, y => 0, w => fbWidth, h => fbHeight));
      end if;
   end redraw;

   procedure redrawRect (dirty : Rect) is
      r : constant Rect := clampRect (dirty);
   begin
      if fbBpp /= 32 or else isEmpty (r) then
         return;
      end if;

      if nativeScene then
         restoreCursorOverlay;
         drawCursorOverlay;
         flushBackBufferRect (r);
         return;
      end if;
      if tryFastClientRedraw (r) then
         return;
      end if;

      restoreCursorOverlay;
      clipRect := r;
      clipEnabled := True;
      drawingBackBuffer := backBufferReady;

      drawCurrentScene;
      drawCursorOverlay;

      if drawingBackBuffer then
         drawingBackBuffer := False;
         flushBackBufferRect (r);
      end if;

      clipEnabled := False;
   end redrawRect;

   function findSurface (id : Unsigned_64) return Integer;

   procedure prepareMoveBase (surfaceId : Unsigned_64) is
      savedBuffer : constant System.Address := backBufferAddr;
      savedClipEnabled : constant Boolean := clipEnabled;
      savedClip : constant Rect := clipRect;
      savedDrawing : constant Boolean := drawingBackBuffer;
      savedExcluded : constant Unsigned_64 := compositionExcludedSurface;
   begin
      dragBaseReady := False;
      if nativeScene then return; end if;
      if dragBaseBufferAddr = System.Null_Address or else
        backBufferAddr = System.Null_Address or else surfaceId = 0
      then
         return;
      end if;

      --  Build the stable scene underneath the moving top-level surface once
      --  at drag start. Subsequent pointer reports restore pixels from this
      --  retained layer and draw only the moving window; they never traverse
      --  and repaint the complete desktop scene.
      restoreCursorOverlay;
      backBufferAddr := dragBaseBufferAddr;
      drawingBackBuffer := True;
      clipEnabled := False;
      compositionExcludedSurface := surfaceId;
      drawCurrentScene;

      backBufferAddr := savedBuffer;
      drawingBackBuffer := savedDrawing;
      clipEnabled := savedClipEnabled;
      clipRect := savedClip;
      compositionExcludedSurface := savedExcluded;
      dragBaseReady := True;
      if not dragCacheAnnounced then
         debugPrint ("desktop: retained move path active" & LF);
         dragCacheAnnounced := True;
      end if;
   end prepareMoveBase;

   procedure redrawCachedMove
     (dirty : Rect;
      pixelCount : out Unsigned_64;
      handled : out Boolean)
   is
      idx : constant Integer := findSurface (dragSurfaceId);
      r : Rect := dirty;
      ignore : System.Address;
   begin
      pixelCount := 0;
      handled := False;
      if dragMode /= DRAG_MOVE or else not dragBaseReady or else
        dragBaseBufferAddr = System.Null_Address or else idx < 0
      then
         return;
      end if;

      if dragPresentedValid then
         r := unionRect (r, windowVisualRect (dragPresentedRect));
      end if;
      r := clampRect
        (unionRect (r, windowVisualRect (dragPreviewRect)));
      if isEmpty (r) then
         handled := True;
         return;
      end if;

      restoreCursorOverlay;
      for row in r.y .. r.y + r.h - 1 loop
         ignore := memcpy
           (backBufferAddr + Storage_Offset (row * fbPitch + r.x * 4),
            dragBaseBufferAddr +
              Storage_Offset (row * fbPitch + r.x * 4),
            Storage_Count (r.w * 4));
      end loop;

      clipRect := r;
      clipEnabled := True;
      drawingBackBuffer := backBufferReady;
      textSceneRetry := False;
      drawWindow (store.Surfaces (SurfaceIndex (idx)));
      --  The Deskbar stays above the moving window; the retained layer can
      --  also outlive a minute boundary or media-key press. Composite the
      --  current Deskbar over it, within this damage clip.
      drawDeskbar;
      drawGroupList;
      drawDeskbarPanel;
      drawClipboardMenu;
      drawToast;
      drawTooltip;
      drawSuperHints;
      if textSceneRetry then drawCurrentScene; end if;
      clipEnabled := False;
      drawCursorOverlay;
      drawingBackBuffer := False;
      flushBackBufferRect (r);

      pixelCount := Unsigned_64 (r.w) * Unsigned_64 (r.h);
      handled := True;
   end redrawCachedMove;

   procedure redrawDragFrame
      (dirty : Rect;
       pixelCount : out Unsigned_64)
   is
      MAX_RECTS : constant Positive := 12;
      OUTLINE_THICKNESS : constant Positive := 4;
      subtype Damage_Index is Positive range 1 .. MAX_RECTS;
      type Damage_Array is array (Damage_Index) of Rect;
      regions : Damage_Array;
      count : Natural range 0 .. MAX_RECTS := 0;
      cachedHandled : Boolean;

      procedure Add (candidate : Rect) is
         r : constant Rect := clampRect (candidate);
      begin
         if isEmpty (r) then
            return;
         end if;

         --  One ordinary damage rectangle plus four old and four new outline
         --  strips fit by construction.  Retaining separate strips avoids
         --  turning a hollow wireframe into a window-sized bounding repaint.
         if count < MAX_RECTS then
            count := count + 1;
            regions (Damage_Index (count)) := r;
         else
            regions (Damage_Index'First) :=
              unionRect (regions (Damage_Index'First), r);
         end if;
      end Add;

      procedure Add_Outline (bounds : Rect) is
         r : constant Rect := clampRect (bounds);
         edgeW : Natural;
         edgeH : Natural;
      begin
         if isEmpty (r) then
            return;
         end if;
         edgeW := Natural'Min (OUTLINE_THICKNESS, r.w);
         edgeH := Natural'Min (OUTLINE_THICKNESS, r.h);
         Add ((x => r.x, y => r.y, w => r.w, h => edgeH));
         Add ((x => r.x, y => r.y + r.h - edgeH,
               w => r.w, h => edgeH));
         Add ((x => r.x, y => r.y, w => edgeW, h => r.h));
         Add ((x => r.x + r.w - edgeW, y => r.y,
               w => edgeW, h => r.h));
      end Add_Outline;

      procedure Present_Regions is
      begin
         for i in Damage_Index'First .. Damage_Index (count) loop
            flushBackBufferRect (regions (i));
         end loop;
      end Present_Regions;
   begin
      redrawCachedMove (dirty, pixelCount, cachedHandled);
      if cachedHandled then
         return;
      end if;

      pixelCount := 0;
      if dragMode = DRAG_MOVE and then dragPresentedValid and then
        dragPresentedRect /= dragPreviewRect
      then
         --  A complete moved window plus the pixels exposed at its old
         --  position cover essentially the union of the old and new bounds.
         --  Render that union once: multiple clipped scene traversals save no
         --  memory traffic here and can expose partially updated geometry.
         Add
           (unionRect
              (dirty,
               unionRect
                 (windowVisualRect (dragPresentedRect),
                  windowVisualRect (dragPreviewRect))));
      else
         Add (dirty);
         if dragMode /= DRAG_MOVE and then dragPresentedValid then
            Add_Outline (dragPresentedRect);
         end if;
         if dragPreviewValid then
            Add_Outline (dragPreviewRect);
         end if;
      end if;

      if fbBpp /= 32 or else count = 0 then
         return;
      end if;

      if nativeScene then
         restoreCursorOverlay;
         drawCursorOverlay;
         Present_Regions;
         for I in 1 .. count loop
            pixelCount := pixelCount + Unsigned_64 (regions (I).w) * Unsigned_64 (regions (I).h);
         end loop;
         return;
      end if;
      restoreCursorOverlay;
      drawingBackBuffer := backBufferReady;
      for i in Damage_Index'First .. Damage_Index (count) loop
         clipRect := regions (i);
         clipEnabled := True;
         drawCurrentScene;
         pixelCount := pixelCount +
           Unsigned_64 (regions (i).w) * Unsigned_64 (regions (i).h);
      end loop;
      clipEnabled := False;
      drawCursorOverlay;

      if drawingBackBuffer then
         drawingBackBuffer := False;
         --  A region is one display transaction and one vblank decision, so
         --  scanout cannot expose each strip as a separate compositor frame.
         Present_Regions;
      end if;
   end redrawDragFrame;

   procedure scheduleRedraw is
   begin
      framePending := True;
      Compositor_Damage.Clear (frameRegions);
      addRegion (frameRegions, (0, 0, fbWidth, fbHeight));
   end scheduleRedraw;

   procedure scheduleRedrawRect (dirty : Rect) is
      r : constant Rect := clampRect (dirty);
   begin
      if isEmpty (r) then
         return;
      end if;

      if not framePending then
         Compositor_Damage.Clear (frameRegions);
         framePending := True;
      end if;
      addRegion (frameRegions, r);
   end scheduleRedrawRect;

   --  Post N to the notification centre: the status button's count, the
   --  toast, and the open panel change.
   procedure postNotification (N : DN.Notification) is
      oldTray : constant Rect := rightTrayRect;
      id : DN.Serial;
   begin
      DN.Post (notifications, N, nowMs, id);
      if id = DN.No_Notification then
         return;
      end if;
      if deskbarPanelOpen then
         DN.Mark_Read (notifications);
         panelDirty := True;
         scheduleRedrawRect (unionRect (panelShown, panelRect));
      end if;
      debugPrint ("desktop: notification posted id=" & Decimal (Unsigned_64 (id)) &
                  " source=" & DN.Name_Of (N) & " urgency=" &
                  (case N.Level is
                     when DN.Low => "low", when DN.Normal => "normal", when DN.Critical => "critical") & LF);
      scheduleRedrawRect (unionRect (oldTray, rightTrayRect));
      scheduleRedrawRect (toastRect);
   end postNotification;

   --  The wall-clock minute, when the clock service has given one.
   function wallNow return DN.Wall_Time is
     (if clockDateKnown
      then (Known => True, Minute => DN.Minute_Of_Day (clockDate.Hour * 60 + clockDate.Minute))
      else (Known => False));

   procedure postLaunchNotice
     (Notice : Desktop_Launch_Notice.Notice; Process : Process_ID)
   is
      package LN renames Desktop_Launch_Notice;
      Icon : Desktop_Icons.Icon_ID := Desktop_Icons.Start;
      Accent : DN.Accent_Color := (Declared => False);
   begin
      Desktop_Logs.Warn ("desktop: launch failed: " & LN.Title (Notice) & ". " & LN.Detail (Notice));
      --  The notice names the app by its menu label: its icon and colour.
      for I in 1 .. launchMenu.Count loop
         if Desktop_Launch.Label_Of (launchMenu.Entries (I)) = LN.Name_Of (Notice) then
            Icon := launchMenu.Entries (I).Icon;
            if launchMenu.Entries (I).Color.Declared then
               Accent := (Declared => True, Value => launchMenu.Entries (I).Color.Value);
            end if;
            exit;
         end if;
      end loop;
      postNotification
        (DN.Make (Kind => DN.Application, Process => To_Word (Process), Name => LN.Name_Of (Notice),
                  Level => DN.Normal, Icon => Icon, Accent => Accent, Now_Ms => nowMs,
                  At_Wall => wallNow, Title => LN.Title (Notice), Detail => LN.Detail (Notice)));
   end postLaunchNotice;

   --  Why Desktop could not give a window: the surface table is at the
   --  protocol's bound, the heap cannot grow it, the surface names ran out,
   --  or there is no display to show it on.
   type Window_Refusal is (Table_Full, Out_Of_Memory, Names_Exhausted, Display_Not_Ready);

   --  The process whose last window request was refused: told once, not on
   --  every retry, until it gets a window.
   windowRefusedOwner : Process_ID := No_Process;

   --  A refused window never fails silently: "Files could not open a
   --  window", with the reason, in the notification centre (the app's
   --  launcher icon and colour when it has an entry).
   procedure noteWindowRefused (Owner : Process_ID; Kind : App_Kind; Why : Window_Refusal) is
      Index : constant Natural := launchEntryOf (Owner, Kind);
      Accent : DN.Accent_Color := (Declared => False);
      Icon : Desktop_Icons.Icon_ID := Desktop_Icons.Start;
      Name : constant String :=
        (if Index in 1 .. launchMenu.Count then Desktop_Launch.Label_Of (launchMenu.Entries (Index))
         elsif Owner = No_Process then "Desktop"
         else "Process" & Decimal (To_Word (Owner)));
      Detail : constant String :=
        (case Why is
            when Table_Full =>
              "Desktop already shows the most windows it can (" & Decimal (MAX_SURFACES) & ").",
            when Out_Of_Memory => "Desktop has no memory for another window. Close some windows and try again.",
            when Names_Exhausted => "Desktop has run out of window names. Restart the session.",
            when Display_Not_Ready => "There is no display ready to show it on.");
   begin
      if Owner /= No_Process and then Owner = windowRefusedOwner then
         return;
      end if;
      windowRefusedOwner := Owner;
      Desktop_Logs.Warn ("desktop: window refused: " & Name & ". " & Detail);
      if Index in 1 .. launchMenu.Count then
         Icon := launchMenu.Entries (Index).Icon;
         if launchMenu.Entries (Index).Color.Declared then
            Accent := (Declared => True, Value => launchMenu.Entries (Index).Color.Value);
         end if;
      end if;
      postNotification
        (DN.Make (Kind => (if Owner = No_Process then DN.Service else DN.Application),
                  Process => To_Word (Owner), Name => Name,
                  Level => DN.Normal, Icon => Icon, Accent => Accent, Now_Ms => nowMs,
                  At_Wall => wallNow, Title => Name & " could not open a window", Detail => Detail));
   end noteWindowRefused;

   --  A new client window's size and place (Desktop_Window_Placement): a
   --  share of the primary work area or the request, cascaded by slot.
   procedure cascadePlace
     (Slot : Natural; Sizing : DP.Window_Sizing; W, H : in out Natural; X, Y : out Natural) is
      Work : constant Rect := windowWorkArea (primaryBounds);
      Bound : constant := Desktop_Window_Placement.Maximum_Extent;
      Spot : constant Desktop_Window_Placement.Placement :=
        Desktop_Window_Placement.Place
          (Work_Width => Natural'Min (Work.w, Bound), Work_Height => Natural'Min (Work.h, Bound),
           Requested_Width => Natural'Min (W, Bound), Requested_Height => Natural'Min (H, Bound),
           Minimum_Width => MIN_WIN_W, Minimum_Height => MIN_WIN_H, Slot => Slot,
           Policy => (case Sizing is
                         when DP.Desktop_Sized => Desktop_Window_Placement.At_Least_Share,
                         when DP.Preferred_Size => Desktop_Window_Placement.As_Requested));
   begin
      X := Spot.X;
      Y := Spot.Y;
      W := Spot.Width;
      H := Spot.Height;
   end cascadePlace;


   --  Every way a move or resize ends (release, cancel, resynchronization,
   --  surface destruction) goes through here. The outline or window that the
   --  last frame showed, and any newer preview, is scene damage: forgetting
   --  the drag state first would leave that outline on screen for good.
   procedure endDrag is
   begin
      if dragPresentedValid then
         scheduleRedrawRect (windowVisualRect (dragPresentedRect));
      end if;
      if dragPreviewValid then
         scheduleRedrawRect (windowVisualRect (dragPreviewRect));
      end if;
      dragPreviewValid := False;
      dragPresentedValid := False;
      dragBaseReady := False;
      dragMode := DRAG_NONE;
      dragSurfaceId := 0;
   end endDrag;

   procedure clearInputForTarget (target : Unsigned_64);

   procedure reapDeadClientSurfaces (damage : in out Rect);
   --  Whether Owner has a surface ring open (Desktop_Surface_Rings).
   function clientHoldsRing (Owner : Process_ID) return Boolean;


   lastRightTray : Rect := (others => 0);

   function taskbarChanges return Rect is
      W : constant TG.Windows := taskWindows;
      M : constant TG.Model := taskModel (W);
      spans : constant DBL.Span_List := spansOf (W, M);
      now : Task_Looks (store.Tasks'Range);
      trayNow : constant Rect := rightTrayRect;
      changed : Rect := (others => 0);
   begin
      for G in 1 .. M.Count loop
         declare
            P : constant TG.Group_Index := TG.Position (W, M, G);
         begin
            now (Natural (P) - 1) := (Box => placeRect (spans, P), Key => M.Groups (G).Key,
                        First => store.Surfaces (SurfaceIndex (M.Groups (G).First)).id,
                        Members => M.Groups (G).Members, Active => M.Groups (G).Active,
                        Minimized => M.Groups (G).Minimized);
         end;
      end loop;
      for P in now'Range loop
         if now (P) /= store.Tasks (P) then
            changed := unionRect (changed, unionRect (now (P).Box, store.Tasks (P).Box));
         end if;
      end loop;
      store.Tasks := now;
      if trayNow /= lastRightTray then
         changed := unionRect (changed, unionRect (lastRightTray, trayNow));
         lastRightTray := trayNow;
      end if;
      return changed;
   end taskbarChanges;

   procedure flushFrame is
      regions : Compositor_Damage.State := frameRegions;
      dead : Rect := (others => 0);
      damage : Rect;
      Latency_Draw_Started : Unsigned_64;
      t0 : Unsigned_64;
      t1 : Unsigned_64;
      Draw_Started : Unsigned_64;
      full : Boolean;
      damagePixels : Unsigned_64 := 0;
   begin
      if shutdownRequested or else outputDrainRequested or else outputReopenPending or else not framePending then
         return;
      end if;
      framePending := False;
      Compositor_Damage.Clear (frameRegions);

      reapDeadClientSurfaces (dead);
      addRegion (regions, dead);
      addRegion (regions, taskbarChanges);
      damage := (if Compositor_Damage.Count (regions) = 0 then (others => 0)
                 else rectOf (Compositor_Damage.Bounds (regions)));
      full :=
         damage.x = 0 and then damage.y = 0 and then
         damage.w = fbWidth and then damage.h = fbHeight and then
         Compositor_Damage.Count (regions) = 1;

      Draw_Started := timingNow;
      Latency_Draw_Started := CuBit.Monotonic.Microseconds;
      t0 := CuBit.Published_Clock.Milliseconds;
      if full then
         redraw;
         damagePixels := Unsigned_64 (damage.w) * Unsigned_64 (damage.h);
      elsif dragPresentedValid or else dragPreviewValid then
         redrawDragFrame (damage, damagePixels);
      else
         --  Each box on its own: never their envelope (LAT-002).
         for I in 1 .. Compositor_Damage.Count (regions) loop
            declare
               r : constant Rect := rectOf (Compositor_Damage.Item (regions, I));
            begin
               redrawRect (r);
               damagePixels := damagePixels + Unsigned_64 (r.w) * Unsigned_64 (r.h);
            end;
         end loop;
      end if;
      dragPresentedValid :=
        (dragMode = DRAG_MOVE and then dragSurfaceId /= 0) or else
        dragPreviewValid;
      if dragPresentedValid then
         dragPresentedRect := dragPreviewRect;
      end if;
      noteCursorPresented;
      t1 := CuBit.Published_Clock.Milliseconds;
      Compositor_Latency.Drew (latencyLedger, Latency_Draw_Started, CuBit.Monotonic.Microseconds);

      noteTiming (Scene_Draw, Draw_Started);
      statsFrames := statsFrames + 1;
      if full then
         statsFullFrames := statsFullFrames + 1;
      end if;
      statsDamagePixels := statsDamagePixels + damagePixels;
      if t0 /= Unsigned_64'Last and then t1 /= Unsigned_64'Last and then
         t1 >= t0
      then
         statsDrawMs := statsDrawMs + (t1 - t0);
      end if;
   end flushFrame;

   function findSurface (id : Unsigned_64) return Integer is
   begin
      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then store.Surfaces (i).id = id then
            return Integer (i);
         end if;
      end loop;

      return -1;
   end findSurface;

   function anySurfaceUsed return Boolean is
   begin
      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used then
            return True;
         end if;
      end loop;

      return False;
   end anySurfaceUsed;

   function shellSurfaceVisible return Boolean is
   begin
      if internalShellSurface /= 0 then
         return True;
      end if;

      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            (store.Surfaces (i).flags and SURFACE_FLAG_SHELL) /= 0
         then
            return True;
         end if;
      end loop;

      return False;
   end shellSurfaceVisible;

   procedure queueConfigure (surfaceId, w, h : Unsigned_64);
   procedure restoreSurface (idx : SurfaceIndex; damage : in out Rect);

   procedure focusTopmostVisibleWindow (damage : in out Rect) is
      Eligible : Focus_Policy.Candidates (store.Surfaces'Range);
      Chosen : Focus_Policy.Selection;
   begin
      if Desktop_Trust_Domains.Is_Locked then
         setFocusSurface (0);
         return;
      end if;
      for I in store.Surfaces'Range loop
         Eligible (I) := store.Surfaces (I).used and then not store.Surfaces (I).minimized
           and then (store.Surfaces (I).flags and SURFACE_FLAG_WINDOW) /= 0
           and then Desktop_Trust_Domains.Surface_Visible (store.Surfaces (I).ownerDomain);
      end loop;
      Chosen := Focus_Policy.Topmost (Eligible);
      if Chosen.Found then
         setFocusSurface (store.Surfaces (Chosen.Slot).id);
         damage := unionRect (damage, inflateRect (surfaceRect (store.Surfaces (Chosen.Slot)), 4));
         damage := unionRect (damage, inflateRect (taskButtonRect (Chosen.Slot), 4));
      else
         setFocusSurface (0);
      end if;
   end focusTopmostVisibleWindow;

   procedure raiseSurface (idx : SurfaceIndex) is
      moved : constant Surface := store.Surfaces (idx);
      last  : SurfaceIndex := idx;
   begin
      if (store.Surfaces (idx).flags and SURFACE_FLAG_WINDOW) = 0 then
         return;
      end if;
      if idx = store.Surfaces'Last then
         return;
      end if;

      for i in idx + 1 .. store.Surfaces'Last loop
         if store.Surfaces (i).used and then
            (store.Surfaces (i).flags and SURFACE_FLAG_WINDOW) /= 0
         then
            store.Surfaces (last) := store.Surfaces (i);
            last := i;
         end if;
      end loop;

      store.Surfaces (last) := moved;
   end raiseSurface;

   procedure damagePreviousFocus (New_Focus : Unsigned_64; Damage : in out Rect) is
      Previous : constant Integer := findSurface (focusSurface);
   begin
      if focusSurface = New_Focus or else Previous < 0 then return; end if;
      declare
         S : Surface renames store.Surfaces (SurfaceIndex (Previous));
      begin
         if S.minimized then return; end if;
         -- Focus changes both titlebars, even when the windows do not overlap.
         -- Include the complete title and frame, not just the clicked region.
         Damage := unionRect (Damage, inflateRect
           ((S.x, S.y, S.w, Natural'Min (S.h, CLIENT_INSET_TOP)), 4));
         Damage := unionRect
           (Damage, inflateRect (taskButtonRect (SurfaceIndex (Previous)), 4));
      end;
   end damagePreviousFocus;

   procedure focusAndRaiseSurface
      (idx    : SurfaceIndex;
       damage : in out Rect)
   is
      oldBounds : constant Rect := surfaceRect (store.Surfaces (idx));
      oldTask   : constant Rect := taskButtonRect (idx);
      id        : constant Unsigned_64 := store.Surfaces (idx).id;
      raisedIdx : Integer;
      Already_Top : Boolean := True;
   begin
      if idx < store.Surfaces'Last then
         for I in idx + 1 .. store.Surfaces'Last loop
            if store.Surfaces (I).used and then
              (store.Surfaces (I).flags and SURFACE_FLAG_WINDOW) /= 0
            then Already_Top := False; exit; end if;
         end loop;
      end if;
      -- A press on the already-focused top window changes no visible state.
      -- Do not put a whole-window repaint between physical click edges.
      if focusSurface = id and then Already_Top then return; end if;
      damagePreviousFocus (id, damage);
      setFocusSurface (id);
      raiseSurface (idx);
      raisedIdx := findSurface (id);

      damage := unionRect (damage, inflateRect (oldBounds, 4));
      damage := unionRect (damage, inflateRect (oldTask, 4));

      if raisedIdx >= 0 then
         damage := unionRect
           (damage,
            inflateRect (surfaceRect (store.Surfaces (SurfaceIndex (raisedIdx))), 4));
         damage := unionRect
           (damage,
            inflateRect (taskButtonRect (SurfaceIndex (raisedIdx)), 4));
      end if;
   end focusAndRaiseSurface;

   procedure cycleFocus (damage : in out Rect) is
      current : constant Integer := findSurface (focusSurface);
      base    : Natural := 0;
      probe   : Natural;
      chosen  : Integer := -1;
   begin
      if current >= 0 then
         base := Natural (current) + 1;
      end if;

      for step in store.Surfaces'Range loop
         probe := (base + step) mod store.Surfaces'Length;
         if store.Surfaces (SurfaceIndex (probe)).used and then
            (store.Surfaces (SurfaceIndex (probe)).flags and
             SURFACE_FLAG_WINDOW) /= 0
         then
            chosen := Integer (probe);
            exit;
         end if;
      end loop;

      if chosen >= 0 then
         if store.Surfaces (SurfaceIndex (chosen)).minimized then
            restoreSurface (SurfaceIndex (chosen), damage);
         end if;
         focusAndRaiseSurface (SurfaceIndex (chosen), damage);
      end if;
   end cycleFocus;

   procedure minimizeSurface (idx : SurfaceIndex; damage : in out Rect) is
      oldBounds : constant Rect := surfaceRect (store.Surfaces (idx));
      button    : constant Rect := taskButtonRect (idx);
   begin
      store.Surfaces (idx).minimized := True;
      store.Surfaces (idx).dirty := True;

      if focusSurface = store.Surfaces (idx).id then
         setFocusSurface (0);
      end if;

      damage := unionRect (damage, inflateRect (oldBounds, 4));
      damage := unionRect (damage, inflateRect (button, 4));

      if focusSurface = 0 then
         focusTopmostVisibleWindow (damage);
      end if;
   end minimizeSurface;

   procedure restoreSurface (idx : SurfaceIndex; damage : in out Rect) is
      bounds : Rect;
      button : constant Rect := taskButtonRect (idx);
   begin
      store.Surfaces (idx).minimized := False;
      store.Surfaces (idx).dirty := True;
      damagePreviousFocus (store.Surfaces (idx).id, damage);
      setFocusSurface (store.Surfaces (idx).id);
      bounds := surfaceRect (store.Surfaces (idx));

      damage := unionRect (damage, inflateRect (bounds, 4));
      damage := unionRect (damage, inflateRect (button, 4));
   end restoreSurface;

   procedure toggleMaximizeSurface
      (idx    : SurfaceIndex;
       damage : in out Rect)
   is
      oldBounds : constant Rect := surfaceRect (store.Surfaces (idx));
      newBounds : Rect;
      workArea  : constant Rect := windowWorkArea (oldBounds);
      nextW     : Natural;
      nextH     : Natural;
   begin
      if not hasWindowFlag (store.Surfaces (idx), WINDOW_FLAG_MAXIMIZABLE) or else
         hasWindowFlag (store.Surfaces (idx), WINDOW_FLAG_FIXED_SIZE)
      then
         return;
      end if;

      if store.Surfaces (idx).maximized then
         store.Surfaces (idx).x := store.Surfaces (idx).restoreX;
         store.Surfaces (idx).y := store.Surfaces (idx).restoreY;
         store.Surfaces (idx).w := store.Surfaces (idx).restoreW;
         store.Surfaces (idx).h := store.Surfaces (idx).restoreH;
         store.Surfaces (idx).maximized := False;
      else
         store.Surfaces (idx).restoreX := store.Surfaces (idx).x;
         store.Surfaces (idx).restoreY := store.Surfaces (idx).y;
         store.Surfaces (idx).restoreW := store.Surfaces (idx).w;
         store.Surfaces (idx).restoreH := store.Surfaces (idx).h;
         nextW := workArea.w;
         nextH := workArea.h;
         clampSurfaceSize (store.Surfaces (idx), nextW, nextH);
         store.Surfaces (idx).x := workArea.x;
         store.Surfaces (idx).y := workArea.y;
         store.Surfaces (idx).w := nextW;
         store.Surfaces (idx).h := nextH;
         store.Surfaces (idx).maximized := True;
      end if;

      store.Surfaces (idx).minimized := False;
      store.Surfaces (idx).dirty := True;
      store.Surfaces (idx).serial := store.Surfaces (idx).serial + 1;
      damagePreviousFocus (store.Surfaces (idx).id, damage);
      setFocusSurface (store.Surfaces (idx).id);
      newBounds := surfaceRect (store.Surfaces (idx));

      if store.Surfaces (idx).owner /= No_Process then
         queueConfigure (store.Surfaces (idx).id,
                         Unsigned_64 (newBounds.w),
                         Unsigned_64 (newBounds.h));
      end if;

      damage := unionRect
        (damage, inflateRect (unionRect (oldBounds, newBounds), 4));
      damage := unionRect
        (damage, inflateRect (taskbarRect, 2));
   end toggleMaximizeSurface;

   function memLive (Mem : MO.Memory) return Boolean is
      use type MO.ABI.Outcome;
      H_Desc, C_Desc : MO.Description;
   begin
      if not MO.Valid (Mem) then return False; end if;
      if MO.Describe (Mem, MO.ABI.Handle_View, H_Desc) /= MO.ABI.Done then return False; end if;
      if (H_Desc.Flags and MO.ABI.Describe_Current) = 0 then return False; end if;
      if MO.Describe (Mem, MO.ABI.Counts_View, C_Desc) /= MO.ABI.Done then return False; end if;
      return (C_Desc.Value and (2 ** MO.ABI.Half_Bits - 1)) > 1;
   end memLive;

   procedure discardOffered (Owner : Process_ID) is
      package HIPC renames CuBit.Handles.IPC;
      Rec : constant HIPC.Received_Handles := HIPC.Take_Offered (Owner, 4);
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_C);
   begin
      for K in 1 .. Rec.Count loop
         Ignore_C := HIPC.Close (HIPC.Carried_At (Rec, K));
      end loop;
   end discardOffered;

   procedure releaseSurfaceBuffer (S : in out Surface);

   -- Actual mappings outlive surface records. Reserve bounded metadata
   -- before entering the kernel; never lose a loan because a window closes.
   procedure acquireSourceLoan
     (Owner : Process_ID; Bytes : Unsigned_64;
      Address : out System.Address; Loan : out Source_Loans.Ticket;
      Result : out DP.Status_Code;
      Replace_Surface : Integer := -1)
   is
      package HIPC renames CuBit.Handles.IPC;
      use type MO.ABI.Outcome;
      Rec : constant HIPC.Received_Handles := HIPC.Take_Offered (Owner, 1);
      Buf_Mem : MO.Memory := MO.No_Memory;
      Need_Pages, Got_Pages : Unsigned_64;
      Map_Res : MO.ABI.Outcome;
      Ignore_B : Boolean;
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_B, Ignore_C);
   begin
      Address := System.Null_Address;
      Loan := Source_Loans.No_Ticket;
      if Rec.Count = 0 then
         Result := DP.Denied;
         return;
      end if;
      declare
         AM : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (HIPC.Carried_At (Rec, 1));
      begin
         if not AM.OK then
            Ignore_C := HIPC.Close (HIPC.Carried_At (Rec, 1));
            Result := DP.Denied;
            return;
         end if;
         Buf_Mem := AM.Value;
      end;
      Need_Pages := (if Bytes = 0 then 1 else (Bytes + 4095) / 4096);
      Got_Pages := MO.Page_Count_Of (Buf_Mem);
      if Got_Pages < Need_Pages then
         Ignore_B := MO.Close (Buf_Mem);
         Result := DP.Denied;
         return;
      end if;
      Source_Loans.Reserve (loans.Policy, Loan);
      if Loan = Source_Loans.No_Ticket then
         Ignore_B := MO.Close (Buf_Mem);
         Result := DP.Resources_Exhausted;
         return;
      end if;
      Map_Res := MO.Map (Buf_Mem, Writable => False, Address => Address);
      if Map_Res = MO.ABI.Already_Mapped and then Replace_Surface >= 0
        and then store.Surfaces (SurfaceIndex (Replace_Surface)).bufferAttached
      then
         releaseSurfaceBuffer (store.Surfaces (SurfaceIndex (Replace_Surface)));
         Map_Res := MO.Map (Buf_Mem, Writable => False, Address => Address);
      end if;
      if Map_Res /= MO.ABI.Done or else System."=" (Address, System.Null_Address) then
         Ignore_B := MO.Close (Buf_Mem);
         Source_Loans.Cancel (loans.Policy, Loan);
         Loan := Source_Loans.No_Ticket;
         Address := System.Null_Address;
         Result := DP.Denied;
         return;
      end if;
      loans.Loans (Source_Loans.Index (Loan)) := (Buf_Mem, Address);
      Source_Loans.Activate (loans.Policy, Loan);
      Result := DP.Success;
   end acquireSourceLoan;

   procedure pumpSourceLoan (Loan : Source_Loans.Ticket) is
      Renderer : Desktop_Compositor.Source_Release;
   begin
      if Source_Loans.Current (loans.Policy, Loan) = Source_Loans.Renderer_Pending then
         Desktop_Compositor.Forget_Source
           (loans.Loans (Source_Loans.Index (Loan)).Address, Renderer);
         Source_Loans.Observe_Renderer
           (loans.Policy, Loan,
            (case Renderer is
               when Desktop_Compositor.Source_Retired => Source_Loans.Retired,
               when Desktop_Compositor.Source_Busy => Source_Loans.Busy,
               when Desktop_Compositor.Source_Unsafe => Source_Loans.Uncertain));
      end if;
      if Source_Loans.Current (loans.Policy, Loan) = Source_Loans.Grant_Pending then
         CuBit.Memory_Loans.Close_Mapped (loans.Loans (Source_Loans.Index (Loan)).Mem);
         Source_Loans.Observe_Grant (loans.Policy, Loan, True);
         loans.Loans (Source_Loans.Index (Loan)) := (others => <>);
      end if;
      if Source_Loans.Current (loans.Policy, Loan) = Source_Loans.Quarantined then
         debugPrint ("desktop: source retirement uncertain; restart required" & LF);
         exitCompositor (1);
      end if;
   end pumpSourceLoan;

   procedure retireSourceLoan (Loan : Source_Loans.Ticket) is
   begin
      if Source_Loans.Current (loans.Policy, Loan) in
        Source_Loans.Attached | Source_Loans.Renderer_Pending | Source_Loans.Grant_Pending
      then
         Source_Loans.Retire (loans.Policy, Loan);
         pumpSourceLoan (Loan);
      end if;
   end retireSourceLoan;

   procedure pumpSourceRetirements is
   begin
      for I in 1 .. loans.Capacity loop
         pumpSourceLoan (Source_Loans.At_Slot (loans.Policy, I));
      end loop;
   end pumpSourceRetirements;

   function sourceRetirementPending return Boolean is
   begin
      for I in 1 .. loans.Capacity loop
         if Source_Loans.Current (loans.Policy, Source_Loans.At_Slot (loans.Policy, I)) in
           Source_Loans.Renderer_Pending | Source_Loans.Grant_Pending
         then return True; end if;
      end loop;
      return False;
   end sourceRetirementPending;

   procedure retirePublicationBuffer
     (S : in out Surface; I : Surface_Policy.Slot)
   is
      Epoch : constant Surface_Policy.Generation := S.publicationPolicy.Buffers (I).Epoch;
      Ticket : constant Natural := S.publicationPolicy.Buffers (I).Ticket;
   begin
      if S.publicationPolicy.Buffers (I).Status /= Surface_Policy.Retiring then
         return;
      end if;
      --  Park the mapping (no system call) once the renderer has let go of
      --  it, while the surface is open and a parking entry is free.
      if S.ringFrames and then S.publicationBuffers (I).Acquired and then not S.publicationPolicy.Closing and then
        Source_Loans.Current (loans.Policy, S.publicationBuffers (I).Loan) = Source_Loans.Attached
      then
         for P of S.parkedLoans loop
            if not P.Used then
               declare
                  Renderer : Desktop_Compositor.Source_Release;
               begin
                  Desktop_Compositor.Forget_Source (S.publicationBuffers (I).Address, Renderer);
                  case Renderer is
                     when Desktop_Compositor.Source_Busy =>
                        return;   --  still read; asked again next turn
                     when Desktop_Compositor.Source_Retired =>
                        P := (Used => True, Loan => S.publicationBuffers (I).Loan,
                              Buffer_Id => S.publicationBuffers (I).Buffer_Id,
                              Address => S.publicationBuffers (I).Address,
                              Bytes => DP.Byte_Length (S.publicationBuffers (I).Configuration.Layout));
                        Surface_Policy.Retire (S.publicationPolicy, I, Ticket, True);
                        S.publicationBuffers (I).Acquired := False;
                        S.publicationBuffers (I).Loan := Source_Loans.No_Ticket;
                        S.publicationBuffers (I).Address := System.Null_Address;
                        S.publicationBuffers (I).Retired :=
                          (DP.Success, Publication.Identity (Epoch), Publication.Identity (Ticket));
                        return;
                     when Desktop_Compositor.Source_Unsafe =>
                        null;   --  the full retirement path decides
                  end case;
               end;
               exit;
            end if;
         end loop;
      end if;
      if S.publicationBuffers (I).Acquired then
         retireSourceLoan (S.publicationBuffers (I).Loan);
         if Source_Loans.Current (loans.Policy, S.publicationBuffers (I).Loan) /=
           Source_Loans.Released
         then return; end if;
      end if;
      Surface_Policy.Retire (S.publicationPolicy, I, Ticket, True);
      S.publicationBuffers (I).Acquired := False;
      S.publicationBuffers (I).Loan := Source_Loans.No_Ticket;
      S.publicationBuffers (I).Address := System.Null_Address;
      S.publicationBuffers (I).Retired :=
        (DP.Success, Publication.Identity (Epoch), Publication.Identity (Ticket));
   end retirePublicationBuffer;

   --  Return a window's parked mappings.
   procedure returnParkedLoans (S : in out Surface; All_Of_Them : Boolean; Buffer_Id : Unsigned_64 := 0) is
   begin
      for P of S.parkedLoans loop
         if P.Used and then (All_Of_Them or else P.Buffer_Id = Buffer_Id) then
            retireSourceLoan (P.Loan);
            P := (others => <>);
         end if;
      end loop;
   end returnParkedLoans;

   -- New pixels behind S (any buffer/attachment change or client present).
   -- Rows are source rows changed since the previous version; the renderer
   -- copies only those into its persistent image of this surface.
   procedure noteContentChange
     (S : in out Surface; Rows : Compositor_Source_Content.Row_Band)
   is
      use type Compositor_Source_Content.Content_Version;
   begin
      if S.contentVersion < Compositor_Source_Content.Content_Version'Last then
         S.contentVersion := S.contentVersion + 1;
      else
         -- Versions never wrap; 2**64 changes of one surface cannot occur.
         return;
      end if;
      Desktop_Compositor.Note_Source_Change (Compositor_Source_Content.Source_Key (S.id), Rows);
   end noteContentChange;

   function bufferRows (Height : Natural) return Compositor_Source_Content.Row_Band is
     (Compositor_Source_Content.Whole
        (Natural'Min (Height, Compositor_Source_Content.Maximum_Rows)));

   -- The surface record is about to be destroyed: its persistent renderer
   -- image is released once no frame reads it.
   procedure retireSurfaceSource (S : Surface) is
   begin
      if S.id /= 0 then
         Desktop_Compositor.Retire_Source (Compositor_Source_Content.Source_Key (S.id));
      end if;
   end retireSurfaceSource;

   procedure releaseSurfaceBuffer (S : in out Surface) is
   begin
      if S.publicationMode then
         Surface_Policy.Close (S.publicationPolicy);
         for I in Surface_Policy.Slot loop
            retirePublicationBuffer (S, I);
         end loop;
         returnParkedLoans (S, True);
      elsif S.bufferAttached then
         retireSourceLoan (S.bufferLoan);
      end if;
      -- Only visible aliases are cleared. The global table owns every pending
      -- acquisition even when this entire Surface record is destroyed/reused.
      S.bufferAttached := False;
      S.bufferLoan := Source_Loans.No_Ticket;
      S.bufferAddr := System.Null_Address;
      S.bufferW := 0; S.bufferH := 0; S.bufferPitch := 0; S.bufferFormat := 0;
      S.bufferLogicalW := 0; S.bufferLogicalH := 0;
   end releaseSurfaceBuffer;

   procedure requestClose (target : Unsigned_64);

   --  Why Desktop ended a client's surface; each end is logged with it
   --  (UI-039: the console's surface vanished on the laptop with no word).
   type Surface_End_Reason is
     (User_Closed,        --  the close button of a window that does not close itself
      Client_Destroyed,   --  the client's Destroy_Surface
      Client_Said_Bye,    --  the client's Bye (all its surfaces)
      Client_Ended);      --  its process ended (reaped)
   procedure noteSurfaceEnded (S : Surface; Reason : Surface_End_Reason) is
   begin
      debugPrint ("desktop: surface" & Decimal (S.id) &
        (if S.titleLen > 0 then " (" & surfaceRawTitle (S) & ")" else "") & " ended: " &
        (case Reason is
           when User_Closed => "closed by the user",
           when Client_Destroyed => "the client destroyed it",
           when Client_Said_Bye => "the client said bye",
           when Client_Ended => "its process ended") & LF);
   end noteSurfaceEnded;

   procedure closeSurface (idx : SurfaceIndex; damage : in out Rect) is
      oldBounds : constant Rect := surfaceRect (store.Surfaces (idx));
      oldId     : constant Unsigned_64 := store.Surfaces (idx).id;
      oldOwner  : constant Process_ID := store.Surfaces (idx).owner;
      button    : constant Rect := taskButtonRect (idx);
      ignore    : Unsigned_64;
   begin
      if oldOwner /= No_Process and then
        (store.Surfaces (idx).windowFlags and DP.Window_Feature'Enum_Rep (DP.Graceful_Close)) /= 0
      then
         -- The client owns the decision and closes only this surface through
         -- Destroy_Surface. Keep its buffer and siblings alive until then.
         requestClose (oldId);
         return;
      end if;
      -- Internal windows close immediately; non-opted-in clients retain their
      -- existing process-termination behavior.
      if pointerSurfaceId = oldId then
         pointerSurfaceId := 0;
      end if;
      if dragSurfaceId = oldId then
         endDrag;
      end if;
      clearInputForTarget (oldId);

      noteSurfaceEnded (store.Surfaces (idx), User_Closed);
      releaseSurfaceBuffer (store.Surfaces (idx));
      retireSurfaceSource (store.Surfaces (idx));
      store.Surfaces (idx) := (others => <>);

      if focusSurface = oldId then
         setFocusSurface (0, emitToOld => False);
      end if;

      damage := unionRect (damage, inflateRect (oldBounds, 4));
      damage := unionRect (damage, inflateRect (button, 4));

      if focusSurface = 0 then
         focusTopmostVisibleWindow (damage);
      end if;

      --  Desktop holds no process authority over its clients: closing a
      --  window does not stop its owner (the kernel refused the old kill
      --  too). Stopping the owner belongs to its launcher (procmgr).
      null;
   end closeSurface;

   procedure reapDeadClientSurfacesWithList
     (Listed_Count : Unsigned_64;
      damage       : in out Rect)
   is
      oldBounds : Rect;
      oldTask   : Rect;
      changed   : Boolean := False;
   begin
      if Listed_Count = 0 then
         return;
      end if;
      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            store.Surfaces (i).owner /= No_Process and then
            not listed (store.Surfaces (i).owner, Listed_Count)
         then
            -- The acquisition keeps mappings alive across owner exit. Reaping
            -- releases it; processAlive is no longer the memory-safety fence.
            oldBounds := surfaceRect (store.Surfaces (i));
            oldTask := taskButtonRect (i);
            if pointerSurfaceId = store.Surfaces (i).id then
               pointerSurfaceId := 0;
            end if;
            if dragSurfaceId = store.Surfaces (i).id then
               endDrag;
            end if;
            clearInputForTarget (store.Surfaces (i).id);
            if focusSurface = store.Surfaces (i).id then
               setFocusSurface (0, emitToOld => False);
            end if;
            noteSurfaceEnded (store.Surfaces (i), Client_Ended);
            if store.Surfaces (i).bufferAttached or else store.Surfaces (i).publicationMode then
               releaseSurfaceBuffer (store.Surfaces (i));
               debugPrint ("desktop: dead client buffer retirement requested" & LF);
            end if;
            retireSurfaceSource (store.Surfaces (i));
            store.Surfaces (i) := (others => <>);
            damage := unionRect (damage, inflateRect (oldBounds, 4));
            damage := unionRect (damage, inflateRect (oldTask, 4));
            changed := True;
         end if;
      end loop;

      if changed then
         if focusSurface = 0 then
            focusTopmostVisibleWindow (damage);
         end if;
         damage := unionRect
           (damage, inflateRect (taskbarRect, 2));
      end if;
   end reapDeadClientSurfacesWithList;

   procedure reapDeadClientSurfaces (damage : in out Rect) is
      Listed_Count : Unsigned_64;
   begin
      --  Check dead client owners whenever noticed or periodically via the
      --  reap timer: CAP_MEMORY surface rings do not emit Grant_Revoked on exit.
      if not clientEndNoticed and then
        (for all S of store.Surfaces =>
           not S.used or else S.owner = No_Process)
      then
         return;
      end if;
      clientEndNoticed := False;
      if (for all S of store.Surfaces => not S.used or else S.owner = No_Process) then
         return;
      end if;
      if Desktop_Procmgr_Worker.Ready then
         Desktop_Procmgr_Worker.Request_List;
         return;
      end if;
      listProcesses (Listed_Count);
      cachedPsCount := Listed_Count;
      reapDeadClientSurfacesWithList (Listed_Count, damage);
   end reapDeadClientSurfaces;

   procedure createInternalSurface
      (flags : Unsigned_64;
       x, y  : Natural;
       w, h  : Natural;
       appKind : App_Kind;
       id    : out Unsigned_64);

   function currentPowerSourceText return String is
   begin
      if powerHave and then Desktop_Power_Text.Shown (powerSummary) then
         return Desktop_Power_Text.Tooltip (powerSummary);
      end if;
      return "AC / no battery reported";
   end currentPowerSourceText;

   procedure refreshCPUPower (Sync_Pending : Boolean := False) is
      Info : Desktop_Settings.Power_Info;
   begin
      Desktop_CPU_Power.Query (currentPowerSourceText, Info);
      cpuPowerInfo := Info;
      Desktop_Settings.Set_Power (settingsView, Info, Sync_Pending => Sync_Pending);
   end refreshCPUPower;

   procedure openInternalApp (appKind : App_Kind; damage : in out Rect) is
      existing : Integer := -1;
      id       : Unsigned_64 := 0;
      winX     : Natural := 96;
      winY     : Natural := 72;
      winW     : Natural := 420;
      winH     : Natural := 240;
      Work_Area : constant Rect := windowWorkArea (primaryBounds);
   begin
      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            store.Surfaces (i).owner = No_Process and then
            store.Surfaces (i).appKind = appKind
         then
            existing := Integer (i);
            exit;
         end if;
      end loop;

      if existing >= 0 then
         restoreSurface (SurfaceIndex (existing), damage);
         existing := findSurface (store.Surfaces (SurfaceIndex (existing)).id);
         if existing >= 0 then
            focusAndRaiseSurface (SurfaceIndex (existing), damage);
         end if;
         return;
      end if;

      case appKind is
         when APP_SETTINGS =>
            declare
               Zone : Time_Zones.Time_Zone;
               Known : Boolean;
            begin
               Desktop_Time_Zone_Setting.Load (Zone, Known);
               if not Known then
                  debugPrint ("desktop: clock.time-zone is not in the bundled database; Settings shows UTC" & LF);
               end if;
               Desktop_Settings.Open (settingsView, appearance, desktopLayout,
                 desktopLayout.Items (Natural (primaryOutput) + 1).Display, displayScale.Auto, Zone);
               Desktop_Settings.Set_Monitor (settingsView, monitorInfo);
               Desktop_Settings.Set_Input (settingsView, inputPrefs);
               refreshCPUPower (Sync_Pending => True);
               Desktop_Trust_Domains.Refresh (nowMonotonic, Force => True);
               settingsView.OS_Seal_Paired := Desktop_Trust_Domains.OS_Verify_Paired;
               settingsView.HWKey_Status :=
                 Desktop_Settings.Line_Of
                   (Desktop_Trust_Domains.HWKey_Status_Text, Desktop_Trust_Domains.HWKey_Detected);
               Desktop_Snapshots.Refresh (settingsView);
               Desktop_Snapshots.Refresh_Builder_Key (settingsView);
               --  UI-033: the window opens at the size its pages prefer
               --  and keeps at least the size they need (frame included).
               Desktop_Settings.Measure (settingsView, settingsMinimum, settingsNatural);
               --  A new window: its layout is published again.
               settingsPublished := (others => 0);
               winW := settingsNatural.Width + 2 * CLIENT_INSET_X;
               winH := settingsNatural.Height + CLIENT_INSET_TOP + CLIENT_INSET_BOTTOM;
            end;
         when others =>
            null;
      end case;

      if winW <= primaryBounds.w then
         winX := Natural'Min (winX, primaryBounds.w - winW);
      elsif winX + winW > primaryBounds.w then
         winW := Natural'Max (MIN_WIN_W, primaryBounds.w - winX);
      end if;
      if winH <= Work_Area.h then
         winY := Natural'Min (winY, Work_Area.h - winH);
      elsif winY + winH > Work_Area.h then
         winH := Natural'Max (MIN_WIN_H, Work_Area.h - Natural'Min (winY, Work_Area.h));
      end if;
      winX := winX + primaryBounds.x;
      winY := winY + primaryBounds.y;

      createInternalSurface
        (SURFACE_FLAG_WINDOW, winX, winY, winW, winH, appKind, id);
      if id = 0 then
         noteWindowRefused
           (No_Process, appKind,
            (if store.Last + 1 >= MAX_SURFACES then Table_Full else Out_Of_Memory));
      end if;

      if id /= 0 then
         declare
            idx : constant Integer := findSurface (id);
         begin
            if idx >= 0 then
               focusAndRaiseSurface (SurfaceIndex (idx), damage);
            else
               setFocusSurface (id);
            end if;
         end;
         damage := unionRect
           (damage,
            inflateRect ((x => winX, y => winY, w => winW, h => winH), 4));
         damage := unionRect
           (damage,
            inflateRect (taskbarRect, 2));
      end if;
   end openInternalApp;

   procedure openSettingsPage (Page : Desktop_Settings.Page; damage : in out Rect) is
      alreadyOnPage : constant Boolean := settingsView.Current_Page = Page;
   begin
      openInternalApp (APP_SETTINGS, damage);
      refreshCPUPower (Sync_Pending => not alreadyOnPage);
      Desktop_Settings.Select_Page (settingsView, Page);
      for i in store.Surfaces'Range loop
         if store.Surfaces (i).used and then
            store.Surfaces (i).owner = No_Process and then
            store.Surfaces (i).appKind = APP_SETTINGS
         then
            damage := unionRect (damage, surfaceRect (store.Surfaces (i)));
            exit;
         end if;
      end loop;
   end openSettingsPage;

   procedure createInternalSurface
      (flags : Unsigned_64;
       x, y  : Natural;
       w, h  : Natural;
       appKind : App_Kind;
       id    : out Unsigned_64)
   is
      slot : Integer;
   begin
      id := 0;
      freeSurfaceSlot (slot);
      if slot < 0 then
         return;
      end if;

      store.Surfaces (SurfaceIndex (slot)) :=
        (used   => True,
         owner  => No_Process,
         id     => nextSurfaceId,
         x      => x,
         y      => y,
         w      => w,
         h      => h,
         flags  => flags,
         serial => 1,
         dirty  => True,
         minimized => False,
         appKind => appKind,
         maximized => False,
         restoreX => x,
         restoreY => y,
         restoreW => w,
         restoreH => h,
         --  Settings: resizable down to its layout's minimum (UI-033).
         minW => (if appKind = APP_SETTINGS
                  then Natural'Max (MIN_WIN_W, settingsMinimum.Width + 2 * CLIENT_INSET_X) else MIN_WIN_W),
         minH => (if appKind = APP_SETTINGS
                  then Natural'Max (MIN_WIN_H, settingsMinimum.Height + CLIENT_INSET_TOP + CLIENT_INSET_BOTTOM)
                  else MIN_WIN_H),
         maxW => 0,
         maxH => 0,
         windowFlags => WINDOW_FLAGS_DEFAULT,
         titleLen => 0,
         titleBytes => [others => ' '],
         bufferAttached => False, bufferLoan => Source_Loans.No_Ticket,
         bufferId => 0,
         bufferAddr => System.Null_Address,
         bufferLogicalW => 0, bufferLogicalH => 0,
         bufferW => 0,
         bufferH => 0,
         bufferPitch => 0,
         bufferFormat => 0,
         contentVersion => Compositor_Source_Content.No_Version,
         pointerCursor => POINTER_DEFAULT,
         publicationPolicy => <>, publicationConfiguration => <>,
         publicationMode => False, publicationBuffers => <>,
         publicationInputAfter => 0,
         others => <>);
      assignApp (store.Surfaces (SurfaceIndex (slot)), No_Process);
      id := nextSurfaceId;
      nextSurfaceId := nextSurfaceId + 1;
   end createInternalSurface;

   procedure enqueueInput
      (kind : Unsigned_64;
       target : Unsigned_64;
       payload0 : Unsigned_64;
       payload1 : Unsigned_64);

   procedure dequeueInput
      (target : Unsigned_64;
       afterSerial : Unsigned_64;
       found : out Boolean;
       event : out PendingInput);

   procedure completeInputWaiter (target : Unsigned_64);

   function findInputChannel (target : Unsigned_64) return Integer is
   begin
      for i in store.Channels'Range loop
         if store.Channels (i).target = target and then target /= 0 then
            return Integer (i);
         end if;
      end loop;
      return -1;
   end findInputChannel;

   procedure ensureInputChannel
      (target : Unsigned_64;
       channelSlot : out Integer)
   is
      surfaceSlot : constant Integer := findSurface (target);
      c : Rect;
      localX : Natural := 0;
      localY : Natural := 0;
      mods : Unsigned_64 := 0;
   begin
      channelSlot := findInputChannel (target);
      if channelSlot >= 0 or else target = 0 or else surfaceSlot < 0
      then
         return;
      end if;

      c := clientRect (store.Surfaces (SurfaceIndex (surfaceSlot)));
      if cursorX >= c.x then
         localX := cursorX - c.x;
      end if;
      if cursorY >= c.y then
         localY := cursorY - c.y;
      end if;
      if desktopShiftDown then
         mods := mods or UIK.WIRE_SHIFT;
      end if;
      if desktopCtrlDown then
         mods := mods or UIK.WIRE_CTRL;
      end if;
      if desktopAltDown then
         mods := mods or UIK.WIRE_ALT;
      end if;
      if desktopCapsLockOn then
         mods := mods or UIK.WIRE_CAPS;
      end if;
      if desktopNumLockOn then
         mods := mods or UIK.WIRE_NUM_LOCK;
      end if;
      if desktopScrollLockOn then
         mods := mods or UIK.WIRE_SCROLL_LOCK;
      end if;

      for i in store.Channels'Range loop
         if store.Channels (i).target = 0 then
            store.Channels (i) :=
              (target => target,
               snapshot =>
                 (pointerPosition => packU32Pair (localX, localY),
                  buttons => lastButtons,
                  modifiers => mods,
                  generation => 0),
               others => <>);
            channelSlot := Integer (i);
            return;
         end if;
      end loop;
   end ensureInputChannel;

   procedure requestClose (target : Unsigned_64) is
      Slot : Integer;
   begin
      ensureInputChannel (target, Slot);
      if Slot < 0 then return; end if;
      declare
         Channel : SurfaceInputChannel renames store.Channels (SurfaceIndex (Slot));
      begin
         Close_Policy.Request (Channel.pendingClose, Channel.nextSerial);
         if Channel.pendingClose = 0 then
            debugPrint ("desktop: input serials exhausted" & LF);
            exitCompositor (1);
         end if;
      end;
      completeInputWaiter (target);
   end requestClose;

   procedure queueConfigure (surfaceId, w, h : Unsigned_64) is
   begin
      enqueueInput (INPUT_CONFIGURE, surfaceId, w, h);
   end queueConfigure;

   procedure enqueueInput
      (kind : Unsigned_64;
       target : Unsigned_64;
       payload0 : Unsigned_64;
       payload1 : Unsigned_64)
   is
      channelSlot : Integer;
      Result : IQ.Outcome;
   begin
      ensureInputChannel (target, channelSlot);
      if channelSlot < 0 then
         return;
      end if;

      declare
         idx : constant SurfaceIndex := SurfaceIndex (channelSlot);
         queue : PendingInputQueue renames store.Channels (idx).events;
         snapshot : InputSnapshot renames store.Channels (idx).snapshot;
      begin
         --  Maintain recoverable state before attempting bounded delivery.
         --  INPUT_RESYNC can therefore describe the state after the report
         --  whose insertion discovered overflow.
         if kind = INPUT_POINTER_MOVE or else
            kind = INPUT_POINTER_DOWN or else
            kind = INPUT_POINTER_UP
         then
            snapshot.pointerPosition := payload0;
            snapshot.buttons := payload1 and 16#FFFF_FFFF#;
            snapshot.modifiers := Shift_Right (payload1, 32);
         elsif kind = INPUT_POINTER_WHEEL then
            snapshot.pointerPosition := payload0;
            snapshot.buttons := Shift_Right (payload1, 32);
         elsif kind = INPUT_KEY_DOWN or else kind = INPUT_KEY_UP then
            snapshot.modifiers := payload1 and 16#FFFF_FFFF#;
         end if;

         IQ.Push
           (queue, store.Channels (idx).nextSerial,
            (True, 0, kind, target, payload0, payload1),
            (True, 0, INPUT_RESYNC, target, snapshot.pointerPosition,
             (snapshot.buttons and 16#FFFF_FFFF#) or
               Shift_Left (snapshot.modifiers and 16#FFFF_FFFF#, 32)),
            (if Close_Policy.May_Coalesce
               (store.Channels (idx).pendingClose,
                (if IQ.Newest (queue) = -1 then 0
                 else queue (IQ.Newest (queue)).Serial)) and then
               (IQ.Newest (queue) = -1 or else
                queue (IQ.Newest (queue)).Serial > store.Channels (idx).exposedThrough)
             then INPUT_POINTER_MOVE else INPUT_NONE), Result);
         case Result is
            when IQ.Resynchronized =>
               -- Preserve explicit recovery on bounded overflow; never
               -- silently replace a key, button, wheel or configure event.
               if snapshot.generation < Unsigned_64'Last then
                  snapshot.generation := snapshot.generation + 1;
               end if;
               if inputQueueOverflows < Unsigned_64'Last then
                  inputQueueOverflows := inputQueueOverflows + 1;
               end if;
            when IQ.Exhausted =>
               -- A wrapped serial could alias an already consumed event.
               debugPrint ("desktop: input serials exhausted" & LF);
               exitCompositor (1);
            when IQ.Appended =>
               if kind = INPUT_KEY_DOWN and then latencyInput /= Compositor_Latency.No_Slot and then
                 IQ.Newest (queue) /= -1
               then
                  Compositor_Latency.Route
                    (latencyLedger, latencyInput, target, queue (IQ.Newest (queue)).Serial);
               end if;
            when IQ.Motion_Replaced => null;
         end case;
      end;

      completeInputWaiter (target);
   end enqueueInput;

   procedure dequeueInput
      (target : Unsigned_64;
       afterSerial : Unsigned_64;
       found : out Boolean;
       event : out PendingInput)
   is
      channelSlot : constant Integer := findInputChannel (target);
      Selected : IQ.Selection;
   begin
      found := False;
      event := (others => <>);
      if channelSlot < 0 then return; end if;
      declare
         Channel : SurfaceInputChannel renames store.Channels (SurfaceIndex (channelSlot));
         Queued_Serial : Unsigned_64 := 0;
      begin
         Close_Policy.Acknowledge (Channel.pendingClose, afterSerial);
         Selected := IQ.Oldest_After (Channel.events, afterSerial);
         if Selected /= -1 then Queued_Serial := Channel.events (Selected).Serial; end if;
         if Close_Policy.Select_Close (Channel.pendingClose, afterSerial, Queued_Serial) then
            event := (True, Channel.pendingClose,
              DP.Input_Event_Kind'Enum_Rep (DP.Close_Requested), target, 0, 0);
            found := True;
         else
            IQ.Pop (Channel.events, afterSerial, Selected, event);
            found := Selected /= -1;
         end if;
      end;
      if found then
         Compositor_Latency.Delivered
           (latencyLedger, target, event.serial, CuBit.Monotonic.Microseconds);
      end if;
      if found and then Trace_Enabled then
         -- Removal from the queue precedes the IPC reply. This timestamp is
         -- neither hardware arrival nor proof the application handled input.
         recordInputTrace (
           (event.target, event.serial, event.kind, timingNow));
      end if;
   end dequeueInput;

   function hasInputAfter
     (target : Unsigned_64; afterSerial : Unsigned_64) return Boolean
   is
      channelSlot : constant Integer := findInputChannel (target);
   begin
      return channelSlot >= 0 and then
        (Close_Policy.Has_After
           (store.Channels (SurfaceIndex (channelSlot)).pendingClose, afterSerial) or else
         IQ.Has_After (store.Channels (SurfaceIndex (channelSlot)).events, afterSerial));
   end hasInputAfter;

   procedure completeSavedInputWaiter (target : Unsigned_64) is
      channelSlot : constant Integer := findInputChannel (target);
      event : PendingInput;
      found : Boolean;
      response : Message := NULL_MESSAGE;
      ignore : Unsigned_64;
   begin
      if channelSlot < 0 or else
         not store.Channels (SurfaceIndex (channelSlot)).waiter.active
      then
         return;
      end if;

      declare
         waiter : InputWaiter renames
           store.Channels (SurfaceIndex (channelSlot)).waiter;
      begin
         dequeueInput (target, waiter.afterSerial, found, event);
         if not found then
            return;
         end if;

         response.tag :=
           (label => OP_INPUT_WAIT, length => 4,
            protocol =>
              (if hasInputAfter (target, event.serial)
               then INPUT_REPLY_MORE_PENDING else 0), ipc => <>,
            reserved => 0);
         response.words (0) := event.kind;
         response.words (1) := event.serial;
         response.words (2) := event.payload0;
         response.words (3) := event.payload1;

         --  Clear software ownership before consuming the one-use kernel
         --  authority. A failed reply cannot leave an immortal waiter.
         declare
            saved : constant CuBit.Handles.Reply := waiter.saved;
         begin
            waiter := (others => <>);
            ignore := replyCap (saved, response);
         end;
      end;
   end completeSavedInputWaiter;

   ---------------------------------------------------------------------------
   --  Surface rings (IPC-004): the windows' request channels live in
   --  Desktop_Surface_Rings; these are the Desktop operations it calls.
   ---------------------------------------------------------------------------

   procedure presentAttached
     (from : Process_ID; Value : DP.Present_Request; Status : out DP.Status_Code);
   procedure publishFrame
     (from : Process_ID; Decoded : Publication.Publish_Decoding;
      Result : out Publication.Receipt);
   procedure stageOrRetire
     (from : Process_ID; Is_Stage : Boolean; Staged : Publication.Stage_Decoding;
      Query : Publication.Query_Decoding; Result : out Publication.Receipt);

   function ringSurfaceAccess (From : Process_ID; Target : Unsigned_64) return DP.Status_Code is
      idx : constant Integer := findSurface (Target);
   begin
      return DP.Surface_Access
        (idx >= 0, (if idx >= 0 then To_Word (store.Surfaces (SurfaceIndex (idx)).owner) else 0),
         To_Word (From));
   end ringSurfaceAccess;

   --  The bounds Desktop fixed for Target: never read from shared memory.
   procedure ringBounds
     (Target : Unsigned_64; Attached_Width, Attached_Height : out Natural;
      Source_Width, Source_Height : out Natural)
   is
      idx : constant Integer := findSurface (Target);
   begin
      Attached_Width := 0; Attached_Height := 0; Source_Width := 0; Source_Height := 0;
      if idx < 0 then
         return;
      end if;
      declare
         S : Surface renames store.Surfaces (SurfaceIndex (idx));
         client : constant Rect := clientRect (S);
      begin
         Attached_Width := client.w;
         Attached_Height := client.h;
         if S.publicationConfiguration.Status = DP.Success then
            Source_Width := Natural (S.publicationConfiguration.Value.Layout.Width);
            Source_Height := Natural (S.publicationConfiguration.Value.Layout.Height);
         end if;
      end;
   end ringBounds;

   procedure ringStage
     (From : Process_ID; Value : Publication.Stage_Request; Result : out Publication.Receipt)
   is
      idx : constant Integer := findSurface (Unsigned_64 (Value.Surface));
   begin
      --  Surface_Access was checked: From owns it.
      if idx >= 0 then
         store.Surfaces (SurfaceIndex (idx)).ringFrames := True;
      end if;
      stageOrRetire (From, True, (True, Value), (Valid => False), Result);
   end ringStage;

   procedure ringPublish
     (From : Process_ID; Value : Publication.Publish_Request; Result : out Publication.Receipt) is
   begin
      publishFrame (From, (True, Value), Result);
   end ringPublish;

   procedure ringRetirement
     (From : Process_ID; Value : Publication.Query; Result : out Publication.Receipt) is
   begin
      stageOrRetire (From, False, (Valid => False), (True, Value), Result);
   end ringRetirement;

   procedure ringNextInput
     (Target, After : Unsigned_64; Item : out DP.Input_Envelope; Got : out Boolean)
   is
      Event : PendingInput;
   begin
      Item := (others => <>);
      dequeueInput (Target, After, Got, Event);
      if not Got then
         return;
      end if;
      --  An unknown kind stays No_Input: the ring skips it.
      for Kind in DP.Input_Event_Kind loop
         if Event.kind = DP.Input_Event_Kind'Enum_Rep (Kind) then
            Item := (Kind, Event.serial, Event.payload0, Event.payload1, False);
         end if;
      end loop;
      Item.Serial := Event.serial;
   end ringNextInput;

   procedure ringReport (Text : String) is
   begin
      Desktop_Logs.Warn (Text);
   end ringReport;

   package Rings is new Desktop_Surface_Rings
     (Surface_Access => ringSurfaceAccess, Bounds => ringBounds,
      Present_Attached => presentAttached, Stage => ringStage, Publish => ringPublish,
      Retirement => ringRetirement, Next_Input => ringNextInput, Input_After => hasInputAfter,
      Report => ringReport);

   function clientHoldsRing (Owner : Process_ID) return Boolean is (Rings.Holds_Ring (Owner));

   procedure completeInputWaiter (target : Unsigned_64) is
   begin
      completeSavedInputWaiter (target);
      Rings.Input_Queued (target);
   end completeInputWaiter;

   --  Input source rings (IPC-009): every input device's reports straight
   --  from its driver; Desktop_Input_Sources holds them, these are the
   --  Desktop operations it calls.
   --  Whether the loop goes on after a report a ring delivered (an exit
   --  key ends it, as through the event lane).
   inputRunning : Boolean := True;
   procedure deliverRingReport (Words : CuBit.Input.Report_Words; Source : Unsigned_64);

   --  A ring that ended takes its source's stream state with it.
   procedure forgetInputSource (Source : Unsigned_64) is
   begin
      for S of inputSources loop
         if S.used and then S.identity = Source then
            S := (others => <>);
         end if;
      end loop;
   end forgetInputSource;

   package Inputs is new Desktop_Input_Sources
     (Deliver => deliverRingReport, Source_Ended => forgetInputSource, Report => ringReport);

   --  Work is waiting that the full-repaint oracle must not delay: a queue
   --  the kernel counted, a report in an input ring, a window's request.
   --  Reads only (nothing is armed or taken).
   function oracleShouldYield return Boolean is
     (CuBit.Readiness.Any_Pending (deskReady) or else Inputs.Waiting or else Rings.Waiting);

   procedure previewHardwareCursor is
      DX, DY : Integer;
      Found  : Boolean;
      Max_X  : constant Integer := (if fbWidth > 0 then Integer (fbWidth - 1) else 0);
      Max_Y  : constant Integer := (if fbHeight > 0 then Integer (fbHeight - 1) else 0);
      PX, PY : Integer;
   begin
      if not Desktop_Pointer_Plane.Hardware or else dragMode /= DRAG_NONE or else lastButtons /= 0 then
         return;
      end if;
      Inputs.Peek_Relative_Pointer (lastButtons, DX, DY, Found);
      if not Found or else (DX = 0 and then DY = 0) then
         return;
      end if;
      PX := Integer'Max (0, Integer'Min (Max_X, Integer (cursorX) + DX));
      PY := Integer'Max (0, Integer'Min (Max_Y, Integer (cursorY) - DY));
      Desktop_Pointer_Plane.Preview_Move (PX, PY);
   end previewHardwareCursor;

   --  A kernel notice for the surface rings (a channel wake, the end of a
   --  ring), the end of an input source ring, or a client revoking a buffer
   --  whose mapping Desktop keeps parked (it is reallocating: the mapping
   --  goes back, so its retirement completes). True: it was one of these
   --  and needs nothing else.
   function ringNotice (eventMsg : Message; publisher : Process_ID) return Boolean is
      use type CuBit.Control_Events.Event_Kind;
      Kind : Rings.Notice_Kind;
      Event : CuBit.Control_Events.Event;
      Returned : Boolean := False;
   begin
      Rings.Take_Notice (eventMsg, publisher, Kind, Event);
      --  A window's surface ring ended (its client closed it, or ended:
      --  a process that ends revokes its grants): the next frame looks for
      --  dead clients' windows. A frame's loan coming back says nothing.
      if Rings."=" (Kind, Rings.Handled) and then publisher = No_Process and then
        CuBit.Control_Events.Decode
          (eventMsg.tag.label, eventMsg.tag.length, eventMsg.words (0), eventMsg.words (1),
           eventMsg.words (2)).Kind in CuBit.Control_Events.Grant_Revoked | CuBit.Control_Events.Grant_Returned
      then
         clientEndNoticed := True;
      end if;
      case Kind is
         when Rings.Not_Ours => return False;
         when Rings.Handled => return True;
         when Rings.Grant_Event => null;
      end case;
      Inputs.Take_Event (Event, Returned);
      if Returned then
         return True;
      end if;
      --  The frame ring to Display ended (Display gone): its presents fail
      --  through collectPresentations.
      Desktop_Frame_Ring.Take_Event (Event, Returned);
      if Returned then
         return True;
      end if;
      return Returned;
   end ringNotice;


   function nextInputDeadline return Unsigned_64 is
      deadline : Unsigned_64 := 0;
   begin
      for channel of store.Channels loop
         if channel.waiter.active and then channel.waiter.deadline /= 0 and then
           (deadline = 0 or else channel.waiter.deadline < deadline)
         then
            deadline := channel.waiter.deadline;
         end if;
      end loop;
      return deadline;
   end nextInputDeadline;

   procedure expireInputWaiters is
      now : constant Unsigned_64 := nowMs;
      response : Message;
      ignore : Unsigned_64;
   begin
      Input_Transfers.Poll (inputTransfers.all);
      for channel of store.Channels loop
         if channel.waiter.active and then channel.waiter.deadline /= 0 and then
           now >= channel.waiter.deadline
         then
            -- Input publication completes its waiter immediately. An expiry
            -- consumes the same one-use reply, without inventing an input
            -- serial or clearing queued events.
            response := NULL_MESSAGE;
            response.tag := (label => OP_INPUT_WAIT, length => 4,
                             protocol => 0, ipc => <>, reserved => 0);
            response.words (0) := INPUT_NONE;
            response.words (1) := channel.waiter.afterSerial;
            declare
               saved : constant CuBit.Handles.Reply := channel.waiter.saved;
            begin
               channel.waiter := (others => <>);
               ignore := replyCap (saved, response);
            end;
         end if;
      end loop;
   end expireInputWaiters;

   --  A source-stream discontinuity invalidates transient ownership and every
   --  queued transition derived from the old stream history. Publish one
   --  authoritative state record per surface instead of attempting to guess
   --  which lost press/release events should be replayed.
   procedure forceInputResynchronization is
      mods : Unsigned_64 := 0;
   begin
      KR.Cancel (keyRepeat);
      CuBit.Click_Sequences.Reset (titleClicks);
      pointerSurfaceId := 0;
      endDrag;
      desktopExtendedPrefix := False;

      if desktopShiftDown then
         mods := mods or UIK.WIRE_SHIFT;
      end if;
      if desktopCtrlDown then
         mods := mods or UIK.WIRE_CTRL;
      end if;
      if desktopAltDown then
         mods := mods or UIK.WIRE_ALT;
      end if;
      if desktopCapsLockOn then
         mods := mods or UIK.WIRE_CAPS;
      end if;
      if desktopNumLockOn then
         mods := mods or UIK.WIRE_NUM_LOCK;
      end if;
      if desktopScrollLockOn then
         mods := mods or UIK.WIRE_SCROLL_LOCK;
      end if;

      for i in store.Channels'Range loop
         if store.Channels (i).target /= 0 then
            declare
               surfaceSlot : constant Integer :=
                 findSurface (store.Channels (i).target);
               localX : Natural := 0;
               localY : Natural := 0;
               Accepted : Boolean;
            begin
               if surfaceSlot >= 0 then
                  declare
                     c : constant Rect :=
                       clientRect (store.Surfaces (SurfaceIndex (surfaceSlot)));
                  begin
                     if cursorX >= c.x then
                        localX := cursorX - c.x;
                     end if;
                     if cursorY >= c.y then
                        localY := cursorY - c.y;
                     end if;
                  end;
               end if;

               store.Channels (i).snapshot.pointerPosition :=
                 packU32Pair (localX, localY);
               store.Channels (i).snapshot.buttons := lastButtons;
               store.Channels (i).snapshot.modifiers := mods;
               if store.Channels (i).snapshot.generation < Unsigned_64'Last then
                  store.Channels (i).snapshot.generation :=
                    store.Channels (i).snapshot.generation + 1;
               end if;
               IQ.Recover
                 (store.Channels (i).events, store.Channels (i).nextSerial,
                  (True, 0, INPUT_RESYNC, store.Channels (i).target,
                   store.Channels (i).snapshot.pointerPosition,
                   (lastButtons and 16#FFFF_FFFF#) or
                     Shift_Left (mods and 16#FFFF_FFFF#, 32)), Accepted);
               if not Accepted then
                  debugPrint ("desktop: input serials exhausted" & LF);
                  exitCompositor (1);
               end if;
               completeInputWaiter (store.Channels (i).target);
            end;
         end if;
      end loop;
   end forceInputResynchronization;

   procedure clearInputForTarget (target : Unsigned_64) is
      channelSlot : constant Integer := findInputChannel (target);
      response : Message := NULL_MESSAGE;
      ignore : Unsigned_64;
   begin
      if target = 0 or else channelSlot < 0 then
         return;
      end if;

      if store.Channels (SurfaceIndex (channelSlot)).waiter.active then
         response.tag :=
           (label => OP_INPUT_WAIT, length => 4, protocol => 0, ipc => <>, reserved => 0);
         response.words (0) := INPUT_RESYNC;
         IQ.Reserve (store.Channels (SurfaceIndex (channelSlot)).nextSerial,
           response.words (1));
         if response.words (1) = 0 then
            debugPrint ("desktop: input serials exhausted" & LF);
            exitCompositor (1);
         end if;
         declare
            saved : constant CuBit.Handles.Reply :=
              store.Channels (SurfaceIndex (channelSlot)).waiter.saved;
         begin
            store.Channels (SurfaceIndex (channelSlot)).waiter := (others => <>);
            ignore := replyCap (saved, response);
         end;
      end if;

      Rings.Surface_Ended (store.Channels (SurfaceIndex (channelSlot)).target);
      store.Channels (SurfaceIndex (channelSlot)) := (others => <>);
   end clearInputForTarget;

   function keyChar (code : Unsigned_8) return Character;

   function modifierState return Unsigned_64 is
   begin
      return DP.Encode_Modifier_Payload
        ((Shift         => desktopShiftDown,
          Ctrl          => desktopCtrlDown,
          Alt           => desktopAltDown,
          Caps_Lock     => desktopCapsLockOn,
          Num_Lock      => desktopNumLockOn,
          Scroll_Lock   => desktopScrollLockOn,
          Super         => False,
          Reserved_Mods => 0,
          Repeat        => False,
          Reserved_High => 0));
   end modifierState;

   procedure syncDesktopModifiers is
   begin
      desktopShiftDown := DKP.Shift_Down (keyPolicy);
      desktopCtrlDown  := DKP.Ctrl_Down (keyPolicy);
      desktopAltDown   := DKP.Alt_Down (keyPolicy);
      desktopSuperDown := DKP.Super_Down (keyPolicy);
   end syncDesktopModifiers;

   procedure emitSyntheticKeyReleases
     (target : Unsigned_64;
      list   : DKP.Release_List;
      count  : DKP.Release_Count)
   is
      mods : constant Unsigned_64 := modifierState;
   begin
      if target = 0 or else count = 0 then
         return;
      end if;
      for I in 1 .. count loop
         if list (I) /= UIK.Unknown then
            enqueueInput (INPUT_KEY_UP, target, UIK.Wire_Word_Of (list (I)), mods);
         end if;
      end loop;
   end emitSyntheticKeyReleases;

   procedure releaseHeldSurfaceKeys is
      owner : DKP.Surface_ID;
      rels  : DKP.Release_List;
      count : DKP.Release_Count;
   begin
      DKP.Release_Surface_Keys (keyPolicy, owner, rels, count);
      emitSyntheticKeyReleases (owner, rels, count);
      if count > 0 then
         KR.Cancel (keyRepeat);
      end if;
   end releaseHeldSurfaceKeys;

   procedure setFocusSurface
     (newFocus : Unsigned_64; emitToOld : Boolean := True)
   is
      oldFocus : DKP.Surface_ID;
      rels     : DKP.Release_List;
      count    : DKP.Release_Count;
   begin
      DKP.Switch_Focus (keyPolicy, newFocus, emitToOld, oldFocus, rels, count);
      focusSurface := newFocus;
      emitSyntheticKeyReleases (oldFocus, rels, count);
      if oldFocus /= 0 and then oldFocus /= newFocus then
         KR.Cancel (keyRepeat);
      end if;
   end setFocusSurface;

   --  repeat: a press the desktop synthesized for a held key; the key and
   --  text events carry the protocol's repeat flag.
   procedure queueKey
     (key : UIK.Key; release : Boolean; ch : Character; repeat : Boolean)
   is
      mods  : constant Unsigned_64 := modifierState;
      flags : constant Unsigned_64 := (if repeat then DP.Key_Repeat_Flag else 0);
   begin
      if focusSurface = 0 or else key = UIK.Unknown then
         return;
      end if;

      if not repeat then
         DKP.Record_Surface_Key (keyPolicy, focusSurface, key, release);
      end if;

      if not release then
         --  A copy or paste chord routed to this surface is the only paste
         --  authority it gets (docs/clipboard.md); issue it before the app
         --  can see the key.
         Desktop_Clipboard.Note_Key (focusSurface, key, mods, nowMs);
         if focusSurface /= keysRoutedTo then
            --  Name the window keys now go to, once per change (tests and
            --  traces read it; the clipboard's gestures follow it).
            keysRoutedTo := focusSurface;
            declare
               idx : constant Integer := findSurface (focusSurface);
            begin
               if idx >= 0 then
                  --  A window without a title is named by its surface.
                  debugPrint ("desktop: keys to " &
                    (if store.Surfaces (SurfaceIndex (idx)).titleLen > 0
                     then surfaceRawTitle (store.Surfaces (SurfaceIndex (idx)))
                     else "untitled surface " & Decimal (focusSurface)) & LF);
               end if;
            end;
         end if;
      end if;
      enqueueInput ((if release then INPUT_KEY_UP else INPUT_KEY_DOWN),
                    focusSurface,
                    UIK.Wire_Word_Of (key),
                    mods or flags);
      if not release and then
         (mods and (UIK.WIRE_CTRL or UIK.WIRE_ALT)) = 0
      then
         --  Key events preserve the physical key identity for shortcuts and
         --  games. Text input is a separate composed event so applications do
         --  not need to duplicate keyboard layout, Shift, and Caps Lock state.
         --  Ctrl/Alt combinations are shortcuts, not text-entry input.
         if ch >= ' ' and then ch < Character'Val (127) then
            enqueueInput (INPUT_TEXT,
                          focusSurface,
                          Unsigned_64 (Character'Pos (ch)),
                          flags);
         end if;
      end if;
   end queueKey;

   procedure queuePointer
      (kind : Unsigned_64;
       target : Unsigned_64;
       screenX, screenY : Natural;
       buttons : Unsigned_64)
   is
      idx : constant Integer := findSurface (target);
      c   : Rect;
      localX : Natural := 0;
      localY : Natural := 0;
   begin
      if idx < 0 or else store.Surfaces (SurfaceIndex (idx)).owner = No_Process then
         return;
      end if;

      c := clientRect (store.Surfaces (SurfaceIndex (idx)));
      if screenX >= c.x then
         localX := screenX - c.x;
      end if;
      if screenY >= c.y then
         localY := screenY - c.y;
      end if;

      --  The buttons, and in the high word the modifiers held now: a click's
      --  modifiers never depend on key events the app may have missed.
      enqueueInput (kind,
                    target,
                    packU32Pair (localX, localY),
                    (buttons and 16#FFFF_FFFF#) or
                      Shift_Left (modifierState and 16#FFFF_FFFF#, 32));
      if kind = INPUT_POINTER_DOWN or else kind = INPUT_POINTER_UP then
         --  A press or release is the user's own gesture: it may authorize
         --  a copy from a menu or button, never a paste (docs/clipboard.md).
         Desktop_Clipboard.Note_Activation (target, nowMs);
         tracePointer
           ((if kind = INPUT_POINTER_DOWN then "queue-down" else "queue-up"),
            target,
            Unsigned_64 (localX),
            Unsigned_64 (localY));
      end if;
   end queuePointer;

   procedure queuePointerIfClient
      (kind : Unsigned_64;
       target : Unsigned_64;
       screenX, screenY : Natural;
       buttons : Unsigned_64)
   is
      idx : constant Integer := findSurface (target);
   begin
      if idx >= 0 and then
         store.Surfaces (SurfaceIndex (idx)).owner /= No_Process and then
         pointInRect (screenX, screenY,
                      clientRect (store.Surfaces (SurfaceIndex (idx))))
      then
         queuePointer (kind, target, screenX, screenY, buttons);
      end if;
   end queuePointerIfClient;

   procedure queuePointerWheel
      (target : Unsigned_64;
       screenX, screenY : Natural;
       buttons : Unsigned_64;
       dz : Integer)
   is
      idx : constant Integer := findSurface (target);
      c   : Rect;
      localX : Natural := 0;
      localY : Natural := 0;
   begin
      if idx < 0 or else store.Surfaces (SurfaceIndex (idx)).owner = No_Process then
         return;
      end if;

      c := clientRect (store.Surfaces (SurfaceIndex (idx)));
      if not pointInRect (screenX, screenY, c) then
         return;
      end if;
      if screenX >= c.x then
         localX := screenX - c.x;
      end if;
      if screenY >= c.y then
         localY := screenY - c.y;
      end if;

      enqueueInput
        (INPUT_POINTER_WHEEL,
         target,
         packU32Pair (localX, localY),
         packI32Buttons (dz, buttons));
   end queuePointerWheel;

   procedure claimInput is
      r : Unsigned_64;
   begin
      if inputOwned then
         return;
      end if;

      --  Manual bring-up rule: desktop.svc registers as the desktop endpoint
      --  at startup, but it does not steal keyboard/mouse focus until a real
      --  shell/client surface connects. That lets the CLI shell stay usable
      --  long enough to run `spawn desktop-shell.app`.
      r := registerDriver (DRIVER_KEYBOARD, Startup.Keyboard);
      if r = Unsigned_64'Last then
         debugPrint ("desktop: register keyboard failed" & LF);
      else
         debugPrint ("desktop: registered keyboard" & LF);
      end if;

      r := registerDriver (DRIVER_MOUSE, Startup.Mouse);
      if r = Unsigned_64'Last then
         debugPrint ("desktop: register mouse failed" & LF);
      else
         debugPrint ("desktop: registered mouse" & LF);
      end if;

      inputOwned := True;
   end claimInput;

   function callDisplay
      (label : Unsigned_32;
       w0    : Unsigned_64 := 0;
       w1    : Unsigned_64 := 0;
       w2    : Unsigned_64 := 0;
       w3    : Unsigned_64 := 0;
       Output : DSP.Output_Number := 0) return Message;

   procedure setupDisplayBuffer (ok : out Boolean; Wait_For_Owner : Boolean := True);
   procedure releaseDisplayBuffer;
   procedure activateInternalSession (ok : out Boolean);

   function currentPublicationConfiguration (S : in out Surface)
      return Publication.Configuration_Result
   is
      package Density renames Compositor_Density;
      package Selection renames Compositor_Density_Selection;
      use type Density.Admission;
      W : Natural := S.w;
      H : Natural := S.h;
      X : Natural := S.x;
      Y : Natural := S.y;
      Scale : DG.UI_Scale := (1, 1);
      Screens : Selection.Outputs :=
        [others => (Width => 1, Height => 1, others => <>)];
      Count : Selection.Output_Index := 1;
      Chosen : Selection.Output_Index;
      Accepted : Boolean;
   begin
      if (S.flags and SURFACE_FLAG_WINDOW) /= 0 then
         if W <= CLIENT_INSET_X * 2 or else
           H <= CLIENT_INSET_TOP + CLIENT_INSET_BOTTOM
         then
            return (Status => DP.Bad_State);
         end if;
         W := W - CLIENT_INSET_X * 2;
         H := H - CLIENT_INSET_TOP - CLIENT_INSET_BOTTOM;
         X := X + CLIENT_INSET_X;
         Y := Y + CLIENT_INSET_TOP;
      end if;
      if W not in 1 .. 65_535 or else H not in 1 .. 65_535 then
         return (Status => DP.Resources_Exhausted);
      end if;
      if nativeScene then
         Screens (1) := presentations (primaryOutput).Geometry;
         for I in presentations'Range loop
            if I /= primaryOutput and then presentations (I).Enabled then
               Count := Count + 1;
               Screens (Count) := presentations (I).Geometry;
            end if;
         end loop;
         Chosen := Selection.Choose
           (Screens, Count, 1,
            (DG.Logical_Coordinate (X), DG.Logical_Coordinate (Y),
             DG.Logical_Coordinate (X + W), DG.Logical_Coordinate (Y + H)));
         Scale := Screens (Chosen).Scale;
      end if;
      declare
         Layout : constant Density.Layout := Density.Plan
           (W, H, (Positive (Scale.Numerator), Positive (Scale.Denominator)),
            --  The client allocates its buffer from its own memory quota.
            Natural'Last);
      begin
         if Layout.Status /= Density.Accepted then
            return (Status => DP.Resources_Exhausted);
         end if;
         declare
            Had_Configuration : constant Boolean :=
              S.publicationConfiguration.Status = DP.Success;
            Candidate : Publication.Configuration :=
              (Publication.Identity (Natural'Max (1, S.publicationPolicy.Requested)),
               DP.Positive_Extent (W), DP.Positive_Extent (H),
               Positive (Scale.Numerator), Positive (Scale.Denominator),
               (DP.Positive_Extent (Layout.Width), DP.Positive_Extent (Layout.Height),
                Layout.Pitch));
         begin
            if S.publicationConfiguration.Status /= DP.Success or else
              S.publicationConfiguration.Value /= Candidate
            then
               Surface_Policy.Configure (S.publicationPolicy, Accepted);
               if not Accepted then
                  return (Status => DP.Resources_Exhausted);
               end if;
               Candidate.Epoch := Publication.Identity (S.publicationPolicy.Requested);
               --  Another size of buffer: the client reallocates, so the
               --  mappings parked for its old buffers go back now (its
               --  release waits for them).
               if Had_Configuration and then
                 (DP.Byte_Length (S.publicationConfiguration.Value.Layout) + 4095) / 4096 /=
                 (DP.Byte_Length (Candidate.Layout) + 4095) / 4096
               then
                  returnParkedLoans (S, True);
               end if;
               S.publicationConfiguration := (DP.Success, Candidate);
               if Had_Configuration and then S.owner /= No_Process then
                  --  A density change can keep the same logical extent. Wake
                  --  an idle producer so it queries the new configuration;
                  --  its old immutable publication remains owned meanwhile.
                  queueConfigure (S.id, Unsigned_64 (S.w), Unsigned_64 (S.h));
               end if;
            end if;
         end;
      end;
      return S.publicationConfiguration;
   end currentPublicationConfiguration;

   procedure refreshPublicationConfigurations is
   begin
      --  Run only for pending scene work, after geometry mutations settle.
      --  This also covers moves and output arrangements that do not resize a
      --  window. Unchanged configurations neither advance epochs nor enqueue
      --  input. The bounded surface table adds no allocation or idle timer.
      for S of store.Surfaces loop
         if S.used and then S.publicationMode and then S.owner /= No_Process then
            declare
               Configuration : constant Publication.Configuration_Result :=
                 currentPublicationConfiguration (S);
               pragma Unreferenced (Configuration);
            begin
               null;
            end;
         end if;
      end loop;
   end refreshPublicationConfigurations;

   --  A client's attached buffer changed (OP_SURFACE_PRESENT, or a surface
   --  ring's Present): schedule the redraw that shows it.
   procedure presentAttached
     (from : Process_ID; Value : DP.Present_Request; Status : out DP.Status_Code)
   is
   begin
      Status := DP.Success;
      declare
         idx : constant Integer := findSurface (Unsigned_64 (Value.Surface));
         accessStatus : constant DP.Status_Code := DP.Surface_Access
           (idx >= 0,
            (if idx >= 0 then To_Word (store.Surfaces (SurfaceIndex (idx)).owner) else 0),
            To_Word (from));
      begin
         if accessStatus /= DP.Success then
            Status := accessStatus;
         elsif store.Surfaces (SurfaceIndex (idx)).publicationMode then
            Status := DP.Bad_State;
         elsif
            (store.Surfaces (SurfaceIndex (idx)).flags and
             SURFACE_FLAG_SHELL) = 0
         then
            --  A client present changes the client buffer contents, not
            --  the compositor-owned decoration. Keep high-rate surfaces
            --  such as DOOM clipped to their content area so every tick
            --  does the minimum useful work. Newer clients may also
            --  pass a dirty rectangle in client-local coordinates:
            --  word1 = x/y, word2 = w/h. Legacy zero/zero presents
            --  still mean "the whole client area changed."
            declare
               client : constant Rect :=
                  clientRect (store.Surfaces (SurfaceIndex (idx)));
               damage : constant DP.Rectangle :=
                 DP.Clip (Value.Area, client.w, client.h);
               bufferH : constant Natural := store.Surfaces (SurfaceIndex (idx)).bufferH;
            begin
               -- Client-local damage rows are buffer rows only at 1:1.
               noteContentChange (store.Surfaces (SurfaceIndex (idx)),
                 (if DP.Mode (Value) = DP.Whole_Surface or else bufferH /= client.h
                  then bufferRows (bufferH)
                  else Compositor_Source_Content.Clip
                    (Compositor_Source_Content.Band
                       (Natural'Min (Natural (damage.Y), Compositor_Source_Content.Maximum_Rows),
                        Natural'Min (Natural (damage.Y) + Natural (damage.Height),
                          Compositor_Source_Content.Maximum_Rows)),
                     Natural'Min (bufferH, Compositor_Source_Content.Maximum_Rows))));
               if DP.Mode (Value) = DP.Whole_Surface then
                  scheduleRedrawRect (client);
               else
                  scheduleRedrawRect
                    ((x => client.x + Natural (damage.X),
                      y => client.y + Natural (damage.Y),
                      w => Natural (damage.Width), h => Natural (damage.Height)));
               end if;
            end;
         else
            noteContentChange (store.Surfaces (SurfaceIndex (idx)),
              bufferRows (store.Surfaces (SurfaceIndex (idx)).bufferH));
            scheduleRedraw;
         end if;
      end;
   end presentAttached;

   --  Publish a staged frame (Publication.Publish_Label, or a surface
   --  ring's Publish after its stage): the caller is From.
   procedure publishFrame
     (from : Process_ID; Decoded : Publication.Publish_Decoding;
      Result : out Publication.Receipt)
   is
      Index : Integer;
   begin
      Result := (Status => DP.Invalid_Request);
      if Decoded.Valid then
         Index := findSurface (Unsigned_64 (Decoded.Value.Surface));
         if Index < 0 then
            Result := (Status => DP.Bad_Object);
         elsif store.Surfaces (SurfaceIndex (Index)).owner /= from then
            Result := (Status => DP.Denied);
         else
            declare
               S : Surface renames store.Surfaces (SurfaceIndex (Index));
               Config : constant Publication.Configuration_Result :=
                 currentPublicationConfiguration (S);
               Accepted : Boolean;
            begin
               Result := (Status => DP.Bad_State);
               if S.publicationMode and then Config.Status = DP.Success and then
                 Decoded.Value.Epoch = Config.Value.Epoch and then S.serial < Unsigned_64'Last
               then
                  for I in Surface_Policy.Slot loop
                     if S.publicationBuffers (I).Acquired and then
                       Unsigned_64 (S.publicationPolicy.Buffers (I).Ticket) = Decoded.Value.Ticket
                     then
                        declare
                           B : Publication_Buffer renames S.publicationBuffers (I);
                           Whole_Change : constant Boolean :=
                             Natural (Decoded.Value.Area.Width) = 0 or else not S.bufferAttached or else
                             S.bufferW /= Natural (B.Configuration.Layout.Width) or else
                             S.bufferH /= Natural (B.Configuration.Layout.Height) or else
                             S.bufferLogicalW /= Natural (B.Configuration.Width) or else
                             S.bufferLogicalH /= Natural (B.Configuration.Height);
                           Damage : constant Compositor_Source_Damage.Box :=
                             Compositor_Source_Damage.Map
                               (Natural (B.Configuration.Layout.Width), Natural (B.Configuration.Layout.Height),
                                Natural (B.Configuration.Width), Natural (B.Configuration.Height),
                                (Natural (Decoded.Value.Area.X), Natural (Decoded.Value.Area.Y),
                                 Natural (Decoded.Value.Area.Width), Natural (Decoded.Value.Area.Height)),
                                Full => Whole_Change);
                           -- Source rows for the persistent renderer image.
                           Source_Rows : constant Compositor_Source_Content.Row_Band :=
                             (if Whole_Change or else Natural (Decoded.Value.Area.Height) = 0
                              then bufferRows (Natural (B.Configuration.Layout.Height))
                              else Compositor_Source_Content.Clip
                                (Compositor_Source_Content.Band
                                   (Natural (Decoded.Value.Area.Y),
                                    Natural'Min (Compositor_Source_Content.Maximum_Rows,
                                      Natural (Decoded.Value.Area.Y) + Natural (Decoded.Value.Area.Height))),
                                 Natural (B.Configuration.Layout.Height)));
                           Origin_X : constant Natural := S.x +
                             (if (S.flags and SURFACE_FLAG_WINDOW) /= 0 then CLIENT_INSET_X else 0);
                           Origin_Y : constant Natural := S.y +
                             (if (S.flags and SURFACE_FLAG_WINDOW) /= 0 then CLIENT_INSET_TOP else 0);
                        begin
                           Surface_Policy.Present (S.publicationPolicy, I,
                             Surface_Policy.Generation (Decoded.Value.Epoch),
                             Natural (Decoded.Value.Ticket), Accepted);
                           if Accepted then
                              S.bufferId := S.publicationBuffers (I).Buffer_Id;
                              S.bufferAddr := S.publicationBuffers (I).Address;
                              S.bufferW := Natural (S.publicationBuffers (I).Configuration.Layout.Width);
                              S.bufferH := Natural (S.publicationBuffers (I).Configuration.Layout.Height);
                              S.bufferPitch := S.publicationBuffers (I).Configuration.Layout.Pitch;
                              S.bufferLogicalW := Natural (S.publicationBuffers (I).Configuration.Width);
                              S.bufferLogicalH := Natural (S.publicationBuffers (I).Configuration.Height);
                              S.bufferFormat := PIXEL_FORMAT_BGRA8888;
                              S.bufferAttached := True;
                              S.dirty := True;
                              S.serial := S.serial + 1;
                              noteContentChange (S, Source_Rows);
                              S.publicationInputAfter := Decoded.Value.Input_After;
                              Compositor_Latency.Published
                                (latencyLedger, S.id, Decoded.Value.Input_After,
                                 CuBit.Monotonic.Microseconds);
                              if Trace_Enabled then
                                 -- Capture the accepted publication identity; both
                                 -- exporters perform bounded appends without IPC.
                                 recordSourceTrace (
                                   (S.id, Decoded.Value.Epoch, Decoded.Value.Ticket,
                                    S.publicationInputAfter, timingNow));
                              end if;
                              scheduleRedrawRect
                                ((Origin_X + Damage.Left, Origin_Y + Damage.Top,
                                  Damage.Right - Damage.Left, Damage.Bottom - Damage.Top));
                              Result := (DP.Success, Decoded.Value.Epoch, Decoded.Value.Ticket);
                           end if;
                        end;
                        exit;
                     end if;
                  end loop;
               end if;
            end;
         end if;
      end if;
   end publishFrame;

   --  Stage a frame buffer (Is_Stage: Staged) or answer a retirement query
   --  (Query) for From (Publication.Stage_Label, Retirement_Label, and the
   --  surface ring's Publish and Await_Retirement).
   procedure stageOrRetire
     (from : Process_ID; Is_Stage : Boolean; Staged : Publication.Stage_Decoding;
      Query : Publication.Query_Decoding; Result : out Publication.Receipt)
   is
      Index : Integer;
   begin
      Result := (Status => DP.Invalid_Request);
      if (Is_Stage and then Staged.Valid) or else
        (not Is_Stage and then Query.Valid)
      then
         Index := findSurface
           (Unsigned_64 (if Is_Stage then Staged.Value.Surface else Query.Value.Surface));
         if Index < 0 then
            Result := (Status => DP.Bad_Object);
         elsif store.Surfaces (SurfaceIndex (Index)).owner /= from then
            Result := (Status => DP.Denied);
         else
            declare
               S : Surface renames store.Surfaces (SurfaceIndex (Index));
            begin
               Result := (Status => DP.Bad_State);
               if Is_Stage then
                  if S.publicationMode or else not S.bufferAttached then
                     declare
                        Config : constant Publication.Configuration_Result :=
                          currentPublicationConfiguration (S);
                        Accepted : Boolean;
                        Acquisition : DP.Status_Code;
                        Loan : Source_Loans.Ticket;
                        Address : System.Address;
                        Duplicate : Boolean := False;
                     begin
                        if clientHoldsRing (from) then
                           S.ringFrames := True;
                        end if;
                        for I in Surface_Policy.Slot loop
                           Duplicate := Duplicate or else
                             (S.publicationBuffers (I).Acquired and then
                              S.publicationBuffers (I).Buffer_Id = Staged.Value.Buffer_Id);
                        end loop;
                        if Config.Status /= DP.Success then
                           Result := (Status => Publication.Failure_Status'(Config.Status));
                        elsif not Duplicate and then Staged.Value.Epoch = Config.Value.Epoch then
                           for I in Surface_Policy.Slot loop
                              if S.publicationPolicy.Buffers (I).Status = Surface_Policy.Empty then
                                 Surface_Policy.Stage
                                   (S.publicationPolicy, I,
                                    Surface_Policy.Generation (Staged.Value.Epoch), Accepted);
                                 if Accepted then
                                    --  The same buffer staged again: its mapping is
                                    --  still here (no system call on the ring path).
                                    Acquisition := DP.Bad_State;
                                    for P of S.parkedLoans loop
                                       if P.Used and then P.Buffer_Id = Staged.Value.Buffer_Id then
                                          if P.Bytes >= DP.Byte_Length (Config.Value.Layout)
                                            and then memLive (loans.Loans (Source_Loans.Index (P.Loan)).Mem)
                                          then
                                             Loan := P.Loan;
                                             Address := P.Address;
                                             Acquisition := DP.Success;
                                             P := (others => <>);
                                             exit;
                                          else
                                             retireSourceLoan (P.Loan);
                                             P := (others => <>);
                                          end if;
                                       end if;
                                    end loop;
                                    if Acquisition = DP.Success then
                                       discardOffered (from);
                                    else
                                       acquireSourceLoan (from,
                                         DP.Byte_Length (Config.Value.Layout), Address, Loan, Acquisition);
                                    end if;
                                    if Acquisition = DP.Success then
                                       S.publicationBuffers (I).Loan := Loan;
                                       S.publicationMode := True;
                                       S.publicationBuffers (I).Acquired := True;
                                       S.publicationBuffers (I).Buffer_Id := Staged.Value.Buffer_Id;
                                       S.publicationBuffers (I).Address := Address;
                                       S.publicationBuffers (I).Configuration := Config.Value;
                                       Result := (DP.Success, Staged.Value.Epoch,
                                         Publication.Identity (S.publicationPolicy.Buffers (I).Ticket));
                                    else
                                       Surface_Policy.Discard (S.publicationPolicy, I,
                                         S.publicationPolicy.Buffers (I).Ticket);
                                       Surface_Policy.Retire (S.publicationPolicy, I,
                                         S.publicationPolicy.Buffers (I).Ticket, True);
                                       Result := (Status => Publication.Failure_Status'(Acquisition));
                                    end if;
                                 end if;
                                 exit;
                              end if;
                           end loop;
                        end if;
                     end;
                  end if;
               elsif S.publicationMode then
                  for I in Surface_Policy.Slot loop
                     if Unsigned_64 (S.publicationPolicy.Buffers (I).Ticket) = Query.Value.Ticket then
                        retirePublicationBuffer (S, I);
                     end if;
                     if S.publicationBuffers (I).Retired.Status = DP.Success and then
                       S.publicationBuffers (I).Retired.Ticket = Query.Value.Ticket
                     then
                        Result := S.publicationBuffers (I).Retired;
                     end if;
                  end loop;
               end if;
            end;
         end if;
      end if;
   end stageOrRetire;


   --  LOG-011: a window asked for while Desktop is still starting (its
   --  display not set up) waits here, its reply saved, until the start is
   --  done; then it is answered as if it had just come. The client waits
   --  for that answer with its own deadline (CuBit.UI.App.Open).
   Deferred_Creates_Max : constant := 32;
   type Deferred_Create is record
      Used    : Boolean := False;
      From    : Process_ID := No_Process;
      Request : Message := NULL_MESSAGE;
      Saved   : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   end record;
   deferredCreates : array (1 .. Deferred_Creates_Max) of Deferred_Create;
   --  Desktop's start is done: windows are created when asked.
   desktopStarted : Boolean := False;
   --  A deferred request is being answered (the reply goes to Saved).
   answeringDeferred : CuBit.Handles.Reply := CuBit.Handles.No_Reply;
   replayingDeferred : Boolean := False;

   procedure handleRequest (from : Process_ID; request : Message) is
      replyMsg : Message := NULL_MESSAGE;
      ignore   : Unsigned_64;
      replyNow : Boolean := True;
      creation : DP.Create_Decoding;
      present : DP.Present_Decoding;
      resize : DP.Resize_Decoding;
      limits : DP.Limits_Decoding;
      destruction : DP.Destroy_Decoding;
      cursorRequest : DP.Cursor_Decoding;
      titleRequest : DP.Title_Decoding;
      greeting : DP.Hello_Decoding;
      inputRequest : DP.Input_Request_Decoding;
      use type DP.Protocol_Revision;
      use type DP.Operation;
   begin
      --  An input driver opening a source ring (IPC-009), then a window
      --  opening its surface ring (Compositor_Surface_Ring).
      declare
         Is_Open : Boolean;
         Answer : Message;
      begin
         Inputs.Handle_Open (from, request, Is_Open, Answer);
         if Is_Open then
            statsRequests := statsRequests + 1;
            ignore := CuBit.Channels.Reply_Open (from, Answer);
            return;
         end if;
      end;
      --  A driver closing its source ring: one-way, nothing to answer.
      if request.tag.label = CuBit.Channel_Protocol.OP_CLOSE then
         declare
            Closed : Boolean;
         begin
            Inputs.Handle_Close (from, request, Closed);
            if Closed then
               return;
            end if;
         end;
      end if;
      declare
         Is_Open : Boolean;
         Answer : Message;
      begin
         Rings.Handle_Open (from, request, Is_Open, Answer);
         if Is_Open then
            statsRequests := statsRequests + 1;
            ignore := CuBit.Channels.Reply_Open (from, Answer);
            return;
         end if;
      end;
      if Desktop_Clipboard.Handles (request.tag.label) then
         declare
            focusIdx : constant Integer := findSurface (focusSurface);
         begin
            statsRequests := statsRequests + 1;
            replyMsg := Desktop_Clipboard.Handle
              (from, request, focusSurface,
               (if focusIdx >= 0 then store.Surfaces (SurfaceIndex (focusIdx)).owner
                else No_Process),
               nowMs);
            ignore := reply (from, replyMsg);
            if clipboardMenuOpen then
               reloadClipboardMenu;
               scheduleRedrawRect (inflateRect (clipboardMenuRect, 4));
            end if;
         end;
         return;
      end if;
      if Desktop_Agent_Consent.Handles (request.tag.label) then
         declare
            agentRedraw : Boolean := False;
         begin
            statsRequests := statsRequests + 1;
            Desktop_Agent_Consent.Handle_Request (from, request, nowMonotonic, replyMsg, agentRedraw);
            ignore := reply (from, replyMsg);
            if agentRedraw then
               if Desktop_Agent_Consent.Prompt_Visible then
                  Desktop_Trust_Domains.Refresh_OS_Verify (nowMonotonic, Force => True);
                  consentFocused := 1;
                  consentHover := 0;
                  consentPressing := 0;
                  pointerSurfaceId := 0;
                  dragMode := DRAG_NONE;
                  deskbarPointerCapture := False;
                  releaseHeldSurfaceKeys;
               end if;
               scheduleRedrawRect (primaryBounds);
            end if;
         end;
         return;
      end if;
      if Desktop_Capture.Handles (request.tag.label) then
         declare
            Frames : Desktop_Capture.Frame_Array;
            Masks  : Desktop_Capture.Mask_List := Desktop_Capture.No_Masks;
            Changed : Boolean;
            oldTray : constant Rect := rightTrayRect;
         begin
            statsRequests := statsRequests + 1;
            Desktop_Trust_Domains.Refresh (nowMonotonic);
            if Desktop_Trust_Domains.Is_Locked
              or else osSealPairOpen
              or else Desktop_Agent_Consent.Prompt_Visible
            then
               --  SEC-027.4: Full-frame redact across ALL outputs when locked
               --  or showing security prompts (never limited to primaryBounds).
               Masks.Full_Redact := True;
            else
               for S_Idx in store.Surfaces'Range loop
                  declare
                     S : Surface renames store.Surfaces (S_Idx);
                  begin
                     if S.used and then not S.minimized
                       and then ((Desktop_Trust_Domains.Is_Non_System (S.ownerDomain)
                                  and then Desktop_Trust_Domains.Is_Shielded (S.ownerDomain))
                                 or else not Desktop_Trust_Domains.Surface_Visible (S.ownerDomain))
                     then
                        if Masks.Count < Desktop_Capture.Maximum_Masks then
                           Masks.Count := Masks.Count + 1;
                           Masks.Items (Masks.Count) := (X => S.x, Y => S.y, W => S.w, H => S.h);
                        else
                           --  Fail closed: if >32 shielded/invisible surfaces
                           --  exist, redact the entire captured frame.
                           Masks.Full_Redact := True;
                           exit;
                        end if;
                     end if;
                  end;
               end loop;
            end if;
            --  Each output's newest presented target: complete, immutable
            --  until it is acquired as a writer again (never this turn).
            for Output in Output_Index loop
               declare
                  P : Output_Presentation renames presentations (Output);
                  Slot : constant BP.Slot := lastPresented (Output);
               begin
                  if P.Enabled and then Slot in BP.Live_Slot and then
                    Slot /= BP.Writer (P.Pool).Buffer and then
                    P.Targets (Slot).Address /= System.Null_Address
                  then
                     Frames (Natural (Output)) :=
                       (Present => True, Address => P.Targets (Slot).Address,
                        Width => Natural (P.Geometry.Width), Height => Natural (P.Geometry.Height),
                        Pitch => P.Pitch);
                  elsif P.Enabled then
                     Frames (Natural (Output)).Width := Natural'Min
                       (Natural (P.Geometry.Width), CuBit.Display_Capture.Maximum_Side);
                  end if;
               end;
            end loop;
            Desktop_Capture.Handle (from, request, Frames, nowMs, replyMsg, Changed, Masks);
            ignore := reply (from, replyMsg);
            if Changed then
               scheduleRedrawRect (unionRect (oldTray, rightTrayRect));
               if deskbarPanelOpen then panelDirty := True; scheduleRedrawRect (panelRect); end if;
            end if;
         end;
         return;
      end if;
      if request.tag.label = Compositor_Input_Protocol.Label then
         declare
            package Batch_Protocol renames Compositor_Input_Protocol;
            package Batch_Wire renames Compositor_Input_Batch_Wire;
            package Batches renames Compositor_Input_Batches;
            package Transfer renames Desktop_Input_Transfer.Engine;
            use type Transfer.Outcome;
            Decoded : constant Batch_Protocol.Request_Decoding :=
              Batch_Protocol.Decode (CuBit.Desktop_Messages.To_Wire (request));
            Result : Batch_Protocol.Receipt := (Status => DP.Invalid_Request);
            Index, Channel_Slot : Integer;
         begin
            statsRequests := statsRequests + 1;
            statsInputReq := statsInputReq + 1;
            if Decoded.Accepted then
               Index := findSurface (Decoded.Value.Surface);
               if Index < 0 then Result := (Status => DP.Bad_Object);
               elsif from = No_Process or else store.Surfaces (SurfaceIndex (Index)).owner /= from then
                  Result := (Status => DP.Denied);
               else
                  ensureInputChannel (Decoded.Value.Surface, Channel_Slot);
                  if Channel_Slot < 0 then Result := (Status => DP.Resources_Exhausted);
                  elsif store.Channels (SurfaceIndex (Channel_Slot)).waiter.active then
                     Result := (Status => DP.Bad_State);
                  else
                     declare
                        Channel : SurfaceInputChannel renames store.Channels (SurfaceIndex (Channel_Slot));
                        Close : constant IQ.Event :=
                          (Channel.pendingClose /= 0, Channel.pendingClose,
                           DP.Input_Event_Kind'Enum_Rep (DP.Close_Requested),
                           Decoded.Value.Surface, 0, 0);
                        Value : constant Batches.Batch := Batches.Snapshot
                          (Channel.events, Close, Decoded.Value.After);
                        Delivered : Transfer.Outcome;
                     begin
                        if not Batch_Wire.Valid (Value, Decoded.Value.Surface,
                          Decoded.Value.After, Batches.Capacity)
                        then Result := (Status => DP.Bad_State);
                        else
                           -- Freeze before handing bytes to the grant writer:
                           -- a failed return or partial write can still expose
                           -- a serial. Freezing on an acquisition failure is
                           -- conservative; it neither acknowledges nor drops it.
                           if Value.Length > 0 then
                              Channel.exposedThrough := Unsigned_64'Max
                                (Channel.exposedThrough, Value.Through);
                           end if;
                           Input_Transfers.Publish
                             (inputTransfers.all, To_Word (from), Decoded.Value.Surface,
                              1,
                              Batch_Wire.Encode (Value, Decoded.Value.Surface,
                                Decoded.Value.Identity, Decoded.Value.After), Delivered);
                           if Delivered = Transfer.Published then
                              -- Only the client's previous acknowledgment is
                              -- consumed. This newly published batch remains
                              -- retryable until a later successful request.
                              Compositor_Input_Acknowledgment.Apply
                                (Channel.events, Channel.pendingClose, Decoded.Value.After);
                              Result := (DP.Success, Decoded.Value.Identity,
                                Value.Length, Value.Through, Value.More);
                           elsif Delivered = Transfer.Acquisition_Failed then
                              Result := (Status => DP.Denied);
                           else Result := (Status => DP.Resources_Exhausted);
                           end if;
                        end if;
                     end;
                  end if;
               end if;
            end if;
            replyMsg := CuBit.Desktop_Messages.From_Wire (Batch_Protocol.Encode (Result));
            ignore := reply (from, replyMsg);
            return;
         end;
      end if;
      if request.tag.label = Publication.Publish_Label then
         declare
            Result : Publication.Receipt;
         begin
            publishFrame (from, Publication.Decode_Publish (CuBit.Desktop_Messages.To_Wire (request)), Result);
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (Publication.Encode_Receipt (Result, Publication.Publish_Label));
            ignore := reply (from, replyMsg);
            return;
         end;
      end if;
      if request.tag.label = Publication.Stage_Label or else
        request.tag.label = Publication.Retirement_Label
      then
         declare
            Result : Publication.Receipt;
         begin
            stageOrRetire
              (from, request.tag.label = Publication.Stage_Label,
               Publication.Decode_Stage (CuBit.Desktop_Messages.To_Wire (request)),
               Publication.Decode_Query (CuBit.Desktop_Messages.To_Wire (request), True), Result);
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (Publication.Encode_Receipt (Result, request.tag.label));
            ignore := reply (from, replyMsg);
            return;
         end;
      end if;
      if request.tag.label = Publication.Configuration_Label then
         declare
            Decoded : constant Publication.Query_Decoding :=
              Publication.Decode_Query
                (CuBit.Desktop_Messages.To_Wire (request), Retirement => False);
            Result : Publication.Configuration_Result;
            Index : Integer;
         begin
            if not Decoded.Valid then
               Result := (Status => DP.Invalid_Request);
            else
               Index := findSurface (Unsigned_64 (Decoded.Value.Surface));
               if Index < 0 then
                  Result := (Status => DP.Bad_Object);
               elsif store.Surfaces (SurfaceIndex (Index)).owner /= from then
                  Result := (Status => DP.Denied);
               else
                  Result := currentPublicationConfiguration
                    (store.Surfaces (SurfaceIndex (Index)));
               end if;
            end if;
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (Publication.Encode_Configuration (Result));
            ignore := reply (from, replyMsg);
            return;
         end;
      end if;
      if request.tag.label = DP.Code (DP.Get_Appearance) then
         --  Read-only observation over the existing desktop endpoint. There
         --  is deliberately no client-supplied appearance mutation request.
         if request.tag.length = 1 and then request.tag.protocol = 0 and then
           request.tag.reserved = 0 and then request.words (0) <= 3 and then
           request.words (1) = 0 and then request.words (2) = 0 and then request.words (3) = 0
         then
            declare
               Data : constant CuBit.UI.Theme_Data.Color_Chunk :=
                 CuBit.UI.Theme_Data.Chunk (CuBit.UI.Theme_Data.Colors (CuBit.UI.Current_Theme),
                   CuBit.UI.Theme_Data.Chunk_Index (request.words (0)));
            begin
               replyMsg.tag := (label => DP.Code (DP.Get_Appearance), length => 4,
                                protocol => 0, ipc => <>, reserved => 0);
               replyMsg.words := [themeRevision, Data (1), Data (2), Data (3)];
            end;
         else
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status (DP.Get_Appearance, DP.Invalid_Request));
         end if;
         ignore := reply (from, replyMsg);
         return;
      end if;
      -- Snapshot the small inline payload once. The pure decoder establishes
      -- geometry bounds before any narrowing conversion or scene mutation.
      if request.tag.label = OP_SURFACE_CREATE then
         creation := DP.Decode_Create (CuBit.Desktop_Messages.To_Wire (request));
         if not creation.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Creation_Result ((Status => DP.Invalid_Request)));
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_SURFACE_PRESENT then
         present := DP.Decode_Present (CuBit.Desktop_Messages.To_Wire (request));
         if not present.Valid then
            replyMsg.tag := (label => OP_SURFACE_PRESENT, length => 1,
                             protocol => 0, ipc => <>, reserved => 0);
            replyMsg.words (0) := DP.Status_Code'Enum_Rep (DP.Invalid_Request);
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_SURFACE_RESIZE then
         resize := DP.Decode_Resize (CuBit.Desktop_Messages.To_Wire (request));
         if not resize.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Resize_Result ((Status => DP.Invalid_Request)));
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_WINDOW_SET_LIMITS then
         limits := DP.Decode_Limits (CuBit.Desktop_Messages.To_Wire (request));
         if not limits.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Limits_Result ((Status => DP.Invalid_Request)));
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_SURFACE_DESTROY then
         destruction := DP.Decode_Destroy
           (CuBit.Desktop_Messages.To_Wire (request));
         if not destruction.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status (DP.Destroy_Surface, DP.Invalid_Request));
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_SURFACE_SET_POINTER_CURSOR then
         cursorRequest := DP.Decode_Cursor
           (CuBit.Desktop_Messages.To_Wire (request));
         if not cursorRequest.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status (DP.Set_Pointer_Cursor, DP.Invalid_Request));
            ignore := reply (from, replyMsg);
            return;
         end if;
      end if;
      if request.tag.label = OP_WINDOW_SET_TITLE then
         titleRequest := DP.Decode_Title
           (CuBit.Desktop_Messages.To_Wire (request));
         if not titleRequest.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status (DP.Set_Window_Title, DP.Invalid_Request));
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_WINDOW_APPEND_TITLE then
         titleRequest := DP.Decode_Title_Append
           (CuBit.Desktop_Messages.To_Wire (request));
         if not titleRequest.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status (DP.Append_Window_Title, DP.Invalid_Request));
            ignore := reply (from, replyMsg);
            return;
         end if;
      end if;
      if request.tag.label = OP_DESKTOP_HELLO then
         greeting := DP.Decode_Hello (CuBit.Desktop_Messages.To_Wire (request));
         if not greeting.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Hello_Result ((Status => DP.Invalid_Request)));
            ignore := reply (from, replyMsg);
            return;
         elsif greeting.Revision /= DP.Current_Revision then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Hello_Result ((Status => DP.Unsupported)));
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_DESKTOP_GET_INFO then
         if not DP.Valid_Empty_Request
           (CuBit.Desktop_Messages.To_Wire (request), DP.Get_Information)
         then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Information_Result ((Status => DP.Invalid_Request)));
            ignore := reply (from, replyMsg);
            return;
         end if;
      elsif request.tag.label = OP_DESKTOP_BYE then
         if not DP.Valid_Empty_Request
           (CuBit.Desktop_Messages.To_Wire (request), DP.Goodbye)
         then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status (DP.Goodbye, DP.Invalid_Request));
            ignore := reply (from, replyMsg);
            return;
         end if;
      end if;
      if request.tag.label = OP_INPUT_POLL or else request.tag.label = OP_INPUT_WAIT then
         inputRequest := DP.Decode_Input_Request
           (CuBit.Desktop_Messages.To_Wire (request));
         if not inputRequest.Valid then
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status
                 ((if request.tag.label = OP_INPUT_POLL then DP.Poll_Input else DP.Wait_Input),
                  DP.Invalid_Request));
            ignore := reply (from, replyMsg);
            return;
         end if;
         declare
            idx : constant Integer := findSurface (Unsigned_64 (inputRequest.Value.Surface));
            accessStatus : constant DP.Status_Code := DP.Surface_Access
              (idx >= 0,
               (if idx >= 0 then To_Word (store.Surfaces (SurfaceIndex (idx)).owner) else 0),
               To_Word (from));
         begin
            if accessStatus /= DP.Success then
               replyMsg := CuBit.Desktop_Messages.From_Wire
                 (DP.Encode_Status (inputRequest.Value.Kind, accessStatus));
               ignore := reply (from, replyMsg);
               return;
            end if;
         end;
      end if;
      statsRequests := statsRequests + 1;
      case request.tag.label is
         when OP_SURFACE_PRESENT =>
            statsPresentReq := statsPresentReq + 1;
         when OP_INPUT_POLL | OP_INPUT_WAIT =>
            statsInputReq := statsInputReq + 1;
         when others =>
            statsOtherReq := statsOtherReq + 1;
      end case;

      if dragBaseReady and then
        request.tag.label /= OP_INPUT_POLL and then
        request.tag.label /= OP_INPUT_WAIT
      then
         --  The retained under-window layer is a snapshot. Any client or
         --  window-management mutation invalidates it; correctness falls
         --  back to normal scene composition for the rest of this drag.
         dragBaseReady := False;
      end if;

      case request.tag.label is
         when OP_DESKTOP_HELLO =>
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Hello_Result ((DP.Success, 1,
                                        DP.Surface_Capacity'Last)));

         when OP_DESKTOP_GET_INFO =>
            if primaryBounds.w not in 1 .. Natural (DP.Positive_Extent'Last) or else
              primaryBounds.h not in 1 .. Natural (DP.Positive_Extent'Last)
            then
               replyMsg := CuBit.Desktop_Messages.From_Wire
                 (DP.Encode_Information_Result ((Status => DP.Bad_State)));
            else
               replyMsg := CuBit.Desktop_Messages.From_Wire
                 (DP.Encode_Information_Result
                    ((DP.Success, DP.Positive_Extent (primaryBounds.w),
                      DP.Positive_Extent (primaryBounds.h), DP.BGRA_8888, DP.Unit_Scale)));
            end if;

         when OP_SURFACE_CREATE =>
           if not desktopStarted and then not replayingDeferred then
            declare
               saved : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
               Kept : Boolean := False;
            begin
               if saved.Saved then
                  for D of deferredCreates loop
                     if not D.Used then
                        D := (True, from, request, saved.Handle);
                        Kept := True;
                        exit;
                     end if;
                  end loop;
                  if not Kept then
                     ignore := replyCap (saved.Handle, CuBit.Desktop_Messages.From_Wire
                       (DP.Encode_Creation_Result ((Status => DP.Resources_Exhausted))));
                  end if;
                  replyNow := False;
               else
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Creation_Result ((Status => DP.Bad_State)));
               end if;
            end;
           else
            declare
               slot : Integer := -1;
               reqW : Natural := Natural (creation.Value.Width);
               reqH : Natural := Natural (creation.Value.Height);
               surfX : Natural := 0;
               surfY : Natural := 0;
               displayReady : Boolean := True;
            begin
               if not backBufferReady and then not outputReopenPending then
                  setupDisplayBuffer (displayReady);
               end if;

               if displayReady then
                  freeSurfaceSlot (slot);
               end if;

               if not displayReady then
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Creation_Result ((Status => DP.Bad_State)));
                  noteWindowRefused (from, APP_CLIENT, Display_Not_Ready);
               elsif request.senderDomain = Domain_Identities.No_Domain
                 or else ((request.words (2) and SURFACE_FLAG_WINDOW) = 0
                          and then request.senderDomain /= Domain_Identities.System_Domain)
               then
                  --  SEC-027.4: Reject No_Domain (fail-closed) and refuse
                  --  shell/non-window surfaces from non-System callers.
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Creation_Result ((Status => DP.Denied)));
               elsif slot < 0 or else nextSurfaceId = Unsigned_64'Last then
                  -- Never wrap the name allocator and alias a live object.
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Creation_Result ((Status => DP.Resources_Exhausted)));
                  noteWindowRefused
                    (from, APP_CLIENT,
                     (if slot >= 0 then Names_Exhausted
                      elsif store.Last + 1 >= MAX_SURFACES then Table_Full else Out_Of_Memory));
               else
                  if (request.words (2) and SURFACE_FLAG_WINDOW) /= 0 then
                     --  The request is a preference (Desktop policy sizes
                     --  it) or the application's declared preferred size.
                     cascadePlace (Natural (slot), creation.Value.Sizing, reqW, reqH, surfX, surfY);
                  else
                     if reqW = 0 or else reqW > primaryBounds.w then
                        reqW := primaryBounds.w;
                     end if;
                     if reqH = 0 or else reqH > primaryBounds.h then
                        reqH := primaryBounds.h;
                     end if;
                  end if;

                  surfX := surfX + primaryBounds.x;
                  surfY := surfY + primaryBounds.y;
                  store.Surfaces (SurfaceIndex (slot)) :=
                    (used   => True,
                     owner  => from,
                     ownerDomain => request.senderDomain,
                     id     => nextSurfaceId,
                     x      => surfX,
                     y      => surfY,
                     w      => reqW,
                     h      => reqH,
                     flags  => request.words (2),
                     serial => 1,
                     dirty  => True,
                     minimized => False,
                     appKind =>
                       (if from = doomPid and then doomPid /= No_Process
                         and then processAlive (doomPid)
                        then APP_DOOM
                        else APP_CLIENT),
                     maximized => False,
                     restoreX => surfX,
                     restoreY => surfY,
                     restoreW => reqW,
                     restoreH => reqH,
                     minW => MIN_WIN_W,
                     minH => MIN_WIN_H,
                     maxW => 0,
                     maxH => 0,
                     windowFlags => WINDOW_FLAGS_DEFAULT,
                     titleLen => 0,
                     titleBytes => [others => ' '],
                     bufferAttached => False, bufferLoan => Source_Loans.No_Ticket,
                     bufferId => 0,
                     bufferAddr => System.Null_Address,
                     bufferLogicalW => 0, bufferLogicalH => 0,
                     bufferW => 0,
                     bufferH => 0,
                     bufferPitch => 0,
                     bufferFormat => 0,
                     contentVersion => Compositor_Source_Content.No_Version,
                     pointerCursor => POINTER_DEFAULT,
         publicationPolicy => <>, publicationConfiguration => <>,
         publicationMode => False, publicationBuffers => <>,
         publicationInputAfter => 0,
         others => <>);
                  assignApp (store.Surfaces (SurfaceIndex (slot)), from);
                  if Desktop_Trust_Domains.Is_Non_System
                    (store.Surfaces (SurfaceIndex (slot)).ownerDomain)
                  then
                     Desktop_Trust_Domains.Refresh (nowMonotonic, Force => True);
                  end if;
                  --  A reused slot can be below other windows: open on top
                  --  and focus ONLY when the seat is unlocked and the owning
                  --  Trust Domain is visible on the active seat (SEC-027.4).
                  if not Desktop_Trust_Domains.Is_Locked
                    and then Desktop_Trust_Domains.Surface_Visible
                      (store.Surfaces (SurfaceIndex (slot)).ownerDomain)
                  then
                     raiseSurface (SurfaceIndex (slot));
                     setFocusSurface (nextSurfaceId);
                  end if;
                  if windowRefusedOwner = from then
                     windowRefusedOwner := No_Process;
                  end if;
                  --  Window geometry, for tests that drive the pointer
                  --  onto a title bar (desktop-vm drag check).
                  debugPrint ("desktop: surface" & Natural'Image (Natural (nextSurfaceId mod 2 ** 31)) &
                    " at" & Natural'Image (surfX) & "," & Natural'Image (surfY) &
                    " size" & Natural'Image (reqW) & " x" & Natural'Image (reqH) & LF);

                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Creation_Result
                       ((DP.Success, DP.Live_Surface_Name (nextSurfaceId),
                         DP.Positive_Extent (reqW), DP.Positive_Extent (reqH), 1)));

                  queueConfigure (nextSurfaceId,
                                  Unsigned_64 (reqW),
                                  Unsigned_64 (reqH));
                  nextSurfaceId := nextSurfaceId + 1;
                  --  A launched app with a window has started.
                  Desktop_Launch_Notice.Window_Opened (launchWatch, from);
                  claimInput;
                  scheduleRedraw;
               end if;
            end;
           end if;

         when OP_SURFACE_RESIZE =>
            declare
               idx : constant Integer :=
                 findSurface (Unsigned_64 (resize.Value.Surface));
               newW : Natural := Natural (resize.Value.Width);
               newH : Natural := Natural (resize.Value.Height);
               oldBounds : Rect;
               newBounds : Rect;
            begin
               if idx < 0 then
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Resize_Result ((Status => DP.Bad_Object)));
               elsif store.Surfaces (SurfaceIndex (idx)).owner /= from then
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Resize_Result ((Status => DP.Denied)));
               else
                  clampSurfaceSize (store.Surfaces (SurfaceIndex (idx)), newW, newH);
                  if newW = 0 or else newW > fbWidth then
                     newW := fbWidth;
                  end if;
                  if newH = 0 or else newH > fbHeight then
                     newH := fbHeight;
                  end if;
                  if store.Surfaces (SurfaceIndex (idx)).x + newW > fbWidth then
                     newW := fbWidth - store.Surfaces (SurfaceIndex (idx)).x;
                  end if;
                  if store.Surfaces (SurfaceIndex (idx)).y + newH > fbHeight then
                     newH := fbHeight - store.Surfaces (SurfaceIndex (idx)).y;
                  end if;

                  oldBounds := surfaceRect (store.Surfaces (SurfaceIndex (idx)));
                  store.Surfaces (SurfaceIndex (idx)).w := newW;
                  store.Surfaces (SurfaceIndex (idx)).h := newH;
                  store.Surfaces (SurfaceIndex (idx)).serial :=
                     store.Surfaces (SurfaceIndex (idx)).serial + 1;
                  store.Surfaces (SurfaceIndex (idx)).dirty := True;
                  newBounds := surfaceRect (store.Surfaces (SurfaceIndex (idx)));

                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Resize_Result
                       ((DP.Success, DP.Pixel_Extent (newW),
                         DP.Pixel_Extent (newH),
                         store.Surfaces (SurfaceIndex (idx)).serial)));

                  queueConfigure (request.words (0),
                                  Unsigned_64 (newW),
                                  Unsigned_64 (newH));
                  scheduleRedrawRect
                    (inflateRect (unionRect (oldBounds, newBounds), 4));
               end if;
            end;

         when OP_SURFACE_SET_POINTER_CURSOR =>
            declare
               idx : constant Integer :=
                 findSurface (Unsigned_64 (cursorRequest.Value.Surface));
               nextStyle : Pointer_Cursor_Style;
               result : DP.Status_Code;
            begin
               if idx < 0 then
                  result := DP.Bad_Object;
               elsif store.Surfaces (SurfaceIndex (idx)).owner /= from then
                  result := DP.Denied;
               else
                  store.Surfaces (SurfaceIndex (idx)).pointerCursor :=
                    (case cursorRequest.Value.Style is
                       when DP.Default_Cursor => Pointer_Default,
                       when DP.Text_Cursor => Pointer_Text,
                       when DP.Horizontal_Resize_Cursor => Pointer_Resize_Horizontal,
                       when DP.Vertical_Resize_Cursor => Pointer_Resize_Vertical,
                       when DP.Diagonal_Resize_Cursor => Pointer_Resize_Diagonal);
                  nextStyle := cursorStyleAtPointer;
                  if nextStyle /= cursorStyle then
                     cursorStyle := nextStyle;
                     scheduleCursorPresent;
                  end if;
                  result := DP.Success;
               end if;
               replyMsg := CuBit.Desktop_Messages.From_Wire
                 (DP.Encode_Status (DP.Set_Pointer_Cursor, result));
            end;

         when OP_WINDOW_SET_LIMITS =>
            declare
               idx : constant Integer :=
                 findSurface (Unsigned_64 (limits.Value.Surface));
               minW : Natural := Natural (limits.Value.Bounds.Minimum_Width);
               minH : Natural := Natural (limits.Value.Bounds.Minimum_Height);
               maxW : Natural := Natural (limits.Value.Bounds.Maximum_Width);
               maxH : Natural := Natural (limits.Value.Bounds.Maximum_Height);
               winFlags : constant Unsigned_64 :=
                 DP.Feature_Bits (limits.Value.Features);
               oldBounds : Rect;
               newBounds : Rect;
               nextW : Natural;
               nextH : Natural;
            begin
               if idx < 0 then
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Limits_Result ((Status => DP.Bad_Object)));
               elsif store.Surfaces (SurfaceIndex (idx)).owner /= from then
                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Limits_Result ((Status => DP.Denied)));
               else
                  if minW < MIN_WIN_W then
                     minW := MIN_WIN_W;
                  end if;
                  if minH < MIN_WIN_H then
                     minH := MIN_WIN_H;
                  end if;
                  if maxW /= 0 and then maxW < minW then
                     maxW := minW;
                  end if;
                  if maxH /= 0 and then maxH < minH then
                     maxH := minH;
                  end if;

                  if (winFlags and WINDOW_FLAG_FIXED_SIZE) /= 0 then
                     maxW := minW;
                     maxH := minH;
                  end if;

                  oldBounds := surfaceRect (store.Surfaces (SurfaceIndex (idx)));
                  store.Surfaces (SurfaceIndex (idx)).minW := minW;
                  store.Surfaces (SurfaceIndex (idx)).minH := minH;
                  store.Surfaces (SurfaceIndex (idx)).maxW := maxW;
                  store.Surfaces (SurfaceIndex (idx)).maxH := maxH;
                  store.Surfaces (SurfaceIndex (idx)).windowFlags := winFlags;
                  nextW := store.Surfaces (SurfaceIndex (idx)).w;
                  nextH := store.Surfaces (SurfaceIndex (idx)).h;
                  clampSurfaceSize (store.Surfaces (SurfaceIndex (idx)),
                                    nextW, nextH);
                  store.Surfaces (SurfaceIndex (idx)).w := nextW;
                  store.Surfaces (SurfaceIndex (idx)).h := nextH;
                  store.Surfaces (SurfaceIndex (idx)).serial :=
                     store.Surfaces (SurfaceIndex (idx)).serial + 1;
                  store.Surfaces (SurfaceIndex (idx)).dirty := True;
                  newBounds := surfaceRect (store.Surfaces (SurfaceIndex (idx)));
                  --  Where its close button is, for tests that close it
                  --  with the pointer (tests/desktop-launch).
                  declare
                     Close : constant Rect := closeButtonRect (store.Surfaces (SurfaceIndex (idx)));
                  begin
                     if not isEmpty (Close) then
                        debugPrint ("desktop: surface" &
                          Natural'Image (Natural (store.Surfaces (SurfaceIndex (idx)).id mod 2 ** 31)) &
                          " close button at" & Natural'Image (Close.x) & "," & Natural'Image (Close.y) &
                          " size" & Natural'Image (Close.w) & " x" & Natural'Image (Close.h) & LF);
                     end if;
                  end;

                  queueConfigure (store.Surfaces (SurfaceIndex (idx)).id,
                                  Unsigned_64 (newBounds.w),
                                  Unsigned_64 (newBounds.h));

                  replyMsg := CuBit.Desktop_Messages.From_Wire
                    (DP.Encode_Limits_Result
                       ((DP.Success,
                         (DP.Pixel_Extent (minW), DP.Pixel_Extent (minH),
                          DP.Pixel_Extent (maxW), DP.Pixel_Extent (maxH)),
                         store.Surfaces (SurfaceIndex (idx)).serial)));

                  scheduleRedrawRect
                    (inflateRect (unionRect (oldBounds, newBounds), 4));
               end if;
            end;

         when OP_WINDOW_SET_TITLE | OP_WINDOW_APPEND_TITLE =>
            declare
               isAppend : constant Boolean := request.tag.label = OP_WINDOW_APPEND_TITLE;
               opKind   : constant DP.Operation :=
                 (if isAppend then DP.Append_Window_Title else DP.Set_Window_Title);
               idx : constant Integer :=
                 findSurface (Unsigned_64 (titleRequest.Value.Surface));
               result : DP.Status_Code;
            begin
               if idx < 0 then
                  result := DP.Bad_Object;
               elsif store.Surfaces (SurfaceIndex (idx)).owner /= from then
                  result := DP.Denied;
               else
                  declare
                     S : Surface renames store.Surfaces (SurfaceIndex (idx));
                     Chunk : constant String := titleRequest.Value.Title.Text;
                     Start : constant Natural := (if isAppend then S.titleLen else 0);
                     Room  : constant Natural := DP.Maximum_Window_Title - Start;
                     Copy  : constant Natural := Natural'Min (Chunk'Length, Room);
                  begin
                     if not isAppend then
                        S.titleLen := 0;
                     end if;
                     if Copy > 0 then
                        S.titleBytes (Start + 1 .. Start + Copy) :=
                          Chunk (Chunk'First .. Chunk'First + Copy - 1);
                        S.titleLen := Start + Copy;
                     end if;
                     S.dirty := True;
                  end;
                  result := DP.Success;
                  scheduleRedrawRect
                    (inflateRect
                       (surfaceRect (store.Surfaces (SurfaceIndex (idx))), 2));
                  --  The task button names the app, not the window (UI-061):
                  --  a title shows in the title bar and the hover card only.
                  debugPrint ("desktop: window title set surface" &
                              Natural'Image (Natural (store.Surfaces (SurfaceIndex (idx)).id mod 2 ** 31)) &
                              " title=""" & surfaceTitle (store.Surfaces (SurfaceIndex (idx))) &
                              """ button=""" & taskLabel (store.Surfaces (SurfaceIndex (idx))) & """" & LF);
                  cardContentChanged;
               end if;
               replyMsg := CuBit.Desktop_Messages.From_Wire
                 (DP.Encode_Status (opKind, result));
            end;

         when OP_SURFACE_ATTACH_BUFFER =>
            declare
               decoded : constant DP.Attachment_Decoding :=
                 DP.Decode_Attachment (CuBit.Desktop_Messages.To_Wire (request));
               idx : constant Integer := findSurface (request.words (0));
               mapped : System.Address;
               Acquisition : DP.Status_Code;
               Loan : Source_Loans.Ticket;
            begin
               replyMsg.tag := (label => OP_SURFACE_ATTACH_BUFFER, length => 1,
                                protocol => 0, ipc => <>, reserved => 0);
               if not decoded.Valid then
                  discardOffered (from);
                  replyMsg.words (0) := DP.Status_Code'Enum_Rep (DP.Invalid_Request);
               elsif idx < 0 then
                  discardOffered (from);
                  replyMsg.words (0) := UI_ERR_BAD_OBJECT;
               elsif store.Surfaces (SurfaceIndex (idx)).owner /= from then
                  discardOffered (from);
                  replyMsg.words (0) := UI_ERR_DENIED;
               elsif store.Surfaces (SurfaceIndex (idx)).publicationMode then
                  discardOffered (from);
                  replyMsg.words (0) := UI_ERR_BAD_STATE;
               elsif store.Surfaces (SurfaceIndex (idx)).serial = Unsigned_64'Last then
                  discardOffered (from);
                  replyMsg.words (0) := UI_ERR_BAD_STATE;
               else
                  -- Acquire the new buffer BEFORE releasing the old one.
                  -- Failed validation/acquisition leaves the old attachment intact.
                  acquireSourceLoan
                    (from, DP.Byte_Length (decoded.Value.Layout),
                     mapped, Loan, Acquisition, Replace_Surface => idx);
                  if Acquisition /= DP.Success then
                     replyMsg.words (0) := DP.Status_Code'Enum_Rep (Acquisition);
                  else
                     releaseSurfaceBuffer (store.Surfaces (SurfaceIndex (idx)));
                     store.Surfaces (SurfaceIndex (idx)).bufferLoan := Loan;
                     store.Surfaces (SurfaceIndex (idx)).bufferId := decoded.Value.Buffer_Id;
                     store.Surfaces (SurfaceIndex (idx)).bufferAddr := mapped;
                     store.Surfaces (SurfaceIndex (idx)).bufferW :=
                       Natural (decoded.Value.Layout.Width);
                     store.Surfaces (SurfaceIndex (idx)).bufferH :=
                       Natural (decoded.Value.Layout.Height);
                     store.Surfaces (SurfaceIndex (idx)).bufferPitch := decoded.Value.Layout.Pitch;
                     store.Surfaces (SurfaceIndex (idx)).bufferFormat := PIXEL_FORMAT_BGRA8888;
                     store.Surfaces (SurfaceIndex (idx)).bufferAttached := True;
                     store.Surfaces (SurfaceIndex (idx)).dirty := True;
                     store.Surfaces (SurfaceIndex (idx)).serial :=
                       store.Surfaces (SurfaceIndex (idx)).serial + 1;
                     noteContentChange (store.Surfaces (SurfaceIndex (idx)),
                       bufferRows (store.Surfaces (SurfaceIndex (idx)).bufferH));
                     replyMsg.words (0) := UI_OK;
                     scheduleRedrawRect
                       (inflateRect
                          (surfaceRect (store.Surfaces (SurfaceIndex (idx))), 4));
                  end if;
               end if;
            end;

         when OP_SURFACE_PRESENT =>
            replyMsg.tag := (label  => OP_SURFACE_PRESENT,
                             length => 1,
                             protocol  => 0, ipc => <>,
                             reserved  => 0);
            declare
               Status : DP.Status_Code;
            begin
               --  A zero name never resolves (DP.Surface_Access).
               if request.words (0) = 0 then
                  Status := DP.Bad_Object;
               else
                  presentAttached
                    (from, (DP.Live_Surface_Name (request.words (0)), present.Value.Area), Status);
               end if;
               replyMsg.words (0) := DP.Status_Code'Enum_Rep (Status);
            end;

         when OP_SURFACE_DESTROY =>
            declare
               target : constant Unsigned_64 :=
                 Unsigned_64 (destruction.Value.Surface);
               idx : constant Integer := findSurface (target);
               result : DP.Status_Code;
            begin
               if idx < 0 then
                  result := DP.Bad_Object;
               elsif store.Surfaces (SurfaceIndex (idx)).owner /= from then
                  result := DP.Denied;
               else
                  if pointerSurfaceId = target then
                     pointerSurfaceId := 0;
                  end if;
                  if dragSurfaceId = target then
                     endDrag;
                  end if;
                  clearInputForTarget (target);
                  noteSurfaceEnded (store.Surfaces (SurfaceIndex (idx)), Client_Destroyed);
                  releaseSurfaceBuffer (store.Surfaces (SurfaceIndex (idx)));
                  retireSurfaceSource (store.Surfaces (SurfaceIndex (idx)));
                  store.Surfaces (SurfaceIndex (idx)) := (others => <>);
                  if focusSurface = target then
                     -- Select after removal, before accepting more input.
                     -- The full redraw below includes old/new titlebar state.
                     declare Focus_Damage : Rect := (others => 0); begin
                        focusTopmostVisibleWindow (Focus_Damage);
                     end;
                  end if;
                  result := DP.Success;
                  if anySurfaceUsed then
                     scheduleRedraw;
                  else
                     releaseDisplayBuffer;
                  end if;
               end if;
               replyMsg := CuBit.Desktop_Messages.From_Wire
                 (DP.Encode_Status (DP.Destroy_Surface, result));
            end;

         when OP_INPUT_POLL | OP_INPUT_WAIT =>
            replyMsg.tag := (label  => request.tag.label,
                             length => 4,
                             protocol  => 0, ipc => <>,
                             reserved  => 0);
            declare
               found : Boolean;
               event : PendingInput;
               target : constant Unsigned_64 := Unsigned_64 (inputRequest.Value.Surface);
               afterSerial : constant Unsigned_64 := inputRequest.Value.After_Serial;
               deadline : constant Unsigned_64 :=
                 (if inputRequest.Value.Kind = DP.Wait_Input then inputRequest.Value.Deadline else 0);
               channelSlot : constant Integer := findInputChannel (target);
            begin
               --  Admission checked the complete request and authenticated
               --  owner before any dequeue or saved-reply state mutation.
               dequeueInput (target, afterSerial, found, event);
               if found then
                  if hasInputAfter (target, event.serial) then
                     replyMsg.tag.protocol := INPUT_REPLY_MORE_PENDING;
                  end if;
                  replyMsg.words (0) := event.kind;
                  replyMsg.words (1) := event.serial;
                  replyMsg.words (2) := event.payload0;
                  replyMsg.words (3) := event.payload1;
               elsif request.tag.label = OP_INPUT_WAIT and then
                 (deadline = 0 or else deadline > nowMs) and then
                 channelSlot >= 0 and then
                 not store.Channels
                   (SurfaceIndex (channelSlot)).waiter.active
               then
                  declare
                     saved : constant CuBit.Handles.IPC.Saved_Reply :=
                       CuBit.Handles.IPC.Save_Reply;
                  begin
                     if saved.Saved then
                        store.Channels (SurfaceIndex (channelSlot)).waiter :=
                          (active      => True,
                           owner       => from,
                           target      => target,
                           afterSerial => afterSerial,
                           deadline    => deadline,
                           saved       => saved.Handle);
                        replyNow := False;
                     else
                        replyMsg.words (0) := INPUT_RESYNC;
                        replyMsg.words (1) := afterSerial;
                     end if;
                  end;
               else
                  replyMsg.words (0) := INPUT_NONE;
                  replyMsg.words (1) := afterSerial;
               end if;
            end;

         when OP_DESKTOP_BYE =>
            for i in store.Surfaces'Range loop
               if store.Surfaces (i).used and then store.Surfaces (i).owner = from then
                  if pointerSurfaceId = store.Surfaces (i).id then
                     pointerSurfaceId := 0;
                  end if;
                  if dragSurfaceId = store.Surfaces (i).id then
                     endDrag;
                  end if;
                  clearInputForTarget (store.Surfaces (i).id);
                  noteSurfaceEnded (store.Surfaces (i), Client_Said_Bye);
                  releaseSurfaceBuffer (store.Surfaces (i));
                  retireSurfaceSource (store.Surfaces (i));
                  store.Surfaces (i) := (others => <>);
               end if;
            end loop;
            if focusSurface /= 0 and then findSurface (focusSurface) < 0 then
               declare Focus_Damage : Rect := (others => 0); begin
                  focusTopmostVisibleWindow (Focus_Damage);
               end;
            end if;
            replyMsg := CuBit.Desktop_Messages.From_Wire
              (DP.Encode_Status (DP.Goodbye, DP.Success));
            if anySurfaceUsed then
               scheduleRedraw;
            else
               releaseDisplayBuffer;
            end if;

         when others =>
            replyMsg.tag := (label  => request.tag.label,
                             length => 1,
                             protocol  => 0, ipc => <>,
                             reserved  => 0);
            replyMsg.words (0) := UI_ERR_UNSUPPORTED;
      end case;

      if replyNow then
         if replayingDeferred then
            ignore := replyCap (answeringDeferred, replyMsg);
         else
            ignore := reply (from, replyMsg);
         end if;
      end if;
   end handleRequest;

   --  Desktop's start is done: answer the windows asked for meanwhile.
   procedure answerDeferredCreates is
   begin
      desktopStarted := True;
      for D of deferredCreates loop
         if D.Used then
            replayingDeferred := True;
            answeringDeferred := D.Saved;
            debugPrint ("desktop: a window asked for during the start is created now (process" &
                        Unsigned_64'Image (CuBit.Messages.To_Word (D.From)) & ")" & LF);
            handleRequest (D.From, D.Request);
            replayingDeferred := False;
            answeringDeferred := CuBit.Handles.No_Reply;
            D := (others => <>);
         end if;
      end loop;
   end answerDeferredCreates;

   procedure closeClipboardMenu (damage : in out Rect) is
   begin
      if clipboardMenuOpen then
         clipboardMenuOpen := False;
         damage := unionRect (damage, inflateRect (clipboardMenuRect, 4));
      end if;
   end closeClipboardMenu;

   procedure toggleClipboardMenu (damage : in out Rect) is
      ignore : Boolean;
   begin
      if clipboardMenuOpen then
         closeClipboardMenu (damage);
         return;
      end if;
      if launchMenuOpen then
         launchMenuOpen := False;
         damage := unionRect (damage, inflateRect (unionRect (launchButtonRect, launchMenuArea), 4));
      end if;
      closeDeskbarPanel (damage);
      closeGroupList (damage);
      ignore := Desktop_Clipboard.Expire (nowMs);
      clipboardMenu := (others => <>);
      reloadClipboardMenu;
      releaseHeldSurfaceKeys;
      clipboardMenuOpen := True;
      damage := unionRect (damage, inflateRect (clipboardMenuRect, 4));
      debugPrint ("desktop: clipboard manager open entries=" &
                  clipboardMenu.Count'Image & LF);
   end toggleClipboardMenu;

   --  Paste the chosen entry into the focused app exactly as its own Ctrl+V
   --  would: the entry becomes current, the surface gets a paste ticket and
   --  the chord is delivered to it.
   procedure clipboardPasteChosen (slot : Clipboard_Store.Slot_Index) is
      done : Boolean;
   begin
      Desktop_Clipboard.Paste_From_Manager (slot, focusSurface, nowMs, done);
      if done and then focusSurface /= 0 then
         enqueueInput (INPUT_KEY_DOWN, focusSurface, UIK.Wire_Word_Of (UIK.V), UIK.WIRE_CTRL);
         enqueueInput (INPUT_KEY_UP, focusSurface, UIK.Wire_Word_Of (UIK.V), UIK.WIRE_CTRL);
         debugPrint ("desktop: clipboard manager paste" & LF);
      end if;
   end clipboardPasteChosen;

   procedure handleClipboardMenuKey (pressed : UIK.Key; damage : in out Rect) is
      package CM renames Clipboard_Menu;
      result : CM.Action := CM.Nothing;
      slot : Clipboard_Store.Slot_Count := 0;
      digit : CM.Digit_Value := 1;
      use type CM.Action;
   begin
      case pressed is
         when UIK.Up =>
            CM.Press (clipboardMenu, CM.Up, digit, result, slot);
         when UIK.Down =>
            CM.Press (clipboardMenu, CM.Down, digit, result, slot);
         when UIK.Home =>
            CM.Press (clipboardMenu, CM.Home, digit, result, slot);
         when UIK.End_Key =>
            CM.Press (clipboardMenu, CM.Last, digit, result, slot);
         when UIK.Enter | UIK.Keypad_Enter =>
            CM.Press (clipboardMenu, CM.Enter, digit, result, slot);
         when UIK.P =>
            CM.Press (clipboardMenu, CM.Pin, digit, result, slot);
         when UIK.Delete =>
            CM.Press (clipboardMenu,
                      (if desktopShiftDown then CM.Clear else CM.Delete),
                      digit, result, slot);
         when UIK.Escape =>
            CM.Press (clipboardMenu, CM.Escape, digit, result, slot);
         when UIK.Digit_1 .. UIK.Digit_9 =>
            digit := CM.Digit_Value (UIK.Key'Pos (pressed) - UIK.Key'Pos (UIK.Digit_1) + 1);
            CM.Press (clipboardMenu, CM.Number, digit, result, slot);
         when others =>
            null;
      end case;
      damage := unionRect (damage, inflateRect (clipboardMenuRect, 4));
      case result is
         when CM.Nothing => null;
         when CM.Close => closeClipboardMenu (damage);
         when CM.Paste =>
            closeClipboardMenu (damage);
            clipboardPasteChosen (slot);
         when CM.Toggle_Pin =>
            Desktop_Clipboard.Toggle_Pin (slot);
            reloadClipboardMenu;
         when CM.Remove =>
            Desktop_Clipboard.Delete (slot);
            reloadClipboardMenu;
         when CM.Remove_All =>
            Desktop_Clipboard.Clear;
            reloadClipboardMenu;
      end case;
   end handleClipboardMenuKey;

   function shouldExitKey (key : UIK.Key; release : Boolean) return Boolean is
   begin
      return (not release) and then key in UIK.Escape | UIK.Q;
   end shouldExitKey;

   function shouldCycleFocusKey (key : UIK.Key; release : Boolean) return Boolean is
   begin
      --  Modifiers are now tracked. Plain Tab belongs to widget navigation.
      return (not release) and then desktopAltDown and then key = UIK.Tab;
   end shouldCycleFocusKey;

   function keyChar (code : Unsigned_8) return Character is
      pos : Unsigned_8 := 0;
      ch  : Character := Character'Val (0);
   begin
      if code > scancodeNormal'Last then
         return Character'Val (0);
      end if;

      ch := Character'Val (scancodeNormal (code));
      if ch >= 'a' and then ch <= 'z' then
         if desktopShiftDown xor desktopCapsLockOn then
            return Character'Val
              (Character'Pos (ch) - Character'Pos ('a') + Character'Pos ('A'));
         else
            return ch;
         end if;
      elsif desktopShiftDown then
         pos := scancodeShifted (code);
      else
         pos := scancodeNormal (code);
      end if;

      return Character'Val (pos);
   end keyChar;

   procedure ensureSpawnGrant is
      grantOk : Boolean;
   begin
      if spawnGrantReady then
         return;
      end if;

      CuBit.Handles.Control.Bind_Launch_Notices
        (Desktop_Endpoints.Process_Manager, With_Wake => True);
      CuBit.Memory_Loans.Create_Mapped (1, spawnLoan, grantOk);

      if grantOk then
         spawnGrantReady := True;
      else
         debugPrint ("desktop: spawn loan buffer failed" & LF);
      end if;
   end ensureSpawnGrant;

   procedure trySpawnApplication
     (name         : String;
      label        : String;
      targetDomain : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain)
   is
      msg : Message := NULL_MESSAGE;
      New_Token : Unsigned_64;
      Accepted, Released : Boolean;
      len : constant Natural := name'Length;
   begin
      --  Every launch that does not go out says why (BUG-008).
      checkLaunchDeadline;
      if CR.Faulted (launchRequest) then
         abandonLaunch (Answerable => True, Released => Released);
      end if;
      if CR.Busy (launchRequest) then
         debugPrint ("desktop: launch of " & name & " not sent: token=" &
           Decimal (CR.Token (launchRequest)) & " has no answer yet" & LF);
         postLaunchProblem (label, Desktop_Launch_Notice.Still_Starting,
                            launchLabel (1 .. launchLabelLength));
         return;
      elsif not CR.Available (launchRequest) then
         debugPrint ("desktop: launch of " & name & " not sent: no request free" & LF);
         postLaunchProblem (label, Desktop_Launch_Notice.Not_Sent);
         return;
      end if;
      if len = 0 or else len > 255 then
         debugPrint ("desktop: launch not sent: program name length" & Natural'Image (len) & LF);
         postLaunchProblem (label, Desktop_Launch_Notice.Not_Sent);
         return;
      end if;

      ensureSpawnGrant;
      if not spawnGrantReady then
         postLaunchProblem (label, Desktop_Launch_Notice.Not_Sent);
         return;
      end if;

      declare
         buf : array (0 .. 4095) of Unsigned_8 with
            Import, Address => spawnLoan.Base;
      begin
         for i in 0 .. len - 1 loop
            buf (i) := Unsigned_8
              (Character'Pos (name (name'First + i)));
         end loop;
      end;

      msg.tag := (label  => CuBit.Launch_Arguments.Launch_Operation,
                  length => CuBit.Launch_Arguments.Launch_Request_Words,
                  protocol  => 0, ipc => <>,
                  reserved  => 0);
      msg.words (0) :=
        (if targetDomain /= Domain_Identities.No_Domain
         then Domain_Identities.To_Word (targetDomain)
         else 1);
      msg.words (1) := Unsigned_64 (len);
      msg.words (2) := 0;
      msg.words (3) := CuBit.Launch_Grants.Request_Word (0);
      CR.Allocate (requestSequence, New_Token);
      CR.Begin_Request (launchRequest, New_Token, Accepted);
      if not Accepted then
         debugPrint ("desktop: launch identifiers exhausted" & LF);
         postLaunchProblem (label, Desktop_Launch_Notice.Not_Sent);
         return;
      end if;
      launchName (1 .. len) := name;
      launchNameLength := len;
      launchLabelLength := Natural'Min (label'Length, Desktop_Launch_Notice.Maximum_Name);
      launchLabel (1 .. launchLabelLength) :=
        label (label'First .. label'First + launchLabelLength - 1);
      launchInputAnnounced := False;
      launchSubmittedMs := nowMs;
      debugPrint ("desktop: launch submitted token=" & Decimal (New_Token) &
        " program=" & name & LF);
      if Desktop_Procmgr_Worker.Ready and then not Desktop_Procmgr_Worker.Launch_Busy then
         declare
            Submitted : Boolean;
         begin
            Desktop_Procmgr_Worker.Request_Launch (New_Token, name, msg, Submitted);
            if Submitted then
               return;
            end if;
         end;
      end if;
      declare
         Tag : constant MessageTag :=
           CuBit.Memory_Loans.Call_Lending
             (Desktop_Endpoints.Launch, msg, spawnLoan, Writable => False,
              Deadline => Deadline_After (5_000));
      begin
         collectLaunch (New_Token, Tag /= NULL_TAG, msg);
      end;
   end trySpawnApplication;

   procedure Apply_Arrangement (damage : in out Rect) is
      Candidate : constant DL.Layout := settingsView.Pending_Layout;
      Width, Height : Natural := 0;
      Layout : DP.Buffer_Layout;
      Pointer : DL.Pointer_Position;
      Choice : DL.Primary_Selection;
      use type DG.UI_Scale, DG.Scale_Component, DG.Orientation, DL.Named_Display_ID;
      function Translate (Value : Natural; Old_Origin, New_Origin : DG.Output_Origin;
                          Extent, Object_Extent : Natural) return Natural is
         Low : constant Integer := Integer (New_Origin);
         High : constant Integer := Low + Integer'Max (0, Integer (Extent) - Integer (Object_Extent));
      begin
         return Natural (Integer'Max (Low, Integer'Min (High,
           Integer (Value) - Integer (Old_Origin) + Low)));
      end Translate;
   begin
      settingsView.Layout_Status := Desktop_Settings.Rejected;
      -- Logical layout changes do not write or resize the retained targets.
      -- Keep accepting them while draining; reopening restores this layout.
      if not backBufferReady or else Candidate.Count /= desktopLayout.Count or else
        Candidate.Count = 0 or else DL.Validate (Candidate).Status /= DL.Accepted
      then return; end if;
      Choice := DL.Select_Primary
        (Candidate, settingsView.Pending_Primary, Policy => DL.Apply_Primary_Preference);
      if not Choice.Available or else Choice.Display /= settingsView.Pending_Primary then
         return;
      end if;
      -- Mode/identity/rotation are unchanged. Scale affects logical composition,
      -- never scanout mode, transfer-buffer size or driver ownership.
      for I in 1 .. Candidate.Count loop
         declare
            Old : DG.Output renames desktopLayout.Items (I).Geometry;
            New_G : DG.Output renames Candidate.Items (I).Geometry;
            B : constant DG.Logical_Rectangle := DG.Bounds (New_G);
         begin
            if Candidate.Items (I).Display /= desktopLayout.Items (I).Display or
              Old.Width /= New_G.Width or Old.Height /= New_G.Height or
              Old.Rotation /= New_G.Rotation or
              New_G.Scale.Numerator < New_G.Scale.Denominator or
              New_G.X < 0 or New_G.Y < 0
            then return; end if;
            if Old.Scale /= New_G.Scale and then
              (B.Right - B.Left < CuBit.Display_Arrangement.Minimum_Width or
               B.Bottom - B.Top < CuBit.Display_Arrangement.Minimum_Height)
            then return; end if;
            Width := Natural'Max (Width, Natural (B.Right));
            Height := Natural'Max (Height, Natural (B.Bottom));
         end;
      end loop;
      if Width not in 1 .. Natural (DP.Positive_Extent'Last) or
         Height not in 1 .. Natural (DP.Positive_Extent'Last)
      then return; end if;
      Layout := (DP.Positive_Extent (Width), DP.Positive_Extent (Height), Width * 4);
      if nativeScene then
         if not Compositor_Workspace.Valid (Width, Height) then return; end if;
      elsif not DP.Valid_Layout (Layout) or else DP.Byte_Length (Layout) > Unsigned_64 (sceneCapacityBytes) then
         return;
      end if;

      restoreCursorOverlay;
      Pointer := DL.Confine (desktopLayout,
        (DG.Logical_Coordinate (cursorX), DG.Logical_Coordinate (cursorY)));
      -- Keep each title bar (and minimized/maximized restore position) on its
      -- existing monitor. Scale changes may shrink their logical work area;
      -- use the usual configure path when an existing client needs resizing.
      for S of store.Surfaces loop
         if S.used and then (S.flags and SURFACE_FLAG_WINDOW) /= 0 then
            declare
               Owner : constant DL.Pointer_Position := DL.Confine (desktopLayout,
                 (DG.Logical_Coordinate (S.x + Natural'Min (S.w / 2, 64)),
                  DG.Logical_Coordinate (S.y + Natural'Min (S.h / 2, 12))));
               Old : DG.Output renames desktopLayout.Items (Owner.Screen).Geometry;
               New_G : DG.Output renames Candidate.Items (Owner.Screen).Geometry;
               B : constant Rect := logicalBounds (New_G);
               Work_Height : constant Natural := B.h -
                 (if Owner.Screen = Choice.Index then
                     Natural'Min (B.h, TASKBAR_H) else 0);
            begin
               if Old.Scale /= New_G.Scale and not S.maximized then
                  declare
                     W : Natural := Natural'Min (S.w, B.w);
                     H : Natural := Natural'Min (S.h, Work_Height);
                  begin
                     clampSurfaceSize (S, W, H);
                     if W /= S.w or H /= S.h then
                        S.w := W; S.h := H; S.serial := S.serial + 1;
                        if S.owner /= No_Process then
                           queueConfigure (S.id, Unsigned_64 (W), Unsigned_64 (H));
                        end if;
                     end if;
                  end;
               end if;
               S.x := Translate (S.x, Old.X, New_G.X, B.w, S.w);
               S.y := Translate (S.y, Old.Y, New_G.Y, Work_Height, Natural'Min (S.h, Work_Height));
               S.restoreX := Translate (S.restoreX, Old.X, New_G.X, B.w, S.restoreW);
               S.restoreY := Translate (S.restoreY, Old.Y, New_G.Y, Work_Height, Natural'Min (S.restoreH, TITLE_HEIGHT));
               S.dirty := True;
            end;
         elsif S.used and then (S.flags and SURFACE_FLAG_SHELL) /= 0 then
            S.x := 0; S.y := 0; S.w := Width; S.h := Height;
         end if;
      end loop;
      cursorX := Translate (cursorX, desktopLayout.Items (Pointer.Screen).Geometry.X,
        Candidate.Items (Pointer.Screen).Geometry.X, logicalBounds (Candidate.Items (Pointer.Screen).Geometry).w, 1);
      cursorY := Translate (cursorY, desktopLayout.Items (Pointer.Screen).Geometry.Y,
        Candidate.Items (Pointer.Screen).Geometry.Y, logicalBounds (Candidate.Items (Pointer.Screen).Geometry).h, 1);
      directOutput := False;
      backBufferAddr := privateSceneAddr;
      fbWidth := Width; fbHeight := Height; fbPitch := Compositor_Workspace.Pitch (Width);
      desktopLayout := Candidate;
      syncPointerPlane;
      primaryOutput := Output_Index (Choice.Index - 1);
      preferredPrimary := Choice.Display;
      for Output in Output_Index loop
         if presentations (Output).Enabled then
            presentations (Output).Geometry := Candidate.Items (Natural (Output) + 1).Geometry;
         end if;
      end loop;
      -- A primary change changes work areas, not client ownership or restore
      -- placement. Resize maximized windows in place without unmaximizing them.
      for S of store.Surfaces loop
         if S.used and then (S.flags and SURFACE_FLAG_WINDOW) /= 0 and then S.maximized then
            declare
               Area : constant Rect := windowWorkArea (surfaceRect (S));
               W : Natural := Area.w;
               H : Natural := Area.h;
            begin
               clampSurfaceSize (S, W, H);
               S.x := Area.x; S.y := Area.y;
               if S.w /= W or S.h /= H then
                  S.w := W; S.h := H;
                  S.serial := S.serial + 1;
                  if S.owner /= No_Process then
                     queueConfigure (S.id, Unsigned_64 (W), Unsigned_64 (H));
                  end if;
               end if;
            end;
         end if;
      end loop;
      for Output in Output_Index loop
         if presentations (Output).Enabled then
            -- In-flight transfers remain immutable. Queue a full replacement
            -- in output-local coordinates for after their matching completion.
            presentations (Output).Repaint := RP.Open ((0, 0,
              Natural (presentations (Output).Geometry.Width), Natural (presentations (Output).Geometry.Height)));
            Compositor_Damage.Clear (presentations (Output).Damage);
            addOutputDamage (presentations (Output).Damage, (0, 0,
              Natural (presentations (Output).Geometry.Width), Natural (presentations (Output).Geometry.Height)));
         end if;
      end loop;
      dragBaseReady := False;
      cursorSaveValid := False;
      cursorPresentPending := False;
      launchMenuOpen := False;
      deskbarPanelOpen := False;
      groupListOpen := False;
      clipboardMenuOpen := False;
      settingsView.Applied_Layout := Candidate;
      settingsView.Applied_Primary := Choice.Display;
      settingsView.Dragging := False;
      settingsView.Layout_Status := Desktop_Settings.Session_Only;
      --  desktop.display.scale: Auto, or the user's choice (the primary
      --  output's scale), for the next session too.
      declare
         use all type CuBit.Settings.Change_Outcome;
         Wanted : constant Desktop_Display_Scale_Settings.Preference :=
           (if settingsView.Pending_Auto then Desktop_Display_Scale_Settings.Default
            else (Auto => False, Scale => Candidate.Items (Choice.Index).Geometry.Scale));
         Text : constant String := Desktop_Display_Scale_Settings.Encode (Wanted);
         Status : CuBit.Settings.Change_Outcome;
      begin
         Startup.Settings.Desktop_Display_Scale.Write (Wanted, Status);
         displayScale := Wanted;
         settingsView.Applied_Auto := settingsView.Pending_Auto;
         if Status = Done then
            settingsView.Layout_Status := Desktop_Settings.Saved_In_Config;
         end if;
         debugPrint ("desktop: display scale " & Text & LF);
      end;
      damage := (0, 0, fbWidth, fbHeight);
      scheduleRedraw;
      debugPrint ("desktop: arrangement applied" & LF);
      debugPrint ("desktop: primary display" & Choice.Display'Image & LF);
      for I in 1 .. Candidate.Count loop
         debugPrint ("desktop: display" & I'Image & " origin" &
           Candidate.Items (I).Geometry.X'Image & "," & Candidate.Items (I).Geometry.Y'Image & LF);
         debugPrint ("desktop: display" & I'Image & " scale" &
           Candidate.Items (I).Geometry.Scale.Numerator'Image & "/" &
           Candidate.Items (I).Geometry.Scale.Denominator'Image & LF);
      end loop;
   end Apply_Arrangement;

   procedure Apply_Appearance (damage : in out Rect) is
      Text : constant String := Desktop_Appearance_Settings.Encode (settingsView.Pending);
      Status : CuBit.Settings.Change_Outcome;
      use all type CuBit.Settings.Change_Outcome;
   begin
      if themeRevision = Unsigned_64'Last then return; end if;
      appearance := settingsView.Pending;
      Load_Theme;
      themeRevision := themeRevision + 1;
      Startup.Settings.Desktop_Appearance_V2.Write (settingsView.Pending, Status);
      settingsView.Applied := appearance;
      settingsView.Status := (if Status = Done then Desktop_Settings.Saved_In_Config
                              else Desktop_Settings.Session_Only);
      dragBaseReady := False;
      damage := (0, 0, fbWidth, fbHeight);
      for S of store.Surfaces loop
         if S.used and then S.owner /= No_Process then
            queueConfigure (S.id, Unsigned_64 (S.w), Unsigned_64 (S.h));
         end if;
      end loop;
      debugPrint ("desktop: appearance applied " & Text & LF);
   end Apply_Appearance;

   --  Settings > Date & Time: clock.time-zone, which the clock service reads
   --  for every snapshot (the Deskbar clock follows on its next update).
   procedure Apply_Time_Zone is
      Saved : Boolean;
   begin
      Desktop_Time_Zone_Setting.Store (settingsView.Pending_Zone, Saved);
      if Saved then
         settingsView.Applied_Zone := settingsView.Pending_Zone;
      end if;
      settingsView.Zone_Status := (if Saved then Desktop_Settings.Saved_In_Config else Desktop_Settings.Rejected);
      debugPrint ("desktop: time zone " & Time_Zones.Name (settingsView.Pending_Zone) &
                  (if Saved then " saved in Config" else " refused by Config") & LF);
   end Apply_Time_Zone;

   --  Settings > Power: apply the selected CPU performance profile via power.svc
   --  and persist power.profile in config.svc so power.svc restores it at boot.
   procedure Apply_Power_Profile is
      Status : Desktop_Settings.Power_Save_Status;
      Save_Outcome : CuBit.Settings.Change_Outcome;
      use type Desktop_Settings.Power_Save_Status;
      Profile_Text : constant String :=
        (case settingsView.Pending_Profile is
           when Desktop_Settings.Efficiency  => "efficiency",
           when Desktop_Settings.Balanced    => "balanced",
           when Desktop_Settings.Performance => "performance");
   begin
      Desktop_CPU_Power.Set_Profile (settingsView.Pending_Profile, Status);
      settingsView.Power_Status := Status;
      if Status = Desktop_Settings.Power_Applied then
         settingsView.Applied_Profile := settingsView.Pending_Profile;
      end if;
      if Status in Desktop_Settings.Power_Applied | Desktop_Settings.Power_Unavailable then
         Startup.Settings.Power_Profile.Write
           (CuBit.Settings.To_Text (Profile_Text), Save_Outcome);
      end if;
      refreshCPUPower (Sync_Pending => (Status = Desktop_Settings.Power_Applied));
   end Apply_Power_Profile;

   --  Settings > Input: apply mouse/touchpad sensitivity, scroll direction,
   --  two-finger touchpad scrolling, and keyboard auto-repeat live, and
   --  persist each preference in config.svc.
   procedure Apply_Input_Settings is
      use all type CuBit.Settings.Change_Outcome;
      O1, O2, O3, O4, O5 : CuBit.Settings.Change_Outcome;
      All_Saved : Boolean;
   begin
      inputPrefs := settingsView.Pending_Input;
      mouseRemX := 0;
      mouseRemY := 0;
      touchpadRemX := 0;
      touchpadRemY := 0;
      keyRepeatSettings :=
        (Enabled       => inputPrefs.Key_Repeat_Enabled,
         Initial_Delay => KR.Delay_Ms (inputPrefs.Key_Repeat_Delay_Ms),
         Rate          => KR.Rate_Hz (inputPrefs.Key_Repeat_Rate_Hz));
      if not keyRepeatSettings.Enabled then
         KR.Cancel (keyRepeat);
      end if;
      Startup.Settings.Desktop_Input_Mouse_Sensitivity.Write
        (CuBit.Settings.To_Text (Decimal (Unsigned_64 (inputPrefs.Mouse_Sensitivity))), O1);
      Startup.Settings.Desktop_Input_Touchpad_Sensitivity.Write
        (CuBit.Settings.To_Text (Decimal (Unsigned_64 (inputPrefs.Touchpad_Sensitivity))), O2);
      Startup.Settings.Desktop_Input_Invert_Scroll.Write
        (CuBit.Settings.To_Text ((if inputPrefs.Invert_Scroll then "true" else "false")), O3);
      Startup.Settings.Desktop_Input_Two_Finger_Scroll.Write
        (CuBit.Settings.To_Text ((if inputPrefs.Two_Finger_Scroll then "true" else "false")), O4);
      Startup.Settings.Desktop_Input_Key_Repeat.Write (keyRepeatSettings, O5);
      All_Saved := O1 = Done and then O2 = Done and then O3 = Done and then O4 = Done and then O5 = Done;
      settingsView.Applied_Input := inputPrefs;
      settingsView.Input_Status :=
        (if All_Saved then Desktop_Settings.Saved_In_Config else Desktop_Settings.Session_Only);
      debugPrint ("desktop: input applied mouse=" & Decimal (Unsigned_64 (inputPrefs.Mouse_Sensitivity)) &
                  "% touchpad=" & Decimal (Unsigned_64 (inputPrefs.Touchpad_Sensitivity)) &
                  "% invert_scroll=" & (if inputPrefs.Invert_Scroll then "on" else "off") &
                  " two_finger_scroll=" & (if inputPrefs.Two_Finger_Scroll then "on" else "off") &
                  " key_repeat=" & (if inputPrefs.Key_Repeat_Enabled then "on" else "off") &
                  " delay_ms=" & Decimal (Unsigned_64 (inputPrefs.Key_Repeat_Delay_Ms)) &
                  " rate_hz=" & Decimal (Unsigned_64 (inputPrefs.Key_Repeat_Rate_Hz)) & LF);
   end Apply_Input_Settings;

   --  Apply the Settings page on show (Index: the Settings window).
   procedure Apply_Settings_Page (Index : SurfaceIndex; damage : in out Rect) is
   begin
      case settingsView.Current_Page is
         when Desktop_Settings.Appearance => Apply_Appearance (damage);
         when Desktop_Settings.Displays => Apply_Arrangement (damage);
         when Desktop_Settings.Input =>
            Apply_Input_Settings;
            damage := unionRect (damage, surfaceRect (store.Surfaces (Index)));
         when Desktop_Settings.Date_Time =>
            Apply_Time_Zone;
            damage := unionRect (damage, surfaceRect (store.Surfaces (Index)));
         when Desktop_Settings.Monitor =>
            applyMonitorChoice;
            damage := unionRect (damage, surfaceRect (store.Surfaces (Index)));
         when Desktop_Settings.Power =>
            Apply_Power_Profile;
            damage := unionRect (damage, surfaceRect (store.Surfaces (Index)));
         when Desktop_Settings.Security =>
            declare
               Act : constant Desktop_Settings.Security_Action := settingsView.Pending_Security_Action;
            begin
               settingsView.Pending_Security_Action := Desktop_Settings.Sec_No_Action;
               case Act is
                  when Desktop_Settings.Sec_Init_Builder_Key =>
                     Desktop_Snapshots.Init_Builder_Key (settingsView);
                     damage := unionRect (damage, surfaceRect (store.Surfaces (Index)));
                  when Desktop_Settings.Sec_Pair_OS_Seal | Desktop_Settings.Sec_No_Action =>
                     openOSSealPair;
                     damage := unionRect (damage, primaryBounds);
               end case;
            end;
         when Desktop_Settings.Snapshots =>
            declare
               Snap_Changed : Boolean := False;
            begin
               Desktop_Snapshots.Handle_Action (settingsView, Snap_Changed);
               if Snap_Changed then
                  damage := unionRect (damage, surfaceRect (store.Surfaces (Index)));
               end if;
            end;
      end case;
   end Apply_Settings_Page;

   --  UI-035: the wheel over Settings scrolls the list under the pointer.
   procedure Settings_Wheel (Index : SurfaceIndex; Notches : Integer; damage : in out Rect) is
      Bounds : constant Rect := clientRect (store.Surfaces (Index));
      Before : constant Desktop_Settings.State := settingsView;
      use type Desktop_Settings.State;
   begin
      Desktop_Settings.Wheel (settingsView, (Bounds.x, Bounds.y, Bounds.w, Bounds.h), cursorX, cursorY, Notches);
      if Before /= settingsView then
         damage := unionRect (damage, Bounds);
      end if;
   end Settings_Wheel;

   procedure Settings_Pointer (Index : SurfaceIndex; Down, Pressed, Released : Boolean;
                               damage : in out Rect) is
      Bounds : constant Rect := clientRect (store.Surfaces (Index));
      Before : constant Desktop_Settings.State := settingsView;
      Apply : Boolean;
      use type Desktop_Settings.State;
   begin
      Desktop_Settings.Pointer (settingsView, (Bounds.x, Bounds.y, Bounds.w, Bounds.h),
        (cursorX, cursorY, Down, Pressed, Released, True), Apply);
      if Before.Current_Page /= Desktop_Settings.Power
        and then settingsView.Current_Page = Desktop_Settings.Power
      then
         refreshCPUPower (Sync_Pending => True);
      end if;
      if Apply then
         Apply_Settings_Page (Index, damage);
      elsif Before /= settingsView then damage := unionRect (damage, Bounds);
      end if;
   end Settings_Pointer;

   function handleInternalKey
     (key : UIK.Key; release : Boolean; damage : in out Rect)
      return Boolean
   is
      idx : constant Integer := findSurface (focusSurface);
   begin
      if idx < 0 then
         return False;
      end if;

      if store.Surfaces (SurfaceIndex (idx)).owner /= No_Process then
         return False;
      end if;

      case store.Surfaces (SurfaceIndex (idx)).appKind is
         when APP_SETTINGS =>
            if not release then
               declare
                  Apply : Boolean;
                  Prev_Page : constant Desktop_Settings.Page := settingsView.Current_Page;
               begin
                  declare
                     Client : constant Rect := clientRect (store.Surfaces (SurfaceIndex (idx)));
                  begin
                     --  Keys page by the rows the window's lists show now.
                     Desktop_Settings.Place (settingsView, (Client.x, Client.y, Client.w, Client.h));
                  end;
                  Desktop_Settings.Key (settingsView, key, desktopShiftDown, Apply);
                  if Prev_Page /= Desktop_Settings.Power
                    and then settingsView.Current_Page = Desktop_Settings.Power
                  then
                     refreshCPUPower (Sync_Pending => True);
                  end if;
                  if Apply then
                     Apply_Settings_Page (SurfaceIndex (idx), damage);
                  else damage := unionRect (damage, surfaceRect (store.Surfaces (SurfaceIndex (idx)))); end if;
               end;
            end if;
            return True;
         when others =>
            return False;
      end case;
   end handleInternalKey;

   function categoryConfigName
     (Group : Desktop_Launch.Category) return String
   is
      package DL_Cat renames CCL.Interfaces.Desktop_Launch;
   begin
      case Group is
         when DL_Cat.System      => return "System";
         when DL_Cat.Development => return "Development";
         when DL_Cat.Web         => return "Web";
         when DL_Cat.Games       => return "Games";
         when DL_Cat.Media       => return "Media";
         when DL_Cat.Tools       => return "Tools";
         when DL_Cat.Reference   => return "Reference";
      end case;
   end categoryConfigName;

   function resolvePreferredLaunchDomain
     (Item : Desktop_Launch.Entry_Info) return Domain_Identities.Domain_Identity
   is
      D : Domain_Identities.Domain_Identity;
   begin
      Desktop_Trust_Domains.Refresh (nowMonotonic, Force => False);
      if Desktop_Trust_Domains.Is_Guest_Active then
         return Desktop_Trust_Domains.Active_Seat_Root;
      end if;
      --  Config-driven category -> Zone routing (`trust.zone.*` categories).
      D := Desktop_Trust_Domains.Default_Zone_For_Category (categoryConfigName (Item.Group));
      if D /= Domain_Identities.No_Domain then
         return D;
      end if;
      if Desktop_Trust_Domains.Launchable_Zone_Count > 0 then
         declare
            Lbl  : Desktop_Trust_Domains.DCA.Label_Text;
            Len  : Desktop_Trust_Domains.DCA.Label_Length;
            Acc  : Unsigned_32;
            Shld : Boolean;
            pragma Unreferenced (Lbl, Len, Acc, Shld);
         begin
            Desktop_Trust_Domains.Launchable_Zone_At (1, D, Lbl, Len, Acc, Shld);
            return D;
         end;
      end if;
      return Domain_Identities.No_Domain;
   end resolvePreferredLaunchDomain;

   procedure performLaunchAction
      (action         : Launch_Action;
       damage         : in out Rect;
       overrideDomain : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain)
   is
   begin
      if action not in 1 .. launchMenu.Count then
         return;
      end if;
      declare
         item : Desktop_Launch.Entry_Info renames launchMenu.Entries (action);
         name : constant String := Desktop_Launch.Program_Of (item);
         dest : constant Domain_Identities.Domain_Identity :=
           (if overrideDomain /= Domain_Identities.No_Domain
            then overrideDomain
            else resolvePreferredLaunchDomain (item));
      begin
         case item.Kind is
            when Desktop_Launch.Internal_Settings =>
               openInternalApp (APP_SETTINGS, damage);
            when Desktop_Launch.Internal_Remote_Access =>
               if Desktop_Capture.Remote_Available then
                  Desktop_Capture.Request_Show_Window;
               else
                  debugPrint ("desktop: Remote Access is not available in this image" & LF);
                  postLaunchProblem (Desktop_Launch.Label_Of (item), Desktop_Launch_Notice.Not_Sent);
               end if;
            when Desktop_Launch.Launch_Program =>
               --  Single_Instance only blocks duplicate default launches; an
               --  explicit "Open in Zone" override starts a fresh instance in
               --  the requested Trust Domain.
               if overrideDomain = Domain_Identities.No_Domain
                 and then item.Single_Instance and then launchPids (action) /= No_Process
                 and then processAlive (launchPids (action))
               then
                  debugPrint ("desktop: " & Desktop_Launch.Label_Of (item) &
                              " is already running" & LF);
               else
                  trySpawnApplication (name, Desktop_Launch.Label_Of (item), dest);
               end if;
         end case;
      end;
   end performLaunchAction;

   --  A pointer source either moved by a displacement (PS/2 and USB mice,
   --  positive DY up) or reports where it is in desktop coordinates
   --  (tablets: absoluteTarget).
   type Pointer_Motion (Absolute : Boolean := False) is record
      case Absolute is
         when False => DX, DY : Integer := 0;
         when True  => X, Y : Natural := 0;
      end case;
   end record;

   --  An absolute pointer is bound to output zero: QEMU's first console,
   --  virtio-gpu head 0. Its normalized position names a native pixel of
   --  that output (the exact inverse of QEMU's host-pixel scaling), which
   --  maps into desktop space with the output's scale and rotation.
   function absoluteTarget (R : Absolute_Pointer.Report) return Pointer_Motion is
   begin
      if desktopLayout.Count > 0 then
         declare
            G : DG.Output renames desktopLayout.Items (1).Geometry;
            Mapped : constant DG.Point_Mapping := DG.To_Desktop
              (G, (X => DG.Pixel_Index (Absolute_Pointer.To_Pixel (R.X, Natural (G.Width))),
                   Y => DG.Pixel_Index (Absolute_Pointer.To_Pixel (R.Y, Natural (G.Height)))));
         begin
            if Mapped.Valid then
               return (Absolute => True,
                       X => Natural (DG.Logical_Coordinate'Max (0, Mapped.Value.X)),
                       Y => Natural (DG.Logical_Coordinate'Max (0, Mapped.Value.Y)));
            end if;
         end;
      end if;
      --  Before any layout: the whole framebuffer.
      return (Absolute => True,
              X => (if fbWidth > 0 then Absolute_Pointer.To_Pixel (R.X, Natural'Min (fbWidth, Absolute_Pointer.Maximum_Extent)) else 0),
              Y => (if fbHeight > 0 then Absolute_Pointer.To_Pixel (R.Y, Natural'Min (fbHeight, Absolute_Pointer.Maximum_Extent)) else 0));
   end absoluteTarget;

   function clampPointerCoord (value, maxValue : Integer) return Natural is
   begin
      if value < 0 then
         return 0;
      elsif value > maxValue then
         return Natural (maxValue);
      else
         return Natural (value);
      end if;
   end clampPointerCoord;

   function clampWindowRect (s : Surface; r : Rect) return Rect is
      ret : Rect := r;
   begin
      clampSurfaceSize (s, ret.w, ret.h);

      if ret.w > fbWidth then
         ret.w := fbWidth;
      end if;
      if ret.h > fbHeight then
         ret.h := fbHeight;
      end if;

      if ret.x + ret.w > fbWidth then
         ret.x := fbWidth - ret.w;
      end if;
      if ret.y + ret.h > fbHeight then
         ret.y := fbHeight - ret.h;
      end if;
      --  The title bar stays in its work area, above the Deskbar, where it
      --  can be grabbed (as Apply_Arrangement keeps it when outputs change).
      declare
         work : constant Rect := windowWorkArea (ret);
      begin
         if work.h >= CLIENT_INSET_TOP and then ret.y + CLIENT_INSET_TOP > work.y + work.h then
            ret.y := work.y + work.h - CLIENT_INSET_TOP;
         end if;
      end;

      return ret;
   end clampWindowRect;

   function previewRectFromPointer (s : Surface) return Rect is
      r : Rect := dragPreviewRect;
   begin
      case dragMode is
         when DRAG_MOVE =>
            if cursorX > dragOffsetX then
               r.x := cursorX - dragOffsetX;
            else
               r.x := 0;
            end if;
            if cursorY > dragOffsetY then
               r.y := cursorY - dragOffsetY;
            else
               r.y := 0;
            end if;

         when DRAG_RESIZE_E | DRAG_RESIZE_SE =>
            if cursorX > s.x + s.minW then
               r.w := cursorX - s.x;
            else
               r.w := s.minW;
            end if;

         when others =>
            null;
      end case;

      if dragMode = DRAG_RESIZE_S or else dragMode = DRAG_RESIZE_SE then
         if cursorY > s.y + s.minH then
            r.h := cursorY - s.y;
         else
            r.h := s.minH;
         end if;
      end if;

      return clampWindowRect (s, r);
   end previewRectFromPointer;

   --  The join's next step (defined with the panel's network actions).
   procedure runJoinRequest (next : DNM.Request);

   --  The load bars: the kernel's CPU-times page (CuBit.CPU_Times, a few
   --  loads, no system call) at a low rate, since it has no change event.
   --  The status button is drawn again only when a bar's filled pixels
   --  change, the open panel only when its figures do.
   procedure refreshLoad (now : Unsigned_64) is
      reading : CL.Snapshot;
      newAll : CL.Load;
      newLoads : SP.CPU_Loads := [others => CL.Unknown];
      newCount : Natural range 0 .. CL.CTP.Maximum_Processors;
      used : DLB.Percent;
      usedKnown : Boolean;
      oldTray : constant Rect := rightTrayRect;
      oldPanel : constant Rect := (if deskbarPanelOpen then panelRect else (others => 0));

      use type CL.Load, SP.CPU_Loads;

      function Pixels (L : CL.Load) return Integer is
        (if L.Known then DLB.Filled (DLB.Bar_Height, L.Busy) else -1);
   begin
      if now = Unsigned_64'Last or else now < loadDueMs then
         return;
      end if;
      loadDueMs := now + DLB.Refresh_Interval_Ms;
      CuBit.CPU_Times.Read (reading);
      newCount := Natural (reading.Count);
      newAll := CL.Aggregate (cpuReading, reading);
      for C in 0 .. newCount - 1 loop
         newLoads (C) := CL.CPU (cpuReading.CPUs (C), reading.CPUs (C));
      end loop;
      cpuReading := reading;
      usedKnown := CuBit.CPU_Times.Memory_Bytes > 0;
      used := DLB.Used_Percent (CuBit.CPU_Times.Memory_Bytes, CuBit.CPU_Times.Free_Memory_Bytes);

      if newAll.Known and then not cpuAll.Known then
         debugPrint ("desktop: status CPU bar " & countText (newAll.Busy) & "% busy over" &
                     Natural'Image (CL.Present (reading)) & " CPUs" & LF);
      end if;
      if usedKnown and then not memoryKnown then
         debugPrint ("desktop: status memory bar " & countText (used) & "% used" & LF);
      end if;
      declare
         use type DLB.Activity_Tier, Desktop_Settings.Power_Info;
         tiersChanged : Boolean := (newCount /= cpuCount) or else (newAll.Known /= cpuAll.Known);
         statusChanged : Boolean;
         panelChanged : constant Boolean :=
           newCount /= cpuCount or else newAll /= cpuAll or else newLoads /= cpuLoads
           or else usedKnown /= memoryKnown or else used /= memoryUsed;
         powerPageOpen : Boolean := False;
      begin
         if not tiersChanged then
            for C in 0 .. Natural'Min (newCount, DLB.Maximum_Grid_CPUs) - 1 loop
               if newLoads (C).Known /= cpuLoads (C).Known
                 or else (newLoads (C).Known and then
                          DLB.Tier_Of (newLoads (C).Busy) /= DLB.Tier_Of (cpuLoads (C).Busy))
               then
                  tiersChanged := True;
                  exit;
               end if;
            end loop;
         end if;
         statusChanged :=
           tiersChanged
           or else Pixels (newAll) /= Pixels (cpuAll)
           or else usedKnown /= memoryKnown
           or else (usedKnown and then
                    (DLB.Filled (DLB.Bar_Height, used) /= DLB.Filled (DLB.Bar_Height, memoryUsed)
                     or else DLB.Memory_Tier (used) /= DLB.Memory_Tier (memoryUsed)));
         cpuAll := newAll;
         cpuLoads := newLoads;
         cpuCount := newCount;
         memoryKnown := usedKnown;
         memoryUsed := used;
         if statusChanged then
            scheduleRedrawRect (unionRect (oldTray, rightTrayRect));
         end if;
         if panelChanged and then deskbarPanelOpen then
            panelDirty := True;
            scheduleRedrawRect (unionRect (oldPanel, panelRect));
         end if;
         for S of store.Surfaces loop
            if S.used and then S.appKind = APP_SETTINGS then
               powerPageOpen := (settingsView.Current_Page = Desktop_Settings.Power);
               exit;
            end if;
         end loop;
         if powerPageOpen or else now >= cpuPowerNextRefreshMs then
            declare
               prevPower : constant Desktop_Settings.Power_Info := cpuPowerInfo;
            begin
               cpuPowerNextRefreshMs := now + CPU_Power_Idle_Refresh_Ms;
               refreshCPUPower (Sync_Pending => False);
               if powerPageOpen and then cpuPowerInfo /= prevPower then
                  for S of store.Surfaces loop
                     if S.used and then S.appKind = APP_SETTINGS then
                        scheduleRedrawRect (surfaceRect (S));
                     end if;
                  end loop;
               end if;
            end;
         end if;
      end;
   end refreshLoad;

   --  The network items: watches kept submitted, reports and command
   --  results applied as they arrive, the join's next step, the open
   --  panel's scan refresh. Nothing here waits.
   procedure refreshNetwork (now : Unsigned_64) is
      wifiFresh, netFresh, have : Boolean;
      oldTray : constant Rect := rightTrayRect;
      oldPanel : constant Rect := (if deskbarPanelOpen then panelRect else (others => 0));
      changed : Boolean := False;
      next : DNM.Request;
      wifiResult : NRF.Wifi_Result;
      netResult : NRF.Net_Result;
      w : CuBit.Wifi_Report.Report;
      n : NMR.Report;
   begin
      NRF.Start (now, requestSequence);
      NRF.Take_Net (n, have, netFresh);
      if netFresh then
         netReport := n;
         netHave := have;
         changed := True;
         if addressEditor.Open and then editorInterface = 0 then
            DAE.Close (addressEditor);
         end if;
      end if;
      NRF.Take_Wifi (w, have, wifiFresh);
      if wifiFresh then
         wifiHave := have;
         if have then
            wifiReport := w;
            if CuBit.Wifi_Report.Normal (w) then
               DNM.Build_List (w, wifiNetworks, wifiNetworkCount);
            end if;
         else
            wifiReport := (others => <>);
            wifiNetworkCount := 0;
         end if;
         changed := True;
      end if;
      if (wifiFresh or else netFresh) and then wifiHave then
         DNM.Observe (wifiJoin, wifiReport, wifiAddress, now, next);
         runJoinRequest (next);
      end if;
      NRF.Take_Wifi_Result (wifiResult);
      case wifiResult.Done is
         when NRF.Store_Passphrase | NRF.Join =>
            DNM.Finished (wifiJoin, (if wifiResult.Done = NRF.Join then DNM.Join else DNM.Store_Passphrase),
                          wifiResult.Delivered, wifiResult.OK, wifiResult.Why_Not, next);
            runJoinRequest (next);
            changed := True;
         when NRF.Forget | NRF.Refresh | NRF.None =>
            null;
      end case;
      NRF.Take_Net_Result (netResult);
      if netResult.Fresh then
         DAE.Finished (addressEditor, netResult.Delivered and then netResult.OK);
         changed := True;
      end if;
      declare
         phase : constant DNM.Phase := wifiJoin.Current;
         why : constant DNM.Failure := wifiJoin.Why;
      begin
         DNM.Tick (wifiJoin, now);
         changed := changed or else phase /= wifiJoin.Current or else DNM."/=" (why, wifiJoin.Why);
      end;
      --  Queued steps once wifi.svc's command flight is free.
      if NRF.Wifi_Free and then joinPending /= DNM.Nothing then
         runJoinRequest (joinPending);
      end if;
      if NRF.Wifi_Free and then forgetPending then
         forgetPending := False;
         NRF.Forget (forgetName, requestSequence);
         changed := True;
      end if;
      if deskbarPanelOpen and then DNM.Wifi_Present (wifiHave, wifiReport) and then now /= Unsigned_64'Last
        and then now >= scanDueMs and then NRF.Wifi_Free
      then
         scanDueMs := now + Scan_Refresh_Ms;
         NRF.Refresh (requestSequence);
      end if;
      trayDueMs := loadDueMs;
      if deskbarPanelOpen and then DNM.Wifi_Present (wifiHave, wifiReport) and then scanDueMs < trayDueMs then
         trayDueMs := scanDueMs;
      end if;
      if wifiJoin.Current = DNM.Waiting_Address and then wifiJoin.Why = DNM.None
        and then wifiJoin.Since + DNM.Address_Wait_Ms < trayDueMs
      then
         trayDueMs := wifiJoin.Since + DNM.Address_Wait_Ms;
      end if;
      if changed then
         scheduleRedrawRect (unionRect (oldTray, rightTrayRect));
         if deskbarPanelOpen then
            panelDirty := True;
            scheduleRedrawRect (unionRect (oldPanel, panelRect));
         end if;
      end if;
      --  One line per presence change (headless tests read it).
      declare
         wired : constant Presence_Note :=
           (if not netHave then Hidden_No_Service
            elsif DNM.Wired_Present (netHave, netReport) then Shown else Hidden_No_Adapter);
         wifi : constant Presence_Note :=
           (if not wifiHave then Hidden_No_Service
            elsif DNM.Wifi_Present (wifiHave, wifiReport) then Shown else Hidden_No_Adapter);
         function word (p : Presence_Note) return String is
           (case p is
              when Shown => "shown",
              when Hidden_No_Adapter => "hidden (no adapter)",
              when Hidden_No_Service | Not_Logged => "hidden (no service)");
      begin
         if wired /= wiredNoted or else wifi /= wifiNoted then
            wiredNoted := wired;
            wifiNoted := wifi;
            debugPrint ("desktop: status network wired=" & word (wired) & " wifi=" & word (wifi) & LF);
         end if;
      end;
   end refreshNetwork;

   --  The Battery item (PWR-004): the first read and the watch kept
   --  submitted (Desktop_Power_Refresh); a changed summary redraws the
   --  status button and the open panel, and is one log line (headless tests
   --  read it). Nothing here waits or polls.
   procedure refreshPower (now : Unsigned_64) is
      summary : CuBit.Power_Sources.Summary;
      have, fresh : Boolean;
      oldTray : constant Rect := rightTrayRect;
      oldPanel : constant Rect := (if deskbarPanelOpen then panelRect else (others => 0));
      due : Unsigned_64;
   begin
      Desktop_Power_Refresh.Start (now, requestSequence);
      Desktop_Power_Refresh.Take (summary, have, fresh);
      if fresh then
         powerSummary := summary;
         powerHave := have;
         debugPrint ("desktop: status battery " &
                     (if not have then "hidden (no power.svc answer)"
                      elsif not Desktop_Power_Text.Shown (summary) then "hidden (no battery)"
                      else "shown: " & Desktop_Power_Text.Tooltip (summary) &
                           (if Desktop_Power_Text.Mains_Mark (summary) then " [bolt]" else "") &
                           (if Desktop_Power_Text.Low_Mark (summary) then " [low mark]" else "")) & LF);
         scheduleRedrawRect (unionRect (oldTray, rightTrayRect));
         if deskbarPanelOpen then
            panelDirty := True;
            scheduleRedrawRect (unionRect (oldPanel, panelRect));
         end if;
      end if;
      due := Desktop_Power_Refresh.Next_Due;
      if due /= 0 and then (trayDueMs = 0 or else due < trayDueMs) then
         trayDueMs := due;
      end if;
   end refreshPower;

   --  The clock and volume arrive as completions (Desktop_Status_Refresh):
   --  this only applies fresh replies and submits the next reads when due.
   procedure refreshStatus is
      stamp : CuBit.Clocks.Snapshot;
      audio : CuBit.Audio_Control.State;
      fresh : Boolean;
      nextText : String (1 .. 5) := "--:--";
      now : constant Unsigned_64 := nowMs;
      use type CuBit.Clocks.Time_Quality;
      use type CuBit.Audio_Control.State;
      function digit (v : Natural) return Character is
        (Character'Val (Character'Pos ('0') + v));
   begin
      Desktop_Status_Refresh.Take_Clock (stamp, fresh);
      if fresh and then (not clockQualityLogged or else stamp.Quality /= clockQuality) then
         clockQuality := stamp.Quality;
         clockQualityLogged := True;
         debugPrint ("desktop: clock quality " & CuBit.Clocks.Name (stamp.Quality) &
                     (if CuBit.Clocks.Is_Valid_Wall_Time (stamp.Quality) then ""
                      else " (Deskbar shows no time; see the ""clock:"" boot lines)") & LF);
      end if;
      if fresh then
         if CuBit.Clocks.Is_Valid_Wall_Time (stamp.Quality) then
            nextText := [digit (stamp.Hour / 10), digit (stamp.Hour mod 10), ':',
                         digit (stamp.Minute / 10), digit (stamp.Minute mod 10)];
            if not clockDateKnown or else clockDate.Day /= stamp.Day then
               if deskbarPanelOpen then panelDirty := True; scheduleRedrawRect (panelRect); end if;
            end if;
            clockDate := stamp;
            clockDateKnown := True;
            --  Next read at the next minute, within the regular interval.
            if now < Unsigned_64'Last - Status_Interval_Ms then
               statusDueMs := Unsigned_64'Min
                 (statusDueMs, now + Unsigned_64 (60 - stamp.Second) * 1000);
            end if;
         elsif stamp.Quality = CuBit.Clocks.Invalid_Zone then
            nextText := " TZ? ";
         end if;
         if clockText /= nextText then
            clockText := nextText;
            scheduleRedrawRect (statusRect);
            if deskbarPanelOpen then panelDirty := True; scheduleRedrawRect (panelRect); end if;
         end if;
      end if;
      declare
         confirmed, changed, answered : Boolean;
      begin
         Desktop_Status_Refresh.Take_Replacement (confirmed, changed, answered);
         if changed then
            debugPrint ("desktop: Allow app replacement " &
                        (if not answered then "not changed (procmgr refused or did not answer); "
                         else "") &
                        (if confirmed then "on" else "off") & LF);
            if deskbarPanelOpen then panelDirty := True; scheduleRedrawRect (panelRect); end if;
         end if;
      end;
      Desktop_Status_Refresh.Take_Audio (audio, fresh);
      if fresh and then audio /= masterAudio then
         declare
            oldTray : constant Rect := rightTrayRect;
         begin
            masterAudio := audio;
            --  The volume item appears or goes with the mixer.
            scheduleRedrawRect (unionRect (oldTray, rightTrayRect));
         end;
         if deskbarPanelOpen then panelDirty := True; scheduleRedrawRect (panelRect); end if;
      end if;
      declare
         ended : Boolean;
      begin
         DN.Expire_Toast (notifications, now, ended);
         if ended then scheduleRedrawRect (toastRect); end if;
      end;
      declare
         oldTray : constant Rect := rightTrayRect;
         ended : Boolean;
      begin
         Desktop_Capture.Tick (now, ended);
         if ended then scheduleRedrawRect (unionRect (oldTray, rightTrayRect)); end if;
      end;
      refreshLoad (now);
      refreshNetwork (now);
      refreshPower (now);
      if now = Unsigned_64'Last or else now < statusDueMs then return; end if;
      statusDueMs := (if now < Unsigned_64'Last - Status_Interval_Ms
                      then now + Status_Interval_Ms else Unsigned_64'Last - 1);
      Desktop_Status_Refresh.Request_Clock (requestSequence);
      Desktop_Status_Refresh.Request_Audio (requestSequence);
   end refreshStatus;

   procedure setMasterAudio (level : CuBit.Audio_Control.Percent; muted : Boolean) is
   begin
      if not masterAudio.Available or else
        (level = masterAudio.Level and then muted = masterAudio.Muted)
      then return; end if;
      --  The mixer's reply (its resulting state) redraws the status area.
      Desktop_Status_Refresh.Set_Audio (level, muted, requestSequence);
   end setMasterAudio;

   procedure stepVolume (up : Boolean) is
   begin
      setMasterAudio
        (Natural (Integer'Max (0, Integer'Min (100, Integer (masterAudio.Level) +
           (if up then Volume_Step else -Volume_Step)))), masterAudio.Muted);
   end stepVolume;

   --  Raise one window (restoring it if minimized); a press on the active
   --  window's own button minimizes it instead.
   procedure activateWindow (slot : SurfaceIndex; minimizeIfActive : Boolean; damage : in out Rect) is
      id : constant Unsigned_64 := store.Surfaces (slot).id;
      idx : Integer;
   begin
      if minimizeIfActive and then id = focusSurface and then not store.Surfaces (slot).minimized then
         minimizeSurface (slot, damage);
         return;
      end if;
      if store.Surfaces (slot).minimized then
         restoreSurface (slot, damage);
      end if;
      idx := findSurface (id);
      if idx >= 0 then
         focusAndRaiseSurface (SurfaceIndex (idx), damage);
      end if;
   end activateWindow;

   --  A task button: one window toggles; a group opens its window list.
   procedure activateTask (slot : SurfaceIndex; damage : in out Rect) is
      W : constant TG.Windows := taskWindows;
      M : constant TG.Model := taskModel (W);
      G : constant TG.Group_Count := M.Of_Window (TG.Window_Slot (slot));
   begin
      if G = 0 then
         return;
      elsif M.Groups (G).Members > 1 then
         toggleGroupList (M.Groups (G).Key, damage);
      else
         closeGroupList (damage);
         activateWindow (slot, True, damage);
      end if;
   end activateTask;

   --  The window list's row R: raise that window and close the list.
   procedure activateListRow (R : TG.Window_Rank; damage : in out Rect) is
      found : Boolean;
      slot : TG.Window_Slot;
   begin
      TG.Member_At (taskWindows, groupListKey, R, found, slot);
      closeGroupList (damage);
      if found then
         activateWindow (SurfaceIndex (slot), False, damage);
      end if;
   end activateListRow;

   ---------------------------------------------------------------------------
   --  Network actions (each submits; replies come back as completions).
   ---------------------------------------------------------------------------
   --  The join's next step, now or once wifi.svc's command flight is free.
   procedure runJoinRequest (next : DNM.Request) is
   begin
      if next = DNM.Nothing then
         return;
      elsif next = DNM.Forget then
         forgetPending := True;
         forgetName := wifiJoin.Target;
      elsif not NRF.Wifi_Free then
         joinPending := next;
      else
         joinPending := DNM.Nothing;
         case next is
            when DNM.Store_Passphrase => NRF.Store_Passphrase (wifiJoin.Target, SP.Passphrase.all, requestSequence);
            when DNM.Join             => NRF.Join (wifiJoin.Target, requestSequence);
            when DNM.Nothing | DNM.Forget => null;
         end case;
      end if;
   end runJoinRequest;

   procedure chooseNetwork (n : Positive) is
      next : DNM.Request;
   begin
      if n <= wifiNetworkCount then
         SP.Wipe_Passphrase;
         DNM.Choose (wifiJoin, wifiNetworks (n), next);
         runJoinRequest (next);
         --  A secured network asks right under its row: type there.
         if wifiJoin.Current = DNM.Entering_Passphrase then
            SP.Focus_Passphrase;
         end if;
      end if;
   end chooseNetwork;

   procedure forgetNetwork (n : Positive) is
   begin
      if n <= wifiNetworkCount and then wifiNetworks (n).Remembered then
         forgetPending := True;
         forgetName := wifiNetworks (n).Name;
         if DNM.Same (wifiJoin.Target, forgetName) then
            wifiJoin := (others => <>);
            SP.Wipe_Passphrase;
         end if;
      end if;
   end forgetNetwork;

   procedure enterPassphrase is
      next : DNM.Request;
   begin
      DNM.Passphrase_Entered (wifiJoin, CuBit.UI.Editor.Length (SP.Passphrase.all), next);
      runJoinRequest (next);
   end enterPassphrase;

   --  Open (or close) the addressing editor under interface I's row.
   procedure toggleEditor (i : Natural) is
   begin
      if i = 0 or else i > netReport.Count then
         return;
      elsif addressEditor.Open and then editorInterface = i then
         DAE.Close (addressEditor);
      else
         DAE.Open_For (addressEditor, netReport.Interfaces (i), netReport.DNS_1, netReport.DNS_2);
         SP.Load_Fields (addressEditor);
      end if;
   end toggleEditor;

   procedure applyEditor (revert : Boolean) is
      submit : Boolean;
      source : DAE.Source_Text;
      dns1, dns2 : Unsigned_32;
      changed : Boolean;
      problem : DNA.Problem;
   begin
      if revert then
         DAE.Start_Revert (addressEditor, submit);
         --  The fields show what is being put back.
         SP.Load_Fields (addressEditor);
      else
         DAE.Start_Apply (addressEditor, submit);
      end if;
      if not submit then
         return;
      end if;
      DAE.Plan (addressEditor, source, dns1, dns2, changed, problem);
      if problem = DNA.None and then source.Length > 0 and then NRF.Net_Free
        and then addressEditor.Name.Length > 0
      then
         NRF.Apply (addressEditor.Name.Text (1 .. addressEditor.Name.Length), DAE.Image (source),
                    changed, dns1, dns2, requestSequence);
      else
         DAE.Finished (addressEditor, False);
      end if;
   end applyEditor;

   --  What the user did in the panel (Desktop_Status_Panel), applied to
   --  Desktop's models; the panel is drawn again.
   procedure applyPanelActions (acts : SP.Action_List; damage : in out Rect) is
      oldPanel : constant Rect := panelRect;
   begin
      for K in 1 .. acts.Count loop
         declare
            A : SP.Action renames acts.Items (K);
         begin
            case A.Kind is
               when SP.Set_Volume => setMasterAudio (A.Level, masterAudio.Muted);
               when SP.Toggle_Mute => setMasterAudio (masterAudio.Level, not masterAudio.Muted);
               when SP.Set_Quiet => DN.Set_Quiet (notifications, A.Flag);
               when SP.Clear_Notes => DN.Clear (notifications);
               when SP.Dismiss_Note => DN.Dismiss (notifications, A.Note);
               when SP.Toggle_Editor => toggleEditor (A.Index);
               when SP.Choose_Network => chooseNetwork (A.Index);
               when SP.Forget_Network => forgetNetwork (A.Index);
               when SP.Enter_Passphrase => enterPassphrase;
               when SP.Cancel_Passphrase =>
                  DNM.Cancel (wifiJoin);
                  SP.Wipe_Passphrase;
               when SP.Choose_Method => DAE.Choose (addressEditor, A.Method);
               when SP.Field_Edited =>
                  DAE.Set_Field (addressEditor, A.Field, SP.Field_Content (A.Field));
               when SP.Apply => applyEditor (False);
               when SP.Revert => applyEditor (True);
               when SP.Close_Editor => DAE.Close (addressEditor);
               when SP.Set_Capture => Desktop_Capture.Set_Allowed (A.Flag, nowMs);
               when SP.Set_Replacement =>
                  debugPrint ("desktop: Allow app replacement switched " &
                              (if A.Flag then "on" else "off") & " (asking procmgr)" & LF);
                  Desktop_Status_Refresh.Set_Replacement (A.Flag, requestSequence);
            end case;
         end;
      end loop;
      damagePanel (damage);
      damage := unionRect (damage, unionRect (oldPanel, unionRect (panelRect, statusRect)));
   end applyPanelActions;

   --  Pointer input over the open panel (a gesture that started there):
   --  the toolkit's pass with the pointer, then its actions.
   procedure panelPointer (x, y : Natural; down, pressed, released : Boolean; damage : in out Rect) is
      r : constant Rect := panelRect;
      acts : SP.Action_List;
   begin
      SP.Pointer ((if x > r.x then x - r.x else 0), (if y > r.y then y - r.y else 0),
                  down, pressed, released);
      renderPanel (acts);
      applyPanelActions (acts, damage);
   end panelPointer;

   --  A press the Deskbar owns: the status button, the open panel or
   --  window list (a press outside closes it), or the toast (opens the
   --  panel).
   procedure deskbarPress (x, y : Natural; damage : in out Rect) is
   begin
      if not isEmpty (loadMonitorRect) and then pointInRect (x, y, loadMonitorRect) then
         if deskbarPanelOpen then
            closeDeskbarPanel (damage);
         end if;
         openSettingsPage (Desktop_Settings.Power, damage);
      elsif pointInRect (x, y, statusRect) then
         toggleDeskbarPanel (damage);
      elsif deskbarPanelOpen then
         if pointInRect (x, y, panelRect) then
            panelPointer (x, y, True, True, False, damage);
         else
            closeDeskbarPanel (damage);
         end if;
      elsif groupListOpen then
         if hitGroupListRow (x, y) /= 0 then
            activateListRow (hitGroupListRow (x, y), damage);
         else
            closeGroupList (damage);
         end if;
      elsif toastShown and then pointInRect (x, y, toastRect) then
         DN.Hide_Toast (notifications);
         openDeskbarPanel (damage);
      end if;
   end deskbarPress;

   --  Keyboard focus moves over Apps, the task buttons and the status button.
   procedure moveTaskbarFocus (forward : Boolean; damage : in out Rect) is
      count : constant TG.Group_Count := taskModel (taskWindows).Count;
   begin
      case deskbarFocus is
         when No_Focus | Apps_Focus =>
            if forward then
               if count > 0 then
                  deskbarFocus := Task_Focus;
                  deskbarFocusTask := 1;
               else
                  deskbarFocus := Status_Focus;
               end if;
            else
               deskbarFocus := Status_Focus;
            end if;
         when Task_Focus =>
            if forward then
               if deskbarFocusTask < count then
                  deskbarFocusTask := deskbarFocusTask + 1;
               else
                  deskbarFocus := Status_Focus;
               end if;
            elsif deskbarFocusTask > 1 then
               deskbarFocusTask := deskbarFocusTask - 1;
            else
               deskbarFocus := Apps_Focus;
            end if;
         when Status_Focus =>
            if forward then
               deskbarFocus := Apps_Focus;
            elsif count > 0 then
               deskbarFocus := Task_Focus;
               deskbarFocusTask := count;
            else
               deskbarFocus := Apps_Focus;
            end if;
      end case;
      damage := unionRect (damage, taskbarRect);
   end moveTaskbarFocus;

   procedure enterTaskbarFocus (damage : in out Rect) is
   begin
      closeDeskbarPanel (damage);
      closeGroupList (damage);
      releaseHeldSurfaceKeys;
      deskbarFocus := Apps_Focus;
      damage := unionRect (damage, taskbarRect);
   end enterTaskbarFocus;

   procedure leaveTaskbarFocus (damage : in out Rect) is
   begin
      if deskbarFocus /= No_Focus then
         deskbarFocus := No_Focus;
         damage := unionRect (damage, taskbarRect);
      end if;
   end leaveTaskbarFocus;


   procedure panelKey (pressed : UIK.Key; ch : Character; damage : in out Rect) is
      acts : SP.Action_List;
      handled : Boolean;
   begin
      SP.Key (pressed, ch, desktopShiftDown, acts, handled);
      if handled then
         renderPanel (acts);
         applyPanelActions (acts, damage);
      elsif pressed = UIK.Escape then
         closeDeskbarPanel (damage);
      end if;
   end panelKey;

   procedure listKey (pressed : UIK.Key; damage : in out Rect) is
      members : constant TG.Window_Count := groupListMembers;
   begin
      damage := unionRect (damage, groupListRect);
      if pressed = UIK.Escape or else members = 0 then
         closeGroupList (damage);
      elsif pressed = UIK.Up and then groupListRow > 1 then
         groupListRow := groupListRow - 1;
      elsif pressed = UIK.Down and then groupListRow < members then
         groupListRow := groupListRow + 1;
      elsif pressed in UIK.Enter | UIK.Keypad_Enter | UIK.Space and then groupListRow in 1 .. members then
         activateListRow (groupListRow, damage);
      end if;
   end listKey;

   procedure taskbarKey (pressed : UIK.Key; damage : in out Rect) is
   begin
      if pressed = UIK.Escape then
         leaveTaskbarFocus (damage);
      elsif pressed = UIK.Left or else (pressed = UIK.Tab and then desktopShiftDown) then
         moveTaskbarFocus (False, damage);
      elsif pressed in UIK.Right | UIK.Tab then
         moveTaskbarFocus (True, damage);
      elsif pressed in UIK.Enter | UIK.Keypad_Enter | UIK.Space | UIK.Up then
         case deskbarFocus is
            when Apps_Focus =>
               leaveTaskbarFocus (damage);
               releaseHeldSurfaceKeys;
               launchMenuOpen := True;
               Desktop_Launch_Refresh.Request;
               LM.Reset (launchMenuState);
               damage := unionRect (damage, inflateRect (unionRect (launchButtonRect, launchMenuArea), 4));
            when Task_Focus =>
               declare
                  W : constant TG.Windows := taskWindows;
                  M : constant TG.Model := taskModel (W);
                  G : constant TG.Group_Count :=
                    (if deskbarFocusTask = 0 then 0 else TG.At_Position (W, M, deskbarFocusTask));
               begin
                  if G /= 0 then
                     activateTask (SurfaceIndex (M.Groups (G).First), damage);
                     if not groupListOpen then
                        leaveTaskbarFocus (damage);
                     end if;
                  end if;
               end;
            when Status_Focus =>
               openDeskbarPanel (damage);
            when No_Focus =>
               null;
         end case;
      end if;
   end taskbarKey;

   --  The Deskbar owns the keyboard while its panel or a window list is
   --  open, or the taskbar has keyboard focus.
   procedure deskbarKey (pressed : UIK.Key; ch : Character; damage : in out Rect) is
   begin
      if deskbarPanelOpen then
         panelKey (pressed, ch, damage);
      elsif groupListOpen then
         listKey (pressed, damage);
      else
         taskbarKey (pressed, damage);
      end if;
   end deskbarKey;

   ---------------------------------------------------------------------------
   --  Tooltips: window buttons and the status button's parts.

   --  The status button's part at (x, y): the unread badge, a shown item's
   --  icon (as drawStatusButton lays them out), else the button itself.
   function statusTargetAt (x, y : Natural) return DT.Target is
      r : constant Rect := statusRect;
      shown : constant DSI.Presence := statusShown;
      left : Natural := r.x + DBS.Status_Padding;
   begin
      if not pointInRect (x, y, r) then
         return DT.NO_TARGET;
      end if;
      if DN.Unread (notifications) > 0 then
         if x >= left and then x < left + DBS.Badge_Size then
            return (Kind => DT.Unread_Count);
         end if;
         left := left + DBS.Badge_Size + DBS.Status_Item_Gap;
      end if;
      if not isEmpty (cpuMonitorRect) and then pointInRect (x, y, cpuMonitorRect) then
         return (Kind => DT.CPU_Monitor);
      end if;
      if not isEmpty (ramMonitorRect) and then pointInRect (x, y, ramMonitorRect) then
         return (Kind => DT.RAM_Monitor);
      end if;
      left := left + loadBarsWidth;
      for I in DSI.Item loop
         if shown (I) then
            if x >= left and then x < left + Desktop_Icons.ICON_SIZE then
               return (Kind => DT.Status_Icon, Item => I);
            end if;
            left := left + Desktop_Icons.ICON_SIZE + DBS.Status_Item_Gap;
         end if;
      end loop;
      return (Kind => DT.Status_Button);
   end statusTargetAt;

   --  What has a tip under (x, y): a window button of the topmost window
   --  there (a greyed maximize too), or a part of the status button.
   function tipTargetAt (x, y : Natural) return DT.Target is
      idx : Integer;
   begin
      if dragMode /= DRAG_NONE or else launchMenuOpen or else clipboardMenuOpen or else groupListOpen then
         return DT.NO_TARGET;
      end if;
      if shellSurfaceVisible and then not deskbarPanelOpen and then pointInRect (x, y, statusRect) then
         return statusTargetAt (x, y);
      end if;
      --  A task button: its app's hover card (UI-061).
      if shellSurfaceVisible and then not deskbarPanelOpen and then pointInRect (x, y, taskbarRect) then
         idx := hitTaskButton (x, y);
         return (if idx in 0 .. surfaceLast then (Kind => DT.Task_Button, First => idx) else DT.NO_TARGET);
      end if;
      idx := hitSurface (x, y);
      if idx in 0 .. surfaceLast then
         declare
            s : Surface renames store.Surfaces (SurfaceIndex (idx));
         begin
            if pointInRect (x, y, minimizeButtonRect (s)) then
               return (Kind => DT.Button_Of_Window, Slot => idx, Button => DT.Minimize_Button);
            elsif pointInRect (x, y, maximizeButtonRect (s)) then
               return (Kind => DT.Button_Of_Window, Slot => idx, Button => DT.Maximize_Button);
            elsif pointInRect (x, y, closeButtonRect (s)) then
               return (Kind => DT.Button_Of_Window, Slot => idx, Button => DT.Close_Button);
            end if;
         end;
      end if;
      return DT.NO_TARGET;
   end tipTargetAt;

   function tipText (T : DT.Target) return String is
      unread : constant Natural := Natural (DN.Unread (notifications));
   begin
      case T.Kind is
         when DT.Nothing => return "";
         when DT.Button_Of_Window =>
            if T.Slot <= surfaceLast and then store.Surfaces (T.Slot).used and then not store.Surfaces (T.Slot).minimized then
               return DT.Button_Text (T.Button, store.Surfaces (T.Slot).maximized, maximizeAvailable (store.Surfaces (T.Slot)));
            end if;
            return "";
         when DT.Status_Icon =>
            --  The battery's name says its charge and state (not colour alone).
            if DSI."=" (T.Item, DSI.Battery) then
               return Desktop_Power_Text.Tooltip (powerSummary);
            end if;
            return DSI.Name (T.Item, masterAudio.Muted);
         when DT.Unread_Count =>
            return countText (unread) & (if unread = 1 then " unread notification" else " unread notifications");
         when DT.Status_Button => return "Notifications and status";
         when DT.CPU_Monitor =>
            declare
               base : constant String :=
                 "CPU " & countText (cpuAll.Busy) & "% (" & countText (cpuMonitorCount) &
                 (if cpuMonitorCount = 1 then " core" else " cores");
            begin
               if cpuPowerInfo.Available and then cpuPowerInfo.HWP_Active
                 and then cpuPowerInfo.Effective_MHz > 0
               then
                  return base & " - " & Desktop_CPU_Power.Profile_Label (cpuPowerInfo.Active_Profile) &
                         " " & countText (cpuPowerInfo.Effective_MHz) & " MHz) - Click for Power settings";
               elsif cpuPowerInfo.Available and then cpuPowerInfo.HWP_Active then
                  return base & " - " & Desktop_CPU_Power.Profile_Label (cpuPowerInfo.Active_Profile) &
                         ") - Click for Power settings";
               else
                  return base & ") - Click for Power settings";
               end if;
            end;
         when DT.RAM_Monitor =>
            return "RAM " & countText (memoryUsed) & "% used - Click for Power settings";
         --  Its card, not a line of text (Desktop_Task_Card).
         when DT.Task_Button => return "";
      end case;
   end tipText;

   --  The shortcut a tip shows: the status button's (Super+N), from the
   --  environment's keymap.
   function tipHint (T : DT.Target) return String is
     (if T.Kind = DT.Status_Button then CuBit.Keys.Labels.Image (SK.Map.Hint (superKeys, SK.Deskbar_Panel)) else "");

   --  Where the showing tip goes: below the pointer (or the focused
   --  control), else above it, on screen (Client_Popup_Layout.Place_Tip).
   function tipLayout return Rect is
      package PL renames Client_Popup_Layout;
      T : constant DT.Target := DT.Decode (tipState.On);
      text : constant String := tipText (T);
      hint : constant String := tipHint (T);
      focused : constant Boolean := not isEmpty (tipControl);
   begin
      if TTP.Showing (tipState) and then T.Kind = DT.Task_Button then
         return cardTipBox (T.First);
      end if;
      if not TTP.Showing (tipState) or else text'Length = 0 or else fbWidth = 0 or else fbHeight = 0 then
         return (others => 0);
      end if;
      declare
         M : constant := PL.MAXIMUM_COORDINATE;
         W : constant Natural :=
           2 * DT.PADDING + uiTextWidth (text) + (if hint'Length > 0 then DT.HINT_GAP + uiTextWidth (hint) else 0);
         H : constant Natural := 2 * DT.PADDING + CuBit.Fonts.Line_Height;
         leftX : constant Natural := (if focused then tipControl.x else tipState.X + DT.POINTER_GAP);
         belowY : constant Natural :=
           (if focused then tipControl.y + tipControl.h + DT.FOCUS_GAP else tipState.Y + DT.POINTER_GAP);
         aboveY : constant Natural :=
           (if focused then tipControl.y - Natural'Min (DT.FOCUS_GAP, tipControl.y) else tipState.Y);
         P : constant PL.Box :=
           PL.Place_Tip (Natural'Min (leftX, M), Natural'Min (belowY, M), Natural'Min (aboveY, M),
                         Natural'Min (W, M), Natural'Min (H, M),
                         (0, 0, Natural'Min (fbWidth, M), Natural'Min (fbHeight, M)));
      begin
         return (P.X, P.Y, P.W, P.H);
      end;
   end tipLayout;

   --  After the policy changed: the old box and the new one repaint.
   procedure relayoutTip (before : Rect) is
   begin
      tipBox := tipLayout;
      if not isEmpty (before) then
         scheduleRedrawRect (before);
      end if;
      if not isEmpty (tipBox) then
         scheduleRedrawRect (tipBox);
      end if;
   end relayoutTip;

   --  The pointer rests or moves at (x, y): the target's tip after the
   --  delay, at once when sliding from one shown tip to the next.
   procedure pointTip (x, y : Natural) is
      before : constant Rect := tipBox;
      wasShown : constant Boolean := TTP.Showing (tipState);
      wasOn : constant TTP.Target := tipState.On;
   begin
      tipControl := (others => 0);
      TTP.Pointer_At (tipState, DT.Encode (tipTargetAt (x, y)), x, y, nowMs);
      if wasShown and then (not TTP.Showing (tipState) or else tipState.On /= wasOn) then
         relayoutTip (before);
      end if;
   end pointTip;

   --  A press, release, wheel or key: hidden until another target.
   procedure dismissTip is
   begin
      if TTP.Showing (tipState) and then not isEmpty (tipBox) then
         scheduleRedrawRect (tipBox);
      end if;
      TTP.Dismiss (tipState);
      tipBox := (others => 0);
   end dismissTip;

   --  Keyboard users: the focused status button's tip, below or above it,
   --  or a focused task button's hover card above it,
   --  after the same delay (call after the key's dismissTip).
   procedure focusTip is
   begin
      if deskbarFocus = Status_Focus and then shellSurfaceVisible and then not deskbarPanelOpen then
         tipControl := statusRect;
         TTP.Pointer_At (tipState, DT.Encode ((Kind => DT.Status_Button)), tipControl.x, tipControl.y, nowMs);
      elsif deskbarFocus = Task_Focus and then shellSurfaceVisible and then not deskbarPanelOpen
        and then not groupListOpen and then deskbarFocusTask /= 0
      then
         --  A focused task button: its hover card, after the same delay.
         declare
            W : constant TG.Windows := taskWindows;
            M : constant TG.Model := taskModel (W);
            G : constant TG.Group_Count := TG.At_Position (W, M, deskbarFocusTask);
         begin
            if G /= 0 then
               tipControl := placeRect (spansOf (W, M), deskbarFocusTask);
               TTP.Pointer_At (tipState, DT.Encode ((Kind => DT.Task_Button, First => Natural (M.Groups (G).First))),
                               tipControl.x, tipControl.y, nowMs);
            end if;
         end;
      end if;
   end focusTip;

   --  The delay ran out: the tip shows (the loop's wait includes the
   --  policy's deadline; nothing polls).
   procedure tickTip (now : Unsigned_64) is
      changed : Boolean;
   begin
      TTP.Tick (tipState, now, changed);
      if changed then
         relayoutTip ((others => 0));
      end if;
   end tickTip;

   --  Flat and square like the window chrome: the theme's panel, a 1-pixel
   --  edge, the text, the shortcut right-aligned and quiet.
   procedure drawTooltip is
      r : constant Rect := tipBox;
      colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      T : constant DT.Target := DT.Decode (tipState.On);
   begin
      if not TTP.Showing (tipState) or else isEmpty (r) then
         return;
      end if;
      if T.Kind = DT.Task_Button then
         drawTaskCard;
         return;
      end if;
      declare
         text : constant String := tipText (T);
         hint : constant String := tipHint (T);
      begin
         drawBox (r, colors.panel, colors.edge);
         drawUIText (r.x + DT.PADDING, r.y + DT.PADDING, text, colors.text, colors.panel);
         if hint'Length > 0 and then r.w > DT.PADDING + uiTextWidth (hint) then
            drawUIText (r.x + r.w - DT.PADDING - uiTextWidth (hint), r.y + DT.PADDING, hint, colors.muted, colors.panel);
         end if;
      end;
   end drawTooltip;

   ---------------------------------------------------------------------------
   --  The environment's keys (UI-052): Super chords from Desktop_Super_Keys'
   --  keymap; holding Super shows their keycaps over the controls they work
   --  (CuBit.UI.Modifier_Reveal: after the hold delay, gone on release or a
   --  chord, so a quick tap still opens the Apps menu).
   --  Hints (CuBit.UI.Keycap_Renderer) is instantiated above next to
   --  Settings_Controls so modals and Deskbar controls share one renderer.
   ---------------------------------------------------------------------------

   --  Where each command's hint goes: centred over its control, just above
   --  the Deskbar (empty when the control is not shown).
   function superAnchor (Item : SK.Command) return Rect is
     (if not shellSurfaceVisible then (others => 0)
      else (case Item is
               when SK.Deskbar_Panel => statusRect,
               when SK.Taskbar_Focus =>
                 --  Over the first task button: the focus lands there.
                 (taskAreaLeft, taskbarY,
                  Natural'Min (SUPER_TASK_ANCHOR, (if taskAreaRight > taskAreaLeft then taskAreaRight - taskAreaLeft else 0)),
                  TASKBAR_H),
               when SK.Clipboard_History =>
                 --  Its manager opens centred over the Deskbar.
                 (primaryBounds.x + primaryBounds.w / 2, taskbarY, 1, TASKBAR_H)));

   function superHintRect (Item : SK.Command) return Rect is
      anchor : constant Rect := superAnchor (Item);
      chord : constant UIK.Chord := SK.Map.Hint (superKeys, Item);
      w : constant Natural := Hints.Label_Width (SK.Caption (Item), chord);
      h : constant Natural := Hints.Label_Height;
      centre : constant Natural := anchor.x + anchor.w / 2;
      x : Natural := (if centre > w / 2 then centre - w / 2 else 0);
   begin
      if isEmpty (anchor) or else not UIK.Is_Chord (chord) or else anchor.y < h + SUPER_HINT_GAP then
         return (others => 0);
      end if;
      if x + w > primaryBounds.x + primaryBounds.w then
         x := (if primaryBounds.x + primaryBounds.w > w then primaryBounds.x + primaryBounds.w - w else 0);
      end if;
      return clampRect ((x, anchor.y - h - SUPER_HINT_GAP, w, h));
   end superHintRect;

   function superHintsShown return Boolean is (superShown);

   procedure damageSuperHints is
   begin
      for Item in SK.Command loop
         if not isEmpty (superHintRect (Item)) then
            scheduleRedrawRect (inflateRect (superHintRect (Item), 2));
         end if;
      end loop;
   end damageSuperHints;

   --  After a Super key event or the hold delay: show or hide the hints.
   procedure noteSuperReveal (now : Unsigned_64) is
      shown : constant Boolean := MR.Is_Revealed (superReveal, now);
   begin
      if shown /= superShown then
         superShown := shown;
         damageSuperHints;
         debugPrint ("desktop: super hints " & (if shown then "shown" else "hidden") & " at " & Decimal (now) & " ms" & LF);
      end if;
   end noteSuperReveal;

   procedure drawSuperHints is
      colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
   begin
      if not superShown then
         return;
      end if;
      for Item in SK.Command loop
         declare
            r : constant Rect := superHintRect (Item);
         begin
            if not isEmpty (r) then
               Hints.Draw_Label (True, r.x, r.y, SK.Caption (Item), SK.Map.Hint (superKeys, Item), colors,
                                 CuBit.UI.Keycaps.Accent);
            end if;
         end;
      end loop;
   end drawSuperHints;

   ---------------------------------------------------------------------------
   --  UI-061: who a window belongs to, and the task buttons' hover card.
   ---------------------------------------------------------------------------

   --  An app's Deskbar group once its manifest identity is known: every
   --  window of the same signed executable shares a button, however it was
   --  started (FNV-1a, as appKeyOf, over a prefix no program name has).
   function identityKeyOf (Identity : String) return TG.Group_Key is
      FNV_Offset : constant Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
      FNV_Prime  : constant Unsigned_64 := 16#0000_0100_0000_01B3#;
      Hash : Unsigned_64 := FNV_Offset;
      Keyed : constant String := "identity:" & Identity;
   begin
      for C of Keyed loop
         Hash := (Hash xor Unsigned_64 (Character'Pos (C))) * FNV_Prime;
      end loop;
      return TG.Group_Key (Hash);
   end identityKeyOf;

   function sourceImage (Source : Desktop_Task_Card.Name_Source) return String is
     (case Source is
         when Desktop_Task_Card.Manifest => "manifest",
         when Desktop_Task_Card.Launcher => "launcher",
         when Desktop_Task_Card.Desktop_Itself => "desktop",
         when Desktop_Task_Card.Identity_Only => "identity",
         when Desktop_Task_Card.Unknown => "unknown");

   --  The buttons as they stand, for the log (and tests/headless ui061):
   --  position, label, where it came from, windows, place on the bar.
   procedure logTaskButtons is
      W : constant TG.Windows := taskWindows;
      M : constant TG.Model := taskModel (W);
      spans : constant DBL.Span_List := spansOf (W, M);
   begin
      for P in 1 .. M.Count loop
         declare
            G : constant TG.Group_Count := TG.At_Position (W, M, P);
         begin
            if G /= 0 then
               declare
                  S : Surface renames store.Surfaces (SurfaceIndex (M.Groups (G).First));
                  r : constant Rect := placeRect (spans, P);
               begin
                  debugPrint ("desktop: task button" & Natural'Image (Natural (P)) & " label=""" & taskLabel (S) &
                              """ source=" & sourceImage (S.nameSource) &
                              " identity=" & S.appIdentity (1 .. S.appIdentityLength) &
                              " windows=" & countText (Natural (M.Groups (G).Members)) &
                              " at" & Natural'Image (r.x) & "," & Natural'Image (r.y) &
                              " size" & Natural'Image (r.w) & " x" & Natural'Image (r.h) & LF);
               end;
            end if;
         end;
      end loop;
   end logTaskButtons;

   --  Ask procmgr about the next window owner not yet asked about, one
   --  request at a time (Desktop_App_Describe); never waits for it.
   procedure pumpDescribe is
   begin
      if Desktop_Procmgr_Worker.Ready and then Desktop_Procmgr_Worker.Describe_Ready then
         declare
            Answer : Desktop_App_Describe.Answer;
         begin
            Desktop_Procmgr_Worker.Take_Describe (Answer);
            applyDescribe (Answer);
         end;
      end if;
      if not describePending then
         return;
      end if;
      if Desktop_Procmgr_Worker.Ready then
         if Desktop_Procmgr_Worker.Describe_Busy then
            return;
         end if;
         describePending := False;
         for I in store.Surfaces'Range loop
            if store.Surfaces (I).used and then store.Surfaces (I).describeWanted then
               declare
                  owner : constant Process_ID := store.Surfaces (I).owner;
               begin
                  for J in store.Surfaces'Range loop
                     if store.Surfaces (J).used and then store.Surfaces (J).owner = owner then
                        store.Surfaces (J).describeWanted := False;
                     end if;
                  end loop;
                  Desktop_Procmgr_Worker.Request_Describe (owner);
                  for J in store.Surfaces'Range loop
                     if store.Surfaces (J).used and then store.Surfaces (J).describeWanted then
                        describePending := True;
                     end if;
                  end loop;
                  return;
               end;
            end if;
         end loop;
         return;
      end if;
      Desktop_App_Describe.Initialize;
      if not Desktop_App_Describe.Ready and then not Desktop_App_Describe.Unavailable then
         return;
      end if;
      describePending := False;
      for I in store.Surfaces'Range loop
         if store.Surfaces (I).used and then store.Surfaces (I).describeWanted then
            declare
               owner : constant Process_ID := store.Surfaces (I).owner;
               Answer : Desktop_App_Describe.Answer;
            begin
               for J in store.Surfaces'Range loop
                  if store.Surfaces (J).used and then store.Surfaces (J).owner = owner then
                     store.Surfaces (J).describeWanted := False;
                  end if;
               end loop;
               if Desktop_App_Describe.Ready then
                  Desktop_App_Describe.Describe (owner, Answer);
                  applyDescribe (Answer);
               else
                  for J in store.Surfaces'Range loop
                     if store.Surfaces (J).used and then store.Surfaces (J).owner = owner then
                        store.Surfaces (J).described := True;
                        store.Surfaces (J).labelsMeasured := False;
                     end if;
                  end loop;
                  scheduleRedrawRect (taskbarRect);
               end if;
               for J in store.Surfaces'Range loop
                  if store.Surfaces (J).used and then store.Surfaces (J).describeWanted then
                     describePending := True;
                  end if;
               end loop;
               return;
            end;
         end if;
      end loop;
   end pumpDescribe;

   procedure applyDescribe (A : Desktop_App_Describe.Answer) is
      changed : Boolean := False;
   begin
      for I in store.Surfaces'Range loop
         declare
            S : Surface renames store.Surfaces (I);
         begin
            if S.used and then A.Owner /= No_Process and then S.owner = A.Owner then
               S.described := True;
               if A.Known then
                  S.appIdentity := [others => ' '];
                  S.appIdentity (1 .. A.Identity_Length) := A.Identity (1 .. A.Identity_Length);
                  S.appIdentityLength := A.Identity_Length;
                  if A.Name_Length > 0 then
                     S.appLabel := [others => ' '];
                     S.appLabel (1 .. A.Name_Length) := A.Name (1 .. A.Name_Length);
                     S.appLabelLength := A.Name_Length;
                     S.nameSource := Desktop_Task_Card.Manifest;
                  elsif S.appLabelLength = 0 and then A.Identity_Length > 0 then
                     S.nameSource := Desktop_Task_Card.Identity_Only;
                  end if;
                  if A.Identity_Length > 0 then
                     S.appKey := identityKeyOf (A.Identity (1 .. A.Identity_Length));
                  end if;
               end if;
               S.labelsMeasured := False;
               changed := True;
            end if;
         end;
      end loop;
      if changed then
         scheduleRedrawRect (taskbarRect);
         cardContentChanged;
         logTaskButtons;
      end if;
      pumpDescribe;
   end applyDescribe;

   --  The hover card's layer (Desktop_Task_Card), composed like the Deskbar
   --  panel: a Desktop-owned source no app can read. cardFirst: the shown
   --  group's first window slot (-1: none); cardPictured: the window the
   --  thumbnail shows; cardVersion: that window's content when the picture
   --  started; cardDueMs: when the loop must come back for the card (its
   --  next band, or a newer frame held back by Thumbnail_Refresh_Ms).
   Card_Source_Base : constant Unsigned_64 := 16#5441_534B_4341_0000#;   --  "TASKCA"
   --  A live thumbnail follows its window at most this often.
   Thumbnail_Refresh_Ms : constant := 100;
   --  Bands are drawn on consecutive passes, at least this far apart.
   Thumbnail_Band_Interval_Ms : constant := 1;
   cardSurface : Surface;
   cardSourceSerial : Unsigned_64 := 0;
   cardFirst : Integer := -1;
   cardPictured : Integer := -1;
   cardVersion : Compositor_Source_Content.Content_Version := Compositor_Source_Content.No_Version;
   cardRendered : Boolean := False;
   cardDirty : Boolean := False;
   cardRefreshDueMs : Unsigned_64 := 0;
   cardDueMs : Unsigned_64 := 0;
   --  The current picture's cost in timing builds (all its bands).
   cardBandsUs, cardBandsMaxUs, cardBands : Unsigned_64 := 0;

   procedure cardContentChanged is
   begin
      cardDirty := True;
   end cardContentChanged;

   --  Whether s is a window whose pixels a thumbnail can read.
   function pictureOf (S : Surface) return Desktop_Task_Card.Picture is
     (if S.used and then S.bufferAttached and then S.bufferAddr /= System.Null_Address
        and then S.bufferFormat = PIXEL_FORMAT_BGRA8888 and then S.bufferW > 0 and then S.bufferH > 0
        and then S.bufferPitch >= S.bufferW * 4 and then S.bufferPitch mod 4 = 0
      then (Present => True, Address => S.bufferAddr, Width => S.bufferW, Height => S.bufferH,
            Pitch_Pixels => S.bufferPitch / 4)
      else (others => <>));

   --  The card's content for the group whose first window is at First: the
   --  app as its button names it, and each window in opening order. The
   --  thumbnail shows the focused window, else the topmost shown one, else
   --  the first.
   function cardView (First : SurfaceIndex) return Desktop_Task_Card.View is
      W : constant TG.Windows := taskWindows;
      Head : Surface renames store.Surfaces (First);
      V : Desktop_Task_Card.View;
      found : Boolean;
      slot : TG.Window_Slot;
      focused, topShown, earliest : Integer := -1;
      pictured : Integer;
      count : Natural := 0;
      Label : constant String := taskLabel (Head);
   begin
      V.Name_Length := Natural'Min (Label'Length, Desktop_Task_Card.Maximum_Name);
      V.Name (1 .. V.Name_Length) := Label (Label'First .. Label'First + V.Name_Length - 1);
      V.Source := Head.nameSource;
      V.Identity_Length := Head.appIdentityLength;
      V.Identity (1 .. Head.appIdentityLength) := Head.appIdentity (1 .. Head.appIdentityLength);
      V.Icon := Head.appIcon;
      V.Stripe := Head.stripe.Stripe;
      V.Colors := deskbarColors;
      for R in TG.Window_Rank loop
         TG.Member_At (W, Head.appKey, R, found, slot);
         exit when not found;
         count := count + 1;
         declare
            S : Surface renames store.Surfaces (SurfaceIndex (slot));
         begin
            if earliest < 0 then
               earliest := Integer (slot);
            end if;
            if S.id = focusSurface and then not S.minimized then
               focused := Integer (slot);
            end if;
            --  Higher slots stand higher in the stack.
            if not S.minimized and then Integer (slot) > topShown then
               topShown := Integer (slot);
            end if;
         end;
      end loop;
      pictured := (if focused >= 0 then focused elsif topShown >= 0 then topShown else earliest);
      V.Windows := count;
      for R in 1 .. Natural'Min (count, Desktop_Task_Cards.Maximum_Rows) loop
         TG.Member_At (W, Head.appKey, TG.Window_Rank (R), found, slot);
         exit when not found;
         declare
            S : Surface renames store.Surfaces (SurfaceIndex (slot));
            Title : constant String := surfaceTitle (S);
            Item : Desktop_Task_Card.Row renames V.Rows (R);
         begin
            Item.Title_Length := Natural'Min (Title'Length, Desktop_Task_Card.Maximum_Title);
            Item.Title (1 .. Item.Title_Length) := Title (Title'First .. Title'First + Item.Title_Length - 1);
            Item.Focused := S.id = focusSurface and then not S.minimized;
            Item.Minimized := S.minimized;
            Item.Pictured := Integer (slot) = pictured;
         end;
      end loop;
      if pictured >= 0 then
         V.Source_Picture := pictureOf (store.Surfaces (SurfaceIndex (pictured)));
      end if;
      cardPictured := pictured;
      return V;
   end cardView;

   --  Lay the card out for First and draw all but the thumbnail's pixels;
   --  a new layer source when the buffer moved or its height changed.
   procedure renderCard (First : SurfaceIndex) is
      V : constant Desktop_Task_Card.View := cardView (First);
      OK : Boolean;
      use type Compositor_Source_Content.Content_Version;
   begin
      Desktop_Task_Card.Render (V, OK);
      cardRendered := OK;
      cardDirty := False;
      if not OK then
         return;
      end if;
      if cardSurface.bufferAddr /= Desktop_Task_Card.Buffer
        or else cardSurface.bufferH /= Desktop_Task_Card.Buffer_Height
      then
         if cardSurface.id /= 0 then
            Desktop_Compositor.Retire_Source (Compositor_Source_Content.Source_Key (cardSurface.id));
         end if;
         cardSourceSerial := cardSourceSerial + 1;
         cardSurface := (others => <>);
         cardSurface.id := Card_Source_Base + cardSourceSerial;
         cardSurface.bufferAttached := True;
         cardSurface.bufferAddr := Desktop_Task_Card.Buffer;
         cardSurface.bufferW := Desktop_Task_Card.Buffer_Width;
         cardSurface.bufferH := Desktop_Task_Card.Buffer_Height;
         cardSurface.bufferPitch := Desktop_Task_Card.Buffer_Pitch;
         cardSurface.bufferFormat := PIXEL_FORMAT_BGRA8888;
      end if;
      cardSurface.contentVersion := cardSurface.contentVersion + 1;
      Desktop_Compositor.Note_Source_Change
        (Compositor_Source_Content.Source_Key (cardSurface.id),
         Compositor_Source_Content.Whole
           (Natural'Min (Desktop_Task_Card.Buffer_Height, Compositor_Source_Content.Maximum_Rows)));
      cardVersion :=
        (if cardPictured >= 0 then store.Surfaces (SurfaceIndex (cardPictured)).contentVersion
         else Compositor_Source_Content.No_Version);
      cardBandsUs := 0;
      cardBandsMaxUs := 0;
      cardBands := 0;
      declare
         P : constant Desktop_Task_Cards.Layout := Desktop_Task_Card.Layout;
         --  "title" per row, the focused one starred.
         function Titles (R : Positive) return String is
           (if R > Natural'Min (V.Windows, Desktop_Task_Cards.Maximum_Rows) then ""
            else (if R > 1 then "," else "") & """" & V.Rows (R).Title (1 .. V.Rows (R).Title_Length) & """" &
                 (if V.Rows (R).Focused then "*" else "") & Titles (R + 1));
      begin
         debugPrint ("desktop: task card app=""" & V.Name (1 .. V.Name_Length) &
                     """ source=" & sourceImage (V.Source) &
                     " identity=" & V.Identity (1 .. V.Identity_Length) &
                     " windows=" & countText (V.Windows) & " titles=[" & Titles (1) & "]" &
                     " thumbnail" & Natural'Image (P.Thumbnail.W) & " x" & Natural'Image (P.Thumbnail.H) & LF);
      end;
   end renderCard;

   --  Where the card stands: above its button, on the primary screen.
   function cardRect (First : SurfaceIndex) return Rect is
      button : constant Rect := taskButtonRect (First);
      M : constant := Desktop_Task_Cards.Coordinate'Last;
      P : Desktop_Task_Cards.Placement;
   begin
      if not cardRendered or else isEmpty (button) then
         return (others => 0);
      end if;
      P := Desktop_Task_Cards.Place
        (Natural'Min (button.x, M), Natural'Min (primaryBounds.x, M),
         Natural'Min (primaryBounds.x + primaryBounds.w, M), Natural'Min (taskbarY, M),
         Natural'Min (Desktop_Task_Card.Buffer_Height, M));
      if not P.Fits then
         return (others => 0);
      end if;
      return (P.X, P.Y, Desktop_Task_Card.Buffer_Width, Desktop_Task_Card.Buffer_Height);
   end cardRect;

   --  The tip system's box for a task button: the card, laid out now when
   --  it shows another app or its content changed.
   function cardTipBox (First : DT.Window_Slot) return Rect is
   begin
      if First > surfaceLast or else not store.Surfaces (First).used then
         return (others => 0);
      end if;
      if cardFirst /= Integer (First) or else cardDirty or else not cardRendered then
         renderCard (First);
         cardFirst := Integer (First);
      end if;
      return cardRect (First);
   end cardTipBox;

   procedure drawTaskCard is
      r : constant Rect := tipBox;
   begin
      if cardFirst < 0 or else not cardRendered or else isEmpty (r)
        or else cardSurface.bufferH /= r.h
      then
         return;
      end if;
      drawDappledShadow (r.x, r.y, r.w, r.h);
      drawClientBuffer (cardSurface, r.x, r.y, r.w, r.h);
   end drawTaskCard;

   --  Each pass (after tickTip): the card follows its content; the
   --  thumbnail gets its next band, and starts again (at most every
   --  Thumbnail_Refresh_Ms) when its window shows a newer frame.
   procedure tickCard (now : Unsigned_64) is
      use type Compositor_Source_Content.Content_Version;
      T : constant DT.Target := DT.Decode (tipState.On);
      shown : constant Boolean := TTP.Showing (tipState) and then T.Kind = DT.Task_Button;
   begin
      cardDueMs := 0;
      if not shown then
         cardFirst := -1;
         return;
      end if;
      if T.First > surfaceLast or else not store.Surfaces (T.First).used then
         dismissTip;
         return;
      end if;
      if cardDirty or else cardFirst /= Integer (T.First) then
         declare
            before : constant Rect := tipBox;
         begin
            relayoutTip (before);
         end;
      end if;
      if not cardRendered or else cardPictured < 0 then
         return;
      end if;
      declare
         Pictured : Surface renames store.Surfaces (SurfaceIndex (cardPictured));
         Rows : Compositor_Source_Content.Row_Band;
      begin
         if Pictured.contentVersion /= cardVersion and then Desktop_Task_Card.Complete then
            if now >= cardRefreshDueMs then
               cardVersion := Pictured.contentVersion;
               cardRefreshDueMs := now + Thumbnail_Refresh_Ms;
               Desktop_Task_Card.Restart;
               cardBandsUs := 0;
               cardBandsMaxUs := 0;
               cardBands := 0;
            else
               cardDueMs := cardRefreshDueMs;
            end if;
         end if;
         if Desktop_Task_Card.Complete then
            return;
         end if;
         Desktop_Task_Card.Advance (pictureOf (Pictured), Rows);
         if Compositor_Source_Content.Is_Empty (Rows) then
            --  The window's buffer changed shape: lay the card out again.
            if not Desktop_Task_Card.Complete then
               cardContentChanged;
               cardDueMs := now + Thumbnail_Band_Interval_Ms;
            end if;
            return;
         end if;
         cardSurface.contentVersion := cardSurface.contentVersion + 1;
         Desktop_Compositor.Note_Source_Change (Compositor_Source_Content.Source_Key (cardSurface.id), Rows);
         if not isEmpty (tipBox) then
            scheduleRedrawRect
              ((tipBox.x, tipBox.y + Rows.First, tipBox.w, Rows.Last - Rows.First));
         end if;
         if Desktop_Timing_Policy.Enabled then
            cardBands := cardBands + 1;
            cardBandsUs := cardBandsUs + Desktop_Task_Card.Last_Band_Microseconds;
            cardBandsMaxUs := Unsigned_64'Max (cardBandsMaxUs, Desktop_Task_Card.Last_Band_Microseconds);
            if Desktop_Task_Card.Complete then
               debugPrint ("desktop: task card thumbnail" &
                           Natural'Image (Desktop_Task_Card.Layout.Thumbnail.W) & " x" &
                           Natural'Image (Desktop_Task_Card.Layout.Thumbnail.H) & " from" &
                           Natural'Image (Pictured.bufferW) & " x" & Natural'Image (Pictured.bufferH) &
                           " in" & Unsigned_64'Image (cardBandsUs) & " us over" &
                           Unsigned_64'Image (cardBands) & " bands, largest" &
                           Unsigned_64'Image (cardBandsMaxUs) & " us" & LF);
            end if;
         end if;
         if not Desktop_Task_Card.Complete then
            cardDueMs := now + Thumbnail_Band_Interval_Ms;
         end if;
      end;
   end tickCard;

   procedure damageChromeButton
      (id : Unsigned_64; button : Pointer_Action; damage : in out Rect)
   is
      idx : constant Integer := (if id = 0 then -1 else findSurface (id));
   begin
      if idx < 0 then
         return;
      end if;
      declare
         S : Surface renames store.Surfaces (SurfaceIndex (idx));
      begin
         case button is
            when HIT_CLOSE => damage := unionRect (damage, closeButtonRect (S));
            when HIT_MAXIMIZE => damage := unionRect (damage, maximizeButtonRect (S));
            when HIT_MINIMIZE => damage := unionRect (damage, minimizeButtonRect (S));
            when HIT_DOMAIN_PILL => damage := unionRect (damage, domainPillRect (S));
            when others => null;
         end case;
      end;
   end damageChromeButton;

   --  Hover feedback for the topmost window's buttons; an unavailable
   --  maximize never hit-tests, so it never lights up.
   procedure updateChromeHover (damage : in out Rect) is
      idx : constant Integer :=
        (if dragMode = DRAG_NONE then hitSurface (cursorX, cursorY) else -1);
      nextId : Unsigned_64 := 0;
      nextButton : Pointer_Action := DRAG_NONE;
   begin
      if idx >= 0 then
         nextButton := hitMode (store.Surfaces (SurfaceIndex (idx)), cursorX, cursorY);
         if nextButton in HIT_MINIMIZE | HIT_CLOSE | HIT_MAXIMIZE | HIT_DOMAIN_PILL then
            nextId := store.Surfaces (SurfaceIndex (idx)).id;
         else
            nextButton := DRAG_NONE;
         end if;
      end if;
      if nextId /= chromeHoverId or else nextButton /= chromeHoverButton then
         damageChromeButton (chromeHoverId, chromeHoverButton, damage);
         chromeHoverId := nextId;
         chromeHoverButton := nextButton;
         damageChromeButton (nextId, nextButton, damage);
      end if;
   end updateChromeHover;

   procedure handleMouseMotion
      (buttons : Unsigned_64;
       Motion  : Pointer_Motion;
       dz      : Integer;
       Observed_Ms : Unsigned_64)
   is
      Source_Clock : constant Boolean := Observed_Ms /= Unsigned_64'Last;
      Click_Ms : constant Unsigned_64 := (if Source_Clock then Observed_Ms else CuBit.Published_Clock.Milliseconds);
      oldCursor : constant Rect := cursorRect;
      oldCursorStyle : constant Pointer_Cursor_Style := cursorStyle;
      oldBounds : Rect := (others => 0);
      newBounds : Rect := (others => 0);
      --  Scene damage only. The pointer footprints are presented separately
      --  (scheduleCursorPresent); any area recorded here schedules a scene
      --  pass, so no handler can compute damage that is then dropped.
      damage    : Rect := (others => 0);
      idx       : Integer;
      leftDown  : constant Boolean := (buttons and 1) /= 0;
      leftWasDown : constant Boolean := (lastButtons and 1) /= 0;
      leftTransition : constant Boolean := leftDown /= leftWasDown;
      pointerMoved : constant Boolean :=
        (if Motion.Absolute then Motion.X /= cursorX or else Motion.Y /= cursorY
         else Motion.DX /= 0 or else Motion.DY /= 0);
      deliverMove : constant Boolean :=
        not leftTransition and then
        (pointerMoved or else buttons /= lastButtons);
      --  A held client button does not inherently alter the compositor scene.
      --  Treating every held-motion packet as scene damage throttled the
      --  software cursor behind the 60 Hz frame scheduler.
      sceneDamage : Boolean := leftTransition;
      handledChromeClick : Boolean := False;
      taskIdx   : Integer;
      clickedId : Unsigned_64;
      maxX      : Integer := 0;
      maxY      : Integer := 0;
      wheelIdx  : Integer;
      titlePress : Boolean := False;
      clickKind : CuBit.Click_Sequences.Press_Kind :=
        CuBit.Click_Sequences.Single_Press;
      use type CuBit.Click_Sequences.Press_Kind;
   begin
      -- Never pair source-acquisition time with legacy processing time.
      if Source_Clock /= titleClockFromSource then
         CuBit.Click_Sequences.Reset (titleClicks);
         titleClockFromSource := Source_Clock;
      end if;
      if leftTransition then
         statsButtonTransitions := statsButtonTransitions + 1;
         if Diagnostic_Buttons < Unsigned_64'Last then Diagnostic_Buttons := Diagnostic_Buttons + 1; end if;
      end if;

      if fbWidth > 0 then
         maxX := Integer (fbWidth - 1);
      end if;
      if fbHeight > 0 then
         maxY := Integer (fbHeight - 1);
      end if;

      if Motion.Absolute then
         cursorX := clampPointerCoord (Motion.X, maxX);
         cursorY := clampPointerCoord (Motion.Y, maxY);
      else
         --  PS/2 reports positive Y as upward motion; screen coordinates
         --  grow downward.
         cursorX := clampPointerCoord (Integer (cursorX) + Motion.DX, maxX);
         cursorY := clampPointerCoord (Integer (cursorY) - Motion.DY, maxY);
      end if;
      if desktopLayout.Count > 0 then
         declare
            Visible : constant DL.Pointer_Position := DL.Confine
              (desktopLayout, (DG.Logical_Coordinate (cursorX), DG.Logical_Coordinate (cursorY)));
         begin
            cursorX := Natural (Visible.Point.X);
            cursorY := Natural (Visible.Point.Y);
         end;
      end if;

      --  Unspoofable Greeter and Agent Consent Card are strictly modal:
      --  swallow ALL pointer motion, clicks, right-clicks, and wheel events
      --  before tooltips/clipboard/deskbar/apps so nothing leaks behind them.
      if Desktop_Trust_Domains.Is_Locked then
         dismissTip;
         declare
            newHover : constant Natural range 0 .. 3 :=
              (if pointInRect (cursorX, cursorY, greeterOwnerButtonRect) then 1
               elsif pointInRect (cursorX, cursorY, greeterGuestButtonRect) then 2
               elsif pointInRect (cursorX, cursorY, greeterPINFieldRect) then 3
               else 0);
            procedure Focus_Top_Visible is
               topId : Unsigned_64 := 0;
            begin
               for i in reverse store.Surfaces'Range loop
                  if store.Surfaces (i).used and then not store.Surfaces (i).minimized
                    and then (store.Surfaces (i).flags and SURFACE_FLAG_WINDOW) /= 0
                    and then Desktop_Trust_Domains.Surface_Visible (store.Surfaces (i).ownerDomain)
                  then
                     topId := store.Surfaces (i).id;
                     exit;
                  end if;
               end loop;
               setFocusSurface (topId);
            end Focus_Top_Visible;

            procedure Submit_Owner_Unlock is
               Outcome : Desktop_Trust_Domains.PIN_Unlock_Outcome;
               Retries : Natural := 0;
            begin
               ensureGreeterPIN;
               if greeterShowPIN or else Desktop_Trust_Domains.HWKey_Enrolled_Count > 0 then
                  if not Desktop_Trust_Domains.HWKey_Detected then
                     wipeGreeterPIN;
                     setGreeterNote ("Insert your enrolled USB security key to unlock", True);
                     greeterFocused := Greeter_PIN;
                     damage := unionRect (damage, primaryBounds);
                     return;
                  end if;
                  Desktop_Trust_Domains.Unlock_Owner_With_PIN
                    (nowMonotonic, CuBit.UI.Editor.Content (greeterPIN), Outcome, Retries);
                  wipeGreeterPIN;
                  case Outcome is
                     when Desktop_Trust_Domains.PIN_Unlocked_HWKey =>
                        setGreeterNote ("", False);
                        Focus_Top_Visible;
                        debugPrint ("desktop: seat unlocked via Hardware Security Key" & LF);
                        damage := unionRect (damage, primaryBounds);
                     when Desktop_Trust_Domains.PIN_Unlocked_Local_Fallback =>
                        setGreeterNote ("", False);
                        Focus_Top_Visible;
                        debugPrint ("desktop: seat unlocked (Local Owner)" & LF);
                        damage := unionRect (damage, primaryBounds);
                     when Desktop_Trust_Domains.PIN_Denied_Bad_PIN =>
                        if Retries > 0 then
                           declare
                              R_Img : constant String := Natural'Image (Retries);
                           begin
                              setGreeterNote
                                ("Incorrect PIN (" & R_Img (R_Img'First + 1 .. R_Img'Last)
                                 & " tries left) — try again", True);
                           end;
                        else
                           setGreeterNote ("Incorrect PIN — try again", True);
                        end if;
                        greeterFocused := Greeter_PIN;
                        damage := unionRect (damage, primaryBounds);
                     when Desktop_Trust_Domains.PIN_Denied_Blocked =>
                        setGreeterNote ("Security key PIN blocked — replug key", True);
                        greeterFocused := Greeter_PIN;
                        damage := unionRect (damage, primaryBounds);
                     when Desktop_Trust_Domains.PIN_Not_Set =>
                        setGreeterNote ("No FIDO2 PIN set on key — leave PIN blank for local Owner", True);
                        greeterFocused := Greeter_PIN;
                        damage := unionRect (damage, primaryBounds);
                     when Desktop_Trust_Domains.PIN_Denied_Not_Enrolled =>
                        setGreeterNote ("Key not enrolled yet — leave PIN blank for local Owner", True);
                        greeterFocused := Greeter_PIN;
                        damage := unionRect (damage, primaryBounds);
                     when Desktop_Trust_Domains.PIN_Error =>
                        setGreeterNote ("Security key error — try again or unlock locally", True);
                        greeterFocused := Greeter_PIN;
                        damage := unionRect (damage, primaryBounds);
                  end case;
               else
                  wipeGreeterPIN;
                  setGreeterNote ("", False);
                  Desktop_Trust_Domains.Unlock_Owner (nowMonotonic);
                  Focus_Top_Visible;
                  debugPrint ("desktop: seat unlocked (Local Owner)" & LF);
                  damage := unionRect (damage, primaryBounds);
               end if;
            end Submit_Owner_Unlock;
         begin
            if newHover /= greeterHover then
               greeterHover := newHover;
               damage := unionRect (damage, inflateRect (greeterCardRect, 4));
            end if;
            if leftDown and then not leftWasDown then
               if newHover = 3 then
                  greeterFocused := Greeter_PIN;
                  greeterPressing := 0;
                  damage := unionRect (damage, inflateRect (greeterCardRect, 4));
               elsif newHover in 1 | 2 then
                  greeterFocused := (if newHover = 1 then Greeter_Owner else Greeter_Guest);
                  greeterPressing := newHover;
                  damage := unionRect (damage, inflateRect (greeterCardRect, 4));
               else
                  greeterPressing := 0;
               end if;
            elsif not leftDown and then leftWasDown then
               declare
                  Hit : constant Natural range 0 .. 2 :=
                    (if greeterPressing /= 0 and then greeterPressing = newHover
                     then greeterPressing else 0);
               begin
                  greeterPressing := 0;
                  if Hit = 1 then
                     Submit_Owner_Unlock;
                  elsif Hit = 2 then
                     declare
                        guestOK : Boolean := False;
                     begin
                        wipeGreeterPIN;
                        Desktop_Trust_Domains.Enter_Guest (nowMonotonic, guestOK);
                        if guestOK then
                           Focus_Top_Visible;
                           debugPrint ("desktop: seat switched to Ephemeral Guest Zone" & LF);
                           damage := unionRect (damage, primaryBounds);
                        else
                           damage := unionRect (damage, inflateRect (greeterCardRect, 4));
                        end if;
                     end;
                  else
                     damage := unionRect (damage, inflateRect (greeterCardRect, 4));
                  end if;
               end;
            end if;
         end;
         scheduleRedrawRect (damage);
         lastButtons := buttons;
         cursorStyle := (if greeterHover = 3 then POINTER_TEXT else POINTER_DEFAULT);
         scheduleCursorPresent;
         return;
      end if;

      if osSealPairOpen then
         dismissTip;
         declare
            newHover : constant Natural range 0 .. 3 :=
              (if pointInRect (cursorX, cursorY, osSealAlgoButtonRect) then 1
               elsif pointInRect (cursorX, cursorY, osSealCancelButtonRect) then 2
               elsif pointInRect (cursorX, cursorY, osSealConfirmButtonRect) then 3
               else 0);
         begin
            if newHover /= osSealPairHover then
               osSealPairHover := newHover;
               damage := unionRect (damage, inflateRect (osSealPairCardRect, 4));
            end if;
            if leftDown and then not leftWasDown then
               osSealPairPressing := newHover;
               if newHover = 2 then
                  osSealPairFocused := 0;
               elsif newHover = 3 then
                  osSealPairFocused := 1;
               end if;
               damage := unionRect (damage, inflateRect (osSealPairCardRect, 4));
            elsif not leftDown and then leftWasDown then
               declare
                  Hit : constant Natural range 0 .. 3 :=
                    (if osSealPairPressing /= 0 and then osSealPairPressing = newHover
                     then osSealPairPressing else 0);
               begin
                  osSealPairPressing := 0;
                  if Hit = 1 then
                     regenerateOSSealPair (Use_SHA1 => not osSealPairUseSHA1);
                     damage := unionRect (damage, primaryBounds);
                  elsif Hit = 2 then
                     closeOSSealPair (Confirmed => False);
                     damage := unionRect (damage, primaryBounds);
                  elsif Hit = 3 then
                     closeOSSealPair (Confirmed => True);
                     damage := unionRect (damage, primaryBounds);
                  else
                     damage := unionRect (damage, inflateRect (osSealPairCardRect, 4));
                  end if;
               end;
            end if;
         end;
         scheduleRedrawRect (damage);
         lastButtons := buttons;
         cursorStyle := POINTER_DEFAULT;
         scheduleCursorPresent;
         return;
      end if;

      if authorityModalOpen then
         dismissTip;
         declare
            newHover : constant Natural range 0 .. 2 :=
              (if pointInRect (cursorX, cursorY, authorityRefreshButtonRect) then 1
               elsif pointInRect (cursorX, cursorY, authorityCloseButtonRect) then 2
               else 0);
         begin
            if newHover /= authorityModalHover then
               authorityModalHover := newHover;
               damage := unionRect (damage, inflateRect (authorityModalCardRect, 4));
            end if;
            if leftDown and then not leftWasDown then
               if not pointInRect (cursorX, cursorY, authorityModalCardRect) then
                  closeAuthorityModal;
                  damage := unionRect (damage, primaryBounds);
               else
                  authorityModalPressing := newHover;
                  if newHover = 1 then
                     authorityModalFocused := 1;
                  elsif newHover = 2 then
                     authorityModalFocused := 0;
                  end if;
                  damage := unionRect (damage, inflateRect (authorityModalCardRect, 4));
               end if;
            elsif not leftDown and then leftWasDown then
               declare
                  Hit : constant Natural range 0 .. 2 :=
                    (if authorityModalPressing /= 0 and then authorityModalPressing = newHover
                     then authorityModalPressing else 0);
               begin
                  authorityModalPressing := 0;
                  if Hit = 1 then
                     refreshAuthorityModal;
                     damage := unionRect (damage, primaryBounds);
                  elsif Hit = 2 then
                     closeAuthorityModal;
                     damage := unionRect (damage, primaryBounds);
                  else
                     damage := unionRect (damage, inflateRect (authorityModalCardRect, 4));
                  end if;
               end;
            end if;
         end;
         scheduleRedrawRect (damage);
         lastButtons := buttons;
         cursorStyle := POINTER_DEFAULT;
         scheduleCursorPresent;
         return;
      end if;

      if Desktop_Agent_Consent.Prompt_Visible then
         dismissTip;
         declare
            newHover : constant Natural range 0 .. 3 :=
              (if pointInRect (cursorX, cursorY, agentLifetimeRect) then 1
               elsif pointInRect (cursorX, cursorY, agentDenyButtonRect) then 2
               elsif pointInRect (cursorX, cursorY, agentApproveButtonRect) then 3
               else 0);
         begin
            if newHover /= consentHover then
               consentHover := newHover;
               if newHover = 2 then
                  consentFocused := 0;
               elsif newHover = 3 then
                  consentFocused := 1;
               end if;
               damage := unionRect (damage, inflateRect (agentConsentCardRect, 6));
            end if;
            if leftDown and then not leftWasDown then
               consentPressing := newHover;
               damage := unionRect (damage, inflateRect (agentConsentCardRect, 6));
               if pointInRect (cursorX, cursorY, agentCheckboxRect (1)) then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Build_Test);
               elsif pointInRect (cursorX, cursorY, agentCheckboxRect (2)) then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Upgrade_Apps);
               elsif pointInRect (cursorX, cursorY, agentCheckboxRect (3)) then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Capture_Screen);
               elsif pointInRect (cursorX, cursorY, agentCheckboxRect (4)) then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Network_LAN);
               elsif pointInRect (cursorX, cursorY, agentCheckboxRect (5)) then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Read_Personal);
               elsif newHover = 1 then
                  Desktop_Agent_Consent.Cycle_Lifetime;
               elsif newHover = 2 then
                  Desktop_Agent_Consent.Deny;
                  consentPressing := 0;
                  damage := unionRect (damage, primaryBounds);
               elsif newHover = 3 then
                  Desktop_Agent_Consent.Approve (nowMonotonic);
                  consentPressing := 0;
                  damage := unionRect (damage, primaryBounds);
               end if;
            elsif not leftDown and then leftWasDown and then consentPressing /= 0 then
               consentPressing := 0;
               damage := unionRect (damage, inflateRect (agentConsentCardRect, 6));
            end if;
         end;
         scheduleRedrawRect (damage);
         lastButtons := buttons;
         cursorStyle := POINTER_DEFAULT;
         scheduleCursorPresent;
         return;
      end if;

      if Desktop_Shutdown.Current in Desktop_Shutdown.Confirming | Desktop_Shutdown.Refused then
         dismissTip;
         declare
            oldR     : constant Rect := shutdownDialogRect;
            newHover : constant Natural range 0 .. 2 :=
              (if pointInRect (cursorX, cursorY, shutdownButtonRect (False)) then 1
               elsif pointInRect (cursorX, cursorY, shutdownButtonRect (True)) then 2
               else 0);
         begin
            if newHover /= shutdownHover then
               shutdownHover := newHover;
               if newHover = 1 then
                  shutdownFocused := 0;
               elsif newHover = 2 then
                  shutdownFocused := 1;
               end if;
               damage := unionRect (damage, inflateRect (oldR, DROP_SHADOW_DEPTH + 4));
            end if;
            if leftDown and then not leftWasDown then
               shutdownPressing := newHover;
               if newHover /= 0 then
                  damage := unionRect (damage, inflateRect (oldR, DROP_SHADOW_DEPTH + 4));
               end if;
            elsif not leftDown and then leftWasDown then
               declare
                  Hit : constant Natural range 0 .. 2 :=
                    (if shutdownPressing /= 0 and then shutdownPressing = newHover
                     then shutdownPressing else 0);
               begin
                  shutdownPressing := 0;
                  damage := unionRect (damage, inflateRect (oldR, DROP_SHADOW_DEPTH + 4));
                  if Hit = 2 then
                     if Desktop_Shutdown.Current = Desktop_Shutdown.Confirming then
                        Desktop_Shutdown.Confirm;
                     else
                        Desktop_Shutdown.Dismiss;
                     end if;
                     shutdownHover := 0;
                  elsif Hit = 1 then
                     Desktop_Shutdown.Cancel;
                     Desktop_Shutdown.Dismiss;
                     shutdownHover := 0;
                  end if;
                  damage := unionRect (damage, inflateRect (shutdownDialogRect, DROP_SHADOW_DEPTH + 4));
               end;
            end if;
         end;
         scheduleRedrawRect (damage);
         lastButtons := buttons;
         cursorStyle := POINTER_DEFAULT;
         scheduleCursorPresent;
         return;
      end if;

      --  Track pointer hover over Deskbar Seat & Agent toolkit buttons.
      if shellSurfaceVisible then
         declare
            newSeatH  : constant Boolean := pointInRect (cursorX, cursorY, seatChipRect);
            newPauseH : constant Boolean := pointInRect (cursorX, cursorY, agentPauseRect);
            newWipeH  : constant Boolean := pointInRect (cursorX, cursorY, agentWipeRect);
         begin
            if newSeatH /= seatButtonHover
              or else newPauseH /= agentPauseHover
              or else newWipeH /= agentWipeHover
            then
               seatButtonHover := newSeatH;
               agentPauseHover := newPauseH;
               agentWipeHover := newWipeH;
               damage := unionRect (damage, taskbarRect);
            end if;
         end;
      end if;

      --  Tooltips follow the resting pointer; a press, release or wheel
      --  hides them.
      if leftTransition or else dz /= 0 or else buttons /= lastButtons then
         dismissTip;
      elsif pointerMoved then
         pointTip (cursorX, cursorY);
      end if;

      --  The clipboard manager takes the pointer while open: a click on a
      --  row pastes it, a click elsewhere closes the manager.
      if clipboardMenuOpen and then pointerSurfaceId = 0 and then
        dragMode = DRAG_NONE
      then
         if leftDown and then not leftWasDown then
            declare
               r : constant Rect := clipboardMenuRect;
               hit : Boolean := False;
               use type Clipboard_Store.Slot_Count;
            begin
               if pointInRect (cursorX, cursorY, r) and then
                 cursorY >= r.y + CLIP_HEADER_H
               then
                  Clipboard_Menu.Select_Visible
                    (clipboardMenu, (cursorY - r.y - CLIP_HEADER_H) / CLIP_ROW_H, hit);
               end if;
               damage := unionRect (damage, inflateRect (r, 4));
               clipboardMenuOpen := False;
               if hit and then clipboardMenu.Selected /= 0 then
                  clipboardPasteChosen (clipboardMenu.Slots (clipboardMenu.Selected));
               end if;
               scheduleRedrawRect (damage);
            end;
         end if;
         lastButtons := buttons;
         cursorStyle := POINTER_DEFAULT;
         scheduleCursorPresent;
         return;
      end if;

      --  The Deskbar (UI-027) owns presses on its status button, its open
      --  panel or window list and the toast, and keeps each gesture through
      --  its release: never half a gesture to the focused application. A
      --  press outside an open panel or list closes it.
      if shellSurfaceVisible and then pointerSurfaceId = 0 and then
        dragMode = DRAG_NONE and then
        (deskbarPointerCapture or else
         (leftDown and then not leftWasDown and then
          (pointInRect (cursorX, cursorY, statusRect) or else deskbarPanelOpen or else
           groupListOpen or else (toastShown and then pointInRect (cursorX, cursorY, toastRect)))))
      then
         if leftDown and then not leftWasDown then
            deskbarPointerCapture := True;
            leaveTaskbarFocus (damage);
            deskbarPress (cursorX, cursorY, damage);
         elsif deskbarPanelOpen then
            --  A drag (the volume slider) and the release that ends it.
            panelPointer (cursorX, cursorY, leftDown, False, not leftDown and then leftWasDown, damage);
         end if;
         if not leftDown then
            deskbarPointerCapture := False;
         end if;
         scheduleRedrawRect (damage);
         lastButtons := buttons;
         cursorStyle := POINTER_DEFAULT;
         scheduleCursorPresent;
         return;
      end if;

      --  Moving away, using another button or scrolling breaks the sequence,
      --  even if the pointer later returns to the first click's position.
      CuBit.Click_Sequences.Motion (titleClicks, (cursorX, cursorY));
      if dz /= 0 or else (buttons and not Unsigned_64'(1)) /= 0 then
         CuBit.Click_Sequences.Reset (titleClicks);
      end if;

      if pointerSurfaceId /= 0 then
         idx := findSurface (pointerSurfaceId);
         if idx >= 0 and then store.Surfaces (SurfaceIndex (idx)).appKind = APP_SETTINGS then
            declare Before : constant Rect := damage; begin
               Settings_Pointer (SurfaceIndex (idx), leftDown, False, not leftDown and leftWasDown, damage);
               sceneDamage := sceneDamage or damage /= Before;
            end;
         end if;
         if deliverMove then
            queuePointer (INPUT_POINTER_MOVE,
                          pointerSurfaceId,
                          cursorX,
                          cursorY,
                          buttons);
         end if;
         if dz /= 0 then
            queuePointerWheel
              (pointerSurfaceId, cursorX, cursorY, buttons, dz);
         end if;
      elsif focusSurface /= 0 then
         if deliverMove then
            declare
               fidx : constant Integer := findSurface (focusSurface);
               inside : constant Boolean :=
                 fidx >= 0 and then pointInRect (cursorX, cursorY, clientRect (store.Surfaces (SurfaceIndex (fidx))));
               oldIdx : constant Integer := (if hoverInsideId = 0 then -1 else findSurface (hoverInsideId));
            begin
               if oldIdx >= 0 and then (hoverInsideId /= focusSurface or else not inside) then
                  declare
                     c : constant Rect := clientRect (store.Surfaces (SurfaceIndex (oldIdx)));
                  begin
                     queuePointer (INPUT_POINTER_MOVE, hoverInsideId, c.x + c.w, c.y, buttons);
                  end;
               end if;
               hoverInsideId := (if inside then focusSurface else 0);
            end;
            queuePointerIfClient (INPUT_POINTER_MOVE,
                                  focusSurface,
                                  cursorX,
                                  cursorY,
                                  buttons);
         end if;
         if dz /= 0 then
            wheelIdx := hitSurface (cursorX, cursorY);
            if wheelIdx >= 0 and then store.Surfaces (SurfaceIndex (wheelIdx)).owner = No_Process
              and then store.Surfaces (SurfaceIndex (wheelIdx)).appKind = APP_SETTINGS
            then
               Settings_Wheel (SurfaceIndex (wheelIdx), dz, damage);
            elsif wheelIdx >= 0 then
               queuePointerWheel
                 (store.Surfaces (SurfaceIndex (wheelIdx)).id,
                  cursorX,
                  cursorY,
                  buttons,
                  dz);
            else
               queuePointerWheel (focusSurface, cursorX, cursorY, buttons, dz);
            end if;
         end if;
      end if;

      --  The Apps menu follows the pointer: a resting category opens
      --  (Desktop_Launch_Menus.Tick), a submenu entry is selected, and
      --  right-clicking a submenu entry opens the "Open in Zone" popup.
      if launchMenuOpen and then not leftDown then
         declare
            before     : constant LM.Menu_State := launchMenuState;
            beforeZone : constant Natural := launchZoneHover;
            area       : constant Rect := launchMenuArea;
            subItem    : constant Natural := hitLaunchSubItem (cursorX, cursorY);
            zoneItem   : constant Natural := hitLaunchZoneItem (cursorX, cursorY);
         begin
            if launchZoneOpen and then pointInRect (cursorX, cursorY, launchZoneMenuRect) then
               launchZoneHover := zoneItem;
            elsif subItem > 0 then
               if launchZoneOpen and then subItem /= launchZoneSubItem then
                  launchZoneOpen := False;
                  launchZoneHover := 0;
               end if;
               LM.Hover_Item (launchMenuState, subItem);
            elsif pointInRect (cursorX, cursorY, launchMenuRect) then
               if launchZoneOpen then
                  launchZoneOpen := False;
                  launchZoneHover := 0;
               end if;
               LM.Hover_Row (launchMenuState, launchMenu, hitLaunchItem (cursorX, cursorY));
            end if;
            if not Desktop_Launch_Menus."=" (launchMenuState, before)
              or else launchZoneHover /= beforeZone
            then
               damage := unionRect (damage, inflateRect (unionRect (area, launchMenuArea), 4));
            end if;
         end;
      end if;

      --  Right-click on an Apps submenu item opens the "Open in Zone" picker.
      if launchMenuOpen and then (buttons and 2) /= 0 and then (lastButtons and 2) = 0 then
         declare
            use type Desktop_Launch.Entry_Kind;
            area : constant Rect := launchMenuArea;
            subItem : constant Natural := hitLaunchSubItem (cursorX, cursorY);
            entryIdx : constant Natural :=
              (if subItem > 0 then LM.Entry_Of (launchMenu, launchMenuState.Open, subItem) else 0);
         begin
            if entryIdx in 1 .. launchMenu.Count
              and then launchMenu.Entries (entryIdx).Kind = Desktop_Launch.Launch_Program
              and then not Desktop_Trust_Domains.Is_Guest_Active
            then
               Desktop_Trust_Domains.Refresh (nowMonotonic, Force => True);
               if Desktop_Trust_Domains.Launchable_Zone_Count > 0 then
                  launchZoneOpen := True;
                  launchZoneEntry := entryIdx;
                  launchZoneSubItem := subItem;
                  launchZoneHover := 0;
                  damage := unionRect (damage, inflateRect (unionRect (area, launchMenuArea), 4));
                  handledChromeClick := True;
               end if;
            elsif launchZoneOpen then
               launchZoneOpen := False;
               launchZoneHover := 0;
               damage := unionRect (damage, inflateRect (area, 4));
               handledChromeClick := True;
            end if;
         end;
      end if;

      if leftDown and then not leftWasDown then
         leaveTaskbarFocus (damage);
         if shellSurfaceVisible and then
            pointInRect (cursorX, cursorY, agentWipeRect)
         then
            Desktop_Agent_Consent.Wipe;
            damage := unionRect (damage, taskbarRect);
            handledChromeClick := True;
         elsif shellSurfaceVisible and then
            pointInRect (cursorX, cursorY, agentPauseRect)
         then
            Desktop_Agent_Consent.Toggle_Pause (nowMonotonic);
            damage := unionRect (damage, taskbarRect);
            handledChromeClick := True;
         elsif shellSurfaceVisible and then
            pointInRect (cursorX, cursorY, seatChipRect)
         then
            releaseHeldSurfaceKeys;
            Desktop_Clipboard.Revoke_Gestures;
            closeClipboardMenu (damage);
            closeDeskbarPanel (damage);
            closeGroupList (damage);
            launchMenuOpen := False;
            if Desktop_Trust_Domains.Is_Guest_Active then
               Desktop_Trust_Domains.Exit_Guest (nowMonotonic);
               setFocusSurface (0);
               debugPrint ("desktop: Ephemeral Guest Zone revoked; seat locked to Greeter" & LF);
            else
               closeOSSealPair (Confirmed => False);
               Desktop_Trust_Domains.Lock_Seat;
               Desktop_Trust_Domains.Refresh (nowMonotonic, Force => True);
               resetGreeterState;
               pointerSurfaceId := 0;
               dragMode := DRAG_NONE;
               deskbarPointerCapture := False;
               setFocusSurface (0);
               debugPrint ("desktop: seat locked (Greeter)" & LF);
            end if;
            damage := unionRect (damage, primaryBounds);
            handledChromeClick := True;
         elsif shellSurfaceVisible and then
            pointInRect (cursorX, cursorY, launchButtonRect)
         then
            damage := unionRect (damage, inflateRect (launchMenuArea, 4));
            launchMenuOpen := not launchMenuOpen;
            launchZoneOpen := False;
            launchZoneHover := 0;
            if launchMenuOpen then
               releaseHeldSurfaceKeys;
               Desktop_Launch_Refresh.Request;
               Desktop_Trust_Domains.Refresh (nowMonotonic, Force => False);
               LM.Reset (launchMenuState);
            end if;
            damage := unionRect
              (damage,
               inflateRect (unionRect (launchButtonRect, launchMenuArea), 4));
            handledChromeClick := True;
         elsif launchMenuOpen and then launchZoneOpen and then
            pointInRect (cursorX, cursorY, launchZoneMenuRect)
         then
            declare
               zIdx : constant Natural := hitLaunchZoneItem (cursorX, cursorY);
               zId  : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;
               zLbl : Desktop_Trust_Domains.DCA.Label_Text;
               zLen : Desktop_Trust_Domains.DCA.Label_Length;
               zAcc : Unsigned_32;
               zSh  : Boolean;
               pragma Unreferenced (zLbl, zLen, zAcc, zSh);
            begin
               damage := unionRect (damage, inflateRect (launchMenuArea, 4));
               if zIdx > 0 and then launchZoneEntry in 1 .. launchMenu.Count then
                  Desktop_Trust_Domains.Launchable_Zone_At (zIdx, zId, zLbl, zLen, zAcc, zSh);
                  launchZoneOpen := False;
                  launchZoneHover := 0;
                  launchMenuOpen := False;
                  performLaunchAction (launchZoneEntry, damage, overrideDomain => zId);
               end if;
            end;
            handledChromeClick := True;
         elsif launchMenuOpen and then
            pointInRect (cursorX, cursorY, launchSubmenuRect)
         then
            declare
               index : constant Natural := hitLaunchSubItem (cursorX, cursorY);
               entryIndex : constant Natural :=
                 (if index > 0 then LM.Entry_Of (launchMenu, launchMenuState.Open, index) else 0);
            begin
               damage := unionRect (damage, inflateRect (launchMenuArea, 4));
               if entryIndex > 0 then
                  launchZoneOpen := False;
                  launchZoneHover := 0;
                  launchMenuOpen := False;
                  performLaunchAction (entryIndex, damage);
               end if;
            end;
            handledChromeClick := True;
         elsif launchMenuOpen and then
            pointInRect (cursorX, cursorY, launchMenuRect)
         then
            declare
               result : LM.Choice;
               use type LM.Choice;
            begin
               damage := unionRect (damage, inflateRect (launchMenuArea, 4));
               launchZoneOpen := False;
               launchZoneHover := 0;
               LM.Click_Row (launchMenuState, launchMenu, hitLaunchItem (cursorX, cursorY), result);
               if result in LM.Shut_Down | LM.Restart then
                  launchMenuOpen := False;
                  releaseHeldSurfaceKeys;
                  shutdownFocused := 1;
                  shutdownHover := 0;
                  shutdownPressing := 0;
                  if result = LM.Restart then
                     Desktop_Shutdown.Ask_Restart;
                  else
                     Desktop_Shutdown.Ask;
                  end if;
                  damage := unionRect (damage, inflateRect (shutdownDialogRect, DROP_SHADOW_DEPTH + 4));
               end if;
               damage := unionRect (damage, inflateRect (launchMenuArea, 4));
            end;
            handledChromeClick := True;
         elsif launchMenuOpen then
            damage := unionRect (damage, inflateRect (launchMenuArea, 4));
            launchZoneOpen := False;
            launchZoneHover := 0;
            launchMenuOpen := False;
         end if;

         taskIdx := hitTaskButton (cursorX, cursorY);
         if not handledChromeClick and then taskIdx >= 0 then
            activateTask (SurfaceIndex (taskIdx), damage);
            handledChromeClick := True;
         end if;

         idx := hitSurface (cursorX, cursorY);
         if not handledChromeClick and then idx >= 0 then
            clickedId := store.Surfaces (SurfaceIndex (idx)).id;
            dragMode := hitMode (store.Surfaces (SurfaceIndex (idx)), cursorX, cursorY);
            titlePress :=
              cursorY < store.Surfaces (SurfaceIndex (idx)).y + TITLE_HEIGHT and then
              dragMode in DRAG_NONE | DRAG_MOVE;
            if titlePress and then buttons = 1 then
               CuBit.Click_Sequences.Press
                 (titleClicks, CuBit.Click_Sequences.Target_ID (clickedId),
                  (cursorX, cursorY), Click_Ms, clickKind);
            else
               CuBit.Click_Sequences.Reset (titleClicks);
            end if;
            tracePointer
              ("hit-down",
               clickedId,
               Unsigned_64 (idx),
               Unsigned_64 (Pointer_Action'Enum_Rep (dragMode)));

            if dragMode = HIT_CLOSE then
               --  Window buttons are evaluated against the surface that was
               --  under the pointer at mouse-down. Raising can reshuffle the
               --  surface table, so always refind by id before mutating the
               --  window. This keeps a stale slot from closing/minimizing the
               --  wrong window when several windows overlap.
               focusAndRaiseSurface (SurfaceIndex (idx), damage);
               idx := findSurface (clickedId);
               if idx >= 0 then
                  closeSurface (SurfaceIndex (idx), damage);
               end if;
               dragMode := DRAG_NONE;
            elsif dragMode = HIT_MINIMIZE then
               focusAndRaiseSurface (SurfaceIndex (idx), damage);
               idx := findSurface (clickedId);
               if idx >= 0 then
                  minimizeSurface (SurfaceIndex (idx), damage);
               end if;
               dragMode := DRAG_NONE;
            elsif dragMode = HIT_DOMAIN_PILL then
               focusAndRaiseSurface (SurfaceIndex (idx), damage);
               idx := findSurface (clickedId);
               if idx >= 0 then
                  openAuthorityModal
                    (store.Surfaces (SurfaceIndex (idx)).owner,
                     store.Surfaces (SurfaceIndex (idx)).ownerDomain);
                  damage := unionRect (damage, primaryBounds);
               end if;
               dragMode := DRAG_NONE;
            else
               focusAndRaiseSurface (SurfaceIndex (idx), damage);
               idx := findSurface (clickedId);
               if idx >= 0 then
                  if dragMode = HIT_MAXIMIZE or else
                    (titlePress and then
                     clickKind = CuBit.Click_Sequences.Double_Press)
                  then
                     toggleMaximizeSurface (SurfaceIndex (idx), damage);
                     if titlePress then
                        tracePointer
                          ("title-double", clickedId,
                           Boolean'Pos (store.Surfaces (SurfaceIndex (idx)).maximized),
                           0);
                     end if;
                     dragMode := DRAG_NONE;
                  elsif titlePress and then store.Surfaces (SurfaceIndex (idx)).maximized then
                     --  Maximized captions are still chrome, not client area.
                     --  Single presses do not start a move; a pair restores.
                     null;
                  elsif dragMode = DRAG_NONE then
                     pointerSurfaceId := clickedId;
                     if store.Surfaces (SurfaceIndex (idx)).appKind = APP_SETTINGS then
                        Settings_Pointer (SurfaceIndex (idx), True, True, False, damage);
                     end if;
                     queuePointerIfClient (INPUT_POINTER_DOWN,
                                           clickedId,
                                           cursorX,
                                           cursorY,
                                           buttons);
                  else
                     dragSurfaceId := clickedId;
                     dragOffsetX := cursorX - store.Surfaces (SurfaceIndex (idx)).x;
                     dragOffsetY := cursorY - store.Surfaces (SurfaceIndex (idx)).y;
                     dragPreviewRect := surfaceRect (store.Surfaces (SurfaceIndex (idx)));
                     if dragMode = DRAG_MOVE then
                        --  The existing surface is already the first
                        --  presented position. Moves can reuse its attached
                        --  buffer directly; resizes retain the outline preview
                        --  until a new client buffer is configured.
                        dragPreviewValid := False;
                        dragPresentedRect := dragPreviewRect;
                        dragPresentedValid := True;
                        prepareMoveBase (clickedId);
                        -- No focus/z-order/menu damage and no pointer motion:
                        -- this press only arms a possible drag/double click.
                        if nativeScene and then not pointerMoved and then
                          isEmpty (damage)
                        then sceneDamage := False; end if;
                     else
                        dragPreviewValid := dragMode /= DRAG_NONE;
                        dragPresentedValid := False;
                        dragBaseReady := False;
                     end if;
                  end if;
               end if;
            end if;
         end if;
         if not titlePress then
            CuBit.Click_Sequences.Reset (titleClicks);
         end if;
      elsif not leftDown and then leftWasDown
      then
         if CuBit.Click_Sequences.Needs_Release (titleClicks) then
            CuBit.Click_Sequences.Release
              (titleClicks, (cursorX, cursorY), Click_Ms);
         end if;
         if pointerSurfaceId /= 0 then
            queuePointer (INPUT_POINTER_UP,
                          pointerSurfaceId,
                          cursorX,
                          cursorY,
                          buttons);
            pointerSurfaceId := 0;
         elsif dragMode /= DRAG_NONE and then dragSurfaceId /= 0 then
            idx := findSurface (dragSurfaceId);
            if idx >= 0 and then
              (dragPreviewValid or else dragMode = DRAG_MOVE)
            then
               oldBounds := surfaceRect (store.Surfaces (SurfaceIndex (idx)));
               -- The release packet may carry the final pointer movement.
               -- Commit that position even when no held-button motion packet
               -- updated the preview before release.
               newBounds := previewRectFromPointer (store.Surfaces (SurfaceIndex (idx)));

               store.Surfaces (SurfaceIndex (idx)).x := newBounds.x;
               store.Surfaces (SurfaceIndex (idx)).y := newBounds.y;
               store.Surfaces (SurfaceIndex (idx)).w := newBounds.w;
               store.Surfaces (SurfaceIndex (idx)).h := newBounds.h;
               store.Surfaces (SurfaceIndex (idx)).serial :=
                  store.Surfaces (SurfaceIndex (idx)).serial + 1;
               if dragMode /= DRAG_MOVE and then
                 store.Surfaces (SurfaceIndex (idx)).owner /= No_Process
               then
                  queueConfigure (store.Surfaces (SurfaceIndex (idx)).id,
                                  Unsigned_64 (newBounds.w),
                                  Unsigned_64 (newBounds.h));
               end if;

               if nativeScene and then dragMode = DRAG_MOVE and then
                 dragPresentedValid and then dragPresentedRect = newBounds and then
                 oldBounds = newBounds and then not pointerMoved and then isEmpty (damage)
               then sceneDamage := False; end if;

               --  Ensure a final position that arrived just before release is
               --  presented even if this pass has not painted the drag yet.
               if dragMode /= DRAG_MOVE or else not dragPresentedValid or else
                 dragPresentedRect /= newBounds
               then
               damage := unionRect
                 (damage,
                  transitionDamage
                    (oldBounds, newBounds, dragPresentedRect,
                     dragPresentedValid));
               end if;
               tracePointer
                 ("drag-up", dragSurfaceId,
                  Unsigned_64 (newBounds.x), Unsigned_64 (newBounds.y));
            end if;
         end if;

         endDrag;
      elsif not leftDown then
         endDrag;
      end if;

      if leftDown and then dragMode /= DRAG_NONE and then dragSurfaceId /= 0 then
         idx := findSurface (dragSurfaceId);
         if idx >= 0 then
            declare
               Previous : constant Rect := dragPreviewRect;
            begin
               dragPreviewRect := previewRectFromPointer (store.Surfaces (SurfaceIndex (idx)));
               if dragPreviewRect /= Previous then sceneDamage := True; end if;
            end;
            if dragMode = DRAG_MOVE then
               store.Surfaces (SurfaceIndex (idx)).x := dragPreviewRect.x;
               store.Surfaces (SurfaceIndex (idx)).y := dragPreviewRect.y;
            end if;
            --  The compositor frame compares the last drag geometry actually
            --  presented with this latest position. Intermediate mouse
            --  positions drained in the same pass require no repaint at all.
         end if;
      end if;

      updateChromeHover (damage);
      cursorStyle := cursorStyleAtPointer;
      lastButtons := buttons;
      --  The hardware pointer follows every motion, including drags, menus
      --  and hovers that also schedule a scene repaint (the repaint path
      --  never moves the plane).
      updatePointerPlane;
      if sceneDamage or else not isEmpty (damage) then
         scheduleRedrawRect
           (inflateRect (unionRect (damage, unionRect (oldCursor, cursorRect)), 2));
      elsif not nativeScene or else oldCursor /= cursorRect or else oldCursorStyle /= cursorStyle then
         scheduleCursorPresent;
      end if;
      if pointerMoved and then pendingMotionUs = Compositor_Elapsed.Unavailable then
         pendingMotionUs := timingNow;
      end if;
   end handleMouseMotion;

   procedure acceptSourceReport
     (report        : CuBit.Input.Source_Report;
      accepted      : out Boolean;
      discontinuity : out Boolean;
      seatButtons   : out Unsigned_64)
   is
      slot : Integer := -1;
   begin
      accepted := False;
      discontinuity := False;
      seatButtons := lastButtons;

      for i in inputSources'Range loop
         if inputSources (i).used and then
            inputSources (i).identity = report.sourceIdentity and then
            inputSources (i).device = report.device
         then
            slot := i;
            exit;
         end if;
      end loop;

      if slot < 0 then
         for i in inputSources'Range loop
            if not inputSources (i).used then
               slot := i;
               exit;
            end if;
         end loop;
      end if;

      if slot < 0 or else
         (report.device = CuBit.Input.KEYBOARD and then
          report.delivery /= CuBit.Input.ORDERED_TRANSITION) or else
         (report.device = CuBit.Input.RELATIVE_POINTER and then
          report.delivery /= CuBit.Input.ACCUMULABLE_DISPLACEMENT) or else
         (report.device = CuBit.Input.ABSOLUTE_POINTER and then
          report.delivery /= CuBit.Input.REPLACEABLE_STATE)
      then
         statsSourceRejects := statsSourceRejects + 1;
         if slot < 0 then DI.Reject (Input_Diagnostic, DI.Table_Full);
         else DI.Reject (Input_Diagnostic, DI.Delivery); end if;
         return;
      end if;
      if report.device = CuBit.Input.ABSOLUTE_POINTER and then
        not Absolute_Pointer.Valid_Payload (report.payload)
      then
         statsSourceRejects := statsSourceRejects + 1;
         DI.Reject (Input_Diagnostic, DI.Malformed);
         return;
      end if;

      declare
         source : InputSourceState renames
           inputSources (InputSourceIndex (slot));
      begin
         --  Replaying a duplicate can synthesize a second key or button
         --  transition, so duplicates are rejected rather than resynchronized.
         if source.used and then
            source.generation = report.generation and then
            source.sequence = report.sequence
         then
            statsSourceRejects := statsSourceRejects + 1;
            DI.Reject (Input_Diagnostic, DI.Replayed);
            return;
         end if;

         discontinuity := report.flags (CuBit.Input.RESYNCHRONIZE) or else
           (source.used and then
             (source.generation /= report.generation or else
              not CuBit.Input.Is_Immediate_Successor
                (source.sequence, report.sequence)));

         if not source.used then
            DI.New_Source (Input_Diagnostic);
            if report.device = CuBit.Input.ABSOLUTE_POINTER then
               debugPrint ("desktop: absolute pointer source on output 0" & LF);
            end if;
            --  One line per new input source (its publisher): evidence that
            --  each driver instance's input reaches Desktop.
            debugPrint ("desktop: input source " &
              (case report.device is
                  when CuBit.Input.KEYBOARD => "keyboard",
                  when CuBit.Input.RELATIVE_POINTER => "relative-pointer",
                  when CuBit.Input.ABSOLUTE_POINTER => "absolute-pointer") & " publisher" &
              Unsigned_64'Image (report.sourceIdentity) & LF);
         end if;
         source.used := True;
         source.identity := report.sourceIdentity;
         source.device := report.device;
         source.generation := report.generation;
         source.sequence := report.sequence;
         if report.device in CuBit.Input.RELATIVE_POINTER | CuBit.Input.ABSOLUTE_POINTER then
            source.buttons := report.snapshot and 16#FF#;
         end if;
      end;

      seatButtons := 0;
      for i in inputSources'Range loop
         if inputSources (i).used and then
            inputSources (i).device in CuBit.Input.RELATIVE_POINTER | CuBit.Input.ABSOLUTE_POINTER
         then
            seatButtons := seatButtons or inputSources (i).buttons;
         end if;
      end loop;

      DI.Accepted (Input_Diagnostic, seatButtons, discontinuity);
      if discontinuity then
         statsSourceGaps := statsSourceGaps + 1;
      end if;
      accepted := True;
   end acceptSourceReport;

   --  Keyboard auto-repeat (Key_Repeat). A key goes to one destination,
   --  chosen from the state below before delivering it changes anything;
   --  its repeats go the same way or stop.
   function keyDestination
     (key : UIK.Key; release : Boolean; hardwareOrigin : Boolean := True)
     return KR.Destination
   is
   begin
      if DKP.Classify_Secure_Attention
           (keyPolicy, key, release, hardwareOrigin) /= DKP.Not_Attention
      then
         return KR.Secure_Attention;
      elsif key in UIK.Mute | UIK.Volume_Down | UIK.Volume_Up then
         return KR.Volume_Control;
      elsif Desktop_Trust_Domains.Is_Locked
        or else osSealPairOpen
        or else authorityModalOpen
        or else Desktop_Agent_Consent.Prompt_Visible
      then
         return KR.Apps_Menu;
      elsif key in UIK.Left_Super | UIK.Right_Super then
         return KR.Super_Key;
      elsif desktopSuperDown then
         return KR.Super_Chord;
      elsif deskbarPanelOpen or else groupListOpen or else deskbarFocus /= No_Focus then
         return KR.Deskbar;
      elsif clipboardMenuOpen then
         return KR.Clipboard_Manager;
      --  The shutdown confirmation owns the keyboard as the Apps menu does.
      elsif launchMenuOpen
        or else Desktop_Shutdown.Current in Desktop_Shutdown.Confirming | Desktop_Shutdown.Refused
      then
         return KR.Apps_Menu;
      elsif toastShown and then key = UIK.Escape then
         return KR.Notice_Toast;
      --  Once a shell/client surface has focus, keyboard events belong to
      --  that surface. The service-level Q/Esc escape remains available
      --  only before a client has connected.
      elsif shouldCycleFocusKey (key, release) then
         return KR.Focus_Cycle;
      elsif focusSurface /= 0 then
         return KR.Focused_Surface;
      elsif shouldExitKey (key, release) then
         return KR.Exit_Key;
      end if;
      return KR.Nowhere;
   end keyDestination;

   function keyRoute (where : KR.Destination) return KR.Route is
     ((Where => where,
       Surface => (if where = KR.Focused_Surface then focusSurface else 0)));

   --  Deliver one decoded physical key transition to where.
   --  repeat: an auto-repeat of a held key (presses only).
   procedure deliverKey
     (key : UIK.Key; release : Boolean; ch : Character; where : KR.Destination;
      repeat : Boolean; running : in out Boolean;
      hardwareOrigin : Boolean := True; superWasDown : Boolean := False)
   is
      damage : Rect := cursorRect;
   begin
      loadSuperKeys;
      if not release then
         dismissTip;
      end if;
      case where is
         when KR.Secure_Attention =>
            --  UI-045: Ctrl+Alt+Del never reaches an app regardless of origin.
            --  Only admitted hardware input triggers the trusted response.
            case DKP.Classify_Secure_Attention
                   (keyPolicy, key, release, hardwareOrigin)
            is
               when DKP.Trigger_Trusted =>
                  releaseHeldSurfaceKeys;
                  Desktop_Clipboard.Revoke_Gestures;
                  KR.Cancel (keyRepeat);
                  closeClipboardMenu (damage);
                  closeDeskbarPanel (damage);
                  closeGroupList (damage);
                  leaveTaskbarFocus (damage);
                  if launchMenuOpen then
                     launchMenuOpen := False;
                     damage := unionRect
                       (damage, inflateRect (unionRect (launchButtonRect, launchMenuArea), 4));
                  end if;
                  if Desktop_Shutdown.Current in Desktop_Shutdown.Confirming | Desktop_Shutdown.Refused then
                     damage := unionRect (damage, inflateRect (shutdownDialogRect, DROP_SHADOW_DEPTH + 4));
                     shutdownHover := 0;
                     shutdownPressing := 0;
                     Desktop_Shutdown.Cancel;
                     Desktop_Shutdown.Dismiss;
                  end if;
                  debugPrint ("desktop: secure attention (hardware)" & LF);
                  scheduleRedrawRect (inflateRect (damage, 2));
               when DKP.Swallow_Refused =>
                  debugPrint ("desktop: secure attention refused (non-hardware)" & LF);
               when DKP.Swallow_Release | DKP.Not_Attention =>
                  null;
            end case;
         when KR.Volume_Control =>
            if not release then
               if key = UIK.Mute then
                  setMasterAudio (masterAudio.Level, not masterAudio.Muted);
               else
                  stepVolume (key = UIK.Volume_Up);
               end if;
            end if;
         when KR.Deskbar =>
            --  Both edges, so the focused app never sees half of a key.
            if not release then
               deskbarKey (key, ch, damage);
               scheduleRedrawRect (inflateRect (damage, 2));
            end if;
         when KR.Super_Key =>
            --  Super is a modifier. Its press arms the Apps menu; releasing
            --  the last held Super opens it unless Super was part of a chord.
            --  A held Super's device repeats never get here (Key_Repeat).
            MR.Key_Event (superReveal, key,
                          not release,
                          (if desktopSuperDown then SUPER_ONLY else UIK.No_Modifiers), nowMs);
            debugPrint ("desktop: super " & (if release then "up" else "down") & " at "
                        & Decimal (nowMs) & " ms" & LF);
            noteSuperReveal (nowMs);
            if not release then
               if not superWasDown then
                  desktopSuperChord := False;
               end if;
            elsif superWasDown and then not desktopSuperDown and then not desktopSuperChord and then
              shellSurfaceVisible
            then
               closeClipboardMenu (damage);
               damage := unionRect (damage, inflateRect (launchMenuArea, 4));
               launchMenuOpen := not launchMenuOpen;
               if launchMenuOpen then
                  releaseHeldSurfaceKeys;
                  Desktop_Launch_Refresh.Request;
               end if;
               LM.Reset (launchMenuState);
               damage := unionRect
                 (damage,
                  inflateRect
                    (unionRect (launchButtonRect, launchMenuArea), 4));
               scheduleRedrawRect (inflateRect (damage, 2));
            else
               scheduleRedrawRect (inflateRect (damage, 2));
            end if;
         when KR.Super_Chord =>
            --  A Super chord belongs to the desktop, press and release:
            --  the focused app never sees half of it.
            if not release then
               desktopSuperChord := True;
               --  A chord hides the hints until Super is released.
               MR.Key_Event (superReveal, key, True, SUPER_ONLY, nowMs);
               noteSuperReveal (nowMs);
               declare
                  chord : constant UIK.Chord :=
                    (Modifiers => [UIK.Super => True,
                                   UIK.Shift => desktopShiftDown,
                                   UIK.Ctrl => desktopCtrlDown,
                                   UIK.Alt => desktopAltDown],
                     Pressed => key);
                  found : Boolean;
                  item : SK.Command;
               begin
                  SK.Map.Find (superKeys, chord, found, item);
                  if key = UIK.L and then shellSurfaceVisible then
                     releaseHeldSurfaceKeys;
                     Desktop_Clipboard.Revoke_Gestures;
                     closeClipboardMenu (damage);
                     closeDeskbarPanel (damage);
                     closeGroupList (damage);
                     leaveTaskbarFocus (damage);
                     launchMenuOpen := False;
                     closeOSSealPair (Confirmed => False);
                     Desktop_Trust_Domains.Lock_Seat;
                     Desktop_Trust_Domains.Refresh (nowMonotonic, Force => True);
                     resetGreeterState;
                     pointerSurfaceId := 0;
                     dragMode := DRAG_NONE;
                     deskbarPointerCapture := False;
                     setFocusSurface (0);
                     debugPrint ("desktop: seat locked via Super+L" & LF);
                     scheduleRedrawRect (primaryBounds);
                  elsif key = UIK.P and then desktopShiftDown
                    and then Desktop_Agent_Consent.Pill_Visible
                  then
                     Desktop_Agent_Consent.Toggle_Pause (nowMonotonic);
                     damage := unionRect (damage, taskbarRect);
                     scheduleRedrawRect (inflateRect (damage, 2));
                  elsif key = UIK.W and then desktopShiftDown
                    and then Desktop_Agent_Consent.Pill_Visible
                  then
                     Desktop_Agent_Consent.Wipe;
                     damage := unionRect (damage, taskbarRect);
                     scheduleRedrawRect (inflateRect (damage, 2));
                  elsif found and then shellSurfaceVisible then
                     case item is
                        when SK.Clipboard_History =>
                           toggleClipboardMenu (damage);
                        when SK.Deskbar_Panel =>
                           closeClipboardMenu (damage);
                           leaveTaskbarFocus (damage);
                           toggleDeskbarPanel (damage);
                        when SK.Taskbar_Focus =>
                           closeClipboardMenu (damage);
                           enterTaskbarFocus (damage);
                     end case;
                     scheduleRedrawRect (inflateRect (damage, 2));
                  end if;
               end;
            end if;
         when KR.Clipboard_Manager =>
            --  The manager owns the keyboard while open (both edges).
            if not release then
               handleClipboardMenuKey (key, damage);
               scheduleRedrawRect (inflateRect (damage, 2));
            end if;
         when KR.Apps_Menu =>
            --  The compositor owns keyboard input while its Apps menu
            --  is open. Swallow both presses and releases so the focused
            --  client cannot observe half of a key transition.
            if not release and then Desktop_Trust_Domains.Is_Locked then
               declare
                  procedure Focus_Top_Visible is
                     topId : Unsigned_64 := 0;
                  begin
                     for i in reverse store.Surfaces'Range loop
                        if store.Surfaces (i).used and then not store.Surfaces (i).minimized
                          and then (store.Surfaces (i).flags and SURFACE_FLAG_WINDOW) /= 0
                          and then Desktop_Trust_Domains.Surface_Visible (store.Surfaces (i).ownerDomain)
                        then
                           topId := store.Surfaces (i).id;
                           exit;
                        end if;
                     end loop;
                     setFocusSurface (topId);
                  end Focus_Top_Visible;

                  procedure Activate_Guest is
                     guestOK : Boolean := False;
                  begin
                     wipeGreeterPIN;
                     Desktop_Trust_Domains.Enter_Guest (nowMonotonic, guestOK);
                     if guestOK then
                        Focus_Top_Visible;
                        debugPrint ("desktop: seat switched to Ephemeral Guest Zone" & LF);
                        scheduleRedrawRect (primaryBounds);
                     end if;
                  end Activate_Guest;

                  procedure Activate_Owner_Key is
                     Outcome : Desktop_Trust_Domains.PIN_Unlock_Outcome;
                     Retries : Natural := 0;
                  begin
                     ensureGreeterPIN;
                     if greeterShowPIN or else Desktop_Trust_Domains.HWKey_Enrolled_Count > 0 then
                        if not Desktop_Trust_Domains.HWKey_Detected then
                           wipeGreeterPIN;
                           setGreeterNote ("Insert your enrolled USB security key to unlock", True);
                           greeterFocused := Greeter_PIN;
                           scheduleRedrawRect (primaryBounds);
                           return;
                        end if;
                        Desktop_Trust_Domains.Unlock_Owner_With_PIN
                          (nowMonotonic, CuBit.UI.Editor.Content (greeterPIN), Outcome, Retries);
                        wipeGreeterPIN;
                        case Outcome is
                           when Desktop_Trust_Domains.PIN_Unlocked_HWKey =>
                              setGreeterNote ("", False);
                              Focus_Top_Visible;
                              debugPrint ("desktop: seat unlocked via Hardware Security Key" & LF);
                              scheduleRedrawRect (primaryBounds);
                           when Desktop_Trust_Domains.PIN_Unlocked_Local_Fallback =>
                              setGreeterNote ("", False);
                              Focus_Top_Visible;
                              debugPrint ("desktop: seat unlocked via keyboard (Local Owner)" & LF);
                              scheduleRedrawRect (primaryBounds);
                           when Desktop_Trust_Domains.PIN_Denied_Bad_PIN =>
                              if Retries > 0 then
                                 declare
                                    R_Img : constant String := Natural'Image (Retries);
                                 begin
                                    setGreeterNote
                                      ("Incorrect PIN (" & R_Img (R_Img'First + 1 .. R_Img'Last)
                                       & " tries left) — try again", True);
                                 end;
                              else
                                 setGreeterNote ("Incorrect PIN — try again", True);
                              end if;
                              greeterFocused := Greeter_PIN;
                              scheduleRedrawRect (primaryBounds);
                           when Desktop_Trust_Domains.PIN_Denied_Blocked =>
                              setGreeterNote ("Security key PIN blocked — replug key", True);
                              greeterFocused := Greeter_PIN;
                              scheduleRedrawRect (primaryBounds);
                           when Desktop_Trust_Domains.PIN_Not_Set =>
                              setGreeterNote ("No FIDO2 PIN set on key — leave PIN blank for local Owner", True);
                              greeterFocused := Greeter_PIN;
                              scheduleRedrawRect (primaryBounds);
                           when Desktop_Trust_Domains.PIN_Denied_Not_Enrolled =>
                              setGreeterNote ("Key not enrolled yet — leave PIN blank for local Owner", True);
                              greeterFocused := Greeter_PIN;
                              scheduleRedrawRect (primaryBounds);
                           when Desktop_Trust_Domains.PIN_Error =>
                              setGreeterNote ("Security key error — try again or unlock locally", True);
                              greeterFocused := Greeter_PIN;
                              scheduleRedrawRect (primaryBounds);
                        end case;
                     else
                        wipeGreeterPIN;
                        setGreeterNote ("", False);
                        Desktop_Trust_Domains.Unlock_Owner (nowMonotonic);
                        Focus_Top_Visible;
                        debugPrint ("desktop: seat unlocked via keyboard (Local Owner)" & LF);
                        scheduleRedrawRect (primaryBounds);
                     end if;
                  end Activate_Owner_Key;

                  Show_PIN : constant Boolean := greeterShowPIN;
                  Changed  : Boolean := False;
               begin
                  ensureGreeterPIN;
                  if Show_PIN and then greeterFocused = Greeter_PIN then
                     if key = UIK.Tab or else key = UIK.Down then
                        greeterFocused := Greeter_Owner;
                        scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                     elsif key = UIK.Up then
                        greeterFocused := Greeter_Guest;
                        scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                     elsif key in UIK.Enter | UIK.Keypad_Enter then
                        Activate_Owner_Key;
                     elsif key = UIK.Escape then
                        wipeGreeterPIN;
                        setGreeterNote ("", False);
                        scheduleRedrawRect (primaryBounds);
                     elsif key = UIK.Backspace then
                        CuBit.UI.Editor.Backspace (greeterPIN, Changed);
                        if Changed then
                           scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                        end if;
                     elsif key = UIK.Delete then
                        CuBit.UI.Editor.Delete_Forward (greeterPIN, Changed);
                        if Changed then
                           scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                        end if;
                     elsif key = UIK.Left then
                        CuBit.UI.Editor.Move (greeterPIN, CuBit.UI.Editor.Move_Left, desktopShiftDown);
                        scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                     elsif key = UIK.Right then
                        CuBit.UI.Editor.Move (greeterPIN, CuBit.UI.Editor.Move_Right, desktopShiftDown);
                        scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                     elsif key = UIK.Home then
                        CuBit.UI.Editor.Move (greeterPIN, CuBit.UI.Editor.Move_Start, desktopShiftDown);
                        scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                     elsif key = UIK.End_Key then
                        CuBit.UI.Editor.Move (greeterPIN, CuBit.UI.Editor.Move_End, desktopShiftDown);
                        scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                     elsif ch in Character'Val (32) .. Character'Val (126)
                       and then not desktopCtrlDown and then not desktopAltDown
                       and then CuBit.UI.Editor.Length (greeterPIN) < 63
                     then
                        CuBit.UI.Editor.Insert (greeterPIN, [1 => ch], Changed);
                        if Changed then
                           setGreeterNote ("", False);
                           scheduleRedrawRect (primaryBounds);
                        end if;
                     end if;
                  elsif key in UIK.Up | UIK.Down | UIK.Left | UIK.Right | UIK.Tab then
                     if Show_PIN then
                        case greeterFocused is
                           when Greeter_PIN =>
                              greeterFocused := Greeter_Owner;
                           when Greeter_Owner =>
                              greeterFocused :=
                                (if key = UIK.Up then Greeter_PIN else Greeter_Guest);
                           when Greeter_Guest =>
                              greeterFocused :=
                                (if key = UIK.Up then Greeter_Owner else Greeter_PIN);
                        end case;
                     else
                        greeterFocused :=
                          (if greeterFocused = Greeter_Owner then Greeter_Guest else Greeter_Owner);
                     end if;
                     scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                  elsif key in UIK.Enter | UIK.Keypad_Enter | UIK.Space then
                     if greeterFocused = Greeter_Guest then
                        Activate_Guest;
                     else
                        Activate_Owner_Key;
                     end if;
                  elsif key = UIK.G then
                     Activate_Guest;
                  end if;
               end;
            elsif not release and then
              Desktop_Shutdown.Current in Desktop_Shutdown.Confirming | Desktop_Shutdown.Refused
            then
               --  The confirmation: arrows/Tab move focus, Enter/Space activates, Escape cancels.
               damage := unionRect (damage, inflateRect (shutdownDialogRect, DROP_SHADOW_DEPTH + 4));
               if Desktop_Shutdown.Current = Desktop_Shutdown.Confirming
                 and then key in UIK.Left | UIK.Right | UIK.Up | UIK.Down | UIK.Tab
               then
                  shutdownFocused := 1 - shutdownFocused;
               elsif key in UIK.Enter | UIK.Keypad_Enter | UIK.Space then
                  if Desktop_Shutdown.Current = Desktop_Shutdown.Confirming then
                     if shutdownFocused = 1 then
                        Desktop_Shutdown.Confirm;
                     else
                        Desktop_Shutdown.Cancel;
                        Desktop_Shutdown.Dismiss;
                     end if;
                  else
                     Desktop_Shutdown.Dismiss;
                  end if;
                  shutdownHover := 0;
                  shutdownPressing := 0;
               elsif key = UIK.Escape then
                  Desktop_Shutdown.Cancel;
                  Desktop_Shutdown.Dismiss;
                  shutdownHover := 0;
                  shutdownPressing := 0;
               end if;
               damage := unionRect (damage, inflateRect (shutdownDialogRect, DROP_SHADOW_DEPTH + 4));
               scheduleRedrawRect (inflateRect (damage, 2));
            elsif not release and then osSealPairOpen then
               if key = UIK.A then
                  regenerateOSSealPair (Use_SHA1 => not osSealPairUseSHA1);
                  scheduleRedrawRect (primaryBounds);
               elsif key in UIK.Left | UIK.Right | UIK.Tab then
                  osSealPairFocused := 1 - osSealPairFocused;
                  scheduleRedrawRect (inflateRect (osSealPairCardRect, 4));
               elsif key in UIK.Enter | UIK.Keypad_Enter | UIK.Space then
                  closeOSSealPair (Confirmed => (osSealPairFocused = 1));
                  scheduleRedrawRect (primaryBounds);
               elsif key = UIK.Escape then
                  closeOSSealPair (Confirmed => False);
                  scheduleRedrawRect (primaryBounds);
               end if;
            elsif not release and then authorityModalOpen then
               if key = UIK.R then
                  refreshAuthorityModal;
                  scheduleRedrawRect (primaryBounds);
               elsif key in UIK.Left | UIK.Right | UIK.Tab then
                  authorityModalFocused := 1 - authorityModalFocused;
                  scheduleRedrawRect (inflateRect (authorityModalCardRect, 4));
               elsif key in UIK.Enter | UIK.Keypad_Enter | UIK.Space then
                  if authorityModalFocused = 1 then
                     refreshAuthorityModal;
                  else
                     closeAuthorityModal;
                  end if;
                  scheduleRedrawRect (primaryBounds);
               elsif key = UIK.Escape then
                  closeAuthorityModal;
                  scheduleRedrawRect (primaryBounds);
               end if;
            elsif not release and then Desktop_Agent_Consent.Prompt_Visible then
               if key = UIK.Digit_1 then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Build_Test);
               elsif key = UIK.Digit_2 then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Upgrade_Apps);
               elsif key = UIK.Digit_3 then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Capture_Screen);
               elsif key = UIK.Digit_4 then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Network_LAN);
               elsif key = UIK.Digit_5 then
                  Desktop_Agent_Consent.Toggle_Checkbox (Desktop_Agent_Consent.Scope_Read_Personal);
               elsif key = UIK.T then
                  Desktop_Agent_Consent.Cycle_Lifetime;
               elsif key in UIK.Left | UIK.Right | UIK.Tab then
                  consentFocused := 1 - consentFocused;
               elsif key in UIK.Enter | UIK.Keypad_Enter | UIK.Space then
                  if consentFocused = 1 then
                     Desktop_Agent_Consent.Approve (nowMonotonic);
                  else
                     Desktop_Agent_Consent.Deny;
                  end if;
               elsif key = UIK.Escape then
                  Desktop_Agent_Consent.Deny;
               end if;
               scheduleRedrawRect (primaryBounds);
            elsif not release then
               declare
                  result : LM.Choice := LM.Nothing;
                  entryIndex : Natural := 0;
                  use type LM.Choice;
               begin
                  damage := unionRect (damage, inflateRect (launchMenuArea, 4));
                  case key is
                     when UIK.Up =>
                        LM.Press (launchMenuState, launchMenu, LM.Up, result, entryIndex);
                     when UIK.Down =>
                        LM.Press (launchMenuState, launchMenu, LM.Down, result, entryIndex);
                     when UIK.Left =>
                        LM.Press (launchMenuState, launchMenu, LM.Left, result, entryIndex);
                     when UIK.Right =>
                        LM.Press (launchMenuState, launchMenu, LM.Right, result, entryIndex);
                     when UIK.Enter | UIK.Keypad_Enter =>
                        LM.Press (launchMenuState, launchMenu, LM.Enter, result, entryIndex);
                     when UIK.Escape =>
                        LM.Press (launchMenuState, launchMenu, LM.Escape, result, entryIndex);
                     when others =>
                        null;
                  end case;
                  if result = LM.Launch then
                     launchMenuOpen := False;
                     performLaunchAction (entryIndex, damage);
                  elsif result in LM.Shut_Down | LM.Restart then
                     launchMenuOpen := False;
                     releaseHeldSurfaceKeys;
                     shutdownFocused := 1;
                     shutdownHover := 0;
                     shutdownPressing := 0;
                     if result = LM.Restart then
                        Desktop_Shutdown.Ask_Restart;
                     else
                        Desktop_Shutdown.Ask;
                     end if;
                     damage := unionRect (damage, inflateRect (shutdownDialogRect, DROP_SHADOW_DEPTH + 4));
                  elsif result = LM.Close then
                     launchMenuOpen := False;
                  end if;
               end;

               damage := unionRect
                 (damage,
                  inflateRect
                    (unionRect (launchButtonRect, launchMenuArea), 4));
               scheduleRedrawRect (inflateRect (damage, 2));
            end if;
         when KR.Notice_Toast =>
            --  Escape hides the toast; the notice stays in the history.
            if not release then
               damage := unionRect (damage, toastRect);
               DN.Hide_Toast (notifications);
               debugPrint ("desktop: notification toast dismissed" & LF);
               scheduleRedrawRect (inflateRect (damage, 2));
            end if;
         when KR.Focus_Cycle =>
            cycleFocus (damage);
            scheduleRedrawRect (inflateRect (damage, 2));
         when KR.Focused_Surface =>
            if handleInternalKey (key, release, damage) then
               scheduleRedrawRect (inflateRect (damage, 2));
            else
               queueKey (key, release, ch, repeat);
            end if;
         when KR.Exit_Key =>
            debugPrint ("desktop: exit key" & LF);
            running := False;
         when KR.Nowhere =>
            null;
      end case;
      if not release then
         focusTip;
      end if;
   end deliverKey;

   --  The focused client has not yet taken the last repeat: skip this one
   --  rather than queue another behind it, so a slow client never builds a
   --  backlog that keeps "typing" after the key is released.
   function repeatPending (target : Unsigned_64) return Boolean is
      channelSlot : constant Integer := findInputChannel (target);
   begin
      return channelSlot >= 0 and then
        (for some E of store.Channels (SurfaceIndex (channelSlot)).events =>
           E.Valid and then E.Kind = INPUT_KEY_DOWN and then
           (E.Payload1 and DP.Key_Repeat_Flag) /= 0);
   end repeatPending;

   --  Deliver a due auto-repeat. The main loop calls this only once its
   --  input queue is drained, so a release already queued wins over the
   --  repeat it would cancel.
   procedure pumpKeyRepeat (running : in out Boolean) is
      now : constant KR.Time := KR.Clamp (CuBit.Monotonic.Milliseconds);
   begin
      if not KR.Armed (keyRepeat) or else KR.Next_Due (keyRepeat) > now then
         return;
      end if;
      declare
         where : constant KR.Destination := keyDestination (keyRepeatKey, False);
         fire  : Boolean;
         key   : KR.Key;
         pragma Warnings (Off, key);
      begin
         KR.Tick (keyRepeat, now, keyRoute (where), fire, key);
         if not fire then
            null;  --  The route changed (focus, a menu): repeat stopped.
         elsif where = KR.Focused_Surface and then repeatPending (focusSurface) then
            statsKeyRepeatsSkipped := statsKeyRepeatsSkipped + 1;
         else
            statsKeyRepeats := statsKeyRepeats + 1;
            deliverKey (keyRepeatKey, False, keyRepeatChar, where, True, running);
         end if;
      end;
   end pumpKeyRepeat;

   --  Ring_Source: a report a source ring delivered (IPC-009), that ring's
   --  identity; zero for the kernel event lane.
   procedure handleEvent (eventMsg : Message; publisher : Process_ID;
                          running : in out Boolean; Ring_Source : Unsigned_64 := 0) is
      Reported_Rejects : constant := 4;
      raw : Unsigned_8;
      packed : Unsigned_64;
      sourceReport : CuBit.Input.Source_Report :=
        CuBit.Input.NULL_SOURCE_REPORT;
      sourceValid : Boolean := False;
      sourceAccepted : Boolean := False;
      sourceDiscontinuity : Boolean := False;
      seatButtons : Unsigned_64 := lastButtons;
   begin
      statsEvents := statsEvents + 1;
      --  That a child Desktop launched has ended: procmgr's notice (the
      --  child was launched into the session, whose supervisor is a node
      --  in procmgr, its kernel parent), only through procmgr's badge
      --  (CuBit.Child_Exits.Is_Exit); or the kernel's own event.
      --  Asynchronous, never a call back.
      if (publisher = No_Process and then eventMsg.tag.label = CuBit.Child_Exits.Event_Label)
        or else eventMsg.tag.label = CuBit.Child_Exits.Notice_Label
      then
         if CuBit.Child_Exits.Is_Exit
              (eventMsg.tag.label, eventMsg.tag.length, eventMsg.authorityTag,
               eventMsg.words (0), eventMsg.words (1), eventMsg.words (2))
         then
            declare
               Ending : constant CuBit.Child_Exits.Report :=
                 CuBit.Child_Exits.Decode (eventMsg.words (0), eventMsg.words (1), eventMsg.words (2));
               Ended_Early : Desktop_Launch_Notice.Notice;
               Shown : Boolean;
            begin
               Desktop_Launch_Notice.Ended (launchWatch, Ended_Early, Ending, Shown);
               if Shown then
                  postLaunchNotice (Ended_Early, Ending.Process);
               end if;
            end;
         end if;
         return;
      end if;
      --  procmgr's Stop (a kernel control event, LIVE-002): a system
      --  generation is replacing Desktop ((replace graceful) in the startup
      --  plan), or the system is shutting down. Desktop leaves its loop the
      --  way the exit key does: every surface buffer and output lease goes
      --  back to Display, output retirement drains, then it exits 0 (the
      --  end of main), which procmgr reads as "quiesced". The GPU session
      --  ends with the process; the driver reclaims it as for any client
      --  that ends. Windows of apps Desktop hosts are not handed over
      --  (UI-037): they disappear with this instance.
      if publisher = No_Process and then
        eventMsg.tag.label = CuBit.Control_Events.Control_Label
      then
         declare
            use type CuBit.Control_Events.Event_Kind;
            use type CuBit.Control_Events.Control_Kind;
            Event : constant CuBit.Control_Events.Event :=
              CuBit.Control_Events.Decode
                (eventMsg.tag.label, eventMsg.tag.length,
                 eventMsg.words (0), eventMsg.words (1), eventMsg.words (2));
         begin
            if Event.Kind = CuBit.Control_Events.Control and then
              Event.Control = CuBit.Control_Events.Stop and then running
            then
               Desktop_Logs.Write ("desktop: stop requested; releasing the display" & LF);
               running := False;
            end if;
         end;
         return;
      end if;
      DI.Observe_Raw (Input_Diagnostic, eventMsg.tag.label = CuBit.Input.OP_SOURCE_REPORT, eventMsg.tag.label,
        eventMsg.words (1), eventMsg.words (2), eventMsg.words (3), Diagnostic_Last_Us);

      if eventMsg.tag.label = CuBit.Input.OP_SOURCE_REPORT then
         if Ring_Source /= 0 then
            CuBit.Input.Decode_Words
              ((Sequence => eventMsg.words (0), Header => eventMsg.words (1),
                Payload => eventMsg.words (2), Snapshot => eventMsg.words (3)),
               Ring_Source, sourceReport, sourceValid);
         else
            CuBit.Input.Decode (eventMsg, publisher, sourceReport, sourceValid);
         end if;
         if sourceValid then
            acceptSourceReport
              (sourceReport, sourceAccepted, sourceDiscontinuity,
               seatButtons);
         else
            statsSourceRejects := statsSourceRejects + 1;
            DI.Reject (Input_Diagnostic, DI.Malformed);
            --  The first few, with what made them invalid (bring-up evidence).
            if rejectsPrinted < Reported_Rejects then
               rejectsPrinted := rejectsPrinted + 1;
               debugPrint ("desktop: rejected source report publisher" &
                 Unsigned_64'Image (To_Word (publisher)) & " authority=" &
                 Unsigned_64'Image (eventMsg.authorityTag) & " length=" &
                 Unsigned_8'Image (eventMsg.tag.length) & LF);
            end if;
         end if;

         if not sourceAccepted then
            return;
         end if;
      end if;
      if sourceAccepted or else eventMsg.tag.label = EVENT_KEYBOARD or else
        eventMsg.tag.label = EVENT_MOUSE
      then
         --  Boot timeline (docs/boot-timeline.md); one branch after the first.
         CuBit.Boot_Milestones.Mark (CuBit.Boot_Milestone_Codes.First_Input_Accepted, Startup.Registration);
         --  A frame follows: let the GPU clock rise now (one-way, coalesced),
         --  only when that frame is the GPU's (CPU composition boosts nothing).
         if Desktop_Compositor.Full_Output then
            Desktop_GPU_Wake.Input_Hint;
         end if;
      end if;

      if eventMsg.tag.label = EVENT_KEYBOARD or else
         (sourceAccepted and then
          sourceReport.device = CuBit.Input.KEYBOARD)
      then
         statsKeyboardEvents := statsKeyboardEvents + 1;
         if Diagnostic_Keys < Unsigned_64'Last then Diagnostic_Keys := Diagnostic_Keys + 1; end if;
         raw := Unsigned_8
           ((if sourceAccepted then sourceReport.payload
             else eventMsg.words (0)) and 16#FF#);

         if sourceAccepted and then sourceDiscontinuity then
            --  Held modifiers and keys are transient state. Never carry them
            --  across a report gap; the future input service will install a
            --  complete keyboard snapshot here instead.
            DKP.Reset_All (keyPolicy);
            syncDesktopModifiers;
            desktopExtendedPrefix := False;
            --  Which keys are down is unknown: no repeat, nothing held.
            KR.Reset (keyRepeat);
            --  No chord survives a gap in the report stream.
            Desktop_Clipboard.Revoke_Gestures;
            --  Resynchronize clients before this report: it begins the new
            --  stream, so its transition follows the RESYNC (a recovery
            --  after delivery would discard it, e.g. a source's first key).
            forceInputResynchronization;
         end if;

         --  Set-1 extended keys arrive as E0 followed by a normal press or
         --  release byte. Preserve that context at the desktop boundary so
         --  Super can remain a compositor shortcut even while an app owns
         --  keyboard focus.
         if raw = SET1_EXTENDED_PREFIX then
            desktopExtendedPrefix := True;
         else
            declare
               extended     : constant Boolean := desktopExtendedPrefix;
               code7        : constant UIK.Set1_Code := UIK.Set1_Code (raw and 16#7F#);
               release      : constant Boolean := (raw and 16#80#) /= 0;
               --  Single Set-1 decode site at Desktop intake (UI-049, Packet 2b).
               decodedKey   : constant UIK.Key := UIK.From_Set1 (code7, extended);
               ch           : constant Character :=
                 (if release then Character'Val (0)
                  elsif extended then
                    (if decodedKey = UIK.Keypad_Divide then '/' else Character'Val (0))
                  else keyChar (Unsigned_8 (code7)));
               key          : constant KR.Key := (KR.Scan_Code (code7), extended);
               where        : KR.Destination := keyDestination (decodedKey, release, sourceAccepted);
               outcome      : KR.Press_Outcome := KR.New_Press;
               superWasDown : Boolean := False;
               decoded      : UIK.Key;
               ignored      : Boolean;
               pragma Warnings (Off, decoded);
               pragma Warnings (Off, ignored);
            begin
               desktopExtendedPrefix := False;
               --  Filter PS/2 E0 2A / E0 36 fake shifts before modifier or
               --  repeat tracking so they never corrupt held Shift state.
               if DKP.Is_Fake_Shift (code7, extended) then
                  null;
               else
                  if release then
                     KR.Release (keyRepeat, key);
                  else
                     KR.Press (keyRepeat, key, KR.Clamp (CuBit.Monotonic.Milliseconds),
                               keyRepeatSettings, keyRoute (where), outcome);
                  end if;
                  if outcome = KR.Held_Repeat then
                     --  A held key's device repeat (PS/2 typematic, a VM host's
                     --  auto-repeat): Desktop repeats keys itself, at its rate.
                     statsDeviceRepeats := statsDeviceRepeats + 1;
                  else
                     superWasDown := DKP.Super_Down (keyPolicy);
                     DKP.Record_Physical (keyPolicy, code7, extended, release, decoded, ignored);
                     syncDesktopModifiers;
                     if not release then
                        case decodedKey is
                           when UIK.Caps_Lock =>
                              desktopCapsLockOn := not desktopCapsLockOn;
                           when UIK.Num_Lock =>
                              desktopNumLockOn := not desktopNumLockOn;
                           when UIK.Scroll_Lock =>
                              desktopScrollLockOn := not desktopScrollLockOn;
                           when others =>
                              null;
                        end case;
                        if KR.Armed (keyRepeat) then
                           keyRepeatKey := decodedKey;
                           keyRepeatChar := ch;
                        end if;
                     end if;
                     where := keyDestination (decodedKey, release, sourceAccepted);
                     --  LAT-002: follow a driver's key press to its photon.
                     if sourceAccepted and then not release then
                        Compositor_Latency.Intake
                          (latencyLedger, CuBit.Input.Source_Time_Us (eventMsg),
                           CuBit.Monotonic.Microseconds, sourceReport.sequence, latencyInput);
                     end if;
                     deliverKey (decodedKey, release, ch, where, False, running, sourceAccepted, superWasDown);
                     Compositor_Latency.Forget_Unrouted (latencyLedger, latencyInput);
                     latencyInput := Compositor_Latency.No_Slot;
                  end if;
               end if;
            end;
         end if;
      elsif eventMsg.tag.label = EVENT_MOUSE or else
         (sourceAccepted and then
          sourceReport.device in CuBit.Input.RELATIVE_POINTER | CuBit.Input.ABSOLUTE_POINTER)
      then
         statsMouseEvents := statsMouseEvents + 1;
         if Diagnostic_Mouse < Unsigned_64'Last then Diagnostic_Mouse := Diagnostic_Mouse + 1; end if;
         if sourceAccepted and then sourceDiscontinuity then
            --  As for keys: recover first, then apply this report's motion
            --  and button transitions, which begin the new stream.
            forceInputResynchronization;
         end if;
         packed :=
           (if sourceAccepted then sourceReport.payload
            else eventMsg.words (0));
         if (Desktop_Timing_Policy.Enabled or else (DM.Enabled and then not DM.Disabled))
           and then sourceAccepted and then
           CuBit.Input.Pointer_Time (sourceReport.snapshot) /= Unsigned_64'Last
         then
            declare
               Observed : constant Unsigned_64 :=
                 CuBit.Input.Pointer_Time (sourceReport.snapshot);
               Now : constant Unsigned_64 := CuBit.Published_Clock.Milliseconds;
            begin
               if DM.Enabled and then not DM.Disabled and then Now /= Unsigned_64'Last and then
                 Now >= Observed and then Now < Unsigned_64'Last / MICROSECONDS_PER_MILLISECOND
               then
                  DM.Record_Stage (Compositor_Stage_Metrics.Input_Source_Age,
                    Observed * MICROSECONDS_PER_MILLISECOND, Now * MICROSECONDS_PER_MILLISECOND);
               end if;
               if Now /= Unsigned_64'Last and then Now >= Observed and then
                 statsSourceAgeSumMs < Unsigned_64'Last - (Now - Observed)
               then
                  statsSourceAgeMaxMs :=
                    Unsigned_64'Max (statsSourceAgeMaxMs, Now - Observed);
                  statsSourceAgeSumMs := statsSourceAgeSumMs + (Now - Observed);
                  statsSourceAgeCount := statsSourceAgeCount + 1;
               end if;
            end;
         end if;
         if sourceAccepted and then sourceReport.device = CuBit.Input.ABSOLUTE_POINTER then
            --  Validated in acceptSourceReport.
            declare
               Report : constant Absolute_Pointer.Report := Absolute_Pointer.Decode (packed);
            begin
               --  The host's pointer is this pointer: a host-pointer cursor
               --  plane can show it with no compositing and no frame.
               if not Desktop_Pointer_Plane.Absolute then
                  Desktop_Pointer_Plane.Set_Absolute (True, requestSequence);
               end if;
               if Report.Wheel /= 0 then
                  statsWheelEvents := statsWheelEvents + 1;
               end if;
               declare
                  Target : constant Pointer_Motion := absoluteTarget (Report);
                  Wheel_Step : constant Integer :=
                    (if inputPrefs.Invert_Scroll then -Report.Wheel else Report.Wheel);
               begin
                  --  Button transitions of a VM or tablet pointer, with the
                  --  desktop position they apply at (a few per click).
                  if seatButtons /= lastButtons then
                     debugPrint ("desktop: absolute buttons" & Unsigned_64'Image (seatButtons) &
                       " at " & Decimal (Unsigned_64 (Target.X)) & "," &
                       Decimal (Unsigned_64 (Target.Y)) & LF);
                  end if;
                  handleMouseMotion
                    (buttons => seatButtons,
                     Motion  => Target,
                     dz      => Wheel_Step,
                     Observed_Ms => CuBit.Input.Pointer_Time (sourceReport.snapshot));
               end;
            end;
         else
            if Desktop_Pointer_Plane.Absolute then
               Desktop_Pointer_Plane.Set_Absolute (False, requestSequence);
            end if;
            declare
               Raw_DX : constant Integer := signed12 (Shift_Right (packed, 8));
               Raw_DY : constant Integer := signed12 (Shift_Right (packed, 20));
               Raw_DZ : Integer := signed8 (Shift_Right (packed, 32));
               Dev_Flags : constant Unsigned_64 := Shift_Right (packed, 40) and 16#FF#;
               Is_Touchpad : constant Boolean := (Dev_Flags and POINTER_FLAG_TOUCHPAD) /= 0;
               Scaled_DX, Scaled_DY : Integer;
            begin
               if Is_Touchpad then
                  Scaled_DX := Scale_Pointer_Axis (Raw_DX, inputPrefs.Touchpad_Sensitivity, touchpadRemX);
                  Scaled_DY := Scale_Pointer_Axis (Raw_DY, inputPrefs.Touchpad_Sensitivity, touchpadRemY);
                  if not inputPrefs.Two_Finger_Scroll then
                     Raw_DZ := 0;
                  end if;
               else
                  Scaled_DX := Scale_Pointer_Axis (Raw_DX, inputPrefs.Mouse_Sensitivity, mouseRemX);
                  Scaled_DY := Scale_Pointer_Axis (Raw_DY, inputPrefs.Mouse_Sensitivity, mouseRemY);
               end if;
               if inputPrefs.Invert_Scroll then
                  Raw_DZ := -Raw_DZ;
               end if;
               if Raw_DZ /= 0 then
                  statsWheelEvents := statsWheelEvents + 1;
               end if;
               handleMouseMotion
                 (buttons =>
                    (if sourceAccepted then seatButtons
                     else packed and 16#FF#),
                  Motion  => (Absolute => False,
                              DX => Scaled_DX,
                              DY => Scaled_DY),
                  dz      => Raw_DZ,
                  Observed_Ms => (if sourceAccepted then CuBit.Input.Pointer_Time (sourceReport.snapshot)
                                  else Unsigned_64'Last));
            end;
         end if;
      end if;
   end handleEvent;

   procedure deliverRingReport (Words : CuBit.Input.Report_Words; Source : Unsigned_64) is
   begin
      handleEvent (CuBit.Input.To_Message (Words), No_Process, inputRunning, Ring_Source => Source);
   end deliverRingReport;

   --  Sleep until work or Deadline. A kernel notice that woke Desktop (a
   --  source or surface ring's doorbell, a ring's end) comes back in the
   --  same call and is handled here: one call per wake, not a wake and a
   --  poll.
   --  Idle glyph warming. A glyph's first use rasterizes it into the glyph
   --  cache (~110 us each in QEMU), on the frame that first shows it: a new
   --  window's title cost that frame ~1.4 ms. While Desktop has nothing to
   --  do it rasterizes the printable glyphs of the faces it draws with
   --  (Sans, then Sans_Semibold) ahead, a few per turn, so a turn never
   --  holds input back for more than that; it stops when done, when text is
   --  not the CPU renderer's, or when the cache has no room.
   Glyph_Warm_Per_Turn : constant := 2;
   Last_Warm_Code : constant := 126;
   type Warm_Faces is array (Positive range <>) of CuBit.Fonts.Face;
   Warmed_Faces : constant Warm_Faces := [CuBit.Fonts.Sans, CuBit.Fonts.Sans_Semibold];
   glyphWarmFace : Positive := Warmed_Faces'First;
   glyphWarmNext : Natural := Compositor_Text.L.First_Code;
   function glyphsWarming return Boolean is
     (glyphWarmFace <= Warmed_Faces'Last and then desktopStarted and then not Bootstrap_CPU and then
      Desktop_Compositor.Selected and then Desktop_Compositor.Software_Text and then
      presentations (primaryOutput).Enabled);
   procedure warmGlyphs is
      Resident : Boolean;
   begin
      for I in 1 .. Glyph_Warm_Per_Turn loop
         exit when glyphWarmFace > Warmed_Faces'Last;
         Desktop_Compositor.Prepare_Text
           (CuBit.Fonts.Face'Pos (Warmed_Faces (glyphWarmFace)), glyphWarmNext,
            presentations (primaryOutput).Geometry.Scale, Resident);
         if not Resident then
            glyphWarmFace := Warmed_Faces'Last + 1;   --  stop: no room, or no CPU text
         elsif glyphWarmNext < Last_Warm_Code then
            glyphWarmNext := glyphWarmNext + 1;
         else
            glyphWarmFace := glyphWarmFace + 1;
            glyphWarmNext := Compositor_Text.L.First_Code;
         end if;
      end loop;
      if glyphWarmFace > Warmed_Faces'Last then
         debugPrint ("desktop: glyph cache warmed" & LF);
      end if;
   end warmGlyphs;

   function waitForActivity (Deadline : Unsigned_64; running : in out Boolean) return Activity_Result is
      Notice : aliased Message;
      Woke : Wake_Result;
   begin
      Wait_For_Activity_Or_Event (Deadline, Notice, Woke);
      case Woke is
         when Event_Taken =>
            if not ringNotice (Notice, No_Process) then
               handleEvent (Notice, No_Process, running);
            end if;
            return Work_Available;
         when Work_Available => return Work_Available;
         when Deadline_Reached => return Deadline_Reached;
         when Unavailable => return Unavailable;
      end case;
   end waitForActivity;

   --  Desktop's calls to display.svc never wait forever: a display
   --  stuck behind the GPU driver fails the call (the caller treats it
   --  as a refused request) instead of freezing the desktop.
   Display_Call_Deadline_Ms : constant := 10_000;
   function callDisplay
      (label : Unsigned_32;
       w0    : Unsigned_64 := 0;
       w1    : Unsigned_64 := 0;
       w2    : Unsigned_64 := 0;
       w3    : Unsigned_64 := 0;
       Output : DSP.Output_Number := 0) return Message
   is
      msg : Message :=
        (tag      => (label => label, length => 4, protocol => 0, ipc => <>,
                     reserved => Unsigned_16 (Output)),
         authorityTag => 0,
         words    => [w0, w1, w2, w3], senderDomain => <>);
      tag : MessageTag;
   begin
      tag := capCall (Desktop_Endpoints.Display_Service, msg, CuBit.Messages.Deadline_After (Display_Call_Deadline_Ms));
      msg.tag := tag;
      return msg;
   end callDisplay;

   procedure allocatePixelStorage
     (Pages : Unsigned_64; Raw : out Unsigned_64; Allocation : out PS.Ticket)
   is
      Ticket : PS.Ticket;
   begin
      Raw := Unsigned_64'Last;
      Allocation := PS.No_Ticket;
      if Pages not in 1 .. Unsigned_64 (Positive'Last) / 4096 then return; end if;
      declare Bytes : constant Positive := Positive (Pages * 4096);
      begin
         PS.Reserve (pixelStorage, Bytes, Ticket);
         if Ticket = PS.No_Ticket then
            debugPrint ("desktop: pixel storage budget exhausted" & LF);
            return;
         end if;
         Raw := CuBit.Owned_Reservations.Allocate (Unsigned_64 (Bytes));
         -- Zero may conceal a quarantined allocation prefix. Retain its charge
         -- and descriptor; never infer rollback from the address sentinel.
         PS.Allocated (pixelStorage, Ticket, Raw /= 0 and Raw mod 4096 = 0);
         pixelAllocations (PS.Index (Ticket)) := (Ticket, Raw);
         if Raw = 0 then
            Raw := Unsigned_64'Last;
            debugPrint ("desktop: pixel allocation failed; charge retained" & LF);
            return;
         elsif Raw mod 4096 /= 0 then
            debugPrint ("desktop: pixel allocation malformed" & LF);
            exitCompositor (1);
         end if;
         Allocation := Ticket;
         debugPrint ("desktop: pixel storage request=" & Bytes'Image &
           " charged=" & PS.Charged (pixelStorage)'Image &
           " limit=" & PS.Limit (pixelStorage)'Image & LF);
      end;
   end allocatePixelStorage;

   -- Call only after Mesa imports and every external grant reader retire.
   procedure releasePixelStorage (Allocation : in out PS.Ticket) is
      Released : Boolean;
      Bytes : Positive;
   begin
      if Allocation = PS.No_Ticket then return; end if;
      if not PS.Current (pixelStorage, Allocation) or else
        PS.Status (pixelStorage, Allocation) /= PS.Live or else
        pixelAllocations (PS.Index (Allocation)).Ticket /= Allocation
      then
         debugPrint ("desktop: pixel storage identity mismatch" & LF);
         exitCompositor (1);
      end if;
      Bytes := PS.Bytes (pixelStorage, Allocation);
      PS.Begin_Release (pixelStorage, Allocation, Readers_Retired => True);
      Released := CuBit.Owned_Reservations.Free
        (pixelAllocations (PS.Index (Allocation)).Address, Unsigned_64 (Bytes));
      PS.Released (pixelStorage, Allocation, Confirmed => Released);
      if not Released then
         debugPrint ("desktop: pixel storage release uncertain" & LF);
         exitCompositor (1);
      end if;
      pixelAllocations (PS.Index (Allocation)) := (others => <>);
      Allocation := PS.No_Ticket;
      debugPrint ("desktop: pixel storage released=" & Bytes'Image &
        " charged=" & PS.Charged (pixelStorage)'Image & LF);
   end releasePixelStorage;

   procedure closeOutput (Output : Output_Index) is
      P : Output_Presentation renames presentations (Output);
      R : Output_Retirement.State renames outputRetirement (Output);
      Grants : Output_Retirement.Grant_Set;
      Renderer : Desktop_Compositor.Target_Release;
   begin
      lastPresented (Output) := 0;
      Desktop_Wallpaper_Layers.Release (Natural (Output));
      if CP.Current (P.Transfer) = CP.Prepared then
         -- No successful publication occurred. Retire only this local hold;
         -- renderer and grant retirement remain independently required.
         CP.Cancel (P.Transfer);
         BP.Retire_Display (P.Pool, BP.Displayed (P.Pool), True);
         if BP.Faulted (P.Pool) then exitCompositor (1); end if;
         Compositor_Damage.Restore (P.Damage, P.Frame_Damage);
      end if;
      if Output_Retirement.Status (R) = Output_Retirement.Idle then
         for B in BP.Live_Slot loop Grants (B) := P.Targets (B).Granted; end loop;
         R := Output_Retirement.Start (P.Leased, Grants);
         declare Empty : LR.State; begin outputLeaseRequests (Output) := Empty; end;
      end if;
      if Output_Retirement.Status (R) = Output_Retirement.Renderer_Pending then
         Desktop_Compositor.Forget_Targets (Renderer);
         Output_Retirement.Observe_Renderer
           (R, (case Renderer is
              when Desktop_Compositor.Targets_Retired => Output_Retirement.Retired,
              when Desktop_Compositor.Targets_Busy => Output_Retirement.Busy,
              when Desktop_Compositor.Targets_Unsafe => Output_Retirement.Uncertain));
      end if;
      if Output_Retirement.Can_Release_Lease
        (R, Presentation_Retired => not P.Enabled or else CP.Writable (P.Transfer))
      then
         if LR.Status (outputLeaseRequests (Output)) = LR.Ready then
            declare
               Token : Unsigned_64;
               Prepared : Boolean;
               Request : Message := CuBit.Desktop_Messages.From_Wire
                 (DSP.With_Output (DSP.Encode_Lease_Request (DSP.Release_Display), Output));
               Tag : MessageTag;
            begin
               CR.Allocate (requestSequence, Token);
               LR.Prepare (outputLeaseRequests (Output), Token, Prepared);
               if not Prepared then
                  debugPrint ("desktop: output lease identifiers exhausted" & LF);
                  quarantinePresentations;
               else
                  LR.Submitted (outputLeaseRequests (Output), True);
                  Tag := capCall (Desktop_Endpoints.Display_Service, Request, Deadline_After (2_000));
                  LR.Complete (outputLeaseRequests (Output), Token,
                    Tag /= NULL_TAG and then
                    Tag.label = OP_DISPLAY_RELEASE and then
                    Tag.length = 1 and then Tag.protocol = 0 and then
                    Tag.reserved = 0 and then
                    (for all Word of Request.words => Word = 0));
                  if LR.Status (outputLeaseRequests (Output)) /= LR.Released then
                     debugPrint ("desktop: output lease completion uncertain" & LF);
                     quarantinePresentations;
                  end if;
               end if;
            end;
         end if;
         if LR.Status (outputLeaseRequests (Output)) = LR.Released then
            Output_Retirement.Observe_Lease (R, True);
         elsif LR.Status (outputLeaseRequests (Output)) = LR.Quarantined then
            Output_Retirement.Observe_Lease (R, False);
         end if;
      end if;
      if Output_Retirement.Status (R) = Output_Retirement.Grants_Pending then
         for B in BP.Live_Slot loop
            if Output_Retirement.Grant_Status (R, B) = Output_Retirement.Revoke_Required then
               CuBit.Memory_Loans.Close (P.Targets (B).Slot_Loan);
               P.Targets (B).Granted := False;
               Output_Retirement.Observe_Revoke (R, B, True);
               exit when Output_Retirement.Status (R) = Output_Retirement.Quarantined;
            end if;
            if Output_Retirement.Grant_Status (R, B) = Output_Retirement.Confirmation_Pending then
               Output_Retirement.Observe_Grant (R, B, True);
            end if;
         end loop;
      end if;
      if Output_Retirement.Status (R) = Output_Retirement.Quarantined then
         debugPrint ("desktop: output retirement uncertain" & LF);
         exitCompositor (1);
      end if;
      if Output_Retirement.Status (R) = Output_Retirement.Storage_Ready then
         for Target of P.Targets loop
            if Target.Lent then
               --  The renderer and Display are done with it: close our scanout mapping.
               CuBit.Memory_Loans.Close_Mapped (Target.Loan_Mem);
               Target.Lent := False;
               Target.Address := System.Null_Address;
            end if;
            CuBit.Memory_Loans.Close (Target.Slot_Loan);
         end loop;
         Output_Retirement.Observe_Storage (R, True);
         debugPrint ("desktop: output readers retired=" & Output_Index'Image (Output) & LF);
      end if;
      if Output_Retirement.Status (R) /= Output_Retirement.Released then
         -- Also covers a partial setup before backBufferReady. A delayed
         -- cleanup suspends all outputs because target imports are global.
         outputDrainRequested := True;
         cursorSaveValid := False;
      elsif not outputDrainRequested then
         -- Synchronous partial-setup rollback has no submitted frames.
         P := (others => <>);
      end if;
   end closeOutput;

   procedure pumpOutputRetirements is
   begin
      if not outputDrainRequested then return; end if;
      for Output in Output_Index loop closeOutput (Output); end loop;
      if (for some R of outputRetirement =>
          Output_Retirement.Status (R) /= Output_Retirement.Released)
      then return; end if;
      -- Renderer, lease and grant confirmations have arrived for every output.
      -- Keep old token identities until this global commit; queued completions
      -- then fall below the retired watermark, never into a newly opened pool.
      releasePixelStorage (sceneAllocation);
      releasePixelStorage (dragAllocation);
      for Output in Output_Index loop presentations (Output) := (others => <>); end loop;
      --  Display dropped the pointer's plane request with output zero's
      --  lease; the reopen re-creates it and re-sends the shape.
      Desktop_Pointer_Plane.Reset;
      pointerShapeSent := False;
      retiredThrough := requestSequence;
      backBufferAddr := System.Null_Address;
      privateSceneAddr := System.Null_Address;
      dragBaseBufferAddr := System.Null_Address;
      dragBaseReady := False;
      sceneCapacityBytes := 0;
      directOutput := False;
      backBufferReady := False;
      drawingBackBuffer := False;
      cursorSaveValid := False;
      framePending := False;
      Compositor_Damage.Clear (frameRegions);
      cursorPresentPending := False;
      outputDrainRequested := False;
      outputReopenPending := anySurfaceUsed and then not shutdownRequested;
      debugPrint ("desktop: pixel teardown charged=" & PS.Charged (pixelStorage)'Image & LF);
      -- Do not clear input queues here: newly created windows may have accepted
      -- input while old outputs were draining. Their records remain live.
   end pumpOutputRetirements;

   procedure releaseDisplayBuffer is
      Empty : Output_Retirement.State;
   begin
      if not outputDrainRequested then
         if not backBufferReady and then
           (for all P of presentations => not P.Leased and
              (for all T of P.Targets => not CuBit.Memory_Loans.Ready (T.Slot_Loan)))
         then return; end if;
         outputDrainRequested := True;
         outputReopenPending := False;
         cursorSaveValid := False;
         for Output in Output_Index loop
            if Output_Retirement.Status (outputRetirement (Output)) = Output_Retirement.Released then
               outputRetirement (Output) := Empty;
            end if;
         end loop;
      end if;
      pumpOutputRetirements;
   end releaseDisplayBuffer;

   function validDisplayInfo (Info : Message) return Boolean is
   begin
      if Info.tag.label /= OP_DISPLAY_GET_INFO or else Info.tag.length /= 4 or else
        Info.tag.protocol /= 0 or else Info.tag.reserved /= 0 or else
        Info.words (0) not in 1 .. Unsigned_64 (DP.Positive_Extent'Last) or else
        Info.words (1) not in 1 .. Unsigned_64 (DP.Positive_Extent'Last) or else
        Info.words (2) > Unsigned_64 (DP.Buffer_Pitch'Last) or else Info.words (3) /= 32
      then
         return False;
      end if;
      return DP.Valid_Layout
        ((DP.Positive_Extent (Info.words (0)),
          DP.Positive_Extent (Info.words (1)), DP.Buffer_Pitch (Info.words (2))));
   end validDisplayInfo;

   procedure prepareOutput
     (Output : Output_Index; Info : Message; Ok : out Boolean; Wait_For_Owner : Boolean := True)
   is
      P : Output_Presentation renames presentations (Output);
      Response : Message;
      Layout : DP.Buffer_Layout;
      Pages : Unsigned_64;
      Ignored : Unsigned_64;
      Granted : Boolean;
      On_Screen : BP.Slot := 0;
   begin
      Ok := False;
      if outputDrainRequested then return; end if;
      if Output_Retirement.Status (outputRetirement (Output)) not in
        Output_Retirement.Idle | Output_Retirement.Released
      then return; end if;
      declare Empty : Output_Retirement.State; begin outputRetirement (Output) := Empty; end;
      if not validDisplayInfo (Info) then return; end if;
      -- Output zero retains the bounded shell-to-Desktop handoff retry.
      -- An optional output must not delay startup behind an existing owner.
      if Desktop_Fault_Policy.Exit_After_First_Frame and then Output = 0 and then
        not faultChecked
      then
         --  Test only: an earlier owner still holds the lease when this
         --  desktop is the restart of one that ended.
         faultChecked := True;
         Response := callDisplay (OP_DISPLAY_GET_STATUS, Output => Output);
         tookOverDisplay := Response.tag.label = OP_DISPLAY_GET_STATUS and then
           Response.tag.length = 4 and then Response.words (2) /= 0;
         if tookOverDisplay then
            debugPrint ("DESKTOP-TEST-FAULT: restarted; taking the display over" & LF);
         end if;
      end if;
      for Attempt in 1 .. (if Output = 0 and then Wait_For_Owner then 100 else 1) loop
         Response := callDisplay (OP_DISPLAY_ACQUIRE, Output => Output);
         exit when Response.tag.label = OP_DISPLAY_ACQUIRE and then
           Response.tag.length = 1 and then Response.words (0) = 0;
         if Output = 0 and then Wait_For_Owner and then Attempt < 100 then
            Ignored := CuBit.Waits.Sleep_For (2);
         end if;
      end loop;
      if Response.tag.label /= OP_DISPLAY_ACQUIRE or else
        Response.tag.length /= 1 or else Response.words (0) /= 0
      then
         return;
      end if;
      P.Leased := True;
      P.Trace_Output := Output;
      Layout := (DP.Positive_Extent (Info.words (0)),
                 DP.Positive_Extent (Info.words (1)),
                 DP.Buffer_Pitch (Info.words (2)));
      P.Pitch := Natural (Layout.Pitch);
      P.Geometry := (Width => DG.Physical_Extent (Layout.Width),
                     Height => DG.Physical_Extent (Layout.Height), others => <>);
      --  UI-020: where the backend lends its scanout buffers (three: GPU
      --  outputs), compose straight into them; else (the firmware
      --  framebuffer) Display copies each frame's damage from ours.
      Response := callDisplay (OP_DISPLAY_GET_STATUS, Output => Output);
      P.Lent := Response.tag.label = OP_DISPLAY_GET_STATUS and then Response.tag.length = 4 and then
        (Response.words (1) and Display_Lends_Scanout) /= 0;
      --  Desktop reaches the GPU only through Display: it holds no endpoint
      --  to the GPU driver, so it can neither present nor clear there. A
      --  loan is display's derived grant, not authority over the GPU.
      if P.Lent and then CuBit.Handles.Valid (CuBit.Handles.Startup.Endpoint_Named ("gpu")) then
         debugPrint ("desktop: holds a GPU endpoint; not composing into lent scanout" & LF);
         P.Lent := False;
      end if;
      --  desktop.composition CPU_Copy: the copy path (LAT-003's A/B).
      if P.Lent and then Desktop_Composition_Settings.Scanout = Desktop_Composition_Settings.Copied then
         debugPrint ("desktop: desktop.composition asks for copies; not composing into lent scanout" & LF);
         P.Lent := False;
      end if;
      --  Each buffer's rows, then the page of its frames' damage records
      --  (CuBit.Display_Frame_Damage, LAT-002 multi-rect submit). Lent
      --  slots keep their rows too: a refused first loan copies instead.
      Pages := (DP.Byte_Length (Layout) + 4095) / 4096 + FD.Record_Bytes / 4096;
      for B in BP.Live_Slot loop
         CuBit.Memory_Loans.Create_Mapped (Pages, P.Targets (B).Slot_Loan, Granted);
         P.Targets (B).Granted := Granted;
         if not Granted then closeOutput (Output); return; end if;
         P.Targets (B).Address := P.Targets (B).Slot_Loan.Base;
         Response := CuBit.Desktop_Messages.From_Wire (DSP.With_Output
           ((if P.Lent then PW.Encode_Lend_Request (PW.Attachment'(B, (Unsigned_64 (B), Layout)))
             else PW.Encode (PW.Attachment'(B, (Unsigned_64 (B), Layout)))), Output));
         if P.Lent then
            declare
               package HIPC renames CuBit.Handles.IPC;
               Res : HIPC.Call_Result;
               Loan : PW.Loan_Decoding;
               Mapped : System.Address;
               Mapped_Bytes : Unsigned_64;
               Acquired : Boolean;
               use type DP.Buffer_Layout;
            begin
               Res := HIPC.Call_With
                 (Desktop_Endpoints.Display_Service, Response,
                  CuBit.Messages.Deadline_After (Display_Call_Deadline_Ms),
                  [1 => CuBit.Memory_Loans.Lend (P.Targets (B).Slot_Loan, Writable => False)],
                  Capacity => 1);
               Response.tag := Res.Tag;
               Loan := PW.Decode_Loan (CuBit.Desktop_Messages.To_Wire (Response));
               if (not Res.Answered or else not Loan.Valid or else Loan.Value.Buffer /= B or else
                   Loan.Value.Source.Layout /= Layout or else Res.Received.Count = 0)
                 and then B = BP.Live_Slot'First
               then
                  --  Nothing lent yet: copy frames to Display instead.
                  debugPrint ("desktop: display lent no scanout buffer; copying frames" & LF);
                  P.Lent := False;
                  Response := CuBit.Desktop_Messages.From_Wire (DSP.With_Output
                    (PW.Encode (PW.Attachment'(B, (Unsigned_64 (B), Layout))), Output));
                  Response.tag := CuBit.Memory_Loans.Call_Lending
                    (Desktop_Endpoints.Display_Service, Response, P.Targets (B).Slot_Loan,
                     Writable => False,
                     Deadline => CuBit.Messages.Deadline_After (Display_Call_Deadline_Ms));
                  if Response.tag.label /= PW.Attach_Buffer or else Response.tag.length /= 1 or else
                    Response.tag.protocol /= 0 or else Response.tag.reserved /= 0 or else Response.words (0) /= 0
                  then closeOutput (Output); return; end if;
                  goto Next_Slot;
               end if;
               if not Res.Answered or else not Loan.Valid or else Loan.Value.Buffer /= B or else
                 Loan.Value.Source.Layout /= Layout or else Res.Received.Count = 0
               then
                  debugPrint ("desktop: display lent no scanout buffer for slot" & B'Image & LF);
                  closeOutput (Output); return;
               end if;
               CuBit.Memory_Loans.Map_Carried
                 (HIPC.Carried_At (Res.Received, 1), DP.Byte_Length (Layout),
                  Writable => True, Mem => P.Targets (B).Loan_Mem, Base => Mapped,
                  Mapped_Bytes => Mapped_Bytes, OK => Acquired);
               if not Acquired then
                  debugPrint ("desktop: lent scanout buffer not mapped, slot" & B'Image & LF);
                  closeOutput (Output); return;
               end if;
               P.Targets (B).Lent := True;
               --  Slot 1's own rows become the private composition buffer.
               if B = BP.Live_Slot'First and then Desktop_Composition_Settings.Scanout = Desktop_Composition_Settings.Staged then
                  P.Composed := P.Targets (B).Slot_Loan.Base;
                  P.Staged := True;
               end if;
               P.Targets (B).Address := Mapped;
               if Loan.Value.On_Screen then On_Screen := B; end if;
               if not lentMappingReported then
                  lentMappingReported := True;
                  debugPrint ("desktop: lent buffer mapped WB (CAP_MEMORY mappings are PAT 0, write-back)" & LF);
               end if;
               if not Loan.Value.On_Screen then
                  Desktop_Memory_Bench.Run_Once (Mapped, Natural (DP.Byte_Length (Layout)));
               end if;
            end;
         else
            Response.tag := CuBit.Memory_Loans.Call_Lending
              (Desktop_Endpoints.Display_Service, Response, P.Targets (B).Slot_Loan,
               Writable => False,
               Deadline => CuBit.Messages.Deadline_After (Display_Call_Deadline_Ms));
            if Response.tag.label /= PW.Attach_Buffer or else Response.tag.length /= 1 or else
              Response.tag.protocol /= 0 or else Response.tag.reserved /= 0 or else Response.words (0) /= 0
            then closeOutput (Output); return; end if;
         end if;
         <<Next_Slot>> null;
      end loop;
      Response := CuBit.Desktop_Messages.From_Wire (DSP.With_Output (PW.Encode_Open, Output));
      Response.tag := capCall (Desktop_Endpoints.Display_Service, Response, CuBit.Messages.Deadline_After (Display_Call_Deadline_Ms));
      if Response.tag.label /= PW.Open_Session or else Response.tag.length /= 4 or else
        Response.tag.protocol /= 0 or else Response.tag.reserved /= 0 or else
        Response.words (0) /= 0 or else Response.words (1) = 0 or else
        Response.words (2) /= 3 or else Response.words (3) /= 1
      then closeOutput (Output); return; end if;
      P.Transfer := CP.Open (Response.words (1));
      P.Pool := BP.Open (Response.words (1));
      --  The lent buffer on screen now is the front until a frame latches.
      if P.Lent and then On_Screen /= 0 then BP.Seed_Front (P.Pool, On_Screen); end if;
      debugPrint ("desktop: output" & Output'Image &
        (if P.Lent then " composes into the lent scanout buffers (no GPU endpoint held)"
         else " copies frames to Display") &
        (if P.Staged then "; staged: private buffer, streamed out" else "") & LF);
      P.Repaint := RP.Open ((0, 0, Natural (Layout.Width), Natural (Layout.Height)));
      declare Writer : BP.Ticket;
      begin
         BP.Acquire (P.Pool, Writer);
         if Writer = BP.None then closeOutput (Output); return; end if;
         P.Buffer := (if P.Staged then P.Composed else P.Targets (Writer.Buffer).Address);
      end;
      P.Enabled := True;
      Ok := True;
   end prepareOutput;

   --  The outputs reopened at new modes (a resized VM window): keep every
   --  window on the output it was on, inside that output's new work area;
   --  maximized windows fill it; the shell spans the new desktop.
   --  "WxH" with no padding (log markers the tests match).
   function Dimensions (Width, Height : Natural) return String is
      W : constant String := Width'Image;
      H : constant String := Height'Image;
   begin
      return W (W'First + 1 .. W'Last) & "x" & H (H'First + 1 .. H'Last);
   end Dimensions;

   procedure relayoutAfterModeChange (Old : DL.Layout) is
      function Translate (Value : Natural; Old_Origin, New_Origin : DG.Output_Origin;
                          Extent, Object_Extent : Natural) return Natural is
         Low : constant Integer := Integer (New_Origin);
         High : constant Integer := Low + Integer'Max (0, Integer (Extent) - Integer (Object_Extent));
      begin
         return Natural (Integer'Max (Low, Integer'Min (High,
           Integer (Value) - Integer (Old_Origin) + Low)));
      end Translate;
      Pointer : DL.Pointer_Position;
   begin
      if Old.Count = 0 or else desktopLayout.Count = 0 then return; end if;
      for S of store.Surfaces loop
         if S.used and then (S.flags and SURFACE_FLAG_WINDOW) /= 0 then
            declare
               Owner : constant DL.Pointer_Position := DL.Confine (Old,
                 (DG.Logical_Coordinate (S.x + Natural'Min (S.w / 2, 64)),
                  DG.Logical_Coordinate (S.y + Natural'Min (S.h / 2, 12))));
               Screen : constant DL.Viewport_Index :=
                 (if Owner.Screen <= desktopLayout.Count then Owner.Screen else 1);
               Old_G : DG.Output renames Old.Items (Owner.Screen).Geometry;
               New_G : DG.Output renames desktopLayout.Items (Screen).Geometry;
               B : constant Rect := logicalBounds (New_G);
               Work_Height : constant Natural := B.h -
                 (if Screen = Natural (primaryOutput) + 1 then Natural'Min (B.h, TASKBAR_H) else 0);
            begin
               if S.maximized then
                  declare
                     Area : constant Rect := windowWorkArea (B);
                     W : Natural := Area.w;
                     H : Natural := Area.h;
                  begin
                     clampSurfaceSize (S, W, H);
                     S.x := Area.x; S.y := Area.y;
                     if S.w /= W or S.h /= H then
                        S.w := W; S.h := H; S.serial := S.serial + 1;
                        if S.owner /= No_Process then
                           queueConfigure (S.id, Unsigned_64 (W), Unsigned_64 (H));
                        end if;
                     end if;
                  end;
               else
                  declare
                     W : Natural := Natural'Min (S.w, B.w);
                     H : Natural := Natural'Min (S.h, Work_Height);
                  begin
                     clampSurfaceSize (S, W, H);
                     if W /= S.w or H /= S.h then
                        S.w := W; S.h := H; S.serial := S.serial + 1;
                        if S.owner /= No_Process then
                           queueConfigure (S.id, Unsigned_64 (W), Unsigned_64 (H));
                        end if;
                     end if;
                  end;
                  S.x := Translate (S.x, Old_G.X, New_G.X, B.w, S.w);
                  S.y := Translate (S.y, Old_G.Y, New_G.Y, Work_Height, Natural'Min (S.h, Work_Height));
               end if;
               S.restoreX := Translate (S.restoreX, Old_G.X, New_G.X, B.w, S.restoreW);
               S.restoreY := Translate (S.restoreY, Old_G.Y, New_G.Y, Work_Height,
                                        Natural'Min (S.restoreH, TITLE_HEIGHT));
               S.dirty := True;
            end;
         elsif S.used and then (S.flags and SURFACE_FLAG_SHELL) /= 0 then
            S.x := 0; S.y := 0; S.w := fbWidth; S.h := fbHeight;
            S.dirty := True;
         end if;
      end loop;
      Pointer := DL.Confine (desktopLayout,
        (DG.Logical_Coordinate (cursorX), DG.Logical_Coordinate (cursorY)));
      cursorX := Natural (Pointer.Point.X);
      cursorY := Natural (Pointer.Point.Y);
      launchMenuOpen := False;
      deskbarPanelOpen := False;
      groupListOpen := False;
      settingsView.Applied_Layout := desktopLayout;
      settingsView.Pending_Layout := desktopLayout;
      for I in 1 .. desktopLayout.Count loop
         declare
            B : constant Rect := logicalBounds (desktopLayout.Items (I).Geometry);
         begin
            debugPrint ("desktop: output" & Natural'Image (I - 1) & " re-laid out " &
              Dimensions (Natural (desktopLayout.Items (I).Geometry.Width),
                          Natural (desktopLayout.Items (I).Geometry.Height)) &
              " logical " & Dimensions (B.w, B.h) & " scale" &
              desktopLayout.Items (I).Geometry.Scale.Numerator'Image & "/" &
              desktopLayout.Items (I).Geometry.Scale.Denominator'Image & LF);
         end;
      end loop;
   end relayoutAfterModeChange;

   procedure setupDisplayBuffer (ok : out Boolean; Wait_For_Owner : Boolean := True) is
      First_Info : constant Message := callDisplay (OP_DISPLAY_GET_INFO);
      Second_Info : constant Message := callDisplay (OP_DISPLAY_GET_INFO, Output => 1);
      Prepared : Boolean;
      Layout : DP.Buffer_Layout;
      Candidate : DL.Layout;
      Choice : DL.Primary_Selection;
      Raw, Pages, Drag_Raw : Unsigned_64;
      Total_Width, Total_Height : Natural;
      Previous : constant DL.Layout := desktopLayout;
      Modes_Changed : Boolean := False;
   begin
      ok := False;
      if outputDrainRequested then return; end if;
      prepareOutput (0, First_Info, Prepared, Wait_For_Owner);
      if not Prepared then
         debugPrint ("desktop: display setup failed" & LF);
         return;
      end if;
      Total_Width := Natural (First_Info.words (0));
      Total_Height := Natural (First_Info.words (1));
      if validDisplayInfo (Second_Info) and then
        Natural (Second_Info.words (0)) <= Natural (DP.Positive_Extent'Last) - Total_Width
      then
         -- Admit logical bounds separately from physical target allocation.
         Layout := (DP.Positive_Extent (Total_Width + Natural (Second_Info.words (0))),
                    DP.Positive_Extent (Natural'Max (Total_Height, Natural (Second_Info.words (1)))),
                    DP.Buffer_Pitch ((Total_Width + Natural (Second_Info.words (0))) * 4));
         if (if nativeScene then Compositor_Workspace.Valid (Natural (Layout.Width), Natural (Layout.Height))
             else DP.Valid_Layout (Layout)) then
            prepareOutput (1, Second_Info, Prepared, False);
            if outputDrainRequested then return; end if;
            if Prepared then
               presentations (1).Geometry.X := DG.Output_Origin (Total_Width);
               Total_Width := Natural (Layout.Width);
               Total_Height := Natural (Layout.Height);
            end if;
         end if;
      end if;
      Candidate.Count := (if presentations (1).Enabled then 2 else 1);
      for Output in Output_Index loop
         if presentations (Output).Enabled then
            Candidate.Items (Natural (Output) + 1) :=
              (DL.Named_Display_ID (Natural (Output) + 1),
               presentations (Output).Geometry);
         end if;
      end loop;
      if outputReopenPending then
         --  New modes (a resized VM window): carry the scale over and pack
         --  the outputs again; otherwise restore the arrangement exactly.
         Modes_Changed := not Compositor_Layout_Restore.Compatible (desktopLayout, Candidate);
         if Modes_Changed and then displayScale.Auto then
            --  Auto scale follows the new mode (a 4K monitor switched from
            --  the firmware's 1080p gets 200%), packed as at startup.
            declare
               Wanted : DL.Layout := Candidate;
            begin
               for I in 1 .. Wanted.Count loop
                  Wanted.Items (I).Geometry.Scale := startupScale (Wanted.Items (I).Geometry);
               end loop;
               Candidate := Compositor_Layout_Resize.Carry_Settings
                 (Wanted, Candidate,
                  (CuBit.Display_Arrangement.Minimum_Width, CuBit.Display_Arrangement.Minimum_Height));
            end;
         elsif Modes_Changed then
            Candidate := Compositor_Layout_Resize.Carry_Settings
              (desktopLayout, Candidate,
               (CuBit.Display_Arrangement.Minimum_Width, CuBit.Display_Arrangement.Minimum_Height));
         end if;
         Candidate := Compositor_Layout_Restore.Choose (desktopLayout, Candidate);
      else
         --  A fresh session: each output at its startup scale
         --  (desktop.display.scale), packed left to right; a packing the
         --  layout rules reject keeps every output at 100%.
         declare
            Wanted : DL.Layout := Candidate;
         begin
            for I in 1 .. Wanted.Count loop
               Wanted.Items (I).Geometry.Scale := startupScale (Wanted.Items (I).Geometry);
            end loop;
            Candidate := Compositor_Layout_Resize.Carry_Settings
              (Wanted, Candidate,
               (CuBit.Display_Arrangement.Minimum_Width, CuBit.Display_Arrangement.Minimum_Height));
         end;
      end if;
      Total_Width := 0; Total_Height := 0;
      for I in 1 .. Candidate.Count loop
         declare B : constant DG.Logical_Rectangle := DG.Bounds (Candidate.Items (I).Geometry);
         begin
            if B.Right <= 0 or B.Bottom <= 0 then
               for Output in Output_Index loop closeOutput (Output); end loop;
               return;
            end if;
            Total_Width := Natural'Max (Total_Width, Natural (B.Right));
            Total_Height := Natural'Max (Total_Height, Natural (B.Bottom));
         end;
      end loop;
      for Output in Output_Index loop
         if presentations (Output).Enabled then
            presentations (Output).Geometry := Candidate.Items (Natural (Output) + 1).Geometry;
         end if;
      end loop;
      if DL.Validate (Candidate).Status /= DL.Accepted then
         for Output in Output_Index loop closeOutput (Output); end loop;
         debugPrint ("desktop: disconnected layout rejected" & LF);
         return;
      end if;
      Choice := DL.Select_Primary (Candidate, preferredPrimary);
      if not Choice.Available then
         for Output in Output_Index loop closeOutput (Output); end loop;
         return;
      end if;
      primaryOutput := Output_Index (Choice.Index - 1);
      if Total_Width not in 1 .. Natural (DP.Positive_Extent'Last) or else
        Total_Height not in 1 .. Natural (DP.Positive_Extent'Last)
      then
         for Output in Output_Index loop closeOutput (Output); end loop;
         return;
      end if;
      Layout := (DP.Positive_Extent (Total_Width),
                 DP.Positive_Extent (Total_Height),
                 DP.Buffer_Pitch (Total_Width * 4));
      if (if nativeScene then not Compositor_Workspace.Valid (Total_Width, Total_Height)
          else not DP.Valid_Layout (Layout)) then
         for Output in Output_Index loop closeOutput (Output); end loop;
         return;
      end if;
      Pages := 0;
      privateSceneAddr := System.Null_Address;
      backBufferAddr := System.Null_Address;
      sceneCapacityBytes := 0;
      if not nativeScene then
         Pages := (DP.Byte_Length (Layout) + 4095) / 4096;
         -- Reusable private scene capacity, bounded by the existing scene budget.
         -- Rearrangement changes stride/extents but never allocates on drag/Apply.
         -- Scanout buffers/grants keep their original sizes and lifetimes.
         if Candidate.Count = 2 then
            Pages := (Unsigned_64'Min (DP.Maximum_Buffer_Bytes,
              Unsigned_64 (Total_Width) * (First_Info.words (1) + Second_Info.words (1)) * 4) + 4095) / 4096;
         end if;
         allocatePixelStorage (Pages, Raw, sceneAllocation);
         if Raw = Unsigned_64'Last and then Pages > (DP.Byte_Length (Layout) + 4095) / 4096 then
            Pages := (DP.Byte_Length (Layout) + 4095) / 4096;
            allocatePixelStorage (Pages, Raw, sceneAllocation);
         end if;
         if Raw = Unsigned_64'Last then
            for Output in Output_Index loop closeOutput (Output); end loop;
            debugPrint ("desktop: scene allocation failed" & LF);
            return;
         end if;
         privateSceneAddr := To_Address (Integer_Address (Raw));
         backBufferAddr := privateSceneAddr;
         sceneCapacityBytes := Natural (Pages * 4096);
      else
         debugPrint ("desktop: native scene allocation bytes=0" & LF);
      end if;
      fbWidth := Total_Width;
      fbHeight := Natural (Layout.Height);
      fbPitch := Compositor_Workspace.Pitch (Total_Width);
      fbBpp := 32;
      dragBaseReady := False;
      dragBaseBufferAddr := System.Null_Address;
      Drag_Raw := Unsigned_64'Last;
      if not nativeScene then allocatePixelStorage (Pages, Drag_Raw, dragAllocation); end if;
      if Drag_Raw /= Unsigned_64'Last then
         dragBaseBufferAddr := To_Address (Integer_Address (Drag_Raw));
      elsif not nativeScene then
         debugPrint ("desktop: retained drag layer unavailable" & LF);
      end if;
      directOutput := not nativeScene and then Candidate.Count = 1 and then presentations (0).Pitch = fbPitch;
      if directOutput then
         backBufferAddr := presentations (0).Buffer;
         debugPrint ("desktop: direct pooled rendering active" & LF);
      end if;
      if nativeScene then debugPrint ("desktop: native output scene rendering active" & LF); end if;
      backBufferReady := True;
      debugPrint ("desktop: wallpaper uses retained scene layers" & LF);
      debugPrint ("desktop: active outputs=" & Candidate.Count'Image &
        " primary=" & primaryOutput'Image & LF);
      desktopLayout := Candidate;
      if Modes_Changed then
         relayoutAfterModeChange (Previous);
      end if;
      syncPointerPlane;
      ok := True;
   end setupDisplayBuffer;

   procedure armOutputWatch is
      package HIPC renames CuBit.Handles.IPC;
      package N renames CuBit.Handles.Notifications;
      use type N.ABI.Outcome;
      Waker : N.Waker := N.No_Waker;
      Msg : Message;
      Res : HIPC.Call_Result;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if not outputWatchUsable or else not backBufferReady
        or else outputDrainRequested or else outputReopenPending
      then
         return;
      end if;
      if outputWatchArmed then
         if N.Valid (outputWatchNotif) and then N.Wait (outputWatchNotif, N.Now) /= 0 then
            outputChangeNoticed := True;
         end if;
         return;
      end if;
      if not N.Valid (outputWatchNotif) then
         if N.Create (CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text),
                      outputWatchNotif) = N.ABI.Ok
         then
            if N.Bind_Leaf_To_Thread (outputWatchNotif, 16#80#) /= N.ABI.Ok then
               Ignore_Close := N.Close (outputWatchNotif);
               outputWatchNotif := N.No_Waitable;
            end if;
         end if;
      end if;
      if not N.Valid (outputWatchNotif)
        or else N.Mint_Waker (outputWatchNotif, 1, Grant => False, Result => Waker) /= N.ABI.Ok
      then
         return;
      end if;
      Msg := CuBit.Desktop_Messages.From_Wire
        (OM.Encode_Watch (CuBit.Output_Discovery.Display_Broker, outputRevisionSeen));
      Res := HIPC.Call_With
        (Desktop_Endpoints.Display_Service, Msg, Deadline_After (1_000),
         [1 => HIPC.Moved (Waker)], 0);
      if not Res.Sent_Taken then
         Ignore_Close := N.Close (Waker);
      end if;
      if Res.Answered then
         declare
            Answer : constant OM.Revision_Decoding :=
              OM.Decode_Watch (CuBit.Output_Discovery.Display_Broker,
                               CuBit.Desktop_Messages.To_Wire (Msg));
         begin
            if Answer.Valid then
               outputWatchArmed := True;
               if Answer.Value /= outputRevisionSeen then
                  outputChangeNoticed := True;
               end if;
            else
               outputWatchUsable := False;
               debugPrint ("desktop: output mode watch unavailable" & LF);
            end if;
         end;
      end if;
   end armOutputWatch;

   --  The monitor on Output as its EDID names it (display.svc Identify);
   --  invalid for an output without EDID.
   function monitorIdentity (Output : Output_Index) return OM.Identity_Decoding is
     (OM.Decode_Identity (CuBit.Output_Discovery.Display_Broker, CuBit.Desktop_Messages.To_Wire
        (callDisplay (OM.Code (CuBit.Output_Discovery.Display_Broker, OM.Identify),
                      Output => DSP.Output_Number (Output)))));

   --  The mode saved for a monitor (desktop.display.mode.<monitor>): Auto
   --  when none is saved or the stored value is not a canonical Display_Mode.
   function savedMode (Monitor : OM.Monitor_Identity) return Desktop_Display_Mode_Settings.Preference is
      use all type CuBit.Settings.Outcome;
      package Modes renames Startup.Settings.Desktop_Display_Mode;
      Member : constant String := Desktop_Display_Mode_Settings.Member_For (Monitor);
      Stored : constant Modes.Reading := Modes.Read (Member);
   begin
      if Stored.Kind = Present then
         return Stored.Item;
      end if;
      if Stored.Kind /= Absent then
         debugPrint ("desktop: " & Modes.Setting_Prefix & Member & " " &
                     CuBit.Settings.Outcome'Image (Stored.Kind) & "; using Auto" & LF);
      end if;
      return Desktop_Display_Mode_Settings.Default;
   end savedMode;

   --  "WxH@60.000Hz" (or "@best") for logs.
   function Request_Text (Item : OM.Mode_Request) return String is
      function Rate (Millihertz : OM.Millihertz) return String is
         Whole : constant String := Natural'Image (Natural (Millihertz / 1000));
         Part : constant String := Natural'Image (1000 + Natural (Millihertz mod 1000));
      begin
         return Whole (Whole'First + 1 .. Whole'Last) & "." & Part (Part'First + 2 .. Part'Last) & "Hz";
      end Rate;
   begin
      return Dimensions (Natural (Item.Size.Width), Natural (Item.Size.Height)) & "@" &
        (case Item.Rate is
           when OM.Exact_Rate => Rate (Item.Refresh),
           when OM.Best_Rate => "best");
   end Request_Text;

   --  Display's catalog changed: find outputs whose host preference changed
   --  since we last acted on it, and re-lay them out. The first pass (at
   --  startup) also applies each monitor's saved mode (Settings > Monitor,
   --  DISP-016): the user kept it on that monitor, so it is applied even
   --  while desktop.display.modeset (Auto's switch to an Intel output's best
   --  mode) stays off.
   procedure handleOutputChange is
      package OD renames CuBit.Output_Discovery;
      use type OD.Output_Source, OD.Output_Role;
      Summary : OD.Summary_Decoding;
      Item : OD.Description_Decoding;
   begin
      outputChangeNoticed := False;
      Summary := OD.Decode_Summary (OD.Display_Broker, CuBit.Desktop_Messages.To_Wire
        (callDisplay (OD.Code (OD.Display_Broker, OD.Get_Catalog))));
      if not Summary.Valid then return; end if;
      outputRevisionSeen := Summary.Value.Revision;
      for Index in 1 .. Summary.Value.Count loop
         Item := OD.Decode_Description (OD.Display_Broker, CuBit.Desktop_Messages.To_Wire
           (callDisplay (OD.Code (OD.Display_Broker, OD.Get_Description),
                         Summary.Value.Revision, Unsigned_64 (Index))));
         exit when not Item.Valid;
         declare
            D : constant OD.Description := Item.Value.Item;
         begin
            if (D.Source = OD.Virtio_GPU or else D.Source = OD.Intel_Display)
              and then D.Role /= OD.Detected_Only and then
              D.Native_Number <= Natural (Output_Index'Last) and then
              presentations (Output_Index (D.Native_Number)).Enabled
            then
               declare
                  Output : constant Output_Index := Output_Index (D.Native_Number);
                  Preferred : constant OM.Mode := (D.Advertised_Width, D.Advertised_Height);
                  Current : constant OM.Mode := (D.Current_Width, D.Current_Height);
                  Monitor : constant OM.Identity_Decoding :=
                    (if firstOutputPass then monitorIdentity (Output) else (Valid => False));
                  Saved : constant Desktop_Display_Mode_Settings.Preference :=
                    (if Monitor.Valid then savedMode (Monitor.Value) else Desktop_Display_Mode_Settings.Default);
               begin
                  if not Saved.Auto then
                     --  A refusal (a mode the monitor no longer lists) is
                     --  fine: the reopen uses whatever the output has.
                     actedPreference (Output) := Preferred;
                     wantedModes (Output) := (True, Desktop_Display_Mode_Settings.Request_Of (Saved));
                     modeChangePending := True;
                     debugPrint ("desktop: output" & Output'Image & " saved mode " &
                       Request_Text (wantedModes (Output).Mode) & LF);
                  elsif (firstOutputPass and then D.Source = OD.Virtio_GPU) or else
                    (D.Source = OD.Intel_Display and then not displayModeset)
                  then
                     --  At startup a virtio-gpu host preference is only
                     --  recorded; it is followed when the host changes it.
                     --  An Intel output's best mode (advertised) waits for
                     --  desktop.display.modeset.
                     actedPreference (Output) := Preferred;
                  elsif Preferred /= actedPreference (Output) and then Preferred /= Current then
                     actedPreference (Output) := Preferred;
                     wantedModes (Output) := (True, (OM.Best_Rate, Preferred));
                     modeChangePending := True;
                     debugPrint ("desktop: output" & Output'Image & " host mode" &
                       " " & Dimensions (Preferred.Width, Preferred.Height) & LF);
                  else
                     actedPreference (Output) := Preferred;
                  end if;
               end;
            end if;
         end;
      end loop;
      firstOutputPass := False;
      catalogRefreshPending := True;
      if modeChangePending then
         releaseDisplayBuffer;
      end if;
   end handleOutputChange;

   --  DISP-005/016: the primary output's monitor (display.svc catalog: EDID
   --  size, best admitted mode; Identify: its name) and its modes with the
   --  GPU's verdicts (List_Mode), sorted for Settings > Monitor, with the
   --  choice saved for it.
   function monitorInfo return Desktop_Settings.Monitor_Info is
      package OD renames CuBit.Output_Discovery;
      package S renames Desktop_Display_Mode_Settings;
      use type OD.Output_Role, OD.Output_Source;
      Info : Desktop_Settings.Monitor_Info;
      Summary : OD.Summary_Decoding;
      Item : OD.Description_Decoding;
      Monitor : constant OM.Identity_Decoding := monitorIdentity (primaryOutput);
      Count : OM.Mode_Count := 0;
      function Img (Value : Natural) return String is
         T : constant String := Value'Image;
      begin
         return T (T'First + 1 .. T'Last);
      end Img;
      --  Integer square root (the diagonal in millimetres).
      function Root (Value : Natural) return Natural is
         R : Natural := 0;
      begin
         while (R + 1) * (R + 1) <= Value loop
            R := R + 1;
         end loop;
         return R;
      end Root;
      function Name return String is
         Text : String (1 .. (if Monitor.Valid then Monitor.Value.Name_Last else 0));
      begin
         for I in Text'Range loop
            Text (I) := Monitor.Value.Name (I);
         end loop;
         return (if Text'Length = 0 then "" else Text & ": ");
      end Name;
      function Listed (Index : OM.Mode_Index) return OM.Listing_Decoding is
        (OM.Decode_Listing (OD.Display_Broker, CuBit.Desktop_Messages.To_Wire
           (callDisplay (OM.Code (OD.Display_Broker, OM.List_Mode), Unsigned_64 (Index),
                         Output => DSP.Output_Number (primaryOutput)))));
   begin
      Info.Summary := Desktop_Settings.Line_Of ("No monitor information (firmware output without EDID)");
      Summary := OD.Decode_Summary (OD.Display_Broker, CuBit.Desktop_Messages.To_Wire
        (callDisplay (OD.Code (OD.Display_Broker, OD.Get_Catalog))));
      if Summary.Valid then
         for Index in 1 .. Summary.Value.Count loop
            Item := OD.Decode_Description (OD.Display_Broker, CuBit.Desktop_Messages.To_Wire
              (callDisplay (OD.Code (OD.Display_Broker, OD.Get_Description),
                            Summary.Value.Revision, Unsigned_64 (Index))));
            exit when not Item.Valid;
            declare
               D : constant OD.Description := Item.Value.Item;
               use type OD.Connection_State;
            begin
               --  DISP-009/010: a monitor attached where no pipe drives it.
               if D.Role = OD.Detected_Only and then D.Connection = OD.Connected_Not_Lit and then
                 Info.Attached_Used < Desktop_Settings.Attached_Lines
               then
                  declare
                     Attached : constant OM.Identity_Decoding :=
                       OM.Decode_Identity (OD.Display_Broker, CuBit.Desktop_Messages.To_Wire
                         (callDisplay (OM.Code (OD.Display_Broker, OM.Identify),
                                       Output => DSP.Output_Number (D.Native_Number))));
                     Text : String (1 .. (if Attached.Valid then Attached.Value.Name_Last else 0));
                  begin
                     for I in Text'Range loop
                        Text (I) := Attached.Value.Name (I);
                     end loop;
                     Info.Attached_Used := Info.Attached_Used + 1;
                     Info.Attached (Info.Attached_Used) := Desktop_Settings.Describe_Attached (D, Text);
                     declare
                        Row : Desktop_Settings.Attached_Monitor renames Info.Attached (Info.Attached_Used);
                     begin
                        debugPrint ("desktop: Settings also connected: " &
                          Row.Connector.Text (1 .. Row.Connector.Length) & " " & Row.Name.Text (1 .. Row.Name.Length) &
                          " " & Row.Best.Text (1 .. Row.Best.Length) & LF);
                     end;
                  end;
               end if;
               if D.Native_Number = Natural (primaryOutput) and then D.Role /= OD.Detected_Only then
                  if D.Width_MM /= 0 and then D.Height_MM /= 0 then
                     declare
                        Diagonal_MM : constant Natural := Root (D.Width_MM * D.Width_MM + D.Height_MM * D.Height_MM);
                        Diagonal_Tenths : constant Natural := (Diagonal_MM * 100 + 127) / 254;
                        DPI : constant Natural :=
                          (Natural (D.Current_Width) * 254 + D.Width_MM * 5) / (D.Width_MM * 10);
                     begin
                        Info.Summary := Desktop_Settings.Line_Of
                          (Name & Img (D.Width_MM) & " x " & Img (D.Height_MM) & " mm (" &
                           Img (Diagonal_Tenths / 10) & "." & Img (Diagonal_Tenths mod 10) & " in), " &
                           Img (DPI) & " dpi at " & Img (D.Current_Width) & " x " & Img (D.Current_Height));
                     end;
                  else
                     Info.Summary := Desktop_Settings.Line_Of (Name & "size not stated by its EDID");
                  end if;
                  Info.Detail := Desktop_Settings.Line_Of
                    ("Best mode " & Img (D.Advertised_Width) & " x " & Img (D.Advertised_Height) &
                     (if D.Source = OD.Intel_Display
                      then (if displayModeset then "; Auto applies it at startup (desktop.display.modeset on)"
                            else "; Auto keeps the firmware mode at startup (desktop.display.modeset off)")
                      else ""));
               end if;
            end;
         end loop;
      end if;
      declare
         First : constant OM.Listing_Decoding := Listed (1);
      begin
         if First.Valid then
            Count := First.Value.Count;
         end if;
      end;
      if Count > 0 then
         Info.Modes := new Desktop_Settings.Monitor_Modes (1 .. Natural (Count));
         declare
            Modes : Desktop_Settings.Monitor_Modes renames Info.Modes.all;
            Filled : Natural := 0;
         begin
            for Index in 1 .. Count loop
               declare
                  L : constant OM.Listing_Decoding := Listed (Index);
                  Position : Natural;
               begin
                  exit when not L.Valid or else L.Value.Count /= Count;
                  --  Insertion keeps the monitor's order among equal modes.
                  Position := Filled + 1;
                  while Position > 1 and then OM.Before (L.Value.Item, Modes (Position - 1)) loop
                     Modes (Position) := Modes (Position - 1);
                     Position := Position - 1;
                  end loop;
                  Modes (Position) := L.Value.Item;
                  Filled := Filled + 1;
               end;
            end loop;
            if Filled < Natural (Count) then
               --  The list changed while it was read: show none rather than
               --  a mix (Settings re-reads it after the next change).
               debugPrint ("desktop: mode list changed while read" & LF);
               Desktop_Settings.Free (Info.Modes);
            end if;
         end;
      end if;
      Info.Identified := Monitor.Valid;
      if Monitor.Valid then
         declare
            Saved : constant S.Preference := savedMode (Monitor.Value);
         begin
            Info.Saved_Auto := Saved.Auto;
            if not Saved.Auto and then Info.Modes /= null then
               for Row in Info.Modes'Range loop
                  if OM.Names (S.Request_Of (Saved), Info.Modes (Row)) then
                     Info.Saved_Row := Row;
                     exit;
                  end if;
               end loop;
            end if;
         end;
      end if;
      return Info;
   end monitorInfo;

   function settingsOpen return Boolean is
     (for some S of store.Surfaces => S.used and then S.appKind = APP_SETTINGS);
   procedure damageSettings is
   begin
      for S of store.Surfaces loop
         if S.used and then S.appKind = APP_SETTINGS then
            scheduleRedrawRect (surfaceRect (S));
         end if;
      end loop;
   end damageSettings;

   --  The Monitor page's rows: the one the output runs, and Auto's (the
   --  monitor's preferred admitted mode, else the first admitted one: the
   --  largest, fastest). Auto_Row when none.
   function currentRow (Info : Desktop_Settings.Monitor_Info) return Desktop_Settings.Mode_Row is
   begin
      if Info.Modes /= null then
         for Row in Info.Modes'Range loop
            if Info.Modes (Row).Current then return Row; end if;
         end loop;
      end if;
      return Desktop_Settings.Auto_Row;
   end currentRow;
   function bestRow (Info : Desktop_Settings.Monitor_Info) return Desktop_Settings.Mode_Row is
      use type OM.Admission;
      First : Desktop_Settings.Mode_Row := Desktop_Settings.Auto_Row;
   begin
      if Info.Modes /= null then
         for Row in Info.Modes'Range loop
            if Info.Modes (Row).Verdict = OM.Admitted then
               if Info.Modes (Row).Preferred then return Row; end if;
               if First = Desktop_Settings.Auto_Row then First := Row; end if;
            end if;
         end loop;
      end if;
      return First;
   end bestRow;

   --  Save the kept choice for the primary output's monitor.
   procedure storeModeChoice (Auto : Boolean; Trial : OM.Mode_Request) is
      package S renames Desktop_Display_Mode_Settings;
      use all type CuBit.Settings.Change_Outcome;
      Monitor : constant OM.Identity_Decoding := monitorIdentity (modeSwitch.Output);
      Status : CuBit.Settings.Change_Outcome;
   begin
      settingsView.Monitor_Status := Desktop_Settings.Mode_Kept;
      if not Monitor.Valid then
         return;
      end if;
      if not Auto and then Trial.Rate /= OM.Exact_Rate then
         settingsView.Monitor_Status := Desktop_Settings.Mode_Saved_Session_Only;
         return;
      end if;
      declare
         Choice : constant S.Preference :=
           (if Auto then S.Default
            else (Auto => False, Size => Trial.Size, Refresh => Trial.Refresh));
         Text : constant String := S.Encode (Choice);
         Member : constant String := S.Member_For (Monitor.Value);
      begin
         Startup.Settings.Desktop_Display_Mode.Write (Member, Choice, Status);
         if Status /= Done then
            settingsView.Monitor_Status := Desktop_Settings.Mode_Saved_Session_Only;
         end if;
         debugPrint ("desktop: display mode " & Startup.Settings.Desktop_Display_Mode.Setting_Prefix &
           Member & " " & Text &
           (if Status = Done then " saved" else " refused by Config") & LF);
      end;
   end storeModeChoice;

   --  Ask for Request on Output: the outputs drain, switch and reopen
   --  (applyWantedModes, then setupDisplayBuffer in the main loop).
   procedure switchMode (Output : Output_Index; Request : OM.Mode_Request) is
   begin
      wantedModes (Output) := (True, Request);
      modeChangePending := True;
      monitorRefreshPending := True;
      releaseDisplayBuffer;
   end switchMode;

   procedure applyMonitorChoice is
      Info : Desktop_Settings.Monitor_Info renames settingsView.Monitor_View;
      Choice : constant Desktop_Settings.Mode_Row := settingsView.Mode_Choice;
      Auto : constant Boolean := Choice = Desktop_Settings.Auto_Row;
      Target : constant Desktop_Settings.Mode_Row := (if Auto then bestRow (Info) else Choice);
      Running : constant Desktop_Settings.Mode_Row := currentRow (Info);
      Previous : constant OM.Mode_Request :=
        (if Running /= Desktop_Settings.Auto_Row then OM.Request_For (Info.Modes (Running))
         else (OM.Best_Rate, (CuBit.Output_Discovery.Extent (presentations (primaryOutput).Geometry.Width),
                              CuBit.Output_Discovery.Extent (presentations (primaryOutput).Geometry.Height))));
   begin
      if modeSwitch.Kind /= No_Switch or else modeTrial.Current = Desktop_Mode_Trial.Asking or else
        Info.Modes = null or else Target = Desktop_Settings.Auto_Row or else Target > Info.Modes'Last
      then
         return;
      end if;
      modeSwitch := (Trial_Switch, primaryOutput, Previous, OM.Request_For (Info.Modes (Target)), Auto, False);
      if Target = Running then
         --  Already there: nothing to try, only the choice to keep.
         storeModeChoice (Auto, modeSwitch.Trial);
         modeSwitch.Kind := No_Switch;
         Desktop_Settings.Set_Monitor (settingsView, monitorInfo);
         damageSettings;
         return;
      end if;
      debugPrint ("desktop: Settings mode " & Request_Text (modeSwitch.Trial) &
        (if Auto then " (Auto)" else "") & " from " & Request_Text (Previous) & LF);
      settingsView.Monitor_Status := Desktop_Settings.Mode_Switching;
      damageSettings;
      switchMode (primaryOutput, modeSwitch.Trial);
   end applyMonitorChoice;

   --  Go back to the mode before the trial (Revert, or no answer in time).
   procedure revertTrial (Why : Desktop_Settings.Mode_Status) is
      Back : constant OM.Mode_Request := modeTrial.Previous;
   begin
      debugPrint ("desktop: display mode trial " &
        (if Why = Desktop_Settings.Mode_Timed_Out then "timed out" else "reverted") & "; back to " &
        Request_Text (Back) & LF);
      modeSwitch := (Revert_Switch, modeSwitch.Output, modeTrial.Trial, Back, False, False);
      modeTrial := (Current => Desktop_Mode_Trial.Idle);
      settingsView.Trial_Open := False;
      settingsView.Focused := Desktop_Settings.Mode_List;
      settingsView.Monitor_Status := Why;
      damageSettings;
      switchMode (modeSwitch.Output, Back);
   end revertTrial;

   --  Each turn: the user's answer, the deadline, the countdown; and, once
   --  the outputs have reopened after a switch, the question or the outcome.
   procedure pumpModeTrial is
      Now : constant Desktop_Mode_Trial.Time := Desktop_Mode_Trial.Time_Of (nowMs);
   begin
      if catalogRefreshPending and then modeSwitch.Kind = No_Switch then
         catalogRefreshPending := False;
         if settingsOpen and then modeTrial.Current /= Desktop_Mode_Trial.Asking then
            declare
               Status : constant Desktop_Settings.Mode_Status := settingsView.Monitor_Status;
            begin
               Desktop_Settings.Set_Monitor (settingsView, monitorInfo);
               settingsView.Monitor_Status := Status;
            end;
            damageSettings;
         end if;
      end if;
      if modeSwitch.Kind /= No_Switch and then monitorRefreshPending and then backBufferReady and then
        not outputDrainRequested and then not outputReopenPending
      then
         monitorRefreshPending := False;
         if modeSwitch.Kind = Trial_Switch then
            if modeSwitch.Accepted and then
              Now <= Desktop_Mode_Trial.Time'Last - Desktop_Mode_Trial.Confirmation_Window
            then
               modeTrial := Desktop_Mode_Trial.Start (modeSwitch.Previous, modeSwitch.Trial, modeSwitch.Auto, Now);
               settingsView.Trial_Open := True;
               settingsView.Trial_Seconds := Desktop_Mode_Trial.Seconds_Left (modeTrial, Now);
               trialSecondsShown := settingsView.Trial_Seconds;
               settingsView.Focused := Desktop_Settings.Keep_Mode;
               settingsView.Monitor_Status := Desktop_Settings.Mode_Ready;
               debugPrint ("desktop: keep this display mode? (" & Request_Text (modeSwitch.Trial) & ")" & LF);
            else
               settingsView.Monitor_Status := Desktop_Settings.Mode_Refused;
               debugPrint ("desktop: Settings mode refused" & LF);
            end if;
         end if;
         modeSwitch.Kind := No_Switch;
         if settingsOpen then
            declare
               Status : constant Desktop_Settings.Mode_Status := settingsView.Monitor_Status;
            begin
               Desktop_Settings.Set_Monitor (settingsView, monitorInfo);
               settingsView.Monitor_Status := Status;
               if modeTrial.Current = Desktop_Mode_Trial.Asking then
                  --  The list shows the mode on trial chosen.
                  Desktop_Settings.Choose_Mode (settingsView, currentRow (settingsView.Monitor_View));
               end if;
            end;
            damageSettings;
         end if;
      end if;
      if modeTrial.Current /= Desktop_Mode_Trial.Asking then
         settingsView.Answer := Desktop_Settings.No_Response;
         return;
      end if;
      case settingsView.Answer is
         when Desktop_Settings.Keep_Response =>
            settingsView.Answer := Desktop_Settings.No_Response;
            debugPrint ("desktop: display mode kept " & Request_Text (modeTrial.Trial) & LF);
            storeModeChoice (modeTrial.Auto, modeTrial.Trial);
            modeTrial := (Current => Desktop_Mode_Trial.Idle);
            settingsView.Trial_Open := False;
            settingsView.Focused := Desktop_Settings.Mode_List;
            declare
               Status : constant Desktop_Settings.Mode_Status := settingsView.Monitor_Status;
            begin
               Desktop_Settings.Set_Monitor (settingsView, monitorInfo);
               settingsView.Monitor_Status := Status;
            end;
            damageSettings;
            return;
         when Desktop_Settings.Revert_Response =>
            settingsView.Answer := Desktop_Settings.No_Response;
            revertTrial (Desktop_Settings.Mode_Reverted);
            return;
         when Desktop_Settings.No_Response => null;
      end case;
      if Desktop_Mode_Trial.Expired (modeTrial, Now) then
         revertTrial (Desktop_Settings.Mode_Timed_Out);
      elsif Desktop_Mode_Trial.Seconds_Left (modeTrial, Now) /= trialSecondsShown then
         trialSecondsShown := Desktop_Mode_Trial.Seconds_Left (modeTrial, Now);
         settingsView.Trial_Seconds := trialSecondsShown;
         damageSettings;
      end if;
   end pumpModeTrial;

   --  Before reopening: switch each output that wants a new mode. A refusal
   --  (or a fitted mode) is fine: the reopen uses whatever the output has.
   procedure applyWantedModes is
      Call : Message;
      Answer : OM.Result_Decoding;
   begin
      modeChangePending := False;
      for Output in Output_Index loop
         if wantedModes (Output).Pending then
            wantedModes (Output).Pending := False;
            Call := CuBit.Desktop_Messages.From_Wire (DSP.With_Output
              (OM.Encode_Set_Mode (CuBit.Output_Discovery.Display_Broker,
                                   wantedModes (Output).Mode), Output));
            Call.tag := capCall (Desktop_Endpoints.Display_Service, Call,
                                 CuBit.Messages.Deadline_After (MODE_CALL_DEADLINE_MS));
            Answer := OM.Decode_Result (CuBit.Output_Discovery.Display_Broker,
                                        CuBit.Desktop_Messages.To_Wire (Call));
            if Answer.Valid then
               debugPrint ("desktop: output" & Output'Image & " mode " &
                 Request_Text (wantedModes (Output).Mode) & " -> " &
                 Dimensions (Answer.Value.Current.Width, Answer.Value.Current.Height) &
                 (if Answer.Value.Status = DP.Success then "" else " (refused)") & LF);
            else
               debugPrint ("desktop: output" & Output'Image & " mode change refused" & LF);
            end if;
            if modeSwitch.Kind /= No_Switch and then Output = modeSwitch.Output then
               modeSwitch.Accepted := Answer.Valid and then Answer.Value.Status = DP.Success;
            end if;
         end if;
      end loop;
   end applyWantedModes;

   procedure queryDisplayInfo (ok : out Boolean) is
      Info : constant Message := callDisplay (OP_DISPLAY_GET_INFO);
   begin
      ok := validDisplayInfo (Info);
      if ok then
         fbWidth := Natural (Info.words (0));
         fbHeight := Natural (Info.words (1));
         fbPitch := Natural (Info.words (2));
         fbBpp := 32;
      else
         debugPrint ("desktop: display info unsupported" & LF);
      end if;
   end queryDisplayInfo;

   procedure activateInternalSession (ok : out Boolean) is
      displayReady : Boolean := True;
   begin
      ok := False;

      if not backBufferReady and then not outputReopenPending then
         setupDisplayBuffer (displayReady);
      end if;
      if not displayReady then
         return;
      end if;

      if internalShellSurface = 0 then
         createInternalSurface
           (SURFACE_FLAG_SHELL, 0, 0, fbWidth, fbHeight,
            APP_CLIENT, internalShellSurface);
      end if;

      if internalShellSurface = 0 then
         return;
      end if;

      claimInput;
      scheduleRedraw;
      ok := True;
   end activateInternalSession;

   --  The CPU bootstrap frame (no renderer/GPU owner). Submit_Bootstrap draws
   --  and submits one; Poll_Bootstrap advances it once, without waiting, and
   --  says when Display has released it (storage writable, nothing shown
   --  from it, no fault): only then may a renderer use the pool.
   procedure Submit_Bootstrap (Submitted : out Boolean) is
      P : Output_Presentation renames presentations (primaryOutput);
   begin
      Submitted := False;
      if not backBufferReady or else not P.Enabled or else
        not CP.Writable (P.Transfer) or else not BP.Writable (P.Pool, BP.Writer (P.Pool))
      then return; end if;
      -- This CPU frame has no renderer/GPU owner. Do not call Begin_Output:
      -- early renderer admission would irreversibly select software.
      Bootstrap_CPU := True;
      Compositor_Damage.Add (P.Damage, (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
      pumpOutput (primaryOutput);
      Submitted := CP.Current (P.Transfer) in CP.Prepared | CP.In_Flight;
      if Submitted and then bootstrapFrames < Unsigned_64'Last then
         bootstrapFrames := bootstrapFrames + 1;
      end if;
   end Submit_Bootstrap;

   procedure Poll_Bootstrap (Released : out Boolean) is
      P : Output_Presentation renames presentations (primaryOutput);
   begin
      Released := False;
      if CP.Current (P.Transfer) = CP.Prepared then
         submitPreparedOutput (primaryOutput);
      end if;
      -- Sole existing CQ dispatcher authenticates exact token/session/frame,
      -- retires Display ownership and routes unrelated completions normally.
      collectPresentations;
      if CP.Writable (P.Transfer) and then BP.Displayed (P.Pool) = BP.None and then
        not BP.Faulted (P.Pool) and then not BP.Rendering (P.Pool)
      then
         Bootstrap_CPU := False;
         RP.Invalidate (P.Repaint, (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
         Compositor_Damage.Add (P.Damage, (0, 0, Natural (P.Geometry.Width), Natural (P.Geometry.Height)));
         Released := True;
         if not bootstrapReleased then
            bootstrapReleased := True;
            debugPrint ("DESKTOP-BOOTSTRAP: released; renderer may start" & LF);
         end if;
      end if;
   end Poll_Bootstrap;

   --  Wait for the bootstrap frame in flight to be released, at most
   --  Limit_Ms (the clock checked between 1 ms sleeps, attempts bounded too).
   Bootstrap_Release_Limit_Ms : constant := 2_000;
   procedure Await_Bootstrap (Limit_Ms : Unsigned_64; Ready : out Boolean) is
      Started : constant Unsigned_64 := nowMs;
      Ignore : Unsigned_64;
   begin
      Ready := False;
      if Started = Unsigned_64'Last then return; end if;
      for Attempt in 1 .. Bootstrap_Release_Limit_Ms loop
         -- Bound attempts even if the clock freezes. Exhaustion never
         -- authorizes renderer startup or release of uncertain storage.
         Poll_Bootstrap (Ready);
         if Ready then return; end if;
         declare Now : constant Unsigned_64 := nowMs; begin
            if Now = Unsigned_64'Last or else Now < Started or else Now - Started >= Limit_Ms then return; end if;
         end;
         Ignore := CuBit.Waits.Sleep_For (1);
      end loop;
   end Await_Bootstrap;

   procedure Present_Bootstrap (Ready : out Boolean) is
      Submitted : Boolean;
   begin
      Ready := False;
      Submit_Bootstrap (Submitted);
      if Submitted then
         Await_Bootstrap (Bootstrap_Release_Limit_Ms, Ready);
      end if;
   end Present_Bootstrap;

   --  The renderer worker runs; keep the bootstrap screen alive and log the
   --  steps it passes, until it finishes or Renderer_Startup_Budget_Ms has
   --  passed. Finished: it did. Storage_Ready: the bootstrap pool is
   --  released (no frame of ours in flight), as a renderer requires.
   procedure Wait_For_Renderer (Finished, Storage_Ready : out Boolean) is
      Poll_Ms : constant := 10;
      Started : constant Unsigned_64 := nowMs;
      Next_Tick : Unsigned_64 := Started + Bootstrap_Tick_Ms;
      In_Flight : Boolean := False;
      Held_Reported : Boolean := False;
      Released, Submitted : Boolean;
      Now : Unsigned_64;
      Ignore : Unsigned_64;
   begin
      Finished := False;
      Storage_Ready := False;
      loop
         Desktop_Breadcrumbs.Mark (Desktop_Startup_Progress.Current);
         Finished := Desktop_Renderer_Worker.Finished;
         exit when Finished;
         Now := nowMs;
         exit when Now = Unsigned_64'Last or else Now < Started or else
           Now - Started >= Renderer_Startup_Budget_Ms;
         if In_Flight then
            Poll_Bootstrap (Released);
            In_Flight := not Released;
         end if;
         if Now >= Next_Tick then
            Next_Tick := Now + Bootstrap_Tick_Ms;
            if In_Flight then
               -- A whole tick without a release: Display still holds the
               -- frame, so nothing new is drawn into its storage. It is
               -- polled every turn; drawing resumes once it is released.
               if not Held_Reported then
                  Held_Reported := True;
                  debugPrint ("DESKTOP-BOOTSTRAP: frame" & Unsigned_64'Image (bootstrapFrames) &
                    " not released in" & Unsigned_64'Image (Unsigned_64'(Bootstrap_Tick_Ms)) &
                    " ms; waiting for Display" & LF);
               end if;
            else
               Desktop_Bootstrap_Logs.Gather (Desktop_Bootstrap_Logs.Call_Limit_Ms);
               Submit_Bootstrap (Submitted);
               In_Flight := Submitted;
            end if;
         end if;
         Ignore := CuBit.Waits.Sleep_For (Poll_Ms);
      end loop;
      Desktop_Breadcrumbs.Mark (Desktop_Startup_Progress.Current);
      if In_Flight then
         Await_Bootstrap (Bootstrap_Release_Limit_Ms, Released);
         In_Flight := not Released;
      end if;
      Storage_Ready := not In_Flight;
   end Wait_For_Renderer;

   procedure Start_Renderer (Allow_GPU : Boolean) is
      package Selection renames Compositor_Backend_Selection;
      Evidence : Selection.Readiness := (others => False);
      Diagnostic : Desktop_Renderer_Startup.Pipeline_Diagnostic := (others => <>);
      Accepted : Boolean;
      Started, Finished, Storage_Ready : Boolean := False;
      Abandoned : Boolean := False;
      use type Desktop_Breadcrumbs.Stage;
      use type Selection.Composition;
   begin
      -- No GPU owner exists before the worker runs. On an unconfirmed CPU
      -- bootstrap, select software without entering foreign initialization.
      if Allow_GPU then
         Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Init_Before);
         Desktop_Renderer_Worker.Start
           (Configuration => backBufferReady and then desktopLayout.Count = 1 and then
              primaryOutput = 0 and then presentations (0).Enabled,
            Policy => uiComposition,
            Width => Unsigned_64 (presentations (0).Geometry.Width),
            Height => Unsigned_64 (presentations (0).Geometry.Height),
            Epoch => BP.Writer (presentations (0).Pool).Epoch,
            Started => Started);
         if not Started then
            debugPrint ("desktop: renderer worker thread unavailable" & LF);
         else
            rendererStartedMs := nowMs;
            rendererWorkerActive := True;
            Wait_For_Renderer (Finished, Storage_Ready);
            rendererWorkerActive := False;
            debugPrint ("DESKTOP-BOOTSTRAP: renderer startup " &
              (if Finished then "finished" else "unfinished") & " after" &
              Unsigned_64'Image (nowMs - rendererStartedMs) & " ms; bootstrap frames" &
              Unsigned_64'Image (bootstrapFrames) & LF);
            if Finished then
               Desktop_Renderer_Worker.Take (Evidence, Diagnostic);
               Desktop_Renderer_Startup.Report (Evidence, Diagnostic);
               if Desktop_Startup_Progress.Current < Desktop_Breadcrumbs.Init_After then
                  Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Init_After);
               end if;
               if not Storage_Ready then
                  debugPrint ("DESKTOP-BOOTSTRAP: frame still held by Display; software selected" & LF);
                  Evidence := (others => False);
               end if;
            else
               -- Never touch the worker's state again: the GPU stack may still
               -- be running on it. Software, and no call into the Mesa glue.
               Abandoned := True;
               Desktop_GPU_Wake.Disable;
               debugPrint ("DESKTOP-VULKAN: renderer startup exceeded" &
                 Unsigned_64'Image (Unsigned_64'(Renderer_Startup_Budget_Ms)) &
                 " ms at step " & Desktop_Breadcrumbs.Name (Desktop_Startup_Progress.Current) &
                 "; worker abandoned" & LF);
            end if;
         end if;
      end if;
      if Diagnostic.Valid and then not Diagnostic_Pipeline_Valid then
         Diagnostic_Pipeline_Stage := Diagnostic.Stage;
         Diagnostic_Pipeline_Index := Diagnostic.Index;
         Diagnostic_Pipeline_Result := Diagnostic.Result;
         Diagnostic_Pipeline_Valid := True;
      end if;
      Desktop_Compositor.Configure_Renderer (Evidence, uiComposition, Accepted);
      if not Accepted then exitCompositor (1); end if;
      if Desktop_Compositor.Full_Output then
         debugPrint ("DESKTOP-VULKAN: startup=READY" & LF);
      elsif uiComposition = Selection.CPU_Composition and then
        Desktop_Renderer_Startup.GPU_Capable
      then
         --  The UI is composed on the CPU by policy (LAT-002, user 2026-11-14);
         --  an admitted, healthy GPU session stays open for 3D work.
         debugPrint ("DESKTOP-VULKAN: startup=SOFTWARE" & LF);
         if Allow_GPU and then Finished and then not (Evidence.Admitted and then Evidence.Device) then
            Desktop_Renderer_Startup.Stop;
         end if;
         softwareAnnounced := True;
         debugPrint ("desktop: software rendering (CPU composition policy; GPU session " &
           (if Abandoned then "startup did not finish in time"
            elsif not Allow_GPU then "not started; bootstrap unconfirmed"
            elsif Evidence.Admitted and then Evidence.Device then "kept for 3D surfaces"
            else "unavailable") & ")" & LF);
      else
         debugPrint ("DESKTOP-VULKAN: startup=SOFTWARE" & LF);
         if Allow_GPU and then Finished then Desktop_Renderer_Startup.Stop; end if;
         if Desktop_Renderer_Startup.GPU_Capable then
            softwareAnnounced := True;
            debugPrint ((if Abandoned then "desktop: software rendering (GPU startup did not finish in time)"
                         elsif Allow_GPU then "desktop: software rendering (GPU unavailable at startup)"
                         else "desktop: software rendering (GPU not started; bootstrap unconfirmed)") & LF);
         end if;
      end if;
      --  GPU-014: the output's path in devmgr's renderer report.
      Desktop_Renderer_Report.Post (Desktop_Renderer_Report.Output_Entry
        ((Full_Output => Desktop_Compositor.Full_Output,
          CPU_Policy => uiComposition = Selection.CPU_Composition,
          Abandoned => Abandoned, Allowed => Allow_GPU, Evidence => Evidence,
          VK_Result => (if Diagnostic_Pipeline_Valid then Desktop_Renderer_Report.GR.Detail_Value'Max
                          (-Desktop_Renderer_Report.GR.Maximum_Detail, Diagnostic_Pipeline_Result)
                        else 0)),
         0, Desktop_Renderer_Report.GR.Milliseconds (nowMs)));
   end Start_Renderer;

   ret      : Unsigned_64;
   from     : Process_ID;
   msg      : Message;
   found    : Boolean;
   running  : Boolean := True;
   displayInfoOk : Boolean := False;
begin
   CuBit.Handles.IPC.Accept_Handles (4);
   --  ABI-002: Desktop's debug text (every debugPrint, this program's
   --  and the runtime's) goes into its logstore ring from here on, never
   --  to the kernel console; Desktop_Logs' records share that ring.
   CuBit.Console_Route.Route_To (Startup.Logstore);
   debugPrint ("desktop: starting" & LF);
   --  Timing builds: which calls each loop phase makes (DESKTOP-CALL-SITES).
   CuBit.Call_Census.Enabled := Desktop_Timing_Policy.Enabled;
   declare
      Allocated : Boolean;
   begin
      resizeSurfaceTables (INITIAL_SURFACES, Allocated);
      if not Allocated then
         debugPrint ("desktop: no memory for the surface table" & LF);
         return;
      end if;
   end;
   --  Windows' surface rings (IPC-004). Without them a toolkit window
   --  cannot open (the synchronous calls stay for the other clients).
   declare
      Ready : Boolean;
   begin
      Rings.Configure (Ready);
      if not Ready then
         debugPrint ("desktop: no memory for surface rings: windows cannot open" & LF);
      end if;
   end;
   --  The display timing page, offered for renderers that ask for it;
   --  before registering, so a launch waiting for Desktop to register
   --  finds it offered (procmgr's Publication_Owner_Role).
   Desktop_Display_Timing.Offer;
   --  Announce the session before anything slow (configuration, wallpaper
   --  reads): a framebuffer shell started next to the desktop checks this
   --  and leaves the display to it (shell setupDisplayPresent).
   ret := registerDriver (DRIVER_DESKTOP, Startup.Registration);
   if ret = Unsigned_64'Last then
      debugPrint ("desktop: register failed" & LF);
   end if;
   Desktop_Wallpaper_Assets.Load_Catalog;
   Read_Appearance;
   Desktop_Wallpaper_Assets.Prepare (appearance);
   Desktop_Icon_Assets.Load;
   Load_Launch_Menu;
   Load_Key_Repeat;
   Load_Input_Settings;
   Load_GPU_Power;
   Load_Composition;
   --  GPU-014: composing on the CPU by policy is known now, before any
   --  frame: the report has Desktop's path even if Desktop dies early.
   if Desktop_Renderer_Report.Composes_On_CPU (uiComposition) then
      Desktop_Renderer_Report.Post (Desktop_Renderer_Report.Output_Entry
        ((CPU_Policy => True, others => <>), 0, Desktop_Renderer_Report.GR.Milliseconds (nowMs)));
   end if;
   Load_Display_Scale;
   Load_Display_Modeset;
   Desktop_Launch_Refresh.Initialize;
   Desktop_Snapshots.Initialize
     (Startup.Snapshots_Observer, Startup.Snapshots_Control, Startup.Secrets);

   --  Real-time compositor & input-path urgency (SCHED-001): admitting Desktop
   --  in LATENCY_REALTIME keeps input drains, hardware-cursor moves, and CPU
   --  frame composition in Band 0 ahead of CPU-bound apps (up to 2.5 ms every
   --  10 ms, safely demoting to NORMAL_BAND if a large repaint exceeds budget)
   --  while still lending Band-1 urgent turns to apps and services it wakes.
   if Startup.Urgency.Present then
      ret := CuBit.Handles.Devices.Reserve_Realtime
        (Period_Us => Urgency_Period_Us, Budget_Us => Urgency_Budget_Us,
         Flags     => 0, Authority => Startup.Urgency.Value);
      debugPrint ((if ret = Unsigned_64'Last
                   then "desktop: urgency refused (input wakes are ordinary)"
                   else "desktop: urgency reserved for the input path (realtime 2000/10000 us + 500 us cursor)") & LF);
   else
      debugPrint ("desktop: no urgency grant (input wakes are ordinary)" & LF);
   end if;

   --  Validate the initial output before acquiring presentation buffers and
   --  starting the desktop session. Applications launch through Apps.
   queryDisplayInfo (displayInfoOk);
   if not displayInfoOk or else fbWidth not in 1 .. Natural (DP.Pixel_Extent'Last) or else
     fbHeight not in 1 .. Natural (DP.Pixel_Extent'Last)
   then
      debugPrint ("desktop: display setup failed" & LF);
      ret := syscall (SYSCALL_EXIT, 1);
      return;
   end if;
   debugPrint ("desktop: display info ready" & LF);

   declare
      activeOk : Boolean;
   begin
      activateInternalSession (activeOk);
      if activeOk then
         debugPrint ("desktop: internal shell active" & LF);
      else
         debugPrint ("desktop: waiting for shell client" & LF);
      end if;
      answerDeferredCreates;
   end;

   Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Entered);
   declare Bootstrap_Ready : Boolean; begin
      --  The one frame shown before renderer startup carries the log
      --  records gathered so far and names the step that follows, so a
      --  stall there is photographed with its likely cause.
      Desktop_Bootstrap_Logs.Gather_Before_Bootstrap;
      if Desktop_Renderer_Startup.GPU_Capable then
         bootstrapStage := Stage_Renderer'Access;
         bootstrapWaiting := Waiting_GPU'Access;
      end if;
      Present_Bootstrap (Bootstrap_Ready);
      if not Bootstrap_Ready then
         debugPrint ("DESKTOP-BOOTSTRAP: unconfirmed; software event loop selected" & LF);
         -- Preserve Transfer/Pool ownership exactly. Normal bounded dispatch
         -- can handle input and later authenticated completion; the output
         -- pump still refuses writes to Display-owned storage. Never treat
         -- timeout as retirement, or initialize a GPU over uncertain storage.
         Bootstrap_CPU := False;
      end if;
      Start_Renderer (Allow_GPU => Bootstrap_Ready);
   end;
   Desktop_Breadcrumbs.Mark (Desktop_Breadcrumbs.Selected);
   ensureSpawnGrant;
   Desktop_Procmgr_Worker.Start
     (CuBit.Handles.Startup.Process_Named (CuBit.Startup_Tables.Self_Process_Text),
      Startup.Process_Observer);
   if Desktop_Procmgr_Worker.Ready then
      CuBit.Handles.Control.Defer_Launch_Notices (True);
      Desktop_Procmgr_Worker.Request_List;
      Desktop_Procmgr_Worker.Request_Exit_Notice;
   end if;

   while running or else not shutdownRequested or else outputDrainRequested or else sourceRetirementPending loop
      declare
         eventMsg   : Message;
         eventPublisher : Process_ID := No_Process;
         eventFound : Boolean := False;
         --  The input source rings delivered reports this turn.
         inputDelivered : Boolean := False;
         activity : Activity_Result;
         inputBatch : DB.Input_Batch := DB.New_Input;
         procedure Drain_Events is
            Seen : CuBit.Readiness.Count;
         begin
            DB.Begin_Input_Phase (inputBatch, dispatchNow);
            while CuBit.Readiness.Pending (deskReady, CuBit.Readiness.Events) and then
              running and then DB.Can_Input (inputBatch, dispatchNow)
            loop
               Seen := CuBit.Readiness.Produced (CuBit.Readiness.Events);
               eventFound := Poll_Event (eventMsg, eventPublisher);
               if not eventFound then
                  CuBit.Readiness.Caught_Up (deskReady, CuBit.Readiness.Events, Seen);
                  exit;
               end if;
               --  Every event is counted before it can be taken (IPC-010):
               --  a drain that took every counted event stops without an
               --  empty poll.
               CuBit.Readiness.Took (deskReady, CuBit.Readiness.Events);
               DB.Charge_Input (inputBatch);
               if Desktop_Timing_Policy.Enabled and then CR.Busy (launchRequest) and then
                 not launchInputAnnounced
               then
                  launchInputAnnounced := True;
                  debugPrint ("desktop: input during launch token=" & Decimal (CR.Token (launchRequest)) & LF);
               end if;
               if Presentation_Test_Policy.Enabled and then
                 CP.Current (presentations (primaryOutput).Transfer) = CP.In_Flight
               then
                  -- Test-only: the first event may precede the reader's hold.
                  -- Record each bounded dispatch so later progress is visible.
                  debugPrint ("desktop: input during frame" &
                    CP.Token (presentations (primaryOutput).Transfer)'Image & LF);
               end if;
               --  A surface ring's wake or end is not input.
               if not ringNotice (eventMsg, eventPublisher) then
                  declare Started : constant Unsigned_64 := timingNow;
                  begin
                     if pendingInputUs = Compositor_Elapsed.Unavailable then
                        pendingInputUs := dispatchNow;
                     end if;
                     handleEvent (eventMsg, eventPublisher, running);
                     noteTiming (Input_Dispatch, Started);
                  end;
               end if;
            end loop;
         end Drain_Events;
         requestsTaken : Boolean := False;
         procedure Drain_Requests is
            Batch : DB.Request_Batch := DB.New_Requests (dispatchNow);
            Seen : CuBit.Readiness.Count;
         begin
            found := False;
            while CuBit.Readiness.Pending (deskReady, CuBit.Readiness.Requests) and then
              running and then DB.Can_Request (Batch, dispatchNow, framePending)
            loop
               Seen := CuBit.Readiness.Produced (CuBit.Readiness.Requests);
               Poll_Service_Request (from, msg, found);
               if not found then
                  CuBit.Readiness.Caught_Up (deskReady, CuBit.Readiness.Requests, Seen);
                  exit;
               end if;
               CuBit.Readiness.Took (deskReady, CuBit.Readiness.Requests);
               declare Started : constant Unsigned_64 := timingNow;
               begin
                  if Diagnostic_Requests < Unsigned_64'Last then Diagnostic_Requests := Diagnostic_Requests + 1; end if;
                  handleRequest (from, msg);
                  noteTiming (Request_Dispatch, Started);
               end;
               requestsTaken := True;
               DB.Charge_Request (Batch);
            end loop;
         end Drain_Requests;
      begin
         if Diagnostic_Loops < Unsigned_64'Last then Diagnostic_Loops := Diagnostic_Loops + 1; end if;
         turnStartedUs := dispatchNow;
         turnWork := (statsEvents, statsRequests, statsPresentOps);
         phaseMark (Phase_Wait);
         --  The input source rings first, oldest acquisition first: what
         --  woke Desktop is usually a keypress, and taking it costs no call,
         --  so nothing else in the turn goes ahead of it.
         declare
            Delivered : Natural;
         begin
            deferPointerPlane := True;
            Inputs.Drain (Delivered);
            flushPointerPlane;
            inputDelivered := Delivered > 0;
            if not inputRunning then
               running := False;
            end if;
         end;
         if CuBit.Messages.Take_Wake_Badge
           (CuBit.Handles.Notifications.Self_Root_Badge)
         then
            null;
         end if;
         if CuBit.Messages.Take_Wake_Badge
           (CuBit.Handles.Notifications.Notice_Root_Badge)
           and then Desktop_Procmgr_Worker.Ready
         then
            Desktop_Procmgr_Worker.Request_Exit_Notice;
         end if;
         if Desktop_Procmgr_Worker.Exit_Notice_Ready then
            declare
               Exit_Found : Boolean;
               Exit_Msg   : Message;
            begin
               Desktop_Procmgr_Worker.Take_Exit_Notice (Exit_Found, Exit_Msg);
               if Exit_Found then
                  handleEvent (Exit_Msg, No_Process, running);
               end if;
            end;
         end if;
         if Desktop_Procmgr_Worker.Launch_Ready then
            declare
               Done_Token : Unsigned_64;
               Done_OK    : Boolean;
               Done_Reply : Message;
            begin
               Desktop_Procmgr_Worker.Take_Launch (Done_Token, Done_OK, Done_Reply);
               collectLaunch (Done_Token, Done_OK, Done_Reply);
            end;
         end if;
         if Desktop_Procmgr_Worker.List_Ready and then ensureProcessListBuffer then
            declare
               Listed_Count : Unsigned_64;
               dead : Rect := (others => 0);
            begin
               Desktop_Procmgr_Worker.Take_List (psBufAddr, PS_BUF_SIZE, Listed_Count);
               cachedPsCount := Listed_Count;
               reapDeadClientSurfacesWithList (Listed_Count, dead);
               if not isEmpty (dead) then
                  scheduleRedrawRect (dead);
               end if;
            end;
         end if;
         phaseMark (Phase_Events);
         collectPresentations;
         Desktop_Latency_Report.Tick (latencyLedger, latencyStats, CuBit.Monotonic.Microseconds);
         --  LAT-002's samples to the series store (MET-002): copies into
         --  the outlet ring, no system call.
         DM.Publish_Latency (latencyLedger);
         phaseMark (Phase_Collect);
         if outputChangeNoticed and then not outputDrainRequested and then
           not outputReopenPending and then not shutdownRequested
         then
            handleOutputChange;
         end if;
         armOutputWatch;
         if Desktop_Launch_Refresh.Can_Take (launchMenuOpen) then
            declare
               Fresh : Desktop_Launch.Menu;
               Updated : Boolean;
               Previous : constant Desktop_Launch.Menu := launchMenu;
               Old_Pids : constant Launch_PID_Array := launchPids;
            begin
               Desktop_Launch_Refresh.Take (launchMenuOpen, Fresh, Updated);
               if Updated then
                  launchPids := [others => No_Process];
                  for I in 1 .. Fresh.Count loop
                     for J in 1 .. Previous.Count loop
                        if Desktop_Launch.Program_Of (Fresh.Entries (I)) =
                          Desktop_Launch.Program_Of (Previous.Entries (J))
                        then launchPids (I) := Old_Pids (J); exit;
                        end if;
                     end loop;
                  end loop;
                  launchMenu := Fresh;
                  LM.Reset (launchMenuState);
               end if;
            end;
         end if;
         deferPointerPlane := True;
         Drain_Events;
         flushPointerPlane;
         --  A window's surface ring ended: perhaps its owner did. Look now,
         --  not at the next frame (which may not come).
         if clientEndNoticed or else
           (ringlessReapDueMs /= 0 and then nowMs >= ringlessReapDueMs)
         then
            declare
               dead : Rect := (others => 0);
            begin
               clientEndNoticed := True;
               reapDeadClientSurfaces (dead);
               if not isEmpty (dead) then
                  scheduleRedrawRect (dead);
               end if;
            end;
         end if;
         --  Periodic dead-client check while any client-owned surface exists.
         if (for some S of store.Surfaces =>
               S.used and then S.owner /= No_Process)
         then
            if ringlessReapDueMs = 0 or else nowMs >= ringlessReapDueMs then
               ringlessReapDueMs := nowMs + Ringless_Reap_Interval_Ms;
            end if;
         else
            ringlessReapDueMs := 0;
         end if;
         --  Input just answered to a sleeping window wakes it now, before
         --  this turn's drawing.
         Rings.Wake;
         phaseMark (Phase_Events);
         checkLaunchDeadline;
         Desktop_Launch_Refresh.Pump (requestSequence);
         pumpDescribe;

         -- Count and elapsed-time admission both yield a paint opportunity
         -- under a busy request stream. A handler already running can overrun
         -- its allowance; that execution cost is outside the admission proof.
         Drain_Requests;
         phaseMark (Phase_Requests);

         --  A reply can hand execution to an app that publishes input before
         --  we resume. Dispatch those arrivals before painting, not one full
         --  repaint later. Both drains share a finite budget: input floods
         --  must still permit requests and rendering to make progress.
         --  Nothing replied and the input queue was emptied: no second look
         --  (an empty poll is still a system call).
         if requestsTaken or else eventFound then
            deferPointerPlane := True;
            Drain_Events;
            flushPointerPlane;
         end if;
         --  The windows' rings: presents, publications, retirements, input.
         --  An answer written while serving them (input already queued for
         --  a window that just asked, a buffer already retired) wakes its
         --  sleeping window now, before this turn's drawing: waiting for the
         --  end of the turn put the frame's composition (milliseconds) between
         --  a key's delivery and the window hearing it. Answers written later
         --  (presents, at Frame_Drawn) wake at the end of the turn.
         declare
            Served : Boolean;
         begin
            Rings.Serve (Served);
            if Served then
               Rings.Wake;
            end if;
         end;
         phaseMark (Phase_Rings);
         --  Auto-repeat only once input is drained (a queued release wins).
         if running and then not eventFound and then not inputDelivered then
            pumpKeyRepeat (running);
         end if;
         if not running and then not shutdownRequested then
            shutdownRequested := True;
            outputReopenPending := False;
            for S of store.Surfaces loop
               if S.used then releaseSurfaceBuffer (S); end if;
            end loop;
            releaseDisplayBuffer;
         end if;
         pumpOutputRetirements;
         if outputReopenPending and then not outputDrainRequested and then not shutdownRequested then
            declare Ready : Boolean;
            begin
               if modeChangePending then
                  applyWantedModes;
               end if;
               setupDisplayBuffer (Ready, False);
               outputReopenPending := not Ready;
               if Ready then scheduleRedraw; end if;
            end;
         end if;
         refreshStatus;
         phaseMark (Phase_Status);
         pumpModeTrial;
         if settingsOpen and then settingsView.Snap_Try_Active then
            declare
               Snap_Ticked : Boolean := False;
            begin
               Desktop_Snapshots.Tick_Try_Countdown (settingsView, nowMs, Snap_Ticked);
               if Snap_Ticked then
                  damageSettings;
               end if;
            end;
         end if;
         if framePending then refreshPublicationConfigurations; end if;
         if not outputDrainRequested and then directOutput and then RP.Preparation_Required
           (presentations (primaryOutput).Repaint,
            BP.Writer (presentations (primaryOutput).Pool).Buffer,
            Work_Pending => framePending or cursorPresentPending,
            Full_Repaint => framePending and then frameDamage.x = 0 and then
              frameDamage.y = 0 and then frameDamage.w = fbWidth and then
              frameDamage.h = fbHeight)
         then
            -- Input and requests have settled the latest scene. Repair only
            -- when about to paint, never speculatively after presentation.
            repairDirectWriter;
         end if;
         flushFrame;
         flushCursorPresent;
         pumpPresentation;
         phaseMark (Phase_Frame);
         --  Drawn: the windows' presented pixels have been read.
         if not framePending then
            Rings.Frame_Drawn;
         end if;
         pumpSourceRetirements;
         Rings.Pump_Retirements;
         Rings.Wake;
         phaseMark (Phase_Retire);
         recordTransferWork;
         expireInputWaiters;
         loadSuperKeys;
         tickTip (nowMs);
         noteSuperReveal (nowMs);
         tickCard (nowMs);
         --  Secrets are wiped at their deadline, not only on the next paste.
         if Desktop_Clipboard.Next_Deadline (Unsigned_64'Last) /= Unsigned_64'Last
           and then Desktop_Clipboard.Expire (nowMs) and then clipboardMenuOpen
         then
            reloadClipboardMenu;
            scheduleRedrawRect (inflateRect (clipboardMenuRect, 4));
         end if;
         --  Expire Agent Zone TTLs and ambient cross-domain paste flashes even
         --  when the desktop is idle, and refresh Greeter HWKey presence.
         declare
            agentExpRedraw : Boolean := False;
            flashCleared   : Boolean := False;
            wasHWKey       : constant Boolean := Desktop_Trust_Domains.HWKey_Detected;
            curMonotonic   : constant Desktop_Trust_Domains.Monotonic_Ms := nowMonotonic;
         begin
            Desktop_Agent_Consent.Check_Expiry (curMonotonic, agentExpRedraw);
            if agentExpRedraw then
               scheduleRedrawRect (taskbarRect);
            end if;
            Desktop_Trust_Domains.Clear_Expired_Flash (curMonotonic, flashCleared);
            if flashCleared then
               scheduleRedrawRect (taskbarRect);
            end if;
            if Desktop_Trust_Domains.Is_Locked then
               declare
                  wasSec  : constant Natural := Desktop_Trust_Domains.OS_Verify_Seconds_Left;
                  wasCode : constant String := Desktop_Trust_Domains.OS_Verify_Code_Text;
               begin
                  Desktop_Trust_Domains.Refresh (curMonotonic);
                  Desktop_Trust_Domains.Refresh_OS_Verify (curMonotonic);
                  if Desktop_Trust_Domains.HWKey_Detected /= wasHWKey then
                     resetGreeterState;
                     scheduleRedrawRect (primaryBounds);
                  elsif Desktop_Trust_Domains.OS_Verify_Seconds_Left /= wasSec
                    or else Desktop_Trust_Domains.OS_Verify_Code_Text /= wasCode
                  then
                     scheduleRedrawRect (inflateRect (greeterCardRect, 4));
                  end if;
               end;
            elsif osSealPairOpen then
               declare
                  wasSec  : constant Natural := Desktop_Trust_Domains.Pending_OS_Seal_Seconds_Left;
                  wasCode : constant String := Desktop_Trust_Domains.Pending_OS_Seal_Code_Text;
               begin
                  Desktop_Trust_Domains.Refresh_Pending_OS_Seal (curMonotonic);
                  if Desktop_Trust_Domains.Pending_OS_Seal_Seconds_Left /= wasSec
                    or else Desktop_Trust_Domains.Pending_OS_Seal_Code_Text /= wasCode
                  then
                     scheduleRedrawRect (inflateRect (osSealPairCardRect, 4));
                  end if;
               end;
            elsif Desktop_Agent_Consent.Prompt_Visible then
               declare
                  wasSec  : constant Natural := Desktop_Trust_Domains.OS_Verify_Seconds_Left;
                  wasCode : constant String := Desktop_Trust_Domains.OS_Verify_Code_Text;
               begin
                  Desktop_Trust_Domains.Refresh_OS_Verify (curMonotonic);
                  if Desktop_Trust_Domains.OS_Verify_Seconds_Left /= wasSec
                    or else Desktop_Trust_Domains.OS_Verify_Code_Text /= wasCode
                  then
                     scheduleRedrawRect (inflateRect (agentConsentCardRect, 4));
                  end if;
               end;
            end if;
         end;
         --  Input, requests and presentation are done for this turn;
         --  housekeeping (the period boundary, then report text) comes
         --  last, and only while nothing is pending. A turn that did work is
         --  one Loop_Turn sample, housekeeping included.
         if not framePending and then not cursorPresentPending then
            --  Nothing left to show: input that changed no pixels is not
            --  carried into a later, unrelated frame's latency.
            pendingInputUs := Compositor_Elapsed.Unavailable;
         end if;
         if Desktop_Timing_Policy.Enabled then
            declare
               Before : constant Unsigned_64 := threadCalls;
            begin
               maybePrintStats;
               runHousekeeping;
               phaseMark (Phase_Report);
               reportCalls := reportCalls + (threadCalls - Before);
            end;
         else
            maybePrintStats;
            runHousekeeping;
         end if;
         checkFullRepaint;
         if DM.Enabled and then not DM.Disabled and then
           turnWork /= (statsEvents, statsRequests, statsPresentOps)
         then
            DM.Record_Stage (Compositor_Stage_Metrics.Loop_Turn, turnStartedUs, dispatchNow);
         end if;

         if not eventFound and then not found and then
           (running or else outputDrainRequested or else sourceRetirementPending) then
            if reportStep /= Report_Done then
               --  Housekeeping yielded to work or ran out of its slice:
               --  take the next turn without sleeping.
               null;
            elsif not framePending and then not cursorPresentPending and then
              nextInputDeadline = 0 and then statusDueMs = 0 and then ringlessReapDueMs = 0 and then
              not CR.Busy (launchRequest) and then
              Desktop_Clipboard.Next_Deadline (Unsigned_64'Last) = Unsigned_64'Last and then
              Unsigned_64 (Desktop_Agent_Consent.Next_Expiry_Ms) = Unsigned_64'Last and then
              Unsigned_64 (Desktop_Trust_Domains.Flash_Deadline) = 0 and then
              not Desktop_Trust_Domains.Is_Locked and then
              not osSealPairOpen and then
              not Desktop_Agent_Consent.Prompt_Visible and then
              DN.Toast_Due (notifications) = DN.Never and then
              not Desktop_Capture.Marked and then
              TTP.Next_Deadline (tipState) = TTP.NEVER and then
              MR.Next_Deadline (superReveal, nowMs) = MR.NEVER and then
              modeTrial.Current = Desktop_Mode_Trial.Idle and then
              not KR.Armed (keyRepeat) and then
              not renderingPending and then
              not sourceRetirementPending and then not outputDrainRequested and then not outputReopenPending
            then
               --  Input, requests and frame completions all wake the same
               --  non-consuming wait; typed dispatch remains above.
               --  Every ring armed first: a request that arrived meanwhile
               --  is served before sleeping.
               --  The readiness page shows unconsumed work: no wait (and
               --  no ring armed, so no producer rings a Desktop awake).
               if not CuBit.Readiness.Any_Pending (deskReady) and then
                 not Desktop_Procmgr_Worker.List_Ready and then
                 not Desktop_Procmgr_Worker.Describe_Ready and then
                 not Desktop_Procmgr_Worker.Launch_Ready and then
                 not Desktop_Procmgr_Worker.Exit_Notice_Ready and then
                 Rings.Quiet and then Inputs.Quiet and then Desktop_Frame_Ring.Quiet
               then
                  activity := waitForActivity (Unsigned_64'Last, running);
                  if activity = Unavailable then running := False; end if;
               end if;
               Inputs.Disarm;
               Desktop_Frame_Ring.Disarm;
            else
               declare
                  now : constant Unsigned_64 := nowMs;
                  nextDueMs : Unsigned_64 := nextInputDeadline;
                  mayWait : Boolean := now /= Unsigned_64'Last;
                  gpuWaitMode : Desktop_GPU_Wake.Wait_Mode;
                  use type Desktop_GPU_Wake.Wait_Mode;
               begin
                  if statusDueMs /= 0 and then
                    (nextDueMs = 0 or else statusDueMs < nextDueMs)
                  then nextDueMs := statusDueMs; end if;
                  if ringlessReapDueMs /= 0 and then
                    (nextDueMs = 0 or else ringlessReapDueMs < nextDueMs)
                  then nextDueMs := ringlessReapDueMs; end if;
                  --  A launch's answer is waited for only so long.
                  if CR.Busy (launchRequest) and then
                    (nextDueMs = 0 or else Desktop_Launch_Request.Due (launchSubmittedMs) < nextDueMs)
                  then nextDueMs := Desktop_Launch_Request.Due (launchSubmittedMs); end if;
                  --  The memory bar, the open panel's scan refresh and a
                  --  join's address wait (refreshNetwork).
                  if trayDueMs /= 0 and then
                    (nextDueMs = 0 or else trayDueMs < nextDueMs)
                  then nextDueMs := trayDueMs; end if;
                  declare
                     secretDue : constant Unsigned_64 :=
                       Desktop_Clipboard.Next_Deadline (Unsigned_64'Last);
                     agentDue : constant Unsigned_64 :=
                       Unsigned_64 (Desktop_Agent_Consent.Next_Expiry_Ms);
                     flashDue : constant Unsigned_64 :=
                       Unsigned_64 (Desktop_Trust_Domains.Flash_Deadline);
                  begin
                     if secretDue /= Unsigned_64'Last and then
                       (nextDueMs = 0 or else secretDue < nextDueMs)
                     then nextDueMs := secretDue; end if;
                     if agentDue /= Unsigned_64'Last and then
                       (nextDueMs = 0 or else agentDue < nextDueMs)
                     then nextDueMs := agentDue; end if;
                     if flashDue /= 0 and then
                       (nextDueMs = 0 or else flashDue < nextDueMs)
                     then nextDueMs := flashDue; end if;
                     if (Desktop_Trust_Domains.Is_Locked
                         or else osSealPairOpen
                         or else Desktop_Agent_Consent.Prompt_Visible)
                       and then now < Unsigned_64'Last - 1_000
                     then
                        if nextDueMs = 0 or else now + 1_000 < nextDueMs then
                           nextDueMs := now + 1_000;
                        end if;
                     end if;
                  end;
                  --  The toast's end (Desktop_Notifications; refreshStatus).
                  if DN.Toast_Due (notifications) /= DN.Never and then
                    (nextDueMs = 0 or else DN.Toast_Due (notifications) < nextDueMs)
                  then nextDueMs := DN.Toast_Due (notifications); end if;
                  --  The "screen captured" mark's end (Desktop_Capture).
                  if Desktop_Capture.Marked and then
                    (nextDueMs = 0 or else Desktop_Capture.Mark_End < nextDueMs)
                  then nextDueMs := Desktop_Capture.Mark_End; end if;
                  --  A tooltip's delay (Client_Tooltip_Policy; GETTIME ms).
                  if TTP.Next_Deadline (tipState) /= TTP.NEVER and then
                    (nextDueMs = 0 or else TTP.Next_Deadline (tipState) < nextDueMs)
                  then nextDueMs := TTP.Next_Deadline (tipState); end if;
                  --  Holding Super: when its hints show (Modifier_Reveal).
                  if MR.Next_Deadline (superReveal, nowMs) /= MR.NEVER and then
                    (nextDueMs = 0 or else MR.Next_Deadline (superReveal, nowMs) < nextDueMs)
                  then nextDueMs := MR.Next_Deadline (superReveal, nowMs); end if;
                  --  The hover card's next thumbnail band or newer frame.
                  if cardDueMs /= 0 and then
                    (nextDueMs = 0 or else cardDueMs < nextDueMs)
                  then nextDueMs := cardDueMs; end if;
                  --  "Keep this display mode?": its countdown and deadline.
                  if modeTrial.Current = Desktop_Mode_Trial.Asking then
                     declare
                        trialDue : constant Unsigned_64 := Unsigned_64
                          (Desktop_Mode_Trial.Next_Due (modeTrial, Desktop_Mode_Trial.Time_Of (now)));
                     begin
                        if nextDueMs = 0 or else trialDue < nextDueMs then nextDueMs := trialDue; end if;
                     end;
                  end if;
                  --  The next auto-repeat (Key_Repeat; same clock as GETTIME).
                  if KR.Armed (keyRepeat) and then
                    (nextDueMs = 0 or else KR.Next_Due (keyRepeat) < nextDueMs)
                  then nextDueMs := KR.Next_Due (keyRepeat); end if;
                  -- GPU work in flight: sleep on its completion event when the
                  -- glue can arm one (Desktop_GPU_Wake), else the 1 ms timer.
                  -- CPU-composed frames have no GPU work to wait for.
                  Desktop_GPU_Wake.Prepare_Wait
                    (renderingPending and then Desktop_Compositor.Full_Output, requestSequence, now, gpuWaitMode);
                  if gpuWaitMode = Desktop_GPU_Wake.Look_Again then
                     mayWait := False;
                  elsif renderingPending or else sourceRetirementPending or else outputDrainRequested or else outputReopenPending then
                     -- Bounded fallback: the event's (a lost answer), or the
                     -- timer until renderer completion has an event. Input
                     -- can wake this wait immediately.
                     declare
                        Step : constant Unsigned_64 :=
                          (if gpuWaitMode = Desktop_GPU_Wake.Event and then not sourceRetirementPending
                             and then not outputDrainRequested and then not outputReopenPending
                           then Desktop_GPU_Wake.Event_Fallback_Ms else Desktop_GPU_Wake.Timer_Ms);
                     begin
                        if now < Unsigned_64'Last - Step then
                           if nextDueMs = 0 or else now + Step < nextDueMs then nextDueMs := now + Step; end if;
                        else mayWait := False;
                        end if;
                     end;
                  end if;
                  if not outputDrainRequested and then not outputReopenPending and then
                    (framePending or else cursorPresentPending) then
                     mayWait := False;
                  end if;

                  --  Nothing to do: warm a few glyphs instead, then look again.
                  if mayWait and then glyphsWarming and then
                    not CuBit.Readiness.Any_Pending (deskReady) and then
                    not Inputs.Waiting and then not Rings.Waiting
                  then
                     warmGlyphs;
                     mayWait := False;
                  end if;
                  if mayWait and then nextDueMs /= 0 and then
                    not CuBit.Readiness.Any_Pending (deskReady) and then
                    not Desktop_Procmgr_Worker.List_Ready and then
                    not Desktop_Procmgr_Worker.Describe_Ready and then
                    not Desktop_Procmgr_Worker.Launch_Ready and then
                    not Desktop_Procmgr_Worker.Exit_Notice_Ready and then
                    Rings.Quiet and then Inputs.Quiet and then Desktop_Frame_Ring.Quiet
                  then
                     activity := waitForActivity (nextDueMs, running);
                     Inputs.Disarm;
                     Desktop_Frame_Ring.Disarm;
                     if activity = Unavailable then running := False; end if;
                     if renderingPending and then Desktop_Compositor.Full_Output then
                        Desktop_GPU_Wake.Woke (gpuWaitMode, now, nowMs);
                     end if;
                  end if;
               end;
            end if;
         end if;
      end;
   end loop;

   if fbBpp = 32 then
      declare
         cleared : constant Message :=
            callDisplay (OP_DISPLAY_CLEAR, Unsigned_64 (C_BG), 0, 0, 0);
      begin
         if cleared.words (0) /= 0 then
            null;
         end if;
      end;
   end if;

   Desktop_Pointer_Plane.Stop;
   Desktop_Procmgr_Worker.Stop;
   Desktop_Logs.Write ("desktop: stopped; display released, exiting 0" & LF);
   Desktop_Log_IO.Flush;
   if syscall (SYSCALL_EXIT, 0) = Unsigned_64'Last then
      null;
   end if;
end main;
