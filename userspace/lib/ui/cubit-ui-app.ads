------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Minimal desktop-surface harness for native CuBit UI applications
------------------------------------------------------------------------------
with System;
with CuBit.Desktop_Protocol;
with CuBit.Memory_Loans;
with Client_Frame_Pair;
with Client_Input_Provenance;
with Client_Surface_Ring;
with Compositor_Surface_Wire;

with CuBit.UI.Input;
with CuBit.UI.Controls;
with CuBit.UI.State;

package CuBit.UI.App is
   --  The event encoding lives in the pure CuBit.UI.Input; these names are
   --  kept for existing applications.
   INPUT_NONE          : Unsigned_64 renames CuBit.UI.Input.INPUT_NONE;
   INPUT_KEY_DOWN      : Unsigned_64 renames CuBit.UI.Input.INPUT_KEY_DOWN;
   INPUT_KEY_UP        : Unsigned_64 renames CuBit.UI.Input.INPUT_KEY_UP;
   INPUT_POINTER_MOVE  : Unsigned_64 renames CuBit.UI.Input.INPUT_POINTER_MOVE;
   INPUT_POINTER_DOWN  : Unsigned_64 renames CuBit.UI.Input.INPUT_POINTER_DOWN;
   INPUT_POINTER_UP    : Unsigned_64 renames CuBit.UI.Input.INPUT_POINTER_UP;
   INPUT_TEXT          : Unsigned_64 renames CuBit.UI.Input.INPUT_TEXT;
   INPUT_POINTER_WHEEL : Unsigned_64 renames CuBit.UI.Input.INPUT_POINTER_WHEEL;
   INPUT_CONFIGURE     : Unsigned_64 renames CuBit.UI.Input.INPUT_CONFIGURE;
   INPUT_RESYNC        : Unsigned_64 renames CuBit.UI.Input.INPUT_RESYNC;

   WINDOW_FLAG_DECORATED   : constant Unsigned_64 := 1;
   WINDOW_FLAG_RESIZABLE   : constant Unsigned_64 := 2;
   WINDOW_FLAG_MINIMIZABLE : constant Unsigned_64 := 4;
   WINDOW_FLAG_MAXIMIZABLE : constant Unsigned_64 := 8;
   WINDOW_FLAG_CLOSEABLE   : constant Unsigned_64 := 16;
   WINDOW_FLAG_FIXED_SIZE  : constant Unsigned_64 := 128;

   subtype Input_Event is CuBit.UI.Input.Input_Event;

   --  Normal controls repaint only when their visual state can change.
   --  Canvases and similar position-sensitive surfaces can explicitly opt in
   --  to receiving a repaint for every pointer-motion event.
   type Pointer_Repaint_Policy is
     (Repaint_Changed_Controls, Repaint_Every_Motion);

   type Pointer_Interaction is private;

   type Window is limited private;

   -- A removed surface stops input/painting, but retains frame retirement state.
   function Input_Stopped (win : Window) return Boolean;

   -- Protected frames are enabled per client during migration. Raw-renderer
   -- callers retain the existing attachment path until their density handling
   -- is adapted. Run manages acquisition, repair and publication automatically.
   -- Every window opens its surface ring (Compositor_Surface_Ring, IPC-004):
   -- after Open, presenting, publishing, retirement and input go through
   -- shared memory, with a system call only to wake a side that sleeps.
   -- Initial client dimensions and optional smaller resize minima are separate.
   -- A zero minimum preserves the initial-size minimum of existing callers.
   -- Explicit minima must not exceed initial dimensions; fixed-size windows
   -- retain initial dimensions regardless of smaller requested minima.
   -- There is no maximum: a resizable window grows to whatever Desktop
   -- offers (frame buffers grow with it); a fixed-size one keeps its size.
   --  Timing diagnostics a program may turn on (the ui-latency probe):
   --  how Run's last sleep ended and when its last frame was published.
   --  Off, nothing is recorded.
   type Wake_Cause is
     (Not_Slept,      --  no sleep since the last look
      Answer_Waiting, --  Arm found an answer already there: no sleep
      Notice,         --  a kernel notice (a ring's doorbell) woke it
      Work,           --  a message or completion woke it
      Deadline,       --  its deadline passed
      Unavailable);   --  the wait failed
   type Wake_Record is record
      Cause       : Wake_Cause := Not_Slept;
      Slept_Us    : Interfaces.Unsigned_64 := 0;   --  CuBit.Monotonic
      Woke_Us     : Interfaces.Unsigned_64 := 0;
      Deadline_Ms : Interfaces.Unsigned_64 := 0;   --  0: none (forever)
   end record;
   type Publish_Record is record
      At_Us    : Interfaces.Unsigned_64 := 0;
      Pixels   : Interfaces.Unsigned_64 := 0;
      Accepted : Boolean := False;
   end record;
   Trace_Wakes : Boolean := False;
   function Last_Wake return Wake_Record;
   function Last_Publish return Publish_Record;

   -- Inputs the app handed on to another process (a browser's page) whose
   -- effect is not in its frames yet: from First on (an input serial; 0:
   -- none), a frame's input watermark stops short of them, so Desktop's
   -- latency counts to the frame that shows them. The watermark never
   -- moves back. Call it whenever First changes.
   procedure Hold_Inputs_From (win : in out Window; First : Unsigned_64);

   -- Wake Run from another thread of the program (one with work for the
   -- window: a page frame, a state change): Run's activity wait ends and it
   -- calls the deadline and tick hooks at once. Uses a Wake capability to
   -- the UI thread's bound notification; safe from any thread.
   procedure Wake_UI;

   --  What Open did: Opened, or why the window is not open.
   type Open_Result is
     (Opened,
      Invalid_Request,      --  size, minima or flags out of range
      Window_Busy,          --  the window is still waiting or closing
      Desktop_Unavailable,  --  no desktop endpoint, or Desktop did not answer
      Desktop_Refused,      --  Desktop refused the hello or the information
      Surface_Refused,      --  Desktop refused the surface
      Limits_Refused,       --  Desktop refused the window's limits
      Buffer_Not_Attached,  --  the window's frame buffers were not attached
      Ring_Not_Opened);     --  the window's surface ring did not open
   function Image (Item : Open_Result) return String;

   --  Open the window. Result says how it went; every outcome but Opened is
   --  also a line on the console and in the log, with the window's title.
   procedure Open
      (win : in out Window;
       width, height : Natural;
       flags : Unsigned_64;
       Result : out Open_Result;
       title : String := "Application";
       protected_frames : Boolean := False;
       minimum_width : Natural := 0;
       minimum_height : Natural := 0;
       preferred_size : Boolean := False);
   -- preferred_size: width x height is the size the application is designed
   -- for (a compact tool), and the window opens at it (cut only to fit the
   -- work area); otherwise it is a preference the desktop's placement policy
   -- may enlarge (Desktop_Protocol.Window_Sizing).

   -- Ask the desktop to resize the open window to width x height of client
   -- area, with new resize minima (for a layout that needs more room, such
   -- as another mode of the same app). The maxima Open set stay. ok: the
   -- desktop accepted both; the new size arrives as a configure event (it
   -- may be cut to fit the work area).
   procedure Request_Size
      (win : in out Window;
       width, height : Natural;
       minimum_width, minimum_height : Natural;
       ok : out Boolean);

   procedure Set_Title (win : Window; title : String);

   --  Post a toast + Deskbar notification via the desktop endpoint.
   procedure Post_Notification
     (Title  : String;
      Detail : String := "";
      Level  : CuBit.Desktop_Protocol.Notification_Urgency := CuBit.Desktop_Protocol.Notify_Normal);

   function Is_Open (win : Window) return Boolean;
   function Surface_ID (win : Window) return Unsigned_64;
   function Width (win : Window) return Natural;
   function Height (win : Window) return Natural;
   function Full_Rect (win : Window) return CuBit.UI.Rect;
   function Canvas (win : Window) return CuBit.UI.Canvas;
   function Canvas
      (win : Window; clip : CuBit.UI.Rect) return CuBit.UI.Canvas;
   --  While painting (inside Render): the frame painted just before, at
   --  the same size and density, to copy pixels that only moved from
   --  (CuBit.UI.Copy_Moved); its addr is null when there is none (the
   --  first frames, after a resize, a window without protected frames, or
   --  when the last frame was not submitted). Never written.
   function Previous_Canvas (win : Window) return CuBit.UI.Canvas;

   --  The next event from the window's ring, if one has arrived; never
   --  blocks and makes no system call (it keeps one input request
   --  outstanding, answered with a batch of events when input is queued).
   procedure Poll_Input
      (win : in out Window;
       event : out Input_Event;
       found : out Boolean);

   --  Sleep until the next event (or the deadline). Desktop wakes the window
   --  only when it answers while the window sleeps: one system call per
   --  wake. Found=False: the window stopped (Wait_Input) or the deadline
   --  passed (Wait_Input_Until).
   procedure Wait_Input
      (win : in out Window;
       event : out Input_Event;
       found : out Boolean);

   --  Same event-driven wait, bounded by an absolute monotonic millisecond
   --  deadline. Found=False on expiry; it is not a window-close indication.
   --  Zero means no deadline, as in Wait_Input.
   procedure Wait_Input_Until
      (win : in out Window;
       deadline : Interfaces.Unsigned_64;
       event : out Input_Event;
       found : out Boolean);

   --  True only when the compositor explicitly reported another queued event
   --  with the last input reply. It is a drain hint, never authority or an
   --  assertion that a later event cannot arrive.
   function Input_May_Remain (win : Window) return Boolean;
   -- Events already received from the ring and not yet taken; no IPC.
   function Cached_Input_Count (win : Window) return Natural;
   -- Consume at most one already-received event; never request more.
   -- Configure/resync application retains its normal theme/buffer work.
   procedure Poll_Cached_Input
     (win : in out Window; event : out Input_Event; found : out Boolean);

   type Input_Diagnostics is record
      Batch_Enabled, Channel_Disabled : Boolean := False;
      Successful_Fetches, Fetched_Events, Delivered_Events : Unsigned_64 := 0;
      Fallback_Polls, Cache_Rejections : Unsigned_64 := 0;
   end record;
   -- Read-only, allocation-free snapshot. Counters saturate, reset on Open,
   -- and remain readable after Close. Successful_Fetches counts the ring's
   -- input answers, Fetched_Events the events they carried (validated),
   -- Delivered_Events those taken. Fallback_Polls stays 0 (there is no
   -- synchronous fallback); Cache_Rejections counts dropped ring answers.
   -- Channel_Disabled: the window's ring is not open.
   -- Like other Window operations, call on the window's owning event thread.
   function Input_Statistics (win : Window) return Input_Diagnostics;

   -- Explicit handler boundaries, not delivery acknowledgements. Custom event
   -- loops must bracket each consumed event to opt into input/frame tracing.
   -- Incorrect ordering disables attribution until the window is reopened.
   procedure Begin_Input_Event (win : in out Window; event : Input_Event);
   procedure Finish_Input_Event (win : in out Window; event : Input_Event);
   procedure Cancel_Paint (win : in out Window);

   --  Wheel deltas use a signed 32-bit wire field in payload1. Decode it
   --  without a range-checked modular-to-signed conversion in each app.
   function Pointer_Wheel_Delta (event : Input_Event) return Integer
     renames CuBit.UI.Input.Pointer_Wheel_Delta;

   --  Request compositor-owned pointer feedback for this surface.  Widget
   --  applications normally get this automatically from Apply_Pointer_Event.
   procedure Set_Pointer_Cursor
      (win : Window; cursor : CuBit.UI.Pointer_Cursor_Style);

   --  Configure compositor layer role, declarative anchor, margins, exclusive
   --  edge, input mode, focus policy, and alpha mode (Phase 2). Privileged
   --  roles (App_Overlay, Bottom, Input_Method, Assistive_Overlay) are
   --  admission-only; Desktop returns Denied unless this app's manifest
   --  identity is explicitly allowlisted for the requested role.
   procedure Configure_Layer
      (win                 : Window;
       role                : CuBit.Desktop_Protocol.Layer_Role;
       anchor              : CuBit.Desktop_Protocol.Layer_Anchor := CuBit.Desktop_Protocol.Anchor_Free;
       marginLeft          : CuBit.Desktop_Protocol.Layer_Margin := 0;
       marginTop           : CuBit.Desktop_Protocol.Layer_Margin := 0;
       marginRight         : CuBit.Desktop_Protocol.Layer_Margin := 0;
       marginBottom        : CuBit.Desktop_Protocol.Layer_Margin := 0;
       exclusiveEdge       : CuBit.Desktop_Protocol.Layer_Exclusive_Edge := CuBit.Desktop_Protocol.Edge_None;
       exclusiveThickness  : CuBit.Desktop_Protocol.Layer_Exclusive_Thickness := 0;
       inputMode           : CuBit.Desktop_Protocol.Layer_Input_Mode := CuBit.Desktop_Protocol.Input_Interactive;
       focusPolicy         : CuBit.Desktop_Protocol.Layer_Focus_Policy := CuBit.Desktop_Protocol.Focus_Normal;
       alphaMode           : CuBit.Desktop_Protocol.Layer_Alpha_Mode := CuBit.Desktop_Protocol.Alpha_Opaque;
       attachSurface       : CuBit.Desktop_Protocol.Surface_Name := 0;
       admitted            : out Boolean);

   --  Set or clear one interactive hit region for Input_Regions mode.
   procedure Set_Input_Region
      (win      : Window;
       index    : CuBit.Desktop_Protocol.Input_Region_Index;
       count    : CuBit.Desktop_Protocol.Input_Region_Count;
       area     : CuBit.UI.Rect;
       accepted : out Boolean);

   --  Phase 3/4: Report active text input focus & local caret rect to Desktop
   --  so an admitted OSK (osk.app) can adapt layout/hint without seeing text.
   procedure Report_Text_Input
      (win   : Window;
       hint  : CuBit.Desktop_Protocol.Input_Method_Hint;
       caret : CuBit.UI.Rect);

   --  Phase 4 (admitted Input_Method_Layer provider only): commit one Unicode
   --  scalar or non-Super HID key press+release to the focused surface, or
   --  query the focused surface's minimal IME state.
   procedure Inject_IME_Text
      (win       : Window;
       codepoint : Interfaces.Unsigned_32;
       accepted  : out Boolean);

   procedure Inject_IME_Key
      (win       : Window;
       usage     : CuBit.Desktop_Protocol.HID_Usage;
       modifiers : CuBit.Desktop_Protocol.Modifier_Payload := (others => <>);
       accepted  : out Boolean);

   procedure Query_IME_State
      (win    : Window;
       result : out CuBit.Desktop_Protocol.IME_Query_Result);

   -- Managed callers acquire before drawing and repaint the returned repair
   -- rectangle from retained state. Canvas is null outside the paint interval.
   function Frame_Pending (win : Window) return Boolean;
   procedure Begin_Paint
     (win : in out Window; changed : CuBit.UI.Rect;
      repair : out CuBit.UI.Rect; ready : out Boolean);
   procedure Present
      (win : in out Window; damage : CuBit.UI.Rect);

   procedure Apply_Pointer_Event
       (interaction : in out Pointer_Interaction;
       ui : in out CuBit.UI.State.UI_State;
       controls : in out CuBit.UI.Controls.Control_Map;
       win : Window;
       event : Input_Event;
       dirty : in out CuBit.UI.Rect;
       repaint : Pointer_Repaint_Policy := Repaint_Changed_Controls);

   --  The wheel event just applied went to a scroll container under the
   --  pointer (UI-035: CuBit.UI.Controls.Route_Wheel); Run then does not
   --  pass it to the app as well.
   function Wheel_Taken (interaction : Pointer_Interaction; event : Input_Event) return Boolean;

   --  Defaults for Run's optional timed-work hooks: no deadline.
   function No_Deadline return Interfaces.Unsigned_64 is (0);
   procedure No_Deadline_Work
      (win : in out Window;
       dirty : in out CuBit.UI.Rect;
       running : in out Boolean) is null;

   --  The default recovery hook: nothing unsaved to keep.
   procedure No_Recovery (win : in out Window; reason : CuBit.UI.Input.Close_Reason) is null;

   generic
      --  Run owns pointer routing and minimal damage. Migrated controls update
      --  retained state before paint; Render declaratively reconciles them by
      --  stable ID. Handle_Event owns only application/domain semantics.
      ui : in out CuBit.UI.State.UI_State;
      controls : in out CuBit.UI.Controls.Control_Map;
      pointerRepaint : Pointer_Repaint_Policy := Repaint_Changed_Controls;
      with procedure Render
         (win : in out Window; damage : CuBit.UI.Rect);
      with procedure Handle_Event
         (win : in out Window;
          event : Input_Event;
          dirty : in out CuBit.UI.Rect;
          running : in out Boolean);
      --  Optional timed work (for example an embedded engine's scheduler).
      --  Next_Deadline returns an absolute monotonic millisecond, or zero
      --  for none; Run then waits for input only until that deadline and
      --  calls On_Deadline when it passes. The defaults keep the original
      --  input-only behaviour.
      with function Next_Deadline return Interfaces.Unsigned_64
         is No_Deadline;
      with procedure On_Deadline
         (win : in out Window;
          dirty : in out CuBit.UI.Rect;
          running : in out Boolean)
         is No_Deadline_Work;
      --  Run never blocks in a call: input and frames go through the
      --  window's surface ring, and it sleeps once per wake for the ring's
      --  answers, activity notifications, and its deadline.
      Activity_Wait : Boolean := False;
      with procedure On_Activity
         (win : in out Window;
          dirty : in out CuBit.UI.Rect;
          running : in out Boolean)
         is No_Deadline_Work;
      --  Closing (PWR-003): procmgr's Stop (the kernel's control event)
      --  reaches every app as an INPUT_CLOSE_REQUEST whose reason is
      --  System_Shutdown (CuBit.UI.Input.Close_Reason_Of), with no
      --  per-app plumbing. Before Handle_Event sees it, Run calls
      --  Save_Recovery: an app with unsaved work writes a recovery copy
      --  there (CuBit.UI.Recovery: its place and format), never over the
      --  user's file, and promptly: shutdown is never stalled by default
      --  (procmgr ends an app after its grace). Handle_Event then ends Run
      --  (running := False) as for any close. Programs that wait without
      --  Activity_Wait see the Stop at their next input or deadline.
      with procedure Save_Recovery
         (win : in out Window; reason : CuBit.UI.Input.Close_Reason)
         is No_Recovery;
   procedure Run (win : in out Window);
   APPLICATION_TOKEN_FIRST : constant Interfaces.Unsigned_64 := 2 ** 48;


   procedure Close (win : in out Window);

private
   type Pointer_Interaction is record
      hovered  : CuBit.UI.Controls.Control_ID :=
        CuBit.UI.Controls.NO_CONTROL;
      captured : CuBit.UI.Controls.Control_ID :=
        CuBit.UI.Controls.NO_CONTROL;
      cursor   : CuBit.UI.Pointer_Cursor_Style := CuBit.UI.Pointer_Default;
      controlsValid : Boolean := True;
      --  The last wheel event went to a toolkit scroll container.
      wheelTaken : Boolean := False;
   end record;

   type Window is limited record
      frames : Client_Frame_Pair.Owner;
      protectedFrames : Boolean := False;
      deferredDamage : CuBit.UI.Rect := (others => 0);
      firstManagedFrame : Boolean := False;
      provenance : Client_Input_Provenance.State;
      provenanceHealthy : Boolean := True;
      densityNumerator, densityDenominator : Positive := 1;
      surfaceId : Unsigned_64 := 0;
      flags : Unsigned_64 := 0;
      -- The maximum surface size the window's limits allow (0: none).
      maximumW, maximumH : Unsigned_64 := 0;
      bufferAddr : System.Address := System.Null_Address;
      bufferLoan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      bufferPages : Unsigned_64 := 0;
      width : Natural := 0;
      height : Natural := 0;
      pitch : Natural := 0;
      lastEvent : Unsigned_64 := 0;
      inputMayRemain : Boolean := False;
      inputStopped : Boolean := False;
      inputErrorReported : Boolean := False;
      --  An input-wait stall was logged (CuBit.UI.App.Report_Stop).
      inputStallReported : Boolean := False;
      inputStats : Input_Diagnostics;
      --  The surface ring and what came through it: events received and
      --  not yet taken (ringNext .. ringCount), whether Desktop said more
      --  were queued, the last serial received (the next request's After).
      ring : Client_Surface_Ring.Connection;
      ringEvents : Compositor_Surface_Wire.Event_Array;
      ringCount, ringNext : Natural := 0;
      ringMore : Boolean := False;
      --  Desktop's unrequested-input generation when the last input
      --  request went out (Client_Surface_Ring.Input_Generation).
      inputGeneration : Interfaces.Unsigned_32 := 0;
      --  An input request went out on this ring (the first always wakes:
      --  input queued before the ring opened told no ring).
      inputRequested : Boolean := False;
      ringAcked : Unsigned_64 := 0;
      --  Attached-buffer damage waiting for a frame slot in the ring.
      presentBacklog : CuBit.UI.Rect := (others => 0);
      --  Protected frames: query the configuration again before painting
      --  (opened, configured or resynchronized, or a publication refused).
      configStale : Boolean := True;
      sentBye : Boolean := False;
      --  HOTSWAP-001.4: Saved open metadata for transparent desktop.svc reconnect.
      savedMinW, savedMinH : Unsigned_64 := 0;
      savedWidth, savedHeight : Natural := 0;
      savedPreferredSize : Boolean := False;
      savedTitle : String (1 .. CuBit.Desktop_Protocol.Maximum_Window_Title) := [others => ' '];
      savedTitleLen : Natural range 0 .. CuBit.Desktop_Protocol.Maximum_Window_Title := 0;
   end record;
end CuBit.UI.App;
