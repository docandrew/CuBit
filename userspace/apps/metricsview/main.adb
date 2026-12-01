------------------------------------------------------------------------------
--  CuBit Metrics (MET-002's app): the platform glue only. The window
--  (Dash_View), the dashboard type (Dash_Model) and the tracks are what the
--  hosted harness runs (tests/metricsview); here they read metrics.svc
--  through Dash_Query_Feeds, are refreshed once per frame by the frame
--  clock (never while the last frame is still being shown), and the app
--  publishes its own latency through its com.cubit-os.stdmetric outlet.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Desktop_Protocol;
with CuBit.Logging;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Clipboard_Chords;
with Charts_Format;
with Dash_Feeds;
with Dash_Files;
with Dash_Model;
with Dash_Query_Feeds;
with Dash_Runner;
with Dash_Sync;
with Dash_View;
with Startup;

procedure Main is
   package Keys renames CuBit.Keys;
   use type Clipboard_Chords.Command;
   use type Dash_Feeds.Status;
   use type Dash_View.Key;

   WINDOW_WIDTH : constant := 1180;
   WINDOW_HEIGHT : constant := 720;
   MINIMUM_WIDTH : constant := 640;
   MINIMUM_HEIGHT : constant := 420;
   --  The frame clock: the display's refresh period (60 Hz) until Desktop
   --  publishes its own (a refresh is one store read per visible series,
   --  DESIGN-metrics-push.md); a frame still on screen defers the refresh.
   FRAME_MS : constant := 16;
   RETRY_MS : constant := 2;
   --  Serial markers (tests/headless) this often.
   REPORT_MS : constant := 2_000;
   --  A saved dashboard's largest file, and how long launch waits for it.
   SAVED_BYTES : constant := 262_144;
   LOAD_DEADLINE_MS : constant := 500;
   --  A text event's code point, and the printable ASCII the file
   --  dialog's name field takes.
   CODE_POINT_MASK : constant Unsigned_64 := 16#FFFF_FFFF#;
   FIRST_PRINTABLE : constant := 16#20#;
   LAST_PRINTABLE : constant := 16#7E#;

   Input_To_Render : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.input_to_render_us", CuBit.Metrics.Distribution,
                                 CuBit.Metrics.Microseconds);
   Render_Cost : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);
   Update_Cost : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.update_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);
   --  The app's own work for an input (its handling and the render that
   --  shows it), without the wait for the last frame to be retired.
   Input_Cost : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.input_cost_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);
   --  The UI thread's waits for the data thread's lock during an input.
   Lock_Wait : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.lock_wait_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);
   Handle_Cost : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.handle_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);
   --  Per kind of input (edit, zoom, hover, pan, other): its cost and its
   --  input-to-rendered, so each can be held to the budget on its own.
   type Input_Kind is (Edit_Input, Zoom_Input, Hover_Input, Pan_Input, Menu_Input, Picker_Input, Other_Input);
   type Kind_Series is array (Input_Kind) of CuBit.Metrics.Series;
   function Named (Name : String) return CuBit.Metrics.Series is
     (CuBit.Metrics.Series_Named (Name, CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds));
   Cost_By_Kind : constant Kind_Series :=
     [Named ("metricsview.input_cost_edit_us"), Named ("metricsview.input_cost_zoom_us"),
      Named ("metricsview.input_cost_hover_us"), Named ("metricsview.input_cost_pan_us"),
      Named ("metricsview.input_cost_menu_us"), Named ("metricsview.input_cost_picker_us"),
      Named ("metricsview.input_cost_other_us")];
   Render_By_Kind : constant Kind_Series :=
     [Named ("metricsview.input_to_render_edit_us"), Named ("metricsview.input_to_render_zoom_us"),
      Named ("metricsview.input_to_render_hover_us"), Named ("metricsview.input_to_render_pan_us"),
      Named ("metricsview.input_to_render_menu_us"), Named ("metricsview.input_to_render_picker_us"),
      Named ("metricsview.input_to_render_other_us")];
   --  The copy of the toolkit's one damage rectangle out of the retained
   --  frame, and its pixels against the pixels that changed.
   Copy_Cost : constant CuBit.Metrics.Series := Named ("metricsview.copy_us");
   --  Drawing what changed into the retained frame, per frame.
   Paint_Cost : constant CuBit.Metrics.Series := Named ("metricsview.paint_us");
   Copy_Union : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.copy_union_px", CuBit.Metrics.Distribution, CuBit.Metrics.Count);
   Copy_Exact : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.copy_exact_px", CuBit.Metrics.Distribution, CuBit.Metrics.Count);
   Frames : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("metricsview.frames", CuBit.Metrics.Counter, CuBit.Metrics.Count);

   Win : CuBit.UI.App.Window;
   UI : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Feed : Dash_Query_Feeds.Query_Feed renames Dash_Runner.Feed;
   View : Dash_View.View renames Dash_Runner.View;
   --  The data thread runs; else the UI thread steps the data itself.
   Threaded : Boolean := False;
   Board : Dash_Model.Dashboard;
   Saved_Source : String (1 .. SAVED_BYTES);
   Loaded : Dash_Model.Load_Result;
   Opened : Boolean;
   Due_Ms, Report_Due_Ms : Unsigned_64 := 0;
   --  The first input not yet shown, and when it was handled.
   Input_Pending : Boolean := False;
   Input_Started_Us : Unsigned_64 := 0;
   --  Handling time of the inputs waiting for their render.
   Input_Work_Us : Unsigned_64 := 0;
   Pending_Kind : Input_Kind := Other_Input;
   Last_Cost_Us, Worst_Cost_Us : Unsigned_64 := 0;
   --  Measured here, reported at the markers.
   Last_Input_Us, Worst_Input_Us, Inputs_Measured : Unsigned_64 := 0;
   Last_Update_Us, Worst_Update_Us, Updates : Unsigned_64 := 0;
   First_Frame : Boolean := True;

   function Now_Us return Unsigned_64 is (CuBit.Monotonic.Microseconds);
   function Now_Ms return Unsigned_64 is (CuBit.Monotonic.Milliseconds);
   function Decimal (V : Unsigned_64) return String renames Charts_Format.Decimal;

   --  Visibility (tests/headless): each new status-bar notice (opened,
   --  saved as, refused and why) with a hash of the dashboard shown then,
   --  and each panel the picker changed as its CCL.
   FNV_OFFSET : constant Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
   FNV_PRIME : constant Unsigned_64 := 16#0000_0100_0000_01B3#;
   function Source_Hash (S : String) return Unsigned_64 is
      H : Unsigned_64 := FNV_OFFSET;
   begin
      for C of S loop
         H := (H xor Character'Pos (C)) * FNV_PRIME;
      end loop;
      return H;
   end Source_Hash;
   Shown_Notice : String (1 .. 256) := [others => ' '];
   Shown_Notice_Length : Natural := 0;
   procedure Report_Notice is
      N : constant String := Dash_View.Notice (View);
   begin
      if N'Length > 0 and then N /= Shown_Notice (1 .. Shown_Notice_Length) then
         Shown_Notice_Length := Natural'Min (N'Length, Shown_Notice'Length);
         Shown_Notice (1 .. Shown_Notice_Length) := N (N'First .. N'First + Shown_Notice_Length - 1);
         debugPrint ("metricsview: notice: " & N & " | file=" & Dash_View.Current_File (View) & " source_fnv="
                     & Decimal (Source_Hash (Dash_View.Dashboard_Source (View))) & ASCII.LF);
      end if;
   end Report_Notice;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
      Started : constant Unsigned_64 := Now_Us;
   begin
      Dash_View.Render (View, CuBit.UI.App.Canvas (Win, Damage), Damage);
      Dash_Runner.Observe (Render_Cost, Now_Us - Started);
      declare
         Paint_Us, Copy_Us, Union_Pixels, Exact_Pixels : Unsigned_64;
      begin
         Dash_View.Take_Copy_Stats (View, Paint_Us, Copy_Us, Union_Pixels, Exact_Pixels);
         Dash_Runner.Observe (Paint_Cost, Paint_Us);
         Dash_Runner.Observe (Copy_Cost, Copy_Us);
         Dash_Runner.Observe (Copy_Union, Union_Pixels);
         Dash_Runner.Observe (Copy_Exact, Exact_Pixels);
      end;
      Dash_Runner.Observe (Frames, 1);
      if Input_Pending then
         Input_Pending := False;
         Last_Cost_Us := Input_Work_Us + (Now_Us - Started);
         Worst_Cost_Us := Unsigned_64'Max (Worst_Cost_Us, Last_Cost_Us);
         Dash_Runner.Observe (Input_Cost, Last_Cost_Us);
         Dash_Runner.Observe (Cost_By_Kind (Pending_Kind), Last_Cost_Us);
         Dash_Runner.Observe (Handle_Cost, Input_Work_Us);
         declare
            Waited : Unsigned_64;
         begin
            Dash_View.Take_Lock_Wait (View, Waited);
            Dash_Runner.Observe (Lock_Wait, Waited);
         end;
         Input_Work_Us := 0;
         Last_Input_Us := Now_Us - Input_Started_Us;
         Worst_Input_Us := Unsigned_64'Max (Worst_Input_Us, Last_Input_Us);
         Inputs_Measured := Inputs_Measured + 1;
         Dash_Runner.Observe (Input_To_Render, Last_Input_Us);
         Dash_Runner.Observe (Render_By_Kind (Pending_Kind), Last_Input_Us);
      end if;
      if First_Frame then
         First_Frame := False;
         debugPrint ("metricsview: first frame presented" & ASCII.LF);
      end if;
   end Render;

   procedure Set_Bounds (Win : CuBit.UI.App.Window);
   procedure Set_Bounds (Win : CuBit.UI.App.Window) is
      C : constant Canvas := CuBit.UI.App.Canvas (Win);
   begin
      Dash_View.Set_Bounds (View, CuBit.UI.App.Full_Rect (Win), C.densityNumerator, C.densityDenominator);
   end Set_Bounds;

   --  Ctrl chords (Shift matters to Save As only).
   function Control_Key_Of (Item : Keys.Key; Shift : Boolean) return Dash_View.Key is
     (case Item is
         when Keys.Z => Dash_View.Undo,
         when Keys.Y => Dash_View.Redo,
         when Keys.N => Dash_View.New_Dashboard,
         when Keys.O => Dash_View.Open_Dashboard,
         when Keys.S => (if Shift then Dash_View.Save_As else Dash_View.No_Key),
         when Keys.A => Dash_View.Select_All,
         when others => Dash_View.No_Key);

   --  A key's letter or digit (' ': none).
   function Letter_Of (Item : Keys.Key) return Character is
     (if Item in Keys.Letter_Key then Keys.Letter_Of (Item)
      elsif Item in Keys.Digit_Key then
        Character'Val (Character'Pos ('0') + (Keys.Key'Pos (Item) - Keys.Key'Pos (Keys.Digit_0)))
      else ' ');

   function Key_Of (Item : Keys.Key) return Dash_View.Key is
     (case Item is
         when Keys.Left => Dash_View.Left, when Keys.Right => Dash_View.Right,
         when Keys.Up => Dash_View.Up, when Keys.Down => Dash_View.Down,
         when Keys.Tab => Dash_View.Next_Panel, when Keys.E => Dash_View.Edit,
         when Keys.C => Dash_View.Show_Source, when Keys.Insert => Dash_View.Duplicate,
         when Keys.Delete => Dash_View.Remove,
         when Keys.Slash | Keys.F1 => Dash_View.Show_Keys,
         when Keys.Home => Dash_View.Home, when Keys.End_Key => Dash_View.End_Key,
         when Keys.Escape => Dash_View.Escape, when Keys.Equals => Dash_View.Zoom_In,
         when Keys.F10 => Dash_View.Menu_Bar, when Keys.Enter | Keys.Keypad_Enter => Dash_View.Enter,
         when Keys.Space => Dash_View.Space, when Keys.Backspace => Dash_View.Backspace,
         when Keys.Page_Up => Dash_View.Page_Up, when Keys.Page_Down => Dash_View.Page_Down,
         when Keys.A => Dash_View.Add_Panel,
         when Keys.Minus => Dash_View.Zoom_Out, when Keys.L => Dash_View.Live,
         when Keys.Digit_1 .. Keys.Digit_6 =>
           Dash_View.Key'Val (Dash_View.Key'Pos (Dash_View.Range_1) + (Keys.Key'Pos (Item) - Keys.Key'Pos (Keys.Digit_1))),
         when others => Dash_View.No_Key);

   procedure Handle_Event
     (Win : in out CuBit.UI.App.Window; Event : CuBit.UI.App.Input_Event; Dirty : in out Rect;
      Running : in out Boolean)
   is
      package I renames CuBit.UI.Input;
      Started : constant Unsigned_64 := Now_Us;
      Before : constant Rect := Dirty;
      Mods : constant Keys.Modifier_Set := I.Modifiers_Of (Event);
      Shift : constant Boolean := Mods (Keys.Shift);
      Control : constant Boolean := Mods (Keys.Ctrl);
      Alt : constant Boolean := Mods (Keys.Alt);
      Raw_Key : constant Keys.Key := I.Key_Of (Event);
      Was_Editing : constant Boolean := Dash_View.Editing (View);
      --  The menu bar or the picker open before: the input is theirs.
      Was_Menu : constant Boolean := Dash_View.Open_Menu (View) /= 0;
      Was_Picker : constant Boolean := Dash_View.Picker_Panel (View) /= 0;
      Kind : Input_Kind := Other_Input;
      Edits_Before : constant Natural := Dash_View.Edits (View);
   begin
      if Event.kind = I.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind in I.INPUT_CONFIGURE | I.INPUT_RESYNC then
         --  A new size, density or colour scheme: everything again.
         Set_Bounds (Win);
         Dirty := CuBit.UI.App.Full_Rect (Win);
      elsif Event.kind in I.INPUT_KEY_DOWN | I.INPUT_KEY_UP
        and then Raw_Key in Keys.Left_Alt | Keys.Right_Alt
      then
         --  Alt alone: the menu bar's keyboard cues show while it is held.
         Kind := Menu_Input;
         Dash_View.Handle
           (View, (Kind => Dash_View.Modifier_Change, Alt => Alt, others => <>), Dirty);
      elsif Event.kind = I.INPUT_TEXT then
         declare
            Code : constant Unsigned_64 := Event.payload0 and CODE_POINT_MASK;
         begin
            if Dash_View.Dialog_Open (View) and then Code in FIRST_PRINTABLE .. LAST_PRINTABLE then
               Dash_View.Handle
                 (View, (Kind => Dash_View.Text_Input, Character_Value => Character'Val (Code), others => <>), Dirty);
            end if;
         end;
      elsif Event.kind = I.INPUT_KEY_DOWN then
         if CuBit.UI.Clipboard.Command_Of (Event.payload0, Event.payload1) = Clipboard_Chords.Copy_Command
           and then not Dash_View.Dialog_Open (View)
         then
            declare
               --  Editing or showing the CCL: the dashboard; else the
               --  drill-down's expression.
               Expression : constant String :=
                 (if Dash_View.Editing (View) or else Dash_View.Source_Showing (View)
                  then Dash_View.Dashboard_Source (View) else Dash_View.Drill_Down_Expression (View));
               Result : CuBit.UI.Clipboard.Outcome;
            begin
               if Expression'Length > 0 then
                  CuBit.UI.Clipboard.Copy_Text (CuBit.UI.App.Surface_ID (Win), Expression,
                                                CuBit.UI.Clipboard.Ordinary, Result);
                  debugPrint ("metricsview: copied " & Expression & ASCII.LF);
               end if;
            end;
         else
            declare
               Letter : constant Character := Letter_Of (Raw_Key);
               Mapped : constant Dash_View.Key :=
                 (if Control then Control_Key_Of (Raw_Key, Shift)
                  elsif Alt then Dash_View.No_Key else Key_Of (Raw_Key));
               --  A letter with no command of its own still goes in (menu
               --  mnemonics, Alt+letter, the picker's type-ahead).
               Pressed : constant Dash_View.Key :=
                 (if Mapped = Dash_View.No_Key and then Letter /= ' ' and then not Control then Dash_View.Letter_Key
                  elsif Alt and then Raw_Key in Keys.Up | Keys.Down then Key_Of (Raw_Key)
                  else Mapped);
            begin
               --  The CCL and keys overlays are not edits (they draw a page
               --  of text once): Other.
               Kind :=
                 (if Was_Menu or else Pressed = Dash_View.Menu_Bar or else (Alt and then Letter /= ' ') then Menu_Input
                  elsif Was_Picker or else Pressed in Dash_View.Panel_Source | Dash_View.Add_Panel then Picker_Input
                  elsif Pressed in Dash_View.Show_Source | Dash_View.Show_Keys then Other_Input
                  elsif Was_Editing or else Pressed in Dash_View.Edit .. Dash_View.Redo then Edit_Input
                  elsif Pressed in Dash_View.Zoom_In | Dash_View.Zoom_Out | Dash_View.Range_1 .. Dash_View.Range_6
                  then Zoom_Input
                  elsif Pressed in Dash_View.Left | Dash_View.Right | Dash_View.Home | Dash_View.End_Key
                    | Dash_View.Live
                  then Pan_Input
                  else Other_Input);
               if Pressed /= Dash_View.No_Key then
                  Dash_View.Handle
                    (View, (Kind => Dash_View.Key_Press, Pressed => Pressed, Shift => Shift, Control => Control,
                            Alt => Alt, Letter => Letter, others => <>), Dirty);
               end if;
            end;
         end if;
      elsif Event.kind in I.INPUT_POINTER_MOVE | I.INPUT_POINTER_DOWN | I.INPUT_POINTER_UP then
         Kind := (if Was_Menu or else Dash_View.Open_Menu (View) /= 0 then Menu_Input
                  elsif Was_Picker then Picker_Input
                  elsif Was_Editing then Edit_Input
                  elsif Event.kind = I.INPUT_POINTER_MOVE and then I.Pointer_Buttons (Event) = 0 then Hover_Input
                  elsif Event.kind = I.INPUT_POINTER_MOVE then Pan_Input
                  else Other_Input);
         Dash_View.Handle
           (View, (Kind => (if Event.kind = I.INPUT_POINTER_DOWN then Dash_View.Pointer_Press
                            elsif Event.kind = I.INPUT_POINTER_UP then Dash_View.Pointer_Release
                            else Dash_View.Pointer_Move),
                   X => I.Pointer_X (Event), Y => I.Pointer_Y (Event), Shift => Shift,
                   Control => Control, Alt => Alt, others => <>), Dirty);
         --  A press that opened the picker or a menu counts as theirs.
         if Kind = Other_Input and then Dash_View.Picker_Panel (View) /= 0 then
            Kind := Picker_Input;
         end if;
      elsif Event.kind = I.INPUT_POINTER_WHEEL then
         Kind := Zoom_Input;
         Dash_View.Handle (View, (Kind => Dash_View.Wheel, X => I.Pointer_X (Event), Y => I.Pointer_Y (Event),
                                  Steps => I.Pointer_Wheel_Delta (Event), others => <>), Dirty);
      end if;
      if Dash_View.Edits (View) /= Edits_Before and then Dash_View.Picker_Panel (View) /= 0 then
         debugPrint ("metricsview: panel" & Natural'Image (Dash_View.Picker_Panel (View)) & " now "
                     & Dash_View.Panel_Source (View, Dash_View.Picker_Panel (View)) & ASCII.LF);
      end if;
      Report_Notice;
      --  Copy as CCL (the Edit menu's).
      if Dash_View.Take_Copy_Request (View) then
         declare
            Expression : constant String := Dash_View.Dashboard_Source (View);
            Result : CuBit.UI.Clipboard.Outcome;
         begin
            CuBit.UI.Clipboard.Copy_Text (CuBit.UI.App.Surface_ID (Win), Expression, CuBit.UI.Clipboard.Ordinary,
                                          Result);
            debugPrint ("metricsview: copied the dashboard (" & Decimal (Unsigned_64 (Expression'Length)) & " bytes)"
                        & ASCII.LF);
         end;
      end if;
      --  A file command or the picker: the data thread at once.
      if Threaded and then (Dash_View.Picker_Panel (View) /= 0 or else Dash_View.Dialog_Open (View)
                            or else Event.kind = I.INPUT_TEXT)
      then
         Dash_Runner.Wake;
      end if;
      --  A new viewport: the data thread fetches for it now, not at its poll.
      if Threaded and then Event.kind in I.INPUT_KEY_DOWN | I.INPUT_POINTER_WHEEL | I.INPUT_POINTER_UP
        | I.INPUT_POINTER_MOVE and then (Event.kind /= I.INPUT_POINTER_MOVE or else I.Pointer_Buttons (Event) /= 0)
      then
         Dash_Runner.Wake;
      end if;
      --  Input that changed the window: measured to the end of its render.
      if not Input_Pending and then (Dirty.w /= Before.w or else Dirty.h /= Before.h or else
                                     Dirty.x /= Before.x or else Dirty.y /= Before.y)
      then
         Input_Pending := True;
         Input_Started_Us := Started;
         Pending_Kind := Kind;
      end if;
      if Input_Pending then
         Input_Work_Us := Input_Work_Us + (Now_Us - Started);
      end if;
   end Handle_Event;

   function Deadline return Unsigned_64 is (Due_Ms);



   procedure Report;
   --  Full redraws probed so far (a few, then stop: Probe_Full_Redraw).
   Probes_Done : Natural := 0;
   PROBES : constant := 5;

   procedure Report is
      Samples, P99, From_Us, To_Us : Unsigned_64;
      Found : Boolean;
      Resolved, Total_Tracks, Columns : Natural;
      Pushed : Unsigned_64;
      Push_On : Boolean;
   begin
      if Probes_Done < PROBES then
         declare
            Took, Again, Warm : Unsigned_64;
            B : constant Rect := Dash_View.Bounds (View);
         begin
            --  The first redraw after the app was idle (caches and predictors
            --  cold), then the best of two more at once (warm): the hosted
            --  bench prints both (PERF-011).
            Dash_View.Probe_Full_Redraw (View, Took);
            Dash_View.Probe_Full_Redraw (View, Warm);
            Dash_View.Probe_Full_Redraw (View, Again);
            Warm := Unsigned_64'Min (Warm, Again);
            Probes_Done := Probes_Done + 1;
            debugPrint ("metricsview: full redraw " & Decimal (Took) & " us at " & Decimal (Unsigned_64 (B.w)) & "x"
                        & Decimal (Unsigned_64 (B.h)) & " (cold), " & Decimal (Warm) & " us warm" & ASCII.LF);
         end;
      end if;
      Dash_Sync.Lock;
      Dash_View.Probe (View, "Input to ready", Samples, P99, From_Us, To_Us, Found);
      Resolved := Dash_View.Resolved_Tracks (View);
      Total_Tracks := Dash_View.Track_Total (View);
      Columns := Dash_View.Columns_With_Data (View);
      Pushed := Dash_View.Pushed_Samples (View);
      Push_On := Dash_View.Push_Active (View);
      Dash_Sync.Unlock;
      debugPrint ("metricsview: tracks=" & Decimal (Unsigned_64 (Resolved)) & "/" & Decimal (Unsigned_64 (Total_Tracks))
                  & " columns=" & Decimal (Unsigned_64 (Columns))
                  & " input_to_ready samples=" & Decimal (Samples) & " newest_p99_us=" & Decimal (P99)
                  & " queries=" & Decimal (Dash_Query_Feeds.Calls (Feed))
                  & " query_mean_us=" & Decimal (Dash_Query_Feeds.Call_Time (Feed)
                                                 / Unsigned_64'Max (1, Dash_Query_Feeds.Calls (Feed)))
                  & " query_max_us=" & Decimal (Dash_Query_Feeds.Slowest_Call (Feed))
                  & " refresh_last_us=" & Decimal (Last_Update_Us) & " refresh_max_us=" & Decimal (Worst_Update_Us)
                  & " refreshes=" & Decimal (Updates)
                  & " input_to_render_last_us=" & Decimal (Last_Input_Us)
                  & " input_to_render_max_us=" & Decimal (Worst_Input_Us)
                  & " inputs=" & Decimal (Inputs_Measured)
                  & " input_cost_last_us=" & Decimal (Last_Cost_Us) & " input_cost_max_us=" & Decimal (Worst_Cost_Us)
                  & " push=" & (if Push_On then "on" else "off") & " pushed=" & Decimal (Pushed)
                  & " data_thread=" & (if Threaded then "on" else "off")
                  & " data_steps=" & Decimal (Dash_Runner.Steps)
                  & " data_last_us=" & Decimal (Dash_Runner.Last_Step_Us)
                  & " data_max_us=" & Decimal (Dash_Runner.Slowest_Step_Us) & ASCII.LF);
   end Report;

   --  The frame clock: one refresh per frame, none while the last frame is
   --  still pending (hidden or the compositor busy: nothing to show it on).
   procedure Tick (Win : in out CuBit.UI.App.Window; Dirty : in out Rect; Running : in out Boolean) is
      pragma Unreferenced (Running);
      Now : constant Unsigned_64 := Now_Ms;
   begin
      if CuBit.UI.App.Frame_Pending (Win) then
         Due_Ms := Now + RETRY_MS;
         return;
      end if;
      Due_Ms := Now + FRAME_MS;
      declare
         Started : constant Unsigned_64 := Now_Us;
      begin
         if not Threaded then
            Dash_View.Data_Step (View);
            Dash_Runner.Save_Step;
         end if;
         Dash_View.Refresh (View, Dirty);
         Last_Update_Us := Now_Us - Started;
         Report_Notice;
         Worst_Update_Us := Unsigned_64'Max (Worst_Update_Us, Last_Update_Us);
         Updates := Updates + 1;
         Dash_Runner.Observe (Update_Cost, Last_Update_Us);
      end;
      if Now >= Report_Due_Ms then
         Report_Due_Ms := Now + REPORT_MS;
         Report;
      end if;
   end Tick;

   procedure Run is new CuBit.UI.App.Run
     (UI, Controls, Render => Render, Handle_Event => Handle_Event, Next_Deadline => Deadline,
      On_Deadline => Tick, Activity_Wait => True);
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("metricsview: starting" & ASCII.LF);
   CuBit.Logging.Announce ("metricsview: started", Opened, Startup.Logstore);
   Dash_Model.Load (Dash_Model.DEFAULT_SOURCE, Board, Loaded);
   if not Loaded.Success then
      debugPrint ("metricsview: the default dashboard does not check: " & Loaded.Message (1 .. Loaded.Message_Length)
                  & ASCII.LF);
      return;
   end if;
   --  The user's saved copy of the built-in dashboard, when there is one
   --  and it checks; else the built-in (which is never written over).
   declare
      Ready : Boolean;
      Name : constant String := Dash_Model.File_Name (Board);
      Got : Natural;
      Result : Dash_Files.Outcome;
      Saved : Dash_Model.Dashboard;
      Saved_Check : Dash_Model.Load_Result;
      use type Dash_Files.Outcome;
   begin
      if Startup.Dashboards.Present then
         Dash_Files.Open (Startup.Dashboards.Value, Ready);
      else
         Ready := False;
      end if;
      if not Ready then
         debugPrint ("metricsview: dashboards unavailable: built-in, unsaved" & ASCII.LF);
      else
         Dash_Files.Load (Name, Saved_Source, Got, Now_Ms + LOAD_DEADLINE_MS, Result);
         if Result = Dash_Files.Done then
            Dash_Model.Load (Saved_Source (1 .. Got), Saved, Saved_Check);
            if Saved_Check.Success then
               Board := Saved;
               debugPrint ("metricsview: dashboard from " & Name & ASCII.LF);
            else
               debugPrint ("metricsview: " & Name & " does not check, built-in: "
                           & Saved_Check.Message (1 .. Saved_Check.Message_Length) & ASCII.LF);
            end if;
         else
            debugPrint ("metricsview: dashboard built-in (" & Name & ": " & Result'Image & ")" & ASCII.LF);
         end if;
      end if;
   end;
   Dash_Query_Feeds.Bind (Feed);
   debugPrint ("metricsview: dashboard """ & Dash_Model.Image (Board.Title) & """ panels="
               & Decimal (Unsigned_64 (Board.Panels_Used))
               & (if Dash_Query_Feeds.Bound (Feed) then " store=bound" else " store=absent") & ASCII.LF);
   Dash_View.Initialize (View, Feed'Unchecked_Access, Board);
   declare
      Open_Outcome : CuBit.UI.App.Open_Result;
   begin
      CuBit.UI.App.Open
        (Win, WINDOW_WIDTH, WINDOW_HEIGHT,
         CuBit.Desktop_Protocol.Feature_Bits
           ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
             CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Maximizable |
             CuBit.Desktop_Protocol.Closeable | CuBit.Desktop_Protocol.Graceful_Close => True,
             others => False]),
         Open_Outcome, title => "Metrics", protected_frames => True,
         minimum_width => MINIMUM_WIDTH, minimum_height => MINIMUM_HEIGHT);
      Opened := Open_Outcome in CuBit.UI.App.Opened;
   end;
   if not Opened then
      debugPrint ("metricsview: no window" & ASCII.LF);
      return;
   end if;
   Set_Bounds (Win);
   Dash_Runner.Start (Threaded);
   debugPrint ("metricsview: data thread " & (if Threaded then "started" else "not started: one thread") & ASCII.LF);
   Due_Ms := Now_Ms + 1;
   Report_Due_Ms := Now_Ms + REPORT_MS;
   debugPrint ("metricsview: window ready" & ASCII.LF);
   Run (Win);
   Dash_Runner.Stop;
   CuBit.UI.App.Close (Win);
   debugPrint ("metricsview: closed" & ASCII.LF);
end Main;
