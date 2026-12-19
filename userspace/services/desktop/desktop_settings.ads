with CuBit.Appearance;
with CuBit.Keys;
with CuBit.Locale;
with CuBit.Location;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Trust_Chain_View;
with Desktop_Backdrop_Style;
with Desktop_Wallpaper_Catalog;
with CuBit.Display_Layouts;
with CuBit.Output_Modes;
with CuBit.Output_Discovery;
with Time_Zones;

--  Desktop-owned appearance, display, date & time and monitor pages. No IPC
--  handlers or file authority. The time-zone list is the bundled IANA
--  database (Time_Zones), so Settings can only store a zone the clock
--  service knows; likewise the wallpaper list is the wallpaper catalog
--  (Desktop_Wallpaper_Catalog), one row per wallpaper whatever their number,
--  so Settings can only store a wallpaper the desktop can show. Uses shared
--  toolkit drawing/hit semantics, separate from compositor state.
package Desktop_Settings is
   type Control is (None, Appearance_Tab, Displays_Tab, Input_Tab, Date_Time_Tab, Power_Tab, Security_Tab, Snapshots_Tab,
                    Light, Dark, Slate, Ocean,
                    Wallpaper_List,
                    Fill, Fit, Center, Apply, Revert, Make_Primary, Scale_Down, Scale_Up, Scale_Auto,
                    Mode_Extend, Mode_Mirror,
                    Subtab_Arrange, Subtab_Modes, Select_Disp_1, Select_Disp_2,
                    Forget_Scene, Disp_Retrain, Disp_Toggle_Power,
                    Zone_List, Location_Input, Location_Set, Auto_TZ_Off, Auto_TZ_On,
                    Locale_Prev, Locale_Next, Keyboard_Prev, Keyboard_Next, Mode_List,
                    Keep_Mode, Revert_Mode, Pair_OS_Seal, Init_Builder_Key, Toggle_Trust_Details,
                    Profile_Efficiency, Profile_Balanced, Profile_Performance,
                    Mouse_Sens_Down, Mouse_Sens_Up, Scroll_Standard, Scroll_Inverted,
                    Touchpad_Sens_Down, Touchpad_Sens_Up, Two_Finger_Off, Two_Finger_On,
                    Key_Repeat_Off, Key_Repeat_On, Repeat_Delay_Down, Repeat_Delay_Up,
                    Repeat_Rate_Down, Repeat_Rate_Up,
                    Snap_List,
                    Snap_Keep, Snap_Revert_Try,
                    Snap_Record, Snap_Rollback, Snap_Try, Snap_Switch,
                    Snap_Star, Snap_Export, Snap_GC);
   subtype Tab_Control is Control range Appearance_Tab .. Snapshots_Tab;
   type Page is (Appearance, Displays, Input, Date_Time, Power, Security, Snapshots);
   type Displays_Subtab is (Arrange_Tab, Monitor_Subtab);
   type Display_Action is
     (Disp_No_Action,
      Disp_Action_Select_Target,
      Disp_Action_Forget_Scene,
      Disp_Action_Retrain_Link,
      Disp_Action_Power_Off,
      Disp_Action_Power_On);
   --  The Appearance page's wallpaper list: a row per catalog wallpaper
   --  (Desktop_Wallpaper_Catalog.Count of them), labelled from the catalog.
   subtype Wallpaper_Row is Desktop_Wallpaper_Catalog.Wallpaper_Count;
   function Wallpaper_Rows return Wallpaper_Row renames Desktop_Wallpaper_Catalog.Count;
   function Wallpaper_Label (Row : Desktop_Wallpaper_Catalog.Wallpaper_Index) return String
     renames Desktop_Wallpaper_Catalog.Label;
   --  The Monitor page (DISP-005/016): what the primary output's monitor
   --  says (EDID through display.svc) and its modes with the GPU's verdict,
   --  sorted (CuBit.Output_Modes.Before) under an Auto row (the driver's
   --  best admitted mode). Admitted rows can be chosen and applied; refused
   --  rows stay visible with their reason. Desktop fills it when Settings
   --  opens and after every mode change, and runs the switch and its
   --  "Keep this display mode?" question (Desktop_Mode_Trial).
   Monitor_Text_Length : constant := 96;
   type Monitor_Line is record
      Text : String (1 .. Monitor_Text_Length) := [others => ' '];
      Length : Natural range 0 .. Monitor_Text_Length := 0;
      Available : Boolean := False;
   end record;
   function Line_Of (Text : String; Available : Boolean := False) return Monitor_Line;
   type Monitor_Modes is array (Positive range <>) of CuBit.Output_Modes.Listed_Mode;
   type Monitor_Mode_List is access Monitor_Modes;
   procedure Free (Modes : in out Monitor_Mode_List);
   --  A row of the mode list: Auto_Row, then the modes from 1.
   subtype Mode_Row is Natural;
   Auto_Row : constant Mode_Row := 0;
   --  DISP-009/010: monitors attached to outputs no pipe drives
   --  (CuBit.Output_Discovery.Connected_Not_Lit), shown as rows of their
   --  own ("Also connected, not in use") on the Displays and Monitor pages:
   --  the connector, the EDID monitor name, its size and its best mode,
   --  e.g. "HDMI | DELL U2720Q | 600 x 340 mm | best 3840 x 2160". They are
   --  named only: lighting one is DISP-010, so nothing on the page selects
   --  them.
   Attached_Lines : constant := 2;
   subtype Attached_Count is Natural range 0 .. Attached_Lines;
   type Attached_Monitor is record
      Connector, Name, Size, Best : Monitor_Line;
   end record;
   type Attached_Array is array (1 .. Attached_Lines) of Attached_Monitor;
   --  The row for Item (Connected_Not_Lit), Name its EDID monitor name
   --  ("" when it has none; fields it does not state stay empty).
   function Describe_Attached (Item : CuBit.Output_Discovery.Description; Name : String) return Attached_Monitor;
   type Monitor_Info is record
      Summary, Detail : Monitor_Line;
      Attached : Attached_Array;
      Attached_Used : Attached_Count := 0;
      --  Sorted; null when the output lists no modes.
      Modes : Monitor_Mode_List;
      --  The monitor has an EDID identity, so a choice can be saved for it.
      Identified : Boolean := False;
      --  The saved choice: Auto, or the row of the saved mode (Auto_Row
      --  also when the saved mode is no longer listed).
      Saved_Auto : Boolean := True;
      Saved_Row : Mode_Row := Auto_Row;
   end record;
   --  The outcome of the last Apply on the Monitor page.
   type Mode_Status is
     (Mode_Ready, Mode_Switching, Mode_Refused, Mode_Kept, Mode_Saved_Session_Only,
      Mode_Reverted, Mode_Timed_Out);
   --  The answer to "Keep this display mode?", taken by Desktop.
   type Trial_Response is (No_Response, Keep_Response, Revert_Response);
   --  The Input page: mouse & touchpad sensitivity, scroll direction,
   --  two-finger touchpad scrolling, and keyboard auto-repeat.
   Sensitivity_Min      : constant := 25;
   Sensitivity_Max      : constant := 300;
   Sensitivity_Step     : constant := 25;
   Sensitivity_Default  : constant := 100;
   subtype Sensitivity_Percent is Natural range Sensitivity_Min .. Sensitivity_Max;

   Repeat_Delay_Min     : constant := 150;
   Repeat_Delay_Max     : constant := 1500;
   Repeat_Delay_Step    : constant := 50;
   Repeat_Delay_Default : constant := 500;
   subtype Repeat_Delay_Ms is Natural range Repeat_Delay_Min .. Repeat_Delay_Max;

   Repeat_Rate_Min      : constant := 5;
   Repeat_Rate_Max      : constant := 60;
   Repeat_Rate_Step     : constant := 5;
   Repeat_Rate_Default  : constant := 30;
   subtype Repeat_Rate_Hz is Natural range Repeat_Rate_Min .. Repeat_Rate_Max;

   type Input_Preferences is record
      Mouse_Sensitivity    : Sensitivity_Percent := Sensitivity_Default;
      Touchpad_Sensitivity : Sensitivity_Percent := Sensitivity_Default;
      Invert_Scroll        : Boolean := False;
      Two_Finger_Scroll    : Boolean := True;
      Key_Repeat_Enabled   : Boolean := True;
      Key_Repeat_Delay_Ms  : Repeat_Delay_Ms := Repeat_Delay_Default;
      Key_Repeat_Rate_Hz   : Repeat_Rate_Hz := Repeat_Rate_Default;
   end record;

   --  The Power page (PWR-002): CPU performance profile (Efficiency, Balanced,
   --  Performance) and live HWP/turbo/frequency telemetry from power.svc.
   type Power_Profile is (Efficiency, Balanced, Performance);
   type Power_Save_Status is (Power_Unchanged, Power_Applied, Power_Unavailable, Power_Rejected);
   type Power_Info is record
      Available          : Boolean := False;
      HWP_Supported      : Boolean := False;
      HWP_Active         : Boolean := False;
      EPP_Supported      : Boolean := False;
      Turbo_Supported    : Boolean := False;
      Turbo_Enabled      : Boolean := False;
      APERF_MPERF_Active : Boolean := False;
      Active_Profile     : Power_Profile := Balanced;
      Min_MHz            : Natural := 0;
      Base_MHz           : Natural := 0;
      Max_MHz            : Natural := 0;
      Effective_MHz      : Natural := 0;
      Online_CPUs        : Natural := 0;
      Source_Summary     : Monitor_Line;
   end record;

   --  Saved_In_Config: Config holds the value, which every page says lasts
   --  until reboot: Config's scalar settings are volatile on every image
   --  (only typed Config objects reach its storage worker; CFG-002).
   type Save_Status is (Unchanged, Saved_In_Config, Session_Only, Rejected, Scale_Rejected);
   type Diagram_Transform is record
      X, Y : Integer := 0;
      Logical_X, Logical_Y : Integer := 0;
      Divisor : Positive := 1;
   end record;
   --  System Snapshots page state (thin IPC data populated by Desktop from
   --  snapshots.svc; no IPC or filesystem authority in Desktop_Settings).
   Max_Snap_Rows : constant := 24;
   Snap_Row_Length : constant := 72;
   subtype Snap_Row_Count is Natural range 0 .. Max_Snap_Rows;
   subtype Snap_Row_Index is Positive range 1 .. Max_Snap_Rows;
   type Snap_Row is record
      Number : Natural := 0;
      Text   : String (1 .. Snap_Row_Length) := [others => ' '];
      Length : Natural range 0 .. Snap_Row_Length := 0;
   end record;
   type Snap_Row_Array is array (Snap_Row_Index) of Snap_Row;

   Max_Snap_Detail_Lines : constant := 8;
   Snap_Detail_Length : constant := 80;
   subtype Snap_Detail_Count is Natural range 0 .. Max_Snap_Detail_Lines;
   type Snap_Detail_Line is record
      Text   : String (1 .. Snap_Detail_Length) := [others => ' '];
      Length : Natural range 0 .. Snap_Detail_Length := 0;
   end record;
   type Snap_Detail_Array is array (1 .. Max_Snap_Detail_Lines) of Snap_Detail_Line;

   type Snapshot_Action is
     (Snap_No_Action, Snap_Action_Refresh, Snap_Action_Select,
      Snap_Action_Record, Snap_Action_Rollback, Snap_Action_Try, Snap_Action_Switch,
      Snap_Action_Keep, Snap_Action_Revert_Try,
      Snap_Action_Star, Snap_Action_Export, Snap_Action_GC);

   type Security_Action is (Sec_No_Action, Sec_Pair_OS_Seal, Sec_Init_Builder_Key);

   --  Where the lists were laid out last (Place): their heights, and the
   --  width of the mode list's status column (its reasons wrap there), so
   --  keys page by the rows actually visible. Zero: not placed yet; the
   --  lists then show their least row counts.
   type List_Places is record
      Zone_Height, Mode_Height, Wallpaper_Width, Wallpaper_Height, Snap_Height, Status_Width : Natural := 0;
   end record;
   type State is record
      Current_Page : Page := Appearance;
      Pending : CuBit.Appearance.Preferences := CuBit.Appearance.Default;
      Applied : CuBit.Appearance.Preferences := CuBit.Appearance.Default;
      Hovered, Pressed : Control := None;
      Focused : Control := Light;
      --  The first row the wallpaper list shows.
      Wallpaper_Top : Desktop_Wallpaper_Catalog.Wallpaper_Index := 1;
      Status : Save_Status := Unchanged;
      Pending_Layout, Applied_Layout, Drag_Original : CuBit.Display_Layouts.Layout;
      Pending_Primary, Applied_Primary : CuBit.Display_Layouts.Named_Display_ID := 1;
      Selected : CuBit.Display_Layouts.Viewport_Count := 0;
      Dragging : Boolean := False;
      Drag_X, Drag_Y : Integer := 0;
      Transform : Diagram_Transform;
      Layout_Status : Save_Status := Unchanged;
      --  The display scale follows each output's size (desktop.display.scale
      --  = Auto) until the user picks one with Scale_Down / Scale_Up.
      Pending_Auto, Applied_Auto : Boolean := True;
      --  Multi-display topology (Extend vs hardware Mirror) when a secondary
      --  monitor is connected, plus unified Displays sub-tab & scene memory.
      Displays_Sub : Displays_Subtab := Arrange_Tab;
      Monitor_Target : Positive range 1 .. 2 := 1;
      Has_Secondary_Monitor : Boolean := False;
      Pending_Mirror, Applied_Mirror : Boolean := False;
      External_Powered_Off : Boolean := False;
      Scene_Saved : Boolean := False;
      Scene_In_Config : Boolean := False;
      Scene_Summary : Monitor_Line;
      Pending_Display_Action : Display_Action := Disp_No_Action;
      --  clock.time-zone & system.location: chosen location, auto-TZ policy,
      --  IANA time zone, and language/keyboard.
      Pending_Location, Applied_Location   : CuBit.Location.Location_Record := CuBit.Location.Default_Location;
      Pending_Auto_TZ, Applied_Auto_TZ     : Boolean := True;
      Location_Query                       : String (1 .. 32) := [others => ' '];
      Location_Query_Len                   : Natural range 0 .. 32 := 0;
      Location_Feedback                    : Monitor_Line;
      Pending_Zone, Applied_Zone, Zone_Top : Time_Zones.Time_Zone := Time_Zones.Zone_UTC;
      Pending_Locale, Applied_Locale       : CuBit.Locale.Locale_ID := CuBit.Locale.Default_Locale;
      Pending_Keyboard, Applied_Keyboard   : CuBit.Locale.Keyboard_Layout := CuBit.Locale.Default_Keyboard;
      Zone_Status : Save_Status := Unchanged;
      Monitor_View : Monitor_Info;
      --  The chosen row and the first row the mode list shows.
      Mode_Choice, Mode_Top : Mode_Row := Auto_Row;
      Monitor_Status : Mode_Status := Mode_Ready;
      --  A switch on trial: the question and its countdown (Desktop sets
      --  both), and the user's answer (Desktop takes it).
      Trial_Open : Boolean := False;
      Trial_Seconds : Natural := 0;
      Answer : Trial_Response := No_Response;
      --  Settings > Input: mouse, touchpad, scroll, and keyboard preferences.
      Pending_Input, Applied_Input : Input_Preferences := (others => <>);
      Input_Status : Save_Status := Unchanged;
      --  Settings > Power (PWR-002): pending/applied CPU profile and live status.
      Pending_Profile, Applied_Profile : Power_Profile := Balanced;
      Power_View : Power_Info;
      Power_Status : Power_Save_Status := Power_Unchanged;
      OS_Seal_Paired : Boolean := False;
      HWKey_Status : Monitor_Line;
      Builder_Key_Status : Monitor_Line;
      Trust_Chain : CuBit.UI.Trust_Chain_View.Chain_Model;
      Show_Trust_Details : Boolean := False;
      Pending_Security_Action : Security_Action := Sec_No_Action;
      --  System Snapshots view state (populated by Desktop via CuBit.Snapshot_Client).
      Snap_Available : Boolean := False;
      Snap_Control_Available : Boolean := False;
      Snap_Rows : Snap_Row_Array;
      Snap_Count : Snap_Row_Count := 0;
      Snap_Selected : Snap_Row_Count := 0;
      Snap_Top : Snap_Row_Index := 1;
      Snap_Current : Natural := 0;
      Snap_Try_Active : Boolean := False;
      Snap_Try_Seconds : Natural := 0;
      Snap_Detail_Title : Monitor_Line;
      Snap_Detail : Snap_Detail_Array;
      Snap_Detail_Used : Snap_Detail_Count := 0;
      Snap_Feedback : Monitor_Line;
      Pending_Snap_Action : Snapshot_Action := Snap_No_Action;
      --  Active scrollbar hover/press/drag state for Settings' scrollable lists.
      Scroll_Drag_List    : Control := None;
      Scroll_Drag_Offset  : Integer := 0;
      Scroll_Hover_List   : Control := None;
      Scroll_Hover_Part   : CuBit.UI.Scrollbar_Part := CuBit.UI.Scrollbar_None;
      Scroll_Pressed_List : Control := None;
      Scroll_Pressed_Part : CuBit.UI.Scrollbar_Part := CuBit.UI.Scrollbar_None;
      Gallery_Hover_Item  : Natural := 0;
      Places : List_Places;
   end record;
   procedure Set_Snapshots_List (View : in out State; Listing : String; Current : Natural);
   procedure Set_Snapshot_Detail (View : in out State; Title : String; Text : String);
   function Selected_Snapshot_Number (View : State) return Natural;
   procedure Open (View : out State; Current : CuBit.Appearance.Preferences;
                   Layout : CuBit.Display_Layouts.Layout;
                   Primary : CuBit.Display_Layouts.Named_Display_ID;
                   Auto_Scale : Boolean;
                   Zone : Time_Zones.Time_Zone);
   --  Replace the Monitor page's contents (freeing the previous mode list)
   --  and choose the saved row.
   procedure Set_Monitor (View : in out State; Info : Monitor_Info);
   --  Refresh the Input page's applied (and optionally pending) preferences.
   procedure Set_Input (View : in out State; Prefs : Input_Preferences; Sync_Pending : Boolean := True);
   --  Refresh the Power page's live telemetry. When Sync_Pending is True
   --  (e.g. on initial open or after Apply), Pending_Profile follows Info.
   procedure Set_Power (View : in out State; Info : Power_Info; Sync_Pending : Boolean := False);
   --  Switch Settings to a specific page (e.g. clicking the Deskbar CPU/RAM
   --  monitor opens directly to Power) and place keyboard focus on its tab.
   procedure Select_Page (View : in out State; Target : Page);
   --  Choose a listed row (Auto or an admitted mode) and scroll it into view.
   procedure Choose_Mode (View : in out State; Row : Mode_Row);
   --  The chosen row's mode (Mode_Choice /= Auto_Row and listed).
   function Chosen_Mode (View : State) return CuBit.Output_Modes.Listed_Mode
     with Pre => View.Monitor_View.Modes /= null and then View.Mode_Choice in View.Monitor_View.Modes'Range;
   -- Layout emits synchronous drawing operations. Every primitive is required:
   -- a physical-output renderer must not silently inherit a canvas pixel writer.
   -- Canvas carries logical bounds/clip; Render never dereferences its address.
   generic
      with procedure Fill_Rect
        (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Fill : CuBit.UI.Color);
      with procedure Stroke_Rect
        (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Light, Dark : CuBit.UI.Color);
      with procedure Fill_Vertical_Gradient
        (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; TopColor, BottomColor : CuBit.UI.Color);
      with procedure Draw_UI_Text
        (C : CuBit.UI.Canvas; X, Y : Natural; Text : String; FG, BG : CuBit.UI.Color);
      with procedure Draw_Button
        (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Colors : CuBit.UI.Theme;
         Style : CuBit.UI.Button_Style; Label : String);
      with procedure Draw_Tab
        (C : CuBit.UI.Canvas; R : CuBit.UI.Rect; Colors : CuBit.UI.Theme;
         Selected, Hot, Active : Boolean; Label : String;
         Orientation : CuBit.UI.Tab_Orientation := CuBit.UI.Horizontal);
      with procedure Paint_Wallpaper
        (C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect; Style : CuBit.Appearance.Preferences);
   procedure Render (View : State; C : CuBit.UI.Canvas; Window_Bounds : CuBit.UI.Rect);

   --  The window's layout (CuBit.UI.Boxes, UI-033): the smallest client
   --  area in which every page fits, measured from its content with the
   --  real UI font (the window's minimum size), and the size the pages
   --  prefer (the size it opens at).
   procedure Measure (View : State; Minimum, Natural_Size : out CuBit.UI.Boxes.Size);
   --  Where a control of the current page is in a window at Window_Bounds
   --  (empty when the page does not show it), and a list's visible Line
   --  (from 0, the top row shown): tests and the Desktop address widgets
   --  by identity, never by pixel constants.
   function Control_Bounds (View : State; Window_Bounds : CuBit.UI.Rect; Item : Control) return CuBit.UI.Rect;
   function Row_Bounds
     (View : State; Window_Bounds : CuBit.UI.Rect; List : Control; Line : Natural) return CuBit.UI.Rect
     with Pre => List in Zone_List | Mode_List | Wallpaper_List | Snap_List;
   --  Every part of the current page fits in a window at Window_Bounds.
   function Fits (View : State; Window_Bounds : CuBit.UI.Rect) return Boolean;
   --  Lay the window out at Window_Bounds and remember where its lists are
   --  (Pointer and Wheel do this themselves; Desktop calls it before Key).
   procedure Place (View : in out State; Window_Bounds : CuBit.UI.Rect);
   --  The rows a list shows from its top row at the last Place: Page Up,
   --  Page Down and the lists' Up and Down buttons move by this many.
   function Page_Rows (View : State; List : Control) return Positive
     with Pre => List in Zone_List | Mode_List | Wallpaper_List | Snap_List;
   --  UI-035: the mouse wheel at X, Y scrolls the list under the pointer
   --  (Wheel_Rows a notch, positive up), whether or not it has the focus;
   --  it never changes the choice.
   Wheel_Rows : constant := 3;
   procedure Wheel (View : in out State; Window_Bounds : CuBit.UI.Rect; X, Y : Natural; Notches : Integer);
   --  One line per widget of the current page, for tests that address
   --  widgets by identity: "Settings layout <NAME> <x> <y> <w> <h>" in
   --  the window's coordinates (Desktop: logical desktop coordinates), NAME
   --  a Control (e.g. DISPLAYS_TAB, APPLY) or a part: SIDEBAR, PAGE,
   --  PREVIEW, PREVIEW_WINDOW (the miniature window in the preview),
   --  DIAGRAM.
   generic
      with procedure Put (Line : String);
   procedure Publish_Layout (View : State; Window_Bounds : CuBit.UI.Rect);

   --  The software canvas rendering onto a CuBit.UI.Canvas (including HiDPI
   --  Desktop_Layer surfaces). Resolve_Backdrop resolves each wallpaper style
   --  for the live preview and gallery tiles.
   generic
      with procedure Resolve_Backdrop
        (Style : CuBit.Appearance.Preferences;
         Shown : out Desktop_Backdrop_Style.Backdrop);
   procedure Draw_Canvas (View : State; C : CuBit.UI.Canvas; Window_Bounds : CuBit.UI.Rect);
   --  The wallpaper row View.Pending selects (0: a solid colour, or none).
   function Chosen_Wallpaper (View : State) return Wallpaper_Row;
   --  Choose wallpaper Row (Pending shows it) and scroll it into view.
   procedure Choose_Wallpaper (View : in out State; Row : Desktop_Wallpaper_Catalog.Wallpaper_Index)
     with Pre => Row <= Wallpaper_Rows;
   procedure Set_Location
     (View    : in out State;
      Loc     : CuBit.Location.Location_Record;
      Auto_TZ : Boolean);

   procedure Apply_Detected_Location
     (View : in out State;
      Loc  : CuBit.Location.Location_Record);

   procedure Resolve_Pending_Location_Input (View : in out State);

   procedure Pointer
     (View : in out State; Bounds : CuBit.UI.Rect;
      Pointer : CuBit.UI.Pointer_State; Apply_Requested : out Boolean);
   procedure Key
     (View : in out State; Pressed : CuBit.Keys.Key; Backwards : Boolean;
      Apply_Requested : out Boolean);
end Desktop_Settings;
