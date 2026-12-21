with Interfaces;
with CuBit.UI;
with CuBit.UI.Boxes;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.Keys;
with CuBit.UI.Splits;
with CuBit.UI.State;
with Files_Limits;
with Files_Order;
with Clipboard_Text;
with Files_Keymaps;

--  CuBit Files' view (docs/files-app.md): two Commander-style panes over
--  the filesystem's request queue, drawn with the shared toolkit.
--  Platform-free: the native main (userspace/apps/files/main.adb) and the
--  hosted harness (tests/files-app) translate input into Events, call Pump
--  between frames to move I/O and incremental work along, and Render into
--  their canvas. Nothing here blocks: listing, sorting and filtering
--  arrive in pieces and the view shows each as it lands.
package Files_View is
   use Interfaces;
   package Controls renames CuBit.UI.Controls;

   --  Keys are the toolkit's (CuBit.Keys); they run commands through
   --  the keymaps (Files_Commands has the defaults). Key_Release: a key
   --  went up (the modifier reveal follows held modifiers).
   type Event_Kind is (Key_Event, Key_Release, Text_Event, Pointer_Event, Wheel, Resize);
   type Event is record
      Kind : Event_Kind := Key_Event;
      Key : CuBit.Keys.Key := CuBit.Keys.Unknown;
      Shift, Control, Alt : Boolean := False;
      Character_Value : Character := ' ';
      Action : Controls.Pointer_Action := Controls.Pointer_Move;
      X, Y : Natural := 0;
      --  Wheel: positive scrolls toward the top.
      Steps : Integer := 0;
      --  Monotonic milliseconds, for double clicks.
      Time_Ms : Unsigned_64 := 0;
      --  The secondary (right) button: context menus.
      Secondary : Boolean := False;
      --  The middle button: closes the tab under it.
      Middle : Boolean := False;
   end record;

   --  Panes left to right: any number up to MAXIMUM_PANES, each shown or
   --  hidden (single-pane mode hides the others).
   MAXIMUM_PANES : constant := 6;
   type Side is range 1 .. MAXIMUM_PANES;
   Left_Pane : constant Side := 1;
   Right_Pane : constant Side := 2;
   --  Tabs per pane.
   MAXIMUM_TABS : constant := 8;
   type Load_State is (Not_Started, Opening, Reading, Loaded, Failed);

   --  Control IDs (CuBit.UI.Controls), for the platform and tests.
   --  Each pane's IDs: PANE_IDS of them from PANE_ID_FIRST.
   PANE_ID_FIRST : constant Controls.Control_ID := 200;
   PANE_IDS : constant := 24;
   function Pane_ID (Pane : Side; Offset : Natural) return Controls.Control_ID is
     (PANE_ID_FIRST + (Natural (Pane) - 1) * PANE_IDS + Offset);
   function ROWS_ID (Pane : Side) return Controls.Control_ID is (Pane_ID (Pane, 0));
   function SCROLL_ID (Pane : Side) return Controls.Control_ID is (Pane_ID (Pane, 1));
   function PATH_ID (Pane : Side) return Controls.Control_ID is (Pane_ID (Pane, 2));
   function TABS_ID (Pane : Side) return Controls.Control_ID is (Pane_ID (Pane, 3));
   --  The column header's 2 * CuBit.UI.Tables.MAX_COLUMNS IDs.
   function COLUMNS_BASE (Pane : Side) return Controls.Control_ID is (Pane_ID (Pane, 4));
   DIVIDER_FIRST : constant Controls.Control_ID := 180;
   FUNCTION_KEY_FIRST : constant Controls.Control_ID := 60;
   TOOL_FIRST : constant Controls.Control_ID := 70;
   EJECT_TOOL_ID : constant Controls.Control_ID := 85;
   HELP_TOOLS_ID : constant Controls.Control_ID := 86;
   HELP_PLACES_ID : constant Controls.Control_ID := 87;
   SEARCH_ID : constant Controls.Control_ID := 90;
   DRAWER_ID : constant Controls.Control_ID := 91;
   DRAWER_EDGE_ID : constant Controls.Control_ID := 92;
   POPUP_BASE : constant Controls.Control_ID := 100;
   --  A prompt's buttons and its name-conflict policy buttons.
   DIALOG_FIRST : constant Controls.Control_ID := 110;
   POLICY_FIRST : constant Controls.Control_ID := 120;
   DIALOG_INPUT_ID : constant Controls.Control_ID := 126;
   ALIASES_LIST_ID : constant Controls.Control_ID := 127;

   --  The toolbar's buttons, left to right.
   type Tool is
     (Tool_Back, Tool_Forward, Tool_Up, Tool_Refresh, Tool_New_Folder, Tool_Copy, Tool_Move, Tool_Delete,
      Tool_Drawer, Tool_Columns, Tool_Viewer, Tool_New_Tab, Tool_Add_Pane, Tool_Single_Pane);
   function Tool_ID (Item : Tool) return Controls.Control_ID is (TOOL_FIRST + Tool'Pos (Item));

   type View_State is limited private;

   --  A shortcut the drawer offers after the places (a home folder): its
   --  caption, path and icon, declared by the platform after Initialize.
   --  The places themselves come from the service (Queue_List_Places).
   procedure Add_Place
     (State : in out View_State; Caption, Path : String; Picture : CuBit.UI.Icons.Icon := CuBit.UI.Icons.Drive);

   --  Capacity: entries one pane can list; Name_Bytes: their names' bytes.
   --  Both explicit (docs/files-app.md: no hidden limits).
   --  The places are the granted scopes whose volume is present
   --  (Queue_List_Places), in the manifest's order. Left_Path and
   --  Right_Path: the folders the panes showed last ("" for none), shown
   --  again only if they can still be opened; otherwise, and without one,
   --  a pane starts at the first place.
   procedure Initialize
     (State : out View_State; Capacity : Files_Limits.Entry_Capacity;
      Name_Bytes : Files_Limits.Arena_Capacity; Left_Path, Right_Path : String);

   --  Release the filesystem queue (handles still open are the service's
   --  to drop with the queue).
   procedure Close (State : in out View_State);

   --  The platform's monotonic clock (microseconds), given before Handle:
   --  what input starts (a listing, a message's lifetime) is timed from it,
   --  not from the last Pump.
   procedure Set_Clock (State : in out View_State; Now_Us : Unsigned_64);
   procedure Handle
     (State : in out View_State; Item : Event; Map : in out Controls.Control_Map; Redraw : out Boolean);
   procedure Render
     (State : in out View_State; C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect;
      UI : in out CuBit.UI.State.UI_State; Map : in out Controls.Control_Map);

   --  Between frames: reap the filesystem's answers, submit what follows,
   --  and do at most Budget units of sorting and filtering. Now_Us is a
   --  monotonic clock (microseconds) for the listing statistics. Busy: work
   --  for this thread remains (call again next frame, without waiting);
   --  otherwise wait for input, the service's wake or Next_Deadline_Us.
   --  Changed: the frame should be redrawn.
   procedure Pump
     (State : in out View_State; Budget : Files_Limits.Work_Budget; Now_Us : Unsigned_64;
      Busy, Changed : out Boolean);

   --  What changed since the last Take_Damage (the platform repaints only
   --  that); empty when nothing did.
   procedure Take_Damage (State : in out View_State; Area : out CuBit.UI.Rect);
   --  Damage the platform's pointer dispatch found (a retained control's
   --  action or face), repainted with the view's own.
   procedure Note_Damage (State : in out View_State; Area : CuBit.UI.Rect);
   --  The platform's frame and pump times, shown by F12's overlay.
   procedure Note_Frame (State : in out View_State; Render_Us, Pump_Us : Unsigned_64);
   --  The person asked to quit (F10).
   function Quit_Requested (State : View_State) return Boolean;

   --  When the view next needs Pump without input (a status message
   --  expires): monotonic microseconds, Unsigned_64'Last for never.
   function Next_Deadline_Us (State : View_State) return Unsigned_64;
   --  Requests are out: the platform waits for the service's wake (or its
   --  input, or the deadline) rather than polling.
   function Waiting_For_IO (State : View_State) return Boolean;

   --  Copy and paste (docs/clipboard.md). The platform owns the clipboard
   --  calls; the view says what to copy and takes what is pasted.
   --  What the selection is copied as: the entries' names, or their full
   --  paths. Either way a description only: a pasted path is opened again
   --  under the target's own grants, never with Files' rights.
   type Copy_Form is (Copy_Names, Copy_Paths);
   type Clipboard_Request is (No_Request, Request_Copy_Names, Request_Copy_Paths);
   --  A Copy item chosen from the context menu, taken once by the platform
   --  right after the Handle that chose it (the click is its gesture).
   procedure Take_Clipboard_Request (State : in out View_State; Request : out Clipboard_Request);
   --  The active pane's marked entries, or the entry under the cursor:
   --  Text gets one per line, Literal the CCL List-String of them
   --  (Clipboard_Text.String_List_Type). Count 0: nothing to copy.
   procedure Selection_Copy
     (State : View_State; Form : Copy_Form; Text, Literal : in out Clipboard_Text.Builder; Count : out Natural);
   --  A prompt is asking for a name (new folder, rename): a paste or copy
   --  goes to its text.
   function Prompt_Takes_Text (State : View_State) return Boolean;
   generic
      with procedure Process (Text : in out String; Length : in out Natural; Changed : out Boolean);
   procedure Edit_Prompt (State : in out View_State);

   --  What the view shows, for tests and the overlay.
   function Viewer_Open (State : View_State) return Boolean;
   function Viewer_Line (State : View_State; Line : Positive) return String;
   function Status_Message (State : View_State) return String;
   function Active (State : View_State) return Side;
   function Path (State : View_State; Pane : Side) return String;
   function Load (State : View_State; Pane : Side) return Load_State;
   --  Entries listed, and rows shown (the ".." row included).
   function Listed (State : View_State; Pane : Side) return Natural;
   function Rows (State : View_State; Pane : Side) return Natural;
   function Cursor_Row (State : View_State; Pane : Side) return Natural;
   function Top_Row (State : View_State; Pane : Side) return Natural;
   --  The name on a row ("..", or an entry's name).
   function Row_Name (State : View_State; Pane : Side; Row : Positive) return String;
   function Cursor_Name (State : View_State; Pane : Side) return String;
   function Marked_Count (State : View_State; Pane : Side) return Natural;
   function Is_Marked (State : View_State; Pane : Side; Row : Positive) return Boolean;
   function Filter_Text (State : View_State; Pane : Side) return String;
   function Rule (State : View_State; Pane : Side) return Files_Order.Sort_Rule;
   --  The pane has nothing more to do: listed, sorted, filtered.
   function Settled (State : View_State; Pane : Side) return Boolean;
   --  Microseconds from asking for the listing to its last entry.
   function Listing_Us (State : View_State; Pane : Side) return Unsigned_64;
   function Overlay_Shown (State : View_State) return Boolean;
   function Menu_Open (State : View_State) return Boolean;
   --  The open context menu's selected row (0 none) and depth.
   function Menu_Selected (State : View_State) return Natural;
   function Drawer_Open (State : View_State) return Boolean;
   --  The drawer's rows: captions ("" for none), for tests.
   function Drawer_Row (State : View_State; Row : Positive) return String;
   function Drawer_Row_Area (State : View_State; Row : Positive) return CuBit.UI.Rect;
   function Bookmarked (State : View_State; Pane : Side) return Boolean;
   --  CuBit HIG layout audit, cached CVIF isometric icons, and contextual help.
   type Layout_Tree_Access is access constant CuBit.UI.Boxes.Tree;
   function Active_Layout (State : View_State) return Layout_Tree_Access;
   function All_Icons_Loaded (State : View_State) return Boolean;
   function Help_Dialog_Open (State : View_State) return Boolean;
   procedure Open_Tools_Help (State : in out View_State);
   procedure Open_Places_Help (State : in out View_State);
   --  The pane's columns, by title: "Name|Size|Modified|".
   function Column_Titles (State : View_State; Pane : Side) return String;
   --  Panes open and shown; tabs of a pane and the current one.
   function Pane_Count (State : View_State) return Side;
   function Pane_Shown (State : View_State; Pane : Side) return Boolean;
   function Tab_Count (State : View_State; Pane : Side) return Natural;
   function Current_Tab (State : View_State; Pane : Side) return Natural;
   --  Tab K's close button (empty when the tab strip is hidden or narrow).
   function Tab_Close_Area (State : View_State; Pane : Side; K : Positive) return CuBit.UI.Rect;
   --  The pane's width from the last frame (for split tests).
   function Pane_Width (State : View_State; Pane : Side) return Natural;
   --  The function-key bar is shown (Toggle_Key_Bar: Ctrl+F12).
   function Keys_Shown (State : View_State) return Boolean;
   --  The key bar's cell for a function key (empty when hidden), the
   --  caption it shows and the width that caption and its keycap need.
   function Key_Cell (State : View_State; Key : CuBit.Keys.Key) return CuBit.UI.Rect;
   function Key_Cell_Caption (State : View_State; Key : CuBit.Keys.Key) return String;
   function Key_Cell_Needs (State : View_State; Key : CuBit.Keys.Key) return Natural;
   function Key_Bar_Rows (State : View_State) return Natural;
   --  The panes' keymap: a command's hint, and the user's remap of one of
   --  its chords (UI-052: dispatch and every hint follow).
   function Hint (State : View_State; Item : Files_Keymaps.Command) return CuBit.Keys.Chord;
   procedure Remap
     (State : in out View_State; Item : Files_Keymaps.Command; From, To : CuBit.Keys.Chord;
      Result : out Files_Keymaps.Map.Bind_Result);
   --  The open context menu's row hint (No_Chord for none), for tests.
   function Menu_Row_Hint (State : View_State; Row : Positive) return CuBit.Keys.Chord;
   --  The tooltip's shortcut, No_Chord for none.
   function Tooltip_Hint (State : View_State) return CuBit.Keys.Chord;
   --  The modifiers whose hints are revealed now (held past the delay).
   function Revealed (State : View_State) return CuBit.Keys.Modifier_Set;
   --  Toolbar button Item's reveal label is showing.
   function Tool_Revealed (State : View_State; Item : Tool) return Boolean;
   --  The active pane's volume space as the status line shows it ("" until known).
   function Volume_Space (State : View_State) return String;
   --  The tooltip showing, "" for none.
   function Tooltip_Text (State : View_State) return String;
private
   type Pane_State;
   type Pane_Access is access Pane_State;
   type Pane_Table is array (Side) of Pane_Access;
   type Shown_Table is array (Side) of Boolean;

   type View_State is limited record
      Panes : Pane_Table := [others => null];
      Count : Side := 2;
      Shown : Shown_Table := [others => True];
      --  The split's lengths (CuBit.UI.Splits), by shown pane.
      Shares : CuBit.UI.Splits.Weights := [others => 1];
      Current : Side := Left_Pane;
      Dirty : CuBit.UI.Rect := (others => 0);
      Bounds : CuBit.UI.Rect := (others => 0);
      Overlay : Boolean := False;
      Quit : Boolean := False;
      Last_Render_Us, Worst_Render_Us, Last_Pump_Us, Last_Work : Unsigned_64 := 0;
      Frames : Unsigned_64 := 0;
      --  The last row press, for double clicks.
      Last_Press_Ms : Unsigned_64 := 0;
      Last_Press_Row : Natural := 0;
      Last_Press_Side : Side := Left_Pane;
   end record;
end Files_View;
