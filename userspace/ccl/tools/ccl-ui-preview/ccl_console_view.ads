with Interfaces;
with CCL.Catalog;
with CCL.Catalog.Completion;
with CCL.Completions;
with CCL.DAG_Scheduler;
with CCL.IPC;
with CCL.IPC.Client;
with CCL.Language;
with CCL.Sessions;
with CCL.Interfaces.Console;
with CCL.Language.Views;
with CCL.Streams;
with CCL_IPC_Bindings;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Node_Graphs;
with CuBit.UI.Node_Graphs.Spatial;
with CuBit.UI.State;

--  The CCL console: a full-window REPL over CCL.Sessions. Platform-free, so
--  the native app, the Linux preview and tests drive the same state with the
--  same events and draw it onto any canvas. Evaluation, the transcript and
--  the session environment belong to CCL.Sessions; this package owns only
--  presentation: highlighting, the multi-line editor, completion, scrolling,
--  hover and the clickable regions of the last frame.
package CCL_Console_View is
   type Event_Kind is
     (No_Event, Text_Input, Backspace, Delete, Left, Right, Home, End_Key,
      Up, Down, Page_Up, Page_Down, Enter, Run, Tab, Complete, Escape,
      Select_All, Pointer_Move, Pointer_Down, Pointer_Drag, Pointer_Up,
      Wheel_Up, Wheel_Down,
      --  Lisp <-> BASIC: the whole transcript and the input switch notation.
      Toggle_Notation);
   type View_Event is record
      Kind : Event_Kind := No_Event;
      Character_Value : Character := ' ';
      X, Y : Natural := 0;
      Shift, Control : Boolean := False;
   end record;

   type View_State is limited private;
   procedure Initialize
     (State : out View_State; Catalog : CCL.Catalog.Interface_Catalog);
   --  The interfaces changed (programs.refresh): later entries, completion
   --  and the status line use Catalog.
   procedure Replace_Catalog (State : in out View_State; Catalog : CCL.Catalog.Interface_Catalog);

   --  Execute evaluates one entry (with the front end's grants and commands);
   --  Now_Ms times it. Redraw is set when the event changed what is shown.
   generic
      with procedure Execute
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result);
      with function Now_Ms return Interfaces.Unsigned_64;
   procedure Handle
     (State : in out View_State; Event : View_Event;
      Submitted, Redraw : out Boolean);

   --  Live cells. ":watch N" makes the newest entry re-run every N seconds
   --  (1 when omitted) and update in place; ":unwatch" stops every live
   --  cell, as does a click on a cell's LIVE mark. Only a plain expression
   --  is re-run (CCL.Sessions.Reevaluate_With_Values); the session's
   --  environment and history do not change.
   MAXIMUM_LIVE_CELLS : constant := 16;
   generic
      with procedure Reevaluate
        (Item : in out CCL.Sessions.Session; Index : CCL.Sessions.History_Index;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result; Reevaluated : out Boolean);
      with function Now_Ms return Interfaces.Unsigned_64;
   procedure Refresh (State : in out View_State; Redraw : out Boolean);
   --  Run Source (CCL source) as an entry of its own, as if typed, and make
   --  it live, re-running whenever stream elements arrive or a task
   --  completes (no period): the card a front end adds for each outlet and
   --  the outcome of a program an entry started
   --  (docs/ccl-launch-parameters.md, "Every outlet gets a card").
   generic
      with procedure Execute
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result);
      with function Now_Ms return Interfaces.Unsigned_64;
   procedure Follow (State : in out View_State; Source : String);

   --  Let the front end act on the session directly (resuming an entry
   --  that waited for a task, CCL.Sessions.Resume_With_Values); the
   --  transcript is drawn again when Act changed it.
   generic
      with procedure Act (Item : in out CCL.Sessions.Session; Changed : out Boolean);
   procedure Update_Session (State : in out View_State; Redraw : out Boolean);

   --  The newest entry's source (for a front end that follows what it
   --  started).
   function Latest_Source (State : View_State) return String;

   --  When Refresh next has work (absolute milliseconds), or 0 for none.
   function Next_Deadline (State : View_State) return Interfaces.Unsigned_64;
   --  Elements arrived on the session's streams: every live cell runs again
   --  at the next Refresh (once, however many arrived: reruns coalesce to
   --  the frame, and a slow cell never queues runs).
   procedure Note_Arrival (State : in out View_State);
   --  A watched filesystem path changed (from CCL_FS_Watches): mark only
   --  matching live Watch_FS_Path cells due at the next Refresh.
   procedure Note_FS_Change (State : in out View_State; Path : String);

   --  Hybrid Console <-> 2D Node-Graph <-> Live Streams Patchbay mode.
   function Graph_Mode (State : View_State) return Boolean;
   procedure Set_Graph_Mode (State : in out View_State; Enabled : Boolean);
   function Streams_Mode (State : View_State) return Boolean;
   procedure Set_Streams_Mode (State : in out View_State; Enabled : Boolean);
   function Graph_Zoom (State : View_State) return CuBit.UI.Node_Graphs.Zoom_Percent;
   procedure Tidy_Graph (State : in out View_State; Fit_View : Boolean := True);
   procedure Fit_Graph (State : in out View_State);
   procedure Zoom_Step (State : in out View_State; Delta_Percent : Integer);
   procedure Zoom_Reset (State : in out View_State);
   function Is_Stale (State : View_State; Index : Positive) return Boolean;
   function Can_Undo (State : View_State) return Boolean;
   procedure Undo_Last (State : in out View_State; Changed : out Boolean);
   procedure Delete_Selected (State : in out View_State; Changed : out Boolean);
   procedure Run_Selected (State : in out View_State; Changed : out Boolean);

   --  Multi-node selection & subgraph clipboard (shareable across sheets!).
   procedure Select_Node (State : in out View_State; Index : Positive; Extend : Boolean := False);
   procedure Select_Upstream (State : in out View_State);
   procedure Select_Downstream (State : in out View_State);
   procedure Select_All_Nodes (State : in out View_State);
   function Selected_Count (State : View_State) return Natural;
   function Active_Selected_Node (State : View_State) return CCL.Sessions.History_Count;

   type Boundary_Ref is record
      Old_ID    : Positive := 1;
      Old_Alias : String (1 .. CCL.Language.MAX_NAME_LENGTH) := [others => ' '];
      Alias_Len : Natural range 0 .. CCL.Language.MAX_NAME_LENGTH := 0;
      Type_Name : String (1 .. 64) := [others => ' '];
      Type_Len  : Natural range 0 .. 64 := 0;
   end record;
   type Boundary_Array is array (1 .. 16) of Boundary_Ref;
   type Copied_Node is record
      Old_ID    : Positive := 1;
      Alias     : String (1 .. CCL.Language.MAX_NAME_LENGTH) := [others => ' '];
      Alias_Len : Natural range 0 .. CCL.Language.MAX_NAME_LENGTH := 0;
      Source    : String (1 .. 512) := [others => ' '];
      Src_Len   : Natural range 0 .. 512 := 0;
      Rel_X     : Integer := 0;
      Rel_Y     : Integer := 0;
      Width     : Positive := 304;
      Height    : Positive := 124;
      Is_Input  : Boolean := False;
      Expanded  : Boolean := False;
   end record;
   type Copied_Node_Array is array (1 .. CCL.Sessions.Maximum_History) of Copied_Node;
   type Node_Clipboard is record
      Nodes          : Copied_Node_Array;
      Node_Count     : CCL.Sessions.History_Count := 0;
      Boundaries     : Boundary_Array;
      Boundary_Count : Natural range 0 .. 16 := 0;
      Origin_X       : Integer := 0;
      Origin_Y       : Integer := 0;
   end record;

   procedure Copy_Nodes
     (State              : in out View_State;
      Clip               : out Node_Clipboard;
      Include_Downstream : Boolean := False);

   generic
      with procedure Execute
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result);
      with function Now_Ms return Interfaces.Unsigned_64;
   procedure Paste_Nodes
     (State              : in out View_State;
      Clip               : Node_Clipboard;
      Rewire_To_Selected : Boolean := False;
      Pasted_Count       : out Natural);

   --  Human-readable, runnable .ccl Sheet Save & Open (preserves cell DAG,
   --  aliases, node positions/sizes, input flags, and Graph viewport).
   function Export_Sheet_File (State : View_State) return String;
   generic
      with procedure Execute
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result);
      with function Now_Ms return Interfaces.Unsigned_64;
   procedure Import_Sheet_File
     (State        : in out View_State;
      Text         : String;
      Loaded_Nodes : out Natural);

   --  The console as an object (console.*, interfaces/console.schema).
   --  Notation: how every cell's source and the input are written. Cells
   --  are converted, not re-run; what they computed does not change.
   function Notation (State : View_State) return CCL.Interfaces.Console.Notation;
   procedure Set_Notation (State : in out View_State; Value : CCL.Interfaces.Console.Notation);
   function Theme return CCL.Interfaces.Console.Theme;
   procedure Set_Theme (Value : CCL.Interfaces.Console.Theme);
   --  Cells, live cells and their runs, the newest and slowest cell's time
   --  (Streams is the host's to fill in).
   function Statistics (State : View_State) return CCL.Interfaces.Console.Statistics;
   --  Cell Index's source as the transcript shows it (after a Draw).
   function Cell_Source (State : View_State; Index : Positive) return String;
   --  Whether the session still binds the stream (CCL.Sessions.Holds_Stream).
   function Holds_Stream (State : View_State; Handle : CCL.Streams.Handle) return Boolean;
   --  How often the live cell at entry Index has re-run (0 if not live).
   function Live_Runs (State : View_State; Index : Positive) return Natural;

   procedure Draw
     (State : in out View_State; Canvas : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect);

   --  Smart partial-repair damage tracking: returns the tightest screen-space
   --  rectangle damaged since the last Take_Damage (empty if clean, full Bounds
   --  on resize/mode/theme/topology changes), and clears pending damage.
   function Take_Damage
     (State : in out View_State; Bounds : CuBit.UI.Rect) return CuBit.UI.Rect;
   procedure Invalidate_All (State : in out View_State);

   --  The newest entry's result, as the transcript shows it ("" if none).
   function Latest_Result (State : View_State) return String;
   --  The current input, for tests.
   function Input_Text (State : View_State) return String;

   --  Clipboard (docs/clipboard.md). A copy takes the input's selection as
   --  text; with no selection, the result card under the pointer, else the
   --  newest successful result, as a typed value: its type, its text form
   --  and its literal (the source that reads back as the same value).
   type Copy_Kind is (Nothing_To_Copy, Input_Selection, Typed_Result);
   function Copy_Source (State : View_State) return Copy_Kind;
   function Copy_Text (State : View_State) return String;
   function Copy_Type (State : View_State) return String;
   function Copy_Literal (State : View_State) return String;
   --  Remove the input's selection (after a cut was copied).
   procedure Delete_Selection (State : in out View_State; Changed : out Boolean);
   --  Insert pasted text (or a pasted literal) at the input's caret.
   procedure Insert_Pasted
     (State : in out View_State; Text : String; Changed : out Boolean);
   --  The pointer shape for the last pointer position.
   function Pointer_Style (State : View_State) return CuBit.UI.Pointer_Cursor_Style;

   --  What the last frame put on screen, so tests and automation act on
   --  what a person would see and click.
   type Region_Kind is
     (Entry_Source, Entry_Result, Entry_Name, Result_Type, Example, Input, Suggestion,
      Table_Cell, Table_Header, Live_Mark, Article_Link, Article_Page,
      Cell_Ref, Dep_Chip, Mode_Toggle, Run_Cell, Freeze_Cell,
      Graph_Zoom_In, Graph_Zoom_Out, Graph_Fit, Graph_Tidy, Graph_Add_Input,
      Node_Edit_Button, Node_Filter_Button, Col_Resize, Node_Resize, Node_Expand,
      Node_Delete, Graph_Undo);
   --  The Index-th region of a kind in the last frame (empty if none):
   --  entries count from the oldest shown, suggestions from the top.
   function Region
     (State : View_State; Kind : Region_Kind; Index : Positive) return CuBit.UI.Rect;
   --  The completion popup's suggestions ("" past the last).
   function Suggestions (State : View_State) return Natural;
   function Suggestion_Name (State : View_State; Index : Positive) return String;
private
   use CuBit.UI;

   Maximum_Examples : constant := 6;
   subtype Example_Index is Positive range 1 .. Maximum_Examples;

   --  Timing, original typed input, and stream-card expansion state, aligned
   --  with the session's history.
   Maximum_Raw_Input : constant := 512;
   Maximum_Filter_Text : constant := 64;
   Maximum_Table_Columns : constant := 8;
   type Table_Col_Widths is array (1 .. Maximum_Table_Columns) of Natural;
   type Entry_Meta is record
      Elapsed_Ms : Interfaces.Unsigned_64 := 0;
      Fuel_Used : CCL.Sessions.Fuel_Budget := 0;
      Live : Boolean := False;
      Frozen : Boolean := False;
      Stale : Boolean := False;
      Run_Requested : Boolean := False;
      Interval_Ms : Interfaces.Unsigned_64 := 0;
      Due_Ms : Interfaces.Unsigned_64 := 0;
      Runs : Natural := 0;
      Raw_Input : String (1 .. Maximum_Raw_Input) := [others => ' '];
      Raw_Length : Natural range 0 .. Maximum_Raw_Input := 0;
      Stream_Expanded : Boolean := False;
      --  Interactive Node-Graph & Rich Viewer state.
      Is_Input : Boolean := False;
      Table_Expanded : Boolean := True;
      Filter_Open : Boolean := False;
      Filter_Text : String (1 .. Maximum_Filter_Text) := [others => ' '];
      Filter_Length : Natural range 0 .. Maximum_Filter_Text := 0;
      Sort_Column : Natural range 0 .. Maximum_Table_Columns := 0;
      Sort_Descending : Boolean := False;
      Col_Widths : Table_Col_Widths := [others => 0];
      Graph_Pinned : Boolean := False;
      Size_Pinned : Boolean := False;
      Expanded : Boolean := False;
      Graph_X : Integer := 0;
      Graph_Y : Integer := 0;
      Graph_W : Positive := 290;
      Graph_H : Positive := 124;
      --  Per-cell Tabulate classification cache (invalidated on outcome change).
      Tab_Cache_Valid : Boolean := False;
      Is_Tab_Cached   : Boolean := False;
      Tab_Rows_Cached : Natural := 0;
   end record;
   type Meta_Array is array (CCL.Sessions.History_Index) of Entry_Meta;

   --  What a region of the last frame does under the pointer.
   type Hit_Kind is
     (No_Hit, Source_Hit, Result_Hit, Name_Hit, Badge_Hit, Example_Hit,
      Input_Hit, Completion_Hit, Cell_Hit, Header_Hit, Live_Hit, Stream_Toggle_Hit,
      Cell_Ref_Hit, Dep_Chip_Hit, Mode_Toggle_Hit, Run_Cell_Hit, Freeze_Cell_Hit, Graph_Node_Hit,
      Graph_Zoom_In_Hit, Graph_Zoom_Out_Hit, Graph_Zoom_Reset_Hit, Graph_Fit_Hit,
      Graph_Tidy_Hit, Graph_Add_Input_Hit,
      Node_Edit_Hit, Node_Input_Field_Hit, Node_Step_Dec_Hit, Node_Step_Inc_Hit,
      Node_Filter_Hit, Node_Table_Toggle_Hit, Node_Table_Header_Hit, Col_Resize_Hit,
      Node_Resize_Hit, Node_Expand_Hit, Node_Delete_Hit, Graph_Undo_Hit,
      Streams_Toggle_Hit, Stream_Node_Hit, Stream_Inlet_Hit, Stream_Outlet_Hit,
      Stream_Wire_Hit,
      Link_Hit,      --  an article's word: First .. Last, the word in the literal
      Page_Hit);     --  an article's next page
   type Hit_Section is (Sec_Header, Sec_Canvas, Sec_Dock, Sec_Overlay);
   type Hit is record
      Kind : Hit_Kind := No_Hit;
      Area : Rect := (others => 0);
      Item : Natural := 0;          --  history entry, example or suggestion
      First, Last : Natural := 0;   --  Name_Hit: the name within the source;
                                    --  Cell_Hit: the cell within the literal
      Column : Natural := 0;        --  Cell_Hit, Header_Hit: the field
   end record;
   --  An article's words are links: a thesaurus page holds a few hundred.
   Maximum_Hits : constant := 512;
   subtype Hit_Count is Natural range 0 .. Maximum_Hits;
   type Hit_Array is array (1 .. Maximum_Hits) of Hit;
   type Hit_Section_Array is array (1 .. Maximum_Hits) of Hit_Section;

   --  Completion candidates: host operations, then the language's own words.
   type Candidate_Origin is (Host_Candidate, Builtin_Candidate, Form_Candidate);
   type Candidate is record
      Suggestion : CCL.Catalog.Completion.Suggestion;
      Origin : Candidate_Origin := Host_Candidate;
   end record;
   Maximum_Candidates : constant := 10;
   subtype Candidate_Count is Natural range 0 .. Maximum_Candidates;
   type Candidate_Array is array (1 .. Maximum_Candidates) of Candidate;

   --  A cell's source as the current notation writes it, converted once.
   type Shown_Source is record
      Valid : Boolean := False;
      Into : CCL.Interfaces.Console.Notation := CCL.Interfaces.Console.Lisp;
      Source : String (1 .. CCL.Language.DEFAULT_SOURCE_ROOM) := [others => ' '];
      Source_Length : Natural range 0 .. CCL.Language.DEFAULT_SOURCE_ROOM := 0;
      Shown : CCL.Language.Views.Text;
   end record;
   type Shown_Array is array (CCL.Sessions.History_Index) of Shown_Source;

   --  The longest secret typed: a value for secrets.svc (an API key); a
   --  WPA2 passphrase is at most 63 (802.11 J.4.1).
   SECRET_CHARACTERS : constant := 256;
   --  Where a secret entry goes.
   type Secret_Target is (Wifi_Passphrase, Store_Secret);
   package DAG is new CCL.DAG_Scheduler
     (Maximum_Nodes => CCL.Sessions.Maximum_History,
      Maximum_Edges => CCL.Sessions.Maximum_History * CCL.Sessions.Maximum_Cell_Dependencies);
   package Node_Grid is new CuBit.UI.Node_Graphs.Spatial
     (Maximum_Nodes => CCL.Sessions.Maximum_History,
      Bucket_Count  => 64,
      Cell_Size     => 256,
      Maximum_Links => CCL.Sessions.Maximum_History * 6);
   type Selection_Flags is array (CCL.Sessions.History_Index) of Boolean;

   type Stream_Node_Pos is record
      Used   : Boolean := False;
      Name   : String (1 .. 64) := [others => ' '];
      Len    : Natural range 0 .. 64 := 0;
      Pinned : Boolean := False;
      X      : Integer := 0;
      Y      : Integer := 0;
      W      : Positive := 248;
      H      : Positive := 116;
   end record;
   type Stream_Pos_Array is
     array (1 .. CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS) of Stream_Node_Pos;

   type View_State is limited record
      Session : CCL.Sessions.Session;
      Meta : Meta_Array := [others => <>];
      Notation : CCL.Interfaces.Console.Notation := CCL.Interfaces.Console.Lisp;
      Shown : Shown_Array;
      Input : CuBit.UI.Editor.Edit_State;
      Draft : CuBit.UI.Editor.Edit_State;
      Recalled : CCL.Sessions.History_Count := 0;
      Visible_Interfaces : CCL.Catalog.Interface_Count := 0;
      --  Pixels scrolled up from the newest entry; 0 follows the newest.
      Scroll : Natural := 0;
      Scroll_Limit : Natural := 0;
      Scroll_UI : CuBit.UI.State.UI_State;
      Scroll_Controls : CuBit.UI.Controls.Control_Map;
      Scroll_Bounds : Rect := (others => 0);
      Scroll_Down : Boolean := False;
      Scroll_Pressed : Boolean := False;
      Scroll_Released : Boolean := False;
      Scroll_Active : Boolean := False;
      Page : Positive := 1;
      Columns : Positive := 80;        --  input columns in the last frame
      Hits : Hit_Array;
      Hit_Sections : Hit_Section_Array := [others => Sec_Canvas];
      Hit_Total : Hit_Count := 0;
      Pointer_X, Pointer_Y : Natural := 0;
      Pointer_Known : Boolean := False;
      Hovered : Hit_Count := 0;
      Selecting : Boolean := False;
      --  Hybrid 2D Node-Graph Canvas state (CuBit.UI.Node_Graphs toolkit).
      Graph_Mode : Boolean := False;
      Streams_Mode : Boolean := False;
      Graph_View : CuBit.UI.Node_Graphs.Viewport;
      Streams_View : CuBit.UI.Node_Graphs.Viewport;
      Graph_Bounds : Rect := (others => 0);
      Stream_Topology : CCL_IPC_Bindings.Stream_Topology;
      Stream_Topology_Ver : Interfaces.Unsigned_64 := Interfaces.Unsigned_64'Last;
      Stream_Nodes : Stream_Pos_Array := [others => <>];
      Drag_Stream_Node : Natural := 0;
      Wire_Dragging : Boolean := False;
      Wire_From_Slot : CCL.IPC.Client.Endpoint_Slot := 0;
      Wire_From_Port : CCL.IPC.Port_Index := 1;
      Wire_From_X : Integer := 0;
      Wire_From_Y : Integer := 0;
      Selected_Node : CCL.Sessions.History_Count := 0;
      Selected_Set  : Selection_Flags := [others => False];
      Drag_Node : CCL.Sessions.History_Count := 0;
      DAG_Index : DAG.Graph;
      Spatial_Index : Node_Grid.Grid;
      Drag_Offset_X : Integer := 0;
      Drag_Offset_Y : Integer := 0;
      Panning : Boolean := False;
      Pan_Start_X : Integer := 0;
      Pan_Start_Y : Integer := 0;
      --  Inline live node editor / filter editor state.
      Editing_Node : CCL.Sessions.History_Count := 0;
      Editing_Filter : Boolean := False;
      Node_Edit_Buf : String (1 .. 256) := [others => ' '];
      Node_Edit_Len : Natural range 0 .. 256 := 0;
      --  Interactive table column divider resize state.
      Resize_Item : CCL.Sessions.History_Count := 0;
      Resize_Col  : Natural range 0 .. Maximum_Table_Columns := 0;
      Resize_Start_X : Integer := 0;
      Resize_Start_W : Natural := 0;
      --  Interactive node window corner resize state.
      Resize_Node : CCL.Sessions.History_Count := 0;
      Node_Resize_Start_X : Integer := 0;
      Node_Resize_Start_Y : Integer := 0;
      Node_Resize_Orig_W : Positive := 290;
      Node_Resize_Orig_H : Positive := 124;
      --  Completion popup.
      Candidates : Candidate_Array;
      Candidate_Total : Candidate_Count := 0;
      Matches_Beyond : Boolean := False;
      Selected : Positive := 1;
      Popup_Open : Boolean := False;
      Prefix_Length : Natural := 0;
      --  Parameter help for the call around the caret.
      Signature : CCL.Catalog.Completion.Suggestion;
      Signature_Visible : Boolean := False;
      Signature_Origin : CCL.Completions.Origin := CCL.Completions.Host_Operation;
      --  A short message for the status line, until the next edit.
      Notice : String (1 .. 120) := [others => ' '];
      Notice_Length : Natural range 0 .. 120 := 0;
      --  Secret entry ((wifi.passphrase "ssid"), (secrets.set s)): what is
      --  typed is shown as stars, never enters the input or history, and
      --  goes to wifi.svc (CCL_Wifi.Store_Passphrase) or secrets.svc
      --  (CCL_Secrets.Store_Value) on Enter; Escape cancels.
      Secret_Entry : Boolean := False;
      Secret_For : Secret_Target := Wifi_Passphrase;
      Secret : String (1 .. SECRET_CHARACTERS) := [others => ' '];
      Secret_Length : Natural range 0 .. SECRET_CHARACTERS := 0;
      --  Smart partial-damage & layout cache state.
      Last_Bounds : Rect := (others => 0);
      Last_Header : Rect := (others => 0);
      Last_Transcript : Rect := (others => 0);
      Last_Dock : Rect := (others => 0);
      Last_Popup : Rect := (others => 0);
      Last_Tooltip : Rect := (others => 0);
      Pending_Damage : Rect := (others => 0);
      Damage_Full : Boolean := True;
      Layout_Dirty : Boolean := True;
      Last_Layout_Count : CCL.Sessions.History_Count := 0;
      Active_Section : Hit_Section := Sec_Canvas;
   end record;
end CCL_Console_View;
