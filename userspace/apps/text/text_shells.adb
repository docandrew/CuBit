with CuBit.UI_Metrics;
with CuBit.Appearance;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Context_Help;
with CuBit.UI.Editor;
with CuBit.UI.File_Dialogs;
with CuBit.UI.Keycaps;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Status_Lines;
with CuBit.Keys;
with CuBit.UI.Tooltips;
with Text_Cursors;
with Text_Icons;
with Text_Layout;
with Text_Modal;
with Text_Search;
with Text_Syntax;

package body Text_Shells is
   use Text_Commands;
   use Text_Documents;
   use type Text_Hosts.File_Status;
   use type CuBit.UI.Controls.Accessibility_Sink;
   use type CuBit.UI.Editor.Movement;
   use type CuBit.UI.File_Dialogs.Dialog_Action;
   use type CuBit.UI.File_Dialogs.Dialog_Mode;
   use type CuBit.UI.Message_Dialogs.Answer;
   use type Text_Syntax.Language;
   use type Text_Search.Options;

   package A11y renames CuBit.UI.Accessibility;
   package B renames CuBit.UI.Boxes;
   package BR renames CuBit.UI.Boxes.Render;
   package Controls renames CuBit.UI.Controls;
   package Dialogs renames CuBit.UI.File_Dialogs;
   package MD renames CuBit.UI.Message_Dialogs;
   package Menus renames CuBit.UI.Menus;
   package SL renames CuBit.UI.Status_Lines;
   package Tooltips renames CuBit.UI.Tooltips;
   package UI_Keys renames CuBit.Keys;

   --  The editor's chord as the toolkit's typed chord, for the menus' and
   --  tooltips' keycaps (CuBit.UI.Keycaps). The editor keeps its own key
   --  table until it moves onto CuBit.UI.Keymaps (UI-052, slice 2).
   function To_Keys (Pressed : Chord) return UI_Keys.Chord is
      function Key_Of (Item : Text_Commands.Key) return UI_Keys.Key is
        (case Item is
            when No_Key => UI_Keys.Unknown,
            when Key_A => UI_Keys.A, when Key_B => UI_Keys.B, when Key_C => UI_Keys.C, when Key_D => UI_Keys.D,
            when Key_E => UI_Keys.E, when Key_F => UI_Keys.F, when Key_G => UI_Keys.G, when Key_H => UI_Keys.H,
            when Key_I => UI_Keys.I, when Key_J => UI_Keys.J, when Key_K => UI_Keys.K, when Key_L => UI_Keys.L,
            when Key_M => UI_Keys.M, when Key_N => UI_Keys.N, when Key_O => UI_Keys.O, when Key_P => UI_Keys.P,
            when Key_Q => UI_Keys.Q, when Key_R => UI_Keys.R, when Key_S => UI_Keys.S, when Key_T => UI_Keys.T,
            when Key_U => UI_Keys.U, when Key_V => UI_Keys.V, when Key_W => UI_Keys.W, when Key_X => UI_Keys.X,
            when Key_Y => UI_Keys.Y, when Key_Z => UI_Keys.Z,
            when Key_0 => UI_Keys.Digit_0, when Key_1 => UI_Keys.Digit_1, when Key_2 => UI_Keys.Digit_2,
            when Key_3 => UI_Keys.Digit_3, when Key_4 => UI_Keys.Digit_4, when Key_5 => UI_Keys.Digit_5,
            when Key_6 => UI_Keys.Digit_6, when Key_7 => UI_Keys.Digit_7, when Key_8 => UI_Keys.Digit_8,
            when Key_9 => UI_Keys.Digit_9,
            when F1 => UI_Keys.F1, when F2 => UI_Keys.F2, when F3 => UI_Keys.F3, when F4 => UI_Keys.F4,
            when F5 => UI_Keys.F5, when F6 => UI_Keys.F6, when F7 => UI_Keys.F7, when F8 => UI_Keys.F8,
            when F9 => UI_Keys.F9, when F10 => UI_Keys.F10, when F11 => UI_Keys.F11, when F12 => UI_Keys.F12,
            when Up => UI_Keys.Up, when Down => UI_Keys.Down, when Left => UI_Keys.Left, when Right => UI_Keys.Right,
            when Home => UI_Keys.Home, when End_Key => UI_Keys.End_Key, when Page_Up => UI_Keys.Page_Up,
            when Page_Down => UI_Keys.Page_Down, when Enter => UI_Keys.Enter, when Escape => UI_Keys.Escape,
            when Backspace => UI_Keys.Backspace, when Delete => UI_Keys.Delete, when Tab => UI_Keys.Tab,
            when Insert_Key => UI_Keys.Insert, when Space => UI_Keys.Space, when Slash => UI_Keys.Slash,
            when Backslash => UI_Keys.Backslash, when Minus => UI_Keys.Minus, when Equals => UI_Keys.Equals,
            when Period => UI_Keys.Period, when Comma => UI_Keys.Comma, when Semicolon => UI_Keys.Semicolon,
            when Quote => UI_Keys.Apostrophe, when Left_Bracket => UI_Keys.Left_Bracket,
            when Right_Bracket => UI_Keys.Right_Bracket, when Grave => UI_Keys.Grave);
   begin
      return (Modifiers => [UI_Keys.Shift => Pressed.Shift, UI_Keys.Ctrl => Pressed.Control,
                            UI_Keys.Alt => Pressed.Alt, UI_Keys.Super => False],
              Pressed => Key_Of (Pressed.Item));
   end To_Keys;
   use type Menus.Text;

   --  Layout, in logical pixels.
   --  From the UI em (CuBit.UI_Metrics).
   package M renames CuBit.UI_Metrics;
   MENU_BAR_HEIGHT : constant := M.Menu_Bar_Height;
   MENU_ROW_HEIGHT : constant := M.Row_Height;
   MENU_MINIMUM_WIDTH : constant := 14 * M.Base_Em;
   MARGIN : constant := M.Space_S;
   TAB_HEIGHT : constant := M.Compact_Row_Height;
   MAXIMUM_TAB_WIDTH : constant := 14 * M.Base_Em;
   FIELD_HEIGHT : constant := M.Control_Height;
   FIND_FIELD_WIDTH : constant := 12 * M.Base_Em;
   PALETTE_WIDTH : constant := 45 * M.Base_Em;
   PALETTE_TOP : constant := 48;
   PALETTE_SHOWN : constant := 14;
   PALETTE_ROW_HEIGHT : constant := M.Compact_Row_Height;
   SPLIT_DIVIDER_WIDTH : constant := 7;
   PANE_HEADER_HEIGHT : constant := M.Dense_Row_Height;
   --  Work per pump.
   CHUNK_BYTES : constant := 1_048_576;
   CHUNKS_PER_PUMP : constant := 8;
   FIND_BUDGET : constant := 8 * 1_048_576;
   COUNT_BUDGET : constant := 8 * 1_048_576;
   HIGHLIGHT_BUDGET : constant := 8_192;
   PASTE_CAPACITY : constant := 16 * 1_048_576;
   MESSAGE_LIFETIME_US : constant := 6_000_000;
   --  The occurrence highlight follows the cursor once it rests this long.
   OCCURRENCE_REST_US : constant := 250_000;
   DOUBLE_CLICK_MS : constant := 400;
   DOUBLE_CLICK_SLOP : constant := 4;
   MICROSECONDS_PER_MILLISECOND : constant := 1_000;
   MAXIMUM_MESSAGE : constant := 240;
   MAXIMUM_PALETTE_ROWS : constant := 4_096;
   MAXIMUM_SYMBOLS : constant := 4_096;
   SYMBOL_SCAN_LINES : constant := 200_000;
   MAXIMUM_SYMBOL_NAME : constant := 80;
   FNV_OFFSET : constant Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
   FNV_PRIME : constant Unsigned_64 := 16#0000_0100_0000_01B3#;
   --  Control IDs (the menu bar reserves MENU_BASE .. MENU_BASE + 72).
   MENU_BASE : constant := 1;
   TOOL_BASE : constant := 100;
   HELP_ID : constant Controls.Control_ID := 120;
   EMPTY_NEW_ID : constant Controls.Control_ID := 121;
   EMPTY_OPEN_ID : constant Controls.Control_ID := 122;
   SPLIT_ID : constant Controls.Control_ID := 130;
   FIND_FIELD_ID : constant Controls.Control_ID := 140;
   REPLACE_FIELD_ID : constant Controls.Control_ID := 141;
   FIND_PREV_ID : constant Controls.Control_ID := 142;
   FIND_NEXT_ID : constant Controls.Control_ID := 143;
   FIND_CASE_ID : constant Controls.Control_ID := 144;
   FIND_WORD_ID : constant Controls.Control_ID := 145;
   FIND_REGEX_ID : constant Controls.Control_ID := 146;
   FIND_REPLACE_ONE_ID : constant Controls.Control_ID := 147;
   FIND_REPLACE_ALL_ID : constant Controls.Control_ID := 148;
   FIND_CLOSE_ID : constant Controls.Control_ID := 149;
   --  Layout-only Boxes node IDs (not registered in Control_Map).
   MENU_BAR_SLOT_ID : constant B.Widget_Id := 300;
   TOOLBAR_SLOT_ID : constant B.Widget_Id := 301;
   TABS_SLOT_ID : constant B.Widget_Id := 302;
   EDITOR_1_ID : constant B.Widget_Id := 303;
   EDITOR_2_ID : constant B.Widget_Id := 304;
   PANE_HEADER_1_ID : constant B.Widget_Id := 305;
   PANE_HEADER_2_ID : constant B.Widget_Id := 306;
   FIND_BAR_SLOT_ID : constant B.Widget_Id := 307;
   STATUS_SLOT_ID : constant B.Widget_Id := 308;

   type Tool is
     (Tool_New, Tool_Open, Tool_Save, Tool_Undo, Tool_Redo, Tool_Find, Tool_Palette, Tool_Split, Tool_Wrap,
      Tool_Minimap);
   Tool_Command : constant array (Tool) of Command :=
     [Tool_New => New_Document, Tool_Open => Open, Tool_Save => Save, Tool_Undo => Undo, Tool_Redo => Redo,
      Tool_Find => Find, Tool_Palette => Command_Palette, Tool_Split => Split_View, Tool_Wrap => Toggle_Wrap,
      Tool_Minimap => Toggle_Minimap];
   function Tool_ID (T : Tool) return Controls.Control_ID is (TOOL_BASE + Tool'Pos (T));

   --  The menu bar's text, made once from the command table (Text_Commands):
   --  captions, shortcuts from the default keymap, and a mnemonic per item
   --  (its caption's first letter not taken earlier in the same menu).
   type Command_Texts is array (Command) of Menus.Text;
   type Title_Texts is array (Menu_Name) of Menus.Text;
   type Command_Letters is array (Command) of Character;
   Captions : Command_Texts := [others => null];
   Titles : Title_Texts := [others => null];
   Mnemonics : Command_Letters := [others => ' '];
   Menu_Popup_Width : Positive := MENU_MINIMUM_WIDTH;

   type Tab is record
      Doc : Document_Access;
      Loading : Boolean := False;
      Loaded : Byte_Count := 0;
      Started_Us : Unsigned_64 := 0;
      Close_Armed : Boolean := False;
      --  Opened by Open_If_Present: a missing file closes it quietly.
      Quiet : Boolean := False;
   end record;
   type Tab_Array is array (Tab_Index) of Tab;

   type Palette_Mode is (Commands_Mode, Line_Mode, Anything_Mode, Open_Mode, Argument_Mode);
   type Focus_Kind is (Editor_Focus, Find_Focus, Replace_Focus);
   type Row_Kind is (Command_Row, Name_Row, Symbol_Row, Line_Row, Call_Row);
   type Palette_Entry is record
      Kind : Row_Kind := Command_Row;
      Item : Command := No_Command;
      Index : Natural := 0;   --  a granted name's index, a symbol's index, a line
      Score : Integer := 0;
   end record;
   type Palette_Array is array (1 .. MAXIMUM_PALETTE_ROWS) of Palette_Entry;
   type Symbol is record
      Line : Line_Number := 1;
      Name : String (1 .. MAXIMUM_SYMBOL_NAME) := [others => ' '];
      Length : Natural := 0;
   end record;
   type Symbol_Array is array (1 .. MAXIMUM_SYMBOLS) of Symbol;
   type Editor_Pair is array (1 .. 2) of Text_Editors.Editor_Access;
   type Area_Pair is array (1 .. 2) of Rect;
   type Save_Phase is (Idle, Writing, Committing);
   type String_Access is access String;

   type Shell_State is limited record
      --  How the last Open_If_Present ended (PWR-003 recovery copies), and
      --  the quiet tab of a missing copy, closed at the next Pump's start
      --  (never under a document reference the pump holds).
      Last_Probe : Probe_Result := No_Probe;
      Quiet_Close : Tab_Count := 0;
      Host : access Host_Type;
      Tab_List : Tab_Array;
      Count : Tab_Count := 0;
      Current : Tab_Count := 0;
      Editors : Editor_Pair := [others => null];
      Split_On : Boolean := False;
      Active : Positive range 1 .. 2 := 1;
      Dark : Boolean := False;
      Colors : Text_Editors.Palette;
      --  The toolkit theme Colors was made from (Follow_Theme).
      Theme_Seen : Theme;
      Edit_Bytes : Byte_Count := 0;
      Now : Unsigned_64 := 0;
      Bounds : Rect := (others => 0);
      Dirty : Rect := (others => 0);
      Everything : Boolean := True;
      Menu_Area, Popup_Area, Toolbar_Area, Tabs_Area, Find_Area, Status_Area, Palette_Area : Rect := (others => 0);
      Find_Box, Replace_Box : Rect := (others => 0);
      Editor_Areas : Area_Pair := [others => (others => 0)];
      Header_Areas : Area_Pair := [others => (others => 0)];
      Menu_Hash, Toolbar_Hash, Tabs_Hash, Status_Hash, Find_Hash, Palette_Hash : Unsigned_64 := 0;
      Drawn_Menu, Drawn_Toolbar, Drawn_Tabs, Drawn_Status, Drawn_Find, Drawn_Palette : Unsigned_64 := 1;
      --  The menu bar (from the command table), its state, and the frame's
      --  controls: menu titles and items, toolbar/find Boxes controls, tooltips,
      --  contextual help dialog, and cached CuBit Isometric CVIF icons.
      Layout : B.Tree (Capacity => 160, Text_Capacity => 4_096);
      UI_St : CuBit.UI.State.UI_State;
      Menu_Model : Menus.Model;
      Menu : Menus.Menu_State;
      Menu_Block_Release : Boolean := False;
      Map : Controls.Control_Map;
      A11y_Sink : Controls.Accessibility_Sink := null;
      Tips : aliased Tooltips.Tip_Table;
      Tip : Tooltips.Tooltip;
      Help_Dialog : aliased MD.Dialog;
      Help_Art : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : Controls.Control_ID := Controls.NO_CONTROL;
      Split_Pos : Natural := 0;
      Hot_Control : Controls.Control_ID := Controls.NO_CONTROL;
      Prepared : Boolean := False;
      Message : String (1 .. MAXIMUM_MESSAGE) := [others => ' '];
      Message_Length : Natural := 0;
      Message_Until : Unsigned_64 := 0;
      Quit : Boolean := False;
      --  Find.
      Find_Visible, Replace_Visible : Boolean := False;
      Focus : Focus_Kind := Editor_Focus;
      Find_Field, Replace_Field : CuBit.UI.Editor.Edit_State;
      Options : Text_Search.Options;
      Finding : Boolean := False;
      Find_Forward : Boolean := True;
      Match_Total : Natural := 0;
      Count_Done : Boolean := True;
      Search_Bad : Boolean := False;
      --  Palette.
      Palette_On : Boolean := False;
      Mode : Palette_Mode := Commands_Mode;
      Palette_Field : CuBit.UI.Editor.Edit_State;
      Pending : Command := No_Command;
      Rows : Palette_Array;
      Row_Count : Natural := 0;
      Selected : Natural := 0;
      Symbols : Symbol_Array;
      Symbol_Count : Natural := 0;
      --  File picker dialog (Open / Save As).
      File_Dialog : Dialogs.Dialog_State;
      Dialog_Dir : String (1 .. 512) := [others => ' '];
      Dialog_Dir_Len : Natural := 0;
      Dialog_Pointer_Down : Boolean := False;
      Dialog_Last_Click_Ms : Unsigned_64 := 0;
      Dialog_Last_X, Dialog_Last_Y : Natural := 0;
      --  Modal keys.
      Modal : Boolean := False;
      Modal_State : Text_Modal.State;
      Describe : Boolean := False;
      --  Pointer.
      Last_Press_Ms : Unsigned_64 := 0;
      Last_Press_X, Last_Press_Y : Natural := 0;
      Clicks : Positive := 1;
      Pressed_Editor : Natural := 0;
      --  Background work.
      Load_Tab : Tab_Count := 0;
      Save_Tab : Tab_Count := 0;
      Phase : Save_Phase := Idle;
      Frozen : Snapshot_Access;
      Save_Offset : Byte_Count := 0;
      Paste_Pending : Boolean := False;
      Occurrence_Due : Unsigned_64 := Unsigned_64'Last;
      Paste_Buffer : String_Access;
      Chunk : String_Access;
      --  Statistics.
      Last_Render_Us, Last_Pump_Us, Worst_Render_Us : Unsigned_64 := 0;
      Overlay : Boolean := False;
      Painted : Natural := 0;
   end record;

   function Mix (H : Unsigned_64; Text : String) return Unsigned_64 is
      Result : Unsigned_64 := H;
   begin
      for C of Text loop
         Result := (Result xor Unsigned_64 (Character'Pos (C))) * FNV_PRIME;
      end loop;
      return (Result xor Unsigned_64 (Text'Length)) * FNV_PRIME;
   end Mix;

   function Intersects (A, B : Rect) return Boolean is
     (not Is_Empty (A) and then not Is_Empty (B) and then A.x < B.x + B.w and then B.x < A.x + A.w
      and then A.y < B.y + B.h and then B.y < A.y + A.h);

   function Image (N : Long_Long_Integer) return String is
      Text : constant String := Long_Long_Integer'Image (N);
   begin
      return (if N < 0 then Text else Text (Text'First + 1 .. Text'Last));
   end Image;

   function Typed (Text : String) return Event is
      Result : Event := (Kind => Text_Event, others => <>);
   begin
      Result.Text (1 .. Text'Length) := Text;
      Result.Text_Length := Text'Length;
      return Result;
   end Typed;

   procedure Say (S : in out Shell_State; Text : String) is
      Length : constant Natural := Natural'Min (Text'Length, MAXIMUM_MESSAGE);
   begin
      S.Message (1 .. Length) := Text (Text'First .. Text'First + Length - 1);
      S.Message_Length := Length;
      S.Message_Until := S.Now + MESSAGE_LIFETIME_US;
   end Say;

   function Doc (S : Shell_State) return Document_Access is
     (if S.Current = 0 then null else S.Tab_List (S.Current).Doc);
   function Editor (S : Shell_State) return Text_Editors.Editor_Access is (S.Editors (S.Active));

   ---------------------------------------------------------------------------
   --  The menu bar: built from the command table, so the menus, the palette
   --  and the keys cannot disagree.

   --  Each item of menu M in order: by group, then in table order.
   generic
      with procedure Visit (Item : Command; Starts_Group : Boolean);
   procedure Each_Menu_Item (M : Menu_Name);
   procedure Each_Menu_Item (M : Menu_Name) is
      Any : Boolean := False;
   begin
      for G in Menu_Group loop
         declare
            First_In_Group : Boolean := True;
         begin
            for C in Real_Command loop
               if In_Menu (C) and then Menu_Of (C) = M and then Group_Of (C) = G then
                  Visit (C, Any and then First_In_Group);
                  Any := True;
                  First_In_Group := False;
               end if;
            end loop;
         end;
      end loop;
   end Each_Menu_Item;

   procedure Prepare_Menu_Texts is
      function Lower (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + Character'Pos ('a') - Character'Pos ('A'))
         else C);
      type Letter_Set is array (Character range 'a' .. 'z') of Boolean;
      Taken : Letter_Set;
      procedure Take (Item : Command; Starts_Group : Boolean) is
         pragma Unreferenced (Starts_Group);
         Text : constant String := Caption (Item);
      begin
         Captions (Item) := new String'(Text);
         for Ch of Text loop
            if Lower (Ch) in Letter_Set'Range and then not Taken (Lower (Ch)) then
               Taken (Lower (Ch)) := True;
               Mnemonics (Item) := Lower (Ch);
               exit;
            end if;
         end loop;
      end Take;
      procedure Take_All is new Each_Menu_Item (Take);
   begin
      if Titles (Menu_Name'First) /= null then
         return;
      end if;
      for M in Menu_Name loop
         Titles (M) := new String'(Menu_Title (M));
         Taken := [others => False];
         Take_All (M);
      end loop;
   end Prepare_Menu_Texts;

   ---------------------------------------------------------------------------
   --  Setup and tabs.

   function Build_Menus (S : Shell_State) return Menus.Model;

   procedure Initialize
     (S : in out Shell; Host : not null access Host_Type; Dark : Boolean; Edit_Bytes : Byte_Count)
   is
   begin
      S.State := new Shell_State;
      S.State.Host := Host;
      S.State.Edit_Bytes := Edit_Bytes;
      S.State.Editors (1) := Text_Editors.Create;
      S.State.Editors (2) := Text_Editors.Create;
      S.State.Paste_Buffer := new String (1 .. PASTE_CAPACITY);
      S.State.Chunk := new String (1 .. CHUNK_BYTES);
      Text_Icons.Ensure_Loaded;
      Prepare_Menu_Texts;
      Set_Dark (S, Dark);
      Menu_Popup_Width :=
        Positive'Max (MENU_MINIMUM_WIDTH, Menus.Required_Width (Build_Menus (S.State.all)));
   end Initialize;

   procedure Set_Dark (S : in out Shell; Dark : Boolean) is
   begin
      S.State.Dark := Dark;
      S.State.Colors := Text_Editors.Palette_For (Current_Theme, Dark);
      S.State.Theme_Seen := Current_Theme;
      S.State.Everything := True;
   end Set_Dark;

   procedure Follow_Theme (S : in out Shell) is
      Now : constant Theme := Current_Theme;
      --  Relative luminance weights (Rec. 709), per ten thousand.
      function Luma (C : Color) return Natural is
        (2126 * Natural (Interfaces.Shift_Right (C, 16) and 16#FF#) +
         7152 * Natural (Interfaces.Shift_Right (C, 8) and 16#FF#) +
         722 * Natural (C and 16#FF#));
   begin
      if Now /= S.State.Theme_Seen then
         Set_Dark (S, Luma (Now.field) < Luma (Now.text));
      end if;
   end Follow_Theme;

   procedure Show_Tab (S : in out Shell_State; T : Tab_Index) is
   begin
      S.Current := T;
      Text_Editors.Attach (S.Editors (1).all, S.Tab_List (T).Doc);
      Text_Editors.Attach (S.Editors (2).all, S.Tab_List (T).Doc);
      S.Active := 1;
      S.Everything := True;
   end Show_Tab;

   function Add_Tab (S : in out Shell_State; D : Document_Access) return Boolean is
   begin
      if S.Count >= MAXIMUM_TABS then
         Say (S, "Too many tabs: close one first");
         return False;
      end if;
      S.Count := S.Count + 1;
      S.Tab_List (S.Count) := (Doc => D, others => <>);
      Show_Tab (S, S.Count);
      return True;
   end Add_Tab;

   procedure New_State_Document (St : in out Shell_State; Name : String) is
      D : Document_Access := Create (Limits_For (0, St.Edit_Bytes), Name);
      Ok : Boolean;
   begin
      Begin_Load (D.all, 0);
      Load_Chunk (D.all, "", Ok);
      End_Load (D.all);
      if not Add_Tab (St, D) then
         Destroy (D);
      end if;
   end New_State_Document;

   procedure New_Document (S : in out Shell; Name : String := "New Document") is
   begin
      New_State_Document (S.State.all, Name);
   end New_Document;

   procedure Open_State (St : in out Shell_State; Name : String);

   procedure Open (S : in out Shell; Name : String) is
   begin
      Open_State (S.State.all, Name);
   end Open;

   procedure Open_If_Present (S : in out Shell; Name : String) is
      St : Shell_State renames S.State.all;
      Before : constant Tab_Count := St.Count;
   begin
      St.Last_Probe := Probing;
      Open_State (St, Name);
      if St.Load_Tab /= 0 and then St.Count > Before then
         St.Tab_List (St.Load_Tab).Quiet := True;
      elsif St.Count = Before then
         --  Refused at once (not granted, not found): nothing opened.
         St.Last_Probe := Missing;
      end if;
   end Open_If_Present;

   function Probe (S : Shell) return Probe_Result is (S.State.Last_Probe);

   procedure Open_State (St : in out Shell_State; Name : String) is
      Size : Byte_Count;
      Status : Text_Hosts.File_Status;
   begin
      if St.Load_Tab /= 0 then
         Say (St, "Still opening " & Display_Name (St.Host.all, Text_Documents.Name (St.Tab_List (St.Load_Tab).Doc.all)));
         return;
      end if;
      --  Already open: show it.
      for T in 1 .. St.Count loop
         if Text_Documents.Name (St.Tab_List (T).Doc.all) = Name then
            Show_Tab (St, T);
            return;
         end if;
      end loop;
      Start_Load (St.Host.all, Name, Size, Status);
      case Status is
         when Text_Hosts.Done | Text_Hosts.Pending => null;
         when Text_Hosts.Not_Granted => Say (St, Display_Name (St.Host.all, Name) & ": not granted"); return;
         when Text_Hosts.Not_Found => Say (St, Display_Name (St.Host.all, Name) & ": not found"); return;
         when Text_Hosts.Too_Large => Say (St, Display_Name (St.Host.all, Name) & ": too large"); return;
         when others => Say (St, Display_Name (St.Host.all, Name) & ": cannot open"); return;
      end case;
      declare
         D : Document_Access := Create (Limits_For (Size, St.Edit_Bytes), Name);
      begin
         Begin_Load (D.all, Size);
         if Add_Tab (St, D) then
            St.Load_Tab := St.Count;
            St.Tab_List (St.Count).Loading := True;
            St.Tab_List (St.Count).Started_Us := St.Now;
         else
            Destroy (D);
         end if;
      end;
   end Open_State;

   procedure Close_Tab (S : in out Shell_State; T : Tab_Index) is
   begin
      if S.Load_Tab = T or else S.Save_Tab = T then
         Say (S, "Busy: wait for the load or save to finish");
         return;
      end if;
      Destroy (S.Tab_List (T).Doc);
      if T < S.Count then
         S.Tab_List (T .. S.Count - 1) := S.Tab_List (T + 1 .. S.Count);
      end if;
      if S.Load_Tab > T then
         S.Load_Tab := S.Load_Tab - 1;
      end if;
      if S.Save_Tab > T then
         S.Save_Tab := S.Save_Tab - 1;
      end if;
      S.Count := S.Count - 1;
      if S.Count = 0 then
         S.Current := 0;
         Text_Editors.Attach (S.Editors (1).all, null);
         Text_Editors.Attach (S.Editors (2).all, null);
         S.Split_On := False;
      else
         Show_Tab (S, Natural'Min (T, S.Count));
      end if;
      S.Everything := True;
   end Close_Tab;

   procedure Set_Clock (S : in out Shell; Now_Us : Unsigned_64) is
   begin
      S.State.Now := Now_Us;
   end Set_Clock;

   ---------------------------------------------------------------------------
   --  Search state.

   function Field_Text (F : CuBit.UI.Editor.Edit_State) return String is (CuBit.UI.Editor.Content (F));

   procedure Apply_Search (S : in out Shell_State) is
      Status : Search_Status;
      D : constant Document_Access := Doc (S);
   begin
      if D = null then
         return;
      end if;
      Set_Search (D.all, Field_Text (S.Find_Field), S.Options, Status);
      S.Search_Bad := Status = Bad_Pattern;
      S.Match_Total := 0;
      S.Count_Done := Status /= Ready;
      S.Finding := False;
      Text_Editors.Invalidate (S.Editors (1).all);
      Text_Editors.Invalidate (S.Editors (2).all);
   end Apply_Search;

   procedure Run_Find (S : in out Shell_State; Forward : Boolean) is
      Status : Search_Status;
      D : constant Document_Access := Doc (S);
   begin
      if D = null then
         return;
      end if;
      if Search_Pattern (D.all) /= Field_Text (S.Find_Field) or else Search_Settings (D.all) /= S.Options then
         Apply_Search (S);
      end if;
      Find (D.all, Forward, FIND_BUDGET, Status);
      case Status is
         when Found =>
            S.Finding := False;
            Text_Editors.Reveal_Primary (Editor (S).all);
         when Searching =>
            S.Finding := True;
            S.Find_Forward := Forward;
         when Not_Found =>
            S.Finding := False;
            Say (S, "Not found: " & Field_Text (S.Find_Field));
         when Bad_Pattern =>
            Say (S, "Not a valid pattern");
         when others =>
            S.Finding := False;
      end case;
   end Run_Find;

   ---------------------------------------------------------------------------
   --  Palette.

   function Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   --  A fuzzy score: every query character in order (case-folded), more
   --  for runs and word starts; Integer'First when it does not match.
   function Score (Query, Text : String) return Integer is
      Q : Natural := Query'First;
      Result : Integer := 0;
      Previous_Match : Natural := 0;
   begin
      if Query'Length = 0 then
         return 0;
      end if;
      for I in Text'Range loop
         exit when Q > Query'Last;
         if Lower (Text (I)) = Lower (Query (Q)) then
            Result := Result + 1;
            if Previous_Match = I - 1 and then I > Text'First then
               Result := Result + 4;
            end if;
            if I = Text'First or else Text (I - 1) in ' ' | '-' | '.' | '_' | '/' then
               Result := Result + 6;
            end if;
            Previous_Match := I;
            Q := Q + 1;
         end if;
      end loop;
      return (if Q > Query'Last then Result - Text'Length / 16 else Integer'First);
   end Score;

   type Constant_String_Access is access constant String;
   type Word_List is array (Positive range <>) of Constant_String_Access;
   Ada_Words : constant Word_List :=
     [new String'("procedure "), new String'("function "), new String'("package body "), new String'("package "),
      new String'("type "), new String'("subtype "), new String'("task "), new String'("protected ")];
   Rust_Words : constant Word_List :=
     [new String'("pub fn "), new String'("fn "), new String'("struct "), new String'("pub struct "),
      new String'("enum "), new String'("trait "), new String'("impl ")];

   --  Exact, prefix and substring matches of the query in a name.
   function Name_Bonus (Query, Text : String) return Integer is
      function Same (A, B : String) return Boolean is
        (A'Length = B'Length and then (for all K in 0 .. A'Length - 1 => Lower (A (A'First + K)) = Lower (B (B'First + K))));
   begin
      if Same (Query, Text) then
         return 1_000;
      elsif Query'Length <= Text'Length and then Same (Query, Text (Text'First .. Text'First + Query'Length - 1)) then
         return 500;
      end if;
      for I in Text'First .. Text'Last - Query'Length + 1 loop
         if Same (Query, Text (I .. I + Query'Length - 1)) then
            return 200;
         end if;
      end loop;
      return 0;
   end Name_Bonus;

   --  Which characters of Text the query matched (as Score walks it).
   type Match_Marks is array (Positive range <>) of Boolean;
   function Matched (Query, Text : String) return Match_Marks is
      Result : Match_Marks (Text'Range) := [others => False];
      Q : Natural := Query'First;
   begin
      for I in Text'Range loop
         exit when Q > Query'Last;
         if Lower (Text (I)) = Lower (Query (Q)) then
            Result (I) := True;
            Q := Q + 1;
         end if;
      end loop;
      return (if Q > Query'Last then Result else [Text'Range => False]);
   end Matched;

   function Symbol_Text (S : Shell_State; K : Positive) return String is
     (S.Symbols (K).Name (1 .. S.Symbols (K).Length));

   procedure Collect_Symbols (S : in out Shell_State) is
      D : constant Document_Access := Doc (S);
      function Starts (Text, Word : String) return Boolean is
        (Text'Length > Word'Length and then Text (Text'First .. Text'First + Word'Length - 1) = Word);
      function Identifier_At (Text : String; From : Positive) return String is
         Stop : Natural := From - 1;
      begin
         while Stop < Text'Last and then (Text (Stop + 1) in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.'
                                          or else Character'Pos (Text (Stop + 1)) >= 16#80#)
         loop
            Stop := Stop + 1;
         end loop;
         return Text (From .. Stop);
      end Identifier_At;
      procedure Add (L : Line_Number; Name : String) is
      begin
         if Name'Length > 0 and then S.Symbol_Count < MAXIMUM_SYMBOLS then
            S.Symbol_Count := S.Symbol_Count + 1;
            S.Symbols (S.Symbol_Count).Line := L;
            S.Symbols (S.Symbol_Count).Length := Natural'Min (Name'Length, MAXIMUM_SYMBOL_NAME);
            S.Symbols (S.Symbol_Count).Name (1 .. S.Symbols (S.Symbol_Count).Length) :=
              Name (Name'First .. Name'First + S.Symbols (S.Symbol_Count).Length - 1);
         end if;
      end Add;
   begin
      S.Symbol_Count := 0;
      if D = null then
         return;
      end if;
      for L in 1 .. Line_Number'Min (Line_Total (D.all), SYMBOL_SCAN_LINES) loop
         declare
            Place : constant Segment_Place := Segment (D.all, L, 0);
            Raw : constant String := Slice (D.all, Place.First, Byte_Offset'Min (Place.Last, Place.First + 200));
            Indent : Natural := 0;
         begin
            while Indent < Raw'Length and then Raw (Raw'First + Indent) in ' ' | ASCII.HT loop
               Indent := Indent + 1;
            end loop;
            declare
               T : constant String := Raw (Raw'First + Indent .. Raw'Last);
            begin
               case Language (D.all) is
                  when Text_Syntax.Ada_Source =>
                     for Word of Ada_Words loop
                        if Starts (T, Word.all) then
                           Add (L, Word.all & Identifier_At (T, T'First + Word'Length));
                           exit;
                        end if;
                     end loop;
                  when Text_Syntax.Rust_Source =>
                     for Word of Rust_Words loop
                        if Starts (T, Word.all) then
                           Add (L, Word.all & Identifier_At (T, T'First + Word'Length));
                           exit;
                        end if;
                     end loop;
                  when Text_Syntax.C_Source =>
                     if Indent = 0 and then T'Length > 0 and then T (T'First) in 'a' .. 'z' | 'A' .. 'Z' | '_'
                       and then T (T'Last) /= ';'
                     then
                        for I in T'Range loop
                           if T (I) = '(' then
                              declare
                                 Start : Natural := I;
                              begin
                                 while Start > T'First and then T (Start - 1) in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' loop
                                    Start := Start - 1;
                                 end loop;
                                 if Start < I then
                                    Add (L, T (Start .. I - 1));
                                 end if;
                              end;
                              exit;
                           end if;
                        end loop;
                     end if;
                  when Text_Syntax.Markdown =>
                     if T'Length > 1 and then T (T'First) = '#' then
                        Add (L, T);
                     end if;
                  when Text_Syntax.CCL_Source =>
                     if Starts (T, "(define ") then
                        Add (L, Identifier_At (T, T'First + 8));
                     elsif Starts (T, "(setting """) then
                        declare
                           Stop : Natural := T'First + 10;
                        begin
                           while Stop < T'Last and then T (Stop + 1) /= '"' loop
                              Stop := Stop + 1;
                           end loop;
                           Add (L, T (T'First + 10 .. Stop));
                        end;
                     end if;
                  when Text_Syntax.Plain_Text => null;
               end case;
            end;
         end;
      end loop;
   end Collect_Symbols;

   procedure Filter_Palette (S : in out Shell_State) is
      Query : constant String := Field_Text (S.Palette_Field);
      procedure Add (Item : Palette_Entry) is
      begin
         if S.Row_Count < MAXIMUM_PALETTE_ROWS then
            S.Row_Count := S.Row_Count + 1;
            S.Rows (S.Row_Count) := Item;
         end if;
      end Add;
      Is_Call : constant Boolean :=
        Query'Length > 0 and then (Query (Query'First) = '(' or else
                                   (Query'Length > 5 and then Query (Query'First .. Query'First + 4) = "text."));
   begin
      S.Row_Count := 0;
      case S.Mode is
         when Commands_Mode =>
            if Is_Call then
               Add ((Kind => Call_Row, others => <>));
            end if;
            --  Commands a person looks for (Text_Commands.In_Palette): the
            --  fine-grained ones stay on their keys and CCL calls.
            for C in Real_Command loop
               if In_Palette (C) then
               declare
                  --  The name, or the description when the query is mostly runs
                  --  and word starts there (not letters scattered across it).
                  By_Name : constant Integer :=
                    (if Query'Length = 0 then 0 else Score (Query, Name (C)) + Name_Bonus (Query, Name (C)));
                  By_Text : constant Integer := Score (Query, Description (C));
                  Value : constant Integer :=
                    (if By_Name /= Integer'First then 2 * By_Name
                     elsif By_Text /= Integer'First and then By_Text >= 3 * Query'Length then By_Text
                     else Integer'First);
               begin
                  if Value /= Integer'First then
                     Add ((Kind => Command_Row, Item => C, Index => 0, Score => Value));
                  end if;
               end;
               end if;
            end loop;
         when Line_Mode | Argument_Mode =>
            null;
         when Anything_Mode =>
            if Query'Length > 0 and then Query (Query'First) = ':' then
               Add ((Kind => Line_Row, others => <>));
            elsif Query'Length > 0 and then Query (Query'First) = '@' then
               for K in 1 .. S.Symbol_Count loop
                  declare
                     Value : constant Integer := Score (Query (Query'First + 1 .. Query'Last), Symbol_Text (S, K));
                  begin
                     if Value /= Integer'First then
                        Add ((Kind => Symbol_Row, Item => No_Command, Index => K, Score => Value));
                     end if;
                  end;
               end loop;
            else
               for K in 1 .. Granted_Count (S.Host.all) loop
                  declare
                     Value : constant Integer := Score (Query, Granted_Name (S.Host.all, K));
                  begin
                     if Value /= Integer'First then
                        Add ((Kind => Name_Row, Item => No_Command, Index => K, Score => Value));
                     end if;
                  end;
               end loop;
            end if;
         when Open_Mode =>
            for K in 1 .. Granted_Count (S.Host.all) loop
               declare
                  Value : constant Integer := Score (Query, Granted_Name (S.Host.all, K));
               begin
                  if Value /= Integer'First then
                     Add ((Kind => Name_Row, Item => No_Command, Index => K, Score => Value));
                  end if;
               end;
            end loop;
      end case;
      --  Best first (stable insertion sort; a few hundred rows).
      if Query'Length > 0 then
         for I in 2 .. S.Row_Count loop
            declare
               Item : constant Palette_Entry := S.Rows (I);
               J : Natural := I - 1;
            begin
               while J >= 1 and then S.Rows (J).Score < Item.Score and then S.Rows (J).Kind /= Call_Row loop
                  S.Rows (J + 1) := S.Rows (J);
                  J := J - 1;
               end loop;
               S.Rows (J + 1) := Item;
            end;
         end loop;
      end if;
      S.Selected := (if S.Row_Count > 0 then 1 else 0);
   end Filter_Palette;

   procedure Open_Palette (S : in out Shell_State; Mode : Palette_Mode; Initial : String := "") is
      Accepted : Boolean;
   begin
      Menus.Dismiss (S.Menu);
      S.Palette_On := True;
      S.Mode := Mode;
      CuBit.UI.Editor.Initialize (S.Palette_Field, Initial, Accepted);
      if Mode = Anything_Mode then
         Collect_Symbols (S);
      end if;
      Filter_Palette (S);
   end Open_Palette;

   procedure Close_Palette (S : in out Shell_State) is
   begin
      S.Palette_On := False;
      S.Pending := No_Command;
      Text_Editors.Invalidate (S.Editors (1).all);
      Text_Editors.Invalidate (S.Editors (2).all);
   end Close_Palette;

   function Row_Text (S : Shell_State; Row : Positive) return String is
      E : constant Palette_Entry := S.Rows (Row);
   begin
      case E.Kind is
         when Command_Row =>
            return Description (E.Item) & "|" & Qualified_Name (E.Item) & "|" & Chord_Text (Binding (E.Item));
         when Name_Row => return Display_Name (S.Host.all, Granted_Name (S.Host.all, E.Index)) & "||";
         when Symbol_Row => return Symbol_Text (S, E.Index) & "|line" & Line_Number'Image (S.Symbols (E.Index).Line) & "|";
         when Line_Row => return "Go to line " & Field_Text (S.Palette_Field) & "||";
         when Call_Row => return "Run " & Field_Text (S.Palette_Field) & "|CCL call|";
      end case;
   end Row_Text;

   ---------------------------------------------------------------------------
   --  Menu state: what applies now, and the toggles' checkmarks.

   function Command_Enabled (S : Shell_State; Item : Command) return Boolean is
      D : constant Document_Access := Doc (S);
   begin
      if Needs_Document (Item) and then D = null then
         return False;
      end if;
      return (case Item is
                 when Undo => Can_Undo (D.all),
                 when Redo => Can_Redo (D.all),
                 when Save | Save_As => S.Phase = Idle and then not Loading (D.all),
                 when Next_Tab | Previous_Tab => S.Count > 1,
                 when Other_View => S.Split_On,
                 when others => True);
   end Command_Enabled;

   function Command_Checked (S : Shell_State; Item : Command) return Boolean is
     (case Item is
         when Split_View => S.Split_On,
         when Toggle_Wrap => Text_Editors.Wrap_On (Editor (S).all),
         when Toggle_Minimap => Text_Editors.Minimap_On (S.Editors (1).all),
         when Toggle_Modal => S.Modal,
         when Toggle_Overlay => S.Overlay,
         when Toggle_Theme => S.Dark,
         when others => False);

   function Build_Menus (S : Shell_State) return Menus.Model is
      Result : Menus.Model;
      procedure Add (Item : Command; Starts_Group : Boolean) is
         Parent : constant Positive := Menu_Name'Pos (Menu_Of (Item)) + 1;
      begin
         if Starts_Group and then Result.Item_Count < Menus.Max_Items then
            Result.Item_Count := Result.Item_Count + 1;
            Result.Items (Result.Item_Count) := (Parent => Parent, Separator => True, others => <>);
         end if;
         if Result.Item_Count < Menus.Max_Items then
            Result.Item_Count := Result.Item_Count + 1;
            Result.Items (Result.Item_Count) :=
              (Parent => Parent, Caption => Captions (Item), Hint => To_Keys (Binding (Item)),
               Mnemonic => Mnemonics (Item), Command => Command'Pos (Item),
               Enabled => Command_Enabled (S, Item),
               Checked => Is_Toggle (Item) and then Command_Checked (S, Item), Separator => False,
               Shade => CuBit.UI.Keycaps.Neutral);
         end if;
      end Add;
      procedure Add_All is new Each_Menu_Item (Add);
   begin
      for M in Menu_Name loop
         Result.Menu_Count := Result.Menu_Count + 1;
         Result.Menus (Result.Menu_Count) := (Caption => Titles (M), Mnemonic => Menu_Mnemonic (M));
         Add_All (M);
      end loop;
      return Result;
   end Build_Menus;

   --  The menus' look: which is open, the selected item, the hot title and
   --  every item's state.
   function Menu_Text (S : Shell_State) return String is
      Bits : String (1 .. S.Menu_Model.Item_Count) := [others => '-'];
   begin
      for K in Bits'Range loop
         Bits (K) := (if not S.Menu_Model.Items (K).Enabled then 'd'
                      elsif S.Menu_Model.Items (K).Checked then 'c' else 'e');
      end loop;
      return Natural'Image (Menus.Open_Menu (S.Menu)) & Natural'Image (Menus.Selected_Item (S.Menu))
        & Natural'Image (Menus.Hot_Title (S.Menu)) & Bits;
   end Menu_Text;

   function Popup_Of (S : Shell_State) return Rect is
     (Menus.Popup_Bounds (S.Menu, S.Menu_Model, S.Menu_Area, S.Bounds, Menu_Popup_Width, MENU_ROW_HEIGHT));

   --  Something drawn over the editors (the popup, a tooltip) changed:
   --  what was under Area repaints.
   procedure Uncover (S : in out Shell_State; Area : Rect) is
   begin
      if not Is_Empty (Area) then
         S.Dirty := Union_Rect (S.Dirty, Area);
         Text_Editors.Invalidate_Area (S.Editors (1).all, Area);
         Text_Editors.Invalidate_Area (S.Editors (2).all, Area);
      end if;
   end Uncover;

   procedure Close_Menu (S : in out Shell_State) is
   begin
      if Menus.Is_Open (S.Menu) then
         Uncover (S, S.Popup_Area);
         S.Dirty := Union_Rect (S.Dirty, S.Menu_Area);
      end if;
      Menus.Dismiss (S.Menu);
   end Close_Menu;

   ---------------------------------------------------------------------------
   --  Copy and paste.

   function Whole_Lines (D : Text_Documents.Document) return String is
      --  With no selection, copy and cut take the cursors' lines.
      Result_Length : Natural := 0;
   begin
      for K in 1 .. Selection_Count (D) loop
         declare
            L : constant Line_Number := Line_Of (D, Selection (D, K).Head);
         begin
            Result_Length := Result_Length + Natural (Line_Start (D, L + 1) - Line_Start (D, L))
              + (if L = Line_Total (D) then 1 else 0);
         end;
      end loop;
      declare
         Result : String (1 .. Result_Length);
         At_Index : Natural := 0;
      begin
         for K in 1 .. Selection_Count (D) loop
            declare
               L : constant Line_Number := Line_Of (D, Selection (D, K).Head);
               Part : constant String := Slice (D, Line_Start (D, L), Line_Start (D, L + 1));
            begin
               Result (At_Index + 1 .. At_Index + Part'Length) := Part;
               At_Index := At_Index + Part'Length;
               if L = Line_Total (D) then
                  At_Index := At_Index + 1;
                  Result (At_Index) := ASCII.LF;
               end if;
            end;
         end loop;
         return Result (1 .. At_Index);
      end;
   end Whole_Lines;

   function All_Empty (D : Text_Documents.Document) return Boolean is
     (for all K in 1 .. Selection_Count (D) => Text_Cursors.Is_Empty (Selection (D, K)));

   procedure Poll_Paste (S : in out Shell_State) is
      Length : Natural;
      Ready, Truncated : Boolean;
      D : constant Document_Access := Doc (S);
   begin
      if not S.Paste_Pending then
         return;
      end if;
      Poll_Paste (S.Host.all, S.Paste_Buffer.all, Length, Ready, Truncated);
      if Ready then
         S.Paste_Pending := False;
         if Truncated then
            Say (S, "Paste too large: only the first" & Natural'Image (PASTE_CAPACITY / 1_048_576) & " MiB");
         end if;
         if Dialogs.Is_Open (S.File_Dialog) and then Length > 0 then
            declare
               Line : String := S.Paste_Buffer (1 .. Natural'Min (Length, CuBit.UI.Editor.MAX_TEXT_LENGTH));
               procedure Paste_Name (Field : in out CuBit.UI.Editor.Edit_State; Changed : out Boolean) is
               begin
                  CuBit.UI.Editor.Insert (Field, Line, Changed);
               end Paste_Name;
               procedure Do_Paste is new Dialogs.Edit_Name (Paste_Name);
            begin
               for C of Line loop
                  if C in ASCII.LF | ASCII.CR then
                     C := ' ';
                  end if;
               end loop;
               Do_Paste (S.File_Dialog);
               S.Dirty := Union_Rect (S.Dirty, Dialogs.Bounds (S.File_Dialog, S.Bounds.w, S.Bounds.h));
            end;
         elsif D /= null and then Length > 0 then
            if S.Focus = Find_Focus or else S.Focus = Replace_Focus or else S.Palette_On then
               declare
                  Changed : Boolean;
                  Line : String := S.Paste_Buffer (1 .. Natural'Min (Length, CuBit.UI.Editor.MAX_TEXT_LENGTH));
               begin
                  for C of Line loop
                     if C in ASCII.LF | ASCII.CR then
                        C := ' ';
                     end if;
                  end loop;
                  if S.Palette_On then
                     CuBit.UI.Editor.Insert (S.Palette_Field, Line, Changed);
                     Filter_Palette (S);
                  elsif S.Focus = Find_Focus then
                     CuBit.UI.Editor.Insert (S.Find_Field, Line, Changed);
                     Apply_Search (S);
                  else
                     CuBit.UI.Editor.Insert (S.Replace_Field, Line, Changed);
                  end if;
               end;
            else
               Paste (D.all, S.Paste_Buffer (1 .. Length), S.Now);
               Text_Editors.Reveal_Primary (Editor (S).all);
            end if;
         end if;
      end if;
   end Poll_Paste;

   ---------------------------------------------------------------------------
   --  Saving.

   procedure Start_Save (S : in out Shell_State) is
      D : constant Document_Access := Doc (S);
      Status : Text_Hosts.File_Status;
   begin
      if D = null then
         return;
      elsif S.Phase /= Idle then
         Say (S, "Still saving");
         return;
      elsif Loading (D.all) then
         Say (S, "Still opening: save when it is in");
         return;
      end if;
      Start_Save (S.Host.all, Name (D.all), Status);
      case Status is
         when Text_Hosts.Done | Text_Hosts.Pending =>
            S.Frozen := Take_Snapshot (D.all);
            S.Save_Offset := 0;
            S.Save_Tab := S.Current;
            S.Phase := Writing;
         when Text_Hosts.Not_Granted => Say (S, Display_Name (S.Host.all, Name (D.all)) & ": not granted for writing");
         when Text_Hosts.Read_Only_Place => Say (S, Display_Name (S.Host.all, Name (D.all)) & ": read-only place");
         when others => Say (S, Display_Name (S.Host.all, Name (D.all)) & ": cannot save");
      end case;
   end Start_Save;

   procedure Pump_Save (S : in out Shell_State) is
      Status : Text_Hosts.File_Status := Text_Hosts.Done;
   begin
      case S.Phase is
         when Idle => null;
         when Writing =>
            declare
               D : constant Document_Access := S.Tab_List (S.Save_Tab).Doc;
               Total : constant Byte_Count := Snapshot_Length (S.Frozen.all);
            begin
               for Step in 1 .. CHUNKS_PER_PUMP loop
                  exit when S.Save_Offset >= Total;
                  declare
                     Take : constant Natural :=
                       Natural (Byte_Count'Min (Byte_Count'Min (CHUNK_BYTES, Byte_Count (Chunk_Limit (S.Host.all))),
                                                Total - S.Save_Offset));
                  begin
                     Read_Snapshot (D.all, S.Frozen.all, S.Save_Offset, S.Chunk (1 .. Take));
                     Save_Chunk (S.Host.all, S.Chunk (1 .. Take), Status);
                     --  Busy: the host took nothing; offer it again next pump.
                     exit when Status /= Text_Hosts.Done and then Status /= Text_Hosts.Pending;
                     S.Save_Offset := S.Save_Offset + Byte_Count (Take);
                  end;
               end loop;
               if Status = Text_Hosts.Busy then
                  Status := Text_Hosts.Pending;
               end if;
               if Status in Text_Hosts.Done | Text_Hosts.Pending and then S.Save_Offset >= Total then
                  Finish_Save (S.Host.all, Status);
                  S.Phase := Committing;
               end if;
               if Status not in Text_Hosts.Done | Text_Hosts.Pending then
                  Say (S, Display_Name (S.Host.all, Name (D.all)) & ": save failed; the file is unchanged");
                  Free_Snapshot (S.Frozen);
                  S.Phase := Idle;
                  S.Save_Tab := 0;
               end if;
            end;
         when Committing =>
            Poll_Save (S.Host.all, Status);
            if Status = Text_Hosts.Done then
               declare
                  D : constant Document_Access := S.Tab_List (S.Save_Tab).Doc;
               begin
                  Mark_Snapshot_Saved (D.all, S.Frozen.all);
                  Say (S, "Saved " & Display_Name (S.Host.all, Name (D.all)) & " (" & Image (Long_Long_Integer (Snapshot_Length (S.Frozen.all)))
                       & " bytes)");
               end;
               Free_Snapshot (S.Frozen);
               S.Phase := Idle;
               S.Save_Tab := 0;
            elsif Status /= Text_Hosts.Pending then
               Say (S, "Save failed; the file is unchanged");
               Free_Snapshot (S.Frozen);
               S.Phase := Idle;
               S.Save_Tab := 0;
            end if;
      end case;
   end Pump_Save;

   ---------------------------------------------------------------------------
   --  File picker dialog (CuBit.UI.File_Dialogs).

   function Has_Slash (Path : String) return Boolean is
   begin
      for C of Path loop
         if C = '/' then
            return True;
         end if;
      end loop;
      return False;
   end Has_Slash;

   function Ensure_Trailing_Slash (Path : String) return String is
     (if Path'Length = 0 then ""
      elsif Path (Path'Last) = '/' then Path
      else Path & "/");

   function Parent_Dir (Path : String) return String is
      Last : Natural := Path'Last;
   begin
      if Path'Length = 0 then
         return "";
      end if;
      if Last > Path'First and then Path (Last) = '/' then
         Last := Last - 1;
      end if;
      for I in reverse Path'First .. Last loop
         if Path (I) = '/' then
            return Path (Path'First .. I);
         end if;
      end loop;
      return "";
   end Parent_Dir;

   function Leaf_Name (Path : String) return String is
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            return Path (I + 1 .. Path'Last);
         end if;
      end loop;
      return Path;
   end Leaf_Name;

   function Suggested_Save_Name (Current : String) return String is
      Leaf : constant String := Leaf_Name (Current);
   begin
      if Leaf'Length = 0 or else Leaf = "New Document" then
         return "document.txt";
      else
         return Leaf;
      end if;
   end Suggested_Save_Name;

   function Dialog_Location (S : Shell_State) return String is
     (S.Dialog_Dir (1 .. S.Dialog_Dir_Len));

   procedure Set_Dialog_Location (S : in out Shell_State; Dir : String) is
      Clean : constant String := Ensure_Trailing_Slash (Dir);
      Len : constant Natural := Natural'Min (Clean'Length, S.Dialog_Dir'Length);
   begin
      S.Dialog_Dir_Len := Len;
      if Len > 0 then
         S.Dialog_Dir (1 .. Len) := Clean (Clean'First .. Clean'First + Len - 1);
      end if;
   end Set_Dialog_Location;

   function Matching_Place (S : Shell_State; Dir : String) return Dialogs.Place_Count is
      Target : constant String := Ensure_Trailing_Slash (Dir);
      Best : Dialogs.Place_Count := 0;
      Best_Len : Natural := 0;
      Count : constant Natural := Natural'Min (Place_Count (S.Host.all), Dialogs.Maximum_Places);
   begin
      for K in 1 .. Count loop
         declare
            P : constant String := Ensure_Trailing_Slash (Place_Path (S.Host.all, K));
         begin
            if P'Length > 0 and then Target'Length >= P'Length
              and then Target (Target'First .. Target'First + P'Length - 1) = P
              and then P'Length > Best_Len
            then
               Best := K;
               Best_Len := P'Length;
            end if;
         end;
      end loop;
      return Best;
   end Matching_Place;

   function Can_Navigate_Up (S : Shell_State; Dir : String) return Boolean is
      Current : constant String := Ensure_Trailing_Slash (Dir);
      Parent : constant String := Parent_Dir (Current);
   begin
      return Parent'Length > 0 and then Parent /= Current
        and then Matching_Place (S, Parent) > 0;
   end Can_Navigate_Up;

   procedure Refresh_Dialog_Directory (S : in out Shell_State; Dir : String) is
      Clean : constant String := Ensure_Trailing_Slash (Dir);
      Folders, Files : CuBit.File_Selection.File_List;
      Ok : Boolean;
   begin
      Set_Dialog_Location (S, Clean);
      List_Directory (S.Host.all, Clean, Folders, Files, Ok);
      Dialogs.Set_Directory
        (S.File_Dialog, Clean, Folders, Files,
         Can_Go_Up => Can_Navigate_Up (S, Clean),
         Active_Place => Matching_Place (S, Clean));
      if not Ok then
         Dialogs.Set_Error (S.File_Dialog, "Unable to open folder");
      end if;
      S.Dirty := Union_Rect (S.Dirty, Dialogs.Bounds (S.File_Dialog, S.Bounds.w, S.Bounds.h));
   end Refresh_Dialog_Directory;

   procedure Open_File_Dialog (S : in out Shell_State; Mode : Dialogs.Dialog_Mode; Suggested : String) is
      Places : Dialogs.Place_List;
      Count : constant Natural := Natural'Min (Place_Count (S.Host.all), Dialogs.Maximum_Places);
      Folders, Files : CuBit.File_Selection.File_List;
      Ok : Boolean;
      D : constant Document_Access := Doc (S);
      function Initial_Directory return String is
      begin
         if D /= null and then Has_Slash (Name (D.all)) then
            declare
               P : constant String := Parent_Dir (Name (D.all));
            begin
               if P'Length > 0 and then Matching_Place (S, P) > 0 then
                  return P;
               end if;
            end;
         end if;
         if Count > 0 then
            return Ensure_Trailing_Slash (Place_Path (S.Host.all, 1));
         end if;
         return "";
      end Initial_Directory;
      Dir : constant String := Initial_Directory;
   begin
      Close_Menu (S);
      if S.Palette_On then
         Close_Palette (S);
      end if;
      S.Dialog_Pointer_Down := False;
      for K in 1 .. Count loop
         Dialogs.Append_Place (Places, Place_Label (S.Host.all, K));
      end loop;
      Set_Dialog_Location (S, Dir);
      List_Directory (S.Host.all, Dir, Folders, Files, Ok);
      Dialogs.Show
        (S.File_Dialog, Mode => Mode, Files => Files, Location => Dir,
         Suggested_Name => Suggested,
         Title => (if Mode = Dialogs.Open_File then "Open File" else "Save File As"),
         Kind => "", Empty => "This folder is empty.");
      Dialogs.Set_Places (S.File_Dialog, Places, Active_Place => Matching_Place (S, Dir));
      Dialogs.Set_Directory
        (S.File_Dialog, Dir, Folders, Files,
         Can_Go_Up => Can_Navigate_Up (S, Dir),
         Active_Place => Matching_Place (S, Dir));
      if not Ok then
         Dialogs.Set_Error (S.File_Dialog, "Unable to open folder");
      end if;
      S.Everything := True;
   end Open_File_Dialog;

   procedure Apply_Dialog_Action (S : in out Shell_State; Action : Dialogs.Dialog_Action) is
   begin
      case Action is
         when Dialogs.No_Action =>
            null;
         when Dialogs.Cancelled =>
            S.Dialog_Pointer_Down := False;
            S.Everything := True;
         when Dialogs.Enter_Folder =>
            declare
               Sub : constant String := Dialogs.Selected_Folder (S.File_Dialog);
            begin
               if Sub'Length > 0 then
                  Refresh_Dialog_Directory (S, Dialog_Location (S) & Sub & "/");
               end if;
            end;
         when Dialogs.Go_Up =>
            declare
               Parent : constant String := Parent_Dir (Dialog_Location (S));
            begin
               if Parent'Length > 0 and then Can_Navigate_Up (S, Dialog_Location (S)) then
                  Refresh_Dialog_Directory (S, Parent);
               end if;
            end;
         when Dialogs.Select_Place =>
            declare
               Idx : constant Natural := Dialogs.Selected_Place (S.File_Dialog);
            begin
               if Idx in 1 .. Place_Count (S.Host.all) then
                  Refresh_Dialog_Directory (S, Place_Path (S.Host.all, Idx));
               end if;
            end;
         when Dialogs.Submit =>
            declare
               Picked : constant String := Dialogs.Filename (S.File_Dialog);
               Op : constant Dialogs.Dialog_Mode := Dialogs.Mode (S.File_Dialog);
            begin
               if Picked'Length = 0 then
                  Dialogs.Set_Error (S.File_Dialog, "Enter a file name");
                  S.Dirty := Union_Rect (S.Dirty, Dialogs.Bounds (S.File_Dialog, S.Bounds.w, S.Bounds.h));
                  return;
               end if;
               declare
                  Full : constant String :=
                    (if Has_Slash (Picked) then Picked else Dialog_Location (S) & Picked);
                  Replace_Blank : constant Boolean :=
                    Op = Dialogs.Open_File and then S.Count = 1 and then S.Current = 1
                    and then S.Load_Tab = 0 and then S.Save_Tab = 0
                    and then Doc (S) /= null
                    and then Name (Doc (S).all) = "New Document"
                    and then Length (Doc (S).all) = 0
                    and then not Modified (Doc (S).all);
               begin
                  Dialogs.Close (S.File_Dialog);
                  S.Dialog_Pointer_Down := False;
                  S.Everything := True;
                  if Op = Dialogs.Open_File then
                     Open_State (S, Full);
                     if Replace_Blank and then S.Count = 2 then
                        Close_Tab (S, 1);
                     end if;
                  else
                     declare
                        D : constant Document_Access := Doc (S);
                     begin
                        if D /= null then
                           Set_Name (D.all, Full);
                           Set_Language (D.all, Text_Syntax.Language_Of (Full));
                           Start_Save (S);
                        end if;
                     end;
                  end if;
               end;
            end;
         when others =>
            S.Everything := True;
      end case;
   end Apply_Dialog_Action;

   procedure Dialog_Key (S : in out Shell_State; Pressed : Chord) is
      Ev : Dialogs.Dialog_Event := (Shift => Pressed.Shift, Control => Pressed.Control, others => <>);
      Action : Dialogs.Dialog_Action;
   begin
      if Pressed.Control and then not Pressed.Alt and then Pressed.Item = Key_V then
         Request_Paste (S.Host.all);
         S.Paste_Pending := True;
         Poll_Paste (S);
         return;
      elsif Pressed.Control and then not Pressed.Alt and then Pressed.Item = Key_C then
         declare
            Text : constant String := Dialogs.Filename (S.File_Dialog);
         begin
            if Text'Length > 0 then
               Copy (S.Host.all, Text);
            end if;
         end;
         return;
      end if;
      case Pressed.Item is
         when Escape => Ev.Kind := Dialogs.Escape;
         when Enter => Ev.Kind := Dialogs.Enter;
         when Text_Commands.Tab => Ev.Kind := Dialogs.Tab;
         when Text_Commands.Backspace => Ev.Kind := Dialogs.Backspace;
         when Text_Commands.Delete => Ev.Kind := Dialogs.Delete;
         when Text_Commands.Left => Ev.Kind := Dialogs.Left;
         when Text_Commands.Right => Ev.Kind := Dialogs.Right;
         when Home => Ev.Kind := Dialogs.Home;
         when End_Key => Ev.Kind := Dialogs.End_Key;
         when Text_Commands.Up => Ev.Kind := Dialogs.Up;
         when Text_Commands.Down => Ev.Kind := Dialogs.Down;
         when Text_Commands.Page_Up => Ev.Kind := Dialogs.Page_Up;
         when Text_Commands.Page_Down => Ev.Kind := Dialogs.Page_Down;
         when Key_A =>
            if Pressed.Control then
               Ev.Kind := Dialogs.Select_All;
            else
               return;
            end if;
         when others =>
            return;
      end case;
      Dialogs.Handle (S.File_Dialog, Ev, S.Bounds.w, S.Bounds.h, Action);
      S.Dirty := Union_Rect (S.Dirty, Dialogs.Bounds (S.File_Dialog, S.Bounds.w, S.Bounds.h));
      Apply_Dialog_Action (S, Action);
   end Dialog_Key;

   procedure Dialog_Text (S : in out Shell_State; Text : String) is
      Action : Dialogs.Dialog_Action;
   begin
      for C of Text loop
         if Character'Pos (C) in 16#20# .. 16#7E# then
            Dialogs.Handle
              (S.File_Dialog, (Kind => Dialogs.Text_Input, Character_Value => C, others => <>),
               S.Bounds.w, S.Bounds.h, Action);
            Apply_Dialog_Action (S, Action);
            exit when not Dialogs.Is_Open (S.File_Dialog);
         end if;
      end loop;
      if Dialogs.Is_Open (S.File_Dialog) then
         S.Dirty := Union_Rect (S.Dirty, Dialogs.Bounds (S.File_Dialog, S.Bounds.w, S.Bounds.h));
      end if;
   end Dialog_Text;

   procedure Dialog_Pointer (S : in out Shell_State; Item : Event) is
      Ev : Dialogs.Dialog_Event :=
        (X => Item.X, Y => Item.Y, Shift => Item.Shift, Control => Item.Control, others => <>);
      Action : Dialogs.Dialog_Action;
   begin
      case Item.Action is
         when Press =>
            if Item.Time_Ms >= S.Dialog_Last_Click_Ms
              and then Item.Time_Ms - S.Dialog_Last_Click_Ms <= DOUBLE_CLICK_MS
              and then abs (Item.X - S.Dialog_Last_X) <= DOUBLE_CLICK_SLOP
              and then abs (Item.Y - S.Dialog_Last_Y) <= DOUBLE_CLICK_SLOP
            then
               Ev.Kind := Dialogs.Double_Click;
               S.Dialog_Last_Click_Ms := 0;
               S.Dialog_Pointer_Down := False;
            else
               Ev.Kind := Dialogs.Pointer_Down;
               S.Dialog_Last_Click_Ms := Item.Time_Ms;
               S.Dialog_Last_X := Item.X;
               S.Dialog_Last_Y := Item.Y;
               S.Dialog_Pointer_Down := True;
            end if;
         when Move =>
            Ev.Kind := (if S.Dialog_Pointer_Down then Dialogs.Pointer_Drag else Dialogs.Pointer_Move);
         when Release =>
            S.Dialog_Pointer_Down := False;
            Ev.Kind := Dialogs.Pointer_Up;
      end case;
      Dialogs.Handle (S.File_Dialog, Ev, S.Bounds.w, S.Bounds.h, Action);
      if Dialogs.Is_Open (S.File_Dialog) then
         S.Dirty := Union_Rect (S.Dirty, Dialogs.Bounds (S.File_Dialog, S.Bounds.w, S.Bounds.h));
      end if;
      Apply_Dialog_Action (S, Action);
   end Dialog_Pointer;

   procedure Dialog_Wheel (S : in out Shell_State; Item : Event) is
      Action : Dialogs.Dialog_Action;
      Steps : constant Natural := Natural'Min (abs Item.Steps, 12);
      Kind : constant Dialogs.Event_Kind :=
        (if Item.Steps > 0 then Dialogs.Wheel_Up else Dialogs.Wheel_Down);
   begin
      for K in 1 .. Steps loop
         Dialogs.Handle
           (S.File_Dialog, (Kind => Kind, X => Item.X, Y => Item.Y, others => <>),
            S.Bounds.w, S.Bounds.h, Action);
         Apply_Dialog_Action (S, Action);
         exit when not Dialogs.Is_Open (S.File_Dialog);
      end loop;
      if Dialogs.Is_Open (S.File_Dialog) then
         S.Dirty := Union_Rect (S.Dirty, Dialogs.Bounds (S.File_Dialog, S.Bounds.w, S.Bounds.h));
      end if;
   end Dialog_Wheel;

   ---------------------------------------------------------------------------
   --  Commands.

   function Motion_Of (Item : Command) return Motion is
     (case Item is
         when Move_Left | Select_Left => Left, when Move_Right | Select_Right => Right,
         when Move_Up | Select_Up => Up, when Move_Down | Select_Down => Down,
         when Move_Word_Left | Select_Word_Left => Word_Left, when Move_Word_Right | Select_Word_Right => Word_Right,
         when Move_Line_Home | Select_Line_Home => Line_Home, when Move_Line_End | Select_Line_End => Line_End_Motion,
         when Move_Page_Up | Select_Page_Up => Page_Up, when Move_Page_Down | Select_Page_Down => Page_Down,
         when Move_Document_Start | Select_Document_Start => Document_Start,
         when others => Document_End);

   procedure Do_Execute
     (S : in out Shell_State; Item : Command; Number : Integer; Text : String; Ok : out Boolean)
   is
      D : constant Document_Access := Doc (S);
      E : constant Text_Editors.Editor_Access := Editor (S);
      Settings : constant Layout_Settings :=
        (if D = null then (others => <>) else Text_Editors.Settings (E.all));
      Reveal : Boolean := True;
   begin
      Ok := True;
      if Needs_Document (Item) and then D = null then
         Ok := False;
         Say (S, "No document: Ctrl+N for a new one, Ctrl+O to open");
         return;
      end if;
      case Item is
         when No_Command =>
            Ok := False;
            Reveal := False;
         when Move_Left .. Move_Document_End | Select_Left .. Select_Document_End =>
            Move (D.all, Motion_Of (Item), Extends (Item), Settings, Text_Editors.Page_Rows (E.all));
         when Scroll_Up =>
            Text_Editors.Scroll_Rows (E.all, -1);
            Reveal := False;
         when Scroll_Down =>
            Text_Editors.Scroll_Rows (E.all, 1);
            Reveal := False;
         when Select_All => Text_Documents.Select_All (D.all);
         when Select_Line => Text_Documents.Select_Line (D.all);
         when Select_Word_Or_Next => Text_Documents.Select_Word_Or_Next (D.all);
         when Split_Into_Lines => Text_Documents.Split_Into_Lines (D.all);
         when Add_Cursor_Above => Add_Cursor_Vertically (D.all, False, Settings);
         when Add_Cursor_Below => Add_Cursor_Vertically (D.all, True, Settings);
         when Collapse_Selection => Collapse (D.all);
         when Single_Selection =>
            if Selection_Count (D.all) > 1 then
               Keep_Primary (D.all);
            elsif not Text_Cursors.Is_Empty (Primary (D.all)) then
               Set_Caret (D.all, Primary (D.all).Head);
            elsif S.Find_Visible then
               S.Find_Visible := False;
               S.Replace_Visible := False;
               S.Everything := True;
            end if;
         when Text_Commands.New_Line => Text_Documents.New_Line (D.all, S.Now);
         when Text_Commands.Delete_Backward => Text_Documents.Delete_Backward (D.all, S.Now);
         when Text_Commands.Delete_Forward => Text_Documents.Delete_Forward (D.all, S.Now);
         when Delete_Word_Backward => Text_Documents.Delete_Backward (D.all, S.Now, Whole_Word => True);
         when Delete_Word_Forward => Text_Documents.Delete_Forward (D.all, S.Now, Whole_Word => True);
         when Delete_Line => Delete_Lines (D.all);
         when Duplicate_Line => Duplicate_Lines (D.all);
         when Text_Commands.Indent =>
            if All_Empty (D.all) and then Selection_Count (D.all) = 1 then
               --  A tab with no selection types spaces to the next stop.
               declare
                  Head : constant Byte_Offset := Primary (D.all).Head;
                  L : constant Line_Number := Line_Of (D.all, Head);
                  Before : constant String := Slice (D.all, Line_Start (D.all, L), Head);
                  Column : constant Natural :=
                    (if Before'Length <= SEGMENT_BYTES then Text_Layout.Column_Of (Before, Before'Last + 1, Settings.Tab)
                     else 0);
                  Pad : constant String (1 .. Settings.Tab - Column mod Settings.Tab) := [others => ' '];
               begin
                  Insert_Text (D.all, Pad, S.Now);
               end;
            else
               Text_Documents.Indent (D.all, Settings);
            end if;
         when Text_Commands.Outdent => Text_Documents.Outdent (D.all, Settings);
         when Text_Commands.Toggle_Comment => Text_Documents.Toggle_Comment (D.all);
         when Text_Commands.Undo =>
            Ok := Can_Undo (D.all);
            Text_Documents.Undo (D.all);
         when Text_Commands.Redo =>
            Ok := Can_Redo (D.all);
            Text_Documents.Redo (D.all);
         when Copy | Cut =>
            if All_Empty (D.all) then
               Copy (S.Host.all, Whole_Lines (D.all));
               if Item = Cut then
                  Delete_Lines (D.all);
               end if;
            else
               Copy (S.Host.all, Selected_Text (D.all));
               if Item = Cut then
                  Insert_Text (D.all, "", S.Now);
               end if;
            end if;
         when Text_Commands.Paste =>
            Request_Paste (S.Host.all);
            S.Paste_Pending := True;
            Poll_Paste (S);
         when Insert_Text =>
            Text_Documents.Insert_Text (D.all, Text, S.Now, Typed => True);
         when Text_Commands.Find =>
            S.Find_Visible := True;
            S.Focus := Find_Focus;
            if Text'Length > 0 then
               declare
                  Accepted : Boolean;
               begin
                  CuBit.UI.Editor.Initialize (S.Find_Field, Text, Accepted);
               end;
               Apply_Search (S);
               Run_Find (S, True);
            else
               declare
                  P : constant Text_Cursors.Selection := Primary (D.all);
                  Accepted : Boolean;
               begin
                  if not Text_Cursors.Is_Empty (P)
                    and then Text_Cursors.Last_Of (P) - Text_Cursors.First_Of (P) < 200
                    and then Line_Of (D.all, P.Anchor) = Line_Of (D.all, P.Head)
                  then
                     CuBit.UI.Editor.Initialize
                       (S.Find_Field, Slice (D.all, Text_Cursors.First_Of (P), Text_Cursors.Last_Of (P)), Accepted);
                     Apply_Search (S);
                  end if;
                  CuBit.UI.Editor.Select_All (S.Find_Field);
               end;
            end if;
            S.Everything := True;
            Reveal := Text'Length > 0;
         when Find_Next | Find_Previous =>
            if Field_Text (S.Find_Field)'Length = 0 then
               S.Find_Visible := True;
               S.Focus := Find_Focus;
               S.Everything := True;
            else
               Run_Find (S, Item = Find_Next);
            end if;
         when Replace =>
            S.Find_Visible := True;
            S.Replace_Visible := True;
            S.Everything := True;
            if Text'Length > 0 or else S.Focus = Replace_Focus then
               declare
                  Status : Search_Status;
               begin
                  if Search_Pattern (D.all) /= Field_Text (S.Find_Field) then
                     Apply_Search (S);
                  end if;
                  Replace_One (D.all, (if Text'Length > 0 then Text else Field_Text (S.Replace_Field)), Status);
               end;
            else
               S.Focus := (if Field_Text (S.Find_Field)'Length = 0 then Find_Focus else Replace_Focus);
               Reveal := False;
            end if;
         when Replace_All =>
            declare
               Count : Natural;
            begin
               if Search_Pattern (D.all) /= Field_Text (S.Find_Field) then
                  Apply_Search (S);
               end if;
               Text_Documents.Replace_All
                 (D.all, (if Text'Length > 0 then Text else Field_Text (S.Replace_Field)), Count);
               Say (S, "Replaced" & Natural'Image (Count) & " (one undo step)");
               Ok := Count > 0;
            end;
         when Select_All_Matches =>
            declare
               Count : Natural;
            begin
               if Search_Pattern (D.all) /= Field_Text (S.Find_Field) then
                  Apply_Search (S);
               end if;
               Text_Documents.Select_All_Matches (D.all, Count);
               Say (S, Natural'Image (Count) & " cursors");
            end;
         when Go_To_Line =>
            if Number > 0 then
               declare
                  L : constant Line_Number := Line_Number'Min (Line_Number (Number), Line_Total (D.all));
               begin
                  Set_Caret (D.all, Line_Start (D.all, L));
                  Text_Editors.Scroll_To_Line (E.all, L);
               end;
            else
               Open_Palette (S, Line_Mode);
               Reveal := False;
            end if;
         when Go_To_Anything =>
            Open_Palette (S, Anything_Mode, Text);
            Reveal := False;
         when Text_Commands.New_Document =>
            New_State_Document (S, (if Text'Length > 0 then Text else "New Document"));
         when Text_Commands.Open =>
            if Text'Length > 0 then
               Open_State (S, Text);
            else
               Open_File_Dialog (S, Dialogs.Open_File, "");
            end if;
            Reveal := False;
         when Save =>
            if not Has_Slash (Name (D.all)) then
               Open_File_Dialog (S, Dialogs.Save_File, Suggested_Save_Name (Name (D.all)));
            else
               Start_Save (S);
            end if;
            Reveal := False;
         when Save_As =>
            if Text'Length > 0 then
               Set_Name (D.all, Text);
               Set_Language (D.all, Text_Syntax.Language_Of (Text));
               Start_Save (S);
            else
               Open_File_Dialog (S, Dialogs.Save_File, Suggested_Save_Name (Name (D.all)));
            end if;
            Reveal := False;
         when Close_Document =>
            if Modified (D.all) and then not S.Tab_List (S.Current).Close_Armed then
               S.Tab_List (S.Current).Close_Armed := True;
               Say (S, Display_Name (S.Host.all, Name (D.all)) & " has unsaved changes: Ctrl+W again closes it without saving");
            else
               Close_Tab (S, S.Current);
            end if;
            Reveal := False;
         when Next_Tab | Previous_Tab =>
            if S.Count > 1 then
               Show_Tab (S, (if Item = Next_Tab then S.Current mod S.Count + 1
                             else (S.Current + S.Count - 2) mod S.Count + 1));
            end if;
            Reveal := False;
         when Other_View =>
            if S.Split_On then
               S.Active := (if S.Active = 1 then 2 else 1);
               S.Focus := Editor_Focus;
               Text_Editors.Invalidate (S.Editors (1).all);
               Text_Editors.Invalidate (S.Editors (2).all);
            end if;
            Reveal := False;
         when Split_View =>
            S.Split_On := not S.Split_On;
            if S.Split_On then
               S.Active := 2;
            else
               S.Active := 1;
            end if;
            S.Everything := True;
         when Toggle_Wrap =>
            Text_Editors.Set_Wrap (E.all, not Text_Editors.Wrap_On (E.all));
            Say (S, (if Text_Editors.Wrap_On (E.all) then "Soft wrap on" else "Soft wrap off"));
         when Toggle_Minimap =>
            Text_Editors.Set_Minimap (S.Editors (1).all, not Text_Editors.Minimap_On (S.Editors (1).all));
            Text_Editors.Set_Minimap (S.Editors (2).all, Text_Editors.Minimap_On (S.Editors (1).all));
            Reveal := False;
         when Toggle_Modal =>
            S.Modal := not S.Modal;
            S.Modal_State := (others => <>);
            Say (S, (if S.Modal then "Modal keys: Esc for Normal, i to insert, : for the palette"
                     else "Modal keys off"));
            Reveal := False;
         when Toggle_Overlay =>
            S.Overlay := not S.Overlay;
            Reveal := False;
         when Toggle_Theme =>
            CuBit.UI.Set_Color_Scheme
              ((if S.Dark then CuBit.Appearance.Alloy_Light else CuBit.Appearance.Alloy_Dark));
            S.Dark := not S.Dark;
            S.Colors := Text_Editors.Palette_For (Current_Theme, S.Dark);
            S.Theme_Seen := Current_Theme;
            S.Everything := True;
            Reveal := False;
         when Set_Tab_Width =>
            if Number in 1 .. MAXIMUM_TAB_WIDTH then
               Text_Editors.Set_Tab (S.Editors (1).all, Number);
               Text_Editors.Set_Tab (S.Editors (2).all, Number);
            else
               Ok := False;
               Say (S, "A tab width is 1 to" & Natural'Image (MAXIMUM_TAB_WIDTH));
            end if;
         when Command_Palette =>
            Open_Palette (S, Commands_Mode, Text);
            Reveal := False;
         when Describe_Key =>
            S.Describe := True;
            Say (S, "Press a key to see what it does");
            Reveal := False;
         when Quit =>
            S.Quit := True;
            Reveal := False;
      end case;
      --  The command may have closed D (Close_Document): only the document
      --  still shown is asked.
      if D /= null and then Doc (S) = D then
         case Last_Refusal (D.all) is
            when None => null;
            when Read_Only_Document => Say (S, "Still opening: read-only until it is in");
            when Protected_Region => Say (S, "That text is protected (read-only or generated)");
            when Document_Full => Say (S, "The document is at its capacity");
            when History_Dropped => Say (S, "That edit was too large to undo; earlier history dropped");
         end case;
      end if;
      if Reveal and then Doc (S) /= null and then Item not in Scroll_Up | Scroll_Down then
         Text_Editors.Reveal_Primary (Editor (S).all);
      end if;
   end Do_Execute;

   procedure Execute
     (S : in out Shell; Item : Text_Commands.Command; Number : Integer := 0; Text : String := ""; Ok : out Boolean)
   is
   begin
      Do_Execute (S.State.all, Item, Number, Text, Ok);
   end Execute;

   --  "(text.goto-line 120)", "text.find ""x""", "save".
   procedure Call_State (St : in out Shell_State; Call : String; Ok : out Boolean);

   procedure Execute_Call (S : in out Shell; Call : String; Ok : out Boolean) is
   begin
      Call_State (S.State.all, Call, Ok);
   end Execute_Call;

   procedure Call_State (St : in out Shell_State; Call : String; Ok : out Boolean) is
      First : Natural := Call'First;
      Last : Natural := Call'Last;
   begin
      Ok := False;
      while First <= Last and then Call (First) in ' ' | '(' loop
         First := First + 1;
      end loop;
      while Last >= First and then Call (Last) in ' ' | ')' loop
         Last := Last - 1;
      end loop;
      declare
         Space : Natural := First;
      begin
         while Space <= Last and then Call (Space) /= ' ' loop
            Space := Space + 1;
         end loop;
         declare
            Item : constant Command := Named (Call (First .. Space - 1));
            Argument : constant String := (if Space < Last then Call (Space + 1 .. Last) else "");
         begin
            if Item = No_Command then
               Say (St, "No command " & Call (First .. Space - 1));
               return;
            end if;
            case Argument_Of (Item) is
               when No_Argument =>
                  Do_Execute (St, Item, 0, "", Ok);
               when Integer_Argument =>
                  declare
                     Value : Integer := 0;
                  begin
                     for C of Argument loop
                        if C not in '0' .. '9' or else Value > Integer'Last / 10 - 9 then
                           Say (St, Qualified_Name (Item) & " takes an Integer");
                           return;
                        end if;
                        Value := Value * 10 + (Character'Pos (C) - Character'Pos ('0'));
                     end loop;
                     Do_Execute (St, Item, Value, "", Ok);
                  end;
               when String_Argument =>
                  if Argument'Length >= 2 and then Argument (Argument'First) = '"'
                    and then Argument (Argument'Last) = '"'
                  then
                     --  A CCL string: \" and \\ escapes.
                     declare
                        Result : String (1 .. Argument'Length);
                        Length : Natural := 0;
                        I : Natural := Argument'First + 1;
                     begin
                        while I < Argument'Last loop
                           if Argument (I) = '\' and then I + 1 < Argument'Last then
                              I := I + 1;
                              Length := Length + 1;
                              Result (Length) := (if Argument (I) = 'n' then ASCII.LF
                                                  elsif Argument (I) = 't' then ASCII.HT else Argument (I));
                           else
                              Length := Length + 1;
                              Result (Length) := Argument (I);
                           end if;
                           I := I + 1;
                        end loop;
                        Do_Execute (St, Item, 0, Result (1 .. Length), Ok);
                     end;
                  elsif Argument'Length = 0 then
                     Do_Execute (St, Item, 0, "", Ok);
                  else
                     Say (St, Qualified_Name (Item) & " takes a String (in quotes)");
                  end if;
            end case;
         end;
      end;
   end Call_State;

   ---------------------------------------------------------------------------
   --  Input.

   --  Editing keys for a one-line field; False when the key is not one.
   function Field_Key (F : in out CuBit.UI.Editor.Edit_State; Pressed : Chord) return Boolean is
      Changed : Boolean;
      use CuBit.UI.Editor;
   begin
      if Pressed.Alt then
         return False;
      end if;
      case Pressed.Item is
         when Text_Commands.Left =>
            Move (F, (if Pressed.Control then Move_Word_Left else Move_Left), Pressed.Shift);
         when Text_Commands.Right =>
            Move (F, (if Pressed.Control then Move_Word_Right else Move_Right), Pressed.Shift);
         when Home => Move (F, Move_Start, Pressed.Shift);
         when End_Key => Move (F, Move_End, Pressed.Shift);
         when Text_Commands.Backspace => Backspace (F, Changed);
         when Text_Commands.Delete => Delete_Forward (F, Changed);
         when Key_A =>
            if not Pressed.Control then
               return False;
            end if;
            Select_All (F);
         when others => return False;
      end case;
      return True;
   end Field_Key;

   procedure Run_Palette_Row (S : in out Shell_State) is
      Query : constant String := Field_Text (S.Palette_Field);
      Ok : Boolean;
   begin
      case S.Mode is
         when Line_Mode =>
            Close_Palette (S);
            Call_State (S, "goto-line " & Query, Ok);
            return;
         when Argument_Mode =>
            declare
               Item : constant Command := S.Pending;
            begin
               Close_Palette (S);
               case Argument_Of (Item) is
                  when Integer_Argument => Call_State (S, Name (Item) & " " & Query, Ok);
                  when others => Do_Execute (S, Item, 0, Query, Ok);
               end case;
            end;
            return;
         when others => null;
      end case;
      if S.Selected = 0 then
         if S.Mode = Open_Mode and then Query'Length > 0 then
            Close_Palette (S);
            Open_State (S, Query);
         end if;
         return;
      end if;
      declare
         Row : constant Palette_Entry := S.Rows (S.Selected);
      begin
         Close_Palette (S);
         case Row.Kind is
            when Command_Row =>
               if Argument_Of (Row.Item) /= No_Argument
                 and then Row.Item not in Find | Replace | Go_To_Anything | Open | Go_To_Line | Save_As
               then
                  S.Pending := Row.Item;
                  Open_Palette (S, Argument_Mode);
               else
                  Do_Execute (S, Row.Item, 0, "", Ok);
               end if;
            when Name_Row =>
               Open_State (S, Granted_Name (S.Host.all, Row.Index));
            when Symbol_Row =>
               Do_Execute (S, Go_To_Line, Integer (S.Symbols (Row.Index).Line), "", Ok);
            when Line_Row =>
               Call_State (S, "goto-line " & Query (Query'First + 1 .. Query'Last), Ok);
            when Call_Row =>
               Call_State (S, Query, Ok);
         end case;
      end;
   end Run_Palette_Row;

   procedure Palette_Key (S : in out Shell_State; Pressed : Chord) is
   begin
      case Pressed.Item is
         when Escape => Close_Palette (S);
         when Enter => Run_Palette_Row (S);
         when Text_Commands.Up =>
            if S.Selected > 1 then
               S.Selected := S.Selected - 1;
            end if;
         when Text_Commands.Down =>
            if S.Selected < S.Row_Count then
               S.Selected := S.Selected + 1;
            end if;
         when Text_Commands.Page_Down =>
            S.Selected := Natural'Min (S.Row_Count, S.Selected + PALETTE_SHOWN);
         when Text_Commands.Page_Up =>
            S.Selected := Natural'Max (Natural'Min (1, S.Row_Count), S.Selected - Natural'Min (S.Selected, PALETTE_SHOWN));
         when others =>
            if Field_Key (S.Palette_Field, Pressed) then
               Filter_Palette (S);
            elsif Pressed.Control and then Pressed.Item = Key_V then
               Request_Paste (S.Host.all);
               S.Paste_Pending := True;
               Poll_Paste (S);
            end if;
      end case;
   end Palette_Key;

   procedure Run_Modal_Actions
     (S : in out Shell_State; Actions : Text_Modal.Action_Array; Count : Text_Modal.Action_Count)
   is
      Ok : Boolean;
   begin
      for K in 1 .. Count loop
         for Times in 1 .. Actions (K).Repeat loop
            Do_Execute (S, Actions (K).Item, Actions (K).Line, "", Ok);
            exit when Actions (K).Item = Go_To_Line;
         end loop;
      end loop;
   end Run_Modal_Actions;

   --  A menu item chosen (by key or pointer): its command, as from a key.
   procedure Run_Menu_Command (S : in out Shell_State; Chosen : Natural) is
      Ok : Boolean;
   begin
      if Chosen in Command'Pos (Real_Command'First) .. Command'Pos (Real_Command'Last) then
         S.Focus := Editor_Focus;
         Do_Execute (S, Command'Val (Chosen), 0, "", Ok);
      end if;
   end Run_Menu_Command;

   --  The menu bar's keys: F10 opens and closes it, Alt+letter opens a
   --  menu; while one is open, arrows, Enter, Esc, Tab and letters move in
   --  it. Handled: the key was the menu's. Other keys close it and go on.
   procedure Menu_Key (S : in out Shell_State; Pressed : Chord; Handled : out Boolean) is
      Was_Open : constant Boolean := Menus.Is_Open (S.Menu);
      Plain : constant Boolean := not Pressed.Control and then not Pressed.Alt and then not Pressed.Shift;
      Letter : constant Character :=
        (if Pressed.Item in Key_A .. Key_Z
         then Character'Val (Character'Pos ('a') + Text_Commands.Key'Pos (Pressed.Item) - Text_Commands.Key'Pos (Key_A))
         else ' ');
      Event : Menus.Key := Menus.Mnemonic;
      Known : Boolean := True;
      Chosen : Natural;
   begin
      Handled := False;
      if Was_Open then
         case Pressed.Item is
            when F10 => Event := Menus.Activate;
            when Text_Commands.Left => Event := Menus.Left;
            when Text_Commands.Right => Event := Menus.Right;
            when Text_Commands.Up => Event := Menus.Up;
            when Text_Commands.Down => Event := Menus.Down;
            when Home => Event := Menus.Home;
            when End_Key => Event := Menus.End_Key;
            when Enter => Event := Menus.Enter;
            when Space => Event := Menus.Space;
            when Escape => Event := Menus.Escape;
            when Text_Commands.Tab => Event := Menus.Tab_Key;
            when Key_A .. Key_Z => Known := not Pressed.Control;
            when others => Known := False;
         end case;
         if not Known then
            Close_Menu (S);
            return;
         end if;
      elsif Pressed.Item = F10 and then Plain then
         Event := Menus.Activate;
      elsif Pressed.Alt and then not Pressed.Control and then not Pressed.Shift
        and then (for some M in Menu_Name => Menu_Mnemonic (M) = Letter)
      then
         Event := Menus.Mnemonic;
      else
         return;
      end if;
      S.Menu_Model := Build_Menus (S);
      Menus.Handle_Key (S.Menu, S.Menu_Model, Event, Chosen, Handled, Letter);
      if not Menus.Is_Open (S.Menu) and then Was_Open then
         Uncover (S, S.Popup_Area);
      end if;
      Handled := Handled or else Was_Open;
      if Chosen /= 0 then
         Run_Menu_Command (S, Chosen);
      end if;
   end Menu_Key;

   procedure Handle_Key (S : in out Shell_State; Pressed : Chord) is
      Item : Command;
      Ok : Boolean;
      Menu_Handled : Boolean;
   begin
      if MD.Is_Open (S.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Handle_Key (S.Help_Dialog, To_Keys (Pressed), Ans);
            if Ans /= MD.No_Answer then
               MD.Close (S.Help_Dialog);
               S.Everything := True;
            else
               S.Dirty := Union_Rect (S.Dirty, MD.Area (S.Help_Dialog));
            end if;
         end;
         return;
      end if;
      if Dialogs.Is_Open (S.File_Dialog) then
         Dialog_Key (S, Pressed);
         return;
      end if;
      if not S.Describe and then not S.Palette_On then
         Menu_Key (S, Pressed, Menu_Handled);
         if Menu_Handled then
            return;
         end if;
      end if;
      if S.Describe then
         S.Describe := False;
         Item := Lookup (Pressed);
         Say (S, Chord_Text (Pressed) & ": "
                 & (if Item = No_Command then "nothing" else Qualified_Name (Item) & " - " & Description (Item)));
         return;
      end if;
      if S.Palette_On then
         Palette_Key (S, Pressed);
         return;
      end if;
      if S.Focus in Find_Focus | Replace_Focus and then S.Find_Visible then
         if Pressed.Item = Escape then
            S.Focus := Editor_Focus;
            S.Find_Visible := False;
            S.Replace_Visible := False;
            S.Everything := True;
            return;
         elsif Pressed.Item = Enter and then not Pressed.Control then
            if S.Focus = Replace_Focus then
               Do_Execute (S, Replace, 0, "", Ok);
            elsif Pressed.Alt then
               Do_Execute (S, Select_All_Matches, 0, "", Ok);
               S.Focus := Editor_Focus;
            else
               Run_Find (S, not Pressed.Shift);
            end if;
            return;
         elsif Pressed.Item = Text_Commands.Tab and then not Pressed.Control then
            S.Focus := (if S.Focus = Find_Focus and then S.Replace_Visible then Replace_Focus else Find_Focus);
            return;
         elsif Pressed.Alt and then Pressed.Item in Key_C | Key_R | Key_W then
            case Pressed.Item is
               when Key_C => S.Options.Case_Sensitive := not S.Options.Case_Sensitive;
               when Key_R => S.Options.Regular := not S.Options.Regular;
               when others => S.Options.Whole_Word := not S.Options.Whole_Word;
            end case;
            Apply_Search (S);
            return;
         elsif S.Focus = Find_Focus and then Field_Key (S.Find_Field, Pressed) then
            Apply_Search (S);
            return;
         elsif S.Focus = Replace_Focus and then Field_Key (S.Replace_Field, Pressed) then
            return;
         end if;
      end if;
      if S.Modal and then S.Focus = Editor_Focus and then Doc (S) /= null then
         declare
            Actions : Text_Modal.Action_Array;
            Count : Text_Modal.Action_Count;
            Handled : Boolean;
         begin
            Text_Modal.Feed_Key (S.Modal_State, Pressed, Actions, Count, Handled);
            if Handled then
               Run_Modal_Actions (S, Actions, Count);
               return;
            end if;
         end;
      end if;
      Item := Lookup (Pressed);
      if Item = Single_Selection and then S.Find_Visible and then Doc (S) /= null
        and then Selection_Count (Doc (S).all) = 1 and then Text_Cursors.Is_Empty (Primary (Doc (S).all))
      then
         S.Find_Visible := False;
         S.Replace_Visible := False;
         S.Everything := True;
         return;
      end if;
      if Item /= No_Command then
         if S.Focus /= Editor_Focus and then Item not in Find | Replace | Find_Next | Find_Previous then
            S.Focus := Editor_Focus;
         end if;
         Do_Execute (S, Item, 0, "", Ok);
      end if;
   end Handle_Key;

   procedure Handle_Text (S : in out Shell_State; Text : String) is
      Changed : Boolean;
   begin
      if MD.Is_Open (S.Help_Dialog) then
         MD.Handle_Text (S.Help_Dialog, Text);
         return;
      end if;
      if Dialogs.Is_Open (S.File_Dialog) then
         Dialog_Text (S, Text);
         return;
      end if;
      if Menus.Is_Open (S.Menu) then
         --  An open menu takes typed letters as its mnemonics, a space as
         --  Space; anything else closes it and types.
         if Text'Length = 1 and then Text (Text'First) in 'a' .. 'z' | 'A' .. 'Z' | ' ' then
            declare
               Chosen : Natural;
               Handled : Boolean;
               Ch : constant Character := Text (Text'First);
            begin
               S.Menu_Model := Build_Menus (S);
               Menus.Handle_Key (S.Menu, S.Menu_Model, (if Ch = ' ' then Menus.Space else Menus.Mnemonic),
                                 Chosen, Handled, (if Ch in 'A' .. 'Z' then Character'Val (Character'Pos (Ch) + 32) else Ch));
               if not Menus.Is_Open (S.Menu) then
                  Uncover (S, S.Popup_Area);
               end if;
               Run_Menu_Command (S, Chosen);
            end;
            return;
         end if;
         Close_Menu (S);
      end if;
      if S.Describe then
         S.Describe := False;
         Say (S, "'" & Text & "' types itself");
         return;
      end if;
      if S.Palette_On then
         CuBit.UI.Editor.Insert (S.Palette_Field, Text, Changed);
         Filter_Palette (S);
      elsif S.Find_Visible and then S.Focus = Find_Focus then
         CuBit.UI.Editor.Insert (S.Find_Field, Text, Changed);
         Apply_Search (S);
         --  Incremental: jump to the first match as you type.
         if Doc (S) /= null then
            declare
               D : constant Document_Access := Doc (S);
               P : constant Text_Cursors.Selection := Primary (D.all);
            begin
               Set_Caret (D.all, Text_Cursors.First_Of (P));
               Run_Find (S, True);
            end;
         end if;
      elsif S.Find_Visible and then S.Focus = Replace_Focus then
         CuBit.UI.Editor.Insert (S.Replace_Field, Text, Changed);
      elsif Doc (S) /= null then
         if S.Modal then
            for C of Text loop
               declare
                  Actions : Text_Modal.Action_Array;
                  Count : Text_Modal.Action_Count;
                  Insert_It : Boolean;
                  Ok : Boolean;
               begin
                  Text_Modal.Feed_Text (S.Modal_State, C, Actions, Count, Insert_It);
                  if Insert_It then
                     Do_Execute (S, Insert_Text, 0, [1 => C], Ok);
                  else
                     Run_Modal_Actions (S, Actions, Count);
                  end if;
               end;
            end loop;
         else
            declare
               Ok : Boolean;
            begin
               Do_Execute (S, Insert_Text, 0, Text, Ok);
            end;
         end if;
      end if;
   end Handle_Text;

   function Tab_Box (S : Shell_State; T : Tab_Index) return Rect is
      Width : constant Natural :=
        (if S.Count = 0 then 0 else Natural'Min (MAXIMUM_TAB_WIDTH, S.Tabs_Area.w / Natural'Max (1, S.Count)));
   begin
      return (S.Tabs_Area.x + (T - 1) * Width, S.Tabs_Area.y, Width, S.Tabs_Area.h);
   end Tab_Box;

   --  The menu bar's share of a pointer event (CuBit.UI.Menus protocol):
   --  moves always (hot titles), presses and releases on menu controls or
   --  while a menu is open; an outside press only closes it (no
   --  click-through), its release is swallowed too.
   procedure Menu_Pointer (S : in out Shell_State; Item : Event; Handled : out Boolean) is
      Target : constant Controls.Control_ID := Controls.Hit (S.Map, Item.X, Item.Y);
      Was_Open : constant Boolean := Menus.Is_Open (S.Menu);
      Ours : constant Boolean := Menus.Is_Menu_Control (MENU_BASE, Target);
      Action : constant Controls.Pointer_Action :=
        (case Item.Action is
            when Press => Controls.Pointer_Press,
            when Release => Controls.Pointer_Release,
            when Move => Controls.Pointer_Move);
      Chosen : Natural := 0;
      Changed, Dispatched : Boolean;
   begin
      Handled := False;
      if not Was_Open and then not Ours and then not S.Menu_Block_Release
        and then (Item.Action /= Move or else Menus.Hot_Title (S.Menu) = 0)
      then
         return;
      end if;
      if Item.Action = Release and then S.Menu_Block_Release then
         S.Menu_Block_Release := False;
         Handled := True;
         return;
      end if;
      S.Menu_Model := Build_Menus (S);
      if Item.Action = Press and then Was_Open and then not Ours then
         S.Menu_Block_Release := True;
      else
         Controls.Dispatch_Pointer (S.Map, Target, Action, Item.X, Item.Y, Changed, Dispatched);
      end if;
      Menus.Handle_Pointer (S.Menu, S.Menu_Model, S.Map, MENU_BASE, Target, Action, Chosen, Handled);
      Handled := Handled or else Was_Open or else (Ours and then Item.Action /= Move);
      if Was_Open and then not Menus.Is_Open (S.Menu) then
         Uncover (S, S.Popup_Area);
      end if;
      if Chosen /= 0 then
         Run_Menu_Command (S, Chosen);
      end if;
   end Menu_Pointer;

   procedure Handle_Pointer (S : in out Shell_State; Item : Event) is
      Ok : Boolean;
      Menu_Handled : Boolean;
      Ptr_Action : constant Controls.Pointer_Action :=
        (case Item.Action is
            when Press => Controls.Pointer_Press,
            when Release => Controls.Pointer_Release,
            when Move => Controls.Pointer_Move);
   begin
      S.UI_St.pointer.x := Item.X;
      S.UI_St.pointer.y := Item.Y;
      S.UI_St.pointer.enabled := True;
      if Item.Action = Press then
         S.UI_St.pointer.down := True;
      elsif Item.Action = Release then
         S.UI_St.pointer.down := False;
      end if;

      if MD.Is_Open (S.Help_Dialog) then
         declare
            Ans : MD.Answer;
         begin
            MD.Layout (S.Help_Dialog, S.Bounds);
            MD.Handle_Pointer (S.Help_Dialog, Ptr_Action, Item.X, Item.Y, Ans);
            if Ans /= MD.No_Answer then
               MD.Close (S.Help_Dialog);
               S.Everything := True;
            else
               S.Dirty := Union_Rect (S.Dirty, MD.Area (S.Help_Dialog));
            end if;
         end;
         return;
      end if;
      if Dialogs.Is_Open (S.File_Dialog) then
         Dialog_Pointer (S, Item);
         return;
      end if;
      if not S.Palette_On then
         Menu_Pointer (S, Item, Menu_Handled);
         if Menu_Handled then
            return;
         end if;
      end if;
      --  Resizable split sash drag via CuBit.UI.Controls retained drag.
      if S.Split_On and then not S.Palette_On then
         declare
            Hit_ID : constant Controls.Control_ID := Controls.Hit (S.Map, Item.X, Item.Y);
            Changed, Dispatched : Boolean;
         begin
            if Hit_ID = SPLIT_ID or else Controls.Is_Active (S.Map, SPLIT_ID) then
               Controls.Dispatch_Pointer (S.Map, Hit_ID, Ptr_Action, Item.X, Item.Y, Changed, Dispatched);
               if BR.Pull_Value (S.Map, SPLIT_ID, S.Split_Pos) then
                  S.Everything := True;
               end if;
               if Changed or else Dispatched then
                  return;
               end if;
            end if;
         end;
      end if;
      case Item.Action is
         when Press =>
            if S.Palette_On then
               if Point_In_Rect (Item.X, Item.Y, S.Palette_Area) then
                  declare
                     List_Top : constant Natural := S.Palette_Area.y + FIELD_HEIGHT + 2 * MARGIN;
                  begin
                     if Item.Y >= List_Top then
                        declare
                           Row : constant Natural := (Item.Y - List_Top) / PALETTE_ROW_HEIGHT + 1;
                           First_Shown : constant Natural :=
                             (if S.Selected > PALETTE_SHOWN then S.Selected - PALETTE_SHOWN + 1 else 1);
                        begin
                           if First_Shown + Row - 1 <= S.Row_Count then
                              S.Selected := First_Shown + Row - 1;
                              Run_Palette_Row (S);
                           end if;
                        end;
                     end if;
                  end;
               else
                  Close_Palette (S);
               end if;
               return;
            end if;
            --  Multi-clicks.
            if Item.Time_Ms - S.Last_Press_Ms <= DOUBLE_CLICK_MS and then Item.Time_Ms >= S.Last_Press_Ms
              and then abs (Item.X - S.Last_Press_X) <= DOUBLE_CLICK_SLOP
              and then abs (Item.Y - S.Last_Press_Y) <= DOUBLE_CLICK_SLOP
            then
               S.Clicks := (if S.Clicks >= 3 then 1 else S.Clicks + 1);
            else
               S.Clicks := 1;
            end if;
            S.Last_Press_Ms := Item.Time_Ms;
            S.Last_Press_X := Item.X;
            S.Last_Press_Y := Item.Y;
            if Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, HELP_ID)) then
               S.Activate_Help_ID := HELP_ID;
               S.Everything := True;
               return;
            end if;
            for T in Tool loop
               if Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, Tool_ID (T))) then
                  if Command_Enabled (S, Tool_Command (T)) then
                     Do_Execute (S, Tool_Command (T), 0, "", Ok);
                  end if;
                  return;
               end if;
            end loop;
            if Doc (S) = null then
               if Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, EMPTY_NEW_ID)) then
                  Do_Execute (S, New_Document, 0, "", Ok);
                  return;
               elsif Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, EMPTY_OPEN_ID)) then
                  Do_Execute (S, Open, 0, "", Ok);
                  return;
               end if;
            end if;
            for T in 1 .. S.Count loop
               if Point_In_Rect (Item.X, Item.Y, Tab_Box (S, T)) then
                  Show_Tab (S, T);
                  return;
               end if;
            end loop;
            if S.Find_Visible then
               if Point_In_Rect (Item.X, Item.Y, S.Find_Box) then
                  S.Focus := Find_Focus;
                  return;
               elsif S.Replace_Visible and then Point_In_Rect (Item.X, Item.Y, S.Replace_Box) then
                  S.Focus := Replace_Focus;
                  return;
               elsif Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_PREV_ID)) then
                  Run_Find (S, False);
                  return;
               elsif Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_NEXT_ID)) then
                  Run_Find (S, True);
                  return;
               elsif Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_CASE_ID)) then
                  S.Options.Case_Sensitive := not S.Options.Case_Sensitive;
                  Apply_Search (S);
                  return;
               elsif Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_WORD_ID)) then
                  S.Options.Whole_Word := not S.Options.Whole_Word;
                  Apply_Search (S);
                  return;
               elsif Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_REGEX_ID)) then
                  S.Options.Regular := not S.Options.Regular;
                  Apply_Search (S);
                  return;
               elsif S.Replace_Visible
                 and then Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_REPLACE_ONE_ID))
               then
                  Do_Execute (S, Replace, 0, "", Ok);
                  return;
               elsif S.Replace_Visible
                 and then Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_REPLACE_ALL_ID))
               then
                  Do_Execute (S, Replace_All, 0, "", Ok);
                  return;
               elsif Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, FIND_CLOSE_ID)) then
                  S.Find_Visible := False;
                  S.Replace_Visible := False;
                  S.Focus := Editor_Focus;
                  S.Everything := True;
                  return;
               end if;
            end if;
            for K in 1 .. (if S.Split_On then 2 else 1) loop
               if Doc (S) /= null and then Point_In_Rect (Item.X, Item.Y, S.Editor_Areas (K)) then
                  if S.Active /= K then
                     S.Active := K;
                     Text_Editors.Invalidate (S.Editors (1).all);
                     Text_Editors.Invalidate (S.Editors (2).all);
                  end if;
                  S.Focus := Editor_Focus;
                  S.Pressed_Editor := K;
                  Text_Editors.Pointer_Press (S.Editors (K).all, Item.X, Item.Y, S.Clicks, Item.Control, Item.Shift,
                                              Item.Alt);
                  return;
               end if;
            end loop;
         when Move =>
            S.Hot_Control := Controls.Hit (S.Map, Item.X, Item.Y);
            if S.Pressed_Editor > 0 then
               Text_Editors.Pointer_Drag (S.Editors (S.Pressed_Editor).all, Item.X, Item.Y);
            end if;
         when Release =>
            if S.Pressed_Editor > 0 then
               Text_Editors.Pointer_Release (S.Editors (S.Pressed_Editor).all);
               S.Pressed_Editor := 0;
            end if;
      end case;
   end Handle_Pointer;

   procedure Handle (S : in out Shell; Item : Event) is
      St : Shell_State renames S.State.all;
   begin
      St.Prepared := False;
      --  The menu bar's keyboard cues follow Alt (CuBit.UI.Menus).
      if Item.Kind in Key_Event | Pointer_Event | Modifier_Event then
         declare
            Old_Cues : constant Boolean := Menus.Cues_Shown (St.Menu);
         begin
            Menus.Set_Alt_Held (St.Menu, (if Item.Kind = Key_Event then Item.Pressed.Alt else Item.Alt));
            if Menus.Cues_Shown (St.Menu) /= Old_Cues then
               St.Dirty := Union_Rect (St.Dirty, St.Menu_Area);
               if Menus.Is_Open (St.Menu) then
                  Uncover (St, Popup_Of (St));
               end if;
            end if;
         end;
      end if;
      if Item.Kind in Key_Event | Text_Event | Pointer_Event then
         St.Occurrence_Due := St.Now + OCCURRENCE_REST_US;
      end if;
      --  Occurrences of the word under the cursor show only once it rests:
      --  a key or a press takes them away at once, so none are ever left
      --  around a word that is no longer there (or in another tab).
      if Item.Kind in Key_Event | Text_Event or else (Item.Kind = Pointer_Event and then Item.Action = Press) then
         Text_Editors.Clear_Occurrence (St.Editors (1).all);
         Text_Editors.Clear_Occurrence (St.Editors (2).all);
      end if;
      --  Tooltips follow the resting pointer; any other input hides them.
      declare
         Tip_Damage : Rect;
      begin
         if Item.Kind = Pointer_Event and then Item.Action = Move and then not Menus.Is_Open (St.Menu)
           and then not St.Palette_On and then not Dialogs.Is_Open (St.File_Dialog)
           and then not MD.Is_Open (St.Help_Dialog)
         then
            Tooltips.Pointer_At (St.Tip, St.Tips, St.Map, Item.X, Item.Y, St.Now / MICROSECONDS_PER_MILLISECOND,
                                 Tip_Damage);
         else
            Tooltips.Dismiss (St.Tip, Tip_Damage);
         end if;
         Uncover (St, Tip_Damage);
      end;
      if Item.Kind = Wheel_Event then
         Close_Menu (St);
      end if;
      case Item.Kind is
         when Key_Event => Handle_Key (St, Item.Pressed);
         when Text_Event => Handle_Text (St, Item.Text (1 .. Item.Text_Length));
         when Pointer_Event => Handle_Pointer (St, Item);
         when Wheel_Event =>
            if MD.Is_Open (St.Help_Dialog) then
               null;
            elsif Dialogs.Is_Open (St.File_Dialog) then
               Dialog_Wheel (St, Item);
            elsif St.Palette_On then
               null;
            else
               for K in 1 .. (if St.Split_On then 2 else 1) loop
                  if Doc (St) /= null and then Point_In_Rect (Item.X, Item.Y, St.Editor_Areas (K)) then
                     Text_Editors.Wheel (St.Editors (K).all, Item.Steps);
                  end if;
               end loop;
            end if;
         when Resize_Event =>
            St.Everything := True;
         when Modifier_Event =>
            null;
      end case;
   end Handle;

   ---------------------------------------------------------------------------
   --  Background work.

   procedure Pump_Load (S : in out Shell_State; Changed : in out Boolean) is
      T : constant Tab_Count := S.Load_Tab;
   begin
      if T = 0 then
         return;
      end if;
      declare
         D : constant Document_Access := S.Tab_List (T).Doc;
         Got : Natural;
         Status : Text_Hosts.File_Status := Text_Hosts.Pending;
         Ok : Boolean := True;
      begin
         for Step in 1 .. CHUNKS_PER_PUMP loop
            Poll_Load (S.Host.all, S.Chunk (1 .. Natural'Min (CHUNK_BYTES, Chunk_Limit (S.Host.all))), Got, Status);
            if Status = Text_Hosts.Busy then
               Status := Text_Hosts.Pending;
            end if;
            if Got > 0 then
               Load_Chunk (D.all, S.Chunk (1 .. Got), Ok);
               S.Tab_List (T).Loaded := S.Tab_List (T).Loaded + Byte_Count (Got);
               Changed := True;
            end if;
            exit when Status /= Text_Hosts.Pending or else not Ok or else Got = 0;
         end loop;
         if not Ok then
            Say (S, Display_Name (S.Host.all, Name (D.all)) & ": larger than its capacity; stopped");
            Status := Text_Hosts.Done;
         end if;
         if Status = Text_Hosts.Done and then S.Tab_List (T).Quiet then
            End_Load (D.all);
            S.Tab_List (T).Loading := False;
            S.Tab_List (T).Quiet := False;
            S.Load_Tab := 0;
            S.Last_Probe := Found;
            Changed := True;
            S.Everything := True;
            Say (S, "Restored unsaved work from the last shutdown: " & Display_Name (S.Host.all, Name (D.all))
                    & "; save it to keep it");
         elsif Status = Text_Hosts.Done then
            End_Load (D.all);
            S.Tab_List (T).Loading := False;
            S.Load_Tab := 0;
            Changed := True;
            S.Everything := True;
            Say (S, "Opened " & Display_Name (S.Host.all, Name (D.all)) & ":" & Line_Number'Image (Line_Total (D.all)) & " lines, "
                    & Image (Long_Long_Integer (Length (D.all))) & " bytes in"
                    & Unsigned_64'Image ((S.Now - S.Tab_List (T).Started_Us) / MICROSECONDS_PER_MILLISECOND) & " ms");
         elsif Status /= Text_Hosts.Pending and then S.Tab_List (T).Quiet then
            --  No recovery copy there: no tab, no message.
            End_Load (D.all);
            S.Tab_List (T).Loading := False;
            S.Load_Tab := 0;
            S.Last_Probe := Missing;
            S.Quiet_Close := T;
            Changed := True;
         elsif Status /= Text_Hosts.Pending then
            End_Load (D.all);
            S.Tab_List (T).Loading := False;
            S.Load_Tab := 0;
            Say (S, Display_Name (S.Host.all, Name (D.all)) & ": read failed");
         end if;
      end;
   end Pump_Load;

   procedure Pump_Inner (S : in out Shell; Budget : Work_Budget; Busy, Changed : out Boolean);

   procedure Pump (S : in out Shell; Budget : Work_Budget; Busy, Changed : out Boolean) is
      St : Shell_State renames S.State.all;
   begin
      --  A missing recovery copy's quiet tab, before anything holds its document.
      if St.Quiet_Close in 1 .. St.Count then
         Close_Tab (St, St.Quiet_Close);
      end if;
      St.Quiet_Close := 0;
      Pump_Inner (S, Budget, Busy, Changed);
   end Pump;

   procedure Pump_Inner (S : in out Shell; Budget : Work_Budget; Busy, Changed : out Boolean) is
      St : Shell_State renames S.State.all;
      D : constant Document_Access := Doc (St);
   begin
      Busy := False;
      Changed := False;
      Pump_Load (St, Changed);
      if St.Load_Tab /= 0 then
         Busy := True;
      end if;
      if St.Phase /= Idle then
         Pump_Save (St);
         Busy := True;
         Changed := True;
      end if;
      if St.Paste_Pending then
         Poll_Paste (St);
         Changed := True;
      end if;
      if D /= null then
         declare
            Highlight_Busy, Highlight_Changed : Boolean;
         begin
            Highlight_Pump (D.all, Natural'Min (Budget, HIGHLIGHT_BUDGET), Highlight_Busy, Highlight_Changed);
            if Highlight_Changed or else Text_Editors.Guessed_Highlight (Editor (St).all) then
               Changed := True;
            end if;
            Busy := Busy or else Highlight_Busy;
         end;
         if St.Finding then
            declare
               Status : Search_Status;
            begin
               Find (D.all, St.Find_Forward, FIND_BUDGET, Status);
               St.Finding := Status = Searching;
               if Status = Found then
                  Text_Editors.Reveal_Primary (Editor (St).all);
               elsif Status = Not_Found then
                  Say (St, "Not found: " & Field_Text (St.Find_Field));
               end if;
               Busy := Busy or else St.Finding;
               Changed := True;
            end;
         end if;
         if St.Find_Visible and then not St.Count_Done and then Search_Pattern (D.all)'Length > 0 then
            Count_Matches (D.all, COUNT_BUDGET, St.Match_Total, St.Count_Done);
            Busy := Busy or else not St.Count_Done;
            Changed := True;
         end if;
      end if;
      if St.Occurrence_Due /= Unsigned_64'Last and then St.Now >= St.Occurrence_Due then
         St.Occurrence_Due := Unsigned_64'Last;
         if D /= null then
            Text_Editors.Refresh_Occurrence (St.Editors (1).all);
            Text_Editors.Refresh_Occurrence (St.Editors (2).all);
            Changed := True;
         end if;
      end if;
      if St.Message_Length > 0 and then St.Now >= St.Message_Until then
         St.Message_Length := 0;
         Changed := True;
      end if;
      declare
         Tip_Damage : Rect;
      begin
         Tooltips.Tick (St.Tip, St.Tips, St.Now / MICROSECONDS_PER_MILLISECOND, Tip_Damage);
         if not Is_Empty (Tip_Damage) then
            Uncover (St, Tip_Damage);
            Changed := True;
         end if;
      end;
      if Changed then
         St.Prepared := False;
      end if;
   end Pump_Inner;

   ---------------------------------------------------------------------------
   --  Drawing.

   function Tab_Label (S : Shell_State; T : Tab_Index) return String is
      D : constant Document_Access := S.Tab_List (T).Doc;
      Full : constant String := Name (D.all);
      Slash : Natural := 0;
   begin
      for I in Full'Range loop
         if Full (I) = '/' then
            Slash := I;
         end if;
      end loop;
      return Full (Natural'Max (Full'First, Slash + 1) .. Full'Last) & (if Modified (D.all) then " *" else "")
        & (if S.Tab_List (T).Loading and then Expected_Bytes (D.all) > 0 then
              " (" & Image (Long_Long_Integer (S.Tab_List (T).Loaded * 100 / Expected_Bytes (D.all))) & "%)"
           else "");
   end Tab_Label;

   function Status_Lead_Text (S : Shell_State) return String is
      D : constant Document_Access := Doc (S);
   begin
      if D = null then
         return (if S.Message_Length > 0 then S.Message (1 .. S.Message_Length) else "");
      end if;
      declare
         P : constant Text_Cursors.Selection := Primary (D.all);
         L : constant Line_Number := Line_Of (D.all, P.Head);
         Start : constant Byte_Offset := Line_Start (D.all, L);
         Column : constant Natural :=
           (if P.Head - Start <= SEGMENT_BYTES
            then Text_Layout.Column_Of (Slice (D.all, Start, P.Head), Natural (P.Head - Start) + 1,
                                        Text_Editors.Settings (Editor (S).all).Tab) + 1
            else Natural (P.Head - Start) + 1);
         Selected : constant Byte_Count := Text_Cursors.Last_Of (P) - Text_Cursors.First_Of (P);
         Pos_Part : constant String :=
           "Ln" & Line_Number'Image (L) & ", Col" & Natural'Image (Column)
           & (if Selection_Count (D.all) > 1 then "  " & Image (Long_Long_Integer (Selection_Count (D.all))) & " cursors"
              elsif Selected > 0 then "  " & Image (Long_Long_Integer (Selected)) & " selected" else "");
      begin
         if S.Message_Length > 0 then
            return Pos_Part & "   " & S.Message (1 .. S.Message_Length);
         else
            return Pos_Part;
         end if;
      end;
   end Status_Lead_Text;

   function Status_Right_Text (S : Shell_State) return String is
      D : constant Document_Access := Doc (S);
   begin
      if D = null then
         return "";
      end if;
      return
        (if S.Overlay then "frame" & Unsigned_64'Image (S.Last_Render_Us) & " us, worst"
             & Unsigned_64'Image (S.Worst_Render_Us) & " us, pump" & Unsigned_64'Image (S.Last_Pump_Us)
             & " us, rows" & Natural'Image (S.Painted) & ", pieces" & Natural'Image (Pieces_Used (D.all)) & "   "
         else "")
        & (if S.Modal then Text_Modal.Mode_Name (S.Modal_State) & "   " else "")
        & (if Text_Editors.Wrap_On (Editor (S).all) then "Wrap   " else "")
        & Text_Syntax.Name_Of (Language (D.all)) & "   UTF-8   " & (if Uses_CRLF (D.all) then "CRLF" else "LF")
        & (if S.Phase /= Idle then "   Saving..."
           elsif Loading (D.all) then "   Opening..."
           elsif Modified (D.all) then "   Modified"
           else "");
   end Status_Right_Text;

   function Status_Text (S : Shell_State) return String is
     (Status_Lead_Text (S) & "|" & Status_Right_Text (S));

   function Find_Text (S : Shell_State) return String is
     (Field_Text (S.Find_Field) & "|" & Field_Text (S.Replace_Field) & "|" & Boolean'Image (S.Replace_Visible)
      & Boolean'Image (S.Options.Case_Sensitive) & Boolean'Image (S.Options.Whole_Word)
      & Boolean'Image (S.Options.Regular) & Natural'Image (Focus_Kind'Pos (S.Focus)) & Natural'Image (S.Match_Total)
      & Boolean'Image (S.Count_Done) & Boolean'Image (S.Search_Bad)
      & Natural'Image (CuBit.UI.Editor.Cursor (S.Find_Field)) & Natural'Image (CuBit.UI.Editor.Cursor (S.Replace_Field))
      & Controls.Control_ID'Image (S.Hot_Control));

   function Palette_Text (S : Shell_State) return String is
      H : Unsigned_64 := FNV_OFFSET;
   begin
      if not S.Palette_On then
         return "off";
      end if;
      H := Mix (H, Field_Text (S.Palette_Field) & Natural'Image (S.Selected) & Natural'Image (S.Row_Count)
                   & Natural'Image (Palette_Mode'Pos (S.Mode)) & Natural'Image (CuBit.UI.Editor.Cursor (S.Palette_Field)));
      return Unsigned_64'Image (H);
   end Palette_Text;

   procedure Layout (S : in out Shell_State; Bounds : Rect) is
      D : constant Document_Access := Doc (S);
      Changed_Bounds : constant Boolean := Bounds /= S.Bounds;
      Old_Menu : constant Rect := S.Menu_Area;
      Old_Toolbar : constant Rect := S.Toolbar_Area;
      Old_Tabs : constant Rect := S.Tabs_Area;
      Old_Find : constant Rect := S.Find_Area;
      Old_Status : constant Rect := S.Status_Area;
      Old_Ed_1 : constant Rect := S.Editor_Areas (1);
      Old_Ed_2 : constant Rect := S.Editor_Areas (2);
      Has_Doc : constant Boolean := D /= null;
      Wrap_On : constant Boolean := Has_Doc and then Text_Editors.Wrap_On (Editor (S).all);
      Minimap_On : constant Boolean := Has_Doc and then Text_Editors.Minimap_On (S.Editors (1).all);
      Can_Do_Undo : constant Boolean := Has_Doc and then Can_Undo (D.all);
      Can_Do_Redo : constant Boolean := Has_Doc and then Can_Redo (D.all);
      Is_Modified : constant Boolean := Has_Doc and then Modified (D.all);
      Is_Loading : constant Boolean := Has_Doc and then Loading (D.all);
      Is_Saving : constant Boolean := S.Phase /= Idle;
      Find_Pattern : constant String := Field_Text (S.Find_Field);
      Ignored_Split : Boolean;
   begin
      if Changed_Bounds then
         S.Everything := True;
         if Bounds.w > SPLIT_DIVIDER_WIDTH then
            S.Split_Pos := (Bounds.w - SPLIT_DIVIDER_WIDTH) / 2;
         end if;
      end if;
      Ignored_Split := BR.Pull_Value (S.Map, SPLIT_ID, S.Split_Pos);
      if S.Split_Pos = 0 and then Bounds.w > SPLIT_DIVIDER_WIDTH then
         S.Split_Pos := (Bounds.w - SPLIT_DIVIDER_WIDTH) / 2;
      end if;
      S.Bounds := Bounds;

      B.Clear (S.Layout);
      if Bounds.w > 0 and then Bounds.h > 0 then
         B.Begin_App_Shell (S.Layout, Margin => 0, Spacing => 0);
            --  1. Menu bar slot (drawn by CuBit.UI.Menus).
            B.Add_Block
              (S.Layout, MENU_BAR_SLOT_ID,
               B.Expand_Hint (Minimum => 120),
               B.Fixed_Hint (MENU_BAR_HEIGHT));

            --  2. Responsive Machined Alloy toolbar with CuBit Isometric icons & Flow_Row wrapping.
            B.Begin_Toolbar
              (S.Layout, Id => TOOLBAR_SLOT_ID,
               Spacing => M.Space_S, Pad_X => M.Space_S, Pad_Y => M.Space_S);
               B.Begin_Flow_Row
                 (S.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS,
                  Align => B.Align_Center, Width_Growth => B.Fill);
                  BR.Add_Icon_Button
                    (S.Layout, "New", Tool_ID (Tool_New),
                     Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_New), Icon_Size => 16,
                     Accessible_Name => "New");
                  BR.Add_Icon_Button
                    (S.Layout, "Open", Tool_ID (Tool_Open),
                     Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_Open), Icon_Size => 16,
                     Accessible_Name => "Open");
                  BR.Add_Icon_Button
                    (S.Layout, "Save", Tool_ID (Tool_Save),
                     Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_Save), Icon_Size => 16,
                     Enabled => Has_Doc and then not Is_Loading and then not Is_Saving,
                     Accessible_Name => "Save");
                  BR.Add_Icon_Button
                    (S.Layout, "Undo", Tool_ID (Tool_Undo),
                     Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_Undo), Icon_Size => 16,
                     Enabled => Can_Do_Undo,
                     Accessible_Name => "Undo");
                  BR.Add_Icon_Button
                    (S.Layout, "Redo", Tool_ID (Tool_Redo),
                     Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_Redo), Icon_Size => 16,
                     Enabled => Can_Do_Redo,
                     Accessible_Name => "Redo");
                  BR.Add_Icon_Button
                    (S.Layout, "Find", Tool_ID (Tool_Find),
                     Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_Find), Icon_Size => 16,
                     Enabled => Has_Doc,
                     Selected => S.Find_Visible,
                     Accessible_Name => "Find");
                  BR.Add_Icon_Button
                    (S.Layout, "Commands", Tool_ID (Tool_Palette),
                     Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_Commands), Icon_Size => 16,
                     Accessible_Name => "Commands");
                  B.Add_Checkbox (S.Layout, "Split", S.Split_On, Tool_ID (Tool_Split), Enabled => Has_Doc);
                  B.Add_Checkbox (S.Layout, "Wrap", Wrap_On, Tool_ID (Tool_Wrap), Enabled => Has_Doc);
                  B.Add_Checkbox (S.Layout, "Minimap", Minimap_On, Tool_ID (Tool_Minimap), Enabled => Has_Doc);
                  --  Exception-only badges (HIG: never put badges on healthy/saved state).
                  if Is_Saving then
                     B.Add_Badge (S.Layout, "Saving", B.Badge_Neutral);
                  elsif Is_Loading then
                     B.Add_Badge (S.Layout, "Opening", B.Badge_Neutral);
                  elsif Is_Modified then
                     B.Add_Badge (S.Layout, "Modified", B.Badge_Danger);
                  end if;
                  if S.Modal then
                     B.Add_Badge (S.Layout, "Modal: " & Text_Modal.Mode_Name (S.Modal_State), B.Badge_Neutral);
                  end if;
                  B.Add_Context_Help
                    (S.Layout, HELP_ID,
                     Title => "CuBit Text",
                     Text  => "Quick editor guide and keyboard shortcuts." & ASCII.LF
                              & "Ctrl+P opens Go to Anything (files, :line, @symbol). "
                              & "Ctrl+Shift+P opens the Command Palette. "
                              & "Ctrl+F finds text, Ctrl+H opens Replace, Alt+Shift+Up/Down adds "
                              & "multiple cursors, and F9 toggles modal editing.");
               B.End_Box (S.Layout);
            B.End_Box (S.Layout);

            --  3. Document tab strip (when documents are open).
            if S.Count > 0 then
               B.Add_Block
                 (S.Layout, TABS_SLOT_ID,
                  B.Expand_Hint (Minimum => 120),
                  B.Fixed_Hint (TAB_HEIGHT));
            end if;

            --  4. Document editor canvas, resizable split view, or calm CuBit Isometric empty state.
            if not Has_Doc then
               B.Begin_Panel
                 (S.Layout, Sunken => False, Padding => M.Space_XL, Spacing => M.Space_M,
                  Width_Growth => B.Fill, Height_Growth => B.Fill);
                  B.Add_Glue (S.Layout);
                  B.Begin_Column
                    (S.Layout, Spacing => M.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Icon (S.Layout, Text_Icons.SLOT_HERO_TEXT, Edge => 48);
                     B.Add_Label (S.Layout, "No Document Open", B.Heading_Text);
                     B.Add_Label
                       (S.Layout,
                        "Create a new document or open a file.",
                        B.Muted_Text);
                     B.Begin_Flow_Row
                       (S.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS,
                        Align => B.Align_Center, Width_Growth => B.Shrink_Wrap);
                        BR.Add_Icon_Button
                          (S.Layout, "New Document", EMPTY_NEW_ID,
                           Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_New), Icon_Size => 16,
                           Tone => B.Button_Accent,
                           Shortcut => UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.N));
                        BR.Add_Icon_Button
                          (S.Layout, "Open File", EMPTY_OPEN_ID,
                           Icon_Slot => Text_Icons.Toolbar_Slot (Text_Icons.Icon_Open), Icon_Size => 16,
                           Shortcut => UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.O));
                     B.End_Box (S.Layout);
                  B.End_Box (S.Layout);
                  B.Add_Glue (S.Layout);
               B.End_Box (S.Layout);
            elsif S.Split_On then
               declare
                  Min_Pane : constant B.Extent :=
                    (if Bounds.w >= 400 then 160 else Natural'Max (80, (Bounds.w - SPLIT_DIVIDER_WIDTH) / 3));
                  Clamped_Pos : constant Natural :=
                    Natural'Max
                      (Min_Pane,
                       Natural'Min
                         (S.Split_Pos,
                          Natural'Max (Min_Pane, Bounds.w - Min_Pane - SPLIT_DIVIDER_WIDTH)));
               begin
                  B.Begin_Split
                    (S.Layout, SPLIT_ID,
                     Position => Clamped_Pos,
                     Vertical => True,
                     Min_First => Min_Pane,
                     Min_Second => Min_Pane,
                     Divider_Size => SPLIT_DIVIDER_WIDTH);
                     B.Begin_Column (S.Layout, Spacing => 0, Width_Growth => B.Fill, Height_Growth => B.Fill);
                        B.Add_Block
                          (S.Layout, PANE_HEADER_1_ID,
                           B.Expand_Hint (Minimum => 80), B.Fixed_Hint (PANE_HEADER_HEIGHT));
                        B.Add_Block
                          (S.Layout, EDITOR_1_ID,
                           B.Expand_Hint (Minimum => 80), B.Expand_Hint (Minimum => 48), Scrolls => True);
                     B.End_Box (S.Layout);
                     B.Begin_Column (S.Layout, Spacing => 0, Width_Growth => B.Fill, Height_Growth => B.Fill);
                        B.Add_Block
                          (S.Layout, PANE_HEADER_2_ID,
                           B.Expand_Hint (Minimum => 80), B.Fixed_Hint (PANE_HEADER_HEIGHT));
                        B.Add_Block
                          (S.Layout, EDITOR_2_ID,
                           B.Expand_Hint (Minimum => 80), B.Expand_Hint (Minimum => 48), Scrolls => True);
                     B.End_Box (S.Layout);
                  B.End_Box (S.Layout);
               end;
            else
               B.Add_Block
                 (S.Layout, EDITOR_1_ID,
                  B.Expand_Hint (Minimum => 120),
                  B.Expand_Hint (Minimum => 48),
                  Scrolls => True);
            end if;

            --  5. Responsive Find / Replace bar (wraps cleanly via Begin_Flow_Row on narrow windows).
            if S.Find_Visible then
               B.Begin_Panel
                 (S.Layout, Id => FIND_BAR_SLOT_ID, Sunken => False,
                  Padding => M.Space_S, Spacing => M.Space_XS);
                  B.Begin_Flow_Row
                    (S.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS,
                     Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Label (S.Layout, "Find", B.Body_Text);
                     B.Add_Block
                       (S.Layout, FIND_FIELD_ID,
                        B.Fixed_Hint (FIND_FIELD_WIDTH),
                        B.Fixed_Hint (FIELD_HEIGHT));
                     B.Add_Button (S.Layout, "Prev", FIND_PREV_ID);
                     B.Add_Button (S.Layout, "Next", FIND_NEXT_ID);
                     B.Add_Checkbox (S.Layout, "Case", S.Options.Case_Sensitive, FIND_CASE_ID);
                     B.Add_Checkbox (S.Layout, "Whole word", S.Options.Whole_Word, FIND_WORD_ID);
                     B.Add_Checkbox (S.Layout, "Regex", S.Options.Regular, FIND_REGEX_ID);
                     if S.Replace_Visible then
                        B.Add_Gap (S.Layout, M.Space_M);
                        B.Add_Label (S.Layout, "Replace", B.Body_Text);
                        B.Add_Block
                          (S.Layout, REPLACE_FIELD_ID,
                           B.Fixed_Hint (FIND_FIELD_WIDTH),
                           B.Fixed_Hint (FIELD_HEIGHT));
                        B.Add_Button (S.Layout, "Replace", FIND_REPLACE_ONE_ID);
                        B.Add_Button (S.Layout, "All", FIND_REPLACE_ALL_ID);
                     end if;
                     if S.Search_Bad then
                        B.Add_Badge (S.Layout, "Invalid Pattern", B.Badge_Danger);
                     elsif Find_Pattern'Length > 0 and then S.Count_Done and then S.Match_Total = 0 then
                        B.Add_Badge (S.Layout, "No Matches", B.Badge_Danger);
                     elsif Find_Pattern'Length > 0 then
                        declare
                           Msg : constant String :=
                             Image (Long_Long_Integer (S.Match_Total))
                             & (if S.Match_Total = 1 then " match" else " matches")
                             & (if S.Count_Done then "" else "...");
                        begin
                           B.Add_Label (S.Layout, Msg, B.Muted_Text);
                        end;
                     end if;
                     B.Add_Button (S.Layout, "Close", FIND_CLOSE_ID, Tone => B.Button_Quiet);
                  B.End_Box (S.Layout);
               B.End_Box (S.Layout);
            end if;

            --  6. Quiet status bar with raised shortcut keycaps.
            B.Add_Status_Bar (S.Layout, STATUS_SLOT_ID);
         B.End_Box (S.Layout);

         B.Arrange (S.Layout, Bounds);
      end if;

      S.Menu_Area := B.Bounds (S.Layout, MENU_BAR_SLOT_ID);
      S.Toolbar_Area := B.Bounds (S.Layout, TOOLBAR_SLOT_ID);
      S.Tabs_Area := (if S.Count > 0 then B.Bounds (S.Layout, TABS_SLOT_ID) else (others => 0));
      S.Find_Area := (if S.Find_Visible then B.Bounds (S.Layout, FIND_BAR_SLOT_ID) else (others => 0));
      S.Status_Area := B.Bounds (S.Layout, STATUS_SLOT_ID);
      S.Find_Box := (if S.Find_Visible then B.Bounds (S.Layout, FIND_FIELD_ID) else (others => 0));
      S.Replace_Box :=
        (if S.Find_Visible and then S.Replace_Visible then B.Bounds (S.Layout, REPLACE_FIELD_ID) else (others => 0));
      if Has_Doc then
         S.Editor_Areas (1) := B.Bounds (S.Layout, EDITOR_1_ID);
         if S.Split_On then
            S.Editor_Areas (2) := B.Bounds (S.Layout, EDITOR_2_ID);
            S.Header_Areas (1) := B.Bounds (S.Layout, PANE_HEADER_1_ID);
            S.Header_Areas (2) := B.Bounds (S.Layout, PANE_HEADER_2_ID);
         else
            S.Editor_Areas (2) := (others => 0);
            S.Header_Areas := [others => (others => 0)];
         end if;
      else
         S.Editor_Areas := [others => (others => 0)];
         S.Header_Areas := [others => (others => 0)];
      end if;

      if S.Menu_Area /= Old_Menu or else S.Toolbar_Area /= Old_Toolbar
        or else S.Tabs_Area /= Old_Tabs or else S.Find_Area /= Old_Find
        or else S.Status_Area /= Old_Status or else S.Editor_Areas (1) /= Old_Ed_1
        or else S.Editor_Areas (2) /= Old_Ed_2
      then
         S.Everything := True;
      end if;

      S.Palette_Area :=
        (Bounds.x + (if Bounds.w > PALETTE_WIDTH then (Bounds.w - PALETTE_WIDTH) / 2 else 0),
         S.Toolbar_Area.y + PALETTE_TOP,
         Natural'Min (PALETTE_WIDTH, Bounds.w),
         FIELD_HEIGHT + 3 * MARGIN + Natural'Min (PALETTE_SHOWN, Natural'Max (S.Row_Count, 1)) * PALETTE_ROW_HEIGHT);
      for K in 1 .. 2 loop
         Text_Editors.Set_Area (S.Editors (K).all, S.Editor_Areas (K));
      end loop;
   end Layout;

   procedure Set_Bounds (S : in out Shell; Bounds : CuBit.UI.Rect) is
   begin
      if Bounds /= S.State.Bounds then
         S.State.Bounds := Bounds;
         S.State.Everything := True;
         S.State.Prepared := False;
      end if;
   end Set_Bounds;

   procedure Take_Damage (S : in out Shell; Area : out CuBit.UI.Rect) is
      St : Shell_State renames S.State.all;
      Result : Rect := St.Dirty;
      Old_Palette : constant Rect := St.Palette_Area;
   begin
      Layout (St, St.Bounds);
      if Doc (St) /= null then
         for K in 1 .. (if St.Split_On then 2 else 1) loop
            declare
               Damage : Rect;
            begin
               Text_Editors.Set_Show_Matches (St.Editors (K).all, St.Find_Visible);
               Text_Editors.Prepare (St.Editors (K).all, St.Colors, St.Focus = Editor_Focus and then K = St.Active
                                                                    and then not St.Palette_On
                                                                    and then not Dialogs.Is_Open (St.File_Dialog)
                                                                    and then not MD.Is_Open (St.Help_Dialog),
                                     Damage);
               Result := Union_Rect (Result, Damage);
            end;
         end loop;
      end if;
      St.Menu_Model := Build_Menus (St);
      St.Menu_Hash := Mix (FNV_OFFSET, Menu_Text (St));
      St.Toolbar_Hash := Mix (FNV_OFFSET, Controls.Control_ID'Image (St.Hot_Control)
                                          & Boolean'Image (St.Split_On)
                                          & Boolean'Image (Doc (St) /= null and then Can_Undo (Doc (St).all))
                                          & Boolean'Image (Doc (St) /= null and then Can_Redo (Doc (St).all))
                                          & Boolean'Image (Doc (St) /= null and then Modified (Doc (St).all))
                                          & Boolean'Image (Doc (St) /= null and then Loading (Doc (St).all))
                                          & Boolean'Image (St.Phase /= Idle)
                                          & Boolean'Image (St.Modal)
                                          & (if St.Modal then Text_Modal.Mode_Name (St.Modal_State) else "")
                                          & Boolean'Image (St.Find_Visible)
                                          & Boolean'Image (Text_Editors.Wrap_On (Editor (St).all))
                                          & Boolean'Image (Text_Editors.Minimap_On (St.Editors (1).all))
                                          & Boolean'Image (MD.Is_Open (St.Help_Dialog)));
      declare
         Tabs : Unsigned_64 := Mix (FNV_OFFSET, Natural'Image (St.Current) & Natural'Image (St.Active)
                                               & Boolean'Image (St.Split_On) & Natural'Image (Focus_Kind'Pos (St.Focus)));
      begin
         for T in 1 .. St.Count loop
            Tabs := Mix (Tabs, Tab_Label (St, T));
         end loop;
         St.Tabs_Hash := Tabs;
      end;
      St.Status_Hash := Mix (FNV_OFFSET, Status_Text (St));
      St.Find_Hash := Mix (FNV_OFFSET, (if St.Find_Visible then Find_Text (St) else "closed"));
      St.Palette_Hash := Mix (FNV_OFFSET, Palette_Text (St));
      declare
         Popup : constant Rect := Popup_Of (St);
      begin
         if St.Menu_Hash /= St.Drawn_Menu or else Popup /= St.Popup_Area then
            Result := Union_Rect (Union_Rect (Result, St.Menu_Area), Popup);
            if Popup /= St.Popup_Area then
               Uncover (St, St.Popup_Area);
               Result := Union_Rect (Result, St.Dirty);
            end if;
            St.Popup_Area := Popup;
         end if;
      end;
      if St.Everything then
         Result := St.Bounds;
      else
         if St.Toolbar_Hash /= St.Drawn_Toolbar then
            Result := Union_Rect (Result, St.Toolbar_Area);
         end if;
         if St.Tabs_Hash /= St.Drawn_Tabs then
            Result := Union_Rect (Union_Rect (Union_Rect (Result, St.Tabs_Area), St.Header_Areas (1)),
                                  St.Header_Areas (2));
         end if;
         if St.Status_Hash /= St.Drawn_Status then
            Result := Union_Rect (Result, St.Status_Area);
         end if;
         if St.Find_Hash /= St.Drawn_Find then
            Result := Union_Rect (Result, St.Find_Area);
         end if;
         if St.Palette_Hash /= St.Drawn_Palette then
            Result := Union_Rect (Union_Rect (Result, St.Palette_Area), Old_Palette);
            --  What the palette covered shows again.
            Text_Editors.Invalidate (St.Editors (1).all);
            Text_Editors.Invalidate (St.Editors (2).all);
            if not St.Palette_On then
               Result := Union_Rect (Result, Old_Palette);
            end if;
         end if;
         if St.Palette_On and then Intersects (Result, St.Palette_Area) then
            Result := Union_Rect (Result, St.Palette_Area);
         end if;
         if Dialogs.Is_Open (St.File_Dialog) then
            declare
               Dialog_Box : constant Rect := Dialogs.Bounds (St.File_Dialog, St.Bounds.w, St.Bounds.h);
            begin
               if Intersects (Result, Dialog_Box) then
                  Result := Union_Rect (Result, Dialog_Box);
               end if;
            end;
         end if;
         if MD.Is_Open (St.Help_Dialog) then
            MD.Layout (St.Help_Dialog, St.Bounds);
            if Intersects (Result, MD.Area (St.Help_Dialog)) then
               Result := Union_Rect (Result, MD.Area (St.Help_Dialog));
            end if;
         end if;
      end if;
      St.Dirty := (others => 0);
      St.Prepared := True;
      Area := Result;
   end Take_Damage;

   procedure Draw_Tabs (S : Shell_State; C : Canvas) is
      Colors : constant Theme := Current_Theme;
   begin
      Draw_Tab_Strip (C, S.Tabs_Area, Colors);
      for T in 1 .. S.Count loop
         Draw_Tab (C, Tab_Box (S, T), Colors, Selected => T = S.Current, Hot => False, Active => T = S.Current,
                   label => Tab_Label (S, T));
      end loop;
   end Draw_Tabs;

   procedure Draw_Find_Fields (S : in out Shell_State; C : Canvas; Bounds : Rect) is
      Colors : constant Theme := Current_Theme;
      FC : constant Canvas := With_Clip (C, S.Find_Area);
   begin
      if not Is_Empty (S.Find_Box) then
         Controls.Add (S.Map, FIND_FIELD_ID, S.Find_Box, Bounds, Pointer_Text);
         Controls.Record_Semantic (S.Map, FIND_FIELD_ID, A11y.Role_Text_Field, S.Find_Box, "Find");
         Draw_Text_Edit_Field
           (FC, S.Find_Box, Colors, CuBit.UI.Editor.Content (S.Find_Field),
            CuBit.UI.Editor.Cursor (S.Find_Field) - 1,
            CuBit.UI.Editor.Selection_First (S.Find_Field) - 1,
            CuBit.UI.Editor.Selection_Last (S.Find_Field) - 1,
            focused => S.Focus = Find_Focus, hot => False, placeholder => "Find...");
      end if;
      if S.Replace_Visible and then not Is_Empty (S.Replace_Box) then
         Controls.Add (S.Map, REPLACE_FIELD_ID, S.Replace_Box, Bounds, Pointer_Text);
         Controls.Record_Semantic (S.Map, REPLACE_FIELD_ID, A11y.Role_Text_Field, S.Replace_Box, "Replace");
         Draw_Text_Edit_Field
           (FC, S.Replace_Box, Colors, CuBit.UI.Editor.Content (S.Replace_Field),
            CuBit.UI.Editor.Cursor (S.Replace_Field) - 1,
            CuBit.UI.Editor.Selection_First (S.Replace_Field) - 1,
            CuBit.UI.Editor.Selection_Last (S.Replace_Field) - 1,
            focused => S.Focus = Replace_Focus, hot => False, placeholder => "Replace...");
      end if;
   end Draw_Find_Fields;

   procedure Draw_Status (S : Shell_State; C : Canvas) is
      Colors : constant Theme := Current_Theme;
      Hints : SL.Line;
      D : constant Document_Access := Doc (S);
      Lead : constant String := Status_Lead_Text (S);
      Right : constant String := Status_Right_Text (S);
   begin
      SL.Clear (Hints);
      if S.Message_Length = 0 then
         if D /= null then
            SL.Add_Hint (Hints, UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.S), "Save");
            SL.Add_Hint (Hints, UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.F), "Find");
            SL.Add_Hint (Hints, UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.P), "Go to");
            SL.Add_Hint (Hints, UI_Keys."+" (UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.Shift), UI_Keys.P), "Commands");
         else
            SL.Add_Hint (Hints, UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.N), "New");
            SL.Add_Hint (Hints, UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.O), "Open");
            SL.Add_Hint (Hints, UI_Keys."+" (UI_Keys."+" (UI_Keys.Ctrl, UI_Keys.Shift), UI_Keys.P), "Commands");
         end if;
      end if;
      SL.Draw (C, S.Status_Area, Colors, Lead, Hints, Right);
   end Draw_Status;

   procedure Draw_Palette (S : Shell_State; C : Canvas) is
      Colors : constant Theme := Current_Theme;
      Box : constant Rect := S.Palette_Area;
      Field_Box : constant Rect := (Box.x + MARGIN, Box.y + MARGIN, Natural'Max (0, Box.w - 2 * MARGIN), FIELD_HEIGHT);
      First_Shown : constant Natural := (if S.Selected > PALETTE_SHOWN then S.Selected - PALETTE_SHOWN + 1 else 1);
      Prompt : constant String :=
        (case S.Mode is
            when Commands_Mode => "",
            when Line_Mode => "Line number, then Enter",
            when Anything_Mode => "File name, :line or @symbol",
            when Open_Mode => "Open a granted file",
            when Argument_Mode => Qualified_Name (S.Pending) & ": the argument, then Enter");
   begin
      Fill_Rect (C, (Box.x + 3, Box.y + 3, Box.w, Box.h), Colors.shadow);
      Draw_Raised_Box (C, Box, Colors);
      Stroke_Rect (C, Box, Colors.darkShadow, Colors.darkShadow);
      Draw_Text_Edit_Field (C, Field_Box, Colors, Field_Text (S.Palette_Field), CuBit.UI.Editor.Cursor (S.Palette_Field) - 1,
                            CuBit.UI.Editor.Selection_First (S.Palette_Field) - 1,
                            CuBit.UI.Editor.Selection_Last (S.Palette_Field) - 1, True, False,
                            suggestion => (if Field_Text (S.Palette_Field)'Length = 0 then Prompt else ""));
      for K in 0 .. PALETTE_SHOWN - 1 loop
         exit when First_Shown + K > S.Row_Count;
         declare
            Row : constant Positive := First_Shown + K;
            Line_Box : constant Rect :=
              (Box.x + MARGIN, Field_Box.y + FIELD_HEIGHT + MARGIN + K * PALETTE_ROW_HEIGHT, Field_Box.w,
               PALETTE_ROW_HEIGHT);
            Text : constant String := Row_Text (S, Row);
            Bar1 : Natural := Text'First;
            Text_Y : constant Natural := Line_Box.y + (PALETTE_ROW_HEIGHT - UI_Text_Height) / 2;
            Selected : constant Boolean := Row = S.Selected;
            Ink : constant Color := (if Selected then Colors.selectionText else Colors.text);
            Quiet : constant Color := (if Selected then Colors.selectionText else Colors.muted);
         begin
            if Selected then
               Fill_Rect (C, Line_Box, Colors.selection);
            end if;
            while Bar1 <= Text'Last and then Text (Bar1) /= '|' loop
               Bar1 := Bar1 + 1;
            end loop;
            declare
               Bar2 : Natural := Bar1 + 1;
               Code_X : constant Natural := Line_Box.x + Line_Box.w / 2 + 16;
               Title_Max_W : constant Natural := (if Code_X > Line_Box.x + 14 then Code_X - Line_Box.x - 14 else 40);
               Right_Limit : Natural := Line_Box.x + Line_Box.w - 8;
            begin
               while Bar2 <= Text'Last and then Text (Bar2) /= '|' loop
                  Bar2 := Bar2 + 1;
               end loop;
               --  Render command shortcut as a raised keycap when available.
               if Bar2 + 1 <= Text'Last then
                  declare
                     Keys_Str : constant String := Text (Bar2 + 1 .. Text'Last);
                     Has_Cmd : constant Boolean :=
                       S.Mode = Commands_Mode and then Row <= S.Row_Count
                       and then S.Rows (Row).Kind = Command_Row;
                     UI_C : constant UI_Keys.Chord :=
                       (if Has_Cmd then To_Keys (Binding (S.Rows (Row).Item))
                        else UI_Keys.No_Chord);
                  begin
                     if UI_Keys.Is_Chord (UI_C) then
                        declare
                           CW : constant Natural := CuBit.UI.Keycaps.Width (UI_C);
                           CX : constant Natural :=
                             (if Line_Box.x + Line_Box.w > CW + 8 then Line_Box.x + Line_Box.w - CW - 8 else Line_Box.x);
                           CY : constant Natural :=
                             Line_Box.y + (if PALETTE_ROW_HEIGHT > CuBit.UI.Keycaps.Height
                                           then (PALETTE_ROW_HEIGHT - CuBit.UI.Keycaps.Height) / 2 else 0);
                        begin
                           CuBit.UI.Keycaps.Draw (With_Clip (C, Line_Box), CX, CY, UI_C, Colors);
                           if CX > 8 then Right_Limit := CX - 8; end if;
                        end;
                     else
                        declare
                           KW : constant Natural := UI_Text_Width (Keys_Str);
                        begin
                           Draw_UI_Text_Transparent
                             (With_Clip (C, Line_Box), Line_Box.x + Line_Box.w - KW - 8, Text_Y, Keys_Str, Quiet);
                           if Line_Box.x + Line_Box.w > KW + 16 then
                              Right_Limit := Line_Box.x + Line_Box.w - KW - 16;
                           end if;
                        end;
                     end if;
                  end;
               end if;
               Draw_UI_Text_Transparent
                 (With_Clip (C, Line_Box), Line_Box.x + 6, Text_Y,
                  Fit_UI_Text (Text (Text'First .. Bar1 - 1), Title_Max_W), Ink);
               if Bar2 - 1 >= Bar1 + 1 and then Right_Limit > Code_X + 12 then
                  Draw_Code_Text_Transparent
                    (With_Clip (C, Line_Box), Code_X, Text_Y,
                     Fit_Code_Text (Text (Bar1 + 1 .. Bar2 - 1), Right_Limit - Code_X), Quiet);
               end if;
               --  The characters the query matched, underlined: in the CCL
               --  name when it matched there, else in the title.
               declare
                  Query : constant String := Field_Text (S.Palette_Field);
                  Title : constant String := Text (Text'First .. Bar1 - 1);
                  Code : constant String := (if Bar2 - 1 >= Bar1 + 1 then Text (Bar1 + 1 .. Bar2 - 1) else "");
                  Short : constant String :=
                    (if Code'Length > 5 and then Code (Code'First .. Code'First + 4) = "text." then Code (Code'First + 5 .. Code'Last)
                     else Code);
                  In_Code : constant Match_Marks := Matched (Query, Short);
                  In_Title : constant Match_Marks := Matched (Query, Title);
                  Under_Y : constant Natural := Text_Y + UI_Text_Height;
                  Mark : constant Color := (if Selected then Colors.selectionText else Colors.accent);
               begin
                  if Query'Length > 0 and then S.Mode in Commands_Mode | Anything_Mode | Open_Mode then
                     if (for some M of In_Code => M) then
                        for I in In_Code'Range loop
                           if In_Code (I) then
                              Fill_Rect (With_Clip (C, Line_Box),
                                         (Code_X + (Code'Length - Short'Length + I - Short'First) * Code_Text_Width ("x"),
                                          Under_Y, Code_Text_Width ("x"), 2), Mark);
                           end if;
                        end loop;
                     else
                        for I in In_Title'Range loop
                           if In_Title (I) then
                              Fill_Rect (With_Clip (C, Line_Box),
                                         (Line_Box.x + 6 + UI_Text_Width (Title (Title'First .. I - 1)), Under_Y,
                                          Natural'Max (2, UI_Text_Width (Title (I .. I))), 2), Mark);
                           end if;
                        end loop;
                     end if;
                  end if;
               end;
            end;
         end;
      end loop;
      if S.Row_Count = 0 and then S.Mode in Commands_Mode | Anything_Mode | Open_Mode then
         Draw_UI_Text_Transparent (C, Box.x + 10, Field_Box.y + FIELD_HEIGHT + MARGIN + 3, "No match", Colors.muted);
      end if;
   end Draw_Palette;

   procedure Render (S : in out Shell; C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect) is
      St : Shell_State renames S.State.all;
      Clip : Rect;
      Colors : constant Theme := Current_Theme;
      Modal_Open : constant Boolean :=
        MD.Is_Open (St.Help_Dialog) or else Dialogs.Is_Open (St.File_Dialog) or else St.Palette_On;
   begin
      if Bounds /= St.Bounds or else not St.Prepared then
         St.Bounds := Bounds;
         declare
            Ignored : Rect;
         begin
            Take_Damage (S, Ignored);
         end;
      end if;
      Clip := (if C.clipEnabled then C.clip else Bounds);
      if St.Everything then
         Text_Editors.Invalidate (St.Editors (1).all);
         Text_Editors.Invalidate (St.Editors (2).all);
      end if;

      Controls.Clear (St.Map);
      if St.A11y_Sink /= null then
         A11y.Reset (St.A11y_Sink.all);
         Controls.Attach_Accessibility (St.Map, St.A11y_Sink);
      end if;
      Tooltips.Clear (St.Tips);

      --  1. Render the CuBit.UI.Boxes layout tree (Toolbar, Flow_Row, Split sash,
      --     Empty State, Find/Replace panel, Context Help bubble).
      --     Keep paint clipping in C.clip while setting inputClip to Bounds so
      --     partial-damage repaints still register full control hit boxes.
      declare
         Whole : Canvas := C;
         Extras : constant BR.Render_Extras :=
           (Icons            => Text_Icons.Lookup'Access,
            Badges           => null,
            Tips             => St.Tips'Unchecked_Access,
            Dialog           => St.Help_Dialog'Unchecked_Access,
            Help_Art         => St.Help_Art'Unchecked_Access,
            Full_Bounds      => Bounds,
            Activate_Help_ID => St.Activate_Help_ID,
            others => <>);
         Idle_St : CuBit.UI.State.UI_State;
         Draw_UI : CuBit.UI.State.UI_State := (if Modal_Open then Idle_St else St.UI_St);
      begin
         Whole.inputClipEnabled := True;
         Whole.inputClip := Bounds;
         if Doc (St) /= null or else Modal_Open then
            Draw_UI.keyboardItem := CuBit.UI.State.Widget_ID (EDITOR_1_ID);
         else
            Draw_UI.keyboardItem := CuBit.UI.State.Widget_ID (EMPTY_NEW_ID);
         end if;
         BR.Draw (Whole, Draw_UI, St.Map, St.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         St.Activate_Help_ID := Controls.NO_CONTROL;
      end;

      --  Register toolbar tooltips (matching command captions and shortcuts).
      for T in Tool loop
         declare
            Full : constant String := Caption (Tool_Command (T));
            Name : constant String :=
              (if Full'Length > 3 and then Full (Full'Last - 2 .. Full'Last) = "..."
               then Full (Full'First .. Full'Last - 3)
               else Full);
         begin
            Tooltips.Set (St.Tips, Tool_ID (T), Name, To_Keys (Binding (Tool_Command (T))));
         end;
      end loop;

      --  2. Document tabs strip.
      if St.Count > 0 and then Intersects (Clip, St.Tabs_Area) then
         Draw_Tabs (St, C);
      end if;

      --  3. Document editor canvas(es) and split pane headers.
      St.Painted := 0;
      if Doc (St) /= null then
         for K in 1 .. (if St.Split_On then 2 else 1) loop
            if Intersects (Clip, St.Editor_Areas (K)) then
               Text_Editors.Draw (St.Editors (K).all, C);
               St.Painted := St.Painted + Text_Editors.Rows_Painted (St.Editors (K).all);
            end if;
         end loop;
         if St.Split_On then
            for K in 1 .. 2 loop
               if Intersects (Clip, St.Header_Areas (K)) then
                  declare
                     Box : constant Rect := St.Header_Areas (K);
                     Focused : constant Boolean := K = St.Active and then St.Focus = Editor_Focus;
                     Label : constant String :=
                       Display_Name (St.Host.all, Name (Doc (St).all)) & (if Modified (Doc (St).all) then " *" else "")
                       & (if K = St.Active then "" else "   (F6: focus this view)");
                  begin
                     Fill_Vertical_Gradient
                       (C, Box, (if Focused then Colors.activeTitleTop else Colors.inactiveTitleTop),
                        (if Focused then Colors.activeTitleBottom else Colors.inactiveTitleBottom));
                     Draw_UI_Text_Transparent
                       (With_Clip (C, Box), Box.x + 8, Box.y + (PANE_HEADER_HEIGHT - UI_Text_Height) / 2, Label,
                        (if Focused then Colors.selectionText else Colors.text));
                  end;
               end if;
            end loop;
         end if;
      end if;

      --  4. Find / Replace text edit fields inside their Boxes slots.
      if St.Find_Visible then
         Draw_Find_Fields (St, C, Bounds);
      end if;

      --  5. Quiet status bar with raised shortcut keycaps.
      if Intersects (Clip, St.Status_Area) then
         Draw_Status (St, C);
      end if;

      --  6. Menu bar and popup (if a menu popup is open, clear underlying controls so
      --     popup items never overlap background controls in Audit_Layout).
      if Menus.Is_Open (St.Menu) then
         Controls.Clear (St.Map);
         if St.A11y_Sink /= null then
            A11y.Reset (St.A11y_Sink.all);
            Controls.Attach_Accessibility (St.Map, St.A11y_Sink);
         end if;
      end if;
      declare
         Whole : Canvas := C;
      begin
         Whole.inputClipEnabled := True;
         Whole.inputClip := Bounds;
         Menus.Draw (Whole, St.Map, St.Menu, St.Menu_Model, MENU_BASE, St.Menu_Area, Colors, Menu_Popup_Width,
                     MENU_ROW_HEIGHT);
      end;

      --  7. Modals & overlays: clear Control_Map before drawing any active modal so
      --     background controls do not overlap modal dialogs in Audit_Layout.
      if St.Palette_On then
         Controls.Clear (St.Map);
         if St.A11y_Sink /= null then
            A11y.Reset (St.A11y_Sink.all);
            Controls.Attach_Accessibility (St.Map, St.A11y_Sink);
         end if;
         if Intersects (Clip, St.Palette_Area) then
            Draw_Palette (St, C);
         end if;
      end if;

      if Dialogs.Is_Open (St.File_Dialog) then
         Controls.Clear (St.Map);
         if St.A11y_Sink /= null then
            A11y.Reset (St.A11y_Sink.all);
            Controls.Attach_Accessibility (St.Map, St.A11y_Sink);
         end if;
         declare
            Dialog_Box : constant Rect := Dialogs.Bounds (St.File_Dialog, Bounds.w, Bounds.h);
         begin
            if Intersects (Clip, Dialog_Box) then
               Dialogs.Draw (C, St.File_Dialog, Colors);
            end if;
         end;
      end if;

      if MD.Is_Open (St.Help_Dialog) then
         Controls.Clear (St.Map);
         if St.A11y_Sink /= null then
            A11y.Reset (St.A11y_Sink.all);
            Controls.Attach_Accessibility (St.Map, St.A11y_Sink);
         end if;
         MD.Draw (C, St.Help_Dialog, Bounds, Colors, St.UI_St.pointer.x, St.UI_St.pointer.y);
      elsif not Menus.Is_Open (St.Menu) and then not St.Palette_On and then not Dialogs.Is_Open (St.File_Dialog) then
         Tooltips.Draw (C, St.Tip, St.Tips, Bounds, Colors);
      end if;

      St.Drawn_Menu := St.Menu_Hash;
      St.Drawn_Toolbar := St.Toolbar_Hash;
      St.Drawn_Tabs := St.Tabs_Hash;
      St.Drawn_Status := St.Status_Hash;
      St.Drawn_Find := St.Find_Hash;
      St.Drawn_Palette := St.Palette_Hash;
      St.Everything := False;
      St.Prepared := False;
   end Render;

   procedure Note_Frame (S : in out Shell; Render_Us, Pump_Us : Unsigned_64) is
   begin
      S.State.Last_Render_Us := Render_Us;
      S.State.Last_Pump_Us := Pump_Us;
      S.State.Worst_Render_Us := Unsigned_64'Max (S.State.Worst_Render_Us, Render_Us);
   end Note_Frame;

   function Quit_Requested (S : Shell) return Boolean is (S.State.Quit);
   --  The tooltip's delay is a deadline too: the host's wait wakes for it.
   function Next_Deadline_Us (S : Shell) return Unsigned_64 is
     (Unsigned_64'Min
        (Unsigned_64'Min (S.State.Occurrence_Due,
                          (if S.State.Message_Length > 0 then S.State.Message_Until else Unsigned_64'Last)),
         (if Tooltips.Next_Deadline (S.State.Tip) >= Unsigned_64'Last / MICROSECONDS_PER_MILLISECOND
          then Unsigned_64'Last
          else Tooltips.Next_Deadline (S.State.Tip) * MICROSECONDS_PER_MILLISECOND)));

   function Tabs (S : Shell) return Tab_Count is (S.State.Count);
   function Current_Tab (S : Shell) return Tab_Count is (S.State.Current);
   function Document (S : Shell; Tab : Tab_Index) return Text_Documents.Document_Access is
     (S.State.Tab_List (Tab).Doc);
   function Active_Document (S : Shell) return Text_Documents.Document_Access is (Doc (S.State.all));
   function Active_Editor (S : Shell) return Text_Editors.Editor_Access is (Editor (S.State.all));
   function Status_Message (S : Shell) return String is (S.State.Message (1 .. S.State.Message_Length));
   function Status_Line (S : Shell) return String is (Status_Text (S.State.all));
   function Palette_Open (S : Shell) return Boolean is (S.State.Palette_On);
   function Palette_Query (S : Shell) return String is (Field_Text (S.State.Palette_Field));
   function Palette_Rows (S : Shell) return Natural is (S.State.Row_Count);
   function Palette_Row (S : Shell; Row : Positive) return String is (Row_Text (S.State.all, Row));
   function Find_Open (S : Shell) return Boolean is (S.State.Find_Visible);
   function File_Dialog_Open (S : Shell) return Boolean is (Dialogs.Is_Open (S.State.File_Dialog));
   function Open_Menu (S : Shell) return Natural is (Menus.Open_Menu (S.State.Menu));
   function Menu_Bar (S : Shell) return CuBit.UI.Menus.Model is (Build_Menus (S.State.all));
   function Tooltip_Text (S : Shell) return String is (Tooltips.Text (S.State.Tip, S.State.Tips));
   function Split (S : Shell) return Boolean is (S.State.Split_On);
   function Modal_On (S : Shell) return Boolean is (S.State.Modal);
   function Loading (S : Shell) return Boolean is (S.State.Load_Tab /= 0);
   function Saving (S : Shell) return Boolean is (S.State.Phase /= Idle);
   function Rows_Painted (S : Shell) return Natural is (S.State.Painted);
   function Help_Dialog_Open (S : Shell) return Boolean is (MD.Is_Open (S.State.Help_Dialog));
   function All_Icons_Loaded (S : Shell) return Boolean is
      pragma Unreferenced (S);
   begin
      return Text_Icons.All_Loaded;
   end All_Icons_Loaded;
   function Layout_Bounds (S : Shell; Id : CuBit.UI.Boxes.Widget_Id) return CuBit.UI.Rect is
     (B.Bounds (S.State.Layout, Id));
   procedure Attach_Accessibility (S : in out Shell; Sink : CuBit.UI.Controls.Accessibility_Sink) is
   begin
      S.State.A11y_Sink := Sink;
   end Attach_Accessibility;
   function Audit_Layout
     (S : Shell; A11y : CuBit.UI.Accessibility.Snapshot)
      return CuBit.UI.Test_Audit.Layout_Audit_Result
   is
     (CuBit.UI.Test_Audit.Audit_Layout (S.State.Layout, S.State.Map, A11y));
end Text_Shells;
