with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Keys;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Editor;
with CuBit.UI.Editor_Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Widgets;
with CuBit.UI.Input;
with CuBit.UI.Menus;
with Client_Canvas_Geometry;
with Servo_Frame_Copy;
with Client_Input_Budget;
with Servo_Input_Admission;
with Servo_Input_Geometry;
with CuBit.Messages;
with CuBit.Desktop_Protocol;
with CuBit.Settings;
with Startup;
with Servo_Tab_Projection;
with Servo_Bookmarks;
with Penny_Artwork;
with Servo_Tab_Geometry;
with CuBit.Monotonic;
with Servo_Page_Fonts;

package body Servo_Session is
   package App renames CuBit.UI.App;
   package Keys renames CuBit.Keys;
   package Editor renames CuBit.UI.Editor;
   package Geometry renames Client_Canvas_Geometry;
   use type Keys.Key;
   use type System.Address;
   use type Servo_Page_Fonts.Font_List_State;
   Win : App.Window;
   Address_Edit : Editor.Edit_State;
   Current_URL : String (1 .. Editor.MAX_TEXT_LENGTH) := [others => ' '];
   URL_Last : Natural := 0;
   Focused, Chrome_Dirty, Busy, Can_Back, Can_Forward : Boolean := False;
   Address_Too_Long, Invalid_Address, Chrome_Press : Boolean := False;
   Address_Input_Lost : Boolean := False;
   Focus_On_State : Boolean := False;
   Paint_Open : Boolean := False;
   Load_Marks, Load_Seconds : Unsigned_32 := 0;
   First_Shown : Natural := 0;
   Window_Limit : Boolean := False;
   package Menus renames CuBit.UI.Menus;
   Menu_State : Menus.Menu_State;
   Menu_Controls : CuBit.UI.Controls.Control_Map;
   Menu_UI : CuBit.UI.State.UI_State;
   Menu_Interaction : App.Pointer_Interaction;
   Menu_Block_Release, Menu_Key_Held : Boolean := False;
   Menu_Height : constant := Servo_Tab_Geometry.Menu_Height;
   Bookmark_Dialog : Servo_Bookmarks.Dialog;
   Settings_Open : Boolean := False;
   About_Open : Boolean := False;
   Security_Open : Boolean := False;
   Security_Lines : array (Positive range 1 .. 128) of String (1 .. 76) := [others => [others => ' ']];
   Security_Lengths : array (Positive range 1 .. 128) of Natural range 0 .. 76 := [others => 0];
   Security_Count : Positive range 1 .. 128 := 1;
   Security_Scroll : Natural range 0 .. 127 := 0;
   Settings_Focus : Positive range 1 .. 2 := 1;
   Settings_Controls : CuBit.UI.Controls.Control_Map;
   Settings_UI : CuBit.UI.State.UI_State;
   Settings_Interaction : App.Pointer_Interaction;
   Held_Buttons : Unsigned_64 := 0;
   package Controls renames CuBit.UI.Controls;
   package Widgets renames CuBit.UI.Widgets;
   Chrome_Controls : Controls.Control_Map;
   Chrome_UI : CuBit.UI.State.UI_State;
   Chrome_Interaction : App.Pointer_Interaction;
   Controls_Stale : Boolean := False;
   package Tabs renames Servo_Tab_Projection;
   use type Tabs.Snapshot;
   Tab_State : Tabs.Snapshot;
   Vertical_Tabs, Preference_Error : Boolean := False;
   Rail_Width : Servo_Tab_Geometry.Rail_Size := 192;
   Rail_Dragging : Boolean := False;
   Rail_Start_Width : Servo_Tab_Geometry.Rail_Size := 192;
   Rail_Grab_X : Integer := 0;
   Tab_Titles : array (Tabs.Slot) of String (1 .. 64) := [others => [others => ' ']];
   Tab_Lengths : array (Tabs.Slot) of Natural range 0 .. 64 := [others => 0];
   package Layout_Setting renames Startup.Settings.Browser_Servo_Vertical_Tabs;
   package Rail_Setting renames Startup.Settings.Browser_Servo_Vertical_Tab_Width;
   --  The layout setting's stored text.
   VERTICAL_LAYOUT : constant String := "1";
   HORIZONTAL_LAYOUT : constant String := "0";
   Toolbar_Height : constant := Servo_Tab_Geometry.Toolbar_Height;
   Status_Height : constant := 24;
   Max_Bytes : constant := 16 * 1_024 * 1_024;
   Input_Batch : Client_Input_Budget.Batch := Client_Input_Budget.Open (0);

   M_0 : aliased constant String := "File";
   M_1 : aliased constant String := "Edit";
   M_2 : aliased constant String := "View";
   M_3 : aliased constant String := "New tab";
   M_4 : aliased constant String := "New window";
   M_5 : aliased constant String := "Close tab";
   M_6 : aliased constant String := "Close window";
   M_7 : aliased constant String := "Select address";
   M_8 : aliased constant String := "Settings...";
   M_9 : aliased constant String := "Back";
   M_10 : aliased constant String := "Forward";
   M_11 : aliased constant String := "Reload";
   M_12 : aliased constant String := "Previous tab";
   M_13 : aliased constant String := "Next tab";
   BM_Menu : aliased constant String := "Bookmarks";
   BM_Add : aliased constant String := "Bookmark this page...";
   BM_Manage : aliased constant String := "Manage bookmarks...";
   Help_Menu : aliased constant String := "Help";
   Security_Item : aliased constant String := "Connection information...";
   About_Item : aliased constant String := "About Penny...";

   function Chord_Of
     (K : Keys.Key;
      Ctrl, Shift, Alt : Boolean := False) return Keys.Chord is
     ((Modifiers =>
         [Keys.Ctrl  => Ctrl,
          Keys.Shift => Shift,
          Keys.Alt   => Alt,
          Keys.Super => False],
       Pressed   => K));

   function Menu_Model return Menus.Model is
      M : Menus.Model;
   begin
      M.Menu_Count := 5; M.Item_Count := 18;
      M.Menus (1) := (M_0'Access, 'f');
      M.Menus (2) := (M_1'Access, 'e');
      M.Menus (3) := (M_2'Access, 'v');
      M.Menus (4) := (BM_Menu'Access, 'b');
      M.Menus (5) := (Help_Menu'Access, 'h');
      M.Items (1)  := (Parent => 1, Caption => M_3'Access,  Hint => Chord_Of (Keys.T, Ctrl => True), Mnemonic => 'n', Command => 5, others => <>);
      M.Items (2)  := (Parent => 1, Caption => M_4'Access,  Hint => Chord_Of (Keys.N, Ctrl => True), Mnemonic => 'w', Command => 9, others => <>);
      M.Items (3)  := (Parent => 1, Separator => True, others => <>);
      M.Items (4)  := (Parent => 1, Caption => M_5'Access,  Hint => Chord_Of (Keys.W, Ctrl => True), Mnemonic => 't', Command => 10, others => <>);
      M.Items (5)  := (Parent => 1, Caption => M_6'Access,  Hint => Chord_Of (Keys.W, Ctrl => True, Shift => True), Mnemonic => 'c', Command => 11, others => <>);
      M.Items (6)  := (Parent => 2, Caption => M_7'Access,  Hint => Chord_Of (Keys.L, Ctrl => True), Mnemonic => 'a', Command => 12, others => <>);
      M.Items (7)  := (Parent => 2, Separator => True, others => <>);
      M.Items (8)  := (Parent => 2, Caption => M_8'Access,  Mnemonic => 's', Command => 6, others => <>);
      M.Items (9)  := (Parent => 3, Caption => M_9'Access,  Hint => Chord_Of (Keys.Left, Alt => True), Mnemonic => 'b', Command => 1, others => <>);
      M.Items (10) := (Parent => 3, Caption => M_10'Access, Hint => Chord_Of (Keys.Right, Alt => True), Mnemonic => 'f', Command => 2, others => <>);
      M.Items (11) := (Parent => 3, Caption => M_11'Access, Hint => Chord_Of (Keys.R, Ctrl => True), Mnemonic => 'r', Command => 3, others => <>);
      M.Items (12) := (Parent => 3, Separator => True, others => <>);
      M.Items (13) := (Parent => 3, Caption => M_12'Access, Hint => Chord_Of (Keys.Tab, Ctrl => True, Shift => True), Mnemonic => 'p', Command => 7, others => <>);
      M.Items (14) := (Parent => 3, Caption => M_13'Access, Hint => Chord_Of (Keys.Tab, Ctrl => True), Mnemonic => 'n', Command => 8, others => <>);
      M.Items (15) := (Parent => 4, Caption => BM_Add'Access,    Hint => Chord_Of (Keys.D, Ctrl => True), Mnemonic => 'b', Command => 13, others => <>);
      M.Items (16) := (Parent => 4, Caption => BM_Manage'Access, Hint => Chord_Of (Keys.B, Ctrl => True, Shift => True), Mnemonic => 'm', Command => 14, others => <>);
      M.Items (17) := (Parent => 5, Caption => About_Item'Access,    Mnemonic => 'a', Command => 15, others => <>);
      M.Items (18) := (Parent => 3, Caption => Security_Item'Access, Mnemonic => 'c', Command => 16, others => <>);
      M.Items (9).Enabled := Can_Back;
      M.Items (10).Enabled := Can_Forward;
      return M;
   end Menu_Model;

   function Now return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds);

   procedure Begin_Input is
   begin Input_Batch := Client_Input_Budget.Open (Now); end Begin_Input;

   function Toolbar return Rect is ((0, Menu_Height, App.Width (Win), Toolbar_Height));
   function Address_Area return Rect is
     ((110, 25, (if App.Width (Win) > 118 then App.Width (Win) - 118 else 0), 24));
   function Page_Area return Rect is
      P : constant Servo_Tab_Geometry.Rectangle := Servo_Tab_Geometry.Page
        (Natural'Min (App.Width (Win), 65_535), Natural'Min (App.Height (Win), 65_535), Vertical_Tabs, Rail_Width);
   begin return (P.X, P.Y, P.W, P.H); end Page_Area;
   function Page_Height return Natural is (Page_Area.h);
   function New_Button return Rect is ((8, Servo_Tab_Geometry.Strip_Top + 6, 24, 22));
   function Previous_Tab_Button return Rect is
     ((if Vertical_Tabs then Rail_Width - 76 else App.Width (Win) - 64), Servo_Tab_Geometry.Strip_Top + 6, 24, 22);
   function Next_Tab_Button return Rect is
     ((if Vertical_Tabs then Rail_Width - 46 else App.Width (Win) - 34), Servo_Tab_Geometry.Strip_Top + 6, 24, 22);
   function Visible_Tabs return Natural is
     (Servo_Tab_Geometry.Visible
       (Natural'Max (800, Natural'Min (65_535, App.Width (Win))),
        Natural'Min (65_535, App.Height (Win)), Vertical_Tabs,
        Servo_Tab_Geometry.Tab_Count (Natural'Max (1, Natural (Tab_State.Count)))));
   function Tab_Box (I : Tabs.Slot) return Rect is
      B : constant Servo_Tab_Geometry.Rectangle := Servo_Tab_Geometry.Tab
        (Natural'Max (800, Natural'Min (65_535, App.Width (Win))),
         I - 1, Vertical_Tabs,
         Servo_Tab_Geometry.Tab_Count (Visible_Tabs), Rail_Width);
   begin return (B.X, B.Y, B.W, B.H); end Tab_Box;
   function Rail_Divider return Rect is
     ((Rail_Width - 6, Servo_Tab_Geometry.Strip_Top, 6,
       App.Height (Win) - Servo_Tab_Geometry.Strip_Top - Status_Height));

   procedure Read_Preference is
      use type CuBit.Settings.Outcome;
      Layout : constant Layout_Setting.Reading := Layout_Setting.Read;
      Rail : constant Rail_Setting.Reading := Rail_Setting.Read;
   begin
      if Layout.Kind = CuBit.Settings.Present then
         Vertical_Tabs := CuBit.Settings.Image (Layout.Item) = VERTICAL_LAYOUT;
      end if;
      Rail_Width := 192;
      if Rail.Kind = CuBit.Settings.Present and then Rail.Item in Servo_Tab_Geometry.Rail_Size then
         Rail_Width := Rail.Item;
      end if;
   end Read_Preference;

   procedure Save_Rail is
      use type CuBit.Settings.Change_Outcome;
      Result : CuBit.Settings.Change_Outcome;
   begin
      Rail_Setting.Write (Rail_Width, Result);
      Preference_Error := Result /= CuBit.Settings.Done;
   end Save_Rail;
   procedure Toggle_Layout is
      use type CuBit.Settings.Change_Outcome;
      Result : CuBit.Settings.Change_Outcome;
   begin
      Vertical_Tabs := not Vertical_Tabs;
      Layout_Setting.Write
        (CuBit.Settings.To_Text (if Vertical_Tabs then VERTICAL_LAYOUT else HORIZONTAL_LAYOUT), Result);
      Preference_Error := Result /= CuBit.Settings.Done;
      Chrome_Dirty := True;
   end Toggle_Layout;

   procedure Input_Statistics (Result : access Input_Stats) is
      Stats : constant App.Input_Diagnostics := App.Input_Statistics (Win);
   begin
      if Result = null then return; end if;
      Result.all :=
        (Batch_Enabled => (if Stats.Batch_Enabled then 1 else 0),
         Channel_Disabled => (if Stats.Channel_Disabled then 1 else 0),
         Successful_Fetches => Stats.Successful_Fetches,
         Fetched_Events => Stats.Fetched_Events,
         Delivered_Events => Stats.Delivered_Events,
         Fallback_Polls => Stats.Fallback_Polls,
         Cache_Rejections => Stats.Cache_Rejections);
   end Input_Statistics;

   procedure Metrics (Result : access Viewport) is
      C : constant Canvas := App.Canvas (Win);
   begin
      if Result = null then return; end if;
      Result.all := (others => 0);
      if not App.Is_Open (Win) or else C.width > Geometry.Logical_Edge'Last or else
        C.height > Geometry.Logical_Edge'Last or else Page_Height = 0
      then return; end if;
      Result.all :=
        (Unsigned_32 (Geometry.Relative (Page_Area.x, Page_Area.w, C.densityNumerator, C.densityDenominator)),
         Unsigned_32 (Geometry.Relative (Page_Area.y, Page_Height,
           C.densityNumerator, C.densityDenominator)),
         Unsigned_32 (C.densityNumerator), Unsigned_32 (C.densityDenominator));
   end Metrics;

   function Open return Unsigned_32 is
      OK : Boolean;
      Fresh_Interaction : App.Pointer_Interaction;
   begin
      declare
         Open_Outcome : App.Open_Result;
      begin
         App.Open (Win, 800, 600,
           App.WINDOW_FLAG_DECORATED or App.WINDOW_FLAG_RESIZABLE or
           App.WINDOW_FLAG_MINIMIZABLE or App.WINDOW_FLAG_MAXIMIZABLE or
           App.WINDOW_FLAG_CLOSEABLE or CuBit.Desktop_Protocol.Feature_Bits
             ([CuBit.Desktop_Protocol.Graceful_Close => True, others => False]),
           Open_Outcome, title => "Penny", protected_frames => True);
         OK := Open_Outcome in App.Opened;
      end;
      if not OK then return 0; end if;
      Editor.Initialize (Address_Edit, "", OK);
      Read_Preference; Rail_Dragging := False;
      Tab_State := (others => <>);
      Tab_Lengths := (others => 0); Tab_Titles := (others => (others => ' '));
      Chrome_Controls := (others => <>); Chrome_UI := (others => <>);
      Chrome_Interaction := Fresh_Interaction; Controls_Stale := False;
      Window_Limit := False; Preference_Error := False;
      Menus.Dismiss (Menu_State); Menu_Controls := (others => <>);
      Menu_UI := (others => <>); Menu_Interaction := Fresh_Interaction;
      Menu_Block_Release := False; Menu_Key_Held := False;
      Settings_Open := False; About_Open := False; Security_Open := False; Settings_Focus := 1;
      Settings_Controls := (others => <>); Settings_UI := (others => <>);
      Settings_Interaction := Fresh_Interaction;
      Busy := False; Can_Back := False; Can_Forward := False;
      Load_Marks := 0; Load_Seconds := 0;
      URL_Last := 0; First_Shown := 0; Current_URL := (others => ' ');
      Address_Too_Long := False; Invalid_Address := False;
      Address_Input_Lost := False; Focus_On_State := False; Chrome_Press := False;
      Focused := True; Chrome_Dirty := True; Held_Buttons := 0;
      return 1;
   end Open;

   procedure Load_Address is
      OK : Boolean;
   begin
      Editor.Initialize (Address_Edit, Current_URL (1 .. URL_Last), OK);
      First_Shown := 0; Address_Input_Lost := False;
   end Load_Address;

   procedure Focus_Address is
   begin
      if not Focused or else Address_Input_Lost then Load_Address; end if;
      Focused := True;
      Editor.Select_All (Address_Edit);
      Chrome_Dirty := True;
   end Focus_Address;

   procedure Navigation_Error is
   begin
      Invalid_Address := True; Focused := True; Chrome_Dirty := True;
   end Navigation_Error;

   procedure Reveal_Cursor is
      Text : constant String := Editor.Content (Address_Edit);
      Cursor : constant Natural := Editor.Cursor (Address_Edit) - 1;
      Room : constant Natural := Natural'Max (1, Address_Area.w - 20);
   begin
      First_Shown := Natural'Min (First_Shown, Cursor);
      while First_Shown < Cursor and then
        UI_Text_Width (Text (1 + First_Shown .. Cursor)) > Room
      loop First_Shown := First_Shown + 1; end loop;
   end Reveal_Cursor;

   function Location (Text : System.Address; Capacity : Unsigned_32) return Unsigned_32 is
      Value : constant String := Editor.Content (Address_Edit);
   begin
      if Text = System.Null_Address or else Capacity < Unsigned_32 (Value'Length)
      then return 0; end if;
      declare
         Output : String (1 .. Value'Length) with Import, Address => Text;
      begin Output := Value; end;
      return Unsigned_32 (Value'Length);
   end Location;

   procedure State
     (URL : System.Address; URL_Length : Unsigned_32;
      Title : System.Address; Title_Length : Unsigned_32;
      Flags : Unsigned_32)
   is
   begin
      if not App.Is_Open (Win) then return; end if;
      -- Fixed bounds: the trusted Rust caller clamps at a UTF-8 boundary.
      -- UI's current editor is ASCII; displayed non-ASCII bytes are replaced.
      Address_Too_Long := URL_Length > Current_URL'Length;
      if Address_Too_Long then
         URL_Last := 0;
         if not Focused then Load_Address; end if;
      elsif URL /= System.Null_Address then
         declare
            Input : String (1 .. Natural (URL_Length)) with Import, Address => URL;
         begin
            URL_Last := Input'Length;
            for I in Input'Range loop
               Current_URL (I) := (if Input (I) in ' ' .. '~' then Input (I) else '?');
            end loop;
         end;
         if not Focused then Load_Address; end if;
      end if;
      if Title /= System.Null_Address and then Title_Length <= 256 then
         declare
            Input : String (1 .. Natural (Title_Length)) with Import, Address => Title;
            Safe : String (Input'Range);
         begin
            for I in Input'Range loop
               Safe (I) := (if Input (I) in ' ' .. '~' then Input (I) else '?');
            end loop;
            App.Set_Title (Win, Safe & " - Penny");
         end;
      end if;
      Busy := (Flags and 1) /= 0;
      Load_Marks := Shift_Right (Flags, 3) and 15;
      Load_Seconds := Shift_Right (Flags, 8);
      Invalid_Address := False;
      Can_Back := (Flags and 2) /= 0;
      Can_Forward := (Flags and 4) /= 0;
      if Focus_On_State then Focus_On_State := False; Focus_Address; end if;
      Chrome_Dirty := True;
   end State;

   procedure Security (Text : System.Address; Length : Unsigned_32) is
      Row : Positive range 1 .. 128 := 1;
   begin
      Security_Lengths := [others => 0];
      if Text /= System.Null_Address and then Length <= 12_288 then
         declare
            Value : String (1 .. Natural (Length)) with Import, Address => Text;
         begin
            for C of Value loop
               if C = ASCII.LF then
                  exit when Row = 128;
                  Row := Row + 1;
               elsif Security_Lengths (Row) < 76 then
                  Security_Lengths (Row) := Security_Lengths (Row) + 1;
                  Security_Lines (Row) (Security_Lengths (Row)) :=
                    (if C in ' ' .. '~' then C else '?');
               end if;
            end loop;
         end;
      end if;
      Security_Count := Row;
      Security_Scroll := Natural'Min (Security_Scroll, Natural'Max (17, Row) - 17);
      if Security_Open then Chrome_Dirty := True; end if;
   end Security;

   function Tab_Capacity return Unsigned_32 is
     (Unsigned_32 (Servo_Tab_Geometry.Visible
       (Natural'Max (800, Natural'Min (65_535, App.Width (Win))),
        Natural'Min (65_535, App.Height (Win)), Vertical_Tabs, Tabs.Capacity)));

   function Update_Tabs (Value : access constant Tabs.Snapshot) return Unsigned_32 is
      Accepted : Boolean;
      Fresh : App.Pointer_Interaction;
   begin
      if Value = null or else not Tabs.Valid (Value.all) then return 0; end if;
      if Value.all = Tab_State then return 1; end if;
      if not Tabs.Same_Mapping (Tab_State, Value.all) then
         -- A captured local row must never activate its replacement ID.
         Chrome_UI := (others => <>); Chrome_Interaction := Fresh;
         Controls_Stale := True;
      end if;
      Tabs.Publish (Tab_State, Value.all, Accepted);
      if not Accepted then return 0; end if;
      for I in Tabs.Slot loop
         Tab_Lengths (I) := Natural (Tab_State.Items (I).Length);
         for J in 1 .. Tab_Lengths (I) loop
            Tab_Titles (I) (J) :=
              (if Tab_State.Items (I).Text (J) in 32 .. 126
               then Character'Val (Tab_State.Items (I).Text (J)) else '?');
         end loop;
      end loop;
      Chrome_Dirty := True;
      return 1;
   end Update_Tabs;

   procedure Tab_Action (Control : Natural; Result : access Event) is
      ID : Unsigned_64;
   begin
      Result.Kind := 22;
      if Control = 5 then
         Result.all := (24, 0, 0);
      elsif Control in 7 .. 8 then
         Result.all := (29, (if Control = 7 then 1 else 0), 0);
      elsif Control = 9 then
         Window_Limit := False; Result.Kind := 27;
      elsif Control = 6 then
         Menus.Dismiss (Menu_State);
         Settings_Open := True; About_Open := False; Security_Open := False; Settings_Focus := 1;
         Settings_Controls := (others => <>); Result.Kind := 28;
      elsif Control in 101 .. 100 + Tabs.Capacity then
         ID := Tabs.ID_At (Tab_State, Control - 100);
         if ID /= 0 then Result.all := (25, ID, 0); end if;
      elsif Control in 201 .. 200 + Tabs.Capacity then
         ID := Tabs.ID_At (Tab_State, Control - 200);
         if ID /= 0 then Result.all := (26, ID, 0); end if;
      end if;
      if Result.Kind in 24 .. 26 | 29 then
         Focused := False; Address_Input_Lost := False;
         Focus_On_State := Result.Kind = 24; Held_Buttons := 0;
      end if;
      Chrome_Dirty := True; Controls_Stale := True;
   end Tab_Action;
   procedure Reset_Chrome_Input (Input : App.Input_Event) is
      Reset : App.Input_Event := Input;
      Dirty : Rect := (others => 0);
   begin
      if Input.kind in App.INPUT_CONFIGURE | App.INPUT_RESYNC then
         if Rail_Dragging then Rail_Width := Rail_Start_Width; Rail_Dragging := False; end if;
         Reset.kind := App.INPUT_RESYNC;
         Reset.payload0 := 0; Reset.payload1 := 0;
         App.Apply_Pointer_Event
           (Chrome_Interaction, Chrome_UI, Chrome_Controls, Win, Reset, Dirty);
         if Settings_Open then
            App.Apply_Pointer_Event
              (Settings_Interaction, Settings_UI, Settings_Controls, Win, Reset, Dirty);
         end if;
         Menus.Dismiss (Menu_State); Menu_Block_Release := False; Menu_Key_Held := False;
         App.Apply_Pointer_Event
           (Menu_Interaction, Menu_UI, Menu_Controls, Win, Reset, Dirty);
         Controls_Stale := True;
      end if;
   end Reset_Chrome_Input;

   procedure Open_Bookmarks (Add_Page : Boolean; Result : access Event) is
   begin
      Menus.Dismiss (Menu_State); Focused := False; Held_Buttons := 0;
      Servo_Bookmarks.Open (Bookmark_Dialog, Current_URL (1 .. URL_Last),
        (if Tabs.Active_Row (Tab_State) = 0 then "" else
          Tab_Titles (Tabs.Active_Row (Tab_State)) (1 .. Tab_Lengths (Tabs.Active_Row (Tab_State)))), Add_Page);
      Result.Kind := 28; Chrome_Dirty := True; Controls_Stale := True;
   end Open_Bookmarks;

   procedure Menu_Command (Command : Natural; Result : access Event) is
   begin
      case Command is
         when 1 => if Can_Back then Result.Kind := 17; end if;
         when 2 => if Can_Forward then Result.Kind := 18; end if;
         when 3 => Result.Kind := 19;
         when 5 .. 9 => Tab_Action (Command, Result);
         when 10 => Tab_Action (200 + Tabs.Active_Row (Tab_State), Result);
         when 11 => Result.Kind := 21;
         when 12 => Focus_Address;
         when 13 .. 14 => Open_Bookmarks (Command = 13, Result);
         when 15 =>
            Tab_Action (6, Result);
            About_Open := True; Settings_Focus := 2;
         when 16 =>
            Tab_Action (6, Result);
            Security_Open := True; Security_Scroll := 0; Settings_Focus := 2;
         when others => null;
      end case;
   end Menu_Command;

   function Menu_Input (Input : App.Input_Event; Result : access Event) return Boolean is
      Was_Open : constant Boolean := Menus.Is_Open (Menu_State);
      M : constant Menus.Model := Menu_Model;
      Command : Natural := 0;
      Handled : Boolean := False;
      K : Menus.Key := Menus.Mnemonic;
      Letter : Character := ' ';
      Target : Natural;
      Action : Controls.Pointer_Action;
      Dirty : Rect := (others => 0);
   begin
      if Menu_Key_Held and then Input.kind in App.INPUT_KEY_UP | App.INPUT_TEXT then
         if Input.kind = App.INPUT_KEY_UP then Menu_Key_Held := False; end if;
         Result.Kind := 22; return True;
      end if;
      if Input.kind = App.INPUT_KEY_DOWN then
         declare
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Input);
            Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Input);
         begin
            case Pressed is
               when Keys.F10 => K := Menus.Activate;
               when Keys.Left => K := Menus.Left;
               when Keys.Right => K := Menus.Right;
               when Keys.Up => K := Menus.Up;
               when Keys.Down => K := Menus.Down;
               when Keys.Home => K := Menus.Home;
               when Keys.End_Key => K := Menus.End_Key;
               when Keys.Enter | Keys.Keypad_Enter => K := Menus.Enter;
               when Keys.Space => K := Menus.Space;
               when Keys.Escape => K := Menus.Escape;
               when Keys.Tab => K := Menus.Tab_Key;
               when Keys.H | Keys.F | Keys.E | Keys.V | Keys.S | Keys.A | Keys.N |
                    Keys.W | Keys.T | Keys.C | Keys.B | Keys.R | Keys.P =>
                  Letter := Keys.Letter_Of (Pressed);
               when others => null;
            end case;
            if Was_Open or else Pressed = Keys.F10 or else
              (Mods (Keys.Alt) and then Letter in 'f' | 'e' | 'v' | 'b' | 'h')
            then
               Menus.Handle_Key (Menu_State, M, K, Command, Handled, Letter);
               Handled := Handled or Was_Open;
               Menu_Key_Held := Handled;
            end if;
         end;
      elsif Input.kind in App.INPUT_POINTER_MOVE | App.INPUT_POINTER_DOWN | App.INPUT_POINTER_UP then
         Target := Controls.Hit (Menu_Controls,
           CuBit.UI.Input.Pointer_X (Input), CuBit.UI.Input.Pointer_Y (Input));
         if Was_Open or else Menu_Block_Release or else Menus.Is_Menu_Control (500, Target) then
            Action := (if Input.kind = App.INPUT_POINTER_DOWN then Controls.Pointer_Press
              elsif Input.kind = App.INPUT_POINTER_UP then Controls.Pointer_Release
              else Controls.Pointer_Move);
            -- Outside presses dismiss before capture; their release is swallowed too.
            if Input.kind = App.INPUT_POINTER_DOWN and then
              not Menus.Is_Menu_Control (500, Target)
            then
               Menu_Block_Release := True;
            else
               App.Apply_Pointer_Event
                 (Menu_Interaction, Menu_UI, Menu_Controls, Win, Input, Dirty);
            end if;
            if Input.kind = App.INPUT_POINTER_MOVE or else
              (Input.kind = App.INPUT_POINTER_DOWN and then (Input.payload1 and 1) /= 0) or else
              (Input.kind = App.INPUT_POINTER_UP and then (Input.payload1 and 1) = 0)
            then
               Menus.Handle_Pointer (Menu_State, M, Menu_Controls, 500,
                 Target, Action, Command, Handled);
            end if;
            if Input.kind = App.INPUT_POINTER_UP then Menu_Block_Release := False; end if;
            Handled := True;
         end if;
      elsif Was_Open then Handled := True;
      end if;
      if not Handled then return False; end if;
      Result.Kind := (if not Was_Open and then Menus.Is_Open (Menu_State) then 20 else 22);
      Chrome_Dirty := True; Controls_Stale := True;
      if not Was_Open and then Menus.Is_Open (Menu_State) then
         declare
            Reset : App.Input_Event := Input;
         begin
            if Rail_Dragging then Rail_Width := Rail_Start_Width; Rail_Dragging := False; end if;
            Reset.kind := App.INPUT_RESYNC; Reset.payload0 := 0; Reset.payload1 := 0;
            App.Apply_Pointer_Event
              (Chrome_Interaction, Chrome_UI, Chrome_Controls, Win, Reset, Dirty);
         end;
         Held_Buttons := 0; Chrome_Press := False;
      end if;
      Menu_Command (Command, Result);
      -- The dialog consumes the mnemonic's release. It now owns keyboard
      -- input, so no menu suppression may remain after mouse dismissal.
      if Settings_Open then Menu_Key_Held := False; end if;
      return True;
   end Menu_Input;

   procedure Settings_Action (ID : Natural; Result : access Event) is
   begin
      if ID = 401 and then not About_Open and then not Security_Open then
         Settings_Focus := 1; Toggle_Layout; Result.Kind := 20;
      elsif ID = 402 then
         Settings_Open := False; Result.Kind := 20;
      end if;
      Chrome_Dirty := True; Controls_Stale := True;
   end Settings_Action;

   procedure Scroll_Security (Delta_Rows : Integer) is
   begin
      Security_Scroll := Natural (Integer'Max (0, Integer'Min
        (Integer (Security_Count) - 17, Integer (Security_Scroll) + Delta_Rows)));
      Chrome_Dirty := True;
   end Scroll_Security;

   procedure Settings_Input (Input : App.Input_Event; Result : access Event) is
      X, Y, Target : Natural;
      Dirty : Rect := (others => 0);
   begin
      -- A separate native registry blocks all underlying chrome/page input.
      Result.Kind := 22;
      if Input.kind = App.INPUT_KEY_DOWN then
         case CuBit.UI.Input.Key_Of (Input) is
            when Keys.Up => if Security_Open then Scroll_Security (-1); end if;
            when Keys.Down => if Security_Open then Scroll_Security (1); end if;
            when Keys.Page_Up => if Security_Open then Scroll_Security (-16); end if;
            when Keys.Page_Down => if Security_Open then Scroll_Security (16); end if;
            when Keys.Escape => Settings_Action (402, Result);
            when Keys.Tab =>
               Settings_Focus := (if About_Open or else Security_Open or else Settings_Focus = 1 then 2 else 1);
               Chrome_Dirty := True;
            when Keys.Space | Keys.Enter | Keys.Keypad_Enter =>
               Settings_Action (400 + Settings_Focus, Result);
            when others => null;
         end case;
      elsif Input.kind in App.INPUT_POINTER_MOVE | App.INPUT_POINTER_DOWN |
        App.INPUT_POINTER_UP | App.INPUT_POINTER_WHEEL
      then
         X := CuBit.UI.Input.Pointer_X (Input);
         Y := CuBit.UI.Input.Pointer_Y (Input);
         if Security_Open and then Input.kind = App.INPUT_POINTER_WHEEL then
            Scroll_Security (if CuBit.UI.Input.Pointer_Wheel_Delta (Input) > 0 then -3 else 3);
            return;
         end if;
         Target := Controls.Hit (Settings_Controls, X, Y);
         App.Apply_Pointer_Event (Settings_Interaction, Settings_UI,
           Settings_Controls, Win, Input, Dirty);
         if not Is_Empty (Dirty) then Chrome_Dirty := True; end if;
         if Input.kind = App.INPUT_POINTER_MOVE then Result.Kind := 23; end if;
         if Input.kind = App.INPUT_POINTER_DOWN and then Target in 401 .. 402 then
            Settings_Focus := Target - 400; Chrome_Dirty := True;
         elsif Input.kind = App.INPUT_POINTER_UP and then (Input.payload1 and 1) = 0 then
            for ID in 401 .. 402 loop
               if Controls.Take_Activated (Settings_Controls, ID) and then ID = Target then
                  Settings_Action (ID, Result);
               end if;
            end loop;
         end if;
      end if;
   end Settings_Input;

   function Settings_Box return Rect is
     (if Security_Open then
        ((App.Width (Win) - 680) / 2, (App.Height (Win) - 420) / 2, 680, 420)
      else ((App.Width (Win) - 360) / 2, (App.Height (Win) - 176) / 2, 360, 176));

   procedure Draw_Settings (C : Canvas; Colors : Theme) is
      B : constant Rect := Settings_Box;
      Check : constant Rect := (B.x + 16, B.y + 56, B.w - 32, 32);
      Done : constant Rect := (B.x + B.w - 92, B.y + B.h - 42, 76, 28);
      Widget : Widget_Result;
      Hot : Boolean;
   begin
      Controls.Clear (Settings_Controls);
      Controls.Add_Surface (Settings_Controls, 400, App.Full_Rect (Win));
      Fill_Rect (C, B, Colors.face);
      Stroke_Rect (C, B, Colors.shadow, Colors.shadow);
      Widgets.Label (C, (B.x + 16, B.y + 12, B.w - 32, 28), Colors,
        (if Security_Open then "Connection information" elsif About_Open then "About Penny" else "Penny settings"));
      if Security_Open then
         Fill_Rect (C, (B.x + 12, B.y + 44, B.w - 24, 310), Colors.panel);
         Stroke_Rect (C, (B.x + 12, B.y + 44, B.w - 24, 310), Colors.shadow, Colors.highlight);
         for R in 0 .. 16 loop
            exit when Security_Scroll + R + 1 > Security_Count;
            declare I : constant Positive := Security_Scroll + R + 1;
            begin
               Widgets.Label (C, (B.x + 20, B.y + 46 + R * 18, B.w - 40, 18), Colors,
                 Security_Lines (I) (1 .. Security_Lengths (I)));
            end;
         end loop;
         Widgets.Label (C, (B.x + 16, B.y + B.h - 42, B.w - 120, 28), Colors,
           "Scroll / Page Up / Page Down for certificate chain");
      elsif About_Open then
         Draw_Bitmap (C, B.x + 16, B.y + 50, Penny_Artwork.Globe_32);
         Widgets.Label (C, (B.x + 60, B.y + 52, B.w - 76, 28), Colors,
           "Penny - Web browser");
         Widgets.Label (C, (B.x + 16, B.y + 92, B.w - 32, 24), Colors,
           "Powered by Servo. Built for CuBit.");
      else
      Controls.Add_Button (Settings_Controls, 401, Check, B);
      Hot := Settings_UI.pointer.enabled and then
        Point_In_Rect (Settings_UI.pointer.x, Settings_UI.pointer.y, Check);
      Draw_Checkbox (C, (Check.x, Check.y + 6, 20, 20), Colors,
        Vertical_Tabs, Hot, Controls.Is_Active (Settings_Controls, 401));
      Widgets.Label (C, (Check.x + 28, Check.y, Check.w - 28, Check.h),
        Colors, "Vertical tabs");
      Widgets.Label (C, (B.x + 16, B.y + 92, B.w - 32, 24), Colors,
        (if Preference_Error then "Could not save this setting."
         else "Changes are saved automatically."));
      end if;
      Widgets.Button (C, Settings_UI, Settings_Controls, 402, Done, B,
        Colors, "Done", Widget, retainedInput => True);
      Stroke_Rect (C, Inflate_Rect ((if Settings_Focus = 1 then Check else Done), 2),
        Colors.accent, Colors.accent);
      CuBit.UI.State.Finish_Frame (Settings_UI);
   end Draw_Settings;

   function Poll (Result : access Event) return Unsigned_32 is
      Input : App.Input_Event;
      Found, Changed : Boolean;
      X, Y, Control : Natural;
      Ctrl, Shift, Alt : Boolean;
      C : Canvas;
      PX, PY : Integer_64;
      function Signed (Word : Unsigned_32) return Integer_32 is
        (Integer_32 (if Word <= 16#7FFF_FFFF# then Integer_64 (Word)
         else Integer_64 (Word) - 2**32));
      function Wire (Value : Integer_64) return Unsigned_64 is
        (Unsigned_64 (Value mod 2**32));
   begin
      if Result = null or else Controls_Stale then return 0; end if;
      Result.all := (others => 0);
      if not Servo_Input_Admission.Can_Take
        (Input_Batch, Now, App.Cached_Input_Count (Win), Controls_Stale)
      then return 0; end if;
      Client_Input_Budget.Charge (Input_Batch);
      -- Cached validation failure must not trigger another input fetch after
      -- the deadline. Configure/resync application may still do theme/resize work.
      if App.Cached_Input_Count (Win) > 0 then
         App.Poll_Cached_Input (Win, Input, Found);
      else
         App.Poll_Input (Win, Input, Found);
      end if;
      if not Found then return 0; end if;
      --  External penny-servo bridge: Servo's pinned Rust engine still expects
      --  a 7-bit PC Set-1 make code in Result.Payload0 for key events; bridge
      --  from the 64-bit USB HID desktop wire word here at the C boundary.
      Result.all :=
        (Input.kind,
         (if Input.kind in App.INPUT_KEY_DOWN | App.INPUT_KEY_UP then
            Unsigned_64 (Keys.Set1_Of (Keys.Key_Of (Input.payload0)).Code)
          else Input.payload0),
         Input.payload1);
      if Input.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Result.Kind := 21; return 1;
      end if;
      Reset_Chrome_Input (Input);
      if Input.kind = App.INPUT_CONFIGURE or else Input.kind = App.INPUT_RESYNC then
         if Input.kind = App.INPUT_RESYNC and then Focused then
            -- Never submit an address whose input history has a gap. A new
            -- Ctrl+L/address-field activation restores the authoritative URL.
            Address_Input_Lost := True;
         end if;
         Chrome_Dirty := True; Held_Buttons := 0; Chrome_Press := False;
         Result.Kind := 20; return 1;
      end if;
      if Rail_Dragging and then Input.kind not in App.INPUT_POINTER_MOVE |
        App.INPUT_POINTER_DOWN | App.INPUT_POINTER_UP | App.INPUT_POINTER_WHEEL
      then
         Result.Kind := 22;
         if Input.kind = App.INPUT_KEY_DOWN and then CuBit.UI.Input.Key_Of (Input) = Keys.Escape then
            Rail_Width := Rail_Start_Width; Rail_Dragging := False;
            Chrome_Press := True; Chrome_Dirty := True; Controls_Stale := True;
            Result.Kind := 20;
         end if;
         return 1;
      end if;
      if Servo_Bookmarks.Is_Open (Bookmark_Dialog) then
         Result.Kind := 22;
         if Menu_Key_Held and then Input.kind in App.INPUT_KEY_UP | App.INPUT_TEXT then
            if Input.kind = App.INPUT_KEY_UP then Menu_Key_Held := False; end if;
            return 1;
         end if;
         declare
            Outcome : Servo_Bookmarks.Outcome; OK : Boolean;
            use type Servo_Bookmarks.Outcome;
         begin
            Servo_Bookmarks.Handle (Bookmark_Dialog, Input, Outcome, App.Surface_ID (Win));
            if Outcome /= Servo_Bookmarks.Unchanged then Chrome_Dirty := True; Controls_Stale := True; end if;
            if Outcome = Servo_Bookmarks.Navigate then
               Editor.Initialize (Address_Edit, Servo_Bookmarks.Location (Bookmark_Dialog), OK);
               Result.Kind := 16;
            elsif Outcome = Servo_Bookmarks.Closed then Result.Kind := 20;
            end if;
         end;
         return 1;
      end if;
      if Settings_Open then
         Settings_Input (Input, Result); return 1;
      end if;
      if Menu_Input (Input, Result) then return 1; end if;
      declare
         Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Input);
         Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Input);
      begin
         Ctrl := Mods (Keys.Ctrl);
         Shift := Mods (Keys.Shift);
         Alt := Mods (Keys.Alt);
         if Input.kind = App.INPUT_KEY_DOWN then
            if Ctrl and then Pressed = Keys.D then
               Open_Bookmarks (True, Result); Menu_Key_Held := True; return 1;
            elsif Ctrl and then Shift and then Pressed = Keys.B then
               Open_Bookmarks (False, Result); Menu_Key_Held := True; return 1;
            elsif Ctrl and then Pressed = Keys.L then
               Focus_Address; Result.Kind := 22; return 1;
            elsif Ctrl and then Pressed = Keys.W then
               if Shift then Result.Kind := 21;
               else Tab_Action (200 + Tabs.Active_Row (Tab_State), Result); end if;
               return 1;
            elsif Ctrl and then Pressed = Keys.N then
               Window_Limit := False; Chrome_Dirty := True;
               Result.Kind := 27; return 1;
            elsif Ctrl and then Pressed = Keys.T then
               Tab_Action (5, Result); return 1;
            elsif Ctrl and then Pressed = Keys.Tab then
               Tab_Action ((if Shift then 7 else 8), Result); return 1;
            elsif (Ctrl and then Pressed = Keys.R) or else Pressed = Keys.F5 then
               Result.Kind := 19; return 1;
            elsif Alt and then Pressed = Keys.Left and then Can_Back then
               Result.Kind := 17; return 1;
            elsif Alt and then Pressed = Keys.Right and then Can_Forward then
               Result.Kind := 18; return 1;
            end if;
         end if;
         if Focused and then Input.kind in App.INPUT_KEY_DOWN | App.INPUT_KEY_UP | App.INPUT_TEXT then
            Result.Kind := 22;
            -- Key release cannot change the editor. Printable presses are
            -- handled by the following text event, so neither needs a repaint.
            if Input.kind = App.INPUT_KEY_UP then return 1; end if;
            if Input.kind = App.INPUT_TEXT then
               if Input.payload0 in 32 .. 126 then
                  Editor.Insert (Address_Edit,
                    String'(1 => Character'Val (Input.payload0)), Changed);
                  if not Changed then return 1; end if;
               else return 1;
               end if;
            elsif Input.kind = App.INPUT_KEY_DOWN and then
              CuBit.UI.Editor_Clipboard.Handle_Key
                (Address_Edit, App.Surface_ID (Win), Input.payload0, Input.payload1).Handled
            then
               --  Copy, cut, paste and Select All on the address
               --  (docs/clipboard.md).
               null;
            elsif Input.kind = App.INPUT_KEY_DOWN then
               case Pressed is
                  when Keys.Enter | Keys.Keypad_Enter =>
                     if not Address_Input_Lost then
                        Result.Kind := 16; Focused := False;
                     end if;
                  when Keys.Escape => Load_Address; Focused := False;
                  when Keys.Backspace => Editor.Backspace (Address_Edit, Changed);
                  when Keys.Delete => Editor.Delete_Forward (Address_Edit, Changed);
                  when Keys.Left => Editor.Move (Address_Edit,
                    (if Ctrl then Editor.Move_Word_Left else Editor.Move_Left), Shift);
                  when Keys.Right => Editor.Move (Address_Edit,
                    (if Ctrl then Editor.Move_Word_Right else Editor.Move_Right), Shift);
                  when Keys.Home => Editor.Move (Address_Edit, Editor.Move_Start, Shift);
                  when Keys.End_Key => Editor.Move (Address_Edit, Editor.Move_End, Shift);
                  when Keys.A =>
                     if Ctrl then Editor.Select_All (Address_Edit);
                     else return 1;
                     end if;
                  when others => return 1;
               end case;
            end if;
            Reveal_Cursor; Chrome_Dirty := True; return 1;
         end if;
      end;
      if Input.kind in App.INPUT_POINTER_MOVE | App.INPUT_POINTER_DOWN |
        App.INPUT_POINTER_UP | App.INPUT_POINTER_WHEEL
      then
         X := CuBit.UI.Input.Pointer_X (Input); Y := CuBit.UI.Input.Pointer_Y (Input);
         Control := Controls.Hit (Chrome_Controls, X, Y);
         declare
            Dirty : Rect := (others => 0);
            Pointer : App.Input_Event := Input;
         begin
            -- Native controls use bounded natural coordinates; page delivery
            -- below preserves the original signed device coordinates.
            Pointer.payload0 := Unsigned_64 (X) or Shift_Left (Unsigned_64 (Y), 32);
            if Input.kind not in App.INPUT_POINTER_DOWN | App.INPUT_POINTER_UP
              or else (Input.kind = App.INPUT_POINTER_DOWN and then
                (Input.payload1 and 1) /= 0)
              or else (Input.kind = App.INPUT_POINTER_UP and then Chrome_UI.pointer.down
                and then (Input.payload1 and 1) = 0)
            then
               App.Apply_Pointer_Event
                 (Chrome_Interaction, Chrome_UI, Chrome_Controls, Win, Pointer, Dirty);
               Chrome_Dirty := Chrome_Dirty or else not Is_Empty (Dirty);
            end if;
         end;
         if Vertical_Tabs and then Held_Buttons = 0 and then
           (Rail_Dragging or else (Control = 10 and then Input.kind = App.INPUT_POINTER_DOWN
                                  and then (Input.payload1 and 1) /= 0))
         then
            if not Rail_Dragging then
               Rail_Dragging := True; Rail_Start_Width := Rail_Width;
               Rail_Grab_X := Integer (Natural'Min (X, 65_535));
               Chrome_Press := True; Focused := False;
            end if;
            if Input.kind in App.INPUT_POINTER_MOVE | App.INPUT_POINTER_UP then
               Rail_Width := Servo_Tab_Geometry.Rail
                 (Integer (Rail_Start_Width) + Integer (Natural'Min (X, 65_535)) - Rail_Grab_X,
                  Natural'Min (App.Width (Win), 65_535));
            end if;
            if Input.kind = App.INPUT_POINTER_UP and then (Input.payload1 and 1) = 0 then
               Rail_Dragging := False; Chrome_Press := False;
               if Rail_Width /= Rail_Start_Width then Save_Rail; end if;
            end if;
            Chrome_Dirty := True; Controls_Stale := True; Result.Kind := 20;
            return 1;
         end if;
         if Held_Buttons = 0 and then
           (Chrome_Press or else not Point_In_Rect (X, Y, Page_Area))
         then
            Result.Kind := (if Input.kind = App.INPUT_POINTER_MOVE then 23 else 22);
            if Input.kind = App.INPUT_POINTER_DOWN and then (Input.payload1 and 1) /= 0 then
               Chrome_Press := True;
               if Control = 4 then Focus_Address; end if;
            elsif Input.kind = App.INPUT_POINTER_UP and then (Input.payload1 and 1) = 0 then
               -- Drain every action, including a parent released over a child.
               -- Only the topmost release target may activate; close never
               -- falls through to the containing tab's selection action.
               for ID in 1 .. 200 + Tabs.Capacity loop
                  if Controls.Take_Activated (Chrome_Controls, ID) and then ID = Control then
                     case ID is
                        when 1 => if Can_Back then Result.Kind := 17; end if;
                        when 2 => if Can_Forward then Result.Kind := 18; end if;
                        when 3 => Result.Kind := 19;
                        when 5 .. 9 | 101 .. 100 + Tabs.Capacity | 201 .. 200 + Tabs.Capacity => Tab_Action (ID, Result);
                        when others => null;
                     end case;
                  end if;
               end loop;
               Chrome_Press := False;
            end if;
            return 1;
         end if;
         if Input.kind = App.INPUT_POINTER_DOWN then
            Focused := False; Chrome_Dirty := True; Held_Buttons := Input.payload1 and 16#FFFF_FFFF#;
         elsif Input.kind = App.INPUT_POINTER_UP then Held_Buttons := Input.payload1 and 16#FFFF_FFFF#;
         end if;
         C := App.Canvas (Win);
         -- Servo input positions are device pixels. Preserve the same phase
         -- as the page's physical origin; never round page height separately.
         PX := Integer_64 (Servo_Input_Geometry.Relative
           (Signed (Unsigned_32 (Input.payload0 and 16#FFFF_FFFF#)), Page_Area.x,
            C.densityNumerator, C.densityDenominator));
         PY := Integer_64 (Servo_Input_Geometry.Relative
           (Signed (Unsigned_32 (Shift_Right (Input.payload0, 32))), Page_Area.y,
            C.densityNumerator, C.densityDenominator));
         Result.A := Wire (PX) or Shift_Left (Wire (PY), 32);
      end if;
      return 1;
   end Poll;

   procedure Draw_Chrome (C : Canvas) is
      Widget : Widget_Result;
      Colors : constant Theme := Current_Theme;
      Text : constant String := Editor.Content (Address_Edit);
      Fonts_Missing : constant Boolean :=
        Servo_Page_Fonts.State = Servo_Page_Fonts.Missing;
      function Position (P : Editor.Text_Position) return Natural is
        (if P - 1 < First_Shown then 0 else P - 1 - First_Shown);
   begin
      Fill_Rect (C, Toolbar, Colors.face);
      if Vertical_Tabs then Fill_Rect (C, (0, Servo_Tab_Geometry.Strip_Top, Rail_Width,
        App.Height (Win) - Servo_Tab_Geometry.Strip_Top - Status_Height), Colors.panel);
      else Fill_Rect (C, (0, Servo_Tab_Geometry.Strip_Top, App.Width (Win), 30), Colors.panel); end if;
      Controls.Clear (Chrome_Controls);
      Controls.Add_Surface (Chrome_Controls, 300, Page_Area);
      if Vertical_Tabs then
         Controls.Add (Chrome_Controls, 10, Rail_Divider, App.Full_Rect (Win),
           cursor => Pointer_Resize_Horizontal, continuousAction => True);
         Draw_Vertical_Splitter (C, Rail_Divider, Colors,
           Chrome_UI.pointer.enabled and then Point_In_Rect
             (Chrome_UI.pointer.x, Chrome_UI.pointer.y, Rail_Divider), Rail_Dragging);
      end if;
      Widgets.Button (C, Chrome_UI, Chrome_Controls, 5, New_Button,
        App.Full_Rect (Win), Colors, "+", Widget, retainedInput => True);
      if Tab_State.Total > Unsigned_64 (Visible_Tabs) then
         Widgets.Button (C, Chrome_UI, Chrome_Controls, 7, Previous_Tab_Button,
           App.Full_Rect (Win), Colors, "<", Widget, retainedInput => True);
         Widgets.Button (C, Chrome_UI, Chrome_Controls, 8, Next_Tab_Button,
           App.Full_Rect (Win), Colors, ">", Widget, retainedInput => True);
      end if;
      for I in Tabs.Slot loop
         if I <= Natural (Tab_State.Count) and then I <= Visible_Tabs
         then
            declare
               B : constant Rect := Tab_Box (I);
               Content : Canvas;
               Child_Colors : Theme;
            begin
               Widgets.Tab (C, Chrome_UI, Chrome_Controls, 100 + I,
                 B, App.Full_Rect (Win), Colors, Tabs.Active_Row (Tab_State) = I,
                 Content, Child_Colors, Widget,
                 orientation => (if Vertical_Tabs then Vertical else Horizontal));
               Widgets.Label (Content, (B.x + 10, B.y + 2, B.w - 38, B.h - 4),
                 Child_Colors,
                 (if Tab_Lengths (I) = 0 then "New" else Tab_Titles (I) (1 .. Tab_Lengths (I))));
               Widgets.Button (Content, Chrome_UI, Chrome_Controls, 200 + I,
                 (B.x + B.w - 24, B.y + (B.h - 18) / 2, 18, 18), Content.clip,
                 Child_Colors, "x", Widget, retainedInput => True, quiet => True);
            end;
         end if;
      end loop;
      Widgets.Navigation_Button (C, Chrome_UI, Chrome_Controls, 1,
        (8, 25, 26, 24), App.Full_Rect (Win), Colors,
        Widgets.Navigate_Back, "", Can_Back, Widget);
      Widgets.Navigation_Button (C, Chrome_UI, Chrome_Controls, 2,
        (42, 25, 26, 24), App.Full_Rect (Win), Colors,
        Widgets.Navigate_Forward, "", Can_Forward, Widget);
      Widgets.Navigation_Button (C, Chrome_UI, Chrome_Controls, 3,
        (76, 25, 26, 24), App.Full_Rect (Win), Colors,
        Widgets.Navigate_Reload, "", True, Widget);
      Controls.Add (Chrome_Controls, 4, Address_Area, Toolbar);
      Draw_Text_Edit_Field (C, Address_Area, Colors,
        Text (1 + Natural'Min (First_Shown, Text'Length) .. Text'Last),
        Position (Editor.Cursor (Address_Edit)), Position (Editor.Selection_First (Address_Edit)),
        Position (Editor.Selection_Last (Address_Edit)), Focused, False);
      Draw_Status_Bar (C, (0, App.Height (Win) - Status_Height, App.Width (Win), Status_Height),
        Colors, (if Address_Input_Lost then "Input interrupted; press Ctrl+L to retry"
          elsif Window_Limit then "Window limit reached; close a window or wait for cleanup"
          elsif Preference_Error then "Layout changed; Config could not save preference"
          elsif Invalid_Address then "Enter an HTTP or HTTPS address"
          elsif Address_Too_Long then "Address exceeds editor limit; Ctrl+L enters a new address"
          elsif Fonts_Missing then "No fonts: pages cannot show text"
          elsif Load_Marks /= 0 then ""
          elsif Busy then "Loading..." else "Ready"), "      Penny");
      if Load_Marks /= 0 and then not
        (Address_Input_Lost or Window_Limit or Preference_Error or
         Invalid_Address or Address_Too_Long or Fonts_Missing)
      then
         declare
            X : Natural := 8;
            Y : constant Natural := App.Height (Win) - Status_Height;
            Limit : constant Natural := App.Width (Win) - Natural'Min (App.Width (Win), 105);
            procedure Mark (Label : String; Bit : Unsigned_32) is
               W : constant Natural := 20 + UI_Text_Width (Label) + 12;
            begin
               if X + W > Limit then return; end if;
               -- Display-only milestones: never register these as controls.
               Draw_Checkbox (C, (X, Y + 5, 14, 14), Colors,
                 (Load_Marks and Bit) /= 0, False, False);
               Draw_UI_Text (C, X + 20, Y + (Status_Height - Natural'Min
                 (Status_Height, UI_Text_Height)) / 2, Label, Colors.text, Colors.panel);
               X := X + W;
            end Mark;
         begin
            Mark ("Request", 1); Mark ("HTML", 2);
            Mark ("Resources", 4); Mark ("Frame", 8);
            if X + UI_Text_Width (Unsigned_32'Image (Load_Seconds) & "s") < Limit then
               Draw_UI_Text (C, X, Y + (Status_Height - Natural'Min
                 (Status_Height, UI_Text_Height)) / 2,
                 Unsigned_32'Image (Load_Seconds) & "s", Colors.muted, Colors.panel);
            end if;
         end;
      end if;
      Draw_Bitmap (C, App.Width (Win) - 8 - UI_Text_Width ("      Penny"),
        App.Height (Win) - 20, Penny_Artwork.Globe_16);
      Controls.Clear (Menu_Controls);
      Menus.Draw (C, Menu_Controls, Menu_State, Menu_Model, 500,
        (0, 0, App.Width (Win), Menu_Height), Colors);
      CuBit.UI.State.Finish_Frame (Menu_UI);
      if Settings_Open then Draw_Settings (C, Colors); end if;
      if Servo_Bookmarks.Is_Open (Bookmark_Dialog) then Servo_Bookmarks.Draw (C, Bookmark_Dialog, Colors); end if;
      Controls_Stale := False;
      CuBit.UI.State.Finish_Frame (Chrome_UI);
   end Draw_Chrome;

   function Prepare return Unsigned_32 is
      Repair : Rect;
      Ready : Boolean;
   begin
      if Paint_Open or else not App.Is_Open (Win) then return 0; end if;
      App.Begin_Paint (Win, App.Full_Rect (Win), Repair, Ready);
      Paint_Open := Ready;
      return (if Ready then 1 else 0);
   end Prepare;

   procedure Cancel is
   begin
      if Paint_Open then
         Paint_Open := False;
         App.Cancel_Paint (Win);
      end if;
   end Cancel;

   function Present
     (BGRA : System.Address; Length : Unsigned_64;
      Width, Height, Source_Pitch : Unsigned_32) return Unsigned_32
   is
      C : Canvas;
      V : aliased Viewport;
      Left, Top, Physical_Height, Target_Bytes : Natural;
      Matched : Boolean;
   begin
      if not Paint_Open then return 0; end if;
      -- A current complete page is retained by SWGL. Reconstruct the complete
      -- candidate from it + authoritative chrome, covering both slots' debt.
      C := App.Canvas (Win);
      Metrics (V'Access);
      Left := Geometry.Edge (Page_Area.x, C.densityNumerator, C.densityDenominator);
      Top := Geometry.Edge (Page_Area.y, C.densityNumerator, C.densityDenominator);
      Physical_Height := Geometry.Edge (C.height, C.densityNumerator, C.densityDenominator);
      -- Configured Frame_Pair storage is capped at 16 MiB. These guards also
      -- avoid unchecked foreign-length/address overflow before imported views.
      Matched := Servo_Frame_Copy.Accepts_BGRA
        (Length, Width, Height, V.Width, V.Height, Source_Pitch,
         C.pitch, Physical_Height, Top, Left) and then
        BGRA /= System.Null_Address and then Length <= Max_Bytes and then
        To_Integer (BGRA) <= Integer_Address'Last - Integer_Address (Length);
      if Matched then
         Target_Bytes := C.pitch * Physical_Height;
         declare
            Source : Servo_Frame_Copy.Bytes (0 .. Natural (Length) - 1)
              with Import, Address => BGRA;
            Target : Servo_Frame_Copy.Pixels (0 .. Target_Bytes / 4 - 1)
              with Import, Address => C.addr;
         begin
            Servo_Frame_Copy.Paint_BGRA
              (Source, Positive (Source_Pitch), Target, C.pitch / 4,
              (Left, Top, Positive (Width), Positive (Height)));
         end;
      else
         Fill_Rect (C, App.Full_Rect (Win), 16#FFFFFF#);
      end if;
      Draw_Chrome (C);
      Paint_Open := False;
      App.Present (Win, App.Full_Rect (Win));
      Chrome_Dirty := False;
      if not Matched then return 2;
      elsif App.Frame_Pending (Win) then return 0;
      else return 1; end if;
   end Present;

   function Pending return Unsigned_32 is
     (if Chrome_Dirty or else App.Frame_Pending (Win) then 1 else 0);

   procedure Window_Error is
   begin Window_Limit := True; Chrome_Dirty := True; end Window_Error;

   function Is_Open return Boolean is (App.Is_Open (Win));

   procedure Close is
   begin
      Cancel;
      App.Close (Win);
      -- UI.App retains uncertain loans; repeating Close retries retirement.
   end Close;
end Servo_Session;
