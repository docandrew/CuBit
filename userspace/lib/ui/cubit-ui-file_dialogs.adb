with CuBit.Keys;
with CuBit.UI.Icons;
with CuBit.UI.Keycaps;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body CuBit.UI.File_Dialogs is
   use CuBit.File_Selection;
   package Keys renames CuBit.Keys;
   package KC renames CuBit.UI.Keycaps;
   package M renames CuBit.UI_Metrics;

   --  Geometry from the UI em (CuBit.UI_Metrics): a title band, the
   --  location/navigation bar, optional Places sidebar + file table, then the
   --  filename field, hint/error line and action buttons.
   Row_Height : constant := M.Compact_Row_Height;
   Inset : constant := M.Space_L;
   Title_Height : constant := M.Compact_Row_Height;
   Line_Row : constant := M.Dense_Row_Height;
   Location_Top : constant := 2 + Title_Height + M.Space_M;
   List_Top : constant := Location_Top + Line_Row + M.Space_M;
   Browser_Location_H : constant := M.Control_Height;
   Browser_List_Top : constant := Location_Top + Browser_Location_H + M.Space_M;
   Button_Width : constant := 6 * M.Base_Em;
   Button_Height : constant := M.Control_Height;
   Button_Gap : constant := M.Space_M;
   Field_Height : constant := M.Control_Height;
   Label_Width : constant := 5 * M.Base_Em;
   Sidebar_Width : constant := 9 * M.Base_Em;
   Up_Button_Width : constant := 4 * M.Base_Em + 6;
   --  From the frame's bottom: the buttons, the hint line above them, the
   --  filename field above that.
   Buttons_Up : constant := Button_Height + Inset;
   Hint_Up : constant := Buttons_Up + M.Space_XL + Line_Row;
   Name_Up : constant := Hint_Up + Field_Height + M.Space_S + M.Space_XS;
   List_Gap : constant := M.Space_L + M.Space_M;
   Frame_Width : constant := 38 * M.Base_Em;
   Frame_Height : constant := 25 * M.Base_Em;
   Browser_Frame_Width : constant := 46 * M.Base_Em;
   Browser_Frame_Height : constant := 28 * M.Base_Em;
   Confirmation_Width : constant := 30 * M.Base_Em;
   Confirmation_Height : constant := 12 * M.Base_Em + M.Space_M;
   Message_Step : constant := M.Line_Height + M.Space_L + 1;

   type Geometry is record
      Frame, Up_Btn, Location, Sidebar, List, Rows, Scroll, Name, Confirm, Cancel : Rect;
      Capacity : Positive := 1;
   end record;

   function Total_Items (State : Dialog_State) return Natural is
     (State.Folders.Count + State.Files.Count);

   function Is_Folder_Index (State : Dialog_State; Index : Natural) return Boolean is
     (Index >= 1 and then Index <= State.Folders.Count);

   procedure Append_Place (Places : in out Place_List; Label : String) is
      Len : constant Place_Label_Length := Natural'Min (Label'Length, Maximum_Place_Label);
   begin
      if Places.Count < Maximum_Places and then Len > 0 then
         Places.Count := Places.Count + 1;
         Places.Items (Places.Count).Text := [others => ' '];
         Places.Items (Places.Count).Text (1 .. Len) := Label (Label'First .. Label'First + Len - 1);
         Places.Items (Places.Count).Length := Len;
      end if;
   end Append_Place;

   function Confirm_Label (Mode : Dialog_Mode) return String is
     (case Mode is
         when Open_File => "Open",
         when Save_File => "Save",
         when Save_New_File => "Save new",
         when Unsaved_Changes => "Save");

   function Layout_Legacy (Width, Height : Natural) return Geometry is
      G : Geometry;
   begin
      if Width < 20 * M.Base_Em or else Height < List_Top + Name_Up + List_Gap + 4 * Row_Height then
         return G;
      end if;
      G.Frame := (0, 0, Natural'Min (Frame_Width, Width - 2 * Inset), Natural'Min (Frame_Height, Height - 2 * Inset));
      G.Frame.x := (Width - G.Frame.w) / 2;
      G.Frame.y := (Height - G.Frame.h) / 2;
      G.Location := (G.Frame.x + Inset, G.Frame.y + Location_Top, G.Frame.w - 2 * Inset, Line_Row);
      G.List := (G.Frame.x + Inset, G.Frame.y + List_Top, G.Frame.w - 2 * Inset,
                 G.Frame.h - List_Top - Name_Up - List_Gap);
      G.Rows := Layout_Table (G.List).Rows;
      G.Scroll := (G.Rows.x + G.Rows.w - 16, G.Rows.y, 16, G.Rows.h);
      G.Rows.w := G.Rows.w - 16;
      G.Capacity := Positive'Max (1, G.Rows.h / Row_Height);
      G.Name := (G.Frame.x + Inset + Label_Width, G.Frame.y + G.Frame.h - Name_Up,
                 G.Frame.w - 2 * Inset - Label_Width, Field_Height);
      G.Confirm := (G.Frame.x + G.Frame.w - Inset - 2 * Button_Width - Button_Gap,
                    G.Frame.y + G.Frame.h - Buttons_Up, Button_Width, Button_Height);
      G.Cancel := (G.Frame.x + G.Frame.w - Inset - Button_Width, G.Confirm.y, Button_Width, Button_Height);
      return G;
   end Layout_Legacy;

   function Layout_For (State : Dialog_State; Width, Height : Natural) return Geometry is
      G : Geometry;
      Has_Sidebar : Boolean;
      Content_X, Content_W : Natural;
      Enter_Chord : constant Keys.Chord := (Pressed => Keys.Enter, others => <>);
      Esc_Chord : constant Keys.Chord := (Pressed => Keys.Escape, others => <>);
      Confirm_W, Cancel_W : Natural;
   begin
      if not State.Browser then
         return Layout_Legacy (Width, Height);
      end if;
      if Width < 24 * M.Base_Em or else Height < Browser_List_Top + Name_Up + List_Gap + 3 * Row_Height then
         return Layout_Legacy (Width, Height);
      end if;
      G.Frame :=
        (0, 0,
         Natural'Min (Browser_Frame_Width, Width - 2 * Inset),
         Natural'Min (Browser_Frame_Height, Height - 2 * Inset));
      G.Frame.x := (Width - G.Frame.w) / 2;
      G.Frame.y := (Height - G.Frame.h) / 2;

      Has_Sidebar := State.Places.Count > 0 and then G.Frame.w >= Sidebar_Width + 24 * M.Base_Em;
      if Has_Sidebar then
         G.Sidebar :=
           (G.Frame.x + Inset, G.Frame.y + Location_Top, Sidebar_Width,
            G.Frame.h - Location_Top - Name_Up - List_Gap);
         Content_X := G.Sidebar.x + G.Sidebar.w + M.Space_M;
         Content_W := G.Frame.x + G.Frame.w - Inset - Content_X;
      else
         G.Sidebar := (others => 0);
         Content_X := G.Frame.x + Inset;
         Content_W := G.Frame.w - 2 * Inset;
      end if;

      G.Up_Btn := (Content_X, G.Frame.y + Location_Top, Up_Button_Width, Browser_Location_H);
      G.Location :=
        (G.Up_Btn.x + G.Up_Btn.w + M.Space_S, G.Frame.y + Location_Top,
         (if Content_W > Up_Button_Width + M.Space_S then Content_W - Up_Button_Width - M.Space_S else 1),
         Browser_Location_H);
      G.List :=
        (Content_X, G.Frame.y + Browser_List_Top, Content_W,
         G.Frame.h - Browser_List_Top - Name_Up - List_Gap);
      G.Rows := Layout_Table (G.List).Rows;
      G.Scroll := (G.Rows.x + G.Rows.w - 16, G.Rows.y, 16, G.Rows.h);
      G.Rows.w := (if G.Rows.w > 16 then G.Rows.w - 16 else 1);
      G.Capacity := Positive'Max (1, G.Rows.h / Row_Height);

      G.Name :=
        (G.Frame.x + Inset + Label_Width, G.Frame.y + G.Frame.h - Name_Up,
         G.Frame.w - 2 * Inset - Label_Width, Field_Height);
      Confirm_W := Natural'Max (Button_Width, Widgets.Button_Width (Confirm_Label (State.Operation), Enter_Chord));
      Cancel_W := Natural'Max (Button_Width, Widgets.Button_Width ("Cancel", Esc_Chord));
      G.Cancel := (G.Frame.x + G.Frame.w - Inset - Cancel_W, G.Frame.y + G.Frame.h - Buttons_Up, Cancel_W, Button_Height);
      G.Confirm := (G.Cancel.x - Button_Gap - Confirm_W, G.Cancel.y, Confirm_W, Button_Height);
      return G;
   end Layout_For;

   function Bounds (Width, Height : Natural) return Rect is (Layout_Legacy (Width, Height).Frame);

   function Bounds (State : Dialog_State; Width, Height : Natural) return Rect is
     (if State.Operation = Unsaved_Changes then Layout_Legacy (Width, Height).Frame
      else Layout_For (State, Width, Height).Frame);

   function Confirmation_Layout (Width, Height : Natural) return Geometry is
      G : Geometry := Layout_Legacy (Width, Height);
   begin
      if Is_Empty (G.Frame) then return G; end if;
      G.Frame.w := Natural'Min (Confirmation_Width, G.Frame.w);
      G.Frame.h := Confirmation_Height;
      G.Frame.x := (Width - G.Frame.w) / 2;
      G.Frame.y := (Height - G.Frame.h) / 2;
      G.Confirm.y := G.Frame.y + G.Frame.h - Buttons_Up;
      return G;
   end Confirmation_Layout;

   function Decision_Bounds (G : Geometry; Choice : Decision) return Rect is
      W : constant Natural := Natural'Min (Button_Width, (G.Frame.w - 2 * Inset - 2 * Button_Gap) / 3);
   begin
      return (G.Frame.x + G.Frame.w - Inset - 3 * W - 2 * Button_Gap +
                (W + Button_Gap) * (Decision'Pos (Choice) - Decision'Pos (Decision'First)),
              G.Confirm.y, W, Button_Height);
   end Decision_Bounds;

   function Hit_Decision (G : Geometry; X, Y : Natural) return Dialog_Action is
   begin
      for Choice in Decision loop
         if Point_In_Rect (X, Y, Decision_Bounds (G, Choice)) then return Choice; end if;
      end loop;
      return No_Action;
   end Hit_Decision;

   function Place_Row_Rect (G : Geometry; Index : Positive) return Rect is
      Row_H : constant Natural := Row_Height + 2;
   begin
      return (G.Sidebar.x + 3, G.Sidebar.y + 4 + (Index - 1) * Row_H,
              (if G.Sidebar.w > 6 then G.Sidebar.w - 6 else 1), Row_H - 2);
   end Place_Row_Rect;

   function Hit_Place (State : Dialog_State; G : Geometry; X, Y : Natural) return Place_Count is
   begin
      if Is_Empty (G.Sidebar) then
         return 0;
      end if;
      for I in 1 .. State.Places.Count loop
         if Point_In_Rect (X, Y, Place_Row_Rect (G, I)) then
            return I;
         end if;
      end loop;
      return 0;
   end Hit_Place;

   function Is_Open (State : Dialog_State) return Boolean is (State.Visible);
   function Mode (State : Dialog_State) return Dialog_Mode is (State.Operation);
   function Filename (State : Dialog_State) return String is (Editor.Content (State.Name));
   function Selected_Folder (State : Dialog_State) return String is
     (if Is_Folder_Index (State, State.Selected)
      then Value (State.Folders.Names (State.Selected)) else "");
   function Selected_Place (State : Dialog_State) return Natural is (State.Chosen_Place);

   procedure Close (State : in out Dialog_State) is
   begin
      State.Visible := False;
      State.Press := No_Press;
      State.Pressed_Place := 0;
      State.Decision_Press := No_Action;
   end Close;

   procedure Set_Error (State : in out Dialog_State; Message : String) is
   begin
      State.Error_Length := Natural'Min (Message'Length, State.Error_Text'Length);
      State.Error_Text (1 .. State.Error_Length) :=
        Message (Message'First .. Message'First + State.Error_Length - 1);
   end Set_Error;

   procedure Choose (State : in out Dialog_State; Index : Natural) is
      Accepted : Boolean;
      Total : constant Natural := Total_Items (State);
   begin
      if Index = 0 or else Index > Total then return; end if;
      State.Selected := Index;
      if not Is_Folder_Index (State, Index) then
         Editor.Initialize (State.Name, Value (State.Files.Names (Index - State.Folders.Count)), Accepted);
      end if;
      State.Error_Length := 0;
   end Choose;

   procedure Show
     (State : out Dialog_State; Mode : Dialog_Mode;
      Files : CuBit.File_Selection.File_List; Location : String;
      Suggested_Name : String := "";
      Title : String := ""; Kind : String := ""; Empty : String := "")
   is
      Accepted : Boolean;
      procedure Keep (Into : out String; Length : out Natural; Text : String) is
      begin
         Length := Natural'Min (Text'Length, Into'Length);
         Into := [others => ' '];
         Into (Into'First .. Into'First + Length - 1) := Text (Text'First .. Text'First + Length - 1);
      end Keep;
   begin
      State := (others => <>);
      Keep (State.Title_Text, State.Title_Length, Title);
      Keep (State.Kind_Text, State.Kind_Length, Kind);
      Keep (State.Empty_Text, State.Empty_Length, Empty);
      State.Visible := True;
      State.Browser := Mode = Save_File;
      State.Operation := Mode;
      State.Files := Files;
      State.Location_Length := Natural'Min (Location'Length, State.Location_Text'Length);
      State.Location_Text (1 .. State.Location_Length) :=
        Location (Location'First .. Location'First + State.Location_Length - 1);
      Editor.Initialize (State.Name, Suggested_Name, Accepted);
      if Mode = Open_File and then Files.Count > 0 then Choose (State, 1); end if;
      if Mode in Save_File | Save_New_File then
         State.Focus := Name_Field;
         Editor.Select_All (State.Name);
      end if;
   end Show;

   procedure Set_Places
     (State : in out Dialog_State; Places : Place_List; Active_Place : Place_Count := 0)
   is
   begin
      State.Places := Places;
      State.Active_Place := Active_Place;
      if Places.Count > 0 then
         State.Browser := True;
      end if;
   end Set_Places;

   procedure Set_Directory
     (State : in out Dialog_State; Location : String;
      Folders : CuBit.File_Selection.File_List;
      Files : CuBit.File_Selection.File_List;
      Can_Go_Up : Boolean := False;
      Active_Place : Place_Count := 0)
   is
      Accepted : Boolean;
   begin
      State.Browser := True;
      State.Folders := Folders;
      State.Files := Files;
      State.Can_Go_Up := Can_Go_Up;
      if Active_Place > 0 then
         State.Active_Place := Active_Place;
      end if;
      State.Location_Length := Natural'Min (Location'Length, State.Location_Text'Length);
      State.Location_Text := [others => ' '];
      State.Location_Text (1 .. State.Location_Length) :=
        Location (Location'First .. Location'First + State.Location_Length - 1);
      State.First_Row := 1;
      State.Error_Length := 0;
      State.Selected := 0;
      if State.Operation = Open_File then
         if Total_Items (State) > 0 then
            State.Selected := 1;
            if Files.Count > 0 and then Folders.Count = 0 then
               Editor.Initialize (State.Name, Value (Files.Names (1)), Accepted);
            else
               Editor.Initialize (State.Name, "", Accepted);
            end if;
         else
            Editor.Initialize (State.Name, "", Accepted);
         end if;
      end if;
   end Set_Directory;

   procedure Confirm_Unsaved (State : out Dialog_State; Filename : String) is
      Files : CuBit.File_Selection.File_List;
   begin
      Show (State, Unsaved_Changes, Files, "", Filename);
   end Confirm_Unsaved;

   procedure Handle_Decision
     (State : in out Dialog_State; Event : Dialog_Event;
      G : Geometry; Action : out Dialog_Action) is
      Hit : constant Dialog_Action := Hit_Decision (G, Event.X, Event.Y);
   begin
      Action := No_Action;
      case Event.Kind is
         when Tab | Left | Right =>
            if Event.Kind = Left or else (Event.Kind = Tab and then Event.Shift) then
               State.Decision_Focus := (if State.Decision_Focus = Decision'First then Decision'Last
                 else Decision'Pred (State.Decision_Focus));
            else
               State.Decision_Focus := (if State.Decision_Focus = Decision'Last then Decision'First
                 else Decision'Succ (State.Decision_Focus));
            end if;
         when Enter => Action := State.Decision_Focus;
         when Pointer_Down | Double_Click =>
            State.Decision_Press := Hit;
            if Hit in Decision then State.Decision_Focus := Hit; end if;
         when Pointer_Drag =>
            if Hit /= State.Decision_Press then State.Decision_Press := No_Action; end if;
         when Pointer_Up =>
            if Hit = State.Decision_Press and then Hit in Decision then Action := Hit; end if;
            State.Decision_Press := No_Action;
         when others => null;
      end case;
      if Action in Decision then Close (State); end if;
   end Handle_Decision;

   procedure Handle
     (State : in out Dialog_State; Event : Dialog_Event;
      Width, Height : Natural; Action : out Dialog_Action)
   is
      G : constant Geometry := Layout_For (State, Width, Height);
      Total : constant Natural := Total_Items (State);
      Maximum : constant Natural := Natural'Max (1, Total - Natural'Min (Total, G.Capacity) + 1);
      Changed : Boolean;
      Scroll_Result : Widget_Result;
      Step : Natural := 1;
      Position : Editor.Text_Position := 1;

      procedure Request_Submit is
      begin
         if State.Focus = File_List and then Is_Folder_Index (State, State.Selected) then
            Action := Enter_Folder;
         elsif not Valid_Leaf (Filename (State)) then
            Set_Error (State, "Enter a filename (letters, digits, spaces, . _ -; no paths).");
         else
            Action := Submit;
         end if;
      end Request_Submit;

      procedure Place_Name_Cursor (Extend : Boolean) is
         Text : constant String := Filename (State);
         X : constant Natural := G.Name.x + 8;
      begin
         if Event.X > X then
            Position := Position + UI_Text_Position_At (Text, Event.X - X);
         end if;
         Editor.Place_Cursor (State.Name, Position, Extend);
      end Place_Name_Cursor;
   begin
      Action := No_Action;
      if not State.Visible then return; end if;
      if Event.Kind in Pointer_Move | Pointer_Down | Pointer_Drag | Pointer_Up | Double_Click then
         State.Hover_X := Event.X;
         State.Hover_Y := Event.Y;
         State.Hover_Valid := True;
      end if;
      if Event.Kind = Escape then
         Close (State);
         Action := Cancelled;
         return;
      end if;
      if Is_Empty (G.Frame) then return; end if;
      if State.Operation = Unsaved_Changes then
         Handle_Decision (State, Event, Confirmation_Layout (Width, Height), Action);
         return;
      end if;
      State.First_Row := Natural'Min (State.First_Row, Maximum);
      case Event.Kind is
         when Tab =>
            if Event.Shift then
               State.Focus := (if State.Focus = Focus_Target'First then Focus_Target'Last
                 else Focus_Target'Pred (State.Focus));
            else
               State.Focus := (if State.Focus = Focus_Target'Last then Focus_Target'First
                 else Focus_Target'Succ (State.Focus));
            end if;
         when Enter =>
            if State.Focus = Cancel_Button then
               Close (State);
               Action := Cancelled;
            elsif State.Focus = Accept_Button and then Is_Folder_Index (State, State.Selected)
              and then Filename (State)'Length = 0
            then
               Action := Enter_Folder;
            else
               Request_Submit;
            end if;
         when Backspace =>
            if State.Focus = Name_Field then
               Editor.Backspace (State.Name, Changed);
               if Changed then State.Error_Length := 0; end if;
            elsif State.Focus = File_List and then State.Can_Go_Up then
               Action := Go_Up;
            end if;
         when Text_Input | Delete | Left | Right | Home | End_Key | Select_All =>
            if State.Focus = Name_Field then
               case Event.Kind is
                  when Text_Input =>
                     if Event.Character_Value in ' ' .. '~' and then
                       Editor.Length (State.Name) -
                         (Editor.Selection_Last (State.Name) - Editor.Selection_First (State.Name)) <
                           Maximum_Name_Length
                     then
                        Editor.Insert (State.Name, String'(1 => Event.Character_Value), Changed);
                        if Changed then State.Error_Length := 0; end if;
                     end if;
                  when Delete =>
                     Editor.Delete_Forward (State.Name, Changed);
                     if Changed then State.Error_Length := 0; end if;
                  when Left => Editor.Move (State.Name,
                    (if Event.Control then Editor.Move_Word_Left else Editor.Move_Left), Event.Shift);
                  when Right => Editor.Move (State.Name,
                    (if Event.Control then Editor.Move_Word_Right else Editor.Move_Right), Event.Shift);
                  when Home => Editor.Move (State.Name, Editor.Move_Start, Event.Shift);
                  when End_Key => Editor.Move (State.Name, Editor.Move_End, Event.Shift);
                  when Select_All => Editor.Select_All (State.Name);
                  when others => null;
               end case;
            end if;
         when Up | Down | Page_Up | Page_Down =>
            State.Focus := File_List;
            if Event.Kind in Page_Up | Page_Down then Step := G.Capacity; end if;
            if Total > 0 then
               if Event.Kind in Up | Page_Up then
                  Choose (State, Natural'Max (1, State.Selected - Natural'Min (State.Selected, Step)));
               else
                  Choose (State, Natural'Min (Total, State.Selected + Step));
               end if;
               if State.Selected < State.First_Row then State.First_Row := State.Selected;
               elsif State.Selected >= State.First_Row + G.Capacity then
                  State.First_Row := State.Selected - G.Capacity + 1;
               end if;
            end if;
         when Wheel_Up | Wheel_Down =>
            Apply_Wheel_Scroll (State.First_Row, 1, Maximum,
              (if Event.Kind = Wheel_Up then 1 else -1));
         when Pointer_Down | Double_Click | Pointer_Drag | Pointer_Up =>
            CuBit.UI.State.Begin_Frame (State.Scroll_State);
            CuBit.UI.State.Set_Pointer
              (State.Scroll_State, Event.X, Event.Y, Event.Kind /= Pointer_Up,
               pressed => Event.Kind in Pointer_Down | Double_Click,
               released => Event.Kind = Pointer_Up);
            Scroll_Result := CuBit.UI.State.Vertical_Scrollbar
              (State.Scroll_State, G.Scroll, State.First_Row, 1, Maximum,
               pageSize => G.Capacity, widgetID => 1);
            if Scroll_Result.active then State.Focus := File_List; end if;
            CuBit.UI.State.Finish_Frame (State.Scroll_State);
            if Event.Kind in Pointer_Down | Double_Click then
               State.Press := No_Press;
               State.Pressed_Place := 0;
               if Point_In_Rect (Event.X, Event.Y, G.Confirm) then
                  State.Press := Accept_Press; State.Focus := Accept_Button;
               elsif Point_In_Rect (Event.X, Event.Y, G.Cancel) then
                  State.Press := Cancel_Press; State.Focus := Cancel_Button;
               elsif State.Browser and then State.Can_Go_Up and then Point_In_Rect (Event.X, Event.Y, G.Up_Btn) then
                  State.Press := Up_Press;
               elsif State.Browser and then Hit_Place (State, G, Event.X, Event.Y) > 0 then
                  State.Press := Place_Press;
                  State.Pressed_Place := Hit_Place (State, G, Event.X, Event.Y);
               elsif Point_In_Rect (Event.X, Event.Y, G.Name) then
                  State.Focus := Name_Field; State.Press := Name_Press;
                  Place_Name_Cursor (Event.Shift);
                  if Event.Kind = Double_Click then Editor.Select_Word_At (State.Name, Position); end if;
               elsif Point_In_Rect (Event.X, Event.Y, G.Rows) then
                  State.Focus := File_List;
                  declare
                     Row : constant Natural := (Event.Y - G.Rows.y) / Row_Height;
                     Index : constant Natural := State.First_Row + Row;
                  begin
                     if Row < G.Capacity and then Index <= Total then
                        Choose (State, Index);
                        if Event.Kind = Double_Click then
                           if Is_Folder_Index (State, Index) then
                              Action := Enter_Folder;
                           else
                              Request_Submit;
                           end if;
                        end if;
                     end if;
                  end;
               end if;
            elsif Event.Kind = Pointer_Drag and then State.Press = Name_Press then
               Place_Name_Cursor (True);
            elsif Event.Kind = Pointer_Up then
               if State.Press = Accept_Press and then Point_In_Rect (Event.X, Event.Y, G.Confirm) then
                  if Is_Folder_Index (State, State.Selected) and then Filename (State)'Length = 0 then
                     Action := Enter_Folder;
                  else
                     Request_Submit;
                  end if;
               elsif State.Press = Cancel_Press and then Point_In_Rect (Event.X, Event.Y, G.Cancel) then
                  Close (State); Action := Cancelled;
               elsif State.Press = Up_Press and then State.Can_Go_Up
                 and then Point_In_Rect (Event.X, Event.Y, G.Up_Btn)
               then
                  Action := Go_Up;
               elsif State.Press = Place_Press and then State.Pressed_Place > 0
                 and then Hit_Place (State, G, Event.X, Event.Y) = State.Pressed_Place
               then
                  State.Chosen_Place := State.Pressed_Place;
                  Action := Select_Place;
               end if;
               State.Press := No_Press;
               State.Pressed_Place := 0;
            end if;
         when others => null;
      end case;
   end Handle;

   function Lower_Char (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Ends_With (Text, Suffix : String) return Boolean is
   begin
      if Text'Length < Suffix'Length then
         return False;
      end if;
      for K in 0 .. Suffix'Length - 1 loop
         if Lower_Char (Text (Text'Last - Suffix'Length + 1 + K)) /= Suffix (Suffix'First + K) then
            return False;
         end if;
      end loop;
      return True;
   end Ends_With;

   function File_Type_Label (State : Dialog_State; Name : String) return String is
   begin
      if State.Kind_Length > 0 then
         return State.Kind_Text (1 .. State.Kind_Length);
      elsif not State.Browser then
         return "CCL source";
      elsif Ends_With (Name, ".txt") then
         return "Text";
      elsif Ends_With (Name, ".md") then
         return "Markdown";
      elsif Ends_With (Name, ".ccl") then
         return "CCL";
      elsif Ends_With (Name, ".ads") or else Ends_With (Name, ".adb") then
         return "Ada";
      elsif Ends_With (Name, ".rs") then
         return "Rust";
      elsif Ends_With (Name, ".c") or else Ends_With (Name, ".h") then
         return "C";
      elsif Ends_With (Name, ".json") then
         return "JSON";
      else
         return "File";
      end if;
   end File_Type_Label;

   procedure Draw (C : Canvas; State : Dialog_State; Colors : Theme) is
      G : constant Geometry := (if State.Operation = Unsaved_Changes then
        Confirmation_Layout (C.width, C.height) else Layout_For (State, C.width, C.height));
      Header : constant Rect := Layout_Table (G.List).Header;
      Type_W : constant Natural := 100;
      Columns : constant Table_Column_Layout :=
        (First_Width => (if G.Rows.w > Type_W then G.Rows.w - Type_W else 0),
         Second_Width => Type_W, Cell_Padding => 5);
      Total : constant Natural := Total_Items (State);
      Maximum : constant Natural := Natural'Max (1, Total - Natural'Min (Total, G.Capacity) + 1);
      First : constant Natural := Natural'Min (State.First_Row, Maximum);
      Enter_Chord : constant Keys.Chord := (Pressed => Keys.Enter, others => <>);
      Esc_Chord : constant Keys.Chord := (Pressed => Keys.Escape, others => <>);

      procedure Draw_Action_Button
        (Box : Rect; Label : String; Pressed, Hot, Focused : Boolean;
         Hint : Keys.Chord; Shade : KC.Tone)
      is
         Style : constant Button_Style :=
           (if Pressed then Button_Pressed elsif Hot then Button_Hot else Button_Normal);
      begin
         if State.Browser then
            Draw_Button (C, Box, Colors, Style, "");
            declare
               Text_W : constant Natural := UI_Text_Width (Label);
               Cap_W : constant Natural := KC.Width (Hint);
               All_W : constant Natural := Text_W + Widgets.HINT_GAP + Cap_W;
               X : constant Natural := Box.x + (if Box.w > All_W then (Box.w - All_W) / 2 else 4);
               TY : constant Natural := Box.y + (if Box.h > UI_Text_Height then (Box.h - UI_Text_Height) / 2 else 0);
               KY : constant Natural := Box.y + (if Box.h > KC.Height then (Box.h - KC.Height) / 2 else 0);
               Clip : constant Canvas := With_Clip (C, Box);
            begin
               Draw_UI_Text_Transparent (Clip, X, TY, Label, Colors.text);
               KC.Draw (Clip, X + Text_W + Widgets.HINT_GAP, KY, Hint, Colors, Shade);
            end;
         else
            Draw_Button (C, Box, Colors, Style, Label);
         end if;
         if Focused and then Box.w > 6 and then Box.h > 6 then
            Stroke_Rect (C, (Box.x + 3, Box.y + 3, Box.w - 6, Box.h - 6), Colors.accent, Colors.accent);
         end if;
      end Draw_Action_Button;
   begin
      if not State.Visible or else Is_Empty (G.Frame) then return; end if;
      Draw_Button (C, G.Frame, Colors, Button_Normal, "");
      Fill_Vertical_Gradient
        (C, (G.Frame.x + 2, G.Frame.y + 2, G.Frame.w - 4, Title_Height),
         Colors.activeTitleTop, Colors.activeTitleBottom);
      Draw_UI_Text_Transparent
        (With_Clip (C, G.Frame), G.Frame.x + Inset, G.Frame.y + 2 + (Title_Height - M.Line_Height) / 2,
         (if State.Title_Length > 0 and then State.Operation /= Unsaved_Changes
          then State.Title_Text (1 .. State.Title_Length)
          else (case State.Operation is
                   when Open_File => (if State.Browser then "Open File" else "Open CCL source"),
                   when Save_File => "Save File",
                   when Save_New_File => "Save CCL source as a new file",
                   when Unsaved_Changes => "Unsaved changes")),
         Colors.selectionText);
      if State.Operation = Unsaved_Changes then
         Widgets.Label (C, (G.Frame.x + M.Space_XL, G.Frame.y + Location_Top + M.Space_M,
                            G.Frame.w - 2 * M.Space_XL, Row_Height), Colors,
           "Save changes before opening another file?");
         Widgets.Label (C, (G.Frame.x + M.Space_XL, G.Frame.y + Location_Top + M.Space_M + Message_Step,
                            G.Frame.w - 2 * M.Space_XL, Row_Height), Colors,
           (if Filename (State)'Length = 0 then "Untitled" else Filename (State)));
         Widgets.Label (C, (G.Frame.x + M.Space_XL, G.Frame.y + Location_Top + M.Space_M + 2 * Message_Step,
                            G.Frame.w - 2 * M.Space_XL, Row_Height), Colors,
           "Discard loses these edits when another file opens.");
         for Choice in Decision loop
            declare
               B : constant Rect := Decision_Bounds (G, Choice);
            begin
               Draw_Button (C, B, Colors,
                 (if State.Decision_Press = Choice then Button_Pressed else Button_Normal),
                 (case Choice is when Save_Changes => "Save", when Discard_Changes => "Discard",
                                 when Cancelled => "Cancel"));
               if State.Decision_Focus = Choice then
                  Stroke_Rect (C, (B.x + 3, B.y + 3, B.w - 6, B.h - 6), Colors.accent, Colors.accent);
               end if;
            end;
         end loop;
         return;
      end if;

      --  Places sidebar (when populated).
      if State.Browser and then not Is_Empty (G.Sidebar) then
         Fill_Rect (C, G.Sidebar, Colors.field);
         Stroke_Rect (C, G.Sidebar, Colors.darkShadow, Colors.highlight);
         if G.Sidebar.w > 2 and then G.Sidebar.h > 2 then
            Stroke_Rect (C, (G.Sidebar.x + 1, G.Sidebar.y + 1, G.Sidebar.w - 2, G.Sidebar.h - 2),
                         Colors.shadow, Colors.edge);
         end if;
         declare
            Side_Clip : constant Canvas :=
              With_Clip (C, (G.Sidebar.x + 2, G.Sidebar.y + 2, G.Sidebar.w - 4, G.Sidebar.h - 4));
         begin
            for I in 1 .. State.Places.Count loop
               declare
                  PR : constant Rect := Place_Row_Rect (G, I);
                  Active : constant Boolean := I = State.Active_Place;
                  Hot : constant Boolean :=
                    State.Hover_Valid and then Point_In_Rect (State.Hover_X, State.Hover_Y, PR);
                  BG : constant Color :=
                    (if Active then Colors.selection elsif Hot then Colors.highlight else Colors.field);
                  FG : constant Color := (if Active then Colors.selectionText else Colors.text);
                  Lbl : constant String :=
                    State.Places.Items (I).Text (1 .. State.Places.Items (I).Length);
               begin
                  if Active or else Hot then
                     Fill_Rect (Side_Clip, PR, BG);
                  end if;
                  Icons.Draw
                    (Side_Clip, PR.x + 4, PR.y + (if PR.h > Icons.ICON_SIZE then (PR.h - Icons.ICON_SIZE) / 2 else 0),
                     (if I = 1 then Icons.Home_Folder else Icons.Folder));
                  Draw_UI_Text_Transparent
                    (With_Clip (Side_Clip, PR), PR.x + 24,
                     PR.y + (if PR.h > UI_Text_Height then (PR.h - UI_Text_Height) / 2 else 0),
                     Fit_UI_Text (Lbl, (if PR.w > 28 then PR.w - 28 else 0)), FG);
               end;
            end loop;
         end;
      end if;

      --  Location bar (plus Up button in browser mode).
      if State.Browser then
         declare
            Up_Hot : constant Boolean :=
              State.Can_Go_Up and then State.Hover_Valid
              and then Point_In_Rect (State.Hover_X, State.Hover_Y, G.Up_Btn);
            Up_Style : constant Button_Style :=
              (if not State.Can_Go_Up then Button_Disabled
               elsif State.Press = Up_Press then Button_Pressed
               elsif Up_Hot then Button_Hot
               else Button_Normal);
         begin
            Draw_Button (C, G.Up_Btn, Colors, Up_Style, "");
            Icons.Draw
              (With_Clip (C, G.Up_Btn), G.Up_Btn.x + 6,
               G.Up_Btn.y + (if G.Up_Btn.h > Icons.ICON_SIZE then (G.Up_Btn.h - Icons.ICON_SIZE) / 2 else 0),
               Icons.Go_Up, Enabled => State.Can_Go_Up);
            Draw_UI_Text_Transparent
              (With_Clip (C, G.Up_Btn), G.Up_Btn.x + 25,
               G.Up_Btn.y + (if G.Up_Btn.h > UI_Text_Height then (G.Up_Btn.h - UI_Text_Height) / 2 else 0),
               "Up", (if State.Can_Go_Up then Colors.text else Colors.muted));
         end;
         Fill_Rect (C, G.Location, Colors.panel);
         Stroke_Rect (C, G.Location, Colors.shadow, Colors.highlight);
         Widgets.Label
           (C, (G.Location.x + 8, G.Location.y,
                (if G.Location.w > 14 then G.Location.w - 14 else 1), G.Location.h),
            Colors, State.Location_Text (1 .. State.Location_Length));
      else
         Widgets.Label (C, G.Location, Colors, State.Location_Text (1 .. State.Location_Length));
      end if;

      Draw_Table_Viewport (C, G.List, Colors);
      Draw_Table_Header (C, Header, Colors, "Name", "Type", "", Columns);
      for Row in 0 .. G.Capacity - 1 loop
         exit when First + Row > Total;
         declare
            Idx : constant Positive := First + Row;
            Row_R : constant Rect := (G.Rows.x, G.Rows.y + Row * Row_Height, G.Rows.w, Row_Height);
            Sel : constant Boolean := State.Selected = Idx;
            Hot : constant Boolean :=
              State.Hover_Valid and then Point_In_Rect (State.Hover_X, State.Hover_Y, Row_R);
            Is_Dir : constant Boolean := Is_Folder_Index (State, Idx);
            Item_Name : constant String :=
              (if Is_Dir then Value (State.Folders.Names (Idx))
               else Value (State.Files.Names (Idx - State.Folders.Count)));
            Kind_Lbl : constant String :=
              (if Is_Dir then "Folder" else File_Type_Label (State, Item_Name));
         begin
            if State.Browser then
               declare
                  Row_Clip : constant Canvas := With_Clip (C, Row_R);
                  BG : constant Color :=
                    (if Sel then Colors.selection elsif Hot then Colors.highlight else Colors.field);
                  FG : constant Color := (if Sel then Colors.selectionText else Colors.text);
                  Sub_FG : constant Color := (if Sel then Colors.selectionText else Colors.muted);
                  Name_W : constant Natural :=
                    (if Columns.First_Width > 28 then Columns.First_Width - 28 else 0);
                  TY : constant Natural :=
                    Row_R.y + (if Row_R.h > UI_Text_Height then (Row_R.h - UI_Text_Height) / 2 else 0);
                  IY : constant Natural :=
                    Row_R.y + (if Row_R.h > Icons.ICON_SIZE then (Row_R.h - Icons.ICON_SIZE) / 2 else 0);
               begin
                  Fill_Rect (Row_Clip, Row_R, BG);
                  Fill_Rect (Row_Clip, (Row_R.x, Row_R.y + Row_R.h - 1, Row_R.w, 1), Colors.edge);
                  Icons.Draw
                    (Row_Clip, Row_R.x + 5, IY, (if Is_Dir then Icons.Folder else Icons.Document_File));
                  Draw_UI_Text_Transparent
                    (Row_Clip, Row_R.x + 25, TY, Fit_UI_Text (Item_Name, Name_W), FG);
                  Draw_UI_Text_Transparent
                    (Row_Clip, Row_R.x + Columns.First_Width + Columns.Cell_Padding, TY,
                     Fit_UI_Text (Kind_Lbl, Type_W - 10), Sub_FG);
               end;
            else
               Draw_Table_Row
                 (With_Clip (C, G.Rows), Row_R, Colors, Sel, Hot,
                  Item_Name, Kind_Lbl, "", Columns);
            end if;
         end;
      end loop;
      if Total = 0 then
         Draw_UI_Text_Transparent (With_Clip (C, G.Rows), G.Rows.x + 8, G.Rows.y + 6,
           (if State.Empty_Length > 0 then State.Empty_Text (1 .. State.Empty_Length)
            elsif State.Browser then "This folder is empty."
            else "No saved CCL files in this workspace"), Colors.muted);
      end if;
      if State.Focus = File_List then Stroke_Rect (C, G.List, Colors.accent, Colors.accent); end if;
      Draw_Vertical_Scrollbar
        (C, G.Scroll, Colors, 1, Maximum, First, False,
         CuBit.UI.State.Active_Scrollbar_Part (State.Scroll_State) /= Scrollbar_None,
         G.Capacity, CuBit.UI.State.Active_Scrollbar_Part (State.Scroll_State));
      Widgets.Label (C, (G.Frame.x + Inset, G.Name.y, Label_Width - M.Space_S, G.Name.h), Colors, "Filename:");
      Draw_Text_Edit_Field
        (C, G.Name, Colors, Filename (State), Editor.Cursor (State.Name) - 1,
         Editor.Selection_First (State.Name) - 1, Editor.Selection_Last (State.Name) - 1,
         State.Focus = Name_Field, False,
         placeholder => (if State.Browser then "Enter filename" else ""));
      declare
         Hint_R : constant Rect := (G.Frame.x + Inset, G.Frame.y + G.Frame.h - Hint_Up, G.Frame.w - 2 * Inset, Line_Row);
      begin
         if State.Error_Length > 0 then
            Draw_UI_Text_Transparent
              (With_Clip (C, Hint_R), Hint_R.x,
               Hint_R.y + (if Hint_R.h > UI_Text_Height then (Hint_R.h - UI_Text_Height) / 2 else 0),
               Fit_UI_Text (State.Error_Text (1 .. State.Error_Length), Hint_R.w), Colors.danger);
         elsif not State.Browser then
            Widgets.Label (C, Hint_R, Colors,
              (if State.Operation = Save_New_File
               then "New .ccl file only; existing files will not be overwritten."
               else "Authorized workspace only. Enter opens; Escape cancels."));
         end if;
      end;
      Draw_Action_Button
        (G.Confirm, Confirm_Label (State.Operation),
         Pressed => State.Press = Accept_Press,
         Hot => State.Hover_Valid and then Point_In_Rect (State.Hover_X, State.Hover_Y, G.Confirm),
         Focused => State.Focus = Accept_Button,
         Hint => Enter_Chord, Shade => KC.Accent);
      Draw_Action_Button
        (G.Cancel, "Cancel",
         Pressed => State.Press = Cancel_Press,
         Hot => State.Hover_Valid and then Point_In_Rect (State.Hover_X, State.Hover_Y, G.Cancel),
         Focused => State.Focus = Cancel_Button,
         Hint => Esc_Chord, Shade => KC.Neutral);
   end Draw;

   procedure Edit_Name (State : in out Dialog_State) is
      Changed : Boolean;
   begin
      if not State.Visible or else State.Operation = Unsaved_Changes then
         return;
      end if;
      State.Focus := Name_Field;
      Process (State.Name, Changed);
      if Changed then
         State.Error_Length := 0;
      end if;
   end Edit_Name;
end CuBit.UI.File_Dialogs;
