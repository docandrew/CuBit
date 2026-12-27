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
      Frame, Up_Btn, Location, Sidebar, List, Rows, Scroll, Name, Filter, Confirm, Cancel : Rect;
      Capacity : Positive := 1;
   end record;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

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

   function Make_Filter (Label, Extensions : String) return File_Filter is
      F  : File_Filter := No_Filter;
      LL : constant Natural := Natural'Min (Label'Length, Maximum_Filter_Label);
      EL : constant Natural := Natural'Min (Extensions'Length, Maximum_Extensions);
   begin
      F.Label_Len := LL;
      if LL > 0 then
         F.Label (1 .. LL) := Label (Label'First .. Label'First + LL - 1);
      end if;
      F.Ext_Len := EL;
      if EL > 0 then
         F.Extensions (1 .. EL) := Extensions (Extensions'First .. Extensions'First + EL - 1);
      end if;
      return F;
   end Make_Filter;

   function Matches_Filter (Name : String; Filter : File_Filter) return Boolean is
      Pos : Positive := 1;
   begin
      if Filter.Ext_Len = 0 then
         return True;
      end if;
      while Pos <= Filter.Ext_Len loop
         while Pos <= Filter.Ext_Len
           and then Filter.Extensions (Pos) in ',' | ';' | ' '
         loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Filter.Ext_Len;
         declare
            Start : Positive := Pos;
            Last  : Natural := Pos;
         begin
            while Last <= Filter.Ext_Len
              and then Filter.Extensions (Last) not in ',' | ';' | ' '
            loop
               Last := Last + 1;
            end loop;
            Pos := Last;
            Last := Last - 1;
            --  Strip optional leading '*' and '.' (accepts "*.mp3", ".mp3", or "mp3").
            while Start <= Last and then Filter.Extensions (Start) = '*' loop
               Start := Start + 1;
            end loop;
            if Start > Last then
               return True;
            end if;
            if Filter.Extensions (Start) = '.' then
               Start := Start + 1;
            end if;
            if Start <= Last then
               declare
                  Tok : String (1 .. Last - Start + 2);
               begin
                  Tok (1) := '.';
                  for K in 0 .. Last - Start loop
                     Tok (2 + K) := Lower_Char (Filter.Extensions (Start + K));
                  end loop;
                  if Ends_With (Name, Tok) then
                     return True;
                  end if;
               end;
            end if;
         end;
      end loop;
      return False;
   end Matches_Filter;

   function Has_Filter (State : Dialog_State) return Boolean is
     (State.Browser and then State.Filter.Ext_Len > 0);

   function Multi_Enabled (State : Dialog_State) return Boolean is
     (State.Sel_Mode = Multi_Selection
      and then State.Operation in Open_File | Open_File_Or_Folder);

   function Filter_Choice_Label (State : Dialog_State; Choice : Positive) return String is
   begin
      if Choice = 1 then
         if State.Filter.Label_Len > 0 then
            return State.Filter.Label (1 .. State.Filter.Label_Len);
         elsif State.Filter.Ext_Len > 0 then
            return State.Filter.Extensions (1 .. State.Filter.Ext_Len);
         end if;
      end if;
      return "All files (*)";
   end Filter_Choice_Label;

   function Active_Filter_Label (State : Dialog_State) return String is
     (Filter_Choice_Label (State, (if State.Show_All_Files then 2 else 1)));

   function Total_Items (State : Dialog_State) return Natural is
     (State.Folders.Count + State.Visible_File_Count);

   function Is_Folder_Index (State : Dialog_State; Index : Natural) return Boolean is
     (Index >= 1 and then Index <= State.Folders.Count);

   function Has_File_Selection (State : Dialog_State) return Boolean is
     (State.Selected_File_Count > 0 or else Editor.Length (State.Name) > 0);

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

   function Confirm_Label (State : Dialog_State) return String is
     (case State.Operation is
         when Open_File =>
           (if Multi_Enabled (State) and then State.Selected_File_Count > 1
            then "Open " & Trim_Nat (State.Selected_File_Count) & " Files"
            else "Open"),
         when Open_Folder => "Select Folder",
         when Open_File_Or_Folder =>
           (if Multi_Enabled (State) and then State.Selected_File_Count > 1
            then "Open " & Trim_Nat (State.Selected_File_Count) & " Files"
            elsif Has_File_Selection (State)
            then "Open File"
            else "Open Folder"),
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
      Loc_Top, BList_Top : Natural;
   begin
      if not State.Browser then
         return Layout_Legacy (Width, Height);
      end if;
      Loc_Top := (if State.Full_Window then Inset else Location_Top);
      BList_Top := Loc_Top + Browser_Location_H + M.Space_M;
      if Width < 24 * M.Base_Em or else Height < BList_Top + Name_Up + List_Gap + 3 * Row_Height then
         return Layout_Legacy (Width, Height);
      end if;
      if State.Full_Window then
         G.Frame := (0, 0, Width, Height);
      else
         G.Frame :=
           (0, 0,
            Natural'Min (Browser_Frame_Width, Width - 2 * Inset),
            Natural'Min (Browser_Frame_Height, Height - 2 * Inset));
         G.Frame.x := (Width - G.Frame.w) / 2;
         G.Frame.y := (Height - G.Frame.h) / 2;
      end if;

      Has_Sidebar := State.Places.Count > 0 and then G.Frame.w >= Sidebar_Width + 24 * M.Base_Em;
      if Has_Sidebar then
         G.Sidebar :=
           (G.Frame.x + Inset, G.Frame.y + Loc_Top, Sidebar_Width,
            G.Frame.h - Loc_Top - Name_Up - List_Gap);
         Content_X := G.Sidebar.x + G.Sidebar.w + M.Space_M;
         Content_W := G.Frame.x + G.Frame.w - Inset - Content_X;
      else
         G.Sidebar := (others => 0);
         Content_X := G.Frame.x + Inset;
         Content_W := G.Frame.w - 2 * Inset;
      end if;

      G.Up_Btn := (Content_X, G.Frame.y + Loc_Top, Up_Button_Width, Browser_Location_H);
      G.Location :=
        (G.Up_Btn.x + G.Up_Btn.w + M.Space_S, G.Frame.y + Loc_Top,
         (if Content_W > Up_Button_Width + M.Space_S then Content_W - Up_Button_Width - M.Space_S else 1),
         Browser_Location_H);
      G.List :=
        (Content_X, G.Frame.y + BList_Top, Content_W,
         G.Frame.h - BList_Top - Name_Up - List_Gap);
      G.Rows := Layout_Table (G.List).Rows;
      G.Scroll := (G.Rows.x + G.Rows.w - 16, G.Rows.y, 16, G.Rows.h);
      G.Rows.w := (if G.Rows.w > 16 then G.Rows.w - 16 else 1);
      G.Capacity := Positive'Max (1, G.Rows.h / Row_Height);

      declare
         Avail_W : constant Natural :=
           (if G.Frame.w > 2 * Inset + Label_Width
            then G.Frame.w - 2 * Inset - Label_Width
            else 1);
      begin
         if Has_Filter (State) and then Avail_W > 220 then
            declare
               W1 : constant Natural := UI_Text_Width (Filter_Choice_Label (State, 1));
               W2 : constant Natural := UI_Text_Width ("All files (*)");
               Want_FW : constant Natural := Natural'Max (140, Natural'Max (W1, W2) + 36);
               Max_FW  : constant Natural := (Avail_W * 48) / 100;
               FW      : constant Natural := Natural'Min (Want_FW, Max_FW);
               Name_W  : constant Natural :=
                 (if Avail_W > FW + M.Space_S then Avail_W - FW - M.Space_S else 1);
            begin
               G.Name :=
                 (G.Frame.x + Inset + Label_Width, G.Frame.y + G.Frame.h - Name_Up,
                  Name_W, Field_Height);
               G.Filter :=
                 (G.Name.x + G.Name.w + M.Space_S, G.Name.y, FW, Field_Height);
            end;
         else
            G.Name :=
              (G.Frame.x + Inset + Label_Width, G.Frame.y + G.Frame.h - Name_Up,
               Avail_W, Field_Height);
            G.Filter := (others => 0);
         end if;
      end;
      Confirm_W := Natural'Max (Button_Width, Widgets.Button_Width (Confirm_Label (State), Enter_Chord));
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

   function Filter_Popup_Rect (State : Dialog_State; G : Geometry) return Rect is
      Popup_H : constant Natural := 2 * Field_Height + 4;
      W1      : constant Natural := UI_Text_Width (Filter_Choice_Label (State, 1));
      W2      : constant Natural := UI_Text_Width ("All files (*)");
      Max_W   : constant Natural := (if G.Frame.w > 2 * Inset then G.Frame.w - 2 * Inset else G.Filter.w);
      Popup_W : constant Natural := Natural'Min (Max_W, Natural'Max (G.Filter.w, Natural'Max (W1, W2) + 20));
      Popup_X : constant Natural :=
        (if G.Filter.x + G.Filter.w >= Popup_W then G.Filter.x + G.Filter.w - Popup_W
         else G.Frame.x + Inset);
      Popup_Y : constant Natural :=
        (if G.Filter.y >= Popup_H then G.Filter.y - Popup_H else G.Frame.y + Inset);
   begin
      if Is_Empty (G.Filter) then
         return (others => 0);
      end if;
      return (Popup_X, Popup_Y, Popup_W, Popup_H);
   end Filter_Popup_Rect;

   function Hit_Filter_Choice (Popup : Rect; X, Y : Natural) return Natural is
   begin
      if Is_Empty (Popup) or else not Point_In_Rect (X, Y, Popup) then
         return 0;
      end if;
      if Y >= Popup.y + 2 and then Y < Popup.y + 2 + Field_Height then
         return 1;
      elsif Y >= Popup.y + 2 + Field_Height and then Y < Popup.y + 2 + 2 * Field_Height then
         return 2;
      end if;
      return 0;
   end Hit_Filter_Choice;

   function Is_Open (State : Dialog_State) return Boolean is (State.Visible);
   function Mode (State : Dialog_State) return Dialog_Mode is (State.Operation);
   function Selection (State : Dialog_State) return Selection_Mode is (State.Sel_Mode);
   function Showing_All_Files (State : Dialog_State) return Boolean is (State.Show_All_Files);
   function Visible_File_Count (State : Dialog_State) return Natural is (State.Visible_File_Count);
   function Filename (State : Dialog_State) return String is (Editor.Content (State.Name));
   function Selected_File_Count (State : Dialog_State) return Natural is (State.Selected_File_Count);
   function Selected_File_Name (State : Dialog_State; Index : Positive) return String is
      Seen : Natural := 0;
   begin
      if Index > State.Selected_File_Count then
         return "";
      end if;
      for I in 1 .. State.Files.Count loop
         if State.Selected_Files (I) then
            Seen := Seen + 1;
            if Seen = Index then
               return Value (State.Files.Names (I));
            end if;
         end if;
      end loop;
      return "";
   end Selected_File_Name;
   function Selected_Folder (State : Dialog_State) return String is
     (if Is_Folder_Index (State, State.Selected)
      then Value (State.Folders.Names (State.Selected)) else "");
   function Selected_Place (State : Dialog_State) return Natural is (State.Chosen_Place);

   procedure Close (State : in out Dialog_State) is
   begin
      State.Visible := False;
      State.Filter_Open := False;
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

   procedure Clear_File_Selection (State : in out Dialog_State) is
   begin
      State.Selected_Files := [others => False];
      State.Selected_File_Count := 0;
      State.Anchor_Visible := 0;
   end Clear_File_Selection;

   procedure Sync_Multi_Selection_Summary (State : in out Dialog_State) is
      Count : Natural := 0;
      Only  : Natural := 0;
      Accepted : Boolean;
   begin
      for I in 1 .. State.Files.Count loop
         if State.Selected_Files (I) then
            Count := Count + 1;
            Only := I;
         end if;
      end loop;
      State.Selected_File_Count := Count;
      if Count = 1 then
         Editor.Initialize (State.Name, Value (State.Files.Names (Only)), Accepted);
      else
         Editor.Initialize (State.Name, "", Accepted);
      end if;
   end Sync_Multi_Selection_Summary;

   procedure Rebuild_Visible_Files (State : in out Dialog_State) is
      Count  : Visible_File_Index := 0;
      Filter_Active : constant Boolean :=
        State.Filter.Ext_Len > 0 and then not State.Show_All_Files;
      Sel_Changed : Boolean := False;
   begin
      for I in 1 .. State.Files.Count loop
         if not Filter_Active
           or else Matches_Filter (Value (State.Files.Names (I)), State.Filter)
         then
            Count := Count + 1;
            State.Visible_Files (Count) := I;
         else
            if State.Selected_Files (I) then
               State.Selected_Files (I) := False;
               Sel_Changed := True;
            end if;
         end if;
      end loop;
      State.Visible_File_Count := Count;
      State.Anchor_Visible := 0;
      if State.Selected > Total_Items (State) then
         State.Selected := 0;
      end if;
      if State.First_Row > Natural'Max (1, Total_Items (State)) then
         State.First_Row := 1;
      end if;
      if Sel_Changed and then State.Operation in Open_File | Open_File_Or_Folder then
         Sync_Multi_Selection_Summary (State);
      end if;
   end Rebuild_Visible_Files;

   procedure Set_Selection_Mode (State : in out Dialog_State; Selection : Selection_Mode) is
   begin
      State.Sel_Mode := Selection;
      if Selection = Single_Selection and then State.Selected_File_Count > 1 then
         --  Collapse multi-selection down to the first selected file cleanly.
         declare
            Kept : Natural := 0;
         begin
            for I in 1 .. State.Files.Count loop
               if State.Selected_Files (I) then
                  if Kept = 0 then
                     Kept := I;
                  else
                     State.Selected_Files (I) := False;
                  end if;
               end if;
            end loop;
            Sync_Multi_Selection_Summary (State);
         end;
      end if;
   end Set_Selection_Mode;

   procedure Set_Filter
     (State : in out Dialog_State; Filter : File_Filter; Show_All : Boolean := False)
   is
   begin
      State.Filter := Filter;
      State.Show_All_Files := Show_All;
      State.Filter_Open := False;
      State.Filter_Highlight := (if Show_All then 2 else 1);
      if Filter.Ext_Len > 0 then
         State.Browser := True;
      end if;
      Rebuild_Visible_Files (State);
   end Set_Filter;

   procedure Set_Full_Window (State : in out Dialog_State; Enabled : Boolean) is
   begin
      State.Full_Window := Enabled;
   end Set_Full_Window;

   procedure Set_Loading
     (State : in out Dialog_State; Loading : Boolean; Location : String := "")
   is
   begin
      State.Loading := Loading;
      if Loading then
         State.Folders := (others => <>);
         State.Files := (others => <>);
         State.Visible_File_Count := 0;
         State.Selected := 0;
         State.Selected_Files := [others => False];
         State.Selected_File_Count := 0;
         State.Anchor_Visible := 0;
         State.First_Row := 1;
         State.Error_Length := 0;
         if Location'Length > 0 then
            State.Location_Length := Natural'Min (Location'Length, State.Location_Text'Length);
            State.Location_Text := [others => ' '];
            State.Location_Text (1 .. State.Location_Length) :=
              Location (Location'First .. Location'First + State.Location_Length - 1);
         end if;
      end if;
   end Set_Loading;

   procedure Select_Row
     (State : in out Dialog_State;
      Index : Natural;
      Ctrl  : Boolean := False;
      Shift : Boolean := False)
   is
      Accepted : Boolean;
      Total : constant Natural := Total_Items (State);
   begin
      if Index = 0 or else Index > Total then return; end if;
      State.Selected := Index;
      State.Error_Length := 0;

      if State.Operation in Open_File | Open_File_Or_Folder then
         if Is_Folder_Index (State, Index) then
            Clear_File_Selection (State);
            Editor.Initialize (State.Name, "", Accepted);
         else
            declare
               Vis_Idx  : constant Positive := Index - State.Folders.Count;
               Real_Idx : constant Positive := State.Visible_Files (Vis_Idx);
            begin
               if Multi_Enabled (State) and then Ctrl then
                  State.Selected_Files (Real_Idx) := not State.Selected_Files (Real_Idx);
                  State.Anchor_Visible := Vis_Idx;
                  Sync_Multi_Selection_Summary (State);
               elsif Multi_Enabled (State) and then Shift
                 and then State.Anchor_Visible in 1 .. State.Visible_File_Count
               then
                  State.Selected_Files := [others => False];
                  for K in Natural'Min (State.Anchor_Visible, Vis_Idx)
                        .. Natural'Max (State.Anchor_Visible, Vis_Idx)
                  loop
                     State.Selected_Files (State.Visible_Files (K)) := True;
                  end loop;
                  Sync_Multi_Selection_Summary (State);
               else
                  State.Selected_Files := [others => False];
                  State.Selected_Files (Real_Idx) := True;
                  State.Selected_File_Count := 1;
                  State.Anchor_Visible := Vis_Idx;
                  Editor.Initialize (State.Name, Value (State.Files.Names (Real_Idx)), Accepted);
               end if;
            end;
         end if;
         return;
      end if;

      if not Is_Folder_Index (State, Index) then
         declare
            Real_Idx : constant Positive := State.Visible_Files (Index - State.Folders.Count);
         begin
            Editor.Initialize (State.Name, Value (State.Files.Names (Real_Idx)), Accepted);
         end;
      end if;
   end Select_Row;

   procedure Choose (State : in out Dialog_State; Index : Natural) is
   begin
      Select_Row (State, Index, Ctrl => False, Shift => False);
   end Choose;

   Empty_File_List : constant CuBit.File_Selection.File_List := (others => <>);

   procedure Show
     (State : out Dialog_State; Mode : Dialog_Mode;
      Files : CuBit.File_Selection.File_List; Location : String;
      Suggested_Name : String := "";
      Title : String := ""; Kind : String := ""; Empty : String := "";
      Selection : Selection_Mode := Single_Selection;
      Filter : File_Filter := No_Filter)
   is
      Accepted : Boolean;
      procedure Keep (Into : out String; Length : out Natural; Text : String) is
      begin
         Length := Natural'Min (Text'Length, Into'Length);
         Into := [others => ' '];
         Into (Into'First .. Into'First + Length - 1) := Text (Text'First .. Text'First + Length - 1);
      end Keep;
   begin
      State.Visible := True;
      State.Browser := Mode in Save_File | Open_Folder | Open_File_Or_Folder
        or else Filter.Ext_Len > 0;
      State.Operation := Mode;
      State.Sel_Mode := Selection;
      State.Filter := Filter;
      State.Show_All_Files := False;
      State.Filter_Open := False;
      State.Filter_Highlight := 1;
      State.Folders.Count := 0;
      State.Files.Count := Files.Count;
      for I in 1 .. Files.Count loop
         State.Files.Names (I) := Files.Names (I);
      end loop;
      State.Visible_File_Count := 0;
      State.Selected_Files := [others => False];
      State.Selected_File_Count := 0;
      State.Anchor_Visible := 0;
      State.Places.Count := 0;
      State.Active_Place := 0;
      State.Chosen_Place := 0;
      State.Can_Go_Up := False;
      State.Selected := 0;
      State.First_Row := 1;
      State.Error_Length := 0;
      State.Focus := File_List;
      State.Press := No_Press;
      State.Pressed_Place := 0;
      State.Hover_X := 0;
      State.Hover_Y := 0;
      State.Hover_Valid := False;
      State.Decision_Focus := Save_Changes;
      State.Decision_Press := No_Action;
      Keep (State.Title_Text, State.Title_Length, Title);
      Keep (State.Kind_Text, State.Kind_Length, Kind);
      Keep (State.Empty_Text, State.Empty_Length, Empty);
      State.Location_Text := [others => ' '];
      State.Location_Length := Natural'Min (Location'Length, State.Location_Text'Length);
      State.Location_Text (1 .. State.Location_Length) :=
        Location (Location'First .. Location'First + State.Location_Length - 1);
      Editor.Initialize (State.Name, Suggested_Name, Accepted);
      Rebuild_Visible_Files (State);
      if Mode = Open_File and then State.Visible_File_Count > 0 then Choose (State, 1); end if;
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
      State.Loading := False;
      State.Folders.Count := Folders.Count;
      for I in 1 .. Folders.Count loop
         State.Folders.Names (I) := Folders.Names (I);
      end loop;
      State.Files.Count := Files.Count;
      for I in 1 .. Files.Count loop
         State.Files.Names (I) := Files.Names (I);
      end loop;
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
      State.Filter_Open := False;
      Clear_File_Selection (State);
      Rebuild_Visible_Files (State);
      if State.Operation = Open_File then
         if Total_Items (State) > 0 then
            State.Selected := 1;
            if State.Visible_File_Count > 0 and then Folders.Count = 0 then
               Select_Row (State, 1);
            else
               Editor.Initialize (State.Name, "", Accepted);
            end if;
         else
            Editor.Initialize (State.Name, "", Accepted);
         end if;
      elsif State.Operation in Open_Folder | Open_File_Or_Folder then
         Editor.Initialize (State.Name, "", Accepted);
      end if;
   end Set_Directory;

   procedure Confirm_Unsaved (State : out Dialog_State; Filename : String) is
   begin
      Show (State, Unsaved_Changes, Empty_File_List, "", Filename);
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
         if State.Operation = Open_Folder then
            Action := Submit;
         elsif State.Operation = Open_File_Or_Folder then
            if State.Selected_File_Count > 0 then
               Action := Submit;
            elsif Filename (State)'Length > 0 then
               if Valid_Leaf (Filename (State)) then
                  Action := Submit;
               else
                  Set_Error (State, "Enter a valid filename (no path separators).");
               end if;
            else
               Action := Submit_Folder;
            end if;
         elsif State.Operation = Open_File and then Multi_Enabled (State)
           and then State.Selected_File_Count > 1
         then
            Action := Submit;
         elsif State.Focus = File_List and then Is_Folder_Index (State, State.Selected) then
            Action := Enter_Folder;
         elsif not Valid_Leaf (Filename (State)) then
            Set_Error (State, "Enter a filename (letters, digits, spaces, . _ -; no paths).");
         else
            Action := Submit;
         end if;
      end Request_Submit;

      procedure Advance_Focus (Back : Boolean) is
      begin
         loop
            if Back then
               State.Focus := (if State.Focus = Focus_Target'First then Focus_Target'Last
                 else Focus_Target'Pred (State.Focus));
            else
               State.Focus := (if State.Focus = Focus_Target'Last then Focus_Target'First
                 else Focus_Target'Succ (State.Focus));
            end if;
            exit when State.Focus /= Filter_Combo or else Has_Filter (State);
         end loop;
      end Advance_Focus;

      procedure Apply_Filter_Choice (Choice : Positive) is
         Want_All : constant Boolean := Choice = 2;
      begin
         State.Filter_Open := False;
         State.Filter_Highlight := (if Want_All then 2 else 1);
         if State.Show_All_Files /= Want_All then
            State.Show_All_Files := Want_All;
            Rebuild_Visible_Files (State);
         end if;
      end Apply_Filter_Choice;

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
         if State.Filter_Open then
            State.Filter_Open := False;
            return;
         end if;
         Close (State);
         Action := Cancelled;
         return;
      end if;
      if Is_Empty (G.Frame) then return; end if;
      if State.Operation = Unsaved_Changes then
         Handle_Decision (State, Event, Confirmation_Layout (Width, Height), Action);
         return;
      end if;
      --  When the filter dropdown popup is open, intercept events first.
      if State.Filter_Open and then Has_Filter (State) then
         declare
            Popup : constant Rect := Filter_Popup_Rect (State, G);
            Hit_C : constant Natural := Hit_Filter_Choice (Popup, Event.X, Event.Y);
         begin
            case Event.Kind is
               when Tab =>
                  State.Filter_Open := False;
                  Advance_Focus (Event.Shift);
                  return;
               when Up | Down =>
                  State.Filter_Highlight := (if State.Filter_Highlight = 1 then 2 else 1);
                  return;
               when Enter =>
                  Apply_Filter_Choice (State.Filter_Highlight);
                  return;
               when Pointer_Move | Pointer_Drag =>
                  if Hit_C in 1 .. 2 then
                     State.Filter_Highlight := Hit_C;
                  end if;
                  return;
               when Pointer_Down | Double_Click =>
                  if Hit_C in 1 .. 2 then
                     State.Filter_Highlight := Hit_C;
                     State.Press := Filter_Choice_Press;
                  else
                     State.Filter_Open := False;
                     State.Press := No_Press;
                  end if;
                  return;
               when Pointer_Up =>
                  if State.Press = Filter_Choice_Press and then Hit_C in 1 .. 2 then
                     Apply_Filter_Choice (Hit_C);
                  elsif State.Press = Filter_Press and then Hit_C in 1 .. 2 then
                     Apply_Filter_Choice (Hit_C);
                  end if;
                  State.Press := No_Press;
                  return;
               when others =>
                  return;
            end case;
         end;
      end if;
      State.First_Row := Natural'Min (State.First_Row, Maximum);
      case Event.Kind is
         when Tab =>
            Advance_Focus (Event.Shift);
         when Enter =>
            if State.Focus = Cancel_Button then
               Close (State);
               Action := Cancelled;
            elsif State.Focus = Filter_Combo and then Has_Filter (State) then
               State.Filter_Open := True;
               State.Filter_Highlight := (if State.Show_All_Files then 2 else 1);
            elsif State.Operation = Open_File_Or_Folder then
               if State.Focus = File_List and then Is_Folder_Index (State, State.Selected) then
                  Action := Enter_Folder;
               else
                  Request_Submit;
               end if;
            elsif State.Operation = Open_Folder then
               if State.Focus = File_List and then Is_Folder_Index (State, State.Selected) then
                  Action := Enter_Folder;
               else
                  Action := Submit;
               end if;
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
               if Changed then
                  State.Error_Length := 0;
                  if State.Operation in Open_File | Open_File_Or_Folder then
                     Clear_File_Selection (State);
                  end if;
               end if;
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
                        if Changed then
                           State.Error_Length := 0;
                           if State.Operation in Open_File | Open_File_Or_Folder then
                              Clear_File_Selection (State);
                           end if;
                        end if;
                     end if;
                  when Delete =>
                     Editor.Delete_Forward (State.Name, Changed);
                     if Changed then
                        State.Error_Length := 0;
                        if State.Operation in Open_File | Open_File_Or_Folder then
                           Clear_File_Selection (State);
                        end if;
                     end if;
                  when Left => Editor.Move (State.Name,
                    (if Event.Control then Editor.Move_Word_Left else Editor.Move_Left), Event.Shift);
                  when Right => Editor.Move (State.Name,
                    (if Event.Control then Editor.Move_Word_Right else Editor.Move_Right), Event.Shift);
                  when Home => Editor.Move (State.Name, Editor.Move_Start, Event.Shift);
                  when End_Key => Editor.Move (State.Name, Editor.Move_End, Event.Shift);
                  when Select_All => Editor.Select_All (State.Name);
                  when others => null;
               end case;
            elsif State.Focus = Filter_Combo and then Has_Filter (State)
              and then Event.Kind = Text_Input and then Event.Character_Value = ' '
            then
               State.Filter_Open := True;
               State.Filter_Highlight := (if State.Show_All_Files then 2 else 1);
            end if;
         when Up | Down | Page_Up | Page_Down =>
            if State.Focus = Filter_Combo and then Has_Filter (State)
              and then Event.Kind in Up | Down
            then
               Apply_Filter_Choice ((if State.Show_All_Files then 1 else 2));
               return;
            end if;
            State.Focus := File_List;
            if Event.Kind in Page_Up | Page_Down then Step := G.Capacity; end if;
            if Total > 0 then
               if Event.Kind in Up | Page_Up then
                  Select_Row (State, Natural'Max (1, State.Selected - Natural'Min (State.Selected, Step)),
                              Ctrl => False, Shift => Event.Shift);
               else
                  Select_Row (State, Natural'Min (Total, State.Selected + Step),
                              Ctrl => False, Shift => Event.Shift);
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
               elsif Has_Filter (State) and then not Is_Empty (G.Filter)
                 and then Point_In_Rect (Event.X, Event.Y, G.Filter)
               then
                  State.Focus := Filter_Combo;
                  State.Filter_Open := True;
                  State.Filter_Highlight := (if State.Show_All_Files then 2 else 1);
                  State.Press := Filter_Press;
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
                        if Event.Kind = Double_Click then
                           Select_Row (State, Index, Ctrl => False, Shift => False);
                           if Is_Folder_Index (State, Index) then
                              Action := Enter_Folder;
                           else
                              Request_Submit;
                           end if;
                        else
                           Select_Row (State, Index, Ctrl => Event.Control, Shift => Event.Shift);
                        end if;
                     end if;
                  end;
               end if;
            elsif Event.Kind = Pointer_Drag and then State.Press = Name_Press then
               Place_Name_Cursor (True);
            elsif Event.Kind = Pointer_Up then
               if State.Press = Accept_Press and then Point_In_Rect (Event.X, Event.Y, G.Confirm) then
                  if State.Operation = Open_Folder then
                     Action := Submit;
                  elsif State.Operation = Open_File_Or_Folder then
                     Request_Submit;
                  elsif Is_Folder_Index (State, State.Selected) and then Filename (State)'Length = 0 then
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

   function File_Type_Label (State : Dialog_State; Name : String) return String is
   begin
      if State.Kind_Length > 0 then
         return State.Kind_Text (1 .. State.Kind_Length);
      elsif not State.Browser then
         return "CCL source";
      elsif Ends_With (Name, ".mp3") then
         return "MP3";
      elsif Ends_With (Name, ".flac") then
         return "FLAC";
      elsif Ends_With (Name, ".wav") then
         return "WAV";
      elsif Ends_With (Name, ".ogg") then
         return "Ogg";
      elsif Ends_With (Name, ".m3u") or else Ends_With (Name, ".pls") then
         return "Playlist";
      elsif Ends_With (Name, ".jpg") or else Ends_With (Name, ".jpeg") then
         return "JPEG";
      elsif Ends_With (Name, ".png") then
         return "PNG";
      elsif Ends_With (Name, ".pdf") then
         return "PDF";
      elsif Ends_With (Name, ".zip") or else Ends_With (Name, ".tar") or else Ends_With (Name, ".gz") then
         return "Archive";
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
         Hint : Keys.Chord; Shade : KC.Tone;
         Enabled : Boolean := True; Show_Hint : Boolean := True)
      is
         Style : constant Button_Style :=
           (if not Enabled then Button_Disabled
            elsif Pressed then Button_Pressed
            elsif Hot then Button_Hot
            else Button_Normal);
         Text_Color : constant Color := (if Enabled then Colors.text else Colors.muted);
      begin
         if State.Browser then
            Draw_Button (C, Box, Colors, Style, "");
            declare
               Text_W : constant Natural := UI_Text_Width (Label);
               Cap_W  : constant Natural := (if Show_Hint then KC.Width (Hint) else 0);
               All_W  : constant Natural :=
                 (if Show_Hint then Text_W + Widgets.HINT_GAP + Cap_W else Text_W);
               X  : constant Natural := Box.x + (if Box.w > All_W then (Box.w - All_W) / 2 else 4);
               TY : constant Natural := Box.y + (if Box.h > UI_Text_Height then (Box.h - UI_Text_Height) / 2 else 0);
               KY : constant Natural := Box.y + (if Box.h > KC.Height then (Box.h - KC.Height) / 2 else 0);
               Clip : constant Canvas := With_Clip (C, Box);
            begin
               Draw_UI_Text_Transparent (Clip, X, TY, Label, Text_Color);
               if Show_Hint then
                  KC.Draw (Clip, X + Text_W + Widgets.HINT_GAP, KY, Hint, Colors, Shade);
               end if;
            end;
         else
            Draw_Button (C, Box, Colors, Style, Label);
         end if;
         if Enabled and then Focused and then Box.w > 6 and then Box.h > 6 then
            Stroke_Rect (C, (Box.x + 3, Box.y + 3, Box.w - 6, Box.h - 6), Colors.accent, Colors.accent);
         end if;
      end Draw_Action_Button;
   begin
      if not State.Visible or else Is_Empty (G.Frame) then return; end if;
      if State.Full_Window and then State.Browser then
         Fill_Rect (C, G.Frame, Colors.face);
      else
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
                      when Open_Folder => "Select Folder",
                      when Open_File_Or_Folder => "Open File or Folder",
                      when Save_File => "Save File",
                      when Save_New_File => "Save CCL source as a new file",
                      when Unsaved_Changes => "Unsaved changes")),
            Colors.selectionText);
      end if;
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
            Is_Dir : constant Boolean := Is_Folder_Index (State, Idx);
            Real_File : constant Natural :=
              (if Is_Dir then 0 else State.Visible_Files (Idx - State.Folders.Count));
            Sel : constant Boolean :=
              (if State.Operation in Open_File | Open_File_Or_Folder and then not Is_Dir
               then State.Selected_Files (Real_File)
               else State.Selected = Idx);
            Hot : constant Boolean :=
              not State.Filter_Open and then State.Hover_Valid
              and then Point_In_Rect (State.Hover_X, State.Hover_Y, Row_R);
            Item_Name : constant String :=
              (if Is_Dir then Value (State.Folders.Names (Idx))
               else Value (State.Files.Names (Real_File)));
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
           (if State.Loading then "Loading folder..."
            elsif Has_Filter (State) and then not State.Show_All_Files and then State.Files.Count > 0
            then "No matching files here (switch filter to All files to view all)."
            elsif State.Empty_Length > 0 then State.Empty_Text (1 .. State.Empty_Length)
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
         placeholder =>
           (if Multi_Enabled (State) and then State.Selected_File_Count > 1
            then Trim_Nat (State.Selected_File_Count) & " files selected"
            elsif State.Browser then "Enter filename"
            else ""));
      --  Optional extension filter combo box (identical Alloy styling to CuBit.UI.Combo_Boxes).
      if Has_Filter (State) and then not Is_Empty (G.Filter) then
         declare
            R : constant Rect := G.Filter;
            FC : constant Canvas := With_Clip (C, R);
            Arrow_Inset : constant Natural := Natural'Min (4, R.w / 2);
            Arrow_W : constant Natural := Natural'Min
              (16, Natural'Min (R.w - 2 * Arrow_Inset, R.h - Natural'Min (4, R.h)));
            Caption_W : constant Natural := (if R.w > Arrow_W + 16 then R.w - Arrow_W - 16 else 0);
            Arrow : constant Rect :=
              (R.x + R.w - Arrow_Inset - Arrow_W, R.y + (R.h - Arrow_W) / 2, Arrow_W, Arrow_W);
            Hot : constant Boolean :=
              State.Hover_Valid and then Point_In_Rect (State.Hover_X, State.Hover_Y, R);
            TY : constant Natural :=
              R.y + (if R.h > UI_Text_Height then (R.h - UI_Text_Height) / 2 else 0)
              + (if R.h >= UI_Text_Height + 8 then 2 else 0);
         begin
            Draw_Text_Field (FC, R, Colors, "", False, State.Focus = Filter_Combo or else Hot);
            Draw_UI_Text_Fitted
              (FC, (R.x + Natural'Min (8, R.w), R.y + Natural'Min (2, R.h),
                    Caption_W, R.h - Natural'Min (4, R.h)),
               R.x + 8, TY, Active_Filter_Label (State), Colors.text, Colors.field);
            Draw_Arrow_Button
              (FC, Arrow, Colors,
               (if State.Filter_Open then Button_Pressed
                elsif Hot then Button_Hot
                else Button_Normal),
               Arrow_Down);
         end;
      end if;
      declare
         Hint_R : constant Rect := (G.Frame.x + Inset, G.Frame.y + G.Frame.h - Hint_Up, G.Frame.w - 2 * Inset, Line_Row);
      begin
         if State.Error_Length > 0 then
            Draw_UI_Text_Transparent
              (With_Clip (C, Hint_R), Hint_R.x,
               Hint_R.y + (if Hint_R.h > UI_Text_Height then (Hint_R.h - UI_Text_Height) / 2 else 0),
               Fit_UI_Text (State.Error_Text (1 .. State.Error_Length), Hint_R.w), Colors.danger);
         elsif State.Operation = Open_File_Or_Folder then
            Widgets.Label (C, Hint_R, Colors,
              (if Multi_Enabled (State)
               then "Click or Ctrl/Shift-click files, or double-click a folder to enter."
               else "Click a file or folder to open, or double-click a folder to enter."));
         elsif State.Operation = Open_File and then Multi_Enabled (State) then
            Widgets.Label (C, Hint_R, Colors, "Click or Ctrl/Shift-click files to open.");
         elsif not State.Browser then
            Widgets.Label (C, Hint_R, Colors,
              (if State.Operation = Save_New_File
               then "New .ccl file only; existing files will not be overwritten."
               else "Authorized workspace only. Enter opens; Escape cancels."));
         end if;
      end;
      Draw_Action_Button
        (G.Confirm, Confirm_Label (State),
         Pressed => State.Press = Accept_Press,
         Hot => not State.Filter_Open and then State.Hover_Valid
           and then Point_In_Rect (State.Hover_X, State.Hover_Y, G.Confirm),
         Focused => State.Focus = Accept_Button,
         Hint => Enter_Chord, Shade => KC.Accent);
      Draw_Action_Button
        (G.Cancel, "Cancel",
         Pressed => State.Press = Cancel_Press,
         Hot => not State.Filter_Open and then State.Hover_Valid
           and then Point_In_Rect (State.Hover_X, State.Hover_Y, G.Cancel),
         Focused => State.Focus = Cancel_Button,
         Hint => Esc_Chord, Shade => KC.Neutral);
      --  Open filter dropdown popup drawn last so it floats cleanly above the file table.
      if Has_Filter (State) and then State.Filter_Open then
         declare
            Popup : constant Rect := Filter_Popup_Rect (State, G);
            PC    : constant Canvas := With_Clip (C, Popup);
            Item_W : constant Natural := (if Popup.w > 4 then Popup.w - 4 else 1);
         begin
            if not Is_Empty (Popup) then
               Draw_Table_Viewport (PC, Popup, Colors);
               for Choice in 1 .. 2 loop
                  declare
                     Row_R : constant Rect :=
                       (Popup.x + 2, Popup.y + 2 + (Choice - 1) * Field_Height,
                        Item_W, Field_Height);
                     Hi : constant Boolean := Choice = State.Filter_Highlight;
                     FG : constant Color := (if Hi then Colors.selectionText else Colors.text);
                     Text_Room : constant Natural := (if Row_R.w > 16 then Row_R.w - 16 else 0);
                     TY : constant Natural :=
                       Row_R.y + (if Row_R.h > UI_Text_Height then (Row_R.h - UI_Text_Height) / 2 else 0);
                     Lbl : constant String := Filter_Choice_Label (State, Choice);
                  begin
                     if Hi then
                        Draw_Machined_Box
                          (With_Clip (PC, Row_R), Row_R,
                           Scale_Color (Colors.selection, 114, 100),
                           Scale_Color (Colors.selection, 88, 100),
                           Scale_Color (Colors.selection, 68, 100),
                           Scale_Color (Colors.selection, 68, 100),
                           innerTop => Blend (Colors.highlight, Colors.selection, 55),
                           hasInnerTop => True,
                           radius => 2);
                        Draw_Emphasis_Text_Transparent
                          (With_Clip (PC, Row_R), Row_R.x + 8, TY,
                           Fit_UI_Text (Lbl, Text_Room), FG);
                     else
                        Fill_Rect (With_Clip (PC, Row_R), Row_R, Colors.field);
                        Draw_UI_Text_Transparent
                          (With_Clip (PC, Row_R), Row_R.x + 8, TY,
                           Fit_UI_Text (Lbl, Text_Room), FG);
                     end if;
                  end;
               end loop;
            end if;
         end;
      end if;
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
