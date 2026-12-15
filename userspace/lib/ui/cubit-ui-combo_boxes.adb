package body CuBit.UI.Combo_Boxes is
   use type Controls.Pointer_Action;
   Default_Visible_Rows : constant Positive := 8;
   Scrollbar_Width : constant Positive := 14;
   function Choice_ID (Base : ID_Base; Index : Positive)
      return Controls.Control_ID is (Base + Index);
   function Shield_ID (Base : ID_Base)
      return Controls.Control_ID is (Base + Max_Choices + 1);
   function Scrollbar_ID (Base : ID_Base)
      return Controls.Control_ID is (Base + Max_Choices + 2);
   function Is_Combo_Control (Base : ID_Base; Target : Controls.Control_ID)
      return Boolean is (Target >= Base and then Target <= Base + Max_Choices + 2);
   function Selection (State : Combo_State) return Natural is (State.Selected);
   function Is_Open (State : Combo_State) return Boolean is (State.Opened);
   function Value (S : Text) return String is (if S = null then "" else S.all);
   function Selectable (D : Model; I : Natural) return Boolean is
     (I in 1 .. D.Count and then D.Choices (I).Enabled);
   function Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   procedure Ensure_Visible
     (State : in out Combo_State; D : Model; Visible : Positive := Default_Visible_Rows) is
      Max_Top : constant Natural := (if D.Count > Visible then D.Count - Visible else 0);
   begin
      if State.Scroll_Top > Max_Top then
         State.Scroll_Top := Max_Top;
      end if;
      if State.Highlighted in 1 .. D.Count then
         if State.Highlighted <= State.Scroll_Top then
            State.Scroll_Top := State.Highlighted - 1;
         elsif State.Highlighted > State.Scroll_Top + Visible then
            State.Scroll_Top := Natural'Min (Max_Top, State.Highlighted - Visible);
         end if;
      end if;
   end Ensure_Visible;
   function Next_Item (D : Model; From : Natural; Forward : Boolean;
                       Letter : Character := ' ') return Natural is
      I : Natural := (if From <= D.Count then From else 0);
   begin
      for Step in 1 .. D.Count loop
         I := (if Forward then (if I >= D.Count then 1 else I + 1)
               else (if I <= 1 then D.Count else I - 1));
         if Selectable (D, I) and then
           (Letter = ' ' or else
            (D.Choices (I).Caption /= null and then
             D.Choices (I).Caption.all'Length > 0 and then
             Lower (D.Choices (I).Caption (D.Choices (I).Caption.all'First)) = Lower (Letter)))
         then return I; end if;
      end loop;
      return 0;
   end Next_Item;
   procedure Dismiss (State : in out Combo_State) is
   begin State.Opened := False; State.Dragging := False; end Dismiss;
   procedure Set_Selection (State : in out Combo_State; Definition : Model;
                            Index : Natural) is
   begin
      State.Selected := (if Selectable (Definition, Index) then Index else 0);
      State.Highlighted := State.Selected;
      State.Scroll_Top := 0;
      Ensure_Visible (State, Definition);
      Dismiss (State);
   end Set_Selection;
   procedure Sync_Selection (State : in out Combo_State; Definition : Model;
                             Index : Natural) is
   begin
      State.Selected := (if Selectable (Definition, Index) then Index else 0);
      if not State.Opened then
         State.Highlighted := State.Selected;
         State.Scroll_Top := 0;
         Ensure_Visible (State, Definition);
      else
         if not Selectable (Definition, State.Highlighted) then
            State.Highlighted :=
              (if State.Selected /= 0 then State.Selected else Next_Item (Definition, 0, True));
         end if;
         if State.Highlighted = 0 then
            Dismiss (State);
         else
            Ensure_Visible (State, Definition);
         end if;
      end if;
   end Sync_Selection;
   procedure Open_List (State : in out Combo_State; D : Model) is
   begin
      State.Highlighted := (if Selectable (D, State.Selected) then State.Selected
                            else Next_Item (D, 0, True));
      State.Opened := State.Highlighted /= 0;
      State.Scroll_Top := 0;
      Ensure_Visible (State, D);
   end Open_List;
   procedure Handle_Key
     (State : in out Combo_State; Definition : Model; Event : Key;
      Changed, Handled : out Boolean; Letter : Character := ' ';
      Enabled : Boolean := True) is
      Before : constant Natural := State.Selected;
      Candidate : Natural := (if State.Opened then State.Highlighted else State.Selected);
   begin
      Changed := False; Handled := False;
      if not Enabled or else Next_Item (Definition, 0, True) = 0 then
         Dismiss (State); return;
      end if;
      case Event is
         when Tab_Key => Dismiss (State); return;
         when Cancel => Handled := State.Opened; Dismiss (State); return;
         when Toggle =>
            if State.Opened then Dismiss (State); else Open_List (State, Definition); end if;
         when Commit =>
            if State.Opened then
               if Selectable (Definition, State.Highlighted) then
                  State.Selected := State.Highlighted;
               end if;
               Dismiss (State);
            else Open_List (State, Definition); end if;
         when Up | Down | Home | End_Key | Type_Character =>
            if Event = Type_Character and Letter = ' ' then return; end if;
            Candidate := Next_Item (Definition,
              (if Event in Home | End_Key then 0 else Candidate),
              Event not in Up | End_Key,
              (if Event = Type_Character then Letter else ' '));
            if Candidate = 0 then return; end if;
            if State.Opened then
               State.Highlighted := Candidate;
               Ensure_Visible (State, Definition);
            else
               State.Selected := Candidate;
            end if;
      end case;
      Handled := True; Changed := State.Selected /= Before;
   end Handle_Key;
   procedure Handle_Wheel
     (State : in out Combo_State; Definition : Model; Wheel_Delta : Integer;
      Handled : out Boolean; Enabled : Boolean := True) is
      Max_Top : constant Natural :=
        (if Definition.Count > Default_Visible_Rows then Definition.Count - Default_Visible_Rows else 0);
      Step : constant Positive := (if Max_Top > 0 then Positive'Min (2, Max_Top) else 1);
      Changed : Boolean;
   begin
      Handled := Enabled and State.Opened and Wheel_Delta /= 0;
      if not Handled then return; end if;
      if Max_Top > 0 then
         if Wheel_Delta > 0 then
            State.Scroll_Top := (if State.Scroll_Top > Step then State.Scroll_Top - Step else 0);
         else
            State.Scroll_Top := Natural'Min (Max_Top, State.Scroll_Top + Step);
         end if;
         if State.Highlighted <= State.Scroll_Top then
            State.Highlighted := State.Scroll_Top + 1;
         elsif State.Highlighted > State.Scroll_Top + Default_Visible_Rows then
            State.Highlighted := Natural'Min (Definition.Count, State.Scroll_Top + Default_Visible_Rows);
         end if;
      else
         -- Short list without scrollbar: one bounded move per wheel event.
         Handle_Key (State, Definition, (if Wheel_Delta > 0 then Up else Down), Changed, Handled);
      end if;
   end Handle_Wheel;
   procedure Handle_Pointer
     (State : in out Combo_State; Definition : Model;
      Map : in out Controls.Control_Map; Base : ID_Base;
      Target : Controls.Control_ID; Action : Controls.Pointer_Action;
      Changed, Handled : out Boolean; Enabled : Boolean := True) is
      Was_Open : constant Boolean := State.Opened;
      Was_Drag : constant Boolean := State.Dragging;
      Before : constant Natural := State.Selected;
      SB_ID : constant Controls.Control_ID := Scrollbar_ID (Base);
      SB_Value : Natural := 0;
      SB_Available : Boolean := False;
      SB_Moved : Boolean := False;
      SB_Active : Boolean := False;
      I : Natural;
      Ignored : Boolean;
   begin
      Changed := False; Handled := Was_Open;
      if Action = Controls.Pointer_Release then State.Dragging := False; end if;
      if not Enabled or else not Controls.Is_Valid (Map) or else
        Action = Controls.Pointer_Cancel
      then Dismiss (State); return; end if;
      if Action = Controls.Pointer_Move then State.Hot := Target = Base; end if;
      if Was_Open then
         SB_Active := Controls.Is_Active (Map, SB_ID);
         Controls.Take_Value (Map, SB_ID, SB_Value, SB_Available);
         if SB_Available then
            declare
               Next_Top : constant Natural := Natural'Min (SB_Value, Definition.Count);
            begin
               if Next_Top /= State.Scroll_Top then
                  State.Scroll_Top := Next_Top;
                  SB_Moved := True;
                  Handled := True;
               end if;
            end;
         end if;
         if Target = SB_ID or else SB_Active or else SB_Moved then
            Handled := True;
            return;
         end if;
      end if;
      if Target = Base then
         Handled := True; Ignored := Controls.Take_Activated (Map, Target);
         if Action = Controls.Pointer_Press then
            if Was_Open then Dismiss (State);
            else Open_List (State, Definition); State.Dragging := State.Opened; end if;
         end if;
      elsif State.Opened and Target > Base and Target <= Base + Definition.Count then
         I := Target - Base;
         if Selectable (Definition, I) then
            if Action = Controls.Pointer_Move then
               State.Highlighted := I;
            elsif Action = Controls.Pointer_Press then
               State.Highlighted := I;
               State.Dragging := True;
            elsif Action = Controls.Pointer_Release and then
              (Controls.Take_Activated (Map, Target) or Was_Drag)
            then State.Selected := I; Dismiss (State);
            end if;
         end if;
      elsif Was_Open and then Action = Controls.Pointer_Press and then
        Target /= Shield_ID (Base)
      then Dismiss (State);
      end if;
      Changed := State.Selected /= Before;
   end Handle_Pointer;
   function Widest_Caption (D : Model) return Natural is
      Best : Natural := 0;
   begin
      for I in 1 .. D.Count loop
         if D.Choices (I).Caption /= null then
            Best := Natural'Max (Best, UI_Text_Width (D.Choices (I).Caption.all));
         end if;
      end loop;
      return Best;
   end Widest_Caption;

   function Preferred_Width
     (Definition : Model; Min_Width : Natural := 0) return Natural
   is
      --  8px left text inset + caption + 8px right gap + 16px arrow + 4px inset.
      Needed : constant Natural := Widest_Caption (Definition) + 36;
   begin
      return Natural'Max (Min_Width, Needed);
   end Preferred_Width;

   -- The open list under (or, without room below, over) the field R:
   -- Rows of the choices from First, inside Popup. Auto-widens to fit the
   -- widest choice beyond R.w, clamping to Canvas_Width and right-aligning /
   -- flipping left when near the right window edge (UI-065.5).
   procedure Layout_Popup
     (State : Combo_State; Definition : Model; R : Rect;
      Canvas_Height : Natural; Canvas_Width : Natural;
      Row_Height, Visible_Rows : Positive; Popup : out Rect; First, Rows : out Natural) is
      Below : constant Natural := (if Canvas_Height > R.y + R.h then Canvas_Height - (R.y + R.h) else 0);
      H : Natural := Natural'Min (Definition.Count, Natural'Min (Max_Choices, Visible_Rows));
      Above : constant Boolean := Below / Row_Height < H and then R.y > Below;
      Room : constant Natural := (if Above then R.y else Below);
      Max_Top : Natural;
      Scrolls : Boolean;
      Desired_W : Natural;
      Popup_W : Natural;
      Popup_X : Natural := R.x;
   begin
      Popup := (others => 0); First := 1;
      Rows := Natural'Min (H, (if Room > 4 then (Room - 4) / Row_Height else 0));
      if Rows = 0 then return; end if;
      H := Rows * Row_Height + 4;
      Max_Top := (if Definition.Count > Rows then Definition.Count - Rows else 0);
      First := Natural'Min (State.Scroll_Top, Max_Top) + 1;
      Scrolls := Definition.Count > Rows;
      --  2px frame each side + 8px text padding each side + optional scrollbar.
      Desired_W := Widest_Caption (Definition) + 20 + (if Scrolls then Scrollbar_Width else 0);
      Popup_W := Natural'Max (R.w, Desired_W);
      if Canvas_Width > 0 then
         Popup_W := Natural'Min (Popup_W, Canvas_Width);
         if Popup_X + Popup_W > Canvas_Width then
            if R.x + R.w >= Popup_W and then R.x + R.w <= Canvas_Width then
               Popup_X := R.x + R.w - Popup_W;
            elsif Canvas_Width >= Popup_W then
               Popup_X := Canvas_Width - Popup_W;
            else
               Popup_X := 0;
            end if;
         end if;
      end if;
      Popup := (Popup_X, (if Above then R.y - H else R.y + R.h), Popup_W, H);
   end Layout_Popup;

   function Popup_Bounds
     (State : Combo_State; Definition : Model; Bounds : Rect; Canvas_Height : Natural;
      Row_Height : Positive := Default_Height; Visible_Rows : Positive := 8;
      Canvas_Width : Natural := 0) return Rect is
      Popup : Rect;
      First, Rows : Natural;
   begin
      if not State.Opened or else Is_Empty (Bounds) or else Next_Item (Definition, 0, True) = 0 then
         return (others => 0);
      end if;
      Layout_Popup
        (State, Definition, Bounds, Canvas_Height, Canvas_Width,
         Row_Height, Visible_Rows, Popup, First, Rows);
      return Popup;
   end Popup_Bounds;

   procedure Draw
     (C : Canvas; Map : in out Controls.Control_Map; State : Combo_State;
      Definition : Model; Base : ID_Base; Bounds : Rect; Colors : Theme;
      Focused : Boolean := False; Enabled : Boolean := True;
      Row_Height : Positive := Default_Height; Visible_Rows : Positive := 8;
      Tips : access Tooltips.Tip_Table := null) is
      -- Damage clipping must not move the field or change popup placement.
      Layout_Canvas : constant Canvas := (C with delta clipEnabled => False);
      R : constant Rect := Clamp_Rect (Layout_Canvas, Bounds);
      PC : constant Canvas := With_Clip (C, R);
      --  Match a 16px scrollbar arrow and the tree frame's 4px content inset.
      Arrow_Inset : constant Natural := Natural'Min (4, R.w / 2);
      Arrow_W : constant Natural := Natural'Min
        (16, Natural'Min (R.w - 2 * Arrow_Inset, R.h - Natural'Min (4, R.h)));
      Caption_W : constant Natural := (if R.w > Arrow_W + 16 then R.w - Arrow_W - 16 else 0);
      Arrow : constant Rect :=
        (R.x + R.w - Arrow_Inset - Arrow_W, R.y + (R.h - Arrow_W) / 2,
         Arrow_W, Arrow_W);
      Usable : constant Boolean := Enabled and Next_Item (Definition, 0, True) /= 0;
      Ink : constant Color := (if Usable then Colors.text else Colors.muted);
      TY : constant Natural := R.y + (if R.h > UI_Text_Height then (R.h - UI_Text_Height) / 2 else 0)
        + (if R.h >= UI_Text_Height + 8 then 2 else 0);
      Rows, First : Natural;
      Popup, Row, SB_Rect : Rect;
      RC : Canvas;
      BG, FG : Color;
      Scrolls : Boolean;
      Item_W : Natural;
      SB_ID : constant Controls.Control_ID := Scrollbar_ID (Base);
      Scroll_Pos : Natural;
   begin
      if Is_Empty (R) then return; end if;
      Draw_Text_Field (PC, R, Colors, "", False, Usable and (Focused or State.Hot));
      if Selectable (Definition, State.Selected) then
         declare
            Selected_Text : constant String := Value (Definition.Choices (State.Selected).Caption);
         begin
            Draw_UI_Text_Fitted (PC, (R.x + Natural'Min (8, R.w), R.y + Natural'Min (2, R.h),
              Caption_W, R.h - Natural'Min (4, R.h)), R.x + 8, TY,
              Selected_Text, Ink, Colors.field);
            if Tips /= null and then UI_Text_Width (Selected_Text) > Caption_W then
               Tooltips.Set_Region (Tips.all, R, Selected_Text);
            end if;
         end;
      end if;
      Draw_Arrow_Button (PC, Arrow, Colors,
        (if not Usable then Button_Disabled elsif State.Opened then Button_Pressed
         elsif State.Hot then Button_Hot else Button_Normal), Arrow_Down);
      if not Usable then return; end if;
      Controls.Add_Button (Map, Base, Input_Rect (PC, R), (0, 0, C.width, C.height));
      if not State.Opened then return; end if;
      Layout_Popup (State, Definition, R, C.height, C.width, Row_Height, Visible_Rows, Popup, First, Rows);
      if Rows = 0 then return; end if;
      RC := With_Clip (C, Popup);
      Draw_Table_Viewport (RC, Popup, Colors);
      Controls.Add_Button (Map, Shield_ID (Base), Input_Rect (RC, Popup),
        (0, 0, C.width, C.height));
      Scrolls := Definition.Count > Rows and then Popup.w > Scrollbar_Width + 12;
      Item_W :=
        (if Scrolls then Popup.w - 4 - Scrollbar_Width
         else Popup.w - Natural'Min (4, Popup.w));
      for I in First .. First + Rows - 1 loop
         Row := (Popup.x + Natural'Min (2, Popup.w), Popup.y + 2 + (I - First) * Row_Height,
                 Item_W, Row_Height);
         BG := (if I = State.Highlighted then Colors.selection else Colors.field);
         FG := (if not Definition.Choices (I).Enabled then Colors.muted
                elsif I = State.Highlighted then Colors.selectionText else Colors.text);
         if I = State.Highlighted then
            Draw_Machined_Box
              (With_Clip (RC, Row), Row,
               Scale_Color (Colors.selection, 114, 100),
               Scale_Color (Colors.selection, 88, 100),
               Scale_Color (Colors.selection, 68, 100),
               Scale_Color (Colors.selection, 68, 100),
               innerTop => Blend (Colors.highlight, Colors.selection, 55),
               hasInnerTop => True,
               radius => 2);
         else
            Fill_Rect (With_Clip (RC, Row), Row, BG);
         end if;
         declare
            Item_Text : constant String := Value (Definition.Choices (I).Caption);
            Text_Room : constant Natural := Row.w - Natural'Min (16, Row.w);
            Text_Clip : constant Canvas :=
              With_Clip (RC, (Row.x + Natural'Min (8, Row.w), Row.y + 2,
                              Text_Room, Row.h - Natural'Min (4, Row.h)));
            Text_Y : constant Natural :=
              Row.y + (if Row.h > UI_Text_Height then (Row.h - UI_Text_Height) / 2 else 0);
         begin
            if I = State.Highlighted then
               Draw_Emphasis_Text_Transparent (Text_Clip, Row.x + 8, Text_Y, Fit_UI_Text (Item_Text, Text_Room), FG);
            else
               Draw_UI_Text_Transparent (Text_Clip, Row.x + 8, Text_Y, Fit_UI_Text (Item_Text, Text_Room), FG);
            end if;
            if Tips /= null and then UI_Text_Width (Item_Text) > Text_Room then
               Tooltips.Set_Region (Tips.all, Row, Item_Text);
            end if;
         end;
         if Definition.Choices (I).Enabled then
            Controls.Add_Button (Map, Choice_ID (Base, I), Input_Rect (RC, Row),
              (0, 0, C.width, C.height));
         end if;
      end loop;
      if Scrolls then
         Scroll_Pos := First - 1;
         SB_Rect := (Popup.x + Popup.w - 2 - Scrollbar_Width, Popup.y + 2,
                     Scrollbar_Width, Rows * Row_Height);
         Controls.Add_Vertical_Scrollbar
           (Map, SB_ID, Input_Rect (RC, SB_Rect), (0, 0, C.width, C.height),
            Scroll_Pos, 0, Definition.Count - 1, Rows);
         Draw_Vertical_Scrollbar
           (RC, SB_Rect, Colors, 0, Definition.Count - 1, Scroll_Pos,
            hot => False, active => Controls.Is_Active (Map, SB_ID),
            pageSize => Rows, pressedPart => Controls.Active_Scrollbar_Part (Map, SB_ID));
      end if;
   end Draw;
end CuBit.UI.Combo_Boxes;
