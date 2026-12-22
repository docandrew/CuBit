------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Machined Alloy HIG-compliant Calendar_View implementation built on
--  CuBit.UI.Boxes + Boxes.Render, cached CuBit Isometric CVIF icons,
--  CuBit.UI.Calendar_Grids, live weather.app CVIF icons/temps, clickable
--  notes.app To-Do checkboxes, contextual help bubbles, and auto-sized modals.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI_Metrics;

package body Calendar_View is
   package A11y    renames CuBit.UI.Accessibility;
   package BR      renames CuBit.UI.Boxes.Render;
   package Codec   renames CuBit.CVIF.Codec;
   package Icons   renames CuBit.UI.Icons;
   package Keys    renames CuBit.Keys;
   package Metrics renames CuBit.UI_Metrics;
   package SL      renames CuBit.UI.Status_Lines;
   use type Codec.Decode_Status, Keys.Key, Controls.Pointer_Action, Dialogs.Answer,
            State.Widget_ID, CG.Calendar_Date, M.View_Mode, M.Event_Category,
            M.Recurrence_Kind;

   --  Disjoint Control_IDs and Boxes Widget_Ids.
   ID_BTN_PREV         : constant Controls.Control_ID := 10;
   ID_BTN_NEXT         : constant Controls.Control_ID := 11;
   ID_BTN_TODAY        : constant Controls.Control_ID := 12;
   ID_BTN_NEW          : constant Controls.Control_ID := 13;
   ID_HELP_CAL         : constant Controls.Control_ID := 14;
   ID_HELP_NOTES       : constant Controls.Control_ID := 15;
   ID_SEG_VIEW         : constant Controls.Control_ID := 20; -- 20 .. 22
   ID_SPLIT_MAIN       : constant Controls.Control_ID := 30;
   ID_GRID_SURF        : constant Controls.Control_ID := 31;
   ID_WEEK_SURF        : constant Controls.Control_ID := 32;
   ID_AGENDA_SURF      : constant Controls.Control_ID := 33;
   ID_SCHED_SURF       : constant Controls.Control_ID := 34;
   ID_INSPECTOR_SCROLL : constant Controls.Control_ID := 35;

   ID_HOLIDAY_SLOT     : constant B.Widget_Id := 36;
   ID_MAIN_CANVAS      : constant B.Widget_Id := 37;
   ID_WEATHER_ICON     : constant B.Widget_Id := 38;
   ID_STATUS_BAR       : constant B.Widget_Id := 39;

   ID_BTN_SIDE_ADD     : constant Controls.Control_ID := 40;
   ID_BTN_SIDE_DEL     : constant Controls.Control_ID := 41;
   ID_BTN_SIDE_EXP     : constant Controls.Control_ID := 42;
   ID_TODO_CHK_BASE    : constant Controls.Control_ID := 50; -- 50 .. 65

   ID_MODAL_TITLE      : constant Controls.Control_ID := 80;
   ID_MODAL_TIME       : constant Controls.Control_ID := 81;
   ID_MODAL_CAT_SEG    : constant Controls.Control_ID := 82; -- 82 .. 85
   ID_MODAL_OK         : constant Controls.Control_ID := 88;
   ID_MODAL_CANCEL     : constant Controls.Control_ID := 89;

   ID_COL_BASE         : constant Tables.Column_ID_Base := 100;
   ID_HOLIDAY_COMBO    : constant Combo.ID_Base := 200; -- 200 .. 266
   ID_MENU_BASE        : constant Menus.ID_Base := 500; -- 500 .. 572

   --  Cached CuBit Isometric CVIF icon slots for Boxes.Render.
   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Hero_Base    : constant Natural := 10;
   Slot_Empty_Base   : constant Natural := 20;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   function Empty_Slot (Kind : Empty_Icon_Kind) return Natural is
     (Slot_Empty_Base + Empty_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot < Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last) + 1
      then
         declare
            K : constant Toolbar_Icon_Kind := Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (K)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot < Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last) + 1
      then
         declare
            K : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (K)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Empty_Base
        and then Slot < Slot_Empty_Base + Empty_Icon_Kind'Pos (Empty_Icon_Kind'Last) + 1
      then
         declare
            K : constant Empty_Icon_Kind := Empty_Icon_Kind'Val (Slot - Slot_Empty_Base);
         begin
            return Current_View.Empty_Icons (K)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   MENU_HEIGHT   : constant Positive := 24;
   HEADER_HEIGHT : constant Positive := Metrics.Header_Height;
   ROW_HEIGHT    : constant Positive := Metrics.Default_Row_Height;

   CMD_NEW_EV    : constant Natural := 1;
   CMD_EXPORT    : constant Natural := 2;
   CMD_CLOSE     : constant Natural := 3;
   CMD_TODAY     : constant Natural := 10;
   CMD_MONTH     : constant Natural := 11;
   CMD_WEEK      : constant Natural := 12;
   CMD_AGENDA    : constant Natural := 13;

   M_CAL_TXT     : aliased constant String := "Calendar";
   M_VIEW_TXT    : aliased constant String := "View";
   MI_NEW_TXT    : aliased constant String := "New Event...";
   MI_EXPORT_TXT : aliased constant String := "Export .ics...";
   MI_CLOSE_TXT  : aliased constant String := "Close";
   MI_TODAY_TXT  : aliased constant String := "Go to Today";
   VIEW_M_TXT    : aliased constant String := "Month";
   VIEW_W_TXT    : aliased constant String := "Week";
   VIEW_A_TXT    : aliased constant String := "Agenda";

   HOL_AUTO_TXT  : aliased constant String := "Holidays: Home";
   HOL_US_TXT    : aliased constant String := "US Holidays";
   HOL_CA_TXT    : aliased constant String := "Canada Holidays";
   HOL_UK_TXT    : aliased constant String := "UK Holidays";
   HOL_JP_TXT    : aliased constant String := "Japan Holidays";
   HOL_INTL_TXT  : aliased constant String := "Intl Holidays";
   HOL_NONE_TXT  : aliased constant String := "Holidays: Off";

   CHORD_CLOSE   : constant Keys.Chord := Keys."+" (Keys.Ctrl, Keys.Q);
   CHORD_TODAY   : constant Keys.Chord := Keys."+" (Keys.T);
   CHORD_NEW     : constant Keys.Chord := Keys."+" (Keys.N);
   CHORD_MONTH   : constant Keys.Chord := Keys."+" (Keys.M);
   CHORD_WEEK    : constant Keys.Chord := Keys."+" (Keys.W);
   CHORD_AGENDA  : constant Keys.Chord := Keys."+" (Keys.A);
   CHORD_ENTER   : constant Keys.Chord := Keys."+" (Keys.Enter);
   CHORD_ESC     : constant Keys.Chord := Keys."+" (Keys.Escape);

   function Build_Holiday_Combo_Model return Combo.Model is
      Def : Combo.Model;
   begin
      Def.Count := 7;
      Def.Choices (1) := (Caption => HOL_AUTO_TXT'Access, Enabled => True);
      Def.Choices (2) := (Caption => HOL_US_TXT'Access,   Enabled => True);
      Def.Choices (3) := (Caption => HOL_CA_TXT'Access,   Enabled => True);
      Def.Choices (4) := (Caption => HOL_UK_TXT'Access,   Enabled => True);
      Def.Choices (5) := (Caption => HOL_JP_TXT'Access,   Enabled => True);
      Def.Choices (6) := (Caption => HOL_INTL_TXT'Access, Enabled => True);
      Def.Choices (7) := (Caption => HOL_NONE_TXT'Access, Enabled => True);
      return Def;
   end Build_Holiday_Combo_Model;

   function Build_Menu_Model (V : View_State) return Menus.Model is
      Menu_Def : Menus.Model;
   begin
      Menu_Def.Menu_Count := 2;
      Menu_Def.Menus (1) := (Caption => M_CAL_TXT'Access, Mnemonic => 'C');
      Menu_Def.Menus (2) := (Caption => M_VIEW_TXT'Access, Mnemonic => 'V');
      Menu_Def.Item_Count := 7;
      Menu_Def.Items (1) :=
        (Parent => 1, Caption => MI_NEW_TXT'Access, Hint => CHORD_NEW,
         Mnemonic => 'N', Command => CMD_NEW_EV, others => <>);
      Menu_Def.Items (2) :=
        (Parent => 1, Caption => MI_EXPORT_TXT'Access,
         Mnemonic => 'E', Command => CMD_EXPORT, Separator => True, others => <>);
      Menu_Def.Items (3) :=
        (Parent => 1, Caption => MI_CLOSE_TXT'Access, Hint => CHORD_CLOSE,
         Mnemonic => 'Q', Command => CMD_CLOSE, others => <>);
      Menu_Def.Items (4) :=
        (Parent => 2, Caption => MI_TODAY_TXT'Access, Hint => CHORD_TODAY,
         Mnemonic => 'T', Command => CMD_TODAY, Separator => True, others => <>);
      Menu_Def.Items (5) :=
        (Parent => 2, Caption => VIEW_M_TXT'Access, Hint => CHORD_MONTH,
         Mnemonic => 'M', Command => CMD_MONTH,
         Checked => V.Model.Mode = M.Mode_Month, others => <>);
      Menu_Def.Items (6) :=
        (Parent => 2, Caption => VIEW_W_TXT'Access, Hint => CHORD_WEEK,
         Mnemonic => 'W', Command => CMD_WEEK,
         Checked => V.Model.Mode = M.Mode_Week, others => <>);
      Menu_Def.Items (7) :=
        (Parent => 2, Caption => VIEW_A_TXT'Access, Hint => CHORD_AGENDA,
         Mnemonic => 'A', Command => CMD_AGENDA,
         Checked => V.Model.Mode = M.Mode_Agenda, others => <>);
      return Menu_Def;
   end Build_Menu_Model;

   procedure Sync_Holiday_Combo (V : in out View_State) is
      Def : constant Combo.Model := Build_Holiday_Combo_Model;
   begin
      Combo.Sync_Selection (V.Holiday_Combo, Def, M.Holiday_Pref'Pos (V.Model.Holiday_Setting) + 1);
   end Sync_Holiday_Combo;

   function Int_Img (Val : Integer) return String is
      Raw : constant String := Integer'Image (Val);
   begin
      if Raw'Length > 0 and then Raw (Raw'First) = ' ' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Int_Img;

   function Point_In (R : UI.Rect; X, Y : Natural) return Boolean is
     (R.w > 0 and then R.h > 0
      and then X >= R.x and then X < R.x + R.w
      and then Y >= R.y and then Y < R.y + R.h);

   --  User-data elision for narrow 7-column calendar cells and event cards.
   --  Does not trigger UI chrome truncation audit; UI labels/buttons still go
   --  through CuBit.UI.Boxes.Render so chrome truncations are strictly audited.
   function Elide_Data (Text : String; Max_W : Natural) return String is
      Ell_W : constant Natural := UI.UI_Text_Width ("...");
   begin
      if Text'Length = 0 or else Max_W = 0 then
         return "";
      end if;
      if UI.UI_Text_Width (Text) <= Max_W then
         return Text;
      end if;
      if Max_W <= Ell_W then
         return "";
      end if;
      for Last in reverse Text'First .. Text'Last loop
         if UI.UI_Text_Width (Text (Text'First .. Last)) + Ell_W <= Max_W then
            return Text (Text'First .. Last) & "...";
         end if;
      end loop;
      return "";
   end Elide_Data;

   procedure Set_Notice (V : in out View_State; Msg : String) is
      N : constant Natural := Natural'Min (V.Notice_Buf'Length, Msg'Length);
   begin
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := N;
      if N > 0 then
         V.Notice_Buf (1 .. N) := Msg (Msg'First .. Msg'First + N - 1);
      end if;
   end Set_Notice;

   function Category_Accent (Cat : M.Event_Category) return UI.Color is
   begin
      case Cat is
         when M.Cat_Work        => return 16#256E80#; -- CuBit teal
         when M.Cat_Personal    => return 16#2A78D6#; -- Alloy cobalt
         when M.Cat_Meal_Errand => return 16#2E8B57#; -- Sage green
         when M.Cat_Holiday     => return 16#7C5CBA#; -- Subtle violet
      end case;
   end Category_Accent;

   function Recurrence_Label (R : M.Recurrence_Kind) return String is
     (case R is
         when M.Recur_None    => "Once",
         when M.Recur_Daily   => "Daily",
         when M.Recur_Weekly  => "Weekly",
         when M.Recur_Monthly => "Monthly",
         when M.Recur_Yearly  => "Yearly");

   function Has_Schedule_Conflict
     (Model : M.Calendar_State;
      Slots : M.Slot_List;
      Count : Natural) return Boolean
   is
   begin
      if Count < 2 then
         return False;
      end if;
      for I in 1 .. Count - 1 loop
         declare
            A : M.Calendar_Event renames Model.Events (Slots (I));
         begin
            if not A.All_Day then
               for J in I + 1 .. Count loop
                  declare
                     B_Ev : M.Calendar_Event renames Model.Events (Slots (J));
                  begin
                     if not B_Ev.All_Day
                       and then A.Start_Min < B_Ev.End_Min
                       and then B_Ev.Start_Min < A.End_Min
                     then
                        return True;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end loop;
      return False;
   end Has_Schedule_Conflict;

   function Has_Overdue_Todo
     (Model : M.Calendar_State;
      Slots : M.Slot_List;
      Count : Natural) return Boolean
   is
   begin
      for I in 1 .. Count loop
         declare
            T : M.Synced_Todo renames Model.Todos (Slots (I));
         begin
            if not T.Checked and then T.Has_Due
              and then CG.Compare (T.Due_Date, Model.Today) < 0
            then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Has_Overdue_Todo;

   procedure Load_Icons (V : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            Icons.Load_From_Pack_Name
              (V.Toolbar_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               Icons.Clear (V.Toolbar_Icons (Slot));
            end if;
         end if;
      end Load_TB;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            Icons.Load_From_Pack_Name
              (V.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               Icons.Clear (V.Hero_Icons (Slot));
            end if;
         end if;
      end Load_Hero;

      procedure Load_Empty (Slot : Empty_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            Icons.Load_From_Pack_Name
              (V.Empty_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               Icons.Clear (V.Empty_Icons (Slot));
            end if;
         end if;
      end Load_Empty;
   begin
      if V.Icons_Loaded then
         return;
      end if;
      V.Icons_Loaded := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_TB    (Icon_New_Event,  "add-calendar");
      Load_TB    (Icon_Export,     "save");
      Load_TB    (Icon_Arrow_Back, "arrow-back");
      Load_TB    (Icon_Arrow_Fwd,  "arrow-fwd");
      Load_TB    (Icon_Trash,      "trash");
      Load_Hero  (Hero_Calendar,   "calendar");
      Load_Hero  (Hero_Weather,    "weather");
      Load_Empty (Empty_Schedule,  "scheduled");
      Load_Empty (Empty_Notes,     "todo");
   end Load_Icons;

   function All_Icons_Loaded (V : View_State) return Boolean is
   begin
      for K in Toolbar_Icon_Kind loop
         if not Icons.Is_Loaded (V.Toolbar_Icons (K)) then
            return False;
         end if;
      end loop;
      for K in Hero_Icon_Kind loop
         if not Icons.Is_Loaded (V.Hero_Icons (K)) then
            return False;
         end if;
      end loop;
      for K in Empty_Icon_Kind loop
         if not Icons.Is_Loaded (V.Empty_Icons (K)) then
            return False;
         end if;
      end loop;
      return True;
   end All_Icons_Loaded;

   procedure Open_Add_Modal (V : in out View_State; UI_St : in out State.UI_State) is
      Acc : Boolean := False;
   begin
      V.Add_Modal := True;
      V.Add_Focus := MF_Title;
      Title_Edits.Initialize (V.Title_Edit, "", Acc);
      Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
      pragma Unreferenced (Acc);
      UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
   end Open_Add_Modal;

   procedure Rebuild_Agenda (V : in out View_State) is
      Ev_Slots : M.Slot_List;
      Ev_Cnt   : Natural;
      Td_Slots : M.Slot_List;
      Td_Cnt   : Natural;
   begin
      V.Agenda_Count := 0;
      for Offset in 0 .. 30 loop
         declare
            D : constant CG.Calendar_Date := CG.Add_Days (V.Model.Today, Offset);
         begin
            M.Events_For_Date (V.Model, D, Ev_Slots, Ev_Cnt);
            for I in 1 .. Ev_Cnt loop
               exit when V.Agenda_Count >= Max_Agenda_Rows;
               V.Agenda_Count := V.Agenda_Count + 1;
               V.Agenda_Items (V.Agenda_Count) := (Date => D, Is_Todo => False, Slot => Ev_Slots (I));
            end loop;

            M.Todos_For_Date (V.Model, D, Td_Slots, Td_Cnt);
            for I in 1 .. Td_Cnt loop
               exit when V.Agenda_Count >= Max_Agenda_Rows;
               V.Agenda_Count := V.Agenda_Count + 1;
               V.Agenda_Items (V.Agenda_Count) := (Date => D, Is_Todo => True, Slot => Td_Slots (I));
            end loop;
         end;
      end loop;
      if V.Agenda_Sel > V.Agenda_Count and then V.Agenda_Count > 0 then
         V.Agenda_Sel := V.Agenda_Count;
      elsif V.Agenda_Count > 0 and then V.Agenda_Sel = 0 then
         V.Agenda_Sel := 1;
      end if;
   end Rebuild_Agenda;

   procedure Parse_Time_Span
     (Spec      : String;
      Start_Min : out Natural;
      End_Min   : out Natural;
      All_Day   : out Boolean)
   is
      function Parse_HHMM (S : String; Ok : out Boolean) return Natural is
         F     : Integer := S'First;
         L     : Integer := S'Last;
         Colon : Integer := 0;
         H, Min : Natural := 0;
      begin
         Ok := False;
         while F <= L and then S (F) = ' ' loop F := F + 1; end loop;
         while L >= F and then S (L) = ' ' loop L := L - 1; end loop;
         if F > L then
            return 0;
         end if;
         for I in F .. L loop
            if S (I) = ':' then
               Colon := I;
               exit;
            end if;
         end loop;
         if Colon = 0 or else Colon = F or else Colon = L then
            return 0;
         end if;
         for I in F .. Colon - 1 loop
            if S (I) not in '0' .. '9' then return 0; end if;
            H := H * 10 + (Character'Pos (S (I)) - Character'Pos ('0'));
            if H > 23 then return 0; end if;
         end loop;
         for I in Colon + 1 .. L loop
            if S (I) not in '0' .. '9' then return 0; end if;
            Min := Min * 10 + (Character'Pos (S (I)) - Character'Pos ('0'));
            if Min > 59 then return 0; end if;
         end loop;
         Ok := True;
         return H * 60 + Min;
      end Parse_HHMM;

      Dash         : Integer := 0;
      Ok1, Ok2     : Boolean := False;
      S_Min, E_Min : Natural := 0;
   begin
      Start_Min := 600;
      End_Min := 660;
      All_Day := False;

      if Spec'Length = 0 then
         All_Day := True;
         Start_Min := 0;
         End_Min := 1440;
         return;
      end if;

      for I in Spec'Range loop
         if Spec (I) = '-' then
            Dash := I;
            exit;
         end if;
      end loop;

      if Dash > Spec'First and then Dash < Spec'Last then
         S_Min := Parse_HHMM (Spec (Spec'First .. Dash - 1), Ok1);
         E_Min := Parse_HHMM (Spec (Dash + 1 .. Spec'Last), Ok2);
         if Ok1 and then Ok2 and then E_Min > S_Min then
            Start_Min := S_Min;
            End_Min := E_Min;
         elsif Ok1 then
            Start_Min := S_Min;
            End_Min := Natural'Min (1439, S_Min + 60);
         end if;
      else
         S_Min := Parse_HHMM (Spec, Ok1);
         if Ok1 then
            Start_Min := S_Min;
            End_Min := Natural'Min (1439, S_Min + 60);
         elsif Spec'Length >= 3 and then (Spec (Spec'First) = 'a' or else Spec (Spec'First) = 'A') then
            All_Day := True;
            Start_Min := 0;
            End_Min := 1440;
         end if;
      end if;
   end Parse_Time_Span;

   procedure Commit_New_Event
     (V      : in out View_State;
      UI_St  : in out State.UI_State;
      Action : out Host_Action;
      Added  : out Boolean)
   is
      Sel_D        : constant CG.Calendar_Date := V.Model.Selected_Date;
      Created      : Natural := 0;
      S_Min, E_Min : Natural;
      Is_All_Day   : Boolean;
   begin
      Action := Action_None;
      Added := False;
      Parse_Time_Span (Time_Edits.Content (V.Time_Edit), S_Min, E_Min, Is_All_Day);
      M.Add_Event
        (V.Model, Sel_D,
         Title_Edits.Content (V.Title_Edit),
         Start_Min => S_Min, End_Min => E_Min,
         All_Day => Is_All_Day,
         Category => V.Add_Category, Created_Id => Created);
      if Created > 0 then
         V.Add_Modal := False;
         UI_St.keyboardItem := State.NO_ITEM;
         Set_Notice (V, "Added event on " & CG.Format_ISO (Sel_D));
         Rebuild_Agenda (V);
         Action := Action_Events_Changed;
         Added := True;
      end if;
   end Commit_New_Event;

   procedure Initialize (V : in out View_State; Seed_Examples : Boolean := False) is
      Acc : Boolean := False;
   begin
      M.Init_Default (V.Model, Seed_Examples => Seed_Examples);
      V.Icons := (others => <>);
      V.Split_Pos := 760;
      V.Split_Sized := False;
      V.Inspector_Scroll := 0;
      V.Inspector_Rect := (others => 0);
      V.Has_Hover := False;
      V.Hovered_Date := V.Model.Today;
      V.Week_Rect := (others => 0);
      V.Week_Start := CG.Add_Days (V.Model.Selected_Date, -Integer (CG.Weekday_Of (V.Model.Selected_Date)));
      V.Agenda_Rows_R := (others => 0);
      V.Agenda_Count := 0;
      V.Agenda_Sel := 1;
      V.Agenda_Hover := 0;
      V.Schedule_Rect := (others => 0);
      V.Day_Ev_Slots := [others => 0];
      V.Day_Ev_Count := 0;
      V.Day_Todo_Slots := [others => 0];
      V.Day_Todo_Count := 0;
      V.Add_Modal := False;
      V.Add_Focus := MF_Title;
      Title_Edits.Initialize (V.Title_Edit, "", Acc);
      Time_Edits.Initialize (V.Time_Edit, "10:00-11:00", Acc);
      pragma Unreferenced (Acc);
      V.Add_Category := M.Cat_Work;
      V.Pointer_X := 0;
      V.Pointer_Y := 0;
      V.Notice_Buf := [others => ' '];
      V.Notice_Len := 0;
      V.Last_Bounds := (0, 0, 1160, 720);
      V.Activate_Help_ID := Controls.NO_CONTROL;
      Tooltips.Clear (V.Tips);
      Dialogs.Close (V.Help_Dialog);

      --  Agenda table: Date | Time | Event / To-Do | Source | Forecast
      V.Agenda_Cols.Count := 5;
      V.Agenda_Cols.Flexible := 3;
      V.Agenda_Cols.Cell_Padding := 6;
      V.Agenda_Cols.Width (1 .. 5) := [120, 92, 220, 120, 168];
      V.Agenda_Cols.Minimum (1 .. 5) := [90, 72, 108, 68, 66];

      Combo.Set_Selection
        (V.Holiday_Combo, Build_Holiday_Combo_Model,
         M.Holiday_Pref'Pos (V.Model.Holiday_Setting) + 1);
      Load_Icons (V);
      Rebuild_Agenda (V);
   end Initialize;

   ---------------------------------------------------------------------------
   --  Pill helper for Month & Week grid cells (events + Note To-Dos)
   ---------------------------------------------------------------------------
   procedure Draw_Cell_Pill
     (C          : UI.Canvas;
      R          : UI.Rect;
      BG         : UI.Color;
      Border     : UI.Color;
      Stripe     : UI.Color;
      Text       : String;
      Text_Color : UI.Color;
      Is_Todo    : Boolean := False;
      Checked    : Boolean := False)
   is
      Pad_L : constant Natural := (if Is_Todo then 18 else 7);
   begin
      if R.w < 24 or else R.h < 14 then
         return;
      end if;
      UI.Fill_Rect (C, R, BG);
      UI.Stroke_Rect (C, R, Border, Border);
      if Is_Todo then
         declare
            BX : constant Natural := R.x + 4;
            BY : constant Natural := R.y + (R.h - 10) / 2;
         begin
            UI.Fill_Rect (C, (BX, BY, 10, 10), (if Checked then Stripe else 16#FFFFFF#));
            UI.Stroke_Rect (C, (BX, BY, 10, 10), Stripe, Stripe);
            if Checked then
               UI.Fill_Rect (C, (BX + 2, BY + 4, 2, 2), 16#FFFFFF#);
               UI.Fill_Rect (C, (BX + 4, BY + 6, 2, 2), 16#FFFFFF#);
               UI.Fill_Rect (C, (BX + 6, BY + 3, 2, 3), 16#FFFFFF#);
            end if;
         end;
      else
         UI.Fill_Rect (C, (R.x + 1, R.y + 1, 3, R.h - 2), Stripe);
      end if;
      UI.Draw_UI_Text_Transparent
        (C, R.x + Pad_L,
         R.y + (if R.h > UI.UI_Text_Height then (R.h - UI.UI_Text_Height) / 2 else 0),
         Elide_Data (Text, (if R.w > Pad_L + 4 then R.w - Pad_L - 4 else 0)),
         Text_Color);
   end Draw_Cell_Pill;

   function Todo_Pill_BG (Colors : UI.Theme) return UI.Color is
     (UI.Blend (16#D9A426#, Colors.field, (if UI.Is_Dark_Theme (Colors) then 42 else 36)));

   function Todo_Pill_Border (Colors : UI.Theme) return UI.Color is
     (UI.Blend (16#C8951F#, Colors.field, (if UI.Is_Dark_Theme (Colors) then 125 else 110)));

   ---------------------------------------------------------------------------
   --  Week Hourly Schedule Renderer (7-day column strip with inline CVIF weather)
   ---------------------------------------------------------------------------
   procedure Draw_Week_View
     (V      : in out View_State;
      C      : UI.Canvas;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Colors : UI.Theme)
   is
      Start_Hr : constant Natural := 8;
      End_Hr   : constant Natural := 19;
      Hours    : constant Natural := End_Hr - Start_Hr + 1;
      Gutter_W : constant Natural := 54;
      Hdr_H    : constant Natural := 42;
      In_R     : constant UI.Rect :=
        (Bounds.x + 1, Bounds.y + 1,
         (if Bounds.w > 2 then Bounds.w - 2 else 0),
         (if Bounds.h > 2 then Bounds.h - 2 else 0));
      Grid_X   : constant Natural := In_R.x + Gutter_W;
      Grid_W   : constant Natural := (if In_R.w > Gutter_W then In_R.w - Gutter_W else 0);
      Grid_Y   : constant Natural := In_R.y + Hdr_H;
      Grid_H   : constant Natural := (if In_R.h > Hdr_H then In_R.h - Hdr_H else 0);
      H_Top    : constant UI.Color := UI.Blend (Colors.highlight, Colors.panel, 110);
      H_Bot    : constant UI.Color := UI.Blend (Colors.shadow, Colors.panel, 28);
      Grid_Ln  : constant UI.Color := UI.Blend (Colors.edge, Colors.field, 78);
   begin
      V.Week_Start := CG.Add_Days (V.Model.Selected_Date, -Integer (CG.Weekday_Of (V.Model.Selected_Date)));
      V.Week_Rect := (Grid_X, In_R.y, Grid_W, In_R.h);
      UI.Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
      Controls.Add_Surface (Map, ID_WEEK_SURF, V.Week_Rect);

      if Grid_W < 140 or else Grid_H < 120 then
         return;
      end if;

      UI.Fill_Vertical_Gradient (C, (In_R.x, In_R.y, In_R.w, Hdr_H), H_Top, H_Bot);
      UI.Fill_Rect (C, (In_R.x, Grid_Y - 1, In_R.w, 1), Colors.edge);

      for Col in CG.Weekday loop
         declare
            D      : constant CG.Calendar_Date := CG.Add_Days (V.Week_Start, Col);
            X0     : constant Natural := Grid_X + (Col * Grid_W) / 7;
            X1     : constant Natural := Grid_X + ((Col + 1) * Grid_W) / 7;
            CW     : constant Natural := (if X1 > X0 then X1 - X0 else 0);
            Is_Sel : constant Boolean := (D = V.Model.Selected_Date);
            Is_Tod : constant Boolean := (D = V.Model.Today);
            W_Idx  : constant Natural := M.Weather_For_Date (V.Model, D);
            Day_S  : constant String := CG.Weekday_Short (Col) & " " & Int_Img (D.Day);
         begin
            if Is_Sel then
               UI.Fill_Rect
                 (C, (X0 + 1, In_R.y + 1, (if CW > 2 then CW - 2 else 0), Hdr_H - 2),
                  UI.Blend (Colors.selection, Colors.panel, 46));
            end if;
            UI.Fill_Rect (C, (X0, In_R.y, 1, In_R.h), Grid_Ln);

            if Is_Tod or else Is_Sel then
               UI.Draw_Emphasis_Text_Transparent
                 (C, X0 + 6, In_R.y + 4,
                  Elide_Data (Day_S, (if CW > 8 then CW - 8 else 0)),
                  (if Is_Tod then Colors.selection else Colors.text));
            else
               UI.Draw_UI_Text_Transparent
                 (C, X0 + 6, In_R.y + 4,
                  Elide_Data (Day_S, (if CW > 8 then CW - 8 else 0)),
                  Colors.text);
            end if;

            if W_Idx > 0 and then CW > 74 then
               declare
                  W  : M.Day_Weather renames V.Model.Forecast (W_Idx);
                  TS : constant String :=
                    M.Format_Temp_Short (W.High_C10, V.Model.Use_Metric)
                    & "/" & M.Format_Temp_Short (W.Low_C10, V.Model.Use_Metric);
               begin
                  Calendar_Icons.Draw_Cell_Icon (C, V.Icons, X0 + 6, In_R.y + 22, W.Icon);
                  UI.Draw_UI_Text_Transparent (C, X0 + 25, In_R.y + 22, TS, Colors.muted);
               end;
            end if;
         end;
      end loop;

      for H_Idx in 0 .. Hours - 1 loop
         declare
            Y0  : constant Natural := Grid_Y + (H_Idx * Grid_H) / Hours;
            Lbl : constant String := M.Format_Time ((Start_Hr + H_Idx) * 60);
         begin
            if H_Idx > 0 then
               UI.Fill_Rect (C, (In_R.x, Y0, In_R.w, 1), Grid_Ln);
            end if;
            UI.Draw_UI_Text_Transparent (C, In_R.x + 6, Y0 + 4, Lbl, Colors.muted);
         end;
      end loop;

      for Col in CG.Weekday loop
         declare
            D        : constant CG.Calendar_Date := CG.Add_Days (V.Week_Start, Col);
            X0       : constant Natural := Grid_X + (Col * Grid_W) / 7;
            X1       : constant Natural := Grid_X + ((Col + 1) * Grid_W) / 7;
            CW       : constant Natural := (if X1 > X0 then X1 - X0 else 0);
            Ev_Slots : M.Slot_List;
            Ev_Cnt   : Natural;
            Td_Slots : M.Slot_List;
            Td_Cnt   : Natural;
         begin
            M.Events_For_Date (V.Model, D, Ev_Slots, Ev_Cnt);
            for I in 1 .. Ev_Cnt loop
               declare
                  E   : M.Calendar_Event renames V.Model.Events (Ev_Slots (I));
                  S_M : constant Natural := Natural'Max (Start_Hr * 60, Natural'Min (End_Hr * 60, E.Start_Min));
                  E_M : constant Natural := Natural'Max (S_M + 45, Natural'Min ((End_Hr + 1) * 60, E.End_Min));
                  EY0 : constant Natural := Grid_Y + ((S_M - Start_Hr * 60) * Grid_H) / (Hours * 60);
                  EY1 : constant Natural := Grid_Y + ((E_M - Start_Hr * 60) * Grid_H) / (Hours * 60);
                  EH  : constant Natural := Natural'Max (22, (if EY1 > EY0 then EY1 - EY0 else 22));
                  Acc : constant UI.Color := Category_Accent (E.Category);
                  BG  : constant UI.Color := UI.Blend (Acc, Colors.field, 38);
                  BR_C : constant UI.Color := UI.Blend (Acc, Colors.field, 130);
                  ER  : constant UI.Rect := (X0 + 3, EY0 + 1, (if CW > 6 then CW - 6 else 0), EH - 2);
               begin
                  UI.Fill_Rect (C, ER, BG);
                  UI.Stroke_Rect (C, ER, BR_C, BR_C);
                  UI.Fill_Rect (C, (ER.x + 1, ER.y + 1, 3, (if ER.h > 2 then ER.h - 2 else 0)), Acc);
                  UI.Draw_Emphasis_Text_Transparent
                    (C, ER.x + 7, ER.y + 3,
                     Elide_Data (E.Title (1 .. E.Title_Len), (if ER.w > 10 then ER.w - 10 else 0)),
                     Colors.text);
                  if ER.h >= 34 then
                     UI.Draw_UI_Text_Transparent
                       (C, ER.x + 7, ER.y + 19,
                        Elide_Data (M.Format_Time (E.Start_Min) & "-" & M.Format_Time (E.End_Min),
                                    (if ER.w > 10 then ER.w - 10 else 0)),
                        Colors.muted);
                  end if;
               end;
            end loop;

            M.Todos_For_Date (V.Model, D, Td_Slots, Td_Cnt);
            for I in 1 .. Natural'Min (2, Td_Cnt) loop
               declare
                  T  : M.Synced_Todo renames V.Model.Todos (Td_Slots (I));
                  TR : constant UI.Rect :=
                    (X0 + 3, Grid_Y + 3 + (I - 1) * 20,
                     (if CW > 6 then CW - 6 else 0), 18);
               begin
                  Draw_Cell_Pill
                    (C, TR,
                     BG => Todo_Pill_BG (Colors),
                     Border => Todo_Pill_Border (Colors),
                     Stripe => 16#B8860B#,
                     Text => T.Text (1 .. T.Text_Len),
                     Text_Color => (if T.Checked then Colors.muted else Colors.text),
                     Is_Todo => True, Checked => T.Checked);
               end;
            end loop;
         end;
      end loop;
   end Draw_Week_View;

   ---------------------------------------------------------------------------
   --  Agenda Table Renderer (CuBit.UI.Tables)
   ---------------------------------------------------------------------------
   procedure Draw_Agenda_View
     (V      : in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme)
   is
      In_T   : constant UI.Rect :=
        (Bounds.x + 1, Bounds.y + 1,
         (if Bounds.w > 2 then Bounds.w - 2 else 0),
         (if Bounds.h > 2 then Bounds.h - 2 else 0));
      H_Rect : constant UI.Rect := (In_T.x, In_T.y, In_T.w, Natural'Min (HEADER_HEIGHT, In_T.h));
      R_Area : constant UI.Rect :=
        (In_T.x, In_T.y + H_Rect.h, In_T.w,
         (if In_T.h > H_Rect.h then In_T.h - H_Rect.h else 0));
      Right_F : constant Tables.Column_Flags := [others => False];

      function Title (Col : Tables.Column_Index) return String is
        (case Col is
            when 1 => "Date",
            when 2 => "Time",
            when 3 => "Event / To-Do",
            when 4 => "Category",
            when others => "Forecast");
      procedure Draw_H is new Tables.Columns_Header (Title);
   begin
      Rebuild_Agenda (V);
      V.Agenda_Rows_R := R_Area;

      --  Adapt column widths cleanly so headers & cells never truncate at narrow sizes.
      if In_T.w < 540 then
         V.Agenda_Cols.Width (1 .. 5) := [80, 64, 104, 78, 78];
         V.Agenda_Cols.Minimum (1 .. 5) := [76, 60, 96, 76, 76];
      else
         V.Agenda_Cols.Width (1 .. 5) := [120, 92, 220, 120, 168];
         V.Agenda_Cols.Minimum (1 .. 5) := [90, 72, 108, 76, 76];
      end if;

      UI.Draw_Sunken_Box (C, Bounds, Colors.field, Colors);
      Controls.Add_Surface (Map, ID_AGENDA_SURF, R_Area);
      Draw_H (C, UI_St, Map, ID_COL_BASE, H_Rect, Damage, Colors,
              V.Agenda_Cols, Right_Aligned => Right_F);

      if V.Agenda_Count = 0 then
         UI.Draw_UI_Text_Transparent
           (C, R_Area.x + Metrics.Space_M, R_Area.y + Metrics.Space_M,
            "No upcoming events or Note To-Dos in the next 30 days.", Colors.muted);
         return;
      end if;

      for R in 1 .. V.Agenda_Count loop
         exit when (R - 1) * ROW_HEIGHT + ROW_HEIGHT > R_Area.h;
         declare
            Item   : Agenda_Row renames V.Agenda_Items (R);
            RBox   : constant UI.Rect := (R_Area.x, R_Area.y + (R - 1) * ROW_HEIGHT, R_Area.w, ROW_HEIGHT);
            Sel    : constant Boolean := (R = V.Agenda_Sel);
            W_Idx  : constant Natural := M.Weather_For_Date (V.Model, Item.Date);
            Date_S : constant String :=
              (if Item.Date = V.Model.Today then "Today"
               else CG.Weekday_Short (CG.Weekday_Of (Item.Date)) & " "
                    & CG.Month_Short (Item.Date.Month) & " " & Int_Img (Item.Date.Day));

            function Col_Avail (Col : Tables.Column_Index) return Natural is
               CW  : constant Natural := V.Agenda_Cols.Width (Col);
               Pad : constant Natural := 2 * V.Agenda_Cols.Cell_Padding;
            begin
               return (if CW > Pad then CW - Pad else 0);
            end Col_Avail;

            function Cell (Col : Tables.Column_Index) return String is
            begin
               case Col is
                  when 1 =>
                     return Elide_Data (Date_S, Col_Avail (1));
                  when 2 =>
                     if Item.Is_Todo then
                        return Elide_Data ("To-Do", Col_Avail (2));
                     elsif V.Model.Events (Item.Slot).All_Day then
                        return "All Day";
                     else
                        return Elide_Data
                          (M.Format_Time (V.Model.Events (Item.Slot).Start_Min)
                           & "-" & M.Format_Time (V.Model.Events (Item.Slot).End_Min),
                           Col_Avail (2));
                     end if;
                  when 3 =>
                     if Item.Is_Todo then
                        return Elide_Data
                          ((if V.Model.Todos (Item.Slot).Checked then "[x] " else "[ ] ")
                           & V.Model.Todos (Item.Slot).Text (1 .. V.Model.Todos (Item.Slot).Text_Len),
                           Col_Avail (3));
                     else
                        return Elide_Data
                          (V.Model.Events (Item.Slot).Title (1 .. V.Model.Events (Item.Slot).Title_Len),
                           Col_Avail (3));
                     end if;
                  when 4 =>
                     if Item.Is_Todo then
                        return Elide_Data
                          ("Notes: " & V.Model.Todos (Item.Slot).Source (1 .. V.Model.Todos (Item.Slot).Source_Len),
                           Col_Avail (4));
                     else
                        return Elide_Data (M.Category_Label (V.Model.Events (Item.Slot).Category), Col_Avail (4));
                     end if;
                  when others =>
                     if W_Idx > 0 then
                        declare
                           W     : M.Day_Weather renames V.Model.Forecast (W_Idx);
                           Avail : constant Natural :=
                             (if Col_Avail (5) > 22 then Col_Avail (5) - 22 else 0);
                        begin
                           return Elide_Data
                             (M.Format_Temp_Short (W.High_C10, V.Model.Use_Metric)
                              & "/" & M.Format_Temp_Short (W.Low_C10, V.Model.Use_Metric)
                              & " " & W.Cond (1 .. W.Cond_Len),
                              Avail);
                        end;
                     else
                        return "-";
                     end if;
               end case;
            end Cell;

            function Ink (Col : Tables.Column_Index; Default : UI.Color) return UI.Color is
            begin
               if Sel then
                  return Default;
               elsif Col = 2 or else Col = 4 or else Col = 5 then
                  return Colors.muted;
               elsif Item.Is_Todo and then V.Model.Todos (Item.Slot).Checked then
                  return Colors.muted;
               else
                  return Default;
               end if;
            end Ink;

            procedure Draw_Accessory
              (Col      : Tables.Column_Index;
               Cell_C   : UI.Canvas;
               Cell_Box : UI.Rect;
               Selected : Boolean)
            is
               pragma Unreferenced (Selected);
            begin
               if Col = 5 and then W_Idx > 0 then
                  Calendar_Icons.Draw_Cell_Icon
                    (Cell_C, V.Icons, Cell_Box.x + V.Agenda_Cols.Cell_Padding,
                     Cell_Box.y + (if Cell_Box.h > 16 then (Cell_Box.h - 16) / 2 else 0),
                     V.Model.Forecast (W_Idx).Icon);
               end if;
            end Draw_Accessory;

            Indents : constant Tables.Column_Widths :=
              [5 => (if W_Idx > 0 then 22 else 0), others => 0];
            procedure Draw_R is new Tables.Draw_Columns_Row_Rich (Cell, Ink, Draw_Accessory);
         begin
            Draw_R (C, RBox, Colors, V.Agenda_Cols, Sel, R = V.Agenda_Hover,
                    Right_Aligned => Right_F, Column_Indents => Indents);
         end;
      end loop;
   end Draw_Agenda_View;

   ---------------------------------------------------------------------------
   --  Schedule Event Cards inside Day Inspector
   ---------------------------------------------------------------------------
   procedure Draw_Schedule_Cards
     (V      : in out View_State;
      C      : UI.Canvas;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Colors : UI.Theme)
   is
      Clip : constant UI.Canvas := BR.Clipped_Canvas (C, V.Layout, ID_SCHED_SURF);
   begin
      V.Schedule_Rect := Bounds;
      if UI.Is_Empty (Bounds) or else Bounds.w < 40 or else Bounds.h < 24 then
         return;
      end if;
      UI.Draw_Sunken_Box (Clip, Bounds, Colors.field, Colors);
      Controls.Add_Surface (Map, ID_SCHED_SURF, Bounds);

      for I in 1 .. V.Day_Ev_Count loop
         declare
            E    : M.Calendar_Event renames V.Model.Events (V.Day_Ev_Slots (I));
            EY   : constant Natural := Bounds.y + 4 + (I - 1) * 46;
            Sel  : constant Boolean := (E.Id = V.Model.Selected_Ev_Id);
            Acc  : constant UI.Color := Category_Accent (E.Category);
            Card : constant UI.Rect := (Bounds.x + 4, EY, Bounds.w - 8, 42);
            T_S  : constant String :=
              (if E.All_Day then "All Day  "
               else M.Format_Time (E.Start_Min) & "-" & M.Format_Time (E.End_Min) & "  ");
            Sub  : constant String :=
              M.Category_Label (E.Category)
              & (if E.Loc_Len > 0 then " · " & E.Location (1 .. E.Loc_Len) else "")
              & (if E.Reminder_Min > 0 then " · " & Int_Img (E.Reminder_Min) & "m" else "");
         begin
            exit when EY + 42 > Bounds.y + Bounds.h - 2;
            if Sel then
               UI.Fill_Rect (Clip, Card, UI.Blend (Colors.selection, Colors.field, 32));
            elsif I mod 2 = 0 then
               UI.Fill_Rect (Clip, Card, UI.Blend (Colors.panel, Colors.field, 30));
            end if;
            UI.Fill_Rect (Clip, (Card.x, Card.y + 2, 4, Card.h - 4), Acc);
            UI.Draw_Emphasis_Text_Transparent
              (Clip, Card.x + 10, Card.y + 4,
               Elide_Data (T_S & E.Title (1 .. E.Title_Len), (if Card.w > 14 then Card.w - 14 else 0)),
               Colors.text);
            UI.Draw_UI_Text_Transparent
              (Clip, Card.x + 10, Card.y + 22,
               Elide_Data (Sub, (if Card.w > 14 then Card.w - 14 else 0)),
               Colors.muted);
         end;
      end loop;
   end Draw_Schedule_Cards;

   ---------------------------------------------------------------------------
   --  Add Event Modal (CuBit.UI.Boxes.Begin_Modal + Precision Form)
   ---------------------------------------------------------------------------
   procedure Render_Add_Modal
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      T      : B.Tree renames V.Modal_Tree;
      Mod_R  : UI.Rect;
      Title_R, Time_R : UI.Rect;
      Extras : constant BR.Render_Extras :=
        (Icons            => Lookup_Icon'Access,
         Badges           => null,
         Tips             => V.Tips'Unchecked_Access,
         Dialog           => V.Help_Dialog'Unchecked_Access,
         Help_Art         => V.Help_Art'Unchecked_Access,
         Full_Bounds      => Bounds,
         Activate_Help_ID => Controls.NO_CONTROL,
            others => <>);
   begin
      Action := Action_None;
      --  Clear background controls so background never overlaps modal in Audit_Layout.
      Controls.Clear (Map);
      B.Clear (T);

      B.Begin_Modal
        (T, "New Event - " & CG.Format_ISO (V.Model.Selected_Date),
         Min_Width => 420);
         B.Begin_Form (T, Row_Spacing => Metrics.Space_S, Label_Gap => Metrics.Space_M);
            B.Begin_Form_Row (T, "Title");
               B.Add_Block
                 (T, ID_MODAL_TITLE,
                  B.Expand_Hint (Minimum => 200, Preferred => 290),
                  B.Fixed_Hint (Metrics.Default_Input_Height));
            B.End_Box (T);
            B.Begin_Form_Row (T, "Time");
               B.Add_Block
                 (T, ID_MODAL_TIME,
                  B.Fixed_Hint (136),
                  B.Fixed_Hint (Metrics.Default_Input_Height));
               B.Add_Label (T, "HH:MM-HH:MM", B.Muted_Text);
            B.End_Box (T);
            B.Begin_Form_Row (T, "Category");
               B.Add_Segmented
                 (T, "Work|Personal|Errand|Holiday",
                  M.Event_Category'Pos (V.Add_Category),
                  ID_MODAL_CAT_SEG);
            B.End_Box (T);
         B.End_Box (T);
         B.Begin_Action_Bar (T);
            BR.Add_Button (T, "Cancel", ID_MODAL_CANCEL, Shortcut => CHORD_ESC);
            BR.Add_Button (T, "Add Event", ID_MODAL_OK, Tone => B.Button_Accent, Shortcut => CHORD_ENTER);
         B.End_Box (T);
      B.End_Box (T);

      B.Arrange_Modal (T, Bounds, Mod_R);

      Current_View := V'Unchecked_Access;
      BR.Draw (C, UI_St, Map, T, Colors, Mod_R, Retained_Input => True, Extras => Extras);
      Current_View := null;

      if BR.Activated (T, ID_MODAL_CAT_SEG) then
         declare
            Idx : constant Natural := BR.Value_Of (T, ID_MODAL_CAT_SEG);
         begin
            if Idx <= M.Event_Category'Pos (M.Event_Category'Last) then
               V.Add_Category := M.Event_Category'Val (Idx);
            end if;
         end;
      end if;

      Title_R := B.Bounds (T, ID_MODAL_TITLE);
      if not UI.Is_Empty (Title_R) then
         Controls.Add (Map, ID_MODAL_TITLE, Title_R, Bounds, UI.Pointer_Text);
         Controls.Record_Semantic
           (Map, ID_MODAL_TITLE, A11y.Role_Text_Field, Title_R,
            "Event title", value => Title_Edits.Content (V.Title_Edit));
         UI.Draw_Text_Edit_Field
           (C, Title_R, Colors, Title_Edits.Content (V.Title_Edit),
            Title_Edits.Cursor (V.Title_Edit) - 1,
            Title_Edits.Selection_First (V.Title_Edit) - 1,
            Title_Edits.Selection_Last (V.Title_Edit) - 1,
            focused     => V.Add_Focus = MF_Title,
            hot         => False,
            placeholder => "Event title...");
      end if;

      Time_R := B.Bounds (T, ID_MODAL_TIME);
      if not UI.Is_Empty (Time_R) then
         Controls.Add (Map, ID_MODAL_TIME, Time_R, Bounds, UI.Pointer_Text);
         Controls.Record_Semantic
           (Map, ID_MODAL_TIME, A11y.Role_Text_Field, Time_R,
            "Event time range", value => Time_Edits.Content (V.Time_Edit));
         UI.Draw_Text_Edit_Field
           (C, Time_R, Colors, Time_Edits.Content (V.Time_Edit),
            Time_Edits.Cursor (V.Time_Edit) - 1,
            Time_Edits.Selection_First (V.Time_Edit) - 1,
            Time_Edits.Selection_Last (V.Time_Edit) - 1,
            focused     => V.Add_Focus = MF_Time,
            hot         => False,
            placeholder => "10:00-11:00");
      end if;
   end Render_Add_Modal;

   ---------------------------------------------------------------------------
   --  Main Render
   ---------------------------------------------------------------------------
   procedure Render
     (V      : aliased in out View_State;
      C      : UI.Canvas;
      UI_St  : in out State.UI_State;
      Map    : in out Controls.Control_Map;
      Bounds : UI.Rect;
      Damage : UI.Rect;
      Colors : UI.Theme;
      Action : out Host_Action)
   is
      Menu_Rect   : constant UI.Rect :=
        (Bounds.x, Bounds.y, Bounds.w, Natural'Min (MENU_HEIGHT, Bounds.h));
      Body_Bounds : constant UI.Rect :=
        (Bounds.x, Bounds.y + Menu_Rect.h, Bounds.w,
         (if Bounds.h > Menu_Rect.h then Bounds.h - Menu_Rect.h else 0));
      Hol_Def     : constant Combo.Model := Build_Holiday_Combo_Model;
      Menu_Def    : constant Menus.Model := Build_Menu_Model (V);
      Hol_W       : constant Natural := Combo.Preferred_Width (Hol_Def, Min_Width => 148);
      Split_Avail : constant Natural :=
        (if Body_Bounds.w > 2 * Metrics.Space_M then Body_Bounds.w - 2 * Metrics.Space_M else 0);
      Min_Left    : constant Natural := 400;
      Min_Right   : constant Natural := 280;
      Split_Pos   : Natural;
      Is_Narrow   : constant Boolean := Body_Bounds.w < 960;
      Mo_Title    : constant String :=
        CG.Month_Name (V.Model.View_Month) & " " & Int_Img (V.Model.View_Year);
      Sel_D       : constant CG.Calendar_Date := V.Model.Selected_Date;
      Day_Head    : constant String :=
        CG.Weekday_Name (CG.Weekday_Of (Sel_D)) & ", "
        & CG.Month_Short (Sel_D.Month) & " " & Int_Img (Sel_D.Day);
      Day_Sub     : constant String :=
        (if Sel_D = V.Model.Today
         then "Today · " & Int_Img (Sel_D.Year)
         else CG.Format_ISO (Sel_D));
      W_Idx       : constant Natural := M.Weather_For_Date (V.Model, Sel_D);
      W_Hdr       : constant String :=
        (if V.Model.City_Len > 0
         then "Forecast - " & V.Model.City_Name (1 .. V.Model.City_Len)
         else "Forecast");
      Has_Conf    : Boolean := False;
      Has_Over    : Boolean := False;
      Modal_Now   : Boolean;
      Ignored_Scr : Boolean;
   begin
      Action := Action_None;
      V.Last_Bounds := Bounds;

      if not V.Icons_Loaded then
         Load_Icons (V);
      end if;

      --  Pull retained interactions before clearing Map for this frame.
      if V.Add_Modal then
         if BR.Was_Clicked (Map, ID_MODAL_CANCEL) then
            V.Add_Modal := False;
            UI_St.keyboardItem := State.NO_ITEM;
         elsif BR.Was_Clicked (Map, ID_MODAL_OK) then
            declare
               Added : Boolean := False;
            begin
               Commit_New_Event (V, UI_St, Action, Added);
               pragma Unreferenced (Added);
            end;
         end if;
      elsif not Dialogs.Is_Open (V.Help_Dialog) then
         if BR.Pull_Value (Map, ID_SPLIT_MAIN, V.Split_Pos) then
            V.Split_Sized := True;
         end if;
         Ignored_Scr := BR.Pull_Value (Map, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);
         pragma Unreferenced (Ignored_Scr);

         if BR.Was_Clicked (Map, ID_BTN_TODAY) then
            M.Go_Today (V.Model);
         end if;

         --  Check retained Note To-Do checkbox toggles.
         for I in 1 .. Natural'Min (16, V.Day_Todo_Count) loop
            if BR.Was_Clicked (Map, ID_TODO_CHK_BASE + Controls.Control_ID (I - 1)) then
               declare
                  Slot : constant Natural := V.Day_Todo_Slots (I);
               begin
                  if Slot in 1 .. V.Model.Todo_Count then
                     M.Toggle_Todo_Slot (V.Model, Slot);
                     Set_Notice (V, "Updated To-Do status.");
                     Rebuild_Agenda (V);
                     Action := Action_Todo_Toggled;
                  end if;
               end;
            end if;
         end loop;
      end if;

      Controls.Clear (Map);
      Tooltips.Clear (V.Tips);
      UI.Fill_Rect (C, Bounds, Colors.face);
      if Bounds.w < 360 or else Bounds.h < 220 then
         return;
      end if;

      --  Refresh selected day events & Note To-Dos after any state transitions.
      M.Events_For_Date (V.Model, V.Model.Selected_Date, V.Day_Ev_Slots, V.Day_Ev_Count);
      M.Todos_For_Date (V.Model, V.Model.Selected_Date, V.Day_Todo_Slots, V.Day_Todo_Count);
      Has_Conf := Has_Schedule_Conflict (V.Model, V.Day_Ev_Slots, V.Day_Ev_Count);
      Has_Over := Has_Overdue_Todo (V.Model, V.Day_Todo_Slots, V.Day_Todo_Count);

      if not V.Split_Sized and then Split_Avail > 500 then
         V.Split_Pos := (Split_Avail * 68) / 100;
         V.Split_Sized := True;
      end if;
      Split_Pos := V.Split_Pos;
      if Split_Avail > Min_Right + 7 then
         Split_Pos := Natural'Max (Min_Left, Natural'Min (Split_Pos, Split_Avail - Min_Right - 7));
      end if;

      -------------------------------------------------------------------------
      --  Build declarative CuBit.UI.Boxes layout tree
      -------------------------------------------------------------------------
      B.Clear (V.Layout);
      B.Begin_App_Shell (V.Layout, Margin => Metrics.Space_M, Spacing => Metrics.Space_S);

         ----------------------------------------------------------------------
         --  1. Top Machined Alloy Toolbar (single row >=960px, Flow_Row <960px)
         ----------------------------------------------------------------------
         B.Begin_Toolbar (V.Layout, Spacing => Metrics.Space_S);
            if Is_Narrow then
               B.Begin_Flow_Row
                 (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                  Align => B.Align_Center, Width_Growth => B.Fill);
            end if;

            BR.Add_Icon_Button
              (V.Layout, "Prev", ID_BTN_PREV,
               Icon_Slot => Toolbar_Slot (Icon_Arrow_Back),
               Icon_Size => 16);
            BR.Add_Icon_Button
              (V.Layout, "Next", ID_BTN_NEXT,
               Icon_Slot => Toolbar_Slot (Icon_Arrow_Fwd),
               Icon_Size => 16);
            B.Add_Label (V.Layout, Mo_Title, B.Heading_Text);
            BR.Add_Button (V.Layout, "Today", ID_BTN_TODAY, Shortcut => CHORD_TODAY);
            BR.Add_Icon_Button
              (V.Layout, "New Event", ID_BTN_NEW,
               Icon_Slot => Toolbar_Slot (Icon_New_Event),
               Icon_Size => 16,
               Tone      => B.Button_Accent,
               Shortcut  => CHORD_NEW);

            if not Is_Narrow then
               B.Add_Glue (V.Layout);
            end if;

            B.Add_Block
              (V.Layout, ID_HOLIDAY_SLOT,
               B.Fixed_Hint (Hol_W),
               B.Fixed_Hint (Combo.Default_Height));
            B.Add_Segmented
              (V.Layout, "Month|Week|Agenda",
               M.View_Mode'Pos (V.Model.Mode),
               ID_SEG_VIEW);
            B.Add_Context_Help
              (V.Layout, ID_HELP_CAL,
               Title => "Calendar & Local .ics Storage",
               Text  => "Events save in standard RFC 5545 (.ics) format at @home/Calendar/events.ics."
                        & ASCII.LF
                        & "Public holidays follow your Home Locale automatically, or pick a specific "
                        & "region from the Holidays menu. Forecasts sync from Weather and checklists "
                        & "with @due(...) sync from Notes.");

            if Is_Narrow then
               B.End_Box (V.Layout);
            end if;
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  2. Main 2-Pane Split: Calendar View (Left) | Day Inspector (Right)
         ----------------------------------------------------------------------
         B.Begin_Split
           (V.Layout, ID_SPLIT_MAIN,
            Position     => Split_Pos,
            Vertical     => True,
            Min_First    => Min_Left,
            Min_Second   => Min_Right,
            Divider_Size => 7);

            --  2A. Left Calendar Canvas (Month / Week / Agenda)
            B.Add_Block
              (V.Layout, ID_MAIN_CANVAS,
               B.Expand_Hint (Minimum => 360),
               B.Expand_Hint (Minimum => 200),
               Scrolls => True);

            --  2B. Right Scrollable Day Inspector
            B.Begin_Scroll
              (V.Layout, ID_INSPECTOR_SCROLL,
               Scroll_Y     => V.Inspector_Scroll,
               Min_Height   => 180,
               Padding      => Metrics.Space_XS,
               Spacing      => Metrics.Space_S,
               Sunken       => False,
               Width_Growth => B.Fill,
               Height_Growth => B.Fill);

               --  Inspector Hero Header (32px isometric calendar + date; badges ONLY for exceptions)
               B.Begin_Row
                 (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                  Width_Growth => B.Fill);
                  B.Add_Icon (V.Layout, Hero_Slot (Hero_Calendar), Edge => 32);
                  B.Begin_Column (V.Layout, Spacing => 2, Width_Growth => B.Fill);
                     B.Add_Label (V.Layout, Day_Head, B.Heading_Text, Fill => True);
                     B.Begin_Flow_Row
                       (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => 2,
                        Align => B.Align_Center, Width_Growth => B.Fill);
                        B.Add_Label (V.Layout, Day_Sub, B.Muted_Text);
                        if Has_Conf then
                           B.Add_Badge (V.Layout, "Conflict", B.Badge_Danger);
                        end if;
                        if Has_Over then
                           B.Add_Badge (V.Layout, "Overdue", B.Badge_Danger);
                        end if;
                     B.End_Box (V.Layout);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               --  Section 1: Day Forecast (live Weather feed or calm isometric empty state)
               B.Begin_Section (V.Layout, W_Hdr, Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
                  if W_Idx > 0 then
                     declare
                        W  : M.Day_Weather renames V.Model.Forecast (W_Idx);
                        L1 : constant String :=
                          M.Format_Temp_Unit (W.High_C10, V.Model.Use_Metric)
                          & " / " & M.Format_Temp_Unit (W.Low_C10, V.Model.Use_Metric);
                        L2 : constant String :=
                          Int_Img (W.Precip_Pct) & "% · "
                          & M.Format_Wind_Short (W.Wind_Kph10, W.Wind_Deg, V.Model.Use_Metric);
                        Av : constant String :=
                          V.Model.ICAO & " " & V.Model.Flight_Cat (1 .. V.Model.Flight_Cat_Len);
                     begin
                        B.Begin_Row
                          (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                           Width_Growth => B.Fill);
                           B.Add_Block
                             (V.Layout, ID_WEATHER_ICON,
                              B.Fixed_Hint (Calendar_Icons.Card_Edge),
                              B.Fixed_Hint (Calendar_Icons.Card_Edge));
                           B.Begin_Column (V.Layout, Spacing => 2, Width_Growth => B.Fill);
                              B.Add_Label (V.Layout, W.Cond (1 .. W.Cond_Len), B.Heading_Text, Fill => True);
                              B.Add_Label (V.Layout, Av, B.Muted_Text, Fill => True);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);

                        B.Begin_Form (V.Layout, Row_Spacing => 4, Label_Gap => Metrics.Space_M);
                           B.Begin_Form_Row (V.Layout, "Hi / Lo", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, L1, B.Body_Text, Fill => True);
                           B.End_Box (V.Layout);
                           B.Begin_Form_Row (V.Layout, "Precip", Label_Style => B.Muted_Text);
                              B.Add_Label (V.Layout, L2, B.Body_Text, Fill => True);
                           B.End_Box (V.Layout);
                        B.End_Box (V.Layout);
                     end;
                  else
                     B.Begin_Row
                       (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                        Width_Growth => B.Fill);
                        B.Add_Icon (V.Layout, Hero_Slot (Hero_Weather), Edge => 32);
                        B.Add_Wrapping_Label
                          (V.Layout,
                           (if V.Model.Forecast_Count = 0
                            then "No 7-day forecast cached. Open Weather to sync."
                            else "Forecast covers the next 7 days."),
                           B.Muted_Text);
                     B.End_Box (V.Layout);
                  end if;
               B.End_Box (V.Layout);

               --  Section 2: Schedule (event list + aligned selected event inspector + actions)
               B.Begin_Section
                 (V.Layout, "Schedule (" & Int_Img (V.Day_Ev_Count) & ")",
                  Padding => Metrics.Space_S, Spacing => Metrics.Space_S);
                  if V.Day_Ev_Count = 0 then
                     B.Begin_Row
                       (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                        Width_Growth => B.Fill);
                        B.Add_Icon (V.Layout, Empty_Slot (Empty_Schedule), Edge => 24);
                        B.Add_Wrapping_Label
                          (V.Layout, "No events scheduled for this day.", B.Muted_Text);
                     B.End_Box (V.Layout);
                  else
                     declare
                        List_H : constant Natural := Natural'Min (196, V.Day_Ev_Count * 46 + 8);
                        Sel_Slot : Natural := 0;
                     begin
                        B.Add_Block
                          (V.Layout, ID_SCHED_SURF,
                           B.Expand_Hint (Minimum => 160),
                           B.Fixed_Hint (List_H));

                        for I in 1 .. V.Day_Ev_Count loop
                           if V.Model.Events (V.Day_Ev_Slots (I)).Id = V.Model.Selected_Ev_Id then
                              Sel_Slot := V.Day_Ev_Slots (I);
                              exit;
                           end if;
                        end loop;

                        if Sel_Slot > 0 then
                           declare
                              E : M.Calendar_Event renames V.Model.Events (Sel_Slot);
                              Time_S : constant String :=
                                (if E.All_Day then "All Day"
                                 else M.Format_Time (E.Start_Min) & " - " & M.Format_Time (E.End_Min));
                           begin
                              B.Add_Separator (V.Layout);
                              B.Begin_Form (V.Layout, Row_Spacing => 4, Label_Gap => Metrics.Space_M);
                                 B.Begin_Form_Row (V.Layout, "Time", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, Time_S, B.Body_Text, Fill => True);
                                 B.End_Box (V.Layout);
                                 B.Begin_Form_Row (V.Layout, "Type", Label_Style => B.Muted_Text);
                                    B.Add_Label (V.Layout, M.Category_Label (E.Category), B.Body_Text, Fill => True);
                                 B.End_Box (V.Layout);
                                 if E.Loc_Len > 0 then
                                    B.Begin_Form_Row (V.Layout, "Where", Label_Style => B.Muted_Text);
                                       B.Add_Label (V.Layout, E.Location (1 .. E.Loc_Len), B.Body_Text, Fill => True);
                                    B.End_Box (V.Layout);
                                 end if;
                                 if E.Recurrence /= M.Recur_None then
                                    B.Begin_Form_Row (V.Layout, "Repeat", Label_Style => B.Muted_Text);
                                       B.Add_Label (V.Layout, Recurrence_Label (E.Recurrence), B.Body_Text, Fill => True);
                                    B.End_Box (V.Layout);
                                 end if;
                              B.End_Box (V.Layout);
                           end;
                        end if;
                     end;
                  end if;

                  B.Begin_Flow_Row
                    (V.Layout, Spacing => Metrics.Space_S, Row_Spacing => Metrics.Space_XS,
                     Align => B.Align_Center, Width_Growth => B.Fill);
                     BR.Add_Icon_Button
                       (V.Layout, "Add", ID_BTN_SIDE_ADD,
                        Icon_Slot => Toolbar_Slot (Icon_New_Event),
                        Icon_Size => 16);
                     BR.Add_Icon_Button
                       (V.Layout, "Delete", ID_BTN_SIDE_DEL,
                        Icon_Slot => Toolbar_Slot (Icon_Trash),
                        Icon_Size => 16,
                        Tone      => B.Button_Danger,
                        Enabled   => V.Model.Selected_Ev_Id > 0);
                     BR.Add_Icon_Button
                       (V.Layout, "Export .ics", ID_BTN_SIDE_EXP,
                        Icon_Slot => Toolbar_Slot (Icon_Export),
                        Icon_Size => 16);
                  B.End_Box (V.Layout);
               B.End_Box (V.Layout);

               --  Section 3: Due To-Dos from Notes (clickable 3D checkboxes + contextual help)
               B.Begin_Section
                 (V.Layout, "Note To-Dos (" & Int_Img (V.Day_Todo_Count) & ")",
                  Padding => Metrics.Space_S, Spacing => Metrics.Space_XS);
                  B.Begin_Row
                    (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                     Width_Growth => B.Fill);
                     B.Add_Label
                       (V.Layout,
                        (if V.Model.Notes_Synced then "Live from Notes"
                         else "Connects when Notes runs"),
                        B.Muted_Text, Fill => True);
                     B.Add_Context_Help
                       (V.Layout, ID_HELP_NOTES,
                        Title => "Notes @due(...) Sync",
                        Text  => "Checklist items in Notes tagged with @due(...) appear here automatically."
                                 & ASCII.LF
                                 & "Check off a task in Calendar to update Notes over com.cubit-os.notes.todos. "
                                 & "Use @due(today), @due(tomorrow), or @due(YYYY-MM-DD) inside any note.");
                  B.End_Box (V.Layout);

                  if V.Day_Todo_Count = 0 then
                     B.Begin_Row
                       (V.Layout, Spacing => Metrics.Space_S, Align => B.Align_Center,
                        Width_Growth => B.Fill);
                        B.Add_Icon (V.Layout, Empty_Slot (Empty_Notes), Edge => 24);
                        B.Add_Wrapping_Label
                          (V.Layout, "No Note To-Dos due on this date.", B.Muted_Text);
                     B.End_Box (V.Layout);
                  else
                     for I in 1 .. Natural'Min (16, V.Day_Todo_Count) loop
                        declare
                           T : M.Synced_Todo renames V.Model.Todos (V.Day_Todo_Slots (I));
                        begin
                           B.Add_Checkbox
                             (V.Layout, T.Text (1 .. T.Text_Len),
                              Checked => T.Checked,
                              Id      => ID_TODO_CHK_BASE + Controls.Control_ID (I - 1));
                        end;
                     end loop;
                  end if;
               B.End_Box (V.Layout);

            B.End_Box (V.Layout);
         B.End_Box (V.Layout);

         ----------------------------------------------------------------------
         --  3. Quiet Status Bar
         ----------------------------------------------------------------------
         B.Add_Status_Bar (V.Layout, ID_STATUS_BAR);
      B.End_Box (V.Layout);

      B.Arrange (V.Layout, Body_Bounds);
      BR.Clamp_Scroll (V.Layout, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);
      V.Inspector_Rect := B.Bounds (V.Layout, ID_INSPECTOR_SCROLL);

      -------------------------------------------------------------------------
      --  Paint arranged tree & custom blocks
      -------------------------------------------------------------------------
      Modal_Now := Modal_Open (V);
      declare
         Extras  : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Access,
            Badges           => null,
            Tips             => V.Tips'Unchecked_Access,
            Dialog           => V.Help_Dialog'Unchecked_Access,
            Help_Art         => V.Help_Art'Unchecked_Access,
            Full_Bounds      => Bounds,
            Activate_Help_ID => V.Activate_Help_ID,
            others => <>);
         Idle_St : State.UI_State;
      begin
         Current_View := V'Unchecked_Access;
         if Modal_Now then
            BR.Draw (C, Idle_St, Map, V.Layout, Colors, Bounds,
                     Retained_Input => True, Extras => Extras);
         else
            BR.Draw (C, UI_St, Map, V.Layout, Colors, Bounds,
                     Retained_Input => True, Extras => Extras);
         end if;
         Current_View := null;
         V.Activate_Help_ID := Controls.NO_CONTROL;
      end;

      --  Handle immediate-mode activations from Boxes.Render (Icon_Button & Segmented).
      if not Modal_Now then
         if BR.Activated (V.Layout, ID_BTN_PREV) then
            M.Step_Period (V.Model, -1);
            State.Request_Followup_Render (UI_St);
         elsif BR.Activated (V.Layout, ID_BTN_NEXT) then
            M.Step_Period (V.Model, 1);
            State.Request_Followup_Render (UI_St);
         elsif BR.Activated (V.Layout, ID_BTN_NEW) or else BR.Activated (V.Layout, ID_BTN_SIDE_ADD) then
            Open_Add_Modal (V, UI_St);
            Modal_Now := True;
         elsif BR.Activated (V.Layout, ID_BTN_SIDE_DEL) and then V.Model.Selected_Ev_Id > 0 then
            declare
               Del_Ok : Boolean := False;
            begin
               M.Delete_Event (V.Model, V.Model.Selected_Ev_Id, Del_Ok);
               if Del_Ok then
                  Set_Notice (V, "Deleted event.");
                  Rebuild_Agenda (V);
                  Action := Action_Events_Changed;
               end if;
            end;
            State.Request_Followup_Render (UI_St);
         elsif BR.Activated (V.Layout, ID_BTN_SIDE_EXP) then
            Set_Notice (V, "Exported RFC 5545 .ics snapshot.");
            Action := Action_Export_ICS;
         elsif BR.Activated (V.Layout, ID_SEG_VIEW) then
            declare
               Idx : constant Natural := BR.Value_Of (V.Layout, ID_SEG_VIEW);
            begin
               if Idx <= M.View_Mode'Pos (M.View_Mode'Last) then
                  M.Set_Mode (V.Model, M.View_Mode'Val (Idx));
               end if;
            end;
         end if;
      end if;

      --  2A. Paint Left Calendar Canvas inside its arranged Block.
      declare
         Left_R  : constant UI.Rect := B.Bounds (V.Layout, ID_MAIN_CANVAS);
         Idle_St : State.UI_State;
      begin
         case V.Model.Mode is
            when M.Mode_Month =>
               declare
                  procedure Draw_Cell_Content
                    (Cell_C       : UI.Canvas;
                     Date         : CG.Calendar_Date;
                     In_Month     : Boolean;
                     Is_Today     : Boolean;
                     Is_Selected  : Boolean;
                     Header_Right : UI.Rect;
                     Body_Rect    : UI.Rect;
                     Th           : UI.Theme)
                  is
                     pragma Unreferenced (In_Month, Is_Today, Is_Selected);
                     W_Cell   : constant Natural := M.Weather_For_Date (V.Model, Date);
                     Ev_Slots : M.Slot_List;
                     Ev_Cnt   : Natural;
                     Td_Slots : M.Slot_List;
                     Td_Cnt   : Natural;
                     Cur_Y    : Natural := Body_Rect.y;
                     Pill_H   : constant Natural := 18;
                     Drawn    : Natural := 0;
                     Total    : Natural;
                  begin
                     if W_Cell > 0 and then Header_Right.w >= 40 then
                        declare
                           W  : M.Day_Weather renames V.Model.Forecast (W_Cell);
                           TS : constant String :=
                             M.Format_Temp_Short (W.High_C10, V.Model.Use_Metric)
                             & "/" & M.Format_Temp_Short (W.Low_C10, V.Model.Use_Metric);
                           TW : constant Natural := UI.UI_Text_Width (TS);
                           TX : constant Natural :=
                             (if Header_Right.x + Header_Right.w > TW
                              then Header_Right.x + Header_Right.w - TW
                              else Header_Right.x);
                        begin
                           UI.Draw_UI_Text_Transparent (Cell_C, TX, Header_Right.y + 2, TS, Th.muted);
                           if TX >= Header_Right.x + 16 then
                              Calendar_Icons.Draw_Cell_Icon (Cell_C, V.Icons, TX - 18, Header_Right.y + 2, W.Icon);
                           end if;
                        end;
                     end if;

                     M.Events_For_Date (V.Model, Date, Ev_Slots, Ev_Cnt);
                     M.Todos_For_Date (V.Model, Date, Td_Slots, Td_Cnt);
                     Total := Ev_Cnt + Td_Cnt;

                     for I in 1 .. Ev_Cnt loop
                        exit when Cur_Y + Pill_H > Body_Rect.y + Body_Rect.h;
                        declare
                           E    : M.Calendar_Event renames V.Model.Events (Ev_Slots (I));
                           Acc  : constant UI.Color := Category_Accent (E.Category);
                           BG   : constant UI.Color := UI.Blend (Acc, Th.field, 36);
                           BR_C : constant UI.Color := UI.Blend (Acc, Th.field, 110);
                           Lbl  : constant String :=
                             (if E.All_Day then E.Title (1 .. E.Title_Len)
                              else M.Format_Time (E.Start_Min) & " " & E.Title (1 .. E.Title_Len));
                        begin
                           Draw_Cell_Pill
                             (Cell_C, (Body_Rect.x, Cur_Y, Body_Rect.w, Pill_H),
                              BG, BR_C, Acc, Lbl, Th.text);
                           Cur_Y := Cur_Y + Pill_H + 3;
                           Drawn := Drawn + 1;
                        end;
                     end loop;

                     for I in 1 .. Td_Cnt loop
                        exit when Cur_Y + Pill_H > Body_Rect.y + Body_Rect.h;
                        declare
                           T : M.Synced_Todo renames V.Model.Todos (Td_Slots (I));
                        begin
                           Draw_Cell_Pill
                             (Cell_C, (Body_Rect.x, Cur_Y, Body_Rect.w, Pill_H),
                              BG => Todo_Pill_BG (Th),
                              Border => Todo_Pill_Border (Th),
                              Stripe => 16#B8860B#,
                              Text => T.Text (1 .. T.Text_Len),
                              Text_Color => (if T.Checked then Th.muted else Th.text),
                              Is_Todo => True, Checked => T.Checked);
                           Cur_Y := Cur_Y + Pill_H + 3;
                           Drawn := Drawn + 1;
                        end;
                     end loop;

                     if Total > Drawn and then Cur_Y + 14 <= Body_Rect.y + Body_Rect.h then
                        UI.Draw_UI_Text_Transparent
                          (Cell_C, Body_Rect.x + 4, Cur_Y,
                           "+" & Int_Img (Total - Drawn) & " more", Th.muted);
                     end if;
                  end Draw_Cell_Content;

                  procedure Draw_Cal is new CG.Draw_Month (Draw_Cell_Content);
               begin
                  Draw_Cal
                    (C, Map, ID_GRID_SURF, Left_R, Colors,
                     V.Model.View_Year, V.Model.View_Month,
                     V.Model.Today, V.Model.Selected_Date,
                     V.Has_Hover, V.Hovered_Date,
                     Focused => (not Modal_Now
                                 and then UI_St.keyboardItem = State.Widget_ID (ID_GRID_SURF)),
                     Layout  => V.Grid_Layout);
               end;

            when M.Mode_Week =>
               Draw_Week_View (V, C, Map, Left_R, Colors);

            when M.Mode_Agenda =>
               if Modal_Now then
                  Draw_Agenda_View (V, C, Idle_St, Map, Left_R, Bounds, Colors);
               else
                  Draw_Agenda_View (V, C, UI_St, Map, Left_R, Bounds, Colors);
               end if;
         end case;
      end;

      --  2B. Custom CVIF weather card icon & clickable Schedule cards inside Inspector.
      if W_Idx > 0 then
         declare
            WR : constant UI.Rect := B.Bounds (V.Layout, ID_WEATHER_ICON);
         begin
            if not UI.Is_Empty (WR) then
               Calendar_Icons.Draw_Card_Icon
                 (BR.Clipped_Canvas (C, V.Layout, ID_WEATHER_ICON),
                  V.Icons, WR.x, WR.y, V.Model.Forecast (W_Idx).Icon);
            end if;
         end;
      end if;

      if V.Day_Ev_Count > 0 then
         Draw_Schedule_Cards (V, C, Map, B.Bounds (V.Layout, ID_SCHED_SURF), Colors);
      else
         V.Schedule_Rect := (others => 0);
      end if;

      --  3. Quiet Status Bar with raised 3D shortcut keycaps.
      declare
         Line    : SL.Line;
         Lead_S  : constant String :=
           (if V.Notice_Len > 0 then V.Notice_Buf (1 .. V.Notice_Len) else "");
         Right_S : constant String :=
           Int_Img (V.Model.Event_Count)
           & (if V.Model.Event_Count = 1 then " event · " else " events · ")
           & Int_Img (V.Model.Open_Todos)
           & (if V.Model.Open_Todos = 1 then " open to-do" else " open to-dos");
      begin
         SL.Clear (Line);
         SL.Add_Hint (Line, CHORD_NEW,    "New");
         SL.Add_Hint (Line, CHORD_TODAY,  "Today");
         SL.Add_Hint (Line, CHORD_MONTH,  "Month");
         SL.Add_Hint (Line, CHORD_WEEK,   "Week");
         SL.Add_Hint (Line, CHORD_AGENDA, "Agenda");
         SL.Draw (C, B.Bounds (V.Layout, ID_STATUS_BAR), Colors, Lead_S, Line, Right_S);
      end;

      --  4. Holiday Combo & Top Menu Bar (drawn after content so popups layer cleanly).
      declare
         Hol_R : constant UI.Rect := B.Bounds (V.Layout, ID_HOLIDAY_SLOT);
      begin
         if not UI.Is_Empty (Hol_R) then
            Combo.Sync_Selection
              (V.Holiday_Combo, Hol_Def, M.Holiday_Pref'Pos (V.Model.Holiday_Setting) + 1);
            Combo.Draw
              (C, Map, V.Holiday_Combo, Hol_Def, ID_HOLIDAY_COMBO, Hol_R, Colors,
               Focused => (not Modal_Now
                           and then UI_St.keyboardItem = State.Widget_ID (ID_HOLIDAY_COMBO)),
               Tips    => V.Tips'Unchecked_Access);
         end if;
      end;

      Menus.Draw
        (C, Map, V.Menu_State, Menu_Def, ID_MENU_BASE, Menu_Rect, Colors,
         Popup_Width => Menus.Required_Width (Menu_Def));

      --  5. Modals & Tooltips (clear Map before open modals for clean Audit_Layout).
      if V.Add_Modal then
         declare
            Modal_Act : Host_Action;
         begin
            Render_Add_Modal (V, C, UI_St, Map, Bounds, Colors, Modal_Act);
            if Modal_Act /= Action_None then
               Action := Modal_Act;
            end if;
         end;
      elsif Dialogs.Is_Open (V.Help_Dialog) then
         Controls.Clear (Map);
         Dialogs.Draw (C, V.Help_Dialog, Bounds, Colors, V.Pointer_X, V.Pointer_Y);
      else
         Tooltips.Draw (C, V.Tip, V.Tips, Bounds, Colors);
      end if;

      pragma Unreferenced (Damage);
   end Render;

   ---------------------------------------------------------------------------
   --  Keyboard, Text, Pointer, Wheel & Tooltip Handling
   ---------------------------------------------------------------------------
   procedure Handle_Key
     (V       : in out View_State;
      Pressed : CuBit.Keys.Chord;
      UI_St   : in out State.UI_State;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      K         : constant Keys.Key := Pressed.Pressed;
      Has_Shift : constant Boolean := Pressed.Modifiers (Keys.Shift);
      Tip_Dmg   : UI.Rect;
   begin
      Changed := False;
      Action := Action_None;
      Tooltips.Dismiss (V.Tip, Tip_Dmg);
      pragma Unreferenced (Tip_Dmg);

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Key (V.Help_Dialog, Pressed, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
            end if;
            Changed := True;
            return;
         end;
      end if;

      if V.Add_Modal then
         if K = Keys.Escape then
            V.Add_Modal := False;
            UI_St.keyboardItem := State.NO_ITEM;
            Changed := True;
            return;
         elsif K = Keys.Tab then
            V.Add_Focus := (if V.Add_Focus = MF_Title then MF_Time else MF_Title);
            Changed := True;
            return;
         elsif K = Keys.Enter then
            declare
               Added : Boolean := False;
            begin
               Commit_New_Event (V, UI_St, Action, Added);
               Changed := Added;
            end;
            return;
         else
            declare
               Ed : Boolean := False;
            begin
               if V.Add_Focus = MF_Title then
                  case K is
                     when Keys.Backspace => Title_Edits.Backspace (V.Title_Edit, Ed); Changed := Ed;
                     when Keys.Delete    => Title_Edits.Delete_Forward (V.Title_Edit, Ed); Changed := Ed;
                     when Keys.Left      => Title_Edits.Move (V.Title_Edit, Title_Edits.Move_Left, Has_Shift); Changed := True;
                     when Keys.Right     => Title_Edits.Move (V.Title_Edit, Title_Edits.Move_Right, Has_Shift); Changed := True;
                     when others         => null;
                  end case;
               else
                  case K is
                     when Keys.Backspace => Time_Edits.Backspace (V.Time_Edit, Ed); Changed := Ed;
                     when Keys.Delete    => Time_Edits.Delete_Forward (V.Time_Edit, Ed); Changed := Ed;
                     when Keys.Left      => Time_Edits.Move (V.Time_Edit, Time_Edits.Move_Left, Has_Shift); Changed := True;
                     when Keys.Right     => Time_Edits.Move (V.Time_Edit, Time_Edits.Move_Right, Has_Shift); Changed := True;
                     when others         => null;
                  end case;
               end if;
            end;
            return;
         end if;
      end if;

      if Combo.Is_Open (V.Holiday_Combo) then
         declare
            Def   : constant Combo.Model := Build_Holiday_Combo_Model;
            C_Chg : Boolean := False;
            C_Hnd : Boolean := False;
            CK    : Combo.Key := Combo.Cancel;
         begin
            case K is
               when Keys.Up     => CK := Combo.Up;
               when Keys.Down   => CK := Combo.Down;
               when Keys.Enter  => CK := Combo.Commit;
               when Keys.Escape => CK := Combo.Cancel;
               when others      => return;
            end case;
            Combo.Handle_Key (V.Holiday_Combo, Def, CK, C_Chg, C_Hnd);
            if C_Chg and then Combo.Selection (V.Holiday_Combo) in 1 .. 7 then
               declare
                  H_Chg : Boolean := False;
               begin
                  M.Set_Holiday_Pref
                    (V.Model, M.Holiday_Pref'Val (Combo.Selection (V.Holiday_Combo) - 1), H_Chg);
                  if H_Chg then
                     Rebuild_Agenda (V);
                     Action := Action_Holiday_Changed;
                  end if;
               end;
            end if;
            Changed := C_Hnd;
            return;
         end;
      end if;

      if Pressed.Modifiers (Keys.Ctrl) and then not Pressed.Modifiers (Keys.Alt)
        and then not Pressed.Modifiers (Keys.Shift) and then K = Keys.Q
      then
         Action := Action_Close;
         Changed := True;
         return;
      end if;

      declare
         Menu_Def : constant Menus.Model := Build_Menu_Model (V);
         Cmd      : Natural := 0;
         M_Hand   : Boolean := False;
      begin
         Menus.Handle_Chord (V.Menu_State, Menu_Def, Pressed, Cmd, M_Hand);
         if M_Hand then
            case Cmd is
               when CMD_NEW_EV => Open_Add_Modal (V, UI_St);
               when CMD_EXPORT => Set_Notice (V, "Exported .ics calendar."); Action := Action_Export_ICS;
               when CMD_CLOSE  => Action := Action_Close;
               when CMD_TODAY  => M.Go_Today (V.Model);
               when CMD_MONTH  => M.Set_Mode (V.Model, M.Mode_Month);
               when CMD_WEEK   => M.Set_Mode (V.Model, M.Mode_Week);
               when CMD_AGENDA => M.Set_Mode (V.Model, M.Mode_Agenda);
               when others     => null;
            end case;
            Changed := True;
            return;
         end if;
      end;

      case K is
         when Keys.T =>
            M.Go_Today (V.Model);
            Changed := True;
         when Keys.N =>
            Open_Add_Modal (V, UI_St);
            Changed := True;
         when Keys.M =>
            M.Set_Mode (V.Model, M.Mode_Month);
            Changed := True;
         when Keys.W =>
            M.Set_Mode (V.Model, M.Mode_Week);
            Changed := True;
         when Keys.A =>
            M.Set_Mode (V.Model, M.Mode_Agenda);
            Changed := True;
         when Keys.Left_Bracket =>
            M.Step_Period (V.Model, -1);
            Changed := True;
         when Keys.Right_Bracket =>
            M.Step_Period (V.Model, 1);
            Changed := True;
         when others =>
            declare
               New_D  : CG.Calendar_Date := V.Model.Selected_Date;
               Nav_Ok : Boolean := False;
            begin
               CG.Handle_Key (New_D, Pressed, Nav_Ok);
               if Nav_Ok then
                  M.Select_Date (V.Model, New_D);
                  Changed := True;
               end if;
            end;
      end case;
   end Handle_Key;

   procedure Handle_Text
     (V       : in out View_State;
      Text    : String;
      Changed : out Boolean;
      Action  : out Host_Action)
   is
      Ins : Boolean := False;
   begin
      Changed := False;
      Action := Action_None;
      if V.Add_Modal and then Text'Length > 0 then
         if V.Add_Focus = MF_Title then
            Title_Edits.Insert (V.Title_Edit, Text, Ins);
         else
            Time_Edits.Insert (V.Time_Edit, Text, Ins);
         end if;
         Changed := Ins;
      end if;
   end Handle_Text;

   procedure Handle_Pointer
     (V        : in out View_State;
      Map      : in out Controls.Control_Map;
      UI_St    : in out State.UI_State;
      Action_P : Controls.Pointer_Action;
      X, Y     : Natural;
      Consumed : out Boolean;
      Changed  : out Boolean;
      Action   : out Host_Action)
   is
      Hit_D   : CG.Calendar_Date;
      Valid   : Boolean := False;
      Tip_Dmg : UI.Rect;
   begin
      Consumed := False;
      Changed := False;
      Action := Action_None;
      V.Pointer_X := X;
      V.Pointer_Y := Y;

      if Action_P = Controls.Pointer_Press then
         Tooltips.Dismiss (V.Tip, Tip_Dmg);
         pragma Unreferenced (Tip_Dmg);
      end if;

      if Dialogs.Is_Open (V.Help_Dialog) then
         declare
            Ans : Dialogs.Answer;
         begin
            Dialogs.Handle_Pointer (V.Help_Dialog, Action_P, X, Y, Ans);
            if Ans /= Dialogs.No_Answer then
               Dialogs.Close (V.Help_Dialog);
            end if;
            Consumed := True;
            Changed := True;
            return;
         end;
      end if;

      if V.Add_Modal then
         if Action_P = Controls.Pointer_Press then
            declare
               Target : constant Controls.Control_ID := Controls.Hit (Map, X, Y);
            begin
               if Target = ID_MODAL_TITLE then
                  V.Add_Focus := MF_Title;
                  UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TITLE);
                  Consumed := True;
                  Changed := True;
               elsif Target = ID_MODAL_TIME then
                  V.Add_Focus := MF_Time;
                  UI_St.keyboardItem := State.Widget_ID (ID_MODAL_TIME);
                  Consumed := True;
                  Changed := True;
               end if;
            end;
         end if;
         return;
      end if;

      declare
         Target : constant Controls.Control_ID := Controls.Hit (Map, X, Y);
      begin
         if Action_P = Controls.Pointer_Release
           and then (Target = ID_HELP_CAL or else Target = ID_HELP_NOTES)
         then
            V.Activate_Help_ID := Target;
            Consumed := True;
            Changed := True;
            return;
         end if;

         if Menus.Is_Open (V.Menu_State) or else Menus.Is_Menu_Control (ID_MENU_BASE, Target) then
            declare
               Menu_Def : constant Menus.Model := Build_Menu_Model (V);
               Cmd      : Natural := 0;
               M_Hand   : Boolean := False;
            begin
               Menus.Handle_Pointer
                 (V.Menu_State, Menu_Def, Map, ID_MENU_BASE, Target, Action_P, Cmd, M_Hand);
               if M_Hand then
                  case Cmd is
                     when CMD_NEW_EV => Open_Add_Modal (V, UI_St);
                     when CMD_EXPORT => Set_Notice (V, "Exported .ics calendar."); Action := Action_Export_ICS;
                     when CMD_CLOSE  => Action := Action_Close;
                     when CMD_TODAY  => M.Go_Today (V.Model);
                     when CMD_MONTH  => M.Set_Mode (V.Model, M.Mode_Month);
                     when CMD_WEEK   => M.Set_Mode (V.Model, M.Mode_Week);
                     when CMD_AGENDA => M.Set_Mode (V.Model, M.Mode_Agenda);
                     when others     => null;
                  end case;
                  Consumed := True;
                  Changed := True;
                  return;
               end if;
            end;
         end if;

         if Combo.Is_Open (V.Holiday_Combo) or else Combo.Is_Combo_Control (ID_HOLIDAY_COMBO, Target) then
            declare
               Def   : constant Combo.Model := Build_Holiday_Combo_Model;
               C_Chg : Boolean := False;
               C_Hnd : Boolean := False;
            begin
               Combo.Handle_Pointer
                 (V.Holiday_Combo, Def, Map, ID_HOLIDAY_COMBO, Target, Action_P, C_Chg, C_Hnd);
               if C_Chg and then Combo.Selection (V.Holiday_Combo) in 1 .. 7 then
                  declare
                     H_Chg : Boolean := False;
                  begin
                     M.Set_Holiday_Pref
                       (V.Model, M.Holiday_Pref'Val (Combo.Selection (V.Holiday_Combo) - 1), H_Chg);
                     if H_Chg then
                        Rebuild_Agenda (V);
                        Action := Action_Holiday_Changed;
                     end if;
                  end;
               end if;
               if C_Hnd then
                  Consumed := True;
                  Changed := True;
                  return;
               end if;
            end;
         end if;
      end;

      --  Month grid click & hover via CuBit.UI.Calendar_Grids.Hit_Test.
      if V.Model.Mode = M.Mode_Month then
         CG.Hit_Test (V.Grid_Layout, X, Y, Hit_D, Valid);
         if Valid then
            if Action_P = Controls.Pointer_Press then
               M.Select_Date (V.Model, Hit_D);
               UI_St.keyboardItem := State.Widget_ID (ID_GRID_SURF);
               Changed := True;
               Consumed := True;
            elsif not V.Has_Hover or else V.Hovered_Date /= Hit_D then
               V.Has_Hover := True;
               V.Hovered_Date := Hit_D;
               Changed := True;
            end if;
         elsif V.Has_Hover and then Action_P = Controls.Pointer_Move then
            V.Has_Hover := False;
            Changed := True;
         end if;
      elsif V.Model.Mode = M.Mode_Week and then Action_P = Controls.Pointer_Press
        and then Point_In (V.Week_Rect, X, Y)
      then
         declare
            Col : constant CG.Weekday :=
              CG.Weekday'Min (6, ((X - V.Week_Rect.x) * 7) / V.Week_Rect.w);
         begin
            M.Select_Date (V.Model, CG.Add_Days (V.Week_Start, Col));
            Changed := True;
            Consumed := True;
         end;
      elsif V.Model.Mode = M.Mode_Agenda and then Point_In (V.Agenda_Rows_R, X, Y) then
         declare
            Row_Hit : constant Natural := 1 + (Y - V.Agenda_Rows_R.y) / ROW_HEIGHT;
         begin
            if Row_Hit in 1 .. V.Agenda_Count then
               if Action_P = Controls.Pointer_Press then
                  V.Agenda_Sel := Row_Hit;
                  M.Select_Date (V.Model, V.Agenda_Items (Row_Hit).Date);
                  Changed := True;
                  Consumed := True;
               elsif Row_Hit /= V.Agenda_Hover then
                  V.Agenda_Hover := Row_Hit;
                  Changed := True;
               end if;
            end if;
         end;
      end if;

      --  Schedule sidebar event click selection.
      if Action_P = Controls.Pointer_Press and then Point_In (V.Schedule_Rect, X, Y) then
         declare
            Idx : constant Natural := 1 + (Y - V.Schedule_Rect.y) / 46;
         begin
            if Idx in 1 .. V.Day_Ev_Count then
               V.Model.Selected_Ev_Id := V.Model.Events (V.Day_Ev_Slots (Idx)).Id;
               Changed := True;
               Consumed := True;
            end if;
         end;
      end if;
   end Handle_Pointer;

   procedure Handle_Wheel
     (V       : in out View_State;
      X, Y    : Natural;
      Delta_Y : Integer;
      Changed : out Boolean)
   is
      Step : constant Natural := 3 * Metrics.Default_Row_Height;
      Old  : constant Natural := V.Inspector_Scroll;
   begin
      Changed := False;
      if Modal_Open (V) then
         return;
      end if;
      if Point_In (V.Inspector_Rect, X, Y) then
         if Delta_Y > 0 then
            V.Inspector_Scroll := V.Inspector_Scroll + Step;
         elsif Delta_Y < 0 then
            V.Inspector_Scroll := (if V.Inspector_Scroll > Step then V.Inspector_Scroll - Step else 0);
         end if;
         BR.Clamp_Scroll (V.Layout, ID_INSPECTOR_SCROLL, V.Inspector_Scroll);
         Changed := V.Inspector_Scroll /= Old;
      end if;
   end Handle_Wheel;

   procedure Pointer_Moved
     (V      : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      V.Pointer_X := X;
      V.Pointer_Y := Y;
      if Modal_Open (V) then
         Damage := (others => 0);
         return;
      end if;
      Tooltips.Pointer_At (V.Tip, V.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Moved;

   function Next_Tooltip_Deadline (V : View_State) return Unsigned_64 is
     (Tooltips.Next_Deadline (V.Tip));

   procedure Tick_Tooltip
     (V      : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out UI.Rect)
   is
   begin
      Tooltips.Tick (V.Tip, V.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (V : in out View_State; Damage : out UI.Rect) is
   begin
      Tooltips.Dismiss (V.Tip, Damage);
   end Dismiss_Tooltip;
end Calendar_View;
