------------------------------------------------------------------------------
--  CuBit UI-066 Chaos, Resize, Lifecycle, Focus & Geometry Fuzz Suite
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Linux-hosted verification for UI-066.1–UI-066.7 (distinguished from live
--  CuBit QEMU tests in tests/headless/run.sh).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Events;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Focus;
with CuBit.UI.Icons;
with CuBit.UI.Input;
with CuBit.UI.Multiline_Edits;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Test_Audit;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

procedure UI_Fuzz is
   package B   renames CuBit.UI.Boxes;
   package BE  renames CuBit.UI.Boxes.Events;
   package BR  renames CuBit.UI.Boxes.Render;
   package Ctl renames CuBit.UI.Controls;
   package Ed  renames CuBit.UI.Editor;
   package Foc renames CuBit.UI.Focus;
   package Inp renames CuBit.UI.Input;
   package K   renames CuBit.Keys;
   package M   renames CuBit.UI_Metrics;
   package MEd renames CuBit.UI.Multiline_Edits;
   package Tab renames CuBit.UI.Tables;
   package W   renames CuBit.UI.Widgets;

   use type BE.Semantic_Kind;
   use type CuBit.UI.Rect;
   use type Ctl.Group_Tag;
   use type Ctl.Key_Index;
   use type Ctl.Widget_Key;
   use type Tab.Sort_Order;

   Checks : Natural := 0;

   procedure Assert (Cond : Boolean; Msg : String) is
   begin
      if not Cond then
         Put_Line ("FAIL ui-fuzz: " & Msg);
         raise Program_Error with Msg;
      end if;
      Checks := Checks + 1;
   end Assert;

   --  Offscreen pixel canvas for hosted rendering
   Canvas_W : constant := 1_024;
   Canvas_H : constant := 768;
   type Pixel_Buf is array (0 .. Canvas_W * Canvas_H - 1) of Unsigned_32;
   type Pixel_Buf_Access is access Pixel_Buf;
   Pixels : constant Pixel_Buf_Access := new Pixel_Buf'(others => 0);

   function Make_Canvas (W, H : Natural) return CuBit.UI.Canvas is
      CW : constant Natural := Natural'Min (W, Canvas_W);
      CH : constant Natural := Natural'Min (H, Canvas_H);
   begin
      return
        (addr   => Pixels (0)'Address,
         width  => CW,
         height => CH,
         pitch  => Canvas_W * 4,
         others => <>);
   end Make_Canvas;

   --  Mock in-memory clipboard for testing Ctrl+C/X/V
   Clip_Data : String (1 .. 512) := [others => ' '];
   Clip_Len  : Natural := 0;

   procedure Mock_Copy (Text : String) is
      N : constant Natural := Natural'Min (Text'Length, Clip_Data'Length);
   begin
      Clip_Data := [others => ' '];
      if N > 0 then
         Clip_Data (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
      Clip_Len := N;
   end Mock_Copy;

   procedure Mock_Paste (Text : out String; Length : out Natural) is
      N : constant Natural := Natural'Min (Clip_Len, Text'Length);
   begin
      Text := [others => ' '];
      if N > 0 then
         Text (Text'First .. Text'First + N - 1) := Clip_Data (1 .. N);
      end if;
      Length := N;
   end Mock_Paste;

   --  Typed widget key groups
   GRP_TABS    : constant Ctl.Action_Group := 1;
   GRP_SEG     : constant Ctl.Action_Group := 2;
   GRP_ACTIONS : constant Ctl.Action_Group := 3;
   GRP_INPUTS  : constant Ctl.Action_Group := 4;
   GRP_TABLE   : constant Ctl.Action_Group := 5;
   GRP_SCROLL  : constant Ctl.Action_Group := 6;

   ID_TABS     : constant B.Widget_Id := BR.Key_Id (GRP_TABS, 0);
   ID_SEG      : constant B.Widget_Id := BR.Key_Id (GRP_SEG, 0);
   ID_TOGGLE   : constant B.Widget_Id := BR.Key_Id (GRP_ACTIONS, 1);
   ID_CHECK    : constant B.Widget_Id := BR.Key_Id (GRP_ACTIONS, 2);
   ID_RADIO_A  : constant B.Widget_Id := BR.Key_Id (GRP_ACTIONS, 3);
   ID_RADIO_B  : constant B.Widget_Id := BR.Key_Id (GRP_ACTIONS, 4);
   ID_SLIDER   : constant B.Widget_Id := BR.Key_Id (GRP_ACTIONS, 5);
   ID_BTN_SEL  : constant B.Widget_Id := BR.Key_Id (GRP_ACTIONS, 6);
   ID_SPINNER  : constant B.Widget_Id := BR.Key_Id (GRP_ACTIONS, 10);
   ID_TEXT1    : constant B.Widget_Id := BR.Key_Id (GRP_INPUTS, 1);
   ID_MULTI1   : constant B.Widget_Id := BR.Key_Id (GRP_INPUTS, 2);
   ID_TABLE    : constant B.Widget_Id := BR.Key_Id (GRP_TABLE, 0);
   ID_TABLE_SB : constant B.Widget_Id := BR.Key_Id (GRP_TABLE, 1);
   ID_TABLE_HD : constant B.Widget_Id := BR.Key_Id (GRP_TABLE, 16);
   ID_SCROLL   : constant B.Widget_Id := BR.Key_Id (GRP_SCROLL, 1);

   Edit1      : aliased Ed.Edit_State;
   Multi1     : aliased MEd.Edit_State;
   Focus_Mgr  : aliased Foc.Focus_State;
   Table_Cols : aliased Tab.Column_Layout :=
     (Count        => 3,
      Width        => [1 => 140, 2 => 140, 3 => 100, others => 80],
      Minimum      => [1 => 60, 2 => 60, 3 => 50, others => 32],
      Flexible     => 2,
      Sortable     => True,
      Sort_Column  => 1,
      Order        => Tab.Ascending,
      Cell_Padding => 5);

   function Lookup_Text (ID : Ctl.Control_ID) return BR.Text_Input_Access is
   begin
      if ID = Ctl.Control_ID (ID_TEXT1) then
         return Edit1'Unchecked_Access;
      end if;
      return null;
   end Lookup_Text;

   function Lookup_Multi (ID : Ctl.Control_ID) return BR.Multiline_Input_Access is
   begin
      if ID = Ctl.Control_ID (ID_MULTI1) then
         return Multi1'Unchecked_Access;
      end if;
      return null;
   end Lookup_Multi;

   function Lookup_Table (ID : Ctl.Control_ID) return BR.Table_Layout_Access is
   begin
      if ID = Ctl.Control_ID (ID_TABLE) then
         return Table_Cols'Unchecked_Access;
      end if;
      return null;
   end Lookup_Table;

   function Tbl_Title (ID : Ctl.Control_ID; Col : Tab.Column_Index) return String is
      pragma Unreferenced (ID);
   begin
      return (case Col is when 1 => "Name", when 2 => "Kind", when others => "Size");
   end Tbl_Title;

   function Tbl_Cell (ID : Ctl.Control_ID; Row : Positive; Col : Tab.Column_Index) return String is
      pragma Unreferenced (ID);
      Img : constant String := Positive'Image (Row);
   begin
      return (case Col is
                when 1 => "Item" & Img,
                when 2 => (if Row mod 2 = 0 then "Local" else "Shielded"),
                when others => Img & " MB");
   end Tbl_Cell;

   function Make_Extras return BR.Render_Extras is
     ((Focus            => Focus_Mgr'Unchecked_Access,
       Text_Inputs      => Lookup_Text'Unrestricted_Access,
       Multiline_Inputs => Lookup_Multi'Unrestricted_Access,
       Table_Layouts    => Lookup_Table'Unrestricted_Access,
       Table_Titles     => Tbl_Title'Unrestricted_Access,
       Table_Cells      => Tbl_Cell'Unrestricted_Access,
       others           => <>));

   function Make_Hooks return BE.Event_Hooks is
     ((Extras          => Make_Extras,
       Clipboard_Copy  => Mock_Copy'Unrestricted_Access,
       Clipboard_Paste => Mock_Paste'Unrestricted_Access));

   function Pointer_Ev (Kind : Unsigned_64; X, Y : Natural; Buttons : Unsigned_64 := 1)
     return Inp.Input_Event
   is
     ((kind     => Kind,
       payload0 => Unsigned_64 (X) or Shift_Left (Unsigned_64 (Y), 32),
       payload1 => Buttons,
       others   => <>));

   function Text_Ev (Ch : Character) return Inp.Input_Event is
     ((kind => Inp.INPUT_TEXT, payload0 => Unsigned_64 (Character'Pos (Ch)), others => <>));

   --  1. UI-066.4: Saturating Rect geometry & degenerate rect rendering fuzz
   procedure Test_Geometry_And_Degenerate_Rects is
      UI  : CuBit.UI.State.UI_State;
      Map : Ctl.Control_Map;
      C   : constant CuBit.UI.Canvas := Make_Canvas (256, 256);
      Col : constant CuBit.UI.Theme := CuBit.UI.CuBit_Alloy;
      R, Sl : CuBit.UI.Rect;
      Res : CuBit.UI.Widget_Result;
      Chk : Boolean := True;
      Val : Natural := 50;
      Sel : Natural := 0;
      Chg : Boolean := False;
      Stp : W.Spinner_Step;
      L1  : aliased constant String := "A";
      L2  : aliased constant String := "B";
      Labs : constant W.Tab_Title_List := [1 => L1'Unchecked_Access, 2 => L2'Unchecked_Access];
   begin
      Assert (CuBit.UI.Saturating_Sub (5, 100) = 0, "Saturating_Sub underflow");
      Assert (CuBit.UI.Saturating_Sub (0, 1) = 0, "Saturating_Sub zero");
      Assert (CuBit.UI.Saturating_Add (Natural'Last, 50) = Natural'Last, "Saturating_Add overflow");

      R := (10, 10, 4, 4);
      Assert (CuBit.UI.Is_Empty (CuBit.UI.Inset (R, 10)), "Inset large becomes empty");
      Assert (CuBit.UI.Shrink (R, 99, 99) = (10, 10, 0, 0), "Shrink clamps to zero");

      R := (0, 0, 10, 10);
      CuBit.UI.Take_Top (R, 25, Sl, Gap => 4);
      Assert (Sl = (0, 0, 10, 10) and then CuBit.UI.Is_Empty (R), "Take_Top saturates");

      R := (0, 0, 10, 10);
      CuBit.UI.Take_Bottom (R, 4, Sl, Gap => 2);
      Assert (Sl = (0, 6, 10, 4) and then R = (0, 0, 10, 4), "Take_Bottom exact");

      R := (0, 0, 10, 10);
      CuBit.UI.Take_Left (R, 3, Sl, Gap => 1);
      Assert (Sl = (0, 0, 3, 10) and then R = (4, 0, 6, 10), "Take_Left exact");

      R := (0, 0, 10, 10);
      CuBit.UI.Take_Right (R, 3, Sl, Gap => 1);
      Assert (Sl = (7, 0, 3, 10) and then R = (0, 0, 6, 10), "Take_Right exact");

      --  Fuzz every core widget/table/multiline draw across degenerate 0..32 px rects
      for Wd in 0 .. 32 loop
         for Ht in 0 .. 32 loop
            if Wd <= 6 or else Ht <= 6 or else (Wd mod 5 = 0 and then Ht mod 5 = 0) then
               declare
                  Box : constant CuBit.UI.Rect := (4, 4, Wd, Ht);
                  Full : constant CuBit.UI.Rect := (0, 0, 256, 256);
                  function Title_Fn (Col_I : Tab.Column_Index) return String is
                    (Tbl_Title (0, Col_I));
                  function Cell_Fn (Col_I : Tab.Column_Index) return String is
                    (Tbl_Cell (0, 1, Col_I));
                  function Ink_Fn (Col_I : Tab.Column_Index; D : CuBit.UI.Color) return CuBit.UI.Color is
                    (D);
                  procedure Hdr is new Tab.Columns_Header (Title_Fn);
                  procedure Row is new Tab.Draw_Columns_Row (Cell_Fn, Ink_Fn);
               begin
                  Ctl.Clear (Map);
                  CuBit.UI.Draw_Raised_Box (C, Box, Col);
                  CuBit.UI.Draw_Sunken_Box (C, Box, Col.field, Col);
                  CuBit.UI.Draw_Focus_Ring (C, Box, Col);
                  W.Button (C, UI, Map, 1, Box, Full, Col, "Btn", Res, retainedInput => True, selected => True);
                  W.Toggle_Button (C, UI, Map, 2, Box, Full, Col, "Tog", True, Res, retainedInput => True);
                  W.Checkbox (C, UI, Map, 3, Box, Full, Col, Chk, Res, label => "Chk", retainedInput => True);
                  W.Segmented_Control (C, UI, Map, 10, Box, Full, Col, Labs, Sel, Chg, retainedInput => True);
                  W.Horizontal_Slider (C, UI, Map, 20, Box, Full, Col, 0, 100, Val, Res, retainedInput => True);
                  W.Spinner (C, UI, Map, 30, Box, Full, Col, "42", Stp, retainedInput => True);
                  Hdr (C, UI, Map, 100, Box, Full, Col, Table_Cols);
                  Row (C, Box, Col, Table_Cols, selected => True, hot => False);
                  MEd.Draw (C, Box, Col, Multi1, Placeholder => "Type...", Focused => True);
                  Checks := Checks + 1;
               end;
            end if;
         end loop;
      end loop;
   end Test_Geometry_And_Degenerate_Rects;

   --  2. UI-066.5: Typed Widget_Key round-trip & duplicate detection
   procedure Test_Widget_Keys is
      Map : Ctl.Control_Map;
      K1  : constant Ctl.Widget_Key := Ctl.Make_Key (42, 7);
      K2  : constant Ctl.Widget_Key := Ctl.Make_Key (42, 8);
      K3  : constant Ctl.Widget_Key := Ctl.Make_Key (4095, 65535);
      ID1 : constant Ctl.Control_ID := Ctl.To_Control_ID (K1);
      ID2 : constant Ctl.Control_ID := Ctl.To_Control_ID (K2);
      ID3 : constant Ctl.Control_ID := Ctl.To_Control_ID (K3);
   begin
      Assert (Ctl.From_Control_ID (ID1) = K1, "Key 1 round-trip");
      Assert (Ctl.From_Control_ID (ID2) = K2, "Key 2 round-trip");
      Assert (Ctl.From_Control_ID (ID3) = K3, "Max key round-trip");
      Assert (ID1 /= ID2 and then ID2 /= ID3, "Distinct keys");
      Assert (Ctl.In_Group (ID1, 42) and then Ctl.Index_Of (ID1) = 7, "In_Group/Index_Of");
      Assert (not Ctl.In_Group (ID1, 43), "Group isolation");

      Ctl.Clear (Map);
      Ctl.Add_Button (Map, ID1, (10, 10, 80, 24), (0, 0, 200, 200));
      Ctl.Add_Button (Map, ID2, (10, 40, 80, 24), (0, 0, 200, 200));
      Assert (Ctl.Is_Valid (Map), "Distinct keys valid");
      Assert (Ctl.Hit_Key (Map, 20, 20) = K1, "Hit_Key K1");
      Assert (Ctl.Hit_Key (Map, 20, 50) = K2, "Hit_Key K2");

      --  Duplicate registration must invalidate map and report exact Conflict_Key
      Ctl.Add_Button (Map, ID1, (10, 80, 80, 24), (0, 0, 200, 200));
      Assert (not Ctl.Is_Valid (Map), "Duplicate key detected");
      Assert (Ctl.Conflict_Key (Map) = K1, "Conflict_Key reports exact duplicate");
   end Test_Widget_Keys;

   --  3. UI-066.1, UI-066.2, UI-066.3: Unified lifecycle, Boxes controls, Focus & Chaos
   procedure Test_Lifecycle_Focus_And_Chaos is
      T        : B.Tree (Capacity => 256, Text_Capacity => 8_192);
      UI       : CuBit.UI.State.UI_State;
      Map      : Ctl.Control_Map;
      A11y     : aliased CuBit.UI.Accessibility.Snapshot;
      Tab_Idx  : Natural := 0;
      Seg_Idx  : Natural := 0;
      Toggle_V : Boolean := False;
      Check_V  : Boolean := False;
      Radio_V  : Natural := 0;
      Slider_V : Natural := 35;
      Spin_V   : Natural := 5;
      Scroll_V : Natural := 0;
      Tbl_Sel  : Natural := 1;
      Tbl_Scr  : Natural := 0;
      Acc      : Boolean := False;
      pragma Warnings (Off, Acc);

      procedure Build_And_Paint (W_Px, H_Px : Natural; Colors : CuBit.UI.Theme) is
         Full : constant CuBit.UI.Rect := (0, 0, W_Px, H_Px);
         C    : constant CuBit.UI.Canvas := Make_Canvas (W_Px, H_Px);
         --  Snapshot state before Render to prove ZERO mid-Render mutation
         Pre_Tab    : constant Natural := Tab_Idx;
         Pre_Seg    : constant Natural := Seg_Idx;
         Pre_Toggle : constant Boolean := Toggle_V;
         Pre_Check  : constant Boolean := Check_V;
         Pre_Radio  : constant Natural := Radio_V;
      begin
         CuBit.UI.State.Begin_Frame (UI);
         Ctl.Clear (Map);
         Ctl.Attach_Accessibility (Map, A11y'Unchecked_Access);
         B.Clear (T);
         B.Begin_App_Shell (T);
            B.Add_Tab_Strip (T, "Tasks|Library|Try", Tab_Idx, ID_TABS);
            B.Begin_Toolbar (T);
               B.Add_Text_Input (T, "Search...", ID_TEXT1, Min_Width => 120, Pref_Width => 200,
                                 Accessible_Name => "Search");
               B.Add_Segmented (T, "Table|Grid", Seg_Idx, ID_SEG);
               BR.Add_Toggle_Button (T, "Details", Toggle_V, ID_TOGGLE);
               B.Add_Button (T, "Active", ID_BTN_SEL, Selected => True);
            B.End_Box (T);
            if Tab_Idx = 1 and then Seg_Idx = 0 then
               B.Add_Table (T, ID_TABLE, Row_Count => 24, Selected_Row => Tbl_Sel,
                            Scroll_Row => Tbl_Scr, Header_Base_Id => ID_TABLE_HD,
                            Scrollbar_Id => ID_TABLE_SB);
            else
               B.Begin_Scroll (T, ID_SCROLL, Scroll_V);
                  B.Begin_Section (T, "Controls");
                     B.Begin_Form (T);
                        B.Begin_Form_Row (T, "Option");
                           B.Add_Checkbox (T, "Enable", Check_V, ID_CHECK);
                        B.End_Box (T);
                        B.Begin_Form_Row (T, "Mode");
                           B.Begin_Flow_Row (T);
                              B.Add_Radio (T, "Fast", Radio_V = 0, ID_RADIO_A);
                              B.Add_Radio (T, "Safe", Radio_V = 1, ID_RADIO_B);
                           B.End_Box (T);
                        B.End_Box (T);
                        B.Begin_Form_Row (T, "Level");
                           B.Add_Slider (T, Slider_V, 0, 100, ID_SLIDER, Accessible_Name => "Level");
                        B.End_Box (T);
                        B.Begin_Form_Row (T, "Count");
                           B.Add_Spinner (T, Natural'Image (Spin_V), ID_SPINNER, Accessible_Name => "Count");
                        B.End_Box (T);
                     B.End_Box (T);
                     B.Add_Multiline_Input (T, "Notes...", ID_MULTI1, Min_Height => 60, Pref_Height => 80,
                                            Accessible_Name => "Notes");
                  B.End_Box (T);
               B.End_Box (T);
            end if;
         B.End_Box (T);
         B.Arrange (T, Full);
         BR.Draw (C, UI, Map, T, Colors, Full, Retained_Input => True, Extras => Make_Extras);
         CuBit.UI.State.Finish_Frame (UI);

         Assert (Tab_Idx = Pre_Tab and then Seg_Idx = Pre_Seg
                 and then Toggle_V = Pre_Toggle and then Check_V = Pre_Check
                 and then Radio_V = Pre_Radio,
                 "Zero mid-Render app state mutation");
      end Build_And_Paint;

      procedure Dispatch_Click_At (X, Y : Natural) is
         Hit_ID : constant Ctl.Control_ID := Ctl.Hit (Map, X, Y);
         Chg, Hnd : Boolean;
         Ev_Res : BE.Event_Result;
      begin
         if Hit_ID /= Ctl.NO_CONTROL then
            Ctl.Dispatch_Pointer (Map, Hit_ID, Ctl.Pointer_Press, X, Y, Chg, Hnd);
         end if;
         BE.Process_Event (T, Map, Focus_Mgr, Pointer_Ev (Inp.INPUT_POINTER_DOWN, X, Y, 1),
                           Make_Hooks, Ev_Res);
         if Ev_Res.Kind = BE.Semantic_Selection_Changed and then Ev_Res.Row_Index > 0 then
            Tbl_Sel := Ev_Res.Row_Index;
         end if;
         if Hit_ID /= Ctl.NO_CONTROL then
            Ctl.Dispatch_Pointer (Map, Hit_ID, Ctl.Pointer_Release, X, Y, Chg, Hnd);
         end if;
         BE.Process_Event (T, Map, Focus_Mgr, Pointer_Ev (Inp.INPUT_POINTER_UP, X, Y, 0),
                           Make_Hooks, Ev_Res);
      end Dispatch_Click_At;

      procedure Apply_Pending_Actions is
         Act_ID : Ctl.Control_ID;
         Found  : Boolean;
         New_V  : Natural;
         Avail  : Boolean;
      begin
         loop
            Ctl.Take_Any_Activated (Map, Act_ID, Found);
            exit when not Found;
            declare
               Key : constant Ctl.Widget_Key := Ctl.From_Control_ID (Act_ID);
            begin
               if Key.Group = GRP_TABS and then Natural (Key.Index) <= 2 then
                  Tab_Idx := Natural (Key.Index);
               elsif Key.Group = GRP_SEG and then Natural (Key.Index) <= 1 then
                  Seg_Idx := Natural (Key.Index);
               elsif Act_ID = Ctl.Control_ID (ID_TOGGLE) then
                  Toggle_V := not Toggle_V;
               elsif Act_ID = Ctl.Control_ID (ID_CHECK) then
                  Check_V := not Check_V;
               elsif Act_ID = Ctl.Control_ID (ID_RADIO_A) then
                  Radio_V := 0;
               elsif Act_ID = Ctl.Control_ID (ID_RADIO_B) then
                  Radio_V := 1;
               elsif Act_ID = Ctl.Control_ID (ID_SPINNER) and then Spin_V > 0 then
                  Spin_V := Spin_V - 1;
               elsif Act_ID = Ctl.Control_ID (ID_SPINNER) + 1 then
                  Spin_V := Spin_V + 1;
               end if;
            end;
         end loop;
         Ctl.Take_Value (Map, Ctl.Control_ID (ID_SLIDER), New_V, Avail);
         if Avail then Slider_V := New_V; end if;
         Ctl.Take_Value (Map, Ctl.Control_ID (ID_SCROLL), New_V, Avail);
         if Avail then Scroll_V := New_V; end if;
         Ctl.Take_Value (Map, Ctl.Control_ID (ID_TABLE_SB), New_V, Avail);
         if Avail then Tbl_Scr := New_V; end if;
      end Apply_Pending_Actions;

      Ev_Res : BE.Event_Result;
      Box    : CuBit.UI.Rect;
      Seed   : Unsigned_32 := 16#CAFE_BABE#;

      function Next_Rand return Unsigned_32 is
      begin
         Seed := Seed xor Shift_Left (Seed, 13);
         Seed := Seed xor Shift_Right (Seed, 17);
         Seed := Seed xor Shift_Left (Seed, 5);
         return Seed;
      end Next_Rand;
   begin
      Ed.Initialize (Edit1, "", Acc);
      MEd.Initialize (Multi1, "", Acc);
      Foc.Clear (Focus_Mgr);

      --  Layout_Healthy audit in Light & Dark at default and minimum window sizes
      for Dark in False .. True loop
         declare
            Theme : constant CuBit.UI.Theme :=
              (if Dark then CuBit.UI.CuBit_Alloy_Dark else CuBit.UI.CuBit_Alloy);
            Rep   : CuBit.UI.Test_Audit.Layout_Audit_Result;
         begin
            Build_And_Paint (900, 620, Theme);
            Rep := CuBit.UI.Test_Audit.Audit_Layout (T, Map, A11y);
            Assert (CuBit.UI.Test_Audit.Healthy (Rep),
                    "Layout_Healthy 900x620: " & CuBit.UI.Test_Audit.Layout_Audit_Summary (Rep));

            Build_And_Paint (640, 440, Theme);
            Rep := CuBit.UI.Test_Audit.Audit_Layout (T, Map, A11y);
            Assert (CuBit.UI.Test_Audit.Healthy (Rep),
                    "Layout_Healthy 640x440: " & CuBit.UI.Test_Audit.Layout_Audit_Summary (Rep));
         end;
      end loop;

      --  Click text input -> type text -> Ctrl+A -> Ctrl+C -> Backspace -> Ctrl+V -> Escape
      Build_And_Paint (900, 620, CuBit.UI.CuBit_Alloy);
      Box := B.Bounds (T, ID_TEXT1);
      Assert (not CuBit.UI.Is_Empty (Box), "Text input arranged");
      Dispatch_Click_At (Box.x + 12, Box.y + Box.h / 2);
      Assert (Foc.Is_Focused (Focus_Mgr, Ctl.Control_ID (ID_TEXT1)), "Pointer focus on Text_Input");
      Assert (Foc.Has_Text_Focus (Focus_Mgr), "Has_Text_Focus true");

      for Ch of String'("CuBit!") loop
         BE.Process_Event (T, Map, Focus_Mgr, Text_Ev (Ch), Make_Hooks, Ev_Res);
         Assert (Ev_Res.Consumed and then Ev_Res.Kind = BE.Semantic_Text_Changed, "INPUT_TEXT consumed");
      end loop;
      Assert (Ed.Content (Edit1) = "CuBit!", "Text typed into Edit1");

      --  App single-key shortcut ('Q') must be suppressed while typing
      BE.Process_Event (T, Map, Focus_Mgr, Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.Q), Make_Hooks, Ev_Res);
      Assert (Ev_Res.Consumed, "Single-key shortcut suppressed during text focus");

      --  Ctrl+A, Ctrl+C, Backspace, Ctrl+V
      BE.Process_Event
        (T, Map, Focus_Mgr,
         Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.A, [K.Ctrl => True, others => False]),
         Make_Hooks, Ev_Res);
      BE.Process_Event
        (T, Map, Focus_Mgr,
         Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.C, [K.Ctrl => True, others => False]),
         Make_Hooks, Ev_Res);
      Assert (Clip_Data (1 .. Clip_Len) = "CuBit!", "Ctrl+C copied selection");
      BE.Process_Event (T, Map, Focus_Mgr, Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.Backspace), Make_Hooks, Ev_Res);
      Assert (Ed.Content (Edit1) = "", "Backspace deleted selection");
      BE.Process_Event
        (T, Map, Focus_Mgr,
         Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.V, [K.Ctrl => True, others => False]),
         Make_Hooks, Ev_Res);
      Assert (Ed.Content (Edit1) = "CuBit!", "Ctrl+V pasted back");

      --  Escape unfocuses text input cleanly
      BE.Process_Event (T, Map, Focus_Mgr, Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.Escape), Make_Hooks, Ev_Res);
      Assert (Ev_Res.Consumed and then not Foc.Has_Text_Focus (Focus_Mgr), "Escape unfocused text input");

      --  Tab traversal cycles deterministically through registered focus order
      BE.Process_Event (T, Map, Focus_Mgr, Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.Tab), Make_Hooks, Ev_Res);
      Assert (Ev_Res.Consumed and then Focus_Mgr.Focused /= Ctl.NO_CONTROL, "Tab focuses first control");

      --  Click Toggle button -> activation happens on pointer release, never mid-Render
      Box := B.Bounds (T, ID_TOGGLE);
      Dispatch_Click_At (Box.x + 10, Box.y + Box.h / 2);
      Apply_Pending_Actions;
      Assert (Toggle_V, "Retained toggle activated cleanly");

      --  Switch to Library Table tab & test header sort + row click
      Tab_Idx := 1;
      Seg_Idx := 0;
      Build_And_Paint (900, 620, CuBit.UI.CuBit_Alloy);
      Box := B.Bounds (T, ID_TABLE);
      Assert (not CuBit.UI.Is_Empty (Box), "Table_View arranged");
      Dispatch_Click_At (Box.x + 20, Box.y + M.Control_Height + M.Default_Row_Height + 4);
      Assert (Tbl_Sel = 2, "Table row 2 selected");

      --  Chaos fuzz loop: 1,500 random resize / tab / seg / key / pointer / wheel operations
      for Step in 1 .. 1_500 loop
         declare
            R_Val : constant Unsigned_32 := Next_Rand;
            Op    : constant Unsigned_32 := R_Val mod 7;
            W_Cur : constant Natural := Natural (Next_Rand mod 1_024);
            H_Cur : constant Natural := Natural (Next_Rand mod 768);
         begin
            case Op is
               when 0 =>
                  Tab_Idx := Natural (Next_Rand mod 3);
                  Seg_Idx := Natural (Next_Rand mod 2);
               when 1 =>
                  Build_And_Paint (W_Cur, H_Cur,
                    (if (R_Val and 16) /= 0 then CuBit.UI.CuBit_Alloy_Dark else CuBit.UI.CuBit_Alloy));
               when 2 =>
                  Dispatch_Click_At (Natural (Next_Rand mod 1_000), Natural (Next_Rand mod 750));
                  Apply_Pending_Actions;
               when 3 =>
                  BE.Process_Event (T, Map, Focus_Mgr,
                    Inp.Key_Event (Inp.INPUT_KEY_DOWN, K.Tab,
                                   [K.Shift => (R_Val and 8) /= 0, others => False]),
                    Make_Hooks, Ev_Res);
               when 4 =>
                  BE.Process_Event (T, Map, Focus_Mgr,
                    Text_Ev (Character'Val (32 + Natural (Next_Rand mod 95))),
                    Make_Hooks, Ev_Res);
               when 5 =>
                  BE.Process_Event (T, Map, Focus_Mgr,
                    Inp.Key_Event (Inp.INPUT_KEY_DOWN,
                      (case Next_Rand mod 6 is
                         when 0 => K.Backspace,
                         when 1 => K.Delete,
                         when 2 => K.Enter,
                         when 3 => K.Escape,
                         when 4 => K.Up,
                         when others => K.Down)),
                    Make_Hooks, Ev_Res);
               when others =>
                  declare
                     Wheel_Ev : constant Inp.Input_Event :=
                       (kind     => Inp.INPUT_POINTER_WHEEL,
                        payload0 => Unsigned_64 (Next_Rand mod 900)
                                    or Shift_Left (Unsigned_64 (Next_Rand mod 600), 32),
                        payload1 => (if (R_Val and 1) = 0 then 1 else 16#FFFF_FFFF#),
                        others   => <>);
                     W_Hnd : Boolean;
                     W_Dmg : CuBit.UI.Rect;
                  begin
                     Ctl.Route_Wheel (Map, Inp.Pointer_X (Wheel_Ev), Inp.Pointer_Y (Wheel_Ev),
                                      Inp.Pointer_Wheel_Delta (Wheel_Ev), W_Hnd, W_Dmg);
                     BE.Process_Event (T, Map, Focus_Mgr, Wheel_Ev, Make_Hooks, Ev_Res);
                     Apply_Pending_Actions;
                  end;
            end case;
         end;
      end loop;
   end Test_Lifecycle_Focus_And_Chaos;

   Partial_Icon : aliased CuBit.UI.Icons.Icon_Object (16);
   function Partial_Icon_Lookup (Slot : Natural) return BR.Icon_Object_Access is
     (if Slot = 1 then Partial_Icon'Unchecked_Access else null);

   procedure Test_Partial_Damage_Hit_Retention is
      package IC renames CuBit.UI.Icons;
      T   : B.Tree (Capacity => 64, Text_Capacity => 1_024);
      UI  : CuBit.UI.State.UI_State;
      Map : Ctl.Control_Map;
      C   : constant CuBit.UI.Canvas := Make_Canvas (600, 120);
      Full : constant CuBit.UI.Rect := (0, 0, 600, 120);
      ID_B1 : constant B.Widget_Id := 101;
      ID_B2 : constant B.Widget_Id := 102;
      ID_B3 : constant B.Widget_Id := 103;
      ID_B4 : constant B.Widget_Id := 104;
      Extras : constant BR.Render_Extras := (Icons => Partial_Icon_Lookup'Unrestricted_Access, Full_Bounds => Full, others => <>);

      procedure Paint_With_Damage (Dmg : CuBit.UI.Rect) is
         Repair_C : constant CuBit.UI.Canvas := CuBit.UI.With_Repair_Clip (C, Dmg);
      begin
         CuBit.UI.State.Begin_Frame (UI);
         Ctl.Clear (Map);
         B.Clear (T);
         B.Begin_App_Shell (T, Margin => 8, Spacing => 4);
            B.Begin_Toolbar (T, Spacing => 4, Pad_X => 6, Pad_Y => 4);
               B.Begin_Row (T, Spacing => 4, Align => B.Align_Center);
                  BR.Add_Icon_Button (T, "", ID_B1, Icon_Slot => 1, Icon_Size => 16, Tone => B.Button_Quiet);
                  BR.Add_Icon_Button (T, "", ID_B2, Icon_Slot => 1, Icon_Size => 16, Tone => B.Button_Quiet);
                  BR.Add_Icon_Button (T, "", ID_B3, Icon_Slot => 1, Icon_Size => 16, Tone => B.Button_Quiet);
                  BR.Add_Button (T, "Action", ID_B4);
               B.End_Box (T);
            B.End_Box (T);
         B.End_Box (T);
         B.Arrange (T, Full);
         BR.Draw (Repair_C, UI, Map, T, CuBit.UI.CuBit_Alloy, Dmg, Retained_Input => True, Extras => Extras);
         CuBit.UI.State.Finish_Frame (UI);
      end Paint_With_Damage;

      R1, R2, R3, R4 : CuBit.UI.Rect;
   begin
      IC.Clear (Partial_Icon);
      Paint_With_Damage (Full);
      R1 := B.Bounds (T, ID_B1);
      R2 := B.Bounds (T, ID_B2);
      R3 := B.Bounds (T, ID_B3);
      R4 := B.Bounds (T, ID_B4);
      Assert (not CuBit.UI.Is_Empty (R1) and then not CuBit.UI.Is_Empty (R2)
              and then not CuBit.UI.Is_Empty (R3) and then not CuBit.UI.Is_Empty (R4),
              "Toolbar buttons arranged");

      --  Simulate hovering B1 -> partial repaint of ONLY R1 -> B2/B3/B4 MUST remain hittable!
      CuBit.UI.State.Set_Pointer (UI, R1.x + R1.w / 2, R1.y + R1.h / 2, False);
      Paint_With_Damage (R1);
      Assert (Ctl.Hit (Map, R1.x + R1.w / 2, R1.y + R1.h / 2) = Ctl.Control_ID (ID_B1),
              "B1 hit retained after R1 partial repaint");
      Assert (Ctl.Hit (Map, R2.x + R2.w / 2, R2.y + R2.h / 2) = Ctl.Control_ID (ID_B2),
              "B2 hit retained after R1 partial repaint");
      Assert (Ctl.Hit (Map, R3.x + R3.w / 2, R3.y + R3.h / 2) = Ctl.Control_ID (ID_B3),
              "B3 hit retained after R1 partial repaint");
      Assert (Ctl.Hit (Map, R4.x + R4.w / 2, R4.y + R4.h / 2) = Ctl.Control_ID (ID_B4),
              "B4 hit retained after R1 partial repaint");

      --  Simulate tooltip partial repaint completely outside the toolbar -> ALL buttons remain hittable!
      Paint_With_Damage ((10, 80, 120, 24));
      Assert (Ctl.Hit (Map, R1.x + R1.w / 2, R1.y + R1.h / 2) = Ctl.Control_ID (ID_B1),
              "B1 hit retained after tooltip partial repaint");
      Assert (Ctl.Hit (Map, R2.x + R2.w / 2, R2.y + R2.h / 2) = Ctl.Control_ID (ID_B2),
              "B2 hit retained after tooltip partial repaint");
      Assert (Ctl.Hit (Map, R3.x + R3.w / 2, R3.y + R3.h / 2) = Ctl.Control_ID (ID_B3),
              "B3 hit retained after tooltip partial repaint");
      Assert (Ctl.Hit (Map, R4.x + R4.w / 2, R4.y + R4.h / 2) = Ctl.Control_ID (ID_B4),
              "B4 hit retained after tooltip partial repaint");
   end Test_Partial_Damage_Hit_Retention;

   procedure Test_Text_Field_Caret_And_Scroll is
      C      : constant CuBit.UI.Canvas := Make_Canvas (400, 80);
      Colors : constant CuBit.UI.Theme := CuBit.UI.CuBit_Alloy;
      Box    : constant CuBit.UI.Rect := (20, 20, 120, 26);
      Mid_Y  : constant Natural := Box.y + Box.h / 2;

      function Pixel_At (X, Y : Natural) return Unsigned_32 is
        (Pixels (Y * Canvas_W + X));
   begin
      --  1. Empty focused field: accent caret at exact Box.x + 8 (never shifted +1, clears placeholder).
      Pixels.all := [others => 0];
      CuBit.UI.Draw_Text_Edit_Field
        (C, Box, Colors, "", 0, 0, 0, focused => True, hot => False, placeholder => "Filter...");
      Assert (Pixel_At (Box.x + 8, Mid_Y) = Unsigned_32 (Colors.accent)
              and then Pixel_At (Box.x + 9, Mid_Y) = Unsigned_32 (Colors.accent),
              "Empty focused text field draws 2px accent caret at Box.x + 8");
      Assert (Pixel_At (Box.x + 10, Mid_Y) = Unsigned_32 (Colors.field)
              and then Pixel_At (Box.x + 11, Mid_Y) = Unsigned_32 (Colors.field),
              "Focused placeholder clears caret with 2px gap");

      --  2. Non-empty field: caret aligns directly on UI_Text_Caret_X boundary.
      Pixels.all := [others => 0];
      declare
         Sample : constant String := "nvme";
         Exp_X  : constant Natural := Box.x + 8 + CuBit.UI.UI_Text_Caret_X (Sample, Sample'Length);
      begin
         CuBit.UI.Draw_Text_Edit_Field
           (C, Box, Colors, Sample, Sample'Length, Sample'Length, Sample'Length,
            focused => True, hot => False);
         Assert (Pixel_At (Exp_X, Mid_Y) = Unsigned_32 (Colors.accent),
                 "Non-empty text field caret aligns at UI_Text_Caret_X");
      end;

      --  3. Long overflow text inside narrow 120px field: scrolls horizontally and keeps caret visible.
      Pixels.all := [others => 0];
      declare
         Long : constant String :=
           "abcdefghijklmnopqrstuvwxyz0123456789_very_long_search_query_overflow_check";
         Found_Accent : Boolean := False;
      begin
         CuBit.UI.Draw_Text_Edit_Field
           (C, Box, Colors, Long, Long'Length, Long'Length, Long'Length,
            focused => True, hot => False);
         for X in Box.x + 8 .. Box.x + Box.w - 9 loop
            if Pixel_At (X, Mid_Y) = Unsigned_32 (Colors.accent) then
               Found_Accent := True;
               exit;
            end if;
         end loop;
         Assert (Found_Accent, "Overflowing text field scrolls horizontally and keeps accent caret visible");
      end;
   end Test_Text_Field_Caret_And_Scroll;

begin
   Test_Geometry_And_Degenerate_Rects;
   Test_Widget_Keys;
   Test_Lifecycle_Focus_And_Chaos;
   Test_Partial_Damage_Hit_Retention;
   Test_Text_Field_Caret_And_Scroll;
   Put_Line ("PASS ui-fuzz (UI-066.1..UI-066.7 hosted):" & Natural'Image (Checks) & " checks");
end UI_Fuzz;
