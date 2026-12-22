------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Machined Alloy renderer and CuBit.UI.Controls/State/Keycaps binder for
--  CuBit.UI.Boxes container trees.
--
--  @description
--  Apps describe their window once with nested CuBit.UI.Boxes containers
--  (App_Shell, Toolbar, Split, Section, Panel, Card, Modal, Scroll, Row,
--  Column, Grid) and leaves (Label, Wrapping_Label, Button, Badge,
--  Key_Value, Checkbox, Separator, Status_Bar, Block), then call Draw once.
--  This package draws all container chrome, manages Scroll_Box clipping and
--  auto-hiding scrollbars with wheel routing, registers Split_Box sashes and
--  interactive buttons/checkboxes/cards into CuBit.UI.Controls, and offers
--  one-line Sync_Scroll / Sync_Split / Clipped_Canvas helpers.
------------------------------------------------------------------------------
with CuBit.Keys;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Focus;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icons;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.Multiline_Edits;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuBit.UI.Tooltips;
with CuBit.UI.Widgets;

package CuBit.UI.Boxes.Render is
   type Icon_Object_Access is access all CuBit.UI.Icons.Icon_Object;
   type Icon_Lookup_Fn is access function (Slot : Natural) return Icon_Object_Access;
   type Badge_Lookup_Fn is access function (Slot : Natural) return CuBit.UI.Icon_Badges.Badge;
   type Tips_Access is access all CuBit.UI.Tooltips.Tip_Table;
   type Dialog_Access is access all CuBit.UI.Message_Dialogs.Dialog;
   type Help_Cache_Access is access all CuBit.UI.Context_Help.Cache;
   type Focus_Access is access all CuBit.UI.Focus.Focus_State;
   type Text_Input_Access is access all CuBit.UI.Editor.Edit_State;
   type Text_Input_Lookup_Fn is
     access function (ID : CuBit.UI.Controls.Control_ID) return Text_Input_Access;
   type Multiline_Input_Access is access all CuBit.UI.Multiline_Edits.Edit_State;
   type Multiline_Input_Lookup_Fn is
     access function (ID : CuBit.UI.Controls.Control_ID) return Multiline_Input_Access;
   type Table_Layout_Access is access all CuBit.UI.Tables.Column_Layout;
   type Table_Layout_Lookup_Fn is
     access function (Table_ID : CuBit.UI.Controls.Control_ID) return Table_Layout_Access;
   type Table_Title_Fn is
     access function (Table_ID : CuBit.UI.Controls.Control_ID;
                      Column   : CuBit.UI.Tables.Column_Index) return String;
   type Table_Cell_Fn is
     access function (Table_ID : CuBit.UI.Controls.Control_ID;
                      Row      : Positive;
                      Column   : CuBit.UI.Tables.Column_Index) return String;
   type Table_Ink_Fn is
     access function (Table_ID : CuBit.UI.Controls.Control_ID;
                      Row      : Positive;
                      Column   : CuBit.UI.Tables.Column_Index;
                      Default  : Color) return Color;
   type Table_Right_Align_Fn is
     access function (Table_ID : CuBit.UI.Controls.Control_ID) return CuBit.UI.Tables.Column_Flags;

   --  Optional per-window artwork, focus, text input, table, and contextual-help
   --  wiring for trees using UI-066 declarative Boxes controls.
   type Render_Extras is record
      Icons            : Icon_Lookup_Fn := null;
      Badges           : Badge_Lookup_Fn := null;
      Tips             : Tips_Access := null;
      Dialog           : Dialog_Access := null;
      Help_Art         : Help_Cache_Access := null;
      Focus            : Focus_Access := null;
      Text_Inputs      : Text_Input_Lookup_Fn := null;
      Multiline_Inputs : Multiline_Input_Lookup_Fn := null;
      Table_Layouts    : Table_Layout_Lookup_Fn := null;
      Table_Titles     : Table_Title_Fn := null;
      Table_Cells      : Table_Cell_Fn := null;
      Table_Inks       : Table_Ink_Fn := null;
      Table_Aligns     : Table_Right_Align_Fn := null;
      Full_Bounds      : Rect := (others => 0);
      Activate_Help_ID : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
   end record;

   No_Extras : constant Render_Extras := (others => <>);

   --  UI-066.5: Convenience Widget_Key -> Widget_Id conversion for Boxes builders.
   function Key_Id (Key : CuBit.UI.Controls.Widget_Key) return Widget_Id is
     (Widget_Id (CuBit.UI.Controls.To_Control_ID (Key))) with Inline;
   function Key_Id
     (Group : CuBit.UI.Controls.Action_Group;
      Index : CuBit.UI.Controls.Key_Index := 0) return Widget_Id is
     (Widget_Id (CuBit.UI.Controls.To_Control_ID (CuBit.UI.Controls.Make_Key (Group, Index))))
   with Inline;

   --  UI-066.2: Convenience toggle button adder including keycap width.
   procedure Add_Toggle_Button
     (T : in out Tree; Label : String; Active : Boolean; Id : Widget_Id;
      Fill : Boolean := False;
      Enabled : Boolean := True;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord);

   --  Hit-test which 1-based row inside a Boxes Table_View node contains (X, Y);
   --  returns 0 if (X, Y) is outside the rows viewport or past Row_Count.
   function Table_Row_At (T : Tree; Table_Id : Widget_Id; X, Y : Natural) return Natural;

   --  Convenience button adders that automatically include raised Keycaps
   --  width when Shortcut is bound, so shortcut buttons never clip.
   procedure Add_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord);

   procedure Add_Icon_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Icon_Slot : Natural;
      Icon_Size : Positive := 16;
      Use_Tint : Boolean := False;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord;
      Accessible_Name : String := "");

   --  Render the entire arranged Tree: chrome containers, forms, flow rows,
   --  scroll viewports + auto-hiding vertical scrollbars, split sashes,
   --  transparent labels & wrapping text, beveled badges, aligned key-value
   --  rows, etched rules, spinners, sliders, text fields, segmented controls,
   --  CVIF icons, contextual help bubbles, and buttons/checkboxes/radios/cards.
   procedure Draw
     (C : Canvas;
      UI : in out CuBit.UI.State.UI_State;
      Map : in out CuBit.UI.Controls.Control_Map;
      T : in out Tree;
      Colors : Theme;
      Damage : Rect;
      Retained_Input : Boolean := True;
      Extras : Render_Extras := No_Extras);

   --  Return a Canvas clipped to the widget named Id intersected with every
   --  enclosing Scroll_Box viewport (for drawing custom Block content).
   function Clipped_Canvas (C : Canvas; T : Tree; Id : Widget_Id) return Canvas;

   --  Pull any pending retained scrollbar/wheel/split value from Map BEFORE
   --  building the frame's Tree (zero 1-frame lag during drags and wheel).
   function Pull_Value
     (Map : in out CuBit.UI.Controls.Control_Map;
      Id : Widget_Id; Value : in out Natural) return Boolean;

   --  Clamp Scroll_Y to the Scroll_Box's arranged [0 .. Max_Scroll] range
   --  after Arrange (e.g. when the window grows and content fits).
   procedure Clamp_Scroll
     (T : Tree; Id : Widget_Id; Scroll_Y : in out Natural);

   --  Pull any pending retained scrollbar/wheel value for Scroll_Box Id into
   --  Scroll_Y and clamp to the arranged scroll range. Returns True if changed.
   function Sync_Scroll
     (T : Tree; Map : in out CuBit.UI.Controls.Control_Map;
      Id : Widget_Id; Scroll_Y : in out Natural) return Boolean;

   --  Pull any pending retained divider drag for Split_Box Id into Position
   --  and clamp to [Min_Pos, Max_Pos]. Returns True if changed.
   function Sync_Split
     (T : Tree; Map : in out CuBit.UI.Controls.Control_Map;
      Id : Widget_Id; Position : in out Natural) return Boolean;

   --  Consume a pending retained button/checkbox/radio/card activation from Map.
   function Was_Clicked
     (Map : in out CuBit.UI.Controls.Control_Map; Id : Widget_Id) return Boolean;

   --  True if widget Id activated during an immediate-mode Draw (or changed
   --  for Slider, Spinner, Segmented, or Icon_Button).
   function Activated (T : Tree; Id : Widget_Id) return Boolean;

   --  Spinner step direction from the most recent Draw call.
   function Spinner_Step_Of (T : Tree; Id : Widget_Id) return CuBit.UI.Widgets.Spinner_Step;

   --  Updated numeric value (Slider) or selected index (Segmented) from the
   --  most recent Draw call.
   function Value_Of (T : Tree; Id : Widget_Id) return Natural;

   --  Updated immediate-mode scroll position for Scroll_Box Id from the most
   --  recent Draw call (clamped to [0 .. Max_Scroll]).
   function Scroll_Value_Of (T : Tree; Id : Widget_Id) return Natural;
end CuBit.UI.Boxes.Render;
