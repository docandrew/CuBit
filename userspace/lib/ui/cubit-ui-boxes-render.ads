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
with CuBit.UI.Controls;
with CuBit.UI.State;

package CuBit.UI.Boxes.Render is
   --  Convenience button adder that automatically includes raised Keycaps
   --  width when Shortcut is bound, so shortcut buttons never clip.
   procedure Add_Button
     (T : in out Tree; Label : String; Id : Widget_Id;
      Fill : Boolean := False;
      Tone : Button_Tone := Button_Normal;
      Enabled : Boolean := True;
      Selected : Boolean := False;
      Shortcut : CuBit.Keys.Chord := CuBit.Keys.No_Chord);

   --  Render the entire arranged Tree: chrome containers, scroll viewports +
   --  auto-hiding vertical scrollbars, split sashes, transparent labels &
   --  wrapping text, beveled badges, aligned key-value rows, etched rules,
   --  and interactive buttons/checkboxes/cards.
   procedure Draw
     (C : Canvas;
      UI : in out CuBit.UI.State.UI_State;
      Map : in out CuBit.UI.Controls.Control_Map;
      T : in out Tree;
      Colors : Theme;
      Damage : Rect;
      Retained_Input : Boolean := True);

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

   --  True if widget Id activated during an immediate-mode Draw (Retained_Input => False).
   function Activated (T : Tree; Id : Widget_Id) return Boolean;
end CuBit.UI.Boxes.Render;
