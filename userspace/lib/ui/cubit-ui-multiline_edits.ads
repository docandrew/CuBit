------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable bounded multi-line editable text state (UI-066.2) with UTF-8 safe
--  editing, selection, newline insertion, vertical scroll state, and word-
--  wrapped Machined Alloy rendering with gray placeholder support.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Line_Edits;

package CuBit.UI.Multiline_Edits is
   MAX_TEXT_LENGTH : constant := 4_096;

   package Store is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH);

   subtype Text_Length is Store.Text_Length;
   subtype Text_Position is Store.Text_Position;
   subtype Sensitivity is Store.Sensitivity;
   subtype Movement is Store.Movement;

   type Edit_State is record
      Buffer        : Store.Edit_State;
      Scroll_Y      : Natural := 0;
      Content_H     : Natural := 0;
      Preferred_Col : Natural := 0;
   end record;

   procedure Initialize
     (State    : out Edit_State;
      Text     : String;
      Accepted : out Boolean;
      Kind     : Sensitivity := Store.Ordinary);

   procedure Wipe (State : in out Edit_State);
   function Content (State : Edit_State) return String is (Store.Content (State.Buffer));
   function Length (State : Edit_State) return Text_Length is (Store.Length (State.Buffer));
   function Cursor (State : Edit_State) return Text_Position is (Store.Cursor (State.Buffer));
   function Selection_First (State : Edit_State) return Text_Position is
     (Store.Selection_First (State.Buffer));
   function Selection_Last (State : Edit_State) return Text_Position is
     (Store.Selection_Last (State.Buffer));
   function Selected_Text (State : Edit_State) return String is
     (Store.Selected_Text (State.Buffer));

   procedure Insert (State : in out Edit_State; Text : String; Changed : out Boolean);
   procedure Insert_Newline (State : in out Edit_State; Changed : out Boolean);
   procedure Backspace (State : in out Edit_State; Changed : out Boolean);
   procedure Delete_Forward (State : in out Edit_State; Changed : out Boolean);
   procedure Move
     (State            : in out Edit_State;
      Direction        : Movement;
      Extend_Selection : Boolean := False);
   procedure Move_Vertical
     (State            : in out Edit_State;
      Down             : Boolean;
      Extend_Selection : Boolean := False);
   procedure Select_All (State : in out Edit_State);
   procedure Place_Cursor
     (State            : in out Edit_State;
      Position         : Text_Position;
      Extend_Selection : Boolean := False);

   --  Paint a sunken Machined Alloy word-wrapping multi-line text input with
   --  optional gray placeholder, selection highlight, focus ring, and caret.
   --  Tolerates empty, 1x1, and sub-minimum Rects with zero CONSTRAINT_ERROR.
   procedure Draw
     (C           : Canvas;
      Bounds      : Rect;
      Colors      : Theme;
      State       : in out Edit_State;
      Placeholder : String := "";
      Focused     : Boolean := False;
      Hot         : Boolean := False;
      Enabled     : Boolean := True);

   --  Hit-test a click at (X, Y) inside Bounds and return the nearest byte
   --  cursor position in State.
   function Position_At
     (Bounds : Rect;
      State  : Edit_State;
      X, Y   : Natural) return Text_Position;
end CuBit.UI.Multiline_Edits;
