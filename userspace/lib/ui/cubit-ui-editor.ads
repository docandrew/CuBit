------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The toolkit's one-line text field: CuBit.UI.Line_Edits at 1,024 bytes,
--  what every form field holds. A field that holds more (a URL) makes its
--  own instance of Line_Edits.
------------------------------------------------------------------------------
with CuBit.UI.Line_Edits;

package CuBit.UI.Editor with SPARK_Mode is
   MAX_TEXT_LENGTH : constant := 1_024;

   package Line is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH);

   subtype Text_Length is Line.Text_Length;
   subtype Text_Position is Line.Text_Position;
   --  The literals, as functions: they overload as literals do.
   subtype Sensitivity is Line.Sensitivity;
   function Ordinary return Sensitivity renames Line.Ordinary;
   function Sensitive return Sensitivity renames Line.Sensitive;
   subtype Edit_State is Line.Edit_State;
   subtype Movement is Line.Movement;
   function Move_Left return Movement renames Line.Move_Left;
   function Move_Right return Movement renames Line.Move_Right;
   function Move_Word_Left return Movement renames Line.Move_Word_Left;
   function Move_Word_Right return Movement renames Line.Move_Word_Right;
   function Move_Start return Movement renames Line.Move_Start;
   function Move_End return Movement renames Line.Move_End;
   --  Their comparisons, for clients that use this package.
   function "=" (Left, Right : Sensitivity) return Boolean renames Line."=";
   function "=" (Left, Right : Movement) return Boolean renames Line."=";

   procedure Initialize
     (State : out Edit_State; Text : String; Accepted : out Boolean; Kind : Sensitivity := Ordinary)
     renames Line.Initialize;
   function Kind_Of (State : Edit_State) return Sensitivity renames Line.Kind_Of;
   procedure Set_Kind (State : in out Edit_State; Kind : Sensitivity) renames Line.Set_Kind;
   procedure Wipe (State : in out Edit_State) renames Line.Wipe;
   function Selected_Text (State : Edit_State) return String renames Line.Selected_Text;
   function Content (State : Edit_State) return String renames Line.Content;
   function Length (State : Edit_State) return Text_Length renames Line.Length;
   function Cursor (State : Edit_State) return Text_Position renames Line.Cursor;
   function Selection_First (State : Edit_State) return Text_Position renames Line.Selection_First;
   function Selection_Last (State : Edit_State) return Text_Position renames Line.Selection_Last;
   procedure Insert (State : in out Edit_State; Text : String; Changed : out Boolean) renames Line.Insert;
   procedure Move (State : in out Edit_State; Direction : Movement; Extend_Selection : Boolean := False)
     renames Line.Move;
   procedure Place_Cursor (State : in out Edit_State; Position : Text_Position; Extend_Selection : Boolean := False)
     renames Line.Place_Cursor;
   procedure Select_Word_At (State : in out Edit_State; Position : Text_Position) renames Line.Select_Word_At;
   procedure Backspace (State : in out Edit_State; Changed : out Boolean) renames Line.Backspace;
   procedure Delete_Forward (State : in out Edit_State; Changed : out Boolean) renames Line.Delete_Forward;
   procedure Select_All (State : in out Edit_State) renames Line.Select_All;
end CuBit.UI.Editor;
