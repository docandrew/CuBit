------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  One-line text fields of a given capacity in bytes: CuBit.UI.Editor's
--  (1,024 bytes, every form field), and longer ones where a field holds
--  more (a browser's location: URLs). UTF-8: the cursor, a selection's
--  ends and a cut never split a character.
------------------------------------------------------------------------------
generic
   MAX_TEXT_LENGTH : Positive;
package CuBit.UI.Line_Edits with SPARK_Mode is
   --  The bytes a field holds (the formal, visible to clients).
   Capacity : constant Positive := MAX_TEXT_LENGTH;

   subtype Text_Length is Natural range 0 .. MAX_TEXT_LENGTH;
   subtype Text_Position is Positive range 1 .. Positive'Min (MAX_TEXT_LENGTH, Positive'Last - 1) + 1;

   --  A Sensitive field holds a secret (a password, a passphrase, a key):
   --  it is drawn masked, a copy from it makes a paste-once clipboard entry,
   --  a paste into it consumes the entry, and removed text is overwritten.
   type Sensitivity is (Ordinary, Sensitive);

   type Edit_State is private;
   type Movement is (Move_Left, Move_Right, Move_Word_Left, Move_Word_Right,
                     Move_Start, Move_End);

   procedure Initialize
     (State : out Edit_State; Text : String; Accepted : out Boolean;
      Kind : Sensitivity := Ordinary)
     with Post => Kind_Of (State) = Kind;
   function Kind_Of (State : Edit_State) return Sensitivity;
   procedure Set_Kind (State : in out Edit_State; Kind : Sensitivity)
     with Post => Kind_Of (State) = Kind;
   --  Empty the field and overwrite every byte it held; the kind stays.
   procedure Wipe (State : in out Edit_State)
     with Post => Length (State) = 0 and then Kind_Of (State) = Kind_Of (State'Old);
   --  The selected text (empty when nothing is selected).
   function Selected_Text (State : Edit_State) return String
     with Post => Selected_Text'Result'Length =
       Selection_Last (State) - Selection_First (State);
   function Content (State : Edit_State) return String;
   function Length (State : Edit_State) return Text_Length;
   function Cursor (State : Edit_State) return Text_Position;
   function Selection_First (State : Edit_State) return Text_Position;
   function Selection_Last (State : Edit_State) return Text_Position;

   procedure Insert
     (State : in out Edit_State; Text : String; Changed : out Boolean);
   procedure Move
     (State : in out Edit_State; Direction : Movement;
      Extend_Selection : Boolean := False);
   procedure Place_Cursor
     (State : in out Edit_State; Position : Text_Position;
      Extend_Selection : Boolean := False);
   procedure Select_Word_At
     (State : in out Edit_State; Position : Text_Position);
   procedure Backspace (State : in out Edit_State; Changed : out Boolean);
   procedure Delete_Forward
     (State : in out Edit_State; Changed : out Boolean);
   procedure Select_All (State : in out Edit_State);

private
   type Edit_State is record
      Data   : String (1 .. MAX_TEXT_LENGTH) := [others => ' '];
      Last   : Text_Length := 0;
      Point  : Text_Position := 1;
      Anchor : Text_Position := 1;
      Kind   : Sensitivity := Ordinary;
   end record
   with Type_Invariant =>
     Edit_State.Point <= Edit_State.Last + 1 and then
     Edit_State.Anchor <= Edit_State.Last + 1;
end CuBit.UI.Line_Edits;
