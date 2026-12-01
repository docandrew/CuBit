------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The editing chords of every CuBit text surface (docs/clipboard.md), built
--  on CuBit.Keys.Chord.
--
--  One classification shared by Desktop (which issues clipboard tickets as it
--  routes keys), CuBit.UI.Standard_Keys (which reserves these chords and draws
--  menu hints), and the toolkit (which acts on the same chords in the focused
--  app). Both sides call Command_Of, so the chord an app treats as "copy" is
--  exactly the chord Desktop issued a copy ticket for.
--
--  Proved (level 2, tests/clipboard): Command_Of is exactly the chord table
--  in its postcondition; a paste ticket comes only from a paste chord; a copy
--  ticket only from a copy or cut chord, or (Activation_Ticket) from a
--  pointer press or an activation key on the focused surface.
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Keys;

package Clipboard_Chords with SPARK_Mode, Pure is
   package Keys renames CuBit.Keys;
   use type Keys.Key;

   --  Canonical clipboard and text-editing chords (one source of truth shared
   --  with CuBit.UI.Standard_Keys; static aggregates keep this unit Pure).
   Copy_Chord         : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.C);
   Copy_Insert_Chord  : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.Insert);
   Copy_Shifted_Chord : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, Keys.Shift => True, others => False], Pressed => Keys.C);
   Cut_Chord          : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.X);
   Cut_Delete_Chord   : constant Keys.Chord :=
     (Modifiers => [Keys.Shift => True, others => False], Pressed => Keys.Delete);
   Paste_Chord        : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.V);
   Paste_Insert_Chord : constant Keys.Chord :=
     (Modifiers => [Keys.Shift => True, others => False], Pressed => Keys.Insert);
   Select_All_Chord   : constant Keys.Chord :=
     (Modifiers => [Keys.Ctrl => True, others => False], Pressed => Keys.A);

   type Command is
     (No_Command,
      Copy_Command,         --  Ctrl+C, Ctrl+Shift+C, Ctrl+Insert
      Cut_Command,          --  Ctrl+X, Shift+Delete
      Paste_Command,        --  Ctrl+V, Shift+Insert
      Select_All_Command);  --  Ctrl+A

   function Command_Of (Item : Keys.Chord) return Command
   with Post => Command_Of'Result =
     (if Item.Modifiers (Keys.Alt) or else Item.Modifiers (Keys.Super) then No_Command
      elsif Item.Modifiers (Keys.Ctrl) and then Item.Pressed in Keys.C | Keys.Insert
      then Copy_Command
      elsif (Item.Modifiers (Keys.Ctrl) and then Item.Pressed = Keys.X) or else
        (Item.Modifiers (Keys.Shift) and then not Item.Modifiers (Keys.Ctrl)
         and then Item.Pressed = Keys.Delete)
      then Cut_Command
      elsif (Item.Modifiers (Keys.Ctrl) and then Item.Pressed = Keys.V) or else
        (Item.Modifiers (Keys.Shift) and then not Item.Modifiers (Keys.Ctrl)
         and then Item.Pressed = Keys.Insert)
      then Paste_Command
      elsif Item.Modifiers (Keys.Ctrl) and then not Item.Modifiers (Keys.Shift)
        and then Item.Pressed = Keys.A
      then Select_All_Command
      else No_Command);

   --  The clipboard authority a key press gives the focused surface.
   type Ticket is (No_Ticket, Copy_Ticket, Paste_Ticket);

   --  The key that activates the focused menu row or button: Enter, with
   --  neither Ctrl, Alt, nor Super. Like a pointer press it is the user's own
   --  gesture, so it may authorize a copy from a menu, never a paste.
   function Is_Activation_Key (Item : Keys.Chord) return Boolean is
     (Item.Pressed = Keys.Enter
      and then not Item.Modifiers (Keys.Ctrl)
      and then not Item.Modifiers (Keys.Alt)
      and then not Item.Modifiers (Keys.Super));

   function Ticket_Of (Item : Keys.Chord) return Ticket
   with Post =>
     (case Ticket_Of'Result is
        when Paste_Ticket =>
          Command_Of (Item) = Paste_Command,
        when Copy_Ticket =>
          Command_Of (Item) in Copy_Command | Cut_Command
          or else Is_Activation_Key (Item),
        when No_Ticket =>
          Command_Of (Item) not in Copy_Command | Cut_Command | Paste_Command
          and then not Is_Activation_Key (Item));

   --  Wire-word bridges for callers still passing protocol payload words
   --  (decoded through CuBit.Keys.Chord_Of).
   type Key_Code is new Interfaces.Unsigned_64;
   type Modifier_Bits is new Interfaces.Unsigned_64;

   function Command_Of
     (Code : Key_Code; Modifiers : Modifier_Bits) return Command is
     (Command_Of (Keys.Chord_Of (Interfaces.Unsigned_64 (Code),
                                 Interfaces.Unsigned_64 (Modifiers))));

   function Is_Activation_Key
     (Code : Key_Code; Modifiers : Modifier_Bits) return Boolean is
     (Is_Activation_Key (Keys.Chord_Of (Interfaces.Unsigned_64 (Code),
                                        Interfaces.Unsigned_64 (Modifiers))));

   function Ticket_Of
     (Code : Key_Code; Modifiers : Modifier_Bits) return Ticket is
     (Ticket_Of (Keys.Chord_Of (Interfaces.Unsigned_64 (Code),
                                Interfaces.Unsigned_64 (Modifiers))));

   --  A pointer press on the focused surface (a menu row, a Copy button):
   --  a copy ticket, never a paste ticket.
   Activation_Ticket : constant Ticket := Copy_Ticket;
end Clipboard_Chords;
