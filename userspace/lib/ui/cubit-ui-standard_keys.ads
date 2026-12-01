------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The toolkit's standard chords (UI-049, UI-053): conventions every app
--  gets without declaring them, as typed chords for hints and dispatch.
--
--  @description
--  The clipboard's chords are the ones the Desktop issues clipboard tickets
--  for (Clipboard_Chords, proved; docs/clipboard.md): they are the
--  environment's gesture, so an app reserves them in its keymap
--  (Reserve_All) rather than binding them, and its menus show them from
--  here. They move to Super+C/X/V in a later slice (UI-052); until then
--  they stay Ctrl. tests/ui-keys checks they agree with Clipboard_Chords.
--
--  Accept and Cancel are what a focused dialog's default and cancel
--  buttons answer to ("OK [Enter]", "Cancel [Esc]").
------------------------------------------------------------------------------
with Clipboard_Chords;
with CuBit.Keys;
with CuBit.UI.Keymaps;

package CuBit.UI.Standard_Keys is
   package Keys renames CuBit.Keys;

   Copy         : Keys.Chord renames Clipboard_Chords.Copy_Chord;
   Copy_Insert  : Keys.Chord renames Clipboard_Chords.Copy_Insert_Chord;
   Cut          : Keys.Chord renames Clipboard_Chords.Cut_Chord;
   Cut_Delete   : Keys.Chord renames Clipboard_Chords.Cut_Delete_Chord;
   Paste        : Keys.Chord renames Clipboard_Chords.Paste_Chord;
   Paste_Insert : Keys.Chord renames Clipboard_Chords.Paste_Insert_Chord;
   --  Files copies full paths with Shift added (Copy + Shift).
   Copy_Shifted : Keys.Chord renames Clipboard_Chords.Copy_Shifted_Chord;
   Accept_Default : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Enter);
   Cancel : constant Keys.Chord := (Modifiers => Keys.No_Modifiers, Pressed => Keys.Escape);

   type Chord_List is array (Positive range <>) of Keys.Chord;
   CLIPBOARD : constant Chord_List :=
     [Copy, Copy_Insert, Cut, Cut_Delete, Paste, Paste_Insert, Copy_Shifted];

   --  Reserve every clipboard chord in an app's keymap; Refused counts the
   --  ones an app command already held (tests assert none).
   generic
      with package Map_Of is new CuBit.UI.Keymaps (<>);
   procedure Reserve_Clipboard (Map : in out Map_Of.Keymap; Refused : out Natural);
end CuBit.UI.Standard_Keys;
