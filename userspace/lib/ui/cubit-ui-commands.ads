------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Declarative command catalogue and keymap loader (UI-052): one typed place
--  for an application's command names, captions, descriptions, default chords,
--  name lookup, and "describe key" formatting.
--
--  @description
--  An application defines its Command enumeration, expression functions for
--  stable Name ("files.refresh"), Caption ("Refresh"), and Description, plus
--  an exhaustive Default_Table of primary/alternate chords. Instantiating
--  CuBit.UI.Commands gives it:
--    - Map: a CuBit.UI.Keymaps instance in the requested Layer;
--    - Load: binds every non-empty Primary (then Alternate) chord into Map so
--      Primary becomes each command's displayed Hint;
--    - Find_By_Name: resolves a settings/remap command name back to Command;
--    - Describe: formats "Ctrl+S: text.save - Save" from the live keymap;
--    - Names_Unique: verifies every command has a non-empty, unique Name.
--
--  Pure SPARK (level 2, tests/ui-keys); zero heap allocation.
------------------------------------------------------------------------------
with CuBit.Keys;
with CuBit.UI.Keymaps;

generic
   type Command is (<>);
   Layer : CuBit.Keys.Layer := CuBit.Keys.Application_Layer;
   with function Name (Item : Command) return String;
   with function Caption (Item : Command) return String;
   with function Description (Item : Command) return String is Caption;
package CuBit.UI.Commands with SPARK_Mode is
   package Keys renames CuBit.Keys;
   package Map is new CuBit.UI.Keymaps (Command, Layer);
   use type Keys.Chord;

   --  Default bindings for one command. Primary is bound first and becomes the
   --  command's Hint; Alternate is an optional second chord.
   type Default_Binding is record
      Primary   : Keys.Chord := Keys.No_Chord;
      Alternate : Keys.Chord := Keys.No_Chord;
   end record;
   type Default_Table is array (Command) of Default_Binding;

   --  Clear M and bind every non-empty Primary chord, then every non-empty
   --  Alternate chord. Refused counts any default that conflicted.
   procedure Load
     (M : out Map.Keymap; Defaults : Default_Table; Refused : out Natural)
     with Post => Map.Valid (M);

   --  Resolve a stable command Name back to its Command value.
   procedure Find_By_Name
     (Target_Name : String; Found : out Boolean; Item : out Command)
     with Post => (if Found then Name (Item) = Target_Name);

   --  True when every Command has a non-empty, pairwise-distinct Name.
   function Names_Unique return Boolean;

   --  Describe what Item currently runs in M ("Ctrl+S: save - Save file"), or
   --  "Ctrl+S: unbound" when Item is not bound to a command.
   MAXIMUM_DESCRIBE : constant := 512;
   function Describe (M : Map.Keymap; Item : Keys.Chord) return String
     with Pre  => Map.Valid (M),
          Post => Describe'Result'First = 1
                  and then Describe'Result'Length <= MAXIMUM_DESCRIBE;
end CuBit.UI.Commands;
