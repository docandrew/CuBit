------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical SPARK codec for chords and `desktop.input.keymap.*` overrides
--  (UI-052): strict round-tripping between typed CuBit.Keys.Chord values and
--  the canonical CCL Keymap_Override setting strings.
--
--  @description
--  Chords serialize in CuBit.Keys.Image's canonical display order:
--  optional "Super+", "Ctrl+", "Alt+", "Shift+" prefixes followed by the
--  exact CuBit.Keys.Label of a non-modifier Known_Key (e.g. "Ctrl+Shift+T",
--  "F2", "Ctrl+Num +", "Ctrl+\"). Empty string "" encodes No_Chord (used in
--  to_chord to unbind).
--
--  Keymap overrides use the canonical CCL record syntax matching
--  CCL.Interfaces.Desktop_Input.KEYMAP_OVERRIDE_TYPE_SOURCE:
--    (Keymap_Override command => "files.refresh" from_chord => "F2" to_chord => "F11")
--
--  Pure SPARK (level 2, tests/ui-keys); zero allocation, no CCL dependency.
------------------------------------------------------------------------------
with CuBit.Keys;

package CuBit.UI.Keymap_Settings with SPARK_Mode is
   package Keys renames CuBit.Keys;
   use type Keys.Chord;

   MAXIMUM_CHORD_TEXT   : constant := 64;
   MAXIMUM_COMMAND_NAME : constant := 64;
   MAXIMUM_ENCODED      : constant := 320;

   subtype Command_Length is Natural range 0 .. MAXIMUM_COMMAND_NAME;
   subtype Command_Buffer is String (1 .. MAXIMUM_COMMAND_NAME);

   --  Canonical chord text: CuBit.Keys.Image (Item) for a valid chord, or ""
   --  for No_Chord / non-chords.
   function Encode_Chord (Item : Keys.Chord) return String
     with Post => Encode_Chord'Result'First = 1
                  and then Encode_Chord'Result'Length <= MAXIMUM_CHORD_TEXT;

   --  Strict canonical chord parser. When Allow_Empty is True, "" decodes to
   --  No_Chord with Success = True; otherwise "" is rejected. On failure,
   --  Item is No_Chord and Success is False.
   procedure Decode_Chord
     (Text        : String;
      Item        : out Keys.Chord;
      Success     : out Boolean;
      Allow_Empty : Boolean := False)
     with Global => null, Always_Terminates,
          Post =>
            (if not Success then Item = Keys.No_Chord
             elsif Text'Length = 0 then Allow_Empty and then Item = Keys.No_Chord
             else Keys.Is_Chord (Item));

   --  One user keymap override (`desktop.input.keymap.<app>.<command>`):
   --  moves Command's chord From_Chord to To_Chord (or unbinds From_Chord when
   --  To_Chord = No_Chord).
   type Value is record
      Command_Name : Command_Buffer := [others => ' '];
      Command_Len  : Command_Length := 0;
      From_Chord   : Keys.Chord := Keys.No_Chord;
      To_Chord     : Keys.Chord := Keys.No_Chord;
   end record;

   EMPTY_VALUE : constant Value := (others => <>);

   function Command_Of (Item : Value) return String is
     (Item.Command_Name (1 .. Item.Command_Len));

   function Make
     (Command_Name : String;
      From_Chord   : Keys.Chord;
      To_Chord     : Keys.Chord := Keys.No_Chord) return Value
     with Pre => Command_Name'Length in 1 .. MAXIMUM_COMMAND_NAME
                 and then Keys.Is_Chord (From_Chord)
                 and then (To_Chord = Keys.No_Chord or else Keys.Is_Chord (To_Chord));

   function Is_Valid (Item : Value) return Boolean is
     (Item.Command_Len > 0
      and then Keys.Is_Chord (Item.From_Chord)
      and then (Item.To_Chord = Keys.No_Chord or else Keys.Is_Chord (Item.To_Chord)));

   --  Encode a valid Keymap_Override into canonical CCL source (escaping "\"
   --  and """ as CuBit.Canonical_Readers expects).
   function Encode (Item : Value) return String
     with Pre  => Is_Valid (Item),
          Post => Encode'Result'First = 1
                  and then Encode'Result'Length in 1 .. MAXIMUM_ENCODED;

   --  Decode canonical CCL Keymap_Override source. Rejects trailing garbage,
   --  unknown/malformed chords, empty command names, or non-canonical syntax.
   procedure Decode (Source : String; Item : out Value; Success : out Boolean)
     with Global => null, Always_Terminates,
          Post => (if Success then Is_Valid (Item) else Item = EMPTY_VALUE);
end CuBit.UI.Keymap_Settings;
