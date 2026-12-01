--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;
with CuBit.Canonical_Readers;

--  The typed setting desktop.input.keymap.<member>: a CCL Keymap_Override (CCL.Interfaces.Desktop_Input.KEYMAP_OVERRIDE_TYPE_SOURCE),
--  as Ada types, and Decode, which reads its canonical source
--  (CCL.Typed_Settings renders it; CuBit.Canonical_Readers).
package CCL.Setting_Codecs.Keymap_Override with SPARK_Mode, Pure is
   subtype Text is CuBit.Canonical_Readers.Text;
   type Keymap_Override_Value is record
      command : Text := CuBit.Canonical_Readers.Empty_Text;
      from_chord : Text := CuBit.Canonical_Readers.Empty_Text;
      to_chord : Text := CuBit.Canonical_Readers.Empty_Text;
   end record;

   --  Item is the value when Success: Source is exactly the canonical
   --  source of a Keymap_Override. Otherwise Item is (others => <>).
   procedure Decode (Source : String; Item : out Keymap_Override_Value; Success : out Boolean)
   with Global => null, Always_Terminates;
end CCL.Setting_Codecs.Keymap_Override;

