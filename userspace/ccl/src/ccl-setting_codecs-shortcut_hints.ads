--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;
with CuBit.Canonical_Readers;

--  The typed setting desktop.input.show-shortcut-hints: a CCL Shortcut_Hints (CCL.Interfaces.Desktop_Input.SHORTCUT_HINTS_TYPE_SOURCE),
--  as Ada types, and Decode, which reads its canonical source
--  (CCL.Typed_Settings renders it; CuBit.Canonical_Readers).
package CCL.Setting_Codecs.Shortcut_Hints with SPARK_Mode, Pure is
   subtype Text is CuBit.Canonical_Readers.Text;
   type Shortcut_Hints_Value is record
      show : Boolean := False;
   end record;

   --  Item is the value when Success: Source is exactly the canonical
   --  source of a Shortcut_Hints. Otherwise Item is (others => <>).
   procedure Decode (Source : String; Item : out Shortcut_Hints_Value; Success : out Boolean)
   with Global => null, Always_Terminates;
end CCL.Setting_Codecs.Shortcut_Hints;

