--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;

package body CCL.Setting_Codecs.Keymap_Override with SPARK_Mode is
   package R renames CuBit.Canonical_Readers;

   procedure Read_Keymap_Override
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Keymap_Override_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Keymap_Override");
      R.Expect (Source, Position, OK, " command => ");
      R.Read_Text (Source, Position, OK, Item.command);
      R.Expect (Source, Position, OK, " from_chord => ");
      R.Read_Text (Source, Position, OK, Item.from_chord);
      R.Expect (Source, Position, OK, " to_chord => ");
      R.Read_Text (Source, Position, OK, Item.to_chord);
      R.Expect (Source, Position, OK, ")");
   end Read_Keymap_Override;

   procedure Decode (Source : String; Item : out Keymap_Override_Value; Success : out Boolean) is
   begin
      Item := (others => <>);
      Success := R.Readable (Source) and then Source'Length in 1 .. R.Maximum_Canonical;
      if not Success then
         return;
      end if;
      declare
         Position : Positive := Source'First;
      begin
         Read_Keymap_Override (Source, Position, Success, Item);
         R.Finish (Source, Position, Success);
      end;
      if not Success then
         Item := (others => <>);
      end if;
   end Decode;
end CCL.Setting_Codecs.Keymap_Override;

