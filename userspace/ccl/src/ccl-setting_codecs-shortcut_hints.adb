--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;

package body CCL.Setting_Codecs.Shortcut_Hints with SPARK_Mode is
   package R renames CuBit.Canonical_Readers;

   procedure Read_Shortcut_Hints
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Shortcut_Hints_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Shortcut_Hints");
      R.Expect (Source, Position, OK, " show => ");
      R.Read_Boolean (Source, Position, OK, Item.show);
      R.Expect (Source, Position, OK, ")");
   end Read_Shortcut_Hints;

   procedure Decode (Source : String; Item : out Shortcut_Hints_Value; Success : out Boolean) is
   begin
      Item := (others => <>);
      Success := R.Readable (Source) and then Source'Length in 1 .. R.Maximum_Canonical;
      if not Success then
         return;
      end if;
      declare
         Position : Positive := Source'First;
      begin
         Read_Shortcut_Hints (Source, Position, Success, Item);
         R.Finish (Source, Position, Success);
      end;
      if not Success then
         Item := (others => <>);
      end if;
   end Decode;
end CCL.Setting_Codecs.Shortcut_Hints;

