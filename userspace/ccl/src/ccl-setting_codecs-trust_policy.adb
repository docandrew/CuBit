--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;

package body CCL.Setting_Codecs.Trust_Policy with SPARK_Mode is
   package R renames CuBit.Canonical_Readers;

   procedure Read_Policy_Auth
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Policy_Auth_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      Item := Policy_Auth_Value'First;
      if not OK then
         return;
      elsif R.Next_Is_Word (Source, Position, "Policy_Auth.Password") then
         R.Expect_Word (Source, Position, OK, "Policy_Auth.Password");
         Item := Password;
      elsif R.Next_Is_Word (Source, Position, "Policy_Auth.Hardware_Key") then
         R.Expect_Word (Source, Position, OK, "Policy_Auth.Hardware_Key");
         Item := Hardware_Key;
      elsif R.Next_Is_Word (Source, Position, "Policy_Auth.Federated_MFA") then
         R.Expect_Word (Source, Position, OK, "Policy_Auth.Federated_MFA");
         Item := Federated_MFA;
      else
         OK := False;
      end if;
   end Read_Policy_Auth;

   procedure Read_Trust_Policy
     (Source : String; Position : in out Positive; OK : in out Boolean; Item : out Trust_Policy_Value)
   with Always_Terminates,
     Pre => R.In_Source (Source, Position),
     Post => R.In_Source (Source, Position) and then Position >= Position'Old
   is
   begin
      R.Expect (Source, Position, OK, "(Trust_Policy");
      R.Expect (Source, Position, OK, " admin_min_auth => ");
      Read_Policy_Auth (Source, Position, OK, Item.admin_min_auth);
      R.Expect (Source, Position, OK, " require_admin_presence => ");
      R.Read_Boolean (Source, Position, OK, Item.require_admin_presence);
      R.Expect (Source, Position, OK, " require_admin_confirm => ");
      R.Read_Boolean (Source, Position, OK, Item.require_admin_confirm);
      R.Expect (Source, Position, OK, ")");
   end Read_Trust_Policy;

   procedure Decode (Source : String; Item : out Trust_Policy_Value; Success : out Boolean) is
   begin
      Item := (others => <>);
      Success := R.Readable (Source) and then Source'Length in 1 .. R.Maximum_Canonical;
      if not Success then
         return;
      end if;
      declare
         Position : Positive := Source'First;
      begin
         Read_Trust_Policy (Source, Position, Success, Item);
         R.Finish (Source, Position, Success);
      end;
      if not Success then
         Item := (others => <>);
      end if;
   end Decode;
end CCL.Setting_Codecs.Trust_Policy;

