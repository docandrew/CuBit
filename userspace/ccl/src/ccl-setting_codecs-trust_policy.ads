--  Generated from userspace/ccl/interfaces/settings/ by
--  ccl-manifest --setting-codecs (CAP-003); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the catalog or a type.
pragma Ada_2022;
with CuBit.Canonical_Readers;

--  The typed setting trust.policy: a CCL Trust_Policy (CCL.Interfaces.Trust_Policy.TYPE_SOURCE),
--  as Ada types, and Decode, which reads its canonical source
--  (CCL.Typed_Settings renders it; CuBit.Canonical_Readers).
package CCL.Setting_Codecs.Trust_Policy with SPARK_Mode, Pure is
   subtype Text is CuBit.Canonical_Readers.Text;
   type Policy_Auth_Value is (Password, Hardware_Key, Federated_MFA);
   type Trust_Policy_Value is record
      admin_min_auth : Policy_Auth_Value := Policy_Auth_Value'First;
      require_admin_presence : Boolean := False;
      require_admin_confirm : Boolean := False;
   end record;

   --  Item is the value when Success: Source is exactly the canonical
   --  source of a Trust_Policy. Otherwise Item is (others => <>).
   procedure Decode (Source : String; Item : out Trust_Policy_Value; Success : out Boolean)
   with Global => null, Always_Terminates;
end CCL.Setting_Codecs.Trust_Policy;

