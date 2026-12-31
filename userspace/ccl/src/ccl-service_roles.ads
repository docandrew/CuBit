--  Generated from userspace/ccl/catalogs/native-runtime-services.ccl by
--  ccl-manifest --service-roles (CTX-002); do not edit. Regenerate with
--  make -C kernel setting-kinds after changing the service catalog.
pragma Ada_2022;
with Interfaces; use Interfaces;

package CCL.Service_Roles with SPARK_Mode, Pure is
   type Role_Tier is (Standard_Role, Admin_Control, TCB_Hardware);
   for Role_Tier use (Standard_Role => 0, Admin_Control => 1, TCB_Hardware => 2);

   function Catalog_Tier_Of (ID : Unsigned_32) return Role_Tier is
     (case ID is
         when 7 => TCB_Hardware,
         when 16 => TCB_Hardware,
         when 17 => TCB_Hardware,
         when 20 => Admin_Control,
         when 22 => Admin_Control,
         when 29 => TCB_Hardware,
         when 30 => TCB_Hardware,
         when 31 => Admin_Control,
         when 32 => TCB_Hardware,
         when 33 => Admin_Control,
         when 12 => Admin_Control,
         when 34 => TCB_Hardware,
         when 39 => TCB_Hardware,
         when 40 => TCB_Hardware,
         when 41 => TCB_Hardware,
         when 42 => Admin_Control,
         when 43 => TCB_Hardware,
         when 44 => Admin_Control,
         when 50 => Admin_Control,
         when 51 => TCB_Hardware,
         when 57 => Admin_Control,
         when 58 => Admin_Control,
         when 61 => Admin_Control,
         when 63 => TCB_Hardware,
         when 65 => Admin_Control,
         when 66 => Admin_Control,
         when 68 => Admin_Control,
         when 69 => TCB_Hardware,
         when 70 => TCB_Hardware,
         when 71 => TCB_Hardware,
         when 72 => TCB_Hardware,
         when 73 => TCB_Hardware,
         when 74 => Admin_Control,
         when 75 => TCB_Hardware,
         when 76 => TCB_Hardware,
         when 77 => TCB_Hardware,
         when 78 => TCB_Hardware,
         when 79 => TCB_Hardware,
         when 80 => TCB_Hardware,
         when 81 => TCB_Hardware,
         when 82 => TCB_Hardware,
         when 83 => TCB_Hardware,
         when 84 => TCB_Hardware,
         when others => Standard_Role);

   procedure Lookup_Service
     (Name  : String;
      Found : out Boolean;
      ID    : out Unsigned_32;
      Tier  : out Role_Tier)
   with Global => null,
        Post   => (if Found then Tier = Catalog_Tier_Of (ID));
end CCL.Service_Roles;
