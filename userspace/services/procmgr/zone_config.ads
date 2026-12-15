-------------------------------------------------------------------------------
--  CuBit procmgr
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK translation from typed CCL `trust.zone.*` and `trust.policy`
--  settings into Domain_Policy records and Principal_Kind values (CTX-002).
--
--  @description
--  procmgr knows zero user-facing Trust Zones, Desktop/Server profiles, or
--  hardcoded service-role tier maps ahead of time:
--    * Every boot Zone, runtime principal template (`template => true`),
--      shared RO asset list (`trust.system-ro`), and admin authentication
--      evidence floor (`trust.policy`) is declared in configuration;
--    * Built-in role names and tiers come from the generated catalog package
--      CCL.Service_Roles (derived directly from native-runtime-services.ccl);
--    * Dynamically installed services may also be referenced by numeric
--      `role:<N>` syntax in config and have their effective Role_Tier enforced
--      at runtime from their signed manifest and live provider registration.
--  This unit proves in SPARK that:
--    * Catalog TCB_Hardware roles can NEVER be enabled via configuration;
--    * Catalog Admin_Control roles can ONLY be enabled when
--      Domain_Policy.Can_Delegate_Admin_Roles holds under Auth_Floor;
--    * Offline and Public_Web network profiles enforce their LAN and
--      connection-cap bounds regardless of other config fields;
--    * Bare "@system" / "@system/" paths are never admitted as Zone places.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Service_Roles;
with CCL.Setting_Codecs.Trust_Policy;
with CCL.Setting_Codecs.Trust_Zone;
with CuBit.Canonical_Readers;
with Domain_Policy;
with Domain_Registry;
with Launch_Attenuation;
with Session_Launch;

package Zone_Config with
   SPARK_Mode => On,
   Pure
is
   package SR   renames CCL.Service_Roles;
   package TP   renames CCL.Setting_Codecs.Trust_Policy;
   package TZ   renames CCL.Setting_Codecs.Trust_Zone;
   package CR   renames CuBit.Canonical_Readers;
   package DP   renames Domain_Policy;
   package DR   renames Domain_Registry;
   package LAtt renames Launch_Attenuation;
   package SL   renames Session_Launch;

   use type DP.Network_Profile;
   use type SR.Role_Tier;
   use type TZ.Zone_Network_Value;
   use type TZ.Zone_Port_Value;

   function To_DP_Tier (T : SR.Role_Tier) return DP.Role_Tier is
     (case T is
         when SR.Standard_Role => DP.Standard_Role,
         when SR.Admin_Control => DP.Admin_Control,
         when SR.TCB_Hardware  => DP.TCB_Hardware)
   with Global => null;

   function To_Principal_Kind (P : TZ.Zone_Principal_Value) return DP.Principal_Kind is
     (case P is
         when TZ.Standard_User    => DP.Standard_User,
         when TZ.Machine_Owner    => DP.Machine_Owner,
         when TZ.Admin_User       => DP.Admin_User,
         when TZ.Autonomous_Agent => DP.Autonomous_Agent,
         when TZ.Ephemeral_Guest  => DP.Ephemeral_Guest)
   with Global => null;

   function To_Admin_Auth_Policy (Cfg : TP.Trust_Policy_Value) return DP.Admin_Auth_Policy is
     (Min_Auth               =>
        (case Cfg.admin_min_auth is
            when TP.Password      => DP.Password_Or_PIN,
            when TP.Hardware_Key  => DP.Hardware_Key,
            when TP.Federated_MFA => DP.Federated_MFA),
      Require_Local_Presence => Cfg.require_admin_presence,
      Require_Recent_Confirm => Cfg.require_admin_confirm)
   with Global => null;

   --  Map one service role token (either a canonical catalog name from
   --  CCL.Service_Roles or a dynamic numeric token "role:<N>") to its
   --  Service_Role_Index. Catalog TCB_Hardware roles are never returned;
   --  catalog Admin_Control roles require Allow_Admin = True.
   procedure Parse_Role_Name
     (Token       : String;
      Allow_Admin : Boolean;
      Found       : out Boolean;
      Role        : out DP.Service_Role_Index)
   with
      Global => null,
      Post   =>
        (if Found then
            SR.Catalog_Tier_Of (Unsigned_32 (Role)) /= SR.TCB_Hardware)
        and then
        (if Found and then not Allow_Admin then
            SR.Catalog_Tier_Of (Unsigned_32 (Role)) /= SR.Admin_Control);

   --  Parse a space-separated list of service role tokens into a Role_Set.
   --  Unknown names, catalog TCB_Hardware roles, and (when Allow_Admin is False)
   --  catalog Admin_Control roles are ignored (fail-closed).
   function Parse_Role_Set
     (Text        : String;
      Allow_Admin : Boolean := False) return DP.Role_Set
   with
      Global => null,
      Post   =>
        (for all R in DP.Service_Role_Index =>
           (if SR.Catalog_Tier_Of (Unsigned_32 (R)) = SR.TCB_Hardware then
               not Parse_Role_Set'Result (R)))
        and then
        (if not Allow_Admin then
           (for all R in DP.Service_Role_Index =>
              (if SR.Catalog_Tier_Of (Unsigned_32 (R)) = SR.Admin_Control then
                  not Parse_Role_Set'Result (R))));

   --  Whether a configured filesystem place token is safe to grant as a Zone
   --  home or attached place: must be non-empty printable ASCII without
   --  whitespace/NUL, start with '@', never end with '/', never contain "..",
   --  "//", or "/./" / trailing "/.", and never expose bare "@system".
   function Safe_Place_Path (Path : String) return Boolean is
     (Path'Length >= 2
      and then Path (Path'First) = '@'
      and then Path (Path'Last) /= '/'
      and then Path /= "@system"
      and then (for all C of Path => C in '!' .. '~')
      and then (for all I in Path'First .. Path'Last - 1 =>
                  not (Path (I) = '.' and then Path (I + 1) = '.')
                  and then not (Path (I) = '/' and then Path (I + 1) = '/'))
      and then not (Path (Path'Last - 1) = '/' and then Path (Path'Last) = '.')
      and then (if Path'Length >= 3 then
                   (for all I in Path'First .. Path'Last - 2 =>
                      not (Path (I) = '/' and then Path (I + 1) = '.'
                           and then Path (I + 2) = '/'))))
   with Global => null;

   --  Whether a relative sub-path under a parent Zone's storage root is safe
   --  (e.g. "Shared/Dave", "Blog/public"): non-empty printable ASCII without
   --  leading/trailing '/', '@', "..", "//", "/./", "./", or "/." so joining
   --  Parent_Home & "/" & Sub can never escape Parent_Home.
   function Safe_Relative_Subpath (Sub : String) return Boolean is
     (Sub'Length >= 1
      and then Sub (Sub'First) /= '/'
      and then Sub (Sub'Last) /= '/'
      and then Sub /= "."
      and then (for all C of Sub => C in '!' .. '~' and then C /= '@')
      and then (for all I in Sub'First .. Sub'Last - 1 =>
                  not (Sub (I) = '.' and then Sub (I + 1) = '.')
                  and then not (Sub (I) = '/' and then Sub (I + 1) = '/'))
      and then (if Sub'Length >= 2 then
                   not (Sub (Sub'First) = '.' and then Sub (Sub'First + 1) = '/')
                   and then not (Sub (Sub'Last - 1) = '/' and then Sub (Sub'Last) = '.'))
      and then (if Sub'Length >= 3 then
                   (for all I in Sub'First .. Sub'Last - 2 =>
                      not (Sub (I) = '/' and then Sub (I + 1) = '.'
                           and then Sub (I + 2) = '/'))))
   with Global => null;

   --  Convert a decoded CCL Trust_Zone setting into a Domain_Spec, Principal_Kind,
   --  and 24-bit accent color under the machine's configured Auth_Floor.
   --  Valid is False if Label is empty or Home is unsafe.
   procedure To_Domain_Spec
     (Cfg          : TZ.Trust_Zone_Value;
      Segment_Slot : DP.Path_Segment_Id;
      Principal    : out DP.Principal_Kind;
      Spec         : out DP.Domain_Spec;
      Accent_RGB   : out Unsigned_32;
      Valid        : out Boolean;
      Auth_Floor   : DP.Admin_Auth_Policy := DP.Password_Admin_Policy)
   with
      Global => null,
      Post   =>
        (for all R in DP.Service_Role_Index =>
           (if SR.Catalog_Tier_Of (Unsigned_32 (R)) = SR.TCB_Hardware then
               not Spec.Envelope.Allowed_Roles (R)))
        and then
        (if not DP.Can_Delegate_Admin_Roles (Principal, Spec, Auth_Floor) then
           (for all R in DP.Service_Role_Index =>
              (if SR.Catalog_Tier_Of (Unsigned_32 (R)) = SR.Admin_Control then
                  not Spec.Envelope.Allowed_Roles (R))))
        and then
        (if Valid and then Cfg.network.profile = TZ.None then
           Spec.Envelope.Network.Profile = DP.No_Network
           and then not Spec.Envelope.Network.Allow_LAN
           and then Spec.Envelope.Network.Max_Connections = 0)
        and then
        (if Valid and then Cfg.network.profile = TZ.Public_Web then
           Spec.Envelope.Network.Profile = DP.Public_Web_Only
           and then not Spec.Envelope.Network.Allow_LAN);

end Zone_Config;
