-------------------------------------------------------------------------------
--  CuBit procmgr
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain policy, 3-part Envelope attenuation, Principal & Presence
--  Claims, RBAC templates, and optional MILS Classification_Rank guard
--  (CTX-001, DP-1 & DP-2).
--
--  @description
--  Pure SPARK, proved at gnatprove level 2 with 0 pragma Assume
--  (tests/domain-policy). Generalizes Session_Launch.Envelope and
--  Launch_Attenuation so each Trust Domain carries a hard 3-part ceiling:
--    1. Capabilities & Allowed Service Roles (who processes may talk to);
--    2. Namespace Ceilings (storage root, network profile/cap, debug/sub-domains);
--    3. Monotonic attenuation rules (App_Manifest ∩ Domain.Envelope;
--       Child.Envelope ⊆ Parent.Envelope; Shielded never downgrades;
--       Classification_Rank never silently lowers on sub-domain spawn).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Control_ABI;
with Launch_Attenuation;
with Session_Launch;

package Domain_Policy with
   SPARK_Mode => On,
   Pure
is
   package DCA  renames Domain_Control_ABI;
   package LAtt renames Launch_Attenuation;
   package SL   renames Session_Launch;
   use type DCA.Principal_ID;

   ---------------------------------------------------------------------------
   --  1. Service role allowlist & manifest-declared Role_Tier (pure mechanism)
   ---------------------------------------------------------------------------
   Max_Service_Roles : constant := 128;
   type Service_Role_Index is range 0 .. Max_Service_Roles - 1;
   type Role_Set is array (Service_Role_Index) of Boolean;

   No_Roles : constant Role_Set := [others => False];

   --  Sensitivity tier declared by each service's signed manifest or service
   --  catalog (and enforced dynamically at runtime for installed hardware
   --  drivers/services without hardcoding role-number tables in Domain_Policy):
   --    * Standard_Role: ordinary user-session service
   --    * Admin_Control: delegatable admin control (policy-gated Owner/Admin)
   --    * TCB_Hardware:  irreducible TCB / raw-hardware service (System only)
   type Role_Tier is (Standard_Role, Admin_Control, TCB_Hardware);

   --  Core architectural role numbers used only by structural tests/presets
   --  and Ephemeral Guest / Debug_Observe hooks (never used as a hardcoded
   --  TCB/Admin tier map — tiers come from service manifests and the catalog).
   Role_Netstack           : constant Service_Role_Index := 3;
   Role_Process_Manager    : constant Service_Role_Index := 4;
   Role_Filesystem         : constant Service_Role_Index := 6;
   Role_Device_Manager     : constant Service_Role_Index := 7;
   Role_Mixer              : constant Service_Role_Index := 9;
   Role_Config             : constant Service_Role_Index := 11;
   Role_Netmgr             : constant Service_Role_Index := 12;
   Role_Logstore           : constant Service_Role_Index := 13;
   Role_Desktop            : constant Service_Role_Index := 15;
   Role_Display            : constant Service_Role_Index := 16;
   Role_GPU                : constant Service_Role_Index := 17;
   Role_Clock              : constant Service_Role_Index := 19;
   Role_Mixer_Control      : constant Service_Role_Index := 20;
   Role_Log_Observer       : constant Service_Role_Index := 21;
   Role_Clock_Control      : constant Service_Role_Index := 22;
   Role_TLS                : constant Service_Role_Index := 23;
   Role_Metrics            : constant Service_Role_Index := 24;
   Role_Metrics_Observer   : constant Service_Role_Index := 25;
   Role_Process_Observer   : constant Service_Role_Index := 26;
   Role_Log_Control        : constant Service_Role_Index := 27;
   Role_Lexicon            : constant Service_Role_Index := 28;
   Role_ACPI               : constant Service_Role_Index := 29;
   Role_Disk_Install       : constant Service_Role_Index := 30;
   Role_Installer          : constant Service_Role_Index := 31;
   Role_I2C                : constant Service_Role_Index := 32;
   Role_WiFi               : constant Service_Role_Index := 33;
   Role_GPIO               : constant Service_Role_Index := 34;
   Role_LLM                : constant Service_Role_Index := 37;
   Role_Secrets            : constant Service_Role_Index := 38;
   Role_Display_Capture    : constant Service_Role_Index := 39;
   Role_ACPI_PCI_Windows   : constant Service_Role_Index := 40;
   Role_ACPI_Power         : constant Service_Role_Index := 41;
   Role_Power              : constant Service_Role_Index := 42;
   Role_Power_Desktop      : constant Service_Role_Index := 43;
   Role_Power_Console      : constant Service_Role_Index := 44;
   Role_Launch             : constant Service_Role_Index := 45;
   Role_Launch_Remote      : constant Service_Role_Index := 46;
   Role_Debug_Target       : constant Service_Role_Index := 47;
   Role_Debug_Session      : constant Service_Role_Index := 48;
   Role_Power_Sources      : constant Service_Role_Index := 49;
   Role_Graphics_Observer  : constant Service_Role_Index := 50;
   Role_Graphics_Poster    : constant Service_Role_Index := 51;
   Role_Launcher           : constant Service_Role_Index := 52;
   Role_File_Picker        : constant Service_Role_Index := 53;
   Role_HWKey              : constant Service_Role_Index := 54;
   Role_Power_Profile      : constant Service_Role_Index := 55;
   Role_Snapshots_Observer : constant Service_Role_Index := 56;
   Role_Snapshots_Control  : constant Service_Role_Index := 57;
   Role_Domain_Control     : constant Service_Role_Index := 58;
   Role_Printer            : constant Service_Role_Index := 59;
   Role_USB_Audio          : constant Service_Role_Index := 60;
   Role_Device_Observer    : constant Service_Role_Index := 61;
   Role_Models             : constant Service_Role_Index := 62;
   Role_TPM                : constant Service_Role_Index := 63;
   Role_Camera             : constant Service_Role_Index := 64;
   Role_Bluetooth          : constant Service_Role_Index := 65;
   Role_Bluetooth_Admin    : constant Service_Role_Index := 65;
   Role_Audio_Capture      : constant Service_Role_Index := 66;
   Role_Bluetooth_Observer : constant Service_Role_Index := 67;
   Role_Camera_Observer    : constant Service_Role_Index := 68;
   Role_Mixer_BT_Sink      : constant Service_Role_Index := 69;
   Role_Devmgr_USB_BT        : constant Service_Role_Index := 70;
   Role_Devmgr_USB_Video     : constant Service_Role_Index := 71;
   Role_HWKey_Vault          : constant Service_Role_Index := 72;
   Role_Secrets_Builder      : constant Service_Role_Index := 73;
   Role_Secrets_Admin        : constant Service_Role_Index := 74;
   Role_TLS_Login_Helper     : constant Service_Role_Index := 75;
   Role_Secrets_Login_Helper : constant Service_Role_Index := 76;
   Role_TPM_Vault            : constant Service_Role_Index := 77;
   Role_ACPI_Devices         : constant Service_Role_Index := 78;
   Role_Secrets_Policy       : constant Service_Role_Index := 79;
   Role_TLS_Policy           : constant Service_Role_Index := 80;
   Role_Devmgr_Guest_Tools   : constant Service_Role_Index := 81;
   Max_Built_In_Role         : constant Service_Role_Index := 81;

   function Roles_Covered (Child, Parent : Role_Set) return Boolean is
     (for all R in Service_Role_Index => (if Child (R) then Parent (R)));

   function Intersect_Roles (A, B : Role_Set) return Role_Set is
     ([for R in Service_Role_Index => A (R) and then B (R)]);

   ---------------------------------------------------------------------------
   --  2. Namespace ceilings (hierarchical storage path prefix & network)
   ---------------------------------------------------------------------------
   Max_Path_Segments : constant := 8;
   subtype Path_Depth is Natural range 0 .. Max_Path_Segments;
   subtype Path_Index is Positive range 1 .. Max_Path_Segments;

   type Path_Segment_Id is mod 2 ** 32;
   No_Segment : constant Path_Segment_Id := 0;

   type Path_Segments is array (Path_Index) of Path_Segment_Id;

   --  Component-boundary path scope: e.g. [Root_Work, Subdir_Docs, ...].
   --  Comparing segment-by-segment guarantees /domains/work never matches
   --  /domains/work2 and enables hierarchical sub-path narrowing.
   type Storage_Path is record
      Depth    : Path_Depth := 0;
      Segments : Path_Segments := [others => No_Segment];
   end record;

   Empty_Path : constant Storage_Path := (Depth => 0, Segments => [others => No_Segment]);

   function Path_Valid (P : Storage_Path) return Boolean is
     (P.Depth > 0
      and then (for all I in Path_Index =>
                  (if I <= P.Depth then P.Segments (I) /= No_Segment
                   else P.Segments (I) = No_Segment)));

   --  Child lies within (at or below) Parent along exact segment boundaries.
   function Path_Within (Child, Parent : Storage_Path) return Boolean is
     (Path_Valid (Parent)
      and then Path_Valid (Child)
      and then Parent.Depth <= Child.Depth
      and then (for all I in Path_Index =>
                  (if I <= Parent.Depth then Child.Segments (I) = Parent.Segments (I))));

   type Byte_Quota is new Unsigned_64;
   Unbounded_Quota : constant Byte_Quota := 0;

   type Storage_Ceiling is record
      Has_Root        : Boolean := False;
      Root_Path       : Storage_Path := Empty_Path;
      Allow_Write     : Boolean := False;
      Allow_System_RO : Boolean := False;
      Ephemeral       : Boolean := True;
      Quota_Bytes     : Byte_Quota := Unbounded_Quota;
   end record;

   No_Storage : constant Storage_Ceiling := (others => <>);

   --  Byte-quota attenuation: Unbounded_Quota (0) means unbounded; any nonzero
   --  parent cap forces every child to carry a nonzero cap <= Parent_Quota.
   function Quota_Covered (Child_Quota, Parent_Quota : Byte_Quota) return Boolean is
     (if Parent_Quota = Unbounded_Quota then True
      else Child_Quota /= Unbounded_Quota and then Child_Quota <= Parent_Quota);

   function Attenuate_Quota (Parent_Quota, Requested_Quota : Byte_Quota) return Byte_Quota is
     (if Parent_Quota = Unbounded_Quota then Requested_Quota
      elsif Requested_Quota = Unbounded_Quota then Parent_Quota
      else Byte_Quota'Min (Parent_Quota, Requested_Quota));

   --  Child storage lies within Parent: either Child has no root, or Child's
   --  Root_Path is a hierarchical sub-path of Parent's Root_Path with subset
   --  write/system-RO rights, monotonic byte quota, and never weakens an
   --  ephemeral parent into persistent storage.
   function Storage_Covered (Child, Parent : Storage_Ceiling) return Boolean is
     ((if Child.Has_Root then
          Parent.Has_Root and then Path_Within (Child.Root_Path, Parent.Root_Path))
      and then (if Child.Allow_Write then Child.Has_Root and then Parent.Allow_Write)
      and then (if Child.Allow_System_RO then Parent.Allow_System_RO)
      and then (if Parent.Ephemeral then Child.Ephemeral)
      and then Quota_Covered (Child.Quota_Bytes, Parent.Quota_Bytes));

   function Attenuate_Storage (Parent, Requested : Storage_Ceiling) return Storage_Ceiling
   with
      Post => Storage_Covered (Attenuate_Storage'Result, Parent);

   type Network_Profile is
     (No_Network,
      Public_Web_Only,
      Restricted_CIDR,
      Standard_Outbound);

   Max_Domain_Connections : constant := 1_024;
   subtype Connection_Limit is Natural range 0 .. Max_Domain_Connections;

   type Port_Number is range 0 .. 65_535;
   No_Port : constant Port_Number := 0;

   type Network_Ceiling is record
      Profile           : Network_Profile  := No_Network;
      Allow_LAN         : Boolean          := False;
      Max_Connections   : Connection_Limit := 0;
      Allow_Listen      : Boolean          := False;
      Listen_Port_First : Port_Number      := No_Port;
      Listen_Port_Last  : Port_Number      := No_Port;
   end record;

   No_Network_Ceiling : constant Network_Ceiling := (others => <>);

   function Listen_Range_Valid (N : Network_Ceiling) return Boolean is
     (if N.Allow_Listen then
         N.Profile /= No_Network
         and then N.Listen_Port_First >= 1
         and then N.Listen_Port_First <= N.Listen_Port_Last
      else
         N.Listen_Port_First = No_Port
         and then N.Listen_Port_Last = No_Port);

   function Listen_Covered (Child, Parent : Network_Ceiling) return Boolean is
     (if Child.Allow_Listen then
         Parent.Allow_Listen
         and then Listen_Range_Valid (Child)
         and then Listen_Range_Valid (Parent)
         and then Child.Listen_Port_First >= Parent.Listen_Port_First
         and then Child.Listen_Port_Last <= Parent.Listen_Port_Last
      else
         Child.Listen_Port_First = No_Port
         and then Child.Listen_Port_Last = No_Port);

   function Profile_Covered (Child, Parent : Network_Profile) return Boolean is
     (Child = No_Network
      or else Child = Parent
      or else (Parent = Standard_Outbound
               and then Child in Public_Web_Only | Restricted_CIDR));

   function Network_Covered (Child, Parent : Network_Ceiling) return Boolean is
     (Profile_Covered (Child.Profile, Parent.Profile)
      and then (if Child.Allow_LAN then Parent.Allow_LAN)
      and then (if Child.Profile = No_Network then
                   not Child.Allow_LAN
                   and then Child.Max_Connections = 0
                   and then not Child.Allow_Listen
                   and then Child.Listen_Port_First = No_Port
                   and then Child.Listen_Port_Last = No_Port)
      and then Child.Max_Connections <= Parent.Max_Connections
      and then Listen_Covered (Child, Parent));

   function Attenuate_Network (Parent, Requested : Network_Ceiling) return Network_Ceiling
   with
      Post => Network_Covered (Attenuate_Network'Result, Parent)
              and then (if not Requested.Allow_LAN then
                           not Attenuate_Network'Result.Allow_LAN)
              and then (if not Requested.Allow_Listen then
                           not Attenuate_Network'Result.Allow_Listen)
              and then (if Requested.Profile = No_Network then
                           Attenuate_Network'Result.Profile = No_Network);

   --  Strip all interactive Desktop/Display/GPU/Audio roles when spawning a
   --  headless child service or share Zone (Phase 3B).
   function Strip_Desktop_Roles (Roles : Role_Set) return Role_Set is
     ([for R in Service_Role_Index =>
         Roles (R)
         and then R /= Role_Desktop
         and then R /= Role_Display
         and then R /= Role_GPU
         and then R /= Role_Mixer
         and then R /= Role_Mixer_Control
         and then R /= Role_File_Picker
         and then R /= Role_Launcher])
   with
      Post => Roles_Covered (Strip_Desktop_Roles'Result, Roles)
              and then not Strip_Desktop_Roles'Result (Role_Desktop);

   ---------------------------------------------------------------------------
   --  3. The 3-part Domain_Envelope (DP-1)
   ---------------------------------------------------------------------------
   Max_Subdomain_Depth : constant := 7;
   subtype Subdomain_Depth is Natural range 0 .. Max_Subdomain_Depth;

   type Domain_Envelope is record
      Kinds               : SL.Kind_Set := [others => False];
      Service_Rights      : LAtt.Rights_Mask := 0;
      Allowed_Roles       : Role_Set := No_Roles;
      Storage             : Storage_Ceiling := No_Storage;
      Network             : Network_Ceiling := No_Network_Ceiling;
      Allow_Debug_Observe : Boolean := False;
      Allow_Subdomains    : Boolean := False;
      Subdomain_Budget    : Subdomain_Depth := 0;
   end record;

   Empty_Envelope : constant Domain_Envelope := (others => <>);

   function Kinds_Covered (Child, Parent : SL.Kind_Set) return Boolean is
     (for all K in SL.Request_Kind => (if Child (K) then Parent (K)));

   function Envelope_Covered (Child, Parent : Domain_Envelope) return Boolean is
     (Kinds_Covered (Child.Kinds, Parent.Kinds)
      and then LAtt.Covers (Parent.Service_Rights, Child.Service_Rights)
      and then Roles_Covered (Child.Allowed_Roles, Parent.Allowed_Roles)
      and then Storage_Covered (Child.Storage, Parent.Storage)
      and then Network_Covered (Child.Network, Parent.Network)
      and then (if Child.Allow_Debug_Observe then Parent.Allow_Debug_Observe)
      and then (if Child.Allow_Subdomains then Parent.Allow_Subdomains)
      and then Child.Subdomain_Budget <= Parent.Subdomain_Budget);

   function Attenuate_Envelope (Parent, Requested : Domain_Envelope) return Domain_Envelope
   with
      Post => Envelope_Covered (Attenuate_Envelope'Result, Parent);

   --  Whether a manifest request for (Kind, Role, Asked_Rights) is admitted
   --  inside Env.
   function Service_Request_Admitted
     (Env          : Domain_Envelope;
      Kind         : SL.Request_Kind;
      Role         : Service_Role_Index;
      Asked_Rights : LAtt.Rights_Mask) return Boolean is
     (Env.Kinds (Kind)
      and then (if Kind in SL.Service | SL.Observation | SL.Startup_Only_Control then
                   Env.Allowed_Roles (Role)
                   and then LAtt.Covers (Env.Service_Rights, Asked_Rights)));

   ---------------------------------------------------------------------------
   --  4. Principal & Presence Claims + Optional MILS Classification_Rank (DP-2)
   ---------------------------------------------------------------------------
   subtype Classification_Rank is Natural range 0 .. 4;
   Unranked_Peer : constant Classification_Rank := 0;

   type Auth_Strength is (Unauthenticated, Password_Or_PIN, Hardware_Key, Federated_MFA);
   type Presence_Kind is (Unattended, Remote, Local_Keyboard, Local_Touch);
   type Claim_Issuer is
     (Issuer_None,
      Issuer_Local_Owner,
      Issuer_Local_Password,
      Issuer_Hardware_Key,
      Issuer_Federated_IdP);

   --  Three-way authority split: Machine_Owner vs. Admin_User vs. Principals
   --  (Human, Autonomous_Agent, Ephemeral_Guest).
   type Principal_Kind is
     (System_Principal,
      Machine_Owner,
      Admin_User,
      Standard_User,
      Autonomous_Agent,
      Ephemeral_Guest);

   function Is_Local_Presence (P : Presence_Kind) return Boolean is
     (P in Local_Keyboard | Local_Touch);

   function Can_Manage_Ownership (Caller : Principal_Kind) return Boolean is
     (Caller in System_Principal | Machine_Owner);

   function Can_Administer_Principal
     (Caller : Principal_Kind;
      Target : Principal_Kind) return Boolean
   is
     (Caller in System_Principal | Machine_Owner | Admin_User
      and then (if Target = Machine_Owner then
                   Caller in System_Principal | Machine_Owner));

   subtype Principal_Id_Value is DCA.Principal_ID;
   No_Principal : constant Principal_Id_Value := DCA.No_Principal;

   type Principal_Claims is record
      Authenticated      : Boolean := False;
      Principal_Id       : Principal_Id_Value := No_Principal;
      Auth               : Auth_Strength := Unauthenticated;
      Presence           : Presence_Kind := Unattended;
      Confirmed_Recently : Boolean := False;
      Issuer             : Claim_Issuer := Issuer_None;
   end record;

   Unauthenticated_Claims : constant Principal_Claims := (others => <>);

   type Claim_Requirement is record
      Require_Auth           : Boolean := True;
      Min_Auth               : Auth_Strength := Password_Or_PIN;
      Require_Local_Presence : Boolean := False;
      Require_Recent_Confirm : Boolean := False;
   end record;

   function Satisfies_Claims
     (Held : Principal_Claims;
      Req  : Claim_Requirement) return Boolean is
     ((if Req.Require_Auth then
          Held.Authenticated
          and then Held.Principal_Id /= No_Principal
          and then Held.Auth >= Req.Min_Auth)
      and then (if Req.Require_Local_Presence then
                   Is_Local_Presence (Held.Presence))
      and then (if Req.Require_Recent_Confirm then
                   Held.Confirmed_Recently));

   type Domain_Spec is record
      Envelope      : Domain_Envelope := Empty_Envelope;
      Shielded      : Boolean := False;
      Rank          : Classification_Rank := Unranked_Peer;
      Unlock_Claims : Claim_Requirement := (others => <>);
   end record;

   --  Neither Admin_User nor Machine_Owner bypasses Unlock_Claims to read a
   --  sealed Zone (they may revoke/wipe a Zone, never read sealed secrets
   --  without satisfying its Unlock_Claims).
   function Can_Access_Sealed_Zone
     (Target_Spec : Domain_Spec;
      Held        : Principal_Claims) return Boolean
   is
     (Satisfies_Claims (Held, Target_Spec.Unlock_Claims));

   --  Monotonic claim-requirement strengthening: a child sub-domain may never
   --  weaken its parent's Unlock_Claims (auth, presence, or recent-confirm).
   function Claims_At_Least_As_Strong
     (Child, Parent : Claim_Requirement) return Boolean is
     ((if Parent.Require_Auth then
          Child.Require_Auth and then Child.Min_Auth >= Parent.Min_Auth)
      and then (if Parent.Require_Local_Presence then
                   Child.Require_Local_Presence)
      and then (if Parent.Require_Recent_Confirm then
                   Child.Require_Recent_Confirm));

   --  Sub-domain spawn rule: Parent must permit sub-domains with remaining
   --  depth budget; Child's envelope must be covered by Parent's; Shielded
   --  can only tighten; Classification_Rank cannot silently lower; Unlock_Claims
   --  cannot weaken below Parent's requirement.
   function Can_Spawn_Subdomain (Parent, Child : Domain_Spec) return Boolean is
     (Parent.Envelope.Allow_Subdomains
      and then Parent.Envelope.Subdomain_Budget > 0
      and then Child.Envelope.Subdomain_Budget < Parent.Envelope.Subdomain_Budget
      and then Envelope_Covered (Child.Envelope, Parent.Envelope)
      and then (if Parent.Shielded then Child.Shielded)
      and then Child.Rank >= Parent.Rank
      and then Claims_At_Least_As_Strong (Child.Unlock_Claims, Parent.Unlock_Claims));

   --  Policy-configured Principal Claims evidence floor (`trust.policy`) for
   --  delegating Admin_Control roles to Machine_Owner / Admin_User zones.
   --  Allows a machine owner without a hardware key to set Password_Or_PIN,
   --  while hardened workstations or SSO servers can require Hardware_Key or
   --  Federated_MFA (plus optional local presence / recent confirmation).
   type Admin_Auth_Policy is record
      Min_Auth               : Auth_Strength := Password_Or_PIN;
      Require_Local_Presence : Boolean := False;
      Require_Recent_Confirm : Boolean := False;
   end record;

   Password_Admin_Policy : constant Admin_Auth_Policy :=
     (Min_Auth               => Password_Or_PIN,
      Require_Local_Presence => False,
      Require_Recent_Confirm => False);

   Hardware_Key_Admin_Policy : constant Admin_Auth_Policy :=
     (Min_Auth               => Hardware_Key,
      Require_Local_Presence => True,
      Require_Recent_Confirm => True);

   SSO_Admin_Policy : constant Admin_Auth_Policy :=
     (Min_Auth               => Federated_MFA,
      Require_Local_Presence => False,
      Require_Recent_Confirm => True);

   --  Whether a Trust Domain is eligible to hold config-delegated Admin_Control
   --  roles under the machine's configured Auth_Floor: must be Machine_Owner or
   --  Admin_User, authenticated (at least Password_Or_PIN), and satisfy
   --  Auth_Floor's minimum auth strength and presence/confirmation flags.
   function Can_Delegate_Admin_Roles
     (Target_Kind : Principal_Kind;
      Target_Spec : Domain_Spec;
      Auth_Floor  : Admin_Auth_Policy) return Boolean
   is
     (Target_Kind in Machine_Owner | Admin_User
      and then Target_Spec.Unlock_Claims.Require_Auth
      and then Target_Spec.Unlock_Claims.Min_Auth >= Password_Or_PIN
      and then Target_Spec.Unlock_Claims.Min_Auth >= Auth_Floor.Min_Auth
      and then (if Auth_Floor.Require_Local_Presence then
                   Target_Spec.Unlock_Claims.Require_Local_Presence)
      and then (if Auth_Floor.Require_Recent_Confirm then
                   Target_Spec.Unlock_Claims.Require_Recent_Confirm));

   --  Whether a Trust Domain may browse attached system volumes read-only
   --  (@system, @mem:0, @boot, @cd:0, etc.). Requires Allow_System_RO plus
   --  admin-role eligibility under Auth_Floor; filesystem.svc still hard-denies
   --  @system/secrets and cross-zone paths under @system/zones/<other>.
   function Can_Browse_System_Volumes_RO
     (Target_Kind : Principal_Kind;
      Target_Spec : Domain_Spec;
      Auth_Floor  : Admin_Auth_Policy) return Boolean
   is
     (Target_Spec.Envelope.Storage.Allow_System_RO
      and then Can_Delegate_Admin_Roles (Target_Kind, Target_Spec, Auth_Floor));

   --  Whether a root Trust Domain may update machine-wide settings in System's
   --  Config store (still strictly bounded per process by signed manifest
   --  config scopes in config.svc, and hard-denying system/*, clock.boot-*,
   --  and Secret settings). Standard_User, Autonomous_Agent, Ephemeral_Guest,
   --  shielded zones, and zones without Allow_System_RO stay strictly isolated
   --  in their per-domain KV partition.
   function Can_Write_System_Config
     (Target_Kind : Principal_Kind;
      Target_Spec : Domain_Spec;
      Auth_Floor  : Admin_Auth_Policy) return Boolean
   is
     (not Target_Spec.Shielded
      and then Target_Spec.Envelope.Storage.Allow_System_RO
      and then Can_Delegate_Admin_Roles (Target_Kind, Target_Spec, Auth_Floor));

   --  Role-number-blind Trust-Domain session & boot admission (CTX-002):
   --  * Tier comes dynamically from the service's signed manifest / catalog
   --    (supporting dynamically installed hardware drivers & services);
   --  * TCB_Hardware roles are NEVER granted to non-System zones;
   --  * Admin_Control roles require Can_Delegate_Admin_Roles under the
   --    machine's configured Auth_Floor AND explicit inclusion in Allowed_Roles;
   --  * Ephemeral Guests are hard-denied non-Standard tiers, secrets, hwkey,
   --    debug-session, and snapshots-observer;
   --  * Offline zones are denied network requests; debug-session requires
   --    Allow_Debug_Observe.
   function Session_Role_Admitted
     (Target_Kind  : Principal_Kind;
      Target_Spec  : Domain_Spec;
      Auth_Floor   : Admin_Auth_Policy;
      Kind         : SL.Request_Kind;
      Role         : Service_Role_Index;
      Tier         : Role_Tier;
      Asked_Rights : LAtt.Rights_Mask;
      Is_Boot_Plan : Boolean) return Boolean
   is
     (if Target_Kind = System_Principal and then Is_Boot_Plan then
         True
      elsif Target_Kind /= System_Principal
        and then Kind in SL.Service | SL.Observation | SL.Startup_Only_Control
        and then Tier = TCB_Hardware
      then
         False
      elsif Target_Kind /= System_Principal
        and then Kind in SL.Service | SL.Observation | SL.Startup_Only_Control
        and then Tier = Admin_Control
        and then not Can_Delegate_Admin_Roles (Target_Kind, Target_Spec, Auth_Floor)
      then
         False
      elsif Target_Kind = Ephemeral_Guest
        and then Kind in SL.Service | SL.Observation | SL.Startup_Only_Control
        and then (Tier /= Standard_Role
                  or else Role in Role_Secrets | Role_HWKey | Role_Debug_Session | Role_Snapshots_Observer)
      then
         False
      elsif Kind in SL.Service | SL.Observation
        and then Role = Role_Debug_Session
        and then not Target_Spec.Envelope.Allow_Debug_Observe
      then
         False
      elsif Kind in SL.Outbound_Network | SL.Other_Network
        and then Target_Spec.Envelope.Network.Profile = No_Network
      then
         False
      else
         Service_Request_Admitted (Target_Spec.Envelope, Kind, Role, Asked_Rights))
   with
      Global => null,
      Post   =>
        (if Target_Kind /= System_Principal
            and then Kind in SL.Service | SL.Observation | SL.Startup_Only_Control
            and then Tier = TCB_Hardware
         then not Session_Role_Admitted'Result)
        and then
        (if Target_Kind /= System_Principal
            and then Kind in SL.Service | SL.Observation | SL.Startup_Only_Control
            and then Tier = Admin_Control
            and then not Can_Delegate_Admin_Roles (Target_Kind, Target_Spec, Auth_Floor)
         then not Session_Role_Admitted'Result)
        and then
        (if Target_Kind = Ephemeral_Guest
            and then Kind in SL.Service | SL.Observation | SL.Startup_Only_Control
            and then (Tier /= Standard_Role
                      or else Role in Role_Secrets | Role_HWKey | Role_Debug_Session | Role_Snapshots_Observer)
         then not Session_Role_Admitted'Result)
        and then
        (if Kind in SL.Outbound_Network | SL.Other_Network
            and then Target_Spec.Envelope.Network.Profile = No_Network
            and then not (Target_Kind = System_Principal and then Is_Boot_Plan)
         then not Session_Role_Admitted'Result)
        and then
        (if Kind in SL.Service | SL.Observation
            and then Role = Role_Debug_Session
            and then not Target_Spec.Envelope.Allow_Debug_Observe
            and then not (Target_Kind = System_Principal and then Is_Boot_Plan)
         then not Session_Role_Admitted'Result);

   --  Cross-domain transfer / declassification gate (DP-2):
   --  * Always requires satisfying Transfer_Req under Held Claims;
   --  * If Src_Rank > 0 and Dst_Rank < Src_Rank (High -> Low classified flow),
   --    also requires an explicit authorized Guard (Guard_Approved = True).
   function Allow_Cross_Domain_Transfer
     (Src_Rank       : Classification_Rank;
      Dst_Rank       : Classification_Rank;
      Guard_Approved : Boolean;
      Held_Claims    : Principal_Claims;
      Transfer_Req   : Claim_Requirement) return Boolean is
     (Satisfies_Claims (Held_Claims, Transfer_Req)
      and then (if Src_Rank > Unranked_Peer and then Dst_Rank < Src_Rank then
                   Guard_Approved));

   ---------------------------------------------------------------------------
   --  5. Default everyday presets ("computing without fear")
   ---------------------------------------------------------------------------
   --  Automatic per-app shielded child-domain attenuation (Phase 3A):
   --  an executable declaring Shielded_Web or Shielded_Offline launches inside
   --  an isolated child Trust Domain under whichever Zone started it, with
   --  no LAN access, no inbound listen ports, no admin/secrets/debug roles,
   --  and storage narrowed strictly beneath the parent Zone.
   type App_Isolation_Mode is
     (No_App_Isolation,
      Shielded_Web_App,
      Shielded_Offline_App);

   App_Sandbox_Allowed_Roles : constant Role_Set :=
     [Role_Desktop | Role_Display | Role_GPU | Role_Filesystem | Role_Netstack
      | Role_TLS | Role_Mixer | Role_Config | Role_Logstore | Role_Clock
      | Role_Lexicon | Role_File_Picker | Role_Printer | Role_Models => True,
      others => False];

   function Attenuate_For_App_Isolation
     (Parent  : Domain_Spec;
      Mode    : App_Isolation_Mode;
      App_Seg : Path_Segment_Id) return Domain_Spec
   with
      Pre  => Mode /= No_App_Isolation
              and then Parent.Envelope.Allow_Subdomains
              and then Parent.Envelope.Subdomain_Budget > 0
              and then App_Seg /= No_Segment
              and then (if Parent.Envelope.Storage.Has_Root then
                           Path_Valid (Parent.Envelope.Storage.Root_Path)
                           and then Parent.Envelope.Storage.Root_Path.Depth < Max_Path_Segments),
      Post => Can_Spawn_Subdomain (Parent, Attenuate_For_App_Isolation'Result)
              and then Attenuate_For_App_Isolation'Result.Shielded
              and then not Attenuate_For_App_Isolation'Result.Envelope.Network.Allow_LAN
              and then not Attenuate_For_App_Isolation'Result.Envelope.Network.Allow_Listen
              and then not Attenuate_For_App_Isolation'Result.Envelope.Allow_Debug_Observe
              and then not Attenuate_For_App_Isolation'Result.Envelope.Allowed_Roles (Role_Domain_Control)
              and then not Attenuate_For_App_Isolation'Result.Envelope.Allowed_Roles (Role_Secrets)
              and then (if Mode = Shielded_Offline_App then
                           Attenuate_For_App_Isolation'Result.Envelope.Network.Profile = No_Network);

   Web_Untrusted_Default : constant Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self | SL.Render
                                 | SL.Outbound_Network | SL.Display_Timing => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [Role_Desktop | Role_Filesystem | Role_Netstack
                                 | Role_Mixer => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 1,
                                               Segments => [1 => 2, others => No_Segment]),
                                 Allow_Write => True, Allow_System_RO => True,
                                 Ephemeral => True, Quota_Bytes => 0),
         Network             => (Profile => Public_Web_Only, Allow_LAN => False,
                                 Max_Connections => 64, Allow_Listen => False,
                                 Listen_Port_First => No_Port, Listen_Port_Last => No_Port),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => True,
         Subdomain_Budget    => 2),
      Shielded      => True,
      Rank          => Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   Web_Tab_Subdomain_Default : constant Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Offerable_Self | SL.Render => True,
                                 others => False],
         Service_Rights      => 0,
         Allowed_Roles       => [others => False],
         Storage             => (Has_Root => False,
                                 Root_Path => (Depth => 0, Segments => [others => No_Segment]),
                                 Allow_Write => False, Allow_System_RO => False,
                                 Ephemeral => True, Quota_Bytes => 0),
         Network             => (Profile => No_Network, Allow_LAN => False,
                                 Max_Connections => 0, Allow_Listen => False,
                                 Listen_Port_First => No_Port,
                                 Listen_Port_Last => No_Port),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => False,
         Subdomain_Budget    => 0),
      Shielded      => True,
      Rank          => Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   ---------------------------------------------------------------------------
   --  Ghost Lemmas (DP-1, DP-2)
   ---------------------------------------------------------------------------
   procedure Lemma_Envelope_Covered_Transitive (A, B, C : Domain_Envelope)
   with
      Ghost,
      Global => null,
      Pre    => Envelope_Covered (A, B) and then Envelope_Covered (B, C),
      Post   => Envelope_Covered (A, C);

   procedure Lemma_Web_Preset_Bounded
   with
      Ghost,
      Global => null,
      Post   => Web_Untrusted_Default.Shielded
                and then not Web_Untrusted_Default.Envelope.Network.Allow_LAN
                and then not Web_Untrusted_Default.Envelope.Allow_Debug_Observe
                and then not Web_Untrusted_Default.Envelope.Allowed_Roles (Role_Secrets)
                and then not Web_Untrusted_Default.Envelope.Allowed_Roles (Role_Installer)
                and then Can_Spawn_Subdomain
                           (Web_Untrusted_Default, Web_Tab_Subdomain_Default);

   procedure Lemma_High_To_Low_Requires_Guard
     (Src_Rank, Dst_Rank : Classification_Rank;
      Held_Claims        : Principal_Claims;
      Transfer_Req       : Claim_Requirement)
   with
      Ghost,
      Global => null,
      Pre    => Src_Rank > Unranked_Peer and then Dst_Rank < Src_Rank,
      Post   => not Allow_Cross_Domain_Transfer
                      (Src_Rank, Dst_Rank, False, Held_Claims, Transfer_Req);

   procedure Lemma_Ownership_Separation
     (Target_Spec : Domain_Spec;
      Held        : Principal_Claims)
   with
      Ghost,
      Global => null,
      Post   => not Can_Manage_Ownership (Admin_User)
                and then not Can_Administer_Principal (Admin_User, Machine_Owner)
                and then Can_Manage_Ownership (Machine_Owner)
                and then Can_Administer_Principal (Machine_Owner, Admin_User)
                and then (if not Satisfies_Claims (Held, Target_Spec.Unlock_Claims) then
                             not Can_Access_Sealed_Zone (Target_Spec, Held));

   --  Universal tier-based privilege boundary lemma (CTX-002):
   --  For ANY role index (including dynamically installed future drivers and
   --  services), ANY Domain_Spec, and ANY machine Auth_Floor:
   --    * Non-System principals are NEVER admitted any TCB_Hardware role;
   --    * Standard_User, Autonomous_Agent, and Ephemeral_Guest are NEVER
   --      admitted any Admin_Control role;
   --    * Machine_Owner / Admin_User failing Auth_Floor are NEVER admitted any
   --      Admin_Control role;
   --    * Ephemeral_Guest is NEVER admitted secrets, hwkey, debug-session, or
   --      snapshots-observer regardless of tier.
   procedure Lemma_Untrusted_Denied_Privileged_Roles
     (Kind_Of_Principal : Principal_Kind;
      Spec              : Domain_Spec;
      Auth_Floor        : Admin_Auth_Policy;
      Role              : Service_Role_Index;
      Asked             : LAtt.Rights_Mask)
   with
      Ghost,
      Global => null,
      Pre    => Kind_Of_Principal /= System_Principal,
      Post   =>
        not Session_Role_Admitted
          (Kind_Of_Principal, Spec, Auth_Floor, SL.Service, Role, TCB_Hardware, Asked, False)
        and then not Session_Role_Admitted
          (Kind_Of_Principal, Spec, Auth_Floor, SL.Observation, Role, TCB_Hardware, Asked, False)
        and then not Session_Role_Admitted
          (Kind_Of_Principal, Spec, Auth_Floor, SL.Startup_Only_Control, Role, TCB_Hardware, Asked, False)
        and then (if not Can_Delegate_Admin_Roles (Kind_Of_Principal, Spec, Auth_Floor) then
                     not Session_Role_Admitted
                       (Kind_Of_Principal, Spec, Auth_Floor, SL.Service, Role, Admin_Control, Asked, False)
                     and then not Session_Role_Admitted
                       (Kind_Of_Principal, Spec, Auth_Floor, SL.Startup_Only_Control, Role, Admin_Control, Asked, False))
        and then not Session_Role_Admitted
          (Standard_User, Spec, Auth_Floor, SL.Service, Role, Admin_Control, Asked, False)
        and then not Session_Role_Admitted
          (Autonomous_Agent, Spec, Auth_Floor, SL.Service, Role, Admin_Control, Asked, False)
        and then not Session_Role_Admitted
          (Ephemeral_Guest, Spec, Auth_Floor, SL.Service, Role, Admin_Control, Asked, False)
        and then not Session_Role_Admitted
          (Ephemeral_Guest, Spec, Auth_Floor, SL.Service, Role_Secrets, Standard_Role, Asked, False)
        and then not Session_Role_Admitted
          (Ephemeral_Guest, Spec, Auth_Floor, SL.Service, Role_HWKey, Standard_Role, Asked, False)
        and then not Session_Role_Admitted
          (Ephemeral_Guest, Spec, Auth_Floor, SL.Observation, Role_Snapshots_Observer, Standard_Role, Asked, False)
        and then not Session_Role_Admitted
          (Ephemeral_Guest, Spec, Auth_Floor, SL.Observation, Role_Debug_Session, Standard_Role, Asked, False);

end Domain_Policy;
