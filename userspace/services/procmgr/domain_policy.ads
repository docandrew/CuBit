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
   use type LAtt.Rights_Mask;

   ---------------------------------------------------------------------------
   --  1. Service role allowlist
   ---------------------------------------------------------------------------
   Max_Service_Roles : constant := 64;
   type Service_Role_Index is range 0 .. Max_Service_Roles - 1;
   type Role_Set is array (Service_Role_Index) of Boolean;

   No_Roles : constant Role_Set := [others => False];

   --  Canonical role slots used in default domain presets (matched to
   --  native-runtime-services.ccl during Slice 3 integration).
   Role_Desktop    : constant Service_Role_Index := 1;
   Role_Filesystem : constant Service_Role_Index := 2;
   Role_Netstack   : constant Service_Role_Index := 3;
   Role_Mixer      : constant Service_Role_Index := 4;
   Role_Secrets    : constant Service_Role_Index := 5;
   Role_Config     : constant Service_Role_Index := 6;
   Role_Printer    : constant Service_Role_Index := 7;
   Role_Netmgr     : constant Service_Role_Index := 8;
   Role_Installer  : constant Service_Role_Index := 9;
   Role_Logstore   : constant Service_Role_Index := 10;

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

   type Network_Ceiling is record
      Profile         : Network_Profile := No_Network;
      Allow_LAN       : Boolean := False;
      Max_Connections : Connection_Limit := 0;
   end record;

   No_Network_Ceiling : constant Network_Ceiling := (others => <>);

   function Profile_Covered (Child, Parent : Network_Profile) return Boolean is
     (Child = No_Network
      or else Child = Parent
      or else (Parent = Standard_Outbound
               and then Child in Public_Web_Only | Restricted_CIDR));

   function Network_Covered (Child, Parent : Network_Ceiling) return Boolean is
     (Profile_Covered (Child.Profile, Parent.Profile)
      and then (if Child.Allow_LAN then Parent.Allow_LAN)
      and then (if Child.Profile = No_Network then
                   not Child.Allow_LAN and then Child.Max_Connections = 0)
      and then Child.Max_Connections <= Parent.Max_Connections);

   function Attenuate_Network (Parent, Requested : Network_Ceiling) return Network_Ceiling
   with
      Post => Network_Covered (Attenuate_Network'Result, Parent);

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
      and then (if Kind in SL.Service | SL.Observation then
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

   --  Sub-domain spawn rule: Parent must permit sub-domains with remaining
   --  depth budget; Child's envelope must be covered by Parent's; Shielded
   --  can only tighten; Classification_Rank cannot silently lower.
   function Can_Spawn_Subdomain (Parent, Child : Domain_Spec) return Boolean is
     (Parent.Envelope.Allow_Subdomains
      and then Parent.Envelope.Subdomain_Budget > 0
      and then Child.Envelope.Subdomain_Budget < Parent.Envelope.Subdomain_Budget
      and then Envelope_Covered (Child.Envelope, Parent.Envelope)
      and then (if Parent.Shielded then Child.Shielded)
      and then Child.Rank >= Parent.Rank);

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
                                 Max_Connections => 64),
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
                                 Max_Connections => 0),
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

end Domain_Policy;
