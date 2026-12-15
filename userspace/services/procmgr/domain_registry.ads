-------------------------------------------------------------------------------
--  CuBit procmgr
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK Trust Domain registry, default everyday compartments, monotonic
--  sub-domain registration, subtree revocation, and read-only Trust Map
--  snapshots (CTX-001, Slice 3).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Identities;
with Domain_Control_ABI;
with Domain_Policy;
with Launch_Attenuation;
with Session_Launch;

package Domain_Registry with
   SPARK_Mode => On,
   Pure
is
   package DI   renames Domain_Identities;
   package DCA  renames Domain_Control_ABI;
   package DP   renames Domain_Policy;
   package LAtt renames Launch_Attenuation;
   package SL   renames Session_Launch;

   use type DI.Domain_Identity;
   use type DCA.Trust_Map_Flags;
   use type DP.Principal_Claims;
   use type DP.Principal_Kind;

   Max_Domains : constant := 64;
   subtype Domain_Count is Natural range 0 .. Max_Domains;
   subtype Domain_Index is Domain_Count range 1 .. Max_Domains;

   type Domain_Record is record
      Used           : Boolean := False;
      Identity       : DI.Domain_Identity := DI.No_Domain;
      Parent         : DI.Domain_Identity := DI.No_Domain;
      Root_Domain    : DI.Domain_Identity := DI.No_Domain;
      Kind           : DP.Principal_Kind := DP.Standard_User;
      Spec           : DP.Domain_Spec;
      Depth          : DP.Subdomain_Depth := 0;
      Frozen         : Boolean := False;
      Has_Own_Claims : Boolean := False;
      Claims         : DP.Principal_Claims := DP.Unauthenticated_Claims;
      Accent_RGB     : Unsigned_32 := 0;
      Label          : DCA.Label_Text := [others => ' '];
      Label_Len      : DCA.Label_Length := 0;
      Process_Count  : Unsigned_32 := 0;
   end record;

   type Domain_Array is array (Domain_Index) of Domain_Record;

   type Trust_Map_Array is array (Domain_Index) of DCA.Trust_Map_Entry;

   type Registry is record
      Slots  : Domain_Array;
      Claims : DP.Principal_Claims;
   end record;

   --  Canonical storage root path segments for generic principal classes.
   --  User-facing Trust Zones are declared in system configuration
   --  (`trust.zone.*`), never hardcoded inside procmgr.
   Seg_Domains  : constant DP.Path_Segment_Id := 1;
   Seg_Users    : constant DP.Path_Segment_Id := 10;
   Seg_Agents   : constant DP.Path_Segment_Id := 50;
   Seg_Guests   : constant DP.Path_Segment_Id := 60;

   --  Generic accent colors for System and dynamically spawned principal roots.
   Accent_System : constant Unsigned_32 := 16#0064_748B#;
   Accent_User   : constant Unsigned_32 := 16#0025_63EB#;
   Accent_Admin  : constant Unsigned_32 := 16#0016_A34A#;
   Accent_Agent  : constant Unsigned_32 := 16#007C_3AED#;
   Accent_Guest  : constant Unsigned_32 := 16#0008_91B2#;

   --  Irreducible TCB root: OS services themselves.
   System_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [others => True],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [others => True],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 1,
                                               Segments => [1 => Seg_Domains,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => True,
                                 Ephemeral => False, Quota_Bytes => 0),
         Network             => (Profile => DP.Standard_Outbound, Allow_LAN => True,
                                 Max_Connections => DP.Max_Domain_Connections,
                                 Allow_Listen => True, Listen_Port_First => 1,
                                 Listen_Port_Last => 65_535),
         Allow_Debug_Observe => True,
         Allow_Subdomains    => True,
         Subdomain_Budget    => DP.Max_Subdomain_Depth),
      Shielded      => False,
      Rank          => DP.Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => DP.Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   --  Fail-closed minimal fallback used ONLY if a runtime principal spawn
   --  runs on a system with no matching `template => true` config entry:
   --  offline, shielded, no secrets/debug/admin roles.
   Minimal_Fallback_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self | SL.Render
                                 | SL.Display_Timing => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [DP.Role_Desktop | DP.Role_Filesystem
                                 | DP.Role_Config | DP.Role_Logstore
                                 | DP.Role_Clock | DP.Role_File_Picker
                                 | DP.Role_Launcher => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 2,
                                               Segments => [1 => Seg_Domains,
                                                            2 => Seg_Users,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => False,
                                 Ephemeral => True, Quota_Bytes => 0),
         Network             => (Profile => DP.No_Network, Allow_LAN => False,
                                 Max_Connections => 0, Allow_Listen => False,
                                 Listen_Port_First => DP.No_Port,
                                 Listen_Port_Last => DP.No_Port),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => False,
         Subdomain_Budget    => 0),
      Shielded      => True,
      Rank          => DP.Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => DP.Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   --  Registry invariant: used slots hold non-No_Domain unique identities.
   function Valid (R : Registry) return Boolean is
     ((for all I in Domain_Index =>
         (if R.Slots (I).Used then R.Slots (I).Identity /= DI.No_Domain))
      and then
      (for all I in Domain_Index =>
         (for all J in Domain_Index =>
            (if I /= J and then R.Slots (I).Used and then R.Slots (J).Used then
                R.Slots (I).Identity /= R.Slots (J).Identity))));

   function Contains (R : Registry; Id : DI.Domain_Identity) return Boolean is
     (for some I in Domain_Index =>
        R.Slots (I).Used and then R.Slots (I).Identity = Id);

   function Net_Policy_Of (N : DP.Network_Ceiling) return DCA.Net_Access_Policy is
     (case N.Profile is
         when DP.No_Network => DCA.Net_Offline,
         when DP.Public_Web_Only | DP.Restricted_CIDR | DP.Standard_Outbound =>
           (Allow_Network     => True,
            Allow_LAN_RFC1918 => N.Allow_LAN,
            Allow_DNS         => True,
            Allow_Listen      => N.Allow_Listen));

   function Make_Label (Text : String) return DCA.Label_Text
   with
      Global => null;

   function Label_Length_Of (Text : String) return DCA.Label_Length is
     (if Text'Length > DCA.Max_Label_Bytes then DCA.Max_Label_Bytes
      else Text'Length);

   procedure Lookup
     (R     : Registry;
      Id    : DI.Domain_Identity;
      Found : out Boolean;
      Rec   : out Domain_Record)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Found = Contains (R, Id)
                and then (if Found then Rec.Used and then Rec.Identity = Id);

   procedure Register_Root_Domain
     (R              : in out Registry;
      Id             : DI.Domain_Identity;
      Label          : String;
      Accent_RGB     : Unsigned_32;
      Spec           : DP.Domain_Spec;
      OK             : out Boolean;
      Kind           : DP.Principal_Kind := DP.Standard_User;
      Isolate_Claims : Boolean := False)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (if OK then Id /= DI.No_Domain and then Contains (R, Id));

   procedure Register_Subdomain
     (R              : in out Registry;
      Parent_Id      : DI.Domain_Identity;
      Child_Id       : DI.Domain_Identity;
      Label          : String;
      Accent_RGB     : Unsigned_32;
      Requested_Spec : DP.Domain_Spec;
      OK             : out Boolean)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (if OK then
                             Child_Id /= DI.No_Domain
                             and then Contains (R, Parent_Id)
                             and then Contains (R, Child_Id)
                             and then (for some P in Domain_Index =>
                                         R.Slots (P).Used
                                         and then R.Slots (P).Identity = Parent_Id
                                         and then not R.Slots (P).Frozen
                                         and then DP.Can_Spawn_Subdomain
                                                    (R.Slots (P).Spec, Requested_Spec)));

   procedure Set_Frozen
     (R      : in out Registry;
      Id     : DI.Domain_Identity;
      Frozen : Boolean;
      OK     : out Boolean)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (if Id = DI.System_Domain then not OK);

   --  Cascade freeze to Id and every transitive descendant (SEC-027.2).
   procedure Freeze_Subtree
     (R            : in out Registry;
      Id           : DI.Domain_Identity;
      Frozen_Count : out Domain_Count)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (if Id = DI.No_Domain or else Id = DI.System_Domain then
                             Frozen_Count = 0);

   procedure Revoke_Subtree
     (R             : in out Registry;
      Id            : DI.Domain_Identity;
      Revoked_Count : out Domain_Count)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (if Id /= DI.System_Domain then not Contains (R, Id));

   --  True iff Target is registered and either Target itself or any ancestor
   --  along its Parent chain is Frozen (bounded by Max_Domains hops; cycle-safe).
   function Any_Ancestor_Frozen
     (R      : Registry;
      Target : DI.Domain_Identity) return Boolean
   with
      Global => null,
      Pre    => Valid (R);

   --  True iff Target is registered and equals Ancestor or descends from it
   --  via Parent links (bounded by Max_Domains hops; cycle-safe).
   function Is_Within_Subtree
     (R        : Registry;
      Target   : DI.Domain_Identity;
      Ancestor : DI.Domain_Identity) return Boolean
   with
      Global => null,
      Pre    => Valid (R);

   --  Monotonic Trust Domain launch admission (SEC-027.2 fail-closed):
   --    * Target must be registered and neither Target nor any ancestor Frozen;
   --    * System_Domain is ONLY permitted when System_Startup is True;
   --    * Caller_Domain = No_Domain is NEVER permitted outside System_Startup;
   --    * A System_Domain Trusted Path launcher (e.g. desktop.svc) may launch
   --      into any active non-System domain;
   --    * Any non-System launcher must not be frozen (nor have a frozen
   --      ancestor) and may ONLY launch into Caller_Domain itself or a strictly
   --      narrower descendant of Caller_Domain (zero lateral climb).
   function Can_Launch_Into
     (R              : Registry;
      Caller_Domain  : DI.Domain_Identity;
      Target_Domain  : DI.Domain_Identity;
      System_Startup : Boolean) return Boolean
   with
      Global => null,
      Pre    => Valid (R),
      Post   => (if Can_Launch_Into'Result then
                    Contains (R, Target_Domain)
                    and then (if Target_Domain = DI.System_Domain then System_Startup)
                    and then (if not System_Startup then Caller_Domain /= DI.No_Domain));

   ---------------------------------------------------------------------------
   --  Strong private witness types (SEC-027.2): callers cannot forge a vetted
   --  launch target or domain-control authorization without passing the SPARK
   --  policy gate.
   ---------------------------------------------------------------------------
   type Vetted_Launch_Target is private;

   function Is_Allowed (V : Vetted_Launch_Target) return Boolean
   with Global => null;

   function Target_Of (V : Vetted_Launch_Target) return DI.Domain_Identity
   with
      Global => null,
      Pre    => Is_Allowed (V),
      Post   => Target_Of'Result /= DI.No_Domain;

   procedure Resolve_Launch
     (R                  : Registry;
      Caller_Domain      : DI.Domain_Identity;
      Requested_Domain   : DI.Domain_Identity;
      Active_Seat_Domain : DI.Domain_Identity;
      System_Startup     : Boolean;
      Result             : out Vetted_Launch_Target)
   with
      Global => null,
      Pre    => Valid (R),
      Post   =>
        (if Is_Allowed (Result) then
            Target_Of (Result) /= DI.No_Domain
            and then (if Target_Of (Result) = DI.System_Domain then
                         System_Startup or else Caller_Domain = DI.System_Domain)
            and then (if not System_Startup then Caller_Domain /= DI.No_Domain));

   type Vetted_Control_Decision is private;

   function Is_Authorized (D : Vetted_Control_Decision) return Boolean
   with Global => null;

   function Caller_Kind_Of (D : Vetted_Control_Decision) return DP.Principal_Kind
   with
      Global => null,
      Pre    => Is_Authorized (D);

   procedure Authorize_Mint_Principal
     (R                 : Registry;
      Caller_Domain     : DI.Domain_Identity;
      Has_Control_Badge : Boolean;
      Target_Kind       : DP.Principal_Kind;
      Decision          : out Vetted_Control_Decision)
   with
      Global => null,
      Pre    => Valid (R),
      Post   =>
        (if Is_Authorized (Decision) then
            Caller_Domain /= DI.No_Domain
            and then Target_Kind /= DP.System_Principal
            and then DP.Can_Administer_Principal (Caller_Kind_Of (Decision), Target_Kind)
            and then (if Target_Kind = DP.Machine_Owner then
                         DP.Can_Manage_Ownership (Caller_Kind_Of (Decision))));

   procedure Authorize_Control_Target
     (R                 : Registry;
      Caller_Domain     : DI.Domain_Identity;
      Has_Control_Badge : Boolean;
      Target_Domain     : DI.Domain_Identity;
      Decision          : out Vetted_Control_Decision)
   with
      Global => null,
      Pre    => Valid (R),
      Post   =>
        (if Is_Authorized (Decision) then
            Caller_Domain /= DI.No_Domain
            and then Target_Domain /= DI.No_Domain
            and then Target_Domain /= DI.System_Domain
            and then Contains (R, Target_Domain));

   procedure Authorize_Spawn_Subdomain
     (R                 : Registry;
      Caller_Domain     : DI.Domain_Identity;
      Has_Control_Badge : Boolean;
      Parent_Domain     : DI.Domain_Identity;
      Decision          : out Vetted_Control_Decision)
   with
      Global => null,
      Pre    => Valid (R),
      Post   =>
        (if Is_Authorized (Decision) then
            Caller_Domain /= DI.No_Domain
            and then Parent_Domain /= DI.No_Domain
            and then Parent_Domain /= DI.System_Domain
            and then Contains (R, Parent_Domain)
            and then not Any_Ancestor_Frozen (R, Parent_Domain));

   function Can_Create_Bridge
     (R              : Registry;
      Src_Id         : DI.Domain_Identity;
      Dst_Id         : DI.Domain_Identity;
      Guard_Approved : Boolean) return Boolean
   with
      Global => null,
      Pre    => Valid (R);

   procedure Update_Claims
     (R      : in out Registry;
      Claims : DP.Principal_Claims)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R) and then R.Claims = Claims;

   --  Per-root / per-Zone claims update (supports simultaneous multi-tenant,
   --  autonomous agent, and BYOD hardware-key-gated Zones without affecting
   --  any other domain's claims).
   procedure Update_Domain_Claims
     (R         : in out Registry;
      Target_Id : DI.Domain_Identity;
      Claims    : DP.Principal_Claims;
      OK        : out Boolean)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (for all I in Domain_Index =>
                            (if R.Slots (I).Used
                                and then R.Slots (I).Identity /= Target_Id
                             then
                                R.Slots (I).Claims = R'Old.Slots (I).Claims
                                and then R.Slots (I).Has_Own_Claims =
                                           R'Old.Slots (I).Has_Own_Claims));

   --  Downgrade Target_Root and every child Zone belonging to that root to
   --  Unauthenticated_Claims, leaving all other principal roots untouched.
   procedure Lock_Principal_Claims
     (R       : in out Registry;
      Root_Id : DI.Domain_Identity;
      OK      : out Boolean)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (for all I in Domain_Index =>
                            (if R.Slots (I).Used
                                and then R.Slots (I).Identity /= Root_Id
                                and then R.Slots (I).Root_Domain /= Root_Id
                             then
                                R.Slots (I).Claims = R'Old.Slots (I).Claims
                                and then R.Slots (I).Has_Own_Claims =
                                           R'Old.Slots (I).Has_Own_Claims));

   --  Resolve effective Principal_Claims for Id:
   --    1. Id's own Claims when Has_Own_Claims (per-root or BYOD override);
   --    2. Id's Root_Domain's Claims when the root has Has_Own_Claims;
   --    3. Legacy machine-wide R.Claims fallback for un-isolated default slots.
   function Effective_Claims
     (R  : Registry;
      Id : DI.Domain_Identity) return DP.Principal_Claims
   with
      Global => null,
      Pre    => Valid (R);

   procedure Note_Process_Delta
     (R         : in out Registry;
      Id        : DI.Domain_Identity;
      Increment : Boolean)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R);

   procedure Snapshot_Trust_Map
     (R       : Registry;
      Entries : out Trust_Map_Array;
      Count   : out Domain_Count)
   with
      Global => null,
      Pre    => Valid (R);

private

   type Vetted_Launch_Target is record
      Allowed : Boolean := False;
      Target  : DI.Domain_Identity := DI.No_Domain;
   end record;

   function Is_Allowed (V : Vetted_Launch_Target) return Boolean is
     (V.Allowed and then V.Target /= DI.No_Domain);

   function Target_Of (V : Vetted_Launch_Target) return DI.Domain_Identity is (V.Target);

   type Vetted_Control_Decision is record
      Authorized  : Boolean := False;
      Caller_Kind : DP.Principal_Kind := DP.Ephemeral_Guest;
   end record;

   function Is_Authorized (D : Vetted_Control_Decision) return Boolean is (D.Authorized);

   function Caller_Kind_Of (D : Vetted_Control_Decision) return DP.Principal_Kind is
     (D.Caller_Kind);

end Domain_Registry;
