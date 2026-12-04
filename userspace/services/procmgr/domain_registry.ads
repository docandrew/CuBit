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

   --  Distinct storage root path segments for default compartments & principals.
   Seg_Domains  : constant DP.Path_Segment_Id := 1;
   Seg_Personal : constant DP.Path_Segment_Id := 10;
   Seg_Work     : constant DP.Path_Segment_Id := 20;
   Seg_Web      : constant DP.Path_Segment_Id := 30;
   Seg_Vault    : constant DP.Path_Segment_Id := 40;
   Seg_Agents   : constant DP.Path_Segment_Id := 50;
   Seg_Guests   : constant DP.Path_Segment_Id := 60;

   --  Accent colors for Desktop Zone chrome & Trust Map.
   Accent_System   : constant Unsigned_32 := 16#0064_748B#;
   Accent_Personal : constant Unsigned_32 := 16#0025_63EB#;
   Accent_Work     : constant Unsigned_32 := 16#0016_A34A#;
   Accent_Web      : constant Unsigned_32 := 16#00D9_7706#;
   Accent_Vault    : constant Unsigned_32 := 16#00DC_2626#;
   Accent_Agent    : constant Unsigned_32 := 16#007C_3AED#;
   Accent_Guest    : constant Unsigned_32 := 16#0008_91B2#;

   --  Default compartment Domain_Specs.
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
                                 Max_Connections => DP.Max_Domain_Connections),
         Allow_Debug_Observe => True,
         Allow_Subdomains    => True,
         Subdomain_Budget    => DP.Max_Subdomain_Depth),
      Shielded      => False,
      Rank          => DP.Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => DP.Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   Personal_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self | SL.Render
                                 | SL.Outbound_Network | SL.Display_Timing => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [DP.Role_Desktop | DP.Role_Filesystem | DP.Role_Netstack
                                 | DP.Role_Mixer | DP.Role_Config | DP.Role_Secrets
                                 | DP.Role_Printer => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 2,
                                               Segments => [1 => Seg_Domains,
                                                            2 => Seg_Personal,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => True,
                                 Ephemeral => False, Quota_Bytes => 0),
         Network             => (Profile => DP.Standard_Outbound, Allow_LAN => True,
                                 Max_Connections => 128),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => True,
         Subdomain_Budget    => 2),
      Shielded      => False,
      Rank          => DP.Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => DP.Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   Work_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self | SL.Render
                                 | SL.Outbound_Network | SL.Display_Timing => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [DP.Role_Desktop | DP.Role_Filesystem | DP.Role_Netstack
                                 | DP.Role_Mixer | DP.Role_Config | DP.Role_Secrets
                                 | DP.Role_Printer => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 2,
                                               Segments => [1 => Seg_Domains,
                                                            2 => Seg_Work,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => True,
                                 Ephemeral => False, Quota_Bytes => 0),
         Network             => (Profile => DP.Standard_Outbound, Allow_LAN => True,
                                 Max_Connections => 128),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => True,
         Subdomain_Budget    => 2),
      Shielded      => False,
      Rank          => DP.Unranked_Peer,
      Unlock_Claims => (Require_Auth => True, Min_Auth => DP.Password_Or_PIN,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   Web_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self | SL.Render
                                 | SL.Outbound_Network | SL.Display_Timing => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [DP.Role_Desktop | DP.Role_Filesystem | DP.Role_Netstack
                                 | DP.Role_Mixer | DP.Role_Config => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 2,
                                               Segments => [1 => Seg_Domains,
                                                            2 => Seg_Web,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => True,
                                 Ephemeral => True, Quota_Bytes => 0),
         Network             => (Profile => DP.Public_Web_Only, Allow_LAN => False,
                                 Max_Connections => 64),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => True,
         Subdomain_Budget    => 2),
      Shielded      => True,
      Rank          => DP.Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => DP.Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   Vault_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self | SL.Render
                                 | SL.Display_Timing => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [DP.Role_Desktop | DP.Role_Filesystem
                                 | DP.Role_Secrets | DP.Role_Config => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 2,
                                               Segments => [1 => Seg_Domains,
                                                            2 => Seg_Vault,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => False,
                                 Ephemeral => False, Quota_Bytes => 0),
         Network             => (Profile => DP.No_Network, Allow_LAN => False,
                                 Max_Connections => 0),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => False,
         Subdomain_Budget    => 0),
      Shielded      => True,
      Rank          => 2,
      Unlock_Claims => (Require_Auth => True, Min_Auth => DP.Hardware_Key,
                        Require_Local_Presence => True,
                        Require_Recent_Confirm => True));

   --  Autonomous AI Agent root preset: unattended, no LAN, bounded outbound
   --  connections, isolated storage root, zero access to human Zones/Vault.
   Agent_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self
                                 | SL.Outbound_Network => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [DP.Role_Filesystem | DP.Role_Netstack
                                 | DP.Role_Config | DP.Role_Secrets
                                 | DP.Role_Logstore => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 2,
                                               Segments => [1 => Seg_Domains,
                                                            2 => Seg_Agents,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => True,
                                 Ephemeral => False, Quota_Bytes => 0),
         Network             => (Profile => DP.Public_Web_Only, Allow_LAN => False,
                                 Max_Connections => 32),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => True,
         Subdomain_Budget    => 2),
      Shielded      => False,
      Rank          => DP.Unranked_Peer,
      Unlock_Claims => (Require_Auth => False, Min_Auth => DP.Unauthenticated,
                        Require_Local_Presence => False,
                        Require_Recent_Confirm => False));

   --  Ephemeral Guest root preset: ephemeral storage, public web only, wiped
   --  atomically by Dom.Revoke on exit.
   Guest_Spec : constant DP.Domain_Spec :=
     (Envelope =>
        (Kinds               => [SL.Service | SL.Offerable_Self | SL.Render
                                 | SL.Outbound_Network | SL.Display_Timing => True,
                                 others => False],
         Service_Rights      => LAtt.Read_Right + LAtt.Write_Right,
         Allowed_Roles       => [DP.Role_Desktop | DP.Role_Filesystem | DP.Role_Netstack
                                 | DP.Role_Mixer | DP.Role_Config => True,
                                 others => False],
         Storage             => (Has_Root => True,
                                 Root_Path => (Depth => 2,
                                               Segments => [1 => Seg_Domains,
                                                            2 => Seg_Guests,
                                                            others => DP.No_Segment]),
                                 Allow_Write => True, Allow_System_RO => True,
                                 Ephemeral => True, Quota_Bytes => 0),
         Network             => (Profile => DP.Public_Web_Only, Allow_LAN => False,
                                 Max_Connections => 32),
         Allow_Debug_Observe => False,
         Allow_Subdomains    => True,
         Subdomain_Budget    => 1),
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
         when DP.Public_Web_Only | DP.Restricted_CIDR =>
           (if N.Allow_LAN then DCA.Net_Full else DCA.Net_Web),
         when DP.Standard_Outbound =>
           (if N.Allow_LAN then DCA.Net_Full else DCA.Net_Web));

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

   procedure Revoke_Subtree
     (R             : in out Registry;
      Id            : DI.Domain_Identity;
      Revoked_Count : out Domain_Count)
   with
      Global => null,
      Pre    => Valid (R),
      Post   => Valid (R)
                and then (if Id /= DI.System_Domain then not Contains (R, Id));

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

end Domain_Registry;
