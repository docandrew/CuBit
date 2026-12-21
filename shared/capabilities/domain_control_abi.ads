------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Strongly-typed, SPARK-proved Trust Domain userspace control-plane & broker
--  ceiling ABI (CTX-001).
--
--  @description
--  Pure SPARK wire definitions and round-trip-proved Encode/Decode codecs
--  shared by procmgr (policy plane), subscribed broker services (filesystem,
--  netstack, secrets, config), desktop (Trust Map, Greeter, Consent Card),
--  hwkey.svc, and live KVM integration tests.
--
--  All domain control-plane payloads use strong Ada enums, bounded subtypes,
--  and Domain_Identities.Domain_Identity rather than raw unsigned bitmasks or
--  positional word indexing. Wire bit layouts are isolated in the private
--  codec specification and proved round-trip exact at gnatprove level 2
--  (tests/domain-partitions, 0 pragma Assume).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Identities;

package Domain_Control_ABI with
   Pure,
   SPARK_Mode => On
is
   package DI renames Domain_Identities;
   use type DI.Domain_Identity;

   ---------------------------------------------------------------------------
   --  1. Wire envelope & administrative IPC opcodes
   ---------------------------------------------------------------------------
   type Wire_Words is array (0 .. 3) of Unsigned_64;
   subtype Wire_Length is Natural range 0 .. 4;

   type Encoded_Control is record
      Label  : Unsigned_32 := 0;
      Length : Wire_Length := 0;
      Words  : Wire_Words  := [others => 0];
   end record;

   --  Administrative broker domain lifecycle & ceiling labels.
   --  Disjoint from filesystem (0x0001..0x008F), config (0x0001..0x008F),
   --  secrets (0x5343_0001..), netstack (0x4E45_...), and CAP_DOMAIN (0xD001..).
   Op_Set_Domain_Ceiling : constant Unsigned_32 := 16#0000_D101#;
   Op_Freeze_Domain      : constant Unsigned_32 := 16#0000_D102#;
   Op_Unfreeze_Domain    : constant Unsigned_32 := 16#0000_D103#;
   Op_Revoke_Domain      : constant Unsigned_32 := 16#0000_D104#;

   Reply_Broker_OK      : constant Unsigned_32 := 16#0000_D1F0#;
   Reply_Broker_Denied  : constant Unsigned_32 := 16#0000_D1F1#;
   Reply_Broker_Invalid : constant Unsigned_32 := 16#0000_D1F2#;
   Reply_Broker_Full    : constant Unsigned_32 := 16#0000_D1F3#;

   --  procmgr Trust Domain policy plane & read-only Trust Map labels.
   --  Scoped admin service role (native-runtime-services.ccl: "domain-control")
   --  badged with Domain_Control_Tag (no Grant) by procmgr.
   Domain_Control_Role     : constant Unsigned_64 := 58;
   Domain_Control_Tag      : constant Unsigned_64 := 16#444F_4D43_0000_0001#;

   Op_Domain_List          : constant Unsigned_32 := 16#0000_D201#;
   Op_Domain_Inspect       : constant Unsigned_32 := 16#0000_D202#;
   Op_Domain_Spawn_Sub     : constant Unsigned_32 := 16#0000_D203#;
   Op_Domain_Freeze        : constant Unsigned_32 := 16#0000_D204#;
   Op_Domain_Unfreeze      : constant Unsigned_32 := 16#0000_D205#;
   Op_Domain_Revoke        : constant Unsigned_32 := 16#0000_D206#;
   Op_Domain_Create_Bridge : constant Unsigned_32 := 16#0000_D207#;
   Op_Domain_Update_Claims : constant Unsigned_32 := 16#0000_D208#;
   Op_Domain_Authority     : constant Unsigned_32 := 16#0000_D209#;

   ---------------------------------------------------------------------------
   --  2. Strong domain policy wire enums & bounded subtypes
   ---------------------------------------------------------------------------
   type Wire_Auth_Level is
     (Auth_Unauthenticated,
      Auth_Password_Or_PIN,
      Auth_Hardware_Key,
      Auth_Federated_MFA);

   type Wire_Presence is
     (Presence_Unattended,
      Presence_Remote,
      Presence_Local_Keyboard,
      Presence_Local_Touch);

   type Wire_Issuer is
     (Issuer_None,
      Issuer_Local_Owner,
      Issuer_Local_Password,
      Issuer_Hardware_Key,
      Issuer_Federated_IdP);

   type Wire_Principal_Kind is
     (Principal_System,
      Principal_Machine_Owner,
      Principal_Admin_User,
      Principal_Standard_User,
      Principal_Autonomous_Agent,
      Principal_Ephemeral_Guest);

   subtype Wire_Rank is Natural range 0 .. 4;
   subtype Wire_Subdomain_Depth is Natural range 0 .. 7;
   subtype Connection_Cap is Unsigned_16;
   subtype Port_Cap is Unsigned_16;

   function Is_Restricted_Domain (Id : DI.Domain_Identity) return Boolean is
     (Id /= DI.No_Domain and then Id /= DI.System_Domain);

   ---------------------------------------------------------------------------
   --  3. Typed control-plane payloads & proved round-trip codecs
   ---------------------------------------------------------------------------

   --  3a. Single-domain target (Freeze / Unfreeze / Revoke / Inspect)
   function Encode_Domain_Target
     (Label  : Unsigned_32;
      Target : DI.Domain_Identity) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Domain_Target'Result.Label = Label
                and then Encode_Domain_Target'Result.Length = 1;

   procedure Decode_Domain_Target
     (Words  : Wire_Words;
      Length : Natural;
      Target : out DI.Domain_Identity;
      Valid  : out Boolean)
   with
      Global => null,
      Post   => Valid = (Length >= 1 and then DI.From_Word (Words (0)) /= DI.No_Domain)
                and then (if Valid then Target = DI.From_Word (Words (0))
                          else Target = DI.No_Domain);

   --  3b. Network access policy & Netstack Op_Set_Domain_Ceiling
   type Net_Access_Policy is record
      Allow_Network     : Boolean := False;
      Allow_LAN_RFC1918 : Boolean := False;
      Allow_DNS         : Boolean := False;
      Allow_Listen      : Boolean := False;
   end record;

   Net_Offline : constant Net_Access_Policy :=
     (Allow_Network => False, Allow_LAN_RFC1918 => False, Allow_DNS => False, Allow_Listen => False);
   Net_Web     : constant Net_Access_Policy :=
     (Allow_Network => True,  Allow_LAN_RFC1918 => False, Allow_DNS => True,  Allow_Listen => False);
   Net_Full    : constant Net_Access_Policy :=
     (Allow_Network => True,  Allow_LAN_RFC1918 => True,  Allow_DNS => True,  Allow_Listen => False);

   type Net_Ceiling_Spec is record
      Domain            : DI.Domain_Identity := DI.No_Domain;
      Access_Policy     : Net_Access_Policy  := Net_Offline;
      Max_Connections   : Connection_Cap     := 0;
      Listen_Port_First : Port_Cap           := 0;
      Listen_Port_Last  : Port_Cap           := 0;
   end record;

   function Encode_Net_Ceiling (Spec : Net_Ceiling_Spec) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Net_Ceiling'Result.Label = Op_Set_Domain_Ceiling
                and then Encode_Net_Ceiling'Result.Length = 3;

   procedure Decode_Net_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Net_Ceiling_Spec;
      Valid  : out Boolean)
   with
      Global => null,
      Post   => (if Valid then Is_Restricted_Domain (Spec.Domain));

   --  3c. Secrets Op_Set_Domain_Ceiling (policy + optional live claims)
   type Secrets_Ceiling_Spec is record
      Domain             : DI.Domain_Identity := DI.No_Domain;
      Require_Local      : Boolean            := False;
      Require_Step_Up    : Boolean            := False;
      Min_Auth           : Wire_Auth_Level    := Auth_Unauthenticated;
      Has_Claims         : Boolean            := False;
      Current_Auth       : Wire_Auth_Level    := Auth_Unauthenticated;
      Local_Present      : Boolean            := False;
      Confirmed_Recently : Boolean            := False;
   end record;

   function Encode_Secrets_Ceiling (Spec : Secrets_Ceiling_Spec) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Secrets_Ceiling'Result.Label = Op_Set_Domain_Ceiling
                and then Encode_Secrets_Ceiling'Result.Length =
                           (if Spec.Has_Claims then 4 else 3);

   procedure Decode_Secrets_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Secrets_Ceiling_Spec;
      Valid  : out Boolean)
   with
      Global => null,
      Post   => (if Valid then Is_Restricted_Domain (Spec.Domain));

   --  3d. Config Op_Set_Domain_Ceiling (isolated RW, System RO, scoped System RW, Tier-2 parent)
   type Config_Ceiling_Spec is record
      Domain          : DI.Domain_Identity := DI.No_Domain;
      Isolated_RW     : Boolean            := False;
      Allow_System_RO : Boolean            := False;
      Allow_System_RW : Boolean            := False;
      Has_Parent      : Boolean            := False;
      Parent_Domain   : DI.Domain_Identity := DI.No_Domain;
   end record;

   function Encode_Config_Ceiling (Spec : Config_Ceiling_Spec) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Config_Ceiling'Result.Label = Op_Set_Domain_Ceiling
                and then Encode_Config_Ceiling'Result.Length =
                           (if Spec.Has_Parent then 3 else 2);

   procedure Decode_Config_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Config_Ceiling_Spec;
      Valid  : out Boolean)
   with
      Global => null,
      Post   => (if Valid then Is_Restricted_Domain (Spec.Domain)
                 and then (if Spec.Has_Parent then Spec.Parent_Domain /= DI.No_Domain
                           else Spec.Parent_Domain = DI.No_Domain));

   --  3d2. Models Op_Set_Domain_Ceiling (Trust Domain locality & privacy ceiling)
   type Wire_Model_Locality is
     (Locality_Local_Shielded,
      Locality_Local_Standard,
      Locality_Remote_LAN,
      Locality_Remote_Cloud);

   type Models_Ceiling_Spec is record
      Domain                   : DI.Domain_Identity  := DI.No_Domain;
      Shielded                 : Boolean             := True;
      Network_Allowed          : Boolean             := False;
      LAN_Allowed              : Boolean             := False;
      Allow_Open_Text_To_Agent : Boolean             := False;
      Max_Locality             : Wire_Model_Locality := Locality_Local_Shielded;
      Ram_Ceiling_MiB          : Unsigned_16         := 512;
   end record;

   function Encode_Models_Ceiling (Spec : Models_Ceiling_Spec) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Models_Ceiling'Result.Label = Op_Set_Domain_Ceiling
                and then Encode_Models_Ceiling'Result.Length = 3;

   procedure Decode_Models_Ceiling
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Models_Ceiling_Spec;
      Valid  : out Boolean)
   with
      Global => null,
      Post   => (if Valid then Is_Restricted_Domain (Spec.Domain));

   --  3e. procmgr Op_Domain_Spawn_Sub (new Principal Root or Sub-Domain)
   type Storage_Spawn_Policy is record
      Has_Root          : Boolean     := False;
      Allow_Write       : Boolean     := False;
      Allow_System_RO   : Boolean     := False;
      Ephemeral         : Boolean     := False;
      Agent_Work_Scope  : Boolean     := False;
      Agent_Personal_RO : Boolean     := False;
      Segment_Id        : Unsigned_32 := 0;
   end record;

   type Spawn_Sub_Spec is record
      Parent_Domain        : DI.Domain_Identity   := DI.No_Domain;
      Network              : Net_Access_Policy    := Net_Offline;
      Storage              : Storage_Spawn_Policy := (others => <>);
      Shielded             : Boolean              := False;
      Headless             : Boolean              := False;
      Require_Hardware_Key : Boolean              := False;
      Rank                 : Wire_Rank            := 0;
      Subdomain_Budget     : Wire_Subdomain_Depth := 0;
      Principal            : Wire_Principal_Kind  := Principal_Standard_User;
   end record;

   function Encode_Spawn_Sub (Spec : Spawn_Sub_Spec) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Spawn_Sub'Result.Label = Op_Domain_Spawn_Sub
                and then Encode_Spawn_Sub'Result.Length = 4;

   procedure Decode_Spawn_Sub
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Spawn_Sub_Spec;
      Valid  : out Boolean)
   with
      Global => null;

   --  Strong identity and monotonic-time types shared across Trust Domain
   --  policy, desktop, hwkey, and remote consent control planes.
   type Principal_ID is mod 2 ** 64;
   No_Principal : constant Principal_ID := 0;

   type Monotonic_Ms is new Unsigned_64;
   No_Deadline   : constant Monotonic_Ms := 0;
   Never_Expires : constant Monotonic_Ms := Monotonic_Ms'Last;

   --  3f. procmgr Op_Domain_Update_Claims (claims push / lock / seat switch)
   type Update_Claims_Spec is record
      Principal_Id       : Domain_Control_ABI.Principal_ID := No_Principal;
      Auth               : Wire_Auth_Level    := Auth_Unauthenticated;
      Presence           : Wire_Presence      := Presence_Unattended;
      Confirmed_Recently : Boolean            := False;
      Issuer             : Wire_Issuer        := Issuer_None;
      Seat_Switch        : Boolean            := False;
      Has_Target         : Boolean            := False;
      Target_Domain      : DI.Domain_Identity := DI.No_Domain;
   end record;

   function Encode_Update_Claims (Spec : Update_Claims_Spec) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Update_Claims'Result.Label = Op_Domain_Update_Claims
                and then Encode_Update_Claims'Result.Length =
                           (if Spec.Has_Target then 4 else 3);

   procedure Decode_Update_Claims
     (Words  : Wire_Words;
      Length : Natural;
      Spec   : out Update_Claims_Spec;
      Valid  : out Boolean)
   with
      Global => null,
      Post   => (if Valid and then not Spec.Has_Target then
                    Spec.Target_Domain = DI.No_Domain);

   --  3g. procmgr Op_Domain_Authority (5-W Effective Authority query)
   --  Target_PID /= 0 queries a process + its Zone; Target_PID = 0 with
   --  Target_Domain /= No_Domain queries a Zone directly; both zero queries
   --  the caller's own effective authority ("self").
   type Authority_Query is record
      Target_PID    : Unsigned_64        := 0;
      Target_Domain : DI.Domain_Identity := DI.No_Domain;
   end record;

   function Encode_Authority_Query (Query : Authority_Query) return Encoded_Control
   with
      Global => null,
      Post   => Encode_Authority_Query'Result.Label = Op_Domain_Authority
                and then Encode_Authority_Query'Result.Length = 2;

   procedure Decode_Authority_Query
     (Words  : Wire_Words;
      Length : Natural;
      Query  : out Authority_Query;
      Valid  : out Boolean)
   with
      Global => null,
      Post   => Valid = (Length >= 2)
                and then (if Valid then
                             Query.Target_PID = Words (0)
                             and then Query.Target_Domain = DI.From_Word (Words (1))
                          else
                             Query.Target_PID = 0
                             and then Query.Target_Domain = DI.No_Domain);

   ---------------------------------------------------------------------------
   --  4. Ghost round-trip proof lemmas (proved at gnatprove level 2)
   ---------------------------------------------------------------------------
   procedure Lemma_Domain_Target_Roundtrip
     (Label  : Unsigned_32;
      Target : DI.Domain_Identity)
   with
      Ghost,
      Global => null,
      Pre    => Target /= DI.No_Domain;

   procedure Lemma_Net_Ceiling_Roundtrip (Spec : Net_Ceiling_Spec)
   with
      Ghost,
      Global => null,
      Pre    => Is_Restricted_Domain (Spec.Domain);

   procedure Lemma_Secrets_Ceiling_Roundtrip (Spec : Secrets_Ceiling_Spec)
   with
      Ghost,
      Global => null,
      Pre    => Is_Restricted_Domain (Spec.Domain)
                and then (if not Spec.Has_Claims then
                             Spec.Current_Auth = Auth_Unauthenticated
                             and then not Spec.Local_Present
                             and then not Spec.Confirmed_Recently);

   procedure Lemma_Config_Ceiling_Roundtrip (Spec : Config_Ceiling_Spec)
   with
      Ghost,
      Global => null,
      Pre    => Is_Restricted_Domain (Spec.Domain)
                and then (if Spec.Has_Parent then Spec.Parent_Domain /= DI.No_Domain
                          else Spec.Parent_Domain = DI.No_Domain);

   procedure Lemma_Models_Ceiling_Roundtrip (Spec : Models_Ceiling_Spec)
   with
      Ghost,
      Global => null,
      Pre    => Is_Restricted_Domain (Spec.Domain);

   procedure Lemma_Spawn_Sub_Roundtrip (Spec : Spawn_Sub_Spec)
   with
      Ghost,
      Global => null;

   procedure Lemma_Update_Claims_Roundtrip (Spec : Update_Claims_Spec)
   with
      Ghost,
      Global => null,
      Pre    => (if not Spec.Has_Target then Spec.Target_Domain = DI.No_Domain);

   procedure Lemma_Authority_Query_Roundtrip (Query : Authority_Query)
   with
      Ghost,
      Global => null;

   ---------------------------------------------------------------------------
   --  5. Read-only Trust Map summary entry (56 bytes, fixed layout for Desktop)
   ---------------------------------------------------------------------------
   Max_Label_Bytes : constant := 24;
   subtype Label_Index is Positive range 1 .. Max_Label_Bytes;
   subtype Label_Length is Natural range 0 .. Max_Label_Bytes;
   type Label_Text is array (Label_Index) of Character;

   type Trust_Map_Flags is mod 2 ** 32;
   TM_Flag_Active        : constant Trust_Map_Flags := 1;
   TM_Flag_Frozen        : constant Trust_Map_Flags := 2;
   TM_Flag_Shielded      : constant Trust_Map_Flags := 4;
   TM_Flag_Allow_Net     : constant Trust_Map_Flags := 8;
   TM_Flag_Allow_LAN     : constant Trust_Map_Flags := 16;
   TM_Flag_Allow_Desktop : constant Trust_Map_Flags := 32;

   type Trust_Map_Entry is record
      Domain_Word   : Unsigned_64 := 0;
      Parent_Word   : Unsigned_64 := 0;
      Flags         : Trust_Map_Flags := 0;
      Accent_RGB    : Unsigned_32 := 0;
      Rank          : Unsigned_8 := 0;
      Depth         : Unsigned_8 := 0;
      Label_Len     : Unsigned_8 := 0;
      Reserved      : Unsigned_8 := 0;
      Process_Count : Unsigned_32 := 0;
      Label         : Label_Text := [others => ' '];
   end record;
   for Trust_Map_Entry use record
      Domain_Word   at 0  range 0 .. 63;
      Parent_Word   at 8  range 0 .. 63;
      Flags         at 16 range 0 .. 31;
      Accent_RGB    at 20 range 0 .. 31;
      Rank          at 24 range 0 .. 7;
      Depth         at 25 range 0 .. 7;
      Label_Len     at 26 range 0 .. 7;
      Reserved      at 27 range 0 .. 7;
      Process_Count at 28 range 0 .. 31;
      Label         at 32 range 0 .. 191;
   end record;
   pragma Compile_Time_Error
     (Trust_Map_Entry'Size /= 56 * 8,
      "Trust_Map_Entry wire size must remain 56 bytes");

   --  Optional 128-byte loaned metadata on Op_Domain_Spawn_Sub carrying a
   --  caller-chosen Zone label, accent color, optional inbound listen port
   --  range, and optional relative storage sub-path beneath Parent_Home
   --  (CTX-002.3 + Phase 3B headless service/share zones).
   Max_Sub_Path_Bytes : constant := 88;
   subtype Sub_Path_Index is Positive range 1 .. Max_Sub_Path_Bytes;
   subtype Sub_Path_Length is Natural range 0 .. Max_Sub_Path_Bytes;
   type Sub_Path_Text is array (Sub_Path_Index) of Character;
   type Create_Meta_Reserved is array (1 .. 2) of Unsigned_8;
   type Domain_Create_Meta is record
      Accent_RGB        : Unsigned_32          := 0;
      Label_Len         : Unsigned_8           := 0;
      Sub_Path_Len      : Unsigned_8           := 0;
      Reserved          : Create_Meta_Reserved := [others => 0];
      Label             : Label_Text           := [others => ' '];
      Listen_Port_First : Unsigned_16          := 0;
      Listen_Port_Last  : Unsigned_16          := 0;
      Reserved_Ports    : Unsigned_32          := 0;
      Sub_Path          : Sub_Path_Text        := [others => ' '];
   end record;
   for Domain_Create_Meta use record
      Accent_RGB        at 0  range 0 .. 31;
      Label_Len         at 4  range 0 .. 7;
      Sub_Path_Len      at 5  range 0 .. 7;
      Reserved          at 6  range 0 .. 15;
      Label             at 8  range 0 .. 191;
      Listen_Port_First at 32 range 0 .. 15;
      Listen_Port_Last  at 34 range 0 .. 15;
      Reserved_Ports    at 36 range 0 .. 31;
      Sub_Path          at 40 range 0 .. 703;
   end record;
   pragma Compile_Time_Error
     (Domain_Create_Meta'Size /= 128 * 8,
      "Domain_Create_Meta wire size must remain 128 bytes");

   ---------------------------------------------------------------------------
   --  6. Read-only 5-W Effective Authority Snapshot (512 bytes, fixed layout)
   --  Answers Who, Where, When, What, and Why for any running process or Zone.
   ---------------------------------------------------------------------------
   Max_App_Name_Bytes     : constant := 32;
   Max_Storage_Root_Bytes : constant := 64;
   Max_FS_Summary_Bytes   : constant := 128;
   Max_Basis_Bytes        : constant := 96;
   Max_Net_Summary_Bytes  : constant := 80;

   subtype App_Name_Length     is Natural range 0 .. Max_App_Name_Bytes;
   subtype Storage_Root_Length is Natural range 0 .. Max_Storage_Root_Bytes;
   subtype FS_Summary_Length   is Natural range 0 .. Max_FS_Summary_Bytes;
   subtype Basis_Length        is Natural range 0 .. Max_Basis_Bytes;
   subtype Net_Summary_Length  is Natural range 0 .. Max_Net_Summary_Bytes;

   type App_Name_Text     is array (1 .. Max_App_Name_Bytes) of Character;
   type Storage_Root_Text is array (1 .. Max_Storage_Root_Bytes) of Character;
   type FS_Summary_Text   is array (1 .. Max_FS_Summary_Bytes) of Character;
   type Basis_Text        is array (1 .. Max_Basis_Bytes) of Character;
   type Net_Summary_Text  is array (1 .. Max_Net_Summary_Bytes) of Character;
   type Authority_Padding is array (1 .. 8) of Unsigned_8;

   type Authority_Flags is mod 2 ** 32;
   Auth_Flag_Active      : constant Authority_Flags := 1;
   Auth_Flag_Frozen      : constant Authority_Flags := 2;
   Auth_Flag_Shielded    : constant Authority_Flags := 4;
   Auth_Flag_Allow_Net   : constant Authority_Flags := 8;
   Auth_Flag_Allow_LAN   : constant Authority_Flags := 16;
   Auth_Flag_Allow_DNS   : constant Authority_Flags := 32;
   Auth_Flag_Allow_Write : constant Authority_Flags := 64;
   Auth_Flag_System_RO   : constant Authority_Flags := 128;
   Auth_Flag_Ephemeral   : constant Authority_Flags := 256;
   Auth_Flag_Require_HW  : constant Authority_Flags := 512;
   Auth_Flag_Confirmed   : constant Authority_Flags := 1024;
   Auth_Flag_Allow_Debug : constant Authority_Flags := 2048;
   Auth_Flag_Is_System   : constant Authority_Flags := 4096;

   Role_Bit_Desktop    : constant Unsigned_32 := 1;
   Role_Bit_Filesystem : constant Unsigned_32 := 2;
   Role_Bit_Netstack   : constant Unsigned_32 := 4;
   Role_Bit_Mixer      : constant Unsigned_32 := 8;
   Role_Bit_Config     : constant Unsigned_32 := 16;
   Role_Bit_Secrets    : constant Unsigned_32 := 32;
   Role_Bit_Printer    : constant Unsigned_32 := 64;
   Role_Bit_Debug      : constant Unsigned_32 := 128;

   type Authority_Snapshot is record
      --  WHO & WHERE identity
      Process_PID        : Unsigned_64 := 0;
      Launcher_PID       : Unsigned_64 := 0;
      Domain_Word        : Unsigned_64 := 0;
      Parent_Word        : Unsigned_64 := 0;
      --  WHEN timestamps (monotonic ms)
      Started_Ms         : Unsigned_64 := 0;
      Now_Ms             : Unsigned_64 := 0;
      --  WHAT flags, color, roles & caps
      Flags              : Authority_Flags := 0;
      Accent_RGB         : Unsigned_32 := 0;
      Allowed_Roles_Mask : Unsigned_32 := 0;
      Max_Connections    : Unsigned_16 := 0;
      Principal_Kind     : Unsigned_8 := 0;
      Auth_Level         : Unsigned_8 := 0;
      Presence           : Unsigned_8 := 0;
      Rank               : Unsigned_8 := 0;
      Depth              : Unsigned_8 := 0;
      Subdomain_Budget   : Unsigned_8 := 0;
      FS_Scope_Count     : Unsigned_8 := 0;
      Net_Scope_Count    : Unsigned_8 := 0;
      App_Name_Len       : Unsigned_8 := 0;
      Zone_Label_Len     : Unsigned_8 := 0;
      Storage_Root_Len   : Unsigned_8 := 0;
      FS_Summary_Len     : Unsigned_8 := 0;
      Basis_Len          : Unsigned_8 := 0;
      Net_Summary_Len    : Unsigned_8 := 0;
      Listen_Port_First  : Unsigned_16 := 0;
      Listen_Port_Last   : Unsigned_16 := 0;
      --  Text fields: Who, Where, What, Why, Network scopes
      App_Name           : App_Name_Text     := [others => ' '];
      Zone_Label         : Label_Text        := [others => ' '];
      Storage_Root       : Storage_Root_Text := [others => ' '];
      FS_Summary         : FS_Summary_Text   := [others => ' '];
      Basis              : Basis_Text        := [others => ' '];
      Net_Summary        : Net_Summary_Text  := [others => ' '];
      Reserved_Pad       : Authority_Padding := [others => 0];
   end record;
   for Authority_Snapshot use record
      Process_PID        at 0   range 0 .. 63;
      Launcher_PID       at 8   range 0 .. 63;
      Domain_Word        at 16  range 0 .. 63;
      Parent_Word        at 24  range 0 .. 63;
      Started_Ms         at 32  range 0 .. 63;
      Now_Ms             at 40  range 0 .. 63;
      Flags              at 48  range 0 .. 31;
      Accent_RGB         at 52  range 0 .. 31;
      Allowed_Roles_Mask at 56  range 0 .. 31;
      Max_Connections    at 60  range 0 .. 15;
      Principal_Kind     at 62  range 0 .. 7;
      Auth_Level         at 63  range 0 .. 7;
      Presence           at 64  range 0 .. 7;
      Rank               at 65  range 0 .. 7;
      Depth              at 66  range 0 .. 7;
      Subdomain_Budget   at 67  range 0 .. 7;
      FS_Scope_Count     at 68  range 0 .. 7;
      Net_Scope_Count    at 69  range 0 .. 7;
      App_Name_Len       at 70  range 0 .. 7;
      Zone_Label_Len     at 71  range 0 .. 7;
      Storage_Root_Len   at 72  range 0 .. 7;
      FS_Summary_Len     at 73  range 0 .. 7;
      Basis_Len          at 74  range 0 .. 7;
      Net_Summary_Len    at 75  range 0 .. 7;
      Listen_Port_First  at 76  range 0 .. 15;
      Listen_Port_Last   at 78  range 0 .. 15;
      App_Name           at 80  range 0 .. 255;
      Zone_Label         at 112 range 0 .. 191;
      Storage_Root       at 136 range 0 .. 511;
      FS_Summary         at 200 range 0 .. 1023;
      Basis              at 328 range 0 .. 767;
      Net_Summary        at 424 range 0 .. 639;
      Reserved_Pad       at 504 range 0 .. 63;
   end record;
   pragma Compile_Time_Error
     (Authority_Snapshot'Size /= 512 * 8,
      "Authority_Snapshot wire size must remain 512 bytes");

   --  SEC-027.7 (H8): RFC 6890 global-unicast IPv4 allowlist (host-order u32:
   --  a.b.c.d where bits 24..31 = a). Rejects 0/8, 10/8, 100.64/10 (CGNAT),
   --  127/8 (loopback), 169.254/16 (link-local), 172.16/12, 192.0.0/24,
   --  192.0.2/24 (TEST-NET-1), 192.88.99/24 (6to4), 192.168/16,
   --  198.18/15 (benchmarking), 198.51.100/24 (TEST-NET-2),
   --  203.0.113/24 (TEST-NET-3), 224/4 (multicast/mDNS/SSDP), and
   --  240/4 (reserved & 255.255.255.255 broadcast).
   function Is_Global_Unicast_IPv4 (Addr : Unsigned_32) return Boolean is
     (not (Shift_Right (Addr, 24) = 0                           --  0.0.0.0/8
           or else Shift_Right (Addr, 24) = 10                  --  10.0.0.0/8
           or else Shift_Right (Addr, 22) = 16#191#             --  100.64.0.0/10
           or else Shift_Right (Addr, 24) = 127                 --  127.0.0.0/8
           or else Shift_Right (Addr, 16) = 16#A9FE#            --  169.254.0.0/16
           or else Shift_Right (Addr, 20) = 16#AC1#             --  172.16.0.0/12
           or else Shift_Right (Addr, 8)  = 16#C00000#          --  192.0.0.0/24
           or else Shift_Right (Addr, 8)  = 16#C00002#          --  192.0.2.0/24
           or else Shift_Right (Addr, 8)  = 16#C05863#          --  192.88.99.0/24
           or else Shift_Right (Addr, 16) = 16#C0A8#            --  192.168.0.0/16
           or else Shift_Right (Addr, 17) = 16#6309#            --  198.18.0.0/15
           or else Shift_Right (Addr, 8)  = 16#C63364#          --  198.51.100.0/24
           or else Shift_Right (Addr, 8)  = 16#CB0071#          --  203.0.113.0/24
           or else Shift_Right (Addr, 28) >= 14));              --  224.0.0.0/4 & 240.0.0.0/4

   --  Non-global / local / special-purpose IPv4 predicate (complement of
   --  Is_Global_Unicast_IPv4 so deny-LAN ceilings default-deny all non-global IPs).
   function Is_Private_Or_Local_IPv4 (Addr : Unsigned_32) return Boolean is
     (not Is_Global_Unicast_IPv4 (Addr));

private
   --  Private wire bit layout definitions (never exposed to callers).
   Bit_Net_Allow   : constant Unsigned_64 := 1;
   Bit_Net_LAN     : constant Unsigned_64 := 2;
   Bit_Net_DNS     : constant Unsigned_64 := 4;
   Bit_Net_Listen  : constant Unsigned_64 := 8;
   Mask_Net_Valid  : constant Unsigned_64 :=
     Bit_Net_Allow or Bit_Net_LAN or Bit_Net_DNS or Bit_Net_Listen;

   Bit_Sec_Local   : constant Unsigned_64 := 1;
   Bit_Sec_Step_Up : constant Unsigned_64 := 2;
   Mask_Sec_Valid  : constant Unsigned_64 := Bit_Sec_Local or Bit_Sec_Step_Up;

   Bit_Claim_Local   : constant Unsigned_64 := 256;
   Bit_Claim_Confirm : constant Unsigned_64 := 512;
   Mask_Claim_Valid  : constant Unsigned_64 := 16#FF# or Bit_Claim_Local or Bit_Claim_Confirm;

   Bit_Cfg_Isolated  : constant Unsigned_64 := 1;
   Bit_Cfg_System_RO : constant Unsigned_64 := 2;
   Bit_Cfg_System_RW : constant Unsigned_64 := 4;
   Mask_Cfg_Valid    : constant Unsigned_64 :=
     Bit_Cfg_Isolated or Bit_Cfg_System_RO or Bit_Cfg_System_RW;

   Bit_Mod_Shielded  : constant Unsigned_64 := 1;
   Bit_Mod_Network   : constant Unsigned_64 := 2;
   Bit_Mod_LAN       : constant Unsigned_64 := 4;
   Bit_Mod_Open_Text : constant Unsigned_64 := 8;
   Mask_Mod_Valid    : constant Unsigned_64 :=
     Bit_Mod_Shielded or Bit_Mod_Network or Bit_Mod_LAN or Bit_Mod_Open_Text;

   function Encode_Model_Locality (L : Wire_Model_Locality) return Unsigned_64 is
     (case L is
         when Locality_Local_Shielded => 0,
         when Locality_Local_Standard => 1,
         when Locality_Remote_LAN     => 2,
         when Locality_Remote_Cloud   => 3);

   Bit_Sto_Has_Root     : constant Unsigned_64 := 1;
   Bit_Sto_Allow_Write  : constant Unsigned_64 := 2;
   Bit_Sto_System_RO    : constant Unsigned_64 := 4;
   Bit_Sto_Ephemeral    : constant Unsigned_64 := 8;
   Bit_Sto_Agent_Work   : constant Unsigned_64 := 16;
   Bit_Sto_Agent_Pers   : constant Unsigned_64 := 32;
   Mask_Sto_Flags_Valid : constant Unsigned_64 :=
     Bit_Sto_Has_Root or Bit_Sto_Allow_Write or Bit_Sto_System_RO
     or Bit_Sto_Ephemeral or Bit_Sto_Agent_Work or Bit_Sto_Agent_Pers;

   Bit_Meta_Shielded : constant Unsigned_64 := 1;
   Bit_Meta_Headless : constant Unsigned_64 := 2;
   Bit_Meta_HWKey    : constant Unsigned_64 := 4;
   Mask_Meta_Flags   : constant Unsigned_64 :=
     Bit_Meta_Shielded or Bit_Meta_Headless or Bit_Meta_HWKey;

   Bit_UC_Confirm : constant Unsigned_64 := 4;
   Bit_UC_Seat    : constant Unsigned_64 := 256;
   Mask_UC_Valid  : constant Unsigned_64 :=
     3 or Bit_UC_Confirm or 16#00F0# or Bit_UC_Seat;

   function Encode_Net_Bits (P : Net_Access_Policy) return Unsigned_64 is
     ((if P.Allow_Network     then Bit_Net_Allow else 0)
      or (if P.Allow_LAN_RFC1918 then Bit_Net_LAN else 0)
      or (if P.Allow_DNS         then Bit_Net_DNS else 0)
      or (if P.Allow_Listen      then Bit_Net_Listen else 0));

   function Encode_Auth (A : Wire_Auth_Level) return Unsigned_64 is
     (case A is
         when Auth_Unauthenticated => 0,
         when Auth_Password_Or_PIN => 1,
         when Auth_Hardware_Key    => 2,
         when Auth_Federated_MFA   => 3);

   function Encode_Presence (P : Wire_Presence) return Unsigned_64 is
     (case P is
         when Presence_Unattended     => 0,
         when Presence_Remote         => 1,
         when Presence_Local_Keyboard => 2,
         when Presence_Local_Touch    => 3);

   function Encode_Issuer (I : Wire_Issuer) return Unsigned_64 is
     (case I is
         when Issuer_None           => 0,
         when Issuer_Local_Owner    => 1,
         when Issuer_Local_Password => 2,
         when Issuer_Hardware_Key   => 3,
         when Issuer_Federated_IdP  => 4);

   function Encode_Principal (K : Wire_Principal_Kind) return Unsigned_64 is
     (case K is
         when Principal_System           => 0,
         when Principal_Machine_Owner    => 1,
         when Principal_Admin_User       => 2,
         when Principal_Standard_User    => 3,
         when Principal_Autonomous_Agent => 4,
         when Principal_Ephemeral_Guest  => 5);

   function Encode_Domain_Target
     (Label  : Unsigned_32;
      Target : DI.Domain_Identity) return Encoded_Control
   is
     ((Label  => Label,
       Length => 1,
       Words  => [0 => DI.To_Word (Target), others => 0]));

   function Encode_Net_Ceiling (Spec : Net_Ceiling_Spec) return Encoded_Control is
     ((Label  => Op_Set_Domain_Ceiling,
       Length => 3,
       Words  =>
         [0 => DI.To_Word (Spec.Domain),
          1 => Encode_Net_Bits (Spec.Access_Policy),
          2 => Unsigned_64 (Spec.Max_Connections)
               or Shift_Left (Unsigned_64 (Spec.Listen_Port_First), 16)
               or Shift_Left (Unsigned_64 (Spec.Listen_Port_Last), 32),
          3 => 0]));

   function Encode_Secrets_Ceiling (Spec : Secrets_Ceiling_Spec) return Encoded_Control is
     ((Label  => Op_Set_Domain_Ceiling,
       Length => (if Spec.Has_Claims then 4 else 3),
       Words  =>
         [0 => DI.To_Word (Spec.Domain),
          1 => (if Spec.Require_Local then Bit_Sec_Local else 0)
               or (if Spec.Require_Step_Up then Bit_Sec_Step_Up else 0),
          2 => Encode_Auth (Spec.Min_Auth),
          3 => (if Spec.Has_Claims then
                   Encode_Auth (Spec.Current_Auth)
                   or (if Spec.Local_Present then Bit_Claim_Local else 0)
                   or (if Spec.Confirmed_Recently then Bit_Claim_Confirm else 0)
                else 0)]));

   function Encode_Config_Ceiling (Spec : Config_Ceiling_Spec) return Encoded_Control is
     ((Label  => Op_Set_Domain_Ceiling,
       Length => (if Spec.Has_Parent then 3 else 2),
       Words  =>
         [0 => DI.To_Word (Spec.Domain),
          1 => (if Spec.Isolated_RW then Bit_Cfg_Isolated else 0)
               or (if Spec.Allow_System_RO then Bit_Cfg_System_RO else 0)
               or (if Spec.Allow_System_RW then Bit_Cfg_System_RW else 0),
          2 => (if Spec.Has_Parent then DI.To_Word (Spec.Parent_Domain) else 0),
          3 => 0]));

   function Encode_Models_Ceiling (Spec : Models_Ceiling_Spec) return Encoded_Control is
     ((Label  => Op_Set_Domain_Ceiling,
       Length => 3,
       Words  =>
         [0 => DI.To_Word (Spec.Domain),
          1 => (if Spec.Shielded then Bit_Mod_Shielded else 0)
               or (if Spec.Network_Allowed then Bit_Mod_Network else 0)
               or (if Spec.LAN_Allowed then Bit_Mod_LAN else 0)
               or (if Spec.Allow_Open_Text_To_Agent then Bit_Mod_Open_Text else 0),
          2 => Encode_Model_Locality (Spec.Max_Locality)
               or Shift_Left (Unsigned_64 (Spec.Ram_Ceiling_MiB), 16),
          3 => 0]));

   function Encode_Spawn_Sub (Spec : Spawn_Sub_Spec) return Encoded_Control is
     ((Label  => Op_Domain_Spawn_Sub,
       Length => 4,
       Words  =>
         [0 => DI.To_Word (Spec.Parent_Domain),
          1 => Encode_Net_Bits (Spec.Network),
          2 => (if Spec.Storage.Has_Root then Bit_Sto_Has_Root else 0)
               or (if Spec.Storage.Allow_Write then Bit_Sto_Allow_Write else 0)
               or (if Spec.Storage.Allow_System_RO then Bit_Sto_System_RO else 0)
               or (if Spec.Storage.Ephemeral then Bit_Sto_Ephemeral else 0)
               or (if Spec.Storage.Agent_Work_Scope then Bit_Sto_Agent_Work else 0)
               or (if Spec.Storage.Agent_Personal_RO then Bit_Sto_Agent_Pers else 0)
               or Shift_Left (Unsigned_64 (Spec.Storage.Segment_Id), 32),
          3 => (if Spec.Shielded then Bit_Meta_Shielded else 0)
               or (if Spec.Headless then Bit_Meta_Headless else 0)
               or (if Spec.Require_Hardware_Key then Bit_Meta_HWKey else 0)
               or Shift_Left (Unsigned_64 (Spec.Rank), 8)
               or Shift_Left (Unsigned_64 (Spec.Subdomain_Budget), 16)
               or Shift_Left (Encode_Principal (Spec.Principal), 24)]));

   function Encode_Update_Claims (Spec : Update_Claims_Spec) return Encoded_Control is
     ((Label  => Op_Domain_Update_Claims,
       Length => (if Spec.Has_Target then 4 else 3),
       Words  =>
         [0 => Unsigned_64 (Spec.Principal_Id),
          1 => Encode_Auth (Spec.Auth),
          2 => Encode_Presence (Spec.Presence)
               or (if Spec.Confirmed_Recently then Bit_UC_Confirm else 0)
               or Shift_Left (Encode_Issuer (Spec.Issuer), 4)
               or (if Spec.Seat_Switch then Bit_UC_Seat else 0),
          3 => (if Spec.Has_Target then DI.To_Word (Spec.Target_Domain) else 0)]));

   function Encode_Authority_Query (Query : Authority_Query) return Encoded_Control is
     ((Label  => Op_Domain_Authority,
       Length => 2,
       Words  =>
         [0 => Query.Target_PID,
          1 => DI.To_Word (Query.Target_Domain),
          2 => 0,
          3 => 0]));

end Domain_Control_ABI;
