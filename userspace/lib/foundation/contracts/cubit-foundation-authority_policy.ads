------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-source-of-truth declarative role-to-provider and authority-badge
--  policy table shared by procmgr, services, protocols, and Foundation.Audit
--  (FOUND-001.1).
--
--  @description
--  Replaces duplicated raw hex authorityTag literals and ad-hoc pkgId /
--  Target_Domain if-ladders in procmgr with explicit named capability roles.
--  Pure SPARK, proved at GNATprove Level 2 with zero pragma Assume.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Foundation.Authority_Policy with
   Pure,
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  Provider service roles (matches native-runtime-services.ccl)
   ---------------------------------------------------------------------------
   Provider_Devmgr    : constant Role_ID := 7;
   Provider_Mixer     : constant Role_ID := 9;
   Provider_Desktop   : constant Role_ID := 15;
   Provider_Display   : constant Role_ID := 16;
   Provider_Clock     : constant Role_ID := 19;
   Provider_TLS       : constant Role_ID := 23;
   Provider_ACPI      : constant Role_ID := 29;
   Provider_Secrets   : constant Role_ID := 38;
   Provider_Power     : constant Role_ID := 42;
   Provider_HWKey     : constant Role_ID := 54;
   Provider_USB_Audio : constant Role_ID := 60;
   Provider_Models    : constant Role_ID := 62;
   Provider_TPM       : constant Role_ID := 63;
   Provider_Camera    : constant Role_ID := 64;
   Provider_Bluetooth : constant Role_ID := 65;
   Provider_Extfs     : constant Role_ID := 82;
   Provider_Fat32     : constant Role_ID := 83;
   Provider_Bcachefs  : constant Role_ID := 84;

   ---------------------------------------------------------------------------
   --  Named capability roles (matches native-runtime-services.ccl)
   ---------------------------------------------------------------------------
   Role_Mixer_Playback     : constant Role_ID := 9;
   Role_Mixer_Control      : constant Role_ID := 20;
   Role_Clock_Control      : constant Role_ID := 22;
   Role_ACPI_Observer      : constant Role_ID := 29;
   Role_Disk_Install       : constant Role_ID := 30;
   Role_Display_Capture    : constant Role_ID := 39;
   Role_ACPI_Power         : constant Role_ID := 41;
   Role_Power_Desktop      : constant Role_ID := 43;
   Role_Power_Console      : constant Role_ID := 44;
   Role_Power_Sources      : constant Role_ID := 49;
   Role_Power_Profile      : constant Role_ID := 55;
   Role_USB_Audio          : constant Role_ID := 60;
   Role_Models             : constant Role_ID := 62;
   Role_Camera_Client      : constant Role_ID := 64;
   Role_Bluetooth_Admin    : constant Role_ID := 65;
   Role_Audio_Capture      : constant Role_ID := 66;
   Role_Bluetooth_Observer : constant Role_ID := 67;
   Role_Camera_Observer    : constant Role_ID := 68;
   Role_Mixer_BT_Sink      : constant Role_ID := 69;
   Role_Devmgr_USB_BT      : constant Role_ID := 70;
   Role_Devmgr_USB_Video   : constant Role_ID := 71;
   Role_HWKey_Vault        : constant Role_ID := 72;
   Role_Secrets_Builder    : constant Role_ID := 73;
   Role_Secrets_Admin      : constant Role_ID := 74;
   Role_TLS_Login_Helper   : constant Role_ID := 75;
   Role_Secrets_Login_Help : constant Role_ID := 76;
   Role_TPM_Vault          : constant Role_ID := 77;
   Role_ACPI_Devices       : constant Role_ID := 78;
   Role_Secrets_Policy     : constant Role_ID := 79;
   Role_TLS_Policy         : constant Role_ID := 80;
   Role_Devmgr_Guest_Tools : constant Role_ID := 81;

   ---------------------------------------------------------------------------
   --  Canonical authority badges (defined ONCE here — zero raw hex copies)
   ---------------------------------------------------------------------------
   Badge_USB_Audio           : constant Authority_Badge := 16#5553_4241_5544_0001#;
   Badge_Models              : constant Authority_Badge := 16#4D4F_4445_4C53_0001#;
   Badge_Camera_Client       : constant Authority_Badge := 16#4341_4D45_5241_0001#;
   Badge_Camera_Observer     : constant Authority_Badge := 16#4341_4D45_5241_0002#;
   Badge_BT_Admin            : constant Authority_Badge := 16#4254_4144_4D49_0001#;
   Badge_BT_Observer         : constant Authority_Badge := 16#4254_4F42_5356_0001#;
   Badge_BT_Sink             : constant Authority_Badge := 16#4254_5349_4E4B_0001#;
   Badge_Devmgr_USB_BT       : constant Authority_Badge := 16#444D_4254_4341_0001#;
   Badge_Devmgr_USB_Video    : constant Authority_Badge := 16#444D_5649_4445_0001#;
   Badge_HWKey_Vault         : constant Authority_Badge := 16#4857_564B#;
   Badge_Mixer_Playback      : constant Authority_Badge := 16#4D49_5845_5200_0001#;
   Badge_Mixer_Control       : constant Authority_Badge := 16#8000_0000_0000_0001#;
   Badge_Clock_Control       : constant Authority_Badge := 16#8000_0000_0000_0002#;
   Badge_ACPI_Observer       : constant Authority_Badge := 16#4143_5049_4F42_5356#;
   Badge_Disk_Install        : constant Authority_Badge := 16#4449_534B_494E_5354#;
   Badge_Display_Capture     : constant Authority_Badge := 16#4453_4350_0000_0001#;
   Badge_ACPI_Power          : constant Authority_Badge := 16#5057_524D_4752_0001#;
   Badge_Power_Desktop       : constant Authority_Badge := 16#5057_5244_534B_0001#;
   Badge_Power_Console       : constant Authority_Badge := 16#5057_5243_4F4E_0001#;
   Badge_Power_Sources       : constant Authority_Badge := 16#5057_5253_5243_0001#;
   Badge_Power_Profile       : constant Authority_Badge := 16#5057_5250_524F_0001#;
   Badge_Audio_Capture       : constant Authority_Badge := 16#4D49_5845_5200_0002#;
   Badge_Secrets_Builder     : constant Authority_Badge := 16#5343_4252#;
   Badge_Secrets_Admin       : constant Authority_Badge := 16#5343_4144#;
   Badge_TLS_Login_Helper    : constant Authority_Badge := 16#4C48_544C#;
   Badge_Secrets_Login_Help  : constant Authority_Badge := 16#4C48_5343#;
   Badge_TPM_Vault           : constant Authority_Badge := 16#5450_4D56#;
   Badge_ACPI_Devices        : constant Authority_Badge := 16#4143_5049_4445_5653#;
   Badge_Secrets_Policy      : constant Authority_Badge := 16#5343_504F#;
   Badge_TLS_Policy          : constant Authority_Badge := 16#8000_0000_0000_0003#;
   Badge_Devmgr_Guest_Tools  : constant Authority_Badge := 16#444D_4754_5352_0001#;
   Badge_Extfs               : constant Authority_Badge := 16#4558_5446_5300_0001#;
   Badge_Fat32               : constant Authority_Badge := 16#4641_5433_3200_0001#;
   Badge_Bcachefs            : constant Authority_Badge := 16#4243_4846_5300_0001#;

   --  Sensitivity tier mirrored from CCL.Service_Roles / Domain_Policy.
   type Policy_Tier is (Tier_Standard, Tier_Admin, Tier_TCB);

   type Role_Policy is record
      Role          : Role_ID         := No_Role;
      Provider      : Role_ID         := No_Role;
      Badge         : Authority_Badge := No_Badge;
      Level         : Authority_Level := Auth_Any;
      Tier          : Policy_Tier     := Tier_Standard;
      System_Only   : Boolean         := False;
      Refreshable   : Boolean         := False;
      Issued_By_FAP : Boolean         := True;
   end record;

   type Policy_Index is range 1 .. 34;
   type Policy_Table is array (Policy_Index) of Role_Policy;

   Policies : constant Policy_Table :=
     [1  => (Role          => Role_USB_Audio,
             Provider      => Provider_USB_Audio,
             Badge         => Badge_USB_Audio,
             Level         => Auth_Client,
             Tier          => Tier_Standard,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      2  => (Role          => Role_Models,
             Provider      => Provider_Models,
             Badge         => Badge_Models,
             Level         => Auth_Client,
             Tier          => Tier_Standard,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      3  => (Role          => Role_Camera_Client,
             Provider      => Provider_Camera,
             Badge         => Badge_Camera_Client,
             Level         => Auth_Client,
             Tier          => Tier_Standard,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      4  => (Role          => Role_Camera_Observer,
             Provider      => Provider_Camera,
             Badge         => Badge_Camera_Observer,
             Level         => Auth_Observer,
             Tier          => Tier_Admin,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      5  => (Role          => Role_Bluetooth_Admin,
             Provider      => Provider_Bluetooth,
             Badge         => Badge_BT_Admin,
             Level         => Auth_Admin,
             Tier          => Tier_Admin,
             System_Only   => False,
             Refreshable   => True,
             Issued_By_FAP => True),
      6  => (Role          => Role_Bluetooth_Observer,
             Provider      => Provider_Bluetooth,
             Badge         => Badge_BT_Observer,
             Level         => Auth_Observer,
             Tier          => Tier_Standard,
             System_Only   => False,
             Refreshable   => True,
             Issued_By_FAP => True),
      7  => (Role          => Role_Mixer_BT_Sink,
             Provider      => Provider_Mixer,
             Badge         => Badge_BT_Sink,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      8  => (Role          => Role_Devmgr_USB_BT,
             Provider      => Provider_Devmgr,
             Badge         => Badge_Devmgr_USB_BT,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      9  => (Role          => Role_Devmgr_USB_Video,
             Provider      => Provider_Devmgr,
             Badge         => Badge_Devmgr_USB_Video,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      10 => (Role          => Role_HWKey_Vault,
             Provider      => Provider_HWKey,
             Badge         => Badge_HWKey_Vault,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      11 => (Role          => Role_Mixer_Playback,
             Provider      => Provider_Mixer,
             Badge         => Badge_Mixer_Playback,
             Level         => Auth_Client,
             Tier          => Tier_Standard,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      12 => (Role          => Role_Mixer_Control,
             Provider      => Provider_Mixer,
             Badge         => Badge_Mixer_Control,
             Level         => Auth_Admin,
             Tier          => Tier_Admin,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      13 => (Role          => Role_Clock_Control,
             Provider      => Provider_Clock,
             Badge         => Badge_Clock_Control,
             Level         => Auth_Admin,
             Tier          => Tier_Admin,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      14 => (Role          => Role_ACPI_Observer,
             Provider      => Provider_ACPI,
             Badge         => Badge_ACPI_Observer,
             Level         => Auth_Observer,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      15 => (Role          => Role_Disk_Install,
             Provider      => Provider_Devmgr,
             Badge         => Badge_Disk_Install,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      16 => (Role          => Role_Display_Capture,
             Provider      => Provider_Desktop,
             Badge         => Badge_Display_Capture,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      17 => (Role          => Role_ACPI_Power,
             Provider      => Provider_ACPI,
             Badge         => Badge_ACPI_Power,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      18 => (Role          => Role_Power_Desktop,
             Provider      => Provider_Power,
             Badge         => Badge_Power_Desktop,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      19 => (Role          => Role_Power_Console,
             Provider      => Provider_Power,
             Badge         => Badge_Power_Console,
             Level         => Auth_Admin,
             Tier          => Tier_Admin,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      20 => (Role          => Role_Power_Sources,
             Provider      => Provider_Power,
             Badge         => Badge_Power_Sources,
             Level         => Auth_Observer,
             Tier          => Tier_Standard,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      21 => (Role          => Role_Power_Profile,
             Provider      => Provider_Power,
             Badge         => Badge_Power_Profile,
             Level         => Auth_Client,
             Tier          => Tier_Standard,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      22 => (Role          => Role_Audio_Capture,
             Provider      => Provider_Mixer,
             Badge         => Badge_Audio_Capture,
             Level         => Auth_Admin,
             Tier          => Tier_Admin,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      23 => (Role          => Role_Secrets_Builder,
             Provider      => Provider_Secrets,
             Badge         => Badge_Secrets_Builder,
             Level         => Auth_Builder,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      24 => (Role          => Role_Secrets_Admin,
             Provider      => Provider_Secrets,
             Badge         => Badge_Secrets_Admin,
             Level         => Auth_Admin,
             Tier          => Tier_Admin,
             System_Only   => False,
             Refreshable   => False,
             Issued_By_FAP => True),
      25 => (Role          => Role_TLS_Login_Helper,
             Provider      => Provider_TLS,
             Badge         => Badge_TLS_Login_Helper,
             Level         => Auth_Login_Helper,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      26 => (Role          => Role_Secrets_Login_Help,
             Provider      => Provider_Secrets,
             Badge         => Badge_Secrets_Login_Help,
             Level         => Auth_Login_Helper,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      27 => (Role          => Role_TPM_Vault,
             Provider      => Provider_TPM,
             Badge         => Badge_TPM_Vault,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      28 => (Role          => Role_ACPI_Devices,
             Provider      => Provider_ACPI,
             Badge         => Badge_ACPI_Devices,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      29 => (Role          => Role_Secrets_Policy,
             Provider      => Provider_Secrets,
             Badge         => Badge_Secrets_Policy,
             Level         => Auth_Policy,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      30 => (Role          => Role_TLS_Policy,
             Provider      => Provider_TLS,
             Badge         => Badge_TLS_Policy,
             Level         => Auth_Policy,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      31 => (Role          => Role_Devmgr_Guest_Tools,
             Provider      => Provider_Devmgr,
             Badge         => Badge_Devmgr_Guest_Tools,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      32 => (Role          => Provider_Extfs,
             Provider      => Provider_Extfs,
             Badge         => Badge_Extfs,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      33 => (Role          => Provider_Fat32,
             Provider      => Provider_Fat32,
             Badge         => Badge_Fat32,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True),
      34 => (Role          => Provider_Bcachefs,
             Provider      => Provider_Bcachefs,
             Badge         => Badge_Bcachefs,
             Level         => Auth_System_TCB,
             Tier          => Tier_TCB,
             System_Only   => True,
             Refreshable   => False,
             Issued_By_FAP => True)];

   function Has_Policy (Role : Role_ID) return Boolean is
     (for some I in Policy_Index =>
        Policies (I).Issued_By_FAP and then Policies (I).Role = Role);

   function Policy_Index_Of (Role : Role_ID) return Policy_Index
   with
      Pre  => Has_Policy (Role),
      Post => Policies (Policy_Index_Of'Result).Role = Role;

   function Policy_For (Role : Role_ID) return Role_Policy is
     (Policies (Policy_Index_Of (Role)))
   with
      Pre  => Has_Policy (Role),
      Post => Policy_For'Result.Role = Role;

   function Provider_Of (Role : Role_ID) return Role_ID is
     (if Has_Policy (Role) then Policy_For (Role).Provider else Role);

   function Badge_Of (Role : Role_ID) return Authority_Badge is
     (if Has_Policy (Role) then Policy_For (Role).Badge else No_Badge);

   function Is_System_Only (Role : Role_ID) return Boolean is
     (Has_Policy (Role) and then Policy_For (Role).System_Only);

   function Is_Bluetooth_Role (Role : Role_ID) return Boolean is
     (Role = Role_Bluetooth_Admin or else Role = Role_Bluetooth_Observer);

   --  Maps legacy manifest role requests plus package identity / Login_Helper
   --  confinement onto the explicit capability role in Policies, keeping
   --  compatibility with existing signed manifests while centralizing all
   --  authority policy inside this unit.
   function Resolve_Mint_Role
     (Requested_Role   : Role_ID;
      Package_Identity : String;
      Is_Login_Helper  : Boolean) return Role_ID
   is
     (if Is_Login_Helper and then Requested_Role = Provider_TLS then
         Role_TLS_Login_Helper
      elsif Is_Login_Helper and then Requested_Role = Provider_Secrets then
         Role_Secrets_Login_Help
      elsif Requested_Role = Provider_Secrets
        and then (Package_Identity = "com.cubit.desktop"
                  or else Package_Identity = "com.cubit.ccl-build")
      then
         Role_Secrets_Builder
      elsif Requested_Role = Provider_Secrets
        and then (Package_Identity = "com.cubit.secrets-app"
                  or else Package_Identity = "com.cubit.installer"
                  or else Package_Identity = "com.cubit.install"
                  or else Package_Identity = "com.cubit.ccl-console"
                  or else Package_Identity = "com.cubit.agent")
      then
         Role_Secrets_Admin
      elsif Requested_Role = Provider_TPM
        and then Package_Identity = "com.cubit.secrets"
      then
         Role_TPM_Vault
      else
         Requested_Role)
   with Global => null;

   --  Returns True when Held_Level dominates Required for ordinary hierarchical
   --  roles (Admin > Client > Observer > Any) or matches exact specialized roles.
   function Level_Satisfies
     (Held     : Authority_Level;
      Required : Authority_Level) return Boolean
   is
     (case Required is
         when Auth_Any          => True,
         when Auth_Observer     => Held in Auth_Observer | Auth_Client | Auth_Admin,
         when Auth_Client       => Held in Auth_Client | Auth_Admin,
         when Auth_Admin        => Held = Auth_Admin,
         when Auth_Builder      => Held = Auth_Builder,
         when Auth_Login_Helper => Held = Auth_Login_Helper,
         when Auth_Policy       => Held = Auth_Policy,
         when Auth_System_TCB   => Held = Auth_System_TCB);

   --  Server-side and Audit-side admission gate for Foundation-badged providers.
   function Badge_Satisfies
     (Badge    : Authority_Badge;
      Provider : Role_ID;
      Required : Authority_Level) return Boolean is
     (Required = Auth_Any
      or else (Badge /= No_Badge
               and then (for some I in Policy_Index =>
                           Policies (I).Provider = Provider
                           and then Policies (I).Badge = Badge
                           and then Level_Satisfies (Policies (I).Level, Required))));

   function Raw_Badge_Satisfies
     (Raw_Tag  : Unsigned_64;
      Provider : Role_ID;
      Required : Authority_Level) return Boolean is
     (Badge_Satisfies (Authority_Badge (Raw_Tag), Provider, Required));

   ---------------------------------------------------------------------------
   --  Ghost Proof Lemmas (GNATprove Level 2, 0 pragma Assume)
   ---------------------------------------------------------------------------
   procedure Lemma_Policies_Well_Formed
   with
      Ghost,
      Global => null,
      Post   =>
        (for all I in Policy_Index =>
           Policies (I).Issued_By_FAP
           and then Policies (I).Role /= No_Role
           and then Policies (I).Provider /= No_Role
           and then Policies (I).Badge /= No_Badge
           and then (if Policies (I).Tier = Tier_TCB then Policies (I).System_Only));

   procedure Lemma_Roles_And_Badges_Unique
   with
      Ghost,
      Global => null,
      Post   =>
        (for all I in Policy_Index =>
           (for all J in Policy_Index =>
              (if I /= J then
                  Policies (I).Role /= Policies (J).Role
                  and then Policies (I).Badge /= Policies (J).Badge)));

   procedure Lemma_Observer_Cannot_Elevate
   with
      Ghost,
      Global => null,
      Post   =>
        Badge_Satisfies (Badge_BT_Observer, Provider_Bluetooth, Auth_Observer)
        and then not Badge_Satisfies (Badge_BT_Observer, Provider_Bluetooth, Auth_Client)
        and then not Badge_Satisfies (Badge_BT_Observer, Provider_Bluetooth, Auth_Admin)
        and then Badge_Satisfies (Badge_BT_Admin, Provider_Bluetooth, Auth_Observer)
        and then Badge_Satisfies (Badge_BT_Admin, Provider_Bluetooth, Auth_Admin)
        and then Badge_Satisfies (Badge_Camera_Observer, Provider_Camera, Auth_Observer)
        and then not Badge_Satisfies (Badge_Camera_Observer, Provider_Camera, Auth_Client)
        and then not Badge_Satisfies (Badge_Camera_Observer, Provider_Camera, Auth_Admin)
        and then Badge_Satisfies (Badge_Camera_Client, Provider_Camera, Auth_Observer)
        and then Badge_Satisfies (Badge_Camera_Client, Provider_Camera, Auth_Client)
        and then Badge_Satisfies (Badge_Power_Sources, Provider_Power, Auth_Observer)
        and then not Badge_Satisfies (Badge_Power_Sources, Provider_Power, Auth_Admin)
        and then Badge_Satisfies (Badge_Secrets_Builder, Provider_Secrets, Auth_Builder)
        and then not Badge_Satisfies (Badge_Secrets_Builder, Provider_Secrets, Auth_Admin);

   procedure Lemma_Cross_Provider_And_Zero_Denied
     (Provider : Role_ID;
      Required : Authority_Level)
   with
      Ghost,
      Global => null,
      Pre    => Required /= Auth_Any,
      Post   =>
        not Badge_Satisfies (No_Badge, Provider, Required)
        and then (if Provider /= Provider_Bluetooth then
                     not Badge_Satisfies (Badge_BT_Admin, Provider, Required))
        and then (if Provider /= Provider_Camera then
                     not Badge_Satisfies (Badge_Camera_Client, Provider, Required));

end CuBit.Foundation.Authority_Policy;
