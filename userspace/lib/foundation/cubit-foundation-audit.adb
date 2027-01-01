------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO;
with ACPI_Protocol;
with CCL.Service_Roles;
with CuBit.ACPI_Devices;
with CuBit.Audio_Control;
with CuBit.Bluetooth_Protocol;
with CuBit.Camera_Protocol;
with CuBit.CPU_Power;
with CuBit.Disk_Install;
with CuBit.Display_Capture;
with CuBit.Login_Helper_Protocol;
with CuBit.Power_Event_Exchange;
with CuBit.Power_Requests;
with CuBit.Power_Sources;
with CuBit.Secrets_Protocol;
with CuBit.TLS_Protocol;
with CuBit.USB_BT_Protocol;
with CuBit.USB_Video_Protocol;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Contracts.ACPI;
with CuBit.Foundation.Contracts.Config;
with CuBit.Foundation.Contracts.Desktop;
with CuBit.Foundation.Contracts.Display;
with CuBit.Foundation.Contracts.File_Picker;
with CuBit.Foundation.Contracts.Filesystem;
with CuBit.Foundation.Contracts.HWKey;
with CuBit.Foundation.Contracts.Installer;
with CuBit.Foundation.Contracts.Mixer;
with CuBit.Foundation.Contracts.Netmgr;
with CuBit.Foundation.Contracts.Power;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Foundation.Contracts.TLS;
with CuBit.Foundation.Contracts.Volume_Backend;
with Domain_Policy;
with HWKey_Protocol;
with Launch_Attenuation;
with Session_Launch;

package body CuBit.Foundation.Audit is

   package AC  renames CuBit.Audio_Control;
   package AD  renames CuBit.ACPI_Devices;
   package AP  renames CuBit.Foundation.Authority_Policy;
   package ACP renames ACPI_Protocol;
   package BP  renames CuBit.Bluetooth_Protocol;
   package CP  renames CuBit.Camera_Protocol;
   package CPU renames CuBit.CPU_Power;
   package DI  renames CuBit.Disk_Install;
   package DC  renames CuBit.Display_Capture;
   package LHP renames CuBit.Login_Helper_Protocol;
   package PE  renames CuBit.Power_Event_Exchange;
   package PR  renames CuBit.Power_Requests;
   package PS  renames CuBit.Power_Sources;
   package SP  renames CuBit.Secrets_Protocol;
   package TP  renames CuBit.TLS_Protocol;
   package C_ACPI       renames CuBit.Foundation.Contracts.ACPI;
   package C_Config     renames CuBit.Foundation.Contracts.Config;
   package C_Desktop    renames CuBit.Foundation.Contracts.Desktop;
   package C_Display    renames CuBit.Foundation.Contracts.Display;
   package C_File_Picker renames CuBit.Foundation.Contracts.File_Picker;
   package C_Filesystem renames CuBit.Foundation.Contracts.Filesystem;
   package C_HWKey      renames CuBit.Foundation.Contracts.HWKey;
   package C_Installer  renames CuBit.Foundation.Contracts.Installer;
   package C_Mixer      renames CuBit.Foundation.Contracts.Mixer;
   package C_Netmgr     renames CuBit.Foundation.Contracts.Netmgr;
   package C_Power      renames CuBit.Foundation.Contracts.Power;
   package CS           renames CuBit.Foundation.Contracts.Secrets;
   package C_TLS        renames CuBit.Foundation.Contracts.TLS;
   package C_Vol_Back   renames CuBit.Foundation.Contracts.Volume_Backend;
   package SR  renames CCL.Service_Roles;
   package DP  renames Domain_Policy;
   package LAtt renames Launch_Attenuation;
   package SL  renames Session_Launch;

   use type SR.Role_Tier;
   use type AP.Policy_Tier;
   use type DP.Role_Tier;
   use type DP.Principal_Kind;

   type Zone_Preset is
     (Zone_System,
      Zone_Personal_Home,
      Zone_User,
      Zone_Admin,
      Zone_Work,
      Zone_Agent,
      Zone_Guest);

   function To_DP_Tier (T : SR.Role_Tier) return DP.Role_Tier is
     (case T is
         when SR.Standard_Role => DP.Standard_Role,
         when SR.Admin_Control => DP.Admin_Control,
         when SR.TCB_Hardware  => DP.TCB_Hardware);

   function To_Policy_Tier (T : SR.Role_Tier) return AP.Policy_Tier is
     (case T is
         when SR.Standard_Role => AP.Tier_Standard,
         when SR.Admin_Control => AP.Tier_Admin,
         when SR.TCB_Hardware  => AP.Tier_TCB);

   --  Build realistic Trust Domain Spec + Principal matching system.ccl.
   procedure Build_Zone
     (Zone      : Zone_Preset;
      Principal : out DP.Principal_Kind;
      Spec      : out DP.Domain_Spec;
      Is_Boot   : out Boolean)
   is
      All_Non_TCB : DP.Role_Set := [others => False];
      All_Standard : DP.Role_Set := [others => False];
   begin
      for R in DP.Service_Role_Index range 1 .. DP.Max_Built_In_Role loop
         declare
            T : constant SR.Role_Tier := SR.Catalog_Tier_Of (Unsigned_32 (R));
         begin
            if T /= SR.TCB_Hardware then
               All_Non_TCB (R) := True;
            end if;
            if T = SR.Standard_Role then
               All_Standard (R) := True;
            end if;
         end;
      end loop;

      Is_Boot := (Zone = Zone_System);
      Spec := (others => <>);
      Spec.Envelope.Service_Rights := LAtt.Read_Right + LAtt.Write_Right;
      Spec.Envelope.Kinds :=
        [SL.Service | SL.Observation | SL.Offerable_Self | SL.Render
         | SL.Outbound_Network | SL.Display_Timing => True,
         others => False];

      case Zone is
         when Zone_System =>
            Principal := DP.System_Principal;
            Spec.Envelope.Kinds := [others => True];
            Spec.Envelope.Allowed_Roles := [others => True];
            Spec.Unlock_Claims :=
              (Require_Auth => False, Min_Auth => DP.Unauthenticated,
               Require_Local_Presence => False, Require_Recent_Confirm => False);
         when Zone_Personal_Home =>
            --  system.ccl trust.zone.10-home: Machine_Owner + Password + roles="*"
            Principal := DP.Machine_Owner;
            Spec.Envelope.Kinds (SL.Startup_Only_Control) := True;
            Spec.Envelope.Allowed_Roles := All_Non_TCB;
            Spec.Unlock_Claims :=
              (Require_Auth => True, Min_Auth => DP.Password_Or_PIN,
               Require_Local_Presence => False, Require_Recent_Confirm => False);
         when Zone_Admin =>
            Principal := DP.Admin_User;
            Spec.Envelope.Kinds (SL.Startup_Only_Control) := True;
            Spec.Envelope.Allowed_Roles := All_Non_TCB;
            Spec.Unlock_Claims :=
              (Require_Auth => True, Min_Auth => DP.Password_Or_PIN,
               Require_Local_Presence => False, Require_Recent_Confirm => True);
         when Zone_User | Zone_Work =>
            Principal := DP.Standard_User;
            Spec.Envelope.Allowed_Roles := All_Standard;
            Spec.Unlock_Claims :=
              (Require_Auth => True, Min_Auth => DP.Password_Or_PIN,
               Require_Local_Presence => False, Require_Recent_Confirm => False);
         when Zone_Agent =>
            Principal := DP.Autonomous_Agent;
            Spec.Envelope.Allowed_Roles :=
              [DP.Role_Filesystem | DP.Role_Netstack | DP.Role_TLS | DP.Role_Config
               | DP.Role_Secrets | DP.Role_Logstore | DP.Role_Clock | DP.Role_LLM
               | DP.Role_Models | DP.Role_Log_Observer | DP.Role_Process_Observer => True,
               others => False];
         when Zone_Guest =>
            Principal := DP.Ephemeral_Guest;
            Spec.Shielded := True;
            Spec.Envelope.Allowed_Roles :=
              [DP.Role_Desktop | DP.Role_Filesystem | DP.Role_Netstack | DP.Role_TLS
               | DP.Role_Mixer | DP.Role_Config | DP.Role_Logstore | DP.Role_Clock
               | DP.Role_File_Picker | DP.Role_Launcher => True,
               others => False];
      end case;
   end Build_Zone;

   function File_Contains_Text
     (File_Path : String;
      Needle    : String) return Boolean
   is
      File  : Ada.Text_IO.File_Type;
      Found : Boolean := False;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, File_Path);
      while not Ada.Text_IO.End_Of_File (File) loop
         declare
            Line : constant String := Ada.Text_IO.Get_Line (File);
         begin
            for I in Line'First .. Line'Last - Needle'Length + 1 loop
               if Line (I .. I + Needle'Length - 1) = Needle then
                  Found := True;
                  exit;
               end if;
            end loop;
            exit when Found;
         end;
      end loop;
      Ada.Text_IO.Close (File);
      return Found;
   exception
      when others =>
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
         return False;
   end File_Contains_Text;

   --  Check whether a real manifest.ccl file declares (service "<Role_Name>" ...).
   function Manifest_Declares_Service
     (Manifest_Path : String;
      Role_Name     : String) return Boolean
   is
      File   : Ada.Text_IO.File_Type;
      Needle : constant String := "(service """ & Role_Name & """";
      Found  : Boolean := False;
   begin
      Ada.Text_IO.Open (File, Ada.Text_IO.In_File, Manifest_Path);
      while not Ada.Text_IO.End_Of_File (File) loop
         declare
            Line : constant String := Ada.Text_IO.Get_Line (File);
         begin
            --  Skip pure comment lines.
            declare
               First_Non_Space : Natural := Line'First;
            begin
               while First_Non_Space <= Line'Last
                 and then (Line (First_Non_Space) = ' ' or else Line (First_Non_Space) = ASCII.HT)
               loop
                  First_Non_Space := First_Non_Space + 1;
               end loop;
               if First_Non_Space <= Line'Last and then Line (First_Non_Space) /= '#' then
                  for I in First_Non_Space .. Line'Last - Needle'Length + 1 loop
                     if Line (I .. I + Needle'Length - 1) = Needle then
                        Found := True;
                        exit;
                     end if;
                  end loop;
               end if;
            end;
            exit when Found;
         end;
      end loop;
      Ada.Text_IO.Close (File);
      return Found;
   exception
      when others =>
         if Ada.Text_IO.Is_Open (File) then
            Ada.Text_IO.Close (File);
         end if;
         return False;
   end Manifest_Declares_Service;

   --  Simulate procmgr's exact admission + badge minting for (Manifest, Zone, Role_Name).
   procedure Simulate_Procmgr_Mint
     (Manifest_Path : String;
      Zone          : Zone_Preset;
      Role_Name     : String;
      Admitted      : out Boolean;
      Minted_Badge  : out Authority_Badge;
      Provider      : out Role_ID)
   is
      Cat_Found : Boolean;
      Cat_ID    : Unsigned_32;
      Cat_Tier  : SR.Role_Tier;
      Principal : DP.Principal_Kind;
      Spec      : DP.Domain_Spec;
      Is_Boot   : Boolean;
      Req_Kind  : SL.Request_Kind;
      Role_Val  : Role_ID;
      Rights    : constant LAtt.Rights_Mask := LAtt.Read_Right + LAtt.Write_Right;
   begin
      Admitted := False;
      Minted_Badge := No_Badge;
      Provider := No_Role;

      if not Manifest_Declares_Service (Manifest_Path, Role_Name) then
         return;
      end if;

      SR.Lookup_Service (Role_Name, Cat_Found, Cat_ID, Cat_Tier);
      if not Cat_Found or else Cat_ID > Unsigned_32 (DP.Service_Role_Index'Last) then
         return;
      end if;

      Role_Val := Role_ID (Cat_ID);
      Build_Zone (Zone, Principal, Spec, Is_Boot);

      Req_Kind :=
        (if AP.Is_System_Only (Role_Val) then SL.Startup_Only_Control
         else SL.Service);

      if not DP.Session_Role_Admitted
               (Target_Kind  => Principal,
                Target_Spec  => Spec,
                Auth_Floor   => DP.Password_Admin_Policy,
                Kind         => Req_Kind,
                Role         => DP.Service_Role_Index (Cat_ID),
                Tier         => To_DP_Tier (Cat_Tier),
                Asked_Rights => Rights,
                Is_Boot_Plan => Is_Boot)
      then
         return;
      end if;

      if AP.Has_Policy (Role_Val) then
         if AP.Is_System_Only (Role_Val) and then Zone /= Zone_System then
            return;
         end if;
         Admitted := True;
         Minted_Badge := AP.Badge_Of (Role_Val);
         Provider := AP.Provider_Of (Role_Val);
      else
         Admitted := True;
         Minted_Badge := No_Badge;
         Provider := Role_Val;
      end if;
   end Simulate_Procmgr_Mint;

   procedure Run_All
     (Repo_Root : String;
      Report    : out Audit_Report)
   is
      procedure Check (Cond : Boolean; Label : String) is
      begin
         Report.Checks_Run := Report.Checks_Run + 1;
         if not Cond then
            Report.Checks_Failed := Report.Checks_Failed + 1;
            Ada.Text_IO.Put_Line ("FOUNDATION AUDIT FAIL: " & Label);
         end if;
      end Check;

      function Path (Rel : String) return String is
        (Repo_Root & "/" & Rel);

      procedure Verify_Catalog_Sync
        (Name : String;
         Role : Role_ID)
      is
         Found : Boolean;
         ID    : Unsigned_32;
         Tier  : SR.Role_Tier;
      begin
         SR.Lookup_Service (Name, Found, ID, Tier);
         Check (Found and then Role_ID (ID) = Role,
                "catalog role '" & Name & "' resolves to expected Role_ID");
         if Found and then AP.Has_Policy (Role) then
            Check (To_Policy_Tier (Tier) = AP.Policy_For (Role).Tier,
                   "catalog tier for '" & Name & "' matches Authority_Policy.Tier");
         end if;
      end Verify_Catalog_Sync;

      generic
         type Op_Kind is (<>);
         type Table_Type is array (Op_Kind) of Operation_Contract;
         Table : Table_Type;
         with procedure Lookup
           (Label : Operation_Label;
            Found : out Boolean;
            Op    : out Op_Kind);
         Contract_Name : String;
      procedure Verify_Contract_Table;

      procedure Verify_Contract_Table is
         Found    : Boolean;
         Resolved : Op_Kind;
      begin
         for Op in Op_Kind loop
            Check (Contract_Valid (Table (Op)),
                   Contract_Name & " Contract_Valid (" & Op_Kind'Image (Op) & ")");
            Lookup (Table (Op).Label, Found, Resolved);
            Check (Found and then Resolved = Op,
                   Contract_Name & " Lookup_Op unique (" & Op_Kind'Image (Op) & ")");
         end loop;
         Lookup (No_Operation, Found, Resolved);
         Check (not Found, Contract_Name & " Lookup_Op rejects No_Operation");
      end Verify_Contract_Table;

      procedure Check_ACPI_Contract is new Verify_Contract_Table
        (C_ACPI.Op_Kind, C_ACPI.Contract_Table, C_ACPI.Contract, C_ACPI.Lookup_Op, "Contracts.ACPI");
      procedure Check_Config_Contract is new Verify_Contract_Table
        (C_Config.Op_Kind, C_Config.Contract_Table, C_Config.Contract, C_Config.Lookup_Op, "Contracts.Config");
      procedure Check_Desktop_Contract is new Verify_Contract_Table
        (C_Desktop.Op_Kind, C_Desktop.Contract_Table, C_Desktop.Contract, C_Desktop.Lookup_Op, "Contracts.Desktop");
      procedure Check_Display_Contract is new Verify_Contract_Table
        (C_Display.Op_Kind, C_Display.Contract_Table, C_Display.Contract, C_Display.Lookup_Op, "Contracts.Display");
      procedure Check_File_Picker_Contract is new Verify_Contract_Table
        (C_File_Picker.Op_Kind, C_File_Picker.Contract_Table, C_File_Picker.Contract,
         C_File_Picker.Lookup_Op, "Contracts.File_Picker");
      procedure Check_Filesystem_Contract is new Verify_Contract_Table
        (C_Filesystem.Op_Kind, C_Filesystem.Contract_Table, C_Filesystem.Contract, C_Filesystem.Lookup_Op, "Contracts.Filesystem");
      procedure Check_HWKey_Contract is new Verify_Contract_Table
        (C_HWKey.Op_Kind, C_HWKey.Contract_Table, C_HWKey.Contract, C_HWKey.Lookup_Op, "Contracts.HWKey");
      procedure Check_Installer_Contract is new Verify_Contract_Table
        (C_Installer.Op_Kind, C_Installer.Contract_Table, C_Installer.Contract, C_Installer.Lookup_Op, "Contracts.Installer");
      procedure Check_Mixer_Contract is new Verify_Contract_Table
        (C_Mixer.Op_Kind, C_Mixer.Contract_Table, C_Mixer.Contract, C_Mixer.Lookup_Op, "Contracts.Mixer");
      procedure Check_Netmgr_Contract is new Verify_Contract_Table
        (C_Netmgr.Op_Kind, C_Netmgr.Contract_Table, C_Netmgr.Contract, C_Netmgr.Lookup_Op, "Contracts.Netmgr");
      procedure Check_Power_Contract is new Verify_Contract_Table
        (C_Power.Op_Kind, C_Power.Contract_Table, C_Power.Contract, C_Power.Lookup_Op, "Contracts.Power");
      procedure Check_Secrets_Contract is new Verify_Contract_Table
        (CS.Op_Kind, CS.Contract_Table, CS.Contract, CS.Lookup_Op, "Contracts.Secrets");
      procedure Check_TLS_Contract is new Verify_Contract_Table
        (C_TLS.Op_Kind, C_TLS.Contract_Table, C_TLS.Contract, C_TLS.Lookup_Op, "Contracts.TLS");
      procedure Check_Volume_Backend_Contract is new Verify_Contract_Table
        (C_Vol_Back.Op_Kind, C_Vol_Back.Contract_Table, C_Vol_Back.Contract,
         C_Vol_Back.Lookup_Op, "Contracts.Volume_Backend");

      Admitted : Boolean;
      Badge    : Authority_Badge;
      Provider : Role_ID;
   begin
      Report := (Checks_Run => 0, Checks_Failed => 0);

      -----------------------------------------------------------------------
      --  1. Catalog <-> Authority_Policy <-> Protocol Constants Consistency
      -----------------------------------------------------------------------
      --  Verify every single entry (1 .. 30) in Authority_Policy.Policies.
      Verify_Catalog_Sync ("usb-audio", AP.Role_USB_Audio);
      Verify_Catalog_Sync ("models", AP.Role_Models);
      Verify_Catalog_Sync ("camera", AP.Role_Camera_Client);
      Verify_Catalog_Sync ("camera-observer", AP.Role_Camera_Observer);
      Verify_Catalog_Sync ("bluetooth-admin", AP.Role_Bluetooth_Admin);
      Verify_Catalog_Sync ("bluetooth-observer", AP.Role_Bluetooth_Observer);
      Verify_Catalog_Sync ("mixer-bt-sink", AP.Role_Mixer_BT_Sink);
      Verify_Catalog_Sync ("devmgr-usb-bt", AP.Role_Devmgr_USB_BT);
      Verify_Catalog_Sync ("devmgr-usb-video", AP.Role_Devmgr_USB_Video);
      Verify_Catalog_Sync ("hwkey-vault", AP.Role_HWKey_Vault);
      Verify_Catalog_Sync ("mixer", AP.Role_Mixer_Playback);
      Verify_Catalog_Sync ("mixer-control", AP.Role_Mixer_Control);
      Verify_Catalog_Sync ("clock-control", AP.Role_Clock_Control);
      Verify_Catalog_Sync ("acpi", AP.Role_ACPI_Observer);
      Verify_Catalog_Sync ("disk-install", AP.Role_Disk_Install);
      Verify_Catalog_Sync ("display-capture", AP.Role_Display_Capture);
      Verify_Catalog_Sync ("acpi-power", AP.Role_ACPI_Power);
      Verify_Catalog_Sync ("power-desktop", AP.Role_Power_Desktop);
      Verify_Catalog_Sync ("power-console", AP.Role_Power_Console);
      Verify_Catalog_Sync ("power-sources", AP.Role_Power_Sources);
      Verify_Catalog_Sync ("power-profile", AP.Role_Power_Profile);
      Verify_Catalog_Sync ("audio-capture", AP.Role_Audio_Capture);
      Verify_Catalog_Sync ("secrets-builder", AP.Role_Secrets_Builder);
      Verify_Catalog_Sync ("secrets-admin", AP.Role_Secrets_Admin);
      Verify_Catalog_Sync ("tls-login-helper", AP.Role_TLS_Login_Helper);
      Verify_Catalog_Sync ("secrets-login-helper", AP.Role_Secrets_Login_Help);
      Verify_Catalog_Sync ("tpm-vault", AP.Role_TPM_Vault);
      Verify_Catalog_Sync ("acpi-devices", AP.Role_ACPI_Devices);
      Verify_Catalog_Sync ("secrets-policy", AP.Role_Secrets_Policy);
      Verify_Catalog_Sync ("tls-policy", AP.Role_TLS_Policy);
      Verify_Catalog_Sync ("devmgr-guest-tools", AP.Role_Devmgr_Guest_Tools);

      for I in AP.Policy_Index loop
         declare
            P : constant AP.Role_Policy := AP.Policies (I);
         begin
            Check (To_Policy_Tier (SR.Catalog_Tier_Of (Unsigned_32 (P.Role))) = P.Tier,
                   "Policies(" & AP.Policy_Index'Image (I) & ") tier matches Catalog_Tier_Of");
         end;
      end loop;

      Check (File_Contains_Text
               (Path ("userspace/ccl/src/ccl-ipc-audio_contract.ads"),
                "USB_AUDIO_ROLE_BADGE : constant Unsigned_64 := 16#5553_4241_5544_0001#;"),
             "Authority_Policy Badge_USB_Audio matches CCL.IPC.Audio_Contract");
      Check (File_Contains_Text
               (Path ("userspace/ccl/src/ccl-ipc-models_contract.ads"),
                "MODELS_ROLE_BADGE    : constant Unsigned_64 := 16#4D4F_4445_4C53_0001#;"),
             "Authority_Policy Badge_Models matches CCL.IPC.Models_Contract");
      Check (Raw_Badge (AP.Badge_BT_Admin) = BP.BT_Admin_Tag
             and then Raw_Badge (AP.Badge_BT_Observer) = BP.BT_Observer_Tag
             and then Raw_Badge (AP.Badge_BT_Sink) = BP.BT_Sink_Authority_Tag,
             "Bluetooth_Protocol badges match Authority_Policy");
      Check (Raw_Badge (AP.Badge_Camera_Client) = CP.Camera_Client_Tag
             and then Raw_Badge (AP.Badge_Camera_Observer) = CP.Camera_Observer_Tag,
             "Camera_Protocol badges match Authority_Policy");
      Check (Raw_Badge (AP.Badge_Devmgr_USB_BT) = CuBit.USB_BT_Protocol.Devmgr_BT_Caller_Tag
             and then Raw_Badge (AP.Badge_Devmgr_USB_Video) = CuBit.USB_Video_Protocol.Devmgr_Video_Caller_Tag
             and then Raw_Badge (AP.Badge_HWKey_Vault) = HWKey_Protocol.HWKey_Vault_Tag,
             "Devmgr/HWKey TCB badges match Authority_Policy");
      Check (Raw_Badge (AP.Badge_Mixer_Playback) = AC.Playback_Authority_Tag
             and then Raw_Badge (AP.Badge_Mixer_Control) = AC.Authority_Tag
             and then Raw_Badge (AP.Badge_Audio_Capture) = AC.Capture_Authority_Tag,
             "Audio_Control badges match Authority_Policy");
      Check (File_Contains_Text
               (Path ("userspace/runtime/gnat/cubit-clock_control.ads"),
                "Authority_Tag : constant Unsigned_64 := 16#8000_0000_0000_0002#;"),
             "Clock_Control badge matches Authority_Policy");
      Check (Raw_Badge (AP.Badge_ACPI_Observer) = Unsigned_64 (ACP.Observer_Tag)
             and then Raw_Badge (AP.Badge_ACPI_Power) = PE.Authority_Tag
             and then Raw_Badge (AP.Badge_ACPI_Devices) = AD.Authority_Tag,
             "ACPI badges match Authority_Policy");
      Check (Raw_Badge (AP.Badge_Disk_Install) = DI.Authority_Tag
             and then Raw_Badge (AP.Badge_Display_Capture) = DC.Authority_Tag,
             "Disk_Install & Display_Capture badges match Authority_Policy");
      Check (Raw_Badge (AP.Badge_Power_Desktop) = PR.Desktop_Tag
             and then Raw_Badge (AP.Badge_Power_Console) = PR.Console_Tag
             and then Raw_Badge (AP.Badge_Power_Sources) = PS.Observer_Tag
             and then Raw_Badge (AP.Badge_Power_Profile) = CPU.Profile_Tag,
             "Power badges match Authority_Policy");
      Check (Raw_Badge (AP.Badge_Secrets_Builder) = SP.Builder_Authority_Tag
             and then Raw_Badge (AP.Badge_Secrets_Admin) = SP.Secrets_Admin_Tag
             and then Raw_Badge (AP.Badge_Secrets_Policy) = SP.Policy_Tag
             and then Raw_Badge (AP.Badge_Secrets_Login_Help) = LHP.Secrets_Login_Helper_Tag
             and then Raw_Badge (AP.Badge_TLS_Login_Helper) = LHP.TLS_Login_Helper_Tag
             and then Raw_Badge (AP.Badge_TLS_Login_Helper) = TP.Login_Helper_Tag
             and then Raw_Badge (AP.Badge_TLS_Policy) = TP.Policy_Tag,
             "Secrets & TLS badges match Authority_Policy");
      Check (File_Contains_Text
               (Path ("userspace/runtime/gnat/cubit-tpm_protocol.ads"),
                "TPM_Vault_Tag : constant Unsigned_64 := 16#5450_4D56#;"),
             "TPM_Protocol Vault badge matches Authority_Policy");

      -----------------------------------------------------------------------
      --  2. Shared Operation_Contract Invariants (All 12 Contracts + BT/Cam)
      -----------------------------------------------------------------------
      Check_ACPI_Contract;
      Check_Config_Contract;
      Check_Desktop_Contract;
      Check_Display_Contract;
      Check_File_Picker_Contract;
      Check_Filesystem_Contract;
      Check_HWKey_Contract;
      Check_Installer_Contract;
      Check_Mixer_Contract;
      Check_Netmgr_Contract;
      Check_Power_Contract;
      Check_Secrets_Contract;
      Check_TLS_Contract;
      Check_Volume_Backend_Contract;
      Verify_Catalog_Sync ("extfs", AP.Provider_Extfs);
      Verify_Catalog_Sync ("fat32", AP.Provider_Fat32);
      Verify_Catalog_Sync ("bcachefs-backend", AP.Provider_Bcachefs);

      Check (C_Power.Contract (C_Power.Op_Shutdown_Request).Required_Auth = Auth_Admin
             and then C_Power.Contract (C_Power.Op_CPU_Set_Profile).Required_Auth = Auth_Client
             and then C_Power.Contract (C_Power.Op_CPU_Reload_Policy).Required_Auth = Auth_Client
             and then C_Power.Badge_Matches_Level (CPU.Profile_Tag, Auth_Client)
             and then C_Power.Badge_Matches_Level (PR.Desktop_Tag, Auth_Client)
             and then C_Power.Badge_Matches_Level (PR.Console_Tag, Auth_Client)
             and then not C_Power.Badge_Matches_Level (CPU.Profile_Tag, Auth_Admin)
             and then not C_Power.Badge_Matches_Level (CPU.Profile_Tag, Auth_System_TCB)
             and then C_Power.Badge_Matches_Level (PR.Desktop_Tag, Auth_Admin)
             and then C_Power.Badge_Matches_Level (PR.Console_Tag, Auth_Admin)
             and then C_Power.Badge_Matches_Level (PR.Desktop_Tag, Auth_System_TCB)
             and then not C_Power.Badge_Matches_Level (PR.Console_Tag, Auth_System_TCB),
             "Power contract separates Auth_Client (power-profile + desktop/console), Auth_Admin, and Auth_System_TCB");
      --  Specifically verify the Wi-Fi/Bluetooth/Secrets loan-access contract
      --  that caught the historical Writable => False bug:
      Check (CS.Contract (CS.Op_Store).Loan = Read_Write
             and then CS.Contract (CS.Op_Store).Wipe_Loan
             and then CS.Contract (CS.Op_Use).Loan = Read_Write
             and then CS.Contract (CS.Op_Use).Wipe_Loan
             and then CS.Contract (CS.Op_Status).Loan = Read_Write
             and then CS.Contract (CS.Op_Status).Wipe_Loan
             and then CS.Contract (CS.Op_Forget).Loan = Read_Write
             and then CS.Contract (CS.Op_Forget).Wipe_Loan,
             "Secrets Store/Use/Status/Forget require Read_Write + Wipe_Loan");
      Check (CS.Contract (CS.Op_Set_Process_Identity).Loan = Read_Only
             and then CS.Contract (CS.Op_Enroll_Scoped_Signer).Loan = Read_Only
             and then CS.Contract (CS.Op_Set_Egress_Targets).Loan = Read_Only,
             "Secrets metadata/policy inputs use Read_Only without Wipe_Loan");

      for Op in BP.Op_Kind loop
         Check (Contract_Valid (BP.Contract (Op)),
                "Bluetooth contract valid for op " & BP.Op_Kind'Image (Op));
      end loop;
      Check (BP.Contract (BP.Kind_Get_Device).Loan = Read_Write,
             "Bluetooth Op_Get_Device contract specifies Read_Write loan");

      for Op in CP.Op_Kind loop
         Check (Contract_Valid (CP.Contract (Op)),
                "Camera contract valid for op " & CP.Op_Kind'Image (Op));
      end loop;
      Check (CP.Contract (CP.Kind_Start).Loan = Read_Write,
             "Camera Op_Camera_Start contract specifies Read_Write loan");

      -----------------------------------------------------------------------
      --  3. Real Manifest -> Real Trust Domain -> Real Procmgr -> Server Matrix
      -----------------------------------------------------------------------
      --  (A) settings.app in Personal (10-home) zone: MUST get BT_Admin_Tag!
      Simulate_Procmgr_Mint
        (Path ("userspace/apps/settings/manifest.ccl"),
         Zone_Personal_Home, "bluetooth-admin", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_BT_Admin and then Provider = AP.Provider_Bluetooth,
             "settings.app in Personal zone admitted bluetooth-admin -> Badge_BT_Admin");
      Check (BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Status)
             and then BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Set_Powered)
             and then BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Start_Scan)
             and then BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Pair)
             and then BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Connect),
             "settings.app BT_Admin badge authorized for all bluetooth.svc admin ops");

      --  (B) settings.app in Standard User or Guest zone: MUST be DENIED bluetooth-admin!
      Simulate_Procmgr_Mint
        (Path ("userspace/apps/settings/manifest.ccl"),
         Zone_User, "bluetooth-admin", Admitted, Badge, Provider);
      Check (not Admitted,
             "settings.app in Standard User zone DENIED bluetooth-admin");
      Simulate_Procmgr_Mint
        (Path ("userspace/apps/settings/manifest.ccl"),
         Zone_Guest, "bluetooth-admin", Admitted, Badge, Provider);
      Check (not Admitted,
             "settings.app in Ephemeral Guest zone DENIED bluetooth-admin");

      --  (C) ccl-workbench in Personal / User / Work zones: gets bluetooth-observer ONLY!
      for Z in Zone_Preset range Zone_Personal_Home .. Zone_Work loop
         Simulate_Procmgr_Mint
           (Path ("userspace/ccl/apps/ccl-workbench/manifest.ccl"),
            Z, "bluetooth-observer", Admitted, Badge, Provider);
         Check (Admitted and then Badge = AP.Badge_BT_Observer and then Provider = AP.Provider_Bluetooth,
                "ccl-workbench in " & Zone_Preset'Image (Z) & " admitted bluetooth-observer");
         Check (BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Status)
                and then BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Get_Device)
                and then BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Get_Telemetry)
                and then BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Get_Mfg_Data)
                and then not BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Set_Powered)
                and then not BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Start_Scan)
                and then not BP.Authorized_For_Op (Raw_Badge (Badge), BP.Kind_Pair),
                "ccl-workbench BT_Observer badge allowed read-only ops, denied admin ops");
      end loop;
      Check (not Manifest_Declares_Service
               (Path ("userspace/ccl/apps/ccl-workbench/manifest.ccl"), "bluetooth-admin"),
             "ccl-workbench manifest never requests bluetooth-admin");

      --  (D) ccl-console in System & Personal zones: gets bluetooth-admin.
      Simulate_Procmgr_Mint
        (Path ("userspace/ccl/apps/ccl-console/manifest.ccl"),
         Zone_Personal_Home, "bluetooth-admin", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_BT_Admin,
             "ccl-console in Personal zone admitted bluetooth-admin");

      --  (E) desktop.svc in System zone: camera-observer (NO video capture!) + bluetooth-admin.
      Simulate_Procmgr_Mint
        (Path ("userspace/services/desktop/manifest.ccl"),
         Zone_System, "camera-observer", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_Camera_Observer and then Provider = AP.Provider_Camera,
             "desktop.svc in System zone admitted camera-observer");
      Check (CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_Privacy_Status)
             and then CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_List)
             and then not CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_Start)
             and then not CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_Stop),
             "desktop.svc Camera_Observer badge allowed privacy status, denied capture Start/Stop");
      Check (not Manifest_Declares_Service
               (Path ("userspace/services/desktop/manifest.ccl"), "camera"),
             "desktop.svc manifest never requests full camera capture role");

      Simulate_Procmgr_Mint
        (Path ("userspace/services/desktop/manifest.ccl"),
         Zone_System, "bluetooth-admin", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_BT_Admin,
             "desktop.svc in System zone admitted bluetooth-admin");

      --  (F) camera.app in Personal & User zones: camera client role.
      Simulate_Procmgr_Mint
        (Path ("userspace/apps/camera/manifest.ccl"),
         Zone_Personal_Home, "camera", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_Camera_Client and then Provider = AP.Provider_Camera,
             "camera.app in Personal zone admitted camera -> Badge_Camera_Client");
      Check (CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_Start)
             and then CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_Stop)
             and then CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_Heartbeat)
             and then CP.Authorized_For_Op (Raw_Badge (Badge), CP.Kind_Privacy_Status),
             "camera.app Camera_Client badge authorized for capture + status");

      --  (G) System-only TCB links: admitted in System, DENIED in every non-System zone.
      Simulate_Procmgr_Mint
        (Path ("userspace/services/bluetooth/manifest.ccl"),
         Zone_System, "devmgr-usb-bt", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_Devmgr_USB_BT and then Provider = AP.Provider_Devmgr,
             "bluetooth.svc in System admitted devmgr-usb-bt");
      Simulate_Procmgr_Mint
        (Path ("userspace/services/bluetooth/manifest.ccl"),
         Zone_Personal_Home, "devmgr-usb-bt", Admitted, Badge, Provider);
      Check (not Admitted, "devmgr-usb-bt DENIED outside System zone");

      Simulate_Procmgr_Mint
        (Path ("userspace/services/bluetooth/manifest.ccl"),
         Zone_System, "mixer-bt-sink", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_BT_Sink and then Provider = AP.Provider_Mixer,
             "bluetooth.svc in System admitted mixer-bt-sink");
      Simulate_Procmgr_Mint
        (Path ("userspace/services/bluetooth/manifest.ccl"),
         Zone_Personal_Home, "mixer-bt-sink", Admitted, Badge, Provider);
      Check (not Admitted, "mixer-bt-sink DENIED outside System zone");

      Simulate_Procmgr_Mint
        (Path ("userspace/services/camera/manifest.ccl"),
         Zone_System, "devmgr-usb-video", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_Devmgr_USB_Video and then Provider = AP.Provider_Devmgr,
             "camera.svc in System admitted devmgr-usb-video");
      Simulate_Procmgr_Mint
        (Path ("userspace/services/camera/manifest.ccl"),
         Zone_Admin, "devmgr-usb-video", Admitted, Badge, Provider);
      Check (not Admitted, "devmgr-usb-video DENIED outside System zone");

      Simulate_Procmgr_Mint
        (Path ("userspace/services/secrets/manifest.ccl"),
         Zone_System, "hwkey-vault", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_HWKey_Vault and then Provider = AP.Provider_HWKey,
             "secrets.svc in System admitted hwkey-vault");
      Simulate_Procmgr_Mint
        (Path ("userspace/services/secrets/manifest.ccl"),
         Zone_Admin, "hwkey-vault", Admitted, Badge, Provider);
      Check (not Admitted, "hwkey-vault DENIED outside System zone");

      Simulate_Procmgr_Mint
        (Path ("userspace/services/guest-tools/manifest.ccl"),
         Zone_System, "devmgr-guest-tools", Admitted, Badge, Provider);
      Check (Admitted and then Badge = AP.Badge_Devmgr_Guest_Tools
             and then Provider = AP.Provider_Devmgr,
             "guest-tools.svc in System admitted devmgr-guest-tools");
      Simulate_Procmgr_Mint
        (Path ("userspace/services/guest-tools/manifest.ccl"),
         Zone_Admin, "devmgr-guest-tools", Admitted, Badge, Provider);
      Check (not Admitted, "devmgr-guest-tools DENIED outside System zone");

   end Run_All;

end CuBit.Foundation.Audit;
