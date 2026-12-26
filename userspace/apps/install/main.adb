------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  install.app (BOOT-001.7): Interactive CuBitOS Desktop Installer Wizard.
--
--  @description
--  Themed 3D-beveled CuBit.UI wizard inspired by clean declarative installers:
--    1. Region, Language, Keyboard Layout & Timezone (extensible catalogs)
--    2. Target Disk & Partition Layout (live installer.svc Disk_Info + visual
--       GPT/ESP/Storehouse partition map)
--    3. Bootloader (cubit-boot) & Personal Local Secure Boot CA Policy
--    4. Review & Destructive Erase Confirmation
--    5. Live Installation Progress (installer.svc Install + Install_Status)
--    6. Completion & Optional Secure Boot Enrollment Walkthrough
--
--  All disk I/O is mediated strictly through installer.svc over
--  CuBit.Installer_Protocol; install.app holds zero raw block or FS scopes.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.CVIF.Codec;
with CuBit.Device_Identities;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Hardware_Random;
with CuBit.Installer.Client;
with CuBit.Installer_Protocol;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.Secrets.Client;
with CuBit.Secure_Zero;
with CuBit.Secrets_Protocol;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Icons;
with CuBit.UI.Input;
with CuBit.UI.Keycaps;
with CuBit.UI.Line_Edits;
with CuBit.UI.State;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;
with Install_Wizard_Model;
with Startup;

procedure Main is
   use ASCII;
   package IP    renames CuBit.Installer_Protocol;
   package IC    renames CuBit.Installer.Client;
   package SP    renames CuBit.Secrets_Protocol;
   package Sec   renames CuBit.Secrets.Client;
   package FCS   renames CuBit.Foundation.Contracts.Secrets;
   package F     renames CuBit.Foundation;
   package DId   renames CuBit.Device_Identities;
   package M     renames Install_Wizard_Model;
   package Keys  renames CuBit.Keys;
   package Pass_Edits is new CuBit.UI.Line_Edits (MAX_TEXT_LENGTH => 128);
   package Codec renames CuBit.CVIF.Codec;
   package Icons renames CuBit.UI.Icons;
   use type IP.Install_State, IP.Install_Step, IP.Install_Outcome, IP.Start_Result,
            IP.Identity_Proof, IP.Machine_Profile, IC.Outcome_Kind;
   use type M.Wizard_Step, M.Install_Mode, M.Boot_Splash_Mode, M.Secure_Boot_Policy;
   use type Codec.Decode_Status;

   INITIAL_WIDTH    : constant Positive := 920;
   INITIAL_HEIGHT   : constant Positive := 560;
   MIN_WIDTH        : constant Positive := 780;
   MIN_HEIGHT       : constant Positive := 520;
   POLL_INTERVAL_MS : constant Unsigned_64 := 250;
   CALL_DEADLINE_MS : constant Unsigned_64 := 30_000;
   SOURCE_PAYLOAD   : constant String := "@cd:0/install";

   --  CuBit brand accent colors for partition bar & step badges (blends cleanly
   --  with the system theme while echoing the cubit-boot teal/lavender palette).
   COLOR_ESP_TOP    : constant CuBit.UI.Color := 16#2D8A9E#;
   COLOR_ESP_BOT    : constant CuBit.UI.Color := 16#1F6A7B#;
   COLOR_ROOT_TOP   : constant CuBit.UI.Color := 16#6B5E99#;
   COLOR_ROOT_BOT   : constant CuBit.UI.Color := 16#51457A#;
   COLOR_DONE_BG    : constant CuBit.UI.Color := 16#2E7D64#;
   COLOR_WHITE      : constant CuBit.UI.Color := 16#FFFFFF#;

   --  Control IDs
   CTRL_BACK         : constant CuBit.UI.Controls.Control_ID := 1;
   CTRL_NEXT         : constant CuBit.UI.Controls.Control_ID := 2;
   CTRL_RESCAN       : constant CuBit.UI.Controls.Control_ID := 3;
   CTRL_CONFIRM      : constant CuBit.UI.Controls.Control_ID := 4;
   CTRL_MODE_FRESH   : constant CuBit.UI.Controls.Control_ID := 10;
   CTRL_MODE_UPDATE  : constant CuBit.UI.Controls.Control_ID := 11;
   CTRL_ESP_260      : constant CuBit.UI.Controls.Control_ID := 12;
   CTRL_ESP_512      : constant CuBit.UI.Controls.Control_ID := 13;
   CTRL_ESP_1024     : constant CuBit.UI.Controls.Control_ID := 14;
   CTRL_SPLASH_BGRT  : constant CuBit.UI.Controls.Control_ID := 15;
   CTRL_SPLASH_MENU  : constant CuBit.UI.Controls.Control_ID := 16;
   CTRL_SB_LOCAL_CA  : constant CuBit.UI.Controls.Control_ID := 17;
   CTRL_SB_STANDARD  : constant CuBit.UI.Controls.Control_ID := 18;
   CTRL_SB_FW_UI     : constant CuBit.UI.Controls.Control_ID := 19;
   CTRL_LANG_BASE    : constant CuBit.UI.Controls.Control_ID := 40;
   CTRL_KBD_BASE     : constant CuBit.UI.Controls.Control_ID := 60;
   CTRL_TZ_BASE      : constant CuBit.UI.Controls.Control_ID := 80;
   CTRL_DISK_BASE    : constant CuBit.UI.Controls.Control_ID := 100;
   CTRL_PROFILE_BASE : constant CuBit.UI.Controls.Control_ID := 120;
   CTRL_SEC_PASS1    : constant CuBit.UI.Controls.Control_ID := 130;
   CTRL_SEC_PASS2    : constant CuBit.UI.Controls.Control_ID := 131;
   CTRL_SEC_REGEN    : constant CuBit.UI.Controls.Control_ID := 132;
   CTRL_SEC_SAVED    : constant CuBit.UI.Controls.Control_ID := 133;
   CTRL_SEC_SKIP     : constant CuBit.UI.Controls.Control_ID := 134;

   Win      : CuBit.UI.App.Window;
   UI       : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;

   --  Cached CuBit Isometric status icons decoded once from CuBit.UI.Symbols.
   Icon_Done        : Icons.Icon_Object (24);
   Icon_Active      : Icons.Icon_Object (24);
   Icon_Pending     : Icons.Icon_Object (24);
   Icon_Failed      : Icons.Icon_Object (24);
   Icon_Result_Done : Icons.Icon_Object (24);
   Icon_Result_Fail : Icons.Icon_Object (24);
   Icons_Loaded     : Boolean := False;

   procedure Load_Status_Icons is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_One (Slot : in out Icons.Icon_Object; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         Icons.Load_From_Pack_Name (Slot, CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
         if not (Found and then St = Codec.OK) then
            Icons.Clear (Slot);
         end if;
      end Load_One;
   begin
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      if Status = Codec.OK then
         Load_One (Icon_Done, "ready");
         Load_One (Icon_Active, "arrow-fwd");
         Load_One (Icon_Pending, "queued");
         Load_One (Icon_Failed, "fault");
         Load_One (Icon_Result_Done, "ready");
         Load_One (Icon_Result_Fail, "fault");
         Icons_Loaded := True;
      else
         Icons_Loaded := False;
      end if;
   end Load_Status_Icons;

   State         : M.Wizard_State := (others => <>);
   Progress      : IP.Install_Progress := (others => <>);
   IP_Loan       : CuBit.Memory_Loans.Buffer;
   Loan_Ready    : Boolean := False;
   Next_Poll_Ms  : Unsigned_64 := 0;
   Start_Pending : Boolean := False;

   --  SEC-029.3 Step_Security vault passphrase & 256-bit Recovery Kit state
   Pass_Input      : Pass_Edits.Edit_State;
   Confirm_Input   : Pass_Edits.Edit_State;
   Sec_Focus       : Positive range 1 .. 2 := 1;
   Recovery_Bytes  : CuBit.Hardware_Random.Byte_Array (1 .. 32) := [others => 0];
   Recovery_Ready  : Boolean := False;
   Recovery_Line1  : String (1 .. 39) := [others => ' '];
   Recovery_Line2  : String (1 .. 39) := [others => ' '];

   Status_Buf : String (1 .. 140) := [others => ' '];
   Status_Len : Natural := 0;

   procedure Set_Status (Text : String) is
      N : constant Natural := Natural'Min (Text'Length, Status_Buf'Length);
   begin
      Status_Len := N;
      if N > 0 then
         Status_Buf (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
   end Set_Status;

   function Status_Text return String is
     (Status_Buf (1 .. Status_Len));

   function Trim_Img (S : String) return String is
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Img;

   function U64_Str (V : Unsigned_64) return String is
     (Trim_Img (Unsigned_64'Image (V)));

   function Step_Num_Str (Step : M.Wizard_Step) return String is
     (U64_Str (Unsigned_64 (M.Wizard_Step'Pos (Step) + 1)));

   function Step_Name_Only (Step : M.Wizard_Step) return String is
     (case Step is
         when M.Step_Region     => "Region & Keyboard",
         when M.Step_Profile    => "Machine Profile",
         when M.Step_Security   => "Vault Security",
         when M.Step_Disk       => "Disk & Layout",
         when M.Step_Boot       => "Boot & Security",
         when M.Step_Review     => "Review & Confirm",
         when M.Step_Installing => "Installing",
         when M.Step_Complete   => "Complete");

   function Step_Subtitle (Step : M.Wizard_Step) return String is
     (case Step is
         when M.Step_Region     => "Choose your language, keyboard layout, and time zone.",
         when M.Step_Profile    => "Choose the default Trust Zones and security posture for this machine.",
         when M.Step_Security   => "Set your encrypted Vault passphrase and write down your 256-bit Recovery Kit.",
         when M.Step_Disk       => "Select a drive and disk layout.",
         when M.Step_Boot       => "Choose startup display and Secure Boot options.",
         when M.Step_Review     => "Review your settings before installing CuBitOS.",
         when M.Step_Installing => "Installing CuBitOS to the selected drive...",
         when M.Step_Complete   => "Installation complete.");

   Hex_Digits : constant array (Unsigned_8 range 0 .. 15) of Character := "0123456789ABCDEF";

   procedure Format_Recovery_Lines is
      Pos : Natural;
   begin
      Recovery_Line1 := [others => ' '];
      Recovery_Line2 := [others => ' '];
      Pos := 1;
      for I in 1 .. 16 loop
         Recovery_Line1 (Pos)     := Hex_Digits (Shift_Right (Recovery_Bytes (I), 4));
         Recovery_Line1 (Pos + 1) := Hex_Digits (Recovery_Bytes (I) and 16#0F#);
         Pos := Pos + 2;
         if I in 2 | 4 | 6 | 8 | 10 | 12 | 14 then
            Recovery_Line1 (Pos) := '-';
            Pos := Pos + 1;
         end if;
      end loop;
      Pos := 1;
      for I in 17 .. 32 loop
         Recovery_Line2 (Pos)     := Hex_Digits (Shift_Right (Recovery_Bytes (I), 4));
         Recovery_Line2 (Pos + 1) := Hex_Digits (Recovery_Bytes (I) and 16#0F#);
         Pos := Pos + 2;
         if I in 18 | 20 | 22 | 24 | 26 | 28 | 30 then
            Recovery_Line2 (Pos) := '-';
            Pos := Pos + 1;
         end if;
      end loop;
   end Format_Recovery_Lines;

   procedure Regenerate_Recovery_Kit is
      OK : Boolean := False;
   begin
      CuBit.Hardware_Random.Fill (Recovery_Bytes, OK);
      Recovery_Ready := OK;
      State.Recovery_Confirmed := False;
      if OK then
         Format_Recovery_Lines;
      else
         Recovery_Line1 := "Hardware RNG unavailable - retry RDRAND";
         Recovery_Line2 := "                                       ";
      end if;
   end Regenerate_Recovery_Kit;

   procedure Refresh_Passphrase_Validity is
      P1 : constant String := Pass_Edits.Content (Pass_Input);
      P2 : constant String := Pass_Edits.Content (Confirm_Input);
   begin
      State.Vault_Pass_Valid :=
        Recovery_Ready
        and then P1'Length >= 8
        and then P1 = P2;
   end Refresh_Passphrase_Validity;

   procedure Wipe_Vault_Inputs is
      Rec_U8 : CuBit.Secure_Zero.Byte_Array (1 .. 32);
      for Rec_U8'Address use Recovery_Bytes'Address;
      pragma Import (Ada, Rec_U8);
   begin
      Pass_Edits.Wipe (Pass_Input);
      Pass_Edits.Wipe (Confirm_Input);
      CuBit.Secure_Zero.Wipe_Bytes (Rec_U8);
      CuBit.Secure_Zero.Wipe_String (Recovery_Line1);
      CuBit.Secure_Zero.Wipe_String (Recovery_Line2);
      State.Vault_Pass_Valid := False;
      State.Recovery_Confirmed := False;
      Recovery_Ready := False;
   end Wipe_Vault_Inputs;

   function Short_Profile (P : IP.Machine_Profile) return String is
     (case P is
         when IP.Profile_Personal    => "Personal (Home)",
         when IP.Profile_Family      => "Family (3 Zones)",
         when IP.Profile_Workstation => "Workstation (HW-Key)",
         when IP.Profile_Server      => "Homelab / Server");

   function Short_Language (Idx : M.Language_Index) return String is
     (M.Locale_Tag (Idx));

   function Short_Keyboard (Idx : M.Keyboard_Index) return String is
     (M.Keyboard_Tag (Idx));

   function Short_Timezone (Idx : M.Timezone_Index) return String is
     (M.Timezone_IANA (Idx));

   function Format_Size (MiB : Unsigned_64) return String is
   begin
      if MiB >= 1024 then
         declare
            GiB   : constant Unsigned_64 := MiB / 1024;
            Tenth : constant Unsigned_64 := ((MiB mod 1024) * 10) / 1024;
         begin
            return U64_Str (GiB) & "." & U64_Str (Tenth) & " GiB";
         end;
      else
         return U64_Str (MiB) & " MiB";
      end if;
   end Format_Size;

   ---------------------------------------------------------------------------
   --  installer.svc IPC (CuBit.Installer_Protocol)
   ---------------------------------------------------------------------------

   function Identity_Str (T : DId.Identity_Text) return String is
     (T.Value (1 .. T.Length));

   function Installer_Available return Boolean is
     (Loan_Ready and then Startup.Installer.Present);

   procedure Scan_Disks is
      Item      : IP.Disk_Record;
      Out_I     : IC.Call_Outcome;
      Count     : M.Disk_Count := 0;
      Answered  : Boolean := False;
   begin
      State.Num_Disks := 0;
      State.Selected_Disk := 1;
      State.Confirm_Erase := False;
      State.Installer_Online := False;

      if not Installer_Available then
         Set_Status ("Preview mode - installer.svc is not running in this session.");
         return;
      end if;

      for Ord in IP.Disk_Ordinal range 0 .. IP.Disk_Ordinal (M.Max_Disks - 1) loop
         IC.Query_Disk_Info
           (Target      => Startup.Installer.Value,
            Disk        => Ord,
            Loan        => IP_Loan,
            Info        => Item,
            Outcome     => Out_I,
            Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
         if IC.Succeeded (Out_I) then
            Answered := True;
            if Count < M.Max_Disks then
               Count := Count + 1;
               State.Disks (Count) := (Ordinal => Ord, Info => Item);
            end if;
         elsif Out_I.Kind in IC.No_Device | IC.Busy | IC.Protocol_Refused then
            Answered := True;
         end if;
      end loop;

      State.Installer_Online := Answered;
      State.Num_Disks := Count;
      if not State.Installer_Online then
         Set_Status ("Preview mode - installer.svc unavailable.");
      elsif Count = 0 then
         Set_Status ("No installable internal disks detected. Attach a disk and press F5.");
      else
         Set_Status ("Ready - discovered " & U64_Str (Unsigned_64 (Count)) & " installable storage device(s).");
      end if;
   end Scan_Disks;

   procedure Launch_Install is
      Target  : M.Disk_Entry;
      Req     : IP.Install_Request;
      Out_I   : IC.Call_Outcome;
      Started : IP.Start_Result;
   begin
      if not Installer_Available or else State.Num_Disks = 0 then
         M.Mark_Finished (State, Succeeded => False);
         Progress := (State => IP.Finished, Outcome => IP.No_Such_Disk, others => <>);
         Set_Status ("Install failed: installer.svc is unavailable.");
         return;
      end if;

      --  SEC-029.3 / SEC-029.8: Seed opaque CBVT v2 Tier_Vault AND (if any
      --  Live-ISO Wi-Fi passphrases exist) Tier_System Wi-Fi blobs onto the
      --  installed disk via secrets.svc:Export_Install_Seed_Operation ->
      --  installer.svc:Seed_Vault.
      if State.Mode = M.Fresh_Install
        and then State.Vault_Setup_Enabled
        and then Startup.Secrets.Present
        and then Recovery_Ready
      then
         declare
            P1       : constant String := Pass_Edits.Content (Pass_Input);
            Seed_W   : MessageWords;
            Out_S    : Sec.Call_Outcome;
            Blob_Len : Natural := 0;
            Sys_W    : MessageWords;

            procedure Load_Seed_Input is
               type Page_Bytes is array (0 .. 4_095) of Unsigned_8;
               Shared : Page_Bytes with Import, Address => IP_Loan.Base;
            begin
               Shared := [others => 0];
               for I in 1 .. P1'Length loop
                  Shared (I - 1) := Character'Pos (P1 (P1'First + I - 1));
               end loop;
               for I in 1 .. 32 loop
                  Shared (P1'Length + I - 1) := Recovery_Bytes (I);
               end loop;
            end Load_Seed_Input;
         begin
            if P1'Length >= 8 then
               Load_Seed_Input;
               Sec.Call_Contract
                 (Target      => Startup.Secrets.Value,
                  Op          => FCS.Op_Export_Install_Seed,
                  Words       => [Unsigned_64 (P1'Length), 32, SP.Install_Seed_Vault_Empty, 0],
                  Word_Count  => 4,
                  Loan        => IP_Loan,
                  Reply_Words => Seed_W,
                  Outcome     => Out_S,
                  Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS),
                  Wipe_After  => False);
               if not Sec.Succeeded (Out_S)
                 or else Seed_W (0) < 128 or else Seed_W (0) > 4_096
               then
                  CuBit.Secure_Zero.Wipe_Span (IP_Loan.Base, 4_096);
                  Wipe_Vault_Inputs;
                  M.Mark_Finished (State, Succeeded => False);
                  Progress := (State => IP.Finished, Outcome => IP.Bad_Request, others => <>);
                  Set_Status ("secrets.svc refused to seal the initial Vault seed (" & Sec.Describe (Out_S) & ").");
                  return;
               end if;
               Blob_Len := Natural (Seed_W (0));
               declare
                  Seed_Blob : IP.Byte_Array (1 .. Blob_Len);
                  Shared    : IP.Byte_Array (1 .. 4_096) with Import, Address => IP_Loan.Base;
               begin
                  Seed_Blob := Shared (1 .. Blob_Len);
                  CuBit.Secure_Zero.Wipe_Span (IP_Loan.Base, 4_096);
                  --  Seed_Blob holds ONLY opaque sealed CBVT v2 ciphertext; pass to installer.svc.
                  IC.Stage_Vault_Seed
                    (Target      => Startup.Installer.Value,
                     Kind        => IP.Seed_Kind_Vault,
                     Sealed_Blob => Seed_Blob,
                     Loan        => IP_Loan,
                     Outcome     => Out_I,
                     Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
                  CuBit.Secure_Zero.Wipe_Span (Seed_Blob'Address, Blob_Len);
               end;
               if not IC.Succeeded (Out_I) then
                  Wipe_Vault_Inputs;
                  M.Mark_Finished (State, Succeeded => False);
                  Progress := (State => IP.Finished, Outcome => IP.Bad_Request, others => <>);
                  Set_Status ("installer.svc rejected the sealed Vault seed (" & IC.Describe (Out_I) & ").");
                  return;
               end if;

               --  Also carry over any Live-ISO Wi-Fi secrets (com.cubit.wifi)
               --  into an opaque sealed Tier_System CBVT v2 blob wrapped with
               --  the same passphrase + recovery key.
               Load_Seed_Input;
               Sec.Call_Contract
                 (Target      => Startup.Secrets.Value,
                  Op          => FCS.Op_Export_Install_Seed,
                  Words       => [Unsigned_64 (P1'Length), 32, SP.Install_Seed_System_Wifi, 0],
                  Word_Count  => 4,
                  Loan        => IP_Loan,
                  Reply_Words => Sys_W,
                  Outcome     => Out_S,
                  Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS),
                  Wipe_After  => False);
               Wipe_Vault_Inputs;
               if Sec.Succeeded (Out_S) and then Sys_W (0) in 128 .. 4_096 then
                  declare
                     Sys_Len  : constant Natural := Natural (Sys_W (0));
                     Sys_Blob : IP.Byte_Array (1 .. Sys_Len);
                     Shared   : IP.Byte_Array (1 .. 4_096) with Import, Address => IP_Loan.Base;
                  begin
                     Sys_Blob := Shared (1 .. Sys_Len);
                     CuBit.Secure_Zero.Wipe_Span (IP_Loan.Base, 4_096);
                     IC.Stage_Vault_Seed
                       (Target      => Startup.Installer.Value,
                        Kind        => IP.Seed_Kind_System,
                        Sealed_Blob => Sys_Blob,
                        Loan        => IP_Loan,
                        Outcome     => Out_I,
                        Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
                     CuBit.Secure_Zero.Wipe_Span (Sys_Blob'Address, Sys_Len);
                  end;
               else
                  CuBit.Secure_Zero.Wipe_Span (IP_Loan.Base, 4_096);
                  IC.Clear_Vault_Seed
                    (Target      => Startup.Installer.Value,
                     Kind        => IP.Seed_Kind_System,
                     Loan        => IP_Loan,
                     Outcome     => Out_I,
                     Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
               end if;
            else
               Wipe_Vault_Inputs;
            end if;
         end;
      else
         Wipe_Vault_Inputs;
         IC.Clear_Vault_Seed
           (Target      => Startup.Installer.Value,
            Kind        => IP.Seed_Kind_Vault,
            Loan        => IP_Loan,
            Outcome     => Out_I,
            Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
         IC.Clear_Vault_Seed
           (Target      => Startup.Installer.Value,
            Kind        => IP.Seed_Kind_System,
            Loan        => IP_Loan,
            Outcome     => Out_I,
            Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
      end if;

      Target := State.Disks (State.Selected_Disk);
      Req :=
        (Disk               => Target.Ordinal,
         Confirmation       => Target.Info.Identity,
         Confirm_Blocks     => Target.Info.Blocks,
         Confirm_Block_Size => Target.Info.Block_Size,
         Ratio              => M.Recommended_Inode_Ratio
                                 (M.Disk_Size_MiB (Target.Info.Blocks, Target.Info.Block_Size)),
         ESP_Size           => M.ESP_Size_MiB (State.ESP),
         Next_Boot          => (if State.Secure_Boot = M.Local_Personal_CA
                                  and then State.Boot_To_Firmware
                                then IP.Firmware_Setup
                                else IP.Normal_Boot),
         Mode               => (if State.Mode = M.In_Place_Update
                                then IP.In_Place_Update
                                else IP.Fresh_Install),
         Profile            => State.Profile,
         Length             => SOURCE_PAYLOAD'Length,
         Source             => [others => ' '],
         Locale_Length      => M.Locale_Tag (State.Language)'Length,
         Locale             => [others => ' '],
         Keyboard_Length    => M.Keyboard_Tag (State.Keyboard)'Length,
         Keyboard           => [others => ' '],
         Timezone_Length    => M.Timezone_IANA (State.Timezone)'Length,
         Timezone           => [others => ' ']);
      Req.Source (1 .. SOURCE_PAYLOAD'Length) := SOURCE_PAYLOAD;
      Req.Locale (1 .. Req.Locale_Length) := M.Locale_Tag (State.Language);
      Req.Keyboard (1 .. Req.Keyboard_Length) := M.Keyboard_Tag (State.Keyboard);
      Req.Timezone (1 .. Req.Timezone_Length) := M.Timezone_IANA (State.Timezone);

      IC.Start_Install
        (Target      => Startup.Installer.Value,
         Request     => Req,
         Loan        => IP_Loan,
         Result      => Started,
         Outcome     => Out_I,
         Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
      if not IC.Succeeded (Out_I) then
         M.Mark_Finished (State, Succeeded => False);
         Progress := (State => IP.Finished, Outcome => IP.Bad_Request, others => <>);
         Set_Status ("installer.svc rejected the Install IPC request (" & IC.Describe (Out_I) & ").");
         return;
      end if;

      if Started /= IP.Started then
         M.Mark_Finished (State, Succeeded => False);
         Progress := (State => IP.Finished, Outcome => IP.Bad_Request, others => <>);
         Set_Status ("installer.svc refused to start install (busy or rejected).");
         return;
      end if;

      Progress := (State => IP.Running, Step => IP.Checking, others => <>);
      Next_Poll_Ms := CuBit.Monotonic.Milliseconds + POLL_INTERVAL_MS;
      Set_Status ("Installing CuBitOS onto disk #" & U64_Str (Unsigned_64 (Target.Ordinal)) & "...");
   end Launch_Install;

   procedure Poll_Install_Status is
      P     : IP.Install_Progress;
      Out_I : IC.Call_Outcome;
   begin
      if not Installer_Available then
         return;
      end if;
      IC.Get_Status
        (Target      => Startup.Installer.Value,
         Progress    => P,
         Outcome     => Out_I,
         Deadline_Ms => F.Milliseconds (CALL_DEADLINE_MS));
      if not IC.Succeeded (Out_I) then
         return;
      end if;
      Progress := P;
      if P.State = IP.Finished then
         M.Mark_Finished (State, Succeeded => P.Outcome = IP.Installed);
         if P.Outcome = IP.Installed then
            Set_Status ("CuBitOS installed cleanly! Remove install media and reboot.");
         else
            Set_Status ("Install failed: " & M.Outcome_Label (P.Outcome));
         end if;
      else
         Set_Status ("Step: " & M.Install_Step_Label (P.Step));
      end if;
   end Poll_Install_Status;

   ---------------------------------------------------------------------------
   --  Themed 3D-Beveled Step Renderers (CuBit.UI)
   ---------------------------------------------------------------------------

   procedure Draw_Sunken_Box
     (C      : CuBit.UI.Canvas;
      R      : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme;
      Fill   : CuBit.UI.Color)
   is
   begin
      CuBit.UI.Fill_Rect (C, R, Fill);
      CuBit.UI.Stroke_Rect (C, R, Colors.shadow, Colors.highlight);
   end Draw_Sunken_Box;

   procedure Render_Step_Rail
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Inner  : CuBit.UI.Rect;
      Y      : Natural;
      Row_H  : constant Natural := 26;
      Pill_S : constant Natural := 20;
      Text_H : constant Natural := CuBit.UI.UI_Text_Height;
      Row_TY : constant Natural := (if Row_H > Text_H then (Row_H - Text_H) / 2 else 0);
   begin
      CuBit.UI.Widgets.Panel (C, Bounds, Colors, Inner, padding => 10);

      CuBit.UI.Widgets.Label
        (C, (x => Inner.x + 2, y => Inner.y, w => Inner.w - 4, h => 20),
         Colors, "SETUP STEPS", muted => True);
      Y := Inner.y + 22;

      for Step in M.Wizard_Step loop
         declare
            Is_Current : constant Boolean := Step = State.Step;
            Is_Done    : constant Boolean := Step < State.Step;
            Row_R      : constant CuBit.UI.Rect := (x => Inner.x, y => Y, w => Inner.w, h => Row_H);
            Pill_R     : constant CuBit.UI.Rect :=
              (x => Row_R.x + 6, y => Row_R.y + (Row_H - Pill_S) / 2, w => Pill_S, h => Pill_S);
            Num_S      : constant String := Step_Num_Str (Step);
            Num_W      : constant Natural := CuBit.UI.UI_Text_Width (Num_S);
            Emp_W      : constant Natural := CuBit.UI.Emphasis_Text_Width (Num_S);
            Num_Y      : constant Natural :=
              Pill_R.y + (if Pill_S > Text_H then (Pill_S - Text_H) / 2 else 0);
            Text_X     : constant Natural := Pill_R.x + Pill_S + 8;
         begin
            if Is_Current then
               CuBit.UI.Fill_Vertical_Gradient
                 (C, Row_R, Colors.activeTitleTop, Colors.activeTitleBottom);
               CuBit.UI.Stroke_Rect (C, Row_R, Colors.highlight, Colors.darkShadow);
               CuBit.UI.Fill_Rect (C, Pill_R, COLOR_WHITE);
               CuBit.UI.Stroke_Rect (C, Pill_R, Colors.highlight, Colors.darkShadow);
               CuBit.UI.Draw_Emphasis_Text_Transparent
                 (C, Pill_R.x + (if Pill_S > Emp_W then (Pill_S - Emp_W) / 2 else 2),
                  Num_Y, Num_S, Colors.selection);
               CuBit.UI.Draw_Emphasis_Text_Transparent
                 (C, Text_X, Row_R.y + Row_TY, Step_Name_Only (Step), Colors.selectionText);
            elsif Is_Done then
               if Icons_Loaded and then Icons.Is_Loaded (Icon_Done) then
                  Icons.Draw_Icon (C, Pill_R, Icon_Done);
               else
                  CuBit.UI.Fill_Rect (C, Pill_R, COLOR_DONE_BG);
                  CuBit.UI.Stroke_Rect (C, Pill_R, Colors.highlight, Colors.darkShadow);
                  CuBit.UI.Draw_Emphasis_Text_Transparent
                    (C, Pill_R.x + (if Pill_S > Emp_W then (Pill_S - Emp_W) / 2 else 2),
                     Num_Y, Num_S, COLOR_WHITE);
               end if;
               CuBit.UI.Draw_UI_Text_Transparent
                 (C, Text_X, Row_R.y + Row_TY, Step_Name_Only (Step), Colors.text);
            else
               Draw_Sunken_Box (C, Pill_R, Colors, Colors.panel);
               CuBit.UI.Draw_UI_Text_Transparent
                 (C, Pill_R.x + (if Pill_S > Num_W then (Pill_S - Num_W) / 2 else 2),
                  Num_Y, Num_S, Colors.muted);
               CuBit.UI.Draw_UI_Text_Transparent
                 (C, Text_X, Row_R.y + Row_TY, Step_Name_Only (Step), Colors.muted);
            end if;
         end;
         Y := Y + Row_H + 4;
      end loop;

      --  Live Declarative Summary Card pinned to the bottom of the left rail
      declare
         Card_H : constant Natural := 162;
         Card_Y : constant Natural :=
           (if Inner.y + Inner.h > Card_H then Inner.y + Inner.h - Card_H else Y + 8);
         Card_R : constant CuBit.UI.Rect := (x => Inner.x, y => Card_Y, w => Inner.w, h => Card_H);
         SY     : Natural := Card_Y + 6;

         procedure Summary_Line (K, V : String) is
         begin
            CuBit.UI.Widgets.Label
              (C, (x => Card_R.x + 8, y => SY, w => Card_R.w - 16, h => 17),
               Colors, K, muted => True);
            CuBit.UI.Widgets.Label
              (C, (x => Card_R.x + 8, y => SY + 17, w => Card_R.w - 16, h => 18),
               Colors, V, muted => False);
            SY := SY + 38;
         end Summary_Line;
      begin
         if Card_Y >= Y + 4 then
            Draw_Sunken_Box (C, Card_R, Colors, Colors.panel);
            Summary_Line ("LOCALE", Short_Language (State.Language) & " / " & Short_Keyboard (State.Keyboard));
            Summary_Line ("PROFILE", Short_Profile (State.Profile));
            if State.Num_Disks > 0 then
               declare
                  D : M.Disk_Entry renames State.Disks (State.Selected_Disk);
               begin
                  Summary_Line
                    ("TARGET DISK",
                     "Disk #" & U64_Str (Unsigned_64 (D.Ordinal)) & " ("
                     & Format_Size (M.Disk_Size_MiB (D.Info.Blocks, D.Info.Block_Size)) & ")");
               end;
            else
               Summary_Line ("TARGET DISK", "None selected");
            end if;
            Summary_Line
              ("VAULT & BOOT",
               (if State.Vault_Setup_Enabled then "CBVT v2 Seed + " else "First-Boot + ")
               & (if State.Secure_Boot = M.Local_Personal_CA then "Local CA" else "Standard"));
         end if;
      end;
   end Render_Step_Rail;

   procedure Render_Step_Region
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Gap    : constant Natural := 10;
      Col_W  : constant Natural := (if Area.w > Gap then (Area.w - Gap) / 2 else Area.w);
      Top_H  : constant Natural := 178;
      Bot_Y  : constant Natural := Area.y + Top_H + Gap;
      Bot_H  : constant Natural := 152;
      Lang_R : constant CuBit.UI.Rect := (x => Area.x, y => Area.y, w => Col_W, h => Top_H);
      Kbd_R  : constant CuBit.UI.Rect := (x => Area.x + Col_W + Gap, y => Area.y, w => Area.w - Col_W - Gap, h => Top_H);
      TZ_R   : constant CuBit.UI.Rect := (x => Area.x, y => Bot_Y, w => Area.w, h => Bot_H);
      Note_Y : constant Natural := Bot_Y + Bot_H + Gap;
      Note_H : constant Natural := (if Area.y + Area.h > Note_Y then Area.y + Area.h - Note_Y else 0);
      In_L, In_K, In_T : CuBit.UI.Rect;
      Res    : CuBit.UI.Widget_Result;
      Sel    : Natural;
   begin
      CuBit.UI.Widgets.Group_Box (C, Lang_R, Colors, "System Language", In_L, 8);
      Sel := Natural (State.Language);
      declare
         Visible_Rows : constant Positive := 5;
         Max_Top      : constant Natural :=
           (if M.Max_Languages > Visible_Rows then M.Max_Languages - Visible_Rows else 0);
         Lang_Top     : constant Natural :=
           Natural'Min (Max_Top, (if Sel > Visible_Rows then Sel - Visible_Rows else 0));
      begin
         for Row in 0 .. Visible_Rows - 1 loop
            declare
               Idx : constant Natural := Lang_Top + Row + 1;
            begin
               exit when Idx > M.Max_Languages;
               CuBit.UI.Widgets.List_Item
                 (C, UI, Controls, CTRL_LANG_BASE + Idx,
                  (x => In_L.x, y => In_L.y + Row * 28, w => In_L.w, h => 26),
                  Damage, Colors, M.Language_Name (M.Language_Index (Idx)), Idx, Sel, Res);
            end;
         end loop;
      end;
      if Sel in M.Language_Index and then M.Language_Index (Sel) /= State.Language then
         State.Language := M.Language_Index (Sel);
         State.Keyboard := M.Default_Keyboard_Index (State.Language);
      end if;

      CuBit.UI.Widgets.Group_Box (C, Kbd_R, Colors, "Keyboard Layout", In_K, 8);
      Sel := Natural (State.Keyboard);
      declare
         Visible_Rows : constant Positive := 5;
         Max_Top      : constant Natural :=
           (if M.Max_Keyboards > Visible_Rows then M.Max_Keyboards - Visible_Rows else 0);
         Kbd_Top      : constant Natural :=
           Natural'Min (Max_Top, (if Sel > Visible_Rows then Sel - Visible_Rows else 0));
      begin
         for Row in 0 .. Visible_Rows - 1 loop
            declare
               Idx : constant Natural := Kbd_Top + Row + 1;
            begin
               exit when Idx > M.Max_Keyboards;
               CuBit.UI.Widgets.List_Item
                 (C, UI, Controls, CTRL_KBD_BASE + Idx,
                  (x => In_K.x, y => In_K.y + Row * 28, w => In_K.w, h => 26),
                  Damage, Colors, M.Keyboard_Name (M.Keyboard_Index (Idx)), Idx, Sel, Res);
            end;
         end loop;
      end;
      if Sel in M.Keyboard_Index then
         State.Keyboard := M.Keyboard_Index (Sel);
      end if;

      CuBit.UI.Widgets.Group_Box (C, TZ_R, Colors, "Time Zone", In_T, 8);
      Sel := Natural (State.Timezone);
      declare
         Half_W : constant Natural := (if In_T.w > 10 then (In_T.w - 10) / 2 else In_T.w);
      begin
         for I in M.Timezone_Index loop
            declare
               Col_Idx : constant Natural := (if I <= 4 then 0 else 1);
               Row_Idx : constant Natural := (if I <= 4 then I - 1 else I - 5);
               RX      : constant Natural := In_T.x + Col_Idx * (Half_W + 10);
               RY      : constant Natural := In_T.y + Row_Idx * 28;
            begin
               CuBit.UI.Widgets.List_Item
                 (C, UI, Controls, CTRL_TZ_BASE + I,
                  (x => RX, y => RY, w => Half_W, h => 26),
                  Damage, Colors, M.Timezone_Name (I), I, Sel, Res);
            end;
         end loop;
      end;
      if Sel in M.Timezone_Index then
         State.Timezone := M.Timezone_Index (Sel);
      end if;

      if Note_H >= 34 then
         declare
            Note_R : constant CuBit.UI.Rect := (x => Area.x, y => Note_Y, w => Area.w, h => Natural'Min (Note_H, 44));
         begin
            Draw_Sunken_Box (C, Note_R, Colors, Colors.panel);
            CuBit.UI.Widgets.Label
              (C, (x => Note_R.x + 10, y => Note_R.y + (Note_R.h - 18) / 2, w => Note_R.w - 20, h => 20),
               Colors,
               "Active profile: " & M.Language_Name (State.Language)
               & "  |  " & Short_Keyboard (State.Keyboard)
               & "  |  " & Short_Timezone (State.Timezone),
               muted => False);
         end;
      end if;
   end Render_Step_Region;

   procedure Render_Step_Profile
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Gap    : constant Natural := 10;
      Top_H  : constant Natural := 166;
      Top_R  : constant CuBit.UI.Rect := (x => Area.x, y => Area.y, w => Area.w, h => Top_H);
      Det_Y  : constant Natural := Area.y + Top_H + Gap;
      Det_H  : constant Natural := (if Area.y + Area.h > Det_Y then Area.y + Area.h - Det_Y else 170);
      Det_R  : constant CuBit.UI.Rect := (x => Area.x, y => Det_Y, w => Area.w, h => Det_H);
      In_P, In_D : CuBit.UI.Rect;
      Res    : CuBit.UI.Widget_Result;
      Sel    : Natural := IP.Machine_Profile'Pos (State.Profile);
      Y      : Natural;

      function Profile_Zones_Text (P : IP.Machine_Profile) return String is
        (case P is
            when IP.Profile_Personal    => "Home (Machine Owner, default quiet chrome)",
            when IP.Profile_Family      => "Parent (Owner)  |  Member (Standard)  |  Guest (Ephemeral)",
            when IP.Profile_Workstation => "Personal (Standard)  |  Work (Shielded)  |  Admin (HW-Key)",
            when IP.Profile_Server      => "Owner (Ports 1-65535, depth 4)  |  Agent (Headless)");

      function Profile_Auth_Text (P : IP.Machine_Profile) return String is
        (case P is
            when IP.Profile_Workstation => "Hardware Security Key + local presence + step-up confirm",
            when others                 => "Password (upgradeable to Hardware Key anytime in Zones)");
   begin
      CuBit.UI.Widgets.Group_Box (C, Top_R, Colors, "How Will This Machine Be Used?", In_P, 8);
      for P in IP.Machine_Profile loop
         declare
            Idx : constant Natural := IP.Machine_Profile'Pos (P);
         begin
            CuBit.UI.Widgets.Radio_Button
              (C, UI, Controls, CTRL_PROFILE_BASE + CuBit.UI.Controls.Control_ID (Idx),
               (x => In_P.x, y => In_P.y + Idx * 30, w => In_P.w, h => 24),
               Damage, Colors, M.Profile_Name (P), Idx, Sel, Res);
         end;
      end loop;
      if Sel <= IP.Machine_Profile'Pos (IP.Machine_Profile'Last) then
         State.Profile := IP.Machine_Profile'Val (Sel);
      end if;

      CuBit.UI.Widgets.Group_Box (C, Det_R, Colors, "Trust Zone Posture Included", In_D, 10);
      Y := In_D.y;
      declare
         Box_R : constant CuBit.UI.Rect := (x => In_D.x, y => Y, w => In_D.w, h => 42);
      begin
         Draw_Sunken_Box (C, Box_R, Colors, Colors.panel);
         CuBit.UI.Widgets.Label
           (C, (x => Box_R.x + 8, y => Box_R.y + 4, w => Box_R.w - 16, h => 34),
            Colors, M.Profile_Summary (State.Profile), muted => False);
      end;
      Y := Y + 52;
      if Y + 22 <= In_D.y + In_D.h then
         CuBit.UI.Widgets.Key_Value
           (C, (x => In_D.x, y => Y, w => In_D.w, h => 22),
            Colors, "Boot Zones", Profile_Zones_Text (State.Profile));
         Y := Y + 26;
      end if;
      if Y + 22 <= In_D.y + In_D.h then
         CuBit.UI.Widgets.Key_Value
           (C, (x => In_D.x, y => Y, w => In_D.w, h => 22),
            Colors, "Admin Floor", Profile_Auth_Text (State.Profile));
         Y := Y + 26;
      end if;
      if Y + 22 <= In_D.y + In_D.h then
         CuBit.UI.Widgets.Key_Value
           (C, (x => In_D.x, y => Y, w => In_D.w, h => 22),
            Colors, "App Sandboxes", "Automatic shielded child zones for web & untrusted apps");
         Y := Y + 26;
      end if;
      if Y + 22 <= In_D.y + In_D.h then
         CuBit.UI.Widgets.Key_Value
           (C, (x => In_D.x, y => Y, w => In_D.w, h => 22),
            Colors, "Profile File", "@system/config/machine-profile.ccl");
      end if;
   end Render_Step_Profile;

   procedure Render_Step_Security
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Gap    : constant Natural := 10;
      Pass_H : constant Natural := 162;
      Pass_R : constant CuBit.UI.Rect := (x => Area.x, y => Area.y, w => Area.w, h => Pass_H);
      Rec_Y  : constant Natural := Area.y + Pass_H + Gap;
      Rec_H  : constant Natural := (if Area.y + Area.h > Rec_Y then Area.y + Area.h - Rec_Y else 170);
      Rec_R  : constant CuBit.UI.Rect := (x => Area.x, y => Rec_Y, w => Area.w, h => Rec_H);
      In_P, In_R : CuBit.UI.Rect;
      Res    : CuBit.UI.Widget_Result;
      Skip_V : Boolean := not State.Vault_Setup_Enabled;
   begin
      CuBit.UI.Widgets.Group_Box (C, Pass_R, Colors, "Personal Vault Passphrase (FIPS 140-3 AES-256-GCM)", In_P, 8);

      CuBit.UI.Widgets.Checkbox
        (C, UI, Controls, CTRL_SEC_SKIP,
         (x => In_P.x, y => In_P.y, w => In_P.w, h => 22),
         Damage, Colors, Skip_V, Res,
         label => "Skip Vault setup for now (configure passphrase on first boot)");
      State.Vault_Setup_Enabled := not Skip_V;

      CuBit.UI.Widgets.Label
        (C, (x => In_P.x, y => In_P.y + 28, w => 140, h => 24),
         Colors, "Passphrase (8+ chars):", muted => not State.Vault_Setup_Enabled);
      declare
         F1_R : constant CuBit.UI.Rect :=
           (x => In_P.x + 148, y => In_P.y + 26,
            w => (if In_P.w > 152 then In_P.w - 152 else 160), h => 26);
         F2_R : constant CuBit.UI.Rect :=
           (x => In_P.x + 148, y => In_P.y + 60,
            w => (if In_P.w > 152 then In_P.w - 152 else 160), h => 26);
      begin
         if State.Vault_Setup_Enabled then
            CuBit.UI.Controls.Add (Controls, CTRL_SEC_PASS1, F1_R, Damage, CuBit.UI.Pointer_Text);
            CuBit.UI.Controls.Add (Controls, CTRL_SEC_PASS2, F2_R, Damage, CuBit.UI.Pointer_Text);
         end if;
         CuBit.UI.Draw_Text_Edit_Field
           (C, F1_R, Colors, Pass_Edits.Content (Pass_Input),
            Pass_Edits.Cursor (Pass_Input) - 1,
            Pass_Edits.Selection_First (Pass_Input) - 1,
            Pass_Edits.Selection_Last (Pass_Input) - 1,
            focused => State.Vault_Setup_Enabled and then Sec_Focus = 1,
            hot => False, masked => True, mask => CuBit.UI.Per_Character,
            placeholder => "Enter vault passphrase");
         CuBit.UI.Widgets.Label
           (C, (x => In_P.x, y => In_P.y + 62, w => 140, h => 24),
            Colors, "Confirm passphrase:", muted => not State.Vault_Setup_Enabled);
         CuBit.UI.Draw_Text_Edit_Field
           (C, F2_R, Colors, Pass_Edits.Content (Confirm_Input),
            Pass_Edits.Cursor (Confirm_Input) - 1,
            Pass_Edits.Selection_First (Confirm_Input) - 1,
            Pass_Edits.Selection_Last (Confirm_Input) - 1,
            focused => State.Vault_Setup_Enabled and then Sec_Focus = 2,
            hot => False, masked => True, mask => CuBit.UI.Per_Character,
            placeholder => "Re-enter passphrase");
      end;

      Refresh_Passphrase_Validity;
      declare
         P1_Len : constant Natural := Pass_Edits.Length (Pass_Input);
         P2_Len : constant Natural := Pass_Edits.Length (Confirm_Input);
         Hint_S : constant String :=
           (if not State.Vault_Setup_Enabled then
              "Vault setup deferred: Secrets will prompt you on first boot."
            elsif P1_Len < 8 then
              "Enter at least 8 characters (Tab switches fields). Sealed via PBKDF2-HMAC-SHA384."
            elsif P2_Len = 0 then
              "Re-enter your passphrase in Confirm to verify."
            elsif not State.Vault_Pass_Valid then
              "Passphrases do not match yet."
            else
              "Passphrases match. Only opaque CBVT v2 ciphertext is written to the installed disk.");
      begin
         CuBit.UI.Widgets.Label
           (C, (x => In_P.x, y => In_P.y + 96, w => In_P.w, h => 22),
            Colors, Hint_S, muted => not State.Vault_Pass_Valid);
      end;

      CuBit.UI.Widgets.Group_Box (C, Rec_R, Colors, "256-Bit Emergency Recovery Kit", In_R, 8);
      declare
         Box_R : constant CuBit.UI.Rect := (x => In_R.x, y => In_R.y, w => In_R.w, h => 56);
         Btn_W : constant Natural := CuBit.UI.Widgets.Button_Width ("Regenerate", Keys.No_Chord);
      begin
         Draw_Sunken_Box (C, Box_R, Colors, Colors.panel);
         CuBit.UI.Draw_UI_Text_Transparent
           (C, Box_R.x + 12, Box_R.y + 8,
            (if State.Vault_Setup_Enabled then Recovery_Line1 else "(Skipped - configure on first boot)"),
            (if State.Vault_Setup_Enabled then Colors.text else Colors.muted));
         if State.Vault_Setup_Enabled then
            CuBit.UI.Draw_UI_Text_Transparent
              (C, Box_R.x + 12, Box_R.y + 30, Recovery_Line2, Colors.text);
         end if;
         CuBit.UI.Widgets.Label
           (C, (x => In_R.x, y => In_R.y + 64, w => (if In_R.w > Btn_W + 12 then In_R.w - Btn_W - 12 else In_R.w), h => 22),
            Colors, "Write this key on paper and store it safely. It unlocks your Vault if you forget your passphrase.",
            muted => True);
         if State.Vault_Setup_Enabled then
            CuBit.UI.Widgets.Button
              (C, UI, Controls, CTRL_SEC_REGEN,
               (x => In_R.x + (if In_R.w > Btn_W then In_R.w - Btn_W else 0),
                y => In_R.y + 62, w => Btn_W, h => 26),
               Damage, Colors, "Regenerate", Res, retainedInput => True);
         end if;
         CuBit.UI.Widgets.Checkbox
           (C, UI, Controls, CTRL_SEC_SAVED,
            (x => In_R.x, y => In_R.y + 96, w => In_R.w, h => 24),
            Damage, Colors, State.Recovery_Confirmed, Res,
            enabled => State.Vault_Setup_Enabled and then Recovery_Ready,
            label => "I have written down and safely stored my 256-bit Recovery Kit.");
      end;
   end Render_Step_Security;

   procedure Render_Partition_Bar
     (C      : CuBit.UI.Canvas;
      Bounds : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      ESP_MiB  : constant Unsigned_64 := Unsigned_64 (M.ESP_Size_MiB (State.ESP));
      Disk_MiB : constant Unsigned_64 :=
        (if State.Num_Disks > 0
         then M.Disk_Size_MiB
           (State.Disks (State.Selected_Disk).Info.Blocks,
            State.Disks (State.Selected_Disk).Info.Block_Size)
         else 131_072);
      Root_MiB : constant Unsigned_64 :=
        (if Disk_MiB > ESP_MiB + 8 then Disk_MiB - ESP_MiB - 8 else 0);
      Bar_R    : constant CuBit.UI.Rect := (x => Bounds.x, y => Bounds.y, w => Bounds.w, h => 28);
      In_W     : constant Natural := (if Bar_R.w > 4 then Bar_R.w - 4 else 1);
      ESP_W    : constant Natural :=
        Natural'Min (In_W / 3,
          Natural'Max (156, (case State.ESP is
                                when M.ESP_260_MiB  => 156,
                                when M.ESP_512_MiB  => 188,
                                when M.ESP_1024_MiB => 224)));
      Root_W   : constant Natural := (if In_W > ESP_W + 2 then In_W - ESP_W - 2 else 0);
      ESP_R    : constant CuBit.UI.Rect := (x => Bar_R.x + 2, y => Bar_R.y + 2, w => ESP_W, h => Bar_R.h - 4);
      Root_R   : constant CuBit.UI.Rect := (x => ESP_R.x + ESP_W + 2, y => Bar_R.y + 2, w => Root_W, h => Bar_R.h - 4);
      ESP_Txt  : constant String := "ESP " & U64_Str (ESP_MiB) & " MiB (FAT32)";
      Root_Txt : constant String := "CuBitOS Storehouse (" & Format_Size (Root_MiB) & " ext2)";
   begin
      Draw_Sunken_Box (C, Bar_R, Colors, Colors.darkShadow);
      CuBit.UI.Fill_Vertical_Gradient (C, ESP_R, COLOR_ESP_TOP, COLOR_ESP_BOT);
      CuBit.UI.Stroke_Rect (C, ESP_R, Colors.highlight, Colors.darkShadow);
      CuBit.UI.Draw_UI_Text_Transparent (C, ESP_R.x + 8, ESP_R.y + 4, ESP_Txt, COLOR_WHITE);

      if Root_W > 60 then
         CuBit.UI.Fill_Vertical_Gradient (C, Root_R, COLOR_ROOT_TOP, COLOR_ROOT_BOT);
         CuBit.UI.Stroke_Rect (C, Root_R, Colors.highlight, Colors.darkShadow);
         CuBit.UI.Draw_UI_Text_Transparent (C, Root_R.x + 10, Root_R.y + 4, Root_Txt, COLOR_WHITE);
      end if;
   end Render_Partition_Bar;

   procedure Render_Step_Disk
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Gap     : constant Natural := 10;
      Disks_H : constant Natural := 184;
      Disks_R : constant CuBit.UI.Rect := (x => Area.x, y => Area.y, w => Area.w, h => Disks_H);
      Opts_Y  : constant Natural := Area.y + Disks_H + Gap;
      Opts_H  : constant Natural := (if Area.y + Area.h > Opts_Y then Area.y + Area.h - Opts_Y else 170);
      Opts_R  : constant CuBit.UI.Rect := (x => Area.x, y => Opts_Y, w => Area.w, h => Opts_H);
      In_D, In_O : CuBit.UI.Rect;
      Res     : CuBit.UI.Widget_Result;
      Sel     : Natural := Natural (State.Selected_Disk);
      Mode_V  : Natural := (if State.Mode = M.Fresh_Install then 0 else 1);
      ESP_V   : Natural := M.ESP_Preset'Pos (State.ESP);
   begin
      CuBit.UI.Widgets.Group_Box (C, Disks_R, Colors, "Target Storage Device", In_D, 8);
      if State.Num_Disks = 0 then
         CuBit.UI.Widgets.Label
           (C, (x => In_D.x, y => In_D.y + 8, w => In_D.w, h => 24),
            Colors,
            (if State.Installer_Online
             then "No internal storage devices detected."
             else "installer.svc not running - previewing wizard without live block devices."),
            muted => True);
      else
         --  Subtle sunken header strip
         declare
            Hdr_R : constant CuBit.UI.Rect := (x => In_D.x, y => In_D.y, w => In_D.w, h => 22);
         begin
            Draw_Sunken_Box (C, Hdr_R, Colors, Colors.panel);
            CuBit.UI.Widgets.Label
              (C, (x => Hdr_R.x + 8, y => Hdr_R.y + 2, w => Hdr_R.w - 16, h => 18),
               Colors, "Discovered Internal Storage Devices (via installer.svc)", muted => True);
         end;

         for I in 1 .. State.Num_Disks loop
            declare
               D      : M.Disk_Entry renames State.Disks (I);
               Model  : constant String := Identity_Str (D.Info.Identity.Model);
               Serial : constant String := Identity_Str (D.Info.Identity.Serial);
               Size_S : constant String :=
                 Format_Size (M.Disk_Size_MiB (D.Info.Blocks, D.Info.Block_Size))
                 & ", " & U64_Str (Unsigned_64 (D.Info.Block_Size)) & "B sectors";
               Row_S  : constant String :=
                 "Disk #" & U64_Str (Unsigned_64 (D.Ordinal))
                 & "  -  " & (if Model'Length > 0 then Model else "Internal Storage")
                 & (if Serial'Length > 0 then "  [" & Serial & "]" else "")
                 & "   (" & Size_S & ")";
            begin
               CuBit.UI.Widgets.List_Item
                 (C, UI, Controls, CTRL_DISK_BASE + I,
                  (x => In_D.x, y => In_D.y + 26 + (I - 1) * 28, w => In_D.w, h => 26),
                  Damage, Colors, Row_S, I, Sel, Res);
            end;
         end loop;
         if Sel in 1 .. State.Num_Disks then
            M.Select_Disk (State, M.Disk_Index (Sel));
         end if;
      end if;

      declare
         Btn_W : constant Natural := CuBit.UI.Widgets.Button_Width ("Rescan Disks", Keys.Chord'(Pressed => Keys.F5, others => <>));
         Btn_Y : constant Natural := In_D.y + (if In_D.h > 28 then In_D.h - 26 else 0);
      begin
         CuBit.UI.Widgets.Button
           (C, UI, Controls, CTRL_RESCAN,
            (x => In_D.x, y => Btn_Y, w => Btn_W, h => 26),
            Damage, Colors, "Rescan Disks", Res,
            retainedInput => True,
            hint => Keys.Chord'(Pressed => Keys.F5, others => <>));
      end;

      CuBit.UI.Widgets.Group_Box (C, Opts_R, Colors, "Disk Layout", In_O, 8);
      CuBit.UI.Widgets.Radio_Button
        (C, UI, Controls, CTRL_MODE_FRESH,
         (x => In_O.x, y => In_O.y, w => In_O.w, h => 22),
         Damage, Colors, M.Mode_Name (M.Fresh_Install), 0, Mode_V, Res);
      CuBit.UI.Widgets.Radio_Button
        (C, UI, Controls, CTRL_MODE_UPDATE,
         (x => In_O.x, y => In_O.y + 26, w => In_O.w, h => 22),
         Damage, Colors, M.Mode_Name (M.In_Place_Update), 1, Mode_V, Res,
         enabled => True);
      if (Mode_V = 1) /= (State.Mode = M.In_Place_Update) then
         State.Confirm_Erase := False;
      end if;
      State.Mode := (if Mode_V = 0 then M.Fresh_Install else M.In_Place_Update);

      CuBit.UI.Widgets.Label
        (C, (x => In_O.x, y => In_O.y + 56, w => In_O.w, h => 20),
         Colors,
         (if State.Mode = M.In_Place_Update
          then "Existing GPT & Partition 2 user data preserved; ESP boot slot updated in-place:"
          else "EFI System Partition (ESP) size for cubit-boot & compressed System Snapshots:"),
         muted => True);
      declare
         RW : constant Natural := 162;
         RY : constant Natural := In_O.y + 78;
      begin
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CTRL_ESP_260,
            (x => In_O.x, y => RY, w => RW, h => 22),
            Damage, Colors, "260 MiB (Standard)", 0, ESP_V, Res,
            enabled => State.Mode = M.Fresh_Install);
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CTRL_ESP_512,
            (x => In_O.x + RW + 8, y => RY, w => RW + 42, h => 22),
            Damage, Colors, "512 MiB (Recommended)", 1, ESP_V, Res,
            enabled => State.Mode = M.Fresh_Install);
         CuBit.UI.Widgets.Radio_Button
           (C, UI, Controls, CTRL_ESP_1024,
            (x => In_O.x + 2 * RW + 56, y => RY, w => RW, h => 22),
            Damage, Colors, "1024 MiB (Large)", 2, ESP_V, Res,
            enabled => State.Mode = M.Fresh_Install);
         if ESP_V <= M.ESP_Preset'Pos (M.ESP_Preset'Last) then
            State.ESP := M.ESP_Preset'Val (ESP_V);
         end if;
      end;

      if In_O.h >= 142 then
         Render_Partition_Bar
           (C, (x => In_O.x, y => In_O.y + 112, w => In_O.w, h => 28), Colors);
      end if;
   end Render_Step_Disk;

   procedure Render_Step_Boot
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Gap     : constant Natural := 10;
      Boot_H  : constant Natural := 152;
      Boot_R  : constant CuBit.UI.Rect := (x => Area.x, y => Area.y, w => Area.w, h => Boot_H);
      SB_Y    : constant Natural := Area.y + Boot_H + Gap;
      SB_H    : constant Natural := (if Area.y + Area.h > SB_Y then Area.y + Area.h - SB_Y else 196);
      SB_R    : constant CuBit.UI.Rect := (x => Area.x, y => SB_Y, w => Area.w, h => SB_H);
      In_B, In_S : CuBit.UI.Rect;
      Res     : CuBit.UI.Widget_Result;
      Spl_V   : Natural := M.Boot_Splash_Mode'Pos (State.Splash);
      SB_V    : Natural := M.Secure_Boot_Policy'Pos (State.Secure_Boot);
   begin
      CuBit.UI.Widgets.Group_Box (C, Boot_R, Colors, "Bootloader", In_B, 8);
      CuBit.UI.Widgets.Key_Value
        (C, (x => In_B.x, y => In_B.y, w => In_B.w, h => 22),
         Colors, "Loader", "CuBit Boot (UEFI)");
      CuBit.UI.Widgets.Label
        (C, (x => In_B.x, y => In_B.y + 28, w => In_B.w, h => 20),
         Colors, "Startup display behavior:", muted => True);
      CuBit.UI.Widgets.Radio_Button
        (C, UI, Controls, CTRL_SPLASH_BGRT,
         (x => In_B.x, y => In_B.y + 52, w => In_B.w, h => 22),
         Damage, Colors, M.Splash_Name (M.Seamless_BGRT), 0, Spl_V, Res);
      CuBit.UI.Widgets.Radio_Button
        (C, UI, Controls, CTRL_SPLASH_MENU,
         (x => In_B.x, y => In_B.y + 78, w => In_B.w, h => 22),
         Damage, Colors, M.Splash_Name (M.Always_Show_Menu), 1, Spl_V, Res);
      if Spl_V <= M.Boot_Splash_Mode'Pos (M.Boot_Splash_Mode'Last) then
         State.Splash := M.Boot_Splash_Mode'Val (Spl_V);
      end if;

      CuBit.UI.Widgets.Group_Box (C, SB_R, Colors, "Secure Boot", In_S, 8);
      CuBit.UI.Widgets.Radio_Button
        (C, UI, Controls, CTRL_SB_LOCAL_CA,
         (x => In_S.x, y => In_S.y, w => In_S.w, h => 22),
         Damage, Colors, M.Secure_Boot_Name (M.Local_Personal_CA), 1, SB_V, Res);
      CuBit.UI.Widgets.Radio_Button
        (C, UI, Controls, CTRL_SB_STANDARD,
         (x => In_S.x, y => In_S.y + 24, w => In_S.w, h => 22),
         Damage, Colors, M.Secure_Boot_Name (M.Standard_Boot), 0, SB_V, Res);
      if SB_V <= M.Secure_Boot_Policy'Pos (M.Secure_Boot_Policy'Last) then
         State.Secure_Boot := M.Secure_Boot_Policy'Val (SB_V);
      end if;

      CuBit.UI.Widgets.Checkbox
        (C, UI, Controls, CTRL_SB_FW_UI,
         (x => In_S.x, y => In_S.y + 50, w => In_S.w, h => 24),
         Damage, Colors, State.Boot_To_Firmware, Res,
         enabled => State.Secure_Boot = M.Local_Personal_CA,
         label => "Restart into UEFI Setup (BIOS) on first boot to clear Secure Boot keys");

      --  Sunken walkthrough & safety-guarantee callout
      declare
         Box_Y : constant Natural := In_S.y + 78;
         Box_H : constant Natural := (if In_S.h > 80 then In_S.h - 80 else 92);
         Box_R : constant CuBit.UI.Rect := (x => In_S.x, y => Box_Y, w => In_S.w, h => Box_H);
      begin
         Draw_Sunken_Box (C, Box_R, Colors, Colors.panel);
         CuBit.UI.Widgets.Label
           (C, (x => Box_R.x + 10, y => Box_R.y + 6, w => Box_R.w - 20, h => 20),
            Colors, "How Personal Secure Boot works:", muted => False);
         CuBit.UI.Widgets.Label
           (C, (x => Box_R.x + 10, y => Box_R.y + 26, w => Box_R.w - 20, h => 20),
            Colors, "1. Reboots once into UEFI Setup so you can clear existing Secure Boot keys.", muted => True);
         CuBit.UI.Widgets.Label
           (C, (x => Box_R.x + 10, y => Box_R.y + 46, w => Box_R.w - 20, h => 20),
            Colors, "2. On the next start, CuBit Boot enrolls your local keys automatically.", muted => True);
         CuBit.UI.Widgets.Label
           (C, (x => Box_R.x + 10, y => Box_R.y + 66, w => Box_R.w - 20, h => 20),
            Colors, "3. You can restore factory keys from UEFI Setup at any time.", muted => True);
      end;
   end Render_Step_Boot;

   procedure Render_Step_Review
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Damage : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      Gap     : constant Natural := 10;
      Conf_H  : constant Natural := 94;
      Sum_H   : constant Natural := (if Area.h > Conf_H + Gap then Area.h - Conf_H - Gap else 200);
      Sum_R   : constant CuBit.UI.Rect := (x => Area.x, y => Area.y, w => Area.w, h => Sum_H);
      Conf_R  : constant CuBit.UI.Rect := (x => Area.x, y => Area.y + Sum_H + Gap, w => Area.w, h => Conf_H);
      In_S, In_C : CuBit.UI.Rect;
      Y       : Natural;
      Res     : CuBit.UI.Widget_Result;

      procedure Row (K, V : String) is
      begin
         if Y + 22 <= In_S.y + In_S.h then
            CuBit.UI.Widgets.Key_Value (C, (x => In_S.x, y => Y, w => In_S.w, h => 22), Colors, K, V);
            Y := Y + 24;
         end if;
      end Row;
   begin
      CuBit.UI.Widgets.Group_Box (C, Sum_R, Colors, "Installation Summary", In_S, 10);
      Y := In_S.y;
      Row ("Region & Input", Short_Language (State.Language) & "  |  " & Short_Keyboard (State.Keyboard) & "  |  " & Short_Timezone (State.Timezone));
      Row ("Machine Profile", M.Profile_Name (State.Profile));
      Row ("Vault Seed",
           (if State.Vault_Setup_Enabled and then State.Mode = M.Fresh_Install
            then "Pre-seeded CBVT v2 (Passphrase + 256-bit Recovery Kit)"
            else "Deferred to first boot"));
      if State.Num_Disks > 0 then
         declare
            D      : M.Disk_Entry renames State.Disks (State.Selected_Disk);
            Model  : constant String := Identity_Str (D.Info.Identity.Model);
            Serial : constant String := Identity_Str (D.Info.Identity.Serial);
         begin
            Row ("Target Disk", "Disk #" & U64_Str (Unsigned_64 (D.Ordinal)) & " - "
                 & (if Model'Length > 0 then Model else "Internal Storage")
                 & " (" & Format_Size (M.Disk_Size_MiB (D.Info.Blocks, D.Info.Block_Size)) & ")");
            Row ("Identity Proof", (if Serial'Length > 0 then "Hardware Serial " & Serial else "Model & geometry")
                 & " (" & U64_Str (Unsigned_64 (D.Info.Block_Size)) & "-byte sectors)");
         end;
      else
         Row ("Target Disk", "(None selected)");
      end if;
      Row ("Disk Layout",
           (if State.Mode = M.In_Place_Update
            then "In-Place USB Update (Existing GPT & User Data Preserved; ESP Updated)"
            else "GPT + " & U64_Str (Unsigned_64 (M.ESP_Size_MiB (State.ESP))) & " MiB FAT32 ESP + ext2 Storehouse"));
      Row ("Bootloader", "cubit-boot - " & M.Splash_Name (State.Splash));
      Row ("Secure Boot",
           M.Secure_Boot_Name (State.Secure_Boot)
           & (if State.Secure_Boot = M.Local_Personal_CA and then State.Boot_To_Firmware
              then " + Boot to UEFI Setup" else ""));
      Row ("Install Source", SOURCE_PAYLOAD);

      if Y + 32 <= In_S.y + In_S.h then
         Render_Partition_Bar (C, (x => In_S.x, y => Y + 4, w => In_S.w, h => 28), Colors);
      end if;

      CuBit.UI.Widgets.Group_Box (C, Conf_R, Colors, "Confirm", In_C, 8);
      CuBit.UI.Widgets.Checkbox
        (C, UI, Controls, CTRL_CONFIRM,
         (x => In_C.x, y => In_C.y + 6, w => In_C.w, h => 24),
         Damage, Colors, State.Confirm_Erase, Res,
         enabled => State.Installer_Online and then State.Num_Disks > 0,
         label => (if State.Mode = M.In_Place_Update
                   then "I confirm updating the selected CuBitOS disk in-place (Partition 2 user data preserved)."
                   else "I understand all existing data on the selected target disk will be permanently erased."));
      CuBit.UI.Widgets.Label
        (C, (x => In_C.x + 26, y => In_C.y + 30, w => In_C.w - 28, h => 20),
         Colors,
         (if State.Installer_Online and then State.Num_Disks > 0
          then "Press Space or click the checkbox above to arm the Install CuBitOS button."
          else "Preview mode: start installer.svc from a live install medium to write to disk."),
         muted => True);
   end Render_Step_Review;

   procedure Render_Step_Installing
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      In_P : CuBit.UI.Rect;
      Pct  : constant Natural := M.Progress_Percent (Progress);
      Y    : Natural;
   begin
      CuBit.UI.Widgets.Group_Box (C, Area, Colors, "Installing CuBitOS to Disk", In_P, 10);
      CuBit.UI.Widgets.Label
        (C, (x => In_P.x, y => In_P.y, w => In_P.w, h => 24),
         Colors, "Current step: " & M.Install_Step_Label (Progress.Step));

      declare
         Bar_R   : constant CuBit.UI.Rect := (x => In_P.x, y => In_P.y + 28, w => In_P.w, h => 24);
         Inner_W : constant Natural := (if Bar_R.w > 4 then Bar_R.w - 4 else 1);
         Fill_W  : constant Natural := (Inner_W * Natural'Min (Pct, 100)) / 100;
         Pct_S   : constant String := U64_Str (Unsigned_64 (Pct)) & "%";
         Pct_W   : constant Natural := CuBit.UI.UI_Text_Width (Pct_S);
      begin
         Draw_Sunken_Box (C, Bar_R, Colors, Colors.panel);
         if Fill_W > 0 then
            CuBit.UI.Fill_Vertical_Gradient
              (C, (x => Bar_R.x + 2, y => Bar_R.y + 2, w => Fill_W, h => Bar_R.h - 4),
               COLOR_ESP_TOP, COLOR_ESP_BOT);
            CuBit.UI.Stroke_Rect
              (C, (x => Bar_R.x + 2, y => Bar_R.y + 2, w => Fill_W, h => Bar_R.h - 4),
               Colors.highlight, Colors.darkShadow);
         end if;
         CuBit.UI.Draw_UI_Text_Transparent
           (C, Bar_R.x + (Bar_R.w - Pct_W) / 2, Bar_R.y + 3, Pct_S,
            (if Fill_W >= (Inner_W / 2) then COLOR_WHITE else Colors.text));
      end;

      CuBit.UI.Widgets.Key_Value
        (C, (x => In_P.x, y => In_P.y + 60, w => In_P.w, h => 22),
         Colors, "Files Staged",
         U64_Str (Progress.Files_Done) & " / " & U64_Str (Progress.Files)
         & "  (" & Format_Size (Progress.Bytes_Done / (1024 * 1024))
         & " / " & Format_Size (Progress.Bytes / (1024 * 1024)) & ")");

      Y := In_P.y + 88;
      for Step in IP.Install_Step loop
         if Y + 22 <= In_P.y + In_P.h then
            declare
               Icon_Size : constant Natural := 18;
               Icon_R    : constant CuBit.UI.Rect :=
                 (x => In_P.x + 8, y => Y + 2, w => Icon_Size, h => Icon_Size);
               Label_X   : constant Natural := In_P.x + 8 + Icon_Size + 8;
               Label_W   : constant Natural := (if In_P.w > 42 then In_P.w - 42 else 100);
               Is_Done   : constant Boolean :=
                 Step < Progress.Step
                 or else (Step = Progress.Step
                          and then Progress.State = IP.Finished
                          and then Progress.Outcome = IP.Installed);
               Is_Failed : constant Boolean :=
                 Step = Progress.Step
                 and then Progress.State = IP.Finished
                 and then Progress.Outcome /= IP.Installed;
               Is_Active : constant Boolean :=
                 Step = Progress.Step and then not Is_Done and then not Is_Failed;
            begin
               if Icons_Loaded then
                  if Is_Done and then Icons.Is_Loaded (Icon_Done) then
                     Icons.Draw_Icon (C, Icon_R, Icon_Done);
                  elsif Is_Failed and then Icons.Is_Loaded (Icon_Failed) then
                     Icons.Draw_Icon (C, Icon_R, Icon_Failed);
                  elsif Is_Active and then Icons.Is_Loaded (Icon_Active) then
                     Icons.Draw_Icon (C, Icon_R, Icon_Active);
                  elsif Icons.Is_Loaded (Icon_Pending) then
                     Icons.Draw_Icon (C, Icon_R, Icon_Pending);
                  end if;
               end if;
               CuBit.UI.Widgets.Label
                 (C, (x => Label_X, y => Y + 1, w => Label_W, h => 20),
                  Colors, M.Install_Step_Label (Step),
                  muted => Step > Progress.Step);
            end;
            Y := Y + 22;
         end if;
      end loop;
   end Render_Step_Installing;

   procedure Render_Step_Complete
     (C      : CuBit.UI.Canvas;
      Area   : CuBit.UI.Rect;
      Colors : CuBit.UI.Theme)
   is
      In_C : CuBit.UI.Rect;
      Y    : Natural;
   begin
      CuBit.UI.Widgets.Group_Box (C, Area, Colors, "Installation Result", In_C, 12);
      Y := In_C.y;
      if State.Install_Succeeded then
         if Icons_Loaded and then Icons.Is_Loaded (Icon_Result_Done) then
            Icons.Draw_Icon (C, (x => In_C.x, y => Y + 1, w => 24, h => 24), Icon_Result_Done);
            CuBit.UI.Widgets.Badge
              (C, (x => In_C.x + 32, y => Y, w => 180, h => 26),
               Colors, "Installed Cleanly", CuBit.UI.Widgets.Badge_Good);
         else
            CuBit.UI.Widgets.Badge
              (C, (x => In_C.x, y => Y, w => 180, h => 26),
               Colors, "Installed Cleanly", CuBit.UI.Widgets.Badge_Good);
         end if;
         Y := Y + 36;
         CuBit.UI.Widgets.Label
           (C, (x => In_C.x, y => Y, w => In_C.w, h => 24),
            Colors, "CuBitOS System Snapshot 1 and cubit-boot have been written and verified.");
         Y := Y + 30;
         CuBit.UI.Widgets.Key_Value
           (C, (x => In_C.x, y => Y, w => In_C.w, h => 22),
            Colors, "Disk Proof",
            (if Progress.Proof = IP.Serial_Number then "Hardware Serial Number" else "Model & Geometry"));
         Y := Y + 32;

         CuBit.UI.Widgets.Label
           (C, (x => In_C.x, y => Y, w => In_C.w, h => 22),
            Colors, "Next Steps:", muted => False);
         Y := Y + 26;
         CuBit.UI.Widgets.Label
           (C, (x => In_C.x + 8, y => Y, w => In_C.w - 16, h => 22),
            Colors, "1. Open Apps -> Restart... (or Shut Down) and unplug the USB install medium.", muted => True);
         Y := Y + 24;
         if State.Secure_Boot = M.Local_Personal_CA then
            CuBit.UI.Widgets.Label
              (C, (x => In_C.x + 8, y => Y, w => In_C.w - 16, h => 22),
               Colors,
               (if State.Boot_To_Firmware
                then "2. On first boot, cubit-boot restarts straight into UEFI Setup -> Clear Secure Boot Keys."
                else "2. Optional Secure Boot: enter UEFI Setup -> Clear Secure Boot Keys (Setup Mode)."),
               muted => True);
            Y := Y + 24;
            CuBit.UI.Widgets.Label
              (C, (x => In_C.x + 8, y => Y, w => In_C.w - 16, h => 22),
               Colors, "3. Save & Exit: cubit-boot enrolls your CuBit CA and reboots with Secure Boot ON.", muted => True);
         else
            CuBit.UI.Widgets.Label
              (C, (x => In_C.x + 8, y => Y, w => In_C.w - 16, h => 22),
               Colors, "2. Your system will boot directly into CuBitOS Snapshot 1 via cubit-boot.", muted => True);
         end if;
      else
         if Icons_Loaded and then Icons.Is_Loaded (Icon_Result_Fail) then
            Icons.Draw_Icon (C, (x => In_C.x, y => Y + 1, w => 24, h => 24), Icon_Result_Fail);
            CuBit.UI.Widgets.Badge
              (C, (x => In_C.x + 32, y => Y, w => 180, h => 26),
               Colors, "Install Failed", CuBit.UI.Widgets.Badge_Danger);
         else
            CuBit.UI.Widgets.Badge
              (C, (x => In_C.x, y => Y, w => 180, h => 26),
               Colors, "Install Failed", CuBit.UI.Widgets.Badge_Danger);
         end if;
         Y := Y + 36;
         CuBit.UI.Widgets.Key_Value
           (C, (x => In_C.x, y => Y, w => In_C.w, h => 24),
            Colors, "Reason", M.Outcome_Label (Progress.Outcome));
         Y := Y + 28;
         CuBit.UI.Widgets.Key_Value
           (C, (x => In_C.x, y => Y, w => In_C.w, h => 24),
            Colors, "Last Step", M.Install_Step_Label (Progress.Step));
      end if;
   end Render_Step_Complete;

   ---------------------------------------------------------------------------
   --  Main Render & Event Loop (CuBit.UI.App)
   ---------------------------------------------------------------------------

   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      Colors    : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Full      : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      C         : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Repair_Clip (CuBit.UI.App.Canvas (Win_Arg), Damage);

      Pad       : constant Natural := CuBit.UI_Metrics.Space_M;
      Toolbar_H : constant Natural := 40;
      Footer_H  : constant Natural := 42;
      Status_H  : constant Natural := CuBit.UI_Metrics.Compact_Row_Height;
      Rail_W    : constant Natural := 222;

      Toolbar_R : constant CuBit.UI.Rect := (x => 0, y => 0, w => Full.w, h => Toolbar_H);
      Status_R  : constant CuBit.UI.Rect :=
        (x => 0, y => (if Full.h > Status_H then Full.h - Status_H else 0), w => Full.w, h => Status_H);
      Footer_Y  : constant Natural :=
        (if Status_R.y > Footer_H then Status_R.y - Footer_H else Toolbar_H);
      Body_Y    : constant Natural := Toolbar_H + Pad;
      Body_H    : constant Natural :=
        (if Footer_Y > Body_Y + Pad then Footer_Y - Body_Y - Pad else 200);
      Rail_R    : constant CuBit.UI.Rect := (x => Pad, y => Body_Y, w => Rail_W, h => Body_H);
      Main_X    : constant Natural := Pad + Rail_W + Pad;
      Main_W    : constant Natural := (if Full.w > Main_X + Pad then Full.w - Main_X - Pad else 300);
      Sub_H     : constant Natural := 22;
      Main_R    : constant CuBit.UI.Rect :=
        (x => Main_X, y => Body_Y + Sub_H + 4, w => Main_W,
         h => (if Body_H > Sub_H + 4 then Body_H - Sub_H - 4 else 180));
      Res       : CuBit.UI.Widget_Result;
   begin
      CuBit.UI.State.Begin_Frame (UI);
      CuBit.UI.Controls.Clear (Controls);
      CuBit.UI.Fill_Rect (C, Full, Colors.face);

      --  1. Top Toolbar with status badge, separator, step title, and step counter pill
      CuBit.UI.Widgets.Toolbar (C, Toolbar_R, Colors);
      declare
         B_Label : constant String :=
           (if State.Step = M.Step_Installing then "Installing..."
            elsif State.Step = M.Step_Complete and then State.Install_Succeeded then "Installed"
            elsif State.Step = M.Step_Complete then "Install Failed"
            elsif State.Installer_Online then "Installer Ready"
            else "Preview Mode");
         B_Style : constant CuBit.UI.Widgets.Badge_Style :=
           (if State.Step = M.Step_Complete and then not State.Install_Succeeded then CuBit.UI.Widgets.Badge_Danger
            elsif State.Installer_Online or else State.Install_Succeeded then CuBit.UI.Widgets.Badge_Good
            else CuBit.UI.Widgets.Badge_Neutral);
         B_W     : constant Natural := Natural'Max (116, CuBit.UI.UI_Text_Width (B_Label) + 20);
         Step_S  : constant String := "Step " & Step_Num_Str (State.Step) & " of 8";
         Step_W  : constant Natural := Natural'Max (92, CuBit.UI.UI_Text_Width (Step_S) + 20);
         Step_X  : constant Natural := (if Full.w > Pad + Step_W then Full.w - Pad - Step_W else Pad);
         Sep_X   : constant Natural := Pad + B_W + 10;
         Title_X : constant Natural := Sep_X + 12;
         Title_W : constant Natural := (if Step_X > Title_X + 10 then Step_X - Title_X - 10 else 120);
      begin
         CuBit.UI.Widgets.Badge (C, (x => Pad, y => 8, w => B_W, h => 24), Colors, B_Label, B_Style);
         CuBit.UI.Widgets.Toolbar_Separator (C, (x => Sep_X, y => 6, w => 2, h => 28), Colors);
         CuBit.UI.Widgets.Label
           (C, (x => Title_X, y => 9, w => Title_W, h => 22),
            Colors, M.Step_Title (State.Step));
         CuBit.UI.Widgets.Badge (C, (x => Step_X, y => 8, w => Step_W, h => 24), Colors, Step_S, CuBit.UI.Widgets.Badge_Neutral);
      end;

      --  2. Left Step Rail + Right Subtitle & Content Pane
      Render_Step_Rail (C, Rail_R, Colors);
      CuBit.UI.Widgets.Label
        (C, (x => Main_X + 2, y => Body_Y, w => Main_W - 4, h => Sub_H),
         Colors, Step_Subtitle (State.Step), muted => True);

      --  Pass Full (not partial repair Damage!) as each control's actionDamage
      --  so partial hover/click repaints never intersect away sibling controls
      --  from Controls and every selection updates the left-rail summary card.
      case State.Step is
         when M.Step_Region     => Render_Step_Region (C, Main_R, Full, Colors);
         when M.Step_Profile    => Render_Step_Profile (C, Main_R, Full, Colors);
         when M.Step_Security   => Render_Step_Security (C, Main_R, Full, Colors);
         when M.Step_Disk       => Render_Step_Disk (C, Main_R, Full, Colors);
         when M.Step_Boot       => Render_Step_Boot (C, Main_R, Full, Colors);
         when M.Step_Review     => Render_Step_Review (C, Main_R, Full, Colors);
         when M.Step_Installing => Render_Step_Installing (C, Main_R, Colors);
         when M.Step_Complete   => Render_Step_Complete (C, Main_R, Colors);
      end case;

      --  3. Bottom Navigation Bar (Back / Next / Install / Close)
      declare
         Btn_H      : constant Natural := 30;
         Btn_Y      : constant Natural := Footer_Y + 6;
         Next_Label : constant String :=
           (case State.Step is
               when M.Step_Review     => "Install CuBitOS",
               when M.Step_Complete   => "Close",
               when M.Step_Installing => "Installing...",
               when others            => "Next");
         Enter_Hint : constant Keys.Chord := (Pressed => Keys.Enter, others => <>);
         Back_Hint  : constant Keys.Chord := (Pressed => Keys.Backspace, others => <>);
         Next_W     : constant Natural := CuBit.UI.Widgets.Button_Width (Next_Label, Enter_Hint);
         Back_W     : constant Natural := CuBit.UI.Widgets.Button_Width ("Back", Back_Hint);
         Next_X     : constant Natural := (if Full.w > Pad + Next_W then Full.w - Pad - Next_W else Pad);
         Back_X     : constant Natural := (if Next_X > Back_W + 10 then Next_X - Back_W - 10 else Pad);
      begin
         if M.Can_Go_Back (State) then
            CuBit.UI.Widgets.Button
              (C, UI, Controls, CTRL_BACK,
               (x => Back_X, y => Btn_Y, w => Back_W, h => Btn_H),
               Full, Colors, "Back", Res, retainedInput => True, hint => Back_Hint);
         elsif State.Step in M.Step_Region .. M.Step_Review then
            CuBit.UI.Widgets.Disabled_Button
              (C, (x => Back_X, y => Btn_Y, w => Back_W, h => Btn_H), Colors, "Back");
         end if;

         if State.Step = M.Step_Complete or else M.Can_Advance (State) then
            CuBit.UI.Widgets.Button
              (C, UI, Controls, CTRL_NEXT,
               (x => Next_X, y => Btn_Y, w => Next_W, h => Btn_H),
               Full, Colors, Next_Label, Res,
               retainedInput => True,
               hint  => Enter_Hint,
               shade => (if State.Step = M.Step_Review
                         then CuBit.UI.Keycaps.Danger
                         else CuBit.UI.Keycaps.Accent));
         else
            CuBit.UI.Widgets.Disabled_Button
              (C, (x => Next_X, y => Btn_Y, w => Next_W, h => Btn_H), Colors, Next_Label);
         end if;
      end;

      --  4. Status Bar
      CuBit.UI.Draw_Status_Parts
        (C, Status_R, Colors,
         left  => Status_Text,
         right => "");

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   procedure Do_Primary_Action (Running : in out Boolean) is
   begin
      if State.Step = M.Step_Complete then
         Running := False;
      elsif M.Can_Advance (State) then
         if State.Step = M.Step_Review then
            M.Advance (State);
            Start_Pending := True;
         else
            M.Advance (State);
            if State.Step = M.Step_Disk and then State.Num_Disks = 0 then
               Scan_Disks;
            end if;
         end if;
      end if;
   end Do_Primary_Action;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      X, Y : Natural;
      Hit  : CuBit.UI.Controls.Control_ID;
   begin
      if Event.kind = CuBit.UI.App.INPUT_TEXT
        and then State.Step = M.Step_Security
        and then State.Vault_Setup_Enabled
      then
         if Event.payload0 in 32 .. 126 then
            declare
               Ch      : constant String (1 .. 1) := [1 => Character'Val (Event.payload0)];
               Changed : Boolean := False;
            begin
               if Sec_Focus = 1 then
                  Pass_Edits.Insert (Pass_Input, Ch, Changed);
               else
                  Pass_Edits.Insert (Confirm_Input, Ch, Changed);
               end if;
               if Changed then
                  Refresh_Passphrase_Validity;
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
            Changed : Boolean := False;
         begin
            case Pressed is
               when Keys.Tab =>
                  if State.Step = M.Step_Security and then State.Vault_Setup_Enabled then
                     Sec_Focus := (if Sec_Focus = 1 then 2 else 1);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               when Keys.Escape =>
                  if State.Step /= M.Step_Installing then
                     Wipe_Vault_Inputs;
                     Running := False;
                  end if;
               when Keys.Enter =>
                  Do_Primary_Action (Running);
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               when Keys.Backspace =>
                  if State.Step = M.Step_Security and then State.Vault_Setup_Enabled then
                     if Sec_Focus = 1 then
                        Pass_Edits.Backspace (Pass_Input, Changed);
                     else
                        Pass_Edits.Backspace (Confirm_Input, Changed);
                     end if;
                     Refresh_Passphrase_Validity;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif M.Can_Go_Back (State) then
                     M.Go_Back (State);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               when Keys.Up =>
                  if State.Step = M.Step_Profile
                    and then State.Profile > IP.Machine_Profile'First
                  then
                     State.Profile := IP.Machine_Profile'Pred (State.Profile);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif State.Step = M.Step_Disk and then State.Num_Disks > 0
                    and then State.Selected_Disk > 1
                  then
                     M.Select_Disk (State, State.Selected_Disk - 1);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif State.Step = M.Step_Region and then State.Timezone > M.Timezone_Index'First then
                     State.Timezone := State.Timezone - 1;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               when Keys.Down =>
                  if State.Step = M.Step_Profile
                    and then State.Profile < IP.Machine_Profile'Last
                  then
                     State.Profile := IP.Machine_Profile'Succ (State.Profile);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif State.Step = M.Step_Disk and then State.Num_Disks > 0
                    and then State.Selected_Disk < State.Num_Disks
                  then
                     M.Select_Disk (State, State.Selected_Disk + 1);
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif State.Step = M.Step_Region and then State.Timezone < M.Timezone_Index'Last then
                     State.Timezone := State.Timezone + 1;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               when Keys.Space =>
                  if State.Step = M.Step_Boot
                    and then State.Secure_Boot = M.Local_Personal_CA
                  then
                     State.Boot_To_Firmware := not State.Boot_To_Firmware;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  elsif State.Step = M.Step_Review and then State.Installer_Online
                    and then State.Num_Disks > 0
                  then
                     State.Confirm_Erase := not State.Confirm_Erase;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               when Keys.F5 =>
                  if State.Step /= M.Step_Installing then
                     Scan_Disks;
                     Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
                  end if;
               when others =>
                  null;
            end case;
         end;

      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);

      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := Natural (Event.payload0 and 16#FFFF_FFFF#);
         Y := Natural (Shift_Right (Event.payload0, 32));
         Hit := CuBit.UI.Controls.Hit (Controls, X, Y);
         if Hit = CTRL_NEXT and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Do_Primary_Action (Running);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit = CTRL_BACK and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            M.Go_Back (State);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit = CTRL_RESCAN and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Scan_Disks;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit = CTRL_SEC_PASS1 then
            Sec_Focus := 1;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit = CTRL_SEC_PASS2 then
            Sec_Focus := 2;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         elsif Hit = CTRL_SEC_REGEN and then CuBit.UI.Controls.Take_Activated (Controls, Hit) then
            Regenerate_Recovery_Kit;
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
     (if Start_Pending then 1
      elsif State.Step = M.Step_Installing then Next_Poll_Ms
      else 0);

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Start_Pending then
         Start_Pending := False;
         Launch_Install;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      elsif State.Step = M.Step_Installing and then Now_Ms >= Next_Poll_Ms then
         Poll_Install_Status;
         Next_Poll_Ms := Now_Ms + POLL_INTERVAL_MS;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("install-app: starting CuBitOS Installer Wizard" & LF);
   if Startup.Logstore.Present then
      CuBit.Logging.Announce ("install-app: started", Announced, Startup.Logstore.Value);
   end if;

   CuBit.Memory_Loans.Create_Mapped (1, IP_Loan, Loan_Ready);
   declare
      Init_OK : Boolean;
   begin
      Pass_Edits.Initialize (Pass_Input, "", Init_OK, Kind => Pass_Edits.Sensitive);
      Pass_Edits.Initialize (Confirm_Input, "", Init_OK, Kind => Pass_Edits.Sensitive);
   end;
   Regenerate_Recovery_Kit;
   Load_Status_Icons;
   Scan_Disks;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      title            => "Install CuBitOS",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   debugPrint ("install-app: native window ready" & LF);
   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
