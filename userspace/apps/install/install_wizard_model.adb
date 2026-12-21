------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Install_Wizard_Model with SPARK_Mode is

   use type IP.Install_State;
   use type IP.Install_Step;
   use type IP.Install_Outcome;

   function Step_Title (Step : Wizard_Step) return String is
     (case Step is
         when Step_Region     => "Region, Language & Keyboard",
         when Step_Profile    => "Machine Profile & Trust Zones",
         when Step_Security   => "Vault Passphrase & Recovery Kit",
         when Step_Disk       => "Target Disk & Partition Layout",
         when Step_Boot       => "Bootloader & Secure Boot Setup",
         when Step_Review     => "Review & Confirm Installation",
         when Step_Installing => "Installing CuBitOS",
         when Step_Complete   => "Installation Complete");

   function Step_Short_Label (Step : Wizard_Step) return String is
     (case Step is
         when Step_Region     => "1. Region & Keyboard",
         when Step_Profile    => "2. Machine Profile",
         when Step_Security   => "3. Vault Security",
         when Step_Disk       => "4. Disk & Layout",
         when Step_Boot       => "5. Boot & Security",
         when Step_Review     => "6. Review & Confirm",
         when Step_Installing => "7. Installing",
         when Step_Complete   => "8. Complete");

   function Locale_Of (Idx : Language_Index) return CuBit.Locale.Locale_ID is
     (CuBit.Locale.Locale_ID'Val (Idx - 1));

   function Keyboard_Of (Idx : Keyboard_Index) return CuBit.Locale.Keyboard_Layout is
     (CuBit.Locale.Keyboard_Layout'Val (Idx - 1));

   function Language_Name (Idx : Language_Index) return String is
     (CuBit.Locale.Display_Name (Locale_Of (Idx)));

   function Locale_Tag (Idx : Language_Index) return String is
     (CuBit.Locale.Tag (Locale_Of (Idx)));

   function Default_Keyboard_Index (Idx : Language_Index) return Keyboard_Index is
     (Keyboard_Index (CuBit.Locale.Keyboard_Layout'Pos
        (CuBit.Locale.Default_Keyboard_Of (Locale_Of (Idx))) + 1));

   function Keyboard_Name (Idx : Keyboard_Index) return String is
     (CuBit.Locale.Keyboard_Name (Keyboard_Of (Idx)));

   function Keyboard_Tag (Idx : Keyboard_Index) return String is
     (CuBit.Locale.Keyboard_Tag (Keyboard_Of (Idx)));

   function Timezone_Name (Idx : Timezone_Index) return String is
     (case Idx is
         when 1 => "America/Denver (MST/MDT)",
         when 2 => "America/New_York (EST/EDT)",
         when 3 => "America/Chicago (CST/CDT)",
         when 4 => "America/Los_Angeles (PST/PDT)",
         when 5 => "UTC (Coordinated Universal Time)",
         when 6 => "Europe/London (GMT/BST)",
         when 7 => "Europe/Berlin (CET/CEST)",
         when 8 => "Asia/Tokyo (JST)");

   function Timezone_IANA (Idx : Timezone_Index) return String is
     (case Idx is
         when 1 => "America/Denver",
         when 2 => "America/New_York",
         when 3 => "America/Chicago",
         when 4 => "America/Los_Angeles",
         when 5 => "UTC",
         when 6 => "Europe/London",
         when 7 => "Europe/Berlin",
         when 8 => "Asia/Tokyo");

   function Profile_Name (P : IP.Machine_Profile) return String is
     (case P is
         when IP.Profile_Personal    => "Personal Computer (Home Zone)",
         when IP.Profile_Family      => "Family Computer (Parent + Member + Guest)",
         when IP.Profile_Workstation => "Hardened Workstation (Personal + Work + HW-Key Admin)",
         when IP.Profile_Server      => "Homelab / Server (Owner + Headless Services)");

   function Profile_Summary (P : IP.Machine_Profile) return String is
     (case P is
         when IP.Profile_Personal    =>
           "Single-owner laptop or desktop with a quiet Home zone, automatic app sandboxes, and full child-zone creation.",
         when IP.Profile_Family      =>
           "Owner-managed Parent zone plus separate Member and ephemeral shielded Guest zones with strict folder isolation.",
         when IP.Profile_Workstation =>
           "Everyday Personal zone, hardware-shielded Work zone, and a Hardware-Key-gated Admin zone for system changes.",
         when IP.Profile_Server      =>
           "Owner zone with delegated inbound port ranges and a headless Autonomous Agent zone for background services.");

   function Mode_Name (M : Install_Mode) return String is
     (case M is
         when Fresh_Install   => "Fresh Install (Erase Disk: GPT + ESP + Storehouse)",
         when In_Place_Update => "In-Place USB Snapshot Update (Preserves User Data)");

   function Splash_Name (M : Boot_Splash_Mode) return String is
     (case M is
         when Seamless_BGRT    => "Seamless OEM + CuBit Spinner (Esc for menu)",
         when Always_Show_Menu => "Always Show System Snapshot Picker (5s)");

   function Secure_Boot_Name (P : Secure_Boot_Policy) return String is
     (case P is
         when Standard_Boot     => "Standard UEFI Boot (Secure Boot disabled)",
         when Local_Personal_CA => "Personal Local CuBit CA (Preserves Microsoft CAs)");

   function ESP_Size_MiB (Preset : ESP_Preset) return IP.ESP_MiB is
     (case Preset is
         when ESP_260_MiB  => 260,
         when ESP_512_MiB  => 512,
         when ESP_1024_MiB => 1024);

   function Install_Step_Label (Step : IP.Install_Step) return String is
     (case Step is
         when IP.Checking           => "Checking target disk & payload",
         when IP.Partitioning       => "Writing GPT partition table",
         when IP.Formatting_Root    => "Formatting ext2 Storehouse root",
         when IP.Filling_Storehouse => "Copying signed packages into Storehouse",
         when IP.Writing_Generation => "Recording System Snapshot 1",
         when IP.Verifying_Root     => "Verifying root filesystem & digests",
         when IP.Writing_ESP        => "Installing cubit-boot & compressed ESP",
         when IP.Verifying_ESP      => "Verifying EFI System Partition",
         when IP.Making_Bootable    => "Activating UEFI boot sector",
         when IP.Flushing           => "Flushing disk write caches",
         when IP.Done               => "Completed");

   function Outcome_Label (Outcome : IP.Install_Outcome) return String is
     (case Outcome is
         when IP.Installed              => "Installed cleanly",
         when IP.No_Such_Disk           => "Target disk disappeared",
         when IP.Disk_Unidentified      => "Disk identity unavailable",
         when IP.Confirmation_Mismatch  => "Disk identity confirmation mismatch",
         when IP.Disk_Too_Small         => "Target disk is too small",
         when IP.Unsupported_Block_Size => "Unsupported disk sector size",
         when IP.Source_Unreadable      => "Install payload unreadable (see installer log for path)",
         when IP.Payload_Too_Large      => "Payload exceeds partition budget",
         when IP.Files_Do_Not_Fit       => "Files do not fit on target volume",
         when IP.Device_Failed          => "Block device I/O error",
         when IP.Random_Unavailable     => "Hardware entropy unavailable",
         when IP.Bad_Request            => "Invalid install request",
         when IP.Verify_Failed          => "Read-back verification failed",
         when IP.Device_Timed_Out       => "Block device timed out",
         when IP.Source_Timed_Out       => "Payload read timed out",
         when IP.Source_Changed         => "Payload digest mismatch (source changed)",
         when IP.Not_Existing_Install   => "Target disk does not contain an existing CuBitOS install");

   function Disk_Size_MiB (Blocks : Unsigned_64; Block_Size : Unsigned_32) return Unsigned_64 is
      MiB : constant Unsigned_64 := 1024 * 1024;
   begin
      if Block_Size = 0 then
         return 0;
      end if;
      --  Divide before multiplying when Blocks is huge to prevent overflow.
      if Blocks >= MiB then
         return (Blocks / MiB) * Unsigned_64 (Block_Size);
      else
         return (Blocks * Unsigned_64 (Block_Size)) / MiB;
      end if;
   end Disk_Size_MiB;

   procedure Select_Disk (S : in out Wizard_State; Idx : Disk_Index) is
   begin
      if Idx /= S.Selected_Disk then
         S.Confirm_Erase := False;
      end if;
      S.Selected_Disk := Idx;
   end Select_Disk;

   procedure Advance (S : in out Wizard_State) is
   begin
      if not Can_Advance (S) then
         return;
      end if;
      case S.Step is
         when Step_Region =>
            S.Step := Step_Profile;
         when Step_Profile =>
            S.Step := Step_Security;
         when Step_Security =>
            S.Step := Step_Disk;
         when Step_Disk =>
            S.Step := Step_Boot;
         when Step_Boot =>
            S.Step := Step_Review;
         when Step_Review =>
            S.Step := Step_Installing;
         when Step_Installing | Step_Complete =>
            null;
      end case;
   end Advance;

   procedure Go_Back (S : in out Wizard_State) is
   begin
      if not Can_Go_Back (S) then
         return;
      end if;
      case S.Step is
         when Step_Profile =>
            S.Step := Step_Region;
         when Step_Security =>
            S.Step := Step_Profile;
         when Step_Disk =>
            S.Step := Step_Security;
         when Step_Boot =>
            S.Step := Step_Disk;
         when Step_Review =>
            S.Confirm_Erase := False;
            S.Step := Step_Boot;
         when Step_Region | Step_Installing | Step_Complete =>
            null;
      end case;
   end Go_Back;

   procedure Mark_Finished (S : in out Wizard_State; Succeeded : Boolean) is
   begin
      S.Install_Succeeded := Succeeded;
      S.Step := Step_Complete;
   end Mark_Finished;

   function Progress_Percent (P : IP.Install_Progress) return Natural is
      Base : Natural;
      Frac : Unsigned_64;
   begin
      if P.State = IP.Idle then
         return 0;
      elsif P.State = IP.Finished then
         return (if P.Outcome = IP.Installed then 100 else 0);
      end if;

      case P.Step is
         when IP.Checking           => Base := 4;
         when IP.Partitioning       => Base := 10;
         when IP.Formatting_Root    =>
            if P.Bytes > 0 then
               Frac := Unsigned_64'Min (P.Bytes_Done, P.Bytes);
               if Frac >= P.Bytes then
                  return 20;
               else
                  return Natural'Min (20, 12 + Natural (Unsigned_64'Min (8, Frac / (P.Bytes / 8 + 1))));
               end if;
            end if;
            Base := 15;
         when IP.Filling_Storehouse =>
            if P.Bytes > 0 then
               Frac := Unsigned_64'Min (P.Bytes_Done, P.Bytes);
               --  Scale Filling_Storehouse smoothly across 20% .. 72%
               if Frac >= P.Bytes then
                  return 72;
               else
                  return Natural'Min (72, 20 + Natural (Unsigned_64'Min (52, Frac / (P.Bytes / 52 + 1))));
               end if;
            end if;
            Base := 25;
         when IP.Writing_Generation => Base := 76;
         when IP.Verifying_Root     => Base := 82;
         when IP.Writing_ESP        => Base := 88;
         when IP.Verifying_ESP      => Base := 93;
         when IP.Making_Bootable    => Base := 96;
         when IP.Flushing           => Base := 98;
         when IP.Done               => Base := 100;
      end case;
      return Base;
   end Progress_Percent;

end Install_Wizard_Model;
