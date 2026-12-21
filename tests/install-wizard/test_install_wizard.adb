------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Hosted regression test suite for Install_Wizard_Model (BOOT-001.7).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Device_Identities;
with CuBit.Installer_Protocol;
with Install_Wizard_Model;

procedure Test_Install_Wizard is
   package DId renames CuBit.Device_Identities;
   package IP  renames CuBit.Installer_Protocol;
   package M   renames Install_Wizard_Model;
   use type M.Wizard_Step;
   use type IP.Machine_Profile;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if not Cond then
         Put_Line ("FAIL: " & Name);
         raise Program_Error with Name;
      end if;
      Put_Line ("  PASS: " & Name);
   end Check;

   S : M.Wizard_State := (others => <>);
   P : IP.Install_Progress := (others => <>);
begin
   Put_Line ("Running BOOT-001.7 Install_Wizard_Model hosted unit tests...");

   --  1. Initial state & safety gates
   Check (M.Valid (S), "initial state valid");
   Check (S.Step = M.Step_Region, "starts on Step_Region");
   Check (not M.Can_Go_Back (S), "cannot go back from Step_Region");
   Check (M.Can_Advance (S), "can advance from Step_Region");

   --  2. Advance through Step_Profile -> Step_Disk with 0 disks -> blocked
   M.Advance (S);
   Check (S.Step = M.Step_Profile, "advanced to Step_Profile");
   Check (M.Can_Go_Back (S), "can go back from Step_Profile");
   Check (M.Can_Advance (S), "can advance from Step_Profile");
   Check (S.Profile = IP.Profile_Personal, "defaults to Profile_Personal");
   for Prof in IP.Machine_Profile loop
      S.Profile := Prof;
      Check (M.Profile_Name (Prof)'Length > 0 and then M.Profile_Summary (Prof)'Length > 0,
             "Machine_Profile has non-empty name & summary");
   end loop;
   S.Profile := IP.Profile_Workstation;

   --  Verify Installer_Protocol round-trip preserves Machine_Profile
   declare
      Req_In  : IP.Install_Request :=
        (Disk               => 0,
         Confirmation       => (Model => DId.To_Text ("NVMe SSD"), Serial => DId.To_Text ("SN-1")),
         Confirm_Blocks     => 100_000,
         Confirm_Block_Size => 4096,
         Ratio              => 262_144,
         ESP_Size           => 512,
         Next_Boot          => IP.Firmware_Setup,
         Mode               => IP.Fresh_Install,
         Profile            => IP.Profile_Workstation,
         Length             => 13,
         Source             => [1 => '@', 2 => 'c', 3 => 'd', 4 => ':', 5 => '0', 6 => '/',
                                7 => 'i', 8 => 'n', 9 => 's', 10 => 't', 11 => 'a', 12 => 'l',
                                13 => 'l', others => ' '],
         Locale_Length      => 0,
         Locale             => [others => ' '],
         Keyboard_Length    => 0,
         Keyboard           => [others => ' '],
         Timezone_Length    => 0,
         Timezone           => [others => ' ']);
      Encoded : constant IP.Page := IP.Encode_Install (Req_In);
      Req_Out : IP.Install_Request;
      Dec_OK  : Boolean;
   begin
      IP.Decode_Install (Encoded, Req_Out, Dec_OK);
      Check (Dec_OK and then Req_Out.Profile = IP.Profile_Workstation,
             "Installer_Protocol preserves Machine_Profile across Encode/Decode");
   end;

   M.Advance (S);
   Check (S.Step = M.Step_Security, "advanced to Step_Security");
   Check (M.Can_Go_Back (S), "can go back from Step_Security");
   Check (not M.Can_Advance (S), "Step_Security blocks until passphrase valid + recovery saved");
   S.Vault_Pass_Valid := True;
   Check (not M.Can_Advance (S), "Step_Security still blocks without Recovery_Confirmed");
   S.Recovery_Confirmed := True;
   Check (M.Can_Advance (S), "Step_Security allows advance with valid passphrase + recovery confirmed");
   S.Vault_Pass_Valid := False;
   S.Recovery_Confirmed := False;
   S.Vault_Setup_Enabled := False;
   Check (M.Can_Advance (S), "Step_Security allows advance when Vault setup skipped");
   S.Vault_Setup_Enabled := True;
   S.Vault_Pass_Valid := True;
   S.Recovery_Confirmed := True;

   M.Advance (S);
   Check (S.Step = M.Step_Disk, "advanced to Step_Disk");
   Check (M.Can_Go_Back (S), "can go back from Step_Disk");
   Check (not M.Can_Advance (S), "cannot advance past Step_Disk with 0 disks");
   M.Advance (S);
   Check (S.Step = M.Step_Disk, "Advance is a no-op when blocked");

   --  3. Populate 2 disks, verify Disk_Size_MiB overflow safety
   S.Installer_Online := True;
   S.Num_Disks := 2;
   S.Disks (1) :=
     (Ordinal => 0,
      Info    => (Blocks     => 33_554_432, --  128 GiB at 4096B blocks
                  Block_Size => 4096,
                  Identity   => (Model  => DId.To_Text ("WD UFS 128G"),
                                 Serial => DId.To_Text ("UFS-01"))));
   S.Disks (2) :=
     (Ordinal => 1,
      Info    => (Blocks     => 1_000_215_216, --  ~512 GB at 512B blocks
                  Block_Size => 512,
                  Identity   => (Model  => DId.To_Text ("NVMe SSD"),
                                 Serial => DId.To_Text ("NVME-02"))));

   Check (M.Disk_Size_MiB (33_554_432, 4096) = 131_072, "128 GiB 4K disk = 131072 MiB");
   Check (M.Disk_Size_MiB (2048, 512) = 1, "1 MiB 512B disk = 1 MiB");
   Check (M.Disk_Size_MiB (1000, 0) = 0, "zero block size returns 0 safely");
   Check (M.Disk_Size_MiB (Unsigned_64'Last, 4096) > 0, "huge block count does not overflow");
   Check (M.Recommended_Inode_Ratio (3_072) = 16_384, "small disk (<16 GiB) uses 16 KiB/inode");
   Check (M.Recommended_Inode_Ratio (20_480) = 262_144, "medium disk (16..32 GiB) uses 256 KiB/inode");
   Check (M.Recommended_Inode_Ratio (131_072) = 1_048_576, "large SSD (>=32 GiB) uses 1 MiB/inode");

   --  4. Both In_Place_Update and Fresh_Install modes advance when a disk is selected
   S.Mode := M.In_Place_Update;
   Check (M.Can_Advance (S), "In_Place_Update with disk can advance");
   Check (M.Outcome_Label (IP.Not_Existing_Install)'Length > 0, "Not_Existing_Install outcome label present");
   S.Mode := M.Fresh_Install;
   Check (M.Can_Advance (S), "Fresh_Install with disk can advance");

   --  5. Advance through Step_Boot -> Step_Review
   M.Advance (S);
   Check (S.Step = M.Step_Boot, "advanced to Step_Boot");
   Check (M.ESP_Size_MiB (M.ESP_260_MiB) = 260
          and then M.ESP_Size_MiB (M.ESP_512_MiB) = 512
          and then M.ESP_Size_MiB (M.ESP_1024_MiB) = 1024, "ESP presets exact");
   M.Advance (S);
   Check (S.Step = M.Step_Review, "advanced to Step_Review");

   --  6. Destructive erase gate on Step_Review
   Check (not M.Can_Advance (S), "cannot start install without Confirm_Erase");
   S.Confirm_Erase := True;
   Check (M.Can_Advance (S), "can start install with Confirm_Erase + online installer");

   --  7. Switching target disk automatically clears Confirm_Erase
   M.Select_Disk (S, 2);
   Check (S.Selected_Disk = 2 and then not S.Confirm_Erase,
          "selecting a different disk clears Confirm_Erase");
   S.Confirm_Erase := True;
   M.Select_Disk (S, 2);
   Check (S.Confirm_Erase, "re-selecting same disk preserves Confirm_Erase");

   --  8. Going back from Review also clears Confirm_Erase
   M.Go_Back (S);
   Check (S.Step = M.Step_Boot and then not S.Confirm_Erase,
          "Go_Back from Step_Review clears Confirm_Erase");
   M.Advance (S);
   S.Confirm_Erase := True;

   --  9. Offline installer cannot start install even with Confirm_Erase
   S.Installer_Online := False;
   Check (not M.Can_Advance (S), "offline installer cannot start install");
   S.Installer_Online := True;
   Check (M.Can_Advance (S), "online installer + confirm allows start");

   --  10. Enter Step_Installing -> cannot go back or advance
   M.Advance (S);
   Check (S.Step = M.Step_Installing, "entered Step_Installing");
   Check (not M.Can_Go_Back (S), "cannot go back while installing");
   Check (not M.Can_Advance (S), "cannot advance while installing");
   M.Go_Back (S);
   Check (S.Step = M.Step_Installing, "Go_Back is a no-op during Step_Installing");

   --  11. Progress_Percent monotonicity across all 11 installer steps
   P := (State => IP.Idle, others => <>);
   Check (M.Progress_Percent (P) = 0, "Idle progress = 0%");
   P := (State => IP.Running, Step => IP.Checking, others => <>);
   Check (M.Progress_Percent (P) = 4, "Checking progress = 4%");
   P := (State => IP.Running, Step => IP.Formatting_Root,
         Bytes => 100_000_000, Bytes_Done => 50_000_000, others => <>);
   Check (M.Progress_Percent (P) in 14 .. 18, "Formatting_Root midpoint scales cleanly");
   P := (State => IP.Running, Step => IP.Filling_Storehouse,
         Bytes => 100_000_000, Bytes_Done => 50_000_000, others => <>);
   Check (M.Progress_Percent (P) in 40 .. 55, "Filling_Storehouse midpoint scales cleanly");
   P := (State => IP.Running, Step => IP.Flushing, others => <>);
   Check (M.Progress_Percent (P) = 98, "Flushing progress = 98%");
   P := (State => IP.Finished, Outcome => IP.Installed, others => <>);
   Check (M.Progress_Percent (P) = 100, "Finished Installed = 100%");
   P := (State => IP.Finished, Outcome => IP.Verify_Failed, others => <>);
   Check (M.Progress_Percent (P) = 0, "Finished Verify_Failed = 0%");

   --  12. Mark_Finished -> Step_Complete
   M.Mark_Finished (S, Succeeded => True);
   Check (S.Step = M.Step_Complete and then S.Install_Succeeded, "Mark_Finished sets Step_Complete");
   Check (not M.Can_Go_Back (S) and then not M.Can_Advance (S), "Step_Complete is terminal");

   Put_Line ("ALL BOOT-001.7 INSTALL WIZARD UNIT TESTS PASSED.");
end Test_Install_Wizard;
