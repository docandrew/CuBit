------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure, SPARK-proved wizard state machine and declarative install plan model
--  for install.app (BOOT-001.7).
--
--  @description
--  Separates all step transitions, destructive-action safety gates, extensible
--  locale/keyboard/timezone catalogs, disk selection, boot/Secure Boot options,
--  and progress computation from UI rendering and IPC. Designed to grow cleanly
--  with future steps (user accounts, SSH key import, software sets, and
--  in-place USB Snapshot Updates).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Installer_Protocol;
with CuBit.Locale;

package Install_Wizard_Model with Pure, SPARK_Mode is

   package IP renames CuBit.Installer_Protocol;

   type Wizard_Step is
     (Step_Region,
      Step_Profile,
      Step_Security,
      Step_Disk,
      Step_Boot,
      Step_Review,
      Step_Installing,
      Step_Complete);

   subtype Interactive_Step is Wizard_Step range Step_Region .. Step_Review;

   type Install_Mode is
     (Fresh_Install,
      In_Place_Update);

   type ESP_Preset is
     (ESP_260_MiB,
      ESP_512_MiB,
      ESP_1024_MiB);

   type Boot_Splash_Mode is
     (Seamless_BGRT,
      Always_Show_Menu);

   type Secure_Boot_Policy is
     (Standard_Boot,
      Local_Personal_CA);

   --  Canonical catalogs backed directly by CuBit.Locale.
   Max_Languages : constant := CuBit.Locale.Locale_ID'Pos (CuBit.Locale.Locale_ID'Last) + 1;
   Max_Keyboards : constant := CuBit.Locale.Keyboard_Layout'Pos (CuBit.Locale.Keyboard_Layout'Last) + 1;
   Max_Timezones : constant := 8;
   Max_Disks     : constant := 8;

   subtype Language_Index is Positive range 1 .. Max_Languages;
   subtype Keyboard_Index is Positive range 1 .. Max_Keyboards;
   subtype Timezone_Index is Positive range 1 .. Max_Timezones;
   subtype Disk_Index     is Positive range 1 .. Max_Disks;
   subtype Disk_Count     is Natural  range 0 .. Max_Disks;

   type Disk_Entry is record
      Ordinal : IP.Disk_Ordinal := 0;
      Info    : IP.Disk_Record;
   end record;

   type Disk_Array is array (Disk_Index) of Disk_Entry;

   type Wizard_State is record
      Step               : Wizard_Step        := Step_Region;
      Language           : Language_Index     := 1;
      Keyboard           : Keyboard_Index     := 1;
      Timezone           : Timezone_Index     := 1;
      Profile            : IP.Machine_Profile := IP.Profile_Personal;
      Mode               : Install_Mode       := Fresh_Install;
      ESP                : ESP_Preset         := ESP_512_MiB;
      Splash             : Boot_Splash_Mode   := Seamless_BGRT;
      Secure_Boot        : Secure_Boot_Policy := Local_Personal_CA;
      Boot_To_Firmware   : Boolean            := True;
      Disks              : Disk_Array         := [others => <>];
      Num_Disks          : Disk_Count         := 0;
      Selected_Disk      : Disk_Index         := 1;
      Confirm_Erase       : Boolean            := False;
      Vault_Setup_Enabled : Boolean            := True;
      Vault_Pass_Valid    : Boolean            := False;
      Recovery_Confirmed  : Boolean            := False;
      Installer_Online    : Boolean            := False;
      Install_Succeeded   : Boolean            := False;
   end record;

   function Valid (S : Wizard_State) return Boolean is
     (S.Num_Disks = 0 or else S.Selected_Disk <= S.Num_Disks);

   function Step_Title (Step : Wizard_Step) return String;
   function Step_Short_Label (Step : Wizard_Step) return String;
   function Language_Name (Idx : Language_Index) return String;
   function Locale_Tag (Idx : Language_Index) return String;
   function Default_Keyboard_Index (Idx : Language_Index) return Keyboard_Index;
   function Keyboard_Name (Idx : Keyboard_Index) return String;
   function Keyboard_Tag (Idx : Keyboard_Index) return String;
   function Timezone_Name (Idx : Timezone_Index) return String;
   function Timezone_IANA (Idx : Timezone_Index) return String;
   function Profile_Name (P : IP.Machine_Profile) return String;
   function Profile_Summary (P : IP.Machine_Profile) return String;
   function Mode_Name (M : Install_Mode) return String;
   function Splash_Name (M : Boot_Splash_Mode) return String;
   function Secure_Boot_Name (P : Secure_Boot_Policy) return String;
   function ESP_Size_MiB (Preset : ESP_Preset) return IP.ESP_MiB;
   function Install_Step_Label (Step : IP.Install_Step) return String;
   function Outcome_Label (Outcome : IP.Install_Outcome) return String;

   --  Compute disk capacity in whole MiB safely without 64-bit overflow.
   function Disk_Size_MiB (Blocks : Unsigned_64; Block_Size : Unsigned_32) return Unsigned_64;

   --  Choose an ext2 bytes-per-inode ratio suited to the target disk capacity:
   --  16 KiB/inode on small test disks (<16 GiB) so thousands of files fit;
   --  256 KiB/inode on 16..32 GiB drives; 1 MiB/inode on >=32 GiB SSDs
   --  (131K-524K inodes while keeping inode-table formatting to 32-128 MiB).
   function Recommended_Inode_Ratio (Disk_MiB : Unsigned_64) return IP.Inode_Ratio is
     (if Disk_MiB >= 32_768 then 1_048_576
      elsif Disk_MiB >= 16_384 then 262_144
      else 16_384);

   --  Safety gates: cannot advance past Disk without a discovered target disk,
   --  and cannot begin a Fresh_Install without explicit erase confirmation and
   --  an online installer.svc.
   function Can_Go_Back (S : Wizard_State) return Boolean is
     (S.Step in Step_Profile .. Step_Review);

   function Can_Advance (S : Wizard_State) return Boolean is
     (case S.Step is
         when Step_Region     => True,
         when Step_Profile    => True,
         when Step_Security   => (not S.Vault_Setup_Enabled)
                                 or else (S.Vault_Pass_Valid and then S.Recovery_Confirmed),
         when Step_Disk       => S.Num_Disks > 0
                                 and then S.Selected_Disk <= S.Num_Disks,
         when Step_Boot       => True,
         when Step_Review     => S.Installer_Online
                                 and then S.Num_Disks > 0
                                 and then S.Selected_Disk <= S.Num_Disks
                                 and then S.Confirm_Erase,
         when Step_Installing => False,
         when Step_Complete   => False);

   procedure Select_Disk (S : in out Wizard_State; Idx : Disk_Index)
   with Pre  => Valid (S) and then Idx <= S.Num_Disks,
        Post => Valid (S) and then S.Selected_Disk = Idx
                and then (if Idx /= S'Old.Selected_Disk then not S.Confirm_Erase);

   procedure Advance (S : in out Wizard_State)
   with Pre  => Valid (S),
        Post => Valid (S)
                and then (if not Can_Advance (S'Old) then S.Step = S'Old.Step);

   procedure Go_Back (S : in out Wizard_State)
   with Pre  => Valid (S),
        Post => Valid (S)
                and then (if not Can_Go_Back (S'Old) then S.Step = S'Old.Step);

   procedure Mark_Finished (S : in out Wizard_State; Succeeded : Boolean)
   with Pre  => Valid (S),
        Post => Valid (S) and then S.Step = Step_Complete
                and then S.Install_Succeeded = Succeeded;

   --  Deterministic 0..100 overall install progress percentage across the 11
   --  installer.svc steps, refining the bulk file-copy phase by Bytes_Done.
   function Progress_Percent (P : IP.Install_Progress) return Natural
   with Post => Progress_Percent'Result <= 100;

end Install_Wizard_Model;
