------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model for Storage, Snapshots & Storehouse Manager (storage.app,
--  APP-010.12), built directly on System_Snapshots, System_Snapshots.Diff,
--  and SPARK-proved Storehouse.Profiles.
------------------------------------------------------------------------------
pragma Ada_2022;
with System_Snapshots;
with System_Snapshots.Diff;

package Storage_Model is
   MAX_DIRS      : constant := 64;
   MAX_SNAPSHOTS : constant := 24;
   MAX_PACKAGES  : constant := 64;
   MAX_LABEL     : constant := 64;

   subtype Dir_Count is Natural range 0 .. MAX_DIRS;
   subtype Dir_Index is Positive range 1 .. MAX_DIRS;
   subtype Snap_Count is Natural range 0 .. MAX_SNAPSHOTS;
   subtype Snap_Index is Positive range 1 .. MAX_SNAPSHOTS;
   subtype Pkg_Count is Natural range 0 .. MAX_PACKAGES;
   subtype Pkg_Index is Positive range 1 .. MAX_PACKAGES;

   type Active_Tab is (Tab_Disk_Usage, Tab_Snapshots, Tab_Storehouse);
   type Dir_Category is (Cat_Storehouse, Cat_Snapshots, Cat_User_Zone, Cat_Apps_Cache, Cat_Reclaimable);
   type Pkg_Kind is (Kind_Service, Kind_App, Kind_Library, Kind_Toolchain);
   type Pkg_GC_State is (GC_Active_Pin, GC_Snapshot_Ref, GC_Unreferenced);
   type Detail_Mode is (Detail_Diff, Detail_Declarative_CCL);

   type Dir_Node is record
      Active     : Boolean := False;
      Depth      : Natural := 0;
      Expandable : Boolean := False;
      Expanded   : Boolean := True;
      Category   : Dir_Category := Cat_User_Zone;
      Label      : String (1 .. MAX_LABEL) := [others => ' '];
      Label_Len  : Natural := 0;
      Size_MB    : Natural := 0;
      Items      : Natural := 0;
   end record;

   type Dir_Array is array (Dir_Index) of Dir_Node;

   type Storehouse_Pkg is record
      Active      : Boolean := False;
      Name        : String (1 .. 48) := [others => ' '];
      Name_Len    : Natural := 0;
      Profile     : String (1 .. 24) := [others => ' '];
      Profile_Len : Natural := 0;
      Generation  : Positive := 1;
      Kind        : Pkg_Kind := Kind_App;
      Digest      : System_Snapshots.Digest := System_Snapshots.Zero_Digest;
      Size_MB     : Natural := 0;
      GC_State    : Pkg_GC_State := GC_Active_Pin;
      Signed_OK   : Boolean := True;
      Suite       : String (1 .. 40) := [others => ' '];
      Suite_Len   : Natural := 0;
   end record;

   type Pkg_Array is array (Pkg_Index) of Storehouse_Pkg;
   type Snap_Array is array (Snap_Index) of System_Snapshots.Snapshot_Value;

   type Storage_State is record
      Tab            : Active_Tab := Tab_Disk_Usage;
      Volume_Idx     : Positive := 1; -- 1=NVMe0 256GB, 2=NVMe1 1TB
      Total_MB       : Natural := 262_144; -- 256 GB
      Temp_C         : Natural := 34;

      --  Tab 1: Directory breakdown tree + incremental scan
      Dirs           : Dir_Array;
      Dir_Total      : Dir_Count := 0;
      Selected_Dir   : Dir_Index := 1;
      Scanning       : Boolean := False;
      Scan_Pct       : Natural := 100;
      Scan_Cursor    : Natural := 0;

      --  Tab 2: Real System_Snapshots + Try-It 60s watchdog
      Snaps          : Snap_Array;
      Snap_Total     : Snap_Count := 0;
      Active_Snap    : Snap_Index := 1;
      Selected_Snap  : Snap_Index := 1;
      Snap_Detail    : Detail_Mode := Detail_Diff;
      Try_Active     : Boolean := False;
      Try_Prev_Snap  : Snap_Index := 1;
      Try_Remain_Sec : Natural := 0;

      --  Tab 3: Storehouse & Packages (Storehouse.Profiles + SIGN-001)
      Pkgs           : Pkg_Array;
      Pkg_Total      : Pkg_Count := 0;
      Selected_Pkg   : Pkg_Index := 1;
      Profile_Filter : Natural := 0; -- 0=All, 1=system, 2=desktop, 3=user-apps
      Pkg_Filter     : String (1 .. 48) := [others => ' '];
      Pkg_Filter_Len : Natural := 0;
      Last_GC_Freed_MB : Natural := 0;
      Last_GC_Count    : Natural := 0;

      Status_Text    : String (1 .. 140) := [others => ' '];
      Status_Len     : Natural := 0;
   end record;

   procedure Initialize (M : in out Storage_State);
   procedure Select_Volume (M : in out Storage_State; Vol : Positive);

   --  Tab 1: Non-blocking directory scan + tree toggles
   procedure Start_Scan (M : in out Storage_State);
   function Step_Scan (M : in out Storage_State) return Boolean;
   procedure Toggle_Dir (M : in out Storage_State; I : Dir_Index);
   procedure Expand_Dir (M : in out Storage_State; I : Dir_Index; Open : Boolean);

   --  Volume accounting helpers (always consistent with live Storehouse & Snapshots)
   function Storehouse_Used_MB (M : Storage_State) return Natural;
   function Snapshots_Used_MB (M : Storage_State) return Natural;
   function User_Zone_Used_MB (M : Storage_State) return Natural;
   function Apps_Cache_Used_MB (M : Storage_State) return Natural;
   function Reclaimable_MB (M : Storage_State) return Natural;
   function Reclaimable_Count (M : Storage_State) return Natural;
   function Total_Used_MB (M : Storage_State) return Natural;
   function Free_MB (M : Storage_State) return Natural;
   function Pinned_Pkg_Count (M : Storage_State) return Natural;

   --  Tab 2: System Snapshots operations (backed by System_Snapshots & Diff)
   procedure Record_Snapshot (M : in out Storage_State; Label : String);
   procedure Switch_Snapshot (M : in out Storage_State; Idx : Snap_Index);
   procedure Start_Try_It (M : in out Storage_State; Idx : Snap_Index; Seconds : Positive := 60);
   procedure Keep_Try_It (M : in out Storage_State);
   procedure Revert_Try_It (M : in out Storage_State);
   procedure Tick_Try_It (M : in out Storage_State; Elapsed_Sec : Positive := 1);
   procedure Toggle_Star (M : in out Storage_State; Idx : Snap_Index);
   function Compute_Selected_Diff (M : Storage_State) return System_Snapshots.Diff.Snapshot_Diff;
   function Export_Selected_Declarative (M : Storage_State) return String;

   --  Tab 3: Storehouse & Packages operations
   procedure Set_Profile_Filter (M : in out Storage_State; Profile_Idx : Natural);
   procedure Set_Pkg_Filter (M : in out Storage_State; Query : String);
   function Pkg_Matches_Filter (M : Storage_State; I : Pkg_Index) return Boolean;
   procedure Toggle_Pkg_Pin (M : in out Storage_State; I : Pkg_Index);
   procedure Run_Storehouse_GC (M : in out Storage_State; Freed_MB : out Natural; Removed : out Natural);
   procedure Verify_All_Signatures (M : in out Storage_State; Verified : out Natural);

   --  Formatting helpers
   procedure Set_Status (M : in out Storage_State; Msg : String);
   function Status_Str (M : Storage_State) return String;
   function Dir_Label (D : Dir_Node) return String;
   function Pkg_Name (P : Storehouse_Pkg) return String;
   function Pkg_Profile (P : Storehouse_Pkg) return String;
   function Pkg_Suite (P : Storehouse_Pkg) return String;
   function Pkg_Kind_Label (K : Pkg_Kind) return String;
   function Pkg_GC_Label (S : Pkg_GC_State) return String;
   function Short_Digest (D : System_Snapshots.Digest) return String;
   function Format_MB_GB (MB : Natural) return String;
   function Format_Share_Pct (Part_MB, Total_MB : Natural) return String;
   function Format_Count (N : Natural) return String;
end Storage_Model;
