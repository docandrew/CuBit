------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure, bounded, zero-allocation model for Task Manager (tasks.app,
--  APP-001.11): process/service records, Trust Zones, live telemetry
--  (CPU load, Power draw, per-process latency), column presets, instant
--  filtering, sorting, and formatting.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Tasks_Model is
   Max_Processes : constant := 256;
   Max_Zones     : constant := 16;
   Max_Cores     : constant := 64;
   Max_Visible_Columns : constant := 8;  -- Matches CuBit.UI.Tables.MAX_COLUMNS
   Max_Name_Len     : constant := 32;
   Max_Identity_Len : constant := 64;
   Max_Zone_Len     : constant := 24;
   Max_Filter_Len   : constant := 64;
   Max_Metric_Series : constant := 4;
   Max_Series_Name   : constant := 48;

   subtype Process_Count is Natural range 0 .. Max_Processes;
   subtype Process_Index is Positive range 1 .. Max_Processes;
   subtype Zone_Count is Natural range 0 .. Max_Zones;
   subtype Zone_Index is Positive range 1 .. Max_Zones;
   subtype Core_Count_Type is Natural range 0 .. Max_Cores;
   subtype Core_Index is Positive range 1 .. Max_Cores;
   subtype Visible_Column_Index is Positive range 1 .. Max_Visible_Columns;

   type Process_State is
     (State_Ready,
      State_Running,
      State_Sleeping,
      State_Waiting,
      State_Waiting_Event,
      State_Sending,
      State_Receiving,
      State_Waiting_Reply,
      State_Waiting_Completion,
      State_Suspended,
      State_Futex_Waiting,
      State_Vm_Halted,
      State_Unknown);

   type Sched_Kind is
     (Sched_Idle,
      Sched_Background,
      Sched_Normal,
      Sched_Realtime,
      Sched_Unknown);

   type Category_Filter is
     (Cat_All,
      Cat_Apps,
      Cat_Services,
      Cat_Components,
      Cat_Realtime);

   --  All logical columns supported by Tasks_Model. Up to 8 are visible at
   --  once in CuBit.UI.Tables; the user can switch presets instantaneously.
   type Column_Kind is
     (Col_Name,
      Col_PID,
      Col_Zone,
      Col_State,
      Col_Class,
      Col_Memory,
      Col_Latency,
      Col_Uptime,
      Col_CPU_Core,
      Col_Launcher,
      Col_CPU_Pct,
      Col_Power,
      Col_GPU,
      Col_IO_Lat);

   type Column_Preset is
     (Preset_Default,
      Preset_Performance,
      Preset_System,
      Preset_Telemetry);

   type Visible_Column_List is array (Visible_Column_Index) of Column_Kind;

   type Metric_Sample is record
      Name       : String (1 .. Max_Series_Name) := [others => ' '];
      Name_Len   : Natural range 0 .. Max_Series_Name := 0;
      Value_Us   : Unsigned_64 := 0;
      Is_Micros  : Boolean := True;
      Count_Val  : Unsigned_64 := 0;
   end record;

   type Metric_Sample_List is array (1 .. Max_Metric_Series) of Metric_Sample;

   type Process_Info is record
      Pid              : Unsigned_64 := 0;
      Launcher_Pid     : Unsigned_64 := 0;
      Domain_Word      : Unsigned_64 := 0;
      Zone_Slot        : Natural range 0 .. Max_Zones := 0; -- 0 = System
      State            : Process_State := State_Unknown;
      Sched_Class      : Sched_Kind := Sched_Unknown;
      CPU_Core         : Unsigned_8 := 0;
      Frames           : Unsigned_32 := 0;   -- 4 KiB pages
      Started_Ms       : Unsigned_64 := 0;
      Name             : String (1 .. Max_Name_Len) := [others => ' '];
      Name_Len         : Natural range 0 .. Max_Name_Len := 0;
      Identity         : String (1 .. Max_Identity_Len) := [others => ' '];
      Identity_Len     : Natural range 0 .. Max_Identity_Len := 0;

      --  Live metrics.svc join (keyed by manifest identity / source).
      Latency_Known    : Boolean := False;
      Latency_Us       : Unsigned_64 := 0;
      Series           : Metric_Sample_List;
      Series_Count     : Natural range 0 .. Max_Metric_Series := 0;

      --  Extensible per-process telemetry slots (light up as counters land).
      CPU_Pct_Known    : Boolean := False;
      CPU_Permille     : Natural range 0 .. 1_000 := 0;
      Power_Known      : Boolean := False;
      Power_Mw         : Unsigned_64 := 0;
      GPU_Pct_Known    : Boolean := False;
      GPU_Permille     : Natural range 0 .. 1_000 := 0;
      IO_Lat_Known     : Boolean := False;
      IO_Lat_Us        : Unsigned_64 := 0;

      --  COMP-001.4: Live on-demand component join (from procmgr OP_INTERFACE_QUERY).
      Is_Component        : Boolean := False;
      Comp_Slot           : Natural := 0;
      Comp_State_Code     : Unsigned_8 := 0;
      Comp_Activation     : Unsigned_8 := 0;
      Comp_Purity         : Unsigned_8 := 0;
      Comp_Clients        : Natural := 0;
      Comp_Max_Clients    : Natural := 0;
      Comp_RAM_Ceiling_MB : Natural := 0;
      Comp_Idle_Rem_Ms    : Unsigned_64 := 0;
      Comp_Strip_Net      : Boolean := False;
      Comp_Contract       : String (1 .. Max_Identity_Len) := [others => ' '];
      Comp_Contract_Len   : Natural range 0 .. Max_Identity_Len := 0;
   end record;

   type Process_Array is array (Process_Index) of Process_Info;
   type Index_Array is array (Process_Index) of Process_Index;

   type Zone_Info is record
      Domain_Word   : Unsigned_64 := 0;
      Label         : String (1 .. Max_Zone_Len) := [others => ' '];
      Label_Len     : Natural range 0 .. Max_Zone_Len := 0;
      Is_System     : Boolean := False;
      Frozen        : Boolean := False;
      Process_Count : Natural := 0;
   end record;

   type Zone_Array is array (Zone_Index) of Zone_Info;
   type Core_Load_Array is array (Core_Index) of Natural;

   type System_Summary is record
      Now_Ms           : Unsigned_64 := 0;
      Sample_Us        : Unsigned_64 := 0;
      Total_Processes  : Process_Count := 0;
      Running_Count    : Process_Count := 0;
      Total_Frames     : Unsigned_64 := 0;
      RAM_Total_MiB    : Natural := 0;
      Active_Zones     : Zone_Count := 0;
      CPU_Busy_Percent : Natural range 0 .. 100 := 0;
      Core_Count       : Core_Count_Type := 0;
      Core_Load        : Core_Load_Array := [others => 0];
      Power_Known      : Boolean := False;
      Power_Mw         : Unsigned_64 := 0;
      On_AC            : Boolean := False;
      Battery_Known    : Boolean := False;
      Battery_Permille : Natural range 0 .. 1_000 := 0;

      --  COMP-001.4: On-demand component pool summary.
      Pool_Active        : Natural := 0;
      Pool_Reserved_MB   : Natural := 0;
      Pool_Budget_MB     : Natural := 0;
      Pool_Catalog_Count : Natural := 0;
   end record;

   type Model_State is record
      Processes       : Process_Array;
      Process_Total   : Process_Count := 0;
      Zones           : Zone_Array;
      Zone_Total      : Zone_Count := 0;
      Summary         : System_Summary;

      --  Filter, sort, column preset, selection.
      Category        : Category_Filter := Cat_All;
      Zone_Filter     : Natural range 0 .. Max_Zones := 0; -- 0 = All Zones
      Filter_Text     : String (1 .. Max_Filter_Len) := [others => ' '];
      Filter_Len      : Natural range 0 .. Max_Filter_Len := 0;
      Preset          : Column_Preset := Preset_Default;
      Columns         : Visible_Column_List :=
        [Col_Name, Col_PID, Col_Zone, Col_State, Col_Class, Col_Memory, Col_Latency, Col_Uptime];
      Sort_Column     : Column_Kind := Col_Memory;
      Sort_Ascending  : Boolean := False;
      Paused          : Boolean := False;

      --  Filtered & sorted view order (indices into Processes).
      Visible         : Index_Array := [others => 1];
      Visible_Count   : Process_Count := 0;
      Selected_Pid    : Unsigned_64 := 0;
      Selected_Row    : Process_Count := 0; -- 1 .. Visible_Count, or 0
   end record;

   --  Initialize with default preset and System zone slot.
   procedure Initialize (M : out Model_State);

   --  Zone management.
   procedure Clear_Zones (M : in out Model_State);
   procedure Register_Zone
     (M           : in out Model_State;
      Domain_Word : Unsigned_64;
      Label       : String;
      Is_System   : Boolean := False;
      Frozen      : Boolean := False);
   function Find_Zone_By_Domain (M : Model_State; Domain_Word : Unsigned_64) return Natural;
   function Zone_Label (M : Model_State; Slot : Natural) return String;
   function Zone_Is_Frozen (M : Model_State; Slot : Natural) return Boolean;
   function Zone_Is_System (M : Model_State; Slot : Natural) return Boolean;

   --  Process snapshot replacement.
   procedure Clear_Processes (M : in out Model_State);
   procedure Add_Process (M : in out Model_State; Item : Process_Info);

   --  Recompute summary counts, filtered/sorted Visible array, and preserve Selected_Pid.
   procedure Rebuild_View (M : in out Model_State);

   --  Filters, sorting, presets, and selection helpers.
   procedure Set_Filter (M : in out Model_State; Text : String);
   procedure Set_Category (M : in out Model_State; Cat : Category_Filter);
   procedure Set_Zone_Filter (M : in out Model_State; Zone_Slot : Natural);
   procedure Set_Preset (M : in out Model_State; P : Column_Preset);
   procedure Set_Visible_Columns (M : in out Model_State; Cols : Visible_Column_List);
   procedure Sort_By_Visible_Column (M : in out Model_State; Vis_Col : Visible_Column_Index);
   procedure Set_Sort (M : in out Model_State; Col : Column_Kind; Ascending : Boolean);
   procedure Select_Row (M : in out Model_State; Row : Process_Count);
   procedure Select_By_Pid (M : in out Model_State; Pid : Unsigned_64);
   procedure Move_Selection (M : in out Model_State; Delta_Rows : Integer);

   --  Selected process query.
   function Has_Selection (M : Model_State) return Boolean is
     (M.Selected_Row in 1 .. M.Visible_Count);
   function Selected_Process (M : Model_State) return Process_Info
     with Pre => Has_Selection (M);
   function Process_At_Row (M : Model_State; Row : Process_Index) return Process_Info
     with Pre => Row <= M.Visible_Count;

   --  Classification helpers.
   function Is_Service (P : Process_Info) return Boolean;
   function Is_App (P : Process_Info) return Boolean;
   function State_From_Kernel_Byte (Code : Unsigned_8) return Process_State;
   function Sched_From_Kernel_Byte (Code : Unsigned_8) return Sched_Kind;
   function Preset_Columns (P : Column_Preset) return Visible_Column_List;
   function Preset_Name (P : Column_Preset) return String;

   --  Column metadata & cell text formatting.
   function Column_Title (Col : Column_Kind) return String;
   function Column_Right_Aligned (Col : Column_Kind) return Boolean;
   function Column_Default_Width (Col : Column_Kind) return Natural;
   function Column_Min_Width (Col : Column_Kind) return Natural;
   function Cell_Text (M : Model_State; P : Process_Info; Col : Column_Kind) return String;

   --  Human-readable string formatters.
   function Process_Name (P : Process_Info) return String;
   function Process_Identity (P : Process_Info) return String;
   function State_Label (S : Process_State) return String;
   function Sched_Label (S : Sched_Kind) return String;
   function Format_Unsigned (V : Unsigned_64) return String;
   function Format_Memory_Frames (Frames : Unsigned_32) return String;
   function Format_Memory_MiB (Total_Frames : Unsigned_64) return String;
   function Format_Latency (Known : Boolean; Us : Unsigned_64) return String;
   function Format_Uptime (Now_Ms, Started_Ms : Unsigned_64) return String;
   function Format_Power_Summary (S : System_Summary) return String;
   function Format_Permille_Pct (Known : Boolean; PM : Natural) return String;
   function Format_Process_Clipboard (M : Model_State; P : Process_Info) return String;

   --  Find launcher's name for inspector display ("7 (desktop.svc)").
   function Launcher_Display (M : Model_State; Launcher_Pid : Unsigned_64) return String;

   --  Text helpers for constructing bounded fields cleanly.
   procedure Set_Name (P : in out Process_Info; Text : String);
   procedure Set_Identity (P : in out Process_Info; Text : String);
   procedure Set_Component_Contract (P : in out Process_Info; Text : String);
   function Component_Contract (P : Process_Info) return String;
   function Component_Mode_Label (P : Process_Info) return String;
   function Component_Purity_Label (P : Process_Info) return String;
   function Format_Idle_Remaining (Rem_Ms : Unsigned_64; State_Code : Unsigned_8) return String;
   procedure Add_Metric_Series
     (P         : in out Process_Info;
      Name      : String;
      Value_Us  : Unsigned_64;
      Is_Micros : Boolean := True;
      Count_Val : Unsigned_64 := 0);

end Tasks_Model;
