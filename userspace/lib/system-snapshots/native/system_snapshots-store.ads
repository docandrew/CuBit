------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Shared CuBit-native System Snapshots engine (used by ccl-console, Desktop
--  System Snapshots UI, and any local tool holding filesystem + procmgr).
--
--  @description
--  Reads and writes typed System_Snapshot records in
--  @system/storehouse/profiles/system/, promotes executables by FIPS SHA-256
--  into @system/storehouse/executables/, performs multi-service atomic batch
--  switching via procmgr (with automatic rollback on health failure), records
--  point-in-time snapshots (including local-only config DB / encrypted vault
--  backups), exports GitOps-safe Declarative_System CCL files (structurally
--  secret-free), and runs native ccl-build.app jobs locally on CuBit.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with CuBit.Handles.Services;
with System_Snapshots.Diff;

package System_Snapshots.Store is

   Storehouse_Root : constant String := "@system/storehouse";

   type Store_Status is
     (OK, Unavailable, Not_Found, Not_Granted, Invalid_Record, Capacity, Failed);

   type Switch_Outcome is
     (Activated, Pending_Boot, Unchanged, Refused, Rolled_Back,
      Stop_Failed, Rollback_Failed, No_Previous, Too_Many_Changes, Store_Error);

   Maximum_Message_Bytes : constant := 256;

   type Action_Report is record
      Outcome        : Switch_Outcome := Store_Error;
      Status         : Store_Status := OK;
      Detail         : Unsigned_8 := 0;
      Current        : Snapshot_Number := Image_Snapshot;
      Target         : Snapshot_Number := Image_Snapshot;
      Pin            : Digest := Zero_Digest;
      Running_PID    : Unsigned_64 := 0;
      Message        : String (1 .. Maximum_Message_Bytes) := [others => ' '];
      Message_Length : Natural range 0 .. Maximum_Message_Bytes := 0;
   end record;

   function Report_Message (R : Action_Report) return String is
     (R.Message (1 .. R.Message_Length));

   --  Bind the store engine to the process's filesystem, process-manager, and
   --  clock startup endpoints.
   procedure Initialize
     (Filesystem      : CuBit.Handles.Endpoint;
      Process_Manager : CuBit.Handles.Services.Process_Manager.Optional_Endpoint;
      Clock           : CuBit.Handles.Endpoint);

   function Available return Boolean;

   procedure Numbers
     (Current, Latest : out Snapshot_Number; Status : out Store_Status);

   procedure Read_Snapshot
     (N : Snapshot_Number; S : out Snapshot_Value; Status : out Store_Status);

   procedure Compare_Snapshots
     (From_N, To_N : Snapshot_Number;
      Result : out Diff.Snapshot_Diff; Status : out Store_Status);

   --  Promote Source_Path into @system/storehouse/executables/<sha256> and
   --  live-replace Service via procmgr. Persists a new System_Snapshot only
   --  once procmgr admits the switch (never burns ghost numbers on refusal).
   procedure Activate_Service
     (Service, Source_Path : String;
      Grace_Ms : Unsigned_32 := 0; Health_Ms : Unsigned_32 := 5_000;
      Origin : Snapshot_Origin := Local_Build; Label : String := "";
      Report : out Action_Report);

   --  Activate a binary already content-addressed in @system/storehouse/executables/<hex>
   --  (no arbitrary caller file paths; procmgr enforces SIGN-001).
   procedure Activate_By_Digest
     (Service : String; Program_Digest : Digest;
      Grace_Ms : Unsigned_32 := 0; Health_Ms : Unsigned_32 := 5_000;
      Origin : Snapshot_Origin := Local_Build; Label : String := "";
      Report : out Action_Report);

   --  Garbage-collect unreferenced snapshot records and executables pinned only
   --  by pruned snapshots, always preserving current, starred, and the last
   --  Keep_Recent snapshots.
   procedure GC_Storehouse
     (Keep_Recent : Natural;
      Removed     : out Natural;
      Kept        : out Natural;
      Status      : out Store_Status);

   --  Jump to any snapshot Target_Number (0 = factory base image), atomically
   --  switching all changed services via procmgr.
   procedure Switch_To_Snapshot
     (Target_Number : Snapshot_Number;
      Grace_Ms : Unsigned_32 := 2_000; Health_Ms : Unsigned_32 := 5_000;
      Report : out Action_Report);

   --  Roll back to current.previous.
   procedure Rollback
     (Grace_Ms : Unsigned_32 := 2_000; Health_Ms : Unsigned_32 := 5_000;
      Report : out Action_Report);

   --  Surgical per-service rollback: revert only Service to Target_Number,
   --  creating a new Service_Revert snapshot while keeping all other pins.
   procedure Revert_Service
     (Service : String; Target_Number : Snapshot_Number;
      Grace_Ms : Unsigned_32 := 2_000; Health_Ms : Unsigned_32 := 5_000;
      Report : out Action_Report);

   --  Record a new starred System_Snapshot of the current system state (with
   --  optional content-addressed backups of local config SQLite DB and local
   --  machine-bound encrypted secrets vault if readable).
   procedure Record_Snapshot
     (Label          : String;
      Config_DB_Path : String := "@system/system-config.sqlite";
      Vault_Path     : String := "@system/secrets/vault-0000000000000000.cbvt";
      Report         : out Action_Report);

   --  Toggle starred (GC-protected) status on snapshot N.
   procedure Toggle_Starred
     (N : Snapshot_Number; New_Starred : out Boolean; Status : out Store_Status);

   --  Export snapshot N as a GitOps-safe Declarative_System CCL file (never
   --  exports secrets_vault or config_db). If Target_Path is non-empty, also
   --  writes the exported CCL atomically to Target_Path.
   procedure Export_Declarative_Snapshot
     (N           : Snapshot_Number;
      Target_Path : String;
      Text        : out String;
      Text_Length : out Natural;
      Status      : out Store_Status);

   --  Run native ccl-build.app locally on CuBit for Component_Rel_Path under
   --  Work_Root/remote, writing full output to Log_File and returning the
   --  child's exit code plus a concise tail summary.
   procedure Build_Component
     (Component_Rel_Path : String;
      Work_Root          : String := "@system/work";
      Log_File           : String := "@system/work/last-build.log";
      Exit_Code          : out Integer;
      Summary            : out String;
      Summary_Length     : out Natural;
      Status             : out Store_Status);

   --  Non-blocking async build lifecycle: Start_Build_Component launches
   --  ccl-build.app --signing secrets --jobs 4 and returns immediately with
   --  Build_ID; Poll_Build_Component drains live stdout/stderr bytes and
   --  reports Running / Finished / Failed without sleeping.
   type Async_Build_State is (Async_Running, Async_Finished, Async_Failed, Async_Unknown);

   procedure Start_Build_Component
     (Component_Rel_Path : String;
      Work_Root          : String := "@system/work";
      Log_File           : String := "@system/work/last-build.log";
      Build_ID           : out Unsigned_64;
      Status             : out Store_Status);

   procedure Poll_Build_Component
     (Build_ID     : Unsigned_64;
      State        : out Async_Build_State;
      Exit_Code    : out Integer;
      Chunk        : out String;
      Chunk_Length : out Natural);

   --  Stage a content-addressed executable from @system/storehouse/executables/<sha256>
   --  under @system/work/generations/ and launch it via procmgr (SIGN-001 verified).
   procedure Run_By_Digest
     (Program_Digest : Digest;
      Exit_Code      : out Integer;
      Summary        : out String;
      Summary_Length : out Natural;
      Status         : out Store_Status);

end System_Snapshots.Store;
