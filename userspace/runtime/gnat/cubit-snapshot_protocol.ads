------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  snapshots.svc IPC protocol (System Snapshots Coordinator):
--  Split observer / control capability roles with unforgeable procmgr badges,
--  no arbitrary caller file paths (content-addressed digests only), and a
--  persistent Try-It auto-revert watchdog.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Snapshot_Protocol with Pure, SPARK_Mode is

   --  Service roles in userspace/ccl/catalogs/native-runtime-services.ccl:
   --    56 = snapshots-observer (read-only: status, list, show, diff, export)
   --    57 = snapshots-control  (System/Admin mutating ops + Try-It + build + GC)
   Service_Role  : constant Unsigned_64 := 56;
   Observer_Role : constant Unsigned_64 := 56;
   Control_Role  : constant Unsigned_64 := 57;

   --  Unforgeable badges stamped by procmgr (no Grant right on copies).
   Observer_Tag : constant Unsigned_64 := 16#534E_4150_0000_0001#;
   Control_Tag  : constant Unsigned_64 := 16#534E_4150_0000_0002#;

   --  Observer (read-only) operations.
   Status_Operation : constant Unsigned_32 := 16#0E01#;
   List_Operation   : constant Unsigned_32 := 16#0E02#;
   Show_Operation   : constant Unsigned_32 := 16#0E03#;
   Diff_Operation   : constant Unsigned_32 := 16#0E04#;
   Export_Operation : constant Unsigned_32 := 16#0E05#;

   --  Control (mutating) operations (require Control_Tag).
   Record_Operation          : constant Unsigned_32 := 16#0E10#;
   Switch_Operation          : constant Unsigned_32 := 16#0E11#;
   Rollback_Operation        : constant Unsigned_32 := 16#0E12#;
   Revert_Service_Operation  : constant Unsigned_32 := 16#0E13#;
   Toggle_Star_Operation     : constant Unsigned_32 := 16#0E14#;
   Confirm_Try_Operation     : constant Unsigned_32 := 16#0E15#;
   Activate_Digest_Operation : constant Unsigned_32 := 16#0E16#;
   Build_Component_Operation : constant Unsigned_32 := 16#0E17#;
   GC_Storehouse_Operation   : constant Unsigned_32 := 16#0E18#;
   Run_Digest_Operation      : constant Unsigned_32 := 16#0E19#;
   Start_Build_Operation     : constant Unsigned_32 := 16#0E1A#;
   Poll_Build_Operation      : constant Unsigned_32 := 16#0E1B#;

   --  Async build states returned by Poll_Build_Operation in words(0).
   Build_Running  : constant Unsigned_64 := 0;
   Build_Finished : constant Unsigned_64 := 1;
   Build_Failed   : constant Unsigned_64 := 2;
   Build_Unknown  : constant Unsigned_64 := 3;

   --  Shared IPC buffer size (4 pages = 16 KiB, holds full System_Snapshot / diff / list).
   Buffer_Pages : constant := 4;
   Buffer_Bytes : constant := Buffer_Pages * 4_096;

   --  Try-It auto-revert bounds (seconds). 0 = permanent immediate switch.
   Minimum_Try_Seconds : constant := 10;
   Maximum_Try_Seconds : constant := 600;
   Default_Try_Seconds : constant := 60;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   type Refusal is
     (Malformed_Request,
      Not_Granted,
      Not_Found,
      Invalid_Record,
      Busy,
      No_Try_Active,
      Invalid_Path,
      Store_Error);
   for Refusal use
     (Malformed_Request => 1,
      Not_Granted       => 2,
      Not_Found         => 3,
      Invalid_Record    => 4,
      Busy              => 5,
      No_Try_Active     => 6,
      Invalid_Path      => 7,
      Store_Error       => 8);

   function Refusal_Name (Why : Refusal) return String is
     (case Why is
         when Malformed_Request => "malformed snapshot request",
         when Not_Granted       => "caller lacks snapshots-control authority",
         when Not_Found         => "snapshot or storehouse object not found",
         when Invalid_Record    => "snapshot record is invalid",
         when Busy              => "another snapshot switch or Try-It session is active",
         when No_Try_Active     => "no Try-It snapshot is awaiting confirmation",
         when Invalid_Path      => "invalid relative component path or digest",
         when Store_Error       => "snapshot store I/O failed");

   function Is_Observer_Op (Op : Unsigned_32) return Boolean is
     (Op in Status_Operation | List_Operation | Show_Operation | Diff_Operation | Export_Operation);

   function Is_Control_Op (Op : Unsigned_32) return Boolean is
     (Op in Record_Operation | Switch_Operation | Rollback_Operation | Revert_Service_Operation |
            Toggle_Star_Operation | Confirm_Try_Operation | Activate_Digest_Operation |
            Build_Component_Operation | GC_Storehouse_Operation | Run_Digest_Operation |
            Start_Build_Operation | Poll_Build_Operation);

   function Valid_Try_Seconds (Seconds : Unsigned_64) return Boolean is
     (Seconds = 0 or else Seconds in Minimum_Try_Seconds .. Maximum_Try_Seconds);

end CuBit.Snapshot_Protocol;
