------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Typed userspace client for CAP_KERNEL_UPGRADE (Kernel_Upgrade_ABI).
--
--  @description
--  Wraps SYSCALL_CALL on a CAP_KERNEL_UPGRADE capability handle:
--    * Query_Status    (READ)  -> Swap_Generation, Upgrade_Phase, ABI_Packed
--    * Query_Identity  (READ)  -> Version_Packed, Phys_Base, Commit_Word0
--    * Stage           (WRITE) -> Stage candidate kernel ELF (+ optional sig)
--    * Abort_Stage     (WRITE) -> Release staged candidate kernel
--    * Commit          (WRITE) -> Trigger live hot-swap (or dry-run abort)
--    * Confirm_Healthy (WRITE) -> Disarm watchdog & reclaim old kernel RAM
------------------------------------------------------------------------------
pragma Ada_2022;
with Kernel_Upgrade_ABI;
with CuBit.Handles.Memory_Objects;

package CuBit.Handles.Kernel_Upgrades is

   package ABI renames Kernel_Upgrade_ABI;
   package MO  renames CuBit.Handles.Memory_Objects;

   type Status_Info is record
      Answered        : Boolean     := False;
      Outcome         : ABI.Outcome := ABI.Malformed;
      Swap_Generation : Unsigned_64 := 0;
      Phase_Code      : Unsigned_64 := 0;
      ABI_Packed      : Unsigned_64 := 0;
   end record;

   type Identity_Info is record
      Answered       : Boolean     := False;
      Outcome        : ABI.Outcome := ABI.Malformed;
      Version_Packed : Unsigned_64 := 0;
      Phys_Base      : Unsigned_64 := 0;
      Commit_Word0   : Unsigned_64 := 0;
   end record;

   type Stage_Info is record
      Answered        : Boolean     := False;
      Outcome         : ABI.Outcome := ABI.Malformed;
      Staged_Phys     : Unsigned_64 := 0;
      Staged_Bytes    : Unsigned_64 := 0;
      Next_Generation : Unsigned_64 := 0;
   end record;

   type Commit_Info is record
      Answered          : Boolean     := False;
      Outcome           : ABI.Outcome := ABI.Malformed;
      Target_Generation : Unsigned_64 := 0;
   end record;

   type Confirm_Info is record
      Answered        : Boolean     := False;
      Outcome         : ABI.Outcome := ABI.Malformed;
      Reclaimed       : Boolean     := False;
      Reclaimed_Base  : Unsigned_64 := 0;
      Reclaimed_Bytes : Unsigned_64 := 0;
   end record;

   function Query_Status (Object : Kernel_Upgrade) return Status_Info;

   function Query_Identity (Object : Kernel_Upgrade) return Identity_Info;

   function Stage
     (Object    : Kernel_Upgrade;
      ELF_Mem   : MO.Memory;
      ELF_Bytes : Unsigned_64;
      Sig_Mem   : MO.Memory   := MO.No_Memory;
      Sig_Bytes : Unsigned_64 := 0) return Stage_Info;

   function Abort_Stage (Object : Kernel_Upgrade) return ABI.Outcome;

   function Commit
     (Object        : Kernel_Upgrade;
      Watchdog_Ms   : Unsigned_64 := 30_000;
      Dry_Run_Abort : Boolean     := False) return Commit_Info;

   function Confirm_Healthy
     (Object     : Kernel_Upgrade;
      Generation : Unsigned_64) return Confirm_Info;

end CuBit.Handles.Kernel_Upgrades;
