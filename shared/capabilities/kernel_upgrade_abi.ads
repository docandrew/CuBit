------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Kernel Hot-Swap Upgrade object ABI (CAP_KERNEL_UPGRADE,
--  docs/hot-swap-kernel.md section 3).
--
--  @description
--  Reached through SYSCALL_CALL on a CAP_KERNEL_UPGRADE handle (separate from
--  CAP_PLATFORM_POWER so power/ACPI services never hold kernel replacement
--  authority). Operations:
--    1: Query_Status     (RIGHT_READ)  -> Swap_Generation, Phase, ABI, Retained
--    2: Stage            (RIGHT_WRITE) -> Stage candidate kernel ELF
--    3: Abort_Stage      (RIGHT_WRITE) -> Release staged candidate kernel
--    4: Commit           (RIGHT_WRITE) -> Quiesce, serialize, cutover
--    5: Confirm_Healthy  (RIGHT_WRITE) -> Disarm watchdog, reclaim old kernel
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Kernel_Upgrade_ABI with Pure, SPARK_Mode is

   type Operation is
     (Query_Status,
      Stage,
      Abort_Stage,
      Commit,
      Confirm_Healthy,
      Query_Identity);
   for Operation use
     (Query_Status    => 1,
      Stage           => 2,
      Abort_Stage     => 3,
      Commit          => 4,
      Confirm_Healthy => 5,
      Query_Identity  => 6);

   type Outcome is
     (OK,
      Malformed,
      Unknown_Operation,
      Not_Permitted,
      Invalid_Phase,
      Bad_ELF,
      Bad_Signature,
      ABI_Incompatible,
      Out_Of_Memory,
      VM_Active,
      Quiesce_Timeout,
      Capsule_Overflow,
      Rehydration_Aborted,
      Generation_Mismatch,
      Not_Yet,
      Rollback_Refused);
   for Outcome use
     (OK                  => 0,
      Malformed           => 1,
      Unknown_Operation   => 2,
      Not_Permitted       => 3,
      Invalid_Phase       => 4,
      Bad_ELF             => 5,
      Bad_Signature       => 6,
      ABI_Incompatible    => 7,
      Out_Of_Memory       => 8,
      VM_Active           => 9,
      Quiesce_Timeout     => 10,
      Capsule_Overflow    => 11,
      Rehydration_Aborted => 12,
      Generation_Mismatch => 13,
      Not_Yet             => 14,
      Rollback_Refused    => 15);

   function Label_Of (Op : Operation) return Unsigned_32 is
     (Unsigned_32 (Operation'Enum_Rep (Op)));

   function Outcome_Word (Why : Outcome) return Unsigned_64 is
     (Unsigned_64 (Outcome'Enum_Rep (Why)));

   --  Word indices in replies
   Outcome_Word_Idx    : constant := 0;
   Generation_Word_Idx : constant := 1;
   Phase_Word_Idx      : constant := 2;
   ABI_Word_Idx        : constant := 3;

   --  Stage request words (Caller passes ELF CAP_MEMORY handle + byte length,
   --  plus optional signature envelope CAP_MEMORY handle + byte length)
   Stage_ELF_Handle_Word : constant := 0;
   Stage_ELF_Bytes_Word  : constant := 1;
   Stage_Sig_Handle_Word : constant := 2;
   Stage_Sig_Bytes_Word  : constant := 3;

   --  Commit request words
   Commit_Watchdog_Ms_Word : constant := 0;
   Commit_Flags_Word       : constant := 1;

   --  Commit_Flags bits
   Commit_Flag_Dry_Run_Abort : constant Unsigned_64 := 16#0001#;

   --  Confirm_Healthy request words
   Confirm_Gen_Word : constant := 0;

end Kernel_Upgrade_ABI;
