------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  SPARK-proved kernel hot-swap lifecycle state machine
--  (docs/hot-swap-kernel.md sections 3, 7, 8).
--
--  @description
--  Enforces strict phase transitions and single-reclamation safety across:
--    Idle -> Staged -> Quiescing -> Committing -> Awaiting_Confirm -> Idle
--  and supports Layer-1 pre-resume abort-back (Quiescing/Committing -> Staged)
--  as well as Layer-2 post-resume forward rollback (staging a rollback image
--  directly from Awaiting_Confirm while keeping old-kernel retention intact).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Kernel_Upgrade_State with SPARK_Mode, Pure is

   Link_Phys_Base : constant Unsigned_64 := 16#0010_0000#;
   Page_Bytes     : constant Unsigned_64 := 4096;

   type Upgrade_Phase is
     (Idle,
      Staged,
      Quiescing,
      Committing,
      Awaiting_Confirm);

   type Transition_Outcome is
     (OK,
      Invalid_Phase,
      Invalid_Layout,
      Generation_Mismatch,
      Generation_Saturated);

   type Machine is record
      Phase                 : Upgrade_Phase := Idle;
      Swap_Generation       : Unsigned_64   := 0;
      --  Candidate image staged for the next Commit
      Staged_Link_Phys      : Unsigned_64   := Link_Phys_Base;
      Staged_Phys_Base      : Unsigned_64   := 0;
      Staged_Bytes          : Unsigned_64   := 0;
      Staged_Entry_Virt     : Unsigned_64   := 0;
      Staged_Phys_Delta     : Unsigned_64   := 0;
      --  Previous kernel retained after Commit until Confirm_Healthy
      Old_Kernel_Retained   : Boolean       := False;
      Old_Kernel_Phys_Base  : Unsigned_64   := 0;
      Old_Kernel_Bytes      : Unsigned_64   := 0;
      --  Whether Awaiting_Confirm was interrupted by a Layer-2 forward-rollback Stage
      Return_To_Confirm     : Boolean       := False;
   end record;

   function Valid_Span
     (Phys_Base  : Unsigned_64;
      Size_Bytes : Unsigned_64;
      Min_Base   : Unsigned_64 := Link_Phys_Base) return Boolean
   is
     (Phys_Base >= Min_Base
      and then (Phys_Base mod Page_Bytes) = 0
      and then Size_Bytes > 0
      and then (Size_Bytes mod Page_Bytes) = 0
      and then Size_Bytes <= Unsigned_64'Last - Phys_Base);

   function Invariant (M : Machine) return Boolean is
     ((if M.Phase in Staged | Quiescing | Committing
       then M.Staged_Link_Phys >= Link_Phys_Base
            and then (M.Staged_Link_Phys mod Page_Bytes) = 0
            and then Valid_Span (M.Staged_Phys_Base, M.Staged_Bytes, M.Staged_Link_Phys)
            and then M.Staged_Phys_Delta = M.Staged_Phys_Base - M.Staged_Link_Phys
            and then M.Staged_Entry_Virt /= 0
       else M.Staged_Link_Phys = Link_Phys_Base
            and then M.Staged_Phys_Base = 0
            and then M.Staged_Bytes = 0
            and then M.Staged_Entry_Virt = 0
            and then M.Staged_Phys_Delta = 0)
      and then
      (if M.Old_Kernel_Retained
       then Valid_Span (M.Old_Kernel_Phys_Base, M.Old_Kernel_Bytes)
       else M.Old_Kernel_Phys_Base = 0 and then M.Old_Kernel_Bytes = 0)
      and then
      (if M.Phase = Idle then not M.Old_Kernel_Retained and then not M.Return_To_Confirm)
      and then
      (if M.Phase = Awaiting_Confirm then not M.Return_To_Confirm)
      and then
      (if M.Phase in Staged | Quiescing | Committing and then not M.Return_To_Confirm
       then not M.Old_Kernel_Retained));

   function Initial_Machine return Machine is ((others => <>))
   with Post => Invariant (Initial_Machine'Result)
                and then Initial_Machine'Result.Phase = Idle
                and then Initial_Machine'Result.Swap_Generation = 0
                and then not Initial_Machine'Result.Old_Kernel_Retained;

   --  Stage a verified replacement kernel ELF (allowed from Idle, or from
   --  Awaiting_Confirm to perform a Layer-2 forward hot-swap rollback).
   procedure Stage
     (M          : in out Machine;
      Phys_Base  : Unsigned_64;
      Size_Bytes : Unsigned_64;
      Entry_Virt : Unsigned_64;
      Outcome    : out Transition_Outcome;
      Link_Phys  : Unsigned_64 := Link_Phys_Base)
   with Pre  => Invariant (M),
        Post => Invariant (M)
                and then (if Outcome = OK
                          then M.Phase = Staged
                               and then M.Staged_Link_Phys = Link_Phys
                               and then M.Staged_Phys_Base = Phys_Base
                               and then M.Staged_Bytes = Size_Bytes
                               and then M.Staged_Phys_Delta = Phys_Base - Link_Phys
                          else M = M'Old);

   --  Cancel a staged image and release its physical span.
   procedure Abort_Stage
     (M             : in out Machine;
      Released_Base : out Unsigned_64;
      Released_Size : out Unsigned_64;
      Outcome       : out Transition_Outcome)
   with Pre  => Invariant (M),
        Post => Invariant (M)
                and then (if Outcome = OK
                          then Released_Base = M'Old.Staged_Phys_Base
                               and then Released_Size = M'Old.Staged_Bytes
                               and then M.Staged_Phys_Base = 0
                               and then M.Phase in Idle | Awaiting_Confirm
                          else M = M'Old and then Released_Base = 0 and then Released_Size = 0);

   --  Begin Commit quiesce phase (requires a verified Staged image).
   procedure Begin_Quiesce
     (M       : in out Machine;
      Outcome : out Transition_Outcome)
   with Pre  => Invariant (M),
        Post => Invariant (M)
                and then (if Outcome = OK
                          then M'Old.Phase = Staged and then M.Phase = Quiescing
                          else M = M'Old);

   --  Advance from Quiescing into final Committing cutover.
   procedure Begin_Cutover
     (M       : in out Machine;
      Outcome : out Transition_Outcome)
   with Pre  => Invariant (M),
        Post => Invariant (M)
                and then (if Outcome = OK
                          then M'Old.Phase = Quiescing and then M.Phase = Committing
                          else M = M'Old);

   --  Layer-1 pre-resume abort-back: cleanly returns from Quiescing or
   --  Committing back to Staged with zero disruption.
   procedure Abort_Pre_Resume
     (M       : in out Machine;
      Outcome : out Transition_Outcome)
   with Pre  => Invariant (M),
        Post => Invariant (M)
                and then (if Outcome = OK
                          then M'Old.Phase in Quiescing | Committing
                               and then M.Phase = Staged
                          else M = M'Old);

   --  Initialize state inside the newly booted kernel on hot-swap resume:
   --  advances Swap_Generation and retains the previous kernel span until
   --  Confirm_Healthy runs.
   procedure Enter_New_Kernel
     (M             : out Machine;
      Prev_Gen      : Unsigned_64;
      Old_Phys_Base : Unsigned_64;
      Old_Bytes     : Unsigned_64;
      Outcome       : out Transition_Outcome)
   with Post => Invariant (M)
                and then (if Outcome = OK
                          then M.Phase = Awaiting_Confirm
                               and then M.Swap_Generation = Prev_Gen + 1
                               and then M.Old_Kernel_Retained
                               and then M.Old_Kernel_Phys_Base = Old_Phys_Base
                               and then M.Old_Kernel_Bytes = Old_Bytes
                          else M.Phase = Idle and then not M.Old_Kernel_Retained);

   --  Post-resume health confirmation: releases the retained old kernel span
   --  at most once and returns the upgrade machine to Idle.
   procedure Confirm_Healthy
     (M             : in out Machine;
      Generation    : Unsigned_64;
      Reclaim_Old   : out Boolean;
      Reclaim_Base  : out Unsigned_64;
      Reclaim_Bytes : out Unsigned_64;
      Outcome       : out Transition_Outcome)
   with Pre  => Invariant (M),
        Post => Invariant (M)
                and then (if Outcome = OK
                          then M'Old.Phase = Awaiting_Confirm
                               and then Generation = M'Old.Swap_Generation
                               and then M.Phase = Idle
                               and then not M.Old_Kernel_Retained
                               and then Reclaim_Old = M'Old.Old_Kernel_Retained
                          else M = M'Old
                               and then not Reclaim_Old
                               and then Reclaim_Base = 0
                               and then Reclaim_Bytes = 0);

end Kernel_Upgrade_State;
