-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W9 (S3A-DESIGN.md revision c, section 6.2): killProcess against a
-- Create in its Building phase and a Close in its Freeing phase, at every
-- interrupt window, with the retirement worker's exit release after it.
--
-- @description
-- A system call runs with interrupts off; its thread leaves the CPU, and so
-- becomes reapable once its process is stopped, only at an interrupt window
-- (Interrupt_Windows.Point) or when it blocks. So each step of thread A is
-- one stretch between two windows, and Kill (killProcess, or the process's
-- exit) may come between any two of them; A never runs again after it.
--
-- A creates a two-frame object and closes it:
--   Link       the record, Building, on P's owner list, with one
--              reservation for both frames (Unbound = 2);
--   Alloc      one frame allocated, bound to the charge and recorded in
--              the index (Built + 1), in one stretch;
--   Publish    the handle inserted and the phase made Active, in one hold;
--   Close      the handle dropped and MO.Close's Release turned into the
--              Freeing phase on the closer's list, in one hold;
--   Free       the frame at Built freed and Built lowered, in one stretch;
--   Release    the record unlinked and released.
-- The retirement worker then runs P's exit release in the design's order:
--   (1) Resume: every Building or Freeing record on P's list is freed from
--       its cursor (Built down), its unbound charge cancelled, released;
--   (2) Handles: every memory handle in P's table is closed (dropped and
--       counted in one hold; a release frees the frames);
--   (3) Created: every record still on P's list is a created Active one:
--       Creator_Exit, Release_Ended, its Pages freed, released;
--   then the account closes.
-- Proved (level 2): every step keeps Invariant, so every frame out of the
-- allocator is recorded (Out = 1 .. Built), no frame is freed twice, and the
-- charge's unbound part is what Building has not yet bound. Main also checks
-- that every settled end has every frame back, nothing charged, no handle
-- and the record released. Broken variants (W9_Kill_Inflight.Broken): a
-- window between a frame's free and the cursor's advance; the exit running
-- step (3) before step (1). Both free a frame twice.
-------------------------------------------------------------------------------
package W9_Kill_Inflight with SPARK_Mode is

   Pages : constant := 2;
   subtype Frame_Count is Natural range 0 .. Pages;
   subtype Frame_Index is Positive range 1 .. Pages;
   type Frame_Set is array (Frame_Index) of Boolean;

   type A_Stage is
     (Start, Linked, Allocated_1, Allocated_2, Published, Closed, Freed_1, Freed_2,
      Finished, Dead,
      -- Broken (a) only: the frame freed, the cursor not yet lowered.
      Half_Freed);
   type Phase_Kind is (No_Record, Building, Active, Freeing, Released);
   type Reaper_Stage is (Idle, Resumed, Handles_Closed, Created_Done, Account_Closed,
                         -- Broken (b) only: step (3) ran first.
                         Created_First);

   type State is record
      A        : A_Stage := Start;
      Phase    : Phase_Kind := No_Record;
      On_List  : Boolean := False;
      -- Frames recorded in the index and not yet freed (the cursor).
      Built    : Frame_Count := 0;
      -- Frames out of the allocator.
      Out_Of   : Frame_Set := [others => False];
      -- The reservation's part not yet bound to a frame.
      Unbound  : Frame_Count := 0;
      Handle   : Boolean := False;
      Exit_Begun : Boolean := False;
      R        : Reaper_Stage := Idle;
      -- A frame freed that was not out (twice, or never allocated).
      Bad      : Boolean := False;
   end record;

   Initial : constant State := (others => <>);

   type Step is (A_Link, A_Alloc, A_Publish, A_Close, A_Free, A_Release, A_Advance,
                 Kill, R_Resume, R_Handles, R_Created, R_Account);

   function Safe (S : State) return Boolean is (not S.Bad);

   function Recorded (S : State) return Boolean is
     (for all K in Frame_Index => S.Out_Of (K) = (K <= S.Built));

   function Stage_Fits (S : State) return Boolean is
     (case S.A is
        when Start       => S.Phase = No_Record,
        when Linked      => S.Phase = Building and then S.Built = 0,
        when Allocated_1 => S.Phase = Building and then S.Built = 1,
        when Allocated_2 => S.Phase = Building and then S.Built = 2,
        when Published   => S.Phase = Active,
        when Closed      => S.Phase = Freeing and then S.Built = 2,
        when Freed_1     => S.Phase = Freeing and then S.Built = 1,
        when Freed_2     => S.Phase = Freeing and then S.Built = 0,
        when Finished    => S.Phase = Released,
        when Dead        => True,
        when Half_Freed  => False);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then Recorded (S)
      and then Stage_Fits (S)
      and then S.R /= Created_First
      and then (case S.Phase is
                  when No_Record | Released =>
                    S.Built = 0 and then not S.On_List and then not S.Handle
                    and then S.Unbound = 0,
                  when Building =>
                    S.On_List and then not S.Handle and then S.Unbound = Pages - S.Built,
                  when Active =>
                    S.On_List and then S.Handle and then S.Built = Pages and then S.Unbound = 0,
                  when Freeing =>
                    S.On_List and then not S.Handle and then S.Unbound = 0)
      and then (if not S.Exit_Begun then S.R = Idle and then S.A /= Dead)
      and then (if S.Exit_Begun then S.A in Dead | Finished)
      and then (if S.R /= Idle then S.Phase not in Building | Freeing)
      and then (if S.R in Handles_Closed | Created_Done | Account_Closed then not S.Handle)
      and then (if S.R in Created_Done | Account_Closed then S.Phase in No_Record | Released));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when A_Link    => S.A = Start,
        when A_Alloc   => S.A in Linked | Allocated_1,
        when A_Publish => S.A = Allocated_2,
        when A_Close   => S.A = Published,
        when A_Free    => S.A in Closed | Freed_1,
        when A_Release => S.A = Freed_2,
        when A_Advance => False,
        when Kill      => not S.Exit_Begun,
        when R_Resume  => S.Exit_Begun and then S.R = Idle,
        when R_Handles => S.R = Resumed,
        when R_Created => S.R = Handles_Closed,
        when R_Account => S.R = Created_Done);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled_Ok (S : State) return Boolean is
     (Safe (S) and then S.R = Account_Closed
      and then (for all K in Frame_Index => not S.Out_Of (K))
      and then S.Unbound = 0 and then not S.Handle and then not S.On_List
      and then S.Phase in No_Record | Released);

end W9_Kill_Inflight;
