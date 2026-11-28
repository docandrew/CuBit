-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W8 (S3A-DESIGN.md sections 6 and 8): a revoker retiring chunks of
-- holder H's mapping, racing H's exit, the reaper's retirement and
-- page-table teardown, and the reuse of H's PID.
--
-- @description
-- The revoker pins (pid, life) under H's holder record lock before each
-- chunk: only while H lives and is not exiting. Pin, chunk and unpin run
-- with preemption and interrupts disabled, so the revoker may be
-- descheduled (Revoker_Freeze) only between chunks, never while pinned.
-- The reaper marks H exiting (no new pins; H is on the reaper's queue),
-- retires whatever chunks are left (the cursor is shared, under the
-- address-space lock), and tears down H's page tables only with no pin
-- held. Finding a pin, it takes H off its queue (it sleeps on H); the
-- unpin that brings the pins to 0 while H is exiting puts H back (the
-- wake). The PID may then be reused (a new life, new page tables).
-- Proved (level 2): every step keeps Invariant, so no chunk is ever edited
-- in freed page tables or in a reused PID's, and the reaper is asleep on H
-- only while a pin exists, whose unpin will wake it. Main also checks that
-- every settled end has H torn down with every chunk retired. Broken
-- variants (W8_Lifetime_Pin.Broken): no pin (the life is checked under the
-- object lock and the edit made later); no wake at the last unpin; a
-- pinner descheduled while pinned. The last two never settle torn down.
-------------------------------------------------------------------------------
package W8_Lifetime_Pin with SPARK_Mode is

   subtype Chunk_Count is Natural range 0 .. 2;
   type Revoker_Stage is (Want_Pin, Pinned, Edited, Done, Frozen, Checked);

   type State is record
      Life       : Positive range 1 .. 2 := 1;
      Exiting    : Boolean := False;
      Tables_Freed : Boolean := False;
      Pins       : Natural range 0 .. 1 := 0;
      -- H's mapping (life 1): chunks retired so far (its address-space
      -- record's cursor).
      Cursor     : Chunk_Count := 0;
      R          : Revoker_Stage := Want_Pin;
      -- H is on the reaper's queue (the reaper will run it).
      Queued     : Boolean := False;
      -- A chunk was edited in freed page tables or another life's.
      Bad_Edit   : Boolean := False;
   end record;

   Initial : constant State := (others => <>);

   type Step is
     (Revoker_Pin, Revoker_Edit, Revoker_Unpin, Revoker_Freeze,
      Exit_Begin, Reaper_Edit, Reaper_Teardown, Reuse);

   function Safe (S : State) return Boolean is (not S.Bad_Edit);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then S.R /= Checked
      and then S.Pins = (if S.R in Pinned | Edited then 1 else 0)
      and then (if S.Pins > 0 then not S.Tables_Freed and then S.Life = 1)
      and then (if S.Tables_Freed or else S.Life = 2 then S.Exiting and then S.Cursor = 2)
      and then (if S.Life = 2 then S.Tables_Freed)
      -- The reaper is off H only while a pin exists (its unpin wakes it).
      and then (if S.Exiting and then not S.Tables_Freed and then not S.Queued then S.Pins > 0)
      and then (if not S.Exiting then not S.Queued));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Revoker_Pin     => S.R = Want_Pin,
        when Revoker_Edit    => S.R = Pinned,
        when Revoker_Unpin   => S.R = Edited,
        -- Preemption is off from pin to unpin.
        when Revoker_Freeze  => S.R = Want_Pin,
        when Exit_Begin      => not S.Exiting,
        when Reaper_Edit     => S.Queued and then S.Cursor < 2,
        when Reaper_Teardown => S.Queued and then S.Cursor = 2 and then not S.Tables_Freed,
        when Reuse           => S.Tables_Freed and then S.Life = 1);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled_Ok (S : State) return Boolean is
     (Safe (S) and then S.Tables_Freed and then S.Cursor = 2 and then S.R in Done | Frozen);

end W8_Lifetime_Pin;
