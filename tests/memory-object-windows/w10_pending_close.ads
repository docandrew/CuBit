-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W10 (Process.Object_Closes' contract): a close whose end needs a
-- lock that comes before the table lock, against killProcess at every
-- interrupt window and the closer's teardown.
--
-- @description
-- The closer drops its handle and records the pending end in a record its
-- teardown sees, in one hold (Drop: memory's Freeing record on the closer's
-- Pending list; S2b's threadtab.endingEndpoint); Finish ends the object and
-- clears the record in one stretch. Kill may come between any two
-- steps; then the closer never runs again, and the teardown ends whatever
-- record is left, and clears it. Proved (level 2): every step keeps
-- Invariant, so the object is ended at most once, and, with Main's check of
-- every settled end, exactly once. Broken variants (W10_Pending_Close.
-- Broken): no record (drop, then end in Finish: a kill between orphans the
-- object); the record cleared in a later stretch than the end (a kill
-- between ends it twice).
-------------------------------------------------------------------------------
package W10_Pending_Close with SPARK_Mode is

   type Closer_Stage is (Holding, Dropped, Ended_Not_Cleared, Finished, Dead);

   type State is record
      C        : Closer_Stage := Holding;
      Handle   : Boolean := True;     -- the handle is in the closer's table
      Recorded : Boolean := False;    -- the teardown-visible record
      Ends     : Natural range 0 .. 2 := 0;
      Killed   : Boolean := False;
      Reaped   : Boolean := False;    -- the teardown ran
   end record;

   Initial : constant State := (others => <>);

   type Step is (Drop, Finish, Clear, Kill, Teardown);

   function Safe (S : State) return Boolean is (S.Ends <= 1);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then S.C /= Ended_Not_Cleared
      and then (case S.C is
                  when Holding  => S.Handle and then not S.Recorded and then S.Ends = 0,
                  when Dropped  => not S.Handle and then S.Recorded and then S.Ends = 0,
                  when Finished => not S.Handle and then not S.Recorded and then S.Ends = 1,
                  when others   => True)
      -- An end happened exactly when the handle is gone and no record waits.
      and then (S.Ends = 1) = (not S.Handle and then not S.Recorded)
      and then (if S.Handle then not S.Recorded and then S.Ends = 0)
      and then (if S.Recorded then not S.Handle and then S.Ends = 0)
      and then (if not S.Killed then S.C /= Dead and then not S.Reaped)
      and then (if S.Killed then S.C in Dead | Finished)
      and then (if S.Reaped then not S.Recorded));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Drop     => S.C = Holding,
        when Finish   => S.C = Dropped,
        when Clear    => False,
        when Kill     => not S.Killed,
        when Teardown => S.Killed and then not S.Reaped);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   -- Settled: the teardown ran; the object ended once, or its handle was
   -- never dropped (the teardown's table release is the other path's end).
   function Settled_Ok (S : State) return Boolean is
     (Safe (S) and then S.Reaped and then not S.Recorded
      and then (S.Ends = 1 or else S.Handle));

end W10_Pending_Close;
