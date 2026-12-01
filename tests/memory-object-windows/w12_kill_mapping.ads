-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W12 (S3A-PATH2.md revision c, section 8): killProcess at every
-- interrupt window of a thread T that maps an object (preparation, the Map
-- hold, install chunks, Map_Done), then unmaps or closes it (Detach, the
-- retire pass, the flush, Finalize); then the exit's steps.
--
-- @description
-- Each T step is one stretch between interrupt windows; Kill may come
-- between any two, and T never runs again after it. The exit, in the
-- retirement worker with every thread stopped, runs:
--   R_Handles  step 2: every memory handle closed; a mapped one Detaches
--              and leaves its mapping on the holder list;
--   R_Takeover step 2m: every record on the holder list: a Preparing one
--              undone, a Mapped one retired (every chunk, one round) and
--              finalized; each record's Unbound claimed and cancelled;
--   R_Account  the memory account closes;
--   R_Tables   the page tables are torn down (deleteP4).
-- Proved (level 2): every step keeps Invariant: the reservation's unused
-- part is recorded in the record in the stretch that reserved it, and
-- cancelled once; the record is on the holder list whenever it holds
-- anything; no page-table edit after teardown; freed only once covered.
-- Settled ends: the record free, nothing outstanding on the account, no
-- P1 left published. Broken variants (W12_Kill_Mapping.Broken): section 8,
-- W12 (a)-(f).
-------------------------------------------------------------------------------
package W12_Kill_Mapping with SPARK_Mode is

   Chunks : constant := 2;
   subtype Chunk_Count is Natural range 0 .. Chunks;

   type T_Stage is
     (Start, Prepared, Held, Done, Detached, Delivered, Flushed_Own, Finished,
      -- Broken (d) only: reserved, not yet recorded.
      Reserved_Only);
   type Rec_State is (Free, Preparing, Mapped);
   type Exit_Stage is (Running, Killed, Handles_Closed, Taken_Over, Account_Closed, Tables_Gone,
                       -- Broken (b), (f) only: out of order.
                       Tables_First, Account_First);

   type State is record
      T          : T_Stage := Start;
      St         : Rec_State := Free;
      On_List    : Boolean := False;
      Unbound    : Natural range 0 .. 1 := 0;  -- recorded in the record
      Outstanding : Natural range 0 .. 1 := 0; -- reserved, not bound or cancelled
      Installed  : Chunk_Count := 0;
      Cursor     : Chunk_Count := 0;           -- chunks cleared
      Cleared    : Boolean := False;           -- the clear pass set
      Covered    : Boolean := True;            -- no edit since the last round
      Unmap_Req  : Boolean := False;
      Handle     : Boolean := True;            -- the memory handle exists
      Slot       : Boolean := False;           -- it names the mapping
      E          : Exit_Stage := Running;
      -- Unsafe events (set only by broken variants).
      Edit_After_Teardown : Boolean := False;
      Freed_Uncovered     : Boolean := False;
      Leak                : Boolean := False;  -- the account closed with Outstanding
   end record;

   Initial : constant State := (others => <>);

   type Step is
     (T_Prepare, T_Record, T_Hold, T_Chunk, T_Done, T_Unmap, T_Close, T_Deliver, T_Retire,
      T_Flush, T_Finalize, Kill, R_Handles, R_Takeover, R_Account, R_Tables);

   function Safe (S : State) return Boolean is
     (not S.Edit_After_Teardown and then not S.Freed_Uncovered and then not S.Leak);

   -- P1 tables still published in the page tables.
   function Published (S : State) return Natural is (S.Installed - S.Cursor)
   with Pre => S.Cursor <= S.Installed;

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then S.T /= Reserved_Only
      and then S.E not in Tables_First | Account_First
      and then S.Cursor <= S.Installed
      and then (if not S.Cleared then S.Cursor = 0 and then S.Covered)
      and then (if S.Cleared then S.Unmap_Req)
      and then (if S.Unmap_Req then S.St = Mapped and then not S.Slot)
      and then (if S.Slot then S.St = Mapped and then S.Handle)
      -- What the record holds, it holds on the holder list.
      and then (S.St /= Free) = S.On_List
      and then (if S.St = Free then
                  S.Unbound = 0 and then S.Installed = 0 and then not S.Cleared
                  and then not S.Unmap_Req and then S.Covered)
      and then (if S.St = Preparing then S.Installed = 0 and then not S.Unmap_Req)
      -- The reservation's unused part is exactly what the record holds.
      and then S.Outstanding = S.Unbound
      -- T's stages (frozen at Kill; the exit's steps then change the record).
      and then (if S.E in Running | Killed then
                  (if S.T = Start then S.St = Free and then S.Installed = 0)
                  and then (if S.T in Start | Prepared | Held | Done then S.Handle)
                  and then (if S.T = Prepared then S.St = Preparing)
                  and then (if S.T in Held | Done then
                              S.St = Mapped and then S.Slot and then not S.Unmap_Req)
                  and then (if S.T = Done then S.Unbound = 0 and then S.Installed = Chunks)
                  and then (if S.T in Detached | Delivered | Flushed_Own then S.Unmap_Req)
                  and then (if S.T in Delivered | Flushed_Own then S.Cleared)
                  and then (if S.T = Flushed_Own then
                              S.Cursor = S.Installed and then S.Covered)
                  and then (if S.T = Finished then S.St = Free))
      -- The exit's steps.
      and then (if S.E in Handles_Closed | Taken_Over | Account_Closed | Tables_Gone then
                  not S.Handle and then not S.Slot)
      and then (if S.E in Taken_Over | Account_Closed | Tables_Gone then S.St = Free)
      and then (if S.E = Tables_Gone then Published (S) = 0));

   function T_Runs (S : State) return Boolean is (S.E = Running);

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when T_Prepare  => T_Runs (S) and then S.T = Start,
        when T_Record   => False,
        when T_Hold     => T_Runs (S) and then S.T = Prepared,
        when T_Chunk    => T_Runs (S) and then S.T = Held and then S.Installed < Chunks,
        when T_Done     => T_Runs (S) and then S.T = Held and then S.Installed = Chunks,
        when T_Unmap | T_Close => T_Runs (S) and then S.T = Done,
        when T_Deliver  => T_Runs (S) and then S.T = Detached,
        when T_Retire   => T_Runs (S) and then S.T = Delivered and then S.Cursor < S.Installed,
        when T_Flush    => T_Runs (S) and then S.T = Delivered and then S.Cursor = S.Installed,
        when T_Finalize => T_Runs (S) and then S.T = Flushed_Own,
        when Kill       => S.E = Running,
        when R_Handles  => S.E = Killed,
        when R_Takeover => S.E = Handles_Closed,
        when R_Account  => S.E = Taken_Over,
        when R_Tables   => S.E = Account_Closed);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled_Ok (S : State) return Boolean is
     (Safe (S) and then S.E = Tables_Gone and then S.St = Free and then not S.On_List
      and then S.Outstanding = 0 and then S.Cursor <= S.Installed and then Published (S) = 0);

end W12_Kill_Mapping;
