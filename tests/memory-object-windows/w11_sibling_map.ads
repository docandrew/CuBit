-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W11 (S3A-PATH2.md revision c, section 8): sibling threads of one
-- process on one memory handle h. T1 maps h (preparation, the Map hold,
-- install chunks, Map_Done; or an allocation failure and its rollback), T2
-- unmaps whatever h names, and T3 maps h again once the first mapping's
-- record is free, so it reuses the same record slot (a second life).
--
-- @description
-- One Mappings record slot, lives 1 (T1) and 2 (T3). Each step is one
-- critical section (its hold of 4/5a, or of 5c):
--   T1_Prepare  the record Preparing, life 1, with an unused reservation
--               (Unbound = 1);
--   T1_Hold     Map_Begin: Mapped, Installing; h's slot names life 1;
--   T1_Chunk    one install chunk, its tables allocated first (only while
--               no retire pass is set, MO-7);
--   T1_Fail     the chunk's table allocation fails (nothing recorded);
--   T1_Done     Map_Done (life checked) and the claim of Unbound;
--   T1_Rollback T1's own Unmap, only if h's slot still names life 1 and
--               the record is life 1 (S3A-PATH2.md 3.6, F5);
--   T2_Unmap    Detach (Retiring) and h's slot cleared, in one hold;
--   R_Deliver   the clear pass set (any retirer);
--   R_Chunk     one chunk's P2 entry cleared;
--   R_Flush     a TLB round covering the edits;
--   R_Finalize  Finalize (covered, life checked): the claim of Unbound and
--               the record freed;
--   T3_*        T3's map of h into the freed record, life 2.
-- Proved (level 2): every step keeps Invariant, so h's slot always names
-- the live record of its life; no record is written in another life's
-- name; each life's unused reservation is cancelled at most once (exactly
-- once at every settled end); a mapping is never Live with a pass set; the
-- record is freed only after a covering round. Broken variants
-- (W11_Sibling_Map.Broken): S3A-PATH2.md section 8, W11 (a)-(g).
-------------------------------------------------------------------------------
package W11_Sibling_Map with SPARK_Mode is

   type Life is range 0 .. 2;
   subtype Real_Life is Life range 1 .. 2;
   Chunks : constant := 2;
   subtype Chunk_Count is Natural range 0 .. Chunks;

   type Rec_State is (Free, Preparing, Mapped);
   type Map_Phase is (Installing, Live, Retiring);
   type T1_Stage is (Start, Prepared, Held, Failed, Finished);
   type T2_Stage is (Start, Detached_Only, Finished);
   type T3_Stage is (Start, Prepared, Held, Finished);
   type Count_Array is array (Real_Life) of Natural;
   type Flag_Array is array (Real_Life) of Boolean;

   type State is record
      -- The record.
      Rec_Life  : Life := 0;
      St        : Rec_State := Free;
      Phase     : Map_Phase := Installing;
      Unbound   : Natural range 0 .. 1 := 0;
      Installed : Chunk_Count := 0;
      Cursor    : Chunk_Count := 0;
      Cleared   : Boolean := False;       -- the clear pass is set
      Unmap_Req : Boolean := False;       -- a Detach asked for retirement
      Flushed   : Boolean := True;        -- no edit since the last round
      -- h's mapping slot: the life it was written for (0: none).
      Slot      : Life := 0;
      -- Per life: prepared at all, and cancels of its unused reservation.
      Prepared  : Flag_Array := [others => False];
      Cancels   : Count_Array := [others => 0];
      -- The parties.
      T1        : T1_Stage := Start;
      T2        : T2_Stage := Start;
      T3        : T3_Stage := Start;
      Fail_Used : Boolean := False;
      -- Unsafe events (set only by broken variants).
      Wrote_Other     : Boolean := False;  -- a write in another life's name
      Victim          : Boolean := False;  -- a rollback unmapped life 2
      Lost            : Boolean := False;  -- a recorded chunk with no P1
      Freed_Uncovered : Boolean := False;  -- freed before a covering round
      Dangling        : Boolean := False;  -- freed while h's slot names it
      -- Broken (f) only: the last recorded chunk has no P1.
      Missing_P1      : Boolean := False;
   end record;

   Initial : constant State := (others => <>);

   type Step is (T1_Prepare, T1_Hold, T1_Chunk, T1_Fail, T1_Done, T1_Rollback,
                 T2_Unmap, T2_Clear,
                 R_Deliver, R_Chunk, R_Flush, R_Finalize,
                 T3_Prepare, T3_Hold, T3_Chunk, T3_Done);

   function Safe (S : State) return Boolean is
     (not S.Wrote_Other and then not S.Victim and then not S.Lost
      and then not S.Freed_Uncovered and then not S.Dangling
      and then (for all L in Real_Life => S.Cancels (L) <= 1)
      and then not (S.St = Mapped and then S.Phase = Live and then S.Cleared));

   -- An install chunk may run for life L.
   function Can_Install (S : State; L : Real_Life) return Boolean is
     (S.Rec_Life = L and then S.St = Mapped and then not S.Cleared
      and then S.Installed < Chunks);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then (S.St = Free) = (S.Rec_Life = 0)
      and then (if S.St = Free then S.Unbound = 0 and then not S.Unmap_Req and then not S.Cleared
                and then S.Installed = 0 and then S.Cursor = 0 and then S.Flushed)
      and then (if S.St = Preparing then not S.Unmap_Req and then not S.Cleared
                and then S.Installed = 0 and then S.Cursor = 0 and then S.Flushed)
      and then S.Cursor <= S.Installed
      and then (if not S.Cleared then S.Cursor = 0 and then S.Flushed)
      and then (if S.Cleared then S.Unmap_Req)
      and then (if S.Unmap_Req then S.Phase = Retiring and then S.St = Mapped)
      -- h's slot names the live record of its life, not yet detached.
      and then (if S.Slot /= 0 then
                  S.Rec_Life = S.Slot and then S.St = Mapped and then not S.Unmap_Req)
      and then S.T2 /= Detached_Only
      and then not S.Missing_P1
      -- Each prepared life: its reservation is unused (Unbound) or was
      -- cancelled, exactly one of the two.
      and then (for all L in Real_Life =>
                  S.Cancels (L) + (if S.Rec_Life = L then S.Unbound else 0)
                  = (if S.Prepared (L) then 1 else 0))
      and then (if S.Rec_Life /= 0 then S.Prepared (S.Rec_Life))
      and then (if S.Prepared (2) then S.Prepared (1) and then S.Rec_Life /= 1)
      -- The parties' stages.
      and then (if S.T1 = Start then S.St = Free and then not S.Prepared (1))
      and then (if S.T1 = Prepared then S.Rec_Life = 1 and then S.St = Preparing)
      and then (if S.T1 = Failed then S.Fail_Used)
      and then (if S.T3 = Start then not S.Prepared (2))
      and then (if S.T3 = Prepared then S.Rec_Life = 2 and then S.St = Preparing)
      and then (if S.T3 /= Start then S.T1 /= Start and then S.T1 /= Prepared)
      and then S.Prepared (1) = (S.T1 /= Start));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when T1_Prepare  => S.T1 = Start and then S.St = Free,
        when T1_Hold     => S.T1 = Prepared and then S.Slot = 0,
        when T1_Chunk    => S.T1 = Held and then Can_Install (S, 1),
        when T1_Fail     => S.T1 = Held and then Can_Install (S, 1) and then not S.Fail_Used,
        when T1_Done     => S.T1 = Held and then not Can_Install (S, 1),
        when T1_Rollback => S.T1 = Failed,
        when T2_Unmap    => S.T2 = Start and then S.Slot /= 0,
        when T2_Clear    => S.T2 = Detached_Only,
        when R_Deliver   => S.St = Mapped and then S.Unmap_Req and then not S.Cleared,
        when R_Chunk     => S.St = Mapped and then S.Cleared and then S.Cursor < S.Installed,
        when R_Flush     => S.St = Mapped and then S.Cleared and then S.Cursor = S.Installed
                            and then not S.Flushed,
        when R_Finalize  => S.St = Mapped and then S.Cleared and then S.Cursor = S.Installed
                            and then S.Flushed,
        when T3_Prepare  => S.T3 = Start and then S.T1 not in Start | Prepared
                            and then S.St = Free and then S.Slot = 0,
        when T3_Hold     => S.T3 = Prepared and then S.Slot = 0,
        when T3_Chunk    => S.T3 = Held and then Can_Install (S, 2),
        when T3_Done     => S.T3 = Held and then not Can_Install (S, 2));

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   -- Every party done or never able to run, every prepared life's
   -- reservation cancelled once, no retirement left half done.
   function Settled_Ok (S : State) return Boolean is
     (Safe (S) and then S.T1 = Finished and then S.T3 in Start | Finished
      and then S.St /= Preparing and then not S.Unmap_Req
      and then (for all L in Real_Life =>
                  S.Cancels (L) = (if S.Prepared (L) then 1 else 0)));

end W11_Sibling_Map;
