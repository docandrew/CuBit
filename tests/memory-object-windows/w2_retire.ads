-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W2 (S3A-DESIGN.md sections 6 and 8): retiring a marked mapping and
-- finalizing it by TLB round epoch, racing the holder's Unmap, the last
-- Close of the object, and a holder that stops being scheduled.
--
-- @description
-- The mapping has two chunks showing the object's frames, and a Revoke has
-- marked it for a swap. Parties:
--   * the revoker R: retire chunks, flush, finalize; it is done once the
--     mapping no longer shows the object (re-homed or gone);
--   * the holder H: Unmap (during the swap: Unmap_After), retire chunks,
--     flush, finalize; it may freeze at any point (preempted, starved,
--     stopped in a debugger) and never run again;
--   * K: closes the object's last handle.
-- A chunk edit happens in one address-space hold and reads Rounds_Begun
-- (after a fence) into the chunk's epoch. A TLB round (serial, under
-- Round_Lock) snapshots the edited chunks when it begins and drops their
-- translations when it ends. The mapping is finalized (Attached - 1,
-- re-homed to its holder) once no chunk shows the object and a round that
-- began after the last such edit has completed, by whoever ran it; its
-- clear pass ends on the re-homed record, under the holder's locks only.
-- Frames and the record are released when no handle and no attached
-- mapping remain.
-- Proved (level 2): every step keeps Invariant, so in every interleaving
-- the frames are never freed while a CPU may still hold a translation of
-- them, and no mapping step touches the object record after its release.
-- Main also checks that every settled end has the mapping retired and the
-- frames freed, even when H froze. Broken variants (W2_Retire.Broken):
--   (a) finalize without a later completed round;
--   (b) a swapped mapping stays on the object (no re-home): its clear pass
--       ends under the released record's lock;
--   (c) finalize needs the holder's own flush: a frozen holder never lets
--       it end.
-------------------------------------------------------------------------------
package W2_Retire with SPARK_Mode is

   type Chunk_Index is range 1 .. 2;
   subtype Chunk_Count is Natural range 0 .. 2;
   type PTE_State is (Object_Frame, Zero_Frame, Cleared);
   type PTEs is array (Chunk_Index) of PTE_State;
   type Flags is array (Chunk_Index) of Boolean;
   Max_Rounds : constant := 8;
   subtype Round_Count is Natural range 0 .. Max_Rounds;
   type Epochs is array (Chunk_Index) of Round_Count;
   type Pass_Kind is (Swap, Clear);
   type Phase_Kind is (Retiring, Rehomed, Gone);
   type Party is (Revoker, Holder);
   type Stage_Kind is (Deliver, Edit, Flush, Flushing, Final, Done, Frozen);
   type Stages is array (Party) of Stage_Kind;

   type State is record
      PTE   : PTEs := [others => Object_Frame];
      -- Some CPU may still hold a translation to the object's frame.
      TLB   : Flags := [others => True];
      -- The epoch read after the edit that took the object's frame away.
      Chunk_Epoch : Epochs := [others => 0];
      -- The last edit's epoch (any edit: for the clear pass's end).
      Edited_Epoch : Round_Count := 0;
      -- TLB rounds: serial; the active one's owner and snapshot.
      Begun, Completed : Round_Count := 0;
      Active : Boolean := False;
      Owner  : Party := Revoker;
      Snap   : Flags := [others => False];
      -- The mapping's address-space record.
      Cursor : Chunk_Count := 0;
      Pass   : Pass_Kind := Swap;
      Unmap_After : Boolean := False;
      -- The object lock's view.
      Phase  : Phase_Kind := Retiring;
      Handles : Natural range 0 .. 1 := 1;
      Freed, Record_Released, Touch_After_Release : Boolean := False;
      Stage  : Stages := [Revoker => Edit, Holder => Deliver];
      -- Broken (c) only: the holder edited and has not flushed itself.
      Holder_Unflushed : Boolean := False;
   end record;

   Initial : constant State := (others => <>);

   type Step is
     (Revoker_Edit, Revoker_Flush_Start, Revoker_Flush_End, Revoker_Final,
      Holder_Deliver, Holder_Edit, Holder_Flush_Start, Holder_Flush_End, Holder_Final,
      Holder_Freeze, Close_Last);

   function No_Object_PTE (S : State) return Boolean is
     (for all I in Chunk_Index => S.PTE (I) /= Object_Frame);

   function Last_Object_Epoch (S : State) return Round_Count is
     (Round_Count'Max (S.Chunk_Epoch (1), S.Chunk_Epoch (2)));

   -- No CPU can see the object's frames through this mapping any more.
   function Retired (S : State) return Boolean is
     (No_Object_PTE (S) and then S.Completed > Last_Object_Epoch (S));

   function Safe (S : State) return Boolean is
     ((if S.Freed then
         No_Object_PTE (S) and then (for all I in Chunk_Index => not S.TLB (I)))
      and then not S.Touch_After_Release);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then not S.Holder_Unflushed
      and then S.Begun = S.Completed + (if S.Active then 1 else 0)
      and then (for all I in Chunk_Index =>
                  (if S.PTE (I) /= Object_Frame then S.Chunk_Epoch (I) <= S.Begun))
      and then (for all I in Chunk_Index =>
                  (if S.PTE (I) = Object_Frame then S.Chunk_Epoch (I) = 0))
      and then S.Edited_Epoch <= S.Begun
      -- A translation is gone once a round that began after its edit ended.
      and then (for all I in Chunk_Index =>
                  (if S.PTE (I) /= Object_Frame and then S.Chunk_Epoch (I) < S.Completed
                   then not S.TLB (I)))
      -- The active round's snapshot holds exactly what was edited before it.
      and then (for all I in Chunk_Index =>
                  (if S.Active then
                     S.Snap (I) = (S.PTE (I) /= Object_Frame
                                   and then S.Chunk_Epoch (I) < S.Begun)))
      and then (if S.Active then S.Stage (S.Owner) = Flushing)
      and then (for all P in Party =>
                  (if S.Stage (P) = Flushing then S.Active and then S.Owner = P))
      -- The passes: chunks below Cursor are edited by this pass.
      and then
      (case S.Pass is
         when Swap  =>
           (for all I in Chunk_Index =>
              (if Natural (I) <= S.Cursor then S.PTE (I) = Zero_Frame
               else S.PTE (I) = Object_Frame)),
         when Clear =>
           not S.Unmap_After
           and then (for all I in Chunk_Index =>
                       (if Natural (I) <= S.Cursor then S.PTE (I) = Cleared
                        else S.PTE (I) = Zero_Frame)))
      and then (if S.Phase /= Retiring then Retired (S))
      and then (if S.Phase = Gone then S.Pass = Clear and then S.Cursor = 2)
      and then (if S.Record_Released then S.Phase /= Retiring and then S.Handles = 0)
      and then (S.Freed = S.Record_Released)
      and then (if S.Phase /= Retiring and then S.Handles = 0 then S.Freed)
      and then (if S.Stage (Revoker) = Done then S.Phase /= Retiring)
      and then (if S.Stage (Holder) = Done then S.Phase = Gone)
      and then (if S.Stage (Holder) = Deliver then not S.Unmap_After and then S.Pass = Swap)
      and then S.Stage (Revoker) not in Deliver | Frozen);

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Revoker_Edit        => S.Stage (Revoker) = Edit,
        when Revoker_Flush_Start => S.Stage (Revoker) = Flush and then not S.Active
                                    and then S.Begun < Max_Rounds,
        when Revoker_Flush_End   => S.Stage (Revoker) = Flushing,
        when Revoker_Final       => S.Stage (Revoker) = Final,
        when Holder_Deliver      => S.Stage (Holder) = Deliver,
        when Holder_Edit         => S.Stage (Holder) = Edit,
        when Holder_Flush_Start  => S.Stage (Holder) = Flush and then not S.Active
                                    and then S.Begun < Max_Rounds,
        when Holder_Flush_End    => S.Stage (Holder) = Flushing,
        when Holder_Final        => S.Stage (Holder) = Final,
        when Holder_Freeze       => S.Stage (Holder) in Deliver | Edit | Flush | Final,
        when Close_Last          => S.Handles = 1);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   -- Every party has done all it does: the mapping no longer shows the
   -- object and the frames are free; a holder that did not freeze has its
   -- mapping gone.
   function Settled_Ok (S : State) return Boolean is
     (S.Phase /= Retiring and then S.Freed
      and then (if S.Stage (Holder) /= Frozen then S.Phase = Gone));

end W2_Retire;
