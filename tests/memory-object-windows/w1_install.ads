-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W1 (S3A-DESIGN.md sections 6 and 8): a Map installing its pages
-- in chunks, racing a Revoke that marks the mapping and a Close of its
-- handle.
--
-- @description
-- Every install or retire decision, and the chunk's PTE edits, happen in
-- one hold of the holder's address-space lock, where the mapping's
-- Installed, Cursor, Pass and Unmap_After live. The object lock only marks
-- (Revoke) or detaches (Close); the mark reaches the mapping's
-- address-space record in a later hold (Deliver_*), so an install may come
-- between, and the retirers cover it.
--   * Install: Pass /= None: stop; else install the next chunk.
--   * Revoke: Mark (object lock); Deliver_Mark (Pass := Swap unless the
--     mapping is already being cleared); then retire chunks.
--   * Close: Detach (object lock); Deliver_Detach (Pass := Clear, or
--     Unmap_After when a swap pass runs); then retire chunks.
--   * Retire (either party, one chunk per hold): edit the chunk at Cursor
--     (the zero frame for Swap, cleared for Clear); at the end of a swap
--     pass with Unmap_After, start the clear pass; else this party is done.
-- Proved (level 2): every step keeps Invariant, so in every interleaving
-- no chunk shows the object's frames once Revoke is done, every chunk is
-- empty or cleared once Close is done, and nothing installs after a mark
-- or a detach has been delivered. The broken variant (W1_Install.Broken)
-- checks the mark under the object lock and installs in a separate
-- address-space hold: it must reach an unsafe state.
-------------------------------------------------------------------------------
package W1_Install with SPARK_Mode is

   type Chunk_Index is range 1 .. 2;
   subtype Chunk_Count is Natural range 0 .. 2;
   type Chunk_State is (Empty, Object_Frames, Zero_Frame, Cleared);
   type Chunks is array (Chunk_Index) of Chunk_State;
   type Pass_Kind is (None, Swap, Clear);

   type State is record
      C           : Chunks := [others => Empty];
      -- The mapping's address-space record.
      Installed   : Chunk_Count := 0;
      Cursor      : Chunk_Count := 0;
      Pass        : Pass_Kind := None;
      Unmap_After : Boolean := False;
      Stopped     : Boolean := False;
      -- Object-lock state and the parties' progress.
      Marked, Mark_Delivered, Revoke_Done : Boolean := False;
      Detached, Detach_Delivered, Close_Done : Boolean := False;
      -- The broken variant's installer between its check and its install.
      Checked     : Boolean := False;
   end record;

   Initial : constant State := (others => <>);

   type Step is
     (Install, Install_Put, Mark, Deliver_Mark, Revoker_Retire,
      Detach, Deliver_Detach, Closer_Retire);

   function No_Object_Frames (S : State) return Boolean is
     (for all I in Chunk_Index => S.C (I) /= Object_Frames);

   function All_Retired (S : State) return Boolean is
     (for all I in Chunk_Index => S.C (I) in Empty | Cleared);

   function Safe (S : State) return Boolean is
     ((if S.Revoke_Done then No_Object_Frames (S))
      and then (if S.Close_Done then All_Retired (S)));

   function Below (I : Chunk_Index; N : Chunk_Count) return Boolean is
     (Natural (I) <= N);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then not S.Checked
      and then S.Cursor <= S.Installed
      and then (for all I in Chunk_Index =>
                  (if not Below (I, S.Installed) then S.C (I) = Empty))
      and then
      (case S.Pass is
         when None  =>
           S.Cursor = 0 and then not S.Unmap_After
           and then (for all I in Chunk_Index =>
                       (if Below (I, S.Installed) then S.C (I) = Object_Frames)),
         when Swap  =>
           (for all I in Chunk_Index =>
              (if Below (I, S.Cursor) then S.C (I) = Zero_Frame
               elsif Below (I, S.Installed) then S.C (I) = Object_Frames)),
         when Clear =>
           not S.Unmap_After
           and then (for all I in Chunk_Index =>
                       (if Below (I, S.Cursor) then S.C (I) = Cleared
                        elsif Below (I, S.Installed) then S.C (I) in Object_Frames | Zero_Frame)))
      and then (if S.Mark_Delivered then S.Marked and then S.Pass /= None)
      and then (if S.Detach_Delivered then
                  S.Detached and then (S.Pass = Clear or else (S.Pass = Swap and then S.Unmap_After)))
      and then (if S.Unmap_After then S.Detach_Delivered)
      and then (if S.Revoke_Done then S.Mark_Delivered)
      and then (if S.Close_Done then
                  S.Detach_Delivered and then S.Pass = Clear and then S.Cursor = S.Installed));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Install        => not S.Stopped and then S.Installed < 2 and then not S.Checked,
        when Install_Put    => False,
        when Mark           => not S.Marked,
        when Deliver_Mark   => S.Marked and then not S.Mark_Delivered,
        when Revoker_Retire => S.Mark_Delivered and then not S.Revoke_Done,
        when Detach         => not S.Detached,
        when Deliver_Detach => S.Detached and then not S.Detach_Delivered,
        when Closer_Retire  => S.Detach_Delivered and then not S.Close_Done);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled (S : State) return Boolean is
     (for all T in Step => not Enabled (S, T));

   -- With every party done, the mapping shows nothing of the object.
   function Settled_Ok (S : State) return Boolean is
     (All_Retired (S) and then S.Revoke_Done and then S.Close_Done);

   procedure Lemma_Settled (S : State)
   with Ghost,
        Pre  => Invariant (S) and then Settled (S),
        Post => Settled_Ok (S);

end W1_Install;
