-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W5 (S3A-DESIGN.md sections 2, 3 and 8): Adopt and Map of one
-- handle, racing a sibling thread's Close of it and a meeting that moves
-- it.
--
-- @description
-- One capability in process P's table. Four threads act on it once each:
-- Adopt (reserve a page, count an adopter, mark the capability adopted),
-- Map (count a mapping, bind the slot), Close, and a meeting that moves the
-- capability out (an adopted one carries its reservation; a Bound one is
-- refused). Each of Adopt and Map is one hold: the table lock, then the
-- object lock (and the ledger for Adopt), with the in-place Replace inside.
-- Proved (level 2): every step keeps Invariant, so in every interleaving
-- the adopter count, the reservations and the mapping count match what is
-- held, and a mapped capability never leaves its table. Broken variants
-- (W5_Handle_Update.Broken): (a) Adopt in two holds (the object and the
-- ledger first, the table's Replace after); (b) Map counts the mapping in
-- one hold and binds the slot in another.
-------------------------------------------------------------------------------
package W5_Handle_Update with SPARK_Mode is

   subtype Bit is Natural range 0 .. 1;

   type State is record
      -- The capability in P's table.
      Present, Adopted, Bound : Boolean := False;
      -- It was moved out (to the receiver), adopted or not.
      Moved, Moved_Adopted : Boolean := False;
      -- The object's counts and the accounts.
      Adopters  : Integer range -1 .. 3 := 0;
      Mappings  : Integer range -1 .. 3 := 0;
      P_Res     : Integer range -1 .. 3 := 0;
      Out_Res   : Integer range -1 .. 3 := 0;
      -- A mapping exists for a capability that left the table.
      Mapped_Moved : Boolean := False;
      Adopt_Done, Map_Done, Close_Done, Move_Done : Boolean := False;
      -- The broken variants' thread between its two holds.
      Adopt_Half, Map_Half : Boolean := False;
   end record;

   Initial : constant State := (Present => True, others => <>);

   type Step is (Adopt, Adopt_Second, Map, Map_Second, Close, Move);

   function Bit_Of (B : Boolean) return Bit is (if B then 1 else 0);

   function Safe (S : State) return Boolean is
     (S.Adopters = Bit_Of (S.Present and then S.Adopted) + Bit_Of (S.Moved and then S.Moved_Adopted)
      and then S.P_Res = Bit_Of (S.Present and then S.Adopted)
      and then S.Out_Res = Bit_Of (S.Moved and then S.Moved_Adopted)
      and then S.Mappings = Bit_Of (S.Present and then S.Bound)
      and then not S.Mapped_Moved);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then not S.Adopt_Half and then not S.Map_Half
      and then (if S.Moved then not S.Present)
      and then (if not S.Present then not S.Bound and then not S.Adopted)
      and then (if S.Moved_Adopted then S.Moved));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Adopt        => not S.Adopt_Done,
        when Adopt_Second => False,
        when Map          => not S.Map_Done,
        when Map_Second   => False,
        when Close        => not S.Close_Done,
        when Move         => not S.Move_Done);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled_Ok (S : State) return Boolean is (Safe (S));

end W5_Handle_Update;
