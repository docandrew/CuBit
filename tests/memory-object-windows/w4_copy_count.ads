-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W4 (S3A-DESIGN.md sections 1, 3 and 8): the count of a copy made
-- at a meeting, racing a Revoke by a third process, and End at the
-- generation limit.
--
-- @description
-- S holds the source capability, V the creator's capability (with REVOKE),
-- and R receives a copy at a meeting. The meeting installs the copy (both
-- table locks), then counts it under the object lock in a second hold;
-- V's Revoke (its own table, then the object) can come between, since it
-- takes neither table. A capability is current when its generation is the
-- object's and the object is Live. Revoke is refused at Limit - 1, so End
-- always advances the generation.
-- Proved (level 2): every step keeps Invariant, so in every interleaving
-- Handles is the number of current capabilities held (the copy counted only
-- once it is installed and current), never negative, and the frames are
-- never freed while a current capability exists. Broken variants
-- (W4_Copy_Count.Broken): (a) the count ignores the generation; (b) Revoke
-- up to the limit, and "current" without the Live test: End saturates and a
-- capability of the last generation stays current.
-------------------------------------------------------------------------------
package W4_Copy_Count with SPARK_Mode is

   Generation_Limit : constant := 4;
   subtype Generation is Positive range 1 .. Generation_Limit;

   type Cap is record
      Present : Boolean := False;
      Gen     : Generation := 1;
   end record;

   type State is record
      Gen      : Generation := 1;
      Live     : Boolean := True;
      Handles  : Integer range -3 .. 4 := 2;
      Freed    : Boolean := False;
      Source, Revoker, Copy : Cap;
      Met      : Boolean := False;
      -- Between the meeting's install and its count.
      Counting : Boolean := False;
      -- Broken (b) only: "current" omits the Live test.
      Gen_Only : Boolean := False;
   end record;

   Initial : constant State :=
     (Gen => 1, Live => True, Handles => 2, Freed => False,
      Source => (Present => True, Gen => 1), Revoker => (Present => True, Gen => 1),
      Copy => (Present => False, Gen => 1), Met => False, Counting => False,
      Gen_Only => False);

   type Step is
     (Meet_Install, Meet_Count, Revoke, End_Object, Close_Source, Close_Revoker, Close_Copy);

   function Current (S : State; C : Cap) return Boolean is
     (C.Present and then C.Gen = S.Gen and then (S.Live or else S.Gen_Only));

   function Bit (B : Boolean) return Natural is (if B then 1 else 0);

   -- Current capabilities held and counted.
   function Counted (S : State) return Natural is
     (Bit (Current (S, S.Source)) + Bit (Current (S, S.Revoker))
      + Bit (Current (S, S.Copy) and then not S.Counting));

   function Safe (S : State) return Boolean is
     (S.Handles >= 0 and then (if S.Freed then Counted (S) = 0));

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then not S.Gen_Only
      and then S.Handles = Counted (S)
      and then (if S.Counting then
                  S.Copy.Present and then S.Source.Present
                  and then S.Copy.Gen = S.Source.Gen)
      and then (if S.Live then S.Gen <= Generation_Limit - 1)
      and then S.Source.Gen <= S.Gen and then S.Revoker.Gen <= S.Gen
      and then S.Copy.Gen <= S.Gen
      and then (if S.Freed then S.Handles = 0)
      and then (if not S.Met then not S.Copy.Present and then not S.Counting)
      and then (if not S.Live then S.Handles = 0));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Meet_Install  => S.Source.Present and then not S.Met,
        when Meet_Count    => S.Counting,
        when Revoke        => Current (S, S.Revoker) and then S.Gen < Generation_Limit - 1,
        when End_Object    => S.Live,
        when Close_Source  => S.Source.Present and then not S.Counting,
        when Close_Revoker => S.Revoker.Present,
        when Close_Copy    => S.Copy.Present and then not S.Counting);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled_Ok (S : State) return Boolean is
     (S.Handles = 0 and then S.Freed);

end W4_Copy_Count;
