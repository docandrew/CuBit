-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W3 (S3A-DESIGN.md sections 3 and 8): an adopted capability moved
-- at a meeting, racing the creator's exit, the sender's exit and the
-- receiver's close.
--
-- @description
-- Process A created the object; B holds an adopted capability to it (one
-- page reserved on B's account); C receives with a declared budget of one
-- adopted page (reserved on C's account before it blocked). The meeting is
-- one step under both table locks: the capability moves, C's budget becomes
-- the adoption, B's reservation is refunded; the object's adopter count
-- does not change. A's exit ends the object only with no adopter; with A
-- dead, the last adopter leaving ends it. B's exit closes what B's table
-- still holds and its account must then be empty; C's close refunds C.
-- Proved (level 2): every step keeps Invariant, so in every interleaving
-- the object never ends while an adopted capability is in a table (SYS-2),
-- the adopter count is the number of adopted capabilities held, and each
-- account's adoption reservation is exactly what its table and receive
-- hold (SYS-3; nothing leaks at an exit). Broken variants
-- (W3_Adopted_Move.Broken): (a) the sender's refund is a second step after
-- the table locks are released; (b) the adopter count is handed over in
-- two steps.
-------------------------------------------------------------------------------
package W3_Adopted_Move with SPARK_Mode is

   type Location is (In_Sender, In_Receiver, Gone);
   subtype Bit is Natural range 0 .. 1;

   type State is record
      Loc            : Location := In_Sender;
      Adopters       : Integer range -1 .. 2 := 1;
      Creator_Live   : Boolean := True;
      Ending         : Boolean := False;
      -- Adoption reservations: B's, C's held by capabilities, C's receive.
      Sender_Res     : Integer range -1 .. 1 := 1;
      Receiver_Res   : Integer range -1 .. 2 := 0;
      Receive_Held   : Integer range -1 .. 1 := 1;
      Sender_Alive   : Boolean := True;
      Receiving      : Boolean := True;
      -- The meeting happened (C's budget became the adoption).
      Met            : Boolean := False;
      Sender_Leak    : Boolean := False;
      -- The broken variants' meeting between its two steps.
      Second_Half    : Boolean := False;
   end record;

   Initial : constant State := (others => <>);

   type Step is
     (Meet, Meet_Second_Half, Creator_Exit, Sender_Exit, Receiver_Close, Receive_End);

   function Held_Adopted (S : State) return Bit is (if S.Loc = Gone then 0 else 1);

   function Safe (S : State) return Boolean is
     ((if S.Ending then S.Loc = Gone)
      and then not S.Sender_Leak
      and then S.Adopters >= 0 and then S.Sender_Res >= 0
      and then S.Receiver_Res >= 0 and then S.Receive_Held >= 0);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then not S.Second_Half
      and then S.Adopters = Held_Adopted (S)
      and then S.Sender_Res = (if S.Loc = In_Sender then 1 else 0)
      and then S.Receiver_Res = (if S.Loc = In_Receiver then 1 else 0)
      and then S.Receive_Held = (if S.Receiving and then not S.Met then 1 else 0)
      and then (if S.Loc = In_Receiver then S.Met)
      and then (if S.Loc = In_Sender then S.Sender_Alive)
      and then (if S.Ending then not S.Creator_Live)
      and then (if not S.Creator_Live and then S.Adopters = 0 then S.Ending));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Meet             => S.Loc = In_Sender and then S.Sender_Alive
                                 and then S.Receiving and then S.Receive_Held = 1
                                 and then not S.Second_Half,
        when Meet_Second_Half => S.Second_Half,
        when Creator_Exit     => S.Creator_Live,
        when Sender_Exit      => S.Sender_Alive and then not S.Second_Half,
        when Receiver_Close   => S.Loc = In_Receiver and then not S.Second_Half,
        when Receive_End      => S.Receiving and then not S.Second_Half);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   -- Every party done: nothing reserved, nothing held, the object ended.
   function Settled_Ok (S : State) return Boolean is
     (Safe (S) and then S.Loc = Gone and then S.Ending
      and then S.Sender_Res = 0 and then S.Receiver_Res = 0 and then S.Receive_Held = 0);

end W3_Adopted_Move;
