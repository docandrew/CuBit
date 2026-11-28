-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Window W6 (S3A-DESIGN.md sections 4, 5 and 8): the object binding and a
-- mapping's holder binding, racing a Revoke of the object, an event that
-- signals the object binding, and S1's Revoke of the bound notification.
--
-- @description
-- The object binding records the binder's memory generation and the Wake
-- handle's notification generation. An event (a close) reads the binding
-- under the object lock: it is valid only while the binder's generation is
-- the object's; the signal is sent after the lock is released and S1 checks
-- the notification's generation. Revoke advances the object's generation:
-- a binding made by the revoker's own handle is re-stamped, any other is
-- cut (it gets one last signal); each marked mapping's holder binding gets
-- exactly one signal. Both initial states are explored (the binder is, or
-- is not, the revoker's handle).
-- Proved (level 2): every step keeps Invariant, so no event that happened
-- after a binding was cut is delivered through it, and a holder binding is
-- signalled at most once. Main also checks that every settled end has the
-- holder told of the Revoke, and a kept binding's event delivered (when
-- the notification was not revoked). The broken variant
-- (W6_Bindings.Broken) reads the binding without its generation.
-------------------------------------------------------------------------------
package W6_Bindings with SPARK_Mode is

   subtype Generation is Positive range 1 .. 2;
   type Event_Stage is (Not_Yet, Snapped, Done);
   subtype Count is Natural range 0 .. 2;

   type State is record
      Gen               : Generation := 1;
      Revoked           : Boolean := False;
      Binder_Is_Revoker : Boolean := False;
      Binder_Gen        : Generation := 1;
      N_Gen             : Generation := 1;
      -- The event's snapshot (under the object lock) and its delivery.
      Ev                : Event_Stage := Not_Yet;
      Ev_After_Cut      : Boolean := False;
      Ev_Delivered      : Count := 0;
      Late              : Count := 0;
      -- Revoke's own signals, sent after its lock is released.
      Revoke_Pending    : Boolean := False;
      Holder_Told       : Count := 0;
   end record;

   Kept_Initial : constant State := (Binder_Is_Revoker => True, others => <>);
   Cut_Initial  : constant State := (Binder_Is_Revoker => False, others => <>);

   type Step is (Event_Snap, Event_Signal, Revoke, Revoke_Signal, Notification_Revoke);

   -- The binding was cut: revoked, and not made by the revoker's handle.
   function Cut (S : State) return Boolean is (S.Revoked and then not S.Binder_Is_Revoker);

   function Safe (S : State) return Boolean is (S.Late = 0 and then S.Holder_Told <= 1);

   function Invariant (S : State) return Boolean is
     (Safe (S)
      and then (S.Binder_Gen = S.Gen) = not Cut (S)
      and then (S.Gen = 2) = S.Revoked
      and then (if S.Ev /= Not_Yet and then S.Ev_After_Cut then S.Ev = Done and then S.Ev_Delivered = 0)
      and then S.Ev_Delivered <= 1
      and then (if S.Ev /= Done then S.Ev_Delivered = 0)
      and then S.Holder_Told = (if S.Revoked and then not S.Revoke_Pending then 1 else 0)
      and then (if S.Revoke_Pending then S.Revoked));

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Event_Snap          => S.Ev = Not_Yet,
        when Event_Signal        => S.Ev = Snapped,
        when Revoke              => not S.Revoked,
        when Revoke_Signal       => S.Revoke_Pending,
        when Notification_Revoke => S.N_Gen = 1);

   procedure Apply (S : in out State; T : Step)
   with Pre  => Invariant (S) and then Enabled (S, T),
        Post => Invariant (S);

   function Settled_Ok (S : State) return Boolean is
     (Safe (S) and then S.Holder_Told = 1
      and then (if S.Binder_Is_Revoker and then S.N_Gen = 1 then S.Ev_Delivered = 1));

end W6_Bindings;
