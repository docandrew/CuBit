------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-verified Dekker sleep/wake typestate guard for
--  CuBit.Foundation.Service.
--
--  @description
--  Mirrors CuBit.Block_Ring_Layout.Wait_Guard for general services that arm
--  shared-memory rings or doorbells in Before_Sleep and disarm them in
--  After_Sleep. Keeping Guard private makes it impossible for a service loop
--  to enter Receive_Request_Armed or Wait_Activity_Armed without stepping
--  through Begin_Prepare -> Before_Sleep -> Mark_Armed -> Authorize -> Sleep
--  -> After_Sleep -> Finish_Sleep, and prevents any intervening IPC poll from
--  consuming a bound notification wake after doorbells are armed.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Foundation.Sleep_Guard with
   Pure,
   SPARK_Mode => On
is
   type Sleep_Phase is (Idle, Preparing, Armed, Sleeping);

   type Guard is private;

   function Phase (G : Guard) return Sleep_Phase;

   function Is_Idle (G : Guard) return Boolean is
     (Phase (G) = Idle);

   function Sleep_Ready (G : Guard) return Boolean is
     (Phase (G) = Armed);

   function Begin_Prepare return Guard
   with
     Post => Phase (Begin_Prepare'Result) = Preparing
             and then not Sleep_Ready (Begin_Prepare'Result);

   procedure Mark_Armed (G : in out Guard)
   with
     Pre  => Phase (G) = Preparing,
     Post => Sleep_Ready (G);

   procedure Abort_Prepare (G : in out Guard)
   with
     Pre  => Phase (G) in Preparing | Armed,
     Post => Is_Idle (G);

   procedure Enter_Sleep (G : in out Guard)
   with
     Pre  => Sleep_Ready (G),
     Post => Phase (G) = Sleeping;

   procedure Finish_Sleep (G : in out Guard)
   with
     Pre  => Phase (G) = Sleeping,
     Post => Is_Idle (G);

   --  Ghost theorem: a guard reaches Sleep_Ready only after Begin_Prepare and
   --  Mark_Armed, and both Abort_Prepare and Enter_Sleep -> Finish_Sleep
   --  restore Is_Idle.
   procedure Lemma_Sleep_Protocol_Round_Trip
   with
     Ghost,
     Global => null;

private

   type Guard is record
      Current : Sleep_Phase := Idle;
   end record;

   function Phase (G : Guard) return Sleep_Phase is (G.Current);

   function Begin_Prepare return Guard is ((Current => Preparing));

end CuBit.Foundation.Sleep_Guard;
