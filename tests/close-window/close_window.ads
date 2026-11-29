-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- A model of closing a handle whose close ends an object (IPC revision 2,
-- S2b slice 1 review): an endpoint's receive right, a notification's Wait
-- handle, an unanswered reply.
--
-- @description
-- The holder closes the handle; another process may kill it at any time
-- it is off a spinlock (the kernel preempts in kernel mode, and a killed
-- thread that leaves the CPU is reapable). The reap runs the teardown,
-- which ends the objects whose handles are still in the table
-- (Release_Held). The design closes in one hold of the object's lock:
-- the handle is dropped from the table and the object ended together, so
-- no reap falls between them. Each procedure is one critical section;
-- Invariant (proved, level 2, for Mode = None) says the object is live
-- only while its handle is in the table, so it is never orphaned.
--
-- The broken variant (Drop_Then_End: the drop in one hold, the end in a
-- later one, as before the review) must break it: a reap between the two
-- leaves the object live with nothing to end it (main.adb).
-------------------------------------------------------------------------------
package Close_Window with SPARK_Mode is

    type Breakage is (None, Drop_Then_End);
    type Closer_Step is (Not_Yet, Dropped, Done);

    type State is record
        In_Table : Boolean := True;    -- the handle is in the holder's table
        Live     : Boolean := True;    -- the object has not ended
        Closer   : Closer_Step := Not_Yet;
        Reaped   : Boolean := False;   -- the holder was killed and torn down
    end record;

    Initial : constant State := (others => <>);

    function Invariant (S : State) return Boolean is
      ((if S.Live then S.In_Table)
       and then (if S.Reaped then not S.Live and then not S.In_Table));

    function Can_Close (S : State) return Boolean is
      (not S.Reaped and then S.Closer /= Done);
    procedure Close (S : in out State; Mode : Breakage)
      with Pre  => Invariant (S) and then Can_Close (S),
           Post => (if Mode = None then Invariant (S));

    -- A kill takes effect only off every spinlock: between holds.
    function Can_Reap (S : State) return Boolean is (not S.Reaped);
    procedure Reap (S : in out State)
      with Pre  => Invariant (S) and then Can_Reap (S),
           Post => Invariant (S);

end Close_Window;
