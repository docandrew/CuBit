-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Kernel-object charges of one process (IPC revision 2, S2b): how
-- many created endpoints and notifications it pays for, and for which life
-- of its PID.
--
-- @description
-- A charge is taken by the process that creates an object and comes back
-- when the object ends. A refund names the payer as (PID, Life): Life is
-- the payer's process generation when it was charged. The account of a
-- PID's next life starts empty with Life 0 (the record is reset), takes the
-- new generation at its first charge, and so never matches a refund meant
-- for an earlier life: a late refund to a reused PID changes nothing.
--
-- Close, at teardown, ends the account: it reports what was still held
-- (each unit an object orphaned without the handle that ends it) and no
-- later charge or refund changes it.
--
-- The all-zero record is the empty, open account, so a process record
-- reset by memset starts with one. The kernel keeps the account under one
-- leaf lock (PLAN-V2 1.3 level 5, Process.Charges).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Object_Charges with SPARK_Mode => On is

    type Object_Kind is (Endpoint_Object, Notification_Object);

    -- At least every kind's per-process limit (endpoints 15, notifications
    -- 128; checked where the limits are used).
    Largest_Limit : constant := 128;
    type Held_Count is range 0 .. Largest_Limit;
    type Held_Counts is array (Object_Kind) of Held_Count;

    -- A process generation (Capabilities.Generation); 0 is never one.
    subtype Life is Unsigned_32;
    No_Life : constant Life := 0;

    type Account is record
        -- The generation charged under, from the first charge; No_Life
        -- before it.
        Charged_Life : Life := No_Life;
        Closed       : Boolean := False;
        Held         : Held_Counts := [others => 0];
    end record;

    Empty : constant Account :=
      (Charged_Life => No_Life, Closed => False, Held => [others => 0]);

    -- The process of generation Current asks for one unit of Kind, at most
    -- Limit held. Granted only while the account is open and has not been
    -- charged under another life.
    procedure Charge (A       : in out Account;
                      Kind    : Object_Kind;
                      Current : Life;
                      Limit   : Held_Count;
                      Granted : out Boolean)
    with Pre  => Current /= No_Life,
         Post => Granted =
                   (not A'Old.Closed
                    and then (A'Old.Charged_Life = No_Life
                              or else A'Old.Charged_Life = Current)
                    and then A'Old.Held (Kind) < Limit)
                 and then (if Granted
                           then A = (A'Old with delta
                                       Charged_Life => Current,
                                       Held => [A'Old.Held with delta
                                                  Kind => A'Old.Held (Kind) + 1])
                           else A = A'Old);

    -- One unit of Kind comes back to the payer of life Payer_Life. Matched:
    -- the account is open, charged under that life, and holds one; else it
    -- is unchanged (an earlier or later life of the PID, or a closed one).
    procedure Refund (A          : in out Account;
                      Kind       : Object_Kind;
                      Payer_Life : Life;
                      Matched    : out Boolean)
    with Post => Matched =
                   (not A'Old.Closed and then Payer_Life /= No_Life
                    and then A'Old.Charged_Life = Payer_Life
                    and then A'Old.Held (Kind) > 0)
                 and then (if Matched
                           then A = (A'Old with delta
                                       Held => [A'Old.Held with delta
                                                  Kind => A'Old.Held (Kind) - 1])
                           else A = A'Old);

    -- Teardown: Left is what was still held; the account is closed and
    -- empty, and keeps its life for the report.
    procedure Close (A : in out Account; Left : out Held_Counts)
    with Post => Left = A'Old.Held
                 and then A = (Charged_Life => A'Old.Charged_Life, Closed => True,
                               Held => [others => 0]);

    function Leaked (Left : Held_Counts) return Boolean is
      (for some K in Object_Kind => Left (K) /= 0);

end Object_Charges;
