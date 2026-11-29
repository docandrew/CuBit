-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary Kernel-object charges (IPC revision 2, S2b): created endpoints
-- and notifications, charged to the process that pays for each and given
-- back to that same life of its PID (Object_Charges, proved).
--
-- @description
-- Each process record holds its account (Process.charges). One leaf lock
-- (PLAN-V2 1.3 level 5, the account-ledger lock) serializes every account:
-- nothing is taken under it.
--
-- A payer is (PID, Life): Life is the process generation it was charged
-- under. Refund looks the PID up once and changes nothing for an absent
-- record, another life of the PID, or a closed account, so a refund that
-- comes late, after the PID was reused, never lands on its next process.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Object_Charges;

package Process.Charges is

    type Payer is record
        PID  : ProcessID := NO_PROCESS;
        Life : Object_Charges.Life := Object_Charges.No_Life;
    end record;
    No_Payer : constant Payer := (PID => NO_PROCESS, Life => Object_Charges.No_Life);

    -- Once, at boot (Process.setup).
    procedure Setup;

    -- One unit of Kind for the running process pid (its threads run, so its
    -- generation is its own), at most Limit held. who is No_Payer if
    -- refused (the limit, or its account is closed).
    procedure Charge (pid   : ProcessID;
                      Kind  : Object_Charges.Object_Kind;
                      Limit : Object_Charges.Held_Count;
                      who   : out Payer);

    -- One unit of Kind back to who; nothing for No_Payer, an absent record,
    -- another life of the PID, or a closed account.
    procedure Refund (who : Payer; Kind : Object_Charges.Object_Kind);

    -- Teardown, after every object pid ends has ended: close its account.
    -- left: what it still held, each unit an object orphaned without the
    -- handle that ends it; who: the payer those objects name.
    procedure Close (pid : ProcessID; left : out Object_Charges.Held_Counts; who : out Payer);

end Process.Charges;
