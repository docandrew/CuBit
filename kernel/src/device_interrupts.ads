-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Message-signaled device interrupts (docs/msi-interrupts.md).
--
-- @description
-- The one live Device_Vectors table, its lock, and the interrupt path:
--  * allocate / release: the device manager, through its vector authority
--    capability (Syscall.Admin checks it), binds a block of vectors to a
--    driver and later frees it, after masking the device;
--  * retireProcess: a dying owner's vectors stop delivering at once but
--    stay reserved until released;
--  * deliver: an interrupt on a device vector signals the owner's bound
--    notification (Process.Notifications.Signal_Kernel) from IRQ context
--    after dropping the vector lock (or latches pending until bound).
-- Per-CPU, per-vector interrupt counts make delivery visible.
--
-- Lock order: vector lock is a leaf; never taken under Process.lock.
-- vector lock, never the reverse. deliver takes no vector lock: it reads one
-- entry (bound and retired transitions happen only while the device is
-- masked or its owner is gone).
-------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;

with Device_Vector_ABI;
with Process;
with Process.Notifications;

package Device_Interrupts with
    SPARK_Mode => Off  -- glue: the live table, its lock, per-CPU counters
is
    subtype Vector is Device_Vector_ABI.Device_Vector;
    subtype Block_Size is Device_Vector_ABI.Block_Size;

    type Allocation_Outcome is
      (Allocated, Vectors_Exhausted, Invalid_CPU);

    ---------------------------------------------------------------------------
    -- allocate
    -- Bind Count contiguous vectors to owner, delivered to the local APIC
    -- of CPU (the CPU the driver runs on). The caller holds owner's mailbox
    -- lock and has checked authority and that owner is live.
    ---------------------------------------------------------------------------
    procedure allocate (owner       : Process.ProcessID;
                        count       : Block_Size;
                        cpu         : Natural;
                        head        : out Vector;
                        destination : out Device_Vector_ABI.Destination_ID;
                        outcome     : out Allocation_Outcome);

    ---------------------------------------------------------------------------
    -- release
    -- Free the block that starts at head. Returns its count and the owner it
    -- was bound or retired from, so the caller can withdraw the owner's
    -- interrupt capability. False when head starts no block.
    ---------------------------------------------------------------------------
    procedure release (head     : Vector;
                       count    : out Block_Size;
                       owner    : out Unsigned_64;
                       released : out Boolean);

    -- Bind an allocated vector block starting at head to a PCI device
    -- Requester_ID (for platforms with programmable MSI translation such as
    -- ARM GICv3 ITS).
    procedure bindMSIDevice (head         : Vector;
                             count        : Block_Size;
                             requesterID  : Unsigned_16;
                             cpu          : Natural;
                             doorbellPhys : out Unsigned_64;
                             eventBase    : out Unsigned_32;
                             needsCustom  : out Boolean;
                             boundOK      : out Boolean);

    -- A process is being reclaimed: no more interrupts reach it.
    procedure retireProcess (pid : Process.ProcessID);

    -- Bind (or unbind when target.Bound is False) a badged notification to
    -- vector v owned by owner. Accepted is False when owner does not own v.
    -- wasPending is True when an interrupt arrived before binding and
    -- target.Bound is True (caller signals target after this call returns).
    procedure bindNotification
      (v          : Vector;
       owner      : Process.ProcessID;
       target     : Process.Notifications.Target;
       accepted   : out Boolean;
       wasPending : out Boolean);

    -- Interrupt context, after EOI.
    procedure deliver (v : Vector);

    -- Visibility (READ_DEVICE_VECTOR).
    function interruptCount (v : Vector) return Unsigned_64;
    function ownerIdentity (v : Vector) return Unsigned_64;
    function binding (v : Vector) return Device_Vector_ABI.Vector_Binding;

    -- Interrupts on vectors with no bound owner (released, retired, or a
    -- device programmed wrongly): counted, never delivered.
    function strayCount return Unsigned_64;

    -- Hot-swap state snapshot (SEC_DEVICE_VECTORS).
    function Hot_Swap_State_Bytes return Unsigned_64;
    procedure Export_Hot_Swap_State
      (Dest      : System.Address;
       Max_Bytes : Unsigned_64;
       Written   : out Unsigned_64);
    procedure Adopt_Hot_Swap_State
      (Src   : System.Address;
       Bytes : Unsigned_64;
       OK    : out Boolean);
end Device_Interrupts;
