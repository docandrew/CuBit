-------------------------------------------------------------------------------
--  CuBit OS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Kernel Trust Domains runtime (CTX-001): owns the live Trust_Domains table
--  under leaf domainLock (order 5b), dispatches SYSCALL_CALL on CAP_DOMAIN,
--  enforces endpoint admission and the cross-domain CAP_MEMORY membrane, and
--  orchestrates subtree Freeze/Unfreeze and O(1) bulk Revoke + teardown.
--
--  @description
--  Lock order: domainLock is a strict leaf lock (order 5b — NEVER acquires
--  any other lock inside it). Heavy operations (Freeze, Unfreeze, Revoke)
--  update Trust_Domains.Domain_Table under domainLock, release domainLock,
--  and then coordinate Process.lock, Process.Created_Endpoints, and
--  Process.Memory_Objects with no nested domainLock held.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Capabilities;
with Domain_Identities;
with Trust_Domains;

package Process.Domains is

   --  Called once at boot (Process.setup), before any user process runs.
   procedure Setup (System_Shielded : Boolean := False);

   --  Called after ACPI MADT discovery (kmain), before APs enter the scheduler:
   --  maps each logical CPU to its physical SMT sibling (if any) using CPUID
   --  topology shift + CPU_Topology.Boot.CPUs APIC IDs.
   procedure Refresh_SMT_Topology;

   --  SMT core-scheduling admission (TD-6): returns False if scheduling PID on
   --  CPU would co-schedule a Shielded domain alongside a different domain on
   --  the same physical SMT core.
   function Can_Schedule_On_CPU (CPU : Natural; PID : ProcessID) return Boolean;

   --  Switch_Controller typestate + microarchitectural scrub (TD-6): drives
   --  Trust_Domains.Begin_Switch -> IBPB/VERW/L1D_FLUSH -> Record_Scrub_Done ->
   --  Commit_Switch before switching into user process Next_PID on CPU.
   --  Sets Wake_Sibling >= 0 when leaving a Shielded domain unblocks an SMT sibling.
   procedure Prepare_CPU_Switch
     (CPU          : Natural;
      Next_PID     : ProcessID;
      Wake_Sibling : out Integer);

   --  Records that CPU left user execution (keeping Current_Domain sticky so
   --  Shielded -> Idle -> Unshielded still scrubs!). Sets Wake_Sibling >= 0
   --  when the SMT sibling had deferred work waiting on this core.
   procedure Note_CPU_Idle (CPU : Natural; Wake_Sibling : out Integer);

   --  Immutable Trust Domain identity and slot of a process.
   function Identity_Of (PID : ProcessID) return Domain_Identities.Domain_Identity;
   function Slot_Of (PID : ProcessID) return Trust_Domains.Domain_Slot;

   --  Current epoch of a domain slot (under leaf domainLock).
   function Current_Epoch (S : Trust_Domains.Domain_Slot) return Trust_Domains.Domain_Epoch;

   --  True when PID belongs to a hardware-shielded domain.
   function Is_Shielded (PID : ProcessID) return Boolean;

   --  True when domain slot S is Active/Frozen and still at epoch E.
   function Is_Domain_Live
     (S : Trust_Domains.Domain_Slot;
      E : Trust_Domains.Domain_Epoch) return Boolean;

   --  Endpoint call admission (TD-3, TD-5): delegates to SPARK-proved
   --  Trust_Domains.Can_Call_Endpoint under leaf domainLock.
   function Can_Call_Endpoint
     (Caller_Slot     : Trust_Domains.Domain_Slot;
      Ep_Owner        : Trust_Domains.Domain_Slot;
      Ep_Epoch        : Trust_Domains.Domain_Epoch;
      Ep_Kind         : Trust_Domains.Endpoint_Kind;
      Ep_Bridge_Peer  : Trust_Domains.Domain_Slot_Or_None;
      Ep_Bridge_Epoch : Trust_Domains.Domain_Epoch := 1) return Boolean;

   --  True when Caller_Slot's domain is Frozen (used to report Domain_Frozen).
   function Is_Frozen (S : Trust_Domains.Domain_Slot) return Boolean;

   --  Whether an endpoint with (Ep_Owner, Ep_Epoch, Ep_Kind, Ep_Bridge_Peer,
   --  Ep_Bridge_Epoch) may be transferred into Target_Slot across a domain boundary.
   function Can_Transfer_Endpoint
     (Sender_Slot     : Trust_Domains.Domain_Slot;
      Receiver_Slot   : Trust_Domains.Domain_Slot;
      Ep_Owner        : Trust_Domains.Domain_Slot;
      Ep_Epoch        : Trust_Domains.Domain_Epoch;
      Ep_Kind         : Trust_Domains.Endpoint_Kind;
      Ep_Bridge_Peer  : Trust_Domains.Domain_Slot_Or_None;
      Ep_Bridge_Epoch : Trust_Domains.Domain_Epoch := 1) return Boolean;

   --  CAP_MEMORY cross-domain membrane check (TD-4): delegates to SPARK-proved
   --  Trust_Domains.Transfer_Memory_Cap under leaf domainLock.
   procedure Check_Memory_Transfer
     (Sender_Slot      : Trust_Domains.Domain_Slot;
      Receiver_Slot    : Trust_Domains.Domain_Slot;
      Ep_Owner         : Trust_Domains.Domain_Slot;
      Ep_Epoch         : Trust_Domains.Domain_Epoch;
      Ep_Kind          : Trust_Domains.Endpoint_Kind;
      Ep_Bridge_Peer   : Trust_Domains.Domain_Slot_Or_None;
      Direction        : Trust_Domains.Flow_Direction;
      Mode             : Trust_Domains.Cap_Transfer_Mode;
      Mem_Owner        : Trust_Domains.Domain_Slot;
      Mem_Epoch        : Trust_Domains.Domain_Epoch;
      Sealed_Export_RO : Boolean;
      Src_Rights       : Capabilities.CapabilityRights;
      Requested_Rights : Capabilities.CapabilityRights;
      Effective_Rights : out Capabilities.CapabilityRights;
      Result           : out Trust_Domains.Transfer_Result;
      Ep_Bridge_Epoch  : Trust_Domains.Domain_Epoch := 1);

   --  Kernel_Object_Calls: SYSCALL_CALL on a CAP_DOMAIN handle (Domain_ABI).
   procedure Call
     (Caller  : ProcessID;
      Cap     : Capabilities.Capability;
      Request : Message;
      Reply   : out Message);

   --  KERN-006 layer 2: ensure an Unstarted process's shared image is isolated
   --  to its final Trust Domain scope before Resume_Process lets it execute.
   procedure Ensure_Image_Scope (PID : ProcessID; OK : out Boolean);

   --  Hot-swap state snapshot (SEC_TRUST_DOMAINS).
   function Hot_Swap_State_Bytes return Unsigned_64;
   procedure Export_Hot_Swap_State
     (Dest      : System.Address;
      Max_Bytes : Unsigned_64;
      Written   : out Unsigned_64);
   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean);

end Process.Domains;
