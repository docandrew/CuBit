with Owned_Reservation_Policy;
with Owned_Memory_ABI;
-- Owned memory: the one region API (ABI-002, three system calls).
--
--   Reserve       page-aligned virtual capacity in the owned aperture, no RAM;
--   Change_Range  one operation on a page range of one live region:
--                 Commit (fresh zero pages, read/write), Decommit (drop the
--                 frames, keep the range reserved), or set the access of
--                 committed pages (inaccessible, read-only, read/write);
--   Release       retire every committed page, then the region.
--
-- Each call does one thing; there are no flags. The arithmetic (range
-- admission, decoding, run splits, the access ceiling) is proved in
-- Owned_Reservation_Policy; this unit is the adapter that applies it to
-- page tables and frame lists, and is tested natively, not proved.
--
-- Commit is explicit, not on demand. Chosen (2026-11-11): a refused commit
-- is a clean failure at the call (CuAlloc returns null, the runtime raises
-- Storage_Error) instead of a kill at an arbitrary first touch; the page
-- fault path stays out of the owned-memory registry and its global lock;
-- and the records stay one per committed run instead of one per touched
-- page. Decommit therefore makes a range fault until it is committed
-- again, which then gives zero pages (madvise(MADV_DONTNEED) with explicit
-- recommit).
--
-- CPU-only memory: no GPU mapping or DMA authority is created. Grants of
-- owned pages pin their frames: decommit or release of the owner's mapping
-- never invalidates a receiver's acquisition; the frame (and its quota
-- charge) returns when the last pin goes.
--
-- Callers own a live execution pin for PID. No caller holds addressSpaceLock.
package Process.Owned_Memory is
   -- Alignment: the base's (Owned_Reservation_Policy.Valid_Alignment; 0 is
   -- a page); an invalid one is refused. Base is 0 on refusal, and Why says
   -- why (Owned_Memory_ABI; meaningless on success, as for the others).
   procedure Reserve (PID : ProcessID; Bytes, Alignment : Unsigned_64; Base : out Unsigned_64;
                      Why : out Owned_Memory_ABI.Refusal);

   -- The range [Address, Address + Bytes) must lie in one live region of
   -- PID. Commit: every page of the range unbacked, any size (MEM-007: the
   -- kernel backs it in locked steps of Owned_Reservation_Policy.
   -- Maximum_Commit_Bytes, with lock breaks and interrupt windows between
   -- them); all or nothing.
   -- Decommit: backed pages of the range are dropped, unbacked ones
   -- ignored; all or nothing unless a page-table retirement fails, which
   -- quarantines that run (retained until the process exits). Access
   -- operations: every page of the range committed; never executable.
   procedure Change_Range (PID : ProcessID; Address, Bytes : Unsigned_64;
                           Operation : Owned_Reservation_Policy.Range_Operation;
                           Success : out Boolean; Why : out Owned_Memory_ABI.Refusal);

   -- Exact base and capacity of a live region. The region is quarantined
   -- at once, then its pages retired in steps of at most
   -- Owned_Reservation_Policy.Pages_Per_Locked_Step, the locks given back
   -- between steps. A failed run retirement retains the region and the
   -- backing not yet retired.
   procedure Release (PID : ProcessID; Base, Bytes : Unsigned_64; Success : out Boolean;
                      Why : out Owned_Memory_ABI.Refusal);

   -- Demand-zero page fault handling for Owned_Memory regions marked with
   -- Demand_Read_Only / Demand_Read_Write / Demand_Read_Execute. Explicit
   -- regions (e.g. CuAlloc) have no Demand records and return Outside_Demand,
   -- preserving use-after-decommit faults. Strict W^X and process frame
   -- quotas are enforced. Caller must hold NO locks (preserves lock order:
   -- grantLock -> Registry_Lock -> addressSpaceLock -> buddy).
   type Fault_Decision is
     (Outside_Demand, Mapped, Write_Denied, Execute_Denied, Out_Of_Memory);

   procedure Try_Fault_Page
     (PID      : ProcessID;
      Addr     : Unsigned_64;
      Write    : Boolean;
      Execute  : Boolean;
      Decision : out Fault_Decision;
      Result   : out Page_Allocation_Result);

   -- Legacy physical mappers must hold this lock from alias admission through
   -- publication. Order: mailbox/grant -> owned-memory -> address-space -> buddy.
   procedure Lock;
   procedure Unlock;
   function Physical_Conflict (Base, Bytes : Unsigned_64) return Boolean;
   -- Requires Lock. This scans retained frame inventory, not inferred PTE ownership.

   -- Requires Lock throughout process frame-list reclamation. Call after that
   -- list is freed, before unlocking or reusing PID. Caller guarantees the
   -- address space is quiescent and closed to new mapping admission.
   -- Retired counts the regions the process left behind.
   procedure Forget_Exited (PID : ProcessID; Retired : out Natural);

   -- Kernel-verified read-only immutability seal (KERN-006 layer 2): returns a
   -- non-zero monotonic seal ID if [Address, Address + Bytes) lies entirely
   -- inside one live owned region of PID whose pages are 100% committed,
   -- hardware read-only, and have zero external pins since the last seal. Any
   -- Change_Range, Release, Discard, or writable Memory_Object wrap clears the
   -- seal immediately. Returns 0 when not sealed.
   function Lookup_Read_Only_Seal
     (PID : ProcessID; Address, Bytes : Unsigned_64) return Unsigned_64;

   -- Clear any read-only seal on live regions of PID overlapping
   -- [Address, Address + Bytes). Called before creating a writable wrap.
   procedure Invalidate_Seal (PID : ProcessID; Address, Bytes : Unsigned_64);

   -- Hot-swap state snapshot (SEC_OWNED_MEMORY): preserves per-process
   -- Owned_Record_Tables roots (whose blocks & FrameLists.NodePtrs live in
   -- the linear map).
   function Hot_Swap_State_Bytes return Unsigned_64;
   procedure Export_Hot_Swap_State
     (Dest      : System.Address;
      Max_Bytes : Unsigned_64;
      Written   : out Unsigned_64);
   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean);
end Process.Owned_Memory;
