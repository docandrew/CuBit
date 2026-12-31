------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Process control by handle (CAP-002): spawning, installing a child's
--  startup capabilities, starting, stopping and placing processes, and
--  the device manager's per-child resources.
--
--  @description
--  Every call names the authority it relies on. Process authority is a
--  Process handle naming the target (SPAWN gives the spawner one per child)
--  or the device manager's wildcard root (and procmgr's copy of it).
--  Startup capabilities are materialized in the launcher's table and moved
--  into the child in its initial Bootstrap_ABI meeting after Resume.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System_Publications;
with CuBit.Process_IDs;
with CuBit.Startup_Tables;

package CuBit.Handles.Control is

   subtype Process_ID is CuBit.Process_IDs.Process_ID;

   ---------------------------------------------------------------------------
   --  Spawning
   ---------------------------------------------------------------------------
   type Spawned_Child is record
      Child              : Process_ID := CuBit.Process_IDs.No_Process;
      Control            : Process := No_Process;     --  all rights
      Mailbox            : Endpoint := No_Endpoint;   --  untagged, may badge
      --  The child's own handles, for its startup table.
      Child_Self         : Foreign_Handle;
      Child_Self_Process : Foreign_Handle;
      Child_Self_Recv    : Foreign_Handle;
   end record;

   type Spawn_Result (Spawned : Boolean := False) is record
      case Spawned is
         when True  => Value : Spawned_Child;
         when False => Why   : Refusal := ABI.Invalid_Argument;
      end case;
   end record;

   --  Create a suspended process from the ELF image at Image (Bytes long),
   --  named Name (at most a process name's length), whose parent is Parent
   --  (No_Process: the caller), with the handle limit Limit.
   function Spawn
     (Authority : Process;
      Image     : System.Address;
      Bytes     : Unsigned_64;
      Name      : String;
      Parent    : Process_ID;
      Limit     : CuBit.Startup_Tables.Handle_Limit) return Spawn_Result;

   --  Derive a narrowed/badged copy of one of this process's capabilities into
   --  this process's own table (returning its raw handle word or the exact
   --  kernel refusal). Launchers use this to materialize capabilities for a
   --  child before moving them in the bootstrap meeting.
   type Derive_Result (Derived : Boolean := False) is record
      case Derived is
         when True  => Word : Unsigned_64 := ABI.No_Handle;
         when False => Why  : Refusal := ABI.Invalid_Argument;
      end case;
   end record;
   function Derive_Handle (Copy : Derivation) return Derive_Result;

   --  Build a read-only-shareable CAP_MEMORY object containing Bytes copied
   --  from Block (0 bytes => returns No_Handle with OK = True).
   procedure Make_Envelope_Memory
     (Block    : System.Address;
      Bytes    : Unsigned_64;
      Mem_Word : out Unsigned_64;
      OK       : out Boolean);
   procedure Close_Envelope_Memory (Mem_Word : in out Unsigned_64);

   --  Deliver Batch 0 (Envelope_Label carrying Envelope_Mem / Envelope_Bytes,
   --  when Expect_Envelope is True) followed by queued bootstrap handle words
   --  to a newly resumed child over its endpoint (Bootstrap_ABI), moving each
   --  queued handle out of this process's table into the child's. Any unmoved
   --  words are closed on failure.
   type Bootstrap_Words is array (Positive range <>) of Unsigned_64;
   function Deliver_Bootstrap
     (Target          : Endpoint;
      Words           : in out Bootstrap_Words;
      Count           : Natural;
      Deadline_Ms     : Unsigned_64;
      Max_Batch       : Positive := ABI.Max_Message_Handles;
      Envelope_Mem    : Unsigned_64 := ABI.No_Handle;
      Envelope_Bytes  : Unsigned_64 := 0;
      Expect_Envelope : Boolean := False) return Boolean;
   procedure Close_Bootstrap (Words : in out Bootstrap_Words; Count : Natural);

   --  Raw handle word of an allocated interrupt capability (to enqueue for
   --  move into a child during bootstrap).
   function Interrupt_Word (Item : Interrupt) return Unsigned_64;

   --  A copy of one of this process's own capabilities in its own table
   --  (DERIVE_CAPABILITY): a badged endpoint to keep, a narrower range to
   --  pass on. The null handle when the kernel refuses, or when Copy is not
   --  of the result's kind.
   function Derive (Copy : Derivation) return Endpoint;
   function Derive (Copy : Derivation) return Notification;
   function Derive (Copy : Derivation) return Device_Memory;
   function Derive (Copy : Derivation) return IO_Ports;
   function Derive (Copy : Derivation) return Interrupt;
   function Derive (Copy : Derivation) return Scheduling;
   function Derive (Copy : Derivation) return Process;

   --  The word of a handle placed in another process: what that process's
   --  startup table records. It names nothing in this process.
   function Table_Word (Item : Foreign_Handle) return Unsigned_64;

   ---------------------------------------------------------------------------
   --  Lifecycle and placement. True on success.
   ---------------------------------------------------------------------------
   --  Start a suspended child. Max_Frames 0 is unlimited; CPU_Quota is the
   --  quota in µs (low 32 bits) and its period (high 32 bits), 0 unlimited.
   --  Publications names optional kernel publication pages granted to Target
   --  (System_Publications bits). When Expect_Envelope is True, the kernel
   --  passes the child's self-recv handle in RSI so _start receives Batch 0.
   function Resume
     (Target          : Process_ID;
      Authority       : Process;
      Max_Frames, CPU_Quota : Unsigned_64;
      Publications    : Unsigned_64 := System_Publications.No_Publications;
      Expect_Envelope : Boolean := False;
      Owned_Execute   : Boolean := False) return Boolean;
   function Kill (Target : Process_ID; Authority : Process) return Boolean;
   --  Process control & lifecycle Calls on CAP_PROCESS (IPC revision 2, E3;
   --  Process_Event_ABI): 0 accepted, Busy_Word busy, else refused. Authority
   --  may be No_Process for the target's own launcher.
   Busy_Word : constant Unsigned_64 := Unsigned_64'Last - 1;
   procedure Use_Self_Process (Authority : Process);
   function Send_Control
     (Target : Process_ID; Kind : Unsigned_64; Authority : Process) return Unsigned_64;

   --  Non-blocking pop of one pending control message (Kind, Sender) for this
   --  process via Call on Self_Process.
   procedure Take_Control
     (Kind   : out Unsigned_64;
      Sender : out Process_ID;
      Found  : out Boolean);

   --  Non-blocking pop of the next unread exit or fault report for this
   --  process via Call on Self_Process (or Process_Root).
   procedure Take_Next_Report
     (Label          : out Unsigned_32;
      Length         : out Unsigned_8;
      W0, W1, W2, W3 : out Unsigned_64;
      Found          : out Boolean);

   --  Bind a badged notification Wake handle word (0 to unbind) to receive
   --  wakes when controls or exit/fault reports arrive for this process.
   function Bind_Control_Notification (Waker_Word : Unsigned_64) return Boolean;
   function Bind_Reports_Notification (Waker_Word : Unsigned_64) return Boolean;

   --  Register procmgr's endpoint for session-child exit notices (IPC
   --  revision 2, E4). When With_Wake is True, also bind a thread-bound
   --  notification with procmgr so blocking waits wake immediately on exit.
   procedure Bind_Launch_Notices (Service : Endpoint; With_Wake : Boolean := False);
   function Has_Launch_Notices return Boolean;
   function Launch_Notice_Wake_Bound return Boolean;
   function Launch_Notice_Drain_Pending return Boolean;
   --  When Defer is True, CuBit.Messages leaves exit-notice IPC polling to the
   --  caller (e.g., an async worker thread watching Notice_Root_Badge) so its
   --  main event loop never blocks on procmgr during slow spawns.
   procedure Defer_Launch_Notices (Defer : Boolean);
   function Launch_Notices_Deferred return Boolean;

   --  Non-blocking pop of one queued session-child exit notice from procmgr
   --  via Call (CuBit.Launch_Handles.Take_Exit_Notice_Op).
   procedure Take_Exit_Notice
     (Label           : out Unsigned_32;
      Length          : out Unsigned_8;
      Tag             : out Unsigned_64;
      W0, W1, W2      : out Unsigned_64;
      Found           : out Boolean;
      From_Wake_Badge : Boolean := False);

   --  Contiguous DMA pages mapped into Target at Virtual (see the kernel's
   --  ALLOC_DMA): the physical address, or Unsigned_64'Last.
   function Allocate_DMA
     (Target : Process_ID; Authority : Process;
      Order, Virtual, Mode, Ceiling : Unsigned_64) return Unsigned_64;

   --  The same, for one PCI function's DMA (IOMMU-001): the block is mapped
   --  into that function's IOMMU domain only (DMA_Allocation_ABI), and the
   --  domain is bound to Target. Config is the caller's PCI configuration
   --  ports (0CF8h .. 0CFFh), the authority to name a function's domain.
   function Allocate_Device_DMA
     (Target : Process_ID; Authority : Process;
      Order, Virtual, Mode, Ceiling : Unsigned_64;
      Requester : Unsigned_16; Config : IO_Ports) return Unsigned_64;

   --  Reclaim retained DMA allocations belonging to a driver incarnation that
   --  gracefully quiesced hardware before exiting (live GPU hot-swap).
   --  Returns the number of reclaimed blocks, or Unsigned_64'Last on refusal.
   function Release_Quiesced_DMA
     (Target : Process_ID; Authority : Process) return Unsigned_64;

   --  Map pages into Target: boot-image pages (Kind_Boot_Image, Source a
   --  byte offset; Region unused) or device pages Region covers
   --  (Kind_Device / Kind_Device_WC / Kind_Device_WC_Large, Source a physical
   --  address).
   Kind_Boot_Image      : constant Unsigned_64 := ABI.Map_Into_Boot_Module;
   Kind_Device          : constant Unsigned_64 := ABI.Map_Into_Device;
   Kind_Device_WC       : constant Unsigned_64 := ABI.Map_Into_Device_WC;
   Kind_Device_WC_Large : constant Unsigned_64 := ABI.Map_Into_Device_WC_Large;
   function Map_Into
     (Target : Process_ID; Authority : Process; Region : Device_Memory;
      Source, Virtual, Pages, Kind : Unsigned_64) return Boolean;

   --  Read the process list into Buffer (Bytes long, CuBit.Process_List
   --  entries): the entry count, or Unsigned_64'Last. A Call on the
   --  process-list object (Process_List_ABI), which only procmgr holds.
   function Process_List
     (Authority : Process_Listing; Buffer : System.Address; Bytes : Unsigned_64)
      return Unsigned_64;

   ---------------------------------------------------------------------------
   --  Device interrupts (the device manager).
   ---------------------------------------------------------------------------
   type Vector_Block (Allocated : Boolean := False) is record
      case Allocated is
         when True =>
            Allocation : Unsigned_64; --  Device_Vector_ABI word
            Owner      : Interrupt;   --  CAP_IRQ in caller's table (moved to owner)
         when False =>
            Why        : Refusal := ABI.Invalid_Argument;
      end case;
   end record;

   function Allocate_Vectors
     (Owner : Process_ID; Control : Process; Count, CPU : Unsigned_64;
      Authority : Interrupt) return Vector_Block;
   function Release_Vectors (First : Unsigned_64; Authority : Interrupt) return Boolean;
   --  A Device_Vector_ABI field, or Unsigned_64'Last.
   function Read_Vector (Vector, Field : Unsigned_64; Authority : Interrupt)
     return Unsigned_64;

   type MSI_Device_Binding is record
      Bound        : Boolean := False;
      Needs_Custom : Boolean := False;
      Doorbell     : Unsigned_64 := 0;
      Event_Base   : Unsigned_32 := 0;
   end record;

   function Bind_MSI_Device
     (Head, Count : Unsigned_64; Requester_ID : Unsigned_16; CPU : Unsigned_64;
      Authority : Interrupt) return MSI_Device_Binding;

   --  Probe-kernel-only request (S4b.3; unknown on normal kernels).
   procedure Probe_Request (Text : String);

   --  Legacy interrupt lines: CuBit.Handles.Lines.

end CuBit.Handles.Control;
