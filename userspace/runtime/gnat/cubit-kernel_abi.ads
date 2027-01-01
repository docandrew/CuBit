------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The kernel's system-call numbers and IPC message layout, as code without
--  an Ada run-time library (the libc's Ada, docs/c-removal.md) uses them.
--
--  @description
--  CuBit.Messages has these too but needs the user runtime. A hosted test
--  (tests/libc-ada) checks every system call here against the kernel's own
--  enumeration (kernel/src/syscall.ads). Grows as the libc's C is replaced.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Identities;
with Endpoint_ABI;
with Notification_ABI;

package CuBit.Kernel_ABI with Pure, SPARK_Mode is

   subtype System_Call is Unsigned_64;

   --  Contiguous 1 .. 14 kernel ABI (0 is invalid).
   --  1 .. 6: IPC
   Call_Endpoint                : constant System_Call := Endpoint_ABI.Call_Number;
   Reply_Recv                   : constant System_Call := Endpoint_ABI.Reply_Recv_Number;
   Wait_One                     : constant System_Call := Notification_ABI.Wait_System_Call;
   Wake                         : constant System_Call := Notification_ABI.Wake_System_Call;
   Close_Handle                 : constant System_Call := 6;

   --  7 .. 10: Process & Thread Lifecycle
   Exit_Process                 : constant System_Call := 7;
   Yield                        : constant System_Call := 8;
   --  Entry, stack pointer, argument (RDI), FS base, exit word.
   Thread_Create                : constant System_Call := 9;
   Thread_Exit                  : constant System_Call := 10;

   --  11 .. 13: Owned memory, one region API (kernel Process.Owned_Memory,
   --  ABI-002; CuBit.Owned_Reservations wraps it). Reserve_Owned_Region (bytes,
   --  alignment): page-aligned capacity, no RAM; the base is a multiple of
   --  the alignment (0: a page; else a power of two up to 1 GiB), or 0.
   --  Change_Owned_Range (address, bytes, Owned_Range_Operation): one
   --  operation on a page range of one region; 0, or Failed.
   --  Release_Owned_Region (base, bytes): the exact region; 0, or Failed.
   Reserve_Owned_Region         : constant System_Call := 11;
   Change_Owned_Range           : constant System_Call := 12;
   Release_Owned_Region         : constant System_Call := 13;
   --  CHANGE_OWNED_RANGE's operation; the wire value is the position
   --  (kernel Owned_Reservation_Policy.Range_Operation). Commit: fresh zero
   --  pages, read/write, over a range with no committed page. Decommit:
   --  the frames go back, the range stays reserved and faults until it is
   --  committed again (then zero). The others set the access of committed
   --  pages; owned memory is never executable.
   --  Discard (MADV_DONTNEED): committed pages read zero from then on and
   --  keep their access; reserved pages stay reserved.
   --  Make_Read_Execute (wire 6): strict W^X read+execute for executables that
   --  declared owned_execute => true in their signed manifest; never RWX.
   --  Demand_Read_Only / Demand_Read_Write / Demand_Read_Execute (wires 7..9):
   --  demand-zero backing (0 physical frames upfront; faulted in on touch)
   --  with strict W^X access, updating any already-committed pages in range.
   type Owned_Range_Operation is
     (Commit, Decommit, Make_Inaccessible, Make_Read_Only, Make_Read_Write, Discard,
      Make_Read_Execute, Demand_Read_Only, Demand_Read_Write, Demand_Read_Execute);

   --  What a call returns when it fails or has nothing to give.
   Failed : constant Unsigned_64 := Unsigned_64'Last;
   --  Not accepted now, but may be later; the caller keeps its request
   --  (SEND_CONTROL when the target's sender slots are full).
   Busy : constant Unsigned_64 := Unsigned_64'Last - 1;
   --  The deadline that never comes.
   Forever : constant Unsigned_64 := Unsigned_64'Last;

   --  Private futex results (Notification_ABI).
   Futex_Woken     : constant Unsigned_64 := Notification_ABI.Woken;
   Futex_Retry     : constant Unsigned_64 := Notification_ABI.Retry;
   Futex_Timed_Out : constant Unsigned_64 := Notification_ABI.Timed_Out;

   --  The service role netstack registers (CuBit.Messages.DRIVER_NETSTACK).
   Driver_Netstack   : constant := 3;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   --  A message (kernel Process.Message, 56 bytes).
   type Message_Words is array (0 .. 3) of Unsigned_64;
   type Message is record
      Label         : Unsigned_32 := 0;
      Length        : Unsigned_8 := 0;
      Flags         : Unsigned_8 := 0;
      Reserved      : Unsigned_16 := 0;
      Authority     : Unsigned_64 := 0;   --  kernel-stamped
      Words         : Message_Words := [others => 0];
      Sender_Domain : Domain_Identities.Domain_Identity :=
                        Domain_Identities.No_Domain;  --  kernel-stamped (CTX-001)
   end record;
   for Message use record
      Label         at 0 range 0 .. 31;
      Length        at 4 range 0 .. 7;
      Flags         at 5 range 0 .. 7;
      Reserved      at 6 range 0 .. 15;
      Authority     at 8 range 0 .. 63;
      Words         at 16 range 0 .. 255;
      Sender_Domain at 48 range 0 .. 63;
   end record;
   Message_Bytes : constant := 56;
   pragma Compile_Time_Error (Message'Size /= Message_Bytes * 8,
                              "the IPC message ABI is 56 bytes");

   --  Shared-memory grants (SYSCALL_CREATE_SHARED_MEMORY_GRANT_*).
   Grant_Read_Only : constant := 0;
   Grant_Read_Write : constant := 1;
   --  Added to the above: the recipient (procmgr) may derive grants from it.
   Grant_Forwardable : constant := 2;
   Grant_Forwardable_Read_Write : constant := Grant_Forwardable + Grant_Read_Write;
   --  Added to the above: post grant lifecycle events for it
   --  (CuBit.Control_Events; docs/data-plane.md).
   Grant_Notify : constant := 4;
   Generation_Shift : constant := 32;   --  wire form: generation << 32 | slot

   Page_Bytes : constant := 4_096;

   --  Owned memory has no size limit in the ABI (MEM-007): one commit
   --  backs any range, and a request the kernel cannot meet is refused with
   --  a typed reason (Owned_Memory_ABI; BUG-009 was a limit compiled in).

   --  Console (SYSCALL_WRITE) removed in S4b.3.

end CuBit.Kernel_ABI;
