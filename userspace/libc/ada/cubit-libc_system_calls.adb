------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Notification_ABI;
with Interfaces; use Interfaces;
with Ada.Unchecked_Conversion;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Published_Clock;
with CuBit.Hardware_Random;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with Owned_Memory_ABI;
with CuBit.System_Facts;
with CuBit.Process_IDs;
with CuBit.Libc_Process;
with CuBit.Libc_ABI; use CuBit.Libc_ABI;
with CuBit.Libc_Arch;
with CuBit.Libc_Time; use CuBit.Libc_Time;
with CuBit.Libc_Select;
with CuBit.Libc_Reports;
with CuBit.Libc_Imports;
with CuBit.Linux_System_Calls; use CuBit.Linux_System_Calls;
with Readiness_Publication;

with CuBit.Libc_Log;
package body CuBit.Libc_System_Calls is

   package K renames CuBit.Kernel_ABI;

   use type Interfaces.C.long;
   use type Interfaces.C.int;
   use type Interfaces.C.size_t;
   use type Interfaces.C.unsigned_long;
   use type Interfaces.C.unsigned;
   use type System.Address;

   subtype int is Interfaces.C.int;
   subtype size_t is Interfaces.C.size_t;
   subtype unsigned_long is Interfaces.C.unsigned_long;

   NUL : constant Character := Character'Val (0);

   --  The main thread's tid: past the ids of the threads THREAD_CREATE
   --  makes (1 .. 1023). Not musl's 16#3FFF_FFFF#, which in a mutex's
   --  owner bits marks it not recoverable (another thread locking an
   --  owner-tracked mutex the main thread held got ENOTRECOVERABLE).
   Main_Thread_Id : constant := 1_024;
   CPU_Mask_Bytes : constant := 8;
   --  The largest cpu_set_t a caller passes (CPU_SETSIZE bits).
   Maximum_CPU_Set_Bytes : constant := 128;
   Random_Word_Bytes : constant := 8;
   --  Page alignment a file mapping's offset needs.
   Page_Mask : constant Unsigned_64 := K.Page_Bytes - 1;
   --  system calls reported unimplemented, once each.
   Reported_Numbers : constant := 512;

   ---------------------------------------------------------------------------
   --  The libc's C (fd.c, file.c, net.c) until it is Ada.
   ---------------------------------------------------------------------------
   function Fd_Writev (Fd : int; Vectors : System.Address; Count : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_writev";
   function Fd_Read (Fd : int; Buffer : System.Address; Count : size_t) return long
   with Import, Convention => C, External_Name => "__cubit_fd_read";
   function Fd_Pread (Fd : int; Buffer : System.Address; Count : size_t;
                      Offset : long) return long
   with Import, Convention => C, External_Name => "__cubit_fd_pread";
   function Fd_Pwrite (Fd : int; Buffer : System.Address; Count : size_t;
                       Offset : long) return long
   with Import, Convention => C, External_Name => "__cubit_fd_pwrite";
   function Fd_Fsync (Fd : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_fsync";
   function Fd_Flock (Fd : int; Operation : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_flock";
   function Fd_Lseek (Fd : int; Offset : long; Whence : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_lseek";
   function Fd_Open (Path : System.Address; Flags : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_open";
   Remove_File      : constant int := 0;    --  CUBIT_REMOVE_FILE
   Remove_Directory : constant int := 1;    --  CUBIT_REMOVE_DIRECTORY
   function Path_Remove (Path : System.Address; Kind : int) return long
   with Import, Convention => C, External_Name => "__cubit_path_remove";
   function Path_Mkdir (Path : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_path_mkdir";
   function Path_Rename (From, To : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_path_rename";
   function Fd_Close (Fd : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_close";
   function Fd_Fstat (Fd : int; Status : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_fd_fstat";
   function Fd_Fstatfs (Fd : int; Buffer : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_fd_fstatfs";
   function Path_Statfs (Path, Buffer : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_path_statfs";
   function Fd_Fcntl (Fd : int; Command : int; Argument : long) return long
   with Import, Convention => C, External_Name => "__cubit_fd_fcntl";
   function Fd_Getdents (Fd : int; Buffer : System.Address; Count : size_t) return long
   with Import, Convention => C, External_Name => "__cubit_fd_getdents";
   function Fd_Poll (Polls : System.Address; Count : unsigned_long;
                     Deadline : unsigned_long) return long
   with Import, Convention => C, External_Name => "__cubit_fd_poll";
   function Fd_Pipe (Pair : System.Address; Flags : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_pipe";
   function Fd_Socketpair (Pair : System.Address; Flags : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_socketpair";
   function Fd_Dup (Fd, Minimum, Target, Close_On_Exec : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_dup";
   function Path_Stat (Path, Status : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_path_stat";
   function Get_Cwd (Buffer : System.Address; Size : size_t) return long
   with Import, Convention => C, External_Name => "__cubit_getcwd";
   function Change_Directory (Path : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_chdir";
   function Fd_Fchdir (Fd : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_fchdir";
   function At_Path (Directory : int; Path, Buffer : System.Address; Size : size_t;
                     Result : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_at_path";
   function Path_Access (Path, Directory, May_Write, Inspection, Described :
                           System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_path_access";
   function Fd_Ftruncate (Fd : int; Length : long) return long
   with Import, Convention => C, External_Name => "__cubit_fd_ftruncate";
   function Path_Truncate (Path : System.Address; Length : long) return long
   with Import, Convention => C, External_Name => "__cubit_path_truncate";
   function Fd_Accept (Fd : int; Address, Length : System.Address; Flags : int)
     return long
   with Import, Convention => C, External_Name => "__cubit_fd_accept";
   function Fd_Socket (Kind, Family, Flags : int) return long
   with Import, Convention => C, External_Name => "__cubit_fd_socket";
   function Fd_Net_Socket (Fd : int; Nonblocking : System.Address) return System.Address
   with Import, Convention => C, External_Name => "__cubit_fd_net_socket";
   function Fd_Is_Socket (Fd : int) return int
   with Import, Convention => C, External_Name => "__cubit_fd_is_socket";
   function Socket_Connect (Socket, Address : System.Address;
                         Length : Interfaces.C.unsigned; Nonblocking : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_connect";
   function Socket_So_Error (Socket : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_socket_so_error";
   function Socket_Peer (Socket, Address, Length : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_socket_peer";
   function Socket_Local (Socket, Address, Length : System.Address) return long
   with Import, Convention => C, External_Name => "__cubit_socket_local";
   function Socket_Bind (Socket, Address : System.Address;
                      Length : Interfaces.C.unsigned) return long
   with Import, Convention => C, External_Name => "__cubit_socket_bind";
   function Socket_Listen (Socket : System.Address; Backlog : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_listen";
   function Socket_Shutdown (Socket : System.Address; How : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_shutdown";
   function Socket_Send_Messages
     (Socket, Messages : System.Address; Count : Interfaces.C.unsigned; Flags : int;
      Nonblocking : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_sendmmsg";
   function Socket_Receive_Messages
     (Socket, Messages : System.Address; Count : Interfaces.C.unsigned; Flags : int;
      Nonblocking : int) return long
   with Import, Convention => C, External_Name => "__cubit_socket_recvmmsg";
   function Socket_Kind_Of (Socket : System.Address) return int
   with Import, Convention => C, External_Name => "__cubit_socket_kind";
   procedure Socket_Report_Drops (Socket : System.Address; On : int)
   with Import, Convention => C, External_Name => "__cubit_socket_report_drops";
   function Socket_Reports_Drops (Socket : System.Address) return int
   with Import, Convention => C, External_Name => "__cubit_socket_reports_drops";

   --  file.c's struct cubit_inspection: Valid and Mode, then 56 bytes.
   type Inspection is record
      Valid, Mode : Unsigned_32 := 0;
      Rest : Storage_Array (1 .. 56) := [others => 0];
   end record with Convention => C;
   Inspected_Mode : constant Unsigned_32 := 4;   --  CUBIT_INSPECTED_MODE

   ---------------------------------------------------------------------------
   --  Helpers.
   ---------------------------------------------------------------------------
   function Address_Of (Value : long) return System.Address is
     (To_Address (Integer_Address (Unsigned_64'Mod (Value))));
   function Bits (Value : long) return Unsigned_64 is (Unsigned_64'Mod (Value));
   --  A C int argument: the low 32 bits of its register, as the ABI passes
   --  it (a plain conversion of a wider value would be out of range).
   function To_Int is new Ada.Unchecked_Conversion (Unsigned_32, int);
   --  A result register: the bits, as C's long.
   function To_Long is new Ada.Unchecked_Conversion (Unsigned_64, long);
   function Low (Value : long) return int is (To_Int (Unsigned_32'Mod (Value)));
   function Has (Value, Flag : long) return Boolean is
     ((Bits (Value) and Bits (Flag)) /= 0);
   function Error (Value : int) return long is (-long (Value));

   function Kernel (Number : K.System_Call; A0, A1, A2, A3 : Unsigned_64 := 0)
     return Unsigned_64 is (CuBit.Kernel_Calls.Call (Number, A0, A1, A2, A3));

   procedure Zero (Where : System.Address; Count : Natural);
   procedure Zero (Where : System.Address; Count : Natural) is
      Bytes : Storage_Array (1 .. Storage_Offset (Count))
      with Import, Address => Where;
   begin
      Bytes := [others => 0];
   end Zero;

   --  ABI-002: the libc's own diagnostics are records in the program's
   --  log channel (CuBit.Libc_Log), never kernel console text.
   procedure Console (Text : String);
   procedure Console (Text : String) is
      Last : constant Natural :=
        (if Text'Length > 0 and then Text (Text'Last) = ASCII.LF then Text'Last - 1 else Text'Last);
   begin
      CuBit.Libc_Log.Report (Text (Text'First .. Last), CuBit.Libc_Log.Logs.Warning, "", 0);
   end Console;

   --  The kernel's millisecond clock, read from the clock publication
   --  without a system call when it is published (CuBit.Published_Clock).
   function Now_Milliseconds return Unsigned_64 is (CuBit.Published_Clock.Milliseconds);

   --  The high-resolution clock: the clock publication (invariant TSC) on
   --  the millisecond clock's epoch, else the kernel's (HPET), else the
   --  millisecond clock.
   function Now_Microseconds return Unsigned_64;
   function Now_Microseconds return Unsigned_64 is
      Count     : Unsigned_64;
      Available : Boolean;
   begin
      CuBit.Published_Clock.Microseconds (Count, Available);
      if not Available then
         return Now_Milliseconds * Microseconds_Per_Millisecond;
      end if;
      return Count;
   end Now_Microseconds;

   --  Nanoseconds on the same clock: the publication's own resolution,
   --  else the microsecond clock's.
   function Now_Nanoseconds return Unsigned_64;
   function Now_Nanoseconds return Unsigned_64 is
      Count     : Unsigned_64;
      Published : Boolean;
   begin
      CuBit.Published_Clock.Read_Nanoseconds (Count, Published);
      if Published then
         return Count;
      end if;
      Count := Now_Microseconds;
      return (if Count > Unsigned_64'Last / Nanoseconds_Per_Microsecond
              then Unsigned_64'Last
              else Count * Nanoseconds_Per_Microsecond);
   end Now_Nanoseconds;

   --  Milliseconds since the Unix epoch: the wall-clock offset clock.svc
   --  publishes while its time is current (a memory read, the kernel's
   --  wall clock publication), plus the millisecond clock. Without one, time since boot, reported once.
   Wall_Clock_Missing_Reported : Boolean := False with Volatile;
   function Realtime_Milliseconds return Unsigned_64;
   function Realtime_Milliseconds return Unsigned_64 is
      Offset : constant Unsigned_64 := CuBit.System_Facts.Wall_Clock_Offset;
      Now : constant Unsigned_64 := Now_Milliseconds;
   begin
      if Offset /= 0 and then Offset /= K.Failed then
         return Saturating_Add (Offset, Now);
      end if;
      if not Wall_Clock_Missing_Reported then
         Wall_Clock_Missing_Reported := True;
         Console ("cubit-libc: no wall-clock time yet (clock service not " &
                  "started or not current); realtime is time since boot" &
                  Character'Val (10));
      end if;
      return Now;
   end Realtime_Milliseconds;

   --  The user runtime's thread exit (CuBit.Thread_Areas): gives back the
   --  thread's secondary stack. Weak: present only in programs whose Ada
   --  uses the secondary stack.
   procedure Release_Secondary_Stack
   with Import, Convention => C, External_Name => "__cubit_secondary_stack_release";
   pragma Weak_External (Release_Secondary_Stack);

   --  CuAlloc's thread exit (CuAlloc_Native, in libc.a with malloc): the
   --  thread's heap is drained and left for the next thread to adopt.
   procedure Release_Thread_Heap
   with Import, Convention => C, External_Name => "cualloc_thread_exit";

   procedure Exit_Process (Code : int) with No_Return;
   procedure Exit_Process (Code : int) is
      Ignore : Unsigned_64;
   begin
      --  The last lines reach logstore before the ring goes with the process.
      CuBit.Libc_Log.Flush;
      loop
         Ignore := Kernel (K.Exit_Process, Unsigned_64'Mod (Code));
      end loop;
   end Exit_Process;

   ---------------------------------------------------------------------------
   --  Reports.
   ---------------------------------------------------------------------------
   Seen_Lock : aliased CuBit.Libc_Imports.Lock_Word := 0;
   Seen : CuBit.Libc_Reports.Seen_Table :=
     (Entries => [others => (What => [others => ' '], Length => 0, Value => 0)],
      Count => 0);
   Reported : array (0 .. Reported_Numbers - 1) of Boolean := [others => False];

   procedure Report (Prefix, What : String; Value : Integer_64);
   procedure Report (Prefix, What : String; Value : Integer_64) is
      Text : CuBit.Libc_Reports.Line;
      Length : CuBit.Libc_Reports.Line_Length;
   begin
      CuBit.Libc_Reports.Format (Prefix, What, Value, Text, Length);
      --  The line names what and its value; the value is also its field.
      CuBit.Libc_Log.Report
        (Text (1 .. Length - 1), CuBit.Libc_Log.Logs.Warning, "value", Unsigned_64'Mod (Value),
         CuBit.Libc_Log.Logs.Signed_Integer);
   end Report;

   procedure Unsupported (What : String; Value : long);
   procedure Unsupported (What : String; Value : long) is
      Is_New : Boolean;
   begin
      CuBit.Libc_Imports.Lock (Seen_Lock'Access);
      CuBit.Libc_Reports.First_Time (Seen, What, Integer_64 (Value), Is_New);
      CuBit.Libc_Imports.Unlock (Seen_Lock'Access);
      if Is_New then
         Report ("unsupported", What, Integer_64 (Value));
      end if;
   end Unsupported;

   procedure Report_Unsupported (What : System.Address; Value : long) is
      Bound : constant := CuBit.Libc_Reports.What_Bytes;
      Text : constant String (1 .. Bound) with Import, Address => What;
      Length : Natural := 0;
   begin
      if What /= System.Null_Address then
         while Length < Bound and then Text (Length + 1) /= NUL loop
            Length := Length + 1;
         end loop;
      end if;
      Unsupported (Text (1 .. Length), Value);
   end Report_Unsupported;

   procedure Unimplemented (Number : long);
   procedure Unimplemented (Number : long) is
   begin
      if Number in 0 .. Reported_Numbers - 1 then
         if Reported (Integer (Number)) then
            return;
         end if;
         Reported (Integer (Number)) := True;
      end if;
      CuBit.Libc_Log.Unimplemented_System_Call (Unsigned_64'Mod (Number));
   end Unimplemented;

   ---------------------------------------------------------------------------
   --  Memory.
   ---------------------------------------------------------------------------
   --  SYSCALL_SBRK removed in S4b.2; musl falls back to mmap (owned regions)
   --  and CuAlloc supplies malloc.
   function Grow_Break (Wanted : Unsigned_64) return long;
   function Grow_Break (Wanted : Unsigned_64) return long is
      pragma Unreferenced (Wanted);
   begin
      return 0;
   end Grow_Break;

   --  mmap's memory is one owned region (kernel Process.Owned_Memory,
   --  ABI-002) per mapping: Length rounded up to pages, committed whole in
   --  one call (MEM-007; the kernel refuses what it cannot give).
   function Region_Bytes (Length : Unsigned_64) return Unsigned_64 is
     (if Length = 0 or else Length > Unsigned_64'Last - Page_Mask then 0
      else (Length + Page_Mask) and not Page_Mask);

   function Change_Range_Raw (Base, Length : Unsigned_64;
                              Operation : K.Owned_Range_Operation) return Unsigned_64;
   function Change_Range_Raw (Base, Length : Unsigned_64;
                              Operation : K.Owned_Range_Operation) return Unsigned_64 is
     (if Region_Bytes (Length) = 0
      then Owned_Memory_ABI.Refusal_Word (Owned_Memory_ABI.Invalid_Range)
      else Kernel (K.Change_Owned_Range, Base, Region_Bytes (Length),
                   K.Owned_Range_Operation'Pos (Operation)));

   function Change_Range (Base, Length : Unsigned_64;
                          Operation : K.Owned_Range_Operation) return Boolean;
   function Change_Range (Base, Length : Unsigned_64;
                          Operation : K.Owned_Range_Operation) return Boolean is
     (Change_Range_Raw (Base, Length, Operation) = 0);

   function Release_Region (Base, Length : Unsigned_64) return Boolean;
   function Release_Region (Base, Length : Unsigned_64) return Boolean is
     (Region_Bytes (Length) /= 0 and then
      Kernel (K.Release_Owned_Region, Base, Region_Bytes (Length)) = 0);

   --  A region committed whole, or 0 (nothing kept).
   function Allocate_Region (Length : Unsigned_64) return Unsigned_64;
   function Allocate_Region (Length : Unsigned_64) return Unsigned_64 is
      Size : constant Unsigned_64 := Region_Bytes (Length);
      Base : Unsigned_64;
   begin
      if Size = 0 then
         return 0;
      end if;
      Base := Kernel (K.Reserve_Owned_Region, Size, 0);
      if Owned_Memory_ABI.Is_Refusal_Word (Base) then
         return 0;
      end if;
      if not Change_Range (Base, Size, K.Commit) then
         declare
            Ignore : constant Boolean := Release_Region (Base, Size);
         begin
            return 0;
         end;
      end if;
      return Base;
   end Allocate_Region;

   --  Strict W^X: only PROT_NONE, PROT_READ, PROT_READ|PROT_WRITE, or
   --  PROT_READ|PROT_EXEC (never writable and executable together).
   function Supported_Protection (Protection : long) return Boolean is
     (Protection in PROT_NONE | PROT_READ | PROT_READ + PROT_WRITE | PROT_READ + PROT_EXEC);

   --  The kernel access a supported mprotect value names (strict W^X).
   function Access_Operation (Protection : long) return K.Owned_Range_Operation is
     (case Protection is
        when PROT_NONE             => K.Make_Inaccessible,
        when PROT_READ             => K.Make_Read_Only,
        when PROT_READ + PROT_EXEC => K.Make_Read_Execute,
        when others                => K.Make_Read_Write)
   with Pre => Supported_Protection (Protection);

   function Protect_Or_Release (Base : Unsigned_64; Length : Unsigned_64;
                                Protection : long) return long;
   function Protect_Or_Release (Base : Unsigned_64; Length : Unsigned_64;
                                Protection : long) return long is
      Status : Unsigned_64;
   begin
      if Protection /= PROT_READ + PROT_WRITE then
         Status := Change_Range_Raw (Base, Length, Access_Operation (Protection));
         if Status /= 0 then
            declare
               Ignore : constant Boolean := Release_Region (Base, Length);
            begin
               return (if Status = Owned_Memory_ABI.Refusal_Word (Owned_Memory_ABI.Not_Permitted)
                       then Error (ENOTSUP)
                       else Error (ENOMEM));
            end;
         end if;
      end if;
      return To_Long (Base);
   end Protect_Or_Release;

   --  MAP_FIXED over a range of a region this process already has (a
   --  reservation it made with mmap): the range's pages are replaced by
   --  fresh ones, as on Linux. Its committed pages go back (decommit);
   --  then, unless the new protection is PROT_NONE, it is committed whole
   --  (zero, read/write) in one kernel commit (MEM-007) and given that
   --  protection. On a refused commit the range is decommitted again, so
   --  it is left inaccessible rather than partly backed. The kernel places
   --  regions itself: an address outside every region of this process is
   --  refused, never mapped.
   function Replace_Pages (Address, Length : Unsigned_64; Protection : long) return long;
   function Replace_Pages (Address, Length : Unsigned_64; Protection : long) return long is
      Size : constant Unsigned_64 := Region_Bytes (Length);
      Status : Unsigned_64;
      Ignore : Boolean;
   begin
      if Size = 0 or else (Address and Page_Mask) /= 0 then
         return Error (EINVAL);
      elsif not Change_Range (Address, Size, K.Decommit) then
         return Error (ENOMEM);
      elsif Protection = PROT_NONE then
         return To_Long (Address);
      elsif not Change_Range (Address, Size, K.Commit) then
         --  All or nothing: the kernel left nothing committed.
         return Error (ENOMEM);
      end if;
      if Protection in PROT_READ | PROT_READ + PROT_EXEC then
         Status := Change_Range_Raw (Address, Size, Access_Operation (Protection));
         if Status /= 0 then
            Ignore := Change_Range (Address, Size, K.Decommit);
            return (if Status = Owned_Memory_ABI.Refusal_Word (Owned_Memory_ABI.Not_Permitted)
                    then Error (ENOTSUP)
                    else Error (ENOMEM));
         end if;
      end if;
      return To_Long (Address);
   end Replace_Pages;

   --  mprotect to PROT_READ, read/write, or read/exec over a range of a
   --  reservation that is not all committed (a MAP_NORESERVE mapping opened
   --  in place): its uncommitted pages are committed (zero) and committed
   --  ones keep their bytes, then the whole range is given Protection, as on
   --  Linux. Returns 0 on success or the kernel refusal word on failure.
   function Open_Reserved (Address, Length : Unsigned_64; Protection : long) return Unsigned_64;
   function Open_Reserved (Address, Length : Unsigned_64; Protection : long) return Unsigned_64 is
      Size : constant Unsigned_64 := Region_Bytes (Length);
      Page : Unsigned_64 := 0;
      Ignore : Boolean;
   begin
      if Size = 0 or else (Address and Page_Mask) /= 0 then
         return Owned_Memory_ABI.Refusal_Word (Owned_Memory_ABI.Invalid_Range);
      end if;
      if not Change_Range (Address, Size, K.Commit) then
         while Page < Size loop
            Ignore := Change_Range (Address + Page, K.Page_Bytes, K.Commit);
            Page := Page + K.Page_Bytes;
         end loop;
      end if;
      return Change_Range_Raw (Address, Size, Access_Operation (Protection));
   end Open_Reserved;

   function Map (Address, Length : Unsigned_64; Protection, Flags : long; Fd : int;
                 Offset : long) return long;
   function Map (Address, Length : Unsigned_64; Protection, Flags : long; Fd : int;
                 Offset : long) return long
   is
      Allowed_Flags : constant Unsigned_64 :=
        Bits (MAP_PRIVATE) or Bits (MAP_ANONYMOUS) or Bits (MAP_STACK)
        or Bits (MAP_NORESERVE) or Bits (MAP_FIXED);
      Base : Unsigned_64;
   begin
      if Length = 0 then
         return Error (EINVAL);
      elsif not Supported_Protection (Protection)
        or else (Bits (Flags) and Bits (MAP_TYPE)) /= Bits (MAP_PRIVATE)
        or else (Bits (Flags) and not Allowed_Flags) /= 0
        or else (Has (Flags, MAP_FIXED) and then not Has (Flags, MAP_ANONYMOUS))
      then
         return Error (ENOTSUP);
      elsif Has (Flags, MAP_FIXED) then
         return Replace_Pages (Address, Length, Protection);
      elsif Protection = PROT_NONE and then Has (Flags, MAP_NORESERVE)
        and then Has (Flags, MAP_ANONYMOUS)
      then
         --  Address space only (VirtualAlloc's MEM_RESERVE): no page is
         --  committed or charged until MAP_FIXED commits part of it.
         --  Without MAP_NORESERVE a PROT_NONE mapping stays committed, so
         --  that mprotect can open it (musl's guarded thread stacks).
         if Region_Bytes (Length) = 0 then
            return Error (ENOMEM);
         end if;
         Base := Kernel (K.Reserve_Owned_Region, Region_Bytes (Length), 0);
         return (if Owned_Memory_ABI.Is_Refusal_Word (Base) then Error (ENOMEM)
                 else To_Long (Base));
      end if;
      Base := Allocate_Region (Length);
      if Base = 0 then
         return Error (ENOMEM);
      end if;
      if not Has (Flags, MAP_ANONYMOUS) then
         --  A file: a private copy of its bytes (writes are not carried
         --  back), from a page-aligned offset.
         declare
            Got : long;
            Ignore : Boolean;
         begin
            if (Bits (Offset) and Page_Mask) /= 0 then
               Ignore := Release_Region (Base, Length);
               return Error (EINVAL);
            end if;
            Got := Fd_Pread (Fd, To_Address (Integer_Address (Base)),
                             size_t (Length), Offset);
            if Got < 0 then
               Ignore := Release_Region (Base, Length);
               return Got;
            end if;
         end;
      end if;
      return Protect_Or_Release (Base, Length, Protection);
   end Map;

   ---------------------------------------------------------------------------
   --  Futexes.
   ---------------------------------------------------------------------------
   --  A relative timeout as a millisecond deadline (null: none).
   function Relative_Deadline (Timeout : System.Address; Valid_Time : out Boolean)
     return Unsigned_64;
   function Relative_Deadline (Timeout : System.Address; Valid_Time : out Boolean)
     return Unsigned_64
   is
      T : constant Timespec with Import, Address => Timeout;
   begin
      Valid_Time := True;
      if Timeout = System.Null_Address then
         return Forever;
      elsif not Valid (T) then
         Valid_Time := False;
         return Forever;
      end if;
      return After (Now_Milliseconds, Milliseconds (T));
   end Relative_Deadline;

   --  An absolute time on the monotonic or realtime clock as a deadline on
   --  the millisecond clock.
   function Absolute_Deadline (Timeout : System.Address; Realtime : Boolean;
                               Valid_Time : out Boolean) return Unsigned_64;
   function Absolute_Deadline (Timeout : System.Address; Realtime : Boolean;
                               Valid_Time : out Boolean) return Unsigned_64
   is
      T : constant Timespec with Import, Address => Timeout;
   begin
      Valid_Time := True;
      if Timeout = System.Null_Address then
         return Forever;
      elsif not Valid (T) then
         Valid_Time := False;
         return Forever;
      elsif Realtime then
         return Wall_Deadline
           (Now_Milliseconds, Realtime_Milliseconds, Milliseconds (T));
      end if;
      return Monotonic_Deadline (Now_Milliseconds, Now_Microseconds, Microseconds (T));
   end Absolute_Deadline;

   function Futex (Word : System.Address; Operation, Value : int;
                   Timeout : System.Address; Compare : int) return long;
   function Futex (Word : System.Address; Operation, Value : int;
                   Timeout : System.Address; Compare : int) return long
   is
      Command : constant int := To_Int (Unsigned_32'Mod (Operation)
        and not Unsigned_32 (FUTEX_PRIVATE + FUTEX_CLOCK_REALTIME));
      Realtime : constant Boolean :=
        (Unsigned_32'Mod (Operation) and Unsigned_32 (FUTEX_CLOCK_REALTIME)) /= 0;
      Deadline : Unsigned_64;
      Valid_Time : Boolean;
      Result : Unsigned_64;
   begin
      if Command = FUTEX_WAIT or else Command = FUTEX_WAIT_BITSET then
         Deadline := (if Command = FUTEX_WAIT
                      then Relative_Deadline (Timeout, Valid_Time)
                      else Absolute_Deadline (Timeout, Realtime, Valid_Time));
         if not Valid_Time then
            return Error (EINVAL);
         end if;
         --  A word of this process's own memory: its private futex table
         --  (IPC revision 2; process-shared futexes do not exist), with a
         --  microsecond deadline.
         Result := Kernel (K.Wait_One, Notification_ABI.Private_Word,
                           Unsigned_64 (To_Integer (Word)), Unsigned_64 (Unsigned_32'Mod (Value)),
                           (if Deadline = Forever then Notification_ABI.Forever
                            elsif Deadline > (Forever - 1) / 1_000 then Notification_ABI.Forever
                            else Deadline * 1_000));
         return (if Result = Notification_ABI.Woken then 0
                 elsif Result = Notification_ABI.Retry then Error (EAGAIN)
                 elsif Result = Notification_ABI.Timed_Out then Error (ETIMEDOUT)
                 else Error (EFAULT));
      elsif Command = FUTEX_WAKE or else Command = Futex_Wake_Bitset then
         Result := Kernel (K.Wake, Notification_ABI.Private_Word,
                           Unsigned_64 (To_Integer (Word)),
                           (if Value < 0 then 0 else Unsigned_64 (Value)));
         return (if Notification_ABI.Is_Status (Result) then Error (EINVAL) else To_Long (Result));
      elsif Command = FUTEX_CMP_REQUEUE or else Command = FUTEX_REQUEUE then
         if Command = FUTEX_CMP_REQUEUE then
            declare
               Current : constant int with Import, Volatile, Address => Word;
            begin
               if Current /= Compare then
                  return Error (EAGAIN);
               end if;
            end;
         end if;
         --  No requeue: wake every waiter; they recheck and contend.
         --  Correct for condition variables (spurious wakeups are
         --  allowed), only less efficient.
         Result := Kernel (K.Wake, Notification_ABI.Private_Word,
                           Unsigned_64 (To_Integer (Word)), K.Forever);
         return (if Notification_ABI.Is_Status (Result) then Error (EINVAL) else To_Long (Result));
      end if;
      return Error (ENOSYS);
   end Futex;

   ---------------------------------------------------------------------------
   --  Time.
   ---------------------------------------------------------------------------
   function Coarse (Clock : long) return Boolean is
     (Clock = CLOCK_REALTIME or else Clock = CLOCK_REALTIME_COARSE);

   function Clock_Get_Time (Clock : long; Where : System.Address) return long;
   function Clock_Get_Time (Clock : long; Where : System.Address) return long is
   begin
      if Clock not in CLOCK_REALTIME | CLOCK_REALTIME_COARSE | CLOCK_MONOTONIC
                    | CLOCK_MONOTONIC_RAW | CLOCK_MONOTONIC_COARSE | CLOCK_BOOTTIME
      then
         Unsupported ("clock", Clock);
         return Error (EINVAL);
      elsif Where = System.Null_Address then
         return Error (EFAULT);
      end if;
      declare
         T : Timespec with Import, Address => Where;
      begin
         T := (if Coarse (Clock) then From_Milliseconds (Realtime_Milliseconds)
               else From_Nanoseconds (Now_Nanoseconds));
      end;
      return 0;
   end Clock_Get_Time;

   function Sleep_Until (Deadline : Unsigned_64) return long;
   function Sleep_Until (Deadline : Unsigned_64) return long is
      Ignore : Unsigned_64;
   begin
      while Now_Microseconds < Deadline loop
         Ignore := Kernel (K.Wait_One, Notification_ABI.Timer, 0, 0, Deadline);
      end loop;
      return 0;
   end Sleep_Until;

   function Sleep (Clock : long; Flags : long; Request : System.Address) return long;
   function Sleep (Clock : long; Flags : long; Request : System.Address) return long is
      T : constant Timespec with Import, Address => Request;
   begin
      if Request = System.Null_Address then
         return Error (EFAULT);
      elsif not Valid (T) then
         return Error (EINVAL);
      elsif not Has (Flags, TIMER_ABSTIME) then
         return Sleep_Until (Saturating_Add (Now_Microseconds, Microseconds (T)));
      elsif Clock = CLOCK_REALTIME then
         return Sleep_Until (Wall_Deadline
           (Now_Microseconds,
            (if Realtime_Milliseconds > Unsigned_64'Last / Microseconds_Per_Millisecond
             then Unsigned_64'Last
             else Realtime_Milliseconds * Microseconds_Per_Millisecond),
            Microseconds (T)));
      end if;
      return Sleep_Until (Microseconds (T));
   end Sleep;

   ---------------------------------------------------------------------------
   --  poll and select.
   ---------------------------------------------------------------------------
   function Select_Descriptors
     (Count : long; Read, Write, Except : System.Address; Deadline : Unsigned_64)
      return long;
   function Select_Descriptors
     (Count : long; Read, Write, Except : System.Address; Deadline : Unsigned_64)
      return long
   is
      package S renames CuBit.Libc_Select;
      Sets : constant S.Given :=
        (Read => Read /= System.Null_Address,
         Write => Write /= System.Null_Address,
         Error => Except /= System.Null_Address);
      Empty : constant S.Descriptor_Set := [others => False];
      Polls : S.Poll_Array;
      Used : S.Limit;
      Result : long;
      Ready : Natural;
      Invalid : Boolean;
      Read_Out, Write_Out, Error_Out : S.Descriptor_Set;
   begin
      if Count not in 0 .. FD_SETSIZE then
         return Error (EINVAL);
      end if;
      declare
         Read_In : constant S.Descriptor_Set with Import, Address => Read;
         Write_In : constant S.Descriptor_Set with Import, Address => Write;
         Error_In : constant S.Descriptor_Set with Import, Address => Except;
      begin
         S.Gather (Natural (Count), Sets,
                   (if Sets.Read then Read_In else Empty),
                   (if Sets.Write then Write_In else Empty),
                   (if Sets.Error then Error_In else Empty), Polls, Used);
      end;
      Result := Fd_Poll (Polls'Address, unsigned_long (Used), unsigned_long (Deadline));
      if Result < 0 then
         return Result;
      end if;
      S.Scatter (Polls, Used, Sets, Read_Out, Write_Out, Error_Out, Ready, Invalid);
      if Invalid then
         return Error (EBADF);
      end if;
      declare
         Read_Set : S.Descriptor_Set with Import, Address => Read;
         Write_Set : S.Descriptor_Set with Import, Address => Write;
         Error_Set : S.Descriptor_Set with Import, Address => Except;
      begin
         if Sets.Read then
            Read_Set := Read_Out;
         end if;
         if Sets.Write then
            Write_Set := Write_Out;
         end if;
         if Sets.Error then
            Error_Set := Error_Out;
         end if;
      end;
      return long (Ready);
   end Select_Descriptors;

   ---------------------------------------------------------------------------
   --  Randomness: RDRAND (not yet the entropy service).
   ---------------------------------------------------------------------------
   procedure Random_Word (Value : out Unsigned_64; Ok : out Boolean)
     renames CuBit.Hardware_Random.Word;

   function Get_Random (Buffer : System.Address; Length : size_t) return long;
   function Get_Random (Buffer : System.Address; Length : size_t) return long is
      Done : size_t := 0;
      Value : Unsigned_64;
      Ok : Boolean;
   begin
      while Done < Length loop
         Random_Word (Value, Ok);
         if not Ok then
            return (if Done > 0 then To_Long (Unsigned_64 (Done)) else Error (EAGAIN));
         end if;
         declare
            subtype Word_Bytes is Storage_Array (1 .. Random_Word_Bytes);
            function To_Bytes is new Ada.Unchecked_Conversion (Unsigned_64, Word_Bytes);
            Count : constant size_t := size_t'Min (Length - Done, Random_Word_Bytes);
            Source : constant Word_Bytes := To_Bytes (Value);
            Target : Storage_Array (1 .. Storage_Offset (Count))
            with Import, Address => Buffer + Storage_Offset (Done);
         begin
            Target := Source (1 .. Storage_Offset (Count));
            Done := Done + Count;
         end;
      end loop;
      return To_Long (Unsigned_64 (Length));
   end Get_Random;

   ---------------------------------------------------------------------------
   --  Process and identity.
   ---------------------------------------------------------------------------
   --  The thread's id as clone/set_tid_address gave it to musl: musl's
   --  struct pthread, at the thread pointer.
   function Pthread_Self return System.Address
   with Import, Convention => C, External_Name => "pthread_self";

   function Thread_Id return long;
   function Thread_Id return long is
      Self : constant System.Address := Pthread_Self;
      Tid  : constant int with Import, Address => Self + Pthread_Tid_Offset;
   begin
      return long (Tid);
   end Thread_Id;

   --  Thread names (PR_SET_NAME/PR_GET_NAME), kept per thread in the
   --  process: the kernel has no thread names yet.
   Thread_Name : String (1 .. Thread_Name_Bytes) := [others => NUL];
   pragma Thread_Local_Storage (Thread_Name);

   procedure Put_Name (Field : System.Address; Text : String);
   procedure Put_Name (Field : System.Address; Text : String) is
      Target : String (1 .. Text'Length) with Import, Address => Field;
   begin
      Target := Text;
   end Put_Name;

   function Uname (Where : System.Address) return long;
   function Uname (Where : System.Address) return long is
   begin
      if Where = System.Null_Address then
         return Error (EFAULT);
      end if;
      Zero (Where, Utsname_Field_Bytes * Utsname_Fields);
      Put_Name (Where, "CuBit");                                   --  sysname
      Put_Name (Where + Utsname_Field_Bytes, "cubit");             --  nodename
      Put_Name (Where + 2 * Utsname_Field_Bytes, "0.1");           --  release
      Put_Name (Where + 3 * Utsname_Field_Bytes, "0.1");           --  version
      Put_Name (Where + 4 * Utsname_Field_Bytes, CuBit.Libc_Arch.Machine_Name); --  machine
      return 0;
   end Uname;

   type Sysinfo_Loads is array (1 .. 3) of unsigned_long with Convention => C;
   --  Linux 64-bit UAPI struct sysinfo (112 bytes: 108 bytes + 4-byte tail pad).
   --  Do NOT include musl's 256-byte internal reserved tail here: callers
   --  passing the kernel UAPI struct (e.g., Rust libc::sysinfo) only allocate
   --  112 bytes on the stack.
   type Linux_Sysinfo is record
      Uptime    : unsigned_long;
      Loads     : Sysinfo_Loads;
      Totalram  : unsigned_long;
      Freeram   : unsigned_long;
      Sharedram : unsigned_long;
      Bufferram : unsigned_long;
      Totalswap : unsigned_long;
      Freeswap  : unsigned_long;
      Procs     : Interfaces.C.unsigned_short;
      Pad       : Interfaces.C.unsigned_short;
      Totalhigh : unsigned_long;
      Freehigh  : unsigned_long;
      Mem_Unit  : Interfaces.C.unsigned;
      Tail_Pad  : Interfaces.C.unsigned;
   end record with Convention => C;

   function Sysinfo (Where : System.Address) return long;
   function Sysinfo (Where : System.Address) return long is
      Total : constant Unsigned_64 := CuBit.System_Facts.Memory_Bytes;
      Free  : constant Unsigned_64 := CuBit.System_Facts.Free_Memory_Bytes;
   begin
      if Where = System.Null_Address then
         return Error (EFAULT);
      end if;
      Zero (Where, Linux_Sysinfo'Size / 8);
      declare
         Info : Linux_Sysinfo with Import, Address => Where;
      begin
         Info.Uptime   := unsigned_long (Now_Milliseconds / 1_000);
         Info.Totalram := unsigned_long (Total);
         Info.Freeram  := unsigned_long (if Free /= 0 then Free else Total);
         Info.Procs    := 1;
         Info.Mem_Unit := 1;
      end;
      return 0;
   end Sysinfo;

   ---------------------------------------------------------------------------
   --  Files and descriptors.
   ---------------------------------------------------------------------------
   --  path under the descriptor Directory (an *at call), resolved into
   --  Buffer; Result is then the path to use.
   type Path_Buffer is new String (1 .. PATH_MAX);

   function Resolve_At (Directory : long; Path : System.Address;
                        Buffer : in out Path_Buffer; Result : out System.Address)
     return long;
   function Resolve_At (Directory : long; Path : System.Address;
                        Buffer : in out Path_Buffer; Result : out System.Address)
     return long
   is
      Out_Path : aliased System.Address := System.Null_Address;
      R : constant long := At_Path (Low (Directory), Path, Buffer'Address,
                                    Buffer'Length, Out_Path'Address);
   begin
      Result := Out_Path;
      return R;
   end Resolve_At;

   function Check_Access (Path : System.Address; Mode : int) return long;
   function Check_Access (Path : System.Address; Mode : int) return long is
      Directory, May_Write, Described : aliased int := 0;
      Found : aliased Inspection;
      R : long := Path_Access (Path, Directory'Address, May_Write'Address,
                               Found'Address, Described'Address);
      Status : Storage_Array (1 .. 256);    --  struct stat, 144 bytes
   begin
      if R = Error (ENOSYS) then
         R := Path_Stat (Path, Status'Address);
         if R /= 0 then
            return R;
         end if;
         return (if (Unsigned_32'Mod (Mode) and Unsigned_32 (W_OK)) /= 0
                 then Error (EROFS) else 0);
      elsif R /= 0 then
         return R;
      elsif (Unsigned_32'Mod (Mode) and Unsigned_32 (W_OK)) /= 0
        and then May_Write = 0
      then
         return Error (EACCES);
      elsif (Unsigned_32'Mod (Mode) and Unsigned_32 (X_OK)) /= 0
        and then Described /= 0
        and then (Found.Valid and Inspected_Mode) /= 0
        and then (Found.Mode and (S_IXUSR + S_IXGRP + S_IXOTH)) = 0
      then
         return Error (EACCES);
      end if;
      return 0;
   end Check_Access;

   function Read_Vectors (Fd : int; Vectors : System.Address; Count : long) return long;
   function Read_Vectors (Fd : int; Vectors : System.Address; Count : long) return long is
      type Vector_Array is array (1 .. IOV_MAX) of Io_Vector;
      V : constant Vector_Array with Import, Address => Vectors;
      Total : long := 0;
      Got : long;
   begin
      if Count not in 0 .. IOV_MAX then
         return Error (EINVAL);
      end if;
      for I in 1 .. Integer (Count) loop
         Got := Fd_Read (Fd, To_Address (Integer_Address (V (I).Base)),
                         size_t (V (I).Length));
         if Got < 0 then
            return (if Total > 0 then Total else Got);
         end if;
         Total := Total + Got;
         exit when Unsigned_64 (Got) < V (I).Length;
      end loop;
      return Total;
   end Read_Vectors;

   function Socket_Flags (Type_Bits : long) return int is
     (int ((if Has (Type_Bits, SOCK_NONBLOCK) then O_NONBLOCK else 0)
           + (if Has (Type_Bits, SOCK_CLOEXEC) then O_CLOEXEC else 0)));

   function Socket_Of (Fd : long) return System.Address is
     (Fd_Net_Socket (Low (Fd), System.Null_Address));

   --  The datagram socket Fd is (and whether it is nonblocking), or null.
   function Datagram_Of (Fd : long; Nonblocking : access int) return System.Address;
   function Datagram_Of (Fd : long; Nonblocking : access int) return System.Address is
      Socket : constant System.Address := Fd_Net_Socket (Low (Fd), Nonblocking.all'Address);
   begin
      return (if Socket /= System.Null_Address and then Socket_Kind_Of (Socket) = int (SOCK_DGRAM)
              then Socket else System.Null_Address);
   end Datagram_Of;

   --  struct msghdr and mmsghdr as the libc's socket calls take them.
   type Message_Header is record
      Name           : Unsigned_64 := 0;
      Name_Length    : Interfaces.C.unsigned := 0;
      Pad_1          : Interfaces.C.unsigned := 0;
      Vectors        : Unsigned_64 := 0;
      Vector_Count   : Unsigned_64 := 0;
      Control        : Unsigned_64 := 0;
      Control_Length : Unsigned_64 := 0;
      Flags          : int := 0;
      Pad_2          : int := 0;
   end record with Convention => C;
   type Multiple_Header is record
      Header : Message_Header;
      Length : Interfaces.C.unsigned := 0;
      Pad    : Interfaces.C.unsigned := 0;
   end record with Convention => C;

   --  send, sendto, sendmsg: one datagram through the batch call.
   function Send_One (Socket : System.Address; H : Message_Header; Flags, Nonblocking : int)
     return long;
   function Send_One (Socket : System.Address; H : Message_Header; Flags, Nonblocking : int)
     return long is
      M : aliased Multiple_Header := (Header => H, others => <>);
      R : constant long := Socket_Send_Messages (Socket, M'Address, 1, Flags, Nonblocking);
   begin
      return (if R = 1 then long (M.Length) else R);
   end Send_One;

   --  recv, recvfrom, recvmsg: one datagram; Into gets back its name
   --  length, control length and flags.
   function Receive_One (Socket : System.Address; Into : access Message_Header; Flags, Nonblocking : int)
     return long;
   function Receive_One (Socket : System.Address; Into : access Message_Header; Flags, Nonblocking : int)
     return long is
      M : aliased Multiple_Header := (Header => Into.all, others => <>);
      R : constant long := Socket_Receive_Messages (Socket, M'Address, 1, Flags, Nonblocking);
   begin
      Into.all := M.Header;
      return (if R = 1 then long (M.Length) else R);
   end Receive_One;

   function Socket_Error (Fd : long; Socket_Code, Other_Code : int) return long is
     (if Fd_Is_Socket (Low (Fd)) /= 0 then Error (Socket_Code) else Error (Other_Code));

   function Get_Socket_Option (Fd, Level, Name : long;
                               Value, Length : System.Address) return long;
   function Get_Socket_Option (Fd, Level, Name : long;
                               Value, Length : System.Address) return long
   is
      Socket : constant System.Address := Socket_Of (Fd);
      Size : Interfaces.C.unsigned with Import, Address => Length;
      Option : int := 0;
      Socket_Receive_Buffer : constant int := 32_768;
   begin
      if Socket = System.Null_Address and then Fd_Is_Socket (Low (Fd)) = 0 then
         return Error (ENOTSOCK);
      elsif Size < int'Size / 8 then
         return Error (EINVAL);
      end if;
      if Level = SOL_SOCKET and then Name = SO_ERROR then
         Option := (if Socket /= System.Null_Address
                    then Low (Socket_So_Error (Socket)) else 0);
      elsif Level = SOL_SOCKET and then Name = SO_TYPE then
         Option := (if Socket /= System.Null_Address then Socket_Kind_Of (Socket)
                    else int (SOCK_STREAM));
      elsif Level = SOL_SOCKET and then Name = SO_RXQ_OVFL then
         Option := (if Socket /= System.Null_Address then Socket_Reports_Drops (Socket) else 0);
      elsif Level = SOL_SOCKET and then Name in SO_RCVBUF | SO_SNDBUF then
         Option := Socket_Receive_Buffer;
      elsif not (Level = IPPROTO_TCP and then Name = TCP_NODELAY)
        and then not (Level = SOL_SOCKET and then Name = SO_KEEPALIVE)
      then
         Unsupported ("getsockopt", Name);
         return Error (ENOPROTOOPT);
      end if;
      declare
         Target : int with Import, Address => Value;
      begin
         Target := Option;
      end;
      Size := int'Size / 8;
      return 0;
   end Get_Socket_Option;

   function Get_Socket_Name (Fd : long; Address, Length : System.Address) return long;
   function Get_Socket_Name (Fd : long; Address, Length : System.Address) return long is
      Socket : constant System.Address := Socket_Of (Fd);
      --  struct sockaddr_in: family, port, address, zero padding.
      Sockaddr_In_Bytes : constant := 16;
      Size : Interfaces.C.unsigned with Import, Address => Length;
   begin
      if Socket /= System.Null_Address then
         return Socket_Local (Socket, Address, Length);
      elsif Fd_Is_Socket (Low (Fd)) = 0 then
         return Error (ENOTSOCK);
      end if;
      --  An unbound socket: AF_INET, everything else zero.
      declare
         Local : Storage_Array (1 .. Sockaddr_In_Bytes) := [others => 0];
         Count : constant Storage_Offset :=
           Storage_Offset (Interfaces.C.unsigned'Min (Size, Sockaddr_In_Bytes));
         Target : Storage_Array (1 .. Count) with Import, Address => Address;
      begin
         Local (1) := Storage_Element (AF_INET);
         Target := Local (1 .. Count);
         Size := Sockaddr_In_Bytes;
      end;
      return 0;
   end Get_Socket_Name;

   --  sendfile(2): copy up to Count bytes from In_Fd to Out_Fd. When
   --  Offset_Ptr is non-null, read via pread and advance *Offset_Ptr without
   --  moving In_Fd's file cursor (used by Ladybird RequestServer's HTTP cache
   --  for < 4 KiB responses).
   function Send_File
     (Out_Fd, In_Fd : int;
      Offset_Ptr    : System.Address;
      Count         : size_t) return long;
   function Send_File
     (Out_Fd, In_Fd : int;
      Offset_Ptr    : System.Address;
      Count         : size_t) return long
   is
      Chunk_Bytes : constant := 4_096;
      Buf         : aliased Storage_Array (1 .. Chunk_Bytes);
      Remaining   : size_t := Count;
      Total       : long := 0;
      Pos         : long := 0;
      Want        : size_t;
      Got         : long;
      Put         : long;
      Ignore_Seek : long;
      pragma Unreferenced (Ignore_Seek);
   begin
      if Count = 0 then
         return 0;
      end if;
      if Offset_Ptr /= System.Null_Address then
         declare
            Stored : constant long with Import, Address => Offset_Ptr;
         begin
            if Stored < 0 then
               return Error (EINVAL);
            end if;
            Pos := Stored;
         end;
      end if;

      while Remaining > 0 loop
         Want := size_t'Min (Remaining, Chunk_Bytes);
         if Offset_Ptr /= System.Null_Address then
            Got := Fd_Pread (In_Fd, Buf'Address, Want, Pos);
         else
            Got := Fd_Read (In_Fd, Buf'Address, Want);
         end if;
         if Got < 0 then
            return (if Total > 0 then Total else Got);
         elsif Got = 0 then
            exit;
         end if;

         declare
            V : aliased constant Io_Vector :=
              (Base => Unsigned_64 (To_Integer (Buf'Address)), Length => Unsigned_64 (Got));
         begin
            Put := Fd_Writev (Out_Fd, V'Address, 1);
         end;

         if Put < 0 then
            if Offset_Ptr = System.Null_Address then
               Ignore_Seek := Fd_Lseek (In_Fd, -Got, SEEK_CUR);
            end if;
            return (if Total > 0 then Total else Put);
         elsif Put = 0 then
            if Offset_Ptr = System.Null_Address then
               Ignore_Seek := Fd_Lseek (In_Fd, -Got, SEEK_CUR);
            end if;
            exit;
         end if;

         Total := Total + Put;
         if Offset_Ptr /= System.Null_Address then
            Pos := Pos + Put;
            declare
               Stored : long with Import, Address => Offset_Ptr;
            begin
               Stored := Pos;
            end;
         elsif Put < Got then
            Ignore_Seek := Fd_Lseek (In_Fd, -(Got - Put), SEEK_CUR);
         end if;

         exit when Put < Got;
         Remaining := Remaining - size_t (Put);
      end loop;
      return Total;
   end Send_File;

   ---------------------------------------------------------------------------
   --  The dispatch.
   ---------------------------------------------------------------------------
   function Dispatch (N, A, B, C, D, E, F : long) return long is
      Buffer, Second_Buffer : Path_Buffer;
      Path, Second : System.Address;
      R : long;
   begin
      case N is
         when SYS_write =>
            declare
               V : aliased constant Io_Vector := (Bits (B), Bits (C));
            begin
               return Fd_Writev (Low (A), V'Address, 1);
            end;
         when SYS_sendto =>
            declare
               Nonblocking : aliased int := 0;
               Socket : constant System.Address := Datagram_Of (A, Nonblocking'Access);
               V : aliased constant Io_Vector := (Bits (B), Bits (C));
            begin
               if Socket /= System.Null_Address then
                  return Send_One
                    (Socket, (Name => Bits (E), Name_Length => Interfaces.C.unsigned'Mod (F),
                              Vectors => Unsigned_64 (To_Integer (V'Address)), Vector_Count => 1, others => <>),
                     Low (D), Nonblocking);
               elsif E /= 0 then
                  return Error (EISCONN);       --  a stream socket has its peer
               end if;
               return Fd_Writev (Low (A), V'Address, 1);
            end;
         when SYS_writev =>
            return Fd_Writev (Low (A), Address_Of (B), Low (C));
         when SYS_read =>
            return Fd_Read (Low (A), Address_Of (B), size_t'Mod (C));
         when SYS_recvfrom =>
            declare
               Nonblocking : aliased int := 0;
               Socket : constant System.Address := Datagram_Of (A, Nonblocking'Access);
               V : aliased constant Io_Vector := (Bits (B), Bits (C));
               H : aliased Message_Header :=
                 (Vectors => Unsigned_64 (To_Integer (V'Address)), Vector_Count => 1, others => <>);
               R : long;
            begin
               if Socket = System.Null_Address then
                  if E /= 0 then
                     return Error (EOPNOTSUPP);  --  connected pairs only
                  end if;
                  return Fd_Read (Low (A), Address_Of (B), size_t'Mod (C));
               elsif E /= 0 and then F /= 0 then
                  declare
                     Name_Length : Interfaces.C.unsigned with Import, Address => Address_Of (F);
                  begin
                     H.Name := Bits (E);
                     H.Name_Length := Name_Length;
                     R := Receive_One (Socket, H'Access, Low (D), Nonblocking);
                     if R >= 0 then
                        Name_Length := H.Name_Length;
                     end if;
                     return R;
                  end;
               end if;
               return Receive_One (Socket, H'Access, Low (D), Nonblocking);
            end;
         when SYS_sendmsg | SYS_recvmsg =>
            declare
               Nonblocking : aliased int := 0;
               Socket : constant System.Address := Datagram_Of (A, Nonblocking'Access);
               H : Message_Header with Import, Address => Address_Of (B);
            begin
               if Socket = System.Null_Address then
                  --  A stream (TCP or a pair): the vectors, no name or control.
                  if H.Vector_Count > IOV_MAX then
                     return Error (EMSGSIZE);
                  end if;
                  if N = SYS_sendmsg then
                     return Fd_Writev (Low (A), To_Address (Integer_Address (H.Vectors)),
                                       int (H.Vector_Count));
                  end if;
                  H.Control_Length := 0;
                  H.Flags := 0;
                  return Read_Vectors (Low (A), To_Address (Integer_Address (H.Vectors)),
                                       long (H.Vector_Count));
               end if;
               if N = SYS_sendmsg then
                  return Send_One (Socket, H, Low (C), Nonblocking);
               end if;
               declare
                  Copy : aliased Message_Header := H;
                  R : constant long := Receive_One (Socket, Copy'Access, Low (C), Nonblocking);
               begin
                  H.Name_Length := Copy.Name_Length;
                  H.Control_Length := Copy.Control_Length;
                  H.Flags := Copy.Flags;
                  return R;
               end;
            end;
         when SYS_sendmmsg | SYS_recvmmsg =>
            declare
               Nonblocking : aliased int := 0;
               Socket : constant System.Address := Datagram_Of (A, Nonblocking'Access);
            begin
               if Socket = System.Null_Address then
                  return Socket_Error (A, EOPNOTSUPP, ENOTSOCK);
               end if;
               --  recvmmsg's timeout (E) is not taken: deadlines through
               --  poll, or MSG_DONTWAIT.
               return (if N = SYS_sendmmsg
                       then Socket_Send_Messages (Socket, Address_Of (B), Interfaces.C.unsigned'Mod (C),
                                                  Low (D), Nonblocking)
                       else Socket_Receive_Messages (Socket, Address_Of (B), Interfaces.C.unsigned'Mod (C),
                                                     Low (D), Nonblocking));
            end;
         when SYS_readv =>
            return Read_Vectors (Low (A), Address_Of (B), C);
         when SYS_pread64 =>
            return Fd_Pread (Low (A), Address_Of (B), size_t'Mod (C), D);
         when SYS_pwritev2 =>
            return Error (EOPNOTSUPP);             --  musl then uses pwrite64
         when SYS_pwrite64 =>
            return Fd_Pwrite (Low (A), Address_Of (B), size_t'Mod (C), D);
         when SYS_sendfile =>
            return Send_File (Low (A), Low (B), Address_Of (C), size_t'Mod (D));
         when SYS_fadvise64 =>
            return 0;
         when SYS_fsync | SYS_fdatasync =>
            return Fd_Fsync (Low (A));
         when SYS_flock =>
            return Fd_Flock (Low (A), Low (B));
         when SYS_close =>
            return Fd_Close (Low (A));
         when SYS_ioctl =>
            if B /= FIONBIO then
               return Error (ENOTTY);              --  no device or terminal
            elsif C = 0 then
               return Error (EFAULT);
            end if;
            R := Fd_Fcntl (Low (A), F_GETFL, 0);
            if R < 0 then
               return R;
            end if;
            declare
               On : constant int with Import, Address => Address_Of (C);
            begin
               R := To_Long (if On /= 0 then Bits (R) or Bits (O_NONBLOCK)
                              else Bits (R) and not Bits (O_NONBLOCK));
            end;
            return Fd_Fcntl (Low (A), F_SETFL, R);
         when SYS_fstat =>
            return Fd_Fstat (Low (A), Address_Of (B));
         when SYS_fstatfs =>
            return Fd_Fstatfs (Low (A), Address_Of (B));
         when SYS_statfs =>
            return Path_Statfs (Address_Of (A), Address_Of (B));
         when SYS_chmod =>
            --  CuBit uses capability scopes rather than POSIX mode bits; verify
            --  the target exists so missing paths still fail with ENOENT.
            declare
               Status : Storage_Array (1 .. 256);
            begin
               R := Path_Stat (Address_Of (A), Status'Address);
               return (if R = 0 then 0 else R);
            end;
         when SYS_fchmod | SYS_fchown =>
            declare
               Status : Storage_Array (1 .. 256);
            begin
               R := Fd_Fstat (Low (A), Status'Address);
               return (if R = 0 then 0 else R);
            end;
         when SYS_lseek =>
            return Fd_Lseek (Low (A), B, Low (C));
         when SYS_open =>
            return Fd_Open (Address_Of (A), Low (B));
         when SYS_openat =>
            R := Resolve_At (A, Address_Of (B), Buffer, Path);
            return (if R /= 0 then R else Fd_Open (Path, Low (C)));
         when SYS_stat | SYS_lstat =>
            return Path_Stat (Address_Of (A), Address_Of (B));
         when SYS_unlink =>
            return Path_Remove (Address_Of (A), Remove_File);
         when SYS_rmdir =>
            return Path_Remove (Address_Of (A), Remove_Directory);
         when SYS_unlinkat =>
            R := Resolve_At (A, Address_Of (B), Buffer, Path);
            return (if R /= 0 then R
                    else Path_Remove (Path, (if Has (C, AT_REMOVEDIR)
                                             then Remove_Directory else Remove_File)));
         when SYS_mkdir =>
            return Path_Mkdir (Address_Of (A));
         when SYS_mkdirat =>
            R := Resolve_At (A, Address_Of (B), Buffer, Path);
            return (if R /= 0 then R else Path_Mkdir (Path));
         when SYS_rename =>
            return Path_Rename (Address_Of (A), Address_Of (B));
         when SYS_renameat | SYS_renameat2 =>
            if N = SYS_renameat2 and then E /= 0 then
               return Error (EINVAL);              --  no RENAME_* flags
            end if;
            R := Resolve_At (A, Address_Of (B), Buffer, Path);
            if R = 0 then
               R := Resolve_At (C, Address_Of (D), Second_Buffer, Second);
            end if;
            return (if R /= 0 then R else Path_Rename (Path, Second));
         when SYS_newfstatat =>
            if Has (D, AT_EMPTY_PATH) then
               declare
                  First : constant Character with Import, Address => Address_Of (B);
               begin
                  if First = NUL then
                     return Fd_Fstat (Low (A), Address_Of (C));
                  end if;
               end;
            end if;
            R := Resolve_At (A, Address_Of (B), Buffer, Path);
            return (if R /= 0 then R else Path_Stat (Path, Address_Of (C)));
         when SYS_access =>
            return Check_Access (Address_Of (A), Low (B));
         when SYS_faccessat | SYS_faccessat2 =>
            R := Resolve_At (A, Address_Of (B), Buffer, Path);
            return (if R /= 0 then R else Check_Access (Path, Low (C)));
         when SYS_readlink | SYS_readlinkat =>
            --  No symbolic links: an existing name is not one.
            if N = SYS_readlinkat then
               R := Resolve_At (A, Address_Of (B), Buffer, Path);
               if R /= 0 then
                  return R;
               end if;
            else
               Path := Address_Of (A);
            end if;
            declare
               Status : Storage_Array (1 .. 256);  --  struct stat, 144 bytes
            begin
               R := Path_Stat (Path, Status'Address);
            end;
            return (if R /= 0 then R else Error (EINVAL));
         when SYS_ftruncate =>
            return Fd_Ftruncate (Low (A), B);
         when SYS_truncate =>
            return Path_Truncate (Address_Of (A), B);
         when SYS_getdents64 =>
            return Fd_Getdents (Low (A), Address_Of (B), size_t'Mod (C));
         when SYS_fcntl =>
            return Fd_Fcntl (Low (A), Low (B), C);
         when SYS_getcwd =>
            return Get_Cwd (Address_Of (A), size_t'Mod (B));
         when SYS_chdir =>
            return Change_Directory (Address_Of (A));
         when SYS_fchdir =>
            return Fd_Fchdir (Low (A));

         when SYS_brk =>
            return Grow_Break (Bits (A));
         when SYS_mmap =>
            return Map (Bits (A), Bits (B), C, D, Low (E), F);
         when SYS_munmap =>
            --  The kernel's munmap semantics (MEM-007): every page of the
            --  range that lies in a mapping goes back, whole mappings, a
            --  head, a tail or a middle, across mappings and holes. A range
            --  that touches no mapping is refused (EINVAL; Linux returns 0).
            return (if Release_Region (Bits (A), Bits (B)) then 0 else Error (EINVAL));
         when SYS_madvise =>
            --  Advisory no-ops only. In particular no fork-related mapping
            --  semantics: AWS-LC probes support with invalid advice.
            --  DONTNEED does not reclaim backing: the kernel's decommit
            --  makes a range fault until it is committed again, and Linux
            --  programs expect to touch it at once (zero-filled).
            return (if C in MADV_NORMAL | MADV_RANDOM | MADV_SEQUENTIAL
                          | MADV_WILLNEED | MADV_DONTNEED | MADV_FREE
                    then 0 else Error (EINVAL));
         when SYS_mprotect =>
            if not Supported_Protection (C) then
               return Error (ENOSYS);
            end if;
            declare
               Status : Unsigned_64 :=
                 Change_Range_Raw (Bits (A), Bits (B), Access_Operation (C));
            begin
               if Status = 0 then
                  return 0;
               elsif Status = Owned_Memory_ABI.Refusal_Word (Owned_Memory_ABI.Not_Permitted) then
                  return Error (ENOSYS);
               elsif C /= PROT_NONE
                 and then Status = Owned_Memory_ABI.Refusal_Word (Owned_Memory_ABI.Not_Backed)
               then
                  Status := Open_Reserved (Bits (A), Bits (B), C);
                  if Status = 0 then
                     return 0;
                  elsif Status = Owned_Memory_ABI.Refusal_Word (Owned_Memory_ABI.Not_Permitted) then
                     return Error (ENOSYS);
                  end if;
               end if;
               return Error (EINVAL);
            end;
         when SYS_mremap =>
            return Error (ENOMEM);                 --  musl falls back to copying

         when SYS_futex =>
            return Futex (Address_Of (A), Low (B), Low (C), Address_Of (D), Low (F));
         when SYS_set_tid_address =>
            return Main_Thread_Id;
         when SYS_set_robust_list | SYS_sigaltstack =>
            return 0;
         when SYS_exit =>
            --  musl's pthread_exit, joinable threads (detached ones end in
            --  __unmapself). The thread-local block is still this thread's:
            --  a joiner waits for the kernel to clear the thread-list lock.
            --  The heap first: it reads its thread-local slot.
            Release_Thread_Heap;
            if Release_Secondary_Stack'Address /= System.Null_Address then
               Release_Secondary_Stack;
            end if;
            loop
               R := To_Long (Kernel (K.Thread_Exit));
            end loop;
         when SYS_exit_group =>
            Exit_Process (Low (A));
         when SYS_getpid =>
            --  The identity (KERN-003) folded to a pid_t, as posix_spawn
            --  reports children.
            declare
               Own_Identity : Unsigned_64
                 with Import, Volatile, Atomic,
                      Address => System.Storage_Elements.To_Address
                        (Readiness_Publication.Identity_Address);
               Self : constant CuBit.Process_IDs.Process_ID :=
                 CuBit.Process_IDs.From_Word (Own_Identity);
            begin
               return (if CuBit.Process_IDs.Is_Process (Self)
                       then long (CuBit.Process_IDs.POSIX_Of (Self))
                       else -1);
            end;
         when SYS_gettid =>
            return Thread_Id;
         when SYS_sched_yield =>
            R := To_Long (Kernel (K.Yield));
            return 0;
         when SYS_sched_setaffinity =>
            --  Mesa util_queue / ACO threads request CPU affinity hints; accept
            --  as a no-op so libc never opens a competing logstore channel.
            return 0;
         when SYS_sched_getaffinity =>
            if B < CPU_Mask_Bytes then
               return Error (EINVAL);
            end if;
            Zero (Address_Of (C), Natural (long'Min (B, Maximum_CPU_Set_Bytes)));
            declare
               CPUs : constant Positive := CuBit.Published_Clock.Online_CPUs;
               Mask : Unsigned_64 with Import, Address => Address_Of (C);
            begin
               Mask := (if CPUs >= 64 then Unsigned_64'Last
                        else Shift_Left (Unsigned_64 (1), CPUs) - 1);
            end;
            return CPU_Mask_Bytes;

         when SYS_clock_gettime =>
            return Clock_Get_Time (A, Address_Of (B));
         when SYS_clock_getres =>
            if B /= 0 then
               declare
                  T : Timespec with Import, Address => Address_Of (B);
               begin
                  T := (Seconds => 0,
                        Nanoseconds => (if Coarse (A) then Nanoseconds_Per_Millisecond
                                        else Nanoseconds_Per_Microsecond));
               end;
            end if;
            return 0;
         when SYS_nanosleep =>
            return Sleep (CLOCK_MONOTONIC, 0, Address_Of (A));
         when SYS_clock_nanosleep =>
            return Sleep (A, B, Address_Of (C));

         when SYS_poll =>
            return Fd_Poll (Address_Of (A), unsigned_long'Mod (B),
                            unsigned_long ((if Low (C) < 0 then Forever
                                            elsif C = 0 then 0
                                            else After (Now_Milliseconds, Bits (C)))));
         when SYS_ppoll =>
            declare
               Valid_Time : Boolean;
               Deadline : constant Unsigned_64 :=
                 Relative_Deadline (Address_Of (C), Valid_Time);
            begin
               if not Valid_Time then
                  return Error (EINVAL);
               end if;
               return Fd_Poll (Address_Of (A), unsigned_long'Mod (B),
                               unsigned_long (Deadline));
            end;
         when SYS_select =>
            declare
               T : constant Timeval with Import, Address => Address_Of (E);
            begin
               if E /= 0 and then not Valid (T) then
                  return Error (EINVAL);
               end if;
               return Select_Descriptors
                 (A, Address_Of (B), Address_Of (C), Address_Of (D),
                  (if E = 0 then Forever
                   else After (Now_Milliseconds, Milliseconds (T))));
            end;
         when SYS_pselect6 =>
            --  No signals are delivered, so the mask (F) changes nothing.
            declare
               Valid_Time : Boolean;
               Deadline : constant Unsigned_64 :=
                 Relative_Deadline (Address_Of (E), Valid_Time);
            begin
               if not Valid_Time then
                  return Error (EINVAL);
               end if;
               return Select_Descriptors
                 (A, Address_Of (B), Address_Of (C), Address_Of (D), Deadline);
            end;

         when SYS_pipe =>
            return Fd_Pipe (Address_Of (A), 0);
         when SYS_pipe2 =>
            return Fd_Pipe (Address_Of (A), Low (B));
         when SYS_socketpair =>
            --  Connected local stream pairs only.
            if A /= AF_UNIX
              or else To_Long (Bits (B) and Bits (Socket_Type_Mask)) /= SOCK_STREAM
            then
               return Error (EAFNOSUPPORT);
            end if;
            return Fd_Socketpair (Address_Of (D), Socket_Flags (B));
         when SYS_socket =>
            declare
               Kind : constant long := To_Long (Bits (B) and Bits (Socket_Type_Mask));
            begin
               if A not in AF_INET | AF_INET6 then
                  return Error (EAFNOSUPPORT);
               elsif Kind = SOCK_STREAM and then A = AF_INET and then (C = 0 or else C = IPPROTO_TCP) then
                  return Fd_Socket (int (SOCK_STREAM), int (A), Socket_Flags (B));
               elsif Kind = SOCK_DGRAM and then (C = 0 or else C = IPPROTO_UDP) then
                  return Fd_Socket (int (SOCK_DGRAM), int (A), Socket_Flags (B));
               elsif Kind = SOCK_STREAM and then A = AF_INET6 then
                  return Error (EAFNOSUPPORT);   --  TCP over IPv6: not yet
               end if;
               return Error (EPROTONOSUPPORT);
            end;
         when SYS_connect =>
            declare
               Nonblocking : aliased int := 0;
               Socket : constant System.Address :=
                 Fd_Net_Socket (Low (A), Nonblocking'Address);
            begin
               if Socket = System.Null_Address then
                  return Socket_Error (A, EISCONN, ENOTSOCK);
               end if;
               return Socket_Connect (Socket, Address_Of (B),
                                   Interfaces.C.unsigned'Mod (C), Nonblocking);
            end;
         when SYS_getsockopt =>
            return Get_Socket_Option (A, B, C, Address_Of (D), Address_Of (E));
         when SYS_setsockopt =>
            --  netstack chooses these; the common tuning options are accepted.
            if Fd_Is_Socket (Low (A)) = 0 then
               return Error (ENOTSOCK);
            elsif B = SOL_SOCKET and then C = SO_RXQ_OVFL and then D /= 0
              and then Socket_Of (A) /= System.Null_Address
            then
               declare
                  On : constant int with Import, Address => Address_Of (D);
               begin
                  Socket_Report_Drops (Socket_Of (A), On);
               end;
               return 0;
            elsif (B = IPPROTO_TCP and then C = TCP_NODELAY)
              or else (B = SOL_SOCKET and then C in SO_KEEPALIVE | SO_REUSEADDR
                                               | SO_RCVBUF | SO_SNDBUF | SO_LINGER)
            then
               return 0;
            end if;
            Unsupported ("setsockopt", C);
            return Error (ENOPROTOOPT);
         when SYS_getpeername =>
            declare
               Socket : constant System.Address := Socket_Of (A);
            begin
               if Socket = System.Null_Address then
                  return Socket_Error (A, ENOTCONN, ENOTSOCK);
               end if;
               return Socket_Peer (Socket, Address_Of (B), Address_Of (C));
            end;
         when SYS_getsockname =>
            return Get_Socket_Name (A, Address_Of (B), Address_Of (C));
         when SYS_bind | SYS_listen =>
            declare
               Socket : constant System.Address := Socket_Of (A);
            begin
               if Socket = System.Null_Address then
                  return Socket_Error (A, EOPNOTSUPP, ENOTSOCK);
               end if;
               return (if N = SYS_bind
                       then Socket_Bind (Socket, Address_Of (B), Interfaces.C.unsigned'Mod (C))
                       else Socket_Listen (Socket, Low (B)));
            end;
         when SYS_accept =>
            return Fd_Accept (Low (A), Address_Of (B), Address_Of (C), 0);
         when SYS_accept4 =>
            return Fd_Accept (Low (A), Address_Of (B), Address_Of (C), Socket_Flags (D));
         when SYS_dup =>
            return Fd_Dup (Low (A), 0, -1, 0);
         when SYS_dup2 =>
            return Fd_Dup (Low (A), 0, Low (B), 0);
         when SYS_dup3 =>
            if A = B then
               return Error (EINVAL);
            end if;
            return Fd_Dup (Low (A), 0, Low (B), (if Has (C, O_CLOEXEC) then 1 else 0));
         when SYS_shutdown =>
            declare
               Socket : constant System.Address := Socket_Of (A);
            begin
               if Socket /= System.Null_Address then
                  return Socket_Shutdown (Socket, Low (B));
               end if;
               return (if Fd_Is_Socket (Low (A)) /= 0 then 0 else Error (ENOTSOCK));
            end;

         when SYS_getrandom =>
            return Get_Random (Address_Of (A), size_t'Mod (B));

         when SYS_rt_sigprocmask =>
            --  No signal is ever blocked.
            if C /= 0 and then D > 0 then
               Zero (Address_Of (C),
                     Natural (long'Min (D, Signal_Set_Maximum_Bytes)));
            end if;
            return 0;
         when SYS_rt_sigaction =>
            if C /= 0 then
               Zero (Address_Of (C), Signal_Action_Bytes);
            end if;
            return 0;
         when SYS_tkill | SYS_tgkill =>
            --  A thread of this process (raise, abort): CuBit has no
            --  signal handlers, so a signal ends the process.
            declare
               Signal : constant long := (if N = SYS_tgkill then C else B);
            begin
               if Signal = 0 then
                  return 0;
               end if;
               Exit_Process (Low (Signal_Exit_Base + Signal));
            end;
         when SYS_kill =>
            --  This process (its pid, or 0: CuBit has no process groups):
            --  no handlers, so a signal ends it. A child it launched: through
            --  its launch handle (CuBit.Libc_Process.Signal_Child). Anyone
            --  else: not there for this process (ESRCH), never "alive".
            declare
               Own_Identity : Unsigned_64
                 with Import, Volatile, Atomic,
                      Address => System.Storage_Elements.To_Address
                        (Readiness_Publication.Identity_Address);
               Self : constant CuBit.Process_IDs.Process_ID :=
                 CuBit.Process_IDs.From_Word (Own_Identity);
               Own : constant Boolean :=
                 A = 0 or else (CuBit.Process_IDs.Is_Process (Self)
                                and then A = long (CuBit.Process_IDs.POSIX_Of (Self)));
               Result : int;
            begin
               if Own then
                  if B = 0 then
                     return 0;
                  end if;
                  Exit_Process (Low (Signal_Exit_Base + B));
               elsif A < 0 or else A > long (int'Last) or else B < 0 or else B > long (int'Last) then
                  return Error (if A < 0 then ESRCH else EINVAL);
               end if;
               Result := CuBit.Libc_Process.Signal_Child (int (A), int (B));
               return (if Result = 0 then 0 else Error (Result));
            end;

         when SYS_getuid | SYS_geteuid | SYS_getgid | SYS_getegid =>
            return 0;
         when SYS_getresuid | SYS_getresgid =>
            declare
               procedure Store_Zero (Ptr : long);
               procedure Store_Zero (Ptr : long) is
               begin
                  if Ptr /= 0 then
                     declare
                        Target : Unsigned_32 with Import, Address => Address_Of (Ptr);
                     begin
                        Target := 0;
                     end;
                  end if;
               end Store_Zero;
            begin
               Store_Zero (A);
               Store_Zero (B);
               Store_Zero (C);
            end;
            return 0;
         when SYS_uname =>
            return Uname (Address_Of (A));
         when SYS_sysinfo =>
            return Sysinfo (Address_Of (A));
         when SYS_prlimit64 =>
            if D /= 0 then
               declare
                  type Limits is array (1 .. 2) of Unsigned_64;
                  Limit : Limits with Import, Address => Address_Of (D);
               begin
                  Limit := [others => RLIM_INFINITY];
               end;
            end if;
            return 0;
         when SYS_prctl =>
            if A = PR_SET_NAME then
               declare
                  Source : constant String (1 .. Thread_Name_Bytes - 1)
                  with Import, Address => Address_Of (B);
               begin
                  Thread_Name := [others => NUL];
                  for I in Source'Range loop
                     exit when Source (I) = NUL;
                     Thread_Name (I) := Source (I);
                  end loop;
               end;
               return 0;
            elsif A = PR_GET_NAME then
               declare
                  Target : String (1 .. Thread_Name_Bytes)
                  with Import, Address => Address_Of (B);
               begin
                  Target := Thread_Name;
               end;
               return 0;
            end if;
            return Error (EINVAL);
         when SYS_membarrier =>
            return Error (ENOSYS);
         when others =>
            Unimplemented (N);
            return Error (ENOSYS);
      end case;
   end Dispatch;

   function Send_Multiple
     (Fd : Interfaces.C.int; Messages : System.Address; Count : Interfaces.C.unsigned;
      Flags : Interfaces.C.int) return Interfaces.C.int
   is
      R : constant long := Dispatch
        (SYS_sendmmsg, long (Fd), To_Long (Unsigned_64 (To_Integer (Messages))), long (Count),
         long (Flags), 0, 0);
   begin
      if R < 0 then
         CuBit.Libc_Imports.Errno_Location.all := Interfaces.C.int (-R);
         return -1;
      end if;
      return Interfaces.C.int (R);
   end Send_Multiple;

end CuBit.Libc_System_Calls;
