------------------------------------------------------------------------------
--  CuBit capability non-amplification regression app
--
--  This deliberately authorityless process attempts the operations that once
--  made the self CAP_PROCESS an ambient privilege-escalation path, and checks
--  the handle table's semantics (CAP-002, docs/capability-handles.md): a
--  forged word names nothing, a closed handle is refused, a stale handle
--  never reaches what was placed in its slot later, the handle limit is
--  enforced, and a capability is taken only where one was offered.
--
--  Raw system calls are deliberate: this test speaks to the kernel past the
--  runtime's typed glue, as a hostile program would. Its only handles are
--  the launcher's "self" and "self-process" entries.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles.Services;
with CuBit.Console_Route;
with CuBit.Monotonic;
with Notification_ABI;
with CuBit.Waits;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with CuBit.System_Facts;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Handles.Endpoint_Objects;
with CuBit.Handles.Control;
with CuBit.Handles.Devices;
with CuBit.Handles.Startup;
with CuBit.Owned_Reservations;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with Endpoint_ABI;
with CuBit.Metric_Outlet;
with CuBit.Startup_State;
with CuBit.Startup_Tables;
with System_Publications;
with Startup;
with Capability_Test_Helper;

procedure Main is
   use ASCII;

   package IPC renames CuBit.Handles.IPC;
   package ST renames CuBit.Startup_Tables;
   use type ABI.Refusal;
   use type ABI.Kind;
   use type ABI.Inspection;
   use type ST.Handle_Limit;
   use type IPC.Carried_Kind;
   use type IPC.Reply_Outcome;

   --  Raw ABI numbers this test calls past the glue (Capability_ABI and
   --  the kernel's syscall table; CuBit.Handles.Kernel is the runtime's).
   Raw_Send_Event : constant Unsigned_64 := 19;
   Raw_Spawn      : constant Unsigned_64 := 60;
   --  Retired: POLICY_MINT (72), MINT_FOR_INCARNATION (120),
   --  DELEGATE_ENDPOINT (121), RESTORE_REPLY (136).
   Retired_Policy_Mint       : constant Unsigned_64 := 72;
   Retired_Mint_Incarnation  : constant Unsigned_64 := 120;
   Retired_Delegate_Endpoint : constant Unsigned_64 := 121;
   Retired_Restore_Reply     : constant Unsigned_64 := 136;
   Retired_Wait              : constant Unsigned_64 := 149;
   --  Under the contiguous 1 .. 14 ABI, 0 and every number >= 15 (including
   --  all retired and formerly sparse syscall numbers) are unknown.
   type Removed_Call_List is array (Positive range <>) of Unsigned_64;
   Removed_Sync_Calls : constant Removed_Call_List :=
     [0, 15, 18, 19, 29, 30, 31, 32, 33, 36, 37, 42, 48, 51, 52, 60, 70,
      73, 74, 75, 76, 81, 84, 90, 91, 93, 102, 103, 106, 108, 109, 110,
      111, 112, 118, 122, 126, 128, 129, 130, 131, 132, 135, 137, 138,
      139, 140, 143, 146, 147, 148, 149, 150, 151, 152, 153, 154, 155,
      2000];
   --  Every number a slot was once written as (the old 64-entry table).
   Old_Slot_Count : constant := 64;
   --  The manifest's handle limit (Handle_Limit.At_Most 8).
   Handle_Limit   : constant := 8;
   --  The launcher's three self entries (self, self-recv, self-process) in the
   --  startup table, plus the read-only launch envelope CAP_MEMORY handle (M3)
   --  in the handle table.
   Self_Entries     : constant := 3;
   Envelope_Entries : constant := 1;
   --  Its logstore entry (ABI-002), when the launch granted it, counts too.
   Logstore : constant CuBit.Handles.Startup.Optional_Endpoint :=
     CuBit.Handles.Startup.Optional_Endpoint_Named ("logstore");
   Logstore_Entries : constant Natural := (if Logstore.Present then 1 else 0);
   ERROR_RESULT : constant Unsigned_64 := Unsigned_64'Last;
   --  INSPECT's answer for a live entry.
   Inspected    : constant Unsigned_64 := 0;
   --  One generation step in a handle word (generation << 32 | slot).
   Generation_Step : constant Unsigned_64 := 2 ** ABI.Slot_Field_Bits;
   --  The ACPI hardware grant's binding name in acpi.svc's manifest
   --  (its windows are "hardware-io-K" and "hardware-mem-K").
   ACPI_Binding : constant String := "hardware";
   --  A firmware page (the BIOS ROM area) and where a mapping of it would go.
   Firmware_Probe : constant Unsigned_64 := 16#000F_0000#;
   Probe_Virtual  : constant Unsigned_64 := 16#6000_0000_0000#;
   --  q35's PCI segment 0 bus 0 configuration (its MCFG's ECAM base): the
   --  ACPI hardware grant's opt-in PCI configuration window (ACPI-PCI-001).
   PCI_Config_Probe : constant Unsigned_64 := 16#B000_0000#;
   Slot_Mask       : constant Unsigned_64 := Generation_Step - 1;
   --  Tokens of this test's requests to itself.
   Self_Token_First : constant Unsigned_64 := 16#CA9_0000#;
   Probe_Label      : constant Unsigned_32 := 16#7E59#;

   Inspection : aliased ABI.Inspection := [others => 0];

   function Address_Number is new Ada.Unchecked_Conversion
     (System.Address, Unsigned_64);
   function Number_Address is new Ada.Unchecked_Conversion
     (Unsigned_64, System.Address);

   PID    : Unsigned_64;
   Process_Manager : Process_ID;
   Result : Unsigned_64;
   Passed : Boolean := True;

   function Syscall_Registers_Preserved
     (Number, Argument : Unsigned_64) return Unsigned_64
     with Import, Convention => C,
          External_Name => "syscall_registers_preserved";
   Blocking_Wait_Us : constant := 10_000;
   function Syscall_Wait_Registers_Preserved
     (Number, A0, A1, A2, A3 : Unsigned_64) return Unsigned_64
     with Import, Convention => C,
          External_Name => "syscall_wait_registers_preserved";

   --  The launcher's self entries, and their raw words for forging.
   Self         : Endpoint;
   Self_Process : CuBit.Handles.Process;
   Self_Word    : Unsigned_64;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      if Condition then
         debugPrint ("capability-test: " & Name & " PASS" & LF);
      else
         debugPrint ("capability-test: " & Name & " FAIL" & LF);
         Passed := False;
      end if;
   end Check;

   --  Inspect_Label Call on own CAP_PROCESS: 0, or a refusal code. The kernel
   --  writes the record only for a live entry, whose generation is never 0;
   --  the buffer is cleared first, so a refusal must also leave it untouched.
   function Raw_Inspect_Word (Word : Unsigned_64) return Unsigned_64 is
      Self_Proc : constant Unsigned_64 := CuBit.Startup_State.Self_Process;
      Msg       : aliased Message := NULL_MESSAGE;
      Tag       : Unsigned_64;
   begin
      Inspection := [others => 0];
      Msg.tag.label := ABI.Inspect_Label;
      Msg.tag.length := 2;
      Msg.words := [Word, Address_Number (Inspection'Address), 0, 0];
      Tag := CuBit.Kernel_Calls.Call
        (CuBit.Kernel_ABI.Call_Endpoint, Self_Proc, Address_Number (Msg'Address),
         0, Endpoint_ABI.Forever);
      if Tag = 0 or else Tag = ERROR_RESULT or else Msg.tag.label /= ABI.Inspect_Label then
         return ABI.Refusal_Word (ABI.Stale_Handle);
      end if;
      return Msg.words (0);
   end Raw_Inspect_Word;

   --  Whether Word names a live entry of this process's table.
   function Names_Entry (Word : Unsigned_64) return Boolean is
     (Raw_Inspect_Word (Word) = Inspected and then Inspection (ABI.Generation) /= 0);

   --  A receive's result named a process that sent it (Endpoint_ABI.
   --  Received, and not 0, the kernel's own notice).
   function From_Sender (Result : Unsigned_64) return Boolean is
     (Endpoint_ABI.Received (Result) and then Result /= 0);

   --  Whether the kernel refused Word for Why, writing nothing.
   function Refused_As (Word : Unsigned_64; Why : ABI.Refusal) return Boolean is
     (Raw_Inspect_Word (Word) = ABI.Refusal_Word (Why)
      and then Inspection = ABI.Inspection'(others => 0));

   --  Created endpoints (IPC revision 2, S2b slice 1), against this
   --  program's small handle limit (Handle_Limit): a Create whose receive
   --  right does not fit is refused Handle_Refused with the table's
   --  Limit_Reached word, and leaves no endpoint and no charge behind (the
   --  quota itself is checked by notify-check, whose table is larger).
   procedure Check_Endpoint_Creation is
      package EP renames CuBit.Handles.Endpoint_Objects;
      Self : constant Process := EP.Own_Process;
      Rights : array (1 .. EP.ABI.Per_Process_Endpoints) of EP.Receive_Right :=
        [others => EP.No_Receive_Right];
      Last : EP.ABI.Outcome := EP.ABI.Ok;
      Made : Natural := 0;
      All_Closed : Boolean := True;
      Extra : EP.Receive_Right;
   begin
      for K in Rights'Range loop
         Last := EP.Create (Self, Rights (K));
         exit when EP.ABI."/=" (Last, EP.ABI.Ok);
         Made := Made + 1;
      end loop;
      Check (Made > 0 and then Made < Rights'Length
             and then EP.ABI."=" (Last, EP.ABI.Handle_Refused)
             and then Names_Entry (EP.Word_Of (Rights (1)))
             and then Inspection (ABI.Capability_Kind) = ABI.Kind'Enum_Rep (ABI.Endpoint_Recv),
             "endpoint create stops at the handle limit, Handle_Refused");
      for K in 1 .. Made loop
         All_Closed := EP.Close (Rights (K)) and then All_Closed;
      end loop;
      Check (All_Closed and then EP.ABI."=" (EP.Create (Self, Extra), EP.ABI.Ok)
             and then EP.Close (Extra),
             "a refused endpoint create leaves no charge behind");
   end Check_Endpoint_Creation;

   procedure Check_Heap_Admission is
      Zero_Syscall : constant Unsigned_64 := 0;
      Allocation : Unsigned_64;
      Zeroed : Boolean := True;
      type Page_Bytes is array (Natural range 0 .. 8191) of Unsigned_8;
   begin
      Check (syscall (Zero_Syscall, 0) = ABI.No_Such_Call, "zero syscall rejected");
      Check (CuBit.Owned_Reservations.Reserve (Unsigned_64'Last) = 0,
             "owned-region wrapping request rejected");
      for Attempt in 1 .. 2 loop
         Check (CuBit.Owned_Reservations.Reserve (16#0000_8000_0000_0000#) = 0,
                "owned-region oversized request rejected");
      end loop;
      Allocation := CuBit.Owned_Reservations.Allocate (8192);
      Check (Allocation /= 0, "owned-region usable after rejected requests");
      if Allocation /= 0 then
         declare
            Bytes : Page_Bytes with Import, Address => Number_Address (Allocation);
         begin
            for I in Bytes'Range loop
               Zeroed := Zeroed and then Bytes (I) = 0;
               Bytes (I) := Unsigned_8 (I mod 251);
            end loop;
            Check (Zeroed and then Bytes (8191) = Unsigned_8 (8191 mod 251),
                   "owned-region admitted pages zeroed and writable");
         end;
         Check (CuBit.Owned_Reservations.Free (Allocation, 8192),
                "owned-region freed cleanly");
      end if;
   end Check_Heap_Admission;

   procedure Check_Stack_Growth is
      type Stack_Bytes is array (Natural range 0 .. 65_535) of Unsigned_8;
      Bytes : Stack_Bytes with Volatile;
      Correct : Boolean := True;
   begin
      -- Touch each page, then revisit it. Volatile keeps the compiler from
      -- replacing this with a scalar and bypassing real user page faults.
      for Page in 0 .. 15 loop
         Bytes (Page * 4096) := Unsigned_8 (Page + 1);
      end loop;
      for Page in 0 .. 15 loop
         Correct := Correct and then Bytes (Page * 4096) = Unsigned_8 (Page + 1);
      end loop;
      Check (Correct, "stack demand pages writable and retained");
   end Check_Stack_Growth;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console;
   --  queued until the handle-table checks are done (Attach below).
   CuBit.Console_Route.Route_Awaiting;
   Check_Stack_Growth;
   Check_Heap_Admission;
   Check_Endpoint_Creation;
   --  The shared result words (IPC revision 2, S2b's ABI step): a kernel
   --  label this runtime does not know ends the call, never answers it;
   --  REPLY_REVOKED is its own ending; no word a receive on a receive
   --  right may return names a sender.
   declare
      function Tag_Of (Label : Unsigned_32) return MessageTag is
        ((label => Label, length => 0, protocol => 0, ipc => <>, reserved => 0));
      Unknown_Kernel_Label : constant Unsigned_32 := Kernel_Reply_First + 16#FF#;
   begin
      Check (Ending_Of (Tag_Of (Unknown_Kernel_Label)) = Call_Ended
             and then Ending_Of (Tag_Of (REPLY_REVOKED)) = Call_Revoked
             and then Ending_Of (Tag_Of (REPLY_ENDED)) = Call_Ended
             and then Ending_Of (Tag_Of (REPLY_TIMEOUT)) = Call_Timed_Out
             and then Ending_Of (Tag_Of (Kernel_Reply_First - 1)) = Call_Answered,
             "kernel reply labels end a call, known or not");
      Check (not Endpoint_ABI.Received (Endpoint_ABI.Endpoint_Ended)
             and then not Endpoint_ABI.Received (Endpoint_ABI.Right_Moved)
             and then not Endpoint_ABI.Received (Endpoint_ABI.Refused)
             and then not Endpoint_ABI.Received (Endpoint_ABI.Nothing)
             and then Endpoint_ABI.Received (0),
             "receive result words never name a sender");
   end;
   Check (Syscall_Registers_Preserved (CuBit.Kernel_ABI.Yield, 0) = 1,
          "syscall registers normal return");
   Check (Syscall_Registers_Preserved (Unsigned_64'Last, 0) = 1,
          "syscall registers unknown call");
   Check (Syscall_Registers_Preserved (Raw_Spawn, 0) = 1,
          "syscall registers denied call");
   --  A blocking call: WAIT_ONE's Timer form, Blocking_Wait_Us from now.
   Check (Syscall_Wait_Registers_Preserved
            (CuBit.Kernel_ABI.Wait_One, Notification_ABI.Timer, 0, 0,
             CuBit.Monotonic.Microseconds + Blocking_Wait_Us) = 1,
          "syscall registers blocking return");

   PID := Own_Process_Word;
   Check (PID > 0 and then PID /= ERROR_RESULT, "getpid");

   --  The startup table holds exactly what the launcher gives every
   --  process (its manifest requests nothing).
   Check (CuBit.Startup_State.Current.Count = Self_Entries + Logstore_Entries
          and then CuBit.Startup_State.Current.Limit =
                   (Kind => ST.At_Most, Count => Handle_Limit),
          "startup table holds only the self entries and logstore, with the declared limit");
   --  MET-002: no metric outlet entry for a program that does not declare
   --  the com.cubit-os.stdmetric outlet, as this manifest does not (the
   --  metrics-latency test checks the same with metrics.svc running).
   Check (ST.Find (CuBit.Startup_State.Current, ST.To_Name (CuBit.Metric_Outlet.Startup_Binding)) = 0
          and then not CuBit.Handles.Startup.Optional_Endpoint_Named
                         (CuBit.Metric_Outlet.Startup_Binding).Present,
          "no metric outlet without its declaration");
   Self := CuBit.Handles.Startup.Endpoint_Named (ST.Self_Text);
   Self_Process := CuBit.Handles.Startup.Process_Named (ST.Self_Process_Text);
   Self_Word := CuBit.Startup_State.Granted (ST.Self_Text, ST.Endpoint);
   Check (Valid (Self) and then Valid (Self_Process)
          and then Names_Entry (Self_Word),
          "self entries are current handles");

   --  Firmware memory (the ACPI hardware grant's NVS runs and FACS page)
   --  reaches only a program that declares Request.ACPI_Hardware and whose
   --  startup entry approves it: this one has no grant entry and no window,
   --  and no word it can forge names one (a firmware page maps only through
   --  a kernel firmware-memory capability, never one of another kind).
   Check (CuBit.Startup_State.Granted (ACPI_Binding, ST.ACPI_Hardware) = ST.No_Handle
          and then not CuBit.Handles.Startup.Optional_Device_Memory_Named
                         (ACPI_Binding & "-mem-1").Present,
          "no firmware-memory window without the ACPI hardware grant");
   Check (syscall (70, Firmware_Probe, Probe_Virtual, 1, 1, Self_Word) /= 0  -- capability-check: forged on purpose
          and then syscall (70, Firmware_Probe, Probe_Virtual, 1, 1, Self_Word + Generation_Step) /= 0,  -- capability-check: forged on purpose
          "firmware pages never map through a forged or foreign handle");
   Check (syscall (70, PCI_Config_Probe, Probe_Virtual, 1, 1, Self_Word) /= 0  -- capability-check: forged on purpose
          and then syscall (70, PCI_Config_Probe, Probe_Virtual, 1, 1, Self_Word + Generation_Step) /= 0,  -- capability-check: forged on purpose
          "PCI configuration never maps through a forged or foreign handle");

   --  No ambient authority by number: every word a slot was once written
   --  as (generation 0) names nothing, kernel tables included.
   declare
      All_Refused : Boolean := True;
   begin
      for Old_Slot in Unsigned_64 range 0 .. Old_Slot_Count - 1 loop
         All_Refused := All_Refused
           and then Refused_As (Old_Slot, ABI.Invalid_Handle);
      end loop;
      Check (All_Refused, "no ambient capability at any old slot number");
   end;

   --  Forged words in the raw glue: the self entry's slot with a generation
   --  never issued, a slot past the table, the all-ones sentinel.
   Check (Refused_As (Self_Word + Generation_Step, ABI.Invalid_Handle),
          "forged future generation refused");
   Check (Refused_As ((Self_Word and not Slot_Mask) or Slot_Mask, ABI.Invalid_Handle),
          "forged slot past the table refused");
   Check (not Names_Entry (ERROR_RESULT), "all-ones word refused");
   declare
      Forged_Call : aliased Message := NULL_MESSAGE;
      --  The reply tag's label is its low word: a refused call answers the
      --  null label (as an authorityless one does below), or the error word.
      Label_Mask : constant Unsigned_64 := 16#FFFF_FFFF#;
      Answer : constant Unsigned_64 :=
        syscall (CuBit.Kernel_ABI.Call_Endpoint,
                 Self_Word + Generation_Step,
                 Address_Number (Forged_Call'Address), 0, Wait_Forever);
   begin
      Check (Answer = ERROR_RESULT
             or else (Answer and Label_Mask) = Unsigned_64 (NULL_TAG.label),
             "call through a forged endpoint word refused");
   end;

   declare
      D : constant IPC.Description := IPC.Describe (Self_Process);
   begin
      Check (D.Current and then D.Kind = ABI.Process
             and then D.Held = Read_Write,
             "self process rights attenuated");
   end;

   --  KERN-003: an identity names one life. The self endpoint names this
   --  process by its identity.
   declare
      D : constant IPC.Description := IPC.Describe (Self);
   begin
      Check (D.Current and then D.Kind = ABI.Endpoint and then D.Object = PID,
             "self endpoint names this identity");
      Check (D.Current and then not D.Held.Grant,
             "self endpoint cannot be passed on");
   end;

   --  Nothing derives from a capability without Grant, whatever is asked:
   --  the same rights, fewer, or more (rights never widen).
   declare
      Same  : constant Endpoint := CuBit.Handles.Control.Derive (Copy (Self, Read_Write));
      Fewer : constant Endpoint := CuBit.Handles.Control.Derive (Copy (Self, Read_Only));
      More  : constant Endpoint := CuBit.Handles.Control.Derive
        (Copy (Self, (Read | Write | Grant => True, others => False)));
      Process_Copy : constant CuBit.Handles.Process :=
        CuBit.Handles.Control.Derive
          (Copy (Self_Process, (Read | Write | Execute | Grant => True, others => False)));
   begin
      Check (not Valid (Same) and then not Valid (Fewer) and then not Valid (More)
             and then not Valid (Process_Copy),
             "no derivation from a capability without grant");
      Check (IPC.Describe (Self).Held = Read_Write
             and then IPC.Describe (Self_Process).Held = Read_Write,
             "refused derivations leave the source unchanged");
   end;

   --  IPC revision 2, E4: event publication syscall (19) is retired outright
   --  and must answer No_Such_Call.
   Process_Manager := Registered_Driver (DRIVER_PROCMGR);
   Check (syscall (Raw_Send_Event, To_Word (Process_Manager), 0, 0, 0, 0, 0)
            = ABI.No_Such_Call,
          "retired SEND_EVENT rejected");

   --  Deliberately invoke the retired ABI number, not a runtime alias.
   --  Unknown syscalls answer No_Such_Call; the old unchecked submit
   --  returned one.
   Result := syscall (23, To_Word (Process_Manager), 0, 0, 0, 0, 0);  -- capability-check: forged on purpose
   Check (Result = ABI.No_Such_Call, "retired PID submit rejected");
   --  IPC revision 2, E6: SUBMIT_VIA_ENDPOINT_CAPABILITY (42) is retired.
   Check (syscall (42, Self_Word, 0, 0, 0, 0, 0) = ABI.No_Such_Call,  -- capability-check: forged on purpose
          "retired capability submit rejected");
   --  The retired INFO (15), RECEIVE_EVENT (20), VIRT_TO_PHYS (50),
   --  SET_SYSINFO (77) and SET_WELL_KNOWN (107) are unknown now
   --  (docs/syscall-retirement.md); each used to answer something nonzero
   --  here (the secondary stack, a physical address, a registration).
   Check (syscall (15, 1001) = ABI.No_Such_Call, "retired INFO rejected");  -- capability-check: forged on purpose
   Check (syscall (50, Address_Number (Main'Address)) = ABI.No_Such_Call, "retired VIRT_TO_PHYS rejected");  -- capability-check: forged on purpose
   Check (syscall (77, 1403, 1) = ABI.No_Such_Call, "retired SET_SYSINFO rejected");  -- capability-check: forged on purpose
   Check (syscall (107, 1, PID) = ABI.No_Such_Call, "retired SET_WELL_KNOWN rejected");  -- capability-check: forged on purpose
   --  TRACE_RESET (82) and TRACE_SUMMARY (83) are retired: the kernel trace
   --  object (Trace_ABI) replaces them, held only by approved benchmarks.
   --  An unknown call answers No_Such_Call (TRACE_RESET answered 0).
   Check (syscall (83, 99) = ABI.No_Such_Call and then syscall (82) = ABI.No_Such_Call,  -- capability-check: forged on purpose
          "retired TRACE_RESET and TRACE_SUMMARY rejected");
   --  BOOT_TIMELINE (133) is retired: its Read copied the kernel's boot
   --  timeline to any holder of a process handle with Read, which every
   --  process has for itself. The timeline is now a publication only a
   --  declaring program has mapped (checked at the end), so a buffer handed
   --  to 133 with this process's own handle stays untouched.
   declare
      Timeline_Probe : array (1 .. 32) of Unsigned_64 := [others => 0];
      Read_Operation : constant := 0;   --  the former Boot_Timeline_Layout.Read
      Probe_Bytes : constant := 256;
      Ignore : Unsigned_64;
   begin
      Ignore := syscall (133, Read_Operation, Address_Number (Timeline_Probe'Address),  -- capability-check: forged on purpose
                         Probe_Bytes, 0, CuBit.Startup_State.Granted (ST.Self_Process_Text, ST.Process));
      Check ((for all W of Timeline_Probe => W = 0), "retired BOOT_TIMELINE rejected");
   end;
   --  PROCLIST (71) is retired: it listed every process for any holder of
   --  a process handle with Read, and every process holds one for itself.
   --  Only procmgr holds the process-list object now (Process_List_ABI);
   --  this plain process's own handle lists nothing.
   declare
      List_Probe : array (1 .. 64) of Unsigned_64 := [others => 0];
      Ignore : Unsigned_64;
   begin
      Ignore := syscall (71, Address_Number (List_Probe'Address), List_Probe'Size / 8,  -- capability-check: forged on purpose
                         CuBit.Startup_State.Granted (ST.Self_Process_Text, ST.Process));
      Check ((for all W of List_Probe => W = 0), "a plain process cannot list processes");
   end;
   --  Their replacements: the publications, and the typed self query.
   declare
      --  READ_STATISTICS (134) is retired: its replacement is the pages
      --  below, so a statistics buffer handed to it stays untouched.
      Retired_Statistics : array (1 .. 4) of Unsigned_64 := [others => 0];
      Ignore : Unsigned_64;
   begin
      Check (CuBit.System_Facts.Processor_Count >= 1 and then
             CuBit.System_Facts.Memory_Bytes > 0, "system facts published");
      Check (Registered_Driver (DRIVER_PROCMGR) /= CuBit.Messages.No_Process,
             "the service registry names procmgr");
      Ignore := syscall (134, Address_Number (Retired_Statistics'Address), 32);  -- capability-check: forged on purpose
      Check ((for all W of Retired_Statistics => W = 0), "retired READ_STATISTICS rejected");
      Check (CuBit.System_Facts.Owned_Bytes > 0 and then
             CuBit.System_Facts.Free_Memory_Bytes > 0 and then
             CuBit.System_Facts.Free_Memory_Bytes < CuBit.System_Facts.Memory_Bytes,
             "own statistics read");
      Check (not CuBit.Handles.Devices.Publish
               (CuBit.Handles.No_Notification, System_Publications.Wall_Clock_Offset, 1),
             "only the clock service publishes the wall clock");
      Check (not CuBit.Handles.Devices.Publish
               (CuBit.Handles.No_Notification, System_Publications.Boot_Display_Native, 1),
             "only devmgr publishes the boot display handoff");
   end;
   Check (IPC."/=" (IPC.Send_One_Way (No_Endpoint, NULL_MESSAGE, Deadline => 0), IPC.Taken),
          "authorityless capability submit rejected");
   --  The flags only the kernel sets are refused on what a process sends,
   --  never silently cleared (a valid handle, so only the flag refuses).
   --  The protocol's own flags reach the receiver unchanged.
   declare
      type IPC_Flags_Array is array (Positive range <>) of IPC_Flags;
      Kernel_Only : constant IPC_Flags_Array :=
        [(Capability_Transferred => True, others => False),
         (Capability_Refused => True, others => False),
         (Capability_Offered => True, others => False)];
      Forged : Message := NULL_MESSAGE;
      Refused : Boolean := True;
      Delivered : Boolean := True;
   begin
      for Claim of Kernel_Only loop
         Forged.tag.ipc := Claim;
         Refused := Refused and then IPC."/=" (IPC.Send_One_Way (Self, Forged, Deadline => 0), IPC.Taken);
      end loop;
      Check (Refused, "kernel-only message flags refused");
      for Value in Protocol_Flags loop
         declare
            Sent : Message := NULL_MESSAGE;
            Kept : aliased Message := NULL_MESSAGE;
         begin
            Sent.tag.label := Probe_Label;
            Sent.tag.protocol := Value;
            Delivered := Delivered
              and then Capability_Test_Helper.Start_Send (Self, Sent)
              and then From_Sender (CuBit.Handles.IPC.Receive_Request (Kept, 0))
              and then Capability_Test_Helper.Finish_Send
              and then Kept.tag.label = Probe_Label
              and then Kept.tag.protocol = Value
              and then Kept.tag.ipc = No_IPC_Flags;
         end;
      end loop;
      Check (Delivered, "protocol flags delivered unchanged");
   end;
   --  A synchronous call through it is refused too (the IPC fast path,
   --  docs/ipc-fastpath.md, checks authority once, in capSend).
   declare
      Call_Message : Message := NULL_MESSAGE;
   begin
      Check (capCall (No_Endpoint, Call_Message, CuBit.Messages.Wait_Forever).label = NULL_TAG.label,
             "authorityless capability call rejected");
   end;

   --  Hostile user pointers (docs/ipc-fastpath.md, "User memory"): every
   --  IPC system call copies through the kernel's checked copier, so a
   --  kernel address, a read-only user page and an unmapped user page are
   --  refused (not written, not read, and no kernel fault).
   declare
      Kernel_Address   : constant Unsigned_64 := 16#FFFF_8000_0010_0000#;
      Unmapped_Address : constant Unsigned_64 := 16#0000_7000_0000_0000#;
      --  The program's own code: mapped, user, read-only.
      Read_Only_Address : constant Unsigned_64 :=
        Unsigned_64 (System.Storage_Elements.To_Integer (Main'Address));
      Error : constant Unsigned_64 := ERROR_RESULT;
      Pointers : constant array (1 .. 3) of Unsigned_64 :=
        [Kernel_Address, Read_Only_Address, Unmapped_Address];
      function Name (P : Positive) return String is
        (case P is when 1 => "kernel", when 2 => "read-only", when others => "unmapped");
   begin
      for P in Pointers'Range loop
         --  A message is waiting (sent to this process itself), so a
         --  receive that wrote through the pointer would report its sender.
         --  Refused, the message stays queued for a valid buffer.
         declare
            Pending : Message := NULL_MESSAGE;
            Queued : Boolean;
         begin
            Pending.tag.label := Probe_Label;
            Queued := Capability_Test_Helper.Start_Send (Self, Pending);
            Check (Queued, "probe queued to itself (" & Name (P) & ")");
         end;
         --  Refused, not Nothing: an argument error is not "nothing came".
         Check (CuBit.Kernel_Calls.Call
                  (CuBit.Kernel_ABI.Reply_Recv, Endpoint_ABI.No_Reply, 0, 0,
                   CuBit.Handles.Startup.Own_Endpoint_Word, Pointers (P), 0, Endpoint_ABI.Now)
                  = Endpoint_ABI.Refused,
                "receive into a " & Name (P) & " address refused");
         declare
            Kept : aliased Message := NULL_MESSAGE;
         begin
            Check (From_Sender (CuBit.Handles.IPC.Receive_Request (Kept, 0))
                   and then Capability_Test_Helper.Finish_Send
                   and then Kept.tag.label = Probe_Label,
                   "the refused message was kept (" & Name (P) & ")");
         end;
         --  Through the real self endpoint, so only the pointer is wrong.
         Check (syscall (CuBit.Kernel_ABI.Call_Endpoint,
                         Self_Word, Pointers (P), 0, Wait_Forever) = Error,
                "call from a " & Name (P) & " address refused");
         Check (syscall (Retired_Wait, 2 ** 2, Notification_ABI.Forever, Pointers (P), 1, 0)
                  = ABI.No_Such_Call,
                "completions into a " & Name (P) & " address refused");
      end loop;
      declare
         Past_Last_Syscall : constant Unsigned_64 := 15;
      begin
         Check (syscall (Past_Last_Syscall, 1, Kernel_Address, 64) = ABI.No_Such_Call,
                "out-of-range syscall rejected");
      end;
   end;

   --  The retired minting calls are unknown: no authority from nothing,
   --  and nothing placed at a number of the caller's choosing.
   Check (syscall (Retired_Policy_Mint, PID, ABI.Kind'Enum_Rep (ABI.Endpoint), PID, 0,
                   ABI.Right_Read or ABI.Right_Write, 32) = ABI.No_Such_Call
          and then syscall (Retired_Mint_Incarnation, PID, ABI.Kind'Enum_Rep (ABI.Endpoint),
                            PID, 0, ABI.Right_Read or ABI.Right_Write, 32) = ABI.No_Such_Call
          and then syscall (Retired_Delegate_Endpoint, PID, 0, 32, 0, 0) = ABI.No_Such_Call
          and then syscall (Retired_Restore_Reply, 32) = ABI.No_Such_Call,
          "retired mint, delegate and restore calls rejected");
   --  A call with deadline Now that finds no receiver ends at once with
   --  the kernel's timeout, not at the next millisecond tick (S2 review 7):
   --  twenty of them to this process's own endpoint, where no thread
   --  receives, take well under one tick each.
   declare
      Now_Calls : constant := 20;
      Started : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      Probe : Message;
      Timed_Out : Boolean := True;
   begin
      for I in 1 .. Now_Calls loop
         Probe := NULL_MESSAGE;
         Probe.tag.label := Probe_Label;
         Timed_Out := Timed_Out
           and then capCall (Self, Probe, 0).label = REPLY_TIMEOUT;
      end loop;
      Check (Timed_Out and then CuBit.Monotonic.Microseconds - Started < 5_000,
             "a Now call with no receiver ends at once");
   end;
   --  Each removed synchronous call is answered as an unknown call
   --  (No_Such_Call, never a success word of its old ABI: not 1, not a
   --  tag, not an identity, not a handle word), nothing done, even with a
   --  live endpoint handle and a message address.
   declare
      Probe : aliased Message := NULL_MESSAGE;
      All_Unknown : Boolean := True;
   begin
      for N of Removed_Sync_Calls loop
         All_Unknown := All_Unknown
           and then syscall (N, Self_Word, Address_Number (Probe'Address), 0, 0, 0, 0)
                      = ABI.No_Such_Call;
      end loop;
      Check (All_Unknown and then Probe = NULL_MESSAGE
             and then not ABI.Is_Handle_Word (ABI.No_Such_Call)
             and then not ABI.Is_Refusal_Word (ABI.No_Such_Call),
             "the removed synchronous calls are unknown numbers");
   end;
   Check (Refused_As (32, ABI.Invalid_Handle),
          "mint denial leaves the old slot number empty");

   --  A capability is taken only from what a request brought, in the
   --  receive that took it (IPC revision 2, S2: the meeting placed it):
   --  with no request from procmgr received, nothing came, so nothing is
   --  taken (Not_Accepted).
   declare
      Taken : constant IPC.Carried := IPC.Carried_At (IPC.Take_Offered (Process_Manager, 1), 1);
      Self_Taken : constant IPC.Carried := IPC.Carried_At (IPC.Take_Offered (Own_Process, 1), 1);
   begin
      Check (Taken.Kind = IPC.Refused and then Taken.Why = ABI.Not_Accepted,
             "no offer taken without a call to answer");
      Check (Self_Taken.Kind = IPC.Refused, "no offer taken from itself");
   end;
   --  A capability is given only in a reply to a request that asked: with
   --  no request from procmgr in hand, Reply_With is refused.
   declare
      Given : constant IPC.Reply_Result :=
        IPC.Reply_With (Process_Manager, NULL_MESSAGE, [IPC.Copied (Copy (Self, Read_Only))]);
   begin
      Check (Given.Outcome = IPC.Refused, "no capability given without a request");
   end;

   --  An authorityless process cannot spawn, and its own process handle
   --  (Read and Write, no Execute) is no spawn authority either. A null ELF
   --  is never dereferenced: authority admission precedes ELF validation.
   declare
      Ambient : constant CuBit.Handles.Control.Spawn_Result :=
        CuBit.Handles.Control.Spawn
          (CuBit.Handles.No_Process, System.Null_Address, 0, "", Own_Process,
           (Kind => ST.Standard_Limit));
      By_Self : constant CuBit.Handles.Control.Spawn_Result :=
        CuBit.Handles.Control.Spawn
          (Self_Process, System.Null_Address, 0, "", Own_Process,
           (Kind => ST.Standard_Limit));
   begin
      Check (not Ambient.Spawned, "ambient spawn denied");
      Check (not By_Self.Spawned, "spawn through the self process denied");
      Check (syscall (Raw_Spawn) /= 0, "raw spawn without a handle denied");
   end;

   --  The table's semantics, with handles this process can create: each
   --  request it submits to itself carries a reply authority, which
   --  Save_Reply places in its table (kernel-chosen, generation-checked).
   declare
      package N renames CuBit.Handles.Notifications;
      use type N.ABI.Outcome;
      type Saved_Index is range 1 .. Handle_Limit;
      Note : N.Waitable := N.No_Waitable;
      Saved : array (Saved_Index) of N.Waker := [others => N.No_Waker];
      Count : Natural := 0;
      Last_Outcome : N.ABI.Outcome := N.ABI.Outcome'First;
      Refused_At_Limit : Boolean := False;
      Note_Created : Boolean := False;

      OK : Boolean;
      Old : N.Waker;
      Fresh : N.Waker;
      Outcome : N.ABI.Outcome;
      Look : Message;
      Looked : Unsigned_64;
   begin
      --  S2 review: a receive's reserved slots are the thread's only while
      --  its receives declare them. Declare 2 (a quarter of the limit, the
      --  reservation budget), then look with no list: the 2 go back, so the
      --  limit below counts every slot.
      CuBit.Handles.IPC.Accept_Handles (2);
      Looked := CuBit.Handles.IPC.Receive_Request (Look, 0, Requests_Only => True);
      Check (not Endpoint_ABI.Received (Looked), "a look that takes 2 finds nothing waiting");
      CuBit.Handles.IPC.Accept_Handles (0);
      Looked := CuBit.Handles.IPC.Receive_Request (Look, 0, Requests_Only => True);
      Check (not Endpoint_ABI.Received (Looked), "a look that takes none finds nothing waiting");
      --  The handle limit: placements stop at the declared limit with
      --  Limit_Reached, never by overwriting.
      Note_Created := N.Create (Self_Process, Note) = N.ABI.Ok;
      if Note_Created then
         for Attempt in Saved_Index loop
            Outcome := N.Mint_Waker (Note, 1, Grant => False, Result => Saved (Attempt));
            if Outcome = N.ABI.Ok then
               Count := Count + 1;
            else
               Last_Outcome := Outcome;
               Refused_At_Limit := Outcome = N.ABI.Limit_Reached;
               exit;
            end if;
         end loop;
      end if;
      Check (Note_Created and then
             Count + 1 = Handle_Limit - Self_Entries - Envelope_Entries - Logstore_Entries
             and then Refused_At_Limit,
             "handle limit reached (Limit_Reached)" &
             (if Refused_At_Limit then "" else " got " & N.ABI.Outcome'Image (Last_Outcome)));
      Check (IPC.Describe (Self).Current, "the self entries survive the limit");

      if Count >= 1 then
         --  A closed handle is refused; closing frees one place.
         Old := Saved (1);
         Check (N.Close (Old), "close a saved reply");
         Check (not N.Close (Old), "a closed handle is refused (Stale)");
         Check (N.Wake (Old) = N.ABI.Refused, "a closed reply cannot answer");
         OK := N.Mint_Waker (Note, 1, Grant => False, Result => Fresh) = N.ABI.Ok;
         Check (OK, "closing frees a place under the limit");
         --  A stale handle never reaches what was placed after it, even in
         --  the slot it named.
         if OK then
            Check (not N.Close (Old),
                   "a stale handle is refused after its slot is reused");
            Check (N.Close (Fresh),
                   "the new entry was untouched by the stale handle");
         end if;
         for Index in Saved_Index range 2 .. Saved_Index (Count) loop
            Check (N.Close (Saved (Index)), "close the remaining saved replies");
         end loop;
      end if;
      if Note_Created then
         OK := N.Close (Note);
      end if;

      --  The handle-table limit checks are done: attach the route's channel
      --  while Self_Process is still open so CAP_MEMORY allocation succeeds
      --  within Handle_Limit (8); what it queued until here goes out.
      if Logstore.Present then
         CuBit.Console_Route.Attach (CuBit.Handles.Services.Logstore.Granted (Logstore.Value));
      end if;

      --  Closing its own self entry: later use is refused, and the raw word
      --  is stale too.
      Check (IPC.Close (Self_Process).Closed, "close the self process entry");
      declare
         D : constant IPC.Description := IPC.Describe (Self_Process);
      begin
         Check (not D.Current and then D.Why = ABI.Stale_Handle,
                "a closed process handle is refused (Stale)");
      end;
   end;

   --  This program's manifest declares no boot-timeline publication: the
   --  startup table holds none, and (last, below) the page is not mapped.
   Check (CuBit.Startup_State.Granted ("boot-timeline", ST.Publication) = ST.No_Handle,
          "no boot-timeline publication without declaring it");

   if Passed then
      debugPrint ("capability-test: all tests passed" & LF);
   else
      debugPrint ("capability-test: test failure" & LF);
   end if;

   --  Last: reading the undeclared publication faults (run.sh checks the
   --  fault and the retirement that follow this line).
   debugPrint ("capability-test: read of the undeclared boot timeline armed" & LF);
   --  The read below ends the process: hand logstore every line first.
   CuBit.Console_Route.Flush;
   declare
      Timeline_Word : constant Unsigned_64
      with Import, Volatile,
           Address => System.Storage_Elements.To_Address (System_Publications.Boot_Timeline_Address);
   begin
      Result := Timeline_Word;
   end;

   loop
      Result := CuBit.Waits.Sleep_For (1_000);
   end loop;
end Main;
