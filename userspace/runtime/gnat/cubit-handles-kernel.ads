------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The capability system calls, word for word (CAP-002). Private: only the
--  CuBit.Handles hierarchy sees handle words or these call numbers.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Endpoint_ABI;
with Notification_ABI;

private package CuBit.Handles.Kernel is

   --  Call numbers of every system call that takes or returns a handle
   --  (kernel Syscall.SyscallNumber, contiguous 1 .. 14). Nothing outside
   --  this hierarchy names them: a program reaches them only through typed handles.
   Call_Endpoint               : constant Unsigned_64 := Endpoint_ABI.Call_Number;
   Send_Endpoint               : constant Unsigned_64 := Endpoint_ABI.Send_Number;
   Reply_Recv                  : constant Unsigned_64 := Endpoint_ABI.Reply_Recv_Number;
   Wait_One                    : constant Unsigned_64 := Notification_ABI.Wait_System_Call;
   Wake                        : constant Unsigned_64 := Notification_ABI.Wake_System_Call;
   Close_Handle                : constant Unsigned_64 := 6;
   Set_Latency_Contract        : constant Unsigned_64 := 14;

   --  One system call with up to seven arguments (the seventh in R12, as
   --  the kernel's entry takes it).
   function Call
     (Number : Unsigned_64;
      A0, A1, A2, A3, A4, A5, A6 : Unsigned_64 := 0) return Unsigned_64;

   --  Register-only Forever Call fastpath (OPT.2: zero kernel user-memory
   --  access, pure GP moves so caller XMM registers are untouched).
   function Call_Registers
     (Handle   : Unsigned_64;
      Msg_Addr : System.Address) return Unsigned_64;

   --  Register-only Forever ReplyRecv fastpath (OPT.2: pure GP moves so
   --  caller XMM registers are untouched).
   function Reply_Recv_Registers
     (Mode, Recv_EP     : Unsigned_64;
      Answer_At, Msg_At : System.Address) return Unsigned_64;

   --  Handle words (the parent's private part, for the glue).
   function Word (Item : Endpoint) return Unsigned_64 is (Item.Word);
   function Word (Item : Reply) return Unsigned_64 is (Item.Word);
   function Word (Item : Process) return Unsigned_64 is (Item.Word);
   function Word (Item : Device_Memory) return Unsigned_64 is (Item.Word);
   function Word (Item : IO_Ports) return Unsigned_64 is (Item.Word);
   function Word (Item : Interrupt) return Unsigned_64 is (Item.Word);
   function Word (Item : Notification) return Unsigned_64 is (Item.Word);
   function Word (Item : Scheduling) return Unsigned_64 is (Item.Word);
   function Word (Item : Firmware_Snapshot) return Unsigned_64 is (Item.Word);
   function Word (Item : Platform_Power) return Unsigned_64 is (Item.Word);
   function Word (Item : Trace) return Unsigned_64 is (Item.Word);
   function Word (Item : Process_Listing) return Unsigned_64 is (Item.Word);
   function Word (Item : Test_Console) return Unsigned_64 is (Item.Word);
   function Word (Item : VM_Create) return Unsigned_64 is (Item.Word);
   function Word (Item : Domain) return Unsigned_64 is (Item.Word);
   function Word (Item : Kernel_Upgrade) return Unsigned_64 is (Item.Word);
   function Word (Item : Foreign_Handle) return Unsigned_64 is (Item.Word);

   --  Handles from words the kernel gave this process (never from a
   --  number a program chose).
   function To_Endpoint (W : Unsigned_64) return Endpoint is ((Word => W));
   function To_Reply (W : Unsigned_64) return Reply is ((Word => W));
   function To_Process (W : Unsigned_64) return Process is ((Word => W));
   function To_Device_Memory (W : Unsigned_64) return Device_Memory is ((Word => W));
   function To_IO_Ports (W : Unsigned_64) return IO_Ports is ((Word => W));
   function To_Interrupt (W : Unsigned_64) return Interrupt is ((Word => W));
   function To_Notification (W : Unsigned_64) return Notification is ((Word => W));
   function To_Scheduling (W : Unsigned_64) return Scheduling is ((Word => W));
   function To_Firmware_Snapshot (W : Unsigned_64) return Firmware_Snapshot is ((Word => W));
   function To_Platform_Power (W : Unsigned_64) return Platform_Power is ((Word => W));
   function To_Trace (W : Unsigned_64) return Trace is ((Word => W));
   function To_Process_Listing (W : Unsigned_64) return Process_Listing is ((Word => W));
   function To_Test_Console (W : Unsigned_64) return Test_Console is ((Word => W));
   function To_VM_Create (W : Unsigned_64) return VM_Create is ((Word => W));
   function To_Domain (W : Unsigned_64) return Domain is ((Word => W));
   function To_Kernel_Upgrade (W : Unsigned_64) return Kernel_Upgrade is ((Word => W));
   function To_Foreign (W : Unsigned_64) return Foreign_Handle is ((Word => W));

   function Derivation_Words (Item : Derivation) return ABI.Derivation is
     (Item.Words);

   --  The refusal a result word reports (Invalid_Argument for a word that
   --  is neither a handle nor a known code).
   function Refusal_Of (W : Unsigned_64) return Refusal is
     (if ABI.Is_Refusal_Word (W) then ABI.To_Refusal (W) else ABI.Invalid_Argument);

end CuBit.Handles.Kernel;
