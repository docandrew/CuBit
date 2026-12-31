------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The capability-handle system-call ABI (CAP-002,
--  docs/capability-handles.md), shared by the kernel and the runtime.
--
--  @description
--  A handle names one entry of the calling process's capability table. On
--  the wire it is one word: the slot's generation in the high 32 bits, the
--  slot in the low 32 bits. The kernel chooses every slot; generation 0 is
--  never issued, so a word whose high half is zero never names an entry.
--  That is what lets one result word carry either a handle or a refusal:
--
--     Handle_Result word = a handle word        (generation field /= 0)
--                        | a Refusal code 1..N  (generation field  = 0)
--
--  Only the runtime's syscall glue (CuBit.Handles and its children) reads
--  or writes these words; programs hold typed, private handles.
--
--  Records passed by address (Derivation, Spawn_Request, Spawn_Result,
--  Vector_Allocation, Inspection) are arrays of little-endian words in the
--  order given; the kernel copies them in or out once.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Capability_ABI with Pure, SPARK_Mode is

   ---------------------------------------------------------------------------
   --  Handle words
   ---------------------------------------------------------------------------
   Slot_Field_Bits : constant := 32;
   No_Handle       : constant Unsigned_64 := 0;

   function Generation_Field (Word : Unsigned_64) return Unsigned_32 is
     (Unsigned_32 (Shift_Right (Word, Slot_Field_Bits)));

   --  What the kernel answers a system call number it does not have (one
   --  never assigned, or a removed one: tests/removed-abi/removed-calls.txt).
   --  It is the error word of every call family: CALL's and SEND's error,
   --  REPLY_RECV's and WAIT's Nothing, not 1 (a delivered reply), no reply
   --  tag (its reserved bits are set), and no handle word (Is_Handle_Word:
   --  its slot field names no slot). Nothing is done.
   No_Such_Call : constant Unsigned_64 := Unsigned_64'Last;

   --  The word could name a table entry (it is not a refusal, zero or
   --  No_Such_Call).
   function Is_Handle_Word (Word : Unsigned_64) return Boolean is
     (Generation_Field (Word) /= 0 and then Word /= No_Such_Call);

   ---------------------------------------------------------------------------
   --  Refusals: why the kernel did not do what a handle call asked. Codes
   --  are fixed; a new reason takes a new code.
   ---------------------------------------------------------------------------
   type Refusal is
     (Invalid_Handle,       --  never issued by this table
      Stale_Handle,         --  closed, or its slot reused since
      Revoked_Handle,       --  revoked from outside
      Wrong_Kind,           --  names a capability of another kind
      Insufficient_Rights,  --  lacks a right the call needs
      Would_Amplify,        --  a derivation asked for more than its source
      Not_Transferable,     --  this kind is never copied to another table
      Limit_Reached,        --  the target's handle limit is reached
      Table_Full,           --  the target's table is at its capacity
      Out_Of_Memory,        --  no page for the target's table
      Sealed,               --  the CSPACE's process has started running
      Target_Gone,          --  the named process has exited or was replaced
      Not_Accepted,         --  the request did not accept a capability
      Invalid_Argument,     --  a malformed argument or record
      Not_Permitted,        --  the capability does not cover the request
      Named_Twice,          --  a message moves a handle it also names again
      Bound_To_Holder,      --  its use is bound to this process (a mapped
                            --  device range, a routed interrupt line): it
                            --  cannot move while bound
      Write_With_Execute,   --  a memory copy asked for write and execute
                            --  together: only a code object's root has
                            --  both, and it never leaves its holder (W^X;
                            --  IPC revision 2, S3a)
      Adoption_Not_Accepted,  --  a message adopts more pages than the
                              --  receive declared (Take_Adopted_Pages; S3a)
      Domain_Frozen,          --  caller or target Trust Domain is Frozen (CTX-001)
      Cross_Domain_Refused);  --  kernel Trust Domain membrane refused transfer (CTX-001)
   for Refusal use
     (Invalid_Handle      => 1,
      Stale_Handle        => 2,
      Revoked_Handle      => 3,
      Wrong_Kind          => 4,
      Insufficient_Rights => 5,
      Would_Amplify       => 6,
      Not_Transferable    => 7,
      Limit_Reached       => 8,
      Table_Full          => 9,
      Out_Of_Memory       => 10,
      Sealed              => 11,
      Target_Gone         => 12,
      Not_Accepted        => 13,
      Invalid_Argument    => 14,
      Not_Permitted       => 15,
      Named_Twice         => 16,
      --  17 was In_Flight's (a handle in a queued message): messages meet
      --  now (IPC revision 2, S2), so none travels. Never reused.
      Bound_To_Holder       => 18,
      Write_With_Execute    => 19,
      Adoption_Not_Accepted => 20,
      --  21 and 22 were Busy and Receive_Rights_Not_Accepted (removed in E0:
      --  endpoint receive rights do not move). Never reused.
      Domain_Frozen         => 23,
      Cross_Domain_Refused  => 24);

   function Refusal_Word (Why : Refusal) return Unsigned_64 is
     (Unsigned_64 (Refusal'Enum_Rep (Why)));

   --  Some refusal's code (the codes have a gap: 17 is retired).
   function Is_Refusal_Word (Word : Unsigned_64) return Boolean is
     (for some Why in Refusal => Refusal_Word (Why) = Word);

   function To_Refusal (Word : Unsigned_64) return Refusal
   with Pre  => Is_Refusal_Word (Word),
        Post => Refusal_Word (To_Refusal'Result) = Word;

   ---------------------------------------------------------------------------
   --  Capability kinds as INSPECT_CAPABILITY reports them (the kernel's
   --  Capabilities.CapabilityType positions).
   ---------------------------------------------------------------------------
   type Kind is
     (No_Capability, Endpoint, Notification, Memory, IO_Ports, Interrupt,
      Process, Device_Memory, Reply, Resource, Scheduling,
      Hardware_Group, Hardware_Register, Firmware_Snapshot, Platform_Power, Trace,
      Process_List, Test_Console, Debug_Observe, Debug_Pause, Debug_Modify,
      Debug_Instrument, VM_Create, VM, VCPU, Notification_Object, Endpoint_Recv,
      Domain, Kernel_Upgrade);
   for Kind use
     (No_Capability     => 0,
      Endpoint          => 1,
      Notification      => 2,
      Memory            => 3,
      IO_Ports          => 4,
      Interrupt         => 5,
      Process           => 6,
      Device_Memory     => 7,
      Reply             => 8,
      Resource          => 9,
      Scheduling        => 10,
      Hardware_Group    => 11,
      Hardware_Register => 12,
      Firmware_Snapshot => 13,
      Platform_Power    => 14,
      Trace             => 15,
      Process_List      => 16,
      Test_Console      => 17,
      Debug_Observe     => 18,
      Debug_Pause       => 19,
      Debug_Modify      => 20,
      Debug_Instrument  => 21,
      VM_Create         => 22,
      VM                => 23,
      VCPU              => 24,
      Notification_Object => 25,
      Endpoint_Recv     => 26,
      Domain            => 27,
      Kernel_Upgrade    => 28);

   ---------------------------------------------------------------------------
   --  Rights, as a mask of these bits.
   ---------------------------------------------------------------------------
   Right_Read    : constant Unsigned_64 := 2 ** 0;
   Right_Write   : constant Unsigned_64 := 2 ** 1;
   Right_Execute : constant Unsigned_64 := 2 ** 2;
   Right_Grant   : constant Unsigned_64 := 2 ** 3;
   Right_Revoke  : constant Unsigned_64 := 2 ** 4;
   All_Rights    : constant Unsigned_64 :=
     Right_Read or Right_Write or Right_Execute or Right_Grant or Right_Revoke;

   ---------------------------------------------------------------------------
   --  Device-memory tags, as INSPECT_CAPABILITY reports them. The kernel
   --  fixes a device-memory capability's tag when it makes the root; no
   --  derivation sets or changes it, so the tag is the authenticated record
   --  of what the memory is and how the kernel maps it. Untagged: device
   --  memory (device-mappable pages, mapped uncached). The firmware-memory
   --  tags (the ACPI hardware grant, kernel Physical_Ranges "Firmware
   --  memory"): Firmware_NVS_Tag, a run of whole ACPI NVS pages, mapped
   --  write-back; Firmware_Control_Tag, the FACS page alone (the Global
   --  Lock), mapped write-back whatever its firmware class;
   --  Firmware_PCI_Config_Tag, PCI segment 0 bus 0's ECAM slice from the
   --  MCFG (256 functions of 4 KiB), mapped uncached and only read-only (the
   --  kernel root carries no write right). None maps another's pages.
   ---------------------------------------------------------------------------
   Firmware_NVS_Tag        : constant Unsigned_64 := 16#4657_4D45_4D00_0001#;  --  "FWMEM", 1
   Firmware_Control_Tag    : constant Unsigned_64 := 16#4657_4D45_4D00_0002#;  --  "FWMEM", 2
   Firmware_PCI_Config_Tag : constant Unsigned_64 := 16#4657_4D45_4D00_0004#;  --  "FWMEM", 4

   ---------------------------------------------------------------------------
   --  Message tag flags: one byte of the tag, two typed components.
   --  Protocol_Flags (the low four bits) belong to the protocol between the
   --  two processes; the kernel delivers them unchanged. A protocol that
   --  needs more than four bits carries them in the payload words.
   --  IPC_Flags (the high four bits) belong to the IPC layer, and a program
   --  sets one only by naming it:
   --  * Accepts_Capability: set by a requester; the reply may carry one
   --    capability (REPLY_WITH_CAPABILITY).
   --  * Capability_Transferred / Capability_Refused: set by the kernel on a
   --    reply; its authorityTag is the new handle word in the requester's
   --    table, or the Refusal code.
   --  * Capability_Offered: set by the kernel on a delivered request whose
   --    caller offered a capability (CALL_OFFERING_CAPABILITY); the server
   --    may take it with ACCEPT_OFFERED_CAPABILITY while it answers.
   --  The kernel refuses anything a process sends that claims one of its
   --  own three (Claims_Kernel_Flags); it never corrects them silently.
   ---------------------------------------------------------------------------
   type Protocol_Flags is mod 2 ** 4 with Size => 4;

   type IPC_Flags is record
      Accepts_Capability     : Boolean := False;
      Capability_Transferred : Boolean := False;
      Capability_Refused     : Boolean := False;
      Capability_Offered     : Boolean := False;
   end record with Size => 4;
   for IPC_Flags use record
      Accepts_Capability     at 0 range 0 .. 0;
      Capability_Transferred at 0 range 1 .. 1;
      Capability_Refused     at 0 range 2 .. 2;
      Capability_Offered     at 0 range 3 .. 3;
   end record;

   No_IPC_Flags : constant IPC_Flags := (others => False);
   Accepting    : constant IPC_Flags := (Accepts_Capability => True, others => False);

   --  The flag byte as it is on the wire, for decoders that check the whole
   --  byte (an exact-match validator rejects unexpected IPC bits too).
   IPC_Shift : constant := 4;
   function Flag_Byte (Protocol : Protocol_Flags; IPC : IPC_Flags) return Unsigned_8 is
     (Unsigned_8 (Protocol)
      + (if IPC.Accepts_Capability     then 2 ** (IPC_Shift + 0) else 0)
      + (if IPC.Capability_Transferred then 2 ** (IPC_Shift + 1) else 0)
      + (if IPC.Capability_Refused     then 2 ** (IPC_Shift + 2) else 0)
      + (if IPC.Capability_Offered     then 2 ** (IPC_Shift + 3) else 0));

   --  Whether a message a process sends claims one of the kernel's flags.
   function Claims_Kernel_Flags (Flags : IPC_Flags) return Boolean is
     (Flags.Capability_Transferred or else Flags.Capability_Refused
      or else Flags.Capability_Offered);

   ---------------------------------------------------------------------------
   --  Derivation: what INSTALL_CAPABILITY and REPLY_WITH_CAPABILITY copy.
   --  The copy has Rights (a subset of the source's, which must include
   --  Grant). Set_Tag stamps Tag (nonzero) on a copy of an untagged
   --  endpoint or notification: a badge, never a process identity. Narrow selects [Base, Base + Length) inside a range
   --  capability's range, or (Base = budget, Length = period) covered by a
   --  scheduling capability; without it the copy names the source's whole
   --  object and Base and Length must be zero.
   ---------------------------------------------------------------------------
   Set_Tag : constant Unsigned_64 := 2 ** 0;
   Narrow  : constant Unsigned_64 := 2 ** 1;
   Derivation_Flags : constant Unsigned_64 := Set_Tag or Narrow;

   type Derivation_Field is (Source, Rights, Flags, Tag, Base, Length);
   type Derivation is array (Derivation_Field) of Unsigned_64;
   Derivation_Bytes : constant := 6 * 8;

   ---------------------------------------------------------------------------
   --  Handles in messages (IPC-013 H1): a Transfer_List, passed by address
   --  to CALL, SEND and REPLY_RECV (Endpoint_ABI: a call's or a reply's
   --  handles, and what a receive takes). Words, in order:
   --
   --  * the header (Transfer_Header_Field): Sent_Count, the handles this
   --    message carries (at most Max_Message_Handles); Take_Capacity, the
   --    most handles the caller takes back (a call's reply, or a take);
   --    Take_Adopted_Pages, the most adopted memory-object pages it takes
   --    with them (IPC revision 2, S3a): must be 0 until S3a lands
   --    (Takes_Unsupported; a list with it set is refused Invalid_Argument);
   --    Received_Count (written by the kernel), how many arrived;
   --    Refused_Entry (written by the kernel), the 1-based entry a refusal is
   --    about, or 0 when it is about none; Refusal_Code (written by the
   --    kernel), why the list was refused (a Refusal_Word), or 0; Outcome
   --    (written by the kernel, a Call_Outcome), whether a call was
   --    answered;
   --  * Max_Message_Handles entries, each a Derivation whose Flags may also
   --    hold Copy_Handle. Without it the entry MOVES Source: the handle
   --    leaves the sender's table when the message is accepted, unchanged,
   --    and Rights, Flags, Tag, Base and Length are zero. With it the entry
   --    copies Source as INSTALL_CAPABILITY's Derivation does: Source needs
   --    Grant, and the copy has at most its rights, range and share, and a
   --    badge only on an untagged endpoint or notification;
   --  * Max_Message_Handles received handle words (written by the kernel).
   --
   --  All or nothing: a message is accepted with every handle it names or
   --  with none (Refused_Entry says which entry and Refusal_Code why). A
   --  message may not move a handle it names in another entry (Named_Twice).
   --  Reply, CSPACE and device-vector capabilities never travel, and a
   --  capability whose use is bound to its holder (device memory it has
   --  mapped, an interrupt line routed to it) never moves (Bound_To_Holder).
   --
   --  Messages meet (IPC revision 2, S2; Endpoint_ABI): a call's handles
   --  stay usable in the sender's table until its meeting, where they move
   --  to the receiver all or none, within what the receiver's receive takes
   --  (its Take_Capacity); if the call never meets its receiver (refused,
   --  its deadline while it waited, the server gone) they are the sender's
   --  under the same words. A delivered call's Refusal_Code is Not_Accepted
   --  when it never met its receiver, 0 when it did (or carried none). A
   --  call is Answered when a reply arrived (the server's, whatever its
   --  label, or the kernel's: its deadline, the server gone), Not_Answered
   --  when it was refused before delivery; its Received words are then none
   --  (the entries' own words are unchanged). Replies and receives write
   --  Not_Answered.
   ---------------------------------------------------------------------------
   Max_Message_Handles : constant := 64;
   Copy_Handle    : constant Unsigned_64 := 2 ** 2;
   Transfer_Flags : constant Unsigned_64 := Derivation_Flags or Copy_Handle;

   type Call_Outcome is (Not_Answered, Answered);
   for Call_Outcome use (Not_Answered => 0, Answered => 1);

   type Transfer_Header_Field is
     (Sent_Count, Take_Capacity, Take_Adopted_Pages,
      Received_Count, Refused_Entry, Refusal_Code, Outcome);
   type Transfer_Header is array (Transfer_Header_Field) of Unsigned_64;

   --  The header asks for something no kernel step takes yet: adopted
   --  pages (S3a).
   function Takes_Unsupported (Header : Transfer_Header) return Boolean is
     (Header (Take_Adopted_Pages) /= 0);
   Word_Bytes              : constant := 8;
   Transfer_Header_Bytes   : constant :=
     (Transfer_Header_Field'Pos (Transfer_Header_Field'Last) + 1) * Word_Bytes;
   --  Where the kernel writes Received_Count, Refused_Entry, Refusal_Code
   --  and Outcome: the header from Received_Count on.
   Transfer_Results_Offset : constant :=
     Transfer_Header_Field'Pos (Received_Count) * Word_Bytes;
   Transfer_Results_Bytes  : constant :=
     Transfer_Header_Bytes - Transfer_Results_Offset;
   Transfer_Entries_Offset : constant := Transfer_Header_Bytes;
   Transfer_Words_Offset   : constant :=
     Transfer_Entries_Offset + Max_Message_Handles * Derivation_Bytes;
   Transfer_List_Bytes     : constant :=
     Transfer_Words_Offset + Max_Message_Handles * Word_Bytes;

   ---------------------------------------------------------------------------
   --  SPAWN (60): arg0 = spawn authority (CAP_PROCESS with Execute),
   --  arg1 = address of a Spawn_Request, arg2 = address of a Spawn_Result.
   --  Returns 0, or a Refusal code. A handle limit is Bounded (Count in
   --  1 .. Maximum_Handle_Count) or Kernel_Limit (Count zero: only the kernel's
   --  table maximum and the memory quota bound it).
   ---------------------------------------------------------------------------
   Maximum_Handle_Count : constant := 32_768;
   type Limit_Kind is (Bounded, Kernel_Limit);
   for Limit_Kind use (Bounded => 1, Kernel_Limit => 2);

   type Spawn_Request_Field is
     (Image, Image_Bytes, Name, Parent, Limit, Limit_Count);
   type Spawn_Request is array (Spawn_Request_Field) of Unsigned_64;
   Spawn_Request_Bytes : constant := 6 * 8;

   --  Child: the new process's identity. Process, Endpoint: the spawner's
   --  new handles for it (control and an untagged endpoint). Child_Self,
   --  Child_Self_Process, Child_Self_Recv: the child's own handles, for its
   --  startup table.
   type Spawn_Result_Field is
     (Child, Process, Endpoint, Child_Self, Child_Self_Process, Child_Self_Recv);
   type Spawn_Result is array (Spawn_Result_Field) of Unsigned_64;
   Spawn_Result_Bytes : constant := 6 * 8;

   ---------------------------------------------------------------------------
   --  ALLOCATE_DEVICE_VECTORS (130) result: the Device_Vector_ABI
   --  allocation word, and the owner's interrupt handle in its own table.
   ---------------------------------------------------------------------------
   type Vector_Allocation_Field is (Allocation, Owner_Handle);
   type Vector_Allocation is array (Vector_Allocation_Field) of Unsigned_64;
   Vector_Allocation_Bytes : constant := 2 * 8;

   ---------------------------------------------------------------------------
   --  Capability admin Calls on own CAP_PROCESS (IPC revision 2, E8;
   --  replaces retired INSPECT_CAPABILITY 84 and DERIVE_CAPABILITY 143):
   --    Inspect_Label: words(0) = handle word, words(1) = address of
   --      Inspection. Reply words(0) = 0 or a Refusal_Word.
   --    Derive_Label:  words(0) = address of Derivation. Reply words(0) =
   --      placed handle word or a Refusal_Word.
   ---------------------------------------------------------------------------
   Inspect_Label : constant Unsigned_32 := 16#1310#;
   Derive_Label  : constant Unsigned_32 := 16#1311#;

   ---------------------------------------------------------------------------
   --  Hardware & process lifecycle Calls (IPC revision 2, S4b.1):
   --    CAP_IOPORT: Port_In_{8,16,32}_Label (words(0)=port -> words(0)=val),
   --                Port_Out_{8,16,32}_Label (words(0)=port, words(1)=val -> words(0)=0|-1)
   --    CAP_DEVICE_MEM: Map_Framebuffer_Label (0 words -> words(0)=addr|-1)
   --    CAP_PROCESS: Kill_Process_Label (words(0)=target_id -> words(0)=0|-1)
   --                 Resume_Process_Label (words(0)=target_id, words(1)=max_frames,
   --                   words(2)=cpu_quota, words(3)=publications | Resume_Envelope_Bit)
   ---------------------------------------------------------------------------
   Port_In_8_Label       : constant Unsigned_32 := 16#1401#;
   Port_Out_8_Label      : constant Unsigned_32 := 16#1402#;
   Port_In_16_Label      : constant Unsigned_32 := 16#1403#;
   Port_Out_16_Label     : constant Unsigned_32 := 16#1404#;
   Port_In_32_Label      : constant Unsigned_32 := 16#1405#;
   Port_Out_32_Label     : constant Unsigned_32 := 16#1406#;
   Map_Framebuffer_Label : constant Unsigned_32 := 16#1407#;
   Kill_Process_Label    : constant Unsigned_32 := 16#1408#;
   Resume_Process_Label     : constant Unsigned_32 := 16#1409#;
   Resume_Envelope_Bit      : constant Unsigned_64 := 16#8000_0000_0000_0000#;
   Resume_Owned_Execute_Bit : constant Unsigned_64 := 16#4000_0000_0000_0000#;
   --  Probe-kernel-only diagnostic hook (S4b.3; unknown on normal kernels):
   --    CAP_PROCESS: words(0)=text_addr, words(1)=text_len (<= 256).
   Probe_Request_Label   : constant Unsigned_32 := 16#140A#;
   --  Process creation & hardware memory Calls (S4b.4):
   --    CAP_PROCESS: Spawn_Process_Label (words(0)=Spawn_Request, words(1)=Spawn_Result)
   --    CAP_DEVICE_MEM: Map_Device_Label (words(0)=phys, words(1)=virt,
   --      words(2)=pages | (flags << 32), words(3)=refusal_addr)
   --    CAP_PROCESS: Allocate_DMA_Label (words(0)=DMA_Request -> words(0)=phys|-1)
   --    CAP_PROCESS: Map_Into_Label (words(0)=Map_Into_Request -> words(0)=0|-1)
   Spawn_Process_Label        : constant Unsigned_32 := 16#140B#;
   Map_Device_Label           : constant Unsigned_32 := 16#140C#;
   Allocate_DMA_Label         : constant Unsigned_32 := 16#140D#;
   Map_Into_Label             : constant Unsigned_32 := 16#140E#;
   Release_Quiesced_DMA_Label : constant Unsigned_32 := 16#140F#;

   --  Map_Device_Label flags (high 32 bits of words(2)):
   Map_Device_Read_Only       : constant Unsigned_64 := 16#01#;
   Map_Device_Write_Combining : constant Unsigned_64 := 16#02#;
   Map_Device_Large_Pages     : constant Unsigned_64 := 16#04#;
   Map_Device_Flags_Mask      : constant Unsigned_64 := 16#07#;

   --  Map_Into_Label Map_Kind values:
   Map_Into_Boot_Module       : constant Unsigned_64 := 1;
   Map_Into_Device            : constant Unsigned_64 := 2;
   Map_Into_Device_WC         : constant Unsigned_64 := 3;
   Map_Into_Device_WC_Large   : constant Unsigned_64 := 4;

   type DMA_Request_Field is
     (DMA_Target, DMA_Order, DMA_Virtual, DMA_Mode, DMA_Ceiling, DMA_Config_Ports);
   type DMA_Request is array (DMA_Request_Field) of Unsigned_64;
   DMA_Request_Bytes : constant := 6 * 8;

   type Map_Into_Field is
     (Map_Target, Map_Source, Map_Virtual, Map_Pages, Map_Kind, Map_Device_Mem);
   type Map_Into_Request is array (Map_Into_Field) of Unsigned_64;
   Map_Into_Request_Bytes : constant := 6 * 8;

   type Inspection_Field is
     (Capability_Kind, Rights_Mask, Authority_Tag, Object, Parameter,
      Generation);
   type Inspection is array (Inspection_Field) of Unsigned_64;
   Inspection_Bytes : constant := 6 * 8;

end Capability_ABI;
