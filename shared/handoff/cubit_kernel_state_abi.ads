------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Versioned, pointer-free kernel state handoff wire contract
--  (CuBit_Kernel_State_ABI, docs/hot-swap-kernel.md).
--
--  @description
--  Pure SPARK wire types, little-endian bounded stream codecs, TLV directory
--  admission, RLE physical-frame / capability-slot records, and stackless
--  thread continuation classification shared across hot-swap kernel cutover,
--  future S4 hibernate, and Linux-hosted test/fuzz suites.
--
--  Zero kernel virtual pointers ever cross this boundary: bulk physical
--  memory (user P4s, Process_Pool RAM, DMA buffers, VT-d tables, publication
--  frames, acpi.Boot_Snapshot) stays in place and is referenced by PFN.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit_Kernel_State_ABI with SPARK_Mode, Pure is

   ---------------------------------------------------------------------------
   --  Magic, ABI versioning & global bounds
   ---------------------------------------------------------------------------

   --  "CUBITH01" (must match CuBit_Boot_Info.Hot_Swap_Magic and boot.asm)
   Capsule_Magic : constant Unsigned_64 := 16#4355_4249_5448_3031#;

   ABI_Major : constant Unsigned_16 := 1;
   ABI_Minor : constant Unsigned_16 := 0;

   Header_Bytes        : constant := 256;
   Section_Entry_Bytes : constant := 32;
   Digest_Bytes_Length : constant := 48; --  SHA-384 (48 B) or SHA-256 (32 B + 16 zero pad)

   Max_Sections      : constant := 64;
   Max_Capsule_Bytes : constant := 64 * 1024 * 1024; --  64 MiB hard ceiling
   Max_PFN           : constant Unsigned_64 := (2 ** 35) - 1; --  128 TiB / 4 KiB

   subtype Byte_Index is Natural range 0 .. Max_Capsule_Bytes - 1;
   subtype Byte_Count is Natural range 0 .. Max_Capsule_Bytes;
   type Byte_Buffer is array (Byte_Index range <>) of Unsigned_8;

   subtype Digest_Index is Natural range 0 .. Digest_Bytes_Length - 1;
   type Digest_Bytes is array (Digest_Index) of Unsigned_8;
   Zero_Digest : constant Digest_Bytes := [others => 0];

   --  Mode carried in Capsule_Header.Mode
   Mode_Hot_Swap     : constant Unsigned_32 := 1;
   Mode_S4_Hibernate : constant Unsigned_32 := 2;

   --  Digest algorithm carried in Capsule_Header.Digest_Alg
   Digest_Alg_SHA256 : constant Unsigned_32 := 1;
   Digest_Alg_SHA384 : constant Unsigned_32 := 2;

   --  Section_Entry.Flags bits
   Section_Flag_Mandatory : constant Unsigned_16 := 16#0001#;

   ---------------------------------------------------------------------------
   --  TLV Section Catalog (docs/hot-swap-kernel.md section 6.2)
   ---------------------------------------------------------------------------
   subtype Section_Kind_Code is Unsigned_32;

   Sec_Platform_Boot    : constant Section_Kind_Code := 16#0001#;
   Sec_Physical_Ranges  : constant Section_Kind_Code := 16#0002#;
   Sec_Phys_Buddy       : constant Section_Kind_Code := 16#0003#;
   Sec_Memory_Accounts  : constant Section_Kind_Code := 16#0004#;
   Sec_Trust_Domains    : constant Section_Kind_Code := 16#0005#;
   Sec_Publications     : constant Section_Kind_Code := 16#0006#;
   Sec_ACPI_Snapshot    : constant Section_Kind_Code := 16#0007#;
   Sec_Boot_Modules     : constant Section_Kind_Code := 16#0008#;
   Sec_Image_Shares     : constant Section_Kind_Code := 16#0009#;
   Sec_Platform_Pool    : constant Section_Kind_Code := 16#000A#;
   Sec_Processes        : constant Section_Kind_Code := 16#000B#;
   Sec_Threads          : constant Section_Kind_Code := 16#000C#;
   Sec_Cap_Tables       : constant Section_Kind_Code := 16#000D#;
   Sec_Endpoints        : constant Section_Kind_Code := 16#000E#;
   Sec_Notifications    : constant Section_Kind_Code := 16#000F#;
   Sec_Memory_Objects   : constant Section_Kind_Code := 16#0010#;
   Sec_Process_Reports  : constant Section_Kind_Code := 16#0011#;
   Sec_DMA_Records      : constant Section_Kind_Code := 16#0012#;
   Sec_IOMMU            : constant Section_Kind_Code := 16#0013#;
   Sec_Interrupt_Lines  : constant Section_Kind_Code := 16#0014#;
   Sec_Device_Vectors   : constant Section_Kind_Code := 16#0015#;
   Sec_SMP_Topology     : constant Section_Kind_Code := 16#0016#;
   Sec_Time_And_Timers  : constant Section_Kind_Code := 16#0017#;
   Sec_Debug_Sessions   : constant Section_Kind_Code := 16#0018#;
   Sec_VM_Objects       : constant Section_Kind_Code := 16#0019#;
   Sec_Owned_Memory     : constant Section_Kind_Code := 16#001A#;
   Sec_Storage_Pools    : constant Section_Kind_Code := 16#001B#;
   Sec_Cutover_Meta     : constant Section_Kind_Code := 16#001C#;

   Section_Version_V1 : constant Unsigned_16 := 1;

   function Is_Known_Section (Kind : Section_Kind_Code) return Boolean is
     (Kind in Sec_Platform_Boot .. Sec_Cutover_Meta);

   function Supported_Section_Version
     (Kind    : Section_Kind_Code;
      Version : Unsigned_16) return Boolean
   is (Is_Known_Section (Kind) and then Version = Section_Version_V1);

   ---------------------------------------------------------------------------
   --  Top-Level Capsule Header & Section Directory Entries
   ---------------------------------------------------------------------------
   type Capsule_Header is record
      Magic                  : Unsigned_64 := Capsule_Magic;
      ABI_Major_Ver          : Unsigned_16 := ABI_Major;
      ABI_Minor_Ver          : Unsigned_16 := ABI_Minor;
      Header_Flags           : Unsigned_32 := 0;
      Mode                   : Unsigned_32 := Mode_Hot_Swap;
      Digest_Alg             : Unsigned_32 := Digest_Alg_SHA384;
      Total_Bytes            : Unsigned_64 := Header_Bytes;
      Section_Count          : Unsigned_32 := 0;
      Dir_Offset             : Unsigned_32 := Header_Bytes;
      Swap_Generation        : Unsigned_64 := 0;
      Old_Kernel_Phys_Base   : Unsigned_64 := 0;
      Old_Kernel_Bytes       : Unsigned_64 := 0;
      New_Kernel_Phys_Base   : Unsigned_64 := 0;
      New_Kernel_Bytes       : Unsigned_64 := 0;
      New_Kernel_Phys_Delta  : Unsigned_64 := 0;
      Trampoline_Code_Phys   : Unsigned_64 := 0;
      Trampoline_Data_Phys   : Unsigned_64 := 0;
      Abort_Back_Entry_Virt  : Unsigned_64 := 0;
      Abort_Back_CR3         : Unsigned_64 := 0;
      Abort_Back_RSP         : Unsigned_64 := 0;
      Capsule_Dir_Phys       : Unsigned_64 := 0;
      Capsule_Page_Count     : Unsigned_32 := 0;
      Reserved_0             : Unsigned_32 := 0;
      Digest                 : Digest_Bytes := Zero_Digest;
   end record;

   --  Byte offset of Digest inside the 256-byte serialized header (zeroed while
   --  computing or verifying the SHA-384/SHA-256 digest over the capsule).
   Header_Digest_Offset : constant := 152;

   type Section_Entry is record
      Kind         : Section_Kind_Code := 0;
      Version      : Unsigned_16       := 0;
      Flags        : Unsigned_16       := 0;
      Byte_Offset  : Unsigned_64       := 0;
      Byte_Length  : Unsigned_64       := 0;
      Record_Count : Unsigned_64       := 0;
   end record;

   subtype Section_Slot is Natural range 1 .. Max_Sections;
   type Section_Directory is array (Section_Slot range <>) of Section_Entry;

   function Is_Mandatory (Item : Section_Entry) return Boolean is
     ((Item.Flags and Section_Flag_Mandatory) /= 0);

   ---------------------------------------------------------------------------
   --  Admission verdicts
   ---------------------------------------------------------------------------
   type Admission_Verdict is
     (Admitted,
      Buffer_Too_Short,
      Bad_Magic,
      Unsupported_ABI_Major,
      Unsupported_Mode,
      Unsupported_Digest_Alg,
      Invalid_Total_Size,
      Invalid_Directory_Bounds,
      Too_Many_Sections,
      Invalid_Alignment,
      Section_Out_Of_Bounds,
      Section_Overlaps_Header,
      Section_Overlaps_Sibling,
      Duplicate_Section_Kind,
      Unsupported_Mandatory_Section,
      Digest_Mismatch);

   ---------------------------------------------------------------------------
   --  Stackless Thread Continuation Classification (docs/hot-swap-kernel.md 7.2)
   ---------------------------------------------------------------------------
   --  Mirror of quiesced Process.ProcessState / One_Wait_Kind without coupling
   --  shared/handoff to kernel internals.
   type Quiesced_Thread_State is
     (State_Ready,
      State_Suspended_Unstarted,
      State_Suspended_Frozen,
      State_Sending,
      State_Waiting_For_Reply,
      State_Receiving,
      State_Futex_Waiting,
      State_Sleeping,
      State_Invalid_For_Freeze);

   type Quiesced_Wait_Kind is
     (Wait_None,
      Wait_Notification,
      Wait_Private_Word,
      Wait_Sleep,
      Wait_Call,
      Wait_Recv);

   type Continuation_Kind is
     (Cont_Invalid,
      Cont_User_Interrupt_Return,   --  preempted user thread -> interruptReturn
      Cont_Initial_Start,           --  never-started SUSPENDED -> Process.start
      Cont_Finish_Call,             --  SENDING / WAITINGFORREPLY -> syscallReturn
      Cont_Finish_Receive,          --  RECEIVING (REPLY_RECV) -> syscallReturn
      Cont_Finish_Wait_Activity,    --  RECEIVING (waitActivityOnly) -> syscallReturn
      Cont_Finish_Wait_One,         --  FUTEXWAITING (Notification / Private_Word)
      Cont_Finish_Sleep);           --  SLEEPING (Sleep_Wait) -> syscallReturn

   --  Proved total classifier: maps every quiesced thread state to its exact
   --  new-kernel continuation stub (or Cont_Invalid for unquiesced states).
   function Classify_Continuation
     (State              : Quiesced_Thread_State;
      Wait_Kind          : Quiesced_Wait_Kind;
      Wait_Activity_Only : Boolean;
      Frozen_Origin      : Continuation_Kind := Cont_User_Interrupt_Return)
      return Continuation_Kind
   with Post =>
     (if State = State_Invalid_For_Freeze
      then Classify_Continuation'Result = Cont_Invalid)
     and then
     (if State = State_Ready
      then Classify_Continuation'Result = Cont_User_Interrupt_Return)
     and then
     (if State = State_Suspended_Unstarted
      then Classify_Continuation'Result = Cont_Initial_Start)
     and then
     (if State in State_Sending | State_Waiting_For_Reply
      then Classify_Continuation'Result = Cont_Finish_Call)
     and then
     (if State = State_Receiving and then Wait_Activity_Only
      then Classify_Continuation'Result = Cont_Finish_Wait_Activity)
     and then
     (if State = State_Receiving and then not Wait_Activity_Only
      then Classify_Continuation'Result = Cont_Finish_Receive)
     and then
     (if State = State_Futex_Waiting
         and then Wait_Kind in Wait_Notification | Wait_Private_Word
      then Classify_Continuation'Result = Cont_Finish_Wait_One)
     and then
     (if State = State_Sleeping and then Wait_Kind = Wait_Sleep
      then Classify_Continuation'Result = Cont_Finish_Sleep);

   ---------------------------------------------------------------------------
   --  RLE Physical Buddy Frame Run Record (SEC_PHYS_BUDDY)
   ---------------------------------------------------------------------------
   --  24 bytes fixed wire size. Represents Frame_Count contiguous frames
   --  starting at First_PFN sharing identical allocator classification.
   Buddy_Run_Bytes : constant := 24;

   --  Wire frame state codes matching Buddy_Blocks.State
   Frame_State_Reserved  : constant Unsigned_8 := 0;
   Frame_State_Free      : constant Unsigned_8 := 1;
   Frame_State_Allocated : constant Unsigned_8 := 2;
   Frame_State_Pool      : constant Unsigned_8 := 3;

   type Buddy_Run_Record is record
      First_PFN    : Unsigned_64 := 0;
      Frame_Count  : Unsigned_32 := 0;  --  1 .. 2**24 per run
      Block_State  : Unsigned_8  := Frame_State_Reserved;
      Block_Order  : Unsigned_8  := 0;  --  0 .. 13
      Pin_Count    : Unsigned_8  := 0;  --  0 .. 127
      Flags        : Unsigned_8  := 0;  --  Bit 0 = Pending_Free
      Owner_PID    : Unsigned_32 := 0;
      Charge_Lo    : Unsigned_32 := 0;  --  low 32 bits of Charge_Tag (or 0)
   end record;

   Buddy_Run_Flag_Pending_Free : constant Unsigned_8 := 16#01#;

   --  32-byte extended buddy run with full 64-bit Charge_Tag.
   Buddy_Run_V1_Bytes : constant := 32;

   type Buddy_Run_V1 is record
      First_PFN    : Unsigned_64 := 0;
      Frame_Count  : Unsigned_32 := 0;
      Owner_PID    : Unsigned_32 := 0;
      Charge_Tag   : Unsigned_64 := 0;
      Block_State  : Unsigned_8  := Frame_State_Reserved;
      Block_Order  : Unsigned_8  := 0;
      Pin_Count    : Unsigned_8  := 0;
      Flags        : Unsigned_8  := 0;
      Reserved     : Unsigned_32 := 0;
   end record;

   function Valid_Buddy_Run (R : Buddy_Run_V1) return Boolean is
     (R.Frame_Count > 0
      and then R.First_PFN <= Max_PFN
      and then Unsigned_64 (R.Frame_Count) - 1 <= Max_PFN - R.First_PFN
      and then R.Block_State <= Frame_State_Pool
      and then R.Block_Order <= 13
      and then R.Pin_Count <= 127
      and then (R.Flags and not Buddy_Run_Flag_Pending_Free) = 0);

   ---------------------------------------------------------------------------
   --  RLE Capability Slot Record (SEC_CAP_TABLES)
   ---------------------------------------------------------------------------
   --  48 bytes fixed wire size. Either skips Skip_Count consecutive pristine
   --  unused slots (Op = Cap_Op_Skip_Pristine) or carries one explicit slot
   --  including closed/retired slots' monotonic Gen and Cause so stale handles
   --  can never resurrect across hot-swap.
   Cap_Slot_Wire_Bytes : constant := 48;

   Cap_Op_Skip_Pristine : constant Unsigned_8 := 0;
   Cap_Op_Slot_Entry    : constant Unsigned_8 := 1;

   type Cap_Slot_Wire is record
      Op             : Unsigned_8  := Cap_Op_Skip_Pristine;
      Slot_State     : Unsigned_8  := 0;  --  0=Free, 1=Live, 2=Retired
      Close_Cause    : Unsigned_8  := 0;  --  0=Closed, 1=Revoked
      Bound          : Unsigned_8  := 0;  --  0/1
      Cap_Type       : Unsigned_16 := 0;
      Cap_Rights     : Unsigned_16 := 0;
      Count_Or_Next  : Unsigned_32 := 0;  --  Skip_Count (Op=0) or Next link (Op=1)
      Slot_Gen       : Unsigned_32 := 0;
      Cap_Target_Id  : Unsigned_64 := 0;
      Cap_Tag        : Unsigned_64 := 0;
      Cap_Aux_0      : Unsigned_64 := 0;
      Cap_Aux_1      : Unsigned_64 := 0;
   end record;

   function Valid_Cap_Slot_Wire (Item : Cap_Slot_Wire) return Boolean is
     ((Item.Op = Cap_Op_Skip_Pristine and then Item.Count_Or_Next in 1 .. 32_768)
      or else
      (Item.Op = Cap_Op_Slot_Entry
       and then Item.Slot_State <= 2
       and then Item.Close_Cause <= 1
       and then Item.Bound <= 1));

   ---------------------------------------------------------------------------
   --  Constant-time digest equality
   ---------------------------------------------------------------------------
   function Digests_Equal (Left, Right : Digest_Bytes) return Boolean
   with Post =>
     Digests_Equal'Result = (for all I in Digest_Index => Left (I) = Right (I));

   ---------------------------------------------------------------------------
   --  Little-endian bounded serialization primitives
   ---------------------------------------------------------------------------
   procedure Put_U16
     (Buf    : in out Byte_Buffer;
      Offset : Byte_Index;
      Value  : Unsigned_16)
   with Pre => Buf'First = 0
               and then Buf'Length >= 2
               and then Offset <= Buf'Length - 2;

   procedure Put_U32
     (Buf    : in out Byte_Buffer;
      Offset : Byte_Index;
      Value  : Unsigned_32)
   with Pre => Buf'First = 0
               and then Buf'Length >= 4
               and then Offset <= Buf'Length - 4;

   procedure Put_U64
     (Buf    : in out Byte_Buffer;
      Offset : Byte_Index;
      Value  : Unsigned_64)
   with Pre => Buf'First = 0
               and then Buf'Length >= 8
               and then Offset <= Buf'Length - 8;

   function Get_U16 (Buf : Byte_Buffer; Offset : Byte_Index) return Unsigned_16
   with Pre => Buf'First = 0
               and then Buf'Length >= 2
               and then Offset <= Buf'Length - 2;

   function Get_U32 (Buf : Byte_Buffer; Offset : Byte_Index) return Unsigned_32
   with Pre => Buf'First = 0
               and then Buf'Length >= 4
               and then Offset <= Buf'Length - 4;

   function Get_U64 (Buf : Byte_Buffer; Offset : Byte_Index) return Unsigned_64
   with Pre => Buf'First = 0
               and then Buf'Length >= 8
               and then Offset <= Buf'Length - 8;

   ---------------------------------------------------------------------------
   --  Header, Directory & Record Codecs
   ---------------------------------------------------------------------------
   procedure Encode_Header
     (Header : Capsule_Header;
      Buf    : in out Byte_Buffer)
   with Pre => Buf'First = 0 and then Buf'Length >= Header_Bytes;

   procedure Decode_Header
     (Buf     : Byte_Buffer;
      Header  : out Capsule_Header;
      Verdict : out Admission_Verdict)
   with Pre  => Buf'First = 0,
        Post => (if Buf'Length < Header_Bytes then Verdict = Buffer_Too_Short)
                and then
                (if Verdict = Admitted then
                   Header.Magic = Capsule_Magic
                   and then Header.ABI_Major_Ver = ABI_Major
                   and then Header.Total_Bytes >= Header_Bytes
                   and then Header.Total_Bytes <= Unsigned_64 (Buf'Length)
                   and then Header.Section_Count <= Max_Sections
                   and then Header.Dir_Offset >= Header_Bytes
                   and then (Header.Dir_Offset mod 8) = 0
                   and then Unsigned_64 (Header.Dir_Offset) <= Header.Total_Bytes
                   and then Unsigned_64 (Header.Section_Count) * Section_Entry_Bytes
                            <= Header.Total_Bytes - Unsigned_64 (Header.Dir_Offset)
                   and then Natural (Header.Total_Bytes) <= Buf'Length
                   and then Natural (Header.Dir_Offset) <= Natural (Header.Total_Bytes)
                   and then Natural (Header.Section_Count) * Section_Entry_Bytes
                            <= Natural (Header.Total_Bytes) - Natural (Header.Dir_Offset));

   procedure Encode_Section_Entry
     (Entry_Item : Section_Entry;
      Buf        : in out Byte_Buffer;
      Offset     : Byte_Index)
   with Pre => Buf'First = 0
               and then Buf'Length >= Section_Entry_Bytes
               and then Offset <= Buf'Length - Section_Entry_Bytes;

   procedure Decode_Section_Entry
     (Buf        : Byte_Buffer;
      Offset     : Byte_Index;
      Entry_Item : out Section_Entry)
   with Pre => Buf'First = 0
               and then Buf'Length >= Section_Entry_Bytes
               and then Offset <= Buf'Length - Section_Entry_Bytes;

   --  Full structural admission of a capsule buffer (header + section directory):
   --  verifies magic, ABI_Major, mode, digest algorithm, 8-byte alignment,
   --  strict non-overlapping section spans within Total_Bytes, no duplicate
   --  section kinds, and that every MANDATORY section is known and supported.
   --  (Optional unknown sections are explicitly permitted for forward compat.)
   procedure Admit_Capsule_Structure
     (Buf           : Byte_Buffer;
      Header        : out Capsule_Header;
      Directory     : out Section_Directory;
      Section_Total : out Natural;
      Verdict       : out Admission_Verdict)
   with Pre  => Buf'First = 0
                and then Directory'First = 1
                and then Directory'Last = Max_Sections,
        Post => Section_Total <= Max_Sections
                and then (if Verdict = Admitted
                          then Unsigned_32 (Section_Total) = Header.Section_Count
                               and then Header.Total_Bytes <= Unsigned_64 (Buf'Length));

   --  Look up a section kind in an admitted directory.
   procedure Find_Section
     (Directory     : Section_Directory;
      Section_Total : Natural;
      Kind          : Section_Kind_Code;
      Found         : out Boolean;
      Item          : out Section_Entry)
   with Pre => Directory'First = 1
               and then Directory'Last = Max_Sections
               and then Section_Total <= Max_Sections;

   procedure Encode_Buddy_Run
     (Run    : Buddy_Run_V1;
      Buf    : in out Byte_Buffer;
      Offset : Byte_Index)
   with Pre => Valid_Buddy_Run (Run)
               and then Buf'First = 0
               and then Buf'Length >= Buddy_Run_V1_Bytes
               and then Offset <= Buf'Length - Buddy_Run_V1_Bytes;

   procedure Decode_Buddy_Run
     (Buf    : Byte_Buffer;
      Offset : Byte_Index;
      Run    : out Buddy_Run_V1;
      OK     : out Boolean)
   with Pre  => Buf'First = 0
                and then Buf'Length >= Buddy_Run_V1_Bytes
                and then Offset <= Buf'Length - Buddy_Run_V1_Bytes,
        Post => (if OK then Valid_Buddy_Run (Run));

   procedure Encode_Cap_Slot
     (Item   : Cap_Slot_Wire;
      Buf    : in out Byte_Buffer;
      Offset : Byte_Index)
   with Pre => Valid_Cap_Slot_Wire (Item)
               and then Buf'First = 0
               and then Buf'Length >= Cap_Slot_Wire_Bytes
               and then Offset <= Buf'Length - Cap_Slot_Wire_Bytes;

   procedure Decode_Cap_Slot
     (Buf    : Byte_Buffer;
      Offset : Byte_Index;
      Item   : out Cap_Slot_Wire;
      OK     : out Boolean)
   with Pre  => Buf'First = 0
                and then Buf'Length >= Cap_Slot_Wire_Bytes
                and then Offset <= Buf'Length - Cap_Slot_Wire_Bytes,
        Post => (if OK then Valid_Cap_Slot_Wire (Item));

end CuBit_Kernel_State_ABI;
