------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Memory objects (IPC revision 2, S3a): their operations as Calls.
--  Shared by the kernel (Process.Memory_Objects) and the runtime
--  (CuBit.Handles.Memory_Objects).
--
--  @description
--  A memory object is a fixed number of zeroed frames (1 .. Maximum_Pages,
--  1 GiB) that CAP_MEMORY handles name by (object, generation). It is a
--  kernel object reached through the ordinary Call: the kernel answers in
--  the same message, with no process switch. No new system call.
--
--  Request: MessageTag.label is the operation's label, MessageTag.length
--  its Request_Words; the words past them must be 0. Reply: words
--  (Outcome_Word) is an Outcome (codes from 1, all distinct), words
--  (Value_Word ..) the operation's values.
--
--    Create    on the caller's own process handle (Write).
--              (Pages_Word)  pages, 1 .. Maximum_Pages;
--              (Rights_Word) the root's rights: Right_Read (required),
--                            Right_Write, Right_Execute, Right_Grant;
--              (Authority_Word) a code-object authority handle, or 0.
--              The frames are zeroed and charged to the caller's memory
--              account. Value_Word = the root handle; it also has the
--              Revoke right, which no copy or move ever carries.
--              Not in this kernel yet (S3a path 1): Right_Execute answers
--              Not_Authorized (the code-object authority comes with Seal),
--              Right_Grant answers Rights_Refused (copies come with
--              adoption at the meeting), and Authority_Word must be 0.
--    Describe  on a memory handle, current or stale.
--              (View_Word) Handle_View or Counts_View (no default).
--              Handle_View: Value_Word = pages + this handle's adopted
--                pages * 2**32; Mapping_Word = this handle's mapping (0:
--                none); Flags_Word = the Describe_* flags + the object's
--                pending retirements * 2**32.
--              Counts_View: Value_Word = handles + writers * 2**32;
--                Mapping_Word = adopters + attached mappings * 2**32;
--                Flags_Word = writable attached + executable attached *
--                2**32.
--              Ended: the object is gone (its frames are released).
--    Map       on a memory handle (S3a path 2): maps the object into this
--              process, in a window of its own (never at address 0).
--              (Mode_Word)    Map_Read or Map_Read_Write (Map_Read_Execute
--                             is refused by rights until Seal, path 5);
--              (Binding_Word) must be 0 (a holder notification, later).
--              Value_Word = the mapping's address. Only the object's
--              creator may map it in this kernel (Not_Creator otherwise);
--              one mapping per handle and per process (Already_Mapped).
--              The mapper's page tables are charged to its account.
--    Unmap     on a memory handle, current or stale: the mapping goes (its
--              translations are flushed from every CPU before the window is
--              reused). Not_Mapped if the handle maps nothing.
--              Closing a mapped handle unmaps it as well.
--
--  Closing a memory handle is CLOSE_HANDLE. The last current handle's
--  close releases the frames, as does the creator's exit when no other
--  process adopted the object.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Memory_Object_ABI with Pure, SPARK_Mode is

   --  Labels: one block (Notification_ABI has 16#0F#, Endpoint_ABI 16#11#).
   Create_Label   : constant := 16#1001#;
   Describe_Label : constant := 16#1002#;
   Map_Label      : constant := 16#1003#;
   Unmap_Label    : constant := 16#1004#;
   Revoke_Label     : constant := 16#1005#;
   Adopt_Label      : constant := 16#1006#;
   Unadopt_Label    : constant := 16#1007#;
   Wrap_Owned_Label : constant := 16#1008#;

   function Is_Label (Label : Unsigned_64) return Boolean is
     (Label in Create_Label .. Wrap_Owned_Label);

   --  Request words.
   Pages_Word     : constant := 0;
   Rights_Word    : constant := 1;
   Authority_Word : constant := 2;
   Base_VA_Word   : constant := 2;
   View_Word      : constant := 0;
   Mode_Word      : constant := 0;
   Binding_Word   : constant := 1;

   Create_Words   : constant := 3;
   Describe_Words : constant := 1;
   Map_Words      : constant := 2;
   Unmap_Words    : constant := 0;
   Revoke_Words   : constant := 0;
   Adopt_Words    : constant := 0;
   Unadopt_Words  : constant := 0;

   --  Map's modes.
   Map_Read         : constant Unsigned_64 := 1;
   Map_Read_Write   : constant Unsigned_64 := 2;
   Map_Read_Execute : constant Unsigned_64 := 3;

   --  Reply words.
   Outcome_Word : constant := 0;
   Value_Word   : constant := 1;
   Mapping_Word : constant := 2;
   Flags_Word   : constant := 3;
   Reply_Words  : constant := 4;

   Page_Bytes : constant := 4096;

   --  The largest object: one directory page of 512 index pages of 512
   --  frames each (the kernel's frame index), 1 GiB.
   Index_Entries : constant := 512;
   Maximum_Pages : constant := Index_Entries * Index_Entries;
   subtype Page_Count is Unsigned_64 range 1 .. Maximum_Pages;

   --  Objects one process may have created and not yet released.
   Per_Process_Objects : constant := 256;

   --  Create's rights.
   Right_Read    : constant Unsigned_64 := 2 ** 0;
   Right_Write   : constant Unsigned_64 := 2 ** 1;
   Right_Execute : constant Unsigned_64 := 2 ** 2;
   Right_Grant   : constant Unsigned_64 := 2 ** 3;
   Create_Rights : constant Unsigned_64 :=
     Right_Read + Right_Write + Right_Execute + Right_Grant;

   --  Describe's views.
   Handle_View : constant Unsigned_64 := 1;
   Counts_View : constant Unsigned_64 := 2;

   --  A word that carries two counts: the low one in the low half.
   Half_Bits : constant := 32;
   function Pair (Low, High : Unsigned_64) return Unsigned_64 is
     (Low + Shift_Left (High, Half_Bits))
   with Pre => Low < 2 ** Half_Bits and then High < 2 ** Half_Bits;

   function Low_Half (Word : Unsigned_64) return Unsigned_64 is
     (Word and (2 ** Half_Bits - 1));
   function High_Half (Word : Unsigned_64) return Unsigned_64 is
     (Shift_Right (Word, Half_Bits));

   --  Counts_View unpacking:
   --    Value_Word   = Pair (Handles, Writers)
   --    Mapping_Word = Pair (Adopters, Attached)
   --    Flags_Word   = Pair (Writable_Attached, Exec_Attached)
   function Handles_Count (Value_Word_Out : Unsigned_64) return Unsigned_64 is
     (Low_Half (Value_Word_Out));
   function Writers_Count (Value_Word_Out : Unsigned_64) return Unsigned_64 is
     (High_Half (Value_Word_Out));
   function Adopters_Count (Mapping_Word_Out : Unsigned_64) return Unsigned_64 is
     (Low_Half (Mapping_Word_Out));
   function Attached_Count (Mapping_Word_Out : Unsigned_64) return Unsigned_64 is
     (High_Half (Mapping_Word_Out));

   --  Describe's flags (Handle_View, Flags_Word's low half): this handle's
   --  rights, whether it is current, and the object's state.
   Describe_Read         : constant Unsigned_64 := 2 ** 0;
   Describe_Write        : constant Unsigned_64 := 2 ** 1;
   Describe_Execute      : constant Unsigned_64 := 2 ** 2;
   Describe_Grant        : constant Unsigned_64 := 2 ** 3;
   Describe_Revoke       : constant Unsigned_64 := 2 ** 4;
   --  The handle's generation is the object's and the object is Live.
   Describe_Current      : constant Unsigned_64 := 2 ** 5;
   Describe_Sealed       : constant Unsigned_64 := 2 ** 6;
   Describe_Creator_Live : constant Unsigned_64 := 2 ** 7;
   --  The object's state, in bits 8 .. 10.
   State_Shift : constant := 8;
   type Object_State is (Live, Ending, Ended, Quarantined);
   for Object_State use (Live => 1, Ending => 2, Ended => 3, Quarantined => 4);
   State_Mask : constant Unsigned_64 := 2#111# * 2 ** State_Shift;
   --  This handle's mapping (Handle_View, Flags_Word): its mode in bits
   --  12 .. 13 (0 none, else Map's mode value) and its phase in bits 14 .. 16.
   Mapping_Mode_Shift  : constant := 12;
   Mapping_Mode_Mask   : constant Unsigned_64 := 2#11# * 2 ** Mapping_Mode_Shift;
   Mapping_Phase_Shift : constant := 14;
   Mapping_Phase_Mask  : constant Unsigned_64 := 2#111# * 2 ** Mapping_Phase_Shift;
   type Mapping_Phase is (Installing, Live, Retiring);
   for Mapping_Phase use (Installing => 1, Live => 2, Retiring => 3);
   pragma Compile_Time_Error
     ((Mapping_Mode_Mask and Mapping_Phase_Mask) /= 0
      or else ((Mapping_Mode_Mask or Mapping_Phase_Mask) and State_Mask) /= 0
      or else ((Mapping_Mode_Mask or Mapping_Phase_Mask) and (2 ** Half_Bits - 1)) /=
                (Mapping_Mode_Mask or Mapping_Phase_Mask),
      "Describe's mapping fields use bits of their own, in the flags' low half");

   type Outcome is
     (Done,              --  the operation did what it says
      Malformed,         --  wrong length, unknown bits, a nonzero unused word
      Unknown_Operation, --  the label is no operation of this kernel
      Not_Memory,        --  not a memory handle, or Create on another's process
      Rights_Refused,    --  the rights asked for are not given
      Not_Authorized,    --  execute without the code-object authority
      Quota,             --  the caller's memory account is full
      No_Memory,         --  the kernel could not allocate
      Too_Many,          --  a per-process limit or the handle table is full
      Ended,             --  the object is gone
      Not_Mapped,        --  Unmap of a handle that maps nothing
      Already_Mapped,    --  the handle, or this process, maps it already
      Not_Creator,       --  Map by a process that did not create the object
      Already_Adopted,   --  Adopt of a handle that already adopted the object
      Not_Adopted,       --  Unadopt of a handle that did not adopt the object
      Epoch_Exhausted);  --  Revoke at the generation limit
   for Outcome use
     (Done              => 1,
      Malformed         => 2,
      Unknown_Operation => 3,
      Not_Memory        => 4,
      Rights_Refused    => 5,
      Not_Authorized    => 6,
      Quota             => 7,
      No_Memory         => 8,
      Too_Many          => 9,
      Ended             => 10,
      Not_Mapped        => 11,
      Already_Mapped    => 12,
      Not_Creator       => 13,
      Already_Adopted   => 14,
      Not_Adopted       => 15,
      Epoch_Exhausted   => 16);

   function Outcome_Word_Of (O : Outcome) return Unsigned_64 is
     (Unsigned_64 (Outcome'Enum_Rep (O)));

   function Is_Outcome_Word (Word : Unsigned_64) return Boolean is
     (Word in Outcome_Word_Of (Outcome'First) .. Outcome_Word_Of (Outcome'Last));

end Memory_Object_ABI;
