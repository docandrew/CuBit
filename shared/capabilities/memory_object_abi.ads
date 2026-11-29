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

   function Is_Label (Label : Unsigned_64) return Boolean is
     (Label in Create_Label .. Describe_Label);

   --  Request words.
   Pages_Word     : constant := 0;
   Rights_Word    : constant := 1;
   Authority_Word : constant := 2;
   View_Word      : constant := 0;

   Create_Words   : constant := 3;
   Describe_Words : constant := 1;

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
   Per_Process_Objects : constant := 64;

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
      Ended);            --  the object is gone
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
      Ended             => 10);

   function Outcome_Word_Of (O : Outcome) return Unsigned_64 is
     (Unsigned_64 (Outcome'Enum_Rep (O)));

   function Is_Outcome_Word (Word : Unsigned_64) return Boolean is
     (Word in Outcome_Word_Of (Outcome'First) .. Outcome_Word_Of (Outcome'Last));

end Memory_Object_ABI;
