------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Process_ID: the one name for a process (KERN-003,
--  docs/process-objects.md).
--
--  @description
--  An identity names one life of one process and is never handed out
--  twice. It is opaque: equality is all a program may do with it. It is
--  not a number to count, order or compute with, so it is a private type;
--  only the ABI boundary turns it into a word (To_Word, From_Word), where a
--  message word or a system-call register carries it.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with Interfaces.C;

package CuBit.Process_IDs with Pure, SPARK_Mode is

   type Process_ID is private;
   No_Process : constant Process_ID;

   --  The word the kernel uses for it: for message words and system-call
   --  registers only.
   function To_Word (Process : Process_ID) return Interfaces.Unsigned_64;
   function From_Word (Word : Interfaces.Unsigned_64) return Process_ID;

   --  An identity from its parts: the kernel's process slot and the life
   --  (generation) of that slot (kernel/src/process_identities.ads). For
   --  tests and encoders; a program still only compares identities.
   --  Slot 0 never names a process, so To_Process_ID (0, G) is ill formed.
   Slot_Bits       : constant := 24;
   Generation_Bits : constant := 64 - Slot_Bits;
   Last_Slot       : constant := 2 ** Slot_Bits - 1;
   Last_Generation : constant := 2 ** Generation_Bits - 1;
   subtype Slot_Number is Interfaces.Unsigned_64 range 0 .. Last_Slot;
   subtype Generation_Number is Interfaces.Unsigned_64 range 0 .. Last_Generation;
   function To_Process_ID
     (Slot : Slot_Number; Generation : Generation_Number) return Process_ID;

   --  Whether it can name a process at all (not No_Process, and well
   --  formed). Whether that process still runs is the kernel's to say.
   function Is_Process (Process : Process_ID) return Boolean;

   --  For tables keyed by process (CuBit.Identity_Tables): spreads
   --  identities whose low bits are sequential.
   function Hash (Process : Process_ID) return Interfaces.Unsigned_64;

   --  Decimal, for diagnostics; the same number a person may type back:
   --  Text (1 .. Last). CuBit.Process_IDs.Text.Image returns it as a String
   --  for programs that may use the secondary stack.
   Image_Width : constant := 20;
   subtype Image_Text is String (1 .. Image_Width);
   procedure Image (Process : Process_ID; Text : out Image_Text; Last : out Positive);

   --  Image's inverse: Valid when Text is a decimal that fits 64 bits.
   procedure Parse (Text : String; Process : out Process_ID; Valid : out Boolean);

   --  Preferred pid_t for POSIX ports. For the kernel's 1 .. 255
   --  slots the 31 bits hold 23 generation bits. The child table
   --  reserves the actual pid_t until wait, even across a full wrap.
   subtype POSIX_PID is Interfaces.C.int range 1 .. Interfaces.C.int'Last;
   function POSIX_Of (Process : Process_ID) return POSIX_PID
   with Pre => Is_Process (Process);

private
   use type Interfaces.Unsigned_64;

   type Process_ID is new Interfaces.Unsigned_64 with Default_Value => 0;
   No_Process : constant Process_ID := 0;

   --  The kernel's layout (kernel/src/process_identities.ads): slot in
   --  the low Slot_Bits bits, generation above.
   --  Preserve the original layout for the first 128 generations.
   --  Use the spare middle 16 bits for generations 7 .. 22 when the
   --  slot fits in a byte. Keep wider synthetic slots intact.
   Short_Slot_Mask : constant Process_ID := 16#FF#;
   Slot_Mask : constant Process_ID := 2 ** Slot_Bits - 1;

   function To_Word (Process : Process_ID) return Interfaces.Unsigned_64 is
     (Interfaces.Unsigned_64 (Process));
   function From_Word (Word : Interfaces.Unsigned_64) return Process_ID is
     (Process_ID (Word));
   function To_Process_ID
     (Slot : Slot_Number; Generation : Generation_Number) return Process_ID is
     (Process_ID (Interfaces.Shift_Left (Generation, Slot_Bits) or Slot));
   function Is_Process (Process : Process_ID) return Boolean is
     ((Process and Slot_Mask) /= 0);
   function Hash (Process : Process_ID) return Interfaces.Unsigned_64 is
     (Interfaces.Unsigned_64 (Process) * 16#9E37_79B9_7F4A_7C15#);
   function POSIX_Of (Process : Process_ID) return POSIX_PID is
     (POSIX_PID
        ((Process and 16#7FFF_FFFF#) or
         (if (Process and Slot_Mask) <= Short_Slot_Mask
          then Shift_Left (Shift_Right (Process, Slot_Bits + 7) and 16#FFFF#, 8)
          else 0)));

end CuBit.Process_IDs;
