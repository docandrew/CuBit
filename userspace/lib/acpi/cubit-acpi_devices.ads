------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  acpi.svc's Devices role (userspace/services/acpi/SERVICE-DESIGN.md, 3):
--  devmgr pulls the facts acpi.svc's startup observed. acpi.svc is a leaf
--  server: it never calls devmgr; it wakes devmgr's waker when its setup
--  state changes, and devmgr calls it.
--
--  @description
--  devmgr's endpoint to acpi.svc (catalog role "acpi", DRIVER_ACPI) is
--  offered to it by procmgr badged with Authority_Tag; acpi.svc answers a
--  request under any other badge Not_Approved. Every request carries a
--  nonzero request id in word 0, echoed in the reply's word 0; the reply's
--  word 1 is a Status.
--
--    Subscribe (1 word, carries one Waker handle): acpi.svc keeps the waker
--      (a later Subscribe replaces it) and wakes it after each change of
--      Setup_Status. Reply: [id, status].
--    Setup_Status (1 word): Reply [id, status, state, generation]: state
--      packs the phase, the gpio state and the two counts (State_Word below);
--      generation rises with each change.
--    Read_GPIO (1 word, lends one writable memory object of at least
--      GPIO_Bootstrap_Payload.Max_Payload_Bytes): the GPIO controller's request,
--      encoded (GPIO_Bootstrap_Payload.Encode). Reply [id, status, length].
--    Release_GPIO (2 words: id, devmgr's answer as
--      GPIO_Answer'Enum_Rep): startup goes on to device _INI. Reply
--      [id, status].
--    Read_HID_Offer (2 words: id, index 1 .. hid offers; lends a writable
--      memory object of at least HID_Offer_Payload.Max_Payload_Bytes): the
--      offer, encoded (HID_Offer_Payload.Encode). Reply [id, status, length].
--    Read_Host_Bridge (2 words: id, index 1 .. roots; lends a writable memory
--      object of at least Max_Bridge_Bytes): the root's snapshot packet
--      (ACPI_Host_Bridge_Snapshot.Encode). Reply [id, status, length].
------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces; use Interfaces;

package CuBit.ACPI_Devices
   with Pure, SPARK_Mode
is

   Authority_Tag : constant Unsigned_64 := 16#4143_5049_4445_5653#;   --  "ACPIDEVS"

   --  The Devices block of labels (16#0280# .. 16#028F#).
   Subscribe        : constant Unsigned_32 := 16#0280#;
   Setup_Status     : constant Unsigned_32 := 16#0281#;
   Read_GPIO        : constant Unsigned_32 := 16#0282#;
   Release_GPIO     : constant Unsigned_32 := 16#0283#;
   Read_HID_Offer   : constant Unsigned_32 := 16#0284#;
   Read_Host_Bridge : constant Unsigned_32 := 16#0285#;

   --  Words.
   Request_Word  : constant := 0;
   Index_Word    : constant := 1;   --  Read_HID_Offer, Read_Host_Bridge
   Answer_Word   : constant := 1;   --  Release_GPIO
   Reply_Request_Word : constant := 0;
   Status_Word   : constant := 1;
   Length_Word   : constant := 2;   --  the Read_* replies
   State_Word      : constant := 2;   --  Setup_Status's reply
   Generation_Word : constant := 3;

   Request_Words      : constant := 1;
   Indexed_Words      : constant := 2;
   Reply_Words        : constant := 2;
   Read_Reply_Words   : constant := 3;
   Status_Reply_Words : constant := 4;

   --  Setup_Status's state word: the phase in bits 0 .. 7, the gpio state in
   --  8 .. 15, the HID offers in 16 .. 31, the host-bridge roots in 32 .. 47.
   Field_Bits  : constant := 8;
   Count_Bits  : constant := 16;
   Max_Count   : constant := 2 ** Count_Bits - 1;
   GPIO_Shift  : constant := Field_Bits;
   HID_Shift   : constant := 2 * Field_Bits;
   Root_Shift  : constant := 2 * Field_Bits + Count_Bits;

   --  The largest host-bridge snapshot packet acpi.svc sends.
   Max_Bridge_Bytes : constant := 16_384;

   type Status is
    (OK,
     Not_Approved,   --  not under Authority_Tag
     Malformed,      --  request id 0, wrong length, no or too small a loan
     --  The fact does not exist (yet): an index past the count, no GPIO
     --  controller described, or nothing to release.
     Not_Ready,
     Copy_Failed);   --  the lent memory could not be mapped or written
   for Status use (OK => 1, Not_Approved => 2, Malformed => 3, Not_Ready => 4, Copy_Failed => 5);

   --  Where acpi.svc's startup stands.
   type Phase is
    (Starting,       --  tables loading; nothing to read yet
     GPIO_Waiting,   --  paused before device _INI: Read_GPIO, then Release_GPIO
     Initializing,   --  device _INI and the walk run
     Offering,       --  HID offers and host bridges are being observed
     Complete);      --  every fact is readable: device setup ran to its end
   for Phase use (Starting => 1, GPIO_Waiting => 2, Initializing => 3, Offering => 4, Complete => 5);

   --  Setup_Status's gpio word.
   type GPIO_State is
    (None,           --  no controller (or not observed yet)
     Described,      --  described; Read_GPIO answers it
     Released);      --  devmgr released it (or the wait timed out)
   for GPIO_State use (None => 1, Described => 2, Released => 3);

   --  Release_GPIO's answer word: what devmgr did with the request.
   type GPIO_Answer is (Admitted, Refused);
   for GPIO_Answer use (Admitted => 1, Refused => 2);

   function Valid_Answer (Word : Unsigned_64) return Boolean is
      (for some A in GPIO_Answer => GPIO_Answer'Enum_Rep (A) = Word);

   function Valid_Status (Word : Unsigned_64) return Boolean is
      (for some S in Status => Status'Enum_Rep (S) = Word);

   function Valid_Phase (Word : Unsigned_64) return Boolean is
      (for some P in Phase => Phase'Enum_Rep (P) = Word);

   function Valid_GPIO (Word : Unsigned_64) return Boolean is
      (for some G in GPIO_State => GPIO_State'Enum_Rep (G) = Word);

   function Pack (Phase_Now : Phase; GPIO : GPIO_State; Offers, Roots : Natural) return Unsigned_64 is
     (Unsigned_64 (Phase'Enum_Rep (Phase_Now))
      or Shift_Left (Unsigned_64 (GPIO_State'Enum_Rep (GPIO)), GPIO_Shift)
      or Shift_Left (Unsigned_64 (Natural'Min (Offers, Max_Count)), HID_Shift)
      or Shift_Left (Unsigned_64 (Natural'Min (Roots, Max_Count)), Root_Shift));

   function Phase_Of (State : Unsigned_64) return Unsigned_64 is (State and 16#FF#);
   function GPIO_Of (State : Unsigned_64) return Unsigned_64 is (Shift_Right (State, GPIO_Shift) and 16#FF#);
   function Offers_Of (State : Unsigned_64) return Natural is
     (Natural (Shift_Right (State, HID_Shift) and Max_Count));
   function Roots_Of (State : Unsigned_64) return Natural is
     (Natural (Shift_Right (State, Root_Shift) and Max_Count));

   --  How long acpi.svc waits at GPIO_Waiting for Release_GPIO before
   --  going on without it (logged).
   GPIO_Release_Budget_Milliseconds : constant := 5_000;

end CuBit.ACPI_Devices;
