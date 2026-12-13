------------------------------------------------------------------------------
--  CuBit Lock-Free Shared-Memory MIDI_Event Ring & USB-MIDI 1.0 Decoder
--
--  Fits cleanly in 1 x 4 KiB CAP_MEMORY page (64-byte header + 128 x 16-byte
--  MIDI_Event slots = 2112 bytes). Uses identical x86-64 Acquire/Release
--  ordering and Active retirement handshake as VST_Audio_Ring.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package USB_MIDI_Ring with
   SPARK_Mode => On
is
   Ring_Pages : constant := 1;
   Ring_Slots : constant := 128;
   Slot_Mask  : constant Unsigned_32 := Ring_Slots - 1;

   Kind_None      : constant Unsigned_8 := 0;
   Kind_Note_On   : constant Unsigned_8 := 1;
   Kind_Note_Off  : constant Unsigned_8 := 2;
   Kind_CC        : constant Unsigned_8 := 3;
   Kind_PitchBend : constant Unsigned_8 := 4;

   type MIDI_Event is record
      Kind          : Unsigned_8  := Kind_None;
      Channel       : Unsigned_8  := 0;   --  0 .. 15
      Data1         : Unsigned_8  := 0;   --  Note (0..127) or CC #
      Data2         : Unsigned_8  := 0;   --  Velocity (0..127) or CC value
      Bend          : Integer_16  := 0;   --  -8192 .. 8191 for PitchBend
      Reserved      : Unsigned_16 := 0;
      Timestamp_TSC : Unsigned_64 := 0;
   end record with
      Convention => C,
      Size       => 128;

   for MIDI_Event use record
      Kind          at 0 range 0 .. 7;
      Channel       at 1 range 0 .. 7;
      Data1         at 2 range 0 .. 7;
      Data2         at 3 range 0 .. 7;
      Bend          at 4 range 0 .. 15;
      Reserved      at 6 range 0 .. 15;
      Timestamp_TSC at 8 range 0 .. 63;
   end record;

   type Ring_Header is record
      Produced  : Unsigned_32 := 0;
      Consumed  : Unsigned_32 := 0;
      Active    : Unsigned_32 := 0;
      Dropped   : Unsigned_32 := 0;
      Reserved1 : Unsigned_64 := 0;
      Reserved2 : Unsigned_64 := 0;
      Reserved3 : Unsigned_64 := 0;
      Reserved4 : Unsigned_64 := 0;
      Reserved5 : Unsigned_64 := 0;
      Reserved6 : Unsigned_64 := 0;
   end record with
      Convention => C,
      Size       => 512;

   subtype Slot_Index is Natural range 0 .. Ring_Slots - 1;
   type Slot_Array is array (Slot_Index) of MIDI_Event with Convention => C;

   type Ring_Buffer is record
      Header : Ring_Header;
      Slots  : Slot_Array;
   end record with
      Convention => C;

   pragma Compile_Time_Error
     (Ring_Buffer'Size / 8 > Ring_Pages * 4096,
      "USB_MIDI_Ring.Ring_Buffer must fit in 1 x 4 KiB page");

   procedure Initialize (Ring : out Ring_Buffer);

   procedure Mark_Inactive (Ring : in out Ring_Buffer);

   function Is_Active (Ring : Ring_Buffer) return Boolean;

   procedure Push
     (Ring   : in out Ring_Buffer;
      Item   : MIDI_Event;
      Pushed : out Boolean);

   procedure Pop
     (Ring  : in out Ring_Buffer;
      Item  : out MIDI_Event;
      Taken : out Boolean);

   --  Decode one standard 4-byte USB-MIDI 1.0 Event Packet (USB MIDI 1.0
   --  Table 4-1). Note On with velocity 0 is normalized to Kind_Note_Off.
   procedure Decode_USB_Packet
     (B0, B1, B2, B3 : Unsigned_8;
      TSC            : Unsigned_64;
      Item           : out MIDI_Event;
      Valid          : out Boolean);
end USB_MIDI_Ring;
