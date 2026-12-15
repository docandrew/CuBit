------------------------------------------------------------------------------
--  CuBit SPARK-Proved USB Audio Class 1.0/2.0 PCM Sample Codec
--
--  Converts raw USB Audio Isochronous IN microframes (S16LE, S24_3LE, and
--  Focusrite Scarlett's S32LE 24/32-bit PCM, 1..8 channels) into CuBit's
--  48 kHz stereo Audio_Block samples with selectable guitar mono-mix routing
--  and saturating preamp gain (0 .. 400%), plus inverse encoding for Isoch OUT.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package USB_PCM_Decode with
   SPARK_Mode => On,
   Pure
is
   type Byte_Array is array (Natural range <>) of Unsigned_8;
   type Sample_Pair is record
      Left  : Integer_16 := 0;
      Right : Integer_16 := 0;
   end record;

   type Channel_Routing is (Route_Mono_Mix, Route_Mono_Ch1, Route_Mono_Ch2, Route_Stereo);
   subtype Subslot_Size is Natural range 2 .. 4;
   subtype Channel_Count is Natural range 1 .. 8;
   subtype Gain_Percent is Natural range 0 .. 400;

   --  Extract one signed 16-bit normalized sample from a little-endian
   --  2-byte (S16LE), 3-byte (S24_3LE), or 4-byte (S32LE) USB audio subslot.
   function Extract_Subslot
     (Buf     : Byte_Array;
      Offset  : Natural;
      Subslot : Subslot_Size) return Integer_16
   with Pre => Offset >= Buf'First
               and then Buf'Last >= Offset
               and then Buf'Last - Offset >= Subslot - 1;

   --  Decode one interleaved multi-channel PCM frame at Offset into a stereo
   --  sample pair with channel routing and saturating preamp gain.
   function Decode_Frame
     (Buf      : Byte_Array;
      Offset   : Natural;
      Channels : Channel_Count;
      Subslot  : Subslot_Size;
      Routing  : Channel_Routing;
      Gain_Pct : Gain_Percent) return Sample_Pair
   with Pre => Offset >= Buf'First
               and then Buf'Last >= Offset
               and then Buf'Last - Offset >= Channels * Subslot - 1;

   --  Encode one stereo Integer_16 sample pair into an interleaved USB Audio
   --  frame (2, 3, or 4 bytes per channel; channels >= 3 are zero-padded).
   procedure Encode_Frame
     (Buf      : in out Byte_Array;
      Offset   : Natural;
      Channels : Channel_Count;
      Subslot  : Subslot_Size;
      Pair     : Sample_Pair)
   with Pre => Offset >= Buf'First
               and then Buf'Last >= Offset
               and then Buf'Last - Offset >= Channels * Subslot - 1;
end USB_PCM_Decode;
