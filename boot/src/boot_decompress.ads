------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved bounded zlib (RFC 1950) decompression wrapper directly over
--  CuBit's proved Inflate_Streams (userspace/lib/compress).
--
--  Security guarantees:
--    - Caller verifies compressed SHA-256 BEFORE calling Inflate_Exact.
--    - Rejects preset dictionaries (FDICT), bad zlib headers, Adler-32
--      mismatches, truncated streams, output overflow, AND any trailing
--      bytes past the end of the zlib stream (blocking polyglot payloads).
--    - Takes a caller-owned Inflate_Streams.Inflater (placed in static .bss
--      in UEFI) so stack usage stays tiny.
------------------------------------------------------------------------------
pragma Ada_2022;
with Inflate_Streams;

package Boot_Decompress with SPARK_Mode, Pure is

   type Decompress_Status is
     (Decompress_OK,
      Decompress_Empty_Output,
      Decompress_Truncated,
      Decompress_Trailing_Bytes,
      Decompress_Output_Too_Small,
      Decompress_Refused);

   --  Returns True when Data begins with a valid RFC 1950 zlib header
   --  (CM=8 deflate, CINFO<=7, no FDICT preset dictionary, FCHECK mod 31 = 0).
   function Is_Zlib_Header (Data : Inflate_Streams.Byte_Array) return Boolean
   with Pre => Data'First = 1;

   procedure Inflate_Exact
     (Decoder : out Inflate_Streams.Inflater;
      Input   : Inflate_Streams.Byte_Array;
      Output  : in out Inflate_Streams.Byte_Array;
      Out_Len : out Natural;
      Status  : out Decompress_Status)
   with Pre  => Input'First = 1
                and then Input'Length >= 2
                and then Input'Last < Positive'Last
                and then Output'First = 1
                and then Output'Length >= 1
                and then Output'Last < Positive'Last,
        Post => Out_Len <= Output'Length
                and then (if Status = Decompress_OK then Out_Len >= 1
                          else Out_Len = 0);

   function Status_Image (S : Decompress_Status) return String;

end Boot_Decompress;
