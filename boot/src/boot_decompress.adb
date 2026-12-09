------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved strict zlib decompression over Inflate_Streams.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Boot_Decompress with SPARK_Mode is

   use type Inflate_Streams.Progress;

   function Status_Image (S : Decompress_Status) return String is
     (case S is
         when Decompress_OK              => "ok",
         when Decompress_Empty_Output    => "empty-output",
         when Decompress_Truncated       => "truncated",
         when Decompress_Trailing_Bytes  => "trailing-bytes",
         when Decompress_Output_Too_Small => "output-too-small",
         when Decompress_Refused         => "refused");

   function Is_Zlib_Header (Data : Inflate_Streams.Byte_Array) return Boolean is
      CMF, FLG : Unsigned_8;
      Check    : Unsigned_16;
   begin
      if Data'Length < 2 then
         return False;
      end if;
      CMF := Data (1);
      FLG := Data (2);
      if (CMF and 16#0F#) /= 8 or else Shift_Right (CMF, 4) > 7 then
         return False;
      end if;
      if (FLG and 16#20#) /= 0 then
         return False;
      end if;
      Check := Shift_Left (Unsigned_16 (CMF), 8) or Unsigned_16 (FLG);
      return (Check mod 31) = 0;
   end Is_Zlib_Header;

   procedure Inflate_Exact
     (Decoder : out Inflate_Streams.Inflater;
      Input   : Inflate_Streams.Byte_Array;
      Output  : in out Inflate_Streams.Byte_Array;
      Out_Len : out Natural;
      Status  : out Decompress_Status)
   is
      In_Next  : Positive := 1;
      Out_Next : Positive := 1;
      Step     : Inflate_Streams.Progress;
   begin
      Out_Len := 0;
      Inflate_Streams.Start
        (D              => Decoder,
         Kind           => Inflate_Streams.Zlib_Stream,
         Maximum_Output => Inflate_Streams.Byte_Count (Output'Length));

      Inflate_Streams.Inflate
        (D        => Decoder,
         Input    => Input,
         In_Next  => In_Next,
         Output   => Output,
         Out_Next => Out_Next,
         Result   => Step);

      case Step is
         when Inflate_Streams.Finished =>
            if In_Next /= Input'Last + 1 then
               Status := Decompress_Trailing_Bytes;
               return;
            end if;
            if Out_Next = 1 then
               Status := Decompress_Empty_Output;
               return;
            end if;
            Out_Len := Out_Next - 1;
            Status  := Decompress_OK;
         when Inflate_Streams.Output_Full =>
            Status := Decompress_Output_Too_Small;
         when Inflate_Streams.Need_Input =>
            Status := Decompress_Truncated;
         when Inflate_Streams.Refused =>
            Status := Decompress_Refused;
      end case;
   end Inflate_Exact;

end Boot_Decompress;
