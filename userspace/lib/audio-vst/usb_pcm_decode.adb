pragma Ada_2022;

package body USB_PCM_Decode with
   SPARK_Mode => On
is
   function Clamp_S16 (V : Integer_64) return Integer_16 is
   begin
      if V > 32_767 then
         return 32_767;
      elsif V < -32_768 then
         return -32_768;
      else
         return Integer_16 (V);
      end if;
   end Clamp_S16;

   function To_Signed_16 (Lo, Hi : Unsigned_8) return Integer_16 is
      U : constant Unsigned_16 :=
        Unsigned_16 (Lo) or Shift_Left (Unsigned_16 (Hi), 8);
   begin
      if U >= 16#8000# then
         return Integer_16 (Integer_32 (U) - 65_536);
      else
         return Integer_16 (U);
      end if;
   end To_Signed_16;

   function Extract_Subslot
     (Buf     : Byte_Array;
      Offset  : Natural;
      Subslot : Subslot_Size) return Integer_16
   is
   begin
      --  In little-endian 16/24/32-bit PCM, the top 16 significant bits always
      --  live in the final two bytes of the subslot (Offset + Subslot - 2 .. - 1).
      return To_Signed_16 (Buf (Offset + (Subslot - 2)), Buf (Offset + (Subslot - 1)));
   end Extract_Subslot;

   function Decode_Frame
     (Buf      : Byte_Array;
      Offset   : Natural;
      Channels : Channel_Count;
      Subslot  : Subslot_Size;
      Routing  : Channel_Routing;
      Gain_Pct : Gain_Percent) return Sample_Pair
   is
      Ch1 : constant Integer_64 :=
        Integer_64 (Extract_Subslot (Buf, Offset, Subslot));
      Ch2 : constant Integer_64 :=
        (if Channels >= 2
         then Integer_64 (Extract_Subslot (Buf, Offset + Subslot, Subslot))
         else Ch1);
      G   : constant Integer_64 := Integer_64 (Gain_Pct);
      L, R : Integer_64;
   begin
      case Routing is
         when Route_Mono_Mix =>
            --  Sum Ch1 + Ch2 (with gentle -3 dB scaling only if stereo has both
            --  active, or direct sum scaled by Gain_Pct; ideal for single-input
            --  electric guitar plugged into either Input 1 or Input 2!).
            L := ((Ch1 + Ch2) * G) / 100;
            R := L;
         when Route_Mono_Ch1 =>
            L := (Ch1 * G) / 100;
            R := L;
         when Route_Mono_Ch2 =>
            L := (Ch2 * G) / 100;
            R := L;
         when Route_Stereo =>
            L := (Ch1 * G) / 100;
            R := (Ch2 * G) / 100;
      end case;
      return (Left => Clamp_S16 (L), Right => Clamp_S16 (R));
   end Decode_Frame;

   procedure Encode_Frame
     (Buf      : in out Byte_Array;
      Offset   : Natural;
      Channels : Channel_Count;
      Subslot  : Subslot_Size;
      Pair     : Sample_Pair)
   is
      procedure Write_Sample (At_Pos : Natural; S : Integer_16)
      with Pre => At_Pos >= Buf'First
                  and then Buf'Last >= At_Pos
                  and then Buf'Last - At_Pos >= Subslot - 1
      is
         U  : constant Unsigned_16 :=
           (if S < 0 then Unsigned_16 (Integer_32 (S) + 65_536)
            else Unsigned_16 (S));
         Lo : constant Unsigned_8 := Unsigned_8 (U and 16#FF#);
         Hi : constant Unsigned_8 := Unsigned_8 (Shift_Right (U, 8) and 16#FF#);
      begin
         if Subslot = 2 then
            Buf (At_Pos)     := Lo;
            Buf (At_Pos + 1) := Hi;
         elsif Subslot = 3 then
            Buf (At_Pos)     := 0;
            Buf (At_Pos + 1) := Lo;
            Buf (At_Pos + 2) := Hi;
         else
            Buf (At_Pos)     := 0;
            Buf (At_Pos + 1) := 0;
            Buf (At_Pos + 2) := Lo;
            Buf (At_Pos + 3) := Hi;
         end if;
      end Write_Sample;
   begin
      for C in 0 .. Channels - 1 loop
         pragma Loop_Invariant (C < Channels);
         declare
            Pos : constant Natural := Offset + C * Subslot;
         begin
            if C = 0 then
               Write_Sample (Pos, Pair.Left);
            elsif C = 1 then
               Write_Sample (Pos, Pair.Right);
            else
               Write_Sample (Pos, 0);
            end if;
         end;
      end loop;
   end Encode_Frame;
end USB_PCM_Decode;
