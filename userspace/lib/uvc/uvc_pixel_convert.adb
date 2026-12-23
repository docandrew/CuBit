------------------------------------------------------------------------------
--  CuBit Pure-SPARK Integer BT.601 YUY2 & NV12 -> ARGB8888 Pixel Conversion
------------------------------------------------------------------------------
pragma Ada_2022;

package body UVC_Pixel_Convert with
   SPARK_Mode => On
is
   function Clamp_Byte (Value : Integer) return Unsigned_8 is
   begin
      if Value <= 0 then
         return 0;
      elsif Value >= 255 then
         return 255;
      else
         return Unsigned_8 (Value);
      end if;
   end Clamp_Byte;

   function YUV_To_ARGB (Y, U, V : Unsigned_8) return Pixel_ARGB is
      --  Studio-swing BT.601 integer coefficients (scaled by 256):
      --    C in -16 .. 239, D in -128 .. 127, E in -128 .. 127
      --    All intermediate products fit well within 32-bit signed Integer.
      C : constant Integer := Integer (Y) - 16;
      D : constant Integer := Integer (U) - 128;
      E : constant Integer := Integer (V) - 128;
      R : constant Unsigned_8 := Clamp_Byte ((298 * C + 409 * E + 128) / 256);
      G : constant Unsigned_8 := Clamp_Byte ((298 * C - 100 * D - 208 * E + 128) / 256);
      B : constant Unsigned_8 := Clamp_Byte ((298 * C + 516 * D + 128) / 256);
   begin
      return Make_ARGB (R, G, B);
   end YUV_To_ARGB;

   procedure Convert_YUY2_To_ARGB
     (Src    : Byte_Array;
      Width  : Active_Width;
      Height : Active_Height;
      Dst    : out Pixel_Buffer)
   is
      Total_Pixels : constant Natural := Natural (Width) * Natural (Height);
      Pair_Count   : constant Natural := Total_Pixels / 2;
   begin
      Dst := [others => Make_ARGB (0, 0, 0)];
      for P in 0 .. Pair_Count - 1 loop
         declare
            S_Idx : constant Natural := P * 4;
            D_Idx : constant Natural := P * 2;
            Y0    : constant Unsigned_8 := Src (S_Idx);
            U     : constant Unsigned_8 := Src (S_Idx + 1);
            Y1    : constant Unsigned_8 := Src (S_Idx + 2);
            V     : constant Unsigned_8 := Src (S_Idx + 3);
         begin
            Dst (D_Idx)     := YUV_To_ARGB (Y0, U, V);
            Dst (D_Idx + 1) := YUV_To_ARGB (Y1, U, V);
         end;
      end loop;
   end Convert_YUY2_To_ARGB;

   procedure Convert_NV12_To_ARGB
     (Src    : Byte_Array;
      Width  : Active_Width;
      Height : Active_Height;
      Dst    : out Pixel_Buffer)
   is
      W        : constant Natural := Natural (Width);
      H        : constant Natural := Natural (Height);
      UV_Start : constant Natural := W * H;
      Half_H   : constant Natural := H / 2;
      Half_W   : constant Natural := W / 2;
   begin
      Dst := [others => Make_ARGB (0, 0, 0)];
      pragma Assert (H = Half_H * 2);
      pragma Assert (W = Half_W * 2);
      pragma Assert (UV_Start + Half_H * W <= Src'Length);
      for Row in 0 .. H - 1 loop
         declare
            Y_Row    : constant Natural := Row * W;
            Row_Half : constant Natural := Row / 2;
            UV_Row   : constant Natural := UV_Start + Row_Half * W;
         begin
            pragma Assert (Row_Half < Half_H);
            for Col in 0 .. W - 1 loop
               declare
                  Col_Half : constant Natural := Col / 2;
                  UV_Off   : constant Natural := UV_Row + Col_Half * 2;
                  Y_Val    : constant Unsigned_8 := Src (Y_Row + Col);
                  U_Val    : Unsigned_8;
                  V_Val    : Unsigned_8;
               begin
                  pragma Assert (Col_Half < Half_W);
                  pragma Assert (Col_Half * 2 + 1 < W);
                  U_Val := Src (UV_Off);
                  V_Val := Src (UV_Off + 1);
                  Dst (Y_Row + Col) := YUV_To_ARGB (Y_Val, U_Val, V_Val);
               end;
            end loop;
         end;
      end loop;
   end Convert_NV12_To_ARGB;

end UVC_Pixel_Convert;
