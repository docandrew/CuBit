------------------------------------------------------------------------------
--  CuBit Pure-SPARK Integer BT.601 YUY2 & NV12 -> ARGB8888 Pixel Conversion
--
--  Exact fixed-point integer conversion (no floating point, zero heap,
--  fully proved bounds and overflow freedom at GNATprove Level 2).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with UVC_Types; use UVC_Types;

package UVC_Pixel_Convert with
   SPARK_Mode => On,
   Pure
is
   --  Convert a single studio-swing BT.601 (Y, U, V) triple to opaque 0xFFRRGGBB.
   function YUV_To_ARGB (Y, U, V : Unsigned_8) return Pixel_ARGB;

   --  Convert a YUY2 (Y0 U0 Y1 V0 packed 4:2:2) buffer into 0xFFRRGGBB pixels.
   --  Width must be even (2 pixels per 4-byte macro-pixel).
   procedure Convert_YUY2_To_ARGB
     (Src    : Byte_Array;
      Width  : Active_Width;
      Height : Active_Height;
      Dst    : out Pixel_Buffer)
   with Pre =>
     (Natural (Width) mod 2) = 0
     and then Src'First = 0
     and then Dst'First = 0
     and then Src'Length >= Natural (Width) * Natural (Height) * 2
     and then Dst'Length >= Natural (Width) * Natural (Height);

   --  Convert an NV12 (planar Y followed by interleaved UV 4:2:0) buffer into
   --  0xFFRRGGBB pixels. Width and Height must be even.
   procedure Convert_NV12_To_ARGB
     (Src    : Byte_Array;
      Width  : Active_Width;
      Height : Active_Height;
      Dst    : out Pixel_Buffer)
   with Pre =>
     (Natural (Width) mod 2) = 0
     and then (Natural (Height) mod 2) = 0
     and then Src'First = 0
     and then Dst'First = 0
     and then Src'Length >= Natural (Width) * Natural (Height)
                            + (Natural (Width) * Natural (Height)) / 2
     and then Dst'Length >= Natural (Width) * Natural (Height);

end UVC_Pixel_Convert;
