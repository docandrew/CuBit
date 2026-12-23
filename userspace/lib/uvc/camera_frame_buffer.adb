------------------------------------------------------------------------------
--  CuBit Pure-SPARK Shared Double-Buffered Camera Frame Buffer Body
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;

package body Camera_Frame_Buffer with
   SPARK_Mode => On
is
   function Load_Acquire_U32 (Target : Unsigned_32) return Unsigned_32
   with Inline, Global => null;

   procedure Store_Release_U32 (Target : out Unsigned_32; Value : Unsigned_32)
   with Inline, Global => null, Post => Target = Value;

   function Load_Acquire_U32 (Target : Unsigned_32) return Unsigned_32
   with SPARK_Mode => Off
   is
      Atom : Unsigned_32 with Import, Address => Target'Address, Atomic;
      Res  : constant Unsigned_32 := Atom;
   begin
      System.Machine_Code.Asm ("", Volatile => True, Clobber => "memory");
      return Res;
   end Load_Acquire_U32;

   procedure Store_Release_U32 (Target : out Unsigned_32; Value : Unsigned_32)
   with SPARK_Mode => Off
   is
      Atom : Unsigned_32 with Import, Address => Target'Address, Atomic;
   begin
      System.Machine_Code.Asm ("", Volatile => True, Clobber => "memory");
      Atom := Value;
   end Store_Release_U32;

   procedure Initialize
     (Header     : out Frame_Header;
      Generation : Unsigned_32)
   is
   begin
      Header :=
        (Magic       => Buffer_Magic,
         Version     => Buffer_Version,
         Active_Slot => 0,
         Sequence    => 0,
         Flags       => Flag_Active,
         Generation  => Generation,
         Meta_0      => (others => <>),
         Meta_1      => (others => <>));
   end Initialize;

   function Next_Write_Slot (Buf : Shared_Buffer) return Slot_Index is
      Cur : constant Unsigned_32 := Load_Acquire_U32 (Buf.Header.Active_Slot);
   begin
      if Cur = 0 then
         return 1;
      else
         return 0;
      end if;
   end Next_Write_Slot;

   procedure Publish_Slot
     (Buf          : in out Shared_Buffer;
      Slot         : Slot_Index;
      Width        : Active_Width;
      Height       : Active_Height;
      Format       : Pixel_Format;
      Timestamp_Us : Unsigned_64;
      Seq          : Unsigned_64)
   is
      Meta : constant Frame_Slot_Meta :=
        (Sequence     => Seq,
         Timestamp_Us => Timestamp_Us,
         Width        => Unsigned_32 (Width),
         Height       => Unsigned_32 (Height),
         Format       => Unsigned_32 (Pixel_Format'Enum_Rep (Format)),
         Reserved     => 0);
   begin
      if Slot = 0 then
         Buf.Header.Meta_0 := Meta;
      else
         Buf.Header.Meta_1 := Meta;
      end if;
      Store_Release_U32 (Buf.Header.Active_Slot, Unsigned_32 (Slot));
      Store_Release_U32 (Buf.Header.Sequence, Unsigned_32 (Seq and 16#FFFF_FFFF#));
   end Publish_Slot;

   procedure Mark_Camera_Gone (Buf : in out Shared_Buffer) is
      Cur : constant Unsigned_32 := Load_Acquire_U32 (Buf.Header.Flags);
   begin
      Store_Release_U32 (Buf.Header.Flags, Cur or Flag_Camera_Gone);
   end Mark_Camera_Gone;

   function Decode_Format (Raw : Unsigned_32) return Pixel_Format is
     (case Raw is
         when 1      => Format_YUY2,
         when 2      => Format_NV12,
         when 3      => Format_MJPEG,
         when others => Format_Unknown);

   procedure Read_Published
     (Buf  : Shared_Buffer;
      View : out Published_View)
   is
      Seq_Low : constant Unsigned_32 := Load_Acquire_U32 (Buf.Header.Sequence);
      Raw_Sl  : constant Unsigned_32 := Load_Acquire_U32 (Buf.Header.Active_Slot);
      Fl      : constant Unsigned_32 := Load_Acquire_U32 (Buf.Header.Flags);
      Sl      : constant Slot_Index := (if Raw_Sl = 1 then 1 else 0);
      Meta    : Frame_Slot_Meta;
   begin
      View := (others => <>);
      View.Camera_Gone := (Fl and Flag_Camera_Gone) /= 0;
      if Buf.Header.Magic /= Buffer_Magic
        or else Buf.Header.Version /= Buffer_Version
        or else Seq_Low = 0
      then
         return;
      end if;

      Meta := (if Sl = 0 then Buf.Header.Meta_0 else Buf.Header.Meta_1);
      if Meta.Width in 1 .. Unsigned_32 (Max_Width)
        and then Meta.Height in 1 .. Unsigned_32 (Max_Height)
      then
         View.Valid := True;
         View.Slot := Sl;
         View.Sequence := Meta.Sequence;
         View.Timestamp_Us := Meta.Timestamp_Us;
         View.Width := Frame_Width (Meta.Width);
         View.Height := Frame_Height (Meta.Height);
         View.Format := Decode_Format (Meta.Format);
      end if;
   end Read_Published;

end Camera_Frame_Buffer;
