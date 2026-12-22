------------------------------------------------------------------------------
--  CuBit Pure-SPARK Shared Double-Buffered Camera Frame Buffer
--
--  Zero-tear ping-pong CAP_MEMORY frame delivery from camera.svc to camera.app
--  (or any authorized client declaring (service "camera" "camera")).
--  Supports up to 640x480 0xAARRGGBB frames per slot (2 slots = 601 pages).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with UVC_Types; use UVC_Types;

package Camera_Frame_Buffer with
   SPARK_Mode => On
is
   Buffer_Magic   : constant Unsigned_32 := 16#4341_4D46#;  --  "CAMF"
   Buffer_Version : constant Unsigned_32 := 1;

   Max_Width  : constant Active_Width  := 640;
   Max_Height : constant Active_Height := 480;
   Max_Pixels : constant Positive := Natural (Max_Width) * Natural (Max_Height);

   subtype Slot_Index is Natural range 0 .. 1;
   subtype Slot_Pixel_Array is Pixel_Buffer (0 .. Max_Pixels - 1);

   Flag_Active      : constant Unsigned_32 := 2 ** 0;
   Flag_Camera_Gone : constant Unsigned_32 := 2 ** 1;

   type Frame_Slot_Meta is record
      Sequence     : Unsigned_64 := 0;
      Timestamp_Us : Unsigned_64 := 0;
      Width        : Unsigned_32 := 0;
      Height       : Unsigned_32 := 0;
      Format       : Unsigned_32 := 0;
      Reserved     : Unsigned_32 := 0;
   end record
     with Convention => C, Size => 32 * 8;

   type Frame_Header is record
      Magic       : Unsigned_32 := 0;
      Version     : Unsigned_32 := 0;
      Active_Slot : Unsigned_32 := 0;
      Sequence    : Unsigned_32 := 0;
      Flags       : Unsigned_32 := 0;
      Generation  : Unsigned_32 := 0;
      Meta_0      : Frame_Slot_Meta;
      Meta_1      : Frame_Slot_Meta;
   end record
     with Convention => C;

   type Header_Padding is array (1 .. 4096 - Frame_Header'Size / 8) of Unsigned_8
     with Convention => C;

   type Shared_Buffer is record
      Header : Frame_Header;
      Pad    : Header_Padding;
      Slot_0 : Slot_Pixel_Array;
      Slot_1 : Slot_Pixel_Array;
   end record
     with Convention => C;

   --  4096 B header + 2 * (640 * 480 * 4 B = 1,228,800 B) = 2,461,696 B = 601 pages.
   Buffer_Pages : constant := 601;
   Buffer_Bytes : constant := Buffer_Pages * 4_096;
   pragma Compile_Time_Error
     (Shared_Buffer'Size / 8 > Buffer_Bytes,
      "Camera_Frame_Buffer.Shared_Buffer must fit within Buffer_Pages");

   procedure Initialize
     (Header     : out Frame_Header;
      Generation : Unsigned_32)
   with Post =>
     Header.Magic = Buffer_Magic
     and then Header.Version = Buffer_Version
     and then Header.Active_Slot = 0
     and then Header.Sequence = 0
     and then Header.Flags = Flag_Active
     and then Header.Generation = Generation;

   --  Return the back slot index (opposite of currently published Active_Slot)
   --  for camera.svc to write into without tearing the reader's frame.
   function Next_Write_Slot (Buf : Shared_Buffer) return Slot_Index;

   --  Publish a freshly written slot with release semantics so camera.app sees
   --  the completed pixels and metadata atomically.
   procedure Publish_Slot
     (Buf          : in out Shared_Buffer;
      Slot         : Slot_Index;
      Width        : Active_Width;
      Height       : Active_Height;
      Format       : Pixel_Format;
      Timestamp_Us : Unsigned_64;
      Seq          : Unsigned_64)
   with Pre => Width <= Max_Width and then Height <= Max_Height;

   procedure Mark_Camera_Gone (Buf : in out Shared_Buffer);

   --  Consumer-side acquire snapshot of the latest published frame metadata.
   type Published_View is record
      Valid        : Boolean := False;
      Camera_Gone  : Boolean := False;
      Slot         : Slot_Index := 0;
      Sequence     : Unsigned_64 := 0;
      Timestamp_Us : Unsigned_64 := 0;
      Width        : Frame_Width := 0;
      Height       : Frame_Height := 0;
      Format       : Pixel_Format := Format_Unknown;
   end record;

   procedure Read_Published
     (Buf  : Shared_Buffer;
      View : out Published_View)
   with Post =>
     (if View.Valid then
        View.Width in 1 .. Max_Width
        and then View.Height in 1 .. Max_Height);

end Camera_Frame_Buffer;
