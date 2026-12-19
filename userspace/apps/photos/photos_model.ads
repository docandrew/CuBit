------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Folder-at-a-time Photo & Media Viewer model (photos.app, APP-010.7) built
--  on CuBit.Image (APP-010.6): Grid preview, single-photo stage with 3-slot
--  neighbor prefetch (Prev / Current / Next), instant filename/EXIF/tag search
--  (ready for ML-001.5 object tagging), lossless 90-degree rotation, and
--  lossless PNG export.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Image;

package Photos_Model is
   package Img renames CuBit.Image;

   Max_Photos  : constant Positive := 32;
   Max_Img_W   : constant Positive := 640;
   Max_Img_H   : constant Positive := 400;
   Max_Img_Px  : constant Positive := Max_Img_W * Max_Img_H;

   Thumb_W     : constant Positive := 144;
   Thumb_H     : constant Positive := 90;
   Thumb_Px    : constant Positive := Thumb_W * Thumb_H;

   type View_Mode is (Mode_Photo, Mode_Grid);
   type Zoom_Mode is (Zoom_Fit, Zoom_100, Zoom_200);
   type Sort_Mode is (Sort_Newest, Sort_Oldest, Sort_Name, Sort_Size);
   type Media_Kind is (Kind_Photo, Kind_Video);

   type Pix_Buf_Access is access Img.Pixel_Buffer (0 .. Max_Img_Px - 1);
   type Thumb_Buf is array (0 .. Thumb_Px - 1) of Unsigned_32;
   type Thumb_Buf_Access is access Thumb_Buf;

   type Photo_Entry is record
      Active      : Boolean := False;
      Id          : Natural := 0;
      Kind        : Media_Kind := Kind_Photo;
      Filename    : Img.Text_64;
      Format      : Img.Image_Format := Img.Fmt_JPEG;
      Orig_W      : Natural := 0;
      Orig_H      : Natural := 0;
      File_Bytes  : Natural := 0;
      Duration_S  : Natural := 0; -- >0 for video items
      EXIF        : Img.EXIF_Metadata;
      Tags        : Img.Text_64;  -- searchable scene/object tags (manual or ML-001.5)
      Scene_Kind  : Natural := 0; -- 1..8 procedural demo scene (0 = real decoded image)
      Thumb       : Thumb_Buf_Access := null;
      Thumb_Ready : Boolean := False;
      Rot_Quarter : Natural range 0 .. 3 := 0; -- 0, 90, 180, 270 CW
   end record;

   type Photo_Array is array (1 .. Max_Photos) of Photo_Entry;
   type Index_Array is array (1 .. Max_Photos) of Natural;

   --  3-slot decoded full-resolution cache (Prev / Current / Next) so Left/Right
   --  swiping through a folder is completely instantaneous (0 ms decode wait).
   type Cache_Slot is record
      Photo_Idx : Natural := 0;
      Rot_State : Natural range 0 .. 3 := 0;
      W, H      : Natural := 0;
      Pixels    : Pix_Buf_Access := null;
   end record;
   type Cache_Array is array (1 .. 3) of Cache_Slot;

   type Model_State is record
      Folder_Path    : Img.Text_64;
      Photos         : Photo_Array;
      Total_Count    : Natural := 0;

      --  Live filtered view (updated instantaneously on search query edit)
      Search_Query   : Img.Text_64;
      Visible        : Index_Array := [others => 0];
      Visible_Count  : Natural := 0;
      Selected_Pos   : Natural := 0; -- 1 .. Visible_Count (0 if none)

      Mode           : View_Mode := Mode_Photo;
      Zoom           : Zoom_Mode := Zoom_Fit;
      Sort           : Sort_Mode := Sort_Newest;
      Pan_X          : Integer := 0;
      Pan_Y          : Integer := 0;
      Show_Inspector : Boolean := True;
      Slideshow_On   : Boolean := False;

      --  3-slot neighbor prefetch cache (1=Prev, 2=Current, 3=Next)
      Cache          : Cache_Array;
      Cur_Slot       : Positive range 1 .. 3 := 2;

      Wallpaper_Set  : Img.Text_64;
      Revision       : Natural := 1;
   end record;

   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True);

   --  Decode real PNG/JPEG/BMP/QOI/PPM bytes via CuBit.Image into the folder
   --  and generate a bilinear thumbnail automatically.
   procedure Add_Decoded_Image
     (M        : in out Model_State;
      Filename : String;
      Data     : Img.Byte_Array;
      Tags     : String;
      OK       : out Boolean);

   --  Instant case-insensitive filter across filename, EXIF camera/lens/date
   --  (including date ranges 'YYYY-MM-DD..YYYY-MM-DD', 'after:...', 'before:...'),
   --  and object/scene tags, sorted by M.Sort.
   procedure Set_Search (M : in out Model_State; Query : String);
   procedure Set_Sort (M : in out Model_State; Mode : Sort_Mode);
   function Sort_Label (Mode : Sort_Mode) return String;

   --  Instant navigation + neighbor prefetch refresh.
   procedure Select_Visible (M : in out Model_State; Pos : Positive);
   procedure Step_Next (M : in out Model_State);
   procedure Step_Prev (M : in out Model_State);

   --  Lossless 90-degree rotation of the active photo.
   procedure Rotate_Active (M : in out Model_State; Clockwise : Boolean);

   --  Export active decoded photo as lossless PNG via CuBit.Image.Encode_PNG.
   procedure Export_Active_PNG
     (M       : Model_State;
      Out_Buf : out Img.Byte_Array;
      Out_Len : out Natural;
      Status  : out Img.Decode_Status);

   --  Accessors for active photo and decoded pixel buffer.
   function Has_Selection (M : Model_State) return Boolean is
     (M.Selected_Pos >= 1 and then M.Selected_Pos <= M.Visible_Count);

   function Active_Index (M : Model_State) return Natural is
     (if Has_Selection (M) then M.Visible (M.Selected_Pos) else 0);

   function Prefetched_Neighbors (M : Model_State) return Natural;

   function Format_Size (Bytes : Natural) return String;
end Photos_Model;
