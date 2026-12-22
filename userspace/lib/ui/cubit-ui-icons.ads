------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Ergonomic CuBit.UI Icon object & beveled icon widgets backed by CVIF v1
--
--  @description
--  Provides zero-heap cached CVIF vector icon objects (Icon_Object) that
--  automatically re-rasterize only when their target pixel edge or theme tint
--  changes, plus themed 3D beveled Icon_View and Icon_Button widgets matching
--  CuBit.UI.Widgets (hover/pressed/active states, focus rings, raised keycaps,
--  and keyboard navigation).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF;
with CuBit.CVIF.Codec;
with CuBit.Keys;
with CuBit.UI.Controls;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Ribbons;
with CuBit.UI.Keycaps;
with CuBit.UI.State;

package CuBit.UI.Icons is
   --  Legacy Bluecurve stock icons at 16/32 px (retained for existing apps).
   type Icon is
     (Go_Back, Go_Forward, Go_Up, Refresh, New_Folder, Copy, Move, Delete, Search, Bookmarks, Home, Drawer,
      New_Tab, Columns, Properties, Add_Pane, Close, Paste, Rename, History, Folder, File, Drive, Image_File,
      Document_File, Archive_File, Program_File, Trash, Network, Recent, Favorites, Home_Folder,
      Stop, Add);

   ICON_SIZE : constant := 16;

   procedure Draw (c : Canvas; x, y : Natural; Item : Icon; Enabled : Boolean := True);

   procedure Draw_Tool_Button
     (c : Canvas; Bounds : Rect; Colors : Theme; Item : Icon; Enabled, Hot, Pressed : Boolean;
      Checked : Boolean := False);

   --  CVIF v1 cached vector icon object & 3D beveled icon widgets (docs/cvif.md).
   subtype Cache_Edge is Positive range 1 .. CuBit.CVIF.Max_Render_Edge;

   type Raster_Stats is record
      Base, Badge, Ribbon : Natural := 0;
   end record;

   --  Max_Edge is the logical size requested by the view. Keep the
   --  prepared bitmap and one scaled bitmap through 2x, capped at 128 px.
   --  The variant reserves only the storage for this size class.
   type Icon_Object (Max_Edge : Cache_Edge := 32) is record
      Loaded          : Boolean                 := False;
      Program         : CuBit.CVIF.Icon_Program := CuBit.CVIF.Empty_Program;
      Dirty           : Boolean                 := True;
      Cached_Edge     : Natural                 := 0;
      Cached_Use_Tint : Boolean                 := False;
      Cached_Tint     : Color                   := 0;
      Mark            : Icon_Badges.Cache;
      Legend          : Icon_Ribbons.Stamp (Max_Edge);
      Base_Builds : Natural := 0;
      Cache           : ARGB_Bitmap (1 .. Max_Edge, 1 .. Max_Edge) :=
        [others => [others => 0]];
      --  Last drawn square in local coordinates for silhouette hit tests.
      Hit_Edge : Natural := 0;
      Hit_Dense : Boolean := False;
      Dense_Edge : Natural := 0;
      Dense_Use_Tint : Boolean := False;
      Dense_Tint : Color := 0;
      case Max_Edge is
         when 1 .. 16 => Pixels_32 : ARGB_Bitmap (1 .. 32, 1 .. 32) := [others => [others => 0]];
         when 17 .. 24 => Pixels_48 : ARGB_Bitmap (1 .. 48, 1 .. 48) := [others => [others => 0]];
         when 25 .. 32 => Pixels_64 : ARGB_Bitmap (1 .. 64, 1 .. 64) := [others => [others => 0]];
         when 33 .. 40 => Pixels_80 : ARGB_Bitmap (1 .. 80, 1 .. 80) := [others => [others => 0]];
         when 41 .. 48 => Pixels_96 : ARGB_Bitmap (1 .. 96, 1 .. 96) := [others => [others => 0]];
         when 49 .. 127 => Pixels_128 : ARGB_Bitmap (1 .. 128, 1 .. 128) := [others => [others => 0]];
         when 128 => null;
      end case;
   end record;

   function Raster_Counts (Obj : Icon_Object) return Raster_Stats is
     ((Obj.Base_Builds, Icon_Badges.Raster_Count (Obj.Mark),
       Icon_Ribbons.Raster_Count (Obj.Legend)));

   --  Warm an exact-size bitmap without drawing into a temporary canvas.
   procedure Prepare
     (Obj : in out Icon_Object; Edge : Cache_Edge;
      Use_Tint : Boolean := False; Tint : Color := 0)
     with Pre => Obj.Loaded and then Edge <= Obj.Max_Edge;

   procedure Clear (Obj : out Icon_Object);

   procedure Invalidate (Obj : in out Icon_Object);

   function Is_Loaded (Obj : Icon_Object) return Boolean is (Obj.Loaded);

   procedure Load_Program
     (Obj     : out Icon_Object;
      Program : CuBit.CVIF.Icon_Program);

   procedure Load_Commands
     (Obj      : out Icon_Object;
      Commands : CuBit.CVIF.Command_Array;
      Ink      : Color   := CuBit.CVIF.Default_Ink;
      Tintable : Boolean := False)
     with Pre => Commands'Length <= CuBit.CVIF.Max_Commands;

   procedure Load_Bytes
     (Obj    : out Icon_Object;
      Bytes  : CuBit.CVIF.Codec.Byte_Array;
      Status : out CuBit.CVIF.Codec.Decode_Status)
     with Pre => Bytes'First = 0
            and then Bytes'Length <= CuBit.CVIF.Codec.Max_Pack_Bytes;

   procedure Load_From_Pack_Index
     (Obj        : out Icon_Object;
      Pack_Bytes : CuBit.CVIF.Codec.Byte_Array;
      Pack       : CuBit.CVIF.Codec.Pack_View;
      Index      : CuBit.CVIF.Codec.Pack_Icon_Index;
      Status     : out CuBit.CVIF.Codec.Decode_Status)
     with Pre => Pack_Bytes'First = 0
            and then CuBit.CVIF.Codec.Valid_Pack_View (Pack_Bytes, Pack)
            and then Index <= Pack.Icon_Count;

   procedure Load_From_Pack_Name
     (Obj        : out Icon_Object;
      Pack_Bytes : CuBit.CVIF.Codec.Byte_Array;
      Pack       : CuBit.CVIF.Codec.Pack_View;
      Name       : String;
      Found      : out Boolean;
      Status     : out CuBit.CVIF.Codec.Decode_Status)
     with Pre => Pack_Bytes'First = 0
            and then CuBit.CVIF.Codec.Valid_Pack_View (Pack_Bytes, Pack);

   procedure Load_From_Pack_Codepoint
     (Obj        : out Icon_Object;
      Pack_Bytes : CuBit.CVIF.Codec.Byte_Array;
      Pack       : CuBit.CVIF.Codec.Pack_View;
      Codepoint  : Unsigned_32;
      Found      : out Boolean;
      Status     : out CuBit.CVIF.Codec.Decode_Status)
     with Pre => Pack_Bytes'First = 0
            and then CuBit.CVIF.Codec.Valid_Pack_View (Pack_Bytes, Pack);

   --  Draw Obj centered in logical R at the canvas's physical density.
   --  Larger rasters beyond both caches are rendered on demand.
   --  Monochrome Tintable icons automatically adopt
   --  Tint when Use_Tint is True. A badge is painted after the cache blit.
   --  For a compact side label, supply R.w >= R.h + Extra_Width. Without
   --  room the base icon stays centred and the side label is omitted.
   procedure Draw_Icon
     (C        : Canvas;
      R        : Rect;
      Obj      : in out Icon_Object;
      Enabled  : Boolean := True;
      Use_Tint : Boolean := False;
      Tint     : Color   := 0;
      Badge    : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Ribbon   : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon);

   type Icon_Frame_Style is (Plain, Sunken_Well, Raised_Plaque);

   --  Themed icon display widget (plain, 3D sunken well, or 3D raised plaque).
   procedure Icon_View
     (C        : Canvas;
      Bounds   : Rect;
      Colors   : Theme;
      Obj      : in out Icon_Object;
      Style    : Icon_Frame_Style := Plain;
      Enabled  : Boolean          := True;
      Use_Tint : Boolean          := False;
      Tint     : Color            := 0);

   --  Minimum width for an Icon_Button showing icon + optional label + keycap.
   function Icon_Button_Width
     (Label     : String          := "";
      Icon_Size : Positive        := 16;
      Hint      : CuBit.Keys.Chord := CuBit.Keys.No_Chord) return Natural;

   --  Full 3D beveled CuBit widget button carrying a crisp cached CVIF icon,
   --  optional text label, optional active/toggle state, raised keycap hint,
   --  and keyboard focus ring.
   procedure Icon_Button
     (C        : Canvas;
      St       : in out CuBit.UI.State.UI_State;
      Controls : in out CuBit.UI.Controls.Control_Map;
      ID       : CuBit.UI.Controls.Control_ID;
      Bounds   : Rect;
      Damage   : Rect;
      Colors   : Theme;
      Obj      : in out Icon_Object;
      Result   : out Widget_Result;
      Label    : String              := "";
      Icon_Size : Positive           := 16;
      Active   : Boolean             := False;
      Enabled  : Boolean             := True;
      Quiet    : Boolean             := False;
      Use_Tint : Boolean             := True;
      Tint     : Color               := 0;
      Hint     : CuBit.Keys.Chord    := CuBit.Keys.No_Chord;
      Shade    : CuBit.UI.Keycaps.Tone := CuBit.UI.Keycaps.Neutral;
      Accessible_Name : String := "";
      Retained_Input : Boolean := False);
end CuBit.UI.Icons;
