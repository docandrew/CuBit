------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Native CVIF (CuBit.UI.Vector_Icons) weather icons and live-rotated
--  aviation wind compass vector renderer with static bitmap caching.
--
--  @description
--  Uses CuBit's 4x4 supersampled pure-integer CVIF vector rasterizer to
--  render crisp, silhouette-outlined weather artwork and a dynamic wind
--  direction compass for any wind heading (0..359 deg) and flight category.
--  The toolkit caches each raster at its actual on-screen size.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Vector_Icons;
with Weather_Model;

package Weather_Icons is
   Icon_Edge    : constant Positive := 64;
   Mini_Edge    : constant Positive := 20;
   Compass_Edge : constant Positive := 64;

   subtype Hero_Bitmap is CuBit.UI.ARGB_Bitmap (0 .. Icon_Edge - 1, 0 .. Icon_Edge - 1);
   package VI renames CuBit.UI.Vector_Icons;
   type Mini_Cache_Array is array (Weather_Model.Condition_Kind) of
     VI.Raster_Cache (VI.Cache_Size (Mini_Edge));

   type Icon_Cache is record
      Cached_Cond : Weather_Model.Condition_Kind := Weather_Model.Cond_Clear;
      Hero        : VI.Raster_Cache (VI.Cache_Size (Icon_Edge));
      Mini        : Mini_Cache_Array;
      Cached_Deg  : Natural := 0;
      Cached_Cat  : Weather_Model.Flight_Category := Weather_Model.Cat_VFR;
      Compass     : VI.Raster_Cache (VI.Cache_Size (Compass_Edge));
   end record;

   --  Rasterize any condition at an arbitrary edge <= 128.
   procedure Rasterize_Condition
     (Cond   : Weather_Model.Condition_Kind;
      Edge   : Positive;
      Pixels : out CuBit.UI.ARGB_Bitmap)
     with Pre => Edge <= 128
       and then Pixels'First (1) = 0 and then Pixels'Last (1) = Edge - 1
       and then Pixels'First (2) = 0 and then Pixels'Last (2) = Edge - 1;

   --  Rasterize an aviation wind compass with live arrow pointing FROM
   --  Wind_Deg (standard meteorological/aviation wind barb/arrow convention)
   --  and status bezel tinted by Flight_Category.
   procedure Rasterize_Wind_Compass
     (Wind_Deg : Natural;
      Cat      : Weather_Model.Flight_Category;
      Edge     : Positive;
      Pixels   : out CuBit.UI.ARGB_Bitmap)
     with Pre => Edge <= 128
       and then Pixels'First (1) = 0 and then Pixels'Last (1) = Edge - 1
       and then Pixels'First (2) = 0 and then Pixels'Last (2) = Edge - 1;

   --  Draw the cached 64-unit hero weather icon at (X, Y).
   procedure Draw_Hero_Condition
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Cond  : Weather_Model.Condition_Kind);

   --  Draw cached 20-unit CVIF weather icon for 7-day forecast table rows.
   procedure Draw_Mini_Condition
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Cond  : Weather_Model.Condition_Kind);

   --  Draw the cached 64-unit wind compass at (X, Y).
   procedure Draw_Wind_Compass
     (C        : CuBit.UI.Canvas;
      Cache    : in out Icon_Cache;
      X, Y     : Natural;
      Wind_Deg : Natural;
      Cat      : Weather_Model.Flight_Category);

   --  Expose raw CVIF command count for testing/inspection.
   function Command_Count (Cond : Weather_Model.Condition_Kind) return Positive;
end Weather_Icons;
