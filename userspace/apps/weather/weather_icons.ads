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
--  Caches the rasterized 64x64 ARGB_Bitmaps so per-frame UI rendering only
--  blits cached pixels (~15 us) instead of re-rasterizing every frame.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI;
with Weather_Model;

package Weather_Icons is
   Icon_Edge    : constant Positive := 64;
   Mini_Edge    : constant Positive := 20;
   Compass_Edge : constant Positive := 64;

   subtype Hero_Bitmap is CuBit.UI.ARGB_Bitmap (0 .. Icon_Edge - 1, 0 .. Icon_Edge - 1);
   subtype Mini_Bitmap is CuBit.UI.ARGB_Bitmap (0 .. Mini_Edge - 1, 0 .. Mini_Edge - 1);
   subtype Compass_Bitmap is CuBit.UI.ARGB_Bitmap (0 .. Compass_Edge - 1, 0 .. Compass_Edge - 1);

   type Mini_Ready_Array is array (Weather_Model.Condition_Kind) of Boolean;
   type Mini_Cache_Array is array (Weather_Model.Condition_Kind) of Mini_Bitmap;

   type Icon_Cache is record
      Has_Cond     : Boolean := False;
      Cached_Cond  : Weather_Model.Condition_Kind := Weather_Model.Cond_Clear;
      Cond_Pixels  : Hero_Bitmap := [others => [others => 0]];

      Has_Mini     : Mini_Ready_Array := [others => False];
      Mini_Pixels  : Mini_Cache_Array := [others => [others => [others => 0]]];

      Has_Compass  : Boolean := False;
      Cached_Deg   : Natural := 0;
      Cached_Cat   : Weather_Model.Flight_Category := Weather_Model.Cat_VFR;
      Compass_Pix  : Compass_Bitmap := [others => [others => 0]];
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

   --  Draw cached 64x64 hero weather icon at (X, Y), re-rasterizing only on
   --  condition change.
   procedure Draw_Hero_Condition
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Cond  : Weather_Model.Condition_Kind);

   --  Draw cached 20x20 CVIF weather icon for 7-day forecast table rows.
   procedure Draw_Mini_Condition
     (C     : CuBit.UI.Canvas;
      Cache : in out Icon_Cache;
      X, Y  : Natural;
      Cond  : Weather_Model.Condition_Kind);

   --  Draw cached 64x64 aviation wind compass at (X, Y), re-rasterizing only
   --  when heading or flight category changes.
   procedure Draw_Wind_Compass
     (C        : CuBit.UI.Canvas;
      Cache    : in out Icon_Cache;
      X, Y     : Natural;
      Wind_Deg : Natural;
      Cat      : Weather_Model.Flight_Category);

   --  Expose raw CVIF command count for testing/inspection.
   function Command_Count (Cond : Weather_Model.Condition_Kind) return Positive;
end Weather_Icons;
