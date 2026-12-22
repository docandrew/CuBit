------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Live adornments drawn after a cached icon or a status glyph. All sizes
--  are logical pixels, independent of the selected CVIF raster density.
------------------------------------------------------------------------------
package CuBit.UI.Icon_Badges is
   type Kind is (None, Count, Percentage, Symbol, Dot, Reading);
   type Anchor is (Top_Left, Top_Right, Bottom_Left, Bottom_Right, Center);
   type Compact_Mode is (Beside, Omit, Pill);
   subtype Percent is Natural range 0 .. 100;
   subtype Count_Limit is Positive range 1 .. 99;
   subtype Reading_Length is Natural range 0 .. 8;
   subtype Reading_Text is String (1 .. 8);
   type Badge (Form : Kind := None) is record
      Position : Anchor := Top_Right;
      Fill     : Color := 16#D51A36#;
      Ink      : Color := 16#FFFFFF#;
      case Form is
         when Count =>
            Value : Natural := 0;
            Limit : Count_Limit := 99;
         when Percentage =>
            Level   : Percent := 0;
            Known   : Boolean := True;
            Compact : Compact_Mode := Beside;
            Side_Ink : Color := 16#192531#;
         when Symbol =>
            Mark : Character range '!' .. '~' := '!';
         when Reading =>
            Text         : Reading_Text   := [others => ' '];
            Length       : Reading_Length := 0;
            Reading_Ink  : Color          := 16#192531#;
         when Dot | None => null;
      end case;
   end record;

   No_Badge : constant Badge := (Form => None, others => <>);
   Large_Edge : constant := 48;

   --  Build a Reading badge showing up to 8 printable ASCII chars beside the icon.
   function Make_Reading (Text : String; Ink : Color := 16#192531#) return Badge;

   --  Zero counts disappear. Compact counts cap at 9+, large ones at
   --  99+, subject to Limit. Unknown percentages never masquerade as 0%.
   function Label (Item : Badge; Edge : Natural) return String;

   --  Reserve this many pixels after the square, also for hit testing.
   --  Compact percentages use a stable slot or stay hidden (e.g. Wi-Fi).
   function Extra_Width (Item : Badge; Edge : Natural) return Natural;

   --  Paint after the base image. Reserve Extra_Width on the right. Redraw
   --  the background and base when replacing/removing a previous badge.
   procedure Draw (C : Canvas; Icon : Rect; Item : Badge);
   --  Retain one badge per independent indicator. The destination surface,
   --  clip and screen position are never part of the stored artwork.
   type Cache is tagged private;
   procedure Draw (C : Canvas; Icon : Rect; Item : Badge; Store : in out Cache);
   function Raster_Count (Store : Cache) return Natural;
private
   type Cache is tagged record
      Key : Badge := No_Badge;
      Width, Height : Natural := 0;
      Box : Rect;
      Side, Lettered : Boolean := False;
      Builds : Natural := 0;
      X, Y : Natural := 0;
      Run : Short_Run;
      Ink : Color := 0;
      Face : Text_Face := Interface_Face;
      Size : Text_Size := Body_Size;
      Pill : ARGB_Bitmap (0 .. 23, 0 .. 63);
   end record;
   function Raster_Count (Store : Cache) return Natural is (Store.Builds);
end CuBit.UI.Icon_Badges;
