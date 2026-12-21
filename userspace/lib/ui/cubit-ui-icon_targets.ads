with CuBit.CVIF;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icons;

--  Keep layout and adaptive badge policy in logical units. The artwork,
--  ribbon and effect mask share a square measured in framebuffer pixels.
private package CuBit.UI.Icon_Targets is
   type Target is record
      Surface : Canvas;
      Square, Logical : Rect;
      Show_Badge : Boolean := False;
   end record;

   function Resolve
     (C : Canvas; Bounds : Rect; Badge : Icon_Badges.Badge;
      Limit : Positive := CuBit.CVIF.Max_Render_Edge) return Target;

   --  Share the exact raster between normal and decorated drawing. A
   --  generic underlay lets effects read its alpha without a second copy.
   generic
      with procedure Underlay (Image : ARGB_Bitmap) is null;
   procedure Draw_Dense
     (T : Target; Obj : in out Icons.Icon_Object; Enabled, Use_Tint : Boolean; Tint : Color)
     with Pre => T.Square.w > Obj.Max_Edge and then T.Square.w <= 2 * Obj.Max_Edge
       and then T.Square.w <= CuBit.CVIF.Max_Render_Edge;
end CuBit.UI.Icon_Targets;
