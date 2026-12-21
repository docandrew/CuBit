--  Hosted prototype. Keep one field per distinct active silhouette and size.
with CuBit.UI.Icons;
package CuBit.UI.Reference_Effects is
   type Kind is (None, Outline, Aura, Shadow);
   type Style is record
      Mode : Kind := None;
      Ink : Color := 16#00E6FF#;
      Opacity : Unsigned_8 := 255;
   end record;
   type Mask is limited private;
   --  Snapshot a warm icon cache. Prepare again when its alpha or edge changes.
   procedure Prepare (M : out Mask; Obj : Icons.Icon_Object)
     with Pre => Obj.Loaded and then not Obj.Dirty
        and then Obj.Cached_Edge in 1 .. Obj.Max_Edge;
   --  Origin is the actual top left of the icon square. Draw before Draw_Icon.
   procedure Draw (C : Canvas; X, Y : Natural; M : Mask; Effect : Style);
   function Padding (Edge : Icons.Cache_Edge; Mode : Kind) return Natural;
   --  Local pixel coordinates. Neither the effect nor the badge is clickable.
   function Hit (Obj : Icons.Icon_Object; X, Y : Integer) return Boolean;
private
   Border : constant := 13;
   Last : constant := 2 * Border + Icons.Cache_Edge'Last - 1;
   type Grid is array (0 .. Last, 0 .. Last) of Unsigned_8;
   type Mask is limited record
      Edge : Natural := 0;
      D : Grid;
   end record;
end CuBit.UI.Reference_Effects;
