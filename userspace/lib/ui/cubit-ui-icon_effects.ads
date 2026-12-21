--  One caller-owned mask supports every effect on the same silhouette.
--  Paint and Draw_Icon refresh the mask as needed. Draw alone uses a snapshot.
with CuBit.UI.Icon_Ribbons;
with CuBit.UI.Icons;
with CuBit.UI.Icon_Badges;
package CuBit.UI.Icon_Effects is
   type Kind is (None, Outline, Aura, Shadow);
   type Style is record
      Mode : Kind := None;
      Ink : Color := 16#00E6FF#;
      Opacity : Unsigned_8 := 255;
   end record;
   No_Effect : constant Style := (others => <>);
   type Mask is limited private;
   function Build_Count (M : Mask) return Natural;
   --  Use the bitmap overload for pre-rasterized atlas entries.
   procedure Ensure (M : in out Mask; Image : ARGB_Bitmap; Edge : Icons.Cache_Edge)
     with Pre => Image'Length (1) >= Edge and then Image'Length (2) >= Edge;
   --  Explicitly rebuild a snapshot of a warm icon cache.
   procedure Prepare (M : in out Mask; Obj : Icons.Icon_Object)
     with Pre => Obj.Loaded and then not Obj.Dirty
        and then Obj.Cached_Edge in 1 .. Obj.Max_Edge;
   --  Origin is the actual top left of the icon square. Draw before Draw_Icon.
   procedure Draw (C : Canvas; X, Y : Natural; M : Mask; Effect : Style);
   --  Straight-alpha equivalent of Draw for transparent Alpha_Straight layers
   --  (writes true Porter-Duff Src OVER Dst straight alpha 0..255 with no black halo).
   procedure Draw_Straight_Alpha
     (C      : Canvas;
      X, Y   : Natural;
      M      : Mask;
      Effect : Style;
      Scale  : Unsigned_8 := 255);
   --  Draw a warm, enabled icon at its cached size. The caller reserves
   --  Extra_Width for any compact side label.
   procedure Paint
     (C : Canvas; X, Y : Natural; Obj : in out Icons.Icon_Object; M : in out Mask;
      Effect : Style; Badge : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Ribbon : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon)
     with Pre => Obj.Loaded and then not Obj.Dirty
        and then Obj.Cached_Edge in 1 .. Obj.Max_Edge;
   --  Cold or warm object, centred like Icons.Draw_Icon. Reserve Padding
   --  outside Bounds for the effect. The canvas clip still applies.
   procedure Draw_Icon
     (C : Canvas; Bounds : Rect; Obj : in out Icons.Icon_Object; M : in out Mask;
      Effect : Style; Badge : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Ribbon : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon;
      Use_Tint : Boolean := False; Tint : Color := 0)
     with Pre => Natural'Min (Bounds.w, Bounds.h) <= 2 * Obj.Max_Edge
        or else Obj.Max_Edge = Icons.Cache_Edge'Last;
   function Padding (Edge : Icons.Cache_Edge; Mode : Kind) return Natural;
   --  Local pixel coordinates. Neither the effect nor the badge is clickable.
   function Hit (Obj : Icons.Icon_Object; X, Y : Integer) return Boolean;
private
   Border : constant := 13;
   Last : constant := 2 * Border + Icons.Cache_Edge'Last - 1;
   type Grid is array (0 .. Last, 0 .. Last) of Unsigned_8;
   --  Keep short spans for the visible fringe. A complex row can always
   --  fall back to a full scan, regardless of the icon's topology.
   type Span is record
      Lo, Hi : Unsigned_8;
   end record;
   type Spans is array (1 .. 6) of Span;
   type Scan is record
      Count : Natural range 0 .. Spans'Last;
      Runs : Spans;
   end record;
   type Rows is array (Boolean, 0 .. Last) of Scan;
   type Alpha_Map is array (Icons.Cache_Edge, Icons.Cache_Edge) of Unsigned_8;
   type Mask is limited record
      Builds : Natural := 0;
      Source : Alpha_Map;
      Visible : Rows;
      Edge : Natural := 0;
      D : Grid;
   end record;
   function Build_Count (M : Mask) return Natural is (M.Builds);
end CuBit.UI.Icon_Effects;
