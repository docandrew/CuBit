with CuBit.UI.Vector_Icons;
package body CuBit.UI.Icon_Targets is
   function Resolve
     (C : Canvas; Bounds : Rect; Badge : Icon_Badges.Badge;
      Limit : Positive := CuBit.CVIF.Max_Render_Edge) return Target
   is
      package G renames Client_Canvas_Geometry;
      use type Icon_Badges.Kind;
      Edge : constant Natural := Natural'Min (CuBit.CVIF.Max_Render_Edge, Natural'Min (Bounds.w, Bounds.h));
      Extra : constant Natural := Icon_Badges.Extra_Width (Badge, Edge);
      Fits : constant Boolean := Bounds.w - Edge >= Extra;
      T : Target;
      function X (V : Natural) return Natural is
        (G.Relative (C.originX, V, C.densityNumerator, C.densityDenominator));
      function Y (V : Natural) return Natural is
        (G.Relative (C.originY, V, C.densityNumerator, C.densityDenominator));
   begin
      if Edge = 0 or else Bounds.x > Natural'Last - Bounds.w or else Bounds.y > Natural'Last - Bounds.h then
         return T;
      end if;
      T.Logical := (Bounds.x + (Bounds.w - Edge - (if Fits then Extra else 0)) / 2,
                    Bounds.y + (Bounds.h - Edge) / 2, Edge, Edge);
      T.Surface := C;
      T.Square := T.Logical;
      T.Show_Badge := Fits and then Badge.Form /= Icon_Badges.None;
      if C.densityNumerator = C.densityDenominator then return T; end if;
      if C.width > G.Logical_Edge'Last - C.originX or else C.height > G.Logical_Edge'Last - C.originY
        or else T.Logical.x > G.Logical_Edge'Last - C.originX - Edge
        or else T.Logical.y > G.Logical_Edge'Last - C.originY - Edge
      then
         T.Square := (others => 0);
         return T;
      end if;
      declare
         --  Transform both endpoints before clipping. Fractional scaling
         --  depends on the origin, including the origin of a nested canvas.
         L : constant Natural := X (T.Logical.x);
         U : constant Natural := Y (T.Logical.y);
         W : constant Natural := X (T.Logical.x + Edge) - L;
         H : constant Natural := Y (T.Logical.y + Edge) - U;
         N : constant Natural := Natural'Min (W, H);
         Clip : constant Rect := Clamp_Rect (C, (0, 0, C.width, C.height));
      begin
         --  Beyond the rasterizer's limit, keep the requested layout size.
         if N > Limit then return T; end if;
         T.Square := (L + (W - N) / 2, U + (H - N) / 2, N, N);
         T.Surface := (addr => C.addr, width => X (C.width), height => Y (C.height), pitch => C.pitch,
                       clipEnabled => True,
                       clip => (X (Clip.x), Y (Clip.y), X (Clip.x + Clip.w) - X (Clip.x),
                                Y (Clip.y + Clip.h) - Y (Clip.y)), others => <>);
      end;
      return T;
   end Resolve;

   procedure Draw_Dense
     (T : Target; Obj : in out Icons.Icon_Object; Enabled, Use_Tint : Boolean; Tint : Color)
   is
      Edge : constant Positive := T.Square.w;
      procedure Paint (Storage : in out ARGB_Bitmap) is
         --  The scaled cache is private to this path. Pack rows at the
         --  current edge so the rasterizer writes directly into the cache.
         Image : ARGB_Bitmap (0 .. Edge - 1, 0 .. Edge - 1)
           with Import, Address => Storage'Address;
      begin
         pragma Assert (Edge <= Storage'Length (1) and then Edge <= Storage'Length (2));
         if Obj.Dense_Edge /= Edge or else Obj.Dense_Use_Tint /= Use_Tint
           or else (Use_Tint and then Obj.Dense_Tint /= Tint)
         then
            Vector_Icons.Rasterize (Obj.Program, Edge, Image, Use_Tint, Tint);
            if Obj.Base_Builds < Natural'Last then Obj.Base_Builds := Obj.Base_Builds + 1; end if;
            Obj.Dense_Edge := Edge;
            Obj.Dense_Use_Tint := Use_Tint;
            Obj.Dense_Tint := Tint;
         end if;
         Obj.Hit_Edge := T.Logical.w;
         Obj.Hit_Dense := True;
         Underlay (Image);
         Draw_Bitmap (T.Surface, T.Square.x, T.Square.y, Image, Enabled);
      end Paint;
   begin
      case Obj.Max_Edge is
         when 1 .. 16 => Paint (Obj.Pixels_32);
         when 17 .. 24 => Paint (Obj.Pixels_48);
         when 25 .. 32 => Paint (Obj.Pixels_64);
         when 33 .. 40 => Paint (Obj.Pixels_80);
         when 41 .. 48 => Paint (Obj.Pixels_96);
         when 49 .. 127 => Paint (Obj.Pixels_128);
         when 128 => null;
      end case;
   end Draw_Dense;
end CuBit.UI.Icon_Targets;
