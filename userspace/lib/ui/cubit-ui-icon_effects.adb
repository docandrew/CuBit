with CuBit.UI.Icon_Targets;
with System.Storage_Elements; use System.Storage_Elements;
package body CuBit.UI.Icon_Effects is
   function Hit (Obj : Icons.Icon_Object; X, Y : Integer) return Boolean is
      N : constant Natural := (if Obj.Hit_Dense then Obj.Dense_Edge else Obj.Cached_Edge);
      function Sample (V : Natural) return Natural is
        ((2 * V + 1) * N / (2 * Obj.Hit_Edge));
      function Opaque (Image : ARGB_Bitmap) return Boolean is
        (Shift_Right (Image (Sample (Y) + 1, Sample (X) + 1), 24) >= 64);
      function Scaled (Storage : ARGB_Bitmap) return Boolean is
         --  Draw_Dense packs rows at the active physical edge.
         Image : ARGB_Bitmap (1 .. N, 1 .. N) with Import, Address => Storage'Address;
      begin
         return Opaque (Image);
      end Scaled;
   begin
      if not Obj.Loaded or else Obj.Hit_Edge not in Icons.Cache_Edge
        or else X not in 0 .. Obj.Hit_Edge - 1 or else Y not in 0 .. Obj.Hit_Edge - 1
        or else N not in Icons.Cache_Edge
      then
         return False;
      end if;
      if not Obj.Hit_Dense then
         return not Obj.Dirty and then N <= Obj.Max_Edge and then Opaque (Obj.Cache);
      end if;
      if N > 2 * Obj.Max_Edge then return False; end if;
      case Obj.Max_Edge is
         when 1 .. 16 => return Scaled (Obj.Pixels_32);
         when 17 .. 24 => return Scaled (Obj.Pixels_48);
         when 25 .. 32 => return Scaled (Obj.Pixels_64);
         when 33 .. 40 => return Scaled (Obj.Pixels_80);
         when 41 .. 48 => return Scaled (Obj.Pixels_96);
         when 49 .. 127 => return Scaled (Obj.Pixels_128);
         when 128 => return False;
      end case;
   end Hit;

   function Rim (Edge : Positive) return Positive is (1 + Edge / 48);
   function Blur (Edge : Positive) return Positive is (2 + Edge / 13);
   function Shift (Edge : Positive) return Positive is (1 + Edge / 22);
   function Padding (Edge : Icons.Cache_Edge; Mode : Kind) return Natural is
     (case Mode is
        when None => 0, when Outline => Rim (Edge) + 1, when Aura => Blur (Edge) + 1,
        when Shadow => Shift (Edge) + Blur (Edge) / 2 + 1);

   procedure Build (M : in out Mask; Image : ARGB_Bitmap; N : Icons.Cache_Edge) is
      B : constant Positive := Blur (N) + 2;
      L : constant Positive := N + 2 * B - 1;
      A : Natural;
      D : Grid renames M.D;
      --  Two chamfer sweeps. Units are thirds of a pixel. Saturate far
      --  outside the widest falloff to avoid byte wrap on empty pixels.
      function Near (P, Q, R, S, T : Unsigned_8) return Unsigned_8 is
         function Min (A, B : Unsigned_8) return Unsigned_8 is (Unsigned_8'Min (A, B));
      begin
         return Min (P, Min (Min (Q, R) + 3, Min (S, T) + 4));
      end Near;
   begin
      M.Edge := N;
      if M.Builds < Natural'Last then M.Builds := M.Builds + 1; end if;
      for Y in 0 .. L loop
         for X in 0 .. L loop
            D (Y, X) := 100;
         end loop;
      end loop;
      for Y in 1 .. N loop
         for X in 1 .. N loop
            A := Natural (Shift_Right (Image (Image'First (1) + (Y - 1), Image'First (2) + (X - 1)), 24));
            M.Source (Y, X) := Unsigned_8 (A);
            if A > 0 then
               D (Y + B - 1, X + B - 1) := Unsigned_8 ((3 * (255 - A) + 127) / 255);
            end if;
         end loop;
      end loop;
      for Y in 1 .. L - 1 loop
         for X in 1 .. L - 1 loop
            D (Y, X) := Near (D (Y, X), D (Y - 1, X), D (Y, X - 1),
                              D (Y - 1, X - 1), D (Y - 1, X + 1));
         end loop;
      end loop;
      for Y in reverse 1 .. L - 1 loop
         for X in reverse 1 .. L - 1 loop
            D (Y, X) := Near (D (Y, X), D (Y + 1, X), D (Y, X + 1),
                              D (Y + 1, X - 1), D (Y + 1, X + 1));
         end loop;
      end loop;
      --  Outline and aura use the same silhouette. Shadow pixels are
      --  sampled at an offset, so their visibility differs.
      for Drop in Boolean loop
         declare
            DY : constant Natural := (if Drop then Shift (N) else 0);
            DX : constant Natural := DY / 2;
            Limit : constant Unsigned_8 := Unsigned_8
              (if Drop then 3 * Blur (N) / 2 else 3 * Blur (N));
         begin
            for Y in 1 .. L - 1 loop
               declare
                  S : Scan renames M.Visible (Drop, Y);
                  Open : Boolean := False;
               begin
                  S.Count := 0;
                  for X in 1 .. L - 1 loop
                     if D (Y, X) < Limit
                       and then (Y + DY > L or else X + DX > L or else D (Y + DY, X + DX) /= 0)
                     then
                        if not Open then
                           if S.Count = Spans'Last then
                              --  Signal the slow path with a zero first column.
                              S.Count := 1;
                              S.Runs (1) := (0, Unsigned_8 (L - 1));
                              exit;
                           end if;
                           S.Count := S.Count + 1;
                           S.Runs (S.Count).Lo := Unsigned_8 (X);
                           Open := True;
                        end if;
                        S.Runs (S.Count).Hi := Unsigned_8 (X);
                     else
                        Open := False;
                     end if;
                  end loop;
               end;
            end loop;
         end;
      end loop;
   end Build;

   procedure Prepare (M : in out Mask; Obj : Icons.Icon_Object) is
   begin
      Build (M, Obj.Cache, Obj.Cached_Edge);
   end Prepare;

   procedure Ensure (M : in out Mask; Image : ARGB_Bitmap; Edge : Icons.Cache_Edge) is
   begin
      --  Compare coverage, not object addresses. Reusing an object or an
      --  atlas slot for different art of the same size must be safe.
      if M.Edge = Edge then
         for Y in 1 .. Edge loop
            for X in 1 .. Edge loop
               if M.Source (Y, X) /= Unsigned_8
                 (Shift_Right (Image (Image'First (1) + (Y - 1), Image'First (2) + (X - 1)), 24))
               then
                  Build (M, Image, Edge);
                  return;
               end if;
            end loop;
         end loop;
      else
         Build (M, Image, Edge);
      end if;
   end Ensure;

   procedure Draw (C : Canvas; X, Y : Natural; M : Mask; Effect : Style) is
      N : constant Natural := M.Edge;
      Table : array (Unsigned_8 range 0 .. 100) of Unsigned_8 := [others => 0];
      DX, DY, B, Spread, Core, A, K : Natural;
      use type System.Address;
      Clip : constant Rect := Clamp_Rect (C, (0, 0, C.width, C.height));
      Direct : constant Boolean := C.densityNumerator = C.densityDenominator
        and then C.pitch mod 4 = 0 and then C.pitch / 4 >= C.width
        and then To_Integer (C.addr) mod Color'Alignment = 0;
      Left, Top, Lo, Hi : Integer;
      Alpha : Unsigned_8;
   begin
      if N = 0 or else Is_Empty (Clip) or else C.addr = System.Null_Address
        or else C.width > Client_Canvas_Geometry.Logical_Edge'Last - C.originX
        or else C.height > Client_Canvas_Geometry.Logical_Edge'Last - C.originY
        or else Effect.Mode = None or else Effect.Opacity = 0
        or else X > Natural'Last - N - 32 or else Y > Natural'Last - N - 32
      then
         return;
      end if;
      B := Blur (N) + 2;
      DY := (if Effect.Mode = Shadow then Shift (N) else 0);
      DX := DY / 2;
      Core := 3 * Rim (N);
      Spread := 3 * Blur (N);
      for I in 0 .. Spread loop
         case Effect.Mode is
            when None => return;
            when Outline =>
               A := Natural'Min (255, Sub_Clamp (Core + 2, I) * 85);
            when Aura =>
               K := Sub_Clamp (I, Core);
               A := 255 * (Spread - Core - K) ** 2 / (Spread - Core) ** 2;
            when Shadow =>
               A := 255 * Sub_Clamp (Spread / 2, I) / (Spread / 2);
         end case;
         Table (Unsigned_8 (I)) := Unsigned_8 ((A * Natural (Effect.Opacity) + 127) / 255);
      end loop;
      Left := X - B + DX;
      Top := Y - B + DY;
      Lo := Integer'Max (1, Clip.x - Left);
      Hi := Integer'Min (N + 2 * B - 2, Clip.x + Clip.w - 1 - Left);
      if Hi < Lo then
         return;
      end if;
      for Row in Integer'Max (1, Clip.y - Top) ..
        Integer'Min (N + 2 * B - 2, Clip.y + Clip.h - 1 - Top)
      loop
         declare
            S : Scan renames M.Visible (Effect.Mode = Shadow, Row);
         begin
            for I in 1 .. S.Count loop
               declare
                  First : constant Integer := Integer'Max (Lo, Integer (S.Runs (I).Lo));
                  Final : constant Integer := Integer'Min (Hi, Integer (S.Runs (I).Hi));
               begin
                  if Direct and then S.Runs (I).Lo /= 0 and then First <= Final then
                     --  A clipped, aligned 1:1 scanline. The general canvas
                     --  routine below still handles scaled views.
                     declare
                        type Pixels is array (Integer range <>) of Color;
                        Line : Pixels (First .. Final) with Import, Address => C.addr
                          + Storage_Offset (Top + Row) * Storage_Offset (C.pitch)
                          + Storage_Offset (Left + First) * 4;
                     begin
                        for Col in First .. Final loop
                           Alpha := Table (M.D (Row, Col));
                           if Alpha = 255 then
                              Line (Col) := Effect.Ink and 16#FFFFFF#;
                           elsif Alpha > 0 then
                              Line (Col) := Blend (Effect.Ink, Line (Col), Alpha);
                           end if;
                        end loop;
                     end;
                  else
                     for Col in First .. Final loop
                        Alpha := Table (M.D (Row, Col));
                        if Alpha > 0 and then
                          (Row + DY >= N + 2 * B or else Col + DX >= N + 2 * B
                           or else M.D (Row + DY, Col + DX) /= 0)
                        then
                           Blend_Pixel (C, Left + Col, Top + Row, Effect.Ink, Alpha);
                        end if;
                     end loop;
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Draw;

   procedure Draw_Straight_Alpha
     (C      : Canvas;
      X, Y   : Natural;
      M      : Mask;
      Effect : Style;
      Scale  : Unsigned_8 := 255)
   is
      N      : constant Natural := M.Edge;
      Table  : array (Unsigned_8 range 0 .. 100) of Unsigned_8 := [others => 0];
      DX, DY, B, Spread, Core, A, K : Natural;
      Op     : constant Natural := (Natural (Effect.Opacity) * Natural (Scale) + 127) / 255;
      use type System.Address;
      Clip   : constant Rect := Clamp_Rect (C, (0, 0, C.width, C.height));
      Left, Top, Lo, Hi : Integer;
      Alpha  : Unsigned_8;
      Src_R  : constant Unsigned_32 := Shift_Right (Unsigned_32 (Effect.Ink), 16) and 16#FF#;
      Src_G  : constant Unsigned_32 := Shift_Right (Unsigned_32 (Effect.Ink), 8) and 16#FF#;
      Src_B  : constant Unsigned_32 := Unsigned_32 (Effect.Ink) and 16#FF#;
      Pitch_Px : constant Natural := C.pitch / 4;

      procedure Composite_Px (LX, LY : Integer; Src_A : Unsigned_8) is
         SA  : constant Unsigned_32 := Unsigned_32 (Src_A);
         Num : constant Positive := C.densityNumerator;
         Den : constant Positive := C.densityDenominator;
         PX0 : constant Natural := Natural (LX) * Num / Den;
         PY0 : constant Natural := Natural (LY) * Num / Den;
         PX1 : constant Natural := Natural'Max (PX0 + 1, (Natural (LX) + 1) * Num / Den);
         PY1 : constant Natural := Natural'Max (PY0 + 1, (Natural (LY) + 1) * Num / Den);
      begin
         if LX < Clip.x or else LX >= Clip.x + Clip.w
           or else LY < Clip.y or else LY >= Clip.y + Clip.h
         then
            return;
         end if;
         for Y_Phys in PY0 .. PY1 - 1 loop
            for X_Phys in PX0 .. Natural'Min (Pitch_Px, PX1) - 1 loop
               declare
                  Dst  : Unsigned_32
                    with Import, Address => C.addr + Storage_Offset (Y_Phys * C.pitch + X_Phys * 4);
                  DstA : constant Unsigned_32 := Shift_Right (Dst, 24);
               begin
                  if SA = 255 or else DstA = 0 then
                     Dst := Shift_Left (SA, 24) or (Unsigned_32 (Effect.Ink) and 16#00FF_FFFF#);
                  else
                     declare
                        InvA  : constant Unsigned_32 := 255 - SA;
                        W_Dst : constant Unsigned_32 := (DstA * InvA + 127) / 255;
                        OutA  : constant Unsigned_32 := SA + W_Dst;
                        DR    : constant Unsigned_32 := Shift_Right (Dst, 16) and 16#FF#;
                        DG    : constant Unsigned_32 := Shift_Right (Dst, 8) and 16#FF#;
                        DB    : constant Unsigned_32 := Dst and 16#FF#;
                        OR_C  : constant Unsigned_32 := (Src_R * SA + DR * W_Dst + OutA / 2) / OutA;
                        OG_C  : constant Unsigned_32 := (Src_G * SA + DG * W_Dst + OutA / 2) / OutA;
                        OB_C  : constant Unsigned_32 := (Src_B * SA + DB * W_Dst + OutA / 2) / OutA;
                     begin
                        Dst := Shift_Left (Unsigned_32'Min (255, OutA), 24)
                           or Shift_Left (Unsigned_32'Min (255, OR_C), 16)
                           or Shift_Left (Unsigned_32'Min (255, OG_C), 8)
                           or Unsigned_32'Min (255, OB_C);
                     end;
                  end if;
               end;
            end loop;
         end loop;
      end Composite_Px;
   begin
      if N = 0 or else Is_Empty (Clip) or else C.addr = System.Null_Address
        or else C.pitch mod 4 /= 0
        or else Effect.Mode = None or else Op = 0
        or else X > Natural'Last - N - 32 or else Y > Natural'Last - N - 32
      then
         return;
      end if;
      B := Blur (N) + 2;
      DY := (if Effect.Mode = Shadow then Shift (N) else 0);
      DX := DY / 2;
      Core := 3 * Rim (N);
      Spread := 3 * Blur (N);
      for I in 0 .. Natural'Min (100, Spread) loop
         case Effect.Mode is
            when None => return;
            when Outline =>
               A := Natural'Min (255, Sub_Clamp (Core + 2, I) * 85);
            when Aura =>
               K := Sub_Clamp (I, Core);
               A := 255 * (Spread - Core - K) ** 2 / (Spread - Core) ** 2;
            when Shadow =>
               A := 255 * Sub_Clamp (Spread / 2, I) / (Spread / 2);
         end case;
         Table (Unsigned_8 (I)) := Unsigned_8 ((A * Op + 127) / 255);
      end loop;
      Left := X - B + DX;
      Top := Y - B + DY;
      Lo := Integer'Max (1, Clip.x - Left);
      Hi := Integer'Min (N + 2 * B - 2, Clip.x + Clip.w - 1 - Left);
      if Hi < Lo then
         return;
      end if;
      for Row in Integer'Max (1, Clip.y - Top) ..
        Integer'Min (N + 2 * B - 2, Clip.y + Clip.h - 1 - Top)
      loop
         declare
            S : Scan renames M.Visible (Effect.Mode = Shadow, Row);
         begin
            for I in 1 .. S.Count loop
               declare
                  First : constant Integer := Integer'Max (Lo, Integer (S.Runs (I).Lo));
                  Final : constant Integer := Integer'Min (Hi, Integer (S.Runs (I).Hi));
               begin
                  for Col in First .. Final loop
                     Alpha := Table (M.D (Row, Col));
                     if Alpha > 0 and then
                       (Row + DY >= N + 2 * B or else Col + DX >= N + 2 * B
                        or else M.D (Row + DY, Col + DX) /= 0)
                     then
                        Composite_Px (Left + Col, Top + Row, Alpha);
                     end if;
                  end loop;
               end;
            end loop;
         end;
      end loop;
   end Draw_Straight_Alpha;

   procedure Paint
     (C : Canvas; X, Y : Natural; Obj : in out Icons.Icon_Object; M : in out Mask;
      Effect : Style; Badge : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Ribbon : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon)
   is
      use type System.Address;
      use type Icon_Badges.Kind;
      N : constant Positive := Obj.Cached_Edge;
      R : constant Rect := (X, Y, N, N);
      Clip : constant Rect := Clamp_Rect (C, R);
      First, Final : Natural;
   begin
      if C.addr = System.Null_Address or else C.pitch mod 4 /= 0
        or else C.width > Client_Canvas_Geometry.Logical_Edge'Last - C.originX
        or else C.height > Client_Canvas_Geometry.Logical_Edge'Last - C.originY
        or else X > Natural'Last - N - 256 or else Y > Natural'Last - N - 256
        or else (C.densityNumerator = C.densityDenominator and then C.pitch / 4 < C.width)
      then
         return;
      end if;
      if Effect.Mode /= None and then Effect.Opacity /= 0 then
         Ensure (M, Obj.Cache, N);
         Draw (C, X, Y, M, Effect);
      end if;
      if C.densityNumerator /= C.densityDenominator
        or else To_Integer (C.addr) mod Color'Alignment /= 0
      then
         --  Paint consumes an explicitly prepared snapshot. Re-entering
         --  Draw_Icon here would change Cached_Edge behind the mask.
         Draw_Bitmap_Region (C, X, Y, Obj.Cache, N, N);
      elsif not Is_Empty (Clip) then
         First := Clip.x - X + 1;
         Final := First + Clip.w - 1;
         for Row in Clip.y .. Clip.y + Clip.h - 1 loop
            declare
               type Pixels is array (Positive range <>) of Color;
               Line : Pixels (First .. Final) with Import, Address => C.addr
                 + Storage_Offset (Row) * Storage_Offset (C.pitch) + Storage_Offset (Clip.x) * 4;
               Source : Color;
               A : Unsigned_8;
            begin
               for Col in First .. Final loop
                  Source := Obj.Cache (Row - Y + 1, Col);
                  A := Unsigned_8 (Shift_Right (Source, 24));
                  if A = 255 then
                     Line (Col) := Source and 16#FFFFFF#;
                  elsif A > 0 then
                     Line (Col) := Blend (Source, Line (Col), A);
                  end if;
               end loop;
            end;
         end loop;
      end if;
      Obj.Hit_Edge := N;
      Obj.Hit_Dense := False;
      Icon_Ribbons.Draw (C, R, Ribbon, Obj.Legend);
      if Badge.Form /= Icon_Badges.None then
         Icon_Badges.Draw (C, R, Badge, Obj.Mark);
      end if;
   end Paint;
   procedure Draw_Icon
     (C : Canvas; Bounds : Rect; Obj : in out Icons.Icon_Object; M : in out Mask;
      Effect : Style; Badge : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Ribbon : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon;
      Use_Tint : Boolean := False; Tint : Color := 0)
   is
      T : constant Icon_Targets.Target := Icon_Targets.Resolve
        (C, Bounds, Badge, Positive'Min (2 * Obj.Max_Edge, Icons.Cache_Edge'Last));
      procedure Underlay (Image : ARGB_Bitmap) is
      begin
         if Effect.Mode /= None and then Effect.Opacity /= 0 then
            Ensure (M, Image, T.Square.w);
            Draw (T.Surface, T.Square.x, T.Square.y, M, Effect);
         end if;
      end Underlay;
      procedure Draw_Scaled is new Icon_Targets.Draw_Dense (Underlay);
   begin
      if not Obj.Loaded or else Is_Empty (T.Square) then return; end if;
      if T.Square.w > Obj.Max_Edge then
         Draw_Scaled (T, Obj, True, Use_Tint, Tint);
         Icon_Ribbons.Draw (T.Surface, T.Square, Ribbon, Obj.Legend);
      else
         Icons.Prepare (Obj, T.Square.w, Use_Tint, Tint);
         Paint (T.Surface, T.Square.x, T.Square.y, Obj, M, Effect, Ribbon => Ribbon);
         Obj.Hit_Edge := T.Logical.w;
      end if;
      if T.Show_Badge then
         Icon_Badges.Draw (C, T.Logical, Badge, Obj.Mark);
      end if;
   end Draw_Icon;
end CuBit.UI.Icon_Effects;
