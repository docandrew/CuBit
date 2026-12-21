package body CuBit.UI.Reference_Effects is
   function Hit (Obj : Icons.Icon_Object; X, Y : Integer) return Boolean is
     (Obj.Loaded and then not Obj.Dirty and then Obj.Cached_Edge <= Obj.Max_Edge
      and then X in 0 .. Obj.Cached_Edge - 1 and then Y in 0 .. Obj.Cached_Edge - 1
      and then Shift_Right (Obj.Cache (Y + 1, X + 1), 24) >= 64);

   function Rim (Edge : Positive) return Positive is (1 + Edge / 48);
   function Blur (Edge : Positive) return Positive is (2 + Edge / 13);
   function Shift (Edge : Positive) return Positive is (1 + Edge / 22);
   function Padding (Edge : Icons.Cache_Edge; Mode : Kind) return Natural is
     (case Mode is
        when None => 0, when Outline => Rim (Edge) + 1, when Aura => Blur (Edge) + 1,
        when Shadow => Shift (Edge) + Blur (Edge) / 2 + 1);

   procedure Prepare (M : out Mask; Obj : Icons.Icon_Object) is
      N : constant Positive := Obj.Cached_Edge;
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
      for Y in 0 .. L loop
         for X in 0 .. L loop
            D (Y, X) := 100;
         end loop;
      end loop;
      for Y in 1 .. N loop
         for X in 1 .. N loop
            A := Natural (Shift_Right (Obj.Cache (Y, X), 24));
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
   end Prepare;

   procedure Draw (C : Canvas; X, Y : Natural; M : Mask; Effect : Style) is
      N : constant Natural := M.Edge;
      Table : array (Unsigned_8 range 0 .. 100) of Unsigned_8 := [others => 0];
      DX, DY, B, Spread, Core, A, K : Natural;
      PX, PY : Integer;
      Alpha : Unsigned_8;
   begin
      if N = 0 or else Effect.Mode = None or else Effect.Opacity = 0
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
      for Row in 1 .. N + 2 * B - 2 loop
         PY := Y + Row - B + DY;
         if PY >= 0 and then PY < C.height then
            for Col in 1 .. N + 2 * B - 2 loop
               PX := X + Col - B + DX;
               Alpha := Table (M.D (Row, Col));
               if PX >= 0 and then PX < C.width and then Alpha > 0
                 and then (Row + DY >= N + 2 * B or else Col + DX >= N + 2 * B
                           or else M.D (Row + DY, Col + DX) /= 0)
               then
                  Blend_Pixel (C, PX, PY, Effect.Ink, Alpha);
               end if;
            end loop;
         end if;
      end loop;
   end Draw;
end CuBit.UI.Reference_Effects;
