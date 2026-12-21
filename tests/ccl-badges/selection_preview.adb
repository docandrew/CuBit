with Ada.Containers.Generic_Array_Sort;
with CuBit.UI.Reference_Effects;
with Ada.Text_IO;
with Ada.Real_Time; use Ada.Real_Time;
with Ada.Streams; use Ada.Streams;
with Ada.Streams.Stream_IO;
with Interfaces; use Interfaces;
with CuBit.CVIF.Codec;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Icons;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Ribbons;
with CuBit.UI.Icon_Effects;
with CuBit.UI.Symbols;
procedure Selection_Preview is
   package IO renames Ada.Streams.Stream_IO;
   package Codec renames CuBit.CVIF.Codec;
   package I renames CuBit.UI.Icons;
   package B renames CuBit.UI.Icon_Badges;
   package FX renames CuBit.UI.Icon_Effects;
   use type Codec.Decode_Status;
   use type FX.Kind;
   Width : constant := 960;
   Height : constant := 768;
   Pixels : aliased array (0 .. Width * Height - 1) of Color := [others => 0];
   C : constant Canvas := (addr => Pixels'Address, width => Width, height => Height,
                           pitch => Width * 4, others => <>);
   Art : I.Icon_Object (128);
   Pack : Codec.Pack_View;
   Status : Codec.Decode_Status;
   M : FX.Mask;
   Styles : constant array (FX.Kind) of FX.Style :=
     [(FX.None, 0, 0), (FX.Outline, 16#18EAFF#, 255),
      (FX.Aura, 16#FFCD28#, 255), (FX.Shadow, 16#041332#, 150)];
   Load_Mark : constant B.Badge :=
     (Form => B.Percentage, Level => 87, Fill => 16#D82343#, others => <>);

   procedure Load (Name : String; N : Positive := 128) is
      Found : Boolean;
   begin
      I.Load_From_Pack_Name (Art, CuBit.UI.Symbols.Bytes, Pack, Name, Found, Status);
      pragma Assert (Found and Status = Codec.OK);
      I.Prepare (Art, N);
      FX.Prepare (M, Art);
   end Load;

   procedure Paint (X, Y : Natural; Mode : FX.Kind; Badge : B.Badge := B.No_Badge) is
   begin
      FX.Paint (C, X, Y, Art, M, Styles (Mode), Badge);
   end Paint;

   procedure Save (File_Name : String; W, H : Positive) is
      F : IO.File_Type;
      RGB : Stream_Element_Array (1 .. Stream_Element_Offset (W * 3));
      Pos : Stream_Element_Offset;
      P : Color;
   begin
      IO.Create (F, IO.Out_File, File_Name);
      String'Write (IO.Stream (F), "P6" & ASCII.LF & W'Image & H'Image & ASCII.LF & "255" & ASCII.LF);
      for Y in 0 .. H - 1 loop
         Pos := 1;
         for X in 0 .. W - 1 loop
            P := Pixels (Y * Width + X);
            RGB (Pos) := Stream_Element (Shift_Right (P, 16) and 255);
            RGB (Pos+1) := Stream_Element (Shift_Right (P, 8) and 255);
            RGB (Pos+2) := Stream_Element (P and 255);
            Pos := Pos+3;
         end loop;
         IO.Write (F, RGB);
      end loop;
      IO.Close (F);
   end Save;

   procedure Checks (N : Positive) is
      Base : constant Color := 16#224154#;
      Count : Natural := 0;
      Clip : constant Rect := (0, 0, N / 2, N / 2);
      Runs : constant := 600;
      T : Time;
      procedure Report (Title : String) is
         Elapsed : constant Duration := To_Duration (Clock - T);
      begin
         Ada.Text_IO.Put_Line (N'Image & " px " & Title & " mean ns" &
                               Integer'Image (Integer (Elapsed * (1.0E9 / 600.0))));
      end Report;
   begin
      Load ("hospital", N);
      pragma Assert (not FX.Hit (Art, -1, 0) and not FX.Hit (Art, N, 0));
      pragma Assert (FX.Hit (Art, N / 2, N / 2) and not FX.Hit (Art, 0, 0));
      Pixels := [others => Base];
      FX.Draw (With_Clip (C, Clip), 0, 0, M, Styles (FX.Aura));
      for Y in 0 .. Height - 1 loop
         for X in 0 .. Width - 1 loop
            if Pixels (Y * Width + X) /= Base then
               pragma Assert (Y < Clip.h and X < Clip.w);
               if not FX.Hit (Art, X, Y) then
                  Count := Count + 1;
               end if;
            end if;
         end loop;
      end loop;
      pragma Assert (Count > 0);
      FX.Draw (C, Width - 1, Height - 1, M, Styles (FX.Shadow));
      for Mode in FX.Kind loop
         Pixels := [others => Base];
         FX.Draw (C, 24, 24, M, Styles (Mode));
         declare
            Pad : constant Natural := FX.Padding (N, Mode);
         begin
            for Y in 0 .. N + 48 loop
               for X in 0 .. N + 48 loop
                  if Pixels (Y * Width + X) /= Base then
                     pragma Assert (Mode /= FX.None);
                     pragma Assert (X in 24 - Pad .. 23 + N + Pad and Y in 24 - Pad .. 23 + N + Pad);
                  end if;
               end loop;
            end loop;
         end;
         Paint (24, 24, Mode);
         for Y in 1 .. N loop
            for X in 1 .. N loop
               if Shift_Right (Art.Cache (Y, X), 24) = 255 then
                  pragma Assert (Pixels ((Y + 23) * Width + X + 23) =
                                   (Art.Cache (Y, X) and 16#FFFFFF#));
               end if;
            end loop;
         end loop;
      end loop;
      T := Clock;
      for J in 1 .. Runs loop
         FX.Prepare (M, Art);
      end loop;
      Report ("prepare");
      for Mode in FX.Kind loop
         T := Clock;
         for J in 1 .. Runs loop
            Paint (50, 50, Mode);
         end loop;
         Report (Mode'Image & " + cached icon");
      end loop;
      declare
         Live : B.Badge := Load_Mark;
         type Samples is array (Positive range <>) of Duration;
         procedure Sort is new Ada.Containers.Generic_Array_Sort (Positive, Duration, Samples);
         Times : Samples (1 .. 2_000);
         Start : Time;
      begin
         T := Clock;
         for J in 1 .. Runs loop
            Live.Level := J mod 101;
            Fill_Rect (C, (30, 30, N + 96, N + 40), Base);
            Paint (50, 50, FX.Aura, Live);
         end loop;
         Report ("clear + aura + icon + changing %");
         for J in Times'Range loop
            Start := Clock;
            Live.Level := J mod 101;
            Fill_Rect (C, (30, 30, N + 96, N + 40), Base);
            Paint (50, 50, FX.Aura, Live);
            Times (J) := To_Duration (Clock - Start);
         end loop;
         Sort (Times);
         Ada.Text_IO.Put_Line (N'Image & " px live p50/p99 ns" &
           Integer'Image (Integer (Times (1_000) * 1.0E9)) &
           Integer'Image (Integer (Times (1_980) * 1.0E9)));
      end;
      pragma Assert (Art.Cached_Edge = N and not Art.Dirty);
   end Checks;

   procedure Compare is
      package Ref renames CuBit.UI.Reference_Effects;
      Old : Ref.Mask;
      type Buffer is array (1 .. 264 * 264) of Color;
      A, B1 : aliased Buffer;
      V : Canvas := (addr => A'Address, width => 176, height => 176, pitch => 264 * 4, others => <>);
      W : Canvas;
      X, Y : Natural;
      Trials : Natural := 0;
   begin
      Load ("hospital");
      for N in 1 .. 128 loop
         --  Synthetic alpha, including fragmented rows and fully empty pixels.
         Art.Cached_Edge := N;
         for R in 1 .. N loop
            for K in 1 .. N loop
               Art.Cache (R, K) :=
                 (if R mod 13 = 0 then 0
                  elsif K mod 3 = 0 then 16#FF112233#
                  elsif K mod 7 = 0 then 16#70445566#
                  else 0);
            end loop;
         end loop;
         FX.Prepare (M, Art);
         Ref.Prepare (Old, Art);
         for Test in 1 .. 3 loop
            V.densityNumerator := (if Test = 3 then 3 else 1);
            V.densityDenominator := (if Test = 3 then 2 else 1);
            V.clipEnabled := Test /= 1;
            V.clip := (13, 11, 149, 155);
            X := (if Test = 1 then 0 elsif Test = 2 then 109 else 8);
            Y := (if Test = 1 then 0 elsif Test = 2 then 120 else 9);
            W := V;
            W.addr := B1'Address;
            for Mode in FX.Kind loop
               A := [others => 16#215C78#];
               B1 := A;
               FX.Paint (V, X, Y, Art, M, Styles (Mode));
               Ref.Draw (W, X, Y, Old,
                         (Ref.Kind'Val (FX.Kind'Pos (Mode)), Styles (Mode).Ink, Styles (Mode).Opacity));
               --  Compare the synthetic pixels themselves, independently
               --  of the vector program loaded before this sweep.
               pragma Assert (Art.Cached_Edge = N);
               declare
                  Reference : ARGB_Bitmap (1 .. N, 1 .. N);
               begin
                  for Row in 1 .. N loop
                     for Col in 1 .. N loop
                        Reference (Row, Col) := Art.Cache (Row, Col);
                     end loop;
                  end loop;
                  Draw_Bitmap (W, X, Y, Reference);
               end;
               pragma Assert (A = B1);
               Trials := Trials + 1;
            end loop;
         end loop;
      end loop;
      Ada.Text_IO.Put_Line ("PASS" & Trials'Image & " reference comparisons at 1x and 1.5x");
   end Compare;

   procedure Site (Name : String; X, Y, Size : Natural; Mode : FX.Kind := FX.None) is
   begin
      Load (Name, Size);
      Paint (X, Y, Mode, (if Name = "hospital" then Load_Mark else B.No_Badge));
   end Site;
begin
   Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
   pragma Assert (Status = Codec.OK);
   Ada.Text_IO.Put_Line ("Mask bytes" & Integer'Image (M'Size / 8));
   Compare;
   Checks (24);
   Checks (64);
   Checks (128);
   Ada.Text_IO.Put_Line ("PASS hit testing, clipping, cache state, repaint bounds and opaque interiors");
   Pixels := [others => 16#162A40#];
   for Y in 0 .. 187 loop
      for X in 0 .. Width - 1 loop
         if (15 * X + 26 * Y) mod 1560 < 30 or (15 * X - 26 * Y) mod 1560 < 30 then
            Pixels (Y * Width + X) := 16#20394F#;
         end if;
      end loop;
   end loop;
   Fill_Rect (C, (0, 188, Width, 188), 16#E1EFF8#);
   Load ("hospital");
   for Mode in FX.Kind loop
      Paint (56 + FX.Kind'Pos (Mode) * 240, 32, Mode, Load_Mark);
   end loop;
   Load ("fighter-5");
   for Mode in FX.Kind loop
      Paint (56 + FX.Kind'Pos (Mode) * 240, 218, Mode);
   end loop;
   Save ("compare.ppm", Width, 376);
   --  The third row uses the same API as Workbench with all layers live.
   Fill_Rect (C, (0, 376, Width, 188), 16#24364B#);
   Load ("sheet-code");
   for Mode in FX.Kind loop
      FX.Paint (C, 56 + FX.Kind'Pos (Mode) * 240, 406, Art, M, Styles (Mode),
                (Form => B.Count, Value => 3, others => <>), CuBit.UI.Icon_Ribbons.Make ("ADB"));
   end loop;
   pragma Assert (not Art.Dirty);
   --  Shift the three rows down to make space for the column headings.
   Pixels (48 * Width .. 612 * Width - 1) := Pixels (0 .. 564 * Width - 1);
   Fill_Rect (C, (0, 0, Width, 48), 16#0F2134#);
   for Mode in FX.Kind loop
      declare
         Name : constant String := (case Mode is
            when FX.None => "Original", when FX.Outline => "Outline",
            when FX.Aura => "Aura", when FX.Shadow => "Shadow");
      begin
         Draw_Emphasis_Text_Transparent
           (C, FX.Kind'Pos (Mode) * 240 + (240 - Emphasis_Text_Width (Name)) / 2, 16, Name,
            (if Mode in FX.Outline | FX.Aura then Styles (Mode).Ink else 16#D0DFEE#));
      end;
   end loop;
   Save ("effects.ppm", Width, 612);
   for Selected in Boolean loop
      Pixels := [others => 16#C4E2A5#];
      --  District placements from the approved OV-1 layout.
      Site ("road-se", 624, 416, 128);
      Site ("road-ew", 676, 446, 128);
      Site ("road-ns", 572, 446, 128);
      Site ("road-ew", 728, 476, 128);
      Site ("road-ns", 520, 476, 128);
      Site ("road-ew", 780, 506, 128);
      Site ("road-ns", 468, 506, 128);
      Site ("road-x", 416, 536, 128);
      Site ("road-sw", 832, 536, 128);
      Site ("road-ew", 468, 566, 128);
      Site ("road-ns", 780, 566, 128);
      Site ("road-ew", 520, 596, 128);
      Site ("road-ns", 728, 596, 128);
      Site ("road-ew", 572, 626, 128);
      Site ("road-ns", 676, 626, 128);
      Site ("road-nw", 624, 656, 128);
      Site ("hospital", 624, 460, 128, (if Selected then FX.Aura else FX.Shadow));
      Site ("police-stn", 540, 515, 128, FX.Shadow);
      Site ("fire-stn", 708, 517, 128, (if Selected then FX.Shadow else FX.Outline));
      Site ("city-hall", 622, 560, 128, FX.Shadow);
      Save ((if Selected then "selected.ppm" else "hover.ppm"), Width, Height);
   end loop;
end Selection_Preview;
