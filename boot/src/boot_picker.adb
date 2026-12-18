------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with Boot_Logo;
with Boot_Picker_Logic;
with Boot_Plex_Font;
with Client_Glyph_Blend;
with Glyph_Gamma;

package body Boot_Picker is

   use type Boot_Plex_Font.Face_Kind;

   --  BGRX_8888 pixel helper (little-endian 0x00RRGGBB)
   function RGB (R, G, B : Unsigned_8) return Unsigned_32 is
     (Shift_Left (Unsigned_32 (R), 16) or Shift_Left (Unsigned_32 (G), 8) or Unsigned_32 (B));

   --  CuBit Midnight 3D beveled palette
   Col_Bg_Top       : constant Unsigned_32 := RGB (19, 29, 44);
   Col_Bg_Bot       : constant Unsigned_32 := RGB (8, 13, 22);
   Col_Panel_Bg     : constant Unsigned_32 := RGB (28, 39, 54);
   Col_Title_Top    : constant Unsigned_32 := RGB (40, 70, 112);
   Col_Title_Bot    : constant Unsigned_32 := RGB (25, 44, 72);
   Col_Bevel_Hi     : constant Unsigned_32 := RGB (84, 112, 144);
   Col_Bevel_Lo     : constant Unsigned_32 := RGB (11, 17, 26);
   Col_Border_Dark  : constant Unsigned_32 := RGB (6, 10, 16);
   Col_Row_Idle     : constant Unsigned_32 := RGB (21, 30, 43);
   Col_Row_Sel_Top  : constant Unsigned_32 := RGB (45, 80, 128);
   Col_Row_Sel_Bot  : constant Unsigned_32 := RGB (30, 55, 90);
   Col_Focus_Ring   : constant Unsigned_32 := RGB (96, 178, 255);
   Col_Text_Primary : constant Unsigned_32 := RGB (238, 244, 252);
   Col_Text_Muted   : constant Unsigned_32 := RGB (158, 178, 202);
   Col_Accent_Amber : constant Unsigned_32 := RGB (244, 190, 80);
   Col_Accent_Green : constant Unsigned_32 := RGB (102, 218, 138);
   Col_Accent_Red   : constant Unsigned_32 := RGB (240, 110, 110);
   Col_Badge_Bg     : constant Unsigned_32 := RGB (18, 34, 52);
   Col_Keycap_Top   : constant Unsigned_32 := RGB (60, 79, 104);
   Col_Keycap_Bot   : constant Unsigned_32 := RGB (38, 52, 70);
   Col_Progress_Bg  : constant Unsigned_32 := RGB (14, 20, 30);
   Col_Progress_Fg  : constant Unsigned_32 := RGB (78, 166, 250);
   Col_Card_Top     : constant Unsigned_32 := RGB (32, 46, 66);
   Col_Card_Bot     : constant Unsigned_32 := RGB (22, 33, 49);
   Col_Conn_Teal    : constant Unsigned_32 := RGB (63, 240, 214);
   Col_Conn_Lav     : constant Unsigned_32 := RGB (185, 162, 255);
   Col_Divider      : constant Unsigned_32 := RGB (48, 66, 90);

   --  Active splash / spinner state (static, zero heap)
   G_Active_GOP      : UEFI.GOP_Info;
   G_Splash_Active   : Boolean := False;
   G_Splash_BGRT     : Boolean := False;
   G_Status_Active   : Boolean := False;
   G_Spinner_Phase   : Natural := 0;
   G_Spinner_CX      : Natural := 0;
   G_Spinner_CY      : Natural := 0;
   G_Spinner_Small   : Boolean := False;
   G_Spinner_Bg      : Unsigned_32 := 0;
   G_Caption_Y       : Natural := 0;

   --  12 clock positions for large (R=18) and compact (R=9) anti-aliased rings
   type Offset_12 is array (0 .. 11) of Integer;
   Ring_DX_Large : constant Offset_12 := [0, 9, 16, 18, 16, 9, 0, -9, -16, -18, -16, -9];
   Ring_DY_Large : constant Offset_12 := [-18, -16, -9, 0, 9, 16, 18, 16, 9, 0, -9, -16];
   Ring_DX_Small : constant Offset_12 := [0, 5, 8, 9, 8, 5, 0, -5, -8, -9, -8, -5];
   Ring_DY_Small : constant Offset_12 := [-9, -8, -5, 0, 5, 8, 9, 8, 5, 0, -5, -8];

   --  5x5 smooth circular dot alpha kernel (large ring) & 3x3 (compact ring)
   type Kernel_5 is array (-2 .. 2, -2 .. 2) of Unsigned_8;
   Dot_5 : constant Kernel_5 :=
     [-2 => [0,   40, 110,  40,   0],
      -1 => [40, 210, 255, 210,  40],
       0 => [110, 255, 255, 255, 110],
       1 => [40, 210, 255, 210,  40],
       2 => [0,   40, 110,  40,   0]];

   type Kernel_3 is array (-1 .. 1, -1 .. 1) of Unsigned_8;
   Dot_3 : constant Kernel_3 :=
     [-1 => [64, 210,  64],
       0 => [210, 255, 210],
       1 => [64, 210,  64]];

   --  Trailing CuBit teal -> lavender -> deep violet -> muted track palette
   type Palette_12 is array (0 .. 11) of Unsigned_32;
   Spinner_Colors : constant Palette_12 :=
     [0  => RGB (63, 240, 214),  --  CuBit bright teal head (#3ff0d6)
      1  => RGB (112, 218, 236), --  aqua transition
      2  => RGB (185, 162, 255), --  CuBit lavender (#c9a2ff)
      3  => RGB (154, 92, 242),  --  CuBit violet (#9a5cf2)
      4  => RGB (112, 62, 198),  --  deep violet
      5  => RGB (78, 46, 142),   --  fading violet
      6  => RGB (52, 42, 92),
      7  => RGB (38, 44, 68),
      8  => RGB (32, 40, 58),
      9  => RGB (28, 36, 52),
      10 => RGB (26, 34, 48),
      11 => RGB (24, 32, 46)];

   function Has_Valid_GOP (GOP : UEFI.GOP_Info) return Boolean is
     (GOP.Present and then GOP.Framebuffer_Base /= 0
      and then GOP.Width >= 360 and then GOP.Height >= 240);

   function Get_Pixel (GOP : UEFI.GOP_Info; X, Y : Natural) return Unsigned_32 is
   begin
      if X < Natural (GOP.Width) and then Y < Natural (GOP.Height) then
         declare
            Off  : constant Storage_Offset :=
              Storage_Offset ((Unsigned_64 (Y) * Unsigned_64 (GOP.Pixels_Per_Scan) + Unsigned_64 (X)) * 4);
            Cell : Unsigned_32
              with Import, Address => To_Address (Integer_Address (GOP.Framebuffer_Base)) + Off;
         begin
            return Cell;
         end;
      end if;
      return 0;
   end Get_Pixel;

   procedure Put_Pixel (GOP : UEFI.GOP_Info; X, Y : Natural; Color : Unsigned_32) is
   begin
      if X < Natural (GOP.Width) and then Y < Natural (GOP.Height) then
         declare
            Off  : constant Storage_Offset :=
              Storage_Offset ((Unsigned_64 (Y) * Unsigned_64 (GOP.Pixels_Per_Scan) + Unsigned_64 (X)) * 4);
            Cell : Unsigned_32
              with Import, Address => To_Address (Integer_Address (GOP.Framebuffer_Base)) + Off;
         begin
            Cell := Color;
         end;
      end if;
   end Put_Pixel;

   procedure Fill_Rect (GOP : UEFI.GOP_Info; X, Y, W, H : Natural; Color : Unsigned_32) is
   begin
      if W = 0 or else H = 0 then return; end if;
      for Row in Y .. Y + H - 1 loop
         for Col in X .. X + W - 1 loop
            Put_Pixel (GOP, Col, Row, Color);
         end loop;
      end loop;
   end Fill_Rect;

   function Lerp_Color (Top, Bot : Unsigned_32; Num, Den : Natural) return Unsigned_32 is
      function Lerp_Ch (A, B : Unsigned_8) return Unsigned_8 is
         A_I : constant Integer := Integer (A);
         B_I : constant Integer := Integer (B);
      begin
         if Den = 0 then return A; end if;
         return Unsigned_8 (A_I + ((B_I - A_I) * Num) / Den);
      end Lerp_Ch;
      R1 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Top, 16) and 16#FF#);
      G1 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Top, 8) and 16#FF#);
      B1 : constant Unsigned_8 := Unsigned_8 (Top and 16#FF#);
      R2 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Bot, 16) and 16#FF#);
      G2 : constant Unsigned_8 := Unsigned_8 (Shift_Right (Bot, 8) and 16#FF#);
      B2 : constant Unsigned_8 := Unsigned_8 (Bot and 16#FF#);
   begin
      return RGB (Lerp_Ch (R1, R2), Lerp_Ch (G1, G2), Lerp_Ch (B1, B2));
   end Lerp_Color;

   procedure Fill_VGrad (GOP : UEFI.GOP_Info; X, Y, W, H : Natural; Top, Bot : Unsigned_32) is
   begin
      if W = 0 or else H = 0 then return; end if;
      for Dy in 0 .. H - 1 loop
         declare
            C : constant Unsigned_32 := Lerp_Color (Top, Bot, Dy, (if H > 1 then H - 1 else 1));
         begin
            for Col in X .. X + W - 1 loop
               Put_Pixel (GOP, Col, Y + Dy, C);
            end loop;
         end;
      end loop;
   end Fill_VGrad;

   procedure Draw_Bevel (GOP : UEFI.GOP_Info; X, Y, W, H : Natural; Raised : Boolean; Thick : Natural := 2) is
      Top_Col : constant Unsigned_32 := (if Raised then Col_Bevel_Hi else Col_Bevel_Lo);
      Bot_Col : constant Unsigned_32 := (if Raised then Col_Bevel_Lo else Col_Bevel_Hi);
   begin
      if W <= Thick * 2 or else H <= Thick * 2 then return; end if;
      for T in 0 .. Thick - 1 loop
         Fill_Rect (GOP, X + T, Y + T, W - T * 2, 1, Top_Col);
         Fill_Rect (GOP, X + T, Y + T, 1, H - T * 2, Top_Col);
         Fill_Rect (GOP, X + T, Y + H - 1 - T, W - T * 2, 1, Bot_Col);
         Fill_Rect (GOP, X + W - 1 - T, Y + T, 1, H - T * 2, Bot_Col);
      end loop;
   end Draw_Bevel;

   procedure Draw_Outline (GOP : UEFI.GOP_Info; X, Y, W, H : Natural; Color : Unsigned_32) is
   begin
      if W < 2 or else H < 2 then return; end if;
      Fill_Rect (GOP, X, Y, W, 1, Color);
      Fill_Rect (GOP, X, Y + H - 1, W, 1, Color);
      Fill_Rect (GOP, X, Y, 1, H, Color);
      Fill_Rect (GOP, X + W - 1, Y, 1, H, Color);
   end Draw_Outline;

   function Text_Width (Face : Boot_Plex_Font.Face_Kind; Text : String) return Natural is
      Total : Natural := 0;
   begin
      for C of Text loop
         Total := Total + Boot_Plex_Font.Metrics (Face, C).Advance;
      end loop;
      return Total;
   end Text_Width;

   --  Render anti-aliased IBM Plex Sans blended via CuBit's Client_Glyph_Blend + Glyph_Gamma.
   procedure Draw_Text
     (GOP   : UEFI.GOP_Info;
      Face  : Boot_Plex_Font.Face_Kind;
      X, Y  : Natural;
      Text  : String;
      Color : Unsigned_32)
   is
      Pen_X  : Integer := Integer (X);
      Bucket : constant Glyph_Gamma.Bucket := Glyph_Gamma.Bucket_Of (Color);
   begin
      for C of Text loop
         declare
            M : constant Boot_Plex_Font.Glyph_Metrics := Boot_Plex_Font.Metrics (Face, C);
         begin
            if M.Width > 0 and then M.Height > 0 then
               declare
                  GX0 : constant Integer := Pen_X + M.Bearing_X;
                  GY0 : constant Integer := Integer (Y) + M.Bearing_Y;
                  Idx : Natural := M.Offset;
               begin
                  for Row in 0 .. M.Height - 1 loop
                     declare
                        PY : constant Integer := GY0 + Row;
                     begin
                        if PY >= 0 and then PY < Integer (GOP.Height) then
                           for Col in 0 .. M.Width - 1 loop
                              declare
                                 Cov : constant Unsigned_8 := Boot_Plex_Font.Coverage (Face, Idx + Col);
                                 PX  : constant Integer := GX0 + Col;
                              begin
                                 if Cov > 0 and then PX >= 0 and then PX < Integer (GOP.Width) then
                                    declare
                                       Bg  : constant Unsigned_32 := Get_Pixel (GOP, Natural (PX), Natural (PY));
                                       Out_C : constant Unsigned_32 :=
                                         Client_Glyph_Blend.Ink (Color, Bg, Bucket, Cov);
                                    begin
                                       Put_Pixel (GOP, Natural (PX), Natural (PY), Out_C);
                                    end;
                                 end if;
                              end;
                           end loop;
                        end if;
                     end;
                     Idx := Idx + M.Width;
                  end loop;
               end;
            end if;
            Pen_X := Pen_X + Integer (M.Advance);
         end;
      end loop;
   end Draw_Text;

   procedure Draw_Badge
     (GOP   : UEFI.GOP_Info;
      X, Y  : Natural;
      Label : String;
      Fg    : Unsigned_32)
   is
      TW : constant Natural := Text_Width (Boot_Plex_Font.Small_13, Label);
      BW : constant Natural := TW + 16;
      BH : constant Natural := 22;
   begin
      Draw_Outline (GOP, X, Y, BW, BH, Col_Border_Dark);
      Fill_Rect (GOP, X + 1, Y + 1, BW - 2, BH - 2, Col_Badge_Bg);
      Draw_Bevel (GOP, X + 1, Y + 1, BW - 2, BH - 2, Raised => False, Thick => 1);
      Draw_Text (GOP, Boot_Plex_Font.Small_13, X + 8, Y + 2, Label, Fg);
   end Draw_Badge;

   procedure Draw_Keycap
     (GOP       : UEFI.GOP_Info;
      X, Y      : Natural;
      Key_Label : String;
      Hint      : String;
      Next_X    : out Natural)
   is
      KW    : constant Natural := Text_Width (Boot_Plex_Font.Small_13, Key_Label);
      HW    : constant Natural := Text_Width (Boot_Plex_Font.Small_13, Hint);
      Cap_W : constant Natural := Natural'Max (26, KW + 16);
      Cap_H : constant Natural := 24;
   begin
      Draw_Outline (GOP, X, Y, Cap_W, Cap_H, Col_Border_Dark);
      Fill_VGrad (GOP, X + 1, Y + 1, Cap_W - 2, Cap_H - 2, Col_Keycap_Top, Col_Keycap_Bot);
      Draw_Bevel (GOP, X + 1, Y + 1, Cap_W - 2, Cap_H - 2, Raised => True, Thick => 1);
      Draw_Text
        (GOP, Boot_Plex_Font.Small_13,
         X + (Cap_W - KW) / 2, Y + 4, Key_Label, Col_Text_Primary);
      Draw_Text (GOP, Boot_Plex_Font.Small_13, X + Cap_W + 7, Y + 4, Hint, Col_Text_Muted);
      Next_X := X + Cap_W + 7 + HW + 20;
   end Draw_Keycap;

   procedure Blit_ARGB
     (GOP    : UEFI.GOP_Info;
      X, Y   : Natural;
      Size   : Natural;
      Pixels : Boot_Logo.Pixel_Array)
   is
      Idx : Natural := Pixels'First;
   begin
      for Row in 0 .. Size - 1 loop
         for Col in 0 .. Size - 1 loop
            declare
               P   : constant Unsigned_32 := Pixels (Idx);
               A   : constant Unsigned_8 := Unsigned_8 (Shift_Right (P, 24) and 16#FF#);
               RGB : constant Unsigned_32 := P and 16#00FF_FFFF#;
            begin
               if A = 255 then
                  Put_Pixel (GOP, X + Col, Y + Row, RGB);
               elsif A > 0 then
                  declare
                     Bg : constant Unsigned_32 := Get_Pixel (GOP, X + Col, Y + Row);
                  begin
                     Put_Pixel (GOP, X + Col, Y + Row, Client_Glyph_Blend.Mix (RGB, Bg, A));
                  end;
               end if;
            end;
            Idx := Idx + 1;
         end loop;
      end loop;
   end Blit_ARGB;

   procedure Draw_Hero_Header (GOP : UEFI.GOP_Info; Top_Y : Natural) is
      LX : constant Natural :=
        (if Natural (GOP.Width) > Boot_Logo.Hero_Size
         then (Natural (GOP.Width) - Boot_Logo.Hero_Size) / 2
         else 0);
      TW : constant Natural := Text_Width (Boot_Plex_Font.SemiBold_17, "CuBitOS");
      TX : constant Natural :=
        (if Natural (GOP.Width) > TW then (Natural (GOP.Width) - TW) / 2 else 0);
   begin
      Blit_ARGB (GOP, LX, Top_Y, Boot_Logo.Hero_Size, Boot_Logo.Hero_Pixels);
      Draw_Text
        (GOP, Boot_Plex_Font.SemiBold_17,
         TX, Top_Y + Boot_Logo.Hero_Size + 10, "CuBitOS", Col_Text_Primary);
   end Draw_Hero_Header;

   procedure Paint_Backdrop (GOP : UEFI.GOP_Info) is
   begin
      if not Has_Valid_GOP (GOP) then
         return;
      end if;
      Fill_VGrad (GOP, 0, 0, Natural (GOP.Width), Natural (GOP.Height), Col_Bg_Top, Col_Bg_Bot);
      if Natural (GOP.Height) >= 360 then
         Draw_Hero_Header (GOP, Natural (GOP.Height) / 2 - Boot_Logo.Hero_Size);
      end if;
   end Paint_Backdrop;

   procedure Paint_Backdrop_Plain (GOP : UEFI.GOP_Info) is
   begin
      if not Has_Valid_GOP (GOP) then
         return;
      end if;
      Fill_VGrad (GOP, 0, 0, Natural (GOP.Width), Natural (GOP.Height), Col_Bg_Top, Col_Bg_Bot);
   end Paint_Backdrop_Plain;

   procedure Draw_Spinner_At
     (GOP   : UEFI.GOP_Info;
      CX    : Natural;
      CY    : Natural;
      Small : Boolean;
      Bg    : Unsigned_32;
      Phase : Natural)
   is
      Half : constant Natural := (if Small then 12 else 23);
   begin
      if not Has_Valid_GOP (GOP) or else CX < Half or else CY < Half then
         return;
      end if;
      --  Clear only the tiny spinner box cleanly before painting next phase
      if G_Splash_Active and then not G_Splash_BGRT and then not Small then
         --  Restore exact Midnight gradient slice behind the large splash ring
         for Dy in 0 .. Half * 2 loop
            declare
               Row_Y : constant Natural := CY - Half + Dy;
               C     : constant Unsigned_32 :=
                 Lerp_Color (Col_Bg_Top, Col_Bg_Bot, Row_Y, (if Natural (GOP.Height) > 1 then Natural (GOP.Height) - 1 else 1));
            begin
               Fill_Rect (GOP, CX - Half, Row_Y, Half * 2 + 1, 1, C);
            end;
         end loop;
      else
         Fill_Rect (GOP, CX - Half, CY - Half, Half * 2 + 1, Half * 2 + 1, Bg);
      end if;

      for I in 0 .. 11 loop
         declare
            Dist : constant Natural := (Phase + 12 - I) mod 12;
            Col  : constant Unsigned_32 := Spinner_Colors (Dist);
            DX   : constant Integer := (if Small then Ring_DX_Small (I) else Ring_DX_Large (I));
            DY   : constant Integer := (if Small then Ring_DY_Small (I) else Ring_DY_Large (I));
            PX0  : constant Integer := Integer (CX) + DX;
            PY0  : constant Integer := Integer (CY) + DY;
         begin
            if Small then
               for Ky in -1 .. 1 loop
                  for Kx in -1 .. 1 loop
                     declare
                        A  : constant Unsigned_8 := Dot_3 (Ky, Kx);
                        PX : constant Integer := PX0 + Kx;
                        PY : constant Integer := PY0 + Ky;
                     begin
                        if A > 0 and then PX >= 0 and then PY >= 0
                          and then PX < Integer (GOP.Width) and then PY < Integer (GOP.Height)
                        then
                           declare
                              Under : constant Unsigned_32 := Get_Pixel (GOP, Natural (PX), Natural (PY));
                           begin
                              Put_Pixel (GOP, Natural (PX), Natural (PY), Client_Glyph_Blend.Mix (Col, Under, A));
                           end;
                        end if;
                     end;
                  end loop;
               end loop;
            else
               for Ky in -2 .. 2 loop
                  for Kx in -2 .. 2 loop
                     declare
                        A  : constant Unsigned_8 := Dot_5 (Ky, Kx);
                        PX : constant Integer := PX0 + Kx;
                        PY : constant Integer := PY0 + Ky;
                     begin
                        if A > 0 and then PX >= 0 and then PY >= 0
                          and then PX < Integer (GOP.Width) and then PY < Integer (GOP.Height)
                        then
                           declare
                              Under : constant Unsigned_32 := Get_Pixel (GOP, Natural (PX), Natural (PY));
                           begin
                              Put_Pixel (GOP, Natural (PX), Natural (PY), Client_Glyph_Blend.Mix (Col, Under, A));
                           end;
                        end if;
                     end;
                  end loop;
               end loop;
            end if;
         end;
      end loop;
   end Draw_Spinner_At;

   procedure Draw_Splash_Caption (Caption : String) is
      W   : constant Natural := Natural (G_Active_GOP.Width);
      H   : constant Natural := Natural (G_Active_GOP.Height);
      TW  : constant Natural := Text_Width (Boot_Plex_Font.Small_13, Caption);
      TX  : constant Natural := (if W > TW then (W - TW) / 2 else 0);
      Row_Y : constant Natural := G_Caption_Y;
   begin
      if not G_Splash_Active or else not Has_Valid_GOP (G_Active_GOP) or else Row_Y + 22 > H then
         return;
      end if;
      if G_Splash_BGRT then
         Fill_Rect (G_Active_GOP, W / 8, Row_Y, (W * 3) / 4, 22, 0);
      else
         for Dy in 0 .. 21 loop
            declare
               C : constant Unsigned_32 :=
                 Lerp_Color (Col_Bg_Top, Col_Bg_Bot, Row_Y + Dy, (if H > 1 then H - 1 else 1));
            begin
               Fill_Rect (G_Active_GOP, W / 8, Row_Y + Dy, (W * 3) / 4, 1, C);
            end;
         end loop;
      end if;
      if Caption'Length > 0 then
         Draw_Text (G_Active_GOP, Boot_Plex_Font.Small_13, TX, Row_Y + 2, Caption, Col_Text_Muted);
      end if;
   end Draw_Splash_Caption;

   procedure Begin_Splash
     (GOP     : UEFI.GOP_Info;
      BGRT    : UEFI.BGRT_Info;
      Caption : String)
   is
      W : constant Natural := Natural (GOP.Width);
      H : constant Natural := Natural (GOP.Height);
   begin
      if not Has_Valid_GOP (GOP) then
         return;
      end if;
      G_Active_GOP    := GOP;
      G_Splash_Active := True;
      G_Status_Active := False;
      G_Splash_BGRT   := BGRT.Present and then BGRT.Displayed;
      G_Spinner_Phase := 0;
      G_Spinner_Small := False;

      if G_Splash_BGRT then
         --  Flicker-free BGRT mode: preserve OEM vendor logo untouched while
         --  clearing any stray pre-boot firmware text strictly above Offset_Y.
         if BGRT.Offset_Y > 0 and then Natural (BGRT.Offset_Y) < H then
            Fill_Rect (GOP, 0, 0, W, Natural (BGRT.Offset_Y), 0);
         end if;
         G_Spinner_CX := W / 2;
         G_Spinner_CY := (H * 72) / 100;
         G_Spinner_Bg := 0;
         --  Clear only the compact lower branding strip on black
         if G_Spinner_CY + 96 < H then
            Fill_Rect (GOP, W / 4, G_Spinner_CY - 28, W / 2, 120, 0);
         end if;
         --  Draw 22x22 CuBit cube + "CuBitOS" brand lockup below the spinner
         declare
            Word_W  : constant Natural := Text_Width (Boot_Plex_Font.SemiBold_17, "CuBitOS");
            Total_W : constant Natural := Boot_Logo.Icon_Size + 10 + Word_W;
            BX      : constant Natural := (if W > Total_W then (W - Total_W) / 2 else 0);
            BY      : constant Natural := G_Spinner_CY + 34;
         begin
            Blit_ARGB (GOP, BX, BY, Boot_Logo.Icon_Size, Boot_Logo.Icon_Pixels);
            Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, BX + Boot_Logo.Icon_Size + 10, BY + 1,
                       "CuBitOS", Col_Text_Primary);
            G_Caption_Y := BY + 30;
         end;
      else
         --  No BGRT logo present: sleek Midnight gradient + Hero CuBit cube + spinner
         Paint_Backdrop_Plain (GOP);
         declare
            Hero_Y : constant Natural := (if H > 220 then H / 2 - 88 else 24);
         begin
            Draw_Hero_Header (GOP, Hero_Y);
            G_Spinner_CX := W / 2;
            G_Spinner_CY := Hero_Y + Boot_Logo.Hero_Size + 68;
            G_Spinner_Bg := Col_Bg_Bot;
            G_Caption_Y  := G_Spinner_CY + 34;
         end;
      end if;

      Draw_Spinner_At (GOP, G_Spinner_CX, G_Spinner_CY, Small => False, Bg => G_Spinner_Bg, Phase => 0);
      Draw_Splash_Caption (Caption);
   end Begin_Splash;

   procedure Tick_Progress is
   begin
      if not Has_Valid_GOP (G_Active_GOP) then
         return;
      end if;
      if not G_Splash_Active and then not G_Status_Active then
         return;
      end if;
      G_Spinner_Phase := (G_Spinner_Phase + 1) mod 12;
      Draw_Spinner_At
        (G_Active_GOP, G_Spinner_CX, G_Spinner_CY,
         Small => G_Spinner_Small, Bg => G_Spinner_Bg, Phase => G_Spinner_Phase);
   end Tick_Progress;

   procedure Poll_Splash_Interrupt
     (Duration_Ms : Natural;
      Interrupted : out Boolean)
   is
      Steps   : constant Natural := Duration_Ms / 75;
      Key     : UEFI.Input_Key;
      Got_Key : Boolean;
   begin
      Interrupted := False;
      if not G_Splash_Active or else Steps = 0 then
         return;
      end if;
      for I in 1 .. Steps loop
         pragma Unreferenced (I);
         UEFI.Read_Key (Key, Got_Key);
         if Got_Key then
            if Key.Scan_Code in 1 | 2 | 16#12# | 16#17# --  Up, Down, F8, Esc
              or else Key.Unicode_Char in 27 | 32 | Character'Pos ('h') | Character'Pos ('H')
            then
               G_Splash_Active := False;
               Interrupted := True;
               return;
            end if;
         end if;
         UEFI.Stall_Ms (75);
         Tick_Progress;
      end loop;
   end Poll_Splash_Interrupt;

   procedure Draw_Modal_Frame
     (GOP     : UEFI.GOP_Info;
      MX, MY  : Natural;
      MW, MH  : Natural;
      Title_H : Natural;
      Title   : String;
      Badge   : String;
      Badge_C : Unsigned_32)
   is
   begin
      --  Drop shadow + raised 3D beveled modal frame
      Fill_Rect (GOP, MX + 7, MY + 7, MW, MH, RGB (4, 6, 10));
      Draw_Outline (GOP, MX, MY, MW, MH, Col_Border_Dark);
      Fill_Rect (GOP, MX + 1, MY + 1, MW - 2, MH - 2, Col_Panel_Bg);
      Draw_Bevel (GOP, MX + 1, MY + 1, MW - 2, MH - 2, Raised => True, Thick => 2);

      --  Beveled title bar with crisp 22x22 CuBit cube emblem
      Fill_VGrad (GOP, MX + 3, MY + 3, MW - 6, Title_H - 3, Col_Title_Top, Col_Title_Bot);
      Fill_Rect (GOP, MX + 3, MY + Title_H, MW - 6, 1, Col_Bevel_Lo);
      Blit_ARGB (GOP, MX + 14, MY + (Title_H - Boot_Logo.Icon_Size) / 2, Boot_Logo.Icon_Size, Boot_Logo.Icon_Pixels);
      Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + 44, MY + 10, Title, Col_Text_Primary);

      if Badge'Length > 0 then
         declare
            BW : constant Natural := Text_Width (Boot_Plex_Font.Small_13, Badge) + 16;
         begin
            if MW > BW + 28 then
               Draw_Badge (GOP, MX + MW - BW - 14, MY + 9, Badge, Badge_C);
            end if;
         end;
      end if;
   end Draw_Modal_Frame;

   procedure Render_Help_Modal (GOP : UEFI.GOP_Info) is
      Title_H : constant Natural := 42;
      Pad     : constant Natural := 22;
      MW      : constant Natural := Natural'Min (740, (if Natural (GOP.Width) > 80 then Natural (GOP.Width) - 80 else 320));
      MH      : constant Natural := 396;
      MX      : constant Natural := (if Natural (GOP.Width) > MW then (Natural (GOP.Width) - MW) / 2 else 0);
      Hero_Block : constant Natural := Boot_Logo.Hero_Size + 44;
      Show_Hero  : constant Boolean := Natural (GOP.Height) >= MH + Hero_Block + 72;
      Total_H    : constant Natural := (if Show_Hero then MH + Hero_Block else MH);
      Top_Y      : constant Natural := (if Natural (GOP.Height) > Total_H then (Natural (GOP.Height) - Total_H) / 2 else 0);
      MY         : constant Natural := (if Show_Hero then Top_Y + Hero_Block else Top_Y);
      Y          : Natural := MY + Title_H + 18;
      KX         : Natural;
   begin
      Paint_Backdrop_Plain (GOP);
      if Show_Hero then
         Draw_Hero_Header (GOP, Top_Y);
      end if;
      Draw_Modal_Frame
        (GOP, MX, MY, MW, MH, Title_H,
         Title   => "cubit-boot  |  Boot Options & Help",
         Badge   => "Help",
         Badge_C => Col_Focus_Ring);

      Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + Pad, Y, "System Snapshots & Automatic Rollback", Col_Text_Primary);
      Y := Y + 25;
      Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + Pad, Y,
                 "Each CuBitOS update installs into a new atomic snapshot on the EFI partition.",
                 Col_Text_Muted);
      Y := Y + 21;
      Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + Pad, Y,
                 "If a new snapshot fails to boot cleanly, cubit-boot rolls back automatically.",
                 Col_Text_Muted);
      Y := Y + 28;

      Fill_Rect (GOP, MX + Pad, Y, MW - Pad * 2, 1, Col_Divider);
      Y := Y + 14;

      Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + Pad, Y, "Keyboard Controls", Col_Text_Primary);
      Y := Y + 26;

      Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + Pad, Y, "Up / Down", Col_Focus_Ring);
      Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + Pad + 115, Y + 1,
                 "Highlight a system snapshot and pause the auto-boot timer.", Col_Text_Primary);
      Y := Y + 26;

      Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + Pad, Y, "Enter", Col_Focus_Ring);
      Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + Pad + 115, Y + 1,
                 "Verify signature and integrity and boot the highlighted snapshot.", Col_Text_Primary);
      Y := Y + 26;

      Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + Pad, Y, "R", Col_Accent_Amber);
      Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + Pad + 115, Y + 1,
                 "Recovery mode: boot a clean repair shell without user services.", Col_Text_Primary);
      Y := Y + 26;

      Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + Pad, Y, "U", Col_Accent_Amber);
      Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + Pad + 115, Y + 1,
                 "Reinstall / Provision: apply a signed fleet or installer policy.", Col_Text_Primary);
      Y := Y + 32;

      Fill_Rect (GOP, MX + Pad, Y, MW - Pad * 2, 1, Col_Divider);
      Y := Y + 14;

      Draw_Text (GOP, Boot_Plex_Font.Small_13, MX + Pad, Y,
                 "Security: Boot manifests are signature-verified; kernel & initrd integrity is checked before and after inflate.",
                 Col_Accent_Green);

      KX := MX + Pad;
      Draw_Keycap (GOP, KX, MY + MH - 40, "Esc", "Back to Boot Menu", KX);
      Draw_Keycap (GOP, KX, MY + MH - 40, "H", "Close Help", KX);
   end Render_Help_Modal;

   procedure Render_Modal
     (Config      : Boot_Config.Manifest;
      State       : Boot_Picker_Logic.Picker_State;
      SB          : UEFI.Secure_Boot_Info;
      GOP         : UEFI.GOP_Info;
      Rolled_Back : Boolean;
      Full_Redraw : Boolean)
   is
      Row_H     : constant Natural := 56;
      Pad       : constant Natural := 22;
      Title_H   : constant Natural := 42;
      Footer_H  : constant Natural := 54;
      Banner_H  : constant Natural := (if Rolled_Back then 38 else 0);
      Modal_W    : constant Natural := Natural'Min (740, (if Natural (GOP.Width) > 80 then Natural (GOP.Width) - 80 else 320));
      Modal_H    : constant Natural := Title_H + Pad + Banner_H + Config.Count * (Row_H + 10) + Footer_H + Pad;
      Hero_Block : constant Natural := Boot_Logo.Hero_Size + 44;
      Show_Hero  : constant Boolean := Natural (GOP.Height) >= Modal_H + Hero_Block + 72;
      Total_H    : constant Natural := (if Show_Hero then Modal_H + Hero_Block else Modal_H);
      Top_Y      : constant Natural := (if Natural (GOP.Height) > Total_H then (Natural (GOP.Height) - Total_H) / 2 else 0);
      Modal_X    : constant Natural := (if Natural (GOP.Width) > Modal_W then (Natural (GOP.Width) - Modal_W) / 2 else 0);
      Modal_Y    : constant Natural := (if Show_Hero then Top_Y + Hero_Block else Top_Y);
      Cursor_Y   : Natural := Modal_Y + Title_H + 16;
      KX         : Natural;
   begin
      if Full_Redraw then
         Paint_Backdrop_Plain (GOP);
         if Show_Hero then
            Draw_Hero_Header (GOP, Top_Y);
         end if;
         if SB.Secure_Boot_Known and then SB.Secure_Boot_On then
            Draw_Modal_Frame (GOP, Modal_X, Modal_Y, Modal_W, Modal_H, Title_H,
                              "cubit-boot  |  Select System Snapshot", "SecureBoot", Col_Accent_Green);
         elsif SB.Setup_Mode_Known and then SB.Setup_Mode_On then
            Draw_Modal_Frame (GOP, Modal_X, Modal_Y, Modal_W, Modal_H, Title_H,
                              "cubit-boot  |  Select System Snapshot", "SetupMode", Col_Accent_Amber);
         else
            Draw_Modal_Frame (GOP, Modal_X, Modal_Y, Modal_W, Modal_H, Title_H,
                              "cubit-boot  |  Select System Snapshot", "UEFI x64", Col_Text_Muted);
         end if;
      end if;

      if Rolled_Back then
         Fill_Rect (GOP, Modal_X + Pad, Cursor_Y, Modal_W - Pad * 2, 30, RGB (58, 44, 18));
         Draw_Bevel (GOP, Modal_X + Pad, Cursor_Y, Modal_W - Pad * 2, 30, Raised => False, Thick => 1);
         Draw_Text (GOP, Boot_Plex_Font.Small_13, Modal_X + Pad + 12, Cursor_Y + 7,
                    "Notice: previous pending snapshot did not confirm healthy; rolled back automatically.",
                    Col_Accent_Amber);
         Cursor_Y := Cursor_Y + Banner_H;
      end if;

      --  Draw each generation row with 3D bevel, active focus ring, and IBM Plex Sans text
      for I in 1 .. Config.Count loop
         declare
            G        : Boot_Config.Generation_Entry renames Config.Generations (I);
            Selected : constant Boolean := I = State.Selected;
            RX       : constant Natural := Modal_X + Pad;
            RW       : constant Natural := Modal_W - Pad * 2;
         begin
            if Selected then
               Fill_VGrad (GOP, RX, Cursor_Y, RW, Row_H, Col_Row_Sel_Top, Col_Row_Sel_Bot);
               Draw_Bevel (GOP, RX, Cursor_Y, RW, Row_H, Raised => True, Thick => 1);
               Draw_Outline (GOP, RX - 1, Cursor_Y - 1, RW + 2, Row_H + 2, Col_Focus_Ring);
            else
               Fill_Rect (GOP, RX - 1, Cursor_Y - 1, RW + 2, Row_H + 2, Col_Panel_Bg);
               Fill_Rect (GOP, RX, Cursor_Y, RW, Row_H, Col_Row_Idle);
               Draw_Bevel (GOP, RX, Cursor_Y, RW, Row_H, Raised => False, Thick => 1);
            end if;

            if G.Label.Length > 0 then
               Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, RX + 16, Cursor_Y + 7,
                          G.Label.Data (1 .. G.Label.Length),
                          (if Selected then Col_Text_Primary else Col_Text_Muted));
            else
               Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, RX + 16, Cursor_Y + 7,
                          "CuBit System Snapshot",
                          (if Selected then Col_Text_Primary else Col_Text_Muted));
            end if;

            Draw_Text (GOP, Boot_Plex_Font.Small_13, RX + 16, Cursor_Y + 31,
                       G.Kernel.Data (1 .. Natural'Min (G.Kernel.Length, 52)),
                       Col_Text_Muted);

            if G.Has_Kernel_SHA256 then
               declare
                  BW : constant Natural := Text_Width (Boot_Plex_Font.Small_13, "Verified") + 16;
               begin
                  Draw_Badge (GOP, RX + RW - BW - 14, Cursor_Y + 17, "Verified", Col_Accent_Green);
               end;
            end if;
         end;
         Cursor_Y := Cursor_Y + Row_H + 10;
      end loop;

      --  Sunken countdown bar
      declare
         Bar_X  : constant Natural := Modal_X + Pad;
         Bar_W  : constant Natural := Modal_W - Pad * 2;
         Bar_Y  : constant Natural := Cursor_Y + 4;
         Bar_H  : constant Natural := 10;
         Fill_W : Natural := 0;
      begin
         Fill_Rect (GOP, Bar_X, Bar_Y, Bar_W, Bar_H, Col_Progress_Bg);
         Draw_Bevel (GOP, Bar_X, Bar_Y, Bar_W, Bar_H, Raised => False, Thick => 1);
         if State.Countdown_Active and then State.Total_Ticks > 0 then
            Fill_W := ((Bar_W - 2) * State.Remaining_Ticks) / State.Total_Ticks;
            if Fill_W > 0 then
               Fill_Rect (GOP, Bar_X + 1, Bar_Y + 1, Fill_W, Bar_H - 2, Col_Progress_Fg);
            end if;
         end if;
      end;

      --  Clean, everyday-user raised 3D shortcut keycaps
      if Full_Redraw then
         KX := Modal_X + Pad;
         Draw_Keycap (GOP, KX, Cursor_Y + 24, "Up/Dn", "Select", KX);
         Draw_Keycap (GOP, KX, Cursor_Y + 24, "Enter", "Boot", KX);
         Draw_Keycap (GOP, KX, Cursor_Y + 24, "R", "Recovery", KX);
         Draw_Keycap (GOP, KX, Cursor_Y + 24, "F", "UEFI Setup", KX);
         Draw_Keycap (GOP, KX, Cursor_Y + 24, "H", "Help", KX);
      end if;
   end Render_Modal;

   procedure Render_Text_Help is
   begin
      UEFI.Put_Line ("");
      UEFI.Put_Line ("+------------------------------------------------------------------+");
      UEFI.Put_Line ("| cubit-boot  |  Boot Options & Help                        [Help] |");
      UEFI.Put_Line ("+------------------------------------------------------------------+");
      UEFI.Put_Line ("  System Snapshots: atomic OS snapshots with automatic rollback.");
      UEFI.Put_Line ("  [Up/Dn or k/j] Highlight snapshot (pauses auto-boot timer)");
      UEFI.Put_Line ("  [Enter]        Verify signature and integrity and boot snapshot");
      UEFI.Put_Line ("  [R]            Recovery mode (repair environment)");
      UEFI.Put_Line ("  [U]            Reinstall / apply signed provisioning policy");
      UEFI.Put_Line ("  [H / Esc]      Close this help screen");
      UEFI.Put_Line ("--------------------------------------------------------------------");
   end Render_Text_Help;

   procedure Render_Text_Menu
     (Config      : Boot_Config.Manifest;
      State       : Boot_Picker_Logic.Picker_State;
      SB          : UEFI.Secure_Boot_Info;
      Rolled_Back : Boolean)
   is
   begin
      UEFI.Put_Line ("");
      UEFI.Put_Line ("+------------------------------------------------------------------+");
      UEFI.Put ("| cubit-boot  |  Select System Snapshot               ");
      if SB.Secure_Boot_Known and then SB.Secure_Boot_On then
         UEFI.Put_Line ("[SecureBoot] |");
      elsif SB.Setup_Mode_Known and then SB.Setup_Mode_On then
         UEFI.Put_Line (" [SetupMode] |");
      else
         UEFI.Put_Line (" [UEFI Text] |");
      end if;
      UEFI.Put_Line ("+------------------------------------------------------------------+");

      if Rolled_Back then
         UEFI.Put_Line ("! Notice: previous pending snapshot did not confirm healthy; rolled back.");
      end if;

      for I in 1 .. Config.Count loop
         declare
            G        : Boot_Config.Generation_Entry renames Config.Generations (I);
            Selected : constant Boolean := I = State.Selected;
         begin
            if Selected then
               UEFI.Put ("  > [");
            else
               UEFI.Put ("    [");
            end if;
            UEFI.Put_U64 (Unsigned_64 (G.Number));
            UEFI.Put ("] ");
            if G.Label.Length > 0 then
               UEFI.Put (G.Label.Data (1 .. G.Label.Length));
            else
               UEFI.Put ("CuBit System Snapshot");
            end if;
            UEFI.Put ("  (");
            UEFI.Put (G.Kernel.Data (1 .. Natural'Min (G.Kernel.Length, 32)));
            UEFI.Put (")");
            if G.Has_Kernel_SHA256 then
               UEFI.Put (" [Verified]");
            end if;
            UEFI.Put_Line ("");
         end;
      end loop;

      UEFI.Put_Line ("--------------------------------------------------------------------");
      UEFI.Put_Line ("Keys: [Up/Dn or k/j] Select  [Enter] Boot  [R] Recovery  [H] Help");
      if State.Countdown_Active then
         declare
            Secs : constant Unsigned_64 :=
              Unsigned_64 ((State.Remaining_Ticks + Boot_Picker_Logic.Ticks_Per_Second - 1)
                           / Boot_Picker_Logic.Ticks_Per_Second);
         begin
            UEFI.Put ("Auto-booting in ");
            UEFI.Put_U64 (Secs);
            UEFI.Put_Line ("s (press any key to pause)...");
         end;
      else
         UEFI.Put_Line ("Countdown paused; press [Enter] to boot selected snapshot.");
      end if;
   end Render_Text_Menu;

   function To_Key_Event (K : UEFI.Input_Key) return Boot_Picker_Logic.Key_Event is
   begin
      if K.Scan_Code = 1
        or else K.Unicode_Char = Character'Pos ('k')
        or else K.Unicode_Char = Character'Pos ('K')
      then
         return Boot_Picker_Logic.Key_Up;
      elsif K.Scan_Code = 2
        or else K.Unicode_Char = Character'Pos ('j')
        or else K.Unicode_Char = Character'Pos ('J')
      then
         return Boot_Picker_Logic.Key_Down;
      elsif K.Scan_Code = 16#17# or else K.Unicode_Char = 27 then --  UEFI ESC
         return Boot_Picker_Logic.Key_Escape;
      elsif K.Scan_Code = 16#0B# --  UEFI F1
        or else K.Unicode_Char = Character'Pos ('h')
        or else K.Unicode_Char = Character'Pos ('H')
        or else K.Unicode_Char = Character'Pos ('?')
      then
         return Boot_Picker_Logic.Key_Help;
      elsif K.Unicode_Char = 13 or else K.Unicode_Char = 10 then
         return Boot_Picker_Logic.Key_Enter;
      elsif K.Unicode_Char = Character'Pos ('u') or else K.Unicode_Char = Character'Pos ('U')
        or else K.Unicode_Char = Character'Pos ('c') or else K.Unicode_Char = Character'Pos ('C')
      then
         return Boot_Picker_Logic.Key_Converge;
      elsif K.Unicode_Char = Character'Pos ('r') or else K.Unicode_Char = Character'Pos ('R') then
         return Boot_Picker_Logic.Key_Recovery;
      elsif K.Scan_Code = 16#0C# --  UEFI F2
        or else K.Unicode_Char = Character'Pos ('f')
        or else K.Unicode_Char = Character'Pos ('F')
      then
         return Boot_Picker_Logic.Key_Firmware_Setup;
      else
         return Boot_Picker_Logic.Key_Other;
      end if;
   end To_Key_Event;

   procedure Run
     (Config       : Boot_Config.Manifest;
      Default_Idx  : Boot_Config.Generation_Index;
      SB           : UEFI.Secure_Boot_Info;
      GOP          : UEFI.GOP_Info;
      Rolled_Back  : Boolean;
      Selected_Idx : out Boot_Config.Generation_Index;
      Chosen_Mode  : out Boot_Config.Boot_Mode)
   is
      State        : Boot_Picker_Logic.Picker_State;
      Prev_Help    : Boolean := False;
      Key          : UEFI.Input_Key;
      Got_Key      : Boolean;
      Has_GOP      : constant Boolean := Has_Valid_GOP (GOP);
   begin
      Selected_Idx := Default_Idx;
      Chosen_Mode  := Config.Mode;

      if Config.Timeout_Seconds = 0 then
         return;
      end if;

      State := Boot_Picker_Logic.Initial
        (Count           => Config.Count,
         Default_Index   => Default_Idx,
         Timeout_Seconds => Natural (Unsigned_32'Min (Config.Timeout_Seconds, 300)),
         Initial_Mode    => Config.Mode);

      if Has_GOP then
         G_Splash_Active := False;
         G_Status_Active := False;
         G_Active_GOP    := GOP;
         Render_Modal (Config, State, SB, GOP, Rolled_Back, Full_Redraw => True);
      else
         Render_Text_Menu (Config, State, SB, Rolled_Back);
      end if;

      while not State.Done loop
         UEFI.Read_Key (Key, Got_Key);
         if Got_Key then
            Prev_Help := State.Help_Open;
            Boot_Picker_Logic.Handle_Key (State, To_Key_Event (Key));
            if Has_GOP then
               if State.Help_Open then
                  if not Prev_Help then
                     Render_Help_Modal (GOP);
                  end if;
               else
                  Render_Modal (Config, State, SB, GOP, Rolled_Back, Full_Redraw => Prev_Help);
               end if;
            elsif not State.Done then
               if State.Help_Open then
                  Render_Text_Help;
               else
                  Render_Text_Menu (Config, State, SB, Rolled_Back);
               end if;
            end if;
         else
            UEFI.Stall_Ms (50);
            Boot_Picker_Logic.Tick (State);
            if State.Countdown_Active then
               if Has_GOP and then State.Remaining_Ticks mod 4 = 0 then
                  Render_Modal (Config, State, SB, GOP, Rolled_Back, Full_Redraw => False);
               elsif not Has_GOP
                 and then State.Remaining_Ticks > 0
                 and then State.Remaining_Ticks mod Boot_Picker_Logic.Ticks_Per_Second = 0
               then
                  UEFI.Put ("cubit-boot: auto-boot in ");
                  UEFI.Put_U64 (Unsigned_64 (State.Remaining_Ticks / Boot_Picker_Logic.Ticks_Per_Second));
                  UEFI.Put_Line ("s...");
               end if;
            end if;
         end if;
      end loop;

      Selected_Idx := State.Selected;
      Chosen_Mode  := State.Chosen_Mode;
      if State.Firmware_Setup_Requested then
         declare
            Supported : Boolean := False;
            Armed     : Boolean := False;
         begin
            UEFI.Request_Boot_To_FW_UI (Supported, Armed);
            if Supported and then Armed then
               Show_Status (GOP, "Restarting into UEFI Setup (BIOS)...");
               UEFI.Put_Line ("cubit-boot: picker requested UEFI Setup; warm-rebooting");
               UEFI.Stall_Ms (350);
               UEFI.Warm_Reboot;
            else
               UEFI.Put_Line ("cubit-boot: firmware does not support OsIndications BootToFwUI");
               Show_Status (GOP, "Firmware does not support Reboot to UEFI Setup; booting snapshot...");
               UEFI.Stall_Ms (1500);
            end if;
         end;
      end if;
   end Run;

   procedure Show_Status (GOP : UEFI.GOP_Info; Message : String) is
   begin
      if not Has_Valid_GOP (GOP) then
         return;
      end if;
      if G_Splash_Active then
         Draw_Splash_Caption (Message);
         Tick_Progress;
         return;
      end if;
      declare
         Bar_W : constant Natural := Natural'Min (740, Natural (GOP.Width) - 80);
         Bar_H : constant Natural := 36;
         Bar_X : constant Natural := (Natural (GOP.Width) - Bar_W) / 2;
         Bar_Y : constant Natural := Natural (GOP.Height) - Bar_H - 26;
      begin
         G_Active_GOP    := GOP;
         G_Status_Active := True;
         G_Spinner_Small := True;
         G_Spinner_CX    := Bar_X + 24;
         G_Spinner_CY    := Bar_Y + Bar_H / 2;
         G_Spinner_Bg    := Col_Progress_Bg;
         G_Spinner_Phase := (G_Spinner_Phase + 1) mod 12;

         Draw_Outline (GOP, Bar_X, Bar_Y, Bar_W, Bar_H, Col_Border_Dark);
         Fill_Rect (GOP, Bar_X + 1, Bar_Y + 1, Bar_W - 2, Bar_H - 2, Col_Progress_Bg);
         Draw_Bevel (GOP, Bar_X + 1, Bar_Y + 1, Bar_W - 2, Bar_H - 2, Raised => False, Thick => 1);
         Draw_Spinner_At (GOP, G_Spinner_CX, G_Spinner_CY, Small => True, Bg => Col_Progress_Bg, Phase => G_Spinner_Phase);
         Draw_Text (GOP, Boot_Plex_Font.Regular_15, Bar_X + 46, Bar_Y + 9, Message, Col_Text_Primary);
      end;
   end Show_Status;

   procedure Show_Error
     (GOP    : UEFI.GOP_Info;
      Title  : String;
      Detail : String;
      Hint   : String :=
        "Boot was refused to protect system integrity. Check EFI/CUBIT/BOOT.CCL or power cycle.")
   is
   begin
      if not Has_Valid_GOP (GOP) then
         return;
      end if;
      declare
         Title_H  : constant Natural := 42;
         Need_W   : constant Natural :=
           Natural'Max
             (Natural'Max
                (Text_Width (Boot_Plex_Font.Regular_15, Detail),
                 Text_Width (Boot_Plex_Font.Small_13, Hint)) + 48,
              700);
         Max_W    : constant Natural :=
           (if Natural (GOP.Width) > 64 then Natural (GOP.Width) - 64 else Natural (GOP.Width));
         MW       : constant Natural := Natural'Min (Natural'Min (Need_W, 1120), Max_W);
         MH       : constant Natural := 152;
         MX       : constant Natural := (Natural (GOP.Width) - MW) / 2;
         MY       : constant Natural := (Natural (GOP.Height) - MH) / 2;
      begin
         G_Splash_Active := False;
         G_Status_Active := False;
         Paint_Backdrop_Plain (GOP);
         if MY >= Boot_Logo.Hero_Size + 52 then
            Draw_Hero_Header (GOP, MY - Boot_Logo.Hero_Size - 44);
         end if;
         Draw_Modal_Frame (GOP, MX, MY, MW, MH, Title_H, Title, "Halted", Col_Accent_Red);
         Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + 22, MY + Title_H + 22, Detail, Col_Accent_Amber);
         Draw_Text (GOP, Boot_Plex_Font.Small_13, MX + 22, MY + Title_H + 58, Hint, Col_Text_Muted);
      end;
   end Show_Error;

   procedure Show_Success (GOP : UEFI.GOP_Info; Title : String; Detail : String) is
   begin
      if not Has_Valid_GOP (GOP) then
         return;
      end if;
      declare
         Title_H : constant Natural := 42;
         MW      : constant Natural := Natural'Min (700, Natural (GOP.Width) - 80);
         MH      : constant Natural := 136;
         MX      : constant Natural := (Natural (GOP.Width) - MW) / 2;
         MY      : constant Natural := (Natural (GOP.Height) - MH) / 2;
      begin
         G_Splash_Active := False;
         G_Status_Active := False;
         Paint_Backdrop_Plain (GOP);
         if MY >= Boot_Logo.Hero_Size + 52 then
            Draw_Hero_Header (GOP, MY - Boot_Logo.Hero_Size - 44);
         end if;
         Draw_Modal_Frame (GOP, MX, MY, MW, MH, Title_H, Title, "SecureBoot", Col_Accent_Green);
         Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + 22, MY + Title_H + 26, Detail, Col_Accent_Green);
         Draw_Text (GOP, Boot_Plex_Font.Small_13, MX + 22, MY + Title_H + 56,
                    "UEFI firmware is transitioning from Setup Mode into User Mode with Secure Boot active.",
                    Col_Text_Muted);
      end;
   end Show_Success;

   procedure Draw_Bevel_Button
     (GOP      : UEFI.GOP_Info;
      X, Y     : Natural;
      W, H     : Natural;
      Label    : String;
      Selected : Boolean;
      Primary  : Boolean)
   is
      TW : constant Natural := Text_Width (Boot_Plex_Font.SemiBold_17, Label);
      TX : constant Natural := X + (if W > TW then (W - TW) / 2 else 8);
      TY : constant Natural := Y + (if H > 20 then (H - 20) / 2 else 4);
   begin
      if Selected then
         if Primary then
            Fill_VGrad (GOP, X, Y, W, H, Col_Row_Sel_Top, Col_Row_Sel_Bot);
         else
            Fill_VGrad (GOP, X, Y, W, H, RGB (58, 72, 92), RGB (38, 48, 64));
         end if;
         Draw_Bevel (GOP, X, Y, W, H, Raised => True, Thick => 2);
         Draw_Outline (GOP, X - 1, Y - 1, W + 2, H + 2, Col_Focus_Ring);
         Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, TX, TY, Label, Col_Text_Primary);
      else
         Fill_Rect (GOP, X - 1, Y - 1, W + 2, H + 2, Col_Panel_Bg);
         Fill_VGrad (GOP, X, Y, W, H, Col_Keycap_Top, Col_Keycap_Bot);
         Draw_Bevel (GOP, X, Y, W, H, Raised => True, Thick => 1);
         Draw_Outline (GOP, X, Y, W, H, Col_Border_Dark);
         Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, TX, TY, Label, Col_Text_Muted);
      end if;
   end Draw_Bevel_Button;

   function Verdict_Color (V : CuBit_Trust_Chains.Link_Verdict) return Unsigned_32 is
     (case V is
        when CuBit_Trust_Chains.Verdict_Trusted        => Col_Accent_Green,
        when CuBit_Trust_Chains.Verdict_Needs_Approval => Col_Accent_Amber,
        when CuBit_Trust_Chains.Verdict_Dev_Build      => Col_Conn_Lav,
        when CuBit_Trust_Chains.Verdict_Blocked        => Col_Accent_Red);

   procedure Draw_Pill
     (GOP     : UEFI.GOP_Info;
      X, Y    : Natural;
      Label   : String;
      Fg_Col  : Unsigned_32;
      Out_End : out Natural)
   is
      TW : constant Natural := Text_Width (Boot_Plex_Font.Small_13, Label);
      PW : constant Natural := TW + 14;
      PH : constant Natural := 20;
   begin
      Fill_Rect (GOP, X, Y, PW, PH, Col_Badge_Bg);
      Draw_Bevel (GOP, X, Y, PW, PH, Raised => True, Thick => 1);
      Draw_Text (GOP, Boot_Plex_Font.Small_13, X + 7, Y + 2, Label, Fg_Col);
      Out_End := X + PW;
   end Draw_Pill;

   function Card_Height_For
     (L            : CuBit_Trust_Chains.Trust_Link;
      Show_Details : Boolean) return Natural
   is
      H : Natural := 54;
   begin
      if L.Origin_Line.Length > 0 then
         H := H + 17;
      end if;
      if Show_Details and then L.Technical_Line.Length > 0 then
         H := H + 17;
      end if;
      return H;
   end Card_Height_For;

   function Chain_Total_Height
     (Chain        : CuBit_Trust_Chains.Trust_Chain;
      Show_Details : Boolean) return Natural
   is
      Total : Natural := 0;
   begin
      if Chain.Count = 0 then
         return 48;
      end if;
      for I in 1 .. Chain.Count loop
         if I > 1 then
            Total := Total + 28;
         end if;
         Total := Total + Card_Height_For (Chain.Links (I), Show_Details);
      end loop;
      return Total;
   end Chain_Total_Height;

   procedure Draw_Trust_Chain_Cards
     (GOP          : UEFI.GOP_Info;
      Chain        : CuBit_Trust_Chains.Trust_Chain;
      X, Y, W      : Natural;
      Show_Details : Boolean)
   is
      package TC renames CuBit_Trust_Chains;
      Cur_Y    : Natural := Y;
      Conn_H   : constant Natural := 28;
      Stem_X   : constant Natural := X + 30;
   begin
      for I in 1 .. Chain.Count loop
         declare
            L        : TC.Trust_Link renames Chain.Links (I);
            Card_H   : constant Natural := Card_Height_For (L, Show_Details);
            V_Col    : constant Unsigned_32 := Verdict_Color (L.Verdict);
            Verd_Str : constant String := TC.Verdict_Tag (L.Verdict);
            Subj_Str : constant String := TC.Text_Slice (L.Subject);
            Det_Str  : constant String := TC.Text_Slice (L.Detail_Line);
            Orig_Str : constant String := TC.Text_Slice (L.Origin_Line);
            Tech_Str : constant String := TC.Text_Slice (L.Technical_Line);
            End_X    : Natural;
            V_W      : constant Natural := Text_Width (Boot_Plex_Font.Small_13, Verd_Str) + 14;
            Line_Y   : Natural;
         begin
            if I > 1 and then TC."/=" (L.Relation, TC.Rel_None) then
               declare
                  Rel_Col : constant Unsigned_32 :=
                    (if TC."=" (L.Relation, TC.Rel_Enroll_Into) then Col_Accent_Amber else Col_Conn_Teal);
                  Rel_Lbl : constant String :=
                    TC.Relation_Tag (L.Relation)
                    & (if Show_Details and then L.Relation_Detail.Length > 0
                       then "  (" & TC.Text_Slice (L.Relation_Detail) & ")"
                       else "");
               begin
                  Fill_Rect (GOP, Stem_X - 1, Cur_Y + 2, 3, Conn_H - 10, Rel_Col);
                  Fill_Rect (GOP, Stem_X - 5, Cur_Y + Conn_H - 8, 11, 2, Rel_Col);
                  Fill_Rect (GOP, Stem_X - 3, Cur_Y + Conn_H - 6, 7, 2, Rel_Col);
                  Fill_Rect (GOP, Stem_X - 1, Cur_Y + Conn_H - 4, 3, 2, Rel_Col);
                  Draw_Pill (GOP, Stem_X + 14, Cur_Y + 4, Rel_Lbl, Rel_Col, End_X);
               end;
               Cur_Y := Cur_Y + Conn_H;
            end if;

            --  3D beveled provenance card with color-coded left accent bar
            Fill_VGrad (GOP, X, Cur_Y, W, Card_H, Col_Card_Top, Col_Card_Bot);
            Draw_Bevel (GOP, X, Cur_Y, W, Card_H, Raised => True, Thick => 1);
            Draw_Outline (GOP, X - 1, Cur_Y - 1, W + 2, Card_H + 2, Col_Border_Dark);
            Fill_Rect (GOP, X + 1, Cur_Y + 1, 4, Card_H - 2, V_Col);

            --  Row 1: Plain-English Subject  ...  [VERDICT]
            Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, X + 16, Cur_Y + 7, Subj_Str, Col_Text_Primary);
            if W > V_W + 24 then
               Draw_Pill (GOP, X + W - V_W - 12, Cur_Y + 7, Verd_Str, V_Col, End_X);
            end if;

            --  Row 2+: Plain-English description + optional fingerprint + toggleable technical details
            Line_Y := Cur_Y + 31;
            if Det_Str'Length > 0 then
               Draw_Text (GOP, Boot_Plex_Font.Small_13, X + 16, Line_Y, Det_Str, Col_Text_Muted);
               Line_Y := Line_Y + 17;
            end if;
            if Orig_Str'Length > 0 then
               Draw_Text (GOP, Boot_Plex_Font.Small_13, X + 16, Line_Y, Orig_Str, Col_Accent_Green);
               Line_Y := Line_Y + 17;
            end if;
            if Show_Details and then Tech_Str'Length > 0 then
               Draw_Text (GOP, Boot_Plex_Font.Small_13, X + 16, Line_Y, Tech_Str, Col_Conn_Lav);
            end if;

            Cur_Y := Cur_Y + Card_H;
         end;
      end loop;
   end Draw_Trust_Chain_Cards;

   procedure Render_Enroll_Modal
     (GOP            : UEFI.GOP_Info;
      Chain          : CuBit_Trust_Chains.Trust_Chain;
      CA_Fingerprint : String;
      Choose_Yes     : Boolean;
      Show_Details   : Boolean;
      Full_Redraw    : Boolean)
   is
      Title_H    : constant Natural := 42;
      Pad        : constant Natural := 22;
      MW         : constant Natural := Natural'Min (840, (if Natural (GOP.Width) > 64 then Natural (GOP.Width) - 64 else 320));
      Cards_H    : constant Natural := Chain_Total_Height (Chain, Show_Details);
      MH         : constant Natural := Title_H + 64 + Cards_H + 108;
      Hero_Block : constant Natural := Boot_Logo.Hero_Size + 38;
      Show_Hero  : constant Boolean := Natural (GOP.Height) >= MH + Hero_Block + 32;
      Total_H    : constant Natural := (if Show_Hero then MH + Hero_Block else MH);
      Top_Y      : constant Natural := (if Natural (GOP.Height) > Total_H then (Natural (GOP.Height) - Total_H) / 2 else 0);
      MX         : constant Natural := (if Natural (GOP.Width) > MW then (Natural (GOP.Width) - MW) / 2 else 0);
      MY         : constant Natural := (if Show_Hero then Top_Y + Hero_Block else Top_Y);
      Y          : Natural := MY + Title_H + 14;
      Btn_W      : constant Natural := (MW - Pad * 2 - 16) / 2;
      Btn_H      : constant Natural := 42;
      Btn_Y      : constant Natural := MY + MH - 92;
      KX         : Natural;
   begin
      if Full_Redraw then
         Paint_Backdrop_Plain (GOP);
         if Show_Hero then
            Draw_Hero_Header (GOP, Top_Y);
         end if;
         Draw_Modal_Frame
           (GOP, MX, MY, MW, MH, Title_H,
            Title   => "CuBitOS Startup  |  Set Up Secure Boot",
            Badge   => "First-Time Setup",
            Badge_C => Col_Accent_Amber);

         Draw_Text (GOP, Boot_Plex_Font.SemiBold_17, MX + Pad, Y,
                    "Allow your computer to trust CuBitOS at startup?", Col_Text_Primary);
         Y := Y + 24;
         Draw_Text (GOP, Boot_Plex_Font.Regular_15, MX + Pad, Y,
                    "Secure Boot is ready for a new signing authority. Review who vouches for this system:",
                    Col_Text_Muted);
         Y := Y + 26;

         if Chain.Count > 0 then
            Draw_Trust_Chain_Cards (GOP, Chain, MX + Pad, Y, MW - Pad * 2, Show_Details);
         else
            Fill_Rect (GOP, MX + Pad, Y, MW - Pad * 2, 48, Col_Progress_Bg);
            Draw_Bevel (GOP, MX + Pad, Y, MW - Pad * 2, 48, Raised => False, Thick => 1);
            Draw_Text (GOP, Boot_Plex_Font.Small_13, MX + Pad + 12, Y + 6,
                       "CuBitOS Boot Signing Authority Fingerprint (SHA-256):", Col_Accent_Amber);
            if CA_Fingerprint'Length > 0 then
               declare
                  Show_Len : constant Natural := Natural'Min (CA_Fingerprint'Length, 64);
               begin
                  Draw_Text (GOP, Boot_Plex_Font.Small_13, MX + Pad + 12, Y + 25,
                             CA_Fingerprint (CA_Fingerprint'First .. CA_Fingerprint'First + Show_Len - 1),
                             Col_Accent_Green);
               end;
            end if;
         end if;

         KX := MX + Pad;
         Draw_Keycap (GOP, KX, MY + MH - 36, "Lt/Rt", "Choose", KX);
         Draw_Keycap (GOP, KX, MY + MH - 36, "Enter", "Confirm", KX);
         Draw_Keycap (GOP, KX, MY + MH - 36, "D",
                      (if Show_Details then "Hide Details" else "Technical Details"), KX);
         Draw_Keycap (GOP, KX, MY + MH - 36, "Esc", "Skip", KX);
      end if;

      Draw_Bevel_Button
        (GOP, MX + Pad, Btn_Y, Btn_W, Btn_H,
         Label    => "Yes - Trust CuBitOS & Restart",
         Selected => Choose_Yes,
         Primary  => True);
      Draw_Bevel_Button
        (GOP, MX + Pad + Btn_W + 16, Btn_Y, Btn_W, Btn_H,
         Label    => "No - Skip for Now",
         Selected => not Choose_Yes,
         Primary  => False);
   end Render_Enroll_Modal;

   procedure Render_Enroll_Text
     (Chain          : CuBit_Trust_Chains.Trust_Chain;
      CA_Fingerprint : String;
      Choose_Yes     : Boolean;
      Show_Details   : Boolean)
   is
      Diagram_Buf : String (1 .. 2048);
      Diagram_Len : Natural := 0;
   begin
      UEFI.Put_Line ("");
      UEFI.Put_Line ("+--------------------------------------------------------------------+");
      UEFI.Put_Line ("| CuBitOS Startup  |  Set Up Secure Boot          [First-Time Setup] |");
      UEFI.Put_Line ("+--------------------------------------------------------------------+");
      UEFI.Put_Line ("  Allow your computer to trust CuBitOS at startup?");
      UEFI.Put_Line ("  Secure Boot is ready for a new signing authority.");
      if Chain.Count > 0 then
         CuBit_Trust_Chains.Format_Text (Chain, Diagram_Buf, Diagram_Len, Show_Details);
         if Diagram_Len > 0 then
            UEFI.Put (Diagram_Buf (1 .. Diagram_Len));
         end if;
      end if;
      if CA_Fingerprint'Length > 0 then
         UEFI.Put ("  CA SHA-256: ");
         UEFI.Put_Line (CA_Fingerprint);
      end if;
      if Choose_Yes then
         UEFI.Put_Line ("  > [Yes - Trust CuBitOS & Restart]    [No - Skip for Now]");
      else
         UEFI.Put_Line ("    [Yes - Trust CuBitOS & Restart]  > [No - Skip for Now]");
      end if;
      UEFI.Put_Line ("----------------------------------------------------------------------");
      UEFI.Put_Line ("Keys: [Left/Right or Tab] Choose  [Enter] Confirm  [D] Details  [Y] Yes  [N] No");
   end Render_Enroll_Text;

   procedure Prompt_Secure_Boot_Enroll
     (GOP            : UEFI.GOP_Info;
      Chain          : CuBit_Trust_Chains.Trust_Chain;
      CA_Fingerprint : String;
      Accepted       : out Boolean)
   is
      Has_GOP      : constant Boolean := Has_Valid_GOP (GOP);
      Choose_Yes   : Boolean := True;
      Show_Details : Boolean := False;
      Key          : UEFI.Input_Key;
      Got_Key      : Boolean;
   begin
      Accepted := False;
      G_Splash_Active := False;
      G_Status_Active := False;
      if Has_GOP then
         G_Active_GOP := GOP;
         Render_Enroll_Modal (GOP, Chain, CA_Fingerprint, True, Show_Details, Full_Redraw => True);
      end if;
      --  Always emit serial prompt too so headless/automated testers can observe it
      Render_Enroll_Text (Chain, CA_Fingerprint, True, Show_Details);

      loop
         UEFI.Read_Key (Key, Got_Key);
         if Got_Key then
            if Key.Unicode_Char = Character'Pos ('y') or else Key.Unicode_Char = Character'Pos ('Y') then
               Accepted := True;
               return;
            elsif Key.Unicode_Char = Character'Pos ('n') or else Key.Unicode_Char = Character'Pos ('N')
              or else Key.Scan_Code = 16#17# or else Key.Unicode_Char = 27
            then
               Accepted := False;
               return;
            elsif Key.Unicode_Char = 13 or else Key.Unicode_Char = 10 then
               Accepted := Choose_Yes;
               return;
            elsif Key.Unicode_Char = Character'Pos ('d') or else Key.Unicode_Char = Character'Pos ('D') then
               Show_Details := not Show_Details;
               if Has_GOP then
                  Render_Enroll_Modal (GOP, Chain, CA_Fingerprint, Choose_Yes, Show_Details, Full_Redraw => True);
               else
                  Render_Enroll_Text (Chain, CA_Fingerprint, Choose_Yes, Show_Details);
               end if;
            elsif Key.Scan_Code in 3 | 4 --  Right / Left arrows
              or else Key.Unicode_Char = 9 --  Tab
              or else Key.Unicode_Char in Character'Pos ('h') | Character'Pos ('l')
            then
               Choose_Yes := not Choose_Yes;
               if Has_GOP then
                  Render_Enroll_Modal (GOP, Chain, CA_Fingerprint, Choose_Yes, Show_Details, Full_Redraw => False);
               else
                  Render_Enroll_Text (Chain, CA_Fingerprint, Choose_Yes, Show_Details);
               end if;
            end if;
         else
            UEFI.Stall_Ms (50);
         end if;
      end loop;
   end Prompt_Secure_Boot_Enroll;

end Boot_Picker;
