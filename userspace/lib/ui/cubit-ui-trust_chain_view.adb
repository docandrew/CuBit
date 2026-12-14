------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces; use Interfaces;
with CuBit.UI_Metrics;

package body CuBit.UI.Trust_Chain_View is

   package M renames CuBit.UI_Metrics;

   Conn_H : constant Natural := M.Control_Height;

   procedure Put_Str (Src : String; Dst : out String; Len : out Natural) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Put_Str;

   procedure Set_Card
     (Model       : in out Chain_Model;
      Index       : Positive;
      Subject     : String;
      Relation    : String;
      Summary     : String;
      Fingerprint : String := "";
      Technical   : String := "";
      Status      : Card_Status := Trusted)
   is
   begin
      if Index > Max_Links then
         return;
      end if;
      if Index > Model.Count then
         Model.Count := Index;
      end if;
      Put_Str (Subject, Model.Cards (Index).Subject, Model.Cards (Index).Subject_Len);
      Put_Str (Relation, Model.Cards (Index).Relation, Model.Cards (Index).Relation_Len);
      Put_Str (Summary, Model.Cards (Index).Summary, Model.Cards (Index).Summary_Len);
      Put_Str (Fingerprint, Model.Cards (Index).Fingerprint, Model.Cards (Index).Fingerprint_Len);
      Put_Str (Technical, Model.Cards (Index).Technical, Model.Cards (Index).Technical_Len);
      Model.Cards (Index).Status := Status;
   end Set_Card;

   --  Native CuBit.UI.Widgets.Badge tint formula: blends Base 15% toward Toward
   --  so status badges keep >= 4.5:1 text contrast on both light and dark themes.
   function Tint (Base, Toward : Color; Percent : Natural := 15) return Color is
      Result : Color := 0;
   begin
      for Shift in 0 .. 2 loop
         declare
            Bits : constant Natural := 8 * Shift;
            B    : constant Natural := Natural (Shift_Right (Base, Bits) and 16#FF#);
            T    : constant Natural := Natural (Shift_Right (Toward, Bits) and 16#FF#);
         begin
            Result := Result or Shift_Left
              (Color ((B * (100 - Percent) + T * Percent) / 100), Bits);
         end;
      end loop;
      return Result or 16#FF00_0000#;
   end Tint;

   function Status_Color (S : Card_Status; Colors : CuBit.UI.Theme) return Color is
     (case S is
        when Trusted        => Colors.good,
        when Needs_Approval => Colors.accent,
        when Dev_Build      => Colors.selection,
        when Blocked        => Colors.danger);

   function Card_Height
     (E            : Card_Entry;
      Show_Details : Boolean) return Natural
   is
      LH : constant Natural := Natural'Max (16, UI_Text_Height);
      H  : Natural := M.Space_S + LH + M.Space_XS + LH + M.Space_S;
   begin
      if E.Fingerprint_Len > 0 then
         H := H + LH + 2;
      end if;
      if Show_Details and then E.Technical_Len > 0 then
         H := H + LH + 2;
      end if;
      return H;
   end Card_Height;

   function Measure_Height
     (Model        : Chain_Model;
      Show_Details : Boolean := False) return Natural
   is
      Total : Natural := 0;
   begin
      for I in 1 .. Model.Count loop
         if I > 1 and then Model.Cards (I).Relation_Len > 0 then
            Total := Total + Conn_H;
         elsif I > 1 then
            Total := Total + M.Space_S;
         end if;
         Total := Total + Card_Height (Model.Cards (I), Show_Details);
      end loop;
      return Total;
   end Measure_Height;

   --  Native themed status badge matching CuBit.UI.Widgets.Badge (15% tint
   --  fill over Colors.face, 1px status border, Colors.text foreground).
   procedure Draw_Badge
     (C      : CuBit.UI.Canvas;
      X, Y   : Natural;
      Label  : String;
      Accent : Color;
      Colors : CuBit.UI.Theme)
   is
      TW   : constant Natural := UI_Text_Width (Label);
      TH   : constant Natural := UI_Text_Height;
      PW   : constant Natural := TW + 2 * M.Space_S;
      PH   : constant Natural := Natural'Max (20, TH + M.Space_XS);
      Fill : constant Color := Tint (Colors.face, Accent, 15);
   begin
      Fill_Rect (C, (X, Y, PW, PH), Fill);
      Stroke_Rect (C, (X, Y, PW, PH), Accent, Accent);
      Draw_UI_Text_Transparent (C, X + M.Space_S, Y + (PH - TH) / 2, Label, Colors.text);
   end Draw_Badge;

   procedure Draw_Chain
     (C            : CuBit.UI.Canvas;
      X            : Natural;
      Origin_Y     : Integer;
      Width        : Natural;
      Colors       : CuBit.UI.Theme;
      Model        : Chain_Model;
      Show_Details : Boolean := False)
   is
      LH     : constant Natural := Natural'Max (16, UI_Text_Height);
      Cur_Y  : Integer := Origin_Y;
      Stem_X : constant Natural := X + M.Space_L + M.Space_S;
   begin
      if Width < 40 or else Model.Count = 0 then
         return;
      end if;

      for I in 1 .. Model.Count loop
         declare
            E      : Card_Entry renames Model.Cards (I);
            CH     : constant Natural := Card_Height (E, Show_Details);
            S_Col  : constant Color := Status_Color (E.Status, Colors);
            V_Text : constant String := Status_Label (E.Status);
            V_W    : constant Natural := UI_Text_Width (V_Text) + 2 * M.Space_S;
            Line_Y : Integer;
            Max_W  : constant Natural := (if Width > 32 then Width - 32 else 1);
            Sub_W  : constant Natural := (if Width > V_W + 44 then Width - V_W - 44 else 1);
         begin
            if I > 1 then
               if E.Relation_Len > 0 then
                  if Cur_Y >= 0 then
                     declare
                        UY : constant Natural := Natural (Cur_Y);
                     begin
                        Fill_Rect (C, (Stem_X - 1, UY + 2, 3, Conn_H - 10), S_Col);
                        Fill_Rect (C, (Stem_X - 5, UY + Conn_H - 8, 11, 2), S_Col);
                        Fill_Rect (C, (Stem_X - 3, UY + Conn_H - 6, 7, 2), S_Col);
                        Fill_Rect (C, (Stem_X - 1, UY + Conn_H - 4, 3, 2), S_Col);
                        Draw_Badge
                          (C, Stem_X + M.Space_M, UY + (Conn_H - Natural'Max (20, LH + M.Space_XS)) / 2,
                           E.Relation (1 .. E.Relation_Len), S_Col, Colors);
                     end;
                  end if;
                  Cur_Y := Cur_Y + Conn_H;
               else
                  Cur_Y := Cur_Y + M.Space_S;
               end if;
            end if;

            if Cur_Y >= 0 then
               declare
                  UY : constant Natural := Natural (Cur_Y);
               begin
                  --  Native 3D beveled raised card + themed status stripe
                  Draw_Raised_Box (C, (X, UY, Width, CH), Colors);
                  Fill_Rect (C, (X + 2, UY + 2, 4, (if CH > 4 then CH - 4 else 1)), S_Col);

                  --  Row 1: Plain-English subject + right-aligned native status badge
                  Draw_Emphasis_Text_Transparent
                    (C, X + 14, UY + M.Space_S,
                     Fit_UI_Text (E.Subject (1 .. E.Subject_Len), Sub_W),
                     Colors.text);
                  if Width > V_W + 24 then
                     Draw_Badge (C, X + Width - V_W - M.Space_S, UY + M.Space_XS + 2, V_Text, S_Col, Colors);
                  end if;

                  --  Row 2+: Plain-English summary, optional fingerprint, optional technical details
                  Line_Y := Cur_Y + M.Space_S + LH + M.Space_XS;
                  if E.Summary_Len > 0 then
                     Draw_UI_Text_Transparent
                       (C, X + 14, Natural (Line_Y),
                        Fit_UI_Text (E.Summary (1 .. E.Summary_Len), Max_W),
                        Colors.muted);
                     Line_Y := Line_Y + LH + 2;
                  end if;
                  if E.Fingerprint_Len > 0 then
                     Draw_Code_Text_Transparent
                       (C, X + 14, Natural (Line_Y),
                        Fit_Code_Text (E.Fingerprint (1 .. E.Fingerprint_Len), Max_W),
                        Colors.good);
                     Line_Y := Line_Y + LH + 2;
                  end if;
                  if Show_Details and then E.Technical_Len > 0 then
                     Draw_Code_Text_Transparent
                       (C, X + 14, Natural (Line_Y),
                        Fit_Code_Text (E.Technical (1 .. E.Technical_Len), Max_W),
                        Colors.muted);
                  end if;
               end;
            end if;

            Cur_Y := Cur_Y + CH;
         end;
      end loop;
   end Draw_Chain;

   procedure Draw_OS_Verify_Strip
     (C             : CuBit.UI.Canvas;
      Bounds        : CuBit.UI.Rect;
      Colors        : CuBit.UI.Theme;
      Code_Text     : String;
      Paired        : Boolean;
      Remaining_Sec : Natural;
      Period_Sec    : Positive := 30)
   is
      Box_W   : constant Natural := Natural'Min (168, Bounds.w / 3);
      Box_H   : constant Natural := (if Bounds.h > 2 * M.Space_S then Bounds.h - 2 * M.Space_S else 1);
      Box_X   : constant Natural :=
        (if Bounds.w > Box_W + M.Space_M then Bounds.x + Bounds.w - Box_W - M.Space_S else Bounds.x);
      Box_Y   : constant Natural := Bounds.y + M.Space_S;
      Left_W  : constant Natural := (if Box_X > Bounds.x + 24 then Box_X - Bounds.x - 24 else 1);
      LH      : constant Natural := Natural'Max (16, UI_Text_Height);
      Accent  : constant Color := (if Paired then Colors.good else Colors.accent);
      Rem_Cl  : constant Natural := Natural'Min (Remaining_Sec, Period_Sec);
      Pct     : constant Natural := (Rem_Cl * 100) / Period_Sec;

      function Format_Rem (S : Natural) return String is
         Img : constant String := Natural'Image (S);
      begin
         return Img (Img'First + 1 .. Img'Last) & "s";
      end Format_Rem;
   begin
      if Bounds.w < 80 or else Bounds.h < 36 then
         return;
      end if;

      --  Native 3D beveled raised box tinted slightly toward status accent
      Draw_Raised_Box (C, Bounds, Colors);
      Fill_Rect (C, (Bounds.x + 2, Bounds.y + 2, Bounds.w - 4, Bounds.h - 4),
                 Tint (Colors.face, Accent, 10));
      Fill_Rect (C, (Bounds.x + 2, Bounds.y + 2, 4, Bounds.h - 4), Accent);

      Draw_Emphasis_Text_Transparent
        (C, Bounds.x + 14, Bounds.y + M.Space_S,
         Fit_UI_Text
           ((if Paired then "Verify this prompt is really from CuBitOS"
             else "OS Authenticity Code (pair in Settings > Security)"),
            Left_W),
         Colors.text);
      Draw_UI_Text_Transparent
        (C, Bounds.x + 14, Bounds.y + M.Space_S + LH + 2,
         Fit_UI_Text
           ((if Paired then "Match this code with your phone's authenticator app."
             else "Apps cannot read or forge this code; pair your phone to verify."),
            Left_W),
         Colors.muted);
      if Bounds.h >= 12 + LH * 3 then
         Draw_UI_Text_Transparent
           (C, Bounds.x + 14, Bounds.y + M.Space_S + (LH + 2) * 2,
            Fit_UI_Text ("If the code does not match, cancel immediately.", Left_W),
            Colors.muted);
      end if;

      --  Native sunken 3D well with live 6-digit OS-to-User TOTP code + countdown bar
      Draw_Sunken_Box (C, (Box_X, Box_Y, Box_W, Box_H), Colors.field, Colors);
      declare
         CW : constant Natural := Code_Text_Width (Code_Text);
         TX : constant Natural := Box_X + (if Box_W > CW then (Box_W - CW) / 2 else 4);
      begin
         Draw_Code_Text_Transparent (C, TX, Box_Y + M.Space_XS + 2, Code_Text, Colors.text);
      end;
      if Box_W > 56 and then Box_H > 32 then
         declare
            Rem_Str : constant String := Format_Rem (Rem_Cl);
            Bar_W   : constant Natural := Box_W - 48;
         begin
            Draw_Sunken_Bar
              (C, (Box_X + 10, Box_Y + Box_H - 13, Bar_W, 7), Colors, Pct, Accent);
            Draw_UI_Text_Transparent
              (C, Box_X + 14 + Bar_W, Box_Y + Box_H - 17, Rem_Str, Colors.muted);
         end;
      end if;
   end Draw_OS_Verify_Strip;

end CuBit.UI.Trust_Chain_View;
