------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.UI.Trust_Chain_View is

   Col_Green    : constant Color := 16#FF66_DA8A#;
   Col_Amber    : constant Color := 16#FFF4_BE50#;
   Col_Lavender : constant Color := 16#FFB9_A2FF#;
   Col_Red      : constant Color := 16#FFF0_6E6E#;
   Col_Teal     : constant Color := 16#FF3F_F0D6#;
   Col_Teal_Top : constant Color := 16#FF14_2E38#;
   Col_Teal_Bot : constant Color := 16#FF0E_202A#;
   Col_Well     : constant Color := 16#FF0E_141E#;
   Col_Badge_Bg : constant Color := 16#FF12_2234#;

   Conn_H : constant Natural := 28;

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

   function Status_Color (S : Card_Status) return Color is
     (case S is
        when Trusted        => Col_Green,
        when Needs_Approval => Col_Amber,
        when Dev_Build      => Col_Lavender,
        when Blocked        => Col_Red);

   function Card_Height
     (E            : Card_Entry;
      Show_Details : Boolean) return Natural
   is
      LH : constant Natural := Natural'Max (16, UI_Text_Height);
      H  : Natural := 12 + LH + 4 + LH + 10;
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
            Total := Total + 8;
         end if;
         Total := Total + Card_Height (Model.Cards (I), Show_Details);
      end loop;
      return Total;
   end Measure_Height;

   procedure Draw_Pill
     (C      : CuBit.UI.Canvas;
      X, Y   : Natural;
      Label  : String;
      FG     : Color;
      Colors : CuBit.UI.Theme)
   is
      TW : constant Natural := UI_Text_Width (Label);
      TH : constant Natural := UI_Text_Height;
      PW : constant Natural := TW + 14;
      PH : constant Natural := Natural'Max (20, TH + 4);
   begin
      Fill_Rect (C, (X, Y, PW, PH), Col_Badge_Bg);
      Stroke_Rect (C, (X, Y, PW, PH), Colors.highlight, Colors.shadow);
      Draw_UI_Text_Transparent (C, X + 7, Y + (PH - TH) / 2, Label, FG);
   end Draw_Pill;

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
      Stem_X : constant Natural := X + 26;
      Top_C  : constant Color := Scale_Color (Colors.panel, 114, 100);
      Bot_C  : constant Color := Scale_Color (Colors.panel, 86, 100);
   begin
      if Width < 40 or else Model.Count = 0 then
         return;
      end if;

      for I in 1 .. Model.Count loop
         declare
            E      : Card_Entry renames Model.Cards (I);
            CH     : constant Natural := Card_Height (E, Show_Details);
            S_Col  : constant Color := Status_Color (E.Status);
            V_Text : constant String := Status_Label (E.Status);
            V_W    : constant Natural := UI_Text_Width (V_Text) + 14;
            Line_Y : Integer;
            Max_W  : constant Natural := (if Width > 32 then Width - 32 else 1);
            Sub_W  : constant Natural := (if Width > V_W + 44 then Width - V_W - 44 else 1);
         begin
            if I > 1 then
               if E.Relation_Len > 0 then
                  if Cur_Y >= 0 then
                     declare
                        Rel_Col : constant Color :=
                          (if E.Status = Needs_Approval then Col_Amber else Col_Teal);
                        UY : constant Natural := Natural (Cur_Y);
                     begin
                        Fill_Rect (C, (Stem_X - 1, UY + 2, 3, Conn_H - 10), Rel_Col);
                        Fill_Rect (C, (Stem_X - 5, UY + Conn_H - 8, 11, 2), Rel_Col);
                        Fill_Rect (C, (Stem_X - 3, UY + Conn_H - 6, 7, 2), Rel_Col);
                        Fill_Rect (C, (Stem_X - 1, UY + Conn_H - 4, 3, 2), Rel_Col);
                        Draw_Pill (C, Stem_X + 14, UY + 4,
                                   E.Relation (1 .. E.Relation_Len), Rel_Col, Colors);
                     end;
                  end if;
                  Cur_Y := Cur_Y + Conn_H;
               else
                  Cur_Y := Cur_Y + 8;
               end if;
            end if;

            if Cur_Y >= 0 then
               declare
                  UY : constant Natural := Natural (Cur_Y);
               begin
                  --  3D beveled provenance card with vertical gradient + left accent bar
                  Fill_Vertical_Gradient (C, (X, UY, Width, CH), Top_C, Bot_C);
                  Stroke_Rect (C, (X, UY, Width, CH), Colors.highlight, Colors.shadow);
                  Fill_Rect (C, (X + 2, UY + 2, 4, (if CH > 4 then CH - 4 else 1)), S_Col);

                  --  Row 1: Plain-English subject + right-aligned status pill
                  Draw_Emphasis_Text_Transparent
                    (C, X + 14, UY + 8,
                     Fit_UI_Text (E.Subject (1 .. E.Subject_Len), Sub_W),
                     Colors.text);
                  if Width > V_W + 24 then
                     Draw_Pill (C, X + Width - V_W - 10, UY + 7, V_Text, S_Col, Colors);
                  end if;

                  --  Row 2+: Plain-English summary, optional fingerprint, optional technical details
                  Line_Y := Cur_Y + 10 + LH + 2;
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
                        Col_Green);
                     Line_Y := Line_Y + LH + 2;
                  end if;
                  if Show_Details and then E.Technical_Len > 0 then
                     Draw_Code_Text_Transparent
                       (C, X + 14, Natural (Line_Y),
                        Fit_Code_Text (E.Technical (1 .. E.Technical_Len), Max_W),
                        Col_Lavender);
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
      Box_H   : constant Natural := (if Bounds.h > 16 then Bounds.h - 16 else 1);
      Box_X   : constant Natural :=
        (if Bounds.w > Box_W + 12 then Bounds.x + Bounds.w - Box_W - 10 else Bounds.x);
      Box_Y   : constant Natural := Bounds.y + 8;
      Left_W  : constant Natural := (if Box_X > Bounds.x + 24 then Box_X - Bounds.x - 24 else 1);
      LH      : constant Natural := Natural'Max (16, UI_Text_Height);
      Accent  : constant Color := (if Paired then Col_Teal else Col_Amber);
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

      Fill_Vertical_Gradient (C, Bounds, Col_Teal_Top, Col_Teal_Bot);
      Stroke_Rect (C, Bounds, Accent, Accent);
      Fill_Rect (C, (Bounds.x + 2, Bounds.y + 2, 4, Bounds.h - 4), Accent);

      Draw_Emphasis_Text_Transparent
        (C, Bounds.x + 14, Bounds.y + 7,
         Fit_UI_Text
           ((if Paired then "Check that this prompt is really from CuBitOS"
             else "OS Authenticity Code (pair in Settings > Security)"),
            Left_W),
         Accent);
      Draw_UI_Text_Transparent
        (C, Bounds.x + 14, Bounds.y + 9 + LH,
         Fit_UI_Text
           ((if Paired then "Match this 6-digit code with your phone or YubiKey before approving."
             else "Apps cannot read or forge this compositor code; pair your phone to verify."),
            Left_W),
         Colors.text);
      if Bounds.h >= 12 + LH * 3 then
         Draw_UI_Text_Transparent
           (C, Bounds.x + 14, Bounds.y + 10 + LH * 2,
            Fit_UI_Text ("If the code does not match, cancel immediately.", Left_W),
            Colors.muted);
      end if;

      --  Sunken 3D LCD well with live 6-digit OS-to-User TOTP code + countdown bar
      Draw_Sunken_Box (C, (Box_X, Box_Y, Box_W, Box_H), Col_Well, Colors);
      declare
         CW : constant Natural := Code_Text_Width (Code_Text);
         TX : constant Natural := Box_X + (if Box_W > CW then (Box_W - CW) / 2 else 4);
      begin
         Draw_Code_Text_Transparent (C, TX, Box_Y + 7, Code_Text, Accent);
      end;
      if Box_W > 56 and then Box_H > 32 then
         declare
            Rem_Str : constant String := Format_Rem (Rem_Cl);
            Bar_W   : constant Natural := Box_W - 48;
         begin
            Draw_Sunken_Bar
              (C, (Box_X + 10, Box_Y + Box_H - 14, Bar_W, 7), Colors, Pct, Accent);
            Draw_UI_Text_Transparent
              (C, Box_X + 14 + Bar_W, Box_Y + Box_H - 18, Rem_Str, Colors.muted);
         end;
      end if;
   end Draw_OS_Verify_Strip;

end CuBit.UI.Trust_Chain_View;
