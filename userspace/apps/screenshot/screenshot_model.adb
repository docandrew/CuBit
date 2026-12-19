------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Screenshot_Model: non-destructive markup baking, fast
--  pure-Ada BFS flood-fill background cutout with edge feathering, crop,
--  realistic demo capture generator, and lossless QOI RGBA encoder.
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements;

package body Screenshot_Model is

   --  Bounded static BFS queue & visited array (lives in BSS, zero stack use,
   --  zero per-call heap allocation!).
   Queue_Cap : constant Positive := Max_Img_Pixels;
   type Queue_Array is array (0 .. Queue_Cap - 1) of Unsigned_32;
   type Visited_Array is array (0 .. Max_Img_Pixels - 1) of Boolean with Pack;
   type Byte_Grid is array (0 .. Max_Img_Pixels - 1) of Unsigned_8;

   BFS_Queue   : Queue_Array;
   BFS_Visited : Visited_Array := [others => False];
   Cut_Mask    : Byte_Grid := [others => 0];

   function Mode_Label (Mode : Capture_Mode) return String is
   begin
      case Mode is
         when Mode_Region      => return "Region";
         when Mode_Window      => return "Window";
         when Mode_Full_Screen => return "Full";
      end case;
   end Mode_Label;

   function Tool_Label (Tool : Markup_Tool) return String is
   begin
      case Tool is
         when Tool_Crop      => return "Crop";
         when Tool_Arrow     => return "Arrow";
         when Tool_Box       => return "Box";
         when Tool_Highlight => return "Highlight";
         when Tool_Redact    => return "Redact";
         when Tool_Cutout_BG => return "Cutout BG";
      end case;
   end Tool_Label;

   function Ink_RGB (Ink : Ink_Color) return Unsigned_32 is
   begin
      case Ink is
         when Ink_Red     => return 16#E03131#;
         when Ink_Amber   => return 16#F59E0B#;
         when Ink_Cobalt  => return 16#2563EB#;
         when Ink_Emerald => return 16#16A34A#;
         when Ink_Black   => return 16#14181F#;
      end case;
   end Ink_RGB;

   function Ink_Label (Ink : Ink_Color) return String is
   begin
      case Ink is
         when Ink_Red     => return "Red";
         when Ink_Amber   => return "Amber";
         when Ink_Cobalt  => return "Blue";
         when Ink_Emerald => return "Green";
         when Ink_Black   => return "Black";
      end case;
   end Ink_Label;

   procedure Push_History
     (M        : in out Model_State;
      Time_Lbl : String;
      Cap_Mode : Capture_Mode;
      W, H     : Natural;
      Cutout   : Boolean)
   is
      N : constant Natural := Natural'Min (8, Time_Lbl'Length);
   begin
      --  Shift down newest-first.
      for I in reverse 2 .. Max_History loop
         M.History (I) := M.History (I - 1);
      end loop;
      M.History (1).Active := True;
      M.History (1).Id := M.Next_Cap_Id;
      M.Next_Cap_Id := M.Next_Cap_Id + 1;
      M.History (1).Time_Str := [others => ' '];
      if N > 0 then
         M.History (1).Time_Str (1 .. N) := Time_Lbl (Time_Lbl'First .. Time_Lbl'First + N - 1);
      end if;
      M.History (1).Time_Len := N;
      M.History (1).Mode := Cap_Mode;
      M.History (1).Width := W;
      M.History (1).Height := H;
      M.History (1).BG_Removed := Cutout;
      if M.History_Count < Max_History then
         M.History_Count := M.History_Count + 1;
      end if;
      M.Selected_Hist := 1;
   end Push_History;

   procedure Sync_Original_Backup (M : in out Model_State) is
      Total : constant Natural := M.Img_W * M.Img_H;
   begin
      if M.Pixels /= null and then M.Saved_Pixels /= null and then Total > 0 then
         M.Saved_Pixels (0 .. Total - 1) := M.Pixels (0 .. Total - 1);
      end if;
   end Sync_Original_Backup;

   procedure Recompute_Transparent_Pct (M : in out Model_State) is
      Total : constant Natural := M.Img_W * M.Img_H;
      Trans : Natural := 0;
   begin
      if M.Pixels = null or else Total = 0 then
         M.Transparent_Pct := 0;
         return;
      end if;
      for I in 0 .. Total - 1 loop
         if Shift_Right (M.Pixels (I), 24) < 128 then
            Trans := Trans + 1;
         end if;
      end loop;
      M.Transparent_Pct := (Trans * 100) / Total;
   end Recompute_Transparent_Pct;

   ---------------------------------------------------------------------------
   --  Pixel Drawing Helpers on ARGB Buffers (for demo capture & baking)
   ---------------------------------------------------------------------------
   procedure Put_Px (Buf : in out Pixel_Array; W, H : Natural; X, Y : Integer; ARGB : Unsigned_32) is
   begin
      if X >= 0 and then X < Integer (W) and then Y >= 0 and then Y < Integer (H) then
         Buf (Natural (Y) * W + Natural (X)) := ARGB;
      end if;
   end Put_Px;

   procedure Blend_Px (Buf : in out Pixel_Array; W, H : Natural; X, Y : Integer; RGB : Unsigned_32; Alpha : Unsigned_8) is
   begin
      if X < 0 or else X >= Integer (W) or else Y < 0 or else Y >= Integer (H) then
         return;
      end if;
      declare
         Idx : constant Natural := Natural (Y) * W + Natural (X);
         Dst : constant Unsigned_32 := Buf (Idx);
         SA  : constant Unsigned_32 := Unsigned_32 (Alpha);
         Inv : constant Unsigned_32 := 255 - SA;
         SR  : constant Unsigned_32 := Shift_Right (RGB, 16) and 16#FF#;
         SG  : constant Unsigned_32 := Shift_Right (RGB, 8) and 16#FF#;
         SB  : constant Unsigned_32 := RGB and 16#FF#;
         DR  : constant Unsigned_32 := Shift_Right (Dst, 16) and 16#FF#;
         DG  : constant Unsigned_32 := Shift_Right (Dst, 8) and 16#FF#;
         DB  : constant Unsigned_32 := Dst and 16#FF#;
         DA  : constant Unsigned_32 := Shift_Right (Dst, 24) and 16#FF#;
         OR_C : constant Unsigned_32 := (SR * SA + DR * Inv) / 255;
         OG_C : constant Unsigned_32 := (SG * SA + DG * Inv) / 255;
         OB_C : constant Unsigned_32 := (SB * SA + DB * Inv) / 255;
      begin
         Buf (Idx) := Shift_Left (Unsigned_32'Max (DA, SA), 24)
           or Shift_Left (OR_C, 16) or Shift_Left (OG_C, 8) or OB_C;
      end;
   end Blend_Px;

   procedure Fill_Box (Buf : in out Pixel_Array; W, H : Natural; X, Y, BW, BH : Natural; ARGB : Unsigned_32) is
   begin
      for PY in Y .. Natural'Min (H - 1, Y + BH - 1) loop
         for PX in X .. Natural'Min (W - 1, X + BW - 1) loop
            Buf (PY * W + PX) := ARGB;
         end loop;
      end loop;
   end Fill_Box;

   procedure Stroke_Box (Buf : in out Pixel_Array; W, H : Natural; X, Y, BW, BH, Thick : Natural; ARGB : Unsigned_32) is
   begin
      if BW < 2 or else BH < 2 then
         return;
      end if;
      Fill_Box (Buf, W, H, X, Y, BW, Natural'Min (Thick, BH), ARGB);
      Fill_Box (Buf, W, H, X, Y + BH - Natural'Min (Thick, BH), BW, Natural'Min (Thick, BH), ARGB);
      Fill_Box (Buf, W, H, X, Y, Natural'Min (Thick, BW), BH, ARGB);
      Fill_Box (Buf, W, H, X + BW - Natural'Min (Thick, BW), Y, Natural'Min (Thick, BW), BH, ARGB);
   end Stroke_Box;

   procedure Draw_Line_Px
     (Buf : in out Pixel_Array; W, H : Natural;
      X0, Y0, X1, Y1 : Integer; Thick : Positive; ARGB : Unsigned_32)
   is
      DX  : constant Integer := abs (X1 - X0);
      DY  : constant Integer := abs (Y1 - Y0);
      SX  : constant Integer := (if X0 < X1 then 1 else -1);
      SY  : constant Integer := (if Y0 < Y1 then 1 else -1);
      Err : Integer := DX - DY;
      X   : Integer := X0;
      Y   : Integer := Y0;
      E2  : Integer;
      Rad : constant Integer := Integer (Thick / 2);
   begin
      loop
         for OY in -Rad .. Rad loop
            for OX in -Rad .. Rad loop
               Put_Px (Buf, W, H, X + OX, Y + OY, ARGB);
            end loop;
         end loop;
         exit when X = X1 and then Y = Y1;
         E2 := Err * 2;
         if E2 > -DY then
            Err := Err - DY;
            X := X + SX;
         end if;
         if E2 < DX then
            Err := Err + DX;
            Y := Y + SY;
         end if;
      end loop;
   end Draw_Line_Px;

   procedure Draw_Arrow_Px
     (Buf : in out Pixel_Array; W, H : Natural;
      X0, Y0, X1, Y1 : Integer; ARGB : Unsigned_32)
   is
      DX : constant Integer := X1 - X0;
      DY : constant Integer := Y1 - Y0;
      Len2 : constant Integer := DX * DX + DY * DY;
   begin
      Draw_Line_Px (Buf, W, H, X0, Y0, X1, Y1, 3, ARGB);
      if Len2 < 25 then
         return;
      end if;
      --  Integer approximate sqrt for arrowhead direction vector.
      declare
         L : Integer := 1;
      begin
         while (L + 1) * (L + 1) <= Len2 loop
            L := L + 1;
         end loop;
         declare
            UX : constant Integer := (DX * 14) / L;
            UY : constant Integer := (DY * 14) / L;
            PX : constant Integer := ((-DY) * 7) / L;
            PY : constant Integer := (DX * 7) / L;
            W1_X : constant Integer := X1 - UX + PX;
            W1_Y : constant Integer := Y1 - UY + PY;
            W2_X : constant Integer := X1 - UX - PX;
            W2_Y : constant Integer := Y1 - UY - PY;
         begin
            Draw_Line_Px (Buf, W, H, X1, Y1, W1_X, W1_Y, 3, ARGB);
            Draw_Line_Px (Buf, W, H, X1, Y1, W2_X, W2_Y, 3, ARGB);
            Draw_Line_Px (Buf, W, H, W1_X, W1_Y, W2_X, W2_Y, 2, ARGB);
         end;
      end;
   end Draw_Arrow_Px;

   ---------------------------------------------------------------------------
   --  Realistic Demo Capture (clean CuBit Alloy workstation window on backdrop)
   ---------------------------------------------------------------------------
   procedure Capture_Demo
     (M                     : in out Model_State;
      Cap_Mode              : Capture_Mode;
      With_Demo_Annotations : Boolean := False)
   is
      W : constant Positive := (case Cap_Mode is
                                   when Mode_Region      => 740,
                                   when Mode_Window      => 680,
                                   when Mode_Full_Screen => 800);
      H : constant Positive := (case Cap_Mode is
                                   when Mode_Region      => 460,
                                   when Mode_Window      => 440,
                                   when Mode_Full_Screen => 500);
   begin
      if M.Pixels = null then
         M.Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      end if;
      if M.Saved_Pixels = null then
         M.Saved_Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      end if;

      M.Img_W := W;
      M.Img_H := H;
      M.Has_Image := True;
      M.Mode := Cap_Mode;
      M.BG_Cutout_Done := False;
      M.Transparent_Pct := 0;
      M.Ann_Count := 0;
      for I in 1 .. Max_Annotations loop
         M.Annotations (I).Active := False;
      end loop;

      --  1. Clean studio slate-blue backdrop (ideal for testing Auto Remove BG!)
      for PY in 0 .. H - 1 loop
         declare
            R_C : constant Unsigned_32 := 40 + Unsigned_32 ((PY * 8) / H);
            G_C : constant Unsigned_32 := 52 + Unsigned_32 ((PY * 10) / H);
            B_C : constant Unsigned_32 := 68 + Unsigned_32 ((PY * 12) / H);
            Col : constant Unsigned_32 := 16#FF00_0000# or Shift_Left (R_C, 16) or Shift_Left (G_C, 8) or B_C;
         begin
            for PX in 0 .. W - 1 loop
               M.Pixels (PY * W + PX) := Col;
            end loop;
         end;
      end loop;

      --  2. Crisp Alloy workstation window inside the capture
      declare
         WX : constant Natural := (W - 560) / 2;
         WY : constant Natural := (H - 320) / 2;
         WW : constant Natural := 560;
         WH : constant Natural := 320;
      begin
         --  Subtle drop shadow
         Fill_Box (M.Pixels.all, W, H, WX + 6, WY + 6, WW, WH, 16#FF1E2630#);
         --  Window body (Alloy cool silver)
         Fill_Box (M.Pixels.all, W, H, WX, WY, WW, WH, 16#FFE4E9EF#);
         Stroke_Box (M.Pixels.all, W, H, WX, WY, WW, WH, 2, 16#FF6B7B8C#);
         --  Alloy teal titlebar
         Fill_Box (M.Pixels.all, W, H, WX + 2, WY + 2, WW - 4, 30, 16#FF256E80#);
         Fill_Box (M.Pixels.all, W, H, WX + 12, WY + 10, 12, 12, 16#FFFFD84D#); -- mini icon
         Fill_Box (M.Pixels.all, W, H, WX + 32, WY + 13, 140, 6, 16#FFE6F2F5#); -- title bar line
         --  Window controls (min/max/close)
         Fill_Box (M.Pixels.all, W, H, WX + WW - 70, WY + 8, 18, 16, 16#FFD0DCE5#);
         Fill_Box (M.Pixels.all, W, H, WX + WW - 48, WY + 8, 18, 16, 16#FFD0DCE5#);
         Fill_Box (M.Pixels.all, W, H, WX + WW - 26, WY + 8, 18, 16, 16#FFD0DCE5#);

         --  Inner sunken dark code/terminal editor pane + live metrics sidebar
         Fill_Box (M.Pixels.all, W, H, WX + 12, WY + 42, WW - 24, WH - 54, 16#FF141A23#);
         Stroke_Box (M.Pixels.all, W, H, WX + 12, WY + 42, WW - 24, WH - 54, 1, 16#FF475569#);
         --  Subtle editor tab strip
         Fill_Box (M.Pixels.all, W, H, WX + 13, WY + 43, WW - 26, 22, 16#FF1E2734#);
         Fill_Box (M.Pixels.all, W, H, WX + 18, WY + 46, 108, 18, 16#FF256E80#);
         Fill_Box (M.Pixels.all, W, H, WX + 28, WY + 53, 84, 5, 16#FFE2E8F0#);
         Fill_Box (M.Pixels.all, W, H, WX + 132, WY + 48, 92, 15, 16#FF273242#);
         Fill_Box (M.Pixels.all, W, H, WX + 142, WY + 53, 66, 5, 16#FF94A3B8#);
         --  Line number gutter
         Fill_Box (M.Pixels.all, W, H, WX + 13, WY + 65, 34, WH - 78, 16#FF18202B#);
         for Ln in 0 .. 11 loop
            Fill_Box (M.Pixels.all, W, H, WX + 22, WY + 76 + Ln * 18, 14, 5, 16#FF475569#);
         end loop;
         --  Syntax-highlighted SPARK/Ada code tokens (keywords teal, strings emerald, identifiers light)
         Fill_Box (M.Pixels.all, W, H, WX + 58, WY + 75, 56, 7, 16#FF38BDF8#);
         Fill_Box (M.Pixels.all, W, H, WX + 122, WY + 75, 128, 7, 16#FFF1F5F9#);
         Fill_Box (M.Pixels.all, W, H, WX + 258, WY + 75, 42, 7, 16#FF38BDF8#);

         Fill_Box (M.Pixels.all, W, H, WX + 74, WY + 93, 44, 7, 16#FF94A3B8#);
         Fill_Box (M.Pixels.all, W, H, WX + 126, WY + 93, 180, 7, 16#FF4ADE80#);

         --  Sensitive API key / token line (redacted cleanly by demo Redact annotation!)
         Fill_Box (M.Pixels.all, W, H, WX + 74, WY + 111, 58, 7, 16#FFFBBF24#);
         Fill_Box (M.Pixels.all, W, H, WX + 140, WY + 111, 200, 7, 16#FFF87171#);

         Fill_Box (M.Pixels.all, W, H, WX + 58, WY + 129, 46, 7, 16#FF38BDF8#);
         Fill_Box (M.Pixels.all, W, H, WX + 74, WY + 147, 94, 7, 16#FFE2E8F0#);
         Fill_Box (M.Pixels.all, W, H, WX + 176, WY + 147, 72, 7, 16#FF38BDF8#);
         Fill_Box (M.Pixels.all, W, H, WX + 256, WY + 147, 84, 7, 16#FF4ADE80#);

         Fill_Box (M.Pixels.all, W, H, WX + 74, WY + 165, 134, 7, 16#FFE2E8F0#);
         Fill_Box (M.Pixels.all, W, H, WX + 216, WY + 165, 68, 7, 16#FFFBBF24#);

         --  Bottom live profiler / frame-latency histogram inside the snipped IDE window
         Fill_Box (M.Pixels.all, W, H, WX + 58, WY + 194, WW - 86, 98, 16#FF1B2430#);
         Stroke_Box (M.Pixels.all, W, H, WX + 58, WY + 194, WW - 86, 98, 1, 16#FF334155#);
         for K in 0 .. 11 loop
            declare
               Bar_H : constant Natural := 18 + ((K * 17 + 13) mod 58);
               Bar_C : constant Unsigned_32 :=
                 (if K = 8 then 16#FF38BDF8# elsif Bar_H > 60 then 16#FF10B981# else 16#FF256E80#);
            begin
               Fill_Box (M.Pixels.all, W, H, WX + 74 + K * 36, WY + 286 - Bar_H, 24, Bar_H, Bar_C);
            end;
         end loop;

         M.Crop := (X => WX - 16, Y => WY - 16, W => WW + 32, H => WH + 32);
         M.Has_Crop := True;

         if With_Demo_Annotations then
            --  Amber highlight on header token, solid black redaction over token line, red arrow to profiler bar
            Add_Annotation (M, Ann_Highlight, Ink_Amber, WX + 54,  WY + 70,  WX + 306, WY + 88);
            Add_Annotation (M, Ann_Redact,    Ink_Black, WX + 134, WY + 106, WX + 346, WY + 124);
            Add_Annotation (M, Ann_Arrow,     Ink_Red,   WX + 462, WY + 136, WX + 374, WY + 210);
         end if;
      end;

      Sync_Original_Backup (M);
      Push_History (M, "12:24", Cap_Mode, W, H, False);
      M.Revision := M.Revision + 1;
   end Capture_Demo;

   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True) is
   begin
      M.Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      M.Saved_Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      M.Img_W := 0;
      M.Img_H := 0;
      M.Has_Image := False;
      M.Mode := Mode_Region;
      M.Delay_Sec := 0;
      M.Tool := Tool_Arrow;
      M.Ink := Ink_Red;
      M.Zoom := Zoom_Fit;
      M.Cutout_Tol := 36;
      M.Crop := (0, 0, 0, 0);
      M.Has_Crop := False;
      for I in 1 .. Max_Annotations loop
         M.Annotations (I).Active := False;
      end loop;
      M.Ann_Count := 0;
      M.BG_Cutout_Done := False;
      M.Transparent_Pct := 0;
      M.Shielded_Policy := True;
      for I in 1 .. Max_History loop
         M.History (I).Active := False;
      end loop;
      M.History_Count := 0;
      M.Selected_Hist := 0;
      M.Next_Cap_Id := 1;
      M.Revision := 1;

      if Seed_Demo then
         Push_History (M, "11:58", Mode_Window,      512, 512, True);
         Push_History (M, "12:12", Mode_Window,     1040, 716, False);
         Push_History (M, "12:19", Mode_Full_Screen, 1280, 720, False);
         Capture_Demo (M, Mode_Region, With_Demo_Annotations => True);
      end if;
   end Initialize;

   procedure Load_BGRA_Frame
     (M        : in out Model_State;
      BGRA     : Pixel_Array;
      Src_W    : Positive;
      Src_H    : Positive;
      Src_Mode : Capture_Mode;
      Time_Lbl : String := "Now")
   is
      Dst_W : constant Positive := Positive'Min (Max_Img_W, Src_W);
      Dst_H : constant Positive := Positive'Min (Max_Img_H, Src_H);
   begin
      if M.Pixels = null then
         M.Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      end if;
      if M.Saved_Pixels = null then
         M.Saved_Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      end if;

      for Y in 0 .. Dst_H - 1 loop
         declare
            SY : constant Natural := (Y * Src_H) / Dst_H;
         begin
            for X in 0 .. Dst_W - 1 loop
               declare
                  SX  : constant Natural := (X * Src_W) / Dst_W;
                  Idx : constant Natural := SY * Src_W + SX;
               begin
                  if Idx <= BGRA'Last then
                     M.Pixels (Y * Dst_W + X) := BGRA (Idx) or 16#FF00_0000#;
                  end if;
               end;
            end loop;
         end;
      end loop;

      M.Img_W := Dst_W;
      M.Img_H := Dst_H;
      M.Has_Image := True;
      M.Mode := Src_Mode;
      M.BG_Cutout_Done := False;
      M.Transparent_Pct := 0;
      M.Has_Crop := False;
      Clear_Annotations (M);
      Sync_Original_Backup (M);
      Push_History (M, Time_Lbl, Src_Mode, Dst_W, Dst_H, False);
      M.Revision := M.Revision + 1;
   end Load_BGRA_Frame;

   procedure Load_BGRA_From_Address
     (M        : in out Model_State;
      Base     : System.Address;
      Src_W    : Positive;
      Src_H    : Positive;
      Src_Mode : Capture_Mode;
      Time_Lbl : String := "Now")
   is
      use type System.Address;
      use type System.Storage_Elements.Storage_Offset;
      Dst_W : Positive := Src_W;
      Dst_H : Positive := Src_H;
   begin
      if Base = System.Null_Address then
         return;
      end if;
      --  Aspect-preserving fit into Max_Img_W x Max_Img_H (1:1 for <= 1280x800).
      if Dst_W > Max_Img_W or else Dst_H > Max_Img_H then
         if Dst_W * Max_Img_H > Max_Img_W * Dst_H then
            Dst_W := Max_Img_W;
            Dst_H := Positive'Max (1, (Src_H * Max_Img_W) / Src_W);
         else
            Dst_H := Max_Img_H;
            Dst_W := Positive'Max (1, (Src_W * Max_Img_H) / Src_H);
         end if;
      end if;
      if M.Pixels = null then
         M.Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      end if;
      if M.Saved_Pixels = null then
         M.Saved_Pixels := new Pixel_Array'(others => 16#FF00_0000#);
      end if;

      declare
         type Src_Row is array (0 .. Src_W - 1) of Unsigned_32;
         Row_Bytes : constant System.Storage_Elements.Storage_Offset :=
           System.Storage_Elements.Storage_Offset (Src_W) * 4;
      begin
         for Y in 0 .. Dst_H - 1 loop
            declare
               SY       : constant Natural := (Y * Src_H) / Dst_H;
               Row_Addr : constant System.Address :=
                 Base + System.Storage_Elements.Storage_Offset (SY) * Row_Bytes;
               Src      : Src_Row with Import, Address => Row_Addr;
               Dst_Off  : constant Natural := Y * Dst_W;
            begin
               if Dst_W = Src_W then
                  for X in 0 .. Dst_W - 1 loop
                     M.Pixels (Dst_Off + X) := Src (X) or 16#FF00_0000#;
                  end loop;
               else
                  for X in 0 .. Dst_W - 1 loop
                     M.Pixels (Dst_Off + X) := Src ((X * Src_W) / Dst_W) or 16#FF00_0000#;
                  end loop;
               end if;
            end;
         end loop;
      end;

      M.Img_W := Dst_W;
      M.Img_H := Dst_H;
      M.Has_Image := True;
      M.Mode := Src_Mode;
      M.BG_Cutout_Done := False;
      M.Transparent_Pct := 0;
      M.Has_Crop := False;
      Clear_Annotations (M);
      Sync_Original_Backup (M);
      Push_History (M, Time_Lbl, Src_Mode, Dst_W, Dst_H, False);
      M.Revision := M.Revision + 1;
   end Load_BGRA_From_Address;

   ---------------------------------------------------------------------------
   --  Annotations & Crop
   ---------------------------------------------------------------------------
   procedure Add_Annotation
     (M      : in out Model_State;
      Kind   : Annotation_Kind;
      Ink    : Ink_Color;
      X0, Y0 : Natural;
      X1, Y1 : Natural)
   is
   begin
      if M.Ann_Count >= Max_Annotations then
         return;
      end if;
      M.Ann_Count := M.Ann_Count + 1;
      M.Annotations (M.Ann_Count) :=
        (Active => True, Kind => Kind, Ink => Ink,
         X0 => X0, Y0 => Y0, X1 => X1, Y1 => Y1);
      M.Revision := M.Revision + 1;
   end Add_Annotation;

   procedure Undo_Annotation (M : in out Model_State; Undone : out Boolean) is
   begin
      Undone := False;
      if M.Ann_Count > 0 then
         M.Annotations (M.Ann_Count).Active := False;
         M.Ann_Count := M.Ann_Count - 1;
         M.Revision := M.Revision + 1;
         Undone := True;
      elsif M.BG_Cutout_Done then
         Restore_Background (M);
         Undone := True;
      end if;
   end Undo_Annotation;

   procedure Clear_Annotations (M : in out Model_State) is
   begin
      for I in 1 .. Max_Annotations loop
         M.Annotations (I).Active := False;
      end loop;
      M.Ann_Count := 0;
      M.Revision := M.Revision + 1;
   end Clear_Annotations;

   procedure Set_Crop (M : in out Model_State; R : Crop_Rect) is
      CX : constant Natural := Natural'Min (R.X, (if M.Img_W > 1 then M.Img_W - 1 else 0));
      CY : constant Natural := Natural'Min (R.Y, (if M.Img_H > 1 then M.Img_H - 1 else 0));
      CW : constant Natural := Natural'Min (R.W, (if M.Img_W > CX then M.Img_W - CX else 0));
      CH : constant Natural := Natural'Min (R.H, (if M.Img_H > CY then M.Img_H - CY else 0));
   begin
      if CW >= 16 and then CH >= 16 then
         M.Crop := (X => CX, Y => CY, W => CW, H => CH);
         M.Has_Crop := True;
         M.Revision := M.Revision + 1;
      end if;
   end Set_Crop;

   procedure Apply_Crop (M : in out Model_State; Applied : out Boolean) is
      NW, NH : Natural;
   begin
      Applied := False;
      if not M.Has_Image or else not M.Has_Crop or else M.Pixels = null then
         return;
      end if;
      NW := Natural'Min (M.Crop.W, M.Img_W - M.Crop.X);
      NH := Natural'Min (M.Crop.H, M.Img_H - M.Crop.Y);
      if NW < 16 or else NH < 16 then
         return;
      end if;

      --  Copy cropped sub-rectangle into Saved_Pixels first, then back to Pixels.
      for Y in 0 .. NH - 1 loop
         for X in 0 .. NW - 1 loop
            M.Saved_Pixels (Y * NW + X) :=
              M.Pixels ((M.Crop.Y + Y) * M.Img_W + (M.Crop.X + X));
         end loop;
      end loop;
      for I in 0 .. NW * NH - 1 loop
         M.Pixels (I) := M.Saved_Pixels (I);
      end loop;

      --  Translate annotations into cropped coordinates cleanly.
      for I in 1 .. M.Ann_Count loop
         if M.Annotations (I).Active then
            M.Annotations (I).X0 := (if M.Annotations (I).X0 > M.Crop.X then M.Annotations (I).X0 - M.Crop.X else 0);
            M.Annotations (I).Y0 := (if M.Annotations (I).Y0 > M.Crop.Y then M.Annotations (I).Y0 - M.Crop.Y else 0);
            M.Annotations (I).X1 := (if M.Annotations (I).X1 > M.Crop.X then M.Annotations (I).X1 - M.Crop.X else 0);
            M.Annotations (I).Y1 := (if M.Annotations (I).Y1 > M.Crop.Y then M.Annotations (I).Y1 - M.Crop.Y else 0);
         end if;
      end loop;

      M.Img_W := NW;
      M.Img_H := NH;
      M.Has_Crop := False;
      M.Crop := (0, 0, NW, NH);
      Recompute_Transparent_Pct (M);
      if M.History_Count > 0 then
         M.History (1).Width := NW;
         M.History (1).Height := NH;
      end if;
      M.Revision := M.Revision + 1;
      Applied := True;
   end Apply_Crop;

   ---------------------------------------------------------------------------
   --  Tier-A Pure-Ada Smart Background Cutout (BFS Flood-Fill + Edge Feather)
   ---------------------------------------------------------------------------
   function Color_Close (A, B : Unsigned_32; Tol : Natural) return Boolean is
      AR : constant Integer := Integer (Shift_Right (A, 16) and 16#FF#);
      AG : constant Integer := Integer (Shift_Right (A, 8) and 16#FF#);
      AB : constant Integer := Integer (A and 16#FF#);
      BR : constant Integer := Integer (Shift_Right (B, 16) and 16#FF#);
      BG : constant Integer := Integer (Shift_Right (B, 8) and 16#FF#);
      BB : constant Integer := Integer (B and 16#FF#);
      T  : constant Integer := Integer (Tol);
   begin
      return abs (AR - BR) <= T and then abs (AG - BG) <= T and then abs (AB - BB) <= T;
   end Color_Close;

   procedure Run_Flood_Cutout
     (M     : in out Model_State;
      Seeds : Pixel_Array; --  packed (Y * W + X) indices in 0 .. Seed_Count - 1
      Seed_Count : Natural;
      Changed_Pct : out Natural)
   is
      W     : constant Natural := M.Img_W;
      H     : constant Natural := M.Img_H;
      Total : constant Natural := W * H;
      Head  : Natural := 0;
      Tail  : Natural := 0;
      Tol   : constant Natural := M.Cutout_Tol;
   begin
      Changed_Pct := 0;
      if not M.Has_Image or else M.Pixels = null or else Total = 0 or else Seed_Count = 0 then
         return;
      end if;

      for I in 0 .. Total - 1 loop
         BFS_Visited (I) := False;
         Cut_Mask (I) := 0;
      end loop;

      for S in 0 .. Seed_Count - 1 loop
         declare
            Idx : constant Natural := Natural (Seeds (S));
         begin
            if Idx < Total and then not BFS_Visited (Idx) then
               BFS_Visited (Idx) := True;
               Cut_Mask (Idx) := 1;
               BFS_Queue (Tail) := Unsigned_32 (Idx);
               Tail := Tail + 1;
            end if;
         end;
      end loop;

      --  4-connected iterative BFS comparing neighbors against seed/parent color.
      while Head < Tail loop
         declare
            Cur   : constant Natural := Natural (BFS_Queue (Head));
            CX    : constant Natural := Cur mod W;
            CY    : constant Natural := Cur / W;
            Ref_C : constant Unsigned_32 := M.Pixels (Cur);
            Seed_C : constant Unsigned_32 := M.Pixels (Natural (Seeds (0)));

            procedure Try_Push (NX, NY : Natural) is
               N_Idx : constant Natural := NY * W + NX;
            begin
               if not BFS_Visited (N_Idx) then
                  if Color_Close (M.Pixels (N_Idx), Seed_C, Tol)
                    or else Color_Close (M.Pixels (N_Idx), Ref_C, Tol / 2 + 4)
                  then
                     BFS_Visited (N_Idx) := True;
                     Cut_Mask (N_Idx) := 1;
                     if Tail < Queue_Cap then
                        BFS_Queue (Tail) := Unsigned_32 (N_Idx);
                        Tail := Tail + 1;
                     end if;
                  end if;
               end if;
            end Try_Push;
         begin
            Head := Head + 1;
            if CX > 0     then Try_Push (CX - 1, CY); end if;
            if CX + 1 < W then Try_Push (CX + 1, CY); end if;
            if CY > 0     then Try_Push (CX, CY - 1); end if;
            if CY + 1 < H then Try_Push (CX, CY + 1); end if;
         end;
      end loop;

      --  Apply alpha = 0 to cut pixels + 1-pixel anti-aliased edge feathering!
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               Idx : constant Natural := Y * W + X;
            begin
               if Cut_Mask (Idx) = 1 then
                  M.Pixels (Idx) := M.Pixels (Idx) and 16#00FF_FFFF#; -- alpha = 0
               else
                  --  Check 4-neighbors: if adjacent to cut background, feather alpha softly.
                  declare
                     Adj : Natural := 0;
                  begin
                     if X > 0     and then Cut_Mask (Idx - 1) = 1 then Adj := Adj + 1; end if;
                     if X + 1 < W and then Cut_Mask (Idx + 1) = 1 then Adj := Adj + 1; end if;
                     if Y > 0     and then Cut_Mask (Idx - W) = 1 then Adj := Adj + 1; end if;
                     if Y + 1 < H and then Cut_Mask (Idx + W) = 1 then Adj := Adj + 1; end if;
                     if Adj >= 2 then
                        M.Pixels (Idx) := (M.Pixels (Idx) and 16#00FF_FFFF#) or 16#9800_0000#;
                     elsif Adj = 1 then
                        M.Pixels (Idx) := (M.Pixels (Idx) and 16#00FF_FFFF#) or 16#D000_0000#;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end loop;

      M.BG_Cutout_Done := True;
      Recompute_Transparent_Pct (M);
      Changed_Pct := M.Transparent_Pct;
      if M.History_Count > 0 then
         M.History (1).BG_Removed := True;
      end if;
      M.Revision := M.Revision + 1;
   end Run_Flood_Cutout;

   Seed_Scratch : Pixel_Array_Access := null;

   procedure Auto_Remove_Background (M : in out Model_State; Changed_Pct : out Natural) is
   begin
      Changed_Pct := 0;
      if not M.Has_Image or else M.Img_W < 4 or else M.Img_H < 4 then
         return;
      end if;
      if Seed_Scratch = null then
         Seed_Scratch := new Pixel_Array'(others => 0);
      end if;
      --  Seed all 4 corners so gradient/studio/desktop backgrounds peel away cleanly.
      Seed_Scratch (0) := 0;
      Seed_Scratch (1) := Unsigned_32 (M.Img_W - 1);
      Seed_Scratch (2) := Unsigned_32 ((M.Img_H - 1) * M.Img_W);
      Seed_Scratch (3) := Unsigned_32 ((M.Img_H - 1) * M.Img_W + M.Img_W - 1);
      Run_Flood_Cutout (M, Seed_Scratch.all, 4, Changed_Pct);
   end Auto_Remove_Background;

   procedure Magic_Wand_Remove_At
     (M           : in out Model_State;
      SX, SY      : Natural;
      Changed_Pct : out Natural)
   is
   begin
      Changed_Pct := 0;
      if not M.Has_Image or else SX >= M.Img_W or else SY >= M.Img_H then
         return;
      end if;
      if Seed_Scratch = null then
         Seed_Scratch := new Pixel_Array'(others => 0);
      end if;
      Seed_Scratch (0) := Unsigned_32 (SY * M.Img_W + SX);
      Run_Flood_Cutout (M, Seed_Scratch.all, 1, Changed_Pct);
   end Magic_Wand_Remove_At;

   procedure Restore_Background (M : in out Model_State) is
      Total : constant Natural := M.Img_W * M.Img_H;
   begin
      if M.Pixels /= null and then M.Saved_Pixels /= null and then Total > 0 then
         M.Pixels (0 .. Total - 1) := M.Saved_Pixels (0 .. Total - 1);
         M.BG_Cutout_Done := False;
         M.Transparent_Pct := 0;
         if M.History_Count >= 1 then
            M.History (1).BG_Removed := False;
         end if;
         M.Revision := M.Revision + 1;
      end if;
   end Restore_Background;

   ---------------------------------------------------------------------------
   --  Bake Vector Annotations & Lossless QOI RGBA Encoder
   ---------------------------------------------------------------------------
   procedure Bake_Annotations
     (M   : Model_State;
      Dst : in out Pixel_Array)
   is
      W     : constant Natural := M.Img_W;
      H     : constant Natural := M.Img_H;
      Total : constant Natural := W * H;
   begin
      if not M.Has_Image or else M.Pixels = null or else Total = 0 then
         return;
      end if;
      Dst (0 .. Total - 1) := M.Pixels (0 .. Total - 1);
      for I in 1 .. M.Ann_Count loop
         if M.Annotations (I).Active then
            declare
               A    : Annotation renames M.Annotations (I);
               ARGB : constant Unsigned_32 := 16#FF00_0000# or Ink_RGB (A.Ink);
               X0   : constant Natural := Natural'Min (A.X0, A.X1);
               Y0   : constant Natural := Natural'Min (A.Y0, A.Y1);
               X1   : constant Natural := Natural'Max (A.X0, A.X1);
               Y1   : constant Natural := Natural'Max (A.Y0, A.Y1);
               BW   : constant Natural := (if X1 > X0 then X1 - X0 else 1);
               BH   : constant Natural := (if Y1 > Y0 then Y1 - Y0 else 1);
            begin
               case A.Kind is
                  when Ann_Arrow =>
                     Draw_Arrow_Px (Dst, W, H, Integer (A.X0), Integer (A.Y0),
                                    Integer (A.X1), Integer (A.Y1), ARGB);
                  when Ann_Box =>
                     Stroke_Box (Dst, W, H, X0, Y0, BW, BH, 3, ARGB);
                  when Ann_Highlight =>
                     for PY in Y0 .. Natural'Min (H - 1, Y1) loop
                        for PX in X0 .. Natural'Min (W - 1, X1) loop
                           Blend_Px (Dst, W, H, Integer (PX), Integer (PY), 16#FDE047#, 115);
                        end loop;
                     end loop;
                  when Ann_Redact =>
                     --  Irreversibly overwrites pixels with solid opaque black!
                     Fill_Box (Dst, W, H, X0, Y0, BW, BH, 16#FF00_0000#);
               end case;
            end;
         end if;
      end loop;
   end Bake_Annotations;

   Bake_Scratch : Pixel_Array_Access := null;

   procedure Encode_QOI
     (M       : Model_State;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      OK      : out Boolean)
   is
      Pos : Natural := Out_Buf'First;

      procedure Emit (B : Unsigned_8) is
      begin
         if Pos <= Out_Buf'Last then
            Out_Buf (Pos) := B;
            Pos := Pos + 1;
         end if;
      end Emit;

      procedure Emit_BE32 (V : Unsigned_32) is
      begin
         Emit (Unsigned_8 (Shift_Right (V, 24) and 16#FF#));
         Emit (Unsigned_8 (Shift_Right (V, 16) and 16#FF#));
         Emit (Unsigned_8 (Shift_Right (V, 8) and 16#FF#));
         Emit (Unsigned_8 (V and 16#FF#));
      end Emit_BE32;

      type RGBA_Pix is record
         R, G, B, A : Unsigned_8 := 0;
      end record;
      Index : array (0 .. 63) of RGBA_Pix := [others => (0, 0, 0, 0)];
      Prev  : RGBA_Pix := (0, 0, 0, 255);
      Run   : Natural := 0;
      Total : constant Natural := M.Img_W * M.Img_H;
   begin
      Out_Len := 0;
      OK := False;
      if not M.Has_Image or else Total = 0 or else Out_Buf'Length < 32 then
         return;
      end if;
      if Bake_Scratch = null then
         Bake_Scratch := new Pixel_Array'(others => 0);
      end if;
      Bake_Annotations (M, Bake_Scratch.all);

      --  14-byte QOI header: "qoif" + width + height + channels(4=RGBA) + colorspace(0=sRGB)
      Emit (Character'Pos ('q'));
      Emit (Character'Pos ('o'));
      Emit (Character'Pos ('i'));
      Emit (Character'Pos ('f'));
      Emit_BE32 (Unsigned_32 (M.Img_W));
      Emit_BE32 (Unsigned_32 (M.Img_H));
      Emit (4);
      Emit (0);

      for I in 0 .. Total - 1 loop
         exit when Pos + 16 > Out_Buf'Last;
         declare
            P  : constant Unsigned_32 := Bake_Scratch (I);
            Cur : constant RGBA_Pix :=
              (R => Unsigned_8 (Shift_Right (P, 16) and 16#FF#),
               G => Unsigned_8 (Shift_Right (P, 8) and 16#FF#),
               B => Unsigned_8 (P and 16#FF#),
               A => Unsigned_8 (Shift_Right (P, 24) and 16#FF#));
         begin
            if Cur = Prev then
               Run := Run + 1;
               if Run = 62 or else I = Total - 1 then
                  Emit (16#C0# or Unsigned_8 (Run - 1));
                  Run := 0;
               end if;
            else
               if Run > 0 then
                  Emit (16#C0# or Unsigned_8 (Run - 1));
                  Run := 0;
               end if;
               declare
                  H_Idx : constant Natural :=
                    (Natural (Cur.R) * 3 + Natural (Cur.G) * 5 + Natural (Cur.B) * 7 + Natural (Cur.A) * 11) mod 64;
               begin
                  if Index (H_Idx) = Cur then
                     Emit (Unsigned_8 (H_Idx));
                  else
                     Index (H_Idx) := Cur;
                     if Cur.A = Prev.A then
                        declare
                           VR : constant Integer := Integer (Cur.R) - Integer (Prev.R);
                           VG : constant Integer := Integer (Cur.G) - Integer (Prev.G);
                           VB : constant Integer := Integer (Cur.B) - Integer (Prev.B);
                           VGR : constant Integer := VR - VG;
                           VGB : constant Integer := VB - VG;
                        begin
                           if VR in -2 .. 1 and then VG in -2 .. 1 and then VB in -2 .. 1 then
                              Emit (16#40#
                                    or Shift_Left (Unsigned_8 (VR + 2), 4)
                                    or Shift_Left (Unsigned_8 (VG + 2), 2)
                                    or Unsigned_8 (VB + 2));
                           elsif VG in -32 .. 31 and then VGR in -8 .. 7 and then VGB in -8 .. 7 then
                              Emit (16#80# or Unsigned_8 (VG + 32));
                              Emit (Shift_Left (Unsigned_8 (VGR + 8), 4) or Unsigned_8 (VGB + 8));
                           else
                              Emit (16#FE#);
                              Emit (Cur.R);
                              Emit (Cur.G);
                              Emit (Cur.B);
                           end if;
                        end;
                     else
                        Emit (16#FF#);
                        Emit (Cur.R);
                        Emit (Cur.G);
                        Emit (Cur.B);
                        Emit (Cur.A);
                     end if;
                  end if;
               end;
               Prev := Cur;
            end if;
         end;
      end loop;

      --  8-byte QOI end marker: 00 00 00 00 00 00 00 01
      if Pos + 8 <= Out_Buf'Last + 1 then
         for K in 1 .. 7 loop
            Emit (0);
         end loop;
         Emit (1);
         Out_Len := Pos - Out_Buf'First;
         OK := True;
      end if;
   end Encode_QOI;
end Screenshot_Model;
