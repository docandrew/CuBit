------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK implementation of DCN 3.1.5 pipe readout and cursor placement codecs.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_DCN315_Regs with SPARK_Mode is
   function Decode_Active_Span (Blank_Word, Total_Word : Unsigned_32) return Natural is
      Total       : constant Natural := Natural (Total_Word mod 32_768) + 1;
      Blank_Start : constant Natural := Natural (Blank_Word mod 32_768);
      Blank_End   : constant Natural := Natural ((Blank_Word / 65_536) mod 32_768);
   begin
      if Blank_Start > Blank_End then
         return Blank_Start - Blank_End;
      elsif Blank_Start < Blank_End and then Blank_End <= Total then
         return Total - (Blank_End - Blank_Start);
      else
         return 0;
      end if;
   end Decode_Active_Span;

   function Decode_Pipe (Raw : Raw_Pipe_Regs) return Decoded_Pipe is
      --  DCSURF_SURFACE_PITCH.PITCH stores (pitch_in_pixels - 1) in bits [13:0].
      Pitch_Px : constant Natural := Natural (Raw.Surface_Pitch and 16#3FFF#) + 1;
      Act_W    : constant Natural := Decode_Active_Span (Raw.OTG_H_Blank, Raw.OTG_H_Total);
      Act_H    : constant Natural := Decode_Active_Span (Raw.OTG_V_Blank, Raw.OTG_V_Total);
      VP_W     : constant Natural := Natural (Raw.Viewport_Dim and 16#3FFF#);
      VP_H     : constant Natural := Natural (Shift_Right (Raw.Viewport_Dim, 16) and 16#3FFF#);
      Scan_W   : constant Natural :=
        (if VP_W in 320 .. 7_680 and then VP_W <= Act_W then VP_W else Act_W);
      Scan_H   : constant Natural :=
        (if VP_H in 200 .. 4_320 and then VP_H <= Act_H then VP_H else Act_H);
   begin
      return
        (OTG_Enabled      => (Raw.OTG_Control and OTG_MASTER_EN_Bit) /= 0,
         HUBP_Blanked     => (Raw.HUBP_Cntl and HUBP_BLANK_EN_Bit) /= 0,
         Active_Width     => Act_W,
         Active_Height    => Act_H,
         Viewport_Width   => VP_W,
         Viewport_Height  => VP_H,
         Scanout_Width    => Scan_W,
         Scanout_Height   => Scan_H,
         Total_Width      => Natural (Raw.OTG_H_Total and 16#7FFF#) + 1,
         Total_Height     => Natural (Raw.OTG_V_Total and 16#7FFF#) + 1,
         Pitch_Pixels     => Pitch_Px,
         Pitch_Bytes      => Pitch_Px * 4,
         Pixel_Format     => Unsigned_8 (Raw.Surface_Config and 16#7F#),
         Primary_MC_Addr  => Combine_MC_Addr (Raw.Primary_Addr_Lo, Raw.Primary_Addr_Hi),
         Earliest_MC_Addr => Combine_MC_Addr (Raw.Earliest_Addr_Lo, Raw.Earliest_Addr_Hi),
         Flip_Pending     => (Raw.Flip_Control and FLIP_PENDING_Bit) /= 0,
         Frame_Count      => Raw.OTG_Frame_Count and 16#00FF_FFFF#,
         Vert_Count       => Natural (Raw.OTG_Position and 16#7FFF#),
         Horz_Count       => Natural (Shift_Right (Raw.OTG_Position, 16) and 16#7FFF#));
   end Decode_Pipe;

   function Compute_Cursor_Regs
     (X, Y : Integer; Screen_Width, Screen_Height : Positive) return Cursor_Regs
   is
      Pos_X, Pos_Y : Natural range 0 .. 16_383;
      Hot_X, Hot_Y : Natural range 0 .. 255;
   begin
      if X >= Screen_Width or else Y >= Screen_Height
        or else X <= -Cursor_Dim or else Y <= -Cursor_Dim
      then
         return (Visible => False, others => 0);
      end if;

      if X < 0 then
         Pos_X := 0;
         Hot_X := -X;
      else
         Pos_X := X;
         Hot_X := 0;
      end if;

      if Y < 0 then
         Pos_Y := 0;
         Hot_Y := -Y;
      else
         Pos_Y := Y;
         Hot_Y := 0;
      end if;

      return
        (Visible  => True,
         Pos_Word => Shift_Left (Unsigned_32 (Pos_X), 16) or Unsigned_32 (Pos_Y),
         Hot_Word => Shift_Left (Unsigned_32 (Hot_X), 16) or Unsigned_32 (Hot_Y),
         Dst_Word => Unsigned_32 (Pos_X));
   end Compute_Cursor_Regs;

   function Compute_Cursor_Regs_For_Viewport
     (X, Y          : Integer;
      Viewport_X    : Natural;
      Viewport_W    : Positive;
      Screen_Height : Positive;
      Pixel_Clk_kHz : Positive) return Cursor_Regs
   is
      Pos_X, Pos_Y : Natural range 0 .. 16_383;
      Hot_X, Hot_Y : Natural range 0 .. 255;
      Src_X_Offset : Integer;
      Src_Y_Offset : Integer;
      Dst_X_64     : Unsigned_64;
   begin
      if X <= -Cursor_Dim or else Y <= -Cursor_Dim
        or else X >= Viewport_X + Viewport_W
        or else Y >= Screen_Height
      then
         return (Visible => False, others => 0);
      end if;

      if X < 0 then
         Pos_X := 0;
         Hot_X := -X;
      else
         Pos_X := X;
         Hot_X := 0;
      end if;

      if Y < 0 then
         Pos_Y := 0;
         Hot_Y := -Y;
      else
         Pos_Y := Y;
         Hot_Y := 0;
      end if;

      Src_X_Offset := Integer (Pos_X) - Integer (Hot_X) - Integer (Viewport_X);
      Src_Y_Offset := Integer (Pos_Y) - Integer (Hot_Y);

      if Src_X_Offset >= Integer (Viewport_W)
        or else Src_X_Offset + Cursor_Dim <= 0
        or else Src_Y_Offset >= Integer (Screen_Height)
        or else Src_Y_Offset + Cursor_Dim <= 0
      then
         return (Visible => False, others => 0);
      end if;

      if Src_X_Offset > 0 then
         Dst_X_64 := (Unsigned_64 (Src_X_Offset) * Unsigned_64 (DCHUB_Ref_Clk_kHz))
                       / Unsigned_64 (Pixel_Clk_kHz);
         if Dst_X_64 > 16#1FFF# then
            Dst_X_64 := 16#1FFF#;
         end if;
      else
         Dst_X_64 := 0;
      end if;

      return
        (Visible  => True,
         Pos_Word => Shift_Left (Unsigned_32 (Pos_X), 16) or Unsigned_32 (Pos_Y),
         Hot_Word => Shift_Left (Unsigned_32 (Hot_X), 16) or Unsigned_32 (Hot_Y),
         Dst_Word => Unsigned_32 (Dst_X_64));
   end Compute_Cursor_Regs_For_Viewport;
end Radeon_GPU_DCN315_Regs;
