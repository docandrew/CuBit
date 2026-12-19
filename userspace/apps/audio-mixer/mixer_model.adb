------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Studio Voice/Audiobook Recorder & Live 48 kHz Audio Mixer implementation.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Mixer_Model is
   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Format_MMSS (Sec : Natural) return String is
      M : constant Natural := Sec / 60;
      S : constant Natural := Sec mod 60;
   begin
      return (if M < 10 then "0" else "") & Trim_Nat (M) & ":"
             & (if S < 10 then "0" else "") & Trim_Nat (S);
   end Format_MMSS;

   function Format_Time_Ds (Ds : Natural) return String is
      Sec : constant Natural := Ds / 10;
      Dec : constant Natural := Ds mod 10;
   begin
      return Format_MMSS (Sec) & "." & Trim_Nat (Dec);
   end Format_Time_Ds;

   function Format_dB (dB_X10 : Integer) return String is
      Neg : constant Boolean := dB_X10 < 0;
      Mag : constant Natural := Natural (abs dB_X10);
   begin
      return (if Neg then "-" else "") & Trim_Nat (Mag / 10) & "." & Trim_Nat (Mag mod 10) & " dB";
   end Format_dB;

   function Format_MB (Bytes : Natural) return String is
      Tenths : constant Natural := (Bytes / 1024 * 10) / 1024;
   begin
      if Tenths >= 10 then
         return Trim_Nat (Tenths / 10) & "." & Trim_Nat (Tenths mod 10) & " MB";
      else
         return Trim_Nat (Natural'Max (1, Bytes / 1024)) & " KB";
      end if;
   end Format_MB;

   function Input_Label (S : Input_Source) return String is
     (case S is
         when Src_USB_Mic   => "USB Mic (48 kHz)",
         when Src_HDA_Mic   => "Built-in HDA Mic",
         when Src_CCL_Inlet => "CCL: Stream<Audio48k>");

   function Output_Label (D : Output_Device) return String is
     (case D is
         when Out_HDA_Stereo  => "Built-in HDA Stereo",
         when Out_USB_Audio   => "USB Audio Interface",
         when Out_CCL_Monitor => "CCL: Monitor Outlet");

   function Clamp_S16 (V : Integer_32) return Integer_16 is
     (if V < -32768 then -32768 elsif V > 32767 then 32767 else Integer_16 (V));

   --  Approximate peak amplitude (0..32767) -> dBFS * 10 (-480 .. 0)
   function Amp_To_dB_X10 (Amp : Natural) return Integer is
   begin
      if Amp >= 32700 then return 0;
      elsif Amp >= 23170 then return -30 + Integer ((Amp - 23170) * 30 / 9530);
      elsif Amp >= 16384 then return -60 + Integer ((Amp - 16384) * 30 / 6786);
      elsif Amp >= 8192  then return -120 + Integer ((Amp - 8192) * 60 / 8192);
      elsif Amp >= 4096  then return -180 + Integer ((Amp - 4096) * 60 / 4096);
      elsif Amp >= 2048  then return -240 + Integer ((Amp - 2048) * 60 / 2048);
      elsif Amp >= 512   then return -360 + Integer ((Amp - 512) * 120 / 1536);
      elsif Amp > 0      then return -480 + Integer ((Amp * 120) / 512);
      else return -480;
      end if;
   end Amp_To_dB_X10;

   procedure Push_Take
     (M     : in out Model_State;
      Title : String;
      Dur_S : Natural;
      dB10  : Integer;
      Bytes : Natural;
      Live  : Boolean)
   is
   begin
      if M.Take_Count >= Max_Takes then return; end if;
      M.Take_Count := M.Take_Count + 1;
      declare
         T : Take_Entry renames M.Takes (M.Take_Count);
      begin
         T.Active := True;
         T.Id := M.Next_Take_Id;
         M.Next_Take_Id := M.Next_Take_Id + 1;
         AC.Set_Text (T.Title, Title);
         T.Duration_Sec := Dur_S;
         T.Peak_dB_X10 := dB10;
         T.Size_Bytes := Bytes;
         T.Is_Live := Live;
      end;
   end Push_Take;

   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True) is
   begin
      M.Rec_PCM := new AC.PCM_Buffer (0 .. Max_Rec_Frames * 2 - 1);
      M.Rec_PCM.all := [others => 0];
      M.Rec_Frames := 0;

      --  4 Studio Mixer Channel Strips (quiet at rest when Seed_Demo => False)
      AC.Set_Text (M.Channels (1).Name, "Master");
      M.Channels (1).Volume_Pct := 86; M.Channels (1).Muted := False; M.Channels (1).Peak_Pct := 0; M.Channels (1).Hold_Pct := 0; M.Channels (1).Is_CCL := False;

      AC.Set_Text (M.Channels (2).Name, "Mic In");
      M.Channels (2).Volume_Pct := 78; M.Channels (2).Muted := False; M.Channels (2).Peak_Pct := 0; M.Channels (2).Hold_Pct := 0; M.Channels (2).Is_CCL := False;

      AC.Set_Text (M.Channels (3).Name, "App Audio");
      M.Channels (3).Volume_Pct := 100; M.Channels (3).Muted := False; M.Channels (3).Peak_Pct := 0; M.Channels (3).Hold_Pct := 0; M.Channels (3).Is_CCL := True;

      AC.Set_Text (M.Channels (4).Name, "CuBit Amp");
      M.Channels (4).Volume_Pct := 64; M.Channels (4).Muted := True; M.Channels (4).Peak_Pct := 0; M.Channels (4).Hold_Pct := 0; M.Channels (4).Is_CCL := False;

      M.Input_Src := Src_USB_Mic;
      M.Output_Dev := Out_HDA_Stereo;
      M.Live_Monitor := False;
      M.High_Pass_80 := True;
      M.Noise_Gate := True;
      M.CCL_Pipe_Live := True;
      M.State := Rec_Idle;
      M.Elapsed_Ds := 0;
      M.Play_Ds := 0;
      M.VU_L_Pct := 0;
      M.VU_R_Pct := 0;
      M.RMS_L_Pct := 0;
      M.RMS_R_Pct := 0;
      M.Peak_dB_X10 := -480;
      M.Clip_Latched := False;
      M.Underruns := 0;

      M.Wave_Env := [others => 0];
      M.Wave_Cursor := 0;
      M.Marker_Count := 0;
      M.Take_Count := 0;
      M.Selected_Take := 0;
      M.Next_Take_Id := 1;
      M.HP_Prev_In_L := 0; M.HP_Prev_Out_L := 0;
      M.HP_Prev_In_R := 0; M.HP_Prev_Out_R := 0;
      M.Gate_Gain_Q8 := 256;
      M.Synth_Phase := 0;
      M.Revision := 1;

      if Seed_Demo then
         M.Channels (1).Peak_Pct := 72; M.Channels (1).Hold_Pct := 78;
         M.Channels (2).Peak_Pct := 68; M.Channels (2).Hold_Pct := 76;
         M.Channels (3).Peak_Pct := 58; M.Channels (3).Hold_Pct := 64;
         M.Live_Monitor := True;
         M.State := Rec_Recording;
         M.Elapsed_Ds := 426; -- 00:42.6
         M.VU_L_Pct := 74;
         M.VU_R_Pct := 71;
         M.RMS_L_Pct := 56;
         M.RMS_R_Pct := 53;
         M.Peak_dB_X10 := -94;

         --  Seed realistic spoken-word waveform cadence (phrases + breaths!)
         for B in 1 .. 152 loop
            declare
               Phrase : constant Natural := B mod 28;
               Env    : Natural;
            begin
               if Phrase in 1 .. 3 or else Phrase = 14 then
                  Env := 4 + ((B * 7) mod 6); -- natural breath pause
               else
                  Env := 18 + ((B * 37 + Phrase * 19) mod 58);
               end if;
               M.Wave_Env (B) := Env;
            end;
         end loop;
         M.Wave_Cursor := 152;

         --  Seed 2 Audiobook Chapter Markers on the timeline
         M.Marker_Count := 2;
         M.Markers (1) := (Active => True, Time_Ds => 128, Bin_Pos => 48, Label => <>);
         AC.Set_Text (M.Markers (1).Label, "Ch 1: Intro");
         M.Markers (2) := (Active => True, Time_Ds => 284, Bin_Pos => 104, Label => <>);
         AC.Set_Text (M.Markers (2).Label, "Ch 2: Winter Eve");

         --  Seed realistic Chapters & Recorded Takes table
         Push_Take (M, "Chapter 1 - The Arrival.wav",  258,  -62, 49_536_000, False);
         Push_Take (M, "Chapter 2 - Winter Eve.wav",   402,  -78, 77_184_000, False);
         Push_Take (M, "Chapter 3 - Hearthfire (Live)", 42,  -94,  8_064_000, True);
         Push_Take (M, "Intro Notes - Warmup.wav",      75, -101, 14_400_000, False);
         Push_Take (M, "Outtake - Mic Check.wav",       28, -114,  5_376_000, False);
         M.Selected_Take := 3;

         --  Seed 3 seconds of real 48 kHz voice-cadence PCM so Export WAV works even after Retake!
         declare
            Seed_Frames : constant Natural := 48000 * 3;
         begin
            for F in 0 .. Seed_Frames - 1 loop
               declare
                  P : constant Integer := (F mod 240); -- 200 Hz warm voice fundamental
                  V : constant Integer_16 :=
                    Integer_16 ((if P < 120 then P * 90 - 5400 else (240 - P) * 90 - 5400));
               begin
                  M.Rec_PCM (F * 2)     := V;
                  M.Rec_PCM (F * 2 + 1) := V;
               end;
            end loop;
            M.Rec_Frames := Seed_Frames;
         end;
      end if;
   end Initialize;

   procedure Start_Recording (M : in out Model_State) is
   begin
      if M.State = Rec_Paused then
         M.State := Rec_Recording;
         M.Revision := M.Revision + 1;
         return;
      end if;
      M.State := Rec_Recording;
      M.Elapsed_Ds := 0;
      M.Wave_Env := [others => 0];
      M.Wave_Cursor := 0;
      M.Marker_Count := 0;
      M.Rec_Frames := 0;
      M.Clip_Latched := False;
      M.Peak_dB_X10 := -480;
      Push_Take (M, "Chapter " & Trim_Nat (M.Next_Take_Id) & " - Live Take", 0, -480, 0, True);
      M.Selected_Take := M.Take_Count;
      M.Revision := M.Revision + 1;
   end Start_Recording;

   procedure Toggle_Pause (M : in out Model_State) is
   begin
      if M.State = Rec_Recording then
         M.State := Rec_Paused;
      elsif M.State = Rec_Paused then
         M.State := Rec_Recording;
      elsif M.State = Rec_Playing then
         M.State := Rec_Idle;
      end if;
      M.Revision := M.Revision + 1;
   end Toggle_Pause;

   procedure Stop_Transport (M : in out Model_State) is
   begin
      if M.State in Rec_Recording | Rec_Paused
        and then M.Selected_Take in 1 .. M.Take_Count
        and then M.Takes (M.Selected_Take).Is_Live
      then
         M.Takes (M.Selected_Take).Is_Live := False;
         M.Takes (M.Selected_Take).Duration_Sec := M.Elapsed_Ds / 10;
         M.Takes (M.Selected_Take).Size_Bytes := (M.Elapsed_Ds / 10) * 48000 * 4;
         M.Takes (M.Selected_Take).Peak_dB_X10 := M.Peak_dB_X10;
      end if;
      M.State := Rec_Idle;
      M.Play_Ds := 0;
      M.VU_L_Pct := 0; M.VU_R_Pct := 0;
      M.RMS_L_Pct := 0; M.RMS_R_Pct := 0;
      M.Revision := M.Revision + 1;
   end Stop_Transport;

   procedure Play_Selected_Take (M : in out Model_State) is
   begin
      if M.Selected_Take in 1 .. M.Take_Count and then M.Takes (M.Selected_Take).Active then
         M.State := Rec_Playing;
         M.Play_Ds := 0;
         M.Revision := M.Revision + 1;
      end if;
   end Play_Selected_Take;

   procedure Retake_Back_5s (M : in out Model_State) is
      Back_Bins : constant Natural := 18;
      Back_PCM  : constant Natural := 48000 * 2; -- trim up to 2s of rolling buffer
   begin
      if M.State = Rec_Idle and then M.Rec_Frames = 0 and then M.Elapsed_Ds = 0 then
         return;
      end if;
      if M.Elapsed_Ds > 50 then
         M.Elapsed_Ds := M.Elapsed_Ds - 50;
      else
         M.Elapsed_Ds := 0;
      end if;
      if M.Wave_Cursor > Back_Bins then
         for B in M.Wave_Cursor - Back_Bins + 1 .. M.Wave_Cursor loop
            M.Wave_Env (B) := 0;
         end loop;
         M.Wave_Cursor := M.Wave_Cursor - Back_Bins;
      else
         M.Wave_Env := [others => 0];
         M.Wave_Cursor := 0;
      end if;
      if M.Rec_Frames > Back_PCM then
         M.Rec_Frames := M.Rec_Frames - Back_PCM;
      else
         M.Rec_Frames := 0;
      end if;
      --  Drop any chapter markers past the punch-in cursor
      while M.Marker_Count > 0 and then M.Markers (M.Marker_Count).Time_Ds > M.Elapsed_Ds loop
         M.Markers (M.Marker_Count).Active := False;
         M.Marker_Count := M.Marker_Count - 1;
      end loop;
      M.State := Rec_Recording;
      M.Revision := M.Revision + 1;
   end Retake_Back_5s;

   procedure Add_Marker (M : in out Model_State; Label : String := "") is
   begin
      if M.Marker_Count >= Max_Markers then return; end if;
      M.Marker_Count := M.Marker_Count + 1;
      declare
         Mk : Chapter_Marker renames M.Markers (M.Marker_Count);
         Lbl : constant String :=
           (if Label'Length > 0 then Label
            else "Ch " & Trim_Nat (M.Marker_Count) & " (" & Format_MMSS (M.Elapsed_Ds / 10) & ")");
      begin
         Mk.Active := True;
         Mk.Time_Ds := M.Elapsed_Ds;
         Mk.Bin_Pos := Natural'Max (1, M.Wave_Cursor);
         AC.Set_Text (Mk.Label, Lbl);
      end;
      M.Revision := M.Revision + 1;
   end Add_Marker;

   procedure Delete_Selected_Take (M : in out Model_State) is
   begin
      if M.Selected_Take not in 1 .. M.Take_Count then return; end if;
      for I in M.Selected_Take .. M.Take_Count - 1 loop
         M.Takes (I) := M.Takes (I + 1);
      end loop;
      M.Takes (M.Take_Count).Active := False;
      M.Take_Count := M.Take_Count - 1;
      if M.Selected_Take > M.Take_Count then
         M.Selected_Take := M.Take_Count;
      end if;
      M.Revision := M.Revision + 1;
   end Delete_Selected_Take;

   ----------------------------------------------------------------------------
   --  Pure-Integer Studio Voice Cleanup DSP (High-Pass 80 Hz + Noise Gate)
   ----------------------------------------------------------------------------
   procedure Apply_Voice_DSP
     (M      : in out Model_State;
      PCM    : in out AC.PCM_Buffer;
      Frames : Natural)
   is
      --  1-pole high-pass at ~80 Hz @ 48 kHz: y[n] = a * (y[n-1] + x[n] - x[n-1]), a = 253/256
      Gate_Thresh : constant Integer_32 := 260; -- ~ -42 dBFS floor
   begin
      for F in 0 .. Frames - 1 loop
         declare
            Idx : constant Natural := PCM'First + F * 2;
            XL  : Integer_32 := Integer_32 (PCM (Idx));
            XR  : Integer_32 := Integer_32 (PCM (Idx + 1));
            YL, YR : Integer_32;
         begin
            if M.High_Pass_80 then
               YL := ((M.HP_Prev_Out_L + XL - M.HP_Prev_In_L) * 253) / 256;
               YR := ((M.HP_Prev_Out_R + XR - M.HP_Prev_In_R) * 253) / 256;
               M.HP_Prev_In_L := XL; M.HP_Prev_Out_L := YL;
               M.HP_Prev_In_R := XR; M.HP_Prev_Out_R := YR;
               XL := YL; XR := YR;
            end if;

            if M.Noise_Gate then
               declare
                  Env : constant Integer_32 := Integer_32'Max (abs XL, abs XR);
               begin
                  if Env >= Gate_Thresh then
                     M.Gate_Gain_Q8 := Integer_32'Min (256, M.Gate_Gain_Q8 + 32); -- fast attack
                  else
                     M.Gate_Gain_Q8 := Integer_32'Max (16, M.Gate_Gain_Q8 - 2);   -- gentle release
                  end if;
                  XL := (XL * M.Gate_Gain_Q8) / 256;
                  XR := (XR * M.Gate_Gain_Q8) / 256;
               end;
            end if;

            PCM (Idx)     := Clamp_S16 (XL);
            PCM (Idx + 1) := Clamp_S16 (XR);
         end;
      end loop;
   end Apply_Voice_DSP;

   procedure Process_Input_Block
     (M        : in out Model_State;
      In_PCM   : AC.PCM_Buffer;
      Frames   : Natural;
      Delta_Ds : Natural := 1)
   is
      Work   : AC.PCM_Buffer (0 .. Natural'Min (1023, Frames * 2 - 1));
      Take_F : constant Natural := (if Frames > 0 then Natural'Min (Frames, Work'Length / 2) else 0);
      Max_L, Max_R : Natural := 0;
      Sum_L, Sum_R : Unsigned_64 := 0;
      Mic_G  : constant Integer_32 :=
        (if M.Channels (2).Muted then 0 else Integer_32 (M.Channels (2).Volume_Pct));
      Mst_G  : constant Integer_32 :=
        (if M.Channels (1).Muted then 0 else Integer_32 (M.Channels (1).Volume_Pct));
   begin
      if Take_F = 0 then return; end if;
      for I in 0 .. Take_F * 2 - 1 loop
         Work (I) := Clamp_S16 ((Integer_32 (In_PCM (In_PCM'First + I)) * Mic_G) / 100);
      end loop;
      Apply_Voice_DSP (M, Work, Take_F);

      for F in 0 .. Take_F - 1 loop
         declare
            AL : constant Natural := Natural (abs Integer_32 (Work (F * 2)));
            AR : constant Natural := Natural (abs Integer_32 (Work (F * 2 + 1)));
         begin
            if AL > Max_L then Max_L := AL; end if;
            if AR > Max_R then Max_R := AR; end if;
            Sum_L := Sum_L + Unsigned_64 (AL);
            Sum_R := Sum_R + Unsigned_64 (AR);
         end;
      end loop;

      M.VU_L_Pct := Natural'Min (100, (Max_L * 100) / 32767);
      M.VU_R_Pct := Natural'Min (100, (Max_R * 100) / 32767);
      M.RMS_L_Pct := Natural'Min (100, Natural ((Sum_L * 100) / (Unsigned_64 (Take_F) * 32767)));
      M.RMS_R_Pct := Natural'Min (100, Natural ((Sum_R * 100) / (Unsigned_64 (Take_F) * 32767)));
      M.Peak_dB_X10 := Amp_To_dB_X10 (Natural'Max (Max_L, Max_R));
      if Max_L >= 32600 or else Max_R >= 32600 then
         M.Clip_Latched := True;
      end if;

      --  Update live mixer strip meters
      M.Channels (2).Peak_Pct := M.VU_L_Pct;
      M.Channels (1).Peak_Pct := Natural'Min (100, (M.VU_L_Pct * Natural (Mst_G)) / 100);
      M.Channels (3).Peak_Pct :=
        (if M.Channels (3).Muted then 0 else Natural'Min (100, (M.VU_R_Pct * M.Channels (3).Volume_Pct) / 120));
      M.Channels (4).Peak_Pct :=
        (if M.Channels (4).Muted then 0 else Natural'Min (100, M.Channels (4).Volume_Pct / 2));

      if M.State = Rec_Recording then
         M.Elapsed_Ds := M.Elapsed_Ds + Delta_Ds;
         --  Append to rolling PCM buffer for lossless WAV export
         if M.Rec_PCM /= null then
            for F in 0 .. Take_F - 1 loop
               exit when M.Rec_Frames >= Max_Rec_Frames;
               M.Rec_PCM (M.Rec_Frames * 2)     := Work (F * 2);
               M.Rec_PCM (M.Rec_Frames * 2 + 1) := Work (F * 2 + 1);
               M.Rec_Frames := M.Rec_Frames + 1;
            end loop;
         end if;
         --  Advance scrolling waveform envelope
         if M.Wave_Cursor < Wave_Bins then
            M.Wave_Cursor := M.Wave_Cursor + 1;
            M.Wave_Env (M.Wave_Cursor) := Natural'Max (M.VU_L_Pct, M.VU_R_Pct);
         else
            for B in 1 .. Wave_Bins - 1 loop
               M.Wave_Env (B) := M.Wave_Env (B + 1);
            end loop;
            M.Wave_Env (Wave_Bins) := Natural'Max (M.VU_L_Pct, M.VU_R_Pct);
            for K in 1 .. M.Marker_Count loop
               if M.Markers (K).Bin_Pos > 1 then
                  M.Markers (K).Bin_Pos := M.Markers (K).Bin_Pos - 1;
               end if;
            end loop;
         end if;
         if M.Selected_Take in 1 .. M.Take_Count and then M.Takes (M.Selected_Take).Is_Live then
            M.Takes (M.Selected_Take).Duration_Sec := M.Elapsed_Ds / 10;
            M.Takes (M.Selected_Take).Size_Bytes := (M.Elapsed_Ds / 10) * 48000 * 4;
            M.Takes (M.Selected_Take).Peak_dB_X10 := M.Peak_dB_X10;
         end if;
      end if;
   end Process_Input_Block;

   procedure Step_Studio (M : in out Model_State; Delta_Ms : Positive) is
      Tmp : AC.PCM_Buffer (0 .. 511);
      Ds  : constant Natural := Natural'Max (1, Delta_Ms / 100);
   begin
      if M.State = Rec_Recording then
         for F in 0 .. 255 loop
            declare
               P : constant Integer := Integer (M.Synth_Phase mod 200);
               Cadence : constant Integer := (if ((M.Elapsed_Ds / 8) mod 5) = 0 then 2 else 11);
               V : constant Integer_16 :=
                 Clamp_S16 (Integer_32 ((if P < 100 then P * 24 - 1200 else (200 - P) * 24 - 1200) * Cadence));
            begin
               Tmp (F * 2) := V;
               Tmp (F * 2 + 1) := V;
               M.Synth_Phase := M.Synth_Phase + 1;
            end;
         end loop;
         Process_Input_Block (M, Tmp, 256, Delta_Ds => Ds);
      elsif M.State = Rec_Playing then
         M.Play_Ds := M.Play_Ds + Ds;
         M.VU_L_Pct := 52 + ((M.Play_Ds * 13) mod 28);
         M.VU_R_Pct := 50 + ((M.Play_Ds * 17) mod 28);
         M.Channels (1).Peak_Pct := (M.VU_L_Pct * M.Channels (1).Volume_Pct) / 100;
      else
         M.VU_L_Pct := (M.VU_L_Pct * 3) / 4;
         M.VU_R_Pct := (M.VU_R_Pct * 3) / 4;
      end if;
   end Step_Studio;

   ----------------------------------------------------------------------------
   --  Lossless 48 kHz 16-bit Stereo RIFF/WAVE Encoder (+ LIST/INFO Metadata)
   ----------------------------------------------------------------------------
   procedure Encode_WAV
     (M       : Model_State;
      Out_Buf : out AC.Byte_Array;
      Out_Len : out Natural;
      OK      : out Boolean)
   is
      Pos      : Natural := Out_Buf'First;
      Overflow : Boolean := False;

      procedure Put_B (B : Unsigned_8) is
      begin
         if Pos <= Out_Buf'Last then
            Out_Buf (Pos) := B;
            Pos := Pos + 1;
         else
            Overflow := True;
         end if;
      end Put_B;

      procedure Put_Str (S : String) is
      begin
         for Ch of S loop
            Put_B (Unsigned_8 (Character'Pos (Ch)));
         end loop;
      end Put_Str;

      procedure Put_LE16 (V : Unsigned_16) is
      begin
         Put_B (Unsigned_8 (V and 16#FF#));
         Put_B (Unsigned_8 (Shift_Right (V, 8) and 16#FF#));
      end Put_LE16;

      procedure Put_LE32 (V : Unsigned_32) is
      begin
         Put_B (Unsigned_8 (V and 16#FF#));
         Put_B (Unsigned_8 (Shift_Right (V, 8) and 16#FF#));
         Put_B (Unsigned_8 (Shift_Right (V, 16) and 16#FF#));
         Put_B (Unsigned_8 (Shift_Right (V, 24) and 16#FF#));
      end Put_LE32;

      Title_S : constant String :=
        (if M.Selected_Take in 1 .. M.Take_Count then AC.Image (M.Takes (M.Selected_Take).Title)
         else "CuBit Studio Recording");
      T_Len   : constant Natural := Title_S'Length + 1; -- NUL terminated
      T_Pad   : constant Natural := T_Len mod 2;
      Info_Sz : constant Natural := 4 + 8 + T_Len + T_Pad; -- "INFO" + "INAM" + len + str + pad
      Data_Sz : constant Natural := M.Rec_Frames * 4;      -- 48 kHz stereo S16LE
      RIFF_Sz : constant Natural := 4 + 24 + (8 + Info_Sz) + (8 + Data_Sz);
   begin
      Out_Len := 0;
      OK := False;
      if M.Rec_PCM = null or else M.Rec_Frames = 0 then
         return;
      end if;
      if RIFF_Sz + 8 > Out_Buf'Length then
         return;
      end if;

      Put_Str ("RIFF");
      Put_LE32 (Unsigned_32 (RIFF_Sz));
      Put_Str ("WAVE");

      --  fmt chunk (PCM, 2 ch, 48000 Hz, 16-bit)
      Put_Str ("fmt ");
      Put_LE32 (16);
      Put_LE16 (1);        -- PCM
      Put_LE16 (2);        -- stereo
      Put_LE32 (48000);    -- sample rate
      Put_LE32 (48000 * 4);-- byte rate
      Put_LE16 (4);        -- block align
      Put_LE16 (16);       -- bits per sample

      --  LIST/INFO metadata chunk
      Put_Str ("LIST");
      Put_LE32 (Unsigned_32 (Info_Sz));
      Put_Str ("INFO");
      Put_Str ("INAM");
      Put_LE32 (Unsigned_32 (T_Len));
      Put_Str (Title_S);
      Put_B (0);
      if T_Pad = 1 then Put_B (0); end if;

      --  data chunk
      Put_Str ("data");
      Put_LE32 (Unsigned_32 (Data_Sz));
      for I in 0 .. M.Rec_Frames * 2 - 1 loop
         declare
            S : constant Integer_16 := M.Rec_PCM (I);
            U : constant Unsigned_16 :=
              (if S < 0 then Unsigned_16 (Integer (S) + 65536) else Unsigned_16 (S));
         begin
            Put_LE16 (U);
         end;
      end loop;

      if not Overflow then
         Out_Len := Pos - Out_Buf'First;
         OK := True;
      end if;
   end Encode_WAV;
end Mixer_Model;
