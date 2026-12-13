------------------------------------------------------------------------------
--  CuBit Freestanding Real-Time VST DSP Primitives (Implementation)
------------------------------------------------------------------------------
pragma Ada_2022;

package body VST_DSP is

   Denormal_Floor : constant Float := 1.0e-18;
   Pi             : constant Float := 3.14159_26535_89793;

   function Flush (X : Float) return Float is
     (if abs X < Denormal_Floor then 0.0 else X);

   function Clamp (X, Lo, Hi : Float) return Float is
     (if X < Lo then Lo elsif X > Hi then Hi else X);

   function To_S16 (X : Float) return Integer_16 is
      S : constant Float := Clamp (X, -1.0, 1.0) * 32_767.0;
   begin
      return Integer_16 (S);
   end To_S16;

   function From_S16 (S : Integer_16) return Float is
     (Float (S) / 32_768.0);

   --  Fast freestanding sine of Turns in [0.0, 1.0) via minimax 5th-order poly.
   function Sin_Turns (Turns : Float) return Float is
      T  : Float := Turns;
      X  : Float;
      X2 : Float;
      S  : Float := 1.0;
   begin
      while T >= 1.0 loop
         T := T - 1.0;
      end loop;
      while T < 0.0 loop
         T := T + 1.0;
      end loop;
      if T >= 0.5 then
         T := T - 0.5;
         S := -1.0;
      end if;
      if T > 0.25 then
         T := 0.5 - T;
      end if;
      X := T * (2.0 * Pi);
      X2 := X * X;
      return S * X * (1.0 - X2 * (1.0 / 6.0 - X2 * (1.0 / 120.0 - X2 / 5040.0)));
   end Sin_Turns;

   function Cos_Turns (Turns : Float) return Float is
     (Sin_Turns (Turns + 0.25));

   --  PolyBLEP anti-aliasing correction for saw/square discontinuities.
   function Poly_BLEP (T, Dt : Float) return Float is
      U : Float;
   begin
      if Dt <= 0.0 then
         return 0.0;
      elsif T < Dt then
         U := T / Dt;
         return U + U - U * U - 1.0;
      elsif T > 1.0 - Dt then
         U := (T - 1.0) / Dt;
         return U * U + U + U + 1.0;
      else
         return 0.0;
      end if;
   end Poly_BLEP;

   function Soft_Clip (X : Float) return Float is
     (X / (1.0 + abs X));

   ---------------------------------------------------------------------------
   --  Oscillator & Arpeggiator
   ---------------------------------------------------------------------------
   --  Semitone frequency ratios for an 8-step A-minor synthwave bass/arp line:
   --  0, 3, 7, 12, 7, 10, 7, 3 (root, m3, P5, oct, P5, m7, P5, m3)
   type Ratio_Array is array (0 .. 7) of Float;
   Arp_Up_Ratios : constant Ratio_Array :=
     [1.0, 1.18921, 1.49831, 2.0, 1.0, 1.18921, 1.49831, 2.0];
   Arp_Down_Ratios : constant Ratio_Array :=
     [2.0, 1.49831, 1.18921, 1.0, 2.0, 1.49831, 1.18921, 1.0];
   Arp_Synthwave_Ratios : constant Ratio_Array :=
     [1.0, 1.0, 1.18921, 1.49831, 2.0, 1.49831, 1.78180, 1.49831];

   Step_Length_Samples : constant Natural := 6_000;  --  125 ms (120 BPM 16ths)

   function Advance_Phase (P, Dt : Float) return Float is
      Next : Float := P + Dt;
   begin
      if Next >= 1.0 then
         Next := Next - 1.0;
      end if;
      return Next;
   end Advance_Phase;

   function Osc_Sample (Wave : Wave_Kind; P, Dt : Float) return Float is
      V : Float;
   begin
      case Wave is
         when Wave_Sine =>
            return Sin_Turns (P);
         when Wave_Saw =>
            V := 2.0 * P - 1.0;
            return V - Poly_BLEP (P, Dt);
         when Wave_Square =>
            V := (if P < 0.5 then 1.0 else -1.0);
            V := V + Poly_BLEP (P, Dt);
            V := V - Poly_BLEP ((if P >= 0.5 then P - 0.5 else P + 0.5), Dt);
            return V * 0.75;
         when Wave_Triangle =>
            return (if P < 0.5 then 4.0 * P - 1.0 else 3.0 - 4.0 * P);
         when Wave_Chord =>
            V := 2.0 * P - 1.0;
            return V - Poly_BLEP (P, Dt);
      end case;
   end Osc_Sample;

   ---------------------------------------------------------------------------
   --  MIDI 12-TET Note Frequency & Polyphonic Voice Allocator
   ---------------------------------------------------------------------------
   type Semitone_Table is array (0 .. 11) of Float;
   Oct4_Hz : constant Semitone_Table :=
     [261.6256, 277.1826, 293.6648, 311.1270, 329.6276, 349.2282,
      369.9944, 391.9954, 415.3047, 440.0000, 466.1638, 493.8833];

   function MIDI_Note_To_Hz (Note : Unsigned_8) return Float is
      N      : constant Integer := Integer (Note mod 128);
      Octave : Integer := (N / 12) - 1;
      Semi   : constant Integer := N mod 12;
      Hz     : Float := Oct4_Hz (Semi);
   begin
      while Octave > 4 loop
         Hz := Hz * 2.0;
         Octave := Octave - 1;
      end loop;
      while Octave < 4 loop
         Hz := Hz * 0.5;
         Octave := Octave + 1;
      end loop;
      return Clamp (Hz, 20.0, 16_000.0);
   end MIDI_Note_To_Hz;

   procedure Apply_MIDI_Event
     (State : in out Osc_State;
      Ev    : USB_MIDI_Ring.MIDI_Event)
   is
      Slot   : Positive := 1;
      Found  : Boolean := False;
      Oldest : Unsigned_64 := Unsigned_64'Last;
   begin
      if Ev.Kind = USB_MIDI_Ring.Kind_Note_On and then Ev.Data2 > 0 then
         State.MIDI_Mode := True;
         State.Voice_Clock := State.Voice_Clock + 1;
         --  Reuse matching note first, then free voice, else steal oldest voice.
         for I in State.Voices'Range loop
            if State.Voices (I).Active and then State.Voices (I).Note = Ev.Data1 then
               Slot := I;
               Found := True;
               exit;
            end if;
         end loop;
         if not Found then
            for I in State.Voices'Range loop
               if not State.Voices (I).Active then
                  Slot := I;
                  Found := True;
                  exit;
               end if;
            end loop;
         end if;
         if not Found then
            for I in State.Voices'Range loop
               if State.Voices (I).Age < Oldest then
                  Oldest := State.Voices (I).Age;
                  Slot := I;
               end if;
            end loop;
         end if;
         State.Voices (Slot).Active   := True;
         State.Voices (Slot).Gate     := True;
         State.Voices (Slot).Note     := Ev.Data1;
         State.Voices (Slot).Freq_Hz  := MIDI_Note_To_Hz (Ev.Data1);
         State.Voices (Slot).Velocity := Clamp (Float (Ev.Data2) / 127.0, 0.15, 1.0);
         State.Voices (Slot).Age      := State.Voice_Clock;

      elsif Ev.Kind = USB_MIDI_Ring.Kind_Note_Off
        or else (Ev.Kind = USB_MIDI_Ring.Kind_Note_On and then Ev.Data2 = 0)
      then
         for I in State.Voices'Range loop
            if Ev.Data1 = 127 or else State.Voices (I).Note = Ev.Data1 then
               State.Voices (I).Gate := False;
            end if;
         end loop;

      elsif Ev.Kind = USB_MIDI_Ring.Kind_PitchBend then
         --  Map -8192 .. +8191 smoothly across +/- 2 semitones (0.8909 .. 1.1225).
         declare
            Norm : constant Float := Clamp (Float (Ev.Bend) / 8192.0, -1.0, 1.0);
         begin
            State.MIDI_Bend := 1.0 + Norm * (if Norm >= 0.0 then 0.12246 else 0.10910);
         end;
      end if;
   end Apply_MIDI_Event;

   function MIDI_Active_Voices (State : Osc_State) return Natural is
      Count : Natural := 0;
   begin
      for I in State.Voices'Range loop
         if State.Voices (I).Active then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end MIDI_Active_Voices;

   procedure Render_Osc
     (State        : in out Osc_State;
      Produced_TSC : Unsigned_64;
      Generation   : Unsigned_64;
      Block        : out VST_Audio_Ring.Audio_Block)
   is
      Freq_Base : constant Float := Clamp (State.Base_Freq_Hz, 20.0, 4_000.0);
      Gain_Now  : constant Float := Clamp (State.Gain, 0.0, 1.0);
      Ratio     : Float := 1.0;
      Freq      : Float;
      Dt1, Dt2, Dt3 : Float;
      L, R      : Float;
   begin
      State.Sequence := State.Sequence + 1;
      Block :=
        (Sequence     => State.Sequence,
         Produced_TSC => Produced_TSC,
         Generation   => Generation,
         Frame_Count  => VST_Audio_Ring.Block_Frames,
         Flags        => VST_Audio_Ring.Flag_Active,
         Samples      => [others => 0]);

      if State.MIDI_Mode then
         declare
            --  4 ms smooth attack, ~85 ms musical release at 48 kHz
            Attack_Coeff  : constant Float := 0.015;
            Release_Coeff : constant Float := 0.9992;
            Voice_Wave    : constant Wave_Kind :=
              (if State.Wave = Wave_Chord then Wave_Saw else State.Wave);
         begin
            for Frame in 0 .. VST_Audio_Ring.Block_Frames - 1 loop
               L := 0.0;
               R := 0.0;
               for I in State.Voices'Range loop
                  if State.Voices (I).Active then
                     if State.Voices (I).Gate then
                        State.Voices (I).Env :=
                          State.Voices (I).Env + (1.0 - State.Voices (I).Env) * Attack_Coeff;
                     else
                        State.Voices (I).Env := Flush (State.Voices (I).Env * Release_Coeff);
                        if State.Voices (I).Env < 0.0005 then
                           State.Voices (I).Env := 0.0;
                           State.Voices (I).Active := False;
                        end if;
                     end if;
                     if State.Voices (I).Active then
                        Freq := Clamp (State.Voices (I).Freq_Hz * State.MIDI_Bend, 20.0, 16_000.0);
                        Dt1 := Freq / Sample_Rate;
                        declare
                           S : constant Float :=
                             Osc_Sample (Voice_Wave, State.Voices (I).Phase, Dt1)
                             * State.Voices (I).Env * State.Voices (I).Velocity * 0.45;
                           --  Subtle stereo spread across the 4 polyphonic voices
                           Pan_L : constant Float :=
                             (if I mod 2 = 1 then 1.0 else 0.85);
                           Pan_R : constant Float :=
                             (if I mod 2 = 1 then 0.85 else 1.0);
                        begin
                           L := L + S * Pan_L;
                           R := R + S * Pan_R;
                        end;
                        State.Voices (I).Phase := Advance_Phase (State.Voices (I).Phase, Dt1);
                     end if;
                  end if;
               end loop;
               Block.Samples (Frame * 2)     := To_S16 (Soft_Clip (L * Gain_Now * 1.4));
               Block.Samples (Frame * 2 + 1) := To_S16 (Soft_Clip (R * Gain_Now * 1.4));
            end loop;
            return;
         end;
      end if;

      for Frame in 0 .. VST_Audio_Ring.Block_Frames - 1 loop
         if State.Arp /= Arp_Off then
            State.Arp_Samples := State.Arp_Samples + 1;
            if State.Arp_Samples >= Step_Length_Samples then
               State.Arp_Samples := 0;
               State.Arp_Step := (State.Arp_Step + 1) mod 8;
               State.Attack_Left := 144;  --  3 ms smooth attack (no click)
            end if;
            if State.Attack_Left > 0 then
               State.Env := State.Env + (1.0 - State.Env) * 0.04;
               State.Attack_Left := State.Attack_Left - 1;
            else
               State.Env := Flush (State.Env * 0.99965 + 0.25 * 0.00035);
            end if;

            case State.Arp is
               when Arp_Off       => Ratio := 1.0;
               when Arp_Up        => Ratio := Arp_Up_Ratios (State.Arp_Step);
               when Arp_Down      => Ratio := Arp_Down_Ratios (State.Arp_Step);
               when Arp_Synthwave => Ratio := Arp_Synthwave_Ratios (State.Arp_Step);
            end case;
         else
            Ratio := 1.0;
            State.Env := 1.0;
         end if;

         Freq := Clamp (Freq_Base * Ratio, 20.0, 16_000.0);
         Dt1 := Freq / Sample_Rate;

         if State.Wave = Wave_Chord then
            --  Detuned minor triad spread across stereo field.
            Dt2 := Clamp (Freq * 1.18921, 20.0, 16_000.0) / Sample_Rate;
            Dt3 := Clamp (Freq * 1.49831, 20.0, 16_000.0) / Sample_Rate;
            declare
               S1 : constant Float := Osc_Sample (Wave_Saw, State.Phase_1, Dt1);
               S2 : constant Float := Osc_Sample (Wave_Saw, State.Phase_2, Dt2);
               S3 : constant Float := Osc_Sample (Wave_Saw, State.Phase_3, Dt3);
            begin
               L := (S1 * 0.45 + S2 * 0.35 + S3 * 0.20) * State.Env * Gain_Now;
               R := (S1 * 0.45 + S2 * 0.20 + S3 * 0.35) * State.Env * Gain_Now;
            end;
            State.Phase_1 := Advance_Phase (State.Phase_1, Dt1);
            State.Phase_2 := Advance_Phase (State.Phase_2, Dt2);
            State.Phase_3 := Advance_Phase (State.Phase_3, Dt3);
         else
            declare
               S1 : constant Float := Osc_Sample (State.Wave, State.Phase_1, Dt1);
            begin
               L := S1 * State.Env * Gain_Now;
               R := L;
            end;
            State.Phase_1 := Advance_Phase (State.Phase_1, Dt1);
         end if;

         Block.Samples (Frame * 2)     := To_S16 (L);
         Block.Samples (Frame * 2 + 1) := To_S16 (R);
      end loop;
   end Render_Osc;

   ---------------------------------------------------------------------------
   --  Stereo Zavalishin TPT State-Variable Filter
   ---------------------------------------------------------------------------
   procedure Apply_MIDI_CC_Filter
     (State : in out Filter_State;
      Ev    : USB_MIDI_Ring.MIDI_Event)
   is
      Norm  : Float;
      Curve : Float;
   begin
      if Ev.Kind = USB_MIDI_Ring.Kind_CC then
         Norm := Clamp (Float (Ev.Data2) / 127.0, 0.0, 1.0);
         --  Smooth musical cubic curve across 80 Hz .. 12_000 Hz
         Curve := Norm * Norm * (0.25 + 0.75 * Norm);
         State.Cutoff_Hz := 80.0 + Curve * 11_920.0;
      end if;
   end Apply_MIDI_CC_Filter;

   procedure Process_Filter
     (State : in out Filter_State;
      Block : in out VST_Audio_Ring.Audio_Block)
   is
      LFO_Rate_Hz : constant Float := 0.35 + Clamp (State.LFO_Depth, 0.0, 1.0) * 2.2;
      LFO_Step    : constant Float := LFO_Rate_Hz / Sample_Rate;
      Res         : constant Float := Clamp (State.Resonance, 0.0, 0.95);
      K           : constant Float := 2.0 - 2.0 * Res;
      LFO_Val     : Float;
      Mod_Cutoff  : Float;
      Turns       : Float;
      Cos_T       : Float;
      G, A1, A2, A3 : Float;

      procedure Step_SVF
        (Ch     : in out SVF_Channel;
         Input  : Float;
         Output : out Float)
      is
         V3 : constant Float := Input - Ch.IC2;
         V1 : constant Float := A1 * Ch.IC1 + A2 * V3;
         V2 : constant Float := Ch.IC2 + A2 * Ch.IC1 + A3 * V3;
         Lo : constant Float := V2;
         Bp : constant Float := V1;
         Hi : constant Float := Input - K * V1 - V2;
      begin
         Ch.IC1 := Flush (2.0 * V1 - Ch.IC1);
         Ch.IC2 := Flush (2.0 * V2 - Ch.IC2);
         case State.Mode is
            when Mode_LowPass  => Output := Lo;
            when Mode_BandPass => Output := Bp;
            when Mode_HighPass => Output := Hi;
            when Mode_Notch    => Output := Lo + Hi;
         end case;
      end Step_SVF;
   begin
      if State.Bypass then
         return;
      end if;

      for Frame in 0 .. VST_Audio_Ring.Block_Frames - 1 loop
         if Frame mod 8 = 0 then
            --  6 kHz sub-block LFO & cutoff smoothing: eliminates zipper noise
            --  during resonant sweeps or live (filter.set-cutoff ...) changes.
            State.LFO_Phase := State.LFO_Phase + LFO_Step * 8.0;
            if State.LFO_Phase >= 1.0 then
               State.LFO_Phase := State.LFO_Phase - 1.0;
            end if;
            LFO_Val := (if State.LFO_Phase < 0.5
                        then 4.0 * State.LFO_Phase - 1.0
                        else 3.0 - 4.0 * State.LFO_Phase);
            State.Smooth_Cutoff :=
              State.Smooth_Cutoff + (State.Cutoff_Hz - State.Smooth_Cutoff) * 0.08;
            Mod_Cutoff := Clamp
              (State.Smooth_Cutoff * (1.0 + Clamp (State.LFO_Depth, 0.0, 1.0) * 0.75 * LFO_Val),
               40.0, 18_000.0);
            Turns := Mod_Cutoff / (2.0 * Sample_Rate);
            Cos_T := Cos_Turns (Turns);
            if Cos_T < 0.05 then
               Cos_T := 0.05;
            end if;
            G  := Sin_Turns (Turns) / Cos_T;
            A1 := 1.0 / (1.0 + G * (G + K));
            A2 := G * A1;
            A3 := G * A2;
         end if;

         declare
            In_L  : constant Float := From_S16 (Block.Samples (Frame * 2));
            In_R  : constant Float := From_S16 (Block.Samples (Frame * 2 + 1));
            Out_L, Out_R : Float;
         begin
            Step_SVF (State.Left, In_L, Out_L);
            Step_SVF (State.Right, In_R, Out_R);
            Block.Samples (Frame * 2)     := To_S16 (Soft_Clip (Out_L));
            Block.Samples (Frame * 2 + 1) := To_S16 (Soft_Clip (Out_R));
         end;
      end loop;
   end Process_Filter;

   ---------------------------------------------------------------------------
   --  Stereo Multi-FX: Ping-Pong Delay + Overdrive + Bitcrusher
   ---------------------------------------------------------------------------
   procedure Process_FX
     (State : in out FX_State;
      Block : in out VST_Audio_Ring.Audio_Block)
   is
      Lag_Samples : constant Natural := Natural
        (Clamp (State.Delay_Ms, 10.0, 600.0) * (Sample_Rate / 1_000.0));
      Lag_Offset  : constant Delay_Index := Delay_Index (Lag_Samples);
      Fb          : constant Float := Clamp (State.Feedback, 0.0, 0.88);
      Drive_Amt   : constant Float := Clamp (State.Drive, 0.0, 1.0);
      Crush_Amt   : constant Float := Clamp (State.Crush, 0.0, 1.0);
      Wet         : constant Float := Clamp (State.Mix, 0.0, 1.0);
      Dry         : constant Float := 1.0 - Wet;
      Hold_Step   : constant Positive := 1 + Natural (Crush_Amt * 20.0);
      Quant_Steps : constant Float := 4.0 + (1.0 - Crush_Amt) * 252.0;
   begin
      if State.Bypass then
         return;
      end if;

      for Frame in 0 .. VST_Audio_Ring.Block_Frames - 1 loop
         declare
            In_L : Float := From_S16 (Block.Samples (Frame * 2));
            In_R : Float := From_S16 (Block.Samples (Frame * 2 + 1));
            Tap_L, Tap_R : Float;
            Proc_L, Proc_R : Float;
         begin
            --  1. Warm soft-clip overdrive
            if Drive_Amt > 0.01 then
               declare
                  Gain : constant Float := 1.0 + Drive_Amt * 7.0;
               begin
                  In_L := Soft_Clip (In_L * Gain);
                  In_R := Soft_Clip (In_R * Gain);
               end;
            end if;

            --  2. Lo-fi bitcrusher + sample-rate reduction
            if Crush_Amt > 0.01 then
               if State.Hold_Count = 0 then
                  State.Hold_L := Float (Integer (In_L * Quant_Steps)) / Quant_Steps;
                  State.Hold_R := Float (Integer (In_R * Quant_Steps)) / Quant_Steps;
               end if;
               State.Hold_Count := (State.Hold_Count + 1) mod Hold_Step;
               In_L := State.Hold_L;
               In_R := State.Hold_R;
            end if;

            --  3. Stereo ping-pong delay with warm high-frequency loop damping
            Tap_L := State.Line_L (State.Head - Lag_Offset);
            Tap_R := State.Line_R (State.Head - Lag_Offset);

            State.Damp_L := Flush (State.Damp_L * 0.35 + Tap_L * 0.65);
            State.Damp_R := Flush (State.Damp_R * 0.35 + Tap_R * 0.65);

            State.Head := State.Head + 1;
            State.Line_L (State.Head) := Flush (In_L + State.Damp_R * Fb);
            State.Line_R (State.Head) := Flush (In_R + State.Damp_L * Fb);

            Proc_L := Soft_Clip (In_L * Dry + Tap_L * Wet);
            Proc_R := Soft_Clip (In_R * Dry + Tap_R * Wet);

            Block.Samples (Frame * 2)     := To_S16 (Proc_L);
            Block.Samples (Frame * 2 + 1) := To_S16 (Proc_R);
         end;
      end loop;
   end Process_FX;

end VST_DSP;
