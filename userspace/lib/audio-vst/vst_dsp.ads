------------------------------------------------------------------------------
--  CuBit Freestanding Real-Time VST DSP Primitives (48 kHz Stereo)
--
--  Zero heap allocations, zero external math library dependencies, denormal-
--  flushed single-precision DSP engines for the isolated VST plugin fleet:
--    * Oscillator_Engine : PolyBLEP Sine / Saw / Square / Triangle / Chord
--                          with built-in rhythmic Arpeggiator
--    * Filter_Engine     : Stereo Zavalishin TPT State-Variable Filter with
--                          LFO sweep (LowPass / BandPass / HighPass / Notch)
--    * FX_Engine         : Stereo Ping-Pong Delay + Overdrive + Bitcrusher
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with USB_MIDI_Ring;
with VST_Audio_Ring;

package VST_DSP is
   Sample_Rate : constant Float := Float (VST_Audio_Ring.Sample_Rate_Hz);

   function To_S16 (X : Float) return Integer_16;
   function From_S16 (S : Integer_16) return Float;

   ---------------------------------------------------------------------------
   --  1. Oscillator & Arpeggiator (vst-osc.app)
   ---------------------------------------------------------------------------
   type Wave_Kind is (Wave_Sine, Wave_Saw, Wave_Square, Wave_Triangle, Wave_Chord);
   type Arp_Mode  is (Arp_Off, Arp_Up, Arp_Down, Arp_Synthwave);

   Max_MIDI_Voices : constant := 4;

   type MIDI_Voice is record
      Active   : Boolean     := False;
      Gate     : Boolean     := False;
      Note     : Unsigned_8  := 60;
      Freq_Hz  : Float       := 261.6256;
      Velocity : Float       := 0.8;
      Phase    : Float       := 0.0;
      Env      : Float       := 0.0;
      Age      : Unsigned_64 := 0;
   end record;

   type MIDI_Voice_Array is array (1 .. Max_MIDI_Voices) of MIDI_Voice;

   type Osc_State is record
      Wave           : Wave_Kind := Wave_Sine;
      Arp            : Arp_Mode  := Arp_Off;
      Base_Freq_Hz   : Float     := 440.0;   --  A4
      Gain           : Float     := 0.65;
      Phase_1        : Float     := 0.0;
      Phase_2        : Float     := 0.0;
      Phase_3        : Float     := 0.0;
      Arp_Samples    : Natural   := 0;
      Arp_Step       : Natural   := 0;
      Attack_Left    : Natural   := 0;
      Env            : Float     := 1.0;
      Sequence       : Unsigned_64 := 0;
      MIDI_Mode      : Boolean     := False;
      MIDI_Bend      : Float       := 1.0;
      Voice_Clock    : Unsigned_64 := 0;
      Voices         : MIDI_Voice_Array := [others => <>];
   end record;

   function MIDI_Note_To_Hz (Note : Unsigned_8) return Float;

   procedure Apply_MIDI_Event
     (State : in out Osc_State;
      Ev    : USB_MIDI_Ring.MIDI_Event);

   function MIDI_Active_Voices (State : Osc_State) return Natural;

   procedure Render_Osc
     (State        : in out Osc_State;
      Produced_TSC : Unsigned_64;
      Generation   : Unsigned_64;
      Block        : out VST_Audio_Ring.Audio_Block);

   ---------------------------------------------------------------------------
   --  2. Stereo Zavalishin TPT State-Variable Filter (vst-filter.app)
   ---------------------------------------------------------------------------
   type Filter_Mode is (Mode_LowPass, Mode_BandPass, Mode_HighPass, Mode_Notch);

   type SVF_Channel is record
      IC1, IC2 : Float := 0.0;
   end record;

   type Filter_State is record
      Mode          : Filter_Mode := Mode_LowPass;
      Cutoff_Hz     : Float       := 1_200.0;
      Smooth_Cutoff : Float       := 1_200.0;
      Resonance     : Float       := 0.45;
      LFO_Depth  : Float       := 0.35;    --  0.0 .. 1.0
      Bypass     : Boolean     := False;
      LFO_Phase  : Float       := 0.0;
      Left       : SVF_Channel := (others => <>);
      Right      : SVF_Channel := (others => <>);
   end record;

   procedure Apply_MIDI_CC_Filter
     (State : in out Filter_State;
      Ev    : USB_MIDI_Ring.MIDI_Event);

   procedure Process_Filter
     (State : in out Filter_State;
      Block : in out VST_Audio_Ring.Audio_Block);

   ---------------------------------------------------------------------------
   --  3. Stereo Multi-FX: Ping-Pong Delay + Overdrive + Bitcrusher (vst-fx.app)
   ---------------------------------------------------------------------------
   Delay_Size : constant := 32_768;  --  power-of-two, ~682 ms at 48 kHz
   type Delay_Index is mod Delay_Size;
   type Delay_Line is array (Delay_Index) of Float;

   type FX_State is record
      Delay_Ms    : Float       := 220.0;  --  10 .. 600 ms
      Feedback    : Float       := 0.48;   --  0.0 .. 0.88
      Drive       : Float       := 0.0;    --  0.0 .. 1.0 (clean until dialed in)
      Crush       : Float       := 0.0;    --  0.0 .. 1.0
      Mix         : Float       := 0.40;   --  0.0 .. 1.0
      Bypass      : Boolean     := False;
      Head        : Delay_Index := 0;
      Damp_L      : Float       := 0.0;
      Damp_R      : Float       := 0.0;
      Hold_Count  : Natural     := 0;
      Hold_L      : Float       := 0.0;
      Hold_R      : Float       := 0.0;
      Line_L      : Delay_Line  := [others => 0.0];
      Line_R      : Delay_Line  := [others => 0.0];
   end record;

   procedure Process_FX
     (State : in out FX_State;
      Block : in out VST_Audio_Ring.Audio_Block);

end VST_DSP;
