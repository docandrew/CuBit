------------------------------------------------------------------------------
--  CuBit Modular VST Audio CCL-over-IPC Contract Constants
--
--  Pre-baked pure-CCL Endpoint descriptors and canonical FIPS 140-3 SHA-256
--  Schema_Key for AudioBlock_48k shared across the isolated VST audio plugins:
--    * com.cubit-os.audio.osc    (vst-osc.app    - PolyBLEP synth & arp)
--    * com.cubit-os.audio.filter (vst-filter.app - Zavalishin TPT SVF)
--    * com.cubit-os.audio.fx     (vst-fx.app     - Delay + Drive + Bitcrush)
--    * com.cubit-os.audio.out    (vst-out.app    - Mixer sink + RT latency)
--    * com.cubit-os.audio.scope  (vst-scope.app  - 3D Oscilloscope & VU tap)
--
--  Plugins link zero descriptor parsing and zero crypto code; dynamic CCL
--  clients (ccl-console.app, bench-audio-ccl.app) compute the exact same
--  256-bit Schema_Key locally from DESCRIBE and validate every splice with
--  SPARK-proved CCL.IPC.Patchbay.Plan_Splice.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Objects;

package CCL.IPC.Audio_Contract with
   SPARK_Mode => On
is
   --  Canonical role badge inside each isolated VST plugin's CCL.IPC.Server.
   PLUGIN_ROLE_BADGE : constant Unsigned_64 := 16#4155_4449_4F00_0001#;

   AUDIO_BLOCK_TYPE_SOURCE : constant String :=
     "(type AudioBlock_48k (record (sequence Integer) (frames Integer)))";

   MIDI_EVENT_TYPE_SOURCE : constant String :=
     "(type MIDI_Event (record (kind Integer) (channel Integer) (note Integer) (velocity Integer)))";

   AUDIO_AND_MIDI_TYPES : constant String :=
     AUDIO_BLOCK_TYPE_SOURCE & " " & MIDI_EVENT_TYPE_SOURCE;

   --  1. vst-osc.app: PolyBLEP wave, arpeggiator & MIDI polyphonic synth.
   OSC_DESCRIPTOR : constant String :=
     AUDIO_AND_MIDI_TYPES & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.audio.osc"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""set-wave"" (Value_Spec.Text 32) (Value_Spec.Text 128)) " &
     "    (Op ""set-freq"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-note"" (Value_Spec.Text 16) (Value_Spec.Text 128)) " &
     "    (Op ""set-arp"" (Value_Spec.Text 32) (Value_Spec.Text 128)) " &
     "    (Op ""set-gain"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256))] " &
     "  inlets => [" &
     "    (Inlet ""midi"" ""MIDI_Event"" mode => Ring.Lossless pages => 1 " &
     "      producers => Producers.Single_Producer)] " &
     "  outlets => [" &
     "    (Outlet ""out"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      consumers => Consumers.Multiple_Consumers)])";

   --  2. vst-filter.app: Resonant Zavalishin TPT State-Variable Filter
   --     (AudioBlock_48k in/out + MIDI_Event CC cutoff sweep inlet).
   FILTER_DESCRIPTOR : constant String :=
     AUDIO_AND_MIDI_TYPES & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.audio.filter"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""set-mode"" (Value_Spec.Text 32) (Value_Spec.Text 128)) " &
     "    (Op ""set-cutoff"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-resonance"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-lfo"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-bypass"" Value_Spec.Bool (Value_Spec.Text 128)) " &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256))] " &
     "  inlets => [" &
     "    (Inlet ""in"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      producers => Producers.Single_Producer) " &
     "    (Inlet ""midi"" ""MIDI_Event"" mode => Ring.Lossless pages => 1 " &
     "      producers => Producers.Single_Producer)] " &
     "  outlets => [" &
     "    (Outlet ""out"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      consumers => Consumers.Multiple_Consumers)])";

   --  3. vst-fx.app: Stereo Ping-Pong Delay + Soft-Clip Drive + Bitcrusher.
   FX_DESCRIPTOR : constant String :=
     AUDIO_BLOCK_TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.audio.fx"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""set-delay"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-feedback"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-drive"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-crush"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-mix"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-bypass"" Value_Spec.Bool (Value_Spec.Text 128)) " &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256))] " &
     "  inlets => [" &
     "    (Inlet ""in"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      producers => Producers.Single_Producer)] " &
     "  outlets => [" &
     "    (Outlet ""out"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      consumers => Consumers.Multiple_Consumers)])";

   --  4. mixer.svc: Live CuBit audio mixer service (Multiple_Producers Inlet
   --     straight into the HDA DMA period loop + live E2E latency telemetry).
   MIXER_ROLE_BADGE : constant Unsigned_64 := 16#4D49_5845_5200_0001#;

   MIXER_DESCRIPTOR : constant String :=
     AUDIO_BLOCK_TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.mixer"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""latency"" Value_Spec.Unit (Value_Spec.Text 512)) " &
     "    (Op ""reset-stats"" Value_Spec.Unit (Value_Spec.Text 128)) " &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256))] " &
     "  inlets => [" &
     "    (Inlet ""in"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      producers => Producers.Multiple_Producers)])";

   --  5. vst-scope.app: 3D beveled live Oscilloscope + Stereo VU probe.
   --     Supports both fan-out tap ((filter.out) |> scope.in) and inline
   --     pass-through ((osc.out) |> filter.in |> scope.in |> mixer.in).
   SCOPE_DESCRIPTOR : constant String :=
     AUDIO_BLOCK_TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.audio.scope"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""set-label"" (Value_Spec.Text 64) (Value_Spec.Text 128)) " &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256))] " &
     "  inlets => [" &
     "    (Inlet ""in"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      producers => Producers.Single_Producer)] " &
     "  outlets => [" &
     "    (Outlet ""out"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      consumers => Consumers.Multiple_Consumers)])";

   --  6. usb-audio.svc: Live USB Audio (UAC1/UAC2 Isochronous, e.g. Focusrite
   --     Scarlett) + USB MIDI 1.0 controller gateway.
   --     Port 1: Inlet  "in"    (AudioBlock_48k -> Scarlett Isoch OUT monitors)
   --     Port 2: Outlet "audio" (AudioBlock_48k <- Scarlett Isoch IN guitar/mic)
   --     Port 3: Outlet "midi"  (MIDI_Event     <- USB MIDI keyboard / knobs)
   USB_AUDIO_ROLE_BADGE : constant Unsigned_64 := 16#5553_4241_5544_0001#;

   USB_AUDIO_DESCRIPTOR : constant String :=
     AUDIO_AND_MIDI_TYPES & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.usb.audio"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""set-gain"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""set-channel"" (Value_Spec.Text 32) (Value_Spec.Text 128)) " &
     "    (Op ""inject-note"" (Value_Spec.Text 16) (Value_Spec.Text 128)) " &
     "    (Op ""inject-cc"" Value_Spec.Int (Value_Spec.Text 128)) " &
     "    (Op ""status"" Value_Spec.Unit (Value_Spec.Text 256))] " &
     "  inlets => [" &
     "    (Inlet ""in"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      producers => Producers.Single_Producer)] " &
     "  outlets => [" &
     "    (Outlet ""audio"" ""AudioBlock_48k"" mode => Ring.Realtime pages => 4 " &
     "      consumers => Consumers.Multiple_Consumers) " &
     "    (Outlet ""midi"" ""MIDI_Event"" mode => Ring.Lossless pages => 1 " &
     "      consumers => Consumers.Multiple_Consumers)])";

   --  Canonical FIPS 140-3 SHA-256 Schema_Key for AudioBlock_48k.
   --  Verified bit-for-bit against CCL.IPC.Descriptors in IPC_Tests.
   AUDIO_BLOCK_SCHEMA_KEY : constant CCL.Objects.Schema_Key :=
     [16#D096_A879_E0C1_CCA2#, 16#7B75_FBFB_2BB2_DEC1#,
      16#FBDB_A6FC_CFE2_5898#, 16#8D7F_F747_081A_A2AC#];
end CCL.IPC.Audio_Contract;
