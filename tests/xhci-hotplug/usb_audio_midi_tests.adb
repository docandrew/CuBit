--  Hosted regression tests for USB MIDI 1.0, UAC1/UAC2 (Focusrite Scarlett)
--  descriptor decoding, xHCI Isochronous endpoint/TRB builders, lock-free
--  USB_MIDI_Ring, and S16/S24/S32 PCM guitar/audio codec.
pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with USB_Configurations;
with USB_Device_Roles;
with USB_MIDI_Ring;
with USB_PCM_Decode;
with XHCI_Isoch;
with XHCI_Topology;

procedure USB_Audio_MIDI_Tests is
   use type USB_Configurations.Decode_Result;
   use type USB_Device_Roles.Role;

   Checks : Natural := 0;

   procedure Expect (Cond : Boolean; Msg : String) is
   begin
      Checks := Checks + 1;
      if not Cond then
         Ada.Text_IO.Put_Line ("usb-audio-midi-tests: FAIL " & Msg);
         raise Program_Error;
      end if;
   end Expect;

   ---------------------------------------------------------------------------
   --  1. Synthetic USB MIDI 1.0 Keyboard Configuration Descriptor
   ---------------------------------------------------------------------------
   MIDI_Config : constant USB_Configurations.Bytes (1 .. 32) :=
     [ --  Configuration descriptor (9 B, total 32 B, value 1)
       9, 2, 32, 0, 1, 1, 0, 16#80#, 50,
       --  Interface 1 Alt 0: Audio (0x01) / MIDIStreaming (0x03) / Proto 0
       9, 4, 1, 0, 2, 16#01#, 16#03#, 0, 0,
       --  Bulk IN EP 0x81, maxPacket=64
       7, 5, 16#81#, 16#02#, 64, 0, 0,
       --  Bulk OUT EP 0x02, maxPacket=64
       7, 5, 16#02#, 16#02#, 64, 0, 0 ];

   ---------------------------------------------------------------------------
   --  2. Synthetic Focusrite Scarlett 2i2 / 4i4 UAC2 Descriptor
   ---------------------------------------------------------------------------
   Scarlett_Config : constant USB_Configurations.Bytes (1 .. 127) :=
     [ --  Configuration descriptor (9 B, total 127 B, 3 interfaces, value 1)
       9, 2, 127, 0, 3, 1, 0, 16#80#, 250,
       --  IF 0 Alt 0: AudioControl UAC2 (0x01 / 0x01 / 0x20)
       9, 4, 0, 0, 0, 16#01#, 16#01#, 16#20#, 0,
       --  CS_INTERFACE Clock Source (0x24 / subtype 0x0A, Clock_ID = 41)
       8, 16#24#, 16#0A#, 41, 16#03#, 16#07#, 0, 0,
       --  IF 1 Alt 0: AudioStreaming zero-bandwidth idle setting
       9, 4, 1, 0, 0, 16#01#, 16#02#, 16#20#, 0,
       --  IF 1 Alt 1: AudioStreaming UAC2 Capture (0x01 / 0x02 / 0x20)
       9, 4, 1, 1, 1, 16#01#, 16#02#, 16#20#, 0,
       --  CS_INTERFACE AS_GENERAL UAC2 (16 B): bFormatType=1, bmFormats=1 (PCM), bNrChannels=2
       16, 16#24#, 16#01#, 2, 0, 1, 1, 0, 0, 0, 2, 3, 0, 0, 0, 0,
       --  CS_INTERFACE FORMAT_TYPE UAC2 (6 B): Type I, Subslot=4 (S32LE), BitRes=24
       6, 16#24#, 16#02#, 1, 4, 24,
       --  Isoch IN EP 0x82 (async, maxPacket=64, interval=1 -> 125us HS)
       7, 5, 16#82#, 16#05#, 64, 0, 1,
       --  IF 2 Alt 0: AudioStreaming zero-bandwidth idle setting
       9, 4, 2, 0, 0, 16#01#, 16#02#, 16#20#, 0,
       --  IF 2 Alt 1: AudioStreaming UAC2 Playback (0x01 / 0x02 / 0x20)
       9, 4, 2, 1, 2, 16#01#, 16#02#, 16#20#, 0,
       --  CS_INTERFACE AS_GENERAL UAC2 (16 B): 2ch PCM
       16, 16#24#, 16#01#, 1, 0, 1, 1, 0, 0, 0, 2, 3, 0, 0, 0, 0,
       --  CS_INTERFACE FORMAT_TYPE UAC2 (6 B): Type I, Subslot=4, BitRes=24
       6, 16#24#, 16#02#, 1, 4, 24,
       --  Isoch OUT EP 0x01 (async, maxPacket=64, interval=1)
       7, 5, 16#01#, 16#05#, 64, 0, 1,
       --  Isoch IN Feedback EP 0x81 (feedback, maxPacket=4, interval=4)
       7, 5, 16#81#, 16#11#, 4, 0, 4 ];

   Cfg  : USB_Configurations.Configuration;
   Res  : USB_Configurations.Decode_Result;
   Role : USB_Device_Roles.Selection;
begin
   --  1. Decode standalone USB MIDI keyboard
   USB_Configurations.Decode (MIDI_Config, Cfg, Res);
   Expect (Res = USB_Configurations.Decoded, "MIDI config valid");
   Expect (Cfg.MIDI.Present, "MIDI interface decoded");
   Expect (Cfg.MIDI.Input.Address = 16#81# and then Cfg.MIDI.Input.Packet_Bytes = 64,
           "MIDI Bulk IN EP 0x81");
   Expect (Cfg.MIDI.Output.Address = 16#02# and then Cfg.MIDI.Output.Packet_Bytes = 64,
           "MIDI Bulk OUT EP 0x02");
   Expect (not Cfg.Audio.Capture.Present, "MIDI keyboard has no audio capture");
   Role := USB_Device_Roles.Select_Roles
     (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
      Audio_Free => True, MIDI_Free => True);
   Expect (Role.Kind = USB_Device_Roles.Audio_MIDI_Role, "MIDI selects Audio_MIDI_Role");
   Expect (Role.MIDI and then not Role.Audio, "MIDI flag set, Audio flag clear");

   --  2. Decode Focusrite Scarlett UAC2 interface
   USB_Configurations.Decode (Scarlett_Config, Cfg, Res);
   Expect (Res = USB_Configurations.Decoded, "Scarlett UAC2 config valid");
   Expect (Cfg.Audio.Present, "AudioControl + AudioStreaming decoded");
   Expect (Cfg.Audio.Protocol = 16#20#, "UAC2 protocol 0x20 detected");
   Expect (Cfg.Audio.Clock_ID = 41, "UAC2 Clock Source ID=41 extracted");
   Expect (Cfg.Audio.Capture.Present, "Capture Isoch IN decoded");
   Expect (Cfg.Audio.Capture.Number = 1 and then Cfg.Audio.Capture.Alt_Setting = 1,
           "Capture IF=1 Alt=1");
   Expect (Cfg.Audio.Capture.Channels = 2 and then Cfg.Audio.Capture.Subslot_Bytes = 4
           and then Cfg.Audio.Capture.Bit_Resolution = 24, "Capture 2ch 24-in-32bit PCM");
   Expect (Cfg.Audio.Capture.Data.Address = 16#82# and then Cfg.Audio.Capture.Data.Packet_Bytes = 64,
           "Capture Isoch EP 0x82");
   Expect (Cfg.Audio.Playback.Present, "Playback Isoch OUT decoded");
   Expect (Cfg.Audio.Playback.Data.Address = 16#01# and then Cfg.Audio.Playback.Data.Packet_Bytes = 64,
           "Playback Isoch EP 0x01");
   Expect (Cfg.Audio.Playback.Feedback.Address = 16#81# and then Cfg.Audio.Playback.Feedback.Packet_Bytes = 4,
           "Playback Async Feedback EP 0x81");
   Role := USB_Device_Roles.Select_Roles
     (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
      Audio_Free => True, MIDI_Free => True);
   Expect (Role.Kind = USB_Device_Roles.Audio_MIDI_Role and then Role.Audio,
           "Scarlett selects Audio_MIDI_Role with Audio=True");

   --  3. xHCI Isochronous Endpoint Context & TRB checks
   declare
      Words : constant XHCI_Isoch.Endpoint_Context_Words :=
        XHCI_Isoch.Build_Context_Words
          (S          => XHCI_Topology.High_Speed,
           Is_Input   => True,
           Packet     => Cfg.Audio.Capture.Data.Packet_Bytes,
           Burst      => Cfg.Audio.Capture.Data.Max_Burst,
           Descriptor => Cfg.Audio.Capture.Data.Interval);
      Ctrl  : constant Unsigned_32 := XHCI_Isoch.Isoch_TRB_Control (Is_Input => True);
   begin
      Expect (XHCI_Isoch.Isoch_Interval (XHCI_Topology.High_Speed, 1) = 0, "HS bInterval=1 -> 0");
      Expect (XHCI_Isoch.Isoch_Interval (XHCI_Topology.Full_Speed, 1) = 3, "FS bInterval=1 -> 3 (1ms)");
      --  CErr (bits 2:1) must be 0 for Isoch endpoints; EP_Type (bits 5:3) = 5 (Isoch IN)
      Expect ((Words.DW1 and 16#06#) = 0, "Isoch CErr = 0");
      Expect ((Shift_Right (Words.DW1, 3) and 16#07#) = 5, "Isoch IN EP_Type = 5");
      Expect (Words.DW4 >= 64, "Max_ESIT_Payload >= Max_Packet");
      Expect ((Ctrl and XHCI_Isoch.TRB_SIA) /= 0, "Isoch TRB SIA set");
      Expect ((Ctrl and XHCI_Isoch.TRB_ISP) /= 0, "Isoch IN TRB ISP set");
      Expect (XHCI_Isoch.Is_Ring_Slip (XHCI_Isoch.COMP_RING_OVERRUN), "Ring overrun is slip");
      Expect (XHCI_Isoch.Is_Ring_Slip (XHCI_Isoch.COMP_RING_UNDERRUN), "Ring underrun is slip");
      Expect (not XHCI_Isoch.Is_Ring_Slip (1), "Success is not slip");
   end;

   --  4. USB_MIDI_Ring decode + lock-free FIFO + Active handshake
   declare
      Ring : USB_MIDI_Ring.Ring_Buffer;
      Ev, Out_Ev : USB_MIDI_Ring.MIDI_Event;
      Valid, Pushed, Taken : Boolean;
   begin
      USB_MIDI_Ring.Initialize (Ring);
      Expect (USB_MIDI_Ring.Is_Active (Ring), "MIDI ring active after init");

      --  Note On C4 (60) vel 100 on Ch 0: CIN=0x09, status=0x90
      USB_MIDI_Ring.Decode_USB_Packet (16#09#, 16#90#, 60, 100, 111, Ev, Valid);
      Expect (Valid and then Ev.Kind = USB_MIDI_Ring.Kind_Note_On
              and then Ev.Data1 = 60 and then Ev.Data2 = 100, "Decode MIDI Note On C4");
      USB_MIDI_Ring.Push (Ring, Ev, Pushed);
      Expect (Pushed, "Push MIDI Note On");

      --  Note On with velocity 0 -> normalized to Kind_Note_Off
      USB_MIDI_Ring.Decode_USB_Packet (16#09#, 16#90#, 60, 0, 222, Ev, Valid);
      Expect (Valid and then Ev.Kind = USB_MIDI_Ring.Kind_Note_Off
              and then Ev.Data1 = 60, "Note On vel=0 normalized to Note Off");
      USB_MIDI_Ring.Push (Ring, Ev, Pushed);
      Expect (Pushed, "Push MIDI Note Off");

      --  CC #74 value 96: CIN=0x0B, status=0xB0
      USB_MIDI_Ring.Decode_USB_Packet (16#0B#, 16#B0#, 74, 96, 333, Ev, Valid);
      Expect (Valid and then Ev.Kind = USB_MIDI_Ring.Kind_CC
              and then Ev.Data1 = 74 and then Ev.Data2 = 96, "Decode MIDI CC #74");
      USB_MIDI_Ring.Push (Ring, Ev, Pushed);
      Expect (Pushed, "Push MIDI CC");

      USB_MIDI_Ring.Pop (Ring, Out_Ev, Taken);
      Expect (Taken and then Out_Ev.Kind = USB_MIDI_Ring.Kind_Note_On and then Out_Ev.Data1 = 60,
              "Pop FIFO #1 Note On");
      USB_MIDI_Ring.Pop (Ring, Out_Ev, Taken);
      Expect (Taken and then Out_Ev.Kind = USB_MIDI_Ring.Kind_Note_Off, "Pop FIFO #2 Note Off");
      USB_MIDI_Ring.Pop (Ring, Out_Ev, Taken);
      Expect (Taken and then Out_Ev.Kind = USB_MIDI_Ring.Kind_CC and then Out_Ev.Data2 = 96,
              "Pop FIFO #3 CC");
      USB_MIDI_Ring.Pop (Ring, Out_Ev, Taken);
      Expect (not Taken, "Empty MIDI ring returns Taken=False");

      USB_MIDI_Ring.Mark_Inactive (Ring);
      Expect (not USB_MIDI_Ring.Is_Active (Ring), "MIDI ring inactive after Mark_Inactive");
   end;

   --  5. USB_PCM_Decode S16LE, S24_3LE, and S32LE (Focusrite Scarlett 2ch guitar)
   declare
      --  Scarlett S32LE 2ch frame: Ch1 = +0.5 (0x4000_0000 -> +16384), Ch2 = 0
      S32_Frame : constant USB_PCM_Decode.Byte_Array (0 .. 7) :=
        [16#00#, 16#00#, 16#00#, 16#40#,   --  Ch1 = +16384 in top 16 bits
         16#00#, 16#00#, 16#00#, 16#00#];  --  Ch2 = 0
      S24_Frame : constant USB_PCM_Decode.Byte_Array (0 .. 5) :=
        [16#00#, 16#00#, 16#40#,           --  Ch1 = +16384
         16#00#, 16#00#, 16#C0#];          --  Ch2 = -16384
      Enc_Buf   : USB_PCM_Decode.Byte_Array (0 .. 7) := [others => 0];
      Pair      : USB_PCM_Decode.Sample_Pair;
   begin
      --  Guitar on Ch1 routed as Mono_Mix -> appears equally in L and R!
      Pair := USB_PCM_Decode.Decode_Frame
        (S32_Frame, 0, Channels => 2, Subslot => 4,
         Routing => USB_PCM_Decode.Route_Mono_Mix, Gain_Pct => 100);
      Expect (Pair.Left = 16_384 and then Pair.Right = 16_384,
              "Scarlett S32LE Ch1 guitar mono-mix centered");

      --  400% guitar boost saturates cleanly without integer overflow!
      Pair := USB_PCM_Decode.Decode_Frame
        (S32_Frame, 0, Channels => 2, Subslot => 4,
         Routing => USB_PCM_Decode.Route_Mono_Ch1, Gain_Pct => 400);
      Expect (Pair.Left = 32_767 and then Pair.Right = 32_767,
              "S32LE 400% gain saturates cleanly");

      --  S24_3LE Stereo keeps L=+16384 and R=-16384
      Pair := USB_PCM_Decode.Decode_Frame
        (S24_Frame, 0, Channels => 2, Subslot => 3,
         Routing => USB_PCM_Decode.Route_Stereo, Gain_Pct => 100);
      Expect (Pair.Left = 16_384 and then Pair.Right = -16_384,
              "S24_3LE stereo L/R preserved");

      --  Encode_Frame S32LE round-trip
      USB_PCM_Decode.Encode_Frame
        (Enc_Buf, 0, Channels => 2, Subslot => 4,
         Pair => (Left => 12_345, Right => -9_876));
      Pair := USB_PCM_Decode.Decode_Frame
        (Enc_Buf, 0, Channels => 2, Subslot => 4,
         Routing => USB_PCM_Decode.Route_Stereo, Gain_Pct => 100);
      Expect (Pair.Left = 12_345 and then Pair.Right = -9_876,
              "S32LE Encode_Frame -> Decode_Frame round-trip");
   end;

   --  6. Roland Juno-G (0582:00A6) & vendor-specific Roland MIDI quirks
   declare
      --  Config (9) + Vendor IF 0 (9, class=0xFF, subclass=0x00, 2 eps) +
      --  Bulk OUT 0x01 (7) + Bulk IN 0x82 (7) = 32 bytes.
      Juno_G_Bulk : constant USB_Configurations.Bytes (1 .. 32) :=
        [9, 2, 32, 0, 1, 1, 0, 16#C0#, 0,
         9, 4, 0, 0, 2, 16#FF#, 0, 0, 0,
         7, 5, 16#01#, 2, 64, 0, 0,
         7, 5, 16#82#, 2, 64, 0, 0];
      --  Same layout with Interrupt IN (bmAttributes=3, bInterval=1).
      Juno_G_Intr : constant USB_Configurations.Bytes (1 .. 32) :=
        [9, 2, 32, 0, 1, 1, 0, 16#C0#, 0,
         9, 4, 0, 0, 2, 16#FF#, 0, 0, 0,
         7, 5, 16#01#, 2, 64, 0, 0,
         7, 5, 16#82#, 3, 64, 0, 1];
      --  Generic Roland vendor-specific MIDIStreaming (class=0xFF, subclass=0x03) on IF 1.
      Roland_Sub3 : constant USB_Configurations.Bytes (1 .. 32) :=
        [9, 2, 32, 0, 1, 1, 0, 16#C0#, 0,
         9, 4, 1, 0, 2, 16#FF#, 3, 0, 0,
         7, 5, 16#01#, 2, 64, 0, 0,
         7, 5, 16#81#, 2, 64, 0, 0];
      Cfg : USB_Configurations.Configuration;
      Res : USB_Configurations.Decode_Result;
   begin
      USB_Configurations.Decode
        (Juno_G_Bulk, Cfg, Res, Vendor_ID => 16#0582#, Product_ID => 16#00A6#);
      Expect (Res = USB_Configurations.Decoded
              and then Cfg.MIDI.Present
              and then Cfg.MIDI.Number = 0
              and then Cfg.MIDI.Input.Address = 16#82#
              and then not Cfg.MIDI.Input_Interrupt,
              "Roland Juno-G (0582:00A6) Bulk IN/OUT recognized as MIDI");

      USB_Configurations.Decode
        (Juno_G_Intr, Cfg, Res, Vendor_ID => 16#0582#, Product_ID => 16#00A6#);
      Expect (Res = USB_Configurations.Decoded
              and then Cfg.MIDI.Present
              and then Cfg.MIDI.Input.Address = 16#82#
              and then Cfg.MIDI.Input_Interrupt
              and then Cfg.MIDI.Input.Interval = 1,
              "Roland Juno-G (0582:00A6) Interrupt IN recognized as MIDI");

      USB_Configurations.Decode
        (Juno_G_Bulk, Cfg, Res, Vendor_ID => 16#1234#, Product_ID => 16#5678#);
      Expect (Res = USB_Configurations.Decoded and then not Cfg.MIDI.Present,
              "Non-Roland vendor class 0xFF not misclassified as MIDI");

      USB_Configurations.Decode
        (Roland_Sub3, Cfg, Res, Vendor_ID => 16#0582#, Product_ID => 16#0123#);
      Expect (Res = USB_Configurations.Decoded
              and then Cfg.MIDI.Present
              and then Cfg.MIDI.Number = 1
              and then Cfg.MIDI.Input.Address = 16#81#,
              "Roland vendor class 0xFF/0x03 recognized as MIDI");
   end;

   Ada.Text_IO.Put_Line ("usb-audio-midi-tests: PASS" & Natural'Image (Checks) & " checks");
end USB_Audio_MIDI_Tests;
