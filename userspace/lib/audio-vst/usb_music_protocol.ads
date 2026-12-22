------------------------------------------------------------------------------
--  CuBit System-Only USB Audio (UAC1/UAC2) & USB MIDI 1.0 IPC Protocol
--
--  Mirrors USB_CCID_Protocol (Slice C): devmgr hands System-only usb-audio.svc
--  a badged endpoint to each xhci.drv instance carrying Music_Badge.
--  Control/status uses tiny IPC messages; real-time MIDI events and 48 kHz
--  Isochronous audio blocks flow directly through CAP_MEMORY shared rings
--  with zero per-packet IPC copies.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package USB_Music_Protocol with
   SPARK_Mode => On,
   Pure
is
   USB_Audio_Service_Role : constant := 60;
   Music_Badge            : constant Unsigned_64 := 16#5553_424D_5553_4943#;

   --  devmgr -> usb-audio.svc discovery (System domain only).
   --  words(0) = xhci instance index (0, 1, ...)
   --  Reply: w0 = total xhci count, w1 = 1 if carried endpoint, else 0.
   Op_Devmgr_Get_USB_Music : constant Unsigned_32 := 16#5D01#;

   --  usb-audio.svc -> xhci.drv (requires Music_Badge + System_Domain).
   --  Status reply:
   --    w0 = flags (bit 0: has_midi, bit 1: has_audio_in, bit 2: has_audio_out)
   --    w1 = midi_generation
   --    w2 = audio_generation
   --    w3 = (capture_channels) | (subslot_bytes << 8) | (protocol << 16)
   Op_USB_Music_Status              : constant Unsigned_32 := 16#5D02#;
   --  Attach 1-page CAP_MEMORY MIDI_Event_Ring + optional wake Notification.
   Op_USB_Music_Attach_MIDI_Ring    : constant Unsigned_32 := 16#5D03#;
   --  Attach 4-page CAP_MEMORY VST_Audio_Ring for Isoch IN capture + wake Notif.
   Op_USB_Music_Attach_Audio_In     : constant Unsigned_32 := 16#5D04#;
   --  Attach 4-page CAP_MEMORY VST_Audio_Ring for Isoch OUT playback.
   Op_USB_Music_Attach_Audio_Out    : constant Unsigned_32 := 16#5D05#;
   --  Configure capture channel routing & preamp gain:
   --    w0 = gain_pct (0 .. 400), w1 = channel_mode (0=mono_mix, 1=ch1, 2=ch2, 3=stereo)
   Op_USB_Music_Set_Capture_Params  : constant Unsigned_32 := 16#5D06#;
   --  Attach dedicated 4-page CAP_MEMORY VST_Audio_Ring for mixer.svc Isoch OUT
   --  playback (coexists cleanly with usb-audio.svc's CCL inlet ring).
   Op_USB_Music_Attach_Mixer_Out    : constant Unsigned_32 := 16#5D07#;

   Flag_Has_MIDI      : constant Unsigned_64 := 1;
   Flag_Has_Audio_In  : constant Unsigned_64 := 2;
   Flag_Has_Audio_Out : constant Unsigned_64 := 4;

   Channel_Mono_Mix : constant Unsigned_64 := 0;
   Channel_Mono_Ch1 : constant Unsigned_64 := 1;
   Channel_Mono_Ch2 : constant Unsigned_64 := 2;
   Channel_Stereo   : constant Unsigned_64 := 3;

   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Device    : constant Unsigned_64 := 2;
   Err_Bad_Ring     : constant Unsigned_64 := 3;
end USB_Music_Protocol;
