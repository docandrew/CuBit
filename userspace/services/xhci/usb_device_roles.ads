------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Which of a configuration's interfaces xhci.drv drives.
--
--  @description
--  A hub is driven as a hub; a mass-storage interface as storage (the
--  boot medium or a disk, decided by probing its medium). Otherwise every boot-protocol HID interface whose role is still
--  free: a composite device (a wireless receiver with a boot keyboard and a
--  boot mouse interface, common for USB mice) gets BOTH interrupt
--  endpoints, not the keyboard alone. Before 2026-10-24 the driver took the
--  keyboard interface of such a receiver and ignored its mouse.
------------------------------------------------------------------------------
with USB_Configurations; use USB_Configurations;

package USB_Device_Roles with SPARK_Mode => On is

   type Role is
     (Unsupported, Hub_Role, Storage_Role, CCID_Role, Video_Role, Audio_MIDI_Role,
      Bluetooth_Role, HID_Role, HID_Power_Role);

   function Role_Name (R : Role) return String is
     (case R is
         when Unsupported     => "unsupported",
         when Hub_Role        => "hub",
         when Storage_Role    => "storage",
         when CCID_Role       => "ccid",
         when Video_Role      => "video",
         when Audio_MIDI_Role => "audio-midi",
         when Bluetooth_Role  => "bluetooth",
         when HID_Role        => "hid",
         when HID_Power_Role  => "hid-power");

   type Selection is record
      Kind      : Role := Unsupported;
      Mouse     : Boolean := False;
      Keyboard  : Boolean := False;
      CCID      : Boolean := False;
      FIDO      : Boolean := False;
      Video     : Boolean := False;
      Audio     : Boolean := False;
      MIDI      : Boolean := False;
      Bluetooth : Boolean := False;
      HID_Power : Boolean := False;
   end record;

   function Select_Roles
     (C : Configuration; Mouse_Free, Keyboard_Free, Storage_Free : Boolean;
      CCID_Free : Boolean := False; FIDO_Free : Boolean := False;
      Audio_Free : Boolean := False; MIDI_Free : Boolean := False;
      HID_Power_Free : Boolean := False; Video_Free : Boolean := False;
      Bluetooth_Free : Boolean := False)
      return Selection
   is
     (if C.Hub.Present then (Kind => Hub_Role, others => False)
      elsif C.Storage.Present and then Storage_Free then (Kind => Storage_Role, others => False)
      elsif (C.CCID.Present and then CCID_Free) or else (C.FIDO.Present and then FIDO_Free)
      then (Kind => CCID_Role,
            Mouse => False,
            Keyboard => False,
            CCID => C.CCID.Present and then CCID_Free,
            FIDO => C.FIDO.Present and then FIDO_Free,
            Video => False,
            Audio => False,
            MIDI => False,
            Bluetooth => False,
            HID_Power => False)
      elsif C.Video.Present and then Video_Free
      then (Kind => Video_Role,
            Mouse => False,
            Keyboard => False,
            CCID => False,
            FIDO => False,
            Video => True,
            Audio => False,
            MIDI => False,
            Bluetooth => False,
            HID_Power => False)
      elsif (C.Audio.Present and then Audio_Free) or else (C.MIDI.Present and then MIDI_Free)
      then (Kind => Audio_MIDI_Role,
            Mouse => False,
            Keyboard => False,
            CCID => False,
            FIDO => False,
            Video => False,
            Audio => C.Audio.Present and then Audio_Free,
            MIDI => C.MIDI.Present and then MIDI_Free,
            Bluetooth => False,
            HID_Power => False)
      elsif C.Bluetooth.Present and then Bluetooth_Free
      then (Kind => Bluetooth_Role,
            Mouse => False,
            Keyboard => False,
            CCID => False,
            FIDO => False,
            Video => False,
            Audio => False,
            MIDI => False,
            Bluetooth => True,
            HID_Power => False)
      elsif (C.Mouse.Present and then Mouse_Free) or else (C.Keyboard.Present and then Keyboard_Free)
      then (Kind => HID_Role,
            Mouse => C.Mouse.Present and then Mouse_Free,
            Keyboard => C.Keyboard.Present and then Keyboard_Free,
            CCID => False,
            FIDO => False,
            Video => False,
            Audio => False,
            MIDI => False,
            Bluetooth => False,
            HID_Power => False)
      elsif C.HID_Raw.Present and then HID_Power_Free
      then (Kind => HID_Power_Role,
            Mouse => False,
            Keyboard => False,
            CCID => False,
            FIDO => False,
            Video => False,
            Audio => False,
            MIDI => False,
            Bluetooth => False,
            HID_Power => True)
      else (Kind => Unsupported, others => False))
   with Post =>
     (if Select_Roles'Result.Kind = HID_Role then
        Select_Roles'Result.Mouse = (C.Mouse.Present and then Mouse_Free)
        and then Select_Roles'Result.Keyboard = (C.Keyboard.Present and then Keyboard_Free)
        and then (Select_Roles'Result.Mouse or else Select_Roles'Result.Keyboard))
     and then (if Select_Roles'Result.Kind = CCID_Role then
                 Select_Roles'Result.CCID = (C.CCID.Present and then CCID_Free)
                 and then Select_Roles'Result.FIDO = (C.FIDO.Present and then FIDO_Free)
                 and then (Select_Roles'Result.CCID or else Select_Roles'Result.FIDO))
     and then (if Select_Roles'Result.Kind = Video_Role then
                 Select_Roles'Result.Video
                 and then C.Video.Present and then Video_Free)
     and then (if Select_Roles'Result.Kind = Audio_MIDI_Role then
                 Select_Roles'Result.Audio = (C.Audio.Present and then Audio_Free)
                 and then Select_Roles'Result.MIDI = (C.MIDI.Present and then MIDI_Free)
                 and then (Select_Roles'Result.Audio or else Select_Roles'Result.MIDI))
     and then (if Select_Roles'Result.Kind = Bluetooth_Role then
                 Select_Roles'Result.Bluetooth
                 and then C.Bluetooth.Present and then Bluetooth_Free)
     and then (if Select_Roles'Result.Kind = HID_Power_Role then
                 Select_Roles'Result.HID_Power
                 and then C.HID_Raw.Present and then HID_Power_Free)
     and then (if not C.Hub.Present and then not (C.Storage.Present and then Storage_Free)
                 and then not ((C.CCID.Present and then CCID_Free)
                               or else (C.FIDO.Present and then FIDO_Free))
                 and then not (C.Video.Present and then Video_Free)
                 and then not ((C.Audio.Present and then Audio_Free)
                               or else (C.MIDI.Present and then MIDI_Free))
                 and then not (C.Bluetooth.Present and then Bluetooth_Free)
                 and then C.Mouse.Present and then Mouse_Free
               then Select_Roles'Result.Kind = HID_Role and then Select_Roles'Result.Mouse);

end USB_Device_Roles;
