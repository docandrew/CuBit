package body USB_Configurations with SPARK_Mode => On is
   type Interface_Kind is
     (Other_Interface, Boot_Mouse, Boot_Keyboard, USB_Hub, Bulk_Storage,
      Smart_Card_CCID, Non_Boot_HID, MIDI_Streaming, Audio_Control,
      Audio_Streaming, Video_Control, Video_Streaming, Bluetooth_HCI);
   type Candidate is record
      Kind : Interface_Kind := Other_Interface;
      Number : Unsigned_8 := 0;
      Alt_Setting : Unsigned_8 := 0;
      Protocol : Unsigned_8 := 0;
      Format_Type : Unsigned_8 := 0;
      Channels : Unsigned_8 := 0;
      Subslot_Bytes : Unsigned_8 := 0;
      Bit_Resolution : Unsigned_8 := 0;
      Report_Desc_Bytes : Natural range 0 .. Maximum_Descriptor_Bytes := 0;
      Expected_Endpoints : Unsigned_8 := 0;
      Seen_Endpoints : Natural range 0 .. Maximum_Descriptor_Bytes := 0;
      Input_Interrupt : Boolean := False;
      Input, Output, Notify : Endpoint;
      Invalid : Boolean := False;
   end record;

   procedure Retain (Item : Candidate; Value : in out Configuration) is
   begin
      if Item.Invalid or else
         Item.Seen_Endpoints /= Natural (Item.Expected_Endpoints)
      then
         return;
      end if;
      case Item.Kind is
         when Boot_Mouse =>
            if not Value.Mouse.Present and then Item.Input.Address /= 0 then
               Value.Mouse := (True, Item.Number, Item.Input);
            end if;
         when Boot_Keyboard =>
            if not Value.Keyboard.Present and then Item.Input.Address /= 0 then
               Value.Keyboard := (True, Item.Number, Item.Input);
            end if;
         when USB_Hub =>
            if not Value.Hub.Present and then Item.Expected_Endpoints = 1
              and then Item.Input.Address /= 0
            then
               Value.Hub := (True, Item.Number, Item.Protocol, Item.Input);
            end if;
         when Bulk_Storage =>
            if not Value.Storage.Present and then
               Item.Expected_Endpoints = 2 and then
               Item.Input.Address /= 0 and then Item.Output.Address /= 0
            then
               Value.Storage := (True, Item.Number, Item.Input, Item.Output);
            end if;
         when Smart_Card_CCID =>
            if not Value.CCID.Present and then
               Item.Expected_Endpoints in 2 .. 3 and then
               Item.Input.Address /= 0 and then Item.Output.Address /= 0
            then
               Value.CCID := (True, Item.Number, Item.Input, Item.Output, Item.Notify);
            end if;
         when Non_Boot_HID =>
            if not Value.FIDO.Present and then
               Item.Expected_Endpoints = 2 and then
               Item.Input.Address /= 0 and then Item.Output.Address /= 0 and then
               Item.Input.Packet_Bytes = 64 and then Item.Output.Packet_Bytes = 64
            then
               Value.FIDO := (True, Item.Number, Item.Input, Item.Output);
            end if;
            if not Value.HID_Raw.Present and then
               Item.Expected_Endpoints in 1 .. 2 and then
               Item.Input.Address /= 0 and then Item.Input.Packet_Bytes in 1 .. 64
            then
               Value.HID_Raw := (True, Item.Number, Item.Report_Desc_Bytes, Item.Input);
            end if;
         when MIDI_Streaming =>
            if not Value.MIDI.Present and then
               (Item.Input.Address /= 0 or else Item.Output.Address /= 0)
            then
               Value.MIDI :=
                 (Present         => True,
                  Number          => Item.Number,
                  Input_Interrupt => Item.Input_Interrupt,
                  Input           => Item.Input,
                  Output          => Item.Output);
            end if;
         when Audio_Streaming =>
            if Item.Alt_Setting /= 0 and then
               Item.Format_Type = 1 and then
               Item.Channels in 1 .. 8 and then
               Item.Subslot_Bytes in 2 .. 4
            then
               if Item.Input.Address /= 0 and then not Value.Audio.Capture.Present then
                  Value.Audio.Capture :=
                    (Present        => True,
                     Number         => Item.Number,
                     Alt_Setting    => Item.Alt_Setting,
                     Protocol       => Item.Protocol,
                     Channels       => Item.Channels,
                     Subslot_Bytes  => Item.Subslot_Bytes,
                     Bit_Resolution => Item.Bit_Resolution,
                     Data           => Item.Input,
                     Feedback       => (others => <>));
                  Value.Audio.Present := True;
               elsif Item.Output.Address /= 0 and then not Value.Audio.Playback.Present then
                  Value.Audio.Playback :=
                    (Present        => True,
                     Number         => Item.Number,
                     Alt_Setting    => Item.Alt_Setting,
                     Protocol       => Item.Protocol,
                     Channels       => Item.Channels,
                     Subslot_Bytes  => Item.Subslot_Bytes,
                     Bit_Resolution => Item.Bit_Resolution,
                     Data           => Item.Output,
                     Feedback       => Item.Notify);
                  Value.Audio.Present := True;
               end if;
            end if;
         when Video_Streaming =>
            if Item.Alt_Setting /= 0 and then Item.Input.Address /= 0 then
               if not Value.Video.Present then
                  Value.Video.Present := True;
                  Value.Video.Stream_Number := Item.Number;
                  Value.Video.Default_Alt := Item.Alt_Setting;
                  Value.Video.Isoch_In := Item.Input;
               end if;
            end if;
         when Bluetooth_HCI =>
            if not Value.Bluetooth.Present and then
               Item.Expected_Endpoints = 3 and then
               Item.Notify.Address /= 0 and then
               Item.Input.Address /= 0 and then
               Item.Output.Address /= 0
            then
               Value.Bluetooth :=
                 (Present  => True,
                  Number   => Item.Number,
                  Event_In => Item.Notify,
                  ACL_In   => Item.Input,
                  ACL_Out  => Item.Output);
            end if;
         when Audio_Control | Video_Control | Other_Interface => null;
      end case;
   end Retain;

   procedure Decode
     (Data       : Bytes;
      Value      : out Configuration;
      Result     : out Decode_Result;
      Vendor_ID  : Unsigned_16 := 0;
      Product_ID : Unsigned_16 := 0)
   is
      Item : Candidate;
      Parsed : Configuration;
      Seen_Interfaces : array (Unsigned_8) of Boolean := [others => False];
      Seen_Endpoints : array (Unsigned_8) of Boolean := [others => False];
      Interface_Count : Natural range 0 .. 255 := 0;
      Default_Alternate : Boolean := False;
   begin
      Value := (others => <>);
      Result := Malformed;
      if Data'Length not in 9 .. Maximum_Descriptor_Bytes then
         return;
      end if;
      declare
         Frame : constant Bytes (1 .. Data'Length) := Data;
         Position : Positive range 1 .. Maximum_Descriptor_Bytes + 1 := 10;
      begin
         if Frame (1) /= 9 or else Frame (2) /= 2 or else
            Natural (Frame (3)) + 256 * Natural (Frame (4)) /= Frame'Length
            or else Frame (5) = 0 or else Frame (6) = 0
         then
            return;
         end if;
         Parsed.Value := Frame (6);
         while Position <= Frame'Last loop
            pragma Loop_Invariant (Position <= Frame'Last + 1);
            pragma Loop_Invariant (Item.Seen_Endpoints < Position);
            pragma Loop_Invariant (Interface_Count <= Natural (Frame (5)));
            if Frame'Last - Position < 1 then
               return;
            end if;
            declare
               Length : constant Natural := Natural (Frame (Position));
            begin
               if Length < 2 or else Length > Frame'Last - Position + 1 then
                  return;
               end if;
            case Frame (Position + 1) is
               when 4 =>
                  if Length < 9 then
                     return;
                  end if;
                  Retain (Item, Parsed);
                  Item := (others => <>);
                  Item.Number := Frame (Position + 2);
                  Item.Alt_Setting := Frame (Position + 3);
                  Item.Expected_Endpoints := Frame (Position + 4);
                  Default_Alternate := Item.Alt_Setting = 0;
                  if Default_Alternate then
                     if Seen_Interfaces (Item.Number) or else
                        Interface_Count = Natural (Frame (5))
                     then
                        return;
                     end if;
                     Seen_Interfaces (Item.Number) := True;
                     Interface_Count := Interface_Count + 1;
                     if Frame (Position + 5) = 3 and then
                        Frame (Position + 6) = 1 and then
                        Frame (Position + 7) = 2
                     then
                        Item.Kind := Boot_Mouse;
                     elsif Frame (Position + 5) = 3 and then
                        Frame (Position + 6) = 1 and then
                        Frame (Position + 7) = 1
                     then
                        Item.Kind := Boot_Keyboard;
                     elsif Frame (Position + 5) = 9 and then
                        Frame (Position + 6) = 0 and then
                        Frame (Position + 7) <= 3
                     then
                        Item.Kind := USB_Hub;
                        Item.Protocol := Frame (Position + 7);
                     elsif Frame (Position + 5) = 8 and then
                        Frame (Position + 6) = 6 and then
                        Frame (Position + 7) = 16#50#
                     then
                        Item.Kind := Bulk_Storage;
                     elsif Frame (Position + 5) = 16#0B# and then
                        Frame (Position + 6) = 0 and then
                        Frame (Position + 7) = 0
                     then
                        Item.Kind := Smart_Card_CCID;
                     elsif Frame (Position + 5) = 3 and then
                        Frame (Position + 6) = 0 and then
                        Frame (Position + 7) = 0
                     then
                        Item.Kind := Non_Boot_HID;
                     elsif Frame (Position + 5) = 1 and then
                        Frame (Position + 6) = 3
                     then
                        Item.Kind := MIDI_Streaming;
                     elsif Vendor_ID = 16#0582# and then
                        Frame (Position + 5) = 16#FF# and then
                        ((Product_ID = 16#00A6# and then Item.Number = 0)
                         or else Frame (Position + 6) = 3)
                     then
                        --  Roland/Edirol vendor-specific USB-MIDI 1.0 quirk:
                        --  Juno-G (0582:00A6) uses class 0xFF on interface 0
                        --  with standard 4-byte USB-MIDI packets (Linux ALSA
                        --  QUIRK_MIDI_FIXED_ENDPOINT); other Roland synths
                        --  use class 0xFF, subclass 0x03.
                        Item.Kind := MIDI_Streaming;
                     elsif Frame (Position + 5) = 1 and then
                        Frame (Position + 6) = 1
                     then
                        Item.Kind := Audio_Control;
                        Item.Protocol := Frame (Position + 7);
                        if Parsed.Audio.Control_Number = 0 and then Parsed.Audio.Protocol = 0 then
                           Parsed.Audio.Control_Number := Item.Number;
                           Parsed.Audio.Protocol := Frame (Position + 7);
                        end if;
                     elsif Frame (Position + 5) = 16#0E# and then
                        Frame (Position + 6) = 1
                     then
                        Item.Kind := Video_Control;
                        if not Parsed.Video.Present and then Parsed.Video.Control_Number = 0 then
                           Parsed.Video.Control_Number := Item.Number;
                        end if;
                     elsif Frame (Position + 5) = 16#0E# and then
                        Frame (Position + 6) = 2
                     then
                        Item.Kind := Video_Streaming;
                        if not Parsed.Video.Present and then Parsed.Video.Stream_Number = 0 then
                           Parsed.Video.Stream_Number := Item.Number;
                        end if;
                     elsif (Frame (Position + 5) = 16#E0# or else Frame (Position + 5) = 16#FF#)
                        and then Frame (Position + 6) = 16#01#
                        and then Frame (Position + 7) = 16#01#
                     then
                        --  Bluetooth Core Vol 4 Part B USB HCI primary interface
                        --  (Class 0xE0/0x01/0x01, or OEM vendor 0xFF/0x01/0x01).
                        Item.Kind := Bluetooth_HCI;
                     end if;
                  elsif Frame (Position + 5) = 1 and then
                        Frame (Position + 6) = 2
                  then
                     --  USB Audio Class 1.0/2.0 AudioStreaming non-zero alt setting
                     --  carrying active Isochronous IN/OUT PCM endpoints.
                     Item.Kind := Audio_Streaming;
                     Item.Protocol := Frame (Position + 7);
                  elsif Frame (Position + 5) = 16#0E# and then
                        Frame (Position + 6) = 2
                  then
                     --  USB Video Class 1.1/1.5 VideoStreaming non-zero alt setting
                     --  carrying Isochronous IN video payload endpoint.
                     Item.Kind := Video_Streaming;
                  end if;
               when 16#21# =>
                  --  USB HID Class Descriptor (HID 1.11 Section 6.2.1):
                  --  bLength(0), bDescriptorType=0x21(1), bcdHID(2..3),
                  --  bCountryCode(4), bNumDescriptors(5),
                  --  bDescriptorType(6)=0x22 (Report), wDescriptorLength(7..8).
                  if Item.Kind = Non_Boot_HID and then Length >= 9
                    and then Frame (Position + 6) = 16#22#
                    and then Item.Report_Desc_Bytes = 0
                  then
                     declare
                        Raw_Len : constant Natural :=
                          Natural (Frame (Position + 7)) + 256 * Natural (Frame (Position + 8));
                     begin
                        Item.Report_Desc_Bytes := Natural'Min (Raw_Len, Maximum_Descriptor_Bytes);
                     end;
                  end if;
               when 16#24# =>
                  --  Class-specific CS_INTERFACE descriptors for UAC1/UAC2.
                  if Item.Kind = Audio_Control then
                     --  UAC2 Clock Source descriptor (bDescriptorSubtype = 0x0A,
                     --  bClockID at offset 3).
                     if Item.Protocol = 16#20# and then Length >= 8
                       and then Frame (Position + 2) = 16#0A#
                       and then Frame (Position + 3) /= 0
                       and then Parsed.Audio.Clock_ID = 0
                     then
                        Parsed.Audio.Clock_ID := Frame (Position + 3);
                     end if;
                  elsif Item.Kind = Audio_Streaming then
                     if Item.Protocol = 16#20# then
                        if Length >= 16 and then Frame (Position + 2) = 16#01# then
                           --  UAC2 AS_GENERAL: bFormatType at +5, bNrChannels at +10.
                           Item.Format_Type := Frame (Position + 5);
                           Item.Channels := Frame (Position + 10);
                        elsif Length >= 6 and then Frame (Position + 2) = 16#02# then
                           --  UAC2 FORMAT_TYPE: bFormatType at +3, bSubslotSize at +4,
                           --  bBitResolution at +5.
                           Item.Format_Type := Frame (Position + 3);
                           Item.Subslot_Bytes := Frame (Position + 4);
                           Item.Bit_Resolution := Frame (Position + 5);
                        end if;
                     else
                        if Length >= 8 and then Frame (Position + 2) = 16#02# then
                           --  UAC1 FORMAT_TYPE: bFormatType at +3, bNrChannels at +4,
                           --  bSubframeSize at +5, bBitResolution at +6.
                           Item.Format_Type := Frame (Position + 3);
                           Item.Channels := Frame (Position + 4);
                           Item.Subslot_Bytes := Frame (Position + 5);
                           Item.Bit_Resolution := Frame (Position + 6);
                        end if;
                     end if;
                  end if;
               when 5 =>
                  if Length < 7 then
                     return;
                  end if;
                  Item.Seen_Endpoints := Item.Seen_Endpoints + 1;
                  declare
                     Address : constant Unsigned_8 := Frame (Position + 2);
                     Attributes : constant Unsigned_8 := Frame (Position + 3);
                     Raw_Packet : constant Natural := Natural (Frame (Position + 4)) +
                       256 * Natural (Frame (Position + 5));
                     Packet : constant Natural := Raw_Packet mod 2048;
                     Burst  : constant Natural := (Raw_Packet / 2048) mod 4;
                     EP : Endpoint;
                  begin
                     if Default_Alternate then
                        if Seen_Endpoints (Address) then
                           return;
                        end if;
                        Seen_Endpoints (Address) := True;
                     end if;
                     if (Address and 16#70#) /= 0 or else
                        (Address and 15) = 0 or else Packet not in 1 .. 1024 or else
                        Burst > 2 or else
                        (Item.Kind not in Audio_Streaming | Video_Streaming and then Burst /= 0)
                     then
                        Item.Invalid := True;
                     else
                        EP := (Address, Packet, Frame (Position + 6), Burst);
                        case Item.Kind is
                           when Boot_Mouse =>
                              if (Attributes and 3) = 3 and then
                                 (Address and 128) /= 0 and then Packet in 3 .. 64
                              then
                                 if Item.Input.Address /= 0 or else EP.Interval = 0 then
                                    Item.Invalid := True;
                                 else
                                    Item.Input := EP;
                                 end if;
                              end if;
                           when Boot_Keyboard | USB_Hub =>
                              --  USB 3.2 Table 10-7 SuperSpeed hub interrupt endpoints use
                              --  bmAttributes = 0x13 (Interrupt + Notification usage type).
                              if (Attributes and 3) = 3 and then
                                 (Address and 128) /= 0 and then
                                 Packet <= 64 and then
                                 (Item.Kind = USB_Hub or else Packet >= 8)
                              then
                                 if Item.Input.Address /= 0 or else EP.Interval = 0 then
                                    Item.Invalid := True;
                                 else
                                    Item.Input := EP;
                                 end if;
                              end if;
                           when Bulk_Storage =>
                              if Attributes /= 2 then
                                 Item.Invalid := True;
                              elsif (Address and 128) /= 0 then
                                 if Item.Input.Address /= 0 then
                                    Item.Invalid := True;
                                 else
                                    Item.Input := EP;
                                 end if;
                              else
                                 if Item.Output.Address /= 0 then
                                    Item.Invalid := True;
                                 else
                                    Item.Output := EP;
                                 end if;
                              end if;
                           when Smart_Card_CCID =>
                              if (Attributes and 3) = 2 then
                                 if (Address and 128) /= 0 then
                                    if Item.Input.Address /= 0 then
                                       Item.Invalid := True;
                                    else
                                       Item.Input := EP;
                                    end if;
                                 else
                                    if Item.Output.Address /= 0 then
                                       Item.Invalid := True;
                                    else
                                       Item.Output := EP;
                                    end if;
                                 end if;
                              elsif (Attributes and 3) = 3 and then (Address and 128) /= 0 then
                                 if Item.Notify.Address /= 0 then
                                    Item.Invalid := True;
                                 else
                                    Item.Notify := EP;
                                 end if;
                              else
                                 Item.Invalid := True;
                              end if;
                           when Non_Boot_HID =>
                              if (Attributes and 3) = 3 and then Packet in 1 .. 64 and then EP.Interval /= 0 then
                                 if (Address and 128) /= 0 then
                                    if Item.Input.Address /= 0 then
                                       Item.Invalid := True;
                                    else
                                       Item.Input := EP;
                                    end if;
                                 else
                                    if Item.Output.Address /= 0 then
                                       Item.Invalid := True;
                                    else
                                       Item.Output := EP;
                                    end if;
                                 end if;
                              else
                                 Item.Invalid := True;
                              end if;
                           when MIDI_Streaming =>
                              if (Attributes and 3) = 2 or else (Attributes and 3) = 3 then
                                 if (Address and 128) /= 0 then
                                    if Item.Input.Address = 0 then
                                       Item.Input := EP;
                                       Item.Input_Interrupt := (Attributes and 3) = 3;
                                    end if;
                                 else
                                    if Item.Output.Address = 0 then
                                       Item.Output := EP;
                                    end if;
                                 end if;
                              end if;
                           when Audio_Streaming =>
                              if (Attributes and 3) = 1 and then EP.Interval /= 0 then
                                 if (Attributes and 16#30#) = 16#10# and then (Address and 128) /= 0 then
                                    --  Explicit Isoch IN async feedback endpoint.
                                    if Item.Notify.Address = 0 then
                                       Item.Notify := EP;
                                    end if;
                                 elsif (Address and 128) /= 0 then
                                    if Item.Input.Address = 0 then
                                       Item.Input := EP;
                                    end if;
                                 else
                                    if Item.Output.Address = 0 then
                                       Item.Output := EP;
                                    end if;
                                 end if;
                              end if;
                           when Video_Streaming =>
                              if (Attributes and 3) = 1 and then (Address and 128) /= 0
                                and then EP.Interval /= 0
                              then
                                 if Item.Input.Address = 0 then
                                    Item.Input := EP;
                                 end if;
                              end if;
                           when Bluetooth_HCI =>
                              if (Attributes and 3) = 3
                                and then (Address and 128) /= 0
                                and then Packet <= 64
                                and then EP.Interval /= 0
                              then
                                 --  Interrupt IN: HCI Events.
                                 if Item.Notify.Address /= 0 then
                                    Item.Invalid := True;
                                 else
                                    Item.Notify := EP;
                                 end if;
                              elsif (Attributes and 3) = 2 then
                                 --  Bulk IN / Bulk OUT: ACL Data.
                                 if (Address and 128) /= 0 then
                                    if Item.Input.Address /= 0 then
                                       Item.Invalid := True;
                                    else
                                       Item.Input := EP;
                                    end if;
                                 else
                                    if Item.Output.Address /= 0 then
                                       Item.Invalid := True;
                                    else
                                       Item.Output := EP;
                                    end if;
                                 end if;
                              else
                                 Item.Invalid := True;
                              end if;
                           when Audio_Control | Video_Control | Other_Interface => null;
                        end case;
                     end if;
                  end;
               when 2 => return; -- A second configuration is not a child.
               when others => null; -- Class/companion descriptors are skipped.
            end case;
               Position := Position + Length;
            end;
         end loop;
         if Interface_Count /= Natural (Frame (5)) then
            return;
         end if;
         Retain (Item, Parsed);
      end;
      Value := Parsed;
      Result := Decoded;
   end Decode;

   function Is_FIDO_Report_Descriptor (Data : Bytes) return Boolean is
   begin
      if Data'Length < 3 then
         return False;
      end if;
      declare
         Limit : constant Positive :=
           (if Data'Length > 32 then Data'First + 31 else Data'Last);
      begin
         for I in Data'First .. Limit - 2 loop
            if Data (I) = 16#06#
              and then Data (I + 1) = 16#D0#
              and then Data (I + 2) = 16#F1#
            then
               return True;
            end if;
         end loop;
      end;
      return False;
   end Is_FIDO_Report_Descriptor;

   function Is_HID_Power_Report_Descriptor (Data : Bytes) return Boolean is
   begin
      if Data'Length < 2 then
         return False;
      end if;
      declare
         Limit : constant Positive :=
           (if Data'Length > 32 then Data'First + 31 else Data'Last);
      begin
         for I in Data'First .. Limit - 1 loop
            --  Short 1-byte Global Usage Page item: 0x05 0x84 (Power Device)
            --  or 0x05 0x85 (Battery System).
            if Data (I) = 16#05#
              and then (Data (I + 1) = 16#84# or else Data (I + 1) = 16#85#)
            then
               return True;
            end if;
            --  2-byte Global Usage Page item: 0x06 0x84/0x85 0x00.
            if Limit >= 2
              and then I <= Limit - 2
              and then Data (I) = 16#06#
              and then (Data (I + 1) = 16#84# or else Data (I + 1) = 16#85#)
              and then Data (I + 2) = 16#00#
            then
               return True;
            end if;
         end loop;
      end;
      return False;
   end Is_HID_Power_Report_Descriptor;
end USB_Configurations;
