with Interfaces; use Interfaces;

--  Bounded standard-descriptor decoding shared by HID and optical discovery.
--  A configuration advertises interfaces; it does not grant clients authority.
package USB_Configurations with SPARK_Mode => On is
   Maximum_Descriptor_Bytes : constant := 4096;
   type Bytes is array (Positive range <>) of Unsigned_8;
   type Endpoint is record
      Address : Unsigned_8 := 0;
      Packet_Bytes : Natural range 0 .. 1024 := 0;
      Interval : Unsigned_8 := 0;
      --  High-Speed Isochronous/Interrupt additional transactions per
      --  microframe (USB 2.0 wMaxPacketSize bits 12:11, 0..2).
      Max_Burst : Natural range 0 .. 2 := 0;
   end record;
   type Interrupt_Interface is record
      Present : Boolean := False;
      Number : Unsigned_8 := 0;
      Input : Endpoint;
   end record;
   type Hub_Interface is record
      Present : Boolean := False;
      Number : Unsigned_8 := 0;
      Protocol : Unsigned_8 := 0;
      Input : Endpoint;
   end record;
   type Storage_Interface is record
      Present : Boolean := False;
      Number : Unsigned_8 := 0;
      Input, Output : Endpoint;
   end record;
   --  USB CCID rev 1.1 smart-card interface (bInterfaceClass = 0x0B,
   --  subclass 0, protocol 0): Bulk IN + Bulk OUT + optional Interrupt IN.
   type CCID_Interface is record
      Present : Boolean := False;
      Number : Unsigned_8 := 0;
      Input, Output : Endpoint;
      Notify : Endpoint;
   end record;
   --  FIDO Alliance CTAPHID interface (bInterfaceClass = 0x03, subclass 0,
   --  protocol 0): 64-byte Interrupt IN + 64-byte Interrupt OUT.
   --  Confirmed at runtime by HID Report Descriptor Usage Page 0xF1D0.
   type FIDO_Interface is record
      Present : Boolean := False;
      Number : Unsigned_8 := 0;
      Input, Output : Endpoint;
   end record;
   --  Non-boot HID interface (bInterfaceClass = 0x03, subclass 0, protocol 0)
   --  carrying an Interrupt IN endpoint (1..64 bytes) and optional HID
   --  descriptor wDescriptorLength. Classified at runtime as HID Power Device
   --  only when its HID Report Descriptor declares Usage Page 0x84 or 0x85.
   type HID_Raw_Interface is record
      Present           : Boolean := False;
      Number            : Unsigned_8 := 0;
      Report_Desc_Bytes : Natural range 0 .. Maximum_Descriptor_Bytes := 0;
      Input             : Endpoint;
   end record;
   --  USB Audio Class MIDIStreaming interface (bInterfaceClass = 0x01,
   --  subclass = 0x03), or a known vendor-specific USB-MIDI 1.0 quirk
   --  (e.g. Roland Juno-G 0582:00A6): Bulk/Interrupt IN and/or OUT.
   type MIDI_Interface is record
      Present         : Boolean := False;
      Number          : Unsigned_8 := 0;
      Input_Interrupt : Boolean := False;
      Input, Output   : Endpoint;
   end record;
   --  USB Audio Class 1.0 / 2.0 Isochronous streaming alternate setting
   --  (bInterfaceClass = 0x01, subclass = 0x02, bAlternateSetting >= 1).
   type Audio_Stream_Interface is record
      Present        : Boolean := False;
      Number         : Unsigned_8 := 0;
      Alt_Setting    : Unsigned_8 := 0;
      Protocol       : Unsigned_8 := 0;  --  0x20 = UAC2, 0x00 = UAC1
      Channels       : Unsigned_8 := 0;
      Subslot_Bytes  : Unsigned_8 := 0;  --  2 (S16), 3 (S24_3LE), 4 (S32LE)
      Bit_Resolution : Unsigned_8 := 0;  --  16 or 24
      Data           : Endpoint;
      Feedback       : Endpoint;         --  Optional Isoch IN async feedback
   end record;
   type Audio_Interface is record
      Present        : Boolean := False;
      Control_Number : Unsigned_8 := 0;
      Protocol       : Unsigned_8 := 0;  --  0x20 = UAC2, 0x00 = UAC1
      Clock_ID       : Unsigned_8 := 0;  --  UAC2 Clock Source entity ID
      Capture        : Audio_Stream_Interface;
      Playback       : Audio_Stream_Interface;
   end record;
   --  USB Video Class 1.1 / 1.5 (bInterfaceClass = 0x0E, subclass 0x01 VC +
   --  subclass 0x02 VS). xhci.drv leaves the VS interface at Alt 0 (idle, LED
   --  OFF) until camera.svc explicitly selects an active Isoch IN alt setting.
   type Video_Interface is record
      Present        : Boolean := False;
      Control_Number : Unsigned_8 := 0;
      Stream_Number  : Unsigned_8 := 0;
      Default_Alt    : Unsigned_8 := 0;
      Isoch_In       : Endpoint;
   end record;
   --  USB Bluetooth HCI primary interface (bInterfaceClass = 0xE0 Wireless
   --  Controller, bInterfaceSubClass = 0x01 RF Controller,
   --  bInterfaceProtocol = 0x01 Bluetooth Programming Interface; or OEM
   --  vendor-specific 0xFF/0x01/0x01): Interrupt IN (HCI Event), Bulk IN
   --  (ACL RX), Bulk OUT (ACL TX); EP0 carries HCI Commands.
   type Bluetooth_Interface is record
      Present  : Boolean := False;
      Number   : Unsigned_8 := 0;
      Event_In : Endpoint;
      ACL_In   : Endpoint;
      ACL_Out  : Endpoint;
   end record;
   type Configuration is record
      Value : Unsigned_8 := 0;
      Mouse, Keyboard : Interrupt_Interface;
      Hub : Hub_Interface;
      Storage : Storage_Interface;
      CCID : CCID_Interface;
      FIDO : FIDO_Interface;
      HID_Raw : HID_Raw_Interface;
      MIDI : MIDI_Interface;
      Audio : Audio_Interface;
      Video     : Video_Interface;
      Bluetooth : Bluetooth_Interface;
   end record;
   type Decode_Result is (Decoded, Malformed);
   procedure Decode
     (Data       : Bytes;
      Value      : out Configuration;
      Result     : out Decode_Result;
      Vendor_ID  : Unsigned_16 := 0;
      Product_ID : Unsigned_16 := 0);
   --  True when a HID Report Descriptor declares Usage Page 0xF1D0 (FIDO
   --  Alliance CTAPHID: global item 0x06 0xD0 0xF1).
   function Is_FIDO_Report_Descriptor (Data : Bytes) return Boolean;
   --  True when a HID Report Descriptor declares Usage Page 0x84 (Power Device)
   --  or 0x85 (Battery System): global item 0x05 0x84/0x85 or 0x06 0x84/0x85 0x00.
   function Is_HID_Power_Report_Descriptor (Data : Bytes) return Boolean;
end USB_Configurations;
