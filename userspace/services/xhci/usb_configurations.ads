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
   type Configuration is record
      Value : Unsigned_8 := 0;
      Mouse, Keyboard : Interrupt_Interface;
      Hub : Hub_Interface;
      Storage : Storage_Interface;
      CCID : CCID_Interface;
      FIDO : FIDO_Interface;
   end record;
   type Decode_Result is (Decoded, Malformed);
   procedure Decode
     (Data : Bytes; Value : out Configuration; Result : out Decode_Result);
   --  True when a HID Report Descriptor declares Usage Page 0xF1D0 (FIDO
   --  Alliance CTAPHID: global item 0x06 0xD0 0xF1).
   function Is_FIDO_Report_Descriptor (Data : Bytes) return Boolean;
end USB_Configurations;
