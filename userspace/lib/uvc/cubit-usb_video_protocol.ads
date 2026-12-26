------------------------------------------------------------------------------
--  CuBit System-Only USB Video Class (UVC 1.1/1.5) IPC Protocol
--  (devmgr.svc <-> camera.svc <-> xhci.drv)
--
--  Mirrors USB_Music_Protocol and USB_HID_Raw_Protocol:
--    - devmgr hands System-domain camera.svc a Video_Badge endpoint to each
--      xhci.drv instance.
--    - xhci.drv keeps UVC devices at Alternate Setting 0 (hardware LED OFF)
--      until camera.svc explicitly calls Op_USB_Video_Start_Stream, and
--      immediately restores Alternate Setting 0 on Op_USB_Video_Stop_Stream.
--    - Control transfers are strictly restricted to UVC Class-Interface
--      requests (bmRequestType 0x21 / 0xA1) targeting the enumerated VC/VS
--      interfaces of the active UVC slot.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;

package CuBit.USB_Video_Protocol with
   SPARK_Mode => On,
   Pure
is
   package F  renames CuBit.Foundation;
   package AP renames CuBit.Foundation.Authority_Policy;

   Video_Badge : constant Unsigned_64 := 16#5553_4256_4944_454F#;  --  "USBVIDEO"

   --  Unforgeable devmgr caller badge from the single Foundation policy table.
   Devmgr_Video_Caller_Tag : constant Unsigned_64 := Unsigned_64 (AP.Badge_Devmgr_USB_Video);

   --  devmgr -> camera.svc discovery (System_Domain only).
   --  Request: w0 = xhci controller index (0, 1, ...)
   --  Reply:   w0 = total xhci count, w1 = 1 if carried badged endpoint, else 0.
   --  Disjoint from CCID (0x5Cxx), Music (0x5Dxx), BT (0x5Exx), HID-Power (0x5Fxx).
   Op_Devmgr_Get_USB_Video       : constant Unsigned_32 := 16#6001#;

   --  camera.svc -> xhci.drv (requires Video_Badge + System_Domain).
   --
   --  Status reply:
   --    w0 = Flags (Flag_Present | Flag_Streaming | Flag_Ring_Attached)
   --    w1 = Generation (increments on attach/detach)
   --    w2 = VID (0..15) | PID (16..31) | VC_If (32..39) | VS_If (40..47) | Active_Alt (48..55)
   --    w3 = Cached raw configuration descriptor byte length (0..4096)
   Op_USB_Video_Status           : constant Unsigned_32 := 16#6002#;

   --  Copy cached USB configuration descriptor (up to 4096 bytes) into a
   --  caller-offered writable 1-page memory loan.
   --  Request: w0 = max bytes (1..4096), carried memory loan
   --  Reply:   w0 = actual bytes copied, w1 = generation
   Op_USB_Video_Get_Config_Desc  : constant Unsigned_32 := 16#6003#;

   --  Attach shared CAP_MEMORY UVC_Packet_Ring + optional wake Notification.
   --  Carried handles: [1] writable memory object (>= UVC_Packet_Ring.Ring_Pages),
   --                   [2] optional Notification waker
   Op_USB_Video_Attach_Ring      : constant Unsigned_32 := 16#6004#;

   --  Execute a bounded UVC Class-Interface control transfer (Probe/Commit
   --  SET_CUR/GET_CUR/GET_MIN/GET_MAX/GET_DEF) on VC or VS interface only.
   --  Request:
   --    w0 = bmRequestType (0..7, must be 0x21 or 0xA1) | bRequest (8..15)
   --         | wValue (16..31) | wIndex (32..47)
   --    w1 = data length (1..Max_Control_Data_Bytes)
   --    carried writable 1-page memory loan (input bytes for OUT, output for IN)
   --  Reply:
   --    w0 = actual bytes transferred, w1 = generation
   Op_USB_Video_Ctrl_Transfer    : constant Unsigned_32 := 16#6005#;

   --  Configure Isoch IN endpoint on active UVC slot, send SET_INTERFACE(vs_if, alt),
   --  and start arming Isoch IN TRBs (hardware camera LED turns ON).
   --  Request:
   --    w0 = Alt_Setting (1..255)
   --    w1 = Endpoint_Address (must be IN, 0x81..0x8F)
   --    w2 = Packet_Bytes (0..15, 1..1024) | Max_Burst (16..23, 0..2) | Interval (24..31, 1..16)
   --  Reply:
   --    w0 = generation
   Op_USB_Video_Start_Stream     : constant Unsigned_32 := 16#6006#;

   --  Stop arming Isoch IN TRBs and immediately send SET_INTERFACE(vs_if, 0)
   --  (zero-bandwidth alternate setting -> hardware camera LED turns OFF).
   --  Reply:
   --    w0 = generation
   Op_USB_Video_Stop_Stream      : constant Unsigned_32 := 16#6007#;

   Reply_OK  : constant Unsigned_32 := 16#F000#;
   Reply_Err : constant Unsigned_32 := 16#F001#;

   Flag_Present       : constant Unsigned_64 := 2 ** 0;
   Flag_Streaming     : constant Unsigned_64 := 2 ** 1;
   Flag_Ring_Attached : constant Unsigned_64 := 2 ** 2;

   Max_Config_Desc_Bytes  : constant := 4096;
   Max_Control_Data_Bytes : constant := 64;

   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Device    : constant Unsigned_64 := 2;
   Err_Busy         : constant Unsigned_64 := 3;
   Err_Bad_Params   : constant Unsigned_64 := 4;
   Err_Bad_Loan     : constant Unsigned_64 := 5;
   Err_Transfer     : constant Unsigned_64 := 6;

   function Pack_Device_Info
     (Vendor_ID  : Unsigned_16;
      Product_ID : Unsigned_16;
      VC_If      : Unsigned_8;
      VS_If      : Unsigned_8;
      Active_Alt : Unsigned_8) return Unsigned_64
   is
     (Unsigned_64 (Vendor_ID)
      or Shift_Left (Unsigned_64 (Product_ID), 16)
      or Shift_Left (Unsigned_64 (VC_If), 32)
      or Shift_Left (Unsigned_64 (VS_If), 40)
      or Shift_Left (Unsigned_64 (Active_Alt), 48));

   function Vendor_ID_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Word and 16#FFFF#));

   function Product_ID_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Shift_Right (Word, 16) and 16#FFFF#));

   function VC_Interface_Of (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 32) and 16#FF#));

   function VS_Interface_Of (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 40) and 16#FF#));

   function Active_Alt_Of (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 48) and 16#FF#));

   function Pack_Ctrl_Setup
     (Req_Type : Unsigned_8;
      Request  : Unsigned_8;
      Value    : Unsigned_16;
      Index    : Unsigned_16) return Unsigned_64
   is
     (Unsigned_64 (Req_Type)
      or Shift_Left (Unsigned_64 (Request), 8)
      or Shift_Left (Unsigned_64 (Value), 16)
      or Shift_Left (Unsigned_64 (Index), 32));

   function Pack_Stream_Params
     (Packet_Bytes : Natural;
      Max_Burst    : Natural;
      Interval     : Unsigned_8) return Unsigned_64
   is
     (Unsigned_64 (Packet_Bytes)
      or Shift_Left (Unsigned_64 (Max_Burst), 16)
      or Shift_Left (Unsigned_64 (Interval), 24))
   with Pre => Packet_Bytes <= 1024 and then Max_Burst <= 2;

end CuBit.USB_Video_Protocol;
