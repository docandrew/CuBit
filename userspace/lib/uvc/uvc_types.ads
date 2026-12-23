------------------------------------------------------------------------------
--  CuBit Pure-SPARK USB Video Class (UVC 1.1 / 1.5) Domain Types
--
--  Strong, distinct Ada types for UVC descriptors, stream negotiation,
--  payload headers, and pixel buffers so the compiler and SPARK enforce unit
--  and domain boundaries across xhci.drv, camera.svc, and camera.app.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package UVC_Types with
   SPARK_Mode => On,
   Pure
is
   --  USB Interface Class / Subclass / Descriptor Type constants (UVC 1.5 Table A-1..A-6)
   USB_Class_Video              : constant Unsigned_8 := 16#0E#;
   USB_Subclass_VideoControl    : constant Unsigned_8 := 16#01#;
   USB_Subclass_VideoStreaming  : constant Unsigned_8 := 16#02#;
   USB_Subclass_Interface_Coll  : constant Unsigned_8 := 16#03#;

   CS_Interface_Descriptor      : constant Unsigned_8 := 16#24#;
   CS_Endpoint_Descriptor       : constant Unsigned_8 := 16#25#;

   --  VideoControl class-specific descriptor subtypes
   VC_Header_Subtype            : constant Unsigned_8 := 16#01#;
   VC_Input_Terminal_Subtype    : constant Unsigned_8 := 16#02#;
   VC_Output_Terminal_Subtype   : constant Unsigned_8 := 16#03#;
   VC_Selector_Unit_Subtype     : constant Unsigned_8 := 16#04#;
   VC_Processing_Unit_Subtype   : constant Unsigned_8 := 16#05#;

   --  VideoStreaming class-specific descriptor subtypes
   VS_Input_Header_Subtype      : constant Unsigned_8 := 16#01#;
   VS_Format_Uncompressed       : constant Unsigned_8 := 16#04#;
   VS_Frame_Uncompressed        : constant Unsigned_8 := 16#05#;
   VS_Format_MJPEG              : constant Unsigned_8 := 16#06#;
   VS_Frame_MJPEG               : constant Unsigned_8 := 16#07#;

   --  Distinct strong domain types
   type Interface_Number is new Unsigned_8;
   type Alternate_Setting is new Unsigned_8;
   type Endpoint_Address is new Unsigned_8;
   type USB_Interval is new Unsigned_8;
   type High_Speed_Burst is range 0 .. 2;

   type Format_Index is range 0 .. 255;
   subtype Valid_Format_Index is Format_Index range 1 .. 255;

   type Frame_Index is range 0 .. 255;
   subtype Valid_Frame_Index is Frame_Index range 1 .. 255;

   type Stream_ID is new Unsigned_32;
   No_Stream : constant Stream_ID := 0;

   type Frame_Width is range 0 .. 4096;
   subtype Active_Width is Frame_Width range 1 .. 4096;

   type Frame_Height is range 0 .. 4096;
   subtype Active_Height is Frame_Height range 1 .. 4096;

   --  UVC frame interval in 100 ns units (e.g. 333_333 = 30 fps, 666_666 = 15 fps).
   type Frame_Interval_100ns is range 0 .. 100_000_000;
   Default_Interval_30fps : constant Frame_Interval_100ns := 333_333;
   Default_Interval_15fps : constant Frame_Interval_100ns := 666_666;

   type Max_Frame_Bytes is range 0 .. 16_777_216;
   type Max_Payload_Bytes is range 0 .. 65_535;
   type Packet_Bytes_Per_Interval is range 0 .. 3_072;
   subtype Single_Packet_Bytes is Natural range 0 .. 1024;

   type UVC_Version is (UVC_Unknown, UVC_1_0, UVC_1_1, UVC_1_5);
   for UVC_Version use
     (UVC_Unknown => 0,
      UVC_1_0     => 1,
      UVC_1_1     => 2,
      UVC_1_5     => 3);

   type Pixel_Format is (Format_Unknown, Format_YUY2, Format_NV12, Format_MJPEG);
   for Pixel_Format use
     (Format_Unknown => 0,
      Format_YUY2    => 1,
      Format_NV12    => 2,
      Format_MJPEG   => 3);

   --  UVC class-specific request codes (UVC 1.5 Table A-8)
   type UVC_Request_Code is
     (Req_Set_Cur,
      Req_Get_Cur,
      Req_Get_Min,
      Req_Get_Max,
      Req_Get_Res,
      Req_Get_Len,
      Req_Get_Info,
      Req_Get_Def);
   for UVC_Request_Code use
     (Req_Set_Cur  => 16#01#,
      Req_Get_Cur  => 16#81#,
      Req_Get_Min  => 16#82#,
      Req_Get_Max  => 16#83#,
      Req_Get_Res  => 16#84#,
      Req_Get_Len  => 16#85#,
      Req_Get_Info => 16#86#,
      Req_Get_Def  => 16#87#);

   --  VideoStreaming interface control selectors (UVC 1.5 Table A-18)
   type VS_Control_Selector is
     (VS_Probe_Control,
      VS_Commit_Control);
   for VS_Control_Selector use
     (VS_Probe_Control  => 16#01#,
      VS_Commit_Control => 16#02#);

   type Payload_Sequence is new Unsigned_64;
   type Frame_Sequence is new Unsigned_64;
   type PTS_Ticks is new Unsigned_32;
   type SCR_STC_Ticks is new Unsigned_32;
   type SCR_SOF_Token is range 0 .. 2047;

   --  Bounded array index subtypes (eliminates 'Length / 'Last+1 overflow in SPARK)
   subtype Byte_Index is Natural range 0 .. 33_554_431;
   subtype Pixel_Index is Natural range 0 .. 16_777_215;

   --  Wire byte buffer and 0xAARRGGBB ARGB pixel buffer
   type Byte_Array is array (Byte_Index range <>) of Unsigned_8;
   type Pixel_ARGB is new Unsigned_32;
   type Pixel_Buffer is array (Pixel_Index range <>) of Pixel_ARGB;

   function Make_ARGB (R, G, B : Unsigned_8; A : Unsigned_8 := 16#FF#) return Pixel_ARGB is
     (Pixel_ARGB
        (Shift_Left (Unsigned_32 (A), 24)
         or Shift_Left (Unsigned_32 (R), 16)
         or Shift_Left (Unsigned_32 (G), 8)
         or Unsigned_32 (B)));

   function Format_Name (F : Pixel_Format) return String is
     (case F is
         when Format_Unknown => "Unknown",
         when Format_YUY2    => "YUY2",
         when Format_NV12    => "NV12",
         when Format_MJPEG   => "MJPEG");

   function Version_Name (V : UVC_Version) return String is
     (case V is
         when UVC_Unknown => "Unknown",
         when UVC_1_0     => "UVC 1.0",
         when UVC_1_1     => "UVC 1.1",
         when UVC_1_5     => "UVC 1.5");

   function FPS_From_Interval (Interval : Frame_Interval_100ns) return Natural is
     (if Interval = 0 then 0 else Natural (10_000_000 / Unsigned_64 (Interval)));
end UVC_Types;
