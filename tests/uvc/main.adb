------------------------------------------------------------------------------
--  CuBitOS Linux-Hosted UVC 1.1 / 1.5 Protocol, Pixel, Ring & xHCI Classifier
--  Regression Test Suite
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with UVC_Types; use UVC_Types;
with UVC_Descriptors;
with UVC_Probe_Commit;
with UVC_Payload;
with UVC_MJPEG_DHT;
with UVC_Pixel_Convert;
with UVC_Packet_Ring;
with Camera_Frame_Buffer;
with CuBit.Image;
with CuBit.Image.JPEG;
with CuBit.USB_Video_Protocol;
with CuBit.Camera_Protocol;
with USB_Configurations;
with USB_Device_Roles;
with XHCI_Topology;
with XHCI_Isoch;

procedure Main is
   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      if Condition then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   --  Build a realistic UVC 1.1 composite webcam Configuration Descriptor:
   --    * IF 0 Alt 0: VideoControl (bcdUVC = 1.10, bInCollection = 1, VS = 1)
   --    * IF 1 Alt 0: VideoStreaming (0 endpoints, idle / LED OFF)
   --        - VS_INPUT_HEADER (EP 0x81)
   --        - VS_FORMAT_UNCOMPRESSED #1 (YUY2) + Frame #1 (640x480 @ 30fps) + Frame #2 (320x240 @ 30fps)
   --        - VS_FORMAT_MJPEG #2 + Frame #1 (1280x720 @ 30fps) + Frame #2 (640x480 @ 30fps)
   --    * IF 1 Alt 1: Isoch IN EP 0x81, 512 B (1x512, ESIT=512)
   --    * IF 1 Alt 2: Isoch IN EP 0x81, 1024 B x 3 (0x1400, ESIT=3072)
   function Build_Sample_UVC_Config (UVC_15 : Boolean := False) return Byte_Array is
      Buf : Byte_Array (0 .. 511) := [others => 0];
      Pos : Natural := 0;

      procedure Push (B : Unsigned_8) is
      begin
         Buf (Pos) := B;
         Pos := Pos + 1;
      end Push;

      procedure Push16 (V : Unsigned_16) is
      begin
         Push (Unsigned_8 (V and 16#FF#));
         Push (Unsigned_8 (Shift_Right (V, 8) and 16#FF#));
      end Push16;

      procedure Push32 (V : Unsigned_32) is
      begin
         Push16 (Unsigned_16 (V and 16#FFFF#));
         Push16 (Unsigned_16 (Shift_Right (V, 16) and 16#FFFF#));
      end Push32;
   begin
      --  Configuration descriptor (9 bytes) - wTotalLength patched at end
      Push (9); Push (2); Push16 (0); Push (2); Push (1); Push (0); Push (16#80#); Push (250);

      --  Interface Association Descriptor (IAD, type 0x0B, 8 bytes) as used by
      --  real USB 2.01 UVC webcams (e.g. IdeaPad Slim 3i 13D3:54BF class=0xEF)
      Push (8); Push (16#0B#); Push (0); Push (2); Push (16#0E#); Push (16#03#); Push (0); Push (0);

      --  IF 0 Alt 0: VideoControl (9 bytes) with 1 Interrupt IN status endpoint
      Push (9); Push (4); Push (0); Push (0); Push (1); Push (16#0E#); Push (16#01#); Push (0); Push (0);
      --  CS_INTERFACE VC_HEADER (13 bytes)
      Push (13); Push (16#24#); Push (16#01#);
      Push16 (if UVC_15 then 16#0150# else 16#0110#);
      Push16 (13); Push32 (48_000_000); Push (1); Push (1);
      --  VideoControl Status Interrupt IN Endpoint (EP 0x83, 16 bytes, interval 6)
      Push (7); Push (5); Push (16#83#); Push (16#03#); Push16 (16); Push (6);

      --  IF 1 Alt 0: VideoStreaming (9 bytes, 0 endpoints = zero bandwidth)
      Push (9); Push (4); Push (1); Push (0); Push (0); Push (16#0E#); Push (16#02#); Push (0); Push (0);
      --  CS_INTERFACE VS_INPUT_HEADER (14 bytes)
      Push (14); Push (16#24#); Push (16#01#); Push (2); Push16 (100);
      Push (16#81#); Push (0); Push (1); Push (0); Push (0); Push (0); Push (1); Push (0);

      --  VS_FORMAT_UNCOMPRESSED #1 = YUY2 (27 bytes)
      Push (27); Push (16#24#); Push (16#04#); Push (1); Push (2);
      --  GUID YUY2
      Push (16#59#); Push (16#55#); Push (16#59#); Push (16#32#);
      Push (16#00#); Push (16#00#); Push (16#10#); Push (16#00#);
      Push (16#80#); Push (16#00#); Push (16#00#); Push (16#AA#);
      Push (16#00#); Push (16#38#); Push (16#9B#); Push (16#71#);
      Push (16); Push (1); Push (0); Push (0); Push (0); Push (0);

      --  VS_FRAME_UNCOMPRESSED #1: 640x480 @ 30fps (30 bytes)
      Push (30); Push (16#24#); Push (16#05#); Push (1); Push (0);
      Push16 (640); Push16 (480);
      Push32 (147_456_000); Push32 (147_456_000);
      Push32 (640 * 480 * 2); Push32 (333_333); Push (1); Push32 (333_333);

      --  VS_FRAME_UNCOMPRESSED #2: 320x240 @ 30fps (30 bytes)
      Push (30); Push (16#24#); Push (16#05#); Push (2); Push (0);
      Push16 (320); Push16 (240);
      Push32 (36_864_000); Push32 (36_864_000);
      Push32 (320 * 240 * 2); Push32 (333_333); Push (1); Push32 (333_333);

      --  VS_FORMAT_MJPEG #2 (11 bytes)
      Push (11); Push (16#24#); Push (16#06#); Push (2); Push (2);
      Push (1); Push (1); Push (0); Push (0); Push (0); Push (0);

      --  VS_FRAME_MJPEG #1: 1280x720 @ 30fps (30 bytes)
      Push (30); Push (16#24#); Push (16#07#); Push (1); Push (0);
      Push16 (1280); Push16 (720);
      Push32 (50_000_000); Push32 (100_000_000);
      Push32 (1280 * 720 * 2); Push32 (333_333); Push (1); Push32 (333_333);

      --  VS_FRAME_MJPEG #2: 640x480 @ 30fps (30 bytes)
      Push (30); Push (16#24#); Push (16#07#); Push (2); Push (0);
      Push16 (640); Push16 (480);
      Push32 (20_000_000); Push32 (40_000_000);
      Push32 (307_200); Push32 (333_333); Push (1); Push32 (333_333);

      --  IF 1 Alt 1: Isoch IN EP 0x81, 512 B (16 bytes total)
      Push (9); Push (4); Push (1); Push (1); Push (1); Push (16#0E#); Push (16#02#); Push (0); Push (0);
      Push (7); Push (5); Push (16#81#); Push (16#05#); Push16 (512); Push (1);

      --  IF 1 Alt 2: Isoch IN EP 0x81, 3 x 1024 B (wMaxPacketSize = 0x1400 -> packet=1024, burst=2, ESIT=3072)
      Push (9); Push (4); Push (1); Push (2); Push (1); Push (16#0E#); Push (16#02#); Push (0); Push (0);
      Push (7); Push (5); Push (16#81#); Push (16#05#); Push16 (16#1400#); Push (1);

      --  Patch wTotalLength
      Buf (2) := Unsigned_8 (Unsigned_16 (Pos) and 16#FF#);
      Buf (3) := Unsigned_8 (Shift_Right (Unsigned_16 (Pos), 8) and 16#FF#);
      return Buf (0 .. Pos - 1);
   end Build_Sample_UVC_Config;

   procedure Test_Descriptors_And_Classifier is
      Desc11 : constant Byte_Array := Build_Sample_UVC_Config (UVC_15 => False);
      Desc15 : constant Byte_Array := Build_Sample_UVC_Config (UVC_15 => True);
      Top    : UVC_Descriptors.Camera_Topology;
      Stat   : UVC_Descriptors.Parse_Status;
      Mode   : UVC_Descriptors.Frame_Descriptor;
      Alt    : UVC_Descriptors.Alt_Setting_Descriptor;
      Found  : Boolean;
      use type UVC_Descriptors.Parse_Status;
   begin
      UVC_Descriptors.Parse_Configuration (Desc11, Top, Stat);
      Check (Stat = UVC_Descriptors.Parsed_OK, "uvc11 descriptor parse ok");
      Check (Top.Present and then Top.Version = UVC_1_1, "uvc11 version detected");
      Check (Top.Control_Interface = 0 and then Top.Streaming_Interface = 1, "uvc11 VC/VS interfaces");
      Check (Top.Streaming_Endpoint = 16#81#, "uvc11 streaming endpoint");
      Check (Top.Format_Total = 2, "uvc11 format count = 2");
      Check (Top.Formats (1).Pixel_Fmt = Format_YUY2 and then Top.Formats (2).Pixel_Fmt = Format_MJPEG,
             "uvc11 YUY2 + MJPEG formats");
      Check (Top.Frame_Total = 4, "uvc11 frame count = 4");
      Check (Top.Alt_Total = 2, "uvc11 alt count = 2");
      Check (Top.Alts (2).ESIT_Bytes = 3072 and then Top.Alts (2).Max_Burst = 2, "uvc11 HS 3x1024 ESIT");

      UVC_Descriptors.Select_Best_Mode
        (Top, Prefer_W => 640, Prefer_H => 480, Max_W => 640, Max_H => 480,
         Max_Bytes => 640 * 480 * 2, Prefer_Raw => True, Selected => Mode, Found => Found);
      Check (Found and then Mode.Pixel_Fmt = Format_YUY2 and then Mode.Width = 640 and then Mode.Height = 480,
             "select_best_mode prefers 640x480 YUY2");

      UVC_Descriptors.Select_Best_Mode
        (Top, Prefer_W => 640, Prefer_H => 480, Max_W => 640, Max_H => 480,
         Max_Bytes => 640 * 480 * 2, Prefer_Raw => False, Selected => Mode, Found => Found);
      Check (Found and then Mode.Pixel_Fmt = Format_MJPEG and then Mode.Width = 640,
             "select_best_mode respects MJPEG preference");

      UVC_Descriptors.Select_Alt_Setting (Top, Needed_Bytes => 400, Selected => Alt, Found => Found);
      Check (Found and then Alt.Alt = 1 and then Alt.ESIT_Bytes = 512, "select_alt picks smallest fitting alt");

      UVC_Descriptors.Select_Alt_Setting (Top, Needed_Bytes => 2048, Selected => Alt, Found => Found);
      Check (Found and then Alt.Alt = 2 and then Alt.ESIT_Bytes = 3072, "select_alt picks HS high-bandwidth alt");

      UVC_Descriptors.Parse_Configuration (Desc15, Top, Stat);
      Check (Stat = UVC_Descriptors.Parsed_OK and then Top.Version = UVC_1_5, "uvc15 version detected");

      --  Malformed/truncated descriptors rejected cleanly
      declare
         Trunc : constant Byte_Array := Desc11 (0 .. 14);
      begin
         UVC_Descriptors.Parse_Configuration (Trunc, Top, Stat);
         Check (Stat = UVC_Descriptors.Malformed_Descriptor and then not Top.Present,
                "truncated descriptor rejected");
      end;

      --  Verify xhci.drv USB_Configurations & USB_Device_Roles classification
      declare
         X_Bytes : USB_Configurations.Bytes (1 .. Desc11'Length);
         X_Cfg   : USB_Configurations.Configuration;
         X_Res   : USB_Configurations.Decode_Result;
         Roles   : USB_Device_Roles.Selection;
         CW      : XHCI_Isoch.Endpoint_Context_Words;
         use type USB_Configurations.Decode_Result;
         use type USB_Device_Roles.Role;
      begin
         for I in 0 .. Desc11'Length - 1 loop
            X_Bytes (I + 1) := Desc11 (I);
         end loop;
         USB_Configurations.Decode (X_Bytes, X_Cfg, X_Res);
         Check (X_Res = USB_Configurations.Decoded, "xhci USB_Configurations decodes UVC");
         Check (X_Cfg.Video.Present and then X_Cfg.Video.Control_Number = 0
                and then X_Cfg.Video.Stream_Number = 1,
                "xhci USB_Configurations records VC=0 VS=1");
         Roles := USB_Device_Roles.Select_Roles
           (X_Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
            Video_Free => True);
         Check (Roles.Kind = USB_Device_Roles.Video_Role and then Roles.Video,
                "xhci USB_Device_Roles selects Video_Role");

         CW := XHCI_Isoch.Build_Context_Words
           (XHCI_Topology.High_Speed, Is_Input => True, Packet => 1024, Burst => 2, Descriptor => 1);
         Check (CW.DW1 /= 0 and then XHCI_Isoch.Max_ESIT_Payload (1024, 2) = 3072,
                "XHCI_Isoch builds HS 3x1024 Video IN context");
      end;
   end Test_Descriptors_And_Classifier;

   procedure Test_Probe_Commit is
      Req   : UVC_Probe_Commit.Stream_Control :=
        UVC_Probe_Commit.Make_Probe_Request (Format => 1, Frame => 2, Interval => 333_333);
      Wire  : UVC_Probe_Commit.Control_Wire_Buffer;
      Len   : UVC_Probe_Commit.Control_Length_Bytes;
      Dec   : UVC_Probe_Commit.Stream_Control;
      OK    : Boolean;
   begin
      Req.Max_Video_Frame_Size := 614_400;
      Req.Max_Payload_Transfer_Size := 3_072;
      Req.Clock_Frequency_Hz := 48_000_000;
      Req.Usage := 16#01#;
      Req.Rate_Control_Modes := 16#0003#;

      --  UVC 1.0 (26 bytes)
      UVC_Probe_Commit.Encode (Req, UVC_1_0, Wire, Len);
      Check (Len = 26, "probe_commit uvc10 length = 26");
      UVC_Probe_Commit.Decode (Wire (0 .. Len - 1), Dec, OK);
      Check (OK and then Dec.Format = 1 and then Dec.Frame = 2
             and then Dec.Max_Video_Frame_Size = 614_400
             and then Dec.Max_Payload_Transfer_Size = 3_072,
             "probe_commit uvc10 round-trip");

      --  UVC 1.1 (34 bytes)
      UVC_Probe_Commit.Encode (Req, UVC_1_1, Wire, Len);
      Check (Len = 34, "probe_commit uvc11 length = 34");
      UVC_Probe_Commit.Decode (Wire (0 .. Len - 1), Dec, OK);
      Check (OK and then Dec.Clock_Frequency_Hz = 48_000_000, "probe_commit uvc11 clock round-trip");

      --  UVC 1.5 (48 bytes)
      UVC_Probe_Commit.Encode (Req, UVC_1_5, Wire, Len);
      Check (Len = 48, "probe_commit uvc15 length = 48");
      UVC_Probe_Commit.Decode (Wire (0 .. Len - 1), Dec, OK);
      Check (OK and then Dec.Usage = 16#01# and then Dec.Rate_Control_Modes = 16#0003#,
             "probe_commit uvc15 extended round-trip");

      --  Short buffer rejected
      UVC_Probe_Commit.Decode (Wire (0 .. 24), Dec, OK);
      Check (not OK, "probe_commit rejects < 26 bytes");
   end Test_Probe_Commit;

   procedure Test_Payload_And_Assembler is
      Asm      : UVC_Payload.Frame_Assembler;
      Frame    : Byte_Array (0 .. 63) := [others => 0];
      Carry    : Byte_Array (0 .. 63) := [others => 0];
      Carry_L  : Natural := 0;
      Ready_B  : Natural := 0;
      Outcome  : UVC_Payload.Assembler_Outcome;
      Hdr      : UVC_Payload.Payload_Header;
      use type UVC_Payload.Assembler_Outcome;

      --  Packet with PTS+SCR (header length = 12) + 4 payload bytes
      Pkt_PTS_SCR : constant Byte_Array (0 .. 15) :=
        [12, UVC_Payload.Flag_FID or UVC_Payload.Flag_PTS or UVC_Payload.Flag_SCR or UVC_Payload.Flag_EOH,
         16#11#, 16#22#, 16#33#, 16#44#,  --  PTS
         16#AA#, 16#BB#, 16#CC#, 16#DD#,  --  SCR STC
         16#34#, 16#02#,                  --  SCR SOF (0x0234)
         16#FF#, 16#D8#, 16#AA#, 16#BB#]; --  Payload (JPEG SOI + 2 bytes)

      --  Second packet (same FID=1, EOF=1, header=2) + 4 payload bytes ending with EOI
      Pkt_EOF : constant Byte_Array (0 .. 5) :=
        [2, UVC_Payload.Flag_FID or UVC_Payload.Flag_EOF or UVC_Payload.Flag_EOH,
         16#CC#, 16#DD#, 16#FF#, 16#D9#];

      --  Corrupt header claiming PTS+SCR inside 4-byte header
      Pkt_Bad : constant Byte_Array (0 .. 5) :=
        [4, UVC_Payload.Flag_PTS or UVC_Payload.Flag_SCR, 0, 0, 1, 2];

      --  Packet with ERR flag set
      Pkt_Err : constant Byte_Array (0 .. 3) :=
        [2, UVC_Payload.Flag_ERR or UVC_Payload.Flag_EOF, 16#99#, 16#88#];

      --  FID-toggle sequence (FID=0 then FID=1 without EOF on first frame)
      Pkt_F0 : constant Byte_Array (0 .. 5) := [2, 16#80#, 1, 2, 3, 4];
      Pkt_F1 : constant Byte_Array (0 .. 4) := [2, 16#81#, 5, 6, 7];
   begin
      UVC_Payload.Parse_Header (Pkt_PTS_SCR, Hdr);
      Check (Hdr.Valid and then Hdr.Header_Length = 12 and then Hdr.Payload_Length = 4
             and then Hdr.Has_PTS and then Hdr.PTS = 16#4433_2211#
             and then Hdr.Has_SCR and then Hdr.SCR_STC = 16#DDCC_BBAA#
             and then Hdr.SCR_SOF = 16#0234#,
             "payload header PTS/SCR parse");

      UVC_Payload.Parse_Header (Pkt_Bad, Hdr);
      Check (not Hdr.Valid, "payload rejects header too short for PTS+SCR");

      UVC_Payload.Reset (Asm);
      UVC_Payload.Push_Packet (Asm, Pkt_PTS_SCR, Frame, Carry, Carry_L, Ready_B, Outcome);
      Check (Outcome = UVC_Payload.Need_More_Packets and then Asm.Bytes_Written = 4,
             "assembler accumulates first packet");

      UVC_Payload.Push_Packet (Asm, Pkt_EOF, Frame, Carry, Carry_L, Ready_B, Outcome);
      Check (Outcome = UVC_Payload.Frame_Ready and then Ready_B = 8
             and then UVC_Payload.Has_Valid_MJPEG_Bounds (Frame, Ready_B),
             "assembler emits complete MJPEG frame on EOF");

      --  ERR packet drops cleanly
      UVC_Payload.Push_Packet (Asm, Pkt_Err, Frame, Carry, Carry_L, Ready_B, Outcome);
      Check (Outcome = UVC_Payload.Frame_Dropped_Error and then Ready_B = 0,
             "assembler drops ERR-flagged frame");

      --  FID toggle emits previous frame and carries incoming packet
      UVC_Payload.Reset (Asm);
      UVC_Payload.Push_Packet (Asm, Pkt_F0, Frame, Carry, Carry_L, Ready_B, Outcome);
      Check (Outcome = UVC_Payload.Need_More_Packets, "fid0 start");
      UVC_Payload.Push_Packet (Asm, Pkt_F1, Frame, Carry, Carry_L, Ready_B, Outcome);
      Check (Outcome = UVC_Payload.Frame_Ready and then Ready_B = 4
             and then Frame (0) = 1 and then Frame (3) = 4
             and then Carry_L = 3 and then Carry (0) = 5,
             "fid toggle emits previous frame and preserves carry");
      UVC_Payload.Apply_Carry (Asm, Carry, Carry_L, Frame);
      Check (Asm.Bytes_Written = 3 and then Frame (0) = 5 and then Frame (2) = 7,
             "apply_carry starts next frame cleanly");

      --  Overflow safety: tiny 4-byte frame buffer never overflows
      declare
         Small_Frame : Byte_Array (0 .. 3) := [others => 0];
         Big_Pkt     : constant Byte_Array (0 .. 9) := [2, UVC_Payload.Flag_EOF, 1, 2, 3, 4, 5, 6, 7, 8];
      begin
         UVC_Payload.Reset (Asm);
         UVC_Payload.Push_Packet (Asm, Big_Pkt, Small_Frame, Carry, Carry_L, Ready_B, Outcome);
         Check (Outcome = UVC_Payload.Frame_Dropped_Overflow and then Ready_B = 0,
                "assembler drops oversized frame without overflow");
      end;
   end Test_Payload_And_Assembler;

   procedure Test_Pixel_Convert is
      --  BT.601 studio-swing: black=(16,128,128), white=(235,128,128)
      Black : constant Pixel_ARGB := UVC_Pixel_Convert.YUV_To_ARGB (16, 128, 128);
      White : constant Pixel_ARGB := UVC_Pixel_Convert.YUV_To_ARGB (235, 128, 128);
      YUY2  : constant Byte_Array (0 .. 7) :=
        [16, 128, 235, 128,   --  row 0: black, white
         81,  90, 145, 240];  --  row 1: vivid red-ish / green-ish
      Dst   : Pixel_Buffer (0 .. 3);
      --  NV12 2x2: 4 Y bytes + 2 UV bytes
      NV12  : constant Byte_Array (0 .. 5) :=
        [16, 235, 16, 235, 128, 128];
   begin
      Check (Black = Make_ARGB (0, 0, 0), "BT.601 YUV black -> 0xFF000000");
      Check (White = Make_ARGB (255, 255, 255), "BT.601 YUV white -> 0xFFFFFFFF");

      UVC_Pixel_Convert.Convert_YUY2_To_ARGB (YUY2, Width => 2, Height => 2, Dst => Dst);
      Check (Dst (0) = Make_ARGB (0, 0, 0) and then Dst (1) = Make_ARGB (255, 255, 255),
             "YUY2 2x2 conversion");

      UVC_Pixel_Convert.Convert_NV12_To_ARGB (NV12, Width => 2, Height => 2, Dst => Dst);
      Check (Dst (0) = Make_ARGB (0, 0, 0) and then Dst (1) = Make_ARGB (255, 255, 255)
             and then Dst (2) = Make_ARGB (0, 0, 0) and then Dst (3) = Make_ARGB (255, 255, 255),
             "NV12 2x2 conversion");
   end Test_Pixel_Convert;

   procedure Test_Rings_And_Protocols is
      type Ring_Ptr is access UVC_Packet_Ring.Shared_Ring;
      type FB_Ptr is access Camera_Frame_Buffer.Shared_Buffer;
      Ring   : constant Ring_Ptr := new UVC_Packet_Ring.Shared_Ring;
      Prod   : UVC_Packet_Ring.Packet_Rings.Producer := UVC_Packet_Ring.Packet_Rings.New_Producer;
      Cons   : UVC_Packet_Ring.Packet_Rings.Consumer := UVC_Packet_Ring.Packet_Rings.New_Consumer;
      Pkt_In : UVC_Packet_Ring.Video_Packet;
      Pkt_Out : UVC_Packet_Ring.Video_Packet;
      Pushed, Taken : Boolean;

      FB   : constant FB_Ptr := new Camera_Frame_Buffer.Shared_Buffer;
      View : Camera_Frame_Buffer.Published_View;
      Sl   : Camera_Frame_Buffer.Slot_Index;

      Dev_W  : constant Unsigned_64 :=
        CuBit.USB_Video_Protocol.Pack_Device_Info (16#04F2#, 16#B751#, 0, 1, 2);
      Mode_W : constant Unsigned_64 :=
        CuBit.Camera_Protocol.Pack_Mode_Word (640, 480, Format_YUY2, 30, UVC_1_1);
   begin
      UVC_Packet_Ring.Initialize_Header (Ring.Header, Generation => 7);
      Check (UVC_Packet_Ring.Is_Active (Ring.all), "packet ring active");

      Pkt_In.Sequence := 42;
      Pkt_In.Generation := 7;
      Pkt_In.Length := 16;
      Pkt_In.Data (0) := 16#AA#;
      Pkt_In.Data (15) := 16#55#;
      UVC_Packet_Ring.Try_Push (Prod, Ring.all, Pkt_In, Pushed);
      Check (Pushed, "packet ring push succeeds");

      UVC_Packet_Ring.Try_Take (Cons, Ring.all, Pkt_Out, Taken);
      Check (Taken and then Pkt_Out.Sequence = 42 and then Pkt_Out.Length = 16
             and then Pkt_Out.Data (0) = 16#AA# and then Pkt_Out.Data (15) = 16#55#,
             "packet ring take round-trip");

      UVC_Packet_Ring.Mark_Inactive (Ring.all);
      Check (not UVC_Packet_Ring.Is_Active (Ring.all), "packet ring inactive on teardown");

      Camera_Frame_Buffer.Initialize (FB.Header, Generation => 3);
      Sl := Camera_Frame_Buffer.Next_Write_Slot (FB.all);
      Check (Sl = 1, "frame buffer writes to back slot 1 first");
      FB.Slot_1 (0) := Make_ARGB (12, 34, 56);
      Camera_Frame_Buffer.Publish_Slot (FB.all, Sl, 640, 480, Format_YUY2, 123_456, 1);
      Camera_Frame_Buffer.Read_Published (FB.all, View);
      Check (View.Valid and then View.Slot = 1 and then View.Width = 640 and then View.Height = 480
             and then View.Format = Format_YUY2 and then View.Sequence = 1
             and then FB.Slot_1 (0) = Make_ARGB (12, 34, 56),
             "frame buffer double-buffer publish & read");

      Check (CuBit.USB_Video_Protocol.Vendor_ID_Of (Dev_W) = 16#04F2#
             and then CuBit.USB_Video_Protocol.Product_ID_Of (Dev_W) = 16#B751#
             and then CuBit.USB_Video_Protocol.VS_Interface_Of (Dev_W) = 1
             and then CuBit.USB_Video_Protocol.Active_Alt_Of (Dev_W) = 2,
             "USB_Video_Protocol device info packing");

      Check (CuBit.Camera_Protocol.Mode_Width (Mode_W) = 640
             and then CuBit.Camera_Protocol.Mode_Height (Mode_W) = 480
             and then CuBit.Camera_Protocol.Mode_Format (Mode_W) = Format_YUY2
             and then CuBit.Camera_Protocol.Mode_FPS (Mode_W) = 30,
             "Camera_Protocol mode word packing");
   end Test_Rings_And_Protocols;

   procedure Test_MJPEG_DHT_Injection is
      --  Minimal valid 8x8 grayscale Baseline JPEG (SOF0, 1 component, Q=1)
      --  OMITTING the DHT (0xFFC4) segment (as emitted by UVC webcams).
      --  Entropy scan for one all-zero 8x8 block (mid-gray Y=128):
      --    DC Lum Table K.3 symbol 0 = '00' (2 bits)
      --    AC Lum Table K.5 EOB (0x00) = '1010' (4 bits)
      --    Padded with '11' -> 0010_1011 = 0x2B!
      No_DHT : constant Byte_Array :=
        [
         --  SOI
         16#FF#, 16#D8#,
         --  DQT (table 0, 8-bit, 64 entries all = 1 -> length = 67 = 0x0043)
         16#FF#, 16#DB#, 16#00#, 16#43#, 16#00#,
         1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
         1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
         1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
         1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
         --  SOF0 (8-bit, 8x8, 1 component Y -> length = 11 = 0x000B)
         16#FF#, 16#C0#, 16#00#, 16#0B#, 16#08#, 16#00#, 16#08#, 16#00#, 16#08#,
         16#01#, 16#01#, 16#11#, 16#00#,
         --  SOS (1 component Y using DC table 0 / AC table 0 -> length = 8 = 0x0008)
         16#FF#, 16#DA#, 16#00#, 16#08#, 16#01#, 16#01#, 16#00#, 16#00#, 16#3F#, 16#00#,
         --  Scan data (mid-gray 8x8 block) + EOI
         16#2B#, 16#FF#, 16#D9#
        ];

      Norm1    : Byte_Array (0 .. 1023) := [others => 0];
      Norm1_L  : Natural := 0;
      Inj1     : Boolean := False;
      OK1      : Boolean := False;

      Norm2    : Byte_Array (0 .. 1023) := [others => 0];
      Norm2_L  : Natural := 0;
      Inj2     : Boolean := False;
      OK2      : Boolean := False;

      Has_DHT  : Boolean := False;
      SOS_Off  : Natural := 0;
      Valid    : Boolean := False;

      --  End-to-end CuBit.Image.JPEG.Decode verification!
      Img_Info : CuBit.Image.Image_Info;
      Pixels   : CuBit.Image.Pixel_Buffer (0 .. 63) := [others => 0];
      use type CuBit.Image.Decode_Status;
   begin
      UVC_MJPEG_DHT.Inspect_MJPEG (No_DHT, No_DHT'Length, Has_DHT, SOS_Off, Valid);
      Check (Valid and then not Has_DHT and then SOS_Off = No_DHT'Length - 13,
             "inspect_mjpeg finds missing DHT and exact SOS offset");

      --  1. Inject standard 420-byte ITU-T T.81 Annex K DHT segment
      UVC_MJPEG_DHT.Normalize_MJPEG (No_DHT, No_DHT'Length, Norm1, Norm1_L, Inj1, OK1);
      Check (OK1 and then Inj1 and then Norm1_L = No_DHT'Length + UVC_MJPEG_DHT.Standard_DHT_Bytes,
             "normalize_mjpeg injects 420-byte Annex K DHT before SOS");
      Check (Norm1 (SOS_Off) = 16#FF# and then Norm1 (SOS_Off + 1) = 16#C4#,
             "injected DHT marker placed cleanly at SOS offset");
      Check (Norm1 (SOS_Off + UVC_MJPEG_DHT.Standard_DHT_Bytes) = 16#FF#
             and then Norm1 (SOS_Off + UVC_MJPEG_DHT.Standard_DHT_Bytes + 1) = 16#DA#,
             "original SOS marker preserved directly after injected DHT");

      --  2. Decode the normalized MJPEG frame through real CuBit.Image.JPEG.Decode!
      declare
         JPG_Bytes : CuBit.Image.Byte_Array (1 .. Norm1_L);
      begin
         for I in 0 .. Norm1_L - 1 loop
            JPG_Bytes (I + 1) := Norm1 (I);
         end loop;
         CuBit.Image.JPEG.Decode (JPG_Bytes, Pixels, Img_Info);
      end;
      Check (Img_Info.Status = CuBit.Image.OK and then Img_Info.Width = 8 and then Img_Info.Height = 8,
             "real CuBit.Image.JPEG.Decode decodes DHT-injected 8x8 MJPEG frame");
      Check (Pixels (0) = 16#FF80_8080# and then Pixels (63) = 16#FF80_8080#,
             "decoded MJPEG 8x8 mid-gray pixels match 0xFF808080");

      --  3. Already-has-DHT frame passes through untouched (Injected = False)
      UVC_MJPEG_DHT.Normalize_MJPEG (Norm1, Norm1_L, Norm2, Norm2_L, Inj2, OK2);
      Check (OK2 and then not Inj2 and then Norm2_L = Norm1_L
             and then Norm2 (0 .. Norm2_L - 1) = Norm1 (0 .. Norm1_L - 1),
             "normalize_mjpeg passes existing-DHT JPEG verbatim");

      --  4. Undersized destination rejected safely without overflow
      declare
         Tiny_Dst : Byte_Array (0 .. 127) := [others => 0];
         Tiny_Len : Natural := 0;
         Tiny_Inj : Boolean := False;
         Tiny_OK  : Boolean := False;
      begin
         UVC_MJPEG_DHT.Normalize_MJPEG (No_DHT, No_DHT'Length, Tiny_Dst, Tiny_Len, Tiny_Inj, Tiny_OK);
         Check (not Tiny_OK and then not Tiny_Inj and then Tiny_Len = 0,
                "normalize_mjpeg rejects undersized destination buffer");
      end;

      --  5. Truncated / corrupt marker length rejected safely
      declare
         Bad_JPG : constant Byte_Array := [16#FF#, 16#D8#, 16#FF#, 16#E0#, 16#00#, 16#FF#, 16#00#];
      begin
         UVC_MJPEG_DHT.Normalize_MJPEG (Bad_JPG, Bad_JPG'Length, Norm2, Norm2_L, Inj2, OK2);
         Check (not OK2 and then Norm2_L = 0,
                "normalize_mjpeg rejects truncated marker segment");
      end;
   end Test_MJPEG_DHT_Injection;

begin
   Test_Descriptors_And_Classifier;
   Test_Probe_Commit;
   Test_Payload_And_Assembler;
   Test_Pixel_Convert;
   Test_Rings_And_Protocols;
   Test_MJPEG_DHT_Injection;

   Put_Line ("UVC test suite:" & Natural'Image (Passed) & " passed,"
             & Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      raise Program_Error;
   end if;
end Main;
