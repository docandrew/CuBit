------------------------------------------------------------------------------
--  CuBit Bluetooth Stack — Linux-Hosted Regression Tests
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Tests:
--    1. Strong types, wire packing (CuBit.USB_BT_Protocol, CuBit.Bluetooth_Protocol)
--    2. Realtek RTL8852BE (0BDA:4853, 177-byte descriptor) & generic USB BT
--       descriptor decoding + USB_Device_Roles classification
--    3. HCI commands, events (Command Complete, Local Version, BD_Addr,
--       Buffer Size, Extended Inquiry Result, LE Adv Report, Conn/Disconn),
--       ACL header codec, and Realtek btrtl fragmentation (252-byte chunks,
--       mod-127 wrap, 0x80 end marker)
--    4. L2CAP basic header, Signaling Channel (Conn/Config/Disconn), and
--       bounded dynamic channel state machine
--    5. SDP ServiceSearchAttributeRequest & non-recursive Protocol Descriptor
--       List extraction (A2DP Sink 0x110B -> PSM 0x0019, HID 0x1124 -> 0x0011)
--    6. AVDTP 1.3 signaling (Discover, SBC Capabilities, Set_Configuration),
--       A2DP §12.9 SBC frame length, A2DP §12.5 CRC-8, SBC encode/decode
--       round-trip, and RTP+SBC media packet header
--    7. Bluetooth HIDP 1.1 headers, Boot Keyboard & Boot Mouse report
--       decoding (raw + 0xA1 framed), and Keyboard_Tracker press/release diff
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Streams.Stream_IO;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;
with CuBit.USB_BT_Protocol;
with CuBit.Bluetooth_Protocol;
with CuBit.Bluetooth_BLE;
with CuBit.Bluetooth_GATT;
with CuBit.Bluetooth_HFP;
with CuBit.Bluetooth_RPA;
with CuBit.Bluetooth_HCI;
with CuBit.Bluetooth_BTRTL;
with CuBit.Bluetooth_L2CAP;
with CuBit.Bluetooth_SDP;
with CuBit.Bluetooth_AVDTP_SBC;
with CuBit.Bluetooth_AVRCP;
with CuBit.Bluetooth_HID;
with CuBit.Bluetooth_Session;
with USB_Configurations;
with USB_Device_Roles;

procedure Main is
   package UBT   renames CuBit.USB_BT_Protocol;
   package Proto renames CuBit.Bluetooth_Protocol;
   package BLE   renames CuBit.Bluetooth_BLE;
   package GATT  renames CuBit.Bluetooth_GATT;
   package HFP   renames CuBit.Bluetooth_HFP;
   package RPA   renames CuBit.Bluetooth_RPA;
   package HCI   renames CuBit.Bluetooth_HCI;
   package BTRTL renames CuBit.Bluetooth_BTRTL;
   package L2CAP renames CuBit.Bluetooth_L2CAP;
   package SDP   renames CuBit.Bluetooth_SDP;
   package AVDTP   renames CuBit.Bluetooth_AVDTP_SBC;
   package AVRCP   renames CuBit.Bluetooth_AVRCP;
   package HID     renames CuBit.Bluetooth_HID;
   package Session renames CuBit.Bluetooth_Session;

   use type HCI.Realtek_Chip_Family, BTRTL.Patch_Format, L2CAP.Conn_Result,
            L2CAP.Config_Result, L2CAP.Channel_State,
            AVDTP.AVDTP_TSEP, AVDTP.AVDTP_Media_Type, AVDTP.PCM_Sample,
            HID.HIDP_Transaction_Type,
            HID.HID_Modifier_Mask, HID.HID_Key_Usage, HID.HID_Button_Mask,
            HID.HID_Delta, USB_Configurations.Decode_Result,
            USB_Device_Roles.Role;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Condition : Boolean; Label : String) is
   begin
      if Condition then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   ---------------------------------------------------------------------------
   --  1. Strong Types & IPC Wire Packing
   ---------------------------------------------------------------------------
   procedure Test_Types_And_Wire is
      Addr   : constant BD_Addr := [16#66#, 16#55#, 16#44#, 16#33#, 16#22#, 16#11#];
      Packed : constant Unsigned_64 := Proto.Pack_BD_Addr (Addr);
      Dev_W  : constant Unsigned_64 := UBT.Pack_Device_Info (16#0BDA#, 16#4853#, 0, 16);
      EP_W   : constant Unsigned_64 := UBT.Pack_Endpoint_Info (64, 64, 2);
      Adp_W  : constant Unsigned_64 := Proto.Pack_Adapter_Word (Ready, Proto.Adapter_Flag_Realtek, 5, 1);
      Key    : Link_Key_Bytes := [others => 16#A5#];
   begin
      Check (Proto.Unpack_BD_Addr (Packed) = Addr, "BD_Addr pack/unpack round-trip");
      Check (not Is_Zero (Addr) and then Is_Zero (Null_BD_Addr), "BD_Addr Is_Zero");
      Check (OGF_Of (Op_Reset) = OGF_Controller_BB and then OCF_Of (Op_Reset) = 3,
             "Op_Reset OGF/OCF decomposition");
      Check (OGF_Of (Op_RTL_Download_Fragment) = OGF_Vendor_Specific,
             "Realtek 0xFC20 vendor OGF");
      Check (UBT.Vendor_ID_Of (Dev_W) = 16#0BDA# and then UBT.Product_ID_Of (Dev_W) = 16#4853#
             and then UBT.Interface_Of (Dev_W) = 0 and then UBT.Event_Packet_Max_Of (Dev_W) = 16,
             "USB_BT_Protocol device info pack/unpack");
      Check (UBT.ACL_In_Packet_Max_Of (EP_W) = 64 and then UBT.ACL_Out_Packet_Max_Of (EP_W) = 64
             and then UBT.Slot_ID_Of (EP_W) = 2,
             "USB_BT_Protocol endpoint info pack/unpack");
      Check (Proto.Adapter_State_Of (Adp_W) = Ready
             and then Proto.Adapter_Flags_Of (Adp_W) = Proto.Adapter_Flag_Realtek
             and then Proto.Discovered_Count_Of (Adp_W) = 5
             and then Proto.Connected_Count_Of (Adp_W) = 1,
             "Bluetooth_Protocol adapter word pack/unpack");
      Clear_Link_Key (Key);
      Check ((for all I in Link_Key_Index => Key (I) = 0), "Clear_Link_Key zeroes all 16 bytes");
   end Test_Types_And_Wire;

   ---------------------------------------------------------------------------
   --  2. xHCI USB Configuration & Role Classification (Live 177-byte 0BDA:4853)
   ---------------------------------------------------------------------------
   procedure Test_USB_Bluetooth_Descriptors is
      --  Exact 177-byte Realtek RTL8852BE (0BDA:4853) USB Configuration Descriptor:
      --    Config (9 B, bNumInterfaces = 2, wTotalLength = 177)
      --    IF0 Alt0 (9 B, Class 0xE0/0x01/0x01, 3 EPs) + 3x EP (21 B) = 30 B
      --      EP 0x81 Interrupt IN MPS=16 interval=1
      --      EP 0x02 Bulk OUT MPS=64
      --      EP 0x82 Bulk IN MPS=64
      --    IF1 Alt0 (9 B, Class 0xE0/0x01/0x01, 2 EPs) + 2x Isoch (MPS=0) = 23 B
      --    IF1 Alt1..5 (5 x 23 B = 115 B) Isoch SCO alt settings
      --    Total = 9 + 30 + 23 + 115 = 177 bytes!
      Desc : USB_Configurations.Bytes (1 .. 177) := [others => 0];
      Pos  : Positive := 1;
      Cfg  : USB_Configurations.Configuration;
      Res  : USB_Configurations.Decode_Result;
      Role : USB_Device_Roles.Selection;

      procedure Push (Chunk : USB_Configurations.Bytes) is
      begin
         Desc (Pos .. Pos + Chunk'Length - 1) := Chunk;
         Pos := Pos + Chunk'Length;
      end Push;
   begin
      --  Config descriptor (9 bytes): wTotalLength = 177 (0xB1, 0x00), bNumInterfaces = 2.
      Push ([9, 2, 177, 0, 2, 1, 0, 16#E0#, 250]);
      --  IF0 Alt0: Class 0xE0, SubClass 0x01, Protocol 0x01, 3 EPs.
      Push ([9, 4, 0, 0, 3, 16#E0#, 16#01#, 16#01#, 0]);
      Push ([7, 5, 16#81#, 16#03#, 16, 0, 1]);    --  Interrupt IN (HCI Event)
      Push ([7, 5, 16#02#, 16#02#, 64, 0, 0]);    --  Bulk OUT (ACL TX)
      Push ([7, 5, 16#82#, 16#02#, 64, 0, 0]);    --  Bulk IN  (ACL RX)
      --  IF1 Alt0..Alt5: Isoch SCO voice interfaces (23 bytes each x 6 = 138 bytes).
      for Alt in Unsigned_8 range 0 .. 5 loop
         declare
            MPS : constant Unsigned_8 :=
              (case Alt is
                 when 0 => 0, when 1 => 9, when 2 => 17,
                 when 3 => 25, when 4 => 33, when others => 49);
         begin
            Push ([9, 4, 1, Alt, 2, 16#E0#, 16#01#, 16#01#, 0]);
            Push ([7, 5, 16#03#, 16#01#, MPS, 0, 1]);
            Push ([7, 5, 16#83#, 16#01#, MPS, 0, 1]);
         end;
      end loop;
      Check (Pos = 178, "RTL8852BE descriptor built to exact 177 bytes");

      USB_Configurations.Decode (Desc, Cfg, Res, Vendor_ID => 16#0BDA#, Product_ID => 16#4853#);
      Check (Res = USB_Configurations.Decoded, "RTL8852BE 177-byte config decodes cleanly");
      Check (Cfg.Bluetooth.Present and then Cfg.Bluetooth.Number = 0,
             "RTL8852BE Bluetooth interface 0 recognized");
      Check (Cfg.Bluetooth.Event_In.Address = 16#81# and then Cfg.Bluetooth.Event_In.Packet_Bytes = 16,
             "RTL8852BE Interrupt IN EP 0x81 MPS=16");
      Check (Cfg.Bluetooth.ACL_Out.Address = 16#02# and then Cfg.Bluetooth.ACL_Out.Packet_Bytes = 64,
             "RTL8852BE Bulk OUT EP 0x02 MPS=64");
      Check (Cfg.Bluetooth.ACL_In.Address = 16#82# and then Cfg.Bluetooth.ACL_In.Packet_Bytes = 64,
             "RTL8852BE Bulk IN EP 0x82 MPS=64");

      Role := USB_Device_Roles.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         Bluetooth_Free => True);
      Check (Role.Kind = USB_Device_Roles.Bluetooth_Role and then Role.Bluetooth,
             "USB_Device_Roles selects Bluetooth_Role when Bluetooth_Free=True");
      Check (USB_Device_Roles.Role_Name (Role.Kind) = "bluetooth",
             "Bluetooth_Role Role_Name is 'bluetooth'");

      Role := USB_Device_Roles.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         Bluetooth_Free => False);
      Check (Role.Kind = USB_Device_Roles.Unsupported,
             "USB_Device_Roles rejects Bluetooth when Bluetooth_Free=False");
   end Test_USB_Bluetooth_Descriptors;

   ---------------------------------------------------------------------------
   --  3. HCI Commands, Events, ACL & Realtek btrtl Fragmentation
   ---------------------------------------------------------------------------
   procedure Test_HCI_And_Realtek is
      Pkt    : HCI.HCI_Command_Packet;
      St     : Decode_Status;
      CC     : HCI.Command_Complete_Info;
      Ver    : HCI.Local_Version_Info;
      Addr   : BD_Addr;
      BufSz  : HCI.Buffer_Size_Info;
      Peer   : HCI.Discovered_Peer;
      Conn   : HCI.Connection_Complete_Info;
      Discon : HCI.Disconnection_Complete_Info;
      ACL_H  : HCI.ACL_Header;
      ACL_B  : Octet_Array (1 .. 4);
      ROM_V  : Octet;
   begin
      HCI.Build_Reset (Pkt);
      Check (Pkt.Length = 3 and then Pkt.Data (1) = 16#03# and then Pkt.Data (2) = 16#0C#
             and then Pkt.Data (3) = 0, "Build_Reset encodes 0x0C03");

      HCI.Build_Inquiry (8, 0, Pkt);
      Check (Pkt.Length = 8 and then Pkt.Data (4) = 16#33# and then Pkt.Data (5) = 16#8B#
             and then Pkt.Data (6) = 16#9E# and then Pkt.Data (7) = 8,
             "Build_Inquiry encodes GIAC 0x9E8B33");

      --  Decode Local Version Complete for Realtek RTL8852BE (mfg 0x005D, lmp_sub 0x8852).
      declare
         Evt : constant Octet_Array :=
           [16#0E#, 12, 1, 16#01#, 16#10#, 16#00#,
            16#0B#, 16#0A#, 16#00#, 16#0B#, 16#5D#, 16#00#, 16#52#, 16#88#];
      begin
         HCI.Decode_Command_Complete (Evt, CC, St);
         Check (St = OK and then CC.Opcode = Op_Read_Local_Version and then CC.Return_Status = HCI_Success,
                "Decode_Command_Complete Read_Local_Version");
         HCI.Decode_Local_Version_Complete (Evt, Ver, St);
         Check (St = OK and then Ver.Manufacturer = Mfg_Realtek and then Ver.LMP_Subversion = 16#8852#,
                "Decode_Local_Version_Complete Realtek 0x005D / 0x8852");
      end;

      --  Decode BD_Addr Complete.
      declare
         Evt : constant Octet_Array :=
           [16#0E#, 10, 1, 16#09#, 16#10#, 16#00#,
            16#11#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#];
      begin
         HCI.Decode_BD_Addr_Complete (Evt, Addr, St);
         Check (St = OK and then Addr (0) = 16#11# and then Addr (5) = 16#66#,
                "Decode_BD_Addr_Complete");
      end;

      --  Decode Buffer Size Complete.
      declare
         Evt : constant Octet_Array :=
           [16#0E#, 11, 1, 16#05#, 16#10#, 16#00#,
            16#FD#, 16#03#, 64, 8, 0, 4, 0];
      begin
         HCI.Decode_Buffer_Size_Complete (Evt, BufSz, St);
         Check (St = OK and then BufSz.ACL_Data_Packet_Len = 1021 and then BufSz.Total_ACL_Packets = 8,
                "Decode_Buffer_Size_Complete");
      end;

      --  Decode Extended Inquiry Result with Complete Local Name ("CuBit-Phones").
      declare
         EIR : Octet_Array (1 .. 35) := [others => 0];
      begin
         EIR (1) := Octet (Evt_Extended_Inquiry_Result);
         EIR (2) := 33;
         EIR (3) := 1;  --  Num_Responses = 1
         EIR (4 .. 9) := [16#AA#, 16#BB#, 16#CC#, 16#DD#, 16#EE#, 16#FF#];
         EIR (12 .. 14) := [16#18#, 16#04#, 16#24#];  --  CoD Audio Headphones
         EIR (17) := 16#C4#;  --  RSSI = -60 dBm
         EIR (18) := 13;      --  AD length
         EIR (19) := 16#09#;  --  Complete Local Name
         EIR (20 .. 31) :=
           [Character'Pos ('C'), Character'Pos ('u'), Character'Pos ('B'), Character'Pos ('i'),
            Character'Pos ('t'), Character'Pos ('-'), Character'Pos ('P'), Character'Pos ('h'),
            Character'Pos ('o'), Character'Pos ('n'), Character'Pos ('e'), Character'Pos ('s')];
         HCI.Decode_Extended_Inquiry_Result (EIR, Peer, St);
         Check (St = OK and then Peer.RSSI = -60 and then Peer.CoD = 16#240418#
                and then Peer.Name.Length = 12
                and then Peer.Name.Text (1 .. 12) = "CuBit-Phones",
                "Decode_Extended_Inquiry_Result name + RSSI + CoD");
      end;

      --  Decode LE Advertising Report with Shortened Local Name ("KBD").
      declare
         Adv : constant Octet_Array :=
           [Octet (Evt_LE_Meta), 17, LE_Subevent_Adv_Report, 1, 0, 1,
            16#01#, 16#02#, 16#03#, 16#04#, 16#05#, 16#06#,
            5, 4, 16#08#, Character'Pos ('K'), Character'Pos ('B'), Character'Pos ('D'),
            16#BA#];  --  RSSI = -70 dBm
      begin
         HCI.Decode_LE_Advertising_Report (Adv, Peer, St);
         Check (St = OK and then Peer.Is_BLE and then Peer.Addr_Type = Random_Address
                and then Peer.RSSI = -70 and then Peer.Name.Length = 3
                and then Peer.Name.Text (1 .. 3) = "KBD",
                "Decode_LE_Advertising_Report BLE name + random addr + RSSI");
      end;

      --  Connection & Disconnection Complete.
      declare
         C_Evt : constant Octet_Array :=
           [Octet (Evt_Connection_Complete), 11, 0, 16#42#, 16#00#,
            1, 2, 3, 4, 5, 6, 1, 1];
         D_Evt : constant Octet_Array :=
           [Octet (Evt_Disconnection_Complete), 4, 0, 16#42#, 16#00#, 16#13#];
      begin
         HCI.Decode_Connection_Complete (C_Evt, Conn, St);
         Check (St = OK and then Conn.Handle = 16#0042# and then Conn.Encrypted,
                "Decode_Connection_Complete");
         HCI.Decode_Disconnection_Complete (D_Evt, Discon, St);
         Check (St = OK and then Discon.Handle = 16#0042# and then Discon.Reason = 16#13#,
                "Decode_Disconnection_Complete");
      end;

      --  ACL header round-trip + malformed handle rejection.
      HCI.Encode_ACL_Header
        ((Handle => 16#002A#, PB => First_Auto_Flushable, BC => Point_To_Point, Data_Length => 0),
         ACL_B, St);
      Check (St = OK, "Encode_ACL_Header");
      HCI.Decode_ACL_Header (ACL_B, ACL_H, St);
      Check (St = OK and then ACL_H.Handle = 16#002A# and then ACL_H.PB = First_Auto_Flushable,
             "Decode_ACL_Header round-trip");
      declare
         Bad_ACL : constant Octet_Array := [16#FF#, 16#0F#, 0, 0];  --  Handle 0x0FFF invalid
      begin
         HCI.Decode_ACL_Header (Bad_ACL, ACL_H, St);
         Check (St = Malformed, "Decode_ACL_Header rejects reserved handle 0x0FFF");
      end;

      --  Realtek RTL8852BE classification & btrtl fragmentation.
      Check (HCI.Classify_Realtek_USB (16#0BDA#, 16#4853#) = HCI.Realtek_RTL8852BE,
             "Classify_Realtek_USB recognizes live IdeaPad 0BDA:4853 as RTL8852BE");
      Check (HCI.Classify_Realtek_USB (16#13D3#, 16#3570#) = HCI.Realtek_RTL8852BE,
             "Classify_Realtek_USB recognizes IMC 13D3:3570 as RTL8852BE");
      Check (HCI.Classify_Realtek_USB (16#0A12#, 16#0001#) = HCI.Not_Realtek,
             "Classify_Realtek_USB classifies CSR dongle as Not_Realtek");
      Check (HCI.RTL_Fragment_Count (252) = 1 and then HCI.RTL_Fragment_Count (253) = 2,
             "RTL_Fragment_Count boundary math");

      declare
         Chunk : constant Octet_Array (1 .. 252) := [others => 16#5A#];
      begin
         HCI.Build_RTL_Download_Fragment (0, Is_Last => False, Chunk => Chunk, Packet => Pkt, Status => St);
         Check (St = OK and then Pkt.Length = 256 and then Pkt.Data (4) = 0,
                "btrtl fragment 0 has wire index 0x00");
         HCI.Build_RTL_Download_Fragment (127, Is_Last => False, Chunk => Chunk, Packet => Pkt, Status => St);
         Check (St = OK and then Pkt.Data (4) = 127,
                "btrtl fragment 127 has wire index 0x7F");
         HCI.Build_RTL_Download_Fragment (128, Is_Last => False, Chunk => Chunk, Packet => Pkt, Status => St);
         Check (St = OK and then Pkt.Data (4) = 1,
                "btrtl fragment 128 wraps to 0x01 (never 0x00)");
         HCI.Build_RTL_Download_Fragment (5, Is_Last => True, Chunk => Chunk (1 .. 10), Packet => Pkt, Status => St);
         Check (St = OK and then Pkt.Length = 14 and then Pkt.Data (4) = 16#85#,
                "btrtl final fragment sets 0x80 bit");
      end;
      declare
         ROM_Evt : constant Octet_Array := [16#0E#, 5, 1, 16#6D#, 16#FC#, 0, 2];
      begin
         HCI.Decode_RTL_ROM_Version_Complete (ROM_Evt, ROM_V, St);
         Check (St = OK and then ROM_V = 2, "Decode_RTL_ROM_Version_Complete");
      end;
   end Test_HCI_And_Realtek;

   ---------------------------------------------------------------------------
   --  3b. Realtek btrtl v2 (Real rtl8852bu_fw.bin + rtl8852bu_config.bin) & v1
   ---------------------------------------------------------------------------
   procedure Test_BTRTL_Real_Firmware is
      package SIO renames Ada.Streams.Stream_IO;
      procedure Read_File_Bytes (Path : String; Buf : out Octet_Array; Len : out Natural) is
         F : SIO.File_Type;
         S : SIO.Stream_Access;
         B : Unsigned_8;
      begin
         Len := 0;
         SIO.Open (F, SIO.In_File, Path);
         S := SIO.Stream (F);
         while not SIO.End_Of_File (F) and then Len < Buf'Length loop
            Unsigned_8'Read (S, B);
            Len := Len + 1;
            Buf (Buf'First + Len - 1) := Octet (B);
         end loop;
         SIO.Close (F);
      end Read_File_Bytes;

      FW_Buf  : Octet_Array (1 .. 140_000) := [others => 0];
      Cfg_Buf : Octet_Array (1 .. 64) := [others => 0];
      FW_Len, Cfg_Len : Natural := 0;
      Sl      : BTRTL.Patch_Slice;
      Pkt     : HCI.HCI_Command_Packet;
      Is_Last : Boolean;
      St      : Decode_Status;
   begin
      Read_File_Bytes ("../firmware/rtl_bt/rtl8852bu_fw.bin", FW_Buf, FW_Len);
      Read_File_Bytes ("../firmware/rtl_bt/rtl8852bu_config.bin", Cfg_Buf, Cfg_Len);
      Check (FW_Len = 127_301 and then Cfg_Len = 6,
             "Loaded real rtl8852bu_fw.bin (127301 B) and rtl8852bu_config.bin (6 B)");
      Check (BTRTL.Is_Valid_Config (Cfg_Buf (1 .. Cfg_Len)),
             "rtl8852bu_config.bin matches Realtek magic 0x8723AB55");

      BTRTL.Find_Patch (FW_Buf (1 .. FW_Len), ROM_Version => 1, Slice => Sl, Status => St);
      Check (St = OK and then Sl.Format = BTRTL.Format_RTBTCore_V2
             and then Sl.Matched_ROM = 1 and then Sl.Length = 67_133,
             "RTBTCore v2 extracts ROM v1 patch (67,133 bytes)");

      BTRTL.Find_Patch (FW_Buf (1 .. FW_Len), ROM_Version => 2, Slice => Sl, Status => St);
      Check (St = OK and then Sl.Format = BTRTL.Format_RTBTCore_V2
             and then Sl.Matched_ROM = 2 and then Sl.Length = 60_101,
             "RTBTCore v2 extracts ROM v2 patch (60,101 bytes)");

      declare
         Total : constant Positive := BTRTL.Total_Download_Bytes (Sl.Length, Cfg_Len);
         Count : constant Positive := BTRTL.Download_Fragment_Count (Total);
      begin
         Check (Total = 60_107 and then Count = 239,
                "ROM v2 + config = 60,107 bytes = 239 fragments");
         BTRTL.Build_Patch_Fragment
           (FW_Buf (1 .. FW_Len), Sl, Cfg_Buf (1 .. Cfg_Len), True, 0, Pkt, Is_Last, St);
         Check (St = OK and then not Is_Last and then Pkt.Length = 256 and then Pkt.Data (4) = 0,
                "btrtl frag 0 builds 256-byte 0xFC20 packet");
         BTRTL.Build_Patch_Fragment
           (FW_Buf (1 .. FW_Len), Sl, Cfg_Buf (1 .. Cfg_Len), True, 128, Pkt, Is_Last, St);
         Check (St = OK and then not Is_Last and then Pkt.Data (4) = 1,
                "btrtl frag 128 wraps to wire index 0x01");
         BTRTL.Build_Patch_Fragment
           (FW_Buf (1 .. FW_Len), Sl, Cfg_Buf (1 .. Cfg_Len), True, Count - 1, Pkt, Is_Last, St);
         Check (St = OK and then Is_Last and then (Pkt.Data (4) and 16#80#) /= 0
                and then Pkt.Data (Pkt.Length - 5) = 16#55#
                and then Pkt.Data (Pkt.Length - 4) = 16#AB#,
                "btrtl final fragment sets 0x80 and appends rtl8852bu_config.bin");
      end;

      --  Synthetic Realtech v1 EPATCH test.
      declare
         V1 : constant Octet_Array :=
           [Character'Pos ('R'), Character'Pos ('e'), Character'Pos ('a'), Character'Pos ('l'),
            Character'Pos ('t'), Character'Pos ('e'), Character'Pos ('c'), Character'Pos ('h'),
            1, 0, 0, 0,   --  fw_version
            1, 0,         --  num_patches = 1
            2, 0,         --  chip_id[0] = 2
            4, 0,         --  patch_len[0] = 4
            22, 0, 0, 0,  --  patch_offset[0] = 22
            16#DE#, 16#AD#, 16#BE#, 16#EF#];
      begin
         BTRTL.Find_Patch (V1, ROM_Version => 2, Slice => Sl, Status => St);
         Check (St = OK and then Sl.Format = BTRTL.Format_EPatch_V1
                and then Sl.Offset = 22 and then Sl.Length = 4,
                "Realtech v1 EPATCH extracts matching ROM patch");
      end;
   end Test_BTRTL_Real_Firmware;

   ---------------------------------------------------------------------------
   --  3c. Secure Simple Pairing (SSP) & secrets.svc bt/* Key Formatting
   ---------------------------------------------------------------------------
   procedure Test_SSP_And_Secrets is
      Peer : constant BD_Addr := [16#66#, 16#55#, 16#44#, 16#33#, 16#22#, 16#11#];
      Key  : constant Link_Key_Bytes :=
        [16#01#, 16#23#, 16#45#, 16#67#, 16#89#, 16#AB#, 16#CD#, 16#EF#,
         16#FE#, 16#DC#, 16#BA#, 16#98#, 16#76#, 16#54#, 16#32#, 16#10#];
      Pkt  : HCI.HCI_Command_Packet;
      Dec_Peer : BD_Addr;
      LK_Info  : HCI.Link_Key_Notification_Info;
      UC_Info  : HCI.User_Confirm_Request_Info;
      SP_Info  : HCI.Simple_Pairing_Complete_Info;
      EC_Info  : HCI.Encryption_Change_Info;
      Dec_Key  : Link_Key_Bytes;
      St       : Decode_Status;
   begin
      HCI.Build_IO_Cap_Request_Reply (Peer, IO_Display_Yes_No, Auth_General_Bonding, Pkt);
      Check (Pkt.Length = 12 and then Pkt.Data (10) = 1 and then Pkt.Data (12) = 4,
             "Build_IO_Cap_Request_Reply DisplayYesNo + General Bonding");

      HCI.Build_User_Confirm_Reply (Peer, Accept_Pair => True, Packet => Pkt);
      Check (Pkt.Length = 9 and then Pkt.Data (1) = 16#2C# and then Pkt.Data (2) = 16#04#,
             "Build_User_Confirm_Reply Accept");

      HCI.Build_Link_Key_Request_Reply (Peer, Key, Pkt);
      Check (Pkt.Length = 25 and then Pkt.Data (10) = 16#01# and then Pkt.Data (25) = 16#10#,
             "Build_Link_Key_Request_Reply packs 16-byte link key");

      HCI.Build_Set_Conn_Encryption (16#0012#, True, Pkt);
      Check (Pkt.Length = 6 and then Pkt.Data (6) = 1, "Build_Set_Conn_Encryption");

      declare
         Evt_IO : constant Octet_Array :=
           [Octet (Evt_IO_Cap_Request), 6, 16#66#, 16#55#, 16#44#, 16#33#, 16#22#, 16#11#];
         --  Passkey 123456 = 0x0001E240 LE = 40 E2 01 00
         Evt_UC : constant Octet_Array :=
           [Octet (Evt_User_Confirm_Request), 10,
            16#66#, 16#55#, 16#44#, 16#33#, 16#22#, 16#11#,
            16#40#, 16#E2#, 16#01#, 16#00#];
         Evt_SP : constant Octet_Array :=
           [Octet (Evt_Simple_Pairing_Complete), 7, 0,
            16#66#, 16#55#, 16#44#, 16#33#, 16#22#, 16#11#];
         Evt_LK : constant Octet_Array :=
           [Octet (Evt_Link_Key_Notification), 23,
            16#66#, 16#55#, 16#44#, 16#33#, 16#22#, 16#11#,
            16#01#, 16#23#, 16#45#, 16#67#, 16#89#, 16#AB#, 16#CD#, 16#EF#,
            16#FE#, 16#DC#, 16#BA#, 16#98#, 16#76#, 16#54#, 16#32#, 16#10#,
            8];  --  Key_Auth_P256
         Evt_EC : constant Octet_Array :=
           [Octet (Evt_Encryption_Change), 4, 0, 16#12#, 16#00#, 1];
      begin
         HCI.Decode_IO_Cap_Request (Evt_IO, Dec_Peer, St);
         Check (St = OK and then Dec_Peer = Peer, "Decode_IO_Cap_Request");
         HCI.Decode_User_Confirm_Request (Evt_UC, UC_Info, St);
         Check (St = OK and then UC_Info.Peer = Peer and then UC_Info.Passkey = 123_456,
                "Decode_User_Confirm_Request passkey 123456");
         HCI.Decode_Simple_Pairing_Complete (Evt_SP, SP_Info, St);
         Check (St = OK and then SP_Info.Pair_Status = HCI_Success and then SP_Info.Peer = Peer,
                "Decode_Simple_Pairing_Complete");
         HCI.Decode_Link_Key_Notification (Evt_LK, LK_Info, St);
         Check (St = OK and then LK_Info.Key = Key and then LK_Info.Key_Type = Key_Auth_P256,
                "Decode_Link_Key_Notification P-256 key");
         HCI.Decode_Encryption_Change (Evt_EC, EC_Info, St);
         Check (St = OK and then EC_Info.Handle = 16#0012# and then EC_Info.Enabled,
                "Decode_Encryption_Change");
      end;

      Check (HCI.Format_Secret_Name (Peer) = "bt/112233445566",
             "Format_Secret_Name produces bt/112233445566");
      declare
         Hex_Key : constant HCI.Link_Key_Hex_String := HCI.Encode_Link_Key_Hex (Key);
      begin
         Check (Hex_Key = "0123456789abcdeffedcba9876543210",
                "Encode_Link_Key_Hex");
         HCI.Decode_Link_Key_Hex (Hex_Key, Dec_Key, St);
         Check (St = OK and then Dec_Key = Key,
                "Decode_Link_Key_Hex round-trip");
      end;
   end Test_SSP_And_Secrets;

   ---------------------------------------------------------------------------
   --  4. L2CAP Basic Header, Signaling & Channel Table
   ---------------------------------------------------------------------------
   procedure Test_L2CAP is
      Basic_Buf : Octet_Array (1 .. 4);
      B_Hdr     : L2CAP.Basic_Header;
      Sig_Pkt   : L2CAP.Signal_Packet;
      Conn_Info : L2CAP.Conn_Response_Info;
      Cfg_Req   : L2CAP.Config_Request_Info;
      Cfg_Rsp   : L2CAP.Config_Response_Info;
      St        : Decode_Status;
      Table     : L2CAP.Channel_Table := L2CAP.Empty_Table;
      Local_CID : L2CAP_CID;
      Alloc_OK, Matched, Opened : Boolean;
   begin
      L2CAP.Encode_Basic_Header ((Payload_Length => 0, Channel_ID => CID_Signaling), Basic_Buf, St);
      Check (St = OK, "L2CAP Encode_Basic_Header");
      L2CAP.Decode_Basic_Header (Basic_Buf, B_Hdr, St);
      Check (St = OK and then B_Hdr.Channel_ID = CID_Signaling, "L2CAP Decode_Basic_Header round-trip");

      L2CAP.Open_Channel (Table, Handle => 16#0010#, PSM => PSM_AVDTP, Local_MTU => 672,
                          Local_CID => Local_CID, Allocated => Alloc_OK);
      Check (Alloc_OK and then Local_CID = Dynamic_CID'First, "L2CAP Open_Channel allocates 0x0040");

      L2CAP.Encode_Conn_Request (1, PSM_AVDTP, Dynamic_CID (Local_CID), Sig_Pkt);
      Check (Sig_Pkt.Length = 8 and then Sig_Pkt.Data (1) = 16#02#, "L2CAP Encode_Conn_Request");

      L2CAP.Encode_Conn_Response (1, 16#0045#, Local_CID, L2CAP.Conn_Success, Sig_Pkt);
      L2CAP.Decode_Conn_Response (Sig_Pkt.Data (1 .. Sig_Pkt.Length), Conn_Info, St);
      Check (St = OK and then Conn_Info.Dest_CID = 16#0045# and then Conn_Info.Result = L2CAP.Conn_Success,
             "L2CAP Conn_Response round-trip");

      L2CAP.Handle_Conn_Response (Table, 16#0010#, Conn_Info, Matched);
      Check (Matched and then Table.Channels (1).State = L2CAP.Ch_Wait_Config,
             "L2CAP transitions Wait_Connect_Rsp -> Wait_Config");

      L2CAP.Encode_Config_Request (2, Dynamic_CID (Local_CID), 895, Sig_Pkt);
      L2CAP.Decode_Config_Request (Sig_Pkt.Data (1 .. Sig_Pkt.Length), Cfg_Req, St);
      Check (St = OK and then Cfg_Req.Has_MTU and then Cfg_Req.Peer_MTU = 895,
             "L2CAP Config_Request MTU decode");

      L2CAP.Mark_Remote_Configured (Table, 16#0010#, Dynamic_CID (Local_CID), Cfg_Req.Peer_MTU, Opened);
      Check (not Opened, "L2CAP waits for both sides before Ch_Open");

      L2CAP.Encode_Config_Response (2, Dynamic_CID (Local_CID), L2CAP.Config_Success, 672, Sig_Pkt);
      L2CAP.Decode_Config_Response (Sig_Pkt.Data (1 .. Sig_Pkt.Length), Cfg_Rsp, St);
      Check (St = OK and then Cfg_Rsp.Result = L2CAP.Config_Success and then Cfg_Rsp.Peer_MTU = 672,
             "L2CAP Config_Response round-trip");

      L2CAP.Mark_Local_Configured (Table, 16#0010#, Dynamic_CID (Local_CID), Opened);
      Check (Opened and then Table.Channels (1).State = L2CAP.Ch_Open,
             "L2CAP transitions to Ch_Open once both sides configured");

      L2CAP.Close_All_For_Handle (Table, 16#0010#);
      Check (Table.Channels (1).State = L2CAP.Ch_Closed, "L2CAP Close_All_For_Handle cleans channel");
   end Test_L2CAP;

   ---------------------------------------------------------------------------
   --  5. SDP Service Discovery (A2DP Sink 0x110B & HID 0x1124)
   ---------------------------------------------------------------------------
   procedure Test_SDP is
      Req : SDP.SDP_Request_Packet;
      Res : SDP.Service_Discovery_Result;
      St  : Decode_Status;
      --  Synthetic SDP ServiceSearchAttributeResponse (PDU 0x07) advertising
      --  A2DP Audio Sink (0x110B) on L2CAP PSM 0x0019 (AVDTP) with profile v0x0103:
      A2DP_Rsp : constant Octet_Array :=
        [16#07#, 16#00#, 16#01#, 16#00#, 26,   --  PDU=0x07, Tx=1, ParamLen=26
         16#00#, 23,                           --  AttributeListsByteCount=23
         16#35#, 21,                           --  Outer Seq (21 B)
           16#35#, 19,                         --  Record Seq (19 B)
             16#35#, 6,                        --  ProtocolDescriptorList (8 B):
               16#19#, 16#01#, 16#00#,         --    UUID_L2CAP (0x0100)
               16#09#, 16#00#, 16#19#,         --    Uint16 PSM_AVDTP (0x0019)
             16#35#, 6,                        --  BluetoothProfileDescriptorList (8 B):
               16#19#, 16#11#, 16#0B#,         --    UUID_Audio_Sink (0x110B)
               16#09#, 16#01#, 16#03#,         --    Version 1.3 (0x0103)
             16#09#, 16#00#, 16#01#,           --  Extra attr (3 B)
         16#00#];                              --  ContinuationState = 0
      HID_Rsp : constant Octet_Array :=
        [16#07#, 16#00#, 16#02#, 16#00#, 23,   --  PDU=0x07, Tx=2, ParamLen=23
         16#00#, 20,                           --  AttributeListsByteCount=20
         16#35#, 18,                           --  Outer Seq (18 B)
           16#35#, 16,                         --  Record Seq (16 B)
             16#35#, 6,                        --  ProtocolDescriptorList:
               16#19#, 16#01#, 16#00#,         --    UUID_L2CAP (0x0100)
               16#09#, 16#00#, 16#11#,         --    Uint16 PSM_HID_Control (0x0011)
             16#35#, 6,                        --  BluetoothProfileDescriptorList:
               16#19#, 16#11#, 16#24#,         --    UUID_HID (0x1124)
               16#09#, 16#01#, 16#01#,         --    Version 1.1 (0x0101)
         16#00#];
   begin
      SDP.Build_Search_Attr_Request (1, UUID_Audio_Sink, 256, Req);
      Check (Req.Length = 25 and then Req.Data (1) = 16#06#
             and then Req.Data (9) = 16#11# and then Req.Data (10) = 16#0B#,
             "SDP Build_Search_Attr_Request encodes Audio Sink 0x110B");

      SDP.Parse_Search_Attr_Response (A2DP_Rsp, UUID_Audio_Sink, Res, St);
      Check (St = OK and then Res.Found_Service_UUID and then Res.Found_L2CAP_PSM
             and then Res.PSM = PSM_AVDTP and then Res.Has_Version
             and then Res.Profile_Version = 16#0103#,
             "SDP extracts A2DP Sink PSM 0x0019 + v1.3");

      SDP.Parse_Search_Attr_Response (HID_Rsp, UUID_HID, Res, St);
      Check (St = OK and then Res.Found_Service_UUID and then Res.Found_L2CAP_PSM
             and then Res.PSM = PSM_HID_Control and then Res.Profile_Version = 16#0101#,
             "SDP extracts HID Control PSM 0x0011 + v1.1");
   end Test_SDP;

   ---------------------------------------------------------------------------
   --  6. AVDTP 1.3 Signaling & A2DP SBC Codec / CRC-8
   ---------------------------------------------------------------------------
   procedure Test_AVDTP_And_SBC is
      Sig     : AVDTP.AVDTP_Signal_Packet;
      Disc    : AVDTP.Discover_Result;
      Caps    : AVDTP.SBC_Capabilities;
      SBC_Hdr : AVDTP.SBC_Frame_Header;
      RTP_Buf : Octet_Array (1 .. AVDTP.RTP_SBC_Header_Bytes);
      SBC_Buf : Octet_Array (1 .. 256);
      FLen, Dec_Len : Natural;
      St      : Decode_Status;
   begin
      AVDTP.Build_Discover_Cmd (3, Sig);
      Check (Sig.Length = 2 and then Sig.Data (1) = 16#30# and then Sig.Data (2) = 16#01#,
             "AVDTP Build_Discover_Cmd");

      declare
         --  Discover Accept response: Tx=3, Single, Accept (0x32), Signal=Discover (0x01),
         --  SEP 1: SEID=1 (0x04), Audio Sink (0x08).
         Disc_Rsp : constant Octet_Array := [16#32#, 16#01#, 16#04#, 16#08#];
      begin
         AVDTP.Decode_Discover_Response (Disc_Rsp, Disc, St);
         Check (St = OK and then Disc.Count = 1 and then Disc.SEPs (1).SEID = 1
                and then Disc.SEPs (1).Media_Type = AVDTP.Media_Audio
                and then Disc.SEPs (1).TSEP = AVDTP.TSEP_Sink,
                "AVDTP Decode_Discover_Response finds Audio Sink SEID=1");
      end;

      declare
         --  Get_Capabilities Accept with Media Transport (0x01,0) + SBC Codec (0x07,6).
         Caps_Rsp : constant Octet_Array :=
           [16#42#, 16#02#, 16#01#, 16#00#,
            16#07#, 16#06#, 16#00#, 16#00#, 16#33#, 16#15#, 2, 53];
      begin
         AVDTP.Decode_SBC_Capabilities (Caps_Rsp, Caps, St);
         Check (St = OK and then Caps.Has_SBC and then Caps.Supports_48k
                and then Caps.Supports_Joint and then Caps.Max_Bitpool = 53,
                "AVDTP Decode_SBC_Capabilities");
      end;

      AVDTP.Build_SBC_Set_Configuration (5, 1, 1, AVDTP.Default_SBC_48k_Config, Sig);
      Check (Sig.Length = 14 and then Sig.Data (2) = 16#03# and then Sig.Data (14) = 53,
             "AVDTP Build_SBC_Set_Configuration");

      --  A2DP §12.9 frame length: 48 kHz Joint Stereo 16 blocks 8 subbands bitpool 53 => 119 B!
      Check (AVDTP.SBC_Frame_Length (SBC_Joint_Stereo, Blocks_16, Subbands_8, 53) = 119,
             "SBC_Frame_Length Joint Stereo 16blk 8sub bp53 = 119 bytes");
      Check (AVDTP.SBC_Frame_Length (SBC_Mono, Blocks_16, Subbands_8, 32) = 72,
             "SBC_Frame_Length Mono 16blk 8sub bp32 = 72 bytes");

      --  SBC encode + decode round-trip with real fixed-point filterbank,
      --  quantization, bit-packing, and bit-accurate CRC-8 verification.
      declare
         Tone_L, Tone_R : AVDTP.PCM_Frame_128;
         Non_Zero_Payload : Boolean := False;
      begin
         for I in Tone_L'Range loop
            Tone_L (I) := (if (I / 8) mod 2 = 0 then 12_000 else -12_000);
            Tone_R (I) := (if (I / 16) mod 2 = 0 then 8_000 else -8_000);
         end loop;
         AVDTP.Encode_SBC_Frame
           (AVDTP.Default_SBC_48k_Config, 53, Tone_L, Tone_R, SBC_Buf, FLen, St);
         Check (St = OK and then FLen = 119 and then SBC_Buf (1) = AVDTP.SBC_Syncword,
                "Encode_SBC_Frame produces 119-byte 0x9C frame");
         for I in 14 .. FLen loop
            if SBC_Buf (I) /= 0 then
               Non_Zero_Payload := True;
            end if;
         end loop;
         Check (Non_Zero_Payload, "Fixed-point SBC encoder emits quantized audio payload");
      end;
      AVDTP.Decode_SBC_Frame_Header (SBC_Buf (1 .. FLen), SBC_Hdr, Dec_Len, St);
      Check (St = OK and then Dec_Len = 119 and then SBC_Hdr.Bitpool = 53
             and then SBC_Hdr.Sample_Rate = Rate_48000,
             "Decode_SBC_Frame_Header verifies CRC-8 and header fields");

      --  Corrupt one scale-factor bit and ensure CRC-8 rejects the frame!
      SBC_Buf (6) := SBC_Buf (6) xor 16#01#;
      AVDTP.Decode_SBC_Frame_Header (SBC_Buf (1 .. FLen), SBC_Hdr, Dec_Len, St);
      Check (St = Malformed, "Decode_SBC_Frame_Header rejects corrupted CRC-8");

      AVDTP.Encode_RTP_SBC_Header (16#0102#, 16#0001_0000#, 16#1234_5678#, 5, RTP_Buf, St);
      Check (St = OK and then RTP_Buf (1) = 16#80# and then RTP_Buf (13) = 5,
             "Encode_RTP_SBC_Header");
   end Test_AVDTP_And_SBC;

   ---------------------------------------------------------------------------
   --  7. Bluetooth HIDP 1.1 & Boot Keyboard / Boot Mouse Decoders
   ---------------------------------------------------------------------------
   procedure Test_HID is
      Hdr      : constant HID.HIDP_Header := HID.Decode_HIDP_Header (HID.Build_Set_Protocol (HID.Boot_Protocol));
      Kbd_Rep  : HID.Boot_Keyboard_Report;
      Mouse_R  : HID.Boot_Mouse_Report;
      Tracker  : HID.Keyboard_Tracker;
      Diff     : HID.Keyboard_Diff;
      St       : Decode_Status;
      --  HIDP DATA|INPUT (0xA1) + Report ID 0x01 + Left Shift (0x02) + 'A' (0x04)
      Kbd_Pkt  : constant Octet_Array := [16#A1#, 16#01#, 16#02#, 0, 16#04#, 0, 0, 0, 0, 0];
      Kbd_Up   : constant Octet_Array := [16#A1#, 16#01#, 16#00#, 0, 16#00#, 0, 0, 0, 0, 0];
      --  HIDP DATA|INPUT (0xA1) + Left Click (0x01), dx=+10, dy=-5 (0xFB), wheel=+1
      Mouse_P  : constant Octet_Array := [16#A1#, 16#01#, 10, 16#FB#, 1];
   begin
      Check (Hdr.Tx_Type = HID.Tx_Set_Protocol and then Hdr.Parameter = 0,
             "HIDP Set_Protocol(Boot) round-trip");

      HID.Decode_Boot_Keyboard (Kbd_Pkt, Kbd_Rep, St);
      Check (St = OK and then Kbd_Rep.Modifiers = 16#02# and then Kbd_Rep.Keys (1) = 16#04#,
             "Decode_Boot_Keyboard HIDP 0xA1 + Report ID 0x01");

      HID.Diff_Keyboard (Tracker, Kbd_Rep, Diff);
      Check (Diff.Count = 2 and then Diff.Events (1).Usage = 225 and then not Diff.Events (1).Released
             and then Diff.Events (2).Usage = 16#04# and then not Diff.Events (2).Released,
             "Keyboard_Tracker detects Shift + 'A' press");

      HID.Decode_Boot_Keyboard (Kbd_Up, Kbd_Rep, St);
      HID.Diff_Keyboard (Tracker, Kbd_Rep, Diff);
      Check (Diff.Count = 2 and then Diff.Events (1).Released and then Diff.Events (2).Released,
             "Keyboard_Tracker detects Shift + 'A' release");

      HID.Decode_Boot_Mouse (Mouse_P, Mouse_R, St);
      Check (St = OK and then Mouse_R.Buttons = 1 and then Mouse_R.Delta_X = 10
             and then Mouse_R.Delta_Y = -5 and then Mouse_R.Has_Wheel and then Mouse_R.Wheel = 1,
             "Decode_Boot_Mouse HIDP 0xA1 buttons + signed deltas + wheel");
   end Test_HID;

   ---------------------------------------------------------------------------
   --  8. BLE Advertisements (Battery, AirPods, BTHome, Ruuvi, AirTag, HOGP)
   --     & ATT / GATT Client (Battery 0x2A19, CCCD 0x2902, Notifications, LE)
   ---------------------------------------------------------------------------
   procedure Test_BLE_And_GATT is
      Adv  : BLE.Parsed_Adv_Data;
      Pkt  : GATT.ATT_Packet;
      RBT  : GATT.Read_By_Type_List;
      Decl : GATT.GATT_Char_Decl;
      Is16 : Boolean;
      FI   : GATT.Find_Info_List;
      Note : GATT.ATT_Notification;
      Batt : Optional_Battery;
      LE_C : HCI.LE_Connection_Info;
      Cmd  : HCI.HCI_Command_Packet;
      St   : Decode_Status;

      --  1) BLE Mouse advertising Appearance 0x03C2 + HID (0x1812) + BAS (0x180F) + 84% battery
      Mouse_Adv : constant Octet_Array :=
        [3, 16#19#, 16#C2#, 16#03#,                       --  Appearance = Mouse
         5, 16#03#, 16#12#, 16#18#, 16#0F#, 16#18#,       --  UUID16: HID + Battery
         4, 16#16#, 16#0F#, 16#18#, 84,                   --  Service Data 0x180F: 84%
         9, 16#09#, Character'Pos ('M'), Character'Pos ('X'), Character'Pos (' '),
         Character'Pos ('M'), Character'Pos ('o'), Character'Pos ('u'),
         Character'Pos ('s'), Character'Pos ('e')];

      --  2) Apple Continuity Proximity Pairing (AirPods): Left=90%, Right=80%, Case=60%
      --     Status bit 5 clear (0x03, OpenPods flip=true): Hi_Nib=Left(9), Lo_Nib=Right(8), Case_Lo=6.
      AirPods_Adv : constant Octet_Array :=
        [13, 16#FF#, 16#4C#, 16#00#,
         16#07#, 16#19#, 16#01#, 16#0E#, 16#20#, 16#03#, 16#98#, 16#06#, 16#00#, 16#00#];

      --  2b) Live AirPods Pro 2 USB-C (model 0x2024): L=100%, R=100%, Case=closed(0xF)
      AirPods_Pro2_Adv : constant Octet_Array :=
        [13, 16#FF#, 16#4C#, 16#00#,
         16#07#, 16#19#, 16#01#, 16#24#, 16#20#, 16#03#, 16#AA#, 16#8F#, 16#00#, 16#00#];

      --  2c) Live AirPods Pro 2 non-0x01 subtype (0x07): must NOT decode bogus 40% battery
      AirPods_Subtype07_Adv : constant Octet_Array :=
        [13, 16#FF#, 16#4C#, 16#00#,
         16#07#, 16#19#, 16#07#, 16#24#, 16#20#, 16#35#, 16#E4#, 16#E4#, 16#00#, 16#00#];

      --  3) Apple Find My / AirTag beacon (0x004C, msg type 0x12)
      AirTag_Adv : constant Octet_Array :=
        [6, 16#FF#, 16#4C#, 16#00#, 16#12#, 16#19#, 16#10#];

      --  4) BTHome v2 sensor (0xFCD2): version 2 unencrypted (0x40),
      --     Batt=92% (0x01,92), Temp=+23.45 C (0x02, 0x29,0x09), Hum=51.20% (0x03, 0x00,0x14)
      BTHome_Adv : constant Octet_Array :=
        [12, 16#16#, 16#D2#, 16#FC#, 16#40#,
         16#01#, 92,
         16#02#, 16#29#, 16#09#,
         16#03#, 16#00#, 16#14#];

      --  5) RuuviTag Data Format 5 (0x0499): Temp=+24.00C (4800=0x12C0),
      --     Hum=50.00% (20000=0x4E20), Power=2.800V -> (2800-1600)=1200 << 5 = 0x9600
      Ruuvi_Adv : constant Octet_Array :=
        [18, 16#FF#, 16#99#, 16#04#,
         16#05#, 16#12#, 16#C0#, 16#4E#, 16#20#,
         0, 0, 0, 0, 0, 0, 0, 0,
         16#96#, 16#00#];
   begin
      BLE.Parse_Advertising_Data (Mouse_Adv, Adv);
      Check (Adv.Category = BLE_Cat_Mouse and then Adv.Has_HID_Service
             and then Adv.Has_Battery_Service and then Adv.Battery.Known
             and then Adv.Battery.Percent = 84
             and then Adv.Name.Length = 8 and then Adv.Name.Text (1 .. 8) = "MX Mouse",
             "BLE parses Mouse Appearance + HID/BAS UUIDs + 84% battery + name");

      BLE.Parse_Advertising_Data (AirPods_Adv, Adv);
      Check (Adv.Category = BLE_Cat_Audio and then Adv.Left_Battery.Known
             and then Adv.Left_Battery.Percent = 90 and then Adv.Right_Battery.Known
             and then Adv.Right_Battery.Percent = 80 and then Adv.Case_Battery.Known
             and then Adv.Case_Battery.Percent = 60 and then Adv.Battery.Known
             and then Adv.Battery.Percent = 80,
             "BLE parses Apple Continuity AirPods Left=90% Right=80% Case=60%");

      BLE.Parse_Advertising_Data (AirPods_Pro2_Adv, Adv);
      Check (Adv.Category = BLE_Cat_Audio and then Adv.Left_Battery.Known
             and then Adv.Left_Battery.Percent = 100 and then Adv.Right_Battery.Known
             and then Adv.Right_Battery.Percent = 100 and then not Adv.Case_Battery.Known
             and then Adv.Battery.Known and then Adv.Battery.Percent = 100,
             "BLE parses live AirPods Pro 2 USB-C L=100% R=100% Case=closed");

      BLE.Parse_Advertising_Data (AirPods_Subtype07_Adv, Adv);
      Check (not Adv.Left_Battery.Known and then not Adv.Right_Battery.Known
             and then not Adv.Case_Battery.Known and then not Adv.Battery.Known,
             "BLE ignores Apple 0x07 non-0x01 subtype instead of decoding bogus 40%");

      BLE.Parse_Advertising_Data (AirTag_Adv, Adv);
      Check (Adv.Is_Tracker and then Adv.Category = BLE_Cat_Tracker,
             "BLE identifies Apple Find My / AirTag tracker beacon");

      BLE.Parse_Advertising_Data (BTHome_Adv, Adv);
      Check (Adv.Is_Sensor and then Adv.Category = BLE_Cat_Sensor
             and then Adv.Battery.Known and then Adv.Battery.Percent = 92
             and then Adv.Has_Temperature and then Adv.Temperature = 2_345
             and then Adv.Has_Humidity and then Adv.Humidity = 5_120,
             "BLE parses BTHome v2 sensor (92% batt, 23.45 C, 51.20% RH)");

      BLE.Parse_Advertising_Data (Ruuvi_Adv, Adv);
      Check (Adv.Is_Sensor and then Adv.Has_Temperature and then Adv.Temperature = 2_400
             and then Adv.Has_Humidity and then Adv.Humidity = 5_000
             and then Adv.Battery.Known and then Adv.Battery.Percent = 80,
             "BLE parses RuuviTag v5 sensor (24.00 C, 50.00% RH, 2.80V -> 80%)");

      --  ATT / GATT Battery Level (0x2A19) Read_By_Type round-trip
      GATT.Build_Read_By_Type_Req (16#0001#, 16#FFFF#, UUID_Char_Battery_Lvl, Pkt);
      Check (Pkt.Length = 7 and then Pkt.Data (1) = GATT.ATT_Op_Read_By_Type_Req
             and then Pkt.Data (6) = 16#19# and then Pkt.Data (7) = 16#2A#,
             "GATT Build_Read_By_Type_Req for Battery Level 0x2A19");

      --  Read_By_Type_Rsp: pair_len=3, handle=0x001B, value=73%
      GATT.Decode_Read_By_Type_Rsp ([16#09#, 3, 16#1B#, 16#00#, 73], RBT, St);
      Check (St = OK and then RBT.Count = 1 and then RBT.Entries (1).Handle = 16#001B#
             and then RBT.Entries (1).Value_Len = 1
             and then GATT.Decode_Battery_Octet (RBT.Entries (1).Value (1)) = (True, 73),
             "GATT Decode_Read_By_Type_Rsp extracts Battery Level 73% at handle 0x001B");

      --  Characteristic Declaration (0x2803): Notify(0x10), ValHandle=0x0025, UUID=0x2A4D (HID Report)
      GATT.Decode_Read_By_Type_Rsp
        ([16#09#, 7, 16#24#, 16#00#, 16#10#, 16#25#, 16#00#, 16#4D#, 16#2A#], RBT, St);
      GATT.Decode_Char_Declaration_16 (RBT.Entries (1), Decl, Is16);
      Check (St = OK and then Is16 and then Decl.Value_Handle = 16#0025#
             and then Decl.UUID16 = UUID_Char_HID_Report,
             "GATT Decode_Char_Declaration_16 finds HOGP HID Report 0x2A4D");

      --  Find_Info_Rsp (format=1 16-bit UUID): Handle 0x001C -> CCCD 0x2902
      GATT.Decode_Find_Info_Rsp ([16#05#, 1, 16#1C#, 16#00#, 16#02#, 16#29#], FI, St);
      Check (St = OK and then FI.Count = 1 and then FI.Pairs (1).Handle = 16#001C#
             and then FI.Pairs (1).UUID16 = UUID_CCCD,
             "GATT Decode_Find_Info_Rsp locates CCCD 0x2902");

      GATT.Build_Write_CCCD_Req (16#001C#, Notify => True, Packet => Pkt);
      Check (Pkt.Length = 5 and then Pkt.Data (1) = GATT.ATT_Op_Write_Req
             and then Pkt.Data (4) = 16#01# and then Pkt.Data (5) = 16#00#,
             "GATT Build_Write_CCCD_Req enables notifications");

      --  Handle Value Notification (0x1B): handle=0x001B, battery=71%
      GATT.Decode_Notification ([16#1B#, 16#1B#, 16#00#, 71], Note, St);
      Check (St = OK and then Note.Handle = 16#001B# and then Note.Length = 1
             and then GATT.Decode_Battery_Octet (Note.Data (1)) = (True, 71),
             "GATT Decode_Notification parses live Battery 71% push");

      GATT.Decode_Battery_Read_Rsp ([16#0B#, 65], Batt, St);
      Check (St = OK and then Batt = (True, 65), "GATT Decode_Battery_Read_Rsp = 65%");

      --  HCI LE Create Connection + LE Connection Complete (subevent 0x01)
      HCI.Build_LE_Create_Connection ([1, 2, 3, 4, 5, 6], Random_Address, Cmd);
      Check (Cmd.Length = 28 and then Cmd.Data (9) = 16#01#,
             "HCI Build_LE_Create_Connection encodes Random peer address");

      HCI.Decode_LE_Connection_Complete
        ([16#3E#, 19, 16#01#, 0, 16#42#, 16#00#, 0, 1,
          16#11#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#,
          24, 0, 0, 0, 16#90#, 16#01#, 0],
         LE_C, St);
      Check (St = OK and then LE_C.Link_Status = HCI_Success
             and then LE_C.Handle = 16#0042# and then LE_C.Peer_Type = Random_Address
             and then LE_C.Peer (0) = 16#11# and then LE_C.Peer (5) = 16#66#,
             "HCI Decode_LE_Connection_Complete parses handle 0x0042");

      --  Wire packing round-trip for Battery & BLE Category in Op_Get_Device w2
      declare
         W2 : constant Unsigned_64 :=
           Proto.Pack_Profile_Meta (Profile_LE_HOGP, 16#0042#, 8, (True, 84), BLE_Cat_Mouse);
      begin
         Check (Proto.Battery_Of (W2) = (True, 84)
                and then Proto.BLE_Category_Of (W2) = BLE_Cat_Mouse,
                "Bluetooth_Protocol Pack_Profile_Meta round-trips Battery & BLE_Category");
      end;

      --  Aranet4 (SAF Tehnika 0x0702) Smart Home Integration 22-byte broadcast:
      --  CO2=742 ppm (0x02E6), Temp=22.40 C (raw=448=0x01C0), Pressure=1013.2 hPa (0x2794),
      --  Humidity=48%, Battery=88%, Status=1 (Green), Interval=300s, Age=42s
      declare
         Aranet4_Adv : constant Octet_Array :=
           [16#03#, 16#03#, 16#E0#, 16#FC#,
            16#19#, 16#FF#, 16#02#, 16#07#,
            16#21#, 16#00#, 16#04#, 16#01#, 0, 0, 0, 0,
            16#E6#, 16#02#, 16#C0#, 16#01#, 16#94#, 16#27#,
            48, 88, 1, 16#2C#, 16#01#, 42, 0, 7];
         Air_W : Unsigned_64;
      begin
         BLE.Parse_Advertising_Data (Aranet4_Adv, Adv);
         Check (Adv.Is_Sensor and then Adv.Category = BLE_Cat_Sensor
                and then Adv.Has_CO2 and then Adv.CO2 = 742
                and then Adv.Has_Temperature and then Adv.Temperature = 2_240
                and then Adv.Has_Pressure and then Adv.Pressure = 10_132
                and then Adv.Has_Humidity and then Adv.Humidity = 4_800
                and then Adv.Battery = (True, 88)
                and then Adv.Air_Quality = AQ_Green
                and then Adv.Age_Seconds = 42,
                "BLE Parse_Advertising_Data decodes Aranet4 CO2/Temp/Pressure/Hum/Batt/AQ");
         Air_W := Proto.Pack_Air_Telemetry
           (Adv.Has_CO2, Adv.CO2, Adv.Has_Pressure, Adv.Pressure,
            Adv.Air_Quality, Adv.Age_Seconds);
         Check (Proto.Has_CO2_Of (Air_W) and then Proto.CO2_Of (Air_W) = 742
                and then Proto.Has_Pressure_Of (Air_W) and then Proto.Pressure_Of (Air_W) = 10_132
                and then Proto.Air_Quality_Of (Air_W) = AQ_Green
                and then Proto.Age_Seconds_Of (Air_W) = 42,
                "Bluetooth_Protocol Pack_Air_Telemetry round-trips Aranet4 air data");
         Check (Adv.Has_Mfg_Data and then Adv.Mfg_Company = BLE.Company_SAF_Tehnika
                and then Adv.Mfg_Len = 22
                and then Adv.Mfg_Data (9) = 16#E6# and then Adv.Mfg_Data (10) = 16#02#,
                "BLE Parse_Advertising_Data captures raw 22-byte Aranet4 Mfg_Data for CCL");
         declare
            Hdr : constant Unsigned_64 :=
              Proto.Pack_Mfg_Header (Adv.Has_Mfg_Data, Adv.Mfg_Company, Adv.Mfg_Len);
            W2  : constant Unsigned_64 := Proto.Pack_Mfg_Octets (Adv.Mfg_Data, 9);
         begin
            Check (Proto.Has_Mfg_Of (Hdr) and then Proto.Mfg_Company_Of (Hdr) = 16#0702#
                   and then Proto.Mfg_Length_Of (Hdr) = 22
                   and then Proto.Mfg_Octet_Of (W2, 0) = 16#E6#
                   and then Proto.Mfg_Octet_Of (W2, 1) = 16#02#,
                   "Bluetooth_Protocol Pack_Mfg_Octets round-trips raw beacon bytes");
         end;
      end;

      --  Aranet2 (SAF Tehnika 0x0702, device type 0x01) Temp=21.50 C (raw=430=0x01AE),
      --  Humidity=53.4% (raw=534=0x0216), Battery=91%, Age=15s
      declare
         Aranet2_Adv : constant Octet_Array :=
           [16#1B#, 16#FF#, 16#02#, 16#07#,
            16#01#, 16#21#, 16#00#, 16#02#, 16#01#, 0, 0, 0,
            16#FF#, 16#FF#, 16#AE#, 16#01#, 16#FF#, 16#FF#, 16#16#, 16#02#,
            91, 1, 16#2C#, 16#01#, 15, 0, 0, 0];
      begin
         BLE.Parse_Advertising_Data (Aranet2_Adv, Adv);
         Check (Adv.Is_Sensor and then Adv.Category = BLE_Cat_Sensor
                and then not Adv.Has_CO2
                and then Adv.Has_Temperature and then Adv.Temperature = 2_150
                and then Adv.Has_Humidity and then Adv.Humidity = 5_340
                and then Adv.Battery = (True, 91)
                and then Adv.Age_Seconds = 15,
                "BLE Parse_Advertising_Data decodes Aranet2 Temp/Humidity/Battery");
      end;

      --  BTHome v2 CO2 (0x12) + Pressure (0x04): CO2=920 ppm, Pressure=1008.50 hPa
      declare
         BTH_CO2 : constant Octet_Array :=
           [16#0B#, 16#16#, 16#D2#, 16#FC#, 16#40#,
            16#04#, 16#F2#, 16#89#, 16#01#,
            16#12#, 16#98#, 16#03#];
      begin
         BLE.Parse_Advertising_Data (BTH_CO2, Adv);
         Check (Adv.Has_CO2 and then Adv.CO2 = 920
                and then Adv.Has_Pressure and then Adv.Pressure = 10_085,
                "BLE Parse_Advertising_Data decodes BTHome v2 CO2 & Pressure");
      end;
   end Test_BLE_And_GATT;

   procedure Test_HFP_And_RPA is
      Pkt  : HFP.RFCOMM_Packet;
      Frm  : HFP.Decoded_RFCOMM_Frame;
      Resp : HFP.AT_Response;
      St   : Decode_Status;
      SDP_Res : SDP.Service_Discovery_Result;
      --  Official Bluetooth Core Spec Vol 3 Part H Appendix D.7 KAT:
      --  IRK (MSB..LSB) = ec0234a357c8ad05341010a60a397d9b -> wire LE reversed.
      KAT_IRK : constant IRK_Bytes :=
        [1 => 16#9B#, 2 => 16#7D#, 3 => 16#39#, 4 => 16#0A#,
         5 => 16#A6#, 6 => 16#10#, 7 => 16#10#, 8 => 16#34#,
         9 => 16#05#, 10 => 16#AD#, 11 => 16#C8#, 12 => 16#57#,
         13 => 16#A3#, 14 => 16#34#, 15 => 16#02#, 16 => 16#EC#];
      KAT_RPA : constant BD_Addr :=
        [0 => 16#AA#, 1 => 16#FB#, 2 => 16#0D#, 3 => 16#94#, 4 => 16#81#, 5 => 16#70#];
      Bad_RPA : constant BD_Addr :=
        [0 => 16#AB#, 1 => 16#FB#, 2 => 16#0D#, 3 => 16#94#, 4 => 16#81#, 5 => 16#70#];
      Non_RPA : constant BD_Addr :=
        [0 => 16#AA#, 1 => 16#FB#, 2 => 16#0D#, 3 => 16#94#, 4 => 16#81#, 5 => 16#C0#];
      SMP_Pkt : RPA.SMP_Packet;
      Dec_IRK : IRK_Bytes;
      Dec_AT  : BD_Addr_Type;
      Dec_IA  : BD_Addr;
   begin
      --  SDP RFCOMM server channel extraction (UUID_RFCOMM 0x0003 -> uint8 ch=3)
      declare
         HFP_Attr : constant Octet_Array :=
           [16#35#, 12,
            16#19#, 16#11#, 16#1E#,
            16#35#, 7,
            16#19#, 16#00#, 16#03#,
            16#08#, 3,
            16#09#, 16#01#, 16#07#];
      begin
         SDP.Scan_Attribute_List (HFP_Attr, UUID_HFP_Handsfree, SDP_Res, St);
         Check (St = OK and then SDP_Res.Found_Service_UUID
                and then SDP_Res.Found_RFCOMM_Channel
                and then SDP_Res.RFCOMM_Channel = 3,
                "SDP Scan_Attribute_List extracts HFP RFCOMM channel 3");
      end;

      --  RFCOMM SABM / UA / PN / MSC / UIH round-trip + FCS verification
      HFP.Build_SABM (DLCI_Control, Initiator => True, Packet => Pkt);
      HFP.Decode_Frame (Pkt.Data (1 .. Pkt.Length), Frm, St);
      Check (St = OK and then Frm.DLCI = DLCI_Control and then Frm.Control = HFP.Ctrl_SABM,
             "HFP RFCOMM Build_SABM / Decode_Frame verifies FCS");

      Pkt.Data (4) := Pkt.Data (4) xor 16#01#;
      HFP.Decode_Frame (Pkt.Data (1 .. Pkt.Length), Frm, St);
      Check (St = Malformed, "HFP RFCOMM rejects corrupted FCS");

      HFP.Build_UIH_Text (6, Initiator => True, Text => "AT+IPHONEACCEV=2,1,7,2,0", Packet => Pkt);
      HFP.Decode_Frame (Pkt.Data (1 .. Pkt.Length), Frm, St);
      Check (St = OK and then Frm.DLCI = 6 and then Frm.Control = HFP.Ctrl_UIH
             and then Frm.Info_Len = 24,
             "HFP RFCOMM UIH AT command round-trips cleanly");

      --  Apple AirPods / Beats AT+XAPL and AT+IPHONEACCEV battery extraction
      HFP.Handle_AT_Payload (Frm.Info (1 .. Frm.Info_Len), Resp);
      Check (Resp.Has_Reply and then Resp.Battery = (True, 80),
             "HFP Handle_AT_Payload extracts 80% from AT+IPHONEACCEV=2,1,7,2,0");

      declare
         XAPL_Str : constant String := "AT+XAPL=004C-200E-0100,7";
         XAPL_Buf : Octet_Array (1 .. XAPL_Str'Length);
      begin
         for I in XAPL_Str'Range loop
            XAPL_Buf (I) := Octet (Character'Pos (XAPL_Str (I)));
         end loop;
         HFP.Handle_AT_Payload (XAPL_Buf, Resp);
         Check (Resp.Apple_Acc_Req and then Resp.Has_Reply
                and then Resp.Reply_Len >= 16,
                "HFP Handle_AT_Payload responds +XAPL=iPhone,7 to AirPods AT+XAPL");
      end;

      --  Bluetooth HFP 1.7 HF Indicator 2: AT+BIEV=2,63
      declare
         BIEV_Str : constant String := "AT+BIEV=2,63";
         BIEV_Buf : Octet_Array (1 .. BIEV_Str'Length);
      begin
         for I in BIEV_Str'Range loop
            BIEV_Buf (I) := Octet (Character'Pos (BIEV_Str (I)));
         end loop;
         HFP.Handle_AT_Payload (BIEV_Buf, Resp);
         Check (Resp.Has_Reply and then Resp.Battery = (True, 63),
                "HFP Handle_AT_Payload extracts exact 63% from AT+BIEV=2,63");
      end;

      --  Plantronics / Jabra: AT+XEVENT=BATTERY,4,5,0,0 -> 80%
      declare
         XEV_Str : constant String := "AT+XEVENT=BATTERY,4,5,0,0";
         XEV_Buf : Octet_Array (1 .. XEV_Str'Length);
      begin
         for I in XEV_Str'Range loop
            XEV_Buf (I) := Octet (Character'Pos (XEV_Str (I)));
         end loop;
         HFP.Handle_AT_Payload (XEV_Buf, Resp);
         Check (Resp.Has_Reply and then Resp.Battery = (True, 80),
                "HFP Handle_AT_Payload extracts 80% from AT+XEVENT=BATTERY,4,5");
      end;

      --  Bluetooth Core Spec Vol 3 Part H Appendix D.7 FIPS AES-128 RPA KAT
      Check (RPA.Is_RPA (KAT_RPA) and then not RPA.Is_RPA (Non_RPA),
             "RPA Is_RPA distinguishes 0b01 RPA tag from static random");
      Check (RPA.Resolve_RPA (KAT_IRK, KAT_RPA),
             "RPA Resolve_RPA passes Bluetooth Core Spec Appendix D.7 FIPS AES-128 KAT");
      Check (not RPA.Resolve_RPA (KAT_IRK, Bad_RPA),
             "RPA Resolve_RPA rejects 1-bit altered hash");

      --  SMP Pairing Request, Identity Info (0x08), Identity Address (0x09) & IRK hex
      RPA.Build_SMP_Pairing_Request (SMP_Pkt);
      Check (SMP_Pkt.Length = 7 and then SMP_Pkt.Data (1) = RPA.SMP_Pairing_Request
             and then SMP_Pkt.Data (7) = 16#03#,
             "RPA Build_SMP_Pairing_Request requests responder EncKey+IdKey");

      declare
         ID_PDU : Octet_Array (1 .. 17) := [1 => RPA.SMP_Identity_Info, others => 0];
         IA_PDU : constant Octet_Array (1 .. 8) :=
           [RPA.SMP_Identity_Addr_Info, 0, 16#11#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#];
      begin
         for I in IRK_Index loop
            ID_PDU (1 + Natural (I)) := KAT_IRK (I);
         end loop;
         RPA.Decode_SMP_Identity_Info (ID_PDU, Dec_IRK, St);
         Check (St = OK and then Dec_IRK = KAT_IRK,
                "RPA Decode_SMP_Identity_Info extracts 128-bit IRK");
         RPA.Decode_SMP_Identity_Addr (IA_PDU, Dec_AT, Dec_IA, St);
         Check (St = OK and then Dec_AT = Public_Address and then Dec_IA (5) = 16#66#,
                "RPA Decode_SMP_Identity_Addr extracts public identity BD_ADDR");
         Check (RPA.Format_IRK_Secret_Name (Dec_IA) = "bt/irk/665544332211",
                "RPA Format_IRK_Secret_Name formats bt/irk/<addr>");
         RPA.Decode_IRK_Hex (RPA.Encode_IRK_Hex (KAT_IRK), Dec_IRK, St);
         Check (St = OK and then Dec_IRK = KAT_IRK,
                "RPA Encode_IRK_Hex / Decode_IRK_Hex round-trips 128-bit IRK");
         Clear_IRK (Dec_IRK);
         Check (Is_Zero_IRK (Dec_IRK), "Clear_IRK zeroes IRK buffer");
      end;

      --  L2CAP incoming Conn_Request + Info_Response (AirPods compatibility)
      declare
         CReq_PDU : constant Octet_Array :=
           [16#02#, 7, 4, 0, 16#03#, 16#00#, 16#45#, 16#00#];
         CI       : L2CAP.Conn_Request_Info;
         Info_Pkt : L2CAP.Signal_Packet;
      begin
         L2CAP.Decode_Conn_Request (CReq_PDU, CI, St);
         Check (St = OK and then CI.Ident = 7 and then CI.PSM = PSM_RFCOMM
                and then CI.Source_CID = 16#0045#,
                "L2CAP Decode_Conn_Request decodes incoming RFCOMM connection");
         L2CAP.Encode_Info_Response (9, 16#0003#, Info_Pkt);
         Check (Info_Pkt.Length = 16 and then Info_Pkt.Data (1) = 16#0B#
                and then Info_Pkt.Data (9) = 16#52#,
                "L2CAP Encode_Info_Response advertises Signaling+ATT+SMP fixed channels");
      end;

      --  AVRCP (AVCTP PSM 0x0017) Absolute Volume & Control Codec
      declare
         use type AVRCP.AVRCP_Volume;
         Vol_Pkt : AVRCP.AVRCP_Packet;
         Reg_Pkt : AVRCP.AVRCP_Packet;
         Act     : AVRCP.Incoming_Action;
         Get_Cap_Events : constant Octet_Array :=
           [16#20#, 16#11#, 16#0E#,
            AVRCP.CType_Status, AVRCP.Subunit_Panel, AVRCP.Opcode_Vendor_Dep,
            16#00#, 16#19#, 16#58#,
            AVRCP.PDU_Get_Capabilities, 16#00#, 16#00#, 16#01#, 16#03#];
         Reg_Vol_Cmd : constant Octet_Array :=
           [16#30#, 16#11#, 16#0E#,
            AVRCP.CType_Notify, AVRCP.Subunit_Panel, AVRCP.Opcode_Vendor_Dep,
            16#00#, 16#19#, 16#58#,
            AVRCP.PDU_Register_Notification, 16#00#, 16#00#, 16#05#,
            AVRCP.Event_Volume_Changed, 0, 0, 0, 0];
         Vol_Changed_Rsp : constant Octet_Array :=
           [16#42#, 16#11#, 16#0E#,
            AVRCP.CType_Changed, AVRCP.Subunit_Panel, AVRCP.Opcode_Vendor_Dep,
            16#00#, 16#19#, 16#58#,
            AVRCP.PDU_Register_Notification, 16#00#, 16#00#, 16#02#,
            AVRCP.Event_Volume_Changed, 95];
      begin
         Check (AVRCP.Percent_To_Volume (0) = 0 and then AVRCP.Percent_To_Volume (100) = 127
                and then AVRCP.Volume_To_Percent (102) = 80,
                "AVRCP volume percent conversion round-trips cleanly");
         AVRCP.Build_Set_Absolute_Volume (5, 102, Vol_Pkt);
         Check (Vol_Pkt.Length = 14 and then Vol_Pkt.Data (1) = 16#50#
                and then Vol_Pkt.Data (10) = AVRCP.PDU_Set_Absolute_Volume
                and then Vol_Pkt.Data (14) = 102,
                "AVRCP Build_Set_Absolute_Volume encodes PDU 0x50 vol=102");
         AVRCP.Build_Register_Volume_Changed (6, Reg_Pkt);
         Check (Reg_Pkt.Length = 18 and then Reg_Pkt.Data (10) = AVRCP.PDU_Register_Notification
                and then Reg_Pkt.Data (14) = AVRCP.Event_Volume_Changed,
                "AVRCP Build_Register_Volume_Changed encodes EVENT_VOLUME_CHANGED");
         AVRCP.Handle_AVCTP_PDU (Get_Cap_Events, 102, Act);
         Check (Act.Has_Reply and then Act.Reply.Length = 16
                and then Act.Reply.Data (4) = AVRCP.CType_Stable
                and then Act.Reply.Data (16) = AVRCP.Event_Volume_Changed,
                "AVRCP Handle_AVCTP_PDU advertises EVENT_VOLUME_CHANGED capability");
         AVRCP.Handle_AVCTP_PDU (Reg_Vol_Cmd, 102, Act);
         Check (Act.Has_Reply and then Act.Reply.Length = 15
                and then Act.Reply.Data (4) = AVRCP.CType_Interim
                and then Act.Reply.Data (15) = 102,
                "AVRCP Handle_AVCTP_PDU replies INTERIM with current volume");
         AVRCP.Handle_AVCTP_PDU (Vol_Changed_Rsp, 102, Act);
         Check (not Act.Has_Reply and then Act.Has_Volume and then Act.Volume = 95
                and then Act.Is_Vol_Changed,
                "AVRCP Handle_AVCTP_PDU decodes peer CHANGED volume notification");
      end;
   end Test_HFP_And_RPA;

   procedure Test_Session_Virtual_Headsets is
      use type Session.Radio_Action, Session.Audio_State, Session.Audio_Action;
      AirPods : constant BD_Addr := [16#11#, 16#22#, 16#33#, 16#44#, 16#55#, 16#66#];
      Sony    : constant BD_Addr := [16#AA#, 16#BB#, 16#CC#, 16#DD#, 16#EE#, 16#FF#];
      Radio   : Session.Radio_Context := Session.Initial_Radio_Context;
      Audio   : Session.Audio_Context := Session.Initial_Audio_Context;
      R_Act   : Session.Radio_Action;
      A_Act   : Session.Audio_Action;
      Perm    : Boolean;
      Now     : Timestamp_Ms := 1_000;
   begin
      --  1. Protocol wire packing for Radio_State, State_Epoch, Peer_Phase
      declare
         AW : constant Unsigned_64 :=
           Proto.Pack_Adapter_Word
             (Ready, Proto.Adapter_Flag_Powered, 4, 1,
              Radio => Radio_Sniffing_BLE, Epoch => 1234);
         PW : constant Unsigned_64 :=
           Proto.Pack_Profile_Meta
             (Profile_A2DP_Sink, 16#002A#, 11,
              Battery  => (Known => True, Percent => 85),
              Category => BLE_Cat_Audio,
              Phase    => Peer_Connected_Audio);
      begin
         Check (Proto.Radio_State_Of (AW) = Radio_Sniffing_BLE
                and then Proto.State_Epoch_Of (AW) = 1234,
                "Bluetooth_Protocol Pack_Adapter_Word round-trips Radio_State & State_Epoch");
         Check (Proto.Peer_Phase_Of (PW) = Peer_Connected_Audio
                and then Proto.Battery_Of (PW).Known
                and then Proto.Battery_Of (PW).Percent = 85,
                "Bluetooth_Protocol Pack_Profile_Meta round-trips Peer_Phase & Battery");
      end;

      --  2. HFP RFCOMM UIH credit-return codec round-trip (prevents 7-cmd stall)
      declare
         Pkt : HFP.RFCOMM_Packet;
         Frm : HFP.Decoded_RFCOMM_Frame;
         St  : Decode_Status;
      begin
         HFP.Build_UIH_Text (DLCI => 4, Initiator => True, Text => "OK",
                             Packet => Pkt, Return_Credits => 4);
         HFP.Decode_Frame (Pkt.Data (1 .. Pkt.Length), Frm, St);
         Check (St = OK and then Frm.DLCI = 4 and then Frm.Has_Credits
                and then Frm.Credits = 4 and then Frm.Info_Len = 2,
                "HFP Build_UIH_Text credit-based flow control encodes & decodes cleanly");
      end;

         --  2b. HCI Number Of Completed Packets (0x13) credit flow-control codec
         declare
            NCP_Frame : constant Octet_Array :=
              [16#13#, 9, 2,
               16#01#, 16#00#, 3, 0,
               16#02#, 16#00#, 2, 0];
            Done_N : Natural := 0;
            St_N   : Decode_Status;
         begin
            HCI.Decode_Num_Completed_Packets (NCP_Frame, Done_N, St_N);
            Check (St_N = OK and then Done_N = 5,
                   "HCI Decode_Num_Completed_Packets sums completed ACL credits across handles");
         end;

         --  3. Radio Arbiter mutual exclusion & preemption invariants
      for S in Radio_State loop
         if S /= Radio_Idle then
            Check (not Session.Radio_Table (S, Session.REv_Start_Sniff).Permitted,
                   "Radio_Table forbids starting passive BLE sniff outside Radio_Idle");
         end if;
      end loop;
      Session.Step_Radio (Radio, Session.REv_Init_Start, Now, Null_BD_Addr, R_Act, Perm);
      Check (Perm and then Radio.State = Radio_Initializing, "Radio transitions Off -> Initializing");
      Session.Step_Radio (Radio, Session.REv_Init_Done, Now, Null_BD_Addr, R_Act, Perm);
      Check (Perm and then Radio.State = Radio_Idle, "Radio transitions Initializing -> Idle");

      --  Passive BLE sniff starts from Idle and preempts cleanly on Pair
      Session.Tick_Radio (Radio, Now, Want_BLE_Sniff => True, Action => R_Act);
      Check (R_Act = Session.RAct_Start_Passive_Sniff and then Radio.State = Radio_Sniffing_BLE,
             "Tick_Radio starts passive BLE sniff when Idle with connected audio");
      Session.Step_Radio (Radio, Session.REv_Start_Pair, Now + 500, AirPods, R_Act, Perm);
      Check (Perm and then R_Act = Session.RAct_Stop_Sniff_And_Connect
             and then Radio.State = Radio_Pairing
             and then Radio.Target_Addr = AirPods,
             "REv_Start_Pair unconditionally stops passive BLE sniff before paging");

      --  Stateless UI projection while pairing
      Check (Session.Derive_Peer_Phase
               (Radio, Audio, AirPods, Null_BD_Addr, False, False, False, False) = Peer_Pairing,
             "Derive_Peer_Phase reports Peer_Pairing while Radio_Pairing target");

      --  Pairing watchdog timeout cleans up cleanly
      Session.Tick_Radio
        (Radio, Now + 500 + Timestamp_Ms (Session.Pair_Timeout_Ms),
         Want_BLE_Sniff => False, Action => R_Act);
      Check (R_Act = Session.RAct_Cancel_Pending_And_Idle and then Radio.State = Radio_Idle,
             "Radio pairing watchdog returns cleanly to Radio_Idle");

      --  4. Virtual AirPods Pro 2 end-to-end torture transcript (YouTube ad -> video)
      Now := 50_000;
      Session.Step_Radio (Radio, Session.REv_Start_Scan, Now, Null_BD_Addr, R_Act, Perm);
      Check (Perm and then Radio.State = Radio_Scanning, "AirPods transcript: scan started");
      Session.Step_Radio (Radio, Session.REv_Start_Pair, Now + 1_000, AirPods, R_Act, Perm);
      Check (Perm and then R_Act = Session.RAct_Stop_Scan_And_Connect
             and then Radio.State = Radio_Pairing,
             "AirPods transcript: pair stops active scan first");
      Session.Step_Radio (Radio, Session.REv_Link_Settled, Now + 2_000, Null_BD_Addr, R_Act, Perm);
      Check (Perm and then Radio.State = Radio_Idle, "AirPods transcript: link encrypted & settled");

      --  Full SDP -> AVDTP -> Streaming sequence
      Session.Step_Audio (Audio, Session.AEv_Begin_SDP, Now + 2_100, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Open_SDP, "AirPods transcript: open SDP");
      Check (Session.Derive_Peer_Phase
               (Radio, Audio, AirPods, AirPods, True, True, False, False) = Peer_Configuring_Audio,
             "Derive_Peer_Phase reports Peer_Configuring_Audio during AVDTP setup");
      Session.Step_Audio (Audio, Session.AEv_SDP_Found_AVDTP, Now + 2_200, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Open_AVDTP_Sig, "AirPods transcript: open AVDTP sig");
      Session.Step_Audio (Audio, Session.AEv_L2CAP_Sig_Open, Now + 2_300, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Send_Discover, "AirPods transcript: AVDTP Discover");
      Session.Step_Audio (Audio, Session.AEv_Discover_OK, Now + 2_400, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Send_Get_Caps, "AirPods transcript: AVDTP GetCaps");
      Session.Step_Audio (Audio, Session.AEv_Caps_OK, Now + 2_500, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Send_Set_Config, "AirPods transcript: AVDTP SetConfig");
      Session.Step_Audio (Audio, Session.AEv_Config_OK, Now + 2_600, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Send_Open, "AirPods transcript: AVDTP Open");
      Session.Step_Audio (Audio, Session.AEv_Open_OK, Now + 2_700, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Open_AVDTP_Media, "AirPods transcript: open media L2CAP");
      Session.Step_Audio (Audio, Session.AEv_L2CAP_Media_Open, Now + 2_800, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Send_Start, "AirPods transcript: AVDTP Start");
      Session.Step_Audio (Audio, Session.AEv_Start_OK, Now + 2_900, A_Act, Perm);
      Check (Perm and then Audio.State = Session.Audio_Streaming
             and then Audio.RTP_Seq = 0 and then Audio.RTP_TS = 0,
             "AirPods transcript: streaming active at RTP (0, 0)");
      Check (Session.Derive_Peer_Phase
               (Radio, Audio, AirPods, AirPods, True, True, False, False) = Peer_Connected_Audio,
             "Derive_Peer_Phase reports Peer_Connected_Audio when streaming");

      --  Simulate 10 RTP packets during YouTube ad (4 SBC frames * 128 = 512 samples each)
      for P in 1 .. 10 loop
         Session.Advance_RTP_Packet (Audio, 512);
      end loop;
      Check (Audio.RTP_Seq = 10 and then Audio.RTP_TS = 5_120 and then Audio.Stream_Has_Played,
             "AirPods transcript: 10 RTP packets advance Seq=10 TS=5120");

      --  Ad ends -> AirPods send AVDTP_SUSPEND
      Session.Step_Audio (Audio, Session.AEv_Peer_Suspend, Now + 10_000, A_Act, Perm);
      Check (Perm and then Audio.State = Session.Audio_Suspended
             and then A_Act = Session.AAct_Accept_Suspend,
             "AirPods transcript: peer AVDTP_SUSPEND moves to Audio_Suspended");
      Check (Session.Derive_Peer_Phase
               (Radio, Audio, AirPods, AirPods, True, True, False, False) = Peer_Audio_Suspended,
             "Derive_Peer_Phase reports Peer_Audio_Suspended while idle");

      --  Video begins -> audio arrives -> first AVDTP_START rejected -> retried -> accepted!
      Session.Step_Audio (Audio, Session.AEv_Audio_Available, Now + 10_200, A_Act, Perm);
      Check (Perm and then A_Act = Session.AAct_Send_Start
             and then Audio.State = Session.Audio_Starting,
             "AirPods transcript: audio resumes with AVDTP_START");
      Session.Step_Audio (Audio, Session.AEv_Start_Reject, Now + 10_250, A_Act, Perm);
      Check (Perm and then Audio.State = Session.Audio_Suspended and then Audio.Start_Retries = 1,
             "AirPods transcript: AVDTP_START reject cleanly returns to Suspended for retry");
      Session.Step_Audio (Audio, Session.AEv_Audio_Available, Now + 10_300, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_Start_OK, Now + 10_350, A_Act, Perm);
      Check (Perm and then Audio.State = Session.Audio_Streaming
             and then Audio.RTP_Seq = 10
             and then Audio.RTP_TS = 5_120 + Session.RTP_Resume_Gap_Samples
             and then Audio.Start_Retries = 0,
             "AirPods transcript: RFC 3550 RTP stays strictly monotonic across suspend/resume");

      --  Disconnect resets RTP cleanly
      Session.Step_Audio (Audio, Session.AEv_Close_Or_Disconnect, Now + 15_000, A_Act, Perm);
      Check (Audio.State = Session.Audio_Idle and then Audio.RTP_Seq = 0 and then Audio.RTP_TS = 0,
             "AirPods transcript: disconnect cleanly resets Audio session & RTP");

      --  5. Virtual Sony WH-1000XM5 torture transcript: SDP timeout fallback + retry exhaustion
      Now := 90_000;
      Session.Step_Audio (Audio, Session.AEv_Begin_SDP, Now, A_Act, Perm);
      Session.Tick_Audio (Audio, Now + Timestamp_Ms (Session.Audio_SDP_Timeout_Ms), A_Act);
      Check (A_Act = Session.AAct_Open_AVDTP_Sig and then Audio.State = Session.Audio_Sig_Wait,
             "Sony WH-1000XM5 transcript: SDP timeout automatically falls back to direct AVDTP");

      --  Incoming AVDTP collision during SDP wait
      Session.Step_Audio (Audio, Session.AEv_Close_Or_Disconnect, Now + 4_000, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_Begin_SDP, Now + 4_100, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_Incoming_AVDTP_Sig, Now + 4_200, A_Act, Perm);
      Check (Perm and then Audio.State = Session.Audio_Sig_Wait,
             "Sony WH-1000XM5 transcript: incoming AVDTP during SDP wait transitions cleanly");

      --  Bounded AVDTP_START retry exhaustion
      Session.Step_Audio (Audio, Session.AEv_L2CAP_Sig_Open, Now + 4_300, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_Discover_OK, Now + 4_400, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_Caps_OK, Now + 4_500, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_Config_OK, Now + 4_600, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_Open_OK, Now + 4_700, A_Act, Perm);
      Session.Step_Audio (Audio, Session.AEv_L2CAP_Media_Open, Now + 4_800, A_Act, Perm);
      for Try in 1 .. Session.Max_Start_Retries loop
         Session.Step_Audio (Audio, Session.AEv_Start_Reject, Now + 4_900 + Timestamp_Ms (Try * 100), A_Act, Perm);
         Check (Audio.State = Session.Audio_Suspended,
                "Sony WH-1000XM5 transcript: retry within budget suspends cleanly");
         Session.Step_Audio (Audio, Session.AEv_Audio_Available, Now + 4_950 + Timestamp_Ms (Try * 100), A_Act, Perm);
      end loop;
      Session.Step_Audio (Audio, Session.AEv_Start_Reject, Now + 6_000, A_Act, Perm);
      Check (A_Act = Session.AAct_Reset_Session and then Audio.State = Session.Audio_Idle,
             "Sony WH-1000XM5 transcript: exhausting AVDTP_START retry budget resets cleanly");
      Check (Session.Derive_Peer_Phase
               (Radio, Audio, Sony, Null_BD_Addr, True, False, False, False) = Peer_Paired,
             "Sony WH-1000XM5 transcript: powered-off paired headset reports Peer_Paired");
   end Test_Session_Virtual_Headsets;

begin
   Test_Types_And_Wire;
   Test_USB_Bluetooth_Descriptors;
   Test_HCI_And_Realtek;
   Test_BTRTL_Real_Firmware;
   Test_SSP_And_Secrets;
   Test_L2CAP;
   Test_SDP;
   Test_AVDTP_And_SBC;
   Test_HID;
   Test_BLE_And_GATT;
   Test_HFP_And_RPA;
   Test_Session_Virtual_Headsets;

   Put_Line ("bluetooth_tests:" & Passed'Image & " passed," & Failed'Image & " failed");
   if Failed /= 0 then
      raise Program_Error with "bluetooth_tests had failures";
   end if;
end Main;
