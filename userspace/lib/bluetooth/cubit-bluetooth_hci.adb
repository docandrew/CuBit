------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_HCI with
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  Internal helpers
   ---------------------------------------------------------------------------
   function To_RSSI (B : Octet) return RSSI_dBm is
     (if B >= 128 then RSSI_dBm (Integer (B) - 256) else RSSI_dBm (Integer (B)));

   --  Parse Bluetooth EIR / BLE Advertising Data LTV structures for
   --  Shortened Local Name (0x08) or Complete Local Name (0x09).
   procedure Extract_AD_Name
     (AD   : Octet_Array;
      Name : out Device_Name)
   is
      Pos : Natural := 0;
   begin
      Name := Empty_Device_Name;
      if AD'Length = 0 then
         return;
      end if;

      while Pos < AD'Length loop
         pragma Loop_Invariant (Pos <= AD'Length);
         pragma Loop_Invariant (Name.Length <= Max_Device_Name_Length);
         declare
            Elem_Len : constant Natural := Natural (AD (AD'First + Pos));
         begin
            exit when Elem_Len = 0;
            exit when Elem_Len > AD'Length - Pos - 1;
            declare
               AD_Type  : constant Octet := AD (AD'First + Pos + 1);
               Data_Len : constant Natural := Elem_Len - 1;
            begin
               if (AD_Type = 16#08# or else AD_Type = 16#09#) and then Data_Len > 0 then
                  declare
                     Copy_Len : constant Device_Name_Length :=
                       (if Data_Len > Max_Device_Name_Length
                        then Max_Device_Name_Length
                        else Data_Len);
                  begin
                     Name := Empty_Device_Name;
                     Name.Length := Copy_Len;
                     for I in 1 .. Copy_Len loop
                        pragma Loop_Invariant (Pos + 1 + I < AD'Length);
                        declare
                           C_Byte : constant Octet := AD (AD'First + Pos + 1 + I);
                        begin
                           if C_Byte in 32 .. 126 then
                              Name.Text (I) := Character'Val (Natural (C_Byte));
                           else
                              Name.Text (I) := '?';
                           end if;
                        end;
                     end loop;
                     if AD_Type = 16#09# then
                        return;
                     end if;
                  end;
               end if;
            end;
            Pos := Pos + 1 + Elem_Len;
         end;
      end loop;
   end Extract_AD_Name;

   ---------------------------------------------------------------------------
   --  HCI Command Encoding
   ---------------------------------------------------------------------------
   procedure Encode_Command
     (Opcode : HCI_Opcode;
      Params : Octet_Array;
      Packet : out HCI_Command_Packet;
      Status : out Decode_Status)
   is
   begin
      Packet := (Length => 0, Data => [others => 0]);
      if Params'Length > 255 then
         Status := Buffer_Too_Small;
         return;
      end if;

      Packet.Data (1) := LE16_Lo (Unsigned_16 (Opcode));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Opcode));
      Packet.Data (3) := Octet (Params'Length);

      for I in 0 .. Params'Length - 1 loop
         pragma Loop_Invariant (I < Params'Length);
         pragma Loop_Invariant (Packet.Data (1) = LE16_Lo (Unsigned_16 (Opcode)));
         pragma Loop_Invariant (Packet.Data (2) = LE16_Hi (Unsigned_16 (Opcode)));
         pragma Loop_Invariant (Natural (Packet.Data (3)) = Params'Length);
         Packet.Data (4 + I) := Params (Params'First + I);
      end loop;

      Packet.Length := 3 + Params'Length;
      Status := OK;
   end Encode_Command;

   procedure Build_Simple_Command
     (Opcode : HCI_Opcode;
      Packet : out HCI_Command_Packet)
   with Post => Packet.Length = 3
   is
   begin
      Packet := (Length => 3, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Opcode));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Opcode));
      Packet.Data (3) := 0;
   end Build_Simple_Command;

   procedure Build_Reset (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_Reset, Packet);
   end Build_Reset;

   procedure Build_Read_Local_Version (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_Read_Local_Version, Packet);
   end Build_Read_Local_Version;

   procedure Build_Read_BD_Addr (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_Read_BD_Addr, Packet);
   end Build_Read_BD_Addr;

   procedure Build_Read_Buffer_Size (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_Read_Buffer_Size, Packet);
   end Build_Read_Buffer_Size;

   procedure Build_Set_Event_Mask
     (Mask   : Unsigned_64;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 11, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Set_Event_Mask));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Set_Event_Mask));
      Packet.Data (3) := 8;
      for I in 0 .. 7 loop
         Packet.Data (4 + I) := Octet (Shift_Right (Mask, I * 8) and 16#FF#);
      end loop;
   end Build_Set_Event_Mask;

   procedure Build_Write_Simple_Pairing_Mode
     (Enabled : Boolean;
      Packet  : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 4, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Write_Simple_Pairing_Mode));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Write_Simple_Pairing_Mode));
      Packet.Data (3) := 1;
      Packet.Data (4) := (if Enabled then 1 else 0);
   end Build_Write_Simple_Pairing_Mode;

   procedure Build_Write_Inquiry_Mode
     (Extended_With_RSSI : Boolean;
      Packet             : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 4, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Write_Inquiry_Mode));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Write_Inquiry_Mode));
      Packet.Data (3) := 1;
      --  0x02 = Inquiry Result with RSSI or Extended Inquiry Result format.
      Packet.Data (4) := (if Extended_With_RSSI then 2 else 0);
   end Build_Write_Inquiry_Mode;

   procedure Build_Write_Class_Of_Device
     (CoD    : Class_Of_Device;
      Packet : out HCI_Command_Packet)
   is
      V : constant Unsigned_32 := Unsigned_32 (CoD);
   begin
      Packet := (Length => 6, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Write_Class_Of_Device));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Write_Class_Of_Device));
      Packet.Data (3) := 3;
      Packet.Data (4) := Octet (V and 16#FF#);
      Packet.Data (5) := Octet (Shift_Right (V, 8) and 16#FF#);
      Packet.Data (6) := Octet (Shift_Right (V, 16) and 16#FF#);
   end Build_Write_Class_Of_Device;

   procedure Build_Write_Local_Name
     (Name   : String;
      Packet : out HCI_Command_Packet)
   is
      Copy_Len : constant Natural := Natural'Min (Name'Length, 247);
   begin
      Packet := (Length => 251, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Write_Local_Name));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Write_Local_Name));
      Packet.Data (3) := 248;
      for I in 0 .. Copy_Len - 1 loop
         pragma Loop_Invariant (Copy_Len <= 247);
         Packet.Data (4 + I) := Octet (Character'Pos (Name (Name'First + I)));
      end loop;
   end Build_Write_Local_Name;

   procedure Build_Write_Scan_Enable
     (Mode   : Scan_Enable_Mode;
      Packet : out HCI_Command_Packet)
   is
      Val : constant Octet :=
        (case Mode is
           when Scan_Disabled    => 16#00#,
           when Inquiry_Only     => 16#01#,
           when Page_Only        => 16#02#,
           when Inquiry_And_Page => 16#03#);
   begin
      Packet := (Length => 4, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Write_Scan_Enable));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Write_Scan_Enable));
      Packet.Data (3) := 1;
      Packet.Data (4) := Val;
   end Build_Write_Scan_Enable;

   procedure Build_Inquiry
     (Duration_Units : Inquiry_Duration_Units;
      Max_Responses  : Octet;
      Packet         : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 8, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Inquiry));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Inquiry));
      Packet.Data (3) := 5;
      --  GIAC LAP = 0x9E8B33 (little-endian: 0x33, 0x8B, 0x9E).
      Packet.Data (4) := 16#33#;
      Packet.Data (5) := 16#8B#;
      Packet.Data (6) := 16#9E#;
      Packet.Data (7) := Octet (Duration_Units);
      Packet.Data (8) := Max_Responses;
   end Build_Inquiry;

   procedure Build_Inquiry_Cancel (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_Inquiry_Cancel, Packet);
   end Build_Inquiry_Cancel;

   procedure Build_Remote_Name_Request
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 13, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Remote_Name_Request));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Remote_Name_Request));
      Packet.Data (3) := 10;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
      Packet.Data (10) := 16#01#;  --  Page_Scan_Repetition_Mode R1
      Packet.Data (11) := 16#00#;  --  Reserved
      Packet.Data (12) := 16#00#;  --  Clock_Offset lo (invalid)
      Packet.Data (13) := 16#00#;  --  Clock_Offset hi
   end Build_Remote_Name_Request;

   procedure Build_LE_Set_Event_Mask
     (Mask   : Unsigned_64;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 11, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_LE_Set_Event_Mask));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_LE_Set_Event_Mask));
      Packet.Data (3) := 8;
      for I in 0 .. 7 loop
         Packet.Data (4 + I) := Octet (Shift_Right (Mask, I * 8) and 16#FF#);
      end loop;
   end Build_LE_Set_Event_Mask;

   procedure Build_LE_Read_Buffer_Size (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_LE_Read_Buffer_Size, Packet);
   end Build_LE_Read_Buffer_Size;

   procedure Build_LE_Set_Scan_Parameters
     (Active_Scan : Boolean;
      Interval    : LE_Scan_Interval;
      Window      : LE_Scan_Interval;
      Packet      : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 10, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_LE_Set_Scan_Parameters));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_LE_Set_Scan_Parameters));
      Packet.Data (3) := 7;
      Packet.Data (4) := (if Active_Scan then 1 else 0);
      Packet.Data (5) := LE16_Lo (Interval);
      Packet.Data (6) := LE16_Hi (Interval);
      Packet.Data (7) := LE16_Lo (Window);
      Packet.Data (8) := LE16_Hi (Window);
      Packet.Data (9) := 0;   --  Own_Address_Type = Public
      Packet.Data (10) := 0;  --  Scanning_Filter_Policy = Accept all
   end Build_LE_Set_Scan_Parameters;

   procedure Build_LE_Set_Scan_Enable
     (Enabled           : Boolean;
      Filter_Duplicates : Boolean;
      Packet            : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 5, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_LE_Set_Scan_Enable));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_LE_Set_Scan_Enable));
      Packet.Data (3) := 2;
      Packet.Data (4) := (if Enabled then 1 else 0);
      Packet.Data (5) := (if Filter_Duplicates then 1 else 0);
   end Build_LE_Set_Scan_Enable;

   procedure Build_LE_Create_Connection
     (Peer      : BD_Addr;
      Peer_Type : BD_Addr_Type;
      Packet    : out HCI_Command_Packet)
   is
      Peer_Addr_Wire : constant Octet :=
        (case Peer_Type is
           when Public_Address | Public_Identity => 16#00#,
           when Random_Address | Random_Identity => 16#01#);
   begin
      --  Core Spec Vol 4 Part E §7.8.12: 25 parameter bytes.
      Packet := (Length => 28, Data => [others => 0]);
      Packet.Data (1)  := LE16_Lo (Unsigned_16 (Op_LE_Create_Connection));
      Packet.Data (2)  := LE16_Hi (Unsigned_16 (Op_LE_Create_Connection));
      Packet.Data (3)  := 25;
      Packet.Data (4)  := 16#60#;  --  LE_Scan_Interval = 0x0060 (60 ms)
      Packet.Data (5)  := 16#00#;
      Packet.Data (6)  := 16#30#;  --  LE_Scan_Window   = 0x0030 (30 ms)
      Packet.Data (7)  := 16#00#;
      Packet.Data (8)  := 16#00#;  --  Initiator_Filter_Policy = direct peer
      Packet.Data (9)  := Peer_Addr_Wire;
      for I in BD_Addr_Index loop
         Packet.Data (10 + Natural (I)) := Peer (I);
      end loop;
      Packet.Data (16) := 16#00#;  --  Own_Address_Type = Public
      Packet.Data (17) := 16#0C#;  --  Conn_Interval_Min = 15 ms (12 * 1.25 ms)
      Packet.Data (18) := 16#00#;
      Packet.Data (19) := 16#18#;  --  Conn_Interval_Max = 30 ms (24 * 1.25 ms)
      Packet.Data (20) := 16#00#;
      Packet.Data (21) := 16#00#;  --  Max_Latency = 0
      Packet.Data (22) := 16#00#;
      Packet.Data (23) := 16#90#;  --  Supervision_Timeout = 0x0190 (4.0 s)
      Packet.Data (24) := 16#01#;
      Packet.Data (25) := 16#00#;  --  Min_CE_Length = 0
      Packet.Data (26) := 16#00#;
      Packet.Data (27) := 16#00#;  --  Max_CE_Length = 0
      Packet.Data (28) := 16#00#;
   end Build_LE_Create_Connection;

   procedure Build_LE_Create_Connection_Cancel (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_LE_Create_Connection_Cancel, Packet);
   end Build_LE_Create_Connection_Cancel;

   procedure Build_Create_Connection
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 16, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Create_Connection));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Create_Connection));
      Packet.Data (3) := 13;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
      --  Packet_Type: DM1|DH1|DM3|DH3|DM5|DH5 = 0xCC18 (LE: 0x18, 0xCC).
      Packet.Data (10) := 16#18#;
      Packet.Data (11) := 16#CC#;
      Packet.Data (12) := 16#02#;  --  Page_Scan_Repetition_Mode R2
      Packet.Data (13) := 16#00#;  --  Reserved
      Packet.Data (14) := 16#00#;  --  Clock_Offset lo
      Packet.Data (15) := 16#00#;  --  Clock_Offset hi
      Packet.Data (16) := 16#01#;  --  Allow_Role_Switch = True
   end Build_Create_Connection;

   procedure Build_Create_Connection_Cancel
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 9, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Create_Connection_Cancel));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Create_Connection_Cancel));
      Packet.Data (3) := 6;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
   end Build_Create_Connection_Cancel;

   procedure Build_Accept_Connection_Request
     (Peer   : BD_Addr;
      Role   : Octet;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 10, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Accept_Connection_Request));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Accept_Connection_Request));
      Packet.Data (3) := 7;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
      Packet.Data (10) := Role;
   end Build_Accept_Connection_Request;

   procedure Build_Disconnect
     (Handle : Active_Conn_Handle;
      Reason : HCI_Status;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 6, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Disconnect));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Disconnect));
      Packet.Data (3) := 3;
      Packet.Data (4) := LE16_Lo (Unsigned_16 (Handle));
      Packet.Data (5) := LE16_Hi (Unsigned_16 (Handle));
      Packet.Data (6) := Octet (Reason);
   end Build_Disconnect;

   ---------------------------------------------------------------------------
   --  Secure Simple Pairing (SSP) & Encryption Command Builders
   ---------------------------------------------------------------------------
   procedure Build_Link_Key_Request_Reply
     (Peer   : BD_Addr;
      Key    : Link_Key_Bytes;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 25, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Link_Key_Request_Reply));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Link_Key_Request_Reply));
      Packet.Data (3) := 22;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
      for I in Link_Key_Index loop
         Packet.Data (9 + Natural (I)) := Key (I);
      end loop;
   end Build_Link_Key_Request_Reply;

   procedure Build_Link_Key_Request_Neg_Reply
     (Peer   : BD_Addr;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 9, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Link_Key_Request_Neg_Reply));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Link_Key_Request_Neg_Reply));
      Packet.Data (3) := 6;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
   end Build_Link_Key_Request_Neg_Reply;

   procedure Build_IO_Cap_Request_Reply
     (Peer   : BD_Addr;
      IO_Cap : IO_Capability;
      Auth   : Auth_Requirements;
      Packet : out HCI_Command_Packet)
   is
      IO_Byte : constant Octet :=
        (case IO_Cap is
           when IO_Display_Only       => 0,
           when IO_Display_Yes_No     => 1,
           when IO_Keyboard_Only      => 2,
           when IO_No_Input_No_Output => 3);
      Auth_Byte : constant Octet :=
        (case Auth is
           when Auth_No_Bonding             => 0,
           when Auth_No_Bonding_MITM        => 1,
           when Auth_Dedicated_Bonding      => 2,
           when Auth_Dedicated_Bonding_MITM => 3,
           when Auth_General_Bonding        => 4,
           when Auth_General_Bonding_MITM   => 5);
   begin
      Packet := (Length => 12, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_IO_Cap_Request_Reply));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_IO_Cap_Request_Reply));
      Packet.Data (3) := 9;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
      Packet.Data (10) := IO_Byte;
      Packet.Data (11) := 0;          --  OOB_Data_Present = Not Present
      Packet.Data (12) := Auth_Byte;
   end Build_IO_Cap_Request_Reply;

   procedure Build_IO_Cap_Request_Neg_Reply
     (Peer   : BD_Addr;
      Reason : HCI_Status;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 10, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_IO_Cap_Request_Neg_Reply));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_IO_Cap_Request_Neg_Reply));
      Packet.Data (3) := 7;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
      Packet.Data (10) := Octet (Reason);
   end Build_IO_Cap_Request_Neg_Reply;

   procedure Build_User_Confirm_Reply
     (Peer        : BD_Addr;
      Accept_Pair : Boolean;
      Packet      : out HCI_Command_Packet)
   is
      Op : constant HCI_Opcode :=
        (if Accept_Pair then Op_User_Confirm_Reply else Op_User_Confirm_Neg_Reply);
   begin
      Packet := (Length => 9, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op));
      Packet.Data (3) := 6;
      for I in BD_Addr_Index loop
         Packet.Data (4 + Natural (I)) := Peer (I);
      end loop;
   end Build_User_Confirm_Reply;

   procedure Build_Auth_Requested
     (Handle : Active_Conn_Handle;
      Packet : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 5, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Auth_Requested));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Auth_Requested));
      Packet.Data (3) := 2;
      Packet.Data (4) := LE16_Lo (Unsigned_16 (Handle));
      Packet.Data (5) := LE16_Hi (Unsigned_16 (Handle));
   end Build_Auth_Requested;

   procedure Build_Set_Conn_Encryption
     (Handle  : Active_Conn_Handle;
      Enabled : Boolean;
      Packet  : out HCI_Command_Packet)
   is
   begin
      Packet := (Length => 6, Data => [others => 0]);
      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_Set_Conn_Encryption));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_Set_Conn_Encryption));
      Packet.Data (3) := 3;
      Packet.Data (4) := LE16_Lo (Unsigned_16 (Handle));
      Packet.Data (5) := LE16_Hi (Unsigned_16 (Handle));
      Packet.Data (6) := (if Enabled then 1 else 0);
   end Build_Set_Conn_Encryption;

   ---------------------------------------------------------------------------
   --  HCI Event Decoders
   ---------------------------------------------------------------------------
   procedure Decode_Event_Header
     (Frame  : Octet_Array;
      Header : out Event_Header;
      Status : out Decode_Status)
   is
   begin
      Header := (Code => 0, Param_Length => 0);
      if Frame'Length < 2 then
         Status := Truncated;
         return;
      end if;
      declare
         PLen : constant Natural := Natural (Frame (Frame'First + 1));
      begin
         if Frame'Length - 2 < PLen then
            Status := Truncated;
            return;
         end if;
         Header :=
           (Code         => HCI_Event_Code (Frame (Frame'First)),
            Param_Length => PLen);
         Status := OK;
      end;
   end Decode_Event_Header;

   procedure Decode_Command_Complete
     (Frame  : Octet_Array;
      Info   : out Command_Complete_Info;
      Status : out Decode_Status)
   is
      Hdr : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Command_Complete then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 4 then
         Status := Truncated;
         return;
      end if;
      Info :=
        (Num_HCI_Packets => Frame (Frame'First + 2),
         Opcode          => HCI_Opcode (Read_LE16 (Frame (Frame'First + 3),
                                                   Frame (Frame'First + 4))),
         Return_Status   => HCI_Status (Frame (Frame'First + 5)),
         Payload_Length  => Hdr.Param_Length - 4);
      Status := OK;
   end Decode_Command_Complete;

   procedure Decode_Command_Status
     (Frame  : Octet_Array;
      Info   : out Command_Status_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Command_Status then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 4 then
         Status := Truncated;
         return;
      end if;
      Info :=
        (Cmd_Status      => HCI_Status (Frame (Frame'First + 2)),
         Num_HCI_Packets => Frame (Frame'First + 3),
         Opcode          => HCI_Opcode (Read_LE16 (Frame (Frame'First + 4),
                                                   Frame (Frame'First + 5))));
      Status := OK;
   end Decode_Command_Status;

   procedure Decode_Local_Version_Complete
     (Frame  : Octet_Array;
      Info   : out Local_Version_Info;
      Status : out Decode_Status)
   is
      CC   : Command_Complete_Info;
      C_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Command_Complete (Frame, CC, C_St);
      if C_St /= OK then
         Status := C_St;
         return;
      end if;
      if CC.Opcode /= Op_Read_Local_Version or else CC.Return_Status /= HCI_Success then
         Status := Malformed;
         return;
      end if;
      if CC.Payload_Length < 8 then
         Status := Truncated;
         return;
      end if;
      Info :=
        (HCI_Version    => HCI_Version_Code (Frame (Frame'First + 6)),
         HCI_Revision   => Read_LE16 (Frame (Frame'First + 7), Frame (Frame'First + 8)),
         LMP_Version    => LMP_Version_Code (Frame (Frame'First + 9)),
         Manufacturer   => Manufacturer_ID (Read_LE16 (Frame (Frame'First + 10),
                                                       Frame (Frame'First + 11))),
         LMP_Subversion => LMP_Subversion_ID (Read_LE16 (Frame (Frame'First + 12),
                                                         Frame (Frame'First + 13))));
      Status := OK;
   end Decode_Local_Version_Complete;

   procedure Decode_BD_Addr_Complete
     (Frame  : Octet_Array;
      Addr   : out BD_Addr;
      Status : out Decode_Status)
   is
      CC   : Command_Complete_Info;
      C_St : Decode_Status;
   begin
      Addr := Null_BD_Addr;
      Decode_Command_Complete (Frame, CC, C_St);
      if C_St /= OK then
         Status := C_St;
         return;
      end if;
      if CC.Opcode /= Op_Read_BD_Addr or else CC.Return_Status /= HCI_Success then
         Status := Malformed;
         return;
      end if;
      if CC.Payload_Length < 6 then
         Status := Truncated;
         return;
      end if;
      for I in BD_Addr_Index loop
         Addr (I) := Frame (Frame'First + 6 + Natural (I));
      end loop;
      Status := OK;
   end Decode_BD_Addr_Complete;

   procedure Decode_Buffer_Size_Complete
     (Frame  : Octet_Array;
      Info   : out Buffer_Size_Info;
      Status : out Decode_Status)
   is
      CC   : Command_Complete_Info;
      C_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Command_Complete (Frame, CC, C_St);
      if C_St /= OK then
         Status := C_St;
         return;
      end if;
      if CC.Opcode /= Op_Read_Buffer_Size or else CC.Return_Status /= HCI_Success then
         Status := Malformed;
         return;
      end if;
      if CC.Payload_Length < 7 then
         Status := Truncated;
         return;
      end if;
      Info :=
        (ACL_Data_Packet_Len => Read_LE16 (Frame (Frame'First + 6), Frame (Frame'First + 7)),
         SCO_Data_Packet_Len => Unsigned_8 (Frame (Frame'First + 8)),
         Total_ACL_Packets   => Read_LE16 (Frame (Frame'First + 9), Frame (Frame'First + 10)),
         Total_SCO_Packets   => Read_LE16 (Frame (Frame'First + 11), Frame (Frame'First + 12)));
      Status := OK;
   end Decode_Buffer_Size_Complete;

   procedure Decode_Extended_Inquiry_Result
     (Frame  : Octet_Array;
      Peer   : out Discovered_Peer;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Peer := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Extended_Inquiry_Result then
         Status := Malformed;
         return;
      end if;
      --  Core Spec Vol 4 Part E §7.7.38: 15-byte fixed header + up to 240 B EIR.
      if Hdr.Param_Length < 15 or else Frame (Frame'First + 2) /= 1 then
         Status := Truncated;
         return;
      end if;
      for I in BD_Addr_Index loop
         Peer.Addr (I) := Frame (Frame'First + 3 + Natural (I));
      end loop;
      Peer.Addr_Type := Public_Address;
      Peer.CoD := Class_Of_Device
        (Unsigned_32 (Frame (Frame'First + 11))
         or Shift_Left (Unsigned_32 (Frame (Frame'First + 12)), 8)
         or Shift_Left (Unsigned_32 (Frame (Frame'First + 13)), 16));
      Peer.RSSI := To_RSSI (Frame (Frame'First + 16));
      Peer.Has_RSSI := True;
      Peer.Is_BLE := False;
      if Hdr.Param_Length > 15 then
         declare
            EIR_Len : constant Natural := Hdr.Param_Length - 15;
         begin
            Extract_AD_Name
              (Frame (Frame'First + 17 .. Frame'First + 16 + EIR_Len),
               Peer.Name);
         end;
      end if;
      Status := OK;
   end Decode_Extended_Inquiry_Result;

   procedure Decode_Remote_Name_Complete
     (Frame        : Octet_Array;
      Event_Status : out HCI_Status;
      Peer         : out BD_Addr;
      Name         : out Device_Name;
      Status       : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Event_Status := HCI_Hardware_Failure;
      Peer := Null_BD_Addr;
      Name := Empty_Device_Name;
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Remote_Name_Complete then
         Status := Malformed;
         return;
      end if;
      --  Core Spec Vol 4 Part E §7.7.7: Status(1) + BD_Addr(6) + Name(1..248).
      if Hdr.Param_Length < 7 then
         Status := Truncated;
         return;
      end if;
      Event_Status := HCI_Status (Frame (Frame'First + 2));
      for I in BD_Addr_Index loop
         Peer (I) := Frame (Frame'First + 3 + Natural (I));
      end loop;
      if Event_Status = HCI_Success and then Hdr.Param_Length > 7 then
         declare
            Avail : constant Natural := Natural'Min (Hdr.Param_Length - 7, Max_Device_Name_Length);
            Len   : Device_Name_Length := 0;
            B     : Octet;
         begin
            for K in 0 .. Avail - 1 loop
               pragma Loop_Invariant (Len <= K);
               B := Frame (Frame'First + 9 + K);
               exit when B = 0;
               if B >= 32 and then B <= 126 then
                  Len := Len + 1;
                  Name.Text (Len) := Character'Val (Natural (B));
               end if;
            end loop;
            Name.Length := Len;
         end;
      end if;
      Status := OK;
   end Decode_Remote_Name_Complete;

   procedure Decode_LE_Advertising_Report
     (Frame  : Octet_Array;
      Peer   : out Discovered_Peer;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Peer := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_LE_Meta then
         Status := Malformed;
         return;
      end if;
      --  Minimum: subevent(1) + num_reports(1) + evt_type(1) + addr_type(1)
      --           + addr(6) + data_len(1) + rssi(1) = 12 bytes.
      if Hdr.Param_Length < 12 then
         Status := Truncated;
         return;
      end if;
      if Frame (Frame'First + 2) /= LE_Subevent_Adv_Report then
         Status := Unsupported;
         return;
      end if;
      if Frame (Frame'First + 3) = 0 then
         Status := Malformed;
         return;
      end if;

      declare
         Addr_Type_Raw : constant Octet := Frame (Frame'First + 5);
         Data_Len      : constant Natural := Natural (Frame (Frame'First + 12));
      begin
         if Data_Len > 31 or else Hdr.Param_Length < 12 + Data_Len then
            Status := Truncated;
            return;
         end if;

         case Addr_Type_Raw is
            when 0      => Peer.Addr_Type := Public_Address;
            when 1      => Peer.Addr_Type := Random_Address;
            when 2      => Peer.Addr_Type := Public_Identity;
            when 3      => Peer.Addr_Type := Random_Identity;
            when others =>
               Status := Malformed;
               return;
         end case;

         for I in BD_Addr_Index loop
            Peer.Addr (I) := Frame (Frame'First + 6 + Natural (I));
         end loop;

         if Data_Len > 0 then
            CuBit.Bluetooth_BLE.Parse_Advertising_Data
              (Frame (Frame'First + 13 .. Frame'First + 12 + Data_Len),
               Peer.BLE);
            Peer.Name := Peer.BLE.Name;
         end if;

         Peer.RSSI := To_RSSI (Frame (Frame'First + 13 + Data_Len));
         Peer.Has_RSSI := True;
         Peer.Is_BLE := True;
         Status := OK;
      end;
   end Decode_LE_Advertising_Report;

   procedure Decode_LE_Advertising_Reports
     (Frame  : Octet_Array;
      List   : out Discovered_Peer_List;
      Status : out Decode_Status)
   is
      Hdr         : Event_Header;
      H_St        : Decode_Status;
      Num_Reports : Natural;
      Off         : Natural := 4;  --  offset from Frame'First to first report
      Param_End   : Natural;
   begin
      List := (Count => 0, Items => [others => <>]);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_LE_Meta then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 12 then
         Status := Truncated;
         return;
      end if;
      if Frame (Frame'First + 2) /= LE_Subevent_Adv_Report then
         Status := Unsupported;
         return;
      end if;
      Num_Reports := Natural (Frame (Frame'First + 3));
      if Num_Reports = 0 then
         Status := Malformed;
         return;
      end if;
      Param_End := 2 + Hdr.Param_Length;
      pragma Assert (Param_End <= Frame'Length);
      for R in 1 .. Natural'Min (Num_Reports, Max_LE_Adv_Reports) loop
         pragma Loop_Invariant (List.Count < R);
         pragma Loop_Invariant (Off >= 4 and then Off <= Param_End);
         exit when Param_End - Off < 10;
         declare
            Base          : constant Positive := Frame'First + Off;
            Addr_Type_Raw : constant Octet := Frame (Base + 1);
            Data_Len      : constant Natural := Natural (Frame (Base + 8));
            Peer          : Discovered_Peer;
            Valid_Type    : Boolean := True;
         begin
            exit when Data_Len > 31 or else Param_End - Off < 10 + Data_Len;
            pragma Assert (Base + 9 + Data_Len <= Frame'Last);
            case Addr_Type_Raw is
               when 0      => Peer.Addr_Type := Public_Address;
               when 1      => Peer.Addr_Type := Random_Address;
               when 2      => Peer.Addr_Type := Public_Identity;
               when 3      => Peer.Addr_Type := Random_Identity;
               when others => Valid_Type := False;
            end case;
            if Valid_Type then
               for I in BD_Addr_Index loop
                  Peer.Addr (I) := Frame (Base + 2 + Natural (I));
               end loop;
               if Data_Len > 0 then
                  CuBit.Bluetooth_BLE.Parse_Advertising_Data
                    (Frame (Base + 9 .. Base + 8 + Data_Len),
                     Peer.BLE);
                  Peer.Name := Peer.BLE.Name;
               end if;
               Peer.RSSI := To_RSSI (Frame (Base + 9 + Data_Len));
               Peer.Has_RSSI := True;
               Peer.Is_BLE := True;
               List.Count := List.Count + 1;
               List.Items (List.Count) := Peer;
            end if;
            Off := Off + 10 + Data_Len;
         end;
      end loop;
      Status := (if List.Count > 0 then OK else Malformed);
   end Decode_LE_Advertising_Reports;

   procedure Decode_LE_Connection_Complete
     (Frame  : Octet_Array;
      Info   : out LE_Connection_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_LE_Meta then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 19 then
         Status := Truncated;
         return;
      end if;
      declare
         Sub : constant Octet := Frame (Frame'First + 2);
      begin
         if Sub /= LE_Subevent_Conn_Complete and then Sub /= LE_Subevent_Enh_Conn_Complete then
            Status := Unsupported;
            return;
         end if;
         if Sub = LE_Subevent_Enh_Conn_Complete and then Hdr.Param_Length < 31 then
            Status := Truncated;
            return;
         end if;
         --  Both 0x01 and 0x0A share the first 12 bytes:
         --  [+2]=subevent, [+3]=status, [+4..5]=handle, [+6]=role,
         --  [+7]=peer_addr_type, [+8..13]=peer_addr.
         Info.Link_Status := HCI_Status (Frame (Frame'First + 3));
         declare
            Raw_H : constant Unsigned_16 :=
              Read_LE16 (Frame (Frame'First + 4), Frame (Frame'First + 5)) and 16#0FFF#;
         begin
            Info.Handle := Conn_Handle (Raw_H);
         end;
         case Frame (Frame'First + 7) is
            when 0      => Info.Peer_Type := Public_Address;
            when 1      => Info.Peer_Type := Random_Address;
            when 2      => Info.Peer_Type := Public_Identity;
            when 3      => Info.Peer_Type := Random_Identity;
            when others => Info.Peer_Type := Random_Address;
         end case;
         for I in BD_Addr_Index loop
            Info.Peer (I) := Frame (Frame'First + 8 + Natural (I));
         end loop;
         Status := OK;
      end;
   end Decode_LE_Connection_Complete;

   procedure Decode_Connection_Complete
     (Frame  : Octet_Array;
      Info   : out Connection_Complete_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Connection_Complete then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 11 then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_Handle : constant Unsigned_16 :=
           Read_LE16 (Frame (Frame'First + 3), Frame (Frame'First + 4)) and 16#0FFF#;
      begin
         Info.Link_Status := HCI_Status (Frame (Frame'First + 2));
         Info.Handle := Conn_Handle (Raw_Handle);
         for I in BD_Addr_Index loop
            Info.Peer (I) := Frame (Frame'First + 5 + Natural (I));
         end loop;
         Info.Link_Type := Frame (Frame'First + 11);
         Info.Encrypted := Frame (Frame'First + 12) /= 0;
         Status := OK;
      end;
   end Decode_Connection_Complete;

   procedure Decode_Connection_Request
     (Frame  : Octet_Array;
      Info   : out Connection_Request_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Connection_Request then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 10 then
         Status := Truncated;
         return;
      end if;
      for I in BD_Addr_Index loop
         Info.Peer (I) := Frame (Frame'First + 2 + Natural (I));
      end loop;
      Info.CoD := Class_Of_Device
        (Unsigned_32 (Frame (Frame'First + 8))
         or Shift_Left (Unsigned_32 (Frame (Frame'First + 9)), 8)
         or Shift_Left (Unsigned_32 (Frame (Frame'First + 10)), 16));
      Info.Link_Type := Frame (Frame'First + 11);
      Status := OK;
   end Decode_Connection_Request;

   procedure Decode_Disconnection_Complete
     (Frame  : Octet_Array;
      Info   : out Disconnection_Complete_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Disconnection_Complete then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 4 then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_Handle : constant Unsigned_16 :=
           Read_LE16 (Frame (Frame'First + 3), Frame (Frame'First + 4)) and 16#0FFF#;
      begin
         Info :=
           (Event_Status => HCI_Status (Frame (Frame'First + 2)),
            Handle       => Conn_Handle (Raw_Handle),
            Reason       => HCI_Status (Frame (Frame'First + 5)));
         Status := OK;
      end;
   end Decode_Disconnection_Complete;

   ---------------------------------------------------------------------------
   --  Secure Simple Pairing (SSP) & Encryption Event Decoders
   ---------------------------------------------------------------------------
   procedure Decode_Link_Key_Request
     (Frame  : Octet_Array;
      Peer   : out BD_Addr;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Peer := Null_BD_Addr;
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Link_Key_Request then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 6 then
         Status := Truncated;
         return;
      end if;
      for I in BD_Addr_Index loop
         Peer (I) := Frame (Frame'First + 2 + Natural (I));
      end loop;
      Status := OK;
   end Decode_Link_Key_Request;

   procedure Decode_Link_Key_Notification
     (Frame  : Octet_Array;
      Info   : out Link_Key_Notification_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Link_Key_Notification then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 23 then
         Status := Truncated;
         return;
      end if;
      for I in BD_Addr_Index loop
         Info.Peer (I) := Frame (Frame'First + 2 + Natural (I));
      end loop;
      for I in Link_Key_Index loop
         Info.Key (I) := Frame (Frame'First + 7 + Natural (I));
      end loop;
      case Frame (Frame'First + 24) is
         when 0 => Info.Key_Type := Key_Combination;
         when 1 => Info.Key_Type := Key_Local_Unit;
         when 2 => Info.Key_Type := Key_Remote_Unit;
         when 3 => Info.Key_Type := Key_Debug_Combination;
         when 4 => Info.Key_Type := Key_Unauth_P192;
         when 5 => Info.Key_Type := Key_Auth_P192;
         when 6 => Info.Key_Type := Key_Changed_Combination;
         when 7 => Info.Key_Type := Key_Unauth_P256;
         when 8 => Info.Key_Type := Key_Auth_P256;
         when others =>
            Status := Malformed;
            return;
      end case;
      Status := OK;
   end Decode_Link_Key_Notification;

   procedure Decode_IO_Cap_Request
     (Frame  : Octet_Array;
      Peer   : out BD_Addr;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Peer := Null_BD_Addr;
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_IO_Cap_Request then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 6 then
         Status := Truncated;
         return;
      end if;
      for I in BD_Addr_Index loop
         Peer (I) := Frame (Frame'First + 2 + Natural (I));
      end loop;
      Status := OK;
   end Decode_IO_Cap_Request;

   procedure Decode_User_Confirm_Request
     (Frame  : Octet_Array;
      Info   : out User_Confirm_Request_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_User_Confirm_Request then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 10 then
         Status := Truncated;
         return;
      end if;
      for I in BD_Addr_Index loop
         Info.Peer (I) := Frame (Frame'First + 2 + Natural (I));
      end loop;
      declare
         Raw : constant Unsigned_32 :=
           Unsigned_32 (Frame (Frame'First + 8))
           or Shift_Left (Unsigned_32 (Frame (Frame'First + 9)), 8)
           or Shift_Left (Unsigned_32 (Frame (Frame'First + 10)), 16)
           or Shift_Left (Unsigned_32 (Frame (Frame'First + 11)), 24);
      begin
         if Raw > Unsigned_32 (Numeric_Passkey'Last) then
            Status := Malformed;
            return;
         end if;
         Info.Passkey := Numeric_Passkey (Raw);
      end;
      Status := OK;
   end Decode_User_Confirm_Request;

   procedure Decode_Simple_Pairing_Complete
     (Frame  : Octet_Array;
      Info   : out Simple_Pairing_Complete_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Simple_Pairing_Complete then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 7 then
         Status := Truncated;
         return;
      end if;
      Info.Pair_Status := HCI_Status (Frame (Frame'First + 2));
      for I in BD_Addr_Index loop
         Info.Peer (I) := Frame (Frame'First + 3 + Natural (I));
      end loop;
      Status := OK;
   end Decode_Simple_Pairing_Complete;

   procedure Decode_Auth_Complete
     (Frame  : Octet_Array;
      Info   : out Auth_Complete_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Auth_Complete then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 3 then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_Handle : constant Unsigned_16 :=
           Read_LE16 (Frame (Frame'First + 3), Frame (Frame'First + 4)) and 16#0FFF#;
      begin
         Info :=
           (Auth_Status => HCI_Status (Frame (Frame'First + 2)),
            Handle      => Conn_Handle (Raw_Handle));
         Status := OK;
      end;
   end Decode_Auth_Complete;

   procedure Decode_Encryption_Change
     (Frame  : Octet_Array;
      Info   : out Encryption_Change_Info;
      Status : out Decode_Status)
   is
      Hdr  : Event_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Encryption_Change then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 4 then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_Handle : constant Unsigned_16 :=
           Read_LE16 (Frame (Frame'First + 3), Frame (Frame'First + 4)) and 16#0FFF#;
      begin
         Info :=
           (Enc_Status => HCI_Status (Frame (Frame'First + 2)),
            Handle     => Conn_Handle (Raw_Handle),
            Enabled    => Frame (Frame'First + 5) /= 0);
         Status := OK;
      end;
   end Decode_Encryption_Change;

   ---------------------------------------------------------------------------
   --  secrets.svc bt/* Key Name & Hex Link-Key Serialization
   ---------------------------------------------------------------------------
   Lower_Hex : constant String (1 .. 16) := "0123456789abcdef";

   function Format_Secret_Name (Addr : BD_Addr) return Secret_Name_String is
      S : Secret_Name_String := "bt/000000000000";
   begin
      --  Format MSB-first (standard human BD_ADDR order): Addr(5)..Addr(0).
      for I in 0 .. 5 loop
         declare
            B : constant Octet := Addr (BD_Addr_Index (5 - I));
         begin
            S (4 + I * 2)     := Lower_Hex (Natural (Shift_Right (B, 4) and 16#0F#) + 1);
            S (4 + I * 2 + 1) := Lower_Hex (Natural (B and 16#0F#) + 1);
         end;
      end loop;
      return S;
   end Format_Secret_Name;

   function Encode_Link_Key_Hex (Key : Link_Key_Bytes) return Link_Key_Hex_String is
      S : Link_Key_Hex_String := [others => '0'];
   begin
      for I in Link_Key_Index loop
         declare
            B   : constant Octet := Key (I);
            Pos : constant Positive := 1 + (Natural (I) - 1) * 2;
         begin
            S (Pos)     := Lower_Hex (Natural (Shift_Right (B, 4) and 16#0F#) + 1);
            S (Pos + 1) := Lower_Hex (Natural (B and 16#0F#) + 1);
         end;
      end loop;
      return S;
   end Encode_Link_Key_Hex;

   procedure Hex_Nibble (C : Character; Val : out Octet; OK : out Boolean) is
   begin
      case C is
         when '0' .. '9' =>
            Val := Octet (Character'Pos (C) - Character'Pos ('0'));
            OK := True;
         when 'a' .. 'f' =>
            Val := Octet (10 + Character'Pos (C) - Character'Pos ('a'));
            OK := True;
         when 'A' .. 'F' =>
            Val := Octet (10 + Character'Pos (C) - Character'Pos ('A'));
            OK := True;
         when others =>
            Val := 0;
            OK := False;
      end case;
   end Hex_Nibble;

   procedure Decode_Link_Key_Hex
     (Text   : String;
      Key    : out Link_Key_Bytes;
      Status : out Decode_Status)
   is
      Hi, Lo : Octet;
      OK_Hi, OK_Lo : Boolean;
   begin
      Key := Zero_Link_Key;
      if Text'Length /= 32 then
         Status := Malformed;
         return;
      end if;
      for I in Link_Key_Index loop
         declare
            Off : constant Natural := (Natural (I) - 1) * 2;
         begin
            Hex_Nibble (Text (Text'First + Off), Hi, OK_Hi);
            Hex_Nibble (Text (Text'First + Off + 1), Lo, OK_Lo);
            if not OK_Hi or else not OK_Lo then
               Key := Zero_Link_Key;
               Status := Malformed;
               return;
            end if;
            Key (I) := Shift_Left (Hi, 4) or Lo;
         end;
      end loop;
      Status := OK;
   end Decode_Link_Key_Hex;

   ---------------------------------------------------------------------------
   --  ACL Data Packet Header Codec
   ---------------------------------------------------------------------------
   procedure Encode_ACL_Header
     (Header  : ACL_Header;
      Out_Buf : out Octet_Array;
      Status  : out Decode_Status)
   is
      PB_Bits : constant Unsigned_16 :=
        (case Header.PB is
           when First_Non_Flushable  => 0,
           when Continuing_Fragment  => 1,
           when First_Auto_Flushable => 2,
           when Complete_L2CAP_PDU   => 3);
      BC_Bits : constant Unsigned_16 :=
        (case Header.BC is
           when Point_To_Point              => 0,
           when Active_Peripheral_Broadcast => 1,
           when Reserved_Broadcast          => 2);
      Word0 : constant Unsigned_16 :=
        Unsigned_16 (Header.Handle)
        or Shift_Left (PB_Bits, 12)
        or Shift_Left (BC_Bits, 14);
      Len16 : constant Unsigned_16 := Unsigned_16 (Header.Data_Length);
   begin
      Out_Buf := [others => 0];
      Out_Buf (Out_Buf'First)     := LE16_Lo (Word0);
      Out_Buf (Out_Buf'First + 1) := LE16_Hi (Word0);
      Out_Buf (Out_Buf'First + 2) := LE16_Lo (Len16);
      Out_Buf (Out_Buf'First + 3) := LE16_Hi (Len16);
      Status := OK;
   end Encode_ACL_Header;

   procedure Decode_ACL_Header
     (Frame  : Octet_Array;
      Header : out ACL_Header;
      Status : out Decode_Status)
   is
   begin
      Header := (others => <>);
      if Frame'Length < ACL_Header_Bytes then
         Status := Truncated;
         return;
      end if;
      declare
         Word0      : constant Unsigned_16 :=
           Read_LE16 (Frame (Frame'First), Frame (Frame'First + 1));
         Raw_Handle : constant Unsigned_16 := Word0 and 16#0FFF#;
         PB_Raw     : constant Unsigned_16 := Shift_Right (Word0, 12) and 16#03#;
         BC_Raw     : constant Unsigned_16 := Shift_Right (Word0, 14) and 16#03#;
         Data_Len   : constant Natural :=
           Natural (Read_LE16 (Frame (Frame'First + 2), Frame (Frame'First + 3)));
      begin
         if Raw_Handle > Unsigned_16 (Active_Conn_Handle'Last) or else BC_Raw = 3 then
            Status := Malformed;
            return;
         end if;
         if Data_Len > Max_L2CAP_PDU_Bytes then
            Status := Unsupported;
            return;
         end if;
         if Frame'Length - ACL_Header_Bytes < Data_Len then
            Status := Truncated;
            return;
         end if;
         Header :=
           (Handle      => Active_Conn_Handle (Raw_Handle),
            PB          => (case PB_Raw is
                              when 0      => First_Non_Flushable,
                              when 1      => Continuing_Fragment,
                              when 2      => First_Auto_Flushable,
                              when others => Complete_L2CAP_PDU),
            BC          => (case BC_Raw is
                              when 0      => Point_To_Point,
                              when 1      => Active_Peripheral_Broadcast,
                              when others => Reserved_Broadcast),
            Data_Length => Data_Len);
         Status := OK;
      end;
   end Decode_ACL_Header;

   ---------------------------------------------------------------------------
   --  Realtek btrtl Detection & Firmware Fragment Framing
   ---------------------------------------------------------------------------
   function Classify_Realtek_USB
     (VID : USB_Vendor_ID;
      PID : USB_Product_ID) return Realtek_Chip_Family
   is
   begin
      --  Known Realtek RTL8852BE / RTL8852B USB BT PIDs across Realtek &
      --  Lenovo / IMC / AzureWave / Lite-On / Foxconn OEM modules.
      if (VID = VID_Realtek and then PID in 16#B85B# | 16#B85C# | 16#4853# | 16#885B# | 16#885C#)
        or else (VID = VID_IMC and then PID in 16#3570# | 16#3571# | 16#3572# | 16#3591#)
        or else (VID = VID_LiteOn and then PID in 16#4006# | 16#4007#)
        or else (VID = VID_Foxconn and then PID in 16#E0E2# | 16#E0E3# | 16#E111#)
      then
         return Realtek_RTL8852BE;
      elsif VID = VID_Realtek then
         return Realtek_Generic;
      else
         return Not_Realtek;
      end if;
   end Classify_Realtek_USB;

   procedure Build_RTL_Read_ROM_Version (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_RTL_Read_ROM_Version, Packet);
   end Build_RTL_Read_ROM_Version;

   procedure Build_RTL_Read_Chip_Type (Packet : out HCI_Command_Packet) is
   begin
      Build_Simple_Command (Op_RTL_Read_Chip_Type, Packet);
   end Build_RTL_Read_Chip_Type;

   procedure Decode_RTL_ROM_Version_Complete
     (Frame       : Octet_Array;
      ROM_Version : out Octet;
      Status      : out Decode_Status)
   is
      CC   : Command_Complete_Info;
      C_St : Decode_Status;
   begin
      ROM_Version := 0;
      Decode_Command_Complete (Frame, CC, C_St);
      if C_St /= OK then
         Status := C_St;
         return;
      end if;
      if CC.Opcode /= Op_RTL_Read_ROM_Version or else CC.Return_Status /= HCI_Success then
         Status := Malformed;
         return;
      end if;
      if CC.Payload_Length < 1 then
         Status := Truncated;
         return;
      end if;
      ROM_Version := Frame (Frame'First + 6);
      Status := OK;
   end Decode_RTL_ROM_Version_Complete;

   procedure Decode_Num_Completed_Packets
     (Frame           : Octet_Array;
      Total_Completed : out Natural;
      Status          : out Decode_Status)
   is
      Hdr   : Event_Header;
      H_St  : Decode_Status;
      Count : Natural;
      Acc   : Natural := 0;
   begin
      Total_Completed := 0;
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Num_Completed_Packets then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 1 then
         Status := Truncated;
         return;
      end if;
      Count := Natural (Frame (Frame'First + 2));
      if Count > 63 or else Hdr.Param_Length < 1 + Count * 4 then
         Status := Truncated;
         return;
      end if;
      for I in 0 .. Count - 1 loop
         pragma Loop_Invariant (Acc <= 65_535);
         declare
            Off : constant Natural := 3 + I * 4;
            N   : constant Natural :=
              Natural (Read_LE16 (Frame (Frame'First + Off + 2),
                                  Frame (Frame'First + Off + 3)));
         begin
            if N >= 65_535 - Acc then
               Acc := 65_535;
            else
               Acc := Acc + N;
            end if;
         end;
      end loop;
      Total_Completed := Acc;
      Status := OK;
   end Decode_Num_Completed_Packets;

   procedure Decode_Num_Completed_Packets_Per_Handle
     (Frame  : Octet_Array;
      List   : out Completed_Packets_List;
      Status : out Decode_Status)
   is
      Hdr   : Event_Header;
      H_St  : Decode_Status;
      Count : Natural;
      Acc   : Natural := 0;
   begin
      List := (Count => 0, Total_Completed => 0, Items => [others => <>]);
      Decode_Event_Header (Frame, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Evt_Num_Completed_Packets then
         Status := Malformed;
         return;
      end if;
      if Hdr.Param_Length < 1 then
         Status := Truncated;
         return;
      end if;
      Count := Natural (Frame (Frame'First + 2));
      if Count > 63 or else Hdr.Param_Length < 1 + Count * 4 then
         Status := Truncated;
         return;
      end if;
      for I in 0 .. Count - 1 loop
         pragma Loop_Invariant (Acc <= 65_535);
         pragma Loop_Invariant (List.Count <= Max_Completed_Handles);
         declare
            Off   : constant Natural := 3 + I * 4;
            Raw_H : constant Unsigned_16 :=
              Read_LE16 (Frame (Frame'First + Off), Frame (Frame'First + Off + 1)) and 16#0FFF#;
            N     : constant Natural :=
              Natural (Read_LE16 (Frame (Frame'First + Off + 2),
                                  Frame (Frame'First + Off + 3)));
         begin
            if N >= 65_535 - Acc then
               Acc := 65_535;
            else
               Acc := Acc + N;
            end if;
            if List.Count < Max_Completed_Handles and then Raw_H <= 16#0EFF# then
               List.Count := List.Count + 1;
               List.Items (List.Count) := (Handle => Conn_Handle (Raw_H), Completed => N);
            end if;
         end;
      end loop;
      List.Total_Completed := Acc;
      Status := OK;
   end Decode_Num_Completed_Packets_Per_Handle;

   procedure Build_RTL_Download_Fragment
     (Fragment_Seq : Natural;
      Is_Last      : Boolean;
      Chunk        : Octet_Array;
      Packet       : out HCI_Command_Packet;
      Status       : out Decode_Status)
   is
      Wire_Index : Octet;
   begin
      Packet := (Length => 0, Data => [others => 0]);
      if Chunk'Length = 0 or else Chunk'Length > RTL_Max_Fragment_Payload then
         Status := Buffer_Too_Small;
         return;
      end if;

      --  Realtek btrtl.c protocol: 0 -> 0x00, 1..127 -> 0x01..0x7F,
      --  128 -> 0x01 (never re-emit 0x00 mid-stream), bit 7 = last.
      Wire_Index :=
        (if Fragment_Seq = 0 then Octet (0)
         else Octet (((Fragment_Seq - 1) mod 127) + 1));
      if Is_Last then
         Wire_Index := Wire_Index or 16#80#;
      end if;

      Packet.Data (1) := LE16_Lo (Unsigned_16 (Op_RTL_Download_Fragment));
      Packet.Data (2) := LE16_Hi (Unsigned_16 (Op_RTL_Download_Fragment));
      Packet.Data (3) := Octet (1 + Chunk'Length);
      Packet.Data (4) := Wire_Index;

      for I in 0 .. Chunk'Length - 1 loop
         pragma Loop_Invariant (I < Chunk'Length);
         pragma Loop_Invariant
           (Packet.Data (1) = LE16_Lo (Unsigned_16 (Op_RTL_Download_Fragment)));
         pragma Loop_Invariant
           (Packet.Data (2) = LE16_Hi (Unsigned_16 (Op_RTL_Download_Fragment)));
         pragma Loop_Invariant (Natural (Packet.Data (3)) = 1 + Chunk'Length);
         Packet.Data (5 + I) := Chunk (Chunk'First + I);
      end loop;

      Packet.Length := 4 + Chunk'Length;
      Status := OK;
   end Build_RTL_Download_Fragment;

end CuBit.Bluetooth_HCI;
