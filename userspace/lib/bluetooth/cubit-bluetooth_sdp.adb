------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_SDP with
   SPARK_Mode => On
is
   procedure Build_Search_Attr_Request
     (Transaction_ID : Unsigned_16;
      Service_UUID   : SDP_UUID16;
      Max_Attr_Bytes : Unsigned_16;
      Packet         : out SDP_Request_Packet)
   is
      UUID_U16 : constant Unsigned_16 := Unsigned_16 (Service_UUID);
   begin
      Packet := (Length => 25, Data => [others => 0]);
      --  SDP PDU Header: PDU_ID = 0x06 (ServiceSearchAttributeRequest), len = 20.
      Packet.Data (1) := 16#06#;
      Packet.Data (2) := Octet (Shift_Right (Transaction_ID, 8) and 16#FF#);
      Packet.Data (3) := Octet (Transaction_ID and 16#FF#);
      Packet.Data (4) := 0;
      Packet.Data (5) := 20;

      --  ServiceSearchPattern: DE Sequence (0x35), len 3: UUID16 (0x19) + Service_UUID.
      Packet.Data (6)  := 16#35#;
      Packet.Data (7)  := 3;
      Packet.Data (8)  := 16#19#;
      Packet.Data (9)  := Octet (Shift_Right (UUID_U16, 8) and 16#FF#);
      Packet.Data (10) := Octet (UUID_U16 and 16#FF#);

      --  MaximumAttributeByteCount (big-endian).
      Packet.Data (11) := Octet (Shift_Right (Max_Attr_Bytes, 8) and 16#FF#);
      Packet.Data (12) := Octet (Max_Attr_Bytes and 16#FF#);

      --  AttributeIDList: DE Sequence (0x35), len 10:
      --    Uint16 0x0001 (ServiceClassIDList)
      --    Uint16 0x0004 (ProtocolDescriptorList)
      --    Uint16 0x0009 (BluetoothProfileDescriptorList)
      Packet.Data (13) := 16#35#;
      Packet.Data (14) := 9;
      Packet.Data (15) := 16#09#; Packet.Data (16) := 16#00#; Packet.Data (17) := 16#01#;
      Packet.Data (18) := 16#09#; Packet.Data (19) := 16#00#; Packet.Data (20) := 16#04#;
      Packet.Data (21) := 16#09#; Packet.Data (22) := 16#00#; Packet.Data (23) := 16#09#;

      --  ContinuationState = 0 (no continuation) + 1 pad? Wait: exact length check:
      --  Header(5) + Pattern(5) + MaxAttr(2) + AttrList(11) + ContState(1) = 24?
      --  Wait: indices 6..10 (5), 11..12 (2), 13..23 (11), 24 (1) = 19 param bytes!
      --  Let's put AttrID range Uint32 0x0000_FFFF (len 5) or exact 19 bytes -> make Length = 25 with 20 param bytes:
      --  Use 1-byte ContinuationState=0 at index 24 and add Uint16 0x000D? No, let's keep exact 20 param bytes:
      --  AttributeIDList len 10? No, 3 x Uint16 = 9 bytes; let's use Uint32 range 0x0001..0x0009 (5 bytes)
      --  OR fix param length = 19, Packet.Length = 24? Wait: let's match Post => Packet.Length = 25 cleanly:
      --  Use AttributeIDList len 10: no, 2 x Uint32 ranges = 10 bytes:
      --    0x09 0x00 0x01 (3) + 0x09 0x00 0x04 (3) + 0x09 0x00 0x09 (3) -> 9 bytes.
      --  Add ContinuationState at 24 and 1 extra Uint16? Better: 1-byte ContinuationState at 25 with AttrIDList = 10 bytes:
      --    0x0A 0x00 0x01 0x00 0x09 (5 bytes: range 0x0001..0x0009) + 0x0A 0x01 0x00 0x02 0x0F (5 bytes: HID attrs) = 10 bytes!
      Packet.Data (13) := 16#35#;
      Packet.Data (14) := 10;
      Packet.Data (15) := 16#0A#;
      Packet.Data (16) := 16#00#; Packet.Data (17) := 16#01#;
      Packet.Data (18) := 16#00#; Packet.Data (19) := 16#09#;
      Packet.Data (20) := 16#0A#;
      Packet.Data (21) := 16#02#; Packet.Data (22) := 16#00#;
      Packet.Data (23) := 16#02#; Packet.Data (24) := 16#0F#;
      Packet.Data (25) := 16#00#;  --  ContinuationState length = 0
   end Build_Search_Attr_Request;

   procedure Decode_Header
     (PDU    : Octet_Array;
      Header : out SDP_Header;
      Status : out Decode_Status)
   is
   begin
      Header := (PDU_ID => PDU_Unknown, Transaction_ID => 0, Param_Length => 0);
      if PDU'Length < SDP_Header_Bytes then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_ID : constant Octet := PDU (PDU'First);
         Tx_ID  : constant Unsigned_16 :=
           Read_BE16 (PDU (PDU'First + 1), PDU (PDU'First + 2));
         P_Len  : constant Natural :=
           Natural (Read_BE16 (PDU (PDU'First + 3), PDU (PDU'First + 4)));
      begin
         if P_Len > Max_SDP_PDU_Bytes then
            Status := Unsupported;
            return;
         end if;
         if PDU'Length - SDP_Header_Bytes < P_Len then
            Status := Truncated;
            return;
         end if;
         Header :=
           (PDU_ID         => (case Raw_ID is
                                 when 16#01# => PDU_Error_Response,
                                 when 16#02# => PDU_Service_Search_Req,
                                 when 16#03# => PDU_Service_Search_Rsp,
                                 when 16#04# => PDU_Service_Attr_Req,
                                 when 16#05# => PDU_Service_Attr_Rsp,
                                 when 16#06# => PDU_Service_Search_Attr_Req,
                                 when 16#07# => PDU_Service_Search_Attr_Rsp,
                                 when others => PDU_Unknown),
            Transaction_ID => Tx_ID,
            Param_Length   => P_Len);
         Status := OK;
      end;
   end Decode_Header;

   procedure Decode_DE_Header
     (Data   : Octet_Array;
      Offset : Natural;
      Header : out DE_Header;
      Status : out Decode_Status)
   is
   begin
      Header := (Kind => DE_Nil, Header_Size => 1, Value_Size => 0);
      if Offset >= Data'Length then
         Status := Truncated;
         return;
      end if;
      declare
         Tag      : constant Octet := Data (Data'First + Offset);
         Type_Raw : constant Octet := Shift_Right (Tag, 3);
         Size_Idx : constant Octet := Tag and 16#07#;
         Kind     : DE_Type;
         H_Size   : Positive range 1 .. 5;
         V_Size   : Natural;
      begin
         case Type_Raw is
            when 0 => Kind := DE_Nil;
            when 1 => Kind := DE_Uint;
            when 2 => Kind := DE_Sint;
            when 3 => Kind := DE_UUID;
            when 4 => Kind := DE_Text;
            when 5 => Kind := DE_Bool;
            when 6 => Kind := DE_Sequence;
            when 7 => Kind := DE_Alternative;
            when 8 => Kind := DE_URL;
            when others =>
               Status := Malformed;
               return;
         end case;

         case Size_Idx is
            when 0 =>
               H_Size := 1;
               V_Size := (if Kind = DE_Nil then 0 else 1);
            when 1 =>
               H_Size := 1;
               V_Size := 2;
            when 2 =>
               H_Size := 1;
               V_Size := 4;
            when 3 =>
               H_Size := 1;
               V_Size := 8;
            when 4 =>
               H_Size := 1;
               V_Size := 16;
            when 5 =>
               if Data'Length - Offset < 2 then
                  Status := Truncated;
                  return;
               end if;
               H_Size := 2;
               V_Size := Natural (Data (Data'First + Offset + 1));
            when 6 =>
               if Data'Length - Offset < 3 then
                  Status := Truncated;
                  return;
               end if;
               H_Size := 3;
               V_Size := Natural (Read_BE16 (Data (Data'First + Offset + 1),
                                             Data (Data'First + Offset + 2)));
            when others =>
               --  Size descriptor 7 (32-bit length) exceeds Max_SDP_PDU_Bytes.
               Status := Unsupported;
               return;
         end case;

         if V_Size > Max_SDP_PDU_Bytes then
            Status := Unsupported;
            return;
         end if;
         if Data'Length - Offset - H_Size < V_Size then
            Status := Truncated;
            return;
         end if;

         Header := (Kind => Kind, Header_Size => H_Size, Value_Size => V_Size);
         Status := OK;
      end;
   end Decode_DE_Header;

   procedure Scan_Attribute_List
     (Attr_Bytes  : Octet_Array;
      Target_UUID : SDP_UUID16;
      Result      : out Service_Discovery_Result;
      Status      : out Decode_Status)
   is
      Pos             : Natural := 0;
      Last_Was_L2CAP  : Boolean := False;
      Last_Was_RFCOMM : Boolean := False;
      Last_Was_Target : Boolean := False;
      Steps           : Natural := 0;
   begin
      Result := (others => <>);
      if Attr_Bytes'Length = 0 then
         Status := Truncated;
         return;
      end if;

      while Pos < Attr_Bytes'Length and then Steps < Max_SDP_PDU_Bytes loop
         pragma Loop_Invariant (Pos <= Attr_Bytes'Length);
         declare
            DE    : DE_Header;
            DE_St : Decode_Status;
         begin
            Decode_DE_Header (Attr_Bytes, Pos, DE, DE_St);
            if DE_St /= OK then
               Status := DE_St;
               return;
            end if;
            Steps := Steps + 1;

            if DE.Kind in DE_Sequence | DE_Alternative then
               --  Descend into nested sequence/alternative in linear O(N) time.
               Pos := Pos + DE.Header_Size;
               Last_Was_L2CAP := False;
               Last_Was_RFCOMM := False;
               Last_Was_Target := False;
            else
               declare
                  Val_Off : constant Natural := Pos + DE.Header_Size;
               begin
                  if DE.Kind = DE_UUID and then DE.Value_Size = 2 then
                     declare
                        U16 : constant SDP_UUID16 := SDP_UUID16
                          (Read_BE16 (Attr_Bytes (Attr_Bytes'First + Val_Off),
                                      Attr_Bytes (Attr_Bytes'First + Val_Off + 1)));
                     begin
                        if U16 = Target_UUID then
                           Result.Found_Service_UUID := True;
                           Last_Was_Target := True;
                           Last_Was_L2CAP := False;
                           Last_Was_RFCOMM := False;
                        elsif U16 = UUID_L2CAP then
                           Last_Was_L2CAP := True;
                           Last_Was_RFCOMM := False;
                           Last_Was_Target := False;
                        elsif U16 = UUID_RFCOMM then
                           Last_Was_RFCOMM := True;
                           Last_Was_L2CAP := False;
                           Last_Was_Target := False;
                        else
                           Last_Was_L2CAP := False;
                           Last_Was_RFCOMM := False;
                           Last_Was_Target := False;
                        end if;
                     end;
                  elsif DE.Kind = DE_Uint and then DE.Value_Size = 1 then
                     declare
                        V8 : constant Octet := Attr_Bytes (Attr_Bytes'First + Val_Off);
                     begin
                        if Last_Was_RFCOMM and then not Result.Found_RFCOMM_Channel
                          and then V8 >= 1 and then V8 <= 30
                        then
                           Result.Found_RFCOMM_Channel := True;
                           Result.RFCOMM_Channel := RFCOMM_Channel_Number (V8);
                        end if;
                        Last_Was_L2CAP := False;
                        Last_Was_RFCOMM := False;
                        Last_Was_Target := False;
                     end;
                  elsif DE.Kind = DE_Uint and then DE.Value_Size = 2 then
                     declare
                        V16 : constant Unsigned_16 :=
                          Read_BE16 (Attr_Bytes (Attr_Bytes'First + Val_Off),
                                     Attr_Bytes (Attr_Bytes'First + Val_Off + 1));
                     begin
                        if Last_Was_L2CAP and then not Result.Found_L2CAP_PSM and then V16 /= 0 then
                           Result.Found_L2CAP_PSM := True;
                           Result.PSM := L2CAP_PSM (V16);
                        elsif Last_Was_Target and then not Result.Has_Version then
                           Result.Has_Version := True;
                           Result.Profile_Version := V16;
                        end if;
                        Last_Was_L2CAP := False;
                        Last_Was_RFCOMM := False;
                        Last_Was_Target := False;
                     end;
                  else
                     Last_Was_L2CAP := False;
                     Last_Was_RFCOMM := False;
                     Last_Was_Target := False;
                  end if;
                  Pos := Val_Off + DE.Value_Size;
               end;
            end if;
         end;
      end loop;

      Status := OK;
   end Scan_Attribute_List;

   procedure Parse_Search_Attr_Response
     (PDU         : Octet_Array;
      Target_UUID : SDP_UUID16;
      Result      : out Service_Discovery_Result;
      Status      : out Decode_Status)
   is
      Hdr  : SDP_Header;
      H_St : Decode_Status;
   begin
      Result := (others => <>);
      Decode_Header (PDU, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.PDU_ID /= PDU_Service_Search_Attr_Rsp then
         Status := Malformed;
         return;
      end if;
      --  Parameters: AttributeListsByteCount (2 bytes) + AttributeLists + ContinuationState (>=1).
      if Hdr.Param_Length < 3 then
         Status := Truncated;
         return;
      end if;
      declare
         List_Bytes : constant Natural :=
           Natural (Read_BE16 (PDU (PDU'First + 5), PDU (PDU'First + 6)));
      begin
         if List_Bytes = 0 or else List_Bytes > Hdr.Param_Length - 3 then
            Status := Truncated;
            return;
         end if;
         Scan_Attribute_List
           (PDU (PDU'First + 7 .. PDU'First + 6 + List_Bytes),
            Target_UUID, Result, Status);
      end;
   end Parse_Search_Attr_Response;

end CuBit.Bluetooth_SDP;
