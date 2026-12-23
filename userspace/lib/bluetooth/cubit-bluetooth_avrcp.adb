------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_AVRCP with
   SPARK_Mode => On
is
   --  AVRCP Profile Identifier (0x110E, big-endian in AVCTP header).
   PID_Hi : constant Octet := 16#11#;
   PID_Lo : constant Octet := 16#0E#;

   --  Bluetooth SIG IEEE Company ID (0x001958).
   BT_SIG_0 : constant Octet := 16#00#;
   BT_SIG_1 : constant Octet := 16#19#;
   BT_SIG_2 : constant Octet := 16#58#;

   function Percent_To_Volume (Pct : Natural) return AVRCP_Volume is
   begin
      if Pct = 0 then
         return 0;
      elsif Pct >= 100 then
         return 127;
      else
         return AVRCP_Volume ((Pct * 127 + 50) / 100);
      end if;
   end Percent_To_Volume;

   function Volume_To_Percent (Vol : AVRCP_Volume) return Natural is
      Pct : constant Natural := (Natural (Vol) * 100 + 63) / 127;
   begin
      return Natural'Min (100, Pct);
   end Volume_To_Percent;

   function AVCTP_Hdr_Byte
     (Tx_Label    : AVCTP_Tx_Label;
      Is_Response : Boolean) return Octet
   is
      CR_Bit : constant Octet := (if Is_Response then 16#02# else 16#00#);
   begin
      return Shift_Left (Octet (Tx_Label), 4) or CR_Bit;
   end AVCTP_Hdr_Byte;

   procedure Build_Set_Absolute_Volume
     (Tx_Label : AVCTP_Tx_Label;
      Volume   : AVRCP_Volume;
      Packet   : out AVRCP_Packet)
   is
   begin
      Packet := (Length => 14, Data => [others => 0]);
      --  AVCTP header (Single packet, Command, Profile 0x110E)
      Packet.Data (1)  := AVCTP_Hdr_Byte (Tx_Label, Is_Response => False);
      Packet.Data (2)  := PID_Hi;
      Packet.Data (3)  := PID_Lo;
      --  AV/C header (CONTROL, PANEL subunit 0, VENDOR DEPENDENT)
      Packet.Data (4)  := CType_Control;
      Packet.Data (5)  := Subunit_Panel;
      Packet.Data (6)  := Opcode_Vendor_Dep;
      --  Bluetooth SIG Company ID
      Packet.Data (7)  := BT_SIG_0;
      Packet.Data (8)  := BT_SIG_1;
      Packet.Data (9)  := BT_SIG_2;
      --  AVRCP SetAbsoluteVolume (PDU 0x50, Single, Len=1, Vol=0..127)
      Packet.Data (10) := PDU_Set_Absolute_Volume;
      Packet.Data (11) := 16#00#;
      Packet.Data (12) := 16#00#;
      Packet.Data (13) := 16#01#;
      Packet.Data (14) := Octet (Volume);
   end Build_Set_Absolute_Volume;

   procedure Build_Register_Volume_Changed
     (Tx_Label : AVCTP_Tx_Label;
      Packet   : out AVRCP_Packet)
   is
   begin
      Packet := (Length => 18, Data => [others => 0]);
      Packet.Data (1)  := AVCTP_Hdr_Byte (Tx_Label, Is_Response => False);
      Packet.Data (2)  := PID_Hi;
      Packet.Data (3)  := PID_Lo;
      Packet.Data (4)  := CType_Notify;
      Packet.Data (5)  := Subunit_Panel;
      Packet.Data (6)  := Opcode_Vendor_Dep;
      Packet.Data (7)  := BT_SIG_0;
      Packet.Data (8)  := BT_SIG_1;
      Packet.Data (9)  := BT_SIG_2;
      --  AVRCP RegisterNotification (PDU 0x31, Single, Len=5, Event=0x0D, Interval=0)
      Packet.Data (10) := PDU_Register_Notification;
      Packet.Data (11) := 16#00#;
      Packet.Data (12) := 16#00#;
      Packet.Data (13) := 16#05#;
      Packet.Data (14) := Event_Volume_Changed;
      Packet.Data (15) := 16#00#;
      Packet.Data (16) := 16#00#;
      Packet.Data (17) := 16#00#;
      Packet.Data (18) := 16#00#;
   end Build_Register_Volume_Changed;

   procedure Handle_AVCTP_PDU
     (PDU            : Octet_Array;
      Current_Volume : AVRCP_Volume;
      Action         : out Incoming_Action)
   is
   begin
      Action := (others => <>);
      if PDU'Length < 6 then
         return;
      end if;

      declare
         First       : constant Positive := PDU'First;
         B0          : constant Octet := PDU (First);
         Pkt_Type    : constant Octet := Shift_Right (B0, 2) and 16#03#;
         Is_Response : constant Boolean := (B0 and 16#02#) /= 0;
         Tx_Label    : constant AVCTP_Tx_Label := AVCTP_Tx_Label (Shift_Right (B0, 4) and 16#0F#);
         PID_0       : constant Octet := PDU (First + 1);
         PID_1       : constant Octet := PDU (First + 2);
         CType       : constant Octet := PDU (First + 3) and 16#0F#;
         Subunit     : constant Octet := PDU (First + 4);
         Opcode      : constant Octet := PDU (First + 5);
         R           : AVRCP_Packet := Empty_Packet;
      begin
         --  Only handle single-packet AVRCP (PID 0x110E) frames.
         if Pkt_Type /= 0 or else PID_0 /= PID_Hi or else PID_1 /= PID_Lo then
            return;
         end if;

         if Is_Response then
            --  Response to our SetAbsoluteVolume or RegisterNotification.
            if Opcode = Opcode_Vendor_Dep and then PDU'Length >= 14
              and then PDU (First + 6) = BT_SIG_0
              and then PDU (First + 7) = BT_SIG_1
              and then PDU (First + 8) = BT_SIG_2
            then
               declare
                  PDU_ID : constant Octet := PDU (First + 9);
               begin
                  if PDU_ID = PDU_Set_Absolute_Volume
                    and then CType = CType_Accepted
                  then
                     Action.Has_Volume := True;
                     Action.Volume := AVRCP_Volume (PDU (First + 13) and 16#7F#);
                  elsif PDU_ID = PDU_Register_Notification
                    and then PDU'Length >= 15
                    and then (CType = CType_Interim or else CType = CType_Changed)
                    and then PDU (First + 13) = Event_Volume_Changed
                  then
                     Action.Has_Volume := True;
                     Action.Volume := AVRCP_Volume (PDU (First + 14) and 16#7F#);
                     Action.Is_Vol_Changed := (CType = CType_Changed);
                  end if;
               end;
            end if;
            return;
         end if;

         --  Incoming AV/C Command from peer: build matching AVCTP Response.
         R.Data (1) := AVCTP_Hdr_Byte (Tx_Label, Is_Response => True);
         R.Data (2) := PID_Hi;
         R.Data (3) := PID_Lo;
         R.Data (5) := Subunit;
         R.Data (6) := Opcode;

         if Opcode = Opcode_Unit_Info and then PDU'Length >= 11 then
            R.Length := 11;
            R.Data (4) := CType_Stable;
            R.Data (5) := Subunit_Unit;
            R.Data (7) := 16#07#;
            R.Data (8) := Subunit_Panel;
            R.Data (9) := BT_SIG_0;
            R.Data (10) := BT_SIG_1;
            R.Data (11) := BT_SIG_2;
            Action.Has_Reply := True;
            Action.Reply := R;
            return;
         elsif Opcode = Opcode_Subunit_Info and then PDU'Length >= 11 then
            R.Length := 11;
            R.Data (4) := CType_Stable;
            R.Data (5) := Subunit_Unit;
            R.Data (7) := PDU (First + 6);
            R.Data (8) := Subunit_Panel;
            R.Data (9) := 16#FF#;
            R.Data (10) := 16#FF#;
            R.Data (11) := 16#FF#;
            Action.Has_Reply := True;
            Action.Reply := R;
            return;
         elsif Opcode = Opcode_Passthrough and then PDU'Length >= 8 then
            R.Length := 8;
            R.Data (4) := CType_Accepted;
            R.Data (7) := PDU (First + 6);
            R.Data (8) := 16#00#;
            Action.Has_Reply := True;
            Action.Reply := R;
            return;
         elsif Opcode = Opcode_Vendor_Dep and then PDU'Length >= 14
           and then PDU (First + 6) = BT_SIG_0
           and then PDU (First + 7) = BT_SIG_1
           and then PDU (First + 8) = BT_SIG_2
         then
            R.Data (7) := BT_SIG_0;
            R.Data (8) := BT_SIG_1;
            R.Data (9) := BT_SIG_2;
            declare
               PDU_ID : constant Octet := PDU (First + 9);
            begin
               R.Data (10) := PDU_ID;
               R.Data (11) := 16#00#;
               if PDU_ID = PDU_Get_Capabilities then
                  declare
                     Cap_ID : constant Octet := PDU (First + 13);
                  begin
                     if Cap_ID = 16#02# then
                        --  Company ID list: 1 entry (Bluetooth SIG 0x001958).
                        R.Length := 18;
                        R.Data (4)  := CType_Stable;
                        R.Data (12) := 16#00#;
                        R.Data (13) := 16#05#;
                        R.Data (14) := 16#02#;
                        R.Data (15) := 16#01#;
                        R.Data (16) := BT_SIG_0;
                        R.Data (17) := BT_SIG_1;
                        R.Data (18) := BT_SIG_2;
                     elsif Cap_ID = 16#03# then
                        --  Events supported: 1 entry (EVENT_VOLUME_CHANGED = 0x0D).
                        R.Length := 16;
                        R.Data (4)  := CType_Stable;
                        R.Data (12) := 16#00#;
                        R.Data (13) := 16#03#;
                        R.Data (14) := 16#03#;
                        R.Data (15) := 16#01#;
                        R.Data (16) := Event_Volume_Changed;
                     else
                        R.Length := 14;
                        R.Data (4)  := CType_Rejected;
                        R.Data (12) := 16#00#;
                        R.Data (13) := 16#01#;
                        R.Data (14) := 16#01#;  --  Invalid parameter
                     end if;
                     Action.Has_Reply := True;
                     Action.Reply := R;
                     return;
                  end;
               elsif PDU_ID = PDU_Register_Notification
                 and then PDU (First + 13) = Event_Volume_Changed
               then
                  R.Length := 15;
                  R.Data (4)  := CType_Interim;
                  R.Data (12) := 16#00#;
                  R.Data (13) := 16#02#;
                  R.Data (14) := Event_Volume_Changed;
                  R.Data (15) := Octet (Current_Volume);
                  Action.Has_Reply := True;
                  Action.Reply := R;
                  return;
               elsif PDU_ID = PDU_Set_Absolute_Volume then
                  declare
                     Vol : constant AVRCP_Volume :=
                       AVRCP_Volume (PDU (First + 13) and 16#7F#);
                  begin
                     R.Length := 14;
                     R.Data (4)  := CType_Accepted;
                     R.Data (12) := 16#00#;
                     R.Data (13) := 16#01#;
                     R.Data (14) := Octet (Vol);
                     Action.Has_Reply := True;
                     Action.Reply := R;
                     Action.Has_Volume := True;
                     Action.Volume := Vol;
                     return;
                  end;
               else
                  R.Length := 14;
                  R.Data (4)  := CType_Not_Implemented;
                  R.Data (12) := 16#00#;
                  R.Data (13) := 16#01#;
                  R.Data (14) := 16#00#;
                  Action.Has_Reply := True;
                  Action.Reply := R;
                  return;
               end if;
            end;
         else
            --  Unknown opcode: reply NOT IMPLEMENTED so peer doesn't stall.
            R.Length := 6;
            R.Data (4) := CType_Not_Implemented;
            Action.Has_Reply := True;
            Action.Reply := R;
         end if;
      end;
   end Handle_AVCTP_PDU;

end CuBit.Bluetooth_AVRCP;
