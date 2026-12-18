with Ada.Text_IO;
with Interfaces; use Interfaces;
with USB_Hubs; use USB_Hubs;
with XHCI_Topology;
procedure Hub_Tests is
   Data : Bytes (1 .. 9) := [9, 16#29#, 4, 1, 0, 50, 0, 0, 255];
   Value : Descriptor;
   Result : Decode_Result;
   Short_Eight_Port : constant Bytes :=
     [10, 16#29#, 8, 16#0A#, 0, 1, 0, 0, 0, 255];
   use type XHCI_Topology.Speed;
begin
   Decode (Data, Value, Result);
   pragma Assert (Result = Decoded and Value.Ports = 4);
   pragma Assert (Value.Power = Individual and Value.Power_Delay_MS = 100);
   for Length in 0 .. 7 loop
      Decode (Data (1 .. Length), Value, Result);
      pragma Assert (Result = Malformed);
   end loop;
   Data (3) := 0;
   Decode (Data, Value, Result);
   pragma Assert (Result = Malformed);
   --  QEMU's eight-port hub: DeviceRemovable two bytes (eight ports plus
   --  bit zero), the obsolete PortPwrCtrlMask only one.
   Decode (Short_Eight_Port, Value, Result);
   pragma Assert (Result = Decoded and Value.Ports = 8);
   --  The mask may be absent, but DeviceRemovable may not be short.
   Decode ([9, 16#29#, 8, 16#0A#, 0, 1, 0, 0, 0], Value, Result);
   pragma Assert (Result = Decoded and Value.Ports = 8);
   Decode ([8, 16#29#, 8, 16#0A#, 0, 1, 0, 0], Value, Result);
   pragma Assert (Result = Malformed);
   --  Longer than both bitmaps at full width.
   Decode ([12, 16#29#, 8, 16#0A#, 0, 1, 0, 0, 0, 255, 255, 255], Value, Result);
   pragma Assert (Result = Malformed);
   --  bLength must match the bytes received.
   Decode ([11, 16#29#, 8, 16#0A#, 0, 1, 0, 0, 0, 255], Value, Result);
   pragma Assert (Result = Malformed);
   Data (3) := 16; -- Sixteen ports plus bit zero need three DeviceRemovable bytes.
   Decode (Data, Value, Result);
   pragma Assert (Result = Malformed);
   Data (3) := 4; Data (4) := 3;
   Decode (Data, Value, Result);
   pragma Assert (Result = Decoded and Value.Power = Always_On);
   for Ports in 1 .. 255 loop
      declare
         Frame : Bytes (1 .. 7 + 2 * ((Ports + 8) / 8)) := [others => 0];
      begin
         Frame (1) := Unsigned_8 (Frame'Length);
         Frame (2) := 16#29#;
         Frame (3) := Unsigned_8 (Ports);
         Frame (6) := 255;
         Decode (Frame, Value, Result);
         pragma Assert (Result = Decoded and Value.Ports = Ports);
         pragma Assert (Value.Power_Delay_MS = 510);
      end;
   end loop;
   for Status in Unsigned_16 loop
      if Action (Status) = Ready then
         pragma Assert ((Status and 16#0103#) = 16#0103#);
         pragma Assert ((Status and 16#001C#) = 0);
         pragma Assert ((Status and 16#0600#) /= 16#0600#);
         pragma Assert (Rate (Status) /= XHCI_Topology.Super_Speed);
      end if;
   end loop;
   pragma Assert (Action (16#0101#) = Reset_Required);
   pragma Assert (Action (16#0111#) = Resetting);
   pragma Assert (Action (16#010B#) = Overcurrent);
   pragma Assert (Rate (16#0103#) = XHCI_Topology.Full_Speed);
   pragma Assert (Rate (16#0303#) = XHCI_Topology.Low_Speed);
   pragma Assert (Rate (16#0503#) = XHCI_Topology.High_Speed);

   --  USB 3.0 SuperSpeed hub descriptor (0x2A, 12 bytes, USB 3.2 Table 10-5).
   declare
      SS_Data : Bytes (1 .. 12) :=
        [12, 16#2A#, 4, 16#09#, 0, 50, 0, 16#0A#, 16#20#, 16#01#, 16#06#, 16#00#];
      Change  : Unsigned_16;
      Feature : Unsigned_16;
      Found   : Boolean;
      Count   : Natural := 0;
   begin
      Decode (SS_Data, Value, Result);
      pragma Assert (Result = Decoded and Value.Kind = SuperSpeed_Hub);
      pragma Assert (Value.Ports = 4 and Value.Power = Individual);
      pragma Assert (Value.Power_Delay_MS = 100 and Value.TT_Think_Time = 0);
      pragma Assert (Value.Header_Decode_Latency = 16#0A#);
      pragma Assert (Value.Hub_Delay_NS = 16#0120#);
      pragma Assert (Value.Device_Removable = 16#0006#);

      --  All valid SuperSpeed port counts (1..15) decode; 0 and 16..255 fail.
      for Ports in 1 .. 15 loop
         SS_Data (3) := Unsigned_8 (Ports);
         Decode (SS_Data, Value, Result);
         pragma Assert (Result = Decoded and Value.Kind = SuperSpeed_Hub
                        and Value.Ports = Ports and Value.TT_Think_Time = 0);
      end loop;
      SS_Data (3) := 0;
      Decode (SS_Data, Value, Result);
      pragma Assert (Result = Malformed);
      SS_Data (3) := 16;
      Decode (SS_Data, Value, Result);
      pragma Assert (Result = Malformed);
      SS_Data (3) := 4;
      --  Length mismatch or truncation must fail.
      Decode (SS_Data (1 .. 11), Value, Result);
      pragma Assert (Result = Malformed);
      Decode (SS_Data & Unsigned_8'(0), Value, Result);
      pragma Assert (Result = Malformed);
      SS_Data (1) := 11;
      Decode (SS_Data, Value, Result);
      pragma Assert (Result = Malformed);

      --  SuperSpeed hub port status (USB 3.2 Table 10-10): exhaustive check.
      for Status in Unsigned_16 loop
         if Action (Status, SuperSpeed_Hub) = Ready then
            pragma Assert ((Status and 16#0203#) = 16#0203#);
            pragma Assert ((Status and 16#0018#) = 0);
            pragma Assert ((Shift_Right (Status, 5) and 16#000F#) = 0);
            pragma Assert ((Shift_Right (Status, 10) and 16#0007#) = 0);
            pragma Assert (Rate (Status, SuperSpeed_Hub) = XHCI_Topology.Super_Speed);
         end if;
      end loop;
      --  Auto-trained U0 SuperSpeed port (CCS=1, PED=1, PP=1, PLS=U0, spd=0).
      pragma Assert (Action (16#0203#, SuperSpeed_Hub) = Ready);
      pragma Assert (Rate (16#0203#, SuperSpeed_Hub) = XHCI_Topology.Super_Speed);
      --  Unpowered connected port (bit 9 = 0, bit 0 = 1).
      pragma Assert (Action (16#0001#, SuperSpeed_Hub) = Power_Required);
      --  Powered empty port in Rx.Detect (PP=1, PLS=5).
      pragma Assert (Action (16#02A0#, SuperSpeed_Hub) = Disconnected);
      --  Powered port link-training in Polling (PP=1, PLS=7).
      pragma Assert (Action (16#02E0#, SuperSpeed_Hub) = Resetting);
      --  Powered port stuck in SS.Inactive (PP=1, PLS=6) or Compliance (PLS=10).
      pragma Assert (Action (16#02C0#, SuperSpeed_Hub) = Warm_Reset_Required);
      pragma Assert (Action (16#0340#, SuperSpeed_Hub) = Warm_Reset_Required);
      --  Connected powered port in SS.Disabled (PLS=4, PED=0).
      pragma Assert (Action (16#0281#, SuperSpeed_Hub) = Reset_Required);
      --  Overcurrent overrides other status bits.
      pragma Assert (Action (16#020B#, SuperSpeed_Hub) = Overcurrent);
      --  Non-zero reserved port speed bits when connected and powered.
      pragma Assert (Action (16#0603#, SuperSpeed_Hub) = Invalid_Status);

      --  SuperSpeed change feature iterator pops C_PORT_CONNECTION(16),
      --  C_PORT_OVER_CURRENT(19), C_PORT_RESET(20), C_BH_PORT_RESET(29),
      --  C_PORT_LINK_STATE(25), C_PORT_CONFIG_ERROR(26).
      Change := 16#FFFF#;
      loop
         Next_Change_Feature (Change, SuperSpeed_Hub, Feature, Found);
         exit when not Found;
         Count := Count + 1;
         case Count is
            when 1 => pragma Assert (Feature = 16);
            when 2 => pragma Assert (Feature = 19);
            when 3 => pragma Assert (Feature = 20);
            when 4 => pragma Assert (Feature = 29);
            when 5 => pragma Assert (Feature = 25);
            when 6 => pragma Assert (Feature = 26);
            when others => pragma Assert (False);
         end case;
      end loop;
      pragma Assert (Count = 6 and (Change and Change_Mask (SuperSpeed_Hub)) = 0);
   end;
   Ada.Text_IO.Put_Line ("PASS: USB2 and SuperSpeed hub descriptor and port status");
end Hub_Tests;
