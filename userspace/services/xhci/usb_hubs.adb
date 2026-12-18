package body USB_Hubs with SPARK_Mode is
   --  USB 2.0 11.23.2.1: seven fixed bytes, then DeviceRemovable (one bit
   --  per port plus reserved bit zero), then PortPwrCtrlMask. The mask is
   --  obsolete (USB 1.0 compatibility) and unused here; devices size it
   --  differently (QEMU's eight-port hub sends ceil (ports / 8) bytes, ten
   --  in all), so it may be absent or up to DeviceRemovable's width.
   --  USB 3.2 10.15.2.1 (Table 10-5): twelve fixed bytes (bDescriptorType = 0x2A),
   --  at most 15 downstream ports, no Transaction Translator fields.
   Fixed_Bytes           : constant := 7;
   SuperSpeed_Bytes      : constant := 12;
   SuperSpeed_Max_Ports  : constant := 15;
   Hub_Descriptor        : constant := 16#29#;
   SS_Hub_Descriptor     : constant := 16#2A#;
   Shortest              : constant := Fixed_Bytes + 1;
   Longest               : constant := Fixed_Bytes + 2 * 32;

   --  SuperSpeed hub port link states (USB 3.2 Table 10-10, bits 8..5).
   Link_U0         : constant Unsigned_16 := 0;
   Link_Inactive   : constant Unsigned_16 := 6;
   Link_Polling    : constant Unsigned_16 := 7;
   Link_Recovery   : constant Unsigned_16 := 8;
   Link_Hot_Reset  : constant Unsigned_16 := 9;
   Link_Compliance : constant Unsigned_16 := 10;

   procedure Decode (Data : Bytes; Value : out Descriptor; Result : out Decode_Result) is
   begin
      Value := (others => <>);
      Result := Malformed;
      if Data'Length not in Shortest .. Longest then return; end if;
      declare
         Frame : constant Bytes (1 .. Data'Length) := Data;
         Ports : constant Natural := Natural (Frame (3));
         Characteristics : constant Unsigned_16 :=
           Unsigned_16 (Frame (4)) + 256 * Unsigned_16 (Frame (5));
      begin
         if Frame (2) = SS_Hub_Descriptor then
            if Frame'Length /= SuperSpeed_Bytes
              or else Natural (Frame (1)) /= SuperSpeed_Bytes
              or else Ports not in 1 .. SuperSpeed_Max_Ports
            then
               return;
            end if;
            Value.Kind := SuperSpeed_Hub;
            case Characteristics and 3 is
               when 0 => Value.Power := Ganged;
               when 1 => Value.Power := Individual;
               when others => Value.Power := Always_On;
            end case;
            Value.Ports := Ports;
            Value.Power_Delay_MS := 2 * Natural (Frame (6));
            Value.TT_Think_Time := 0;
            Value.Header_Decode_Latency := Frame (8);
            Value.Hub_Delay_NS :=
              Unsigned_16 (Frame (9)) + 256 * Unsigned_16 (Frame (10));
            Value.Device_Removable :=
              Unsigned_16 (Frame (11)) + 256 * Unsigned_16 (Frame (12));
            Result := Decoded;
            return;
         end if;

         declare
            Removable_Bytes : constant Natural := (Ports + 8) / 8;
         begin
            if Frame (2) /= Hub_Descriptor or else Ports = 0 or else
              Natural (Frame (1)) /= Frame'Length or else
              Natural (Frame (1)) not in
                Fixed_Bytes + Removable_Bytes .. Fixed_Bytes + 2 * Removable_Bytes
            then
               return;
            end if;
            Value.Kind := USB2_Hub;
            case Characteristics and 3 is
               when 0 => Value.Power := Ganged;
               when 1 => Value.Power := Individual;
               when others => Value.Power := Always_On; -- USB2: 1x = no switching.
            end case;
            Value.Ports := Ports;
            Value.Power_Delay_MS := 2 * Natural (Frame (6));
            Value.TT_Think_Time := Natural (Shift_Right (Characteristics, 5) and 3);
            Result := Decoded;
         end;
      end;
   end Decode;

   function Action
     (Status : Unsigned_16; Kind : Hub_Kind := USB2_Hub) return Port_Action
   is
   begin
      if Kind = SuperSpeed_Hub then
         declare
            Link  : constant Unsigned_16 := Shift_Right (Status, 5) and 16#000F#;
            Speed : constant Unsigned_16 := Shift_Right (Status, 10) and 16#0007#;
         begin
            if (Status and 16#0008#) /= 0 then
               return Overcurrent;
            elsif (Status and 16#0200#) = 0 then
               --  USB 3.2 Table 10-10: bit 9 is PORT_POWER (not bit 8).
               return (if (Status and 16#0001#) /= 0 then Power_Required else Disconnected);
            elsif (Status and 16#0010#) /= 0
              or else Link in Link_Polling | Link_Recovery | Link_Hot_Reset
            then
               return Resetting;
            elsif Link in Link_Inactive | Link_Compliance then
               return Warm_Reset_Required;
            elsif (Status and 16#0001#) = 0 then
               return Disconnected;
            elsif Speed /= 0 then
               return Invalid_Status;
            elsif (Status and 16#0002#) = 0 or else Link /= Link_U0 then
               return Reset_Required;
            else
               return Ready;
            end if;
         end;
      end if;

      if (Status and 8) /= 0 then return Overcurrent;
      elsif (Status and 1) = 0 then return Disconnected;
      elsif (Status and 16#0600#) = 16#0600# then return Invalid_Status;
      elsif (Status and 16#0100#) = 0 then return Power_Required;
      elsif (Status and 16#0010#) /= 0 then return Resetting;
      elsif (Status and 2) = 0 or else (Status and 4) /= 0 then return Reset_Required;
      else return Ready;
      end if;
   end Action;

   function Rate
     (Status : Unsigned_16; Kind : Hub_Kind := USB2_Hub) return XHCI_Topology.Speed
   is
   begin
      if Kind = SuperSpeed_Hub then
         return XHCI_Topology.Super_Speed;
      elsif (Status and 16#0400#) /= 0 then
         return XHCI_Topology.High_Speed;
      elsif (Status and 16#0200#) /= 0 then
         return XHCI_Topology.Low_Speed;
      else
         return XHCI_Topology.Full_Speed;
      end if;
   end Rate;

   procedure Next_Change_Feature
     (Change  : in out Unsigned_16;
      Kind    : Hub_Kind;
      Feature : out Unsigned_16;
      Found   : out Boolean)
   is
      Relevant : constant Unsigned_16 := Change and Change_Mask (Kind);
   begin
      Feature := 0;
      Found := False;
      if (Relevant and 16#0001#) /= 0 then
         Change := Change and not 16#0001#;
         Feature := 16;  --  C_PORT_CONNECTION
         Found := True;
      elsif Kind = USB2_Hub and then (Relevant and 16#0002#) /= 0 then
         Change := Change and not 16#0002#;
         Feature := 17;  --  C_PORT_ENABLE
         Found := True;
      elsif Kind = USB2_Hub and then (Relevant and 16#0004#) /= 0 then
         Change := Change and not 16#0004#;
         Feature := 18;  --  C_PORT_SUSPEND
         Found := True;
      elsif (Relevant and 16#0008#) /= 0 then
         Change := Change and not 16#0008#;
         Feature := 19;  --  C_PORT_OVER_CURRENT
         Found := True;
      elsif (Relevant and 16#0010#) /= 0 then
         Change := Change and not 16#0010#;
         Feature := 20;  --  C_PORT_RESET
         Found := True;
      elsif Kind = SuperSpeed_Hub and then (Relevant and 16#0020#) /= 0 then
         Change := Change and not 16#0020#;
         Feature := 29;  --  C_BH_PORT_RESET
         Found := True;
      elsif Kind = SuperSpeed_Hub and then (Relevant and 16#0040#) /= 0 then
         Change := Change and not 16#0040#;
         Feature := 25;  --  C_PORT_LINK_STATE
         Found := True;
      elsif Kind = SuperSpeed_Hub and then (Relevant and 16#0080#) /= 0 then
         Change := Change and not 16#0080#;
         Feature := 26;  --  C_PORT_CONFIG_ERROR
         Found := True;
      end if;
   end Next_Change_Feature;
end USB_Hubs;
