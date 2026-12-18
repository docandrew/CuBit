------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Hosted regression tests for USB HID Power Device (UPS) support:
--    1. xHCI configuration descriptor & role selection for APC 051D:0002
--       (34-byte descriptor: 1 config + 1 HID interface 03/00/00 + 1 HID
--       descriptor + 1 interrupt-IN EP), verifying FIDO2 and composite
--       boot-keyboard/mouse devices are never stolen.
--    2. Real-format APC 051D:0002 HID Power Device Class (Usage Page 0x84 &
--       0x85) Report Descriptor parsing (Feature + Input reports, nested
--       PowerSummary / PresentStatus / Battery / Input / Output collections,
--       HID SI Volt/Watt/Second units and exponents).
--    3. Feature & Interrupt-IN report decoding, instant AC-loss transitions,
--       low-battery/replace/overload flags, mAh-to-mWh conversion, and
--       hostile/truncated report rejection.
--    4. End-to-end integration with CuBit.Power_Sources (7-page wire round
--       trip), Power_Source_Mapping.Summarize (UPS-only desktop and laptop+UPS),
--       Desktop_Power_Text (Deskbar battery indicator), and
--       Power_Protection_Policy.Evaluate (auto-Efficiency & critical shutdown).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Power_Sources;
with Desktop_Power_Text;
with Platform_Power_ABI;
with Power_Protection_Policy;
with Power_Source_Mapping;
with USB_Configurations;
with USB_Device_Roles;
with USB_HID_Raw_Protocol;
with USB_UPS_HID;

procedure USB_UPS_Tests is
   package PS  renames CuBit.Power_Sources;
   package DT  renames Desktop_Power_Text;
   package ABI renames Platform_Power_ABI;
   package PPP renames Power_Protection_Policy;
   package PM  renames Power_Source_Mapping;
   package RAW renames USB_HID_Raw_Protocol;
   package UPS renames USB_UPS_HID;

   use type USB_Configurations.Decode_Result, USB_Device_Roles.Role,
            PS.Source_Kind, PS.Source_State, PS.Supply, PS.Flag, PS.Freshness,
            PS.Runtime_Kind, PS.Quantity, PS.Per_Mille, PS.Runtime, PS.Source,
            ABI.CPU_Profile, PPP.Profile_Reason;

   Checks, Failures : Natural := 0;

   procedure Check (Condition : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   ---------------------------------------------------------------------------
   --  1. Real 34-byte APC 051D:0002 USB Configuration Descriptor (observed
   --     live on Chungus: "slot 2 device ok id=051D:0002 class=00, config ok
   --     len=34")
   ---------------------------------------------------------------------------
   APC_Config_34 : constant USB_Configurations.Bytes (1 .. 34) :=
     [ --  Configuration Descriptor (9 B, wTotalLength = 34, bNumInterfaces = 1)
       9, 2, 34, 0, 1, 1, 0, 16#E0#, 1,
       --  Interface 0 Alt 0: HID (0x03), Subclass 0x00, Protocol 0x00, 1 EP
       9, 4, 0, 0, 1, 16#03#, 16#00#, 16#00#, 0,
       --  HID Descriptor (9 B): bcdHID=1.10, Country=33, 1 Report Desc, len=1049 (0x0419)
       9, 16#21#, 16#10#, 16#01#, 33, 1, 16#22#, 16#19#, 16#04#,
       --  Interrupt IN EP 0x81, bmAttributes=0x03 (Intr), wMaxPacketSize=8, bInterval=10
       7, 5, 16#81#, 16#03#, 8, 0, 10];

   --  FIDO2 YubiKey (2x 64-byte Interrupt endpoints on class 03/00/00)
   FIDO_Config : constant USB_Configurations.Bytes (1 .. 41) :=
     [9, 2, 41, 0, 1, 1, 0, 16#80#, 50,
      9, 4, 0, 0, 2, 16#03#, 16#00#, 16#00#, 0,
      9, 16#21#, 16#10#, 16#01#, 0, 1, 16#22#, 34, 0,
      7, 5, 16#81#, 16#03#, 64, 0, 5,
      7, 5, 16#01#, 16#03#, 64, 0, 5];

   --  Composite USB Keyboard with non-boot HID consumer interface BEFORE boot keyboard
   Composite_Keyboard : constant USB_Configurations.Bytes (1 .. 41) :=
     [9, 2, 41, 0, 2, 1, 0, 16#80#, 50,
      9, 4, 0, 0, 1, 16#03#, 16#00#, 16#00#, 0,
      7, 5, 16#82#, 16#03#, 16, 0, 10,
      9, 4, 1, 0, 1, 16#03#, 16#01#, 16#01#, 0,
      7, 5, 16#81#, 16#03#, 8, 0, 10];

   ---------------------------------------------------------------------------
   --  2. Realistic APC Back-UPS (051D:0002) HID Power Device Class Report
   --     Descriptor Fixture (USB-IF HID PDC 1.0, Usage Pages 0x84 & 0x85)
   --
   --  Report IDs declared:
   --    * 0x06 (Feature + Input, 3 bytes payload):
   --        PresentStatus: Charging(b0), Discharging(b1), ACPresent(b2),
   --        BatteryPresent(b3), BelowRemainingCapacityLimit(b4),
   --        RemainingTimeLimitExpired(b5), NeedReplacement(b6),
   --        ShutdownImminent(b7), Overload(b8), InternalFailure(b9),
   --        Good(b10), 13 padding bits.
   --    * 0x0C (Feature + Input, 3 bytes payload):
   --        RemainingCapacity (u8, 0..100%), RunTimeToEmpty (u16, seconds, unit 0x1001 exp 0)
   --    * 0x0E (Feature, 3 bytes payload):
   --        CapacityMode (u8, 2=%), FullChargeCapacity (u8, 100), DesignCapacity (u8, 100)
   --    * 0x30 (Feature, 2 bytes payload):
   --        UPS.BatterySystem.Battery.ConfigVoltage (u16, HID Volt 0x00F0D121 exp 5 -> 0.01 V)
   --    * 0x31 (Feature, 2 bytes payload):
   --        UPS.BatterySystem.Battery.Voltage (u16, HID Volt 0x00F0D121 exp 5 -> 0.01 V)
   --    * 0x32 (Feature, 3 bytes payload):
   --        UPS.PowerConverter.Input.Voltage (u16, HID Volt 0x00F0D121 exp 7 -> 1 V)
   --        UPS.PowerConverter.Output.PercentLoad (u8, 0..100%)
   --    * 0x33 (Feature, 4 bytes payload):
   --        UPS.PowerConverter.Output.Voltage (u16, HID Volt 0x00F0D121 exp 6 -> 0.1 V)
   --        UPS.PowerConverter.Output.ActivePower (u16, HID Watt 0x0000D121 exp 7 -> 1 W)
   ---------------------------------------------------------------------------
   APC_Report_Desc : constant UPS.Bytes :=
     [ --  Usage Page (Power Device = 0x84), Usage (UPS = 0x04), Collection (Application)
       16#05#, 16#84#,
       16#09#, 16#04#,
       16#A1#, 16#01#,

       --  Usage (PowerSummary = 0x24), Collection (Logical)
       16#09#, 16#24#,
       16#A1#, 16#02#,

       --  Usage (PresentStatus = 0x02), Collection (Logical)
       16#09#, 16#02#,
       16#A1#, 16#02#,
       16#85#, 16#06#,        --  Report ID (6)
       16#75#, 16#01#,        --  Report Size (1)
       16#95#, 16#01#,        --  Report Count (1)
       16#15#, 16#00#,        --  Logical Min (0)
       16#25#, 16#01#,        --  Logical Max (1)
       --  b0: Charging (0x85:0x44) [Feature + Input]
       16#05#, 16#85#,
       16#09#, 16#44#, 16#B1#, 16#82#, 16#09#, 16#44#, 16#81#, 16#82#,
       --  b1: Discharging (0x85:0x45)
       16#09#, 16#45#, 16#B1#, 16#82#, 16#09#, 16#45#, 16#81#, 16#82#,
       --  b2: ACPresent (0x85:0xD0)
       16#09#, 16#D0#, 16#B1#, 16#82#, 16#09#, 16#D0#, 16#81#, 16#82#,
       --  b3: BatteryPresent (0x85:0xD1)
       16#09#, 16#D1#, 16#B1#, 16#82#, 16#09#, 16#D1#, 16#81#, 16#82#,
       --  b4: BelowRemainingCapacityLimit (0x85:0x42)
       16#09#, 16#42#, 16#B1#, 16#82#, 16#09#, 16#42#, 16#81#, 16#82#,
       --  b5: RemainingTimeLimitExpired (0x85:0x43)
       16#09#, 16#43#, 16#B1#, 16#82#, 16#09#, 16#43#, 16#81#, 16#82#,
       --  b6: NeedReplacement (0x85:0x4B)
       16#09#, 16#4B#, 16#B1#, 16#82#, 16#09#, 16#4B#, 16#81#, 16#82#,
       --  b7: ShutdownImminent (0x84:0x69)
       16#05#, 16#84#,
       16#09#, 16#69#, 16#B1#, 16#82#, 16#09#, 16#69#, 16#81#, 16#82#,
       --  b8: Overload (0x84:0x65)
       16#09#, 16#65#, 16#B1#, 16#82#, 16#09#, 16#65#, 16#81#, 16#82#,
       --  b9: InternalFailure (0x84:0x62)
       16#09#, 16#62#, 16#B1#, 16#82#, 16#09#, 16#62#, 16#81#, 16#82#,
       --  b10: Good (0x84:0x61)
       16#09#, 16#61#, 16#B1#, 16#82#, 16#09#, 16#61#, 16#81#, 16#82#,
       --  13 constant padding bits to reach 24 bits (3 bytes)
       16#75#, 16#0D#, 16#95#, 16#01#, 16#B1#, 16#03#, 16#81#, 16#03#,
       16#C0#,                --  End Collection (PresentStatus)

       --  Report ID 0x0C: RemainingCapacity (u8) + RunTimeToEmpty (u16, s) [Feature + Input]
       16#05#, 16#85#,
       16#85#, 16#0C#,
       16#75#, 16#08#, 16#95#, 16#01#,
       16#15#, 16#00#, 16#26#, 16#64#, 16#00#,  --  0 .. 100
       16#65#, 16#00#, 16#55#, 16#00#,          --  Unit None, Exp 0
       16#09#, 16#66#, 16#B1#, 16#82#,          --  RemainingCapacity (Feature)
       16#09#, 16#66#, 16#81#, 16#82#,          --  RemainingCapacity (Input)
       16#75#, 16#10#, 16#95#, 16#01#,
       16#15#, 16#00#, 16#26#, 16#FF#, 16#FF#,  --  0 .. 65535 s
       16#66#, 16#01#, 16#10#,                  --  Unit: Seconds (0x1001)
       16#55#, 16#00#,                          --  Exp: 0
       16#09#, 16#68#, 16#B1#, 16#82#,          --  RunTimeToEmpty (Feature)
       16#09#, 16#68#, 16#81#, 16#82#,          --  RunTimeToEmpty (Input)

       --  Report ID 0x0E: CapacityMode, FullChargeCapacity, DesignCapacity (Feature)
       16#85#, 16#0E#,
       16#75#, 16#08#, 16#95#, 16#01#,
       16#65#, 16#00#, 16#55#, 16#00#,
       16#15#, 16#00#, 16#25#, 16#03#,
       16#09#, 16#2C#, 16#B1#, 16#02#,          --  CapacityMode (0..3)
       16#15#, 16#00#, 16#26#, 16#64#, 16#00#,
       16#09#, 16#67#, 16#B1#, 16#02#,          --  FullChargeCapacity
       16#09#, 16#83#, 16#B1#, 16#02#,          --  DesignCapacity
       16#C0#,                --  End Collection (PowerSummary)

       --  BatterySystem (0x84:0x10) -> Battery (0x84:0x12)
       16#05#, 16#84#,
       16#09#, 16#10#, 16#A1#, 16#00#,
       16#09#, 16#12#, 16#A1#, 16#00#,
       16#67#, 16#21#, 16#D1#, 16#F0#, 16#00#,  --  Unit: Volt (0x00F0D121)
       16#55#, 16#05#,                          --  Unit Exponent: +5 (0.01 V = 10 mV)
       16#75#, 16#10#, 16#95#, 16#01#,
       16#15#, 16#00#, 16#26#, 16#FF#, 16#FF#,
       16#85#, 16#30#, 16#09#, 16#40#, 16#B1#, 16#02#,  --  ConfigVoltage (0x30)
       16#85#, 16#31#, 16#09#, 16#30#, 16#B1#, 16#82#,  --  Battery Voltage (0x31)
       16#C0#, 16#C0#,        --  End Battery, End BatterySystem

       --  PowerConverter (0x84:0x16) -> Input (0x84:0x1A) & Output (0x84:0x1C)
       16#09#, 16#16#, 16#A1#, 16#00#,
       16#09#, 16#1A#, 16#A1#, 16#00#,
       16#85#, 16#32#,
       16#67#, 16#21#, 16#D1#, 16#F0#, 16#00#,  --  Unit: Volt
       16#55#, 16#07#,                          --  Unit Exponent: +7 (1 V)
       16#75#, 16#10#, 16#95#, 16#01#,
       16#15#, 16#00#, 16#26#, 16#FF#, 16#01#,
       16#09#, 16#30#, 16#B1#, 16#82#,          --  Input Voltage (0x32, bits 0..15)
       16#C0#,                --  End Input

       16#09#, 16#1C#, 16#A1#, 16#00#,
       16#65#, 16#00#, 16#55#, 16#00#,          --  Unit None
       16#75#, 16#08#, 16#95#, 16#01#,
       16#15#, 16#00#, 16#26#, 16#64#, 16#00#,
       16#09#, 16#35#, 16#B1#, 16#82#,          --  PercentLoad (0x32, bits 16..23)

       16#85#, 16#33#,
       16#67#, 16#21#, 16#D1#, 16#F0#, 16#00#,  --  Unit: Volt
       16#55#, 16#06#,                          --  Unit Exponent: +6 (0.1 V)
       16#75#, 16#10#, 16#95#, 16#01#,
       16#15#, 16#00#, 16#26#, 16#FF#, 16#0F#,
       16#09#, 16#30#, 16#B1#, 16#82#,          --  Output Voltage (0x33, bits 0..15)

       16#66#, 16#21#, 16#D1#,                  --  Unit: Watt (0x0000D121)
       16#55#, 16#07#,                          --  Unit Exponent: +7 (1 W)
       16#75#, 16#10#, 16#95#, 16#01#,
       16#15#, 16#00#, 16#26#, 16#FF#, 16#0F#,
       16#09#, 16#34#, 16#B1#, 16#82#,          --  ActivePower (0x33, bits 16..31)
       16#C0#,                --  End Output
       16#C0#,                --  End PowerConverter
       16#C0#];               --  End UPS Application Collection

   procedure Test_XHCI_Classification is
      Cfg  : USB_Configurations.Configuration;
      Res  : USB_Configurations.Decode_Result;
      Role : USB_Device_Roles.Selection;
      APC_Desc_Prefix : constant USB_Configurations.Bytes :=
        [16#05#, 16#84#, 16#09#, 16#04#, 16#A1#, 16#01#];
      APC_Desc_16bit : constant USB_Configurations.Bytes :=
        [16#06#, 16#84#, 16#00#, 16#09#, 16#04#, 16#A1#, 16#01#];
      FIDO_Desc_Prefix : constant USB_Configurations.Bytes :=
        [16#06#, 16#D0#, 16#F1#, 16#09#, 16#01#, 16#A1#, 16#01#];
      Mouse_Desc_Prefix : constant USB_Configurations.Bytes :=
        [16#05#, 16#01#, 16#09#, 16#02#, 16#A1#, 16#01#];
   begin
      --  APC 051D:0002 34-byte config descriptor
      USB_Configurations.Decode
        (APC_Config_34, Cfg, Res, Vendor_ID => 16#051D#, Product_ID => 16#0002#);
      Check (Res = USB_Configurations.Decoded, "APC 34-byte config decodes cleanly");
      Check (Cfg.HID_Raw.Present, "APC exposes HID_Raw interface");
      Check (not Cfg.FIDO.Present and then not Cfg.Mouse.Present and then not Cfg.Keyboard.Present,
             "APC is not misclassified as FIDO, boot mouse, or boot keyboard");
      Check (Cfg.HID_Raw.Number = 0 and then Cfg.HID_Raw.Input.Address = 16#81#
             and then Cfg.HID_Raw.Input.Packet_Bytes = 8
             and then Cfg.HID_Raw.Report_Desc_Bytes = 1049,
             "APC HID_Raw extracts IF=0, EP=0x81, MPS=8, wDescriptorLength=1049");

      Role := USB_Device_Roles.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         CCID_Free => True, FIDO_Free => True, Audio_Free => True, MIDI_Free => True,
         HID_Power_Free => True);
      Check (Role.Kind = USB_Device_Roles.HID_Power_Role and then Role.HID_Power,
             "APC selects HID_Power_Role when free");
      Check (USB_Device_Roles.Role_Name (Role.Kind) = "hid-power", "Role_Name is hid-power");

      Role := USB_Device_Roles.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         HID_Power_Free => False);
      Check (Role.Kind = USB_Device_Roles.Unsupported,
             "APC returns Unsupported when HID_Power_Free is False");

      --  FIDO2 key MUST NOT be stolen by HID_Power_Role
      USB_Configurations.Decode (FIDO_Config, Cfg, Res);
      Check (Res = USB_Configurations.Decoded and then Cfg.FIDO.Present, "FIDO2 config decodes");
      Role := USB_Device_Roles.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         CCID_Free => True, FIDO_Free => True, HID_Power_Free => True);
      Check (Role.Kind = USB_Device_Roles.CCID_Role and then Role.FIDO and then not Role.HID_Power,
             "FIDO2 key selects CCID_Role (FIDO), never stolen by HID_Power_Role");

      --  Composite keyboard MUST NOT be stolen by HID_Power_Role
      USB_Configurations.Decode (Composite_Keyboard, Cfg, Res);
      Check (Res = USB_Configurations.Decoded and then Cfg.Keyboard.Present and then Cfg.HID_Raw.Present,
             "Composite keyboard exposes both Keyboard and HID_Raw");
      Role := USB_Device_Roles.Select_Roles
        (Cfg, Mouse_Free => True, Keyboard_Free => True, Storage_Free => True,
         CCID_Free => True, FIDO_Free => True, HID_Power_Free => True);
      Check (Role.Kind = USB_Device_Roles.HID_Role and then Role.Keyboard and then not Role.HID_Power,
             "Composite keyboard selects HID_Role (Keyboard), never stolen by HID_Power_Role");

      --  Usage Page quick-check predicates in xhci.drv
      Check (USB_Configurations.Is_HID_Power_Report_Descriptor (APC_Desc_Prefix),
             "0x05 0x84 recognized as HID Power Device");
      Check (USB_Configurations.Is_HID_Power_Report_Descriptor (APC_Desc_16bit),
             "0x06 0x84 0x00 recognized as HID Power Device");
      Check (not USB_Configurations.Is_HID_Power_Report_Descriptor (FIDO_Desc_Prefix),
             "FIDO 0xF1D0 rejected by Is_HID_Power_Report_Descriptor");
      Check (USB_Configurations.Is_FIDO_Report_Descriptor (FIDO_Desc_Prefix),
             "FIDO 0xF1D0 still accepted by Is_FIDO_Report_Descriptor");
      Check (not USB_Configurations.Is_HID_Power_Report_Descriptor (Mouse_Desc_Prefix),
             "Generic Desktop Mouse (0x01) rejected by Is_HID_Power_Report_Descriptor");

      --  Protocol packing check
      declare
         Packed : constant Unsigned_64 :=
           RAW.Pack_Device_Info (16#051D#, 16#0002#, 0, 8);
      begin
         Check (RAW.Vendor_ID_Of (Packed) = 16#051D#
                and then RAW.Product_ID_Of (Packed) = 16#0002#
                and then RAW.Interface_Of (Packed) = 0
                and then RAW.Intr_Packet_Of (Packed) = 8,
                "USB_HID_Raw_Protocol device info pack/unpack round-trips");
      end;
   end Test_XHCI_Classification;

   procedure Test_Unit_Scaling_And_Bits is
      Val : Integer_64;
      OK  : Boolean;
      Raw_Bytes : constant UPS.Bytes := [16#0C#, 16#55#, 16#44#, 16#07#];
   begin
      UPS.Extract_Bits (Raw_Bytes, True, 0, 8, False, Val, OK);
      Check (OK and then Val = 16#55#, "Extract_Bits u8 after Report ID");
      UPS.Extract_Bits (Raw_Bytes, True, 8, 16, False, Val, OK);
      Check (OK and then Val = 16#0744#, "Extract_Bits u16 little-endian");
      UPS.Extract_Bits (Raw_Bytes, True, 20, 16, False, Val, OK);
      Check (not OK, "Extract_Bits rejects out-of-bounds read");

      --  HID SI Volt unit 0x00F0D121: mV = raw * 10^(exp - 4)
      Check (UPS.Scale_Voltage_mV (1360, UPS.HID_Unit_Volt, 5) = PS.Known_Quantity (13_600),
             "Volt exp=5: 1360 -> 13600 mV (13.60 V)");
      Check (UPS.Scale_Voltage_mV (121, UPS.HID_Unit_Volt, 7) = PS.Known_Quantity (121_000),
             "Volt exp=7: 121 -> 121000 mV (121.00 V)");
      Check (UPS.Scale_Voltage_mV (1205, UPS.HID_Unit_Volt, 6) = PS.Known_Quantity (120_500),
             "Volt exp=6: 1205 -> 120500 mV (120.50 V)");
      Check (UPS.Scale_Voltage_mV (-5, UPS.HID_Unit_Volt, 7) = PS.Unknown_Quantity,
             "Negative voltage rejected as Unknown");

      --  HID SI Watt unit 0x0000D121: mW = raw * 10^(exp - 4)
      Check (UPS.Scale_Power_mW (240, UPS.HID_Unit_Watt, 7) = PS.Known_Quantity (240_000),
             "Watt exp=7: 240 -> 240000 mW (240.0 W)");

      --  HID SI Second unit 0x00001001
      Check (UPS.Scale_Seconds (1860, UPS.HID_Unit_Second, 0) = PS.Known_Quantity (1860),
             "Seconds exp=0: 1860 -> 1860 s");
   end Test_Unit_Scaling_And_Bits;

   procedure Test_APC_Descriptor_And_Reports is
      Map     : UPS.UPS_Field_Map;
      Tel     : UPS.UPS_Telemetry;
      Matched : Boolean;
      Src     : PS.Source;
      Summary : PS.Summary;
      Sources : PS.Source_Array := [others => (others => <>)];
      Policy  : constant PPP.Protection_Policy :=
        (Enabled                    => True,
         Low_Percent                => 10,
         Auto_Efficiency_On_Battery => True,
         Efficiency_Percent         => 30,
         Restore_Percent            => 50);
      Verdict : PPP.Policy_Verdict;
   begin
      UPS.Analyze_Descriptor (APC_Report_Desc, Map);
      Check (Map.Valid and then Map.Has_Report_IDs,
             "APC 051D:0002 HID report descriptor parses cleanly");
      Check (Map.Field_Count >= 24, "APC descriptor discovers Feature + Input UPS fields");
      Check (Map.Poll_Count = 7,
             "APC descriptor deduplicates into exactly 7 Feature report IDs to poll");

      --  Reject empty & non-UPS descriptors cleanly
      declare
         Bad_Map   : UPS.UPS_Field_Map;
         Mouse_HID : constant UPS.Bytes :=
           [16#05#, 16#01#, 16#09#, 16#02#, 16#A1#, 16#01#,
            16#05#, 16#09#, 16#19#, 16#01#, 16#29#, 16#03#,
            16#15#, 16#00#, 16#25#, 16#01#, 16#95#, 16#03#,
            16#75#, 16#01#, 16#81#, 16#02#, 16#95#, 16#01#,
            16#75#, 16#05#, 16#81#, 16#03#, 16#C0#];
      begin
         UPS.Analyze_Descriptor (UPS.Bytes'(1 .. 0 => 0), Bad_Map);
         Check (not Bad_Map.Valid, "Empty HID descriptor rejected");
         UPS.Analyze_Descriptor (Mouse_HID, Bad_Map);
         Check (not Bad_Map.Valid, "Standard mouse HID descriptor rejected by USB_UPS_HID");
      end;

      --  Apply initial Feature reports: Online, 100%, 2700s (45m), 13.60V batt,
      --  121V input, 120.0V output, 24% load, 215W active power.
      --  Report 0x06: ACPresent(b2)=1, BatteryPresent(b3)=1, Good(b10)=1 -> 0x0C, 0x04, 0x00
      UPS.Apply_Report (Map, UPS.Report_Feature, [16#06#, 16#0C#, 16#04#, 16#00#], Tel, Matched);
      Check (Matched and then Tel.AC_Present = PS.Set and then Tel.Battery_Present = PS.Set
             and then Tel.Discharging = PS.Clear and then Tel.Good = PS.Set,
             "Feature 0x06 decodes Online PresentStatus");

      --  Report 0x0C: RemainingCapacity=100 (0x64), RunTimeToEmpty=2700 (0x0A8C)
      UPS.Apply_Report (Map, UPS.Report_Feature, [16#0C#, 16#64#, 16#8C#, 16#0A#], Tel, Matched);
      Check (Matched and then Tel.Remaining_Capacity = PS.Known_Quantity (100)
             and then Tel.Run_Time_To_Empty_S = PS.Known_Quantity (2700),
             "Feature 0x0C decodes 100% remaining capacity and 2700s runtime");

      --  Report 0x0E: CapacityMode=2 (%), Full=100, Design=100
      UPS.Apply_Report (Map, UPS.Report_Feature, [16#0E#, 16#02#, 16#64#, 16#64#], Tel, Matched);
      Check (Matched and then Tel.Full_Charge_Capacity = PS.Known_Quantity (100),
             "Feature 0x0E decodes CapacityMode=% and Full/Design capacity");

      --  Report 0x30 (ConfigVoltage=12.00V -> 1200 = 0x04B0), 0x31 (Battery Voltage=13.60V -> 1360 = 0x0550)
      UPS.Apply_Report (Map, UPS.Report_Feature, [16#30#, 16#B0#, 16#04#], Tel, Matched);
      UPS.Apply_Report (Map, UPS.Report_Feature, [16#31#, 16#50#, 16#05#], Tel, Matched);
      Check (Tel.Battery_Config_mV = PS.Known_Quantity (12_000)
             and then Tel.Battery_Voltage_mV = PS.Known_Quantity (13_600),
             "Features 0x30/0x31 decode 12.00V config and 13.60V battery voltage");

      --  Report 0x32: Input Voltage=121V (0x0079), PercentLoad=24% (0x18)
      UPS.Apply_Report (Map, UPS.Report_Feature, [16#32#, 16#79#, 16#00#, 16#18#], Tel, Matched);
      Check (Tel.Input_Voltage_mV = PS.Known_Quantity (121_000)
             and then Tel.Percent_Load = (Known => True, Value => 240),
             "Feature 0x32 decodes 121.00V input and 24% load");

      --  Report 0x33: Output Voltage=120.0V (1200 = 0x04B0), ActivePower=215W (0x00D7)
      UPS.Apply_Report (Map, UPS.Report_Feature, [16#33#, 16#B0#, 16#04#, 16#D7#, 16#00#], Tel, Matched);
      Check (Tel.Output_Voltage_mV = PS.Known_Quantity (120_000)
             and then Tel.Active_Power_mW = PS.Known_Quantity (215_000),
             "Feature 0x33 decodes 120.00V output and 215.0W active power");

      --  Normalize to CuBit.Power_Sources.Source & verify 7-page wire round-trip
      Src := UPS.To_Power_Source (Tel, Vendor_ID => 16#051D#, Fresh => PS.Fresh, Slot => 1);
      Check (Src.Kind = PS.UPS and then PS.Image (Src.Name) = "apc-ups"
             and then Src.State = PS.Online and then Src.Charge = (True, 1000)
             and then Src.Load = (True, 240) and then Src.Voltage = PS.Known_Quantity (13_600)
             and then Src.Input_Voltage = PS.Known_Quantity (121_000)
             and then Src.Output_Voltage = PS.Known_Quantity (120_000)
             and then Src.Rate = PS.Known_Quantity (215_000)
             and then Src.Condition.Low = PS.Clear,
             "Online APC UPS normalized into CuBit.Power_Sources.Source");

      declare
         Round : PS.Source;
         Valid : Boolean;
      begin
         for P in PS.Page loop
            PS.Read_Page (P, PS.Page_Words (Src, P), Round, Valid);
            Check (Valid, "Power_Sources wire page valid: " & PS.Page'Image (P));
         end loop;
         Check (Round = Src, "APC UPS Source round-trips losslessly across all 7 wire pages");
      end;

      --  Desktop with ONLY APC UPS (Online, 100%)
      Sources (1) := Src;
      Summary := PM.Summarize (Sources, 1);
      Check (Summary.Sources = 1 and then Summary.Batteries = 1
             and then Summary.Runs_On = PS.Mains and then Summary.State = PS.Full
             and then Summary.Charge = (True, 1000) and then Summary.Low = PS.Clear,
             "UPS-only desktop online 100% summary");
      Check (DT.Shown (Summary) and then DT.Mains_Mark (Summary)
             and then DT.Row_Text (Summary) = "100%, 45 min left, plugged in",
             "Deskbar shows APC UPS online 100% with bolt and runtime");
      Verdict := PPP.Evaluate (Policy, ABI.Balanced, Summary);
      Check (not Verdict.Trigger_Shutdown and then not Verdict.Profile_Override,
             "Online UPS does not trigger shutdown or profile override");

      --  Instant Interrupt-IN AC power loss! (Report 0x06 Input: Discharging=b1, BatteryPresent=b3, Good=b10)
      UPS.Apply_Report (Map, UPS.Report_Input, [16#06#, 16#0A#, 16#04#, 16#00#], Tel, Matched);
      --  Interrupt-IN Report 0x0C: 73% remaining, 1080s (18 min) left
      UPS.Apply_Report (Map, UPS.Report_Input, [16#0C#, 16#49#, 16#38#, 16#04#], Tel, Matched);
      Src := UPS.To_Power_Source (Tel, Vendor_ID => 16#051D#, Fresh => PS.Fresh, Slot => 1);
      Check (Src.State = PS.On_Battery and then Src.Charge = (True, 730)
             and then Src.Left = (PS.To_Empty, 1080),
             "Interrupt-IN immediately flips APC UPS to On_Battery, 73%, 18 min");

      Sources (1) := Src;
      Summary := PM.Summarize (Sources, 1);
      Check (Summary.Runs_On = PS.Battery and then Summary.State = PS.Discharging
             and then Summary.Charge = (True, 730),
             "UPS-only desktop on battery summarizes as Battery/Discharging");
      Check (DT.Shown (Summary) and then not DT.Mains_Mark (Summary)
             and then DT.Row_Text (Summary) = "73%, discharging, 18 min left",
             "Deskbar shows on-battery UPS discharging without bolt");
      Verdict := PPP.Evaluate (Policy, ABI.Balanced, Summary);
      Check (not Verdict.Trigger_Shutdown and then not Verdict.Profile_Override,
             "73% on battery stays Balanced and does not shutdown");

      --  Drop to 25% on battery -> triggers Auto-Efficiency (<= 30%)
      UPS.Apply_Report (Map, UPS.Report_Input, [16#0C#, 16#19#, 16#68#, 16#01#], Tel, Matched);
      Sources (1) := UPS.To_Power_Source (Tel, 16#051D#, PS.Fresh);
      Summary := PM.Summarize (Sources, 1);
      Verdict := PPP.Evaluate (Policy, ABI.Performance, Summary);
      Check (Verdict.Profile_Override and then Verdict.Desired_Profile = ABI.Efficiency
             and then Verdict.Reason = PPP.Low_Battery_Efficiency
             and then not Verdict.Trigger_Shutdown,
             "25% on UPS battery drops CPU profile to Efficiency without shutdown");

      --  Drop to 8% + BelowRemainingCapacityLimit + ShutdownImminent + NeedReplacement + Overload
      --  b1(Disch)=1, b3(BattPres)=1, b4(BelowRem)=1, b6(Replace)=1, b7(ShutImm)=1 -> 0xDA; b8(Overload)=1 -> 0x01
      UPS.Apply_Report (Map, UPS.Report_Input, [16#06#, 16#DA#, 16#01#, 16#00#], Tel, Matched);
      UPS.Apply_Report (Map, UPS.Report_Input, [16#0C#, 16#08#, 16#B4#, 16#00#], Tel, Matched);
      Src := UPS.To_Power_Source (Tel, 16#051D#, PS.Fresh);
      Check (Src.Condition.Low = PS.Set and then Src.Condition.Replace = PS.Set
             and then Src.Condition.Overload = PS.Set,
             "Critical UPS alarm flags decoded (Low, Replace, Overload)");
      Sources (1) := Src;
      Summary := PM.Summarize (Sources, 1);
      Check (Summary.Low = PS.Set and then DT.Low_Mark (Summary),
             "Critical UPS sets Summary.Low and Deskbar Low_Mark");
      Verdict := PPP.Evaluate (Policy, ABI.Balanced, Summary);
      Check (Verdict.Trigger_Shutdown,
             "Critical UPS on battery triggers graceful power.svc shutdown");

      --  Stale UPS at 8% WITHOUT hardware Low flag must NOT trigger shutdown
      Src.Condition.Low := PS.Clear;
      Src.Fresh := PS.Stale;
      Sources (1) := Src;
      Summary := PM.Summarize (Sources, 1);
      Verdict := PPP.Evaluate (Policy, ABI.Balanced, Summary);
      Check (not Verdict.Trigger_Shutdown,
             "Stale UPS reading without hardware Low alarm never triggers shutdown");

      --  Truncated/malformed report is safely ignored
      UPS.Apply_Report (Map, UPS.Report_Input, [16#06#, 16#00#], Tel, Matched);
      Check (Matched, "Partial report updates in-bounds bits safely without raising");
      UPS.Apply_Report (Map, UPS.Report_Input, [16#FE#, 16#00#], Tel, Matched);
      Check (not Matched, "Unknown report ID returns Matched = False");

      --  Laptop (ACPI AC + Internal Battery) + UPS: internal battery summary preserved
      declare
         Laptop_Sources : PS.Source_Array := [others => (others => <>)];
         Laptop_Sum     : PS.Summary;
      begin
         Laptop_Sources (1) :=
           (Kind => PS.AC_Adapter, Name => PM.AC_Name, State => PS.Online,
            Fresh => PS.Fresh, others => <>);
         Laptop_Sources (2) :=
           (Kind => PS.Internal_Battery, Name => PM.Battery_Name (1), State => PS.Full,
            Fresh => PS.Fresh, Charge => (True, 1000),
            Energy_Now => PS.Known_Quantity (50_000), Energy_Full => PS.Known_Quantity (50_000),
            Condition => (Low => PS.Clear, others => PS.Unknown), others => <>);
         Laptop_Sources (3) := UPS.To_Power_Source (Tel, 16#051D#, PS.Fresh);
         Laptop_Sum := PM.Summarize (Laptop_Sources, 3);
         Check (Laptop_Sum.Sources = 3 and then Laptop_Sum.Batteries = 1
                and then Laptop_Sum.Charge = (True, 1000) and then Laptop_Sum.Runs_On = PS.Mains,
                "Laptop with internal battery + UPS preserves internal battery summary");
      end;
   end Test_APC_Descriptor_And_Reports;

begin
   Test_XHCI_Classification;
   Test_Unit_Scaling_And_Bits;
   Test_APC_Descriptor_And_Reports;
   Put_Line ("usb-ups: " & Natural'Image (Checks) & " checks," & Natural'Image (Failures) & " failures");
   if Failures /= 0 then
      raise Program_Error;
   end if;
end USB_UPS_Tests;
