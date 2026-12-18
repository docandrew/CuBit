------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure, SPARK-safe USB HID Power Device Class (Usage Page 0x84 Power Device
--  & Usage Page 0x85 Battery System) report-descriptor analyzer, report
--  decoder, unit scaler, and CuBit.Power_Sources normalizer.
--
--  @description
--  Runs inside power.svc (never inside xhci.drv). Self-contained, zero heap
--  allocation, SPARK-proved (level 2) for absence of runtime errors on
--  untrusted USB HID descriptors and reports.
--
--  Supports:
--    * Dynamic discovery of Report IDs, bit offsets, bit widths, signedness,
--      logical ranges, HID SI unit / unit-exponent scaling, and collection
--      context (PowerSummary vs Battery/BatterySystem vs Input vs Output).
--    * Both Feature reports (polled via EP0 GET_REPORT) and Input reports
--      (delivered spontaneously via Interrupt-IN for instant AC loss detection).
--    * Normalization to CuBit.Power_Sources.Source (Kind => UPS).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Power_Sources;

package USB_UPS_HID with
   SPARK_Mode => On
is
   package PS renames CuBit.Power_Sources;

   type Bytes is array (Natural range <>) of Unsigned_8;

   --  HID Power Device Class Usage Pages (USB-IF HID PDC 1.0).
   Usage_Page_Power_Device   : constant Unsigned_32 := 16#0084#;
   Usage_Page_Battery_System : constant Unsigned_32 := 16#0085#;

   --  Extended 32-bit usages (Page * 65536 + Usage_ID).
   --  Power Device Page (0x84) collections & fields:
   Usage_PD_Present_Status        : constant Unsigned_32 := 16#0084_0002#;
   Usage_PD_UPS                   : constant Unsigned_32 := 16#0084_0004#;
   Usage_PD_Battery_System        : constant Unsigned_32 := 16#0084_0010#;
   Usage_PD_Battery               : constant Unsigned_32 := 16#0084_0012#;
   Usage_PD_Charger               : constant Unsigned_32 := 16#0084_0014#;
   Usage_PD_Power_Converter       : constant Unsigned_32 := 16#0084_0016#;
   Usage_PD_Input                 : constant Unsigned_32 := 16#0084_001A#;
   Usage_PD_Output                : constant Unsigned_32 := 16#0084_001C#;
   Usage_PD_Power_Summary         : constant Unsigned_32 := 16#0084_0024#;
   Usage_PD_Voltage               : constant Unsigned_32 := 16#0084_0030#;
   Usage_PD_Active_Power          : constant Unsigned_32 := 16#0084_0034#;
   Usage_PD_Percent_Load          : constant Unsigned_32 := 16#0084_0035#;
   Usage_PD_Config_Voltage        : constant Unsigned_32 := 16#0084_0040#;
   Usage_PD_Config_Active_Power   : constant Unsigned_32 := 16#0084_0044#;
   Usage_PD_Good                  : constant Unsigned_32 := 16#0084_0061#;
   Usage_PD_Internal_Failure      : constant Unsigned_32 := 16#0084_0062#;
   Usage_PD_Overload              : constant Unsigned_32 := 16#0084_0065#;
   Usage_PD_Shutdown_Imminent     : constant Unsigned_32 := 16#0084_0069#;
   Usage_PD_Boost                 : constant Unsigned_32 := 16#0084_006E#;
   Usage_PD_Buck                  : constant Unsigned_32 := 16#0084_006F#;
   Usage_PD_Communication_Lost    : constant Unsigned_32 := 16#0084_0073#;

   --  Battery System Page (0x85) fields:
   Usage_BS_Capacity_Mode         : constant Unsigned_32 := 16#0085_002C#;
   Usage_BS_Below_Rem_Cap_Limit   : constant Unsigned_32 := 16#0085_0042#;
   Usage_BS_Rem_Time_Expired      : constant Unsigned_32 := 16#0085_0043#;
   Usage_BS_Charging              : constant Unsigned_32 := 16#0085_0044#;
   Usage_BS_Discharging           : constant Unsigned_32 := 16#0085_0045#;
   Usage_BS_Fully_Charged         : constant Unsigned_32 := 16#0085_0046#;
   Usage_BS_Fully_Discharged      : constant Unsigned_32 := 16#0085_0047#;
   Usage_BS_Need_Replacement      : constant Unsigned_32 := 16#0085_004B#;
   Usage_BS_Remaining_Capacity    : constant Unsigned_32 := 16#0085_0066#;
   Usage_BS_Full_Charge_Capacity  : constant Unsigned_32 := 16#0085_0067#;
   Usage_BS_Run_Time_To_Empty     : constant Unsigned_32 := 16#0085_0068#;
   Usage_BS_Average_Time_To_Full  : constant Unsigned_32 := 16#0085_006A#;
   Usage_BS_Design_Capacity       : constant Unsigned_32 := 16#0085_0083#;
   Usage_BS_AC_Present            : constant Unsigned_32 := 16#0085_00D0#;
   Usage_BS_Battery_Present       : constant Unsigned_32 := 16#0085_00D1#;

   --  Standard HID 1.11 SI Linear Unit encodings (Section 6.2.2.7):
   HID_Unit_Volt   : constant Unsigned_32 := 16#00F0_D121#;  --  10^-7 V
   HID_Unit_Watt   : constant Unsigned_32 := 16#0000_D121#;  --  10^-7 W
   HID_Unit_Second : constant Unsigned_32 := 16#0000_1001#;  --  1 s

   type Report_Kind is (Report_Input, Report_Feature);

   type UPS_Field_Kind is
     (Field_AC_Present,
      Field_Charging,
      Field_Discharging,
      Field_Fully_Charged,
      Field_Fully_Discharged,
      Field_Below_Remaining_Capacity,
      Field_Remaining_Time_Expired,
      Field_Battery_Present,
      Field_Need_Replacement,
      Field_Overload,
      Field_Shutdown_Imminent,
      Field_Internal_Failure,
      Field_Good,
      Field_Boost,
      Field_Buck,
      Field_Remaining_Capacity,
      Field_Full_Charge_Capacity,
      Field_Design_Capacity,
      Field_Capacity_Mode,
      Field_Run_Time_To_Empty,
      Field_Average_Time_To_Full,
      Field_Battery_Voltage,
      Field_Battery_Config_Voltage,
      Field_Percent_Load,
      Field_Active_Power,
      Field_Config_Active_Power,
      Field_Input_Voltage,
      Field_Input_Config_Voltage,
      Field_Output_Voltage,
      Field_Output_Config_Voltage);

   type Mapped_Field is record
      Field           : UPS_Field_Kind := Field_AC_Present;
      Kind            : Report_Kind := Report_Feature;
      Report_ID       : Unsigned_8 := 0;
      Bit_Offset      : Natural range 0 .. 4096 := 0;
      Bit_Size        : Positive range 1 .. 32 := 1;
      Is_Signed       : Boolean := False;
      Logical_Min     : Integer_64 := 0;
      Logical_Max     : Integer_64 := 0;
      Unit            : Unsigned_32 := 0;
      Unit_Exponent   : Integer range -8 .. 7 := 0;
      In_Power_Summary : Boolean := False;
   end record;

   Maximum_Mapped_Fields : constant := 96;
   subtype Mapped_Field_Count is Natural range 0 .. Maximum_Mapped_Fields;
   subtype Mapped_Field_Index is Positive range 1 .. Maximum_Mapped_Fields;
   type Mapped_Field_Array is array (Mapped_Field_Index) of Mapped_Field;

   type Poll_Entry is record
      Kind       : Report_Kind := Report_Feature;
      Report_ID  : Unsigned_8 := 0;
      Byte_Count : Natural range 1 .. 256 := 1;
   end record;

   Maximum_Poll_Entries : constant := 32;
   subtype Poll_Entry_Count is Natural range 0 .. Maximum_Poll_Entries;
   subtype Poll_Entry_Index is Positive range 1 .. Maximum_Poll_Entries;
   type Poll_Entry_Array is array (Poll_Entry_Index) of Poll_Entry;

   type UPS_Field_Map is record
      Valid             : Boolean := False;
      Has_Report_IDs    : Boolean := False;
      Field_Count       : Mapped_Field_Count := 0;
      Fields            : Mapped_Field_Array;
      Poll_Count        : Poll_Entry_Count := 0;
      Polls             : Poll_Entry_Array;
   end record;

   --  Capacity mode values from HID PDC 1.0 (Usage 0x85:0x2C):
   --    0 = mAh, 1 = mWh, 2 = percentage (0..100), 3 = boolean.
   type Capacity_Units is (Units_Unknown, Units_mAh, Units_mWh, Units_Percent, Units_Boolean);

   type UPS_Telemetry is record
      AC_Present            : PS.Flag := PS.Unknown;
      Charging              : PS.Flag := PS.Unknown;
      Discharging           : PS.Flag := PS.Unknown;
      Fully_Charged         : PS.Flag := PS.Unknown;
      Fully_Discharged      : PS.Flag := PS.Unknown;
      Below_Rem_Cap_Limit   : PS.Flag := PS.Unknown;
      Rem_Time_Expired      : PS.Flag := PS.Unknown;
      Battery_Present       : PS.Flag := PS.Unknown;
      Need_Replacement      : PS.Flag := PS.Unknown;
      Overload              : PS.Flag := PS.Unknown;
      Shutdown_Imminent     : PS.Flag := PS.Unknown;
      Internal_Failure      : PS.Flag := PS.Unknown;
      Good                  : PS.Flag := PS.Unknown;
      Boost                 : PS.Flag := PS.Unknown;
      Buck                  : PS.Flag := PS.Unknown;
      Mode                  : Capacity_Units := Units_Unknown;
      Remaining_Capacity    : PS.Quantity := PS.Unknown_Quantity;
      Full_Charge_Capacity  : PS.Quantity := PS.Unknown_Quantity;
      Design_Capacity       : PS.Quantity := PS.Unknown_Quantity;
      Run_Time_To_Empty_S   : PS.Quantity := PS.Unknown_Quantity;
      Avg_Time_To_Full_S    : PS.Quantity := PS.Unknown_Quantity;
      Battery_Voltage_mV    : PS.Quantity := PS.Unknown_Quantity;
      Battery_Config_mV     : PS.Quantity := PS.Unknown_Quantity;
      Percent_Load          : PS.Per_Mille := PS.Unknown_Per_Mille;
      Active_Power_mW       : PS.Quantity := PS.Unknown_Quantity;
      Config_Power_mW       : PS.Quantity := PS.Unknown_Quantity;
      Input_Voltage_mV      : PS.Quantity := PS.Unknown_Quantity;
      Output_Voltage_mV     : PS.Quantity := PS.Unknown_Quantity;
      Reports_Decoded       : Unsigned_32 := 0;
   end record;

   --  Parse a raw USB HID Report Descriptor and extract all recognized HID
   --  Power Device / Battery System field bindings and the deduplicated list
   --  of Feature/Input reports to poll.
   procedure Analyze_Descriptor
     (Data : Bytes;
      Map  : out UPS_Field_Map);

   --  Decode one raw HID report (Input or Feature; begins with Report ID byte
   --  when Map.Has_Report_IDs is True) and update Telemetry in place.
   --  Matched is True when at least one mapped UPS field was updated.
   procedure Apply_Report
     (Map       : UPS_Field_Map;
      Kind      : Report_Kind;
      Data      : Bytes;
      Telemetry : in out UPS_Telemetry;
      Matched   : out Boolean);

   --  Pure bit extraction helper (exposed for direct unit testing).
   procedure Extract_Bits
     (Data          : Bytes;
      Has_Report_ID : Boolean;
      Bit_Offset    : Natural;
      Bit_Size      : Positive;
      Is_Signed     : Boolean;
      Value         : out Integer_64;
      OK            : out Boolean)
   with Pre => Bit_Size <= 32;

   --  Unit scaling helpers (exposed for direct unit testing).
   function Scale_Voltage_mV
     (Raw           : Integer_64;
      Unit          : Unsigned_32;
      Unit_Exponent : Integer) return PS.Quantity;

   function Scale_Power_mW
     (Raw           : Integer_64;
      Unit          : Unsigned_32;
      Unit_Exponent : Integer) return PS.Quantity;

   function Scale_Seconds
     (Raw           : Integer_64;
      Unit          : Unsigned_32;
      Unit_Exponent : Integer) return PS.Quantity;

   --  Stable printable ASCII source name for a USB UPS (<= 16 characters).
   function UPS_Name
     (Vendor_ID : Unsigned_16;
      Slot      : Positive := 1) return PS.Source_Name;

   --  Normalize decoded UPS telemetry into a CuBit.Power_Sources.Source
   --  (Kind => UPS) ready for publication to power.svc.
   function To_Power_Source
     (Telemetry : UPS_Telemetry;
      Vendor_ID : Unsigned_16;
      Fresh     : PS.Freshness;
      Slot      : Positive := 1) return PS.Source
   with Post => PS."=" (To_Power_Source'Result.Kind, PS.UPS);

end USB_UPS_HID;
