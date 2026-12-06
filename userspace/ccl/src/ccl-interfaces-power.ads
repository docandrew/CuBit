with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;
with CuBit.Power_Sources;

--  The machine's power sources (PWR-004 slice 1): (power.sources) lists
--  every source power.svc reports (CuBit.Power_Sources: the AC adapter and
--  the batteries ACPI knows, later UPSes and battery banks) as typed
--  Power_Source records. Reading asks power.svc to read its sources again
--  first (query on read, within their freshness), then copies its
--  snapshot, page by page, against one generation. Read only: holding it
--  turns nothing off. An unknown quantity is Power_Quantity.Unknown,
--  never a zero: charge_per_mille, energy_*_mwh, rate_mw (a magnitude:
--  state says its direction), voltage_mv, and a UPS's mains side
--  (load_per_mille, input_mv, output_mv); runtime_s is how long to empty
--  or to full; conditions are low, replace, overload and bypass. The interface is
--  published only where the program holds power.svc's power-sources
--  endpoint (startup plan only). The types are CCL source (TYPE_SOURCE);
--  the keys are SHA-256 of it, then "#" and the type's name
--  (tests/ccl-console/check_interface_keys.py checks them).
package CCL.Interfaces.Power with SPARK_Mode is
   use Standard.Interfaces;
   package PS renames CuBit.Power_Sources;

   --  What Publish adds: one interface, four schemas (Power_Source,
   --  List<Power_Source>, CPU_Performance, CPU_Profile_Status) and 14 types.
   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS : constant := 4;
   PUBLISHED_TYPES : constant := 14;

   --  Qualified member names (Power_Kind.Internal_Battery) stay within
   --  CCL.Types.Maximum_Name_Length.
   TYPE_SOURCE : constant String :=
     "(type Power_Kind (enum Internal_Battery AC_Adapter UPS External_Battery)) (type " &
     "Power_State (enum Unknown Online Offline On_Battery Charging Discharging Full " &
     "Not_Charging)) (type Power_Flag (enum Unknown Clear Set)) (type Power_Freshness (enum " &
     "Unknown Fresh Stale)) (type Power_Quantity (variant (Unknown) (Known Integer))) (type " &
     "Power_Runtime (variant (Unknown) (To_Empty Integer) (To_Full Integer))) (type " &
     "Power_Transfer (enum Unknown None_Recorded Input_Voltage Input_Frequency Self_Test " &
     "Other)) (type Power_Conditions (record (low Power_Flag) (replace Power_Flag) (overload " &
     "Power_Flag) (bypass Power_Flag))) (type Power_Mains (record (load_per_mille " &
     "Power_Quantity) (input_mv Power_Quantity) (output_mv Power_Quantity) (transfer " &
     "Power_Transfer))) (type Power_Source (record (name String) (kind Power_Kind) (state " &
     "Power_State) (fresh Power_Freshness) (charge_per_mille Power_Quantity) (runtime_s " &
     "Power_Runtime) (energy_now_mwh Power_Quantity) (energy_full_mwh Power_Quantity) " &
     "(energy_design_mwh Power_Quantity) (rate_mw Power_Quantity) (voltage_mv Power_Quantity) " &
     "(conditions Power_Conditions) (mains Power_Mains))) " &
     "(type CPU_Profile (enum Efficiency Balanced Performance)) " &
     "(type CPU_Profile_Status (enum Applied Unavailable Not_Approved Malformed)) " &
     "(type CPU_Performance (record (profile CPU_Profile) (hwp_active Boolean) " &
     "(epp_supported Boolean) (turbo_enabled Boolean) (effective_mhz Integer) " &
     "(base_mhz Integer) (min_mhz Integer) (max_mhz Integer) (online_cpus Integer)))";
   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#E829_80D5_8CA9_9D49#,
      16#CB82_BFBC_5758_C3F2#,
      16#9253_7EC4_A0B8_D72F#,
      16#571F_C6F9_9F34_9C1A#];
   SOURCE_KEY : constant CCL.Objects.Schema_Key :=
     [16#8760_E25B_F417_1E03#,
      16#1B58_F857_DC1D_2F60#,
      16#3CDF_6223_0DE8_87AF#,
      16#E7F2_AF92_CBA8_19A9#];
   SOURCES_KEY : constant CCL.Objects.Schema_Key :=
     [16#4B77_BF9C_2E7E_A644#,
      16#8285_9B45_38EC_DE1F#,
      16#A215_92EC_CCE2_126D#,
      16#0BCB_3AD9_8A8C_8CC4#];
   CPU_KEY : constant CCL.Objects.Schema_Key :=
     [16#E95F_67BB_C61F_953F#,
      16#D5A3_31B2_57BF_BB85#,
      16#3AD3_ADD0_922C_6271#,
      16#BA94_10B0_07A7_DFE3#];
   STATUS_KEY : constant CCL.Objects.Schema_Key :=
     [16#4CB0_03D4_355A_30D6#,
      16#B248_3B21_6F29_DF0C#,
      16#F792_FC5B_50EF_A4BA#,
      16#E940_C711_0BEF_F03F#];

   --  A Power_Source's fields (a record holds at most
   --  CCL.Types.Maximum_Components: the flags are Power_Conditions, a UPS's
   --  mains side is Power_Mains), and its cells: the product cell, a String
   --  cell, two cells for each of the ten scalar fields (a member and its
   --  payload), then each nested record's product cell and its four fields'
   --  two each; a listing's count cell comes first.
   SOURCE_FIELDS : constant := 13;
   NESTED_FIELDS : constant := 4;
   CPU_FIELDS    : constant := 9;
   SOURCE_CELLS : constant := 1 + 1 + 2 * 10 + 2 * (1 + 2 * NESTED_FIELDS);
   MAXIMUM_LISTED : constant := (CCL.Objects.Maximum_Cells - 1) / SOURCE_CELLS;
   MAXIMUM_PROFILE_ARGUMENT : constant := 16;

   type CPU_Profile is (Efficiency, Balanced, Performance);
   type Profile_Status is (Applied, Unavailable, Not_Approved, Malformed);
   type CPU_Performance is record
      Profile       : CPU_Profile := Balanced;
      HWP_Active    : Boolean     := False;
      EPP_Supported : Boolean     := False;
      Turbo_Enabled : Boolean     := False;
      Effective_MHz : Natural     := 0;
      Base_MHz      : Natural     := 0;
      Min_MHz       : Natural     := 0;
      Max_MHz       : Natural     := 0;
      Online_CPUs   : Natural     := 0;
   end record;

   type Operation is (Sources, CPU, Set_Profile);
   function Name (Item : Operation) return String is
     (case Item is
        when Sources     => "sources",
        when CPU         => "cpu",
        when Set_Profile => "set-profile");
   FIRST_BINDING : constant Unsigned_32 := CCL.Binding_Blocks.First (CCL.Binding_Blocks.Power);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));

   type Contracts is record
      Source, Sources, CPU, Status : CCL.Objects.Binding;
   end record;
   --  Check TYPE_SOURCE and bind Power_Source, List<Power_Source>,
   --  CPU_Performance, and CPU_Profile_Status.
   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean);
   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);

   --  The List<Power_Source> of Sources (1 .. Count); Built False when it
   --  does not fit one result.
   procedure Sources_Value
     (Contract : CCL.Objects.Binding; Sources : PS.Source_Array; Count : PS.Source_Count;
      Result : out CCL.Objects.Image; Built : out Boolean);

   procedure CPU_Value
     (Contract : CCL.Objects.Binding; Info : CPU_Performance;
      Result : out CCL.Objects.Image; Built : out Boolean);

   procedure Status_Value
     (Contract : CCL.Objects.Binding; Status : Profile_Status;
      Result : out CCL.Objects.Image; Built : out Boolean);
end CCL.Interfaces.Power;
