pragma Ada_2022;
with Interfaces; use Interfaces;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Bringing a PCI function from D3hot to D0 before its driver uses it
--  (PCI-BAR-001; PCI Bus Power Management Interface 1.2, section 5.4).
--
--  @description
--  devmgr must put a function in D0 before it can place or use the
--  function's BARs. Linux's pci_enable_device does the same. The IdeaPad's
--  LPSS I2C controllers arrive in D3hot with BAR 0 cleared by the firmware's
--  _PS3. This package only decides; devmgr does the configuration I/O:
--  - Locate finds the one Power Management capability in a type-0 header,
--    and refuses a malformed chain (a cycle, a duplicate, a misaligned
--    pointer), as Intel_GPU_PCI_Power.Decode does.
--  - To_D0 is the PMCSR value to write. PowerState (bits 1:0) becomes 00,
--    PME_En is kept, and PME_Status (bit 15, write-1-to-clear) is written
--    as 0, so the write never clears a pending wake.
--  - Resets_On_D0 says whether No_Soft_Reset (bit 3) is clear. If so, the
--    function resets on the way to D0 and loses its configuration, so a BAR
--    is placed after the transition, never before.
--  The caller waits the D3hot-to-D0 recovery time (10 ms, PCI PM 1.2 table
--  5-1) before touching the function again, and then reads the state back.
------------------------------------------------------------------------------
package PCI_Power_Control with SPARK_Mode, Pure is
   type Configuration is array (Natural range 0 .. 255) of Unsigned_8;

   type Location_Status is (Found, Absent, Malformed);
   subtype PM_Offset is Natural range 16#40# .. 16#F8#;

   type Location is record
      Status : Location_Status := Absent;
      Offset : PM_Offset := PM_Offset'First;
   end record;

   function Locate (Data : Configuration) return Location
     with Post => (if Locate'Result.Status = Found then
                     Locate'Result.Offset mod 4 = 0
                     and then Data (Locate'Result.Offset) = 1);

   PMCSR_Offset_From_Capability : constant := 4;
   Power_State_Mask : constant Unsigned_16 := 16#0003#;
   No_Soft_Reset    : constant Unsigned_16 := 16#0008#;
   PME_Status       : constant Unsigned_16 := 16#8000#;
   D3hot_Recovery_Ms : constant := 10;

   type Power_State is (D0, D1, D2, D3_Hot);
   function State_Of (PMCSR : Unsigned_16) return Power_State is
     (case PMCSR and Power_State_Mask is
        when 0 => D0, when 1 => D1, when 2 => D2, when others => D3_Hot);

   function To_D0 (PMCSR : Unsigned_16) return Unsigned_16 is
     (PMCSR and not (Power_State_Mask or PME_Status))
   with Post => (To_D0'Result and Power_State_Mask) = 0
                and then (To_D0'Result and PME_Status) = 0;

   function Resets_On_D0 (PMCSR : Unsigned_16) return Boolean is
     ((PMCSR and No_Soft_Reset) = 0);

   function PMCSR_In (Data : Configuration; Offset : PM_Offset) return Unsigned_16 is
     (Unsigned_16 (Data (Offset + PMCSR_Offset_From_Capability))
      or Shift_Left (Unsigned_16 (Data (Offset + PMCSR_Offset_From_Capability + 1)), 8));

   type Power_Up_Decision is
     (Already_D0,
      Transition_To_D0,
      No_PM_Capability,
      Malformed_PM_Chain);

   --  Unconditional launch power decision: depends strictly on the PM
   --  capability and PMCSR, never on BAR register values. Any function with a
   --  valid PM capability whose state is not D0 MUST transition to D0 before
   --  BAR sizing, mapping, or PCI_COMMAND enablement.
   procedure Decide_Power_Up
     (Data     : Configuration;
      Offset   : out PM_Offset;
      PMCSR    : out Unsigned_16;
      Decision : out Power_Up_Decision)
   with Post =>
     (case Locate (Data).Status is
        when Absent =>
          Decision = No_PM_Capability and then Offset = PM_Offset'First and then PMCSR = 0,
        when Malformed =>
          Decision = Malformed_PM_Chain and then Offset = PM_Offset'First and then PMCSR = 0,
        when Found =>
          Offset = Locate (Data).Offset
          and then PMCSR = PMCSR_In (Data, Locate (Data).Offset)
          and then (if State_Of (PMCSR) = D0
                    then Decision = Already_D0
                    else Decision = Transition_To_D0));
end PCI_Power_Control;
