------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  devmgr's answers to acpi.svc's GPIO bootstrap observation
--  (GPIO_Bootstrap_Payload): what devmgr decided about the controller's
--  spans (Platform_Quirks.GPIO_Bootstrap_Admission).
--
--  @description
--  devmgr pulls the observation from acpi.svc's Devices role
--  (CuBit.ACPI_Devices.Read_GPIO), decides it, inserts admitted spans into
--  the platform pool and releases the controller (Release_GPIO) before
--  acpi.svc runs any device _INI. Only Admitted inserts; every other
--  answer leaves the pool as it was and is logged.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.GPIO_Bootstrap_Exchange with Pure, SPARK_Mode is

   --  The detail logged for a Malformed span rule: this plus the span ordinal
   --  (payload byte offsets stay below it).
   Span_Detail_Base : constant := 16#1_0000#;

   --  How devmgr answered (the contract's table):
   --    No_Discovery_Failure: no P2SB discovery ran this boot (another
   --      platform), so there is nothing to fall back from;
   --    Unknown_Controller: _HID is not this platform's GPIO controller, or
   --      _STA says it is not present and enabled;
   --    Capacity: devmgr's records could not grow, or the pool has no room
   --      declared for the spans;
   --    Pool_Sealed: the kernel's pool is in use (the first mapping or
   --      delegation happened): its members are fixed.
   type Disposition is
     (Admitted,              --  the spans are pool members (Chipset_Shared)
      P2SB_Available,        --  devmgr read the P2SB this boot: use that
      No_Discovery_Failure,  --  no P2SB discovery ran this boot
      Already_Admitted,      --  admitted once this boot already
      Malformed,             --  words, payload or a span's shape is wrong
      Unknown_Controller,    --  not the platform's controller, or absent
      Not_Chipset_MMIO,      --  a span lies in no device-memory root
      Overlaps_RAM,          --  a span touches usable RAM
      Overlaps_BAR,          --  a span touches a PCI BAR or bridge window
      Overlaps_PCI_Config,   --  a span touches an MCFG (ECAM) allocation
      Overlaps_Pool_Member,  --  a span touches a member already in the pool
      Straddles,             --  a span is only partly inside one root
      Not_Approved,          --  not through the firmware-data badge
      Copy_Failed,           --  the payload grant could not be copied
      Capacity,              --  no records or no declared pool room
      Pool_Sealed,           --  the kernel's pool is in use
      Kernel_Refused);       --  the kernel refused an insert otherwise
   for Disposition use
     (Admitted             => 1,
      P2SB_Available       => 2,
      No_Discovery_Failure => 3,
      Already_Admitted     => 4,
      Malformed            => 5,
      Unknown_Controller   => 6,
      Not_Chipset_MMIO     => 7,
      Overlaps_RAM         => 8,
      Overlaps_BAR         => 9,
      Overlaps_PCI_Config  => 10,
      Overlaps_Pool_Member => 11,
      Straddles            => 12,
      Not_Approved         => 13,
      Copy_Failed          => 14,
      Capacity             => 15,
      Pool_Sealed          => 16,
      Kernel_Refused       => 17);

   function Name (D : Disposition) return String is
     (case D is
        when Admitted             => "ADMITTED",
        when P2SB_Available       => "P2SB_AVAILABLE",
        when No_Discovery_Failure => "NO_DISCOVERY_FAILURE",
        when Already_Admitted     => "ALREADY_ADMITTED",
        when Malformed            => "MALFORMED",
        when Unknown_Controller   => "UNKNOWN_CONTROLLER",
        when Not_Chipset_MMIO     => "NOT_CHIPSET_MMIO",
        when Overlaps_RAM         => "OVERLAPS_RAM",
        when Overlaps_BAR         => "OVERLAPS_BAR",
        when Overlaps_PCI_Config  => "OVERLAPS_PCI_CONFIG",
        when Overlaps_Pool_Member => "OVERLAPS_POOL_MEMBER",
        when Straddles            => "STRADDLES",
        when Not_Approved         => "NOT_APPROVED",
        when Copy_Failed          => "COPY_FAILED",
        when Capacity             => "CAPACITY",
        when Pool_Sealed          => "POOL_SEALED",
        when Kernel_Refused       => "KERNEL_REFUSED");

   function Valid_Disposition (Word : Unsigned_64) return Boolean is
     (for some D in Disposition => Disposition'Enum_Rep (D) = Word);

end CuBit.GPIO_Bootstrap_Exchange;
