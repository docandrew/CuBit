------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  AMD-Vi (ACPI IVRS) kernel IOMMU backend for DMA_Remapping.
--  Supports full 256-bus AM5 Device Table, 4-level AMD v1 I/O page tables,
--  Command Buffer invalidation + Completion Wait, and Event Log fault
--  reporting, while keeping UEFI GOP / AMD iGPU scanout pass-through.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package AMD_VI_IOMMU with SPARK_Mode => Off is
   procedure Setup
     (Units_Listed      : out Unsigned_64;
      Translating_Units : out Unsigned_64;
      Graphics_Pass     : out Boolean);

   function Active return Boolean;

   procedure Map_Grant
     (Requester : Unsigned_16;
      Owner     : Unsigned_64;
      Physical  : Unsigned_64;
      Pages     : Unsigned_64;
      Writable  : Boolean;
      Domain    : out Unsigned_64;
      Mapped    : out Boolean;
      Unconfined : out Boolean);

   procedure Unmap_Grant
     (Domain   : Unsigned_64;
      Physical : Unsigned_64;
      Pages    : Unsigned_64;
      Released : out Boolean);

   procedure Release_Owner (Owner : Unsigned_64);

   procedure Service_Faults;
end AMD_VI_IOMMU;
