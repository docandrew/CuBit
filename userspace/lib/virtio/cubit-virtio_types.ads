------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Strong Ada types and VirtIO 1.0+ wire structures shared across modern
--  VirtIO PCI drivers (virtio-9p.drv, virtio-serial.drv, etc.).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Virtio_Types with Pure, SPARK_Mode is

   --  Strong domain types (never mix queue indices, descriptor indices,
   --  MSI-X vectors, feature masks, or device status bits).
   Max_Queues : constant := 32;
   type Queue_Index is new Natural range 0 .. Max_Queues - 1;

   Max_Ring_Size : constant := 256;
   subtype Ring_Capacity is Positive range 2 .. Max_Ring_Size;
   type Desc_Index is new Natural range 0 .. Max_Ring_Size - 1;

   type Feature_Bits is new Unsigned_64;
   F_Version_1       : constant Feature_Bits := 16#0000_0001_0000_0000#;
   F_Access_Platform : constant Feature_Bits := 16#0000_0002_0000_0000#;

   type Device_Status is new Unsigned_8;
   Status_Reset       : constant Device_Status := 16#00#;
   Status_Acknowledge : constant Device_Status := 16#01#;
   Status_Driver      : constant Device_Status := 16#02#;
   Status_Driver_OK   : constant Device_Status := 16#04#;
   Status_Features_OK : constant Device_Status := 16#08#;
   Status_Failed      : constant Device_Status := 16#80#;

   type MSIX_Vector is new Unsigned_16;
   No_Vector : constant MSIX_Vector := 16#FFFF#;

   type Vring_Desc_Flags is new Unsigned_16;
   Desc_F_Next  : constant Vring_Desc_Flags := 16#0001#;
   Desc_F_Write : constant Vring_Desc_Flags := 16#0002#;

   --  VirtIO 1.0 split virtqueue descriptor (2.6.5).
   type Vring_Desc is record
      Addr  : Unsigned_64      := 0;
      Len   : Unsigned_32      := 0;
      Flags : Vring_Desc_Flags := 0;
      Next  : Unsigned_16      := 0;
   end record with Size => 128;

   for Vring_Desc use record
      Addr  at 0  range 0 .. 63;
      Len   at 8  range 0 .. 31;
      Flags at 12 range 0 .. 15;
      Next  at 14 range 0 .. 15;
   end record;

   --  VirtIO 1.0 used ring element (2.6.8).
   type Used_Elem is record
      Id  : Unsigned_32 := 0;
      Len : Unsigned_32 := 0;
   end record with Size => 64;

   for Used_Elem use record
      Id  at 0 range 0 .. 31;
      Len at 4 range 0 .. 31;
   end record;

   function Is_Power_Of_Two (N : Positive) return Boolean is
     ((Unsigned_32 (N) and (Unsigned_32 (N) - 1)) = 0);

   --  Helpers for packing/unpacking 32-bit BAR offsets in 64-bit IPC words.
   function Low32 (Word : Unsigned_64) return Unsigned_64 is
     (Word and 16#FFFF_FFFF#);

   function High32 (Word : Unsigned_64) return Unsigned_64 is
     (Shift_Right (Word, 32));

   function Pair32 (Low, High : Unsigned_64) return Unsigned_64 is
     ((Low and 16#FFFF_FFFF#) or Shift_Left (High and 16#FFFF_FFFF#, 32));

end CuBit.Virtio_Types;
