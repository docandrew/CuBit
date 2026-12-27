------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable VirtIO 1.0+ modern PCI MMIO transport (VirtIO 1.2 section 4.1.4).
--
--  @description
--  Wraps the Common, Notify, and Device configuration windows mapped into a
--  driver's address space by devmgr. Bounds-checks every offset against the
--  mapped BAR length before performing MMIO, negotiates 64-bit features,
--  configures up to Max_Queues split virtqueues with MSI-X vectors, and
--  rings per-queue doorbells.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Virtio_Types; use CuBit.Virtio_Types;

package CuBit.Virtio_Modern is

   type Notify_Addr_Array is array (Queue_Index) of Integer_Address;
   type Notify_Ready_Array is array (Queue_Index) of Boolean;

   type Transport is record
      Bound             : Boolean            := False;
      Base              : Integer_Address    := 0;
      Common_At         : Integer_Address    := 0;
      Device_At         : Integer_Address    := 0;
      Notify_At         : Integer_Address    := 0;
      Notify_Multiplier : Unsigned_64        := 0;
      Mapped_Bytes      : Unsigned_64        := 0;
      Notify_Address    : Notify_Addr_Array  := [others => 0];
      Notify_Ready      : Notify_Ready_Array := [others => False];
   end record;

   --  Bind the transport to devmgr's mapped BAR layout, checking every
   --  window against Mapped and Max_Mapped_Bytes.
   procedure Bind
     (T                : out Transport;
      Base_Address     : Unsigned_64;
      Max_Mapped_Bytes : Unsigned_64;
      Common           : Unsigned_64;
      Device           : Unsigned_64;
      Notify           : Unsigned_64;
      Multiplier       : Unsigned_64;
      Mapped           : Unsigned_64;
      Min_Device_Bytes : Unsigned_64;
      OK               : out Boolean);

   procedure Reset (T : Transport);

   --  Reset, acknowledge, and negotiate 64-bit VirtIO 1.0+ features.
   --  Required features (always including F_Version_1) must be offered;
   --  Optional features (plus F_Access_Platform when offered) are accepted
   --  if supported by the device.
   procedure Negotiate
     (T        : Transport;
      Required : Feature_Bits;
      Optional : Feature_Bits;
      Accepted : out Feature_Bits;
      OK       : out Boolean);

   function Queue_Limit (T : Transport; Index : Queue_Index) return Unsigned_16;

   procedure Setup_Queue
     (T           : in out Transport;
      Index       : Queue_Index;
      Size        : Ring_Capacity;
      Desc_Phys   : Unsigned_64;
      Driver_Phys : Unsigned_64;
      Device_Phys : Unsigned_64;
      Vector      : MSIX_Vector;
      OK          : out Boolean);

   procedure Set_Config_Vector
     (T      : Transport;
      Vector : MSIX_Vector;
      OK     : out Boolean);

   procedure Start (T : Transport);
   procedure Fail  (T : Transport);
   procedure Notify (T : Transport; Index : Queue_Index);

   --  Device-specific configuration space reads (relative to Device_At),
   --  bounds-checked against Mapped_Bytes.
   function Device_Fits
     (T : Transport; Offset, Length : Unsigned_64) return Boolean;

   function Device_Byte (T : Transport; Offset : Unsigned_64) return Unsigned_8;
   function Device_U16  (T : Transport; Offset : Unsigned_64) return Unsigned_16;
   function Device_U32  (T : Transport; Offset : Unsigned_64) return Unsigned_32;

end CuBit.Virtio_Modern;
