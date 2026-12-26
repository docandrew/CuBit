------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Private devmgr -> virtio-9p.drv startup protocol.
--
--  @description
--  devmgr maps the VirtIO 1.0 modern register BAR before startup, programs
--  MSI-X entry 0 for the driver's interrupt slot, allocates the DMA region
--  (vring + 9P request/reply buffers), and sends Configure with the three
--  offset words identical in shape to Virtio_Input_Control.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package CuBit.Virtio_9P_Control with Pure, SPARK_Mode => On is
   use Interfaces;

   type Operation is (Configure);
   for Operation use (Configure => 16#041A#);

   Modern_Virtual_Address : constant Unsigned_64 := 16#0000_6000_0002_0000#;
   Maximum_Modern_Bytes   : constant := 65_536;

   --  Order 7 = 128 pages = 512 KiB contiguous DMA:
   --    0x00000 .. 0x00FFF : virtqueue 0 rings (4 KiB)
   --    0x01000 .. 0x20FFF : 9P TX message buffer (128 KiB)
   --    0x21000 .. 0x40FFF : 9P RX message buffer (128 KiB)
   DMA_Order : constant := 7;
   DMA_Pages : constant := 128;
   DMA_Bytes : constant := DMA_Pages * 4096;

   --  Configure has three 64-bit words, each two 32-bit halves (low, high):
   --    0: common configuration offset, device configuration offset
   --    1: notification offset, notify_off_multiplier
   --    2: bytes of the BAR mapped (low half), flags (high half; bit 0 = Read_Write)
   Flag_Read_Write : constant Unsigned_64 := 16#0000_0001#;

   function Low (Word : Unsigned_64) return Unsigned_64 is
     (Word and 16#FFFF_FFFF#);
   function High (Word : Unsigned_64) return Unsigned_64 is
     (Shift_Right (Word, 32));
   function Pair (Low, High : Unsigned_64) return Unsigned_64 is
     ((Low and 16#FFFF_FFFF#) or Shift_Left (High and 16#FFFF_FFFF#, 32));
end CuBit.Virtio_9P_Control;
