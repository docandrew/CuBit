------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Private devmgr -> virtio-serial.drv startup protocol.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package CuBit.Virtio_Serial_Control with Pure, SPARK_Mode => On is
   use Interfaces;

   type Operation is (Configure);
   for Operation use (Configure => 16#041B#);

   Modern_Virtual_Address : constant Unsigned_64 := 16#0000_6000_0003_0000#;
   Maximum_Modern_Bytes   : constant := 65_536;

   --  Order 7 = 128 pages = 512 KiB contiguous DMA for control + 4 data ports.
   DMA_Order : constant := 7;
   DMA_Pages : constant := 128;
   DMA_Bytes : constant := DMA_Pages * 4096;

   function Low (Word : Unsigned_64) return Unsigned_64 is
     (Word and 16#FFFF_FFFF#);
   function High (Word : Unsigned_64) return Unsigned_64 is
     (Shift_Right (Word, 32));
   function Pair (Low, High : Unsigned_64) return Unsigned_64 is
     ((Low and 16#FFFF_FFFF#) or Shift_Left (High and 16#FFFF_FFFF#, 32));
end CuBit.Virtio_Serial_Control;
