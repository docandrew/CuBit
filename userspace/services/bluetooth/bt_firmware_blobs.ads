------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Embedded Realtek RTL8852BE (0BDA:4853) Bluetooth firmware & config blobs.
--
--  @description
--  Thin isolation wrapper over ccl-build's generated Embedded package so
--  bluetooth.svc never needs filesystem authority to load rtl8852bu_fw.bin
--  or rtl8852bu_config.bin.
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with Embedded;

package BT_Firmware_Blobs is
   FW_Bytes     : constant := Embedded.Rtl8852bu_Fw_Bytes;
   Config_Bytes : constant := Embedded.Rtl8852bu_Config_Bytes;

   function FW_Address return System.Address is
     (Embedded.Rtl8852bu_Fw'Address);

   function Config_Address return System.Address is
     (Embedded.Rtl8852bu_Config'Address);
end BT_Firmware_Blobs;
