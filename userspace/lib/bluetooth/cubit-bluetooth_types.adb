------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_Types with
   SPARK_Mode => On
is
   procedure Clear_Link_Key (Key : out Link_Key_Bytes) is
   begin
      Key := [others => 0];
   end Clear_Link_Key;

   procedure Clear_IRK (Key : out IRK_Bytes) is
   begin
      Key := [others => 0];
   end Clear_IRK;
end CuBit.Bluetooth_Types;
