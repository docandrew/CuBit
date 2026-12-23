------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Deskbar & Taskbar Wireless Peripheral Observer: polls bluetooth.svc's
--  optional endpoint (with late introduction & live-swap recovery) for all
--  connected wireless input/output devices (headphones, earbuds, keyboards,
--  mice) and their live battery telemetry (including AirPods L/R/Case) so
--  wireless I/O status and battery levels are always visible without
--  range anxiety.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Desktop_Bluetooth_Battery is
   Max_Audio_Sinks : constant := 4;
   subtype Audio_Sink_Count is Natural range 0 .. Max_Audio_Sinks;
   subtype Audio_Sink_Index is Positive range 1 .. Max_Audio_Sinks;

   type Audio_Sink_Entry is record
      Addr_Packed : Unsigned_64 := 0;
      Name        : String (1 .. 32) := [others => ' '];
      Name_Len    : Natural range 0 .. 32 := 0;
      Streaming   : Boolean := False;
   end record;

   type Audio_Sink_Array is array (Audio_Sink_Index) of Audio_Sink_Entry;

   type Peripheral_Kind is
     (Kind_Audio_Output,
      Kind_Input_Mouse,
      Kind_Input_Keyboard,
      Kind_Input_Other);

   Max_Peripherals : constant := 4;
   subtype Peripheral_Count is Natural range 0 .. Max_Peripherals;
   subtype Peripheral_Index is Positive range 1 .. Max_Peripherals;

   type Peripheral_Entry is record
      Addr_Packed   : Unsigned_64 := 0;
      Kind          : Peripheral_Kind := Kind_Audio_Output;
      Name          : String (1 .. 32) := [others => ' '];
      Name_Len      : Natural range 0 .. 32 := 0;
      Streaming     : Boolean := False;
      Battery_Known : Boolean := False;
      Battery_Pct   : Natural range 0 .. 100 := 0;
      Left_Known    : Boolean := False;
      Left_Pct      : Natural range 0 .. 100 := 0;
      Right_Known   : Boolean := False;
      Right_Pct     : Natural range 0 .. 100 := 0;
      Case_Known    : Boolean := False;
      Case_Pct      : Natural range 0 .. 100 := 0;
      Detail        : String (1 .. 64) := [others => ' '];
      Detail_Len    : Natural range 0 .. 64 := 0;
   end record;

   type Peripheral_Array is array (Peripheral_Index) of Peripheral_Entry;

   procedure Poll (Now_Ms : Unsigned_64; Changed : out Boolean);
   function Has_Any return Boolean;
   function Row_Text return String;

   function Audio_Sink_Total return Audio_Sink_Count;
   function Audio_Sinks return Audio_Sink_Array;
   function Active_Audio_Sink_Name return String;
   procedure Select_Audio_Sink (Addr_Packed : Unsigned_64);

   --  Connected wireless I/O devices for Taskbar right tray & Deskbar panel.
   function Connected_Total return Peripheral_Count;
   function Connected_Devices return Peripheral_Array;
   function Has_Connected_Peripherals return Boolean;
   function Primary_Kind return Peripheral_Kind;
   function Lowest_Battery_Known return Boolean;
   function Lowest_Battery_Pct return Natural;
   function Tray_Badge_Text return String;
   function Tray_Tooltip return String;
end Desktop_Bluetooth_Battery;
