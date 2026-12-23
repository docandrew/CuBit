------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK Bluetooth HIDP 1.1 packet framing and Boot Keyboard / Boot Mouse
--  report decoders (shared with BLE HOGP).
--
--  @description
--  Proved at GNATprove Level 2 (0 unproved VCs, 0 pragma Assume). Uses strong
--  distinct Ada types for HID usages, modifiers, mouse buttons, and signed
--  pointer/wheel displacements.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_HID with
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  Bluetooth HIDP 1.1 Header Codec
   ---------------------------------------------------------------------------
   type HIDP_Transaction_Type is
     (Tx_Handshake,
      Tx_HID_Control,
      Tx_Get_Report,
      Tx_Set_Report,
      Tx_Get_Protocol,
      Tx_Set_Protocol,
      Tx_Data,
      Tx_Unknown);

   type HIDP_Report_Type is
     (Report_Other,
      Report_Input,
      Report_Output,
      Report_Feature);

   type HIDP_Protocol_Mode is (Boot_Protocol, Report_Protocol);

   type HIDP_Header is record
      Tx_Type   : HIDP_Transaction_Type := Tx_Unknown;
      Parameter : Octet range 0 .. 15   := 0;
   end record;

   function Encode_HIDP_Header (Header : HIDP_Header) return Octet
   with Global => null;

   function Decode_HIDP_Header (Byte : Octet) return HIDP_Header
   with Global => null;

   function Build_Set_Protocol (Mode : HIDP_Protocol_Mode) return Octet is
     (Encode_HIDP_Header
        ((Tx_Type   => Tx_Set_Protocol,
          Parameter => (if Mode = Boot_Protocol then 0 else 1))))
   with Global => null;

   ---------------------------------------------------------------------------
   --  Boot Keyboard & Boot Mouse Strongly Typed Reports
   ---------------------------------------------------------------------------
   type HID_Modifier_Mask is new Unsigned_8;
   type HID_Key_Usage     is new Unsigned_8;
   type HID_Button_Mask   is new Unsigned_8;
   type HID_Delta         is range -128 .. 127;

   Key_None        : constant HID_Key_Usage := 16#00#;
   Key_Rollover    : constant HID_Key_Usage := 16#01#;

   type Key_Slot_Index is range 1 .. 6;
   type Key_Slot_Array is array (Key_Slot_Index) of HID_Key_Usage;

   type Boot_Keyboard_Report is record
      Modifiers : HID_Modifier_Mask := 0;
      Keys      : Key_Slot_Array    := [others => Key_None];
      Rollover  : Boolean           := False;
   end record;

   type Boot_Mouse_Report is record
      Buttons   : HID_Button_Mask := 0;
      Delta_X   : HID_Delta       := 0;
      Delta_Y   : HID_Delta       := 0;
      Wheel     : HID_Delta       := 0;
      Has_Wheel : Boolean         := False;
   end record;

   --  Decodes either a raw 8-byte boot keyboard report (HOGP / Interrupt) or
   --  a HIDP DATA/INPUT framed report (with leading 0xA1 header + optional report ID 0x01).
   procedure Decode_Boot_Keyboard
     (Data   : Octet_Array;
      Report : out Boot_Keyboard_Report;
      Status : out Decode_Status)
   with Global => null;

   --  Decodes a 3- or 4-byte boot mouse report (raw or HIDP 0xA1 framed).
   procedure Decode_Boot_Mouse
     (Data   : Octet_Array;
      Report : out Boot_Mouse_Report;
      Status : out Decode_Status)
   with Global => null;

   ---------------------------------------------------------------------------
   --  Bounded Key-Transition Tracker (Pressed / Released Diff)
   ---------------------------------------------------------------------------
   Max_Key_Transitions : constant := 14;  --  8 modifiers + 6 keys
   subtype Transition_Count is Natural range 0 .. Max_Key_Transitions;

   type Key_Transition is record
      Usage    : HID_Key_Usage := Key_None;
      Released : Boolean       := False;
   end record;

   type Key_Transition_Array is array (1 .. Max_Key_Transitions) of Key_Transition;

   type Keyboard_Diff is record
      Count  : Transition_Count     := 0;
      Events : Key_Transition_Array := [others => (others => <>)];
   end record;

   type Keyboard_Tracker is record
      Previous : Boot_Keyboard_Report := (others => <>);
   end record;

   procedure Diff_Keyboard
     (Tracker : in out Keyboard_Tracker;
      Current : Boot_Keyboard_Report;
      Diff    : out Keyboard_Diff)
   with Global => null;

end CuBit.Bluetooth_HID;
