------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK wire codecs and invariants for stateful wifi.svc hot-swap
--  handoff inside a Service_Handoff_ABI ("CBSHND01") SHA-384-sealed capsule.
--
--  @description
--  Transfers only non-secret user connection intent and BSSID penalty state
--  across a wifi.svc replacement:
--    - Sec_Wifi_State     : Desired, Was_Connected, target SSID octets/length,
--                           and bounded reconnect backoff step.
--    - Sec_Wifi_Penalties : Recently penalized BSSIDs with remaining cooldown
--                           in milliseconds.
--  Zero virtual addresses and zero passphrases/keys ever enter the capsule
--  (passphrases stay exclusively in config.svc's wifi.secret.* family).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Service_Handoff_ABI;

package Wifi_Handoff_ABI with SPARK_Mode, Pure is

   package SHA renames Service_Handoff_ABI;

   Sec_Wifi_State     : constant Unsigned_32 := 16#0601#;
   Sec_Wifi_Penalties : constant Unsigned_32 := 16#0602#;
   Section_Version_V1 : constant Unsigned_16 := 1;

   Max_SSID_Bytes : constant := 32;
   Max_Penalties  : constant := 16;

   State_Record_Bytes   : constant := 48;
   Penalty_Record_Bytes : constant := 16;

   Flag_Desired       : constant Unsigned_32 := 16#0001#;
   Flag_Was_Connected : constant Unsigned_32 := 16#0002#;
   Known_Flags_Mask   : constant Unsigned_32 := Flag_Desired or Flag_Was_Connected;

   subtype SSID_Length is Natural range 0 .. Max_SSID_Bytes;
   type SSID_Octets is array (1 .. Max_SSID_Bytes) of Unsigned_8;
   subtype BSSID_Bytes is SHA.Byte_Buffer (0 .. 5);

   type Wifi_State_Record is record
      Desired       : Boolean := False;
      Was_Connected : Boolean := False;
      Backoffs      : Unsigned_8 := 0;
      SSID_Len      : SSID_Length := 0;
      SSID          : SSID_Octets := [others => 0];
   end record;

   type Penalty_Record is record
      BSSID        : BSSID_Bytes := [others => 0];
      Remaining_Ms : Unsigned_64 := 0;
   end record;

   type Penalty_Array is array (Natural range <>) of Penalty_Record;

   function State_Valid (Item : Wifi_State_Record) return Boolean is
     ((if Item.Desired then Item.SSID_Len in 1 .. Max_SSID_Bytes else True)
      and then (if Item.Was_Connected then Item.Desired else True)
      and then Item.Backoffs <= 6);

   procedure Encode_State
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Wifi_State_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= State_Record_Bytes - 1;

   procedure Decode_State
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Wifi_State_Record;
      OK   : out Boolean)
     with Pre  => Off in Buf'Range and then Buf'Last - Off >= State_Record_Bytes - 1,
          Post => (if OK then State_Valid (Item));

   procedure Encode_Penalty
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Penalty_Record)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Penalty_Record_Bytes - 1;

   procedure Decode_Penalty
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Penalty_Record;
      OK   : out Boolean)
     with Pre => Off in Buf'Range and then Buf'Last - Off >= Penalty_Record_Bytes - 1;

end Wifi_Handoff_ABI;
