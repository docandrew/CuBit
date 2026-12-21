------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Wifi_Handoff_ABI with SPARK_Mode is

   procedure Encode_State
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Wifi_State_Record)
   is
      Flags : constant Unsigned_32 :=
        (if Item.Desired then Flag_Desired else 0)
        or (if Item.Was_Connected then Flag_Was_Connected else 0);
   begin
      for I in 0 .. State_Record_Bytes - 1 loop
         Buf (Off + I) := 0;
      end loop;
      SHA.Write_LE32 (Buf, Off, Flags);
      Buf (Off + 4) := Unsigned_8 (Item.SSID_Len);
      Buf (Off + 5) := Item.Backoffs;
      for I in 1 .. Item.SSID_Len loop
         Buf (Off + 7 + I) := Item.SSID (I);
      end loop;
   end Encode_State;

   procedure Decode_State
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Wifi_State_Record;
      OK   : out Boolean)
   is
      Flags : constant Unsigned_32 := SHA.Read_LE32 (Buf, Off);
      Len   : constant Unsigned_8 := Buf (Off + 4);
      Bk    : constant Unsigned_8 := Buf (Off + 5);
   begin
      Item := (others => <>);
      OK := False;
      if (Flags and not Known_Flags_Mask) /= 0
        or else Len > Max_SSID_Bytes
        or else Bk > 6
      then
         return;
      end if;
      Item.Desired := (Flags and Flag_Desired) /= 0;
      Item.Was_Connected := (Flags and Flag_Was_Connected) /= 0;
      Item.Backoffs := Bk;
      Item.SSID_Len := SSID_Length (Len);
      for I in 1 .. Item.SSID_Len loop
         Item.SSID (I) := Buf (Off + 7 + I);
      end loop;
      if not State_Valid (Item) then
         Item := (others => <>);
         return;
      end if;
      OK := True;
   end Decode_State;

   procedure Encode_Penalty
     (Buf  : in out SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : Penalty_Record) is
   begin
      for I in 0 .. Penalty_Record_Bytes - 1 loop
         Buf (Off + I) := 0;
      end loop;
      for I in BSSID_Bytes'Range loop
         Buf (Off + I) := Item.BSSID (I);
      end loop;
      SHA.Write_LE64 (Buf, Off + 8, Item.Remaining_Ms);
   end Encode_Penalty;

   procedure Decode_Penalty
     (Buf  : SHA.Byte_Buffer;
      Off  : SHA.Byte_Index;
      Item : out Penalty_Record;
      OK   : out Boolean)
   is
      Rem_Ms : constant Unsigned_64 := SHA.Read_LE64 (Buf, Off + 8);
   begin
      Item := (others => <>);
      OK := False;
      if Rem_Ms = 0 or else Rem_Ms > 600_000 then
         return;
      end if;
      for I in BSSID_Bytes'Range loop
         Item.BSSID (I) := Buf (Off + I);
      end loop;
      Item.Remaining_Ms := Rem_Ms;
      OK := True;
   end Decode_Penalty;

end Wifi_Handoff_ABI;
