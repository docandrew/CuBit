------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_GATT with
   SPARK_Mode => On
is
   procedure Build_Exchange_MTU_Req
     (Client_MTU : Unsigned_16;
      Packet     : out ATT_Packet)
   is
   begin
      Packet := (Length => 3, Data => [others => 0]);
      Packet.Data (1) := ATT_Op_Exchange_MTU_Req;
      Packet.Data (2) := LE16_Lo (Client_MTU);
      Packet.Data (3) := LE16_Hi (Client_MTU);
   end Build_Exchange_MTU_Req;

   procedure Build_Read_By_Type_Req
     (Start_Handle : Active_GATT_Handle;
      End_Handle   : Active_GATT_Handle;
      UUID16       : GATT_UUID16;
      Packet       : out ATT_Packet)
   is
   begin
      Packet := (Length => 7, Data => [others => 0]);
      Packet.Data (1) := ATT_Op_Read_By_Type_Req;
      Packet.Data (2) := LE16_Lo (Unsigned_16 (Start_Handle));
      Packet.Data (3) := LE16_Hi (Unsigned_16 (Start_Handle));
      Packet.Data (4) := LE16_Lo (Unsigned_16 (End_Handle));
      Packet.Data (5) := LE16_Hi (Unsigned_16 (End_Handle));
      Packet.Data (6) := LE16_Lo (Unsigned_16 (UUID16));
      Packet.Data (7) := LE16_Hi (Unsigned_16 (UUID16));
   end Build_Read_By_Type_Req;

   procedure Build_Read_By_Group_Type_Req
     (Start_Handle : Active_GATT_Handle;
      End_Handle   : Active_GATT_Handle;
      UUID16       : GATT_UUID16;
      Packet       : out ATT_Packet)
   is
   begin
      Packet := (Length => 7, Data => [others => 0]);
      Packet.Data (1) := ATT_Op_Read_By_Group_Type_Req;
      Packet.Data (2) := LE16_Lo (Unsigned_16 (Start_Handle));
      Packet.Data (3) := LE16_Hi (Unsigned_16 (Start_Handle));
      Packet.Data (4) := LE16_Lo (Unsigned_16 (End_Handle));
      Packet.Data (5) := LE16_Hi (Unsigned_16 (End_Handle));
      Packet.Data (6) := LE16_Lo (Unsigned_16 (UUID16));
      Packet.Data (7) := LE16_Hi (Unsigned_16 (UUID16));
   end Build_Read_By_Group_Type_Req;

   procedure Build_Find_Info_Req
     (Start_Handle : Active_GATT_Handle;
      End_Handle   : Active_GATT_Handle;
      Packet       : out ATT_Packet)
   is
   begin
      Packet := (Length => 5, Data => [others => 0]);
      Packet.Data (1) := ATT_Op_Find_Info_Req;
      Packet.Data (2) := LE16_Lo (Unsigned_16 (Start_Handle));
      Packet.Data (3) := LE16_Hi (Unsigned_16 (Start_Handle));
      Packet.Data (4) := LE16_Lo (Unsigned_16 (End_Handle));
      Packet.Data (5) := LE16_Hi (Unsigned_16 (End_Handle));
   end Build_Find_Info_Req;

   procedure Build_Read_Req
     (Handle : Active_GATT_Handle;
      Packet : out ATT_Packet)
   is
   begin
      Packet := (Length => 3, Data => [others => 0]);
      Packet.Data (1) := ATT_Op_Read_Req;
      Packet.Data (2) := LE16_Lo (Unsigned_16 (Handle));
      Packet.Data (3) := LE16_Hi (Unsigned_16 (Handle));
   end Build_Read_Req;

   procedure Build_Write_CCCD_Req
     (Handle : Active_GATT_Handle;
      Notify : Boolean;
      Packet : out ATT_Packet)
   is
   begin
      Packet := (Length => 5, Data => [others => 0]);
      Packet.Data (1) := ATT_Op_Write_Req;
      Packet.Data (2) := LE16_Lo (Unsigned_16 (Handle));
      Packet.Data (3) := LE16_Hi (Unsigned_16 (Handle));
      Packet.Data (4) := (if Notify then 16#01# else 16#00#);
      Packet.Data (5) := 16#00#;
   end Build_Write_CCCD_Req;

   procedure Build_Write_Cmd_Byte
     (Handle : Active_GATT_Handle;
      Value  : Octet;
      Packet : out ATT_Packet)
   is
   begin
      Packet := (Length => 4, Data => [others => 0]);
      Packet.Data (1) := ATT_Op_Write_Cmd;
      Packet.Data (2) := LE16_Lo (Unsigned_16 (Handle));
      Packet.Data (3) := LE16_Hi (Unsigned_16 (Handle));
      Packet.Data (4) := Value;
   end Build_Write_Cmd_Byte;

   procedure Decode_Error_Rsp
     (PDU    : Octet_Array;
      Info   : out ATT_Error_Info;
      Status : out Decode_Status)
   is
   begin
      Info := (others => <>);
      if PDU'Length < 5 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= ATT_Op_Error_Rsp then
         Status := Malformed;
         return;
      end if;
      Info.Request_Opcode := PDU (PDU'First + 1);
      Info.Attr_Handle := GATT_Handle (Read_LE16 (PDU (PDU'First + 2), PDU (PDU'First + 3)));
      Info.Error_Code := PDU (PDU'First + 4);
      Status := OK;
   end Decode_Error_Rsp;

   procedure Decode_Exchange_MTU_Rsp
     (PDU        : Octet_Array;
      Server_MTU : out Unsigned_16;
      Status     : out Decode_Status)
   is
   begin
      Server_MTU := Default_ATT_MTU;
      if PDU'Length < 3 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= ATT_Op_Exchange_MTU_Rsp then
         Status := Malformed;
         return;
      end if;
      declare
         Raw : constant Unsigned_16 := Read_LE16 (PDU (PDU'First + 1), PDU (PDU'First + 2));
      begin
         Server_MTU := (if Raw < Default_ATT_MTU then Default_ATT_MTU else Raw);
      end;
      Status := OK;
   end Decode_Exchange_MTU_Rsp;

   procedure Decode_Read_By_Type_Rsp
     (PDU    : Octet_Array;
      List   : out Read_By_Type_List;
      Status : out Decode_Status)
   is
   begin
      List := (others => <>);
      if PDU'Length < 4 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= ATT_Op_Read_By_Type_Rsp then
         Status := Malformed;
         return;
      end if;
      declare
         Pair_Len : constant Natural := Natural (PDU (PDU'First + 1));
         Body_Len : constant Natural := PDU'Length - 2;
         Off      : Natural := 0;
      begin
         if Pair_Len < 3 or else Body_Len < Pair_Len then
            Status := Malformed;
            return;
         end if;
         while Off <= Body_Len - Pair_Len and then List.Count < Max_ATT_Items loop
            pragma Loop_Variant (Increases => Off);
            declare
               Idx     : constant ATT_Item_Index := List.Count + 1;
               Val_Len : constant Attr_Val_Len := Natural'Min (Pair_Len - 2, Max_Attr_Val_Len);
               Base    : constant Positive := PDU'First + 2 + Off;
            begin
               List.Entries (Idx).Handle :=
                 GATT_Handle (Read_LE16 (PDU (Base), PDU (Base + 1)));
               List.Entries (Idx).Value_Len := Val_Len;
               for K in 1 .. Val_Len loop
                  List.Entries (Idx).Value (K) := PDU (Base + 1 + K);
               end loop;
               List.Count := Idx;
            end;
            Off := Off + Pair_Len;
         end loop;
         Status := OK;
      end;
   end Decode_Read_By_Type_Rsp;

   procedure Decode_Char_Declaration_16
     (Entry_Item : ATT_Type_Entry;
      Decl       : out GATT_Char_Decl;
      Is_UUID16  : out Boolean)
   is
   begin
      Decl := (others => <>);
      Is_UUID16 := False;
      if Entry_Item.Value_Len = 5 then
         Decl.Properties := Entry_Item.Value (1);
         Decl.Value_Handle := GATT_Handle (Read_LE16 (Entry_Item.Value (2), Entry_Item.Value (3)));
         Decl.UUID16 := GATT_UUID16 (Read_LE16 (Entry_Item.Value (4), Entry_Item.Value (5)));
         Is_UUID16 := True;
      end if;
   end Decode_Char_Declaration_16;

   procedure Decode_Find_Info_Rsp
     (PDU    : Octet_Array;
      List   : out Find_Info_List;
      Status : out Decode_Status)
   is
   begin
      List := (others => <>);
      if PDU'Length < 6 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= ATT_Op_Find_Info_Rsp then
         Status := Malformed;
         return;
      end if;
      declare
         Fmt      : constant Octet := PDU (PDU'First + 1);
         Body_Len : constant Natural := PDU'Length - 2;
         Off      : Natural := 0;
      begin
         if Fmt /= 1 then
            --  Format 2 (128-bit UUIDs) is valid ATT; return empty 16-bit list cleanly.
            Status := (if Fmt = 2 then OK else Malformed);
            return;
         end if;
         while Off <= Body_Len - 4 and then List.Count < Max_ATT_Items loop
            pragma Loop_Variant (Increases => Off);
            declare
               Idx  : constant ATT_Item_Index := List.Count + 1;
               Base : constant Positive := PDU'First + 2 + Off;
            begin
               List.Pairs (Idx).Handle := GATT_Handle (Read_LE16 (PDU (Base), PDU (Base + 1)));
               List.Pairs (Idx).UUID16 := GATT_UUID16 (Read_LE16 (PDU (Base + 2), PDU (Base + 3)));
               List.Count := Idx;
            end;
            Off := Off + 4;
         end loop;
         Status := OK;
      end;
   end Decode_Find_Info_Rsp;

   procedure Decode_Notification
     (PDU    : Octet_Array;
      Note   : out ATT_Notification;
      Status : out Decode_Status)
   is
   begin
      Note := (others => <>);
      if PDU'Length < 3 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= ATT_Op_Handle_Value_Notify then
         Status := Malformed;
         return;
      end if;
      Note.Handle := GATT_Handle (Read_LE16 (PDU (PDU'First + 1), PDU (PDU'First + 2)));
      declare
         Copy_Len : constant Notify_Length := Natural'Min (PDU'Length - 3, Max_Notify_Bytes);
      begin
         Note.Length := Copy_Len;
         for K in 1 .. Copy_Len loop
            Note.Data (K) := PDU (PDU'First + 2 + K);
         end loop;
      end;
      Status := OK;
   end Decode_Notification;

   procedure Decode_Battery_Read_Rsp
     (PDU     : Octet_Array;
      Battery : out Optional_Battery;
      Status  : out Decode_Status)
   is
   begin
      Battery := No_Battery;
      if PDU'Length < 2 then
         Status := Truncated;
         return;
      end if;
      if PDU (PDU'First) /= ATT_Op_Read_Rsp then
         Status := Malformed;
         return;
      end if;
      Battery := Decode_Battery_Octet (PDU (PDU'First + 1));
      Status := OK;
   end Decode_Battery_Read_Rsp;

end CuBit.Bluetooth_GATT;
