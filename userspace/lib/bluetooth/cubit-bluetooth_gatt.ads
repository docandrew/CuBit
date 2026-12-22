------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK Bluetooth Low Energy ATT / GATT Client Codec (Core Spec Vol 3
--  Parts F & G) for Battery Service (0x180F / 0x2A19) and HID over GATT
--  (HOGP 0x1812: Boot Keyboard 0x2A22, Boot Mouse 0x2A33, Report 0x2A4D,
--  and CCCD 0x2902 notification subscriptions).
--
--  @description
--  Fixed-capacity, zero-allocation ATT PDU encoders & decoders proved at
--  GNATprove Level 2 (0 unproved VCs, 0 pragma Assume). Runs over L2CAP
--  fixed channel CID_ATT (0x0004).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_GATT with
   SPARK_Mode => On
is
   --  ATT Opcodes (Core Spec Vol 3 Part F §3.4.8)
   ATT_Op_Error_Rsp              : constant Octet := 16#01#;
   ATT_Op_Exchange_MTU_Req       : constant Octet := 16#02#;
   ATT_Op_Exchange_MTU_Rsp       : constant Octet := 16#03#;
   ATT_Op_Find_Info_Req          : constant Octet := 16#04#;
   ATT_Op_Find_Info_Rsp          : constant Octet := 16#05#;
   ATT_Op_Read_By_Type_Req       : constant Octet := 16#08#;
   ATT_Op_Read_By_Type_Rsp       : constant Octet := 16#09#;
   ATT_Op_Read_Req               : constant Octet := 16#0A#;
   ATT_Op_Read_Rsp               : constant Octet := 16#0B#;
   ATT_Op_Read_By_Group_Type_Req : constant Octet := 16#10#;
   ATT_Op_Read_By_Group_Type_Rsp : constant Octet := 16#11#;
   ATT_Op_Write_Req              : constant Octet := 16#12#;
   ATT_Op_Write_Rsp              : constant Octet := 16#13#;
   ATT_Op_Handle_Value_Notify    : constant Octet := 16#1B#;
   ATT_Op_Write_Cmd              : constant Octet := 16#52#;

   ATT_Err_Attribute_Not_Found   : constant Octet := 16#0A#;

   Default_ATT_MTU : constant Unsigned_16 := 23;
   Preferred_ATT_MTU : constant Unsigned_16 := 247;

   Max_ATT_PDU_Bytes : constant := 64;
   subtype ATT_PDU_Length is Natural range 0 .. Max_ATT_PDU_Bytes;

   type ATT_Packet is record
      Length : ATT_PDU_Length := 0;
      Data   : Octet_Array (1 .. Max_ATT_PDU_Bytes) := [others => 0];
   end record;

   ---------------------------------------------------------------------------
   --  ATT Client Request Builders (All fit inside default 23-byte ATT MTU)
   ---------------------------------------------------------------------------
   procedure Build_Exchange_MTU_Req
     (Client_MTU : Unsigned_16;
      Packet     : out ATT_Packet)
   with
      Global => null,
      Pre    => Client_MTU >= Default_ATT_MTU,
      Post   => Packet.Length = 3;

   procedure Build_Read_By_Type_Req
     (Start_Handle : Active_GATT_Handle;
      End_Handle   : Active_GATT_Handle;
      UUID16       : GATT_UUID16;
      Packet       : out ATT_Packet)
   with
      Global => null,
      Pre    => Start_Handle <= End_Handle,
      Post   => Packet.Length = 7;

   procedure Build_Read_By_Group_Type_Req
     (Start_Handle : Active_GATT_Handle;
      End_Handle   : Active_GATT_Handle;
      UUID16       : GATT_UUID16;
      Packet       : out ATT_Packet)
   with
      Global => null,
      Pre    => Start_Handle <= End_Handle,
      Post   => Packet.Length = 7;

   procedure Build_Find_Info_Req
     (Start_Handle : Active_GATT_Handle;
      End_Handle   : Active_GATT_Handle;
      Packet       : out ATT_Packet)
   with
      Global => null,
      Pre    => Start_Handle <= End_Handle,
      Post   => Packet.Length = 5;

   procedure Build_Read_Req
     (Handle : Active_GATT_Handle;
      Packet : out ATT_Packet)
   with Global => null, Post => Packet.Length = 3;

   procedure Build_Write_CCCD_Req
     (Handle : Active_GATT_Handle;
      Notify : Boolean;
      Packet : out ATT_Packet)
   with Global => null, Post => Packet.Length = 5;

   procedure Build_Write_Cmd_Byte
     (Handle : Active_GATT_Handle;
      Value  : Octet;
      Packet : out ATT_Packet)
   with Global => null, Post => Packet.Length = 4;

   ---------------------------------------------------------------------------
   --  ATT Response & Notification Decoders
   ---------------------------------------------------------------------------
   type ATT_Error_Info is record
      Request_Opcode : Octet       := 0;
      Attr_Handle    : GATT_Handle := No_GATT_Handle;
      Error_Code     : Octet       := 0;
   end record;

   procedure Decode_Error_Rsp
     (PDU    : Octet_Array;
      Info   : out ATT_Error_Info;
      Status : out Decode_Status)
   with Global => null;

   procedure Decode_Exchange_MTU_Rsp
     (PDU        : Octet_Array;
      Server_MTU : out Unsigned_16;
      Status     : out Decode_Status)
   with Global => null;

   --  Decoded Read_By_Type_Rsp entry (e.g., 0x2A19 Battery Level value or
   --  0x2803 Characteristic Declaration).
   Max_ATT_Items     : constant := 8;
   Max_Attr_Val_Len  : constant := 24;
   subtype ATT_Item_Count is Natural range 0 .. Max_ATT_Items;
   subtype ATT_Item_Index is Positive range 1 .. Max_ATT_Items;
   subtype Attr_Val_Len   is Natural range 0 .. Max_Attr_Val_Len;

   type ATT_Type_Entry is record
      Handle    : GATT_Handle  := No_GATT_Handle;
      Value_Len : Attr_Val_Len := 0;
      Value     : Octet_Array (1 .. Max_Attr_Val_Len) := [others => 0];
   end record;

   type ATT_Type_Entry_Array is array (ATT_Item_Index) of ATT_Type_Entry;

   type Read_By_Type_List is record
      Count   : ATT_Item_Count       := 0;
      Entries : ATT_Type_Entry_Array := [others => (others => <>)];
   end record;

   procedure Decode_Read_By_Type_Rsp
     (PDU    : Octet_Array;
      List   : out Read_By_Type_List;
      Status : out Decode_Status)
   with Global => null;

   --  Extract a 16-bit Characteristic Declaration (0x2803 value: 5 bytes:
   --  Properties(1) + Value_Handle(2) + UUID16(2)).
   type GATT_Char_Decl is record
      Properties   : Octet       := 0;
      Value_Handle : GATT_Handle := No_GATT_Handle;
      UUID16       : GATT_UUID16 := 0;
   end record;

   procedure Decode_Char_Declaration_16
     (Entry_Item : ATT_Type_Entry;
      Decl       : out GATT_Char_Decl;
      Is_UUID16  : out Boolean)
   with Global => null;

   --  Find_Info_Rsp (0x05, format 1 = 16-bit UUIDs): locates CCCD 0x2902.
   type ATT_Info_Pair is record
      Handle : GATT_Handle := No_GATT_Handle;
      UUID16 : GATT_UUID16 := 0;
   end record;

   type ATT_Info_Array is array (ATT_Item_Index) of ATT_Info_Pair;

   type Find_Info_List is record
      Count : ATT_Item_Count := 0;
      Pairs : ATT_Info_Array := [others => (others => <>)];
   end record;

   procedure Decode_Find_Info_Rsp
     (PDU    : Octet_Array;
      List   : out Find_Info_List;
      Status : out Decode_Status)
   with Global => null;

   --  Read_Rsp (0x0B) & Handle_Value_Notification (0x1B).
   Max_Notify_Bytes : constant := 64;
   subtype Notify_Length is Natural range 0 .. Max_Notify_Bytes;

   type ATT_Notification is record
      Handle : GATT_Handle   := No_GATT_Handle;
      Length : Notify_Length := 0;
      Data   : Octet_Array (1 .. Max_Notify_Bytes) := [others => 0];
   end record;

   procedure Decode_Notification
     (PDU    : Octet_Array;
      Note   : out ATT_Notification;
      Status : out Decode_Status)
   with Global => null;

   procedure Decode_Battery_Read_Rsp
     (PDU     : Octet_Array;
      Battery : out Optional_Battery;
      Status  : out Decode_Status)
   with Global => null;

   function Decode_Battery_Octet (B : Octet) return Optional_Battery is
     (if B <= 100 then (Known => True, Percent => Battery_Level (B)) else No_Battery);

end CuBit.Bluetooth_GATT;
