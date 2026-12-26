------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  System-only USB Bluetooth HCI transport IPC protocol
--  (devmgr.svc <-> bluetooth.svc <-> xhci.drv).
--
--  @description
--  Mirrors USB_HID_Raw_Protocol and USB_CCID_Protocol: xhci.drv acts purely
--  as a thin USB Class 0xE0/0x01/0x01 HCI transport (zero HCI/L2CAP/SDP
--  parsing inside xhci.drv). devmgr.svc mints a badged copy of each live
--  xhci.drv mailbox endpoint with BT_Badge exclusively for System_Domain
--  callers (bluetooth.svc). xhci.drv enforces BOTH BT_Badge and
--  senderDomain = System_Domain on every operation.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;

package CuBit.USB_BT_Protocol with
   Pure,
   SPARK_Mode => On
is
   package BT renames CuBit.Bluetooth_Types;
   package F  renames CuBit.Foundation;
   package AP renames CuBit.Foundation.Authority_Policy;

   --  Unforgeable endpoint badge minted only by devmgr for bluetooth.svc.
   --  ASCII "USBBTHCI", disjoint from Block_Unit_Badges, CCID, Music, HIDPW.
   BT_Badge : constant Unsigned_64 := 16#5553_4242_5448_4349#;

   --  Unforgeable devmgr caller badge from the single Foundation policy table.
   Devmgr_BT_Caller_Tag : constant Unsigned_64 := Unsigned_64 (AP.Badge_Devmgr_USB_BT);

   --  devmgr.svc -> bluetooth.svc discovery (System_Domain only).
   --    words(0) = xHCI controller ordinal (0, 1, ...)
   --    Reply REPLY_OK: w0 = total xHCI count, w1 = 1 if badged endpoint carried.
   Op_Devmgr_Get_USB_BT : constant Unsigned_32 := 16#5E01#;

   --  bluetooth.svc -> xhci.drv (requires BT_Badge + System_Domain).
   --  Op_BT_Status:
   --    Reply REPLY_OK (4 words):
   --      w0 = flags (Flag_Present | Flag_Has_Event_In | Flag_Has_ACL_In | Flag_Has_ACL_Out)
   --      w1 = generation (monotonically incremented on attach AND detach)
   --      w2 = Pack_Device_Info (VID, PID, Interface_Number, Event_MPS)
   --      w3 = Pack_Endpoint_Info (ACL_In_MPS, ACL_Out_MPS, Slot_ID)
   Op_BT_Status       : constant Unsigned_32 := 16#5E02#;

   --  Op_BT_Attach_Wake:
   --    Offers 1 Notifications.Waker handle. xhci.drv wakes it on HCI Event
   --    arrival, ACL RX arrival, or attach/detach generation change.
   --    Reply REPLY_OK (1 word): w0 = generation.
   Op_BT_Attach_Wake  : constant Unsigned_32 := 16#5E03#;

   --  Op_BT_Send_Command:
   --    words(0) = command_length (3 .. Max_HCI_Command_Bytes)
   --    Offers read-only memory loan (>= command_length bytes).
   --    Sends EP0 Class Device OUT (bmRequestType=0x20, bRequest=0x00, wValue=0,
   --    wIndex=0) asynchronously and scrubs DMA buffer after completion.
   --    Reply REPLY_OK (2 words): w0 = bytes_sent, w1 = generation.
   Op_BT_Send_Command : constant Unsigned_32 := 16#5E04#;

   --  Op_BT_Poll_Event:
   --    words(0) = max_length (1 .. Max_HCI_Event_Bytes)
   --    Offers writable memory loan (>= max_length bytes).
   --    Pops one queued Interrupt-IN HCI Event packet (non-blocking).
   --    Reply REPLY_OK (4 words):
   --      w0 = actual_bytes (0 if empty), w1 = generation,
   --      w2 = remaining_queued, w3 = dropped_count.
   Op_BT_Poll_Event   : constant Unsigned_32 := 16#5E05#;

   --  Op_BT_Send_ACL:
   --    words(0) = acl_length (4 .. Max_ACL_Packet_Bytes)
   --    Offers read-only memory loan (>= acl_length bytes).
   --    Sends Bulk OUT ACL Data packet asynchronously and scrubs DMA buffer.
   --    Reply REPLY_OK (2 words): w0 = bytes_sent, w1 = generation.
   Op_BT_Send_ACL     : constant Unsigned_32 := 16#5E06#;

   --  Op_BT_Poll_ACL:
   --    words(0) = max_length (1 .. Max_ACL_Packet_Bytes)
   --    Offers writable memory loan (>= max_length bytes).
   --    Pops one queued Bulk-IN ACL Data packet (non-blocking).
   --    Reply REPLY_OK (4 words):
   --      w0 = actual_bytes (0 if empty), w1 = generation,
   --      w2 = remaining_queued, w3 = dropped_count.
   Op_BT_Poll_ACL     : constant Unsigned_32 := 16#5E07#;

   Reply_OK  : constant Unsigned_32 := 16#F000#;
   Reply_Err : constant Unsigned_32 := 16#F001#;

   Flag_Present      : constant Unsigned_64 := 2 ** 0;
   Flag_Has_Event_In : constant Unsigned_64 := 2 ** 1;
   Flag_Has_ACL_In   : constant Unsigned_64 := 2 ** 2;
   Flag_Has_ACL_Out  : constant Unsigned_64 := 2 ** 3;

   Min_HCI_Command_Bytes : constant := 3;
   Min_ACL_Packet_Bytes  : constant := 4;

   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Device    : constant Unsigned_64 := 2;
   Err_Busy         : constant Unsigned_64 := 3;
   Err_Bad_Length   : constant Unsigned_64 := 4;
   Err_Bad_Loan     : constant Unsigned_64 := 5;
   Err_Transfer     : constant Unsigned_64 := 6;

   ---------------------------------------------------------------------------
   --  Strong-Typed Word Packing / Unpacking
   ---------------------------------------------------------------------------
   function Pack_Device_Info
     (Vendor_ID        : BT.USB_Vendor_ID;
      Product_ID       : BT.USB_Product_ID;
      Interface_Number : Unsigned_8;
      Event_Packet_Max : Unsigned_16) return Unsigned_64
   is
     (Unsigned_64 (Vendor_ID)
      or Shift_Left (Unsigned_64 (Product_ID), 16)
      or Shift_Left (Unsigned_64 (Interface_Number), 32)
      or Shift_Left (Unsigned_64 (Event_Packet_Max), 40));

   function Vendor_ID_Of (Word : Unsigned_64) return BT.USB_Vendor_ID is
     (BT.USB_Vendor_ID (Word and 16#FFFF#));

   function Product_ID_Of (Word : Unsigned_64) return BT.USB_Product_ID is
     (BT.USB_Product_ID (Shift_Right (Word, 16) and 16#FFFF#));

   function Interface_Of (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 32) and 16#FF#));

   function Event_Packet_Max_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Shift_Right (Word, 40) and 16#FFFF#));

   function Pack_Endpoint_Info
     (ACL_In_Packet_Max  : Unsigned_16;
      ACL_Out_Packet_Max : Unsigned_16;
      Slot_ID            : Unsigned_8) return Unsigned_64
   is
     (Unsigned_64 (ACL_In_Packet_Max)
      or Shift_Left (Unsigned_64 (ACL_Out_Packet_Max), 16)
      or Shift_Left (Unsigned_64 (Slot_ID), 32));

   function ACL_In_Packet_Max_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Word and 16#FFFF#));

   function ACL_Out_Packet_Max_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Shift_Right (Word, 16) and 16#FFFF#));

   function Slot_ID_Of (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 32) and 16#FF#));

end CuBit.USB_BT_Protocol;
