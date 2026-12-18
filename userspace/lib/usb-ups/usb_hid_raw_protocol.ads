------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  System-only raw USB HID Power Device transport IPC protocol
--  (devmgr <-> usb-ups.svc <-> xhci.drv).
--
--  @description
--  Mirrors USB_Music_Protocol and USB_CCID_Protocol: xhci.drv remains a thin,
--  privilege-minimized USB transport (zero HID Report Descriptor item parsing
--  or UPS policy). devmgr hands System-only usb-ups.svc a badged endpoint to
--  each xhci.drv instance carrying HID_Power_Badge.
--
--  Operations:
--    * Op_Devmgr_Get_USB_HID_Power (devmgr, System_Domain only):
--        words(0) = xhci controller index (0, 1, ...)
--        Reply: w0 = total xhci count, w1 = 1 if badged endpoint carried else 0.
--    * Op_HID_Power_Status (xhci.drv, HID_Power_Badge + System_Domain):
--        Reply REPLY_OK (4 words):
--          w0 = flags (bit 0: Flag_Present, bit 1: Flag_Has_Intr_In)
--          w1 = generation (monotonically incremented on attach AND detach)
--          w2 = VID (bits 0..15) | PID (bits 16..31)
--               | Interface_Number (bits 32..39) | Intr_Packet_Bytes (bits 40..47)
--          w3 = Report_Desc_Bytes (0 .. 4096, from HID descriptor wDescriptorLength)
--    * Op_HID_Power_Get_Report_Desc (xhci.drv):
--        words(0) = max_length (1 .. Max_Report_Desc_Bytes)
--        Offers writable memory loan (>= max_length bytes).
--        Runs EP0 GET_DESCRIPTOR(HID_REPORT) asynchronously; copies bytes into
--        loan; replies REPLY_OK (w0 = actual_bytes, w1 = generation).
--    * Op_HID_Power_Get_Report (xhci.drv):
--        words(0) = report_type (Report_Type_Input = 1 or Report_Type_Feature = 3)
--        words(1) = report_id (0 .. 255)
--        words(2) = max_length (1 .. Max_Report_Bytes)
--        Offers writable memory loan (>= max_length bytes).
--        Runs EP0 GET_REPORT asynchronously (with EP0 stall recovery on STALL);
--        copies bytes into loan; replies REPLY_OK (w0 = actual_bytes, w1 = generation).
--    * Op_HID_Power_Attach_Wake (xhci.drv):
--        Offers a Notifications.Waker handle. xhci.drv wakes it immediately on
--        every Interrupt-IN report arrival and on attach/detach generation changes.
--        Reply: REPLY_OK (w0 = generation).
--    * Op_HID_Power_Poll_Intr (xhci.drv):
--        words(0) = max_length (1 .. Max_Intr_Packet_Bytes)
--        Offers writable memory loan (>= max_length bytes).
--        Pops one queued Interrupt-IN report packet into the loan (non-blocking).
--        Reply: REPLY_OK (w0 = actual_bytes [0 if empty], w1 = generation,
--                         w2 = remaining_queued, w3 = dropped_count).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package USB_HID_Raw_Protocol with
   SPARK_Mode => On,
   Pure
is
   HID_Power_Badge : constant Unsigned_64 := 16#5553_4248_4944_5057#;  -- "USBHIDPW"

   --  devmgr -> usb-ups.svc discovery (System_Domain only).
   Op_Devmgr_Get_USB_HID_Power : constant Unsigned_32 := 16#5F01#;

   --  usb-ups.svc -> xhci.drv (requires HID_Power_Badge + System_Domain).
   Op_HID_Power_Status          : constant Unsigned_32 := 16#5F02#;
   Op_HID_Power_Get_Report_Desc : constant Unsigned_32 := 16#5F03#;
   Op_HID_Power_Get_Report      : constant Unsigned_32 := 16#5F04#;
   Op_HID_Power_Attach_Wake     : constant Unsigned_32 := 16#5F05#;
   Op_HID_Power_Poll_Intr       : constant Unsigned_32 := 16#5F06#;

   Reply_OK  : constant Unsigned_32 := 16#F000#;
   Reply_Err : constant Unsigned_32 := 16#F001#;

   Flag_Present     : constant Unsigned_64 := 1;
   Flag_Has_Intr_In : constant Unsigned_64 := 2;

   --  USB HID 1.11 Section 7.2.1 GET_REPORT wValue high byte (Report Type).
   Report_Type_Input   : constant Unsigned_64 := 1;
   Report_Type_Feature : constant Unsigned_64 := 3;

   Max_Report_Desc_Bytes : constant := 4096;
   Max_Report_Bytes      : constant := 256;
   Max_Intr_Packet_Bytes : constant := 64;

   Err_Unauthorized : constant Unsigned_64 := 1;
   Err_No_Device    : constant Unsigned_64 := 2;
   Err_Busy         : constant Unsigned_64 := 3;
   Err_Bad_Length   : constant Unsigned_64 := 4;
   Err_Bad_Loan     : constant Unsigned_64 := 5;
   Err_Transfer     : constant Unsigned_64 := 6;
   Err_Bad_Report   : constant Unsigned_64 := 7;

   function Pack_Device_Info
     (Vendor_ID        : Unsigned_16;
      Product_ID       : Unsigned_16;
      Interface_Number : Unsigned_8;
      Intr_Packet_Size : Unsigned_8) return Unsigned_64
   is
     (Unsigned_64 (Vendor_ID)
      or Shift_Left (Unsigned_64 (Product_ID), 16)
      or Shift_Left (Unsigned_64 (Interface_Number), 32)
      or Shift_Left (Unsigned_64 (Intr_Packet_Size), 40));

   function Vendor_ID_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Word and 16#FFFF#));

   function Product_ID_Of (Word : Unsigned_64) return Unsigned_16 is
     (Unsigned_16 (Shift_Right (Word, 16) and 16#FFFF#));

   function Interface_Of (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 32) and 16#FF#));

   function Intr_Packet_Of (Word : Unsigned_64) return Unsigned_8 is
     (Unsigned_8 (Shift_Right (Word, 40) and 16#FF#));
end USB_HID_Raw_Protocol;
