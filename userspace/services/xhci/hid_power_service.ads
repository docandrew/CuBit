------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  System-only raw USB HID Power Device IPC service inside xhci.drv.
--
--  @description
--  Accepts requests carrying USB_HID_Raw_Protocol.HID_Power_Badge from
--  Domain_Identities.System_Domain (usb-ups.svc). Performs zero HID Report
--  Descriptor item parsing or UPS policy: exposes raw descriptor fetch,
--  asynchronous EP0 GET_REPORT, non-blocking Interrupt-IN packet drain, and
--  instant notification wake on Interrupt-IN arrival or attach/detach.
------------------------------------------------------------------------------
with CuBit.Messages; use CuBit.Messages;

package HID_Power_Service is
   function Busy return Boolean;
   procedure Serve (Sender : Process_ID; Request : Message);
   procedure Complete (Progressed : out Boolean);
end HID_Power_Service;
