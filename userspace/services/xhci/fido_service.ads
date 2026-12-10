------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  System-only USB FIDO2 / CTAPHID (HID Usage Page 0xF1D0) 64-byte interrupt
--  report server inside xhci.drv. Only accepts requests carrying
--  USB_CCID_Protocol.CCID_Badge from Domain_Identities.System_Domain
--  (hwkey.svc).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Messages; use CuBit.Messages;

package FIDO_Service is
   function Busy return Boolean;
   procedure Complete (Progressed : out Boolean);
   procedure Serve (Sender : Process_ID; Request : Message);
end FIDO_Service;
