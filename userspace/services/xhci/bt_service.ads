------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  System-only USB Bluetooth HCI (Class 0xE0/0x01/0x01) thin transport server
--  inside xhci.drv.
--
--  @description
--  Accepts requests carrying CuBit.USB_BT_Protocol.BT_Badge exclusively from
--  Domain_Identities.System_Domain (bluetooth.svc). Performs zero HCI, L2CAP,
--  SDP, or profile parsing inside xhci.drv, and scrubs command/ACL DMA pages
--  after every transfer.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Messages; use CuBit.Messages;

package BT_Service is
   function Busy return Boolean;
   procedure Complete (Progressed : out Boolean);
   procedure Serve (Sender : Process_ID; Request : Message);
end BT_Service;
