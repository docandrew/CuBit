------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  System-only USB CCID (Class 0x0B) bulk transfer server inside xhci.drv
--  (Slice C). Only accepts requests carrying USB_CCID_Protocol.CCID_Badge
--  from Domain_Identities.System_Domain (hwkey.svc).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Messages; use CuBit.Messages;

package CCID_Service is
   function Busy return Boolean;
   procedure Complete (Progressed : out Boolean);
   procedure Serve (Sender : Process_ID; Request : Message);
end CCID_Service;
