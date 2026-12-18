------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  In-process USB HID Power Device (UPS) watcher for power.svc.
--
--  @description
--  Talks directly to xhci.drv over the thin USB_HID_Raw_Protocol transport
--  (badged HID_Power_Badge endpoints discovered through devmgr), parses
--  standard HID Power Device Class (Usage Page 0x84/0x85) descriptors and
--  reports via SPARK-proved USB_UPS_HID, and hands normalized
--  CuBit.Power_Sources.Source snapshots to Power_Source_Service on power.svc's
--  main thread via an atomic seqlock + main-thread waker.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles.Notifications;
with CuBit.Handles.Startup;
with CuBit.Power_Sources;

package Power_USB_UPS is
   procedure Start
     (Devmgr    : CuBit.Handles.Startup.Optional_Endpoint;
      Wake_Main : CuBit.Handles.Notifications.Waker);

   procedure Stop;

   procedure Take_Update
     (Changed       : out Boolean;
      Present       : out Boolean;
      Source        : out CuBit.Power_Sources.Source;
      Updated_At_Ms : out Unsigned_64);
end Power_USB_UPS;
