------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Desktop's startup capabilities (CAP-002), looked up once.
--
--  @description
--  The startup table is loaded before the program's own units elaborate
--  and never changes afterwards, so each endpoint is read from it once
--  here; the hot paths (every frame's present) use these constants. Global
--  => null on the accessors records that assumption for SPARK callers.
------------------------------------------------------------------------------
with CuBit.Handles;
with CuBit.Handles.Services;
with Startup;

package Desktop_Endpoints with SPARK_Mode => Off is
   Display_Service : constant CuBit.Handles.Endpoint := Startup.Display;
   --  Raw, for the asynchronous launch-menu refresh (Desktop_Launch_Refresh);
   --  everything else reads its settings through Startup.Settings.
   Config_Service  : constant CuBit.Handles.Endpoint := CuBit.Handles.Services.Config.Handle (Startup.Config);
   Process_Manager : constant CuBit.Handles.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Process_Manager);
   --  The Launch badge into the user session (CAP-012): the Apps menu's
   --  OP_LAUNCH goes through it.
   Launch : constant CuBit.Handles.Endpoint :=
     CuBit.Handles.Services.Process_Manager.Handle (Startup.Launch);
   --  logstore's observer role (the bootstrap screen's recent records).
   Log_Observer    : constant CuBit.Handles.Services.Log_Observer.Endpoint := Startup.Log_Observer;
   Files           : constant CuBit.Handles.Endpoint := Startup.Filesystem;
   --  The clock service; null when the profile starts none (no time shown).
   --  Supports late introduction (BOOT-003.1) when started after desktop.svc.
   function Clock_Service return CuBit.Handles.Endpoint with Global => null;
   --  The mixer's control endpoint; null without an audio device.
   Mixer_Control   : constant CuBit.Handles.Endpoint :=
     (if Startup.Mixer_Control.Present then Startup.Mixer_Control.Value
      else CuBit.Handles.No_Endpoint);
   --  wifi.svc's control endpoint (the Wi-Fi item; Desktop_Network_Refresh)
   --  and netmgr's (the wired item and addressing); null without them.
   Wifi_Service    : constant CuBit.Handles.Endpoint :=
     (if Startup.Wifi.Present then Startup.Wifi.Value else CuBit.Handles.No_Endpoint);
   Net_Manager     : constant CuBit.Handles.Endpoint :=
     (if Startup.Netmgr.Present then Startup.Netmgr.Value else CuBit.Handles.No_Endpoint);
   --  power.svc, badged as Desktop's requester (Shut Down...); null until
   --  started or introduced late (BOOT-003.1).
   function Power_Service return CuBit.Handles.Endpoint with Global => null;
   --  power.svc's power sources, read only (the Battery item, PWR-004;
   --  Desktop_Power_Refresh); supports late introduction (BOOT-003.1).
   function Power_Sources return CuBit.Handles.Endpoint with Global => null;
   --  devmgr's renderer report, badged to post (GPU-014,
   --  Desktop_Renderer_Report); null without the grant.
   Graphics_Poster : constant CuBit.Handles.Endpoint :=
     (if Startup.Graphics_Poster.Present then Startup.Graphics_Poster.Value else CuBit.Handles.No_Endpoint);
   --  hwkey.svc (Slice C): hardware security key (PIV/CCID) & TOTP 2FA broker;
   --  supports late introduction (BOOT-003.1).
   function HWKey_Service return CuBit.Handles.Endpoint with Global => null;
   --  camera.svc (Role 64): unforgeable privacy indicator query; null on
   --  minimal profiles without camera.svc.
   Camera_Service  : constant CuBit.Handles.Endpoint :=
     (if Startup.Camera.Present then Startup.Camera.Value else CuBit.Handles.No_Endpoint);
   --  bluetooth.svc (Role 65): peripheral battery summary in Deskbar panel.
   Bluetooth_Service : constant CuBit.Handles.Endpoint :=
     (if Startup.Bluetooth.Present then Startup.Bluetooth.Value else CuBit.Handles.No_Endpoint);

   --  Begin background late-introduction waits for optional services started
   --  after desktop.svc (clock, power, power-sources, hwkey).
   procedure Start_Late_Introductions;

   --  The admitted render session, or the null handle (software start).
   function Render return CuBit.Handles.Endpoint with Global => null;
   function Display return CuBit.Handles.Endpoint is (Display_Service) with Global => null;
end Desktop_Endpoints;
