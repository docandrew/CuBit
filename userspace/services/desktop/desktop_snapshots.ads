------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Desktop Settings IPC adapter for snapshots.svc (CuBit.Snapshot_Client)
--  and secrets.svc local builder key status/init (CuBit.Secrets_Protocol).
--  All blocking IPC runs asynchronously on Desktop_Async_Worker
--  signaling Desktop_Async_Worker.Worker_Wake_Badge (16#0100#).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Handles.Startup;
with Desktop_Async_Worker;
with Desktop_Settings;

package Desktop_Snapshots is
   Worker_Wake_Badge : constant Interfaces.Unsigned_64 :=
     Desktop_Async_Worker.Worker_Wake_Badge;

   procedure Initialize
     (Observer : CuBit.Handles.Startup.Optional_Endpoint;
      Control  : CuBit.Handles.Startup.Optional_Endpoint;
      Secrets  : CuBit.Handles.Startup.Optional_Endpoint);

   procedure Refresh (View : in out Desktop_Settings.State);

   procedure Refresh_Builder_Key (View : in out Desktop_Settings.State);

   procedure Init_Builder_Key (View : in out Desktop_Settings.State);

   --  TRUST-001.4: System-domain-only IPC to secrets.svc to persist a
   --  third-party publisher CA strictly capped at Applications_Only ceiling
   --  for Prefix into @system/trust/local-builders (procmgr reloads live).
   procedure Enroll_Scoped_Signer
     (Prefix   : String;
      CA_DER   : String;
      Enrolled : out Boolean;
      Status   : out Desktop_Settings.Monitor_Line);

   procedure Handle_Action
     (View    : in out Desktop_Settings.State;
      Changed : out Boolean);

   procedure Tick_Try_Countdown
     (View    : in out Desktop_Settings.State;
      Now_Ms  : Interfaces.Unsigned_64;
      Changed : out Boolean);

   function Has_Ready return Boolean;

   procedure Apply_Ready
     (View    : in out Desktop_Settings.State;
      Changed : out Boolean);

   procedure Stop;

end Desktop_Snapshots;
