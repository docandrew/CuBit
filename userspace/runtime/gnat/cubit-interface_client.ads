------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Userspace client/provider IPC helper for COMP-001 on-demand interface
--  activation (OP_INTERFACE_BIND, OP_INTERFACE_READY, OP_INTERFACE_DEMOTE_GUI)
--  and 0-parameter Read_Only_Feed forecast fetch.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;
with CuBit.Interface_Activation;

package CuBit.Interface_Client is
   package H  renames CuBit.Handles;
   package IA renames CuBit.Interface_Activation;

   --  Bind an interface contract in the caller's Trust Domain via procmgr.
   --  Triggers single-flight headless activation if dormant, or returns the
   --  already-warm provider mailbox endpoint.
   procedure Bind
     (Procmgr_EP   : H.Endpoint;
      Contract     : String;
      Timeout_Ms   : Unsigned_64 := 3_500;
      Provider_EP  : out H.Endpoint;
      Provider_PID : out Unsigned_64;
      Status       : out IA.Activation_Status);

   --  Signal procmgr that this on-demand provider's mailbox is ready to serve.
   procedure Notify_Ready
     (Procmgr_EP    : H.Endpoint;
      As_GUI        : Boolean := False;
      Strip_Network : out Boolean;
      OK            : out Boolean);

   --  Signal procmgr that this dual-mode provider closed its GUI window and
   --  dropped its desktop handle.
   procedure Notify_Demote_GUI
     (Procmgr_EP   : H.Endpoint;
      Should_Drain : out Boolean;
      Idle_Seconds : out Unsigned_64;
      OK           : out Boolean);

   --  Zero-parameter Read_Only_Feed weather forecast RPC over a bound provider
   --  endpoint (0 caller input bytes -> 0-bit covert exfiltration channel).
   procedure Fetch_Weather_Forecast
     (Weather_EP : H.Endpoint;
      Output     : out String;
      Length     : out Natural;
      Is_Live    : out Boolean;
      OK         : out Boolean;
      Timeout_Ms : Unsigned_64 := 1_500);

end CuBit.Interface_Client;
