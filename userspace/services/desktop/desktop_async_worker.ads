------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single unified asynchronous IPC worker thread for desktop.svc.
--  Serializes all blocking endpoint IPC (procmgr, observer, config,
--  secrets, snapshots, netmgr, wifi, power, hwkey) onto one managed
--  thread with a strict 3-lane priority dispatcher and a single Queue_Lock /
--  Work_Available pair.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Desktop_Async_Worker with SPARK_Mode => On is
   Worker_Wake_Badge : constant Unsigned_64 := 16#0100#;

   --  Ghost lock-protocol state for Queue_Lock (zero runtime cost in -gnatp):
   --  GNATprove verifies every SPARK caller obeys strict non-reentrant lock
   --  discipline: no recursive Lock (self-deadlock), no Unlock without Lock,
   --  no leaked Lock across early returns, no *_Locked call without holding
   --  Queue_Lock, and no blocking IPC while Queue_Lock is held.
   Lock_Held : Boolean := False with Ghost;

   type Priority_Lane is (Lane_Control, Lane_Interactive, Lane_Background);

   type Job_ID is
     (Job_Child_Ops,
      Job_Exit_Notice,
      Job_App_Describe,
      Job_Process_List,
      Job_Launch,
      Job_Net_Wifi_Cmd,
      Job_Net_Apply_Cmd,
      Job_Snapshots_Cmd,
      Job_Trust_Interactive,
      Job_Desktop_Icons_Cmd,
      Job_Startup_Assets,
      Job_Launch_Refresh,
      Job_Trust_Refresh,
      Job_Power_Refresh,
      Job_Network_Watch,
      Job_Config_Sync,
      Job_Desktop_Icons_Refresh);

   --  Executed on the unified worker thread with Queue_Lock UNLOCKED on
   --  entry and exit.
   --    More_Work   : True to re-arm this job for another incremental step.
   --    Notify_Main : True to wake Main_Waker (Worker_Wake_Badge).
   type Step_Procedure is access procedure
     (More_Work   : out Boolean;
      Notify_Main : out Boolean);

   procedure Start
   with Global => (Input => Lock_Held),
        Pre    => not Lock_Held,
        Post   => not Lock_Held,
        Always_Terminates;

   procedure Stop
   with Global => (Input => Lock_Held),
        Pre    => not Lock_Held,
        Post   => not Lock_Held,
        Always_Terminates;

   function Ready return Boolean
   with Global => (Input => Lock_Held),
        Pre    => not Lock_Held;

   procedure Register_Handler
     (Job  : Job_ID;
      Step : not null Step_Procedure)
   with Global => (Input => Lock_Held),
        Pre    => not Lock_Held,
        Post   => not Lock_Held,
        Always_Terminates;

   procedure Register_Handler_Locked
     (Job  : Job_ID;
      Step : not null Step_Procedure)
   with Global => (Input => Lock_Held),
        Pre    => Lock_Held,
        Post   => Lock_Held,
        Always_Terminates;

   procedure Lock
   with Global => (In_Out => Lock_Held),
        Pre    => not Lock_Held,
        Post   => Lock_Held,
        Always_Terminates;

   procedure Unlock
   with Global => (In_Out => Lock_Held),
        Pre    => Lock_Held,
        Post   => not Lock_Held,
        Always_Terminates;

   procedure Signal_Work
   with Global => null,
        Always_Terminates;

   procedure Set_Pending_Locked (Job : Job_ID; Pending : Boolean := True)
   with Global => (Input => Lock_Held),
        Pre    => Lock_Held,
        Post   => Lock_Held,
        Always_Terminates;

   procedure Set_Ready_Locked (Job : Job_ID; Is_Ready : Boolean)
   with Global => (Input => Lock_Held),
        Pre    => Lock_Held,
        Post   => Lock_Held,
        Always_Terminates;

   --  Non-blocking check under Queue_Lock of all pending completions across
   --  all subsystems.
   function Has_Ready return Boolean
   with Global => (Input => Lock_Held),
        Pre    => not Lock_Held;

   function Higher_Priority_Pending (Above_Lane : Priority_Lane) return Boolean
   with Global => (Input => Lock_Held),
        Pre    => not Lock_Held;

   procedure Wake_Main
   with Global => null,
        Always_Terminates;
end Desktop_Async_Worker;
