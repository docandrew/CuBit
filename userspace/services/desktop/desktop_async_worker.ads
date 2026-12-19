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

package Desktop_Async_Worker is
   Worker_Wake_Badge : constant Unsigned_64 := 16#0100#;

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
      Job_Launch_Refresh,
      Job_Trust_Refresh,
      Job_Power_Refresh,
      Job_Network_Watch,
      Job_Config_Sync);

   --  Executed on the unified worker thread with Queue_Lock UNLOCKED on
   --  entry and exit.
   --    More_Work   : True to re-arm this job for another incremental step.
   --    Notify_Main : True to wake Main_Waker (Worker_Wake_Badge).
   type Step_Procedure is access procedure
     (More_Work   : out Boolean;
      Notify_Main : out Boolean);

   procedure Start;
   procedure Stop;
   function Ready return Boolean;

   procedure Register_Handler
     (Job  : Job_ID;
      Step : not null Step_Procedure);
   procedure Register_Handler_Locked
     (Job  : Job_ID;
      Step : not null Step_Procedure);

   procedure Lock;
   procedure Unlock;
   procedure Signal_Work;

   procedure Set_Pending_Locked (Job : Job_ID; Pending : Boolean := True);
   procedure Set_Ready_Locked (Job : Job_ID; Is_Ready : Boolean);

   --  Non-blocking check under Queue_Lock of all pending completions across
   --  all subsystems.
   function Has_Ready return Boolean;

   function Higher_Priority_Pending (Above_Lane : Priority_Lane) return Boolean;
   procedure Wake_Main;
end Desktop_Async_Worker;
