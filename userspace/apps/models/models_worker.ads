------------------------------------------------------------------------------
--  CuBit models.app — Ultra-Light Async IPC Worker (CuBit.UI.Async_Worker)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Runs only the blocking Call_Lending IPC round-trips on the background
--  worker thread (< 2 KB stack total), keeping CCL.Objects.Views decoding on
--  the UI thread's main stack so the worker never nears its 128 KB stack cap.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;

package Models_Worker is
   type Job_Kind is
     (Job_None,
      Job_Bind,
      Job_Load_GGUF,
      Job_Try_Legit,
      Job_Try_Phish,
      Job_Try_Urgency,
      Job_Try_Policy,
      Job_Try_Summarize,
      Job_Try_Generate);

   type Job_Request is record
      Kind       : Job_Kind := Job_None;
      Control_EP : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
      Run_Pre    : Boolean := False;
      Target     : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   end record;

   type Job_Result is record
      Kind    : Job_Kind := Job_None;
      Ran_Pre : Boolean := False;
      Pre_Ok  : Boolean := False;
      Main_Ok : Boolean := False;
   end record;

   procedure Start (Started : out Boolean);
   procedure Stop;
   procedure Submit (Job : Job_Request; Accepted : out Boolean);
   procedure Take_Result (Res : out Job_Result; Available : out Boolean);
   function Is_Busy return Boolean;
end Models_Worker;
