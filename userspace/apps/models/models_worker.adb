------------------------------------------------------------------------------
--  CuBit models.app — Ultra-Light Async IPC Worker Implementation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Async_Worker;
with Models_Client;

package body Models_Worker is
   procedure Execute_Job (Job : Job_Request; Result : out Job_Result) is
      Pre_Ok  : Boolean := False;
      Main_Ok : Boolean := False;
   begin
      Result := (Kind => Job.Kind, Ran_Pre => Job.Run_Pre, others => <>);
      if Job.Kind = Job_None then
         return;
      end if;
      Models_Client.Execute_Prepared_IPC
        (Control_EP => Job.Control_EP,
         Run_Pre    => Job.Run_Pre,
         Target     => Job.Target,
         Pre_Ok     => Pre_Ok,
         Main_Ok    => Main_Ok);
      Result.Pre_Ok  := Pre_Ok;
      Result.Main_Ok := Main_Ok;
   end Execute_Job;

   Empty_Job_Val    : constant Job_Request := (others => <>);
   Empty_Result_Val : constant Job_Result  := (others => <>);

   package Inner is new CuBit.UI.Async_Worker
     (Job_Type       => Job_Request,
      Result_Type    => Job_Result,
      Empty_Job      => Empty_Job_Val,
      Empty_Result   => Empty_Result_Val,
      Execute        => Execute_Job,
      Queue_Capacity => 4);

   procedure Start (Started : out Boolean) is
   begin
      Inner.Start (Started);
   end Start;

   procedure Stop is
   begin
      Inner.Stop;
   end Stop;

   procedure Submit (Job : Job_Request; Accepted : out Boolean) is
   begin
      Inner.Submit (Job, Accepted);
   end Submit;

   procedure Take_Result (Res : out Job_Result; Available : out Boolean) is
   begin
      Inner.Take_Result (Res, Available);
   end Take_Result;

   function Is_Busy return Boolean is (Inner.Is_Busy);
end Models_Worker;
