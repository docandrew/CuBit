------------------------------------------------------------------------------
--  CuBit models.app — Direct Typed CCL.Objects Async IPC Worker (UI-066.6/7)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Async_Worker;
with Models.Policy;

package body Models_Worker is
   use type MC.Client_Access;

   DEFAULT_GGUF : constant String := "smollm2-135m-q8_0.gguf";

   procedure Execute_Job (Job : Job_Request; Result : out Job_Result) is
      Pre_Res : MC.Load_Reply;
      pragma Unreferenced (Pre_Res);
   begin
      Result := (Kind => Job.Kind, others => <>);
      if Job.Kind = Job_None or else Job.Client = null or else not Job.Client.Ready then
         return;
      end if;

      if Job.Preload_GGUF then
         MC.Load_GGUF (Job.Client.all, DEFAULT_GGUF, Pre_Res);
      end if;

      case Job.Kind is
         when Job_None =>
            null;
         when Job_Bind =>
            MC.Bind_Slot
              (Job.Client.all, MC.Img (Job.Arg1), MC.Img (Job.Arg2), Result.Bind_Res);
         when Job_Load_GGUF =>
            MC.Load_GGUF (Job.Client.all, MC.Img (Job.Arg1), Result.Load_Res);
         when Job_Try_Legit | Job_Try_Phish =>
            MC.Classify_Email
              (Job.Client.all,
               Subject => MC.Img (Job.Arg1),
               Local   => MC.Img (Job.Arg2),
               Domain  => MC.Img (Job.Arg3),
               Body_S  => MC.Img (Job.Body_Text),
               Res     => Result.Spam_Res);
         when Job_Try_Urgency =>
            MC.Classify_Urgency
              (Job.Client.all,
               Subject => MC.Img (Job.Arg1),
               Local   => MC.Img (Job.Arg2),
               Domain  => MC.Img (Job.Arg3),
               Body_S  => MC.Img (Job.Body_Text),
               Res     => Result.Urgency_Res);
         when Job_Try_Policy =>
            MC.Probe_Policy
              (Job.Client.all,
               Shielded   => True,
               Net_Ok     => False,
               For_Tool   => False,
               Target_Loc => Models.Policy.Remote_Cloud,
               Open_Text  => False,
               Ok         => Result.Policy_Ok,
               Verdict    => Result.Verdict);
         when Job_Try_Summarize =>
            MC.Summarize_Text (Job.Client.all, MC.Img (Job.Body_Text), Result.Text_Res);
         when Job_Try_Generate =>
            MC.Generate_Text (Job.Client.all, Job.Locality, MC.Img (Job.Body_Text), Result.Text_Res);
         when Job_Stream_Summarize =>
            MC.Stream_Summarize
              (Job.Client.all, MC.Img (Job.Body_Text), Job.Max_Tokens, Result.Stream_Res);
         when Job_Stream_Generate =>
            MC.Stream_Generate
              (Job.Client.all, Job.Locality, MC.Img (Job.Body_Text), Job.Max_Tokens,
               Result.Stream_Res);
      end case;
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
