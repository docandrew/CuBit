------------------------------------------------------------------------------
--  CuBit models.app — Direct Typed CCL.Objects Async IPC Worker (UI-066.6/7)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Executes standard strongly-typed Models_Client IPC round-trips (including
--  CCL.Objects.Views.Capture decoding) directly on CuBit.UI.Async_Worker now
--  that UI-066.6 reduced Capture's stack frame to < 1 KB and enlarged worker
--  stacks to 512 KiB with a guard page. Zero split-phase workarounds needed.
------------------------------------------------------------------------------
pragma Ada_2022;
with Models.Policy;
with Models_Client;

package Models_Worker is
   package MC renames Models_Client;

   type Job_Kind is
     (Job_None,
      Job_Bind,
      Job_Load_GGUF,
      Job_Try_Legit,
      Job_Try_Phish,
      Job_Try_Urgency,
      Job_Try_Policy,
      Job_Try_Summarize,
      Job_Try_Generate,
      Job_Stream_Summarize,
      Job_Stream_Generate);

   type Job_Request is record
      Kind         : Job_Kind := Job_None;
      Client       : MC.Client_Access := null;
      Preload_GGUF : Boolean := False;
      Max_Tokens   : Positive := 96;
      Arg1         : MC.Bounded_Str;
      Arg2         : MC.Bounded_Str;
      Arg3         : MC.Bounded_Str;
      Body_Text    : MC.Bounded_Text;
      Locality     : Models.Policy.Locality := Models.Policy.Local_Standard;
   end record;

   type Job_Result is record
      Kind        : Job_Kind := Job_None;
      Bind_Res    : MC.Bind_Reply;
      Load_Res    : MC.Load_Reply;
      Spam_Res    : MC.Spam_Reply;
      Urgency_Res : MC.Urgency_Reply;
      Text_Res    : MC.Text_Reply;
      Stream_Res  : MC.Stream_Summary;
      Policy_Ok   : Boolean := False;
      Verdict     : Models.Policy.Admission_Verdict := Models.Policy.Deny_Inactive_Provider;
   end record;

   procedure Start (Started : out Boolean);
   procedure Stop;
   procedure Submit (Job : Job_Request; Accepted : out Boolean);
   procedure Take_Result (Res : out Job_Result; Available : out Boolean);
   function Is_Busy return Boolean;
end Models_Worker;
