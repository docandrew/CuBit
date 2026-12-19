------------------------------------------------------------------------------
--  CuBit models.svc (Role 61, com.cubit.models)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Live CuBit typed model broker & pure-Ada inference service behind a
--  self-describing, Trust-Domain-gated CCL.IPC.Server endpoint.
--
--  @description
--  1. Builds & verifies built-in GGUF v3 weight blobs via FIPS 140-3 SHA-256
--     (SPARKTLSCrypto) + SPARK-proved Models.GGUF.Parse:
--       - ada.linear.spam-f32           (Local_Standard, Classical F32 GGUF)
--       - ada.transformer.spam-q8       (Local_Standard, 2L GQA Q8_0 GGUF)
--       - ada.transformer.spam-q4-shld  (Local_Shielded, 2L GQA Q4_0 GGUF)
--  2. Registers service role 61 ("models") with procmgr and exposes 5 typed
--     self-describing CCL.IPC operations automatically discovered by
--     ccl-console and CuBit apps:
--       1: status          ()                       -> Text
--       2: list            ()                       -> Text
--       3: bind            ("slot|provider")        -> Text
--       4: classify-email  ("subj|from@dom|body")   -> Text
--       5: policy-probe    ("profile|target")       -> Text
--  3. Uses kernel-delivered Msg.senderDomain (never caller-claimed!) to
--     enforce SPARK-proved Models.Policy locality & KV-cache domain isolation.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CCL.IPC;
with CCL.IPC.Models_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CuBit.Console_Route;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Llm_Protocol;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;
with CuBit.Waits;
with Cubit_MatVec_Pool;
with Domain_Identities;
with GGUF_Loader;
with Models;
with Models.Broker;
with Models.Builtin_Weights;
with Models.GGUF;
with Models.Policy;
with Models.Tokenizer;
with Models.Transformer_Core;
with Startup;

procedure Main is
   package B    renames Models.Broker;
   package G    renames Models.GGUF;
   package HIPC renames CuBit.Handles.IPC;
   package LP   renames CuBit.Llm_Protocol;
   package MC   renames CCL.IPC.Models_Contract;
   package MO   renames CuBit.Handles.Memory_Objects;
   package P    renames Models.Policy;
   package Prot renames CuBit.Protocols;
   package TC   renames Models.Transformer_Core;
   package Tok  renames Models.Tokenizer;

   use type B.Artifact_Status;
   use type GGUF_Loader.Load_Status;
   use type Models.Classification_Status;
   use type Models.Provider_Index;

   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   type Service_State is limited record
      Broker         : B.Broker_State;
      Prov_Lin_Std   : Models.Provider_Index := Models.No_Provider;
      Prov_TrQ8_Std  : Models.Provider_Index := Models.No_Provider;
      Prov_TrQ4_Shld : Models.Provider_Index := Models.No_Provider;
      Active_Spam    : Models.Provider_Index := Models.No_Provider;
      Artifacts_Ok   : Natural := 0;
      Caller_Domain  : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;
      --  External real GGUF LLM loaded from read-only @system/models/ into a
      --  hardware-sealed read-only CuBit Memory Object.
      Ext_Loaded     : Boolean := False;
      Ext_Name       : String (1 .. 64) := [others => ' '];
      Ext_Name_Len   : Natural := 0;
      Ext_GGUF       : GGUF_Loader.Loaded_GGUF;
      Ext_Model      : TC.Compiled_Model;
      Ext_Tok        : Tok.BPE_Tokenizer;
      Ext_Sess       : TC.Runtime_Session;
   end record;

   type Service_State_Access is access Service_State;
   type Server_Access is access CCL.IPC.Server.Instance;

   CCL_Srv  : Server_Access;
   Svc      : Service_State_Access;
   Ctrl_Req : CCL.IPC.Wire.Request_Envelope;
   Ctrl_Rep : CCL.IPC.Wire.Reply_Envelope;

   function Trim_Img (V : Natural) return String is
      S : constant String := Natural'Image (V);
   begin
      return (if S'Length > 0 and then S (S'First) = ' '
              then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   --  Build a Models.Policy.Caller_Envelope from the kernel-delivered Domain_Identity.
   function Envelope_For_Caller
     (Caller_Dom : Domain_Identities.Domain_Identity) return P.Caller_Envelope
   is
      Slot_Num : constant Unsigned_32 := Unsigned_32 (Domain_Identities.Slot_Of (Caller_Dom));
      Dom      : constant Models.Domain_Id :=
        (if Slot_Num = 0 then 1 else Models.Domain_Id (Slot_Num));
   begin
      return
        (Domain                   => Dom,
         Shielded                 => False,
         Network_Allowed          => False,
         LAN_Allowed              => False,
         Max_Locality             => P.Local_Standard,
         Cost_Ceiling             => 0,
         Ram_Ceiling_MiB          => 512,
         Allow_Open_Text_To_Agent => False);
   end Envelope_For_Caller;

   --  Split "subject|local@domain|body" into a validated Models.Email_Sample.
   procedure Parse_Email_Arg
     (Text   : String;
      Sample : out Models.Email_Sample;
      Valid  : out Boolean)
   is
      P1, P2, At_Pos : Natural := 0;
   begin
      Sample := (others => <>);
      Valid  := False;

      for I in Text'Range loop
         if Text (I) = '|' then
            if P1 = 0 then
               P1 := I;
            elsif P2 = 0 then
               P2 := I;
               exit;
            end if;
         end if;
      end loop;

      if P1 <= Text'First or else P2 <= P1 + 1 or else P2 >= Text'Last then
         return;
      end if;

      declare
         Subj : constant String := Text (Text'First .. P1 - 1);
         From : constant String := Text (P1 + 1 .. P2 - 1);
         Body_S : constant String := Text (P2 + 1 .. Text'Last);
         Subj_N : constant Natural := Natural'Min (Subj'Length, Models.Max_Subject_Len);
         Body_N : constant Natural := Natural'Min (Body_S'Length, Models.Max_Body_Len);
      begin
         for I in From'Range loop
            if From (I) = '@' then
               At_Pos := I;
               exit;
            end if;
         end loop;
         if At_Pos <= From'First or else At_Pos >= From'Last then
            return;
         end if;

         declare
            Loc   : constant String := From (From'First .. At_Pos - 1);
            Dom   : constant String := From (At_Pos + 1 .. From'Last);
            Loc_N : constant Natural := Natural'Min (Loc'Length, Models.Max_Local_Len);
            Dom_N : constant Natural := Natural'Min (Dom'Length, Models.Max_Domain_Len);
         begin
            Sample.Subject (1 .. Subj_N)       := Subj (Subj'First .. Subj'First + Subj_N - 1);
            Sample.Subject_Len                 := Subj_N;
            Sample.Sender.Local (1 .. Loc_N)   := Loc (Loc'First .. Loc'First + Loc_N - 1);
            Sample.Sender.Local_Len            := Loc_N;
            Sample.Sender.Domain (1 .. Dom_N)  := Dom (Dom'First .. Dom'First + Dom_N - 1);
            Sample.Sender.Domain_Len           := Dom_N;
            Sample.Body_Text (1 .. Body_N)     := Body_S (Body_S'First .. Body_S'First + Body_N - 1);
            Sample.Body_Len                    := Body_N;
            Valid := Models.Email_Valid (Sample.Sender);
         end;
      end;
   end Parse_Email_Arg;

   procedure Execute_Op
     (State   : in out Service_State_Access;
      Role    : CCL.IPC.Role_Index;
      Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      pragma Unreferenced (Role);
      Arg_Text : constant String :=
        (if Request.Text_Length > 0
         then Request.Text_Arg (1 .. Natural (Request.Text_Length))
         else "");
   begin
      case Ordinal is
         when 1 =>
            --  status () -> Text
            declare
               M : constant B.Broker_Metrics := B.Get_Metrics (State.Broker);
               Line : constant String :=
                 "models.svc ready | gguf_verified=" & Trim_Img (State.Artifacts_Ok) &
                 " | mail.spam_triage=" & B.Provider_Name (State.Broker, State.Active_Spam) &
                 " | pool(hits=" & Trim_Img (M.Pool_Hits) &
                 " misses=" & Trim_Img (M.Pool_Misses) &
                 ") zeroizes=" & Trim_Img (M.Zeroize_Count) &
                 " denials=" & Trim_Img (M.Policy_Denials);
            begin
               Reply := CCL.IPC.Wire.Ok_Text_Reply (Line);
            end;

         when 2 =>
            --  list () -> Text
            declare
               Line : constant String :=
                 "1) ada.linear.spam-f32 [Local_Standard, F32, 1MiB] " &
                 "2) ada.transformer.spam-q8 [Local_Standard, Q8_0 2L-GQA, 4MiB] " &
                 "3) ada.transformer.spam-q4-shld [Local_Shielded, Q4_0 2L-GQA, 2MiB] " &
                 "| bound(mail.spam_triage)=" & B.Provider_Name (State.Broker, State.Active_Spam);
            begin
               Reply := CCL.IPC.Wire.Ok_Text_Reply (Line);
            end;

         when 3 =>
            --  bind ("slot|provider") -> Text
            declare
               Sep     : Natural := 0;
               Target  : Models.Provider_Index := Models.No_Provider;
               Bind_Ok : Boolean := False;
            begin
               for I in Arg_Text'Range loop
                  if Arg_Text (I) = '|' then
                     Sep := I;
                     exit;
                  end if;
               end loop;
               if Sep <= Arg_Text'First or else Sep >= Arg_Text'Last then
                  Reply := CCL.IPC.Wire.Ok_Text_Reply ("err: expected 'slot|provider'");
                  return;
               end if;
               declare
                  Slot_S : constant String := Arg_Text (Arg_Text'First .. Sep - 1);
                  Prov_S : constant String := Arg_Text (Sep + 1 .. Arg_Text'Last);
               begin
                  if Prov_S = "ada.linear.spam-f32" then
                     Target := State.Prov_Lin_Std;
                  elsif Prov_S = "ada.transformer.spam-q8" then
                     Target := State.Prov_TrQ8_Std;
                  elsif Prov_S = "ada.transformer.spam-q4-shld" then
                     Target := State.Prov_TrQ4_Shld;
                  end if;

                  if Target = Models.No_Provider then
                     Reply := CCL.IPC.Wire.Ok_Text_Reply ("err: unknown provider '" & Prov_S & "'");
                  else
                     B.Bind_Slot (State.Broker, Slot_S, Target, Bind_Ok);
                     if Bind_Ok then
                        if Slot_S = "mail.spam_triage" then
                           State.Active_Spam := Target;
                        end if;
                        Reply := CCL.IPC.Wire.Ok_Text_Reply ("bound " & Slot_S & " -> " & Prov_S);
                     else
                        Reply := CCL.IPC.Wire.Ok_Text_Reply ("err: bind failed");
                     end if;
                  end if;
               end;
            end;

         when 4 =>
            --  classify-email ("subject|local@domain|body") -> Text
            declare
               Sample : Models.Email_Sample;
               Valid  : Boolean;
               Caller : constant P.Caller_Envelope := Envelope_For_Caller (State.Caller_Domain);
               Res    : Models.Spam_Result;
               Adm    : P.Admission_Verdict;
            begin
               Parse_Email_Arg (Arg_Text, Sample, Valid);
               if not Valid then
                  Reply := CCL.IPC.Wire.Ok_Text_Reply
                    ("err: expected 'subject|local@domain|body' with valid Email_Address");
                  return;
               end if;

               B.Classify_Email
                 (State          => State.Broker,
                  Caller         => Caller,
                  Slot_Name      => "mail.spam_triage",
                  Sample         => Sample,
                  For_Agent_Tool => False,
                  Result         => Res,
                  Admission      => Adm);

               if Res.Status = Models.Status_Ok then
                  Reply := CCL.IPC.Wire.Ok_Text_Reply
                    ("verdict=" & Models.Spam_Verdict'Image (Res.Verdict) &
                     " confidence=" & Trim_Img (Res.Confidence) & "%" &
                     " provider=" & B.Provider_Name (State.Broker, Res.Used_Provider) &
                     " domain_slot=" & Trim_Img (Natural (Caller.Domain)) &
                     " zeroized=" & (if Res.Worker_Zeroed then "true" else "false"));
               else
                  Reply := CCL.IPC.Wire.Ok_Text_Reply
                    ("denied status=" & Models.Classification_Status'Image (Res.Status) &
                     " reason=" & P.Admission_Verdict'Image (Adm));
               end if;
            end;

         when 5 =>
            --  policy-probe ("shielded|remote-cloud", "shielded|local-shielded", etc.) -> Text
            declare
               Caller : P.Caller_Envelope := Envelope_For_Caller (State.Caller_Domain);
               Prov   : P.Provider_Spec :=
                 (Active            => True,
                  Id                => 1,
                  Loc               => P.Local_Shielded,
                  Input_Key         => Models.Email_Sample_Key,
                  Output_Key        => Models.Spam_Verdict_Key,
                  Channel           => P.Closed_Narrow,
                  Ram_MiB           => 4,
                  Est_Cost_Nano_Usd => 0,
                  Artifact_Digest   => Models.Zero_Digest);
               For_Tool : Boolean := False;
               Verd     : P.Admission_Verdict;
            begin
               if Arg_Text = "shielded|remote-cloud" then
                  Caller.Shielded := True;
                  Caller.Max_Locality := P.Local_Shielded;
                  Prov.Loc := P.Remote_Cloud;
               elsif Arg_Text = "shielded|local-shielded" then
                  Caller.Shielded := True;
                  Caller.Max_Locality := P.Local_Shielded;
                  Prov.Loc := P.Local_Shielded;
               elsif Arg_Text = "no-net|remote-cloud" then
                  Caller.Network_Allowed := False;
                  Caller.Max_Locality := P.Remote_Cloud;
                  Prov.Loc := P.Remote_Cloud;
               elsif Arg_Text = "agent-tool|open-text" then
                  Caller.Allow_Open_Text_To_Agent := False;
                  Prov.Loc := P.Local_Standard;
                  Prov.Channel := P.Open_Text;
                  For_Tool := True;
               end if;

               Verd := P.Admit_Invocation
                 (Caller         => Caller,
                  Req_Input_Key  => Models.Email_Sample_Key,
                  Req_Output_Key => Models.Spam_Verdict_Key,
                  Provider       => Prov,
                  For_Agent_Tool => For_Tool);
               Reply := CCL.IPC.Wire.Ok_Text_Reply
                 ("probe=" & Arg_Text & " -> " & P.Admission_Verdict'Image (Verd));
            end;

         when 6 =>
            --  load-gguf ("smollm2-135m-q8_0.gguf" or "@system/models/...") -> Text
            declare
               St        : GGUF_Loader.Load_Status;
               Comp_Ok   : Boolean := False;
               Tok_Ok    : Boolean := False;
               Name_Copy : constant String := Arg_Text;
               Keep_N    : constant Natural := Natural'Min (Name_Copy'Length, State.Ext_Name'Length);
            begin
               if State.Ext_Loaded then
                  TC.Destroy_Session (State.Ext_Sess);
                  TC.Free_Model (State.Ext_Model);
                  Tok.Free (State.Ext_Tok);
                  GGUF_Loader.Release (State.Ext_GGUF);
                  State.Ext_Loaded := False;
               end if;

               CuBit.Log.Info ("models: loading external GGUF '" & Name_Copy & "'");
               GGUF_Loader.Load_From_FS (Name_Copy, 60_000, State.Ext_GGUF, St);
               if St /= GGUF_Loader.Load_Ok then
                  Reply := CCL.IPC.Wire.Ok_Text_Reply
                    ("err: load-gguf failed status=" & GGUF_Loader.Load_Status'Image (St));
                  return;
               end if;

               TC.Compile
                 (Weights_Addr => State.Ext_GGUF.RO_Address,
                  Weights_Len  => State.Ext_GGUF.Byte_Len,
                  Parsed       => State.Ext_GGUF.Parsed.all,
                  Max_Ctx      => 256,
                  Model        => State.Ext_Model,
                  Ok           => Comp_Ok);
               if not Comp_Ok then
                  GGUF_Loader.Release (State.Ext_GGUF);
                  Reply := CCL.IPC.Wire.Ok_Text_Reply ("err: transformer compile failed");
                  return;
               end if;

               declare
                  RO_Data : Models.Byte_Array (0 .. State.Ext_GGUF.Byte_Len - 1)
                    with Import, Address => State.Ext_GGUF.RO_Address;
               begin
                  Tok.Load (State.Ext_Tok, RO_Data, State.Ext_GGUF.Parsed.all, Tok_Ok);
               end;
               if not Tok_Ok then
                  TC.Free_Model (State.Ext_Model);
                  GGUF_Loader.Release (State.Ext_GGUF);
                  Reply := CCL.IPC.Wire.Ok_Text_Reply ("err: BPE tokenizer load failed");
                  return;
               end if;

               TC.Create_Session (State.Ext_Model, State.Ext_Sess, Cubit_MatVec_Pool.Dispatch'Access);
               State.Ext_Name := [others => ' '];
               if Keep_N > 0 then
                  State.Ext_Name (1 .. Keep_N) :=
                    Name_Copy (Name_Copy'First .. Name_Copy'First + Keep_N - 1);
               end if;
               State.Ext_Name_Len := Keep_N;
               State.Ext_Loaded   := True;
               State.Artifacts_Ok := State.Artifacts_Ok + 1;

               declare
                  Arch : constant String :=
                    State.Ext_GGUF.Parsed.Meta.Arch
                      (1 .. State.Ext_GGUF.Parsed.Meta.Arch_Len);
                  Msg_Line : constant String :=
                    "loaded " & State.Ext_Name (1 .. State.Ext_Name_Len) &
                    " bytes=" & Trim_Img (State.Ext_GGUF.Byte_Len) &
                    " arch=" & Arch &
                    " layers=" & Trim_Img (State.Ext_Model.N_Layers) &
                    " dim=" & Trim_Img (State.Ext_Model.Dim) &
                    " vocab=" & Trim_Img (State.Ext_Model.Vocab_Size) &
                    " sha256=" & GGUF_Loader.Digest_Prefix_Hex (State.Ext_GGUF.Digest) &
                    " ro=true threads=" & Trim_Img (Cubit_MatVec_Pool.Thread_Count) &
                    " ms=" & Trim_Img (Natural (State.Ext_GGUF.Elapsed_Ms));
               begin
                  CuBit.Log.Info ("models: " & Msg_Line);
                  Reply := CCL.IPC.Wire.Ok_Text_Reply (Msg_Line);
               end;
            end;

         when 7 =>
            --  generate ("prompt" | "local|prompt" | "shielded|prompt" | "cloud|prompt") -> Text
            declare
               Mode_Shielded : Boolean := False;
               Mode_Cloud    : Boolean := False;
               Prompt_Start  : Positive := Arg_Text'First;
            begin
               if Arg_Text'Length >= 9
                 and then Arg_Text (Arg_Text'First .. Arg_Text'First + 8) = "shielded|"
               then
                  Mode_Shielded := True;
                  Prompt_Start  := Arg_Text'First + 9;
               elsif Arg_Text'Length >= 6
                 and then Arg_Text (Arg_Text'First .. Arg_Text'First + 5) = "cloud|"
               then
                  Mode_Cloud   := True;
                  Prompt_Start := Arg_Text'First + 6;
               elsif Arg_Text'Length >= 6
                 and then Arg_Text (Arg_Text'First .. Arg_Text'First + 5) = "local|"
               then
                  Prompt_Start := Arg_Text'First + 6;
               end if;

               if Mode_Cloud then
                  --  Cloud Flagship seam: gated by SPARK-proved Models.Policy
                  --  and routed through optional llm.svc (Role 37) when present.
                  declare
                     Caller : constant P.Caller_Envelope :=
                       Envelope_For_Caller (State.Caller_Domain);
                     Cloud_Prov : constant P.Provider_Spec :=
                       (Active            => True,
                        Id                => 9,
                        Loc               => P.Remote_Cloud,
                        Input_Key         => Models.Agent_Prompt_Key,
                        Output_Key        => Models.Agent_Stream_Key,
                        Channel           => P.Open_Text,
                        Ram_MiB           => 0,
                        Est_Cost_Nano_Usd => 10_000,
                        Artifact_Digest   => Models.Zero_Digest);
                     Verd : constant P.Admission_Verdict :=
                       P.Admit_Invocation
                         (Caller         => Caller,
                          Req_Input_Key  => Models.Agent_Prompt_Key,
                          Req_Output_Key => Models.Agent_Stream_Key,
                          Provider       => Cloud_Prov,
                          For_Agent_Tool => False);
                     use type P.Admission_Verdict;
                  begin
                     if Verd /= P.Admitted then
                        Reply := CCL.IPC.Wire.Ok_Text_Reply
                          ("denied cloud provider reason=" & P.Admission_Verdict'Image (Verd));
                        return;
                     end if;

                     if not Startup.Llm.Present then
                        Reply := CCL.IPC.Wire.Ok_Text_Reply
                          ("cloud_admitted llm_svc=not_running");
                        return;
                     end if;

                     declare
                        M_IO : Message :=
                          (tag          => (label => LP.Status_Operation, length => 0,
                                            protocol => 0, ipc => <>, reserved => 0),
                           authorityTag => 0,
                           words        => [others => 0],
                           senderDomain => <>);
                        Rep_Tag : MessageTag;
                     begin
                        Rep_Tag := HIPC.Call
                          (Startup.Llm.Value, M_IO, CuBit.Messages.Deadline_After (3_000));
                        if Rep_Tag.label = LP.Reply_OK then
                           Reply := CCL.IPC.Wire.Ok_Text_Reply
                             ("cloud_llm_ready inflight=" & Trim_Img (Natural (M_IO.words (0))));
                        else
                           Reply := CCL.IPC.Wire.Ok_Text_Reply ("cloud_llm_unavailable");
                        end if;
                     end;
                     return;
                  end;
               end if;

               if not State.Ext_Loaded then
                  Reply := CCL.IPC.Wire.Ok_Text_Reply
                    ("err: no external GGUF loaded (call models.load-gguf first)");
                  return;
               end if;

               declare
                  Raw_Prompt : constant String :=
                    (if Prompt_Start <= Arg_Text'Last
                     then Arg_Text (Prompt_Start .. Arg_Text'Last)
                     else "Hello");
                  Im_Start : constant Natural := Tok.Find_Exact (State.Ext_Tok, "<|im_start|>");
                  Im_End   : constant Natural := Tok.Find_Exact (State.Ext_Tok, "<|im_end|>");
                  Prompt_S : constant String :=
                    (if Im_Start /= Natural'Last and then Im_End /= Natural'Last then
                        "<|im_start|>system" & ASCII.LF &
                        "Answer concisely in one sentence.<|im_end|>" & ASCII.LF &
                        "<|im_start|>user" & ASCII.LF & Raw_Prompt & "<|im_end|>" & ASCII.LF &
                        "<|im_start|>assistant" & ASCII.LF
                     else Raw_Prompt);
                  Prompt_Ids : Tok.Int_Array (0 .. 191);
                  P_Count    : Natural := 0;
                  Out_Buf    : String (1 .. 360) := [others => ' '];
                  Out_Len    : Natural := 0;
                  Max_New    : constant Natural := 24;
                  Next_Tok   : Natural := 0;
                  Pos        : Natural := 0;
                  Gen_Count  : Natural := 0;
                  T0, T1     : Unsigned_64;
               begin
                  Tok.Encode (State.Ext_Tok, Prompt_S, Prompt_Ids, P_Count);
                  if P_Count = 0 then
                     Prompt_Ids (0) := State.Ext_Model.BOS_Id;
                     P_Count := 1;
                  end if;
                  if P_Count + Max_New >= State.Ext_Model.Max_Ctx then
                     P_Count := State.Ext_Model.Max_Ctx - Max_New - 1;
                  end if;

                  T0 := CuBit.Monotonic.Milliseconds;
                  Cubit_MatVec_Pool.Begin_Burst;

                  --  Prefill prompt tokens (skip LM head until last prompt token).
                  for I in 0 .. P_Count - 1 loop
                     TC.Forward_Token
                       (Model          => State.Ext_Model,
                        Sess           => State.Ext_Sess,
                        Token          => Prompt_Ids (I),
                        Pos            => I,
                        Compute_Logits => (I = P_Count - 1));
                  end loop;
                  Next_Tok := TC.Argmax_Logit (State.Ext_Model, State.Ext_Sess);
                  Pos      := P_Count;

                  --  Greedy decode up to Max_New tokens natively on CuBit!
                  for Step in 1 .. Max_New loop
                     exit when Next_Tok = State.Ext_Model.EOS_Id
                       or else (Im_End /= Natural'Last and then Next_Tok = Im_End);
                     Gen_Count := Gen_Count + 1;
                     declare
                        Piece : constant String := Tok.Decode_Token (State.Ext_Tok, Next_Tok);
                     begin
                        for C of Piece loop
                           exit when Out_Len >= Out_Buf'Last;
                           Out_Len := Out_Len + 1;
                           if C in ' ' .. '~' then
                              Out_Buf (Out_Len) := C;
                           else
                              Out_Buf (Out_Len) := ' ';
                           end if;
                        end loop;
                     end;
                     exit when Step = Max_New or else Pos >= State.Ext_Model.Max_Ctx - 1;
                     TC.Forward_Token (State.Ext_Model, State.Ext_Sess, Next_Tok, Pos, True);
                     Next_Tok := TC.Argmax_Logit (State.Ext_Model, State.Ext_Sess);
                     Pos      := Pos + 1;
                  end loop;

                  Cubit_MatVec_Pool.End_Burst;
                  T1 := CuBit.Monotonic.Milliseconds;

                  if Mode_Shielded then
                     TC.Zeroize_Session (State.Ext_Sess);
                  end if;

                  declare
                     Elapsed : constant Natural :=
                       Natural (Unsigned_64'Max (1, T1 - T0));
                     Text_Out : constant String :=
                       Out_Buf (1 .. Out_Len);
                     Line : constant String :=
                       "gen[" & Trim_Img (Gen_Count) & "tok/" & Trim_Img (Elapsed) & "ms" &
                       (if Mode_Shielded then "/zeroized=true" else "") &
                       "]: " & Text_Out;
                  begin
                     CuBit.Log.Info ("models: " & Line);
                     Reply := CCL.IPC.Wire.Ok_Text_Reply (Line);
                  end;
               end;
            end;

         when others =>
            Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end case;
   end Execute_Op;

   procedure Handle_CCL_IPC is new CCL.IPC.Server.Handle_Request
     (Service_State => Service_State_Access,
      Execute_Op    => Execute_Op);

   procedure Answer_Simple (From : Process_ID; Label : Unsigned_32) is
      Msg : constant Message :=
        (tag          => (label => Label, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [others => 0],
         senderDomain => <>);
      Ignore : Boolean;
   begin
      Ignore := HIPC.Answer_Current (From, Msg);
      pragma Unreferenced (Ignore);
   end Answer_Simple;

   procedure Handle_Message (From : Process_ID; Msg : Message) is
   begin
      if Msg.tag.label = Prot.CCL_IPC_LABEL then
         declare
            Loan_Mem  : MO.Memory := MO.No_Memory;
            Loan_Base : System.Address := System.Null_Address;
            Mapped    : Unsigned_64 := 0;
            Loan_Ok   : Boolean := False;
         begin
            if Msg.words (0) = Prot.CCL_IPC_VERSION then
               CuBit.Memory_Loans.Map_Offered
                 (From         => From,
                  Min_Bytes    => CCL.IPC.Wire.Loan_Bytes,
                  Writable     => True,
                  Mem          => Loan_Mem,
                  Base         => Loan_Base,
                  Mapped_Bytes => Mapped,
                  OK           => Loan_Ok);
               pragma Unreferenced (Mapped);
            end if;
            if Loan_Ok then
               declare
                  Req_View : CCL.IPC.Wire.Request_Envelope
                    with Import, Address => Loan_Base;
               begin
                  Ctrl_Req := Req_View;
               end;
               Svc.Caller_Domain := Msg.senderDomain;
               Handle_CCL_IPC
                 (S             => CCL_Srv.all,
                  State         => Svc,
                  Caller_Domain => Msg.senderDomain,
                  Caller_Badge  => Msg.authorityTag,
                  Request       => Ctrl_Req,
                  Reply         => Ctrl_Rep);
               declare
                  Rep_View : CCL.IPC.Wire.Reply_Envelope
                    with Import, Address => Loan_Base;
               begin
                  Rep_View := Ctrl_Rep;
               end;
               CuBit.Memory_Loans.Close_Mapped (Loan_Mem);
               Answer_Simple (From, REPLY_OK);
            else
               Answer_Simple (From, REPLY_ERR);
            end if;
         end;
      else
         Answer_Simple (From, REPLY_ERR);
      end if;
   end Handle_Message;

   Role_Id   : CCL.IPC.Role_Index;
   Op_Ord    : CCL.IPC.Op_Ordinal;
   Added     : Boolean;
   Reg_Res   : Unsigned_64;
   From      : Process_ID;
   Request   : Message;
   Found     : Boolean;
   Ignore_W  : Unsigned_64;
   pragma Unreferenced (Ignore_W);

   procedure Init_Builtin_Models is
      Lin_Blob  : constant B.Byte_Array_Const_Access :=
        Models.Builtin_Weights.Build_Linear_Spam_GGUF (G.Quant_F32);
      TrQ8_Blob : constant B.Byte_Array_Const_Access :=
        Models.Builtin_Weights.Build_Transformer_Spam_GGUF (G.Quant_Q8_0);
      TrQ4_Blob : constant B.Byte_Array_Const_Access :=
        Models.Builtin_Weights.Build_Transformer_Spam_GGUF (G.Quant_Q4_0);
      Art_Lin, Art_TrQ8, Art_TrQ4 : B.Artifact_Index := B.No_Artifact;
      St        : B.Artifact_Status;
      Bind_Ok   : Boolean;
   begin
      B.Register_Artifact (Svc.Broker, Lin_Blob, B.Compute_SHA256 (Lin_Blob.all), Art_Lin, St);
      if St = B.Artifact_Ok then
         Svc.Artifacts_Ok := Svc.Artifacts_Ok + 1;
         B.Register_Local_Provider
           (Svc.Broker, "ada.linear.spam-f32", B.Backend_Ada_Linear, P.Local_Standard,
            Art_Lin, Models.Email_Sample_Key, Models.Spam_Verdict_Key, P.Closed_Narrow,
            1, Svc.Prov_Lin_Std);
      end if;

      B.Register_Artifact (Svc.Broker, TrQ8_Blob, B.Compute_SHA256 (TrQ8_Blob.all), Art_TrQ8, St);
      if St = B.Artifact_Ok then
         Svc.Artifacts_Ok := Svc.Artifacts_Ok + 1;
         B.Register_Local_Provider
           (Svc.Broker, "ada.transformer.spam-q8", B.Backend_Ada_Transformer, P.Local_Standard,
            Art_TrQ8, Models.Email_Sample_Key, Models.Spam_Verdict_Key, P.Closed_Narrow,
            4, Svc.Prov_TrQ8_Std);
      end if;

      B.Register_Artifact (Svc.Broker, TrQ4_Blob, B.Compute_SHA256 (TrQ4_Blob.all), Art_TrQ4, St);
      if St = B.Artifact_Ok then
         Svc.Artifacts_Ok := Svc.Artifacts_Ok + 1;
         B.Register_Local_Provider
           (Svc.Broker, "ada.transformer.spam-q4-shld", B.Backend_Ada_Transformer, P.Local_Shielded,
            Art_TrQ4, Models.Email_Sample_Key, Models.Spam_Verdict_Key, P.Closed_Narrow,
            2, Svc.Prov_TrQ4_Shld);
      end if;

      if Svc.Prov_TrQ8_Std /= Models.No_Provider then
         B.Bind_Slot (Svc.Broker, "mail.spam_triage", Svc.Prov_TrQ8_Std, Bind_Ok);
         if Bind_Ok then
            Svc.Active_Spam := Svc.Prov_TrQ8_Std;
         end if;
      end if;
   end Init_Builtin_Models;

begin
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.Exit_On_Stop;
   CuBit.Log.Info ("models: starting (SPARK-proved policy + GGUF + pure-Ada engine)");

   Svc := new Service_State;
   Cubit_MatVec_Pool.Init (4);
   Init_Builtin_Models;

   --  1. Initialize self-describing CCL.IPC.Server endpoint (Role 61).
   CCL_Srv := new CCL.IPC.Server.Instance;
   CCL.IPC.Server.Initialize (CCL_Srv.all);
   CCL.IPC.Server.Add_Role
     (CCL_Srv.all, MC.MODELS_ROLE_BADGE, CCL.IPC.Standard,
      MC.MODELS_DESCRIPTOR, Role_Id, Added);
   if Added then
      --  1: status () -> Text(256)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Role_Id,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 256,
          Result_Binding => <>), Op_Ord, Added);
      --  2: list () -> Text(512)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Role_Id,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 512,
          Result_Binding => <>), Op_Ord, Added);
      --  3: bind (Text 96) -> Text(160)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 96, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 160,
          Result_Binding => <>), Op_Ord, Added);
      --  4: classify-email (Text 512) -> Text(256)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 512, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 256,
          Result_Binding => <>), Op_Ord, Added);
      --  5: policy-probe (Text 64) -> Text(192)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 64, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 192,
          Result_Binding => <>), Op_Ord, Added);
      --  6: load-gguf (Text 128) -> Text(256)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 128, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 256,
          Result_Binding => <>), Op_Ord, Added);
      --  7: generate (Text 256) -> Text(512)
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Role_Id,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 256, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Text_Payload, Result_Text_Limit => 512,
          Result_Binding => <>), Op_Ord, Added);
      pragma Unreferenced (Op_Ord);
   end if;

   --  2. Register service role 61 ("models") with procmgr.
   Reg_Res := registerDriver (MC.MODELS_SERVICE_ROLE, Startup.Registration);
   if Reg_Res = Unsigned_64'Last then
      CuBit.Log.Warning ("models: service role 61 registration failed");
      return;
   end if;
   HIPC.Accept_Handles (4);
   CuBit.Log.Info ("models: ready (role 61, verified GGUFs=" & Trim_Img (Svc.Artifacts_Ok) & ")");

   --  3. Main IPC service loop.
   loop
      Poll_Service_Request (From, Request, Found);
      if Found then
         Handle_Message (From, Request);
      else
         Ignore_W := CuBit.Waits.Sleep_For (5);
      end if;
   end loop;
end Main;
