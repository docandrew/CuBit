------------------------------------------------------------------------------
--  CuBit models.svc (Role 62, com.cubit.models)
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Live CuBit typed model broker & pure-Ada inference service behind a
--  multi-role, least-privilege, strongly-typed CCL.IPC.Server endpoint:
--    - Role 0 (MODELS_ROLE_BADGE):    com.cubit-os.models (Control Plane ONLY)
--    - Role 1 (SPAM_ROLE_BADGE):      com.cubit-os.model.email-spam-classifier
--    - Role 2 (URGENCY_ROLE_BADGE):   com.cubit-os.model.email-urgency
--    - Role 3 (SUMMARIZE_ROLE_BADGE): com.cubit-os.model.text-summarizer
--    - Role 4 (GENERATE_ROLE_BADGE):  com.cubit-os.model.generate
--
--  Control-plane holders mint kernel-badged send capabilities for Roles 1..4
--  via MODELS_OPEN_INTERFACE_LABEL (`models.open "<interface>"`), so consumers
--  like mail.app receive ONLY their scoped model interface capability.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CCL.IPC;
with CCL.IPC.Models_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CCL.Objects;
with CCL.Objects.Views;
with CuBit.Broker_Domains;
with CuBit.Domain_Control_IPC;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Handles;
with CuBit.Handles.Endpoint_Objects;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Protocols;
with CuBit.Settings;
with CuBit.Waits;
with Cubit_MatVec_Pool;
with Domain_Control_ABI;
with Domain_Identities;
with Endpoint_ABI;
with GGUF_Loader;
with Llm_Client;
with Models;
with Models.Adapter;
with Models.Broker;
with Models.Builtin_Weights;
with Models.Catalog;
with Models.GGUF;
with Models.GPU_Shield;
with Models.Inkling2_Core;
with Models.Math;
with Models.Policy;
with Models.Tokenizer;
with Models.Transformer_Core;
with Models_Async_Worker;
with Models_GPU_Backend;
with Models_IPC_Codec;
with Startup;

procedure Main is
   package Ad    renames Models.Adapter;
   package AW    renames Models_Async_Worker;
   package B     renames Models.Broker;
   package Cat   renames Models.Catalog;
   package Codec renames Models_IPC_Codec;
   package DCA   renames Domain_Control_ABI;
   package DCI   renames CuBit.Domain_Control_IPC;
   package DI    renames Domain_Identities;
   package EO    renames CuBit.Handles.Endpoint_Objects;
   package G     renames Models.GGUF;
   package GS    renames Models.GPU_Shield;
   package H     renames CuBit.Handles;
   package HIPC  renames CuBit.Handles.IPC;
   package I2    renames Models.Inkling2_Core;
   package MC    renames CCL.IPC.Models_Contract;
   package MO    renames CuBit.Handles.Memory_Objects;
   package P     renames Models.Policy;
   package Prot  renames CuBit.Protocols;
   package TC    renames Models.Transformer_Core;
   package Tok   renames Models.Tokenizer;

   use type AW.Job_Kind;
   use type B.Artifact_Status;
   use type Cat.Pin_Check_Result;
   use type CuBit.Settings.Change_Outcome;
   use type CuBit.Settings.Outcome;
   use type Endpoint_ABI.Outcome;
   use type GGUF_Loader.Load_Status;
   use type HIPC.Reply_Outcome;
   use type Llm_Client.Exchange_Status;
   use type MC.Stream_Stop_Reason;
   use type Models.Byte_Offset;
   use type Models.Classification_Status;
   use type Models.Provider_Index;
   use type P.Admission_Verdict;
   use type P.Locality;

   REPLY_OK  : constant Unsigned_32 := 16#F000#;
   REPLY_ERR : constant Unsigned_32 := 16#F001#;

   --  Fail-closed default ceiling for unknown/unconfigured non-System domains.
   Restrictive_Default_Envelope : constant P.Caller_Envelope :=
     (Domain                   => Models.No_Domain,
      Shielded                 => True,
      Network_Allowed          => False,
      LAN_Allowed              => False,
      Max_Locality             => P.Local_Shielded,
      Cost_Ceiling             => 0,
      Ram_Ceiling_MiB          => 0,
      Allow_Open_Text_To_Agent => False);

   package Domain_Policies is new CuBit.Broker_Domains
     (Ceiling        => P.Caller_Envelope,
      Empty_Ceiling  => Restrictive_Default_Envelope,
      Max_Partitions => 32);

   type Spam_Backend_Kind is
     (Spam_Builtin, Spam_Ext_GGUF, Spam_Ext_GGUF_Shielded, Spam_Cloud_Llm);

   type Text_Backend_Kind is
     (Text_Ext_GGUF, Text_Ext_GGUF_Shielded, Text_Cloud_Llm);

   type Service_State is limited record
      Broker         : B.Broker_State;
      Policies       : Domain_Policies.Table;
      Adapters       : Ad.Adapter_Registry;
      IPC_Bindings   : Codec.Type_Bindings;
      View_Snap      : CCL.Objects.Views.Snapshot;
      Reply_Img      : CCL.Objects.Image;
      Role_Control   : CCL.IPC.Role_Index := 0;
      Role_Spam      : CCL.IPC.Role_Index := 1;
      Role_Urgency   : CCL.IPC.Role_Index := 2;
      Role_Summarize : CCL.IPC.Role_Index := 3;
      Role_Generate  : CCL.IPC.Role_Index := 4;
      Prov_Lin_Std   : Models.Provider_Index := Models.No_Provider;
      Prov_TrQ8_Std  : Models.Provider_Index := Models.No_Provider;
      Prov_TrQ4_Shld : Models.Provider_Index := Models.No_Provider;
      Active_Spam    : Models.Provider_Index := Models.No_Provider;
      Spam_Backend   : Spam_Backend_Kind := Spam_Builtin;
      Spam_Persisted : Boolean := False;
      Summ_Backend   : Text_Backend_Kind := Text_Ext_GGUF;
      Summ_Persisted : Boolean := False;
      Artifacts_Ok   : Natural := 0;
      Caller_Domain  : DI.Domain_Identity := DI.No_Domain;
      Next_Stream_Id : Unsigned_64 := 1;
      Job            : AW.Job_State_Access := null;
      --  External real GGUF LLM loaded from read-only @system/models/ into a
      --  hardware-sealed read-only CuBit Memory Object.
      Ext_Loaded     : Boolean := False;
      Ext_Is_Inkling2 : Boolean := False;
      Ext_Name       : String (1 .. 64) := [others => ' '];
      Ext_Name_Len   : Natural := 0;
      Ext_GGUF       : GGUF_Loader.Loaded_GGUF;
      Ext_Model      : AW.Compiled_Model_Access := null;
      Ext_Ink_Model  : AW.Inkling2_Model_Access := null;
      Ext_Tok        : AW.Tokenizer_Access := null;
      Ext_Sess       : AW.Session_Access := null;
      Ext_Ink_Sess   : AW.Inkling2_Session_Access := null;
      Ext_Sess_Owner : DI.Domain_Identity := DI.No_Domain;
      Ext_Prompt_Ids : Tok.Int_Array (0 .. 2047) := [others => 0];
      Ext_Token_Ids  : TC.Token_Id_Array (0 .. 2047) := [others => 0];
      Load_Req_Name  : String (1 .. 128) := [others => ' '];
      Load_Req_Len   : Natural := 0;
      Load_Succeeded : Boolean := False;
      Load_Rep_Img   : CCL.Objects.Image;
      Load_Raw_Reply : CCL.IPC.Wire.Reply_Envelope;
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

   function Domain_Id_Of (Dom : DI.Domain_Identity) return Models.Domain_Id is
      Slot_Num : constant Unsigned_32 := Unsigned_32 (DI.Slot_Of (Dom));
   begin
      return Models.Domain_Id (Slot_Num);
   end Domain_Id_Of;

   function To_Policy_Locality (L : DCA.Wire_Model_Locality) return P.Locality is
     (case L is
         when DCA.Locality_Local_Shielded => P.Local_Shielded,
         when DCA.Locality_Local_Standard => P.Local_Standard,
         when DCA.Locality_Remote_LAN     => P.Remote_LAN,
         when DCA.Locality_Remote_Cloud   => P.Remote_Cloud);

   function Envelope_From_Spec (Spec : DCA.Models_Ceiling_Spec) return P.Caller_Envelope is
   begin
      return
        (Domain                   => Domain_Id_Of (Spec.Domain),
         Shielded                 => Spec.Shielded,
         Network_Allowed          => Spec.Network_Allowed,
         LAN_Allowed              => Spec.LAN_Allowed,
         Max_Locality             => To_Policy_Locality (Spec.Max_Locality),
         Cost_Ceiling             => (if Spec.Network_Allowed then Models.Unlimited_Cost else 0),
         Ram_Ceiling_MiB          => Models.MiB_Count (Spec.Ram_Ceiling_MiB),
         Allow_Open_Text_To_Agent => Spec.Allow_Open_Text_To_Agent);
   end Envelope_From_Spec;

   --  Authoritative Trust Domain admission via SPARK-proved CuBit.Broker_Domains.
   --  System_Domain gets the root local/cloud envelope (bounded by Startup.Llm);
   --  non-System domains get the exact ceiling pushed by procmgr; unknown,
   --  No_Domain, or Frozen domains FAIL CLOSED (Admitted = False).
   procedure Admit_Caller_Envelope
     (State      : Service_State;
      Caller_Dom : DI.Domain_Identity;
      Admitted   : out Boolean;
      Env        : out P.Caller_Envelope)
   is
      Vetted : Domain_Policies.Vetted_Caller;
   begin
      Domain_Policies.Admit (State.Policies, Caller_Dom, Vetted);
      if not Domain_Policies.Is_Admitted (Vetted) then
         Admitted := False;
         Env      := Restrictive_Default_Envelope;
         return;
      end if;
      Admitted := True;
      if Domain_Policies.Is_System (Vetted) then
         Env :=
           (Domain                   => Domain_Id_Of (DI.System_Domain),
            Shielded                 => False,
            Network_Allowed          => Startup.Llm.Present,
            LAN_Allowed              => Startup.Llm.Present,
            Max_Locality             =>
              (if Startup.Llm.Present then P.Remote_Cloud else P.Local_Standard),
            Cost_Ceiling             =>
              (if Startup.Llm.Present then Models.Unlimited_Cost else 0),
            Ram_Ceiling_MiB          => 16_384,
            Allow_Open_Text_To_Agent => True);
      else
         Env := Domain_Policies.Ceiling_Of (Vetted);
      end if;
   end Admit_Caller_Envelope;

   function Is_Domain_Admin (From : Process_ID; Sender_Dom : DI.Domain_Identity) return Boolean is
      Devmgr_Admin  : constant Process_ID := Registered_Driver (DRIVER_DEVMGR);
      Procmgr_Admin : constant Process_ID := Registered_Driver (DRIVER_PROCMGR);
   begin
      return Sender_Dom = DI.System_Domain and then
        ((Devmgr_Admin /= No_Process and then From = Devmgr_Admin) or else
         (Procmgr_Admin /= No_Process and then From = Procmgr_Admin));
   end Is_Domain_Admin;

   function Ext_GGUF_Ram_MiB (State : Service_State) return Models.MiB_Count is
     (if State.Ext_Loaded
      then Models.MiB_Count
        (Natural'Max (1, Natural (State.Ext_GGUF.Byte_Len / (1024 * 1024)))
         + Natural (if State.Ext_Is_Inkling2
                    then I2.Session_Ram_MiB (State.Ext_Ink_Model.all)
                    else TC.Session_Ram_MiB (State.Ext_Model.all)))
      else 1);

   function Active_Spam_Label (State : Service_State) return String is
   begin
      case State.Spam_Backend is
         when Spam_Builtin           => return B.Provider_Name (State.Broker, State.Active_Spam);
         when Spam_Ext_GGUF          =>
            return (if State.Ext_Name_Len > 0
                    then State.Ext_Name (1 .. State.Ext_Name_Len)
                    else "gguf.local");
         when Spam_Ext_GGUF_Shielded => return "gguf.local-shielded";
         when Spam_Cloud_Llm         => return "cloud.llm-flagship";
      end case;
   end Active_Spam_Label;

   function Active_Spam_Locality (State : Service_State) return P.Locality is
   begin
      case State.Spam_Backend is
         when Spam_Builtin =>
            return (if State.Active_Spam = State.Prov_TrQ4_Shld
                    then P.Local_Shielded else P.Local_Standard);
         when Spam_Ext_GGUF          => return P.Local_Standard;
         when Spam_Ext_GGUF_Shielded => return P.Local_Shielded;
         when Spam_Cloud_Llm         => return P.Remote_Cloud;
      end case;
   end Active_Spam_Locality;

   function Active_Summ_Label (State : Service_State) return String is
   begin
      case State.Summ_Backend is
         when Text_Ext_GGUF          =>
            return (if State.Ext_Name_Len > 0
                    then State.Ext_Name (1 .. State.Ext_Name_Len)
                    else "gguf.local");
         when Text_Ext_GGUF_Shielded => return "gguf.local-shielded";
         when Text_Cloud_Llm         => return "cloud.llm-flagship";
      end case;
   end Active_Summ_Label;

   function Active_Summ_Locality (State : Service_State) return P.Locality is
   begin
      case State.Summ_Backend is
         when Text_Ext_GGUF          => return P.Local_Standard;
         when Text_Ext_GGUF_Shielded => return P.Local_Shielded;
         when Text_Cloud_Llm         => return P.Remote_Cloud;
      end case;
   end Active_Summ_Locality;

   procedure Run_Ext_Generate
     (State         : in out Service_State;
      Caller_Dom    : DI.Domain_Identity;
      System_Prompt : String;
      Raw_Prompt    : String;
      Max_New       : Positive;
      Mode_Shielded : Boolean;
      Gen_Tokens    : out Natural;
      Elapsed_Ms    : out Natural;
      Out_Text      : out String;
      Out_Len       : out Natural)
   is
      Im_Start   : constant Natural := Tok.Find_Exact (State.Ext_Tok.all, "<|im_start|>");
      Im_End     : constant Natural := Tok.Find_Exact (State.Ext_Tok.all, "<|im_end|>");
      Prompt_S   : constant String :=
        (if Im_Start /= Natural'Last and then Im_End /= Natural'Last then
            "<|im_start|>system" & ASCII.LF & System_Prompt & "<|im_end|>" & ASCII.LF &
            "<|im_start|>user" & ASCII.LF & Raw_Prompt & "<|im_end|>" & ASCII.LF &
            "<|im_start|>assistant" & ASCII.LF
         else Raw_Prompt);
      P_Count    : Natural := 0;
      Max_Gen    : Natural := Max_New;
      Buf_Len    : Natural := 0;
      Next_Tok   : Natural := 0;
      Pos        : Natural := 0;
      Gen_Count  : Natural := 0;
      T0, T1     : Unsigned_64;
   begin
      Gen_Tokens := 0;
      Elapsed_Ms := 1;
      Out_Text   := [others => ' '];
      Out_Len    := 0;

      if State.Ext_Sess_Owner /= DI.No_Domain
        and then State.Ext_Sess_Owner /= Caller_Dom
      then
         TC.Zeroize_Session (State.Ext_Sess.all);
         B.Record_Zeroize (State.Broker);
         State.Ext_Sess_Owner := DI.No_Domain;
      end if;

      Tok.Encode (State.Ext_Tok.all, Prompt_S, State.Ext_Prompt_Ids, P_Count);
      if P_Count = 0 then
         State.Ext_Prompt_Ids (0) := State.Ext_Model.BOS_Id;
         P_Count := 1;
      end if;
      if Max_Gen >= State.Ext_Model.Max_Ctx then
         Max_Gen := (if State.Ext_Model.Max_Ctx > 1 then State.Ext_Model.Max_Ctx - 1 else 1);
      end if;
      if P_Count + Max_Gen >= State.Ext_Model.Max_Ctx then
         P_Count := Natural'Max (1, State.Ext_Model.Max_Ctx - Max_Gen - 1);
      end if;
      for I in 0 .. P_Count - 1 loop
         State.Ext_Token_Ids (I) := State.Ext_Prompt_Ids (I);
      end loop;

      T0 := CuBit.Monotonic.Milliseconds;
      Cubit_MatVec_Pool.Begin_Burst;

      TC.Forward_Tokens
        (Model               => State.Ext_Model.all,
         Sess                => State.Ext_Sess.all,
         Tokens              => State.Ext_Token_Ids (0 .. P_Count - 1),
         Start_Pos           => 0,
         Compute_Last_Logits => True);
      Next_Tok := TC.Argmax_Logit (State.Ext_Model.all, State.Ext_Sess.all);
      Pos      := P_Count;

      for Step in 1 .. Max_Gen loop
         exit when Next_Tok = State.Ext_Model.EOS_Id
           or else (Im_End /= Natural'Last and then Next_Tok = Im_End);
         Gen_Count := Gen_Count + 1;
         declare
            Piece : constant String := Tok.Decode_Token (State.Ext_Tok.all, Next_Tok);
         begin
            for C of Piece loop
               exit when Buf_Len >= Out_Text'Length;
               Buf_Len := Buf_Len + 1;
               Out_Text (Out_Text'First + Buf_Len - 1) := (if C in ' ' .. '~' then C else ' ');
            end loop;
         end;
         exit when Step = Max_Gen or else Pos >= State.Ext_Model.Max_Ctx - 1;
         TC.Forward_Token (State.Ext_Model.all, State.Ext_Sess.all, Next_Tok, Pos, True);
         Next_Tok := TC.Argmax_Logit (State.Ext_Model.all, State.Ext_Sess.all);
         Pos      := Pos + 1;
      end loop;

      Cubit_MatVec_Pool.End_Burst;
      T1 := CuBit.Monotonic.Milliseconds;

      if Mode_Shielded then
         TC.Zeroize_Session (State.Ext_Sess.all);
         B.Record_Zeroize (State.Broker);
         State.Ext_Sess_Owner := DI.No_Domain;
      else
         State.Ext_Sess_Owner := Caller_Dom;
      end if;

      Gen_Tokens := Gen_Count;
      Elapsed_Ms := Natural (Unsigned_64'Max (1, T1 - T0));
      Out_Len    := Buf_Len;
   end Run_Ext_Generate;

   procedure Run_Constrained_Enum_Recipe
     (State         : in out Service_State;
      Recipe        : Ad.Adapter_Recipe;
      Fields        : Ad.Field_Binding_Array;
      Field_Count   : Ad.Field_Count_T;
      Mode_Shielded : Boolean;
      Mode_Cloud    : Boolean;
      Caller        : P.Caller_Envelope;
      Ok            : out Boolean;
      Variant_Idx   : out Positive;
      Confidence    : out Natural;
      Rows_Scored   : out Natural;
      Vocab_Size    : out Natural;
      Elapsed_Ms    : out Natural;
      Err_Msg       : out String;
      Err_Len       : out Natural)
   is
      Rendered_Buf : String (1 .. Ad.Max_Rendered_Len);
      Rendered_Len : Natural := 0;
      Sys_Prompt   : constant String := Recipe.System_Prompt (1 .. Recipe.System_Len);

      procedure Fail (Msg : String) is
         N : constant Natural := Natural'Min (Msg'Length, Err_Msg'Length);
      begin
         Ok := False;
         Err_Msg := [others => ' '];
         if N > 0 then
            Err_Msg (Err_Msg'First .. Err_Msg'First + N - 1) :=
              Msg (Msg'First .. Msg'First + N - 1);
         end if;
         Err_Len := N;
      end Fail;
   begin
      Ok          := False;
      Variant_Idx := 1;
      Confidence  := 0;
      Rows_Scored := 0;
      Vocab_Size  := 0;
      Elapsed_Ms  := 0;
      Err_Msg     := [others => ' '];
      Err_Len     := 0;

      Ad.Render_Template (Recipe, Fields, Field_Count, Rendered_Buf, Rendered_Len);

      declare
         User_Text : constant String := Rendered_Buf (1 .. Rendered_Len);
      begin
         if Mode_Cloud then
            declare
               Cloud_Prov : constant P.Provider_Spec :=
                 (Active            => True,
                  Id                => 9,
                  Loc               => P.Remote_Cloud,
                  Input_Key         => Recipe.Input_Key,
                  Output_Key        => Recipe.Output_Key,
                  Channel           => Recipe.Channel,
                  Ram_MiB           => 0,
                  Est_Cost_Nano_Usd => 10_000,
                  Artifact_Digest   => Models.Zero_Digest);
               Verd : constant P.Admission_Verdict :=
                 P.Admit_Invocation
                   (Caller, Recipe.Input_Key, Recipe.Output_Key,
                    Cloud_Prov, For_Agent_Tool => False);
            begin
               if Verd /= P.Admitted then
                  B.Record_Policy_Denial (State.Broker);
                  Fail ("policy denied: " & P.Admission_Verdict'Image (Verd));
                  return;
               end if;
               if not Startup.Llm.Present then
                  Fail ("llm.svc not running");
                  return;
               end if;
               declare
                  Ex : Llm_Client.Exchange_Result;
               begin
                  Llm_Client.Ask_And_Stream
                    (Endpoint     => Startup.Llm.Value,
                     Model_Name   => "claude-sonnet-4-6",
                     System_Text  => Sys_Prompt,
                     User_Prompt  => User_Text,
                     Max_Tokens   => Recipe.Max_Output_Tokens,
                     Cost_Ceiling => Caller.Cost_Ceiling,
                     Result       => Ex);
                  if Ex.Status /= Llm_Client.Exchange_Ok then
                     Fail ("cloud llm failed: " & Ex.Detail (1 .. Ex.Detail_Len));
                     return;
                  end if;
                  declare
                     Match_Idx : constant Ad.Variant_Count_T :=
                       Ad.Validate_Cloud_Enum_Output (Recipe, Ex.Text (1 .. Ex.Text_Len));
                  begin
                     if Match_Idx = 0 then
                        Fail ("NON_ENUM_REMOTE_OUTPUT");
                        return;
                     end if;
                     Ok          := True;
                     Variant_Idx := Match_Idx;
                     Confidence  := 95;
                     Rows_Scored := Recipe.Variant_Count;
                     Vocab_Size  := 0;
                     Elapsed_Ms  := 1;
                     return;
                  end;
               end;
            end;
         end if;

         --  Enforce SPARK-proved Trust Domain locality & RAM policy on local GGUF too.
         declare
            Local_Prov : constant P.Provider_Spec :=
              (Active            => True,
               Id                => 8,
               Loc               => (if Mode_Shielded then P.Local_Shielded else P.Local_Standard),
               Input_Key         => Recipe.Input_Key,
               Output_Key        => Recipe.Output_Key,
               Channel           => Recipe.Channel,
               Ram_MiB           => Ext_GGUF_Ram_MiB (State),
               Est_Cost_Nano_Usd => 0,
               Artifact_Digest   => Models.Zero_Digest);
            Local_Verd : constant P.Admission_Verdict :=
              P.Admit_Invocation
                (Caller, Recipe.Input_Key, Recipe.Output_Key,
                 Local_Prov, For_Agent_Tool => False);
         begin
            if Local_Verd /= P.Admitted then
               B.Record_Policy_Denial (State.Broker);
               Fail ("policy denied: " & P.Admission_Verdict'Image (Local_Verd));
               return;
            end if;
         end;

         if not State.Ext_Loaded then
            Fail ("no external GGUF loaded (call models.load-gguf first)");
            return;
         end if;
         if State.Job.Active then
            Fail ("generation in progress");
            return;
         end if;

         --  Cross-domain KV-cache isolation: scrub before switching Trust Domains.
         if State.Ext_Sess_Owner /= DI.No_Domain
           and then State.Ext_Sess_Owner /= State.Caller_Domain
         then
            TC.Zeroize_Session (State.Ext_Sess.all);
            B.Record_Zeroize (State.Broker);
            State.Ext_Sess_Owner := DI.No_Domain;
         end if;

         declare
            K       : constant Positive := Recipe.Variant_Count;
            Choices : TC.Token_Id_Array (0 .. K - 1);
            Probs   : TC.Float_Array (0 .. K - 1);
            P_Cnt   : Natural := 0;
            T0, T1  : Unsigned_64;
            Best_I  : Natural := 0;
            Best_P  : Float := -1.0;
         begin
            for I in 1 .. K loop
               declare
                  V   : Ad.Enum_Variant_Spec renames Recipe.Variants (I);
                  Tid : Natural := Tok.Find_Exact
                    (State.Ext_Tok.all, V.Primary_Tok (1 .. V.Primary_Len));
               begin
                  if Tid = Natural'Last and then V.Fallback_Len > 0 then
                     Tid := Tok.Find_Exact
                       (State.Ext_Tok.all, V.Fallback_Tok (1 .. V.Fallback_Len));
                  end if;
                  if Tid = Natural'Last then
                     Tid := I;
                  end if;
                  Choices (I - 1) := Tid;
               end;
            end loop;

            Tok.Encode (State.Ext_Tok.all, User_Text, State.Ext_Prompt_Ids, P_Cnt);
            declare
               M_BOS   : constant Natural :=
                 (if State.Ext_Is_Inkling2 then State.Ext_Ink_Model.BOS_Id else State.Ext_Model.BOS_Id);
               M_Ctx   : constant Natural :=
                 (if State.Ext_Is_Inkling2 then State.Ext_Ink_Model.Max_Ctx else State.Ext_Model.Max_Ctx);
               M_Vocab : constant Natural :=
                 (if State.Ext_Is_Inkling2 then State.Ext_Ink_Model.Vocab_Unpadded else State.Ext_Model.Vocab_Size);
            begin
               if P_Cnt = 0 then
                  State.Ext_Prompt_Ids (0) := M_BOS;
                  P_Cnt := 1;
               end if;
               if P_Cnt >= M_Ctx then
                  P_Cnt := Natural'Max (1, M_Ctx - 1);
               end if;
               for I in 0 .. P_Cnt - 1 loop
                  State.Ext_Token_Ids (I) := State.Ext_Prompt_Ids (I);
               end loop;

               T0 := CuBit.Monotonic.Milliseconds;
               declare
                  use type GS.GPU_Access_Mode;
                  GPU_Mode  : GS.GPU_Access_Mode := GS.CPU_Only;
                  GPU_OK    : Boolean := False;
                  GPU_Scrub : Boolean := False;
                  Dummy_Tok : Natural := 0;
               begin
                  Models_GPU_Backend.Begin_Inference
                    (Mode_Shielded or else Caller.Shielded, GPU_Mode);
                  if GPU_Mode /= GS.CPU_Only then
                     if State.Ext_Is_Inkling2 then
                        declare
                           I2_Prompt : I2.Token_Id_Array (0 .. P_Cnt - 1);
                        begin
                           for I in 0 .. P_Cnt - 1 loop
                              I2_Prompt (I) := State.Ext_Token_Ids (I);
                           end loop;
                           Models_GPU_Backend.Forward_Inkling2_Tokens
                             (Model               => State.Ext_Ink_Model.all,
                              Sess                => State.Ext_Ink_Sess.all,
                              Tokens              => I2_Prompt,
                              Start_Pos           => 0,
                              Compute_Last_Logits => True,
                              Argmax_Token        => Dummy_Tok,
                              OK                  => GPU_OK);
                        end;
                        if GPU_OK then
                           Models_GPU_Backend.Read_Inkling2_Logits
                             (State.Ext_Ink_Model.all, State.Ext_Ink_Sess.all, GPU_OK);
                        end if;
                     else
                        Models_GPU_Backend.Forward_Tokens
                          (Model               => State.Ext_Model.all,
                           Sess                => State.Ext_Sess.all,
                           Tokens              => State.Ext_Token_Ids (0 .. P_Cnt - 1),
                           Start_Pos           => 0,
                           Compute_Last_Logits => True,
                           Argmax_Token        => Dummy_Tok,
                           OK                  => GPU_OK);
                        if GPU_OK then
                           Models_GPU_Backend.Read_Logits
                             (State.Ext_Model.all, State.Ext_Sess.all, GPU_OK);
                        end if;
                     end if;
                     Models_GPU_Backend.End_Inference
                       (Active_Mode   => GPU_Mode,
                        Force_Zeroize => Mode_Shielded or else Caller.Shielded or else not GPU_OK,
                        Scrubbed      => GPU_Scrub);
                     if GPU_OK then
                        declare
                           Max_L : Float := -1.0e30;
                           Sum_E : Float := 0.0;
                           Logits_Ref : constant TC.Float_Array_Access :=
                             (if State.Ext_Is_Inkling2
                              then State.Ext_Ink_Sess.Logits
                              else State.Ext_Sess.Logits);
                        begin
                           for I in 0 .. K - 1 loop
                              declare
                                 Lv : constant Float := Logits_Ref (Choices (I));
                              begin
                                 if Lv > Max_L then
                                    Max_L := Lv;
                                 end if;
                              end;
                           end loop;
                           for I in 0 .. K - 1 loop
                              Probs (I) := Models.Math.Exp (Logits_Ref (Choices (I)) - Max_L);
                              Sum_E := Sum_E + Probs (I);
                           end loop;
                           if Sum_E > 0.0 then
                              for I in 0 .. K - 1 loop
                                 Probs (I) := Probs (I) / Sum_E;
                              end loop;
                           end if;
                        end;
                     end if;
                     if GPU_Scrub then
                        B.Record_Zeroize (State.Broker);
                     end if;
                  end if;
                  if not GPU_OK then
                     Cubit_MatVec_Pool.Begin_Burst;
                     if State.Ext_Is_Inkling2 then
                        declare
                           I2_Prompt : I2.Token_Id_Array (0 .. P_Cnt - 1);
                           I2_Choices : I2.Token_Id_Array (0 .. K - 1);
                        begin
                           for I in 0 .. P_Cnt - 1 loop
                              I2_Prompt (I) := State.Ext_Token_Ids (I);
                           end loop;
                           I2.Forward_Tokens
                             (Model               => State.Ext_Ink_Model.all,
                              Sess                => State.Ext_Ink_Sess.all,
                              Tokens              => I2_Prompt,
                              Start_Pos           => 0,
                              Compute_Last_Logits => False);
                           for I in 0 .. K - 1 loop
                              I2_Choices (I) := Choices (I);
                           end loop;
                           I2.Score_Token_Choices
                             (State.Ext_Ink_Model.all, State.Ext_Ink_Sess.all, I2_Choices, Probs);
                        end;
                     else
                        TC.Forward_Tokens
                          (Model               => State.Ext_Model.all,
                           Sess                => State.Ext_Sess.all,
                           Tokens              => State.Ext_Token_Ids (0 .. P_Cnt - 1),
                           Start_Pos           => 0,
                           Compute_Last_Logits => False);
                        TC.Score_Token_Choices (State.Ext_Model.all, State.Ext_Sess.all, Choices, Probs);
                     end if;
                     Cubit_MatVec_Pool.End_Burst;
                  end if;
               end;
               T1 := CuBit.Monotonic.Milliseconds;

               if Mode_Shielded or else Caller.Shielded then
                  if State.Ext_Is_Inkling2 then
                     I2.Zeroize_Session (State.Ext_Ink_Sess.all);
                  else
                     TC.Zeroize_Session (State.Ext_Sess.all);
                  end if;
                  B.Record_Zeroize (State.Broker);
                  State.Ext_Sess_Owner := DI.No_Domain;
               else
                  State.Ext_Sess_Owner := State.Caller_Domain;
               end if;

               for I in 0 .. K - 1 loop
                  if Probs (I) > Best_P then
                     Best_P := Probs (I);
                     Best_I := I;
                  end if;
               end loop;

               Ok          := True;
               Variant_Idx := Best_I + 1;
               Confidence  := Natural (Float'Rounding (Best_P * 100.0));
               Rows_Scored := K;
               Vocab_Size  := M_Vocab;
               Elapsed_Ms  := Natural (Unsigned_64'Max (1, T1 - T0));
            end;
         end;
      end;
   end Run_Constrained_Enum_Recipe;

   procedure Apply_Slot_Binding
     (State     : in out Service_State;
      Slot_S    : String;
      Prov_S    : String;
      Persist   : Boolean;
      Bound_Ok  : out Boolean;
      Persisted : out Boolean;
      Mode_Out  : out Ad.Binding_Mode)
   is
      Target  : Models.Provider_Index := Models.No_Provider;
      Bind_Ok : Boolean := False;
      Save_St : CuBit.Settings.Change_Outcome;
   begin
      Bound_Ok  := False;
      Persisted := False;
      Mode_Out  := Ad.Direct_Native;

      if Cat.Is_Spam_Slot_Name (Slot_S) then
         if Prov_S = "ada.linear.spam-f32" then
            Target   := State.Prov_Lin_Std;
            Mode_Out := Ad.Direct_Native;
         elsif Prov_S = "ada.transformer.spam-q8" then
            Target   := State.Prov_TrQ8_Std;
            Mode_Out := Ad.Direct_Native;
         elsif Prov_S = "ada.transformer.spam-q4-shld" then
            Target   := State.Prov_TrQ4_Shld;
            Mode_Out := Ad.Direct_Native;
         elsif Prov_S = "gguf.local"
           or else (State.Ext_Loaded and then Prov_S = State.Ext_Name (1 .. State.Ext_Name_Len))
         then
            State.Spam_Backend := Spam_Ext_GGUF;
            Mode_Out           := Ad.LLM_Adapted;
            Bound_Ok           := True;
         elsif Prov_S = "gguf.local-shielded" then
            State.Spam_Backend := Spam_Ext_GGUF_Shielded;
            Mode_Out           := Ad.LLM_Adapted;
            Bound_Ok           := True;
         elsif Prov_S = "cloud.llm-flagship" then
            State.Spam_Backend := Spam_Cloud_Llm;
            Mode_Out           := Ad.LLM_Adapted;
            Bound_Ok           := True;
         end if;

         if Target /= Models.No_Provider then
            B.Bind_Slot (State.Broker, "mail.spam_triage", Target, Bind_Ok);
            if Bind_Ok then
               State.Active_Spam  := Target;
               State.Spam_Backend := Spam_Builtin;
               Bound_Ok           := True;
            end if;
         end if;

         if Bound_Ok and then Persist and then Prov_S'Length <= CuBit.Settings.Maximum_Text then
            Startup.Settings.Models_Slot.Write
              ("mail.spam_triage", CuBit.Settings.To_Text (Prov_S), Save_St);
            Persisted := (Save_St = CuBit.Settings.Done);
            State.Spam_Persisted := Persisted;
         end if;

      elsif Cat.Is_Summarize_Slot_Name (Slot_S) then
         Mode_Out := Ad.LLM_Adapted;
         if Prov_S = "gguf.local"
           or else (State.Ext_Loaded and then Prov_S = State.Ext_Name (1 .. State.Ext_Name_Len))
         then
            State.Summ_Backend := Text_Ext_GGUF;
            Bound_Ok := True;
         elsif Prov_S = "gguf.local-shielded" then
            State.Summ_Backend := Text_Ext_GGUF_Shielded;
            Bound_Ok := True;
         elsif Prov_S = "cloud.llm-flagship" then
            State.Summ_Backend := Text_Cloud_Llm;
            Bound_Ok := True;
         end if;

         if Bound_Ok and then Persist and then Prov_S'Length <= CuBit.Settings.Maximum_Text then
            Startup.Settings.Models_Slot.Write
              ("text.summarize", CuBit.Settings.To_Text (Prov_S), Save_St);
            Persisted := (Save_St = CuBit.Settings.Done);
            State.Summ_Persisted := Persisted;
         end if;
      end if;
   end Apply_Slot_Binding;

   procedure Execute_Control_Op
     (State   : Service_State_Access;
      Caller  : P.Caller_Envelope;
      Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      Arg_Text : constant String :=
        (if Request.Text_Length > 0
         then Request.Text_Arg (1 .. Natural (Request.Text_Length))
         else "");
   begin
      case Ordinal is
         when 1 =>
            --  status () -> Model_Status
            declare
               M         : constant B.Broker_Metrics := B.Get_Metrics (State.Broker);
               Spam_Mode : constant Ad.Binding_Mode :=
                 (if State.Spam_Backend = Spam_Builtin then Ad.Direct_Native else Ad.LLM_Adapted);
               Ext_Str   : constant String :=
                 (if State.Ext_Loaded then State.Ext_Name (1 .. State.Ext_Name_Len) else "");
               FS_Snap   : GGUF_Loader.Fetch_Status_Snapshot;
               Enc_Ok    : Boolean := False;
            begin
               GGUF_Loader.Probe_Storage_And_Fetch (FS_Snap);
               Codec.Encode_Model_Status
                 (State.IPC_Bindings, True, State.Artifacts_Ok,
                  Active_Spam_Label (State.all), Spam_Mode,
                  Active_Summ_Label (State.all), State.Ext_Loaded, Ext_Str,
                  M.Pool_Hits, M.Pool_Misses, M.Zeroize_Count, M.Policy_Denials,
                  Models_GPU_Backend.Device_Ready,
                  (if Models_GPU_Backend.Device_Ready then Models_GPU_Backend.Backend_Tag else "pure-ada-cpu"),
                  (if Models_GPU_Backend.Device_Ready then Models_GPU_Backend.Device_Name else "Pure-Ada AVX2 CPU"),
                  Models_GPU_Backend.Exclusive_Lease_Capable,
                  (if FS_Snap.Free_Valid then FS_Snap.Free_Disk_MiB else 0),
                  FS_Snap.Stage (1 .. FS_Snap.Stage_Len),
                  FS_Snap.Model_Id (1 .. FS_Snap.Model_Len),
                  FS_Snap.Pct,
                  FS_Snap.Done_MiB,
                  FS_Snap.Detail (1 .. FS_Snap.Detail_Len),
                  State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Model_Status_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Model_Status failed");
               end if;
            end;

         when 2 =>
            --  list () -> List<Model_Info>
            declare
               Ext_Str : constant String :=
                 (if State.Ext_Loaded then State.Ext_Name (1 .. State.Ext_Name_Len) else "");
               Ext_MiB : constant Natural :=
                 (if State.Ext_Loaded
                  then Natural'Max (1, Natural (State.Ext_GGUF.Byte_Len / (1024 * 1024)))
                  else 0);
               Enc_Ok  : Boolean := False;
            begin
               Codec.Encode_Model_List
                 (State.IPC_Bindings, State.Ext_Loaded, Ext_Str, Ext_MiB,
                  State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.List_Models_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode List<Model_Info> failed");
               end if;
            end;

         when 3 =>
            --  catalog () -> List<Catalog_Entry>
            declare
               Downloaded : Cat.Downloaded_Map := [others => False];
               Enc_Ok     : Boolean := False;
            begin
               GGUF_Loader.Probe_Catalog_Downloaded (Downloaded);
               if State.Ext_Loaded and then State.Ext_Name_Len > 0 then
                  for I in Cat.Entry_Index loop
                     if Cat.Entry_Id (I) = State.Ext_Name (1 .. State.Ext_Name_Len) then
                        Downloaded (I) := True;
                     end if;
                  end loop;
               end if;
               Codec.Encode_Catalog_List
                 (State.IPC_Bindings, Downloaded, State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.List_Catalog_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode List<Catalog_Entry> failed");
               end if;
            end;

         when 4 =>
            --  adapters () -> List<Adapter_Info>
            declare
               Enc_Ok : Boolean := False;
            begin
               Codec.Encode_Adapter_List
                 (State.IPC_Bindings, State.Adapters, State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.List_Adapters_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode List<Adapter_Info> failed");
               end if;
            end;

         when 5 =>
            --  bindings () -> List<Active_Binding>
            declare
               Spam_Mode : constant Ad.Binding_Mode :=
                 (if State.Spam_Backend = Spam_Builtin then Ad.Direct_Native else Ad.LLM_Adapted);
               Ext_Or_Def : constant String :=
                 (if State.Ext_Loaded then State.Ext_Name (1 .. State.Ext_Name_Len)
                  else "gguf.local");
               Enc_Ok : Boolean := False;
            begin
               Codec.Encode_Bindings_List
                 (B              => State.IPC_Bindings,
                  Spam_Provider  => Active_Spam_Label (State.all),
                  Spam_Mode      => Spam_Mode,
                  Spam_Loc       => Active_Spam_Locality (State.all),
                  Spam_Persisted => State.Spam_Persisted,
                  Urg_Provider   => Ext_Or_Def,
                  Summ_Provider  => Active_Summ_Label (State.all),
                  Summ_Loc       => Active_Summ_Locality (State.all),
                  Summ_Persisted => State.Summ_Persisted,
                  Gen_Provider   => Ext_Or_Def,
                  Img            => State.Reply_Img,
                  Ok             => Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.List_Bindings_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode List<Active_Binding> failed");
               end if;
            end;

         when 6 =>
            --  bind (Slot_Binding) -> Bind_Result
            declare
               Slot_Buf  : String (1 .. 96);
               Slot_Len  : Natural := 0;
               Prov_Buf  : String (1 .. 96);
               Prov_Len  : Natural := 0;
               Valid     : Boolean := False;
               Bound_Ok  : Boolean := False;
               Persisted : Boolean := False;
               Mode_Out  : Ad.Binding_Mode := Ad.Direct_Native;
               Enc_Ok    : Boolean := False;
            begin
               Codec.Decode_Slot_Binding
                 (State.IPC_Bindings, State.View_Snap, Request.Object_Arg,
                  Slot_Buf, Slot_Len, Prov_Buf, Prov_Len, Valid);
               if not Valid then
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("invalid Slot_Binding record");
                  return;
               end if;
               declare
                  Slot_S : constant String := Slot_Buf (1 .. Slot_Len);
                  Prov_S : constant String := Prov_Buf (1 .. Prov_Len);
               begin
                  Apply_Slot_Binding
                    (State.all, Slot_S, Prov_S, True, Bound_Ok, Persisted, Mode_Out);
                  Codec.Encode_Bind_Result
                    (State.IPC_Bindings, Bound_Ok, Persisted, Slot_S, Prov_S, Mode_Out,
                     (if Bound_Ok then "ok" else "unknown slot or provider"),
                     State.Reply_Img, Enc_Ok);
                  if Enc_Ok then
                     Reply := CCL.IPC.Wire.Ok_Object_Reply
                       (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Bind_Result_Bind));
                  else
                     Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Bind_Result failed");
                  end if;
               end;
            end;

         when 7 =>
            --  load-gguf (Text 128) -> Load_Result
            declare
               St        : GGUF_Loader.Load_Status;
               Comp_Ok   : Boolean := False;
               Tok_Ok    : Boolean := False;
               Enc_Ok    : Boolean := False;
               Name_Copy : constant String := Arg_Text;
               Keep_N    : constant Natural := Natural'Min (Name_Copy'Length, State.Ext_Name'Length);

               procedure Reply_Load_Err (Msg : String) is
               begin
                  Codec.Encode_Load_Result
                    (State.IPC_Bindings, False, Name_Copy, 0, "", 0, 0, 0, "",
                     False, False, 0, 0, Msg, State.Reply_Img, Enc_Ok);
                  if Enc_Ok then
                     Reply := CCL.IPC.Wire.Ok_Object_Reply
                       (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Load_Result_Bind));
                  else
                     Reply := CCL.IPC.Wire.Invalid_Request_Reply (Msg);
                  end if;
               end Reply_Load_Err;
            begin
               if State.Job.Active then
                  Reply_Load_Err ("cannot reload GGUF while generation is active");
                  return;
               end if;
               if State.Ext_Loaded then
                  Models_GPU_Backend.Unload_Model;
                  if State.Ext_Is_Inkling2 then
                     I2.Destroy_Session (State.Ext_Ink_Sess.all);
                     I2.Free_Model (State.Ext_Ink_Model.all);
                  else
                     TC.Destroy_Session (State.Ext_Sess.all);
                     TC.Free_Model (State.Ext_Model.all);
                  end if;
                  Tok.Free (State.Ext_Tok.all);
                  GGUF_Loader.Release (State.Ext_GGUF);
                  State.Ext_Loaded      := False;
                  State.Ext_Is_Inkling2 := False;
                  State.Ext_Sess_Owner  := DI.No_Domain;
               end if;

               CuBit.Log.Info ("models: loading external GGUF '" & Name_Copy & "'");
               GGUF_Loader.Load_From_FS (Name_Copy, 0, State.Ext_GGUF, St);
               if St /= GGUF_Loader.Load_Ok then
                  Reply_Load_Err ("load-gguf failed: " & GGUF_Loader.Load_Status'Image (St));
                  return;
               end if;

               declare
                  Pin_St : constant Cat.Pin_Check_Result :=
                    Cat.Verify_GGUF_Pin (Name_Copy, State.Ext_GGUF.Digest);
                  Is_Ink : constant Boolean :=
                    G.Arch_Equals (State.Ext_GGUF.Parsed.all, "inkling2_loop")
                    or else G.Arch_Equals (State.Ext_GGUF.Parsed.all, "inkling2");
               begin
                  if Pin_St = Cat.Pin_Mismatch then
                     GGUF_Loader.Release (State.Ext_GGUF);
                     Reply_Load_Err ("catalog sha256 pin mismatch");
                     return;
                  end if;

                  if Is_Ink then
                     I2.Compile
                       (Weights_Addr => State.Ext_GGUF.RO_Address,
                        Weights_Len  => State.Ext_GGUF.Byte_Len,
                        Parsed       => State.Ext_GGUF.Parsed.all,
                        Max_Ctx      => 1024,
                        Model        => State.Ext_Ink_Model.all,
                        Ok           => Comp_Ok);
                  else
                     TC.Compile
                       (Weights_Addr => State.Ext_GGUF.RO_Address,
                        Weights_Len  => State.Ext_GGUF.Byte_Len,
                        Parsed       => State.Ext_GGUF.Parsed.all,
                        Max_Ctx      => 2048,
                        Model        => State.Ext_Model.all,
                        Ok           => Comp_Ok);
                  end if;
                  if not Comp_Ok then
                     GGUF_Loader.Release (State.Ext_GGUF);
                     Reply_Load_Err ("transformer compile failed");
                     return;
                  end if;

                  declare
                     RO_Data : Models.Byte_Array (0 .. State.Ext_GGUF.Byte_Len - 1)
                       with Import, Address => State.Ext_GGUF.RO_Address;
                  begin
                     Tok.Load (State.Ext_Tok.all, RO_Data, State.Ext_GGUF.Parsed.all, Tok_Ok);
                  end;
                  if not Tok_Ok then
                     if Is_Ink then
                        I2.Free_Model (State.Ext_Ink_Model.all);
                     else
                        TC.Free_Model (State.Ext_Model.all);
                     end if;
                     GGUF_Loader.Release (State.Ext_GGUF);
                     Reply_Load_Err ("BPE tokenizer load failed");
                     return;
                  end if;

                  if Is_Ink then
                     I2.Create_Session
                       (State.Ext_Ink_Model.all, State.Ext_Ink_Sess.all,
                        Cubit_MatVec_Pool.Run_Parallel'Access);
                  else
                     TC.Create_Session
                       (State.Ext_Model.all, State.Ext_Sess.all,
                        Cubit_MatVec_Pool.Dispatch'Access);
                  end if;
                  State.Ext_Is_Inkling2 := Is_Ink;
                  State.Ext_Name := [others => ' '];
                  if Keep_N > 0 then
                     State.Ext_Name (1 .. Keep_N) :=
                       Name_Copy (Name_Copy'First .. Name_Copy'First + Keep_N - 1);
                  end if;
                  State.Ext_Name_Len := Keep_N;
                  State.Ext_Loaded   := True;
                  State.Artifacts_Ok := State.Artifacts_Ok + 1;

                  declare
                     Arch    : constant String :=
                       State.Ext_GGUF.Parsed.Meta.Arch (1 .. State.Ext_GGUF.Parsed.Meta.Arch_Len);
                     Sha_S   : constant String := GGUF_Loader.Digest_Prefix_Hex (State.Ext_GGUF.Digest);
                     Pin_Ok  : constant Boolean := (Pin_St = Cat.Pin_Verified);
                     GPU_Up  : Boolean := False;
                     R_Layer : constant Natural :=
                       (if Is_Ink then State.Ext_Ink_Model.N_Slots else State.Ext_Model.N_Layers);
                     R_Dim   : constant Natural :=
                       (if Is_Ink then State.Ext_Ink_Model.Dim else State.Ext_Model.Dim);
                     R_Vocab : constant Natural :=
                       (if Is_Ink then State.Ext_Ink_Model.Vocab_Unpadded else State.Ext_Model.Vocab_Size);
                  begin
                     if Is_Ink then
                        Models_GPU_Backend.Upload_Inkling2 (State.Ext_Ink_Model.all, GPU_Up);
                     else
                        Models_GPU_Backend.Upload_Model (State.Ext_Model.all, GPU_Up);
                     end if;
                     CuBit.Log.Info
                       ("models: loaded " & State.Ext_Name (1 .. State.Ext_Name_Len) &
                        " bytes=" & Models.Byte_Offset'Image (State.Ext_GGUF.Byte_Len) &
                        " sha256=" & Sha_S &
                        " pin=" & (if Pin_Ok then "verified" else "uncataloged") &
                        " ro=true threads=" & Trim_Img (Cubit_MatVec_Pool.Thread_Count) &
                        " gpu=" & (if GPU_Up then Models_GPU_Backend.Backend_Tag else "cpu") &
                        " ms=" & Trim_Img (Natural (State.Ext_GGUF.Elapsed_Ms)));
                     Codec.Encode_Load_Result
                       (State.IPC_Bindings, True, State.Ext_Name (1 .. State.Ext_Name_Len),
                        State.Ext_GGUF.Byte_Len, Arch, R_Layer,
                        R_Dim, R_Vocab, Sha_S,
                        Pin_Ok, True, Cubit_MatVec_Pool.Thread_Count,
                        Natural (State.Ext_GGUF.Elapsed_Ms),
                        (if GPU_Up then "ok (" & Models_GPU_Backend.Backend_Tag & ")" else "ok"),
                        State.Reply_Img, Enc_Ok);
                     if Enc_Ok then
                        Reply := CCL.IPC.Wire.Ok_Object_Reply
                          (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Load_Result_Bind));
                     else
                        Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Load_Result failed");
                     end if;
                  end;
               end;
            end;

         when 8 =>
            --  policy-probe (Policy_Probe_Request) -> Admission
            declare
               Shielded, Net_Ok, For_Tool, Open_Text, Valid : Boolean;
               Target_Loc : P.Locality;
               Probe_Env  : P.Caller_Envelope := Caller;
               Prov       : P.Provider_Spec :=
                 (Active            => True,
                  Id                => 1,
                  Loc               => P.Local_Shielded,
                  Input_Key         => Models.Email_Sample_Key,
                  Output_Key        => Models.Spam_Verdict_Key,
                  Channel           => P.Closed_Narrow,
                  Ram_MiB           => 4,
                  Est_Cost_Nano_Usd => 0,
                  Artifact_Digest   => Models.Zero_Digest);
               Verd   : P.Admission_Verdict;
               Enc_Ok : Boolean := False;
            begin
               Codec.Decode_Policy_Probe
                 (State.IPC_Bindings, State.View_Snap, Request.Object_Arg,
                  Shielded, Net_Ok, For_Tool, Target_Loc, Open_Text, Valid);
               if not Valid then
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("invalid Policy_Probe_Request");
                  return;
               end if;
               Probe_Env.Shielded        := Shielded;
               Probe_Env.Network_Allowed := Net_Ok;
               Probe_Env.Max_Locality    :=
                 (if Shielded then P.Local_Shielded
                  elsif Net_Ok then P.Remote_Cloud
                  else P.Local_Standard);
               Probe_Env.Allow_Open_Text_To_Agent := False;
               Prov.Loc     := Target_Loc;
               Prov.Channel := (if Open_Text then P.Open_Text else P.Closed_Narrow);

               Verd := P.Admit_Invocation
                 (Probe_Env, Models.Email_Sample_Key, Models.Spam_Verdict_Key, Prov, For_Tool);
               Codec.Encode_Admission_Verdict (State.IPC_Bindings, Verd, State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Admission_Verd_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Admission failed");
               end if;
            end;

         when 9 =>
            --  open (Text 96) -> Open_Result (validates interface name; client
            --  mints kernel-badged send handle via MODELS_OPEN_INTERFACE_LABEL)
            declare
               Id     : constant Unsigned_64 := MC.Resolve_Interface_Id (Arg_Text);
               Enc_Ok : Boolean := False;
            begin
               if Id = 0 then
                  Codec.Encode_Open_Result
                    (State.IPC_Bindings, False, "", "",
                     "unknown model interface '" & Arg_Text & "'",
                     State.Reply_Img, Enc_Ok);
               else
                  Codec.Encode_Open_Result
                    (State.IPC_Bindings, True, MC.Interface_Alias (Id),
                     MC.Interface_FQN (Id), "ok", State.Reply_Img, Enc_Ok);
               end if;
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Open_Result_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Open_Result failed");
               end if;
            end;

         when others =>
            Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end case;
   end Execute_Control_Op;

   procedure Execute_Op
     (State   : Service_State_Access;
      Role    : CCL.IPC.Role_Index;
      Ordinal : CCL.IPC.Op_Ordinal;
      Request : CCL.IPC.Wire.Request_Envelope;
      Reply   : out CCL.IPC.Wire.Reply_Envelope)
   is
      Arg_Text : constant String :=
        (if Request.Text_Length > 0
         then Request.Text_Arg (1 .. Natural (Request.Text_Length))
         else "");
      Dom_Ok   : Boolean := False;
      Caller   : P.Caller_Envelope := Restrictive_Default_Envelope;
   begin
      --  Fail closed unless the caller's Trust Domain is System_Domain or has
      --  an active, unfrozen ceiling pushed authoritatively by procmgr.
      Admit_Caller_Envelope (State.all, State.Caller_Domain, Dom_Ok, Caller);
      if not Dom_Ok then
         B.Record_Policy_Denial (State.Broker);
         Reply := CCL.IPC.Wire.Access_Denied_Reply ("trust domain not admitted or frozen");
         return;
      end if;

      if Role = State.Role_Control then
         Execute_Control_Op (State, Caller, Ordinal, Request, Reply);

      elsif Role = State.Role_Spam and then Ordinal = 1 then
         --  com.cubit-os.model.email-spam-classifier.classify (Email_Sample) -> Spam_Result
         declare
            Sample : Models.Email_Sample;
            Valid  : Boolean := False;
            Enc_Ok : Boolean := False;
         begin
            Codec.Decode_Email_Sample
              (State.IPC_Bindings, State.View_Snap, Request.Object_Arg, Sample, Valid);
            if not Valid then
               Reply := CCL.IPC.Wire.Invalid_Request_Reply
                 ("invalid Email_Sample or Email_Address");
               return;
            end if;

            if State.Spam_Backend in Spam_Ext_GGUF | Spam_Ext_GGUF_Shielded | Spam_Cloud_Llm then
               declare
                  Model_Key : constant String :=
                    (if State.Spam_Backend = Spam_Cloud_Llm then "cloud.llm-flagship"
                     elsif State.Ext_Name_Len > 0 then State.Ext_Name (1 .. State.Ext_Name_Len)
                     else "*");
                  Rec_Found : Boolean;
                  Rec_Idx   : Ad.Adapter_Index;
                  Fields    : Ad.Field_Binding_Array := [others => (others => <>)];
                  From_S    : constant String :=
                    Sample.Sender.Local (1 .. Sample.Sender.Local_Len) & "@" &
                    Sample.Sender.Domain (1 .. Sample.Sender.Domain_Len);
                  Is_Shld   : constant Boolean := (State.Spam_Backend = Spam_Ext_GGUF_Shielded);
                  Is_Cloud  : constant Boolean := (State.Spam_Backend = Spam_Cloud_Llm);
                  Run_Ok    : Boolean;
                  Var_Idx   : Positive;
                  Conf, Rows_S, Vocab_S, Ms_S : Natural;
                  Err_Buf   : String (1 .. 160);
                  Err_Len   : Natural;
               begin
                  Ad.Resolve_Adapter
                    (State.Adapters, Cat.Slot_Email_Spam_Contract, Model_Key,
                     Rec_Found, Rec_Idx);
                  if not Rec_Found then
                     Reply := CCL.IPC.Wire.Invalid_Request_Reply
                       ("no Model_Adapter recipe for email-spam-classifier@1");
                     return;
                  end if;
                  Fields (1) := Ad.Make_Field ("sender", From_S);
                  Fields (2) := Ad.Make_Field ("subject", Sample.Subject (1 .. Sample.Subject_Len));
                  Fields (3) := Ad.Make_Field ("body", Sample.Body_Text (1 .. Sample.Body_Len));
                  Run_Constrained_Enum_Recipe
                    (State.all, State.Adapters.Items (Rec_Idx), Fields, 3,
                     Is_Shld, Is_Cloud, Caller,
                     Run_Ok, Var_Idx, Conf, Rows_S, Vocab_S, Ms_S, Err_Buf, Err_Len);
                  if not Run_Ok then
                     Reply := CCL.IPC.Wire.Invalid_Request_Reply (Err_Buf (1 .. Err_Len));
                     return;
                  end if;
                  declare
                     Rec    : Ad.Adapter_Recipe renames State.Adapters.Items (Rec_Idx);
                     Hint_S : constant String := Rec.Model_Hint (1 .. Rec.Model_Hint_Len);
                     Verd   : constant Models.Spam_Verdict :=
                       (if Var_Idx = 1 then Models.Probably_Spam else Models.Probably_Not_Spam);
                  begin
                     Codec.Encode_Spam_Result
                       (State.IPC_Bindings, Verd, Conf, Ad.LLM_Adapted,
                        Active_Spam_Label (State.all), Hint_S,
                        Rows_S, Vocab_S, Ms_S, Natural (Caller.Domain), Is_Shld,
                        State.Reply_Img, Enc_Ok);
                     if Enc_Ok then
                        Reply := CCL.IPC.Wire.Ok_Object_Reply
                          (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Spam_Result_Bind));
                     else
                        Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Spam_Result failed");
                     end if;
                  end;
               end;
               return;
            end if;

            declare
               Res : Models.Spam_Result;
               Adm : P.Admission_Verdict;
            begin
               B.Classify_Email
                 (State.Broker, Caller, "mail.spam_triage", Sample, False, Res, Adm);
               if Res.Status /= Models.Status_Ok then
                  Reply := CCL.IPC.Wire.Access_Denied_Reply
                    ("policy denied: " & P.Admission_Verdict'Image (Adm));
                  return;
               end if;
               Codec.Encode_Spam_Result
                 (State.IPC_Bindings, Res.Verdict, Res.Confidence, Ad.Direct_Native,
                  B.Provider_Name (State.Broker, Res.Used_Provider), "none",
                  0, 0, 1, Natural (Caller.Domain), Res.Worker_Zeroed,
                  State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Spam_Result_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Spam_Result failed");
               end if;
            end;
         end;

      elsif Role = State.Role_Urgency and then Ordinal = 1 then
         --  com.cubit-os.model.email-urgency.classify (Email_Sample) -> Urgency_Result
         declare
            Sample    : Models.Email_Sample;
            Valid     : Boolean := False;
            Urg_Shld  : constant Boolean := Caller.Shielded;
            Model_Key : constant String :=
              (if State.Ext_Name_Len > 0 then State.Ext_Name (1 .. State.Ext_Name_Len)
               else "*");
            Rec_Found : Boolean;
            Rec_Idx   : Ad.Adapter_Index;
            Fields    : Ad.Field_Binding_Array := [others => (others => <>)];
            Run_Ok    : Boolean;
            Var_Idx   : Positive;
            Conf, Rows_S, Vocab_S, Ms_S : Natural;
            Err_Buf   : String (1 .. 160);
            Err_Len   : Natural;
            Enc_Ok    : Boolean := False;
         begin
            Codec.Decode_Email_Sample
              (State.IPC_Bindings, State.View_Snap, Request.Object_Arg, Sample, Valid);
            if not Valid then
               Reply := CCL.IPC.Wire.Invalid_Request_Reply
                 ("invalid Email_Sample or Email_Address");
               return;
            end if;
            Ad.Resolve_Adapter
              (State.Adapters, Ad.Slot_Urgency_Contract, Model_Key, Rec_Found, Rec_Idx);
            if not Rec_Found then
               Reply := CCL.IPC.Wire.Invalid_Request_Reply
                 ("no Model_Adapter recipe for email-urgency@1");
               return;
            end if;
            declare
               From_S : constant String :=
                 Sample.Sender.Local (1 .. Sample.Sender.Local_Len) & "@" &
                 Sample.Sender.Domain (1 .. Sample.Sender.Domain_Len);
            begin
               Fields (1) := Ad.Make_Field ("sender", From_S);
               Fields (2) := Ad.Make_Field ("subject", Sample.Subject (1 .. Sample.Subject_Len));
               Fields (3) := Ad.Make_Field ("body", Sample.Body_Text (1 .. Sample.Body_Len));
            end;
            Run_Constrained_Enum_Recipe
              (State.all, State.Adapters.Items (Rec_Idx), Fields, 3,
               Urg_Shld, False, Caller,
               Run_Ok, Var_Idx, Conf, Rows_S, Vocab_S, Ms_S, Err_Buf, Err_Len);
            if not Run_Ok then
               Reply := CCL.IPC.Wire.Invalid_Request_Reply (Err_Buf (1 .. Err_Len));
               return;
            end if;
            declare
               Rec    : Ad.Adapter_Recipe renames State.Adapters.Items (Rec_Idx);
               Hint_S : constant String := Rec.Model_Hint (1 .. Rec.Model_Hint_Len);
            begin
               Codec.Encode_Urgency_Result
                 (State.IPC_Bindings, Var_Idx, Conf, Ad.LLM_Adapted,
                  (if State.Ext_Name_Len > 0
                   then State.Ext_Name (1 .. State.Ext_Name_Len)
                   else "gguf.local"),
                  Hint_S, Rows_S, Vocab_S, Ms_S, Natural (Caller.Domain), Urg_Shld,
                  State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Urgency_Result_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Urgency_Result failed");
               end if;
            end;
         end;

      elsif Role = State.Role_Summarize and then Ordinal = 1 then
         --  com.cubit-os.model.text-summarizer.summarize (Text 512) -> Text_Result
         declare
            Model_Key : constant String :=
              (if State.Summ_Backend = Text_Cloud_Llm then "cloud.llm-flagship"
               elsif State.Ext_Name_Len > 0 then State.Ext_Name (1 .. State.Ext_Name_Len)
               else "*");
            Rec_Found : Boolean;
            Rec_Idx   : Ad.Adapter_Index;
            Fields    : Ad.Field_Binding_Array := [others => (others => <>)];
            Rendered  : String (1 .. Ad.Max_Rendered_Len);
            Rend_Len  : Natural := 0;
            Enc_Ok    : Boolean := False;

            procedure Reply_Summ
              (Ok_B   : Boolean;
               Hint_S : String;
               Toks   : Natural;
               Ms     : Natural;
               Zeroed : Boolean;
               Txt    : String;
               Det    : String)
            is
            begin
               Codec.Encode_Text_Result
                 (State.IPC_Bindings, Ok_B, Ad.LLM_Adapted, Hint_S,
                  Toks, Ms, Zeroed, Txt, Det, State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Text_Result_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Text_Result failed");
               end if;
            end Reply_Summ;
         begin
            Ad.Resolve_Adapter
              (State.Adapters, Cat.Slot_Summarize_Contract, Model_Key, Rec_Found, Rec_Idx);
            if not Rec_Found then
               Reply_Summ (False, "", 0, 0, False, "", "no Model_Adapter recipe");
               return;
            end if;
            Fields (1) := Ad.Make_Field ("text", Arg_Text);
            declare
               Rec    : Ad.Adapter_Recipe renames State.Adapters.Items (Rec_Idx);
               Sys_S  : constant String := Rec.System_Prompt (1 .. Rec.System_Len);
               Hint_S : constant String := Rec.Model_Hint (1 .. Rec.Model_Hint_Len);
            begin
               Ad.Render_Template (Rec, Fields, 1, Rendered, Rend_Len);
               if State.Summ_Backend = Text_Cloud_Llm then
                  declare
                     Cloud_Prov : constant P.Provider_Spec :=
                       (Active            => True,
                        Id                => 9,
                        Loc               => P.Remote_Cloud,
                        Input_Key         => Rec.Input_Key,
                        Output_Key        => Rec.Output_Key,
                        Channel           => Rec.Channel,
                        Ram_MiB           => 0,
                        Est_Cost_Nano_Usd => 10_000,
                        Artifact_Digest   => Models.Zero_Digest);
                     Verd : constant P.Admission_Verdict :=
                       P.Admit_Invocation
                         (Caller, Rec.Input_Key, Rec.Output_Key, Cloud_Prov, False);
                  begin
                     if Verd /= P.Admitted then
                        B.Record_Policy_Denial (State.Broker);
                        Reply_Summ (False, Hint_S, 0, 0, False, "",
                                    P.Admission_Verdict'Image (Verd));
                        return;
                     end if;
                     if not Startup.Llm.Present then
                        Reply_Summ (False, Hint_S, 0, 0, False, "", "llm_svc=not_running");
                        return;
                     end if;
                     declare
                        Ex : Llm_Client.Exchange_Result;
                     begin
                        Llm_Client.Ask_And_Stream
                          (Endpoint     => Startup.Llm.Value,
                           Model_Name   => "claude-sonnet-4-6",
                           System_Text  => Sys_S,
                           User_Prompt  => Rendered (1 .. Rend_Len),
                           Max_Tokens   => Rec.Max_Output_Tokens,
                           Cost_Ceiling => Caller.Cost_Ceiling,
                           Result       => Ex);
                        if Ex.Status = Llm_Client.Exchange_Ok then
                           Reply_Summ (True, Hint_S, Ex.Output_Tokens, 1, False,
                                       Ex.Text (1 .. Ex.Text_Len), "cloud.llm-flagship");
                        else
                           Reply_Summ (False, Hint_S, 0, 0, False, "",
                                       Ex.Detail (1 .. Ex.Detail_Len));
                        end if;
                     end;
                     return;
                  end;
               end if;

               declare
                  Is_Shld    : constant Boolean := (State.Summ_Backend = Text_Ext_GGUF_Shielded);
                  Local_Prov : constant P.Provider_Spec :=
                    (Active            => True,
                     Id                => 8,
                     Loc               => (if Is_Shld then P.Local_Shielded else P.Local_Standard),
                     Input_Key         => Rec.Input_Key,
                     Output_Key        => Rec.Output_Key,
                     Channel           => Rec.Channel,
                     Ram_MiB           => Ext_GGUF_Ram_MiB (State.all),
                     Est_Cost_Nano_Usd => 0,
                     Artifact_Digest   => Models.Zero_Digest);
                  Local_Verd : constant P.Admission_Verdict :=
                    P.Admit_Invocation (Caller, Rec.Input_Key, Rec.Output_Key, Local_Prov, False);
               begin
                  if Local_Verd /= P.Admitted then
                     B.Record_Policy_Denial (State.Broker);
                     Reply_Summ (False, Hint_S, 0, 0, False, "",
                                 P.Admission_Verdict'Image (Local_Verd));
                     return;
                  end if;
               end;

               if not State.Ext_Loaded then
                  Reply_Summ (False, Hint_S, 0, 0, False, "", "no external GGUF loaded");
                  return;
               end if;
               declare
                  Out_Text : String (1 .. 360);
                  Out_Len, Toks, Ms : Natural;
                  Is_Shld  : constant Boolean :=
                    (State.Summ_Backend = Text_Ext_GGUF_Shielded) or else Caller.Shielded;
               begin
                  Run_Ext_Generate
                    (State.all, State.Caller_Domain, Sys_S, Rendered (1 .. Rend_Len),
                     Rec.Max_Output_Tokens, Is_Shld, Toks, Ms, Out_Text, Out_Len);
                  CuBit.Log.Info
                    ("models: summary[" & Trim_Img (Toks) & "tok/" & Trim_Img (Ms) & "ms]: " &
                     Out_Text (1 .. Out_Len));
                  Reply_Summ (True, Hint_S, Toks, Ms, Is_Shld, Out_Text (1 .. Out_Len), "ok");
               end;
            end;
         end;

      elsif Role = State.Role_Generate and then Ordinal = 1 then
         --  com.cubit-os.model.generate.generate (Generate_Request) -> Text_Result
         declare
            Loc        : P.Locality := P.Local_Standard;
            Prompt_Buf : String (1 .. 384);
            Prompt_Len : Natural := 0;
            Valid      : Boolean := False;
            Enc_Ok     : Boolean := False;

            procedure Reply_Gen
              (Ok_B   : Boolean;
               Toks   : Natural;
               Ms     : Natural;
               Zeroed : Boolean;
               Txt    : String;
               Det    : String)
            is
            begin
               Codec.Encode_Text_Result
                 (State.IPC_Bindings, Ok_B, Ad.LLM_Adapted, "direct",
                  Toks, Ms, Zeroed, Txt, Det, State.Reply_Img, Enc_Ok);
               if Enc_Ok then
                  Reply := CCL.IPC.Wire.Ok_Object_Reply
                    (State.Reply_Img, CCL.Objects.Identity (State.IPC_Bindings.Text_Result_Bind));
               else
                  Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Text_Result failed");
               end if;
            end Reply_Gen;
         begin
            Codec.Decode_Generate_Request
              (State.IPC_Bindings, State.View_Snap, Request.Object_Arg,
               Loc, Prompt_Buf, Prompt_Len, Valid);
            if not Valid then
               Reply := CCL.IPC.Wire.Invalid_Request_Reply ("invalid Generate_Request");
               return;
            end if;

            declare
               Raw_Prompt : constant String :=
                 (if Prompt_Len > 0 then Prompt_Buf (1 .. Prompt_Len) else "Hello");
            begin
               if Loc in P.Remote_Cloud | P.Remote_LAN then
                  declare
                     Cloud_Prov : constant P.Provider_Spec :=
                       (Active            => True,
                        Id                => 9,
                        Loc               => Loc,
                        Input_Key         => Models.Agent_Prompt_Key,
                        Output_Key        => Models.Agent_Stream_Key,
                        Channel           => P.Open_Text,
                        Ram_MiB           => 0,
                        Est_Cost_Nano_Usd => 10_000,
                        Artifact_Digest   => Models.Zero_Digest);
                     Verd : constant P.Admission_Verdict :=
                       P.Admit_Invocation
                         (Caller, Models.Agent_Prompt_Key, Models.Agent_Stream_Key,
                          Cloud_Prov, For_Agent_Tool => False);
                  begin
                     if Verd /= P.Admitted then
                        B.Record_Policy_Denial (State.Broker);
                        Reply_Gen (False, 0, 0, False, "", P.Admission_Verdict'Image (Verd));
                        return;
                     end if;
                     if not Startup.Llm.Present then
                        Reply_Gen (False, 0, 0, False, "", "llm_svc=not_running");
                        return;
                     end if;
                     declare
                        Ex : Llm_Client.Exchange_Result;
                     begin
                        Llm_Client.Ask_And_Stream
                          (Endpoint     => Startup.Llm.Value,
                           Model_Name   => "claude-sonnet-4-6",
                           System_Text  => "Answer concisely in one sentence.",
                           User_Prompt  => Raw_Prompt,
                           Max_Tokens   => 64,
                           Cost_Ceiling => Caller.Cost_Ceiling,
                           Result       => Ex);
                        if Ex.Status = Llm_Client.Exchange_Ok then
                           Reply_Gen (True, Ex.Output_Tokens, 1, False,
                                      Ex.Text (1 .. Ex.Text_Len), "cloud.llm-flagship");
                        else
                           Reply_Gen (False, 0, 0, False, "", Ex.Detail (1 .. Ex.Detail_Len));
                        end if;
                     end;
                     return;
                  end;
               end if;

               declare
                  Local_Prov : constant P.Provider_Spec :=
                    (Active            => True,
                     Id                => 8,
                     Loc               => Loc,
                     Input_Key         => Models.Agent_Prompt_Key,
                     Output_Key        => Models.Agent_Stream_Key,
                     Channel           => P.Open_Text,
                     Ram_MiB           => Ext_GGUF_Ram_MiB (State.all),
                     Est_Cost_Nano_Usd => 0,
                     Artifact_Digest   => Models.Zero_Digest);
                  Local_Verd : constant P.Admission_Verdict :=
                    P.Admit_Invocation
                      (Caller, Models.Agent_Prompt_Key, Models.Agent_Stream_Key,
                       Local_Prov, For_Agent_Tool => False);
               begin
                  if Local_Verd /= P.Admitted then
                     B.Record_Policy_Denial (State.Broker);
                     Reply_Gen (False, 0, 0, False, "", P.Admission_Verdict'Image (Local_Verd));
                     return;
                  end if;
               end;

               if not State.Ext_Loaded then
                  Reply_Gen (False, 0, 0, False, "", "no external GGUF loaded");
                  return;
               end if;

               declare
                  Out_Text : String (1 .. 360);
                  Out_Len, Toks, Ms : Natural;
                  Is_Shld  : constant Boolean := (Loc = P.Local_Shielded) or else Caller.Shielded;
               begin
                  Run_Ext_Generate
                    (State.all, State.Caller_Domain, "Answer concisely in one sentence.",
                     Raw_Prompt, 24, Is_Shld, Toks, Ms, Out_Text, Out_Len);
                  CuBit.Log.Info
                    ("models: gen[" & Trim_Img (Toks) & "tok/" & Trim_Img (Ms) & "ms]: " &
                     Out_Text (1 .. Out_Len));
                  Reply_Gen (True, Toks, Ms, Is_Shld, Out_Text (1 .. Out_Len), "ok");
               end;
            end;
         end;

      else
         Reply := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
   end Execute_Op;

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

   procedure Answer_Stream_Current
     (From  : Process_ID;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0;
      W1    : Unsigned_64 := 0;
      W2    : Unsigned_64 := 0;
      W3    : Unsigned_64 := 0)
   is
      Msg : constant Message :=
        (tag          => (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [W0, W1, W2, W3],
         senderDomain => <>);
      Ignore : Boolean;
   begin
      Ignore := HIPC.Answer_Current (From, Msg);
      pragma Unreferenced (Ignore);
   end Answer_Stream_Current;

   procedure Answer_Stream_Saved
     (Rep   : H.Reply;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0;
      W1    : Unsigned_64 := 0;
      W2    : Unsigned_64 := 0;
      W3    : Unsigned_64 := 0)
   is
      Msg : constant Message :=
        (tag          => (label => Label, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [W0, W1, W2, W3],
         senderDomain => <>);
      Ignore : Boolean;
   begin
      Ignore := HIPC.Answer (Rep, Msg);
      pragma Unreferenced (Ignore);
   end Answer_Stream_Saved;

   function Stream_Flags (J : AW.Job_State) return Unsigned_64 is
     ((if J.Zeroized then MC.Stream_Flag_Zeroized else 0)
      or (if J.Is_Cloud then MC.Stream_Flag_Cloud else 0));

   procedure Scrub_Window (Base : System.Address; Bytes : Natural) is
      N : constant Natural := Natural'Min (Bytes, MC.Stream_Window_Bytes);
   begin
      if System."/=" (Base, System.Null_Address) and then N > 0 then
         declare
            Buf : array (0 .. N - 1) of Unsigned_8 with Import, Address => Base;
         begin
            for I in Buf'Range loop
               Buf (I) := 0;
            end loop;
         end;
      end if;
   end Scrub_Window;

   procedure Write_Window_Text (Base : System.Address; Max_Bytes : Natural; S : String) is
      N : constant Natural := Natural'Min (S'Length, Max_Bytes);
   begin
      if System."/=" (Base, System.Null_Address) and then N > 0 then
         declare
            Buf : array (0 .. N - 1) of Unsigned_8 with Import, Address => Base;
         begin
            for I in 0 .. N - 1 loop
               Buf (I) := Unsigned_8 (Character'Pos (S (S'First + I)));
            end loop;
         end;
      end if;
   end Write_Window_Text;

   procedure Kick_Async_Job is
      J : AW.Job_State renames Svc.Job.all;
   begin
      if not J.Is_Cloud
        and then Svc.Ext_Sess_Owner /= DI.No_Domain
        and then Svc.Ext_Sess_Owner /= J.Owner_Dom
      then
         if Svc.Ext_Is_Inkling2 then
            I2.Zeroize_Session (Svc.Ext_Ink_Sess.all);
         else
            TC.Zeroize_Session (Svc.Ext_Sess.all);
         end if;
         B.Record_Zeroize (Svc.Broker);
         Svc.Ext_Sess_Owner := DI.No_Domain;
      end if;

      J.Is_Inkling2   := Svc.Ext_Is_Inkling2;
      J.Ext_Model     := Svc.Ext_Model;
      J.Ext_Ink_Model := Svc.Ext_Ink_Model;
      J.Ext_Tok       := Svc.Ext_Tok;
      J.Ext_Sess      := Svc.Ext_Sess;
      J.Ext_Ink_Sess  := Svc.Ext_Ink_Sess;
      J.Llm_Endpoint := (if Startup.Llm.Present then Startup.Llm.Value else H.No_Endpoint);
      AW.Wake (J);
   end Kick_Async_Job;

   procedure Cleanup_Finished_Stream is
      J : AW.Job_State renames Svc.Job.all;
   begin
      if not J.Is_Cloud then
         if J.Zeroized then
            B.Record_Zeroize (Svc.Broker);
            Svc.Ext_Sess_Owner := DI.No_Domain;
         else
            Svc.Ext_Sess_Owner := J.Owner_Dom;
         end if;
      end if;

      J.Ring_Data   := [others => ' '];
      J.User_Prompt := [others => ' '];
      if MO.Valid (J.Window_Mem) then
         if J.Zeroized or else J.Mode_Shielded
           or else J.Stop_Reason in MC.Stop_Cancelled | MC.Stop_Domain_Frozen | MC.Stop_Domain_Revoked
         then
            Scrub_Window (J.Window_Base, J.Window_Bytes);
         end if;
         CuBit.Memory_Loans.Close_Mapped (J.Window_Mem);
      end if;
      J.Window_Base     := System.Null_Address;
      J.Window_Bytes    := 0;
      J.Has_Pull_Waiter := False;
      J.Pull_Reply      := H.No_Reply;
      J.Active          := False;
      J.Kind            := AW.Job_None;
      J.Done_Since_Ms   := 0;
   end Cleanup_Finished_Stream;

   procedure Finalize_Sync_Text_Job is
      J       : AW.Job_State renames Svc.Job.all;
      Toks    : constant Natural := Natural (AW.Tokens_Generated (J));
      Ms      : constant Natural := Natural (AW.Elapsed_Milliseconds (J));
      Raw_Rep : CCL.IPC.Wire.Reply_Envelope;
      Ver_Rep : CCL.IPC.Wire.Reply_Envelope;
      Enc_Ok  : Boolean := False;
      Ok_Msg  : constant Message :=
        (tag          => (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [others => 0],
         senderDomain => <>);
      Ignore  : Boolean;
      pragma Unreferenced (Ignore);
   begin
      if not J.Is_Cloud then
         if J.Zeroized then
            B.Record_Zeroize (Svc.Broker);
            Svc.Ext_Sess_Owner := DI.No_Domain;
         else
            Svc.Ext_Sess_Owner := J.Owner_Dom;
         end if;
      end if;

      if J.Stop_Reason in MC.Stop_Domain_Frozen | MC.Stop_Domain_Revoked then
         Raw_Rep := CCL.IPC.Wire.Access_Denied_Reply ("trust domain frozen or revoked");
      else
         if J.Sync_Succeeded and then not J.Is_Cloud then
            if J.Sync_Role = Svc.Role_Summarize then
               CuBit.Log.Info
                 ("models: summary[" & Trim_Img (Toks) & "tok/" & Trim_Img (Ms) & "ms]: " &
                  J.Sync_Out_Text (1 .. J.Sync_Out_Len));
            else
               CuBit.Log.Info
                 ("models: gen[" & Trim_Img (Toks) & "tok/" & Trim_Img (Ms) & "ms]: " &
                  J.Sync_Out_Text (1 .. J.Sync_Out_Len));
            end if;
         end if;

         Codec.Encode_Text_Result
           (Svc.IPC_Bindings,
            J.Sync_Succeeded,
            Ad.LLM_Adapted,
            J.Adapter_Hint (1 .. J.Adapter_Hint_Len),
            Toks,
            Ms,
            J.Zeroized,
            J.Sync_Out_Text (1 .. J.Sync_Out_Len),
            J.Detail (1 .. J.Detail_Len),
            Svc.Reply_Img,
            Enc_Ok);
         if Enc_Ok then
            Raw_Rep := CCL.IPC.Wire.Ok_Object_Reply
              (Svc.Reply_Img, CCL.Objects.Identity (Svc.IPC_Bindings.Text_Result_Bind));
         else
            Raw_Rep := CCL.IPC.Wire.Invalid_Request_Reply ("encode Text_Result failed");
         end if;
      end if;

      CCL.IPC.Server.Verify_Reply (CCL_Srv.all, J.Sync_Role, J.Sync_Ordinal, Raw_Rep, Ver_Rep);

      if System."/=" (J.Sync_Loan_Base, System.Null_Address) then
         declare
            Rep_View : CCL.IPC.Wire.Reply_Envelope
              with Import, Address => J.Sync_Loan_Base;
         begin
            Rep_View := Ver_Rep;
         end;
      end if;
      if MO.Valid (J.Sync_Loan_Mem) then
         CuBit.Memory_Loans.Close_Mapped (J.Sync_Loan_Mem);
      end if;
      J.Sync_Loan_Base := System.Null_Address;
      Ignore := HIPC.Answer (J.Sync_Reply, Ok_Msg);
      J.Sync_Reply     := H.No_Reply;
      J.User_Prompt    := [others => ' '];
      J.Sync_Out_Text  := [others => ' '];
      J.Active         := False;
      J.Kind           := AW.Job_None;
   end Finalize_Sync_Text_Job;

   procedure Execute_Async_Load_GGUF is
      State     : Service_State renames Svc.all;
      Name_Copy : constant String := State.Load_Req_Name (1 .. State.Load_Req_Len);
      Keep_N    : constant Natural := Natural'Min (Name_Copy'Length, State.Ext_Name'Length);
      St        : GGUF_Loader.Load_Status;
      Comp_Ok   : Boolean := False;
      Tok_Ok    : Boolean := False;
      Enc_Ok    : Boolean := False;

      procedure Set_Load_Err (Msg : String) is
      begin
         Codec.Encode_Load_Result
           (State.IPC_Bindings, False, Name_Copy, 0, "", 0, 0, 0, "",
            False, False, 0, 0, Msg, State.Load_Rep_Img, Enc_Ok);
         if Enc_Ok then
            State.Load_Raw_Reply := CCL.IPC.Wire.Ok_Object_Reply
              (State.Load_Rep_Img, CCL.Objects.Identity (State.IPC_Bindings.Load_Result_Bind));
         else
            State.Load_Raw_Reply := CCL.IPC.Wire.Invalid_Request_Reply (Msg);
         end if;
      end Set_Load_Err;
   begin
      State.Load_Succeeded := False;
      if State.Ext_Model.Ready or else State.Ext_Ink_Model.Ready then
         Models_GPU_Backend.Unload_Model;
         if State.Ext_Is_Inkling2 then
            I2.Destroy_Session (State.Ext_Ink_Sess.all);
            I2.Free_Model (State.Ext_Ink_Model.all);
         else
            TC.Destroy_Session (State.Ext_Sess.all);
            TC.Free_Model (State.Ext_Model.all);
         end if;
         Tok.Free (State.Ext_Tok.all);
         GGUF_Loader.Release (State.Ext_GGUF);
         State.Ext_Is_Inkling2 := False;
      end if;

      CuBit.Log.Info ("models: loading external GGUF '" & Name_Copy & "'");
      GGUF_Loader.Load_From_FS (Name_Copy, 0, State.Ext_GGUF, St);
      if St /= GGUF_Loader.Load_Ok then
         Set_Load_Err ("load-gguf failed: " & GGUF_Loader.Load_Status'Image (St));
         return;
      end if;

      declare
         Pin_St : constant Cat.Pin_Check_Result :=
           Cat.Verify_GGUF_Pin (Name_Copy, State.Ext_GGUF.Digest);
         Is_Ink : constant Boolean :=
           G.Arch_Equals (State.Ext_GGUF.Parsed.all, "inkling2_loop")
           or else G.Arch_Equals (State.Ext_GGUF.Parsed.all, "inkling2");
      begin
         if Pin_St = Cat.Pin_Mismatch then
            GGUF_Loader.Release (State.Ext_GGUF);
            Set_Load_Err ("catalog sha256 pin mismatch");
            return;
         end if;

         if Is_Ink then
            I2.Compile
              (Weights_Addr => State.Ext_GGUF.RO_Address,
               Weights_Len  => State.Ext_GGUF.Byte_Len,
               Parsed       => State.Ext_GGUF.Parsed.all,
               Max_Ctx      => 1024,
               Model        => State.Ext_Ink_Model.all,
               Ok           => Comp_Ok);
         else
            TC.Compile
              (Weights_Addr => State.Ext_GGUF.RO_Address,
               Weights_Len  => State.Ext_GGUF.Byte_Len,
               Parsed       => State.Ext_GGUF.Parsed.all,
               Max_Ctx      => 2048,
               Model        => State.Ext_Model.all,
               Ok           => Comp_Ok);
         end if;
         if not Comp_Ok then
            GGUF_Loader.Release (State.Ext_GGUF);
            Set_Load_Err ("transformer compile failed");
            return;
         end if;

         declare
            RO_Data : Models.Byte_Array (0 .. State.Ext_GGUF.Byte_Len - 1)
              with Import, Address => State.Ext_GGUF.RO_Address;
         begin
            Tok.Load (State.Ext_Tok.all, RO_Data, State.Ext_GGUF.Parsed.all, Tok_Ok);
         end;
         if not Tok_Ok then
            if Is_Ink then
               I2.Free_Model (State.Ext_Ink_Model.all);
            else
               TC.Free_Model (State.Ext_Model.all);
            end if;
            GGUF_Loader.Release (State.Ext_GGUF);
            Set_Load_Err ("BPE tokenizer load failed");
            return;
         end if;

         if Is_Ink then
            I2.Create_Session
              (State.Ext_Ink_Model.all, State.Ext_Ink_Sess.all,
               Cubit_MatVec_Pool.Run_Parallel'Access);
         else
            TC.Create_Session
              (State.Ext_Model.all, State.Ext_Sess.all,
               Cubit_MatVec_Pool.Dispatch'Access);
         end if;
         State.Ext_Is_Inkling2 := Is_Ink;
         State.Ext_Name := [others => ' '];
         if Keep_N > 0 then
            State.Ext_Name (1 .. Keep_N) :=
              Name_Copy (Name_Copy'First .. Name_Copy'First + Keep_N - 1);
         end if;
         State.Ext_Name_Len   := Keep_N;
         State.Load_Succeeded := True;

         declare
            Arch    : constant String :=
              State.Ext_GGUF.Parsed.Meta.Arch (1 .. State.Ext_GGUF.Parsed.Meta.Arch_Len);
            Sha_S   : constant String := GGUF_Loader.Digest_Prefix_Hex (State.Ext_GGUF.Digest);
            Pin_Ok  : constant Boolean := (Pin_St = Cat.Pin_Verified);
            GPU_Up  : Boolean := False;
            R_Layer : constant Natural :=
              (if Is_Ink then State.Ext_Ink_Model.N_Slots else State.Ext_Model.N_Layers);
            R_Dim   : constant Natural :=
              (if Is_Ink then State.Ext_Ink_Model.Dim else State.Ext_Model.Dim);
            R_Vocab : constant Natural :=
              (if Is_Ink then State.Ext_Ink_Model.Vocab_Unpadded else State.Ext_Model.Vocab_Size);
         begin
            if Is_Ink then
               Models_GPU_Backend.Upload_Inkling2 (State.Ext_Ink_Model.all, GPU_Up);
            else
               Models_GPU_Backend.Upload_Model (State.Ext_Model.all, GPU_Up);
            end if;
            CuBit.Log.Info
              ("models: loaded " & State.Ext_Name (1 .. State.Ext_Name_Len) &
               " bytes=" & Models.Byte_Offset'Image (State.Ext_GGUF.Byte_Len) &
               " sha256=" & Sha_S &
               " pin=" & (if Pin_Ok then "verified" else "uncataloged") &
               " ro=true threads=" & Trim_Img (Cubit_MatVec_Pool.Thread_Count) &
               " gpu=" & (if GPU_Up then Models_GPU_Backend.Backend_Tag else "cpu") &
               " ms=" & Trim_Img (Natural (State.Ext_GGUF.Elapsed_Ms)));
            Codec.Encode_Load_Result
              (State.IPC_Bindings, True, State.Ext_Name (1 .. State.Ext_Name_Len),
               State.Ext_GGUF.Byte_Len, Arch, R_Layer,
               R_Dim, R_Vocab, Sha_S,
               Pin_Ok, True, Cubit_MatVec_Pool.Thread_Count,
               Natural (State.Ext_GGUF.Elapsed_Ms),
               (if GPU_Up then "ok (" & Models_GPU_Backend.Backend_Tag & ")" else "ok"),
               State.Load_Rep_Img, Enc_Ok);
            if Enc_Ok then
               State.Load_Raw_Reply := CCL.IPC.Wire.Ok_Object_Reply
                 (State.Load_Rep_Img, CCL.Objects.Identity (State.IPC_Bindings.Load_Result_Bind));
            else
               State.Load_Raw_Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Load_Result failed");
            end if;
         end;
      end;
   end Execute_Async_Load_GGUF;

   procedure Finalize_Sync_Load_Job is
      J       : AW.Job_State renames Svc.Job.all;
      Ver_Rep : CCL.IPC.Wire.Reply_Envelope;
      Ok_Msg  : constant Message :=
        (tag          => (label => REPLY_OK, length => 0, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [others => 0],
         senderDomain => <>);
      Ignore  : Boolean;
      pragma Unreferenced (Ignore);
   begin
      if Svc.Load_Succeeded then
         Svc.Ext_Loaded   := True;
         Svc.Artifacts_Ok := Svc.Artifacts_Ok + 1;
      end if;
      CCL.IPC.Server.Verify_Reply
        (CCL_Srv.all, J.Sync_Role, J.Sync_Ordinal, Svc.Load_Raw_Reply, Ver_Rep);

      if System."/=" (J.Sync_Loan_Base, System.Null_Address) then
         declare
            Rep_View : CCL.IPC.Wire.Reply_Envelope
              with Import, Address => J.Sync_Loan_Base;
         begin
            Rep_View := Ver_Rep;
         end;
      end if;
      if MO.Valid (J.Sync_Loan_Mem) then
         CuBit.Memory_Loans.Close_Mapped (J.Sync_Loan_Mem);
      end if;
      J.Sync_Loan_Base := System.Null_Address;
      Ignore := HIPC.Answer (J.Sync_Reply, Ok_Msg);
      J.Sync_Reply     := H.No_Reply;
      J.Active         := False;
      J.Kind           := AW.Job_None;
   end Finalize_Sync_Load_Job;

   procedure Try_Start_Sync_Load_Op
     (Role       : CCL.IPC.Role_Index;
      Ordinal    : CCL.IPC.Op_Ordinal;
      From       : Process_ID;
      Sender_Dom : DI.Domain_Identity;
      Request    : CCL.IPC.Wire.Request_Envelope;
      Loan_Mem   : in out MO.Memory;
      Loan_Base  : System.Address;
      Deferred   : out Boolean;
      Sync_Reply : out CCL.IPC.Wire.Reply_Envelope)
   is
      Dom_Ok : Boolean := False;
      Caller : P.Caller_Envelope := Restrictive_Default_Envelope;
      Enc_Ok : Boolean := False;
      Arg_S  : constant String :=
        (if Request.Text_Length > 0
         then Request.Text_Arg (1 .. Natural (Request.Text_Length))
         else "");

      procedure Reply_Load_Err (Msg : String) is
      begin
         Codec.Encode_Load_Result
           (Svc.IPC_Bindings, False, Arg_S, 0, "", 0, 0, 0, "",
            False, False, 0, 0, Msg, Svc.Reply_Img, Enc_Ok);
         if Enc_Ok then
            Sync_Reply := CCL.IPC.Wire.Ok_Object_Reply
              (Svc.Reply_Img, CCL.Objects.Identity (Svc.IPC_Bindings.Load_Result_Bind));
         else
            Sync_Reply := CCL.IPC.Wire.Invalid_Request_Reply (Msg);
         end if;
      end Reply_Load_Err;
   begin
      Deferred   := False;
      Sync_Reply := CCL.IPC.Wire.Unsupported_Op_Reply;

      Admit_Caller_Envelope (Svc.all, Sender_Dom, Dom_Ok, Caller);
      if not Dom_Ok then
         B.Record_Policy_Denial (Svc.Broker);
         Sync_Reply := CCL.IPC.Wire.Access_Denied_Reply ("trust domain not admitted or frozen");
         return;
      end if;

      if Svc.Job.Active then
         Reply_Load_Err ("cannot reload GGUF while worker is active");
         return;
      end if;

      declare
         Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
         J     : AW.Job_State renames Svc.Job.all;
      begin
         if not Saved.Saved then
            Reply_Load_Err ("cannot save IPC reply for async load");
            return;
         end if;
         Svc.Ext_Loaded     := False;
         Svc.Ext_Sess_Owner := DI.No_Domain;
         Svc.Load_Succeeded := False;
         AW.Copy_Bounded (Svc.Load_Req_Name, Svc.Load_Req_Len, Arg_S);
         J.Kind           := AW.Job_Sync_Load_GGUF;
         J.Stream_Id      := 0;
         J.Owner_PID      := From;
         J.Owner_Dom      := Sender_Dom;
         J.Caller_Env     := Caller;
         J.Sync_Role      := Role;
         J.Sync_Ordinal   := Ordinal;
         J.Sync_Reply     := Saved.Handle;
         J.Sync_Loan_Mem  := Loan_Mem;
         J.Sync_Loan_Base := Loan_Base;
         Loan_Mem         := MO.No_Memory;
         Kick_Async_Job;
         Deferred := True;
      end;
   end Try_Start_Sync_Load_Op;

   procedure Service_Pending_Replies is
      J : AW.Job_State renames Svc.Job.all;
   begin
      if not J.Active then
         return;
      end if;

      case J.Kind is
         when AW.Job_None =>
            J.Active := False;

         when AW.Job_Sync_Load_GGUF =>
            if AW.Current_State (J) = AW.Worker_Done then
               Finalize_Sync_Load_Job;
            end if;

         when AW.Job_Sync_Local_Gen | AW.Job_Sync_Cloud_Gen =>
            if AW.Current_State (J) = AW.Worker_Done then
               Finalize_Sync_Text_Job;
            end if;

         when AW.Job_Stream_Local | AW.Job_Stream_Cloud =>
            declare
               W_St    : constant Unsigned_32 := AW.Current_State (J);
               Aborted : constant Boolean     := AW.Abort_Pending (J);
               Avail   : constant Unsigned_32 := AW.Ring_Available (J);
               Toks    : constant Unsigned_64 := AW.Tokens_Generated (J);
               Ms      : constant Unsigned_64 := AW.Elapsed_Milliseconds (J);
            begin
               if J.Has_Pull_Waiter then
                  if Avail > 0 and then not Aborted then
                     declare
                        Count : Natural := 0;
                        Rep   : constant H.Reply := J.Pull_Reply;
                     begin
                        AW.Pop_Ring_Into_Window (J, Count);
                        J.Has_Pull_Waiter := False;
                        J.Pull_Reply      := H.No_Reply;
                        Answer_Stream_Saved
                          (Rep, MC.MODELS_STREAM_REPLY_CHUNK,
                           Unsigned_64 (Count), Toks, Ms,
                           (if J.Is_Cloud then MC.Stream_Flag_Cloud else 0));
                     end;
                  elsif W_St = AW.Worker_Done then
                     declare
                        Rep    : constant H.Reply := J.Pull_Reply;
                        Reason : constant Unsigned_64 :=
                          Unsigned_64 (MC.Stream_Stop_Reason'Enum_Rep (J.Stop_Reason));
                        Flags  : constant Unsigned_64 := Stream_Flags (J);
                     begin
                        if J.Stop_Reason in MC.Stop_Completed | MC.Stop_Max_Tokens
                          and then not J.Is_Cloud
                        then
                           CuBit.Log.Info
                             ("models: stream[" & Trim_Img (Natural (Toks)) & "tok/" &
                              Trim_Img (Natural (Ms)) & "ms] stop=" &
                              MC.Stop_Reason_Name (J.Stop_Reason));
                        end if;
                        Cleanup_Finished_Stream;
                        Answer_Stream_Saved
                          (Rep, MC.MODELS_STREAM_REPLY_DONE, Reason, Toks, Ms, Flags);
                     end;
                  end if;
               elsif W_St = AW.Worker_Done then
                  declare
                     Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                  begin
                     if J.Done_Since_Ms = 0 then
                        J.Done_Since_Ms := Now_Ms;
                     elsif Now_Ms - J.Done_Since_Ms > 15_000 then
                        Cleanup_Finished_Stream;
                     end if;
                  end;
               end if;
            end;
      end case;
   end Service_Pending_Replies;

   procedure Try_Start_Sync_Text_Op
     (Role       : CCL.IPC.Role_Index;
      Ordinal    : CCL.IPC.Op_Ordinal;
      From       : Process_ID;
      Sender_Dom : DI.Domain_Identity;
      Request    : CCL.IPC.Wire.Request_Envelope;
      Loan_Mem   : in out MO.Memory;
      Loan_Base  : System.Address;
      Deferred   : out Boolean;
      Sync_Reply : out CCL.IPC.Wire.Reply_Envelope)
   is
      Dom_Ok : Boolean := False;
      Caller : P.Caller_Envelope := Restrictive_Default_Envelope;
      Enc_Ok : Boolean := False;

      procedure Reply_Text_Err (Hint_S, Det : String) is
      begin
         Codec.Encode_Text_Result
           (Svc.IPC_Bindings, False, Ad.LLM_Adapted, Hint_S,
            0, 0, False, "", Det, Svc.Reply_Img, Enc_Ok);
         if Enc_Ok then
            Sync_Reply := CCL.IPC.Wire.Ok_Object_Reply
              (Svc.Reply_Img, CCL.Objects.Identity (Svc.IPC_Bindings.Text_Result_Bind));
         else
            Sync_Reply := CCL.IPC.Wire.Invalid_Request_Reply ("encode Text_Result failed");
         end if;
      end Reply_Text_Err;

      procedure Launch_Job
        (Is_Cloud_J : Boolean;
         Is_Shld_J  : Boolean;
         Hint_S     : String;
         Sys_S      : String;
         User_S     : String;
         Max_Tok    : Positive)
      is
         Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
         J     : AW.Job_State renames Svc.Job.all;
      begin
         if not Saved.Saved then
            Reply_Text_Err (Hint_S, "cannot save IPC reply");
            return;
         end if;
         J.Kind          := (if Is_Cloud_J then AW.Job_Sync_Cloud_Gen else AW.Job_Sync_Local_Gen);
         J.Stream_Id     := 0;
         J.Owner_PID     := From;
         J.Owner_Dom     := Sender_Dom;
         J.Caller_Env    := Caller;
         J.Mode_Shielded := Is_Shld_J;
         J.Is_Cloud      := Is_Cloud_J;
         J.Max_New       := Max_Tok;
         AW.Copy_Bounded (J.Adapter_Hint, J.Adapter_Hint_Len, Hint_S);
         AW.Copy_Bounded (J.Sys_Prompt, J.Sys_Len, Sys_S);
         AW.Copy_Bounded (J.User_Prompt, J.User_Len, User_S);
         J.Sync_Role      := Role;
         J.Sync_Ordinal   := Ordinal;
         J.Sync_Reply     := Saved.Handle;
         J.Sync_Loan_Mem  := Loan_Mem;
         J.Sync_Loan_Base := Loan_Base;
         Loan_Mem         := MO.No_Memory;
         Kick_Async_Job;
         Deferred := True;
      end Launch_Job;
   begin
      Deferred   := False;
      Sync_Reply := CCL.IPC.Wire.Unsupported_Op_Reply;

      Admit_Caller_Envelope (Svc.all, Sender_Dom, Dom_Ok, Caller);
      if not Dom_Ok then
         B.Record_Policy_Denial (Svc.Broker);
         Sync_Reply := CCL.IPC.Wire.Access_Denied_Reply ("trust domain not admitted or frozen");
         return;
      end if;

      if Svc.Job.Active then
         Reply_Text_Err ("direct", "generation busy");
         return;
      end if;

      if Role = Svc.Role_Summarize then
         declare
            Arg_Text  : constant String :=
              (if Request.Text_Length > 0
               then Request.Text_Arg (1 .. Natural (Request.Text_Length))
               else "");
            Model_Key : constant String :=
              (if Svc.Summ_Backend = Text_Cloud_Llm then "cloud.llm-flagship"
               elsif Svc.Ext_Name_Len > 0 then Svc.Ext_Name (1 .. Svc.Ext_Name_Len)
               else "*");
            Rec_Found : Boolean;
            Rec_Idx   : Ad.Adapter_Index;
            Fields    : Ad.Field_Binding_Array := [others => (others => <>)];
            Rendered  : String (1 .. Ad.Max_Rendered_Len);
            Rend_Len  : Natural := 0;
         begin
            Ad.Resolve_Adapter
              (Svc.Adapters, Cat.Slot_Summarize_Contract, Model_Key, Rec_Found, Rec_Idx);
            if not Rec_Found then
               Reply_Text_Err ("", "no Model_Adapter recipe");
               return;
            end if;
            Fields (1) := Ad.Make_Field ("text", Arg_Text);
            declare
               Rec    : Ad.Adapter_Recipe renames Svc.Adapters.Items (Rec_Idx);
               Sys_S  : constant String := Rec.System_Prompt (1 .. Rec.System_Len);
               Hint_S : constant String := Rec.Model_Hint (1 .. Rec.Model_Hint_Len);
            begin
               Ad.Render_Template (Rec, Fields, 1, Rendered, Rend_Len);
               if Svc.Summ_Backend = Text_Cloud_Llm then
                  declare
                     Cloud_Prov : constant P.Provider_Spec :=
                       (Active            => True,
                        Id                => 9,
                        Loc               => P.Remote_Cloud,
                        Input_Key         => Rec.Input_Key,
                        Output_Key        => Rec.Output_Key,
                        Channel           => Rec.Channel,
                        Ram_MiB           => 0,
                        Est_Cost_Nano_Usd => 10_000,
                        Artifact_Digest   => Models.Zero_Digest);
                     Verd : constant P.Admission_Verdict :=
                       P.Admit_Invocation (Caller, Rec.Input_Key, Rec.Output_Key, Cloud_Prov, False);
                  begin
                     if Verd /= P.Admitted then
                        B.Record_Policy_Denial (Svc.Broker);
                        Reply_Text_Err (Hint_S, P.Admission_Verdict'Image (Verd));
                        return;
                     end if;
                     if not Startup.Llm.Present then
                        Reply_Text_Err (Hint_S, "llm_svc=not_running");
                        return;
                     end if;
                     Launch_Job (True, False, Hint_S, Sys_S, Rendered (1 .. Rend_Len), Rec.Max_Output_Tokens);
                     return;
                  end;
               end if;

               declare
                  Is_Shld    : constant Boolean := (Svc.Summ_Backend = Text_Ext_GGUF_Shielded);
                  Local_Prov : constant P.Provider_Spec :=
                    (Active            => True,
                     Id                => 8,
                     Loc               => (if Is_Shld then P.Local_Shielded else P.Local_Standard),
                     Input_Key         => Rec.Input_Key,
                     Output_Key        => Rec.Output_Key,
                     Channel           => Rec.Channel,
                     Ram_MiB           => Ext_GGUF_Ram_MiB (Svc.all),
                     Est_Cost_Nano_Usd => 0,
                     Artifact_Digest   => Models.Zero_Digest);
                  Local_Verd : constant P.Admission_Verdict :=
                    P.Admit_Invocation (Caller, Rec.Input_Key, Rec.Output_Key, Local_Prov, False);
               begin
                  if Local_Verd /= P.Admitted then
                     B.Record_Policy_Denial (Svc.Broker);
                     Reply_Text_Err (Hint_S, P.Admission_Verdict'Image (Local_Verd));
                     return;
                  end if;
                  if not Svc.Ext_Loaded then
                     Reply_Text_Err (Hint_S, "no external GGUF loaded");
                     return;
                  end if;
                  Launch_Job
                    (False, Is_Shld or else Caller.Shielded, Hint_S,
                     Sys_S, Rendered (1 .. Rend_Len), Rec.Max_Output_Tokens);
                  return;
               end;
            end;
         end;

      elsif Role = Svc.Role_Generate then
         declare
            Loc        : P.Locality := P.Local_Standard;
            Prompt_Buf : String (1 .. 384);
            Prompt_Len : Natural := 0;
            Valid      : Boolean := False;
         begin
            Codec.Decode_Generate_Request
              (Svc.IPC_Bindings, Svc.View_Snap, Request.Object_Arg,
               Loc, Prompt_Buf, Prompt_Len, Valid);
            if not Valid then
               Sync_Reply := CCL.IPC.Wire.Invalid_Request_Reply ("invalid Generate_Request");
               return;
            end if;
            declare
               Raw_Prompt : constant String :=
                 (if Prompt_Len > 0 then Prompt_Buf (1 .. Prompt_Len) else "Hello");
            begin
               if Loc in P.Remote_Cloud | P.Remote_LAN then
                  declare
                     Cloud_Prov : constant P.Provider_Spec :=
                       (Active            => True,
                        Id                => 9,
                        Loc               => Loc,
                        Input_Key         => Models.Agent_Prompt_Key,
                        Output_Key        => Models.Agent_Stream_Key,
                        Channel           => P.Open_Text,
                        Ram_MiB           => 0,
                        Est_Cost_Nano_Usd => 10_000,
                        Artifact_Digest   => Models.Zero_Digest);
                     Verd : constant P.Admission_Verdict :=
                       P.Admit_Invocation
                         (Caller, Models.Agent_Prompt_Key, Models.Agent_Stream_Key,
                          Cloud_Prov, For_Agent_Tool => False);
                  begin
                     if Verd /= P.Admitted then
                        B.Record_Policy_Denial (Svc.Broker);
                        Reply_Text_Err ("direct", P.Admission_Verdict'Image (Verd));
                        return;
                     end if;
                     if not Startup.Llm.Present then
                        Reply_Text_Err ("direct", "llm_svc=not_running");
                        return;
                     end if;
                     Launch_Job (True, False, "direct", "Answer concisely in one sentence.", Raw_Prompt, 64);
                     return;
                  end;
               end if;

               declare
                  Local_Prov : constant P.Provider_Spec :=
                    (Active            => True,
                     Id                => 8,
                     Loc               => Loc,
                     Input_Key         => Models.Agent_Prompt_Key,
                     Output_Key        => Models.Agent_Stream_Key,
                     Channel           => P.Open_Text,
                     Ram_MiB           => Ext_GGUF_Ram_MiB (Svc.all),
                     Est_Cost_Nano_Usd => 0,
                     Artifact_Digest   => Models.Zero_Digest);
                  Local_Verd : constant P.Admission_Verdict :=
                    P.Admit_Invocation
                      (Caller, Models.Agent_Prompt_Key, Models.Agent_Stream_Key,
                       Local_Prov, For_Agent_Tool => False);
               begin
                  if Local_Verd /= P.Admitted then
                     B.Record_Policy_Denial (Svc.Broker);
                     Reply_Text_Err ("direct", P.Admission_Verdict'Image (Local_Verd));
                     return;
                  end if;
                  if not Svc.Ext_Loaded then
                     Reply_Text_Err ("direct", "no external GGUF loaded");
                     return;
                  end if;
                  Launch_Job
                    (False, (Loc = P.Local_Shielded) or else Caller.Shielded,
                     "direct", "Answer concisely in one sentence.", Raw_Prompt, 24);
                  return;
               end;
            end;
         end;
      end if;
   end Try_Start_Sync_Text_Op;

   procedure Handle_Stream_Start (From : Process_ID; Msg : Message) is
      Badge      : constant Unsigned_64 := Msg.authorityTag;
      Is_Summ    : constant Boolean := (Badge = MC.SUMMARIZE_ROLE_BADGE);
      Is_Gen     : constant Boolean := (Badge = MC.GENERATE_ROLE_BADGE);
      Dom_Ok     : Boolean := False;
      Caller     : P.Caller_Envelope := Restrictive_Default_Envelope;
      Loan_Mem   : MO.Memory := MO.No_Memory;
      Loan_Base  : System.Address := System.Null_Address;
      Mapped     : Unsigned_64 := 0;
      Loan_Ok    : Boolean := False;
      Hdr_Ver    : Unsigned_32 := 0;
      Hdr_Loc    : Unsigned_32 := 1;
      Hdr_Max    : Unsigned_32 := 64;
      Hdr_PLen   : Natural := 0;

      procedure Fail_Start (Reason : MC.Stream_Stop_Reason; Detail : String) is
         DLen : constant Natural := Natural'Min (Detail'Length, 160);
      begin
         if MO.Valid (Loan_Mem) then
            Scrub_Window (Loan_Base, MC.Stream_Window_Bytes);
            Write_Window_Text (Loan_Base, MC.Stream_Window_Bytes, Detail);
            CuBit.Memory_Loans.Close_Mapped (Loan_Mem);
         end if;
         Answer_Stream_Current
           (From, MC.MODELS_STREAM_REPLY_ERR,
            Unsigned_64 (MC.Stream_Stop_Reason'Enum_Rep (Reason)),
            Unsigned_64 (DLen));
      end Fail_Start;
   begin
      if (not Is_Summ and then not Is_Gen)
        or else Msg.words (0) /= Unsigned_64 (MC.MODELS_STREAM_VERSION)
        or else Msg.words (1) < Unsigned_64 (MC.Stream_Window_Bytes)
      then
         Fail_Start (MC.Stop_Error, "invalid stream start header or role");
         return;
      end if;

      Admit_Caller_Envelope (Svc.all, Msg.senderDomain, Dom_Ok, Caller);
      if not Dom_Ok
        or else CCL.IPC.Server.Domains.Is_Frozen (CCL_Srv.Trust_Table, Msg.senderDomain)
      then
         B.Record_Policy_Denial (Svc.Broker);
         Fail_Start (MC.Stop_Denied, "trust domain not admitted or frozen");
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (From         => From,
         Min_Bytes    => Unsigned_64 (MC.Stream_Window_Bytes),
         Writable     => True,
         Mem          => Loan_Mem,
         Base         => Loan_Base,
         Mapped_Bytes => Mapped,
         OK           => Loan_Ok);
      pragma Unreferenced (Mapped);
      if not Loan_Ok then
         Fail_Start (MC.Stop_Error, "missing writable 8 KiB stream loan");
         return;
      end if;

      declare
         Hdr_View : MC.Stream_Start_Header with Import, Address => Loan_Base;
      begin
         Hdr_Ver := Hdr_View.Version;
         Hdr_Loc := Hdr_View.Locality_Code;
         Hdr_Max := Hdr_View.Max_Tokens;
         if Hdr_View.Prompt_Len <= Unsigned_32 (MC.Stream_Max_Prompt_Bytes) then
            Hdr_PLen := Natural (Hdr_View.Prompt_Len);
         else
            Fail_Start (MC.Stop_Error, "prompt length exceeds 2048 bytes");
            return;
         end if;

         if Hdr_Ver /= MC.MODELS_STREAM_VERSION then
            Fail_Start (MC.Stop_Error, "unsupported stream version");
            return;
         end if;

         if Svc.Job.Active then
            Fail_Start (MC.Stop_Error, "generation already active");
            return;
         end if;

         --  Copy prompt into service heap state, then scrub caller's window.
         AW.Copy_Bounded
           (Svc.Job.User_Prompt, Svc.Job.User_Len,
            (if Hdr_PLen > 0 then Hdr_View.Prompt (1 .. Hdr_PLen) else "Hello"));
      end;
      Scrub_Window (Loan_Base, MC.Stream_Window_Bytes);

      declare
         Max_Tok : constant Positive :=
           (if Hdr_Max = 0 then 64
            elsif Hdr_Max > 1024 then 1024
            else Positive (Hdr_Max));
         Req_Loc : P.Locality :=
           (case Hdr_Loc is
               when 0      => P.Local_Shielded,
               when 1      => P.Local_Standard,
               when 2      => P.Remote_LAN,
               when 3      => P.Remote_Cloud,
               when others => P.Local_Standard);
         Is_Cloud_J : Boolean := False;
         Is_Shld_J  : Boolean := False;
         In_Key     : Models.Schema_Key := Models.Agent_Prompt_Key;
         Out_Key    : Models.Schema_Key := Models.Agent_Stream_Key;
         Chan       : P.Output_Channel  := P.Open_Text;
         Hint_S     : String (1 .. 64)  := [others => ' '];
         Hint_Len   : Natural := 0;
      begin
         if Is_Summ then
            declare
               Model_Key : constant String :=
                 (if Svc.Summ_Backend = Text_Cloud_Llm then "cloud.llm-flagship"
                  elsif Svc.Ext_Name_Len > 0 then Svc.Ext_Name (1 .. Svc.Ext_Name_Len)
                  else "*");
               Rec_Found : Boolean;
               Rec_Idx   : Ad.Adapter_Index;
               Fields    : Ad.Field_Binding_Array := [others => (others => <>)];
               Rendered  : String (1 .. Ad.Max_Rendered_Len);
               Rend_Len  : Natural := 0;
            begin
               Ad.Resolve_Adapter
                 (Svc.Adapters, Cat.Slot_Summarize_Contract, Model_Key, Rec_Found, Rec_Idx);
               if not Rec_Found then
                  Fail_Start (MC.Stop_Error, "no Model_Adapter recipe");
                  return;
               end if;
               Fields (1) := Ad.Make_Field ("text", Svc.Job.User_Prompt (1 .. Svc.Job.User_Len));
               declare
                  Rec : Ad.Adapter_Recipe renames Svc.Adapters.Items (Rec_Idx);
               begin
                  Ad.Render_Template (Rec, Fields, 1, Rendered, Rend_Len);
                  AW.Copy_Bounded (Svc.Job.Sys_Prompt, Svc.Job.Sys_Len, Rec.System_Prompt (1 .. Rec.System_Len));
                  AW.Copy_Bounded (Svc.Job.User_Prompt, Svc.Job.User_Len, Rendered (1 .. Rend_Len));
                  AW.Copy_Bounded (Hint_S, Hint_Len, Rec.Model_Hint (1 .. Rec.Model_Hint_Len));
                  In_Key  := Rec.Input_Key;
                  Out_Key := Rec.Output_Key;
                  Chan    := Rec.Channel;
               end;
               case Svc.Summ_Backend is
                  when Text_Cloud_Llm         => Req_Loc := P.Remote_Cloud;
                  when Text_Ext_GGUF_Shielded => Req_Loc := P.Local_Shielded;
                  when Text_Ext_GGUF          => Req_Loc := P.Local_Standard;
               end case;
            end;
         else
            AW.Copy_Bounded (Svc.Job.Sys_Prompt, Svc.Job.Sys_Len, "Answer concisely and clearly.");
            AW.Copy_Bounded (Hint_S, Hint_Len, "direct");
         end if;

         Is_Cloud_J := (Req_Loc in P.Remote_Cloud | P.Remote_LAN);
         Is_Shld_J  := (not Is_Cloud_J) and then ((Req_Loc = P.Local_Shielded) or else Caller.Shielded);

         declare
            Prov : constant P.Provider_Spec :=
              (Active            => True,
               Id                => (if Is_Cloud_J then 9 else 8),
               Loc               => Req_Loc,
               Input_Key         => In_Key,
               Output_Key        => Out_Key,
               Channel           => Chan,
               Ram_MiB           => (if Is_Cloud_J then 0 else Ext_GGUF_Ram_MiB (Svc.all)),
               Est_Cost_Nano_Usd => (if Is_Cloud_J then 10_000 else 0),
               Artifact_Digest   => Models.Zero_Digest);
            Verd : constant P.Admission_Verdict :=
              P.Admit_Invocation (Caller, In_Key, Out_Key, Prov, For_Agent_Tool => False);
         begin
            if Verd /= P.Admitted then
               B.Record_Policy_Denial (Svc.Broker);
               Fail_Start (MC.Stop_Denied, P.Admission_Verdict'Image (Verd));
               return;
            end if;
         end;

         if Is_Cloud_J then
            if not Startup.Llm.Present then
               Fail_Start (MC.Stop_Error, "llm_svc=not_running");
               return;
            end if;
         else
            if not Svc.Ext_Loaded then
               Fail_Start (MC.Stop_Error, "no external GGUF loaded");
               return;
            end if;
         end if;

         declare
            J  : AW.Job_State renames Svc.Job.all;
            Id : constant Unsigned_64 := Svc.Next_Stream_Id;
         begin
            Svc.Next_Stream_Id := Svc.Next_Stream_Id + 1;
            J.Kind             := (if Is_Cloud_J then AW.Job_Stream_Cloud else AW.Job_Stream_Local);
            J.Stream_Id        := Id;
            J.Owner_PID        := From;
            J.Owner_Dom        := Msg.senderDomain;
            J.Caller_Env       := Caller;
            J.Mode_Shielded    := Is_Shld_J;
            J.Is_Cloud         := Is_Cloud_J;
            J.Max_New          := Max_Tok;
            AW.Copy_Bounded (J.Adapter_Hint, J.Adapter_Hint_Len, Hint_S (1 .. Hint_Len));
            J.Window_Mem       := Loan_Mem;
            J.Window_Base      := Loan_Base;
            J.Window_Bytes     := MC.Stream_Window_Bytes;
            J.Has_Pull_Waiter  := False;
            J.Pull_Reply       := H.No_Reply;
            Kick_Async_Job;
            Answer_Stream_Current (From, MC.MODELS_STREAM_REPLY_OK, Id);
         end;
      end;
   end Handle_Stream_Start;

   procedure Handle_Stream_Pull (From : Process_ID; Msg : Message) is
      J           : AW.Job_State renames Svc.Job.all;
      Stream_Id   : constant Unsigned_64 := Msg.words (0);
      Nonblocking : constant Boolean := (Msg.tag.length >= 2 and then Msg.words (1) = 1);
   begin
      if not J.Active
        or else J.Kind not in AW.Job_Stream_Local | AW.Job_Stream_Cloud
        or else J.Stream_Id /= Stream_Id
        or else J.Owner_PID /= From
        or else J.Owner_Dom /= Msg.senderDomain
        or else J.Has_Pull_Waiter
      then
         Answer_Stream_Current
           (From, MC.MODELS_STREAM_REPLY_ERR,
            Unsigned_64 (MC.Stream_Stop_Reason'Enum_Rep (MC.Stop_Error)));
         return;
      end if;

      declare
         W_St    : constant Unsigned_32 := AW.Current_State (J);
         Aborted : constant Boolean     := AW.Abort_Pending (J);
         Avail   : constant Unsigned_32 := AW.Ring_Available (J);
         Toks    : constant Unsigned_64 := AW.Tokens_Generated (J);
         Ms      : constant Unsigned_64 := AW.Elapsed_Milliseconds (J);
      begin
         if Avail > 0 and then not Aborted then
            declare
               Count : Natural := 0;
            begin
               AW.Pop_Ring_Into_Window (J, Count);
               Answer_Stream_Current
                 (From, MC.MODELS_STREAM_REPLY_CHUNK,
                  Unsigned_64 (Count), Toks, Ms,
                  (if J.Is_Cloud then MC.Stream_Flag_Cloud else 0));
            end;
            return;
         elsif W_St = AW.Worker_Done then
            declare
               Reason : constant Unsigned_64 :=
                 Unsigned_64 (MC.Stream_Stop_Reason'Enum_Rep (J.Stop_Reason));
               Flags  : constant Unsigned_64 := Stream_Flags (J);
            begin
               if J.Stop_Reason in MC.Stop_Completed | MC.Stop_Max_Tokens
                 and then not J.Is_Cloud
               then
                  CuBit.Log.Info
                    ("models: stream[" & Trim_Img (Natural (Toks)) & "tok/" &
                     Trim_Img (Natural (Ms)) & "ms] stop=" &
                     MC.Stop_Reason_Name (J.Stop_Reason));
               end if;
               Cleanup_Finished_Stream;
               Answer_Stream_Current (From, MC.MODELS_STREAM_REPLY_DONE, Reason, Toks, Ms, Flags);
            end;
            return;
         elsif Nonblocking then
            Answer_Stream_Current
              (From, MC.MODELS_STREAM_REPLY_CHUNK, 0, Toks, Ms,
               (if J.Is_Cloud then MC.Stream_Flag_Cloud else 0));
            return;
         end if;

         --  Blocking pull: save reply and return immediately to main IPC loop!
         declare
            Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
         begin
            if not Saved.Saved then
               Answer_Stream_Current
                 (From, MC.MODELS_STREAM_REPLY_ERR,
                  Unsigned_64 (MC.Stream_Stop_Reason'Enum_Rep (MC.Stop_Error)));
               return;
            end if;
            J.Pull_Reply      := Saved.Handle;
            J.Has_Pull_Waiter := True;
         end;
      end;
   end Handle_Stream_Pull;

   procedure Handle_Stream_Cancel (From : Process_ID; Msg : Message) is
      J         : AW.Job_State renames Svc.Job.all;
      Stream_Id : constant Unsigned_64 := Msg.words (0);
   begin
      if not J.Active
        or else J.Kind not in AW.Job_Stream_Local | AW.Job_Stream_Cloud
        or else J.Stream_Id /= Stream_Id
        or else J.Owner_PID /= From
        or else J.Owner_Dom /= Msg.senderDomain
      then
         Answer_Stream_Current
           (From, MC.MODELS_STREAM_REPLY_ERR,
            Unsigned_64 (MC.Stream_Stop_Reason'Enum_Rep (MC.Stop_Error)));
         return;
      end if;

      AW.Request_Abort (J, MC.Stop_Cancelled);
      CuBit.Log.Info ("models: stream cancel requested id=" & Trim_Img (Natural (Stream_Id)));
      Answer_Stream_Current (From, MC.MODELS_STREAM_REPLY_OK, Stream_Id);
   end Handle_Stream_Cancel;

   procedure Handle_Open_Interface (From : Process_ID; Msg : Message) is
      Iface_Id  : constant Unsigned_64 := Msg.words (0);
      Badge     : constant Unsigned_64 := MC.Role_Badge_For (Iface_Id);
      Scoped_EP : H.Endpoint := H.No_Endpoint;
      M_Out     : Endpoint_ABI.Outcome := Endpoint_ABI.Refused_Call;
      Rep_Msg   : constant Message :=
        (tag          => (label => REPLY_OK, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => [0 => Iface_Id, others => 0],
         senderDomain => <>);
      Given     : HIPC.Reply_Result;
      Dom_Ok    : Boolean := False;
      Dummy_Env : P.Caller_Envelope;
   begin
      Admit_Caller_Envelope (Svc.all, Msg.senderDomain, Dom_Ok, Dummy_Env);
      --  Only admitted Trust Domains holding the models control-plane badge
      --  may mint scoped role handles!
      if Dom_Ok and then Msg.authorityTag = MC.MODELS_ROLE_BADGE and then Badge /= 0 then
         M_Out := EO.Mint_Send
           (Item   => EO.Own_Receive_Right,
            Badge  => Badge,
            Grant  => False,
            Result => Scoped_EP);
      end if;

      if M_Out = Endpoint_ABI.Ok and then H.Valid (Scoped_EP) then
         Given := HIPC.Reply_With (From, Rep_Msg, [1 => HIPC.Moved (Scoped_EP)]);
         if Given.Outcome /= HIPC.Transferred then
            declare
               Ignore_C : constant HIPC.Close_Result := HIPC.Close (Scoped_EP);
               pragma Unreferenced (Ignore_C);
            begin
               if Given.Outcome = HIPC.Refused then
                  Answer_Simple (From, REPLY_ERR);
               end if;
            end;
         end if;
      else
         Answer_Simple (From, REPLY_ERR);
      end if;
   end Handle_Open_Interface;

   procedure Evict_Domain_Sessions
     (Target : DI.Domain_Identity;
      Reason : MC.Stream_Stop_Reason)
   is
      Ignore_W : Unsigned_64;
      pragma Unreferenced (Ignore_W);
   begin
      B.Evict_Domain_Workers (Svc.Broker, Domain_Id_Of (Target));

      --  If an async generation/stream is running for Target, abort it
      --  cooperatively and wait up to 200 ms (well inside procmgr's 500 ms
      --  Domain_Control_ABI deadline) for the worker to stop and zeroize!
      if Svc.Job.Active
        and then Svc.Job.Kind /= AW.Job_Sync_Load_GGUF
        and then Svc.Job.Owner_Dom = Target
      then
         AW.Request_Abort (Svc.Job.all, Reason);
         for Wait_Ms in 1 .. 200 loop
            exit when AW.Current_State (Svc.Job.all) = AW.Worker_Done;
            Ignore_W := CuBit.Waits.Sleep_For (1);
         end loop;
         if AW.Current_State (Svc.Job.all) = AW.Worker_Done then
            Service_Pending_Replies;
         end if;
      end if;

      if Svc.Ext_Loaded and then Svc.Ext_Sess_Owner = Target and then not Svc.Job.Active then
         if Svc.Ext_Is_Inkling2 then
            I2.Zeroize_Session (Svc.Ext_Ink_Sess.all);
         else
            TC.Zeroize_Session (Svc.Ext_Sess.all);
         end if;
         B.Record_Zeroize (Svc.Broker);
         Svc.Ext_Sess_Owner := DI.No_Domain;
      end if;
   end Evict_Domain_Sessions;

   procedure Handle_Domain_Control (From : Process_ID; Msg : Message) is
      use type Domain_Policies.Update_Result;
   begin
      if not Is_Domain_Admin (From, Msg.senderDomain) then
         Answer_Simple (From, DCA.Reply_Broker_Denied);
         return;
      end if;

      case Msg.tag.label is
         when DCA.Op_Set_Domain_Ceiling =>
            declare
               Spec   : DCA.Models_Ceiling_Spec;
               Valid  : Boolean := False;
               Env    : P.Caller_Envelope;
               Status : Domain_Policies.Update_Result;
            begin
               DCA.Decode_Models_Ceiling
                 (DCI.Words_Of (Msg), Natural (Msg.tag.length), Spec, Valid);
               if not Valid then
                  Answer_Simple (From, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               Env := Envelope_From_Spec (Spec);
               Domain_Policies.Set_Ceiling (Svc.Policies, Spec.Domain, Env, Status);
               if Status in Domain_Policies.Inserted | Domain_Policies.Updated then
                  CuBit.Log.Info
                    ("models: domain ceiling slot=" & Trim_Img (Natural (DI.Slot_Of (Spec.Domain))) &
                     " shielded=" & (if Env.Shielded then "true" else "false") &
                     " net=" & (if Env.Network_Allowed then "true" else "false") &
                     " max_loc=" & P.Locality'Image (Env.Max_Locality) &
                     " ram=" & Trim_Img (Natural (Env.Ram_Ceiling_MiB)));
                  Answer_Simple (From, DCA.Reply_Broker_OK);
               else
                  Answer_Simple
                    (From,
                     (if Status = Domain_Policies.Table_Full
                      then DCA.Reply_Broker_Full
                      else DCA.Reply_Broker_Invalid));
               end if;
            end;

         when DCA.Op_Freeze_Domain | DCA.Op_Unfreeze_Domain | DCA.Op_Revoke_Domain =>
            declare
               Target        : DI.Domain_Identity;
               Valid, Found  : Boolean := False;
               Removed       : Boolean := False;
               Prior_Env     : P.Caller_Envelope;
               Status        : Domain_Policies.Update_Result;
               Srv_Ok        : Boolean := False;
               Srv_Found     : Boolean := False;
               Srv_Prior     : CCL.IPC.Role_Ceiling;
               pragma Warnings (Off, Srv_Ok);
               pragma Warnings (Off, Srv_Found);
               pragma Warnings (Off, Srv_Prior);
            begin
               DCA.Decode_Domain_Target
                 (DCI.Words_Of (Msg), Natural (Msg.tag.length), Target, Valid);
               if not Valid or else not DCA.Is_Restricted_Domain (Target) then
                  Answer_Simple (From, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               case Msg.tag.label is
                  when DCA.Op_Freeze_Domain =>
                     Domain_Policies.Freeze (Svc.Policies, Target, Status);
                     CCL.IPC.Server.Freeze_Domain (CCL_Srv.all, Target, Srv_Ok);
                     Evict_Domain_Sessions (Target, MC.Stop_Domain_Frozen);
                     CuBit.Log.Info
                       ("models: frozen domain slot=" & Trim_Img (Natural (DI.Slot_Of (Target))));
                     Answer_Simple
                       (From,
                        (if Status in Domain_Policies.Inserted | Domain_Policies.Updated
                         then DCA.Reply_Broker_OK
                         else DCA.Reply_Broker_Full));
                  when DCA.Op_Unfreeze_Domain =>
                     Domain_Policies.Unfreeze (Svc.Policies, Target, Found);
                     CCL.IPC.Server.Unfreeze_Domain (CCL_Srv.all, Target, Srv_Found);
                     Answer_Simple
                       (From, (if Found then DCA.Reply_Broker_OK else DCA.Reply_Broker_Invalid));
                  when others =>
                     Domain_Policies.Revoke (Svc.Policies, Target, Removed, Prior_Env);
                     CCL.IPC.Server.Revoke_Domain (CCL_Srv.all, Target, Srv_Found, Srv_Prior);
                     Evict_Domain_Sessions (Target, MC.Stop_Domain_Revoked);
                     CuBit.Log.Info
                       ("models: revoked domain slot=" & Trim_Img (Natural (DI.Slot_Of (Target))));
                     Answer_Simple (From, DCA.Reply_Broker_OK);
               end case;
            end;

         when others =>
            Answer_Simple (From, DCA.Reply_Broker_Invalid);
      end case;
   end Handle_Domain_Control;

   procedure Handle_Message (From : Process_ID; Msg : Message) is
   begin
      if Msg.tag.label in DCA.Op_Set_Domain_Ceiling | DCA.Op_Freeze_Domain
                        | DCA.Op_Unfreeze_Domain | DCA.Op_Revoke_Domain
      then
         Handle_Domain_Control (From, Msg);
         return;
      end if;

      if Msg.tag.label = MC.MODELS_STREAM_START_LABEL then
         Handle_Stream_Start (From, Msg);
         return;
      elsif Msg.tag.label = MC.MODELS_STREAM_PULL_LABEL then
         Handle_Stream_Pull (From, Msg);
         return;
      elsif Msg.tag.label = MC.MODELS_STREAM_CANCEL_LABEL then
         Handle_Stream_Cancel (From, Msg);
         return;
      end if;

      if Msg.tag.label = Prot.CCL_IPC_LABEL then
         declare
            Loan_Mem  : MO.Memory := MO.No_Memory;
            Loan_Base : System.Address := System.Null_Address;
            Mapped    : Unsigned_64 := 0;
            Loan_Ok   : Boolean := False;
            Role      : CCL.IPC.Role_Index;
            Ordinal   : CCL.IPC.Op_Ordinal;
            Allowed   : Boolean := False;
            Deferred  : Boolean := False;
            Raw_Rep   : CCL.IPC.Wire.Reply_Envelope;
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

               if Ctrl_Req.Op = CCL.IPC.Wire.OP_DESCRIBE then
                  CCL.IPC.Server.Handle_Describe
                    (CCL_Srv.all, Msg.senderDomain, Msg.authorityTag, Ctrl_Rep);
               else
                  CCL.IPC.Server.Validate_Invoke
                    (CCL_Srv.all, Msg.senderDomain, Msg.authorityTag,
                     Ctrl_Req, Role, Ordinal, Ctrl_Rep, Allowed);
                  if Allowed then
                     if Role = Svc.Role_Control and then Ordinal = 7 then
                        Try_Start_Sync_Load_Op
                          (Role, Ordinal, From, Msg.senderDomain, Ctrl_Req,
                           Loan_Mem, Loan_Base, Deferred, Raw_Rep);
                        if Deferred then
                           return;
                        end if;
                        CCL.IPC.Server.Verify_Reply
                          (CCL_Srv.all, Role, Ordinal, Raw_Rep, Ctrl_Rep);
                     elsif (Role = Svc.Role_Summarize or else Role = Svc.Role_Generate)
                       and then Ordinal = 1
                     then
                        Try_Start_Sync_Text_Op
                          (Role, Ordinal, From, Msg.senderDomain, Ctrl_Req,
                           Loan_Mem, Loan_Base, Deferred, Raw_Rep);
                        if Deferred then
                           return;
                        end if;
                        CCL.IPC.Server.Verify_Reply
                          (CCL_Srv.all, Role, Ordinal, Raw_Rep, Ctrl_Rep);
                     else
                        Execute_Op (Svc, Role, Ordinal, Ctrl_Req, Raw_Rep);
                        CCL.IPC.Server.Verify_Reply
                          (CCL_Srv.all, Role, Ordinal, Raw_Rep, Ctrl_Rep);
                     end if;
                  end if;
               end if;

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
      elsif Msg.tag.label = MC.MODELS_OPEN_INTERFACE_LABEL then
         Handle_Open_Interface (From, Msg);
      else
         Answer_Simple (From, REPLY_ERR);
      end if;
   end Handle_Message;

   Op_Ord    : CCL.IPC.Op_Ordinal;
   Added     : Boolean;
   Bind_Ok   : Boolean;
   Worker_Ok : Boolean := False;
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
      Slot_Ok   : Boolean;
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
         B.Bind_Slot (Svc.Broker, "mail.spam_triage", Svc.Prov_TrQ8_Std, Slot_Ok);
         if Slot_Ok then
            Svc.Active_Spam := Svc.Prov_TrQ8_Std;
         end if;
      end if;

      declare
         Saved_Spam : constant Startup.Settings.Models_Slot.Reading :=
           Startup.Settings.Models_Slot.Read ("mail.spam_triage");
         Saved_Summ : constant Startup.Settings.Models_Slot.Reading :=
           Startup.Settings.Models_Slot.Read ("text.summarize");
         Ok_B, Ok_P : Boolean;
         Dummy_Mode : Ad.Binding_Mode;
      begin
         if Saved_Spam.Kind = CuBit.Settings.Present and then Saved_Spam.Item.Length > 0 then
            Apply_Slot_Binding
              (Svc.all, "mail.spam_triage", CuBit.Settings.Image (Saved_Spam.Item),
               False, Ok_B, Ok_P, Dummy_Mode);
            Svc.Spam_Persisted := Ok_B;
         end if;
         if Saved_Summ.Kind = CuBit.Settings.Present and then Saved_Summ.Item.Length > 0 then
            Apply_Slot_Binding
              (Svc.all, "text.summarize", CuBit.Settings.Image (Saved_Summ.Item),
               False, Ok_B, Ok_P, Dummy_Mode);
            Svc.Summ_Persisted := Ok_B;
         end if;
         pragma Unreferenced (Ok_P, Dummy_Mode);
      end;
   end Init_Builtin_Models;

   procedure Handle_Models_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Service_Pending_Replies;
      Handle_Message (From, Request);
   end Handle_Models_Request;

   procedure Tick_Models
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now, Done);
   begin
      Service_Pending_Replies;
   end Tick_Models;

   function Models_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      use type CuBit.Foundation.Milliseconds;
   begin
      if Svc.Job.Active then
         return Now + 1;
      end if;
      return CuBit.Foundation.Runtime.Wait_Forever_Ms;
   end Models_Deadline;

   package Models_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.Authority_Policy.Role_Models,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Handle_Request            => Handle_Models_Request,
      Tick                      => Tick_Models,
      Next_Deadline             => Models_Deadline,
      Quiesce                   => CuBit.Foundation.Stateless_Exit);

begin
   CuBit.Foundation.Runtime.Route_Logstore;
   CuBit.Log.Info ("models: starting (multi-role least-privilege CCL.IPC + pure-Ada engine)");

   Svc := new Service_State;
   Svc.Job             := new AW.Job_State;
   Svc.Job.Load_Runner := Execute_Async_Load_GGUF'Unrestricted_Access;
   Svc.Ext_Model     := new TC.Compiled_Model;
   Svc.Ext_Ink_Model := new I2.Compiled_Model;
   Svc.Ext_Tok       := new Tok.BPE_Tokenizer;
   Svc.Ext_Sess      := new TC.Runtime_Session;
   Svc.Ext_Ink_Sess  := new I2.Runtime_Session;
   Ad.Init_Default_Registry (Svc.Adapters);
   Codec.Init_Bindings (Svc.IPC_Bindings, Bind_Ok);
   if not Bind_Ok then
      CuBit.Log.Warning ("models: failed to bind CCL.Objects schemas");
      return;
   end if;
   Cubit_MatVec_Pool.Init (0);
   if Startup.Render.Present then
      Models_GPU_Backend.Init (Startup.Render.Value);
   end if;
   AW.Start (Svc.Job, Worker_Ok);
   if not Worker_Ok then
      CuBit.Log.Warning ("models: failed to start async generation worker thread");
   end if;
   Init_Builtin_Models;

   --  1. Initialize multi-role self-describing CCL.IPC.Server (Role 62).
   CCL_Srv := new CCL.IPC.Server.Instance;
   CCL.IPC.Server.Initialize (CCL_Srv.all);

   --  Role 0: com.cubit-os.models (Control Plane ONLY)
   CCL.IPC.Server.Add_Role
     (CCL_Srv.all, MC.MODELS_ROLE_BADGE, CCL.IPC.Standard,
      MC.MODELS_DESCRIPTOR, Svc.Role_Control, Added);
   if Added then
      --  1: status () -> Model_Status
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Model_Status_Bind), Op_Ord, Added);
      --  2: list () -> List<Model_Info>
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.List_Models_Bind), Op_Ord, Added);
      --  3: catalog () -> List<Catalog_Entry>
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.List_Catalog_Bind), Op_Ord, Added);
      --  4: adapters () -> List<Adapter_Info>
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.List_Adapters_Bind), Op_Ord, Added);
      --  5: bindings () -> List<Active_Binding>
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.List_Bindings_Bind), Op_Ord, Added);
      --  6: bind (Slot_Binding) -> Bind_Result
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Object_Payload,
          Arg_Text_Limit => 0, Arg_Binding => Svc.IPC_Bindings.Slot_Binding_Bind,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Bind_Result_Bind), Op_Ord, Added);
      --  7: load-gguf (Text 128) -> Load_Result
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 128, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Load_Result_Bind), Op_Ord, Added);
      --  8: policy-probe (Policy_Probe_Request) -> Admission
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Object_Payload,
          Arg_Text_Limit => 0, Arg_Binding => Svc.IPC_Bindings.Policy_Probe_Bind,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Admission_Verd_Bind), Op_Ord, Added);
      --  9: open (Text 96) -> Open_Result
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Control,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 96, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Open_Result_Bind), Op_Ord, Added);
   end if;

   --  Role 1: com.cubit-os.model.email-spam-classifier
   CCL.IPC.Server.Add_Role
     (CCL_Srv.all, MC.SPAM_ROLE_BADGE, CCL.IPC.Standard,
      MC.SPAM_DESCRIPTOR, Svc.Role_Spam, Added);
   if Added then
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Spam,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Object_Payload,
          Arg_Text_Limit => 0, Arg_Binding => Svc.IPC_Bindings.Email_Sample_Bind,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Spam_Result_Bind), Op_Ord, Added);
   end if;

   --  Role 2: com.cubit-os.model.email-urgency
   CCL.IPC.Server.Add_Role
     (CCL_Srv.all, MC.URGENCY_ROLE_BADGE, CCL.IPC.Standard,
      MC.URGENCY_DESCRIPTOR, Svc.Role_Urgency, Added);
   if Added then
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Urgency,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Object_Payload,
          Arg_Text_Limit => 0, Arg_Binding => Svc.IPC_Bindings.Email_Sample_Bind,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Urgency_Result_Bind), Op_Ord, Added);
   end if;

   --  Role 3: com.cubit-os.model.text-summarizer
   CCL.IPC.Server.Add_Role
     (CCL_Srv.all, MC.SUMMARIZE_ROLE_BADGE, CCL.IPC.Standard,
      MC.SUMMARIZE_DESCRIPTOR, Svc.Role_Summarize, Added);
   if Added then
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Summarize,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => 512, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Text_Result_Bind), Op_Ord, Added);
   end if;

   --  Role 4: com.cubit-os.model.generate
   CCL.IPC.Server.Add_Role
     (CCL_Srv.all, MC.GENERATE_ROLE_BADGE, CCL.IPC.Standard,
      MC.GENERATE_DESCRIPTOR, Svc.Role_Generate, Added);
   if Added then
      CCL.IPC.Server.Add_Operation
        (CCL_Srv.all, Svc.Role_Generate,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Object_Payload,
          Arg_Text_Limit => 0, Arg_Binding => Svc.IPC_Bindings.Generate_Req_Bind,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => Svc.IPC_Bindings.Text_Result_Bind), Op_Ord, Added);
   end if;
   pragma Unreferenced (Op_Ord);

   CuBit.Log.Info ("models: ready (role 62, 5 scoped roles, verified GGUFs=" & Trim_Img (Svc.Artifacts_Ok) & ")");
   Models_Service.Run (Startup.Registration);
end Main;
