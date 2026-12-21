-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Models.Broker (prototype of models.svc).
-------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;

package body Models.Broker is
   use type E.Transformer_Workspace_Access;
   use type G.Parse_Status;
   use type P.Admission_Verdict;

   procedure Copy_Label
     (Src : String;
      Dst : out String;
      Len : out Natural)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Copy_Label;

   function Compute_SHA256 (Data : Byte_Array) return Digest_256 is
      Result      : Digest_256 := Zero_Digest;
      Digest      : SPARKTLSCrypto.Hashing.SHA256.Digest;
      Ctx         : SPARKTLSCrypto.Hashing.SHA256.Context;
      Chunk_Bytes : constant Byte_Offset := 1_048_576; --  1 MiB chunks (< N32'Last)
      Pos         : Byte_Offset := Data'First;
      Rem_Bytes   : Byte_Offset := Data'Length;
   begin
      SPARKTLSCrypto.Hashing.SHA256.Init (Ctx);
      while Rem_Bytes > 0 loop
         declare
            Take : constant Byte_Offset :=
              (if Rem_Bytes < Chunk_Bytes then Rem_Bytes else Chunk_Bytes);
            Msg  : constant SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Take) - 1)
              with Import, Address => Data (Pos)'Address;
         begin
            SPARKTLSCrypto.Hashing.SHA256.Update (Ctx, Msg);
            Pos       := Pos + Take;
            Rem_Bytes := Rem_Bytes - Take;
         end;
      end loop;
      SPARKTLSCrypto.Hashing.SHA256.Final (Ctx, Digest);

      for I in Result'Range loop
         Result (I) := Digest (SPARKNaCl.Index_32 (I));
      end loop;
      return Result;
   end Compute_SHA256;

   procedure Register_Artifact
     (State           : in out Broker_State;
      Data            : Byte_Array_Const_Access;
      Expected_Digest : Digest_256;
      Id              : out Artifact_Index;
      Status          : out Artifact_Status)
   is
      Actual : Digest_256;
      Parsed : G.Parsed_GGUF;
      P_Stat : G.Parse_Status;
   begin
      Id := No_Artifact;

      if Data = null or else State.Artifact_Count = Max_Artifacts then
         Status := Artifact_Store_Full;
         return;
      end if;

      --  1. FIPS 140-3 SHA-256 content-address verification.
      Actual := Compute_SHA256 (Data.all);
      if Actual /= Expected_Digest then
         Status := Artifact_Digest_Mismatch;
         return;
      end if;

      --  2. SPARK-proved GGUF v2/v3 header & tensor bounds verification.
      G.Parse (Data.all, Parsed, P_Stat);
      if P_Stat /= G.Parse_Ok then
         Status := Artifact_Bad_GGUF;
         return;
      end if;

      State.Artifact_Count := State.Artifact_Count + 1;
      Id := State.Artifact_Count;
      State.Artifacts (Id) :=
        (Active => True,
         Digest => Actual,
         Data   => Data,
         Parsed => Parsed);
      Status := Artifact_Ok;
   end Register_Artifact;

   procedure Register_Local_Provider
     (State      : in out Broker_State;
      Name       : String;
      Kind       : Backend_Kind;
      Loc        : P.Locality;
      Artifact   : Valid_Artifact;
      Input_Key  : Schema_Key;
      Output_Key : Schema_Key;
      Channel    : P.Output_Channel;
      Ram_MiB    : MiB_Count;
      Id         : out Provider_Index)
   is
   begin
      Id := No_Provider;
      if State.Provider_Count = Max_Providers
        or else not State.Artifacts (Artifact).Active
      then
         return;
      end if;

      State.Provider_Count := State.Provider_Count + 1;
      Id := State.Provider_Count;
      Copy_Label (Name, State.Providers (Id).Name, State.Providers (Id).Name_Len);
      State.Providers (Id).Kind     := Kind;
      State.Providers (Id).Artifact := Artifact;
      State.Providers (Id).Spec :=
        (Active            => True,
         Id                => Id,
         Loc               => Loc,
         Input_Key         => Input_Key,
         Output_Key        => Output_Key,
         Channel           => Channel,
         Ram_MiB           => Ram_MiB,
         Est_Cost_Nano_Usd => 0,
         Artifact_Digest   => State.Artifacts (Artifact).Digest);
   end Register_Local_Provider;

   procedure Register_Remote_Provider
     (State       : in out Broker_State;
      Name        : String;
      Kind        : Backend_Kind;
      Loc         : P.Locality;
      Input_Key   : Schema_Key;
      Output_Key  : Schema_Key;
      Channel     : P.Output_Channel;
      Est_Cost    : Nano_Usd;
      Classify_CB : Remote_Classify_Fn := null;
      Stream_CB   : Remote_Stream_Fn   := null;
      Id          : out Provider_Index)
   is
   begin
      Id := No_Provider;
      if State.Provider_Count = Max_Providers then
         return;
      end if;

      State.Provider_Count := State.Provider_Count + 1;
      Id := State.Provider_Count;
      Copy_Label (Name, State.Providers (Id).Name, State.Providers (Id).Name_Len);
      State.Providers (Id).Kind        := Kind;
      State.Providers (Id).Artifact    := No_Artifact;
      State.Providers (Id).Classify_CB := Classify_CB;
      State.Providers (Id).Stream_CB   := Stream_CB;
      State.Providers (Id).Spec :=
        (Active            => True,
         Id                => Id,
         Loc               => Loc,
         Input_Key         => Input_Key,
         Output_Key        => Output_Key,
         Channel           => Channel,
         Ram_MiB           => 0,
         Est_Cost_Nano_Usd => Est_Cost,
         Artifact_Digest   => Zero_Digest);
   end Register_Remote_Provider;

   function Find_Slot (State : Broker_State; Slot_Name : String) return Natural is
   begin
      for I in State.Slots'Range loop
         if State.Slots (I).Active
           and then State.Slots (I).Name_Len = Slot_Name'Length
           and then State.Slots (I).Name (1 .. Slot_Name'Length) = Slot_Name
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Slot;

   procedure Bind_Slot
     (State     : in out Broker_State;
      Slot_Name : String;
      Provider  : Valid_Provider_Index;
      Ok        : out Boolean)
   is
      Idx : constant Natural := Find_Slot (State, Slot_Name);
   begin
      Ok := False;
      if not State.Providers (Provider).Spec.Active then
         return;
      end if;

      if Idx /= 0 then
         State.Slots (Idx).Provider := Provider;
         Ok := True;
         return;
      end if;

      for I in State.Slots'Range loop
         if not State.Slots (I).Active then
            State.Slots (I).Active := True;
            Copy_Label (Slot_Name, State.Slots (I).Name, State.Slots (I).Name_Len);
            State.Slots (I).Provider := Provider;
            Ok := True;
            return;
         end if;
      end loop;
   end Bind_Slot;

   --  Acquire a Transformer worker strictly owned by Caller.Domain.
   --  SPARK-proved Models.Policy.Can_Reuse_Worker guarantees zero cross-domain
   --  KV-cache sharing and zero Shielded worker reuse!
   procedure Acquire_Worker
     (State    : in out Broker_State;
      Caller   : P.Caller_Envelope;
      Provider : P.Provider_Spec;
      Idx      : out Positive)
   is
      Slot : Natural := 0;
   begin
      --  1. Check for a reusable worker owned by THIS exact Trust Domain.
      for I in State.Workers'Range loop
         if P.Can_Reuse_Worker (Caller, State.Workers (I).Meta, Provider.Artifact_Digest) then
            State.Metrics.Pool_Hits := State.Metrics.Pool_Hits + 1;
            Idx := I;
            return;
         end if;
      end loop;

      State.Metrics.Pool_Misses := State.Metrics.Pool_Misses + 1;

      --  2. Find a free worker slot, or evict round-robin (zeroizing old state!).
      for I in State.Workers'Range loop
         if not State.Workers (I).Meta.In_Use then
            Slot := I;
            exit;
         end if;
      end loop;

      if Slot = 0 then
         Slot := State.Next_Evict;
         State.Next_Evict := (if State.Next_Evict = Max_Workers then 1 else State.Next_Evict + 1);
      end if;

      if State.Workers (Slot).WS = null then
         State.Workers (Slot).WS := new E.Transformer_Workspace;
      else
         --  Scrub any prior domain's KV-cache before reassigning worker slot!
         E.Zeroize (State.Workers (Slot).WS.all);
         State.Metrics.Zeroize_Count := State.Metrics.Zeroize_Count + 1;
      end if;

      State.Workers (Slot).Meta :=
        (In_Use             => True,
         Owner_Domain       => Caller.Domain,
         Artifact_Digest    => Provider.Artifact_Digest,
         Shielded_Ephemeral => P.Must_Zeroize_On_Return (Caller, Provider),
         Zeroized           => True);
      Idx := Slot;
   end Acquire_Worker;

   procedure Release_Worker
     (State       : in out Broker_State;
      Caller      : P.Caller_Envelope;
      Provider    : P.Provider_Spec;
      Idx         : Positive;
      Was_Zeroed  : out Boolean)
   is
   begin
      if P.Must_Zeroize_On_Return (Caller, Provider) then
         E.Zeroize (State.Workers (Idx).WS.all);
         State.Workers (Idx).Meta.In_Use   := False;
         State.Workers (Idx).Meta.Zeroized := True;
         State.Metrics.Zeroize_Count       := State.Metrics.Zeroize_Count + 1;
         Was_Zeroed := True;
      else
         State.Workers (Idx).Meta.Zeroized := False;
         Was_Zeroed := False;
      end if;
   end Release_Worker;

   --  Strict CCL enum boundary parser: remote/untrusted outputs MUST match
   --  exactly one declared enum alternative. Everything else is rejected.
   procedure Parse_Spam_Verdict_Strict
     (Raw     : String;
      Verdict : out Spam_Verdict;
      Valid   : out Boolean)
   is
   begin
      Verdict := Probably_Not_Spam;
      if Raw = "Probably_Spam" then
         Verdict := Probably_Spam;
         Valid   := True;
      elsif Raw = "Probably_Not_Spam" then
         Verdict := Probably_Not_Spam;
         Valid   := True;
      else
         Valid := False;
      end if;
   end Parse_Spam_Verdict_Strict;

   procedure Classify_Email
     (State          : in out Broker_State;
      Caller         : P.Caller_Envelope;
      Slot_Name      : String;
      Sample         : Email_Sample;
      For_Agent_Tool : Boolean := False;
      Result         : out Spam_Result;
      Admission      : out P.Admission_Verdict)
   is
      S_Idx : constant Natural := Find_Slot (State, Slot_Name);
      P_Idx : Provider_Index;
   begin
      Result    := (others => <>);
      Admission := P.Deny_Inactive_Provider;

      if not Email_Valid (Sample.Sender) then
         Result.Status := Status_Invalid_Input;
         return;
      end if;

      if S_Idx = 0 then
         Result.Status := Status_Unavailable;
         return;
      end if;

      P_Idx := State.Slots (S_Idx).Provider;
      if P_Idx = No_Provider then
         Result.Status := Status_Unavailable;
         return;
      end if;

      --  SPARK-proved Trust Domain locality, schema, RAM, cost, and channel gate.
      Admission := P.Admit_Invocation
        (Caller         => Caller,
         Req_Input_Key  => Email_Sample_Key,
         Req_Output_Key => Spam_Verdict_Key,
         Provider       => State.Providers (P_Idx).Spec,
         For_Agent_Tool => For_Agent_Tool);

      if Admission /= P.Admitted then
         State.Metrics.Policy_Denials := State.Metrics.Policy_Denials + 1;
         Result.Status :=
           (if Admission = P.Deny_Cost_Exceeded then Status_Budget_Exceeded
            else Status_Policy_Denied);
         return;
      end if;

      Result.Used_Provider := P_Idx;

      case State.Providers (P_Idx).Kind is
         when Backend_Ada_Linear =>
            declare
               Art : Artifact_Entry renames State.Artifacts (State.Providers (P_Idx).Artifact);
               Ok  : Boolean;
            begin
               E.Infer_Linear_Spam
                 (Weights    => Art.Data.all,
                  Parsed     => Art.Parsed,
                  Sample     => Sample,
                  Verdict    => Result.Verdict,
                  Confidence => Result.Confidence,
                  Ok         => Ok);
               Result.Worker_Zeroed := P.Must_Zeroize_On_Return (Caller, State.Providers (P_Idx).Spec);
               if Result.Worker_Zeroed then
                  State.Metrics.Zeroize_Count := State.Metrics.Zeroize_Count + 1;
               end if;
               Result.Status := (if Ok then Status_Ok else Status_Unavailable);
            end;

         when Backend_Ada_Transformer =>
            declare
               Art    : Artifact_Entry renames State.Artifacts (State.Providers (P_Idx).Artifact);
               W_Idx  : Positive;
               Ok     : Boolean;
               Zeroed : Boolean;
            begin
               Acquire_Worker (State, Caller, State.Providers (P_Idx).Spec, W_Idx);
               E.Infer_Transformer_Spam
                 (Weights    => Art.Data.all,
                  Parsed     => Art.Parsed,
                  WS         => State.Workers (W_Idx).WS.all,
                  Sample     => Sample,
                  Verdict    => Result.Verdict,
                  Confidence => Result.Confidence,
                  Ok         => Ok);
               Release_Worker (State, Caller, State.Providers (P_Idx).Spec, W_Idx, Zeroed);
               Result.Worker_Zeroed := Zeroed;
               Result.Status := (if Ok then Status_Ok else Status_Unavailable);
            end;

         when Backend_Remote_LAN | Backend_Remote_Cloud =>
            declare
               CB      : constant Remote_Classify_Fn := State.Providers (P_Idx).Classify_CB;
               Raw_Buf : String (1 .. 128) := [others => ' '];
               Raw_Len : Natural := 0;
               Conf    : Confidence_Pct := 0;
               Cost    : Nano_Usd := 0;
               CB_Ok   : Boolean := False;
               V_Ok    : Boolean := False;
            begin
               if CB = null then
                  Result.Status := Status_Unavailable;
                  return;
               end if;
               CB (Sample, Raw_Buf, Raw_Len, Conf, Cost, CB_Ok);
               if not CB_Ok or else Raw_Len > Raw_Buf'Length then
                  Result.Status := Status_Unavailable;
                  return;
               end if;
               if Cost > Caller.Cost_Ceiling then
                  Result.Status := Status_Budget_Exceeded;
                  return;
               end if;
               State.Metrics.Total_Cost_Spent := State.Metrics.Total_Cost_Spent + Cost;
               Result.Cost_Spent := Cost;

               --  Strict CCL boundary enforcement: untrusted remote output
               --  MUST parse cleanly into Spam_Verdict or be rejected!
               Parse_Spam_Verdict_Strict (Raw_Buf (1 .. Raw_Len), Result.Verdict, V_Ok);
               if not V_Ok then
                  State.Metrics.Output_Rejections := State.Metrics.Output_Rejections + 1;
                  Result.Status := Status_Invalid_Output;
                  return;
               end if;
               Result.Confidence := Conf;
               Result.Status := Status_Ok;
            end;
      end case;
   end Classify_Email;

   procedure Invoke_Agent_Stream
     (State         : in out Broker_State;
      Caller        : P.Caller_Envelope;
      Slot_Name     : String;
      Prompt_Text   : String;
      Prompt_Tokens : E.Token_Array;
      Max_Tokens    : Natural;
      On_Text       : Text_Chunk_Callback := null;
      On_Token      : E.Token_Callback      := null;
      Result        : out Agent_Stream_Result)
   is
      S_Idx : constant Natural := Find_Slot (State, Slot_Name);
      P_Idx : Provider_Index;
   begin
      Result := (others => <>);

      if S_Idx = 0 then
         Result.Status := Status_Unavailable;
         return;
      end if;

      P_Idx := State.Slots (S_Idx).Provider;
      if P_Idx = No_Provider then
         Result.Status := Status_Unavailable;
         return;
      end if;

      Result.Admission := P.Admit_Invocation
        (Caller         => Caller,
         Req_Input_Key  => Agent_Prompt_Key,
         Req_Output_Key => Agent_Stream_Key,
         Provider       => State.Providers (P_Idx).Spec,
         For_Agent_Tool => False);

      if Result.Admission /= P.Admitted then
         State.Metrics.Policy_Denials := State.Metrics.Policy_Denials + 1;
         Result.Status :=
           (if Result.Admission = P.Deny_Cost_Exceeded then Status_Budget_Exceeded
            else Status_Policy_Denied);
         return;
      end if;

      Result.Used_Provider := P_Idx;

      case State.Providers (P_Idx).Kind is
         when Backend_Ada_Transformer =>
            declare
               Art    : Artifact_Entry renames State.Artifacts (State.Providers (P_Idx).Artifact);
               W_Idx  : Positive;
               Ok     : Boolean;
               Zeroed : Boolean;
            begin
               Acquire_Worker (State, Caller, State.Providers (P_Idx).Spec, W_Idx);
               E.Generate_Tokens
                 (Weights   => Art.Data.all,
                  Parsed    => Art.Parsed,
                  WS        => State.Workers (W_Idx).WS.all,
                  Prompt    => Prompt_Tokens,
                  Max_New   => Max_Tokens,
                  On_Token  => On_Token,
                  Generated => Result.Tokens_Out,
                  Ok        => Ok);
               Release_Worker (State, Caller, State.Providers (P_Idx).Spec, W_Idx, Zeroed);
               Result.Worker_Zeroed := Zeroed;
               Result.Status := (if Ok then Status_Ok else Status_Unavailable);
            end;

         when Backend_Remote_LAN | Backend_Remote_Cloud =>
            declare
               CB    : constant Remote_Stream_Fn := State.Providers (P_Idx).Stream_CB;
               Ok    : Boolean := False;
            begin
               if CB = null then
                  Result.Status := Status_Unavailable;
                  return;
               end if;
               CB (Prompt_Text, Max_Tokens, On_Text, Result.Tokens_Out, Result.Cost_Spent, Ok);
               if not Ok then
                  Result.Status := Status_Unavailable;
                  return;
               end if;
               if Result.Cost_Spent > Caller.Cost_Ceiling then
                  Result.Status := Status_Budget_Exceeded;
                  return;
               end if;
               State.Metrics.Total_Cost_Spent := State.Metrics.Total_Cost_Spent + Result.Cost_Spent;
               Result.Status := Status_Ok;
            end;

         when Backend_Ada_Linear =>
            Result.Status := Status_Unavailable;
      end case;
   end Invoke_Agent_Stream;

   procedure Evict_Domain_Workers
     (State  : in out Broker_State;
      Domain : Domain_Id)
   is
   begin
      if Domain = No_Domain then
         return;
      end if;
      for I in State.Workers'Range loop
         if State.Workers (I).Meta.In_Use
           and then State.Workers (I).Meta.Owner_Domain = Domain
         then
            if State.Workers (I).WS /= null then
               E.Zeroize (State.Workers (I).WS.all);
            end if;
            State.Workers (I).Meta :=
              (In_Use             => False,
               Owner_Domain       => No_Domain,
               Artifact_Digest    => Zero_Digest,
               Shielded_Ephemeral => True,
               Zeroized           => True);
            State.Metrics.Zeroize_Count := State.Metrics.Zeroize_Count + 1;
         end if;
      end loop;
   end Evict_Domain_Workers;

   procedure Record_Policy_Denial (State : in out Broker_State) is
   begin
      State.Metrics.Policy_Denials := State.Metrics.Policy_Denials + 1;
   end Record_Policy_Denial;

   procedure Record_Zeroize (State : in out Broker_State) is
   begin
      State.Metrics.Zeroize_Count := State.Metrics.Zeroize_Count + 1;
   end Record_Zeroize;

   function Get_Metrics (State : Broker_State) return Broker_Metrics is
     (State.Metrics);

   function Provider_Name
     (State : Broker_State;
      Id    : Provider_Index) return String
   is
   begin
      if Id = No_Provider then
         return "<none>";
      end if;
      return State.Providers (Id).Name (1 .. State.Providers (Id).Name_Len);
   end Provider_Name;

end Models.Broker;
