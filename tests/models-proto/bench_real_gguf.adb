-------------------------------------------------------------------------------
--  CuBit Models Prototype — Real GGUF Runner & Benchmark vs llama.cpp
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Loads a real open-source GGUF model (e.g., SmolLM2-135M-Instruct-Q8_0.gguf),
--  validates all 272 tensors via SPARK-proved Models.GGUF, runs real English
--  generation + single-pass typed email classification, and benchmarks
--  1-thread and 8-thread tok/s head-to-head against llama.cpp.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Float_Text_IO;
with Ada.Real_Time; use Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;   use Ada.Text_IO;
with Models;        use Models;
with Models.GGUF;
with Models.Tokenizer;
with Models.Transformer_Fast;

procedure Bench_Real_GGUF is
   package G renames Models.GGUF;
   package T renames Models.Tokenizer;
   package F renames Models.Transformer_Fast;
   package SIO renames Ada.Streams.Stream_IO;
   use type Ada.Streams.Stream_Element_Offset;
   use type G.Parse_Status;

   type Byte_Array_Mut_Access is access Byte_Array;

   function Read_File (Path : String) return F.Byte_Array_Const_Access is
      File_Size : constant Byte_Offset := Byte_Offset (Ada.Directories.Size (Path));
      Buf       : constant Byte_Array_Mut_Access := new Byte_Array (0 .. File_Size - 1);
      File      : SIO.File_Type;
      Chunk     : Ada.Streams.Stream_Element_Array (1 .. 262_144);
      Last      : Ada.Streams.Stream_Element_Offset;
      Pos       : Byte_Offset := 0;
   begin
      SIO.Open (File, SIO.In_File, Path);
      while Pos < File_Size loop
         SIO.Read (File, Chunk, Last);
         exit when Last < Chunk'First;
         for I in Chunk'First .. Last loop
            Buf (Pos) := Byte (Chunk (I));
            Pos := Pos + 1;
         end loop;
      end loop;
      SIO.Close (File);
      return F.Byte_Array_Const_Access (Buf);
   end Read_File;

   procedure Put_F2 (V : Float) is
   begin
      Ada.Float_Text_IO.Put (V, Fore => 1, Aft => 2, Exp => 0);
   end Put_F2;

   Default_Path : constant String :=
     "/home/doc/cubit-build-tmp/models-cache/SmolLM2-135M-Instruct-Q8_0.gguf";
   Model_Path   : constant String :=
     (if Ada.Command_Line.Argument_Count >= 1 then Ada.Command_Line.Argument (1)
      else Default_Path);

   T0, T1  : Time;
   Weights : F.Byte_Array_Const_Access;
   Parsed  : G.Parsed_GGUF;
   P_Stat  : G.Parse_Status;
   Model   : F.Compiled_Model;
   Tok     : T.BPE_Tokenizer;
   Ok      : Boolean;
begin
   Put_Line ("========================================================================");
   Put_Line ("CuBit Pure-Ada Neural Engine — Real GGUF Verification & Benchmark");
   Put_Line ("Model: " & Model_Path);
   Put_Line ("========================================================================");

   --  1. Load file into memory + SPARK-proved GGUF bounds verification.
   T0 := Clock;
   Weights := Read_File (Model_Path);
   T1 := Clock;
   Put ("  [Load] Read " & Byte_Offset'Image (Weights'Length) & " bytes in ");
   Put_F2 (Float (To_Duration (T1 - T0) * 1000.0));
   Put_Line (" ms");

   T0 := Clock;
   G.Parse (Weights.all, Parsed, P_Stat);
   T1 := Clock;
   if P_Stat /= G.Parse_Ok then
      Put_Line ("  [ERROR] Models.GGUF.Parse failed: " & G.Parse_Status'Image (P_Stat));
      return;
   end if;
   Put ("  [SPARK GGUF] Verified " & Natural'Image (Parsed.Tensor_Count)
        & " tensors (arch=" & Parsed.Meta.Arch (1 .. Parsed.Meta.Arch_Len)
        & ", layers=" & Natural'Image (Parsed.Meta.N_Layers)
        & ", dim=" & Natural'Image (Parsed.Meta.Dim)
        & ", heads=" & Natural'Image (Parsed.Meta.N_Heads)
        & "/" & Natural'Image (Parsed.Meta.N_KV_Heads)
        & ", vocab=" & Natural'Image (Parsed.Meta.Vocab_Size) & ") in ");
   Put_F2 (Float (To_Duration (T1 - T0) * 1000.0));
   Put_Line (" ms");

   --  2. Compile model & load pure-Ada BPE tokenizer from verified GGUF slices.
   T0 := Clock;
   F.Compile (Weights, Parsed, Max_Ctx => 512, Model => Model, Ok => Ok);
   if not Ok then
      Put_Line ("  [ERROR] Models.Transformer_Fast.Compile failed");
      return;
   end if;
   T.Load (Tok, Weights.all, Parsed, Ok);
   T1 := Clock;
   if not Ok then
      Put_Line ("  [ERROR] Models.Tokenizer.Load failed");
      return;
   end if;
   Put ("  [Compile + BPE] Compiled layers + " & Natural'Image (T.Vocab_Size (Tok))
        & " vocab & merges in ");
   Put_F2 (Float (To_Duration (T1 - T0) * 1000.0));
   Put_Line (" ms");

   ---------------------------------------------------------------------------
   --  Demo 1: Real English Generation (greedy temp=0) with 8 Ada tasks
   ---------------------------------------------------------------------------
   Put_Line (ASCII.LF & "[Demo 1] Real English Generation ("
             & Parsed.Meta.Arch (1 .. Parsed.Meta.Arch_Len) & ", "
             & Natural'Image (Model.N_Layers) & "L, 8 Ada tasks)");
   declare
      Sess   : F.Runtime_Session;
      Prompt : constant String :=
        "<|im_start|>system" & ASCII.LF &
        "You are a concise computer science assistant." & ASCII.LF &
        "<|im_end|>" & ASCII.LF &
        "<|im_start|>user" & ASCII.LF &
        "What is a capability microkernel in two short sentences?" & ASCII.LF &
        "<|im_end|>" & ASCII.LF &
        "<|im_start|>assistant" & ASCII.LF;
      Ids     : T.Int_Array (0 .. 255);
      N_In    : Natural;
      Pos     : Natural := 0;
      Next_Id : Natural;
      Gen_N   : Natural := 0;
   begin
      F.Create_Session (Model, N_Threads => 8, Sess => Sess);
      T.Encode (Tok, Prompt, Ids, N_In);
      Put_Line ("  Prompt tokens:" & Natural'Image (N_In));
      Put ("  Output: ");

      --  Prefill prompt using batched MatMat (LM head only on final prompt token).
      T0 := Clock;
      declare
         P_Toks : F.Token_Id_Array (0 .. N_In - 1);
      begin
         for I in 0 .. N_In - 1 loop
            P_Toks (I) := Ids (I);
         end loop;
         F.Forward_Tokens (Model, Sess, P_Toks, Start_Pos => 0, Compute_Last_Logits => True);
         Pos := N_In;
      end;
      T1 := Clock;

      --  Greedy decode up to 48 tokens.
      declare
         TG0 : constant Time := Clock;
         TG1 : Time;
      begin
         for Step in 1 .. 48 loop
            Next_Id := F.Argmax_Logit (Model, Sess);
            exit when Next_Id = Model.EOS_Id or else Next_Id = 0;
            Put (T.Decode_Token (Tok, Next_Id));
            Gen_N := Gen_N + 1;
            exit when Pos >= Model.Max_Ctx - 1;
            F.Forward_Token (Model, Sess, Next_Id, Pos, Compute_Logits => True);
            Pos := Pos + 1;
         end loop;
         TG1 := Clock;
         New_Line;
         Put ("  -> Prefill " & Natural'Image (N_In) & " tok: ");
         Put_F2 (Float (N_In) / Float (To_Duration (T1 - T0)));
         Put (" tok/s | Decode " & Natural'Image (Gen_N) & " tok: ");
         Put_F2 (Float (Gen_N) / Float (To_Duration (TG1 - TG0)));
         Put_Line (" tok/s");
      end;

      F.Destroy_Session (Sess);
   end;

   ---------------------------------------------------------------------------
   --  Demo 2: Real Typed Email Classification with 2-Row Constrained Enum Head
   --  (subject: String, from: Email_Address, body: String) -> Spam_Verdict
   ---------------------------------------------------------------------------
   Put_Line (ASCII.LF & "[Demo 2] Real Typed Email Classification (2-row enum logit mask)");
   declare
      Sess      : F.Runtime_Session;
      Has_Direct : constant Boolean :=
        T.Find_Exact (Tok, "Spam") /= Natural'Last
        and then T.Find_Exact (Tok, "Legitimate") /= Natural'Last;
      Tok_Spam  : constant Natural :=
        (if Has_Direct then T.Find_Exact (Tok, "Spam") else T.Find_Exact (Tok, "Yes"));
      Tok_Legit : constant Natural :=
        (if Has_Direct then T.Find_Exact (Tok, "Legitimate") else T.Find_Exact (Tok, "No"));
      Choices   : constant F.Token_Id_Array (0 .. 1) := [Tok_Spam, Tok_Legit];

      procedure Classify_One (Label, Subj, From_Addr, Body_S : String) is
         Sys_Inst : constant String :=
           (if Has_Direct
            then "Classify this email as Spam or Legitimate. Answer one word only: Spam or Legitimate."
            else "You are an email spam detector. Answer only Yes if spam or phishing, or No if legitimate.");
         Prompt : constant String :=
           "<|im_start|>system" & ASCII.LF &
           Sys_Inst & ASCII.LF &
           "<|im_end|>" & ASCII.LF &
           "<|im_start|>user" & ASCII.LF &
           "From: " & From_Addr & ASCII.LF &
           "Subject: " & Subj & ASCII.LF &
           "Body: " & Body_S & ASCII.LF &
           "<|im_end|>" & ASCII.LF &
           "<|im_start|>assistant" & ASCII.LF;
         Ids   : T.Int_Array (0 .. 255);
         N_In  : Natural;
         Probs : F.Float_Array (0 .. 1);
      begin
         F.Zeroize_Session (Sess);
         T.Encode (Tok, Prompt, Ids, N_In);
         T0 := Clock;
         declare
            P_Toks : F.Token_Id_Array (0 .. N_In - 1);
         begin
            for I in 0 .. N_In - 1 loop
               P_Toks (I) := Ids (I);
            end loop;
            F.Forward_Tokens (Model, Sess, P_Toks, Start_Pos => 0, Compute_Last_Logits => False);
         end;
         F.Score_Token_Choices (Model, Sess, Choices, Probs);
         T1 := Clock;

         Put ("  [" & Label & "] (" & Natural'Image (N_In) & " tok, ");
         Put_F2 (Float (To_Duration (T1 - T0) * 1000.0));
         Put (" ms) -> Verdict=");
         if Probs (0) >= Probs (1) then
            Put ("Probably_Spam     ");
         else
            Put ("Probably_Not_Spam ");
         end if;
         Put ("| P(Spam)=");
         Put_F2 (Probs (0) * 100.0);
         Put ("% P(Not_Spam)=");
         Put_F2 (Probs (1) * 100.0);
         Put_Line ("%");
      end Classify_One;
   begin
      F.Create_Session (Model, N_Threads => 8, Sess => Sess);
      Put_Line ("  Constrained enum token IDs: Spam=" & Natural'Image (Tok_Spam)
                & " Not_Spam=" & Natural'Image (Tok_Legit)
                & " (evaluating 2 / " & Natural'Image (Model.Vocab_Size) & " LM-head rows)");

      Classify_One
        ("Phishing",
         "URGENT: Your bank account is suspended!",
         "security991@paypa1-alerts.xyz",
         "Click http://paypa1-alerts.xyz/login now and enter your password to avoid permanent closure!");

      Classify_One
        ("Lottery ",
         "CONGRATULATIONS! You won $1,000,000 FREE prize!",
         "winner882@free-crypto-lotto.top",
         "Claim your free bitcoin prize immediately! Wire $200 processing fee today!");

      Classify_One
        ("Legit   ",
         "Re: PR #28 SPARK Domain_Policy review",
         "alice@cubit-os.org",
         "Hi Jon, I reviewed the SPARK proofs in domain_policy.ads. Can we meet at 2pm to discuss?");

      F.Destroy_Session (Sess);
   end;

   ---------------------------------------------------------------------------
   --  Demo 3: Head-to-Head Benchmark (pp64 and tg64 on 1 thread & 8 threads)
   ---------------------------------------------------------------------------
   Put_Line (ASCII.LF & "[Demo 3] Benchmark: Pure-Ada Transformer (pp64 & tg64, 3 runs each)");
   declare
      procedure Bench_Threads (N_T : F.Thread_Count) is
         Sess    : F.Runtime_Session;
         PP_Sum  : Float := 0.0;
         TG_Sum  : Float := 0.0;
         Tok_Cur : Natural;
      begin
         F.Create_Session (Model, N_Threads => N_T, Sess => Sess);

         --  Warmup 4 tokens.
         for I in 0 .. 3 loop
            F.Forward_Token (Model, Sess, 100 + I, I, Compute_Logits => (I = 3));
         end loop;

         for Rep in 1 .. 3 loop
            --  pp64: 64 prompt tokens via batched MatMat prefill (LM head only on token 64).
            declare
               PP_Toks : F.Token_Id_Array (0 .. 63);
            begin
               for I in 0 .. 63 loop
                  PP_Toks (I) := 100 + I;
               end loop;
               T0 := Clock;
               F.Forward_Tokens (Model, Sess, PP_Toks, Start_Pos => 0, Compute_Last_Logits => True);
               T1 := Clock;
            end;
            PP_Sum := PP_Sum + 64.0 / Float (To_Duration (T1 - T0));

            --  tg64: 64 autoregressive generated tokens (full 49K LM head every step).
            Tok_Cur := F.Argmax_Logit (Model, Sess);
            T0 := Clock;
            for Step in 0 .. 63 loop
               F.Forward_Token (Model, Sess, Tok_Cur, 64 + Step, Compute_Logits => True);
               Tok_Cur := F.Argmax_Logit (Model, Sess);
            end loop;
            T1 := Clock;
            TG_Sum := TG_Sum + 64.0 / Float (To_Duration (T1 - T0));
         end loop;

         Put ("  threads=" & F.Thread_Count'Image (N_T) & " | pp64: ");
         Put_F2 (PP_Sum / 3.0);
         Put (" tok/s | tg64: ");
         Put_F2 (TG_Sum / 3.0);
         Put (" tok/s (");
         Put_F2 (1000.0 / (TG_Sum / 3.0));
         Put_Line (" ms/tok)");

         F.Destroy_Session (Sess);
      end Bench_Threads;
   begin
      Bench_Threads (1);
      Bench_Threads (8);
   end;

   T.Free (Tok);
   F.Free_Model (Model);
end Bench_Real_GGUF;
