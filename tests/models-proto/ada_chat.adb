-------------------------------------------------------------------------------
--  CuBit Pure-Ada Neural Engine — Quick Prompt Runner CLI
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Usage:
--    ada_chat [prompt1] [prompt2] ...
--    (uses SmolLM2-135M-Instruct-Q8_0.gguf by default; override with
--     CUBIT_GGUF_MODEL=/path/to/model.gguf)
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Float_Text_IO;
with Ada.Real_Time; use Ada.Real_Time;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;   use Ada.Text_IO;
with Models;        use Models;
with Models.GGUF;
with Models.Tokenizer;
with Models.Transformer_Fast;

procedure Ada_Chat is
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

   procedure Put_F1 (V : Float) is
   begin
      Ada.Float_Text_IO.Put (V, Fore => 1, Aft => 1, Exp => 0);
   end Put_F1;

   Default_Path : constant String :=
     "/home/doc/cubit-build-tmp/models-cache/SmolLM2-135M-Instruct-Q8_0.gguf";
   Model_Path : constant String :=
     (if Ada.Environment_Variables.Exists ("CUBIT_GGUF_MODEL")
      then Ada.Environment_Variables.Value ("CUBIT_GGUF_MODEL")
      else Default_Path);

   Weights : constant F.Byte_Array_Const_Access := Read_File (Model_Path);
   Parsed  : G.Parsed_GGUF;
   P_Stat  : G.Parse_Status;
   Model   : F.Compiled_Model;
   Tok     : T.BPE_Tokenizer;
   Sess    : F.Runtime_Session;
   Ok      : Boolean;

   procedure Run_Prompt (User_Prompt : String; Max_New : Positive := 96) is
      Full_Prompt : constant String :=
        "<|im_start|>system" & ASCII.LF &
        "You are a helpful, concise assistant." & ASCII.LF &
        "<|im_end|>" & ASCII.LF &
        "<|im_start|>user" & ASCII.LF &
        User_Prompt & ASCII.LF &
        "<|im_end|>" & ASCII.LF &
        "<|im_start|>assistant" & ASCII.LF;
      Ids     : T.Int_Array (0 .. 383);
      N_In    : Natural;
      Pos     : Natural := 0;
      Next_Id : Natural;
      Gen_N   : Natural := 0;
      T0, T1, T2 : Time;
   begin
      F.Zeroize_Session (Sess);
      T.Encode (Tok, Full_Prompt, Ids, N_In);

      Put_Line ("------------------------------------------------------------------------");
      Put_Line ("PROMPT: " & User_Prompt);
      Put ("OUTPUT: ");
      Flush;

      T0 := Clock;
      for I in 0 .. N_In - 1 loop
         F.Forward_Token (Model, Sess, Ids (I), Pos, Compute_Logits => (I = N_In - 1));
         Pos := Pos + 1;
      end loop;
      T1 := Clock;

      for Step in 1 .. Max_New loop
         Next_Id := F.Argmax_Logit (Model, Sess);
         exit when Next_Id = Model.EOS_Id or else Next_Id = 0;
         Put (T.Decode_Token (Tok, Next_Id));
         Flush;
         Gen_N := Gen_N + 1;
         exit when Pos >= Model.Max_Ctx - 1;
         F.Forward_Token (Model, Sess, Next_Id, Pos, Compute_Logits => True);
         Pos := Pos + 1;
      end loop;
      T2 := Clock;
      New_Line;

      Put ("  [stats: prefill " & Natural'Image (N_In) & " tok @ ");
      Put_F1 (Float (N_In) / Float (To_Duration (T1 - T0)));
      Put (" tok/s | decode " & Natural'Image (Gen_N) & " tok @ ");
      if Gen_N > 0 then
         Put_F1 (Float (Gen_N) / Float (To_Duration (T2 - T1)));
      else
         Put ("0.0");
      end if;
      Put_Line (" tok/s]");
   end Run_Prompt;

begin
   G.Parse (Weights.all, Parsed, P_Stat);
   if P_Stat /= G.Parse_Ok then
      Put_Line ("GGUF parse error: " & G.Parse_Status'Image (P_Stat));
      return;
   end if;
   F.Compile (Weights, Parsed, Max_Ctx => 512, Model => Model, Ok => Ok);
   if not Ok then
      Put_Line ("Model compile failed");
      return;
   end if;
   T.Load (Tok, Weights.all, Parsed, Ok);
   if not Ok then
      Put_Line ("Tokenizer load failed");
      return;
   end if;

   F.Create_Session (Model, N_Threads => 8, Sess => Sess);

   if Ada.Command_Line.Argument_Count > 0 then
      for A in 1 .. Ada.Command_Line.Argument_Count loop
         Run_Prompt (Ada.Command_Line.Argument (A));
      end loop;
   else
      Run_Prompt ("Write a haiku about formal verification and operating systems.");
      Run_Prompt ("Explain why Ada and SPARK are good for writing an OS kernel in 3 bullet points.");
      Run_Prompt ("Write a short Python function that checks if a number is prime.");
      Run_Prompt ("Summarize in one sentence: The server lost power at 02:14 UTC, failed over to the replica in 4 seconds, and no transactions were lost.");
      Run_Prompt ("Give me 3 creative names for a microkernel desktop mail client.");
   end if;

   F.Destroy_Session (Sess);
   T.Free (Tok);
   F.Free_Model (Model);
end Ada_Chat;
