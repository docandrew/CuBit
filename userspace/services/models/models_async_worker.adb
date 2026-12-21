-------------------------------------------------------------------------------
--  CuBit models.svc — Library-Level Async Generation & Streaming Worker
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Atomics;
with CuBit.Deadlines;
with CuBit.Futex_Locks;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.Waits;
with Cubit_MatVec_Pool;
with Models.GPU_Shield;
with Models_GPU_Backend;

package body Models_Async_Worker is
   package GS renames Models.GPU_Shield;
   use type GS.GPU_Access_Mode;
   use type Llm_Client.Exchange_Status;
   use type MC.Stream_Stop_Reason;

   Bound_Job  : Job_State_Access := null;
   Wake_Event : CuBit.Futex_Locks.Event;

   procedure Copy_Bounded (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Copy_Bounded;

   function Current_State (Job : Job_State) return Unsigned_32 is
     (CuBit.Atomics.Load_Acquire_32 (Job.Worker_State'Address));

   function Abort_Pending (Job : Job_State) return Boolean is
     (CuBit.Atomics.Load_Acquire_32 (Job.Abort_Code'Address) /= 0);

   function Abort_Reason (Job : Job_State) return MC.Stream_Stop_Reason is
     (MC.Stop_Reason_From_Code
        (Unsigned_64 (CuBit.Atomics.Load_Acquire_32 (Job.Abort_Code'Address))));

   function Tokens_Generated (Job : Job_State) return Unsigned_64 is
     (Unsigned_64 (CuBit.Atomics.Load_Acquire_32 (Job.Gen_Tokens'Address)));

   function Elapsed_Milliseconds (Job : Job_State) return Unsigned_64 is
     (Unsigned_64 (CuBit.Atomics.Load_Acquire_32 (Job.Elapsed_Ms'Address)));

   function Ring_Available (Job : Job_State) return Unsigned_32 is
      Head : constant Unsigned_32 :=
        CuBit.Atomics.Load_32 (Job.Ring_Head'Address, CuBit.Atomics.Relaxed);
      Tail : constant Unsigned_32 :=
        CuBit.Atomics.Load_Acquire_32 (Job.Ring_Tail'Address);
   begin
      return Tail - Head;
   end Ring_Available;

   procedure Pop_Ring_Into_Window
     (Job   : in out Job_State;
      Count : out Natural)
   is
      Head  : constant Unsigned_32 :=
        CuBit.Atomics.Load_32 (Job.Ring_Head'Address, CuBit.Atomics.Relaxed);
      Tail  : constant Unsigned_32 :=
        CuBit.Atomics.Load_Acquire_32 (Job.Ring_Tail'Address);
      Avail : constant Unsigned_32 := Tail - Head;
      Limit : constant Natural :=
        Natural'Min (MC.Stream_Max_Chunk_Bytes, Job.Window_Bytes);
      Take  : constant Natural :=
        Natural'Min (Natural (Unsigned_32'Min (Avail, Unsigned_32 (Limit))), Limit);
   begin
      Count := Take;
      if Take = 0 or else System."=" (Job.Window_Base, System.Null_Address) then
         Count := 0;
         return;
      end if;
      declare
         Dst : array (0 .. Take - 1) of Unsigned_8 with Import, Address => Job.Window_Base;
      begin
         for I in 0 .. Take - 1 loop
            declare
               Idx : constant Positive :=
                 Positive (((Head + Unsigned_32 (I)) and Stream_Ring_Mask) + 1);
            begin
               Dst (I) := Unsigned_8 (Character'Pos (Job.Ring_Data (Idx)));
            end;
         end loop;
      end;
      CuBit.Atomics.Store_Release_32 (Job.Ring_Head'Address, Head + Unsigned_32 (Take));
   end Pop_Ring_Into_Window;

   procedure Push_Ring_Text (J : in out Job_State; Text : String; Allow_LF : Boolean) is
      Tail   : Unsigned_32;
      Head   : Unsigned_32;
      Idx    : Positive;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      for C of Text loop
         declare
            Ch : constant Character :=
              (if C in ' ' .. '~' then C
               elsif Allow_LF and then C = ASCII.LF then ASCII.LF
               else ' ');
         begin
            loop
               if Abort_Pending (J) then
                  return;
               end if;
               Tail := CuBit.Atomics.Load_32 (J.Ring_Tail'Address, CuBit.Atomics.Relaxed);
               Head := CuBit.Atomics.Load_Acquire_32 (J.Ring_Head'Address);
               if Tail - Head < Unsigned_32 (Stream_Ring_Size) then
                  Idx := Positive ((Tail and Stream_Ring_Mask) + 1);
                  J.Ring_Data (Idx) := Ch;
                  CuBit.Atomics.Store_Release_32 (J.Ring_Tail'Address, Tail + 1);
                  exit;
               end if;
               Ignore := CuBit.Waits.Sleep_For (2);
            end loop;
         end;
      end loop;
   end Push_Ring_Text;

   procedure Assemble_Chat_Prompt
     (J         : in out Job_State;
      Im_Start  : Natural;
      Im_End    : Natural;
      Total_Len : out Natural)
   is
      Pos : Natural := 0;

      procedure Append_S (S : String) is
         Room : constant Natural := J.Chat_Buf'Length - Pos;
         Take : constant Natural := Natural'Min (S'Length, Room);
      begin
         if Take > 0 then
            J.Chat_Buf (Pos + 1 .. Pos + Take) := S (S'First .. S'First + Take - 1);
            Pos := Pos + Take;
         end if;
      end Append_S;
   begin
      if Im_Start /= Natural'Last and then Im_End /= Natural'Last then
         Append_S ("<|im_start|>system");
         Append_S ([1 => ASCII.LF]);
         Append_S (J.Sys_Prompt (1 .. J.Sys_Len));
         Append_S ("<|im_end|>");
         Append_S ([1 => ASCII.LF]);
         Append_S ("<|im_start|>user");
         Append_S ([1 => ASCII.LF]);
         Append_S (J.User_Prompt (1 .. J.User_Len));
         Append_S ("<|im_end|>");
         Append_S ([1 => ASCII.LF]);
         Append_S ("<|im_start|>assistant");
         Append_S ([1 => ASCII.LF]);
      else
         Append_S (J.User_Prompt (1 .. J.User_Len));
      end if;
      Total_Len := Pos;
   end Assemble_Chat_Prompt;

   procedure Run_Local_Inkling2_Job (J : in out Job_State) is
      Is_Stream  : constant Boolean := (J.Kind = Job_Stream_Local);
      Model      : I2.Compiled_Model renames J.Ext_Ink_Model.all;
      Tokenizer  : Tok.BPE_Tokenizer renames J.Ext_Tok.all;
      Sess       : I2.Runtime_Session renames J.Ext_Ink_Sess.all;
      End_Msg    : constant Natural := Tok.Find_Exact (Tokenizer, "<|end_message|>");
      Chat_Len   : Natural := 0;
      P_Count    : Natural := 0;
      Max_Gen    : Natural := J.Max_New;
      Next_Tok   : Natural := 0;
      Pos        : Natural := 0;
      Gen_Count  : Natural := 0;
      T0, T1     : Unsigned_64;
      Aborted    : Boolean := False;
      Hit_EOS    : Boolean := False;
      GPU_Mode   : GS.GPU_Access_Mode := GS.CPU_Only;
      GPU_OK     : Boolean := False;
      GPU_Scrub  : Boolean := False;

      procedure Append_S (S : String) is
         Room : constant Natural := J.Chat_Buf'Length - Chat_Len;
         Take : constant Natural := Natural'Min (S'Length, Room);
      begin
         if Take > 0 then
            J.Chat_Buf (Chat_Len + 1 .. Chat_Len + Take) := S (S'First .. S'First + Take - 1);
            Chat_Len := Chat_Len + Take;
         end if;
      end Append_S;
   begin
      J.Sync_Out_Text  := [others => ' '];
      J.Sync_Out_Len   := 0;
      J.Sync_Succeeded := False;
      J.Zeroized       := False;
      J.Stop_Reason    := MC.Stop_Running;
      Copy_Bounded (J.Detail, J.Detail_Len, "ok");

      if End_Msg /= Natural'Last then
         Append_S ("<|message_system|><|content_text|>Thinking effort level: 0");
         if J.Sys_Len > 0 then
            Append_S ([1 => ASCII.LF]);
            Append_S (J.Sys_Prompt (1 .. J.Sys_Len));
         end if;
         Append_S ("<|end_message|><|message_user|><|content_text|>");
         Append_S (J.User_Prompt (1 .. J.User_Len));
         Append_S ("<|end_message|><|message_model|><|content_text|>");
      else
         Append_S (J.User_Prompt (1 .. J.User_Len));
      end if;

      Tok.Encode (Tokenizer, J.Chat_Buf (1 .. Chat_Len), J.Prompt_Ids, P_Count);
      if P_Count = 0 then
         J.Prompt_Ids (0) := Model.BOS_Id;
         P_Count := 1;
      end if;
      if Max_Gen >= Model.Max_Ctx then
         Max_Gen := (if Model.Max_Ctx > 1 then Model.Max_Ctx - 1 else 1);
      end if;
      if P_Count + Max_Gen >= Model.Max_Ctx then
         P_Count := Natural'Max (1, Model.Max_Ctx - Max_Gen - 1);
      end if;

      T0 := CuBit.Monotonic.Milliseconds;
      Models_GPU_Backend.Begin_Inference (J.Mode_Shielded, GPU_Mode);

      if GPU_Mode /= GS.CPU_Only then
         Copy_Bounded
           (J.Detail, J.Detail_Len,
            (if GPU_Mode = GS.Exclusive_Shielded_GPU
             then Models_GPU_Backend.Backend_Tag & "-shielded"
             else Models_GPU_Backend.Backend_Tag));
         declare
            P_Off : Natural := 0;
         begin
            while P_Off < P_Count loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               declare
                  Chunk_Len : constant Positive := Natural'Min (32, P_Count - P_Off);
                  Chunk     : I2.Token_Id_Array (0 .. Chunk_Len - 1);
               begin
                  for K in 0 .. Chunk_Len - 1 loop
                     Chunk (K) := J.Prompt_Ids (P_Off + K);
                  end loop;
                  Models_GPU_Backend.Forward_Inkling2_Tokens
                    (Model               => Model,
                     Sess                => Sess,
                     Tokens              => Chunk,
                     Start_Pos           => P_Off,
                     Compute_Last_Logits => (P_Off + Chunk_Len = P_Count),
                     Argmax_Token        => Next_Tok,
                     OK                  => GPU_OK);
                  if not GPU_OK then
                     Aborted := True;
                     exit;
                  end if;
                  P_Off := P_Off + Chunk_Len;
               end;
            end loop;
         end;

         if not Aborted and then GPU_OK then
            Pos := P_Count;
            for Step in 1 .. Max_Gen loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               if Next_Tok = Model.EOS_Id
                 or else (End_Msg /= Natural'Last and then Next_Tok = End_Msg)
               then
                  Hit_EOS := True;
                  exit;
               end if;
               Gen_Count := Gen_Count + 1;
               declare
                  Piece : constant String := Tok.Decode_Token (Tokenizer, Next_Tok);
               begin
                  if Is_Stream then
                     Push_Ring_Text (J, Piece, Allow_LF => True);
                  else
                     for C of Piece loop
                        exit when J.Sync_Out_Len >= J.Sync_Out_Text'Length;
                        J.Sync_Out_Len := J.Sync_Out_Len + 1;
                        J.Sync_Out_Text (J.Sync_Out_Len) := (if C in ' ' .. '~' then C else ' ');
                     end loop;
                  end if;
               end;
               T1 := CuBit.Monotonic.Milliseconds;
               CuBit.Atomics.Store_Release_32 (J.Gen_Tokens'Address, Unsigned_32 (Gen_Count));
               CuBit.Atomics.Store_Release_32
                 (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));
               exit when Step = Max_Gen or else Pos >= Model.Max_Ctx - 1;
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               Models_GPU_Backend.Forward_Inkling2_Token
                 (Model          => Model,
                  Sess           => Sess,
                  Token          => Next_Tok,
                  Pos            => Pos,
                  Compute_Logits => True,
                  Argmax_Token   => Next_Tok,
                  OK             => GPU_OK);
               if not GPU_OK then
                  Aborted := True;
                  exit;
               end if;
               Pos := Pos + 1;
            end loop;
         end if;

         Models_GPU_Backend.End_Inference
           (Active_Mode   => GPU_Mode,
            Force_Zeroize => J.Mode_Shielded or else Aborted,
            Scrubbed      => GPU_Scrub);
      else
         Cubit_MatVec_Pool.Begin_Burst;
         declare
            P_Off : Natural := 0;
         begin
            while P_Off < P_Count loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               declare
                  Chunk_Len : constant Positive := Natural'Min (I2.Max_Batch, P_Count - P_Off);
                  Chunk     : I2.Token_Id_Array (0 .. Chunk_Len - 1);
               begin
                  for K in 0 .. Chunk_Len - 1 loop
                     Chunk (K) := J.Prompt_Ids (P_Off + K);
                  end loop;
                  I2.Forward_Tokens
                    (Model               => Model,
                     Sess                => Sess,
                     Tokens              => Chunk,
                     Start_Pos           => P_Off,
                     Compute_Last_Logits => (P_Off + Chunk_Len = P_Count));
                  P_Off := P_Off + Chunk_Len;
               end;
            end loop;
         end;
         if not Aborted then
            Next_Tok := I2.Argmax_Logit (Model, Sess);
            Pos      := P_Count;
            for Step in 1 .. Max_Gen loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               if Next_Tok = Model.EOS_Id
                 or else (End_Msg /= Natural'Last and then Next_Tok = End_Msg)
               then
                  Hit_EOS := True;
                  exit;
               end if;
               Gen_Count := Gen_Count + 1;
               declare
                  Piece : constant String := Tok.Decode_Token (Tokenizer, Next_Tok);
               begin
                  if Is_Stream then
                     Push_Ring_Text (J, Piece, Allow_LF => True);
                  else
                     for C of Piece loop
                        exit when J.Sync_Out_Len >= J.Sync_Out_Text'Length;
                        J.Sync_Out_Len := J.Sync_Out_Len + 1;
                        J.Sync_Out_Text (J.Sync_Out_Len) := (if C in ' ' .. '~' then C else ' ');
                     end loop;
                  end if;
               end;
               T1 := CuBit.Monotonic.Milliseconds;
               CuBit.Atomics.Store_Release_32 (J.Gen_Tokens'Address, Unsigned_32 (Gen_Count));
               CuBit.Atomics.Store_Release_32
                 (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));
               exit when Step = Max_Gen or else Pos >= Model.Max_Ctx - 1;
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               I2.Forward_Token (Model, Sess, Next_Tok, Pos, Compute_Logits => True);
               Next_Tok := I2.Argmax_Logit (Model, Sess);
               Pos      := Pos + 1;
            end loop;
         end if;
         Cubit_MatVec_Pool.End_Burst;
      end if;

      T1 := CuBit.Monotonic.Milliseconds;
      CuBit.Atomics.Store_Release_32 (J.Gen_Tokens'Address, Unsigned_32 (Gen_Count));
      CuBit.Atomics.Store_Release_32
        (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));

      if Aborted then
         J.Stop_Reason := (if Abort_Pending (J) then Abort_Reason (J) else MC.Stop_Error);
         Copy_Bounded (J.Detail, J.Detail_Len, MC.Stop_Reason_Name (J.Stop_Reason));
      elsif Hit_EOS then
         J.Stop_Reason    := MC.Stop_Completed;
         J.Sync_Succeeded := True;
      else
         J.Stop_Reason    := MC.Stop_Max_Tokens;
         J.Sync_Succeeded := True;
      end if;

      J.Chat_Buf := [others => ' '];
      if J.Mode_Shielded or else Aborted or else GPU_Scrub then
         I2.Zeroize_Session (Sess);
         J.Zeroized := True;
      end if;
   end Run_Local_Inkling2_Job;

   procedure Run_Local_Job (J : in out Job_State) is
      Is_Stream  : constant Boolean := (J.Kind = Job_Stream_Local);
      Model      : TC.Compiled_Model renames J.Ext_Model.all;
      Tokenizer  : Tok.BPE_Tokenizer renames J.Ext_Tok.all;
      Sess       : TC.Runtime_Session renames J.Ext_Sess.all;
      Im_Start   : constant Natural := Tok.Find_Exact (Tokenizer, "<|im_start|>");
      Im_End     : constant Natural := Tok.Find_Exact (Tokenizer, "<|im_end|>");
      Chat_Len   : Natural := 0;
      P_Count    : Natural := 0;
      Max_Gen    : Natural := J.Max_New;
      Next_Tok   : Natural := 0;
      Pos        : Natural := 0;
      Gen_Count  : Natural := 0;
      T0, T1      : Unsigned_64;
      Aborted     : Boolean := False;
      Hit_EOS     : Boolean := False;
      Batch_Step  : constant Positive := 16;
      GPU_Mode    : GS.GPU_Access_Mode := GS.CPU_Only;
      GPU_OK      : Boolean := False;
      GPU_Scrub   : Boolean := False;
   begin
      J.Sync_Out_Text  := [others => ' '];
      J.Sync_Out_Len   := 0;
      J.Sync_Succeeded := False;
      J.Zeroized       := False;
      J.Stop_Reason    := MC.Stop_Running;
      Copy_Bounded (J.Detail, J.Detail_Len, "ok");

      Assemble_Chat_Prompt (J, Im_Start, Im_End, Chat_Len);

      Tok.Encode (Tokenizer, J.Chat_Buf (1 .. Chat_Len), J.Prompt_Ids, P_Count);
      if P_Count = 0 then
         J.Prompt_Ids (0) := Model.BOS_Id;
         P_Count := 1;
      end if;
      if Max_Gen >= Model.Max_Ctx then
         Max_Gen := (if Model.Max_Ctx > 1 then Model.Max_Ctx - 1 else 1);
      end if;
      if P_Count + Max_Gen >= Model.Max_Ctx then
         P_Count := Natural'Max (1, Model.Max_Ctx - Max_Gen - 1);
      end if;
      for I in 0 .. P_Count - 1 loop
         J.Token_Ids (I) := J.Prompt_Ids (I);
      end loop;

      T0 := CuBit.Monotonic.Milliseconds;
      Models_GPU_Backend.Begin_Inference (J.Mode_Shielded, GPU_Mode);

      if GPU_Mode /= GS.CPU_Only then
         --  Vulkan GPU Compute path (Exclusive_Shielded_GPU for Local_Shielded
         --  with driver 0x0A38 lease, or Shared_GPU for Local_Standard).
         Copy_Bounded
           (J.Detail, J.Detail_Len,
            (if GPU_Mode = GS.Exclusive_Shielded_GPU
             then Models_GPU_Backend.Backend_Tag & "-shielded"
             else Models_GPU_Backend.Backend_Tag));
         declare
            Off : Natural := 0;
         begin
            while Off < P_Count loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               declare
                  Chunk_N : constant Positive := Positive'Min (Batch_Step, P_Count - Off);
                  Is_Last : constant Boolean := (Off + Chunk_N = P_Count);
               begin
                  Models_GPU_Backend.Forward_Tokens
                    (Model               => Model,
                     Sess                => Sess,
                     Tokens              => J.Token_Ids (Off .. Off + Chunk_N - 1),
                     Start_Pos           => Off,
                     Compute_Last_Logits => Is_Last,
                     Argmax_Token        => Next_Tok,
                     OK                  => GPU_OK);
                  if not GPU_OK then
                     Aborted := True;
                     exit;
                  end if;
                  Off := Off + Chunk_N;
               end;
            end loop;
         end;

         if not Aborted and then GPU_OK then
            Pos := P_Count;
            for Step in 1 .. Max_Gen loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               if Next_Tok = Model.EOS_Id
                 or else (Im_End /= Natural'Last and then Next_Tok = Im_End)
               then
                  Hit_EOS := True;
                  exit;
               end if;

               Gen_Count := Gen_Count + 1;
               declare
                  Piece : constant String := Tok.Decode_Token (Tokenizer, Next_Tok);
               begin
                  if Is_Stream then
                     Push_Ring_Text (J, Piece, Allow_LF => True);
                  else
                     for C of Piece loop
                        exit when J.Sync_Out_Len >= J.Sync_Out_Text'Length;
                        J.Sync_Out_Len := J.Sync_Out_Len + 1;
                        J.Sync_Out_Text (J.Sync_Out_Len) := (if C in ' ' .. '~' then C else ' ');
                     end loop;
                  end if;
               end;

               T1 := CuBit.Monotonic.Milliseconds;
               CuBit.Atomics.Store_Release_32 (J.Gen_Tokens'Address, Unsigned_32 (Gen_Count));
               CuBit.Atomics.Store_Release_32
                 (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));

               exit when Step = Max_Gen or else Pos >= Model.Max_Ctx - 1;
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               Models_GPU_Backend.Forward_Token
                 (Model          => Model,
                  Sess           => Sess,
                  Token          => Next_Tok,
                  Pos            => Pos,
                  Compute_Logits => True,
                  Argmax_Token   => Next_Tok,
                  OK             => GPU_OK);
               if not GPU_OK then
                  Aborted := True;
                  exit;
               end if;
               Pos := Pos + 1;
            end loop;
         end if;

         Models_GPU_Backend.End_Inference
           (Active_Mode   => GPU_Mode,
            Force_Zeroize => J.Mode_Shielded or else Aborted,
            Scrubbed      => GPU_Scrub);
      else
         Cubit_MatVec_Pool.Begin_Burst;

         declare
            Off : Natural := 0;
         begin
            while Off < P_Count loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               declare
                  Chunk_N : constant Positive := Positive'Min (Batch_Step, P_Count - Off);
                  Is_Last : constant Boolean := (Off + Chunk_N = P_Count);
               begin
                  TC.Forward_Tokens
                    (Model               => Model,
                     Sess                => Sess,
                     Tokens              => J.Token_Ids (Off .. Off + Chunk_N - 1),
                     Start_Pos           => Off,
                     Compute_Last_Logits => Is_Last);
                  Off := Off + Chunk_N;
               end;
            end loop;
         end;

         if not Aborted then
            Next_Tok := TC.Argmax_Logit (Model, Sess);
            Pos      := P_Count;

            for Step in 1 .. Max_Gen loop
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               if Next_Tok = Model.EOS_Id
                 or else (Im_End /= Natural'Last and then Next_Tok = Im_End)
               then
                  Hit_EOS := True;
                  exit;
               end if;

               Gen_Count := Gen_Count + 1;
               declare
                  Piece : constant String := Tok.Decode_Token (Tokenizer, Next_Tok);
               begin
                  if Is_Stream then
                     Push_Ring_Text (J, Piece, Allow_LF => True);
                  else
                     for C of Piece loop
                        exit when J.Sync_Out_Len >= J.Sync_Out_Text'Length;
                        J.Sync_Out_Len := J.Sync_Out_Len + 1;
                        J.Sync_Out_Text (J.Sync_Out_Len) := (if C in ' ' .. '~' then C else ' ');
                     end loop;
                  end if;
               end;

               T1 := CuBit.Monotonic.Milliseconds;
               CuBit.Atomics.Store_Release_32 (J.Gen_Tokens'Address, Unsigned_32 (Gen_Count));
               CuBit.Atomics.Store_Release_32
                 (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));

               exit when Step = Max_Gen or else Pos >= Model.Max_Ctx - 1;
               if Abort_Pending (J) then
                  Aborted := True;
                  exit;
               end if;
               TC.Forward_Token (Model, Sess, Next_Tok, Pos, True);
               Next_Tok := TC.Argmax_Logit (Model, Sess);
               Pos      := Pos + 1;
            end loop;
         end if;

         Cubit_MatVec_Pool.End_Burst;
      end if;

      T1 := CuBit.Monotonic.Milliseconds;
      CuBit.Atomics.Store_Release_32 (J.Gen_Tokens'Address, Unsigned_32 (Gen_Count));
      CuBit.Atomics.Store_Release_32
        (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));

      if Aborted then
         J.Stop_Reason := (if Abort_Pending (J) then Abort_Reason (J) else MC.Stop_Error);
         Copy_Bounded (J.Detail, J.Detail_Len, MC.Stop_Reason_Name (J.Stop_Reason));
      elsif Hit_EOS then
         J.Stop_Reason    := MC.Stop_Completed;
         J.Sync_Succeeded := True;
      else
         J.Stop_Reason    := MC.Stop_Max_Tokens;
         J.Sync_Succeeded := True;
      end if;

      J.Chat_Buf := [others => ' '];
      if J.Mode_Shielded or else Aborted or else GPU_Scrub then
         TC.Zeroize_Session (Sess);
         J.Zeroized := True;
      end if;
   end Run_Local_Job;

   procedure Run_Cloud_Job (J : in out Job_State) is
      Is_Stream : constant Boolean := (J.Kind = Job_Stream_Cloud);
      T0, T1    : Unsigned_64;
      St        : Llm_Client.Exchange_Status := Llm_Client.Err_Ipc_Failed;
      CLen      : Natural := 0;
      Done      : Boolean := False;
      Tok_Est   : Natural := 0;
      Ignore_W  : Unsigned_64;
      pragma Unreferenced (Ignore_W);
   begin
      J.Sync_Out_Text  := [others => ' '];
      J.Sync_Out_Len   := 0;
      J.Sync_Succeeded := False;
      J.Zeroized       := False;
      J.Stop_Reason    := MC.Stop_Running;
      Copy_Bounded (J.Detail, J.Detail_Len, "cloud.llm-flagship");

      T0 := CuBit.Monotonic.Milliseconds;
      Llm_Client.Start_Stream
        (Sess         => J.Cloud_Sess,
         Endpoint     => J.Llm_Endpoint,
         Model_Name   => "claude-sonnet-4-6",
         System_Text  => J.Sys_Prompt (1 .. J.Sys_Len),
         User_Prompt  => J.User_Prompt (1 .. J.User_Len),
         Max_Tokens   => J.Max_New,
         Cost_Ceiling => J.Caller_Env.Cost_Ceiling,
         Status       => St,
         Detail       => J.Detail,
         Detail_Len   => J.Detail_Len);
      if St /= Llm_Client.Exchange_Ok then
         J.Stop_Reason := (if St = Llm_Client.Err_Refused then MC.Stop_Denied else MC.Stop_Error);
         return;
      end if;

      loop
         if Abort_Pending (J) then
            Llm_Client.Cancel_Stream (J.Cloud_Sess);
            J.Stop_Reason := Abort_Reason (J);
            J.Zeroized    := True;
            Copy_Bounded (J.Detail, J.Detail_Len, MC.Stop_Reason_Name (J.Stop_Reason));
            T1 := CuBit.Monotonic.Milliseconds;
            CuBit.Atomics.Store_Release_32
              (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));
            return;
         end if;

         Llm_Client.Poll_Stream
           (Sess         => J.Cloud_Sess,
            Chunk        => J.Cloud_Chunk,
            Chunk_Len    => CLen,
            Done         => Done,
            Final_Status => St,
            Detail       => J.Detail,
            Detail_Len   => J.Detail_Len);

         if CLen > 0 then
            Tok_Est := Tok_Est + Natural'Max (1, CLen / 4);
            if Is_Stream then
               Push_Ring_Text (J, J.Cloud_Chunk (1 .. CLen), Allow_LF => True);
            else
               for I in 1 .. CLen loop
                  exit when J.Sync_Out_Len >= J.Sync_Out_Text'Length;
                  declare
                     C : constant Character := J.Cloud_Chunk (I);
                  begin
                     J.Sync_Out_Len := J.Sync_Out_Len + 1;
                     J.Sync_Out_Text (J.Sync_Out_Len) := (if C in ' ' .. '~' then C else ' ');
                  end;
               end loop;
            end if;
            T1 := CuBit.Monotonic.Milliseconds;
            CuBit.Atomics.Store_Release_32 (J.Gen_Tokens'Address, Unsigned_32 (Tok_Est));
            CuBit.Atomics.Store_Release_32
              (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));
         end if;

         if Done then
            T1 := CuBit.Monotonic.Milliseconds;
            if J.Cloud_Sess.Output_Tokens > 0 then
               CuBit.Atomics.Store_Release_32
                 (J.Gen_Tokens'Address, Unsigned_32 (J.Cloud_Sess.Output_Tokens));
            end if;
            CuBit.Atomics.Store_Release_32
              (J.Elapsed_Ms'Address, Unsigned_32 (Unsigned_64'Max (1, T1 - T0)));
            Llm_Client.Close_Stream (J.Cloud_Sess);
            if St = Llm_Client.Exchange_Ok then
               J.Stop_Reason    := MC.Stop_Completed;
               J.Sync_Succeeded := True;
               Copy_Bounded (J.Detail, J.Detail_Len, "cloud.llm-flagship");
            elsif St = Llm_Client.Exchange_Cancelled then
               J.Stop_Reason := MC.Stop_Cancelled;
               J.Zeroized    := True;
            else
               J.Stop_Reason := MC.Stop_Error;
            end if;
            return;
         end if;

         if CLen = 0 then
            Ignore_W := CuBit.Waits.Sleep_For (10);
         end if;
      end loop;
   end Run_Cloud_Job;

   procedure Worker_Entry (Arg : Unsigned_64) is
      pragma Unreferenced (Arg);
      Seen     : Unsigned_32;
      Ignore_W : Boolean;
      pragma Unreferenced (Ignore_W);
   begin
      loop
         while CuBit.Atomics.Load_Acquire_32 (Bound_Job.Worker_State'Address) /= Worker_Running loop
            Seen := CuBit.Futex_Locks.Current (Wake_Event);
            exit when CuBit.Atomics.Load_Acquire_32 (Bound_Job.Worker_State'Address) = Worker_Running;
            Ignore_W := CuBit.Futex_Locks.Wait (Wake_Event, Seen, CuBit.Deadlines.Forever);
         end loop;

         case Bound_Job.Kind is
            when Job_Stream_Local | Job_Sync_Local_Gen =>
               if Bound_Job.Is_Inkling2 then
                  Run_Local_Inkling2_Job (Bound_Job.all);
               else
                  Run_Local_Job (Bound_Job.all);
               end if;
            when Job_Stream_Cloud | Job_Sync_Cloud_Gen =>
               Run_Cloud_Job (Bound_Job.all);
            when Job_Sync_Load_GGUF =>
               if Bound_Job.Load_Runner /= null then
                  Bound_Job.Load_Runner.all;
               end if;
            when Job_None =>
               null;
         end case;

         CuBit.Atomics.Store_Release_32 (Bound_Job.Worker_State'Address, Worker_Done);
      end loop;
   end Worker_Entry;

   procedure Worker_Entry_C (Arg : Unsigned_64)
     with Convention => C;

   procedure Worker_Entry_C (Arg : Unsigned_64) is
   begin
      Worker_Entry (Arg);
   end Worker_Entry_C;

   procedure Start (Job : not null Job_State_Access; Started : out Boolean) is
   begin
      Bound_Job := Job;
      Models_GPU_Backend.Start_Worker_Thread (Worker_Entry_C'Access, 0, Started);
      if not Started then
         CuBit.Threads.Start (Worker_Entry'Access, 0, Started);
      end if;
   end Start;

   procedure Wake (Job : in out Job_State) is
   begin
      Job.Active        := True;
      Job.Done_Since_Ms := 0;
      Job.Zeroized      := False;
      Job.Stop_Reason   := MC.Stop_Running;
      CuBit.Atomics.Store_Release_32 (Job.Abort_Code'Address, 0);
      CuBit.Atomics.Store_Release_32 (Job.Gen_Tokens'Address, 0);
      CuBit.Atomics.Store_Release_32 (Job.Elapsed_Ms'Address, 1);
      CuBit.Atomics.Store_Release_32 (Job.Ring_Head'Address, 0);
      CuBit.Atomics.Store_Release_32 (Job.Ring_Tail'Address, 0);
      CuBit.Atomics.Store_Release_32 (Job.Worker_State'Address, Worker_Running);
      CuBit.Futex_Locks.Signal (Wake_Event);
   end Wake;

   procedure Request_Abort (Job : in out Job_State; Reason : MC.Stream_Stop_Reason) is
   begin
      CuBit.Atomics.Store_Release_32
        (Job.Abort_Code'Address,
         Unsigned_32 (MC.Stream_Stop_Reason'Enum_Rep (Reason)));
   end Request_Abort;

end Models_Async_Worker;
