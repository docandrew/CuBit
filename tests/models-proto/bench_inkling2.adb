-------------------------------------------------------------------------------
--  CuBit Models Prototype — Pure-Ada Inkling 2 Mini (26.4B MoE) Runner & Bench
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Memory-maps Inkling-2-Mini-Q4_K_M.gguf (16.27 GiB, 704 tensors), validates
--  every tensor bound via SPARK-proved 64-bit Models.GGUF, runs real English
--  generation via freestanding Pure-Ada Models.Inkling2_Core, and benchmarks
--  prompt prefill & token decode throughput.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Float_Text_IO;
with Ada.Real_Time; use Ada.Real_Time;
with Ada.Text_IO;   use Ada.Text_IO;
with Interfaces;    use Interfaces;
with Interfaces.C;
with Interfaces.C.Strings;
with System;
with System.Storage_Elements;
with Models;        use Models;
with Models.GGUF;
with Models.Inkling2_Core;
with Models.Tokenizer;

procedure Bench_Inkling2 is
   package G   renames Models.GGUF;
   package I2  renames Models.Inkling2_Core;
   package Tok renames Models.Tokenizer;
   use type G.Parse_Status;
   use type Interfaces.C.int;
   use type System.Address;

   --  POSIX mmap bindings (zero-copy mapping for 16+ GiB GGUF files).
   O_RDONLY    : constant Interfaces.C.int := 0;
   PROT_READ   : constant Interfaces.C.int := 1;
   MAP_PRIVATE : constant Interfaces.C.int := 2;

   function C_Open
     (Path  : Interfaces.C.Strings.chars_ptr;
      Flags : Interfaces.C.int) return Interfaces.C.int
     with Import, Convention => C, External_Name => "open";

   function C_Close (FD : Interfaces.C.int) return Interfaces.C.int
     with Import, Convention => C, External_Name => "close";

   function C_Mmap
     (Addr   : System.Address;
      Length : Interfaces.C.size_t;
      Prot   : Interfaces.C.int;
      Flags  : Interfaces.C.int;
      FD     : Interfaces.C.int;
      Offset : Interfaces.C.long) return System.Address
     with Import, Convention => C, External_Name => "mmap";

   function C_Munmap
     (Addr   : System.Address;
      Length : Interfaces.C.size_t) return Interfaces.C.int
     with Import, Convention => C, External_Name => "munmap";

   ----------------------------------------------------------------------------
   --  Lightweight spin-barrier Ada.Tasking pool for Models.Inkling2_Core
   ----------------------------------------------------------------------------
   Max_Pool : constant := 16;

   type Pad_15 is array (1 .. 15) of Unsigned_32;
   type Cache_Line_Atomic is record
      Val : Unsigned_32 := 0 with Atomic;
      Pad : Pad_15      := [others => 0];
   end record with Alignment => 64;

   type Done_Array is array (1 .. Max_Pool - 1) of Cache_Line_Atomic;

   Pool_N_Threads : Positive := 1;
   Pool_Ctx       : System.Address := System.Null_Address with Volatile;
   Pool_Fn        : I2.Worker_Slice_Proc := null with Volatile;
   Pool_Epoch     : Cache_Line_Atomic;
   Pool_Shutdown  : Boolean := False with Atomic;
   Pool_Done      : Done_Array;

   task type Pool_Worker (Id : Positive);
   type Pool_Worker_Access is access Pool_Worker;
   Workers : array (1 .. Max_Pool - 1) of Pool_Worker_Access := [others => null];

   task body Pool_Worker is
      Seen : Unsigned_32 := 0;
      Cur  : Unsigned_32;
   begin
      loop
         loop
            Cur := Pool_Epoch.Val;
            exit when Cur /= Seen or else Pool_Shutdown;
         end loop;
         exit when Pool_Shutdown;
         Seen := Cur;
         Pool_Fn (Pool_Ctx, Id, Pool_N_Threads);
         Pool_Done (Id).Val := Seen;
      end loop;
   end Pool_Worker;

   procedure Start_Pool (N : Positive) is
   begin
      Pool_N_Threads := N;
      Pool_Shutdown  := False;
      Pool_Epoch.Val := 0;
      for I in 1 .. N - 1 loop
         Pool_Done (I).Val := 0;
         Workers (I) := new Pool_Worker (I);
      end loop;
   end Start_Pool;

   procedure Stop_Pool is
   begin
      Pool_Shutdown := True;
      for I in 1 .. Pool_N_Threads - 1 loop
         if Workers (I) /= null then
            while not Workers (I)'Terminated loop
               delay 0.001;
            end loop;
            Workers (I) := null;
         end if;
      end loop;
   end Stop_Pool;

   procedure Run_Parallel_Ada
     (Ctx : System.Address;
      Fn  : I2.Worker_Slice_Proc)
   is
      Next_Ep : constant Unsigned_32 := Pool_Epoch.Val + 1;
   begin
      if Pool_N_Threads = 1 then
         Fn (Ctx, 0, 1);
         return;
      end if;
      Pool_Ctx       := Ctx;
      Pool_Fn        := Fn;
      Pool_Epoch.Val := Next_Ep;
      Fn (Ctx, 0, Pool_N_Threads);
      for I in 1 .. Pool_N_Threads - 1 loop
         while Pool_Done (I).Val /= Next_Ep loop
            null;
         end loop;
      end loop;
   end Run_Parallel_Ada;

   procedure Put_F2 (V : Float) is
   begin
      Ada.Float_Text_IO.Put (V, Fore => 1, Aft => 2, Exp => 0);
   end Put_F2;

   Default_Path : constant String :=
     "/home/doc/cubit-build-tmp/models-cache/Inkling-2-Mini-Q4_K_M.gguf";
   Model_Path   : constant String :=
     (if Ada.Command_Line.Argument_Count >= 1 then Ada.Command_Line.Argument (1)
      else Default_Path);
   N_Threads    : constant Positive :=
     (if Ada.Command_Line.Argument_Count >= 2 then Positive'Value (Ada.Command_Line.Argument (2))
      else 8);

   File_Size : Byte_Offset;
   C_Path    : Interfaces.C.Strings.chars_ptr;
   FD        : Interfaces.C.int;
   Map_Addr  : System.Address;
   Dummy_RC  : Interfaces.C.int;
   T0, T1    : Time;
   Parsed    : G.Parsed_GGUF;
   P_Stat    : G.Parse_Status;
   Model     : I2.Compiled_Model;
   BPE       : Tok.BPE_Tokenizer;
   Ok        : Boolean;
begin
   Put_Line ("========================================================================");
   Put_Line ("CuBit Pure-Ada Neural Engine — Inkling 2 Mini (26.4B MoE / Loop) Runner");
   Put_Line ("Model:   " & Model_Path);
   Put_Line ("Threads:" & Positive'Image (N_Threads));
   Put_Line ("========================================================================");

   T0 := Clock;
   File_Size := Byte_Offset (Ada.Directories.Size (Model_Path));
   C_Path    := Interfaces.C.Strings.New_String (Model_Path);
   FD        := C_Open (C_Path, O_RDONLY);
   Interfaces.C.Strings.Free (C_Path);
   if FD < 0 then
      Put_Line ("  [ERROR] Failed to open " & Model_Path);
      return;
   end if;
   Map_Addr := C_Mmap (System.Null_Address, Interfaces.C.size_t (File_Size),
                       PROT_READ, MAP_PRIVATE, FD, 0);
   Dummy_RC := C_Close (FD);
   pragma Unreferenced (Dummy_RC);
   if Map_Addr = System.Null_Address
     or else Map_Addr = System.Storage_Elements.To_Address (System.Storage_Elements.Integer_Address'Last)
   then
      Put_Line ("  [ERROR] mmap failed");
      return;
   end if;
   T1 := Clock;
   Put ("  [mmap] Mapped " & Byte_Offset'Image (File_Size) & " bytes in ");
   Put_F2 (Float (To_Duration (T1 - T0) * 1000.0));
   Put_Line (" ms");

   declare
      Data : Byte_Array (0 .. File_Size - 1) with Import, Address => Map_Addr;
   begin
      T0 := Clock;
      G.Parse (Data, Parsed, P_Stat);
      T1 := Clock;
      if P_Stat /= G.Parse_Ok then
         Put_Line ("  [ERROR] Models.GGUF.Parse failed: " & G.Parse_Status'Image (P_Stat));
         return;
      end if;
      Put ("  [SPARK GGUF] Verified " & Natural'Image (Parsed.Tensor_Count)
           & " tensors (arch=" & Parsed.Meta.Arch (1 .. Parsed.Meta.Arch_Len)
           & ", phys=" & Natural'Image (Parsed.Meta.N_Layers)
           & ", loop=" & Natural'Image (Parsed.Meta.Loop_Start)
           & ".." & Natural'Image (Parsed.Meta.Loop_End)
           & " x" & Natural'Image (Parsed.Meta.Loop_Count)
           & ", exp=" & Natural'Image (Parsed.Meta.Expert_Used)
           & "/" & Natural'Image (Parsed.Meta.Expert_Count)
           & ", vocab=" & Natural'Image (Parsed.Meta.Vocab_Unpadded) & ") in ");
      Put_F2 (Float (To_Duration (T1 - T0) * 1000.0));
      Put_Line (" ms");

      T0 := Clock;
      I2.Compile (Map_Addr, File_Size, Parsed, Max_Ctx => 512, Model => Model, Ok => Ok);
      if not Ok then
         Put_Line ("  [ERROR] Models.Inkling2_Core.Compile failed");
         return;
      end if;
      Tok.Load (BPE, Data, Parsed, Ok);
      T1 := Clock;
      if not Ok then
         Put_Line ("  [ERROR] Models.Tokenizer.Load failed");
         return;
      end if;
      Put ("  [Compile + BPE] Compiled " & Natural'Image (Model.N_Slots)
           & " virtual slots + " & Natural'Image (Tok.Vocab_Size (BPE))
           & " vocab & merges in ");
      Put_F2 (Float (To_Duration (T1 - T0) * 1000.0));
      Put_Line (" ms");
   end;

   Start_Pool (N_Threads);

   declare
      Sess   : I2.Runtime_Session;
      Prompt : constant String :=
        "<|message_system|><|content_text|>Thinking effort level: 0<|end_message|>" &
        "<|message_user|><|content_text|>What is a capability microkernel in two short sentences?<|end_message|>" &
        "<|message_model|><|content_text|>";
      Ids     : Tok.Int_Array (0 .. 255);
      N_In    : Natural;
      Pos     : Natural := 0;
      Next_Id : Natural;
      Gen_N   : Natural := 0;
      End_Msg : constant Natural := Tok.Find_Exact (BPE, "<|end_message|>");
   begin
      I2.Create_Session (Model, Sess, Run_Parallel_Ada'Unrestricted_Access);
      Tok.Encode (BPE, Prompt, Ids, N_In);
      Put_Line (ASCII.LF & "[Demo 1] Inkling 2 Mini Real English Generation ("
                & Positive'Image (N_Threads) & " Ada tasks, effort=0)");
      Put_Line ("  Prompt tokens:" & Natural'Image (N_In)
                & " | EOS=" & Natural'Image (Model.EOS_Id)
                & " | EndMsg=" & Natural'Image (End_Msg));
      Put ("  Output: ");

      T0 := Clock;
      declare
         Batch_Ids : I2.Token_Id_Array (0 .. N_In - 1);
      begin
         for I in 0 .. N_In - 1 loop
            Batch_Ids (I) := Ids (I);
         end loop;
         I2.Forward_Tokens (Model, Sess, Batch_Ids, Start_Pos => 0, Compute_Last_Logits => True);
         Pos := N_In;
      end;
      T1 := Clock;

      declare
         TG0 : constant Time := Clock;
         TG1 : Time;
      begin
         for Step in 1 .. 48 loop
            Next_Id := I2.Argmax_Logit (Model, Sess);
            exit when Next_Id = Model.EOS_Id or else Next_Id = End_Msg or else Next_Id = 0;
            Put (Tok.Decode_Token (BPE, Next_Id));
            Flush;
            Gen_N := Gen_N + 1;
            exit when Pos >= Model.Max_Ctx - 1;
            I2.Forward_Token (Model, Sess, Next_Id, Pos, Compute_Logits => True);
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

      --  Benchmark pp64 batched prefill
      I2.Zeroize_Session (Sess);
      declare
         PP64 : I2.Token_Id_Array (0 .. 63);
         P0   : Time;
         P1   : Time;
      begin
         for I in PP64'Range loop
            PP64 (I) := Ids (I mod N_In);
         end loop;
         P0 := Clock;
         I2.Forward_Tokens (Model, Sess, PP64, Start_Pos => 0, Compute_Last_Logits => True);
         P1 := Clock;
         Put ("  -> Batched MatMat pp64 (64 tok): ");
         Put_F2 (64.0 / Float (To_Duration (P1 - P0)));
         Put_Line (" tok/s");
      end;

      I2.Destroy_Session (Sess);
   end;

   Stop_Pool;
   I2.Free_Model (Model);
   Tok.Free (BPE);
   Dummy_RC := C_Munmap (Map_Addr, Interfaces.C.size_t (File_Size));
end Bench_Inkling2;
