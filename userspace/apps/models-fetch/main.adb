------------------------------------------------------------------------------
--  CuBit models-fetch.app — Capability-Scoped Pinned GGUF HTTPS Fetcher
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Downloads curated GGUF model weights over HTTPS via tls.svc
--  (scoped strictly to huggingface.co:443), incrementally computes FIPS 140-3
--  SHA-256 via SPARKTLSCrypto.Hashing.SHA256, verifies against SPARK-proved
--  Models.Catalog.Verify_GGUF_Pin, and atomically commits into @system/models/
--  ONLY when the pinned digest matches.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Filesystems;
with CuBit.Filesystem_Queues;
with CuBit.Filesystem_Sessions;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.TLS_Protocol;
with Models;
with Models.Catalog;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;
with Startup;

procedure Main is
   use ASCII;
   package Cat   renames Models.Catalog;
   package Files renames CuBit.Filesystems;
   package FQ    renames CuBit.Filesystem_Queues;
   package FS    renames CuBit.Filesystem_Sessions;
   package H     renames CuBit.Handles;
   package SHA   renames SPARKTLSCrypto.Hashing.SHA256;

   use type Cat.Pin_Check_Result;
   use type Files.Open_Options;
   use type FS.Token;
   use type FS.Wait_Result;

   DATA_BUF_PAGES : constant := 16; -- 64 KiB HTTPS chunk buffer
   DATA_BUF_SIZE  : constant := DATA_BUF_PAGES * 4096;
   FS_ARENA_PAGES : constant := 18; -- 72 KiB (path + 64 KiB write window)
   PATH_AT        : constant Unsigned_64 := 0;
   DATA_AT        : constant Unsigned_64 := 4096;

   TARGET_FILE    : constant String := "smollm2-135m-q8_0.gguf";
   STAGE_PATH     : constant String := "@system/models/.smollm2-135m-q8_0.gguf.part";
   FINAL_PATH     : constant String := "@system/models/smollm2-135m-q8_0.gguf";
   SCHEME         : constant String := "huggingface.co:443";
   HTTP_REQ       : constant String :=
     "GET /bartowski/SmolLM2-135M-Instruct-GGUF/resolve/main/SmolLM2-135M-Instruct-Q8_0.gguf HTTP/1.1" & CR & LF &
     "Host: huggingface.co" & CR & LF &
     "User-Agent: CuBit-Models-Fetch/0.1" & CR & LF &
     "Connection: close" & CR & LF & CR & LF;

   TLS_EP         : constant H.Endpoint := Startup.Tls;
   FS_EP          : constant H.Endpoint := Startup.Filesystem;

   Sess           : FS.Session;
   Transfer       : CuBit.Memory_Loans.Buffer;
   File_Handle    : Unsigned_64 := 0;
   Chan_Handle    : Unsigned_64 := 0;
   Hash_Ctx       : SHA.Context;

   procedure FS_Put_Str (Off : Unsigned_64; S : String) is
      Arena_View : array (0 .. FS_ARENA_PAGES * 4096 - 1) of Unsigned_8
        with Import, Address => FS.Arena (Sess);
   begin
      for I in S'Range loop
         Arena_View (Natural (Off) + (I - S'First)) := Unsigned_8 (Character'Pos (S (I)));
      end loop;
   end FS_Put_Str;

   procedure FS_Call
     (Req    : FQ.Request;
      Status : out Unsigned_32;
      Value  : out Unsigned_64;
      Ok     : out Boolean)
   is
      Tag    : FS.Token;
      Comp   : FQ.Queues.Completion;
      Got    : Boolean := False;
      Wait_R : FS.Wait_Result;
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Dead   : constant Unsigned_64 :=
        (if Now_Ms <= Unsigned_64'Last - 30_000 then Now_Ms + 30_000 else Unsigned_64'Last);
   begin
      Status := 1;
      Value  := 0;
      Ok     := False;
      FS.Submit (Sess, Req, Tag);
      loop
         FS.Reap (Sess, Comp, Got);
         if Got and then Comp.Tag = Tag then
            Status := Comp.Answer.Status;
            Value  := Comp.Answer.Value;
            Ok     := (Comp.Answer.Status = Files.REPLY_OK);
            return;
         end if;
         FS.Wait_Answer (Sess, Dead, Wait_R);
         exit when Wait_R /= FS.Answer_Waiting;
      end loop;
   end FS_Call;

   procedure Unlink_Part is
      St : Unsigned_32;
      V  : Unsigned_64;
      Ok : Boolean;
   begin
      if FS.Is_Open (Sess) then
         FS_Put_Str (PATH_AT, STAGE_PATH);
         FS_Call ((Operation => FQ.Queue_Unlink, Length => Unsigned_64 (STAGE_PATH'Length),
                   Arena_Offset => PATH_AT, others => <>), St, V, Ok);
      end if;
   end Unlink_Part;

   procedure Fail_And_Exit (Msg_S : String) is
      St : Unsigned_32;
      V  : Unsigned_64;
      Ok : Boolean;
   begin
      debugPrint ("models-fetch: " & Msg_S & LF);
      if File_Handle /= 0 and then FS.Is_Open (Sess) then
         FS_Call ((Operation => FQ.Queue_Close, Handle => File_Handle, others => <>), St, V, Ok);
         File_Handle := 0;
      end if;
      Unlink_Part;
      if FS.Is_Open (Sess) then
         FS.Close (Sess);
      end if;
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end Fail_And_Exit;

   Loan_Ok, FS_Ok, Call_Ok : Boolean := False;
   FS_St   : Unsigned_32;
   FS_Val  : Unsigned_64;
   Msg     : Message;
   Tag     : MessageTag;
   Written : Unsigned_64 := 0;
   In_Body : Boolean := False;
   Header_Match : Natural := 0; -- tracks \r\n\r\n
   Digest_Out   : SHA.Digest;
   Model_Digest : Models.Digest_256;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("models-fetch: starting pinned HTTPS fetch for " & TARGET_FILE & LF);

   if not H.Valid (TLS_EP) or else not H.Valid (FS_EP) then
      Fail_And_Exit ("missing tls or filesystem capability");
   end if;

   FS.Open (Sess, FS_EP, FS_ARENA_PAGES, FS_Ok);
   if not FS_Ok then
      Fail_And_Exit ("failed to open filesystem session");
   end if;

   CuBit.Memory_Loans.Create_Mapped (DATA_BUF_PAGES, Transfer, Loan_Ok);
   if not Loan_Ok then
      Fail_And_Exit ("failed to allocate TLS transfer buffer");
   end if;

   --  1. Open staging sibling file in @system/models/ (never overwrites target until verified).
   FS_Put_Str (PATH_AT, STAGE_PATH);
   FS_Call ((Operation => FQ.Queue_Open,
             Options => Unsigned_32 (Files.OPEN_WRITE_ONLY or Files.OPEN_CREATE or Files.OPEN_TRUNCATE),
             Length => Unsigned_64 (STAGE_PATH'Length), Arena_Offset => PATH_AT, others => <>),
            FS_St, File_Handle, Call_Ok);
   if not Call_Ok or else File_Handle = 0 then
      Fail_And_Exit ("could not create staging file in @system/models/");
   end if;

   --  2. Open TLS 1.3 channel to huggingface.co:443 via tls.svc.
   declare
      Buf : array (0 .. SCHEME'Length - 1) of Unsigned_8 with Import, Address => Transfer.Base;
   begin
      for I in 0 .. SCHEME'Length - 1 loop
         Buf (I) := Unsigned_8 (Character'Pos (SCHEME (SCHEME'First + I)));
      end loop;
   end;

   Msg := NULL_MESSAGE;
   Msg.tag := (label => CuBit.TLS_Protocol.Open_Operation, length => Unsigned_8 (SCHEME'Length),
               protocol => 0, ipc => <>, reserved => 0);
   Msg.words (0) := 0;
   Msg.words (1) := Unsigned_64 (DATA_BUF_SIZE);
   Tag := CuBit.Memory_Loans.Call_Lending
     (TLS_EP, Msg, Transfer, Writable => True, Deadline => CuBit.Messages.Wait_Forever);
   if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
      Fail_And_Exit ("TLS connect to huggingface.co:443 failed");
   end if;
   Chan_Handle := Msg.words (0);

   --  3. Send HTTP GET request.
   declare
      Buf : array (0 .. HTTP_REQ'Length - 1) of Unsigned_8 with Import, Address => Transfer.Base;
   begin
      for I in 0 .. HTTP_REQ'Length - 1 loop
         Buf (I) := Unsigned_8 (Character'Pos (HTTP_REQ (HTTP_REQ'First + I)));
      end loop;
   end;
   Msg := NULL_MESSAGE;
   Msg.tag := (label => CuBit.TLS_Protocol.Write_Operation, length => 3,
               protocol => 0, ipc => <>, reserved => 0);
   Msg.words (0) := Chan_Handle;
   Msg.words (1) := 0;
   Msg.words (2) := Unsigned_64 (HTTP_REQ'Length);
   Tag := capCall (TLS_EP, Msg, CuBit.Messages.Wait_Forever);
   if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
      Fail_And_Exit ("HTTP GET write failed");
   end if;

   --  4. Stream response body into staging sibling + incremental SHA-256 hash.
   SHA.Init (Hash_Ctx);
   loop
      Msg := NULL_MESSAGE;
      Msg.tag := (label => CuBit.TLS_Protocol.Read_Operation, length => 3,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Chan_Handle;
      Msg.words (1) := 0;
      Msg.words (2) := Unsigned_64 (DATA_BUF_SIZE);
      Tag := capCall (TLS_EP, Msg, CuBit.Messages.Wait_Forever);
      exit when Tag.label = CuBit.TLS_Protocol.Reply_EOF;
      if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
         Fail_And_Exit ("TLS read error during download");
      end if;

      declare
         Got : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (DATA_BUF_SIZE)));
         TLS_View : array (0 .. DATA_BUF_SIZE - 1) of Unsigned_8 with Import, Address => Transfer.Base;
         Arena_View : array (0 .. FS_ARENA_PAGES * 4096 - 1) of Unsigned_8
           with Import, Address => FS.Arena (Sess);
         Body_Start : Natural := 0;
      begin
         if not In_Body then
            for I in 0 .. Got - 1 loop
               declare
                  B : constant Unsigned_8 := TLS_View (I);
               begin
                  if (Header_Match = 0 or else Header_Match = 2) and then B = 13 then
                     Header_Match := Header_Match + 1;
                  elsif (Header_Match = 1 or else Header_Match = 3) and then B = 10 then
                     Header_Match := Header_Match + 1;
                     if Header_Match = 4 then
                        In_Body    := True;
                        Body_Start := I + 1;
                        exit;
                     end if;
                  else
                     Header_Match := 0;
                  end if;
               end;
            end loop;
         end if;

         if In_Body and then Body_Start < Got then
            declare
               Chunk_N : constant Natural := Got - Body_Start;
               Hash_Slice : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Chunk_N - 1))
                 with Import, Address => TLS_View (Body_Start)'Address;
            begin
               SHA.Update (Hash_Ctx, Hash_Slice);
               for K in 0 .. Chunk_N - 1 loop
                  Arena_View (Natural (DATA_AT) + K) := TLS_View (Body_Start + K);
               end loop;
               FS_Call ((Operation => FQ.Queue_Write_At, Handle => File_Handle,
                         Position => Written, Length => Unsigned_64 (Chunk_N),
                         Arena_Offset => DATA_AT, others => <>),
                        FS_St, FS_Val, Call_Ok);
               if not Call_Ok then
                  Fail_And_Exit ("filesystem write failed");
               end if;
               Written := Written + Unsigned_64 (Chunk_N);
            end;
         end if;
      end;
   end loop;

   --  Close TLS channel cleanly.
   Msg := NULL_MESSAGE;
   Msg.tag := (label => CuBit.TLS_Protocol.Shut_Operation, length => 1,
               protocol => 0, ipc => <>, reserved => 0);
   Msg.words (0) := Chan_Handle;
   Tag := capCall (TLS_EP, Msg, CuBit.Messages.Wait_Forever);
   pragma Unreferenced (Tag);

   --  5. Flush & close staging file, then verify FIPS 140-3 SHA-256 pin!
   FS_Call ((Operation => FQ.Queue_Flush, Handle => File_Handle, others => <>), FS_St, FS_Val, Call_Ok);
   FS_Call ((Operation => FQ.Queue_Close, Handle => File_Handle, others => <>), FS_St, FS_Val, Call_Ok);
   File_Handle := 0;

   SHA.Final (Hash_Ctx, Digest_Out);
   for I in 0 .. 31 loop
      Model_Digest (I) := Unsigned_8 (Digest_Out (SPARKNaCl.Index_32 (I)));
   end loop;

   if Cat.Verify_GGUF_Pin (TARGET_FILE, Model_Digest) /= Cat.Pin_Verified then
      Fail_And_Exit ("SHA-256 pin verification FAILED (discarding unverified weights)");
   end if;

   --  6. Atomic rename into @system/models/ ONLY after pin verification succeeds.
   FS_Put_Str (PATH_AT, STAGE_PATH & FINAL_PATH);
   FS_Call ((Operation => FQ.Queue_Rename,
             Position => Unsigned_64 (STAGE_PATH'Length),
             Length => Unsigned_64 (STAGE_PATH'Length + FINAL_PATH'Length),
             Arena_Offset => PATH_AT, others => <>),
            FS_St, FS_Val, Call_Ok);
   if not Call_Ok then
      Fail_And_Exit ("atomic rename into @system/models/ failed");
   end if;

   debugPrint ("models-fetch: verified SHA-256 pin and committed " & FINAL_PATH & LF);
   FS.Close (Sess);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
