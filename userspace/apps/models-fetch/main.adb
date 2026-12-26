------------------------------------------------------------------------------
--  CuBit models-fetch.app — Capability-Scoped Pinned GGUF HTTPS Fetcher
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Downloads any curated GGUF model in Models.Catalog over HTTPS via
--  CuBit.TLS.Client (scoped strictly to huggingface.co / *.huggingface.co /
--  *.hf.co :443), follows allowlisted HTTPS redirects (up to 4 hops),
--  incrementally computes FIPS 140-3 approved SHA-256 via
--  SPARKTLSCrypto.Hashing.SHA256, verifies against SPARK-proved
--  Models.Catalog.Verify_GGUF_Pin, and atomically commits into
--  @system/models/ ONLY when the pinned digest matches.
--
--  Usage:
--    models-fetch.app                      (defaults to smollm2-135m-q8_0.gguf)
--    models-fetch.app --list               (prints curated models & pins)
--    models-fetch.app <catalog-id|file>    (e.g. qwen3-4b, inkling-2-mini)
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Interfaces; use Interfaces;
with System;
with CuBit.Filesystems;
with CuBit.Filesystem_Queues;
with CuBit.Filesystem_Sessions;
with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Process_Calls;
with CuBit.TLS.Client;
with CuBit.Volume_Descriptions;
with Models;
with Models.Catalog;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;
with Startup;

procedure Main is
   use ASCII;
   package Cat   renames Models.Catalog;
   package F     renames CuBit.Foundation;
   package Files renames CuBit.Filesystems;
   package FQ    renames CuBit.Filesystem_Queues;
   package FS    renames CuBit.Filesystem_Sessions;
   package H     renames CuBit.Handles;
   package SHA   renames SPARKTLSCrypto.Hashing.SHA256;
   package TC    renames CuBit.TLS.Client;
   package VD    renames CuBit.Volume_Descriptions;

   use type Cat.Pin_Check_Result;
   use type Files.Open_Options;
   use type FS.Token;
   use type FS.Wait_Result;
   use type TC.Channel_ID;

   DATA_BUF_PAGES : constant := 16; -- 64 KiB HTTPS chunk buffer
   DATA_BUF_SIZE  : constant := DATA_BUF_PAGES * 4096;
   FS_ARENA_PAGES : constant := 18; -- 72 KiB (path + 64 KiB write window)
   PATH_AT        : constant Unsigned_64 := 0;
   DATA_AT        : constant Unsigned_64 := 4096;
   MAX_REDIRECTS  : constant := 4;
   MAX_HDR_BYTES  : constant := 8192;

   TLS_EP         : constant H.Endpoint := Startup.Tls;
   FS_EP          : constant H.Endpoint := Startup.Filesystem;

   Sess           : FS.Session;
   Transfer       : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   File_Handle    : Unsigned_64 := 0;
   Chan           : TC.Channel_ID := TC.No_Channel;
   Hash_Ctx       : SHA.Context;

   Stage_Buf      : String (1 .. 192) := [others => ' '];
   Stage_Len      : Natural := 0;
   Final_Buf      : String (1 .. 192) := [others => ' '];
   Final_Len      : Natural := 0;
   Cur_Model_Buf  : String (1 .. 96)  := [others => ' '];
   Cur_Model_Len  : Natural := 0;
   Cur_Total_MiB  : Natural := 0;
   PROG_PATH      : constant String := "@system/models/.fetch-progress";

   Exit_Status    : CuBit.Process_Calls.Exit_Code := CuBit.Process_Calls.Failure;
   List_Only      : Boolean := False;
   Committed      : Boolean := False;
   Fail_Buf       : String (1 .. 256) := [others => ' '];
   Fail_Len       : Natural := 0;

   Target_Idx     : Cat.Entry_Index := 1;
   Need_MiB       : Natural := 0;
   Free_Bytes     : Unsigned_64 := 0;
   Free_Ok        : Boolean := False;
   Free_MiB       : Natural := 0;

   Host_Buf       : String (1 .. 256) := [others => ' '];
   Host_Len       : Natural := 0;
   Path_Buf       : String (1 .. 1536) := [others => ' '];
   Path_Len       : Natural := 0;
   Hdr_Buf        : String (1 .. MAX_HDR_BYTES) := [others => ' '];
   Hdr_Len        : Natural := 0;
   Loc_Buf        : String (1 .. 1536) := [others => ' '];
   Loc_Len        : Natural := 0;

   Hop            : Natural := 0;
   Channel_Open   : Boolean := False;
   In_Body        : Boolean := False;
   Header_Match   : Natural := 0;
   Status_Code    : Natural := 0;
   Content_Len    : Unsigned_64 := 0;
   Written        : Unsigned_64 := 0;
   Next_Prog_At   : Unsigned_64 := 1024 * 1024;
   Next_Log_At    : Unsigned_64 := 16 * 1024 * 1024;

   function Trim_Nat (V : Natural) return String is
      S : constant String := Natural'Image (V);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   function Fmt_MiB (MiB : Natural) return String is
   begin
      if MiB >= 1024 then
         declare
            Whole : constant Natural := MiB / 1024;
            Tenth : constant Natural := ((MiB mod 1024) * 10) / 1024;
         begin
            return Trim_Nat (Whole) & "." & Trim_Nat (Tenth) & " GB";
         end;
      else
         return Trim_Nat (MiB) & " MB";
      end if;
   end Fmt_MiB;

   procedure Set_Buf (Dst : out String; Len : out Natural; S : String) is
      N : constant Natural := Natural'Min (Dst'Length, S'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := S (S'First .. S'First + N - 1);
      end if;
      Len := N;
   end Set_Buf;

   function To_Lower_Char (C : Character) return Character is
     (if C in 'A' .. 'Z'
      then Character'Val (Character'Pos (C) + 32)
      else C);

   function Eq_CI (A, B : String) return Boolean is
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if To_Lower_Char (A (A'First + I)) /= To_Lower_Char (B (B'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Eq_CI;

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

   procedure Close_TLS_Channel is
      Shut_Out : TC.Call_Outcome;
   begin
      if Chan /= TC.No_Channel then
         TC.Shut
           (Target      => TLS_EP,
            Channel     => Chan,
            Outcome     => Shut_Out,
            Loan        => Transfer,
            Deadline_Ms => 2_000);
         Chan := TC.No_Channel;
      end if;
      Channel_Open := False;
   end Close_TLS_Channel;

   procedure Unlink_Part is
      St : Unsigned_32;
      V  : Unsigned_64;
      Ok : Boolean;
   begin
      if FS.Is_Open (Sess) and then Stage_Len > 0 then
         FS_Put_Str (PATH_AT, Stage_Buf (1 .. Stage_Len));
         FS_Call ((Operation => FQ.Queue_Unlink, Length => Unsigned_64 (Stage_Len),
                   Arena_Offset => PATH_AT, others => <>), St, V, Ok);
      end if;
   end Unlink_Part;

   procedure Write_Progress
     (State_Name : String;
      Pct        : Natural;
      Done_MiB   : Natural;
      Total_MiB  : Natural;
      Detail     : String)
   is
      Line : constant String :=
        State_Name & "|" & Cur_Model_Buf (1 .. Cur_Model_Len) & "|" &
        Trim_Nat (Natural'Min (100, Pct)) & "|" &
        Trim_Nat (Done_MiB) & "|" & Trim_Nat (Total_MiB) & "|" & Detail & LF;
      P_Handle : Unsigned_64 := 0;
      St       : Unsigned_32;
      V        : Unsigned_64;
      Ok       : Boolean;
   begin
      if not FS.Is_Open (Sess) or else Cur_Model_Len = 0 then
         return;
      end if;
      FS_Put_Str (PATH_AT, PROG_PATH);
      FS_Call ((Operation => FQ.Queue_Open,
                Options => Unsigned_32 (Files.OPEN_WRITE_ONLY or Files.OPEN_CREATE or Files.OPEN_TRUNCATE),
                Length => Unsigned_64 (PROG_PATH'Length),
                Arena_Offset => PATH_AT, others => <>),
               St, P_Handle, Ok);
      if not Ok or else P_Handle = 0 then
         return;
      end if;
      FS_Put_Str (DATA_AT, Line);
      FS_Call ((Operation => FQ.Queue_Write_At, Handle => P_Handle,
                Position => 0, Length => Unsigned_64 (Line'Length),
                Arena_Offset => DATA_AT, others => <>),
               St, V, Ok);
      FS_Call ((Operation => FQ.Queue_Close, Handle => P_Handle, others => <>), St, V, Ok);
   end Write_Progress;

   procedure Query_Free_Bytes (Free_B : out Unsigned_64; Ok : out Boolean) is
      Root_Path : constant String := "@system/models/";
      St        : Unsigned_32;
      Val       : Unsigned_64;
      Call_Ok   : Boolean;
      Raw       : VD.Record_Image;
      Desc      : VD.Description;
      Dec_Ok    : Boolean := False;
      Arena_Rec : VD.Record_Image
        with Import, Address => FS.Arena (Sess);
   begin
      Free_B := 0;
      Ok     := False;
      if not FS.Is_Open (Sess) then
         return;
      end if;
      FS_Put_Str (PATH_AT, Root_Path);
      FS_Call ((Operation    => FQ.Queue_Describe_Volume,
                Position     => Unsigned_64 (Root_Path'Length),
                Length       => FQ.Volume_Description_Bytes,
                Arena_Offset => PATH_AT, others => <>),
               St, Val, Call_Ok);
      if not Call_Ok or else Val < VD.Record_Bytes then
         return;
      end if;
      Raw := Arena_Rec;
      VD.Decode (Raw, Desc, Dec_Ok);
      if not Dec_Ok then
         return;
      end if;
      declare
         Avail_Blocks : constant Unsigned_64 := Desc.Free_Blocks + Desc.Releasing_Blocks;
         Blk          : constant Unsigned_64 := Unsigned_64 (Desc.Block);
      begin
         if Blk > 0 and then Avail_Blocks <= Unsigned_64'Last / Blk then
            Free_B := Avail_Blocks * Blk;
         else
            Free_B := Unsigned_64'Last;
         end if;
         Ok := True;
      end;
   end Query_Free_Bytes;

   procedure Note_Failure (Msg_S : String) is
   begin
      debugPrint ("models-fetch: " & Msg_S & LF);
      Set_Buf (Fail_Buf, Fail_Len, Msg_S);
      Exit_Status := CuBit.Process_Calls.Failure;
   end Note_Failure;

   procedure Parse_HTTP_Headers
     (Hdr            : String;
      Status_Out     : out Natural;
      Content_Length : out Unsigned_64;
      Loc_Out        : out String;
      Loc_Length     : out Natural)
   is
      P : Natural := Hdr'First;
   begin
      Status_Out     := 0;
      Content_Length := 0;
      Loc_Out        := [others => ' '];
      Loc_Length     := 0;

      --  Status line: "HTTP/1.1 200 OK"
      declare
         Line_End : Natural := P;
      begin
         while Line_End <= Hdr'Last and then Hdr (Line_End) /= LF loop
            Line_End := Line_End + 1;
         end loop;
         declare
            Sp : Natural := P;
         begin
            while Sp < Line_End and then Hdr (Sp) /= ' ' loop
               Sp := Sp + 1;
            end loop;
            while Sp < Line_End and then Hdr (Sp) = ' ' loop
               Sp := Sp + 1;
            end loop;
            if Sp + 2 <= Hdr'Last
              and then Hdr (Sp) in '0' .. '9'
              and then Hdr (Sp + 1) in '0' .. '9'
              and then Hdr (Sp + 2) in '0' .. '9'
            then
               Status_Out :=
                 (Character'Pos (Hdr (Sp)) - Character'Pos ('0')) * 100
                 + (Character'Pos (Hdr (Sp + 1)) - Character'Pos ('0')) * 10
                 + (Character'Pos (Hdr (Sp + 2)) - Character'Pos ('0'));
            end if;
         end;
         P := (if Line_End <= Hdr'Last then Line_End + 1 else Hdr'Last + 1);
      end;

      --  Header lines
      while P <= Hdr'Last loop
         declare
            Line_End : Natural := P;
            Trim_End : Natural;
            Colon    : Natural := 0;
         begin
            while Line_End <= Hdr'Last and then Hdr (Line_End) /= LF loop
               Line_End := Line_End + 1;
            end loop;
            Trim_End := (if Line_End > P and then Hdr (Line_End - 1) = CR
                         then Line_End - 2 else Line_End - 1);
            if Trim_End >= P then
               for I in P .. Trim_End loop
                  if Hdr (I) = ':' then
                     Colon := I;
                     exit;
                  end if;
               end loop;
               if Colon > P and then Colon < Trim_End then
                  declare
                     Name : constant String := Hdr (P .. Colon - 1);
                     V_St : Natural := Colon + 1;
                  begin
                     while V_St <= Trim_End and then Hdr (V_St) in ' ' | HT loop
                        V_St := V_St + 1;
                     end loop;
                     if V_St <= Trim_End then
                        declare
                           Val : constant String := Hdr (V_St .. Trim_End);
                        begin
                           if Eq_CI (Name, "location") then
                              Set_Buf (Loc_Out, Loc_Length, Val);
                           elsif Eq_CI (Name, "content-length") then
                              declare
                                 Acc  : Unsigned_64 := 0;
                                 Ok_N : Boolean := True;
                              begin
                                 for C of Val loop
                                    if C not in '0' .. '9' then
                                       Ok_N := False;
                                       exit;
                                    end if;
                                    Acc := Acc * 10 + Unsigned_64 (Character'Pos (C) - Character'Pos ('0'));
                                 end loop;
                                 if Ok_N then
                                    Content_Length := Acc;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end if;
            P := (if Line_End <= Hdr'Last then Line_End + 1 else Hdr'Last + 1);
         end;
      end loop;
   end Parse_HTTP_Headers;

   procedure Parse_Redirect_URL
     (Loc       : String;
      Cur_Host  : String;
      Next_Host : out String;
      Host_Length : out Natural;
      Next_Path : out String;
      Path_Length : out Natural;
      Ok        : out Boolean)
   is
      Https_Pref : constant String := "https://";
   begin
      Next_Host   := [others => ' '];
      Host_Length := 0;
      Next_Path   := [others => ' '];
      Path_Length := 0;
      Ok          := False;

      if Loc'Length = 0 then
         return;
      end if;

      if Loc (Loc'First) = '/' then
         Set_Buf (Next_Host, Host_Length, Cur_Host);
         Set_Buf (Next_Path, Path_Length, Loc);
         Ok := Host_Length > 0 and then Path_Length > 0;
         return;
      end if;

      if Loc'Length <= Https_Pref'Length
        or else not Eq_CI (Loc (Loc'First .. Loc'First + Https_Pref'Length - 1), Https_Pref)
      then
         return;
      end if;

      declare
         Rest  : constant String := Loc (Loc'First + Https_Pref'Length .. Loc'Last);
         Slash : Natural := 0;
      begin
         for I in Rest'Range loop
            if Rest (I) = '/' then
               Slash := I;
               exit;
            end if;
         end loop;
         if Slash = 0 or else Slash = Rest'First then
            return;
         end if;
         declare
            Raw_Host : constant String := Rest (Rest'First .. Slash - 1);
            Low_Host : String (1 .. Raw_Host'Length);
         begin
            for I in 0 .. Raw_Host'Length - 1 loop
               Low_Host (1 + I) := To_Lower_Char (Raw_Host (Raw_Host'First + I));
            end loop;
            if not Cat.Is_Allowed_Redirect_Host (Low_Host) then
               return;
            end if;
            Set_Buf (Next_Host, Host_Length, Low_Host);
            Set_Buf (Next_Path, Path_Length, Rest (Slash .. Rest'Last));
            Ok := Host_Length > 0 and then Path_Length > 0;
         end;
      end;
   end Parse_Redirect_URL;

   procedure Write_And_Hash
     (Data_Addr   : System.Address;
      Chunk_N     : Natural;
      Written_Pos : in out Unsigned_64;
      OK          : out Boolean)
   is
      Src_View : array (0 .. DATA_BUF_SIZE - 1) of Unsigned_8 with Import, Address => Data_Addr;
      Arena_View : array (0 .. FS_ARENA_PAGES * 4096 - 1) of Unsigned_8
        with Import, Address => FS.Arena (Sess);
      Hash_Slice : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Chunk_N - 1))
        with Import, Address => Data_Addr;
      FS_St   : Unsigned_32;
      FS_Val  : Unsigned_64;
      Call_Ok : Boolean;
   begin
      SHA.Update (Hash_Ctx, Hash_Slice);
      for K in 0 .. Chunk_N - 1 loop
         Arena_View (Natural (DATA_AT) + K) := Src_View (K);
      end loop;
      FS_Call ((Operation => FQ.Queue_Write_At, Handle => File_Handle,
                Position => Written_Pos, Length => Unsigned_64 (Chunk_N),
                Arena_Offset => DATA_AT, others => <>),
               FS_St, FS_Val, Call_Ok);
      if not Call_Ok then
         Note_Failure ("filesystem write failed");
         OK := False;
         return;
      end if;
      Written_Pos := Written_Pos + Unsigned_64 (Chunk_N);
      OK := True;
   end Write_And_Hash;

   procedure Init_Fetch (OK : out Boolean) is
      Entry_Found : Boolean := False;
      FS_Ok       : Boolean := False;
      Loan_Ok     : Boolean := False;
      Call_Ok     : Boolean := False;
      FS_St       : Unsigned_32;
   begin
      OK := False;

      if Ada.Command_Line.Argument_Count >= 1
        and then Ada.Command_Line.Argument (1) = "--list"
      then
         debugPrint ("models-fetch: curated GGUF catalog:" & LF);
         for I in Cat.Entry_Index loop
            if Cat.Entry_Is_GGUF (I) then
               debugPrint
                 ("  " & Cat.Entry_Id (I)
                  & "  (" & Cat.Entry_Display_Name (I) & ","
                  & Natural'Image (Cat.Entry_Size_MiB (I)) & " MiB, sha256="
                  & Cat.Entry_Pin (I) & "...)" & LF);
            end if;
         end loop;
         List_Only   := True;
         Exit_Status := CuBit.Process_Calls.Success;
         OK          := True;
         return;
      end if;

      if Ada.Command_Line.Argument_Count >= 1 then
         Cat.Find_GGUF_Entry (Ada.Command_Line.Argument (1), Entry_Found, Target_Idx);
         if not Entry_Found then
            Note_Failure ("unknown or uncataloged model: " & Ada.Command_Line.Argument (1));
            return;
         end if;
      else
         Target_Idx  := 1; -- smollm2-135m-q8_0.gguf
         Entry_Found := True;
      end if;

      declare
         Target_File : constant String := Cat.Entry_Id (Target_Idx);
      begin
         Need_MiB      := Cat.Entry_Size_MiB (Target_Idx);
         Cur_Total_MiB := Need_MiB;
         Set_Buf (Cur_Model_Buf, Cur_Model_Len, Target_File);
         Set_Buf (Stage_Buf, Stage_Len, "@system/models/." & Target_File & ".part");
         Set_Buf (Final_Buf, Final_Len, "@system/models/" & Target_File);
         Set_Buf (Host_Buf, Host_Len, Cat.Entry_Download_Host (Target_Idx));
         Set_Buf (Path_Buf, Path_Len, Cat.Entry_Download_Path (Target_Idx));

         debugPrint
           ("models-fetch: starting pinned HTTPS fetch for "
            & Target_File & " (" & Cat.Entry_Display_Name (Target_Idx) & ")" & LF);
      end;

      if not H.Valid (TLS_EP) or else not H.Valid (FS_EP) then
         Note_Failure ("missing tls or filesystem capability");
         return;
      end if;

      FS.Open (Sess, FS_EP, FS_ARENA_PAGES, FS_Ok);
      if not FS_Ok then
         Note_Failure ("failed to open filesystem session");
         return;
      end if;

      --  Pre-flight disk space check via Volume.Description.V1 (refuse if full).
      Query_Free_Bytes (Free_Bytes, Free_Ok);
      if Free_Ok then
         Free_MiB := Natural (Unsigned_64'Min (Free_Bytes / (1024 * 1024), Unsigned_64 (Natural'Last)));
         if Free_MiB < Need_MiB + 64 then
            Note_Failure
              ("Not enough disk space for " & Cat.Entry_Display_Name (Target_Idx) &
               " (needs " & Fmt_MiB (Need_MiB + 64) & ", " & Fmt_MiB (Free_MiB) & " free)");
            return;
         end if;
      end if;

      Write_Progress ("downloading", 0, 0, Need_MiB, "Connecting...");

      CuBit.Memory_Loans.Create_Mapped (DATA_BUF_PAGES, Transfer, Loan_Ok);
      if not Loan_Ok then
         Note_Failure ("failed to allocate TLS transfer buffer");
         return;
      end if;

      --  Open staging sibling file in @system/models/ (never overwrites target until verified).
      FS_Put_Str (PATH_AT, Stage_Buf (1 .. Stage_Len));
      FS_Call ((Operation => FQ.Queue_Open,
                Options => Unsigned_32 (Files.OPEN_WRITE_ONLY or Files.OPEN_CREATE or Files.OPEN_TRUNCATE),
                Length => Unsigned_64 (Stage_Len), Arena_Offset => PATH_AT, others => <>),
               FS_St, File_Handle, Call_Ok);
      if not Call_Ok or else File_Handle = 0 then
         Note_Failure ("could not create staging file in @system/models/");
         return;
      end if;

      SHA.Init (Hash_Ctx);
      OK := True;
   end Init_Fetch;

   procedure Commit_Download (Done : in out Boolean) is
      Target_File  : constant String := Cat.Entry_Id (Target_Idx);
      FS_St        : Unsigned_32;
      FS_Val       : Unsigned_64;
      Call_Ok      : Boolean;
      Digest_Out   : SHA.Digest;
      Model_Digest : Models.Digest_256;
      Done_M       : constant Natural :=
        Natural (Unsigned_64'Min (Written / (1024 * 1024), Unsigned_64 (Natural'Last)));
   begin
      Write_Progress ("verifying", 100, Done_M, Natural'Max (Done_M, Need_MiB),
                      "Verifying SHA-256 pin...");
      FS_Call ((Operation => FQ.Queue_Flush, Handle => File_Handle, others => <>), FS_St, FS_Val, Call_Ok);
      FS_Call ((Operation => FQ.Queue_Close, Handle => File_Handle, others => <>), FS_St, FS_Val, Call_Ok);
      File_Handle := 0;

      SHA.Final (Hash_Ctx, Digest_Out);
      for I in 0 .. 31 loop
         Model_Digest (I) := Unsigned_8 (Digest_Out (SPARKNaCl.Index_32 (I)));
      end loop;

      if Cat.Verify_GGUF_Pin (Target_File, Model_Digest) /= Cat.Pin_Verified then
         Note_Failure ("SHA-256 pin verification FAILED (discarding unverified weights)");
         Done := True;
         return;
      end if;

      --  Atomic rename into @system/models/ ONLY after pin verification succeeds.
      FS_Put_Str (PATH_AT, Stage_Buf (1 .. Stage_Len) & Final_Buf (1 .. Final_Len));
      FS_Call ((Operation => FQ.Queue_Rename,
                Position => Unsigned_64 (Stage_Len),
                Length => Unsigned_64 (Stage_Len + Final_Len),
                Arena_Offset => PATH_AT, others => <>),
               FS_St, FS_Val, Call_Ok);
      if not Call_Ok then
         Note_Failure ("atomic rename into @system/models/ failed");
         Done := True;
         return;
      end if;

      Committed   := True;
      Exit_Status := CuBit.Process_Calls.Success;
      Write_Progress ("done", 100, Done_M, Natural'Max (Done_M, Need_MiB), "Verified");
      debugPrint ("models-fetch: verified SHA-256 pin and committed "
                  & Final_Buf (1 .. Final_Len)
                  & " (" & Unsigned_64'Image (Written / (1024 * 1024)) & " MiB)" & LF);
      Done := True;
   end Commit_Download;

   procedure Step_Fetch
     (Now  : F.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now);
   begin
      if List_Only then
         Done := True;
         return;
      end if;

      if not Channel_Open then
         if Hop > MAX_REDIRECTS then
            Note_Failure ("exceeded maximum HTTP redirects");
            Done := True;
            return;
         end if;

         declare
            Scheme   : constant String := Host_Buf (1 .. Host_Len) & ":443";
            Http_Req : constant String :=
              "GET " & Path_Buf (1 .. Path_Len) & " HTTP/1.1" & CR & LF &
              "Host: " & Host_Buf (1 .. Host_Len) & CR & LF &
              "User-Agent: CuBit-Models-Fetch/0.2" & CR & LF &
              "Accept: application/octet-stream" & CR & LF &
              "Connection: close" & CR & LF & CR & LF;
            Open_Out : TC.Call_Outcome;
            Wr_Out   : TC.Call_Outcome;
            Sent_U64 : Unsigned_64 := 0;
         begin
            if Scheme'Length > 255 or else Http_Req'Length > DATA_BUF_SIZE then
               Note_Failure ("request URI exceeds buffer limit");
               Done := True;
               return;
            end if;

            TC.Open
              (Target      => TLS_EP,
               Host_Port   => Scheme,
               Loan        => Transfer,
               Channel     => Chan,
               Outcome     => Open_Out,
               Deadline_Ms => F.Milliseconds (60_000));
            if not TC.Succeeded (Open_Out) then
               Note_Failure ("TLS connect to " & Scheme & " failed (" & TC.Describe (Open_Out) & ")");
               Done := True;
               return;
            end if;
            Channel_Open := True;

            declare
               Buf : array (0 .. Http_Req'Length - 1) of Unsigned_8 with Import, Address => Transfer.Base;
            begin
               for I in 0 .. Http_Req'Length - 1 loop
                  Buf (I) := Unsigned_8 (Character'Pos (Http_Req (Http_Req'First + I)));
               end loop;
            end;

            TC.Write
              (Target      => TLS_EP,
               Channel     => Chan,
               Offset      => 0,
               Length      => Unsigned_64 (Http_Req'Length),
               Written     => Sent_U64,
               Outcome     => Wr_Out,
               Deadline_Ms => F.Milliseconds (60_000));
            if not TC.Succeeded (Wr_Out) then
               Note_Failure ("HTTP GET write failed (" & TC.Describe (Wr_Out) & ")");
               Done := True;
               return;
            end if;

            In_Body      := False;
            Header_Match := 0;
            Status_Code  := 0;
            Content_Len  := 0;
            Hdr_Len      := 0;
         end;
      end if;

      declare
         Got_U64  : Unsigned_64 := 0;
         Rd_Out   : TC.Call_Outcome;
      begin
         TC.Read
           (Target        => TLS_EP,
            Channel       => Chan,
            Offset        => 0,
            Max_Bytes     => Unsigned_64 (DATA_BUF_SIZE),
            Bytes_Read    => Got_U64,
            Outcome       => Rd_Out,
            Read_Deadline => CuBit.Messages.Deadline_After (60_000),
            Deadline_Ms   => F.Milliseconds (60_000));

         if TC.Is_EOF (Rd_Out) then
            Close_TLS_Channel;
            if not In_Body or else Status_Code /= 200 then
               Note_Failure ("incomplete HTTP response");
               Done := True;
               return;
            end if;
            Commit_Download (Done);
            return;
         end if;

         if not TC.Succeeded (Rd_Out) then
            Note_Failure ("TLS read error during download (" & TC.Describe (Rd_Out) & ")");
            Done := True;
            return;
         end if;

         declare
            Got        : constant Natural :=
              Natural (Unsigned_64'Min (Got_U64, Unsigned_64 (DATA_BUF_SIZE)));
            TLS_View   : array (0 .. DATA_BUF_SIZE - 1) of Unsigned_8
              with Import, Address => Transfer.Base;
            Body_Start : Natural := 0;
            Write_OK   : Boolean := True;
         begin
            if not In_Body then
               for I in 0 .. Got - 1 loop
                  declare
                     B : constant Unsigned_8 := TLS_View (I);
                  begin
                     if Hdr_Len < MAX_HDR_BYTES then
                        Hdr_Len := Hdr_Len + 1;
                        Hdr_Buf (Hdr_Len) := Character'Val (B);
                     end if;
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

               if In_Body then
                  Parse_HTTP_Headers
                    (Hdr_Buf (1 .. Hdr_Len), Status_Code, Content_Len, Loc_Buf, Loc_Len);
                  if Status_Code in 301 | 302 | 303 | 307 | 308 then
                     declare
                        NH_Buf : String (1 .. 256);
                        NH_Len : Natural;
                        NP_Buf : String (1 .. 1536);
                        NP_Len : Natural;
                        Red_Ok : Boolean;
                     begin
                        Parse_Redirect_URL
                          (Loc_Buf (1 .. Loc_Len), Host_Buf (1 .. Host_Len),
                           NH_Buf, NH_Len, NP_Buf, NP_Len, Red_Ok);
                        if not Red_Ok then
                           Note_Failure ("redirect blocked by host allowlist");
                           Done := True;
                           return;
                        end if;
                        Set_Buf (Host_Buf, Host_Len, NH_Buf (1 .. NH_Len));
                        Set_Buf (Path_Buf, Path_Len, NP_Buf (1 .. NP_Len));
                        debugPrint ("models-fetch: following allowlisted redirect -> "
                                    & Host_Buf (1 .. Host_Len) & LF);
                        Close_TLS_Channel;
                        Hop := Hop + 1;
                        return;
                     end;
                  elsif Status_Code /= 200 then
                     Note_Failure ("unexpected HTTP status" & Natural'Image (Status_Code));
                     Done := True;
                     return;
                  elsif Free_Ok and then Content_Len > 0
                    and then Free_Bytes < Content_Len + 32 * 1024 * 1024
                  then
                     declare
                        Exact_MiB : constant Natural :=
                          Natural (Unsigned_64'Min ((Content_Len / (1024 * 1024)) + 32,
                                                    Unsigned_64 (Natural'Last)));
                     begin
                        Note_Failure
                          ("Not enough disk space (needs " & Fmt_MiB (Exact_MiB) &
                           ", " & Fmt_MiB (Free_MiB) & " free)");
                        Done := True;
                        return;
                     end;
                  end if;
               end if;
            end if;

            if In_Body and then Body_Start < Got then
               Write_And_Hash (TLS_View (Body_Start)'Address, Got - Body_Start, Written, Write_OK);
               if not Write_OK then
                  Done := True;
                  return;
               end if;
               if Written >= Next_Prog_At then
                  declare
                     Total_B : constant Unsigned_64 :=
                       (if Content_Len > 0 then Content_Len
                        else Unsigned_64 (Natural'Max (1, Need_MiB)) * 1024 * 1024);
                     Done_M  : constant Natural :=
                       Natural (Unsigned_64'Min (Written / (1024 * 1024), Unsigned_64 (Natural'Last)));
                     Tot_M   : constant Natural :=
                       Natural (Unsigned_64'Min (Total_B / (1024 * 1024), Unsigned_64 (Natural'Last)));
                     Pct     : constant Natural :=
                       (if Total_B > 0
                        then Natural (Unsigned_64'Min ((Written * 100) / Total_B, 99))
                        else 0);
                  begin
                     Write_Progress
                       ("downloading", Pct, Done_M, Tot_M,
                        Fmt_MiB (Done_M) & " / " & Fmt_MiB (Tot_M));
                     Next_Prog_At := Written + 2 * 1024 * 1024;
                  end;
               end if;
               if Written >= Next_Log_At then
                  debugPrint
                    ("models-fetch: downloaded"
                     & Unsigned_64'Image (Written / (1024 * 1024)) & " MiB"
                     & (if Content_Len > 0
                        then " /" & Unsigned_64'Image (Content_Len / (1024 * 1024)) & " MiB"
                        else "")
                     & LF);
                  Next_Log_At := Written + 16 * 1024 * 1024;
               end if;
            end if;
         end;
      end;
   end Step_Fetch;

   procedure Quiesce_Fetch is
      St : Unsigned_32;
      V  : Unsigned_64;
      Ok : Boolean;
   begin
      Close_TLS_Channel;
      if File_Handle /= 0 and then FS.Is_Open (Sess) then
         FS_Call ((Operation => FQ.Queue_Close, Handle => File_Handle, others => <>), St, V, Ok);
         File_Handle := 0;
      end if;
      if not Committed and then not List_Only then
         Unlink_Part;
         if Fail_Len > 0 then
            Write_Progress ("error", 0, 0, Cur_Total_MiB, Fail_Buf (1 .. Fail_Len));
         end if;
      end if;
      if CuBit.Memory_Loans.Ready (Transfer) then
         CuBit.Memory_Loans.Close (Transfer);
      end if;
      if FS.Is_Open (Sess) then
         FS.Close (Sess);
      end if;
   end Quiesce_Fetch;

   package Fetch_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => True,
      Skip_Activity_Wait        => True,
      Init                      => Init_Fetch,
      Step                      => Step_Fetch,
      Quiesce                   => Quiesce_Fetch);

begin
   Fetch_App.Run;
   CuBit.Process_Calls.Exit_Process (Exit_Status);
end Main;
