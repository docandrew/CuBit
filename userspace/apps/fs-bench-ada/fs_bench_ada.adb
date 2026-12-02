------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Native Ada filesystem benchmark directly over CuBit.Filesystem_Sessions
--  (CuBit.Filesystem_Queues): mirrors tests/fs-bench/fs-bench.c workloads
--  without libc caching/delegations, and adds pipelined QD=32 random I/O to
--  measure native async submission-queue throughput.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Benchmark_Clock;
with CuBit.Directory_Pages;
with CuBit.Filesystem_Queues;
with CuBit.Filesystem_Sessions;
with CuBit.Filesystems;
with CuBit.Messages;
with Startup;

package body Fs_Bench_Ada is

   package Clock    renames CuBit.Benchmark_Clock;
   package DP       renames CuBit.Directory_Pages;
   package FQ       renames CuBit.Filesystem_Queues;
   package FS       renames CuBit.Filesystems;
   package Q        renames FQ.Queues;
   package Sessions renames CuBit.Filesystem_Sessions;

   use type Q.Token;
   use type Sessions.Wait_Result;
   use type FS.Open_Options;

   Base_Dir        : constant String := "@nvme:0/fs-bench-ada";
   Block_Bytes     : constant := 4_096;
   Chunk_Bytes     : constant := FQ.Transfer_Bytes;           --  1 MiB
   Blocks_Per_Chunk : constant := Chunk_Bytes / Block_Bytes;  --  256
   File_MiB        : constant := 64;
   File_Bytes      : constant Unsigned_64 := File_MiB * 1_048_576;
   Total_Blocks    : constant Unsigned_64 := File_Bytes / Block_Bytes;
   Random_Ops      : constant := 2_048;
   Fsync_Ops       : constant := 256;
   Small_Files     : constant := 1_000;
   Rounds          : constant := 3;
   Pipeline_Depth  : constant := 32;
   Dir_Batch_Pages : constant := 64;

   Stamp_Magic     : constant Unsigned_64 := 16#C0B1_7F5B_E1C4_0001#;
   Stamp_Low_Mask  : constant Unsigned_64 := 16#0000_00FF_FFFF_FFFF#;

   subtype Block_Array is Storage_Array (0 .. Block_Bytes - 1);
   subtype Chunk_Array is Storage_Array (0 .. Chunk_Bytes - 1);

   --  Static buffers (.bss) so the main thread stack stays small.
   Session : Sessions.Session;

   Local_Chunk : Chunk_Array with Alignment => 8;
   pragma Suppress_Initialization (Local_Chunk);

   Local_Block : Block_Array with Alignment => 8;
   pragma Suppress_Initialization (Local_Block);

   Local_Page : DP.Page with Alignment => 8;
   pragma Suppress_Initialization (Local_Page);

   type Sample_Array is array (1 .. Random_Ops) of Unsigned_64;
   Samples : Sample_Array;
   pragma Suppress_Initialization (Samples);

   Ticks_Per_Ms : Unsigned_64 := 0;
   Rng_State    : Unsigned_64 := 16#0123_4567_89AB_CDEF#;

   ---------------------------------------------------------------------------
   --  Formatting & reporting helpers
   ---------------------------------------------------------------------------

   function Trim_U64 (Value : Unsigned_64) return String is
      Image : constant String := Unsigned_64'Image (Value);
   begin
      if Image'Length > 0 and then Image (Image'First) = ' ' then
         return Image (Image'First + 1 .. Image'Last);
      end if;
      return Image;
   end Trim_U64;

   function Trim_Nat (Value : Natural) return String is
     (Trim_U64 (Unsigned_64 (Value)));

   function Format_Tenths (Value_Times_10 : Unsigned_64) return String is
      Whole : constant Unsigned_64 := Value_Times_10 / 10;
      Frac  : constant Unsigned_64 := Value_Times_10 mod 10;
   begin
      return Trim_U64 (Whole) & "." & Trim_U64 (Frac);
   end Format_Tenths;

   function Ticks_To_Tenths_Ms (Ticks : Unsigned_64) return Unsigned_64 is
     ((Ticks * 10 + Ticks_Per_Ms / 2) / Ticks_Per_Ms);

   function Ticks_To_Tenths_Us (Ticks : Unsigned_64) return Unsigned_64 is
     ((Ticks * 10_000 + Ticks_Per_Ms / 2) / Ticks_Per_Ms);

   function Ticks_To_Us (Ticks : Unsigned_64) return Unsigned_64 is
      Us : constant Unsigned_64 := (Ticks * 1_000) / Ticks_Per_Ms;
   begin
      return (if Us = 0 then 1 else Us);
   end Ticks_To_Us;

   function MBps_Tenths (Bytes, Ticks : Unsigned_64) return Unsigned_64 is
      Us : constant Unsigned_64 := Ticks_To_Us (Ticks);
   begin
      --  Bytes / Us = exact 10^6 bytes/s; * 10 gives tenths of MB/s.
      return (Bytes * 10 + Us / 2) / Us;
   end MBps_Tenths;

   function Rate_Per_Sec (Count : Natural; Ticks : Unsigned_64) return Unsigned_64 is
      Us : constant Unsigned_64 := Ticks_To_Us (Ticks);
   begin
      return (Unsigned_64 (Count) * 1_000_000 + Us / 2) / Us;
   end Rate_Per_Sec;

   procedure Print_Line (Text : String) is
   begin
      CuBit.Messages.debugPrint (Text & ASCII.LF);
   end Print_Line;

   procedure Report_Fail (Phase, Reason : String) is
   begin
      Print_Line ("fs-bench-ada: FAIL " & Phase & ": " & Reason);
   end Report_Fail;

   --  Iterative heapsort over Samples (1 .. Count) for exact percentiles.
   procedure Sort_Samples (Count : Positive) is
      procedure Sift_Down (Start, Stop : Positive) is
         Root  : Positive := Start;
         Child : Positive;
         Swap  : Positive;
         Temp  : Unsigned_64;
      begin
         loop
            exit when Root * 2 > Stop;
            Child := Root * 2;
            Swap  := Root;
            if Samples (Swap) < Samples (Child) then
               Swap := Child;
            end if;
            if Child + 1 <= Stop and then Samples (Swap) < Samples (Child + 1) then
               Swap := Child + 1;
            end if;
            exit when Swap = Root;
            Temp           := Samples (Root);
            Samples (Root) := Samples (Swap);
            Samples (Swap) := Temp;
            Root           := Swap;
         end loop;
      end Sift_Down;

      Temp : Unsigned_64;
   begin
      if Count = 1 then
         return;
      end if;
      for Start in reverse 1 .. Count / 2 loop
         Sift_Down (Start, Count);
      end loop;
      for Last in reverse 2 .. Count loop
         Temp           := Samples (Last);
         Samples (Last) := Samples (1);
         Samples (1)    := Temp;
         Sift_Down (1, Last - 1);
      end loop;
   end Sort_Samples;

   procedure Report_Latency
     (Op : String; Round, Count : Positive; Total_Ticks : Unsigned_64)
   is
      P50_Idx : constant Positive := (Count + 1) / 2;
      P99_Idx : constant Positive := Positive'Min (Count, (Count * 99 + 99) / 100);
   begin
      Sort_Samples (Count);
      Print_Line
        ("fs-bench-ada: " & Op &
         " round=" & Trim_Nat (Round) &
         " ops=" & Trim_Nat (Count) &
         " p50_us=" & Format_Tenths (Ticks_To_Tenths_Us (Samples (P50_Idx))) &
         " p99_us=" & Format_Tenths (Ticks_To_Tenths_Us (Samples (P99_Idx))) &
         " max_us=" & Format_Tenths (Ticks_To_Tenths_Us (Samples (Count))) &
         " iops=" & Trim_U64 (Rate_Per_Sec (Count, Total_Ticks)));
   end Report_Latency;

   procedure Report_Rate (Op : String; Round, Count : Positive; Ticks : Unsigned_64) is
   begin
      Print_Line
        ("fs-bench-ada: " & Op &
         " round=" & Trim_Nat (Round) &
         " files=" & Trim_Nat (Count) &
         " ms=" & Format_Tenths (Ticks_To_Tenths_Ms (Ticks)) &
         " per_second=" & Trim_U64 (Rate_Per_Sec (Count, Ticks)));
   end Report_Rate;

   ---------------------------------------------------------------------------
   --  Deterministic PRNG and block stamping (matches fs-bench.c)
   ---------------------------------------------------------------------------

   function Next_Random_Block return Unsigned_64 is
   begin
      Rng_State := Rng_State xor Shift_Left (Rng_State, 13);
      Rng_State := Rng_State xor Shift_Right (Rng_State, 7);
      Rng_State := Rng_State xor Shift_Left (Rng_State, 17);
      return Rng_State mod Total_Blocks;
   end Next_Random_Block;

   procedure Stamp_Block_At (Base : System.Address; Block_Num, Tag : Unsigned_64) is
      Word : constant Unsigned_64 :=
        Stamp_Magic xor Block_Num xor Shift_Left (Tag, 40);
      Head : Unsigned_64 with Import, Address => Base;
      Tail : Unsigned_64 with Import, Address => Base + Storage_Offset (Block_Bytes - 8);
   begin
      Head := Word;
      Tail := Word;
   end Stamp_Block_At;

   function Is_Stamped_At (Base : System.Address; Block_Num : Unsigned_64) return Boolean is
      Head : constant Unsigned_64 with Import, Address => Base;
      Tail : constant Unsigned_64 with Import, Address => Base + Storage_Offset (Block_Bytes - 8);
   begin
      return Head = Tail
        and then ((Head xor Stamp_Magic xor Block_Num) and Stamp_Low_Mask) = 0;
   end Is_Stamped_At;

   procedure Fill_Block (Buf : out Block_Array; Byte_Val : Storage_Element) is
   begin
      Buf := [others => Byte_Val];
   end Fill_Block;

   procedure Fill_Chunk (Byte_Val : Storage_Element) is
   begin
      Local_Chunk := [others => Byte_Val];
   end Fill_Chunk;

   procedure Copy_Bytes (Dst, Src : System.Address; Length : Natural) is
   begin
      if Length = 0 then
         return;
      end if;
      declare
         To   : Storage_Array (1 .. Storage_Offset (Length)) with Import, Address => Dst;
         From : constant Storage_Array (1 .. Storage_Offset (Length)) with Import, Address => Src;
      begin
         To := From;
      end;
   end Copy_Bytes;

   procedure Put_Path_At (Offset : Unsigned_64; Path : String) is
      Target : String (1 .. Path'Length)
        with Import, Address => Sessions.Arena (Session) + Storage_Offset (Offset);
   begin
      Target := Path;
   end Put_Path_At;

   ---------------------------------------------------------------------------
   --  Session request wrappers
   ---------------------------------------------------------------------------

   function Wait_For_Completion (Item : out Q.Completion) return Boolean is
      Got      : Boolean;
      Wait_Res : Sessions.Wait_Result;
   begin
      loop
         Sessions.Reap (Session, Item, Got);
         if Got then
            return True;
         end if;
         Sessions.Wait_Answer (Session, CuBit.Messages.Wait_Forever, Wait_Res);
         if Wait_Res /= Sessions.Answer_Waiting then
            return False;
         end if;
      end loop;
   end Wait_For_Completion;

   procedure Drain_Outstanding (OK : out Boolean) is
      Item : Q.Completion;
   begin
      OK := True;
      while Sessions.Outstanding (Session) > 0 loop
         if not Wait_For_Completion (Item) or else Item.Answer.Status /= FS.REPLY_OK then
            OK := False;
            return;
         end if;
      end loop;
   end Drain_Outstanding;

   procedure Do_Sync
     (Req : FQ.Request; Answer : out Q.Completion; OK : out Boolean)
   is
      Tag  : Sessions.Token;
      Item : Q.Completion;
   begin
      Answer := (Tag => 0, Answer => (Status => 0, Reserved => 0, Value => 0, Spare => 0));
      OK     := False;
      while not Sessions.Can_Submit (Session) loop
         if not Wait_For_Completion (Item) or else Item.Answer.Status /= FS.REPLY_OK then
            return;
         end if;
      end loop;
      Sessions.Submit (Session, Req, Tag);
      if Tag = 0 then
         return;
      end if;
      loop
         if not Wait_For_Completion (Item) then
            return;
         end if;
         if Item.Tag = Tag then
            Answer := Item;
            OK     := True;
            return;
         elsif Item.Answer.Status /= FS.REPLY_OK then
            return;
         end if;
      end loop;
   end Do_Sync;

   procedure Submit_Async_Close (Handle : Unsigned_64; OK : out Boolean) is
      Item : Q.Completion;
      Tag  : Sessions.Token;
   begin
      OK := False;
      while not Sessions.Can_Submit (Session) loop
         if not Wait_For_Completion (Item) then
            return;
         end if;
      end loop;
      Sessions.Submit
        (Session, (Operation => FQ.Queue_Close, Handle => Handle, others => <>), Tag);
      OK := Tag /= 0;
   end Submit_Async_Close;

   function Open_File
     (Path : String; Options : FS.Open_Options; Handle : out Unsigned_64) return Boolean
   is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Handle := 0;
      Put_Path_At (0, Path);
      Do_Sync
        ((Operation => FQ.Queue_Open, Options => Unsigned_32 (Options),
          Length => Unsigned_64 (Path'Length), Arena_Offset => 0, others => <>),
         Answer, OK);
      if OK and then Answer.Answer.Status = FS.REPLY_OK then
         Handle := Answer.Answer.Value;
         return True;
      end if;
      return False;
   end Open_File;

   function Close_File_Sync (Handle : Unsigned_64) return Boolean is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Do_Sync
        ((Operation => FQ.Queue_Close, Handle => Handle, others => <>), Answer, OK);
      return OK and then Answer.Answer.Status = FS.REPLY_OK;
   end Close_File_Sync;

   function Write_Block_Sync
     (Handle, Position : Unsigned_64; Length : Natural;
      Arena_Offset : Unsigned_64 := 0) return Boolean
   is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Do_Sync
        ((Operation => FQ.Queue_Write_At, Handle => Handle, Position => Position,
          Length => Unsigned_64 (Length), Arena_Offset => Arena_Offset, others => <>),
         Answer, OK);
      return OK and then Answer.Answer.Status = FS.REPLY_OK
        and then Answer.Answer.Value = Unsigned_64 (Length);
   end Write_Block_Sync;

   function Read_Block_Sync
     (Handle, Position : Unsigned_64; Length : Natural;
      Arena_Offset : Unsigned_64 := 0) return Boolean
   is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Do_Sync
        ((Operation => FQ.Queue_Read_At, Handle => Handle, Position => Position,
          Length => Unsigned_64 (Length), Arena_Offset => Arena_Offset, others => <>),
         Answer, OK);
      return OK and then Answer.Answer.Status = FS.REPLY_OK
        and then Answer.Answer.Value = Unsigned_64 (Length);
   end Read_Block_Sync;

   function Flush_Handle (Handle : Unsigned_64) return Boolean is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Do_Sync ((Operation => FQ.Queue_Flush, Handle => Handle, others => <>), Answer, OK);
      return OK and then Answer.Answer.Status = FS.REPLY_OK;
   end Flush_Handle;

   function Unlink_Path (Path : String) return Boolean is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Put_Path_At (0, Path);
      Do_Sync
        ((Operation => FQ.Queue_Unlink, Length => Unsigned_64 (Path'Length),
          Arena_Offset => 0, others => <>),
         Answer, OK);
      return OK and then Answer.Answer.Status = FS.REPLY_OK;
   end Unlink_Path;

   function Ensure_Directory (Path : String) return Boolean is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Put_Path_At (0, Path);
      Do_Sync
        ((Operation => FQ.Queue_Mkdir, Length => Unsigned_64 (Path'Length),
          Arena_Offset => 0, others => <>),
         Answer, OK);
      return OK and then (Answer.Answer.Status = FS.REPLY_OK
                          or else Answer.Answer.Status = FS.REPLY_ALREADY_EXISTS);
   end Ensure_Directory;

   function Remove_Directory (Path : String) return Boolean is
      Answer : Q.Completion;
      OK     : Boolean;
   begin
      Put_Path_At (0, Path);
      Do_Sync
        ((Operation => FQ.Queue_Rmdir, Length => Unsigned_64 (Path'Length),
          Arena_Offset => 0, others => <>),
         Answer, OK);
      return OK and then Answer.Answer.Status = FS.REPLY_OK;
   end Remove_Directory;

   ---------------------------------------------------------------------------
   --  Built-in session coherence self-checks
   ---------------------------------------------------------------------------

   function Check_Passed (Condition : Boolean; Name : String) return Boolean is
   begin
      Print_Line
        ("fs-bench-ada: coherence " & Name & (if Condition then " PASS" else " FAIL"));
      return Condition;
   end Check_Passed;

   function Run_Coherence return Boolean is
      File_Path : constant String := Base_Dir & "/coherence";
      Sub_Dir   : constant String := Base_Dir & "/coherence-dir";
      H1, H2    : Unsigned_64 := 0;
      Answer    : Q.Completion;
      OK        : Boolean;
      All_OK    : Boolean := True;
      Match     : Boolean;
   begin
      if not Open_File
        (File_Path, FS.OPEN_CREATE or FS.OPEN_TRUNCATE or FS.OPEN_READ_WRITE, H1)
      then
         return Check_Passed (False, "open-h1");
      end if;
      if not Open_File (File_Path, FS.OPEN_READ_WRITE, H2) then
         OK := Close_File_Sync (H1);
         return Check_Passed (False, "open-h2");
      end if;

      --  1. Write 'A' through H1, read through H2.
      Fill_Block (Local_Block, Character'Pos ('A'));
      Copy_Bytes (Sessions.Arena (Session), Local_Block'Address, Block_Bytes);
      OK := Write_Block_Sync (H1, 0, Block_Bytes)
        and then Read_Block_Sync (H2, 0, Block_Bytes);
      if OK then
         Copy_Bytes (Local_Block'Address, Sessions.Arena (Session), Block_Bytes);
         Match := (for all B of Local_Block => B = Character'Pos ('A'));
      else
         Match := False;
      end if;
      All_OK := Check_Passed (OK and then Match, "first-read") and then All_OK;

      --  2. Write 'B' through H2, read through H1.
      Fill_Block (Local_Block, Character'Pos ('B'));
      Copy_Bytes (Sessions.Arena (Session), Local_Block'Address, Block_Bytes);
      OK := Write_Block_Sync (H2, 0, Block_Bytes)
        and then Read_Block_Sync (H1, 0, Block_Bytes);
      if OK then
         Copy_Bytes (Local_Block'Address, Sessions.Arena (Session), Block_Bytes);
         Match := (for all B of Local_Block => B = Character'Pos ('B'));
      else
         Match := False;
      end if;
      All_OK := Check_Passed (OK and then Match, "read-after-other-write") and then All_OK;

      --  3. Flush through H1.
      All_OK := Check_Passed (Flush_Handle (H1), "fsync") and then All_OK;

      --  4. Extend with sparse gap: write 'C' at offset 2 * Block_Bytes, check gap zero + tail 'C'.
      Fill_Block (Local_Block, Character'Pos ('C'));
      Copy_Bytes (Sessions.Arena (Session), Local_Block'Address, Block_Bytes);
      OK := Write_Block_Sync (H1, Unsigned_64 (2 * Block_Bytes), Block_Bytes)
        and then Read_Block_Sync (H2, Unsigned_64 (Block_Bytes), Block_Bytes);
      if OK then
         Copy_Bytes (Local_Block'Address, Sessions.Arena (Session), Block_Bytes);
         Match := (for all B of Local_Block => B = 0);
      else
         Match := False;
      end if;
      if Match then
         OK := Read_Block_Sync (H2, Unsigned_64 (2 * Block_Bytes), Block_Bytes);
         if OK then
            Copy_Bytes (Local_Block'Address, Sessions.Arena (Session), Block_Bytes);
            Match := (for all B of Local_Block => B = Character'Pos ('C'));
         else
            Match := False;
         end if;
      end if;
      All_OK := Check_Passed (OK and then Match, "extend-and-gap") and then All_OK;

      OK := Close_File_Sync (H2) and then Close_File_Sync (H1);
      if not OK then
         All_OK := Check_Passed (False, "close-handles") and then All_OK;
      end if;

      --  5. Unlink and verify NOT_FOUND.
      OK := Unlink_Path (File_Path);
      if OK then
         Put_Path_At (0, File_Path);
         Do_Sync
           ((Operation => FQ.Queue_Open, Options => Unsigned_32 (FS.OPEN_READ_ONLY),
             Length => Unsigned_64 (File_Path'Length), Arena_Offset => 0, others => <>),
            Answer, OK);
         OK := OK and then Answer.Answer.Status = FS.REPLY_NOT_FOUND;
      end if;
      All_OK := Check_Passed (OK, "unlink") and then All_OK;

      --  6. Mkdir / Rmdir round-trip.
      OK := Ensure_Directory (Sub_Dir) and then Remove_Directory (Sub_Dir);
      All_OK := Check_Passed (OK, "mkdir-rmdir") and then All_OK;

      return All_OK;
   end Run_Coherence;

   ---------------------------------------------------------------------------
   --  Benchmarks
   ---------------------------------------------------------------------------

   function Run_Seq_Write (Path : String; Round : Positive) return Boolean is
      Handle     : Unsigned_64;
      T0, T1, T2 : Unsigned_64;
      At_Byte    : Unsigned_64 := 0;
      Base_Block : Unsigned_64;
      Ignore_OK  : Boolean;
   begin
      if not Open_File
        (Path, FS.OPEN_CREATE or FS.OPEN_TRUNCATE or FS.OPEN_READ_WRITE, Handle)
      then
         Report_Fail ("seq-write", "open");
         return False;
      end if;
      Fill_Chunk (Storage_Element (Round));
      T0 := Clock.Read_Counter;
      while At_Byte < File_Bytes loop
         Base_Block := At_Byte / Block_Bytes;
         for B in 0 .. Blocks_Per_Chunk - 1 loop
            Stamp_Block_At
              (Local_Chunk'Address + Storage_Offset (B * Block_Bytes),
               Base_Block + Unsigned_64 (B), Unsigned_64 (Round));
         end loop;
         Copy_Bytes (Sessions.Arena (Session), Local_Chunk'Address, Chunk_Bytes);
         if not Write_Block_Sync (Handle, At_Byte, Chunk_Bytes) then
            Ignore_OK := Close_File_Sync (Handle);
            Report_Fail ("seq-write", "write");
            return False;
         end if;
         At_Byte := At_Byte + Chunk_Bytes;
      end loop;
      T1 := Clock.Read_Counter;
      if not Flush_Handle (Handle) then
         Ignore_OK := Close_File_Sync (Handle);
         Report_Fail ("seq-write", "flush");
         return False;
      end if;
      T2 := Clock.Read_Counter;
      if not Close_File_Sync (Handle) then
         Report_Fail ("seq-write", "close");
         return False;
      end if;
      Print_Line
        ("fs-bench-ada: seq-write" &
         " round=" & Trim_Nat (Round) &
         " bytes=" & Trim_U64 (File_Bytes) &
         " write_ms=" & Format_Tenths (Ticks_To_Tenths_Ms (T1 - T0)) &
         " fsync_ms=" & Format_Tenths (Ticks_To_Tenths_Ms (T2 - T1)) &
         " MBps=" & Format_Tenths (MBps_Tenths (File_Bytes, T2 - T0)));
      return True;
   end Run_Seq_Write;

   function Run_Seq_Read (Path : String; Round : Positive) return Boolean is
      Handle     : Unsigned_64;
      T0, T1     : Unsigned_64;
      At_Byte    : Unsigned_64 := 0;
      Base_Block : Unsigned_64;
      Ignore_OK  : Boolean;
   begin
      if not Open_File (Path, FS.OPEN_READ_ONLY, Handle) then
         Report_Fail ("seq-read", "open");
         return False;
      end if;
      T0 := Clock.Read_Counter;
      while At_Byte < File_Bytes loop
         if not Read_Block_Sync (Handle, At_Byte, Chunk_Bytes) then
            Ignore_OK := Close_File_Sync (Handle);
            Report_Fail ("seq-read", "read");
            return False;
         end if;
         --  Copy_Then_Validate: copy out of shared arena before checking stamps.
         Copy_Bytes (Local_Chunk'Address, Sessions.Arena (Session), Chunk_Bytes);
         Base_Block := At_Byte / Block_Bytes;
         for B in 0 .. Blocks_Per_Chunk - 1 loop
            if not Is_Stamped_At
              (Local_Chunk'Address + Storage_Offset (B * Block_Bytes),
               Base_Block + Unsigned_64 (B))
            then
               Ignore_OK := Close_File_Sync (Handle);
               Report_Fail ("seq-read", "content");
               return False;
            end if;
         end loop;
         At_Byte := At_Byte + Chunk_Bytes;
      end loop;
      T1 := Clock.Read_Counter;
      if not Close_File_Sync (Handle) then
         Report_Fail ("seq-read", "close");
         return False;
      end if;
      Print_Line
        ("fs-bench-ada: seq-read" &
         " round=" & Trim_Nat (Round) &
         " bytes=" & Trim_U64 (File_Bytes) &
         " ms=" & Format_Tenths (Ticks_To_Tenths_Ms (T1 - T0)) &
         " MBps=" & Format_Tenths (MBps_Tenths (File_Bytes, T1 - T0)));
      return True;
   end Run_Seq_Read;

   function Run_Rand_Read_QD1 (Path : String; Round : Positive) return Boolean is
      Handle    : Unsigned_64;
      T0, S0    : Unsigned_64;
      Block_Num : Unsigned_64;
      Ignore_OK : Boolean;
   begin
      if not Open_File (Path, FS.OPEN_READ_ONLY, Handle) then
         Report_Fail ("rand-read-qd1", "open");
         return False;
      end if;
      T0 := Clock.Read_Counter;
      for I in 1 .. Random_Ops loop
         Block_Num := Next_Random_Block;
         S0        := Clock.Read_Counter;
         if not Read_Block_Sync (Handle, Block_Num * Block_Bytes, Block_Bytes) then
            Ignore_OK := Close_File_Sync (Handle);
            Report_Fail ("rand-read-qd1", "read");
            return False;
         end if;
         Copy_Bytes (Local_Block'Address, Sessions.Arena (Session), Block_Bytes);
         Samples (I) := Clock.Read_Counter - S0;
         if not Is_Stamped_At (Local_Block'Address, Block_Num) then
            Ignore_OK := Close_File_Sync (Handle);
            Report_Fail ("rand-read-qd1", "content");
            return False;
         end if;
      end loop;
      Report_Latency ("rand-read-qd1", Round, Random_Ops, Clock.Read_Counter - T0);
      return Close_File_Sync (Handle);
   end Run_Rand_Read_QD1;

   function Run_Rand_Read_Pipelined (Path : String; Round : Positive) return Boolean is
      subtype Slot_Index is Natural range 0 .. Pipeline_Depth - 1;
      Slot_Busy  : array (Slot_Index) of Boolean := [others => False];
      Slot_Tag   : array (Slot_Index) of Sessions.Token := [others => 0];
      Slot_Block : array (Slot_Index) of Unsigned_64 := [others => 0];
      Slot_Start : array (Slot_Index) of Unsigned_64 := [others => 0];

      Handle    : Unsigned_64;
      Submitted : Natural := 0;
      Completed : Natural := 0;
      In_Flight : Natural := 0;
      T0        : Unsigned_64;
      Item      : Q.Completion;
      Got       : Boolean;
      Ignore_OK : Boolean;

      function Find_Free_Slot return Integer is
      begin
         for S in Slot_Index loop
            if not Slot_Busy (S) then
               return S;
            end if;
         end loop;
         return -1;
      end Find_Free_Slot;

      function Process_Reply (Reply : Q.Completion) return Boolean is
         Now   : constant Unsigned_64 := Clock.Read_Counter;
         Found : Integer := -1;
      begin
         for S in Slot_Index loop
            if Slot_Busy (S) and then Slot_Tag (S) = Reply.Tag then
               Found := S;
               exit;
            end if;
         end loop;
         if Found < 0 then
            return False;
         end if;
         if Reply.Answer.Status /= FS.REPLY_OK or else Reply.Answer.Value /= Block_Bytes then
            return False;
         end if;
         Copy_Bytes
           (Local_Block'Address,
            Sessions.Arena (Session) + Storage_Offset (Found * Block_Bytes),
            Block_Bytes);
         if not Is_Stamped_At (Local_Block'Address, Slot_Block (Found)) then
            return False;
         end if;
         Completed           := Completed + 1;
         Samples (Completed) := Now - Slot_Start (Found);
         Slot_Busy (Found)   := False;
         In_Flight           := In_Flight - 1;
         return True;
      end Process_Reply;
   begin
      if not Open_File (Path, FS.OPEN_READ_ONLY, Handle) then
         Report_Fail ("rand-read-qd32", "open");
         return False;
      end if;
      T0 := Clock.Read_Counter;
      while Completed < Random_Ops loop
         while Submitted < Random_Ops and then In_Flight < Pipeline_Depth
           and then Sessions.Can_Submit (Session)
         loop
            declare
               Slot      : constant Integer := Find_Free_Slot;
               Block_Num : constant Unsigned_64 := Next_Random_Block;
               Tag       : Sessions.Token;
            begin
               exit when Slot < 0;
               Slot_Start (Slot) := Clock.Read_Counter;
               Sessions.Submit
                 (Session,
                  (Operation => FQ.Queue_Read_At, Handle => Handle,
                   Position => Block_Num * Block_Bytes, Length => Block_Bytes,
                   Arena_Offset => Unsigned_64 (Slot * Block_Bytes), others => <>),
                  Tag);
               if Tag = 0 then
                  Drain_Outstanding (Ignore_OK);
                  Ignore_OK := Close_File_Sync (Handle);
                  Report_Fail ("rand-read-qd32", "submit");
                  return False;
               end if;
               Slot_Busy (Slot)  := True;
               Slot_Tag (Slot)   := Tag;
               Slot_Block (Slot) := Block_Num;
               Submitted         := Submitted + 1;
               In_Flight         := In_Flight + 1;
            end;
         end loop;

         --  Drain all ready completions; block if pipeline is full or all submitted.
         loop
            Sessions.Reap (Session, Item, Got);
            if Got then
               if not Process_Reply (Item) then
                  Drain_Outstanding (Ignore_OK);
                  Ignore_OK := Close_File_Sync (Handle);
                  Report_Fail ("rand-read-qd32", "verify");
                  return False;
               end if;
            else
               exit when In_Flight < Pipeline_Depth and then Submitted < Random_Ops;
               exit when Completed = Random_Ops;
               if not Wait_For_Completion (Item) or else not Process_Reply (Item) then
                  Drain_Outstanding (Ignore_OK);
                  Ignore_OK := Close_File_Sync (Handle);
                  Report_Fail ("rand-read-qd32", "wait");
                  return False;
               end if;
            end if;
         end loop;
      end loop;
      Report_Latency ("rand-read-qd32", Round, Random_Ops, Clock.Read_Counter - T0);
      return Close_File_Sync (Handle);
   end Run_Rand_Read_Pipelined;

   function Run_Rand_Write_QD1
     (Path, Op : String; Round, Ops : Positive; Sync_Each : Boolean) return Boolean
   is
      Handle    : Unsigned_64;
      T0, S0    : Unsigned_64;
      Block_Num : Unsigned_64;
      Ignore_OK : Boolean;
   begin
      if not Open_File (Path, FS.OPEN_READ_WRITE, Handle) then
         Report_Fail (Op, "open");
         return False;
      end if;
      Fill_Block (Local_Block, Storage_Element (Round));
      T0 := Clock.Read_Counter;
      for I in 1 .. Ops loop
         Block_Num := Next_Random_Block;
         Stamp_Block_At (Local_Block'Address, Block_Num, Unsigned_64 (Round));
         S0 := Clock.Read_Counter;
         Copy_Bytes (Sessions.Arena (Session), Local_Block'Address, Block_Bytes);
         if not Write_Block_Sync (Handle, Block_Num * Block_Bytes, Block_Bytes) then
            Ignore_OK := Close_File_Sync (Handle);
            Report_Fail (Op, "write");
            return False;
         end if;
         if Sync_Each and then not Flush_Handle (Handle) then
            Ignore_OK := Close_File_Sync (Handle);
            Report_Fail (Op, "flush");
            return False;
         end if;
         Samples (I) := Clock.Read_Counter - S0;
      end loop;
      Report_Latency (Op, Round, Ops, Clock.Read_Counter - T0);
      return Close_File_Sync (Handle);
   end Run_Rand_Write_QD1;

   function Run_Rand_Write_Pipelined (Path : String; Round : Positive) return Boolean is
      subtype Slot_Index is Natural range 0 .. Pipeline_Depth - 1;
      Slot_Busy  : array (Slot_Index) of Boolean := [others => False];
      Slot_Tag   : array (Slot_Index) of Sessions.Token := [others => 0];
      Slot_Start : array (Slot_Index) of Unsigned_64 := [others => 0];

      Handle    : Unsigned_64;
      Submitted : Natural := 0;
      Completed : Natural := 0;
      In_Flight : Natural := 0;
      T0        : Unsigned_64;
      Item      : Q.Completion;
      Got       : Boolean;
      Ignore_OK : Boolean;

      function Find_Free_Slot return Integer is
      begin
         for S in Slot_Index loop
            if not Slot_Busy (S) then
               return S;
            end if;
         end loop;
         return -1;
      end Find_Free_Slot;

      function Process_Reply (Reply : Q.Completion) return Boolean is
         Now   : constant Unsigned_64 := Clock.Read_Counter;
         Found : Integer := -1;
      begin
         for S in Slot_Index loop
            if Slot_Busy (S) and then Slot_Tag (S) = Reply.Tag then
               Found := S;
               exit;
            end if;
         end loop;
         if Found < 0 then
            return False;
         end if;
         if Reply.Answer.Status /= FS.REPLY_OK or else Reply.Answer.Value /= Block_Bytes then
            return False;
         end if;
         Completed           := Completed + 1;
         Samples (Completed) := Now - Slot_Start (Found);
         Slot_Busy (Found)   := False;
         In_Flight           := In_Flight - 1;
         return True;
      end Process_Reply;
   begin
      if not Open_File (Path, FS.OPEN_READ_WRITE, Handle) then
         Report_Fail ("rand-write-qd32", "open");
         return False;
      end if;
      Fill_Block (Local_Block, Storage_Element (Round));
      T0 := Clock.Read_Counter;
      while Completed < Random_Ops loop
         while Submitted < Random_Ops and then In_Flight < Pipeline_Depth
           and then Sessions.Can_Submit (Session)
         loop
            declare
               Slot      : constant Integer := Find_Free_Slot;
               Block_Num : constant Unsigned_64 := Next_Random_Block;
               Tag       : Sessions.Token;
            begin
               exit when Slot < 0;
               Stamp_Block_At (Local_Block'Address, Block_Num, Unsigned_64 (Round));
               Slot_Start (Slot) := Clock.Read_Counter;
               Copy_Bytes
                 (Sessions.Arena (Session) + Storage_Offset (Slot * Block_Bytes),
                  Local_Block'Address, Block_Bytes);
               Sessions.Submit
                 (Session,
                  (Operation => FQ.Queue_Write_At, Handle => Handle,
                   Position => Block_Num * Block_Bytes, Length => Block_Bytes,
                   Arena_Offset => Unsigned_64 (Slot * Block_Bytes), others => <>),
                  Tag);
               if Tag = 0 then
                  Drain_Outstanding (Ignore_OK);
                  Ignore_OK := Close_File_Sync (Handle);
                  Report_Fail ("rand-write-qd32", "submit");
                  return False;
               end if;
               Slot_Busy (Slot) := True;
               Slot_Tag (Slot)  := Tag;
               Submitted        := Submitted + 1;
               In_Flight        := In_Flight + 1;
            end;
         end loop;

         loop
            Sessions.Reap (Session, Item, Got);
            if Got then
               if not Process_Reply (Item) then
                  Drain_Outstanding (Ignore_OK);
                  Ignore_OK := Close_File_Sync (Handle);
                  Report_Fail ("rand-write-qd32", "write");
                  return False;
               end if;
            else
               exit when In_Flight < Pipeline_Depth and then Submitted < Random_Ops;
               exit when Completed = Random_Ops;
               if not Wait_For_Completion (Item) or else not Process_Reply (Item) then
                  Drain_Outstanding (Ignore_OK);
                  Ignore_OK := Close_File_Sync (Handle);
                  Report_Fail ("rand-write-qd32", "wait");
                  return False;
               end if;
            end if;
         end loop;
      end loop;
      Report_Latency ("rand-write-qd32", Round, Random_Ops, Clock.Read_Counter - T0);
      return Close_File_Sync (Handle);
   end Run_Rand_Write_Pipelined;

   function Four_Digits (Index : Natural) return String is
      D3 : constant Character := Character'Val (Character'Pos ('0') + (Index / 1000) mod 10);
      D2 : constant Character := Character'Val (Character'Pos ('0') + (Index / 100) mod 10);
      D1 : constant Character := Character'Val (Character'Pos ('0') + (Index / 10) mod 10);
      D0 : constant Character := Character'Val (Character'Pos ('0') + Index mod 10);
   begin
      return [D3, D2, D1, D0];
   end Four_Digits;

   function Run_Small_Files (Round : Positive) return Boolean is
      Dir_Path  : constant String := Base_Dir & "/r" & Trim_Nat (Round);
      Handle    : Unsigned_64;
      T0        : Unsigned_64;
      OK        : Boolean;
      Ignore_OK : Boolean;
   begin
      if not Ensure_Directory (Dir_Path) then
         Report_Fail ("create", "directory");
         return False;
      end if;

      --  1. create: 1,000 files (open O_CREAT|O_EXCL|O_WRONLY + 4 KiB write + async close)
      Fill_Block (Local_Block, Storage_Element (Character'Pos ('a') + Round));
      T0 := Clock.Read_Counter;
      for I in 0 .. Small_Files - 1 loop
         declare
            Name : constant String := Dir_Path & "/f" & Four_Digits (I);
         begin
            if not Open_File
              (Name, FS.OPEN_CREATE or FS.OPEN_EXCLUSIVE or FS.OPEN_WRITE_ONLY, Handle)
            then
               Report_Fail ("create", "open");
               return False;
            end if;
            Stamp_Block_At (Local_Block'Address, Unsigned_64 (I), Unsigned_64 (Round));
            Copy_Bytes (Sessions.Arena (Session), Local_Block'Address, Block_Bytes);
            if not Write_Block_Sync (Handle, 0, Block_Bytes) then
               Ignore_OK := Close_File_Sync (Handle);
               Report_Fail ("create", "write");
               return False;
            end if;
            Submit_Async_Close (Handle, OK);
            if not OK then
               Report_Fail ("create", "close");
               return False;
            end if;
         end;
      end loop;
      Drain_Outstanding (OK);
      if not OK then
         Report_Fail ("create", "drain");
         return False;
      end if;
      Report_Rate ("create", Round, Small_Files, Clock.Read_Counter - T0);

      --  2. open-read (uncached native queue round-trip per file)
      T0 := Clock.Read_Counter;
      for I in 0 .. Small_Files - 1 loop
         declare
            Name : constant String := Dir_Path & "/f" & Four_Digits (I);
         begin
            if not Open_File (Name, FS.OPEN_READ_ONLY, Handle) then
               Report_Fail ("open-read", "open");
               return False;
            end if;
            if not Read_Block_Sync (Handle, 0, Block_Bytes) then
               Ignore_OK := Close_File_Sync (Handle);
               Report_Fail ("open-read", "read");
               return False;
            end if;
            Copy_Bytes (Local_Block'Address, Sessions.Arena (Session), Block_Bytes);
            Submit_Async_Close (Handle, OK);
            if not OK then
               Report_Fail ("open-read", "close");
               return False;
            end if;
            if not Is_Stamped_At (Local_Block'Address, Unsigned_64 (I)) then
               Drain_Outstanding (Ignore_OK);
               Report_Fail ("open-read", "content");
               return False;
            end if;
         end;
      end loop;
      Drain_Outstanding (OK);
      if not OK then
         Report_Fail ("open-read", "drain");
         return False;
      end if;
      Report_Rate ("open-read", Round, Small_Files, Clock.Read_Counter - T0);

      --  3. list: batched Queue_Read_Directory (64 pages per request, no metadata)
      declare
         Answer       : Q.Completion;
         Dir_Handle   : Unsigned_64;
         Found        : Natural := 0;
         Listing_Done : Boolean := False;
      begin
         T0 := Clock.Read_Counter;
         Put_Path_At (0, Dir_Path);
         Do_Sync
           ((Operation => FQ.Queue_Open_Directory,
             Length => Unsigned_64 (Dir_Path'Length), Arena_Offset => 0, others => <>),
            Answer, OK);
         if not OK or else Answer.Answer.Status /= FS.REPLY_OK then
            Report_Fail ("list", "open-dir");
            return False;
         end if;
         Dir_Handle := Answer.Answer.Value;
         while not Listing_Done loop
            Do_Sync
              ((Operation => FQ.Queue_Read_Directory, Options => 0, Handle => Dir_Handle,
                Length => Unsigned_64 (Dir_Batch_Pages * DP.Page_Bytes),
                Arena_Offset => 0, others => <>),
               Answer, OK);
            if not OK or else Answer.Answer.Status /= FS.REPLY_OK
              or else Answer.Answer.Value = 0
              or else Answer.Answer.Value > Dir_Batch_Pages
            then
               Do_Sync
                 ((Operation => FQ.Queue_Close_Directory, Handle => Dir_Handle, others => <>),
                  Answer, Ignore_OK);
               Report_Fail ("list", "read-dir");
               return False;
            end if;
            for P in 0 .. Natural (Answer.Answer.Value) - 1 loop
               declare
                  Valid       : Boolean;
                  Count       : DP.Entry_Count;
                  Used        : DP.Used_Bytes;
                  Ended       : Boolean;
                  Resume      : Unsigned_64;
                  Stamp       : Unsigned_64;
                  Offset      : Natural := DP.Header_Bytes;
                  Obj         : Unsigned_64;
                  Kind        : Unsigned_8;
                  Name_Offset : Natural;
                  Len         : DP.Name_Length;
                  Next        : Natural;
                  Got_E       : Boolean;
               begin
                  Copy_Bytes
                    (Local_Page'Address,
                     Sessions.Arena (Session) + Storage_Offset (P * DP.Page_Bytes),
                     DP.Page_Bytes);
                  DP.Check (Local_Page, Valid, Count, Used, Ended, Resume, Stamp);
                  if not Valid then
                     Do_Sync
                       ((Operation => FQ.Queue_Close_Directory, Handle => Dir_Handle,
                         others => <>), Answer, Ignore_OK);
                     Report_Fail ("list", "invalid-page");
                     return False;
                  end if;
                  for E in 1 .. Count loop
                     DP.Get_Entry_Meta
                       (Local_Page, Offset, Used, Obj, Kind, Name_Offset, Len, Next, Got_E);
                     if not Got_E then
                        Do_Sync
                          ((Operation => FQ.Queue_Close_Directory, Handle => Dir_Handle,
                            others => <>), Answer, Ignore_OK);
                        Report_Fail ("list", "invalid-entry");
                        return False;
                     end if;
                     if Local_Page (Name_Offset) = Character'Pos ('f') then
                        Found := Found + 1;
                     end if;
                     Offset := Next;
                  end loop;
                  if Ended then
                     Listing_Done := True;
                     exit;
                  end if;
               end;
            end loop;
         end loop;
         Do_Sync
           ((Operation => FQ.Queue_Close_Directory, Handle => Dir_Handle, others => <>),
            Answer, OK);
         if not OK or else Answer.Answer.Status /= FS.REPLY_OK or else Found /= Small_Files then
            Print_Line ("fs-bench-ada: list found=" & Trim_Nat (Found));
            Report_Fail ("list", "count");
            return False;
         end if;
         Report_Rate ("list", Round, Small_Files, Clock.Read_Counter - T0);
      end;

      --  4. unlink: 1,000 files
      T0 := Clock.Read_Counter;
      for I in 0 .. Small_Files - 1 loop
         declare
            Name : constant String := Dir_Path & "/f" & Four_Digits (I);
         begin
            if not Unlink_Path (Name) then
               Report_Fail ("unlink", "unlink");
               return False;
            end if;
         end;
      end loop;
      Report_Rate ("unlink", Round, Small_Files, Clock.Read_Counter - T0);

      --  Remove the round directory so the volume stays clean.
      Ignore_OK := Remove_Directory (Dir_Path);
      return True;
   end Run_Small_Files;

   ---------------------------------------------------------------------------
   --  Top-level runner
   ---------------------------------------------------------------------------

   procedure Run is
      Data_Path : constant String := Base_Dir & "/data";
      Opened    : Boolean := False;
      Failures  : Natural := 0;
      Ignore_OK : Boolean;
   begin
      Clock.Calibrate (Ticks_Per_Ms);
      if Ticks_Per_Ms = 0 then
         Print_Line ("fs-bench-ada: FAIL clock calibration");
         return;
      end if;

      Sessions.Open (Session, Startup.Filesystem, FQ.Transfer_Pages, Opened);
      if not Opened then
         Print_Line ("fs-bench-ada: FAIL session open");
         return;
      end if;

      if not Ensure_Directory (Base_Dir) then
         Sessions.Close (Session);
         Print_Line ("fs-bench-ada: FAIL base directory");
         return;
      end if;

      Print_Line
        ("fs-bench-ada: start dir=" & Base_Dir &
         " file_mib=" & Trim_Nat (File_MiB) &
         " chunk=" & Trim_Nat (Chunk_Bytes) &
         " block=" & Trim_Nat (Block_Bytes) &
         " random_ops=" & Trim_Nat (Random_Ops) &
         " fsync_ops=" & Trim_Nat (Fsync_Ops) &
         " small_files=" & Trim_Nat (Small_Files) &
         " pipeline_qd=" & Trim_Nat (Pipeline_Depth));
      Print_Line
        ("fs-bench-ada: clock tsc ticks_per_us=" &
         Format_Tenths ((Ticks_Per_Ms * 10 + 500) / 1_000));

      if not Run_Coherence then
         Failures := Failures + 1;
      end if;

      for R in 1 .. Rounds loop
         if not Run_Seq_Write (Data_Path, R) then
            Failures := Failures + 1;
         else
            if not Run_Seq_Read (Data_Path, R) then
               Failures := Failures + 1;
            end if;
            if not Run_Rand_Read_QD1 (Data_Path, R) then
               Failures := Failures + 1;
            end if;
            if not Run_Rand_Read_Pipelined (Data_Path, R) then
               Failures := Failures + 1;
            end if;
            if not Run_Rand_Write_QD1 (Data_Path, "rand-write-qd1", R, Random_Ops, False) then
               Failures := Failures + 1;
            end if;
            if not Run_Rand_Write_Pipelined (Data_Path, R) then
               Failures := Failures + 1;
            end if;
            if not Run_Rand_Write_QD1
              (Data_Path, "rand-write-fsync", R, Fsync_Ops, True)
            then
               Failures := Failures + 1;
            end if;
            if not Run_Small_Files (R) then
               Failures := Failures + 1;
            end if;
         end if;
      end loop;

      Ignore_OK := Unlink_Path (Data_Path);
      Sessions.Close (Session);

      if Failures = 0 then
         Print_Line ("fs-bench-ada: done");
      else
         Print_Line ("fs-bench-ada: FAIL");
      end if;
   end Run;

end Fs_Bench_Ada;
