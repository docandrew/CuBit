------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Zero-buffer-when-idle, shared-pool TCP receive queue with out-of-order
--  reassembly (C100K/C1M per-connection memory optimization).
--
--  @description
--  Replaces the 128 KiB inline array in TCP_Receive_Queue with a compact
--  slot table (~208 bytes for a full 64 KiB TCP window). Each allocated chunk
--  from Chunks (e.g., 4 KiB) stores Data_Bytes = Chunk_Size / 2 payload bytes
--  in 1 .. Data_Bytes and Data_Bytes presence flags (0/1) in
--  Data_Bytes + 1 .. 2 * Data_Bytes.
--
--  Idle connections hold ZERO chunks in the pool. Chunks are allocated lazily
--  on Insert and released back to the shared pool the instant Read drains
--  the last present byte from that chunk. Under pool exhaustion, Insert
--  stops cleanly at Stored <= Fitting and never advances RCV.NXT past
--  unstored bytes.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;   use Interfaces;
with TCP_Sequence; use TCP_Sequence;
with TCP_Limits;
with Chunk_Pool;

generic
   with package Chunks is new Chunk_Pool (<>);
   Max_Chunks : Positive;
package Chunked_Receive_Queue with SPARK_Mode is
   Data_Bytes : constant Positive := Chunks.Chunk_Size / 2;
   pragma Compile_Time_Error
     (Chunks.Chunk_Size < 2 or else Chunks.Chunk_Size mod 2 /= 0,
      "Chunk_Size must be an even positive byte count");
   pragma Compile_Time_Error
     (Max_Chunks > TCP_Limits.Maximum_Scaled_Window / Data_Bytes,
      "receive window must stay below a quarter of the sequence space");

   Capacity : constant Positive := Max_Chunks * Data_Bytes;

   type Byte_Array is array (Positive range <>) of Unsigned_8;

   subtype Byte_Count  is Natural range 0 .. Capacity;
   subtype Byte_Offset is Byte_Count range 0 .. Capacity - 1;
   subtype Chunk_Slot  is Natural range 0 .. Max_Chunks - 1;
   subtype Maybe_Chunk is Natural range 0 .. Chunks.Chunk_Count;
   No_Chunk : constant Maybe_Chunk := 0;
   use type Chunks.Block;

   type Queue is private;

   function Owner_Of (Q : Queue) return Chunks.Owner_Id;
   function Read_Start (Q : Queue) return Seq;
   function Ready (Q : Queue) return Byte_Count;
   function Rcv_Nxt (Q : Queue) return Seq is (Read_Start (Q) + Seq (Ready (Q)));
   function Window (Q : Queue) return Byte_Count is (Capacity - Ready (Q));
   function Chunks_Held (Q : Queue) return Natural;

   function Valid (Q : Queue; P : Chunks.Pool) return Boolean with Ghost;

   function Present (Q : Queue; P : Chunks.Pool; Off : Byte_Offset) return Boolean
   with Pre => Valid (Q, P);

   function Element (Q : Queue; P : Chunks.Pool; Off : Byte_Offset) return Unsigned_8
   with Pre => Valid (Q, P);

   function Contiguous (Q : Queue; P : Chunks.Pool) return Boolean
   with Ghost, Pre => Valid (Q, P);

   --  Other owners' chunks in P were untouched (matches Chunked_Send_Queue.Isolated).
   function Isolated (O : Chunks.Owner_Id; A, B : Chunks.Pool) return Boolean is
     (for all C in Chunks.Chunk_Id =>
        (if Chunks.Owner (A, C) /= O and then Chunks.Owner (A, C) /= Chunks.Free then
           Chunks.Owner (B, C) = Chunks.Owner (A, C) and then
           Chunks.Contents (B, C) = Chunks.Contents (A, C)))
   with Ghost;

   procedure Initialize
     (Q     : out Queue;
      P     : Chunks.Pool;
      Me    : Chunks.Owner_Id;
      Start : Seq)
   with
     Pre  => Chunks.Valid (P),
     Post => Valid (Q, P) and then Owner_Of (Q) = Me and then
             Read_Start (Q) = Start and then Ready (Q) = 0 and then
             Chunks_Held (Q) = 0 and then Contiguous (Q, P);

   --  Release every chunk Q holds back to P and reset Start.
   procedure Release_All
     (Q     : in out Queue;
      P     : in out Chunks.Pool;
      Start : Seq := 0)
   with
     Pre  => Valid (Q, P),
     Post => Valid (Q, P) and then Owner_Of (Q) = Owner_Of (Q'Old) and then
             Isolated (Owner_Of (Q), P'Old, P) and then
             Read_Start (Q) = Start and then Ready (Q) = 0 and then
             Chunks_Held (Q) = 0 and then Contiguous (Q, P);

   function Fitting (Offset : Byte_Offset; Length : Natural) return Byte_Count is
     (Natural'Min (Length, Capacity - Offset));

   --  Insert bytes at Offset (>= Ready). Allocates chunks lazily from P.
   --  If P runs out of free chunks, stops cleanly at Stored <= Fitting.
   procedure Insert
     (Q      : in out Queue;
      P      : in out Chunks.Pool;
      Offset : Byte_Offset;
      Data   : Byte_Array;
      Stored : out Byte_Count)
   with
     Pre  => Valid (Q, P) and then Contiguous (Q, P) and then
             Offset >= Ready (Q) and then Data'Length <= Capacity and then
             Data'First = 1,
     Post => Valid (Q, P) and then Contiguous (Q, P) and then
             Owner_Of (Q) = Owner_Of (Q'Old) and then
             Isolated (Owner_Of (Q), P'Old, P) and then
             Read_Start (Q) = Read_Start (Q'Old) and then
             Stored <= Fitting (Offset, Data'Length) and then
             Ready (Q) >= Ready (Q'Old);

   --  Read up to Output'Length contiguous bytes and immediately release any
   --  chunk whose last present byte was consumed.
   procedure Read
     (Q      : in out Queue;
      P      : in out Chunks.Pool;
      Output : out Byte_Array;
      Got    : out Byte_Count)
   with
     Pre  => Valid (Q, P) and then Contiguous (Q, P) and then Output'First = 1,
     Post => Valid (Q, P) and then Contiguous (Q, P) and then
             Owner_Of (Q) = Owner_Of (Q'Old) and then
             Isolated (Owner_Of (Q), P'Old, P) and then
             Got = Natural'Min (Output'Length, Ready (Q'Old)) and then
             Ready (Q) = Ready (Q'Old) - Got and then
             Read_Start (Q) = Read_Start (Q'Old) + Seq (Got);

private
   subtype Slot_Fill is Natural range 0 .. Data_Bytes;
   type Slot_Array is array (Chunk_Slot) of Maybe_Chunk;
   type Fill_Array is array (Chunk_Slot) of Slot_Fill;

   type Queue is record
      Owner : Chunks.Owner_Id := Chunks.Owner_Id'First;
      Slots : Slot_Array := [others => No_Chunk];
      Fill  : Fill_Array := [others => 0];
      Held  : Natural range 0 .. Max_Chunks := 0;
      Head  : Byte_Offset := 0;
      Count : Byte_Count := 0;
      Start : Seq := 0;
   end record;

   function Ring_Pos (Head : Byte_Offset; Off : Byte_Offset) return Byte_Offset is
     (if Head + Off < Capacity then Head + Off else Head + Off - Capacity);

   function Bucket_Of (Pos : Byte_Offset) return Chunk_Slot is
     (Pos / Data_Bytes);

   function In_Bucket (Pos : Byte_Offset) return Natural is
     (Pos mod Data_Bytes);

   function Owner_Of (Q : Queue) return Chunks.Owner_Id is (Q.Owner);
   function Read_Start (Q : Queue) return Seq is (Q.Start);
   function Ready (Q : Queue) return Byte_Count is (Q.Count);
   function Chunks_Held (Q : Queue) return Natural is (Q.Held);

   function Valid (Q : Queue; P : Chunks.Pool) return Boolean is
     (Chunks.Valid (P) and then
      (for all B in Chunk_Slot =>
         (if Q.Slots (B) = No_Chunk then Q.Fill (B) = 0
          else Chunks.Owner (P, Q.Slots (B)) = Q.Owner and then
               (for all B2 in Chunk_Slot =>
                  (if B2 /= B then Q.Slots (B2) /= Q.Slots (B))))));

   function Flag_At (P : Chunks.Pool; C : Maybe_Chunk; In_B : Natural) return Boolean is
     (if C = No_Chunk then False else Chunks.Data (P, C, Data_Bytes + 1 + In_B) /= 0)
   with Pre => In_B < Data_Bytes;

   function Present (Q : Queue; P : Chunks.Pool; Off : Byte_Offset) return Boolean is
     (Flag_At (P, Q.Slots (Bucket_Of (Ring_Pos (Q.Head, Off))), In_Bucket (Ring_Pos (Q.Head, Off))));

   function Contiguous (Q : Queue; P : Chunks.Pool) return Boolean is
     (for all Off in 0 .. Q.Count - 1 => Present (Q, P, Off));

   function Element (Q : Queue; P : Chunks.Pool; Off : Byte_Offset) return Unsigned_8 is
     (if Q.Slots (Bucket_Of (Ring_Pos (Q.Head, Off))) = No_Chunk then 0
      else Chunks.Data
        (P,
         Q.Slots (Bucket_Of (Ring_Pos (Q.Head, Off))),
         1 + In_Bucket (Ring_Pos (Q.Head, Off))));
end Chunked_Receive_Queue;
