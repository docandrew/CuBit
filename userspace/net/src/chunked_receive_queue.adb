------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Chunked_Receive_Queue with SPARK_Mode is

   function Bucket_Empty (P : Chunks.Pool; C : Chunks.Chunk_Id) return Boolean is
     (for all J in Data_Bytes + 1 .. 2 * Data_Bytes => Chunks.Data (P, C, J) = 0)
   with Ghost;

   function Check_Bucket_Empty
     (P : Chunks.Pool;
      O : Chunks.Owner_Id;
      C : Chunks.Chunk_Id) return Boolean
   with
     Pre  => Chunks.Valid (P) and then Chunks.Owner (P, C) = O,
     Post => Check_Bucket_Empty'Result = Bucket_Empty (P, C)
   is
   begin
      for J in Data_Bytes + 1 .. 2 * Data_Bytes loop
         pragma Loop_Invariant
           (for all K in Data_Bytes + 1 .. J - 1 => Chunks.Data (P, C, K) = 0);
         if Chunks.Read (P, O, C, J) /= 0 then
            return False;
         end if;
      end loop;
      return True;
   end Check_Bucket_Empty;

   --  Two distinct ring positions cannot share both bucket and in-bucket offset.
   procedure Lemma_Pos_Injective (A, B : Byte_Offset) with
     Ghost, Global => null,
     Pre  => A /= B,
     Post => Bucket_Of (A) /= Bucket_Of (B) or else In_Bucket (A) /= In_Bucket (B)
   is
   begin
      pragma Assert (A = Bucket_Of (A) * Data_Bytes + In_Bucket (A));
      pragma Assert (B = Bucket_Of (B) * Data_Bytes + In_Bucket (B));
   end Lemma_Pos_Injective;

   procedure Lemma_Present_Preserved
     (Q        : Queue;
      Prev, P  : Chunks.Pool;
      B        : Chunk_Slot;
      At_Idx   : Positive;
      Off      : Byte_Offset)
   with
     Ghost, Global => null,
     Pre  => Valid (Q, Prev) and then Valid (Q, P) and then
             Q.Slots (B) /= No_Chunk and then
             At_Idx in 1 .. Data_Bytes and then
             Present (Q, Prev, Off) and then
             Ring_Pos (Q.Head, Off) /= B * Data_Bytes + (At_Idx - 1) and then
             Chunks.Same_Except (P, Prev, Q.Slots (B)) and then
             (for all J in Data_Bytes + 1 .. 2 * Data_Bytes =>
                (if J /= Data_Bytes + At_Idx then
                   Chunks.Data (P, Q.Slots (B), J) =
                   Chunks.Data (Prev, Q.Slots (B), J))),
     Post => Present (Q, P, Off)
   is
      P_Off : constant Byte_Offset := Ring_Pos (Q.Head, Off);
      P_Mod : constant Byte_Offset := B * Data_Bytes + (At_Idx - 1);
      B_Off : constant Chunk_Slot := Bucket_Of (P_Off);
      J_Off : constant Positive := Data_Bytes + 1 + In_Bucket (P_Off);
   begin
      Lemma_Pos_Injective (P_Off, P_Mod);
      pragma Assert (Q.Slots (B_Off) /= No_Chunk);
      if B_Off /= B then
         pragma Assert (Q.Slots (B_Off) /= Q.Slots (B));
         pragma Assert
           (Chunks.Contents (P, Q.Slots (B_Off)) = Chunks.Contents (Prev, Q.Slots (B_Off)));
         pragma Assert
           (Chunks.Data (P, Q.Slots (B_Off), J_Off) =
            Chunks.Data (Prev, Q.Slots (B_Off), J_Off));
      else
         pragma Assert (J_Off /= Data_Bytes + At_Idx);
         pragma Assert (J_Off in Data_Bytes + 1 .. 2 * Data_Bytes);
         pragma Assert
           (Chunks.Data (P, Q.Slots (B), J_Off) =
            Chunks.Data (Prev, Q.Slots (B), J_Off));
      end if;
   end Lemma_Present_Preserved;

   procedure Lemma_Alloc_Bucket
     (Old_Q, Q    : Queue;
      Prev, P     : Chunks.Pool;
      B           : Chunk_Slot;
      First, Last : Natural)
   with
     Ghost, Global => null,
     Pre  => Valid (Old_Q, Prev) and then Valid (Q, P) and then
             Old_Q.Slots (B) = No_Chunk and then
             Q.Slots (B) /= No_Chunk and then
             Q.Head = Old_Q.Head and then
             (for all B2 in Chunk_Slot =>
                (if B2 /= B then Q.Slots (B2) = Old_Q.Slots (B2))) and then
             Chunks.Same_Except (P, Prev, Q.Slots (B)) and then
             Last < Capacity and then
             (for all O in First .. Last => Present (Old_Q, Prev, O)),
     Post => (for all O in First .. Last => Present (Q, P, O))
   is
   begin
      for O in First .. Last loop
         pragma Loop_Invariant (for all J in First .. O - 1 => Present (Q, P, J));
         declare
            P_Off : constant Byte_Offset := Ring_Pos (Q.Head, O);
            B_Off : constant Chunk_Slot := Bucket_Of (P_Off);
            J_Off : constant Positive := Data_Bytes + 1 + In_Bucket (P_Off);
         begin
            pragma Assert (Present (Old_Q, Prev, O));
            pragma Assert (Old_Q.Slots (B_Off) /= No_Chunk);
            pragma Assert (B_Off /= B);
            pragma Assert (Q.Slots (B_Off) = Old_Q.Slots (B_Off));
            pragma Assert (Q.Slots (B_Off) /= Q.Slots (B));
            pragma Assert
              (Chunks.Contents (P, Q.Slots (B_Off)) = Chunks.Contents (Prev, Q.Slots (B_Off)));
            pragma Assert
              (Chunks.Data (P, Q.Slots (B_Off), J_Off) =
               Chunks.Data (Prev, Q.Slots (B_Off), J_Off));
         end;
      end loop;
   end Lemma_Alloc_Bucket;

   procedure Lemma_Preserve_Range
     (Q           : Queue;
      Prev, P     : Chunks.Pool;
      B           : Chunk_Slot;
      At_Idx      : Positive;
      First, Last : Natural)
   with
     Ghost, Global => null,
     Pre  => Valid (Q, Prev) and then Valid (Q, P) and then
             Q.Slots (B) /= No_Chunk and then
             At_Idx in 1 .. Data_Bytes and then
             Last < Capacity and then
             Chunks.Same_Except (P, Prev, Q.Slots (B)) and then
             (for all J in Data_Bytes + 1 .. 2 * Data_Bytes =>
                (if J /= Data_Bytes + At_Idx then
                   Chunks.Data (P, Q.Slots (B), J) =
                   Chunks.Data (Prev, Q.Slots (B), J))) and then
             (for all O in First .. Last =>
                Present (Q, Prev, O) and then
                Ring_Pos (Q.Head, O) /= B * Data_Bytes + (At_Idx - 1)),
     Post => (for all O in First .. Last => Present (Q, P, O))
   is
   begin
      for O in First .. Last loop
         pragma Loop_Invariant (for all J in First .. O - 1 => Present (Q, P, J));
         pragma Assert (Present (Q, Prev, O));
         pragma Assert (Ring_Pos (Q.Head, O) /= B * Data_Bytes + (At_Idx - 1));
         Lemma_Present_Preserved (Q, Prev, P, B, At_Idx, O);
      end loop;
   end Lemma_Preserve_Range;

   procedure Lemma_Release_Empty
     (Old_Q, Q    : Queue;
      Prev, P     : Chunks.Pool;
      B           : Chunk_Slot;
      First, Last : Natural)
   with
     Ghost, Global => null,
     Pre  => Valid (Old_Q, Prev) and then Valid (Q, P) and then
             Old_Q.Slots (B) /= No_Chunk and then
             Q.Head = Old_Q.Head and then
             Q.Slots (B) = No_Chunk and then
             (for all B2 in Chunk_Slot =>
                (if B2 /= B then Q.Slots (B2) = Old_Q.Slots (B2))) and then
             Bucket_Empty (Prev, Old_Q.Slots (B)) and then
             Chunks.Same_Except (P, Prev, Old_Q.Slots (B)) and then
             Last < Capacity and then
             (for all O in First .. Last => Present (Old_Q, Prev, O)),
     Post => (for all O in First .. Last => Present (Q, P, O))
   is
   begin
      for O in First .. Last loop
         pragma Loop_Invariant (for all J in First .. O - 1 => Present (Q, P, J));
         declare
            P_Off : constant Byte_Offset := Ring_Pos (Q.Head, O);
            B_Off : constant Chunk_Slot := Bucket_Of (P_Off);
            J_Off : constant Positive := Data_Bytes + 1 + In_Bucket (P_Off);
         begin
            pragma Assert (Present (Old_Q, Prev, O));
            pragma Assert (J_Off in Data_Bytes + 1 .. 2 * Data_Bytes);
            pragma Assert (Chunks.Data (Prev, Old_Q.Slots (B), J_Off) = 0);
            pragma Assert (Chunks.Data (Prev, Old_Q.Slots (B_Off), J_Off) /= 0);
            pragma Assert (B_Off /= B);
            pragma Assert (Q.Slots (B_Off) = Old_Q.Slots (B_Off));
            pragma Assert (Q.Slots (B_Off) /= Old_Q.Slots (B));
            pragma Assert
              (Chunks.Contents (P, Q.Slots (B_Off)) = Chunks.Contents (Prev, Q.Slots (B_Off)));
            pragma Assert
              (Chunks.Data (P, Q.Slots (B_Off), J_Off) =
               Chunks.Data (Prev, Q.Slots (B_Off), J_Off));
         end;
      end loop;
   end Lemma_Release_Empty;

   procedure Ensure_Bucket
     (Q  : in out Queue;
      P  : in out Chunks.Pool;
      B  : Chunk_Slot;
      OK : out Boolean)
   with
     Pre  => Valid (Q, P) and then Contiguous (Q, P),
     Post => Valid (Q, P) and then Contiguous (Q, P) and then
             Isolated (Q.Owner, P'Old, P) and then
             Q.Owner = Q.Owner'Old and then Q.Head = Q.Head'Old and then
             Q.Start = Q.Start'Old and then Q.Count = Q.Count'Old and then
             (if OK then Q.Slots (B) /= No_Chunk)
   is
      Old_Q : constant Queue := Q with Ghost;
      Old_P : constant Chunks.Pool := P with Ghost;
      C     : Chunks.Chunk_Id;
   begin
      Chunks.Lemma_Equal (Old_P, P);
      if Q.Slots (B) /= No_Chunk then
         OK := True;
         return;
      end if;

      Chunks.Allocate (P, Q.Owner, C, OK);
      if not OK then
         Chunks.Lemma_Equal (Old_P, P);
         return;
      end if;

      Q.Slots (B) := C;
      Q.Fill (B) := 0;
      if Q.Held < Max_Chunks then
         Q.Held := Q.Held + 1;
      end if;
      if Q.Count > 0 then
         Lemma_Alloc_Bucket (Old_Q, Q, Old_P, P, B, 0, Q.Count - 1);
      end if;
   end Ensure_Bucket;

   procedure Store_Byte
     (Q   : in out Queue;
      P   : in out Chunks.Pool;
      Off : Byte_Offset;
      Val : Unsigned_8)
   with
     Pre  => Valid (Q, P) and then Contiguous (Q, P) and then
             Off >= Q.Count and then
             Q.Slots (Bucket_Of (Ring_Pos (Q.Head, Off))) /= No_Chunk,
     Post => Valid (Q, P) and then Contiguous (Q, P) and then
             Isolated (Q.Owner, P'Old, P) and then
             Q.Owner = Q.Owner'Old and then Q.Head = Q.Head'Old and then
             Q.Start = Q.Start'Old and then Q.Count = Q.Count'Old
   is
      P0  : constant Chunks.Pool := P with Ghost;
      Pos : constant Byte_Offset := Ring_Pos (Q.Head, Off);
      B   : constant Chunk_Slot := Bucket_Of (Pos);
      Idx : constant Positive := 1 + In_Bucket (Pos);
      C   : constant Chunks.Chunk_Id := Q.Slots (B);
      Was : constant Unsigned_8 := Chunks.Read (P, Q.Owner, C, Data_Bytes + Idx);
   begin
      Chunks.Lemma_Equal (P0, P);
      Chunks.Write (P, Q.Owner, C, Idx, Val);
      pragma Assert (Chunks.Same_Except (P, P0, Q.Slots (B)));
      if Q.Count > 0 then
         Lemma_Preserve_Range (Q, P0, P, B, Idx, 0, Q.Count - 1);
      end if;
      if Was = 0 then
         declare
            P1 : constant Chunks.Pool := P with Ghost;
         begin
            Chunks.Lemma_Equal (P1, P);
            Chunks.Write (P, Q.Owner, C, Data_Bytes + Idx, 1);
            pragma Assert (Chunks.Same_Except (P, P1, Q.Slots (B)));
            if Q.Count > 0 then
               Lemma_Preserve_Range (Q, P1, P, B, Idx, 0, Q.Count - 1);
            end if;
         end;
         if Q.Fill (B) < Data_Bytes then
            Q.Fill (B) := Q.Fill (B) + 1;
         end if;
      end if;
   end Store_Byte;

   procedure Consume_One
     (Q   : in out Queue;
      P   : in out Chunks.Pool;
      Off : Byte_Offset;
      Val : out Unsigned_8)
   with
     Pre  => Valid (Q, P) and then Off < Q.Count and then
             (for all O in Off .. Q.Count - 1 => Present (Q, P, O)),
     Post => Valid (Q, P) and then Isolated (Q.Owner, P'Old, P) and then
             Q.Owner = Q.Owner'Old and then Q.Head = Q.Head'Old and then
             Q.Start = Q.Start'Old and then Q.Count = Q.Count'Old and then
             (for all O in Off + 1 .. Q.Count - 1 => Present (Q, P, O))
   is
      P0  : constant Chunks.Pool := P with Ghost;
      Pos : constant Byte_Offset := Ring_Pos (Q.Head, Off);
      B   : constant Chunk_Slot := Bucket_Of (Pos);
      Idx : constant Positive := 1 + In_Bucket (Pos);
      C   : Chunks.Chunk_Id;
   begin
      Chunks.Lemma_Equal (P0, P);
      pragma Assert (Present (Q, P, Off));
      C := Q.Slots (B);
      Val := Chunks.Read (P, Q.Owner, C, Idx);
      Chunks.Write (P, Q.Owner, C, Data_Bytes + Idx, 0);
      pragma Assert (Chunks.Same_Except (P, P0, Q.Slots (B)));
      if Q.Fill (B) > 0 then
         Q.Fill (B) := Q.Fill (B) - 1;
      end if;
      if Off + 1 < Q.Count then
         Lemma_Preserve_Range (Q, P0, P, B, Idx, Off + 1, Q.Count - 1);
      end if;
      pragma Assert (for all O in Off + 1 .. Q.Count - 1 => Present (Q, P, O));

      if Q.Fill (B) = 0 and then Check_Bucket_Empty (P, Q.Owner, C) then
         declare
            Old_Q : constant Queue := Q with Ghost;
            PrevR : constant Chunks.Pool := P with Ghost;
         begin
            pragma Assert (Bucket_Empty (P, C));
            Chunks.Lemma_Equal (PrevR, P);
            pragma Assert (Chunks.Contents (PrevR, C) = Chunks.Contents (P, C));
            pragma Assert (Bucket_Empty (PrevR, C));
            pragma Assert
              (for all O in Off + 1 .. Q.Count - 1 =>
                 Present (Old_Q, P, O) and then
                 Chunks.Contents
                   (PrevR, Old_Q.Slots (Bucket_Of (Ring_Pos (Old_Q.Head, O)))) =
                 Chunks.Contents
                   (P, Old_Q.Slots (Bucket_Of (Ring_Pos (Old_Q.Head, O)))));
            pragma Assert
              (for all O in Off + 1 .. Q.Count - 1 => Present (Old_Q, PrevR, O));
            Chunks.Release (P, Q.Owner, C);
            Q.Slots (B) := No_Chunk;
            if Q.Held > 0 then
               Q.Held := Q.Held - 1;
            end if;
            pragma Assert (Chunks.Same_Except (P, PrevR, Old_Q.Slots (B)));
            if Off + 1 < Q.Count then
               Lemma_Release_Empty (Old_Q, Q, PrevR, P, B, Off + 1, Q.Count - 1);
            end if;
         end;
      end if;
   end Consume_One;

   procedure Initialize
     (Q     : out Queue;
      P     : Chunks.Pool;
      Me    : Chunks.Owner_Id;
      Start : Seq)
   is
      pragma Unreferenced (P);
   begin
      Q := (Owner => Me,
            Slots => [others => No_Chunk],
            Fill  => [others => 0],
            Held  => 0,
            Head  => 0,
            Count => 0,
            Start => Start);
   end Initialize;

   procedure Release_All
     (Q     : in out Queue;
      P     : in out Chunks.Pool;
      Start : Seq := 0)
   is
      P0 : constant Chunks.Pool := P with Ghost;
   begin
      Chunks.Lemma_Equal (P0, P);
      for B in Chunk_Slot loop
         pragma Loop_Invariant (Valid (Q, P));
         pragma Loop_Invariant (Isolated (Q.Owner, P0, P));
         pragma Loop_Invariant (Q.Owner = Q'Loop_Entry.Owner);
         pragma Loop_Invariant (for all K in 0 .. B - 1 => Q.Slots (K) = No_Chunk);
         if Q.Slots (B) /= No_Chunk then
            declare
               C : constant Chunks.Chunk_Id := Q.Slots (B);
            begin
               Chunks.Release (P, Q.Owner, C);
               Q.Slots (B) := No_Chunk;
               Q.Fill (B) := 0;
            end;
         end if;
      end loop;
      Q.Held := 0;
      Q.Head := 0;
      Q.Count := 0;
      Q.Start := Start;
   end Release_All;

   procedure Extend (Q : in out Queue; P : Chunks.Pool) with
     Pre  => Valid (Q, P) and then Contiguous (Q, P),
     Post => Valid (Q, P) and then Contiguous (Q, P) and then
             Q.Owner = Q.Owner'Old and then Q.Head = Q.Head'Old and then
             Q.Start = Q.Start'Old and then Q.Slots = Q.Slots'Old and then
             Q.Fill = Q.Fill'Old and then Q.Held = Q.Held'Old and then
             Q.Count >= Q.Count'Old
   is
      C : Byte_Count := Q.Count;
   begin
      loop
         pragma Loop_Invariant (C >= Q.Count);
         pragma Loop_Invariant (for all O in 0 .. C - 1 => Present (Q, P, O));
         pragma Loop_Variant (Increases => C);
         exit when C >= Capacity;
         declare
            Pos : constant Byte_Offset := Ring_Pos (Q.Head, C);
            B   : constant Chunk_Slot := Bucket_Of (Pos);
            S   : constant Maybe_Chunk := Q.Slots (B);
         begin
            exit when S = No_Chunk;
            exit when Chunks.Read (P, Q.Owner, S, Data_Bytes + 1 + In_Bucket (Pos)) = 0;
            pragma Assert (Present (Q, P, C));
         end;
         C := C + 1;
      end loop;
      Q.Count := C;
   end Extend;

   procedure Insert
     (Q      : in out Queue;
      P      : in out Chunks.Pool;
      Offset : Byte_Offset;
      Data   : Byte_Array;
      Stored : out Byte_Count)
   is
      P0 : constant Chunks.Pool := P with Ghost;
      L  : constant Byte_Count := Fitting (Offset, Data'Length);
   begin
      Chunks.Lemma_Equal (P0, P);
      Stored := 0;
      for K in 1 .. L loop
         pragma Loop_Invariant (Valid (Q, P));
         pragma Loop_Invariant (Contiguous (Q, P));
         pragma Loop_Invariant (Isolated (Q.Owner, P0, P));
         pragma Loop_Invariant (Stored = K - 1);
         pragma Loop_Invariant (Q.Head = Q'Loop_Entry.Head);
         pragma Loop_Invariant (Q.Start = Q'Loop_Entry.Start);
         pragma Loop_Invariant (Q.Count = Q'Loop_Entry.Count);
         pragma Loop_Invariant (Q.Owner = Q'Loop_Entry.Owner);
         declare
            Off : constant Byte_Offset := Offset + (K - 1);
            B   : constant Chunk_Slot := Bucket_Of (Ring_Pos (Q.Head, Off));
            OK  : Boolean;
         begin
            Ensure_Bucket (Q, P, B, OK);
            exit when not OK;
            Store_Byte (Q, P, Off, Data (K));
            Stored := K;
         end;
      end loop;

      Extend (Q, P);
   end Insert;

   procedure Read
     (Q      : in out Queue;
      P      : in out Chunks.Pool;
      Output : out Byte_Array;
      Got    : out Byte_Count)
   is
      P0 : constant Chunks.Pool := P with Ghost;
      G  : constant Byte_Count := Natural'Min (Output'Length, Q.Count);
      K  : Byte_Count := 0;
   begin
      Chunks.Lemma_Equal (P0, P);
      Output := [others => 0];
      Got := G;

      while K < G loop
         pragma Loop_Invariant (K <= G);
         pragma Loop_Invariant (Valid (Q, P));
         pragma Loop_Invariant (Isolated (Q.Owner, P0, P));
         pragma Loop_Invariant (Q.Owner = Q'Loop_Entry.Owner);
         pragma Loop_Invariant (Q.Head = Q'Loop_Entry.Head);
         pragma Loop_Invariant (Q.Count = Q'Loop_Entry.Count);
         pragma Loop_Invariant (Q.Start = Q'Loop_Entry.Start);
         pragma Loop_Invariant (for all O in K .. Q.Count - 1 => Present (Q, P, O));
         pragma Loop_Variant (Increases => K);
         Consume_One (Q, P, K, Output (K + 1));
         K := K + 1;
      end loop;

      declare
         Q_Pre : constant Queue := Q with Ghost;
         procedure Lemma_Shift_Head with
           Ghost,
           Pre  => Valid (Q, P) and then Valid (Q_Pre, P) and then
                   Q.Slots = Q_Pre.Slots and then
                   Q.Count = Q_Pre.Count - G and then
                   Q.Head = (if Q_Pre.Head + G < Capacity then Q_Pre.Head + G
                             else Q_Pre.Head + G - Capacity) and then
                   (for all O in G .. Q_Pre.Count - 1 => Present (Q_Pre, P, O)),
           Post => Contiguous (Q, P)
         is
         begin
            for O in 0 .. Q.Count - 1 loop
               pragma Loop_Invariant (for all J in 0 .. O - 1 => Present (Q, P, J));
               pragma Assert (Present (Q_Pre, P, O + G));
               pragma Assert (Ring_Pos (Q.Head, O) = Ring_Pos (Q_Pre.Head, O + G));
               pragma Assert (Present (Q, P, O));
            end loop;
         end Lemma_Shift_Head;
      begin
         pragma Assert (for all O in G .. Q_Pre.Count - 1 => Present (Q_Pre, P, O));
         Q.Head := (if Q.Head + G < Capacity then Q.Head + G else Q.Head + G - Capacity);
         Q.Count := Q.Count - G;
         Q.Start := Q.Start + Seq (G);
         Lemma_Shift_Head;
      end;
   end Read;

end Chunked_Receive_Queue;
