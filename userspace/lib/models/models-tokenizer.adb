-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada GPT-2 byte-level BPE tokenizer & detokenizer.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;

package body Models.Tokenizer is

   procedure Free_String is new Ada.Unchecked_Deallocation (String, String_Access);
   procedure Free_Spans  is new Ada.Unchecked_Deallocation (Span_Array, Span_Array_Access);
   procedure Free_VMap   is new Ada.Unchecked_Deallocation (Vocab_Table, Vocab_Table_Access);
   procedure Free_MMap   is new Ada.Unchecked_Deallocation (Merge_Table, Merge_Table_Access);

   function Read_U64_LE (Data : Byte_Array; Off : Natural) return Unsigned_64 is
      V : Unsigned_64 := 0;
   begin
      for B in reverse 0 .. 7 loop
         V := Shift_Left (V, 8) or Unsigned_64 (Data (Off + B));
      end loop;
      return V;
   end Read_U64_LE;

   function FNV1a (S : String) return Unsigned_32 is
      H : Unsigned_32 := 16#811C_9DC5#;
   begin
      for C of S loop
         H := (H xor Unsigned_32 (Character'Pos (C))) * 16#0100_0193#;
      end loop;
      return H;
   end FNV1a;

   function Hash_Pair (L, R : Natural) return Unsigned_32 is
      H : Unsigned_32 := Unsigned_32 (L) * 2_654_435_761;
   begin
      H := (H xor (Unsigned_32 (R) * 2_246_822_519));
      H := H xor Shift_Right (H, 16);
      return H;
   end Hash_Pair;

   --  Standard GPT-2 bytes_to_unicode() mapping:
   --    Printable ASCII (33..126), Latin-1 (161..172, 174..255) map to themselves;
   --    remaining 68 byte values (0..32, 127..160, 173) map sequentially to
   --    Unicode codepoints U+0100 .. U+0143 (encoded as 2-byte UTF-8: C4 80 .. C5 83).
   type Byte_To_Codepoint_Arr is array (Byte) of Natural;
   type Codepoint_To_Byte_Arr is array (0 .. 511) of Integer;

   B2U : Byte_To_Codepoint_Arr;
   U2B : Codepoint_To_Byte_Arr;

   procedure Init_GPT2_Tables is
      Next_CP : Natural := 256;
   begin
      U2B := [others => -1];
      for B in Byte loop
         if B in 33 .. 126 or else B in 161 .. 172 or else B in 174 .. 255 then
            B2U (B) := Natural (B);
            U2B (Natural (B)) := Integer (B);
         else
            B2U (B) := Next_CP;
            U2B (Next_CP) := Integer (B);
            Next_CP := Next_CP + 1;
         end if;
      end loop;
   end Init_GPT2_Tables;

   function Encode_UTF8_CP (CP : Natural) return String is
   begin
      if CP < 128 then
         return [1 => Character'Val (CP)];
      else
         return [1 => Character'Val (16#C0# + CP / 64),
                 2 => Character'Val (16#80# + (CP mod 64))];
      end if;
   end Encode_UTF8_CP;

   function Token_Str (Tok : BPE_Tokenizer; Id : Natural) return String is
      S : Token_Span renames Tok.Spans (Id);
   begin
      if S.Len = 0 then
         return "";
      end if;
      return Tok.Pool (S.Start_Off .. S.Start_Off + S.Len - 1);
   end Token_Str;

   function Next_Pow2 (N : Positive) return Positive is
      P : Positive := 16;
   begin
      while P < N loop
         P := P * 2;
      end loop;
      return P;
   end Next_Pow2;

   procedure Insert_Vocab (Tok : in out BPE_Tokenizer; Id : Natural) is
      S    : constant String := Token_Str (Tok, Id);
      Slot : Unsigned_32 := FNV1a (S) and Tok.Vocab_Mask;
   begin
      loop
         if not Tok.Vocab_Map (Natural (Slot)).Occupied then
            Tok.Vocab_Map (Natural (Slot)) := (Occupied => True, Token_Id => Id);
            return;
         end if;
         if Token_Str (Tok, Tok.Vocab_Map (Natural (Slot)).Token_Id) = S then
            return;
         end if;
         Slot := (Slot + 1) and Tok.Vocab_Mask;
      end loop;
   end Insert_Vocab;

   function Find_Exact (Tok : BPE_Tokenizer; Raw_Token : String) return Natural is
      Slot : Unsigned_32;
   begin
      if not Tok.Loaded or else Tok.Vocab_Map = null then
         return Natural'Last;
      end if;
      Slot := FNV1a (Raw_Token) and Tok.Vocab_Mask;
      loop
         if not Tok.Vocab_Map (Natural (Slot)).Occupied then
            return Natural'Last;
         end if;
         declare
            Tid : constant Natural := Tok.Vocab_Map (Natural (Slot)).Token_Id;
         begin
            if Token_Str (Tok, Tid) = Raw_Token then
               return Tid;
            end if;
         end;
         Slot := (Slot + 1) and Tok.Vocab_Mask;
      end loop;
   end Find_Exact;

   procedure Insert_Merge
     (Tok       : in out BPE_Tokenizer;
      L, R      : Natural;
      Rank      : Natural;
      Merged_Id : Natural)
   is
      Slot : Unsigned_32 := Hash_Pair (L, R) and Tok.Merge_Mask;
   begin
      loop
         if not Tok.Merge_Map (Natural (Slot)).Occupied then
            Tok.Merge_Map (Natural (Slot)) :=
              (Occupied  => True,
               Left_Id   => L,
               Right_Id  => R,
               Rank      => Rank,
               Merged_Id => Merged_Id);
            return;
         end if;
         if Tok.Merge_Map (Natural (Slot)).Left_Id = L
           and then Tok.Merge_Map (Natural (Slot)).Right_Id = R
         then
            return;
         end if;
         Slot := (Slot + 1) and Tok.Merge_Mask;
      end loop;
   end Insert_Merge;

   procedure Find_Merge
     (Tok       : BPE_Tokenizer;
      L, R      : Natural;
      Found     : out Boolean;
      Rank      : out Natural;
      Merged_Id : out Natural)
   is
      Slot : Unsigned_32;
   begin
      Found := False;
      Rank  := Natural'Last;
      Merged_Id := 0;
      if Tok.Merge_Map = null then
         return;
      end if;
      Slot := Hash_Pair (L, R) and Tok.Merge_Mask;
      loop
         if not Tok.Merge_Map (Natural (Slot)).Occupied then
            return;
         end if;
         if Tok.Merge_Map (Natural (Slot)).Left_Id = L
           and then Tok.Merge_Map (Natural (Slot)).Right_Id = R
         then
            Found     := True;
            Rank      := Tok.Merge_Map (Natural (Slot)).Rank;
            Merged_Id := Tok.Merge_Map (Natural (Slot)).Merged_Id;
            return;
         end if;
         Slot := (Slot + 1) and Tok.Merge_Mask;
      end loop;
   end Find_Merge;

   procedure Free (Tok : in out BPE_Tokenizer) is
   begin
      if Tok.Pool /= null then Free_String (Tok.Pool); end if;
      if Tok.Spans /= null then Free_Spans (Tok.Spans); end if;
      if Tok.Vocab_Map /= null then Free_VMap (Tok.Vocab_Map); end if;
      if Tok.Merge_Map /= null then Free_MMap (Tok.Merge_Map); end if;
      Tok.Loaded  := False;
      Tok.Vocab_N := 0;
   end Free;

   procedure Load
     (Tok    : in out BPE_Tokenizer;
      Data   : Byte_Array;
      Parsed : Models.GGUF.Parsed_GGUF;
      Ok     : out Boolean)
   is
      T_Slice : Models.GGUF.Array_Slice renames Parsed.Meta.Tokens_Array;
      M_Slice : Models.GGUF.Array_Slice renames Parsed.Meta.Merges_Array;
      Pos     : Natural;
      Pool_N  : Natural := 0;
   begin
      Free (Tok);
      Ok := False;

      if not T_Slice.Present or else T_Slice.Count = 0 then
         return;
      end if;

      --  Pass 1: compute total vocab string pool bytes.
      Pos := T_Slice.Start_Off;
      for I in 0 .. T_Slice.Count - 1 loop
         declare
            L : constant Natural := Natural (Read_U64_LE (Data, Pos));
         begin
            Pos := Pos + 8 + L;
            Pool_N := Pool_N + L;
         end;
      end loop;

      Tok.Vocab_N := T_Slice.Count;
      Tok.BOS     := Parsed.Meta.BOS_Token_Id;
      Tok.EOS     := Parsed.Meta.EOS_Token_Id;
      Tok.Pool    := new String (1 .. Natural'Max (1, Pool_N));
      Tok.Spans   := new Span_Array (0 .. Tok.Vocab_N - 1);

      declare
         V_Cap : constant Positive := Next_Pow2 (Tok.Vocab_N * 2);
      begin
         Tok.Vocab_Map  := new Vocab_Table (0 .. V_Cap - 1);
         Tok.Vocab_Mask := Unsigned_32 (V_Cap - 1);
      end;

      --  Pass 2: copy vocab strings into packed pool and hash every token.
      Pos := T_Slice.Start_Off;
      declare
         Cursor : Natural := 1;
      begin
         for I in 0 .. Tok.Vocab_N - 1 loop
            declare
               L : constant Natural := Natural (Read_U64_LE (Data, Pos));
            begin
               Pos := Pos + 8;
               Tok.Spans (I) := (Start_Off => Cursor, Len => L);
               for J in 0 .. L - 1 loop
                  Tok.Pool (Cursor + J) := Character'Val (Data (Pos + J));
               end loop;
               Cursor := Cursor + L;
               Pos := Pos + L;
               Insert_Vocab (Tok, I);
            end;
         end loop;
      end;

      Tok.Loaded := True;

      --  Cache single-byte GPT-2 token IDs (0..255).
      for B in Byte loop
         declare
            U_Str : constant String := Encode_UTF8_CP (B2U (B));
            Tid   : constant Natural := Find_Exact (Tok, U_Str);
         begin
            Tok.Byte_Tok_Id (Natural (B)) := (if Tid /= Natural'Last then Tid else 0);
         end;
      end loop;

      --  Pass 3: load BPE merge ranks if present.
      if M_Slice.Present and then M_Slice.Count > 0 then
         declare
            M_Cap : constant Positive := Next_Pow2 (M_Slice.Count * 2);
         begin
            Tok.Merge_Map  := new Merge_Table (0 .. M_Cap - 1);
            Tok.Merge_Mask := Unsigned_32 (M_Cap - 1);
         end;

         Pos := M_Slice.Start_Off;
         for R in 0 .. M_Slice.Count - 1 loop
            declare
               L     : constant Natural := Natural (Read_U64_LE (Data, Pos));
               Entry_S : String (1 .. L);
               Space_Idx : Natural := 0;
            begin
               Pos := Pos + 8;
               for J in 1 .. L loop
                  Entry_S (J) := Character'Val (Data (Pos + J - 1));
                  if Space_Idx = 0 and then Entry_S (J) = ' ' then
                     Space_Idx := J;
                  end if;
               end loop;
               Pos := Pos + L;

               if Space_Idx > 1 and then Space_Idx < L then
                  declare
                     Left_S   : constant String := Entry_S (1 .. Space_Idx - 1);
                     Right_S  : constant String := Entry_S (Space_Idx + 1 .. L);
                     L_Id     : constant Natural := Find_Exact (Tok, Left_S);
                     R_Id     : constant Natural := Find_Exact (Tok, Right_S);
                     Merged   : constant Natural := Find_Exact (Tok, Left_S & Right_S);
                  begin
                     if L_Id /= Natural'Last
                       and then R_Id /= Natural'Last
                       and then Merged /= Natural'Last
                     then
                        Insert_Merge (Tok, L_Id, R_Id, R, Merged);
                     end if;
                  end;
               end if;
            end;
         end loop;
      end if;

      Ok := True;
   end Load;

   function Vocab_Size (Tok : BPE_Tokenizer) return Natural is (Tok.Vocab_N);
   function BOS_Id (Tok : BPE_Tokenizer) return Natural is (Tok.BOS);
   function EOS_Id (Tok : BPE_Tokenizer) return Natural is (Tok.EOS);

   --  Run greedy BPE merge loop on a single byte-level chunk.
   procedure Encode_Chunk
     (Tok     : BPE_Tokenizer;
      Chunk   : String;
      Out_Ids : in out Int_Array;
      Count   : in out Natural)
   is
      Len : Natural := Chunk'Length;
      Buf : Int_Array (0 .. Natural'Max (1, Len) - 1);
   begin
      if Len = 0 then
         return;
      end if;
      for I in 0 .. Len - 1 loop
         Buf (I) := Tok.Byte_Tok_Id (Character'Pos (Chunk (Chunk'First + I)));
      end loop;

      --  Repeatedly merge the lowest-rank adjacent pair.
      loop
         exit when Len < 2;
         declare
            Best_Rank   : Natural := Natural'Last;
            Best_Pos    : Natural := 0;
            Best_Merged : Natural := 0;
            Found       : Boolean;
            Rank        : Natural;
            Merged      : Natural;
         begin
            for I in 0 .. Len - 2 loop
               Find_Merge (Tok, Buf (I), Buf (I + 1), Found, Rank, Merged);
               if Found and then Rank < Best_Rank then
                  Best_Rank   := Rank;
                  Best_Pos    := I;
                  Best_Merged := Merged;
               end if;
            end loop;

            exit when Best_Rank = Natural'Last;

            Buf (Best_Pos) := Best_Merged;
            for I in Best_Pos + 1 .. Len - 2 loop
               Buf (I) := Buf (I + 1);
            end loop;
            Len := Len - 1;
         end;
      end loop;

      for I in 0 .. Len - 1 loop
         if Count < Out_Ids'Length then
            Out_Ids (Out_Ids'First + Count) := Buf (I);
            Count := Count + 1;
         end if;
      end loop;
   end Encode_Chunk;

   procedure Encode
     (Tok     : BPE_Tokenizer;
      Text    : String;
      Out_Ids : out Int_Array;
      Count   : out Natural)
   is
      Special_Start : constant String := "<|im_start|>";
      Special_End   : constant String := "<|im_end|>";
      Special_EOT   : constant String := "<|endoftext|>";

      function Matches_At (Idx : Natural; Pat : String) return Boolean is
        (Idx + Pat'Length - 1 <= Text'Last
         and then Text (Idx .. Idx + Pat'Length - 1) = Pat);

      --  Simple word-boundary pre-tokenization (approximates GPT-2/SmolLM
      --  pre-tokenizer: splits before leading space + word/punct, newlines
      --  separate) so BPE merges stay clean and fast.
      procedure Encode_Plain_Segment (Seg : String) is
         I : Natural := Seg'First;
      begin
         while I <= Seg'Last loop
            if Seg (I) = ASCII.LF then
               Encode_Chunk (Tok, Seg (I .. I), Out_Ids, Count);
               I := I + 1;
            else
               declare
                  Start_I : constant Natural := I;
               begin
                  if Seg (I) = ' ' and then I < Seg'Last and then Seg (I + 1) /= ASCII.LF then
                     I := I + 1;
                  end if;
                  if Seg (I) in 'A' .. 'Z' | 'a' .. 'z' then
                     while I <= Seg'Last and then Seg (I) in 'A' .. 'Z' | 'a' .. 'z' loop
                        I := I + 1;
                     end loop;
                  elsif Seg (I) in '0' .. '9' then
                     --  SmolLM splits digits up to 3 (or 1-by-1); encode each digit chunk cleanly.
                     I := I + 1;
                  else
                     I := I + 1;
                  end if;
                  Encode_Chunk (Tok, Seg (Start_I .. I - 1), Out_Ids, Count);
               end;
            end if;
         end loop;
      end Encode_Plain_Segment;

      Pos      : Natural := Text'First;
      Seg_From : Natural := Text'First;
   begin
      Out_Ids := [others => 0];
      Count   := 0;
      if not Tok.Loaded or else Text'Length = 0 then
         return;
      end if;

      while Pos <= Text'Last loop
         if Matches_At (Pos, Special_Start) then
            if Pos > Seg_From then
               Encode_Plain_Segment (Text (Seg_From .. Pos - 1));
            end if;
            declare
               Id : constant Natural := Find_Exact (Tok, Special_Start);
            begin
               if Id /= Natural'Last and then Count < Out_Ids'Length then
                  Out_Ids (Out_Ids'First + Count) := Id;
                  Count := Count + 1;
               end if;
            end;
            Pos      := Pos + Special_Start'Length;
            Seg_From := Pos;

         elsif Matches_At (Pos, Special_End) then
            if Pos > Seg_From then
               Encode_Plain_Segment (Text (Seg_From .. Pos - 1));
            end if;
            declare
               Id : constant Natural := Find_Exact (Tok, Special_End);
            begin
               if Id /= Natural'Last and then Count < Out_Ids'Length then
                  Out_Ids (Out_Ids'First + Count) := Id;
                  Count := Count + 1;
               end if;
            end;
            Pos      := Pos + Special_End'Length;
            Seg_From := Pos;

         elsif Matches_At (Pos, Special_EOT) then
            if Pos > Seg_From then
               Encode_Plain_Segment (Text (Seg_From .. Pos - 1));
            end if;
            declare
               Id : constant Natural := Find_Exact (Tok, Special_EOT);
            begin
               if Id /= Natural'Last and then Count < Out_Ids'Length then
                  Out_Ids (Out_Ids'First + Count) := Id;
                  Count := Count + 1;
               end if;
            end;
            Pos      := Pos + Special_EOT'Length;
            Seg_From := Pos;

         else
            Pos := Pos + 1;
         end if;
      end loop;

      if Seg_From <= Text'Last then
         Encode_Plain_Segment (Text (Seg_From .. Text'Last));
      end if;
   end Encode;

   function Decode_Token (Tok : BPE_Tokenizer; Id : Natural) return String is
   begin
      if not Tok.Loaded or else Id >= Tok.Vocab_N then
         return "";
      end if;
      declare
         Raw : constant String := Token_Str (Tok, Id);
         Out_S : String (1 .. Natural'Max (1, Raw'Length));
         Out_N : Natural := 0;
         I     : Natural := Raw'First;
      begin
         while I <= Raw'Last loop
            declare
               B0 : constant Byte := Byte (Character'Pos (Raw (I)));
            begin
               if B0 < 16#80# then
                  Out_N := Out_N + 1;
                  Out_S (Out_N) := Raw (I);
                  I := I + 1;
               elsif B0 in 16#C0# .. 16#DF# and then I < Raw'Last then
                  declare
                     B1 : constant Byte := Byte (Character'Pos (Raw (I + 1)));
                     CP : constant Natural :=
                       Natural (B0 and 16#1F#) * 64 + Natural (B1 and 16#3F#);
                  begin
                     if CP <= 511 and then U2B (CP) >= 0 then
                        Out_N := Out_N + 1;
                        Out_S (Out_N) := Character'Val (U2B (CP));
                     else
                        Out_N := Out_N + 1;
                        Out_S (Out_N) := Raw (I);
                        Out_N := Out_N + 1;
                        Out_S (Out_N) := Raw (I + 1);
                     end if;
                  end;
                  I := I + 2;
               else
                  Out_N := Out_N + 1;
                  Out_S (Out_N) := Raw (I);
                  I := I + 1;
               end if;
            end;
         end loop;
         return (if Out_N > 0 then Out_S (1 .. Out_N) else "");
      end;
   end Decode_Token;

begin
   Init_GPT2_Tables;
end Models.Tokenizer;
