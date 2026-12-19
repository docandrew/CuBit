-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada GPT-2 byte-level BPE tokenizer & detokenizer reading directly
--  from SPARK-verified GGUF tokenizer.ggml.tokens and tokenizer.ggml.merges.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Models.GGUF;

package Models.Tokenizer is

   type Int_Array is array (Natural range <>) of Natural;

   type BPE_Tokenizer is limited private;

   --  Load vocabulary and merge ranks directly from a parsed GGUF buffer.
   procedure Load
     (Tok    : in out BPE_Tokenizer;
      Data   : Byte_Array;
      Parsed : Models.GGUF.Parsed_GGUF;
      Ok     : out Boolean)
   with
      Pre => Data'First = 0
             and then Parsed.Valid
             and then Models.GGUF.Tensor_Bounds_Valid (Parsed, Data'Length);

   procedure Free (Tok : in out BPE_Tokenizer);

   function Vocab_Size (Tok : BPE_Tokenizer) return Natural;
   function BOS_Id (Tok : BPE_Tokenizer) return Natural;
   function EOS_Id (Tok : BPE_Tokenizer) return Natural;

   --  Find exact token ID for a raw GGUF vocabulary string (e.g. "<|im_start|>",
   --  "Spam", "ĠSpam"); returns Natural'Last if not found.
   function Find_Exact (Tok : BPE_Tokenizer; Raw_Token : String) return Natural;

   --  Encode UTF-8 text (recognizing special tokens like <|im_start|>, <|im_end|>)
   --  into BPE token IDs.
   procedure Encode
     (Tok     : BPE_Tokenizer;
      Text    : String;
      Out_Ids : out Int_Array;
      Count   : out Natural);

   --  Decode a single token ID back to plain UTF-8 bytes (reversing GPT-2
   --  byte-level unicode encoding: Ġ -> ' ', Ċ -> LF, etc.).
   function Decode_Token (Tok : BPE_Tokenizer; Id : Natural) return String;

private
   type Token_Span is record
      Start_Off : Natural := 0;
      Len       : Natural := 0;
   end record;

   type Span_Array is array (Natural range <>) of Token_Span;
   type Span_Array_Access is access Span_Array;

   --  Open-addressing hash entry for token string -> token ID.
   type Vocab_Slot is record
      Occupied : Boolean := False;
      Token_Id : Natural := 0;
   end record;

   type Vocab_Table is array (Natural range <>) of Vocab_Slot;
   type Vocab_Table_Access is access Vocab_Table;

   --  Open-addressing hash entry for BPE merge pair (Left_Id, Right_Id) -> (Rank, Merged_Id).
   type Merge_Slot is record
      Occupied  : Boolean := False;
      Left_Id   : Natural := 0;
      Right_Id  : Natural := 0;
      Rank      : Natural := 0;
      Merged_Id : Natural := 0;
   end record;

   type Merge_Table is array (Natural range <>) of Merge_Slot;
   type Merge_Table_Access is access Merge_Table;

   type String_Access is access String;

   type BPE_Tokenizer is limited record
      Loaded      : Boolean            := False;
      Pool        : String_Access      := null;  --  Packed copy of all vocab strings
      Spans       : Span_Array_Access  := null;  --  0 .. Vocab_N - 1
      Vocab_N     : Natural            := 0;
      BOS         : Natural            := 1;
      EOS         : Natural            := 2;
      Vocab_Map   : Vocab_Table_Access := null;
      Vocab_Mask  : Unsigned_32        := 0;
      Merge_Map   : Merge_Table_Access := null;
      Merge_Mask  : Unsigned_32        := 0;
      Byte_Tok_Id : Int_Array (0 .. 255) := [others => 0];
   end record;

end Models.Tokenizer;
