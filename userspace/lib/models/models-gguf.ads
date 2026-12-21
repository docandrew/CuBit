-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved GGUF v2/v3 data-only weight container parser & bounds verifier
--  supporting all 13 standard GGUF quantization formats.
--
--  @description
--  Proved at gnatprove level 2 with 0 pragma Assume.
--  Supports real open-source GGUF models (Llama 3, Qwen 2.5, SmolLM2, Gemma):
--    * All 13 standard GGML tensor types: F32, F16, BF16, Q4_0, Q4_1, Q5_0,
--      Q5_1, Q8_0, Q2_K, Q3_K, Q4_K, Q5_K, Q6_K
--    * Up to 1024 tensors, ~1.67 GiB buffer cap, 262K vocab/merge array cap
--    * Extracts architecture dimensions, RoPE freq_base, RMSNorm epsilon,
--      BOS/EOS token IDs, and SPARK-verified byte slices for embedded
--      tokenizer.ggml.tokens and tokenizer.ggml.merges arrays
--    * Proves every tensor's [Abs_Offset .. Abs_Offset + Byte_Size - 1]
--      lies strictly within the input buffer with zero integer overflow
-------------------------------------------------------------------------------
pragma Ada_2022;

package Models.GGUF with
   SPARK_Mode => On,
   Pure
is
   GGUF_Magic : constant Unsigned_32 := 16#4655_4747#; --  "GGUF" little-endian

   Max_Tensors         : constant := 2_048;
   Max_Metadata_KV     : constant := 256;
   Max_Tensor_Name_Len : constant := 64;
   Max_Arch_Name_Len   : constant := 32;
   Max_Dim_Count       : constant := 4;
   Max_Dim_Extent      : constant := 1_048_576;                --  1M per axis
   Max_Tensor_Elements : constant Byte_Offset := 2_147_483_648; --  2B elems / tensor
   Max_Buffer_Bytes    : constant Byte_Offset := 68_719_476_736; --  64 GiB buffer cap

   --  IEEE-754 bit defaults (kept as Unsigned_32 so SPARK stays integer-pure).
   Default_Rope_Base_Bits : constant Unsigned_32 := 16#461C_4000#; -- 10000.0
   Default_RMS_Eps_Bits   : constant Unsigned_32 := 16#3727_C5AC#; -- 1.0e-5

   subtype Tensor_Count_Range is Natural range 0 .. Max_Tensors;
   subtype Tensor_Index       is Positive range 1 .. Max_Tensors;
   subtype Tensor_Name_Length is Natural range 0 .. Max_Tensor_Name_Len;
   subtype Arch_Name_Length   is Natural range 0 .. Max_Arch_Name_Len;
   subtype Dim_Count_Range    is Positive range 1 .. Max_Dim_Count;

   --  All 13 standard GGML quantization formats used across Hugging Face GGUFs.
   type GGML_Quant_Type is
     (Quant_F32,    --  GGML  0:   1 elem  =   4 bytes
      Quant_F16,    --  GGML  1:   1 elem  =   2 bytes
      Quant_BF16,   --  GGML 30:   1 elem  =   2 bytes
      Quant_Q4_0,   --  GGML  2:  32 elems =  18 bytes
      Quant_Q4_1,   --  GGML  3:  32 elems =  20 bytes
      Quant_Q5_0,   --  GGML  6:  32 elems =  22 bytes
      Quant_Q5_1,   --  GGML  7:  32 elems =  24 bytes
      Quant_Q8_0,   --  GGML  8:  32 elems =  34 bytes
      Quant_Q2_K,   --  GGML 10: 256 elems =  84 bytes
      Quant_Q3_K,   --  GGML 11: 256 elems = 110 bytes
      Quant_Q4_K,   --  GGML 12: 256 elems = 144 bytes
      Quant_Q5_K,   --  GGML 13: 256 elems = 176 bytes
      Quant_Q6_K);  --  GGML 14: 256 elems = 210 bytes

   function Block_Elements_Of (Q : GGML_Quant_Type) return Positive is
     (case Q is
         when Quant_F32 | Quant_F16 | Quant_BF16 => 1,
         when Quant_Q4_0 | Quant_Q4_1 | Quant_Q5_0 | Quant_Q5_1 | Quant_Q8_0 => 32,
         when Quant_Q2_K | Quant_Q3_K | Quant_Q4_K | Quant_Q5_K | Quant_Q6_K => 256);

   function Block_Bytes_Of (Q : GGML_Quant_Type) return Positive is
     (case Q is
         when Quant_F32  => 4,
         when Quant_F16  => 2,
         when Quant_BF16 => 2,
         when Quant_Q4_0 => 18,
         when Quant_Q4_1 => 20,
         when Quant_Q5_0 => 22,
         when Quant_Q5_1 => 24,
         when Quant_Q8_0 => 34,
         when Quant_Q2_K => 84,
         when Quant_Q3_K => 110,
         when Quant_Q4_K => 144,
         when Quant_Q5_K => 176,
         when Quant_Q6_K => 210);

   type Dim_Array is array (Dim_Count_Range) of Positive;

   type Tensor_Info is record
      Name       : String (1 .. Max_Tensor_Name_Len) := [others => ' '];
      Name_Len   : Tensor_Name_Length                := 0;
      N_Dims     : Dim_Count_Range                   := 1;
      Dims       : Dim_Array                         := [others => 1];
      Elem_Count : Byte_Offset                       := 0;
      Quant      : GGML_Quant_Type                   := Quant_F32;
      Abs_Offset : Byte_Offset                       := 0;
      Byte_Size  : Byte_Offset                       := 0;
   end record;

   type Tensor_Array is array (Tensor_Index) of Tensor_Info;

   --  Verified byte slice of a GGUF string-array metadata entry (tokens/merges).
   type Array_Slice is record
      Present   : Boolean     := False;
      Start_Off : Byte_Offset := 0;
      Byte_Len  : Byte_Offset := 0;
      Count     : Natural     := 0;
   end record;

   type Model_Meta is record
      Arch                     : String (1 .. Max_Arch_Name_Len) := [others => ' '];
      Arch_Len                 : Arch_Name_Length                := 0;
      Alignment                : Positive                        := 32;
      Dim                      : Natural                         := 0;
      N_Layers                 : Natural                         := 0;
      N_Heads                  : Natural                         := 0;
      N_KV_Heads               : Natural                         := 0;
      Head_Size                : Natural                         := 0;
      Hidden_Dim               : Natural                         := 0;
      Vocab_Size               : Natural                         := 0;
      Vocab_Unpadded           : Natural                         := 0;
      Context_Len              : Natural                         := 0;
      Rope_Freq_Base_Bits      : Unsigned_32                     := Default_Rope_Base_Bits;
      Rope_Freq_Base_Local_Bits : Unsigned_32                    := 0;
      RMS_Eps_Bits             : Unsigned_32                     := Default_RMS_Eps_Bits;
      Attn_Logit_Cap_Bits      : Unsigned_32                     := 0;
      BOS_Token_Id             : Natural                         := 1;
      EOS_Token_Id             : Natural                         := 2;
      --  Sparse MoE / ShortConv / Relative-Attention / Looped-Layer metadata
      --  (used by architectures such as inkling2_loop).
      Expert_Count             : Natural                         := 0;
      Expert_Used              : Natural                         := 0;
      Expert_FFN_Dim           : Natural                         := 0;
      Expert_Weight_Scale_Bits : Unsigned_32                     := 16#3F80_0000#; -- 1.0
      Situ_Beta_Bits           : Unsigned_32                     := 16#4080_0000#; -- 4.0
      Situ_Linear_Beta_Bits    : Unsigned_32                     := 16#41C8_0000#; -- 25.0
      Final_Logit_Cap_Bits     : Unsigned_32                     := 0;
      SWA_Window               : Natural                         := 0;
      SWA_Mask                 : Unsigned_64                     := 0;
      ShortConv_L_Cache        : Natural                         := 0;
      Attn_Res_Block_Size      : Natural                         := 0;
      Rel_Length               : Natural                         := 0;
      Rel_Extent               : Natural                         := 0;
      QK_Clip_Bits             : Unsigned_32                     := 0;
      Rel_Clip_Bits            : Unsigned_32                     := 0;
      Log_Scale_Floor          : Natural                         := 0;
      Log_Scale_Alpha_Bits     : Unsigned_32                     := 0;
      Loop_Start               : Natural                         := 0;
      Loop_End                 : Natural                         := 0;
      Loop_Count               : Natural                         := 0;
      Loop_Gate_Rank           : Natural                         := 0;
      Tokens_Array             : Array_Slice                     := (others => <>);
      Merges_Array             : Array_Slice                     := (others => <>);
   end record;

   type Parsed_GGUF is record
      Valid        : Boolean            := False;
      Version      : Unsigned_32        := 0;
      Data_Offset  : Byte_Offset        := 0;
      Meta         : Model_Meta         := (others => <>);
      Tensor_Count : Tensor_Count_Range := 0;
      Tensors      : Tensor_Array       := [others => <>];
   end record;

   type Parse_Status is
     (Parse_Ok,
      Err_Buffer_Too_Large,
      Err_Truncated,
      Err_Bad_Magic,
      Err_Unsupported_Version,
      Err_Too_Many_Tensors,
      Err_Too_Many_Metadata,
      Err_Bad_Metadata_Type,
      Err_Bad_Alignment,
      Err_Bad_Tensor_Dims,
      Err_Unsupported_Quant,
      Err_Block_Alignment,
      Err_Tensor_Out_Of_Bounds);

   function Slice_Valid (S : Array_Slice; Buf_Len : Byte_Offset) return Boolean is
     (not S.Present
      or else (S.Start_Off <= Buf_Len and then S.Byte_Len <= Buf_Len - S.Start_Off));

   function Tensor_Bounds_Valid
     (Item    : Parsed_GGUF;
      Buf_Len : Byte_Offset) return Boolean
   is
     (Item.Data_Offset <= Buf_Len
      and then Slice_Valid (Item.Meta.Tokens_Array, Buf_Len)
      and then Slice_Valid (Item.Meta.Merges_Array, Buf_Len)
      and then (for all I in 1 .. Item.Tensor_Count =>
                  Item.Tensors (I).Abs_Offset >= Item.Data_Offset
                  and then Item.Tensors (I).Abs_Offset <= Buf_Len
                  and then Item.Tensors (I).Byte_Size <=
                    Buf_Len - Item.Tensors (I).Abs_Offset));

   --  Parse and verify an untrusted GGUF v2/v3 byte buffer.
   procedure Parse
     (Data   : Byte_Array;
      Parsed : out Parsed_GGUF;
      Status : out Parse_Status)
   with
      Pre  => Data'First = 0 and then Data'Last < Byte_Offset'Last,
      Post => (if Status = Parse_Ok then
                  Parsed.Valid
                  and then Tensor_Bounds_Valid (Parsed, Data'Length)
               else
                  not Parsed.Valid);

   --  Look up a tensor index by exact name (0 if absent).
   function Find_Tensor
     (Parsed : Parsed_GGUF;
      Name   : String) return Tensor_Count_Range
   with
      Post => Find_Tensor'Result <= Parsed.Tensor_Count;

   function Arch_Equals
     (Parsed : Parsed_GGUF;
      Name   : String) return Boolean;

end Models.GGUF;
