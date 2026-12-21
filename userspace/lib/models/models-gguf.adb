-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved implementation of the GGUF v2/v3 container parser.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body Models.GGUF with
   SPARK_Mode => On
is
   --  GGUF Metadata value types (spec v3).
   Meta_Uint8   : constant Unsigned_32 := 0;
   Meta_Int8    : constant Unsigned_32 := 1;
   Meta_Uint16  : constant Unsigned_32 := 2;
   Meta_Int16   : constant Unsigned_32 := 3;
   Meta_Uint32  : constant Unsigned_32 := 4;
   Meta_Int32   : constant Unsigned_32 := 5;
   Meta_Float32 : constant Unsigned_32 := 6;
   Meta_Bool    : constant Unsigned_32 := 7;
   Meta_String  : constant Unsigned_32 := 8;
   Meta_Array   : constant Unsigned_32 := 9;
   Meta_Uint64  : constant Unsigned_32 := 10;
   Meta_Int64   : constant Unsigned_32 := 11;
   Meta_Float64 : constant Unsigned_32 := 12;

   --  GGML tensor type IDs (GGUF spec v3).
   Raw_GGML_F32  : constant Unsigned_32 := 0;
   Raw_GGML_F16  : constant Unsigned_32 := 1;
   Raw_GGML_Q4_0 : constant Unsigned_32 := 2;
   Raw_GGML_Q4_1 : constant Unsigned_32 := 3;
   Raw_GGML_Q5_0 : constant Unsigned_32 := 6;
   Raw_GGML_Q5_1 : constant Unsigned_32 := 7;
   Raw_GGML_Q8_0 : constant Unsigned_32 := 8;
   Raw_GGML_Q2_K : constant Unsigned_32 := 10;
   Raw_GGML_Q3_K : constant Unsigned_32 := 11;
   Raw_GGML_Q4_K : constant Unsigned_32 := 12;
   Raw_GGML_Q5_K : constant Unsigned_32 := 13;
   Raw_GGML_Q6_K : constant Unsigned_32 := 14;
   Raw_GGML_BF16 : constant Unsigned_32 := 30;

   Max_Array_Items : constant := 262_144;

   type Rel_Offset_Array is array (Tensor_Index) of Unsigned_64;

   function Is_Power_Of_Two (V : Unsigned_32) return Boolean is
     (V >= 1 and then V <= 4096 and then (V and (V - 1)) = 0);

   function Suffix_Matches
     (Key    : String;
      Len    : Natural;
      Suffix : String) return Boolean
   with
      Pre => Key'First = 1
             and then Key'Length <= Max_Tensor_Name_Len
             and then Len <= Key'Length
             and then Suffix'Length > 0
             and then Suffix'Length <= Max_Tensor_Name_Len
   is
   begin
      if Suffix'Length > Len then
         return False;
      end if;
      return Key (Len - Suffix'Length + 1 .. Len) = Suffix;
   end Suffix_Matches;

   procedure Read_U32
     (Data : Byte_Array;
      Pos  : in out Natural;
      Val  : out Unsigned_32;
      Ok   : out Boolean)
   with
      Pre  => Data'First = 0
              and then Data'Last < Max_Buffer_Bytes
              and then Pos <= Data'Length,
      Post => Pos <= Data'Length and then Pos >= Pos'Old
   is
   begin
      Val := 0;
      if Data'Length - Pos < 4 then
         Ok := False;
         return;
      end if;
      Val := Unsigned_32 (Data (Pos))
        or Shift_Left (Unsigned_32 (Data (Pos + 1)), 8)
        or Shift_Left (Unsigned_32 (Data (Pos + 2)), 16)
        or Shift_Left (Unsigned_32 (Data (Pos + 3)), 24);
      Pos := Pos + 4;
      Ok := True;
   end Read_U32;

   procedure Read_U64
     (Data : Byte_Array;
      Pos  : in out Natural;
      Val  : out Unsigned_64;
      Ok   : out Boolean)
   with
      Pre  => Data'First = 0
              and then Data'Last < Max_Buffer_Bytes
              and then Pos <= Data'Length,
      Post => Pos <= Data'Length and then Pos >= Pos'Old
   is
      Lo, Hi   : Unsigned_32;
      Ok1, Ok2 : Boolean;
   begin
      Val := 0;
      Read_U32 (Data, Pos, Lo, Ok1);
      if not Ok1 then
         Ok := False;
         return;
      end if;
      Read_U32 (Data, Pos, Hi, Ok2);
      if not Ok2 then
         Ok := False;
         return;
      end if;
      Val := Unsigned_64 (Lo) or Shift_Left (Unsigned_64 (Hi), 32);
      Ok := True;
   end Read_U64;

   procedure Skip_Bytes
     (Data  : Byte_Array;
      Pos   : in out Natural;
      Count : Unsigned_64;
      Ok    : out Boolean)
   with
      Pre  => Data'First = 0
              and then Data'Last < Max_Buffer_Bytes
              and then Pos <= Data'Length,
      Post => Pos <= Data'Length and then Pos >= Pos'Old
   is
      Count_Nat : Natural;
   begin
      if Count > Unsigned_64 (Max_Buffer_Bytes) then
         Ok := False;
         return;
      end if;
      Count_Nat := Natural (Count);
      if Count_Nat > Data'Length - Pos then
         Ok := False;
         return;
      end if;
      Pos := Pos + Count_Nat;
      Ok := True;
   end Skip_Bytes;

   procedure Read_String_Bounded
     (Data    : Byte_Array;
      Pos     : in out Natural;
      Dst     : out String;
      Out_Len : out Natural;
      Ok      : out Boolean)
   with
      Pre  => Data'First = 0
              and then Data'Last < Max_Buffer_Bytes
              and then Pos <= Data'Length
              and then Dst'First = 1
              and then Dst'Length <= Max_Tensor_Name_Len,
      Post => Pos <= Data'Length
              and then Pos >= Pos'Old
              and then Out_Len <= Dst'Length
   is
      Raw_Len : Unsigned_64;
      Len_Ok  : Boolean;
      Str_Nat : Natural;
      Copy_N  : Natural;
   begin
      Dst := [others => ' '];
      Out_Len := 0;
      Read_U64 (Data, Pos, Raw_Len, Len_Ok);
      if not Len_Ok or else Raw_Len > Unsigned_64 (Max_Buffer_Bytes) then
         Ok := False;
         return;
      end if;
      Str_Nat := Natural (Raw_Len);
      if Str_Nat > Data'Length - Pos then
         Ok := False;
         return;
      end if;
      Copy_N := Natural'Min (Str_Nat, Dst'Length);
      for I in 1 .. Copy_N loop
         pragma Loop_Invariant (I <= Str_Nat and then Str_Nat <= Data'Length - Pos);
         Dst (I) := Character'Val (Data (Pos + I - 1));
      end loop;
      Out_Len := Copy_N;
      Pos := Pos + Str_Nat;
      Ok := True;
   end Read_String_Bounded;

   procedure Skip_Scalar_Value
     (Data     : Byte_Array;
      Pos      : in out Natural;
      Val_Type : Unsigned_32;
      Status   : out Parse_Status)
   with
      Pre  => Data'First = 0
              and then Data'Last < Max_Buffer_Bytes
              and then Pos <= Data'Length,
      Post => Pos <= Data'Length and then Pos >= Pos'Old
   is
      Str_Len : Unsigned_64;
      Ok      : Boolean;
   begin
      case Val_Type is
         when Meta_Uint8 | Meta_Int8 | Meta_Bool =>
            Skip_Bytes (Data, Pos, 1, Ok);
            Status := (if Ok then Parse_Ok else Err_Truncated);
         when Meta_Uint16 | Meta_Int16 =>
            Skip_Bytes (Data, Pos, 2, Ok);
            Status := (if Ok then Parse_Ok else Err_Truncated);
         when Meta_Uint32 | Meta_Int32 | Meta_Float32 =>
            Skip_Bytes (Data, Pos, 4, Ok);
            Status := (if Ok then Parse_Ok else Err_Truncated);
         when Meta_Uint64 | Meta_Int64 | Meta_Float64 =>
            Skip_Bytes (Data, Pos, 8, Ok);
            Status := (if Ok then Parse_Ok else Err_Truncated);
         when Meta_String =>
            Read_U64 (Data, Pos, Str_Len, Ok);
            if not Ok then
               Status := Err_Truncated;
               return;
            end if;
            Skip_Bytes (Data, Pos, Str_Len, Ok);
            Status := (if Ok then Parse_Ok else Err_Truncated);
         when others =>
            Status := Err_Bad_Metadata_Type;
      end case;
   end Skip_Scalar_Value;

   procedure Parse_Metadata_Section
     (Data     : Byte_Array;
      Pos      : in out Natural;
      KV_Count : Natural;
      Meta     : out Model_Meta;
      Status   : out Parse_Status)
   with
      Pre  => Data'First = 0
              and then Data'Last < Max_Buffer_Bytes
              and then Pos <= Data'Length
              and then KV_Count <= Max_Metadata_KV,
      Post => Pos <= Data'Length
              and then Meta.Alignment in 1 .. 4096
              and then Slice_Valid (Meta.Tokens_Array, Data'Length)
              and then Slice_Valid (Meta.Merges_Array, Data'Length)
   is
      Key_Buf     : String (1 .. Max_Tensor_Name_Len);
      Key_Len     : Natural;
      Val_Type    : Unsigned_32;
      U32_Val     : Unsigned_32;
      Str_Val     : String (1 .. Max_Arch_Name_Len);
      Str_Val_Len : Natural;
      Elem_Type   : Unsigned_32;
      Arr_Len     : Unsigned_64;
      Arr_Start   : Natural;
      Skip_Status : Parse_Status;
      Ok          : Boolean;
   begin
      Meta   := (others => <>);
      Status := Parse_Ok;

      for K in 1 .. KV_Count loop
         pragma Loop_Invariant (Pos <= Data'Length);
         pragma Loop_Invariant (Meta.Alignment in 1 .. 4096);
         pragma Loop_Invariant (Slice_Valid (Meta.Tokens_Array, Data'Length));
         pragma Loop_Invariant (Slice_Valid (Meta.Merges_Array, Data'Length));

         Read_String_Bounded (Data, Pos, Key_Buf, Key_Len, Ok);
         if not Ok then
            Status := Err_Truncated;
            return;
         end if;

         Read_U32 (Data, Pos, Val_Type, Ok);
         if not Ok then
            Status := Err_Truncated;
            return;
         end if;

         if Val_Type = Meta_String then
            if Key_Len = 20 and then Key_Buf (1 .. 20) = "general.architecture" then
               Read_String_Bounded (Data, Pos, Str_Val, Str_Val_Len, Ok);
               if not Ok then
                  Status := Err_Truncated;
                  return;
               end if;
               Meta.Arch := Str_Val;
               Meta.Arch_Len := Str_Val_Len;
            else
               Skip_Scalar_Value (Data, Pos, Val_Type, Skip_Status);
               if Skip_Status /= Parse_Ok then
                  Status := Skip_Status;
                  return;
               end if;
            end if;

         elsif Val_Type = Meta_Uint32 then
            Read_U32 (Data, Pos, U32_Val, Ok);
            if not Ok then
               Status := Err_Truncated;
               return;
            end if;

            if Key_Len = 17 and then Key_Buf (1 .. 17) = "general.alignment" then
               if not Is_Power_Of_Two (U32_Val) then
                  Status := Err_Bad_Alignment;
                  return;
               end if;
               Meta.Alignment := Positive (U32_Val);
            elsif U32_Val <= Unsigned_32 (Max_Dim_Extent) then
               if Suffix_Matches (Key_Buf, Key_Len, ".embedding_length") then
                  Meta.Dim := Natural (U32_Val);
               elsif Suffix_Matches (Key_Buf, Key_Len, ".block_count") then
                  Meta.N_Layers := Natural (U32_Val);
               elsif Suffix_Matches (Key_Buf, Key_Len, ".attention.head_count") then
                  Meta.N_Heads := Natural (U32_Val);
               elsif Suffix_Matches (Key_Buf, Key_Len, ".attention.head_count_kv") then
                  Meta.N_KV_Heads := Natural (U32_Val);
               elsif Suffix_Matches (Key_Buf, Key_Len, ".feed_forward_length") then
                  Meta.Hidden_Dim := Natural (U32_Val);
               elsif Suffix_Matches (Key_Buf, Key_Len, ".vocab_size") then
                  Meta.Vocab_Size := Natural (U32_Val);
               elsif Suffix_Matches (Key_Buf, Key_Len, ".context_length") then
                  Meta.Context_Len := Natural (U32_Val);
               elsif Key_Len = 27 and then Key_Buf (1 .. 27) = "tokenizer.ggml.bos_token_id" then
                  Meta.BOS_Token_Id := Natural (U32_Val);
               elsif Key_Len = 27 and then Key_Buf (1 .. 27) = "tokenizer.ggml.eos_token_id" then
                  Meta.EOS_Token_Id := Natural (U32_Val);
               end if;
            end if;

         elsif Val_Type = Meta_Float32 then
            Read_U32 (Data, Pos, U32_Val, Ok);
            if not Ok then
               Status := Err_Truncated;
               return;
            end if;
            if Suffix_Matches (Key_Buf, Key_Len, ".rope.freq_base") then
               Meta.Rope_Freq_Base_Bits := U32_Val;
            elsif Suffix_Matches (Key_Buf, Key_Len, ".layer_norm_rms_epsilon") then
               Meta.RMS_Eps_Bits := U32_Val;
            end if;

         elsif Val_Type = Meta_Array then
            Read_U32 (Data, Pos, Elem_Type, Ok);
            if not Ok then
               Status := Err_Truncated;
               return;
            end if;
            if Elem_Type = Meta_Array then
               Status := Err_Bad_Metadata_Type;
               return;
            end if;
            Read_U64 (Data, Pos, Arr_Len, Ok);
            if not Ok then
               Status := Err_Truncated;
               return;
            end if;
            if Arr_Len > Unsigned_64 (Max_Array_Items) then
               Status := Err_Too_Many_Metadata;
               return;
            end if;
            Arr_Start := Pos;
            for J in 1 .. Natural (Arr_Len) loop
               pragma Loop_Invariant (Pos <= Data'Length and then Pos >= Arr_Start);
               Skip_Scalar_Value (Data, Pos, Elem_Type, Skip_Status);
               if Skip_Status /= Parse_Ok then
                  Status := Skip_Status;
                  return;
               end if;
            end loop;

            if Elem_Type = Meta_String then
               if Key_Len = 21 and then Key_Buf (1 .. 21) = "tokenizer.ggml.tokens" then
                  Meta.Tokens_Array :=
                    (Present   => True,
                     Start_Off => Arr_Start,
                     Byte_Len  => Pos - Arr_Start,
                     Count     => Natural (Arr_Len));
               elsif Key_Len = 21 and then Key_Buf (1 .. 21) = "tokenizer.ggml.merges" then
                  Meta.Merges_Array :=
                    (Present   => True,
                     Start_Off => Arr_Start,
                     Byte_Len  => Pos - Arr_Start,
                     Count     => Natural (Arr_Len));
               end if;
            end if;

         else
            Skip_Scalar_Value (Data, Pos, Val_Type, Skip_Status);
            if Skip_Status /= Parse_Ok then
               Status := Skip_Status;
               return;
            end if;
         end if;
      end loop;
   end Parse_Metadata_Section;

   procedure Parse_One_Tensor
     (Data    : Byte_Array;
      Pos     : in out Natural;
      Info    : out Tensor_Info;
      Rel_Off : out Unsigned_64;
      Status  : out Parse_Status)
   with
      Pre  => Data'First = 0
              and then Data'Last < Max_Buffer_Bytes
              and then Pos <= Data'Length,
      Post => Pos <= Data'Length
   is
      subtype Elem_Accum is Long_Long_Integer range 1 .. Long_Long_Integer (Max_Tensor_Elements);
      T_Name     : String (1 .. Max_Tensor_Name_Len);
      T_Name_Len : Natural;
      Raw_NDims  : Unsigned_32;
      Raw_Dim    : Unsigned_64;
      Raw_Type   : Unsigned_32;
      Elems      : Elem_Accum := 1;
      Prod       : Long_Long_Integer;
      Quant_Kind : GGML_Quant_Type;
      T_Bytes    : Long_Long_Integer;
      Ok         : Boolean;
   begin
      Info    := (others => <>);
      Rel_Off := 0;
      Status  := Parse_Ok;

      Read_String_Bounded (Data, Pos, T_Name, T_Name_Len, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;

      Read_U32 (Data, Pos, Raw_NDims, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;
      if Raw_NDims < 1 or else Raw_NDims > Unsigned_32 (Max_Dim_Count) then
         Status := Err_Bad_Tensor_Dims;
         return;
      end if;

      Info.Name     := T_Name;
      Info.Name_Len := T_Name_Len;
      Info.N_Dims   := Dim_Count_Range (Raw_NDims);

      for D in 1 .. Dim_Count_Range (Raw_NDims) loop
         pragma Loop_Invariant (Pos <= Data'Length);
         pragma Loop_Invariant
           (Elems >= 1 and then Elems <= Long_Long_Integer (Max_Tensor_Elements));
         Read_U64 (Data, Pos, Raw_Dim, Ok);
         if not Ok then
            Status := Err_Truncated;
            return;
         end if;
         if Raw_Dim = 0 or else Raw_Dim > Unsigned_64 (Max_Dim_Extent) then
            Status := Err_Bad_Tensor_Dims;
            return;
         end if;
         Prod := Elems * Long_Long_Integer (Raw_Dim);
         if Prod > Long_Long_Integer (Max_Tensor_Elements) then
            Status := Err_Bad_Tensor_Dims;
            return;
         end if;
         Info.Dims (D) := Positive (Raw_Dim);
         Elems := Prod;
      end loop;

      Read_U32 (Data, Pos, Raw_Type, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;

      case Raw_Type is
         when Raw_GGML_F32  => Quant_Kind := Quant_F32;
         when Raw_GGML_F16  => Quant_Kind := Quant_F16;
         when Raw_GGML_BF16 => Quant_Kind := Quant_BF16;
         when Raw_GGML_Q4_0 => Quant_Kind := Quant_Q4_0;
         when Raw_GGML_Q4_1 => Quant_Kind := Quant_Q4_1;
         when Raw_GGML_Q5_0 => Quant_Kind := Quant_Q5_0;
         when Raw_GGML_Q5_1 => Quant_Kind := Quant_Q5_1;
         when Raw_GGML_Q8_0 => Quant_Kind := Quant_Q8_0;
         when Raw_GGML_Q2_K => Quant_Kind := Quant_Q2_K;
         when Raw_GGML_Q3_K => Quant_Kind := Quant_Q3_K;
         when Raw_GGML_Q4_K => Quant_Kind := Quant_Q4_K;
         when Raw_GGML_Q5_K => Quant_Kind := Quant_Q5_K;
         when Raw_GGML_Q6_K => Quant_Kind := Quant_Q6_K;
         when others =>
            Status := Err_Unsupported_Quant;
            return;
      end case;

      declare
         Blk_E : constant Long_Long_Integer :=
           Long_Long_Integer (Block_Elements_Of (Quant_Kind));
         Blk_B : constant Long_Long_Integer :=
           Long_Long_Integer (Block_Bytes_Of (Quant_Kind));
      begin
         --  GGUF requires innermost dimension (Dims (1)) to be a multiple of
         --  the quantization block size (which also guarantees Elems mod Blk_E = 0).
         if Long_Long_Integer (Info.Dims (1)) mod Blk_E /= 0
           or else Elems mod Blk_E /= 0
         then
            Status := Err_Block_Alignment;
            return;
         end if;
         T_Bytes := (Elems / Blk_E) * Blk_B;
      end;

      if T_Bytes > Long_Long_Integer (Max_Buffer_Bytes) then
         Status := Err_Tensor_Out_Of_Bounds;
         return;
      end if;

      Read_U64 (Data, Pos, Rel_Off, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;

      Info.Elem_Count := Natural (Elems);
      Info.Quant      := Quant_Kind;
      Info.Byte_Size  := Natural (T_Bytes);
   end Parse_One_Tensor;

   procedure Verify_Tensor_Bounds
     (Buf_Len     : Natural;
      Data_Offset : Natural;
      Count       : Tensor_Count_Range;
      Rel_Offsets : Rel_Offset_Array;
      Tensors     : in out Tensor_Array;
      Status      : out Parse_Status)
   with
      Pre  => Buf_Len <= Max_Buffer_Bytes and then Data_Offset <= Buf_Len,
      Post => (if Status = Parse_Ok then
                  (for all I in 1 .. Count =>
                     Tensors (I).Abs_Offset >= Data_Offset
                     and then Tensors (I).Abs_Offset <= Buf_Len
                     and then Tensors (I).Byte_Size <=
                       Buf_Len - Tensors (I).Abs_Offset))
   is
      Max_Lo : constant Natural := Buf_Len - Data_Offset;
   begin
      Status := Parse_Ok;
      for I in 1 .. Count loop
         pragma Loop_Invariant
           (for all J in 1 .. I - 1 =>
              Tensors (J).Abs_Offset >= Data_Offset
              and then Tensors (J).Abs_Offset <= Buf_Len
              and then Tensors (J).Byte_Size <=
                Buf_Len - Tensors (J).Abs_Offset);

         declare
            Rel     : constant Unsigned_64 := Rel_Offsets (I);
            Rel_Nat : Natural;
            Abs_Off : Natural;
         begin
            if Rel > Unsigned_64 (Max_Buffer_Bytes) then
               Status := Err_Tensor_Out_Of_Bounds;
               return;
            end if;
            Rel_Nat := Natural (Rel);
            if Rel_Nat > Max_Lo then
               Status := Err_Tensor_Out_Of_Bounds;
               return;
            end if;
            Abs_Off := Data_Offset + Rel_Nat;
            if Tensors (I).Byte_Size > Buf_Len - Abs_Off then
               Status := Err_Tensor_Out_Of_Bounds;
               return;
            end if;
            Tensors (I).Abs_Offset := Abs_Off;
         end;
      end loop;
   end Verify_Tensor_Bounds;

   procedure Parse
     (Data   : Byte_Array;
      Parsed : out Parsed_GGUF;
      Status : out Parse_Status)
   is
      Pos          : Natural := 0;
      Magic        : Unsigned_32;
      Ver          : Unsigned_32;
      Raw_Tensors  : Unsigned_64;
      Raw_KV       : Unsigned_64;
      Ok           : Boolean;
      Sub_Status   : Parse_Status;
      Align_Nat    : Positive;
      Rem_Align    : Natural;
      Data_Off_LL  : Long_Long_Integer;
      Rel_Offsets  : Rel_Offset_Array := [others => 0];
   begin
      Parsed.Valid        := False;
      Parsed.Version      := 0;
      Parsed.Data_Offset  := 0;
      Parsed.Meta         := (others => <>);
      Parsed.Tensor_Count := 0;
      for I in Parsed.Tensors'Range loop
         Parsed.Tensors (I) := (others => <>);
      end loop;

      if Data'Length > Max_Buffer_Bytes then
         Status := Err_Buffer_Too_Large;
         return;
      end if;

      --  1. Header: magic, version, tensor_count, metadata_kv_count.
      Read_U32 (Data, Pos, Magic, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;
      if Magic /= GGUF_Magic then
         Status := Err_Bad_Magic;
         return;
      end if;

      Read_U32 (Data, Pos, Ver, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;
      if Ver /= 2 and then Ver /= 3 then
         Status := Err_Unsupported_Version;
         return;
      end if;
      Parsed.Version := Ver;

      Read_U64 (Data, Pos, Raw_Tensors, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;
      if Raw_Tensors > Unsigned_64 (Max_Tensors) then
         Status := Err_Too_Many_Tensors;
         return;
      end if;

      Read_U64 (Data, Pos, Raw_KV, Ok);
      if not Ok then
         Status := Err_Truncated;
         return;
      end if;
      if Raw_KV > Unsigned_64 (Max_Metadata_KV) then
         Status := Err_Too_Many_Metadata;
         return;
      end if;

      --  2. Metadata KV section.
      Parse_Metadata_Section (Data, Pos, Natural (Raw_KV), Parsed.Meta, Sub_Status);
      if Sub_Status /= Parse_Ok then
         Status := Sub_Status;
         return;
      end if;

      --  3. Tensor directory entries.
      Parsed.Tensor_Count := Tensor_Count_Range (Raw_Tensors);
      for I in 1 .. Parsed.Tensor_Count loop
         pragma Loop_Invariant (Pos <= Data'Length);
         pragma Loop_Invariant (Parsed.Tensor_Count = Tensor_Count_Range (Raw_Tensors));
         pragma Loop_Invariant (Parsed.Meta.Alignment in 1 .. 4096);
         pragma Loop_Invariant (Slice_Valid (Parsed.Meta.Tokens_Array, Data'Length));
         pragma Loop_Invariant (Slice_Valid (Parsed.Meta.Merges_Array, Data'Length));
         Parse_One_Tensor (Data, Pos, Parsed.Tensors (I), Rel_Offsets (I), Sub_Status);
         if Sub_Status /= Parse_Ok then
            Status := Sub_Status;
            return;
         end if;
      end loop;

      --  4. Compute aligned Data_Offset.
      Align_Nat := Parsed.Meta.Alignment;
      Rem_Align := Pos mod Align_Nat;
      if Rem_Align = 0 then
         Data_Off_LL := Long_Long_Integer (Pos);
      else
         Data_Off_LL := Long_Long_Integer (Pos) + Long_Long_Integer (Align_Nat - Rem_Align);
      end if;

      if Data_Off_LL > Long_Long_Integer (Data'Length) then
         Status := Err_Truncated;
         return;
      end if;
      Parsed.Data_Offset := Natural (Data_Off_LL);

      --  5. Verify every tensor's absolute byte range lies within Data.
      Verify_Tensor_Bounds
        (Buf_Len     => Data'Length,
         Data_Offset => Parsed.Data_Offset,
         Count       => Parsed.Tensor_Count,
         Rel_Offsets => Rel_Offsets,
         Tensors     => Parsed.Tensors,
         Status      => Sub_Status);
      if Sub_Status /= Parse_Ok then
         Status := Sub_Status;
         return;
      end if;

      Parsed.Valid := True;
      Status := Parse_Ok;
   end Parse;

   function Find_Tensor
     (Parsed : Parsed_GGUF;
      Name   : String) return Tensor_Count_Range
   is
   begin
      if Name'Length > Max_Tensor_Name_Len then
         return 0;
      end if;
      for I in 1 .. Parsed.Tensor_Count loop
         if Parsed.Tensors (I).Name_Len = Name'Length
           and then Parsed.Tensors (I).Name (1 .. Name'Length) = Name
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Tensor;

   function Arch_Equals
     (Parsed : Parsed_GGUF;
      Name   : String) return Boolean
   is
   begin
      return Parsed.Meta.Arch_Len = Name'Length
        and then Name'Length <= Max_Arch_Name_Len
        and then Parsed.Meta.Arch (1 .. Name'Length) = Name;
   end Arch_Equals;

end Models.GGUF;
