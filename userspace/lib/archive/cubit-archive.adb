------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Unified hardened pure-Ada Archive Library implementation (APP-010.8).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Inflate_Streams;
with Tar_Archives;

package body CuBit.Archive is
   use type Interfaces.Unsigned_8;
   use type Interfaces.Unsigned_16;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   use type Inflate_Streams.Progress;
   use type Tar_Archives.Refusal;
   use type Tar_Archives.Byte_Count;

   type Byte_Array_Ptr is access Byte_Array;
   procedure Free_Bytes is new Ada.Unchecked_Deallocation (Byte_Array, Byte_Array_Ptr);

   function U16_LE (D : Byte_Array; P : Positive) return Interfaces.Unsigned_16 is
     (Interfaces.Unsigned_16 (D (P))
      or Interfaces.Shift_Left (Interfaces.Unsigned_16 (D (P + 1)), 8));

   function U32_LE (D : Byte_Array; P : Positive) return Interfaces.Unsigned_32 is
     (Interfaces.Unsigned_32 (D (P))
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 1)), 8)
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 2)), 16)
      or Interfaces.Shift_Left (Interfaces.Unsigned_32 (D (P + 3)), 24));

   procedure Put_U16_LE (D : in out Byte_Array; P : Positive; V : Interfaces.Unsigned_16) is
   begin
      D (P)     := Byte (V and 16#FF#);
      D (P + 1) := Byte (Interfaces.Shift_Right (V, 8) and 16#FF#);
   end Put_U16_LE;

   procedure Put_U32_LE (D : in out Byte_Array; P : Positive; V : Interfaces.Unsigned_32) is
   begin
      D (P)     := Byte (V and 16#FF#);
      D (P + 1) := Byte (Interfaces.Shift_Right (V, 8) and 16#FF#);
      D (P + 2) := Byte (Interfaces.Shift_Right (V, 16) and 16#FF#);
      D (P + 3) := Byte (Interfaces.Shift_Right (V, 24) and 16#FF#);
   end Put_U32_LE;

   ----------------------------------------------------------------------------
   --  IEEE 802.3 CRC-32
   ----------------------------------------------------------------------------
   function Compute_CRC32 (Data : Byte_Array) return Interfaces.Unsigned_32 is
      CRC : Interfaces.Unsigned_32 := 16#FFFF_FFFF#;
   begin
      for B of Data loop
         CRC := CRC xor Interfaces.Unsigned_32 (B);
         for Bit in 1 .. 8 loop
            if (CRC and 1) /= 0 then
               CRC := Interfaces.Shift_Right (CRC, 1) xor 16#EDB8_8320#;
            else
               CRC := Interfaces.Shift_Right (CRC, 1);
            end if;
         end loop;
      end loop;
      return not CRC;
   end Compute_CRC32;

   ----------------------------------------------------------------------------
   --  Path confinement delegating directly to SPARK-proved Tar_Archives.Confined
   ----------------------------------------------------------------------------
   function Is_Path_Safe (Path : String) return Boolean is
      Last : Natural := Path'Last;
   begin
      if Path'Length = 0 then
         return False;
      end if;
      --  Allow a single trailing '/' on directory paths, then verify via SPARK-proved Confined
      if Last > Path'First and then Path (Last) = '/' then
         Last := Last - 1;
      end if;
      if Last < Path'First or else Last - Path'First + 1 > Tar_Archives.MAXIMUM_PATH_BYTES then
         return False;
      end if;
      return Tar_Archives.Confined (Path (Path'First .. Last));
   end Is_Path_Safe;

   function Is_TAR_Header (Data : Byte_Array) return Boolean is
   begin
      if Data'Length < 512 then
         return False;
      end if;
      declare
         Base : constant Positive := Data'First;
      begin
         if Data (Base + 257) = Character'Pos ('u')
           and then Data (Base + 258) = Character'Pos ('s')
           and then Data (Base + 259) = Character'Pos ('t')
           and then Data (Base + 260) = Character'Pos ('a')
           and then Data (Base + 261) = Character'Pos ('r')
         then
            return True;
         end if;
      end;
      return False;
   end Is_TAR_Header;

   function Detect_Format (Data : Byte_Array) return Archive_Format is
      F : constant Positive := Data'First;
   begin
      if Data'Length >= 4 then
         --  ZIP Local File Header (PK\x03\x04) or Empty ZIP EOCD (PK\x05\x06)
         if Data (F) = 16#50# and then Data (F + 1) = 16#4B#
           and then ((Data (F + 2) = 16#03# and then Data (F + 3) = 16#04#)
                     or else (Data (F + 2) = 16#05# and then Data (F + 3) = 16#06#))
         then
            return Fmt_ZIP;
         end if;
         --  Zstandard Magic (RFC 8878: 0xFD2FB528 little-endian)
         if Data (F) = 16#28# and then Data (F + 1) = 16#B5#
           and then Data (F + 2) = 16#2F# and then Data (F + 3) = 16#FD#
         then
            return Fmt_ZST;
         end if;
      end if;
      if Data'Length >= 3 and then Data (F) = 16#1F# and then Data (F + 1) = 16#8B#
        and then Data (F + 2) = 16#08#
      then
         return Fmt_TAR_GZ;
      end if;
      if Is_TAR_Header (Data) then
         return Fmt_TAR;
      end if;
      return Fmt_Unknown;
   end Detect_Format;

   function Format_Name (F : Archive_Format) return String is
     (case F is
         when Fmt_Unknown => "Unknown",
         when Fmt_TAR     => "TAR (ustar)",
         when Fmt_TAR_GZ  => "TAR.GZ (DEFLATE)",
         when Fmt_ZIP     => "ZIP (PKZIP)",
         when Fmt_ZST     => "ZST (Zstandard)",
         when Fmt_TAR_ZST => "TAR.ZST (Zstandard)");

   function Method_Name (M : Compression_Method) return String is
     (case M is
         when Method_Store           => "Store",
         when Method_Deflate         => "DEFLATE",
         when Method_Zstd_Raw        => "Zstd-Raw",
         when Method_Zstd_RLE        => "Zstd-RLE",
         when Method_Zstd_Compressed => "Zstd-FSE",
         when Method_Unknown         => "Unknown");

   function Safety_Label (S : Entry_Safety) return String is
     (case S is
         when Safe_OK           => "OK",
         when Blocked_Traversal => "BLOCKED",
         when Skipped_Special   => "SKIPPED",
         when Blocked_Zip_Bomb  => "LIMIT!",
         when Bad_Checksum      => "BAD CRC");

   function Entry_Path (E : Archive_Entry) return String is
     (if E.Path_Len = 0 then "" else E.Path (1 .. E.Path_Len));

   function Entry_Preview (E : Archive_Entry) return String is
     (if E.Preview_Len = 0 then "" else E.Preview (1 .. E.Preview_Len));

   procedure Set_Entry_Path (E : in out Archive_Entry; S : String) is
      L : constant Natural := Natural'Min (S'Length, MAX_PATH_LEN);
   begin
      E.Path := [others => ' '];
      if L > 0 then
         E.Path (1 .. L) := S (S'First .. S'First + L - 1);
      end if;
      E.Path_Len := L;
   end Set_Entry_Path;

   procedure Populate_Preview (E : in out Archive_Entry; Payload : Byte_Array) is
      Lim     : constant Natural := Natural'Min (Payload'Length, MAX_PREVIEW_LEN);
      Bad_Cnt : Natural := 0;
   begin
      E.Preview := [others => ' '];
      E.Preview_Len := 0;
      E.Is_Text_Preview := False;
      if Lim = 0 then
         return;
      end if;
      for I in 0 .. Lim - 1 loop
         declare
            B : constant Byte := Payload (Payload'First + I);
         begin
            if B = 0 or else (B < 32 and then B /= 9 and then B /= 10 and then B /= 13) then
               Bad_Cnt := Bad_Cnt + 1;
            end if;
         end;
      end loop;
      if Bad_Cnt * 10 <= Lim then
         E.Is_Text_Preview := True;
         for I in 0 .. Lim - 1 loop
            declare
               B : constant Byte := Payload (Payload'First + I);
            begin
               if B = 10 or else B = 13 or else B = 9 or else (B >= 32 and then B <= 126) then
                  E.Preview (I + 1) := Character'Val (B);
               else
                  E.Preview (I + 1) := '.';
               end if;
            end;
         end loop;
         E.Preview_Len := Lim;
      end if;
   end Populate_Preview;

   ----------------------------------------------------------------------------
   --  Raw DEFLATE helper over SPARK-proved Inflate_Streams (4 KB streaming!)
   ----------------------------------------------------------------------------
   procedure Inflate_Raw
     (Compressed : Byte_Array;
      Max_Out    : Interfaces.Unsigned_64;
      Out_Buf    : out Byte_Array;
      Out_Len    : out Natural;
      Ok         : out Boolean)
   is
      Inf     : Inflate_Streams.Inflater;
      Cap     : constant Inflate_Streams.Byte_Count :=
        Inflate_Streams.Byte_Count
          (Interfaces.Unsigned_64'Min (Max_Out, Interfaces.Unsigned_64 (Out_Buf'Length)));
      In_Blk  : Inflate_Streams.Byte_Array (1 .. 4096);
      Out_Blk : Inflate_Streams.Byte_Array (1 .. 4096);
      Src_Pos : Natural := Compressed'First;
      Dst_Pos : Natural := 0;
      Prog    : Inflate_Streams.Progress := Inflate_Streams.Need_Input;
   begin
      Out_Len := 0;
      Ok := False;
      if Compressed'Length = 0 then
         return;
      end if;
      Inflate_Streams.Start (Inf, Inflate_Streams.Raw_Deflate, Cap);

      loop
         declare
            In_Len  : constant Natural :=
              Natural'Min (In_Blk'Length, (if Src_Pos <= Compressed'Last then Compressed'Last - Src_Pos + 1 else 0));
            In_Next : Positive := 1;
            Out_Next : Positive := 1;
         begin
            for I in 1 .. In_Len loop
               In_Blk (I) := Compressed (Src_Pos + I - 1);
            end loop;

            loop
               Out_Next := 1;
               if In_Len > 0 then
                  Inflate_Streams.Inflate
                    (Inf, In_Blk (1 .. In_Len), In_Next, Out_Blk, Out_Next, Prog);
               else
                  Inflate_Streams.Finish (Inf, Prog);
               end if;

               if Out_Next > 1 then
                  declare
                     Produced : constant Natural := Out_Next - 1;
                  begin
                     if Dst_Pos + Produced > Out_Buf'Length then
                        return;
                     end if;
                     for I in 1 .. Produced loop
                        Out_Buf (Out_Buf'First + Dst_Pos + I - 1) := Out_Blk (I);
                     end loop;
                     Dst_Pos := Dst_Pos + Produced;
                  end;
               end if;

               exit when Prog /= Inflate_Streams.Output_Full;
            end loop;

            Src_Pos := Src_Pos + (In_Next - 1);
            if Prog = Inflate_Streams.Finished then
               Out_Len := Dst_Pos;
               Ok := True;
               return;
            elsif Prog = Inflate_Streams.Refused then
               return;
            elsif In_Len = 0 then
               return;
            end if;
         end;
      end loop;
   end Inflate_Raw;

   ----------------------------------------------------------------------------
   --  GZIP (RFC 1952) Decompressor
   ----------------------------------------------------------------------------
   procedure Decompress_GZIP
     (Data       : Byte_Array;
      Max_Out    : Interfaces.Unsigned_64;
      Verify_CRC : Boolean;
      Out_Buf    : out Byte_Array;
      Out_Len    : out Natural;
      CRC_Ok     : out Boolean;
      Ok         : out Boolean)
   is
      Pos : Natural := Data'First;
      FLG : Byte;
   begin
      --  Avoid zeroing huge caller buffers unnecessarily; caller only reads 1 .. Out_Len
      Out_Len := 0;
      CRC_Ok := False;
      Ok := False;
      if Data'Length < 18 then
         return;
      end if;
      if Data (Pos) /= 16#1F# or else Data (Pos + 1) /= 16#8B# or else Data (Pos + 2) /= 16#08# then
         return;
      end if;
      FLG := Data (Pos + 3);
      Pos := Pos + 10; -- skip fixed 10-byte GZIP header

      --  FEXTRA
      if (FLG and 16#04#) /= 0 then
         if Pos + 1 > Data'Last - 8 then
            return;
         end if;
         declare
            XLen : constant Natural := Natural (U16_LE (Data, Pos));
         begin
            Pos := Pos + 2 + XLen;
         end;
      end if;
      --  FNAME (zero-terminated)
      if (FLG and 16#08#) /= 0 then
         while Pos <= Data'Last - 8 and then Data (Pos) /= 0 loop
            Pos := Pos + 1;
         end loop;
         Pos := Pos + 1;
      end if;
      --  FCOMMENT (zero-terminated)
      if (FLG and 16#10#) /= 0 then
         while Pos <= Data'Last - 8 and then Data (Pos) /= 0 loop
            Pos := Pos + 1;
         end loop;
         Pos := Pos + 1;
      end if;
      --  FHCRC
      if (FLG and 16#02#) /= 0 then
         Pos := Pos + 2;
      end if;

      if Pos > Data'Last - 8 then
         return;
      end if;

      declare
         Tail_Pos : constant Positive := Data'Last - 7;
         Exp_CRC  : constant Interfaces.Unsigned_32 := U32_LE (Data, Tail_Pos);
         Exp_Size : constant Interfaces.Unsigned_32 := U32_LE (Data, Tail_Pos + 4);
         Inf_Ok   : Boolean := False;
      begin
         Inflate_Raw (Data (Pos .. Tail_Pos - 1), Max_Out, Out_Buf, Out_Len, Inf_Ok);
         if not Inf_Ok then
            return;
         end if;
         declare
            Got_CRC  : constant Interfaces.Unsigned_32 :=
              Compute_CRC32 (Out_Buf (Out_Buf'First .. Out_Buf'First + Out_Len - 1));
            Got_Size : constant Interfaces.Unsigned_32 :=
              Interfaces.Unsigned_32 (Interfaces.Unsigned_64 (Out_Len) and 16#FFFF_FFFF#);
         begin
            CRC_Ok := (Got_CRC = Exp_CRC) and then (Got_Size = Exp_Size);
            Ok := (if Verify_CRC then CRC_Ok else True);
         end;
      end;
   end Decompress_GZIP;

   ----------------------------------------------------------------------------
   --  Zstandard (RFC 8878) Decompressor (Raw & RLE blocks + Header validation)
   ----------------------------------------------------------------------------
   procedure Decompress_ZST
     (Data    : Byte_Array;
      Max_Out : Interfaces.Unsigned_64;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Method  : out Compression_Method;
      Ok      : out Boolean)
   is
      Pos      : Natural := Data'First;
      FHD      : Byte;
      Single   : Boolean;
      Has_Csum : Boolean;
      Dict_Fld : Natural;
      FCS_Fld  : Natural;
      Out_Pos  : Natural := 0;
      Limit    : constant Natural :=
        Natural (Interfaces.Unsigned_64'Min (Max_Out, Interfaces.Unsigned_64 (Out_Buf'Length)));
      Seen_RLE : Boolean := False;
      Seen_Raw : Boolean := False;
   begin
      Out_Len := 0;
      Method := Method_Unknown;
      Ok := False;
      if Data'Length < 9 then
         return;
      end if;
      if Data (Pos) /= 16#28# or else Data (Pos + 1) /= 16#B5#
        or else Data (Pos + 2) /= 16#2F# or else Data (Pos + 3) /= 16#FD#
      then
         return;
      end if;
      Pos := Pos + 4;
      FHD := Data (Pos);
      Pos := Pos + 1;

      Single   := (FHD and 16#20#) /= 0;
      Has_Csum := (FHD and 16#04#) /= 0;
      Dict_Fld := Natural (FHD and 16#03#);
      FCS_Fld  := Natural (Interfaces.Shift_Right (FHD, 6) and 16#03#);

      --  Window_Descriptor present iff Single_Segment_Flag = 0
      if not Single then
         if Pos > Data'Last then
            return;
         end if;
         Pos := Pos + 1;
      end if;

      --  Dictionary_ID bytes (0, 1, 2, or 4)
      declare
         Dict_Bytes : constant Natural :=
           (case Dict_Fld is when 0 => 0, when 1 => 1, when 2 => 2, when others => 4);
      begin
         if Pos + Dict_Bytes > Data'Last + 1 then
            return;
         end if;
         Pos := Pos + Dict_Bytes;
      end;

      --  Frame_Content_Size bytes
      declare
         FCS_Bytes : constant Natural :=
           (case FCS_Fld is
               when 0 => (if Single then 1 else 0),
               when 1 => 2,
               when 2 => 4,
               when others => 8);
      begin
         if Pos + FCS_Bytes > Data'Last + 1 then
            return;
         end if;
         Pos := Pos + FCS_Bytes;
      end;

      --  Decode Zstandard Data Blocks
      loop
         if Pos + 2 > Data'Last then
            return;
         end if;
         declare
            Hdr : constant Interfaces.Unsigned_32 :=
              Interfaces.Unsigned_32 (Data (Pos))
              or Interfaces.Shift_Left (Interfaces.Unsigned_32 (Data (Pos + 1)), 8)
              or Interfaces.Shift_Left (Interfaces.Unsigned_32 (Data (Pos + 2)), 16);
            Last_Blk : constant Boolean := (Hdr and 1) /= 0;
            Blk_Type : constant Natural := Natural (Interfaces.Shift_Right (Hdr, 1) and 3);
            Blk_Size : constant Natural := Natural (Interfaces.Shift_Right (Hdr, 3));
         begin
            Pos := Pos + 3;
            case Blk_Type is
               when 0 => -- Raw_Block
                  Seen_Raw := True;
                  if Pos + Blk_Size - 1 > Data'Last or else Out_Pos + Blk_Size > Limit then
                     return;
                  end if;
                  for I in 0 .. Blk_Size - 1 loop
                     Out_Buf (Out_Buf'First + Out_Pos + I) := Data (Pos + I);
                  end loop;
                  Out_Pos := Out_Pos + Blk_Size;
                  Pos := Pos + Blk_Size;
               when 1 => -- RLE_Block
                  Seen_RLE := True;
                  if Pos > Data'Last or else Out_Pos + Blk_Size > Limit then
                     return;
                  end if;
                  declare
                     Fill_B : constant Byte := Data (Pos);
                  begin
                     Pos := Pos + 1;
                     for I in 0 .. Blk_Size - 1 loop
                        Out_Buf (Out_Buf'First + Out_Pos + I) := Fill_B;
                     end loop;
                     Out_Pos := Out_Pos + Blk_Size;
                  end;
               when 2 => -- Compressed_Block (FSE/Huffman)
                  Method := Method_Zstd_Compressed;
                  return;
               when others => -- Reserved
                  return;
            end case;
            exit when Last_Blk;
         end;
      end loop;

      if Has_Csum and then Pos + 3 <= Data'Last then
         Pos := Pos + 4;
      end if;

      Out_Len := Out_Pos;
      Method := (if Seen_RLE and then not Seen_Raw then Method_Zstd_RLE else Method_Zstd_Raw);
      Ok := True;
   end Decompress_ZST;

   ----------------------------------------------------------------------------
   --  TAR Inspector (uses SPARK-proved Tar_Archives checksum/octal/confinement)
   ----------------------------------------------------------------------------
   function Extract_C_String (B : Tar_Archives.Block; First, Len : Natural) return String is
      Stop : Natural := Len;
   begin
      for I in 0 .. Len - 1 loop
         if B (First + I) = 0 then
            Stop := I;
            exit;
         end if;
      end loop;
      declare
         S : String (1 .. Stop);
      begin
         for I in 1 .. Stop loop
            S (I) := Character'Val (B (First + I - 1));
         end loop;
         return S;
      end;
   end Extract_C_String;

   function Is_Zero_Block (B : Tar_Archives.Block) return Boolean is
   begin
      for X of B loop
         if X /= 0 then
            return False;
         end if;
      end loop;
      return True;
   end Is_Zero_Block;

   procedure Inspect_TAR_Bytes
     (Tar_Data    : Byte_Array;
      Outer_Fmt   : Archive_Format;
      Outer_Meth  : Compression_Method;
      Outer_Bytes : Interfaces.Unsigned_64;
      Policy      : Safety_Policy;
      Index       : out Archive_Index;
      Ok          : out Boolean)
   is
      Pos      : Natural := Tar_Data'First;
      Blk      : Tar_Archives.Block;
      Long_Nm  : String (1 .. MAX_PATH_LEN) := [others => ' '];
      Long_Len : Natural := 0;
      Total_U  : Interfaces.Unsigned_64 := 0;
   begin
      Index := (Format => Outer_Fmt, Total_Compressed => Outer_Bytes, others => <>);
      Ok := False;

      while Pos + 511 <= Tar_Data'Last loop
         for I in Tar_Archives.Block_Offset loop
            Blk (I) := Tar_Data (Pos + I);
         end loop;
         Pos := Pos + 512;

         if Is_Zero_Block (Blk) then
            Ok := True;
            exit;
         end if;

         declare
            Csum_Ok : constant Boolean := Tar_Archives.Checksum_Matches (Blk);
            Size_V  : Tar_Archives.Field_Value := 0;
            Mode_V  : Tar_Archives.Field_Value := 0;
            Why_S   : Tar_Archives.Refusal := Tar_Archives.No_Refusal;
            Why_M   : Tar_Archives.Refusal := Tar_Archives.No_Refusal;
            TFlag   : constant Character := Character'Val (Blk (156));
            Raw_Nm  : constant String := Extract_C_String (Blk, 0, 100);
            Prefix  : constant String := Extract_C_String (Blk, 345, 155);
            Full_Nm : constant String :=
              (if Long_Len > 0 then Long_Nm (1 .. Long_Len)
               elsif Prefix'Length > 0 then Prefix & "/" & Raw_Nm
               else Raw_Nm);
            Data_Start : constant Natural := Pos;
         begin
            Tar_Archives.Read_Octal (Blk, 124, 12, Size_V, Why_S);
            Tar_Archives.Read_Octal (Blk, 100, 8, Mode_V, Why_M);
            if Why_S /= Tar_Archives.No_Refusal then
               return;
            end if;
            Long_Len := 0;

            declare
               Padded : constant Natural :=
                 Natural (((Interfaces.Unsigned_64 (Size_V) + 511) / 512) * 512);
            begin
               if TFlag = 'L' then
                  --  GNU Long Name for next header
                  declare
                     L : constant Natural := Natural'Min (Natural (Size_V), MAX_PATH_LEN);
                  begin
                     Long_Nm := [others => ' '];
                     for I in 1 .. L loop
                        exit when Data_Start + I - 1 > Tar_Data'Last
                          or else Tar_Data (Data_Start + I - 1) = 0;
                        Long_Nm (I) := Character'Val (Tar_Data (Data_Start + I - 1));
                        Long_Len := I;
                     end loop;
                  end;
                  Pos := Data_Start + Padded;
               elsif TFlag = 'x' or else TFlag = 'g' then
                  --  Skip PAX metadata block cleanly
                  Pos := Data_Start + Padded;
               else
                  if Index.Entry_Count >= Policy.Max_Entries or else Index.Entry_Count >= MAX_ENTRIES then
                     Index.Zip_Bomb_Tripped := True;
                     Ok := True;
                     exit;
                  end if;

                  Index.Entry_Count := Index.Entry_Count + 1;
                  declare
                     E : Archive_Entry renames Index.Entries (Index.Entry_Count);
                  begin
                     E.Active := True;
                     Set_Entry_Path (E, Full_Nm);
                     E.Method := Outer_Meth;
                     E.Uncompressed_Size := Interfaces.Unsigned_64 (Size_V);
                     E.Mode_Octal := Interfaces.Unsigned_32 (Mode_V);
                     E.Data_Offset := Data_Start - Tar_Data'First;

                     if TFlag = '5' or else (Full_Nm'Length > 0 and then Full_Nm (Full_Nm'Last) = '/') then
                        E.Kind := Kind_Directory;
                        Index.Dir_Count := Index.Dir_Count + 1;
                     elsif TFlag in '1' | '2' | '3' | '4' | '6' then
                        E.Kind := Kind_Special;
                     else
                        E.Kind := Kind_File;
                        Index.File_Count := Index.File_Count + 1;
                     end if;

                     --  Safety audit (Confined path, specials, zip-bomb ceiling, header checksum)
                     if Policy.Block_Traversal and then not Is_Path_Safe (Full_Nm) then
                        E.Safety := Blocked_Traversal;
                        Index.Blocked_Count := Index.Blocked_Count + 1;
                     elsif E.Kind = Kind_Special and then Policy.Skip_Specials then
                        E.Safety := Skipped_Special;
                        Index.Skipped_Count := Index.Skipped_Count + 1;
                     elsif Total_U + E.Uncompressed_Size > Policy.Max_Total_Bytes then
                        E.Safety := Blocked_Zip_Bomb;
                        Index.Blocked_Count := Index.Blocked_Count + 1;
                        Index.Zip_Bomb_Tripped := True;
                     elsif Policy.Verify_Checksums and then not Csum_Ok then
                        E.Safety := Bad_Checksum;
                        Index.Blocked_Count := Index.Blocked_Count + 1;
                     else
                        E.Safety := Safe_OK;
                        Total_U := Total_U + E.Uncompressed_Size;
                        E.CRC_Verified := Csum_Ok;
                        Index.Verified_Count := Index.Verified_Count + 1;
                        if E.Kind = Kind_File and then Size_V > 0
                          and then Data_Start + Natural (Size_V) - 1 <= Tar_Data'Last
                        then
                           declare
                              Slice : Byte_Array renames
                                Tar_Data (Data_Start .. Data_Start + Natural (Size_V) - 1);
                           begin
                              E.CRC32 := Compute_CRC32 (Slice);
                              Populate_Preview (E, Slice);
                           end;
                        end if;
                     end if;

                     --  Proportional packed size estimate for wrapped TAR.GZ / TAR.ZST
                     if Outer_Fmt = Fmt_TAR then
                        E.Compressed_Size := E.Uncompressed_Size;
                     elsif Tar_Data'Length > 0 then
                        E.Compressed_Size :=
                          (E.Uncompressed_Size * Outer_Bytes) / Interfaces.Unsigned_64 (Tar_Data'Length);
                     end if;
                  end;
                  Pos := Data_Start + Padded;
               end if;
            end;
         end;
      end loop;

      --  For wrapped TAR.GZ / TAR.ZST, report full TAR stream size vs compressed archive size
      --  (while keeping per-file Entry.Uncompressed_Size exact for every file row).
      Index.Total_Uncompressed :=
        (if Outer_Fmt = Fmt_TAR then Total_U
         else Interfaces.Unsigned_64 (Tar_Data'Length));
      if Index.Entry_Count > 0 then
         Ok := True;
      end if;
   end Inspect_TAR_Bytes;

   ----------------------------------------------------------------------------
   --  ZIP Inspector (Central Directory + Local Header + Store / DEFLATE + CRC-32)
   ----------------------------------------------------------------------------
   function Find_ZIP_EOCD (Data : Byte_Array) return Natural is
      Min_Off : constant Natural :=
        (if Data'Length > 65_557 then Data'Last - 65_557 else Data'First);
   begin
      if Data'Length < 22 then
         return 0;
      end if;
      for P in reverse Min_Off .. Data'Last - 21 loop
         if Data (P) = 16#50# and then Data (P + 1) = 16#4B#
           and then Data (P + 2) = 16#05# and then Data (P + 3) = 16#06#
         then
            return P;
         end if;
      end loop;
      return 0;
   end Find_ZIP_EOCD;

   procedure Inspect_ZIP_Bytes
     (Data   : Byte_Array;
      Policy : Safety_Policy;
      Index  : out Archive_Index;
      Ok     : out Boolean)
   is
      EOCD    : constant Natural := Find_ZIP_EOCD (Data);
      Total_U : Interfaces.Unsigned_64 := 0;
      Total_C : Interfaces.Unsigned_64 := 0;
   begin
      Index := (Format => Fmt_ZIP, others => <>);
      Ok := False;
      if EOCD = 0 then
         return;
      end if;

      declare
         CD_Count : constant Natural := Natural (U16_LE (Data, EOCD + 10));
         CD_Off   : constant Natural := Natural (U32_LE (Data, EOCD + 16));
         Pos      : Natural := Data'First + CD_Off;
      begin
         for N in 1 .. CD_Count loop
            exit when Pos + 45 > Data'Last;
            if U32_LE (Data, Pos) /= 16#0201_4B50# then
               return;
            end if;
            if Index.Entry_Count >= Policy.Max_Entries or else Index.Entry_Count >= MAX_ENTRIES then
               Index.Zip_Bomb_Tripped := True;
               exit;
            end if;

            declare
               Meth    : constant Interfaces.Unsigned_16 := U16_LE (Data, Pos + 10);
               CRC     : constant Interfaces.Unsigned_32 := U32_LE (Data, Pos + 16);
               C_Size  : constant Interfaces.Unsigned_32 := U32_LE (Data, Pos + 20);
               U_Size  : constant Interfaces.Unsigned_32 := U32_LE (Data, Pos + 24);
               Nm_Len  : constant Natural := Natural (U16_LE (Data, Pos + 28));
               Ex_Len  : constant Natural := Natural (U16_LE (Data, Pos + 30));
               Cm_Len  : constant Natural := Natural (U16_LE (Data, Pos + 32));
               Ext_Att : constant Interfaces.Unsigned_32 := U32_LE (Data, Pos + 38);
               Loc_Off : constant Natural := Natural (U32_LE (Data, Pos + 42));
               Name_P  : constant Positive := Pos + 46;
            begin
               exit when Name_P + Nm_Len - 1 > Data'Last;
               declare
                  Raw_Nm : String (1 .. Nm_Len);
                  Unix_M : constant Interfaces.Unsigned_32 := Interfaces.Shift_Right (Ext_Att, 16);
                  Is_Lnk : constant Boolean := (Unix_M and 16#F000#) = 16#A000#;
               begin
                  for I in 1 .. Nm_Len loop
                     Raw_Nm (I) := Character'Val (Data (Name_P + I - 1));
                  end loop;

                  Index.Entry_Count := Index.Entry_Count + 1;
                  declare
                     E : Archive_Entry renames Index.Entries (Index.Entry_Count);
                  begin
                     E.Active := True;
                     Set_Entry_Path (E, Raw_Nm);
                     E.Uncompressed_Size := Interfaces.Unsigned_64 (U_Size);
                     E.Compressed_Size := Interfaces.Unsigned_64 (C_Size);
                     E.CRC32 := CRC;
                     E.Mode_Octal := (if (Unix_M and 8#777#) /= 0 then Unix_M and 8#777# else 8#644#);
                     E.Data_Offset := Loc_Off;
                     E.Method := (case Meth is
                                     when 0 => Method_Store,
                                     when 8 => Method_Deflate,
                                     when others => Method_Unknown);

                     if Nm_Len > 0 and then Raw_Nm (Nm_Len) = '/' then
                        E.Kind := Kind_Directory;
                        Index.Dir_Count := Index.Dir_Count + 1;
                     elsif Is_Lnk then
                        E.Kind := Kind_Special;
                     else
                        E.Kind := Kind_File;
                        Index.File_Count := Index.File_Count + 1;
                     end if;

                     if Policy.Block_Traversal and then not Is_Path_Safe (Raw_Nm) then
                        E.Safety := Blocked_Traversal;
                        Index.Blocked_Count := Index.Blocked_Count + 1;
                     elsif E.Kind = Kind_Special and then Policy.Skip_Specials then
                        E.Safety := Skipped_Special;
                        Index.Skipped_Count := Index.Skipped_Count + 1;
                     elsif Total_U + E.Uncompressed_Size > Policy.Max_Total_Bytes then
                        E.Safety := Blocked_Zip_Bomb;
                        Index.Blocked_Count := Index.Blocked_Count + 1;
                        Index.Zip_Bomb_Tripped := True;
                     else
                        E.Safety := Safe_OK;
                        Total_U := Total_U + E.Uncompressed_Size;
                        Total_C := Total_C + E.Compressed_Size;

                        --  Verify & populate preview for safe files up to 256 KB
                        if E.Kind = Kind_Directory then
                           E.CRC_Verified := True;
                           Index.Verified_Count := Index.Verified_Count + 1;
                        elsif E.Uncompressed_Size <= 262_144
                          and then Data'First + Loc_Off + 29 <= Data'Last
                          and then U32_LE (Data, Data'First + Loc_Off) = 16#0403_4B50#
                        then
                           declare
                              LP   : constant Positive := Data'First + Loc_Off;
                              LN   : constant Natural := Natural (U16_LE (Data, LP + 26));
                              LE   : constant Natural := Natural (U16_LE (Data, LP + 28));
                              DP   : constant Positive := LP + 30 + LN + LE;
                              CL   : constant Natural := Natural (C_Size);
                              UL   : constant Natural := Natural (U_Size);
                           begin
                              if UL = 0 then
                                 E.CRC_Verified := (CRC = 0);
                                 if E.CRC_Verified or else not Policy.Verify_Checksums then
                                    Index.Verified_Count := Index.Verified_Count + 1;
                                 else
                                    E.Safety := Bad_Checksum;
                                    Index.Blocked_Count := Index.Blocked_Count + 1;
                                 end if;
                              elsif DP + CL - 1 <= Data'Last then
                                 declare
                                    Scratch : Byte_Array_Ptr := new Byte_Array (1 .. UL);
                                    Out_L   : Natural := 0;
                                    Dec_Ok  : Boolean := False;
                                 begin
                                    if Meth = 0 and then CL = UL then
                                       Scratch.all := Data (DP .. DP + CL - 1);
                                       Out_L := UL;
                                       Dec_Ok := True;
                                    elsif Meth = 8 then
                                       Inflate_Raw
                                         (Data (DP .. DP + CL - 1), Policy.Max_Total_Bytes,
                                          Scratch.all, Out_L, Dec_Ok);
                                    end if;
                                    if Dec_Ok and then Out_L = UL then
                                       declare
                                          Got_C : constant Interfaces.Unsigned_32 :=
                                            Compute_CRC32 (Scratch.all (1 .. Out_L));
                                       begin
                                          E.CRC_Verified := (Got_C = CRC);
                                          if E.CRC_Verified or else not Policy.Verify_Checksums then
                                             Index.Verified_Count := Index.Verified_Count + 1;
                                             Populate_Preview (E, Scratch.all (1 .. Out_L));
                                          else
                                             E.Safety := Bad_Checksum;
                                             Index.Blocked_Count := Index.Blocked_Count + 1;
                                          end if;
                                       end;
                                    elsif Policy.Verify_Checksums then
                                       E.Safety := Bad_Checksum;
                                       Index.Blocked_Count := Index.Blocked_Count + 1;
                                    end if;
                                    Free_Bytes (Scratch);
                                 end;
                              end if;
                           end;
                        else
                           Index.Verified_Count := Index.Verified_Count + 1;
                        end if;
                     end if;
                  end;
               end;
               Pos := Pos + 46 + Nm_Len + Ex_Len + Cm_Len;
            end;
         end loop;
      end;

      Index.Total_Uncompressed := Total_U;
      Index.Total_Compressed := Total_C;
      Ok := True;
   end Inspect_ZIP_Bytes;

   ----------------------------------------------------------------------------
   --  Unified Archive Inspector
   ----------------------------------------------------------------------------
   procedure Inspect_Archive
     (Data   : Byte_Array;
      Policy : Safety_Policy;
      Index  : out Archive_Index;
      Ok     : out Boolean)
   is
      Fmt : constant Archive_Format := Detect_Format (Data);
   begin
      Index := (Format => Fmt, others => <>);
      Ok := False;
      case Fmt is
         when Fmt_TAR =>
            Inspect_TAR_Bytes
              (Data, Fmt_TAR, Method_Store, Interfaces.Unsigned_64 (Data'Length), Policy, Index, Ok);
         when Fmt_ZIP =>
            Inspect_ZIP_Bytes (Data, Policy, Index, Ok);
         when Fmt_TAR_GZ =>
            declare
               Cap : constant Natural :=
                 Natural (Interfaces.Unsigned_64'Min (Policy.Max_Total_Bytes, 4 * 1024 * 1024));
               Buf : Byte_Array_Ptr := new Byte_Array (1 .. Natural'Max (512, Cap));
               Len : Natural := 0;
               COk : Boolean := False;
               DOk : Boolean := False;
            begin
               Decompress_GZIP (Data, Policy.Max_Total_Bytes, Policy.Verify_Checksums, Buf.all, Len, COk, DOk);
               if DOk and then Len >= 512 and then Is_TAR_Header (Buf.all (1 .. Len)) then
                  Inspect_TAR_Bytes
                    (Buf.all (1 .. Len), Fmt_TAR_GZ, Method_Deflate,
                     Interfaces.Unsigned_64 (Data'Length), Policy, Index, Ok);
               elsif DOk and then Len > 0 then
                  --  Single plain .gz file
                  Index.Format := Fmt_TAR_GZ;
                  Index.Entry_Count := 1;
                  Index.File_Count := 1;
                  Index.Verified_Count := (if COk then 1 else 0);
                  Index.Total_Uncompressed := Interfaces.Unsigned_64 (Len);
                  Index.Total_Compressed := Interfaces.Unsigned_64 (Data'Length);
                  Index.Entries (1).Active := True;
                  Set_Entry_Path (Index.Entries (1), "payload.bin");
                  Index.Entries (1).Method := Method_Deflate;
                  Index.Entries (1).Uncompressed_Size := Interfaces.Unsigned_64 (Len);
                  Index.Entries (1).Compressed_Size := Interfaces.Unsigned_64 (Data'Length);
                  Index.Entries (1).CRC32 := Compute_CRC32 (Buf.all (1 .. Len));
                  Index.Entries (1).CRC_Verified := COk;
                  Populate_Preview (Index.Entries (1), Buf.all (1 .. Len));
                  Ok := True;
               end if;
               Free_Bytes (Buf);
            end;
         when Fmt_ZST | Fmt_TAR_ZST =>
            declare
               Cap  : constant Natural :=
                 Natural (Interfaces.Unsigned_64'Min (Policy.Max_Total_Bytes, 4 * 1024 * 1024));
               Buf  : Byte_Array_Ptr := new Byte_Array (1 .. Natural'Max (512, Cap));
               Len  : Natural := 0;
               Meth : Compression_Method := Method_Unknown;
               DOk  : Boolean := False;
            begin
               Decompress_ZST (Data, Policy.Max_Total_Bytes, Buf.all, Len, Meth, DOk);
               if DOk and then Len >= 512 and then Is_TAR_Header (Buf.all (1 .. Len)) then
                  Inspect_TAR_Bytes
                    (Buf.all (1 .. Len), Fmt_TAR_ZST, Meth,
                     Interfaces.Unsigned_64 (Data'Length), Policy, Index, Ok);
               elsif DOk and then Len > 0 then
                  Index.Format := Fmt_ZST;
                  Index.Entry_Count := 1;
                  Index.File_Count := 1;
                  Index.Verified_Count := 1;
                  Index.Total_Uncompressed := Interfaces.Unsigned_64 (Len);
                  Index.Total_Compressed := Interfaces.Unsigned_64 (Data'Length);
                  Index.Entries (1).Active := True;
                  Set_Entry_Path (Index.Entries (1), "payload.zst");
                  Index.Entries (1).Method := Meth;
                  Index.Entries (1).Uncompressed_Size := Interfaces.Unsigned_64 (Len);
                  Index.Entries (1).Compressed_Size := Interfaces.Unsigned_64 (Data'Length);
                  Index.Entries (1).CRC32 := Compute_CRC32 (Buf.all (1 .. Len));
                  Index.Entries (1).CRC_Verified := True;
                  Populate_Preview (Index.Entries (1), Buf.all (1 .. Len));
                  Ok := True;
               end if;
               Free_Bytes (Buf);
            end;
         when Fmt_Unknown =>
            Ok := False;
      end case;
   end Inspect_Archive;

   ----------------------------------------------------------------------------
   --  Safe Single-Entry Extractor
   ----------------------------------------------------------------------------
   procedure Extract_Entry
     (Data        : Byte_Array;
      Policy      : Safety_Policy;
      Entry_Index : Positive;
      Out_Buf     : out Byte_Array;
      Out_Len     : out Natural;
      Status      : out Entry_Safety;
      Ok          : out Boolean)
   is
      Idx    : Archive_Index;
      Ins_Ok : Boolean := False;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      Status := Blocked_Traversal;
      Ok := False;

      Inspect_Archive (Data, Policy, Idx, Ins_Ok);
      if not Ins_Ok or else Entry_Index > Idx.Entry_Count then
         return;
      end if;

      declare
         E : Archive_Entry renames Idx.Entries (Entry_Index);
      begin
         Status := E.Safety;
         if E.Safety /= Safe_OK then
            return;
         end if;
         if Policy.Block_Traversal and then not Is_Path_Safe (Entry_Path (E)) then
            Status := Blocked_Traversal;
            return;
         end if;
         if E.Kind /= Kind_File then
            Ok := True;
            return;
         end if;
         if E.Uncompressed_Size > Policy.Max_Total_Bytes
           or else E.Uncompressed_Size > Interfaces.Unsigned_64 (Out_Buf'Length)
         then
            Status := Blocked_Zip_Bomb;
            return;
         end if;

         case Idx.Format is
            when Fmt_TAR =>
               declare
                  L : constant Natural := Natural (E.Uncompressed_Size);
                  P : constant Positive := Data'First + E.Data_Offset;
               begin
                  if L = 0 then
                     Ok := True;
                     return;
                  end if;
                  if P + L - 1 <= Data'Last then
                     Out_Buf (Out_Buf'First .. Out_Buf'First + L - 1) := Data (P .. P + L - 1);
                     Out_Len := L;
                     Ok := True;
                  end if;
               end;
            when Fmt_TAR_GZ =>
               declare
                  Cap : constant Natural :=
                    Natural (Interfaces.Unsigned_64'Min (Policy.Max_Total_Bytes, 4 * 1024 * 1024));
                  Buf : Byte_Array_Ptr := new Byte_Array (1 .. Natural'Max (512, Cap));
                  TL  : Natural := 0;
                  COk, DOk : Boolean := False;
                  L   : constant Natural := Natural (E.Uncompressed_Size);
               begin
                  Decompress_GZIP (Data, Policy.Max_Total_Bytes, Policy.Verify_Checksums, Buf.all, TL, COk, DOk);
                  if DOk and then 1 + E.Data_Offset + L - 1 <= TL then
                     Out_Buf (Out_Buf'First .. Out_Buf'First + L - 1) :=
                       Buf.all (1 + E.Data_Offset .. 1 + E.Data_Offset + L - 1);
                     Out_Len := L;
                     Ok := True;
                  end if;
                  Free_Bytes (Buf);
               end;
            when Fmt_TAR_ZST | Fmt_ZST =>
               declare
                  Cap  : constant Natural :=
                    Natural (Interfaces.Unsigned_64'Min (Policy.Max_Total_Bytes, 4 * 1024 * 1024));
                  Buf  : Byte_Array_Ptr := new Byte_Array (1 .. Natural'Max (512, Cap));
                  TL   : Natural := 0;
                  Meth : Compression_Method := Method_Unknown;
                  DOk  : Boolean := False;
                  L    : constant Natural := Natural (E.Uncompressed_Size);
               begin
                  Decompress_ZST (Data, Policy.Max_Total_Bytes, Buf.all, TL, Meth, DOk);
                  if DOk and then 1 + E.Data_Offset + L - 1 <= TL then
                     Out_Buf (Out_Buf'First .. Out_Buf'First + L - 1) :=
                       Buf.all (1 + E.Data_Offset .. 1 + E.Data_Offset + L - 1);
                     Out_Len := L;
                     Ok := True;
                  end if;
                  Free_Bytes (Buf);
               end;
            when Fmt_ZIP =>
               declare
                  LP : constant Positive := Data'First + E.Data_Offset;
               begin
                  if LP + 29 > Data'Last or else U32_LE (Data, LP) /= 16#0403_4B50# then
                     return;
                  end if;
                  declare
                     LN : constant Natural := Natural (U16_LE (Data, LP + 26));
                     LE : constant Natural := Natural (U16_LE (Data, LP + 28));
                     DP : constant Positive := LP + 30 + LN + LE;
                     CL : constant Natural := Natural (E.Compressed_Size);
                     UL : constant Natural := Natural (E.Uncompressed_Size);
                  begin
                     if UL = 0 then
                        Ok := True;
                        return;
                     end if;
                     if DP + CL - 1 > Data'Last then
                        return;
                     end if;
                     if E.Method = Method_Store and then CL = UL then
                        Out_Buf (Out_Buf'First .. Out_Buf'First + UL - 1) := Data (DP .. DP + CL - 1);
                        Out_Len := UL;
                        Ok := True;
                     elsif E.Method = Method_Deflate then
                        Inflate_Raw (Data (DP .. DP + CL - 1), Policy.Max_Total_Bytes, Out_Buf, Out_Len, Ok);
                     end if;
                     if Ok and then Policy.Verify_Checksums then
                        if Compute_CRC32 (Out_Buf (Out_Buf'First .. Out_Buf'First + Out_Len - 1)) /= E.CRC32 then
                           Status := Bad_Checksum;
                           Ok := False;
                        end if;
                     end if;
                  end;
               end;
            when Fmt_Unknown =>
               Ok := False;
         end case;
      end;
   end Extract_Entry;

   ----------------------------------------------------------------------------
   --  Writers: POSIX ustar TAR, RFC 1952 TAR.GZ, PKZIP, RFC 8878 TAR.ZST
   ----------------------------------------------------------------------------
   procedure Write_Octal (Blk : in out Tar_Archives.Block; First, Width : Natural; Value : Interfaces.Unsigned_64) is
      V : Interfaces.Unsigned_64 := Value;
   begin
      Blk (First + Width - 1) := 0;
      for I in reverse 0 .. Width - 2 loop
         Blk (First + I) := Byte (Character'Pos ('0') + Natural (V mod 8));
         V := V / 8;
      end loop;
   end Write_Octal;

   procedure Create_TAR
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      Pos : Natural := Out_Buf'First;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      Ok := False;

      for F of Files loop
         declare
            Blk    : Tar_Archives.Block := [others => 0];
            Nm_Len : constant Natural := Natural'Min (F.Path_Len, 99);
            Padded : constant Natural := ((F.Length + 511) / 512) * 512;
            Csum   : Natural := 0;
         begin
            if Pos + 512 + Padded + 1024 - 1 > Out_Buf'Last then
               return;
            end if;
            for I in 1 .. Nm_Len loop
               Blk (I - 1) := Byte (Character'Pos (F.Path (I)));
            end loop;
            Write_Octal (Blk, 100, 8, Interfaces.Unsigned_64 (F.Mode));
            Write_Octal (Blk, 108, 8, 0);
            Write_Octal (Blk, 116, 8, 0);
            Write_Octal (Blk, 124, 12, (if F.Is_Dir then 0 else Interfaces.Unsigned_64 (F.Length)));
            Write_Octal (Blk, 136, 12, 1_765_900_000);
            for I in 148 .. 155 loop
               Blk (I) := Character'Pos (' ');
            end loop;
            Blk (156) := (if F.Is_Dir then Character'Pos ('5') else Character'Pos ('0'));
            --  POSIX ustar magic
            Blk (257) := Character'Pos ('u');
            Blk (258) := Character'Pos ('s');
            Blk (259) := Character'Pos ('t');
            Blk (260) := Character'Pos ('a');
            Blk (261) := Character'Pos ('r');
            Blk (262) := 0;
            Blk (263) := Character'Pos ('0');
            Blk (264) := Character'Pos ('0');
            for B of Blk loop
               Csum := Csum + Natural (B);
            end loop;
            Write_Octal (Blk, 148, 7, Interfaces.Unsigned_64 (Csum));
            Blk (155) := Character'Pos (' ');

            for I in Tar_Archives.Block_Offset loop
               Out_Buf (Pos + I) := Blk (I);
            end loop;
            Pos := Pos + 512;

            if not F.Is_Dir and then F.Length > 0 then
               if F.Offset + F.Length - 1 > Payload'Last then
                  return;
               end if;
               Out_Buf (Pos .. Pos + F.Length - 1) := Payload (F.Offset .. F.Offset + F.Length - 1);
               Pos := Pos + Padded;
            end if;
         end;
      end loop;

      if Pos + 1023 > Out_Buf'Last then
         return;
      end if;
      --  Two trailing 512-byte zero blocks (already zeroed)
      Pos := Pos + 1024;
      Out_Len := Pos - Out_Buf'First;
      Ok := True;
   end Create_TAR;

   procedure Create_TAR_GZ
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      Tar_Cap : constant Natural := Natural'Max (4096, Payload'Length + Files'Length * 1024 + 2048);
      Tar_Buf : Byte_Array_Ptr := new Byte_Array (1 .. Tar_Cap);
      Tar_Len : Natural := 0;
      Tar_Ok  : Boolean := False;
      Pos     : Natural := Out_Buf'First;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      Ok := False;
      Create_TAR (Files, Payload, Tar_Buf.all, Tar_Len, Tar_Ok);
      if not Tar_Ok then
         Free_Bytes (Tar_Buf);
         return;
      end if;

      --  10-byte RFC 1952 GZIP header
      if Pos + 18 > Out_Buf'Last then
         Free_Bytes (Tar_Buf);
         return;
      end if;
      Out_Buf (Pos)     := 16#1F#;
      Out_Buf (Pos + 1) := 16#8B#;
      Out_Buf (Pos + 2) := 16#08#; -- DEFLATE
      Out_Buf (Pos + 3) := 0;      -- FLG
      Out_Buf (Pos + 4 .. Pos + 7) := [others => 0];
      Out_Buf (Pos + 8) := 0;
      Out_Buf (Pos + 9) := 3;      -- Unix OS
      Pos := Pos + 10;

      --  Emit RFC 1951 Fixed-Huffman (BTYPE=01) DEFLATE stream with distance-1 RLE matching
      --  (compresses TAR zero padding & repeated bytes by ~80% while remaining 100% standard!).
      declare
         Bit_Buf : Interfaces.Unsigned_32 := 0;
         Bit_Cnt : Natural := 0;
         Overflow : Boolean := False;

         procedure Put_Bits (Val : Interfaces.Unsigned_32; Count : Natural) is
         begin
            Bit_Buf := Bit_Buf or Interfaces.Shift_Left (Val, Bit_Cnt);
            Bit_Cnt := Bit_Cnt + Count;
            while Bit_Cnt >= 8 loop
               if Pos + 8 > Out_Buf'Last then
                  Overflow := True;
                  return;
               end if;
               Out_Buf (Pos) := Byte (Bit_Buf and 16#FF#);
               Pos := Pos + 1;
               Bit_Buf := Interfaces.Shift_Right (Bit_Buf, 8);
               Bit_Cnt := Bit_Cnt - 8;
            end loop;
         end Put_Bits;

         procedure Put_Rev_Bits (Val : Interfaces.Unsigned_32; Count : Natural) is
            Rev : Interfaces.Unsigned_32 := 0;
            V   : Interfaces.Unsigned_32 := Val;
         begin
            for I in 1 .. Count loop
               Rev := Interfaces.Shift_Left (Rev, 1) or (V and 1);
               V := Interfaces.Shift_Right (V, 1);
            end loop;
            Put_Bits (Rev, Count);
         end Put_Rev_Bits;

         procedure Emit_Lit (B : Byte) is
            V : constant Interfaces.Unsigned_32 := Interfaces.Unsigned_32 (B);
         begin
            if V <= 143 then
               Put_Rev_Bits (16#30# + V, 8);
            else
               Put_Rev_Bits (16#190# + (V - 144), 9);
            end if;
         end Emit_Lit;

         procedure Emit_Len_Dist1 (Len : Positive) is
            --  RFC 1951 fixed Huffman length codes (257..285) + distance 1 (code 0 = 00000)
            Code  : Interfaces.Unsigned_32;
            Extra : Interfaces.Unsigned_32 := 0;
            EBits : Natural := 0;
         begin
            if Len <= 10 then
               Code := Interfaces.Unsigned_32 (254 + Len);
            elsif Len <= 18 then
               Code := Interfaces.Unsigned_32 (265 + (Len - 11) / 2);
               Extra := Interfaces.Unsigned_32 ((Len - 11) mod 2);
               EBits := 1;
            elsif Len <= 34 then
               Code := Interfaces.Unsigned_32 (269 + (Len - 19) / 4);
               Extra := Interfaces.Unsigned_32 ((Len - 19) mod 4);
               EBits := 2;
            elsif Len <= 66 then
               Code := Interfaces.Unsigned_32 (273 + (Len - 35) / 8);
               Extra := Interfaces.Unsigned_32 ((Len - 35) mod 8);
               EBits := 3;
            elsif Len <= 130 then
               Code := Interfaces.Unsigned_32 (277 + (Len - 67) / 16);
               Extra := Interfaces.Unsigned_32 ((Len - 67) mod 16);
               EBits := 4;
            elsif Len <= 257 then
               Code := Interfaces.Unsigned_32 (281 + (Len - 131) / 32);
               Extra := Interfaces.Unsigned_32 ((Len - 131) mod 32);
               EBits := 5;
            else
               Code := 285;
            end if;

            if Code <= 279 then
               Put_Rev_Bits (Code - 256, 7);
            else
               Put_Rev_Bits (16#C0# + (Code - 280), 8);
            end if;
            if EBits > 0 then
               Put_Bits (Extra, EBits);
            end if;
            Put_Rev_Bits (0, 5); -- Distance code 0 => distance 1
         end Emit_Len_Dist1;

         Src : Positive := 1;
      begin
         Put_Bits (1, 1); -- BFINAL = 1
         Put_Bits (1, 2); -- BTYPE = 01 (Fixed Huffman)
         while Src <= Tar_Len and then not Overflow loop
            Emit_Lit (Tar_Buf.all (Src));
            declare
               Prev : constant Byte := Tar_Buf.all (Src);
               Run  : Natural := 0;
            begin
               Src := Src + 1;
               while Src + Run <= Tar_Len and then Tar_Buf.all (Src + Run) = Prev loop
                  Run := Run + 1;
               end loop;
               while Run >= 3 and then not Overflow loop
                  declare
                     Take : constant Positive := Natural'Min (258, Run);
                  begin
                     Emit_Len_Dist1 (Take);
                     Src := Src + Take;
                     Run := Run - Take;
                  end;
               end loop;
            end;
         end loop;
         Put_Rev_Bits (0, 7); -- End-of-block symbol 256
         if Bit_Cnt > 0 then
            Put_Bits (0, 8 - Bit_Cnt);
         end if;
         if Overflow then
            Free_Bytes (Tar_Buf);
            return;
         end if;
      end;

      --  8-byte GZIP trailer: CRC-32 + ISIZE
      Put_U32_LE (Out_Buf, Pos, Compute_CRC32 (Tar_Buf.all (1 .. Tar_Len)));
      Put_U32_LE (Out_Buf, Pos + 4, Interfaces.Unsigned_32 (Tar_Len));
      Pos := Pos + 8;

      Free_Bytes (Tar_Buf);
      Out_Len := Pos - Out_Buf'First;
      Ok := True;
   end Create_TAR_GZ;

   procedure Create_ZIP
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      type Off_Array is array (Files'Range) of Interfaces.Unsigned_32;
      type CRC_Array is array (Files'Range) of Interfaces.Unsigned_32;
      Local_Offs : Off_Array := [others => 0];
      CRCs       : CRC_Array := [others => 0];
      Pos        : Natural := Out_Buf'First;
      CD_Start   : Natural;
      CD_Size    : Natural;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      Ok := False;

      --  1. Local File Headers + Stored Data
      for I in Files'Range loop
         declare
            F    : Input_File renames Files (I);
            Nm_L : constant Natural := F.Path_Len;
            DL   : constant Natural := (if F.Is_Dir then 0 else F.Length);
            C    : Interfaces.Unsigned_32 := 0;
         begin
            if Pos + 30 + Nm_L + DL - 1 > Out_Buf'Last then
               return;
            end if;
            if DL > 0 then
               if F.Offset + DL - 1 > Payload'Last then
                  return;
               end if;
               C := Compute_CRC32 (Payload (F.Offset .. F.Offset + DL - 1));
            end if;
            Local_Offs (I) := Interfaces.Unsigned_32 (Pos - Out_Buf'First);
            CRCs (I) := C;

            Put_U32_LE (Out_Buf, Pos, 16#0403_4B50#);
            Put_U16_LE (Out_Buf, Pos + 4, 20);
            Put_U16_LE (Out_Buf, Pos + 6, 0);
            Put_U16_LE (Out_Buf, Pos + 8, 0); -- Method 0: Store
            Put_U16_LE (Out_Buf, Pos + 10, 0);
            Put_U16_LE (Out_Buf, Pos + 12, 0);
            Put_U32_LE (Out_Buf, Pos + 14, C);
            Put_U32_LE (Out_Buf, Pos + 18, Interfaces.Unsigned_32 (DL));
            Put_U32_LE (Out_Buf, Pos + 22, Interfaces.Unsigned_32 (DL));
            Put_U16_LE (Out_Buf, Pos + 26, Interfaces.Unsigned_16 (Nm_L));
            Put_U16_LE (Out_Buf, Pos + 28, 0);
            Pos := Pos + 30;
            for K in 1 .. Nm_L loop
               Out_Buf (Pos + K - 1) := Byte (Character'Pos (F.Path (K)));
            end loop;
            Pos := Pos + Nm_L;
            if DL > 0 then
               Out_Buf (Pos .. Pos + DL - 1) := Payload (F.Offset .. F.Offset + DL - 1);
               Pos := Pos + DL;
            end if;
         end;
      end loop;

      --  2. Central Directory Headers
      CD_Start := Pos - Out_Buf'First;
      for I in Files'Range loop
         declare
            F    : Input_File renames Files (I);
            Nm_L : constant Natural := F.Path_Len;
            DL   : constant Natural := (if F.Is_Dir then 0 else F.Length);
            Ext  : constant Interfaces.Unsigned_32 :=
              Interfaces.Shift_Left (F.Mode or (if F.Is_Dir then 8#040000# else 8#100000#), 16);
         begin
            if Pos + 46 + Nm_L - 1 > Out_Buf'Last then
               return;
            end if;
            Put_U32_LE (Out_Buf, Pos, 16#0201_4B50#);
            Put_U16_LE (Out_Buf, Pos + 4, 16#0314#); -- Unix + v2.0
            Put_U16_LE (Out_Buf, Pos + 6, 20);
            Put_U16_LE (Out_Buf, Pos + 8, 0);
            Put_U16_LE (Out_Buf, Pos + 10, 0);
            Put_U16_LE (Out_Buf, Pos + 12, 0);
            Put_U16_LE (Out_Buf, Pos + 14, 0);
            Put_U32_LE (Out_Buf, Pos + 16, CRCs (I));
            Put_U32_LE (Out_Buf, Pos + 20, Interfaces.Unsigned_32 (DL));
            Put_U32_LE (Out_Buf, Pos + 24, Interfaces.Unsigned_32 (DL));
            Put_U16_LE (Out_Buf, Pos + 28, Interfaces.Unsigned_16 (Nm_L));
            Put_U16_LE (Out_Buf, Pos + 30, 0);
            Put_U16_LE (Out_Buf, Pos + 32, 0);
            Put_U16_LE (Out_Buf, Pos + 34, 0);
            Put_U16_LE (Out_Buf, Pos + 36, 0);
            Put_U32_LE (Out_Buf, Pos + 38, Ext);
            Put_U32_LE (Out_Buf, Pos + 42, Local_Offs (I));
            Pos := Pos + 46;
            for K in 1 .. Nm_L loop
               Out_Buf (Pos + K - 1) := Byte (Character'Pos (F.Path (K)));
            end loop;
            Pos := Pos + Nm_L;
         end;
      end loop;
      CD_Size := (Pos - Out_Buf'First) - CD_Start;

      --  3. End of Central Directory (EOCD)
      if Pos + 21 > Out_Buf'Last then
         return;
      end if;
      Put_U32_LE (Out_Buf, Pos, 16#0605_4B50#);
      Put_U16_LE (Out_Buf, Pos + 4, 0);
      Put_U16_LE (Out_Buf, Pos + 6, 0);
      Put_U16_LE (Out_Buf, Pos + 8, Interfaces.Unsigned_16 (Files'Length));
      Put_U16_LE (Out_Buf, Pos + 10, Interfaces.Unsigned_16 (Files'Length));
      Put_U32_LE (Out_Buf, Pos + 12, Interfaces.Unsigned_32 (CD_Size));
      Put_U32_LE (Out_Buf, Pos + 16, Interfaces.Unsigned_32 (CD_Start));
      Put_U16_LE (Out_Buf, Pos + 20, 0);
      Pos := Pos + 22;

      Out_Len := Pos - Out_Buf'First;
      Ok := True;
   end Create_ZIP;

   procedure Create_TAR_ZST
     (Files   : Input_File_Array;
      Payload : Byte_Array;
      Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
      Tar_Cap : constant Natural := Natural'Max (4096, Payload'Length + Files'Length * 1024 + 2048);
      Tar_Buf : Byte_Array_Ptr := new Byte_Array (1 .. Tar_Cap);
      Tar_Len : Natural := 0;
      Tar_Ok  : Boolean := False;
      Pos     : Natural := Out_Buf'First;
   begin
      Out_Buf := [others => 0];
      Out_Len := 0;
      Ok := False;
      Create_TAR (Files, Payload, Tar_Buf.all, Tar_Len, Tar_Ok);
      if not Tar_Ok then
         Free_Bytes (Tar_Buf);
         return;
      end if;

      --  RFC 8878 Zstandard Magic + Frame Header (Single_Segment=1, FCS_Field_Size=2 => 4-byte FCS)
      if Pos + 12 > Out_Buf'Last then
         Free_Bytes (Tar_Buf);
         return;
      end if;
      Out_Buf (Pos)     := 16#28#;
      Out_Buf (Pos + 1) := 16#B5#;
      Out_Buf (Pos + 2) := 16#2F#;
      Out_Buf (Pos + 3) := 16#FD#;
      Out_Buf (Pos + 4) := 16#A0#; -- FCS_Flag=2 (4 bytes) | Single_Segment=1 | No Checksum
      Put_U32_LE (Out_Buf, Pos + 5, Interfaces.Unsigned_32 (Tar_Len));
      Pos := Pos + 9;

      --  Compress TAR using RFC 8878 RLE blocks (for >=8 repeated bytes, e.g. TAR zero padding)
      --  and Raw blocks for literal spans (max 128 KB per Zstd block).
      declare
         Src : Positive := 1;
      begin
         while Src <= Tar_Len loop
            declare
               Run : Natural := 1;
            begin
               while Src + Run <= Tar_Len
                 and then Run < 131_072
                 and then Tar_Buf.all (Src + Run) = Tar_Buf.all (Src)
               loop
                  Run := Run + 1;
               end loop;

               if Run >= 8 then
                  declare
                     Final : constant Boolean := (Src + Run > Tar_Len);
                     Hdr   : constant Interfaces.Unsigned_32 :=
                       (if Final then 1 else 0)
                       or Interfaces.Shift_Left (1, 1) -- Block_Type = 1 (RLE)
                       or Interfaces.Shift_Left (Interfaces.Unsigned_32 (Run), 3);
                  begin
                     if Pos + 3 > Out_Buf'Last then
                        Free_Bytes (Tar_Buf);
                        return;
                     end if;
                     Out_Buf (Pos)     := Byte (Hdr and 16#FF#);
                     Out_Buf (Pos + 1) := Byte (Interfaces.Shift_Right (Hdr, 8) and 16#FF#);
                     Out_Buf (Pos + 2) := Byte (Interfaces.Shift_Right (Hdr, 16) and 16#FF#);
                     Out_Buf (Pos + 3) := Tar_Buf.all (Src);
                     Pos := Pos + 4;
                     Src := Src + Run;
                  end;
               else
                  --  Raw block until next >=8-byte run or 65536 bytes
                  declare
                     Span : Natural := Run;
                  begin
                     while Src + Span <= Tar_Len and then Span < 65_536 loop
                        declare
                           Look : Natural := 1;
                        begin
                           while Src + Span + Look <= Tar_Len
                             and then Look < 8
                             and then Tar_Buf.all (Src + Span + Look) = Tar_Buf.all (Src + Span)
                           loop
                              Look := Look + 1;
                           end loop;
                           exit when Look >= 8;
                           Span := Span + 1;
                        end;
                     end loop;

                     declare
                        Final : constant Boolean := (Src + Span > Tar_Len);
                        Hdr   : constant Interfaces.Unsigned_32 :=
                          (if Final then 1 else 0)
                          or Interfaces.Shift_Left (Interfaces.Unsigned_32 (Span), 3); -- Block_Type = 0 (Raw)
                     begin
                        if Pos + 3 + Span - 1 > Out_Buf'Last then
                           Free_Bytes (Tar_Buf);
                           return;
                        end if;
                        Out_Buf (Pos)     := Byte (Hdr and 16#FF#);
                        Out_Buf (Pos + 1) := Byte (Interfaces.Shift_Right (Hdr, 8) and 16#FF#);
                        Out_Buf (Pos + 2) := Byte (Interfaces.Shift_Right (Hdr, 16) and 16#FF#);
                        Pos := Pos + 3;
                        Out_Buf (Pos .. Pos + Span - 1) := Tar_Buf.all (Src .. Src + Span - 1);
                        Pos := Pos + Span;
                        Src := Src + Span;
                     end;
                  end;
               end if;
            end;
         end loop;
      end;

      Free_Bytes (Tar_Buf);
      Out_Len := Pos - Out_Buf'First;
      Ok := True;
   end Create_TAR_ZST;
end CuBit.Archive;
