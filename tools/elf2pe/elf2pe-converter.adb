------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body ELF2PE.Converter with SPARK_Mode is

   --  ELF constants
   ET_DYN             : constant Unsigned_16 := 3;
   EM_X86_64          : constant Unsigned_16 := 62;
   EM_AARCH64         : constant Unsigned_16 := 183;
   PT_LOAD            : constant Unsigned_32 := 1;
   PF_X               : constant Unsigned_32 := 1;
   PF_W               : constant Unsigned_32 := 2;
   SHT_RELA           : constant Unsigned_32 := 4;
   R_X86_64_NONE      : constant Unsigned_32 := 0;
   R_X86_64_REL       : constant Unsigned_32 := 8;
   R_AARCH64_NONE     : constant Unsigned_32 := 0;
   R_AARCH64_RELATIVE : constant Unsigned_32 := 1027;

   --  PE32+ constants
   PE_Header_Offset           : constant := 16#40#;
   COFF_Header_Size           : constant := 20;
   Optional_Header_Size       : constant := 240;
   Section_Header_Size        : constant := 40;
   IMAGE_FILE_MACHINE_AMD64   : constant Unsigned_16 := 16#8664#;
   IMAGE_FILE_MACHINE_ARM64   : constant Unsigned_16 := 16#AA64#;
   IMAGE_FILE_EXECUTABLE      : constant Unsigned_16 := 16#0002#;
   IMAGE_FILE_LARGE_ADDR      : constant Unsigned_16 := 16#0020#;
   PE32_PLUS_MAGIC            : constant Unsigned_16 := 16#020B#;
   SUBSYSTEM_EFI_APPLICATION  : constant Unsigned_16 := 10;
   DLL_DYNAMIC_BASE           : constant Unsigned_16 := 16#0040#;
   DLL_NX_COMPAT              : constant Unsigned_16 := 16#0100#;
   IMAGE_REL_BASED_DIR64      : constant Unsigned_16 := 16#A000#;

   SCN_CNT_CODE        : constant Unsigned_32 := 16#0000_0020#;
   SCN_CNT_INIT_DATA   : constant Unsigned_32 := 16#0000_0040#;
   SCN_MEM_DISCARDABLE : constant Unsigned_32 := 16#0200_0000#;
   SCN_MEM_EXECUTE     : constant Unsigned_32 := 16#2000_0000#;
   SCN_MEM_READ        : constant Unsigned_32 := 16#4000_0000#;
   SCN_MEM_WRITE       : constant Unsigned_32 := 16#8000_0000#;

   subtype Bounded_Size is Natural range 0 .. Max_PE_Bytes;

   type Load_Segment is record
      VAddr    : Bounded_Size := 0;
      Offset   : Bounded_Size := 0;
      FileSz   : Bounded_Size := 0;
      MemSz    : Bounded_Size := 0;
      Flags    : Unsigned_32  := 0;
      Raw_Pos  : Bounded_Size := 0;
      Raw_Size : Bounded_Size := 0;
   end record;

   subtype Segment_Index is Positive range 1 .. Max_Load_Segments;
   type Segment_Array is array (Segment_Index) of Load_Segment;

   type Reloc_Entry is record
      Offset : Bounded_Size := 0;
      Addend : Unsigned_64  := 0;
   end record;

   subtype Reloc_Index is Positive range 1 .. Max_Relocations;
   type Reloc_Array is array (Reloc_Index) of Reloc_Entry;

   function Segments_Valid
     (Segments : Segment_Array; Count : Natural; In_Len, Out_Len : Bounded_Size) return Boolean
   is
     (Count <= Max_Load_Segments
      and then (for all S in 1 .. Count =>
                  Segments (S).FileSz <= In_Len
                  and then Segments (S).Offset <= In_Len - Segments (S).FileSz
                  and then Segments (S).Raw_Pos <= Out_Len
                  and then Segments (S).FileSz <= Out_Len - Segments (S).Raw_Pos))
   with Ghost;

   function Read_16 (Data : Byte_Array; Pos : Natural) return Unsigned_16
   with Pre => Data'First = 0 and then Data'Length <= Max_PE_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 2 is
   begin
      return Unsigned_16 (Data (Pos))
        or Shift_Left (Unsigned_16 (Data (Pos + 1)), 8);
   end Read_16;

   function Read_32 (Data : Byte_Array; Pos : Natural) return Unsigned_32
   with Pre => Data'First = 0 and then Data'Length <= Max_PE_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 4 is
   begin
      return Unsigned_32 (Data (Pos))
        or Shift_Left (Unsigned_32 (Data (Pos + 1)), 8)
        or Shift_Left (Unsigned_32 (Data (Pos + 2)), 16)
        or Shift_Left (Unsigned_32 (Data (Pos + 3)), 24);
   end Read_32;

   function Read_64 (Data : Byte_Array; Pos : Natural) return Unsigned_64
   with Pre => Data'First = 0 and then Data'Length <= Max_PE_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 8 is
      Lo : constant Unsigned_64 := Unsigned_64 (Read_32 (Data, Pos));
      Hi : constant Unsigned_64 := Unsigned_64 (Read_32 (Data, Pos + 4));
   begin
      return Lo or Shift_Left (Hi, 32);
   end Read_64;

   procedure Write_16 (Data : in out Byte_Array; Pos : Natural; Value : Unsigned_16)
   with Pre => Data'First = 0 and then Data'Length <= Max_PE_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 2 is
   begin
      Data (Pos)     := Byte (Value and 16#FF#);
      Data (Pos + 1) := Byte (Shift_Right (Value, 8) and 16#FF#);
   end Write_16;

   procedure Write_32 (Data : in out Byte_Array; Pos : Natural; Value : Unsigned_32)
   with Pre => Data'First = 0 and then Data'Length <= Max_PE_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 4 is
   begin
      Data (Pos)     := Byte (Value and 16#FF#);
      Data (Pos + 1) := Byte (Shift_Right (Value, 8) and 16#FF#);
      Data (Pos + 2) := Byte (Shift_Right (Value, 16) and 16#FF#);
      Data (Pos + 3) := Byte (Shift_Right (Value, 24) and 16#FF#);
   end Write_32;

   procedure Write_64 (Data : in out Byte_Array; Pos : Natural; Value : Unsigned_64)
   with Pre => Data'First = 0 and then Data'Length <= Max_PE_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 8 is
   begin
      Write_32 (Data, Pos, Unsigned_32 (Value and 16#FFFF_FFFF#));
      Write_32 (Data, Pos + 4, Unsigned_32 (Shift_Right (Value, 32) and 16#FFFF_FFFF#));
   end Write_64;

   function Align_Page (V : Bounded_Size) return Natural
   with Post => Align_Page'Result >= V
                and then Align_Page'Result mod Page_Size = 0
                and then Align_Page'Result <= Max_PE_Bytes + Page_Size
   is
      Rem_Val : constant Natural := V mod Page_Size;
   begin
      if Rem_Val = 0 then
         return V;
      else
         return V + (Page_Size - Rem_Val);
      end if;
   end Align_Page;

   function Page_Of (Offset : Bounded_Size) return Bounded_Size is
     ((Offset / Page_Size) * Page_Size);

   procedure Write_Name (Data : in out Byte_Array; Pos : Natural; Name : String)
   with Pre => Data'First = 0 and then Data'Length <= Max_PE_Bytes
               and then Pos <= Data'Length and then Data'Length - Pos >= 8
               and then Name'Length <= 8 is
   begin
      for I in 0 .. 7 loop
         if I < Name'Length then
            Data (Pos + I) := Byte (Character'Pos (Name (Name'First + I)));
         else
            Data (Pos + I) := 0;
         end if;
      end loop;
   end Write_Name;

   procedure Sort_Relocs (Relocs : in out Reloc_Array; Count : Natural)
   with Pre => Count <= Max_Relocations is
   begin
      if Count <= 1 then
         return;
      end if;
      for I in 2 .. Count loop
         declare
            Key : constant Reloc_Entry := Relocs (I);
            J   : Positive := I;
         begin
            while J > 1 and then Relocs (J - 1).Offset > Key.Offset loop
               pragma Loop_Invariant (J in 1 .. I);
               pragma Loop_Variant (Decreases => J);
               Relocs (J) := Relocs (J - 1);
               J := J - 1;
            end loop;
            Relocs (J) := Key;
         end;
      end loop;
   end Sort_Relocs;

   procedure Parse_Segments
     (Input       : Byte_Array;
      Entry_Addr  : Bounded_Size;
      Ph_Off      : Bounded_Size;
      Ph_Ent_Size : Positive;
      Ph_Num      : Positive;
      Segments    : out Segment_Array;
      Seg_Count   : out Natural;
      Next_Raw    : out Bounded_Size;
      Max_VEnd    : out Bounded_Size;
      Base_Code   : out Unsigned_32;
      Size_Code   : out Unsigned_32;
      Size_Init   : out Unsigned_32;
      Result      : out Status)
   with Pre  => Input'First = 0 and then Input'Length <= Max_ELF_Bytes
                and then Ph_Num in 1 .. 64 and then Ph_Ent_Size in 56 .. 65535
                and then Ph_Off <= Input'Length
                and then Ph_Num * Ph_Ent_Size <= Input'Length - Ph_Off,
        Post => Seg_Count <= Max_Load_Segments
                and then Next_Raw >= Page_Size
                and then Max_VEnd >= Page_Size
                and then (if Result = Success then
                            Seg_Count in 1 .. Max_Load_Segments
                            and then Segments_Valid (Segments, Seg_Count, Input'Length, Next_Raw))
   is
      Entry_Valid : Boolean := False;
   begin
      Segments  := [others => <>];
      Seg_Count := 0;
      Next_Raw  := Page_Size;
      Max_VEnd  := Page_Size;
      Base_Code := Page_Size;
      Size_Code := 0;
      Size_Init := 0;

      for I in 0 .. Ph_Num - 1 loop
         pragma Loop_Invariant (Seg_Count <= Max_Load_Segments);
         pragma Loop_Invariant (Next_Raw >= Page_Size);
         pragma Loop_Invariant (Max_VEnd >= Page_Size);
         pragma Loop_Invariant (Segments_Valid (Segments, Seg_Count, Input'Length, Next_Raw));
         declare
            P_Off   : constant Natural := Ph_Off + I * Ph_Ent_Size;
            P_Type  : constant Unsigned_32 := Read_32 (Input, P_Off);
            P_Flags : constant Unsigned_32 := Read_32 (Input, P_Off + 4);
            U_Off   : constant Unsigned_64 := Read_64 (Input, P_Off + 8);
            U_VAddr : constant Unsigned_64 := Read_64 (Input, P_Off + 16);
            U_File  : constant Unsigned_64 := Read_64 (Input, P_Off + 32);
            U_Mem   : constant Unsigned_64 := Read_64 (Input, P_Off + 40);
         begin
            if P_Type = PT_LOAD and then U_Mem > 0 then
               if Seg_Count = Max_Load_Segments then
                  Result := Too_Many_Segments;
                  return;
               end if;
               if U_VAddr < Page_Size or else U_VAddr > Unsigned_64 (Max_PE_Bytes)
                 or else U_VAddr mod Page_Size /= 0
               then
                  Result := Segment_Not_Aligned;
                  return;
               end if;
               if U_File > U_Mem or else U_Mem > Unsigned_64 (Max_ELF_Bytes)
                 or else U_Off > Unsigned_64 (Input'Length)
               then
                  Result := Bad_Program_Headers;
                  return;
               end if;

               declare
                  VAddr  : constant Bounded_Size := Natural (U_VAddr);
                  Offset : constant Bounded_Size := Natural (U_Off);
                  FileSz : constant Bounded_Size := Natural (U_File);
                  MemSz  : constant Bounded_Size := Natural (U_Mem);
               begin
                  if MemSz > Max_PE_Bytes - VAddr or else FileSz > Input'Length - Offset then
                     Result := Bad_Program_Headers;
                     return;
                  end if;
                  if VAddr < Max_VEnd then
                     Result := Segment_Overlap;
                     return;
                  end if;

                  declare
                     Raw_Sz : constant Natural := Align_Page (FileSz);
                     VEnd   : constant Natural := Align_Page (VAddr + MemSz);
                  begin
                     if Raw_Sz > Max_PE_Bytes - Next_Raw or else VEnd > Max_PE_Bytes then
                        Result := Too_Large;
                        return;
                     end if;

                     Seg_Count := Seg_Count + 1;
                     Segments (Seg_Count) :=
                       (VAddr    => VAddr,
                        Offset   => Offset,
                        FileSz   => FileSz,
                        MemSz    => MemSz,
                        Flags    => P_Flags,
                        Raw_Pos  => Next_Raw,
                        Raw_Size => Raw_Sz);
                     Next_Raw := Next_Raw + Raw_Sz;
                     Max_VEnd := VEnd;

                     if (P_Flags and PF_X) /= 0 then
                        if Size_Code = 0 then
                           Base_Code := Unsigned_32 (VAddr);
                        end if;
                        if Size_Code <= Unsigned_32'Last - Unsigned_32 (Raw_Sz) then
                           Size_Code := Size_Code + Unsigned_32 (Raw_Sz);
                        end if;
                        if Entry_Addr >= VAddr and then Entry_Addr < VAddr + MemSz then
                           Entry_Valid := True;
                        end if;
                     else
                        if Size_Init <= Unsigned_32'Last - Unsigned_32 (Raw_Sz) then
                           Size_Init := Size_Init + Unsigned_32 (Raw_Sz);
                        end if;
                     end if;
                  end;
               end;
            end if;
         end;
      end loop;

      if Seg_Count = 0 then
         Result := No_Load_Segments;
      elsif not Entry_Valid then
         Result := Bad_Entry_Point;
      else
         Result := Success;
      end if;
   end Parse_Segments;

   procedure Parse_Relocs
     (Input       : Byte_Array;
      E_Machine   : Unsigned_16;
      E_Shoff     : Unsigned_64;
      E_Shentsize : Unsigned_16;
      E_Shnum     : Unsigned_16;
      Relocs      : out Reloc_Array;
      Reloc_Count : out Natural;
      Result      : out Status)
   with Pre  => Input'First = 0 and then Input'Length <= Max_ELF_Bytes
                and then (E_Machine = EM_X86_64 or else E_Machine = EM_AARCH64),
        Post => Reloc_Count <= Max_Relocations
   is
      Rel_Type  : constant Unsigned_32 :=
        (if E_Machine = EM_AARCH64 then R_AARCH64_RELATIVE else R_X86_64_REL);
      None_Type : constant Unsigned_32 :=
        (if E_Machine = EM_AARCH64 then R_AARCH64_NONE else R_X86_64_NONE);
   begin
      Relocs := [others => <>];
      Reloc_Count := 0;
      Result := Success;

      if E_Shnum = 0 then
         return;
      end if;

      if E_Shentsize < 64 or else E_Shnum > 256
        or else E_Shoff > Unsigned_64 (Input'Length)
      then
         Result := Bad_Section_Headers;
         return;
      end if;

      declare
         Sh_Base : constant Bounded_Size := Natural (E_Shoff);
         Sh_Ent  : constant Positive range 64 .. Positive (Unsigned_16'Last) :=
           Natural (E_Shentsize);
         Sh_Cnt  : constant Positive range 1 .. 256 := Natural (E_Shnum);
      begin
         if Sh_Cnt * Sh_Ent > Input'Length - Sh_Base then
            Result := Bad_Section_Headers;
            return;
         end if;

         for S in 0 .. Sh_Cnt - 1 loop
            pragma Loop_Invariant (Reloc_Count <= Max_Relocations);
            declare
               S_Off    : constant Natural := Sh_Base + S * Sh_Ent;
               Sh_Type  : constant Unsigned_32 := Read_32 (Input, S_Off + 4);
               U_Off    : constant Unsigned_64 := Read_64 (Input, S_Off + 24);
               U_Size   : constant Unsigned_64 := Read_64 (Input, S_Off + 32);
               U_EntSz  : constant Unsigned_64 := Read_64 (Input, S_Off + 56);
            begin
               if Sh_Type = SHT_RELA and then U_Size > 0 then
                  if U_EntSz /= 24 or else U_Size mod 24 /= 0
                    or else U_Off > Unsigned_64 (Max_ELF_Bytes)
                    or else U_Size > Unsigned_64 (Max_ELF_Bytes)
                    or else U_Off > Unsigned_64 (Input'Length)
                    or else U_Size > Unsigned_64 (Input'Length)
                  then
                     Result := Bad_Section_Headers;
                     return;
                  end if;

                  declare
                     Off_N   : constant Bounded_Size := Natural (U_Off);
                     Size_N  : constant Bounded_Size := Natural (U_Size);
                     Entries : constant Natural := Size_N / 24;
                  begin
                     if Off_N > Input'Length or else Size_N > Input'Length - Off_N then
                        Result := Bad_Section_Headers;
                        return;
                     end if;
                     if Entries > Max_Relocations then
                        Result := Too_Many_Relocations;
                        return;
                     end if;
                     for R in 0 .. Entries - 1 loop
                        pragma Loop_Invariant (Reloc_Count <= Max_Relocations);
                        declare
                           R_Pos    : constant Natural := Off_N + R * 24;
                           R_Offset : constant Unsigned_64 := Read_64 (Input, R_Pos);
                           R_Info   : constant Unsigned_64 := Read_64 (Input, R_Pos + 8);
                           R_Addend : constant Unsigned_64 := Read_64 (Input, R_Pos + 16);
                           R_Type   : constant Unsigned_32 := Unsigned_32 (R_Info and 16#FFFF_FFFF#);
                        begin
                           if R_Type = Rel_Type then
                              if R_Offset > Unsigned_64 (Max_PE_Bytes) then
                                 Result := Bad_Relocation_Offset;
                                 return;
                              end if;
                              if Reloc_Count = Max_Relocations then
                                 Result := Too_Many_Relocations;
                                 return;
                              end if;
                              Reloc_Count := Reloc_Count + 1;
                              Relocs (Reloc_Count) :=
                                (Offset => Natural (R_Offset), Addend => R_Addend);
                           elsif R_Type /= None_Type then
                              Result := Unsupported_Relocation;
                              return;
                           end if;
                        end;
                     end loop;
                  end;
               end if;
            end;
         end loop;
      end;
   end Parse_Relocs;

   function Measure_Relocs (Relocs : Reloc_Array; Reloc_Count : Natural) return Natural
   with Pre  => Reloc_Count <= Max_Relocations,
        Post => Measure_Relocs'Result in 12 .. Max_Relocations * 12
   is
      Total : Natural := 0;
      Idx   : Positive := 1;
   begin
      if Reloc_Count = 0 then
         return 12;
      end if;

      while Idx <= Reloc_Count loop
         pragma Loop_Invariant (Idx in 1 .. Reloc_Count);
         pragma Loop_Invariant (Total <= (Idx - 1) * 12);
         pragma Loop_Invariant (if Idx > 1 then Total >= 12);
         pragma Loop_Variant (Increases => Idx);
         declare
            Page_Base     : constant Bounded_Size := Page_Of (Relocs (Idx).Offset);
            Start_Idx     : constant Positive := Idx;
            Count_In_Page : Positive := 1;
         begin
            Idx := Idx + 1;
            while Idx <= Reloc_Count and then Page_Of (Relocs (Idx).Offset) = Page_Base loop
               pragma Loop_Invariant (Idx in Start_Idx + 1 .. Reloc_Count);
               pragma Loop_Invariant (Count_In_Page = Idx - Start_Idx);
               pragma Loop_Variant (Increases => Idx);
               Count_In_Page := Count_In_Page + 1;
               Idx := Idx + 1;
            end loop;
            declare
               Block_Len : constant Natural := 8 + ((Count_In_Page + 1) / 2) * 4;
            begin
               Total := Total + Block_Len;
            end;
         end;
      end loop;
      return Total;
   end Measure_Relocs;

   procedure Copy_And_Patch_Segments
     (Input       : Byte_Array;
      Segments    : Segment_Array;
      Seg_Count   : Positive;
      Relocs      : Reloc_Array;
      Reloc_Count : Natural;
      Output      : in out Byte_Array;
      Result      : out Status)
   with Pre => Input'First = 0 and then Input'Length <= Max_ELF_Bytes
               and then Output'First = 0 and then Output'Length <= Max_PE_Bytes
               and then Seg_Count <= Max_Load_Segments
               and then Reloc_Count <= Max_Relocations
               and then Segments_Valid (Segments, Seg_Count, Input'Length, Output'Length)
   is
   begin
      for S in 1 .. Seg_Count loop
         declare
            Seg : Load_Segment renames Segments (S);
         begin
            if Seg.FileSz > 0 then
               for B in 0 .. Seg.FileSz - 1 loop
                  Output (Seg.Raw_Pos + B) := Input (Seg.Offset + B);
               end loop;
            end if;
         end;
      end loop;

      for R in 1 .. Reloc_Count loop
         declare
            Target  : constant Bounded_Size := Relocs (R).Offset;
            Addend  : constant Unsigned_64 := Relocs (R).Addend;
            Matched : Boolean := False;
         begin
            for S in 1 .. Seg_Count loop
               declare
                  Seg : Load_Segment renames Segments (S);
               begin
                  if Target >= Seg.VAddr
                    and then Seg.FileSz >= 8
                    and then Target - Seg.VAddr <= Seg.FileSz - 8
                  then
                     Write_64 (Output, Seg.Raw_Pos + (Target - Seg.VAddr), Addend);
                     Matched := True;
                     exit;
                  end if;
               end;
            end loop;
            if not Matched then
               Result := Bad_Relocation_Offset;
               return;
            end if;
         end;
      end loop;

      Result := Success;
   end Copy_And_Patch_Segments;

   procedure Emit_Reloc_Table
     (Relocs      : Reloc_Array;
      Reloc_Count : Natural;
      Reloc_Raw   : Bounded_Size;
      Reloc_Bytes : Positive;
      Output      : in out Byte_Array;
      OK          : out Boolean)
   with Pre => Output'First = 0 and then Output'Length <= Max_PE_Bytes
               and then Reloc_Count <= Max_Relocations
               and then Reloc_Bytes in 12 .. Max_Relocations * 12
               and then Reloc_Raw <= Output'Length
               and then Reloc_Bytes <= Output'Length - Reloc_Raw
   is
   begin
      if Reloc_Count = 0 then
         Write_32 (Output, Reloc_Raw, 0);
         Write_32 (Output, Reloc_Raw + 4, 12);
         Write_16 (Output, Reloc_Raw + 8, 0);
         Write_16 (Output, Reloc_Raw + 10, 0);
         OK := True;
         return;
      end if;

      declare
         Idx : Positive := 1;
         Pos : Natural := Reloc_Raw;
      begin
         while Idx <= Reloc_Count loop
            pragma Loop_Invariant (Idx in 1 .. Reloc_Count);
            pragma Loop_Invariant (Pos in Reloc_Raw .. Reloc_Raw + Reloc_Bytes);
            pragma Loop_Variant (Increases => Idx);
            declare
               Page_Base     : constant Bounded_Size := Page_Of (Relocs (Idx).Offset);
               Start_Idx     : constant Positive := Idx;
               Count_In_Page : Positive := 1;
            begin
               Idx := Idx + 1;
               while Idx <= Reloc_Count and then Page_Of (Relocs (Idx).Offset) = Page_Base loop
                  pragma Loop_Invariant (Idx in Start_Idx + 1 .. Reloc_Count);
                  pragma Loop_Invariant (Count_In_Page = Idx - Start_Idx);
                  pragma Loop_Variant (Increases => Idx);
                  Count_In_Page := Count_In_Page + 1;
                  Idx := Idx + 1;
               end loop;
               declare
                  Block_Len : constant Natural := 8 + ((Count_In_Page + 1) / 2) * 4;
               begin
                  if Block_Len > (Reloc_Raw + Reloc_Bytes) - Pos then
                     OK := False;
                     return;
                  end if;
                  Write_32 (Output, Pos, Unsigned_32 (Page_Base));
                  Write_32 (Output, Pos + 4, Unsigned_32 (Block_Len));
                  for K in 0 .. Count_In_Page - 1 loop
                     declare
                        Off_In_Page : constant Unsigned_16 :=
                          Unsigned_16 (Relocs (Start_Idx + K).Offset mod Page_Size);
                     begin
                        Write_16 (Output, Pos + 8 + K * 2, IMAGE_REL_BASED_DIR64 or Off_In_Page);
                     end;
                  end loop;
                  Pos := Pos + Block_Len;
               end;
            end;
         end loop;
      end;
      OK := True;
   end Emit_Reloc_Table;

   procedure Emit_PE_Headers
     (Segments    : Segment_Array;
      Seg_Count   : Positive;
      PE_Machine  : Unsigned_16;
      E_Entry     : Unsigned_32;
      Base_Code   : Unsigned_32;
      Size_Code   : Unsigned_32;
      Size_Init   : Unsigned_32;
      Reloc_RVA   : Bounded_Size;
      Reloc_Raw   : Bounded_Size;
      Reloc_Bytes : Positive;
      Reloc_Align : Bounded_Size;
      Image_Size  : Bounded_Size;
      Output      : in out Byte_Array)
   with Pre => Output'First = 0 and then Output'Length in Page_Size .. Max_PE_Bytes
               and then Seg_Count <= Max_Load_Segments
   is
      Coff       : constant Natural := PE_Header_Offset + 4;
      Opt        : constant Natural := Coff + COFF_Header_Size;
      Sec_Cursor : Natural := Opt + Optional_Header_Size;
      Init_Total : constant Unsigned_32 :=
        (if Size_Init <= Unsigned_32'Last - Unsigned_32 (Reloc_Align)
         then Size_Init + Unsigned_32 (Reloc_Align) else Size_Init);
   begin
      Output (0) := Character'Pos ('M');
      Output (1) := Character'Pos ('Z');
      Write_32 (Output, 16#3C#, PE_Header_Offset);

      Output (PE_Header_Offset)     := Character'Pos ('P');
      Output (PE_Header_Offset + 1) := Character'Pos ('E');
      Output (PE_Header_Offset + 2) := 0;
      Output (PE_Header_Offset + 3) := 0;

      Write_16 (Output, Coff + 0, PE_Machine);
      Write_16 (Output, Coff + 2, Unsigned_16 (Seg_Count + 1));
      Write_32 (Output, Coff + 4, 0);
      Write_32 (Output, Coff + 8, 0);
      Write_32 (Output, Coff + 12, 0);
      Write_16 (Output, Coff + 16, Optional_Header_Size);
      Write_16 (Output, Coff + 18, IMAGE_FILE_EXECUTABLE or IMAGE_FILE_LARGE_ADDR);

      Write_16 (Output, Opt + 0, PE32_PLUS_MAGIC);
      Write_32 (Output, Opt + 4, Size_Code);
      Write_32 (Output, Opt + 8, Init_Total);
      Write_32 (Output, Opt + 12, 0);
      Write_32 (Output, Opt + 16, E_Entry);
      Write_32 (Output, Opt + 20, Base_Code);
      Write_64 (Output, Opt + 24, 0);
      Write_32 (Output, Opt + 32, Page_Size);
      Write_32 (Output, Opt + 36, Page_Size);
      Write_32 (Output, Opt + 56, Unsigned_32 (Image_Size));
      Write_32 (Output, Opt + 60, Page_Size);
      Write_32 (Output, Opt + 64, 0);
      Write_16 (Output, Opt + 68, SUBSYSTEM_EFI_APPLICATION);
      Write_16 (Output, Opt + 70, DLL_DYNAMIC_BASE or DLL_NX_COMPAT);
      Write_32 (Output, Opt + 108, 16);

      Write_32 (Output, Opt + 152, Unsigned_32 (Reloc_RVA));
      Write_32 (Output, Opt + 156, Unsigned_32 (Reloc_Bytes));

      for S in 1 .. Seg_Count loop
         pragma Loop_Invariant (Sec_Cursor = Opt + Optional_Header_Size + (S - 1) * Section_Header_Size);
         declare
            Seg   : Load_Segment renames Segments (S);
            Chars : Unsigned_32 := SCN_MEM_READ;
         begin
            if (Seg.Flags and PF_X) /= 0 then
               Write_Name (Output, Sec_Cursor, ".text");
               Chars := Chars or SCN_CNT_CODE or SCN_MEM_EXECUTE;
            elsif (Seg.Flags and PF_W) /= 0 then
               Write_Name (Output, Sec_Cursor, ".data");
               Chars := Chars or SCN_CNT_INIT_DATA or SCN_MEM_WRITE;
            else
               Write_Name (Output, Sec_Cursor, ".rodata");
               Chars := Chars or SCN_CNT_INIT_DATA;
            end if;
            Write_32 (Output, Sec_Cursor + 8, Unsigned_32 (Seg.MemSz));
            Write_32 (Output, Sec_Cursor + 12, Unsigned_32 (Seg.VAddr));
            Write_32 (Output, Sec_Cursor + 16, Unsigned_32 (Seg.Raw_Size));
            Write_32 (Output, Sec_Cursor + 20, Unsigned_32 (Seg.Raw_Pos));
            Write_32 (Output, Sec_Cursor + 36, Chars);
            Sec_Cursor := Sec_Cursor + Section_Header_Size;
         end;
      end loop;

      Write_Name (Output, Sec_Cursor, ".reloc");
      Write_32 (Output, Sec_Cursor + 8, Unsigned_32 (Reloc_Bytes));
      Write_32 (Output, Sec_Cursor + 12, Unsigned_32 (Reloc_RVA));
      Write_32 (Output, Sec_Cursor + 16, Unsigned_32 (Reloc_Align));
      Write_32 (Output, Sec_Cursor + 20, Unsigned_32 (Reloc_Raw));
      Write_32 (Output, Sec_Cursor + 36, SCN_CNT_INIT_DATA or SCN_MEM_DISCARDABLE or SCN_MEM_READ);
   end Emit_PE_Headers;

   procedure Convert
     (Input      : Byte_Array;
      Output     : out Byte_Array;
      Out_Length : out Natural;
      Result     : out Status)
   is
      E_Type      : Unsigned_16;
      E_Machine   : Unsigned_16;
      E_Entry     : Unsigned_64;
      E_Phoff     : Unsigned_64;
      E_Shoff     : Unsigned_64;
      E_Phentsize : Unsigned_16;
      E_Phnum     : Unsigned_16;
      E_Shentsize : Unsigned_16;
      E_Shnum     : Unsigned_16;

      Segments    : Segment_Array;
      Seg_Count   : Natural;
      Relocs      : Reloc_Array;
      Reloc_Count : Natural;

      Base_Code   : Unsigned_32;
      Size_Code   : Unsigned_32;
      Size_Init   : Unsigned_32;
      Next_Raw    : Bounded_Size;
      Max_VEnd    : Bounded_Size;
      Reloc_RVA   : Bounded_Size;
      Reloc_Raw   : Bounded_Size;
      Reloc_Bytes : Natural;
      Reloc_Align : Bounded_Size;
      Image_Size  : Bounded_Size;
      Reloc_OK    : Boolean;
   begin
      Output := [others => 0];
      Out_Length := 0;

      if Input'Length < 64 then
         Result := Too_Small;
         return;
      end if;

      if Input (0) /= 16#7F# or else Input (1) /= Character'Pos ('E')
        or else Input (2) /= Character'Pos ('L') or else Input (3) /= Character'Pos ('F')
        or else Input (4) /= 2 or else Input (5) /= 1 or else Input (6) /= 1
      then
         Result := Bad_ELF_Header;
         return;
      end if;

      E_Type      := Read_16 (Input, 16);
      E_Machine   := Read_16 (Input, 18);
      E_Entry     := Read_64 (Input, 24);
      E_Phoff     := Read_64 (Input, 32);
      E_Shoff     := Read_64 (Input, 40);
      E_Phentsize := Read_16 (Input, 54);
      E_Phnum     := Read_16 (Input, 56);
      E_Shentsize := Read_16 (Input, 58);
      E_Shnum     := Read_16 (Input, 60);

      if E_Type /= ET_DYN
        or else (E_Machine /= EM_X86_64 and then E_Machine /= EM_AARCH64)
      then
         Result := Unsupported_Machine;
         return;
      end if;

      if E_Entry > Unsigned_64 (Max_PE_Bytes) then
         Result := Bad_Entry_Point;
         return;
      end if;

      if E_Phnum = 0 or else E_Phentsize < 56 or else E_Phnum > 64
        or else E_Phoff > Unsigned_64 (Input'Length)
      then
         Result := Bad_Program_Headers;
         return;
      end if;

      declare
         Entry_Addr : constant Bounded_Size := Natural (E_Entry);
         Ph_Off     : constant Bounded_Size := Natural (E_Phoff);
         Ph_Ent     : constant Positive range 56 .. Positive (Unsigned_16'Last) :=
           Natural (E_Phentsize);
         Ph_Cnt     : constant Positive range 1 .. 64 := Natural (E_Phnum);
      begin
         if Ph_Off > Input'Length or else Ph_Cnt * Ph_Ent > Input'Length - Ph_Off then
            Result := Bad_Program_Headers;
            return;
         end if;

         Parse_Segments
           (Input, Entry_Addr, Ph_Off, Ph_Ent, Ph_Cnt,
            Segments, Seg_Count, Next_Raw, Max_VEnd, Base_Code, Size_Code, Size_Init, Result);
         if Result /= Success then
            return;
         end if;
      end;

      Parse_Relocs
        (Input, E_Machine, E_Shoff, E_Shentsize, E_Shnum, Relocs, Reloc_Count, Result);
      if Result /= Success then
         return;
      end if;

      Sort_Relocs (Relocs, Reloc_Count);
      Reloc_Bytes := Measure_Relocs (Relocs, Reloc_Count);

      Reloc_RVA := Max_VEnd;
      Reloc_Raw := Next_Raw;
      declare
         Aligned : constant Natural := Align_Page (Reloc_Bytes);
      begin
         if Aligned > Max_PE_Bytes - Reloc_Raw or else Aligned > Max_PE_Bytes - Reloc_RVA then
            Result := Too_Large;
            return;
         end if;
         Reloc_Align := Aligned;
         Image_Size  := Reloc_RVA + Reloc_Align;
      end;

      if Reloc_Raw + Reloc_Align > Output'Length then
         Result := Output_Too_Small;
         return;
      end if;

      Copy_And_Patch_Segments (Input, Segments, Seg_Count, Relocs, Reloc_Count, Output, Result);
      if Result /= Success then
         Output := [others => 0];
         return;
      end if;

      Emit_Reloc_Table (Relocs, Reloc_Count, Reloc_Raw, Reloc_Bytes, Output, Reloc_OK);
      if not Reloc_OK then
         Output := [others => 0];
         Result := Output_Too_Small;
         return;
      end if;

      declare
         PE_Machine : constant Unsigned_16 :=
           (if E_Machine = EM_AARCH64
            then IMAGE_FILE_MACHINE_ARM64
            else IMAGE_FILE_MACHINE_AMD64);
      begin
         Emit_PE_Headers
           (Segments, Seg_Count, PE_Machine, Unsigned_32 (E_Entry), Base_Code, Size_Code, Size_Init,
            Reloc_RVA, Reloc_Raw, Reloc_Bytes, Reloc_Align, Image_Size, Output);
      end;

      Out_Length := Reloc_Raw + Reloc_Align;
      Result := Success;
   end Convert;

end ELF2PE.Converter;
