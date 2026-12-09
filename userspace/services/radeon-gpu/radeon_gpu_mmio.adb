------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of MMIO, indirect VRAM, WC streaming copy, and DMA helpers.
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with Radeon_GPU_Boot;

package body Radeon_GPU_MMIO is
   function Read_MMIO (Byte_Offset : R.MMIO_Byte_Offset) return Unsigned_32 is
      Reg : Unsigned_32
        with Volatile, Import,
             Address => To_Address (Integer_Address (Radeon_GPU_Boot.MMIO_Virtual + Byte_Offset));
   begin
      return Reg;
   end Read_MMIO;

   procedure Write_MMIO (Byte_Offset : R.MMIO_Byte_Offset; Value : Unsigned_32) is
      Reg : Unsigned_32
        with Volatile, Import,
             Address => To_Address (Integer_Address (Radeon_GPU_Boot.MMIO_Virtual + Byte_Offset));
   begin
      Reg := Value;
   end Write_MMIO;

   function Read_Reg (Base_Dword, Rel_Dword : Unsigned_32) return Unsigned_32 is
      Off : constant R.Reg_Offset := R.Make_Reg (Base_Dword, Rel_Dword);
   begin
      if not Off.Valid then
         return 16#FFFF_FFFF#;
      end if;
      return Read_MMIO (Off.Byte_Offset);
   end Read_Reg;

   procedure Write_Reg (Base_Dword, Rel_Dword, Value : Unsigned_32) is
      Off : constant R.Reg_Offset := R.Make_Reg (Base_Dword, Rel_Dword);
   begin
      if Off.Valid then
         Write_MMIO (Off.Byte_Offset, Value);
      end if;
   end Write_Reg;

   function Read_VRAM_Indirect_U32 (VRAM_Byte_Offset : Unsigned_64) return Unsigned_32 is
      Lo : constant Unsigned_32 :=
        Unsigned_32 (VRAM_Byte_Offset and 16#7FFF_FFFF#) or R.MM_INDEX_VRAM_Bit;
      Hi : constant Unsigned_32 :=
        Unsigned_32 (Shift_Right (VRAM_Byte_Offset, 31) and 16#FFFF_FFFF#);
   begin
      Write_MMIO (Unsigned_64 (R.Reg_MM_INDEX_HI) * 4, Hi);
      Write_MMIO (Unsigned_64 (R.Reg_MM_INDEX) * 4, Lo);
      return Read_MMIO (Unsigned_64 (R.Reg_MM_DATA) * 4);
   end Read_VRAM_Indirect_U32;

   procedure Read_VRAM_Indirect_Blob
     (VRAM_Byte_Offset : Unsigned_64;
      Into             : out Radeon_GPU_IP_Discovery.Blob_Bytes)
   is
      Dwords : constant Natural := Into'Length / 4;
      Word   : Unsigned_32;
      Base   : Natural;
   begin
      Into := [others => 0];
      for I in 0 .. Dwords - 1 loop
         Word := Read_VRAM_Indirect_U32 (VRAM_Byte_Offset + Unsigned_64 (I) * 4);
         Base := Into'First + I * 4;
         Into (Base)     := Unsigned_8 (Word and 16#FF#);
         Into (Base + 1) := Unsigned_8 (Shift_Right (Word, 8) and 16#FF#);
         Into (Base + 2) := Unsigned_8 (Shift_Right (Word, 16) and 16#FF#);
         Into (Base + 3) := Unsigned_8 (Shift_Right (Word, 24) and 16#FF#);
      end loop;
   end Read_VRAM_Indirect_Blob;

   procedure Write_Fence is
   begin
      Asm ("sfence", Volatile => True, Clobber => "memory");
   end Write_Fence;

   procedure Read_Fence is
   begin
      Asm ("mfence", Volatile => True, Clobber => "memory");
   end Read_Fence;

   procedure Copy_Span_64 (Src_Addr, Dst_Addr, Byte_Len : Unsigned_64) is
      Qwords : constant Unsigned_64 := Byte_Len / 8;
      Rem_B  : constant Unsigned_64 := Byte_Len mod 8;
   begin
      if Qwords > 0 then
         declare
            S : Unsigned_64 := Src_Addr;
            D : Unsigned_64 := Dst_Addr;
            C : Unsigned_64 := Qwords;
         begin
            Asm ("cld; rep movsq",
                 Outputs  => [Unsigned_64'Asm_Output ("+S", S),
                              Unsigned_64'Asm_Output ("+D", D),
                              Unsigned_64'Asm_Output ("+c", C)],
                 Clobber  => "memory",
                 Volatile => True);
         end;
      end if;
      if Rem_B >= 4 then
         declare
            Off : constant Unsigned_64 := Qwords * 8;
            S32 : Unsigned_32 with Import, Address => To_Address (Integer_Address (Src_Addr + Off));
            D32 : Unsigned_32 with Import, Address => To_Address (Integer_Address (Dst_Addr + Off));
         begin
            D32 := S32;
         end;
      end if;
   end Copy_Span_64;

   procedure Copy_Rows_To_WC
     (Src_Base, Dst_Base : Unsigned_64;
      Pitch_Bytes        : Natural;
      Start_Row          : Natural;
      Row_Count          : Natural)
   is
      Offset : constant Unsigned_64 := Unsigned_64 (Start_Row) * Unsigned_64 (Pitch_Bytes);
      Bytes  : constant Unsigned_64 := Unsigned_64 (Row_Count) * Unsigned_64 (Pitch_Bytes);
   begin
      if Bytes = 0 then
         return;
      end if;
      Copy_Span_64 (Src_Base + Offset, Dst_Base + Offset, Bytes);
      Write_Fence;
   end Copy_Rows_To_WC;

   procedure Copy_Rect_To_WC
     (Src_Base, Dst_Base : Unsigned_64;
      Pitch_Bytes        : Natural;
      Start_X, Start_Y   : Natural;
      Width_Px           : Natural;
      Row_Count          : Natural)
   is
      --  Align X span to 2-pixel (8-byte) boundaries for WC burst writes.
      X0_Byte   : constant Unsigned_64 := Unsigned_64 (Start_X - (Start_X mod 2)) * 4;
      X1_Px     : constant Natural := Start_X + Width_Px;
      X1_Byte   : constant Unsigned_64 :=
        Unsigned_64'Min (Unsigned_64 (Pitch_Bytes), Unsigned_64 (X1_Px + (X1_Px mod 2)) * 4);
      Span_Byte : Unsigned_64;
      Pitch_64  : constant Unsigned_64 := Unsigned_64 (Pitch_Bytes);
   begin
      if Row_Count = 0 or else Width_Px = 0 or else X1_Byte <= X0_Byte then
         return;
      end if;
      Span_Byte := X1_Byte - X0_Byte;
      --  Fast path: full-width (or >= 90% width) copy in one contiguous burst.
      if X0_Byte = 0 and then Span_Byte = Pitch_64 then
         Copy_Rows_To_WC (Src_Base, Dst_Base, Pitch_Bytes, Start_Y, Row_Count);
         return;
      end if;
      for Row in 0 .. Row_Count - 1 loop
         declare
            Off : constant Unsigned_64 := Unsigned_64 (Start_Y + Row) * Pitch_64 + X0_Byte;
         begin
            Copy_Span_64 (Src_Base + Off, Dst_Base + Off, Span_Byte);
         end;
      end loop;
      Write_Fence;
   end Copy_Rect_To_WC;

   procedure Fill_32 (Dst_Base : Unsigned_64; Byte_Count : Unsigned_64; Color : Unsigned_32) is
      Pair   : constant Unsigned_64 :=
        Unsigned_64 (Color) or Shift_Left (Unsigned_64 (Color), 32);
      Qwords : constant Unsigned_64 := Byte_Count / 8;
   begin
      if Qwords > 0 then
         declare
            type Qword_Array is array (Unsigned_64 range 0 .. Qwords - 1) of Unsigned_64;
            Dst : Qword_Array with Import, Address => To_Address (Integer_Address (Dst_Base));
         begin
            for I in Qword_Array'Range loop
               Dst (I) := Pair;
            end loop;
         end;
      end if;
      Write_Fence;
   end Fill_32;

   procedure Copy_Bytes_To_WC (Src_Base, Dst_Base, Byte_Count : Unsigned_64) is
   begin
      if Byte_Count = 0 then
         return;
      end if;
      Copy_Span_64 (Src_Base, Dst_Base, Byte_Count);
      Write_Fence;
   end Copy_Bytes_To_WC;

   function Read_DMA_U32 (Virt_Addr : Unsigned_64) return Unsigned_32 is
      Cell : Unsigned_32
        with Volatile, Import, Address => To_Address (Integer_Address (Virt_Addr));
   begin
      return Cell;
   end Read_DMA_U32;

   procedure Write_DMA_U32 (Virt_Addr : Unsigned_64; Value : Unsigned_32) is
      Cell : Unsigned_32
        with Volatile, Import, Address => To_Address (Integer_Address (Virt_Addr));
   begin
      Cell := Value;
   end Write_DMA_U32;

   procedure Zero_DMA (Virt_Addr : Unsigned_64; Byte_Count : Unsigned_64) is
   begin
      Fill_32 (Virt_Addr, Byte_Count, 0);
   end Zero_DMA;
end Radeon_GPU_MMIO;
