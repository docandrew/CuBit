------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  AArch64 replacement for C string.h
------------------------------------------------------------------------------
with Ada.Unchecked_Conversion;
with System.Machine_Code; use System.Machine_Code;

package body CuBit.String is

   type Byte is mod 2 ** 8 with Size => 8, Alignment => 1;
   type Word is mod 2 ** 64 with Size => 64, Alignment => 1;
   type Byte_Ptr is access all Byte;
   type Word_Ptr is access all Word;
   pragma No_Strict_Aliasing (Byte_Ptr);
   pragma No_Strict_Aliasing (Word_Ptr);

   function To_Byte is new Ada.Unchecked_Conversion
     (System.Address, Byte_Ptr);
   function To_Word is new Ada.Unchecked_Conversion
     (System.Address, Word_Ptr);

   function memcpy (dest : System.Address;
                    src  : System.Address;
                    len  : System.Storage_Elements.Storage_Count)
      return System.Address
   is
      use System.Storage_Elements;
      Dst : System.Address := dest;
      Src_Cur : System.Address := src;
      Rem_Bytes : Storage_Count := len;
   begin
      while Rem_Bytes >= 8 loop
         To_Word (Dst).all := To_Word (Src_Cur).all;
         Dst := Dst + 8;
         Src_Cur := Src_Cur + 8;
         Rem_Bytes := Rem_Bytes - 8;
      end loop;
      while Rem_Bytes > 0 loop
         To_Byte (Dst).all := To_Byte (Src_Cur).all;
         Dst := Dst + 1;
         Src_Cur := Src_Cur + 1;
         Rem_Bytes := Rem_Bytes - 1;
      end loop;
      return dest;
   end memcpy;

   function memmove (dest : System.Address;
                     src  : System.Address;
                     len  : System.Storage_Elements.Storage_Count)
      return System.Address
   is
      use System.Storage_Elements;
      Dest_At : constant Integer_Address := To_Integer (dest);
      Src_At  : constant Integer_Address := To_Integer (src);
      Dst     : System.Address;
      Src_Cur : System.Address;
      Rem_Bytes : Storage_Count := len;
   begin
      if len = 0 or else Dest_At = Src_At then
         return dest;
      end if;
      if Dest_At < Src_At or else Dest_At - Src_At >= Integer_Address (len)
      then
         return memcpy (dest, src, len);
      else
         Dst := dest + Storage_Offset (len);
         Src_Cur := src + Storage_Offset (len);
         while Rem_Bytes >= 8 loop
            Dst := Dst - 8;
            Src_Cur := Src_Cur - 8;
            To_Word (Dst).all := To_Word (Src_Cur).all;
            Rem_Bytes := Rem_Bytes - 8;
         end loop;
         while Rem_Bytes > 0 loop
            Dst := Dst - 1;
            Src_Cur := Src_Cur - 1;
            To_Byte (Dst).all := To_Byte (Src_Cur).all;
            Rem_Bytes := Rem_Bytes - 1;
         end loop;
      end if;
      return dest;
   end memmove;

   function memcmp (left  : System.Address;
                    right : System.Address;
                    len   : System.Storage_Elements.Storage_Count)
      return Integer
   is
      use System.Storage_Elements;

      BYTES_PER_WORD  : constant Storage_Count := 8;
      WORDS_PER_BATCH : constant Storage_Count := 8;
      BYTES_PER_BATCH : constant Storage_Count :=
        BYTES_PER_WORD * WORDS_PER_BATCH;
      Left_Cursor  : System.Address := left;
      Right_Cursor : System.Address := right;
      Remaining    : Storage_Count := len;
      Left_Byte, Right_Byte : Byte;

      function Word_Difference (Offset : Storage_Count) return Word is
        (To_Word (Left_Cursor + Storage_Offset (Offset)).all xor
         To_Word (Right_Cursor + Storage_Offset (Offset)).all);
      pragma Inline_Always (Word_Difference);

      function Differing_Word_Result
        (Offset : Storage_Count;
         Difference : Word) return Integer
      is
         Bit_Position : Word;
         Byte_Offset  : Storage_Offset;
      begin
         --  Difference is nonzero at every call site: ctz via rbit + clz.
         Asm ("rbit %0, %1" & ASCII.LF & "clz %0, %0",
              Outputs => Word'Asm_Output ("=&r", Bit_Position),
              Inputs  => Word'Asm_Input ("r", Difference));
         Byte_Offset := Storage_Offset
           (Offset + Storage_Count (Bit_Position / 8));
         Left_Byte := To_Byte (Left_Cursor + Byte_Offset).all;
         Right_Byte := To_Byte (Right_Cursor + Byte_Offset).all;
         return Integer (Left_Byte) - Integer (Right_Byte);
      end Differing_Word_Result;
      pragma Inline_Always (Differing_Word_Result);

      Difference : Word;
   begin
      while Remaining >= BYTES_PER_BATCH loop
         for Index in Storage_Count range 0 .. WORDS_PER_BATCH - 1 loop
            pragma Loop_Optimize (Unroll);
            Difference := Word_Difference (Index * BYTES_PER_WORD);
            if Difference /= 0 then
               return Differing_Word_Result
                 (Index * BYTES_PER_WORD, Difference);
            end if;
         end loop;
         Left_Cursor := Left_Cursor + Storage_Offset (BYTES_PER_BATCH);
         Right_Cursor := Right_Cursor + Storage_Offset (BYTES_PER_BATCH);
         Remaining := Remaining - BYTES_PER_BATCH;
      end loop;

      while Remaining >= BYTES_PER_WORD loop
         Difference := Word_Difference (0);
         if Difference /= 0 then
            return Differing_Word_Result (0, Difference);
         end if;
         Left_Cursor := Left_Cursor + Storage_Offset (BYTES_PER_WORD);
         Right_Cursor := Right_Cursor + Storage_Offset (BYTES_PER_WORD);
         Remaining := Remaining - BYTES_PER_WORD;
      end loop;

      while Remaining > 0 loop
         Left_Byte := To_Byte (Left_Cursor).all;
         Right_Byte := To_Byte (Right_Cursor).all;
         if Left_Byte /= Right_Byte then
            return Integer (Left_Byte) - Integer (Right_Byte);
         end if;
         Left_Cursor := Left_Cursor + 1;
         Right_Cursor := Right_Cursor + 1;
         Remaining := Remaining - 1;
      end loop;
      return 0;
   end memcmp;

   function memset (dest : System.Address;
                    val  : Integer;
                    len  : System.Storage_Elements.Storage_Count)
      return System.Address
   is
      use System.Storage_Elements;
      B         : constant Byte := Byte (val mod 256);
      W         : Word := Word (B);
      Dst       : System.Address := dest;
      Rem_Bytes : Storage_Count := len;
   begin
      if Rem_Bytes >= 8 then
         W := W or (W * 16#0100#);
         W := W or (W * 16#0001_0000#);
         W := W or (W * 16#0000_0001_0000_0000#);
         while Rem_Bytes >= 8 loop
            To_Word (Dst).all := W;
            Dst := Dst + 8;
            Rem_Bytes := Rem_Bytes - 8;
         end loop;
      end if;
      while Rem_Bytes > 0 loop
         To_Byte (Dst).all := B;
         Dst := Dst + 1;
         Rem_Bytes := Rem_Bytes - 1;
      end loop;
      return dest;
   end memset;

end CuBit.String;
