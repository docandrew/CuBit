------------------------------------------------------------------------------
--  CuBitOS — AArch64 PL011 UART0 Console Driver
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;

package body PL011 with SPARK_Mode => Off is

   UARTDR_Offset : constant Unsigned_64 := 16#00#;
   UARTFR_Offset : constant Unsigned_64 := 16#18#;
   UARTFR_TXFF   : constant Unsigned_32 := 16#20#;

   function Read32 (Addr : Unsigned_64) return Unsigned_32 with Inline is
      Val : Unsigned_32;
   begin
      Asm ("ldr %w0, [%1]",
           Outputs  => Unsigned_32'Asm_Output ("=r", Val),
           Inputs   => Unsigned_64'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Val;
   end Read32;

   procedure Write32 (Addr : Unsigned_64; Value : Unsigned_32) with Inline is
   begin
      Asm ("str %w0, [%1]",
           Inputs   => [Unsigned_32'Asm_Input ("r", Value),
                        Unsigned_64'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end Write32;

   procedure Put_Raw (Ch : Character) is
      Spins : Natural := 0;
   begin
      while (Read32 (UART0_Base + UARTFR_Offset) and UARTFR_TXFF) /= 0 loop
         Spins := Spins + 1;
         exit when Spins >= 1_000_000;
      end loop;
      Write32 (UART0_Base + UARTDR_Offset, Unsigned_32 (Character'Pos (Ch)));
   end Put_Raw;

   procedure Put (Ch : Character) is
   begin
      if Ch = ASCII.LF then
         Put_Raw (ASCII.CR);
      end if;
      Put_Raw (Ch);
   end Put;

   procedure Put (S : String) is
   begin
      for I in S'Range loop
         Put (S (I));
      end loop;
   end Put;

   procedure Put_Line (S : String) is
   begin
      Put (S);
      Put (ASCII.LF);
   end Put_Line;

   procedure Put_Hex64 (V : Unsigned_64) is
      Hex : constant String := "0123456789ABCDEF";
      Tmp : Unsigned_64 := V;
      Buf : String (1 .. 18);
   begin
      Buf (1) := '0';
      Buf (2) := 'x';
      for I in reverse 3 .. 18 loop
         Buf (I) := Hex (Integer (Tmp and 16#F#) + 1);
         Tmp := Shift_Right (Tmp, 4);
      end loop;
      Put (Buf);
   end Put_Hex64;

   procedure Put_U64 (V : Unsigned_64) is
      Buf : String (1 .. 20);
      Pos : Natural := Buf'Last;
      Tmp : Unsigned_64 := V;
   begin
      if Tmp = 0 then
         Put ('0');
         return;
      end if;

      while Tmp > 0 loop
         Buf (Pos) := Character'Val (Character'Pos ('0') + Integer (Tmp mod 10));
         Tmp := Tmp / 10;
         exit when Tmp = 0;
         Pos := Pos - 1;
      end loop;

      Put (Buf (Pos .. Buf'Last));
   end Put_U64;

end PL011;
