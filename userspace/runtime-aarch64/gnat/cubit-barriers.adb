------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;

package body CuBit.Barriers with SPARK_Mode => Off is

   procedure Full_Barrier is
   begin
      Asm ("dsb sy", Clobber => "memory", Volatile => True);
   end Full_Barrier;

   procedure Read_Barrier is
   begin
      Asm ("dsb ld", Clobber => "memory", Volatile => True);
   end Read_Barrier;

   procedure Write_Barrier is
   begin
      Asm ("dsb st", Clobber => "memory", Volatile => True);
   end Write_Barrier;

   procedure Compiler_Barrier is
   begin
      Asm ("", Clobber => "memory", Volatile => True);
   end Compiler_Barrier;

   procedure Pause is
   begin
      Asm ("yield", Volatile => True);
   end Pause;

   function MMIO_Read8 (Addr : System.Address) return Unsigned_8 is
      Value : Unsigned_8;
   begin
      Asm ("ldrb %w0, [%1]",
           Outputs  => Unsigned_8'Asm_Output ("=r", Value),
           Inputs   => System.Address'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Value;
   end MMIO_Read8;

   procedure MMIO_Write8 (Addr : System.Address; Value : Unsigned_8) is
   begin
      Asm ("strb %w0, [%1]",
           Inputs   => [Unsigned_8'Asm_Input ("r", Value),
                        System.Address'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end MMIO_Write8;

   function MMIO_Read16 (Addr : System.Address) return Unsigned_16 is
      Value : Unsigned_16;
   begin
      Asm ("ldrh %w0, [%1]",
           Outputs  => Unsigned_16'Asm_Output ("=r", Value),
           Inputs   => System.Address'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Value;
   end MMIO_Read16;

   procedure MMIO_Write16 (Addr : System.Address; Value : Unsigned_16) is
   begin
      Asm ("strh %w0, [%1]",
           Inputs   => [Unsigned_16'Asm_Input ("r", Value),
                        System.Address'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end MMIO_Write16;

   function MMIO_Read32 (Addr : System.Address) return Unsigned_32 is
      Value : Unsigned_32;
   begin
      Asm ("ldr %w0, [%1]",
           Outputs  => Unsigned_32'Asm_Output ("=r", Value),
           Inputs   => System.Address'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Value;
   end MMIO_Read32;

   procedure MMIO_Write32 (Addr : System.Address; Value : Unsigned_32) is
   begin
      Asm ("str %w0, [%1]",
           Inputs   => [Unsigned_32'Asm_Input ("r", Value),
                        System.Address'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end MMIO_Write32;

   function MMIO_Read64 (Addr : System.Address) return Unsigned_64 is
      Value : Unsigned_64;
   begin
      Asm ("ldr %0, [%1]",
           Outputs  => Unsigned_64'Asm_Output ("=r", Value),
           Inputs   => System.Address'Asm_Input ("r", Addr),
           Clobber  => "memory",
           Volatile => True);
      return Value;
   end MMIO_Read64;

   procedure MMIO_Write64 (Addr : System.Address; Value : Unsigned_64) is
   begin
      Asm ("str %0, [%1]",
           Inputs   => [Unsigned_64'Asm_Input ("r", Value),
                        System.Address'Asm_Input ("r", Addr)],
           Clobber  => "memory",
           Volatile => True);
   end MMIO_Write64;

end CuBit.Barriers;
