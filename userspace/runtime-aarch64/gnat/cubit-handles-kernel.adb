------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Kernel - AArch64 implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with CuBit.Call_Census;

package body CuBit.Handles.Kernel is

   function Call
     (Number : Unsigned_64;
      A0, A1, A2, A3, A4, A5, A6 : Unsigned_64 := 0) return Unsigned_64
   is
      LF     : constant Character := ASCII.LF;
      Result : Unsigned_64;
   begin
      CuBit.Call_Census.Note (Number);
      Asm
        ("mov x8, %1" & LF &
         "mov x0, %2" & LF &
         "mov x1, %3" & LF &
         "mov x2, %4" & LF &
         "mov x3, %5" & LF &
         "mov x4, %6" & LF &
         "mov x5, %7" & LF &
         "mov x6, %8" & LF &
         "svc #0"     & LF &
         "mov %0, x0",
         Outputs  => Unsigned_64'Asm_Output ("=&r", Result),
         Inputs   =>
           (Unsigned_64'Asm_Input ("r", Number),
            Unsigned_64'Asm_Input ("r", A0),
            Unsigned_64'Asm_Input ("r", A1),
            Unsigned_64'Asm_Input ("r", A2),
            Unsigned_64'Asm_Input ("r", A3),
            Unsigned_64'Asm_Input ("r", A4),
            Unsigned_64'Asm_Input ("r", A5),
            Unsigned_64'Asm_Input ("r", A6)),
         Clobber  => "x0, x1, x2, x3, x4, x5, x6, x7, x8, memory",
         Volatile => True);
      return Result;
   end Call;

   function Call_Registers
     (Handle   : Unsigned_64;
      Msg_Addr : System.Address) return Unsigned_64
   is
      Result : Unsigned_64;
      LF     : constant Character := ASCII.LF;
   begin
      CuBit.Call_Census.Note (Call_Endpoint);
      Asm
        ("mov x8, %1"        & LF &
         "mov x0, %2"        & LF &
         "ldr x1, [%3, #0]"  & LF &
         "mov x2, #1"        & LF &
         "ldr x3, [%3, #16]" & LF &
         "ldr x4, [%3, #24]" & LF &
         "ldr x5, [%3, #32]" & LF &
         "ldr x6, [%3, #40]" & LF &
         "svc #0"            & LF &
         "mov %0, x0"        & LF &
         "str x0, [%3, #0]"  & LF &
         "str x1, [%3, #8]"  & LF &
         "str x2, [%3, #16]" & LF &
         "str x3, [%3, #24]" & LF &
         "str x4, [%3, #32]" & LF &
         "str x5, [%3, #40]" & LF &
         "str x7, [%3, #48]",
         Outputs  => Unsigned_64'Asm_Output ("=&r", Result),
         Inputs   =>
           (Unsigned_64'Asm_Input ("r", Call_Endpoint),
            Unsigned_64'Asm_Input ("r", Handle),
            System.Address'Asm_Input ("r", Msg_Addr)),
         Clobber  => "x0, x1, x2, x3, x4, x5, x6, x7, x8, memory",
         Volatile => True);
      return Result;
   end Call_Registers;

   function Reply_Recv_Registers
     (Mode, Recv_EP     : Unsigned_64;
      Answer_At, Msg_At : System.Address) return Unsigned_64
   is
      Result : Unsigned_64;
      LF     : constant Character := ASCII.LF;
   begin
      CuBit.Call_Census.Note (Reply_Recv);
      Asm
        ("mov x8, %1"        & LF &
         "mov x0, %2"        & LF &
         "mov x1, %3"        & LF &
         "cbz %4, 1f"        & LF &
         "ldr x2, [%4, #0]"  & LF &
         "ldr x3, [%4, #16]" & LF &
         "ldr x4, [%4, #24]" & LF &
         "ldr x5, [%4, #32]" & LF &
         "ldr x6, [%4, #40]" & LF &
         "1:"                & LF &
         "svc #0"            & LF &
         "mov %0, x0"        & LF &
         "cmn x0, #5"        & LF &
         "b.hs 2f"           & LF &
         "str x1, [%5, #0]"  & LF &
         "str x2, [%5, #8]"  & LF &
         "str x3, [%5, #16]" & LF &
         "str x4, [%5, #24]" & LF &
         "str x5, [%5, #32]" & LF &
         "str x6, [%5, #40]" & LF &
         "str x7, [%5, #48]" & LF &
         "2:",
         Outputs  => Unsigned_64'Asm_Output ("=&r", Result),
         Inputs   =>
           (Unsigned_64'Asm_Input ("r", Reply_Recv),
            Unsigned_64'Asm_Input ("r", Mode),
            Unsigned_64'Asm_Input ("r", Recv_EP),
            System.Address'Asm_Input ("r", Answer_At),
            System.Address'Asm_Input ("r", Msg_At)),
         Clobber  => "x0, x1, x2, x3, x4, x5, x6, x7, x8, cc, memory",
         Volatile => True);
      return Result;
   end Reply_Recv_Registers;

end CuBit.Handles.Kernel;
