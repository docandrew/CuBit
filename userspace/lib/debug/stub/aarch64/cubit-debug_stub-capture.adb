------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;

package body CuBit.Debug_Stub.Capture is

   function Entry_Stack_Offset return Unsigned_64 is (0);

   procedure Capture_Registers (Regs : out Register_Capture) is
      use System.Machine_Code;
   begin
      --  Inlined into Checkpoint: capture live PC (RIP slot), SP (RSP slot),
      --  frame pointer x29 (RBP slot), link register x30 (RBX slot), and
      --  callee-saved x19..x22 (R12..R15 slots) for DWARF unwinding.
      Asm ("adr x9, ." & ASCII.LF & ASCII.HT &
           "mov x10, sp" & ASCII.LF & ASCII.HT &
           "str x9, %0" & ASCII.LF & ASCII.HT &
           "str x10, %1" & ASCII.LF & ASCII.HT &
           "str x29, %2" & ASCII.LF & ASCII.HT &
           "str x30, %3" & ASCII.LF & ASCII.HT &
           "str x19, %4" & ASCII.LF & ASCII.HT &
           "str x20, %5" & ASCII.LF & ASCII.HT &
           "str x21, %6" & ASCII.LF & ASCII.HT &
           "str x22, %7",
           Outputs  => [Unsigned_64'Asm_Output ("=m", Regs.RIP),
                        Unsigned_64'Asm_Output ("=m", Regs.RSP),
                        Unsigned_64'Asm_Output ("=m", Regs.RBP),
                        Unsigned_64'Asm_Output ("=m", Regs.RBX),
                        Unsigned_64'Asm_Output ("=m", Regs.R12),
                        Unsigned_64'Asm_Output ("=m", Regs.R13),
                        Unsigned_64'Asm_Output ("=m", Regs.R14),
                        Unsigned_64'Asm_Output ("=m", Regs.R15)],
           Clobber  => "x9, x10",
           Volatile => True);
   end Capture_Registers;

end CuBit.Debug_Stub.Capture;
