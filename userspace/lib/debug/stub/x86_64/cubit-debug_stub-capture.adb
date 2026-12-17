------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code;

package body CuBit.Debug_Stub.Capture is

   function Entry_Stack_Offset return Unsigned_64 is (8);

   procedure Capture_Registers (Regs : out Register_Capture) is
      use System.Machine_Code;
   begin
      --  Inlined into Checkpoint: the unwinder starts at this RIP with these
      --  registers, and Checkpoint's CFI says where its caller's are.
      Asm ("lea 0(%%rip), %%rax" & ASCII.LF & ASCII.HT &
           "movq %%rax, %0" & ASCII.LF & ASCII.HT &
           "movq %%rsp, %1" & ASCII.LF & ASCII.HT &
           "movq %%rbp, %2" & ASCII.LF & ASCII.HT &
           "movq %%rbx, %3" & ASCII.LF & ASCII.HT &
           "movq %%r12, %4" & ASCII.LF & ASCII.HT &
           "movq %%r13, %5" & ASCII.LF & ASCII.HT &
           "movq %%r14, %6" & ASCII.LF & ASCII.HT &
           "movq %%r15, %7",
           Outputs => [Unsigned_64'Asm_Output ("=m", Regs.RIP),
                       Unsigned_64'Asm_Output ("=m", Regs.RSP),
                       Unsigned_64'Asm_Output ("=m", Regs.RBP),
                       Unsigned_64'Asm_Output ("=m", Regs.RBX),
                       Unsigned_64'Asm_Output ("=m", Regs.R12),
                       Unsigned_64'Asm_Output ("=m", Regs.R13),
                       Unsigned_64'Asm_Output ("=m", Regs.R14),
                       Unsigned_64'Asm_Output ("=m", Regs.R15)],
           Clobber => "rax",
           Volatile => True);
   end Capture_Registers;

end CuBit.Debug_Stub.Capture;
