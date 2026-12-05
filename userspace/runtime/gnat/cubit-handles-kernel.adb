------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Kernel - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with CuBit.Call_Census;

package body CuBit.Handles.Kernel is

   --  The syscall instruction clobbers RCX and R11; the kernel entry moves
   --  R10 to RCX for the fourth argument and reads the seventh from R12.
   function Call
     (Number : Unsigned_64;
      A0, A1, A2, A3, A4, A5, A6 : Unsigned_64 := 0) return Unsigned_64
   is
      Result : Unsigned_64;
   begin
      CuBit.Call_Census.Note (Number);
      Asm
        ("mov %5, %%r10" & ASCII.LF &
         "mov %6, %%r8" & ASCII.LF &
         "mov %7, %%r9" & ASCII.LF &
         "mov %8, %%r12" & ASCII.LF & "syscall",
         Outputs => Unsigned_64'Asm_Output ("=a", Result),
         Inputs =>
           (Unsigned_64'Asm_Input ("a", Number),
            Unsigned_64'Asm_Input ("D", A0),
            Unsigned_64'Asm_Input ("S", A1),
            Unsigned_64'Asm_Input ("d", A2),
            Unsigned_64'Asm_Input ("rm", A3),
            Unsigned_64'Asm_Input ("rm", A4),
            Unsigned_64'Asm_Input ("rm", A5),
            Unsigned_64'Asm_Input ("rm", A6)),
         Clobber => "r10, r8, r9, r12, rcx, r11, memory",
         Volatile => True);
      return Result;
   end Call;

   function Call_Registers
     (Handle   : Unsigned_64;
      Msg_Addr : System.Address) return Unsigned_64
   is
      Result    : Unsigned_64;
      Dummy_RDI : Unsigned_64;
      pragma Warnings (Off, Dummy_RDI);
      LF : constant Character := ASCII.LF;
   begin
      CuBit.Call_Census.Note (Call_Endpoint);
      Asm
        ("movq 0(%%rbx), %%rsi" & LF &
         "movl $1, %%edx" & LF &
         "movq 16(%%rbx), %%r10" & LF &
         "movq 24(%%rbx), %%r8" & LF &
         "movq 32(%%rbx), %%r9" & LF &
         "movq 40(%%rbx), %%r12" & LF &
         "syscall" & LF &
         "movq %%rax, 0(%%rbx)" & LF &
         "movq %%rdi, 8(%%rbx)" & LF &
         "movq %%rsi, 16(%%rbx)" & LF &
         "movq %%rdx, 24(%%rbx)" & LF &
         "movq %%r8, 32(%%rbx)" & LF &
         "movq %%r9, 40(%%rbx)" & LF &
         "movq %%r12, 48(%%rbx)",
         Outputs =>
           (Unsigned_64'Asm_Output ("=a", Result),
            Unsigned_64'Asm_Output ("=D", Dummy_RDI)),
         Inputs =>
           (Unsigned_64'Asm_Input ("a", Call_Endpoint),
            Unsigned_64'Asm_Input ("D", Handle),
            System.Address'Asm_Input ("b", Msg_Addr)),
         Clobber => "rsi, rdx, rcx, r8, r9, r10, r11, r12, memory",
         Volatile => True);
      return Result;
   end Call_Registers;

   function Reply_Recv_Registers
     (Mode, Recv_EP     : Unsigned_64;
      Answer_At, Msg_At : System.Address) return Unsigned_64
   is
      Result    : Unsigned_64;
      Dummy_RDI : Unsigned_64;
      Dummy_RSI : Unsigned_64;
      Dummy_RCX : Unsigned_64;
      pragma Warnings (Off, Dummy_RDI);
      pragma Warnings (Off, Dummy_RSI);
      pragma Warnings (Off, Dummy_RCX);
      LF : constant Character := ASCII.LF;
   begin
      CuBit.Call_Census.Note (Reply_Recv);
      Asm
        ("testq %%rcx, %%rcx" & LF &
         "jz 1f" & LF &
         "movq 0(%%rcx), %%rdx" & LF &
         "movq 16(%%rcx), %%r10" & LF &
         "movq 24(%%rcx), %%r8" & LF &
         "movq 32(%%rcx), %%r9" & LF &
         "movq 40(%%rcx), %%r12" & LF &
         "1:" & LF &
         "syscall" & LF &
         "cmpq $-5, %%rax" & LF &
         "jae 2f" & LF &
         "movq %%rdi, 0(%%rbx)" & LF &
         "movq %%rsi, 8(%%rbx)" & LF &
         "movq %%rdx, 16(%%rbx)" & LF &
         "movq %%r8, 24(%%rbx)" & LF &
         "movq %%r9, 32(%%rbx)" & LF &
         "movq %%r10, 40(%%rbx)" & LF &
         "movq %%r12, 48(%%rbx)" & LF &
         "2:",
         Outputs =>
           (Unsigned_64'Asm_Output ("=a", Result),
            Unsigned_64'Asm_Output ("=D", Dummy_RDI),
            Unsigned_64'Asm_Output ("=S", Dummy_RSI),
            Unsigned_64'Asm_Output ("=c", Dummy_RCX)),
         Inputs =>
           (Unsigned_64'Asm_Input ("a", Reply_Recv),
            Unsigned_64'Asm_Input ("D", Mode),
            Unsigned_64'Asm_Input ("S", Recv_EP),
            System.Address'Asm_Input ("c", Answer_At),
            System.Address'Asm_Input ("b", Msg_At)),
         Clobber => "rdx, r8, r9, r10, r11, r12, cc, memory",
         Volatile => True);
      return Result;
   end Reply_Recv_Registers;

end CuBit.Handles.Kernel;
