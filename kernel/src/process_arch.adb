-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- x86-64 implementation of Process_Arch.
-------------------------------------------------------------------------------
pragma Ada_2022;
with CPUID;
with Segment;
with TextIO;
with Util;
with x86;

package body Process_Arch is

    function Detect_FPU_Save return FPU_Save_Kind is
        eax, ebx, ecx, edx : Unsigned_32;
        XSAVEOPT_BIT : constant Unsigned_32 := 1;
    begin
        if (x86.getCR4 and x86.CR4_OSXSAVE) = 0 then
            return Use_FXSAVE;
        end if;
        --  CPUID 0Dh.0 EBX: bytes the enabled components need.
        CPUID.cpuid (16#D#, 0, eax, ebx, ecx, edx);
        if ebx = 0 or else ebx > Process.XSAVE_AREA_BYTES then
            TextIO.println ("Process: XSAVE area too large; FXSAVE only");
            return Use_FXSAVE;
        end if;
        CPUID.cpuid (16#D#, 1, eax, ebx, ecx, edx);
        return (if (eax and XSAVEOPT_BIT) /= 0 then Use_XSAVEOPT else Use_XSAVE);
    end Detect_FPU_Save;

    function FPU_Save_Banner (Mode : FPU_Save_Kind) return String is
    begin
        return "Process: user FP/SIMD state saved with " &
          (case Mode is
               when Use_XSAVEOPT => "XSAVEOPT",
               when Use_XSAVE    => "XSAVE",
               when Use_FXSAVE   => "FXSAVE");
    end FPU_Save_Banner;

    procedure Initialize_FPU_State (State : out Process.FPUState) is
    begin
        State := [others => 0];

        -- x87 control word 16#037F# at byte offset 0.
        State (1) := 16#7F#;
        State (2) := 16#03#;

        -- MXCSR architectural reset value 16#0000_1F80# at byte offset 24.
        State (25) := 16#80#;
        State (26) := 16#1F#;
    end Initialize_FPU_State;

    function Kernel_CS return Unsigned_64 is
      (Segment.GDTOffset'Enum_Rep (Segment.GDT_OFFSET_KERNEL_CODE) or 0);

    function Kernel_SS return Unsigned_64 is
      (Segment.GDTOffset'Enum_Rep (Segment.GDT_OFFSET_KERNEL_DATA) or 0);

    function Kernel_Flags return Unsigned_64 is (x86.FLAGS_INTERRUPT);

    function User_CS return Unsigned_64 is
      (Segment.GDTOffset'Enum_Rep (Segment.GDT_OFFSET_USER_CODE) or 3);

    function User_SS return Unsigned_64 is
      (Segment.GDTOffset'Enum_Rep (Segment.GDT_OFFSET_USER_DATA) or 3);

    function User_Flags return Unsigned_64 is (x86.FLAGS_INTERRUPT);

    procedure Setup_Initial_Switch_Context
      (Thr                : in out Process.Thread;
       Start_Addr         : System.Address;
       Interrupt_Ret_Addr : System.Address)
    is
    begin
        Thr.kernelStack.returnAddress := Interrupt_Ret_Addr;
        Thr.kernelStack.context       := (rip => Start_Addr, others => 0);
        Thr.context                   := Thr.kernelStack.context'Address;
    end Setup_Initial_Switch_Context;

    initBinaryStart : Util.Symbol with
      Import => True, External_Name => "_binary_build_init_bin_start";

    initBinarySize : Util.Symbol with
      Import => True, External_Name => "_binary_build_init_bin_size";

    procedure Get_First_Process_Image
      (Addr : out System.Address;
       Size : out Storage_Count)
    is
    begin
        Addr := initBinaryStart'Address;
        Size := Storage_Count (Util.addrToNum (initBinarySize'Address));
    end Get_First_Process_Image;

    procedure Rewind_Syscall_Entry
      (Caller      : Process.ThreadID;
       Syscall_Num : Unsigned_64)
    is
    begin
        -- Rewind user RIP by 2 bytes (size of x86-64 SYSCALL opcode 0F 05) so
        -- whether this thread resumes in Kernel B via interruptReturn or returns
        -- to user mode after a Layer-1 abort-back in Kernel A, it cleanly
        -- re-executes SYSCALL with its original RAX and argument registers.
        Process.threadtab (Caller).kernelStack.interruptFrame.rip :=
          Process.threadtab (Caller).kernelStack.interruptFrame.rip - 2;
        Process.threadtab (Caller).kernelStack.interruptFrame.rax := Syscall_Num;
    end Rewind_Syscall_Entry;

end Process_Arch;
