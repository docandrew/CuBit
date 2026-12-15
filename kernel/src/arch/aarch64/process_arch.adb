-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- AArch64 implementation of Process_Arch.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Util;

package body Process_Arch is

    function Detect_FPU_Save return FPU_Save_Kind is
    begin
        --  AArch64 uses NEON/FP state (32x128-bit Q regs + FPCR/FPSR).
        return Use_FXSAVE;
    end Detect_FPU_Save;

    function FPU_Save_Banner (Mode : FPU_Save_Kind) return String is
        pragma Unreferenced (Mode);
    begin
        return "Process: user FP/SIMD state initialized (AArch64)";
    end FPU_Save_Banner;

    procedure Initialize_FPU_State (State : out Process.FPUState) is
    begin
        State := [others => 0];
    end Initialize_FPU_State;

    function Kernel_CS return Unsigned_64 is (0);
    function Kernel_SS return Unsigned_64 is (0);
    function Kernel_Flags return Unsigned_64 is (16#5#);
    function User_CS return Unsigned_64 is (3);
    function User_SS return Unsigned_64 is (0);
    function User_Flags return Unsigned_64 is (0);

    aarch64Forkret : Util.Symbol
      with Import => True, Convention => C, External_Name => "aarch64_forkret";

    procedure Setup_Initial_Switch_Context
      (Thr                : in out Process.Thread;
       Start_Addr         : System.Address;
       Interrupt_Ret_Addr : System.Address)
    is
        pragma Unreferenced (Start_Addr);
        Switch_Frame_Bytes : constant Storage_Offset := 112;
        Frame_Addr : constant System.Address :=
          Thr.kernelStack.interruptFrame'Address - Switch_Frame_Bytes;
        LR_Slot : Unsigned_64
          with Import, Address => Frame_Addr + 88;
        Ignore : System.Address;
        pragma Unreferenced (Ignore);
    begin
        Ignore := Util.memset (Frame_Addr, 0, Switch_Frame_Bytes);
        LR_Slot := Unsigned_64 (To_Integer (aarch64Forkret'Address));
        Thr.kernelStack.returnAddress := Interrupt_Ret_Addr;
        Thr.context := Frame_Addr;
    end Setup_Initial_Switch_Context;

    -- Embedded AArch64 EL0 bootstrap stub for createFirstProcess:
    --   mov x8, #8; svc #0; mov x0, #0; mov x8, #7; svc #0; b .
    type Init_Stub_Words is array (1 .. 6) of Unsigned_32;
    AArch64_Init_Stub : aliased constant Init_Stub_Words :=
      [16#D2800108#, 16#D4000001#, 16#D2800000#,
       16#D28000E8#, 16#D4000001#, 16#14000000#];

    procedure Get_First_Process_Image
      (Addr : out System.Address;
       Size : out Storage_Count)
    is
    begin
        Addr := AArch64_Init_Stub'Address;
        Size := Storage_Count (AArch64_Init_Stub'Size / 8);
    end Get_First_Process_Image;

    procedure Rewind_Syscall_Entry
      (Caller      : Process.ThreadID;
       Syscall_Num : Unsigned_64)
    is
    begin
        --  Rewind ELR_EL1 by 4 bytes (size of A64 SVC #0) and restore the
        --  syscall number in interruptNumber so re-entry re-invokes Syscall_Num.
        Process.threadtab (Caller).kernelStack.interruptFrame.rip :=
          Process.threadtab (Caller).kernelStack.interruptFrame.rip - 4;
        Process.threadtab (Caller).kernelStack.interruptFrame.interruptNumber :=
          Syscall_Num;
    end Rewind_Syscall_Entry;

end Process_Arch;
