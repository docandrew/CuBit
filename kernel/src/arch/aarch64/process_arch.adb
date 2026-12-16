-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- AArch64 implementation of Process_Arch.
-------------------------------------------------------------------------------
pragma Ada_2022;
with AArch64_EL0_Frames;
with Stackframe;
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

    aarch64HotswapContRet : Util.Symbol
      with Import => True, Convention => C, External_Name => "aarch64_hotswap_cont_ret";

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

    procedure Setup_Continuation_Switch_Context
      (Thr                : in out Process.Thread;
       Target_Addr        : System.Address;
       Interrupt_Ret_Addr : System.Address)
    is
        --  Check for IRQ/sync-preempted EL0 extra-regs snapshot (Tag = 2 at
        --  kernelStackBase + 16 + 272). Convert to InterruptStackFrame with
        --  ss = 2 so interruptReturn (.L_return_el0_regs) restores all 31 GPRs.
        Base_Plus_16 : constant System.Address :=
          Thr.kernelStackTop - 8192 + 16;
        Tag : Unsigned_64 with Import, Address => Base_Plus_16 + 272;

        Switch_Frame_Bytes : constant Storage_Offset := 112;
        Frame_Addr : constant System.Address :=
          Thr.kernelStack.interruptFrame'Address - Switch_Frame_Bytes;
        X19_Slot : Unsigned_64
          with Import, Address => Frame_Addr + 0;
        LR_Slot  : Unsigned_64
          with Import, Address => Frame_Addr + 88;
        Ignore   : System.Address;
        pragma Unreferenced (Ignore);
    begin
        if Tag = 2 then
            declare
                X0_Slot   : Unsigned_64 with Import, Address => Base_Plus_16 + 0;
                ELR_Slot  : Unsigned_64 with Import, Address => Base_Plus_16 + 248;
                SPSR_Slot : Unsigned_64 with Import, Address => Base_Plus_16 + 256;
                SP0_Slot  : Unsigned_64 with Import, Address => Base_Plus_16 + 264;
            begin
                Thr.kernelStack.interruptFrame := (
                    rax    => X0_Slot,
                    rip    => To_Address (Integer_Address (ELR_Slot)),
                    rflags => SPSR_Slot,
                    rsp    => To_Address (Integer_Address (SP0_Slot)),
                    cs     => 3,
                    ss     => 2,
                    others => 0);
            end;
        end if;

        Thr.kernelStack.canary := Process.KSTACK_CANARY;
        Ignore := Util.memset (Frame_Addr, 0, Switch_Frame_Bytes);
        X19_Slot := Unsigned_64 (To_Integer (Target_Addr));
        LR_Slot  := Unsigned_64 (To_Integer (aarch64HotswapContRet'Address));
        Thr.kernelStack.returnAddress := Interrupt_Ret_Addr;
        Thr.context := Frame_Addr;
    end Setup_Continuation_Switch_Context;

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
        --  Rewind ELR_EL1 by 4 bytes (size of A64 SVC #0), restore the
        --  syscall number in interruptNumber, and mark ss = 1 so both
        --  syscallReturn and interruptReturn (.L_return_el0_regs) restore
        --  x0..x6 and x8 intact.
        Process.threadtab (Caller).kernelStack.interruptFrame.rip :=
          Process.threadtab (Caller).kernelStack.interruptFrame.rip - 4;
        Process.threadtab (Caller).kernelStack.interruptFrame.interruptNumber :=
          Syscall_Num;
        Process.threadtab (Caller).kernelStack.interruptFrame.ss := 1;
    end Rewind_Syscall_Entry;

    function Debug_General_Set return Debug_ABI.Register_Set is
      (Debug_ABI.General_AArch64);

    function Debug_General_Bytes return Unsigned_64 is
      (Debug_ABI.AArch64_General_Bytes);

    procedure Export_Debug_General
      (T     : Process.ThreadID;
       Block : out Debug_General_Block)
    is
        use Debug_ABI;
        Thr : constant Process.Thread_Table.Element_Ref := Process.threadtab (T);
        F : Stackframe.InterruptStackFrame renames Thr.kernelStack.interruptFrame;
        Saved : AArch64_EL0_Frames.Saved_Frame;
        Has_Saved : Boolean;
        function Pos (R : AArch64_General_Register) return Natural is
          (AArch64_General_Register'Pos (R)) with Inline;
    begin
        Block := [others => 0];
        AArch64_EL0_Frames.Get (T, Process.threadGenerationOf (T), Saved, Has_Saved);
        if Has_Saved then
            for I in 0 .. 30 loop
                Block (I) := Saved.GPRs (I);
            end loop;
            Block (Pos (SP))           := Saved.SP_EL0;
            Block (Pos (PC))           := Saved.ELR_EL1;
            Block (Pos (PSTATE))       := Saved.SPSR_EL1;
            Block (Pos (TPIDR_EL0))    := Thr.fsBase;
            Block (Pos (Saved_Frame))  := Unsigned_64 (Frame_Kind'Enum_Rep (Interrupt));
            Block (Pos (Frame_Detail)) := Saved.Int_Num;
            Block (Pos (Error_Code))   := Saved.Error_Code;
        elsif F.errorCode = System_Call_Frame_Tag then
            --  syscall_entry.S saves all 31 GPRs at kernelStackBase + 16
            --  (Tag = 1 at +272). Use F for x0..x7 / x19..x23 / x29 unless the
            --  syscall is marked rewound (ss = 1), and read x8..x18, x24..x28,
            --  x30 from the snapshot when Tag = 1.
            declare
                Base_Plus_16 : constant System.Address :=
                  Thr.kernelStackTop - 8192 + 16;
                type Snap_GPRs is array (0 .. 30) of Unsigned_64;
                Snap : Snap_GPRs with Import, Address => Base_Plus_16;
                Tag  : Unsigned_64 with Import, Address => Base_Plus_16 + 272;
            begin
                if F.ss = 1 and then Tag = 1 then
                    for I in 0 .. 7 loop
                        Block (I) := Snap (I);
                    end loop;
                else
                    Block (Pos (X0)) := F.rax;
                    Block (Pos (X1)) := F.rsi;
                    Block (Pos (X2)) := F.rdx;
                    Block (Pos (X3)) := F.rcx;
                    Block (Pos (X4)) := F.r8;
                    Block (Pos (X5)) := F.r9;
                    Block (Pos (X6)) := F.r10;
                    Block (Pos (X7)) := F.r12;
                end if;
                if Tag = 1 then
                    for I in 8 .. 18 loop
                        Block (I) := Snap (I);
                    end loop;
                    for I in 24 .. 28 loop
                        Block (I) := Snap (I);
                    end loop;
                    Block (Pos (X30)) := Snap (30);
                end if;
                Block (Pos (X19)) := F.rbx;
                Block (Pos (X20)) := F.r11;
                Block (Pos (X21)) := F.r13;
                Block (Pos (X22)) := F.r14;
                Block (Pos (X23)) := F.r15;
                Block (Pos (X29)) := F.rbp;
                Block (Pos (SP))           := Unsigned_64 (To_Integer (F.rsp));
                Block (Pos (PC))           := Unsigned_64 (To_Integer (F.rip));
                Block (Pos (PSTATE))       := F.rflags;
                Block (Pos (TPIDR_EL0))    := Thr.fsBase;
                Block (Pos (Saved_Frame))  := Unsigned_64 (Frame_Kind'Enum_Rep (System_Call));
                Block (Pos (Frame_Detail)) := F.interruptNumber;
                Block (Pos (Error_Code))   := 0;
            end;
        elsif F.ss = 2 then
            --  IRQ/sync-preempted EL0 frame preserved across hot-swap in
            --  kernelStackBase + 16 (Tag = 2).
            declare
                Base_Plus_16 : constant System.Address :=
                  Thr.kernelStackTop - 8192 + 16;
                type Snap_GPRs is array (0 .. 30) of Unsigned_64;
                Snap : Snap_GPRs with Import, Address => Base_Plus_16;
                Tag  : Unsigned_64 with Import, Address => Base_Plus_16 + 272;
            begin
                if Tag = 2 then
                    for I in 0 .. 30 loop
                        Block (I) := Snap (I);
                    end loop;
                else
                    Block (Pos (X0))  := F.rax;
                    Block (Pos (X1))  := F.rsi;
                    Block (Pos (X2))  := F.rdx;
                    Block (Pos (X3))  := F.rcx;
                    Block (Pos (X4))  := F.r8;
                    Block (Pos (X5))  := F.r9;
                    Block (Pos (X6))  := F.r10;
                    Block (Pos (X7))  := F.r12;
                    Block (Pos (X19)) := F.rbx;
                    Block (Pos (X20)) := F.r11;
                    Block (Pos (X21)) := F.r13;
                    Block (Pos (X22)) := F.r14;
                    Block (Pos (X23)) := F.r15;
                    Block (Pos (X29)) := F.rbp;
                end if;
                Block (Pos (SP))           := Unsigned_64 (To_Integer (F.rsp));
                Block (Pos (PC))           := Unsigned_64 (To_Integer (F.rip));
                Block (Pos (PSTATE))       := F.rflags;
                Block (Pos (TPIDR_EL0))    := Thr.fsBase;
                Block (Pos (Saved_Frame))  := Unsigned_64 (Frame_Kind'Enum_Rep (Interrupt));
                Block (Pos (Frame_Detail)) := F.interruptNumber;
                Block (Pos (Error_Code))   := F.errorCode;
            end;
        elsif F.errorCode = Initial_Frame_Tag then
            Block (Pos (X0))           := F.rdi;
            Block (Pos (X1))           := F.rsi;
            Block (Pos (SP))           := Unsigned_64 (To_Integer (F.rsp));
            Block (Pos (PC))           := Unsigned_64 (To_Integer (F.rip));
            Block (Pos (PSTATE))       := F.rflags;
            Block (Pos (TPIDR_EL0))    := Thr.fsBase;
            Block (Pos (Saved_Frame))  := Unsigned_64 (Frame_Kind'Enum_Rep (Not_Yet_Run));
            Block (Pos (Frame_Detail)) := 0;
            Block (Pos (Error_Code))   := 0;
        else
            Block (Pos (X0))           := F.rax;
            Block (Pos (X1))           := F.rsi;
            Block (Pos (X2))           := F.rdx;
            Block (Pos (X3))           := F.rcx;
            Block (Pos (X4))           := F.r8;
            Block (Pos (X5))           := F.r9;
            Block (Pos (X6))           := F.r10;
            Block (Pos (X7))           := F.r12;
            Block (Pos (X19))          := F.rbx;
            Block (Pos (X20))          := F.r11;
            Block (Pos (X21))          := F.r13;
            Block (Pos (X22))          := F.r14;
            Block (Pos (X23))          := F.r15;
            Block (Pos (X29))          := F.rbp;
            Block (Pos (SP))           := Unsigned_64 (To_Integer (F.rsp));
            Block (Pos (PC))           := Unsigned_64 (To_Integer (F.rip));
            Block (Pos (PSTATE))       := F.rflags;
            Block (Pos (TPIDR_EL0))    := Thr.fsBase;
            Block (Pos (Saved_Frame))  := Unsigned_64 (Frame_Kind'Enum_Rep (Interrupt));
            Block (Pos (Frame_Detail)) := F.interruptNumber;
            Block (Pos (Error_Code))   := F.errorCode;
        end if;
    end Export_Debug_General;

end Process_Arch;
