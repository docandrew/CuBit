-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
--
-- Architecture-specific process/thread context, FPU, initial image, and
-- syscall-rewind helpers shared by Process and Hotswap_Quiesce.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with Debug_ABI;
with Process;

package Process_Arch is

    type FPU_Save_Kind is (Use_FXSAVE, Use_XSAVE, Use_XSAVEOPT);

    function Detect_FPU_Save return FPU_Save_Kind;
    function FPU_Save_Banner (Mode : FPU_Save_Kind) return String;
    procedure Initialize_FPU_State (State : out Process.FPUState);

    function Kernel_CS return Unsigned_64;
    function Kernel_SS return Unsigned_64;
    function Kernel_Flags return Unsigned_64;
    function User_CS return Unsigned_64;
    function User_SS return Unsigned_64;
    function User_Flags return Unsigned_64;

    procedure Setup_Initial_Switch_Context
      (Thr                : in out Process.Thread;
       Start_Addr         : System.Address;
       Interrupt_Ret_Addr : System.Address);

    procedure Setup_Continuation_Switch_Context
      (Thr                : in out Process.Thread;
       Target_Addr        : System.Address;
       Interrupt_Ret_Addr : System.Address);

    procedure Get_First_Process_Image
      (Addr : out System.Address;
       Size : out Storage_Count);

    procedure Rewind_Syscall_Entry
      (Caller      : Process.ThreadID;
       Syscall_Num : Unsigned_64);

    Max_Debug_General_Words : constant := Debug_ABI.AArch64_General_Words;
    type Debug_General_Block is array (0 .. Max_Debug_General_Words - 1) of Unsigned_64;

    function Debug_General_Set return Debug_ABI.Register_Set;
    function Debug_General_Bytes return Unsigned_64;

    procedure Export_Debug_General
      (T     : Process.ThreadID;
       Block : out Debug_General_Block);

end Process_Arch;
