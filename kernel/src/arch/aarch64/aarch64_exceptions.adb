------------------------------------------------------------------------------
--  CuBitOS — AArch64 Exception and IRQ Dispatch
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with AArch64_EL0_Frames;
with Boot_Diagnostics;
with GICv3;
with InterruptNumbers;
with Interrupts;
with PerCPUData;
with PL011;
with Process;
with Stackframe;

package body AArch64_Exceptions with SPARK_Mode => Off is

   --  Matches 288-byte frame built in vectors.S (exc_common)
   type Exception_Frame is record
      GPRs     : AArch64_EL0_Frames.GPR_Array;
      ELR_EL1  : Unsigned_64;
      SPSR_EL1 : Unsigned_64;
      SP_EL0   : Unsigned_64;
      ESR_EL1  : Unsigned_64;
      FAR_EL1  : Unsigned_64;
   end record with Convention => C;

   Vector_Curr_SPx_Sync  : constant Unsigned_64 := 4;
   Vector_Curr_SPx_IRQ   : constant Unsigned_64 := 5;
   Vector_Lower_A64_Sync : constant Unsigned_64 := 8;
   Vector_Lower_A64_IRQ  : constant Unsigned_64 := 9;
   Sync_Exception_Flag   : constant Unsigned_64 := 16#8000_0000#;
   User_Addr_Limit       : constant Unsigned_64 := 16#0000_8000_0000_0000#;

   function Try_User_Access_Fixup (ELR : Unsigned_64) return Unsigned_64
     with Import => True, Convention => C,
          External_Name => "aarch64_try_user_access_fixup";

   function Map_Sync_Vector (EC : Unsigned_64) return Unsigned_64 is
   begin
      case EC is
         when 16#20# | 16#21# | 16#24# | 16#25# =>
            return Unsigned_64 (InterruptNumbers.PAGE_FAULT) or Sync_Exception_Flag;
         when 16#00# | 16#0E# =>
            return Unsigned_64 (InterruptNumbers.INVALID_OPCODE) or Sync_Exception_Flag;
         when 16#3C# =>
            return Unsigned_64 (InterruptNumbers.BREAKPOINT) or Sync_Exception_Flag;
         when 16#30# | 16#31# | 16#32# | 16#33# | 16#34# | 16#35# =>
            return Unsigned_64 (InterruptNumbers.DEBUG) or Sync_Exception_Flag;
         when others =>
            return Unsigned_64 (InterruptNumbers.GENERAL_PROTECTION_FAULT) or Sync_Exception_Flag;
      end case;
   end Map_Sync_Vector;

   procedure Dispatch_Interrupt
     (Int_Num    : Unsigned_64;
      Error_Code : Unsigned_64;
      Frame      : Exception_Frame)
   is
      From_EL0 : constant Boolean := (Frame.SPSR_EL1 and 16#F#) = 0;
      Tid      : constant Process.ThreadID :=
        (if From_EL0 then PerCPUData.getCurrentThread else Process.NO_THREAD);
      SF       : aliased Stackframe.InterruptStackFrame :=
        (rax             => Frame.GPRs (0),
         rbx             => Frame.GPRs (19),
         rcx             => Frame.GPRs (3),
         rdx             => Frame.GPRs (2),
         rbp             => Frame.GPRs (29),
         rsi             => Frame.GPRs (1),
         rdi             => Frame.GPRs (0),
         r8              => Frame.GPRs (4),
         r9              => Frame.GPRs (5),
         r10             => Frame.GPRs (6),
         r11             => Frame.GPRs (20),
         r12             => Frame.GPRs (7),
         r13             => Frame.GPRs (21),
         r14             => Frame.GPRs (22),
         r15             => Frame.GPRs (23),
         interruptNumber => Int_Num,
         errorCode       => Error_Code,
         rip             => To_Address (Integer_Address (Frame.ELR_EL1)),
         cs              => (if From_EL0 then 3 else 0),
         rflags          => Frame.SPSR_EL1,
         rsp             => To_Address (Integer_Address (Frame.SP_EL0)),
         ss              => 0);
   begin
      if From_EL0 then
         AArch64_EL0_Frames.Save
           (T          => Tid,
            Gen        => Process.threadGenerationOf (Tid),
            GPRs       => Frame.GPRs,
            SP_EL0     => Frame.SP_EL0,
            ELR_EL1    => Frame.ELR_EL1,
            SPSR_EL1   => Frame.SPSR_EL1,
            Int_Num    => Int_Num,
            Error_Code => Error_Code);
      end if;
      Interrupts.interruptHandler (SF'Unchecked_Access);
      if From_EL0 then
         AArch64_EL0_Frames.Clear (Tid);
      end if;
   end Dispatch_Interrupt;

   procedure Handle_Exception
     (Vector_Kind : Unsigned_64;
      Frame_Addr  : System.Address)
   is
      Frame : Exception_Frame
        with Import, Address => Frame_Addr;
      EC    : constant Unsigned_64 := Shift_Right (Frame.ESR_EL1, 26) and 16#3F#;
   begin
      if Vector_Kind = Vector_Curr_SPx_IRQ or else Vector_Kind = Vector_Lower_A64_IRQ then
         declare
            IntID : constant Unsigned_32 := GICv3.Acknowledge;
         begin
            if IntID in 1020 .. 8191 then
               return;
            end if;
            Dispatch_Interrupt
              (Int_Num    => Unsigned_64 (IntID),
               Error_Code => 0,
               Frame      => Frame);
         end;
         return;
      end if;

      --  Kernel-mode Data Abort: first check inline user-access fixups,
      --  then forward user-address aborts to Process.kernelUserFault.
      if Vector_Kind = Vector_Curr_SPx_Sync and then EC = 16#25# then
         declare
            Fixup : constant Unsigned_64 := Try_User_Access_Fixup (Frame.ELR_EL1);
         begin
            if Fixup /= 0 then
               Frame.ELR_EL1 := Fixup;
               return;
            end if;
         end;
         if Frame.FAR_EL1 < User_Addr_Limit then
            Dispatch_Interrupt
              (Int_Num    => Unsigned_64 (InterruptNumbers.PAGE_FAULT) or Sync_Exception_Flag,
               Error_Code => Frame.ESR_EL1,
               Frame      => Frame);
            return;
         end if;
      end if;

      if Vector_Kind = Vector_Lower_A64_Sync then
         Dispatch_Interrupt
           (Int_Num    => Map_Sync_Vector (EC),
            Error_Code => Frame.ESR_EL1,
            Frame      => Frame);
         return;
      end if;

      PL011.Put_Line ("");
      PL011.Put ("UNHANDLED AARCH64 EXCEPTION kind=");
      PL011.Put_U64 (Vector_Kind);
      PL011.Put (" ELR=");
      PL011.Put_Hex64 (Frame.ELR_EL1);
      PL011.Put (" SPSR=");
      PL011.Put_Hex64 (Frame.SPSR_EL1);
      PL011.Put (" ESR=");
      PL011.Put_Hex64 (Frame.ESR_EL1);
      PL011.Put (" FAR=");
      PL011.Put_Hex64 (Frame.FAR_EL1);
      PL011.Put_Line ("");

      declare
         Hex : constant String := "0123456789ABCDEF";
         function H64 (V : Unsigned_64) return String is
            Buf : String (1 .. 18) := "0x0000000000000000";
            Tmp : Unsigned_64 := V;
         begin
            for I in reverse 3 .. 18 loop
               Buf (I) := Hex (Natural (Tmp and 16#F#) + 1);
               Tmp := Shift_Right (Tmp, 4);
            end loop;
            return Buf;
         end H64;
      begin
         Boot_Diagnostics.Emergency
           (System.Null_Address,
            "AArch64 exc " & H64 (Vector_Kind) &
            " ELR=" & H64 (Frame.ELR_EL1) &
            " ESR=" & H64 (Frame.ESR_EL1) &
            " FAR=" & H64 (Frame.FAR_EL1));
      end;

      loop
         Asm ("msr daifset, #15" & ASCII.LF & ASCII.HT & "wfi",
              Volatile => True);
      end loop;
   end Handle_Exception;

end AArch64_Exceptions;
