pragma Ada_2022;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Monotonic;
with CuBit.System_Facts;
with System.Machine_Code;

package body CuBit.Waits is

   Microseconds_Per_Millisecond : constant := 1_000;
   use type Milliseconds;

   --  Convert an absolute monotonic millisecond deadline to microseconds for
   --  Notification_ABI.Wait_One (preserving Now and Forever sentinels).
   function To_Microseconds (Deadline : Milliseconds) return Microseconds is
     (if Deadline = Now_Ms then Now_Us
      elsif Deadline = Forever_Ms then Forever_Us
      elsif Unsigned_64 (Deadline) > (NA.Forever - 1) / Microseconds_Per_Millisecond
      then Forever_Us
      else Microseconds (Unsigned_64 (Deadline) * Microseconds_Per_Millisecond));

   function Wait_Activity
     (Deadline : Milliseconds; Notice_Address : Unsigned_64 := 0) return Unsigned_64 is
     (CuBit.Kernel_Calls.Call
        (CuBit.Kernel_ABI.Wait_One, NA.Endpoint_Activity, 0, Notice_Address,
         Unsigned_64 (To_Microseconds (Deadline))));

   function Wait_Activity_Until
     (Instant : Microseconds; Notice_Address : Unsigned_64 := 0) return Unsigned_64 is
     (CuBit.Kernel_Calls.Call
        (CuBit.Kernel_ABI.Wait_One, NA.Endpoint_Activity, 0, Notice_Address,
         Unsigned_64 (Instant)));

   procedure Sleep_Until (Instant : Microseconds) is
      Ignore : constant Unsigned_64 :=
        CuBit.Kernel_Calls.Call
          (CuBit.Kernel_ABI.Wait_One, NA.Timer, 0, 0, Unsigned_64 (Instant));
   begin
      null;
   end Sleep_Until;

   function Sleep_For (Milliseconds : Unsigned_64) return Unsigned_64 is
      Now_Us_Word : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
   begin
      if Milliseconds = 0 or else Now_Us_Word = CuBit.Monotonic.Unavailable_Us
        or else Milliseconds > (Unsigned_64'Last - Now_Us_Word) / Microseconds_Per_Millisecond
      then
         return 0;
      end if;
      Sleep_Until (Microseconds (Now_Us_Word + Milliseconds * Microseconds_Per_Millisecond));
      return 0;
   end Sleep_For;

   procedure Sleep_For (Milliseconds : Unsigned_64) is
      Ignore : constant Unsigned_64 := Sleep_For (Milliseconds);
   begin
      null;
   end Sleep_For;

   function Private_Result (Result : Unsigned_64) return Unsigned_64 is
     (if Result = NA.Woken then Futex_Woken
      elsif Result = NA.Retry then Futex_Retry
      elsif Result = NA.Timed_Out then Futex_Timed_Out
      else Futex_Fault);

   function Private_Wait
     (Word, Expected : Unsigned_64; Deadline : Milliseconds) return Unsigned_64 is
     (Private_Result
        (CuBit.Kernel_Calls.Call (CuBit.Kernel_ABI.Wait_One, NA.Private_Word, Word, Expected,
                                  Unsigned_64 (To_Microseconds (Deadline)))));

   --  A private Wake: how many, or Wake_Refused for a malformed word.
   function Private_Wake_Result (Result : Unsigned_64) return Unsigned_64 is
     (if NA.Is_Status (Result) then Wake_Refused else Result);

   function Futex_Wait
     (Word : System.Address; Expected : Unsigned_64; Deadline : Milliseconds)
     return Unsigned_64 is
     (Private_Wait (Unsigned_64 (System.Storage_Elements.To_Integer (Word)), Expected, Deadline));

   --  The kernel's limit, read once (the facts page does not change it
   --  after boot but to withdraw it).
   Pause_Limit : Unsigned_64 := Unsigned_64'Last;

   C0_1 : constant Unsigned_32 := 1;   --  UMWAIT control: the lighter C0.1

   function Read_TSC return Unsigned_64;
   function Read_TSC return Unsigned_64 is
      Low, High : Unsigned_32;
   begin
      System.Machine_Code.Asm ("rdtsc", Outputs => (Unsigned_32'Asm_Output ("=a", Low),
                                                    Unsigned_32'Asm_Output ("=d", High)),
                               Volatile => True);
      return Shift_Left (Unsigned_64 (High), 32) or Unsigned_64 (Low);
   end Read_TSC;

   --  Wait in user mode, at most Cycles, until the word at Where may have
   --  changed. True when it no longer holds Expected.
   function Paused_Change (Where : System.Address; Expected, Cycles : Unsigned_64) return Boolean;
   function Paused_Change (Where : System.Address; Expected, Cycles : Unsigned_64) return Boolean is
      Word : Unsigned_32 with Import, Volatile, Async_Writers, Address => Where;
      Until_TSC : constant Unsigned_64 := Read_TSC + Cycles;
   begin
      System.Machine_Code.Asm ("umonitor %0", Inputs => System.Address'Asm_Input ("r", Where),
                               Clobber => "memory", Volatile => True);
      if Unsigned_64 (Word) /= Expected then
         return True;
      end if;
      System.Machine_Code.Asm
        ("umwait %0",
         Inputs => (Unsigned_32'Asm_Input ("r", C0_1),
                    Unsigned_32'Asm_Input ("a", Unsigned_32 (Until_TSC and 16#FFFF_FFFF#)),
                    Unsigned_32'Asm_Input ("d", Unsigned_32 (Shift_Right (Until_TSC, 32)))),
         Clobber => "memory, cc", Volatile => True);
      return Unsigned_64 (Word) /= Expected;
   end Paused_Change;

   function Futex_Wait
     (Name : Futex_Name; Expected : Unsigned_64; Deadline : Milliseconds)
     return Unsigned_64 is
   begin
      if Pause_Limit = Unsigned_64'Last then
         Pause_Limit := CuBit.System_Facts.User_Wait_Cycles;
      end if;
      if Pause_Limit /= 0 and then Deadline /= Now_Ms
        and then System."/=" (Name.Where, System.Null_Address)
        and then Paused_Change (Name.Where, Expected, Unsigned_64'Min (Pause_Cycles, Pause_Limit))
      then
         return Futex_Retry;
      end if;
      return Private_Wait (Name.Word, Expected, Deadline);
   end Futex_Wait;

   function Futex_Wake (Name : Futex_Name; Count : Unsigned_64) return Unsigned_64 is
     (Private_Wake_Result
        (CuBit.Kernel_Calls.Call (CuBit.Kernel_ABI.Wake, NA.Private_Word, Name.Word, Count)));

end CuBit.Waits;
