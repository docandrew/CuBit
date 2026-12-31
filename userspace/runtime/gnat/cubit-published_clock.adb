------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Machine_Code; use System.Machine_Code;
with System.Storage_Elements;
with Clock_Publication; use Clock_Publication;
with Clock_Publication.Sample;

package body CuBit.Published_Clock is

   Published_Page : Page
   with Import, Volatile,
        Address => System.Storage_Elements.To_Address (Page_Address);

   --  The kernel's msTicks, beside the seqlocked conversion.
   Kernel_Milliseconds : Unsigned_64
   with Import, Volatile, Atomic,
        Address => System.Storage_Elements.To_Address (Milliseconds_Address);

   --  The kernel's online CPU count, beside the millisecond word.
   Kernel_Online_CPUs : Unsigned_64
   with Import, Volatile, Atomic,
        Address => System.Storage_Elements.To_Address (Online_CPUs_Address);

   function Load_Sequence return Sequence_Number with Inline;
   function Load_Sequence return Sequence_Number is (Published_Page.Sequence);

   function Load_Fields return Parameters with Inline;
   function Load_Fields return Parameters is (Published_Page.Fields);

   --  Ordered between the counter loads around it.
   function Load_Counter return Counter_Ticks with Inline;
   function Load_Counter return Counter_Ticks is
      Low, High : Unsigned_32;
   begin
      Asm ("lfence; rdtsc; lfence",
           Outputs  => [Unsigned_32'Asm_Output ("=a", Low),
                        Unsigned_32'Asm_Output ("=d", High)],
           Clobber  => "memory",
           Volatile => True);
      return Counter_Ticks (Shift_Left (Unsigned_64 (High), 32) or Unsigned_64 (Low));
   end Load_Counter;

   procedure Sample is new Clock_Publication.Sample
     (Load_Sequence, Load_Fields, Load_Counter);

   procedure Read_Nanoseconds
     (Nanoseconds : out Unsigned_64; Published : out Boolean)
   is
      Time : Clock_Publication.Nanoseconds;
   begin
      Sample (Time, Published);
      Nanoseconds := Unsigned_64 (Time);
   end Read_Nanoseconds;

   function Milliseconds return Unsigned_64 is
      Time      : Clock_Publication.Nanoseconds;
      Published : Boolean;
   begin
      Sample (Time, Published);
      if Published then
         return Unsigned_64 (Clock_Publication.To_Milliseconds (Time));
      end if;
      return Kernel_Milliseconds;
   end Milliseconds;

   procedure Microseconds (Value : out Unsigned_64; Available : out Boolean)
   is
      Time : Clock_Publication.Nanoseconds;
   begin
      Sample (Time, Available);
      if Available then
         Value := Unsigned_64 (Clock_Publication.To_Microseconds (Time));
         return;
      end if;
      Value := Kernel_Milliseconds * Nanoseconds_Per_Millisecond
                 / Nanoseconds_Per_Microsecond;
      Available := True;
   end Microseconds;

   function Microseconds_Now return Unsigned_64 is
      Value     : Unsigned_64;
      Available : Boolean;
   begin
      Microseconds (Value, Available);
      return Value;
   end Microseconds_Now;

   function Counter_Frequency return Unsigned_64 is
      Fields : constant Parameters := Load_Fields;
   begin
      return (if Valid (Fields) then Unsigned_64 (Fields.Frequency) else 0);
   end Counter_Frequency;

   function Online_CPUs return Positive is
      Raw : constant Unsigned_64 := Kernel_Online_CPUs;
   begin
      if Raw = 0 then
         return 1;
      elsif Raw > Max_Published_CPUs then
         return Max_Published_CPUs;
      else
         return Positive (Raw);
      end if;
   end Online_CPUs;

end CuBit.Published_Clock;
