with CuBit.Benchmark_Clock;
with CuBit.Hardware_Random;
with CuBit.Monotonic;

package body Nonces is
   Have_Hardware : Boolean := False;
   Fallback_State : Unsigned_64 := 16#9E37_79B9_7F4A_7C15#;

   procedure Initialize (Hardware : out Boolean) is
      Probe : Unsigned_64;
   begin
      CuBit.Hardware_Random.Word (Probe, Have_Hardware);
      Hardware := Have_Hardware;
   end Initialize;

   function Next return Unsigned_64 is
      Value : Unsigned_64;
      OK    : Boolean;
   begin
      if Have_Hardware then
         CuBit.Hardware_Random.Word (Value, OK);
         if OK and then Value /= 0 then
            return Value;
         end if;
      end if;
      --  SplitMix64 step over benchmark counter and monotonic time.
      Fallback_State := Fallback_State + 16#9E37_79B9_7F4A_7C15# +
        (CuBit.Benchmark_Clock.Read_Counter xor CuBit.Monotonic.Milliseconds);
      Value := Fallback_State;
      Value := (Value xor Shift_Right (Value, 30)) * 16#BF58_476D_1CE4_E5B9#;
      Value := (Value xor Shift_Right (Value, 27)) * 16#94D0_49BB_1331_11EB#;
      Value := Value xor Shift_Right (Value, 31);
      return (if Value = 0 then 1 else Value);
   end Next;
end Nonces;
