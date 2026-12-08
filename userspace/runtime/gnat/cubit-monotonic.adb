with CuBit.Published_Clock;
package body CuBit.Monotonic is
   function Read return Reading is
      Value     : Interfaces.Unsigned_64;
      Available : Boolean;
   begin
      CuBit.Published_Clock.Microseconds (Value, Available);
      if not Available then
         return (Available => False);
      end if;
      return (Available => True, Microseconds => Value);
   end Read;

   function Microseconds return Interfaces.Unsigned_64 is
      Value     : Interfaces.Unsigned_64;
      Available : Boolean;
   begin
      CuBit.Published_Clock.Microseconds (Value, Available);
      return (if Available then Value else Unavailable_Us);
   end Microseconds;

   function Milliseconds return Interfaces.Unsigned_64 is
     (CuBit.Published_Clock.Milliseconds);

   function Now_Us return Clock_Publication.Microseconds is
     (Clock_Publication.Microseconds (CuBit.Published_Clock.Microseconds_Now));

   function Now_Ms return Clock_Publication.Milliseconds is
     (Clock_Publication.Milliseconds (CuBit.Published_Clock.Milliseconds));
end CuBit.Monotonic;
