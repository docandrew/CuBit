with CuBit.Console_Route;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.Memory_Objects;
with CuBit.Process_Calls;

--  Out-of-memory reclaim check (headless oom-reclaim). Wrap pages as
--  CAP_MEMORY objects up to the handle limit, take every free page with
--  SBRK, then touch new stack pages. The kernel kills this process because
--  no page is left, and must reclaim it (closing every handle/memory object)
--  while memory is still exhausted: process teardown may not allocate.
procedure Main is
   use ASCII;
   package MO renames CuBit.Handles.Memory_Objects;
   use type MO.ABI.Outcome;

   Page_Bytes : constant := 4096;
   Loans : constant := 1_100;
   Largest_Request : constant Unsigned_64 := 64 * 1024 * 1024;
   Refused : constant Unsigned_64 := Unsigned_64'Last;
   Bytes_Per_MiB : constant := 1024 * 1024;

   type Page is array (1 .. Page_Bytes) of Unsigned_8
     with Alignment => Page_Bytes;
   subtype Loan_Index is Positive range 1 .. Loans;
   type Page_Array is array (Loan_Index) of Page;
   Lent_Pages : Page_Array;

   function Decimal (Value : Unsigned_64) return String is
      Result : String (1 .. 20);
      First : Natural := Result'Last + 1;
      V : Unsigned_64 := Value;
   begin
      loop
         First := First - 1;
         Result (First) := Character'Val (Character'Pos ('0') + Natural (V mod 10));
         V := V / 10;
         exit when V = 0;
      end loop;
      return Result (First .. Result'Last);
   end Decimal;

   Held : Unsigned_64 := 0;
   Request : Unsigned_64 := Largest_Request;
   Taken : Unsigned_64 := 0;

   procedure Touch_Stack is
      Anchor : Unsigned_8 with Volatile;
      Here : Integer_Address :=
        To_Integer (Anchor'Address) - To_Integer (Anchor'Address) mod Page_Bytes;
   begin
      Anchor := 0;
      loop
         Here := Here - Page_Bytes;
         declare
            Probe : Unsigned_8 with Import, Volatile, Address => To_Address (Here);
         begin
            Probe := Anchor;
         end;
      end loop;
   end Touch_Stack;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   for I in Loan_Index loop
      declare
         Loan : MO.Memory := MO.No_Memory;
         Res : MO.ABI.Outcome;
      begin
         Lent_Pages (I) (1) := 1;
         Res := MO.Wrap_Owned (MO.Own_Process, Lent_Pages (I)'Address, 1, True, Loan, Grant => True);
         exit when Res /= MO.ABI.Done or else not MO.Valid (Loan);
         Held := Held + 1;
      end;
   end loop;
   debugPrint ("oom-check: holding " & Decimal (Held) & " memory objects" & LF);

   while Request >= Page_Bytes loop
      if CuBit.Process_Calls.Grow_Heap (Request) = Refused then
         Request := Request / 2;
      else
         Taken := Taken + Request;
      end if;
   end loop;
   debugPrint ("oom-check: memory exhausted after " &
               Decimal (Taken / Bytes_Per_MiB) & " MiB" & LF);

   Touch_Stack;
   debugPrint ("oom-check: FAIL not killed" & LF);
end Main;
