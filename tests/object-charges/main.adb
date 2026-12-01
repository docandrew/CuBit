------------------------------------------------------------------------------
--  Hosted tests of Object_Charges (IPC revision 2, S2b): a charge is
--  refunded only to the life of the PID that paid it; a late refund to a
--  reused PID, or one after teardown closed the account, changes nothing;
--  Close reports what was left (an orphaned object) and empties the
--  account; the all-zero record is the empty account (the kernel's process
--  records are reset by memset).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Unchecked_Conversion;
with Interfaces; use Interfaces;
with Object_Charges; use Object_Charges;

procedure Main is
   Failures : Natural := 0;
   procedure Check_That (OK : Boolean; What : String) is
   begin
      if not OK then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check_That;

   Endpoint_Limit : constant Held_Count := 15;
   --  The PID's first life, then its next (teardown advanced the ledger).
   First_Life : constant Life := 7;
   Next_Life  : constant Life := First_Life + 1;

   A : Account;
   Granted, Matched : Boolean;
   Left : Held_Counts;

   type Bytes is array (1 .. Account'Size / 8) of Unsigned_8;
   function To_Account is new Ada.Unchecked_Conversion (Bytes, Account);
begin
   Check_That (To_Account ([others => 0]) = Empty, "the all-zero record is the empty account");
   Check_That (A = Empty, "a new account is empty");

   --  Charges up to the limit, then refused.
   for I in 1 .. Endpoint_Limit loop
      Charge (A, Endpoint_Object, First_Life, Endpoint_Limit, Granted);
      Check_That (Granted, "charge within the limit");
   end loop;
   Charge (A, Endpoint_Object, First_Life, Endpoint_Limit, Granted);
   Check_That (not Granted and then A.Held (Endpoint_Object) = Endpoint_Limit,
               "a charge past the limit is refused and changes nothing");
   Check_That (A.Held (Notification_Object) = 0, "the kinds are counted apart");

   --  Refunds to its own life come back; one for another life does not.
   Refund (A, Endpoint_Object, First_Life, Matched);
   Check_That (Matched and then A.Held (Endpoint_Object) = Endpoint_Limit - 1,
               "a refund to the paying life comes back");
   Refund (A, Endpoint_Object, Next_Life, Matched);
   Check_That (not Matched and then A.Held (Endpoint_Object) = Endpoint_Limit - 1,
               "a refund for another life of the PID changes nothing");
   Refund (A, Endpoint_Object, No_Life, Matched);
   Check_That (not Matched, "a refund with no payer life changes nothing");
   Refund (A, Notification_Object, First_Life, Matched);
   Check_That (not Matched and then A.Held (Notification_Object) = 0,
               "a refund of a kind it does not hold changes nothing");

   --  Teardown (after Invalidate, the payer's own refunds still match:
   --  Life is the one it was charged under, not the advanced ledger).
   for I in 1 .. Endpoint_Limit - 2 loop
      Refund (A, Endpoint_Object, First_Life, Matched);
      Check_That (Matched, "teardown's refunds to the dying life come back");
   end loop;
   Close (A, Left);
   Check_That (Left (Endpoint_Object) = 1 and then Leaked (Left),
               "close reports the one endpoint left (an orphan)");
   Check_That (A.Closed and then A.Held = [Endpoint_Object | Notification_Object => 0],
               "a closed account holds nothing");
   Refund (A, Endpoint_Object, First_Life, Matched);
   Check_That (not Matched and then A.Held (Endpoint_Object) = 0,
               "a late refund after the close changes nothing");
   Charge (A, Notification_Object, First_Life, Largest_Limit, Granted);
   Check_That (not Granted, "a closed account takes no charge");

   --  The PID's next life: its record is reset; the late refund meant for
   --  the first life lands on it and changes nothing, before and after
   --  its own first charge.
   A := Empty;
   Refund (A, Endpoint_Object, First_Life, Matched);
   Check_That (not Matched and then A = Empty,
               "a late refund to the reused PID before its first charge changes nothing");
   Charge (A, Endpoint_Object, Next_Life, Endpoint_Limit, Granted);
   Check_That (Granted and then A.Charged_Life = Next_Life, "the next life charges under its own");
   Refund (A, Endpoint_Object, First_Life, Matched);
   Check_That (not Matched and then A.Held (Endpoint_Object) = 1,
               "a late refund to the reused PID after its charge changes nothing");
   Charge (A, Endpoint_Object, First_Life, Endpoint_Limit, Granted);
   Check_That (not Granted, "a charge under another life is refused");
   Close (A, Left);
   Check_That (Left (Endpoint_Object) = 1, "the next life's close reports its own charge");

   if Failures = 0 then
      Put_Line ("object-charges: PASS");
   else
      Put_Line ("object-charges: FAIL (" & Failures'Image & " )");
      raise Program_Error;
   end if;
end Main;
