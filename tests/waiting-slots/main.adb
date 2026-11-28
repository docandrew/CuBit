------------------------------------------------------------------------------
--  Hosted tests of Waiting_Slots (IPC revision 2, S2b): the first joiner
--  represents its process, later ones queue behind it, a representative
--  hands over, and the last one leaving leaves no trace.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Waiting_Slots; use Waiting_Slots;

procedure Main is
   Failures : Natural := 0;
   procedure Check (OK : Boolean; What : String) is
   begin
      if not OK then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;
   A : Slot_Array := [others => Idle];
   E1 : constant Endpoint_Ref := 7;
   E2 : constant Endpoint_Ref := 9;
begin
   Check (Find_Rep (A, E1) = None, "nobody waits at first");
   Join (A, 5, E1);
   Check (Find_Rep (A, E1) = 5 and then A (5).Rep, "the first joiner represents the process");
   Join (A, 3, E1);
   Join (A, 127, E1);
   Check (not A (3).Rep and then not A (127).Rep and then Find_Rep (A, E1) = 5,
          "later joiners queue behind the representative");
   Join (A, 0, E2);
   Check (Find_Rep (A, E2) = 0 and then Find_Rep (A, E1) = 5, "another endpoint has its own");
   Leave (A, 5, 3);
   Check (Find_Rep (A, E1) = 3 and then A (5) = Idle, "the representative hands over");
   Leave (A, 127, None);
   Check (Find_Rep (A, E1) = 3, "a follower leaves without a hand-over");
   Leave (A, 3, None);
   Check (Find_Rep (A, E1) = None, "the last one leaves no trace");
   Leave (A, 0, None);
   Check ((for all K in Slot => A (K) = Idle), "all idle again");
   if Failures = 0 then
      Put_Line ("waiting-slots: PASS");
   else
      Put_Line ("waiting-slots: FAIL" & Failures'Image);
   end if;
end Main;
