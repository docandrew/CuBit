------------------------------------------------------------------------------
--  Every interleaving of the bound-notification window model (IPC revision
--  2, S2b), enumerated: the invariant at every state, the settled outcome
--  at every end. Then the same with the receive's flag check in a critical
--  section of its own, before the one that blocks: that variant must lose
--  the wake in some interleaving (why the recheck goes with the block).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Bound_Window; use Bound_Window;

procedure Main is
   Failures : Natural := 0;
   States, Ends : Natural := 0;
   Lost_In_Split : Boolean := False;

   procedure Check (OK : Boolean; What : String) is
   begin
      if not OK then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   procedure Explore (S : State) is
      procedure Try (Enabled : Boolean; Step : access procedure (S : in out State)) is
         Next : State := S;
      begin
         if Enabled then
            Step (Next);
            Explore (Next);
         end if;
      end Try;
   begin
      States := States + 1;
      Check (Invariant (S), "invariant");
      if Settled (S) then
         Ends := Ends + 1;
         Check (S.Late = 0, "nothing through a revoked binding");
         Check (S.R /= Blocked, "never left blocked");
         if not S.Revoked then
            Check (S.R in Got_Notification | Got_Call, "settled receiver returned");
            Check (S.Notifications + S.Calls = 1, "one item");
            Check (S.R /= Got_Call or else (S.Bits and then S.Flag), "bits kept for the next receive");
         end if;
         --  A Revoke may still come; explore it too (it never unsettles).
         if Can_Revoke (S) then
            declare
               Next : State := S;
            begin
               Revoke (Next);
               Explore (Next);
            end;
         end if;
         return;
      end if;
      Try (Can_Look (S), Look'Access);
      Try (Can_Block (S), Block'Access);
      Try (Can_Signal (S), Signal'Access);
      Try (Can_Ring (S), Ring'Access);
      Try (Can_Call (S), Call'Access);
      Try (Can_Revoke (S), Revoke'Access);
   end Explore;

   --  The split variant: Looked_Empty -> (flag checked) -> blocked, in two
   --  holds. Checked is the receiver between them.
   type Split_State is record
      S       : State;
      Checked : Boolean := False;
   end record;

   procedure Explore_Split (X : Split_State) is
      Y : Split_State;
      Any : Boolean := False;
   begin
      if X.S.R = Looked_Empty and then not X.Checked then
         Any := True;
         Y := X;
         if Y.S.C = Queued then
            Block (Y.S);
         elsif Y.S.Flag then
            Y.S.Flag := False;
            Y.S.R := Looking;
         else
            Y.Checked := True;
         end if;
         Explore_Split (Y);
      end if;
      if X.Checked then
         Any := True;
         Y := X;
         Y.Checked := False;
         Y.S.R := (if Y.S.C = Queued then Got_Call else Blocked);
         if Y.S.R = Got_Call then
            Y.S.C := Met;
            Y.S.Calls := 1;
         end if;
         Explore_Split (Y);
      end if;
      if Can_Look (X.S) then
         Any := True; Y := X; Look (Y.S); Explore_Split (Y);
      end if;
      if Can_Signal (X.S) then
         Any := True; Y := X; Signal (Y.S); Explore_Split (Y);
      end if;
      if Can_Ring (X.S) then
         --  Ring sees the thread not yet blocked: only the flag.
         Any := True; Y := X;
         if Y.S.R = Blocked then
            Y.S.R := Woken;
         else
            Y.S.Flag := True;
         end if;
         Y.S.W := Rung;
         Explore_Split (Y);
      end if;
      if not Any and then X.S.R = Blocked and then X.S.Bits then
         Lost_In_Split := True;
      end if;
   end Explore_Split;
begin
   Explore (Initial);
   Check (Ends > 0, "some interleaving ends");
   Explore_Split ((S => Initial, Checked => False));
   Check (Lost_In_Split, "the split variant loses a wake");
   if Failures = 0 then
      Put_Line ("bound-window: PASS (" & States'Image & " visits," & Ends'Image
                & " ends; the split variant loses the wake)");
   else
      Put_Line ("bound-window: FAIL" & Failures'Image);
   end if;
end Main;
