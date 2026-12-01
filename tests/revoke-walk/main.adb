------------------------------------------------------------------------------
--  Every interleaving of the Revoke walk model (IPC revision 2, S2b),
--  enumerated: the invariant at every reachable state; the service order
--  kept by Revoke and by every walk visit; once every walk's budget is
--  spent, the stale ring empty. Each broken variant must break the
--  invariant somewhere.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Hashed_Sets;
with Ada.Strings.Hash;
with Revoke_Walk; use Revoke_Walk;

procedure Main is
   subtype State_Key is String (1 .. 32);
   package Seen_Sets is new Ada.Containers.Hashed_Sets (State_Key, Ada.Strings.Hash, "=");

   Failures : Natural := 0;

   function Key (S : State) return State_Key is
      K : State_Key := [others => ' '];
      P : Positive := 1;
      procedure Put (N : Natural) is
      begin
         K (P) := Character'Val (Character'Pos ('0') + N);
         P := P + 1;
      end Put;
   begin
      Put (S.Gen); Put (S.Revokes);
      for C in Caller loop
         Put (Status'Pos (S.St (C))); Put (S.Stamp (C));
      end loop;
      for Pr in Proc loop
         Put (S.Q (Pr).Len); Put (Natural (S.Q (Pr).A)); Put (Natural (S.Q (Pr).B));
      end loop;
      Put (S.Stale.Len); Put (Natural (S.Stale.A)); Put (Natural (S.Stale.B));
      Put (S.Live.Len); Put (Natural (S.Live.A)); Put (Natural (S.Live.B));
      Put (S.Met_Stale); Put (Boolean'Pos (S.Stopped)); Put (S.Budget (1)); Put (S.Budget (2));
      return K;
   end Key;

   --  The service order: the stale ring, then the live ring.
   type Proc_Seq is array (1 .. 4) of Proc;
   type Order is record
      Len : Natural := 0;
      P   : Proc_Seq := [others => 1];
   end record;
   function Order_Of (S : State) return Order is
      O : Order;
      procedure Add (R : Ring) is
      begin
         if R.Len >= 1 then O.Len := O.Len + 1; O.P (O.Len) := R.A; end if;
         if R.Len = 2 then O.Len := O.Len + 1; O.P (O.Len) := R.B; end if;
      end Add;
   begin
      Add (S.Stale);
      Add (S.Live);
      return O;
   end Order_Of;
   function Same (X, Y : Order) return Boolean is
     (X.Len = Y.Len and then (for all I in 1 .. X.Len => X.P (I) = Y.P (I)));
   --  One process left the order (its last caller was woken).
   function One_Dropped (Before, After : Order) return Boolean is
     (After.Len + 1 = Before.Len
      and then (for some J in 1 .. Before.Len =>
                  (for all I in 1 .. After.Len =>
                     After.P (I) = Before.P (if I < J then I else I + 1))));

   procedure Run (Mode : Breakage; States, Broken, Order_Faults : out Natural) is
      Seen : Seen_Sets.Set;
      procedure Explore (S : State) is
         N : State;
      begin
         if Seen.Contains (Key (S)) then
            return;
         end if;
         Seen.Insert (Key (S));
         if not Invariant (S) then
            Broken := Broken + 1;
            return;
         end if;
         if S.Budget (1) = 0 and then S.Budget (2) = 0 and then S.Stale.Len > 0 then
            Broken := Broken + 1;   -- every walk spent, stale callers left
         end if;
         if S.Stale.Len = 0 and then not No_Stale_Queued (S) then
            Broken := Broken + 1;
         end if;
         for C in Caller loop
            if Can_Join (S, C) then N := S; Join (N, C); Explore (N); end if;
            if Can_Time_Out (S, C) then N := S; Time_Out (N, C); Explore (N); end if;
         end loop;
         if Can_Take (S) then N := S; Take (N, Mode); Explore (N); end if;
         if Can_Revoke (S) then
            N := S; Revoke (N, Mode);
            if Mode = None and then not Same (Order_Of (S), Order_Of (N)) then
               Order_Faults := Order_Faults + 1;
            end if;
            Explore (N);
         end if;
         for K in Walk_Id loop
            if Can_Walk (S, K) then
               N := S; Walk (N, K, Mode);
               if Mode = None
                 and then not Same (Order_Of (S), Order_Of (N))
                 and then not One_Dropped (Order_Of (S), Order_Of (N))
               then
                  Order_Faults := Order_Faults + 1;
               end if;
               Explore (N);
            end if;
         end loop;
      end Explore;
   begin
      Broken := 0;
      Order_Faults := 0;
      Explore (Initial);
      States := Natural (Seen.Length);
   end Run;

   States, Broken, Order_Faults : Natural;
begin
   for Mode in Breakage loop
      Run (Mode, States, Broken, Order_Faults);
      if Mode = None and then (Broken /= 0 or else Order_Faults /= 0) then
         Failures := Failures + 1;
         Put_Line ("FAIL: the design breaks the invariant in" & Broken'Image
                   & " states; order changed" & Order_Faults'Image & " times");
      elsif Mode /= None and then Broken = 0 then
         Failures := Failures + 1;
         Put_Line ("FAIL: the broken variant " & Mode'Image & " keeps the invariant");
      end if;
      Put_Line ("revoke-walk: " & Mode'Image & ":" & States'Image & " states,"
                & Broken'Image & " break the invariant");
   end loop;
   if Failures = 0 then
      Put_Line ("revoke-walk: PASS");
   else
      Put_Line ("revoke-walk: FAIL" & Failures'Image);
   end if;
end Main;
