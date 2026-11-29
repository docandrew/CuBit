------------------------------------------------------------------------------
--  Every interleaving of the close-drain model (IPC revision 2, S2b),
--  both ways of ending (Close, the holder's exit), enumerated: the
--  invariant at every reachable state and the settled outcome at every
--  end, for the design; each broken variant must break the invariant.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Hashed_Sets;
with Ada.Strings.Hash;
with Close_Drain; use Close_Drain;

procedure Main is
   subtype State_Key is String (1 .. 16);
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
      Put (Scenario'Pos (S.Way));
      for I in Waiter_Id loop
         Put (Waiter_Step'Pos (S.W (I)));
      end loop;
      Put (Boolean'Pos (S.Ended));
      Put (Boolean'Pos (S.Released));
      Put (Right_Place'Pos (S.R2));
      Put (Holder_Thread'Pos (S.H));
      Put (Ender_Step'Pos (S.Ender));
      Put (Boolean'Pos (S.Found));
      return K;
   end Key;

   procedure Run (Mode : Breakage; States, Ends, Broken : out Natural) is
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
         if Settled (S) then
            Ends := Ends + 1;
            if Anyone_Queued (S) or else (S.Ended and then not S.Released) then
               Broken := Broken + 1;
            end if;
            return;
         end if;
         for I in Waiter_Id loop
            if Can_Join (S, I) then N := S; Join (N, I, Mode); Explore (N); end if;
            if Can_Leave (S, I) then
               N := S; Leave (N, I, Timed_Out => True); Explore (N);
               N := S; Leave (N, I, Timed_Out => False); Explore (N);
            end if;
         end loop;
         if Can_Meet (S) then N := S; Meet (N); Explore (N); end if;
         if Can_Ender (S) then N := S; Ender_Step_Once (N, Mode); Explore (N); end if;
         if Can_Drain (S) then N := S; Drain (N, Mode); Explore (N); end if;
      end Explore;
   begin
      Broken := 0;
      Ends := 0;
      for Way in Scenario loop
         Explore (Initial (Way));
      end loop;
      States := Natural (Seen.Length);
   end Run;

   States, Ends, Broken : Natural;
begin
   for Mode in Breakage loop
      Run (Mode, States, Ends, Broken);
      if Mode = None and then (Broken /= 0 or else Ends = 0) then
         Failures := Failures + 1;
         Put_Line ("FAIL: the design breaks the invariant in" & Broken'Image & " states");
      elsif Mode /= None and then Broken = 0 then
         Failures := Failures + 1;
         Put_Line ("FAIL: the broken variant " & Mode'Image & " keeps the invariant");
      end if;
      Put_Line ("close-drain: " & Mode'Image & ":" & States'Image & " states,"
                & Ends'Image & " ends," & Broken'Image & " break the invariant");
   end loop;
   if Failures = 0 then
      Put_Line ("close-drain: PASS");
   else
      Put_Line ("close-drain: FAIL" & Failures'Image);
   end if;
end Main;
