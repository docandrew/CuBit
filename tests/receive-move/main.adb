------------------------------------------------------------------------------
--  Every interleaving of the receive-right move model (IPC revision 2,
--  S2b), enumerated: the invariant at every reachable state, for the
--  design and for each broken variant, which must break it somewhere.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Hashed_Sets;
with Ada.Strings.Hash;
with Receive_Move; use Receive_Move;

procedure Main is
   subtype State_Key is String (1 .. 32);
   package Seen_Sets is new Ada.Containers.Hashed_Sets
     (State_Key, Ada.Strings.Hash, "=");

   Failures : Natural := 0;

   function Key (S : State) return State_Key is
      K : String (1 .. 32) := [others => ' '];
      P : Positive := 1;
      procedure Put (C : Character) is
      begin
         K (P) := C;
         P := P + 1;
      end Put;
      function Digit (N : Natural) return Character is (Character'Val (Character'Pos ('0') + N));
   begin
      Put (Digit (Slot_Kind'Pos (S.Kind)));
      Put (Digit (S.Entry_Gen));
      Put (Digit (S.Marks));
      for I in Receiver_Id loop
         Put (Digit (Receiver_Step'Pos (S.R (I).Step)));
         Put (Digit (S.R (I).Target));
         Put (if S.R (I).Marked then 'm' else '-');
      end loop;
      Put (Digit (Mover_Step'Pos (S.Mover)));
      Put (Digit (Closer_Step'Pos (S.Closer)));
      Put (if S.E2_Ended then 'e' else '-');
      return K;
   end Key;

   --  Explore every state reachable with Mode; Broken counts invariant
   --  failures.
   procedure Run (Mode : Breakage; States : out Natural; Broken : out Natural) is
      Seen : Seen_Sets.Set;
      procedure Explore (S : State) is
         procedure Go (N : State) is
         begin
            Explore (N);
         end Go;
         N : State;
      begin
         if Seen.Contains (Key (S)) then
            return;
         end if;
         Seen.Insert (Key (S));
         if not Invariant (S) then
            Broken := Broken + 1;
            return;   -- the steps' preconditions assume it
         end if;
         for I in Receiver_Id loop
            if Can_Look (S, I) then N := S; Look (N, I); Go (N); end if;
            if Can_Block (S, I) then N := S; Block (N, I, Mode); Go (N); end if;
            if Can_Wake (S, I) then N := S; Wake (N, I); Go (N); end if;
            if Can_Unmark (S, I) then N := S; Unmark (N, I, Mode); Go (N); end if;
         end loop;
         if Can_Stage (S) then N := S; Stage (N); Go (N); end if;
         if Can_Meet (S) then N := S; Meet (N, Mode); Go (N); end if;
         if Can_Drop (S) then N := S; Close_Drop (N); Go (N); end if;
         if Can_End (S) then N := S; Close_End (N); Go (N); end if;
         if Can_Reuse (S) then N := S; Reuse (N); Go (N); end if;
      end Explore;
   begin
      Broken := 0;
      Explore (Initial);
      States := Natural (Seen.Length);
   end Run;

   States, Broken : Natural;
begin
   for Mode in Breakage loop
      Run (Mode, States, Broken);
      if Mode = None then
         if Broken /= 0 then
            Failures := Failures + 1;
            Put_Line ("FAIL: the design breaks the invariant in" & Broken'Image & " states");
         end if;
      elsif Broken = 0 then
         Failures := Failures + 1;
         Put_Line ("FAIL: the broken variant " & Mode'Image & " keeps the invariant");
      end if;
      Put_Line ("receive-move: " & Mode'Image & ":" & States'Image & " states,"
                & Broken'Image & " break the invariant");
   end loop;
   if Failures = 0 then
      Put_Line ("receive-move: PASS");
   else
      Put_Line ("receive-move: FAIL" & Failures'Image);
   end if;
end Main;
