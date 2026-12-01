------------------------------------------------------------------------------
--  Exhaustive interleaving checker for both Rev 2b concurrency models
--  (IPC cutover E1):
--    1. Created_Meet (2 callers, 2 receivers: MEETING vs Bound_Ring,
--       handle-refusal rollback, Reap_Caller vs ipcLock, chunked Drain,
--       cleanThread Wait -> Slot).
--    2. Saved_Reply_Timer (1 caller, 1 receiver: Wait_Timers one-shot Call
--       deadline across SENDING -> WAITINGFORREPLY, waitToken isolation,
--       saved CAP_REPLY peek -> lock -> recheck -> drop, displacement).
--
--  Mode = None must keep Invariant + Structure and end cleanly in every run;
--  every broken variant must fail with its first counterexample printed.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Hashed_Sets;
with Interfaces; use Interfaces;
with Created_Meet;
with Saved_Reply_Timer;

procedure Main is
   Failures : Natural := 0;

   type Key_Pair is record
      Lo, Hi : Unsigned_64;
   end record;

   function Hash (K : Key_Pair) return Ada.Containers.Hash_Type is
      H : Unsigned_64 := K.Lo xor Shift_Left (K.Hi, 17) xor Shift_Right (K.Hi, 11);
   begin
      H := (H xor Shift_Right (H, 30)) * 16#BF58_476D_1CE4_E5B9#;
      H := (H xor Shift_Right (H, 27)) * 16#94D0_49BB_1331_11EB#;
      return Ada.Containers.Hash_Type (H mod Unsigned_64 (Ada.Containers.Hash_Type'Last));
   end Hash;

   package Seen_Sets is new Ada.Containers.Hashed_Sets
     (Element_Type => Key_Pair, Hash => Hash, Equivalent_Elements => "=");

   ---------------------------------------------------------------------------
   --  Part 1: Created_Meet
   ---------------------------------------------------------------------------
   procedure Check_Created_Meet is
      use Created_Meet;

      function Encode (S : State) return Key_Pair is
         Lo, Hi : Unsigned_64 := 0;
         procedure Push_Lo (V, Base : Natural) is
         begin
            Lo := Lo * Unsigned_64 (Base) + Unsigned_64 (V);
         end Push_Lo;
         procedure Push_Hi (V, Base : Natural) is
         begin
            Hi := Hi * Unsigned_64 (Base) + Unsigned_64 (V);
         end Push_Hi;
         Count_Base    : constant Natural := Created_Meet.Count'Last + 1;
         Caller_Base   : constant Natural := Natural (Caller_Or_None'Last) + 1;
         Receiver_Base : constant Natural := Natural (Receiver_Or_None'Last) + 1;
      begin
         for C of S.C loop
            Push_Lo (Caller_Phase'Pos (C.Phase), Caller_Phase'Pos (Caller_Phase'Last) + 1);
            Push_Lo (C.Answers, Count_Base);
            Push_Lo (Bit (C.Killed), 2);
            Push_Lo (Bit (C.Reaped), 2);
            Push_Lo (Bit (C.Cleaned), 2);
            Push_Lo (Bit (C.Ready_While_Reaped), 2);
            Push_Lo (Natural (C.Partner), Receiver_Base);
            Push_Lo (Natural (C.Held_At), Receiver_Base);
         end loop;
         for R of S.R loop
            Push_Hi (Receiver_Phase'Pos (R.Phase), Receiver_Phase'Pos (Receiver_Phase'Last) + 1);
            Push_Hi (Natural (R.Slot), Caller_Base);
            Push_Hi (Bit (R.Bound_Pending), 2);
            Push_Hi (Bit (R.Double_Delivered), 2);
            Push_Hi (Bit (R.Wait_Cleaned), 2);
            Push_Hi (Bit (R.Slot_Cleaned), 2);
         end loop;
         Push_Hi (Bit (S.R_Killed), 2);
         Push_Hi (Bit (S.Released), 2);
         Push_Hi (Bit (S.Ended), 2);
         Push_Hi (Natural (S.Holder), Caller_Base);
         Push_Hi (Bit (S.Id_Released), 2);
         return (Lo => Lo, Hi => Hi);
      end Encode;

      function Final_Good (S : State) return Boolean is
        ((for all R of S.R =>
            R.Slot = No_Caller
            and then not R.Double_Delivered
            and then R.Phase not in R_Queued | R_Bound_Woken | R_Picked
            and then (if not S.R_Killed then R.Phase = R_Done and then not R.Bound_Pending))
         and then
         (for all C of S.C =>
            not C.Ready_While_Reaped
            and then C.Phase not in C_Queued | C_In_Meet | C_Scanning | C_Checked
            and then (if not C.Killed then C.Phase = C_Done))
         and then S.Id_Released);

      type Kills is (No_Kill, Kill_Receivers_Only, Kill_Callers_Only, Kill_Both);
      pragma Unreferenced (No_Kill);

      function Allowed (A : Action; K : Kills) return Boolean is
        (case A is
           when Kill_Receivers => K in Kill_Receivers_Only | Kill_Both,
           when Kill_Caller    => K in Kill_Callers_Only | Kill_Both,
           when others         => True);

      Max_Depth : constant := 256;
      type Trace is array (1 .. Max_Depth) of Move;
      Shown : array (Breakage) of Boolean := [others => False];

      procedure Show (Mode : Breakage; Path : Trace; Depth : Natural; What : String) is
      begin
         if Shown (Mode) then
            return;
         end if;
         Shown (Mode) := True;
         Put ("created-meet: " & Mode'Image & " " & What & " after:");
         for I in 1 .. Depth loop
            Put (" " & Path (I).Kind'Image);
         end loop;
         New_Line;
      end Show;

      function Canonical (M : Move) return Boolean is
        (case M.Kind is
           when Call | Scan_Join | Join | Meet_Install | Meet_Refuse
              | Expire_Caller | Drain_Caller | Kill_Caller | Reap_Caller | Clean_Caller =>
             M.J = Receiver_Index'First,
           when Scan_Skip | Scan_Pick | Receive_Take => True,
           when Receive | Bound_Ring | Bound_Detach | Reply
              | Expire_Receiver | Drain_Receiver | Clean_Receiver =>
             M.K = Caller_Index'First,
           when Close | Release_Id | Kill_Receivers | Release_Pass =>
             M.K = Caller_Index'First and then M.J = Receiver_Index'First);

      procedure Run (Mode : Breakage; Deadlines : Boolean; Kill : Kills;
                     States, Broken, Bad_Finals : out Natural) is
         Seen  : Seen_Sets.Set;
         Path  : Trace;
         Depth : Natural := 0;

         procedure Explore (S : State) is
            N   : State;
            Any : Boolean := False;
            Key : constant Key_Pair := Encode (S);
         begin
            if Seen.Contains (Key) then
               return;
            end if;
            Seen.Insert (Key);
            States := States + 1;
            if not Invariant (S) then
               Broken := Broken + 1;
               Show (Mode, Path, Depth, "breaks the invariant");
               return;
            end if;
            if Mode = None and then not Structure (S) then
               Broken := Broken + 1;
               Put_Line ("created-meet: structure lost in Mode = None");
               return;
            end if;
            for A in Action loop
               for K in Caller_Index loop
                  for J in Receiver_Index loop
                     declare
                        M : constant Move := (Kind => A, K => K, J => J);
                     begin
                        if Canonical (M) and then Allowed (A, Kill)
                          and then Enabled (S, M, Mode, Deadlines)
                        then
                           Any := True;
                           N := S;
                           Step (N, M, Mode, Deadlines);
                           Depth := Depth + 1;
                           Path (Depth) := M;
                           Explore (N);
                           Depth := Depth - 1;
                        end if;
                     end;
                  end loop;
               end loop;
            end loop;
            if not Any and then not Final_Good (S) then
               Bad_Finals := Bad_Finals + 1;
               Show (Mode, Path, Depth, "ends badly");
            end if;
         end Explore;
      begin
         States := 0;
         Broken := 0;
         Bad_Finals := 0;
         Explore (Initial);
      end Run;

      States, Broken, Bad_Finals : Natural;
      Total_Bad : array (Breakage) of Natural := [others => 0];
   begin
      for Mode in Breakage loop
         for Deadlines in Boolean loop
            for Kill in Kills loop
               Run (Mode, Deadlines, Kill, States, Broken, Bad_Finals);
               Total_Bad (Mode) := Total_Bad (Mode) + Broken + Bad_Finals;
            end loop;
         end loop;
         Put_Line ("created-meet: " & Mode'Image & " total_bad=" & Total_Bad (Mode)'Image);
         if (Mode = None) /= (Total_Bad (Mode) = 0) then
            Failures := Failures + 1;
            Put_Line ("FAIL: created-meet " & Mode'Image);
         end if;
      end loop;
   end Check_Created_Meet;

   ---------------------------------------------------------------------------
   --  Part 2: Saved_Reply_Timer
   ---------------------------------------------------------------------------
   procedure Check_Saved_Reply_Timer is
      use Saved_Reply_Timer;

      function Encode (S : State) return Key_Pair is
         Lo : Unsigned_64 := 0;
         procedure Push (V, Base : Natural) is
         begin
            Lo := Lo * Unsigned_64 (Base) + Unsigned_64 (V);
         end Push;
      begin
         Push (Caller_Phase'Pos (S.C_Phase), Caller_Phase'Pos (Caller_Phase'Last) + 1);
         Push (S.C_Round, 3);
         Push (S.C_Answers, 3);
         Push (Bit (S.C_Killed), 2);
         Push (Bit (S.C_Reaped), 2);
         Push (Bit (S.C_Call_Waiting), 2);
         Push (Bit (S.C_Bad_Wake), 2);
         Push (Bit (S.Timer_Armed), 2);
         Push (Bit (S.Timer_Popped), 2);
         Push (S.Timer_Token, 3);
         Push (Receiver_Phase'Pos (S.R_Phase), Receiver_Phase'Pos (Receiver_Phase'Last) + 1);
         Push (Bit (S.R_Killed), 2);
         Push (S.R_Slot, 3);
         Push (S.R_Saved, 3);
         Push (S.R_Peeked, 3);
         Push (Bit (S.R_Slot_Cleaned), 2);
         Push (Bit (S.R_Table_Cleaned), 2);
         return (Lo => Lo, Hi => 0);
      end Encode;

      function Final_Good (S : State) return Boolean is
        (not S.C_Bad_Wake
         and then S.R_Slot = 0 and then S.R_Saved = 0
         and then (if not S.C_Killed then S.C_Phase = C_Done and then not S.C_Call_Waiting)
         and then (if S.R_Killed then S.R_Slot_Cleaned and then S.R_Table_Cleaned));

      type Kills is (No_Kill, Kill_Receiver_Only, Kill_Caller_Only, Kill_Both);
      pragma Unreferenced (No_Kill);

      function Allowed (A : Action; K : Kills) return Boolean is
        (case A is
           when Kill_Receiver => K in Kill_Receiver_Only | Kill_Both,
           when Kill_Caller   => K in Kill_Caller_Only | Kill_Both,
           when others        => True);

      Max_Depth : constant := 256;
      type Trace is array (1 .. Max_Depth) of Action;
      Shown : array (Breakage) of Boolean := [others => False];

      procedure Show (Mode : Breakage; Path : Trace; Depth : Natural; What : String) is
      begin
         if Shown (Mode) then
            return;
         end if;
         Shown (Mode) := True;
         Put ("saved-reply-timer: " & Mode'Image & " " & What & " after:");
         for I in 1 .. Depth loop
            Put (" " & Path (I)'Image);
         end loop;
         New_Line;
      end Show;

      procedure Run (Mode : Breakage; Deadlines : Boolean; Kill : Kills;
                     States, Broken, Bad_Finals : out Natural) is
         Seen  : Seen_Sets.Set;
         Path  : Trace;
         Depth : Natural := 0;

         procedure Explore (S : State) is
            N   : State;
            Any : Boolean := False;
            Key : constant Key_Pair := Encode (S);
         begin
            if Seen.Contains (Key) then
               return;
            end if;
            Seen.Insert (Key);
            States := States + 1;
            if not Invariant (S) then
               Broken := Broken + 1;
               Show (Mode, Path, Depth, "breaks the invariant");
               return;
            end if;
            if Mode = None and then not Structure (S) then
               Broken := Broken + 1;
               Put_Line ("saved-reply-timer: structure lost in Mode = None");
               return;
            end if;
            for A in Action loop
               if Allowed (A, Kill) and then Enabled (S, A, Deadlines) then
                  Any := True;
                  N := S;
                  Step (N, A, Mode, Deadlines);
                  Depth := Depth + 1;
                  Path (Depth) := A;
                  Explore (N);
                  Depth := Depth - 1;
               end if;
            end loop;
            if not Any and then not Final_Good (S) then
               Bad_Finals := Bad_Finals + 1;
               Show (Mode, Path, Depth, "ends badly");
            end if;
         end Explore;
      begin
         States := 0;
         Broken := 0;
         Bad_Finals := 0;
         Explore (Initial);
      end Run;

      States, Broken, Bad_Finals : Natural;
      Total_Bad : array (Breakage) of Natural := [others => 0];
   begin
      for Mode in Breakage loop
         for Deadlines in Boolean loop
            for Kill in Kills loop
               Run (Mode, Deadlines, Kill, States, Broken, Bad_Finals);
               Total_Bad (Mode) := Total_Bad (Mode) + Broken + Bad_Finals;
            end loop;
         end loop;
         Put_Line ("saved-reply-timer: " & Mode'Image & " total_bad=" & Total_Bad (Mode)'Image);
         if (Mode = None) /= (Total_Bad (Mode) = 0) then
            Failures := Failures + 1;
            Put_Line ("FAIL: saved-reply-timer " & Mode'Image);
         end if;
      end loop;
   end Check_Saved_Reply_Timer;

begin
   Check_Created_Meet;
   Check_Saved_Reply_Timer;
   Put_Line ("e1-models: " & (if Failures = 0 then "PASS" else "FAIL"));
   if Failures /= 0 then
      raise Program_Error;
   end if;
end Main;
