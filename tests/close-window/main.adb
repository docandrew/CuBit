------------------------------------------------------------------------------
--  Every interleaving of the close-window model (IPC revision 2, S2b):
--  the design keeps the invariant; the drop-then-end variant breaks it.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Close_Window; use Close_Window;

procedure Main is
   Failures : Natural := 0;
   procedure Run (Mode : Breakage; States, Broken : out Natural) is
      procedure Explore (S : State) is
         N : State;
      begin
         States := States + 1;
         if not Invariant (S) then
            Broken := Broken + 1;
            return;
         end if;
         if Can_Close (S) then N := S; Close (N, Mode); Explore (N); end if;
         if Can_Reap (S) then N := S; Reap (N); Explore (N); end if;
      end Explore;
   begin
      States := 0;
      Broken := 0;
      Explore (Initial);
   end Run;
   States, Broken : Natural;
begin
   for Mode in Breakage loop
      Run (Mode, States, Broken);
      if (Mode = None) /= (Broken = 0) then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & Mode'Image & Broken'Image & " states break the invariant");
      end if;
      Put_Line ("close-window: " & Mode'Image & ":" & States'Image & " visits,"
                & Broken'Image & " break the invariant");
   end loop;
   Put_Line ("close-window: " & (if Failures = 0 then "PASS" else "FAIL"));
end Main;
