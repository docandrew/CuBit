------------------------------------------------------------------------------
--  Hosted tests of Undelivered_Reports (S2 review LOWs, in S2b): a burst
--  prints at most Lines_Per_Window lines per window and the next window's
--  first line carries the rest; every loss is printed or counted, over an
--  enumeration of loss timings; a caller that gave up is not a one-way
--  message.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Undelivered_Reports; use Undelivered_Reports;

procedure Main is
   Failures : Natural := 0;
   procedure Check (OK : Boolean; What : String) is
   begin
      if not OK then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   L : Limiter := Closed;
   Print : Boolean;
   Carried : Loss_Count;
   Printed : Natural := 0;
   Start : constant Milliseconds := 1_000;
begin
   --  What became of the request.
   Check (Classify (Reply_Owed => True, Answered => True) = Caller_Answered,
          "a caller answered now");
   Check (Classify (Reply_Owed => True, Answered => False) = Caller_Gave_Up,
          "a caller that had timed out is not a one-way message");
   Check (Classify (Reply_Owed => False, Answered => False) = One_Way,
          "nothing owed is a one-way message");

   --  A burst of ten losses within one window: four lines, six counted.
   for K in 0 .. 9 loop
      Note (L, Start + Milliseconds (K), Print, Carried);
      Check (Carried = 0, "nothing carried inside a window");
      if Print then
         Printed := Printed + 1;
      end if;
   end loop;
   Check (Printed = Lines_Per_Window, "a burst prints Lines_Per_Window lines");
   Check (L.Unprinted = 6, "the rest are counted");
   Note (L, Start + Window_Ms - 1, Print, Carried);
   Check (not Print and then Carried = 0 and then L.Unprinted = 7,
          "the window's last millisecond still belongs to it");
   Note (L, Start + Window_Ms, Print, Carried);
   Check (Print and then Carried = 7, "the next window's first line carries the count");
   Check (L.Opened = Start + Window_Ms and then L.Printed = 1 and then L.Unprinted = 0,
          "the new window opens at that loss");

   --  A lone loss long after: printed, nothing carried.
   Note (L, Start + 100 * Window_Ms, Print, Carried);
   Check (Print and then Carried = 0, "a quiet window carries nothing");

   --  The clock going back still bounds the lines (it opens a window).
   Note (L, Start, Print, Carried);
   Check (Print and then L.Opened = Start, "an earlier Now opens a window");

   --  The count saturates.
   L := (Open => True, Opened => Start, Printed => Lines_Per_Window,
         Unprinted => Loss_Count'Last);
   Note (L, Start + 1, Print, Carried);
   Check (not Print and then L.Unprinted = Loss_Count'Last, "the count saturates");

   --  Enumeration: every sequence of Steps losses whose gaps come from
   --  Gaps. In every window at most Lines_Per_Window lines, and every loss
   --  is printed, carried to a later line, or still counted at the end.
   declare
      Steps : constant := 9;
      Gaps : constant array (Natural range <>) of Milliseconds :=
        [0, 1, 700, Window_Ms - 1, Window_Ms, 3 * Window_Ms];
      subtype Choice is Natural range Gaps'Range;
      Pick : array (1 .. Steps) of Choice := [others => Choice'First];
      Cases : Natural := 0;
      Done : Boolean := False;
   begin
      while not Done loop
         declare
            M : Limiter := Closed;
            Now : Milliseconds := Start;
            In_Window : Natural := 0;
            Lines : Natural := 0;
            Said : Loss_Count := 0;
            Fresh : Boolean;
         begin
            for S in Pick'Range loop
               Now := Now + Gaps (Pick (S));
               Fresh := Opens_Window (M, Now);
               Note (M, Now, Print, Carried);
               if Fresh then
                  Check (Print, "a window's first loss is printed");
                  In_Window := 0;
               else
                  Check (Carried = 0, "only a window's first line carries");
               end if;
               if Print then
                  In_Window := In_Window + 1;
                  Lines := Lines + 1;
               end if;
               Said := Said + Carried;
               Check (In_Window <= Lines_Per_Window, "at most Lines_Per_Window per window");
            end loop;
            Check (Loss_Count (Lines) + Said + M.Unprinted = Steps,
                   "every loss is printed or counted");
            Cases := Cases + 1;
         end;
         --  Next sequence.
         Done := True;
         for S in reverse Pick'Range loop
            if Pick (S) < Choice'Last then
               Pick (S) := Pick (S) + 1;
               Done := False;
               exit;
            end if;
            Pick (S) := Choice'First;
         end loop;
      end loop;
      Put_Line ("undelivered-reports:" & Cases'Image & " loss timings enumerated");
   end;

   if Failures = 0 then
      Put_Line ("undelivered-reports: PASS");
   else
      Put_Line ("undelivered-reports: FAIL" & Failures'Image);
   end if;
end Main;
