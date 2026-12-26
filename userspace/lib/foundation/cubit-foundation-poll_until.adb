------------------------------------------------------------------------------
--  CuBit Foundation
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Foundation.Runtime;

procedure CuBit.Foundation.Poll_Until
  (Budget_Ms      : Milliseconds;
   Timed_Out      : out Boolean;
   Check_Interval : Positive := 64)
is
   package RT renames CuBit.Foundation.Runtime;
   Start    : constant Milliseconds := RT.Now_Ms;
   Deadline : constant Milliseconds :=
     (if Start <= Milliseconds'Last - Budget_Ms then Start + Budget_Ms
      else Milliseconds'Last);
   Iter     : Natural := 0;
begin
   Timed_Out := False;
   loop
      if Condition then
         return;
      end if;
      Iter := Iter + 1;
      if Iter >= Check_Interval then
         Iter := 0;
         if RT.Now_Ms >= Deadline or else RT.Stop_Requested then
            Timed_Out := True;
            return;
         end if;
      end if;
      RT.Relax;
   end loop;
end CuBit.Foundation.Poll_Until;
