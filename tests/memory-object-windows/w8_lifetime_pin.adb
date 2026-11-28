package body W8_Lifetime_Pin with SPARK_Mode is

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Revoker_Pin =>
            -- Interrupts off; H's record lock: a pin only for the life it
            -- marked, while H is not exiting; otherwise the reaper finishes
            -- the mapping.
            if S.Life = 1 and then not S.Exiting and then S.Cursor < 2 then
               S.Pins := S.Pins + 1;
               S.R := Pinned;
            else
               S.R := Done;
            end if;
         when Revoker_Edit =>
            -- H's address-space lock, page tables pinned.
            if S.Tables_Freed or else S.Life /= 1 then
               S.Bad_Edit := True;
            end if;
            if S.Cursor < 2 then
               S.Cursor := S.Cursor + 1;
            end if;
            S.R := Edited;
         when Revoker_Unpin =>
            -- H's record lock; the last pin of an exiting H wakes the
            -- reaper (the worker-queue lock, alone). Interrupts back on.
            S.Pins := S.Pins - 1;
            if S.Pins = 0 and then S.Exiting then
               S.Queued := True;
            end if;
            S.R := Want_Pin;
         when Revoker_Freeze =>
            S.R := Frozen;
         when Exit_Begin =>
            S.Exiting := True;
            S.Queued := True;
         when Reaper_Edit =>
            S.Cursor := S.Cursor + 1;
         when Reaper_Teardown =>
            if S.Pins = 0 then
               S.Tables_Freed := True;
            else
               -- H off the queue: the last unpin puts it back.
               S.Queued := False;
            end if;
         when Reuse =>
            S.Life := 2;
      end case;
   end Apply;

end W8_Lifetime_Pin;
