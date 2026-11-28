package body W8_Lifetime_Pin with SPARK_Mode is

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Revoker_Pin =>
            -- H's mapping lock: a pin only for the life it marked, while H
            -- is not exiting; otherwise the reaper finishes the mapping.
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
            S.Pins := S.Pins - 1;
            S.R := Want_Pin;
         when Exit_Begin =>
            S.Exiting := True;
         when Reaper_Edit =>
            S.Cursor := S.Cursor + 1;
         when Teardown =>
            S.Tables_Freed := True;
         when Reuse =>
            S.Life := 2;
      end case;
   end Apply;

end W8_Lifetime_Pin;
