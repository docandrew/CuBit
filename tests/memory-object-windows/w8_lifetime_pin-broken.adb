package body W8_Lifetime_Pin.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (case V is
        when No_Pin =>
          (case T is
             when Revoker_Pin   => S.R = Want_Pin,
             when Revoker_Edit  => S.R = Checked,
             when Revoker_Unpin => False,
             when others        => W8_Lifetime_Pin.Enabled (S, T)),
        when No_Wake =>
          W8_Lifetime_Pin.Enabled (S, T),
        when Freeze_Pinned =>
          (if T = Revoker_Freeze then S.R in Want_Pin | Pinned | Edited
           else W8_Lifetime_Pin.Enabled (S, T)));

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Revoker_Pin =>
            if S.Life = 1 and then not S.Exiting and then S.Cursor < 2 then
               if V = No_Pin then
                  S.R := Checked;
               else
                  S.Pins := S.Pins + 1;
                  S.R := Pinned;
               end if;
            else
               S.R := Done;
            end if;
         when Revoker_Edit =>
            if S.Tables_Freed or else S.Life /= 1 then
               S.Bad_Edit := True;
            end if;
            if S.Cursor < 2 then
               S.Cursor := S.Cursor + 1;
            end if;
            S.R := (if V = No_Pin then Want_Pin else Edited);
         when Revoker_Unpin =>
            S.Pins := S.Pins - 1;
            if V /= No_Wake and then S.Pins = 0 and then S.Exiting then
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
               S.Queued := False;
            end if;
         when Reuse =>
            S.Life := 2;
      end case;
   end Apply;

end W8_Lifetime_Pin.Broken;
