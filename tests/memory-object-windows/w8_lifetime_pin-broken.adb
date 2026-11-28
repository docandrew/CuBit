package body W8_Lifetime_Pin.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Revoker_Pin   => S.R = Want_Pin,
        when Revoker_Edit  => S.R = Checked,
        when Revoker_Unpin => False,
        when others        => W8_Lifetime_Pin.Enabled (S, T));

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Revoker_Pin =>
            if S.Life = 1 and then not S.Exiting and then S.Cursor < 2 then
               S.R := Checked;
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
            S.R := Want_Pin;
         when Revoker_Unpin =>
            null;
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

end W8_Lifetime_Pin.Broken;
