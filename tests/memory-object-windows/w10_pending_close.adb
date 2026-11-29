package body W10_Pending_Close with SPARK_Mode is

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Drop =>
            S.Handle := False;
            S.Recorded := True;
            S.C := Dropped;
         when Finish =>
            S.Ends := S.Ends + 1;
            S.Recorded := False;
            S.C := Finished;
         when Clear =>
            null;
         when Kill =>
            S.Killed := True;
            if S.C /= Finished then
               S.C := Dead;
            end if;
         when Teardown =>
            if S.Recorded then
               S.Ends := S.Ends + 1;
               S.Recorded := False;
            end if;
            S.Reaped := True;
      end case;
   end Apply;

end W10_Pending_Close;
