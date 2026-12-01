package body W10_Pending_Close.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (if V = Late_Clear and then T = Clear then S.C = Ended_Not_Cleared
      else W10_Pending_Close.Enabled (S, T));

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Drop =>
            S.Handle := False;
            S.Recorded := V /= No_Record;
            S.C := Dropped;
         when Finish =>
            S.Ends := S.Ends + 1;
            if V = Late_Clear then
               S.C := Ended_Not_Cleared;
            else
               S.Recorded := False;
               S.C := Finished;
            end if;
         when Clear =>
            S.Recorded := False;
            S.C := Finished;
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

end W10_Pending_Close.Broken;
