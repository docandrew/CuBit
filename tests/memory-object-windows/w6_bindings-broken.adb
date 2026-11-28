package body W6_Bindings.Broken with SPARK_Mode => Off is

   procedure Apply (S : in out State; T : Step) is
   begin
      if T = Event_Snap then
         S.Ev_After_Cut := Cut (S);
         S.Ev := Snapped;
      else
         -- The correct steps (their contracts may not hold here).
         case T is
            when Event_Signal =>
               if S.N_Gen = 1 then
                  S.Ev_Delivered := S.Ev_Delivered + 1;
                  if S.Ev_After_Cut then
                     S.Late := S.Late + 1;
                  end if;
               end if;
               S.Ev := Done;
            when Revoke =>
               S.Gen := 2;
               S.Revoked := True;
               if S.Binder_Is_Revoker then
                  S.Binder_Gen := 2;
               end if;
               S.Revoke_Pending := True;
            when Revoke_Signal =>
               S.Holder_Told := S.Holder_Told + 1;
               S.Revoke_Pending := False;
            when Notification_Revoke =>
               S.N_Gen := 2;
            when Event_Snap =>
               null;
         end case;
      end if;
   end Apply;

end W6_Bindings.Broken;
