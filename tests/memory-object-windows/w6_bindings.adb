package body W6_Bindings with SPARK_Mode is

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Event_Snap =>
            -- Under the object lock: valid only at the binder's generation.
            S.Ev_After_Cut := Cut (S);
            S.Ev := (if S.Binder_Gen = S.Gen then Snapped else Done);
         when Event_Signal =>
            -- No lock held; S1 checks the Wake handle's generation (1).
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
            -- The cut binding's last signal and the holder's one signal.
            S.Holder_Told := S.Holder_Told + 1;
            S.Revoke_Pending := False;
         when Notification_Revoke =>
            S.N_Gen := 2;
      end case;
   end Apply;

end W6_Bindings;
