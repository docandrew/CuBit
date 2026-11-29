package body W9_Kill_Inflight.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (case V is
        when Free_Then_Advance =>
          (if T = A_Advance then S.A = Half_Freed
           else W9_Kill_Inflight.Enabled (S, T)),
        when Created_First =>
          (case T is
             when R_Created => S.Exit_Begun and then S.R = Idle,
             when R_Resume  => S.R = Created_First,
             when R_Handles => S.R = Resumed,
             when R_Account => S.R = Handles_Closed,
             when others    => W9_Kill_Inflight.Enabled (S, T)));

   -- Free frame K; a frame not out is freed twice.
   procedure Free (S : in out State; K : Frame_Index) is
   begin
      if not S.Out_Of (K) then
         S.Bad := True;
      end if;
      S.Out_Of (K) := False;
   end Free;

   procedure Free_Rest (S : in out State) is
   begin
      while S.Built > 0 loop
         Free (S, S.Built);
         S.Built := S.Built - 1;
      end loop;
   end Free_Rest;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when A_Free =>
            if V = Free_Then_Advance then
               Free (S, S.Built);
               S.A := Half_Freed;
            else
               Free (S, S.Built);
               S.Built := S.Built - 1;
               S.A := (if S.Built = 0 then Freed_2 else Freed_1);
            end if;
         when A_Advance =>
            S.Built := S.Built - 1;
            S.A := (if S.Built = 0 then Freed_2 else Freed_1);
         when Kill =>
            S.Exit_Begun := True;
            if S.A /= Finished then
               S.A := Dead;
            end if;
         when R_Resume =>
            if S.On_List and then S.Phase in Building | Freeing then
               Free_Rest (S);
               S.Unbound := 0;
               S.On_List := False;
               S.Phase := Released;
            end if;
            S.R := Resumed;
         when R_Handles =>
            if S.Handle then
               S.Handle := False;
               Free_Rest (S);
               S.On_List := False;
               S.Phase := Released;
            end if;
            S.R := Handles_Closed;
         when R_Created =>
            if S.On_List then
               for K in reverse Frame_Index loop
                  Free (S, K);
               end loop;
               S.Built := 0;
               S.Unbound := 0;
               S.On_List := False;
               S.Phase := Released;
            end if;
            S.R := (if V = Created_First then Created_First else Created_Done);
         when R_Account =>
            S.R := Account_Closed;
         when others =>
            W9_Kill_Inflight.Apply (S, T);
      end case;
   end Apply;

end W9_Kill_Inflight.Broken;
