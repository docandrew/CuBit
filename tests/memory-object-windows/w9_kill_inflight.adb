package body W9_Kill_Inflight with SPARK_Mode is

   -- Free the frame at the cursor and lower it, in one stretch.
   procedure Free_At_Cursor (S : in out State)
   with Pre  => S.Built > 0 and then Recorded (S) and then not S.Bad,
        Post => Recorded (S) and then not S.Bad and then S.Built = S.Built'Old - 1
                and then S = (S'Old with delta Built => S.Built, Out_Of => S.Out_Of)
   is
   begin
      S.Out_Of (S.Built) := False;
      S.Built := S.Built - 1;
   end Free_At_Cursor;

   -- Free every recorded frame, from the cursor down.
   procedure Free_Rest (S : in out State)
   with Pre  => Recorded (S) and then not S.Bad,
        Post => Recorded (S) and then not S.Bad and then S.Built = 0
                and then S = (S'Old with delta Built => 0, Out_Of => S.Out_Of)
   is
   begin
      while S.Built > 0 loop
         pragma Loop_Invariant (Recorded (S) and then not S.Bad);
         pragma Loop_Invariant (S = (S'Loop_Entry with delta Built => S.Built, Out_Of => S.Out_Of));
         pragma Loop_Variant (Decreases => S.Built);
         Free_At_Cursor (S);
      end loop;
   end Free_Rest;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when A_Link =>
            S.Phase := Building;
            S.On_List := True;
            S.Unbound := Pages;
            S.A := Linked;
         when A_Alloc =>
            S.Built := S.Built + 1;
            S.Out_Of (S.Built) := True;
            S.Unbound := S.Unbound - 1;
            S.A := (if S.Built = Pages then Allocated_2 else Allocated_1);
         when A_Publish =>
            S.Handle := True;
            S.Phase := Active;
            S.A := Published;
         when A_Close =>
            S.Handle := False;
            S.Phase := Freeing;
            S.A := Closed;
         when A_Free =>
            Free_At_Cursor (S);
            S.A := (if S.Built = 0 then Freed_2 else Freed_1);
         when A_Release =>
            S.On_List := False;
            S.Phase := Released;
            S.A := Finished;
         when A_Advance =>
            null;
         when Kill =>
            S.Exit_Begun := True;
            if S.A /= Finished then
               S.A := Dead;
            end if;
         when R_Resume =>
            -- (1): the in-flight record, from its cursor.
            if S.On_List and then S.Phase in Building | Freeing then
               Free_Rest (S);
               S.Unbound := 0;
               S.On_List := False;
               S.Phase := Released;
            end if;
            S.R := Resumed;
         when R_Handles =>
            -- (2): the handle closes; its release frees every frame.
            if S.Handle then
               S.Handle := False;
               S.Phase := Freeing;
               Free_Rest (S);
               S.On_List := False;
               S.Phase := Released;
            end if;
            S.R := Handles_Closed;
         when R_Created =>
            -- (3): a record still listed is a created, Active one: all its
            -- Pages are recorded (Invariant), and all are freed.
            if S.On_List then
               for K in reverse Frame_Index loop
                  pragma Loop_Invariant (Recorded (S) and then not S.Bad and then S.Built = K);
                  Free_At_Cursor (S);
               end loop;
               S.On_List := False;
               S.Phase := Released;
            end if;
            S.R := Created_Done;
         when R_Account =>
            S.R := Account_Closed;
      end case;
   end Apply;

end W9_Kill_Inflight;
