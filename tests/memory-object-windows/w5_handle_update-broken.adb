package body W5_Handle_Update.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (case T is
        when Adopt_Second => V = Split_Adopt and then S.Adopt_Half,
        when Map_Second   => V = Split_Map and then S.Map_Half,
        when others       => W5_Handle_Update.Enabled (S, T));

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Adopt =>
            if V = Split_Adopt then
               if S.Present and then not S.Adopted then
                  S.Adopters := S.Adopters + 1;
                  S.P_Res := S.P_Res + 1;
                  S.Adopt_Half := True;
               end if;
            elsif S.Present and then not S.Adopted then
               S.Adopters := S.Adopters + 1;
               S.P_Res := S.P_Res + 1;
               S.Adopted := True;
            end if;
            S.Adopt_Done := True;
         when Adopt_Second =>
            if S.Present then
               S.Adopted := True;
            end if;
            S.Adopt_Half := False;
         when Map =>
            if V = Split_Map then
               if S.Present and then not S.Bound then
                  S.Mappings := S.Mappings + 1;
                  S.Map_Half := True;
               end if;
            elsif S.Present and then not S.Bound then
               S.Mappings := S.Mappings + 1;
               S.Bound := True;
            end if;
            S.Map_Done := True;
         when Map_Second =>
            if S.Present then
               S.Bound := True;
            end if;
            S.Map_Half := False;
         when Close =>
            if S.Present then
               if S.Adopted then
                  S.Adopters := S.Adopters - 1;
                  S.P_Res := S.P_Res - 1;
               end if;
               if S.Bound then
                  S.Mappings := S.Mappings - 1;
               end if;
               S.Present := False;
               S.Adopted := False;
               S.Bound := False;
            end if;
            S.Close_Done := True;
         when Move =>
            if S.Present and then not S.Bound then
               if S.Map_Half then
                  -- Its mapping exists but the slot is not yet Bound.
                  S.Mapped_Moved := True;
               end if;
               S.Moved := True;
               S.Moved_Adopted := S.Adopted;
               if S.Adopted then
                  S.P_Res := S.P_Res - 1;
                  S.Out_Res := S.Out_Res + 1;
               end if;
               S.Present := False;
               S.Adopted := False;
            end if;
            S.Move_Done := True;
      end case;
   end Apply;

end W5_Handle_Update.Broken;
