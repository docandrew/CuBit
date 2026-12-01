package body W5_Handle_Update with SPARK_Mode is

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Adopt =>
            -- Table lock, object lock, ledger: one hold.
            if S.Present and then not S.Adopted then
               S.Adopters := S.Adopters + 1;
               S.P_Res := S.P_Res + 1;
               S.Adopted := True;
            end if;
            S.Adopt_Done := True;
         when Map =>
            -- Table lock, object lock (Map_Begin), Replace with Bound.
            if S.Present and then not S.Bound then
               S.Mappings := S.Mappings + 1;
               S.Bound := True;
            end if;
            S.Map_Done := True;
         when Adopt_Second | Map_Second =>
            null;
         when Close =>
            -- Table lock, then the object: the adoption is refunded, the
            -- mapping is detached and retired by the closer.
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
            -- The meeting (both table locks): a Bound entry is refused.
            if S.Present and then not S.Bound then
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

end W5_Handle_Update;
