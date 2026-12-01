package body W4_Copy_Count.Broken with SPARK_Mode => Off is

   function Enabled (S : State; T : Step) return Boolean is
     (if T = Revoke and then V = Saturating
      then Current (S, S.Revoker) and then S.Gen < Generation_Limit
      else W4_Copy_Count.Enabled (S, T));

   procedure Apply (S : in out State; T : Step) is
      procedure Close (C : in out Cap) is
      begin
         if Current (S, C) then
            S.Handles := S.Handles - 1;
         end if;
         C.Present := False;
         if S.Handles = 0 then
            S.Freed := True;
         end if;
      end Close;
   begin
      case T is
         when Meet_Install =>
            S.Copy := (Present => True, Gen => S.Source.Gen);
            S.Met := True;
            S.Counting := True;
         when Meet_Count =>
            if V = Blind_Count or else Current (S, S.Copy) then
               S.Handles := S.Handles + 1;
            end if;
            S.Counting := False;
         when Revoke =>
            S.Gen := S.Gen + 1;
            S.Revoker.Gen := S.Gen;
            S.Handles := 1;
         when End_Object =>
            -- Invalidate saturates silently at the limit.
            if S.Gen < Generation_Limit then
               S.Gen := S.Gen + 1;
            end if;
            S.Live := False;
            S.Handles := 0;
            S.Freed := True;
         when Close_Source  =>
            declare
               C : Cap := S.Source;
            begin
               Close (C);
               S.Source := C;
            end;
         when Close_Revoker =>
            declare
               C : Cap := S.Revoker;
            begin
               Close (C);
               S.Revoker := C;
            end;
         when Close_Copy    =>
            declare
               C : Cap := S.Copy;
            begin
               Close (C);
               S.Copy := C;
            end;
      end case;
   end Apply;

end W4_Copy_Count.Broken;
