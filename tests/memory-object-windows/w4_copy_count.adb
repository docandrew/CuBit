package body W4_Copy_Count with SPARK_Mode is

   -- A capability's close: a current one is counted out; the last
   -- reference frees the frames.
   procedure Close (S : in out State; C : in out Cap) is
   begin
      if Current (S, C) then
         S.Handles := S.Handles - 1;
      end if;
      C.Present := False;
      if S.Handles = 0 then
         S.Freed := True;
      end if;
   end Close;

   procedure Apply (S : in out State; T : Step) is
   begin
      case T is
         when Meet_Install =>
            -- Both table locks: the copy is in R's table, not yet counted.
            S.Copy := (Present => True, Gen => S.Source.Gen);
            S.Met := True;
            S.Counting := True;
         when Meet_Count =>
            -- The object lock, the table locks still held.
            if Current (S, S.Copy) then
               S.Handles := S.Handles + 1;
            end if;
            S.Counting := False;
         when Revoke =>
            S.Gen := S.Gen + 1;
            S.Revoker.Gen := S.Gen;
            S.Handles := 1;
         when End_Object =>
            -- One advance is always left (Revoke stops at Limit - 1).
            S.Gen := S.Gen + 1;
            S.Live := False;
            S.Handles := 0;
            S.Freed := True;
         when Close_Source  =>
            declare
               C : Cap := S.Source;
            begin
               Close (S, C);
               S.Source := C;
            end;
         when Close_Revoker =>
            declare
               C : Cap := S.Revoker;
            begin
               Close (S, C);
               S.Revoker := C;
            end;
         when Close_Copy    =>
            declare
               C : Cap := S.Copy;
            begin
               Close (S, C);
               S.Copy := C;
            end;
      end case;
   end Apply;

end W4_Copy_Count;
