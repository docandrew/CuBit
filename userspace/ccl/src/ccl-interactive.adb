with CCL.Console_Prelude;

package body CCL.Interactive with SPARK_Mode => On is
   package Prelude renames CCL.Console_Prelude;

   function Is_Space (C : Character) return Boolean is
     (C = ' ' or else C = ASCII.HT or else C = ASCII.CR or else C = ASCII.LF);

   function Trim (S : String) return String is
      First : Integer := S'First;
      Last  : Integer := S'Last;
   begin
      while First <= Last and then Is_Space (S (First)) loop
         First := First + 1;
      end loop;
      while Last >= First and then Is_Space (S (Last)) loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return "";
      end if;
      return S (First .. Last);
   end Trim;

   --  Split one token (respecting double-quoted strings and nested (...) / [...]).
   procedure Next_Token
     (S     : String;
      From  : Integer;
      First : out Integer;
      Last  : out Integer)
   is
      Pos      : Integer := From;
      Depth    : Natural := 0;
      In_Quote : Boolean := False;
      Escaped  : Boolean := False;
   begin
      while Pos <= S'Last and then Is_Space (S (Pos)) loop
         Pos := Pos + 1;
      end loop;
      First := Pos;
      if Pos > S'Last then
         Last := Pos - 1;
         return;
      end if;
      while Pos <= S'Last loop
         declare
            C : constant Character := S (Pos);
         begin
            if In_Quote then
               if Escaped then
                  Escaped := False;
               elsif C = '\' then
                  Escaped := True;
               elsif C = '"' then
                  In_Quote := False;
               end if;
            else
               if C = '"' then
                  In_Quote := True;
               elsif C = '(' or else C = '[' then
                  Depth := Depth + 1;
               elsif (C = ')' or else C = ']') and then Depth > 0 then
                  Depth := Depth - 1;
               elsif Depth = 0 and then Is_Space (C) then
                  exit;
               end if;
            end if;
            Pos := Pos + 1;
         end;
      end loop;
      Last := Pos - 1;
   end Next_Token;

   function Is_Meta_Command (T : String) return Boolean is
   begin
      if T'Length = 0 or else T (T'First) /= ':' then
         return False;
      end if;
      declare
         First, Last : Integer;
      begin
         Next_Token (T, T'First, First, Last);
         if First > Last then
            return True;
         end if;
         declare
            Cmd : constant String := T (First .. Last);
         begin
            return Cmd = ":clear" or else Cmd = ":theme" or else Cmd = ":dark"
              or else Cmd = ":light" or else Cmd = ":help" or else Cmd = ":lisp"
              or else Cmd = ":basic" or else Cmd = ":watch" or else Cmd = ":unwatch"
              or else Cmd = ":files" or else Cmd = ":save" or else Cmd = ":load"
              or else Cmd = ":env" or else Cmd = ":reset" or else Cmd = ":snapshots"
              or else Cmd = ":snapshot" or else Cmd = ":prelude" or else Cmd = ":aliases"
              or else Cmd = ":graph" or else Cmd = ":console" or else Cmd = ":sheet"
              or else Cmd = ":name" or else Cmd = ":freeze" or else Cmd = ":result";
         end;
      end;
   end Is_Meta_Command;

   --  Rewrite bare @path tokens inside a general paren-light argument list
   --  into quoted strings (so `foo @system/work/a` becomes `(foo "@system/work/a")`).
   function Expand_Args (Args : String) return String is
      Buf         : String (1 .. Maximum_Output);
      Len         : Natural := 0;
      Pos         : Integer := Args'First;
      First, Last : Integer;

      procedure Append (Text : String) is
      begin
         if Len + Text'Length <= Buf'Last then
            Buf (Len + 1 .. Len + Text'Length) := Text;
            Len := Len + Text'Length;
         end if;
      end Append;
   begin
      while Pos <= Args'Last loop
         Next_Token (Args, Pos, First, Last);
         exit when First > Last;
         if Len > 0 then
            Append (" ");
         end if;
         declare
            Tok : constant String := Args (First .. Last);
         begin
            if Tok (Tok'First) = '@' then
               Append (Prelude.Quote (Tok));
            else
               Append (Tok);
            end if;
         end;
         Pos := Last + 1;
      end loop;
      return Buf (1 .. Len);
   end Expand_Args;

   --  Lower the first (or sole) stage:
   --    1. S-expressions and console meta-commands pass through untouched.
   --    2. Console Prelude aliases expand cleanly via CCL.Console_Prelude.
   --    3. Bare @path literals lower to typed Place values.
   --    4. Paren-light calls `op a b` lower to `(op a b)`.
   function Lower_First_Stage
     (Stage      : String;
      Has_Here   : Boolean;
      In_Pipe    : Boolean;
      Basic_Mode : Boolean) return String
   is
      S           : constant String := Trim (Stage);
      First, Last : Integer;
   begin
      if S'Length = 0 then
         return "";
      end if;
      if S (S'First) = '(' then
         return S;
      end if;
      if not In_Pipe and then Is_Meta_Command (S) then
         return S;
      end if;

      Next_Token (S, S'First, First, Last);
      if First > Last then
         return S;
      end if;

      declare
         Raw_Cmd : constant String := S (First .. Last);
         Rest    : constant String :=
           (if Last < S'Last then Trim (S (Last + 1 .. S'Last)) else "");
         Expanded : String (1 .. Maximum_Output);
         Exp_Len  : Natural := 0;
         Matched  : Boolean := False;
      begin
         Prelude.Expand_Leading (Raw_Cmd, Rest, Has_Here, Expanded, Exp_Len, Matched);
         if Matched then
            return Expanded (1 .. Exp_Len);
         end if;

         --  Bare @path literal: typed Place value.
         if Rest'Length = 0 and then Raw_Cmd (Raw_Cmd'First) = '@' then
            return Prelude.Place_Expr (Raw_Cmd, Has_Here);
         end if;

         --  In BASIC mode without a Prelude alias or bare @path, leave
         --  statements and expressions untouched for CCL.Language.Views.
         if Basic_Mode and then not In_Pipe then
            return S;
         end if;

         --  Single literal/variable token passes through unchanged.
         if Rest'Length = 0 then
            return S;
         end if;

         --  Leave explicit BASIC statements untouched.
         if Raw_Cmd = "LET" or else Raw_Cmd = "let" or else Raw_Cmd = "FUNCTION"
           or else Raw_Cmd = "PRINT" or else Raw_Cmd = "TYPE"
         then
            return S;
         end if;
         return "(" & Raw_Cmd & " " & Expand_Args (Rest) & ")";
      end;
   end Lower_First_Stage;

   --  Data-last `|>` threading:
   --    Prev |> (op a b)  -> (op a b Prev)
   --    Prev |> alias ... -> Console Prelude expansion
   --    Prev |> op        -> (op Prev)
   --    Prev |> op a b    -> (op a b Prev)
   function Thread_Stage (Prev, Stage : String) return String is
      S           : constant String := Trim (Stage);
      First, Last : Integer;
   begin
      if S'Length = 0 then
         return Prev;
      end if;

      if S (S'First) = '(' and then S (S'Last) = ')' and then S'Length >= 2 then
         declare
            Inner : constant String := Trim (S (S'First + 1 .. S'Last - 1));
         begin
            if Inner'Length = 0 then
               return Prev;
            end if;
            return "(" & Inner & " " & Prev & ")";
         end;
      end if;

      Next_Token (S, S'First, First, Last);
      if First > Last then
         return Prev;
      end if;
      declare
         Cmd      : constant String := S (First .. Last);
         Rest     : constant String :=
           (if Last < S'Last then Trim (S (Last + 1 .. S'Last)) else "");
         Expanded : String (1 .. Maximum_Output);
         Exp_Len  : Natural := 0;
         Matched  : Boolean := False;
      begin
         Prelude.Expand_Pipe_Stage (Prev, Cmd, Rest, Expanded, Exp_Len, Matched);
         if Matched then
            return Expanded (1 .. Exp_Len);
         elsif Rest'Length = 0 then
            return "(" & Cmd & " " & Prev & ")";
         else
            return "(" & Cmd & " " & Expand_Args (Rest) & " " & Prev & ")";
         end if;
      end;
   end Thread_Stage;

   --  Find the next top-level `|>` starting at From (0 if none).
   function Find_Pipe (S : String; From : Integer) return Natural is
      Depth    : Natural := 0;
      In_Quote : Boolean := False;
      Escaped  : Boolean := False;
   begin
      for I in From .. S'Last - 1 loop
         declare
            C : constant Character := S (I);
         begin
            if In_Quote then
               if Escaped then
                  Escaped := False;
               elsif C = '\' then
                  Escaped := True;
               elsif C = '"' then
                  In_Quote := False;
               end if;
            else
               if C = '"' then
                  In_Quote := True;
               elsif C = '(' or else C = '[' then
                  Depth := Depth + 1;
               elsif (C = ')' or else C = ']') and then Depth > 0 then
                  Depth := Depth - 1;
               elsif Depth = 0 and then C = '|' and then S (I + 1) = '>' then
                  return I;
               end if;
            end if;
         end;
      end loop;
      return 0;
   end Find_Pipe;

   function Valid_Alias_Name (Name : String) return Boolean is
   begin
      if Name'Length = 0 or else Name'Length > 48 then
         return False;
      end if;
      if Name (Name'First) not in 'a' .. 'z' | 'A' .. 'Z' then
         return False;
      end if;
      for C of Name loop
         if C not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' then
            return False;
         end if;
      end loop;
      return Name not in "true" | "false" | "as";
   end Valid_Alias_Name;

   function Is_Cell_Ref (Tok : String) return Boolean is
   begin
      if Tok'Length < 2 or else Tok (Tok'First) /= '%' then
         return False;
      end if;
      for I in Tok'First + 1 .. Tok'Last loop
         if Tok (I) not in '0' .. '9' then
            return False;
         end if;
      end loop;
      return True;
   end Is_Cell_Ref;

   --  Find a top-level trailing ` as <alias>` clause (returns index of 'a' in `as`, or 0).
   function Find_Trailing_As (S : String) return Natural is
      Depth    : Natural := 0;
      In_Quote : Boolean := False;
      Escaped  : Boolean := False;
      Last_As  : Natural := 0;
   begin
      if S'Length < 5 then
         return 0;
      end if;
      for I in S'First + 1 .. S'Last - 2 loop
         declare
            C : constant Character := S (I);
         begin
            if In_Quote then
               if Escaped then
                  Escaped := False;
               elsif C = '\' then
                  Escaped := True;
               elsif C = '"' then
                  In_Quote := False;
               end if;
            else
               if C = '"' then
                  In_Quote := True;
               elsif C = '(' or else C = '[' then
                  Depth := Depth + 1;
               elsif (C = ')' or else C = ']') and then Depth > 0 then
                  Depth := Depth - 1;
               elsif Depth = 0 and then Is_Space (S (I - 1))
                 and then C = 'a' and then S (I + 1) = 's'
                 and then Is_Space (S (I + 2))
               then
                  Last_As := I;
               end if;
            end if;
         end;
      end loop;
      if Last_As > 0 then
         declare
            Alias : constant String := Trim (S (Last_As + 2 .. S'Last));
         begin
            if Valid_Alias_Name (Alias) then
               return Last_As;
            end if;
         end;
      end if;
      return 0;
   end Find_Trailing_As;

   function Is_Prelude_Only_Stage (Stage : String) return Boolean is
      S           : constant String := Trim (Stage);
      First, Last : Integer;
   begin
      if S'Length = 0 then
         return False;
      end if;
      Next_Token (S, S'First, First, Last);
      if First > Last then
         return False;
      end if;
      declare
         Cmd  : constant String := S (First .. Last);
         Rest : constant String :=
           (if Last < S'Last then Trim (S (Last + 1 .. S'Last)) else "");
      begin
         return (Cmd = "grep" and then Rest'Length > 0)
           or else Cmd = "head"
           or else Cmd = "tail"
           or else (Cmd = "count" and then Rest'Length = 0)
           or else (Cmd = "run" and then Rest'Length = 0)
           or else (Cmd = "promote" and then Rest'Length > 0);
      end;
   end Is_Prelude_Only_Stage;

   function Is_Prelude_Pipeline
     (S          : String;
      First_Pipe : Natural;
      Has_Here   : Boolean) return Boolean
   is
      Stage1      : constant String := Trim (S (S'First .. First_Pipe - 1));
      First, Last : Integer;
   begin
      if Stage1'Length = 0 then
         return False;
      end if;
      Next_Token (Stage1, Stage1'First, First, Last);
      if First <= Last then
         declare
            Cmd      : constant String := Stage1 (First .. Last);
            Rest     : constant String :=
              (if Last < Stage1'Last then Trim (Stage1 (Last + 1 .. Stage1'Last)) else "");
            Expanded : String (1 .. Maximum_Output);
            Exp_Len  : Natural := 0;
            Matched  : Boolean := False;
         begin
            if Rest'Length = 0 and then Cmd (Cmd'First) = '@' then
               return True;
            end if;
            Prelude.Expand_Leading (Cmd, Rest, Has_Here, Expanded, Exp_Len, Matched);
            if Matched or else Prelude.Is_Alias (Cmd) then
               return True;
            end if;
         end;
      end if;

      declare
         Pos    : Integer := First_Pipe + 2;
         Next_P : Natural;
      begin
         while Pos <= S'Last loop
            Next_P := Find_Pipe (S, Pos);
            declare
               Stage_End : constant Integer := (if Next_P = 0 then S'Last else Next_P - 1);
            begin
               if Is_Prelude_Only_Stage (S (Pos .. Stage_End)) then
                  return True;
               end if;
            end;
            exit when Next_P = 0;
            Pos := Next_P + 2;
         end loop;
      end;
      return False;
   end Is_Prelude_Pipeline;

   function Lower_Pipeline
     (S          : String;
      Has_Here   : Boolean;
      Basic_Mode : Boolean) return String
   is
      First_Pipe : constant Natural := Find_Pipe (S, S'First);
   begin
      if First_Pipe = 0 then
         return Lower_First_Stage (S, Has_Here, In_Pipe => False, Basic_Mode => Basic_Mode);
      end if;
      if Basic_Mode and then not Is_Prelude_Pipeline (S, First_Pipe, Has_Here) then
         return S;
      end if;

      declare
         Acc           : String (1 .. Maximum_Output);
         Acc_Len       : Natural := 0;
         First_Lowered : constant String :=
           Lower_First_Stage
             (S (S'First .. First_Pipe - 1), Has_Here, In_Pipe => True, Basic_Mode => False);
         Pos           : Integer := First_Pipe + 2;
         Next_P        : Natural;
      begin
         if First_Lowered'Length > Acc'Last then
            return S;
         end if;
         Acc_Len := First_Lowered'Length;
         Acc (1 .. Acc_Len) := First_Lowered;

         while Pos <= S'Last loop
            Next_P := Find_Pipe (S, Pos);
            declare
               Stage_End : constant Integer := (if Next_P = 0 then S'Last else Next_P - 1);
               Threaded  : constant String :=
                 Thread_Stage (Acc (1 .. Acc_Len), S (Pos .. Stage_End));
            begin
               if Threaded'Length > Acc'Last then
                  return S;
               end if;
               Acc_Len := Threaded'Length;
               Acc (1 .. Acc_Len) := Threaded;
            end;
            exit when Next_P = 0;
            Pos := Next_P + 2;
         end loop;
         return Acc (1 .. Acc_Len);
      end;
   end Lower_Pipeline;

   function Lower
     (Input      : String;
      Has_Here   : Boolean := False;
      Basic_Mode : Boolean := False) return String
   is
      S      : constant String := Trim (Input);
      As_Pos : Natural;
   begin
      if S'Length = 0 then
         return "";
      end if;
      if S (S'First) /= ':' and then S (S'First) /= '(' then
         As_Pos := Find_Trailing_As (S);
         if As_Pos > 0 then
            declare
               LHS   : constant String := Trim (S (S'First .. As_Pos - 1));
               Alias : constant String := Trim (S (As_Pos + 2 .. S'Last));
            begin
               if Is_Cell_Ref (LHS) then
                  return ":name " & LHS & " " & Alias;
               elsif not Basic_Mode and then LHS'Length > 0 then
                  return "(define " & Alias & " " &
                    Lower_Pipeline (LHS, Has_Here, Basic_Mode => False) & ")";
               end if;
            end;
         end if;
      end if;
      return Lower_Pipeline (S, Has_Here, Basic_Mode => Basic_Mode);
   end Lower;

end CCL.Interactive;
