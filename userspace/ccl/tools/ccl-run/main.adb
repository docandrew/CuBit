with Ada.Command_Line;
with Ada.IO_Exceptions;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
with Ada.Text_IO; use Ada.Text_IO;

with CCL.Catalog;
with CCL.Diagnostics;
with CCL.Evaluation;
with CCL.Failures;
with CCL.Interactive;
with CCL.Language;
with CCL.Language.Views;
with CCL.Sessions;
with CCL.Types;
with CCL.VM;

procedure Main is
   use type CCL.Language.Diagnostic_Code;
   use type CCL.Language.Interpretation_Status;
   use type CCL.Language.Views.Conversion_Status;
   use type CCL.Language.Views.Surface;
   use type CCL.VM.Value_Kind;

   DEFAULT_FUEL : constant Natural := CCL.Sessions.Default_Fuel;
   SCRIPT_FUEL  : constant Natural := CCL.Sessions.Maximum_Fuel;
   PROMPT       : constant String := "ccl> ";

   procedure Print_Usage is
   begin
      Put_Line ("Usage:");
      Put_Line ("  ccl-run                                    Start interactive REPL (supports |> pipelines)");
      Put_Line ("  ccl-run <expr>                             Evaluate expression (supports |> pipelines)");
      Put_Line ("  ccl-run -f <file.ccl> [options]            Run a .ccl script file (Lisp or #!ccl basic)");
      Put_Line ("Options:");
      Put_Line ("  -f, --file <path>      Run source from <path>");
      Put_Line ("  -i, --input <path|->   Bind (input-lines) [List<String>] and (input-text) [String] from file or stdin");
      Put_Line ("  --fuel <N>             Fuel budget (default: 1000000 REPL/expr, 16777216 scripts)");
      Put_Line ("  -h, --help             Show this help");
   end Print_Usage;

   procedure Print_Result
     (Result    : CCL.Language.Interpretation_Result;
      Source    : String := "";
      File_Name : String := "<stdin>")
   is
      Subj : constant String := CCL.Types.Image (Result.Diagnostic_Subject);
      Exp  : constant String := CCL.Types.Image (Result.Diagnostic_Expected);
      Fnd  : constant String := CCL.Types.Image (Result.Diagnostic_Found);
      Hint : constant String := CCL.Types.Image (Result.Diagnostic_Hint);
   begin
      case Result.Status is
         when CCL.Language.Succeeded =>
            if not Result.Has_Value then
               Put_Line ("ok");
            elsif Result.Has_Text then
               if Result.Result_Text.Length = 0 then
                  New_Line;
               else
                  Put_Line
                    (Result.Result_Text.Data (1 .. Result.Result_Text.Length));
               end if;
            elsif Result.Has_Character then
               Put_Line (String'(1 => Result.Result_Character));
            elsif not CCL.Language.Has_Scalar (Result) then
               Put_Line (CCL.Sessions.Result_Image (Result));
            elsif Result.Result_Value.Kind in CCL.VM.Integer_Value | CCL.VM.UInt64_Value then
               Put_Line (CCL.Sessions.Result_Image (Result));
            else
               Put_Line
                 ((if Result.Result_Value.Boolean then "true" else "false"));
            end if;
         when CCL.Language.Host_Call_Failed =>
            Put_Line ("error: host call failed: " &
              CCL.Failures.Explain (CCL.Types.Image (Result.Failed_Operation), Result.Failure));
         when CCL.Language.Host_Authority_Denied =>
            Put_Line ("error: host authority denied for " & CCL.Types.Image (Result.Failed_Operation));
         when others =>
            declare
               Headline : constant String :=
                 CCL.Diagnostics.Headline
                   (Result.Diagnostic, Result.Status, Subj, Exp, Fnd);
            begin
               if Source'Length > 0 then
                  Put (CCL.Diagnostics.Render
                         (Source, File_Name,
                          Result.Diagnostic_Position,
                          Result.Diagnostic_End_Position,
                          Headline, Hint));
               else
                  Put_Line ("error: " & Headline);
                  if Hint'Length > 0 then
                     Put_Line ("  = help: did you mean `" & Hint & "`?");
                  end if;
               end if;
            end;
      end case;
   end Print_Result;

   --  Escape a raw string as a CCL double-quoted string literal.
   function Escape_CCL_String (Raw : String) return Unbounded_String is
      Out_Str : Unbounded_String := To_Unbounded_String ("""");
   begin
      for C of Raw loop
         case C is
            when '"'      => Append (Out_Str, "\""");
            when '\'      => Append (Out_Str, "\\");
            when ASCII.LF => Append (Out_Str, "\n");
            when ASCII.CR => Append (Out_Str, "\r");
            when ASCII.HT => Append (Out_Str, "\t");
            when others   => Append (Out_Str, C);
         end case;
      end loop;
      Append (Out_Str, """");
      return Out_Str;
   end Escape_CCL_String;

   --  Read an entire file (or standard input when Path = "-") as lines.
   procedure Read_All
     (Path    : String;
      Raw     : out Unbounded_String;
      Lines   : out Unbounded_String;
      Line_Ct : out Natural;
      Ok      : out Boolean)
   is
      File : File_Type;
      From_Stdin : constant Boolean := Path = "-";

      procedure Read_Stream (F : File_Type) is
      begin
         while not End_Of_File (F) loop
            declare
               Line : constant String := Get_Line (F);
               Clean_Last : Natural := Line'Last;
            begin
               if Clean_Last >= Line'First and then Line (Clean_Last) = ASCII.CR then
                  Clean_Last := Clean_Last - 1;
               end if;
               if Line_Ct > 0 then
                  Append (Raw, ASCII.LF);
                  Append (Lines, " ");
               end if;
               Append (Raw, Line (Line'First .. Clean_Last));
               Append (Lines, Escape_CCL_String (Line (Line'First .. Clean_Last)));
               Line_Ct := Line_Ct + 1;
            end;
         end loop;
      end Read_Stream;
   begin
      Raw := Null_Unbounded_String;
      Lines := Null_Unbounded_String;
      Line_Ct := 0;
      Ok := True;
      if From_Stdin then
         Read_Stream (Standard_Input);
      else
         Open (File, In_File, Path);
         Read_Stream (File);
         Close (File);
      end if;
   exception
      when Ada.IO_Exceptions.Name_Error | Ada.IO_Exceptions.Use_Error =>
         Ok := False;
   end Read_All;

   --  Build top-level (define (input-lines) ...) and optional (define (input-text) ...).
   function Build_Input_Prelude (Raw, Escaped_Lines : Unbounded_String; Line_Ct : Natural) return Unbounded_String is
      Prelude : Unbounded_String;
   begin
      if Line_Ct = 0 then
         Append (Prelude, "(define (input-lines) (List String) (list-of String)) ");
      else
         Append (Prelude, "(define (input-lines) (List String) [");
         Append (Prelude, Escaped_Lines);
         Append (Prelude, "]) ");
      end if;
      if Length (Raw) <= CCL.VM.MAX_STRING_BYTES then
         Append (Prelude, "(define (input-text) String ");
         Append (Prelude, Escape_CCL_String (To_String (Raw)));
         Append (Prelude, ") ");
      end if;
      return Prelude;
   end Build_Input_Prelude;

   --  One session for interactive/expression runs: the same engine as the Workbench.
   Session : CCL.Sessions.Session;

   function Run_Session_Source (Source : String; Fuel : Natural) return Boolean is
      Result : CCL.Language.Interpretation_Result;
      Lowered : constant String :=
        (if CCL.Language.Views.Detect (Source) = CCL.Language.Views.Basic
         then Source
         elsif Source'Length <= CCL.Interactive.Maximum_Output
         then CCL.Interactive.Lower (Source, Has_Here => False, Basic_Mode => False)
         else Source);
   begin
      CCL.Sessions.Submit (Session, Lowered, Fuel, Result);
      Print_Result (Result, Lowered, "<repl>");
      return Result.Status = CCL.Language.Succeeded;
   end Run_Session_Source;

   function Run_Script (Script_Path, Input_Path : String; Fuel : Natural) return Boolean is
      Script_Raw, Ignored_Lines : Unbounded_String;
      Script_Lines : Natural;
      Ok : Boolean;
      Program_Source : Unbounded_String;
      Result : CCL.Language.Interpretation_Result;
      Is_Basic : Boolean := False;
   begin
      Read_All (Script_Path, Script_Raw, Ignored_Lines, Script_Lines, Ok);
      if not Ok then
         Put_Line ("error: could not open script file '" & Script_Path & "'");
         return False;
      end if;
      declare
         Text : constant String := To_String (Script_Raw);
      begin
         if CCL.Language.Views.Detect (Text) = CCL.Language.Views.Basic then
            Is_Basic := True;
            declare
               Conv : CCL.Language.Views.Conversion;
               Empty_Catalog : CCL.Catalog.Interface_Catalog;
            begin
               CCL.Catalog.Initialize (Empty_Catalog);
               CCL.Language.Views.Convert
                 (Text, CCL.Language.Views.Basic, CCL.Language.Views.Lisp, Empty_Catalog, Conv,
                  Check => False);
               if Conv.Status /= CCL.Language.Views.Converted then
                  declare
                     Headline : constant String :=
                       (if Conv.Diagnostic /= CCL.Language.No_Diagnostic
                        then CCL.Diagnostics.Headline (Conv.Diagnostic, CCL.Language.Parse_Failed)
                        else CCL.Diagnostics.Message (Conv.Status));
                  begin
                     Put (CCL.Diagnostics.Render (Text, Script_Path, Conv.Position, 0, Headline));
                  end;
                  return False;
               end if;
               Program_Source := To_Unbounded_String (Conv.Canonical.Data (1 .. Conv.Canonical.Length));
            end;
         else
            Program_Source := Script_Raw;
         end if;
      end;

      if Input_Path'Length > 0 then
         declare
            In_Raw, In_Lines : Unbounded_String;
            In_Count : Natural;
            In_Ok : Boolean;
         begin
            Read_All (Input_Path, In_Raw, In_Lines, In_Count, In_Ok);
            if not In_Ok then
               Put_Line ("error: could not open input file '" & Input_Path & "'");
               return False;
            end if;
            Program_Source := Build_Input_Prelude (In_Raw, In_Lines, In_Count) & Program_Source;
         end;
      end if;

      declare
         Prog : constant String := To_String (Program_Source);
      begin
         CCL.Evaluation.Evaluate (Prog, Fuel, Result);
         if Result.Status /= CCL.Language.Succeeded and then Is_Basic and then
           Input_Path'Length = 0
         then
            declare
               Orig_Pos, Orig_End : Natural := 0;
            begin
               CCL.Language.Views.Map_Span
                 (To_String (Script_Raw),
                  Result.Diagnostic_Position, Result.Diagnostic_End_Position,
                  Orig_Pos, Orig_End, Force_Basic => True);
               Result.Diagnostic_Position := Orig_Pos;
               Result.Diagnostic_End_Position := Orig_End;
               Print_Result (Result, To_String (Script_Raw), Script_Path);
            end;
         else
            Print_Result (Result, Prog, Script_Path);
         end if;
      end;
      return Result.Status = CCL.Language.Succeeded;
   end Run_Script;

   procedure Run_REPL (Fuel : Natural) is
      Buffer : String (1 .. CCL.Language.DEFAULT_SOURCE_ROOM);
      Last   : Natural;
      Ignore : Boolean;
   begin
      Put_Line ("CuBit Control Language Workbench");
      Put_Line ("Type :help for help, |> to pipe, or :quit to leave.");
      loop
         Put (PROMPT);
         Get_Line (Buffer, Last);
         if Last = 0 then
            null;
         elsif Buffer (1 .. Last) = ":quit" or else
           Buffer (1 .. Last) = ":q"
         then
            exit;
         else
            Ignore := Run_Session_Source (Buffer (1 .. Last), Fuel);
         end if;
      end loop;
   exception
      when End_Error =>
         New_Line;
   end Run_REPL;

   Script_File : Unbounded_String;
   Input_File  : Unbounded_String;
   Expr_Buf    : Unbounded_String;
   Fuel_Arg    : Natural := DEFAULT_FUEL;
   Fuel_Set    : Boolean := False;
   Idx         : Positive := 1;
   Arg_Count   : constant Natural := Ada.Command_Line.Argument_Count;
   Ok          : Boolean;

begin
   CCL.Sessions.Initialize (Session);
   if Arg_Count = 0 then
      Run_REPL (DEFAULT_FUEL);
      return;
   end if;

   while Idx <= Arg_Count loop
      declare
         Arg : constant String := Ada.Command_Line.Argument (Idx);
      begin
         if Arg = "-h" or else Arg = "--help" then
            Print_Usage;
            return;
         elsif (Arg = "-f" or else Arg = "--file") and then Idx < Arg_Count then
            Idx := Idx + 1;
            Script_File := To_Unbounded_String (Ada.Command_Line.Argument (Idx));
         elsif (Arg = "-i" or else Arg = "--input") and then Idx < Arg_Count then
            Idx := Idx + 1;
            Input_File := To_Unbounded_String (Ada.Command_Line.Argument (Idx));
         elsif Arg = "--fuel" and then Idx < Arg_Count then
            Idx := Idx + 1;
            begin
               Fuel_Arg := Natural'Value (Ada.Command_Line.Argument (Idx));
               Fuel_Set := True;
            exception
               when Constraint_Error =>
                  Put_Line ("error: invalid --fuel value");
                  Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
                  return;
            end;
         else
            if Length (Expr_Buf) > 0 then
               Append (Expr_Buf, " ");
            end if;
            Append (Expr_Buf, Arg);
         end if;
      end;
      Idx := Idx + 1;
   end loop;

   if Length (Script_File) > 0 then
      Ok := Run_Script
        (To_String (Script_File), To_String (Input_File),
         (if Fuel_Set then Fuel_Arg else SCRIPT_FUEL));
   elsif Length (Expr_Buf) > 0 then
      if Length (Input_File) > 0 then
         declare
            In_Raw, In_Lines : Unbounded_String;
            In_Count : Natural;
            In_Ok : Boolean;
            Lowered : constant String :=
              (if Length (Expr_Buf) <= CCL.Interactive.Maximum_Output
               then CCL.Interactive.Lower (To_String (Expr_Buf), Has_Here => False, Basic_Mode => False)
               else To_String (Expr_Buf));
            Result : CCL.Language.Interpretation_Result;
         begin
            Read_All (To_String (Input_File), In_Raw, In_Lines, In_Count, In_Ok);
            if not In_Ok then
               Put_Line ("error: could not open input file '" & To_String (Input_File) & "'");
               Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
               return;
            end if;
            declare
               Prog : constant String :=
                 To_String (Build_Input_Prelude (In_Raw, In_Lines, In_Count)) & Lowered;
            begin
               CCL.Evaluation.Evaluate
                 (Prog, (if Fuel_Set then Fuel_Arg else SCRIPT_FUEL), Result);
               Print_Result (Result, Prog, "<expr>");
            end;
            Ok := Result.Status = CCL.Language.Succeeded;
         end;
      else
         Ok := Run_Session_Source (To_String (Expr_Buf), Fuel_Arg);
      end if;
   else
      Run_REPL (Fuel_Arg);
      Ok := True;
   end if;

   if not Ok then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Main;
