with CCL.Evaluation;
with Ada.Text_IO; use Ada.Text_IO;
with CCL.Language; use CCL.Language;
   use CCL.Evaluation;
with CCL.Language.Views; use CCL.Language.Views;
with CCL.Catalog;
with CCL.Compiler;
with CCL.Format;
with CCL.Sessions;
with CCL.VM; use CCL.VM;
with CCL.Typed_Values;
with CCL.Types;

--  Record field defaults and named construction (docs/ccl-launch-parameters.md):
--  each through the interpreter, BASIC and back, compiler, verifier, VM and CCLB.
procedure Record_Default_Tests is
   use type CCL.Compiler.Compilation_Status;
   use type CCL.Format.Format_Error;
   use type CCL.Format.Byte_Array;
   Catalog : CCL.Catalog.Interface_Catalog;
   R : Interpretation_Result;
   A, B : Conversion;
   Analysis : Analysis_Result;
   Compiled : CCL.Compiler.Compilation_Result;
   Checked : Validated_Program;
   Validation : Validation_Error;
   Executed : Execution_Result;
   Data, Encoded : CCL.Format.Byte_Array;
   Length, Encoded_Length : CCL.Format.Module_Length;
   Error : CCL.Format.Format_Error;
   Limits : CCL.Format.Resource_Limits;
   Decoded : Program;
   Linkage : CCL.Catalog.Linkage_Table;
   Prefix : constant String :=
     "(type Mode (enum Fast Safe)) (type Count (range 1 4096)) " &
     "(type Limits (record (name String) (connections Count 1024) (verbose Boolean false) " &
     "(mode Mode Mode.Fast) (ports (List Integer) []))) ";
   function Mode_Of (Expression : String) return String is
     ("(if (= (field " & Expression & " mode) Mode.Fast) 1 2)");
   procedure Check (Source, Expected, VM_Expected : String) is
   begin
      Evaluate (Source, 4096, R);
      Put_Line ("checking: " & Source);
      if R.Status /= Succeeded then Put_Line (R.Status'Image & " " & R.Diagnostic'Image); end if;
      if CCL.Sessions.Result_Image (R) /= Expected then Put_Line ("got: " & CCL.Sessions.Result_Image (R)); end if;
      pragma Assert (R.Status = Succeeded);
      pragma Assert (CCL.Sessions.Result_Image (R) = Expected);
      Convert (Source, Lisp, Basic, Catalog, A);
      pragma Assert (A.Status = Converted);
      Convert (A.Rendered.Data (1 .. A.Rendered.Length), Basic, Lisp, Catalog, B);
      if B.Status /= Converted or else A.Canonical /= B.Canonical then
         Put_Line (A.Rendered.Data (1 .. A.Rendered.Length));
         Put_Line (B.Status'Image & " " & B.Diagnostic'Image & B.Position'Image);
         Put_Line ("A: " & A.Canonical.Data (1 .. A.Canonical.Length));
         Put_Line ("B: " & B.Canonical.Data (1 .. B.Canonical.Length));
      end if;
      pragma Assert (B.Status = Converted and A.Canonical = B.Canonical);
      Evaluate (B.Canonical.Data (1 .. B.Canonical.Length), 4096, R);
      pragma Assert (R.Status = Succeeded and CCL.Sessions.Result_Image (R) = Expected);
      Analyze (Source, Analysis);
      CCL.Compiler.Compile (Analysis, Compiled);
      pragma Assert (Compiled.Status = CCL.Compiler.Compilation_Succeeded);
      Verify (Compiled.Program, Checked, Validation);
      if Validation /= Valid then Put_Line (Validation'Image); end if;
      pragma Assert (Validation = Valid);
      Execute (Checked, 4096, Executed);
      pragma Assert (Executed.Status = Completed);
      if Value_Image (Compiled.Program.Data_Types, Executed.Result_Value) /= VM_Expected then
         Put_Line ("VM got: " & Value_Image (Compiled.Program.Data_Types, Executed.Result_Value));
      end if;
      pragma Assert (Value_Image (Compiled.Program.Data_Types, Executed.Result_Value) = VM_Expected);
      CCL.Format.Encode (Compiled.Program, (4096, 4096, 1), Data, Length, Error, Validation);
      pragma Assert (Error = CCL.Format.Format_Valid);
      CCL.Format.Decode (Data, Length, Decoded, Linkage, Limits, Error, Validation);
      pragma Assert (Error = CCL.Format.Format_Valid);
      Verify (Decoded, Checked, Validation);
      pragma Assert (Validation = Valid);
      Execute (Checked, 4096, Executed);
      pragma Assert (Executed.Status = Completed);
      pragma Assert (Value_Image (Decoded.Data_Types, Executed.Result_Value) = VM_Expected);
      CCL.Format.Encode (Decoded, Limits, Encoded, Encoded_Length, Error, Validation);
      pragma Assert (Error = CCL.Format.Format_Valid and Length = Encoded_Length and Data = Encoded);
   end Check;
   procedure Reject (Source : String; Code : Diagnostic_Code) is
   begin
      Evaluate (Source, 4096, R);
      if R.Diagnostic /= Code then Put_Line (Source & " -> " & R.Diagnostic'Image & "; expected " & Code'Image); end if;
      pragma Assert (R.Status in Parse_Failed | Type_Check_Failed);
      pragma Assert (R.Diagnostic = Code and not R.Has_Value);
      pragma Assert (R.Fuel_Remaining = 4096);
   end Reject;
begin
   CCL.Catalog.Initialize (Catalog);
   --  Every field but name has a default.
   Check (Prefix & "(field (Limits ""a"") connections)", "Integer: 1024", " 1024");
   Check (Prefix & "(field (Limits name => ""a"") verbose)", "Boolean: false", "false");
   Check (Prefix & Mode_Of ("(Limits ""a"")"), "Integer: 1", " 1");
   Check (Prefix & "(length (field (Limits ""a"") ports))", "Integer: 0", " 0");
   --  Named fields (Ada's field => value) in any order; positional first.
   Check (Prefix & "(field (Limits connections => 7 name => ""a"") connections)", "Integer: 7", " 7");
   Check (Prefix & "(field (Limits ""a"" 9 mode => Mode.Safe) connections)", "Integer: 9", " 9");
   Check (Prefix & Mode_Of ("(Limits ""a"" mode => Mode.Safe)"), "Integer: 2", " 2");
   Check (Prefix & "(field (Limits ""a"" 5 true Mode.Safe [1 2]) verbose)", "Boolean: true", "true");
   Check (Prefix & "(sum (field (Limits ports => [3 4] name => ""b"") ports))", "Integer: 7", " 7");
   --  A named value is checked against its field's type.
   Reject (Prefix & "(Limits name => ""a"" connections => 0)", Value_Out_Of_Range);
   Reject (Prefix & "(Limits name => ""a"" verbose => 3)", Field_Type_Mismatch);
   Reject (Prefix & "(Limits name => ""a"" bogus => 3)", Unknown_Field_Argument);
   Reject (Prefix & "(Limits ""a"" name => ""b"")", Repeated_Field_Argument);
   Reject (Prefix & "(Limits connections => 3 connections => 4 name => ""b"")", Repeated_Field_Argument);
   Reject (Prefix & "(Limits connections => 3)", Missing_Field_Argument);
   Reject (Prefix & "(Limits name => ""a"" 5)", Positional_After_Named);
   --  Defaults are constants of their field's type.
   Reject ("(type R (record (x Integer true))) 0", Invalid_Field_Default);
   Reject ("(type P (range 1 10)) (type R (record (p P 11))) 0", Invalid_Field_Default);
   Reject ("(type C (enum Red Blue)) (type D (enum Green)) (type R (record (c C D.Green))) 0", Invalid_Field_Default);
   Reject ("(type R (record (xs (List Integer) 0))) 0", Invalid_Field_Default);
   Reject ("(type R (record (b Boolean []))) 0", Invalid_Field_Default);
   --  String defaults: constants of String, held once by the registry.
   declare
      Strings : constant String :=
        "(type Browser (record (start_url String ""about:blank"") (profile String """") " &
        "(quote String ""say \""hi\""\n\\ \tok"") (zoom Boolean true))) ";
      Long : constant String (1 .. 1_024) := [others => 'a'];
      Typed : CCL.Typed_Values.Check_Result;
   begin
      Check (Strings & "(field (Browser) start_url)", "String: about:blank", "<text>");
      Check (Strings & "(length (field (Browser) profile))", "Integer: 0", " 0");
      Check (Strings & "(length (field (Browser) quote))", "Integer: 14", " 14");
      Check (Strings & "(field (Browser profile => ""me"") start_url)", "String: about:blank", "<text>");
      Check (Strings & "(field (Browser ""x"") start_url)", "String: x", "<text>");
      --  Filled many times, a default shares its declaration's literal text.
      Check (Strings & "(length (concat (field (Browser) start_url) (concat (field (Browser) start_url) " &
             "(field (Browser) start_url))))", "Integer: 33", " 33");
      --  At the bound, and multi-byte UTF-8 (U+00E9, U+20AC, U+1F600).
      Check ("(type L (record (s String """ & Long & """))) (length (field (L) s))", "Integer: 1024", " 1024");
      Check ("(type U (record (s String ""caf" & Character'Val (16#C3#) & Character'Val (16#A9#) &
             Character'Val (16#E2#) & Character'Val (16#82#) & Character'Val (16#AC#) &
             Character'Val (16#F0#) & Character'Val (16#9F#) & Character'Val (16#98#) & Character'Val (16#80#) &
             """))) (length (field (U) s))", "Integer: 12", " 12");
      --  Canonical rendering keeps the default's spelling (escapes too).
      Convert (Strings & "0", Lisp, Basic, Catalog, A);
      pragma Assert (A.Status = Converted);
      Convert (Strings & "0", Lisp, Lisp, Catalog, B);
      pragma Assert (B.Status = Converted);
      Put_Line (B.Rendered.Data (1 .. B.Rendered.Length));
      declare
         Declared : constant String :=
           "(type Browser (record (start_url String ""about:blank"") (profile String """") " &
           "(quote String ""say \""hi\""\n\\ \tok"") (zoom Boolean true)))";
      begin
         pragma Assert (B.Rendered.Length >= Declared'Length and then
                        B.Rendered.Data (1 .. Declared'Length) = Declared);
      end;
      --  The type checker fills every default for (Root).
      CCL.Typed_Values.Check (Strings, "Browser", "(Browser)", Typed);
      pragma Assert (Typed.Success);
      Put_Line (Typed.Canonical (1 .. Typed.Length));
      pragma Assert
        (Typed.Canonical (1 .. Typed.Length) =
         "(Browser start_url => ""about:blank"" profile => """" quote => ""say \""hi\""\n\\ " &
         ASCII.HT & "ok"" zoom => true)");
      CCL.Typed_Values.Check (Strings, "Browser", "(Browser profile => ""work"")", Typed);
      pragma Assert (Typed.Success and then
        Typed.Canonical (1 .. Typed.Length) =
         "(Browser start_url => ""about:blank"" profile => ""work"" quote => ""say \""hi\""\n\\ " &
         ASCII.HT & "ok"" zoom => true)");
      --  Refused: not a constant, the wrong type, past the bound, not UTF-8.
      Reject ("(type R (record (s String (concat ""a"" ""b"")))) 0", Invalid_Field_Default);
      Reject ("(type R (record (s String x))) 0", Invalid_Field_Default);
      Reject ("(type R (record (n Integer ""1""))) 0", Invalid_Field_Default);
      Reject ("(type R (record (b Boolean ""true""))) 0", Invalid_Field_Default);
      Reject ("(type R (record (s String 3))) 0", Invalid_Field_Default);
      Reject ("(type R (record (s String """ & Long & "a""))) 0", Invalid_Field_Default);
      Reject ("(type R (record (s String ""a" & Character'Val (16#FF#) & """))) 0", Invalid_Field_Default);
      Reject ("(type R (record (s String """ & Character'Val (16#C0#) & Character'Val (16#AF#) & """))) 0",
              Invalid_Field_Default);
      Reject ("(type R (record (s String """ & Character'Val (16#ED#) & Character'Val (16#A0#) &
              Character'Val (16#80#) & """))) 0", Invalid_Field_Default);
      Reject ("(type R (record (s String ""abc" & Character'Val (16#E2#) & Character'Val (16#82#) & """))) 0",
              Invalid_Field_Default);
      Reject ("(type R (record (s String ""abc))) 0", Unterminated_String);
   end;
   --  An imported type's String default: its text travels with the type
   --  (Import_Definition holds it in the catalog's registry), and filling
   --  it in a source that does not spell it grows the literal text room.
   declare
      Text : constant String (1 .. 600) := [others => 'n'];
      Declared : Analysis_Result;
      Published : CCL.Types.Type_Reference;
      Imported : CCL.Types.Import_Result;
      Visible : CCL.Catalog.Interface_Catalog;
      use type CCL.Types.Import_Result;
   begin
      Analyze ("(type Long_Note (record (text String """ & Text & """) (n Integer 3))) 0", Declared);
      pragma Assert (Analysis_Status_Of (Declared) = Analysis_Succeeded);
      CCL.Catalog.Initialize (Visible);
      CCL.Catalog.Publish_Type
        (Visible, Analysis_Types (Declared),
         CCL.Types.Find (Analysis_Types (Declared), CCL.Types.Named ("Long_Note")), Published, Imported);
      pragma Assert (Imported = CCL.Types.Imported);
      declare
         Source : constant String := "(concat (field (Long_Note) text) (field (Long_Note) text))";
         --  A room of the source's length cannot hold the text it fills in;
         --  Analysis_Of grows it.
         Exact : Sized_Analysis (Source_Room => Source'Length, Last_Node => DEFAULT_NODE_ROOM - 1);
         Used : constant Sized_Analysis := Analysis_Of (Source, Visible);
      begin
         Analyze (Source, Visible, Exact);
         pragma Assert (Analysis_Diagnostic (Exact) = Text_Storage_Full);
         if Analysis_Status_Of (Used) /= Analysis_Succeeded then
            Put_Line ("imported default: " & Analysis_Diagnostic (Used)'Image);
         end if;
         pragma Assert (Analysis_Status_Of (Used) = Analysis_Succeeded);
         CCL.Compiler.Compile (Used, Compiled);
         pragma Assert (Compiled.Status = CCL.Compiler.Compilation_Succeeded);
      end;
      --  Published again from another registry with another text: a conflict.
      Analyze ("(type Long_Note (record (text String ""other"") (n Integer 3))) 0", Declared);
      CCL.Catalog.Publish_Type
        (Visible, Analysis_Types (Declared),
         CCL.Types.Find (Analysis_Types (Declared), CCL.Types.Named ("Long_Note")), Published, Imported);
      pragma Assert (Imported = CCL.Types.Conflicting_Definition);
      --  The same text: the same definition.
      Analyze ("(type Long_Note (record (text String """ & Text & """) (n Integer 3))) 0", Declared);
      CCL.Catalog.Publish_Type
        (Visible, Analysis_Types (Declared),
         CCL.Types.Find (Analysis_Types (Declared), CCL.Types.Named ("Long_Note")), Published, Imported);
      pragma Assert (Imported = CCL.Types.Imported);
   end;
   Put_Line ("CCL record defaults: interpreter, BASIC, compiler, verifier, VM and CCLB roundtrip PASS");
end Record_Default_Tests;
