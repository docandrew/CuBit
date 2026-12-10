--  Program interfaces generated from descriptions: an ld-shaped program
--  publishes as the interface ld; calls type-check with its typed
--  parameters, file kinds are distinct types, connectors are reached by their
--  qualified names, and mistakes are type errors before anything runs.
pragma Ada_2022;
with Interfaces;
with CCL.Evaluation;
with Ada.Text_IO; use Ada.Text_IO;
with CCL.Catalog;
with CCL.Language;
with CCL.Compiler;
with CCL.VM;
with CCL.Interfaces.Programs;
with CCL.Sessions;
with CCL.Types;
with CuBit.Canonical_Readers;
with CuBit.Canonical_Writers;
with CuBit.Process_Result_Buffers;
with CuBit.Program_Descriptions;
with CuBit.Result_Signatures;

procedure Main is
   package PD renames CuBit.Program_Descriptions;
   package Programs renames CCL.Interfaces.Programs;
   use type CCL.Catalog.Catalog_Error;
   use type CCL.Language.Analysis_Status;
   use type CCL.Compiler.Compilation_Status;
   use type CCL.VM.Validation_Error;

   Failures, Checks : Natural := 0;
   procedure Check (Condition : Boolean; What : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Put_Line ("FAIL: " & What);
      end if;
   end Check;

   function Description return PD.Signature is
      S : PD.Signature;
      procedure Parameter (Name : String; Kind : PD.Kind; Many, Optional : Boolean := False) is
      begin
         S.Parameters (S.Parameter_Total) :=
           (Of_Kind => Kind, Many => Many, Optional => Optional,
            Name => [others => ' '], Name_Length => Name'Length);
         S.Parameters (S.Parameter_Total).Name (1 .. Name'Length) := Name;
         S.Parameter_Total := S.Parameter_Total + 1;
      end Parameter;
      procedure Add_Connector (Name : String; Element : PD.Element_Kind; Direction : PD.Connector_Direction := PD.Outlet) is
      begin
         S.Connectors (S.Connector_Total) :=
           (Direction => Direction, Element => Element, Signal => PD.Stream, Pages => 1,
            Name => [others => ' '], Name_Length => Name'Length);
         S.Connectors (S.Connector_Total).Name (1 .. Name'Length) := Name;
         S.Connector_Total := S.Connector_Total + 1;
      end Add_Connector;
   begin
      Parameter ("output", PD.Output_File);
      Parameter ("inputs", PD.Input_File, Many => True);
      Parameter ("script", PD.Input_File, Optional => True);
      Parameter ("static", PD.Flag, Optional => True);
      Add_Connector ("unix.stdin", PD.Text_Lines, PD.Inlet);
      Add_Connector ("unix.stderr", PD.Text_Lines);
      Add_Connector ("org.gnu.ld.progress", PD.Integers);
      return S;
   end Description;

   Catalog : CCL.Catalog.Interface_Catalog;
   Grants : CCL.Catalog.Granted_Bindings;
   Bound : Programs.Contracts;
   Error : CCL.Catalog.Catalog_Error;

   Call : constant String :=
     "(ld.run (Ld_Parameters output => (Output_File ""@nvme:0/work/hello"") " &
     "inputs => [(Input_File ""@nvme:0/work/hello.o"")] static => true))";

   function Checks_Out (Text : String) return Boolean is
      Analysis : CCL.Language.Analysis_Result;
   begin
      CCL.Language.Analyze (Text, Catalog, Analysis);
      return CCL.Language.Analysis_Status_Of (Analysis) = CCL.Language.Analysis_Succeeded;
   end Checks_Out;

   --  Compiles, then links against the grants Publish installed.
   function Links (Text : String) return Boolean is
      use type CCL.Catalog.Link_Result;
      Analysis : CCL.Language.Analysis_Result;
      Compiled : CCL.Compiler.Compilation_Result;
      Program : CCL.VM.Program;
      Linked : CCL.Catalog.Link_Result;
   begin
      CCL.Language.Analyze (Text, Catalog, Analysis);
      CCL.Compiler.Compile (Analysis, Compiled);
      if Compiled.Status /= CCL.Compiler.Compilation_Succeeded then
         Put_Line ("  compile: " & Compiled.Status'Image);
         return False;
      end if;
      Program := Compiled.Program;
      CCL.Catalog.Link_Program (Grants, Compiled.Linkage, Program, Linked, Catalog);
      if Linked /= CCL.Catalog.Link_Valid then
         Put_Line ("  link: " & Linked'Image);
      end if;
      return Linked = CCL.Catalog.Link_Valid;
   end Links;

   function Compiles (Text : String) return Boolean is
      Analysis : CCL.Language.Analysis_Result;
      Compiled : CCL.Compiler.Compilation_Result;
      Program : CCL.VM.Validated_Program;
      Valid : CCL.VM.Validation_Error;
   begin
      CCL.Language.Analyze (Text, Catalog, Analysis);
      CCL.Compiler.Compile (Analysis, Compiled);
      if Compiled.Status /= CCL.Compiler.Compilation_Succeeded then
         Put_Line ("  compile: " & Compiled.Status'Image);
         return False;
      end if;
      CCL.VM.Verify (Compiled.Program, Program, Valid);
      if Valid /= CCL.VM.Valid then
         Put_Line ("  verify: " & Valid'Image);
      end if;
      return Valid = CCL.VM.Valid;
   end Compiles;
begin
   Check (Programs.Interface_Name ("ld.app") = "ld", "interface name");
   Check (Programs.Parameters_Type ("binutils-compare.app") = "Binutils_Compare_Parameters",
          "record name");
   Put_Line (Programs.Type_Source ("ld.app", Description));
   CCL.Catalog.Initialize (Catalog);
   Programs.Publish (Catalog, Grants, 0, "ld.app", Description, Bound, Error);
   Check (Error = CCL.Catalog.Catalog_Valid, "ld publishes: " & Error'Image);

   --  The typed call, its connectors, and its outcome, in both engines.
   Check (Checks_Out (Call), "the typed ld call checks");
   Check (Compiles (Call), "the typed ld call compiles and verifies");
   Check (Checks_Out ("(ld.unix.stderr " & Call & ")"), "a connector by its qualified name");
   Check (Checks_Out ("(latest (ld.org.gnu.ld.progress " & Call & "))"), "an Integer connector");
   Check (Checks_Out ("(window 10 (ld.unix.stderr " & Call & "))"), "a text window");
   Check (Checks_Out ("(ld.outcome " & Call & ")"), "a run's outcome is a task");
   Check (Checks_Out ("(match (wait (ld.outcome " & Call & ")) ((Run_Outcome.Finished e) (field e code)) ((Run_Outcome.Stopped) -1) ((Run_Outcome.Failed f) -2))"),
          "waiting on it gives a Run_Outcome: Finished with a Unix_Exit, Stopped, or Failed");
   Check (Compiles ("(match (wait (ld.outcome " & Call & ")) ((Run_Outcome.Finished e) (field e code)) ((Run_Outcome.Stopped) -1) ((Run_Outcome.Failed f) -2))"),
          "waiting on the outcome compiles and verifies");
   --  EXC-001: an unhandled exception is its own typed failure.
   Check (Checks_Out ("(match (wait (ld.outcome " & Call & ")) ((Run_Outcome.Failed f) (match f ((Run_Failure.Unhandled_Exception) 1))) ((Run_Outcome.Finished e) 0) ((Run_Outcome.Stopped) 0))"),
          "Failed carries a Run_Failure: Unhandled_Exception");
   Check (Compiles ("(ld.outcome " & Call & ")"), "a task-returning import compiles and verifies");
   Check (not Checks_Out ("(latest (ld.outcome " & Call & "))"), "an outcome is no stream");
   Check (not Checks_Out ("(ld.com.cubit.exit " & Call & ")"), "there is no exit outlet");
   Check (Compiles ("(ld.unix.stderr " & Call & ")"), "a connector accessor compiles and verifies");
   Check (Checks_Out ("(ld.outlets " & Call & ")"), "a run lists its outlets");
   Check (Checks_Out ("(where (fn ((o Outlet_State)) (field o ended)) (ld.outlets " & Call & "))"),
          "outlet states are records with their counts");
   Check (Compiles ("(ld.outlets " & Call & ")"), "outlets compiles and verifies");
   --  Each operation links against its grant (what a session's run needs).
   Check (Links (Call), "ld.run links");
   Check (Links ("(ld.unix.stderr " & Call & ")"), "an outlet accessor links");
   Check (Links ("(ld.outcome " & Call & ")"), "ld.outcome links");
   Check (Links ("(ld.outlets " & Call & ")"), "ld.outlets links");

   --  Mistakes are type errors.
   Check (not Checks_Out ("(ld.unix.stdin " & Call & ")"), "an inlet has no output accessor");
   Check (not Checks_Out ("(ld.unix.stdout " & Call & ")"), "an undeclared connector is no accessor");
   Check (not Checks_Out
            ("(ld.run (Ld_Parameters output => (Input_File ""@nvme:0/work/hello"") inputs => []))"),
          "an Input_File is not an Output_File");
   Check (not Checks_Out
            ("(ld.run (Ld_Parameters output => ""@nvme:0/work/hello"" inputs => []))"),
          "a String is not an Output_File");
   Check (not Checks_Out
            ("(ld.run (Ld_Parameters output => (Output_File ""x"") inputs => [] verbose => true))"),
          "an undeclared parameter");
   Check (not Checks_Out ("(ld.run (Ld_Parameters inputs => []))"), "a required parameter");

   --  A type mismatch names the field or the operation and both types.
   declare
      use type CCL.Language.Diagnostic_Code;
      Analysis : CCL.Language.Analysis_Result;
      Interpreted : CCL.Language.Interpretation_Result;
      function Image (N : CCL.Types.Name) return String renames CCL.Types.Image;
   begin
      CCL.Language.Analyze
        ("(Ld_Parameters output => (Input_File ""x"") inputs => [])", Catalog, Analysis);
      Check (CCL.Language.Analysis_Diagnostic (Analysis) = CCL.Language.Field_Type_Mismatch
             and then Image (CCL.Language.Analysis_Diagnostic_Subject (Analysis)) = "output"
             and then Image (CCL.Language.Analysis_Diagnostic_Expected (Analysis)) = "Output_File"
             and then Image (CCL.Language.Analysis_Diagnostic_Found (Analysis)) = "Input_File",
             "a field mismatch names the field and both types");
      CCL.Language.Analyze ("(ld.run (Input_File ""x""))", Catalog, Analysis);
      Check (CCL.Language.Analysis_Diagnostic (Analysis) = CCL.Language.Argument_Type_Mismatch
             and then Image (CCL.Language.Analysis_Diagnostic_Subject (Analysis)) = "ld.run"
             and then Image (CCL.Language.Analysis_Diagnostic_Expected (Analysis)) = "Ld_Parameters"
             and then Image (CCL.Language.Analysis_Diagnostic_Found (Analysis)) = "Input_File",
             "an argument mismatch names the operation and both types");
      CCL.Evaluation.Evaluate
        ("(ld.run (Ld_Parameters output => (Input_File ""x"") inputs => []))", 4096, Catalog, Interpreted);
      Put_Line (CCL.Sessions.Result_Value_Image (Interpreted));
      Check (CCL.Sessions.Result_Value_Image (Interpreted) =
               "Expression does not type-check: field output takes Output_File, not Input_File" &
               " at character 34",
             "the console's message for a field mismatch");
      CCL.Evaluation.Evaluate ("(ld.run (Input_File ""x""))", 4096, Catalog, Interpreted);
      Put_Line (CCL.Sessions.Result_Value_Image (Interpreted));
   end;

   --  A second program shares the file types and Run.
   declare
      As : PD.Signature;
      As_Bound : Programs.Contracts;
   begin
      As.Parameters (0) := (Of_Kind => PD.Output_File, Many => False, Optional => False,
                            Name => [others => ' '], Name_Length => 6);
      As.Parameters (0).Name (1 .. 6) := "output";
      As.Parameter_Total := 1;
      Programs.Publish (Catalog, Grants, 1, "as.app", As, As_Bound, Error);
      Check (Error = CCL.Catalog.Catalog_Valid, "as publishes beside ld: " & Error'Image);
      Check (Checks_Out ("(as.outcome (as.run (As_Parameters output => (Output_File ""o""))))"),
             "as runs with the shared types");
      Programs.Publish (Catalog, Grants, 2, "ld.app", Description, Bound, Error);
      Check (Error /= CCL.Catalog.Catalog_Valid, "a program publishes once");
   end;

   --  A program installed in a tree (userspace/ports/gcc/driver.ccl): named
   --  by its last component, with place-only directory parameters.
   declare
      Gcc : PD.Signature;
      Gcc_Bound : Programs.Contracts;
      procedure Parameter (Name : String; Kind : PD.Kind; Many, Optional : Boolean := False) is
      begin
         Gcc.Parameters (Gcc.Parameter_Total) :=
           (Of_Kind => Kind, Many => Many, Optional => Optional,
            Name => [others => ' '], Name_Length => Name'Length);
         Gcc.Parameters (Gcc.Parameter_Total).Name (1 .. Name'Length) := Name;
         Gcc.Parameter_Total := Gcc.Parameter_Total + 1;
      end Parameter;
      Gcc_Call : constant String :=
        "(gcc.run (Gcc_Parameters output => (Output_File ""@nvme:0/work/hello"") " &
        "sources => [(Input_File ""@nvme:0/work/hello.c"")] " &
        "work => (Output_Directory ""@nvme:0/work"") " &
        "toolchain => (Input_Directory ""@nvme:0/toolchain"") optimize => true))";
   begin
      Parameter ("output", PD.Output_File);
      Parameter ("sources", PD.Input_File, Many => True);
      Parameter ("work", PD.Output_Directory);
      Parameter ("toolchain", PD.Input_Directory);
      Parameter ("compile_only", PD.Flag, Optional => True);
      Parameter ("optimize", PD.Flag, Optional => True);
      Check (Programs.Interface_Name ("toolchain/bin/gcc") = "gcc", "a tree program's interface name");
      Check (Programs.Parameters_Type ("toolchain/bin/gcc") = "Gcc_Parameters",
             "a tree program's record name");
      Put_Line (Programs.Type_Source ("toolchain/bin/gcc", Gcc));
      Programs.Publish (Catalog, Grants, 3, "toolchain/bin/gcc", Gcc, Gcc_Bound, Error);
      Check (Error = CCL.Catalog.Catalog_Valid, "gcc publishes: " & Error'Image);
      Check (Checks_Out (Gcc_Call), "the typed gcc call checks");
      Check (Checks_Out ("(gcc.outcome " & Gcc_Call & ")"), "a gcc run's outcome");
   end;

   --  A program staged beneath a launch-table directory (an app built on
   --  CuBit, tests/console-run-staged): named by its file, not its path;
   --  no parameters, one text outlet, so its call is an empty record.
   declare
      Hello : PD.Signature;
      Hello_Bound : Programs.Contracts;
      Staged : constant String := "@system/work/remote/out/userspace/apps/hello/build/hello.app";
      Greeting : constant String := "com.cubit.hello.greeting";
      Run : constant String := "(hello.run (Hello_Parameters))";
   begin
      Hello.Connectors (0) :=
        (Direction => PD.Outlet, Element => PD.Text_Lines, Signal => PD.Stream, Pages => 1,
         Name => [others => ' '], Name_Length => Greeting'Length);
      Hello.Connectors (0).Name (1 .. Greeting'Length) := Greeting;
      Hello.Connector_Total := 1;
      Check (Programs.Interface_Name (Staged) = "hello", "a staged program's interface name");
      Check (Programs.Parameters_Type (Staged) = "Hello_Parameters", "a staged program's record name");
      Programs.Publish (Catalog, Grants, 4, Staged, Hello, Hello_Bound, Error);
      Check (Error = CCL.Catalog.Catalog_Valid, "a staged program publishes: " & Error'Image);
      Check (Checks_Out (Run), "a call with no parameters checks");
      Check (Compiles (Run), "a call with no parameters compiles and verifies");
      Check (Links (Run), "hello.run links");
      Check (Checks_Out ("(window 64 (hello.com.cubit.hello.greeting " & Run & "))"),
             "its outlet by its qualified name");
      Check (Links ("(hello.com.cubit.hello.greeting " & Run & ")"), "its outlet accessor links");
      Check (not Checks_Out ("(hello.run (Hello_Parameters name => ""x""))"), "it takes no parameters");
   end;

   --  programs: refresh and check, typed (CCL.Interfaces.Programs).
   declare
      Directory : Programs.Directory_Contracts;
   begin
      Check (not Programs.Handles (Programs.REFRESH_BINDING)
             and then not Programs.Handles (Programs.CHECK_BINDING),
             "the directory's bindings are clear of every program's");
      Programs.Publish_Directory (Catalog, Grants, Directory, Error);
      Check (Error = CCL.Catalog.Catalog_Valid, "the programs directory publishes: " & Error'Image);
      Check (Checks_Out ("(programs.refresh)"), "programs.refresh checks");
      Check (Links ("(programs.refresh)"), "programs.refresh links");
      Check (Checks_Out ("(length (programs.refresh))"),
             "a refresh is a List<Program_Entry>");
      Check (Checks_Out ("(where (fn ((p Program_Entry)) (= (field p state) Program_State.Refused)) " &
                         "(programs.refresh))"), "entries have a Program_State");
      Check (Checks_Out ("(programs.check (Input_File ""@system/work/generations/hello/1.app""))"),
             "programs.check takes an Input_File");
      Check (Links ("(field (programs.check (Input_File ""x"")) why)"), "programs.check links");
      Check (not Checks_Out ("(programs.check ""x"")"), "a program name is an Input_File, not a String");
      Programs.Publish_Directory (Catalog, Grants, Directory, Error);
      Check (Error /= CCL.Catalog.Catalog_Valid, "the directory publishes once");
   end;

   --  Typed process result signatures, canonical writers, and result buffers.
   declare
      package RS renames CuBit.Result_Signatures;
      package RB renames CuBit.Process_Result_Buffers;
      package CW renames CuBit.Canonical_Writers;
      package CR renames CuBit.Canonical_Readers;
      use type RS.Validation;
      use type RS.Identity;
      use type RB.Buffer_State;
      Sig_Text : constant String :=
        "(type Wc_Result (record (lines Integer) (words Integer) (bytes Integer) (label String) (ok Boolean)))";
      Digest : constant RS.Identity := [for I in RS.Identity_Index => Interfaces.Unsigned_8 (I)];
      Wrong_Digest : constant RS.Identity := [others => 16#FF#];
      Desc : RS.Bytes (1 .. RS.Maximum_Descriptor_Bytes);
      Desc_Len : RS.Descriptor_Length;
      Accepted : Boolean;
      Page : RB.Page_Array;
      Out_Buf : String (1 .. RB.Maximum_Value_Bytes);
      Out_Len : RB.Value_Length;
      State : RB.Buffer_State;
      W_Buf : String (1 .. CW.Maximum_Canonical) := [others => ' '];
      W_Len : Natural := 0;
      W_OK : Boolean := True;
      Pos : Positive := 1;
      R_OK : Boolean := True;
      R_Text : CR.Text;
   begin
      RS.Encode ("Wc_Result", Sig_Text, Digest, Desc, Desc_Len, Accepted);
      Check (Accepted and then RS.Validate (Desc (1 .. Desc_Len)) = RS.Valid,
             "result signature descriptor encodes and validates");
      Check (RS.Root_Of (Desc (1 .. Desc_Len)) = "Wc_Result"
             and then RS.Signature_Of (Desc (1 .. Desc_Len)) = Sig_Text
             and then RS.Identity_Of (Desc (1 .. Desc_Len)) = Digest,
             "result signature descriptor round-trips root, text, and digest");

      --  Canonical writer -> canonical reader round-trip with escapes.
      CW.Put_Text (W_Buf, W_Len, W_OK, CW.To_Text ("hi ""cubit""" & ASCII.LF & "path\x"));
      Check (W_OK and then W_Len > 0, "canonical writer escapes string");
      CR.Read_Text (W_Buf (1 .. W_Len), Pos, R_OK, R_Text);
      CR.Finish (W_Buf (1 .. W_Len), Pos, R_OK);
      Check (R_OK and then CR.Image (R_Text) = "hi ""cubit""" & ASCII.LF & "path\x",
             "canonical reader recovers escaped string");

      --  Result page buffer round-trip & fail-closed checks.
      RB.Initialize (Page);
      RB.Read_Value (Page, Digest, Out_Buf, Out_Len, State);
      Check (State = RB.Empty and then Out_Len = 0, "initialized result buffer reads Empty");
      RB.Write_Value
        (Page, Digest,
         "(Wc_Result lines => 12 words => 45 bytes => 310 label => ""ok"" ok => true)", Accepted);
      Check (Accepted, "result buffer accepts valid canonical value");
      RB.Read_Value (Page, Digest, Out_Buf, Out_Len, State);
      Check (State = RB.Published
             and then Out_Buf (1 .. Out_Len) =
               "(Wc_Result lines => 12 words => 45 bytes => 310 label => ""ok"" ok => true)",
             "result buffer round-trips published value");
      RB.Read_Value (Page, Wrong_Digest, Out_Buf, Out_Len, State);
      Check (State = RB.Wrong_Signature and then Out_Len = 0,
             "result buffer rejects mismatched signature identity");
   end;

   --  Program with native typed parameters AND typed process result.
   declare
      Wc_Desc : PD.Signature;
      Wc_Bound : Programs.Contracts;
      Param_Sig : constant String :=
        "(type Wc_Params (record (path String) (show_bytes Boolean true)))";
      Result_Sig : constant String :=
        "(type Wc_Result (record (lines Integer) (words Integer) (bytes Integer)))";
      Wc_Call : constant String :=
        "(wc.run (Wc_Params path => ""@system/work/notes.txt""))";
      Wc_Match : constant String :=
        "(match (wait (wc.outcome " & Wc_Call & ")) " &
        "((Wc_Outcome.Finished r) (field r words)) " &
        "((Wc_Outcome.Stopped) -1) " &
        "((Wc_Outcome.Failed f) (match f " &
        "((Result_Failure.Exception_Raised) -2) " &
        "((Result_Failure.Non_Zero_Exit c) c) " &
        "((Result_Failure.Result_Missing) -3) " &
        "((Result_Failure.Result_Invalid) -4))))";
   begin
      Programs.Publish
        (Catalog, Grants, 5, "@system/work/remote/out/userspace/apps/wc/build/wc.app",
         Wc_Desc, Wc_Bound, Error,
         Native_Parameters => Param_Sig,
         Parameters_Root => "Wc_Params",
         Result_Signature => Result_Sig,
         Result_Root => "Wc_Result");
      Check (Error = CCL.Catalog.Catalog_Valid and then Wc_Bound.Has_Typed_Result,
             "native typed-param + typed-result program publishes: " & Error'Image);
      Check (Checks_Out (Wc_Call), "native typed-param call checks");
      Check (Compiles (Wc_Call), "native typed-param call compiles and verifies");
      Check (Links (Wc_Call), "native typed-param call links");
      Check (Checks_Out (Wc_Match), "typed process result outcome match checks");
      Check (Compiles (Wc_Match), "typed process result outcome match compiles and verifies");
      Check (Links (Wc_Match), "typed process result outcome match links");
      Check (not Checks_Out ("(match (wait (wc.outcome " & Wc_Call & ")) " &
                             "((Wc_Outcome.Finished r) (field r nonexistent)) " &
                             "((Wc_Outcome.Stopped) 0) ((Wc_Outcome.Failed f) 0))"),
             "wrong field on typed process result is a static type error");
   end;

   Put_Line ("ccl-programs:" & Checks'Image & " checks," & Failures'Image & " failures");
   if Failures /= 0 then
      raise Program_Error;
   end if;
end Main;
