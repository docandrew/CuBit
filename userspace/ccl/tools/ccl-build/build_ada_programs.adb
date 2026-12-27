with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Characters.Handling;
with Ada.Directories;
with Ada.Environment_Variables;
with Ada.Exceptions;
with Ada.Strings.Fixed;
with Ada.Text_IO;
with Interfaces.C.Strings;
with Build_Platform;
with Build_Steps;
with Build_Timing;
with Storehouse.Hex;
with Storehouse.Paths;

package body Build_Ada_Programs is
   use Build_Steps;
   use Build_Declarations;

   --  GNAT's file names: units' sources, objects, library information.
   Spec_Suffix : constant String := ".ads";
   Body_Suffix : constant String := ".adb";
   Object_Suffix : constant String := ".o";
   ALI_Suffix : constant String := ".ali";
   --  -fstack-usage (Build_Declarations.Switches_For) writes one per compile,
   --  empty for a unit with no code; kept so frame sizes can be inspected.
   Stack_Usage_Suffix : constant String := ".su";
   Binder_Prefix : constant String := "b__";
   Generated_Directory : constant String := "generated";
   Startup_Spec : constant String := "startup.ads";
   --  Its body: the startup check, run while the package elaborates (CAP-003).
   Startup_Body : constant String := "startup.adb";
   --  The typed-parameter binding ccl-manifest writes beside them (empty
   --  for a program that declares no parameters).
   Parameters_Spec : constant String := "parameters.ads";
   Parameters_Body : constant String := "parameters.adb";
   Process_Result_Spec : constant String := "process_result.ads";
   Process_Result_Body : constant String := "process_result.adb";
   Manifest_Assembly : constant String := "manifest.S";
   Manifest_Object_Name : constant String := "manifest.o";
   Manifest_File : constant String := "manifest.ccl";
   --  The runtime's search path files (GNAT's --RTS layout).
   Source_Path_File : constant String := "ada_source_path";
   Object_Path_File : constant String := "ada_object_path";
   Program_Directory : constant String := "bin";
   AArch64_Prefix : constant String := "aarch64-";
   Compiler_Name : constant String := "gcc";
   Binder_Name : constant String := "gnatbind";
   --  gnatbind's list of the objects to link, in b__main.adb.
   Object_List_First : constant String := "--  BEGIN Object file/option list";
   Object_List_Last : constant String := "--  END Object file/option list";
   Object_List_Item : constant String := "--   ";
   --  The "W" (with) lines of a .ali file: W unit%s source library.
   With_Line : constant String := "W ";
   Short_Identity : constant := 12;
   --  Embedded blobs (docs/device-matching.md, "Firmware"): the generated
   --  package that names them, each blob's object and its licence.
   Embedded_Spec : constant String := "embedded.ads";
   Embedded_Directory : constant String := "embedded";
   Licence_Directory : constant String := "licenses";
   --  The name each blob has in its objcopy step, so its symbols are
   --  _binary_blob_* whatever the file is called.
   Blob_Input : constant String := "blob";
   Blob_Symbol_Prefix : constant String := "_binary_" & Blob_Input;
   --  The three symbols objcopy -I binary defines for it.
   type Suffix_Text is access constant String;
   Start_Suffix : aliased constant String := "_start";
   End_Suffix : aliased constant String := "_end";
   Size_Suffix : aliased constant String := "_size";
   Blob_Symbol_Suffixes : constant array (1 .. 3) of Suffix_Text :=
     [Start_Suffix'Access, End_Suffix'Access, Size_Suffix'Access];
   Embedded_Symbol_Prefix : constant String := "cubit_blob_";
   Objcopy_Name : constant String := "objcopy";
   --  An empty section marks the object's stack non-executable, as every
   --  assembler output here does (ld warns otherwise).
   Stack_Note : constant String := "empty";
   Stack_Note_Section : constant String := ".note.GNU-stack=";
   --  The host program that downloads a Fetch blob or tree, found on PATH.
   Fetcher_Name : constant String := "curl";
   --  The host programs that unpack a fetched Tar_Gz tree, found on PATH,
   --  the names their files have in its work directory, and the one
   --  top directory a source archive holds, which is removed.
   Decompressor_Name : constant String := "gzip";
   Archiver_Name : constant String := "tar";
   Archive_File : constant String := "archive.tar.gz";
   Unpacked_Archive_File : constant String := "archive.tar";
   Unpacked_Tree : constant String := "tree";
   Top_Directories : constant := 1;
   Build_Id_Switch : constant String := "-Wl,--build-id=sha1";

   package Name_Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);
   package Identity_Maps is new Ada.Containers.Indefinite_Ordered_Maps (String, Digest);
   package Identity_Names is new Ada.Containers.Indefinite_Ordered_Maps (String, String);

   function "/" (Directory, Name : String) return String is (Directory & "/" & Name);

   function Ends_With (Text, Suffix : String) return Boolean is
     (Text'Length >= Suffix'Length and then Text (Text'Last - Suffix'Length + 1 .. Text'Last) = Suffix);

   function Inside (Path, Directory : String) return Boolean is
     (Path'Length > Directory'Length + 1
      and then Path (Path'First .. Path'First + Directory'Length - 1) = Directory
      and then Path (Path'First + Directory'Length) = '/');

   function Base (File : String) return String is
     (File (File'First .. Ada.Strings.Fixed.Index (File, ".", Ada.Strings.Backward) - 1));

   procedure Need_Relative (Path, What : String) is
   begin
      if not Storehouse.Paths.Is_Relative (Path) then
         raise Step_Error with What & " """ & Path & """ is not a relative path without . or ..";
      end if;
   end Need_Relative;

   --  Path, written relative to Directory with ".." allowed (a runtime's
   --  search path files), as a plain relative path from the tree's root.
   function Resolve (Directory, Path : String) return String is
      Result : Unbounded_String := To_Unbounded_String (Directory);
      First : Positive := Path'First;
   begin
      while First <= Path'Last loop
         declare
            Last : Natural := Ada.Strings.Fixed.Index (Path (First .. Path'Last), "/");
         begin
            if Last = 0 then Last := Path'Last + 1; end if;
            declare
               Part : constant String := Path (First .. Last - 1);
               Slash : Natural;
            begin
               if Part = ".." then
                  Slash := Ada.Strings.Fixed.Index (To_String (Result), "/", Ada.Strings.Backward);
                  if Length (Result) = 0 then
                     raise Step_Error with Path & " leaves the source tree";
                  end if;
                  Result := (if Slash = 0 then Null_Unbounded_String
                             else Unbounded_Slice (Result, 1, Slash - 1));
               elsif Part /= "." and then Part /= "" then
                  Result := (if Length (Result) = 0 then To_Unbounded_String (Part) else Result & "/" & Part);
               end if;
            end;
            First := Last + 1;
         end;
      end loop;
      return To_String (Result);
   end Resolve;

   --  A blob's name as an Ada identifier (guc-firmware: Guc_Firmware) and
   --  as a symbol suffix (guc_firmware).
   function Ada_Name (Name : String) return String is
      Result : String := Name;
      Word_Start : Boolean := True;
   begin
      for C of Result loop
         if C = '-' then
            C := '_';
            Word_Start := True;
         elsif Word_Start then
            C := Ada.Characters.Handling.To_Upper (C);
            Word_Start := False;
         end if;
      end loop;
      return Result;
   end Ada_Name;

   function Symbol_Name (Name : String) return String is
     (Embedded_Symbol_Prefix & Ada.Characters.Handling.To_Lower (Ada_Name (Name)));

   --  A host program's absolute path, from this tool's PATH.
   function Host_Program (Name : String) return String is
      Search : constant String :=
        (if Ada.Environment_Variables.Exists ("PATH") then Ada.Environment_Variables.Value ("PATH") else "");
      First : Positive := Search'First;
   begin
      while First <= Search'Last loop
         declare
            Last : Natural := Ada.Strings.Fixed.Index (Search (First .. Search'Last), ":");
         begin
            if Last = 0 then Last := Search'Last + 1; end if;
            declare
               Candidate : constant String := Search (First .. Last - 1) / Name;
            begin
               if Last > First and then Ada.Directories.Exists (Candidate)
                 and then Build_Platform.Is_Executable (Candidate)
               then
                  return Candidate;
               end if;
            end;
            First := Last + 1;
         end;
      end loop;
      raise Step_Error with Name & " is not on PATH: a Fetch blob or tree that is not yet stored needs it";
   end Host_Program;

   --  Downloads URL into File with an empty environment, following
   --  redirects, over http or https only.
   procedure Download (URL, File, Directory : String) is
      use Interfaces.C.Strings;
      Arguments : Build_Platform.Argument_List :=
        [New_String (Fetcher_Name), New_String ("-sSfL"), New_String ("--proto"),
         New_String ("=http,https"), New_String ("-o"), New_String (File), New_String (URL),
         Null_Ptr];
      Status : Integer;
   begin
      Build_Platform.Run (Host_Program (Fetcher_Name), Arguments, Directory, "", Status);
      for A of Arguments loop
         Free (A);
      end loop;
      if Status /= 0 then
         raise Step_Error with "fetching " & URL & " failed (" & Fetcher_Name & " exit status" &
           Integer'Image (Status) & ")";
      end if;
   end Download;

   --  Runs a host program with an empty environment, failing on a nonzero
   --  exit status.
   procedure Run_Host (Name : String; Arguments : in out Build_Platform.Argument_List;
                       Directory, Standard_Output, What : String) is
      use Interfaces.C.Strings;
      Status : Integer;
   begin
      Build_Platform.Run (Host_Program (Name), Arguments, Directory, Standard_Output, Status);
      for A of Arguments loop
         Free (A);
      end loop;
      if Status /= 0 then
         raise Step_Error with What & " failed (" & Name & " exit status" & Integer'Image (Status) & ")";
      end if;
   end Run_Host;

   procedure Fetch_Tree (Store : Build_Store.Store; T : Build_Declarations.Fetched_Tree; Ran : out Boolean) is
      use Interfaces.C.Strings;
      Name : constant String := To_String (T.Name);
      URL : constant String := To_String (T.URL);
   begin
      Ran := False;
      if Store.Contains (Tree, T.Tree) then
         return;
      end if;
      declare
         Work : constant String := Store.New_Work;
         Unpacked : constant String := Work / Unpacked_Tree;
         Identity : Digest;
      begin
         Download (URL, Work / Archive_File, Work);
         case T.Format is
            when Tar_Gz =>
               declare
                  Decompress : Build_Platform.Argument_List :=
                    [New_String (Decompressor_Name), New_String ("-d"), New_String ("-c"),
                     New_String (Work / Archive_File), Null_Ptr];
                  Unpack : Build_Platform.Argument_List :=
                    [New_String (Archiver_Name), New_String ("-x"), New_String ("-f"),
                     New_String (Work / Unpacked_Archive_File),
                     New_String ("--strip-components=" & Ada.Strings.Fixed.Trim
                                   (Natural'Image (Top_Directories), Ada.Strings.Left)),
                     New_String ("--no-same-owner"), New_String ("-C"), New_String (Unpacked), Null_Ptr];
               begin
                  Run_Host (Decompressor_Name, Decompress, Work, Work / Unpacked_Archive_File,
                            "decompressing " & URL);
                  Ada.Directories.Create_Directory (Unpacked);
                  Run_Host (Archiver_Name, Unpack, Work, "", "unpacking " & URL);
               end;
         end case;
         Identity := Build_Store.Hash_Tree (Unpacked);
         if Identity /= T.Tree then
            Build_Store.Remove (Work);
            --  Identities first: GNAT bounds exception messages, and a long
            --  URL may be cut off.
            raise Step_Error with "tree identity is " & Storehouse.Hex.Image (Identity) & ", pinned " &
              Storehouse.Hex.Image (T.Tree) & ": library " & Name & " from " & URL;
         end if;
         Store.Put_Tree (Unpacked, Identity);
         Build_Store.Remove (Work);
         Ran := True;
      exception
         when Step_Error | Build_Platform.Platform_Error | Build_Store.Store_Error =>
            if Ada.Directories.Exists (Work) then
               Build_Store.Remove (Work);
            end if;
            raise;
      end;
   end Fetch_Tree;

   procedure Build
     (Store : Build_Store.Store; Source_Root : String;
      Profile : Parameters; Program : Ada_Program;
      Compiler, Binutils : Digest; Result : out Report; Jobs : Positive := 1;
      Build_Dir : String := Default_Build_Directory)
   is
      Directory : constant String := To_String (Program.Directory);
      Objects : constant String := Directory / Build_Dir;
      Runtime : constant String := To_String (Profile.Runtime);
      Prefix : constant String := To_String (Profile.Compiler_Tools.Prefix);
      Is_AArch64 : constant Boolean :=
        Prefix'Length >= AArch64_Prefix'Length
        and then Prefix (Prefix'First .. Prefix'First + AArch64_Prefix'Length - 1) = AArch64_Prefix;
      Generated : constant String := Objects / Generated_Directory;

      --  The libraries' archives, in the program's library order.
      Archives : String_Vectors.Vector;

      --  A unit's switches: the first group naming it (the program's own,
      --  then its libraries'); otherwise the program's.
      function Switches_For (File, Unit_Directory : String) return String_Vectors.Vector is
      begin
         for G of Program.Units loop
            if G.Files.Contains (File) then return G.Switches; end if;
         end loop;
         for G of Program.Directory_Code loop
            if To_String (G.Directory) = Unit_Directory then return G.Switches; end if;
         end loop;
         return Program.Compiler;
      end Switches_For;

      --  Where a path in the steps' layout is on this host: in a fetched
      --  tree's store entry, or in the source tree.
      function Host_Path (Path : String) return String is
      begin
         for T of Program.Trees loop
            declare
               Placed : constant String := External_Directory / To_String (T.Name);
            begin
               if Path = Placed then
                  return Store.Path_Of (Tree, T.Tree);
               elsif Inside (Path, Placed) then
                  return Store.Path_Of (Tree, T.Tree) / Path (Path'First + Placed'Length + 1 .. Path'Last);
               end if;
            end;
         end loop;
         return Source_Root / Path;
      end Host_Path;

      --  Snapshots of the source tree, each stored once per build.
      Snapshots : Identity_Maps.Map;
      function Snapshot (Path : String; Kind : Entry_Kind) return Digest is
         Key : constant String := Entry_Kind'Image (Kind) & ":" & Path;
         Identity : Digest;
      begin
         Need_Relative (Path, "source");
         if not Snapshots.Contains (Key) then
            declare
               Timed : Build_Timing.Scope (Build_Timing.Source_Hash);
               pragma Unreferenced (Timed);
            begin
               if Kind = Tree then
                  Store.Put_Tree (Host_Path (Path), Identity);
               else
                  Store.Put_File (Host_Path (Path), Kind, Identity);
               end if;
            end;
            Snapshots.Insert (Key, Identity);
         end if;
         return Snapshots (Key);
      end Snapshot;

      --  The runtime's files and directories, as GNAT finds them, each at
      --  its path in the steps' layout and where it is on this host.
      Runtime_Inputs : Build_Store.Part_Vectors.Vector;
      Library_Directory : Unbounded_String;
      procedure Add_Search_Path (File : String; Library : Boolean) is
         Input_File : Ada.Text_IO.File_Type;
      begin
         Need_Relative (Runtime / File, "source");
         Runtime_Inputs.Append (Build_Store.Composite_Part'
           (To_Unbounded_String (Runtime / File), Regular_File, To_Unbounded_String (Host_Path (Runtime / File))));
         Build_Store.Note_Read (Source_Root / Runtime / File);
         Ada.Text_IO.Open (Input_File, Ada.Text_IO.In_File, Source_Root / Runtime / File);
         while not Ada.Text_IO.End_Of_File (Input_File) loop
            declare
               Line : constant String := Ada.Text_IO.Get_Line (Input_File);
            begin
               --  GNAT skips entries that name no directory; so do steps,
               --  which then see the same absence.
               if Line'Length > 0 and then Ada.Directories.Exists (Source_Root / Resolve (Runtime, Line)) then
                  declare
                     Path : constant String := Resolve (Runtime, Line);
                  begin
                     Need_Relative (Path, "source");
                     Runtime_Inputs.Append (Build_Store.Composite_Part'
                       (To_Unbounded_String (Path), Tree, To_Unbounded_String (Host_Path (Path))));
                     if Library and then Length (Library_Directory) = 0 then
                        Library_Directory := To_Unbounded_String (Path);
                     end if;
                  end;
               end if;
            end;
         end loop;
         Ada.Text_IO.Close (Input_File);
      end Add_Search_Path;

      --  The Ada sources directly in the program's directories: file name
      --  to directory, in search order (gprbuild refuses duplicate units).
      --  Data_Files records non-Ada files in the same directories so specs
      --  using GNAT's External_Initialization aspect find their resource.
      Sources : Identity_Names.Map;
      Data_Files : Identity_Names.Map;
      Search_Directories : String_Vectors.Vector;
      procedure Find_Sources (Source_Directory : String) is
         use Ada.Directories;
         Search : Search_Type;
         Item : Directory_Entry_Type;
      begin
         Need_Relative (Source_Directory, "source directory");
         --  A unit added to or removed from it changes the build.
         Build_Store.Note_Read (Host_Path (Source_Directory));
         Start_Search (Search, Host_Path (Source_Directory), "", [Ordinary_File => True, others => False]);
         while More_Entries (Search) loop
            Get_Next_Entry (Search, Item);
            if Ends_With (Simple_Name (Item), Spec_Suffix) or else Ends_With (Simple_Name (Item), Body_Suffix) then
               if not Sources.Contains (Simple_Name (Item)) then
                  Sources.Insert (Simple_Name (Item), Source_Directory);
               end if;
            elsif not Data_Files.Contains (Simple_Name (Item)) then
               Data_Files.Insert (Simple_Name (Item), Source_Directory);
            end if;
         end loop;
         End_Search (Search);
      end Find_Sources;

      procedure Record_Outcome (S : Step; Outcome : Build_Steps.Outcome; Start : Build_Timing.Totals) is
      begin
         Build_Timing.Count (if Outcome.Ran then Build_Timing.Steps_Ran else Build_Timing.Steps_Hit);
         Build_Timing.Report_Step
           (To_String (S.Label), Storehouse.Hex.Image (Outcome.Step_Identity) (1 .. Short_Identity),
            Outcome.Ran, Start);
         if Outcome.Ran then Result.Ran := Result.Ran + 1; else Result.Answered := Result.Answered + 1; end if;
         if Outcome.Not_Reproducible then
            Result.Not_Reproducible := Result.Not_Reproducible + 1;
            Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error,
              "ccl-build: warning: " & To_String (S.Label) & " gave different outputs than its recorded run");
         end if;
         Ada.Text_IO.Put_Line ((if Outcome.Ran then "ran  " else "hit  ") &
           Storehouse.Hex.Image (Outcome.Step_Identity) (1 .. Short_Identity) & "  " & To_String (S.Label));
         --  Each step as it finishes, also where standard output is not a
         --  terminal (a pipe, CuBit's outlet ring): progress, not a summary.
         Ada.Text_IO.Flush;
         for N in S.Outputs.First_Index .. S.Outputs.Last_Index loop
            Result.Products.Append
              (Product'(S.Outputs (N).Path,
                (if S.Outputs (N).Executable then Executable_File else Regular_File),
                Outcome.Outputs (N)));
         end loop;
      end Record_Outcome;

      procedure Run (S : Step; Outcome : out Build_Steps.Outcome) is
         Start : constant Build_Timing.Totals := Build_Timing.Now;
      begin
         Build_Steps.Run (Store, S, Outcome);
         Record_Outcome (S, Outcome, Start);
      end Run;

      function New_Step (Label : String; Working : String) return Step is
        ((Label => To_Unbounded_String (Label), Directory => To_Unbounded_String (Working), others => <>));

      function Tool (Path : String) return Build_Steps.Program is
        ((Kind => Toolchain_Program, Toolchain => Compiler, Path => To_Unbounded_String (Path), others => <>));

      --  -B: the linker and other binutils programs the driver runs.
      procedure Tools (S : in out Step) is
      begin
         S.Arguments.Append (Piece'(Kind => Tree_Path, Tree => Binutils, Prefix => To_Unbounded_String ("-B"),
                                    Path => To_Unbounded_String (Program_Directory), others => <>));
      end Tools;

      procedure Literal (S : in out Step; Text : String) is
      begin
         S.Arguments.Append (Build_Steps.Text (Text));
      end Literal;

      procedure Literals (S : in out Step; Texts : String_Vectors.Vector) is
      begin
         for T of Texts loop
            Literal (S, T);
         end loop;
      end Literals;

      procedure Piece_Of (S : in out Step; Kind : Piece_Kind; Index : Natural; Prefix : String := "") is
      begin
         S.Arguments.Append (Piece'(Kind => Kind, Index => Index, Prefix => To_Unbounded_String (Prefix), others => <>));
      end Piece_Of;

      --  A directory inside one of the runtime's trees (or one of them).
      function In_Runtime (Path : String) return Boolean is
      begin
         for I of Runtime_Inputs loop
            if I.Kind = Tree and then
              (Path = To_String (I.Path) or else Inside (Path, To_String (I.Path)))
            then
               return True;
            end if;
         end loop;
         return False;
      end In_Runtime;

      --  Where the runtime is: its files and trees, at their paths in the
      --  steps' layout, as one composite tree entry that steps read in
      --  place (PERF-010), never copied into their directories.
      Runtime_Layout : Digest := [others => 0];
      function In_Layout (Path : String) return Boolean is
        (Path = Runtime or else In_Runtime (Path)
         or else (for some I of Runtime_Inputs => To_String (I.Path) = Path));

      --  Path in the steps' layout: in the runtime's tree when it is the
      --  runtime's, otherwise in the step directory.
      procedure Path_Of (S : in out Step; Path : String; Prefix : String) is
      begin
         if In_Layout (Path) then
            S.Arguments.Append (Piece'(Kind => Tree_Path, Tree => Runtime_Layout, Path => To_Unbounded_String (Path),
                                 Prefix => To_Unbounded_String (Prefix), others => <>));
         else
            S.Arguments.Append (Piece'(Kind => Step_Path, Path => To_Unbounded_String (Path),
                                 Prefix => To_Unbounded_String (Prefix), others => <>));
         end if;
      end Path_Of;

      --  Reproducible objects: no command line, and neither the step
      --  directory nor the runtime's entry in the debug information, each
      --  mapped to "." so a runtime file is named as if in the step
      --  directory (the make side maps the checkout the same way:
      --  kernel/Makefile REPRODUCIBLE_ADA).
      procedure Reproducible (S : in out Step) is
      begin
         Literal (S, "-gno-record-gcc-switches");
         S.Arguments.Append (Piece'(Kind => Step_Root, Prefix => To_Unbounded_String ("-ffile-prefix-map="),
                              Suffix => To_Unbounded_String ("=."), others => <>));
         S.Arguments.Append (Piece'(Kind => Tree_Path, Tree => Runtime_Layout,
                              Prefix => To_Unbounded_String ("-ffile-prefix-map="),
                              Suffix => To_Unbounded_String ("=."), others => <>));
      end Reproducible;

      --  Outputs of earlier steps, by path.
      Produced : Identity_Maps.Map;
      procedure Remember (S : Step; Outcome : Build_Steps.Outcome) is
      begin
         for N in S.Outputs.First_Index .. S.Outputs.Last_Index loop
            Produced.Include (To_String (S.Outputs (N).Path), Outcome.Outputs (N));
         end loop;
      end Remember;
      function Use_Produced (S : in out Step; Path : String) return Input_Number is
        (Add_Input (S, Path, Regular_File, Produced (Path)));

      Toolchain_Tool : constant Build_Steps.Program :=
        Tool (Program_Directory / (Prefix & Compiler_Name));
      Units : Name_Sets.Set;           --  source files compiled
      Objects_In_Order : String_Vectors.Vector;
      ALIs : String_Vectors.Vector;
      Pending : String_Vectors.Vector;
      Main_Base : constant String := Base (To_String (Program.Main));
      Binder_Base : constant String := Binder_Prefix & Main_Base;
      --  Units written by steps or by this build, not found in a source
      --  directory: the startup bindings and the Embedded package.
      Generated_Units : String_Vectors.Vector;
      --  Each blob's object, linked into the program.
      Blob_Objects : String_Vectors.Vector;

      procedure Log (Ran : Boolean; Identity : Digest; Label : String) is
      begin
         if Ran then Result.Ran := Result.Ran + 1; else Result.Answered := Result.Answered + 1; end if;
         Ada.Text_IO.Put_Line ((if Ran then "ran  " else "hit  ") &
           Storehouse.Hex.Image (Identity) (1 .. Short_Identity) & "  " & Label);
         Ada.Text_IO.Flush;
      end Log;

      --  A blob's bytes in the store, checked against its pinned digest.
      function Blob_Bytes (B : Blob) return Digest is
         Name : constant String := To_String (B.Name);
         Location : constant String := To_String (B.Location);
         Identity : Digest;
         procedure Mismatch (Actual : Digest) is
         begin
            raise Step_Error with "blob """ & Name & """ (" & Location & "): SHA-256 is " &
              Storehouse.Hex.Image (Actual) & ", its declaration pins " & Storehouse.Hex.Image (B.SHA256);
         end Mismatch;
      begin
         case B.Origin is
            when Vendored =>
               Identity := Snapshot (Location, Regular_File);
               if Identity /= B.SHA256 then
                  Mismatch (Identity);
               end if;
            when Fetch =>
               if Store.Contains (Regular_File, B.SHA256) then
                  Log (False, B.SHA256, "fetch " & Name);
                  return B.SHA256;
               end if;
               declare
                  Work : constant String := Store.New_Work;
                  File : constant String := Work / Blob_Input;
               begin
                  Download (Location, File, Work);
                  Identity := Build_Store.Hash_File (File);
                  if Identity /= B.SHA256 then
                     Build_Store.Remove (Work);
                     Mismatch (Identity);
                  end if;
                  Store.Put_File (File, Regular_File, Identity);
                  Build_Store.Remove (Work);
                  Log (True, Identity, "fetch " & Name);
               end;
         end case;
         return Identity;
      end Blob_Bytes;

      --  The Embedded package: per blob, its exact length and its bytes.
      procedure Write_Embedded (Lengths : String_Vectors.Vector) is
         use Ada.Text_IO;
         Work : constant String := Store.New_Work;
         Spec : constant String := Work / Embedded_Spec;
         File : File_Type;
         Identity : Digest;
      begin
         Create (File, Out_File, Spec);
         Put_Line (File, "--  Generated by ccl-build from " & Directory / Component_File & "'s embedded");
         Put_Line (File, "--  blobs (docs/device-matching.md, ""Firmware""). Do not edit.");
         Put_Line (File, "pragma Ada_2022;");
         Put_Line (File, "with Interfaces;");
         Put_Line (File, "package Embedded with Preelaborate is");
         for I in Program.Blobs.First_Index .. Program.Blobs.Last_Index loop
            declare
               B : constant Blob := Program.Blobs (I);
               Ident : constant String := Ada_Name (To_String (B.Name));
            begin
               New_Line (File);
               Put_Line (File, "   --  " & To_String (B.Location));
               Put_Line (File, "   --  SHA-256 " & Storehouse.Hex.Image (B.SHA256));
               Put_Line (File, "   " & Ident & "_Bytes : constant := " & Lengths (I) & ";");
               Put_Line (File, "   type " & Ident & "_Data is array (1 .. " & Ident &
                         "_Bytes) of Interfaces.Unsigned_8;");
               Put_Line (File, "   " & Ident & " : constant " & Ident & "_Data");
               Put_Line (File, "     with Import, Convention => C, External_Name => """ &
                         Symbol_Name (To_String (B.Name)) & Start_Suffix & """;");
            end;
         end loop;
         Put_Line (File, "end Embedded;");
         Close (File);
         Store.Put_File (Spec, Regular_File, Identity);
         Build_Store.Remove (Work);
         Produced.Include (Generated / Embedded_Spec, Identity);
         Generated_Units.Append (Embedded_Spec);
         Result.Products.Append (Product'(To_Unbounded_String (Generated / Embedded_Spec), Regular_File, Identity));
      end Write_Embedded;
   begin
      Result := (others => <>);
      if not Storehouse.Paths.Is_Relative (Build_Dir)
        or else Ada.Strings.Fixed.Index (Build_Dir, "/") /= 0
      then
         raise Step_Error with "build-dir """ & Build_Dir & """ is not a single relative directory name";
      end if;
      --  Fetched trees first: their files are sources like the tree's.
      for T of Program.Trees loop
         declare
            Ran : Boolean;
         begin
            Fetch_Tree (Store, T, Ran);
            Log (Ran, T.Tree, "fetch " & To_String (T.Name));
         end;
      end loop;
      Need_Relative (Directory, "directory");
      Need_Relative (Runtime, "runtime");
      Add_Search_Path (Source_Path_File, Library => False);
      Add_Search_Path (Object_Path_File, Library => True);
      if Length (Library_Directory) = 0 then
         raise Step_Error with Runtime / Object_Path_File & " names no library directory";
      end if;
      --  The runtime, snapshot as one tree that steps read in place.
      declare
         Timed : Build_Timing.Scope (Build_Timing.Source_Hash);
         pragma Unreferenced (Timed);
      begin
         Store.Put_Composite (Runtime_Inputs, Runtime_Layout);
      exception
         when E : Build_Store.Store_Error =>
            raise Step_Error with "the runtime " & Runtime & ": " & Ada.Exceptions.Exception_Message (E);
      end;
      for A of Program.Archives loop
         Need_Relative (A, "archive");
         Archives.Append (A);
      end loop;
      Find_Sources (Directory);
      for D of Program.Sources loop
         Find_Sources (D);
         Search_Directories.Append (D);
      end loop;
      Search_Directories.Append (Generated);

      --  0. Embedded blobs: their checked bytes, one object each, the
      --  Embedded package naming them, and their licences.
      if not Program.Blobs.Is_Empty then
         declare
            Lengths : String_Vectors.Vector;
            Empty : Digest;
         begin
            declare
               Work : constant String := Store.New_Work;
               File : Ada.Text_IO.File_Type;
            begin
               Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Work / Stack_Note);
               Ada.Text_IO.Close (File);
               Store.Put_File (Work / Stack_Note, Regular_File, Empty);
               Build_Store.Remove (Work);
            end;
            for B of Program.Blobs loop
               declare
                  Name : constant String := To_String (B.Name);
                  Bytes : constant Digest := Blob_Bytes (B);
                  Working : constant String := Objects / Embedded_Directory / Name;
                  S : Step := New_Step ("embed " & Name, Working);
                  Blob_File : constant Input_Number := Add_Input (S, Working / Blob_Input, Regular_File, Bytes);
                  Note : constant Input_Number := Add_Input (S, Working / Stack_Note, Regular_File, Empty);
                  Object_Path : constant String := Objects / Embedded_Directory / (Name & Object_Suffix);
                  Object : constant Output_Number := Add_Output (S, Object_Path);
                  Symbol : constant String := Symbol_Name (Name);
                  Outcome : Build_Steps.Outcome;
                  Licence : constant String := To_String (B.Licence);
               begin
                  S.Tool := (Kind => Toolchain_Program, Toolchain => Binutils,
                             Path => To_Unbounded_String
                               (Program_Directory / (To_String (Profile.Binutils.Prefix) & Objcopy_Name)),
                             others => <>);
                  Literal (S, "-I");
                  Literal (S, "binary");
                  Literal (S, "-O");
                  Literal (S, (if Is_AArch64 then "elf64-littleaarch64" else "elf64-x86-64"));
                  Literal (S, "-B");
                  Literal (S, (if Is_AArch64 then "aarch64" else "i386:x86-64"));
                  Literal (S, "--rename-section");
                  Literal (S, ".data=.rodata,alloc,load,readonly,data,contents");
                  for Suffix of Blob_Symbol_Suffixes loop
                     Literal (S, "--redefine-sym");
                     Literal (S, Blob_Symbol_Prefix & Suffix.all & "=" & Symbol & Suffix.all);
                  end loop;
                  Literal (S, "--add-section");
                  Piece_Of (S, Local_Input, Note, Prefix => Stack_Note_Section);
                  Piece_Of (S, Local_Input, Blob_File);
                  Piece_Of (S, Output_Path, Object);
                  Run (S, Outcome);
                  Remember (S, Outcome);
                  Blob_Objects.Append (Object_Path);
                  Lengths.Append (Ada.Strings.Fixed.Trim
                    (Ada.Directories.File_Size'Image
                       (Ada.Directories.Size (Store.Path_Of (Regular_File, Bytes))), Ada.Strings.Left));
                  Result.Products.Append
                    (Product'(To_Unbounded_String (Objects / Licence_Directory / Ada.Directories.Simple_Name (Licence)),
                              Regular_File, Snapshot (Licence, Regular_File)));
                  Result.Deliverables.Append (Result.Products.Last_Element);
               end;
            end loop;
            Write_Embedded (Lengths);
         end;
      end if;

      --  1 and 2. The manifest's ELF section assembly and startup bindings,
      --  and its object; none for a program without a manifest.
      if Program.Manifest_Catalog /= No_Manifest then
         --  1. The manifest: ELF section assembly and the startup bindings.
         declare
            Manifest_Source : constant String := Directory / Manifest_File;
            S : Step := New_Step ("manifest " & Manifest_Source, Objects);
            Tool_Path : constant String := To_String (Profile.Manifest_Tool.Path);
            --  The source tree's tool is the step's first input (Linux);
            --  an installed one is no input.
            Tool_Input : constant Natural :=
              (case Profile.Manifest_Tool.Kind is
                  when Build_Declarations.Checkout =>
                     Add_Input (S, Tool_Path, Executable_File, Snapshot (Tool_Path, Executable_File)),
                  when Build_Declarations.Installed => 0);
            Catalog_File : constant String := To_String (Profile.Catalogs (Program.Manifest_Catalog));
            Catalog : constant Input_Number := Add_Input
              (S, Catalog_File, Regular_File, Snapshot (Catalog_File, Regular_File));
            Schema : constant Input_Number := Add_Input
              (S, To_String (Profile.Manifest_Schema), Regular_File,
               Snapshot (To_String (Profile.Manifest_Schema), Regular_File));
            --  The setting catalog ccl-manifest reads beside the schema
            --  (CAP-003): its own schema and the settings/ directory.
            Interfaces_Directory : constant String :=
              Ada.Directories.Containing_Directory (To_String (Profile.Manifest_Schema));
            Catalog_Schema_File : constant String := Interfaces_Directory / "setting-catalog.ccl";
            Settings_Directory : constant String := Interfaces_Directory / "settings";
            Catalog_Schema : constant Input_Number := Add_Input
              (S, Catalog_Schema_File, Regular_File, Snapshot (Catalog_Schema_File, Regular_File));
            Settings : constant Input_Number := Add_Input
              (S, Settings_Directory, Tree, Snapshot (Settings_Directory, Tree));
            pragma Unreferenced (Catalog_Schema, Settings);
            Source : constant Input_Number := Add_Input
              (S, Manifest_Source, Regular_File, Snapshot (Manifest_Source, Regular_File));
            Assembly : constant Output_Number := Add_Output (S, Objects / Manifest_Assembly);
            Startup : constant Output_Number := Add_Output (S, Generated / Startup_Spec);
            Outcome : Build_Steps.Outcome;
         begin
            --  The tool: the source tree's build, as an input (Linux), or
            --  the one installed on this host, run where it is and named
            --  by its contents (CuBit: build-params.ccl).
            case Profile.Manifest_Tool.Kind is
               when Build_Declarations.Checkout =>
                  S.Tool := (Kind => Input_Program, Index => Tool_Input, others => <>);
               when Build_Declarations.Installed =>
                  if not Ada.Directories.Exists (Tool_Path) then
                     raise Step_Error with "the manifest tool " & Tool_Path &
                       " is not installed (build-params.ccl names it for this host)";
                  end if;
                  declare
                     Timed : Build_Timing.Scope (Build_Timing.Source_Hash);
                     pragma Unreferenced (Timed);
                  begin
                     S.Tool := (Kind => Installed_Program, Path => Profile.Manifest_Tool.Path,
                                Contents => Build_Store.Hash_File (Tool_Path), others => <>);
                  end;
            end case;
            Piece_Of (S, Input_Path, Catalog);
            Piece_Of (S, Input_Path, Source);
            Literal (S, "--startup-output");
            Piece_Of (S, Output_Path, Startup);
            Literal (S, "--schema");
            Piece_Of (S, Input_Path, Schema);
            --  Named, not captured from standard output: on CuBit no
            --  descriptor crosses processes (Build_Platform.Run).
            Literal (S, "--output");
            Piece_Of (S, Output_Path, Assembly);
            --  ccl-manifest writes the body beside the spec, and the
            --  parameters binding beside both.
            Declare_Output (S, Generated / Startup_Body);
            Declare_Output (S, Generated / Parameters_Spec);
            Declare_Output (S, Generated / Parameters_Body);
            Declare_Output (S, Generated / Process_Result_Spec);
            Declare_Output (S, Generated / Process_Result_Body);
            Run (S, Outcome);
            Remember (S, Outcome);
         end;

         --  2. The manifest object.
         declare
            S : Step := New_Step ("assemble " & Objects / Manifest_Assembly, Objects);
            Assembly : constant Input_Number := Use_Produced (S, Objects / Manifest_Assembly);
            Object : constant Output_Number := Add_Output (S, Objects / Manifest_Object_Name);
            Outcome : Build_Steps.Outcome;
         begin
            S.Tool := Toolchain_Tool;
            Tools (S);
            Literal (S, "-c");
            Piece_Of (S, Local_Input, Assembly);
            Literal (S, "-o");
            Piece_Of (S, Local_Output, Object);
            Run (S, Outcome);
            Remember (S, Outcome);
         end;
         Generated_Units.Append (Startup_Spec);
         Generated_Units.Append (Startup_Body);
         Generated_Units.Append (Parameters_Spec);
         Generated_Units.Append (Parameters_Body);
         Generated_Units.Append (Process_Result_Spec);
         Generated_Units.Append (Process_Result_Body);
      end if;

      --  3. One compile per unit, from main through the .ali "W" lines,
      --  running up to Jobs independent compilations in parallel.
      --  Each compile step declares only its own body, all .ads specs, and
      --  other .adb bodies that GNAT may read across units (generic bodies,
      --  inlined bodies, or separate subunits), so editing an unrelated .adb
      --  does not invalidate cached objects for unchanged units.
      declare
         function Is_Ident_Char (C : Character) return Boolean is
           (C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_');

         --  True when an Ada spec declares a generic unit or marks anything
         --  Inline / Inline_Always (so GNAT may read its .adb when compiling
         --  other units). Ignores line comments.
         function Spec_Exposes_Body (File_Path : String) return Boolean is
            F : Ada.Text_IO.File_Type;
            Found : Boolean := False;
         begin
            Ada.Text_IO.Open (F, Ada.Text_IO.In_File, File_Path);
            while not Ada.Text_IO.End_Of_File (F) and then not Found loop
               declare
                  Raw : constant String := Ada.Text_IO.Get_Line (F);
                  Last : Natural := Raw'Last;
                  In_String : Boolean := False;
                  I : Positive := Raw'First;
               begin
                  --  Trim Ada "--" comment (outside string literals).
                  for K in Raw'Range loop
                     if Raw (K) = '"' then
                        In_String := not In_String;
                     elsif not In_String and then Raw (K) = '-' and then K < Raw'Last and then Raw (K + 1) = '-' then
                        Last := K - 1;
                        exit;
                     end if;
                  end loop;
                  while I <= Last loop
                     if Is_Ident_Char (Raw (I)) then
                        declare
                           Start_Idx : constant Positive := I;
                        begin
                           while I <= Last and then Is_Ident_Char (Raw (I)) loop
                              I := I + 1;
                           end loop;
                           declare
                              Tok : constant String :=
                                Ada.Characters.Handling.To_Lower (Raw (Start_Idx .. I - 1));
                           begin
                              if Tok = "generic" or else Tok = "inline" or else Tok = "inline_always" then
                                 Found := True;
                                 exit;
                              end if;
                           end;
                        end;
                     else
                        I := I + 1;
                     end if;
                  end loop;
               end;
            end loop;
            Ada.Text_IO.Close (F);
            return Found;
         exception
            when others =>
               if Ada.Text_IO.Is_Open (F) then
                  Ada.Text_IO.Close (F);
               end if;
               return True;   --  fail safe: include the body if the spec cannot be scanned
         end Spec_Exposes_Body;

         Shared_Bodies : Name_Sets.Set;
         External_Files : Name_Sets.Set;
         Main_File : constant String := To_String (Program.Main);

         --  Record any resource file named by GNAT's External_Initialization
         --  aspect in a unit (ignoring Ada line comments).
         procedure Scan_External_Init (File_Path : String; Into : in out Name_Sets.Set) is
            F : Ada.Text_IO.File_Type;
            Expect_Path : Boolean := False;
         begin
            Ada.Text_IO.Open (F, Ada.Text_IO.In_File, File_Path);
            while not Ada.Text_IO.End_Of_File (F) loop
               declare
                  Raw : constant String := Ada.Text_IO.Get_Line (F);
                  Last : Natural := Raw'Last;
                  In_String : Boolean := False;
                  I : Positive := Raw'First;
               begin
                  for K in Raw'Range loop
                     if Raw (K) = '"' then
                        In_String := not In_String;
                     elsif not In_String and then Raw (K) = '-' and then K < Raw'Last and then Raw (K + 1) = '-' then
                        Last := K - 1;
                        exit;
                     end if;
                  end loop;
                  while I <= Last loop
                     if Raw (I) = '"' then
                        declare
                           Start_Idx : constant Positive := I + 1;
                        begin
                           I := I + 1;
                           while I <= Last and then Raw (I) /= '"' loop
                              I := I + 1;
                           end loop;
                           if Expect_Path and then I <= Last and then I > Start_Idx then
                              Into.Include (Ada.Directories.Simple_Name (Raw (Start_Idx .. I - 1)));
                              Expect_Path := False;
                           end if;
                           if I <= Last then I := I + 1; end if;
                        end;
                     elsif Is_Ident_Char (Raw (I)) then
                        declare
                           Start_Idx : constant Positive := I;
                        begin
                           while I <= Last and then Is_Ident_Char (Raw (I)) loop
                              I := I + 1;
                           end loop;
                           if Ada.Characters.Handling.To_Lower (Raw (Start_Idx .. I - 1)) =
                             "external_initialization"
                           then
                              Expect_Path := True;
                           end if;
                        end;
                     else
                        I := I + 1;
                     end if;
                  end loop;
               end;
            end loop;
            Ada.Text_IO.Close (F);
         exception
            when others =>
               if Ada.Text_IO.Is_Open (F) then
                  Ada.Text_IO.Close (F);
               end if;
         end Scan_External_Init;

         type Active_Slot is record
            In_Use  : Boolean := False;
            File    : Unbounded_String;
            Running : Build_Steps.Running_Step;
            Started : Build_Timing.Totals;
         end record;
         Max_Jobs : constant Positive := Positive'Min (Jobs, 32);
         Slots : array (1 .. Max_Jobs) of Active_Slot;
         Active_Count : Natural := 0;

         procedure Scan_ALI_Withs (File : String) is
            ALI_File : Ada.Text_IO.File_Type;
         begin
            Ada.Text_IO.Open (ALI_File, Ada.Text_IO.In_File,
              Store.Path_Of (Regular_File, Produced (Objects / (Base (File) & ALI_Suffix))));
            while not Ada.Text_IO.End_Of_File (ALI_File) loop
               declare
                  Line : constant String := Ada.Text_IO.Get_Line (ALI_File);
                  Fields : String_Vectors.Vector;
                  First : Natural := 0;
               begin
                  if Line'Length > With_Line'Length
                    and then Line (Line'First .. Line'First + With_Line'Length - 1) = With_Line
                  then
                     for I in Line'Range loop
                        if Line (I) in ' ' | ASCII.HT then
                           if First /= 0 then Fields.Append (Line (First .. I - 1)); First := 0; end if;
                        elsif First = 0 then
                           First := I;
                        end if;
                     end loop;
                     if First /= 0 then Fields.Append (Line (First .. Line'Last)); end if;
                     if Natural (Fields.Length) >= 3 then
                        declare
                           Withed : constant String := Base (Fields (3));
                           Unit_File : constant String :=
                             (if Sources.Contains (Withed & Body_Suffix) then Withed & Body_Suffix
                              elsif Withed & Spec_Suffix = Startup_Spec
                                and then Program.Manifest_Catalog /= No_Manifest
                              then Startup_Body
                              elsif Withed & Spec_Suffix = Parameters_Spec
                                and then Program.Manifest_Catalog /= No_Manifest
                              then Parameters_Body
                              elsif Withed & Spec_Suffix = Process_Result_Spec
                                and then Program.Manifest_Catalog /= No_Manifest
                              then Process_Result_Body
                              else Withed & Spec_Suffix);
                        begin
                           if (Sources.Contains (Unit_File) or else Generated_Units.Contains (Unit_File))
                             and then not Units.Contains (Unit_File)
                           then
                              Units.Insert (Unit_File);
                              Pending.Append (Unit_File);
                           end if;
                        end;
                     end if;
                  end if;
               end;
            end loop;
            Ada.Text_IO.Close (ALI_File);
         end Scan_ALI_Withs;

         function Make_Compile_Step (File : String) return Step is
            In_Generated : constant Boolean := not Sources.Contains (File);
            Unit_Directory : constant String := (if In_Generated then Generated else Sources (File));
            S : Step := New_Step ("compile " & File, Objects);
            Unit_Source : Input_Number := 1;
         begin
            for Position in Sources.Iterate loop
               declare
                  Name : constant String := Identity_Names.Key (Position);
                  Path : constant String := Identity_Names.Element (Position) / Name;
               begin
                  if not In_Runtime (Identity_Names.Element (Position)) then
                     if Name = File
                       or else Ends_With (Name, Spec_Suffix)
                       or else Shared_Bodies.Contains (Name)
                     then
                        declare
                           Index : constant Input_Number :=
                             Add_Input (S, Path, Regular_File, Snapshot (Path, Regular_File));
                        begin
                           if Name = File then Unit_Source := Index; end if;
                        end;
                     end if;
                  end if;
               end;
            end loop;
            for G of Generated_Units loop
               if (In_Generated and then G = File)
                 or else Ends_With (G, Spec_Suffix)
                 or else Shared_Bodies.Contains (G)
               then
                  declare
                     Index : constant Input_Number := Use_Produced (S, Generated / G);
                  begin
                     if In_Generated and then G = File then
                        Unit_Source := Index;
                     end if;
                  end;
               end if;
            end loop;
            declare
               Unit_External : Name_Sets.Set := External_Files;
            begin
               if not In_Generated and then not In_Runtime (Unit_Directory)
                 and then Ends_With (File, Body_Suffix)
               then
                  Scan_External_Init (Host_Path (Unit_Directory / File), Unit_External);
               end if;
               for Ext_Name of Unit_External loop
                  if Data_Files.Contains (Ext_Name) then
                     declare
                        Path : constant String := Data_Files (Ext_Name) / Ext_Name;
                        Ignored : constant Input_Number :=
                          Add_Input (S, Path, Regular_File, Snapshot (Path, Regular_File));
                        pragma Unreferenced (Ignored);
                     begin
                        null;
                     end;
                  end if;
               end loop;
            end;
            Declare_Output (S, Objects / (Base (File) & Object_Suffix));
            Declare_Output (S, Objects / (Base (File) & ALI_Suffix));
            Declare_Output (S, Objects / (Base (File) & Stack_Usage_Suffix));
            S.Tool := Toolchain_Tool;
            Literal (S, "-c");
            Literal (S, "-x");
            Literal (S, "ada");
            Literal (S, "-gnatA");
            Tools (S);
            Path_Of (S, Runtime, "--RTS=");
            Reproducible (S);
            Literals (S, Switches_For (File, Unit_Directory));
            --  The unit's own directory is searched first, then these.
            for D of Search_Directories loop
               if D /= Unit_Directory then
                  Path_Of (S, D, "-I");
               end if;
            end loop;
            if Unit_Directory /= Directory then
               Path_Of (S, Directory, "-I");
            end if;
            if not In_Generated and then In_Runtime (Unit_Directory) then
               --  A program unit whose directory the runtime also searches
               --  (shared/boot): already placed by the runtime's tree.
               Path_Of (S, Unit_Directory / File, "");
            else
               Piece_Of (S, Input_Path, Unit_Source);
            end if;
            return S;
         end Make_Compile_Step;

         procedure Drain_Active is
            use type Build_Platform.Child_Process;
            Done_Child : Build_Platform.Child_Process;
            Ignored_Status : Integer;
         begin
            while Active_Count > 0 loop
               begin
                  Build_Platform.Wait_Any (Done_Child, Ignored_Status);
               exception
                  when others =>
                     for K in Slots'Range loop
                        if Slots (K).In_Use then
                           Build_Steps.Release_Aborted (Store, Slots (K).Running, Keep => False);
                           Slots (K).In_Use := False;
                        end if;
                     end loop;
                     Active_Count := 0;
                     return;
               end;
               for K in Slots'Range loop
                  if Slots (K).In_Use and then Slots (K).Running.Child = Done_Child then
                     Build_Steps.Release_Aborted (Store, Slots (K).Running, Keep => False);
                     Slots (K).In_Use := False;
                     Active_Count := Active_Count - 1;
                     exit;
                  end if;
               end loop;
            end loop;
         end Drain_Active;
      begin
         --  Identify which .adb bodies in Sources/Generated_Units may be read
         --  when compiling other units (generic bodies, inlined bodies, or
         --  separate subunits with no companion .ads).
         for Position in Sources.Iterate loop
            declare
               Name : constant String := Identity_Names.Key (Position);
            begin
               if not In_Runtime (Identity_Names.Element (Position)) then
                  if Ends_With (Name, Spec_Suffix) then
                     Scan_External_Init (Host_Path (Identity_Names.Element (Position) / Name), External_Files);
                  elsif Ends_With (Name, Body_Suffix) and then Name /= Main_File then
                     declare
                        Spec : constant String := Base (Name) & Spec_Suffix;
                     begin
                        if not Sources.Contains (Spec) then
                           --  No companion .ads: could be a separate subunit.
                           Shared_Bodies.Include (Name);
                        elsif Spec_Exposes_Body (Host_Path (Sources (Spec) / Spec)) then
                           Shared_Bodies.Include (Name);
                        end if;
                     end;
                  end if;
               end if;
            end;
         end loop;
         for G of Generated_Units loop
            if Ends_With (G, Body_Suffix) then
               declare
                  Spec : constant String := Base (G) & Spec_Suffix;
               begin
                  if not Generated_Units.Contains (Spec) then
                     Shared_Bodies.Include (G);
                  elsif Spec_Exposes_Body (Store.Path_Of (Regular_File, Produced (Generated / Spec))) then
                     Shared_Bodies.Include (G);
                  end if;
               end;
            end if;
         end loop;

         Pending.Append (Main_File);
         Units.Insert (Main_File);
         begin
            while not Pending.Is_Empty or else Active_Count > 0 loop
               while Active_Count < Max_Jobs and then not Pending.Is_Empty loop
                  declare
                     File : constant String := Pending.First_Element;
                     S : constant Step := Make_Compile_Step (File);
                     Start_Time : constant Build_Timing.Totals := Build_Timing.Now;
                     Cached : Boolean;
                     Outcome : Build_Steps.Outcome;
                     Running : Build_Steps.Running_Step;
                  begin
                     Pending.Delete_First;
                     if Max_Jobs = 1 then
                        Build_Steps.Run (Store, S, Outcome);
                        Record_Outcome (S, Outcome, Start_Time);
                        Remember (S, Outcome);
                        Scan_ALI_Withs (File);
                     else
                        Build_Steps.Start (Store, S, Cached, Outcome, Running);
                        if Cached then
                           Record_Outcome (S, Outcome, Start_Time);
                           Remember (S, Outcome);
                           Scan_ALI_Withs (File);
                        else
                           for K in Slots'Range loop
                              if not Slots (K).In_Use then
                                 Slots (K) :=
                                   (In_Use => True, File => To_Unbounded_String (File),
                                    Running => Running, Started => Start_Time);
                                 Active_Count := Active_Count + 1;
                                 exit;
                              end if;
                           end loop;
                        end if;
                     end if;
                  end;
               end loop;

               if Active_Count > 0 then
                  declare
                     use type Build_Platform.Child_Process;
                     Done_Child : Build_Platform.Child_Process;
                     Exit_Status : Integer;
                     Matched : Natural := 0;
                     Outcome : Build_Steps.Outcome;
                  begin
                     Build_Platform.Wait_Any (Done_Child, Exit_Status);
                     for K in Slots'Range loop
                        if Slots (K).In_Use and then Slots (K).Running.Child = Done_Child then
                           Matched := K;
                           exit;
                        end if;
                     end loop;
                     if Matched = 0 then
                        raise Step_Error with "unexpected child exited during parallel compile";
                     end if;
                     declare
                        File : constant String := To_String (Slots (Matched).File);
                        Step_Info : constant Step := Slots (Matched).Running.The_Step;
                        Start_Time : constant Build_Timing.Totals := Slots (Matched).Started;
                     begin
                        Slots (Matched).In_Use := False;
                        Active_Count := Active_Count - 1;
                        Build_Steps.Finish (Store, Slots (Matched).Running, Exit_Status, Outcome);
                        Record_Outcome (Step_Info, Outcome, Start_Time);
                        Remember (Step_Info, Outcome);
                        Scan_ALI_Withs (File);
                     end;
                  end;
               end if;
            end loop;
         exception
            when others =>
               Drain_Active;
               raise;
         end;

         --  Deterministic object and ALI ordering (main unit first, then
         --  alphabetical) so bind/link step identities are independent of -j.
         Objects_In_Order.Append (Objects / (Base (Main_File) & Object_Suffix));
         ALIs.Append (Objects / (Base (Main_File) & ALI_Suffix));
         for U of Units loop
            if U /= Main_File then
               Objects_In_Order.Append (Objects / (Base (U) & Object_Suffix));
               ALIs.Append (Objects / (Base (U) & ALI_Suffix));
            end if;
         end loop;
      end;

      --  4. gnatbind -x on the main unit's library information.
      declare
         S : Step := New_Step ("bind " & To_String (Program.Main), Objects);
         Main_ALI : Input_Number := 1;
         Binder_Body : constant Output_Number := Add_Output (S, Objects / (Binder_Base & Body_Suffix));
         Outcome : Build_Steps.Outcome;
      begin
         Declare_Output (S, Objects / (Binder_Base & Spec_Suffix));
         for A of ALIs loop
            declare
               Index : constant Input_Number := Use_Produced (S, A);
            begin
               if A = Objects / (Main_Base & ALI_Suffix) then Main_ALI := Index; end if;
            end;
         end loop;
         --  gnatbind lists only the objects it finds beside their .ali.
         for O of Objects_In_Order loop
            Declare_Input (S, O, Regular_File, Produced (O));
         end loop;
         S.Tool := Tool (Program_Directory / (Prefix & Binder_Name));
         Literal (S, "-o");
         Piece_Of (S, Local_Output, Binder_Body);
         Piece_Of (S, Input_Path, Main_ALI);
         Path_Of (S, Runtime, "--RTS=");
         Literals (S, Program.Binder);
         Literal (S, "-x");
         --  gprbuild also names the object directory in gnatbind's object
         --  search path; the binder unit lists it again (a comment line,
         --  but it moves the line numbers in b__main.o's debug lines).
         Path_Of (S, Objects, "-aO");
         --  Each library archive's directory, in the order gprbuild names
         --  the projects that provide them (they are listed in b__main.adb).
         for A of Archives loop
            Declare_Input (S, A, Regular_File, Snapshot (A, Regular_File));
            Path_Of (S, Ada.Directories.Containing_Directory (A), "-aO");
         end loop;
         Run (S, Outcome);
         Remember (S, Outcome);
      end;

      --  5. The binder unit.
      declare
         S : Step := New_Step ("compile " & Binder_Base & Body_Suffix, Objects);
         Binder_Body : constant Input_Number := Use_Produced (S, Objects / (Binder_Base & Body_Suffix));
         Object : constant Output_Number := Add_Output (S, Objects / (Binder_Base & Object_Suffix));
         Outcome : Build_Steps.Outcome;
      begin
         Declare_Input (S, Objects / (Binder_Base & Spec_Suffix), Regular_File,
                        Produced (Objects / (Binder_Base & Spec_Suffix)));
         S.Tool := Toolchain_Tool;
         Literal (S, "-c");
         Literal (S, "-x");
         Literal (S, "ada");
         Literal (S, "-gnatA");
         Tools (S);
         Path_Of (S, Runtime, "--RTS=");
         Reproducible (S);
         Literal (S, "-c");
         Literal (S, "-gnatA");
         Literal (S, "-gnatWb");
         Literal (S, "-gnatiw");
         Literal (S, "-gnatws");
         Literals (S, Program.Binder_Unit);
         Piece_Of (S, Local_Input, Binder_Body);
         Literal (S, "-o");
         Piece_Of (S, Local_Output, Object);
         Run (S, Outcome);
         Remember (S, Outcome);
      end;

      --  6. The link: main's object, the binder's, the other units', then
      --  the declared arguments.
      declare
         S : Step := New_Step ("link " & Objects / To_String (Program.Executable), Objects);
         Executable : constant Output_Number :=
           Add_Output (S, Objects / To_String (Program.Executable), Executable => True);
         Outcome : Build_Steps.Outcome;
         Ordered : String_Vectors.Vector;
      begin
         --  main's object and the binder's first, then the others in the
         --  order gnatbind lists them (as gprbuild links).
         Ordered.Append (Objects_In_Order.First_Element);
         Ordered.Append (Objects / (Binder_Base & Object_Suffix));
         declare
            Listing : Ada.Text_IO.File_Type;
            Inside : Boolean := False;
         begin
            Ada.Text_IO.Open (Listing, Ada.Text_IO.In_File,
              Store.Path_Of (Regular_File, Produced (Objects / (Binder_Base & Body_Suffix))));
            while not Ada.Text_IO.End_Of_File (Listing) loop
               declare
                  Line : constant String := Ada.Strings.Fixed.Trim (Ada.Text_IO.Get_Line (Listing), Ada.Strings.Both);
               begin
                  if Line = Object_List_First then
                     Inside := True;
                  elsif Line = Object_List_Last then
                     Inside := False;
                  elsif Inside and then Ends_With (Line, Object_Suffix)
                    and then Line'Length > Object_List_Item'Length
                    and then Line (Line'First .. Line'First + Object_List_Item'Length - 1) = Object_List_Item
                  then
                     declare
                        Name : constant String := Ada.Directories.Simple_Name (Line (Line'First + Object_List_Item'Length .. Line'Last));
                     begin
                        if Objects / Name /= Objects_In_Order.First_Element
                          and then Objects_In_Order.Contains (Objects / Name)
                        then
                           Ordered.Append (Objects / Name);
                        end if;
                     end;
                  end if;
               end;
            end loop;
            Ada.Text_IO.Close (Listing);
         end;
         if Natural (Ordered.Length) /= Natural (Objects_In_Order.Length) + 1 then
            raise Step_Error with "gnatbind's object list does not name every compiled unit";
         end if;
         for O of Ordered loop
            Piece_Of (S, Local_Input, Use_Produced (S, O));
         end loop;
         --  The blobs' objects, then library archives, as gprbuild links them.
         for O of Blob_Objects loop
            Piece_Of (S, Local_Input, Use_Produced (S, O));
         end loop;
         for A of Archives loop
            Piece_Of (S, Input_Path, Add_Input (S, A, Regular_File, Snapshot (A, Regular_File)));
         end loop;
         for A of Program.Linker loop
            case A.Kind is
               when Text => Literal (S, To_String (A.Value));
               when File =>
                  Piece_Of (S, Input_Path, Add_Input
                    (S, To_String (A.Value), Regular_File, Snapshot (To_String (A.Value), Regular_File)));
               when Manifest_Object =>
                  --  Build_Declarations leaves it out for programs without one.
                  Piece_Of (S, Local_Input, Use_Produced (S, Objects / Manifest_Object_Name));
            end case;
         end loop;
         --  What gnat-15.cgpr's linker always adds.
         for A of Archives loop
            Path_Of (S, Ada.Directories.Containing_Directory (A), "-L");
         end loop;
         Path_Of (S, To_String (Library_Directory), "-L");
         Tools (S);
         Literal (S, Build_Id_Switch);
         S.Tool := Toolchain_Tool;
         Literal (S, "-o");
         Piece_Of (S, Local_Output, Executable);
         Run (S, Outcome);
         Remember (S, Outcome);
         Result.Deliverables.Append
           (Product'(S.Outputs (Executable).Path, Executable_File, Outcome.Outputs (Executable)));
      end;
   end Build;

end Build_Ada_Programs;
