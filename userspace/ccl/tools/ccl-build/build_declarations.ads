with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;
with Storehouse;

--  build-params.ccl, build-catalog.ccl and a component's component.ccl,
--  checked by the CCL type checker against interfaces/build.ccl and read by
--  field and alternative name (no keyword reader: docs/ccl-build.md,
--  "Steps"). A component is resolved here into what its rule family runs:
--  its executable from its name and kind, its catalog from its launcher,
--  its switches from its code, described by intent.
package Build_Declarations is
   use Ada.Strings.Unbounded;

   Declaration_Error : exception;

   package String_Vectors is new Ada.Containers.Indefinite_Vectors (Positive, String);

   --  Link_Argument's alternatives, in the schema's order.
   type Link_Kind is (Text, File, Manifest_Object);
   type Link_Argument is record
      Kind : Link_Kind := Text;
      Value : Unbounded_String;    --  Text and File
   end record;
   package Link_Vectors is new Ada.Containers.Vectors (Positive, Link_Argument);

   --  How Ada code is compiled, by intent (the schema's Ada_Code).
   type Ada_Language is (Ada_2012, Ada_2022);
   type Optimization is (Normal, Maximum);
   type Checks is (Enabled, Suppressed);
   type Frame_Pointer is (Omitted, Kept);
   type Warnings is (Reported, Suppressed);
   type Instruction_Set is (AES_NI, ADX, AVX2, X86_64_V3, AVX512);
   type Instruction_Sets is array (Instruction_Set) of Boolean;
   type Ada_Code is record
      Language : Ada_Language := Ada_2012;
      Level : Optimization := Normal;
      Run_Time_Checks : Checks := Enabled;
      Frames : Frame_Pointer := Omitted;
      Value_Range_Propagation : Boolean := True;
      Warn : Warnings := Reported;
      Instructions : Instruction_Sets := [others => False];
      Fast_Math : Boolean := False;
      Unroll_Loops : Boolean := False;
      Inline_Across_Units : Boolean := False;
   end record;

   type Code_Profile is record
      Name : Unbounded_String;
      Code : Ada_Code;
   end record;
   package Profile_Vectors is new Ada.Containers.Vectors (Positive, Code_Profile);

   --  Units compiled with a named code profile.
   type Unit_Code is record
      Files : String_Vectors.Vector;
      Profile : Unbounded_String;
   end record;
   package Unit_Code_Vectors is new Ada.Containers.Vectors (Positive, Unit_Code);

   --  A source tree from outside the repository (Library_Origin.Fetch): a
   --  gzip'd tar archive whose single top directory is removed, pinned by
   --  its Storehouse tree identity. Steps see it at External_Directory /
   --  Name, so its paths never meet the repository's.
   type Archive_Format is (Tar_Gz);
   type Fetched_Tree is record
      Name : Unbounded_String;           --  the library's name
      URL : Unbounded_String;
      Format : Archive_Format := Tar_Gz;
      Tree : Storehouse.Digest := [others => 0];
   end record;
   package Tree_Vectors is new Ada.Containers.Vectors (Positive, Fetched_Tree);
   External_Directory : constant String := "external";

   type Library_Origin is (Repository, Fetch);
   type Library is record
      Name : Unbounded_String;
      Origin : Library_Origin := Repository;
      Fetched : Fetched_Tree;            --  Fetch only
      --  Library_Code.Profile: the profile its units are compiled with;
      --  empty for the program's code.
      Profile : Unbounded_String;
      Sources, Archives, Libraries : String_Vectors.Vector;
      Units : Unit_Code_Vectors.Vector;
   end record;
   package Library_Vectors is new Ada.Containers.Vectors (Positive, Library);

   type Build_Catalog is record
      Profiles : Profile_Vectors.Vector;
      Libraries : Library_Vectors.Vector;
   end record;

   type Toolchain is record
      Name, Identity, Prefix : Unbounded_String;
   end record;

   --  The service catalog a component's manifest is checked against, which
   --  follows from who launches it; one the kernel starts has none.
   type Catalog is (Process_Manager, Device_Manager, No_Manifest);
   subtype Manifest_Catalog is Catalog range Process_Manager .. Device_Manager;
   type Catalog_Paths is array (Manifest_Catalog) of Unbounded_String;

   --  The manifest step's tool, as this host's toolchains entry names it
   --  (build.ccl's Manifest_Tool): a program in the source tree (Path
   --  relative to it), run as the step's input, or one installed on this
   --  host (Path absolute), run in place and named by its SHA-256.
   type Manifest_Tool_Kind is (Checkout, Installed);
   type Manifest_Tool is record
      Kind : Manifest_Tool_Kind := Checkout;
      Path : Unbounded_String;
   end record;

   --  The repository's build parameters; the toolchains and the manifest
   --  tool are the ones its toolchains list names for this host
   --  (Build_Platform.This_Host).
   type Parameters is record
      Compiler_Tools, Binutils : Toolchain;
      Manifest_Tool : Build_Declarations.Manifest_Tool;
      Runtime, Manifest_Schema : Unbounded_String;
      Catalogs : Catalog_Paths;
      Target, Binder : String_Vectors.Vector;
      Linker : Link_Vectors.Vector;
   end record;

   --  Switches for some units instead of the program's: units named in
   --  Files, or (when Files is empty) every unit in Directory.
   type Unit_Switches is record
      Files, Switches : String_Vectors.Vector;
      Directory : Unbounded_String;
   end record;
   package Unit_Switch_Vectors is new Ada.Containers.Vectors (Positive, Unit_Switches);

   --  Bytes linked into a program (component.ccl's embedded): a file
   --  under firmware/ or a download, pinned by its SHA-256, and the licence
   --  that goes with it into the program's bundle.
   type Blob_Origin is (Vendored, Fetch);
   type Blob is record
      Name : Unbounded_String;           --  lowercase kebab, unique in the component
      Origin : Blob_Origin := Vendored;
      Location : Unbounded_String;       --  Vendored: a path; Fetch: a URL
      SHA256 : Storehouse.Digest := [others => 0];
      Licence : Unbounded_String;        --  a path in the tree
   end record;
   package Blob_Vectors is new Ada.Containers.Vectors (Positive, Blob);

   --  Vendored blobs live here, so the firmware can become its own
   --  repository (docs/device-matching.md, "Firmware").
   Blob_Directory : constant String := "firmware/";

   --  A component resolved for the Ada program rule family.
   type Ada_Program is record
      Name, Executable, Directory, Main : Unbounded_String;
      --  Its own source directories, then its libraries' (no repeats).
      Sources : String_Vectors.Vector;
      Manifest_Catalog : Catalog := Process_Manager;
      Compiler, Binder, Binder_Unit : String_Vectors.Vector;
      Linker : Link_Vectors.Vector;
      --  Its own unit groups, then its libraries'; a unit's switches are
      --  the first group naming it, then its library's code, if any.
      Units : Unit_Switch_Vectors.Vector;
      Directory_Code : Unit_Switch_Vectors.Vector;
      Archives : String_Vectors.Vector;
      Blobs : Blob_Vectors.Vector;
      --  Fetched trees its libraries' paths lie in.
      Trees : Tree_Vectors.Vector;
   end record;

   --  The file a component is declared in, in its own directory.
   Component_File : constant String := "component.ccl";

   --  Evaluate Source after Schema (interfaces/build.ccl). Raise
   --  Declaration_Error with the checker's diagnostic.
   procedure Read_Parameters (Source, Schema : String; Result : out Parameters);
   procedure Read_Catalog (Source, Schema : String; Result : out Build_Catalog);
   --  Directory: the component's directory, relative to the tree's root.
   procedure Read_Component
     (Source, Schema, Directory : String; Profile : Parameters; Known : Build_Catalog;
      Program : out Ada_Program);

private
   --  Evaluation runs on a task with this stack: the CCL interpreter
   --  recurses with large frames (see ccl-manifest). Measured 2026-11-03
   --  (built with -fstack-check, every component.ccl, the catalog and the
   --  parameters): 4 MiB overflows, 8 MiB suffices. Eight times that, and
   --  within one mapping of CuBit's libc (at most 256 MiB, ccl-build.app).
   EVALUATION_STACK_BYTES : constant Natural := 64 * 1024 * 1024;
end Build_Declarations;
