with Ada.Containers.Vectors;
with Ada.Strings.Unbounded;
with Build_Declarations;
with Build_Store;
with Storehouse;

--  The Ada program rule family (docs/ccl-build.md, "Granularity"): the
--  manifest, its object, one gcc -c per unit reached from main through the
--  .ali files, gnatbind -x, the binder unit and the link (D5).
package Build_Ada_Programs is
   use Ada.Strings.Unbounded;
   use Storehouse;

   type Product is record
      Path : Unbounded_String;     --  relative to the source tree's root
      Kind : Entry_Kind;
      Identity : Digest;
   end record;
   package Product_Vectors is new Ada.Containers.Vectors (Positive, Product);

   type Report is record
      Products : Product_Vectors.Vector;   --  every step's outputs, in step order
      --  What the program delivers (what a generation keeps): its
      --  executable and its blobs' licences.
      Deliverables : Product_Vectors.Vector;
      Ran, Answered : Natural := 0;        --  steps run, steps answered by the cache
      Not_Reproducible : Natural := 0;
   end record;

   --  Places a fetched tree in Store unless it is there (Ran False): the
   --  download, unpacked, is stored only when its tree identity is the
   --  pinned one; otherwise Step_Error names both and nothing is stored.
   procedure Fetch_Tree (Store : Build_Store.Store; T : Build_Declarations.Fetched_Tree; Ran : out Boolean);

   Default_Build_Directory : constant String := "build";

   --  Builds Program from the tree at Source_Root with Profile's runtime and
   --  manifest tools, the compiler tree Compiler and the binutils tree
   --  Binutils (both already in Store). Each step is logged as it finishes.
   procedure Build
     (Store : Build_Store.Store; Source_Root : String;
      Profile : Build_Declarations.Parameters; Program : Build_Declarations.Ada_Program;
      Compiler, Binutils : Digest; Result : out Report; Jobs : Positive := 1;
      Build_Dir : String := Default_Build_Directory);

end Build_Ada_Programs;
