------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Typed CCL reader for System_Snapshot, Declarative_System, and the current
--  pointer file (profiles/system/current). Shared by procmgr at boot,
--  ccl-remote, ccl-console, desktop, and the installer.
------------------------------------------------------------------------------
pragma Ada_2022;

package System_Snapshots.Reading is

   Maximum_Snapshots : constant := 256;
   subtype Kept_Snapshot is Snapshot_Number range Image_Snapshot .. Maximum_Snapshots;

   --  Parse a stored System_Snapshot CCL record: validates against Schema via
   --  CCL.Typed_Values.Capture_Value, checks number = Expected, previous < number,
   --  valid service names, unique pins, unique config keys, and valid SHA-256 hex.
   procedure Parse
     (Text : String; Expected : Snapshot_Number; S : out Snapshot_Value; Valid : out Boolean);

   --  Parse an imported Declarative_System CCL record (for GitOps / network
   --  fleet convergence). Never accepts secrets or local DB digests.
   procedure Parse_Declarative
     (Text : String; D : out Declarative_Value; Valid : out Boolean);

   --  Parse profiles/system/current (decimal 0 .. Maximum_Snapshots, optional LF).
   procedure Parse_Current (Text : String; N : out Kept_Snapshot; Valid : out Boolean);
   function Current_Text (N : Kept_Snapshot) return String;

end System_Snapshots.Reading;
