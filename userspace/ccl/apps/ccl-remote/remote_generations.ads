------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  System Snapshots driver for ccl-remote, built on the shared
--  System_Snapshots library (userspace/lib/system-snapshots): content-
--  addressed service pins, declarative non-secret config settings, structured
--  diffs, multi-service atomic batch switching, surgical per-service revert,
--  and GitOps-safe declarative CCL export (structurally secret-free).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with Remote_Wire;
with System_Snapshots;
with System_Snapshots.Reading;

package Remote_Generations is
   package W renames Remote_Wire;

   Maximum_Generations  : constant := System_Snapshots.Reading.Maximum_Snapshots;
   Maximum_Changed_Pins : constant := System_Snapshots.Maximum_Pins;

   type Report is record
      Result         : W.Generation_Result := W.Unchanged;
      Detail         : Interfaces.Unsigned_8 := 0;
      Current        : W.Generation := W.No_Generation;
      Target         : W.Generation := W.No_Generation;
      Pin            : W.Digest := [others => 0];
      Running        : Interfaces.Unsigned_64 := 0;
      Service        : String (1 .. W.Maximum_Service_Name_Bytes) := [others => ' '];
      Service_Length : Natural range 0 .. W.Maximum_Service_Name_Bytes := 0;
   end record;

   --  Product (a workspace name) becomes Service's pin in a new snapshot,
   --  which is then activated. Persists the snapshot only once procmgr admits
   --  the switch (Activated or Pending_Boot), never leaving ghost records on
   --  Switch_Off / Manifest_Changed refusals.
   procedure Activate
     (Product, Service : String; Grace, Health : Interfaces.Unsigned_32;
      Item : out Report; Status : out W.Status)
     with Pre => Product'Length in 1 .. W.Maximum_Name_Bytes
                 and then Service'Length in 1 .. W.Maximum_Service_Name_Bytes;

   --  Activate the current snapshot's previous one (multi-service atomic batch).
   procedure Rollback
     (Grace, Health : Interfaces.Unsigned_32; Item : out Report; Status : out W.Status);

   --  Jump directly to any stored snapshot Target_N (0 = factory base image),
   --  atomically switching all changed services and rolling back the batch if
   --  any service fails its health window.
   procedure Switch_To_Snapshot
     (Target_Number : W.Generation; Grace, Health : Interfaces.Unsigned_32;
      Item : out Report; Status : out W.Status);

   --  Surgical per-service rollback: revert only Service to its pin in
   --  Target_Number (0 = base image), recording a new Surgical_Revert snapshot
   --  while keeping all other service pins and settings intact.
   procedure Revert_Service
     (Service : String; Target_Number : W.Generation;
      Grace, Health : Interfaces.Unsigned_32; Item : out Report; Status : out W.Status)
     with Pre => Service'Length in 1 .. W.Maximum_Service_Name_Bytes;

   --  Record a new System_Snapshot of the current system state with Label.
   procedure Record_Snapshot
     (Label : String; Item : out Report; Status : out W.Status);

   --  Structured human-readable diff between From_Number and To_Number.
   procedure Diff_Snapshots
     (From_Number, To_Number : W.Generation;
      Output : out W.Byte_Array; Length : out Natural; Status : out W.Status)
     with Pre => Output'First = 1;

   --  Export snapshot N as a GitOps-safe Declarative_System CCL record
   --  (structurally omits secrets_vault and config_db).
   procedure Export_Snapshot
     (Number : W.Generation; Output : out W.Byte_Array; Length : out Natural; Status : out W.Status)
     with Pre => Output'First = 1;

   --  The records, one per line, then "current <n>".
   procedure List (Output : out W.Byte_Array; Length : out Natural; Status : out W.Status)
     with Pre => Output'First = 1;

   procedure Encode (Item : Report; Data : in out W.Byte_Array)
     with Pre => Data'First = 1 and then Data'Length >= W.Generation_Response_Bytes;

   --  The activity line: "acpi.svc: generation 3 active (pid 0x..)".
   function Image (Item : Report) return String;
end Remote_Generations;
