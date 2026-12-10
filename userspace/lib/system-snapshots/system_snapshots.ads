------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Shared System Snapshots data model, typed CCL schemas, and declarative
--  GitOps export (used uniformly by procmgr, ccl-remote, ccl-console,
--  desktop, and the installer).
--
--  @description
--  A System_Snapshot captures a content-addressed point-in-time state of a
--  CuBit machine:
--    - service pins (executable SHA-256 in @system/storehouse/executables/)
--    - declarative non-secret config settings (key/value pairs)
--    - human metadata (label, UTC timestamp, origin, starred GC protection)
--    - optional local-only backups (config_db SQLite SHA-256 and machine/TPM-
--      bound FIPS AES-256-GCM secrets_vault SHA-256) for local rollback.
--
--  Declarative_System is the GitOps-exportable projection of a snapshot: it
--  structurally omits config_db and secrets_vault so exporting a snapshot
--  for Git or network fleet convergence can never leak local secrets.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package System_Snapshots with Pure is

   Schema : constant String :=
     "(type Snapshot_Origin (enum Image Local_Build Remote_Push Recorded Rollback Service_Revert Declarative)) "
     & "(type Service_Pin (record (service String) (executable String))) "
     & "(type Config_Setting (record (key String) (value String))) "
     & "(type System_Snapshot (record "
     & "(number Integer) "
     & "(previous Integer) "
     & "(created_at Integer) "
     & "(label String) "
     & "(origin Snapshot_Origin) "
     & "(starred Boolean) "
     & "(pins (List Service_Pin)) "
     & "(settings (List Config_Setting)) "
     & "(config_db String) "
     & "(secrets_vault String)))";
   Root_Name : constant String := "System_Snapshot";

   --  Exportable GitOps schema: deliberately contains NO secrets_vault and NO
   --  local config_db digest so secrets cannot be exported by construction.
   Declarative_Schema : constant String :=
     "(type Service_Pin (record (service String) (executable String))) "
     & "(type Config_Setting (record (key String) (value String))) "
     & "(type Declarative_System (record "
     & "(label String) "
     & "(created_at Integer) "
     & "(pins (List Service_Pin)) "
     & "(settings (List Config_Setting))))";
   Declarative_Root_Name : constant String := "Declarative_System";

   --  System_Snapshot fields, in declaration order.
   Number_Field        : constant := 1;
   Previous_Field      : constant := 2;
   Created_At_Field    : constant := 3;
   Label_Field         : constant := 4;
   Origin_Field        : constant := 5;
   Starred_Field       : constant := 6;
   Pins_Field          : constant := 7;
   Settings_Field      : constant := 8;
   Config_DB_Field     : constant := 9;
   Secrets_Vault_Field : constant := 10;

   --  Declarative_System fields, in declaration order.
   Decl_Label_Field      : constant := 1;
   Decl_Created_At_Field : constant := 2;
   Decl_Pins_Field       : constant := 3;
   Decl_Settings_Field   : constant := 4;

   Pin_Service_Field    : constant := 1;
   Pin_Executable_Field : constant := 2;

   Setting_Key_Field   : constant := 1;
   Setting_Value_Field : constant := 2;

   --  Named ceilings sized to fit cleanly inside one CCL.Objects.Views.Snapshot
   --  (504 cells, 8192 text bytes).
   Maximum_Pins               : constant := 24;
   Maximum_Service_Name_Bytes : constant := 64;
   Maximum_Settings           : constant := 32;
   Maximum_Key_Bytes          : constant := 64;
   Maximum_Value_Bytes        : constant := 96;
   Maximum_Label_Bytes        : constant := 96;
   Maximum_Record_Bytes       : constant := 12_288;

   Digest_Bytes : constant := 32;
   subtype Digest_Index is Positive range 1 .. Digest_Bytes;
   type Digest is array (Digest_Index) of Unsigned_8;
   Zero_Digest : constant Digest := [others => 0];
   Hex_Length : constant := 2 * Digest_Bytes;

   subtype Snapshot_Number is Unsigned_32;
   Image_Snapshot : constant Snapshot_Number := 0;

   type Snapshot_Origin is
     (Image, Local_Build, Remote_Push, Recorded, Rollback, Service_Revert, Declarative);

   type Pin is record
      Service : String (1 .. Maximum_Service_Name_Bytes) := [others => ' '];
      Length  : Natural range 0 .. Maximum_Service_Name_Bytes := 0;
      Program : Digest := Zero_Digest;
   end record;
   subtype Pin_Count is Natural range 0 .. Maximum_Pins;
   type Pin_Array is array (1 .. Maximum_Pins) of Pin;

   type Setting is record
      Key          : String (1 .. Maximum_Key_Bytes) := [others => ' '];
      Key_Length   : Natural range 0 .. Maximum_Key_Bytes := 0;
      Value        : String (1 .. Maximum_Value_Bytes) := [others => ' '];
      Value_Length : Natural range 0 .. Maximum_Value_Bytes := 0;
   end record;
   subtype Setting_Count is Natural range 0 .. Maximum_Settings;
   type Setting_Array is array (1 .. Maximum_Settings) of Setting;

   type Snapshot_Value is record
      Number            : Snapshot_Number := Image_Snapshot;
      Previous          : Snapshot_Number := Image_Snapshot;
      Created_At        : Unsigned_64 := 0;
      Label             : String (1 .. Maximum_Label_Bytes) := [others => ' '];
      Label_Length      : Natural range 0 .. Maximum_Label_Bytes := 0;
      Origin            : Snapshot_Origin := Image;
      Starred           : Boolean := False;
      Count             : Pin_Count := 0;
      Pins              : Pin_Array;
      Setting_Total     : Setting_Count := 0;
      Settings          : Setting_Array;
      Has_Config_DB     : Boolean := False;
      Config_DB         : Digest := Zero_Digest;
      Has_Secrets_Vault : Boolean := False;
      Secrets_Vault     : Digest := Zero_Digest;
   end record;

   --  GitOps-safe declarative projection (no local DB or secrets vault fields).
   type Declarative_Value is record
      Created_At    : Unsigned_64 := 0;
      Label         : String (1 .. Maximum_Label_Bytes) := [others => ' '];
      Label_Length  : Natural range 0 .. Maximum_Label_Bytes := 0;
      Count         : Pin_Count := 0;
      Pins          : Pin_Array;
      Setting_Total : Setting_Count := 0;
      Settings      : Setting_Array;
   end record;

   function Hex (Item : Digest) return String
     with Post => Hex'Result'Length = Hex_Length;
   procedure From_Hex (Text : String; Item : out Digest; Valid : out Boolean);

   function Origin_Name (O : Snapshot_Origin) return String;
   function Origin_Label (O : Snapshot_Origin) return String;

   function Valid_Text_Field (Text : String; Max_Length : Positive) return Boolean;
   function Valid_Service_Name (Text : String) return Boolean;
   function Valid_Setting_Key (Text : String) return Boolean;

   procedure Set_Label (S : in out Snapshot_Value; Text : String);
   function Label_Text (S : Snapshot_Value) return String;

   --  Where Service's pin is in S (0: none).
   function Pin_Of (S : Snapshot_Value; Service : String) return Natural;
   function Pin_Of (D : Declarative_Value; Service : String) return Natural;

   --  Where Key is in S's settings (0: none).
   function Setting_Of (S : Snapshot_Value; Key : String) return Natural;
   function Setting_Of (D : Declarative_Value; Key : String) return Natural;

   --  Set or update a service pin or non-secret config setting.
   procedure Put_Pin (S : in out Snapshot_Value; Service : String; Program : Digest; Added : out Boolean);
   procedure Remove_Pin (S : in out Snapshot_Value; Service : String; Removed : out Boolean);
   procedure Put_Setting (S : in out Snapshot_Value; Key, Value : String; Added : out Boolean);

   --  Canonical single-line System_Snapshot CCL record (for Storehouse storage).
   function Record_Text (S : Snapshot_Value) return String;

   --  Clean declarative GitOps CCL export (structurally secret-free).
   function To_Declarative (S : Snapshot_Value) return Declarative_Value;
   function Export_Declarative (S : Snapshot_Value) return String;
   function Export_Declarative (D : Declarative_Value) return String;

   --  Build a new local snapshot from an imported Declarative_System.
   function From_Declarative
     (D : Declarative_Value; Number, Previous : Snapshot_Number; Now : Unsigned_64) return Snapshot_Value;

   --  Surgical per-service rollback: creates a new snapshot that keeps all of
   --  Current's pins and settings except Service, which takes Target's pin
   --  (or reverts to the base image if Target does not pin Service).
   function Revert_Service
     (Current, Target : Snapshot_Value; Service : String;
      New_Number : Snapshot_Number; Now : Unsigned_64) return Snapshot_Value;

end System_Snapshots;
