------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Built-in structured diffing and human-readable presentation for System
--  Snapshots (services, non-secret config settings, local DB / vault state).
------------------------------------------------------------------------------
pragma Ada_2022;

package System_Snapshots.Diff with Pure is

   type Change_Kind is (Added, Updated, Removed);

   Maximum_Service_Changes : constant := Maximum_Pins * 2;
   Maximum_Setting_Changes : constant := Maximum_Settings * 2;

   type Service_Change is record
      Kind        : Change_Kind := Updated;
      Service     : String (1 .. Maximum_Service_Name_Bytes) := [others => ' '];
      Length      : Natural range 0 .. Maximum_Service_Name_Bytes := 0;
      Old_Program : Digest := Zero_Digest;
      New_Program : Digest := Zero_Digest;
   end record;
   type Service_Change_Array is array (1 .. Maximum_Service_Changes) of Service_Change;

   type Setting_Change is record
      Kind       : Change_Kind := Updated;
      Key        : String (1 .. Maximum_Key_Bytes) := [others => ' '];
      Key_Length : Natural range 0 .. Maximum_Key_Bytes := 0;
      Old_Value  : String (1 .. Maximum_Value_Bytes) := [others => ' '];
      Old_Length : Natural range 0 .. Maximum_Value_Bytes := 0;
      New_Value  : String (1 .. Maximum_Value_Bytes) := [others => ' '];
      New_Length : Natural range 0 .. Maximum_Value_Bytes := 0;
   end record;
   type Setting_Change_Array is array (1 .. Maximum_Setting_Changes) of Setting_Change;

   type Snapshot_Diff is record
      From_Number           : Snapshot_Number := Image_Snapshot;
      To_Number             : Snapshot_Number := Image_Snapshot;
      Service_Count         : Natural range 0 .. Maximum_Service_Changes := 0;
      Services              : Service_Change_Array;
      Setting_Count         : Natural range 0 .. Maximum_Setting_Changes := 0;
      Settings              : Setting_Change_Array;
      Config_DB_Changed     : Boolean := False;
      Secrets_Vault_Changed : Boolean := False;
   end record;

   --  Structured comparison between any two snapshots (including Image_Snapshot 0).
   function Compare (From, To : Snapshot_Value) return Snapshot_Diff;

   function Is_Empty (D : Snapshot_Diff) return Boolean is
     (D.Service_Count = 0 and then D.Setting_Count = 0
      and then not D.Config_DB_Changed and then not D.Secrets_Vault_Changed);

   --  Human-readable multi-line diff for ccl-console, ccl-remote, and Desktop UI.
   function Format_Diff (D : Snapshot_Diff) return String;

   --  Single-line human-readable timeline entry for System Snapshots listings.
   function Summary_Line (S : Snapshot_Value; Is_Current : Boolean) return String;

end System_Snapshots.Diff;
