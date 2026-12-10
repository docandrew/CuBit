--  Hosted tests of System Snapshots (userspace/lib/system-snapshots):
--    - System_Snapshot typed CCL serialization & strict CCL.Typed_Values check
--    - Declarative_System GitOps export & import (structurally secret-free!)
--    - Built-in structured diffs (service pins, config settings, local DB/vault)
--    - Surgical per-service rollback (Revert_Service)
--    - Pointer parsing and validation (Parse_Current)
--  Run: tests/service-switch/run.sh.
pragma Ada_2022;
with Ada.Strings.Fixed;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces;
with CCL.Typed_Values;
with System_Snapshots;
with System_Snapshots.Reading;
with System_Snapshots.Diff;

procedure Generation_Records_Tests is
   package R renames System_Snapshots;
   package Reading renames System_Snapshots.Reading;
   package D renames System_Snapshots.Diff;
   use type R.Digest;
   use type R.Snapshot_Origin;
   use type D.Change_Kind;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   Failures : Natural := 0;

   procedure Check (Condition : Boolean; What : String) is
   begin
      Put_Line ((if Condition then "PASS: " else "FAIL: ") & What);
      if not Condition then
         Failures := Failures + 1;
      end if;
   end Check;

   function Checks (Schema, Root, Source : String) return Boolean is
      Result : CCL.Typed_Values.Check_Result;
   begin
      CCL.Typed_Values.Check (Schema, Root, Source, Result);
      if not Result.Success then
         Put_Line ("  checker: " & Result.Message (1 .. Result.Message_Length));
      end if;
      return Result.Success;
   end Checks;

   S1, S2, Back : R.Snapshot_Value;
   Decl : R.Declarative_Value;
   Digest_A : constant R.Digest := [for I in R.Digest_Index => Interfaces.Unsigned_8 (I)];
   Digest_B : constant R.Digest := [others => 16#AB#];
   Digest_C : constant R.Digest := [others => 16#CD#];
   Digest_DB : constant R.Digest := [others => 16#55#];
   Digest_Vault : constant R.Digest := [others => 16#EE#];
   Parsed_Digest : R.Digest;
   Added, Valid : Boolean;
   N : Reading.Kept_Snapshot;
begin
   --  1. Construct rich System_Snapshot with pins, settings, config DB & local vault.
   S1.Number := 1;
   S1.Previous := 0;
   S1.Created_At := 1796548000;
   R.Set_Label (S1, "Initial local build");
   S1.Origin := R.Local_Build;
   S1.Starred := True;
   R.Put_Pin (S1, "acpi.svc", Digest_A, Added);
   Check (Added, "Put_Pin acpi.svc");
   R.Put_Pin (S1, "clock.svc", Digest_B, Added);
   Check (Added, "Put_Pin clock.svc");
   R.Put_Setting (S1, "net.dns.primary", "1.1.1.1", Added);
   Check (Added, "Put_Setting net.dns.primary");
   R.Put_Setting (S1, "clock.time-zone", "UTC", Added);
   Check (Added, "Put_Setting clock.time-zone");
   S1.Has_Config_DB := True;
   S1.Config_DB := Digest_DB;
   S1.Has_Secrets_Vault := True;
   S1.Secrets_Vault := Digest_Vault;

   declare
      Text : constant String := R.Record_Text (S1);
   begin
      Put_Line ("  " & Text);
      Check (Checks (R.Schema, R.Root_Name, Text), "System_Snapshot record checks against CCL schema");
      Check (R.Hex (Digest_B) (1 .. 4) = "abab", "hex text is lower-case");
      Reading.Parse (Text & ASCII.LF, 1, Back, Valid);
      Check (Valid
             and then Back.Number = 1 and then Back.Previous = 0
             and then Back.Created_At = 1796548000
             and then R.Label_Text (Back) = "Initial local build"
             and then Back.Origin = R.Local_Build
             and then Back.Starred
             and then Back.Count = 2
             and then Back.Pins (1).Service (1 .. Back.Pins (1).Length) = "acpi.svc"
             and then Back.Pins (2).Program = Digest_B
             and then Back.Setting_Total = 2
             and then Back.Has_Config_DB and then Back.Config_DB = Digest_DB
             and then Back.Has_Secrets_Vault and then Back.Secrets_Vault = Digest_Vault,
             "System_Snapshot round-trips losslessly through CCL.Typed_Values reader");
   end;

   --  2. Declarative GitOps export: structurally secret-free!
   declare
      Exported : constant String := R.Export_Declarative (S1);
   begin
      Put_Line ("--- Exported Declarative_System ---");
      Put_Line (Exported);
      Check (Checks (R.Declarative_Schema, R.Declarative_Root_Name, Exported),
             "exported Declarative_System checks against Declarative_Schema");
      Check (Ada.Strings.Fixed.Index (Exported, "secrets_vault") = 0
             and then Ada.Strings.Fixed.Index (Exported, R.Hex (Digest_Vault)) = 0
             and then Ada.Strings.Fixed.Index (Exported, "config_db") = 0
             and then Ada.Strings.Fixed.Index (Exported, R.Hex (Digest_DB)) = 0,
             "GitOps export structurally omits secrets_vault and local config_db");
      Reading.Parse_Declarative (Exported, Decl, Valid);
      Check (Valid and then Decl.Count = 2 and then Decl.Setting_Total = 2
             and then Decl.Label (1 .. Decl.Label_Length) = "Initial local build",
             "Declarative_System round-trips cleanly through Parse_Declarative");
      declare
         Applied : constant R.Snapshot_Value := R.From_Declarative (Decl, 5, 4, 1796550000);
      begin
         Check (Applied.Number = 5 and then Applied.Previous = 4
                and then Applied.Origin = R.Declarative
                and then not Applied.Has_Secrets_Vault and then not Applied.Has_Config_DB
                and then Applied.Count = 2 and then Applied.Setting_Total = 2,
                "From_Declarative builds clean local snapshot with no imported secrets");
      end;
   end;

   --  3. Built-in structured diffs (service + config + local DB/vault).
   S2 := S1;
   S2.Number := 2;
   S2.Previous := 1;
   S2.Origin := R.Recorded;
   R.Set_Label (S2, "Upgraded clock and DNS");
   R.Put_Pin (S2, "clock.svc", Digest_C, Added);
   R.Put_Pin (S2, "lexicon.svc", Digest_A, Added);
   R.Put_Setting (S2, "net.dns.primary", "9.9.9.9", Added);
   S2.Has_Secrets_Vault := True;
   S2.Secrets_Vault := Digest_C;
   declare
      Diff : constant D.Snapshot_Diff := D.Compare (S1, S2);
      Formatted : constant String := D.Format_Diff (Diff);
   begin
      Put_Line (Formatted);
      Put_Line ("  " & D.Summary_Line (S2, Is_Current => True));
      Check (not D.Is_Empty (Diff), "diff detects changes");
      Check (Diff.Service_Count = 2, "diff reports 2 service changes (clock updated, lexicon added)");
      Check (Diff.Setting_Count = 1 and then Diff.Settings (1).Kind = D.Updated,
             "diff reports 1 updated config setting (net.dns.primary)");
      Check (not Diff.Config_DB_Changed and then Diff.Secrets_Vault_Changed,
             "diff tracks local config_db and secrets_vault changes accurately");
      Check (Ada.Strings.Fixed.Index (Formatted, "never exported") > 0,
             "diff output notes local encrypted vault is never exported");
   end;

   --  4. Surgical per-service rollback (revert ONLY clock.svc to S1 while keeping lexicon.svc & DNS).
   declare
      Reverted : constant R.Snapshot_Value := R.Revert_Service (S2, S1, "clock.svc", 3, 1796551000);
      Diff : constant D.Snapshot_Diff := D.Compare (S2, Reverted);
   begin
      Check (Reverted.Number = 3 and then Reverted.Previous = 2
             and then Reverted.Origin = R.Service_Revert
             and then Reverted.Pins (R.Pin_Of (Reverted, "clock.svc")).Program = Digest_B
             and then R.Pin_Of (Reverted, "lexicon.svc") /= 0
             and then Diff.Service_Count = 1 and then Diff.Setting_Count = 0,
             "Revert_Service surgically reverts only clock.svc while keeping lexicon.svc and settings");
      Check (Checks (R.Schema, R.Root_Name, R.Record_Text (Reverted)),
             "Surgical_Revert snapshot validates against CCL schema");
   end;

   --  5. Negative validation tests.
   R.From_Hex (R.Hex (Digest_A), Parsed_Digest, Valid);
   Check (Valid and then Parsed_Digest = Digest_A, "hex round-trips");
   R.From_Hex ("AB" & [1 .. R.Hex_Length - 2 => '0'], Parsed_Digest, Valid);
   Check (not Valid, "upper-case hex is refused");
   Reading.Parse (R.Record_Text (S1), 9, Back, Valid);
   Check (not Valid, "mismatched snapshot number is refused");
   Check (not Checks (R.Schema, R.Root_Name, "(System_Snapshot number => 2 pins => [])"),
          "incomplete System_Snapshot record is refused");
   Reading.Parse_Current ("7" & ASCII.LF, N, Valid);
   Check (Valid and then N = 7, "current pointer reads");
   Reading.Parse_Current (Reading.Current_Text (12), N, Valid);
   Check (Valid and then N = 12, "current pointer round-trips");
   Reading.Parse_Current ("0", N, Valid);
   Check (Valid and then N = 0, "0 names factory base image");
   declare
      procedure Refuses (Bad : String) is
      begin
         Reading.Parse_Current (Bad, N, Valid);
         Check (not Valid, "invalid current pointer refused: """ & Bad & """");
      end Refuses;
   begin
      Refuses ("07");
      Refuses ("");
      Refuses ("-1");
      Refuses ("257");
      Refuses ("1 ");
      Refuses ("x");
   end;

   if Failures = 0 then
      Put_Line ("SYSTEM-SNAPSHOTS: PASS");
   else
      Put_Line ("SYSTEM-SNAPSHOTS: FAIL" & Failures'Image);
      raise Program_Error;
   end if;
end Generation_Records_Tests;
