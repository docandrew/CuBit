------------------------------------------------------------------------------
--  CuBit Live Logstore CCL-over-IPC Contract Constants
--
--  Pre-baked pure-CCL Endpoint descriptors and canonical FIPS 140-3 SHA-256
--  Schema_Keys for com.cubit-os.logstore.{observer,control,publisher}.
--
--  Because these are pure compile-time constants (verified bit-for-bit against
--  CCL.IPC.Descriptors.Canonical_Schema_Key in ipc_tests.adb), logstore.svc
--  needs ZERO descriptor parsing and ZERO crypto library linkage at runtime,
--  while dynamic CCL clients compute the exact same keys locally from DESCRIBE.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Interfaces.Logs;
with CCL.Objects;

package CCL.IPC.Logstore_Contract with
   SPARK_Mode => On
is
   --  Canonical per-role capability badges inside logstore's CCL.IPC.Server.
   OBSERVER_ROLE_BADGE  : constant Unsigned_64 := 16#4C4F_4700_0000_0001#;
   CONTROL_ROLE_BADGE   : constant Unsigned_64 := 16#4C4F_4300_0000_0001#;
   PUBLISHER_ROLE_BADGE : constant Unsigned_64 := 16#4C4F_5010_0000_0001#;

   OBSERVER_DESCRIPTOR : constant String :=
     CCL.Interfaces.Logs.TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.observer"" " &
     "  tier => Role_Tier.Standard " &
     "  ops => [" &
     "    (Op ""recent"" (Value_Spec.Text 64) (Value_Spec.Object ""List<LogItem>"")) " &
     "    (Op ""minimum"" Value_Spec.Unit (Value_Spec.Object ""Severity""))] " &
     "  outlets => [" &
     "    (Outlet ""events"" ""LogEntry"")])";

   CONTROL_DESCRIPTOR : constant String :=
     "(type Severity (enum Trace Debug Information Warning Error Critical)) " &
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.control"" " &
     "  tier => Role_Tier.Admin_Control " &
     "  ops => [" &
     "    (Op ""minimum"" Value_Spec.Unit (Value_Spec.Object ""Severity"")) " &
     "    (Op ""set-minimum"" (Value_Spec.Object ""Severity"") " &
     "        (Value_Spec.Object ""Severity"") Authority_Kind.Control)])";

   PUBLISHER_DESCRIPTOR : constant String :=
     CCL.Interfaces.Logs.TYPE_SOURCE & " " &
     "(Endpoint " &
     "  name => ""com.cubit-os.logstore.publisher"" " &
     "  tier => Role_Tier.Standard " &
     "  inlets => [" &
     "    (Inlet ""records"" ""LogEntry"" producers => Producers.Multiple_Producers)])";

   --  Canonical FIPS 140-3 SHA-256 Schema_Keys (CCL.IPC.Descriptors.Canonical_Schema_Key).
   --  Verified bit-for-bit in IPC_Tests.
   SEVERITY_SCHEMA_KEY     : constant CCL.Objects.Schema_Key :=
     [16#160B_03BB_6B2E_E3E0#, 16#9F0A_C466_FE49_8529#,
      16#50EB_9411_14E2_A423#, 16#14B2_0148_E98C_3D1D#];
   LOG_ENTRY_SCHEMA_KEY    : constant CCL.Objects.Schema_Key :=
     [16#DA67_2670_6BCE_38DD#, 16#20DA_A122_FA54_3F54#,
      16#4FBC_49D2_C751_36D1#, 16#0759_0D3B_5095_F5BC#];
   LIST_LOGITEM_SCHEMA_KEY : constant CCL.Objects.Schema_Key :=
     [16#D040_E909_A4BD_6441#, 16#C26A_C3FF_314F_4867#,
      16#2778_912F_01D1_3890#, 16#40C0_5085_A580_6FCC#];
end CCL.IPC.Logstore_Contract;
