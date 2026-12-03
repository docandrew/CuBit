# Embedded Controller units

- `ACPI_EC_Engine`: one EC transaction (ACPI 6.5, 12.3: read, write or
  query) through the EC's status/command and data ports, one register
  access per step; it never waits, and says when the next step may go.
  acpi.svc's EC (`ACPI_Server_Platform`) runs it for AML's EmbeddedControl
  fields and for _Qxx queries.
- `ACPI_EC_Types`: the transaction's types.
- `ACPI_EC_Boot_Table`: the ECDT (ACPI 6.5, 5.2.16) decoder, for the EC
  firmware may use before the namespace names it.

Tests: `tests/acpi-server` (`ec_glk`, `ec_events`, `ec_startup`, `ec_orphan`
fixtures).
