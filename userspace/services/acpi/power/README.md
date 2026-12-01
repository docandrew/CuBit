# Power-source values

The battery, AC and lid values acpi.svc reads (`_BIF`, `_BIX`, `_BST`,
`_PSR`, `_LID`; ACPI 6.5, 10), their codecs, and the pages power.svc reads
them from (`ACPI_Cached_Power_*`, `ACPI_Cached_Battery_*`), with the watch
inventory that tells power.svc which sources exist. The evaluation itself is
`ACPI_Server.Power_Sources`.

Tests: `tests/acpi-server` (`power` fixture); power.svc's side in
`tests/power-sources`.
