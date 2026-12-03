# Host-bridge resources

`ACPI_Host_Bridge_Resources` collects one root bridge's copied `_CRS` through
the `resource-data` decoders; `ACPI_Host_Bridge_Projection` projects the
descriptions into the rows devmgr reads (`ACPI_Host_Bridge_Wire`), with
source names kept as offsets into the copied bytes. These are firmware's
claims; devmgr decides what to grant. acpi.svc's side is
`ACPI_Server.Host_Bridges`.

Tests: `tests/acpi-server` (`bridges` fixture).
