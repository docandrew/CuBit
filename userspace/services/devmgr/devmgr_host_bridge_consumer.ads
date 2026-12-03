pragma Ada_2022;
with Interfaces;
with ACPI_Host_Bridge_Snapshot;
generic
   with procedure Report (Line : String);
package Devmgr_Host_Bridge_Consumer is

   --  acpi.svc's first (and only) sequence for a root (ACPI_Server.Host_Bridges).
   First_Sequence : constant Interfaces.Unsigned_64 := 1;

   --  One root's snapshot packet, as devmgr pulled it from acpi.svc into its
   --  own memory (CuBit.ACPI_Devices.Read_Host_Bridge): decoded, checked
   --  (identity, a rising sequence) and, when complete, its windows
   --  recorded. Published: the recorded windows changed.
   procedure Take (Root : Interfaces.Unsigned_64; Packet : ACPI_Host_Bridge_Snapshot.Bytes;
                   Accepted : out Boolean; Published : out Boolean);

   --  A new acpi.svc: its roots' sequences start again.
   procedure Reset;
end Devmgr_Host_Bridge_Consumer;
