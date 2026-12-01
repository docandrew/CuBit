------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  How acpi.svc's device setup ended (Phase_Status), and devmgr's receipt
--  for it (Receipt).
--
--  @description
--  devmgr reads acpi.svc's setup phase from its Devices role
--  (CuBit.ACPI_Devices.Setup_Status); Complete records Completed for that
--  acpi.svc's epoch (Failed records Failed). The first Ran_To_End status
--  per (acpi.svc, epoch) releases the driver launches that were waiting
--  for device _INI to be over (Devmgr_Phase_Declarations).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Consumer_Initialization_Exchange with Pure, SPARK_Mode is

   --  How acpi.svc's startup AML ended. Ran_To_End (Completed or
   --  Completed_With_Errors) opens the deferred GPIO launch.
   type Phase_Status is
     (Completed,              --  every initializer and discovery step returned
      Completed_With_Errors,  --  it ran to the end, some steps failed
      Incomplete,             --  it stopped before the end
      Failed);                --  it could not run
   for Phase_Status use
     (Completed             => 1,
      Completed_With_Errors => 2,
      Incomplete            => 3,
      Failed                => 4);

   type Receipt is
     (Received,      --  recorded (Completed: deferred launches are queued)
      Malformed,     --  request id zero, or an unknown status
      Not_Approved,  --  not through the firmware-data badge
      Conflicting,   --  another status was declared for this epoch already
      Capacity);     --  devmgr's declaration records could not grow: nothing recorded
   for Receipt use
     (Received     => 1,
      Malformed    => 2,
      Not_Approved => 3,
      Conflicting  => 4,
      Capacity     => 5);

   --  The walk reached its end: per-node errors (Completed_With_Errors) were
   --  logged and passed over, as ACPICA's initialization walk does.
   function Ran_To_End (S : Phase_Status) return Boolean is
     (S in Completed | Completed_With_Errors);

   function Valid_Status (Word : Unsigned_64) return Boolean is
     (for some S in Phase_Status => Phase_Status'Enum_Rep (S) = Word);

   function Name (S : Phase_Status) return String is
     (case S is
        when Completed             => "COMPLETED",
        when Completed_With_Errors => "COMPLETED_WITH_ERRORS",
        when Incomplete            => "INCOMPLETE",
        when Failed                => "FAILED");

   function Name (R : Receipt) return String is
     (case R is
        when Received     => "RECEIVED",
        when Malformed    => "MALFORMED",
        when Not_Approved => "NOT_APPROVED",
        when Conflicting  => "CONFLICTING",
        when Capacity     => "CAPACITY");

   function Valid_Receipt (Word : Unsigned_64) return Boolean is
     (for some R in Receipt => Receipt'Enum_Rep (R) = Word);

end CuBit.Consumer_Initialization_Exchange;
