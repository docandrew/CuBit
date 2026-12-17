------------------------------------------------------------------------------
--  CuBitOS — ARM PSCI (Power State Coordination Interface)
--
--  QEMU virt uses HVC as the PSCI conduit.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package PSCI with SPARK_Mode => Off is

   PSCI_Success            : constant Integer_64 := 0;
   PSCI_Not_Supported      : constant Integer_64 := -1;
   PSCI_Invalid_Parameters : constant Integer_64 := -2;
   PSCI_Denied             : constant Integer_64 := -3;
   PSCI_Already_On         : constant Integer_64 := -4;
   PSCI_On_Pending         : constant Integer_64 := -5;
   PSCI_Internal_Failure   : constant Integer_64 := -6;

   function CPU_On
     (Target_MPIDR : Unsigned_64;
      Entry_Phys   : Unsigned_64;
      Context_ID   : Unsigned_64) return Integer_64;

   procedure System_Off with No_Return;
   procedure System_Reset with No_Return;

end PSCI;
