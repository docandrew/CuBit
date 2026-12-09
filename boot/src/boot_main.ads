------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with UEFI;

package Boot_Main is

   function Entry_Point
     (Image_Handle : UEFI.EFI_Handle;
      System_Table : System.Address) return UEFI.EFI_Status
     with Export, Convention => C, External_Name => "cubit_boot_main";

   procedure Last_Chance_Handler (Msg : System.Address; Line : Integer)
     with Export, Convention => C, External_Name => "__gnat_last_chance_handler", No_Return;

end Boot_Main;
