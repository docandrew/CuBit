------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Startup_Tables;
with CuBit.File_Access;
with CuBit.Libc_Startup;
with CuBit.Libc_Files;
with CuBit.Libc_Confinement_Views;
package body CuBit.Libc_Confinement is

   package V renames CuBit.Libc_Confinement_Views;
   package FA renames CuBit.File_Access;
   use type System.Address;
   use type Interfaces.C.long;

   function Code (Result : Outcome) return Interfaces.C.int is
     (Interfaces.C.int (Outcome'Enum_Rep (Result)));

   function Read (Into : System.Address) return Interfaces.C.int is
      Target : V.View with Import, Address => Into;
      Table : CuBit.Startup_Tables.Table;
      Present, Valid : Boolean;
      Wire : FA.Wire_Bytes (1 .. V.Maximum_Places * FA.Wire_Entry_Bytes) := [others => 0];
      Count : Natural;
      Listed : Interfaces.C.long;
   begin
      if Into = System.Null_Address then
         return Code (No_Startup_Table);
      end if;
      Target.Capabilities_Held := 0;
      Target.Places_Held := 0;
      CuBit.Libc_Startup.Loaded_Table (Table, Present);
      --  A loaded table is valid and complete (CuBit.Libc_Startup.Load).
      if not Present or else not CuBit.Startup_Tables.Valid_Table (Table) then
         return Code (No_Startup_Table);
      end if;
      if CuBit.Libc_Startup.Granted ("filesystem", CuBit.Startup_Tables.Endpoint) = 0 then
         --  No filesystem endpoint in the startup table: 0 places by construction.
         Target.Places_Held := 0;
      else
         Listed := CuBit.Libc_Files.List_Scopes (Wire'Address, Count);
         if Listed /= 0 then
            return Code (No_Filesystem_Profile);
         elsif Count > V.Maximum_Places then
            return Code (Malformed_Profile);
         end if;
         V.From_Scopes (Wire, Count, Target, Valid);
         if not Valid then
            Target.Places_Held := 0;
            return Code (Malformed_Profile);
         end if;
      end if;
      V.From_Table (Table, Target);
      return Code (Read_Whole);
   end Read;

end CuBit.Libc_Confinement;
