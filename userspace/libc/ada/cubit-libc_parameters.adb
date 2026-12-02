------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Launch_Parameter_Values;
with CuBit.Parameter_Sections;
with CuBit.Parameter_Signatures;

package body CuBit.Libc_Parameters is

   package LV renames CuBit.Launch_Parameter_Values;
   use type Interfaces.C.size_t;
   use type LV.Outcome;

   --  <cubit/parameters.h>'s outcomes.
   No_Launch_Block   : constant := -1;
   No_Parameters     : constant := -2;
   Malformed_Section : constant := -3;
   Other_Signature   : constant := -4;
   Too_Long          : constant := -5;

   function Launch_Parameters
     (Identity : System.Address; Value : System.Address; Maximum : Interfaces.C.size_t)
      return Interfaces.C.long
   is
      Expected : constant CuBit.Parameter_Signatures.Identity with Import, Address => Identity;
      Found : String (1 .. CuBit.Parameter_Sections.Maximum_Value_Bytes);
      Length : Natural;
      Result : LV.Outcome;
   begin
      LV.Get (Expected, Found, Length, Result);
      case Result is
         when LV.Found =>
            if Interfaces.C.size_t (Length) > Maximum then
               return Too_Long;
            end if;
            declare
               Into : String (1 .. Length) with Import, Address => Value;
            begin
               Into := Found (1 .. Length);
            end;
            return Interfaces.C.long (Length);
         when LV.No_Launch_Block => return No_Launch_Block;
         when LV.No_Parameters => return No_Parameters;
         when LV.Malformed_Section => return Malformed_Section;
         when LV.Other_Signature => return Other_Signature;
      end case;
   end Launch_Parameters;

end CuBit.Libc_Parameters;
