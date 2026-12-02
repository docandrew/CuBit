------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with System.Address_To_Access_Conversions;
with Display_Timing_Publication;

package body Display_Timing_C is
   package DTP renames Display_Timing_Publication;
   package Pages is new System.Address_To_Access_Conversions (DTP.Page);
   use type System.Address;

   function Fire_At
     (Page : System.Address; Display : unsigned; Now_Us, Cost_Us : Unsigned_64; Result : out Timing) return int
   is
      Sample : DTP.Sample;
      Found : Boolean;
   begin
      Result := (others => 0);
      if Page = System.Null_Address or else Display > unsigned (DTP.Display_Index'Last) then
         return 0;
      end if;
      DTP.Read (Pages.To_Pointer (Page).all, DTP.Display_Index (Display), Sample, Found);
      if not Found then
         return 0;
      end if;
      Result := (Fire_Us => DTP.Fire_At (Sample, Now_Us, Cost_Us), Latch_Us => Sample.Latch_Us,
                 Period_Us => Sample.Period_Us, Lead_Us => Sample.Lead_Us);
      return 1;
   end Fire_At;
end Display_Timing_C;
