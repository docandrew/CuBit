------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Runtime bindings for trust.* (CCL.Interfaces.Trust) over CCL_Trust.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Catalog;
with CCL.Host_Values;

package CCL_Trust_Bindings is
   function Handles (Binding : Unsigned_32) return Boolean;

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean);

   procedure Invoke
     (Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result);

end CCL_Trust_Bindings;
