------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Platform bridge for deskbar.* (CCL.Interfaces.Deskbar), one body per
--  platform (native IPC to desktop.svc vs Linux preview stand-in).
------------------------------------------------------------------------------
with Interfaces;
with CuBit.Failures;

package CCL_Deskbar is
   function Available return Boolean;

   procedure Set_Widget
     (Slot     : Natural;
      Icon     : String;
      Reading  : String;
      Ribbon   : String;
      Dot_RGB  : Interfaces.Unsigned_32;
      Success  : out Boolean;
      Why      : out CuBit.Failures.Failure);

   procedure Clear_Widget
     (Slot      : Natural;
      Clear_All : Boolean;
      Success   : out Boolean;
      Why       : out CuBit.Failures.Failure);
end CCL_Deskbar;
