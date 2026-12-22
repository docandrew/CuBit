------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  `desktop.display.modeset`, a typed CCL Display_Modeset
--  (CCL.Interfaces.Desktop_Display), e.g. (Display_Modeset enabled => true).
--  When enabled, Desktop asks display.svc for each Intel output's best
--  admitted mode (DISP-006). Absent or invalid: off (the firmware mode).
------------------------------------------------------------------------------

package Desktop_Display_Modeset_Settings is
   Default_Enabled : constant Boolean := False;
   procedure Decode (Source : String; Enabled : out Boolean; Success : out Boolean);
   function Encode (Enabled : Boolean) return String;
   --  The setting catalog's codec (CAP-003).
   subtype Value is Boolean;
   function Encode (Enabled : Boolean) return String is
     (if Enabled then "(Display_Modeset enabled => true)"
      else "(Display_Modeset enabled => false)");
end Desktop_Display_Modeset_Settings;
