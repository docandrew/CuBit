------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Shortcut_Hint_Settings with SPARK_Mode is

   procedure Decode (Source : String; Item : out Value; Success : out Boolean) is
   begin
      if Source = TRUE_CANONICAL then
         Item := True;
         Success := True;
      elsif Source = FALSE_CANONICAL then
         Item := False;
         Success := True;
      else
         Item := DEFAULT;
         Success := False;
      end if;
   end Decode;

end CuBit.UI.Shortcut_Hint_Settings;
