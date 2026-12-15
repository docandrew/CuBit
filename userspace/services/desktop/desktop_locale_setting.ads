------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  system.locale and desktop.input.keyboard-layout for Settings > Region &
--  Time: read from and written to Config using CuBit.Locale's catalog.
------------------------------------------------------------------------------
with CuBit.Locale;

package Desktop_Locale_Setting is
   procedure Load
     (Locale   : out CuBit.Locale.Locale_ID;
      Keyboard : out CuBit.Locale.Keyboard_Layout;
      Known    : out Boolean);

   procedure Store
     (Locale   : CuBit.Locale.Locale_ID;
      Keyboard : CuBit.Locale.Keyboard_Layout;
      Saved    : out Boolean);
end Desktop_Locale_Setting;
