------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CuBit.Settings;
with Startup;

package body Desktop_Locale_Setting is
   use all type CuBit.Settings.Outcome;
   use all type CuBit.Settings.Change_Outcome;
   package Loc_Setting renames Startup.Settings.System_Locale;
   package KB_Setting  renames Startup.Settings.Desktop_Input_Keyboard_Layout;

   procedure Load
     (Locale   : out CuBit.Locale.Locale_ID;
      Keyboard : out CuBit.Locale.Keyboard_Layout;
      Known    : out Boolean)
   is
      Loc_Read : constant Loc_Setting.Reading := Loc_Setting.Read;
      KB_Read  : constant KB_Setting.Reading := KB_Setting.Read;
      Loc_OK, KB_OK : Boolean := True;
   begin
      Locale := CuBit.Locale.Default_Locale;
      case Loc_Read.Kind is
         when Absent =>
            Loc_OK := True;
         when Present =>
            CuBit.Locale.Find_Locale (CuBit.Settings.Image (Loc_Read.Item), Loc_OK, Locale);
         when Denied | Invalid | Unavailable =>
            Loc_OK := False;
      end case;

      Keyboard := CuBit.Locale.Default_Keyboard_Of (Locale);
      case KB_Read.Kind is
         when Absent =>
            KB_OK := True;
         when Present =>
            CuBit.Locale.Find_Keyboard (CuBit.Settings.Image (KB_Read.Item), KB_OK, Keyboard);
         when Denied | Invalid | Unavailable =>
            KB_OK := False;
      end case;
      Known := Loc_OK and then KB_OK;
   end Load;

   procedure Store
     (Locale   : CuBit.Locale.Locale_ID;
      Keyboard : CuBit.Locale.Keyboard_Layout;
      Saved    : out Boolean)
   is
      S1, S2 : CuBit.Settings.Change_Outcome;
   begin
      Loc_Setting.Write (CuBit.Settings.To_Text (CuBit.Locale.Tag (Locale)), S1);
      KB_Setting.Write (CuBit.Settings.To_Text (CuBit.Locale.Keyboard_Tag (Keyboard)), S2);
      Saved := S1 = Done and then S2 = Done;
   end Store;
end Desktop_Locale_Setting;
