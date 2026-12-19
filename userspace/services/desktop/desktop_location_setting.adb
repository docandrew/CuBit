------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Desktop_Location_Setting: Config persistence for
--  system.location and system.location.auto-tz (zero TLS/network authority).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Settings;
with Startup;

package body Desktop_Location_Setting is
   use all type CuBit.Settings.Outcome;
   use all type CuBit.Settings.Change_Outcome;

   package Loc_Setting    renames Startup.Settings.System_Location;
   package AutoTZ_Setting renames Startup.Settings.System_Location_Auto_Tz;

   procedure Load
     (Loc     : out CuBit.Location.Location_Record;
      Auto_TZ : out Boolean;
      Known   : out Boolean)
   is
      L_Read : constant Loc_Setting.Reading := Loc_Setting.Read;
      A_Read : constant AutoTZ_Setting.Reading := AutoTZ_Setting.Read;
      L_OK   : Boolean := True;
   begin
      Loc := CuBit.Location.Default_Location;
      Auto_TZ := True;

      case L_Read.Kind is
         when Absent =>
            L_OK := True;
         when Present =>
            CuBit.Location.Decode (CuBit.Settings.Image (L_Read.Item), Loc, L_OK);
            if not L_OK then
               Loc := CuBit.Location.Default_Location;
            end if;
         when Denied | Invalid | Unavailable =>
            L_OK := False;
      end case;

      if A_Read.Kind = Present then
         declare
            Val : constant String := CuBit.Settings.Image (A_Read.Item);
         begin
            Auto_TZ := (Val /= "false" and then Val /= "0" and then Val /= "off");
         end;
      end if;

      Known := L_OK;
   end Load;

   procedure Store
     (Loc     : CuBit.Location.Location_Record;
      Auto_TZ : Boolean;
      Saved   : out Boolean)
   is
      S1, S2 : CuBit.Settings.Change_Outcome;
   begin
      Loc_Setting.Write (CuBit.Settings.To_Text (CuBit.Location.Encode (Loc)), S1);
      AutoTZ_Setting.Write
        (CuBit.Settings.To_Text (if Auto_TZ then "true" else "false"), S2);
      Saved := S1 = Done and then S2 = Done;
   end Store;
end Desktop_Location_Setting;
