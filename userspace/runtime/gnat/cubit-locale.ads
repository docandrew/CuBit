------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical, SPARK-proved BCP-47 locale, keyboard layout, writing direction,
--  formatting, and core UI message catalog shared across installer.svc,
--  install.app, desktop.svc, osk.app, and CuBit.UI applications.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.Locale with Pure, SPARK_Mode is

   type Writing_Direction is (Direction_LTR, Direction_RTL);

   type Locale_ID is
     (Loc_en_US,
      Loc_en_GB,
      Loc_es_ES,
      Loc_fr_FR,
      Loc_de_DE,
      Loc_pt_BR,
      Loc_it_IT,
      Loc_pl_PL,
      Loc_sv_SE,
      Loc_el_GR,
      Loc_ru_RU,
      Loc_uk_UA,
      Loc_he_IL,
      Loc_ar_SA);

   Default_Locale : constant Locale_ID := Loc_en_US;

   type Keyboard_Layout is
     (KB_US_QWERTY,
      KB_UK_QWERTY,
      KB_ES_QWERTY,
      KB_FR_AZERTY,
      KB_DE_QWERTZ,
      KB_US_DVORAK,
      KB_US_COLEMAK,
      KB_EL_GREEK,
      KB_RU_JCUKEN);

   Default_Keyboard : constant Keyboard_Layout := KB_US_QWERTY;

   --  Core desktop & toolkit chrome message keys (localized with en-US fallback).
   type Message_Key is
     (Msg_Apps,
      Msg_Settings,
      Msg_Shut_Down,
      Msg_Lock_Seat,
      Msg_Apply,
      Msg_Revert,
      Msg_Hide,
      Msg_Region_And_Time,
      Msg_Language,
      Msg_Keyboard_Layout,
      Msg_Time_Zone,
      Msg_Writing_Direction,
      Msg_Direction_LTR,
      Msg_Direction_RTL,
      Msg_OSK_Title,
      Msg_OSK_Ready,
      Msg_OSK_Protected,
      Msg_OSK_Preview);

   --  Canonical BCP-47 tag (e.g. "en-US", "es-ES", "el-GR", "ru-RU", "ar-SA").
   function Tag (Loc : Locale_ID) return String
     with Post => Tag'Result'Length in 2 .. 16;

   --  Native display name (UTF-8 endonym for scripts in bundled IBM Plex;
   --  clear English + [RTL] tag for scripts awaiting optional font packs).
   function Display_Name (Loc : Locale_ID) return String
     with Post => Display_Name'Result'Length > 0;

   function Direction (Loc : Locale_ID) return Writing_Direction;
   function Default_Keyboard_Of (Loc : Locale_ID) return Keyboard_Layout;
   function Uses_24_Hour_Clock (Loc : Locale_ID) return Boolean;
   function Decimal_Separator (Loc : Locale_ID) return Character;
   function Thousands_Separator (Loc : Locale_ID) return Character;

   --  Parse a BCP-47 tag stored in system.ccl / config.svc.
   procedure Find_Locale
     (Code  : String;
      Found : out Boolean;
      Loc   : out Locale_ID);

   --  Canonical keyboard layout identifier (stored in desktop.input.keyboard-layout).
   function Keyboard_Tag (KB : Keyboard_Layout) return String
     with Post => Keyboard_Tag'Result'Length in 2 .. 24;

   function Keyboard_Name (KB : Keyboard_Layout) return String
     with Post => Keyboard_Name'Result'Length > 0;

   procedure Find_Keyboard
     (Code  : String;
      Found : out Boolean;
      KB    : out Keyboard_Layout);

   --  Validate that a raw text string is a safe ASCII identifier for
   --  system.locale / desktop.input.keyboard-layout / clock.time-zone.
   function Valid_Tag_Text (S : String; Max_Len : Positive) return Boolean;

   --  Resolve a localized UTF-8 string for Loc (falls back cleanly to en-US).
   function Text (Loc : Locale_ID; Key : Message_Key) return String
     with Post => Text'Result'Length > 0;

end CuBit.Locale;
