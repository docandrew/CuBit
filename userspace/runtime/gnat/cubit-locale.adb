------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Locale with SPARK_Mode is

   function Tag (Loc : Locale_ID) return String is
     (case Loc is
         when Loc_en_US => "en-US",
         when Loc_en_GB => "en-GB",
         when Loc_es_ES => "es-ES",
         when Loc_fr_FR => "fr-FR",
         when Loc_de_DE => "de-DE",
         when Loc_pt_BR => "pt-BR",
         when Loc_it_IT => "it-IT",
         when Loc_pl_PL => "pl-PL",
         when Loc_sv_SE => "sv-SE",
         when Loc_el_GR => "el-GR",
         when Loc_ru_RU => "ru-RU",
         when Loc_uk_UA => "uk-UA",
         when Loc_he_IL => "he-IL",
         when Loc_ar_SA => "ar-SA");

   function Display_Name (Loc : Locale_ID) return String is
     (case Loc is
         when Loc_en_US => "English (United States)",
         when Loc_en_GB => "English (United Kingdom)",
         when Loc_es_ES => "Español (España)",
         when Loc_fr_FR => "Français (France)",
         when Loc_de_DE => "Deutsch (Deutschland)",
         when Loc_pt_BR => "Português (Brasil)",
         when Loc_it_IT => "Italiano (Italia)",
         when Loc_pl_PL => "Polski (Polska)",
         when Loc_sv_SE => "Svenska (Sverige)",
         when Loc_el_GR => "Ελληνικά (Ελλάδα)",
         when Loc_ru_RU => "Русский (Россия)",
         when Loc_uk_UA => "Українська (Україна)",
         when Loc_he_IL => "Hebrew (Israel) [RTL]",
         when Loc_ar_SA => "Arabic (Saudi Arabia) [RTL]");

   function Direction (Loc : Locale_ID) return Writing_Direction is
     (case Loc is
         when Loc_he_IL | Loc_ar_SA => Direction_RTL,
         when others                => Direction_LTR);

   function Default_Keyboard_Of (Loc : Locale_ID) return Keyboard_Layout is
     (case Loc is
         when Loc_en_US => KB_US_QWERTY,
         when Loc_en_GB => KB_UK_QWERTY,
         when Loc_es_ES => KB_ES_QWERTY,
         when Loc_fr_FR => KB_FR_AZERTY,
         when Loc_de_DE => KB_DE_QWERTZ,
         when Loc_el_GR => KB_EL_GREEK,
         when Loc_ru_RU | Loc_uk_UA => KB_RU_JCUKEN,
         when others    => KB_US_QWERTY);

   function Uses_24_Hour_Clock (Loc : Locale_ID) return Boolean is
     (Loc /= Loc_en_US);

   function Decimal_Separator (Loc : Locale_ID) return Character is
     (case Loc is
         when Loc_en_US | Loc_en_GB | Loc_he_IL | Loc_ar_SA => '.',
         when others => ',');

   function Thousands_Separator (Loc : Locale_ID) return Character is
     (case Loc is
         when Loc_en_US | Loc_en_GB | Loc_he_IL | Loc_ar_SA => ',',
         when Loc_fr_FR | Loc_pl_PL | Loc_sv_SE | Loc_ru_RU | Loc_uk_UA => ' ',
         when others => '.');

   function Same_ASCII_Ignore_Case (A, B : String) return Boolean;
   function Same_ASCII_Ignore_Case (A, B : String) return Boolean is
      function Lower (C : Character) return Character is
        (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if Lower (A (A'First + I)) /= Lower (B (B'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Same_ASCII_Ignore_Case;

   procedure Find_Locale
     (Code  : String;
      Found : out Boolean;
      Loc   : out Locale_ID)
   is
   begin
      Found := False;
      Loc := Default_Locale;
      for Candidate in Locale_ID loop
         if Same_ASCII_Ignore_Case (Code, Tag (Candidate)) then
            Found := True;
            Loc := Candidate;
            return;
         end if;
      end loop;
   end Find_Locale;

   function Keyboard_Tag (KB : Keyboard_Layout) return String is
     (case KB is
         when KB_US_QWERTY  => "us-qwerty",
         when KB_UK_QWERTY  => "uk-qwerty",
         when KB_ES_QWERTY  => "es-qwerty",
         when KB_FR_AZERTY  => "fr-azerty",
         when KB_DE_QWERTZ  => "de-qwertz",
         when KB_US_DVORAK  => "us-dvorak",
         when KB_US_COLEMAK => "us-colemak",
         when KB_EL_GREEK   => "el-greek",
         when KB_RU_JCUKEN  => "ru-jcuken");

   function Keyboard_Name (KB : Keyboard_Layout) return String is
     (case KB is
         when KB_US_QWERTY  => "US QWERTY (Default)",
         when KB_UK_QWERTY  => "UK QWERTY",
         when KB_ES_QWERTY  => "Español QWERTY",
         when KB_FR_AZERTY  => "Français AZERTY",
         when KB_DE_QWERTZ  => "Deutsch QWERTZ",
         when KB_US_DVORAK  => "US Dvorak",
         when KB_US_COLEMAK => "US Colemak",
         when KB_EL_GREEK   => "Ελληνικά (Greek)",
         when KB_RU_JCUKEN  => "Русский (ЙЦУКЕН)");

   procedure Find_Keyboard
     (Code  : String;
      Found : out Boolean;
      KB    : out Keyboard_Layout)
   is
   begin
      Found := False;
      KB := Default_Keyboard;
      for Candidate in Keyboard_Layout loop
         if Same_ASCII_Ignore_Case (Code, Keyboard_Tag (Candidate)) then
            Found := True;
            KB := Candidate;
            return;
         end if;
      end loop;
   end Find_Keyboard;

   function Valid_Tag_Text (S : String; Max_Len : Positive) return Boolean is
   begin
      if S'Length = 0 or else S'Length > Max_Len then
         return False;
      end if;
      for C of S loop
         if C not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '/' | '+' then
            return False;
         end if;
      end loop;
      return True;
   end Valid_Tag_Text;

   function English_Text (Key : Message_Key) return String;
   function English_Text (Key : Message_Key) return String is
     (case Key is
         when Msg_Apps              => "Apps",
         when Msg_Settings          => "Settings",
         when Msg_Shut_Down         => "Shut Down",
         when Msg_Lock_Seat         => "Lock",
         when Msg_Apply             => "Apply",
         when Msg_Revert            => "Revert",
         when Msg_Hide              => "Hide",
         when Msg_Region_And_Time   => "Region & Time",
         when Msg_Language          => "Language & Locale",
         when Msg_Keyboard_Layout   => "Keyboard Layout",
         when Msg_Time_Zone         => "Time Zone",
         when Msg_Writing_Direction => "Writing Direction",
         when Msg_Direction_LTR     => "Left-to-Right (LTR)",
         when Msg_Direction_RTL     => "Right-to-Left (RTL)",
         when Msg_OSK_Title         => "On-Screen Keyboard",
         when Msg_OSK_Ready         => "Input Method Ready",
         when Msg_OSK_Protected     => "Protected PIN/Password · No History",
         when Msg_OSK_Preview       => "Keyboard Preview");

   function Text (Loc : Locale_ID; Key : Message_Key) return String is
   begin
      case Loc is
         when Loc_es_ES =>
            return (case Key is
                       when Msg_Apps              => "Aplicaciones",
                       when Msg_Settings          => "Ajustes",
                       when Msg_Shut_Down         => "Apagar",
                       when Msg_Lock_Seat         => "Bloquear",
                       when Msg_Apply             => "Aplicar",
                       when Msg_Revert            => "Revertir",
                       when Msg_Hide              => "Ocultar",
                       when Msg_Region_And_Time   => "Región y Hora",
                       when Msg_Language          => "Idioma y Región",
                       when Msg_Keyboard_Layout   => "Teclado",
                       when Msg_Time_Zone         => "Zona Horaria",
                       when Msg_Writing_Direction => "Dirección",
                       when Msg_Direction_LTR     => "Izquierda a derecha (LTR)",
                       when Msg_Direction_RTL     => "Derecha a izquierda (RTL)",
                       when Msg_OSK_Title         => "Teclado en Pantalla",
                       when Msg_OSK_Ready         => "Teclado Listo",
                       when Msg_OSK_Protected     => "PIN/Clave Protegida · Sin Historial",
                       when Msg_OSK_Preview       => "Vista Previa");
         when Loc_fr_FR =>
            return (case Key is
                       when Msg_Apps              => "Applications",
                       when Msg_Settings          => "Paramètres",
                       when Msg_Shut_Down         => "Éteindre",
                       when Msg_Lock_Seat         => "Verrouiller",
                       when Msg_Apply             => "Appliquer",
                       when Msg_Revert            => "Rétablir",
                       when Msg_Hide              => "Masquer",
                       when Msg_Region_And_Time   => "Région et Heure",
                       when Msg_Language          => "Langue et Région",
                       when Msg_Keyboard_Layout   => "Clavier",
                       when Msg_Time_Zone         => "Fuseau Horaire",
                       when Msg_Writing_Direction => "Direction",
                       when Msg_Direction_LTR     => "Gauche à droite (LTR)",
                       when Msg_Direction_RTL     => "Droite à gauche (RTL)",
                       when Msg_OSK_Title         => "Clavier Visuel",
                       when Msg_OSK_Ready         => "Méthode de Saisie Prête",
                       when Msg_OSK_Protected     => "PIN/Mot de passe · Sans Historique",
                       when Msg_OSK_Preview       => "Aperçu Clavier");
         when Loc_de_DE =>
            return (case Key is
                       when Msg_Apps              => "Programme",
                       when Msg_Settings          => "Einstellungen",
                       when Msg_Shut_Down         => "Herunterfahren",
                       when Msg_Lock_Seat         => "Sperren",
                       when Msg_Apply             => "Anwenden",
                       when Msg_Revert            => "Zurücksetzen",
                       when Msg_Hide              => "Ausblenden",
                       when Msg_Region_And_Time   => "Region & Zeit",
                       when Msg_Language          => "Sprache & Region",
                       when Msg_Keyboard_Layout   => "Tastaturlayout",
                       when Msg_Time_Zone         => "Zeitzone",
                       when Msg_Writing_Direction => "Schreibrichtung",
                       when Msg_Direction_LTR     => "Links nach rechts (LTR)",
                       when Msg_Direction_RTL     => "Rechts nach links (RTL)",
                       when Msg_OSK_Title         => "Bildschirmtastatur",
                       when Msg_OSK_Ready         => "Eingabemethode Bereit",
                       when Msg_OSK_Protected     => "PIN/Passwort · Kein Verlauf",
                       when Msg_OSK_Preview       => "Tastaturvorschau");
         when Loc_el_GR =>
            return (case Key is
                       when Msg_Apps              => "Εφαρμογές",
                       when Msg_Settings          => "Ρυθμίσεις",
                       when Msg_Shut_Down         => "Τερματισμός",
                       when Msg_Lock_Seat         => "Κλείδωμα",
                       when Msg_Apply             => "Εφαρμογή",
                       when Msg_Revert            => "Επαναφορά",
                       when Msg_Hide              => "Απόκρυψη",
                       when Msg_Region_And_Time   => "Περιοχή & Ώρα",
                       when Msg_Language          => "Γλώσσα",
                       when Msg_Keyboard_Layout   => "Πληκτρολόγιο",
                       when Msg_Time_Zone         => "Ζώνη Ώρας",
                       when Msg_Writing_Direction => "Κατεύθυνση",
                       when Msg_Direction_LTR     => "Αριστερά προς δεξιά (LTR)",
                       when Msg_Direction_RTL     => "Δεξιά προς αριστερά (RTL)",
                       when Msg_OSK_Title         => "Πληκτρολόγιο Οθόνης",
                       when Msg_OSK_Ready         => "Έτοιμο",
                       when Msg_OSK_Protected     => "Προστατευμένο PIN · Χωρίς Ιστορικό",
                       when Msg_OSK_Preview       => "Προεπισκόπηση");
         when Loc_ru_RU =>
            return (case Key is
                       when Msg_Apps              => "Приложения",
                       when Msg_Settings          => "Настройки",
                       when Msg_Shut_Down         => "Выключить",
                       when Msg_Lock_Seat         => "Блокировка",
                       when Msg_Apply             => "Применить",
                       when Msg_Revert            => "Сбросить",
                       when Msg_Hide              => "Скрыть",
                       when Msg_Region_And_Time   => "Язык и Время",
                       when Msg_Language          => "Язык и Регион",
                       when Msg_Keyboard_Layout   => "Раскладка",
                       when Msg_Time_Zone         => "Часовой пояс",
                       when Msg_Writing_Direction => "Направление",
                       when Msg_Direction_LTR     => "Слева направо (LTR)",
                       when Msg_Direction_RTL     => "Справа налево (RTL)",
                       when Msg_OSK_Title         => "Экранная клавиатура",
                       when Msg_OSK_Ready         => "Ввод готов",
                       when Msg_OSK_Protected     => "Защищённый PIN · Без истории",
                       when Msg_OSK_Preview       => "Предпросмотр");
         when others =>
            return English_Text (Key);
      end case;
   end Text;

end CuBit.Locale;
