pragma Ada_2022;
with Ada.Text_IO;
with CuBit.Device_Identities;
with CuBit.Installer_Protocol;
with CuBit.Locale;
with Install_Wizard_Model;
with Compositor_Glyph_Layout;

procedure I18n_Tests is
   package Loc renames CuBit.Locale;
   package IP  renames CuBit.Installer_Protocol;
   package DId renames CuBit.Device_Identities;
   package M   renames Install_Wizard_Model;
   package GL  renames Compositor_Glyph_Layout;
   use type Loc.Locale_ID, Loc.Keyboard_Layout, Loc.Writing_Direction;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Name);
      end if;
   end Check;
begin
   --  1. Round-trip every locale tag & verify RTL metadata
   for L in Loc.Locale_ID loop
      declare
         Found : Boolean;
         Out_L : Loc.Locale_ID;
      begin
         Loc.Find_Locale (Loc.Tag (L), Found, Out_L);
         Check (Found and then Out_L = L, "locale round-trip " & Loc.Tag (L));
         Check (Loc.Display_Name (L)'Length > 0, "locale display name " & Loc.Tag (L));
      end;
   end loop;

   declare
      Found : Boolean;
      Out_L : Loc.Locale_ID;
   begin
      Loc.Find_Locale ("ES-es", Found, Out_L);
      Check (Found and then Out_L = Loc.Loc_es_ES, "locale lookup is case-insensitive");
      Loc.Find_Locale ("xx-INVALID", Found, Out_L);
      Check (not Found and then Out_L = Loc.Default_Locale, "unknown locale falls back to en-US");
   end;

   Check (Loc.Direction (Loc.Loc_ar_SA) = Loc.Direction_RTL, "ar-SA is RTL");
   Check (Loc.Direction (Loc.Loc_he_IL) = Loc.Direction_RTL, "he-IL is RTL");
   Check (Loc.Direction (Loc.Loc_en_US) = Loc.Direction_LTR, "en-US is LTR");
   Check (Loc.Direction (Loc.Loc_el_GR) = Loc.Direction_LTR, "el-GR is LTR");
   Check (Loc.Direction (Loc.Loc_ru_RU) = Loc.Direction_LTR, "ru-RU is LTR");

   --  2. Keyboard layout round-trip & pairing
   for K in Loc.Keyboard_Layout loop
      declare
         Found : Boolean;
         Out_K : Loc.Keyboard_Layout;
      begin
         Loc.Find_Keyboard (Loc.Keyboard_Tag (K), Found, Out_K);
         Check (Found and then Out_K = K, "keyboard round-trip " & Loc.Keyboard_Tag (K));
      end;
   end loop;
   Check (Loc.Default_Keyboard_Of (Loc.Loc_de_DE) = Loc.KB_DE_QWERTZ, "de-DE defaults to QWERTZ");
   Check (Loc.Default_Keyboard_Of (Loc.Loc_fr_FR) = Loc.KB_FR_AZERTY, "fr-FR defaults to AZERTY");
   Check (Loc.Default_Keyboard_Of (Loc.Loc_el_GR) = Loc.KB_EL_GREEK,  "el-GR defaults to Greek");
   Check (Loc.Default_Keyboard_Of (Loc.Loc_ru_RU) = Loc.KB_RU_JCUKEN, "ru-RU defaults to JCUKEN");

   --  3. Localized UI strings (Latin, Greek, Cyrillic + fallback)
   Check (Loc.Text (Loc.Loc_es_ES, Loc.Msg_Settings) = "Ajustes", "Spanish Settings label");
   Check (Loc.Text (Loc.Loc_de_DE, Loc.Msg_Settings) = "Einstellungen", "German Settings label");
   Check (Loc.Text (Loc.Loc_el_GR, Loc.Msg_Settings) = "Ρυθμίσεις", "Greek Settings label");
   Check (Loc.Text (Loc.Loc_ru_RU, Loc.Msg_Settings) = "Настройки", "Russian Settings label");
   Check (Loc.Text (Loc.Loc_it_IT, Loc.Msg_Settings) = "Settings", "Fallback Settings label");

   --  4. Installer_Protocol: Locale + Keyboard + Timezone round-trip & validation
   declare
      Req : IP.Install_Request :=
        (Disk               => 0,
         Confirmation       => (Model => DId.To_Text ("NVMe-Test"), Serial => DId.To_Text ("SER123")),
         Confirm_Blocks     => 100_000,
         Confirm_Block_Size => 512,
         Ratio              => 262_144,
         ESP_Size           => 512,
         Next_Boot          => IP.Normal_Boot,
         Length             => 13,
         Source             => "@cd:0/install" & [14 .. IP.Maximum_Source => ' '],
         Locale_Length      => 5,
         Locale             => "el-GR" & [6 .. IP.Maximum_Region_Text => ' '],
         Keyboard_Length    => 8,
         Keyboard           => "el-greek" & [9 .. IP.Maximum_Region_Text => ' '],
         Timezone_Length    => 13,
         Timezone           => "Europe/Berlin" & [14 .. IP.Maximum_Region_Text => ' ']);
      Wire : IP.Page := IP.Encode_Install (Req);
      Out_R : IP.Install_Request;
      OK : Boolean;
   begin
      IP.Decode_Install (Wire, Out_R, OK);
      Check (OK
             and then Out_R.Locale (1 .. Out_R.Locale_Length) = "el-GR"
             and then Out_R.Keyboard (1 .. Out_R.Keyboard_Length) = "el-greek"
             and then Out_R.Timezone (1 .. Out_R.Timezone_Length) = "Europe/Berlin",
             "Install_Request region round-trip");

      --  Inject quote/injection char into Locale -> MUST be rejected!
      Req.Locale (1 .. 5) := "en""US";
      Wire := IP.Encode_Install (Req);
      IP.Decode_Install (Wire, Out_R, OK);
      Check (not OK, "Install_Request rejects quote injection in Locale");
   end;

   --  5. Install_Wizard_Model catalog consistency
   for I in M.Language_Index loop
      Check (M.Locale_Tag (I)'Length in 2 .. 16, "wizard locale tag valid");
      Check (M.Language_Name (I)'Length > 0, "wizard language name valid");
   end loop;

   --  6. Compositor_Glyph_Layout accepts Greek/Cyrillic/Currency scalars
   Check (GL.Code_Of_Scalar (16#03A9#) = 16#03A9#, "Glyph_Layout accepts Greek Omega U+03A9");
   Check (GL.Code_Of_Scalar (16#0416#) = 16#0416#, "Glyph_Layout accepts Cyrillic Zhe U+0416");
   Check (GL.Code_Of_Scalar (16#20AC#) = 16#20AC#, "Glyph_Layout accepts Euro U+20AC");
   Check (GL.Code_Of_Scalar (16#D800#) = GL.Fallback_Code, "Glyph_Layout rejects surrogate U+D800");

   Ada.Text_IO.Put_Line ("i18n tests: passed=" & Passed'Image & " failed=" & Failed'Image);
   if Failed > 0 then
      raise Program_Error with "i18n tests failed";
   end if;
end I18n_Tests;
