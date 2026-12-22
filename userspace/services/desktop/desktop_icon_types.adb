------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Stock_Icons;

package body Desktop_Icon_Types is
   package SI renames CuBit.UI.Stock_Icons;

   function Valid_Entry_Name (Name : String) return Boolean is
   begin
      if Name'Length = 0 or else Name'Length > 128 then
         return False;
      end if;
      if Name = "." or else Name = ".." then
         return False;
      end if;
      for Ch of Name loop
         if Ch = '/' or else Ch = '\' or else Character'Pos (Ch) < 32 or else Character'Pos (Ch) = 127 then
            return False;
         end if;
      end loop;
      return True;
   end Valid_Entry_Name;

   function Valid_Zone_Slug (Slug : String) return Boolean is
   begin
      if Slug'Length = 0 or else Slug'Length > 48 then
         return False;
      end if;
      for Ch of Slug loop
         if not (Ch in 'a' .. 'z' | '0' .. '9' | '-' | '_') then
            return False;
         end if;
      end loop;
      return True;
   end Valid_Zone_Slug;

   function Zone_Desktop_Dir (Slug : String) return String is
   begin
      if not Valid_Zone_Slug (Slug) then
         return "";
      end if;
      return "@system/zones/" & Slug & "/Desktop";
   end Zone_Desktop_Dir;

   function Safe_Child_Path (Desktop_Dir, Entry_Name : String) return String is
   begin
      if Desktop_Dir'Length = 0 or else not Valid_Entry_Name (Entry_Name) then
         return "";
      end if;
      if Desktop_Dir (Desktop_Dir'Last) = '/' then
         return Desktop_Dir & Entry_Name;
      end if;
      return Desktop_Dir & "/" & Entry_Name;
   end Safe_Child_Path;

   function Lower (S : String) return String is
      R : String (1 .. S'Length);
   begin
      for I in S'Range loop
         declare
            Ch : constant Character := S (I);
         begin
            R (I - S'First + 1) :=
              (if Ch in 'A' .. 'Z'
               then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
               else Ch);
         end;
      end loop;
      return R;
   end Lower;

   function Extension_Lower (Name : String) return String is
      Dot : Natural := 0;
   begin
      for I in reverse Name'Range loop
         if Name (I) = '.' then
            Dot := I;
            exit;
         end if;
      end loop;
      if Dot > Name'First and then Dot < Name'Last then
         return Lower (Name (Dot + 1 .. Name'Last));
      end if;
      return "";
   end Extension_Lower;

   function Stock_Ref_For_App (Icon : Desktop_Icons.Icon_ID; Program : String := "") return IC.Icon_Ref is
      use Desktop_Icons;
   begin
      if Program = "models.app" then
         return SI.Ai;
      end if;
      case Icon is
         when Start                => return SI.Cubit;
         when Workbench            => return SI.Workbench;
         when Console              => return SI.Console;
         when Logs                 => return SI.Logs;
         when Trace                => return SI.Trace;
         when Doom                 => return SI.Doom;
         when Devices              => return SI.Devices;
         when Files                => return SI.Files;
         when Gameboy              => return SI.Gameboy;
         when Settings             => return SI.Settings;
         when Inspector            => return SI.Inspector;
         when Mesa                 => return SI.Mesa;
         when Boot                 => return SI.Boot;
         when Power                => return SI.Power;
         when Text                 => return SI.Text;
         when Teapots              => return SI.Teapots;
         when Calculator           => return SI.Calculator;
         when Dictionary           => return SI.Dictionary;
         when Thesaurus            => return SI.Thesaurus;
         when Agent                => return SI.Agent;
         when Archive              => return SI.Archive;
         when Bible                => return SI.Bible;
         when Zones                => return SI.Zones;
         when Secrets              => return SI.Secrets;
         when Tasks                => return SI.Tasks;
         when Notes                => return SI.Notes;
         when Clock                => return SI.Clock;
         when Weather              => return SI.Weather;
         when Calendar             => return SI.Calendar;
         when Screenshot           => return SI.Screenshot;
         when Photos               => return SI.Photos;
         when Music                => return SI.Music;
         when Audio_Mixer          => return SI.Audio_Mixer;
         when Storage              => return SI.Storage;
         when Docs                 => return SI.Docs;
         when Video                => return SI.Video;
         when Signal               => return SI.Signal;
         when Mail                 => return SI.Mail;
         when Feeds                => return SI.Feeds;
         when OSK                  => return SI.Osk;
         when CuSSH                => return SI.Cussh;
         when Neon_Blast           => return SI.Neon_Blast;
         when Ladybird             => return SI.Ladybird;
         when Clipboard            => return SI.Clipboard;
         when others               => return SI.Executable;
      end case;
   end Stock_Ref_For_App;

   function Stock_Ref_For_File (Name : String; Is_Folder : Boolean) return IC.Icon_Ref is
      Ext : constant String := Extension_Lower (Name);
   begin
      if Is_Folder then
         return SI.Files;
      end if;
      if Ext = "ada" or else Ext = "ads" or else Ext = "adb" or else Ext = "gpr" then
         return SI.File_Ada;
      elsif Ext = "ccl" then
         return SI.File_Ccl;
      elsif Ext = "md" or else Ext = "markdown" then
         return SI.File_Md;
      elsif Ext = "txt" then
         return SI.File_Txt;
      elsif Ext = "pdf" then
         return SI.File_Pdf;
      elsif Ext = "png" or else Ext = "qoi" then
         return SI.File_Png;
      elsif Ext = "jpg" or else Ext = "jpeg" then
         return SI.File_Jpeg;
      elsif Ext = "gif" then
         return SI.File_Gif;
      elsif Ext = "svg" then
         return SI.File_Svg;
      elsif Ext = "cvif" then
         return SI.File_Cvif;
      elsif Ext = "mp3" or else Ext = "wav" or else Ext = "ogg" or else Ext = "flac" then
         return SI.File_Audio;
      elsif Ext = "mp4" or else Ext = "webm" or else Ext = "mkv" then
         return SI.File_Video;
      elsif Ext = "zip" then
         return SI.File_Zip;
      elsif Ext = "tar" or else Ext = "gz" or else Ext = "tgz" then
         return SI.File_Tar;
      elsif Ext = "json" then
         return SI.File_Json;
      elsif Ext = "xml" then
         return SI.File_Xml;
      elsif Ext = "html" or else Ext = "htm" then
         return SI.File_Html;
      elsif Ext = "css" then
         return SI.File_Css;
      elsif Ext = "csv" then
         return SI.File_Csv;
      elsif Ext = "py" then
         return SI.File_Py;
      elsif Ext = "sh" then
         return SI.File_Sh;
      elsif Ext = "log" then
         return SI.File_Log;
      elsif Ext = "gguf" then
         return SI.Model_File;
      elsif Ext = "doc" or else Ext = "docx" or else Ext = "rtf" then
         return SI.File_Doc;
      elsif Ext = "elf" or else Ext = "bin" then
         return SI.File_Bin;
      end if;
      return SI.File_Generic;
   end Stock_Ref_For_File;

   function Stock_Ref_For_Volume (Locator : String) return IC.Icon_Ref is
   begin
      if Locator'Length >= 4 and then Locator (Locator'First .. Locator'First + 3) = "@usb" then
         return SI.Usb_Plug;
      elsif Locator'Length >= 3 and then Locator (Locator'First .. Locator'First + 2) = "@cd" then
         return SI.Cdrom;
      elsif Locator'Length >= 5 and then Locator (Locator'First .. Locator'First + 4) = "@nvme" then
         return SI.Nvme;
      elsif Locator'Length >= 4 and then Locator (Locator'First .. Locator'First + 3) = "@ufs" then
         return SI.Ssd;
      elsif Locator'Length >= 4 and then Locator (Locator'First .. Locator'First + 3) = "@ata" then
         return SI.Hdd;
      end if;
      return SI.Storage;
   end Stock_Ref_For_Volume;

   function Default_Handler_For_File (Name : String; Is_Folder : Boolean) return String is
      Ext : constant String := Extension_Lower (Name);
   begin
      if Is_Folder then
         return "files.app";
      elsif Ext = "png" or else Ext = "jpg" or else Ext = "jpeg" or else Ext = "gif" or else Ext = "qoi" then
         return "photos.app";
      elsif Ext = "pdf" then
         return "docs.app";
      elsif Ext = "mp3" or else Ext = "wav" or else Ext = "ogg" or else Ext = "flac" then
         return "music.app";
      elsif Ext = "mp4" or else Ext = "webm" or else Ext = "mkv" then
         return "video.app";
      elsif Ext = "zip" or else Ext = "tar" or else Ext = "gz" or else Ext = "tgz" then
         return "archives.app";
      elsif Ext = "gguf" then
         return "models.app";
      end if;
      return "text.app";
   end Default_Handler_For_File;

end Desktop_Icon_Types;
