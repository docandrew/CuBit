------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  WinAmp-inspired Music Player & Internet Radio model (music.app, APP-010.11)
--  built on CuBit.Audio_Codecs (APP-010.10): local FLAC/MP3/OGG/WAV playlist,
--  curated Icecast/SHOUTcast live streams with ICY StreamTitle updates, .m3u
--  export/import, 10-band EQ DSP, and live 16-band spectrum analyzer.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Audio_Codecs;

package Music_Model is
   package AC renames CuBit.Audio_Codecs;

   Max_Tracks   : constant Positive := 256;
   Max_Stations : constant Positive := 32;

   type Play_Status is (State_Stopped, State_Playing, State_Paused);
   type Source_Tab  is (Tab_Local_Library, Tab_Internet_Radio);

   type Track_Entry is record
      Active       : Boolean := False;
      Id           : Natural := 0;
      Title        : AC.Text_64;
      Artist       : AC.Text_64;
      Album        : AC.Text_64;
      Location     : AC.Text_128;
      File_Path    : String (1 .. 256) := [others => ' '];
      File_Path_Len : Natural range 0 .. 256 := 0;
      Format       : AC.Audio_Format := AC.Fmt_FLAC;
      Sample_Rate  : Natural := 44100;
      Bitrate_Kbps : Natural := 964;
      Duration_Sec : Natural := 0; -- 0 = live stream
      Is_Stream    : Boolean := False;
      Cover_Style  : Positive range 1 .. 4 := 1;
   end record;

   type Track_Array is array (1 .. Max_Tracks) of Track_Entry;
   type Index_Array is array (1 .. Max_Tracks) of Natural;

   type Radio_Station is record
      Active       : Boolean := False;
      Name         : AC.Text_64;
      Genre        : AC.Text_64;
      Stream_URL   : AC.Text_128;
      Format       : AC.Audio_Format := AC.Fmt_MP3;
      Bitrate_Kbps : Natural := 128;
      Now_Artist   : AC.Text_64;
      Now_Title    : AC.Text_64;
   end record;

   type Station_Array is array (1 .. Max_Stations) of Radio_Station;

   type Model_State is record
      Tracks        : Track_Array;
      Track_Count   : Natural := 0;

      --  Filtered playlist view
      Search_Query  : AC.Text_64;
      Visible       : Index_Array := [others => 0];
      Visible_Count : Natural := 0;
      Active_Track  : Natural := 0; -- 1 .. Track_Count

      Stations      : Station_Array;
      Station_Count : Natural := 0;
      Active_Tab    : Source_Tab := Tab_Local_Library;
      Active_Station : Natural := 0;
      Library_Dir   : String (1 .. 256) := [others => ' '];
      Library_Dir_Len : Natural range 0 .. 256 := 0;

      Status        : Play_Status := State_Playing;
      Position_Ms   : Natural := 0;
      Volume_Pct    : Natural range 0 .. 100 := 82;
      Muted         : Boolean := False;
      Balance       : Natural range 0 .. 100 := 50; -- 50 = Center
      Shuffle       : Boolean := False;
      Repeat        : Boolean := False;
      Show_EQ       : Boolean := True;
      Show_Playlist : Boolean := True;
      EQ_Auto       : Boolean := False;

      EQ            : AC.EQ_State;
      Spectrum      : AC.Spectrum_State;
      Synth_Phase   : Unsigned_32 := 0;
      Arp_Phase     : Unsigned_32 := 0;
      Mixer_Online  : Boolean := False;
      ICY_Connected : Boolean := False;
      Stream_Live   : Boolean := False;
      Revision      : Natural := 1;
   end record;

   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True);
   procedure Apply_Stream_Metadata
     (M      : in out Model_State;
      Artist : String;
      Title  : String);

   --  Transport controls
   procedure Play (M : in out Model_State);
   procedure Pause (M : in out Model_State);
   procedure Toggle_Play (M : in out Model_State);
   procedure Stop (M : in out Model_State);
   procedure Select_Track (M : in out Model_State; Track_Idx : Positive; Auto_Play : Boolean := True);
   procedure Next_Track (M : in out Model_State);
   procedure Prev_Track (M : in out Model_State);
   procedure Seek_To_Sec (M : in out Model_State; Sec : Natural);

   --  Internet Radio & Playlist operations
   procedure Tune_Station (M : in out Model_State; Station_Idx : Positive);
   procedure Add_Custom_Station
     (M     : in out Model_State;
      Name  : String;
      Genre : String;
      URL   : String;
      Added : out Boolean);
   procedure Remove_Station
     (M           : in out Model_State;
      Station_Idx : Positive;
      Removed     : out Boolean);
   procedure Clear_Stations (M : in out Model_State);
   procedure Parse_Stations_CCL
     (M            : in out Model_State;
      Text         : String;
      Replace      : Boolean := True;
      Loaded_Count : out Natural);
   procedure Format_Stations_CCL
     (M   : Model_State;
      Buf : out String;
      Len : out Natural);
   procedure Import_Stations_Text
     (M           : in out Model_State;
      Text        : String;
      Added_Count : out Natural);
   procedure Apply_ICY_Update (M : in out Model_State; Stream_Title_Payload : String);
   procedure Set_Search (M : in out Model_State; Query : String);
   procedure Clear_Playlist (M : in out Model_State);
   procedure Set_Library_Folder (M : in out Model_State; Path : String);
   procedure Add_Local_Track
     (M      : in out Model_State;
      Artist : String;
      Title  : String;
      Album  : String;
      Path   : String;
      Fmt    : AC.Audio_Format;
      SR     : Natural;
      Kbps   : Natural;
      Dur_S  : Natural);
   function Track_Path (T : Track_Entry) return String is
     (if T.File_Path_Len > 0 then T.File_Path (1 .. T.File_Path_Len)
      else AC.Image (T.Location));
   function Library_Folder (M : Model_State) return String is
     (if M.Library_Dir_Len > 0 then M.Library_Dir (1 .. M.Library_Dir_Len)
      else "@vmhost/");
   procedure Export_M3U (M : Model_State; Buf : out String; Len : out Natural);

   --  Advance playback by Delta_Ms, synthesize/process stereo PCM through
   --  the real 10-band EQ DSP and 16-band Spectrum Analyzer (optionally
   --  delivering stereo frames into Out_PCM for mixer.svc ring output).
   procedure Step_Audio
     (M          : in out Model_State;
      Delta_Ms   : Positive;
      Out_PCM    : out AC.PCM_Buffer;
      Frames_Out : out Natural);

   function Has_Active (M : Model_State) return Boolean is
     (M.Active_Track >= 1 and then M.Active_Track <= M.Track_Count
      and then M.Tracks (M.Active_Track).Active);

   function Format_MMSS (Sec : Natural) return String;
   function Total_Playlist_Sec (M : Model_State) return Natural;
end Music_Model;
