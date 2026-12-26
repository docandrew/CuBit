------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  WinAmp-inspired Music Player & Internet Radio model implementation.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Music_Model is
   use type AC.Audio_Format;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Format_MMSS (Sec : Natural) return String is
      M : constant Natural := Sec / 60;
      S : constant Natural := Sec mod 60;
   begin
      return (if M < 10 then "0" else "") & Trim_Nat (M) & ":"
             & (if S < 10 then "0" else "") & Trim_Nat (S);
   end Format_MMSS;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then return True;
      elsif Needle'Length > Haystack'Length then return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (I + J)) /= To_Lower (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then return True; end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   procedure Rebuild_Filter (M : in out Model_State) is
      Q : constant String := AC.Image (M.Search_Query);
   begin
      M.Visible_Count := 0;
      for I in 1 .. M.Track_Count loop
         if M.Tracks (I).Active then
            declare
               T : Track_Entry renames M.Tracks (I);
               Hit : constant Boolean :=
                 Q'Length = 0
                 or else Contains_CI (AC.Image (T.Title), Q)
                 or else Contains_CI (AC.Image (T.Artist), Q)
                 or else Contains_CI (AC.Image (T.Album), Q)
                 or else Contains_CI (AC.Format_Tag (T.Format), Q);
            begin
               if Hit then
                  M.Visible_Count := M.Visible_Count + 1;
                  M.Visible (M.Visible_Count) := I;
               end if;
            end;
         end if;
      end loop;
   end Rebuild_Filter;

   procedure Add_Track
     (M      : in out Model_State;
      Artist : String;
      Title  : String;
      Album  : String;
      Loc    : String;
      Fmt    : AC.Audio_Format;
      SR     : Natural;
      Kbps   : Natural;
      Dur_S  : Natural;
      Stream : Boolean;
      Cover  : Positive)
   is
   begin
      if M.Track_Count >= Max_Tracks then return; end if;
      M.Track_Count := M.Track_Count + 1;
      declare
         T : Track_Entry renames M.Tracks (M.Track_Count);
      begin
         T.Active := True;
         T.Id := M.Track_Count;
         AC.Set_Text (T.Artist, Artist);
         AC.Set_Text (T.Title, Title);
         AC.Set_Text (T.Album, Album);
         AC.Set_Text (T.Location, Loc);
         T.Format := Fmt;
         T.Sample_Rate := SR;
         T.Bitrate_Kbps := Kbps;
         T.Duration_Sec := Dur_S;
         T.Is_Stream := Stream;
         T.Cover_Style := (if Cover <= 4 then Cover else 1);
      end;
   end Add_Track;

   procedure Add_Station
     (M      : in out Model_State;
      Name   : String;
      Genre  : String;
      URL    : String;
      Fmt    : AC.Audio_Format;
      Kbps   : Natural;
      Artist : String;
      Title  : String)
   is
   begin
      if M.Station_Count >= Max_Stations then return; end if;
      M.Station_Count := M.Station_Count + 1;
      declare
         S : Radio_Station renames M.Stations (M.Station_Count);
      begin
         S.Active := True;
         AC.Set_Text (S.Name, Name);
         AC.Set_Text (S.Genre, Genre);
         AC.Set_Text (S.Stream_URL, URL);
         S.Format := Fmt;
         S.Bitrate_Kbps := Kbps;
         AC.Set_Text (S.Now_Artist, Artist);
         AC.Set_Text (S.Now_Title, Title);
      end;
   end Add_Station;

   procedure Initialize (M : out Model_State; Seed_Demo : Boolean := True) is
      Warm_PCM : AC.PCM_Buffer (0 .. 1023);
      Warm_F   : Natural := 0;
   begin
      M.Track_Count := 0;
      AC.Set_Text (M.Search_Query, "");
      M.Visible_Count := 0;
      M.Active_Track := 0;
      M.Station_Count := 0;
      M.Active_Tab := Tab_Internet_Radio;
      M.Active_Station := 0;
      M.Status := State_Stopped;
      M.Position_Ms := 0;
      M.Volume_Pct := 82;
      M.Muted := False;
      M.Balance := 50;
      M.Shuffle := False;
      M.Repeat := False;
      M.Show_EQ := True;
      M.EQ_Auto := False;
      AC.Reset_EQ (M.EQ);
      AC.Load_Preset (M.EQ, AC.Preset_Flat);
      M.Spectrum := (others => <>);
      M.Synth_Phase := 0;
      M.Arp_Phase := 0;
      M.Mixer_Online := False;
      M.ICY_Connected := False;
      M.Stream_Live := False;
      M.Revision := 1;

      if Seed_Demo then
         Add_Station (M, "Radio Paradise - Main Mix", "Eclectic Lossless FLAC",
                      "https://stream.radioparadise.com/flacm", AC.Fmt_FLAC, 1441,
                      "Radio Paradise", "Main Mix (Lossless FLAC)");
         Add_Station (M, "Radio Paradise - Mellow Mix", "Mellow & Acoustic FLAC",
                      "https://stream.radioparadise.com/mellow-flac", AC.Fmt_FLAC, 1441,
                      "Radio Paradise", "Mellow Mix (Lossless FLAC)");
         Add_Station (M, "Radio Paradise - Rock Mix", "Modern & Classic Rock FLAC",
                      "https://stream.radioparadise.com/rock-flac", AC.Fmt_FLAC, 1441,
                      "Radio Paradise", "Rock Mix (Lossless FLAC)");
         Add_Station (M, "SomaFM - Groove Salad", "Ambient / Downtempo",
                      "https://ice1.somafm.com/groovesalad-256-mp3", AC.Fmt_MP3, 256,
                      "SomaFM", "Groove Salad");
         M.Active_Tab := Tab_Internet_Radio;
         M.Status := State_Playing;
         M.Position_Ms := 167_000;
         AC.Load_Preset (M.EQ, AC.Preset_Rock);
         Add_Track (M, "Tycho", "Awake", "Awake", "@home/Music/tycho_awake.flac",
                    AC.Fmt_FLAC, 44100, 912, 283, False, 1);
         Add_Track (M, "Boards of Canada", "Roygbiv", "Music Has the Right to Children",
                    "@home/Music/boc_roygbiv.flac", AC.Fmt_FLAC, 44100, 845, 151, False, 2);
         Add_Track (M, "Daft Punk", "Veridis Quo", "Discovery",
                    "@home/Music/daft_punk_veridis_quo.flac", AC.Fmt_FLAC, 44100, 964, 345, False, 1);
         Add_Track (M, "Aphex Twin", "Windowlicker", "Windowlicker",
                    "@home/Music/aphex_windowlicker.flac", AC.Fmt_FLAC, 44100, 982, 367, False, 3);
         Add_Track (M, "Justice", "Genesis", "Cross",
                    "@home/Music/justice_genesis.mp3", AC.Fmt_MP3, 44100, 320, 234, False, 3);
         Add_Track (M, "Kavinsky", "Nightcall", "OutRun",
                    "@home/Music/kavinsky_nightcall.ogg", AC.Fmt_OGG_Vorbis, 48000, 192, 258, False, 1);
         Add_Track (M, "Royksopp", "Eple", "Melody A.M.",
                    "@home/Music/royksopp_eple.wav", AC.Fmt_WAV, 44100, 1411, 216, False, 2);
         Add_Track (M, "Com Truise", "Brokendate", "Galactic Melt",
                    "@home/Music/com_truise_brokendate.flac", AC.Fmt_FLAC, 44100, 938, 309, False, 1);
         Add_Track (M, "Massive Attack", "Teardrop", "Mezzanine",
                    "@home/Music/massive_attack_teardrop.flac", AC.Fmt_FLAC, 44100, 886, 329, False, 4);
         Add_Track (M, "SomaFM", "Groove Salad (Icecast)", "Ambient Downtempo",
                    "https://ice1.somafm.com/groove-128-mp3", AC.Fmt_MP3, 44100, 128, 0, True, 4);
         Add_Track (M, "Radio Paradise", "Main Mix (Lossless)", "Eclectic Rock",
                    "https://stream.radioparadise.com/flac", AC.Fmt_FLAC, 44100, 850, 0, True, 2);
         Add_Track (M, "M83", "Midnight City", "Hurry Up, We're Dreaming",
                    "@home/Music/m83_midnight_city.mp3", AC.Fmt_MP3, 44100, 320, 243, False, 1);

         Rebuild_Filter (M);
         M.Active_Track := 3;
         --  Warm spectrum analyzer with a few real audio steps so LCD opens alive!
         for K in 1 .. 6 loop
            Step_Audio (M, 30, Warm_PCM, Warm_F);
         end loop;
         M.Position_Ms := 167_000; -- crisp 02:47
      end if;
   end Initialize;

   procedure Play (M : in out Model_State) is
   begin
      if M.Active_Track = 0 and then M.Visible_Count > 0 then
         M.Active_Track := M.Visible (1);
      end if;
      if Has_Active (M) then
         M.Status := State_Playing;
         M.Revision := M.Revision + 1;
      end if;
   end Play;

   procedure Pause (M : in out Model_State) is
   begin
      if M.Status = State_Playing then
         M.Status := State_Paused;
         M.Revision := M.Revision + 1;
      end if;
   end Pause;

   procedure Toggle_Play (M : in out Model_State) is
   begin
      if M.Status = State_Playing then
         Pause (M);
      else
         Play (M);
      end if;
   end Toggle_Play;

   procedure Stop (M : in out Model_State) is
   begin
      M.Status := State_Stopped;
      M.Position_Ms := 0;
      M.Spectrum := (others => <>);
      M.Revision := M.Revision + 1;
   end Stop;

   procedure Select_Track (M : in out Model_State; Track_Idx : Positive; Auto_Play : Boolean := True) is
   begin
      if Track_Idx <= M.Track_Count and then M.Tracks (Track_Idx).Active then
         M.Active_Track := Track_Idx;
         M.Position_Ms := 0;
         M.ICY_Connected := M.Tracks (Track_Idx).Is_Stream;
         if Auto_Play then
            M.Status := State_Playing;
         end if;
         M.Revision := M.Revision + 1;
      end if;
   end Select_Track;

   procedure Next_Track (M : in out Model_State) is
   begin
      if M.Visible_Count = 0 then return; end if;
      if M.Shuffle and then M.Visible_Count > 1 then
         declare
            Pick : constant Positive :=
              Positive (((Natural (M.Synth_Phase) + M.Revision * 7 + M.Active_Track * 3) mod M.Visible_Count) + 1);
         begin
            Select_Track (M, M.Visible (Pick), Auto_Play => (M.Status = State_Playing));
            return;
         end;
      end if;
      for V_I in 1 .. M.Visible_Count loop
         if M.Visible (V_I) = M.Active_Track then
            if V_I < M.Visible_Count then
               Select_Track (M, M.Visible (V_I + 1), Auto_Play => (M.Status = State_Playing));
            else
               Select_Track (M, M.Visible (1), Auto_Play => (M.Status = State_Playing));
            end if;
            return;
         end if;
      end loop;
      Select_Track (M, M.Visible (1), Auto_Play => (M.Status = State_Playing));
   end Next_Track;

   procedure Prev_Track (M : in out Model_State) is
   begin
      if M.Visible_Count = 0 then return; end if;
      for V_I in 1 .. M.Visible_Count loop
         if M.Visible (V_I) = M.Active_Track then
            if V_I > 1 then
               Select_Track (M, M.Visible (V_I - 1), Auto_Play => (M.Status = State_Playing));
            else
               Select_Track (M, M.Visible (M.Visible_Count), Auto_Play => (M.Status = State_Playing));
            end if;
            return;
         end if;
      end loop;
      Select_Track (M, M.Visible (1), Auto_Play => (M.Status = State_Playing));
   end Prev_Track;

   procedure Seek_To_Sec (M : in out Model_State; Sec : Natural) is
   begin
      if not Has_Active (M) then return; end if;
      declare
         Dur : constant Natural := M.Tracks (M.Active_Track).Duration_Sec;
      begin
         if Dur > 0 then
            M.Position_Ms := Natural'Min (Dur, Sec) * 1000;
            M.Revision := M.Revision + 1;
         end if;
      end;
   end Seek_To_Sec;

   procedure Tune_Station (M : in out Model_State; Station_Idx : Positive) is
   begin
      if Station_Idx > M.Station_Count or else not M.Stations (Station_Idx).Active then
         return;
      end if;
      M.Active_Station := Station_Idx;
      M.Active_Tab := Tab_Internet_Radio;
      declare
         S : Radio_Station renames M.Stations (Station_Idx);
         Found : Natural := 0;
      begin
         for I in 1 .. M.Track_Count loop
            if M.Tracks (I).Active and then AC.Image (M.Tracks (I).Location) = AC.Image (S.Stream_URL) then
               Found := I;
               exit;
            end if;
         end loop;
         if Found = 0 then
            Add_Track (M, AC.Image (S.Now_Artist), AC.Image (S.Now_Title), AC.Image (S.Name),
                       AC.Image (S.Stream_URL), S.Format, 44100, S.Bitrate_Kbps, 0, True, 4);
            Found := M.Track_Count;
            Rebuild_Filter (M);
         else
            AC.Set_Text (M.Tracks (Found).Artist, AC.Image (S.Now_Artist));
            AC.Set_Text (M.Tracks (Found).Title, AC.Image (S.Now_Title));
            AC.Set_Text (M.Tracks (Found).Album, AC.Image (S.Name));
         end if;
         M.Active_Track := Found;
         M.Position_Ms := 0;
         M.Status := State_Playing;
         M.ICY_Connected := True;
         M.Revision := M.Revision + 1;
      end;
   end Tune_Station;

   function Trim_WS (S : String) return String is
      F : Natural := S'First;
      L : Natural := S'Last;
   begin
      while F <= L and then (S (F) = ' ' or else S (F) = ASCII.HT or else S (F) = ASCII.CR or else S (F) = ASCII.LF) loop
         F := F + 1;
      end loop;
      while L >= F and then (S (L) = ' ' or else S (L) = ASCII.HT or else S (L) = ASCII.CR or else S (L) = ASCII.LF) loop
         L := L - 1;
      end loop;
      if F > L then
         return "";
      end if;
      return S (F .. L);
   end Trim_WS;

   function Guess_Stream_Format (URL : String) return AC.Audio_Format is
   begin
      if Contains_CI (URL, "flac") then
         return AC.Fmt_FLAC;
      elsif Contains_CI (URL, ".ogg") or else Contains_CI (URL, "vorbis") then
         return AC.Fmt_OGG_Vorbis;
      else
         return AC.Fmt_MP3;
      end if;
   end Guess_Stream_Format;

   function Guess_Stream_Bitrate (URL : String; Fmt : AC.Audio_Format) return Natural is
   begin
      if Fmt = AC.Fmt_FLAC then
         return 1441;
      elsif Contains_CI (URL, "320") then
         return 320;
      elsif Contains_CI (URL, "256") then
         return 256;
      elsif Contains_CI (URL, "192") then
         return 192;
      else
         return 128;
      end if;
   end Guess_Stream_Bitrate;

   procedure Add_Custom_Station
     (M     : in out Model_State;
      Name  : String;
      Genre : String;
      URL   : String;
      Added : out Boolean)
   is
      Clean_URL   : constant String := Trim_WS (URL);
      Clean_Name  : constant String := Trim_WS (Name);
      Clean_Genre : constant String := Trim_WS (Genre);
      Fmt         : AC.Audio_Format;
      Kbps        : Natural;
   begin
      Added := False;
      if M.Station_Count >= Max_Stations then
         return;
      end if;
      if Clean_URL'Length < 10
        or else Clean_URL (Clean_URL'First .. Clean_URL'First + 7) /= "https://"
      then
         return;
      end if;
      --  Deduplicate by URL.
      for I in 1 .. M.Station_Count loop
         if M.Stations (I).Active and then AC.Image (M.Stations (I).Stream_URL) = Clean_URL then
            return;
         end if;
      end loop;
      Fmt  := Guess_Stream_Format (Clean_URL);
      Kbps := Guess_Stream_Bitrate (Clean_URL, Fmt);
      declare
         Final_Name  : constant String :=
           (if Clean_Name'Length > 0 then Clean_Name else Clean_URL (Clean_URL'First + 8 .. Clean_URL'Last));
         Final_Genre : constant String :=
           (if Clean_Genre'Length > 0 then Clean_Genre else "Internet Radio");
      begin
         Add_Station (M, Final_Name, Final_Genre, Clean_URL, Fmt, Kbps, Final_Name, Final_Genre);
         M.Revision := M.Revision + 1;
         Added := True;
      end;
   end Add_Custom_Station;

   procedure Remove_Station
     (M           : in out Model_State;
      Station_Idx : Positive;
      Removed     : out Boolean)
   is
   begin
      Removed := False;
      if Station_Idx > M.Station_Count or else M.Station_Count = 0 then
         return;
      end if;
      for I in Station_Idx .. M.Station_Count - 1 loop
         M.Stations (I) := M.Stations (I + 1);
      end loop;
      M.Stations (M.Station_Count).Active := False;
      M.Station_Count := M.Station_Count - 1;
      if M.Active_Station = Station_Idx then
         M.Active_Station := 0;
      elsif M.Active_Station > Station_Idx then
         M.Active_Station := M.Active_Station - 1;
      end if;
      M.Revision := M.Revision + 1;
      Removed := True;
   end Remove_Station;

   procedure Clear_Stations (M : in out Model_State) is
   begin
      for I in 1 .. Max_Stations loop
         M.Stations (I).Active := False;
      end loop;
      M.Station_Count  := 0;
      M.Active_Station := 0;
      M.Revision       := M.Revision + 1;
   end Clear_Stations;

   procedure Parse_Stations_CCL
     (M            : in out Model_State;
      Text         : String;
      Replace      : Boolean := True;
      Loaded_Count : out Natural)
   is
      Pos : Natural := Text'First;

      procedure Skip_WS_And_Comments is
      begin
         while Pos <= Text'Last loop
            if Text (Pos) = '#' then
               while Pos <= Text'Last and then Text (Pos) /= ASCII.LF loop
                  Pos := Pos + 1;
               end loop;
            elsif Text (Pos) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF then
               Pos := Pos + 1;
            else
               exit;
            end if;
         end loop;
      end Skip_WS_And_Comments;

      procedure Read_Quoted (Dst : out String; Len : out Natural; OK : out Boolean) is
      begin
         Dst := [others => ' '];
         Len := 0;
         OK  := False;
         Skip_WS_And_Comments;
         if Pos > Text'Last or else Text (Pos) /= '"' then
            return;
         end if;
         Pos := Pos + 1;
         while Pos <= Text'Last loop
            if Text (Pos) = '\' and then Pos < Text'Last then
               Pos := Pos + 1;
               if Len < Dst'Length then
                  Len := Len + 1;
                  Dst (Dst'First + Len - 1) := Text (Pos);
               end if;
               Pos := Pos + 1;
            elsif Text (Pos) = '"' then
               Pos := Pos + 1;
               OK := True;
               return;
            else
               if Len < Dst'Length then
                  Len := Len + 1;
                  Dst (Dst'First + Len - 1) := Text (Pos);
               end if;
               Pos := Pos + 1;
            end if;
         end loop;
      end Read_Quoted;

      procedure Read_Int (Val : out Natural; OK : out Boolean) is
      begin
         Val := 0;
         OK  := False;
         Skip_WS_And_Comments;
         while Pos <= Text'Last and then Text (Pos) in '0' .. '9' loop
            OK := True;
            if Val < 100_000 then
               Val := Val * 10 + (Character'Pos (Text (Pos)) - Character'Pos ('0'));
            end if;
            Pos := Pos + 1;
         end loop;
      end Read_Int;

      function Match_At (Idx : Natural; Word : String) return Boolean is
        (Idx + Word'Length - 1 <= Text'Last
         and then Text (Idx .. Idx + Word'Length - 1) = Word);

      procedure Parse_One_Station (Got : out Boolean) is
         S_Name   : String (1 .. 64) := [others => ' '];
         S_NLen   : Natural := 0;
         S_Genre  : String (1 .. 64) := [others => ' '];
         S_GLen   : Natural := 0;
         S_URL    : String (1 .. 128) := [others => ' '];
         S_ULen   : Natural := 0;
         S_Fmt    : String (1 .. 16) := [others => ' '];
         S_FLen   : Natural := 0;
         S_Kbps   : Natural := 0;
         Field_OK : Boolean := False;
         pragma Warnings (Off, Field_OK);
         Fmt      : AC.Audio_Format := AC.Fmt_MP3;
         Kbps     : Natural := 128;
      begin
         Got := False;
         --  Read key => value pairs until closing ')'
         while Pos <= Text'Last loop
            Skip_WS_And_Comments;
            exit when Pos > Text'Last;
            if Text (Pos) = ')' then
               Pos := Pos + 1;
               exit;
            end if;
            declare
               K_Start : constant Natural := Pos;
            begin
               while Pos <= Text'Last and then Text (Pos) in 'a' .. 'z' | 'A' .. 'Z' | '_' | '-' loop
                  Pos := Pos + 1;
               end loop;
               declare
                  Key : constant String := Text (K_Start .. Pos - 1);
               begin
                  Skip_WS_And_Comments;
                  if Match_At (Pos, "=>") then
                     Pos := Pos + 2;
                     if Key = "name" then
                        Read_Quoted (S_Name, S_NLen, Field_OK);
                     elsif Key = "genre" then
                        Read_Quoted (S_Genre, S_GLen, Field_OK);
                     elsif Key = "url" then
                        Read_Quoted (S_URL, S_ULen, Field_OK);
                     elsif Key = "format" then
                        Read_Quoted (S_Fmt, S_FLen, Field_OK);
                     elsif Key = "bitrate" then
                        Read_Int (S_Kbps, Field_OK);
                     else
                        --  Skip unknown field value cleanly
                        Skip_WS_And_Comments;
                        if Pos <= Text'Last and then Text (Pos) = '"' then
                           declare
                              Skip_B : String (1 .. 64);
                              Skip_L : Natural;
                           begin
                              Read_Quoted (Skip_B, Skip_L, Field_OK);
                              pragma Unreferenced (Skip_B, Skip_L);
                           end;
                        else
                           while Pos <= Text'Last and then Text (Pos) not in ' ' | ASCII.HT | ASCII.CR | ASCII.LF | ')' loop
                              Pos := Pos + 1;
                           end loop;
                        end if;
                     end if;
                  else
                     Pos := Pos + 1;
                  end if;
               end;
            end;
         end loop;

         if S_ULen >= 10 and then S_URL (1 .. 8) = "https://" and then M.Station_Count < Max_Stations then
            --  Deduplicate by URL
            for I in 1 .. M.Station_Count loop
               if M.Stations (I).Active and then AC.Image (M.Stations (I).Stream_URL) = S_URL (1 .. S_ULen) then
                  return;
               end if;
            end loop;
            if S_FLen > 0 and then Contains_CI (S_Fmt (1 .. S_FLen), "flac") then
               Fmt := AC.Fmt_FLAC;
            elsif S_FLen > 0 and then Contains_CI (S_Fmt (1 .. S_FLen), "ogg") then
               Fmt := AC.Fmt_OGG_Vorbis;
            elsif S_FLen > 0 and then Contains_CI (S_Fmt (1 .. S_FLen), "mp3") then
               Fmt := AC.Fmt_MP3;
            else
               Fmt := Guess_Stream_Format (S_URL (1 .. S_ULen));
            end if;
            Kbps := (if S_Kbps > 0 then S_Kbps else Guess_Stream_Bitrate (S_URL (1 .. S_ULen), Fmt));
            declare
               Nm : constant String := (if S_NLen > 0 then S_Name (1 .. S_NLen) else S_URL (9 .. S_ULen));
               Gn : constant String := (if S_GLen > 0 then S_Genre (1 .. S_GLen) else "Internet Radio");
            begin
               Add_Station (M, Nm, Gn, S_URL (1 .. S_ULen), Fmt, Kbps, Nm, Gn);
               Got := True;
            end;
         end if;
      end Parse_One_Station;

      Got : Boolean := False;
   begin
      Loaded_Count := 0;
      if Replace then
         Clear_Stations (M);
      end if;

      while Pos <= Text'Last loop
         Skip_WS_And_Comments;
         exit when Pos > Text'Last;
         if Text (Pos) = '(' then
            Pos := Pos + 1;
            Skip_WS_And_Comments;
            if Match_At (Pos, "Radio_Station")
              and then (Pos + 13 > Text'Last or else Text (Pos + 13) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF)
            then
               Pos := Pos + 13;
               Parse_One_Station (Got);
               if Got then
                  Loaded_Count := Loaded_Count + 1;
               end if;
            end if;
         else
            Pos := Pos + 1;
         end if;
      end loop;
      if Loaded_Count > 0 then
         M.Revision := M.Revision + 1;
      end if;
   end Parse_Stations_CCL;

   procedure Format_Stations_CCL
     (M   : Model_State;
      Buf : out String;
      Len : out Natural)
   is
      procedure App (S : String) is
      begin
         for Ch of S loop
            exit when Len >= Buf'Length;
            Len := Len + 1;
            Buf (Buf'First + Len - 1) := Ch;
         end loop;
      end App;

      procedure App_Quoted (S : String) is
      begin
         App ("""");
         for Ch of S loop
            if Ch = '"' or else Ch = '\' then
               App ("\");
            end if;
            if Ch /= ASCII.CR and then Ch /= ASCII.LF then
               App ([1 => Ch]);
            end if;
         end loop;
         App ("""");
      end App_Quoted;
   begin
      Buf := [others => ' '];
      Len := 0;
      App ("(Radio_Stations stations => [" & ASCII.LF);
      for I in 1 .. M.Station_Count loop
         if M.Stations (I).Active then
            declare
               S : Radio_Station renames M.Stations (I);
               F : constant String :=
                 (case S.Format is
                     when AC.Fmt_FLAC       => "FLAC",
                     when AC.Fmt_OGG_Vorbis => "OGG",
                     when others            => "MP3");
            begin
               App ("  (Radio_Station name => ");
               App_Quoted (AC.Image (S.Name));
               App (" genre => ");
               App_Quoted (AC.Image (S.Genre));
               App (" format => ");
               App_Quoted (F);
               App (" bitrate => " & Trim_Nat (S.Bitrate_Kbps) & " url => ");
               App_Quoted (AC.Image (S.Stream_URL));
               App (")" & ASCII.LF);
            end;
         end if;
      end loop;
      App ("])" & ASCII.LF);
   end Format_Stations_CCL;

   procedure Import_Stations_Text
     (M           : in out Model_State;
      Text        : String;
      Added_Count : out Natural)
   is
      Items : AC.Playlist_Array;
      Cnt   : Natural := 0;
      Ok    : Boolean := False;
   begin
      Added_Count := 0;
      if Contains_CI (Text, "Radio_Station") then
         Parse_Stations_CCL (M, Text, Replace => False, Loaded_Count => Added_Count);
         return;
      end if;
      if Contains_CI (Text, "[playlist]") then
         AC.Parse_PLS (Text, Items, Cnt);
      else
         AC.Parse_M3U (Text, Items, Cnt);
      end if;
      for I in 1 .. Cnt loop
         Add_Custom_Station
           (M, AC.Image (Items (I).Title), "Imported Stream", AC.Image (Items (I).Location), Ok);
         if Ok then
            Added_Count := Added_Count + 1;
         end if;
      end loop;
   end Import_Stations_Text;

   procedure Apply_Stream_Metadata
     (M      : in out Model_State;
      Artist : String;
      Title  : String)
   is
   begin
      if Has_Active (M) then
         if Artist'Length > 0 then
            AC.Set_Text (M.Tracks (M.Active_Track).Artist, Artist);
         end if;
         if Title'Length > 0 then
            AC.Set_Text (M.Tracks (M.Active_Track).Title, Title);
         end if;
         M.Revision := M.Revision + 1;
      end if;
   end Apply_Stream_Metadata;

   procedure Apply_ICY_Update (M : in out Model_State; Stream_Title_Payload : String) is
      Art, Tit : AC.Text_64;
      Found    : Boolean := False;
   begin
      AC.Parse_ICY_Stream_Title (Stream_Title_Payload, Art, Tit, Found);
      if Found and then Has_Active (M) then
         if Art.Len > 0 then
            M.Tracks (M.Active_Track).Artist := Art;
         end if;
         if Tit.Len > 0 then
            M.Tracks (M.Active_Track).Title := Tit;
         end if;
         M.Revision := M.Revision + 1;
      end if;
   end Apply_ICY_Update;

   procedure Set_Search (M : in out Model_State; Query : String) is
   begin
      AC.Set_Text (M.Search_Query, Query);
      Rebuild_Filter (M);
      M.Revision := M.Revision + 1;
   end Set_Search;

   procedure Clear_Playlist (M : in out Model_State) is
   begin
      for I in 1 .. Max_Tracks loop
         M.Tracks (I).Active := False;
      end loop;
      M.Track_Count := 0;
      M.Visible_Count := 0;
      M.Active_Track := 0;
      Stop (M);
   end Clear_Playlist;

   procedure Set_Library_Folder (M : in out Model_State; Path : String) is
      N : constant Natural := Natural'Min (Path'Length, M.Library_Dir'Length);
   begin
      M.Library_Dir := [others => ' '];
      if N > 0 then
         M.Library_Dir (1 .. N) := Path (Path'First .. Path'First + N - 1);
      end if;
      M.Library_Dir_Len := N;
      M.Revision := M.Revision + 1;
   end Set_Library_Folder;

   procedure Add_Local_Track
     (M      : in out Model_State;
      Artist : String;
      Title  : String;
      Album  : String;
      Path   : String;
      Fmt    : AC.Audio_Format;
      SR     : Natural;
      Kbps   : Natural;
      Dur_S  : Natural)
   is
      N : constant Natural := Natural'Min (Path'Length, 256);
   begin
      if M.Track_Count >= Max_Tracks then
         return;
      end if;
      Add_Track
        (M      => M,
         Artist => Artist,
         Title  => Title,
         Album  => Album,
         Loc    => Path,
         Fmt    => Fmt,
         SR     => SR,
         Kbps   => Kbps,
         Dur_S  => Dur_S,
         Stream => False,
         Cover  => (M.Track_Count mod 4) + 1);
      M.Tracks (M.Track_Count).File_Path := [others => ' '];
      if N > 0 then
         M.Tracks (M.Track_Count).File_Path (1 .. N) :=
           Path (Path'First .. Path'First + N - 1);
      end if;
      M.Tracks (M.Track_Count).File_Path_Len := N;
      Rebuild_Filter (M);
      M.Revision := M.Revision + 1;
   end Add_Local_Track;

   procedure Export_M3U (M : Model_State; Buf : out String; Len : out Natural) is
      procedure App (S : String) is
      begin
         for Ch of S loop
            exit when Len >= Buf'Last;
            Len := Len + 1;
            Buf (Len) := Ch;
         end loop;
      end App;
   begin
      Buf := [others => ' '];
      Len := 0;
      App ("#EXTM3U" & ASCII.LF);
      for I in 1 .. M.Track_Count loop
         if M.Tracks (I).Active then
            declare
               T : Track_Entry renames M.Tracks (I);
               Dur_S : constant String :=
                 (if T.Is_Stream then "-1" else Trim_Nat (T.Duration_Sec));
            begin
               App ("#EXTINF:" & Dur_S & "," & AC.Image (T.Artist) & " - " & AC.Image (T.Title) & ASCII.LF);
               App (AC.Image (T.Location) & ASCII.LF);
            end;
         end if;
      end loop;
   end Export_M3U;

   --  Smooth pure-integer parabolic sine approximation (-16384 .. +16384)
   --  Zero harsh aliasing, warm electric-piano / ambient synth timbre at 48 kHz.
   function Warm_Sine (Phase : Unsigned_32) return Integer_32 is
      P : constant Integer_32 := Integer_32 (Shift_Right (Phase, 18) and 16#3FFF#);
      --  Fold 0..16383 into signed -4096..+4096 half-waves
      X : constant Integer_32 := (if P < 8192 then P - 4096 else 12288 - P);
      --  Parabolic approximation: y = 4*x*(1 - |x|) scaled to +/-16384
      U : constant Integer_32 := (if P < 8192 then P else P - 8192); -- 0 .. 8191
      Par : constant Integer_32 := (U * (8192 - U)) / 1024;           -- 0 .. 16384
   begin
      pragma Unreferenced (X);
      return (if P < 8192 then Par else -Par);
   end Warm_Sine;

   procedure Step_Audio
     (M          : in out Model_State;
      Delta_Ms   : Positive;
      Out_PCM    : out AC.PCM_Buffer;
      Frames_Out : out Natural)
   is
      Target_Frames : constant Natural :=
        Natural'Min (Out_PCM'Length / 2, Natural'Min (2048, (Delta_Ms * 48)));
      --  48 kHz phase increments (freq_hz * 2^32 / 48000) for a warm Fmaj7 / Cmaj9 chill progression
      type Chord_Steps is array (0 .. 7) of Unsigned_32;
      Bass_Inc : constant Chord_Steps :=
        [11_720_000, 11_720_000, 14_766_000, 14_766_000,   -- C2 -> E2
         15_644_000, 15_644_000, 13_155_000, 17_560_000];  -- F2 -> D2 -> G2
      Arp_Inc  : constant Chord_Steps :=
        [35_120_000, 44_250_000, 52_620_000, 66_300_000,   -- G3, B3, D4, F#4
         59_060_000, 46_880_000, 52_620_000, 70_240_000];  -- E4, C4, D4, G4
   begin
      Frames_Out := 0;
      if M.Status /= State_Playing or else not Has_Active (M) then
         AC.Decay_Spectrum (M.Spectrum);
         return;
      end if;

      --  Advance playback clock & track progression
      declare
         T : Track_Entry renames M.Tracks (M.Active_Track);
      begin
         M.Position_Ms := M.Position_Ms + Delta_Ms;
         if not T.Is_Stream and then T.Duration_Sec > 0
           and then M.Position_Ms >= T.Duration_Sec * 1000
         then
            if M.Repeat then
               M.Position_Ms := 0;
            else
               Next_Track (M);
            end if;
         end if;
      end;

      --  Generate warm stereo chill-synth chord + arpeggio with gentle envelope
      declare
         Step_Idx : constant Natural := ((M.Position_Ms / 500) + M.Active_Track) mod 8;
         Sub_Ms   : constant Natural := M.Position_Ms mod 500;
         Env_Pct  : constant Integer_32 :=
           (if Sub_Ms < 40 then Integer_32 (30 + (Sub_Ms * 70) / 40)
            else Integer_32 (100 - ((Sub_Ms - 40) * 45) / 460));
         Base_Inc : constant Unsigned_32 := Bass_Inc (Step_Idx);
         Mid_Inc  : constant Unsigned_32 := Arp_Inc (Step_Idx);
         Ph       : Unsigned_32 := M.Synth_Phase;
         APh      : Unsigned_32 := M.Arp_Phase;
      begin
         for F in 0 .. Target_Frames - 1 loop
            declare
               S_Bass : constant Integer_32 := Warm_Sine (Ph);
               S_Pad  : constant Integer_32 := Warm_Sine (Ph * 2 + 16#2000_0000#) / 2;
               S_Arp  : constant Integer_32 := (Warm_Sine (APh) * Env_Pct) / 220;
               S_Shim : constant Integer_32 := (Warm_Sine (APh * 2) * Env_Pct) / 480;
               L      : constant Integer_32 := (S_Bass * 5 + S_Pad * 4 + S_Arp * 5 + S_Shim * 3) / 14;
               R      : constant Integer_32 := (S_Bass * 5 + S_Pad * 4 + S_Arp * 4 - S_Shim * 3) / 14;
            begin
               Out_PCM (Out_PCM'First + F * 2)     := Integer_16 (Integer_32'Max (-32767, Integer_32'Min (32767, L)));
               Out_PCM (Out_PCM'First + F * 2 + 1) := Integer_16 (Integer_32'Max (-32767, Integer_32'Min (32767, R)));
               Ph := Ph + Base_Inc;
               APh := APh + Mid_Inc;
            end;
         end loop;
         M.Synth_Phase := Ph;
         M.Arp_Phase := APh;
      end;

      --  Run through real 10-band EQ DSP + Volume/Balance + 16-band Spectrum Analyzer!
      AC.Process_EQ_And_Gain
        (M.EQ, Out_PCM, Target_Frames,
         Volume_Pct => (if M.Muted then 0 else M.Volume_Pct),
         Balance    => M.Balance);
      AC.Analyze_Spectrum (M.Spectrum, Out_PCM, Target_Frames);
      Frames_Out := Target_Frames;
   end Step_Audio;

   function Total_Playlist_Sec (M : Model_State) return Natural is
      S : Natural := 0;
   begin
      for I in 1 .. M.Track_Count loop
         if M.Tracks (I).Active then
            S := S + M.Tracks (I).Duration_Sec;
         end if;
      end loop;
      return S;
   end Total_Playlist_Sec;
end Music_Model;
