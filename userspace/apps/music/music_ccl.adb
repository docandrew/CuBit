------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for music.app (APP-010.11).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Audio_Codecs;

package body Music_CCL is
   package MM renames Music_Model;
   package AC renames CuBit.Audio_Codecs;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Append (Buf : in out String; Len : in out Natural; S : String) is
   begin
      for Ch of S loop
         exit when Len >= Buf'Last;
         Len := Len + 1;
         Buf (Len) := Ch;
      end loop;
   end Append;

   procedure Set_Reply
     (Result  : out RPC_Result;
      OK      : Boolean;
      Changed : Boolean;
      Text    : String)
   is
      L : Natural := 0;
   begin
      Result.OK := OK;
      Result.Changed := Changed;
      Result.Body_Text := [others => ' '];
      Append (Result.Body_Text, L, Text);
      Result.Body_Len := L;
   end Set_Reply;

   function Parse_Nat (S : String; Default : Natural := 0) return Natural is
      V    : Natural := 0;
      Have : Boolean := False;
   begin
      for Ch of S loop
         if Ch in '0' .. '9' then
            Have := True;
            if V < 100_000 then
               V := V * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
            end if;
         elsif Have then
            exit;
         end if;
      end loop;
      return (if Have then V else Default);
   end Parse_Nat;

   function Status_Name (S : MM.Play_Status) return String is
     (case S is
         when MM.State_Playing => "PLAYING",
         when MM.State_Paused  => "PAUSED",
         when MM.State_Stopped => "STOPPED");

   procedure Dispatch
     (M      : in out Music_Model.Model_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result)
   is
   begin
      if Op = "music.play" then
         if Arg'Length > 0 then
            declare
               Idx : constant Natural := Parse_Nat (Arg, 0);
            begin
               if Idx >= 1 and then Idx <= M.Track_Count then
                  MM.Select_Track (M, Idx, Auto_Play => True);
               else
                  Set_Reply (Result, False, False, "ERR|track index out of range");
                  return;
               end if;
            end;
         else
            MM.Play (M);
         end if;
         if MM.Has_Active (M) then
            declare
               T : MM.Track_Entry renames M.Tracks (M.Active_Track);
            begin
               Set_Reply (Result, True, True, "PLAYING|" & AC.Image (T.Artist) & " - " & AC.Image (T.Title));
            end;
         else
            Set_Reply (Result, False, False, "ERR|no track");
         end if;

      elsif Op = "music.pause" then
         MM.Pause (M);
         Set_Reply (Result, True, True, "PAUSED|" & MM.Format_MMSS (M.Position_Ms / 1000));

      elsif Op = "music.stop" then
         MM.Stop (M);
         Set_Reply (Result, True, True, "STOPPED|00:00");

      elsif Op = "music.next" then
         MM.Next_Track (M);
         if MM.Has_Active (M) then
            declare
               T : MM.Track_Entry renames M.Tracks (M.Active_Track);
            begin
               Set_Reply (Result, True, True, "NEXT|" & AC.Image (T.Artist) & " - " & AC.Image (T.Title));
            end;
         else
            Set_Reply (Result, False, False, "ERR|empty playlist");
         end if;

      elsif Op = "music.prev" then
         MM.Prev_Track (M);
         if MM.Has_Active (M) then
            declare
               T : MM.Track_Entry renames M.Tracks (M.Active_Track);
            begin
               Set_Reply (Result, True, True, "PREV|" & AC.Image (T.Artist) & " - " & AC.Image (T.Title));
            end;
         else
            Set_Reply (Result, False, False, "ERR|empty playlist");
         end if;

      elsif Op = "music.seek" then
         MM.Seek_To_Sec (M, Parse_Nat (Arg, 0));
         Set_Reply (Result, True, True, "SEEK|" & MM.Format_MMSS (M.Position_Ms / 1000));

      elsif Op = "music.volume" then
         if Arg = "mute" then
            M.Muted := True;
            Set_Reply (Result, True, True, "VOLUME|MUTED");
         elsif Arg = "unmute" then
            M.Muted := False;
            Set_Reply (Result, True, True, "VOLUME|" & Trim_Nat (M.Volume_Pct) & "%");
         else
            M.Muted := False;
            M.Volume_Pct := Natural'Min (100, Parse_Nat (Arg, M.Volume_Pct));
            Set_Reply (Result, True, True, "VOLUME|" & Trim_Nat (M.Volume_Pct) & "%");
         end if;

      elsif Op = "music.eq" then
         if Arg = "on" then
            M.EQ.Enabled := True;
            Set_Reply (Result, True, True, "EQ|ON|" & AC.Preset_Name (M.EQ.Preset));
         elsif Arg = "off" then
            M.EQ.Enabled := False;
            Set_Reply (Result, True, True, "EQ|OFF");
         elsif Arg = "reset" then
            AC.Reset_EQ (M.EQ);
            Set_Reply (Result, True, True, "EQ|RESET|Flat");
         elsif Arg = "preset rock" then
            AC.Load_Preset (M.EQ, AC.Preset_Rock);
            Set_Reply (Result, True, True, "EQ|PRESET|Rock");
         elsif Arg = "preset electronic" then
            AC.Load_Preset (M.EQ, AC.Preset_Electronic);
            Set_Reply (Result, True, True, "EQ|PRESET|Electronic");
         elsif Arg = "preset jazz" then
            AC.Load_Preset (M.EQ, AC.Preset_Jazz);
            Set_Reply (Result, True, True, "EQ|PRESET|Jazz");
         elsif Arg = "preset classical" then
            AC.Load_Preset (M.EQ, AC.Preset_Classical);
            Set_Reply (Result, True, True, "EQ|PRESET|Classical");
         elsif Arg = "preset bass" then
            AC.Load_Preset (M.EQ, AC.Preset_Bass_Boost);
            Set_Reply (Result, True, True, "EQ|PRESET|Bass Boost");
         elsif Arg = "preset flat" then
            AC.Load_Preset (M.EQ, AC.Preset_Flat);
            Set_Reply (Result, True, True, "EQ|PRESET|Flat");
         else
            Set_Reply (Result, False, False, "ERR|expected on|off|reset|preset <name>");
         end if;

      elsif Op = "music.stream" then
         if Arg'Length > 4 and then Arg (Arg'First .. Arg'First + 3) = "icy:" then
            MM.Apply_ICY_Update (M, Arg (Arg'First + 4 .. Arg'Last));
            if MM.Has_Active (M) then
               declare
                  T : MM.Track_Entry renames M.Tracks (M.Active_Track);
               begin
                  Set_Reply (Result, True, True, "ICY|" & AC.Image (T.Artist) & " - " & AC.Image (T.Title));
               end;
            else
               Set_Reply (Result, False, False, "ERR|no stream");
            end if;
         else
            declare
               Idx : constant Natural := Parse_Nat (Arg, 0);
            begin
               if Idx >= 1 and then Idx <= M.Station_Count then
                  MM.Tune_Station (M, Idx);
                  Set_Reply (Result, True, True, "STREAM|" & AC.Image (M.Stations (Idx).Name));
               else
                  Set_Reply (Result, False, False, "ERR|station index out of range");
               end if;
            end;
         end if;

      elsif Op = "music.playlist" then
         if Arg = "m3u" then
            MM.Export_M3U (M, Result.Body_Text, Result.Body_Len);
            Result.OK := True;
            Result.Changed := False;
         else
            declare
               Buf : String (1 .. Max_Response_Len) := [others => ' '];
               L   : Natural := 0;
            begin
               for V_I in 1 .. M.Visible_Count loop
                  declare
                     T : MM.Track_Entry renames M.Tracks (M.Visible (V_I));
                  begin
                     if L > 0 then Append (Buf, L, "" & ASCII.LF); end if;
                     Append (Buf, L, Trim_Nat (T.Id) & "|" & AC.Image (T.Artist) & " - "
                             & AC.Image (T.Title) & "|" & AC.Format_Tag (T.Format));
                  end;
               end loop;
               Result.OK := True;
               Result.Changed := False;
               Result.Body_Text := Buf;
               Result.Body_Len := L;
            end;
         end if;

      elsif Op = "music.now-playing" then
         Format_Now_Playing_Outlet (M, Result.Body_Text, Result.Body_Len);
         Result.OK := True;
         Result.Changed := False;

      else
         Set_Reply (Result, False, False, "ERR|unknown op");
      end if;
   end Dispatch;

   procedure Format_Now_Playing_Outlet
     (M      : Music_Model.Model_State;
      Buffer : out String;
      Length : out Natural)
   is
      L : Natural := 0;
   begin
      Buffer := [others => ' '];
      if not MM.Has_Active (M) then
         Append (Buffer, L, "MUSIC|STOPPED|none");
      else
         declare
            T : MM.Track_Entry renames M.Tracks (M.Active_Track);
         begin
            Append (Buffer, L, "MUSIC|" & Status_Name (M.Status) & "|");
            Append (Buffer, L, AC.Image (T.Artist) & " - " & AC.Image (T.Title) & "|");
            Append (Buffer, L, AC.Format_Tag (T.Format) & "|");
            Append (Buffer, L, Trim_Nat (T.Bitrate_Kbps) & "kbps|");
            Append (Buffer, L, MM.Format_MMSS (M.Position_Ms / 1000) & "/"
                    & (if T.Is_Stream then "LIVE" else MM.Format_MMSS (T.Duration_Sec)) & "|");
            Append (Buffer, L, "vol=" & (if M.Muted then "0" else Trim_Nat (M.Volume_Pct)) & "|");
            Append (Buffer, L, "eq=" & (if M.EQ.Enabled then AC.Preset_Name (M.EQ.Preset) else "Off"));
         end;
      end if;
      Length := L;
   end Format_Now_Playing_Outlet;
end Music_CCL;
