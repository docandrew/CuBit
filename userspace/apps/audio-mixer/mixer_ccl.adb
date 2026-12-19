------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for audio-mixer.app (APP-010.9).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Audio_Codecs;

package body Mixer_CCL is
   package MM renames Mixer_Model;
   package AC renames CuBit.Audio_Codecs;

   type WAV_Buf_Access is access AC.Byte_Array (1 .. 2_097_152);
   WAV_Scratch : WAV_Buf_Access := null;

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

   function State_Tag (S : MM.Transport_State) return String is
     (case S is
         when MM.Rec_Idle      => "IDLE",
         when MM.Rec_Recording => "REC",
         when MM.Rec_Paused    => "PAUSED",
         when MM.Rec_Playing   => "PLAYING");

   procedure Dispatch
     (M      : in out Mixer_Model.Model_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result)
   is
   begin
      if Op = "audio-mixer.list-streams" then
         declare
            Buf : String (1 .. Max_Response_Len) := [others => ' '];
            L   : Natural := 0;
         begin
            for I in MM.Channel_Index loop
               declare
                  Ch : MM.Channel_Strip renames M.Channels (I);
               begin
                  if L > 0 then Append (Buf, L, "" & ASCII.LF); end if;
                  Append (Buf, L, Trim_Nat (I) & "|" & AC.Image (Ch.Name) & "|"
                          & Trim_Nat (Ch.Volume_Pct) & "%|"
                          & (if Ch.Muted then "MUTED" else "LIVE") & "|peak="
                          & Trim_Nat (Ch.Peak_Pct));
               end;
            end loop;
            Result.OK := True;
            Result.Changed := False;
            Result.Body_Text := Buf;
            Result.Body_Len := L;
         end;

      elsif Op = "audio-mixer.set-volume" then
         declare
            Bar : Natural := 0;
         begin
            for I in Arg'Range loop
               if Arg (I) = '|' then Bar := I; exit; end if;
            end loop;
            if Bar > Arg'First and then Bar < Arg'Last then
               declare
                  Ch_Idx : constant Natural := Parse_Nat (Arg (Arg'First .. Bar - 1), 0);
                  Vol    : constant Natural := Natural'Min (100, Parse_Nat (Arg (Bar + 1 .. Arg'Last), 80));
               begin
                  if Ch_Idx in MM.Channel_Index then
                     M.Channels (Ch_Idx).Volume_Pct := Vol;
                     Set_Reply (Result, True, True,
                                "VOL|" & AC.Image (M.Channels (Ch_Idx).Name) & "|" & Trim_Nat (Vol) & "%");
                     return;
                  end if;
               end;
            end if;
            Set_Reply (Result, False, False, "ERR|expected <1..4>|<0..100>");
         end;

      elsif Op = "audio-mixer.set-mute" then
         declare
            Bar : Natural := 0;
         begin
            for I in Arg'Range loop
               if Arg (I) = '|' then Bar := I; exit; end if;
            end loop;
            if Bar > Arg'First and then Bar < Arg'Last then
               declare
                  Ch_Idx : constant Natural := Parse_Nat (Arg (Arg'First .. Bar - 1), 0);
                  Val    : constant String := Arg (Bar + 1 .. Arg'Last);
               begin
                  if Ch_Idx in MM.Channel_Index then
                     M.Channels (Ch_Idx).Muted := (Val = "on" or else Val = "true" or else Val = "1");
                     Set_Reply (Result, True, True,
                                "MUTE|" & AC.Image (M.Channels (Ch_Idx).Name) & "|"
                                & (if M.Channels (Ch_Idx).Muted then "ON" else "OFF"));
                     return;
                  end if;
               end;
            end if;
            Set_Reply (Result, False, False, "ERR|expected <1..4>|<on|off>");
         end;

      elsif Op = "audio-mixer.record-start" then
         MM.Start_Recording (M);
         Set_Reply (Result, True, True, "REC|" & MM.Format_Time_Ds (M.Elapsed_Ds));

      elsif Op = "audio-mixer.record-pause" then
         MM.Toggle_Pause (M);
         Set_Reply (Result, True, True, State_Tag (M.State) & "|" & MM.Format_Time_Ds (M.Elapsed_Ds));

      elsif Op = "audio-mixer.record-stop" then
         MM.Stop_Transport (M);
         Set_Reply (Result, True, True, "STOPPED|" & Trim_Nat (M.Take_Count) & " takes");

      elsif Op = "audio-mixer.retake" then
         MM.Retake_Back_5s (M);
         Set_Reply (Result, True, True, "RETAKE|" & MM.Format_Time_Ds (M.Elapsed_Ds));

      elsif Op = "audio-mixer.add-marker" then
         MM.Add_Marker (M, Arg);
         Set_Reply (Result, True, True,
                    "MARKER|" & Trim_Nat (M.Marker_Count) & "|"
                    & AC.Image (M.Markers (M.Marker_Count).Label));

      elsif Op = "audio-mixer.export-wav" then
         if WAV_Scratch = null then
            WAV_Scratch := new AC.Byte_Array (1 .. 2_097_152);
         end if;
         declare
            Len : Natural := 0;
            OK  : Boolean := False;
         begin
            MM.Encode_WAV (M, WAV_Scratch.all, Len, OK);
            if OK then
               Set_Reply (Result, True, False, "EXPORTED|WAV|48000Hz|" & Trim_Nat (Len) & "B");
            else
               Set_Reply (Result, False, False, "ERR|nothing recorded");
            end if;
         end;

      elsif Op = "audio-mixer.status" then
         Format_Levels_Outlet (M, Result.Body_Text, Result.Body_Len);
         Result.OK := True;
         Result.Changed := False;

      else
         Set_Reply (Result, False, False, "ERR|unknown op");
      end if;
   end Dispatch;

   procedure Format_Levels_Outlet
     (M      : Mixer_Model.Model_State;
      Buffer : out String;
      Length : out Natural)
   is
      L : Natural := 0;
   begin
      Buffer := [others => ' '];
      Append (Buffer, L, "MIXER|" & State_Tag (M.State) & "|");
      Append (Buffer, L, MM.Format_Time_Ds (M.Elapsed_Ds) & "|");
      Append (Buffer, L, MM.Format_dB (M.Peak_dB_X10) & "|");
      Append (Buffer, L, "clip=" & (if M.Clip_Latched then "1" else "0") & "|");
      Append (Buffer, L, "markers=" & Trim_Nat (M.Marker_Count) & "|");
      Append (Buffer, L, "in=" & MM.Input_Label (M.Input_Src));
      Length := L;
   end Format_Levels_Outlet;
end Mixer_CCL;
