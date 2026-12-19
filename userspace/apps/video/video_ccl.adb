------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for video.app (APP-010.14).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Video;

package body Video_CCL is
   package VM renames Video_Model;
   package CV renames CuBit.Video;
   use type Interfaces.Unsigned_64;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   function Trim_Int (N : Integer) return String is
      S : constant String := Integer'Image (N);
   begin
      return (if N >= 0 then "+" & S (S'First + 1 .. S'Last) else S);
   end Trim_Int;

   procedure Write_Out (Text : String; Buf : out String; Len : out Natural) is
      L : constant Natural := Natural'Min (Text'Length, Buf'Length);
   begin
      Buf := [others => ' '];
      if L > 0 then
         Buf (Buf'First .. Buf'First + L - 1) := Text (Text'First .. Text'First + L - 1);
      end if;
      Len := L;
   end Write_Out;

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length
      and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function After_Prefix (S, Prefix : String) return String is
      F : Natural := S'First + Prefix'Length;
   begin
      while F <= S'Last and then S (F) = ' ' loop F := F + 1; end loop;
      if F > S'Last then return ""; end if;
      return S (F .. S'Last);
   end After_Prefix;

   function Parse_Nat (S : String) return Natural is
      V : Natural := 0;
   begin
      for C of S loop
         exit when C not in '0' .. '9';
         V := V * 10 + (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      return V;
   end Parse_Nat;

   function Playback_Payload (M : VM.Player_State) return String is
   begin
      return "file=" & VM.Filename_Str (M)
        & ";state=" & (if M.Playing then "playing" else "paused")
        & ";pts=" & CV.Format_MMSS (M.Clock.Audio_Clock_Ms)
        & ";duration=" & CV.Format_MMSS (M.Probe.Duration_Ms)
        & ";speed=" & VM.Speed_Label (M.Speed)
        & ";drift_ms=" & Trim_Int (M.Clock.Drift_Ms)
        & ";dropped=" & Trim_Nat (M.Clock.Dropped_Frames)
        & ";vol=" & Trim_Nat (M.Volume_Pct);
   end Playback_Payload;

   procedure Dispatch
     (M        : in out VM.Player_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean)
   is
   begin
      Changed := False;

      if Request = "play-pause" or else Request = "video.play-pause" then
         VM.Toggle_Play (M);
         Changed := True;
         Write_Out ("ok state=" & (if M.Playing then "playing" else "paused"), Response, Resp_Len);

      elsif Starts_With (Request, "seek") or else Starts_With (Request, "video.seek") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "video.seek")
               then After_Prefix (Request, "video.seek")
               else After_Prefix (Request, "seek"));
            Sec : constant Natural := Parse_Nat (Arg);
         begin
            VM.Seek_Ms (M, Interfaces.Unsigned_64 (Sec) * 1000);
            Changed := True;
            Write_Out ("ok pts=" & CV.Format_MMSS (M.Clock.Audio_Clock_Ms), Response, Resp_Len);
         end;

      elsif Request = "step" or else Request = "video.step" then
         VM.Step_Single_Frame (M);
         Changed := True;
         Write_Out ("ok frame=" & Trim_Nat (M.Current_Frame), Response, Resp_Len);

      elsif Starts_With (Request, "speed") or else Starts_With (Request, "video.speed") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "video.speed")
               then After_Prefix (Request, "video.speed")
               else After_Prefix (Request, "speed"));
         begin
            if Arg = "0.5" or else Arg = "0.5x" then VM.Set_Speed (M, VM.Spd_050);
            elsif Arg = "0.75" or else Arg = "0.75x" then VM.Set_Speed (M, VM.Spd_075);
            elsif Arg = "1.25" or else Arg = "1.25x" then VM.Set_Speed (M, VM.Spd_125);
            elsif Arg = "1.5" or else Arg = "1.5x" then VM.Set_Speed (M, VM.Spd_150);
            elsif Arg = "2.0" or else Arg = "2.0x" or else Arg = "2" then VM.Set_Speed (M, VM.Spd_200);
            else VM.Set_Speed (M, VM.Spd_100);
            end if;
            Changed := True;
            Write_Out ("ok speed=" & VM.Speed_Label (M.Speed), Response, Resp_Len);
         end;

      elsif Starts_With (Request, "volume") or else Starts_With (Request, "video.volume") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "video.volume")
               then After_Prefix (Request, "video.volume")
               else After_Prefix (Request, "volume"));
            V : constant Natural := Natural'Min (100, Parse_Nat (Arg));
         begin
            M.Volume_Pct := V;
            Changed := True;
            Write_Out ("ok volume=" & Trim_Nat (V), Response, Resp_Len);
         end;

      elsif Request = "subtitle" or else Request = "video.subtitle" then
         M.Sub_Enabled := not M.Sub_Enabled;
         Changed := True;
         Write_Out ("ok subtitles=" & (if M.Sub_Enabled then "on" else "off"), Response, Resp_Len);

      elsif Request = "chapters" or else Request = "video.chapters" then
         declare
            Buf : String (1 .. 1024) := [others => ' '];
            Pos : Natural := 0;
            procedure Append (S : String) is
               L : constant Natural := Natural'Min (S'Length, Buf'Length - Pos);
            begin
               if L > 0 then
                  Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
                  Pos := Pos + L;
               end if;
            end Append;
         begin
            for I in 1 .. M.Chapter_Count loop
               Append (CV.Format_MMSS (M.Chapters (I).Start_Ms) & " " & VM.Chapter_Title (M.Chapters (I)) & ASCII.LF);
            end loop;
            Write_Out (Buf (1 .. Pos), Response, Resp_Len);
         end;

      elsif Request = "probe" or else Request = "video.probe" then
         Write_Out
           ("container=" & CV.Format_Name (M.Probe.Format)
            & " codec=" & CV.Codec_Name (M.Probe)
            & " decoder=" & CV.Decoder_Backend_Name (M.Probe)
            & " res=" & Trim_Nat (M.Probe.Width) & "x" & Trim_Nat (M.Probe.Height)
            & " fps=" & Trim_Nat (M.Probe.FPS_X10 / 10) & "." & Trim_Nat (M.Probe.FPS_X10 mod 10)
            & " duration=" & CV.Format_MMSS (M.Probe.Duration_Ms)
            & " keyframes=" & Trim_Nat (M.Probe.Keyframe_Count)
            & " audio_hz=" & Trim_Nat (M.Probe.Audio_Rate_Hz),
            Response, Resp_Len);

      elsif Request = "extract-frame" or else Request = "video.extract-frame" then
         declare
            type PNG_Ptr is access CV.Byte_Array (1 .. 524_288);
            Buf : constant PNG_Ptr := new CV.Byte_Array (1 .. 524_288);
            Len : Natural := 0;
            Ok  : Boolean := False;
         begin
            VM.Grab_Snapshot_PNG (M, Buf.all, Len, Ok);
            if Ok then
               Changed := True;
               Write_Out ("ok png_bytes=" & Trim_Nat (Len) & " frame=" & Trim_Nat (M.Current_Frame),
                          Response, Resp_Len);
            else
               Write_Out ("err frame extract failed", Response, Resp_Len);
            end if;
         end;

      elsif Request = "subtitles-export" or else Request = "video.subtitles-export" then
         Write_Out (CV.Export_WebVTT (M.Subtitles), Response, Resp_Len);

      elsif Request = "status" or else Request = "video.status" then
         Write_Out (Playback_Payload (M), Response, Resp_Len);

      else
         Write_Out ("err unknown op", Response, Resp_Len);
      end if;
   end Dispatch;
end Video_CCL;
