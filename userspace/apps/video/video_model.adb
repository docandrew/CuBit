------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model implementation for Ultra-Low-Latency Video Player (video.app).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;

package body Video_Model is
   package CV renames CuBit.Video;
   package CI renames CuBit.Image;
   use type Interfaces.Unsigned_32;
   use type Interfaces.Unsigned_64;
   use type CV.Sync_Decision;

   procedure Free_CBV is new Ada.Unchecked_Deallocation (CV.Byte_Array, CBV_Buf_Ptr);

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Set_Fixed (Dst : out String; Len : out Natural; Src : String) is
      L : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if L > 0 then
         Dst (Dst'First .. Dst'First + L - 1) := Src (Src'First .. Src'First + L - 1);
      end if;
      Len := L;
   end Set_Fixed;

   function Filename_Str (M : Player_State) return String is
     (if M.Filename_Len = 0 then "(none)" else M.Filename (1 .. M.Filename_Len));

   function Status_Str (M : Player_State) return String is
     (if M.Status_Len = 0 then "" else M.Status_Text (1 .. M.Status_Len));

   procedure Set_Status (M : in out Player_State; Msg : String) is
   begin
      Set_Fixed (M.Status_Text, M.Status_Len, Msg);
   end Set_Status;

   procedure Clear_Status (M : in out Player_State) is
   begin
      M.Status_Len := 0;
   end Clear_Status;

   function Speed_Pct (S : Speed_Preset) return Positive is
     (case S is
         when Spd_050 => 50,
         when Spd_075 => 75,
         when Spd_100 => 100,
         when Spd_125 => 125,
         when Spd_150 => 150,
         when Spd_200 => 200);

   function Speed_Label (S : Speed_Preset) return String is
     (case S is
         when Spd_050 => "0.5x",
         when Spd_075 => "0.75x",
         when Spd_100 => "1.0x",
         when Spd_125 => "1.25x",
         when Spd_150 => "1.5x",
         when Spd_200 => "2.0x");

   function Chapter_Title (C : CV.Chapter_Entry) return String is
     (if C.Len = 0 then "" else C.Title (1 .. C.Len));

   function Clamp_Byte (V : Integer) return Interfaces.Unsigned_32 is
     (if V < 0 then 0 elsif V > 255 then 255 else Interfaces.Unsigned_32 (V));

   function RGB (R, G, B : Integer) return Interfaces.Unsigned_32 is
     (16#FF00_0000#
      or Interfaces.Shift_Left (Clamp_Byte (R), 16)
      or Interfaces.Shift_Left (Clamp_Byte (G), 8)
      or Clamp_Byte (B));

   --  Synthesize a crisp 16:9 Pacific Northwest Golden-Hour Coastal Road frame
   --  with animated sun glow, ocean shimmer, pine ridge, and curving highway!
   procedure Paint_Cinema_Frame (Pixels : out CI.Pixel_Buffer; Frame_Idx : Positive) is
      Horiz : constant Integer := (FRAME_H * 46) / 100;
      Sun_X : constant Integer := (FRAME_W * 74) / 100 + Integer (Frame_Idx - 1) * 2;
      Sun_Y : constant Integer := Horiz - 14;
      Wave  : constant Integer := Integer (Frame_Idx) * 5;
   begin
      for Y in 0 .. FRAME_H - 1 loop
         for X in 0 .. FRAME_W - 1 loop
            declare
               Col : Interfaces.Unsigned_32;
            begin
               if Y < Horiz then
                  --  Golden-hour sky gradient + warm glowing sun
                  declare
                     T   : constant Integer := (Y * 255) / Horiz;
                     DX  : constant Integer := X - Sun_X;
                     DY  : constant Integer := Y - Sun_Y;
                     D2  : constant Integer := DX * DX + DY * DY;
                     R   : Integer := 52 + (T * 188) / 255;
                     G   : Integer := 88 + (T * 116) / 255;
                     B   : Integer := 138 + (T * 12) / 255;
                  begin
                     if D2 < 240 then
                        R := 255; G := 248; B := 215;
                     elsif D2 < 2400 then
                        declare
                           Glow : constant Integer := (2400 - D2) / 28;
                        begin
                           R := R + Glow; G := G + (Glow * 3) / 4; B := B + Glow / 3;
                        end;
                     end if;
                     --  Smooth rolling distant coastal mountain range near horizon
                     declare
                        W1 : constant Integer := abs (((X + 18) mod 120) - 60) / 3;
                        W2 : constant Integer := abs (((X * 2 + 5) mod 76) - 38) / 4;
                        Ridge_H : constant Integer := 6 + W1 + W2 - (X / 18);
                     begin
                        if X < (FRAME_W * 68) / 100 and then Ridge_H > 0 and then Y > Horiz - Ridge_H then
                           R := 34 + T / 10; G := 46 + T / 11; B := 58 + T / 11;
                        end if;
                     end;
                     Col := RGB (R, G, B);
                  end;
               else
                  --  Ocean (right side) + Coastal Cliffs & Winding Highway (left/center)
                  declare
                     DY       : constant Integer := Y - Horiz;
                     Cliff_X  : constant Integer := (FRAME_W * 48) / 100 + (DY * 45) / 100;
                     Road_Ctr : constant Integer := (FRAME_W * 32) / 100 + (DY * 22) / 100
                                                    - ((DY - 45) * (DY - 45)) / 140;
                     Road_HW  : constant Integer := 6 + (DY * 28) / 100;
                  begin
                     if X > Cliff_X then
                        --  Pacific ocean with horizontal golden sunset shimmer & whitecap foam
                        declare
                           Dist_S  : constant Integer := abs (X - Sun_X);
                           Band_W  : constant Integer := 22 + (DY * 55) / 100;
                           Shimmer : constant Integer :=
                             (if Dist_S < Band_W and then ((Y + Wave / 3) mod 5) < 2
                              then ((Band_W - Dist_S) * 70) / Band_W else 0);
                           Foam : constant Boolean := (X - Cliff_X < 6 + ((Y / 3 + Wave) mod 4));
                        begin
                           if Foam then
                              Col := RGB (218, 226, 232);
                           else
                              Col := RGB (28 + Shimmer + DY / 4, 58 + (Shimmer * 3) / 4 + DY / 5, 90 + Shimmer / 4);
                           end if;
                        end;
                     elsif abs (X - Road_Ctr) <= Road_HW then
                        --  Asphalt coastal highway with golden dashed centerline
                        if abs (X - Road_Ctr) <= 1 and then ((Y + Frame_Idx * 4) mod 14) < 7 then
                           Col := RGB (235, 185, 62);
                        elsif abs (X - Road_Ctr) >= Road_HW - 2 then
                           Col := RGB (210, 214, 218);
                        else
                           Col := RGB (44 + DY / 8, 48 + DY / 8, 54 + DY / 8);
                        end if;
                     else
                        --  Warm sunlit coastal hillside & dark evergreen pines
                        declare
                           Pine : constant Boolean :=
                             (X < Road_Ctr - Road_HW - 4) and then (((X * 7 + Y * 3) mod 19) < 8);
                        begin
                           if Pine then
                              Col := RGB (26, 46, 30);
                           else
                              Col := RGB (62 + DY / 5, 76 + DY / 6, 42 + DY / 9);
                           end if;
                        end;
                     end if;
                  end;
               end if;
               Pixels (Y * FRAME_W + X) := Col;
            end;
         end loop;
      end loop;
   end Paint_Cinema_Frame;

   procedure Refresh_Status (M : in out Player_State) is
   begin
      --  Keep the status bar quiet at rest; transient notices (snapshots, errors)
      --  are set explicitly via Set_Status.
      M.Status_Len := 0;
   end Refresh_Status;

   procedure Decode_Current_Frame (M : in out Player_State) is
      DW, DH : Natural := 0;
      Ok     : Boolean := False;
   begin
      if M.CBV_Data /= null and then M.CBV_Len > 0 and then M.Frame_Pixels /= null then
         CV.Decode_Video_Frame
           (M.CBV_Data.all (1 .. M.CBV_Len), M.Current_Frame, M.Frame_Pixels.all, DW, DH, Ok);
         if Ok and then DW > 0 and then DH > 0 then
            M.Decoded_W := DW;
            M.Decoded_H := DH;
         end if;
      end if;
   end Decode_Current_Frame;

   procedure Load_Media_Buffer
     (M    : in out Player_State;
      Name : String;
      Data : CV.Byte_Array;
      Ok   : out Boolean)
   is
      P      : CV.Media_Probe;
      P_Ok   : Boolean := False;
      DW, DH : Natural := 0;
      Dec_Ok : Boolean := False;
   begin
      Ok := False;
      if Data'Length = 0 then return; end if;
      if M.Frame_Pixels = null then
         M.Frame_Pixels := new CI.Pixel_Buffer (0 .. MAX_PIXELS - 1);
      end if;
      CV.Probe_Container (Data, P, P_Ok);
      if not P_Ok then return; end if;

      CV.Decode_Video_Frame (Data, 1, M.Frame_Pixels.all, DW, DH, Dec_Ok);
      if not Dec_Ok or else DW = 0 or else DH = 0 then
         return;
      end if;

      if M.CBV_Data /= null then
         Free_CBV (M.CBV_Data);
      end if;
      M.CBV_Data := new CV.Byte_Array (1 .. Data'Length);
      for I in 0 .. Data'Length - 1 loop
         M.CBV_Data.all (1 + I) := Data (Data'First + I);
      end loop;
      M.CBV_Len := Data'Length;
      M.Probe := P;
      M.Probe.Width := DW;
      M.Probe.Height := DH;
      if M.Probe.Duration_Ms = 0 then
         M.Probe.Duration_Ms := 1000;
      end if;
      M.Decoded_W := DW;
      M.Decoded_H := DH;
      M.Current_Frame := 1;
      M.Chapter_Count := 0;
      Set_Fixed (M.Filename, M.Filename_Len, Name);
      CV.Reset_Clock (M.Clock, Speed_Pct => Speed_Pct (M.Speed));
      Refresh_Status (M);
      Ok := True;
   end Load_Media_Buffer;

   procedure Initialize (M : in out Player_State; Seed_Demo : Boolean := False) is
      Pos   : Positive := 1;
      Ok    : Boolean := False;
      SRT   : constant String :=
        "1" & ASCII.LF
        & "00:00:00,000 --> 00:08:14,000" & ASCII.LF
        & "Opening coastal aerial at <i>60.0 fps</i> with zero dropped frames." & ASCII.LF & ASCII.LF
        & "2" & ASCII.LF
        & "00:08:15,000 --> 00:13:59,000" & ASCII.LF
        & "Audio-master clock locked to mixer.svc 48 kHz ring." & ASCII.LF & ASCII.LF
        & "3" & ASCII.LF
        & "00:14:00,000 --> 00:26:39,000" & ASCII.LF
        & "Every frame decoded inside a SPARK-bounded worker." & ASCII.LF & ASCII.LF
        & "4" & ASCII.LF
        & "00:26:40,000 --> 00:42:10,000" & ASCII.LF
        & "CCL outlets expose probe, frame-grab & Stream<Audio48k>." & ASCII.LF;

      procedure Add_Chap (Start_Sec : Natural; Title : String) is
      begin
         M.Chapter_Count := M.Chapter_Count + 1;
         M.Chapters (M.Chapter_Count).Active := True;
         M.Chapters (M.Chapter_Count).Start_Ms := Interfaces.Unsigned_64 (Start_Sec) * 1000;
         Set_Fixed (M.Chapters (M.Chapter_Count).Title, M.Chapters (M.Chapter_Count).Len, Title);
      end Add_Chap;
   begin
      if M.Frame_Pixels = null then
         M.Frame_Pixels := new CI.Pixel_Buffer (0 .. MAX_PIXELS - 1);
      end if;
      if M.CBV_Data /= null then
         Free_CBV (M.CBV_Data);
      end if;
      M.CBV_Len := 0;

      if not Seed_Demo then
         M.Probe := (others => <>);
         M.Decoded_W := FRAME_W;
         M.Decoded_H := FRAME_H;
         M.Frame_Pixels.all := [others => 16#FF0E_141B#];
         Set_Fixed (M.Filename, M.Filename_Len, "No video loaded");
         M.Chapter_Count := 0;
         M.Subtitles := (others => <>);
         M.Sub_Enabled := True;
         M.Playing := False;
         M.Loop_Enabled := False;
         M.Cinema_Mode := False;
         M.Sidebar_Open := False;
         M.Sidebar_Tab := Side_Chapters;
         M.OSD_Visible := False;
         M.Speed := Spd_100;
         M.Volume_Pct := 80;
         M.Muted := False;
         M.Snapshots_Saved := 0;
         CV.Reset_Clock (M.Clock, Speed_Pct => 100);
         M.Status_Len := 0;
         return;
      end if;

      --  Build real multi-frame CBV1 QOI-Video container (encoded via zero-alloc QOI!)
      declare
         Cap : constant Natural := DEMO_FRAMES * FRAME_W * FRAME_H * 4 + 4096;
      begin
         M.CBV_Data := new CV.Byte_Array (1 .. Cap);
         CV.Encode_CBV1_Single_Start (M.CBV_Data.all, FRAME_W, FRAME_H, 600, DEMO_FRAMES, Pos, Ok);
         if Ok then
            for F in 1 .. DEMO_FRAMES loop
               Paint_Cinema_Frame (M.Frame_Pixels.all, F);
               CV.Append_CBV1_Frame (M.CBV_Data.all, Pos, F, M.Frame_Pixels.all, FRAME_W, FRAME_H, Ok);
            end loop;
            M.CBV_Len := Pos - 1;
         end if;
      end;

      CV.Probe_Container (M.CBV_Data.all (1 .. M.CBV_Len), M.Probe, Ok);
      --  Present full 42:10 demo timeline duration while keeping real CBV1 QOI keyframes
      M.Probe.Duration_Ms := 2_530_000; -- 42:10
      M.Probe.Width := 1280;
      M.Probe.Height := 720;
      M.Probe.FPS_X10 := 600;
      M.Probe.Audio_Rate_Hz := 48_000;

      Set_Fixed (M.Filename, M.Filename_Len, "pacific-crest.cbv1");
      M.Chapter_Count := 0;
      Add_Chap (0,    "Opening Aerial");
      Add_Chap (495,  "Ridge Ascent");
      Add_Chap (840,  "Golden Hour Pass");
      Add_Chap (1600, "Coastal Descent");
      Add_Chap (2170, "Credits & Telemetry");

      CV.Parse_Subtitles (SRT, M.Subtitles);
      M.Sub_Enabled := True;
      M.Playing := True;
      M.Loop_Enabled := True;
      M.Cinema_Mode := False;
      M.Sidebar_Open := True;
      M.Sidebar_Tab := Side_Chapters;
      M.OSD_Visible := False;
      M.Speed := Spd_100;
      M.Volume_Pct := 84;
      M.Muted := False;
      M.Snapshots_Saved := 0;

      CV.Reset_Clock (M.Clock, Speed_Pct => 100);
      --  Start at 14:22 ("Golden Hour Pass") so subtitle & chapter highlight immediately!
      CV.Seek_Clock (M.Clock, 862_000);
      M.Current_Frame := 3;
      Decode_Current_Frame (M);
      Refresh_Status (M);
   end Initialize;

   procedure Toggle_Play (M : in out Player_State) is
   begin
      if M.CBV_Len = 0 or else M.Probe.Duration_Ms = 0 then
         M.Playing := False;
         Set_Status (M, "No video loaded — open a video file first");
         return;
      end if;
      M.Playing := not M.Playing;
      Refresh_Status (M);
   end Toggle_Play;

   procedure Stop_Playback (M : in out Player_State) is
   begin
      M.Playing := False;
      if M.CBV_Len > 0 then
         Seek_Ms (M, 0);
      else
         Clear_Status (M);
      end if;
   end Stop_Playback;

   procedure Seek_Ms (M : in out Player_State; Target_Ms : Interfaces.Unsigned_64) is
      Clamped : constant Interfaces.Unsigned_64 :=
        Interfaces.Unsigned_64'Min (M.Probe.Duration_Ms, Target_Ms);
   begin
      CV.Seek_Clock (M.Clock, Clamped);
      declare
         FC : constant Positive := Positive'Max (1, M.Probe.Frame_Count);
      begin
         M.Current_Frame := Positive (1 + (Natural (Clamped / 1000) mod FC));
      end;
      Decode_Current_Frame (M);
      Refresh_Status (M);
   end Seek_Ms;

   procedure Seek_Relative_Sec (M : in out Player_State; Delta_Sec : Integer) is
      Cur : constant Interfaces.Unsigned_64 := M.Clock.Audio_Clock_Ms;
      Mag : constant Interfaces.Unsigned_64 := Interfaces.Unsigned_64 (abs Delta_Sec) * 1000;
   begin
      if Delta_Sec < 0 then
         Seek_Ms (M, (if Cur > Mag then Cur - Mag else 0));
      else
         Seek_Ms (M, Cur + Mag);
      end if;
   end Seek_Relative_Sec;

   procedure Step_Single_Frame (M : in out Player_State) is
      FC : constant Positive := Positive'Max (1, M.Probe.Frame_Count);
   begin
      M.Playing := False;
      M.Current_Frame := (if M.Current_Frame < FC then M.Current_Frame + 1 else 1);
      CV.Seek_Clock (M.Clock, Interfaces.Unsigned_64'Min (M.Probe.Duration_Ms, M.Clock.Audio_Clock_Ms + 17));
      Decode_Current_Frame (M);
      Refresh_Status (M);
   end Step_Single_Frame;

   function Active_Chapter_Index (M : Player_State) return Natural is
      Best : Natural := 1;
   begin
      if M.Chapter_Count = 0 then return 0; end if;
      for I in 1 .. M.Chapter_Count loop
         if M.Chapters (I).Start_Ms <= M.Clock.Audio_Clock_Ms then
            Best := I;
         end if;
      end loop;
      return Best;
   end Active_Chapter_Index;

   procedure Jump_Chapter (M : in out Player_State; Idx : Positive) is
   begin
      if Idx <= M.Chapter_Count then
         Seek_Ms (M, M.Chapters (Idx).Start_Ms);
      end if;
   end Jump_Chapter;

   procedure Next_Chapter (M : in out Player_State) is
      Cur : constant Natural := Active_Chapter_Index (M);
   begin
      if Cur > 0 and then Cur < M.Chapter_Count then
         Jump_Chapter (M, Cur + 1);
      end if;
   end Next_Chapter;

   procedure Prev_Chapter (M : in out Player_State) is
      Cur : constant Natural := Active_Chapter_Index (M);
   begin
      if Cur > 1 then
         Jump_Chapter (M, Cur - 1);
      elsif M.Chapter_Count > 0 then
         Jump_Chapter (M, 1);
      end if;
   end Prev_Chapter;

   procedure Set_Speed (M : in out Player_State; S : Speed_Preset) is
   begin
      M.Speed := S;
      M.Clock.Speed_Pct := Speed_Pct (S);
      Refresh_Status (M);
   end Set_Speed;

   procedure Tick_Playback (M : in out Player_State; Wall_Dt_Ms : Positive) is
      Dec : CV.Sync_Decision;
   begin
      if not M.Playing or else M.CBV_Len = 0 or else M.Probe.Duration_Ms = 0 then
         M.Playing := False;
         return;
      end if;
      CV.Step_Audio_Clock (M.Clock, Wall_Dt_Ms, Frame_Dt_Ms => 17, Decision => Dec);
      if M.Clock.Audio_Clock_Ms >= M.Probe.Duration_Ms then
         if M.Loop_Enabled then
            CV.Seek_Clock (M.Clock, 0);
         else
            M.Playing := False;
         end if;
      end if;
      if Dec in CV.Sync_Present | CV.Sync_Drop then
         declare
            FC : constant Positive := Positive'Max (1, M.Probe.Frame_Count);
         begin
            M.Current_Frame := (if M.Current_Frame < FC then M.Current_Frame + 1 else 1);
         end;
         Decode_Current_Frame (M);
      end if;
      Refresh_Status (M);
   end Tick_Playback;

   procedure Grab_Snapshot_PNG
     (M       : in out Player_State;
      Out_Buf : out CV.Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean)
   is
   begin
      Out_Len := 0;
      Ok := False;
      if M.CBV_Len = 0 or else M.Frame_Pixels = null then
         Set_Status (M, "No video loaded — open a video before taking a snapshot");
         return;
      end if;
      CV.Export_Frame_PNG (M.Frame_Pixels.all, M.Decoded_W, M.Decoded_H, Out_Buf, Out_Len, Ok);
      if Ok then
         M.Snapshots_Saved := M.Snapshots_Saved + 1;
         Set_Fixed
           (M.Status_Text, M.Status_Len,
            "Saved lossless PNG snapshot #" & Trim_Nat (M.Snapshots_Saved)
            & " (" & Trim_Nat (Out_Len / 1024) & " KB) at "
            & CV.Format_MMSS (M.Clock.Audio_Clock_Ms));
      end if;
   end Grab_Snapshot_PNG;

   function Active_Subtitle_Text (M : Player_State) return String is
   begin
      if not M.Sub_Enabled then return ""; end if;
      return CV.Active_Subtitle (M.Subtitles, M.Clock.Audio_Clock_Ms);
   end Active_Subtitle_Text;
end Video_Model;
