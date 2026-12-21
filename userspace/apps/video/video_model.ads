------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model for Decker-inspired Ultra-Low-Latency Video Player
--  (video.app, APP-010.14) over CuBit.Video & SPARK-proved CuBit.QOI.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Image;
with CuBit.Video;

package Video_Model is
   FRAME_W      : constant Positive := 384;
   FRAME_H      : constant Positive := 216; -- Crisp 16:9 zero-latency decode buffer
   MAX_PIXELS   : constant Positive := 640 * 360; -- Supports up to 640x360 direct zero-alloc decode
   DEMO_FRAMES  : constant Positive := 8;

   type Side_Tab is (Side_Chapters, Side_Subtitles, Side_Stats);
   type Speed_Preset is (Spd_050, Spd_075, Spd_100, Spd_125, Spd_150, Spd_200);

   type Pixel_Buf_Ptr is access CuBit.Image.Pixel_Buffer (0 .. MAX_PIXELS - 1);
   type CBV_Buf_Ptr is access CuBit.Video.Byte_Array;

   type Player_State is record
      Filename        : String (1 .. 64) := [others => ' '];
      Filename_Len    : Natural := 0;

      Probe           : CuBit.Video.Media_Probe;
      Clock           : CuBit.Video.AV_Clock;
      Chapters        : CuBit.Video.Chapter_Array;
      Chapter_Count   : Natural := 0;
      Subtitles       : CuBit.Video.Subtitle_Track;
      Sub_Enabled     : Boolean := True;

      --  Playback transport
      Playing         : Boolean := True;
      Loop_Enabled    : Boolean := True;
      Cinema_Mode     : Boolean := False; -- Full-window hides sidebar
      Sidebar_Open    : Boolean := True;
      Sidebar_Tab     : Side_Tab := Side_Chapters;
      OSD_Visible     : Boolean := True;
      Speed           : Speed_Preset := Spd_100;
      Volume_Pct      : Natural := 84;
      Muted           : Boolean := False;

      --  Zero-allocation frame & media container backing store
      CBV_Data        : CBV_Buf_Ptr := null;
      CBV_Len         : Natural := 0;
      Frame_Pixels    : Pixel_Buf_Ptr := null;
      Decoded_W       : Positive := FRAME_W;
      Decoded_H       : Positive := FRAME_H;
      Current_Frame   : Positive := 1;
      Last_Decode_Us  : Natural := 320;
      Snapshots_Saved : Natural := 0;

      Status_Text     : String (1 .. 140) := [others => ' '];
      Status_Len      : Natural := 0;
   end record;

   procedure Initialize (M : in out Player_State; Seed_Demo : Boolean := False);

   --  Load any supported container (IVF/AV1, MP4 avc1/av01, raw Annex-B H.264, CBV1)
   procedure Load_Media_Buffer
     (M    : in out Player_State;
      Name : String;
      Data : CuBit.Video.Byte_Array;
      Ok   : out Boolean);

   procedure Toggle_Play (M : in out Player_State);
   procedure Stop_Playback (M : in out Player_State);
   procedure Seek_Ms (M : in out Player_State; Target_Ms : Interfaces.Unsigned_64);
   procedure Seek_Relative_Sec (M : in out Player_State; Delta_Sec : Integer);
   procedure Step_Single_Frame (M : in out Player_State);
   procedure Next_Chapter (M : in out Player_State);
   procedure Prev_Chapter (M : in out Player_State);
   procedure Jump_Chapter (M : in out Player_State; Idx : Positive);
   procedure Set_Speed (M : in out Player_State; S : Speed_Preset);

   --  Advance playback by Wall_Dt_Ms using Audio-Master A/V sync clock
   procedure Tick_Playback (M : in out Player_State; Wall_Dt_Ms : Positive);

   --  Decode current frame from CBV1 QOI-Video into Frame_Pixels (zero heap churn)
   procedure Decode_Current_Frame (M : in out Player_State);

   --  Export current frame as lossless PNG (enterprise ffmpeg-style frame grab)
   procedure Grab_Snapshot_PNG
     (M       : in out Player_State;
      Out_Buf : out CuBit.Video.Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);

   function Filename_Str (M : Player_State) return String;
   function Status_Str (M : Player_State) return String;
   procedure Set_Status (M : in out Player_State; Msg : String);
   procedure Clear_Status (M : in out Player_State);
   function Speed_Pct (S : Speed_Preset) return Positive;
   function Speed_Label (S : Speed_Preset) return String;
   function Chapter_Title (C : CuBit.Video.Chapter_Entry) return String;
   function Active_Chapter_Index (M : Player_State) return Natural;
   function Active_Subtitle_Text (M : Player_State) return String;
end Video_Model;
