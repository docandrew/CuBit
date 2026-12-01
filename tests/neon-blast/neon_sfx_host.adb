------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Linux-hosted: render Neon Blast's enemy-hit sounds (Neon_Hits through
--  Neon_Synth) to WAV for listening and check that they stay short and
--  percussive. Not a CuBit result.
--
--  @description
--  OUTPUT.dry.wav: each sound at each weight alone (no reverb), a few
--  times (their variations), a
--  hit every Spacing samples. Each dry hit must fall Tail_Floor below its
--  attack's peak by Tail_From after its start (a hit is a thud, not a
--  ringing chord: the old kill sound's arpeggio rang for most of a
--  second). OUTPUT.wav: the same hits over a boss peak's full band, a
--  few a bar, as kills land.
--
--  Usage: neon_sfx_host OUTPUT
------------------------------------------------------------------------------
with Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Neon_Time; use Neon_Time;
with Neon_Composer;
with Neon_Hits; use Neon_Hits;
with Neon_Progression; use Neon_Progression;
with Neon_Synth;
with Wave_Files;

procedure Neon_Sfx_Host is
   package C renames Neon_Composer;
   type Synth_Access is access Neon_Synth.Synth;
   Synth : Synth_Access := new Neon_Synth.Synth;
   Left, Right : Neon_Synth.Block;
   Serial : Unsigned_32 := 0;
   Rate : constant := Sample_Rate;

   Dry_Bass : constant := 36.0;                --  C: the dry hits' chord root
   Repeats : constant := 2;                    --  each sound's dry hits at each weight
   Spacing : constant := 3 * Rate / 4;         --  samples between dry hits
   Attack_Window : constant := Rate / 20;      --  the attack's peak: its first 50 ms
   Tail_From : constant := Rate / 2;           --  the tail is judged from 500 ms on
   Tail_Floor : constant := 0.03;              --  -30 dB of the attack's peak
   Music_Seconds : constant := 16;
   Music_Start : constant := 2 * Rate;         --  hits start after the band is in
   Hit_Every : constant := 5;                  --  sixteenths between hits over the music
   Kill_Lag : constant := 700;                 --  samples after the step (as kills land)
   Heavy_Every : constant := 7;                --  of the hits over the music
   Light_Every : constant := 3;
   Pan_Side : constant := 0.4;

   procedure Hit (Sound : Hit_Sound; W : Hit_Weight; At_Time : Samples; Bass : Float;
                  Pan : Pan_Position := 0.0) is
   begin
      Neon_Synth.Schedule (Synth.all, Hit_Note (Sound, W, Bass_Pitch (Bass), Serial, At_Time, Pan));
      Serial := Serial + 1;
   end Hit;

   Failures : Natural := 0;
begin
   --  Dry: every weight alone; the level is judged per hit.
   declare
      Wave : Wave_Files.Writer;
      Weights : constant Natural := Hit_Weight'Pos (Hit_Weight'Last) + 1;
      Per_Sound : constant Natural := Repeats * Weights;
      Hits : constant Natural := Per_Sound * (Hit_Sound'Pos (Hit_Sound'Last) + 1);
      Total : constant Natural := (Hits + 2) * Spacing;   --  a spacing's lead-in (the mix settles)
      type Levels is array (Natural range <>) of Float;
      Attack, Tail : Levels (0 .. Hits - 1) := [others => 0.0];
      Done : Natural := 0;
      Frames : Natural;
      Index, Into : Natural;
   begin
      Neon_Synth.Start (Synth.all, 7);
      Neon_Synth.Set_Targets (Synth.all, 0, (Pad_Level => 0.0, Cutoff => 1.0, Reverb_Wet => 0.0,
                                             Room_Level => 0.0, others => <>));
      for K in 0 .. Hits - 1 loop
         Hit (Hit_Sound'Val (K / Per_Sound), Hit_Weight'Val (K mod Per_Sound / Repeats),
              Samples ((K + 1) * Spacing), Dry_Bass);
      end loop;
      Wave_Files.Create (Wave, Ada.Command_Line.Argument (1) & ".dry.wav");
      while Done < Total loop
         Frames := Natural'Min (Neon_Synth.Maximum_Block, Total - Done);
         Neon_Synth.Render (Synth.all, Left, Right, Frames);
         for F in 1 .. Frames loop
            Index := (Done + F - 1) / Spacing;
            Into := (Done + F - 1) mod Spacing;
            if Index in 1 .. Hits then
               Index := Index - 1;
               if Into < Attack_Window then
                  Attack (Index) := Float'Max (Attack (Index), abs Left (F));
               elsif Into >= Tail_From then
                  Tail (Index) := Float'Max (Tail (Index), abs Left (F));
               end if;
            end if;
         end loop;
         Wave_Files.Write (Wave, Left, Right, Frames);
         Done := Done + Frames;
      end loop;
      Wave_Files.Close (Wave);
      for Sound in Hit_Sound loop
         for W in Hit_Weight loop
            declare
               Worst : Float := 0.0;
               Loudest : Float := 0.0;
            begin
               for R in 0 .. Repeats - 1 loop
                  Index := Hit_Sound'Pos (Sound) * Per_Sound + Hit_Weight'Pos (W) * Repeats + R;
                  Loudest := Float'Max (Loudest, Attack (Index));
                  Worst := Float'Max (Worst, Tail (Index) / Float'Max (Attack (Index), 1.0e-6));
               end loop;
               Put_Line ("NEON-SFX: " & Hit_Sound'Image (Sound) & " " & Hit_Weight'Image (W) & " peak"
                         & Natural'Image (Natural (1000.0 * Loudest)) & "/1000 tail"
                         & Natural'Image (Natural (1000.0 * Worst)) & "/1000 of the peak"
                         & (if Worst < Tail_Floor and then Loudest > 0.0 then " PASS" else " FAIL"));
               if Worst >= Tail_Floor or else Loudest = 0.0 then
                  Failures := Failures + 1;
               end if;
            end;
         end loop;
      end loop;
   end;

   --  Over the music: a boss-practice peak (the full band), hits on steps.
   declare
      Wave : Wave_Files.Writer;
      Comp : C.Composer;
      Batch : C.Note_Batch;
      Info : C.Step_Record;
      Mix : C.Mix_Targets;
      Mood : constant C.Mood := (Scene => C.Play, Playlist => 36, Run => 1, Start_Stage => 2,
                                 Boss_Practice => True, others => <>);
      Total : constant Samples := Samples (Music_Seconds * Rate);
      Done : Samples := 0;
      Frames : Natural;
      Steps, Placed : Natural := 0;

      procedure Render_Until (T : Samples) is
      begin
         while Done < T loop
            Frames := Natural'Min (Neon_Synth.Maximum_Block, Natural (T - Done));
            Neon_Synth.Render (Synth.all, Left, Right, Frames);
            Wave_Files.Write (Wave, Left, Right, Frames);
            Done := Done + Samples (Frames);
         end loop;
      end Render_Until;
   begin
      Synth := new Neon_Synth.Synth;
      Neon_Synth.Start (Synth.all, 7);
      C.Start (Comp, 7);
      Wave_Files.Create (Wave, Ada.Command_Line.Argument (1) & ".wav");
      while C.Next_Start (Comp) < Total loop
         Batch.Count := 0;
         C.Compose_Next (Comp, Mood, Batch, Info, Mix);
         for I in 1 .. Batch.Count loop
            Neon_Synth.Schedule (Synth.all, Batch.Items (I));
         end loop;
         Neon_Synth.Set_Targets
           (Synth.all, Info.Start,
            (Pad_Level => Mix.Pad_Level, Cutoff => Mix.Cutoff, Delay_Samples => Mix.Delay_Samples,
             Echo_Feedback => Mix.Echo_Feedback, Wobble => Mix.Wobble, Reverb_Wet => Mix.Reverb_Wet,
             Reverb_Room => Mix.Reverb_Room, Room_Level => Mix.Room_Level));
         Steps := Steps + 1;
         if Info.Start > Music_Start and then Steps mod Hit_Every = 0 then
            Placed := Placed + 1;
            Hit (Hit_Sound'Val (Placed mod (Hit_Sound'Pos (Hit_Sound'Last) + 1)),
                 (if Placed mod Heavy_Every = 0 then Heavy
                  elsif Placed mod Light_Every = 0 then Light else Regular),
                 Info.Start + Kill_Lag, Info.Chord.Bass,
                 Pan => (if Placed mod 2 = 0 then -Pan_Side else Pan_Side));
         end if;
         Render_Until (Info.Start);
      end loop;
      Render_Until (Total);
      Wave_Files.Close (Wave);
      Put_Line ("NEON-SFX: over the music:" & Natural'Image (Placed) & " hits, dropped notes"
                & Natural'Image (Neon_Synth.Dropped_Notes (Synth.all)));
   end;
   if Failures /= 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Neon_Sfx_Host;
