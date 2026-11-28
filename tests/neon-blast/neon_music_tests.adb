------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Linux-hosted: the composer's bass grooves and its hook holds. For a
--  funk, an outrun and a lo-fi playlist, a run from stage 1 to its
--  breakdown (one style), composed only (no synthesis):
--  - the bass is busy enough in the groove and drop (notes a bar), with
--    ghosts and pops in the funk, and no bass note rings into a kick (room
--    for the kick);
--  - the lead's call keeps one rhythm through the style's phrases (the
--    hook comes back instead of being redrawn every section).
--  Not a CuBit result.
------------------------------------------------------------------------------
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Neon_Time; use Neon_Time;
with Neon_Composer; use Neon_Composer;
with Neon_Notes; use Neon_Notes;
with Neon_Style;

procedure Neon_Music_Tests is
   Failed : Boolean := False;
   procedure Check (Ok : Boolean; What : String) is
   begin
      Put_Line ("NEON-MUSIC: " & (if Ok then "PASS " else "FAIL ") & What);
      Failed := Failed or else not Ok;
   end Check;

   Note_Ceiling : constant := 20_000;
   Bar_Ceiling : constant := 64;
   type Note_Table is array (1 .. Note_Ceiling) of Note;
   type Kick_Table is array (1 .. Note_Ceiling) of Samples;
   --  A call's rhythm: which steps of its two bars start a lead note.
   type Rhythm is array (0 .. 2 * Steps_Per_Bar - 1) of Boolean;
   type Rhythm_Table is array (1 .. Bar_Ceiling) of Rhythm;

   Ghost_Below : constant := 1.0;        --  a bass note this short-decayed is a ghost
   Kick_Slack : constant := 4;           --  of a step: humanize may start a note this late

   procedure Run (Playlist : Neon_Style.Playlist_Seed; Name : String; Funky : Boolean;
                  Busy : Float) is
      type Notes_Access is access Note_Table;
      type Kicks_Access is access Kick_Table;
      Notes : constant Notes_Access := new Note_Table;
      Kicks : constant Kicks_Access := new Kick_Table;
      Note_Count, Kick_Count : Natural := 0;
      Comp : Composer;
      Batch : Note_Batch;
      Info : Step_Record;
      Mix : Mix_Targets;
      Mood_Now : constant Mood := (Scene => Play, Playlist => Playlist, Run => 1, others => <>);
      Step_Length : Step_Samples := Default_Step;
      Busy_Bars, Busy_Bass, Ghosts, Pops, Into_Kicks : Natural := 0;
      Calls : Rhythm_Table := [others => [others => False]];
      Call_Count : Natural := 0;
      Phrase_Start : Samples := 0;
      In_Call : Boolean := False;
      Last_Bass_Pitch : Float := 0.0;
      Reached_Breakdown : Boolean := False;
   begin
      Start (Comp, 7);
      while not Reached_Breakdown loop
         Batch.Count := 0;
         Compose_Next (Comp, Mood_Now, Batch, Info, Mix);
         Reached_Breakdown := Info.Section = Breakdown;
         Step_Length := Info.Length;
         if Info.Kick and then Kick_Count < Note_Ceiling then
            Kick_Count := Kick_Count + 1;
            Kicks (Kick_Count) := Info.Start;
         end if;
         if Info.Section in Groove | Drop and then Info.Step = 0 then
            Busy_Bars := Busy_Bars + 1;
         end if;
         --  A phrase's call: its first two bars (sections start on phrases).
         if Info.Step = 0 and then Info.Section in Intro | Groove | Build | Drop
           and then Info.Section_Bar mod 4 = 0
         then
            Phrase_Start := Info.Start;
            Call_Count := Natural'Min (Bar_Ceiling, Call_Count + 1);
            In_Call := True;
         end if;
         for I in 1 .. Batch.Count loop
            declare
               N : constant Note := Batch.Items (I);
            begin
               if N.Voice = Bass and then Info.Section in Groove | Drop then
                  Busy_Bass := Busy_Bass + 1;
                  if N.Decay < Ghost_Below then
                     Ghosts := Ghosts + 1;
                  elsif N.Pitch - Last_Bass_Pitch >= 12.0 then
                     Pops := Pops + 1;
                  end if;
                  Last_Bass_Pitch := N.Pitch;
                  if Note_Count < Note_Ceiling then
                     Note_Count := Note_Count + 1;
                     Notes (Note_Count) := N;
                  end if;
               elsif N.Voice = Lead and then In_Call and then Call_Count > 0
                 and then N.At_Time >= Phrase_Start
               then
                  declare
                     At_Step : constant Natural := Natural (N.At_Time - Phrase_Start) / Step_Length;
                  begin
                     if At_Step in Rhythm'Range then
                        Calls (Call_Count) (At_Step) := True;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end loop;
      --  Room for the kick: a drop bass note ends by the next kick after it.
      for I in 1 .. Note_Count loop
         declare
            N : constant Note := Notes (I);
            Ends : constant Samples := N.At_Time + Samples (N.Length);
         begin
            for K in 1 .. Kick_Count loop
               if Kicks (K) > N.At_Time + Samples (Step_Length / Kick_Slack) then
                  if Ends > Kicks (K) + Samples (Step_Length / Kick_Slack) then
                     Into_Kicks := Into_Kicks + 1;
                  end if;
                  exit;
               end if;
            end loop;
         end;
      end loop;
      declare
         Per_Bar : constant Float := Float (Busy_Bass) / Float (Natural'Max (1, Busy_Bars));
         Rhythms, Called : Natural := 0;
         Seen : Rhythm_Table := [others => [others => False]];
         Known : Boolean;
      begin
         Check (Per_Bar >= Busy,
                Name & ": the groove's and drop's bass plays" & Natural'Image (Natural (Per_Bar))
                & " notes a bar");
         Check (Into_Kicks = 0, Name & ": no bass note rings into a kick (" & Into_Kicks'Image & ")");
         if Funky then
            Check (Ghosts > 0 and then Pops > 0,
                   Name & ": ghost notes" & Ghosts'Image & ", octave pops" & Pops'Image);
         end if;
         for I in 1 .. Call_Count loop
            if (for some S of Calls (I) => S) then
               Called := Called + 1;
               Known := False;
               for J in 1 .. Rhythms loop
                  Known := Known or else Seen (J) = Calls (I);
               end loop;
               if not Known then
                  Rhythms := Rhythms + 1;
                  Seen (Rhythms) := Calls (I);
               end if;
            end if;
         end loop;
         Check (Called >= 2 and then Rhythms = 1,
                Name & ": the hook's rhythm holds over" & Called'Image & " called phrases ("
                & Rhythms'Image & " rhythms)");
      end;
   end Run;
begin
   --  Notes a bar at least: the riffless composer (a8cdd09e6) played 7 in
   --  this funk (its drop runs double-time eighths), 8 in this outrun and
   --  2 in this lo-fi, where its long roots rang into the kicks; it had no
   --  ghosts, and redrew its call every section.
   Run (Neon_Style.Presets (Neon_Style.Mall_Funk), "funk", Funky => True, Busy => 6.0);
   Run (Neon_Style.Presets (Neon_Style.Outrun), "outrun", Funky => False, Busy => 10.0);
   Run (Neon_Style.Presets (Neon_Style.Lo_Fi), "lo-fi", Funky => False, Busy => 3.0);
   if Failed then
      Set_Exit_Status (Failure);
   end if;
end Neon_Music_Tests;
