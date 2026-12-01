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
--  And over long runs (a boss falls after Boss_Bars of its peak), tracks:
--  - the same seed composes the same notes;
--  - each track lasts its target within a phrase, ends in an outro, holds
--    one style and one call rhythm, and the next differs in style, chords
--    and call;
--  - the lead's and the bell's notes on the beat are tones of the chord's
--    triad;
--  - the stages' forms include both presets, each stage has one lift
--    (the warden's downbeat) and reaches its peak (the boss's);
--  - the track checks reject a track that never switches and one that
--    switches every section.
--  Not a CuBit result.
------------------------------------------------------------------------------
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with Neon_Time; use Neon_Time;
with Neon_Composer; use Neon_Composer;
with Neon_Notes; use Neon_Notes;
with Neon_Style; use Neon_Style;

procedure Neon_Music_Tests is
   Failed : Boolean := False;
   procedure Check (Ok : Boolean; What : String) is
   begin
      Put_Line ("NEON-MUSIC: " & (if Ok then "PASS " else "FAIL ") & What);
      Failed := Failed or else not Ok;
   end Check;

   Note_Ceiling : constant := 20_000;
   type Playlist_Seed_List is array (Positive range <>) of Playlist_Seed;
   type Step_Counts is array (Positive range <>) of Scale_Steps;
   Scale_Steps_List : constant Step_Counts := [0, 2, 4];   --  root, third, fifth
   Octave_Semitones : constant := 12;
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
   ---------------------------------------------------------------------------
   --  Tracks
   ---------------------------------------------------------------------------
   Track_Ceiling : constant := 32;
   Boss_Bars : constant := 8;            --  peak bars before the script's boss falls
   Phrase_Bars : constant := 4;
   Track_Seconds : constant := 120;      --  Neon_Composer's
   type Track_Record is record
      First_Bar, Bars : Natural := 0;
      Target : Natural := 0;
      Style_Name : Name_Text := [others => ' '];
      Styles : Natural := 0;             --  style changes inside it
      Ended_In_Outro : Boolean := False;
      Chords : Unsigned_64 := 0;         --  a hash of its first chord roots
      Call : Rhythm := [others => False];
      Calls : Natural := 0;              --  call rhythms it played (1: held)
   end record;
   type Track_Table is array (1 .. Track_Ceiling) of Track_Record;
   type Track_Run is record
      Tracks : Track_Table;
      Count : Natural := 0;
      Digest : Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
      Off_Chord : Natural := 0;          --  beat melody notes off the triad
      Beat_Notes : Natural := 0;
      Drop_Stages, Drifting_Stages : Natural := 0;   --  complete stages of each form
      Stages, Lifts, Peaks : Natural := 0;
   end record;

   --  The track rules, on a run's tracks (all but the last, cut off).
   function Tracks_Hold (R : Track_Run; Name : String; Quiet : Boolean := False) return Boolean is
      Ok : Boolean := R.Count >= 3;
      procedure Fail (What : String) is
      begin
         Ok := False;
         if not Quiet then
            Put_Line ("NEON-MUSIC:   " & Name & ": " & What);
         end if;
      end Fail;
   begin
      for I in 1 .. R.Count - 1 loop
         declare
            T : Track_Record renames R.Tracks (I);
            N : Track_Record renames R.Tracks (I + 1);
         begin
            if abs (T.Bars - T.Target) > Phrase_Bars + 1 then
               Fail ("track" & I'Image & " lasted" & T.Bars'Image & " bars, its target" & T.Target'Image);
            end if;
            if not T.Ended_In_Outro or else T.Styles /= 0 then
               Fail ("track" & I'Image & " changed inside, or ended without its outro");
            end if;
            if T.Calls > 1 then
               Fail ("track" & I'Image & " played" & T.Calls'Image & " call rhythms");
            end if;
            if N.Style_Name = T.Style_Name or else N.Chords = T.Chords or else N.Call = T.Call then
               Fail ("track" & Natural'Image (I + 1) & " repeats track" & I'Image);
            end if;
         end;
      end loop;
      return Ok;
   end Tracks_Hold;

   procedure Compose_Tracks (Playlist : Playlist_Seed; Seed : Unsigned_64; Bars : Positive;
                             R : out Track_Run) is
      Comp : Composer;
      Batch : Note_Batch;
      Info : Step_Record;
      Mix : Mix_Targets;
      M : Mood := (Scene => Play, Playlist => Playlist, Run => 1, others => <>);
      Peak_Bars, Bar_Count, Chord_Bars : Natural := 0;
      Last_Track : Natural := 0;
      Last_Section : Section_Kind := Title_Theme;
      Last_Stage : Natural := 0;
      Phrase_Start : Samples := 0;
      Phrase : Rhythm := [others => False];
      Stage_Has_Drop : Boolean := False;
      Peak_Stage : Natural := 0;
      function Triad_Tone (Pitch : Float; Ch : Chord_Value; Mode : Mode_Kind) return Boolean is
        (for some K of Scale_Steps_List => (Natural (Pitch) - (Ch.Root + Interval (Mode, Ch.Degree, K)))
                                            mod Octave_Semitones = 0);
      procedure Close_Phrase is
      begin
         if R.Count > 0 and then (for some S of Phrase => S) then
            declare
               T : Track_Record renames R.Tracks (R.Count);
            begin
               if T.Calls = 0 then
                  T.Call := Phrase;
                  T.Calls := 1;
               elsif Phrase /= T.Call then
                  T.Calls := T.Calls + 1;
               end if;
            end;
         end if;
         Phrase := [others => False];
      end Close_Phrase;
   begin
      R := (others => <>);
      Start (Comp, Seed);
      while Bar_Count < Bars loop
         Batch.Count := 0;
         Compose_Next (Comp, M, Batch, Info, Mix);
         if Info.Step = 0 then
            --  Tracks.
            if Info.Stage > 0 and then Info.Track /= Last_Track then
               if R.Count > 0 then
                  R.Tracks (R.Count).Bars := Info.Bar - R.Tracks (R.Count).First_Bar;
                  R.Tracks (R.Count).Ended_In_Outro := Last_Section = Outro;
               end if;
               Close_Phrase;
               R.Count := Natural'Min (Track_Ceiling, R.Count + 1);
               R.Tracks (R.Count) :=
                 (First_Bar => Info.Bar, Style_Name => Info.Name,
                  Target => Track_Seconds * Sample_Rate / (Steps_Per_Bar * Info.Length), others => <>);
               Last_Track := Info.Track;
               Chord_Bars := 0;
            elsif R.Count > 0 and then Info.Name /= R.Tracks (R.Count).Style_Name then
               R.Tracks (R.Count).Styles := R.Tracks (R.Count).Styles + 1;
            end if;
            if R.Count > 0 and then Info.Section in Groove | Intro and then Chord_Bars < 8 then
               R.Tracks (R.Count).Target := Natural'Max
                 (R.Tracks (R.Count).Target, Track_Seconds * Sample_Rate / (Steps_Per_Bar * Info.Length));
               R.Tracks (R.Count).Chords := R.Tracks (R.Count).Chords * 31 + Unsigned_64 (Info.Chord.Root);
               Chord_Bars := Chord_Bars + 1;
            end if;
            --  Phrases (the call's two bars from each phrase start).
            if Info.Section_Bar mod Phrase_Bars = 0 then
               Close_Phrase;
               Phrase_Start := Info.Start;
            end if;
            --  Stages: forms, lifts, peaks.
            if Info.Stage /= Last_Stage and then Info.Stage > 0 then
               if Last_Stage > 0 then
                  if Stage_Has_Drop then
                     R.Drop_Stages := R.Drop_Stages + 1;
                  else
                     R.Drifting_Stages := R.Drifting_Stages + 1;
                  end if;
               end if;
               R.Stages := R.Stages + 1;
               Stage_Has_Drop := False;
               Last_Stage := Info.Stage;
            end if;
            Stage_Has_Drop := Stage_Has_Drop or else Info.Section = Drop;
            if Info.Lift then
               R.Lifts := R.Lifts + 1;
            end if;
            if Info.Section = Peak and then Peak_Stage /= Info.Stage then
               R.Peaks := R.Peaks + 1;
               Peak_Stage := Info.Stage;
            end if;
            Last_Section := Info.Section;
            --  The script: the boss falls after Boss_Bars of the peak.
            Bar_Count := Bar_Count + 1;
            if Info.Section = Peak then
               Peak_Bars := Peak_Bars + 1;
               if Peak_Bars >= Boss_Bars then
                  M.Defeated_Stage := Info.Stage;
               end if;
            else
               Peak_Bars := 0;
            end if;
         end if;
         for I in 1 .. Batch.Count loop
            declare
               N : constant Note := Batch.Items (I);
            begin
               R.Digest := (R.Digest xor Unsigned_64 (N.At_Time mod 2**32)) * 16#100_0000_01B3#;
               R.Digest := (R.Digest xor Unsigned_64 (Integer (N.Pitch * 8.0) mod 2**16)) * 16#100_0000_01B3#;
               if N.Voice in Lead | Bell and then Info.Step mod 4 = 0 then
                  R.Beat_Notes := R.Beat_Notes + 1;
                  if not Triad_Tone (N.Pitch, Info.Chord, Info.Mode) then
                     R.Off_Chord := R.Off_Chord + 1;
                  end if;
               end if;
               if N.Voice = Lead and then Info.Section in Groove | Drop | Breakdown | Peak
                 and then N.At_Time >= Phrase_Start
               then
                  declare
                     At_Step : constant Natural := Natural (N.At_Time - Phrase_Start) / Info.Length;
                  begin
                     if At_Step in Rhythm'Range then
                        Phrase (At_Step) := True;
                     end if;
                  end;
               end if;
            end;
         end loop;
      end loop;
   end Compose_Tracks;

   Long_Bars : constant := 400;
begin
   --  Notes a bar at least: the riffless composer (a8cdd09e6) played 7 in
   --  this funk (its drop runs double-time eighths), 8 in this outrun and
   --  2 in this lo-fi, where its long roots rang into the kicks; it had no
   --  ghosts, and redrew its call every section.
   Run (Neon_Style.Presets (Neon_Style.Mall_Funk), "funk", Funky => True, Busy => 6.0);
   Run (Neon_Style.Presets (Neon_Style.Outrun), "outrun", Funky => False, Busy => 10.0);
   Run (Neon_Style.Presets (Neon_Style.Lo_Fi), "lo-fi", Funky => False, Busy => 3.0);
   --  Tracks, over long runs of three playlists.
   for Playlist of Playlist_Seed_List'(Presets (Mall_Funk), Presets (Outrun), Presets (Lo_Fi)) loop
      declare
         R, Again : Track_Run;
         Name : constant String := "playlist" & Playlist'Image;
      begin
         Compose_Tracks (Playlist, 7, Long_Bars, R);
         Compose_Tracks (Playlist, 7, Long_Bars, Again);
         Check (R.Digest = Again.Digest, Name & ": the same seed composes the same notes");
         Check (Tracks_Hold (R, Name), Name & ":" & R.Count'Image & " tracks, each its length, style "
                & "and call, each next one new");
         Check (R.Off_Chord = 0, Name & ":" & R.Beat_Notes'Image & " melody notes on the beat,"
                & R.Off_Chord'Image & " off the chord's triad");
         --  (The run's last stage may be cut off before them.)
         Check (R.Lifts in R.Stages - 1 .. R.Stages and then R.Peaks in R.Stages - 1 .. R.Stages
                and then R.Lifts >= R.Peaks,
                Name & ":" & R.Stages'Image & " stages," & R.Lifts'Image & " lifts (the warden's),"
                & R.Peaks'Image & " peaks (the boss's), whatever their form");
         --  The mutations: one track throughout, or a new one every
         --  section, must fail the track rules.
         declare
            Constant_Track : Track_Run := R;
            Churn : Track_Run := R;
         begin
            Constant_Track.Count := 1;
            Constant_Track.Tracks (1).Bars := Long_Bars;
            for I in 1 .. Churn.Count loop
               Churn.Tracks (I).Bars := Phrase_Bars * 2;
            end loop;
            Check (not Tracks_Hold (Constant_Track, Name, Quiet => True)
                   and then not Tracks_Hold (Churn, Name, Quiet => True),
                   Name & ": a track that never switches, or switches every section, fails");
         end;
      end;
   end loop;
   --  Forms: across seeds, both presets; another seed, another music.
   declare
      Drop_Stages, Drifting_Stages : Natural := 0;
      R, Other : Track_Run;
   begin
      for Playlist in Playlist_Seed range 1 .. 6 loop
         Compose_Tracks (Playlist, 7, Long_Bars / 2, R);
         Drop_Stages := Drop_Stages + R.Drop_Stages;
         Drifting_Stages := Drifting_Stages + R.Drifting_Stages;
      end loop;
      Check (Drop_Stages > 0 and then Drifting_Stages > 0,
             "both forms across six playlists:" & Drop_Stages'Image & " stages with a drop,"
             & Drifting_Stages'Image & " drifting");
      Compose_Tracks (Presets (Mall_Funk), 7, Long_Bars / 2, R);
      Compose_Tracks (Presets (Mall_Funk), 8, Long_Bars / 2, Other);
      Check (R.Tracks (1).Call /= Other.Tracks (1).Call and then R.Digest /= Other.Digest,
             "another seed, the same playlist: another melody");
   end;
   if Failed then
      Set_Exit_Status (Failure);
   end if;
end Neon_Music_Tests;
