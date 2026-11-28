------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Neon Blast's enemy-hit sounds: which note a hit or a kill plays.
--
--  @description
--  A hit is one voice: the struck kind's sound (Neon_Progression's
--  Hit_Sound_Of: thump, crunch, knock or smash, Neon_Synth's Hit_Voice
--  instruments), a body swept down from above its pitch and a noise part.
--  Its body is tuned to the root
--  of the chord playing, folded into one low octave, so hits sit above the
--  kick and in key. Its weight sets the pitch offset, the length, the level
--  and the snap's brightness: a chip on an armoured enemy is quiet, short
--  and high, a heavy enemy's kill low and long. Each hit is varied a
--  little (pitch, snap, length, level) by a hash of its serial number, so
--  repeats do not fatigue and a replay hears the same variations.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with Neon_Time; use Neon_Time;
with Neon_Notes; use Neon_Notes;
with Neon_Progression; use Neon_Progression;

package Neon_Hits with SPARK_Mode is

   type Hit_Weight is
     (Chip,        --  a shot that damages an enemy without killing it
      Light,       --  a small enemy's kill (a splinter)
      Regular,     --  an enemy's kill
      Heavy,       --  a big enemy's kill (a torus)
      Boss_Chip);  --  a shot into a boss

   --  The weight of a kill by its explosion's size (Neon_Sim.Kill).
   Light_Below : constant := 0.8;
   Heavy_From : constant := 1.5;
   function Kill_Weight (Size : Float) return Hit_Weight is
     (if Size < Light_Below then Light elsif Size < Heavy_From then Regular else Heavy);

   --  The bass is a MIDI note number (the chord's bass, Neon_Composer).
   subtype Bass_Pitch is Float range 0.0 .. 127.0;
   subtype Pan_Position is Float range -1.0 .. 1.0;

   type Hit_Voices is array (Hit_Sound) of Hit_Voice;
   Voice_Of : constant Hit_Voices :=
     [Thump => Hit_Thump, Crunch => Hit_Crunch, Knock => Hit_Knock, Smash => Hit_Smash];

   --  The note hit number Serial, of this sound and weight, plays at At_Time.
   function Hit_Note (Sound : Hit_Sound; Weight : Hit_Weight; Bass : Bass_Pitch; Serial : Unsigned_32;
                      At_Time : Samples; Pan : Pan_Position) return Note
     with Post => Hit_Note'Result.Voice = Voice_Of (Sound) and then Hit_Note'Result.At_Time = At_Time
                  and then Hit_Note'Result.Pitch in Bass_Pitch;

end Neon_Hits;
