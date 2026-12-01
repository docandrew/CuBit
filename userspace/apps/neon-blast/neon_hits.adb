------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body Neon_Hits with SPARK_Mode is

   --  The body's octave: the chord root folded into MIDI 40 .. 51 (82 .. 147 Hz).
   Fold_Low : constant := 40;
   Octave : constant := 12;

   type Hit_Shape is record
      Offset : Float;          --  semitones from the folded root
      Decay : Decay_Scale;     --  on the Hit voice's envelope and snap
      Velocity : Unit_Float;
      Snap : Unit_Float;       --  the noise snap's brightness and level
      Length : Positive;       --  samples until the envelope releases
   end record;
   type Shape_Table is array (Hit_Weight) of Hit_Shape;
   Shapes : constant Shape_Table :=
     [Chip      => (Offset => 10.0, Decay => 0.35, Velocity => 0.35, Snap => 0.8, Length => 840),
      Light     => (Offset => 7.0, Decay => 0.6, Velocity => 0.6, Snap => 0.7, Length => 1_440),
      Regular   => (Offset => 0.0, Decay => 1.0, Velocity => 0.85, Snap => 0.5, Length => 2_400),
      Heavy     => (Offset => -7.0, Decay => 1.7, Velocity => 1.0, Snap => 0.35, Length => 4_080),
      Boss_Chip => (Offset => 5.0, Decay => 0.45, Velocity => 0.5, Snap => 0.8, Length => 1_080)];

   --  Each hit's variation, at most this far either way.
   Pitch_Spread : constant := 0.5;     --  semitones
   Snap_Spread : constant := 0.15;
   Decay_Spread : constant := 0.12;    --  of the decay
   Level_Spread : constant := 0.1;     --  of the velocity

   --  -1 .. 1 from a hash of Serial and the draw (a 32-bit mixer).
   Draw_Span : constant := 2_001;
   Draw_Scale : constant := 1_000.0;
   subtype Unit_Spread is Float range -1.0 .. 1.0;
   function Jitter (Serial : Unsigned_32; Draw : Unsigned_32) return Unit_Spread is
      X : Unsigned_32 := Serial * 16#9E37_79B9# + Draw * 16#7F4A_7C15# + 16#2545_F491#;
   begin
      X := X xor Shift_Right (X, 15);
      X := X * 16#85EB_CA6B#;
      X := X xor Shift_Right (X, 13);
      X := X * 16#C2B2_AE35#;
      X := X xor Shift_Right (X, 16);
      return Float (X mod Draw_Span) / Draw_Scale - 1.0;
   end Jitter;

   function Clamp (X, Low, High : Float) return Float is
     (if X < Low then Low elsif X > High then High else X)
     with Pre => Low <= High, Post => Clamp'Result in Low .. High;

   function Hit_Note (Sound : Hit_Sound; Weight : Hit_Weight; Bass : Bass_Pitch; Serial : Unsigned_32;
                      At_Time : Samples; Pan : Pan_Position) return Note is
      S : constant Hit_Shape := Shapes (Weight);
      Root : constant Integer := Integer (Bass);
      Folded : constant Float := Float (Fold_Low + (Root - Fold_Low) mod Octave);
      Pitch : constant Float :=
        Clamp (Folded + S.Offset + Pitch_Spread * Jitter (Serial, 1), 0.0, 127.0);
      Snap : constant Float := Clamp (S.Snap + Snap_Spread * Jitter (Serial, 2), 0.0, 1.0);
      Decay : constant Decay_Scale :=
        Clamp (S.Decay * (1.0 + Decay_Spread * Jitter (Serial, 3)),
               Decay_Scale'First, Decay_Scale'Last);
      Velocity : constant Float := S.Velocity * (1.0 + Level_Spread * Jitter (Serial, 4));
   begin
      return (At_Time => At_Time, Voice => Voice_Of (Sound), Pitch => Pitch, Velocity => Velocity,
              Length => S.Length, Pan => Pan, Tone => Snap, Decay => Decay, Glide => 0.0);
   end Hit_Note;

end Neon_Hits;
