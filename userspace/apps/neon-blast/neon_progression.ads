------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Neon Blast's difficulty curve as data: the enemies (and how hitting
--  each sounds), the stage table
--  (speed, crowd and spawn rates), when each enemy kind first arrives, and
--  the boss ladder (each encounter's bullets, escorts and health).
--
--  @description
--  The simulation (Neon_Sim) reads every number of the curve from here.
--  A stage's row sets how fast enemies move (a percentage of the
--  reference speeds in Neon_Sim), how many may be alive (its crowd, plus
--  the section's energy), how big and how frequent the cube swarms are,
--  and how often the stage's other kinds ("features") join. Stages past
--  the table keep its last row.
--
--  Kinds arrive one at a time, every other stage: a kind's first stage is
--  its introduction (the stage's features favour it). The warden, the
--  mini-boss of the drop, arrives between two of them.
--
--  The boss (the totem, at each stage's peak) climbs a ladder: encounter
--  N is stage N's totem (a run started at stage S meets encounter S
--  first). The first is the boss alone: no escorts, no bullets. Then the
--  two axes take turns, one small step each: a few bullets, then a few
--  escorts, then more bullets, then more escorts, and so on. Each fire
--  level shoots strictly more orbs a bar than the one before, and each
--  escort level brings strictly more enemies. The warden climbs the same
--  ladder from its own first stage.
--
--  The ladder's shape, the levels' growth, the stage table's monotone
--  ramp and the introductions' spacing are proved (tests/neon-blast/
--  prove.sh, level 2): the Lemma_ procedures' postconditions.
------------------------------------------------------------------------------
package Neon_Progression with SPARK_Mode is

   type Enemy_Kind is
     (Cube, Pyramid, Torus, Shard, Splinter,
      Strobe,     --  jumps on the bar to the mark it set a beat before
      Dropper,    --  charges through a build, bursts and strikes on the drop
      Sentry,     --  fires an aimed bolt on every snare
      Warden,     --  mini-boss: the drop's
      Totem);     --  boss: the stage's peak
   subtype Boss_Kind is Enemy_Kind range Warden .. Totem;
   --  How a hit on each kind sounds (Neon_Hits plays it at the hit's
   --  weight): the round thump for the plain cube, the dry knock for the
   --  small, quick and hard-shelled, the crunch for those that shatter or
   --  crackle, the smash for the heavy ones and the bosses.
   type Hit_Sound is (Thump, Crunch, Knock, Smash);
   type Hit_Sounds is array (Enemy_Kind) of Hit_Sound;
   Hit_Sound_Of : constant Hit_Sounds :=
     [Cube => Thump, Pyramid => Knock, Torus => Smash, Shard => Crunch, Splinter => Knock,
      Strobe => Crunch, Dropper => Smash, Sentry => Knock, Warden => Smash, Totem => Smash];

   --  The kinds a stage introduces, in the order they arrive.
   type Arrival is (First, Second, Third, Fourth, Fifth, Sixth, Seventh, Eighth);
   type Arrival_Kinds is array (Arrival) of Enemy_Kind;
   Arrivals : constant Arrival_Kinds :=
     [Cube, Pyramid, Strobe, Sentry, Torus, Dropper, Shard, Warden];

   ---------------------------------------------------------------------------
   --  Stages
   ---------------------------------------------------------------------------
   Table_Stages : constant := 14;
   subtype Table_Stage is Positive range 1 .. Table_Stages;
   --  A stage's row (stage 0, the title, reads the first).
   function Row_Of (Stage : Natural) return Table_Stage is
     (if Stage = 0 then 1 elsif Stage > Table_Stages then Table_Stages else Stage);

   subtype Speed_Percent is Positive range 50 .. 150;     --  of the reference speeds
   subtype Crowd_Size is Positive range 1 .. 64;           --  living enemies, before energy
   subtype Group_Size is Positive range 1 .. 4;            --  enemies a spawn brings
   subtype Beat_Interval is Positive range 1 .. 4;         --  beats between spawns
   subtype Bar_Interval is Positive range 1 .. 8;          --  bars between spawns
   subtype Drop_Chance is Natural range 0 .. 100;          --  percent of scored kills
   subtype Kill_Count is Positive range 1 .. 64;

   type Stage_Row is record
      Speed : Speed_Percent;
      Crowd : Crowd_Size;
      Swarm : Group_Size;              --  cubes in a swarm
      Swarm_Every : Beat_Interval;     --  beats between swarms in the grooves and drops
      Feature_Every : Bar_Interval;    --  bars between the other kinds' spawns
      Feature_Group : Group_Size;
      Drop_Percent : Drop_Chance;      --  a scored kill drops a powerup this often
      Drop_Guarantee : Kill_Count;     --  and surely after this many kills without one
   end record;
   type Stage_Table is array (Table_Stage) of Stage_Row;
   Stages : constant Stage_Table :=
     [1  => (Speed => 82,  Crowd => 5,  Swarm => 1, Swarm_Every => 2, Feature_Every => 4, Feature_Group => 1,
            Drop_Percent => 10, Drop_Guarantee => 5),
      2  => (Speed => 84,  Crowd => 6,  Swarm => 1, Swarm_Every => 2, Feature_Every => 4, Feature_Group => 1,
            Drop_Percent => 8, Drop_Guarantee => 8),
      3  => (Speed => 86,  Crowd => 7,  Swarm => 1, Swarm_Every => 2, Feature_Every => 4, Feature_Group => 1,
            Drop_Percent => 7, Drop_Guarantee => 10),
      4  => (Speed => 88,  Crowd => 8,  Swarm => 1, Swarm_Every => 2, Feature_Every => 4, Feature_Group => 1,
            Drop_Percent => 6, Drop_Guarantee => 12),
      5  => (Speed => 90,  Crowd => 10, Swarm => 2, Swarm_Every => 2, Feature_Every => 4, Feature_Group => 1,
            Drop_Percent => 6, Drop_Guarantee => 12),
      6  => (Speed => 92,  Crowd => 11, Swarm => 2, Swarm_Every => 2, Feature_Every => 3, Feature_Group => 1,
            Drop_Percent => 5, Drop_Guarantee => 14),
      7  => (Speed => 94,  Crowd => 12, Swarm => 2, Swarm_Every => 2, Feature_Every => 3, Feature_Group => 1,
            Drop_Percent => 5, Drop_Guarantee => 14),
      8  => (Speed => 96,  Crowd => 14, Swarm => 2, Swarm_Every => 2, Feature_Every => 3, Feature_Group => 1,
            Drop_Percent => 5, Drop_Guarantee => 16),
      9  => (Speed => 98,  Crowd => 15, Swarm => 2, Swarm_Every => 2, Feature_Every => 3, Feature_Group => 1,
            Drop_Percent => 5, Drop_Guarantee => 16),
      10 => (Speed => 100, Crowd => 16, Swarm => 3, Swarm_Every => 2, Feature_Every => 2, Feature_Group => 1,
            Drop_Percent => 5, Drop_Guarantee => 16),
      11 => (Speed => 102, Crowd => 18, Swarm => 3, Swarm_Every => 2, Feature_Every => 2, Feature_Group => 1,
            Drop_Percent => 4, Drop_Guarantee => 18),
      12 => (Speed => 104, Crowd => 19, Swarm => 3, Swarm_Every => 2, Feature_Every => 2, Feature_Group => 2,
            Drop_Percent => 4, Drop_Guarantee => 18),
      13 => (Speed => 106, Crowd => 20, Swarm => 3, Swarm_Every => 1, Feature_Every => 2, Feature_Group => 2,
            Drop_Percent => 4, Drop_Guarantee => 20),
      14 => (Speed => 108, Crowd => 22, Swarm => 3, Swarm_Every => 1, Feature_Every => 2, Feature_Group => 2,
            Drop_Percent => 4, Drop_Guarantee => 20)];
   function Row (Stage : Natural) return Stage_Row is (Stages (Row_Of (Stage)));

   --  The stage each kind arrives on (Splinter comes with the Shard, and
   --  Totem is every stage's boss).
   type Arrival_Stages is array (Arrival) of Table_Stage;
   Arrives : constant Arrival_Stages :=
     [First => 1, Second => 3, Third => 5, Fourth => 7, Fifth => 9, Sixth => 11, Seventh => 13,
      Eighth => 6];
   --  Stages between two kinds' arrivals, at least.
   Arrival_Gap : constant := 2;
   subtype Regular_Arrival is Arrival range First .. Seventh;

   function Arrival_Of (Kind : Enemy_Kind) return Arrival is
     (case Kind is
        when Cube => First, when Pyramid => Second, when Strobe => Third, when Sentry => Fourth,
        when Torus => Fifth, when Dropper => Sixth, when Shard | Splinter => Seventh,
        when Warden => Eighth, when Totem => First);
   function Arrived (Kind : Enemy_Kind; Stage : Natural) return Boolean is
     (Row_Of (Stage) >= Arrives (Arrival_Of (Kind)));
   --  The kind this stage introduces, if any.
   function Introduces (Stage : Natural; Kind : Enemy_Kind) return Boolean is
     (Kind /= Totem and then Kind /= Splinter and then Stage = Arrives (Arrival_Of (Kind)));

   ---------------------------------------------------------------------------
   --  The boss ladder
   ---------------------------------------------------------------------------
   --  How a boss fires, by level: an aimed volley every Aimed_Every snares,
   --  a turning spiral every Spiral_Every beats, a ring on each downbeat of
   --  a double-time chase phrase.
   type Fire_Level is range 0 .. 6;
   subtype Volley_Size is Natural range 0 .. 3;
   subtype Spiral_Size is Natural range 0 .. 4;
   subtype Ring_Size is Natural range 0 .. 16;
   subtype Snare_Interval is Positive range 1 .. 2;
   type Fire_Pattern is record
      Aimed : Volley_Size;
      Aimed_Every : Snare_Interval;
      Spiral : Spiral_Size;
      Spiral_Every : Beat_Interval;
      Ring : Ring_Size;
   end record;
   type Fire_Table is array (Fire_Level) of Fire_Pattern;
   Fire : constant Fire_Table :=
     [0 => (Aimed => 0, Aimed_Every => 1, Spiral => 0, Spiral_Every => 1, Ring => 0),
      1 => (Aimed => 1, Aimed_Every => 2, Spiral => 0, Spiral_Every => 1, Ring => 0),
      2 => (Aimed => 1, Aimed_Every => 1, Spiral => 0, Spiral_Every => 1, Ring => 0),
      3 => (Aimed => 1, Aimed_Every => 1, Spiral => 2, Spiral_Every => 2, Ring => 0),
      4 => (Aimed => 3, Aimed_Every => 1, Spiral => 2, Spiral_Every => 2, Ring => 0),
      5 => (Aimed => 3, Aimed_Every => 1, Spiral => 3, Spiral_Every => 1, Ring => 0),
      6 => (Aimed => 3, Aimed_Every => 1, Spiral => 3, Spiral_Every => 1, Ring => 16)];
   --  Orbs a bar (a bar of four beats and two snares, a chase's ring
   --  counted once): what "more bullets" means.
   Beats_Per_Bar : constant := 4;
   Snares_Per_Bar : constant := 2;
   function Orbs_Per_Bar (P : Fire_Pattern) return Natural is
     (P.Aimed * (Snares_Per_Bar / P.Aimed_Every) + P.Spiral * (Beats_Per_Bar / P.Spiral_Every)
      + P.Ring);

   --  Who comes with a boss, by level: Group cubes every Every beats, and
   --  one of the stage's features every Feature_Every bars (0: none).
   type Escort_Level is range 0 .. 6;
   subtype Escort_Group is Natural range 0 .. 3;
   subtype Feature_Interval is Natural range 0 .. 8;
   type Escort_Pattern is record
      Group : Escort_Group;
      Every : Beat_Interval;
      Feature_Every : Feature_Interval;
   end record;
   type Escort_Table is array (Escort_Level) of Escort_Pattern;
   Escorts : constant Escort_Table :=
     [0 => (Group => 0, Every => 4, Feature_Every => 0),
      1 => (Group => 1, Every => 4, Feature_Every => 0),
      2 => (Group => 1, Every => 2, Feature_Every => 0),
      3 => (Group => 1, Every => 2, Feature_Every => 4),
      4 => (Group => 2, Every => 2, Feature_Every => 4),
      5 => (Group => 2, Every => 2, Feature_Every => 2),
      6 => (Group => 2, Every => 1, Feature_Every => 2)];
   --  Escorts in four bars: what "more enemies" means.
   Judged_Bars : constant := 4;
   function Escorts_Per_Judged_Bars (P : Escort_Pattern) return Natural is
     (P.Group * (Judged_Bars * Beats_Per_Bar / P.Every)
      + (if P.Feature_Every = 0 then 0 else Judged_Bars / P.Feature_Every));

   Ladder_Rungs : constant := 13;
   subtype Encounter is Positive range 1 .. Ladder_Rungs;
   subtype Boss_Health is Positive range 1 .. 1_000;
   type Rung is record
      Fires : Fire_Level;
      Escort : Escort_Level;
      Health : Boss_Health;            --  the totem's; the warden has half
   end record;
   type Ladder_Table is array (Encounter) of Rung;
   Ladder : constant Ladder_Table :=
     [1  => (Fires => 0, Escort => 0, Health => 80),
      2  => (Fires => 1, Escort => 0, Health => 100),
      3  => (Fires => 1, Escort => 1, Health => 120),
      4  => (Fires => 2, Escort => 1, Health => 140),
      5  => (Fires => 2, Escort => 2, Health => 160),
      6  => (Fires => 3, Escort => 2, Health => 180),
      7  => (Fires => 3, Escort => 3, Health => 200),
      8  => (Fires => 4, Escort => 3, Health => 220),
      9  => (Fires => 4, Escort => 4, Health => 240),
      10 => (Fires => 5, Escort => 4, Health => 260),
      11 => (Fires => 5, Escort => 5, Health => 280),
      12 => (Fires => 6, Escort => 5, Health => 300),
      13 => (Fires => 6, Escort => 6, Health => 320)];
   Warden_Health_Share : constant := 2;      --  the warden's health is the rung's over this

   --  The totem's rung at a stage, and the warden's (its encounters count
   --  from its own first stage).
   function Totem_Rung (Stage : Natural) return Rung is
     (Ladder (if Stage < 1 then 1 elsif Stage > Ladder_Rungs then Ladder_Rungs else Stage));
   function Warden_Rung (Stage : Natural) return Rung is
     (Totem_Rung (if Stage <= Arrives (Eighth) then 1 else Stage - Arrives (Eighth) + 1));

   ---------------------------------------------------------------------------
   --  Powerups
   ---------------------------------------------------------------------------
   --  A scored kill may drop a powerup (the stage's Drop_Percent, drawn from
   --  the game's seeded generator, and surely after Drop_Guarantee kills
   --  without one); a boss always drops one. A blaster lasts until the
   --  player is hit (or takes another); an extra life is kept, up to
   --  Lives_Ceiling. They arrive one at a time like the enemies, the first
   --  on stage 1 so the player learns it early; a powerup's first drop in a
   --  game, from its stage on, is that powerup.
   type Blaster_Kind is (Single_Shot, Spread_Shot, Rapid_Fire, Pierce_Shot);
   type Powerup_Kind is (Spread_Pickup, Life_Pickup, Rapid_Pickup, Pierce_Pickup);
   subtype Blaster_Pickup is Powerup_Kind
     with Static_Predicate => Blaster_Pickup in Spread_Pickup | Rapid_Pickup | Pierce_Pickup;
   type Powerup_Stages is array (Powerup_Kind) of Table_Stage;
   Powerup_Arrives : constant Powerup_Stages :=
     [Spread_Pickup => 1, Life_Pickup => 2, Rapid_Pickup => 4, Pierce_Pickup => 8];
   function Powerup_Arrived (Kind : Powerup_Kind; Stage : Natural) return Boolean is
     (Row_Of (Stage) >= Powerup_Arrives (Kind));
   subtype Drop_Weight is Positive range 1 .. 8;
   type Powerup_Weights is array (Powerup_Kind) of Drop_Weight;
   Drop_Weights : constant Powerup_Weights :=
     [Spread_Pickup => 3, Life_Pickup => 1, Rapid_Pickup => 3, Pierce_Pickup => 3];
   type Powerup_Blasters is array (Powerup_Kind) of Blaster_Kind;
   Grants : constant Powerup_Blasters :=
     [Spread_Pickup => Spread_Shot, Life_Pickup => Single_Shot, Rapid_Pickup => Rapid_Fire,
      Pierce_Pickup => Pierce_Shot];
   Lives_Ceiling : constant := 5;

   --  A blaster's volley: Shots bolts Fan turns apart, Rate volleys a
   --  32nd note (each pitched to the chord, as every shot), each bolt
   --  passing through Pierces enemies before it stops.
   subtype Shot_Count is Positive range 1 .. 3;
   subtype Fan_Turns is Float range 0.0 .. 0.1;
   subtype Fire_Rate is Positive range 1 .. 2;
   subtype Pierce_Count is Natural range 0 .. 3;
   type Blaster_Traits is record
      Shots : Shot_Count;
      Fan : Fan_Turns;
      Rate : Fire_Rate;
      Pierces : Pierce_Count;
   end record;
   type Blaster_Table is array (Blaster_Kind) of Blaster_Traits;
   Blasters : constant Blaster_Table :=
     [Single_Shot => (Shots => 1, Fan => 0.0, Rate => 1, Pierces => 0),
      Spread_Shot => (Shots => 3, Fan => 0.035, Rate => 1, Pierces => 0),
      Rapid_Fire  => (Shots => 1, Fan => 0.0, Rate => 2, Pierces => 0),
      Pierce_Shot => (Shots => 1, Fan => 0.0, Rate => 1, Pierces => 2)];

   ---------------------------------------------------------------------------
   --  Proved properties of the tables
   ---------------------------------------------------------------------------

   --  The first encounter is the boss alone; then the axes take turns,
   --  bullets first, one level at a time.
   procedure Lemma_Ladder
     with Ghost, Global => null,
          Post => Ladder (1).Fires = 0 and then Ladder (1).Escort = 0
                  and then (for all N in 1 .. Ladder_Rungs - 1 =>
                              (if N mod 2 = 1
                               then Ladder (N + 1).Fires = Ladder (N).Fires + 1
                                    and then Ladder (N + 1).Escort = Ladder (N).Escort
                               else Ladder (N + 1).Escort = Ladder (N).Escort + 1
                                    and then Ladder (N + 1).Fires = Ladder (N).Fires))
                  and then (for all N in 1 .. Ladder_Rungs - 1 =>
                              Ladder (N + 1).Health > Ladder (N).Health);

   --  Level 0 fires nothing and escorts nobody; each level is strictly more.
   procedure Lemma_Levels
     with Ghost, Global => null,
          Post => Orbs_Per_Bar (Fire (0)) = 0 and then Escorts_Per_Judged_Bars (Escorts (0)) = 0
                  and then (for all L in Fire_Level range 1 .. Fire_Level'Last =>
                              Orbs_Per_Bar (Fire (L)) > Orbs_Per_Bar (Fire (L - 1)))
                  and then (for all L in Escort_Level range 1 .. Escort_Level'Last =>
                              Escorts_Per_Judged_Bars (Escorts (L))
                              > Escorts_Per_Judged_Bars (Escorts (L - 1)));

   --  The ramp never eases: each stage is as fast, as crowded and as busy
   --  as the one before, or more, as generous with powerups or less, and a
   --  stage is at most two points faster.
   Speed_Step_Ceiling : constant := 2;
   procedure Lemma_Ramp
     with Ghost, Global => null,
          Post => (for all S in 1 .. Table_Stages - 1 =>
                     Stages (S + 1).Speed >= Stages (S).Speed
                     and then Stages (S + 1).Speed - Stages (S).Speed <= Speed_Step_Ceiling
                     and then Stages (S + 1).Crowd >= Stages (S).Crowd
                     and then Stages (S + 1).Swarm >= Stages (S).Swarm
                     and then Stages (S + 1).Swarm_Every <= Stages (S).Swarm_Every
                     and then Stages (S + 1).Feature_Every <= Stages (S).Feature_Every
                     and then Stages (S + 1).Feature_Group >= Stages (S).Feature_Group
                     and then Stages (S + 1).Drop_Percent <= Stages (S).Drop_Percent
                     and then Stages (S + 1).Drop_Guarantee >= Stages (S).Drop_Guarantee);

   --  One kind at a time: no two arrive on the same stage, the regular
   --  kinds arrive in order Arrival_Gap stages apart, the first on stage 1.
   procedure Lemma_Arrivals
     with Ghost, Global => null,
          Post => Arrives (First) = 1
                  and then (for all A in Arrival =>
                              (for all B in Arrival => (if A /= B then Arrives (A) /= Arrives (B))))
                  and then (for all A in Regular_Arrival range First .. Sixth =>
                              Arrives (Arrival'Succ (A)) = Arrives (A) + Arrival_Gap)
                  and then (for all A in Arrival => Arrival_Of (Arrivals (A)) = A);

   --  Powerups arrive one at a time, the first on stage 1; each blaster
   --  pickup grants a blaster other than the plain one, the life none.
   procedure Lemma_Powerups
     with Ghost, Global => null,
          Post => Powerup_Arrives (Spread_Pickup) = 1
                  and then (for all A in Powerup_Kind =>
                              (for all B in Powerup_Kind =>
                                 (if A /= B then Powerup_Arrives (A) /= Powerup_Arrives (B))))
                  and then (for all P in Powerup_Kind =>
                              (if P in Blaster_Pickup then Grants (P) /= Single_Shot
                               else Grants (P) = Single_Shot));

end Neon_Progression;
