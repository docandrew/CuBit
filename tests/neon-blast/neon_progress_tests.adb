------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Linux-hosted: the game follows its difficulty curve (Neon_Progression).
--  The player is shielded and holds fire, so each start runs its course:
--  - the first boss comes alone and fires nothing;
--  - the second fires, still alone;
--  - the third brings escorts;
--  - stage 1 brings only cubes; stage 3 introduces the pyramid, and
--    nothing that arrives later;
--  - powerups (the autopilot plays): stage 1's first drop is the spread
--    blaster, taking it fires three bolts a volley, a hit takes it away;
--    stage 2 teaches the extra life, never past the lives' ceiling.
--  Not a CuBit result.
------------------------------------------------------------------------------
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Neon_Time; use Neon_Time;
with Neon_Game;
with Neon_Sim; use Neon_Sim;
with Neon_Synth;
with Neon_Progression; use all type Neon_Progression.Enemy_Kind;
use all type Neon_Progression.Powerup_Kind;
use all type Neon_Progression.Blaster_Kind;
with Neon_Autopilot;

procedure Neon_Progress_Tests is
   type Game_Access is access Neon_Game.Game;
   Failed : Boolean := False;
   Frame : constant := Sample_Rate / 60;
   Shield_Seconds : constant := 10.0;
   --  Boss-practice starts (Neon_Sim.Start_Choice): stage N's boss.
   function Boss_Of (Stage : Positive) return Start_Choice is
     (Neon_Sim.Choice_Count / 2 + Stage - 1);

   type Seen_Kinds is array (Enemy_Kind) of Boolean;
   type Outcome is record
      Seen : Seen_Kinds := [others => False];
      Totem_Seen : Boolean := False;
      Orbs_With_Totem : Natural := 0;      --  the most orbs alive while the totem was
      Escorts_With_Totem : Natural := 0;   --  the most other enemies alive while it was
   end record;

   function Play (Choice : Start_Choice; Seconds : Positive) return Outcome is
      G : constant Game_Access := new Neon_Game.Game;
      Left, Right : Neon_Synth.Block;
      O : Outcome;
      Orbs, Escorts : Natural;
      Totem_Up : Boolean;
   begin
      Neon_Game.Start (G.all, 7);
      G.Sim.Choice := Choice;
      Neon_Game.Advance (G.all, (Confirm => True, others => <>), Neon_Game.Sim_Time (G.all) + Frame);
      for F in 1 .. Seconds * 60 loop
         Neon_Game.Render_Audio (G.all, Left, Right, Frame);
         G.Sim.Player.Invulnerable := Shield_Seconds;
         Neon_Game.Advance (G.all, (others => <>), Neon_Game.Sim_Time (G.all) + Frame);
         Orbs := 0;
         Escorts := 0;
         Totem_Up := False;
         for E of G.Sim.Enemies loop
            if E.Alive then
               O.Seen (E.Kind) := True;
               if E.Kind = Totem and then E.Spawn_Left = 0.0 then
                  Totem_Up := True;
               elsif E.Kind not in Boss_Kind then
                  Escorts := Escorts + 1;
               end if;
            end if;
         end loop;
         for B of G.Sim.Orbs loop
            if B.Alive then
               Orbs := Orbs + 1;
            end if;
         end loop;
         if Totem_Up then
            O.Totem_Seen := True;
            O.Orbs_With_Totem := Natural'Max (O.Orbs_With_Totem, Orbs);
            O.Escorts_With_Totem := Natural'Max (O.Escorts_With_Totem, Escorts);
         end if;
      end loop;
      return O;
   end Play;

   procedure Check (Ok : Boolean; What : String) is
   begin
      Put_Line ("NEON-PROGRESS: " & (if Ok then "PASS " else "FAIL ") & What);
      Failed := Failed or else not Ok;
   end Check;

   type Seen_Powerups is array (Powerup_Kind) of Boolean;
   type Powerup_Outcome is record
      Seen : Seen_Powerups := [others => False];
      First : Powerup_Kind := Spread_Pickup;
      Any : Boolean := False;
      Took_Blaster : Boolean := False;   --  taking the first blaster set it
      Volley : Natural := 0;             --  bolts its first volley fired
      Lost_On_Hit : Boolean := False;    --  a hit put back the plain blaster
   end record;

   --  The autopilot plays Choice's stage, shielded (Full: at the lives'
   --  ceiling). With Take, the first powerup is taken, a volley fired and
   --  a hit taken.
   function Play_Powerups (Choice : Start_Choice; Seconds : Positive; Full, Take : Boolean)
     return Powerup_Outcome is
      G : constant Game_Access := new Neon_Game.Game;
      Left, Right : Neon_Synth.Block;
      O : Powerup_Outcome;
      Bolts : Natural;
   begin
      Neon_Game.Start (G.all, 7);
      G.Sim.Choice := Choice;
      Neon_Game.Advance (G.all, (Confirm => True, others => <>), Neon_Game.Sim_Time (G.all) + Frame);
      for F in 1 .. Seconds * 60 loop
         Neon_Game.Render_Audio (G.all, Left, Right, Frame);
         G.Sim.Player.Invulnerable := Shield_Seconds;
         if Full then
            G.Sim.Player.Lives := Neon_Progression.Lives_Ceiling;
         end if;
         Neon_Game.Advance (G.all, Neon_Autopilot.Drive (G.Sim, Neon_Game.Sim_Time (G.all)),
                            Neon_Game.Sim_Time (G.all) + Frame);
         for K of G.Sim.Pickups loop
            if K.Alive then
               if not O.Any then
                  O.Any := True;
                  O.First := K.Kind;
               end if;
               O.Seen (K.Kind) := True;
            end if;
         end loop;
         if Take and then O.Any and then not O.Took_Blaster then
            for K of G.Sim.Pickups loop
               if K.Alive then
                  --  Take it, then one volley from a fresh press.
                  G.Sim.Player.Position := K.Position;
                  Neon_Game.Advance (G.all, (others => <>), Neon_Game.Sim_Time (G.all) + Tick_Samples);
                  O.Took_Blaster := G.Sim.Player.Blaster = Neon_Progression.Grants (O.First);
                  for B of G.Sim.Shots loop
                     B.Alive := False;
                  end loop;
                  G.Sim.Player.Fire_Was_Down := False;
                  Neon_Game.Advance (G.all, (Fire => True, Aim => (0.0, 8.0), others => <>),
                                     Neon_Game.Sim_Time (G.all) + Tick_Samples);
                  Bolts := 0;
                  for B of G.Sim.Shots loop
                     if B.Alive then
                        Bolts := Bolts + 1;
                     end if;
                  end loop;
                  O.Volley := Bolts;
                  --  An orb on the ship, unshielded: the hit takes the blaster.
                  G.Sim.Player.Invulnerable := 0.0;
                  G.Sim.Orbs (1) := (Alive => True, Position => G.Sim.Player.Position,
                                     Velocity => (0.0, 0.0), Age => 0.0, Hue => (1.0, 1.0, 1.0));
                  Neon_Game.Advance (G.all, (others => <>), Neon_Game.Sim_Time (G.all) + Tick_Samples);
                  O.Lost_On_Hit := G.Sim.Player.Blaster = Single_Shot;
                  exit;
               end if;
            end loop;
         end if;
      end loop;
      return O;
   end Play_Powerups;

   Boss_Seconds : constant := 45;
   Stage_Seconds : constant := 75;
begin
   declare
      O : constant Outcome := Play (Boss_Of (1), Boss_Seconds);
   begin
      Check (O.Totem_Seen and then O.Orbs_With_Totem = 0 and then O.Escorts_With_Totem = 0,
             "encounter 1: the boss alone, no bullets (orbs" & O.Orbs_With_Totem'Image & ", escorts"
             & O.Escorts_With_Totem'Image & ")");
   end;
   declare
      O : constant Outcome := Play (Boss_Of (2), Boss_Seconds);
   begin
      Check (O.Totem_Seen and then O.Orbs_With_Totem > 0 and then O.Escorts_With_Totem = 0,
             "encounter 2: a few bullets, still alone (orbs" & O.Orbs_With_Totem'Image & ", escorts"
             & O.Escorts_With_Totem'Image & ")");
   end;
   declare
      O : constant Outcome := Play (Boss_Of (3), Boss_Seconds);
   begin
      Check (O.Totem_Seen and then O.Orbs_With_Totem > 0 and then O.Escorts_With_Totem > 0,
             "encounter 3: bullets and escorts (orbs" & O.Orbs_With_Totem'Image & ", escorts"
             & O.Escorts_With_Totem'Image & ")");
   end;
   declare
      O : constant Outcome := Play (0, Stage_Seconds);
      Only_Cubes : Boolean := O.Seen (Cube);
   begin
      for K in Enemy_Kind loop
         if K not in Cube | Totem and then O.Seen (K) then
            Only_Cubes := False;
            Put_Line ("NEON-PROGRESS:   stage 1 saw " & K'Image);
         end if;
      end loop;
      Check (Only_Cubes, "stage 1: cubes only");
   end;
   declare
      O : constant Outcome := Play (2, Stage_Seconds);
      Later : Boolean := False;
   begin
      for K in Enemy_Kind loop
         if K not in Boss_Kind and then not Neon_Progression.Arrived (K, 3) and then O.Seen (K) then
            Later := True;
            Put_Line ("NEON-PROGRESS:   stage 3 saw " & K'Image);
         end if;
      end loop;
      Check (O.Seen (Pyramid) and then not Later,
             "stage 3: introduces the pyramid, nothing that arrives later");
   end;
   declare
      O : constant Powerup_Outcome := Play_Powerups (0, Stage_Seconds, Full => False, Take => True);
   begin
      Check (O.Any and then O.First = Spread_Pickup
             and then (for all K in Powerup_Kind => (if K /= Spread_Pickup then not O.Seen (K))),
             "stage 1: the first powerup is the spread blaster, and only it arrives");
      Check (O.Took_Blaster and then O.Volley = Neon_Progression.Blasters (Spread_Shot).Shots,
             "taking it, a volley fires" & O.Volley'Image & " bolts");
      Check (O.Lost_On_Hit, "a hit takes the blaster away");
   end;
   declare
      O : constant Powerup_Outcome := Play_Powerups (1, 2 * Stage_Seconds, Full => False, Take => False);
   begin
      Check (O.Seen (Life_Pickup) and then not O.Seen (Rapid_Pickup) and then not O.Seen (Pierce_Pickup),
             "stage 2 teaches the extra life, nothing that arrives later");
   end;
   declare
      O : constant Powerup_Outcome := Play_Powerups (1, 2 * Stage_Seconds, Full => True, Take => False);
   begin
      Check (O.Any and then not O.Seen (Life_Pickup), "no extra life drops at the lives' ceiling");
   end;
   if Failed then
      Set_Exit_Status (Failure);
   end if;
end Neon_Progress_Tests;
