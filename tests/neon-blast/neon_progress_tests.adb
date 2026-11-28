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
--    nothing that arrives later.
--  Not a CuBit result.
------------------------------------------------------------------------------
with Ada.Command_Line; use Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Neon_Time; use Neon_Time;
with Neon_Game;
with Neon_Sim; use Neon_Sim;
with Neon_Synth;
with Neon_Progression; use all type Neon_Progression.Enemy_Kind;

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
   if Failed then
      Set_Exit_Status (Failure);
   end if;
end Neon_Progress_Tests;
