------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body Neon_Progression with SPARK_Mode is

   --  The tables are constants: the provers read the postconditions off
   --  their aggregates.
   procedure Lemma_Ladder is null;
   procedure Lemma_Levels is null;
   procedure Lemma_Ramp is null;
   procedure Lemma_Arrivals is null;
   procedure Lemma_Powerups is null;

end Neon_Progression;
