------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Thin REPL :snapshot / :snapshots command handler for CCL Console and
--  Workbench. Delegates exclusively over IPC to snapshots.svc (zero local
--  Storehouse, toolchain, or vault scopes in the REPL).
------------------------------------------------------------------------------
pragma Ada_2022;
package CCL_Snapshot_Commands is

   --  Execute a :snapshot / :snapshots command line (Arguments is everything
   --  after ":snapshot" or "" for ":snapshots"). Writes output to Output
   --  (1 .. Length).
   procedure Execute
     (Arguments : String;
      Output    : out String;
      Length    : out Natural);

end CCL_Snapshot_Commands;
