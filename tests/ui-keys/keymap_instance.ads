------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The keymaps the proof analyses (generics are proved per instance): an
--  application's and the environment's, over a small command set.
------------------------------------------------------------------------------
with CuBit.Keys;
with CuBit.UI.Commands;
with CuBit.UI.Keymaps;

package Keymap_Instance with SPARK_Mode is
   type Sample_Command is (Open, Refresh, Delete, Sort_By_Name, Quit);
   package App_Map is new CuBit.UI.Keymaps (Sample_Command);
   package Environment_Map is new CuBit.UI.Keymaps (Sample_Command, CuBit.Keys.Environment_Layer);

   function Sample_Name (Item : Sample_Command) return String is
     (case Item is
         when Open => "app.open",
         when Refresh => "app.refresh",
         when Delete => "app.delete",
         when Sort_By_Name => "app.sort-name",
         when Quit => "app.quit");

   function Sample_Caption (Item : Sample_Command) return String is
     (case Item is
         when Open => "Open",
         when Refresh => "Refresh",
         when Delete => "Delete",
         when Sort_By_Name => "Sort by name",
         when Quit => "Quit");

   package App_Commands is new CuBit.UI.Commands
     (Command => Sample_Command,
      Name    => Sample_Name,
      Caption => Sample_Caption);
end Keymap_Instance;
