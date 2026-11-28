------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Canonical SPARK codec for `desktop.input.show-shortcut-hints` (UI-051,
--  UI-052): whether persistent shortcut keycaps appear on buttons, menus and
--  key bars. Tooltips, held-modifier reveals, and Controls.Shortcut always
--  keep the shortcut regardless of this setting.
--
--  @description
--  Canonical CCL form (CCL.Interfaces.Desktop_Input.SHORTCUT_HINTS_TYPE_SOURCE):
--    (Shortcut_Hints show => true)
--    (Shortcut_Hints show => false)
--
--  Pure SPARK (level 2, tests/ui-keys); zero allocation, no CCL dependency.
------------------------------------------------------------------------------
package CuBit.UI.Shortcut_Hint_Settings with SPARK_Mode is
   subtype Value is Boolean;
   DEFAULT : constant Value := True;

   TRUE_CANONICAL  : constant String := "(Shortcut_Hints show => true)";
   FALSE_CANONICAL : constant String := "(Shortcut_Hints show => false)";

   function Encode (Item : Value) return String is
     (if Item then TRUE_CANONICAL else FALSE_CANONICAL);

   --  Exact canonical decoder. On failure, Item is DEFAULT and Success is False.
   procedure Decode (Source : String; Item : out Value; Success : out Boolean)
     with Global => null, Always_Terminates,
          Post =>
            (if Source = TRUE_CANONICAL then Success and then Item
             elsif Source = FALSE_CANONICAL then Success and then not Item
             else not Success and then Item = DEFAULT);
end CuBit.UI.Shortcut_Hint_Settings;
