------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Cached CuBit Isometric icons for bible.app (decoded once from
--  CuBit.UI.Symbols.Bytes).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Boxes.Render;

package Bible_View_Icons is
   Slot_Brand         : constant Natural := 1;
   Slot_Reference     : constant Natural := 2;
   Slot_Bible_Large   : constant Natural := 3;
   Slot_Warning_Large : constant Natural := 4;
   Slot_Arrow_Back    : constant Natural := 5;
   Slot_Arrow_Fwd     : constant Natural := 6;

   procedure Ensure_Loaded;
   function Lookup (Slot : Natural) return CuBit.UI.Boxes.Render.Icon_Object_Access;
end Bible_View_Icons;
