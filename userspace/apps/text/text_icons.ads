------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Library-level cached CuBit Isometric CVIF icons for text.app.
--  Decoded once from CuBit.UI.Symbols.Bytes and shared across renders via
--  CuBit.UI.Boxes.Render.Icon_Lookup_Fn.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Boxes.Render;

package Text_Icons is
   type Toolbar_Icon_Kind is
     (Icon_New, Icon_Open, Icon_Save, Icon_Undo, Icon_Redo, Icon_Find, Icon_Commands);

   SLOT_TOOLBAR_BASE : constant Natural := 1;
   SLOT_HERO_TEXT    : constant Natural := 20;

   function Toolbar_Slot (K : Toolbar_Icon_Kind) return Natural is
     (SLOT_TOOLBAR_BASE + Toolbar_Icon_Kind'Pos (K));

   procedure Ensure_Loaded;
   function All_Loaded return Boolean;
   function Lookup (Slot : Natural) return CuBit.UI.Boxes.Render.Icon_Object_Access;
end Text_Icons;
