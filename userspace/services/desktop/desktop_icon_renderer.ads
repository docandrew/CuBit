------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CVIF Stock_Icons + CuBit.UI.Icon_Effects renderer for the CuBit desktop
--  background layer (Alpha_Straight). Caches decoded CVIF icons and effect
--  masks up to 64 px once per unique (Ref, Edge) so repainting is fast and
--  never decodes CVIF inside paint loops (HIG §7).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Icon_Effects;
with CuBit.UI.Icons;
with Desktop_Icon_Grid;

package Desktop_Icon_Renderer is
   package G  renames Desktop_Icon_Grid;
   package IC renames CuBit.UI.Icon_Catalogs;

   Cache_Capacity : constant := 48;

   type Renderer_State is limited private;

   --  Paint all visible desktop icons, selection plates, hover auras, focus
   --  rings, badges, marquee box, and drag ghost previews onto C (caller
   --  provides a cleared transparent Alpha_Straight canvas).
   procedure Render
     (R       : in out Renderer_State;
      C       : CuBit.UI.Canvas;
      Grid    : G.Grid_State;
      Colors  : CuBit.UI.Theme;
      Focused : Boolean);

   --  Precise silhouette hit test using Icon_Effects.Hit unioned with the
   --  item's label box so clicking transparent icon corners starts a marquee.
   function Silhouette_Hit
     (R    : in out Renderer_State;
      Grid : G.Grid_State;
      X, Y : Natural) return G.Item_Count;

   function Cache_Hits (R : Renderer_State) return Natural;
   function Cache_Misses (R : Renderer_State) return Natural;

private
   type Slot_Entry is record
      Used : Boolean := False;
      Ref  : IC.Icon_Ref := IC.No_Icon;
      Edge : CuBit.UI.Icons.Cache_Edge := 48;
      Obj  : CuBit.UI.Icons.Icon_Object (Max_Edge => 64);
      Mask : CuBit.UI.Icon_Effects.Mask;
   end record;

   type Slot_Array is array (1 .. Cache_Capacity) of Slot_Entry;

   type Renderer_State is limited record
      Catalog : IC.Context (Capacity => 8);
      Slots   : Slot_Array;
      Next    : Positive range 1 .. Cache_Capacity := 1;
      Hits    : Natural := 0;
      Misses  : Natural := 0;
   end record;
end Desktop_Icon_Renderer;
