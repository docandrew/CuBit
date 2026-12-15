------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Density-aware offscreen CuBit.UI layer for compositor-owned UI surfaces
--  (Deskbar, Settings, Status Panel, Task Cards, menus, tooltips, and
--  trusted security modals).
--
--  @description
--  Owns a CuAlloc-backed BGRA8888 buffer sized to Client_Canvas_Geometry.Edge
--  of the surface's logical extent at the output's UI_Scale, hands out a real
--  CuBit.UI.Canvas so Desktop uses the exact same widget toolkit as apps, and
--  tracks compositor source identity and content version for 1:1 composition.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Compositor_Source_Content;
with CuBit.Display_Geometry;
with CuBit.UI;

package Desktop_Layer is
   package DG renames CuBit.Display_Geometry;
   package CSC renames Compositor_Source_Content;

   type Layer is limited private;

   --  Set the upper-bits source namespace for this layer (e.g. 16#5354...0000#).
   procedure Initialize (L : in out Layer; Source_Base : Unsigned_64);

   --  Ensure backing storage for Logical_W x Logical_H at Scale and return a
   --  density-aware CuBit.UI.Canvas. Reserve_Height, when larger than
   --  Logical_H, pre-sizes storage so height changes avoid reallocations.
   procedure Begin_Draw
     (L              : in out Layer;
      Logical_W      : Positive;
      Logical_H      : Positive;
      Scale          : DG.UI_Scale;
      C              : out CuBit.UI.Canvas;
      OK             : out Boolean;
      Reserve_Height : Natural := 0);

   --  Finalize a draw (or partial row-band update): bumps content version only
   --  when pixels or backing identity changed (Changed = True) and reports
   --  whether the backing address or physical extent changed so the caller can
   --  retire Old_Key (when /= 0) and register the new Source_ID.
   procedure Commit
     (L           : in out Layer;
      Key_Changed : out Boolean;
      Old_Key     : out CSC.Source_Key;
      Changed     : out Boolean);

   --  Free backing storage when a transient popup or modal closes. If
   --  Old_Key /= 0, the caller must call Desktop_Compositor.Retire_Source.
   procedure Release (L : in out Layer; Old_Key : out CSC.Source_Key);

   function Ready (L : Layer) return Boolean;
   function Buffer (L : Layer) return System.Address;
   function Logical_Width (L : Layer) return Natural;
   function Logical_Height (L : Layer) return Natural;
   function Buffer_Width (L : Layer) return Natural;
   function Buffer_Height (L : Layer) return Natural;
   function Buffer_Pitch (L : Layer) return Natural;
   function Scale (L : Layer) return DG.UI_Scale;
   function Source_ID (L : Layer) return Unsigned_64;
   function Version (L : Layer) return CSC.Content_Version;
   function Draw_Epoch (L : Layer) return Unsigned_64;
   procedure Set_Draw_Epoch (L : in out Layer; Epoch : Unsigned_64);

   function Matches
     (L         : Layer;
      Logical_W : Natural;
      Logical_H : Natural;
      Scale     : DG.UI_Scale) return Boolean;

private
   use type System.Address;

   type Layer is limited record
      Base          : Unsigned_64 := 0;
      Serial        : Unsigned_64 := 0;
      ID            : Unsigned_64 := 0;
      Ver           : CSC.Content_Version := CSC.No_Version;
      Store         : System.Address := System.Null_Address;
      Store_Bytes   : Unsigned_64 := 0;
      Log_W, Log_H  : Natural := 0;
      Phys_W, Phys_H : Natural := 0;
      Current_Scale : DG.UI_Scale := (1, 1);
      Bound_Addr    : System.Address := System.Null_Address;
      Bound_Phys_W  : Natural := 0;
      Bound_Phys_H  : Natural := 0;
      Bound_Log_W   : Natural := 0;
      Bound_Log_H   : Natural := 0;
      Epoch         : Unsigned_64 := 0;
      Last_Hash     : Unsigned_64 := 0;
   end record;

   function Ready (L : Layer) return Boolean is
     (L.Store /= System.Null_Address and then L.Phys_W > 0 and then L.Phys_H > 0);
   function Buffer (L : Layer) return System.Address is (L.Store);
   function Logical_Width (L : Layer) return Natural is (L.Log_W);
   function Logical_Height (L : Layer) return Natural is (L.Log_H);
   function Buffer_Width (L : Layer) return Natural is (L.Phys_W);
   function Buffer_Height (L : Layer) return Natural is (L.Phys_H);
   function Buffer_Pitch (L : Layer) return Natural is (L.Phys_W * 4);
   function Scale (L : Layer) return DG.UI_Scale is (L.Current_Scale);
   function Source_ID (L : Layer) return Unsigned_64 is (L.ID);
   function Version (L : Layer) return CSC.Content_Version is (L.Ver);
   function Draw_Epoch (L : Layer) return Unsigned_64 is (L.Epoch);
end Desktop_Layer;
