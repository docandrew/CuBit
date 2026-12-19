------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Shared UI test audit helpers (Layer 1 visual/layout invariant checks):
--  distinct-color content checks (catches blank Group_Boxes at startup size),
--  region pixel-diff checks (proves controls react visually), and truncation
--  sample queries. Bare-metal and Linux-hosted compatible (zero Ada.Text_IO).
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with CuBit.UI.Controls;

package CuBit.UI.Test_Audit is
   --  Count distinct 24-bit RGB colors inside Area (capped at Cap to stay
   --  O(N) and tiny). A blank solid-filled panel/group box has <= 3 colors;
   --  real graphics/text have >= 8 colors.
   function Region_Distinct_Colors
     (Base   : System.Address;
      Pitch  : Natural;
      Img_W  : Natural;
      Img_H  : Natural;
      Area   : Rect;
      Cap    : Positive := 32) return Natural;

   --  Count pixels inside Area whose RGB values differ between Before & After.
   function Region_Changed_Pixels
     (Before : System.Address;
      After  : System.Address;
      Pitch  : Natural;
      Img_W  : Natural;
      Img_H  : Natural;
      Area   : Rect) return Natural;

   --  True when Control_Map has zero ID conflicts and zero overflows.
   function Controls_Healthy (Map : CuBit.UI.Controls.Control_Map) return Boolean is
     (CuBit.UI.Controls.Is_Valid (Map)
      and then not CuBit.UI.Controls.Overflowed (Map));

   --  Concatenate up to 4 recorded truncation samples into a short diagnostic string.
   function Truncation_Summary return String;
end CuBit.UI.Test_Audit;
