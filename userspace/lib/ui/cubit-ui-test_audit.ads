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
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes;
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

   --  Structured layout & accessibility quality gate (CuBit HIG):
   --  verifies zero tree overflows, minimum-size fit, healthy control map,
   --  zero sibling control overlaps, zero unexpected label truncations, and
   --  non-empty accessible names on every interactive control.
   type Layout_Audit_Result is record
      Tree_Overflowed    : Boolean := False;
      Tree_Fits          : Boolean := True;
      Controls_OK        : Boolean := True;
      Overlap_Count      : Natural := 0;
      First_Overlap_A    : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
      First_Overlap_B    : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
      Truncation_Total   : Natural := 0;
      Unnamed_A11y_Count : Natural := 0;
      First_Unnamed_ID   : CuBit.UI.Controls.Control_ID := CuBit.UI.Controls.NO_CONTROL;
   end record;

   function Healthy (R : Layout_Audit_Result) return Boolean is
     (not R.Tree_Overflowed
      and then R.Tree_Fits
      and then R.Controls_OK
      and then R.Overlap_Count = 0
      and then R.Truncation_Total = 0
      and then R.Unnamed_A11y_Count = 0);

   function Audit_Controls_And_A11y
     (Map               : CuBit.UI.Controls.Control_Map;
      A11y              : CuBit.UI.Accessibility.Snapshot;
      Check_Truncations : Boolean := True;
      Allow_Containment : Boolean := True) return Layout_Audit_Result;

   function Audit_Layout
     (T                 : CuBit.UI.Boxes.Tree;
      Map               : CuBit.UI.Controls.Control_Map;
      A11y              : CuBit.UI.Accessibility.Snapshot;
      Check_Truncations : Boolean := True;
      Allow_Containment : Boolean := True) return Layout_Audit_Result;

   function Layout_Healthy
     (T                 : CuBit.UI.Boxes.Tree;
      Map               : CuBit.UI.Controls.Control_Map;
      A11y              : CuBit.UI.Accessibility.Snapshot;
      Check_Truncations : Boolean := True;
      Allow_Containment : Boolean := True) return Boolean is
     (Healthy (Audit_Layout (T, Map, A11y, Check_Truncations, Allow_Containment)));

   --  Concise human-readable summary of any audit failures ("ok" when Healthy).
   function Layout_Audit_Summary (R : Layout_Audit_Result) return String;
end CuBit.UI.Test_Audit;
