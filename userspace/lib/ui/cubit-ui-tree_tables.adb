------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.UI.Tree_Tables is
   function Position (V : View; I : Item_Index) return Natural is
   begin
      for K in 1 .. V.Visible_Total loop
         if V.Visible (K) = I then
            return K;
         end if;
      end loop;
      return 0;
   end Position;

   procedure Ensure_Visible (V : in out View; Rows : Natural) is
      K     : constant Natural := Position (V, V.Selected);
      Shown : constant Positive := Natural'Max (1, Rows);
      Limit : constant Natural := Max_Top (V, Shown);
   begin
      if Rows > 0 then
         V.Page_Rows := Rows;
      end if;
      if K = 0 then
         V.Top := Natural'Min (V.Top, Limit);
         return;
      elsif K <= V.Top then
         V.Top := K - 1;
      elsif K > V.Top + Shown then
         V.Top := K - Shown;
      end if;
      V.Top := Natural'Min (V.Top, Limit);
   end Ensure_Visible;

   procedure Sync_Viewport (V : in out View; Area : Rect) is
      Rows : constant Natural := Rows_In (Area);
   begin
      if Rows > 0 then
         V.Page_Rows := Rows;
         V.Top := Natural'Min (V.Top, Max_Top (V, Rows));
      else
         V.Top := 0;
      end if;
   end Sync_Viewport;
end CuBit.UI.Tree_Tables;
