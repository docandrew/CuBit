------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure host-testable persistence codec for desktop.icons.layout in
--  config.svc: stores icon size preset, sort mode, pinned application list
--  (seeded with curated defaults), and per-item (col, row) grid positions.
------------------------------------------------------------------------------
pragma Ada_2022;
with Desktop_Icon_Grid;

package Desktop_Icon_Settings is
   package G renames Desktop_Icon_Grid;

   Max_Pinned_Apps : constant := 32;
   Max_Encoded_Len : constant := 2_048;

   subtype Pinned_Count is Natural range 0 .. Max_Pinned_Apps;
   subtype Pinned_Index is Positive range 1 .. Max_Pinned_Apps;

   type Pinned_Program is record
      Data : String (1 .. 64) := [others => ' '];
      Len  : Natural range 0 .. 64 := 0;
   end record;

   type Pinned_Array is array (Pinned_Index) of Pinned_Program;

   type Layout_Prefs is record
      Preset      : G.Icon_Size_Preset := G.Size_48;
      Sort        : G.Sort_Mode := G.Sort_Manual;
      Pinned      : Pinned_Array;
      Pin_Count   : Pinned_Count := 0;
      Saved       : G.Saved_Pos_Array;
      Saved_Count : G.Item_Count := 0;
   end record;

   function Make_Program (S : String) return Pinned_Program;
   function Program_Text (P : Pinned_Program) return String is (P.Data (1 .. P.Len));

   --  Curated default desktop pins (Files, Console, Workbench, Ladybird,
   --  Models, Settings) at Medium (48 px) manual grid.
   function Defaults return Layout_Prefs;

   function Is_Pinned (Prefs : Layout_Prefs; Program : String) return Boolean;
   procedure Pin (Prefs : in out Layout_Prefs; Program : String; Changed : out Boolean);
   procedure Unpin (Prefs : in out Layout_Prefs; Program : String; Changed : out Boolean);

   procedure Decode (Raw : String; Prefs : out Layout_Prefs);
   procedure Encode (Prefs : Layout_Prefs; Out_Buf : out String; Out_Len : out Natural)
     with Pre => Out_Buf'Length >= Max_Encoded_Len;
end Desktop_Icon_Settings;
