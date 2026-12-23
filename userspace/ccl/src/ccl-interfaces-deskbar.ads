------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Typed Deskbar live CVIF widget interface for CCL (`deskbar.widget`,
--  `deskbar.clear`).
--
--  @description
--  Publishes bounded CVIF stock icon + ribbon + reading + status-dot widgets
--  to the Deskbar status area via desktop.svc (Set_Deskbar_Widget /
--  Clear_Deskbar_Widget). Widgets are owner-isolated and automatically reaped
--  when the publishing session exits.
------------------------------------------------------------------------------
with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;

package CCL.Interfaces.Deskbar with SPARK_Mode is
   use Standard.Interfaces;

   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS    : constant := 1;
   PUBLISHED_TYPES      : constant := 1;

   TYPE_SOURCE : constant String :=
     "(type Deskbar_Widget (record " &
     "(slot Integer) (icon String) (reading String) (ribbon String) (dot_rgb Integer)))";

   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#C3E2_0431_76F1_192F#,
      16#5B97_7817_F1B1_DDA3#,
      16#5A13_2868_B190_7D26#,
      16#8B1A_9EE7_0581_42C2#];
   WIDGET_KEY : constant CCL.Objects.Schema_Key :=
     [16#B3A1_0710_594E_929B#,
      16#A0FE_69EB_D3A0_8902#,
      16#3395_078A_F375_3D57#,
      16#CDE5_D304_5924_2D35#];

   FIELD_SLOT    : constant := 1;
   FIELD_ICON    : constant := 2;
   FIELD_READING : constant := 3;
   FIELD_RIBBON  : constant := 4;
   FIELD_DOT_RGB : constant := 5;

   type Operation is (Widget, Clear);
   function Name (Item : Operation) return String is
     (case Item is
         when Widget => "widget",
         when Clear  => "clear");

   FIRST_BINDING : constant Unsigned_32 :=
     CCL.Binding_Blocks.First (CCL.Binding_Blocks.Deskbar);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));

   type Contracts is record
      Widget : CCL.Objects.Binding;
   end record;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean);
   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);
end CCL.Interfaces.Deskbar;
