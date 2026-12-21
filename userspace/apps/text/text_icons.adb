------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Icons;
with CuBit.UI.Stock_Icons;

package body Text_Icons is
   package Catalogs renames CuBit.UI.Icon_Catalogs;
   package Codec    renames CuBit.CVIF.Codec;
   package Icons    renames CuBit.UI.Icons;
   package Stock    renames CuBit.UI.Stock_Icons;
   use type Codec.Decode_Status;

   type Toolbar_Icon_Array is array (Toolbar_Icon_Kind) of aliased Icons.Icon_Object (24);

   Icon_Catalog  : Catalogs.Context (1);
   Toolbar_Icons : Toolbar_Icon_Array;
   Hero_Icon     : aliased Icons.Icon_Object (48);
   Initialized   : Boolean := False;
   Icons_Ready   : Boolean := False;

   procedure Ensure_Loaded is
      All_Ok : Boolean := True;

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Ref : Catalogs.Icon_Ref) is
         Decode_St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Ref, Toolbar_Icons (Slot), Decode_St);
         if Decode_St /= Codec.OK then
            Icons.Clear (Toolbar_Icons (Slot));
            All_Ok := False;
         end if;
      end Load_TB;
   begin
      if Initialized then
         return;
      end if;
      Initialized := True;
      Load_TB (Icon_New,      Stock.New_File);
      Load_TB (Icon_Open,     Stock.Files);
      Load_TB (Icon_Save,     Stock.Save);
      Load_TB (Icon_Undo,     Stock.Rollback);
      Load_TB (Icon_Redo,     Stock.Redo);
      Load_TB (Icon_Find,     Stock.Search);
      Load_TB (Icon_Commands, Stock.Tools);
      declare
         Decode_St : Codec.Decode_Status;
      begin
         Catalogs.Load (Icon_Catalog, Stock.Text, Hero_Icon, Decode_St);
         if Decode_St /= Codec.OK then
            Icons.Clear (Hero_Icon);
            All_Ok := False;
         end if;
      end;
      Icons_Ready := All_Ok;
   end Ensure_Loaded;

   function All_Loaded return Boolean is (Icons_Ready);

   function Lookup (Slot : Natural) return CuBit.UI.Boxes.Render.Icon_Object_Access is
   begin
      if Slot >= SLOT_TOOLBAR_BASE
        and then Slot < SLOT_TOOLBAR_BASE + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last) + 1
      then
         declare
            K : constant Toolbar_Icon_Kind := Toolbar_Icon_Kind'Val (Slot - SLOT_TOOLBAR_BASE);
         begin
            return Toolbar_Icons (K)'Access;
         end;
      elsif Slot = SLOT_HERO_TEXT then
         return Hero_Icon'Access;
      end if;
      return null;
   end Lookup;
end Text_Icons;
