------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Icons;
with CuBit.UI.Symbols;

package body Bible_View_Icons is
   package Codec renames CuBit.CVIF.Codec;
   package I     renames CuBit.UI.Icons;
   use type Codec.Decode_Status;

   Brand_Icon         : aliased I.Icon_Object (24);
   Reference_Icon     : aliased I.Icon_Object (24);
   Bible_Large_Icon   : aliased I.Icon_Object (48);
   Warning_Large_Icon : aliased I.Icon_Object (48);
   Arrow_Back_Icon    : aliased I.Icon_Object (16);
   Arrow_Fwd_Icon     : aliased I.Icon_Object (16);
   Loaded             : Boolean := False;

   procedure Ensure_Loaded is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_One (Target : in out I.Icon_Object; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name (Target, CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (Target);
            end if;
         end if;
      end Load_One;
   begin
      if Loaded then
         return;
      end if;
      Loaded := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_One (Brand_Icon,         "bible");
      Load_One (Reference_Icon,     "reference");
      Load_One (Bible_Large_Icon,   "bible");
      Load_One (Warning_Large_Icon, "warning");
      Load_One (Arrow_Back_Icon,    "arrow-back");
      Load_One (Arrow_Fwd_Icon,     "arrow-fwd");
   end Ensure_Loaded;

   function Lookup (Slot : Natural) return CuBit.UI.Boxes.Render.Icon_Object_Access is
   begin
      case Slot is
         when Slot_Brand         => return Brand_Icon'Access;
         when Slot_Reference     => return Reference_Icon'Access;
         when Slot_Bible_Large   => return Bible_Large_Icon'Access;
         when Slot_Warning_Large => return Warning_Large_Icon'Access;
         when Slot_Arrow_Back    => return Arrow_Back_Icon'Access;
         when Slot_Arrow_Fwd     => return Arrow_Fwd_Icon'Access;
         when others             => return null;
      end case;
   end Lookup;
end Bible_View_Icons;
