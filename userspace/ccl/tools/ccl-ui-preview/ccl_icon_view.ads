with CCL.UI_Icons;
with CCL.Host_Values;
with CuBit.CVIF.Codec;
with CuBit.UI.Icons;
with CuBit.UI.Icon_Effects;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Ribbons;

--  A host-owned icon slot. Only names in the embedded CVIF pack are
--  selectable. The caller owns layout, damage and the canvas.
package CCL_Icon_View is
   type Model is limited private;
   procedure Apply
     (Item : in out Model; Op : CCL.UI_Icons.Operation;
      Argument : CCL.Host_Values.Value; Accepted : out Boolean);
   function Changed (Item : Model) return Boolean;
   function Width (Item : Model) return Natural;
   procedure Draw
     (Item : in out Model; C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect; Colors : CuBit.UI.Theme);
private
   package FX renames CuBit.UI.Icon_Effects;
   package R renames CuBit.UI.Icon_Ribbons;
   package B renames CuBit.UI.Icon_Badges;
   package Codec renames CuBit.CVIF.Codec;
   subtype Icon_Edge is Positive range 16 .. 64;
   type Settings is record
      Index : Codec.Pack_Icon_Count := 0;
      Edge : Icon_Edge := 24;
      Effect : FX.Style := FX.No_Effect;
      Mark : B.Badge := B.No_Badge;
      Legend : String (1 .. 4) := [others => ' '];
      Length : Natural range 0 .. 4 := 0;
      Placement : R.Placement := R.Bottom;
      Ribbon_Fill : CuBit.UI.Theme_Color := R.Default_Fill;
      Limit : B.Count_Limit := 99;
      Compact : B.Compact_Mode := B.Beside;
      Side_Ink : CuBit.UI.Color := 0;
      Custom_Ink : Boolean := False;
   end record;
   type Model is limited record
      Pack : Codec.Pack_View := Codec.Empty_Pack;
      Current : Settings;
      Dirty : Boolean := False;
      Cached : Codec.Pack_Icon_Count := 0;
      Selection : FX.Mask;
      Icon : CuBit.UI.Icons.Icon_Object (Icon_Edge'Last);
   end record;
   function Changed (Item : Model) return Boolean is (Item.Dirty);
end CCL_Icon_View;
