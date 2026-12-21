--  A short, caller-supplied legend, independent of the CVIF program.
--  No filenames, parsing, device access or status state enter this layer.
package CuBit.UI.Icon_Ribbons is
   type Placement is (Top, Middle, Bottom);
   type Ribbon is private;
   No_Ribbon : constant Ribbon;
   Default_Fill : constant Color := 16#2469C1#;
   function Valid (Text : String) return Boolean;
   --  Invalid labels are rejected as a unit. No truncation or case folding.
   function Make (Text : String; Fill : Theme_Color := Default_Fill;
                  Position : Placement := Bottom) return Ribbon;
   procedure Draw (C : Canvas; Icon : Rect; Item : Ribbon);
   --  One most-recent ribbon for a standalone icon.
   type Stamp (Max_Edge : Positive) is private;
   procedure Draw (C : Canvas; Icon : Rect; Item : Ribbon; Store : in out Stamp);
   function Raster_Count (Store : Stamp) return Natural;
   --  Bounded, view-owned cache for small labels. No icon or badge data.
   type Cache (Capacity : Positive) is limited private;
   procedure Draw (C : Canvas; Icon : Rect; Item : Ribbon; Store : in out Cache);
private
   type Ribbon is record
      Text : String (1 .. 4) := [others => ' '];
      Length : Natural range 0 .. 4 := 0;
      Fill : Theme_Color := Default_Fill;
      Position : Placement := Bottom;
   end record;
   No_Ribbon : constant Ribbon := (others => <>);
   type Stamp (Max_Edge : Positive) is record
      Key : Ribbon;
      Edge, Builds : Natural := 0;
      --  Bounds uses at most 90% width and 44% height (rounded).
      --  Reserve just that band for a 2x raster, capped at 128 px.
      case Max_Edge is
         when 1 .. 16 => Small : ARGB_Bitmap (1 .. 14, 1 .. 29);
         when 17 .. 24 => Row : ARGB_Bitmap (1 .. 21, 1 .. 43);
         when 25 .. 32 => Tile : ARGB_Bitmap (1 .. 28, 1 .. 58);
         when 33 .. 40 => Card : ARGB_Bitmap (1 .. 35, 1 .. 72);
         when 41 .. 48 => Hero : ARGB_Bitmap (1 .. 42, 1 .. 86);
         when others => Preview : ARGB_Bitmap (1 .. 56, 1 .. 115);
      end case;
   end record;
   function Raster_Count (Store : Stamp) return Natural is (Store.Builds);
   type Tile is record
      Key : Ribbon;
      Edge : Natural := 0;
      Pixels : ARGB_Bitmap (0 .. 15, 0 .. 31);
   end record;
   type Tiles is array (Positive range <>) of Tile;
   type Cache (Capacity : Positive) is limited record
      Data : Tiles (1 .. Capacity);
      Next : Positive := 1;
   end record;
end CuBit.UI.Icon_Ribbons;
