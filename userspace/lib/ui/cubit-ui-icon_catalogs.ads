--  Local handles for immutable CVIF catalogs. Keep symbolic names in files
--  and messages. A custom reference is valid only in the context that issued it.
pragma Ada_2022;
with CuBit.CVIF.Codec;
with CuBit.UI.Icon_Badges;
with CuBit.UI.Icon_Ribbons;
with CuBit.UI.Icons;
with CuBit.UI.Icon_Effects;
with Interfaces;

package CuBit.UI.Icon_Catalogs is
   package Codec renames CuBit.CVIF.Codec;
   type Icon_Ref is private;
   No_Icon : constant Icon_Ref;
   subtype Catalog_ID is Interfaces.Unsigned_16 range 0 .. 16;
   subtype Custom_ID is Catalog_ID range 1 .. Catalog_ID'Last;
   Default_ID : constant Catalog_ID := 0;
   type Pack_Access is access constant Codec.Byte_Array;

   --  One per renderer. Custom packs must outlive their registration.
   --  Capacity counts normal slots (up to 40 px). One separate slot retains
   --  the most recent larger preview, through CVIF's 128 px maximum.
   type Context (Capacity : Positive) is limited private;
   --  Optional app-owned exact-size rasters for frequently drawn stock
   --  symbols. Return null for misses. The normal vector path remains live.
   type Thumbnail is access constant ARGB_Bitmap;
   type Atlas_Lookup is access function (Ref : Icon_Ref; Edge : Positive) return Thumbnail;
   procedure Set_Atlas (Ctx : in out Context; Find : Atlas_Lookup);
   procedure Register
     (Ctx : in out Context; ID : Custom_ID; Bytes : not null Pack_Access;
      Status : out Codec.Decode_Status);
   procedure Unload (Ctx : in out Context; ID : Custom_ID);
   function Lookup
     (Ctx : in out Context; Name : String; ID : Catalog_ID := Default_ID) return Icon_Ref;
   function Valid (Ctx : in out Context; Ref : Icon_Ref) return Boolean;
   --  For code generated from the matching pack directory.
   function Stock_Ref (Index : Codec.Pack_Icon_Index) return Icon_Ref;
   procedure Load
     (Ctx : in out Context; Ref : Icon_Ref; Obj : out Icons.Icon_Object;
      Status : out Codec.Decode_Status);
   procedure Draw
     (Ctx : in out Context; C : Canvas; Bounds : Rect; Ref : Icon_Ref;
      Badge : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Use_Tint : Boolean := False; Tint : Color := 0;
      Ribbon : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon;
      Effect : Icon_Effects.Style := Icon_Effects.No_Effect);
   --  Rasterize at the canvas density. Clip the result without resizing
   --  partially visible icons. Reuses the ordinary context and atlas.
   procedure Draw_Native
     (Ctx : in out Context; C : Canvas; Bounds : Rect; Ref : Icon_Ref);
   function Decode_Count (Ctx : Context) return Natural;
   function Raster_Count (Ctx : Context) return Natural;
   function Mask_Count (Ctx : Context) return Natural;
private
   type Icon_Ref is record
      Generation : Interfaces.Unsigned_32 := 0;
      ID : Catalog_ID := Default_ID;
      Index : Interfaces.Unsigned_16 := 0;
   end record with Size => 64;
   No_Icon : constant Icon_Ref := (others => <>);
   function Stock_Ref (Index : Codec.Pack_Icon_Index) return Icon_Ref is
     ((0, Default_ID, Interfaces.Unsigned_16 (Index)));
   type Source is record
      Bytes : Pack_Access := null;
      Pack : Codec.Pack_View := Codec.Empty_Pack;
      Generation : Interfaces.Unsigned_32 := 0;
   end record;
   type Directory is array (Catalog_ID) of Source;
   type Cached_Icon (Max_Edge : Icons.Cache_Edge) is record
      Ref : Icon_Ref := No_Icon;
      Image : Icons.Icon_Object (Max_Edge);
   end record;
   type Cache is array (Positive range <>) of Cached_Icon (40);
   type Context (Capacity : Positive) is limited record
      Atlas : Atlas_Lookup := null;
      Ribbons : Icon_Ribbons.Cache (16);
      Selection : Icon_Effects.Mask;
      Preview : Cached_Icon (Icons.Cache_Edge'Last);
      Packs : Directory;
      Items : Cache (1 .. Capacity);
      Next : Positive := 1;
      Decodes, Rasters : Natural := 0;
   end record;
   function Mask_Count (Ctx : Context) return Natural is (Icon_Effects.Build_Count (Ctx.Selection));
   function Raster_Count (Ctx : Context) return Natural is (Ctx.Rasters);
   function Decode_Count (Ctx : Context) return Natural is (Ctx.Decodes);
end CuBit.UI.Icon_Catalogs;
