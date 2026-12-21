with CuBit.UI.Symbols;
package body CuBit.UI.Icon_Catalogs is
   use type Codec.Decode_Status;

   procedure Set_Atlas (Ctx : in out Context; Find : Atlas_Lookup) is
   begin
      Ctx.Atlas := Find;
   end Set_Atlas;

   procedure Register
     (Ctx : in out Context; ID : Custom_ID; Bytes : not null Pack_Access;
      Status : out Codec.Decode_Status)
   is
      P : Source renames Ctx.Packs (ID);
      View : Codec.Pack_View;
   begin
      if Bytes'First /= 0 or else Bytes'Length > Codec.Max_Pack_Bytes
        or else P.Generation = Interfaces.Unsigned_32'Last
      then
         Status := Codec.Bad_Pack_Layout;
         return;
      end if;
      Codec.Inspect_Pack (Bytes.all, View, Status);
      if Status = Codec.OK then
         P := (Bytes, View, P.Generation + 1);
      end if;
   end Register;

   procedure Unload (Ctx : in out Context; ID : Custom_ID) is
   begin
      Ctx.Packs (ID).Bytes := null;
      Ctx.Packs (ID).Pack := Codec.Empty_Pack;
   end Unload;

   procedure Ensure_Default (P : in out Source) is
      Status : Codec.Decode_Status;
   begin
      if P.Bytes = null then
         Codec.Inspect_Pack (Symbols.Bytes, P.Pack, Status);
         if Status = Codec.OK then
            --  Static lifetime, including a constrained view of embedded storage.
            P.Bytes := Symbols.Bytes'Unrestricted_Access;
         end if;
      end if;
   end Ensure_Default;

   function Valid (Ctx : in out Context; Ref : Icon_Ref) return Boolean is
      P : Source renames Ctx.Packs (Ref.ID);
   begin
      if Ref.ID = Default_ID then Ensure_Default (P); end if;
      return P.Pack.Valid and then Ref.Generation = P.Generation
        and then Natural (Ref.Index) in 1 .. P.Pack.Icon_Count;
   end Valid;

   function Lookup
     (Ctx : in out Context; Name : String; ID : Catalog_ID := Default_ID) return Icon_Ref
   is
      P : Source renames Ctx.Packs (ID);
      Found : Boolean;
      Index : Codec.Pack_Icon_Count;
   begin
      if ID = Default_ID then Ensure_Default (P); end if;
      if not P.Pack.Valid or else Name'Length not in 1 .. Codec.Pack_Name_Max then
         return No_Icon;
      end if;
      Codec.Find_Pack_Icon_By_Name (P.Bytes.all, P.Pack, Name, Found, Index);
      return (if Found then (P.Generation, ID, Interfaces.Unsigned_16 (Index)) else No_Icon);
   end Lookup;

   procedure Load
     (Ctx : in out Context; Ref : Icon_Ref; Obj : out Icons.Icon_Object;
      Status : out Codec.Decode_Status)
   is
      P : Source renames Ctx.Packs (Ref.ID);
   begin
      if not Valid (Ctx, Ref) then
         Icons.Clear (Obj);
         Status := Codec.Bad_Pack_Name;
         return;
      end if;
      Icons.Load_From_Pack_Index (Obj, P.Bytes.all, P.Pack, Positive (Ref.Index), Status);
      if Status = Codec.OK and then Ctx.Decodes < Natural'Last then
         Ctx.Decodes := Ctx.Decodes + 1;
      end if;
   end Load;

   procedure Draw
     (Ctx : in out Context; C : Canvas; Bounds : Rect; Ref : Icon_Ref;
      Badge : Icon_Badges.Badge := Icon_Badges.No_Badge;
      Use_Tint : Boolean := False; Tint : Color := 0;
      Ribbon : Icon_Ribbons.Ribbon := Icon_Ribbons.No_Ribbon;
      Effect : Icon_Effects.Style := Icon_Effects.No_Effect)
   is
      Status : Codec.Decode_Status;
      use type Icon_Effects.Kind;
      Active : constant Boolean := Effect.Mode /= Icon_Effects.None and then Effect.Opacity > 0;
      Slot : constant Positive := Ctx.Next;
      Edge : constant Natural := Natural'Min (Bounds.w, Bounds.h);
      procedure Paint (Item : in out Cached_Icon) is
         Before : constant Natural := Item.Image.Base_Builds;
      begin
         if Active then
            Icon_Effects.Draw_Icon (C, Bounds, Item.Image, Ctx.Selection, Effect, Badge, Ribbon, Use_Tint, Tint);
         else
            Icons.Draw_Icon (C, Bounds, Item.Image, Use_Tint => Use_Tint, Tint => Tint,
                             Badge => Badge, Ribbon => Ribbon);
         end if;
         if Before /= Item.Image.Base_Builds and then Ctx.Rasters < Natural'Last then
            Ctx.Rasters := Ctx.Rasters + 1;
         end if;
      end Paint;
   begin
      if Edge = 0 or else Ref = No_Icon then return; end if;
      if Ref.ID = Default_ID and then Ctx.Atlas /= null and then not Use_Tint
        and then Bounds.w = Bounds.h and then (not Active or else Edge <= Icons.Cache_Edge'Last)
      then
         declare
            Pixels : constant Thumbnail := Ctx.Atlas (Ref, Edge);
            use type Icon_Badges.Kind;
         begin
            if Pixels /= null and then Pixels'Length (1) = Edge and then Pixels'Length (2) = Edge then
               if Active then
                  Icon_Effects.Ensure (Ctx.Selection, Pixels.all, Edge);
                  Icon_Effects.Draw (C, Bounds.x, Bounds.y, Ctx.Selection, Effect);
               end if;
               Draw_Bitmap (C, Bounds.x, Bounds.y, Pixels.all);
               if Edge <= 32 then
                  Icon_Ribbons.Draw (C, Bounds, Ribbon, Ctx.Ribbons);
               else
                  Icon_Ribbons.Draw (C, Bounds, Ribbon, Ctx.Preview.Image.Legend);
               end if;
               if Badge.Form /= Icon_Badges.None and then Icon_Badges.Extra_Width (Badge, Edge) = 0 then
                  Icon_Badges.Draw (C, Bounds, Badge, Ctx.Preview.Image.Mark);
               end if;
               return;
            end if;
         end;
      end if;
      if not Valid (Ctx, Ref) then return; end if;
      if Edge > Ctx.Items (1).Max_Edge then
         if Ctx.Preview.Ref /= Ref then
            Ctx.Preview.Ref := No_Icon;
            Load (Ctx, Ref, Ctx.Preview.Image, Status);
            if Status /= Codec.OK then return; end if;
            Ctx.Preview.Ref := Ref;
         end if;
         Paint (Ctx.Preview);
         return;
      end if;
      for Item of Ctx.Items loop
         if Item.Ref = Ref and then Item.Image.Cached_Edge = Edge
           and then Item.Image.Cached_Use_Tint = Use_Tint
           and then (not Use_Tint or else Item.Image.Cached_Tint = Tint)
         then
            Paint (Item);
            return;
         end if;
      end loop;
      --  Bounded round-robin eviction. Index and generation guard every hit.
      Ctx.Items (Slot).Ref := No_Icon;
      Load (Ctx, Ref, Ctx.Items (Slot).Image, Status);
      if Status /= Codec.OK then return; end if;
      Ctx.Items (Slot).Ref := Ref;
      Ctx.Next := (if Slot = Ctx.Capacity then 1 else Slot + 1);
      Paint (Ctx.Items (Slot));
   end Draw;

   procedure Draw_Native
     (Ctx : in out Context; C : Canvas; Bounds : Rect; Ref : Icon_Ref)
   is
      package G renames Client_Canvas_Geometry;
      Visible : constant Rect := Clamp_Rect (C, Bounds);
      function Physical (R : Rect) return Rect is
         function X (V : Natural) return Natural is
           (G.Relative (C.originX, V, C.densityNumerator, C.densityDenominator));
         function Y (V : Natural) return Natural is
           (G.Relative (C.originY, V, C.densityNumerator, C.densityDenominator));
      begin
         return (X (R.x), Y (R.y), X (R.x + R.w) - X (R.x), Y (R.y + R.h) - Y (R.y));
      end Physical;
   begin
      if Is_Empty (Visible) or else Ref = No_Icon then return; end if;
      if C.densityNumerator = C.densityDenominator then
         Draw (Ctx, C, Bounds, Ref);
      elsif Bounds.x <= G.Logical_Edge'Last - C.originX - Bounds.w
        and then Bounds.y <= G.Logical_Edge'Last - C.originY - Bounds.h
      then
         declare
            Clip : constant Rect := Physical (Visible);
            Pixels : constant Canvas :=
              (addr => C.addr, pitch => C.pitch, width => Clip.x + Clip.w, height => Clip.y + Clip.h,
               clipEnabled => True, clip => Clip, others => <>);
         begin
            Draw (Ctx, Pixels, Physical (Bounds), Ref);
         end;
      end if;
   end Draw_Native;
end CuBit.UI.Icon_Catalogs;
