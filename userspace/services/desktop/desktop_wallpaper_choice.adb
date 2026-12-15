with Desktop_Wallpaper_Store;
package body Desktop_Wallpaper_Choice is
   package Store renames Desktop_Wallpaper_Store;

   procedure Choose
     (Requested : A.Preferences; Index : out Catalog.Wallpaper_Count; Result : out Outcome) is
   begin
      Index := Catalog.No_Wallpaper;
      Result := Kept;
      if Requested.Kind = A.Solid then
         return;
      elsif Catalog.Count = 0 then
         Result := No_Catalog;
         return;
      elsif Requested.Image.Length = 0 then
         Index := Catalog.Default_Wallpaper;
         Result := Defaulted;
         return;
      end if;
      Index := Catalog.Find (Requested.Image);
      if Index = Catalog.No_Wallpaper then
         Index := Catalog.Default_Wallpaper;
         Result := Unknown_Wallpaper;
      end if;
   end Choose;

   procedure Settle (Requested : in out A.Preferences; Result : out Outcome) is
      Index : Catalog.Wallpaper_Count;
   begin
      Choose (Requested, Index, Result);
      if Index /= Catalog.No_Wallpaper then
         Requested.Image := Catalog.Name (Index);
      end if;
   end Settle;

   use type Desktop_Backdrop_Style.Procedural_Kind;

   function Is_Ready (Index : Catalog.Wallpaper_Count) return Boolean is
     (Index /= Catalog.No_Wallpaper and then Index <= Catalog.Count and then
      (Catalog.Procedural (Index) /= Desktop_Backdrop_Style.None or else Store.Ready (Index)));

   function Shown_Index (Chosen : Catalog.Wallpaper_Count) return Catalog.Wallpaper_Count is
     (if Chosen = Catalog.No_Wallpaper then Catalog.No_Wallpaper
      elsif Is_Ready (Chosen) then Chosen
      elsif Is_Ready (Catalog.Default_Wallpaper) then Catalog.Default_Wallpaper
      else Catalog.No_Wallpaper);

   function Style_For
     (Requested : A.Preferences; Index : Catalog.Wallpaper_Count;
      Clock : Desktop_Backdrop_Style.Procedural_Clock := Desktop_Backdrop_Style.Default_Clock)
     return Desktop_Backdrop_Style.Backdrop
   is
      Result : Desktop_Backdrop_Style.Backdrop :=
        (Scheme => Requested.Scheme, Position => Requested.Position,
         Color => (if Requested.Kind = A.Solid then Requested.Color else A.Slate),
         others => <>);
   begin
      if Index /= Catalog.No_Wallpaper and then Index <= Catalog.Count and then
        Catalog.Procedural (Index) /= Desktop_Backdrop_Style.None
      then
         Result.Procedural := Catalog.Procedural (Index);
         Result.Clock := Desktop_Backdrop_Style.Effective_Clock (Result.Procedural, Clock);
      elsif Store.Ready (Index) then
         Result.Image := Index;
         Result.Width := Store.Width (Index);
         Result.Height := Store.Height (Index);
      end if;
      return Result;
   end Style_For;
end Desktop_Wallpaper_Choice;
