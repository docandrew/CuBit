with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Strings.Hash;
with Ada.Unchecked_Conversion;

package body Explorer with SPARK_Mode => Off is

   -- A state's bytes, the key of the visited map. (Padding is copied with
   -- the record, so equal states built the same way have equal images; a
   -- missed duplicate only costs a revisit.)
   Image_Length : constant Natural := (State'Size + 7) / 8;
   subtype Image is String (1 .. Image_Length);
   function To_Image is new Ada.Unchecked_Conversion (State, Image);

   type Color is (On_Path, Explored);
   package Visited_Maps is new Ada.Containers.Indefinite_Hashed_Maps
     (Key_Type => String, Element_Type => Color, Hash => Ada.Strings.Hash,
      Equivalent_Keys => "=");

   function Run return Result is
      R : Result;
      Visited : Visited_Maps.Map;

      procedure Visit (S : State; Depth : Natural) is
         Key : constant Image := To_Image (S);
         Found : constant Visited_Maps.Cursor := Visited.Find (Key);
         Any : Boolean := False;
      begin
         if Visited_Maps.Has_Element (Found) then
            -- Back on the current path: a cycle, so some path never ends.
            if Visited_Maps.Element (Found) = On_Path then
               R.Unsafe := R.Unsafe + 1;
               R.Livelocks := R.Livelocks + 1;
            end if;
            return;
         end if;
         R.Visits := R.Visits + 1;
         if not Safe (S) then
            R.Unsafe := R.Unsafe + 1;
            Visited.Insert (Key, Explored);
            return;
         end if;
         if Depth >= Max_Depth then
            R.Unsafe := R.Unsafe + 1;
            R.Livelocks := R.Livelocks + 1;
            return;
         end if;
         Visited.Insert (Key, On_Path);
         for T in Step loop
            if Enabled (S, T) then
               Any := True;
               declare
                  Next : State := S;
               begin
                  Apply (Next, T);
                  Visit (Next, Depth + 1);
               end;
            end if;
         end loop;
         if not Any then
            R.Ends := R.Ends + 1;
            if not Settled_Ok (S) then
               R.Unsafe := R.Unsafe + 1;
            end if;
         end if;
         Visited.Replace (Key, Explored);
      end Visit;
   begin
      Visit (Initial, 0);
      return R;
   end Run;

end Explorer;
