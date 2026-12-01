------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CuBit.Keys.Labels;

package body CuBit.UI.Commands with SPARK_Mode is
   use type Map.Bind_Result;

   procedure Load
     (M : out Map.Keymap; Defaults : Default_Table; Refused : out Natural)
   is
      Result : Map.Bind_Result;
   begin
      Map.Clear (M);
      Refused := 0;
      for C in Command loop
         if Defaults (C).Primary /= Keys.No_Chord then
            Map.Bind (M, Defaults (C).Primary, C, Result);
            if Result /= Map.Bound and then Refused < Natural'Last then
               Refused := Refused + 1;
            end if;
         end if;
         pragma Loop_Invariant (Map.Valid (M));
      end loop;
      for C in Command loop
         if Defaults (C).Alternate /= Keys.No_Chord then
            Map.Bind (M, Defaults (C).Alternate, C, Result);
            if Result /= Map.Bound and then Refused < Natural'Last then
               Refused := Refused + 1;
            end if;
         end if;
         pragma Loop_Invariant (Map.Valid (M));
      end loop;
   end Load;

   procedure Find_By_Name
     (Target_Name : String; Found : out Boolean; Item : out Command)
   is
   begin
      Found := False;
      Item := Command'First;
      for C in Command loop
         if Name (C) = Target_Name then
            Found := True;
            Item := C;
            return;
         end if;
      end loop;
   end Find_By_Name;

   function Names_Unique return Boolean is
   begin
      for A in Command loop
         if Name (A)'Length = 0 then
            return False;
         end if;
         for B in Command loop
            if A /= B and then Name (A) = Name (B) then
               return False;
            end if;
         end loop;
      end loop;
      return True;
   end Names_Unique;

   function Describe (M : Map.Keymap; Item : Keys.Chord) return String is
      Out_Text : String (1 .. MAXIMUM_DESCRIBE) := [others => ' '];
      Last     : Natural := 0;

      procedure Append (Text : String) is
      begin
         for I in Text'Range loop
            exit when Last >= MAXIMUM_DESCRIBE;
            Last := Last + 1;
            Out_Text (Last) := Text (I);
            pragma Loop_Invariant (Last <= MAXIMUM_DESCRIBE);
         end loop;
      end Append;

      Found  : Boolean;
      Target : Command;
   begin
      Append (CuBit.Keys.Labels.Image (Item));
      Map.Find (M, Item, Found, Target);
      if not Found then
         Append (": unbound");
      else
         Append (": ");
         Append (Name (Target));
         Append (" - ");
         Append (Description (Target));
      end if;
      return Out_Text (1 .. Last);
   end Describe;

end CuBit.UI.Commands;
