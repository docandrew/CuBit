------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Icon_Settings is
   use type G.Grid_Col;
   use type G.Grid_Row;
   use type G.Icon_Size_Preset;
   use type G.Sort_Mode;

   function Make_Program (S : String) return Pinned_Program is
      R : Pinned_Program;
      N : constant Natural := Natural'Min (S'Length, R.Data'Length);
   begin
      if N > 0 then
         R.Data (1 .. N) := S (S'First .. S'First + N - 1);
      end if;
      R.Len := N;
      return R;
   end Make_Program;

   function Defaults return Layout_Prefs is
      P : Layout_Prefs;
   begin
      P.Preset := G.Size_48;
      P.Sort := G.Sort_Manual;
      P.Pin_Count := 6;
      P.Pinned (1) := Make_Program ("files.app");
      P.Pinned (2) := Make_Program ("ccl-console.app");
      P.Pinned (3) := Make_Program ("ccl-workbench.app");
      P.Pinned (4) := Make_Program ("ladybird-browser.app");
      P.Pinned (5) := Make_Program ("models.app");
      P.Pinned (6) := Make_Program ("settings.app");
      return P;
   end Defaults;

   function Is_Pinned (Prefs : Layout_Prefs; Program : String) return Boolean is
   begin
      for I in 1 .. Prefs.Pin_Count loop
         if Program_Text (Prefs.Pinned (I)) = Program then
            return True;
         end if;
      end loop;
      return False;
   end Is_Pinned;

   procedure Pin (Prefs : in out Layout_Prefs; Program : String; Changed : out Boolean) is
   begin
      Changed := False;
      if Program'Length = 0 or else Is_Pinned (Prefs, Program)
        or else Prefs.Pin_Count >= Max_Pinned_Apps
      then
         return;
      end if;
      Prefs.Pin_Count := Prefs.Pin_Count + 1;
      Prefs.Pinned (Prefs.Pin_Count) := Make_Program (Program);
      Changed := True;
   end Pin;

   procedure Unpin (Prefs : in out Layout_Prefs; Program : String; Changed : out Boolean) is
   begin
      Changed := False;
      for I in 1 .. Prefs.Pin_Count loop
         if Program_Text (Prefs.Pinned (I)) = Program then
            for J in I .. Prefs.Pin_Count - 1 loop
               Prefs.Pinned (J) := Prefs.Pinned (J + 1);
            end loop;
            Prefs.Pin_Count := Prefs.Pin_Count - 1;
            Changed := True;
            return;
         end if;
      end loop;
   end Unpin;

   function Parse_Nat (S : String; Ok : out Boolean) return Natural is
      V : Natural := 0;
   begin
      Ok := False;
      if S'Length = 0 or else S'Length > 5 then
         return 0;
      end if;
      for Ch of S loop
         if Ch not in '0' .. '9' then
            return 0;
         end if;
         V := V * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      Ok := True;
      return V;
   end Parse_Nat;

   function Trim_Nat (V : Natural) return String is
      S : constant String := Natural'Image (V);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   --  Wire format:
   --    v1|size=48|sort=manual|pins=files.app,settings.app|pos=app:files.app=0,0;file:Notes.txt=0,1
   procedure Decode (Raw : String; Prefs : out Layout_Prefs) is
      Pos        : Natural := Raw'First;
      Saw_Header : Boolean := False;
      Saw_Pins   : Boolean := False;

      procedure Handle_Token (Tok : String) is
      begin
         if Tok = "v1" then
            Saw_Header := True;
         elsif Tok'Length > 5 and then Tok (Tok'First .. Tok'First + 4) = "size=" then
            declare
               V : constant String := Tok (Tok'First + 5 .. Tok'Last);
            begin
               if V = "32" then
                  Prefs.Preset := G.Size_32;
               elsif V = "64" then
                  Prefs.Preset := G.Size_64;
               else
                  Prefs.Preset := G.Size_48;
               end if;
            end;
         elsif Tok'Length > 5 and then Tok (Tok'First .. Tok'First + 4) = "sort=" then
            declare
               V : constant String := Tok (Tok'First + 5 .. Tok'Last);
            begin
               if V = "name" then
                  Prefs.Sort := G.Sort_By_Name;
               elsif V = "kind" then
                  Prefs.Sort := G.Sort_By_Kind;
               elsif V = "type" then
                  Prefs.Sort := G.Sort_By_Type;
               else
                  Prefs.Sort := G.Sort_Manual;
               end if;
            end;
         elsif Tok'Length >= 5 and then Tok (Tok'First .. Tok'First + 4) = "pins=" then
            Saw_Pins := True;
            Prefs.Pin_Count := 0;
            declare
               List : constant String := Tok (Tok'First + 5 .. Tok'Last);
               P    : Natural := List'First;
               Ign  : Boolean;
            begin
               while P <= List'Last loop
                  declare
                     E : Natural := P;
                  begin
                     while E <= List'Last and then List (E) /= ',' loop
                        E := E + 1;
                     end loop;
                     if E > P then
                        Pin (Prefs, List (P .. E - 1), Ign);
                     end if;
                     P := E + 1;
                  end;
               end loop;
            end;
         elsif Tok'Length > 4 and then Tok (Tok'First .. Tok'First + 3) = "pos=" then
            declare
               List : constant String := Tok (Tok'First + 4 .. Tok'Last);
               P    : Natural := List'First;
            begin
               while P <= List'Last loop
                  declare
                     E   : Natural := P;
                     Eq  : Natural := 0;
                     Com : Natural := 0;
                  begin
                     while E <= List'Last and then List (E) /= ';' loop
                        if List (E) = '=' and then Eq = 0 then
                           Eq := E;
                        elsif List (E) = ',' and then Eq > 0 and then Com = 0 then
                           Com := E;
                        end if;
                        E := E + 1;
                     end loop;
                     if Eq > P and then Com > Eq + 1 and then Com < E - 1
                       and then Prefs.Saved_Count < G.Max_Desktop_Items
                     then
                        declare
                           Ok1, Ok2 : Boolean;
                           C_Val    : constant Natural := Parse_Nat (List (Eq + 1 .. Com - 1), Ok1);
                           R_Val    : constant Natural := Parse_Nat (List (Com + 1 .. E - 1), Ok2);
                        begin
                           if Ok1 and then Ok2
                             and then C_Val <= Natural (G.Grid_Col'Last)
                             and then R_Val <= Natural (G.Grid_Row'Last)
                           then
                              Prefs.Saved_Count := Prefs.Saved_Count + 1;
                              Prefs.Saved (Prefs.Saved_Count) :=
                                (Key => G.Make_Key (List (P .. Eq - 1)),
                                 Col => G.Grid_Col (C_Val),
                                 Row => G.Grid_Row (R_Val));
                           end if;
                        end;
                     end if;
                     P := E + 1;
                  end;
               end loop;
            end;
         end if;
      end Handle_Token;
   begin
      Prefs := Defaults;
      Prefs.Saved_Count := 0;
      if Raw'Length = 0 then
         return;
      end if;

      while Pos <= Raw'Last loop
         declare
            E : Natural := Pos;
         begin
            while E <= Raw'Last and then Raw (E) /= '|' loop
               E := E + 1;
            end loop;
            if E > Pos then
               Handle_Token (Raw (Pos .. E - 1));
            end if;
            Pos := E + 1;
         end;
      end loop;

      if not Saw_Header then
         Prefs := Defaults;
      elsif not Saw_Pins then
         declare
            Def : constant Layout_Prefs := Defaults;
         begin
            Prefs.Pinned := Def.Pinned;
            Prefs.Pin_Count := Def.Pin_Count;
         end;
      end if;
   end Decode;

   procedure Encode (Prefs : Layout_Prefs; Out_Buf : out String; Out_Len : out Natural) is
      procedure Put (S : String) is
      begin
         if Out_Len + S'Length <= Out_Buf'Length then
            Out_Buf (Out_Buf'First + Out_Len .. Out_Buf'First + Out_Len + S'Length - 1) := S;
            Out_Len := Out_Len + S'Length;
         end if;
      end Put;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      Put ("v1|size=");
      case Prefs.Preset is
         when G.Size_32 => Put ("32");
         when G.Size_48 => Put ("48");
         when G.Size_64 => Put ("64");
      end case;
      Put ("|sort=");
      case Prefs.Sort is
         when G.Sort_Manual  => Put ("manual");
         when G.Sort_By_Name => Put ("name");
         when G.Sort_By_Kind => Put ("kind");
         when G.Sort_By_Type => Put ("type");
      end case;
      Put ("|pins=");
      for I in 1 .. Prefs.Pin_Count loop
         if I > 1 then Put (","); end if;
         Put (Program_Text (Prefs.Pinned (I)));
      end loop;
      if Prefs.Saved_Count > 0 then
         Put ("|pos=");
         for I in 1 .. Prefs.Saved_Count loop
            declare
               K : constant String := G.Key_Text (Prefs.Saved (I).Key);
               Entry_Str : constant String :=
                 (if I > 1 then ";" else "") & K & "=" &
                 Trim_Nat (Natural (Prefs.Saved (I).Col)) & "," &
                 Trim_Nat (Natural (Prefs.Saved (I).Row));
            begin
               exit when Out_Len + Entry_Str'Length > Out_Buf'Length;
               Put (Entry_Str);
            end;
         end loop;
      end if;
   end Encode;

end Desktop_Icon_Settings;
