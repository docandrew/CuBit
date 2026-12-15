------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Bridge_Policy with
   SPARK_Mode => On
is
   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Equal_CI (A, B : String) return Boolean is
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if To_Lower (A (A'First + I)) /= To_Lower (B (B'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Equal_CI;

   function Match_CN (Pattern, CN : String) return Boolean is
   begin
      if Pattern'Length = 0 or else CN'Length = 0 then
         return False;
      end if;
      if Pattern'Length >= 2
        and then Pattern (Pattern'First) = '*'
        and then Pattern (Pattern'First + 1) = '.'
      then
         declare
            Suffix_Len : constant Natural := Pattern'Length - 1; --  includes '.'
         begin
            if CN'Length <= Suffix_Len then
               return False;
            end if;
            return Equal_CI
              (Pattern (Pattern'First + 1 .. Pattern'Last),
               CN (CN'Last - Suffix_Len + 1 .. CN'Last));
         end;
      end if;
      return Equal_CI (Pattern, CN);
   end Match_CN;

   procedure Apply_Caps_List
     (Caps : String;
      Rule : in out Principal_Rule;
      OK   : out Boolean)
   is
      Pos : Integer := Caps'First;
   begin
      OK := False;
      Rule.Allow_Observe := False;
      Rule.Allow_Files   := False;
      Rule.Allow_Builds  := False;
      Rule.Allow_Mutate  := False;
      Rule.Allow_Capture := False;

      if Caps'Length = 0 or else Caps'Last >= Integer'Last - 1 then
         return;
      end if;

      while Pos <= Caps'Last loop
         pragma Loop_Invariant (Pos in Caps'Range);
         declare
            Start : constant Integer := Pos;
            Stop  : Integer := Pos;
         begin
            while Stop <= Caps'Last and then Caps (Stop) /= ',' loop
               pragma Loop_Invariant (Stop in Start .. Caps'Last);
               Stop := Stop + 1;
            end loop;
            if Stop > Start then
               declare
                  Tok : constant String := Caps (Start .. Stop - 1);
               begin
                  if Equal_CI (Tok, "all") then
                     Rule.Allow_Observe := True;
                     Rule.Allow_Files   := True;
                     Rule.Allow_Builds  := True;
                     Rule.Allow_Mutate  := True;
                     Rule.Allow_Capture := False; --  capture stays opt-in
                  elsif Equal_CI (Tok, "observe") or else Equal_CI (Tok, "audit") then
                     Rule.Allow_Observe := True;
                  elsif Equal_CI (Tok, "files") then
                     Rule.Allow_Files := True;
                  elsif Equal_CI (Tok, "builds") then
                     Rule.Allow_Builds := True;
                  elsif Equal_CI (Tok, "mutate") or else Equal_CI (Tok, "ops") then
                     Rule.Allow_Mutate := True;
                  elsif Equal_CI (Tok, "capture") then
                     Rule.Allow_Capture := True;
                  else
                     return; --  fail closed on unknown capability token
                  end if;
               end;
            end if;
            exit when Stop > Caps'Last;
            Pos := Stop + 1;
         end;
      end loop;
      OK := True;
   end Apply_Caps_List;

   procedure Parse_Principal_Rule
     (Text  : String;
      Rule  : out Principal_Rule;
      Valid : out Boolean)
   is
      Pos    : Integer := Text'First;
      Has_CN  : Boolean := False;
      Caps_OK : Boolean;
   begin
      Rule  := (others => <>);
      Valid := False;
      if Text'Length = 0 or else Text'Last >= Integer'Last - 1 then
         return;
      end if;

      while Pos <= Text'Last loop
         pragma Loop_Invariant (Pos in Text'Range);
         while Pos <= Text'Last and then Text (Pos) in ' ' | ASCII.HT loop
            pragma Loop_Invariant (Pos in Text'Range);
            Pos := Pos + 1;
         end loop;
         exit when Pos > Text'Last;

         declare
            Start : constant Integer := Pos;
            Eq    : Integer := 0;
            Stop  : Integer := Pos;
         begin
            while Stop <= Text'Last and then Text (Stop) not in ' ' | ASCII.HT loop
               pragma Loop_Invariant (Stop in Start .. Text'Last);
               pragma Loop_Invariant (Eq = 0 or else Eq in Start .. Stop - 1);
               if Eq = 0 and then Text (Stop) = '=' then
                  Eq := Stop;
               end if;
               Stop := Stop + 1;
            end loop;

            if Eq <= Start or else Eq + 1 >= Stop then
               return;
            end if;

            declare
               Key : constant String := Text (Start .. Eq - 1);
               Val : constant String := Text (Eq + 1 .. Stop - 1);
            begin
               if Equal_CI (Key, "cn") then
                  if Val'Length = 0 or else Val'Length > Max_Pattern_Bytes then
                     return;
                  end if;
                  Rule.Pattern := [others => ' '];
                  for I in 0 .. Val'Length - 1 loop
                     pragma Loop_Invariant (I < Val'Length);
                     Rule.Pattern (1 + I) := Val (Val'First + I);
                  end loop;
                  Rule.Pattern_Len := Val'Length;
                  Has_CN := True;
               elsif Equal_CI (Key, "visibility") then
                  if Equal_CI (Val, "host") then
                     Rule.Visibility := Vis_Host_All;
                  elsif Equal_CI (Val, "zone") then
                     Rule.Visibility := Vis_Zone_Scoped;
                  else
                     return;
                  end if;
               elsif Equal_CI (Key, "zone") then
                  if Val'Length = 0 or else Val'Length > Max_Zone_Bytes then
                     return;
                  end if;
                  Rule.Pinned_Zone := [others => ' '];
                  for I in 0 .. Val'Length - 1 loop
                     pragma Loop_Invariant (I < Val'Length);
                     Rule.Pinned_Zone (1 + I) := Val (Val'First + I);
                  end loop;
                  Rule.Pinned_Len := Val'Length;
               elsif Equal_CI (Key, "headless") then
                  if Equal_CI (Val, "true") then
                     Rule.Allow_Headless := True;
                  elsif Equal_CI (Val, "false") then
                     Rule.Allow_Headless := False;
                  else
                     return;
                  end if;
               elsif Equal_CI (Key, "caps") then
                  Apply_Caps_List (Val, Rule, Caps_OK);
                  if not Caps_OK then
                     return;
                  end if;
               else
                  return;
               end if;
            end;

            exit when Stop > Text'Last;
            Pos := Stop;
         end;
      end loop;

      if Has_CN and then Rule.Pattern_Len >= 1 then
         Rule.Used := True;
         Valid := True;
      end if;
   end Parse_Principal_Rule;

   function Session_Visible
     (Vis        : Visibility_Mode;
      Viewer_FP  : String;
      Session_FP : String) return Boolean
   is
   begin
      if Vis = Vis_Host_All then
         return True;
      end if;
      return Viewer_FP = Session_FP;
   end Session_Visible;

   function Activity_Visible
     (Vis           : Visibility_Mode;
      Viewer_Domain : Unsigned_64;
      Event_Domain  : Unsigned_64;
      Viewer_Name   : String;
      Event_Actor   : String) return Boolean
   is
   begin
      if Vis = Vis_Host_All then
         return True;
      end if;
      if Viewer_Domain /= 0 and then Event_Domain = Viewer_Domain then
         return True;
      end if;
      return Viewer_Name = Event_Actor;
   end Activity_Visible;

end Bridge_Policy;
