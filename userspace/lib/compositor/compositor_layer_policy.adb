------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Compositor_Layer_Policy with SPARK_Mode is

   function Make_Entry (Identity : String) return Identity_Entry
     with Pre => Valid_Identity (Identity)
   is
      Item : Identity_Entry := Empty_Identity;
   begin
      Item.Length := Identity'Length;
      for I in 0 .. Identity'Length - 1 loop
         Item.Text (1 + I) := Identity (Identity'First + I);
      end loop;
      return Item;
   end Make_Entry;

   function Is_Overlay_Allowed (P : Policy; Identity : String) return Boolean is
   begin
      if not Valid_Identity (Identity) then
         return False;
      end if;
      for I in 1 .. P.Overlay_Len loop
         if Matches (P.Overlays (I), Identity) then
            return True;
         end if;
      end loop;
      return False;
   end Is_Overlay_Allowed;

   procedure Try_Add_Overlay (P : in out Policy; Identity : String) is
   begin
      if not Valid_Identity (Identity) then
         return;
      end if;
      for I in 1 .. P.Overlay_Len loop
         if Matches (P.Overlays (I), Identity) then
            return;
         end if;
      end loop;
      if P.Overlay_Len < Max_Overlay_Entries then
         P.Overlay_Len := P.Overlay_Len + 1;
         P.Overlays (P.Overlay_Len) := Make_Entry (Identity);
      end if;
   end Try_Add_Overlay;

   procedure Admit_Overlay (P : in out Policy; Identity : String; Added : out Boolean) is
   begin
      Added := False;
      if not Valid_Identity (Identity) then
         return;
      end if;
      for I in 1 .. P.Overlay_Len loop
         if Matches (P.Overlays (I), Identity) then
            Added := True;
            return;
         end if;
      end loop;
      if P.Overlay_Len < Max_Overlay_Entries then
         P.Overlay_Len := P.Overlay_Len + 1;
         P.Overlays (P.Overlay_Len) := Make_Entry (Identity);
         Added := True;
      end if;
   end Admit_Overlay;

   procedure Revoke_Overlay (P : in out Policy; Identity : String) is
   begin
      if not Valid_Identity (Identity) then
         return;
      end if;
      for I in 1 .. P.Overlay_Len loop
         if Matches (P.Overlays (I), Identity) then
            if I < P.Overlay_Len then
               P.Overlays (I) := P.Overlays (P.Overlay_Len);
            end if;
            P.Overlays (P.Overlay_Len) := Empty_Identity;
            P.Overlay_Len := P.Overlay_Len - 1;
            return;
         end if;
      end loop;
   end Revoke_Overlay;

   function Is_Delimiter (C : Character) return Boolean is
     (C = ' ' or else C = ',' or else C = ';' or else C = ASCII.HT
      or else C = ASCII.LF or else C = ASCII.CR or else C = '"' or else C = '[' or else C = ']');

   procedure Load_Overlay_Allowlist (P : in out Policy; Source : String) is
      In_Token : Boolean := False;
      Start    : Positive := 1;
   begin
      P.Overlays := [others => Empty_Identity];
      P.Overlay_Len := 0;
      if Source'Length = 0 then
         return;
      end if;
      for I in Source'Range loop
         pragma Loop_Invariant
           (if In_Token then Start in Source'First .. I);
         if Is_Delimiter (Source (I)) then
            if In_Token and then I > Start then
               Try_Add_Overlay (P, Source (Start .. I - 1));
            end if;
            In_Token := False;
         elsif not In_Token then
            Start := I;
            In_Token := True;
         end if;
      end loop;
      if In_Token then
         Try_Add_Overlay (P, Source (Start .. Source'Last));
      end if;
   end Load_Overlay_Allowlist;

   function Parse_Single_Identity (Source : String) return Identity_Entry is
      First_Found : Boolean := False;
      First_Idx   : Positive := 1;
      Last_Idx    : Positive := 1;
   begin
      if Source'Length = 0 then
         return Empty_Identity;
      end if;
      for I in Source'Range loop
         pragma Loop_Invariant
           (if First_Found then
              First_Idx in Source'First .. I
              and then Last_Idx in First_Idx .. I);
         if not Is_Delimiter (Source (I)) then
            if not First_Found then
               First_Idx := I;
               First_Found := True;
            end if;
            Last_Idx := I;
         end if;
      end loop;
      if First_Found and then Valid_Identity (Source (First_Idx .. Last_Idx)) then
         return Make_Entry (Source (First_Idx .. Last_Idx));
      end if;
      return Empty_Identity;
   end Parse_Single_Identity;

   procedure Set_Input_Method_Provider (P : in out Policy; Identity : String) is
   begin
      P.Input_Method := Parse_Single_Identity (Identity);
   end Set_Input_Method_Provider;

   procedure Set_Assistive_Provider (P : in out Policy; Identity : String) is
   begin
      P.Assistive := Parse_Single_Identity (Identity);
   end Set_Assistive_Provider;

end Compositor_Layer_Policy;
