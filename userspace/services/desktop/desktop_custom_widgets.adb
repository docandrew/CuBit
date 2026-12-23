------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Custom_Widgets with SPARK_Mode is
   function Active_Count (T : Table) return Widget_Count is
      N : Widget_Count := 0;
   begin
      for I in Widget_Index loop
         if T.Items (I).Used then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Active_Count;

   procedure Upsert
     (T       : in out Table;
      Owner   : Unsigned_64;
      Req     : DP.Deskbar_Widget_Request;
      Success : out Boolean)
   is
      Target      : Natural := 0;
      Owner_Count : Natural := 0;
   begin
      Success := False;
      if Owner = 0 then
         return;
      end if;
      for I in Widget_Index loop
         if T.Items (I).Used and then T.Items (I).Owner = Owner then
            Owner_Count := Owner_Count + 1;
            if T.Items (I).Slot = Req.Slot then
               Target := I;
            end if;
         end if;
      end loop;
      if Target = 0 then
         if Owner_Count >= Max_Widgets_Per_Owner then
            return;
         end if;
         for I in Widget_Index loop
            if not T.Items (I).Used then
               Target := I;
               exit;
            end if;
         end loop;
      end if;
      if Target = 0 then
         return;
      end if;
      T.Items (Target) :=
        (Used        => True,
         Owner       => Owner,
         Slot        => Req.Slot,
         Icon        => Req.Icon,
         Icon_Len    => Req.Icon_Len,
         Ribbon      => Req.Ribbon,
         Ribbon_Len  => Req.Ribbon_Len,
         Reading     => Req.Reading,
         Reading_Len => Req.Reading_Len,
         Has_Dot     => Req.Has_Dot,
         Dot_Fill    => Req.Dot_Fill);
      Success := True;
   end Upsert;

   procedure Clear
     (T       : in out Table;
      Owner   : Unsigned_64;
      Req     : DP.Deskbar_Clear_Request;
      Changed : out Boolean)
   is
   begin
      Changed := False;
      for I in Widget_Index loop
         if T.Items (I).Used
           and then T.Items (I).Owner = Owner
           and then (Req.Clear_All or else T.Items (I).Slot = Req.Slot)
         then
            T.Items (I) := (others => <>);
            Changed := True;
         end if;
      end loop;
   end Clear;

   procedure Reap_Owner
     (T       : in out Table;
      Owner   : Unsigned_64;
      Changed : out Boolean)
   is
   begin
      Changed := False;
      for I in Widget_Index loop
         if T.Items (I).Used and then T.Items (I).Owner = Owner then
            T.Items (I) := (others => <>);
            Changed := True;
         end if;
      end loop;
   end Reap_Owner;
end Desktop_Custom_Widgets;
