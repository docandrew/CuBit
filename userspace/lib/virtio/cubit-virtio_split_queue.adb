------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Virtio_Split_Queue with SPARK_Mode is

   procedure Init
     (Q        : out Queue_Tracker;
      Capacity : Ring_Capacity)
   is
   begin
      Q :=
        (Initialized => True,
         Capacity    => Capacity,
         Avail_Idx   => 0,
         Used_Seen   => 0,
         Allocated   => [others => False],
         Free_Count  => Capacity,
         In_Flight   => 0);
   end Init;

   procedure Alloc_Desc
     (Q  : in out Queue_Tracker;
      Id : out Desc_Index;
      OK : out Boolean)
   is
   begin
      Id := 0;
      OK := False;
      if Q.Free_Count = 0 then
         return;
      end if;
      for I in 0 .. Q.Capacity - 1 loop
         if not Q.Allocated (Desc_Index (I)) then
            Q.Allocated (Desc_Index (I)) := True;
            Q.Free_Count := Q.Free_Count - 1;
            Id := Desc_Index (I);
            OK := True;
            return;
         end if;
      end loop;
   end Alloc_Desc;

   procedure Free_Desc
     (Q  : in out Queue_Tracker;
      Id : Desc_Index;
      OK : out Boolean)
   is
   begin
      OK := False;
      if Natural (Id) >= Q.Capacity then
         return;
      end if;
      if not Q.Allocated (Id) or else Q.Free_Count >= Q.Capacity then
         return;
      end if;
      Q.Allocated (Id) := False;
      Q.Free_Count := Q.Free_Count + 1;
      OK := True;
   end Free_Desc;

   procedure Note_Submit
     (Q    : in out Queue_Tracker;
      Slot : out Desc_Index;
      OK   : out Boolean)
   is
   begin
      Slot := 0;
      OK := False;
      if Q.In_Flight >= Q.Capacity then
         return;
      end if;
      Slot := Ring_Slot (Q.Avail_Idx, Q.Capacity);
      Q.Avail_Idx := Q.Avail_Idx + 1;
      Q.In_Flight := Q.In_Flight + 1;
      OK := True;
   end Note_Submit;

   procedure Check_Used
     (Q         : Queue_Tracker;
      Used_Idx  : Unsigned_16;
      Pending   : out Natural;
      Valid_Idx : out Boolean)
   is
      Delta_Mod : constant Unsigned_16 := Used_Idx - Q.Used_Seen;
   begin
      if Natural (Delta_Mod) > Q.In_Flight or else Natural (Delta_Mod) > Q.Capacity then
         Pending := 0;
         Valid_Idx := False;
      else
         Pending := Natural (Delta_Mod);
         Valid_Idx := True;
      end if;
   end Check_Used;

   procedure Take_Used
     (Q    : in out Queue_Tracker;
      Slot : out Desc_Index;
      OK   : out Boolean)
   is
   begin
      Slot := 0;
      OK := False;
      if Q.In_Flight = 0 then
         return;
      end if;
      Slot := Ring_Slot (Q.Used_Seen, Q.Capacity);
      Q.Used_Seen := Q.Used_Seen + 1;
      Q.In_Flight := Q.In_Flight - 1;
      OK := True;
   end Take_Used;

end CuBit.Virtio_Split_Queue;
