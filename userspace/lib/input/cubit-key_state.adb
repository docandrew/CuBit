------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
package body CuBit.Key_State with SPARK_Mode is

   function Held_Count (B : Board) return Held_Key_Count is
      Count : Held_Key_Count := 0;
   begin
      for K in Keys.Key loop
         if B.Down (K) then
            Count := Count + 1;
         end if;
         pragma Loop_Invariant (Count <= Keys.Key'Pos (K) + 1);
         pragma Loop_Invariant
           ((Count = 0) = (for all J in Keys.Key'First .. K => not B.Down (J)));
      end loop;
      return Count;
   end Held_Count;

   procedure Press (B : in out Board; K : Keys.Key; Repeat : Boolean; At_Time : Timestamp) is
   begin
      if K = Keys.Unknown then
         return;
      end if;
      --  A repeat of a held key changes nothing; a "repeat" of a key the
      --  board thinks is up (its press was lost) still holds it.
      if Repeat and then B.Down (K) then
         return;
      end if;
      if not B.Down (K) then
         B.Down (K) := True;
         B.Pressed (K) := True;
         B.Down_At (K) := At_Time;
      end if;
   end Press;

   procedure Release (B : in out Board; K : Keys.Key; At_Time : Timestamp) is
   begin
      if B.Down (K) then
         B.Released (K) := True;
         B.Up_At (K) := At_Time;
      end if;
      B.Down (K) := False;
   end Release;

   procedure Release_All (B : in out Board; At_Time : Timestamp) is
   begin
      for K in Keys.Key loop
         Release (B, K, At_Time);
         pragma Loop_Invariant (for all J in Keys.Key'First .. K => not Held (B, J));
      end loop;
   end Release_All;

   procedure Take_Snapshot (B : in out Board; Into : out Snapshot) is
   begin
      Into := (Down     => B.Down,
               Pressed  => B.Pressed,
               Released => B.Released,
               Down_At  => B.Down_At,
               Up_At    => B.Up_At);
      B.Pressed := No_Keys;
      B.Released := No_Keys;
   end Take_Snapshot;

end CuBit.Key_State;
