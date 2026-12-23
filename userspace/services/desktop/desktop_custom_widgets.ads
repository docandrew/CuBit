------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Bounded, owner-isolated table of client-published Deskbar CVIF widgets.
--
--  @description
--  Pure SPARK state model backing Set_Deskbar_Widget / Clear_Deskbar_Widget.
--  Each entry is keyed by (Owner_PID, Slot) so one client can never overwrite
--  or remove another client's widget, and dead clients' widgets are reaped
--  automatically when their owner process exits.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Desktop_Protocol;

package Desktop_Custom_Widgets with SPARK_Mode is
   package DP renames CuBit.Desktop_Protocol;

   Max_Widgets           : constant := 8;
   Max_Widgets_Per_Owner : constant := 3;
   subtype Widget_Index is Positive range 1 .. Max_Widgets;
   subtype Widget_Count is Natural range 0 .. Max_Widgets;

   type Entry_Record is record
      Used        : Boolean                := False;
      Owner       : Unsigned_64            := 0;
      Slot        : DP.Deskbar_Widget_Slot := 0;
      Icon        : String (1 .. 12)       := [others => ' '];
      Icon_Len    : DP.Deskbar_Icon_Len    := 0;
      Ribbon      : String (1 .. 4)        := [others => ' '];
      Ribbon_Len  : DP.Deskbar_Ribbon_Len  := 0;
      Reading     : String (1 .. 8)        := [others => ' '];
      Reading_Len : DP.Deskbar_Reading_Len := 0;
      Has_Dot     : Boolean                := False;
      Dot_Fill    : DP.RGB24               := 0;
   end record;

   type Entry_Array is array (Widget_Index) of Entry_Record;

   type Table is record
      Items : Entry_Array := [others => (others => <>)];
   end record;

   Empty_Table : constant Table := (Items => [others => (others => <>)]);

   function Active_Count (T : Table) return Widget_Count;

   procedure Upsert
     (T       : in out Table;
      Owner   : Unsigned_64;
      Req     : DP.Deskbar_Widget_Request;
      Success : out Boolean)
   with Pre => DP.Valid_Deskbar_Widget (Req);

   procedure Clear
     (T       : in out Table;
      Owner   : Unsigned_64;
      Req     : DP.Deskbar_Clear_Request;
      Changed : out Boolean);

   procedure Reap_Owner
     (T       : in out Table;
      Owner   : Unsigned_64;
      Changed : out Boolean);
end Desktop_Custom_Widgets;
