------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Heap-backed allocation glue for TCP_Engine (CuAlloc, matching
--  Interface_Table). Not proved: single-threaded service loop.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with System.Address_To_Access_Conversions;

package body TCP_Engine is

   function Allocate_Zeroed (Bytes, Alignment : Unsigned_64) return Unsigned_64
     with Import, Convention => C, External_Name => "cualloc_allocate_zeroed";
   procedure Release (Item : Unsigned_64)
     with Import, Convention => C, External_Name => "cualloc_free";

   No_Block   : constant Unsigned_64 := 0;
   Cache_Line : constant Unsigned_64 := 64;

   package Flow_Conversions is new System.Address_To_Access_Conversions (Flows.Flow);
   package Pool_Conversions is new System.Address_To_Access_Conversions (Pool.Pool);
   package RX_Pool_Conversions is new System.Address_To_Access_Conversions (RX_Pool.Pool);

   Flow_Bytes : constant Unsigned_64 :=
     Unsigned_64 (Flows.Flow'Max_Size_In_Storage_Elements);
   Pool_Bytes : constant Unsigned_64 :=
     Unsigned_64 (Pool.Pool'Max_Size_In_Storage_Elements);
   RX_Pool_Bytes : constant Unsigned_64 :=
     Unsigned_64 (RX_Pool.Pool'Max_Size_In_Storage_Elements);

   Flow_Blocks : array (TCP_Slots.Connection_Index) of Unsigned_64 := [others => No_Block];

   function Flow_Size_Bytes return Natural is (Natural (Flow_Bytes));

   procedure Init_Pool (OK : out Boolean) is
      Block : Unsigned_64;
   begin
      if Shared_Pool = null then
         Block := Allocate_Zeroed (Pool_Bytes, Cache_Line);
         if Block = No_Block then
            OK := False;
            return;
         end if;
         Shared_Pool := Pool_Access
           (Pool_Conversions.To_Pointer (To_Address (Integer_Address (Block))));
         Pool.Initialize (Shared_Pool.all);
      end if;

      if Shared_RX_Pool = null then
         Block := Allocate_Zeroed (RX_Pool_Bytes, Cache_Line);
         if Block = No_Block then
            OK := False;
            return;
         end if;
         Shared_RX_Pool := RX_Pool_Access
           (RX_Pool_Conversions.To_Pointer (To_Address (Integer_Address (Block))));
         RX_Pool.Initialize (Shared_RX_Pool.all);
      end if;

      OK := True;
   end Init_Pool;

   procedure Allocate_Flow (Index : TCP_Slots.Connection_Index; OK : out Boolean) is
      Block : Unsigned_64;
   begin
      if Flow_Table (Index) /= null then
         OK := True;
         return;
      end if;
      Block := Allocate_Zeroed (Flow_Bytes, Cache_Line);
      if Block = No_Block then
         OK := False;
         return;
      end if;
      Flow_Blocks (Index) := Block;
      Flow_Table (Index) := Flow_Access
        (Flow_Conversions.To_Pointer (To_Address (Integer_Address (Block))));
      OK := True;
   end Allocate_Flow;

   procedure Free_Flow (Index : TCP_Slots.Connection_Index) is
   begin
      if Flow_Blocks (Index) /= No_Block then
         Release (Flow_Blocks (Index));
         Flow_Blocks (Index) := No_Block;
      end if;
      Flow_Table (Index) := null;
   end Free_Flow;

end TCP_Engine;
