------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Client_Canvas_Geometry;
with System.Storage_Elements;

package body Desktop_Layer is
   package CCG renames Client_Canvas_Geometry;
   use System.Storage_Elements;
   use type DG.UI_Scale, CSC.Content_Version;

   Bytes_Per_Pixel : constant := 4;
   Heap_Alignment  : constant := 64;

   function Allocate_Zeroed (Bytes, Alignment : Unsigned_64) return System.Address
     with Import, Convention => C, External_Name => "cualloc_allocate_zeroed";
   procedure Free (Item : System.Address)
     with Import, Convention => C, External_Name => "cualloc_free";

   procedure Initialize (L : in out Layer; Source_Base : Unsigned_64) is
   begin
      L.Base := Source_Base;
   end Initialize;

   procedure Reserve (L : in out Layer; Bytes : Unsigned_64; OK : out Boolean) is
   begin
      OK := True;
      if Bytes <= L.Store_Bytes and then L.Store /= System.Null_Address then
         return;
      end if;
      if L.Store /= System.Null_Address then
         Free (L.Store);
      end if;
      L.Store := Allocate_Zeroed (Bytes, Heap_Alignment);
      L.Store_Bytes := (if L.Store = System.Null_Address then 0 else Bytes);
      OK := L.Store /= System.Null_Address;
   end Reserve;

   procedure Begin_Draw
     (L              : in out Layer;
      Logical_W      : Positive;
      Logical_H      : Positive;
      Scale          : DG.UI_Scale;
      C              : out CuBit.UI.Canvas;
      OK             : out Boolean;
      Reserve_Height : Natural := 0)
   is
      Num        : constant CCG.Component := CCG.Component (Scale.Numerator);
      Den        : constant CCG.Component := CCG.Component (Scale.Denominator);
      Phys_W     : constant Natural := CCG.Edge (Logical_W, Num, Den);
      Phys_H     : constant Natural := CCG.Edge (Logical_H, Num, Den);
      Alloc_H    : constant Natural :=
        CCG.Edge (Natural'Max (Logical_H, Reserve_Height), Num, Den);
      Phys_Pitch : constant Natural := Phys_W * Bytes_Per_Pixel;
   begin
      C := (others => <>);
      Reserve (L, Unsigned_64 (Alloc_H) * Unsigned_64 (Phys_Pitch), OK);
      if not OK then
         L.Log_W := 0;
         L.Log_H := 0;
         L.Phys_W := 0;
         L.Phys_H := 0;
         return;
      end if;
      L.Log_W := Logical_W;
      L.Log_H := Logical_H;
      L.Phys_W := Phys_W;
      L.Phys_H := Phys_H;
      L.Current_Scale := Scale;
      C := (addr               => L.Store,
            width              => Logical_W,
            height             => Logical_H,
            pitch              => Phys_Pitch,
            densityNumerator   => Num,
            densityDenominator => Den,
            others             => <>);
   end Begin_Draw;

   function Content_Hash (Base : System.Address; Phys_W, Phys_H : Natural) return Unsigned_64 is
      FNV_Offset : constant Unsigned_64 := 16#CBF2_9CE4_8422_2325#;
      FNV_Prime  : constant Unsigned_64 := 16#0000_0100_0000_01B3#;
      Pixels     : constant Natural := Phys_W * Phys_H;
      Pairs      : constant Natural := Pixels / 2;
      H          : Unsigned_64 :=
        FNV_Offset xor (Shift_Left (Unsigned_64 (Phys_W), 32) or Unsigned_64 (Phys_H));
   begin
      if Pairs > 0 then
         declare
            type Word64_Array is array (0 .. Pairs - 1) of Unsigned_64;
            Words : Word64_Array with Address => Base, Import;
         begin
            for W of Words loop
               H := (H xor W) * FNV_Prime;
            end loop;
         end;
      end if;
      if Pixels mod 2 = 1 then
         declare
            Tail : Unsigned_32
              with Address => Base + Storage_Offset (Pairs * 8), Import;
         begin
            H := (H xor Unsigned_64 (Tail)) * FNV_Prime;
         end;
      end if;
      return H;
   end Content_Hash;

   procedure Commit
     (L           : in out Layer;
      Key_Changed : out Boolean;
      Old_Key     : out CSC.Source_Key;
      Changed     : out Boolean)
   is
      Hash : Unsigned_64;
   begin
      Key_Changed := False;
      Old_Key := 0;
      Changed := False;
      if not Ready (L) then
         return;
      end if;
      if L.ID = 0
        or else L.Bound_Addr /= L.Store
        or else L.Bound_Phys_W /= L.Phys_W
        or else L.Bound_Phys_H /= L.Phys_H
        or else L.Bound_Log_W /= L.Log_W
        or else L.Bound_Log_H /= L.Log_H
      then
         if L.ID /= 0 then
            Old_Key := CSC.Source_Key (L.ID);
         end if;
         L.Serial := L.Serial + 1;
         L.ID := L.Base + L.Serial;
         L.Bound_Addr := L.Store;
         L.Bound_Phys_W := L.Phys_W;
         L.Bound_Phys_H := L.Phys_H;
         L.Bound_Log_W := L.Log_W;
         L.Bound_Log_H := L.Log_H;
         Key_Changed := True;
      end if;
      Hash := Content_Hash (L.Store, L.Phys_W, L.Phys_H);
      if Key_Changed or else L.Ver = CSC.No_Version or else Hash /= L.Last_Hash then
         L.Last_Hash := Hash;
         L.Ver := L.Ver + 1;
         Changed := True;
      end if;
   end Commit;

   procedure Release (L : in out Layer; Old_Key : out CSC.Source_Key) is
   begin
      Old_Key := (if L.ID /= 0 then CSC.Source_Key (L.ID) else 0);
      if L.Store /= System.Null_Address then
         Free (L.Store);
         L.Store := System.Null_Address;
      end if;
      L.Store_Bytes := 0;
      L.ID := 0;
      L.Ver := CSC.No_Version;
      L.Last_Hash := 0;
      L.Log_W := 0;
      L.Log_H := 0;
      L.Phys_W := 0;
      L.Phys_H := 0;
      L.Bound_Addr := System.Null_Address;
      L.Bound_Phys_W := 0;
      L.Bound_Phys_H := 0;
      L.Bound_Log_W := 0;
      L.Bound_Log_H := 0;
      L.Epoch := 0;
   end Release;

   procedure Set_Draw_Epoch (L : in out Layer; Epoch : Unsigned_64) is
   begin
      L.Epoch := Epoch;
   end Set_Draw_Epoch;

   function Matches
     (L         : Layer;
      Logical_W : Natural;
      Logical_H : Natural;
      Scale     : DG.UI_Scale) return Boolean
   is
     (Ready (L)
      and then L.Log_W = Logical_W
      and then L.Log_H = Logical_H
      and then L.Current_Scale = Scale);
end Desktop_Layer;
