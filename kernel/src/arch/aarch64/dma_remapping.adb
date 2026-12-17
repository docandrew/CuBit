-------------------------------------------------------------------------------
-- CuBitOS — AArch64 DMA Remapping (ARM SMMUv3 backend)
-- Copyright (C) 2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;
with SMMUv3;

package body DMA_Remapping with SPARK_Mode => Off is

   procedure Setup is
   begin
      SMMUv3.Setup;
   end Setup;

   function Translating return Boolean is
   begin
      return SMMUv3.Translating;
   end Translating;

   procedure Map_Grant
     (Requester : Unsigned_16;
      Owner     : Unsigned_64;
      Physical  : Unsigned_64;
      Pages     : Unsigned_64;
      Writable  : Boolean;
      Domain    : out Unsigned_64;
      Result    : out Grant_Result)
   is
   begin
      SMMUv3.Map_Grant (Requester, Owner, Physical, Pages, Writable, Domain, Result);
   end Map_Grant;

   procedure Unmap_Grant
     (Domain   : Unsigned_64;
      Physical : Unsigned_64;
      Pages    : Unsigned_64;
      Released : out Boolean)
   is
   begin
      SMMUv3.Unmap_Grant (Domain, Physical, Pages, Released);
   end Unmap_Grant;

   procedure Release_Owner (Owner : Unsigned_64) is
   begin
      SMMUv3.Release_Owner (Owner);
   end Release_Owner;

   procedure Service_Faults is
   begin
      SMMUv3.Service_Faults;
   end Service_Faults;

   function Hot_Swap_State_Bytes return Unsigned_64 is
   begin
      return SMMUv3.Hot_Swap_State_Bytes;
   end Hot_Swap_State_Bytes;

   procedure Export_Hot_Swap_State
     (Dest      : System.Address;
      Max_Bytes : Unsigned_64;
      Written   : out Unsigned_64)
   is
   begin
      SMMUv3.Export_Hot_Swap_State (Dest, Max_Bytes, Written);
   end Export_Hot_Swap_State;

   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean)
   is
   begin
      SMMUv3.Adopt_Hot_Swap_State (Src, Bytes, OK);
   end Adopt_Hot_Swap_State;

end DMA_Remapping;
