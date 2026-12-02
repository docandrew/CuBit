------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Publication_Offers is
   use type CuBit.Messages.Process_ID;

   type Entry_State is record
      Valid : Boolean := False;
      Owner : CuBit.Messages.Process_ID := CuBit.Messages.No_Process;
      Mem   : MO.Memory := MO.No_Memory;
   end record;

   Held : array (Catalog.Service_Publication) of Entry_State := [others => <>];

   procedure Withdraw (P : Catalog.Service_Publication) is
      Ignore : Boolean;
   begin
      if Held (P).Valid then
         if MO.Valid (Held (P).Mem) then
            Ignore := MO.Close (Held (P).Mem);
            pragma Unreferenced (Ignore);
         end if;
         Held (P) := (others => <>);
      end if;
   end Withdraw;

   procedure Offer
     (Code : Unsigned_32; Mem : in out MO.Memory; Owner : CuBit.Messages.Process_ID;
      Identity : String; Result : out Offer_Result)
   is
      P : Catalog.Service_Publication;
      Ignore : Boolean;
   begin
      if not Catalog.Known (Code) then
         if MO.Valid (Mem) then Ignore := MO.Close (Mem); end if;
         Mem := MO.No_Memory;
         Result := Unknown_Publication;
         return;
      end if;
      P := Catalog.Publication_Of (Code);
      if Identity /= Catalog.Owner (P) then
         if MO.Valid (Mem) then Ignore := MO.Close (Mem); end if;
         Mem := MO.No_Memory;
         Result := Not_The_Owner;
         return;
      end if;
      if not MO.Valid (Mem) or else MO.Page_Count_Of (Mem) < Unsigned_64 (Catalog.Pages (P)) then
         if MO.Valid (Mem) then Ignore := MO.Close (Mem); end if;
         Mem := MO.No_Memory;
         Result := Not_Acquired;
         return;
      end if;
      --  A restarted owner's offer replaces its predecessor's.
      Withdraw (P);
      Held (P) := (Valid => True, Owner => Owner, Mem => Mem);
      Mem := MO.No_Memory;
      Result := Accepted;
      pragma Unreferenced (Ignore);
   end Offer;

   function Memory_Of (P : Catalog.Service_Publication) return MO.Memory is
     (if Held (P).Valid then Held (P).Mem else MO.No_Memory);

   procedure Owner_Ended (Process : CuBit.Messages.Process_ID) is
   begin
      for P in Catalog.Service_Publication loop
         if Held (P).Valid and then Held (P).Owner = Process then
            Withdraw (P);
         end if;
      end loop;
   end Owner_Ended;

   function Offered (P : Catalog.Service_Publication) return Boolean is (Held (P).Valid);
end Publication_Offers;
