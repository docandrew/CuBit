------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture: Mock CuBit.Memory_Loans Body
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Memory_Loans is

   procedure Create_Mapped (Pages : Unsigned_64; Item : out Buffer; OK : out Boolean) is
      pragma Unreferenced (Pages);
   begin
      Item := Empty_Buffer;
      OK := False;
   end Create_Mapped;

   procedure Close (Item : in out Buffer) is
   begin
      Item := Empty_Buffer;
   end Close;

   procedure Revoke_Peers (Item : Buffer) is
      pragma Unreferenced (Item);
   begin
      null;
   end Revoke_Peers;

   procedure Map_Offered
     (From         : CuBit.Messages.Process_ID;
      Min_Bytes    : Unsigned_64;
      Writable     : Boolean;
      Mem          : out MO.Memory;
      Base         : out System.Address;
      Mapped_Bytes : out Unsigned_64;
      OK           : out Boolean)
   is
      pragma Unreferenced (From, Min_Bytes, Writable);
   begin
      Mem := MO.No_Memory;
      Base := System.Null_Address;
      Mapped_Bytes := 0;
      OK := False;
   end Map_Offered;

   procedure Close_Mapped (Mem : in out MO.Memory) is
   begin
      Mem := MO.No_Memory;
   end Close_Mapped;

end CuBit.Memory_Loans;
