------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture: Mock CuBit.Memory_Loans
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages;

package CuBit.Memory_Loans is

   package MO renames CuBit.Handles.Memory_Objects;

   Page_Bytes : constant := 4096;

   type Buffer is record
      Mem   : MO.Memory := MO.No_Memory;
      Base  : System.Address := System.Null_Address;
      Pages : Unsigned_64 := 0;
   end record;

   Empty_Buffer : constant Buffer := (others => <>);

   function Ready (Item : Buffer) return Boolean is
     (MO.Valid (Item.Mem) and then System."/=" (Item.Base, System.Null_Address)
      and then Item.Pages > 0);

   function Byte_Length (Item : Buffer) return Unsigned_64 is
     (Item.Pages * Page_Bytes);

   procedure Create_Mapped (Pages : Unsigned_64; Item : out Buffer; OK : out Boolean);
   procedure Close (Item : in out Buffer);
   procedure Revoke_Peers (Item : Buffer);

   procedure Map_Offered
     (From         : CuBit.Messages.Process_ID;
      Min_Bytes    : Unsigned_64;
      Writable     : Boolean;
      Mem          : out MO.Memory;
      Base         : out System.Address;
      Mapped_Bytes : out Unsigned_64;
      OK           : out Boolean);

   procedure Close_Mapped (Mem : in out MO.Memory);

end CuBit.Memory_Loans;
