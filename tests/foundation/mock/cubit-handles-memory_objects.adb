------------------------------------------------------------------------------
--  CuBit Foundation Hosted Test Fixture: Mock CuBit.Handles.Memory_Objects
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Handles.Memory_Objects is

   Self_Proc : Process := No_Process;

   function Valid (Item : Memory) return Boolean is
     (CuBit.Handles.ABI.Is_Handle_Word (Item.Word));

   procedure Use_Self_Process (Authority : Process) is
   begin
      Self_Proc := Authority;
   end Use_Self_Process;

   function Own_Process return Process is (Self_Proc);

   function Create
     (Self     : Process;
      Pages    : ABI.Page_Count;
      Writable : Boolean;
      Item     : out Memory;
      Grant    : Boolean := False) return ABI.Outcome
   is
      pragma Unreferenced (Self, Pages, Writable, Grant);
   begin
      Item := (Word => 16#0000_0001_0000_0010#);
      return ABI.Done;
   end Create;

   function Wrap_Owned
     (Self     : Process;
      Base     : System.Address;
      Pages    : ABI.Page_Count;
      Writable : Boolean;
      Item     : out Memory;
      Grant    : Boolean := False) return ABI.Outcome
   is
      pragma Unreferenced (Self, Base, Pages, Writable, Grant);
   begin
      Item := (Word => 16#0000_0001_0000_0011#);
      return ABI.Done;
   end Wrap_Owned;

   function Page_Count_Of (Item : Memory) return Unsigned_64 is
     (if Valid (Item) then 1 else 0);

   function Map
     (Item     : Memory;
      Writable : Boolean;
      Address  : out System.Address) return ABI.Outcome
   is
      pragma Unreferenced (Item, Writable);
   begin
      Address := System.Null_Address;
      return ABI.Not_Memory;
   end Map;

   function Unmap (Item : Memory) return ABI.Outcome is
      pragma Unreferenced (Item);
   begin
      return ABI.Done;
   end Unmap;

   function Adopt (Item : Memory) return ABI.Outcome is
      pragma Unreferenced (Item);
   begin
      return ABI.Done;
   end Adopt;

   function Unadopt (Item : Memory) return ABI.Outcome is
      pragma Unreferenced (Item);
   begin
      return ABI.Done;
   end Unadopt;

   function Revoke (Item : Memory) return ABI.Outcome is
      pragma Unreferenced (Item);
   begin
      return ABI.Done;
   end Revoke;

   function Copy (Item : Memory; Kept : Rights) return Derivation is
     (Make (CuBit.Handles.ABI.Memory, Item.Word, Kept, 0, 0, 0, 0));

   function From_Word (Word : Unsigned_64) return Memory is
     ((Word => Word));

   function Describe
     (Item   : Memory;
      View   : Unsigned_64;
      Result : out Description) return ABI.Outcome
   is
      pragma Unreferenced (Item, View);
   begin
      Result := (others => 0);
      return ABI.Done;
   end Describe;

   function Close (Item : Memory) return Boolean is
      pragma Unreferenced (Item);
   begin
      return True;
   end Close;

   function Word_Of (Item : Memory) return Unsigned_64 is (Item.Word);

end CuBit.Handles.Memory_Objects;
