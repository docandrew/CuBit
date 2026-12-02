pragma Ada_2022;
package body CuBit.Handles.Memory_Objects is
   function Valid (Item : Memory) return Boolean is (Item.Word /= Capability_ABI.No_Handle);
   procedure Use_Self_Process (Authority : Process) is
      pragma Unreferenced (Authority);
   begin
      null;
   end Use_Self_Process;
   function Own_Process return Process is (No_Process);
   function Create (Self : Process; Pages : ABI.Page_Count; Writable : Boolean;
                    Item : out Memory; Grant : Boolean := False) return ABI.Outcome is
      pragma Unreferenced (Self, Pages, Writable, Grant);
   begin
      Item := No_Memory;
      return ABI.No_Memory;
   end Create;
   function Wrap_Owned (Self : Process; Base : System.Address; Pages : ABI.Page_Count;
                        Writable : Boolean; Item : out Memory; Grant : Boolean := False)
     return ABI.Outcome is
      pragma Unreferenced (Self, Base, Pages, Writable, Grant);
   begin
      Item := No_Memory;
      return ABI.No_Memory;
   end Wrap_Owned;
   function Page_Count_Of (Item : Memory) return Unsigned_64 is
      pragma Unreferenced (Item);
   begin
      return 0;
   end Page_Count_Of;
   function Map (Item : Memory; Writable : Boolean; Address : out System.Address)
     return ABI.Outcome is
      pragma Unreferenced (Item, Writable);
   begin
      Address := System.Null_Address;
      return ABI.No_Memory;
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
      pragma Unreferenced (Item, Kept);
   begin
      return (raise Program_Error);
   end Copy;
   function From_Word (Word : Unsigned_64) return Memory is ((Word => Word));
   function Describe (Item : Memory; View : Unsigned_64; Result : out Description)
     return ABI.Outcome is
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
