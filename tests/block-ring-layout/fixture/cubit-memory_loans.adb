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
   function Lend (Item : Buffer; Writable : Boolean) return HIPC.Sent_Handle is
      pragma Unreferenced (Item, Writable);
   begin
      return (raise Program_Error);
   end Lend;
   function Call_Lending
     (Target : CuBit.Handles.Endpoint; Msg : in out CuBit.Messages.Message;
      Item : Buffer; Writable : Boolean;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
      return CuBit.Messages.MessageTag
   is
      pragma Unreferenced (Target, Msg, Item, Writable, Deadline);
   begin
      return CuBit.Messages.NULL_TAG;
   end Call_Lending;
   procedure Call_Lending
     (Target : CuBit.Handles.Endpoint; Item : Buffer; Writable : Boolean;
      Request : CuBit.Messages.Message; Reply : out CuBit.Messages.Message;
      OK : out Boolean; Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
   is
      pragma Unreferenced (Target, Item, Writable, Request, Deadline);
   begin
      Reply := CuBit.Messages.NULL_MESSAGE;
      OK := False;
   end Call_Lending;
   procedure Map_Offered
     (From : CuBit.Messages.Process_ID; Min_Bytes : Unsigned_64; Writable : Boolean;
      Mem : out MO.Memory; Base : out System.Address; Mapped_Bytes : out Unsigned_64;
      OK : out Boolean)
   is
      pragma Unreferenced (From, Min_Bytes, Writable);
   begin
      Mem := MO.No_Memory;
      Base := System.Null_Address;
      Mapped_Bytes := 0;
      OK := False;
   end Map_Offered;
   procedure Map_Carried
     (Item : HIPC.Carried; Min_Bytes : Unsigned_64; Writable : Boolean;
      Mem : out MO.Memory; Base : out System.Address; Mapped_Bytes : out Unsigned_64;
      OK : out Boolean)
   is
      pragma Unreferenced (Item, Min_Bytes, Writable);
   begin
      Mem := MO.No_Memory;
      Base := System.Null_Address;
      Mapped_Bytes := 0;
      OK := False;
   end Map_Carried;
   procedure Close_Mapped (Mem : in out MO.Memory) is
   begin
      Mem := MO.No_Memory;
   end Close_Mapped;
end CuBit.Memory_Loans;
