------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Memory_Object_ABI;

package body CuBit.Memory_Loans is

   package MA renames Memory_Object_ABI;
   use type MA.Outcome;

   procedure Create_Mapped (Pages : Unsigned_64; Item : out Buffer; OK : out Boolean) is
      Mapped : System.Address;
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      Item := Empty_Buffer;
      OK := False;
      if Pages not in MA.Page_Count then
         return;
      end if;
      if MO.Create (MO.Own_Process, Pages, Writable => True,
                    Item => Item.Mem, Grant => True) /= MA.Done
      then
         Item := Empty_Buffer;
         return;
      end if;
      if MO.Map (Item.Mem, Writable => True, Address => Mapped) /= MA.Done
        or else System."=" (Mapped, System.Null_Address)
      then
         Ignore := MO.Close (Item.Mem);
         Item := Empty_Buffer;
         return;
      end if;
      Item.Base := Mapped;
      Item.Pages := Pages;
      OK := True;
   end Create_Mapped;

   procedure Revoke_Peers (Item : Buffer) is
      Ignore : MA.Outcome;
      pragma Unreferenced (Ignore);
   begin
      if MO.Valid (Item.Mem) then
         Ignore := MO.Revoke (Item.Mem);
      end if;
   end Revoke_Peers;

   procedure Close (Item : in out Buffer) is
      Ignore_Rev : MA.Outcome;
      Ignore_Cls : Boolean;
      pragma Unreferenced (Ignore_Rev, Ignore_Cls);
   begin
      if MO.Valid (Item.Mem) then
         Ignore_Rev := MO.Revoke (Item.Mem);
         Ignore_Cls := MO.Close (Item.Mem);
      end if;
      Item := Empty_Buffer;
   end Close;

   function Lend (Item : Buffer; Writable : Boolean) return HIPC.Sent_Handle is
     (HIPC.Copied
        (MO.Copy (Item.Mem,
                  (if Writable then CuBit.Handles.Read_Write else CuBit.Handles.Read_Only))));

   function Call_Lending
     (Target   : CuBit.Handles.Endpoint;
      Msg      : in out CuBit.Messages.Message;
      Item     : Buffer;
      Writable : Boolean;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
     return CuBit.Messages.MessageTag
   is
      Res : constant HIPC.Call_Result :=
        HIPC.Call_With (Target, Msg, Deadline, [1 => Lend (Item, Writable)], Capacity => 0);
   begin
      return Res.Tag;
   end Call_Lending;

   procedure Call_Lending
     (Target   : CuBit.Handles.Endpoint;
      Item     : Buffer;
      Writable : Boolean;
      Request  : CuBit.Messages.Message;
      Reply    : out CuBit.Messages.Message;
      OK       : out Boolean;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
   is
      Msg : CuBit.Messages.Message := Request;
      Res : constant HIPC.Call_Result :=
        HIPC.Call_With (Target, Msg, Deadline, [1 => Lend (Item, Writable)], Capacity => 0);
   begin
      Reply := Msg;
      OK := Res.Answered;
   end Call_Lending;

   procedure Map_Carried
     (Item         : HIPC.Carried;
      Min_Bytes    : Unsigned_64;
      Writable     : Boolean;
      Mem          : out MO.Memory;
      Base         : out System.Address;
      Mapped_Bytes : out Unsigned_64;
      OK           : out Boolean)
   is
      Accepted : constant HIPC.Accepted_Memory := HIPC.Accept_Memory (Item);
      Pages    : Unsigned_64;
      Need     : Unsigned_64;
      Ignore_C : HIPC.Close_Result;
      Ignore_B : Boolean;
      pragma Unreferenced (Ignore_C, Ignore_B);
   begin
      Mem := MO.No_Memory;
      Base := System.Null_Address;
      Mapped_Bytes := 0;
      OK := False;
      if not Accepted.OK then
         Ignore_C := HIPC.Close (Item);
         return;
      end if;
      Mem := Accepted.Value;
      Pages := MO.Page_Count_Of (Mem);
      Need := (if Min_Bytes = 0 then 1 else (Min_Bytes + Page_Bytes - 1) / Page_Bytes);
      if Pages < Need then
         Ignore_B := MO.Close (Mem);
         Mem := MO.No_Memory;
         return;
      end if;
      if MO.Map (Mem, Writable => Writable, Address => Base) /= MA.Done
        or else System."=" (Base, System.Null_Address)
      then
         Ignore_B := MO.Close (Mem);
         Mem := MO.No_Memory;
         Base := System.Null_Address;
         return;
      end if;
      Mapped_Bytes := Pages * Page_Bytes;
      OK := True;
   end Map_Carried;

   procedure Map_Offered
     (From         : CuBit.Messages.Process_ID;
      Min_Bytes    : Unsigned_64;
      Writable     : Boolean;
      Mem          : out MO.Memory;
      Base         : out System.Address;
      Mapped_Bytes : out Unsigned_64;
      OK           : out Boolean)
   is
      Rec : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 1);
   begin
      Mem := MO.No_Memory;
      Base := System.Null_Address;
      Mapped_Bytes := 0;
      OK := False;
      if Rec.Count = 0 then
         return;
      end if;
      Map_Carried (HIPC.Carried_At (Rec, 1), Min_Bytes, Writable, Mem, Base, Mapped_Bytes, OK);
   end Map_Offered;

   procedure Close_Mapped (Mem : in out MO.Memory) is
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      if MO.Valid (Mem) then
         Ignore := MO.Close (Mem);
         Mem := MO.No_Memory;
      end if;
   end Close_Mapped;

end CuBit.Memory_Loans;
