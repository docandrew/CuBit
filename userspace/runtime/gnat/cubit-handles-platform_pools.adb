------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  CuBit.Handles.Platform_Pools - implementation
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements;
with CuBit.Handles.Kernel;
with CuBit.Messages;

package body CuBit.Handles.Platform_Pools is

   package K renames CuBit.Handles.Kernel;

   function Address_Word (A : System.Address) return Unsigned_64 is
     (Unsigned_64 (System.Storage_Elements.To_Integer (A)));

   function Pool_Call (Pool : Device_Memory; Words_Address : Unsigned_64) return Unsigned_64;
   function Pool_Call (Pool : Device_Memory; Words_Address : Unsigned_64) return Unsigned_64 is
      Msg : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Tag : Unsigned_64;
   begin
      Msg.tag.label := Platform_Pool_ABI.Pool_Call_Label;
      Msg.tag.length := 1;
      Msg.words := [Words_Address, 0, 0, 0];
      Tag := K.Call (K.Call_Endpoint, K.Word (Pool), Address_Word (Msg'Address),
                     0, CuBit.Messages.Wait_Forever);
      if Tag = 0 or else Tag = Unsigned_64'Last
        or else Msg.tag.label /= Platform_Pool_ABI.Pool_Call_Label
      then
         return ABI.Refusal_Word (ABI.Invalid_Handle);
      end if;
      return Msg.words (0);
   end Pool_Call;

   function Map
     (Pool : Device_Memory; Physical, Virtual, Pages : Unsigned_64;
      Read_Only : Boolean; Why : out Platform_Pool_ABI.Refusal_Record) return Unsigned_64
   is
      Refusal : aliased Platform_Pool_ABI.Refusal_Record := [others => 0];
      Msg     : aliased CuBit.Messages.Message := CuBit.Messages.NULL_MESSAGE;
      Flags   : constant Unsigned_64 :=
        (if Read_Only then Platform_Pool_ABI.Read_Only_Mode
         else Platform_Pool_ABI.Read_Write_Mode);
      Tag     : Unsigned_64;
   begin
      if Pages > Unsigned_64 (Unsigned_32'Last) then
         Why := Refusal;
         return Platform_Pool_ABI.Refusal_Word (Platform_Pool_ABI.Invalid_Request);
      end if;
      Msg.tag.label := ABI.Map_Device_Label;
      Msg.tag.length := 4;
      Msg.words :=
        [Physical, Virtual, Pages or Shift_Left (Flags, 32),
         Address_Word (Refusal'Address)];
      Tag := K.Call_Registers (K.Word (Pool), Msg'Address);
      Why := Refusal;
      if Tag = 0 or else Tag = Unsigned_64'Last
        or else Msg.tag.label /= ABI.Map_Device_Label
      then
         return ABI.Refusal_Word (ABI.Invalid_Handle);
      end if;
      return Msg.words (0);
   end Map;

   function Declare_Pool
     (Pool : Device_Memory; Members, Claims, Late_Room : Unsigned_64) return Unsigned_64
   is
      Words : aliased ABI.Derivation := [others => 0];
   begin
      Words (ABI.Source) := K.Word (Pool);
      Words (ABI.Flags) := (if Late_Room = 0 then ABI.Narrow else ABI.Narrow or ABI.Set_Tag);
      Words (ABI.Base) := Members;
      Words (ABI.Length) := Claims;
      Words (ABI.Tag) := Late_Room;
      return Pool_Call (Pool, Address_Word (Words'Address));
   end Declare_Pool;

   function Insert
     (Pool, Source : Device_Memory; Physical, Bytes : Unsigned_64;
      Kind : Platform_Pool_ABI.Pool_Member_Kind) return Unsigned_64
   is
      Words : aliased ABI.Derivation :=
        K.Derivation_Words (Narrowed (Source, Read_Write, Physical, Bytes));
   begin
      --  The member's kind rides in the Tag word (Platform_Pool_ABI).
      Words (ABI.Flags) := Words (ABI.Flags) or ABI.Set_Tag;
      Words (ABI.Tag) := Platform_Pool_ABI.Member_Kind_Word (Kind);
      return Pool_Call (Pool, Address_Word (Words'Address));
   end Insert;

end CuBit.Handles.Platform_Pools;
