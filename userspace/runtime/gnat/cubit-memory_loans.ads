------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Reusable and one-shot shared memory buffers over CAP_MEMORY + IPC transfer.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Messages;

package CuBit.Memory_Loans is

   package MO renames CuBit.Handles.Memory_Objects;
   package HIPC renames CuBit.Handles.IPC;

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

   --  Create a grantable CAP_MEMORY object of Pages pages and map it RW.
   procedure Create_Mapped (Pages : Unsigned_64; Item : out Buffer; OK : out Boolean);

   --  Revoke peer copies and close Item's mapping and memory object.
   procedure Close (Item : in out Buffer);

   --  Revoke peer copies while keeping Item mapped for reuse by this caller.
   procedure Revoke_Peers (Item : Buffer);

   --  Wrap Item's CAP_MEMORY as a Copied Sent_Handle (RO or RW) for Call_With
   --  or Reply_With.
   function Lend (Item : Buffer; Writable : Boolean) return HIPC.Sent_Handle;

   --  Synchronous Call carrying one lent CAP_MEMORY buffer.
   function Call_Lending
     (Target   : CuBit.Handles.Endpoint;
      Msg      : in out CuBit.Messages.Message;
      Item     : Buffer;
      Writable : Boolean;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever)
     return CuBit.Messages.MessageTag;

   --  Procedure form returning Reply and explicit Answered flag (OK).
   procedure Call_Lending
     (Target   : CuBit.Handles.Endpoint;
      Item     : Buffer;
      Writable : Boolean;
      Request  : CuBit.Messages.Message;
      Reply    : out CuBit.Messages.Message;
      OK       : out Boolean;
      Deadline : Unsigned_64 := CuBit.Messages.Wait_Forever);

   --  Accept and map a single CAP_MEMORY handle offered by From on the current
   --  request, checking that it holds at least Min_Bytes bytes. Caller must
   --  release via Close_Mapped when finished.
   procedure Map_Offered
     (From         : CuBit.Messages.Process_ID;
      Min_Bytes    : Unsigned_64;
      Writable     : Boolean;
      Mem          : out MO.Memory;
      Base         : out System.Address;
      Mapped_Bytes : out Unsigned_64;
      OK           : out Boolean);

   --  Accept and map a CAP_MEMORY from an already-received Carried handle.
   procedure Map_Carried
     (Item         : HIPC.Carried;
      Min_Bytes    : Unsigned_64;
      Writable     : Boolean;
      Mem          : out MO.Memory;
      Base         : out System.Address;
      Mapped_Bytes : out Unsigned_64;
      OK           : out Boolean);

   --  Unmap and close a mapped peer CAP_MEMORY handle.
   procedure Close_Mapped (Mem : in out MO.Memory);

end CuBit.Memory_Loans;
