------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Client-side persistent zero-copy block ring transport over
--  CuBit.Request_Channels (producer-owned dual CAP_MEMORY regions +
--  Notifications).
--
--  @description
--  Open_For_Endpoint creates the client's RW CAP_MEMORY region
--  (Client_Ring_Pages + Data_Pages pages) and negotiates control-plane
--  OP_OPEN_RING. On success:
--    - The driver maps the client region hardware read-only (SQ + write arena;
--      Write_Base = Loan.Base + Client_Arena_Offset).
--    - The driver replies with its own server region mapped hardware read-only
--      in the client (CQ + read arena; Read_Base = Server_Base +
--      Server_Arena_Offset).
--  On drivers that do not offer rings (for example, multi-unit USB routing),
--  Open_For_Endpoint falls back transparently with Ring_Slot = 0 and
--  Write_Base = Read_Base = Loan.Base so callers use legacy Call_Lending.
--
--  Mutable ring cursors live in a per-process slot table indexed by Ring_Slot,
--  so Device_Session remains copy-safe and usable with `in` mode parameters.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Block_Devices; use CuBit.Block_Devices;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages;

package CuBit.Block_Ring_Client is

   --  Allocate Loan and negotiate a producer-owned persistent block ring with
   --  Endpoint. OK = True whenever Loan is usable (either via persistent ring
   --  when Ring_Slot /= 0, or via legacy Call_Lending when Ring_Slot = 0).
   procedure Open_For_Endpoint
     (Endpoint   : CuBit.Handles.Endpoint;
      Data_Pages : Unsigned_64;
      Loan       : in out CuBit.Memory_Loans.Buffer;
      Write_Base : out System.Address;
      Read_Base  : out System.Address;
      Ring_Slot  : out Unsigned_32;
      OK         : out Boolean;
      Deadline   : Unsigned_64 := CuBit.Messages.Wait_Forever);

   --  Look up the active Ring_Slot bound to Endpoint (0 if none).
   function Slot_For (Endpoint : CuBit.Handles.Endpoint) return Unsigned_32;

   --  Return the read arena base for Ring_Slot when active, else Fallback.
   function Read_Buffer_For
     (Ring_Slot : Unsigned_32;
      Fallback  : System.Address) return System.Address;

   --  Tear down any persistent ring bound to Endpoint (does not close Loan).
   procedure Close_For_Endpoint (Endpoint : CuBit.Handles.Endpoint);

   --  Tear down a ring by slot (does not close Loan).
   procedure Close_Slot (Ring_Slot : in out Unsigned_32);

   --  Execute one block read or write using the persistent ring when
   --  Ring_Slot /= 0, or legacy Call_Lending when Ring_Slot = 0.
   procedure Transfer
     (Endpoint          : CuBit.Handles.Endpoint;
      Ring_Slot         : Unsigned_32;
      Loan              : CuBit.Memory_Loans.Buffer;
      Write             : Boolean;
      First_Block       : Unsigned_64;
      Block_Count       : Unsigned_64;
      Logical_Size      : Logical_Block_Size;
      Arena_Offset      : Unsigned_64 := 0;
      Force_Unit_Access : Boolean := False;
      Moved             : out Unsigned_64;
      OK                : out Boolean;
      Timed_Out         : out Boolean;
      Deadline          : Unsigned_64 := CuBit.Messages.Wait_Forever);

   --  Execute a cache flush using the persistent ring when Ring_Slot /= 0,
   --  or legacy OP_FLUSH_DEVICE when Ring_Slot = 0.
   procedure Flush
     (Endpoint  : CuBit.Handles.Endpoint;
      Ring_Slot : Unsigned_32;
      Durable   : out Boolean;
      Timed_Out : out Boolean;
      Deadline  : Unsigned_64 := CuBit.Messages.Wait_Forever);

end CuBit.Block_Ring_Client;
