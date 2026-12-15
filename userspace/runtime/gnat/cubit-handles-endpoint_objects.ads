------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Created endpoints (IPC revision 2, S2b; Endpoint_ABI): an endpoint this
--  process makes, and its receive right.
--
--  @description
--  Create gives a new endpoint charged to this process and its one
--  receive right. Closing the receive right ends the endpoint. A process
--  holds at most Endpoint_ABI.Per_Process_Endpoints of them. Minting send
--  capabilities, receiving and Revoke come with later S2b slices.
------------------------------------------------------------------------------
pragma Ada_2022;
with Endpoint_ABI;

package CuBit.Handles.Endpoint_Objects is

   package ABI renames Endpoint_ABI;

   type Receive_Right is private;
   No_Receive_Right : constant Receive_Right;
   function Valid (Item : Receive_Right) return Boolean;

   --  This process's own process handle (the launcher's "self-process"),
   --  the authority Create takes.
   function Own_Process return Process;

   --  This process's own default endpoint receive right ("self-recv").
   function Own_Receive_Right return Receive_Right;

   --  A new endpoint charged to this process (Own_Process names it).
   function Create (Self : Process; Item : out Receive_Right) return ABI.Outcome;

   --  Mint a badged send capability (CAP_ENDPOINT, RW, optional Grant) for Item.
   function Mint_Send
     (Item   : Receive_Right;
      Badge  : Unsigned_64;
      Grant  : Boolean;
      Result : out Endpoint) return ABI.Outcome;

   --  Ends the endpoint.
   function Close (Item : Receive_Right) return Boolean;

   --  The handle word, for tests that check what the kernel answers it.
   function Word_Of (Item : Receive_Right) return Unsigned_64;

private
   type Receive_Right is new Word_Holder;
   No_Receive_Right : constant Receive_Right := (Word => Capability_ABI.No_Handle);
end CuBit.Handles.Endpoint_Objects;
