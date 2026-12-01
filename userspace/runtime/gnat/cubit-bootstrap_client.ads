------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Bootstrap meeting receiver (IPC revision 2, E9): receives initial
--  capabilities from the launcher on the child's own endpoint before main
--  runs. Zero runtime-library dependencies (shared by Ada user_runtime and
--  libc's Ada).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Startup_Tables;

package CuBit.Bootstrap_Client is

   type Word_Array is array (Positive range <>) of Unsigned_64;

   --  Replace every Bootstrap_ABI.Pending_Word (Index) in Words with the real
   --  handle word delivered by the launcher over Self_Recv. No-op (zero
   --  syscalls) when Words holds no pending markers.
   procedure Receive_Words
     (Self_Recv : Unsigned_64;
      Words     : in out Word_Array;
      OK        : out Boolean);

   --  Same for a decoded Startup_Tables.Table: replaces every Granted entry
   --  carrying a Pending_Word with the real handle word received over Self_Recv.
   procedure Receive_Table
     (Self_Recv : Unsigned_64;
      T         : in out CuBit.Startup_Tables.Table;
      OK        : out Boolean);

   --  Look up a handle word resolved during Receive_Table from its
   --  Bootstrap_ABI.Pending_Word marker; 0 when unknown or not resolved.
   function Resolved_Handle (Pending_Word : Unsigned_64) return Unsigned_64;

   --  Pre-bootstrap one-way messages that arrived on Self_Recv before the
   --  launcher's bootstrap call (e.g. a GPIO sink admitted while a child was
   --  held) are queued here and replayed by Receive_Request.
   function Has_Deferred return Boolean with Inline;
   procedure Pop_Deferred
     (Msg_Address : System.Address;
      From        : out Unsigned_64;
      Found       : out Boolean);

end CuBit.Bootstrap_Client;
