------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The IPC and clock calls CuBit.Block_Driver makes. Hosted tests replace
--  this body with a fixture; the native body calls the kernel.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with CuBit.Block_Ring_Layout;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;

package CuBit.Block_Driver_Runtime is

   --  The next pending service request, without blocking.
   procedure Next_Request
     (Sender : out Process_ID; Request : out Message; Found : out Boolean);

   --  Blocks until a service request arrives.
   procedure Wait_Request (Sender : out Process_ID; Request : out Message);

   --  Saves the current request's reply capability, to answer it later.
   procedure Keep_Reply (Saved : out CuBit.Handles.Reply; Kept : out Boolean);

   --  Answers a kept request; the saved reply is used up either way.
   procedure Answer (Saved : CuBit.Handles.Reply; Response : Message);

   --  Answers the current request at once.
   procedure Respond (To : Process_ID; Response : Message);

   --  Microseconds on a monotonic clock.
   function Now return Unsigned_64;

   --  Less than Micros microseconds have passed since Since (a Now value).
   function Within (Since, Micros : Unsigned_64) return Boolean;

   --  Persistent zero-copy block ring transport hooks (CuBit.Request_Channels
   --  producer-owned two-region layout).
   procedure Accept_Ring
     (Sender          : Process_ID;
      Data_Pages      : Unsigned_64;
      Client_Base     : out System.Address;
      Server_Base     : out System.Address;
      Arena_Bytes     : out Unsigned_64;
      Client_Mem_Word : out Unsigned_64;
      Server_Mem_Word : out Unsigned_64;
      Peer_Waker_Word : out Unsigned_64;
      Accepted        : out Boolean);

   procedure Reply_Ring_Open
     (To              : Process_ID;
      Server_Mem_Word : Unsigned_64;
      Arena_Bytes     : Unsigned_64;
      Sent            : out Boolean);

   procedure Close_Ring
     (Client_Mem_Word : Unsigned_64;
      Server_Mem_Word : Unsigned_64;
      Peer_Waker_Word : Unsigned_64);

   procedure Wake_Ring_Peer (Peer_Waker_Word : Unsigned_64);

   --  Returns False once the ring's client memory object has been revoked or
   --  its creator exited, allowing the driver to reclaim idle ring slots.
   function Ring_Peer_Alive (Client_Mem_Word : Unsigned_64) return Boolean;

   --  Type-enforced Dekker sleep permit: Wait_Activity_Until accepts only an
   --  Armed_Wait produced by Authorize_Wait from a SPARK-verified Wait_Guard
   --  satisfying Sleep_Allowed (every active ring armed, control checked).
   type Armed_Wait is limited private;

   procedure Authorize_Wait
     (Guard  : CuBit.Block_Ring_Layout.Wait_Guard;
      Permit : out Armed_Wait)
     with Pre => CuBit.Block_Ring_Layout.Sleep_Allowed (Guard);

   --  Blocks until Deadline, a service request, a bound ring notification, or
   --  a kernel notice. Consume_Events = True handles Stop via Exit_On_Stop
   --  (Wait_And_Serve); False leaves notices for Process_Events.Serve_Defaults.
   procedure Wait_Activity_Until
     (Permit         : Armed_Wait;
      Deadline       : Unsigned_64;
      Consume_Events : Boolean := False);

   procedure Relax;

private
   type Armed_Wait is limited record
      Authorized : Boolean := False;
   end record;
end CuBit.Block_Driver_Runtime;
