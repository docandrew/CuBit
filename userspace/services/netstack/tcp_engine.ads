------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  netstack's TCP engine: the proved units from userspace/net/src,
--  instantiated for its connection slots.
--
--  @description
--  C100K/C1M memory model:
--  - Both TX (Chunked_Send_Queue) and RX (Chunked_Receive_Queue) are backed
--    by shared heap-allocated Chunk_Pools (Shared_Pool for TX, Shared_RX_Pool
--    for RX). Idle established connections hold ZERO packet-buffer chunks in
--    either pool.
--  - Each active connection's TCP_Flow (~700 bytes, down from ~133 KiB — a
--    ~190x per-connection reduction) is allocated on demand from CuAlloc via
--    Allocate_Flow and returned via Free_Flow when the slot closes.
------------------------------------------------------------------------------
with Chunk_Pool;
with Chunked_Send_Queue;
with Chunked_Receive_Queue;
with TCP_Endpoint;
with TCP_Flow;
with TCP_Slots;

package TCP_Engine is
   Connections    : constant := TCP_Slots.MAX_TCP_CONNS;
   Chunk_Bytes    : constant := 4_096;
   Send_Chunks    : constant := 64;     --  256 KiB per-socket send window
   Pool_Chunks    : constant := 2_048;  --  8 MiB shared TX chunk pool
   RX_Max_Chunks  : constant := 32;     --  64 KiB per-socket recv window (32 * 2 KiB)
   RX_Pool_Chunks : constant := 1_024;  --  4 MiB shared RX chunk pool

   package Pool is new Chunk_Pool
     (Chunk_Count => Pool_Chunks, Chunk_Size => Chunk_Bytes,
      Owner_Count => Connections);
   package RX_Pool is new Chunk_Pool
     (Chunk_Count => RX_Pool_Chunks, Chunk_Size => Chunk_Bytes,
      Owner_Count => Connections);
   package Sends is new Chunked_Send_Queue (Chunks => Pool, Max_Chunks => Send_Chunks);
   package Receives is new Chunked_Receive_Queue
     (Chunks => RX_Pool, Max_Chunks => RX_Max_Chunks);
   package Endpoints is new TCP_Endpoint
     (Chunks => Pool, Sends => Sends, RX_Chunks => RX_Pool, Receives => Receives);
   package Flows is new TCP_Flow (Endpoints => Endpoints);

   type Flow_Access is access all Flows.Flow;
   for Flow_Access'Storage_Size use 0;
   type Flow_Array is array (TCP_Slots.Connection_Index) of Flow_Access;

   type Pool_Access is access all Pool.Pool;
   for Pool_Access'Storage_Size use 0;
   type RX_Pool_Access is access all RX_Pool.Pool;
   for RX_Pool_Access'Storage_Size use 0;

   Flow_Table     : Flow_Array := [others => null];
   Shared_Pool    : Pool_Access := null;
   Shared_RX_Pool : RX_Pool_Access := null;

   --  Allocate and initialize Shared_Pool (TX) and Shared_RX_Pool (RX) on heap.
   procedure Init_Pool (OK : out Boolean);

   --  Allocate a zeroed Flows.Flow on the heap for slot Index.
   procedure Allocate_Flow (Index : TCP_Slots.Connection_Index; OK : out Boolean);

   --  Release slot Index's heap-allocated Flows.Flow (if present).
   procedure Free_Flow (Index : TCP_Slots.Connection_Index);

   --  Exact byte size of one active connection's TCP_Flow record.
   function Flow_Size_Bytes return Natural;

   --  A slot's owner identity in both chunk pools.
   function Owner (Index : TCP_Slots.Connection_Index) return Pool.Owner_Id is
     (Index + 1);
   function RX_Owner (Index : TCP_Slots.Connection_Index) return RX_Pool.Owner_Id is
     (Index + 1);
end TCP_Engine;
