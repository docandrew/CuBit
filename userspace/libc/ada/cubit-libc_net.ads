------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  The libc's TCP sockets over netstack (docs/servo-port.md,
--  docs/netstack-redesign.md, docs/c-removal.md).
--
--  A socket is a netstack channel reached through one of the program's
--  network endpoints, which exist only for the scopes its manifest requested
--  and the launch approved. On first use the libc asks netstack what each
--  endpoint's scope allows (OP_NET_SCOPE) and routes each connection or
--  listener to one that permits it (CuBit.Libc_Net_Addresses); netstack
--  checks again. Nothing here adds authority.
--
--  Names: getaddrinfo asks netstack (RESOLVE, through the control queue)
--  in a scope that may name hosts, and gets real addresses. netstack binds
--  each to the name, so a connect to it, from any process whose scope
--  covers the name, is allowed even when the scope's prefix is narrower.
--
--  Each socket's channel is a buffer of a channel arena lent to netstack
--  once: a header page, a send ring and a receive ring (Net_Channel_Layout),
--  moved through with the proved CuBit.Channel_Rings. OPEN and SHUT go
--  through a control queue per endpoint (the proved Submission_Queues
--  client over CuBit.Net_Control_Queues). IPC is needed only to wake an
--  idle side: a KICK when netstack asked for one, and one WAIT at a time,
--  which netstack completes when a socket a thread waits on is ready.
--  Listeners keep sockets offered for arriving connections (datagram
--  records, CuBit.Datagram_Rings).
--
--  Datagram sockets (SOCK_DGRAM, NET-002) use the same objects: a
--  connected UDP channel ("@net:udp:<host>:<port>", a Connect_UDP scope)
--  whose rings carry datagram records (CuBit.Datagram_Rings), copied in
--  place to and from the program's vectors; batches (sendmmsg, recvmmsg)
--  cost one index move and at most one KICK. netstack counts every
--  datagram it drops (SO_RXQ_OVFL, <cubit/net.h>).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Interfaces.C;
with System;

package CuBit.Libc_Net is

   subtype int is Interfaces.C.int;
   subtype long is Interfaces.C.long;
   subtype size_t is Interfaces.C.size_t;
   subtype unsigned is Interfaces.C.unsigned;
   subtype unsigned_long is Interfaces.C.unsigned_long;

   --  Kind: SOCK_STREAM or SOCK_DGRAM; Family: AF_INET or AF_INET6 (the
   --  form a datagram socket answers addresses in).
   function Socket_New (Kind, Family : int) return System.Address
   with Export, Convention => C, External_Name => "__cubit_socket_new";
   procedure Socket_Retain (Socket : System.Address)
   with Export, Convention => C, External_Name => "__cubit_socket_retain";
   procedure Socket_Close (Socket : System.Address)
   with Export, Convention => C, External_Name => "__cubit_socket_close";
   function Socket_Connect (Socket, Address : System.Address; Length : unsigned;
                         Nonblocking : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_connect";
   function Socket_Read (Socket, Buffer : System.Address; Count : size_t;
                      Nonblocking : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_read";
   function Socket_Write (Socket, Vectors : System.Address; Count : int;
                       Nonblocking : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_write";
   function Socket_Poll (Socket : System.Address; Events : Integer_16) return Integer_16
   with Export, Convention => C, External_Name => "__cubit_socket_poll";
   function Socket_Mask (Socket : System.Address) return Unsigned_64
   with Export, Convention => C, External_Name => "__cubit_socket_mask";
   function Socket_Bind (Socket, Address : System.Address; Length : unsigned) return long
   with Export, Convention => C, External_Name => "__cubit_socket_bind";
   function Socket_Listen (Socket : System.Address; Backlog : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_listen";
   function Socket_Accept (Listener, Result, Address, Length : System.Address;
                        Nonblocking : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_accept";
   function Socket_Local (Socket, Address, Length : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_socket_local";
   function Socket_So_Error (Socket : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_socket_so_error";
   function Socket_Peer (Socket, Address, Length : System.Address) return long
   with Export, Convention => C, External_Name => "__cubit_socket_peer";
   function Socket_Shutdown (Socket : System.Address; How : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_shutdown";

   --  Datagram sockets (NET-002): sendmmsg and recvmmsg over struct
   --  mmsghdr (sendmsg, recvmsg, send, recv, sendto, recvfrom are one of
   --  them); a batch moves its ring's index once and wakes netstack at most
   --  once. They return the count of messages, or -errno.
   function Socket_Send_Messages
     (Socket, Messages : System.Address; Count : unsigned; Flags : int;
      Nonblocking : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_sendmmsg";
   function Socket_Receive_Messages
     (Socket, Messages : System.Address; Count : unsigned; Flags : int;
      Nonblocking : int) return long
   with Export, Convention => C, External_Name => "__cubit_socket_recvmmsg";
   --  SOCK_STREAM or SOCK_DGRAM.
   function Socket_Kind_Of (Socket : System.Address) return int
   with Export, Convention => C, External_Name => "__cubit_socket_kind";
   --  SO_RXQ_OVFL: recvmsg reports the drop count in a control message.
   procedure Socket_Report_Drops (Socket : System.Address; On : int)
   with Export, Convention => C, External_Name => "__cubit_socket_report_drops";
   function Socket_Reports_Drops (Socket : System.Address) return int
   with Export, Convention => C, External_Name => "__cubit_socket_reports_drops";
   --  <cubit/net.h>'s cubit_socket_counters.
   function Socket_Counters_Of (Fd : int; Counters : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_socket_counters";

   --  Block until netstack reports a socket in Mask (or finishes an OPEN),
   --  the readiness futex moves on from Sequence, or the deadline (kernel
   --  milliseconds; all ones: none) passes.
   procedure Net_Wait (Sequence : int; Deadline : unsigned_long; Mask : Unsigned_64)
   with Export, Convention => C, External_Name => "__cubit_net_wait";
   --  A local event while a thread blocks for netstack: end its WAIT.
   procedure Net_Interrupt
   with Export, Convention => C, External_Name => "__cubit_net_interrupt";

   --  Mint a badged waker handle (badge 4) on the process's poll notification
   --  so channel-backed descriptors wake Net_Wait / poll(2) directly.
   function Mint_Poll_Waker return Unsigned_64
   with Export, Convention => C, External_Name => "__cubit_mint_poll_waker";

   --  musl's getaddrinfo lookup (replaces src/network/lookup_name.c):
   --  numeric addresses and "localhost" are literal; any other name is
   --  resolved by netstack (RESOLVE), A records for now.
   function Lookup_Name (Results, Canonical, Name : System.Address;
                         Family, Flags : int) return int
   with Export, Convention => C, External_Name => "__lookup_name";

end CuBit.Libc_Net;
