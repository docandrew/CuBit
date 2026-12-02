------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Message channels between processes for C, C++ and Rust programs
--  (<cubit/channels.h>, WEB-006): a byte duplex over two memory grants, the
--  meeting that sets one up through a broker, shared memory to a channel's
--  peer, and launching a program with its launch channel.
--
--  @description
--  An end owns one half: a header page and a byte ring (CuBit.Channel_Rings,
--  proved), which it alone writes and grants read-only to the peer. The
--  header holds the end's produced index, how far it consumed the peer's
--  ring, a sequence word (changed on every move, the futex word the peer
--  sleeps on) and whether the end sleeps (so the peer wakes it only then).
--  Ends in one process share private memory and private futex words.
--
--  Meeting (CuBit.Launcher_Endpoints): two participants of a ticket call
--  their broker, the launcher of one or both, which this libc's dispatcher
--  answers (Serve). MEET pairs them, giving each the other's identity and,
--  between siblings, a read-only copy of the other's offerable self
--  endpoint (the authority to grant it memory: the grantee is named by an
--  endpoint with Read); GIVE swaps the references of the halves each then
--  granted the other. Both are held (saved replies) until the other side
--  arrives, and answered at once then; the broker never maps a half.
--  When the broker is itself a participant, it takes part from its
--  dispatcher, which grants its half to the other through its current
--  reply authority. A child's launch channel is the ticket (Launch_Key,
--  the child's identity): a child can meet only its own.
--
--  Not provided: a channel to a process outside the one-broker topology
--  (an importer whose launcher is not the ticket's broker gets NOT_HERE),
--  moving a used end to another process, and forwarding a mapping on.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Interfaces.C;
with System;

package CuBit.Libc_Channels is

   subtype int is Interfaces.C.int;
   subtype long is Interfaces.C.long;
   subtype size_t is Interfaces.C.size_t;

   function Now return Unsigned_64
   with Export, Convention => C, External_Name => "cubit_channel_now";

   function Open (Local, Remote : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_open";
   function Open_Poll (Local, Remote : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_open_poll";
   function Pair (First, Second : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_pair";
   function Attach (Remote : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_attach";
   function Export_End (Remote, Via, Ticket : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_export";
   function Introduce (First, Second : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_introduce";
   function Import_End (Ticket, Into : System.Address; Deadline : Unsigned_64) return int
   with Export, Convention => C, External_Name => "cubit_channel_import";
   function Import_Poll (Ticket, Into : System.Address; Deadline : Unsigned_64) return int
   with Export, Convention => C, External_Name => "cubit_channel_import_poll";
   procedure Arm_Wait (Item : System.Address; Events : Interfaces.C.unsigned)
   with Export, Convention => C, External_Name => "cubit_channel_arm_wait";

   function Send (Item, Data : System.Address; Length : size_t) return long
   with Export, Convention => C, External_Name => "cubit_channel_send";
   function Receive (Item, Data : System.Address; Maximum : size_t) return long
   with Export, Convention => C, External_Name => "cubit_channel_receive";
   function Readable (Item : System.Address) return long
   with Export, Convention => C, External_Name => "cubit_channel_readable";
   function Writable (Item : System.Address) return long
   with Export, Convention => C, External_Name => "cubit_channel_writable";
   function Wait (Item : System.Address; Events : Interfaces.C.unsigned; Deadline : Unsigned_64)
     return int
   with Export, Convention => C, External_Name => "cubit_channel_wait";
   procedure Interrupt (Item : System.Address)
   with Export, Convention => C, External_Name => "cubit_channel_interrupt";
   function Peer (Item : System.Address) return Unsigned_64
   with Export, Convention => C, External_Name => "cubit_channel_peer";
   procedure Close (Item : System.Address)
   with Export, Convention => C, External_Name => "cubit_channel_close";

   function Share (Item, Address : System.Address; Pages : size_t; Writable : int;
                   Grant : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_share";
   function Share_Forwardable (Item, Address : System.Address; Pages : size_t; Writable : int;
                               Grant : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_share_forwardable";
   function Derive (Item : System.Address; Received : Unsigned_64; Pages : size_t;
                    Writable : int; Child : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_derive";
   function Map (Item : System.Address; Grant : Unsigned_64; Pages : size_t; Writable : int;
                 Address : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_channel_map";
   function Unmap (Grant : Unsigned_64) return int
   with Export, Convention => C, External_Name => "cubit_channel_unmap";
   function Unshare (Grant : Unsigned_64) return int
   with Export, Convention => C, External_Name => "cubit_channel_unshare";

   function Launch
     (Program, Arguments, Places : System.Address; Places_Length : size_t;
      Parameters : System.Address; Parameters_Length : size_t;
      Child, Channel : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_launch";
   function Launcher (Into : System.Address; Deadline : Unsigned_64) return int
   with Export, Convention => C, External_Name => "cubit_channel_launcher";

   function Child_PID (Child : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_child_pid";
   function Child_Wait (Child : System.Address; Deadline : Unsigned_64; Code : System.Address)
     return int
   with Export, Convention => C, External_Name => "cubit_child_wait";
   function Child_Request_Stop (Child : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_child_request_stop";
   function Child_Kill (Child : System.Address) return int
   with Export, Convention => C, External_Name => "cubit_child_kill";

   --  The libc dispatcher's hook (CuBit.Libc_Descriptors): 1 when Message,
   --  a request from From (an identity word) with received Transfer_List
   --  at Transfer, was a meeting operation and has been answered or held;
   --  0 when it is not this unit's.
   function Serve (From : Unsigned_64; Message, Transfer : System.Address) return int
   with Export, Convention => C, External_Name => "__cubit_channels_serve";

end CuBit.Libc_Channels;
