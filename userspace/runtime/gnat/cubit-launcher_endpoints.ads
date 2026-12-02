------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  The launcher endpoint (WEB-006): a launched program's way to the
--  program that launched it, and the channel meeting/service operations
--  on IPC revision 2 (CAP_MEMORY, CAP_NOTIFICATION, CAP_ENDPOINT).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
package CuBit.Launcher_Endpoints with Pure, SPARK_Mode is
   --  The catalog's role (userspace/ccl/catalogs/native-runtime-services.ccl).
   Service_Role : constant := 52;
   --  procmgr's badge on the copy: ASCII "LAUNCHER".
   Tag : constant Unsigned_64 := 16#4C41_554E_4348_4552#;

   --  Launcher broker operations (sent through Tag on Self_Recv).
   --  Meet_Operation: words (Hi, Lo); carries [Half_Mem (RO), Waker, Service_Send].
   --    Replies words (0) = Peer_Identity carrying Peer's [Half_Mem, Waker, Service_Send].
   Meet_Operation   : constant Unsigned_32 := 16#0E02#;
   Meet_Words       : constant := 2;

   --  Offer_Operation: words (Hi, Lo, Local_Token); carries [Half_Mem (RO), Waker, Service_Send].
   --    Child exports a channel via its launcher: launcher stores the waiting
   --    side and replies OK immediately; when the peer arrives, launcher calls
   --    Finish_Meet_Operation on Child's Service_Send.
   Offer_Operation  : constant Unsigned_32 := 16#0E03#;
   Offer_Words      : constant := 3;

   --  Cancel_Operation: words (Hi, Lo): caller's side gives up.
   Cancel_Operation : constant Unsigned_32 := 16#0E04#;
   Cancel_Words     : constant := 2;

   --  Introduce_Operation: words () -> replies words (0 .. 2) = (Broker, Key_Hi, Key_Lo).
   --    A child without launch capability asks its launcher to broker a pair of tickets
   --    so its threads, launcher, and siblings can meet through the launcher.
   Introduce_Operation : constant Unsigned_32 := 16#0E05#;
   Introduce_Words     : constant := 0;

   --  Peer service endpoint operations (on each process's created Service_EP).
   --  Finish_Meet_Operation: words (Local_Token, Peer_Identity); carries
   --    [Peer_Half_Mem, Peer_Waker, Peer_Service_Send].
   Finish_Meet_Operation : constant Unsigned_32 := 16#0E10#;
   Finish_Meet_Words     : constant := 2;

   --  Deposit_Mem_Operation: words (Grant_Id, Pages, Access_Flags, Object_Key);
   --    carries 1 CAP_MEMORY handle for cubit_channel_map / cubit_channel_derive.
   Deposit_Mem_Operation : constant Unsigned_32 := 16#0E11#;
   Deposit_Mem_Words     : constant := 4;

   --  A child's launch channel: Hi = Launch_Key (the child holds side 1,
   --  the launcher side 0), Lo = the child's identity. The launcher substitutes
   --  the sender's own identity, so a child meets only its own launch channel.
   Launch_Key : constant Unsigned_64 := 16#4C41_554E_4348_0000#;   --  "LAUNCH"
   Side_Bit   : constant Unsigned_64 := 1;

   --  Refusals: REPLY_ERR, words (0) =
   type Refusal is (Malformed, Not_Introducible, Cancelled, Capacity, Grant_Failed);
   for Refusal use
     (Malformed => 1, Not_Introducible => 2, Cancelled => 3, Capacity => 4, Grant_Failed => 5);
end CuBit.Launcher_Endpoints;
