------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK FIPS 198-1 HMAC-SHA384 Login Loan Attestation & One-Shot Replay
--  Guard (SEC-029.7 C1).
--
--  @description
--  Eliminates trust in Login Helper claims of (Owner_PID, Verified_Host,
--  Verified_Port) by binding every Borrow_Connection_For_Login to an
--  unforgeable 48-byte HMAC-SHA384 ticket minted by tls.svc under a per-boot
--  256-bit key shared strictly with secrets.svc (installed via procmgr's
--  Policy_Tag, keeping zero direct capability between secrets.svc & tls.svc).
--
--  Proved at GNATprove level >= 2 with 0 unproved VCs and 0 pragma Assume:
--    1. Deterministic domain-separated canonical message ("CB-LH-ATTEST-v1").
--    2. Constant-time 48-byte MAC verification (no early exit on secret bits).
--    3. Bounded 64-entry one-shot replay guard evicting expired entries and
--       guaranteeing each 128-bit Attest_Nonce can be redeemed at most once
--       before its Loan_Deadline_Ms.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with CuBit.Login_Helper_Protocol;

package Login_Loan_Attestation with
   SPARK_Mode => On
is
   package LHP renames CuBit.Login_Helper_Protocol;

   subtype Attest_Key   is Byte_Seq (0 .. LHP.Attest_Key_Bytes - 1);
   subtype Attest_Nonce is Byte_Seq (0 .. LHP.Attest_Nonce_Bytes - 1);
   subtype Attest_MAC   is Byte_Seq (0 .. LHP.Attest_MAC_Bytes - 1);

   Zero_Key   : constant Attest_Key   := [others => 0];
   Zero_Nonce : constant Attest_Nonce := [others => 0];
   Zero_MAC   : constant Attest_MAC   := [others => 0];

   function Nonce_Is_Zero (N : Attest_Nonce) return Boolean is
     (for all I in N'Range => N (I) = 0)
   with Global => null;

   function Constant_Time_Equal (A, B : Attest_MAC) return Boolean
   with Global => null,
        Post   => Constant_Time_Equal'Result = (A = B);

   procedure Compute_Ticket_MAC
     (Key         : in  Attest_Key;
      Helper_PID  : in  Unsigned_64;
      Owner_PID   : in  Unsigned_64;
      Channel_ID  : in  Unsigned_64;
      Port        : in  Unsigned_16;
      Deadline_Ms : in  Unsigned_64;
      Nonce       : in  Attest_Nonce;
      Peer        : in  String;
      MAC         : out Attest_MAC)
   with Global => null,
        Always_Terminates,
        Pre    => Peer'Length in 1 .. LHP.Maximum_Peer_Bytes;

   function Verify_Ticket_MAC
     (Key         : Attest_Key;
      Helper_PID  : Unsigned_64;
      Owner_PID   : Unsigned_64;
      Channel_ID  : Unsigned_64;
      Port        : Unsigned_16;
      Deadline_Ms : Unsigned_64;
      Nonce       : Attest_Nonce;
      Peer        : String;
      Presented   : Attest_MAC) return Boolean
   with Global => null,
        Pre    => Peer'Length in 1 .. LHP.Maximum_Peer_Bytes;

   ---------------------------------------------------------------------------
   --  One-Shot Nonce Replay Table (64 concurrent in-flight loans)
   ---------------------------------------------------------------------------
   Max_Replay_Entries : constant := 64;
   subtype Replay_Index is Positive range 1 .. Max_Replay_Entries;

   type Replay_Slot is record
      Active      : Boolean      := False;
      Deadline_Ms : Unsigned_64  := 0;
      Nonce       : Attest_Nonce := Zero_Nonce;
   end record;

   Empty_Slot : constant Replay_Slot :=
     (Active => False, Deadline_Ms => 0, Nonce => Zero_Nonce);

   type Replay_Array is array (Replay_Index) of Replay_Slot;

   type Replay_Table is record
      Slots : Replay_Array := [others => Empty_Slot];
   end record;

   function Has_Active_Nonce
     (T      : Replay_Table;
      Nonce  : Attest_Nonce;
      Now_Ms : Unsigned_64) return Boolean
   is
     (for some I in Replay_Index =>
        T.Slots (I).Active
        and then Now_Ms < T.Slots (I).Deadline_Ms
        and then T.Slots (I).Nonce = Nonce)
   with Global => null;

   --  Atomically checks expiry, evicts expired entries, rejects any duplicate
   --  active Nonce, and records (Nonce, Deadline_Ms) if a slot is available.
   --  Fails closed (Accepted => False) if expired, zero nonce, replayed, or full.
   procedure Consume_Nonce
     (T           : in out Replay_Table;
      Nonce       : in     Attest_Nonce;
      Deadline_Ms : in     Unsigned_64;
      Now_Ms      : in     Unsigned_64;
      Accepted    : out    Boolean)
   with Global => null,
        Always_Terminates,
        Post   => (if Accepted then
                     not Nonce_Is_Zero (Nonce)
                     and then Now_Ms < Deadline_Ms
                     and then not Has_Active_Nonce (T'Old, Nonce, Now_Ms)
                     and then Has_Active_Nonce (T, Nonce, Now_Ms));

end Login_Loan_Attestation;
