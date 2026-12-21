------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKTLSCrypto.HMAC384;

package body Login_Loan_Attestation with
   SPARK_Mode => On
is
   --  Canonical fixed-length message (136 bytes):
   --    [0..15]   "CB-LH-ATTEST-v1\0" (16 B domain separator)
   --    [16..23]  Helper_PID          (u64 LE)
   --    [24..31]  Owner_PID           (u64 LE)
   --    [32..39]  Channel_ID          (u64 LE)
   --    [40..47]  Deadline_Ms         (u64 LE)
   --    [48..49]  Port                (u16 LE)
   --    [50]      Peer_Len            (u8)
   --    [51..55]  0                   (5 B padding)
   --    [56..71]  Attest_Nonce        (16 B)
   --    [72..135] Peer                (64 B, zero-padded)
   Domain_Sep : constant String (1 .. 16) :=
     "CB-LH-ATTEST-v1" & Character'Val (0);

   procedure Put_U64_LE (Buf : in out Byte_Seq; Pos : N32; V : Unsigned_64)
   with Pre => Buf'First = 0 and then Buf'Last >= 7 and then Pos <= Buf'Last - 7
   is
   begin
      for I in 0 .. 7 loop
         Buf (Pos + N32 (I)) := Byte (Shift_Right (V, I * 8) and 16#FF#);
      end loop;
   end Put_U64_LE;

   function Constant_Time_Equal (A, B : Attest_MAC) return Boolean is
      Diff : Byte := 0;
   begin
      for I in A'Range loop
         pragma Loop_Invariant
           ((Diff = 0) = (for all K in A'First .. I - 1 => A (K) = B (K)));
         Diff := Diff or (A (I) xor B (I));
      end loop;
      return Diff = 0;
   end Constant_Time_Equal;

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
   is
      Msg : Byte_Seq (0 .. 135) := [others => 0];
      Dig : SPARKTLSCrypto.HMAC384.Digest_384;
   begin
      for I in Domain_Sep'Range loop
         Msg (N32 (I - 1)) := Byte (Character'Pos (Domain_Sep (I)));
      end loop;
      Put_U64_LE (Msg, 16, Helper_PID);
      Put_U64_LE (Msg, 24, Owner_PID);
      Put_U64_LE (Msg, 32, Channel_ID);
      Put_U64_LE (Msg, 40, Deadline_Ms);
      Msg (48) := Byte (Port and 16#FF#);
      Msg (49) := Byte (Shift_Right (Port, 8) and 16#FF#);
      Msg (50) := Byte (Peer'Length);
      for I in Nonce'Range loop
         Msg (56 + I) := Nonce (I);
      end loop;
      for I in 0 .. Peer'Length - 1 loop
         Msg (72 + N32 (I)) := Byte (Character'Pos (Peer (Peer'First + I)));
      end loop;

      SPARKTLSCrypto.HMAC384.HMAC_SHA_384 (Dig, Msg, Key);
      MAC := Attest_MAC (Dig);
   end Compute_Ticket_MAC;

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
   is
      Expected : Attest_MAC;
   begin
      Compute_Ticket_MAC
        (Key, Helper_PID, Owner_PID, Channel_ID, Port, Deadline_Ms, Nonce, Peer, Expected);
      return Constant_Time_Equal (Expected, Presented);
   end Verify_Ticket_MAC;

   procedure Consume_Nonce
     (T           : in out Replay_Table;
      Nonce       : in     Attest_Nonce;
      Deadline_Ms : in     Unsigned_64;
      Now_Ms      : in     Unsigned_64;
      Accepted    : out    Boolean)
   is
      Free_Idx : Natural := 0;
   begin
      Accepted := False;
      if Nonce_Is_Zero (Nonce) or else Now_Ms >= Deadline_Ms then
         return;
      end if;

      --  Evict expired entries, detect duplicates, and pick first free slot.
      for I in Replay_Index loop
         pragma Loop_Invariant
           (for all J in Replay_Index'First .. I - 1 =>
              not (T.Slots (J).Active
                   and then Now_Ms < T.Slots (J).Deadline_Ms
                   and then T.Slots (J).Nonce = Nonce));
         pragma Loop_Invariant
           (for all J in Replay_Index'First .. I - 1 =>
              not (T'Loop_Entry.Slots (J).Active
                   and then Now_Ms < T'Loop_Entry.Slots (J).Deadline_Ms
                   and then T'Loop_Entry.Slots (J).Nonce = Nonce));
         pragma Loop_Invariant
           (Free_Idx = 0 or else (Free_Idx in Replay_Index'First .. I - 1
                                  and then not T.Slots (Free_Idx).Active));

         if T.Slots (I).Active and then Now_Ms >= T.Slots (I).Deadline_Ms then
            T.Slots (I) := Empty_Slot;
         end if;

         if T.Slots (I).Active then
            if T.Slots (I).Nonce = Nonce then
               return;
            end if;
         elsif Free_Idx = 0 then
            Free_Idx := I;
         end if;
      end loop;

      if Free_Idx = 0 then
         return;
      end if;

      T.Slots (Free_Idx) :=
        (Active      => True,
         Deadline_Ms => Deadline_Ms,
         Nonce       => Nonce);
      Accepted := True;
   end Consume_Nonce;

end Login_Loan_Attestation;
