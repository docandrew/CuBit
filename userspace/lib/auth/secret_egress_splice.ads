------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK transport-agnostic secret egress authorization, wire codec, and
--  protocol-safe credential splicing engine (SEC-029.2).
--
--  @description
--  Executes inside authorized egress sink services (starting with tls.svc)
--  when receiving Write_Delegated_Secret_Operation over a kernel-badged
--  Secret_Egress_Tag endpoint from secrets.svc. Proves at GNATprove level >= 2:
--    1. Unconditional one-shot Auth_Splice_Used burn on any owned established
--       channel (even if peer, port, pre-auth limit, or framing fails).
--    2. Exact channel ownership, established state, lowercase peer, port, and
--       pre-auth Bytes_Tx <= 512 enforcement.
--    3. Protocol-injection safety: CR/LF/NUL-free prefix & secret, CR/LF-only
--       suffix, Quoted escaping of '\' and '"', and RFC 4648 Base64 encoding
--       (allowing NUL strictly inside inner_prefix for SMTP AUTH PLAIN).
--    4. Zero-on-failure output scrubbing.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Secret_Egress_Protocol;

package Secret_Egress_Splice with
   SPARK_Mode => On
is
   package SEP renames CuBit.Secret_Egress_Protocol;
   use type SEP.Framing_Mode;
   use type SEP.Egress_Error;

   type Byte_Array is array (Natural range <>) of Unsigned_8;

   subtype Peer_Buffer         is Byte_Array (0 .. SEP.Maximum_Peer_Bytes - 1);
   subtype Prefix_Buffer       is Byte_Array (0 .. SEP.Maximum_Prefix_Bytes - 1);
   subtype Inner_Prefix_Buffer is Byte_Array (0 .. SEP.Maximum_Inner_Prefix_Bytes - 1);
   subtype Secret_Buffer       is Byte_Array (0 .. SEP.Maximum_Secret_Bytes - 1);
   subtype Suffix_Buffer       is Byte_Array (0 .. SEP.Maximum_Suffix_Bytes - 1);
   subtype Splice_Buffer       is Byte_Array (0 .. SEP.Maximum_Spliced_Bytes - 1);
   subtype Wire_Buffer         is Byte_Array (0 .. SEP.Wire_Total_Bytes - 1);

   subtype Peer_Len_Type         is Natural range 0 .. SEP.Maximum_Peer_Bytes;
   subtype Prefix_Len_Type       is Natural range 0 .. SEP.Maximum_Prefix_Bytes;
   subtype Inner_Prefix_Len_Type is Natural range 0 .. SEP.Maximum_Inner_Prefix_Bytes;
   subtype Secret_Len_Type       is Natural range 0 .. SEP.Maximum_Secret_Bytes;
   subtype Suffix_Len_Type       is Natural range 0 .. SEP.Maximum_Suffix_Bytes;
   subtype Splice_Len_Type       is Natural range 0 .. SEP.Maximum_Spliced_Bytes;

   type Decoded_Packet is record
      Port             : Unsigned_16           := 0;
      Mode             : SEP.Framing_Mode      := SEP.Template_IMAP_Login;
      Peer             : Peer_Buffer           := [others => 0];
      Peer_Len         : Peer_Len_Type         := 0;
      Prefix           : Prefix_Buffer         := [others => 0];
      Prefix_Len       : Prefix_Len_Type       := 0;
      Inner_Prefix     : Inner_Prefix_Buffer   := [others => 0];
      Inner_Prefix_Len : Inner_Prefix_Len_Type := 0;
      Secret           : Secret_Buffer         := [others => 0];
      Secret_Len       : Secret_Len_Type       := 0;
      Suffix           : Suffix_Buffer         := [others => 0];
      Suffix_Len       : Suffix_Len_Type       := 0;
   end record;

   Empty_Packet : constant Decoded_Packet :=
     (Port             => 0,
      Mode             => SEP.Template_IMAP_Login,
      Peer             => [others => 0],
      Peer_Len         => 0,
      Prefix           => [others => 0],
      Prefix_Len       => 0,
      Inner_Prefix     => [others => 0],
      Inner_Prefix_Len => 0,
      Secret           => [others => 0],
      Secret_Len       => 0,
      Suffix           => [others => 0],
      Suffix_Len       => 0);

   ---------------------------------------------------------------------------
   --  Pure Validation Predicates
   ---------------------------------------------------------------------------
   function Is_Printable_ASCII (B : Unsigned_8) return Boolean is
     (B in 32 .. 126)
   with Global => null;

   function Is_Base64_Output_Byte (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('A') .. Character'Pos ('Z')
      or else B in Character'Pos ('a') .. Character'Pos ('z')
      or else B in Character'Pos ('0') .. Character'Pos ('9')
      or else B = Character'Pos ('+')
      or else B = Character'Pos ('/')
      or else B = Character'Pos ('='))
   with Global => null;

   function Valid_Peer_Bytes
     (Buf : Peer_Buffer;
      Len : Peer_Len_Type) return Boolean is
     (Len in 1 .. SEP.Maximum_Peer_Bytes
      and then (for all I in 0 .. Len - 1 => SEP.Valid_Peer_Byte (Buf (I))))
   with Global => null;

   function Peers_Match
     (A     : Peer_Buffer;
      A_Len : Peer_Len_Type;
      B     : Peer_Buffer;
      B_Len : Peer_Len_Type) return Boolean is
     (Valid_Peer_Bytes (A, A_Len)
      and then Valid_Peer_Bytes (B, B_Len)
      and then A_Len = B_Len
      and then (for all I in 0 .. A_Len - 1 => A (I) = B (I)))
   with Global => null;

   function Is_IMAP_Tag_Byte (B : Unsigned_8) return Boolean is
     (B in Character'Pos ('A') .. Character'Pos ('Z')
      or else B in Character'Pos ('a') .. Character'Pos ('z')
      or else B in Character'Pos ('0') .. Character'Pos ('9')
      or else B = Character'Pos ('.')
      or else B = Character'Pos ('_')
      or else B = Character'Pos ('-'))
   with Global => null;

   --  Wave 4: Strict template parameter validation (zero freeform prefixes!)
   function Valid_Prefix
     (Mode : SEP.Framing_Mode;
      Buf  : Prefix_Buffer;
      Len  : Prefix_Len_Type) return Boolean is
     (case Mode is
         when SEP.Template_IMAP_Login =>
            Len in 1 .. SEP.Maximum_IMAP_Tag_Bytes
            and then (for all I in 0 .. Len - 1 => Is_IMAP_Tag_Byte (Buf (I))),
         when SEP.Template_SMTP_Auth_Plain | SEP.Template_HTTP_Bearer | SEP.Template_HTTP_Basic =>
            Len = 0)
   with Global => null;

   function Valid_Inner_Prefix
     (Mode : SEP.Framing_Mode;
      Buf  : Inner_Prefix_Buffer;
      Len  : Inner_Prefix_Len_Type) return Boolean is
     (case Mode is
         when SEP.Template_IMAP_Login | SEP.Template_SMTP_Auth_Plain =>
            Len in 1 .. SEP.Maximum_Inner_Prefix_Bytes
            and then (for all I in 0 .. Len - 1 => Is_Printable_ASCII (Buf (I))),
         when SEP.Template_HTTP_Basic =>
            Len in 1 .. SEP.Maximum_Inner_Prefix_Bytes
            and then (for all I in 0 .. Len - 1 =>
                        Is_Printable_ASCII (Buf (I)) and then Buf (I) /= Character'Pos (':')),
         when SEP.Template_HTTP_Bearer =>
            Len = 0)
   with Global => null;

   function Valid_Secret
     (Buf : Secret_Buffer;
      Len : Secret_Len_Type) return Boolean is
     (Len in 1 .. SEP.Maximum_Secret_Bytes
      and then (for all I in 0 .. Len - 1 => Is_Printable_ASCII (Buf (I))))
   with Global => null;

   --  Suffix is strictly empty or exact CR/LF (0 .. 2 bytes; Authorize_And_Splice
   --  always emits canonical "\r\n").
   function Valid_Suffix
     (Buf : Suffix_Buffer;
      Len : Suffix_Len_Type) return Boolean is
     (Len = 0
      or else (Len = 2 and then Buf (0) = 13 and then Buf (1) = 10))
   with Global => null;

   function Packet_Well_Formed (P : Decoded_Packet) return Boolean is
     (P.Port /= 0
      and then Valid_Peer_Bytes (P.Peer, P.Peer_Len)
      and then Valid_Prefix (P.Mode, P.Prefix, P.Prefix_Len)
      and then Valid_Inner_Prefix (P.Mode, P.Inner_Prefix, P.Inner_Prefix_Len)
      and then Valid_Secret (P.Secret, P.Secret_Len)
      and then Valid_Suffix (P.Suffix, P.Suffix_Len))
   with Global => null;

   ---------------------------------------------------------------------------
   --  Fixed-Layout Wire Codec (secrets.svc -> egress sink service)
   ---------------------------------------------------------------------------
   procedure Encode_Wire
     (Pkt : in  Decoded_Packet;
      Buf : out Wire_Buffer)
   with Global => null,
        Pre    => Packet_Well_Formed (Pkt),
        Post   => (for all I in 11 .. 15 => Buf (I) = 0);

   procedure Decode_Wire
     (Buf : in  Wire_Buffer;
      Pkt : out Decoded_Packet;
      OK  : out Boolean)
   with Global => null,
        Post   =>
          (if OK then
             Packet_Well_Formed (Pkt)
           else
             Pkt = Empty_Packet);

   ---------------------------------------------------------------------------
   --  Core Authorization & Splicing Engine (Proved Functional Correctness)
   ---------------------------------------------------------------------------
   procedure Authorize_And_Splice
     (Chan_Owner       : in     Unsigned_64;
      Chan_Established : in     Boolean;
      Chan_Peer        : in     Peer_Buffer;
      Chan_Peer_Len    : in     Peer_Len_Type;
      Chan_Port        : in     Unsigned_16;
      Chan_Bytes_Tx    : in     Unsigned_64;
      Auth_Splice_Used : in out Boolean;
      Client_PID       : in     Unsigned_64;
      Pkt              : in     Decoded_Packet;
      Output           : out    Splice_Buffer;
      Out_Len          : out    Splice_Len_Type;
      Status           : out    SEP.Egress_Error;
      OK               : out    Boolean)
   with Global => null,
        Post   =>
          --  1. Unconditional one-shot burn on owned, established channels
          (if Auth_Splice_Used'Old then Auth_Splice_Used)
          and then
          (if Chan_Owner /= 0 and then Chan_Owner = Client_PID and then Chan_Established then
             Auth_Splice_Used)
          and then
          --  2. Non-owner cannot burn victim's channel
          (if Chan_Owner = 0 or else Chan_Owner /= Client_PID or else not Chan_Established then
             Auth_Splice_Used = Auth_Splice_Used'Old)
          and then
          --  3. Soundness of OK = True
          (if OK then
             Status = SEP.Err_None
             and then not Auth_Splice_Used'Old
             and then Auth_Splice_Used
             and then Chan_Owner /= 0
             and then Chan_Owner = Client_PID
             and then Chan_Established
             and then Chan_Port /= 0
             and then Chan_Port = Pkt.Port
             and then Chan_Bytes_Tx <= SEP.Maximum_Pre_Auth_Bytes
             and then Peers_Match (Chan_Peer, Chan_Peer_Len, Pkt.Peer, Pkt.Peer_Len)
             and then Packet_Well_Formed (Pkt)
             and then Out_Len in 4 .. SEP.Maximum_Spliced_Bytes
             and then Output (Out_Len - 2) = 13
             and then Output (Out_Len - 1) = 10
             and then (if Pkt.Mode = SEP.Template_IMAP_Login then
                         (for all I in 0 .. Pkt.Prefix_Len - 1 => Output (I) = Pkt.Prefix (I))
                         and then Output (Pkt.Prefix_Len) = Character'Pos (' ')
                         and then Output (Pkt.Prefix_Len + 1) = Character'Pos ('L')
                         and then Output (Pkt.Prefix_Len + 5) = Character'Pos ('N'))
             and then (if Pkt.Mode = SEP.Template_SMTP_Auth_Plain then
                         Output (0) = Character'Pos ('A')
                         and then Output (10) = Character'Pos (' ')
                         and then Out_Len = 11 + ((Pkt.Inner_Prefix_Len + Pkt.Secret_Len + 4) / 3) * 4 + 2
                         and then (for all I in 11 .. Out_Len - 3 => Is_Base64_Output_Byte (Output (I))))
             and then (if Pkt.Mode = SEP.Template_HTTP_Bearer then
                         Output (0) = Character'Pos ('A')
                         and then Out_Len = 22 + Pkt.Secret_Len + 2
                         and then (for all I in 0 .. Pkt.Secret_Len - 1 =>
                                     Output (22 + I) = Pkt.Secret (I)))
             and then (if Pkt.Mode = SEP.Template_HTTP_Basic then
                         Output (0) = Character'Pos ('A')
                         and then Out_Len = 21 + ((Pkt.Inner_Prefix_Len + Pkt.Secret_Len + 3) / 3) * 4 + 2
                         and then (for all I in 21 .. Out_Len - 3 => Is_Base64_Output_Byte (Output (I))))
           else
             --  4. Zero-on-failure invariant
             Out_Len = 0
             and then Status /= SEP.Err_None
             and then (for all I in Output'Range => Output (I) = 0));

   --  Helper to clear a Decoded_Packet in SPARK (callers on native CuBit also
   --  apply CuBit.Secure_Zero + -fstrub=all for physical stack/register scrub).
   procedure Clear_Packet (Pkt : out Decoded_Packet)
   with Global => null,
        Post   => Pkt = Empty_Packet;

end Secret_Egress_Splice;
