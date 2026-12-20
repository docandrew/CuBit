------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Transport-agnostic push-only capability wire protocol for brokered secret
--  egress (SEC-029.2).
--
--  @description
--  procmgr grants secrets.svc a one-way Secret_Egress_Tag endpoint to each
--  authorized egress sink service (starting with tls.svc, role 23). Sink
--  services hold ZERO capability back to secrets.svc. When a client holding
--  Right_Delegate_Egress asks secrets.svc to authenticate an established
--  channel, secrets.svc validates identity, scopes, and pinned Egress_Targets,
--  then pushes Write_Delegated_Secret_Operation directly to the sink service
--  using this wire layout. Plaintext credentials never enter the client app.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;

package CuBit.Secret_Egress_Protocol with
   Pure,
   SPARK_Mode => On
is
   --  Kernel-badged authorityTag placed by procmgr on secrets.svc's one-way
   --  push endpoints to egress sink services ("SEGR").
   Secret_Egress_Tag : constant Unsigned_64 := 16#5345_4752#;

   --  IPC operation label sent by secrets.svc -> sink service:
   --    words (0) = Channel_ID
   --    words (1) = Client_PID (must match channel owner)
   --    words (2) = Wire_Total_Bytes
   --    words (3) = 0
   --  Lent 4 KiB memory object (Writable => True so sink immediately scrubs
   --  the shared page after single-copy ingest) holds the fixed layout below.
   Write_Delegated_Secret_Operation : constant Unsigned_32 := 16#0D40#;

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   --  SEC-029.6 Wave 4: Strict structured protocol-typed egress templates
   --  (zero freeform protocol prefixes; Secret_Egress_Splice generates every
   --  RFC verb/header and line ending inside proved SPARK):
   --    Template_IMAP_Login      : Prefix=Tag([A-Za-z0-9._-]{1..16}), Inner_Prefix=User
   --                               -> <Tag> LOGIN "<Esc(User)>" "<Esc(Secret)>"\r\n
   --    Template_SMTP_Auth_Plain : Prefix="", Inner_Prefix=User
   --                               -> AUTH PLAIN <Base64(\0<User>\0<Secret>)>\r\n
   --    Template_HTTP_Bearer     : Prefix="", Inner_Prefix=""
   --                               -> Authorization: Bearer <Secret>\r\n
   --    Template_HTTP_Basic      : Prefix="", Inner_Prefix=User(no ':')
   --                               -> Authorization: Basic <Base64(<User>:<Secret>)>\r\n
   type Framing_Mode is
     (Template_IMAP_Login,
      Template_SMTP_Auth_Plain,
      Template_HTTP_Bearer,
      Template_HTTP_Basic);
   for Framing_Mode use
     (Template_IMAP_Login      => 0,
      Template_SMTP_Auth_Plain => 1,
      Template_HTTP_Bearer     => 2,
      Template_HTTP_Basic      => 3);

   type Egress_Error is
     (Err_None,
      Err_Unauthorized,
      Err_Malformed,
      Err_Unknown_Channel,
      Err_Wrong_Owner,
      Err_Not_Established,
      Err_Already_Used,
      Err_Peer_Mismatch,
      Err_Port_Mismatch,
      Err_Pre_Auth_Exceeded,
      Err_Bad_Framing,
      Err_Write_Failed);
   for Egress_Error use
     (Err_None              => 0,
      Err_Unauthorized      => 1,
      Err_Malformed         => 2,
      Err_Unknown_Channel   => 3,
      Err_Wrong_Owner       => 4,
      Err_Not_Established   => 5,
      Err_Already_Used      => 6,
      Err_Peer_Mismatch     => 7,
      Err_Port_Mismatch     => 8,
      Err_Pre_Auth_Exceeded => 9,
      Err_Bad_Framing       => 10,
      Err_Write_Failed      => 11);

   Maximum_Peer_Bytes         : constant := 64;
   Maximum_IMAP_Tag_Bytes     : constant := 16;
   Maximum_Prefix_Bytes       : constant := 256;
   Maximum_Inner_Prefix_Bytes : constant := 128;
   Maximum_Secret_Bytes       : constant := 256;
   Maximum_Suffix_Bytes       : constant := 8;
   Maximum_Spliced_Bytes      : constant := 1_024;
   Maximum_Pre_Auth_Bytes     : constant := 512;
   Egress_Loan_Bytes          : constant := 4_096;

   --  Fixed-offset wire layout inside the 4 KiB lent page:
   --    [0..1]     Port             (u16 LE, 1..65535)
   --    [2]        Mode             (u8, 0..2)
   --    [3]        Peer_Len         (u8, 1..64)
   --    [4..5]     Prefix_Len       (u16 LE, 0..256)
   --    [6..7]     Inner_Prefix_Len (u16 LE, 0..128)
   --    [8..9]     Secret_Len       (u16 LE, 1..256)
   --    [10]       Suffix_Len       (u8, 0..8)
   --    [11..15]   Reserved         (must be 0)
   --    [16..79]   Peer             (64 bytes, lowercase ASCII)
   --    [80..335]  Prefix           (256 bytes)
   --    [336..463] Inner_Prefix     (128 bytes; NUL allowed only for Mode_Base64)
   --    [464..719] Secret           (256 bytes, printable ASCII)
   --    [720..727] Suffix           (8 bytes, CR/LF only)
   Off_Header       : constant := 0;
   Off_Peer         : constant := 16;
   Off_Prefix       : constant := 80;
   Off_Inner_Prefix : constant := 336;
   Off_Secret       : constant := 464;
   Off_Suffix       : constant := 720;
   Wire_Total_Bytes : constant := 728;

   function Valid_Mode_Byte (Raw : Unsigned_8) return Boolean is
     (Raw <= 3)
   with Global => null;

   function To_Framing_Mode (Raw : Unsigned_8) return Framing_Mode is
     (case Raw is
         when 0      => Template_IMAP_Login,
         when 1      => Template_SMTP_Auth_Plain,
         when 2      => Template_HTTP_Bearer,
         when others => Template_HTTP_Basic)
   with Global => null,
        Pre    => Valid_Mode_Byte (Raw);

   function Valid_Peer_Byte (B : Unsigned_8) return Boolean is
     ((B >= Character'Pos ('a') and then B <= Character'Pos ('z'))
      or else (B >= Character'Pos ('0') and then B <= Character'Pos ('9'))
      or else B = Character'Pos ('.')
      or else B = Character'Pos ('-')
      or else B = Character'Pos (':'))
   with Global => null;
end CuBit.Secret_Egress_Protocol;
