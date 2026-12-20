------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  COMP-001 interface wire protocol for com.cubit-os.secrets.enroll@1
--  (SEC-029.3 Trusted Secret Enrollment Sheet).
--
--  @description
--  Client apps (such as mail.app, holding ZERO may_launch and ZERO Read right
--  on their account secrets) bind com.cubit-os.secrets.enroll@1 via
--  CuBit.Interface_Client.Bind and send Enroll_Request_Operation to
--  secrets.app. secrets.app verifies the caller's signed package identity via
--  procmgr/secrets.svc, shows the compositor-verified "Trusted Vault"
--  Enrollment Sheet, stores the credential directly into secrets.svc with
--  pinned egress targets, wipes its input buffer, and returns Reply_Enrolled
--  with ZERO secret bytes ever touching the client app.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;

package CuBit.Secrets_Enroll_Protocol with
   Pure,
   SPARK_Mode => On
is
   Contract_Name : constant String := "com.cubit-os.secrets.enroll@1";

   --  words (0) = Secret_Name_Len (1..64)
   --  words (1) = Target_Count (0..4)
   --  words (2) = Suggested_Tier (1 = Tier_Domain, 2 = Tier_Vault)
   --  words (3) = 0
   --  Read-only 4 KiB loan layout:
   --    [0..63]      secret_name (ASCII)
   --    [64..127]    purpose_label (ASCII, human-readable context)
   --    [128]        purpose_len (0..64)
   --    [129..135]   reserved (0)
   --    [136 + i*72] 0..4 pinned Egress_Targets:
   --                 [role: u32 LE][port: u16 LE][peer_len: u8][0][peer: 64B]
   Enroll_Request_Operation : constant Unsigned_32 := 16#0E10#;

   Reply_Enrolled  : constant Unsigned_32 := 16#F000#;
   Reply_Error     : constant Unsigned_32 := 16#F001#;
   Reply_Cancelled : constant Unsigned_32 := 16#F002#;

   Off_Name        : constant := 0;
   Off_Purpose     : constant := 64;
   Off_Purpose_Len : constant := 128;
   Off_Targets     : constant := 136;
   Target_Stride   : constant := 72;
end CuBit.Secrets_Enroll_Protocol;
