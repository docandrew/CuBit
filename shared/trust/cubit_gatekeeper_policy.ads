------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK policy & reverse-DNS publisher URL deriver for the Desktop
--  Untrusted-App Gatekeeper (TRUST-001.4) and `ccl-sign publish-init`
--  (TRUST-001.5).
--
--  @description
--  Formally proves the graduated admission rules when procmgr refuses an app
--  on SIGN-001 signature verification:
--    1. Tampered or Revoked binaries -> Hard_Block (zero override, no sandbox).
--    2. Valid signature from an unknown signer -> allows isolated one-time
--       sandbox run (pinned to payload digest), single-app scoped trust
--       (exact identity, Application_Authority ceiling ONLY), or HTTPS
--       .well-known/cubit-ca.ccl publisher lookup derived from reverse-DNS
--       (strictly blocking reserved OS namespaces like com.cubit-os,
--       wildcards, path traversal, and raw IP literals).
--    3. Unsigned binary -> isolated one-time sandbox ONLY if machine policy
--       permits it; never allows persistent app or publisher trust.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit_Gatekeeper_Policy with SPARK_Mode => On, Pure is

   Max_URL_Length : constant := 160;
   subtype URL_Length is Natural range 0 .. Max_URL_Length;

   type Verification_Failure is
     (Fail_Tampered,         --  Payload hash mismatch or invalid signature
      Fail_Revoked,          --  Program, leaf cert, or CA is revoked
      Fail_Malformed,        --  Corrupt SIGN-001 envelope
      Fail_Unknown_Signer,   --  Valid signature & intact payload, signer not in trust list
      Fail_Unsigned);        --  No signature envelope at all

   type Approved_Ceiling is
     (Ceiling_None,
      Ceiling_Application_Only);

   type Gatekeeper_Options is record
      Hard_Block             : Boolean          := True;
      Allow_Run_Sandboxed    : Boolean          := False;
      Allow_Trust_This_App   : Boolean          := False;
      Allow_Lookup_Publisher : Boolean          := False;
      Max_Grant_Ceiling      : Approved_Ceiling := Ceiling_None;
   end record;

   --  Reserved system namespaces that third-party publisher lookup or
   --  single-app approval can NEVER claim.
   function Is_Reserved_OS_Namespace (Identity : String) return Boolean;

   --  Validate a reverse-DNS namespace or app identity ("com.acme" or
   --  "com.acme.notes") and derive the canonical HTTPS well-known publisher CA
   --  URL ("https://acme.com/.well-known/cubit-ca.ccl").
   --  Refuses reserved OS namespaces, wildcards, uppercase/control chars,
   --  leading/trailing/double dots, fewer than 2 labels, or all-digit TLDs.
   procedure Derive_Publisher_URL
     (Identity : String;
      URL      : out String;
      URL_Len  : out URL_Length;
      Valid    : out Boolean)
   with Pre  => URL'First = 1 and then URL'Length >= Max_URL_Length,
        Post => (if Valid then
                   URL_Len > 0
                   and then URL_Len <= Max_URL_Length
                   and then not Is_Reserved_OS_Namespace (Identity)
                 else URL_Len = 0);

   --  Compute the exact set of user actions permitted on the OS-to-User
   --  TOTP-authenticated Desktop Gatekeeper modal.
   function Evaluate
     (Failure                : Verification_Failure;
      Identity               : String;
      Policy_Allows_Unsigned : Boolean;
      Publisher_URL_Valid    : Boolean) return Gatekeeper_Options
   with Post =>
     --  1. Tampered, Revoked, or Malformed binaries are ALWAYS hard-blocked.
     (if Failure in Fail_Tampered | Fail_Revoked | Fail_Malformed then
        Evaluate'Result.Hard_Block
        and then not Evaluate'Result.Allow_Run_Sandboxed
        and then not Evaluate'Result.Allow_Trust_This_App
        and then not Evaluate'Result.Allow_Lookup_Publisher
        and then Evaluate'Result.Max_Grant_Ceiling = Ceiling_None)
     --  2. Unsigned binaries can NEVER gain persistent app or publisher trust.
     and then (if Failure = Fail_Unsigned then
                 not Evaluate'Result.Allow_Trust_This_App
                 and then not Evaluate'Result.Allow_Lookup_Publisher
                 and then Evaluate'Result.Allow_Run_Sandboxed = Policy_Allows_Unsigned)
     --  3. Reserved OS identities can NEVER be trusted via third-party Gatekeeper.
     and then (if Is_Reserved_OS_Namespace (Identity) then
                 not Evaluate'Result.Allow_Trust_This_App
                 and then not Evaluate'Result.Allow_Lookup_Publisher)
     --  4. Any persistent trust granted by Gatekeeper is strictly Application_Only.
     and then (if Evaluate'Result.Allow_Trust_This_App
                 or else Evaluate'Result.Allow_Lookup_Publisher
               then Evaluate'Result.Max_Grant_Ceiling = Ceiling_Application_Only
                    and then Failure = Fail_Unknown_Signer
                    and then not Evaluate'Result.Hard_Block);

end CuBit_Gatekeeper_Policy;
