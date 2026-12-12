------------------------------------------------------------------------------
--  CuBit Auth
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK RFC 6238 TOTP / RFC 4226 HOTP 2FA authenticator verifier with
--  SHA-1, SHA-256, RFC 4648 Base32 decoding, constant-time comparison, and
--  monotonic replay protection (Slice C).
--
--  @description
--  Zero heap, zero C; delegates SHA-256 and HMAC-SHA-256 to FIPS 140-3
--  approved SPARKTLSCrypto primitives while isolating RFC 6238 SHA-1 only for
--  legacy external authenticator apps.
--  Proved at SPARK level 2 with 0 pragma Assume (tests/auth-hwkey), and
--  verified against official RFC 6238 Appendix B test vectors.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Auth_TOTP with
   SPARK_Mode => On
is
   Max_Secret_Bytes : constant := 64;
   subtype Secret_Length is Natural range 0 .. Max_Secret_Bytes;
   subtype Secret_Index is Positive range 1 .. Max_Secret_Bytes;
   type Byte_Array is array (Positive range <>) of Unsigned_8;
   subtype Secret_Buffer is Byte_Array (Secret_Index);

   type Hash_Algorithm is (TOTP_SHA1, TOTP_SHA256);

   type Digit_Count is (Six_Digits, Eight_Digits);

   type Unix_Timestamp is new Unsigned_64;
   type TOTP_Step is new Unsigned_64;
   No_Step : constant TOTP_Step := 0;

   type TOTP_Code is mod 2 ** 32;

   type Period_Seconds is new Unsigned_64 range 1 .. 3_600;
   Default_Period_Seconds : constant Period_Seconds := 30;
   subtype Skew_Window is Natural range 0 .. 2;

   --  Convert Unix wall-clock seconds into its 30s (or Period) TOTP time step.
   function Step_Of
     (Unix_Seconds : Unix_Timestamp;
      Period       : Period_Seconds := Default_Period_Seconds) return TOTP_Step is
     (TOTP_Step (Unsigned_64 (Unix_Seconds) / Unsigned_64 (Period)));

   --  RFC 4648 Base32 decoder (ignores ASCII spaces/hyphens, case-insensitive,
   --  accepts optional '=' padding) for standard authenticator-app otpauth seeds.
   procedure Decode_Base32
     (Input  : String;
      Output : out Secret_Buffer;
      Length : out Secret_Length;
      Valid  : out Boolean)
   with
      Global => null,
      Pre    => Input'Length <= 256,
      Post   => (if not Valid then Length = 0);

   --  RFC 4648 Base32 encoder (uppercase A-Z, 2-7, no '=' padding) for
   --  standard otpauth://totp/... provisioning URIs.
   Max_Base32_Chars : constant := 104;
   subtype Base32_Length is Natural range 0 .. Max_Base32_Chars;
   subtype Base32_String is String (1 .. Max_Base32_Chars);

   procedure Encode_Base32
     (Input  : Byte_Array;
      Output : out Base32_String;
      Length : out Base32_Length)
   with
      Global => null,
      Pre    => Input'Length in 1 .. Max_Secret_Bytes,
      Post   => Length > 0 and then Length <= Max_Base32_Chars;

   --  Compute an RFC 4226 HOTP code for a 64-bit Counter (or TOTP time step).
   function Compute_Code
     (Secret     : Byte_Array;
      Counter    : TOTP_Step;
      Algorithm  : Hash_Algorithm := TOTP_SHA1;
      Digits_Out : Digit_Count := Six_Digits) return TOTP_Code
   with
      Global => null,
      Pre    => Secret'Length in 1 .. Max_Secret_Bytes,
      Post   => (if Digits_Out = Six_Digits then Compute_Code'Result < 1_000_000
                 else Compute_Code'Result < 100_000_000);

   --  Constant-time equality on two TOTP codes.
   function Codes_Equal_CT (A, B : TOTP_Code) return Boolean is
     ((A xor B) = 0);

   --  RFC 6238 TOTP verification with +/- Window skew tolerance and strict
   --  monotonic step replay protection:
   --    * Rejects any step <= Last_Accepted_Step (never replays a used code);
   --    * On Accepted = True, Matched_Step > Last_Accepted_Step is returned so
   --      the caller persists Matched_Step as the new Last_Accepted_Step.
   procedure Verify_TOTP
     (Secret             : Byte_Array;
      Unix_Seconds       : Unix_Timestamp;
      Candidate_Code     : TOTP_Code;
      Last_Accepted_Step : TOTP_Step;
      Algorithm          : Hash_Algorithm := TOTP_SHA1;
      Digits_Out         : Digit_Count := Six_Digits;
      Period             : Period_Seconds := Default_Period_Seconds;
      Window             : Skew_Window := 1;
      Accepted           : out Boolean;
      Matched_Step       : out TOTP_Step)
   with
      Global => null,
      Pre    => Secret'Length in 1 .. Max_Secret_Bytes,
      Post   => (if Accepted then Matched_Step > Last_Accepted_Step
                 else Matched_Step = Last_Accepted_Step);

   --  FIPS 180-4 SHA-256 over messages up to 4096 bytes (used for X.509 PIV
   --  certificate fingerprinting in hwkey.svc).
   subtype SHA256_Digest_Bytes is Byte_Array (1 .. 32);

   procedure SHA256_Digest
     (Msg    : Byte_Array;
      Digest : out SHA256_Digest_Bytes)
   with
      Global => null,
      Pre    => Msg'Length <= 4096;

end Auth_TOTP;
