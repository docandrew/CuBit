------------------------------------------------------------------------------
--  CuBit Auth
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK Hardware Security Key (PIV X.509) & TOTP 2FA Zone Unlock
--  Policy (Slice C).
--
--  @description
--  Proved at SPARK level 2 with 0 pragma Assume (tests/auth-hwkey):
--    * Hardware_Key + Local_Touch claims are issued ONLY after an enrolled,
--      non-revoked key passes PIN (when required) AND hardware signature
--      challenge verification;
--    * TOTP 2FA requires passphrase + non-replayed TOTP step and NEVER
--      escalates to Hardware_Key or unlocks a Hardware_Key-only Zone (e.g.
--      Vault or BYOD corporate Work);
--    * Removing a hardware key from a Freeze_On_Key_Remove Zone (BYOD Work)
--      immediately downgrades claims to Unauthenticated and requests Freeze;
--    * Enrolling keys or TOTP seeds enforces Machine_Owner vs. Admin_User
--      separation from Domain_Policy.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Auth_TOTP;
with Domain_Policy;

package HWKey_Policy with
   SPARK_Mode => On,
   Pure
is
   package ATOTP renames Auth_TOTP;
   package DP    renames Domain_Policy;
   use type ATOTP.TOTP_Step;
   use type DP.Auth_Strength;
   use type DP.Presence_Kind;
   use type DP.Principal_Id_Value;
   use type DP.Principal_Kind;

   subtype Cert_Fingerprint is Unsigned_8;
   type Fingerprint_32 is array (1 .. 32) of Cert_Fingerprint;
   Zero_Fingerprint : constant Fingerprint_32 := [others => 0];

   type PIV_Slot_Kind is (Slot_9A, Slot_9C, Slot_9D, Slot_9E);

   type Enrolled_Key is record
      Used        : Boolean := False;
      Revoked     : Boolean := False;
      Principal   : DP.Principal_Id_Value := DP.No_Principal;
      Slot        : PIV_Slot_Kind := Slot_9A;
      Require_PIN : Boolean := True;
      Fingerprint : Fingerprint_32 := Zero_Fingerprint;
   end record;

   type Zone_Auth_Policy is record
      Require_Hardware_Key : Boolean := False;
      Allow_TOTP_2FA       : Boolean := True;
      Lock_On_Key_Remove   : Boolean := True;
      Freeze_On_Key_Remove : Boolean := False;
   end record;

   --  Everyday personal Zone: password + TOTP 2FA or hardware key.
   Personal_Zone_Policy : constant Zone_Auth_Policy :=
     (Require_Hardware_Key => False,
      Allow_TOTP_2FA       => True,
      Lock_On_Key_Remove   => False,
      Freeze_On_Key_Remove => False);

   --  Vault Zone: hardware key required, locks immediately on unplug.
   Vault_Zone_Policy : constant Zone_Auth_Policy :=
     (Require_Hardware_Key => True,
      Allow_TOTP_2FA       => False,
      Lock_On_Key_Remove   => True,
      Freeze_On_Key_Remove => False);

   --  BYOD corporate Work Zone: hardware key required, freezes immediately on unplug.
   BYOD_Work_Zone_Policy : constant Zone_Auth_Policy :=
     (Require_Hardware_Key => True,
      Allow_TOTP_2FA       => False,
      Lock_On_Key_Remove   => True,
      Freeze_On_Key_Remove => True);

   type Unlock_Status is
     (Granted,
      Denied_Unknown_Key,
      Denied_Revoked_Key,
      Denied_PIN_Required,
      Denied_Signature_Invalid,
      Denied_Hardware_Key_Required,
      Denied_TOTP_Not_Allowed,
      Denied_Password_Invalid,
      Denied_TOTP_Invalid);

   type Unlock_Decision is record
      Status : Unlock_Status := Denied_Unknown_Key;
      Claims : DP.Principal_Claims := DP.Unauthenticated_Claims;
   end record;

   --  Strong private witness (SEC-027.5): hardware unlock claims can only be
   --  minted from a cryptographically verified PIV challenge-response assertion
   --  bound to a live, non-revoked enrolled key and matching fingerprint.
   type Verified_Hardware_Assertion is private;

   function Is_Valid (A : Verified_Hardware_Assertion) return Boolean
   with Global => null;

   function Status_Of (A : Verified_Hardware_Assertion) return Unlock_Status
   with Global => null;

   procedure Verify_PIV_Assertion
     (Key                : in  Enrolled_Key;
      Presented_FP       : in  Fingerprint_32;
      PIN_Verified       : in  Boolean;
      Signature_Verified : in  Boolean;
      Assertion          : out Verified_Hardware_Assertion)
   with
      Global => null,
      Post   => (if Is_Valid (Assertion) then
                    Status_Of (Assertion) = Granted
                    and then Key.Used
                    and then not Key.Revoked
                    and then Key.Principal /= DP.No_Principal
                    and then Key.Fingerprint = Presented_FP
                    and then (not Key.Require_PIN or else PIN_Verified)
                    and then Signature_Verified
                 else
                    Status_Of (Assertion) /= Granted);

   function Issue_Hardware_Claims
     (Assertion : Verified_Hardware_Assertion) return Unlock_Decision
   with
      Global => null,
      Post   => (if Is_Valid (Assertion) then
                    Issue_Hardware_Claims'Result.Status = Granted
                    and then Issue_Hardware_Claims'Result.Claims.Authenticated
                    and then Issue_Hardware_Claims'Result.Claims.Auth = DP.Hardware_Key
                    and then Issue_Hardware_Claims'Result.Claims.Presence = DP.Local_Touch
                    and then Issue_Hardware_Claims'Result.Claims.Confirmed_Recently
                 else
                    Issue_Hardware_Claims'Result.Status /= Granted
                    and then not Issue_Hardware_Claims'Result.Claims.Authenticated);

   --  Evaluate a PIV X.509 hardware challenge-response unlock.
   function Evaluate_PIV_Unlock
     (Key                : Enrolled_Key;
      Presented_FP       : Fingerprint_32;
      PIN_Verified       : Boolean;
      Signature_Verified : Boolean) return Unlock_Decision
   with
      Global => null,
      Post   => (if Evaluate_PIV_Unlock'Result.Status = Granted then
                    Key.Used
                    and then not Key.Revoked
                    and then Key.Principal /= DP.No_Principal
                    and then Key.Fingerprint = Presented_FP
                    and then (not Key.Require_PIN or else PIN_Verified)
                    and then Signature_Verified
                    and then Evaluate_PIV_Unlock'Result.Claims.Authenticated
                    and then Evaluate_PIV_Unlock'Result.Claims.Auth = DP.Hardware_Key
                    and then Evaluate_PIV_Unlock'Result.Claims.Presence = DP.Local_Touch
                    and then Evaluate_PIV_Unlock'Result.Claims.Confirmed_Recently
                 else
                    not Evaluate_PIV_Unlock'Result.Claims.Authenticated);

   --  Evaluate a Passphrase + RFC 6238 TOTP 2FA unlock.
   function Evaluate_TOTP_Unlock
     (Policy             : Zone_Auth_Policy;
      Principal          : DP.Principal_Id_Value;
      Password_Verified  : Boolean;
      TOTP_Verified      : Boolean;
      Matched_Step       : ATOTP.TOTP_Step;
      Last_Accepted_Step : ATOTP.TOTP_Step) return Unlock_Decision
   with
      Global => null,
      Post   => (if Evaluate_TOTP_Unlock'Result.Status = Granted then
                    not Policy.Require_Hardware_Key
                    and then Policy.Allow_TOTP_2FA
                    and then Principal /= DP.No_Principal
                    and then Password_Verified
                    and then TOTP_Verified
                    and then Matched_Step > Last_Accepted_Step
                    and then Evaluate_TOTP_Unlock'Result.Claims.Authenticated
                    and then Evaluate_TOTP_Unlock'Result.Claims.Auth = DP.Password_Or_PIN
                    and then Evaluate_TOTP_Unlock'Result.Claims.Presence = DP.Local_Keyboard
                    and then Evaluate_TOTP_Unlock'Result.Claims.Confirmed_Recently
                 else
                    not Evaluate_TOTP_Unlock'Result.Claims.Authenticated);

   type Removal_Action is record
      Downgrade_Claims : Boolean := False;
      Freeze_Zone      : Boolean := False;
      Claims           : DP.Principal_Claims := DP.Unauthenticated_Claims;
   end record;

   function Evaluate_Key_Removal (Policy : Zone_Auth_Policy) return Removal_Action is
     ((Downgrade_Claims => Policy.Lock_On_Key_Remove or else Policy.Freeze_On_Key_Remove,
       Freeze_Zone      => Policy.Freeze_On_Key_Remove,
       Claims           => DP.Unauthenticated_Claims))
   with
      Global => null,
      Post   => not Evaluate_Key_Removal'Result.Claims.Authenticated
                and then (if Policy.Freeze_On_Key_Remove then
                             Evaluate_Key_Removal'Result.Downgrade_Claims
                             and then Evaluate_Key_Removal'Result.Freeze_Zone);

   function Can_Enroll_Credential
     (Caller_Kind : DP.Principal_Kind;
      Target_Kind : DP.Principal_Kind;
      Fresh_Touch : Boolean) return Boolean
   is
     (Fresh_Touch
      and then DP.Can_Administer_Principal (Caller_Kind, Target_Kind)
      and then (if Target_Kind = DP.Machine_Owner then
                   DP.Can_Manage_Ownership (Caller_Kind)))
   with
      Global => null;

private

   type Verified_Hardware_Assertion is record
      Valid     : Boolean               := False;
      Status    : Unlock_Status         := Denied_Unknown_Key;
      Principal : DP.Principal_Id_Value := DP.No_Principal;
   end record;

   function Is_Valid (A : Verified_Hardware_Assertion) return Boolean is
     (A.Valid and then A.Status = Granted and then A.Principal /= DP.No_Principal);

   function Status_Of (A : Verified_Hardware_Assertion) return Unlock_Status is (A.Status);

end HWKey_Policy;
