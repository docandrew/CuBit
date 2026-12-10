------------------------------------------------------------------------------
--  CuBit Auth
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK Hardware Security Key & TOTP 2FA policy body (Slice C).
------------------------------------------------------------------------------
pragma Ada_2022;

package body HWKey_Policy with
   SPARK_Mode => On
is
   procedure Verify_PIV_Assertion
     (Key                : in  Enrolled_Key;
      Presented_FP       : in  Fingerprint_32;
      PIN_Verified       : in  Boolean;
      Signature_Verified : in  Boolean;
      Assertion          : out Verified_Hardware_Assertion)
   is
   begin
      Assertion := (Valid => False, Status => Denied_Unknown_Key, Principal => DP.No_Principal);
      if not Key.Used or else Key.Principal = DP.No_Principal
        or else Key.Fingerprint /= Presented_FP
      then
         Assertion.Status := Denied_Unknown_Key;
         return;
      end if;
      if Key.Revoked then
         Assertion.Status := Denied_Revoked_Key;
         return;
      end if;
      if Key.Require_PIN and then not PIN_Verified then
         Assertion.Status := Denied_PIN_Required;
         return;
      end if;
      if not Signature_Verified then
         Assertion.Status := Denied_Signature_Invalid;
         return;
      end if;
      Assertion := (Valid => True, Status => Granted, Principal => Key.Principal);
   end Verify_PIV_Assertion;

   function Issue_Hardware_Claims
     (Assertion : Verified_Hardware_Assertion) return Unlock_Decision
   is
   begin
      if not Is_Valid (Assertion) then
         return (Status => (if Assertion.Status = Granted then Denied_Signature_Invalid
                            else Assertion.Status),
                 Claims => DP.Unauthenticated_Claims);
      end if;
      return
        (Status => Granted,
         Claims =>
           (Authenticated      => True,
            Principal_Id       => Assertion.Principal,
            Auth               => DP.Hardware_Key,
            Presence           => DP.Local_Touch,
            Confirmed_Recently => True,
            Issuer             => DP.Issuer_Hardware_Key));
   end Issue_Hardware_Claims;

   function Evaluate_PIV_Unlock
     (Key                : Enrolled_Key;
      Presented_FP       : Fingerprint_32;
      PIN_Verified       : Boolean;
      Signature_Verified : Boolean) return Unlock_Decision
   is
      Assertion : Verified_Hardware_Assertion;
   begin
      Verify_PIV_Assertion (Key, Presented_FP, PIN_Verified, Signature_Verified, Assertion);
      return Issue_Hardware_Claims (Assertion);
   end Evaluate_PIV_Unlock;

   function Evaluate_TOTP_Unlock
     (Policy             : Zone_Auth_Policy;
      Principal          : DP.Principal_Id_Value;
      Password_Verified  : Boolean;
      TOTP_Verified      : Boolean;
      Matched_Step       : ATOTP.TOTP_Step;
      Last_Accepted_Step : ATOTP.TOTP_Step) return Unlock_Decision
   is
   begin
      if Policy.Require_Hardware_Key then
         return (Status => Denied_Hardware_Key_Required, Claims => DP.Unauthenticated_Claims);
      end if;
      if not Policy.Allow_TOTP_2FA then
         return (Status => Denied_TOTP_Not_Allowed, Claims => DP.Unauthenticated_Claims);
      end if;
      if Principal = DP.No_Principal or else not Password_Verified then
         return (Status => Denied_Password_Invalid, Claims => DP.Unauthenticated_Claims);
      end if;
      if not TOTP_Verified or else Matched_Step <= Last_Accepted_Step then
         return (Status => Denied_TOTP_Invalid, Claims => DP.Unauthenticated_Claims);
      end if;
      return
        (Status => Granted,
         Claims =>
           (Authenticated      => True,
            Principal_Id       => Principal,
            Auth               => DP.Password_Or_PIN,
            Presence           => DP.Local_Keyboard,
            Confirmed_Recently => True,
            Issuer             => DP.Issuer_Local_Password));
   end Evaluate_TOTP_Unlock;

end HWKey_Policy;
