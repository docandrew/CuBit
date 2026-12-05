------------------------------------------------------------------------------
--  CuBit Auth / Agent Trust Domain Consent Policy
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Agent_Consent_Policy with
   SPARK_Mode => On
is
   function Compute_Expiry
     (Now_Ms   : Monotonic_Ms;
      Lifetime : Lifetime_Kind) return Monotonic_Ms
   is
      Dur : constant Monotonic_Ms := Lifetime_Duration_Ms (Lifetime);
   begin
      if Lifetime = TTL_Until_Logout then
         return Never_Expires;
      elsif Now_Ms > Never_Expires - Dur then
         return Never_Expires;
      else
         return Now_Ms + Dur;
      end if;
   end Compute_Expiry;

   function Request_Consent
     (Session_Id       : Agent_Session_Id;
      Name             : String;
      Client_Cert_FP   : HP.Fingerprint_32;
      Requested_Scopes : Scope_Mask;
      Lifetime         : Lifetime_Kind;
      Now_Ms           : Monotonic_Ms) return Agent_Session
   is
      Out_Name : Agent_Name_Text := [others => ' '];
   begin
      for I in 1 .. Name'Length loop
         Out_Name (I) := Name (Name'First + (I - 1));
      end loop;
      return
        (State            => Pending_Consent,
         Session_Id       => Session_Id,
         Domain           => DI.No_Domain,
         Agent_Name       => Out_Name,
         Name_Len         => Name'Length,
         Client_Cert_FP   => Client_Cert_FP,
         Requested_Scopes => Requested_Scopes and Valid_Scopes_Mask,
         Approved_Scopes  => Scope_None,
         Lifetime         => Lifetime,
         Started_At_Ms    => Now_Ms,
         Expires_At_Ms    => No_Deadline,
         Local_Confirmed  => False);
   end Request_Consent;

   function Approve_Consent
     (S               : Agent_Session;
      Checked_Scopes  : Scope_Mask;
      Chosen_Lifetime : Lifetime_Kind;
      Minted_Domain   : DI.Domain_Identity;
      Now_Ms          : Monotonic_Ms) return Agent_Session
   is
      Attenuated : constant Scope_Mask :=
        (Checked_Scopes and S.Requested_Scopes) and Valid_Scopes_Mask;
   begin
      return
        (State            => Active,
         Session_Id       => S.Session_Id,
         Domain           => Minted_Domain,
         Agent_Name       => S.Agent_Name,
         Name_Len         => S.Name_Len,
         Client_Cert_FP   => S.Client_Cert_FP,
         Requested_Scopes => S.Requested_Scopes,
         Approved_Scopes  => Attenuated,
         Lifetime         => Chosen_Lifetime,
         Started_At_Ms    => Now_Ms,
         Expires_At_Ms    => Compute_Expiry (Now_Ms, Chosen_Lifetime),
         Local_Confirmed  => True);
   end Approve_Consent;

   function Deny_Consent (S : Agent_Session) return Agent_Session is
   begin
      return
        (State            => Denied,
         Session_Id       => S.Session_Id,
         Domain           => DI.No_Domain,
         Agent_Name       => S.Agent_Name,
         Name_Len         => S.Name_Len,
         Client_Cert_FP   => S.Client_Cert_FP,
         Requested_Scopes => S.Requested_Scopes,
         Approved_Scopes  => Scope_None,
         Lifetime         => S.Lifetime,
         Started_At_Ms    => S.Started_At_Ms,
         Expires_At_Ms    => No_Deadline,
         Local_Confirmed  => False);
   end Deny_Consent;

   function Pause_Session (S : Agent_Session) return Agent_Session is
      Next : Agent_Session := S;
   begin
      Next.State := Paused_Frozen;
      return Next;
   end Pause_Session;

   function Resume_Session
     (S      : Agent_Session;
      Now_Ms : Monotonic_Ms) return Agent_Session
   is
      Next : Agent_Session := S;
   begin
      if Is_Expired (S, Now_Ms) then
         return Wipe_Session (S);
      end if;
      Next.State := Active;
      return Next;
   end Resume_Session;

   function Wipe_Session (S : Agent_Session) return Agent_Session is
   begin
      return
        (State            => Revoked_Wiped,
         Session_Id       => S.Session_Id,
         Domain           => DI.No_Domain,
         Agent_Name       => S.Agent_Name,
         Name_Len         => S.Name_Len,
         Client_Cert_FP   => HP.Zero_Fingerprint,
         Requested_Scopes => S.Requested_Scopes,
         Approved_Scopes  => Scope_None,
         Lifetime         => S.Lifetime,
         Started_At_Ms    => S.Started_At_Ms,
         Expires_At_Ms    => No_Deadline,
         Local_Confirmed  => False);
   end Wipe_Session;

   procedure Lemma_Defaults_Protect_Personal_And_Vault
     (S       : Agent_Session;
      Peer_FP : HP.Fingerprint_32;
      Now_Ms  : Monotonic_Ms)
   is
      pragma Unreferenced (S, Peer_FP, Now_Ms);
   begin
      null;
   end Lemma_Defaults_Protect_Personal_And_Vault;

end Agent_Consent_Policy;
