------------------------------------------------------------------------------
--  CuBit Auth / Agent Trust Domain Consent Policy
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK policy for mTLS Remote Agent connections, compositor-owned
--  consent checkboxes, monotonic scope attenuation, session lifetimes,
--  instant Pause (Freeze), and irreversible Wipe (Revoke).
--
--  @description
--  Proved at SPARK level 2 with 0 pragma Assume (tests/auth-hwkey):
--    * Zero-Grant-Before-Consent: Effective_Scope is strictly 0 unless
--      State = Active, Approved_By_Local_User = True, peer mTLS fingerprint
--      matches the bound X.509 client cert, and Now_Ms < Expires_At_Ms;
--    * Monotonic Attenuation: Approved_Scope is always a subset of
--      Requested_Scope — checkboxes can only narrow, never amplify;
--    * Personal Data Isolation: Personal_Documents_Allowed is False unless
--      Scope_Read_Personal was BOTH requested and explicitly checked by the
--      local user (defaults OFF); Vault / Hardware_Key secrets are NEVER
--      granted to an Autonomous_Agent (Unattended claims only);
--    * Pause (Freeze) zeroes effective grants immediately; Resume restores
--      only if not expired; Wipe (Revoke) is irreversible and clears the
--      fingerprint binding.
------------------------------------------------------------------------------
pragma Ada_2022;
with Agent_Consent_Protocol;
with Domain_Identities;
with Domain_Policy;
with HWKey_Policy;

package Agent_Consent_Policy with
   SPARK_Mode => On,
   Pure
is
   package Proto renames Agent_Consent_Protocol;
   package DI    renames Domain_Identities;
   package DP    renames Domain_Policy;
   package HP    renames HWKey_Policy;
   use type DI.Domain_Identity;
   use type HP.Fingerprint_32;
   use type Proto.Scope_Mask;
   use type Proto.Lifetime_Kind;
   use type Proto.Consent_State;
   use type Proto.Monotonic_Ms;

   --  Re-export canonical types and constants from Agent_Consent_Protocol so
   --  policy, compositor, and remote host share one type hierarchy.
   subtype Scope_Mask is Proto.Scope_Mask;
   Scope_None            : constant Scope_Mask := Proto.Scope_None;
   Scope_Build_Test      : constant Scope_Mask := Proto.Scope_Build_Test;
   Scope_Upgrade_Apps    : constant Scope_Mask := Proto.Scope_Upgrade_Apps;
   Scope_Capture_Screen  : constant Scope_Mask := Proto.Scope_Capture_Screen;
   Scope_Network_LAN     : constant Scope_Mask := Proto.Scope_Network_LAN;
   Scope_Read_Personal   : constant Scope_Mask := Proto.Scope_Read_Personal;
   Valid_Scopes_Mask     : constant Scope_Mask := Proto.Valid_Scopes_Mask;
   Default_Checkbox_Mask : constant Scope_Mask := Proto.Default_Checkbox_Mask;

   subtype Lifetime_Kind is Proto.Lifetime_Kind;
   function TTL_15_Min return Lifetime_Kind renames Proto.TTL_15_Min;
   function TTL_1_Hour return Lifetime_Kind renames Proto.TTL_1_Hour;
   function TTL_Until_Logout return Lifetime_Kind renames Proto.TTL_Until_Logout;

   subtype Consent_State is Proto.Consent_State;
   function Idle return Consent_State renames Proto.Idle;
   function Pending_Consent return Consent_State renames Proto.Pending_Consent;
   function Active return Consent_State renames Proto.Active;
   function Paused_Frozen return Consent_State renames Proto.Paused_Frozen;
   function Denied return Consent_State renames Proto.Denied;
   function Revoked_Wiped return Consent_State renames Proto.Revoked_Wiped;

   subtype Agent_Session_Id is Proto.Agent_Session_Id;
   No_Session : constant Agent_Session_Id := Proto.No_Session;

   subtype Monotonic_Ms is Proto.Monotonic_Ms;
   No_Deadline   : constant Monotonic_Ms := Proto.No_Deadline;
   Never_Expires : constant Monotonic_Ms := Proto.Never_Expires;

   function Lifetime_Duration_Ms (L : Lifetime_Kind) return Monotonic_Ms
     renames Proto.Lifetime_Duration_Ms;

   Max_Agent_Name : constant := 64;
   subtype Agent_Name_Length is Natural range 0 .. Max_Agent_Name;
   subtype Agent_Name_Text is String (1 .. Max_Agent_Name);

   type Agent_Session is record
      State            : Consent_State := Idle;
      Session_Id       : Agent_Session_Id := No_Session;
      Domain           : DI.Domain_Identity := DI.No_Domain;
      Agent_Name       : Agent_Name_Text := [others => ' '];
      Name_Len         : Agent_Name_Length := 0;
      Client_Cert_FP   : HP.Fingerprint_32 := HP.Zero_Fingerprint;
      Requested_Scopes : Scope_Mask := Scope_None;
      Approved_Scopes  : Scope_Mask := Scope_None;
      Lifetime         : Lifetime_Kind := TTL_1_Hour;
      Started_At_Ms    : Monotonic_Ms := No_Deadline;
      Expires_At_Ms    : Monotonic_Ms := No_Deadline;
      Local_Confirmed  : Boolean := False;
   end record;

   Empty_Session : constant Agent_Session := (others => <>);

   --  True iff S is well-formed (invariant preserved by every transition).
   function Valid_Session (S : Agent_Session) return Boolean is
     ((S.Requested_Scopes and not Valid_Scopes_Mask) = 0
      and then (S.Approved_Scopes and not Valid_Scopes_Mask) = 0
      and then (S.Approved_Scopes and not S.Requested_Scopes) = 0
      and then (if S.State in Active | Paused_Frozen then
                   S.Local_Confirmed
                   and then S.Domain /= DI.No_Domain
                   and then S.Domain /= DI.System_Domain
                   and then S.Client_Cert_FP /= HP.Zero_Fingerprint
                elsif S.State in Idle | Pending_Consent | Denied | Revoked_Wiped then
                   S.Approved_Scopes = Scope_None));

   function Is_Expired (S : Agent_Session; Now_Ms : Monotonic_Ms) return Boolean is
     (S.Lifetime /= TTL_Until_Logout and then Now_Ms >= S.Expires_At_Ms);

   --  Compute currently enforceable grants for an incoming mTLS request from
   --  Peer_FP at Now_Ms. Fail-closed: returns Scope_None unless Active,
   --  locally confirmed, matching exact mTLS cert fingerprint, and unexpired!
   function Effective_Scopes
     (S       : Agent_Session;
      Peer_FP : HP.Fingerprint_32;
      Now_Ms  : Monotonic_Ms) return Scope_Mask
   is
     (if S.State = Active
        and then S.Local_Confirmed
        and then S.Domain /= DI.No_Domain
        and then S.Domain /= DI.System_Domain
        and then Peer_FP /= HP.Zero_Fingerprint
        and then Peer_FP = S.Client_Cert_FP
        and then not Is_Expired (S, Now_Ms)
      then (S.Approved_Scopes and S.Requested_Scopes and Valid_Scopes_Mask)
      else Scope_None)
   with
      Global => null,
      Post   => (Effective_Scopes'Result and not Valid_Scopes_Mask) = 0
                and then (Effective_Scopes'Result and not S.Requested_Scopes) = 0
                and then (if S.State /= Active
                          or else not S.Local_Confirmed
                          or else Peer_FP /= S.Client_Cert_FP
                          or else Is_Expired (S, Now_Ms)
                          then Effective_Scopes'Result = Scope_None);

   function Has_Scope
     (S       : Agent_Session;
      Peer_FP : HP.Fingerprint_32;
      Now_Ms  : Monotonic_Ms;
      Bit     : Scope_Mask) return Boolean
   is
     ((Effective_Scopes (S, Peer_FP, Now_Ms) and Bit) = Bit and then Bit /= Scope_None);

   function Personal_Documents_Allowed
     (S       : Agent_Session;
      Peer_FP : HP.Fingerprint_32;
      Now_Ms  : Monotonic_Ms) return Boolean
   is
     (Has_Scope (S, Peer_FP, Now_Ms, Scope_Read_Personal))
   with
      Global => null,
      Post   => (if Personal_Documents_Allowed'Result then
                    (S.Approved_Scopes and Scope_Read_Personal) /= 0
                    and then (S.Requested_Scopes and Scope_Read_Personal) /= 0
                    and then S.State = Active
                    and then S.Local_Confirmed);

   Vault_Unlock_Requirement : constant DP.Claim_Requirement :=
     (Require_Auth           => True,
      Min_Auth               => DP.Hardware_Key,
      Require_Local_Presence => True,
      Require_Recent_Confirm => True);

   --  An Autonomous_Agent NEVER holds Hardware_Key or Local_Touch claims,
   --  so Vault / key-gated secrets remain unconditionally inaccessible.
   function Agent_Domain_Claims (Agent_Id : DP.Principal_Id_Value) return DP.Principal_Claims is
     ((Authenticated      => True,
       Principal_Id       => Agent_Id,
       Auth               => DP.Unauthenticated,
       Presence           => DP.Unattended,
       Confirmed_Recently => False,
       Issuer             => DP.Issuer_None))
   with
      Global => null,
      Post   => not DP.Is_Local_Presence (Agent_Domain_Claims'Result.Presence)
                and then not DP.Satisfies_Claims
                  (Agent_Domain_Claims'Result, Vault_Unlock_Requirement);

   --  Stage 1: mTLS peer authenticated; create Pending_Consent prompt for Desktop.
   function Request_Consent
     (Session_Id       : Agent_Session_Id;
      Name             : String;
      Client_Cert_FP   : HP.Fingerprint_32;
      Requested_Scopes : Scope_Mask;
      Lifetime         : Lifetime_Kind;
      Now_Ms           : Monotonic_Ms) return Agent_Session
   with
      Global => null,
      Pre    => Client_Cert_FP /= HP.Zero_Fingerprint
                and then Name'Length in 1 .. Max_Agent_Name,
      Post   => Valid_Session (Request_Consent'Result)
                and then Request_Consent'Result.State = Pending_Consent
                and then Request_Consent'Result.Approved_Scopes = Scope_None
                and then not Request_Consent'Result.Local_Confirmed;

   --  Stage 2: Local human approves checked boxes on the Compositor Consent Card
   --  and procmgr mints a fresh non-System Autonomous_Agent Trust Domain.
   function Approve_Consent
     (S               : Agent_Session;
      Checked_Scopes  : Scope_Mask;
      Chosen_Lifetime : Lifetime_Kind;
      Minted_Domain   : DI.Domain_Identity;
      Now_Ms          : Monotonic_Ms) return Agent_Session
   with
      Global => null,
      Pre    => Valid_Session (S)
                and then S.State = Pending_Consent
                and then S.Client_Cert_FP /= HP.Zero_Fingerprint
                and then Minted_Domain /= DI.No_Domain
                and then Minted_Domain /= DI.System_Domain,
      Post   => Valid_Session (Approve_Consent'Result)
                and then Approve_Consent'Result.State = Active
                and then Approve_Consent'Result.Local_Confirmed
                and then (Approve_Consent'Result.Approved_Scopes and not S.Requested_Scopes) = 0
                and then Approve_Consent'Result.Domain = Minted_Domain;

   --  Stage 2 (alt): Local human clicks Deny / Esc on Consent Card.
   function Deny_Consent (S : Agent_Session) return Agent_Session
   with
      Global => null,
      Pre    => Valid_Session (S),
      Post   => Valid_Session (Deny_Consent'Result)
                and then Deny_Consent'Result.State = Denied
                and then Deny_Consent'Result.Approved_Scopes = Scope_None;

   --  Deskbar Pill: Pause (Freeze Agent Trust Domain in procmgr).
   function Pause_Session (S : Agent_Session) return Agent_Session
   with
      Global => null,
      Pre    => Valid_Session (S) and then S.State = Active,
      Post   => Valid_Session (Pause_Session'Result)
                and then Pause_Session'Result.State = Paused_Frozen;

   --  Deskbar Pill: Resume (Unfreeze Agent Trust Domain if not expired).
   function Resume_Session
     (S      : Agent_Session;
      Now_Ms : Monotonic_Ms) return Agent_Session
   with
      Global => null,
      Pre    => Valid_Session (S) and then S.State = Paused_Frozen,
      Post   => Valid_Session (Resume_Session'Result)
                and then (if Is_Expired (S, Now_Ms)
                          then Resume_Session'Result.State = Revoked_Wiped
                          else Resume_Session'Result.State = Active);

   --  Deskbar Pill / Logout / Expiry: Wipe (Dom.Revoke Agent Trust Domain).
   function Wipe_Session (S : Agent_Session) return Agent_Session
   with
      Global => null,
      Pre    => Valid_Session (S),
      Post   => Valid_Session (Wipe_Session'Result)
                and then Wipe_Session'Result.State = Revoked_Wiped
                and then Wipe_Session'Result.Approved_Scopes = Scope_None
                and then Wipe_Session'Result.Domain = DI.No_Domain
                and then Wipe_Session'Result.Client_Cert_FP = HP.Zero_Fingerprint;

   --  Proved ghost lemma: default Consent Card checkboxes NEVER grant Personal
   --  Documents access, and Vault secrets are ALWAYS unreachable by Agents.
   procedure Lemma_Defaults_Protect_Personal_And_Vault
     (S       : Agent_Session;
      Peer_FP : HP.Fingerprint_32;
      Now_Ms  : Monotonic_Ms)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Session (S)
                and then (S.Approved_Scopes and Scope_Read_Personal) = 0,
      Post   => not Personal_Documents_Allowed (S, Peer_FP, Now_Ms)
                and then not DP.Satisfies_Claims
                  (Agent_Domain_Claims (9001), Vault_Unlock_Requirement);

end Agent_Consent_Policy;
