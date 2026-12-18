------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  ccl-remote client for the unspoofable Desktop Compositor Agent Consent Card
--  (Agent_Consent_Protocol).
------------------------------------------------------------------------------
pragma Ada_2022;
with Agent_Consent_Protocol;
with Auth_TOTP;
with Domain_Control_ABI;
with Domain_Identities;
with Remote_Wire;

package Remote_Consent is
   package ACP renames Agent_Consent_Protocol;
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   use type ACP.Scope_Mask;

   --  Re-export canonical typed scope mask and constants from Agent_Consent_Protocol.
   subtype Scope_Mask is ACP.Scope_Mask;
   Scope_None           : constant Scope_Mask := ACP.Scope_None;
   Scope_Build_Test     : constant Scope_Mask := ACP.Scope_Build_Test;
   Scope_Upgrade_Apps   : constant Scope_Mask := ACP.Scope_Upgrade_Apps;
   Scope_Capture_Screen : constant Scope_Mask := ACP.Scope_Capture_Screen;
   Scope_Network_LAN    : constant Scope_Mask := ACP.Scope_Network_LAN;
   Scope_Read_Personal  : constant Scope_Mask := ACP.Scope_Read_Personal;

   subtype Monotonic_Ms is DCA.Monotonic_Ms;

   --  Ask desktop.svc for human consent on an authenticated mTLS peer.
   --  Waits up to Wait_Ms for Approve/Deny on the Compositor Consent Card.
   --  If already Active for the exact same Peer_FP, returns immediately.
   procedure Authorize_Peer
     (Peer_Name        : String;
      Peer_FP          : Auth_TOTP.SHA256_Digest_Bytes;
      Requested_Scopes : Scope_Mask;
      Wait_Ms          : Monotonic_Ms;
      Approved_Scopes  : out Scope_Mask;
      Agent_Domain     : out DI.Domain_Identity;
      Authorized       : out Boolean);

   --  True when the most recent Authorize_Peer call could not reach desktop.svc
   --  (e.g. during a live desktop.svc or radeon-gpu.drv hot-swap).
   function Last_Desktop_Offline return Boolean;

   --  Intersects ccl-remote's static parameter grants with the user's live
   --  checked boxes from the Consent Card.
   function Intersect_Grants
     (Base            : Remote_Wire.Grant_Set;
      Approved_Scopes : Scope_Mask) return Remote_Wire.Grant_Set;

   --  True iff App_Replace / App_Rollback / System_Activate are approved.
   function Upgrades_Allowed (Approved_Scopes : Scope_Mask) return Boolean is
     ((Approved_Scopes and Scope_Upgrade_Apps) /= Scope_None);
end Remote_Consent;
