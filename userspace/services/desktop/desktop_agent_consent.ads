------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Compositor-owned mTLS Remote Agent Consent Card & Deskbar Agent Pill
--  controller inside desktop.svc (System_Domain).
--
--  @description
--  Implements the proved Agent_Consent_Policy state machine inside the
--  unspoofable compositor trusted path:
--    * Receives Op_Agent_Request_Consent from ccl-remote after mTLS 1.3
--      client certificate authentication;
--    * Shows an unspoofable modal Consent Card with 5 capability checkboxes
--      (Personal Documents defaults OFF) and a Lifetime TTL selector;
--    * On Approve, calls procmgr Op_Domain_Spawn_Sub to mint a fresh isolated
--      Shielded Autonomous_Agent Trust Domain with ceilings matching ONLY the
--      checked scopes;
--    * Renders a persistent violet Deskbar pill (Agent · Active / Paused)
--      with one-click Pause (Dom.Freeze) and Wipe (Dom.Revoke).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with Agent_Consent_Protocol;
with Domain_Control_ABI;
with Domain_Identities;

package Desktop_Agent_Consent with SPARK_Mode => Off is
   package ACP renames Agent_Consent_Protocol;
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;

   --  Re-export canonical typed scope mask and constants from Agent_Consent_Protocol.
   subtype Scope_Mask is ACP.Scope_Mask;
   Scope_None           : constant Scope_Mask := ACP.Scope_None;
   Scope_Build_Test     : constant Scope_Mask := ACP.Scope_Build_Test;
   Scope_Upgrade_Apps   : constant Scope_Mask := ACP.Scope_Upgrade_Apps;
   Scope_Capture_Screen : constant Scope_Mask := ACP.Scope_Capture_Screen;
   Scope_Network_LAN    : constant Scope_Mask := ACP.Scope_Network_LAN;
   Scope_Read_Personal  : constant Scope_Mask := ACP.Scope_Read_Personal;
   Valid_Scopes_Mask    : constant Scope_Mask := ACP.Valid_Scopes_Mask;
   Default_Checkboxes   : constant Scope_Mask := ACP.Default_Checkbox_Mask;

   subtype Monotonic_Ms is DCA.Monotonic_Ms;

   function Handles (Label : Unsigned_32) return Boolean;

   procedure Handle_Request
     (Sender  : Process_ID;
      Request : Message;
      Now_Ms  : Monotonic_Ms;
      Reply   : out Message;
      Redraw  : out Boolean);

   procedure Check_Expiry (Now_Ms : Monotonic_Ms; Redraw : out Boolean);
   function Next_Expiry_Ms return Monotonic_Ms;

   --  UI state queries for desktop/main.adb
   function Prompt_Visible return Boolean;
   function Pill_Visible return Boolean;
   function Pill_Paused return Boolean;
   function Pill_Text return String;
   function Is_Autonomous_Agent return Boolean;
   function Agent_Name return String;
   function Cert_FP_Short_Hex return String;
   function Requested_Scopes return Scope_Mask;
   function Checked_Scopes return Scope_Mask;
   function Lifetime_Index return Natural; --  0=15m, 1=1h, 2=Session
   function Lifetime_Label return String;
   function Active_Domain return DI.Domain_Identity;

   --  Interactive compositor actions
   procedure Toggle_Checkbox (Bit : Scope_Mask);
   procedure Cycle_Lifetime;
   procedure Approve (Now_Ms : Monotonic_Ms);
   procedure Deny;
   procedure Toggle_Pause (Now_Ms : Monotonic_Ms);
   procedure Wipe;

end Desktop_Agent_Consent;
