------------------------------------------------------------------------------
--  CuBit Auth / Agent Consent Card IPC Wire Protocol
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  IPC opcodes between ccl-remote (mTLS remote agent host) and desktop.svc
--  (unspoofable compositor-owned Agent Consent Card + Deskbar violet Agent
--  pill with Pause/Wipe).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Control_ABI;

package Agent_Consent_Protocol with
   Pure,
   SPARK_Mode => On
is
   package DCA renames Domain_Control_ABI;
   use type DCA.Monotonic_Ms;

   --  Opcodes served by desktop.svc on its main service endpoint.
   --  Disjoint from Desktop GUI (0x0100..0x04FF), Display_Capture (0x0500..),
   --  and Domain_Control_ABI (0xD100..).
   Op_Agent_Request_Consent   : constant Unsigned_32 := 16#5E01#;
   Op_Agent_Poll_Consent      : constant Unsigned_32 := 16#5E02#;
   Op_Agent_Headless_Decision : constant Unsigned_32 := 16#5E0F#; --  System_Domain only

   Reply_OK    : constant Unsigned_32 := 16#F000#;
   Reply_Error : constant Unsigned_32 := 16#F001#;

   --  5 user-facing capability checkboxes on the Compositor Consent Card.
   type Scope_Mask is mod 2 ** 32;

   Scope_None           : constant Scope_Mask := 0;
   Scope_Build_Test     : constant Scope_Mask := 16#01#; --  @system/work, storehouse, toolchain
   Scope_Upgrade_Apps   : constant Scope_Mask := 16#02#; --  Replace/rollback staged apps
   Scope_Capture_Screen : constant Scope_Mask := 16#04#; --  display-capture (Shielded redacted)
   Scope_Network_LAN    : constant Scope_Mask := 16#08#; --  LAN/public net from Agent Zone
   Scope_Read_Personal  : constant Scope_Mask := 16#10#; --  Read @system/Documents (default OFF!)

   Valid_Scopes_Mask : constant Scope_Mask :=
     Scope_Build_Test or Scope_Upgrade_Apps or Scope_Capture_Screen
     or Scope_Network_LAN or Scope_Read_Personal;

   --  Safe default checkboxes pre-checked on the Consent Card:
   --  Build/Test + Upgrade Apps + Redacted Screen Capture.
   --  Network and Personal Documents are OFF by default!
   Default_Checkbox_Mask : constant Scope_Mask :=
     Scope_Build_Test or Scope_Upgrade_Apps or Scope_Capture_Screen;

   --  Session lifetime options on the Consent Card.
   type Lifetime_Kind is (TTL_15_Min, TTL_1_Hour, TTL_Until_Logout);
   for Lifetime_Kind use
     (TTL_15_Min       => 0,
      TTL_1_Hour       => 1,
      TTL_Until_Logout => 2);

   type Consent_State is
     (Idle,
      Pending_Consent,
      Active,
      Paused_Frozen,
      Denied,
      Revoked_Wiped);
   for Consent_State use
     (Idle            => 0,
      Pending_Consent => 1,
      Active          => 2,
      Paused_Frozen   => 3,
      Denied          => 4,
      Revoked_Wiped   => 5);

   type Agent_Session_Id is new Unsigned_64;
   No_Session : constant Agent_Session_Id := 0;

   subtype Monotonic_Ms is DCA.Monotonic_Ms;
   No_Deadline   : constant Monotonic_Ms := DCA.No_Deadline;
   Never_Expires : constant Monotonic_Ms := DCA.Never_Expires;

   function Lifetime_Duration_Ms (L : Lifetime_Kind) return Monotonic_Ms is
     (case L is
        when TTL_15_Min       => 15 * 60 * 1_000,
        when TTL_1_Hour       => 60 * 60 * 1_000,
        when TTL_Until_Logout => Never_Expires);

   --  Payload layout in the 1-page loaned buffer for Op_Agent_Request_Consent:
   --    Bytes  0 .. 31 : 32-byte SHA-256 fingerprint of mTLS client X.509 cert
   --    Bytes 32 .. 95 : up to 64-byte ASCII Agent Name (from X.509 CN / SAN)
   Payload_FP_Offset   : constant := 0;
   Payload_Name_Offset : constant := 32;
   Payload_Min_Bytes   : constant := 96;

   --  Op_Agent_Request_Consent request words:
   --    words(0) = Name_Len (1 .. 64)
   --    words(1) = Requested_Scope_Mask (Scope_Mask)
   --    words(2) = Requested_Lifetime (Lifetime_Kind'Enum_Rep)
   --    words(3) = 0
   --  Reply: Reply_OK, words(0) = Session_Id, words(1) = Consent_State'Enum_Rep

   --  Op_Agent_Poll_Consent request words:
   --    words(0) = Session_Id
   --  Reply: Reply_OK,
   --    words(0) = Consent_State'Enum_Rep
   --    words(1) = Approved_Scope_Mask (0 unless Active)
   --    words(2) = Minted_Domain_Word (0 unless Active/Paused)
   --    words(3) = Expires_At_Ms

   --  Op_Agent_Headless_Decision (System_Domain only, for headless KVM CI):
   --    words(0) = Headless_Action'Enum_Rep (1..5)
   --    words(1) = Checked_Scope_Mask (for Approve)
   --    words(2) = Chosen_Lifetime (Lifetime_Kind'Enum_Rep)
   type Headless_Action is
     (Action_Approve,
      Action_Deny,
      Action_Pause,
      Action_Resume,
      Action_Wipe);
   for Headless_Action use
     (Action_Approve => 1,
      Action_Deny    => 2,
      Action_Pause   => 3,
      Action_Resume  => 4,
      Action_Wipe    => 5);

   function Decode_Lifetime
     (Word : Unsigned_64; Default : Lifetime_Kind := TTL_1_Hour) return Lifetime_Kind is
     (case Word is
        when 0 => TTL_15_Min,
        when 1 => TTL_1_Hour,
        when 2 => TTL_Until_Logout,
        when others => Default);

   function Decode_State (Word : Unsigned_64) return Consent_State is
     (case Word is
        when 0 => Idle,
        when 1 => Pending_Consent,
        when 2 => Active,
        when 3 => Paused_Frozen,
        when 4 => Denied,
        when 5 => Revoked_Wiped,
        when others => Idle);
end Agent_Consent_Protocol;
