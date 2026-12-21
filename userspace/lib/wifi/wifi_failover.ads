------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Multi-BSSID candidate selection and bounded retry backoff policy for
--  wifi.svc (NET-005.2).
--
--  @description
--  Pure SPARK state machine: tracks a bounded penalty table of BSSIDs that
--  recently refused or timed out authentication/association, picks the
--  strongest unpenalized BSSID matching the target SSID first, and bounds
--  total join attempts per user request so transient AP refusals fail over
--  to healthy mesh/multi-AP BSSIDs without looping forever or discarding
--  valid passphrases.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Net_Link;
with CuBit.Wifi_Control;
with CuBit.Wifi_Scan;
with Wifi_MLME;

package Wifi_Failover with Pure, SPARK_Mode is
   package NL renames CuBit.Net_Link;
   package C  renames CuBit.Wifi_Control;
   package WS renames CuBit.Wifi_Scan;
   package M  renames Wifi_MLME;

   use type NL.Hardware_Address;
   use type C.SSID;
   use type WS.Signal_dBm;
   use type M.Failure;

   Max_Penalties            : constant := 16;
   Max_Attempts             : constant := 6;
   Cooldown_Ms              : constant M.Milliseconds := 20_000;
   Base_Backoff_Ms          : constant M.Milliseconds := 1_000;
   Max_Reconnect_Backoff_Ms : constant M.Milliseconds := 30_000;

   subtype Penalty_Count is Natural range 0 .. Max_Penalties;
   subtype Penalty_Index is Positive range 1 .. Max_Penalties;
   subtype Attempt_Count is Natural range 0 .. Max_Attempts;

   type Penalty_Entry is record
      Used     : Boolean := False;
      BSSID    : NL.Hardware_Address := NL.No_Address;
      Until_Ms : M.Milliseconds := 0;
   end record;

   type Penalty_Table is array (Penalty_Index) of Penalty_Entry;

   type Policy is record
      Active        : Boolean := False;
      Desired       : Boolean := False;
      Was_Connected : Boolean := False;
      Target        : C.SSID;
      Attempts      : Attempt_Count := 0;
      Backoffs      : Attempt_Count := 0;
      Backoff_Until : M.Milliseconds := 0;
      Penalties     : Penalty_Table := [others => <>];
   end record;

   Initial : constant Policy := (others => <>);

   type Next_Action is (Give_Up, Retry_Now, Wait_Backoff);

   function Retryable (Reason : M.Failure; Reached_Handshake : Boolean) return Boolean is
     (case Reason is
        when M.Authentication_Refused | M.Authentication_Timeout |
             M.Association_Refused | M.Association_Timeout => True,
        when M.Deauthenticated | M.Disassociated => not Reached_Handshake,
        when M.None | M.Handshake_Failed | M.Handshake_Timeout | M.Left => False);

   function Matches (E : WS.BSS_Entry; S : C.SSID) return Boolean is
     (E.Length = S.Length and then (for all I in 1 .. S.Length => E.SSID (I) = S.Octets (I)));

   function Is_Penalized (P : Policy; BSSID : NL.Hardware_Address; Now : M.Milliseconds)
     return Boolean;

   procedure Begin_Join (P : in out Policy; SSID : C.SSID)
   with Post => P.Active and then P.Desired and then not P.Was_Connected
                and then P.Attempts = 1 and then P.Backoffs = 0 and then P.Backoff_Until = 0;

   procedure Note_Connected (P : in out Policy)
   with Post => not P.Active and then P.Desired and then P.Was_Connected
                and then P.Attempts = 0 and then P.Backoff_Until = 0;

   procedure Cancel (P : in out Policy)
   with Post => not P.Active and then not P.Desired and then not P.Was_Connected
                and then P.Attempts = 0 and then P.Backoff_Until = 0;

   --  A previously-connected station dropped unexpectedly (e.g. AP
   --  disassociation / deauthentication): keep honoring the user's wish to
   --  stay connected unless Reason = Left or Desired is cleared.
   procedure Note_Disconnected
     (P                   : in out Policy;
      Failed_BSSID        : NL.Hardware_Address;
      Reason              : M.Failure;
      Has_Fresh_Candidate : Boolean;
      Now                 : M.Milliseconds;
      Action              : out Next_Action)
   with Post =>
     (if not P'Old.Desired or else Reason = M.Left
      then Action = Give_Up and then not P.Active and then not P.Desired
      elsif Action = Retry_Now then P.Active and then P.Backoff_Until = 0 and then P.Desired
      elsif Action = Wait_Backoff then P.Active and then P.Backoff_Until > 0 and then P.Desired);

   --  Schedule a bounded exponential reconnect backoff when a desired
   --  previously-connected SSID is temporarily absent from the scan table.
   procedure Schedule_Reconnect_Backoff
     (P   : in out Policy;
      Now : M.Milliseconds)
   with Pre  => P.Desired and then P.Was_Connected,
        Post => P.Active and then P.Desired and then P.Was_Connected
                and then P.Backoff_Until > 0;

   procedure Penalize (P : in out Policy; BSSID : NL.Hardware_Address; Now : M.Milliseconds)
   with Post => P.Active = P'Old.Active
                and then P.Desired = P'Old.Desired
                and then P.Was_Connected = P'Old.Was_Connected
                and then P.Target = P'Old.Target
                and then P.Attempts = P'Old.Attempts
                and then P.Backoffs = P'Old.Backoffs
                and then P.Backoff_Until = P'Old.Backoff_Until;

   --  Pick the strongest matching BSSID in Scan for SSID, preferring one not
   --  currently penalized. If all matching BSSIDs are penalized, falls back to
   --  the strongest matching BSSID and sets Was_Penalized => True.
   procedure Select_Candidate
     (P             : Policy;
      Scan          : WS.Scan_Result;
      SSID          : C.SSID;
      Now           : M.Milliseconds;
      Found         : out Boolean;
      Index         : out Natural;
      Was_Penalized : out Boolean)
   with Pre  => WS.Normal (Scan),
        Post => (if Found then Index in 1 .. Scan.Summary.Count else Index = 0);

   --  Record a failed attempt on Failed_BSSID and decide whether to fail over
   --  immediately to another unpenalized BSSID, wait for bounded backoff, or
   --  stop and report the failure.
   procedure Note_Failure
     (P                   : in out Policy;
      Failed_BSSID        : NL.Hardware_Address;
      Reason              : M.Failure;
      Reached_Handshake   : Boolean;
      Has_Fresh_Candidate : Boolean;
      Now                 : M.Milliseconds;
      Action              : out Next_Action)
   with Post => (if Action = Give_Up then not P.Active)
                and then (if Action = Retry_Now then P.Active and then P.Backoff_Until = 0)
                and then (if Action = Wait_Backoff then P.Active and then P.Backoff_Until > 0);

   function Backoff_Ready (P : Policy; Now : M.Milliseconds) return Boolean is
     (P.Active and then P.Backoff_Until /= 0 and then Now >= P.Backoff_Until);

   procedure Clear_Backoff (P : in out Policy)
   with Post => P.Backoff_Until = 0;

end Wifi_Failover;
