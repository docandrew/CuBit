------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Read-only Trust Map cache for Desktop trusted chrome, capture masking,
--  domain-aware clipboard metadata, and ambient cross-domain paste flashes
--  (CTX-001, Slice 4). All background refreshes and async interactive IPC run
--  on Desktop_Async_Worker signaling Desktop_Async_Worker.Worker_Wake_Badge
--  (16#0100#).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Control_ABI;
with Domain_Identities;
with Clipboard_Domain_Policy;
with Desktop_Async_Worker;
with Desktop_Seat_Policy;

package Desktop_Trust_Domains with SPARK_Mode => Off is
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   package CDP renames Clipboard_Domain_Policy;
   package DSP renames Desktop_Seat_Policy;

   Worker_Wake_Badge : constant Unsigned_64 :=
     Desktop_Async_Worker.Worker_Wake_Badge;

   Max_Cached_Domains : constant := 64;
   subtype Cached_Count is Natural range 0 .. Max_Cached_Domains;
   subtype Cached_Index is Cached_Count range 1 .. Max_Cached_Domains;
   type Cached_Array is array (Cached_Index) of DCA.Trust_Map_Entry;

   type Domain_Info is record
      Known      : Boolean := False;
      Is_System  : Boolean := True;
      Shielded   : Boolean := False;
      Frozen     : Boolean := False;
      Allow_Net  : Boolean := True;
      Allow_LAN  : Boolean := True;
      Rank       : CDP.Classification_Rank := CDP.Unranked_Peer;
      Accent_RGB : Unsigned_32 := 16#0064_748B#;
      Label      : DCA.Label_Text := [others => ' '];
      Label_Len  : DCA.Label_Length := 0;
   end record;

   subtype Monotonic_Ms is DCA.Monotonic_Ms;

   procedure Start_Worker;
   procedure Stop_Worker;
   function Has_Ready return Boolean;
   function Take_Update return Boolean;

   --  Queue an asynchronous Trust Map / HWKey refresh (non-blocking on caller).
   procedure Refresh (Now_Ms : Monotonic_Ms; Force : Boolean := False);

   function Info_Of (Id : DI.Domain_Identity) return Domain_Info;
   function Is_Non_System (Id : DI.Domain_Identity) return Boolean;
   function Default_Desktop_Zone return DI.Domain_Identity;
   function Needs_Boundary_Chrome (Id : DI.Domain_Identity) return Boolean;
   function Is_Shielded (Id : DI.Domain_Identity) return Boolean;
   function Is_Frozen (Id : DI.Domain_Identity) return Boolean;
   function Rank_Of (Id : DI.Domain_Identity) return CDP.Classification_Rank;
   function Accent_Color (Id : DI.Domain_Identity) return Unsigned_32;
   function Label_Text (Id : DI.Domain_Identity) return String;
   --  Compact label for Option A title-bar domain pill (empty for System).
   function Pill_Text (Id : DI.Domain_Identity) return String;

   --  Read-only snapshot for Trust Map / Security Posture UI.
   procedure Snapshot (Entries : out Cached_Array; Count : out Cached_Count);

   --  Live non-System, non-Frozen user Zones available as explicit launch
   --  targets from the Desktop Apps menu ("Open in Zone").
   function Find_Zone_By_Label (Label : String) return DI.Domain_Identity;
   function Default_Zone_For_Category (Category_Name : String) return DI.Domain_Identity;
   function Launchable_Zone_Count return Natural;
   procedure Launchable_Zone_At
     (Index    : Positive;
      Id       : out DI.Domain_Identity;
      Label    : out DCA.Label_Text;
      Len      : out DCA.Label_Length;
      Accent   : out Unsigned_32;
      Shielded : out Boolean);

   --  Ambient 1.8s non-blocking flash shown in Deskbar after zero-prompt
   --  user-initiated cross-domain Ctrl+V.
   procedure Note_Cross_Paste
     (Source : DI.Domain_Identity;
      Dest   : DI.Domain_Identity;
      Now_Ms : Monotonic_Ms);
   function Flash_Active (Now_Ms : Monotonic_Ms) return Boolean;
   function Flash_Text (Now_Ms : Monotonic_Ms) return String;
   function Flash_Deadline return Monotonic_Ms;
   procedure Clear_Expired_Flash (Now_Ms : Monotonic_Ms; Cleared : out Boolean);

   --  Slice B: Desktop Seat, Lock/Greeter, Subtree Filtering & Ephemeral Guest
   function Root_Of (Id : DI.Domain_Identity) return DI.Domain_Identity;
   function Is_Locked return Boolean;
   function Is_Guest_Active return Boolean;
   function Active_Seat_Root return DI.Domain_Identity;
   function Surface_Visible (Owner_Domain : DI.Domain_Identity) return Boolean;
   function Clipboard_Permitted
     (Src_Domain : DI.Domain_Identity;
      Dst_Domain : DI.Domain_Identity) return Boolean;
   function Seat_Chip_Text return String;
   function Seat_Chip_Color return Unsigned_32;

   procedure Lock_Seat;
   procedure Unlock_Owner (Now_Ms : Monotonic_Ms);
    procedure Enter_Guest (Now_Ms : Monotonic_Ms; OK : out Boolean);
   procedure Request_Enter_Guest (Now_Ms : Monotonic_Ms);
   function Enter_Guest_Ready return Boolean;
   procedure Take_Enter_Guest (OK : out Boolean);
   procedure Exit_Guest (Now_Ms : Monotonic_Ms);

   --  Slice C: Live hwkey.svc status, PIN unlock, & Reverse-TOTP OS proof
   type PIN_Unlock_Outcome is
     (PIN_Unlocked_HWKey,
      PIN_Unlocked_Local_Fallback,
      PIN_Denied_Bad_PIN,
      PIN_Denied_Blocked,
      PIN_Not_Set,
      PIN_Denied_Not_Enrolled,
      PIN_Error);

   function HWKey_Detected return Boolean;
   function HWKey_Has_FIDO2 return Boolean;
   function HWKey_Has_PIV return Boolean;
   function HWKey_Enrolled_Count return Natural;
   function HWKey_Status_Text return String;
   function HWKey_Honest_Note return String;

   procedure Unlock_Owner_With_PIN
     (Now_Ms       : Monotonic_Ms;
      PIN          : String;
      Outcome      : out PIN_Unlock_Outcome;
      Retries_Left : out Natural);

   procedure Request_Unlock_Owner_With_PIN
     (Now_Ms : Monotonic_Ms;
      PIN    : String);
   function Unlock_Owner_Ready return Boolean;
   procedure Take_Unlock_Owner
     (Outcome      : out PIN_Unlock_Outcome;
      Retries_Left : out Natural);

   --  Mutual OS -> User anti-phishing verification (Reverse-TOTP from hwkey.svc).
   procedure Refresh_OS_Verify (Now_Ms : Monotonic_Ms; Force : Boolean := False);
   function OS_Verify_Available return Boolean;
   function OS_Verify_Paired return Boolean;
   function OS_Verify_Code_Text return String;
   function OS_Verify_Seconds_Left return Natural;

   --  One-time OS Verification Seal pairing (System_Domain / Local Owner only).
   procedure Begin_OS_Seal_Pair
     (Use_SHA1    : Boolean;
      Base32_Seed : out String;
      Seed_Len    : out Natural;
      OK          : out Boolean);
   procedure Request_Begin_OS_Seal_Pair (Use_SHA1 : Boolean);
   function Begin_OS_Seal_Pair_Ready return Boolean;
   procedure Take_Begin_OS_Seal_Pair
     (Base32_Seed : out String;
      Seed_Len    : out Natural;
      OK          : out Boolean);
   procedure Refresh_Pending_OS_Seal (Now_Ms : Monotonic_Ms; Force : Boolean := False);
   function Pending_OS_Seal_Available return Boolean;
   function Pending_OS_Seal_Code_Text return String;
   function Pending_OS_Seal_Seconds_Left return Natural;
   procedure Confirm_OS_Seal_Pair (Now_Ms : Monotonic_Ms; OK : out Boolean);
   procedure Request_Confirm_OS_Seal_Pair (Now_Ms : Monotonic_Ms);
   function Confirm_OS_Seal_Pair_Ready return Boolean;
   procedure Take_Confirm_OS_Seal_Pair (OK : out Boolean);
   procedure Cancel_OS_Seal_Pair;

   --  5-W Effective Authority inspection (CTX-002.6): query procmgr for any
   --  window's live Who/Where/When/What/Why snapshot.
   procedure Query_Authority
     (PID    : Unsigned_64;
      Domain : DI.Domain_Identity;
      Snap   : out DCA.Authority_Snapshot;
      OK     : out Boolean);

   procedure Request_Query_Authority
     (PID    : Unsigned_64;
      Domain : DI.Domain_Identity);
   function Query_Authority_Ready return Boolean;
   procedure Take_Authority
     (Snap : out DCA.Authority_Snapshot;
      OK   : out Boolean);

   function Principal_Name (Kind : Unsigned_8) return String;
   function Auth_Level_Name (Level : Unsigned_8) return String;
   function Presence_Name (Pres : Unsigned_8) return String;
   function Network_Summary (Snap : DCA.Authority_Snapshot) return String;
   function Roles_Summary (Mask : Unsigned_32) return String;
   function Age_Summary (Started_Ms, Now_Ms : Unsigned_64) return String;

end Desktop_Trust_Domains;
