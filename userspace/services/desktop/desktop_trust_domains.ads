------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Read-only Trust Map cache for Desktop trusted chrome, capture masking,
--  domain-aware clipboard metadata, and ambient cross-domain paste flashes
--  (CTX-001, Slice 4).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Control_ABI;
with Domain_Identities;
with Clipboard_Domain_Policy;
with Desktop_Seat_Policy;

package Desktop_Trust_Domains with SPARK_Mode => Off is
   package DCA renames Domain_Control_ABI;
   package DI  renames Domain_Identities;
   package CDP renames Clipboard_Domain_Policy;
   package DSP renames Desktop_Seat_Policy;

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

   --  Refresh cached Trust Map from procmgr (Op_Domain_List) at most every
   --  Refresh_Interval_Ms, or immediately when Force = True.
   procedure Refresh (Now_Ms : Monotonic_Ms; Force : Boolean := False);

   function Info_Of (Id : DI.Domain_Identity) return Domain_Info;
   function Is_Non_System (Id : DI.Domain_Identity) return Boolean;
   function Is_Shielded (Id : DI.Domain_Identity) return Boolean;
   function Is_Frozen (Id : DI.Domain_Identity) return Boolean;
   function Rank_Of (Id : DI.Domain_Identity) return CDP.Classification_Rank;
   function Accent_Color (Id : DI.Domain_Identity) return Unsigned_32;
   function Label_Text (Id : DI.Domain_Identity) return String;
   --  Compact label for Option A title-bar domain pill (empty for System).
   function Pill_Text (Id : DI.Domain_Identity) return String;

   --  Read-only snapshot for Trust Map / Security Posture UI.
   procedure Snapshot (Entries : out Cached_Array; Count : out Cached_Count);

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
   procedure Exit_Guest (Now_Ms : Monotonic_Ms);

   --  Slice C: Live hwkey.svc status for the compositor Greeter card
   function HWKey_Detected return Boolean;
   function HWKey_Status_Text return String;

end Desktop_Trust_Domains;
