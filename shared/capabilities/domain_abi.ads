------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domain kernel object call ABI (CTX-001, Domain_ABI): SYSCALL_CALL
--  labels, flags, and outcomes on a CAP_DOMAIN handle (0 new syscalls).
--
--  @description
--  Shared by the kernel (Process.Domains, Kernel_Object_Calls) and userspace
--  (procmgr, domain-membrane-probe). Invoking CAP_DOMAIN via SYSCALL_CALL
--  always replies with Outcome_Word in words(0).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Domain_ABI with
   Pure,
   SPARK_Mode => On
is
   --  Call labels on CAP_DOMAIN (disjoint from Endpoint/Memory/Process/VM).
   Create_Label        : constant Unsigned_32 := 16#0000_D001#;
   Bind_Process_Label  : constant Unsigned_32 := 16#0000_D002#;
   Freeze_Label        : constant Unsigned_32 := 16#0000_D003#;
   Unfreeze_Label      : constant Unsigned_32 := 16#0000_D004#;
   Revoke_Label        : constant Unsigned_32 := 16#0000_D005#;
   Mark_Broker_Label   : constant Unsigned_32 := 16#0000_D006#;
   Create_Bridge_Label : constant Unsigned_32 := 16#0000_D007#;
   Inspect_Label       : constant Unsigned_32 := 16#0000_D008#;
   --  CTX-001 (Slice 4): Read-only Shielded switch/scrub/SMT telemetry.
   --  Reply: words(1)=Scrub_Count, words(2)=L1D_Flush_Count,
   --  words(3)=Pack_Stats_Caps (IBPB/MD_CLEAR/L1D_FLUSH, SMT pairs, defer count).
   Stats_Label         : constant Unsigned_32 := 16#0000_D009#;

   --  Create_Label flags (words(1)).
   type Create_Flags is mod 2 ** 64;
   No_Flags      : constant Create_Flags := 0;
   Flag_Shielded : constant Create_Flags := 1;

   --  Outcome codes returned in reply words(0).
   type Outcome is
     (Done,
      Not_Authorized,
      Invalid_Label,
      Invalid_Domain,
      Domain_Full,
      Parent_Invalid,
      Depth_Exceeded,
      Shield_Downgrade,
      Generation_Exhausted,
      Not_Frozen,
      Parent_Not_Active,
      Invalid_Target,
      Already_Started,
      Invalid_Endpoint,
      Policy_Conflict);
   for Outcome use
     (Done                 => 0,
      Not_Authorized       => 1,
      Invalid_Label        => 2,
      Invalid_Domain       => 3,
      Domain_Full          => 4,
      Parent_Invalid       => 5,
      Depth_Exceeded       => 6,
      Shield_Downgrade     => 7,
      Generation_Exhausted => 8,
      Not_Frozen           => 9,
      Parent_Not_Active    => 10,
      Invalid_Target       => 11,
      Already_Started      => 12,
      Invalid_Endpoint     => 13,
      Policy_Conflict      => 14);

   function Outcome_Word (O : Outcome) return Unsigned_64 is
     (Unsigned_64 (Outcome'Enum_Rep (O)));

   --  Wire representation of kernel domain lifecycle state.
   type Wire_Domain_State is
     (State_Unused,
      State_Active,
      State_Frozen,
      State_Revoking,
      State_Dead);
   for Wire_Domain_State use
     (State_Unused   => 0,
      State_Active   => 1,
      State_Frozen   => 2,
      State_Revoking => 3,
      State_Dead     => 4);

   subtype Wire_Depth is Natural range 0 .. 255;
   type Domain_Epoch is new Unsigned_32;
   subtype SMT_Sibling_Count is Natural range 0 .. 255;
   type SMT_Defer_Count is new Unsigned_32;

   type Inspect_Info is record
      State    : Wire_Domain_State := State_Unused;
      Shielded : Boolean           := False;
      Depth    : Wire_Depth        := 0;
      Epoch    : Domain_Epoch      := 0;
   end record;

   type Stats_Caps is record
      Has_IBPB      : Boolean           := False;
      Has_MD_CLEAR  : Boolean           := False;
      Has_L1D_FLUSH : Boolean           := False;
      SMT_Siblings  : SMT_Sibling_Count := 0;
      SMT_Defers    : SMT_Defer_Count   := 0;
   end record;

   --  Inspect_Label words(2) bitfield packing:
   --    bits  0.. 7 : Wire_Domain_State
   --    bit   8     : Shielded (1 if True)
   --    bits 16..23 : forest Depth
   --    bits 32..63 : Domain_Epoch
   function Pack_Inspect (Info : Inspect_Info) return Unsigned_64 is
     (Unsigned_64 (Wire_Domain_State'Enum_Rep (Info.State))
      or Shift_Left (Unsigned_64 (if Info.Shielded then 1 else 0), 8)
      or Shift_Left (Unsigned_64 (Info.Depth), 16)
      or Shift_Left (Unsigned_64 (Info.Epoch), 32));

   function Unpack_Inspect (Word : Unsigned_64) return Inspect_Info is
     (State =>
        (case Word and 16#FF# is
           when 1 => State_Active,
           when 2 => State_Frozen,
           when 3 => State_Revoking,
           when 4 => State_Dead,
           when others => State_Unused),
      Shielded => (Shift_Right (Word, 8) and 1) /= 0,
      Depth    => Wire_Depth (Shift_Right (Word, 16) and 16#FF#),
      Epoch    => Domain_Epoch (Shift_Right (Word, 32) and 16#FFFF_FFFF#));

   function Pack_Stats_Caps (Caps : Stats_Caps) return Unsigned_64 is
     ((if Caps.Has_IBPB then Unsigned_64 (1) else 0)
      or (if Caps.Has_MD_CLEAR then Unsigned_64 (2) else 0)
      or (if Caps.Has_L1D_FLUSH then Unsigned_64 (4) else 0)
      or Shift_Left (Unsigned_64 (Caps.SMT_Siblings), 8)
      or Shift_Left (Unsigned_64 (Caps.SMT_Defers), 32));

   function Unpack_Stats_Caps (Word : Unsigned_64) return Stats_Caps is
     (Has_IBPB      => (Word and 1) /= 0,
      Has_MD_CLEAR  => (Word and 2) /= 0,
      Has_L1D_FLUSH => (Word and 4) /= 0,
      SMT_Siblings  => SMT_Sibling_Count (Shift_Right (Word, 8) and 16#FF#),
      SMT_Defers    => SMT_Defer_Count (Shift_Right (Word, 32) and 16#FFFF_FFFF#));

end Domain_ABI;
