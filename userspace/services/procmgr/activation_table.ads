------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved async single-flight activation table for procmgr (COMP-001.2,
--  docs/on-demand-components.md): manages Eager, On_Demand, and Per_Caller
--  interface provider instances with strict (interface, CAP_DOMAIN) keying,
--  hard per-domain caps, global RAM budget with LRU eviction of idle headless
--  instances, idle reaping, 1:1 caller-death reaping, and Headless <-> GUI
--  state transitions.
--
--  @description
--  Pure policy core (no I/O, no heap allocation). procmgr.svc performs the
--  actual process spawns, endpoint transfers, shutdown notices, and kills
--  instructed by the typed actions returned here.
--
--  Proved invariants (Well_Formed):
--    * Reserved_RAM_MB is the exact sum of RAM_Ceiling_MB across all active
--      slots and never exceeds RAM_Budget_MB.
--    * No two active Eager/On_Demand slots share the same (Domain, Contract).
--    * Every active Per_Caller slot has Max_Clients = 1, Client_Count <= 1,
--      and is never in Ready_GUI.
--    * Every active slot has Depth <= Max_Activation_Depth, Client_Count <=
--      Max_Clients, and pairwise distinct bound client PIDs.
--    * Per-domain On_Demand and Per_Caller slot counts never exceed their
--      declared ceilings.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Interface_Declarations;
with Interface_Catalog;

package Activation_Table with Pure, SPARK_Mode is
   package ID renames CuBit.Interface_Declarations;
   package IC renames Interface_Catalog;
   use type ID.Interface_Name;
   use type ID.Activation_Kind;
   use type ID.Purity_Class;

   subtype Process_Word is Unsigned_64;
   No_Process : constant Process_Word := 0;

   Max_Slots                 : constant := 32;
   Max_On_Demand_Per_Domain  : constant := 8;
   Max_Per_Caller_Per_Domain : constant := 6;
   Max_Clients_Per_Slot      : constant := 16;

   Default_Activation_Timeout_Ms : constant Unsigned_64 := 3_000;
   Default_Drain_Grace_Ms        : constant Unsigned_64 := 2_000;

   subtype Slot_Count   is Natural range 0 .. Max_Slots;
   subtype Slot_Index   is Positive range 1 .. Max_Slots;
   subtype Client_Count is Natural range 0 .. Max_Clients_Per_Slot;
   subtype Client_Index is Positive range 1 .. Max_Clients_Per_Slot;
   subtype Depth_Value  is Natural range 0 .. IC.Max_Activation_Depth;

   type Client_Array is array (Client_Index) of Process_Word;

   type Slot_State is
     (Dormant,
      Spawning,
      Ready_Headless,
      Ready_GUI,
      Draining,
      Faulted);

   type Slot is record
      State          : Slot_State            := Dormant;
      Domain         : IC.Domain_Word        := IC.Default_Domain;
      Contract       : ID.Interface_Name;
      Provider_Comp  : IC.Component_Index    := 1;
      Provider_PID   : Process_Word          := No_Process;
      Activation     : ID.Activation_Kind    := ID.On_Demand;
      Purity         : ID.Purity_Class       := ID.Pure_Worker;
      Idle_Seconds   : ID.Idle_Seconds_Count := 0;
      RAM_Ceiling_MB : ID.RAM_Ceiling_Count  := 0;
      Max_Clients    : Client_Count          := 1;
      Depth          : Depth_Value           := 0;
      Strip_Network  : Boolean               := False;
      Owner_Caller   : Process_Word          := No_Process;
      Clients        : Client_Array          := [others => No_Process];
      Num_Clients    : Client_Count          := 0;
      Last_Used_Ms   : Unsigned_64           := 0;
      Idle_Since_Ms  : Unsigned_64           := 0;
      Deadline_Ms    : Unsigned_64           := 0;
   end record;

   type Slot_Array is array (Slot_Index) of Slot;

   type Pool is record
      RAM_Budget_MB   : Natural := 128;
      Reserved_RAM_MB : Natural := 0;
      Slots           : Slot_Array := [others => (others => <>)];
   end record;

   function Active (S : Slot) return Boolean is (S.State /= Dormant);

   function Slot_Valid (S : Slot) return Boolean is
     (if S.State = Dormant then
        S.RAM_Ceiling_MB = 0 and then S.Num_Clients = 0
      else
        ID.Valid_Interface_Name (S.Contract)
        and then S.RAM_Ceiling_MB in 1 .. ID.Maximum_RAM_Ceiling_MB
        and then S.Max_Clients in 1 .. Max_Clients_Per_Slot
        and then S.Num_Clients <= S.Max_Clients
        and then (for all C in 1 .. S.Num_Clients => S.Clients (C) /= No_Process)
        and then (for all I in 1 .. S.Num_Clients =>
                    (for all J in 1 .. S.Num_Clients =>
                       (if I /= J then S.Clients (I) /= S.Clients (J))))
        and then (if S.Activation = ID.Per_Caller then
                    S.Max_Clients = 1
                    and then S.State /= Ready_GUI
                    and then S.Owner_Caller /= No_Process));

   function RAM_Sum_Up_To (Slots : Slot_Array; Last : Slot_Count) return Natural is
     (if Last = 0 then 0
      else RAM_Sum_Up_To (Slots, Last - 1) +
           (if Slots (Last).State /= Dormant then Slots (Last).RAM_Ceiling_MB else 0))
   with Subprogram_Variant => (Decreases => Last),
        Pre  => (for all I in 1 .. Last =>
                   Slots (I).RAM_Ceiling_MB <= ID.Maximum_RAM_Ceiling_MB),
        Post => RAM_Sum_Up_To'Result <= Last * ID.Maximum_RAM_Ceiling_MB;

   function Domain_Kind_Count
     (Slots  : Slot_Array;
      Last   : Slot_Count;
      Domain : IC.Domain_Word;
      Kind   : ID.Activation_Kind) return Natural
   is
     (if Last = 0 then 0
      else Domain_Kind_Count (Slots, Last - 1, Domain, Kind) +
           (if Slots (Last).State /= Dormant
              and then Slots (Last).Domain = Domain
              and then Slots (Last).Activation = Kind
            then 1 else 0))
   with Subprogram_Variant => (Decreases => Last),
        Post => Domain_Kind_Count'Result <= Last;

   function Well_Formed (P : Pool) return Boolean is
     (P.RAM_Budget_MB <= IC.Max_RAM_Budget_MB
      and then (for all I in Slot_Index => Slot_Valid (P.Slots (I)))
      and then P.Reserved_RAM_MB = RAM_Sum_Up_To (P.Slots, Max_Slots)
      and then P.Reserved_RAM_MB <= P.RAM_Budget_MB
      and then (for all I in Slot_Index =>
                  (for all J in Slot_Index =>
                     (if I /= J
                        and then Active (P.Slots (I))
                        and then Active (P.Slots (J))
                        and then P.Slots (I).Activation /= ID.Per_Caller
                        and then P.Slots (J).Activation /= ID.Per_Caller
                      then P.Slots (I).Domain /= P.Slots (J).Domain
                           or else P.Slots (I).Contract /= P.Slots (J).Contract)))
      and then (for all I in Slot_Index =>
                  (if Active (P.Slots (I)) then
                     Domain_Kind_Count (P.Slots, Max_Slots, P.Slots (I).Domain, ID.On_Demand)
                       <= Max_On_Demand_Per_Domain
                     and then Domain_Kind_Count (P.Slots, Max_Slots, P.Slots (I).Domain, ID.Per_Caller)
                       <= Max_Per_Caller_Per_Domain)));

   procedure Init (P : out Pool; RAM_Budget_MB : Positive)
   with Pre  => RAM_Budget_MB <= IC.Max_RAM_Budget_MB,
        Post => Well_Formed (P)
                and then P.RAM_Budget_MB = RAM_Budget_MB
                and then P.Reserved_RAM_MB = 0;

   type Bind_Action is
     (Bind_Existing_Ready,
      Coalesce_Spawning,
      Spawn_New,
      Evict_Idle_First,
      Refused_Depth_Limit,
      Refused_Domain_Cap,
      Refused_Slot_Full,
      Refused_RAM_Budget,
      Refused_Max_Clients,
      Refused_Invalid);

   procedure Request_Bind
     (P             : in out Pool;
      Domain        : IC.Domain_Word;
      Provider_Comp : IC.Component_Index;
      Offer         : ID.Offer;
      Caller_PID    : Process_Word;
      Depth         : Natural;
      Strip_Network : Boolean;
      Now_Ms        : Unsigned_64;
      Action        : out Bind_Action;
      Slot_Idx      : out Natural;
      Evict_Slot    : out Natural;
      Evict_PID     : out Process_Word)
   with Pre  => Well_Formed (P)
                and then ID.Valid_Interface_Name (Offer.Contract)
                and then ID.Consistent_Offer (Offer),
        Post => Well_Formed (P)
                and then (if Depth > IC.Max_Activation_Depth then Action = Refused_Depth_Limit)
                and then (if Action in Bind_Existing_Ready | Coalesce_Spawning | Spawn_New then
                            Slot_Idx in Slot_Index
                            and then Active (P.Slots (Slot_Idx))
                            and then P.Slots (Slot_Idx).Domain = Domain
                            and then P.Slots (Slot_Idx).Contract = Offer.Contract)
                and then (if Action = Evict_Idle_First then
                            Evict_Slot in Slot_Index
                            and then P.Slots (Evict_Slot).State = Draining);

   procedure Mark_Spawned
     (P            : in out Pool;
      Slot_Idx     : Slot_Index;
      Provider_PID : Process_Word)
   with Pre  => Well_Formed (P)
                and then P.Slots (Slot_Idx).State = Spawning
                and then Provider_PID /= No_Process,
        Post => Well_Formed (P)
                and then P.Slots (Slot_Idx).Provider_PID = Provider_PID;

   procedure Mark_Ready
     (P            : in out Pool;
      Provider_PID : Process_Word;
      As_GUI       : Boolean;
      Now_Ms       : Unsigned_64;
      Found        : out Boolean;
      Slot_Idx     : out Natural)
   with Pre  => Well_Formed (P) and then Provider_PID /= No_Process,
        Post => Well_Formed (P)
                and then (if Found then
                            Slot_Idx in Slot_Index
                            and then P.Slots (Slot_Idx).Provider_PID = Provider_PID);

   procedure Promote_To_GUI
     (P            : in out Pool;
      Domain       : IC.Domain_Word;
      Contract     : ID.Interface_Name;
      Found        : out Boolean;
      Slot_Idx     : out Natural;
      Provider_PID : out Process_Word)
   with Pre  => Well_Formed (P) and then ID.Valid_Interface_Name (Contract),
        Post => Well_Formed (P)
                and then (if Found then
                            Slot_Idx in Slot_Index
                            and then P.Slots (Slot_Idx).State = Ready_GUI
                            and then P.Slots (Slot_Idx).Domain = Domain);

   procedure Demote_From_GUI
     (P            : in out Pool;
      Provider_PID : Process_Word;
      Now_Ms       : Unsigned_64;
      Found        : out Boolean;
      Should_Drain : out Boolean;
      Slot_Idx     : out Natural)
   with Pre  => Well_Formed (P) and then Provider_PID /= No_Process,
        Post => Well_Formed (P);

   type PID_List is array (Slot_Index) of Process_Word;

   --  Remove Caller_PID from every slot it is bound to. Any Per_Caller worker
   --  owned by Caller_PID is transitioned to Draining and returned in Reap_PIDs
   --  so procmgr stops it immediately (1:1 caller-lifetime binding).
   procedure Disconnect_Client
     (P          : in out Pool;
      Caller_PID : Process_Word;
      Now_Ms     : Unsigned_64;
      Reap_PIDs  : out PID_List;
      Reap_Count : out Slot_Count)
   with Pre  => Well_Formed (P) and then Caller_PID /= No_Process,
        Post => Well_Formed (P);

   procedure Note_Provider_Exit
     (P            : in out Pool;
      Provider_PID : Process_Word;
      Was_Tracked  : out Boolean;
      Had_Waiters  : out Boolean;
      Waiters      : out Client_Array;
      Waiter_Count : out Client_Count)
   with Pre  => Well_Formed (P) and then Provider_PID /= No_Process,
        Post => Well_Formed (P);

   type Tick_Action is
     (Tick_None,
      Tick_Idle_Shutdown,
      Tick_Force_Reap,
      Tick_Spawn_Timeout);

   procedure Tick
     (P            : in out Pool;
      Now_Ms       : Unsigned_64;
      Action       : out Tick_Action;
      Slot_Idx     : out Natural;
      Provider_PID : out Process_Word)
   with Pre  => Well_Formed (P),
        Post => Well_Formed (P);

   function Next_Deadline (P : Pool) return Unsigned_64
   with Pre => Well_Formed (P);

end Activation_Table;
