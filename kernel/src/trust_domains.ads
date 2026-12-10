-------------------------------------------------------------------------------
--  CuBit OS
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Trust Domains kernel security state machine (CTX-001): domain forest,
--  Dead-slot bottom-up recycling, lifecycle cascade, hard cross-domain
--  CAP_MEMORY and CAP_ENDPOINT membrane, O(1) epoch revocation, private
--  Shielded Switch_Controller typestate, and 2-state unwinding lemmas.
--
--  @description
--  Pure SPARK, proved at gnatprove level 2 with 0 pragma Assume
--  (tests/trust-domains). Holds no hardware/lock state; kernel glue
--  (Process.Domains, Capability_Transfer, Scheduler) serializes calls under
--  kernel locks and drives hardware CR3/IBPB/VERW/L1D_FLUSH instructions.
--
--  Proved invariants:
--    TD-1  Domain forest acyclicity (strictly increasing Depth from parent
--          to child) and monotonic Shielded hardening along sub-domains;
--    TD-2  Recursive lifecycle cascade: no Active child under Frozen, no
--          Active/Frozen child under Revoking/Dead;
--    TD-3  Cross-domain endpoint admission binds both Sender and Receiver to
--          the endpoint (Request_Flow or Reply_Flow), requires Active domains,
--          matching Domain_Epoch, and Broker or matching Bridge endpoint;
--    TD-4  Global capability-table Membrane_Invariant for BOTH CAP_MEMORY and
--          CAP_ENDPOINT:
--            * non-owner mutable CAP_MEMORY never carries RIGHT_GRANT;
--            * Sealed_Export_RO CAP_MEMORY never carries RIGHT_WRITE;
--            * CAP_ENDPOINT held outside its Owner_Domain is only ever a
--              Broker_Endpoint or a Bridge_Endpoint targeting that holder;
--          Copy and Move transfers both preserve Membrane_Invariant, blocking
--          3rd-domain smuggling even by a broker;
--    TD-5  O(1) Domain_Epoch revocation (calling Begin_Revoke_Subtree)
--          invalidates every endpoint and CAP_MEMORY owned by Root and every
--          domain in its revoked subtree;
--    TD-6  Private Switch_Controller typestate: Commit_Switch statically
--          requires Scrub_Done / L1D_Flush_Done (producible ONLY via
--          Begin_Switch + Record_Scrub_Done) and Can_Coschedule_Siblings;
--    TD-7  2-state Locally_Respects unwinding: intra-domain memory/endpoint
--          transfers in D /= Observer and subtree freezes disjoint from
--          Observer leave Observer's complete domain+cap view identical;
--    TD-8  Safe Dead-slot recycling (Reclaim_Dead_Slot): reclaims Dead slots
--          only when zero non-Unused children reference them (no dangling
--          Parent pointers), preserving monotonic Next_Gen so recycled slots
--          never reissue a prior Domain_Identity.
-------------------------------------------------------------------------------
pragma Ada_2022;
pragma Unevaluated_Use_Of_Old (Allow);
with Capabilities; use Capabilities;
with Domain_Identities; use Domain_Identities;

package Trust_Domains with
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  Domain table geometry
   ---------------------------------------------------------------------------
   Max_Domains : constant := 128;
   type Domain_Slot_Or_None is range 0 .. Max_Domains;
   No_Domain_Slot : constant Domain_Slot_Or_None := 0;
   subtype Domain_Slot is Domain_Slot_Or_None range 1 .. Max_Domains;

   System_Domain_Slot : constant Domain_Slot := 1;

   Max_Depth : constant := 7;
   subtype Domain_Depth is Natural range 0 .. Max_Depth;

   type Domain_Epoch_Value is mod 2 ** 32;
   subtype Domain_Epoch is Domain_Epoch_Value range 1 .. Domain_Epoch_Value'Last;
   Epoch_Limit : constant Domain_Epoch := Domain_Epoch'Last - 1;

   Generation_Limit : constant Domain_Identities.Generation :=
     Domain_Identities.Generation'Last - 1;

   type Domain_State is (Unused, Active, Frozen, Revoking, Dead);

   type Domain_Record is record
      Identity : Domain_Identity := No_Domain;
      Parent   : Domain_Slot_Or_None := No_Domain_Slot;
      Depth    : Domain_Depth := 0;
      State    : Domain_State := Unused;
      Epoch    : Domain_Epoch := 1;
      Shielded : Boolean := False;
      Next_Gen : Domain_Identities.Generation := Domain_Identities.Initial_Generation;
   end record;

   type Domain_Array is array (Domain_Slot) of Domain_Record;

   type Domain_Table is record
      Domains : Domain_Array;
   end record;

   type Subtree_Mask is array (Domain_Slot) of Boolean;

   ---------------------------------------------------------------------------
   --  Forest & lifecycle invariants (TD-1, TD-2, TD-8)
   ---------------------------------------------------------------------------
   function Valid_Record (R : Domain_Record; S : Domain_Slot) return Boolean is
     (R.Next_Gen >= Domain_Identities.Initial_Generation
      and then
      (if R.State = Unused then
          R.Identity = No_Domain
          and then R.Parent = No_Domain_Slot
          and then R.Depth = 0
          and then not R.Shielded
       else
          Slot_Of (R.Identity) = Domain_Identities.Slot (S)
          and then Generation_Of (R.Identity) >= Domain_Identities.Initial_Generation
          and then Generation_Of (R.Identity) < R.Next_Gen
          and then (if R.State in Active | Frozen then R.Epoch <= Epoch_Limit)
          and then (if R.Parent = No_Domain_Slot then R.Depth = 0
                    else R.Parent /= S)));

   function Valid_Edge (T : Domain_Table; S : Domain_Slot) return Boolean is
     (if T.Domains (S).State /= Unused
         and then T.Domains (S).Parent /= No_Domain_Slot
      then
         T.Domains (T.Domains (S).Parent).State /= Unused
         and then T.Domains (T.Domains (S).Parent).Depth < Max_Depth
         and then T.Domains (S).Depth =
                    T.Domains (T.Domains (S).Parent).Depth + 1
         --  TD-1: Shielded only tightens down the forest.
         and then (if T.Domains (T.Domains (S).Parent).Shielded then
                      T.Domains (S).Shielded)
         --  TD-2: Lifecycle cascade.
         and then (if T.Domains (T.Domains (S).Parent).State = Frozen then
                      T.Domains (S).State /= Active)
         and then (if T.Domains (T.Domains (S).Parent).State in Revoking | Dead then
                      T.Domains (S).State not in Active | Frozen));

   function Valid_Table (T : Domain_Table) return Boolean is
     ((for all S in Domain_Slot => Valid_Record (T.Domains (S), S))
      and then (for all S in Domain_Slot => Valid_Edge (T, S)));

   function Subtree_Closed (T : Domain_Table; M : Subtree_Mask) return Boolean is
     (for all S in Domain_Slot =>
        (if T.Domains (S).State /= Unused
            and then T.Domains (S).Parent /= No_Domain_Slot
            and then M (T.Domains (S).Parent)
         then M (S)));

   function Has_Live_Children (T : Domain_Table; Target : Domain_Slot) return Boolean is
     (for some S in Domain_Slot =>
        T.Domains (S).State /= Unused and then T.Domains (S).Parent = Target);

   ---------------------------------------------------------------------------
   --  Domain table operations
   ---------------------------------------------------------------------------
   procedure Init_Table (T : out Domain_Table; System_Shielded : Boolean := False)
   with
      Global => null,
      Post   => Valid_Table (T)
                and then T.Domains (System_Domain_Slot).State = Active
                and then T.Domains (System_Domain_Slot).Identity = System_Domain
                and then T.Domains (System_Domain_Slot).Parent = No_Domain_Slot
                and then T.Domains (System_Domain_Slot).Depth = 0
                and then T.Domains (System_Domain_Slot).Shielded = System_Shielded
                and then (for all S in Domain_Slot =>
                            (if S /= System_Domain_Slot then
                                T.Domains (S).State = Unused));

   type Create_Result is
     (Created,
      Slot_Busy,
      Parent_Invalid,
      Depth_Exceeded,
      Shield_Downgrade,
      Generation_Exhausted);

   --  Create a new Active domain in an Unused slot (fresh or previously
   --  reclaimed via Reclaim_Dead_Slot). Advances Next_Gen monotonically so
   --  recycled slots never reissue any prior Domain_Identity.
   procedure Create_Domain
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Parent      : Domain_Slot_Or_None;
      Shielded    : Boolean;
      Result      : out Create_Result;
      Id          : out Domain_Identity)
   with
      Global => null,
      Pre    => Valid_Table (T),
      Post   => Valid_Table (T)
                and then (for all S in Domain_Slot =>
                            T.Domains (S).Next_Gen >= T'Old.Domains (S).Next_Gen
                            and then T.Domains (S).Epoch = T'Old.Domains (S).Epoch)
                and then (if Result = Created then
                             T.Domains (Target_Slot).State = Active
                             and then T.Domains (Target_Slot).Identity = Id
                             and then Id /= No_Domain
                             and then Slot_Of (Id) = Domain_Identities.Slot (Target_Slot)
                             and then Generation_Of (Id) = T'Old.Domains (Target_Slot).Next_Gen
                             and then T.Domains (Target_Slot).Next_Gen =
                                        T'Old.Domains (Target_Slot).Next_Gen + 1
                             and then T.Domains (Target_Slot).Epoch =
                                        T'Old.Domains (Target_Slot).Epoch
                             and then T.Domains (Target_Slot).Parent = Parent
                             and then T.Domains (Target_Slot).Shielded = Shielded
                             and then (for all S in Domain_Slot =>
                                         (if S /= Target_Slot then
                                             T.Domains (S) = T'Old.Domains (S)))
                          else
                             T = T'Old and then Id = No_Domain);

   type Reclaim_Result is (Reclaimed, Not_Dead, Has_Children);

   --  TD-8: Bottom-up recycling of a Dead slot back to Unused. Refused if any
   --  non-Unused child still references Target_Slot as Parent (no dangling
   --  Parent pointers). Preserves Next_Gen monotonically so future Create_Domain
   --  calls on Target_Slot never collide with any prior Domain_Identity.
   procedure Reclaim_Dead_Slot
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Result      : out Reclaim_Result)
   with
      Global => null,
      Pre    => Valid_Table (T),
      Post   => Valid_Table (T)
                and then (for all S in Domain_Slot =>
                            T.Domains (S).Next_Gen = T'Old.Domains (S).Next_Gen
                            and then T.Domains (S).Epoch = T'Old.Domains (S).Epoch)
                and then (Result = Reclaimed) =
                           (T'Old.Domains (Target_Slot).State = Dead
                            and then not Has_Live_Children (T'Old, Target_Slot))
                and then (if Result = Reclaimed then
                             T.Domains (Target_Slot).State = Unused
                             and then T.Domains (Target_Slot).Identity = No_Domain
                             and then T.Domains (Target_Slot).Next_Gen =
                                        T'Old.Domains (Target_Slot).Next_Gen
                             and then T.Domains (Target_Slot).Epoch =
                                        T'Old.Domains (Target_Slot).Epoch
                             and then (for all S in Domain_Slot =>
                                         (if S /= Target_Slot then
                                             T.Domains (S) = T'Old.Domains (S)))
                          else
                             T = T'Old);

   procedure Collect_Subtree
     (T    : Domain_Table;
      Root : Domain_Slot;
      Mask : out Subtree_Mask)
   with
      Global => null,
      Pre    => Valid_Table (T) and then T.Domains (Root).State /= Unused,
      Post   => Mask (Root)
                and then Subtree_Closed (T, Mask)
                and then (for all S in Domain_Slot =>
                            (if Mask (S) then T.Domains (S).State /= Unused));

   procedure Freeze_Subtree
     (T        : in out Domain_Table;
      Root     : Domain_Slot;
      Affected : out Subtree_Mask)
   with
      Global => null,
      Pre    => Valid_Table (T) and then T.Domains (Root).State in Active | Frozen,
      Post   => Valid_Table (T)
                and then Affected (Root)
                and then Subtree_Closed (T, Affected)
                and then T.Domains (Root).State = Frozen
                and then (for all S in Domain_Slot =>
                            (if Affected (S) then
                                T.Domains (S).State /= Active
                                and then T.Domains (S).Epoch = T'Old.Domains (S).Epoch
                             else
                                T.Domains (S) = T'Old.Domains (S)));

   type Unfreeze_Result is (Unfrozen, Not_Frozen, Parent_Not_Active);

   procedure Unfreeze_Domain
     (T      : in out Domain_Table;
      Target : Domain_Slot;
      Result : out Unfreeze_Result)
   with
      Global => null,
      Pre    => Valid_Table (T),
      Post   => Valid_Table (T)
                and then (if Result = Unfrozen then
                             T'Old.Domains (Target).State = Frozen
                             and then T.Domains (Target).State = Active
                             and then (for all S in Domain_Slot =>
                                         (if S /= Target then
                                             T.Domains (S) = T'Old.Domains (S)))
                          else
                             T = T'Old);

   procedure Begin_Revoke_Subtree
     (T        : in out Domain_Table;
      Root     : Domain_Slot;
      Affected : out Subtree_Mask)
   with
      Global => null,
      Pre    => Valid_Table (T) and then T.Domains (Root).State in Active | Frozen,
      Post   => Valid_Table (T)
                and then Affected (Root)
                and then Subtree_Closed (T, Affected)
                and then T.Domains (Root).State = Revoking
                and then T.Domains (Root).Epoch = T'Old.Domains (Root).Epoch + 1
                and then (for all S in Domain_Slot =>
                            (if Affected (S) then
                                T.Domains (S).State in Revoking | Dead
                                and then (if T'Old.Domains (S).State in Active | Frozen then
                                             T.Domains (S).State = Revoking
                                             and then T.Domains (S).Epoch =
                                                        T'Old.Domains (S).Epoch + 1
                                             and then T.Domains (S).Parent =
                                                        T'Old.Domains (S).Parent
                                          else
                                             T.Domains (S) = T'Old.Domains (S))
                             else
                                T.Domains (S) = T'Old.Domains (S)));

   procedure Finish_Revoke
     (T      : in out Domain_Table;
      Target : Domain_Slot)
   with
      Global => null,
      Pre    => Valid_Table (T) and then T.Domains (Target).State = Revoking,
      Post   => Valid_Table (T)
                and then T.Domains (Target).State = Dead
                and then T.Domains (Target).Epoch = T'Old.Domains (Target).Epoch
                and then (for all S in Domain_Slot =>
                            (if S /= Target then
                                T.Domains (S) = T'Old.Domains (S)));

   ---------------------------------------------------------------------------
   --  Cross-domain endpoint admission & capability membrane (TD-3, TD-4, TD-5)
   ---------------------------------------------------------------------------
   type Endpoint_Kind is (Local_Only, Broker_Endpoint, Bridge_Endpoint);

   type Endpoint_Descriptor is record
      Owner_Domain      : Domain_Slot := System_Domain_Slot;
      Owner_Epoch       : Domain_Epoch := 1;
      Kind              : Endpoint_Kind := Local_Only;
      Bridge_Peer       : Domain_Slot_Or_None := No_Domain_Slot;
      Bridge_Peer_Epoch : Domain_Epoch := 1;
   end record;

   type Flow_Direction is (Request_Flow, Reply_Flow);
   type Cap_Transfer_Mode is (Copy_Cap, Move_Cap);

   function Endpoint_Live (T : Domain_Table; Ep : Endpoint_Descriptor) return Boolean is
     (T.Domains (Ep.Owner_Domain).State = Active
      and then Ep.Owner_Epoch = T.Domains (Ep.Owner_Domain).Epoch);

   --  TD-9: Monotonic / write-once endpoint domain policy transition guard:
   --    * Shared System_Domain endpoints may NEVER be marked Bridge_Endpoint
   --      (shared System services must always be Broker_Endpoint so multiple
   --      non-System domains cannot clobber Bridge_Peer or fail channel wakers);
   --    * Identical (Kind, Bridge_Peer) is idempotent;
   --    * Local_Only may transition once to Broker_Endpoint (No_Domain_Slot)
   --      or Bridge_Endpoint (non-System owner, valid Peer /= No_Domain_Slot);
   --    * Broker_Endpoint can never downgrade to Bridge_Endpoint or Local_Only,
   --      and Bridge_Endpoint can never clobber Bridge_Peer or change kind.
   function Can_Set_Endpoint_Policy
     (Owner_Domain : Domain_Slot;
      Current_Kind : Endpoint_Kind;
      Current_Peer : Domain_Slot_Or_None;
      New_Kind     : Endpoint_Kind;
      New_Peer     : Domain_Slot_Or_None) return Boolean is
     ((case New_Kind is
          when Broker_Endpoint =>
            New_Peer = No_Domain_Slot,
          when Bridge_Endpoint =>
            New_Peer /= No_Domain_Slot and then Owner_Domain /= System_Domain_Slot,
          when Local_Only =>
            False)
      and then
      ((Current_Kind = New_Kind and then Current_Peer = New_Peer)
       or else Current_Kind = Local_Only));

   procedure Apply_Endpoint_Policy
     (Ep             : in out Endpoint_Descriptor;
      New_Kind       : Endpoint_Kind;
      New_Peer       : Domain_Slot_Or_None;
      Applied        : out Boolean;
      New_Peer_Epoch : Domain_Epoch := 1)
   with
      Global => null,
      Post   => Applied = Can_Set_Endpoint_Policy
                            (Ep'Old.Owner_Domain, Ep'Old.Kind, Ep'Old.Bridge_Peer,
                             New_Kind, New_Peer)
                and then Ep.Owner_Domain = Ep'Old.Owner_Domain
                and then Ep.Owner_Epoch = Ep'Old.Owner_Epoch
                and then (if Applied then
                             Ep.Kind = New_Kind
                             and then Ep.Bridge_Peer = New_Peer
                             and then (if Ep'Old.Kind = Local_Only then
                                          Ep.Bridge_Peer_Epoch = New_Peer_Epoch)
                             and then not (Ep.Owner_Domain = System_Domain_Slot
                                           and then Ep.Kind = Bridge_Endpoint)
                             and then (if Ep'Old.Kind = Broker_Endpoint then
                                          Ep.Kind = Broker_Endpoint)
                             and then (if Ep'Old.Kind = Bridge_Endpoint then
                                          Ep.Kind = Bridge_Endpoint
                                          and then Ep.Bridge_Peer = Ep'Old.Bridge_Peer)
                          else
                             Ep = Ep'Old);

   function Can_Call_Endpoint
     (T      : Domain_Table;
      Caller : Domain_Slot;
      Ep     : Endpoint_Descriptor) return Boolean is
     (T.Domains (Caller).State = Active
      and then Endpoint_Live (T, Ep)
      and then (Caller = Ep.Owner_Domain
                or else Ep.Kind = Broker_Endpoint
                or else (Ep.Kind = Bridge_Endpoint
                         and then Ep.Bridge_Peer = Caller
                         and then Ep.Bridge_Peer_Epoch = T.Domains (Caller).Epoch)));

   --  TD-3: Binds BOTH Sender_Domain and Receiver_Domain to Ep!
   --  * Request_Flow (Call/Send): Sender calls Ep owned by Receiver.
   --  * Reply_Flow (Reply): Ep's owner (Sender) replies to an authorized
   --    caller (Receiver).
   function Endpoint_Connects
     (T               : Domain_Table;
      Sender_Domain   : Domain_Slot;
      Receiver_Domain : Domain_Slot;
      Ep              : Endpoint_Descriptor;
      Direction       : Flow_Direction) return Boolean is
     (case Direction is
         when Request_Flow =>
           Ep.Owner_Domain = Receiver_Domain
           and then Can_Call_Endpoint (T, Sender_Domain, Ep),
         when Reply_Flow =>
           Ep.Owner_Domain = Sender_Domain
           and then Can_Call_Endpoint (T, Receiver_Domain, Ep));

   type Memory_Cap is record
      Valid            : Boolean := False;
      Owner_Domain     : Domain_Slot := System_Domain_Slot;
      Owner_Epoch      : Domain_Epoch := 1;
      Sealed_Export_RO : Boolean := False;
      Rights           : CapabilityRights := NO_RIGHTS;
   end record;

   Null_Memory_Cap : constant Memory_Cap := (others => <>);

   type Endpoint_Cap is record
      Valid  : Boolean := False;
      Target : Endpoint_Descriptor := (others => <>);
      Rights : CapabilityRights := NO_RIGHTS;
   end record;

   Null_Endpoint_Cap : constant Endpoint_Cap := (others => <>);

   function Memory_Cap_Live (T : Domain_Table; Cap : Memory_Cap) return Boolean is
     (Cap.Valid
      and then T.Domains (Cap.Owner_Domain).State in Active | Frozen
      and then Cap.Owner_Epoch = T.Domains (Cap.Owner_Domain).Epoch);

   function Memory_Cap_Transferable_Now (T : Domain_Table; Cap : Memory_Cap) return Boolean is
     (Cap.Valid
      and then T.Domains (Cap.Owner_Domain).State = Active
      and then Cap.Owner_Epoch = T.Domains (Cap.Owner_Domain).Epoch);

   --  TD-4 (CAP_MEMORY):
   --  * Sealed_Export_RO NEVER carries RIGHT_WRITE (anywhere).
   --  * Non-sealed CAP_MEMORY held outside Owner_Domain NEVER carries RIGHT_GRANT.
   function Membrane_Cap_Valid (Cap : Memory_Cap; Holder : Domain_Slot) return Boolean is
     (if not Cap.Valid then True
      elsif Cap.Sealed_Export_RO then not Cap.Rights (RIGHT_WRITE)
      elsif Cap.Owner_Domain /= Holder then not Cap.Rights (RIGHT_GRANT)
      else True);

   --  TD-4 (CAP_ENDPOINT):
   --  * A process outside Ep.Owner_Domain may ONLY hold a Broker_Endpoint or a
   --    Bridge_Endpoint specifically targeting Holder (never a peer domain's
   --    Local_Only endpoint or another domain's Bridge_Endpoint).
   function Endpoint_Cap_Valid (Cap : Endpoint_Cap; Holder : Domain_Slot) return Boolean is
     (if not Cap.Valid then True
      elsif Cap.Target.Owner_Domain = Holder then True
      else Cap.Target.Kind = Broker_Endpoint
           or else (Cap.Target.Kind = Bridge_Endpoint
                    and then Cap.Target.Bridge_Peer = Holder));

   type Transfer_Result is
     (Transferred,
      Call_Refused,
      Cap_Stale,
      No_Grant_Right,
      Would_Amplify,
      Third_Domain_Smuggle,
      Write_On_Export_RO,
      Endpoint_Membrane_Refused);

   procedure Transfer_Memory_Cap
     (T               : Domain_Table;
      Sender_Domain   : Domain_Slot;
      Receiver_Domain : Domain_Slot;
      Ep              : Endpoint_Descriptor;
      Direction       : Flow_Direction;
      Mode            : Cap_Transfer_Mode;
      Src             : Memory_Cap;
      Requested       : CapabilityRights;
      Dst             : out Memory_Cap;
      Result          : out Transfer_Result)
   with
      Global => null,
      Pre    => Valid_Table (T)
                and then Membrane_Cap_Valid (Src, Sender_Domain),
      Post   => (if Result = Transferred then
                    Endpoint_Connects (T, Sender_Domain, Receiver_Domain, Ep, Direction)
                    and then Memory_Cap_Transferable_Now (T, Src)
                    and then (if Mode = Copy_Cap then Src.Rights (RIGHT_GRANT))
                    and then isSubsetOf (Requested, Src.Rights)
                    and then Dst.Valid
                    and then Dst.Owner_Domain = Src.Owner_Domain
                    and then Dst.Owner_Epoch = Src.Owner_Epoch
                    and then Dst.Sealed_Export_RO = Src.Sealed_Export_RO
                    and then not Dst.Rights (RIGHT_REVOKE)
                    and then isSubsetOf (Dst.Rights, Requested)
                    and then isSubsetOf (Dst.Rights, Src.Rights)
                    and then Membrane_Cap_Valid (Dst, Receiver_Domain)
                    and then (if Sender_Domain /= Receiver_Domain
                                 and then not Src.Sealed_Export_RO
                              then Src.Owner_Domain = Sender_Domain
                                   and then not Dst.Rights (RIGHT_GRANT))
                    and then (if Src.Sealed_Export_RO then
                                 not Dst.Rights (RIGHT_WRITE))
                 else
                    Dst = Null_Memory_Cap);

   procedure Transfer_Endpoint_Cap
     (T               : Domain_Table;
      Sender_Domain   : Domain_Slot;
      Receiver_Domain : Domain_Slot;
      Ep              : Endpoint_Descriptor;
      Direction       : Flow_Direction;
      Mode            : Cap_Transfer_Mode;
      Src             : Endpoint_Cap;
      Requested       : CapabilityRights;
      Dst             : out Endpoint_Cap;
      Result          : out Transfer_Result)
   with
      Global => null,
      Pre    => Valid_Table (T)
                and then Endpoint_Cap_Valid (Src, Sender_Domain),
      Post   => (if Result = Transferred then
                    Endpoint_Connects (T, Sender_Domain, Receiver_Domain, Ep, Direction)
                    and then Src.Valid
                    and then Endpoint_Live (T, Src.Target)
                    and then (if Mode = Copy_Cap then Src.Rights (RIGHT_GRANT))
                    and then isSubsetOf (Requested, Src.Rights)
                    and then Dst.Valid
                    and then Dst.Target = Src.Target
                    and then not Dst.Rights (RIGHT_REVOKE)
                    and then isSubsetOf (Dst.Rights, Requested)
                    and then isSubsetOf (Dst.Rights, Src.Rights)
                    and then Endpoint_Cap_Valid (Dst, Receiver_Domain)
                 else
                    Dst = Null_Endpoint_Cap);

   ---------------------------------------------------------------------------
   --  Global capability-table Membrane_Invariant & 2-state unwinding (TD-4, TD-7)
   ---------------------------------------------------------------------------
   Max_Model_Processes : constant := 16;
   Max_Model_Slots     : constant := 8;

   type Model_Process is range 1 .. Max_Model_Processes;
   type Model_Cap_Slot is range 1 .. Max_Model_Slots;

   type Process_Domain_Map is array (Model_Process) of Domain_Slot;
   type Global_Mem_Tables is array (Model_Process, Model_Cap_Slot) of Memory_Cap;
   type Global_Ep_Tables is array (Model_Process, Model_Cap_Slot) of Endpoint_Cap;

   type Global_Cap_State is record
      Mem_Caps : Global_Mem_Tables := [others => [others => Null_Memory_Cap]];
      Ep_Caps  : Global_Ep_Tables  := [others => [others => Null_Endpoint_Cap]];
   end record;

   function Membrane_Invariant
     (Proc_Dom : Process_Domain_Map;
      Caps     : Global_Cap_State) return Boolean is
     ((for all P in Model_Process =>
         (for all C in Model_Cap_Slot =>
            Membrane_Cap_Valid (Caps.Mem_Caps (P, C), Proc_Dom (P))))
      and then
      (for all P in Model_Process =>
         (for all C in Model_Cap_Slot =>
            Endpoint_Cap_Valid (Caps.Ep_Caps (P, C), Proc_Dom (P)))));

   procedure Transfer_Memory_Into_Table
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : in out Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Dst_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Result    : out Transfer_Result)
   with
      Global => null,
      Pre    => Valid_Table (T) and then Membrane_Invariant (Proc_Dom, Caps),
      Post   => Membrane_Invariant (Proc_Dom, Caps)
                and then Caps.Ep_Caps = Caps'Old.Ep_Caps
                and then (for all P in Model_Process =>
                            (for all C in Model_Cap_Slot =>
                               (if (P /= Receiver or else C /= Dst_Slot)
                                   and then (P /= Sender or else C /= Src_Slot)
                                then Caps.Mem_Caps (P, C) = Caps'Old.Mem_Caps (P, C))))
                and then (if Result /= Transferred then Caps = Caps'Old)
                and then (if Result = Transferred and then Mode = Move_Cap
                             and then (Sender /= Receiver or else Src_Slot /= Dst_Slot)
                          then Caps.Mem_Caps (Sender, Src_Slot) = Null_Memory_Cap);

   procedure Transfer_Endpoint_Into_Table
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : in out Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Dst_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Result    : out Transfer_Result)
   with
      Global => null,
      Pre    => Valid_Table (T) and then Membrane_Invariant (Proc_Dom, Caps),
      Post   => Membrane_Invariant (Proc_Dom, Caps)
                and then Caps.Mem_Caps = Caps'Old.Mem_Caps
                and then (for all P in Model_Process =>
                            (for all C in Model_Cap_Slot =>
                               (if (P /= Receiver or else C /= Dst_Slot)
                                   and then (P /= Sender or else C /= Src_Slot)
                                then Caps.Ep_Caps (P, C) = Caps'Old.Ep_Caps (P, C))))
                and then (if Result /= Transferred then Caps = Caps'Old)
                and then (if Result = Transferred and then Mode = Move_Cap
                             and then (Sender /= Receiver or else Src_Slot /= Dst_Slot)
                          then Caps.Ep_Caps (Sender, Src_Slot) = Null_Endpoint_Cap);

   --  2-state observer view of a domain across both domain state and all
   --  memory + endpoint capabilities held by processes in Observer (TD-7).
   function Same_Domain_View
     (T1, T2   : Domain_Table;
      C1, C2   : Global_Cap_State;
      Proc_Dom : Process_Domain_Map;
      Observer : Domain_Slot) return Boolean is
     (T1.Domains (Observer) = T2.Domains (Observer)
      and then (for all P in Model_Process =>
                  (if Proc_Dom (P) = Observer then
                      (for all C in Model_Cap_Slot =>
                         C1.Mem_Caps (P, C) = C2.Mem_Caps (P, C)
                         and then C1.Ep_Caps (P, C) = C2.Ep_Caps (P, C)))));

   ---------------------------------------------------------------------------
   --  Private Switch_Controller typestate & Shielded SMT isolation (TD-6)
   ---------------------------------------------------------------------------
   function Is_Shielded (T : Domain_Table; S : Domain_Slot_Or_None) return Boolean is
     (S /= No_Domain_Slot
      and then T.Domains (S).State /= Unused
      and then T.Domains (S).Shielded);

   function Should_Scrub_Switch
     (T          : Domain_Table;
      Prev, Next : Domain_Slot_Or_None) return Boolean is
     (Prev /= No_Domain_Slot
      and then Next /= No_Domain_Slot
      and then Prev /= Next
      and then (Is_Shielded (T, Prev) or else Is_Shielded (T, Next)));

   function Should_Flush_L1D
     (T          : Domain_Table;
      Prev, Next : Domain_Slot_Or_None) return Boolean is
     (Prev /= No_Domain_Slot
      and then Next /= No_Domain_Slot
      and then Prev /= Next
      and then Is_Shielded (T, Prev));

   function Can_Coschedule_Siblings
     (T                    : Domain_Table;
      Sibling_A, Sibling_B : Domain_Slot_Or_None) return Boolean is
     (Sibling_A = No_Domain_Slot
      or else Sibling_B = No_Domain_Slot
      or else Sibling_A = Sibling_B
      or else (not Is_Shielded (T, Sibling_A)
               and then not Is_Shielded (T, Sibling_B)));

   --  Private typestate witness: callers CANNOT forge Scrub_Done or
   --  L1D_Flush_Done directly; only Begin_Switch + Record_Scrub_Done can
   --  satisfy Commit_Switch's precondition.
   type CPU_Switch_State is private;
   Initial_Switch_State : constant CPU_Switch_State;

   function Current_Domain (S : CPU_Switch_State) return Domain_Slot_Or_None;
   function Pending_Next (S : CPU_Switch_State) return Domain_Slot_Or_None;
   function Switch_In_Progress (S : CPU_Switch_State) return Boolean;
   function Scrub_Satisfied (S : CPU_Switch_State) return Boolean;
   function L1D_Flush_Satisfied (S : CPU_Switch_State) return Boolean;

   procedure Begin_Switch
     (T    : Domain_Table;
      S    : in out CPU_Switch_State;
      Next : Domain_Slot)
   with
      Global => null,
      Pre    => Valid_Table (T)
                and then T.Domains (Next).State = Active
                and then not Switch_In_Progress (S),
      Post   => Current_Domain (S) = Current_Domain (S'Old)
                and then Pending_Next (S) = Next
                and then Switch_In_Progress (S)
                and then Scrub_Satisfied (S) =
                           not Should_Scrub_Switch (T, Current_Domain (S'Old), Next)
                and then L1D_Flush_Satisfied (S) =
                           not Should_Flush_L1D (T, Current_Domain (S'Old), Next);

   --  Called exclusively by the trusted Perform_Scrub assembly wrapper after
   --  executing IBPB + VERW (and L1D_FLUSH when Did_L1D_Flush is True).
   procedure Record_Scrub_Done
     (S             : in out CPU_Switch_State;
      Did_L1D_Flush : Boolean)
   with
      Global => null,
      Pre    => Switch_In_Progress (S),
      Post   => Current_Domain (S) = Current_Domain (S'Old)
                and then Pending_Next (S) = Pending_Next (S'Old)
                and then Switch_In_Progress (S)
                and then Scrub_Satisfied (S)
                and then L1D_Flush_Satisfied (S) =
                           (L1D_Flush_Satisfied (S'Old) or else Did_L1D_Flush);

   procedure Commit_Switch
     (T              : Domain_Table;
      S              : in out CPU_Switch_State;
      Sibling_Domain : Domain_Slot_Or_None)
   with
      Global => null,
      Pre    => Valid_Table (T)
                and then Switch_In_Progress (S)
                and then Pending_Next (S) /= No_Domain_Slot
                and then T.Domains (Pending_Next (S)).State = Active
                and then (if Should_Scrub_Switch (T, Current_Domain (S), Pending_Next (S)) then
                             Scrub_Satisfied (S))
                and then (if Should_Flush_L1D (T, Current_Domain (S), Pending_Next (S)) then
                             L1D_Flush_Satisfied (S))
                and then Can_Coschedule_Siblings (T, Pending_Next (S), Sibling_Domain),
      Post   => Current_Domain (S) = Pending_Next (S'Old)
                and then Pending_Next (S) = No_Domain_Slot
                and then not Switch_In_Progress (S)
                and then not Scrub_Satisfied (S)
                and then not L1D_Flush_Satisfied (S);

   ---------------------------------------------------------------------------
   --  Ghost Security Lemmas (actually executing the state transitions!)
   ---------------------------------------------------------------------------

   --  TD-4: Under Membrane_Invariant, a broker in B /= Owner holding Owner's
   --  mutable CAP_MEMORY can NEVER transfer it (Copy OR Move) to Victim in C /= B.
   procedure Lemma_No_Third_Domain_Smuggling
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : Global_Cap_State;
      Broker    : Model_Process;
      Victim    : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Dst       : out Memory_Cap;
      Result    : out Transfer_Result)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Table (T)
                and then Membrane_Invariant (Proc_Dom, Caps)
                and then Caps.Mem_Caps (Broker, Src_Slot).Valid
                and then not Caps.Mem_Caps (Broker, Src_Slot).Sealed_Export_RO
                and then Caps.Mem_Caps (Broker, Src_Slot).Owner_Domain /= Proc_Dom (Broker)
                and then Proc_Dom (Broker) /= Proc_Dom (Victim),
      Post   => Result /= Transferred and then Dst = Null_Memory_Cap;

   --  TD-4: Under Membrane_Invariant, a Local_Only endpoint owned by Owner
   --  can NEVER be transferred into a different domain Receiver /= Owner.
   procedure Lemma_No_Local_Endpoint_Leak
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Dst       : out Endpoint_Cap;
      Result    : out Transfer_Result)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Table (T)
                and then Membrane_Invariant (Proc_Dom, Caps)
                and then Caps.Ep_Caps (Sender, Src_Slot).Valid
                and then Caps.Ep_Caps (Sender, Src_Slot).Target.Kind = Local_Only
                and then Caps.Ep_Caps (Sender, Src_Slot).Target.Owner_Domain /= Proc_Dom (Receiver),
      Post   => Result /= Transferred and then Dst = Null_Endpoint_Cap;

   --  TD-5: Actually calls Begin_Revoke_Subtree (T, Root, Affected) and proves
   --  that BOTH Root and any direct Active/Frozen Child of Root have their
   --  prior-epoch endpoints and CAP_MEMORY immediately invalidated in O(1).
   procedure Lemma_Revoke_Invalidates_Root_And_Child
     (T        : in out Domain_Table;
      Root     : Domain_Slot;
      Child    : Domain_Slot;
      Ep_Root  : Endpoint_Descriptor;
      Ep_Child : Endpoint_Descriptor;
      Cap_Root : Memory_Cap;
      Cap_Child : Memory_Cap;
      Affected : out Subtree_Mask)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Table (T)
                and then T.Domains (Root).State in Active | Frozen
                and then T.Domains (Child).State in Active | Frozen
                and then T.Domains (Child).Parent = Root
                and then Ep_Root.Owner_Domain = Root
                and then Ep_Root.Owner_Epoch = T.Domains (Root).Epoch
                and then Ep_Child.Owner_Domain = Child
                and then Ep_Child.Owner_Epoch = T.Domains (Child).Epoch
                and then Cap_Root.Valid
                and then Cap_Root.Owner_Domain = Root
                and then Cap_Root.Owner_Epoch = T.Domains (Root).Epoch
                and then Cap_Child.Valid
                and then Cap_Child.Owner_Domain = Child
                and then Cap_Child.Owner_Epoch = T.Domains (Child).Epoch,
      Post   => Valid_Table (T)
                and then Affected (Root)
                and then Affected (Child)
                and then not Endpoint_Live (T, Ep_Root)
                and then not Endpoint_Live (T, Ep_Child)
                and then not Memory_Cap_Live (T, Cap_Root)
                and then not Memory_Cap_Live (T, Cap_Child);

   --  TD-8: Recycling a Dead slot via Reclaim_Dead_Slot + Create_Domain NEVER
   --  reissues the prior Domain_Identity of that slot.
   procedure Lemma_Recycle_Never_Reissues_Identity
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Parent      : Domain_Slot_Or_None;
      Shielded    : Boolean;
      Prior_Id    : out Domain_Identity;
      Rec_Res     : out Reclaim_Result;
      Cre_Res     : out Create_Result;
      New_Id      : out Domain_Identity)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Table (T)
                and then T.Domains (Target_Slot).State = Dead
                and then not Has_Live_Children (T, Target_Slot),
      Post   => Valid_Table (T)
                and then Rec_Res = Reclaimed
                and then (if Cre_Res = Created then New_Id /= Prior_Id);

   --  SEC-027.6 (C10): Revoking and recycling Target_Slot preserves monotonic
   --  Epoch across Dead -> Unused -> Active, so stale endpoints, bridges
   --  targeting Target_Slot, and CAP_MEMORY from the prior life NEVER revive.
   procedure Lemma_Recycle_Never_Revives_Stale_Bridge_Or_Cap
     (T           : in out Domain_Table;
      Target_Slot : Domain_Slot;
      Parent      : Domain_Slot_Or_None;
      Shielded    : Boolean;
      Prior_Ep    : Endpoint_Descriptor;
      Prior_Br    : Endpoint_Descriptor;
      Prior_Cap   : Memory_Cap;
      Affected    : out Subtree_Mask;
      Rec_Res     : out Reclaim_Result;
      Cre_Res     : out Create_Result;
      New_Id      : out Domain_Identity)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Table (T)
                and then Target_Slot /= System_Domain_Slot
                and then T.Domains (Target_Slot).State in Active | Frozen
                and then not Has_Live_Children (T, Target_Slot)
                and then Prior_Ep.Owner_Domain = Target_Slot
                and then Prior_Ep.Owner_Epoch = T.Domains (Target_Slot).Epoch
                and then Prior_Br.Kind = Bridge_Endpoint
                and then Prior_Br.Owner_Domain /= Target_Slot
                and then Prior_Br.Bridge_Peer = Target_Slot
                and then Prior_Br.Bridge_Peer_Epoch = T.Domains (Target_Slot).Epoch
                and then Prior_Cap.Valid
                and then Prior_Cap.Owner_Domain = Target_Slot
                and then Prior_Cap.Owner_Epoch = T.Domains (Target_Slot).Epoch,
      Post   => Valid_Table (T)
                and then Affected (Target_Slot)
                and then Rec_Res = Reclaimed
                and then not Endpoint_Live (T, Prior_Ep)
                and then not Can_Call_Endpoint (T, Target_Slot, Prior_Br)
                and then not Memory_Cap_Live (T, Prior_Cap);

   --  TD-7: Locally_Respects unwinding — intra-domain memory/endpoint transfer
   --  in domain D /= Observer leaves Observer's complete view identical.
   procedure Lemma_Locally_Respects_Transfer
     (T         : Domain_Table;
      Proc_Dom  : Process_Domain_Map;
      Caps      : in out Global_Cap_State;
      Sender    : Model_Process;
      Receiver  : Model_Process;
      Observer  : Domain_Slot;
      Ep        : Endpoint_Descriptor;
      Direction : Flow_Direction;
      Mode      : Cap_Transfer_Mode;
      Src_Slot  : Model_Cap_Slot;
      Dst_Slot  : Model_Cap_Slot;
      Requested : CapabilityRights;
      Result    : out Transfer_Result)
   with
      Ghost,
      Global => null,
      Pre    => Valid_Table (T)
                and then Membrane_Invariant (Proc_Dom, Caps)
                and then Proc_Dom (Sender) = Proc_Dom (Receiver)
                and then Proc_Dom (Receiver) /= Observer,
      Post   => Same_Domain_View (T, T, Caps'Old, Caps, Proc_Dom, Observer);

private
   type CPU_Switch_State is record
      Current        : Domain_Slot_Or_None := No_Domain_Slot;
      Next           : Domain_Slot_Or_None := No_Domain_Slot;
      In_Progress    : Boolean := False;
      Scrub_Done     : Boolean := False;
      L1D_Flush_Done : Boolean := False;
   end record;

   Initial_Switch_State : constant CPU_Switch_State := (others => <>);

   function Current_Domain (S : CPU_Switch_State) return Domain_Slot_Or_None is (S.Current);
   function Pending_Next (S : CPU_Switch_State) return Domain_Slot_Or_None is (S.Next);
   function Switch_In_Progress (S : CPU_Switch_State) return Boolean is (S.In_Progress);
   function Scrub_Satisfied (S : CPU_Switch_State) return Boolean is (S.Scrub_Done);
   function L1D_Flush_Satisfied (S : CPU_Switch_State) return Boolean is (S.L1D_Flush_Done);

end Trust_Domains;
