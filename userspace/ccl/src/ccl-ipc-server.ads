------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Trust-Domain-Gated Server
--
--  Reusable freestanding SPARK server core:
--    * Enforces Trust Domains fail-closed via CuBit.Broker_Domains with an
--      unforgeable Vetted_Caller witness on BOTH DESCRIBE (Op 0) and INVOKE
--      (Op 1..16) -- unapproved, No_Domain, frozen, or revoked domains get
--      Access_Denied with zero metadata leakage.
--    * Enforces Role_Tier (TCB_Hardware = System_Domain only) AND per-domain
--      Role_Bitmask alongside the kernel-stamped capability badge.
--    * Zero runtime descriptor parsing on the server: DESCRIBE returns the
--      role's pre-baked static pure-CCL descriptor string directly.
--    * Validates incoming Arg_Schema and CCL.Objects.Validate against locally
--      pinned bindings before invoking any service handler, and validates
--      outgoing object replies before returning them.
------------------------------------------------------------------------------
pragma Ada_2022;
with Domain_Identities; use Domain_Identities;
with CuBit.Broker_Domains;
with CCL.Host_Values;
with CCL.Objects;
with CCL.IPC.Wire;

package CCL.IPC.Server with
   SPARK_Mode => On
is
   Max_Domains : constant := 16;

   package Domains is new CuBit.Broker_Domains
     (Ceiling        => Role_Ceiling,
      Empty_Ceiling  => Empty_Role_Ceiling,
      Max_Partitions => Max_Domains);

   type Op_Contract is record
      Defined           : Boolean := False;
      Has_Param         : Boolean := False;
      Arg_Kind          : Wire.Payload_Kind := Wire.None_Payload;
      Arg_Text_Limit    : CCL.Host_Values.Text_Length := 0;
      Arg_Binding       : CCL.Objects.Binding;
      Result_Kind       : Wire.Payload_Kind := Wire.Integer_Payload;
      Result_Text_Limit : CCL.Host_Values.Text_Length := 0;
      Result_Binding    : CCL.Objects.Binding;
   end record;

   type Op_Contract_Array is array (Op_Ordinal) of Op_Contract;

   type Role_Definition is record
      Active            : Boolean := False;
      Badge             : Unsigned_64 := 0;
      Tier              : Role_Tier := Standard;
      Descriptor_Len    : Descriptor_Length := 0;
      Descriptor_Text   : String (1 .. MAX_DESCRIPTOR_BYTES) := [others => ' '];
      Op_Total          : Op_Count := 0;
      Operations        : Op_Contract_Array := [others => <>];
      Port_Total        : Port_Count := 0;
      Ports             : Port_Array := [others => <>];
   end record;

   type Role_Array is array (Role_Index) of Role_Definition;

   --  Reserved badge subspace for one-shot peer-to-peer stream splice endpoints
   --  (Outlet_EP -> ATTACH_RING). Disjoint from every registered role badge by
   --  Valid_Server, so a downstream consumer holding an Outlet_EP can NEVER
   --  invoke DESCRIBE, INVOKE, PREPARE_OUTLET, CONNECT_INLET, or UNSPLICE.
   SPLICE_BADGE_MASK   : constant Unsigned_64 := 16#FFFF_0000_0000_0000#;
   SPLICE_BADGE_PREFIX : constant Unsigned_64 := 16#591C_0000_0000_0000#;

   function Is_Splice_Badge (Badge : Unsigned_64) return Boolean is
     ((Badge and SPLICE_BADGE_MASK) = SPLICE_BADGE_PREFIX);

   function Splice_Badge_For (Generation : Unsigned_64) return Unsigned_64 is
     (SPLICE_BADGE_PREFIX or (Generation and 16#0000_FFFF_FFFF_FFFF#))
   with Post => Is_Splice_Badge (Splice_Badge_For'Result)
                and then Splice_Badge_For'Result /= 0;

   --  Trust Domain admission mode:
   --    * Capability_Scoped (default): capability-gated app/service endpoint;
   --      procmgr already enforced Zone ∩ Manifest when minting the badged
   --      capability, so any non-null, non-frozen Trust Domain holding a valid
   --      role badge is transparently admitted (TCB_Hardware remains
   --      System_Domain-only, and explicit Trust_Table ceilings/freezes apply).
   --    * Broker_Ceilings (opt-in for multi-tenant partitioned data brokers
   --      such as logstore.svc): only System_Domain and explicitly configured
   --      Trust_Table partitions are admitted.
   type Admission_Mode is (Capability_Scoped, Broker_Ceilings);

   type Instance is record
      Policy      : Admission_Mode := Capability_Scoped;
      Trust_Table : Domains.Table;
      Role_Total  : Role_Count := 0;
      Roles       : Role_Array := [others => <>];
   end record;

   function Valid_Server (S : Instance) return Boolean is
     (Domains.Valid (S.Trust_Table)
      and then (for all R in Role_Index =>
                  (if R < S.Role_Total then
                      S.Roles (R).Active
                      and then S.Roles (R).Badge /= 0
                      and then not Is_Splice_Badge (S.Roles (R).Badge)
                   else
                      not S.Roles (R).Active)));

   procedure Initialize
     (S      : out Instance;
      Policy : Admission_Mode := Capability_Scoped)
   with Post => Valid_Server (S) and then S.Role_Total = 0 and then S.Policy = Policy;

   --  Register a static service role (badge, tier, pre-baked DESCRIBE text).
   procedure Add_Role
     (S               : in out Instance;
      Badge           : Unsigned_64;
      Tier            : Role_Tier;
      Descriptor_Text : String;
      Role            : out Role_Index;
      Added           : out Boolean)
   with Pre  => Valid_Server (S),
        Post => Valid_Server (S);

   --  Register an operation contract on an existing role (ordinals 1..16).
   procedure Add_Operation
     (S        : in out Instance;
      Role     : Role_Index;
      Contract : Op_Contract;
      Ordinal  : out Op_Ordinal;
      Added    : out Boolean)
   with Pre  => Valid_Server (S) and then Role < S.Role_Total,
        Post => Valid_Server (S);

   --  Register a typed Stream<T> Inlet or Outlet contract on an existing role.
   procedure Add_Port
     (S     : in out Instance;
      Role  : Role_Index;
      Port  : Port_Contract;
      Added : out Boolean)
   with Pre  => Valid_Server (S) and then Role < S.Role_Total,
        Post => Valid_Server (S);

   --  Trust Domain lifecycle management (delegates to proved CuBit.Broker_Domains).
   procedure Set_Domain_Ceiling
     (S      : in out Instance;
      Domain : Domain_Identity;
      Limit  : Role_Ceiling;
      OK     : out Boolean)
   with Pre  => Valid_Server (S),
        Post => Valid_Server (S);

   procedure Freeze_Domain
     (S      : in out Instance;
      Domain : Domain_Identity;
      OK     : out Boolean)
   with Pre  => Valid_Server (S),
        Post => Valid_Server (S);

   procedure Unfreeze_Domain
     (S      : in out Instance;
      Domain : Domain_Identity;
      Found  : out Boolean)
   with Pre  => Valid_Server (S),
        Post => Valid_Server (S);

   procedure Revoke_Domain
     (S      : in out Instance;
      Domain : Domain_Identity;
      Found  : out Boolean;
      Prior  : out Role_Ceiling)
   with Pre  => Valid_Server (S),
        Post => Valid_Server (S);

   --  Fail-closed Trust Domain + Badge + Role_Tier + Role_Bitmask admission.
   procedure Check_Admission
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Role          : out Role_Index;
      Vetted        : out Domains.Vetted_Caller;
      Allowed       : out Boolean)
   with Pre  => Valid_Server (S),
        Post => (if Allowed then
                    Caller_Badge /= 0
                    and then not Is_Splice_Badge (Caller_Badge)
                    and then Caller_Domain /= No_Domain
                    and then not Domains.Is_Frozen (S.Trust_Table, Caller_Domain)
                    and then Role < S.Role_Total
                    and then S.Roles (Role).Active
                    and then S.Roles (Role).Badge = Caller_Badge
                    and then (if S.Policy = Broker_Ceilings then
                                 Domains.Is_Admitted (Vetted)
                                 and then (Domains.Is_System (Vetted)
                                           or else Ceiling_Allows
                                                     (Domains.Ceiling_Of (Vetted),
                                                      S.Roles (Role).Tier,
                                                      Role))
                              else
                                 (Domains.Is_System_Domain (Caller_Domain)
                                  or else S.Roles (Role).Tier /= TCB_Hardware))
                 else not Domains.Is_Admitted (Vetted));

   --  Control-plane splice authorization (PREPARE_OUTLET, CONNECT_INLET,
   --  UNSPLICE): enforces identical admission to DESCRIBE/INVOKE so a one-shot
   --  Outlet_EP splice badge can NEVER invoke control or unsplice operations.
   procedure Validate_Splice_Control
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Allowed       : out Boolean)
   with Pre  => Valid_Server (S),
        Post => (if Allowed then
                    Caller_Badge /= 0
                    and then not Is_Splice_Badge (Caller_Badge)
                    and then Caller_Domain /= No_Domain
                    and then not Domains.Is_Frozen (S.Trust_Table, Caller_Domain));

   --  One-shot peer ring attach authorization (ATTACH_RING): requires the exact
   --  generation-bound Splice_Badge_For (Generation) and an active non-frozen
   --  domain; never accepts control role badges or Generation = 0.
   procedure Validate_Splice_Attach
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Generation    : Unsigned_64;
      Allowed       : out Boolean)
   with Pre  => Valid_Server (S),
        Post => (if Allowed then
                    Caller_Domain /= No_Domain
                    and then not Domains.Is_Frozen (S.Trust_Table, Caller_Domain)
                    and then Generation /= 0
                    and then Is_Splice_Badge (Caller_Badge)
                    and then Caller_Badge = Splice_Badge_For (Generation));

   --  Op 0 (DESCRIBE): returns the caller's role descriptor iff admitted.
   procedure Handle_Describe
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Reply         : out Wire.Reply_Envelope)
   with Pre => Valid_Server (S);

   --  Validate an INVOKE request (admission + op ordinal + arg kind/schema/object).
   procedure Validate_Invoke
     (S             : Instance;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Request       : Wire.Request_Envelope;
      Role          : out Role_Index;
      Ordinal       : out Op_Ordinal;
      Error_Reply   : out Wire.Reply_Envelope;
      Allowed       : out Boolean)
   with Pre  => Valid_Server (S),
        Post => (if Allowed then
                    Role < S.Role_Total
                    and then Natural (Ordinal) <= S.Roles (Role).Op_Total
                    and then S.Roles (Role).Operations (Ordinal).Defined);

   --  Validate an outgoing handler reply against the role's Result contract.
   procedure Verify_Reply
     (S         : Instance;
      Role      : Role_Index;
      Ordinal   : Op_Ordinal;
      Candidate : Wire.Reply_Envelope;
      Verified  : out Wire.Reply_Envelope)
   with Pre => Valid_Server (S)
               and then Role < S.Role_Total
               and then Natural (Ordinal) <= S.Roles (Role).Op_Total;

   --  One-call server dispatcher for both Op 0 (DESCRIBE) and Op 1..16 (INVOKE).
   generic
      type Service_State is limited private;
      with procedure Execute_Op
        (State   : in out Service_State;
         Role    : Role_Index;
         Ordinal : Op_Ordinal;
         Request : Wire.Request_Envelope;
         Reply   : out Wire.Reply_Envelope);
   procedure Handle_Request
     (S             : Instance;
      State         : in out Service_State;
      Caller_Domain : Domain_Identity;
      Caller_Badge  : Unsigned_64;
      Request       : Wire.Request_Envelope;
      Reply         : out Wire.Reply_Envelope)
   with Pre => Valid_Server (S);

end CCL.IPC.Server;
