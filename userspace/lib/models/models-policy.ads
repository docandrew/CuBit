-------------------------------------------------------------------------------
--  CuBit Models Prototype
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-proved Trust Domain locality lattice, output-channel narrowing guard,
--  cost/RAM budget admission, and strict cross-domain worker isolation for
--  models.svc.
--
--  @description
--  Proved at gnatprove level 2 with 0 pragma Assume.
--  Key invariants:
--    1. Shielded callers may ONLY invoke Local_Shielded providers (never
--       pooled Local_Standard, Remote_LAN, or Remote_Cloud).
--    2. Callers without network permission may NEVER reach Remote_LAN or
--       Remote_Cloud providers.
--    3. Provider invocation requires exact (Input_Schema_Key, Output_Schema_Key)
--       equality plus RAM and Nano_Usd budget coverage.
--    4. Agent tool calls disallow Open_Text outputs unless explicitly enabled
--       (OS-enforced CaMeL / closed-channel prompt-injection bottleneck).
--    5. Mutable engine workers (KV-cache, scratch state) are NEVER shared
--       across different Trust Domains, and Shielded workers are never reused.
-------------------------------------------------------------------------------
pragma Ada_2022;

package Models.Policy with
   SPARK_Mode => On,
   Pure
is
   --  Ordered confidentiality / data-locality lattice (most restrictive first).
   type Locality is
     (Local_Shielded,   --  Ephemeral local worker; zeroized on return
      Local_Standard,   --  Per-domain pooled local worker; shared RO weights
      Remote_LAN,       --  mTLS to trusted LAN GPU workstation
      Remote_Cloud);    --  Isolated cloud provider adapter (Gemini/Claude/etc.)

   --  Information-flow width of a model's output type.
   type Output_Channel is
     (Closed_Narrow,       --  Finite enum / bool / small range (e.g., 1 bit)
      Structured_Bounded,  --  Bounded record/list of typed fields
      Open_Text);          --  Unconstrained prose / streaming tokens

   --  Monotonically attenuated caller Trust Domain envelope (mirrors
   --  Domain_Policy.Envelope ceilings).
   type Caller_Envelope is record
      Domain                   : Domain_Id := No_Domain;
      Shielded                 : Boolean   := True;
      Network_Allowed          : Boolean   := False;
      LAN_Allowed              : Boolean   := False;
      Max_Locality             : Locality  := Local_Shielded;
      Cost_Ceiling             : Nano_Usd  := 0;
      Ram_Ceiling_MiB          : MiB_Count := 0;
      Allow_Open_Text_To_Agent : Boolean   := False;
   end record;

   --  Declared attributes of a registered model provider / implementation.
   type Provider_Spec is record
      Active            : Boolean        := False;
      Id                : Provider_Index := No_Provider;
      Loc               : Locality       := Local_Shielded;
      Input_Key         : Schema_Key     := Zero_Schema_Key;
      Output_Key        : Schema_Key     := Zero_Schema_Key;
      Channel           : Output_Channel := Closed_Narrow;
      Ram_MiB           : MiB_Count      := 0;
      Est_Cost_Nano_Usd : Nano_Usd       := 0;
      Artifact_Digest   : Digest_256     := Zero_Digest;
   end record;

   --  Live mutable engine worker slot tracked by models.svc.
   type Worker_State is record
      In_Use             : Boolean    := False;
      Owner_Domain       : Domain_Id  := No_Domain;
      Artifact_Digest    : Digest_256 := Zero_Digest;
      Shielded_Ephemeral : Boolean    := True;
      Zeroized           : Boolean    := True;
   end record;

   type Admission_Verdict is
     (Admitted,
      Deny_Inactive_Provider,
      Deny_Invalid_Domain,
      Deny_Schema_Mismatch,
      Deny_Shielded_Requires_Local,
      Deny_Network_Forbidden,
      Deny_LAN_Forbidden,
      Deny_Locality_Exceeds_Ceiling,
      Deny_Ram_Exceeded,
      Deny_Cost_Exceeded,
      Deny_Open_Text_Blocked);

   function Locality_Permitted
     (Caller   : Caller_Envelope;
      Prov_Loc : Locality) return Boolean
   is
     (if Caller.Shielded then
         Prov_Loc = Local_Shielded
      elsif Prov_Loc > Caller.Max_Locality then
         False
      elsif Prov_Loc = Remote_Cloud then
         Caller.Network_Allowed
      elsif Prov_Loc = Remote_LAN then
         Caller.Network_Allowed and then Caller.LAN_Allowed
      else
         True);

   --  Child envelope attenuation: a sub-domain can never widen locality,
   --  disable Shielded, add network/LAN access, or raise RAM/cost ceilings.
   function Envelope_Covered (Child, Parent : Caller_Envelope) return Boolean is
     ((if Parent.Shielded then Child.Shielded)
      and then (if not Parent.Network_Allowed then not Child.Network_Allowed)
      and then (if not Parent.LAN_Allowed then not Child.LAN_Allowed)
      and then Child.Max_Locality <= Parent.Max_Locality
      and then Child.Cost_Ceiling <= Parent.Cost_Ceiling
      and then Child.Ram_Ceiling_MiB <= Parent.Ram_Ceiling_MiB
      and then (if not Parent.Allow_Open_Text_To_Agent then
                   not Child.Allow_Open_Text_To_Agent));

   function Attenuate_Envelope
     (Parent    : Caller_Envelope;
      Requested : Caller_Envelope;
      Child_Id  : Domain_Id) return Caller_Envelope
   with
      Post => Envelope_Covered (Attenuate_Envelope'Result, Parent)
              and then Attenuate_Envelope'Result.Domain = Child_Id;

   function Admit_Invocation
     (Caller         : Caller_Envelope;
      Req_Input_Key  : Schema_Key;
      Req_Output_Key : Schema_Key;
      Provider       : Provider_Spec;
      For_Agent_Tool : Boolean) return Admission_Verdict
   with
      Post =>
        (if Admit_Invocation'Result = Admitted then
            Provider.Active
            and then Caller.Domain /= No_Domain
            and then Provider.Input_Key = Req_Input_Key
            and then Provider.Output_Key = Req_Output_Key
            and then Locality_Permitted (Caller, Provider.Loc)
            and then (if Caller.Shielded then Provider.Loc = Local_Shielded)
            and then (if not Caller.Network_Allowed then
                         Provider.Loc in Local_Shielded | Local_Standard)
            and then Provider.Ram_MiB <= Caller.Ram_Ceiling_MiB
            and then Provider.Est_Cost_Nano_Usd <= Caller.Cost_Ceiling
            and then (if For_Agent_Tool and then not Caller.Allow_Open_Text_To_Agent then
                         Provider.Channel /= Open_Text));

   --  Determines whether an existing pooled worker process may serve Caller.
   --  Proved: never crosses Trust Domain boundaries, never reuses an ephemeral
   --  Shielded worker, and always matches the content-addressed weight digest.
   function Can_Reuse_Worker
     (Caller   : Caller_Envelope;
      Worker   : Worker_State;
      Artifact : Digest_256) return Boolean
   with
      Post =>
        (if Can_Reuse_Worker'Result then
            Worker.In_Use
            and then Caller.Domain /= No_Domain
            and then Worker.Owner_Domain = Caller.Domain
            and then not Caller.Shielded
            and then not Worker.Shielded_Ephemeral
            and then Worker.Artifact_Digest = Artifact);

   --  Records teardown/scrub requirement upon returning from an invocation.
   function Must_Zeroize_On_Return
     (Caller   : Caller_Envelope;
      Provider : Provider_Spec) return Boolean
   is
     (Caller.Shielded or else Provider.Loc = Local_Shielded);

end Models.Policy;
