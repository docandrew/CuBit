------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK signed package-identity attestation, manifest Scope.Secrets
--  enforcement, transport-agnostic egress target pinning, step-up permits,
--  and non-interference authorization gates for secrets.svc (SEC-029.1/2/3).
--
--  @description
--  Replaces ephemeral PID holders with procmgr-attested signed package
--  identities (e.g., "com.cubit-os.mail") paired with Trust Domain, and
--  provides unforgeable private authorization witnesses proved at GNATprove
--  level >= 2 with 0 unproved VCs and 0 pragma Assume.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;
with Secrets_Vault;

package Secrets_Identity_Policy with
   SPARK_Mode => On
is
   package SP  renames CuBit.Secrets_Protocol;
   package LHP renames CuBit.Login_Helper_Protocol;
   use type Secrets_Vault.Vault_Tier;

   Max_Processes : constant := 128;
   Max_Scopes    : constant := SP.Maximum_Scopes_Per_Process;
   Max_Targets   : constant := SP.Maximum_Targets_Per_Secret;
   Max_Id_Len    : constant := SP.Maximum_Identity_Bytes;
   Max_Name_Len  : constant := SP.Maximum_Name_Bytes;
   Max_Peer_Len  : constant := SP.Maximum_Peer_Bytes;

   Step_Up_Window_Ms : constant Unsigned_64 := 30_000;

   subtype Process_Index is Positive range 1 .. Max_Processes;
   subtype Scope_Count   is Natural  range 0 .. Max_Scopes;
   subtype Scope_Index   is Positive range 1 .. Max_Scopes;
   subtype Target_Count  is Natural  range 0 .. Max_Targets;
   subtype Target_Index  is Positive range 1 .. Max_Targets;
   subtype Identity_Len  is Natural  range 0 .. Max_Id_Len;
   subtype Pattern_Len   is Natural  range 0 .. Max_Name_Len;
   subtype Peer_Len_Type is Natural  range 0 .. Max_Peer_Len;

   type Identity_String is record
      Len  : Identity_Len := 0;
      Data : String (1 .. Max_Id_Len) := [others => ' '];
   end record;

   Empty_Identity : constant Identity_String := (Len => 0, Data => [others => ' ']);

   type Scope_Rule is record
      Rights     : Unsigned_8        := 0;
      Proto_Mask : LHP.Protocol_Mask := 0;
      Len        : Pattern_Len       := 0;
      Pattern    : String (1 .. Max_Name_Len) := [others => ' '];
   end record;

   Empty_Scope : constant Scope_Rule :=
     (Rights => 0, Proto_Mask => 0, Len => 0, Pattern => [others => ' ']);
   type Scope_Array is array (Scope_Index) of Scope_Rule;

   --  Transport-agnostic secret egress target pin (SEC-029.2 / SEC-029.7):
   --  binds a secret to a specific transport role (e.g., tls.svc=23),
   --  normalized lowercase peer identity (SNI host), port, and optional
   --  Login_Protocol bitmask (0 = any protocol; nonzero = strictly pinned).
   type Egress_Target is record
      Active         : Boolean           := False;
      Transport_Role : Unsigned_32       := 0;
      Port           : Unsigned_16       := 0;
      Proto_Mask     : LHP.Protocol_Mask := LHP.Proto_Mask_Any;
      Peer_Len       : Peer_Len_Type     := 0;
      Peer           : String (1 .. Max_Peer_Len) := [others => ' '];
   end record;

   Empty_Target : constant Egress_Target :=
     (Active         => False,
      Transport_Role => 0,
      Port           => 0,
      Proto_Mask     => LHP.Proto_Mask_Any,
      Peer_Len       => 0,
      Peer           => [others => ' ']);
   type Target_List is array (Target_Index) of Egress_Target;

   type Process_Entry is record
      Active            : Boolean           := False;
      PID               : Unsigned_64       := 0;
      Domain_Word       : Unsigned_64       := 0;
      Pkg_ID            : Identity_String   := Empty_Identity;
      Helper_Proto_Mask : LHP.Protocol_Mask := 0;
      Bound_Owner_PID   : Unsigned_64       := 0;
      Count             : Scope_Count       := 0;
      Scopes            : Scope_Array       := [others => Empty_Scope];
   end record;

   Empty_Process : constant Process_Entry :=
     (Active            => False,
      PID               => 0,
      Domain_Word       => 0,
      Pkg_ID            => Empty_Identity,
      Helper_Proto_Mask => 0,
      Bound_Owner_PID   => 0,
      Count             => 0,
      Scopes            => [others => Empty_Scope]);

   type Process_Array is array (Process_Index) of Process_Entry;

   type Process_Table is record
      Entries : Process_Array := [others => Empty_Process];
   end record;

   ---------------------------------------------------------------------------
   --  1. Identity, Pattern & Target Matching (Pure Functional Specs)
   ---------------------------------------------------------------------------
   function Is_Valid_Identity (Id : Identity_String) return Boolean is
     (Id.Len in 1 .. Max_Id_Len
      and then SP.Valid_Identity (Id.Data (1 .. Id.Len)))
   with Global => null;

   function Make_Identity (Text : String) return Identity_String
   with Global => null,
        Pre    => SP.Valid_Identity (Text),
        Post   => Make_Identity'Result.Len = Text'Length
                  and then Is_Valid_Identity (Make_Identity'Result)
                  and then Make_Identity'Result.Data (1 .. Text'Length) = Text;

   function Identities_Equal (A, B : Identity_String) return Boolean is
     (A.Len = B.Len
      and then (A.Len = 0 or else A.Data (1 .. A.Len) = B.Data (1 .. B.Len)))
   with Global => null;

   function Is_Valid_Rule (R : Scope_Rule) return Boolean is
     (R.Rights /= 0
      and then (R.Rights and not SP.Valid_Rights_Mask) = 0
      and then R.Len in 1 .. Max_Name_Len
      and then SP.Valid_Scope_Pattern (R.Pattern (1 .. R.Len))
      and then (if (R.Rights and SP.Right_Login_Helper) /= 0 then
                  LHP.Valid_Explicit_Protocol_Mask (R.Proto_Mask)
                  and then not (R.Len = 1 and then R.Pattern (1) = '*')
                else
                  LHP."=" (R.Proto_Mask, 0)))
   with Global => null;

   function Pattern_Matches
     (Pattern : String;
      Name    : String) return Boolean is
     (if Pattern'Length = 1 and then Pattern (Pattern'First) = '*' then
         True
      elsif Pattern'Length >= 2 and then Pattern (Pattern'Last) = '*' then
         Name'Length >= Pattern'Length - 1
         and then (for all I in 0 .. Pattern'Length - 2 =>
                     Name (Name'First + I) = Pattern (Pattern'First + I))
      else
         Name'Length = Pattern'Length
         and then (for all I in 0 .. Pattern'Length - 1 =>
                     Name (Name'First + I) = Pattern (Pattern'First + I)))
   with Global => null,
        Pre    => SP.Valid_Scope_Pattern (Pattern)
                  and then SP.Valid_Name (Name);

   function Rule_Grants_Right
     (Rule           : Scope_Rule;
      Name           : String;
      Required_Right : Unsigned_8) return Boolean is
     (Is_Valid_Rule (Rule)
      and then Required_Right /= 0
      and then (Rule.Rights and Required_Right) = Required_Right
      and then Pattern_Matches (Rule.Pattern (1 .. Rule.Len), Name))
   with Global => null,
        Pre    => SP.Valid_Name (Name);

   function Process_Has_Right
     (Proc           : Process_Entry;
      Name           : String;
      Required_Right : Unsigned_8) return Boolean is
     (Proc.Active
      and then Required_Right /= 0
      and then (for some I in 1 .. Proc.Count =>
                  Rule_Grants_Right (Proc.Scopes (I), Name, Required_Right)))
   with Global => null,
        Pre    => SP.Valid_Name (Name);

   --  SEC-029.7: Explicit per-protocol Login Helper authorization declared in
   --  the requesting app's signed manifest via Scope.Login_Helper. Requires
   --  Right_Login_Helper, matching non-wildcard secret pattern, AND explicit
   --  inclusion of Req_Proto in the scope's Protocol_Mask.
   function Rule_Allows_Login_Helper
     (Rule      : Scope_Rule;
      Name      : String;
      Req_Proto : LHP.Login_Protocol) return Boolean is
     (Is_Valid_Rule (Rule)
      and then (Rule.Rights and SP.Right_Login_Helper) /= 0
      and then LHP.Protocol_Allowed_By_Mask (Rule.Proto_Mask, Req_Proto)
      and then Pattern_Matches (Rule.Pattern (1 .. Rule.Len), Name))
   with Global => null,
        Pre    => SP.Valid_Name (Name);

   function Process_Allows_Login_Helper
     (Proc      : Process_Entry;
      Name      : String;
      Req_Proto : LHP.Login_Protocol) return Boolean is
     (Proc.Active
      and then (for some I in 1 .. Proc.Count =>
                  Rule_Allows_Login_Helper (Proc.Scopes (I), Name, Req_Proto)))
   with Global => null,
        Pre    => SP.Valid_Name (Name);

   function Process_Has_Any_Right
     (Proc : Process_Entry;
      Name : String) return Boolean is
     (Proc.Active
      and then (for some I in 1 .. Proc.Count =>
                  Is_Valid_Rule (Proc.Scopes (I))
                  and then Pattern_Matches
                    (Proc.Scopes (I).Pattern (1 .. Proc.Scopes (I).Len), Name)))
   with Global => null,
        Pre    => SP.Valid_Name (Name);

   function Helper_Allows_Protocol
     (Proc  : Process_Entry;
      Proto : LHP.Login_Protocol) return Boolean is
     (Proc.Active
      and then LHP.Valid_Explicit_Protocol_Mask (Proc.Helper_Proto_Mask)
      and then LHP.Protocol_Allowed_By_Mask (Proc.Helper_Proto_Mask, Proto))
   with Global => null;

   function Is_Valid_Target (T : Egress_Target) return Boolean is
     (T.Active
      and then T.Transport_Role /= 0
      and then T.Port /= 0
      and then LHP.Valid_Explicit_Protocol_Mask (T.Proto_Mask)
      and then T.Peer_Len in 1 .. Max_Peer_Len
      and then SP.Valid_Peer (T.Peer (1 .. T.Peer_Len)))
   with Global => null;

   function Target_Matches
     (Target         : Egress_Target;
      Transport_Role : Unsigned_32;
      Peer           : String;
      Port           : Unsigned_16;
      Proto          : LHP.Login_Protocol) return Boolean is
     (Is_Valid_Target (Target)
      and then Target.Transport_Role = Transport_Role
      and then Target.Port = Port
      and then LHP.Protocol_Allowed_By_Mask (Target.Proto_Mask, Proto)
      and then Target.Peer_Len = Peer'Length
      and then (for all I in 0 .. Peer'Length - 1 =>
                  Target.Peer (1 + I) = Peer (Peer'First + I)))
   with Global => null,
        Pre    => SP.Valid_Peer (Peer);

   function Targets_Allow
     (Targets        : Target_List;
      Count          : Target_Count;
      Transport_Role : Unsigned_32;
      Peer           : String;
      Port           : Unsigned_16;
      Proto          : LHP.Login_Protocol) return Boolean is
     (for some I in 1 .. Count =>
        Target_Matches (Targets (I), Transport_Role, Peer, Port, Proto))
   with Global => null,
        Pre    => SP.Valid_Peer (Peer);

   ---------------------------------------------------------------------------
   --  2. Procmgr-Attested Process Table (Uniqueness + Clean Revocation)
   ---------------------------------------------------------------------------
   function Table_Valid (T : Process_Table) return Boolean is
     ((for all I in Process_Index =>
         (if T.Entries (I).Active then
            T.Entries (I).PID /= 0
            and then Is_Valid_Identity (T.Entries (I).Pkg_ID)
            and then LHP.Valid_Protocol_Mask (T.Entries (I).Helper_Proto_Mask)
            and then (if T.Entries (I).Bound_Owner_PID /= 0 then
                        LHP."/=" (T.Entries (I).Helper_Proto_Mask, 0)
                        and then T.Entries (I).Bound_Owner_PID /= T.Entries (I).PID)
            and then (for all S in 1 .. T.Entries (I).Count =>
                        Is_Valid_Rule (T.Entries (I).Scopes (S)))))
      and then
      (for all I in Process_Index =>
         (for all J in Process_Index =>
            (if I /= J and then T.Entries (I).Active and then T.Entries (J).Active then
               T.Entries (I).PID /= T.Entries (J).PID))))
   with Global => null;

   function Has_Process (T : Process_Table; PID : Unsigned_64) return Boolean is
     (PID /= 0
      and then (for some I in Process_Index =>
                  T.Entries (I).Active and then T.Entries (I).PID = PID))
   with Global => null;

   procedure Revoke_Process
     (T   : in out Process_Table;
      PID : in     Unsigned_64)
   with Global => null,
        Pre    => Table_Valid (T) and then PID /= 0,
        Post   => Table_Valid (T) and then not Has_Process (T, PID);

   procedure Register_Process
     (T                 : in out Process_Table;
      PID               : in     Unsigned_64;
      Domain_Word       : in     Unsigned_64;
      Pkg_ID            : in     Identity_String;
      Scopes            : in     Scope_Array;
      Count             : in     Scope_Count;
      OK                : out    Boolean;
      Helper_Proto_Mask : in     LHP.Protocol_Mask := 0;
      Bound_Owner_PID   : in     Unsigned_64 := 0)
   with Global => null,
        Pre    => Table_Valid (T)
                  and then PID /= 0
                  and then Is_Valid_Identity (Pkg_ID)
                  and then LHP.Valid_Protocol_Mask (Helper_Proto_Mask)
                  and then (if Bound_Owner_PID /= 0 then
                              LHP."/=" (Helper_Proto_Mask, 0)
                              and then Bound_Owner_PID /= PID)
                  and then (for all S in 1 .. Count => Is_Valid_Rule (Scopes (S))),
        Post   => Table_Valid (T)
                  and then (if OK then Has_Process (T, PID));

   procedure Lookup_Process
     (T     : in  Process_Table;
      PID   : in  Unsigned_64;
      Found : out Boolean;
      Entry_Out : out Process_Entry)
   with Global => null,
        Pre    => Table_Valid (T),
        Post   => Found = Has_Process (T, PID)
                  and then (if Found then
                              Entry_Out.Active
                              and then Entry_Out.PID = PID
                              and then Is_Valid_Identity (Entry_Out.Pkg_ID)
                            else
                              not Entry_Out.Active);

   ---------------------------------------------------------------------------
   --  3. Step-Up Authentication Grant (Server-Side Monotonic Time Window)
   ---------------------------------------------------------------------------
   type Step_Up_Grant is record
      Active        : Boolean                  := False;
      PID           : Unsigned_64              := 0;
      Domain_Word   : Unsigned_64              := 0;
      Tier          : Secrets_Vault.Vault_Tier := Secrets_Vault.Tier_Vault;
      Expires_At_Ms : Unsigned_64              := 0;
   end record;

   procedure Issue_Step_Up
     (Grant       : out Step_Up_Grant;
      PID         : in  Unsigned_64;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Secrets_Vault.Vault_Tier;
      Now_Ms      : in  Unsigned_64)
   with Global => null,
        Pre    => PID /= 0,
        Post   => Grant.Active
                  and then Grant.PID = PID
                  and then Grant.Domain_Word = Domain_Word
                  and then Grant.Tier = Tier
                  and then (if Now_Ms <= Unsigned_64'Last - Step_Up_Window_Ms then
                              Grant.Expires_At_Ms = Now_Ms + Step_Up_Window_Ms
                            else
                              Grant.Expires_At_Ms = Unsigned_64'Last);

   procedure Clear_Step_Up (Grant : out Step_Up_Grant)
   with Global => null,
        Post   => not Grant.Active and then Grant.PID = 0 and then Grant.Expires_At_Ms = 0;

   function Step_Up_Valid
     (Grant       : Step_Up_Grant;
      PID         : Unsigned_64;
      Domain_Word : Unsigned_64;
      Tier        : Secrets_Vault.Vault_Tier;
      Now_Ms      : Unsigned_64) return Boolean is
     (Grant.Active
      and then PID /= 0
      and then Grant.PID = PID
      and then Grant.Domain_Word = Domain_Word
      and then Grant.Tier = Tier
      and then Now_Ms < Grant.Expires_At_Ms)
   with Global => null;

   ---------------------------------------------------------------------------
   --  4. Unforgeable Private Functional-Correctness Authorization Permits
   ---------------------------------------------------------------------------
   type Store_Permit          is private;
   type Read_Permit           is private;
   type Login_Secret_Permit   is private;
   type SSH_Sign_Secret_Permit is private;
   type Target_Pin_Permit     is private;
   type Status_Permit         is private;
   type Step_Up_Permit        is private;

   function Is_Granted (P : Store_Permit)           return Boolean with Global => null;
   function Is_Granted (P : Read_Permit)            return Boolean with Global => null;
   function Is_Granted (P : Login_Secret_Permit)    return Boolean with Global => null;
   function Is_Granted (P : SSH_Sign_Secret_Permit) return Boolean with Global => null;
   function Is_Granted (P : Target_Pin_Permit)      return Boolean with Global => null;
   function Is_Granted (P : Status_Permit)          return Boolean with Global => null;
   function Is_Granted (P : Step_Up_Permit)         return Boolean with Global => null;

   procedure Request_Store_Permit
     (Caller_Claims_OK : in  Boolean;
      Locked           : in  Boolean;
      Caller_Active    : in  Boolean;
      Domain_Matches   : in  Boolean;
      Is_Admin_Tagged  : in  Boolean;
      Has_Admin_Scope  : in  Boolean;
      Has_Write_Scope  : in  Boolean;
      Entry_Exists     : in  Boolean;
      Holder_Matches   : in  Boolean;
      Permit           : out Store_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (not Locked
                     and then Caller_Claims_OK
                     and then Caller_Active
                     and then Domain_Matches
                     and then ((Is_Admin_Tagged and then Has_Admin_Scope)
                               or else (Has_Write_Scope
                                        and then (not Entry_Exists or else Holder_Matches))));

   procedure Request_Read_Permit
     (Caller_Claims_OK : in  Boolean;
      Locked           : in  Boolean;
      Caller_Active    : in  Boolean;
      Domain_Matches   : in  Boolean;
      Stored           : in  Boolean;
      Use_Revoked      : in  Boolean;
      Has_Read_Scope   : in  Boolean;
      Holder_Valid     : in  Boolean;
      Holder_Matches   : in  Boolean;
      Permit           : out Read_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (not Locked
                     and then Caller_Claims_OK
                     and then Caller_Active
                     and then Domain_Matches
                     and then Stored
                     and then not Use_Revoked
                     and then Has_Read_Scope
                     and then Holder_Valid
                     and then Holder_Matches);

   --  SEC-029.7 (C1 + C2): Only a procmgr-badged Login Helper
   --  (Secrets_Login_Helper_Tag) whose manifest Offer.Protocol_Mask authorizes
   --  the requested Login_Protocol AND presenting a valid one-shot tls.svc
   --  HMAC-SHA384 Loan Attestation Ticket for an active app whose signed
   --  manifest explicitly authorizes Scope.Login_Helper for (Name, Req_Proto)
   --  and matching the secret's signed Holder_ID + pinned (Transport_Role,
   --  Peer, Port, Protocol) may fetch a login secret.
   procedure Request_Login_Secret_Permit
     (Has_Login_Helper_Tag : in  Boolean;
      Helper_Active        : in  Boolean;
      Helper_Domain_OK     : in  Boolean;
      Helper_Allows_Proto  : in  Boolean;
      Attestation_Valid    : in  Boolean;
      Caller_Claims_OK     : in  Boolean;
      Locked               : in  Boolean;
      Owner_Active         : in  Boolean;
      Owner_Domain_Matches : in  Boolean;
      Stored               : in  Boolean;
      Use_Revoked          : in  Boolean;
      Owner_Has_Egress     : in  Boolean;
      Holder_Valid         : in  Boolean;
      Holder_Matches       : in  Boolean;
      Target_Allowed       : in  Boolean;
      Permit               : out Login_Secret_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (Has_Login_Helper_Tag
                     and then Helper_Active
                     and then Helper_Domain_OK
                     and then Helper_Allows_Proto
                     and then Attestation_Valid
                     and then not Locked
                     and then Caller_Claims_OK
                     and then Owner_Active
                     and then Owner_Domain_Matches
                     and then Stored
                     and then not Use_Revoked
                     and then Owner_Has_Egress
                     and then Holder_Valid
                     and then Holder_Matches
                     and then Target_Allowed);

   --  SEC-029.8: Zero-exposure SSH Ed25519 Login Helper permit. Only a
   --  procmgr-badged Per_Caller Login Helper (Secrets_Login_Helper_Tag) whose
   --  manifest Offer.Protocol_Mask authorizes SSH_Ed25519 AND whose
   --  procmgr-attested Bound_Owner_PID is an active same-domain app declaring
   --  Scope.Login_Helper [SSH_Ed25519] for that exact secret + matching the
   --  secret's signed Holder_ID may unseal the SSH Ed25519 seed for signing.
   procedure Request_SSH_Sign_Secret_Permit
     (Has_Login_Helper_Tag : in  Boolean;
      Helper_Active        : in  Boolean;
      Helper_Domain_OK     : in  Boolean;
      Helper_Allows_SSH    : in  Boolean;
      Helper_Owner_Bound   : in  Boolean;
      Caller_Claims_OK     : in  Boolean;
      Locked               : in  Boolean;
      Owner_Active         : in  Boolean;
      Owner_Domain_Matches : in  Boolean;
      Stored               : in  Boolean;
      Use_Revoked          : in  Boolean;
      Owner_Allows_SSH     : in  Boolean;
      Holder_Valid         : in  Boolean;
      Holder_Matches       : in  Boolean;
      Permit               : out SSH_Sign_Secret_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (Has_Login_Helper_Tag
                     and then Helper_Active
                     and then Helper_Domain_OK
                     and then Helper_Allows_SSH
                     and then Helper_Owner_Bound
                     and then not Locked
                     and then Caller_Claims_OK
                     and then Owner_Active
                     and then Owner_Domain_Matches
                     and then Stored
                     and then not Use_Revoked
                     and then Owner_Allows_SSH
                     and then Holder_Valid
                     and then Holder_Matches);

   --  SEC-029.7: Strictly Admin-only egress target pinning (Secrets_Admin_Tag
   --  + Right_Admin). Prevents any Write_Only app from silently repinning its
   --  secret to an attacker server behind the user's back.
   procedure Request_Target_Pin_Permit
     (Caller_Claims_OK : in  Boolean;
      Locked           : in  Boolean;
      Caller_Active    : in  Boolean;
      Domain_Matches   : in  Boolean;
      Is_Admin_Tagged  : in  Boolean;
      Has_Admin_Scope  : in  Boolean;
      Entry_Exists     : in  Boolean;
      Permit           : out Target_Pin_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (not Locked
                     and then Caller_Claims_OK
                     and then Caller_Active
                     and then Domain_Matches
                     and then Is_Admin_Tagged
                     and then Has_Admin_Scope
                     and then Entry_Exists);

   procedure Request_Status_Permit
     (Locked          : in  Boolean;
      Caller_Active   : in  Boolean;
      Domain_Matches  : in  Boolean;
      Is_Admin_Tagged : in  Boolean;
      Has_Admin_Scope : in  Boolean;
      Has_Any_Scope   : in  Boolean;
      Entry_Exists    : in  Boolean;
      Holder_Matches  : in  Boolean;
      Permit          : out Status_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (not Locked
                     and then Caller_Active
                     and then Domain_Matches
                     and then ((Is_Admin_Tagged and then Has_Admin_Scope)
                               or else (Has_Any_Scope
                                        and then (not Entry_Exists or else Holder_Matches))));

   procedure Request_Step_Up_Permit
     (Caller_Claims_OK : in  Boolean;
      Locked           : in  Boolean;
      Caller_Active    : in  Boolean;
      Domain_Matches   : in  Boolean;
      Is_Admin_Tagged  : in  Boolean;
      Has_Admin_Scope  : in  Boolean;
      Grant_Is_Valid   : in  Boolean;
      Permit           : out Step_Up_Permit)
   with Global => null,
        Post   => Is_Granted (Permit) =
                    (not Locked
                     and then Caller_Claims_OK
                     and then Caller_Active
                     and then Domain_Matches
                     and then Is_Admin_Tagged
                     and then Has_Admin_Scope
                     and then Grant_Is_Valid);

private

   type Store_Permit           is record Granted : Boolean := False; end record;
   type Read_Permit            is record Granted : Boolean := False; end record;
   type Login_Secret_Permit    is record Granted : Boolean := False; end record;
   type SSH_Sign_Secret_Permit is record Granted : Boolean := False; end record;
   type Target_Pin_Permit      is record Granted : Boolean := False; end record;
   type Status_Permit          is record Granted : Boolean := False; end record;
   type Step_Up_Permit         is record Granted : Boolean := False; end record;

   function Is_Granted (P : Store_Permit)           return Boolean is (P.Granted);
   function Is_Granted (P : Read_Permit)            return Boolean is (P.Granted);
   function Is_Granted (P : Login_Secret_Permit)    return Boolean is (P.Granted);
   function Is_Granted (P : SSH_Sign_Secret_Permit) return Boolean is (P.Granted);
   function Is_Granted (P : Target_Pin_Permit)      return Boolean is (P.Granted);
   function Is_Granted (P : Status_Permit)          return Boolean is (P.Granted);
   function Is_Granted (P : Step_Up_Permit)         return Boolean is (P.Granted);

end Secrets_Identity_Policy;
