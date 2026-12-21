------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK centralized dispatch authorization state machine for secrets.svc
--  (SEC-029.6 Wave 5).
--
--  @description
--  Proves at GNATprove level >= 2 with zero pragma Assume that every opcode
--  dispatched by secrets.svc obeys the global TCB invariants before reaching
--  handler logic:
--    1. Tier_System is strictly unreachable from non-System domains (Tier_Denied).
--    2. Policy management ops strictly require System_Domain + Policy_Tag.
--    3. Missing_Blob_Tamper blocks all secret/vault operations except Vault_Info
--       and authenticated existing-vault restore attempts.
--    4. Locked vaults refuse all secret/enrollment/reveal/backup operations.
--    5. Step-up ops (Reveal_Once, Export_Backup, Import_Backup) unconditionally
--       require Secrets_Admin_Tag + Right_Admin + valid server-side Step_Up_Grant.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Secrets_Protocol;
with Secrets_Vault;

package Secrets_Dispatch_Guard with
   SPARK_Mode => On
is
   package S_P renames CuBit.Secrets_Protocol;
   use type S_P.Refusal;
   use type Secrets_Vault.Vault_Tier;

   type Op_Class is
     (Class_Vault_Info,
      Class_Unlock,
      Class_Policy_Admin,
      Class_Secret_Data,
      Class_Vault_Manage,
      Class_Vault_Lock,
      Class_Builder_Admin,
      Class_Step_Up_Secret);

   type Dispatch_Verdict is record
      Allowed : Boolean     := False;
      Refusal : S_P.Refusal := S_P.Not_Granted;
   end record;

   function Check_Dispatch_Gate
     (Op                  : Op_Class;
      Tier                : Secrets_Vault.Vault_Tier;
      Is_System_Domain    : Boolean;
      Is_Policy_Tagged    : Boolean;
      Is_Admin_Tagged     : Boolean;
      Has_Admin_Scope     : Boolean;
      Step_Up_Grant_Valid : Boolean;
      Vault_Locked        : Boolean;
      Missing_Blob_Tamper : Boolean;
      Caller_Claims_OK    : Boolean) return Dispatch_Verdict
   with Global => null,
        Post   =>
          --  1. Tier_System isolation
          (if Op /= Class_Policy_Admin and then Tier = Secrets_Vault.Tier_System
              and then not Is_System_Domain
           then not Check_Dispatch_Gate'Result.Allowed
                and then Check_Dispatch_Gate'Result.Refusal = S_P.Tier_Denied)
          and then
          --  2. Policy ops strictly System_Domain + Policy_Tag
          (if Op = Class_Policy_Admin
              and then (not Is_System_Domain or else not Is_Policy_Tagged)
           then not Check_Dispatch_Gate'Result.Allowed
                and then Check_Dispatch_Gate'Result.Refusal = S_P.Not_Granted)
          and then
          --  3. Missing_Blob_Tamper blocks secret/manage/builder/step-up ops
          (if Missing_Blob_Tamper
              and then Op in Class_Secret_Data | Class_Vault_Manage | Class_Builder_Admin | Class_Step_Up_Secret
           then not Check_Dispatch_Gate'Result.Allowed)
          and then
          --  4. Locked vaults refuse secret/manage/builder/step-up ops
          (if Vault_Locked
              and then Op in Class_Secret_Data | Class_Vault_Manage | Class_Builder_Admin | Class_Step_Up_Secret
           then not Check_Dispatch_Gate'Result.Allowed)
          and then
          --  5. SEC-029.7 C3: Vault slot enrollment/revocation/lock strictly require
          --     Secrets_Admin_Tag + Right_Admin (prevents compromised apps/helpers
          --     from enrolling attacker KEK slots or DoS-locking the vault).
          (if Op in Class_Vault_Manage | Class_Vault_Lock and then Check_Dispatch_Gate'Result.Allowed then
             Is_Admin_Tagged and then Has_Admin_Scope)
          and then
          --  6. Step-up ops unconditionally require Admin_Tag + Admin_Scope + Step_Up_Grant
          (if Op = Class_Step_Up_Secret and then Check_Dispatch_Gate'Result.Allowed then
             Is_Admin_Tagged
             and then Has_Admin_Scope
             and then Step_Up_Grant_Valid
             and then Caller_Claims_OK
             and then not Vault_Locked
             and then not Missing_Blob_Tamper);

end Secrets_Dispatch_Guard;
