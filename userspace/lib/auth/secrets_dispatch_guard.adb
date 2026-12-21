------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body Secrets_Dispatch_Guard with
   SPARK_Mode => On
is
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
   is
   begin
      if Op = Class_Policy_Admin then
         if Is_System_Domain and then Is_Policy_Tagged then
            return (Allowed => True, Refusal => S_P.Not_Granted);
         else
            return (Allowed => False, Refusal => S_P.Not_Granted);
         end if;
      end if;

      if Tier = Secrets_Vault.Tier_System and then not Is_System_Domain then
         return (Allowed => False, Refusal => S_P.Tier_Denied);
      end if;

      case Op is
         when Class_Vault_Info =>
            return (Allowed => True, Refusal => S_P.Not_Granted);

         when Class_Unlock =>
            if not Caller_Claims_OK then
               return (Allowed => False, Refusal => S_P.Not_Granted);
            end if;
            return (Allowed => True, Refusal => S_P.Not_Granted);

         when Class_Secret_Data =>
            if Missing_Blob_Tamper or else Vault_Locked then
               return (Allowed => False, Refusal => S_P.Vault_Locked);
            elsif not Caller_Claims_OK then
               return (Allowed => False, Refusal => S_P.Not_Granted);
            end if;
            return (Allowed => True, Refusal => S_P.Not_Granted);

         when Class_Vault_Manage =>
            if Missing_Blob_Tamper or else Vault_Locked then
               return (Allowed => False, Refusal => S_P.Vault_Locked);
            elsif not Caller_Claims_OK
              or else not Is_Admin_Tagged
              or else not Has_Admin_Scope
            then
               return (Allowed => False, Refusal => S_P.Not_Granted);
            end if;
            return (Allowed => True, Refusal => S_P.Not_Granted);

         when Class_Vault_Lock =>
            if not Is_Admin_Tagged or else not Has_Admin_Scope then
               return (Allowed => False, Refusal => S_P.Not_Granted);
            end if;
            return (Allowed => True, Refusal => S_P.Not_Granted);

         when Class_Builder_Admin =>
            if Missing_Blob_Tamper or else Vault_Locked then
               return (Allowed => False, Refusal => S_P.Vault_Locked);
            elsif not Is_System_Domain or else not Caller_Claims_OK then
               return (Allowed => False, Refusal => S_P.Not_Granted);
            end if;
            return (Allowed => True, Refusal => S_P.Not_Granted);

         when Class_Step_Up_Secret =>
            if Missing_Blob_Tamper or else Vault_Locked then
               return (Allowed => False, Refusal => S_P.Vault_Locked);
            elsif not Caller_Claims_OK
              or else not Is_Admin_Tagged
              or else not Has_Admin_Scope
              or else not Step_Up_Grant_Valid
            then
               return (Allowed => False, Refusal => S_P.Not_Granted);
            end if;
            return (Allowed => True, Refusal => S_P.Not_Granted);

         when Class_Policy_Admin =>
            return (Allowed => False, Refusal => S_P.Not_Granted);
      end case;
   end Check_Dispatch_Gate;
end Secrets_Dispatch_Guard;
