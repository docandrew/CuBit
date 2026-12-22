------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK package-identity attestation and authorization policy engine
--  for secrets.svc (SEC-029.1/2/3).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Secrets_Identity_Policy with
   SPARK_Mode => On
is
   function Make_Identity (Text : String) return Identity_String is
      Result : Identity_String := Empty_Identity;
   begin
      Result.Len := Text'Length;
      for I in 1 .. Text'Length loop
         Result.Data (I) := Text (Text'First + (I - 1));
         pragma Loop_Invariant
           (Result.Len = Text'Length
            and then (for all J in 1 .. I => Result.Data (J) = Text (Text'First + (J - 1))));
      end loop;
      return Result;
   end Make_Identity;

   procedure Revoke_Process
     (T   : in out Process_Table;
      PID : in     Unsigned_64)
   is
   begin
      for I in Process_Index loop
         if T.Entries (I).Active and then T.Entries (I).PID = PID then
            T.Entries (I) := Empty_Process;
         end if;
         pragma Loop_Invariant
           (Table_Valid (T)
            and then (for all K in Process_Index'First .. I =>
                        not (T.Entries (K).Active and then T.Entries (K).PID = PID)));
      end loop;
   end Revoke_Process;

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
   is
      Slot : Natural := 0;
   begin
      Revoke_Process (T, PID);

      for I in Process_Index loop
         if not T.Entries (I).Active then
            Slot := I;
            exit;
         end if;
         pragma Loop_Invariant
           (Table_Valid (T) and then not Has_Process (T, PID) and then Slot = 0);
      end loop;

      if Slot = 0 then
         OK := False;
         return;
      end if;

      T.Entries (Slot) :=
        (Active            => True,
         PID               => PID,
         Domain_Word       => Domain_Word,
         Pkg_ID            => Pkg_ID,
         Helper_Proto_Mask => Helper_Proto_Mask,
         Bound_Owner_PID   => Bound_Owner_PID,
         Count             => Count,
         Scopes            => Scopes);
      OK := True;
   end Register_Process;

   procedure Lookup_Process
     (T         : in  Process_Table;
      PID       : in  Unsigned_64;
      Found     : out Boolean;
      Entry_Out : out Process_Entry)
   is
   begin
      Found := False;
      Entry_Out := Empty_Process;
      if PID = 0 then
         return;
      end if;

      for I in Process_Index loop
         if T.Entries (I).Active and then T.Entries (I).PID = PID then
            Entry_Out := T.Entries (I);
            Found := True;
            return;
         end if;
         pragma Loop_Invariant
           (for all K in Process_Index'First .. I =>
              not (T.Entries (K).Active and then T.Entries (K).PID = PID));
      end loop;
   end Lookup_Process;

   procedure Issue_Step_Up
     (Grant       : out Step_Up_Grant;
      PID         : in  Unsigned_64;
      Domain_Word : in  Unsigned_64;
      Tier        : in  Secrets_Vault.Vault_Tier;
      Now_Ms      : in  Unsigned_64)
   is
      Exp : constant Unsigned_64 :=
        (if Now_Ms <= Unsigned_64'Last - Step_Up_Window_Ms then
            Now_Ms + Step_Up_Window_Ms
         else
            Unsigned_64'Last);
   begin
      Grant :=
        (Active        => True,
         PID           => PID,
         Domain_Word   => Domain_Word,
         Tier          => Tier,
         Expires_At_Ms => Exp);
   end Issue_Step_Up;

   procedure Clear_Step_Up (Grant : out Step_Up_Grant) is
   begin
      Grant :=
        (Active        => False,
         PID           => 0,
         Domain_Word   => 0,
         Tier          => Secrets_Vault.Tier_Vault,
         Expires_At_Ms => 0);
   end Clear_Step_Up;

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
   is
   begin
      Permit :=
        (Granted =>
           not Locked
           and then Caller_Claims_OK
           and then Caller_Active
           and then Domain_Matches
           and then ((Is_Admin_Tagged and then Has_Admin_Scope)
                     or else (Has_Write_Scope
                              and then (not Entry_Exists or else Holder_Matches))));
   end Request_Store_Permit;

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
   is
   begin
      Permit :=
        (Granted =>
           not Locked
           and then Caller_Claims_OK
           and then Caller_Active
           and then Domain_Matches
           and then Stored
           and then not Use_Revoked
           and then Has_Read_Scope
           and then Holder_Valid
           and then Holder_Matches);
   end Request_Read_Permit;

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
   is
   begin
      Permit :=
        (Granted =>
           Has_Login_Helper_Tag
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
   end Request_Login_Secret_Permit;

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
   is
   begin
      Permit :=
        (Granted =>
           Has_Login_Helper_Tag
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
   end Request_SSH_Sign_Secret_Permit;

   procedure Request_Target_Pin_Permit
     (Caller_Claims_OK : in  Boolean;
      Locked           : in  Boolean;
      Caller_Active    : in  Boolean;
      Domain_Matches   : in  Boolean;
      Is_Admin_Tagged  : in  Boolean;
      Has_Admin_Scope  : in  Boolean;
      Entry_Exists     : in  Boolean;
      Permit           : out Target_Pin_Permit)
   is
   begin
      Permit :=
        (Granted =>
           not Locked
           and then Caller_Claims_OK
           and then Caller_Active
           and then Domain_Matches
           and then Is_Admin_Tagged
           and then Has_Admin_Scope
           and then Entry_Exists);
   end Request_Target_Pin_Permit;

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
   is
   begin
      Permit :=
        (Granted =>
           not Locked
           and then Caller_Active
           and then Domain_Matches
           and then ((Is_Admin_Tagged and then Has_Admin_Scope)
                     or else (Has_Any_Scope
                              and then (not Entry_Exists or else Holder_Matches))));
   end Request_Status_Permit;

   procedure Request_Step_Up_Permit
     (Caller_Claims_OK : in  Boolean;
      Locked           : in  Boolean;
      Caller_Active    : in  Boolean;
      Domain_Matches   : in  Boolean;
      Is_Admin_Tagged  : in  Boolean;
      Has_Admin_Scope  : in  Boolean;
      Grant_Is_Valid   : in  Boolean;
      Permit           : out Step_Up_Permit)
   is
   begin
      Permit :=
        (Granted =>
           not Locked
           and then Caller_Claims_OK
           and then Caller_Active
           and then Domain_Matches
           and then Is_Admin_Tagged
           and then Has_Admin_Scope
           and then Grant_Is_Valid);
   end Request_Step_Up_Permit;

end Secrets_Identity_Policy;
