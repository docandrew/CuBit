------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  secrets.svc v0 (SEC-022): the secret store. Named secrets, used through
--  grants instead of environment variables, .env files, argv or settings
--  (CuBit.Secrets_Protocol).
--
--  @description
--  Values live in this process's memory only; a reboot forgets them, and
--  encryption at rest (TPM-sealed on the laptop) is a later slice. A value
--  is stored by a holder of the "secrets" endpoint (the console's
--  non-echoing (secrets.set ...)) and is never read back by it. Use hands
--  the value to the holder of the secret's use grant: a registered service
--  role, checked against the kernel's service registry, granted by this
--  program's typed startup parameters (the trusted plan) and revocable
--  until the next boot. Values are never logged; names and uses are.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with System;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Canonical_Readers;
with CuBit.Llm_Protocol;
with CuBit.Secrets_Protocol;
with CuBit.Broker_Domains;
with CuBit.Domain_Control_IPC;
with Domain_Control_ABI;
with Domain_Identities;
with Parameters;
with Startup;

procedure Main is
   package S_P renames CuBit.Secrets_Protocol;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DI renames Domain_Identities;
   use type DCA.Wire_Auth_Level;

   --  How many secrets v0 keeps (a named ceiling: the store refuses Full).
   Maximum_Secrets : constant := 16;
   subtype Secret_Index is Natural range 1 .. Maximum_Secrets;

   type Secret is record
      Used : Boolean := False;
      Name : String (1 .. S_P.Maximum_Name_Bytes) := [others => ' '];
      Name_Length : Natural range 0 .. S_P.Maximum_Name_Bytes := 0;
      Stored : Boolean := False;
      Value : String (1 .. S_P.Maximum_Value_Bytes) := [others => ' '];
      Value_Length : Natural range 0 .. S_P.Maximum_Value_Bytes := 0;
      --  The registered service role that may Use it (0: none).
      Holder : Unsigned_64 := 0;
      --  For non-System domain vaults: whether Revoke_Use withdrew domain use.
      Use_Revoked : Boolean := False;
   end record;
   type Secret_Array is array (Secret_Index) of Secret;
   Secrets : Secret_Array;

   ---------------------------------------------------------------------------
   --  Trust Domain broker_partitioned vaults + Principal Claims (CTX-001)
   ---------------------------------------------------------------------------
   Max_Domain_Vaults : constant := 16;
   subtype Vault_Count is Natural range 0 .. Max_Domain_Vaults;
   subtype Vault_Index is Vault_Count range 1 .. Max_Domain_Vaults;

   type Vault_Meta is record
      Vault_Slot         : Vault_Count         := 0;
      Require_Local      : Boolean             := False;
      Require_Step_Up    : Boolean             := False;
      Min_Auth           : DCA.Wire_Auth_Level := DCA.Auth_Unauthenticated;
      Current_Auth       : DCA.Wire_Auth_Level := DCA.Auth_Unauthenticated;
      Local_Present      : Boolean             := False;
      Confirmed_Recently : Boolean             := False;
   end record;

   Empty_Vault_Meta : constant Vault_Meta := (others => <>);

   package Domain_Policies is new CuBit.Broker_Domains
     (Ceiling        => Vault_Meta,
      Empty_Ceiling  => Empty_Vault_Meta,
      Max_Partitions => Max_Domain_Vaults);

   Policies   : Domain_Policies.Table;
   Vaults     : array (Vault_Index) of Secret_Array;
   Vault_Used : array (Vault_Index) of Boolean := [others => False];

   function Allocate_Vault return Vault_Count is
   begin
      for I in Vault_Index loop
         if not Vault_Used (I) then
            Vault_Used (I) := True;
            for J in Secret_Index loop
               Vaults (I) (J) := (others => <>);
            end loop;
            return I;
         end if;
      end loop;
      return 0;
   end Allocate_Vault;

   procedure Wipe (S : in out Secret);

   procedure Wipe_Vault (Slot : Vault_Index) is
   begin
      for J in Secret_Index loop
         Wipe (Vaults (Slot) (J));
         Vaults (Slot) (J) := (others => <>);
      end loop;
   end Wipe_Vault;

   function Is_Admin (From : Process_ID) return Boolean is
      Devmgr_Admin  : constant Process_ID := Registered_Driver (DRIVER_DEVMGR);
      Procmgr_Admin : constant Process_ID := Registered_Driver (DRIVER_PROCMGR);
   begin
      return
        (Devmgr_Admin /= No_Process and then From = Devmgr_Admin) or else
        (Procmgr_Admin /= No_Process and then From = Procmgr_Admin);
   end Is_Admin;

   --  The holder roles a startup parameter can name.
   function Role_Of (Holder : Parameters.Secret_Holder_Value) return Unsigned_64 is
     (case Holder is
         when Parameters.Llm_Service => CuBit.Llm_Protocol.Service_Role);

   function Find_In (Table : Secret_Array; Name : String) return Natural is
   begin
      for I in Secret_Index loop
         if Table (I).Used and then Table (I).Name (1 .. Table (I).Name_Length) = Name then
            return I;
         end if;
      end loop;
      return 0;
   end Find_In;

   --  The entry for Name, made when absent (0: the table is full).
   function Entry_For_In (Table : in out Secret_Array; Name : String) return Natural is
      Found : constant Natural := Find_In (Table, Name);
   begin
      if Found /= 0 then
         return Found;
      end if;
      for I in Secret_Index loop
         if not Table (I).Used then
            Table (I) := (Used => True, Name_Length => Name'Length, others => <>);
            Table (I).Name (1 .. Name'Length) := Name;
            return I;
         end if;
      end loop;
      return 0;
   end Entry_For_In;

   function Entry_For (Name : String) return Natural is
     (Entry_For_In (Secrets, Name));

   procedure Wipe (S : in out Secret) is
   begin
      S.Value := [others => ' '];
      S.Value_Length := 0;
      S.Stored := False;
   end Wipe;

   Client_Now : Process_ID := No_Process;

   procedure Send_Current (Label : Unsigned_32; Length : Unsigned_8;
                           W0 : Unsigned_64 := 0; W1 : Unsigned_64 := 0) is
      Ignore : Unsigned_64;
   begin
      Ignore := reply
        (Client_Now,
         (tag => (label => Label, length => Length, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0, words => [W0, W1, 0, 0], senderDomain => <>));
   end Send_Current;

   procedure Refuse (Why : S_P.Refusal) is
   begin
      Send_Current (S_P.Reply_Error, 1, Unsigned_64 (S_P.Refusal'Enum_Rep (Why)));
   end Refuse;

   function Image (Value : Unsigned_64) return String is
      Text : constant String := Value'Image;
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   procedure Serve_Table
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Name_Length : constant Unsigned_64 := Request.words (2);
      Value_Length : constant Unsigned_64 :=
        (if Request.tag.label = S_P.Store_Operation then Request.words (3) else 0);
      Span : constant Unsigned_64 :=
        (if Request.tag.label = S_P.Use_Operation then S_P.Maximum_Value_Bytes
         else Name_Length + Value_Length);
      Address : System.Address;
      Mapped_Bytes : Unsigned_64;
      Loan : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Acquired : Boolean;
   begin
      if Name_Length not in 1 .. S_P.Maximum_Name_Bytes
        or else Value_Length > S_P.Maximum_Value_Bytes
        or else Span < Name_Length
      then
         Refuse (S_P.Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (From, Span, Writable => True, Mem => Loan, Base => Address,
         Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then
         Refuse (S_P.Malformed_Request);
         return;
      end if;
      declare
         Page : String (1 .. Natural (Span)) with Import, Address => Address;
         Name : constant String := Page (1 .. Natural (Name_Length));
         Index : Natural;
         function Domain_Claims_Satisfied return Boolean is
           (not Is_Domain_Vault
            or else
              ((not Meta.Require_Local or else Meta.Local_Present)
               and then (not Meta.Require_Step_Up or else Meta.Confirmed_Recently)
               and then Meta.Current_Auth >= Meta.Min_Auth));
      begin
         if not S_P.Valid_Name (Name) then
            Page := [others => ' '];
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Bad_Name);
            return;
         end if;
         case Request.tag.label is
            when S_P.Store_Operation =>
               declare
                  Value : constant String := Page (Natural (Name_Length) + 1 .. Page'Last);
               begin
                  if not S_P.Valid_Value (Value) then
                     Page := [others => ' '];
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     Refuse (S_P.Bad_Value);
                     return;
                  end if;
                  Index := Entry_For_In (Table, Name);
                  if Index = 0 then
                     Page := [others => ' '];
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     Refuse (S_P.Full);
                     return;
                  end if;
                  Wipe (Table (Index));
                  Table (Index).Value (1 .. Value'Length) := Value;
                  Table (Index).Value_Length := Value'Length;
                  Table (Index).Stored := True;
                  Table (Index).Use_Revoked := False;
               end;
               --  The storer's copy goes at once.
               Page := [others => ' '];
               CuBit.Memory_Loans.Close_Mapped (Loan);
               CuBit.Log.Info ("secrets: stored " & Name & " for process " & Image (To_Word (From)));
               Send_Current (S_P.Reply_OK, 0);
            when S_P.Forget_Operation =>
               CuBit.Memory_Loans.Close_Mapped (Loan);
               if not Domain_Claims_Satisfied then
                  Refuse (S_P.Not_Granted);
                  return;
               end if;
               Index := Find_In (Table, Name);
               if Index /= 0 then
                  Wipe (Table (Index));
                  CuBit.Log.Info ("secrets: forgot " & Name);
               end if;
               Send_Current (S_P.Reply_OK, 0);
            when S_P.Status_Operation =>
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Index := Find_In (Table, Name);
               Send_Current (S_P.Reply_OK, 2,
                             (if Index /= 0 and then Table (Index).Stored then 1 else 0),
                             (if Index /= 0 then Table (Index).Holder else 0));
            when S_P.Revoke_Use_Operation =>
               CuBit.Memory_Loans.Close_Mapped (Loan);
               if not Domain_Claims_Satisfied then
                  Refuse (S_P.Not_Granted);
                  return;
               end if;
               Index := Find_In (Table, Name);
               if Index /= 0 then
                  if Table (Index).Holder /= 0 then
                     CuBit.Log.Info ("secrets: use grant for " & Name & " revoked from role " &
                                     Image (Table (Index).Holder));
                     Table (Index).Holder := 0;
                  end if;
                  Table (Index).Use_Revoked := True;
               end if;
               Send_Current (S_P.Reply_OK, 0);
            when S_P.Use_Operation =>
               Index := Find_In (Table, Name);
               Page := [others => ' '];
               declare
                  Allowed : Boolean := False;
               begin
                  if Index /= 0 then
                     if Is_Domain_Vault then
                        Allowed :=
                          not Table (Index).Use_Revoked and then
                          (Table (Index).Holder = 0 or else
                           Registered_Driver (Table (Index).Holder) = From) and then
                          Domain_Claims_Satisfied;
                     else
                        Allowed :=
                          Table (Index).Holder /= 0 and then
                          Registered_Driver (Table (Index).Holder) = From;
                     end if;
                  end if;
                  if not Allowed then
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     CuBit.Log.Warning ("secrets: use of " & Name & " refused to process " &
                                        Image (To_Word (From)));
                     Refuse (S_P.Not_Granted);
                  elsif not Table (Index).Stored then
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     Refuse (S_P.Not_Stored);
                  else
                     declare
                        S : Secret renames Table (Index);
                     begin
                        Page (1 .. S.Value_Length) := S.Value (1 .. S.Value_Length);
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                        CuBit.Log.Info ("secrets: " & Name & " used by process " &
                                        Image (To_Word (From)));
                        Send_Current (S_P.Reply_OK, 1, Unsigned_64 (S.Value_Length));
                     end;
                  end if;
               end;
            when others =>
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Refuse (S_P.Malformed_Request);
         end case;
      end;
   end Serve_Table;

   procedure Serve (From : Process_ID; Request : Message) is
      Permitted : Boolean;
      Is_System : Boolean;
      Meta      : Vault_Meta;
   begin
      Domain_Policies.Lookup_Active (Policies, Request.senderDomain, Permitted, Is_System, Meta);
      if Is_System then
         Serve_Table (From, Request, Secrets, Is_Domain_Vault => False, Meta => Empty_Vault_Meta);
         return;
      elsif not Permitted or else Meta.Vault_Slot = 0 then
         Refuse (S_P.Not_Granted);
         return;
      end if;
      Serve_Table
        (From, Request, Vaults (Meta.Vault_Slot), Is_Domain_Vault => True, Meta => Meta);
   end Serve;

   procedure Handle_Domain_Control (From : Process_ID; Request : Message) is
      use type Domain_Policies.Update_Result;
   begin
      if not Is_Admin (From) then
         Send_Current (DCA.Reply_Broker_Denied, 0);
         return;
      end if;

      case Request.tag.label is
         when DCA.Op_Set_Domain_Ceiling =>
            declare
               Spec       : DCA.Secrets_Ceiling_Spec;
               Valid      : Boolean;
               Found      : Boolean;
               Configured : Boolean;
               Frozen     : Boolean;
               Meta       : Vault_Meta;
               Alloc_New  : Boolean := False;
               Status     : Domain_Policies.Update_Result;
               pragma Warnings (Off, Configured);
               pragma Warnings (Off, Frozen);
            begin
               DCA.Decode_Secrets_Ceiling
                 (DCI.Words_Of (Request), Natural (Request.tag.length), Spec, Valid);
               if not Valid then
                  Send_Current (DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               Domain_Policies.Lookup_Stored
                 (Policies, Spec.Domain, Found, Configured, Frozen, Meta);
               if not Found then
                  Meta := Empty_Vault_Meta;
               end if;
               if Meta.Vault_Slot = 0 then
                  Meta.Vault_Slot := Allocate_Vault;
                  if Meta.Vault_Slot = 0 then
                     Send_Current (DCA.Reply_Broker_Full, 0);
                     return;
                  end if;
                  Alloc_New := True;
               end if;
               Meta.Require_Local := Spec.Require_Local;
               Meta.Require_Step_Up := Spec.Require_Step_Up;
               Meta.Min_Auth := Spec.Min_Auth;
               if Spec.Has_Claims then
                  Meta.Current_Auth := Spec.Current_Auth;
                  Meta.Local_Present := Spec.Local_Present;
                  Meta.Confirmed_Recently := Spec.Confirmed_Recently;
               end if;
               Domain_Policies.Set_Ceiling (Policies, Spec.Domain, Meta, Status);
               if Status in Domain_Policies.Inserted | Domain_Policies.Updated then
                  Send_Current (DCA.Reply_Broker_OK, 0);
               else
                  if Alloc_New and then Meta.Vault_Slot /= 0 then
                     Vault_Used (Meta.Vault_Slot) := False;
                  end if;
                  Send_Current
                    ((if Status = Domain_Policies.Table_Full
                      then DCA.Reply_Broker_Full
                      else DCA.Reply_Broker_Invalid), 0);
               end if;
            end;

         when DCA.Op_Freeze_Domain =>
            declare
               Target : DI.Domain_Identity;
               Valid  : Boolean;
               Status : Domain_Policies.Update_Result;
            begin
               DCA.Decode_Domain_Target
                 (DCI.Words_Of (Request), Natural (Request.tag.length), Target, Valid);
               if not Valid or else not DCA.Is_Restricted_Domain (Target) then
                  Send_Current (DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               Domain_Policies.Freeze (Policies, Target, Status);
               Send_Current
                 ((if Status in Domain_Policies.Inserted | Domain_Policies.Updated
                   then DCA.Reply_Broker_OK
                   else DCA.Reply_Broker_Full), 0);
            end;

         when DCA.Op_Unfreeze_Domain =>
            declare
               Target : DI.Domain_Identity;
               Valid  : Boolean;
               Found  : Boolean;
            begin
               DCA.Decode_Domain_Target
                 (DCI.Words_Of (Request), Natural (Request.tag.length), Target, Valid);
               if not Valid or else not DCA.Is_Restricted_Domain (Target) then
                  Send_Current (DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               Domain_Policies.Unfreeze (Policies, Target, Found);
               Send_Current
                 ((if Found then DCA.Reply_Broker_OK else DCA.Reply_Broker_Invalid), 0);
            end;

         when DCA.Op_Revoke_Domain =>
            declare
               Target   : DI.Domain_Identity;
               Valid    : Boolean;
               Removed  : Boolean;
               Old_Meta : Vault_Meta;
            begin
               DCA.Decode_Domain_Target
                 (DCI.Words_Of (Request), Natural (Request.tag.length), Target, Valid);
               if not Valid or else not DCA.Is_Restricted_Domain (Target) then
                  Send_Current (DCA.Reply_Broker_Invalid, 0);
                  return;
               end if;
               Domain_Policies.Revoke (Policies, Target, Removed, Old_Meta);
               if Removed and then Old_Meta.Vault_Slot /= 0 then
                  Wipe_Vault (Old_Meta.Vault_Slot);
                  Vault_Used (Old_Meta.Vault_Slot) := False;
               end if;
               Send_Current (DCA.Reply_Broker_OK, 0);
            end;

         when others =>
            Send_Current (DCA.Reply_Broker_Invalid, 0);
      end case;
   end Handle_Domain_Control;

   From : Process_ID;
   Request : Message;
   Found : Boolean;
   Ignore : Unsigned_64;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Log.Info ("secrets: starting (v0: in memory only, not encrypted at rest)");
   declare
      Granted : constant String := CuBit.Canonical_Readers.Image (Parameters.Value.grant.secret);
      Index : Natural;
   begin
      if not S_P.Valid_Name (Granted) then
         CuBit.Log.Warning ("secrets: the granted secret's name is invalid; no grant");
      else
         Index := Entry_For (Granted);
         if Index /= 0 then
            Secrets (Index).Holder := Role_Of (Parameters.Value.grant.holder);
            CuBit.Log.Info ("secrets: " & Granted & " may be used by role " &
                            Image (Secrets (Index).Holder));
         end if;
      end if;
   end;
   Ignore := registerDriver (S_P.Service_Role, Startup.Registration);
   if Ignore = Unsigned_64'Last then
      CuBit.Log.Warning ("secrets: registration failed");
      return;
   end if;
   CuBit.Handles.IPC.Accept_Handles (4);
   CuBit.Log.Info ("secrets: ready");
   loop
      Poll_Service_Request (From, Request, Found);
      Client_Now := From;
      if Found then
         case Request.tag.label is
            when S_P.Store_Operation | S_P.Forget_Operation | S_P.Status_Operation |
                 S_P.Use_Operation | S_P.Revoke_Use_Operation =>
               Serve (From, Request);
            when DCA.Op_Set_Domain_Ceiling | DCA.Op_Freeze_Domain |
                 DCA.Op_Unfreeze_Domain | DCA.Op_Revoke_Domain =>
               Handle_Domain_Control (From, Request);
            when others =>
               Refuse (S_P.Malformed_Request);
         end case;
      elsif Wait_For_Activity_Until (Unsigned_64'Last) = Unavailable then
         CuBit.Log.Warning ("secrets: activity wait unavailable");
         return;
      end if;
   end loop;
end Main;
