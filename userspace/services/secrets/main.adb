------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  secrets.svc (SEC-022 + Phase 0.2): capability-scoped secret store with
--  FIPS 140-3 AES-256-GCM at-rest vault sealing.
--
--  @description
--  Each Trust Domain gets its own isolated vault (up to 64 vaults, 128 secrets
--  per vault, heap-allocated on demand). When the optional filesystem service
--  is present and a vault is unlocked via Unlock_Vault_Operation (passphrase
--  via PBKDF2-HMAC-SHA256 or 256-bit hardware/PIV key via HKDF-SHA256), the
--  vault is persisted atomically under @system/secrets/vault-<domain>.cbvt
--  sealed with AES-256-GCM (NIST SP 800-38D) and fresh 96-bit nonces from
--  SPARKTLS.RBG (SP 800-90A/C HMAC-DRBG). Without unlock or without
--  filesystem, secrets.svc retains v0 RAM-only behavior for minimal/test boots.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Console_Route;
with CuBit.Foundation;
with CuBit.Foundation.Service;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Secure_Zero;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Monotonic;
with CuBit.Deadlines;
with CuBit.Canonical_Readers;
with CuBit.Llm_Protocol;
with CuBit.TLS_Protocol;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;
with CuBit.TPM_Protocol;
with HWKey_Protocol;
with CuBit.System_Facts;
with CuBit.Broker_Domains;
with CuBit.Domain_Control_IPC;
with Domain_Control_ABI;
with Domain_Identities;
with Parameters;
with Startup;
with Memory_Object_ABI;
with SPARKNaCl; use SPARKNaCl;
with SPARKTLS.RBG;
with SPARKTLSCrypto.Hashing.SHA384;
with SPARKTLSCrypto.P256.Point;
with Secrets_Vault;
with Secrets_Dispatch_Guard;
with Secrets_RAM_Shield;
with Secrets_Identity_Policy;
with Secrets_CBVT_Codec;
with Secrets_Wire_Codec;
with Login_Loan_Attestation;
with Service_Handoff_ABI;
with Secrets_Handoff_ABI;
with SPARKNaCl.Hashing.SHA384;
with TPM2_Protocol;
with TPM2_Policy_Authorize;
with X509;
with Ada.Unchecked_Deallocation;
with CuBit.Signed_Admission;
with CuBit.Signed_Admission.Certificates;
with CuBit.Signed_Admission.Envelopes;
with CuBit.Signed_Admission.Trust_Lists;
with CuBit_Gatekeeper_Policy;
with CuBit.Signing_Keys;
with CuBit.Certificate_Encoder;
with CuBit.Program_Signing;

procedure Main is
   package S_P renames CuBit.Secrets_Protocol;
   package F   renames CuBit.Foundation;
   package LHP renames CuBit.Login_Helper_Protocol;
   package TP  renames CuBit.TPM_Protocol;
   package HWP renames HWKey_Protocol;
   package FS renames CuBit.Filesystems;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DI renames Domain_Identities;
   package SA renames CuBit.Signed_Admission;
   package CE renames CuBit.Certificate_Encoder;
   package SK renames CuBit.Signing_Keys;
   package PS  renames CuBit.Program_Signing;
   package SRS renames Secrets_RAM_Shield;
   package SDG renames Secrets_Dispatch_Guard;
   package SIP renames Secrets_Identity_Policy;
   package SCC renames Secrets_CBVT_Codec;
   package SWC renames Secrets_Wire_Codec;
   use type DCA.Wire_Auth_Level;
   use type Secrets_Vault.Seal_Status;
   use type Secrets_Vault.KDF_Algorithm;
   use type Secrets_Vault.Vault_Tier;
   use type Secrets_Vault.Slot_Kind;
   use type Secrets_Vault.Payload_Kind;
   use type SRS.Shield_Status;
   use type SDG.Op_Class;
   use type SCC.Codec_Status;
   use type SPARKTLS.RBG.RBG_Status;
   use type CE.Issue_Result;
   use type PS.Signing_Result;

   --  Up to 128 secrets per vault, allocated on demand on the heap.
   Maximum_Secrets : constant := 128;
   subtype Secret_Index is Natural range 1 .. Maximum_Secrets;

   type Secret is record
      Used : Boolean := False;
      Name : String (1 .. S_P.Maximum_Name_Bytes) := [others => ' '];
      Name_Length : Natural range 0 .. S_P.Maximum_Name_Bytes := 0;
      Stored : Boolean := False;
      --  SEC-029.5: Dormant secret values are NEVER held in plaintext RAM;
      --  they stay AES-256-GCM encrypted under the tier's per-unlock Shield_Key.
      Shielded : SRS.Shielded_Entry;
      --  SEC-029.1: Signed package identity (e.g. "com.cubit-os.mail") that owns
      --  this secret within its Trust Domain. Replaces ephemeral PID holders.
      Holder_ID : SIP.Identity_String := SIP.Empty_Identity;
      --  SEC-029.2 / SEC-029.7: Pinned egress targets permitted for Scope.Login_Helper.
      Target_Count : SIP.Target_Count := 0;
      Targets      : SIP.Target_List  := [others => SIP.Empty_Target];
      --  Whether Revoke_Use withdrew use/delegation on this secret.
      Use_Revoked : Boolean := False;
   end record;
   type Secret_Array is array (Secret_Index) of Secret;
   type Secret_Array_Access is access Secret_Array;

   --  Local developer signing key + builder certs with algorithm metadata
   --  (SIGN-001 slice 5, crypto-agile). Heap-allocated on demand per vault;
   --  private key scalar stays RAM-shielded under Shield_Key when idle and is
   --  zeroized on lock or domain revocation, NEVER leaving secrets.svc.
   Builder_Blob_Version : constant Unsigned_16 := 1;
   type Builder_Key_State is record
      Present      : Boolean := False;
      Suite        : S_P.Signature_Suite := S_P.ECDSA_P384_SHA384;
      Digest       : S_P.Digest_Algorithm := S_P.SHA_384;
      CA_Len       : X509.N32 := 0;
      CA_DER       : CE.Encoded_Certificate := [others => 0];
      Leaf_Len     : X509.N32 := 0;
      Leaf_DER     : CE.Encoded_Certificate := [others => 0];
      Shielded_Key : SRS.Shielded_Scalar;
   end record;
   type Builder_Key_Access is access Builder_Key_State;

   --  SEC-029.4 / SEC-029.6: Non-secret hardware binding metadata type from
   --  SPARK-proved Secrets_Wire_Codec (.hwmeta "CBHM" v1).
   subtype HW_Binding_Meta is SWC.HW_Binding_Meta;

   --  Persistence & 3-tier Safe Deposit Box state attached to each tier once
   --  unlocked via Unlock_Vault (CTX-002.2: CBVT v2 multi-keyslot + rate-limit).
   type Seal_State is record
      Persistence_Enabled   : Boolean                       := False;
      Locked                : Boolean                       := False;
      Require_Hardware_Only : Boolean                       := False;
      Missing_Blob_Tamper   : Boolean                       := False;
      Tier                  : Secrets_Vault.Vault_Tier      := Secrets_Vault.Tier_Domain;
      Domain_Word           : Unsigned_64                   := 0;
      Generation            : Unsigned_64                   := 0;
      Revocation_Floor      : Unsigned_64                   := 0;
      Master_Key            : Secrets_Vault.Vault_Key       := [others => 0];
      Shield                : SRS.Shield_Context;
      Slots                 : Secrets_Vault.Key_Slot_Array;
      Last_Slot_Mask        : Unsigned_32                   := 0;
      Throttle              : Secrets_Vault.Unlock_Throttle := (others => <>);
      Builder               : Builder_Key_Access            := null;
      HW_Meta               : HW_Binding_Meta;
   end record;

   type Tier_Store is record
      Table : Secret_Array_Access := null;
      Seal  : Seal_State;
   end record;

   type Domain_Tier_Set is array (Secrets_Vault.Vault_Tier) of Tier_Store;

   function Make_Tier_Set (Domain_Word : Unsigned_64; Is_System : Boolean) return Domain_Tier_Set is
      Result : Domain_Tier_Set;
   begin
      for T in Secrets_Vault.Vault_Tier loop
         Result (T).Table := null;
         Result (T).Seal :=
           (Persistence_Enabled   => False,
            --  Tier_Vault (Safe Deposit Box) starts strictly LOCKED until
            --  explicitly unlocked with a passphrase / hardware key / recovery key.
            Locked                => (T = Secrets_Vault.Tier_Vault),
            Require_Hardware_Only => False,
            Missing_Blob_Tamper   => False,
            Tier                  => T,
            Domain_Word           => Domain_Word,
            Generation            => 0,
            Revocation_Floor      => 0,
            Master_Key            => [others => 0],
            Shield                => <>,
            Slots                 => <>,
            Last_Slot_Mask        => 0,
            Throttle              => (others => <>),
            Builder               => null,
            HW_Meta               => <>);
         SRS.Clear_Context (Result (T).Seal.Shield);
         Secrets_Vault.Clear_Slots (Result (T).Seal.Slots);
      end loop;
      if Is_System then
         Result (Secrets_Vault.Tier_System).Table := new Secret_Array;
      else
         Result (Secrets_Vault.Tier_Domain).Table := new Secret_Array;
      end if;
      return Result;
   end Make_Tier_Set;

   procedure Ensure_Tier_Table (Store : in out Tier_Store) is
   begin
      if Store.Table = null then
         Store.Table := new Secret_Array;
      end if;
   end Ensure_Tier_Table;

   System_Tiers : Domain_Tier_Set := Make_Tier_Set (0, Is_System => True);
   Secrets : Secret_Array renames System_Tiers (Secrets_Vault.Tier_System).Table.all;

   ---------------------------------------------------------------------------
   --  Trust Domain broker_partitioned 3-tier vaults + Principal Claims (CTX-002.2)
   ---------------------------------------------------------------------------
   Max_Domain_Vaults : constant := 64;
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

   Policies     : Domain_Policies.Table;
   Domain_Tiers : array (Vault_Index) of Domain_Tier_Set;
   Vault_Used   : array (Vault_Index) of Boolean := [others => False];

   --  SEC-029.1: procmgr-attested signed package identities & Scope.Secrets table.
   Proc_Table   : SIP.Process_Table;
   --  SEC-029.3: Server-side step-up grant (populated by Step_Up_Authenticate).
   Active_Step_Up : SIP.Step_Up_Grant;

   --  Optional filesystem persistence channel (@system/secrets/).
   FS_Available : Boolean := False;
   FS_Endpoint  : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   FS_Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   FS_Buf_Addr  : System.Address := System.Null_Address;
   FS_Buf_Pages : constant := 16;  --  64 KiB (>= Secrets_Vault.Maximum_Blob_Bytes)
   FS_Buf_Bytes : constant := FS_Buf_Pages * 4_096;
   RBG_Ready    : Boolean := False;

   --  SEC-029.7 C1: Per-boot 256-bit FIPS HMAC-SHA384 key & one-shot replay
   --  table verifying tls.svc Login Loan Attestation Tickets (zero direct
   --  secrets.svc -> tls.svc capability; synced once via procmgr Policy_Tag).
   Login_Attest_Key       : Login_Loan_Attestation.Attest_Key :=
     Login_Loan_Attestation.Zero_Key;
   Login_Attest_Key_Ready : Boolean := False;
   Login_Replay_Table     : Login_Loan_Attestation.Replay_Table;

   --  SEC-029.4: Optional direct hardware sealing channels (badged by procmgr).
   TPM_Available         : Boolean := False;
   TPM_PCR_Policy_Active : Boolean := False;
   TPM_Endpoint          : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   HWKey_Available : Boolean := False;
   HWKey_Endpoint  : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   HW_Loan         : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   HW_Loan_Ready   : Boolean := False;

   procedure Apply_Persisted_Lock_State (Store : in out Tier_Store);

   function Allocate_Vault (Domain_Word : Unsigned_64) return Vault_Count is
   begin
      for I in Vault_Index loop
         if not Vault_Used (I) then
            Vault_Used (I) := True;
            Domain_Tiers (I) := Make_Tier_Set (Domain_Word, Is_System => False);
            --  SEC-029.1/6 fail-closed invariant: check persisted .cbvt/.bak
            --  AND TPM NV anti-rollback floor on Tier_Domain and Tier_Vault.
            Apply_Persisted_Lock_State (Domain_Tiers (I) (Secrets_Vault.Tier_Domain));
            Apply_Persisted_Lock_State (Domain_Tiers (I) (Secrets_Vault.Tier_Vault));
            return I;
         end if;
      end loop;
      return 0;
   end Allocate_Vault;

   procedure Wipe (S : in out Secret);

   procedure Wipe_Table (Table : in out Secret_Array) is
   begin
      for J in Secret_Index loop
         Wipe (Table (J));
         Table (J) := (others => <>);
      end loop;
   end Wipe_Table;

   procedure Wipe_Builder_Key (State : in out Seal_State) is
   begin
      if State.Builder /= null then
         SRS.Clear_Scalar (State.Builder.Shielded_Key);
         State.Builder.Present := False;
         State.Builder.CA_Len := 0;
         State.Builder.Leaf_Len := 0;
         State.Builder.CA_DER := [others => 0];
         State.Builder.Leaf_DER := [others => 0];
      end if;
   end Wipe_Builder_Key;

   procedure Wipe_Seal_Key (State : in out Seal_State) is
      Cur_Mask : constant Unsigned_32 := Secrets_Vault.Slot_Mask (State.Slots);
   begin
      if Cur_Mask /= 0 then
         State.Last_Slot_Mask := Cur_Mask;
      end if;
      Secrets_Vault.Zeroize (State.Master_Key);
      SRS.Clear_Context (State.Shield);
      Secrets_Vault.Clear_Slots (State.Slots);
      Wipe_Builder_Key (State);
      State.Locked := True;
   end Wipe_Seal_Key;

   procedure Lock_Tier_Store (Store : in out Tier_Store) is
   begin
      if Store.Table /= null then
         Wipe_Table (Store.Table.all);
      end if;
      Wipe_Seal_Key (Store.Seal);
   end Lock_Tier_Store;

   procedure Wipe_Vault (Slot : Vault_Index) is
   begin
      for T in Secrets_Vault.Vault_Tier loop
         Lock_Tier_Store (Domain_Tiers (Slot) (T));
         Domain_Tiers (Slot) (T).Seal.Throttle := (others => <>);
         Domain_Tiers (Slot) (T).Seal.Generation := 0;
         Domain_Tiers (Slot) (T).Seal.Revocation_Floor := 0;
         Domain_Tiers (Slot) (T).Seal.Persistence_Enabled := False;
         Domain_Tiers (Slot) (T).Seal.Last_Slot_Mask := 0;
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

   --  The holder package identities a startup parameter can name.
   function Holder_Identity_Of (Holder : Parameters.Secret_Holder_Value) return SIP.Identity_String is
     (case Holder is
         when Parameters.Llm_Service => SIP.Make_Identity ("com.cubit.llm"),
         when Parameters.Login_Check => SIP.Make_Identity ("com.cubit.login-helpers-check"));

   function Protocol_Mask_Of (Proto : Parameters.Secret_Protocol_Value) return LHP.Protocol_Mask is
     (case Proto is
         when Parameters.HTTP_API_Key    => LHP.Proto_Bit_HTTP_API_Key,
         when Parameters.IMAP_Login      => LHP.Proto_Bit_IMAP_Login,
         when Parameters.SMTP_Auth_Plain => LHP.Proto_Bit_SMTP_Auth_Plain,
         when Parameters.HTTP_Bearer     => LHP.Proto_Bit_HTTP_Bearer,
         when Parameters.HTTP_Basic      => LHP.Proto_Bit_HTTP_Basic);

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

   procedure Zeroize_String (Text : in out String) is
   begin
      CuBit.Secure_Zero.Wipe_String (Text);
   end Zeroize_String;

   procedure Wipe (S : in out Secret) is
   begin
      SRS.Clear_Entry (S.Shielded);
      S.Stored := False;
   end Wipe;

   procedure String_To_Bytes
     (Text : String;
      Dest : out Byte_Seq)
   is
   begin
      for I in Text'Range loop
         Dest (Dest'First + N32 (I - Text'First)) := Byte (Character'Pos (Text (I)));
      end loop;
   end String_To_Bytes;

   function Make_Caller_Claims
     (Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta) return Secrets_Vault.Caller_Claims is
     (Is_System          => (not Is_Domain_Vault),
      Domain_Permitted   => True,
      Require_Local      => Meta.Require_Local,
      Require_Step_Up    => Meta.Require_Step_Up,
      Min_Auth           => Unsigned_8 (DCA.Wire_Auth_Level'Enum_Rep (Meta.Min_Auth)),
      Current_Auth       => Unsigned_8 (DCA.Wire_Auth_Level'Enum_Rep (Meta.Current_Auth)),
      Local_Present      => Meta.Local_Present,
      Confirmed_Recently => Meta.Confirmed_Recently);

   --  Builder operations are authorized only through the kernel-badged
   --  builder endpoint tag; ordinary System-domain secrets callers are
   --  refused even in the System tier.
   procedure Check_Builder_Permit
     (Request : Message;
      Caller  : Secrets_Vault.Caller_Claims;
      State   : Seal_State;
      Permit  : out Secrets_Vault.Builder_Permit)
   is
      Effective : Secrets_Vault.Caller_Claims := Caller;
   begin
      if Request.authorityTag /= S_P.Builder_Authority_Tag then
         Effective.Is_System := False;
      end if;
      Secrets_Vault.Request_Builder_Permit (Effective, State.Tier, State.Locked, Permit);
   end Check_Builder_Permit;

   --  Display role summary for legacy List_Metadata_Operation rows (updated to
   --  full Holder_ID strings + allowed targets in Slice 4 alongside secrets.app).
   function Metadata_Role_Hint (Id : SIP.Identity_String) return Unsigned_64 is
   begin
      if Id.Len = 0 then
         return 0;
      elsif SIP.Identities_Equal (Id, SIP.Make_Identity ("com.cubit.llm")) then
         return CuBit.Llm_Protocol.Service_Role;
      else
         return 1;
      end if;
   end Metadata_Role_Hint;

   ---------------------------------------------------------------------------
   --  FIPS AES-256-GCM vault serialization & filesystem persistence
   ---------------------------------------------------------------------------
   Hex_Digits : constant array (Unsigned_64 range 0 .. 15) of Character := "0123456789abcdef";

   function Hex_64 (Val : Unsigned_64) return String is
      Out_Str : String (1 .. 16);
      V       : Unsigned_64 := Val;
   begin
      for I in reverse Out_Str'Range loop
         Out_Str (I) := Hex_Digits (V and 16#F#);
         V := Shift_Right (V, 4);
      end loop;
      return Out_Str;
   end Hex_64;

   function Tier_Tag (T : Secrets_Vault.Vault_Tier) return String is
     (case T is
         when Secrets_Vault.Tier_System => "sys",
         when Secrets_Vault.Tier_Domain => "dom",
         when Secrets_Vault.Tier_Vault  => "vlt");

   function CBVT_Path
     (Prefix      : String;
      Tier        : Secrets_Vault.Vault_Tier;
      Domain_Word : Unsigned_64;
      Temp        : Boolean := False;
      Backup      : Boolean := False) return String
   is
      Base : constant String :=
        "@system/secrets/" & Prefix & "-" & Tier_Tag (Tier) & "-" & Hex_64 (Domain_Word) & ".cbvt"
        & (if Backup then ".bak" else "");
   begin
      return (if Temp then Base & ".tmp" else Base);
   end CBVT_Path;

   procedure Put_U16_LE (Buf : in out Byte_Seq; Pos : N32; V : Unsigned_16) is
   begin
      Buf (Pos)     := Byte (V and 16#FF#);
      Buf (Pos + 1) := Byte (Shift_Right (V, 8) and 16#FF#);
   end Put_U16_LE;

   function Get_U16_LE (Buf : Byte_Seq; Pos : N32) return Unsigned_16 is
     (Unsigned_16 (Buf (Pos)) or Shift_Left (Unsigned_16 (Buf (Pos + 1)), 8));

   function Get_U64_LE (Buf : Byte_Seq; Pos : N32) return Unsigned_64 is
      V : Unsigned_64 := 0;
   begin
      for K in N32 range 0 .. 7 loop
         V := V or Shift_Left (Unsigned_64 (Buf (Pos + K)), Natural (K) * 8);
      end loop;
      return V;
   end Get_U64_LE;

   procedure Place_FS_String (Offset : Natural; Text : String) is
      Dest : String (1 .. Text'Length)
        with Import, Address => FS_Buf_Addr + Storage_Offset (Offset);
   begin
      Dest := Text;
   end Place_FS_String;

   function FS_Call_Lent (Req : in out Message; Writable : Boolean) return Unsigned_32 is
   begin
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (FS_Endpoint, Req, FS_Loan, Writable => Writable,
         Deadline => CuBit.Messages.Wait_Forever);
      return Req.tag.label;
   end FS_Call_Lent;

   function FS_Call (Req : in out Message) return Unsigned_32 is
   begin
      Req.tag := capCall (FS_Endpoint, Req, CuBit.Messages.Wait_Forever);
      return Req.tag.label;
   end FS_Call;

   procedure Ensure_Dir (Dir : String) is
      Req : Message :=
        (tag => (label => FS.OP_MKDIR, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => 0, 1 => Unsigned_64 (Dir'Length), 2 => 0, 3 => 0],
         senderDomain => <>);
      Lbl : Unsigned_32;
   begin
      if not FS_Available then
         return;
      end if;
      Place_FS_String (0, Dir);
      Lbl := FS_Call_Lent (Req, Writable => False);
      if Lbl /= FS.REPLY_OK and then Lbl /= FS.REPLY_ALREADY_EXISTS then
         CuBit.Log.Warning ("secrets: mkdir " & Dir & " failed (reply" & Unsigned_32'Image (Lbl) & ")");
      end if;
   end Ensure_Dir;

   procedure FS_Close (FD : FS.File_Handle) is
      Req    : Message := FS.Close_Request (FD);
      Ignore : constant Unsigned_32 := FS_Call (Req);
      pragma Unreferenced (Ignore);
   begin
      null;
   end FS_Close;

   function File_Exists (Path : String) return Boolean is
      Req : Message;
      Lbl : Unsigned_32;
      FD  : FS.File_Handle;
   begin
      if not FS_Available then
         return False;
      end if;
      Place_FS_String (0, Path);
      Req := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
      Lbl := FS_Call_Lent (Req, Writable => False);
      if Lbl = FS.REPLY_OK then
         FD := FS.File_Handle (Req.words (0));
         FS_Close (FD);
         return True;
      end if;
      return False;
   end File_Exists;

   function HWMeta_Path
     (Tier        : Secrets_Vault.Vault_Tier;
      Domain_Word : Unsigned_64;
      Temp        : Boolean := False) return String
   is
      Base : constant String :=
        "@system/secrets/tier-" & Tier_Tag (Tier) & "-" & Hex_64 (Domain_Word) & ".hwmeta";
   begin
      return (if Temp then Base & ".tmp" else Base);
   end HWMeta_Path;

   procedure Read_Vault_File
     (Path    : String;
      Blob    : out Byte_Seq;
      Length  : out N32;
      Found   : out Boolean;
      OK      : out Boolean);

   function Write_Atomic_File (Tmp_Path, Final_Path : String; Blob : Byte_Seq) return Boolean;

   procedure Load_HW_Meta (State : in out Seal_State) is
      Buf    : SWC.HWMeta_Buffer := [others => 0];
      Len    : N32 := 0;
      Found  : Boolean := False;
      OK     : Boolean := False;
      Dec_OK : Boolean := False;
      Parsed : SWC.HW_Binding_Meta;
   begin
      if not FS_Available then
         return;
      end if;
      Read_Vault_File (HWMeta_Path (State.Tier, State.Domain_Word), Buf, Len, Found, OK);
      if not OK or else not Found or else Len /= SWC.HWMeta_Blob_Bytes then
         return;
      end if;
      SWC.Decode_HW_Meta (Buf, Parsed, Dec_OK);
      if Dec_OK then
         State.HW_Meta := Parsed;
      end if;
   end Load_HW_Meta;

   function Save_HW_Meta (State : Seal_State) return Boolean is
      Buf : SWC.HWMeta_Buffer;
   begin
      if not FS_Available then
         return False;
      end if;
      SWC.Encode_HW_Meta (State.HW_Meta, Buf);
      return Write_Atomic_File
        (HWMeta_Path (State.Tier, State.Domain_Word, Temp => True),
         HWMeta_Path (State.Tier, State.Domain_Word, Temp => False),
         Buf);
   end Save_HW_Meta;

   function TPM_NV_Slot_For
     (Tier        : Secrets_Vault.Vault_Tier;
      Domain_Word : Unsigned_64) return Unsigned_64
   is
   begin
      if Domain_Word = 0 then
         case Tier is
            when Secrets_Vault.Tier_System => return 0;
            when Secrets_Vault.Tier_Vault  => return 1;
            when Secrets_Vault.Tier_Domain => return 2;
         end case;
      end if;
      return 3 + ((Domain_Word xor Shift_Right (Domain_Word, 16)
                   xor Unsigned_64 (Secrets_Vault.Vault_Tier'Pos (Tier))) mod 13);
   end TPM_NV_Slot_For;

   function TPM_NV_Read_Floor
     (Tier        : Secrets_Vault.Vault_Tier;
      Domain_Word : Unsigned_64) return Unsigned_64
   is
      Msg : Message :=
        (tag => (label => TP.Op_NV_Read_Counter, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => TPM_NV_Slot_For (Tier, Domain_Word), others => 0],
         senderDomain => <>);
      DL  : Unsigned_64;
      Tag : MessageTag;
   begin
      if not TPM_Available or else not CuBit.Handles.Valid (TPM_Endpoint) then
         return 0;
      end if;
      DL  := CuBit.Deadlines.Kernel_Word
        (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 3_000));
      Tag := capCall (TPM_Endpoint, Msg, DL);
      if Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_OK then
         return Msg.words (0);
      end if;
      return 0;
   end TPM_NV_Read_Floor;

   function TPM_NV_Advance
     (Tier        : Secrets_Vault.Vault_Tier;
      Domain_Word : Unsigned_64;
      Target_Gen  : Unsigned_64) return Boolean
   is
      Slot : constant Unsigned_64 := TPM_NV_Slot_For (Tier, Domain_Word);
      Cur  : Unsigned_64;
      Msg  : Message;
      DL   : Unsigned_64;
      Tag  : MessageTag;
   begin
      if not TPM_Available or else not CuBit.Handles.Valid (TPM_Endpoint) then
         return True;
      end if;
      Cur := TPM_NV_Read_Floor (Tier, Domain_Word);
      if Cur >= Target_Gen then
         return True;
      end if;
      for Step in 1 .. 8 loop
         pragma Unreferenced (Step);
         Msg :=
           (tag => (label => TP.Op_NV_Increment_Counter, length => 1,
                    protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0,
            words => [0 => Slot, others => 0],
            senderDomain => <>);
         DL  := CuBit.Deadlines.Kernel_Word
           (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 3_000));
         Tag := capCall (TPM_Endpoint, Msg, DL);
         if Ending_Of (Tag) /= Call_Answered or else Tag.label /= TP.Reply_OK then
            CuBit.Log.Warning ("secrets: TPM NV anti-rollback increment failed");
            return False;
         end if;
         Cur := Msg.words (0);
         exit when Cur >= Target_Gen;
      end loop;
      return Cur >= Target_Gen;
   end TPM_NV_Advance;

   --  Heap-allocated scratch buffers (avoid large stack frames).
   type Payload_Buf_Access is access Byte_Seq (0 .. Secrets_Vault.Maximum_Payload_Bytes - 1);
   type Blob_Buf_Access is access Byte_Seq (0 .. Secrets_Vault.Maximum_Blob_Bytes - 1);
   type Trailer_Buf_Access is access SA.Envelopes.Trailer;
   Plain_Scratch  : constant Payload_Buf_Access :=
     new Byte_Seq (0 .. Secrets_Vault.Maximum_Payload_Bytes - 1);
   Blob_Scratch   : constant Blob_Buf_Access :=
     new Byte_Seq (0 .. Secrets_Vault.Maximum_Blob_Bytes - 1);
   Backup_Scratch : constant Blob_Buf_Access :=
     new Byte_Seq (0 .. Secrets_Vault.Maximum_Blob_Bytes - 1);
   Trailer_Scratch : constant Trailer_Buf_Access := new SA.Envelopes.Trailer;

   procedure Apply_Persisted_Lock_State (Store : in out Tier_Store) is
      Has_Blob : Boolean;
      NV_Floor : Unsigned_64;
      Decision : Secrets_Vault.Startup_Lock_Decision;
   begin
      if not FS_Available then
         return;
      end if;
      Has_Blob :=
        File_Exists (CBVT_Path ("tier", Store.Seal.Tier, Store.Seal.Domain_Word, Backup => False))
        or else File_Exists (CBVT_Path ("tier", Store.Seal.Tier, Store.Seal.Domain_Word, Backup => True));
      NV_Floor := TPM_NV_Read_Floor (Store.Seal.Tier, Store.Seal.Domain_Word);
      Decision := Secrets_Vault.Evaluate_Persistence_Startup (Has_Blob, NV_Floor);
      case Decision is
         when Secrets_Vault.Startup_Persisted_Locked =>
            Store.Seal.Persistence_Enabled := True;
            Store.Seal.Locked              := True;
            Store.Seal.Missing_Blob_Tamper := False;
            declare
               BL   : N32 := 0;
               Fnd  : Boolean := False;
               ROK  : Boolean := False;
               Hdr  : Secrets_Vault.Envelope_Header;
               V_St : Secrets_Vault.Seal_Status := Secrets_Vault.Authentication_Failed;
            begin
               Read_Vault_File
                 (CBVT_Path ("tier", Store.Seal.Tier, Store.Seal.Domain_Word, Backup => False),
                  Blob_Scratch.all, BL, Fnd, ROK);
               if ROK and then Fnd and then BL > 0 then
                  Secrets_Vault.Inspect_Header_V2 (Blob_Scratch.all (0 .. BL - 1), Hdr, V_St);
                  if V_St = Secrets_Vault.OK then
                     Store.Seal.Last_Slot_Mask := Secrets_Vault.Slot_Mask (Hdr.Slots);
                     Store.Seal.Generation     := Unsigned_64'Max (Store.Seal.Generation, Hdr.Generation);
                  end if;
               end if;
               Secrets_Vault.Zeroize (Blob_Scratch.all);
            end;
         when Secrets_Vault.Startup_Missing_Blob_Tamper =>
            Store.Seal.Persistence_Enabled := True;
            Store.Seal.Locked              := True;
            Store.Seal.Missing_Blob_Tamper := True;
            CuBit.Log.Warning
              ("secrets: AUDIT TAMPER ALERT — vault file missing while TPM NV floor="
               & Unsigned_64'Image (NV_Floor) & " for domain " & Hex_64 (Store.Seal.Domain_Word)
               & " tier=" & Tier_Tag (Store.Seal.Tier));
         when Secrets_Vault.Startup_Ephemeral_Unlocked =>
            Store.Seal.Missing_Blob_Tamper := False;
      end case;
      Load_HW_Meta (Store.Seal);
   end Apply_Persisted_Lock_State;

   procedure Read_Vault_File
     (Path    : String;
      Blob    : out Byte_Seq;
      Length  : out N32;
      Found   : out Boolean;
      OK      : out Boolean)
   is
      Req   : Message;
      Lbl   : Unsigned_32;
      FD    : FS.File_Handle;
      Total : N32 := 0;
      Chunk : N32;
   begin
      Blob := [others => 0]; Length := 0; Found := False; OK := False;
      if not FS_Available then return; end if;

      Place_FS_String (0, Path);
      Req := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
      Lbl := FS_Call_Lent (Req, Writable => False);
      if Lbl = FS.REPLY_NOT_FOUND then
         OK := True; return;
      elsif Lbl /= FS.REPLY_OK then
         return;
      end if;
      FD := FS.File_Handle (Req.words (0));
      Found := True;

      loop
         declare
            Want : constant N32 := N32'Min (N32 (FS_Buf_Bytes), Blob'Length - Total);
         begin
            exit when Want = 0;
            Req := FS.Read_Request (FD, Unsigned_64 (Want));
            if FS_Call_Lent (Req, Writable => True) /= FS.REPLY_OK then
               FS_Close (FD); return;
            end if;
            Chunk := N32 (Req.words (0));
            exit when Chunk = 0;
            declare
               Src : Byte_Seq (0 .. Chunk - 1) with Import, Address => FS_Buf_Addr;
            begin
               Blob (Total .. Total + Chunk - 1) := Src;
            end;
            Total := Total + Chunk;
         end;
      end loop;
      FS_Close (FD);
      Length := Total;
      OK := True;
   end Read_Vault_File;

   function Write_Atomic_File (Tmp_Path, Final_Path : String; Blob : Byte_Seq) return Boolean is
      use type FS.Open_Options;
      Req        : Message;
      Lbl        : Unsigned_32;
      Ignore_Lbl : Unsigned_32;
      pragma Unreferenced (Ignore_Lbl);
      FD         : FS.File_Handle;
   begin
      if not FS_Available or else Blob'Length > FS_Buf_Bytes then return False; end if;
      Ensure_Dir ("@system/secrets");
      Place_FS_String (0, Tmp_Path);
      Req := FS.Open_Request (Tmp_Path'Length, FS.OPEN_WRITE_ONLY or FS.OPEN_CREATE or FS.OPEN_TRUNCATE);
      if FS_Call_Lent (Req, Writable => False) /= FS.REPLY_OK then return False; end if;
      FD := FS.File_Handle (Req.words (0));

      declare
         Dst : Byte_Seq (0 .. Blob'Length - 1) with Import, Address => FS_Buf_Addr;
      begin
         Dst := Blob;
      end;
      Req := FS.Write_Request (FD, Unsigned_64 (Blob'Length));
      Lbl := FS_Call_Lent (Req, Writable => False);
      if Lbl /= FS.REPLY_OK or else Req.words (0) /= Unsigned_64 (Blob'Length) then
         FS_Close (FD); return False;
      end if;
      Req := FS.Flush_Request (FD);
      Ignore_Lbl := FS_Call (Req);
      FS_Close (FD);
      Place_FS_String (0, Tmp_Path);
      Place_FS_String (Tmp_Path'Length, Final_Path);
      Req := FS.Rename_Request (Tmp_Path'Length, Final_Path'Length);
      return FS_Call_Lent (Req, Writable => False) = FS.REPLY_OK;
   end Write_Atomic_File;

   --  Crash-safe rolling backup write:
   --    - Normal mode (Sync_Backup_To_New = False): preserves the prior intact
   --      Final_Path atomically to Bak_Path (via Bak_Tmp_Path) BEFORE renaming
   --      Tmp_Path -> Final_Path, so neither primary nor backup is ever torn.
   --    - Revocation mode (Sync_Backup_To_New = True): writes the new Blob
   --      atomically to Final_Path AND Bak_Path so revoked keyslots are
   --      immediately purged from .cbvt.bak as well.
   function Write_Sealed_With_Backup
     (Tmp_Path, Final_Path : String;
      Bak_Tmp, Bak_Path    : String;
      Blob                 : Byte_Seq;
      Sync_Backup_To_New   : Boolean := False) return Boolean
   is
      Prev_Len   : N32 := 0;
      Prev_Found : Boolean := False;
      Prev_OK    : Boolean := False;
      Bak_OK     : Boolean := True;
   begin
      if not Sync_Backup_To_New then
         Read_Vault_File (Final_Path, Backup_Scratch.all, Prev_Len, Prev_Found, Prev_OK);
         if Prev_OK and then Prev_Found and then Prev_Len >= Secrets_Vault.Minimum_Blob_Bytes then
            Bak_OK := Write_Atomic_File (Bak_Tmp, Bak_Path, Backup_Scratch.all (0 .. Prev_Len - 1));
            if not Bak_OK then
               CuBit.Log.Warning ("secrets: rolling .cbvt.bak write failed for " & Bak_Path);
            end if;
         end if;
         Secrets_Vault.Zeroize (Backup_Scratch.all);
      end if;

      if not Write_Atomic_File (Tmp_Path, Final_Path, Blob) then
         return False;
      end if;

      if Sync_Backup_To_New or else TPM_Available then
         Bak_OK := Write_Atomic_File (Bak_Tmp, Bak_Path, Blob);
         if not Bak_OK then
            CuBit.Log.Warning ("secrets: mandatory .cbvt.bak sync failed for " & Bak_Path);
            return False;
         end if;
      end if;
      return True;
   end Write_Sealed_With_Backup;

   function Random_Fill (Buf : out Byte_Seq) return Boolean is
      RBG_OK : Boolean := False;
   begin
      Buf := [others => 0];
      if not RBG_Ready then return False; end if;
      SPARKTLS.RBG.Random (Buf, RBG_OK);
      if not RBG_OK or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready then
         Secrets_Vault.Zeroize (Buf);
         return False;
      end if;
      return True;
   end Random_Fill;

   function Seal_And_Write_CBVT
     (Prefix             : String;
      Kind               : Secrets_Vault.Payload_Kind;
      Generation         : Unsigned_64;
      Plain_Len          : N32;
      State              : Seal_State;
      Sync_Backup_To_New : Boolean := False) return Boolean
   is
      Blob_Len : N32;
      Nonce    : Secrets_Vault.Nonce_Array;
      Status   : Secrets_Vault.Seal_Status;
      Wrote    : Boolean;
   begin
      if not Random_Fill (Nonce) then
         Secrets_Vault.Zeroize (Plain_Scratch.all);
         return False;
      end if;
      Secrets_Vault.Seal_V2
        (Plaintext             => Plain_Scratch.all (0 .. Plain_Len - 1),
         Domain_Word           => State.Domain_Word,
         Tier                  => State.Tier,
         Generation            => Generation,
         Require_Hardware_Only => State.Require_Hardware_Only,
         Slots                 => State.Slots,
         Data_Nonce            => Nonce,
         Master_Key            => State.Master_Key,
         Blob                  => Blob_Scratch.all,
         Blob_Len              => Blob_Len,
         Status                => Status,
         Kind                  => Kind);
      Secrets_Vault.Zeroize (Plain_Scratch.all);
      if Status /= Secrets_Vault.OK then
         return False;
      end if;
      Wrote := Write_Sealed_With_Backup
        (CBVT_Path (Prefix, State.Tier, State.Domain_Word, Temp => True,  Backup => False),
         CBVT_Path (Prefix, State.Tier, State.Domain_Word, Temp => False, Backup => False),
         CBVT_Path (Prefix, State.Tier, State.Domain_Word, Temp => True,  Backup => True),
         CBVT_Path (Prefix, State.Tier, State.Domain_Word, Temp => False, Backup => True),
         Blob_Scratch.all (0 .. Blob_Len - 1),
         Sync_Backup_To_New => Sync_Backup_To_New);
      Secrets_Vault.Zeroize (Blob_Scratch.all);
      return Wrote;
   end Seal_And_Write_CBVT;

   function Ensure_Shield_Active (State : in out Seal_State) return Boolean is
      Key    : SRS.Shield_Key;
      Prefix : SRS.Nonce_Prefix;
   begin
      if State.Shield.Active then
         return True;
      end if;
      if not Random_Fill (Key) or else not Random_Fill (Prefix) then
         Secrets_Vault.Zeroize (Key);
         Secrets_Vault.Zeroize (Prefix);
         return False;
      end if;
      SRS.Init_Context (State.Shield, Key, Prefix);
      Secrets_Vault.Zeroize (Key);
      Secrets_Vault.Zeroize (Prefix);
      return True;
   end Ensure_Shield_Active;

   --  Streaming SPARK-proved CBVT v2 payload encoder/decoder ("CBPL" v2).
   --  Unshields at most ONE secret entry at a time into a wiped stack buffer.
   procedure Serialize_Table
     (Table  : in  Secret_Array;
      State  : in  Seal_State;
      Buf    : out Byte_Seq;
      Length : out N32;
      OK     : out Boolean)
   is
      Count  : Natural := 0;
      Pos    : N32 := 0;
      C_Stat : SCC.Codec_Status;
      Item   : SCC.Plain_Entry;
   begin
      Length := 0;
      OK := False;
      SCC.Begin_Encode (Buf, Pos, C_Stat);
      if C_Stat /= SCC.OK then
         Secrets_Vault.Zeroize (Buf);
         return;
      end if;

      for I in Secret_Index loop
         if Table (I).Used and then Table (I).Stored then
            declare
               NL        : constant N32 := N32 (Table (I).Name_Length);
               Name_B    : Byte_Seq (0 .. NL - 1);
               Plain_Buf : SRS.Secret_Buffer;
               Plain_Len : Natural;
               Sh_Stat   : SRS.Shield_Status;
            begin
               String_To_Bytes (Table (I).Name (1 .. Table (I).Name_Length), Name_B);
               SRS.Unseal_Entry
                 (Ctx         => State.Shield,
                  Domain_Word => State.Domain_Word,
                  Tier        => State.Tier,
                  Slot_Idx    => I,
                  Name        => Name_B,
                  Entry_In    => Table (I).Shielded,
                  Plain       => Plain_Buf,
                  Plain_Len   => Plain_Len,
                  Status      => Sh_Stat);
               if Sh_Stat /= SRS.OK or else Plain_Len not in 1 .. S_P.Maximum_Value_Bytes then
                  Secrets_Vault.Zeroize (Plain_Buf);
                  Secrets_Vault.Zeroize (Buf);
                  return;
               end if;
               SCC.Clear_Plain_Entry (Item);
               Item.Name_Len     := Table (I).Name_Length;
               Item.Name         := Table (I).Name;
               Item.Holder_ID    := Table (I).Holder_ID;
               Item.Use_Revoked  := Table (I).Use_Revoked;
               Item.Value        := Plain_Buf;
               Item.Value_Len    := Plain_Len;
               Item.Target_Count := Table (I).Target_Count;
               Item.Targets      := Table (I).Targets;
               Secrets_Vault.Zeroize (Plain_Buf);
               if not SCC.Is_Valid_Plain_Entry (Item) then
                  SCC.Clear_Plain_Entry (Item);
                  Secrets_Vault.Zeroize (Buf);
                  return;
               end if;
               SCC.Append_Entry (Buf, Pos, Item, C_Stat);
               SCC.Clear_Plain_Entry (Item);
               if C_Stat /= SCC.OK then
                  Secrets_Vault.Zeroize (Buf);
                  return;
               end if;
               Count := Count + 1;
            end;
         end if;
      end loop;

      SCC.Finish_Encode (Buf, Count, Pos, Length, C_Stat);
      if C_Stat /= SCC.OK then
         Secrets_Vault.Zeroize (Buf);
         Length := 0;
         return;
      end if;
      OK := True;
   end Serialize_Table;

   function Deserialize_Table
     (Buf    : Byte_Seq;
      Length : N32;
      Table  : in out Secret_Array;
      State  : in out Seal_State) return Boolean
   is
      Count  : Natural := 0;
      Pos    : N32 := 0;
      C_Stat : SCC.Codec_Status;
      Item   : SCC.Plain_Entry;
   begin
      if Length > Buf'Length then
         return False;
      end if;
      SCC.Begin_Decode (Buf, Length, Count, Pos, C_Stat);
      if C_Stat /= SCC.OK then
         return False;
      end if;
      if not Ensure_Shield_Active (State) then
         return False;
      end if;

      for N in 1 .. Count loop
         pragma Unreferenced (N);
         SCC.Read_Next_Entry (Buf, Length, Pos, Item, C_Stat);
         if C_Stat /= SCC.OK then
            SCC.Clear_Plain_Entry (Item);
            return False;
         end if;
         declare
            Idx     : constant Natural := Entry_For_In (Table, Item.Name (1 .. Item.Name_Len));
            Name_B  : Byte_Seq (0 .. N32 (Item.Name_Len) - 1);
            Sh_Stat : SRS.Shield_Status;
         begin
            if Idx = 0 then
               SCC.Clear_Plain_Entry (Item);
               return False;
            end if;
            Wipe (Table (Idx));
            String_To_Bytes (Item.Name (1 .. Item.Name_Len), Name_B);
            SRS.Seal_Entry
              (Ctx         => State.Shield,
               Domain_Word => State.Domain_Word,
               Tier        => State.Tier,
               Slot_Idx    => Idx,
               Name        => Name_B,
               Plain       => Item.Value (0 .. N32 (Item.Value_Len) - 1),
               Entry_Out   => Table (Idx).Shielded,
               Status      => Sh_Stat);
            if Sh_Stat /= SRS.OK then
               Wipe (Table (Idx));
               SCC.Clear_Plain_Entry (Item);
               return False;
            end if;
            Table (Idx).Stored := True;
            if Table (Idx).Holder_ID.Len = 0 then
               Table (Idx).Holder_ID := Item.Holder_ID;
            end if;
            Table (Idx).Target_Count := Item.Target_Count;
            Table (Idx).Targets      := Item.Targets;
            Table (Idx).Use_Revoked  := Item.Use_Revoked;
            SCC.Clear_Plain_Entry (Item);
         end;
      end loop;
      return Pos = Length;
   end Deserialize_Table;

   function Persist_Vault
     (Table              : Secret_Array;
      State              : in out Seal_State;
      Sync_Backup_To_New : Boolean := False) return Boolean
   is
      Plain_Len : N32;
      Ser_OK    : Boolean;
      Next_Gen  : Unsigned_64;
      Gen_OK    : Boolean;
   begin
      if not State.Persistence_Enabled or else State.Locked or else not FS_Available or else not RBG_Ready then
         return True;
      end if;
      Secrets_Vault.Next_Generation (State.Generation, Next_Gen, Gen_OK);
      if not Gen_OK then
         CuBit.Log.Warning ("secrets: generation counter exhausted for domain " & Hex_64 (State.Domain_Word));
         return False;
      end if;
      Serialize_Table (Table, State, Plain_Scratch.all, Plain_Len, Ser_OK);
      if not Ser_OK then
         return False;
      end if;
      if Seal_And_Write_CBVT
        ("tier", Secrets_Vault.Payload_Vault_Table, Next_Gen, Plain_Len, State, Sync_Backup_To_New)
      then
         State.Generation := Next_Gen;
         if TPM_Available then
            declare
               NV_OK : constant Boolean := TPM_NV_Advance (State.Tier, State.Domain_Word, Next_Gen);
               pragma Unreferenced (NV_OK);
            begin
               null;
            end;
         end if;
         return True;
      end if;
      return False;
   end Persist_Vault;

   Client_Now : Process_ID := No_Process;

   procedure Send_Current (Label : Unsigned_32; Length : Unsigned_8;
                           W0 : Unsigned_64 := 0; W1 : Unsigned_64 := 0;
                           W2 : Unsigned_64 := 0; W3 : Unsigned_64 := 0) is
   Ignore : Unsigned_64;
   begin
      Ignore := reply
        (Client_Now,
         (tag => (label => Label, length => Length, protocol => 0, ipc => <>, reserved => 0),
          authorityTag => 0, words => [W0, W1, W2, W3], senderDomain => <>));
   end Send_Current;

   procedure Refuse (Why : S_P.Refusal) is
   begin
      Send_Current (S_P.Reply_Error, 1, Unsigned_64 (S_P.Refusal'Enum_Rep (Why)));
   end Refuse;

   procedure Map_Client_Loan
     (From : Process_ID; Span : Unsigned_64;
      Loan : out CuBit.Handles.Memory_Objects.Memory;
      Addr : out System.Address; OK : out Boolean)
   is
      Mapped : Unsigned_64;
   begin
      Loan := CuBit.Handles.Memory_Objects.No_Memory;
      CuBit.Memory_Loans.Map_Offered
        (From, Span, Writable => True, Mem => Loan, Base => Addr,
         Mapped_Bytes => Mapped, OK => OK);
      if not OK then Refuse (S_P.Malformed_Request); end if;
   end Map_Client_Loan;

   function Image (Value : Unsigned_64) return String is
      Text : constant String := Value'Image;
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   --  Persist and restore the vault's FIPS AES-256-GCM sealed builder key
   --  with explicit suite/digest metadata (crypto-agile v1 layout):
   --    [version=1: u16][suite_id: u16][digest_id: u16]
   --    [ca_len: u16][leaf_len: u16][key_len: u16]
   --    [ca_der][leaf_der][key_bytes]
   Local_Builder_Enrolled : Boolean := False;

   procedure Enroll_Local_Builder_CA (CA_DER : X509.Byte_Seq) is
      package SATL renames CuBit.Signed_Admission.Trust_Lists;
      use type SATL.Decode_Status;
      type Store_Access is access SATL.Trust_Store;
      subtype Trust_Blob is SA.Bytes (0 .. 8_191);
      type Blob_Access is access Trust_Blob;
      procedure Free_Store is new Ada.Unchecked_Deallocation (SATL.Trust_Store, Store_Access);
      procedure Free_Blob is new Ada.Unchecked_Deallocation (Trust_Blob, Blob_Access);
      Store : Store_Access := null;
      Blob  : Blob_Access := null;
      Prefix : constant SA.Identity_Text := (Length => 1, Data => ['*', others => ' ']);
      Added, Enc_OK, Wrote, Prev_Found, Prev_OK : Boolean := False;
      Prev_Len : N32 := 0;
      Dec_Status : SATL.Decode_Status := SATL.Bad_Magic;
      Enc_Len : SA.File_Index := 0;
   begin
      if not FS_Available or else CA_DER'Length not in SA.Certificate_Length then
         CuBit.Log.Warning ("secrets: skipped local builder CA enrollment (fs/cert unavailable)");
         return;
      end if;
      if not SA.Certificates.Profile_Holds (CA_DER, SA.Certificates.Anchor_Role) then
         CuBit.Log.Warning ("secrets: refused local builder CA with invalid CA certificate profile");
         return;
      end if;
      Store := new SATL.Trust_Store;
      Blob := new Trust_Blob;
      --  Preserve any previously enrolled scoped publisher anchors.
      declare
         Prev_Buf : Byte_Seq (0 .. 8_191) := [others => 0];
      begin
         Read_Vault_File ("@system/trust/local-builders", Prev_Buf, Prev_Len, Prev_Found, Prev_OK);
         if Prev_Found and then Prev_OK and then Prev_Len > 0 and then Prev_Len <= 8_192 then
            declare
               Prev_SA : SA.Bytes (0 .. SA.File_Index (Prev_Len) - 1);
            begin
               for I in 0 .. Prev_Len - 1 loop
                  Prev_SA (SA.File_Index (I)) := Prev_Buf (I);
               end loop;
               SATL.Decode (Prev_SA, Store.all, Dec_Status);
               if Dec_Status /= SATL.Decoded then
                  Store.all := (others => <>);
               end if;
            end;
         end if;
      end;
      SATL.Add_Anchor
        (Store   => Store.all,
         Kind    => SA.Device_Local,
         Ceiling => SA.Hardware_And_System,
         DER     => CA_DER,
         Prefix  => Prefix,
         Added   => Added);
      if Added then
         SATL.Encode (Store.all, Blob.all, Enc_Len, Enc_OK);
         if Enc_OK and then Enc_Len > 0 and then Enc_Len <= 8_192 then
            declare
               Out_Bytes : Byte_Seq (0 .. N32 (Enc_Len) - 1);
            begin
               for I in 0 .. N32 (Enc_Len) - 1 loop
                  Out_Bytes (I) := Blob (SA.File_Index (I));
               end loop;
               Ensure_Dir ("@system/trust");
               Wrote := Write_Atomic_File
                 ("@system/trust/local-builders.tmp",
                  "@system/trust/local-builders",
                  Out_Bytes);
               if Wrote then
                  Local_Builder_Enrolled := True;
                  CuBit.Log.Info ("secrets: enrolled local builder CA into @system/trust/local-builders");
               else
                  CuBit.Log.Warning ("secrets: failed to write @system/trust/local-builders");
               end if;
            end;
         else
            CuBit.Log.Warning ("secrets: failed to encode local builder trust-list");
         end if;
      else
         CuBit.Log.Warning ("secrets: failed to add local builder anchor");
      end if;
      Free_Store (Store);
      Free_Blob (Blob);
   end Enroll_Local_Builder_CA;

   --  TRUST-001.4: System-domain-only scoped third-party signer enrollment.
   --  Strictly enforces SPARK-proved reverse-DNS namespace check (never
   --  com.cubit-os or *), RFC 5280 CA profile, and Applications_Only ceiling.
   procedure Handle_Enroll_Scoped_Signer
     (From    : Process_ID;
      Request : Message;
      Permit  : Secrets_Vault.Builder_Permit)
   is
      pragma Unreferenced (Permit);
      package SATL renames CuBit.Signed_Admission.Trust_Lists;
      package GK renames CuBit_Gatekeeper_Policy;
      use type SATL.Decode_Status;
      Prefix_Len : constant Unsigned_64 := Request.words (0);
      DER_Len    : constant Unsigned_64 := Request.words (1);
      Loan       : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
      Mapped     : System.Address := System.Null_Address;
      Mapped_Len : Unsigned_64 := 0;
      Mapped_OK  : Boolean := False;
   begin
      if not FS_Available then
         Refuse (S_P.Storage_Failed);
         return;
      end if;
      if Prefix_Len = 0 or else Prefix_Len > Unsigned_64 (SA.Max_Identity_Length)
        or else DER_Len < Unsigned_64 (SA.Min_Certificate_Length)
        or else DER_Len > Unsigned_64 (SA.Max_Certificate_Length)
        or else Prefix_Len + DER_Len > Unsigned_64 (S_P.Builder_Page_Bytes)
      then
         Refuse (S_P.Malformed_Request);
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (From, Prefix_Len + DER_Len, Writable => False,
         Mem => Loan, Base => Mapped, Mapped_Bytes => Mapped_Len, OK => Mapped_OK);
      if not Mapped_OK or else Mapped_Len < Prefix_Len + DER_Len then
         Refuse (S_P.Malformed_Request);
         return;
      end if;

      declare
         Page     : constant Byte_Seq (0 .. N32 (Prefix_Len + DER_Len) - 1)
           with Import, Address => Mapped;
         Pfx_Str  : String (1 .. Natural (Prefix_Len));
         CA_DER   : X509.Byte_Seq (0 .. X509.N32 (DER_Len) - 1);
         URL_Buf  : String (1 .. GK.Max_URL_Length);
         URL_Len  : GK.URL_Length := 0;
         URL_OK   : Boolean := False;
      begin
         for I in Pfx_Str'Range loop
            Pfx_Str (I) := Character'Val (Natural (Page (N32 (I - 1))));
         end loop;
         for I in CA_DER'Range loop
            CA_DER (I) := X509.Byte (Page (N32 (Prefix_Len) + N32 (I)));
         end loop;
         CuBit.Memory_Loans.Close_Mapped (Loan);

         --  Enforce SPARK-proved namespace guard (blocks com.cubit-os, *, bad chars).
         GK.Derive_Publisher_URL (Pfx_Str, URL_Buf, URL_Len, URL_OK);
         if not URL_OK or else GK.Is_Reserved_OS_Namespace (Pfx_Str) then
            CuBit.Log.Warning ("secrets: AUDIT refused scoped signer for invalid/reserved namespace: " & Pfx_Str);
            Refuse (S_P.Bad_Name);
            return;
         end if;

         --  Validate X.509 CA anchor profile before accepting into trust list.
         if not SA.Certificates.Profile_Holds (CA_DER, SA.Certificates.Anchor_Role) then
            CuBit.Log.Warning ("secrets: AUDIT refused scoped signer with invalid CA certificate profile");
            Refuse (S_P.Bad_Value);
            return;
         end if;

         declare
            type Store_Access is access SATL.Trust_Store;
            subtype Trust_Blob is SA.Bytes (0 .. 16_383);
            type Blob_Access is access Trust_Blob;
            procedure Free_Store is new Ada.Unchecked_Deallocation (SATL.Trust_Store, Store_Access);
            procedure Free_Blob is new Ada.Unchecked_Deallocation (Trust_Blob, Blob_Access);
            Store      : Store_Access := new SATL.Trust_Store;
            Blob       : Blob_Access := new Trust_Blob;
            Prev_Buf   : Byte_Seq (0 .. 16_383) := [others => 0];
            Prev_Len   : N32 := 0;
            Prev_Found, Prev_OK, Added, Enc_OK, Wrote : Boolean := False;
            Dec_Status : SATL.Decode_Status := SATL.Bad_Magic;
            Enc_Len    : SA.File_Index := 0;
            Pfx_Id     : SA.Identity_Text := (Length => Pfx_Str'Length, Data => [others => ' ']);
            Anchors    : Unsigned_64 := 0;
         begin
            Pfx_Id.Data (1 .. Pfx_Str'Length) := Pfx_Str;
            Read_Vault_File ("@system/trust/local-builders", Prev_Buf, Prev_Len, Prev_Found, Prev_OK);
            if Prev_Found and then Prev_OK and then Prev_Len > 0 and then Prev_Len <= 16_384 then
               declare
                  Prev_SA : SA.Bytes (0 .. SA.File_Index (Prev_Len) - 1);
               begin
                  for I in 0 .. Prev_Len - 1 loop
                     Prev_SA (SA.File_Index (I)) := Prev_Buf (I);
                  end loop;
                  SATL.Decode (Prev_SA, Store.all, Dec_Status);
                  if Dec_Status /= SATL.Decoded then
                     Store.all := (others => <>);
                  end if;
               end;
            end if;

            SATL.Add_Anchor
              (Store   => Store.all,
               Kind    => SA.Organisation,
               Ceiling => SA.Applications_Only,
               DER     => CA_DER,
               Prefix  => Pfx_Id,
               Added   => Added);
            if Added then
               SATL.Encode (Store.all, Blob.all, Enc_Len, Enc_OK);
               if Enc_OK and then Enc_Len > 0 and then Enc_Len <= 16_384 then
                  declare
                     Out_Bytes : Byte_Seq (0 .. N32 (Enc_Len) - 1);
                  begin
                     for I in 0 .. N32 (Enc_Len) - 1 loop
                        Out_Bytes (I) := Blob (SA.File_Index (I));
                     end loop;
                     Ensure_Dir ("@system/trust");
                     Wrote := Write_Atomic_File
                       ("@system/trust/local-builders.tmp",
                        "@system/trust/local-builders",
                        Out_Bytes);
                  end;
               end if;
            end if;
            Anchors := Unsigned_64 (Store.Anchor_Count);
            Free_Store (Store);
            Free_Blob (Blob);

            if not Added then
               Refuse (S_P.Full);
            elsif not Wrote then
               Refuse (S_P.Storage_Failed);
            else
               CuBit.Log.Info ("secrets: AUDIT enrolled scoped Application_Only signer for " & Pfx_Str);
               Send_Current (S_P.Reply_OK, 1, Anchors);
            end if;
         end;
      end;
   end Handle_Enroll_Scoped_Signer;

   function Persist_Builder (State : Seal_State) return Boolean is
      Pos : N32 := 12;
   begin
      if not State.Persistence_Enabled or else State.Locked or else not FS_Available
        or else not RBG_Ready or else State.Builder = null or else not State.Builder.Present
      then
         return True;
      end if;
      declare
         B : Builder_Key_State renames State.Builder.all;
         Need : constant N32 := 12 + N32 (B.CA_Len) + N32 (B.Leaf_Len) + SK.Scalar_Length;
      begin
         if Need > Secrets_Vault.Maximum_Payload_Bytes then
            return False;
         end if;
         Put_U16_LE (Plain_Scratch.all, 0, Builder_Blob_Version);
         Put_U16_LE (Plain_Scratch.all, 2, Unsigned_16 (S_P.Signature_Suite'Enum_Rep (B.Suite)));
         Put_U16_LE (Plain_Scratch.all, 4, Unsigned_16 (S_P.Digest_Algorithm'Enum_Rep (B.Digest)));
         Put_U16_LE (Plain_Scratch.all, 6, Unsigned_16 (B.CA_Len));
         Put_U16_LE (Plain_Scratch.all, 8, Unsigned_16 (B.Leaf_Len));
         Put_U16_LE (Plain_Scratch.all, 10, Unsigned_16 (SK.Scalar_Length));
         for I in X509.N32 range 0 .. B.CA_Len - 1 loop
            Plain_Scratch (Pos) := B.CA_DER (I); Pos := Pos + 1;
         end loop;
         for I in X509.N32 range 0 .. B.Leaf_Len - 1 loop
            Plain_Scratch (Pos) := B.Leaf_DER (I); Pos := Pos + 1;
         end loop;
         declare
            Temp_Key : SRS.Scalar_Buffer;
            Sh_Stat  : SRS.Shield_Status;
         begin
            SRS.Unseal_Scalar
              (Ctx         => State.Shield,
               Domain_Word => State.Domain_Word,
               Tier        => State.Tier,
               Scalar_In   => B.Shielded_Key,
               Plain       => Temp_Key,
               Status      => Sh_Stat);
            if Sh_Stat /= SRS.OK then
               Secrets_Vault.Zeroize (Temp_Key);
               Secrets_Vault.Zeroize (Plain_Scratch.all);
               return False;
            end if;
            for I in Temp_Key'Range loop
               Plain_Scratch (Pos) := Temp_Key (I); Pos := Pos + 1;
            end loop;
            Secrets_Vault.Zeroize (Temp_Key);
         end;
         return Seal_And_Write_CBVT
           ("builder", Secrets_Vault.Payload_Builder_Key, State.Generation, Pos, State,
            Sync_Backup_To_New => True);
      end;
   end Persist_Builder;

   procedure Load_Builder_If_Present (State : in out Seal_State) is
      Blob_Len, Plain_Len : N32 := 0;
      Found, Read_OK, From_Backup : Boolean := False;
      Hdr : Secrets_Vault.Envelope_Header;
      Status : Secrets_Vault.Seal_Status := Secrets_Vault.Malformed_Blob;
      pragma Warnings (Off, Hdr);
   begin
      if not State.Persistence_Enabled or else State.Locked or else not FS_Available then
         return;
      end if;
      for Try_Bak in False .. True loop
         Read_Vault_File
           (CBVT_Path ("builder", State.Tier, State.Domain_Word, Backup => Try_Bak),
            Blob_Scratch.all, Blob_Len, Found, Read_OK);
         if Read_OK and then Found and then Blob_Len >= Secrets_Vault.Minimum_Blob_Bytes then
            Secrets_Vault.Unseal_V2
              (Blob_Scratch.all (0 .. Blob_Len - 1),
               State.Domain_Word, State.Tier, 0, State.Master_Key,
               Plain_Scratch.all, Plain_Len, Hdr, Status,
               Expected_Kind => Secrets_Vault.Payload_Builder_Key);
         end if;
         Secrets_Vault.Zeroize (Blob_Scratch.all);
         exit when Status = Secrets_Vault.OK and then Plain_Len >= 12;
         Secrets_Vault.Zeroize (Plain_Scratch.all);
         if Try_Bak then
            return;
         end if;
         From_Backup := True;
      end loop;
      if From_Backup then
         CuBit.Log.Warning
           ("secrets: AUDIT primary builder .cbvt corrupt/missing — recovered from .cbvt.bak for domain " &
            Hex_64 (State.Domain_Word));
      end if;
      declare
         CA_L   : constant X509.N32 := X509.N32 (Get_U16_LE (Plain_Scratch.all, 6));
         Leaf_L : constant X509.N32 := X509.N32 (Get_U16_LE (Plain_Scratch.all, 8));
         Key_L  : constant N32 := N32 (Get_U16_LE (Plain_Scratch.all, 10));
         Pos    : N32 := 12;
      begin
         if Get_U16_LE (Plain_Scratch.all, 0) = Builder_Blob_Version
           and then Get_U16_LE (Plain_Scratch.all, 2) = Unsigned_16 (S_P.Signature_Suite'Enum_Rep (S_P.ECDSA_P384_SHA384))
           and then Get_U16_LE (Plain_Scratch.all, 4) = Unsigned_16 (S_P.Digest_Algorithm'Enum_Rep (S_P.SHA_384))
           and then CA_L in 1 .. CE.Max_Encoded_Length
           and then Leaf_L in 1 .. CE.Max_Encoded_Length
           and then Key_L = SK.Scalar_Length
           and then 12 + N32 (CA_L) + N32 (Leaf_L) + Key_L = Plain_Len
         then
            if State.Builder = null then
               State.Builder := new Builder_Key_State;
            end if;
            State.Builder.all :=
              (Suite => S_P.ECDSA_P384_SHA384, Digest => S_P.SHA_384,
               CA_Len => CA_L, Leaf_Len => Leaf_L, others => <>);
            for I in X509.N32 range 0 .. CA_L - 1 loop
               State.Builder.CA_DER (I) := Plain_Scratch (Pos); Pos := Pos + 1;
            end loop;
            for I in X509.N32 range 0 .. Leaf_L - 1 loop
               State.Builder.Leaf_DER (I) := Plain_Scratch (Pos); Pos := Pos + 1;
            end loop;
            declare
               Temp_Key : SK.Scalar := [others => 0];
               Sh_Stat  : SRS.Shield_Status := SRS.Shield_Inactive;
            begin
               for I in SK.Scalar'Range loop
                  Temp_Key (I) := Plain_Scratch (Pos); Pos := Pos + 1;
               end loop;
               if SK.Strong (Temp_Key) and then Ensure_Shield_Active (State) then
                  SRS.Seal_Scalar
                    (Ctx         => State.Shield,
                     Domain_Word => State.Domain_Word,
                     Tier        => State.Tier,
                     Plain       => Temp_Key,
                     Scalar_Out  => State.Builder.Shielded_Key,
                     Status      => Sh_Stat);
               end if;
               Secrets_Vault.Zeroize (Temp_Key);
               State.Builder.Present := (Sh_Stat = SRS.OK);
            end;
            if not State.Builder.Present then
               Wipe_Builder_Key (State);
            else
               CuBit.Log.Info ("secrets: unsealed " & S_P.Suite_Name (State.Builder.Suite) &
                               " local builder key for domain " & Hex_64 (State.Domain_Word));
               Enroll_Local_Builder_CA (State.Builder.CA_DER (0 .. State.Builder.CA_Len - 1));
            end if;
         end if;
      end;
      Secrets_Vault.Zeroize (Plain_Scratch.all);
      if From_Backup and then State.Builder /= null and then State.Builder.Present then
         declare
            Healed : constant Boolean := Persist_Builder (State);
            pragma Unreferenced (Healed);
         begin
            null;
         end;
      end if;
   end Load_Builder_If_Present;

   --  Convert Unix UTC seconds to X509.Date_Time (defaults to 2026-12-06 if 0).
   function Unix_To_Date_Time (Unix_Seconds : Unsigned_64) return X509.Date_Time is
      S : constant Unsigned_64 := (if Unix_Seconds = 0 then 1_796_515_200 else Unix_Seconds);
      Days : constant Integer_64 := Integer_64 (S / 86_400);
      Rem_S : constant Unsigned_64 := S mod 86_400;
      Z : constant Integer_64 := Days + 719_468;
      Era : constant Integer_64 := (if Z >= 0 then Z else Z - 146_096) / 146_097;
      Doe : constant Integer_64 := Z - Era * 146_097;
      Yoe : constant Integer_64 := (Doe - Doe / 1_460 + Doe / 36_524 - Doe / 146_096) / 365;
      Y   : constant Integer_64 := Yoe + Era * 400;
      Doy : constant Integer_64 := Doe - (365 * Yoe + Yoe / 4 - Yoe / 100);
      Mp  : constant Integer_64 := (5 * Doy + 2) / 153;
      Day : constant Integer_64 := Doy - (153 * Mp + 2) / 5 + 1;
      Mon : constant Integer_64 := Mp + (if Mp < 10 then 3 else -9);
      Yr  : constant Integer_64 := Y + (if Mon <= 2 then 1 else 0);
   begin
      if Yr < 1970 or else Yr > 9999 then
         return (Year => 2026, Month => 12, Day => 6, Hour => 0, Minute => 0, Second => 0);
      end if;
      return
        (Year   => Natural (Yr),
         Month  => Natural (Mon),
         Day    => Natural (Day),
         Hour   => Natural (Rem_S / 3_600),
         Minute => Natural ((Rem_S mod 3_600) / 60),
         Second => Natural (Rem_S mod 60));
   end Unix_To_Date_Time;

   function Plus_Years (T : X509.Date_Time; Years : Natural) return X509.Date_Time is
      R : X509.Date_Time := T;
   begin
      R.Year := T.Year + Years;
      if T.Month = 2 and then T.Day > 28 then
         R.Day := 28;
      end if;
      return R;
   end Plus_Years;

   function Generate_P384_Pair (D : out SK.Scalar; Q : out SK.Point) return Boolean is
      Mask : SK.Blind := [others => 0];
      OK   : Boolean := False;
   begin
      D := [others => 0]; Q := [others => 0];
      for Attempt in 1 .. 64 loop
         pragma Unreferenced (Attempt);
         if not Random_Fill (D) then return False; end if;
         exit when SK.Strong (D);
      end loop;
      if not SK.Strong (D) or else not Random_Fill (Mask) then
         Secrets_Vault.Zeroize (D); return False;
      end if;
      SK.Public_Of (D, Mask, Q);
      SK.Check_Pair (D, Q, Mask, OK);
      Secrets_Vault.Zeroize (Mask);
      if not OK then Secrets_Vault.Zeroize (D); return False; end if;
      return True;
   end Generate_P384_Pair;

   procedure Write_Builder_Certs_Reply
     (Page_Bytes : out Byte_Seq;
      Loan       : in out CuBit.Handles.Memory_Objects.Memory;
      B          : Builder_Key_State)
   is
   begin
      Page_Bytes := [others => 0];
      if N32 (B.CA_Len) + N32 (B.Leaf_Len) <= Page_Bytes'Length then
         for I in X509.N32 range 0 .. B.CA_Len - 1 loop
            Page_Bytes (Page_Bytes'First + N32 (I)) := B.CA_DER (I);
         end loop;
         for I in X509.N32 range 0 .. B.Leaf_Len - 1 loop
            Page_Bytes (Page_Bytes'First + N32 (B.CA_Len) + N32 (I)) := B.Leaf_DER (I);
         end loop;
      end if;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Send_Current
        (S_P.Reply_OK, 4,
         Unsigned_64 (B.CA_Len), Unsigned_64 (B.Leaf_Len),
         Unsigned_64 (S_P.Signature_Suite'Enum_Rep (B.Suite)),
         Unsigned_64 (S_P.Digest_Algorithm'Enum_Rep (B.Digest)));
   end Write_Builder_Certs_Reply;

   procedure Handle_Init_Builder_Key
     (From    : Process_ID;
      Request : Message;
      State   : in out Seal_State;
      Permit  : Secrets_Vault.Builder_Permit)
   is
      Suite_Req     : constant Unsigned_64 := Request.words (0);
      Name_Len      : constant Unsigned_64 := Request.words (2);
      UTC_Now       : constant Unsigned_64 := Request.words (3);
      Chosen_Suite  : constant S_P.Signature_Suite := S_P.Default_Builder_Suite;
      Chosen_Digest : constant S_P.Digest_Algorithm := S_P.SHA_384;
      Address       : System.Address;
      Loan          : CuBit.Handles.Memory_Objects.Memory;
      Acquired      : Boolean;
   begin
      if not Secrets_Vault.Is_Granted (Permit) then Refuse (S_P.Not_Granted); return;
      elsif not RBG_Ready then Refuse (S_P.Signing_Failed); return;
      elsif Suite_Req /= Unsigned_64 (S_P.Signature_Suite'Enum_Rep (S_P.Suite_Default))
        and then Suite_Req /= Unsigned_64 (S_P.Signature_Suite'Enum_Rep (S_P.ECDSA_P384_SHA384))
      then Refuse (S_P.Unsupported_Suite); return;
      elsif Name_Len not in 1 .. S_P.Maximum_Builder_Name_Bytes then Refuse (S_P.Malformed_Request); return;
      end if;
      Map_Client_Loan (From, S_P.Builder_Page_Bytes, Loan, Address, Acquired);
      if not Acquired then return; end if;

      declare
         Page_Str         : String (1 .. Natural (Name_Len)) with Import, Address => Address;
         Name_Copy        : constant String := Page_Str;
         Page_Bytes       : Byte_Seq (0 .. S_P.Builder_Page_Bytes - 1) with Import, Address => Address;
         CA_D, Leaf_D     : SK.Scalar := [others => 0];
         CA_Q, Leaf_Q     : SK.Point := [others => 0];
         Now              : constant X509.Date_Time := Unix_To_Date_Time (UTC_Now);
         No_Issuer        : constant X509.Byte_Seq (0 .. 0) := [0];
         CA_DER, Leaf_DER : CE.Encoded_Certificate := [others => 0];
         CA_Len, Leaf_Len : X509.N32 := 0;

         procedure Fail_Init (Why : S_P.Refusal) is
         begin
            Secrets_Vault.Zeroize (CA_D); Secrets_Vault.Zeroize (Leaf_D);
            CuBit.Memory_Loans.Close_Mapped (Loan); Refuse (Why);
         end Fail_Init;

         function Issue_One_Cert
           (Kind    : CE.Certificate_Kind; Subject : String; Years : Natural;
            Subj_Q  : SK.Point; Issuer : X509.Byte_Seq;
            Out_DER : out CE.Encoded_Certificate; Out_Len : out X509.N32) return Boolean
         is
            Req     : CE.Request;
            Mask    : SK.Blind := [others => 0];
            Iss_Res : CE.Issue_Result;
         begin
            Out_DER := [others => 0]; Out_Len := 0;
            Req.Kind := Kind; Req.Subject.Length := Subject'Length;
            Req.Subject.Data (1 .. Subject'Length) := Subject;
            Req.Not_Before := Now; Req.Not_After := Plus_Years (Now, Years);
            Req.Subject_Key := Subj_Q; Req.Path := 0;
            if not Random_Fill (Req.Serial) or else not Random_Fill (Mask) then return False; end if;
            CE.Issue (Req, Issuer, CA_D, Now, Mask, Out_DER, Out_Len, Iss_Res);
            Secrets_Vault.Zeroize (Mask);
            return Iss_Res = CE.Issued;
         end Issue_One_Cert;
      begin
         for C of Name_Copy loop
            if C not in 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | ' ' | '-' | '.' | '_' then
               Fail_Init (S_P.Bad_Name); return;
            end if;
         end loop;
         if not Generate_P384_Pair (CA_D, CA_Q) or else not Generate_P384_Pair (Leaf_D, Leaf_Q)
           or else not Issue_One_Cert (CE.Root_CA, Name_Copy & " device builder CA (local)", 10, CA_Q, No_Issuer, CA_DER, CA_Len)
           or else not Issue_One_Cert (CE.Code_Signing_Leaf, Name_Copy & " device builder (local)", 2, Leaf_Q, CA_DER (0 .. CA_Len - 1), Leaf_DER, Leaf_Len)
         then
            Fail_Init (S_P.Signing_Failed); return;
         end if;
         Secrets_Vault.Zeroize (CA_D);

         if State.Builder = null then State.Builder := new Builder_Key_State; end if;
         Wipe_Builder_Key (State);
         declare
            Sh_Stat : SRS.Shield_Status := SRS.Shield_Inactive;
         begin
            if not Ensure_Shield_Active (State) then
               Fail_Init (S_P.Signing_Failed); return;
            end if;
            State.Builder.all :=
              (Present => False, Suite => Chosen_Suite, Digest => Chosen_Digest,
               CA_Len => CA_Len, CA_DER => CA_DER, Leaf_Len => Leaf_Len, Leaf_DER => Leaf_DER,
               Shielded_Key => <>);
            SRS.Seal_Scalar
              (Ctx         => State.Shield,
               Domain_Word => State.Domain_Word,
               Tier        => State.Tier,
               Plain       => Leaf_D,
               Scalar_Out  => State.Builder.Shielded_Key,
               Status      => Sh_Stat);
            Secrets_Vault.Zeroize (Leaf_D);
            if Sh_Stat /= SRS.OK then
               Wipe_Builder_Key (State);
               Secrets_Vault.Zeroize (Page_Bytes);
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Refuse (S_P.Signing_Failed); return;
            end if;
            State.Builder.Present := True;
         end;

         if not Persist_Builder (State) then
            Secrets_Vault.Zeroize (Page_Bytes);
            CuBit.Memory_Loans.Close_Mapped (Loan); Refuse (S_P.Storage_Failed); return;
         end if;
         Enroll_Local_Builder_CA (CA_DER (0 .. CA_Len - 1));
         CuBit.Log.Info ("secrets: generated " & S_P.Suite_Name (Chosen_Suite) &
                         " local builder keypair for '" & Name_Copy & "' (domain " & Hex_64 (State.Domain_Word) & ")");
         Write_Builder_Certs_Reply (Page_Bytes, Loan, State.Builder.all);
      end;
   end Handle_Init_Builder_Key;

   procedure Handle_Get_Builder_Certs (From : Process_ID; State : Seal_State; Permit : Secrets_Vault.Builder_Permit) is
      Address  : System.Address;
      Loan     : CuBit.Handles.Memory_Objects.Memory;
      Acquired : Boolean;
   begin
      if not Secrets_Vault.Is_Granted (Permit) then Refuse (S_P.Not_Granted); return;
      elsif State.Builder = null or else not State.Builder.Present then Refuse (S_P.Not_Stored); return;
      end if;
      Map_Client_Loan (From, S_P.Builder_Page_Bytes, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Page_Bytes : Byte_Seq (0 .. S_P.Builder_Page_Bytes - 1) with Import, Address => Address;
      begin
         Write_Builder_Certs_Reply (Page_Bytes, Loan, State.Builder.all);
      end;
   end Handle_Get_Builder_Certs;

   procedure Handle_Sign_Program
     (From    : Process_ID;
      Request : Message;
      State   : Seal_State;
      Permit  : Secrets_Vault.Builder_Permit)
   is
      Req_Suite    : constant Unsigned_64 := Request.words (0);
      Req_Digest   : constant Unsigned_64 := Request.words (1);
      Purpose_Code : constant Unsigned_64 := Request.words (2);
      Payload_Len  : constant Unsigned_64 := Request.words (3);
      Address      : System.Address;
      Loan         : CuBit.Handles.Memory_Objects.Memory;
      Acquired     : Boolean;
      Kind         : SA.Purpose;
   begin
      if not Secrets_Vault.Is_Granted (Permit) then Refuse (S_P.Not_Granted); return;
      elsif not RBG_Ready then Refuse (S_P.Signing_Failed); return;
      elsif State.Builder = null or else not State.Builder.Present then Refuse (S_P.Not_Stored); return;
      elsif (Req_Suite /= 0 and then Req_Suite /= Unsigned_64 (S_P.Signature_Suite'Enum_Rep (State.Builder.Suite)))
        or else (Req_Digest /= 0 and then Req_Digest /= Unsigned_64 (S_P.Digest_Algorithm'Enum_Rep (State.Builder.Digest)))
      then Refuse (S_P.Unsupported_Suite); return;
      elsif Purpose_Code not in 1 .. 2
        or else Payload_Len = 0
        or else Payload_Len > Unsigned_64 (SA.Max_File_Length - SA.Envelopes.Max_Trailer_Length)
      then Refuse (S_P.Malformed_Request); return;
      end if;
      Kind := (if Purpose_Code = 1 then SA.Program else SA.Shared_Image);
      Map_Client_Loan (From, S_P.Builder_Page_Bytes, Loan, Address, Acquired);
      if not Acquired then return; end if;

      declare
         Page_Bytes  : Byte_Seq (0 .. S_P.Builder_Page_Bytes - 1) with Import, Address => Address;
         Digest_In   : SA.Digest;
         UTC_Now     : constant Unsigned_64 := Get_U64_LE (Page_Bytes, N32 (S_P.Sign_Timestamp_Offset));
         Mask        : SK.Blind := [others => 0];
         No_Interm   : constant X509.Byte_Seq (0 .. 0) := [0];
         Trailer_Len : SA.File_Index := 0;
         Sign_Res    : PS.Signing_Result;
         B           : Builder_Key_State renames State.Builder.all;
      begin
         for I in SA.Digest'Range loop Digest_In (I) := Page_Bytes (I); end loop;
         if not Random_Fill (Mask) then
            Secrets_Vault.Zeroize (Page_Bytes);
            CuBit.Memory_Loans.Close_Mapped (Loan); Refuse (S_P.Signing_Failed); return;
         end if;
         declare
            Temp_Key : SK.Scalar := [others => 0];
            Sh_Stat  : SRS.Shield_Status;
         begin
            SRS.Unseal_Scalar
              (Ctx         => State.Shield,
               Domain_Word => State.Domain_Word,
               Tier        => State.Tier,
               Scalar_In   => B.Shielded_Key,
               Plain       => Temp_Key,
               Status      => Sh_Stat);
            if Sh_Stat /= SRS.OK then
               Secrets_Vault.Zeroize (Temp_Key);
               Secrets_Vault.Zeroize (Mask);
               Secrets_Vault.Zeroize (Page_Bytes);
               CuBit.Memory_Loans.Close_Mapped (Loan); Refuse (S_P.Signing_Failed); return;
            end if;
            PS.Sign_Digest
              (SA.File_Length (Payload_Len), Digest_In, Kind, B.Leaf_DER (0 .. B.Leaf_Len - 1),
               1, No_Interm, Temp_Key, Unix_To_Date_Time (UTC_Now), Mask,
               Trailer_Scratch.all, Trailer_Len, Sign_Res);
            Secrets_Vault.Zeroize (Temp_Key);
         end;
         Secrets_Vault.Zeroize (Mask);
         if Sign_Res /= PS.Signed or else Trailer_Len > S_P.Builder_Page_Bytes then
            Secrets_Vault.Zeroize (Page_Bytes);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            CuBit.Log.Warning ("secrets: P-384 Sign_Digest failed (" & PS.Signing_Result'Image (Sign_Res) & ")");
            Refuse (S_P.Signing_Failed); return;
         end if;
         Page_Bytes := [others => 0];
         for I in 0 .. Trailer_Len - 1 loop Page_Bytes (I) := Trailer_Scratch (I); end loop;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         if not Local_Builder_Enrolled then Enroll_Local_Builder_CA (B.CA_DER (0 .. B.CA_Len - 1)); end if;
         CuBit.Log.Info ("secrets: signed SIGN-001 (" & S_P.Suite_Name (B.Suite) & ", " & Image (Payload_Len) &
                         " bytes, trailer" & SA.File_Index'Image (Trailer_Len) & " bytes) for process " & Image (To_Word (From)));
         Send_Current (S_P.Reply_OK, 3, Unsigned_64 (Trailer_Len),
                       Unsigned_64 (S_P.Signature_Suite'Enum_Rep (B.Suite)),
                       Unsigned_64 (S_P.Digest_Algorithm'Enum_Rep (B.Digest)));
      end;
   end Handle_Sign_Program;

   procedure Derive_Slot_KEK
     (Algo        : Secrets_Vault.KDF_Algorithm;
      Material    : Byte_Seq;
      Salt        : Secrets_Vault.Salt_Array;
      Iterations  : Unsigned_32;
      Domain_Word : Unsigned_64;
      Tier        : Secrets_Vault.Vault_Tier;
      KEK         : out Secrets_Vault.Vault_Key;
      OK          : out Boolean)
   is
   begin
      KEK := [others => 0];
      OK := False;
      case Algo is
         when Secrets_Vault.PBKDF2_HMAC_SHA384 =>
            if Material'Length in 1 .. Secrets_Vault.Maximum_Passphrase_Bytes
              and then Iterations in Secrets_Vault.Minimum_PBKDF2_Iterations
                                     .. Secrets_Vault.Maximum_PBKDF2_Iterations
            then
               Secrets_Vault.Derive_Key_PBKDF2_SHA384 (Material, Salt, Iterations, KEK);
               OK := True;
            end if;
         when Secrets_Vault.PBKDF2_HMAC_SHA256 =>
            if Material'Length in 1 .. Secrets_Vault.Maximum_Passphrase_Bytes
              and then Iterations in Secrets_Vault.Minimum_PBKDF2_Iterations
                                     .. Secrets_Vault.Maximum_PBKDF2_Iterations
            then
               Secrets_Vault.Derive_Key_PBKDF2 (Material, Salt, Iterations, KEK);
               OK := True;
            end if;
         when Secrets_Vault.HKDF_SHA384 =>
            if Material'Length in 16 .. Secrets_Vault.Maximum_IKM_Bytes then
               Secrets_Vault.Derive_Key_HKDF_SHA384 (Material, Salt, Domain_Word, Tier, KEK);
               OK := True;
            end if;
         when Secrets_Vault.HKDF_SHA256 =>
            if Material'Length in 16 .. Secrets_Vault.Maximum_IKM_Bytes then
               Secrets_Vault.Derive_Key_HKDF (Material, Salt, Domain_Word, Tier, KEK);
               OK := True;
            end if;
      end case;
   end Derive_Slot_KEK;

   procedure Decode_KDF_Request
     (Code : Unsigned_64;
      Algo : out Secrets_Vault.KDF_Algorithm;
      OK   : out Boolean)
   is
   begin
      OK := True;
      case Code is
         when S_P.KDF_Mode_Default | S_P.KDF_Mode_PBKDF2_SHA384 =>
            Algo := Secrets_Vault.PBKDF2_HMAC_SHA384;
         when S_P.KDF_Mode_HKDF_SHA384 =>
            Algo := Secrets_Vault.HKDF_SHA384;
         when S_P.KDF_Mode_PBKDF2 =>
            Algo := Secrets_Vault.PBKDF2_HMAC_SHA256;
         when S_P.KDF_Mode_HKDF =>
            Algo := Secrets_Vault.HKDF_SHA256;
         when others =>
            Algo := Secrets_Vault.PBKDF2_HMAC_SHA384;
            OK := False;
      end case;
   end Decode_KDF_Request;

   procedure Decode_Slot_Kind_Request
     (Code    : Unsigned_64;
      Algo    : Secrets_Vault.KDF_Algorithm;
      Kind    : out Secrets_Vault.Slot_Kind;
      OK      : out Boolean)
   is
   begin
      OK := True;
      case Code is
         when S_P.Slot_Kind_Auto =>
            Kind :=
              (if Algo in Secrets_Vault.PBKDF2_HMAC_SHA256 | Secrets_Vault.PBKDF2_HMAC_SHA384
               then Secrets_Vault.Slot_Passphrase
               else Secrets_Vault.Slot_Hardware_Key);
         when S_P.Slot_Kind_Passphrase =>
            Kind := Secrets_Vault.Slot_Passphrase;
         when S_P.Slot_Kind_Hardware_Key =>
            Kind := Secrets_Vault.Slot_Hardware_Key;
         when S_P.Slot_Kind_Recovery_Key =>
            Kind := Secrets_Vault.Slot_Recovery_Key;
         when S_P.Slot_Kind_TPM_Boot =>
            Kind := Secrets_Vault.Slot_TPM_Boot;
         when others =>
            Kind := Secrets_Vault.Slot_Unused;
            OK := False;
      end case;
   end Decode_Slot_Kind_Request;

   procedure Validate_Slot_Request
     (Request  : Message;
      Req_Algo : out Secrets_Vault.KDF_Algorithm;
      Req_Kind : out Secrets_Vault.Slot_Kind;
      Key_Len  : out Unsigned_64;
      OK       : out Boolean)
   is
      KDF_OK, Kind_OK : Boolean;
   begin
      Key_Len := Request.words (2);
      Decode_KDF_Request (Request.words (3), Req_Algo, KDF_OK);
      Decode_Slot_Kind_Request (Request.words (1), Req_Algo, Req_Kind, Kind_OK);
      OK := KDF_OK and then Kind_OK
        and then Key_Len in 1 .. Unsigned_64 (Secrets_Vault.Maximum_Passphrase_Bytes)
        and then (Req_Algo not in Secrets_Vault.HKDF_SHA256 | Secrets_Vault.HKDF_SHA384
                  or else Key_Len >= 16);
   end Validate_Slot_Request;

   procedure Wrap_Slot_From_Material
     (Material    : in out Byte_Seq;
      Master_Key  : Secrets_Vault.Vault_Key;
      Domain_Word : Unsigned_64;
      Tier        : Secrets_Vault.Vault_Tier;
      Req_Algo    : Secrets_Vault.KDF_Algorithm;
      Req_Kind    : Secrets_Vault.Slot_Kind;
      Slot_Out    : out Secrets_Vault.Wrapped_Slot;
      Why         : out S_P.Refusal;
      OK          : out Boolean)
   is
      Salt       : Secrets_Vault.Salt_Array := [others => 0];
      Wrap_Nonce : Secrets_Vault.Nonce_Array := [others => 0];
      KEK        : Secrets_Vault.Vault_Key := [others => 0];
      KEK_OK     : Boolean := False;
      Iter       : constant Unsigned_32 :=
        (if Req_Algo in Secrets_Vault.PBKDF2_HMAC_SHA256 | Secrets_Vault.PBKDF2_HMAC_SHA384
         then Secrets_Vault.Default_PBKDF2_Iterations else 0);
      V_Status   : Secrets_Vault.Seal_Status;
      RBG_OK1, RBG_OK2 : Boolean := False;
   begin
      Secrets_Vault.Clear_Slot (Slot_Out);
      Why := S_P.Storage_Failed;
      OK := False;
      SPARKTLS.RBG.Random (Salt, RBG_OK1);
      SPARKTLS.RBG.Random (Wrap_Nonce, RBG_OK2);
      if not RBG_OK1 or else not RBG_OK2 or else SPARKTLS.RBG.Status /= SPARKTLS.RBG.Ready then
         Secrets_Vault.Zeroize (Material);
         return;
      end if;
      Derive_Slot_KEK (Req_Algo, Material, Salt, Iter, Domain_Word, Tier, KEK, KEK_OK);
      Secrets_Vault.Zeroize (Material);
      if not KEK_OK then
         Secrets_Vault.Zeroize (KEK);
         Why := S_P.Malformed_Request;
         return;
      end if;
      Secrets_Vault.Wrap_Master_Key
        (Master_Key, KEK, Domain_Word, Tier, Req_Kind, Req_Algo, Iter, Salt, Wrap_Nonce, Slot_Out, V_Status);
      Secrets_Vault.Zeroize (KEK);
      OK := (V_Status = Secrets_Vault.OK);
   end Wrap_Slot_From_Material;

   function Unlock_Presented_Auth (Request : Message) return Unsigned_8 is
   begin
      if Request.tag.label = S_P.Unlock_Vault_Operation then
         return Unsigned_8 (DCA.Wire_Auth_Level'Enum_Rep (DCA.Auth_Password_Or_PIN));
      elsif Request.tag.label = S_P.Unlock_HW_Factor_Operation then
         if Request.words (1) in S_P.HW_Factor_FIDO2_HMAC | S_P.HW_Factor_PIV_ECDH then
            return Unsigned_8 (DCA.Wire_Auth_Level'Enum_Rep (DCA.Auth_Hardware_Key));
         end if;
      end if;
      return 0;
   end Unlock_Presented_Auth;

   function Caller_Is_Vault_Admin
     (From            : Process_ID;
      Request         : Message;
      Is_Domain_Vault : Boolean;
      State           : Seal_State) return Boolean
   is
      Proc_Found : Boolean := False;
      Proc       : SIP.Process_Entry;
   begin
      if Request.authorityTag /= S_P.Secrets_Admin_Tag then
         return False;
      end if;
      SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
      return Proc_Found
        and then (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                  else Proc.Domain_Word = DI.To_Word (DI.System_Domain))
        and then SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin);
   end Caller_Is_Vault_Admin;

   procedure Elevate_Domain_Auth
     (Domain        : DI.Domain_Identity;
      Verified_Auth : DCA.Wire_Auth_Level)
   is
      use type Domain_Policies.Update_Result;
      Found, Configured, Frozen : Boolean := False;
      Meta                      : Vault_Meta;
      Status                    : Domain_Policies.Update_Result;
   begin
      if not DCA.Is_Restricted_Domain (Domain) then
         return;
      end if;
      Domain_Policies.Lookup_Stored (Policies, Domain, Found, Configured, Frozen, Meta);
      if Found and then Configured and then not Frozen and then Verified_Auth > Meta.Current_Auth then
         Meta.Current_Auth := Verified_Auth;
         Domain_Policies.Set_Ceiling (Policies, Domain, Meta, Status);
         if Status not in Domain_Policies.Inserted | Domain_Policies.Updated then
            CuBit.Log.Warning ("secrets: failed to elevate domain auth claim");
         end if;
      end if;
   end Elevate_Domain_Auth;

   procedure Handle_Unlock_Vault
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Admin_Auth : constant Boolean :=
        Caller_Is_Vault_Admin (From, Request, Is_Domain_Vault, State);
      Caller     : constant Secrets_Vault.Caller_Claims :=
        Secrets_Vault.Effective_Unlock_Claims
          (Make_Caller_Claims (Is_Domain_Vault, Meta),
           Admin_Authorized => Admin_Auth,
           Presented_Auth   => Unlock_Presented_Auth (Request));
      Slot_Req : constant Unsigned_64 := Request.words (1);
      Key_Len  : Unsigned_64;
      Req_Algo : Secrets_Vault.KDF_Algorithm;
      Req_Kind : Secrets_Vault.Slot_Kind;
      Args_OK  : Boolean;
      Now_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Address  : System.Address;
      Loan     : CuBit.Handles.Memory_Objects.Memory;
      Acquired : Boolean;
   begin
      if not Secrets_Vault.Claims_Satisfied (Caller) then Refuse (S_P.Not_Granted); return;
      elsif Secrets_Vault.Is_Rate_Limited (State.Throttle, Now_Ms) then
         CuBit.Log.Warning ("secrets: AUDIT unlock rate-limited for domain " & Hex_64 (State.Domain_Word) & " tier=" & Tier_Tag (State.Tier));
         Refuse (S_P.Rate_Limited); return;
      elsif not FS_Available or else not RBG_Ready then Refuse (S_P.Storage_Failed); return;
      end if;
      Validate_Slot_Request (Request, Req_Algo, Req_Kind, Key_Len, Args_OK);
      if not Args_OK then Refuse (S_P.Malformed_Request); return; end if;
      Map_Client_Loan (From, Key_Len, Loan, Address, Acquired);
      if not Acquired then return; end if;

      declare
         Raw_Loan         : Byte_Seq (0 .. N32 (Key_Len) - 1) with Import, Address => Address;
         Material         : Byte_Seq (0 .. N32 (Key_Len) - 1) := Raw_Loan;
         Blob_Len         : N32 := 0;
         File_Found, Read_OK, Unwrapped : Boolean := False;
         Hdr              : Secrets_Vault.Envelope_Header;
         V_Status         : Secrets_Vault.Seal_Status;
         KEK, MK          : Secrets_Vault.Vault_Key := [others => 0];
         KEK_OK           : Boolean := False;
         Plain_Len        : N32 := 0;
         Any_File_Existed, Unlocked_Existing, Recovered_Backup : Boolean := False;
         Primary_Gen_Seen : Unsigned_64 := State.Generation;
         NV_Floor         : constant Unsigned_64 := TPM_NV_Read_Floor (State.Tier, State.Domain_Word);
         Primary_Floor    : constant Unsigned_64 := Unsigned_64'Max (State.Generation, NV_Floor);
         Bak_Floor        : constant Unsigned_64 :=
           Unsigned_64'Max
             (Unsigned_64'Max ((if Primary_Floor > 1 then Primary_Floor - 1 else 0), State.Revocation_Floor),
              NV_Floor);

         procedure Fail_Unlock (Why : S_P.Refusal; Count_Failure : Boolean := False) is
         begin
            Secrets_Vault.Zeroize (MK); Secrets_Vault.Zeroize (Material);
            if Count_Failure then Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms); end if;
            Refuse (Why);
         end Fail_Unlock;

         procedure Attempt_Unseal_Loaded (Min_Gen : Unsigned_64; Bad_Key, OK : out Boolean) is
         begin
            Bad_Key := False; OK := False; Unwrapped := False; MK := [others => 0];
            Secrets_Vault.Inspect_Header_V2 (Blob_Scratch.all (0 .. Blob_Len - 1), Hdr, V_Status);
            if V_Status /= Secrets_Vault.OK or else Hdr.Domain_Word /= State.Domain_Word
              or else Hdr.Tier /= State.Tier
              or else Secrets_Vault."/=" (Hdr.Kind, Secrets_Vault.Payload_Vault_Table)
              or else Hdr.Generation < Min_Gen
            then return; end if;
            for S in 1 .. Hdr.Slot_Total loop
               declare
                  Slot_Permit : Secrets_Vault.Vault_Manage_Permit;
                  Iter_OK     : constant Boolean :=
                    (Hdr.Slots (S).Algo not in Secrets_Vault.PBKDF2_HMAC_SHA256 | Secrets_Vault.PBKDF2_HMAC_SHA384)
                    or else Hdr.Slots (S).Iterations >= Secrets_Vault.Production_Min_PBKDF2_Iterations;
               begin
                  Secrets_Vault.Request_Unlock_Slot_Permit (Caller, Hdr.Require_Hardware_Only, Hdr.Slots (S).Kind, Slot_Permit);
                  if Hdr.Slots (S).Active and then Secrets_Vault.Is_Granted (Slot_Permit) and then Iter_OK
                    and then (Slot_Req = S_P.Slot_Kind_Auto or else Hdr.Slots (S).Kind = Req_Kind)
                  then
                     Derive_Slot_KEK (Hdr.Slots (S).Algo, Material, Hdr.Slots (S).Salt, Hdr.Slots (S).Iterations,
                                      State.Domain_Word, State.Tier, KEK, KEK_OK);
                     if KEK_OK then
                        Secrets_Vault.Unwrap_Master_Key (Hdr.Slots (S), KEK, State.Domain_Word, State.Tier, MK, V_Status);
                        Secrets_Vault.Zeroize (KEK);
                        if V_Status = Secrets_Vault.OK then Unwrapped := True; exit; end if;
                     end if;
                  end if;
               end;
            end loop;
            if not Unwrapped then Secrets_Vault.Zeroize (MK); Bad_Key := True; return; end if;
            Secrets_Vault.Unseal_V2
              (Blob_Scratch.all (0 .. Blob_Len - 1), State.Domain_Word, State.Tier, Min_Gen, MK,
               Plain_Scratch.all, Plain_Len, Hdr, V_Status, Expected_Kind => Secrets_Vault.Payload_Vault_Table);
            if V_Status /= Secrets_Vault.OK or else not Deserialize_Table (Plain_Scratch.all, Plain_Len, Table, State) then
               Secrets_Vault.Zeroize (MK); Secrets_Vault.Zeroize (Plain_Scratch.all); return;
            end if;
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Primary_Gen_Seen := Unsigned_64'Max (Primary_Gen_Seen, Hdr.Generation);
            OK := True;
         end Attempt_Unseal_Loaded;

         Bad_Key, Unseal_OK : Boolean := False;
      begin
         --  SEC-029.5 TOCTOU defense: single copy out of client loan + immediate scrub.
         Secrets_Vault.Zeroize (Raw_Loan);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         for Try_Bak in False .. True loop
            Read_Vault_File
              (CBVT_Path ("tier", State.Tier, State.Domain_Word, Backup => Try_Bak),
               Blob_Scratch.all, Blob_Len, File_Found, Read_OK);
            if not Read_OK then
               Any_File_Existed := True;
               Secrets_Vault.Zeroize (Blob_Scratch.all);
            elsif File_Found then
               Any_File_Existed := True;
               Attempt_Unseal_Loaded ((if Try_Bak then Bak_Floor else Primary_Floor), Bad_Key, Unseal_OK);
               Secrets_Vault.Zeroize (Blob_Scratch.all);
               if Unseal_OK then
                  Unlocked_Existing := True; Recovered_Backup := Try_Bak; exit;
               elsif Bad_Key and then not Try_Bak then
                  Fail_Unlock (S_P.Auth_Failed, Count_Failure => True); return;
               end if;
            else
               Secrets_Vault.Zeroize (Blob_Scratch.all);
            end if;
         end loop;

         if Any_File_Existed and then not Unlocked_Existing then
            Fail_Unlock (S_P.Auth_Failed, Count_Failure => True); return;
         end if;

         --  SEC-029.6 missing-file tamper defense: if both .cbvt and .cbvt.bak
         --  were deleted offline while the TPM NV floor > 0, NEVER allow fresh
         --  generation-0 vault creation or silent ephemeral downgrade!
         if not Unlocked_Existing
           and then not Secrets_Vault.Allow_Fresh_Vault_Creation (Any_File_Existed, NV_Floor)
         then
            State.Persistence_Enabled := True;
            State.Locked              := True;
            State.Missing_Blob_Tamper := True;
            CuBit.Log.Warning
              ("secrets: AUDIT TAMPER ALERT — refused fresh vault creation; "
               & "missing .cbvt/.cbvt.bak with TPM NV floor=" & Image (NV_Floor)
               & " for domain " & Hex_64 (State.Domain_Word) & " tier=" & Tier_Tag (State.Tier));
            Fail_Unlock (S_P.Auth_Failed, Count_Failure => True); return;
         end if;

         if Unlocked_Existing then
            Secrets_Vault.Zeroize (Material);
            Secrets_Vault.Record_Unlock_Success (State.Throttle);
            State.Persistence_Enabled := True;
            State.Locked := False;
            State.Missing_Blob_Tamper := False;
            State.Require_Hardware_Only := Hdr.Require_Hardware_Only;
            State.Generation := Unsigned_64'Max (Primary_Gen_Seen, Hdr.Generation);
            State.Slots := Hdr.Slots;
            State.Master_Key := MK;
            Secrets_Vault.Zeroize (MK);
            if Recovered_Backup then
               declare
                  Healed : constant Boolean := Persist_Vault (Table, State, Sync_Backup_To_New => True);
                  pragma Unreferenced (Healed);
               begin
                  CuBit.Log.Warning ("secrets: AUDIT recovered vault from .cbvt.bak for domain " & Hex_64 (State.Domain_Word));
               end;
            end if;
            if State.Tier /= Secrets_Vault.Tier_Vault then Load_Builder_If_Present (State); end if;
            CuBit.Log.Info
              ("secrets: AUDIT unlocked vault domain=" & Hex_64 (State.Domain_Word) &
               " tier=" & Tier_Tag (State.Tier) & " gen=" & Image (State.Generation));
         else
            if Req_Kind = Secrets_Vault.Slot_Passphrase and then Key_Len < 8 then
               Fail_Unlock (S_P.Bad_Value); return;
            end if;
            declare
               Slot1   : Secrets_Vault.Wrapped_Slot;
               Wrap_OK : Boolean;
               Why     : S_P.Refusal;
            begin
               if not Random_Fill (MK) then Fail_Unlock (S_P.Storage_Failed); return; end if;
               Wrap_Slot_From_Material (Material, MK, State.Domain_Word, State.Tier, Req_Algo, Req_Kind, Slot1, Why, Wrap_OK);
               Secrets_Vault.Zeroize (Material);
               if not Wrap_OK then Secrets_Vault.Zeroize (MK); Refuse (Why); return; end if;
               Secrets_Vault.Clear_Slots (State.Slots);
               State.Slots (1) := Slot1;
               State.Persistence_Enabled := True; State.Locked := False;
               State.Require_Hardware_Only := False; State.Generation := 0;
               State.Master_Key := MK; Secrets_Vault.Zeroize (MK);
               if not Persist_Vault (Table, State, Sync_Backup_To_New => True) then
                  Wipe_Seal_Key (State); Refuse (S_P.Storage_Failed); return;
               end if;
               Secrets_Vault.Record_Unlock_Success (State.Throttle);
               CuBit.Log.Info
                 ("secrets: AUDIT created vault domain=" & Hex_64 (State.Domain_Word) &
                  " tier=" & Tier_Tag (State.Tier) & " gen=" & Image (State.Generation));
            end;
         end if;
         if Is_Domain_Vault and then Admin_Auth then
            Elevate_Domain_Auth (Request.senderDomain, DCA.Auth_Password_Or_PIN);
         end if;
         Send_Current (S_P.Reply_OK, 2, State.Generation, Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)));
      end;
   end Handle_Unlock_Vault;

   --  BOOT-001.10: Upgrade-safe TPM2 PolicyAuthorize PCR-11 @system unlock.
   procedure Handle_Unlock_TPM_Policy
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      package TPA renames TPM2_Policy_Authorize;
      package TP renames TPM2_Protocol;
      use type TPA.Unseal_Verdict;

      Caller     : constant Secrets_Vault.Caller_Claims := Make_Caller_Claims (Is_Domain_Vault, Meta);
      IKM_Len    : constant Unsigned_64 := Request.words (1);
      Total_Len  : constant Unsigned_64 := Request.words (2);
      Now_Ms     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Loan       : CuBit.Handles.Memory_Objects.Memory;
      Address    : System.Address;
      Acquired   : Boolean;
      Boot_Flags : constant Unsigned_64 := CuBit.System_Facts.Kernel_Boot_Security_Flags;
      TPM_Up     : constant Boolean     := (Boot_Flags and 16#40#) /= 0;
      Anchor_KID : constant Unsigned_64 := CuBit.System_Facts.Kernel_Trust_Anchor_Key_ID;
      Live_SVN   : constant Unsigned_32 := Unsigned_32 (CuBit.System_Facts.Kernel_Active_Min_SVN and 16#FFFF_FFFF#);
      Live_PCR11 : TP.Bytes_32 := [others => 0];
   begin
      if not Caller.Is_System or else State.Tier /= Secrets_Vault.Tier_System then
         Refuse (S_P.Not_Granted);
         return;
      elsif Secrets_Vault.Is_Rate_Limited (State.Throttle, Now_Ms) then
         Refuse (S_P.Rate_Limited);
         return;
      elsif not FS_Available or else not RBG_Ready then
         Refuse (S_P.Storage_Failed);
         return;
      elsif IKM_Len < 16 or else IKM_Len > Unsigned_64 (Secrets_Vault.Maximum_IKM_Bytes)
        or else Total_Len /= Unsigned_64 (TPA.Record_Bytes) + 32 + IKM_Len
      then
         Refuse (S_P.Malformed_Request);
         return;
      end if;

      for W_Idx in 0 .. 3 loop
         declare
            Word : constant Unsigned_64 := CuBit.System_Facts.Kernel_TPM_PCR11_Word (W_Idx);
         begin
            for B in 0 .. 7 loop
               Live_PCR11 (W_Idx * 8 + B) := Unsigned_8 (Shift_Right (Word, B * 8) and 16#FF#);
            end loop;
         end;
      end loop;

      Map_Client_Loan (From, Total_Len, Loan, Address, Acquired);
      if not Acquired then
         return;
      end if;

      declare
         Raw      : Byte_Seq (0 .. N32 (Total_Len) - 1) with Import, Address => Address;
         Rec_Buf  : TPA.Record_Buffer := [others => 0];
         Auth_PK  : Bytes_32 := [others => 0];
         PK_Dig   : SPARKNaCl.Hashing.SHA384.Digest;
         PK_KID   : Unsigned_64 := 0;
         Rec      : TPA.Policy_Approval_Record;
         Sig_OK   : Boolean := False;
         Verdict  : TPA.Unseal_Verdict;
         Material : Byte_Seq (0 .. N32 (IKM_Len) - 1) := [others => 0];
         Blob_Len : N32 := 0;
         Found, Read_OK, Unwrapped : Boolean := False;
         Hdr      : Secrets_Vault.Envelope_Header;
         V_St     : Secrets_Vault.Seal_Status;
         KEK, MK  : Secrets_Vault.Vault_Key := [others => 0];
         KEK_OK   : Boolean := False;
         Plain_N  : N32 := 0;
      begin
         for I in 0 .. TPA.Record_Bytes - 1 loop
            Rec_Buf (I) := Raw (N32 (I));
         end loop;
         for I in 0 .. 31 loop
            Auth_PK (Index_32 (I)) := Raw (N32 (TPA.Record_Bytes + I));
         end loop;
         for I in 0 .. N32 (IKM_Len) - 1 loop
            Material (I) := Raw (N32 (TPA.Record_Bytes + 32) + I);
         end loop;
         Secrets_Vault.Zeroize (Raw);
         CuBit.Memory_Loans.Close_Mapped (Loan);

         SPARKNaCl.Hashing.SHA384.Hash (PK_Dig, Auth_PK);
         for I in 0 .. 7 loop
            PK_KID := PK_KID or Shift_Left (Unsigned_64 (PK_Dig (N32 (I))), I * 8);
         end loop;

         TPA.Decode_Approval (Rec_Buf, Rec);
         if (Anchor_KID = 0 or else PK_KID = Anchor_KID) then
            Sig_OK := TPA.Verify_Approval_Ed25519 (Rec, Auth_PK, PK_KID);
         end if;

         Verdict := TPA.Evaluate_Policy_Unseal
           (TPM_Present    => TPM_Up,
            Approval_Valid => Sig_OK,
            Live_PCR11     => Live_PCR11,
            Approved_PCR11 => Rec.Approved_PCR11_SHA256,
            Live_Min_SVN   => Live_SVN,
            Approved_SVN   => Rec.Min_SVN);

         if Verdict /= TPA.Allow_Unseal then
            Secrets_Vault.Zeroize (Material);
            Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
            CuBit.Log.Warning
              ("secrets: AUDIT TPM2 PolicyAuthorize unlock REFUSED (" &
               TPA.Unseal_Verdict'Image (Verdict) & ")");
            Refuse (S_P.Auth_Failed);
            return;
         end if;

         Read_Vault_File
           (CBVT_Path ("tier", State.Tier, State.Domain_Word, Backup => False),
            Blob_Scratch.all, Blob_Len, Found, Read_OK);
         if not Read_OK or else not Found then
            Secrets_Vault.Zeroize (Material);
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            Refuse (S_P.Storage_Failed);
            return;
         end if;

         Secrets_Vault.Inspect_Header_V2 (Blob_Scratch.all (0 .. Blob_Len - 1), Hdr, V_St);
         if V_St = Secrets_Vault.OK and then Hdr.Domain_Word = State.Domain_Word
           and then Hdr.Tier = State.Tier and then Hdr.Generation >= State.Generation
         then
            for S in 1 .. Hdr.Slot_Total loop
               if Hdr.Slots (S).Active and then Hdr.Slots (S).Kind = Secrets_Vault.Slot_TPM_Boot then
                  Derive_Slot_KEK
                    (Hdr.Slots (S).Algo, Material, Hdr.Slots (S).Salt, Hdr.Slots (S).Iterations,
                     State.Domain_Word, State.Tier, KEK, KEK_OK);
                  if KEK_OK then
                     Secrets_Vault.Unwrap_Master_Key
                       (Hdr.Slots (S), KEK, State.Domain_Word, State.Tier, MK, V_St);
                     Secrets_Vault.Zeroize (KEK);
                     if V_St = Secrets_Vault.OK then
                        Unwrapped := True;
                        exit;
                     end if;
                  end if;
               end if;
            end loop;
         end if;

         Secrets_Vault.Zeroize (Material);
         if not Unwrapped then
            Secrets_Vault.Zeroize (MK);
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
            Refuse (S_P.Auth_Failed);
            return;
         end if;

         Secrets_Vault.Unseal_V2
           (Blob_Scratch.all (0 .. Blob_Len - 1), State.Domain_Word, State.Tier,
            State.Generation, MK, Plain_Scratch.all, Plain_N, Hdr, V_St,
            Expected_Kind => Secrets_Vault.Payload_Vault_Table);
         Secrets_Vault.Zeroize (Blob_Scratch.all);
         if V_St /= Secrets_Vault.OK or else not Deserialize_Table (Plain_Scratch.all, Plain_N, Table, State) then
            Secrets_Vault.Zeroize (MK);
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Refuse (S_P.Auth_Failed);
            return;
         end if;
         Secrets_Vault.Zeroize (Plain_Scratch.all);

         Secrets_Vault.Record_Unlock_Success (State.Throttle);
         State.Persistence_Enabled   := True;
         State.Locked                := False;
         State.Missing_Blob_Tamper   := False;
         State.Require_Hardware_Only := Hdr.Require_Hardware_Only;
         State.Generation            := Unsigned_64'Max (State.Generation, Hdr.Generation);
         State.Slots                 := Hdr.Slots;
         State.Master_Key            := MK;
         Secrets_Vault.Zeroize (MK);
         Load_Builder_If_Present (State);
         CuBit.Log.Info ("secrets: AUDIT @system vault unlocked via TPM2 PolicyAuthorize PCR 11");
         Send_Current (S_P.Reply_OK, 2, State.Generation, Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)));
      end;
   end Handle_Unlock_TPM_Policy;

   procedure Handle_Vault_Info (State : Seal_State) is
      Flags : constant Unsigned_64 :=
        (if State.Persistence_Enabled then S_P.Info_Flag_Persistence else 0)
        or (if State.Locked then S_P.Info_Flag_Locked else 0)
        or (if State.Require_Hardware_Only then S_P.Info_Flag_Hardware_Only else 0)
        or (if TPM_Available then S_P.Info_Flag_TPM_Anti_Rollback else 0)
        or (if State.HW_Meta.TPM_Active then S_P.Info_Flag_TPM_Sealed else 0)
        or (if State.HW_Meta.FIDO2_Active then S_P.Info_Flag_FIDO2_Enrolled else 0)
        or (if State.HW_Meta.PIV_Active then S_P.Info_Flag_PIV_ECDH_Enrolled else 0)
        or (if TPM_Available and then TPM_PCR_Policy_Active then S_P.Info_Flag_PCR_Policy_Bound else 0)
        or (if State.Missing_Blob_Tamper then S_P.Info_Flag_Vault_Missing_Tamper else 0)
        or (if CuBit.System_Facts.IOMMU_Active then S_P.Info_Flag_IOMMU_Active else 0);
   begin
      Send_Current
        (S_P.Reply_OK, 4, Flags,
         Unsigned_64 (if State.Locked then State.Last_Slot_Mask
                      else Secrets_Vault.Slot_Mask (State.Slots)),
         State.Generation, State.Throttle.Total_Failures);
   end Handle_Vault_Info;

   --  SEC-029.4: Direct secrets.svc -> hwkey.svc / tpm.drv hardware factor
   --  enrollment. Raw FIDO2 hmac-secret / PIV Slot 9D ECDH / TPM2 sealed KEK
   --  IKM NEVER leaves secrets.svc or enters secrets.app.
   procedure Handle_Enroll_HW_Factor
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Caller     : constant Secrets_Vault.Caller_Claims := Make_Caller_Claims (Is_Domain_Vault, Meta);
      Factor     : constant Unsigned_64 := Request.words (1);
      PIN_Len    : constant Unsigned_64 := Request.words (2);
      Flags_W    : constant Unsigned_64 := Request.words (3);
      Free_Idx   : Natural := 0;
      PIN_Copy   : String (1 .. HWP.Max_FIDO2_PIN_Len) := [others => ' '];
      IKM        : Byte_Seq (0 .. 31) := [others => 0];
      Slot_Kind  : Secrets_Vault.Slot_Kind := Secrets_Vault.Slot_Hardware_Key;
      New_Meta   : HW_Binding_Meta := State.HW_Meta;
      New_Slot   : Secrets_Vault.Wrapped_Slot;
      Wrap_OK    : Boolean := False;
      Why        : S_P.Refusal := S_P.Storage_Failed;
   begin
      if not Secrets_Vault.Claims_Satisfied (Caller)
        or else Request.authorityTag /= S_P.Secrets_Admin_Tag
      then
         Refuse (S_P.Not_Granted); return;
      elsif not State.Persistence_Enabled or else State.Locked or else not RBG_Ready then
         Refuse (S_P.Vault_Locked); return;
      elsif not HW_Loan_Ready then
         Refuse (S_P.Storage_Failed); return;
      elsif Factor not in S_P.HW_Factor_FIDO2_HMAC .. S_P.HW_Factor_TPM2_Seal
        or else PIN_Len > HWP.Max_FIDO2_PIN_Len
      then
         Refuse (S_P.Malformed_Request); return;
      end if;

      for S in Secrets_Vault.Slot_Index loop
         if not State.Slots (S).Active then Free_Idx := S; exit; end if;
      end loop;
      if Free_Idx = 0 then
         Refuse (S_P.Slot_Full); return;
      end if;

      if PIN_Len > 0 then
         declare
            Loan     : CuBit.Handles.Memory_Objects.Memory;
            Addr     : System.Address;
            Acquired : Boolean;
         begin
            Map_Client_Loan (From, PIN_Len, Loan, Addr, Acquired);
            if not Acquired then return; end if;
            declare
               Raw_PIN : String (1 .. Natural (PIN_Len)) with Import, Address => Addr;
            begin
               PIN_Copy (1 .. Natural (PIN_Len)) := Raw_PIN;
               Zeroize_String (Raw_PIN);
            end;
            CuBit.Memory_Loans.Close_Mapped (Loan);
         end;
      end if;

      case Factor is
         when S_P.HW_Factor_FIDO2_HMAC =>
            if not HWKey_Available or else not CuBit.Handles.Valid (HWKey_Endpoint) then
               Zeroize_String (PIN_Copy); Refuse (S_P.Storage_Failed); return;
            elsif PIN_Len = 0 then
               Zeroize_String (PIN_Copy); Refuse (S_P.Malformed_Request); return;
            end if;
            declare
               Salt_B : Byte_Seq (0 .. 31) := [others => 0];
               Msg    : Message := NULL_MESSAGE;
               DL     : Unsigned_64;
               Tag    : MessageTag;
               CID_L  : Natural := 0;
            begin
               if not Random_Fill (Salt_B) then
                  Zeroize_String (PIN_Copy); Refuse (S_P.Storage_Failed); return;
               end if;
               CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               declare
                  Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
               begin
                  Wire := (others => <>);
                  Wire.PIN_Len := Unsigned_16 (PIN_Len);
                  Wire.PIN (1 .. Natural (PIN_Len)) := PIN_Copy (1 .. Natural (PIN_Len));
                  for I in 0 .. 31 loop
                     Wire.Salt (I) := Unsigned_8 (Salt_B (N32 (I)));
                  end loop;
               end;
               Zeroize_String (PIN_Copy);
               Msg.tag := (label => HWP.Op_FIDO2_Make_Vault_Cred, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               DL  := CuBit.Deadlines.Kernel_Word
                 (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 30_000));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
               if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                 and then Msg.words (0) = HWP.FIDO2_OK
                 and then Msg.words (1) in 1 .. HWP.Max_FIDO2_Cred_ID
               then
                  declare
                     Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
                  begin
                     CID_L := Natural (Msg.words (1));
                     New_Meta.FIDO2_Active   := True;
                     New_Meta.FIDO2_Cred_Len := CID_L;
                     New_Meta.FIDO2_Cred_ID  := Wire.Cred_ID;
                     New_Meta.FIDO2_Salt     := Wire.Salt;
                     for I in 0 .. 31 loop
                        IKM (N32 (I)) := Byte (Wire.HMAC_Out (I));
                     end loop;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               else
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  Secrets_Vault.Zeroize (Salt_B);
                  Refuse (S_P.Auth_Failed); return;
               end if;
               Secrets_Vault.Zeroize (Salt_B);
            end;
            Slot_Kind := Secrets_Vault.Slot_Hardware_Key;

         when S_P.HW_Factor_PIV_ECDH =>
            if not HWKey_Available or else not CuBit.Handles.Valid (HWKey_Endpoint) then
               Zeroize_String (PIN_Copy); Refuse (S_P.Storage_Failed); return;
            elsif PIN_Len not in 6 .. 8 then
               Zeroize_String (PIN_Copy); Refuse (S_P.Malformed_Request); return;
            end if;
            declare
               K_E      : Byte_Seq (0 .. 31) := [others => 0];
               Q_E      : Byte_Seq (0 .. 64) := [others => 0];
               Jac      : SPARKTLSCrypto.P256.Point.P256_Jacobian;
               Non_Zero : Boolean := False;
               Msg      : Message := NULL_MESSAGE;
               DL       : Unsigned_64;
               Tag      : MessageTag;
            begin
               for Attempt in 1 .. 16 loop
                  pragma Unreferenced (Attempt);
                  if not Random_Fill (K_E) then
                     Zeroize_String (PIN_Copy); Refuse (S_P.Storage_Failed); return;
                  end if;
                  K_E (0) := K_E (0) and 16#7F#; --  Strictly < n_P256
                  Non_Zero := (for some B of K_E => B /= 0);
                  exit when Non_Zero;
               end loop;
               if not Non_Zero then
                  Secrets_Vault.Zeroize (K_E);
                  Zeroize_String (PIN_Copy);
                  Refuse (S_P.Storage_Failed); return;
               end if;
               SPARKTLSCrypto.P256.Point.P256_Mulgen (Jac, K_E, 32);
               SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
               SPARKTLSCrypto.P256.Point.P256_Encode (Q_E, Jac);
               --  SEC-029.4: Ephemeral scalar k_e is destroyed IMMEDIATELY; never persisted!
               Secrets_Vault.Zeroize (K_E);

               CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               declare
                  Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
               begin
                  Wire := (others => <>);
                  Wire.PIN_Len         := Unsigned_16 (PIN_Len);
                  Wire.Alg_Code        := 16#11#;
                  Wire.Peer_Len        := 65;
                  Wire.Allow_Provision := 1;
                  Wire.PIN (1 .. Natural (PIN_Len)) := PIN_Copy (1 .. Natural (PIN_Len));
                  for I in 0 .. 64 loop
                     Wire.Peer_Pub (I) := Unsigned_8 (Q_E (N32 (I)));
                  end loop;
               end;
               Zeroize_String (PIN_Copy);
               Msg.tag := (label => HWP.Op_PIV_ECDH_Derive, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               DL  := CuBit.Deadlines.Kernel_Word
                 (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 15_000));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
               if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                 and then Msg.words (0) = HWP.Unlock_Granted
                 and then Msg.words (1) = 32
               then
                  declare
                     Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
                  begin
                     for I in 0 .. 31 loop
                        IKM (N32 (I)) := Byte (Wire.Shared_Out (I));
                     end loop;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  New_Meta.PIV_Active   := True;
                  New_Meta.PIV_Alg_Code := 16#11#;
                  New_Meta.PIV_Peer_Len := 65;
                  New_Meta.PIV_Peer_Pub := [others => 0];
                  for I in 0 .. 64 loop
                     New_Meta.PIV_Peer_Pub (I) := Unsigned_8 (Q_E (N32 (I)));
                  end loop;
               else
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  Refuse (S_P.Auth_Failed); return;
               end if;
            end;
            Slot_Kind := Secrets_Vault.Slot_Hardware_Key;

         when others => --  S_P.HW_Factor_TPM2_Seal
            Zeroize_String (PIN_Copy);
            if not TPM_Available or else not CuBit.Handles.Valid (TPM_Endpoint) then
               Refuse (S_P.Storage_Failed); return;
            elsif Flags_W /= 0 then
               Refuse (S_P.Malformed_Request); return;
            end if;
            declare
               Use_PCR : constant Boolean := True;
               Msg     : Message := NULL_MESSAGE;
               DL      : Unsigned_64;
               Tag     : MessageTag;
               PrL, PuL : Natural := 0;
            begin
               if not Random_Fill (IKM) then
                  Refuse (S_P.Storage_Failed); return;
               end if;
               CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               declare
                  Page : array (0 .. 4_095) of Unsigned_8 with Import, Address => HW_Loan.Base;
               begin
                  for I in 0 .. 31 loop
                     Page (I) := Unsigned_8 (IKM (N32 (I)));
                  end loop;
               end;
               Msg.tag   := (label => TP.Op_Seal_Secret, length => 1,
                             protocol => 0, ipc => <>, reserved => 0);
               Msg.words := [0 => (if Use_PCR then 1 else 0), others => 0];
               DL  := CuBit.Deadlines.Kernel_Word
                 (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 5_000));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (TPM_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
               if Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_OK
                 and then Msg.words (0) in 1 .. TP.Max_Sealed_Blob_Bytes
                 and then Msg.words (1) in 1 .. TP.Max_Sealed_Blob_Bytes
                 and then 4 + Msg.words (0) + Msg.words (1) <= 4_096
               then
                  PrL := Natural (Msg.words (0));
                  PuL := Natural (Msg.words (1));
                  declare
                     Page : array (0 .. 4_095) of Unsigned_8 with Import, Address => HW_Loan.Base;
                  begin
                     New_Meta.TPM_Active    := True;
                     New_Meta.TPM_Use_PCR11 := Use_PCR;
                     New_Meta.TPM_Priv_Len  := PrL;
                     New_Meta.TPM_Pub_Len   := PuL;
                     New_Meta.TPM_Priv      := [others => 0];
                     New_Meta.TPM_Pub       := [others => 0];
                     for I in 0 .. PrL - 1 loop
                        New_Meta.TPM_Priv (I) := Page (4 + I);
                     end loop;
                     for I in 0 .. PuL - 1 loop
                        New_Meta.TPM_Pub (I) := Page (4 + PrL + I);
                     end loop;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               else
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  Secrets_Vault.Zeroize (IKM);
                  Refuse (S_P.Storage_Failed); return;
               end if;
            end;
            Slot_Kind := Secrets_Vault.Slot_TPM_Boot;
      end case;

      Wrap_Slot_From_Material
        (IKM, State.Master_Key, State.Domain_Word, State.Tier,
         Secrets_Vault.HKDF_SHA384, Slot_Kind, New_Slot, Why, Wrap_OK);
      Secrets_Vault.Zeroize (IKM);
      if not Wrap_OK then
         Refuse (Why); return;
      end if;

      declare
         Old_Meta : constant HW_Binding_Meta := State.HW_Meta;
      begin
         State.Slots (Free_Idx) := New_Slot;
         State.HW_Meta          := New_Meta;
         if not Save_HW_Meta (State)
           or else not Persist_Vault (Table, State, Sync_Backup_To_New => True)
         then
            Secrets_Vault.Clear_Slot (State.Slots (Free_Idx));
            State.HW_Meta := Old_Meta;
            Refuse (S_P.Storage_Failed); return;
         end if;
      end;
      CuBit.Log.Info
        ("secrets: AUDIT enrolled hardware factor=" & Image (Factor) &
         " for domain " & Hex_64 (State.Domain_Word) & " tier=" & Tier_Tag (State.Tier));
      Send_Current (S_P.Reply_OK, 2, State.Generation, Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)));
   end Handle_Enroll_HW_Factor;

   --  SEC-029.4: Direct hardware factor vault unlock (FIDO2 hmac-secret / PIV
   --  Slot 9D ECDH / TPM2 Unseal) with strict TPM NV anti-rollback enforcement.
   procedure Handle_Unlock_HW_Factor
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Admin_Auth : constant Boolean :=
        Caller_Is_Vault_Admin (From, Request, Is_Domain_Vault, State);
      Caller     : constant Secrets_Vault.Caller_Claims :=
        Secrets_Vault.Effective_Unlock_Claims
          (Make_Caller_Claims (Is_Domain_Vault, Meta),
           Admin_Authorized => Admin_Auth,
           Presented_Auth   => Unlock_Presented_Auth (Request));
      Factor   : constant Unsigned_64 := Request.words (1);
      PIN_Len  : constant Unsigned_64 := Request.words (2);
      Now_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      PIN_Copy : String (1 .. HWP.Max_FIDO2_PIN_Len) := [others => ' '];
      IKM      : Byte_Seq (0 .. 31) := [others => 0];
      Req_Kind : Secrets_Vault.Slot_Kind := Secrets_Vault.Slot_Hardware_Key;
   begin
      if not Secrets_Vault.Claims_Satisfied (Caller) then
         Refuse (S_P.Not_Granted); return;
      elsif Secrets_Vault.Is_Rate_Limited (State.Throttle, Now_Ms) then
         Refuse (S_P.Rate_Limited); return;
      elsif not FS_Available or else not RBG_Ready or else not HW_Loan_Ready then
         Refuse (S_P.Storage_Failed); return;
      elsif Factor not in S_P.HW_Factor_FIDO2_HMAC .. S_P.HW_Factor_TPM2_Seal
        or else PIN_Len > HWP.Max_FIDO2_PIN_Len
      then
         Refuse (S_P.Malformed_Request); return;
      end if;

      Load_HW_Meta (State);

      if PIN_Len > 0 then
         declare
            Loan     : CuBit.Handles.Memory_Objects.Memory;
            Addr     : System.Address;
            Acquired : Boolean;
         begin
            Map_Client_Loan (From, PIN_Len, Loan, Addr, Acquired);
            if not Acquired then return; end if;
            declare
               Raw_PIN : String (1 .. Natural (PIN_Len)) with Import, Address => Addr;
            begin
               PIN_Copy (1 .. Natural (PIN_Len)) := Raw_PIN;
               Zeroize_String (Raw_PIN);
            end;
            CuBit.Memory_Loans.Close_Mapped (Loan);
         end;
      end if;

      --  Fresh hardware-key vault creation (Create Vault wizard -> Security Key):
      --  Only permitted when Admin_Auth holds, neither .cbvt nor .cbvt.bak
      --  exists on disk, AND TPM NV anti-rollback floor = 0.
      if Admin_Auth
        and then Factor in S_P.HW_Factor_FIDO2_HMAC | S_P.HW_Factor_PIV_ECDH
        and then not State.Persistence_Enabled
      then
         declare
            NV_Floor    : constant Unsigned_64 := TPM_NV_Read_Floor (State.Tier, State.Domain_Word);
            Main_Found, Bak_Found, R1, R2 : Boolean := False;
            Dummy_Len   : N32 := 0;
            Any_Exist   : Boolean := False;
         begin
            Read_Vault_File
              (CBVT_Path ("tier", State.Tier, State.Domain_Word, Backup => False),
               Blob_Scratch.all, Dummy_Len, Main_Found, R1);
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            Read_Vault_File
              (CBVT_Path ("tier", State.Tier, State.Domain_Word, Backup => True),
               Blob_Scratch.all, Dummy_Len, Bak_Found, R2);
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            Any_Exist := Main_Found or else Bak_Found or else not R1 or else not R2;

            if not Any_Exist then
               if not Secrets_Vault.Allow_Fresh_Vault_Creation (False, NV_Floor) then
                  Zeroize_String (PIN_Copy);
                  State.Persistence_Enabled := True;
                  State.Locked              := True;
                  State.Missing_Blob_Tamper := True;
                  Refuse (S_P.Auth_Failed); return;
               end if;
               if not HWKey_Available or else not CuBit.Handles.Valid (HWKey_Endpoint) then
                  Zeroize_String (PIN_Copy);
                  Refuse (S_P.Storage_Failed); return;
               end if;

               declare
                  New_Meta : HW_Binding_Meta := SWC.Empty_HW_Meta;
                  MK       : Secrets_Vault.Vault_Key := [others => 0];
                  Slot1    : Secrets_Vault.Wrapped_Slot;
                  Wrap_OK  : Boolean := False;
                  Why      : S_P.Refusal := S_P.Storage_Failed;
               begin
                  if Factor = S_P.HW_Factor_FIDO2_HMAC then
                     if PIN_Len = 0 then
                        Zeroize_String (PIN_Copy); Refuse (S_P.Malformed_Request); return;
                     end if;
                     declare
                        Salt_B : Byte_Seq (0 .. 31) := [others => 0];
                        Msg    : Message := NULL_MESSAGE;
                        DL     : Unsigned_64;
                        Tag    : MessageTag;
                     begin
                        if not Random_Fill (Salt_B) then
                           Zeroize_String (PIN_Copy); Refuse (S_P.Storage_Failed); return;
                        end if;
                        CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                        declare
                           Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
                        begin
                           Wire := (others => <>);
                           Wire.PIN_Len := Unsigned_16 (PIN_Len);
                           Wire.PIN (1 .. Natural (PIN_Len)) := PIN_Copy (1 .. Natural (PIN_Len));
                           for I in 0 .. 31 loop
                              Wire.Salt (I) := Unsigned_8 (Salt_B (N32 (I)));
                           end loop;
                        end;
                        Zeroize_String (PIN_Copy);
                        Secrets_Vault.Zeroize (Salt_B);
                        Msg.tag := (label => HWP.Op_FIDO2_Make_Vault_Cred, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                        DL  := CuBit.Deadlines.Kernel_Word
                          (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 30_000));
                        Tag := CuBit.Memory_Loans.Call_Lending
                          (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
                        if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                          and then Msg.words (0) = HWP.FIDO2_OK
                          and then Msg.words (1) in 1 .. HWP.Max_FIDO2_Cred_ID
                        then
                           declare
                              Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
                           begin
                              New_Meta.FIDO2_Active   := True;
                              New_Meta.FIDO2_Cred_Len := Natural (Msg.words (1));
                              New_Meta.FIDO2_Cred_ID  := Wire.Cred_ID;
                              New_Meta.FIDO2_Salt     := Wire.Salt;
                              for I in 0 .. 31 loop
                                 IKM (N32 (I)) := Byte (Wire.HMAC_Out (I));
                              end loop;
                           end;
                           CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                        else
                           CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                           Refuse (S_P.Auth_Failed); return;
                        end if;
                     end;
                  else --  S_P.HW_Factor_PIV_ECDH
                     if PIN_Len not in 6 .. 8 then
                        Zeroize_String (PIN_Copy); Refuse (S_P.Malformed_Request); return;
                     end if;
                     declare
                        K_E      : Byte_Seq (0 .. 31) := [others => 0];
                        Q_E      : Byte_Seq (0 .. 64) := [others => 0];
                        Jac      : SPARKTLSCrypto.P256.Point.P256_Jacobian;
                        Non_Zero : Boolean := False;
                        Msg      : Message := NULL_MESSAGE;
                        DL       : Unsigned_64;
                        Tag      : MessageTag;
                     begin
                        for Attempt in 1 .. 16 loop
                           pragma Unreferenced (Attempt);
                           if not Random_Fill (K_E) then
                              Zeroize_String (PIN_Copy); Refuse (S_P.Storage_Failed); return;
                           end if;
                           K_E (0) := K_E (0) and 16#7F#;
                           Non_Zero := (for some B of K_E => B /= 0);
                           exit when Non_Zero;
                        end loop;
                        if not Non_Zero then
                           Secrets_Vault.Zeroize (K_E);
                           Zeroize_String (PIN_Copy);
                           Refuse (S_P.Storage_Failed); return;
                        end if;
                        SPARKTLSCrypto.P256.Point.P256_Mulgen (Jac, K_E, 32);
                        SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
                        SPARKTLSCrypto.P256.Point.P256_Encode (Q_E, Jac);
                        Secrets_Vault.Zeroize (K_E);

                        CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                        declare
                           Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
                        begin
                           Wire := (others => <>);
                           Wire.PIN_Len         := Unsigned_16 (PIN_Len);
                           Wire.Alg_Code        := 16#11#;
                           Wire.Peer_Len        := 65;
                           Wire.Allow_Provision := 1;
                           Wire.PIN (1 .. Natural (PIN_Len)) := PIN_Copy (1 .. Natural (PIN_Len));
                           for I in 0 .. 64 loop
                              Wire.Peer_Pub (I) := Unsigned_8 (Q_E (N32 (I)));
                           end loop;
                        end;
                        Zeroize_String (PIN_Copy);
                        Msg.tag := (label => HWP.Op_PIV_ECDH_Derive, length => 0,
                                    protocol => 0, ipc => <>, reserved => 0);
                        DL  := CuBit.Deadlines.Kernel_Word
                          (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 15_000));
                        Tag := CuBit.Memory_Loans.Call_Lending
                          (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
                        if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                          and then Msg.words (0) = HWP.Unlock_Granted
                          and then Msg.words (1) = 32
                        then
                           declare
                              Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
                           begin
                              for I in 0 .. 31 loop
                                 IKM (N32 (I)) := Byte (Wire.Shared_Out (I));
                              end loop;
                           end;
                           CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                           New_Meta.PIV_Active   := True;
                           New_Meta.PIV_Alg_Code := 16#11#;
                           New_Meta.PIV_Peer_Len := 65;
                           New_Meta.PIV_Peer_Pub := [others => 0];
                           for I in 0 .. 64 loop
                              New_Meta.PIV_Peer_Pub (I) := Unsigned_8 (Q_E (N32 (I)));
                           end loop;
                        else
                           CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                           Refuse (S_P.Auth_Failed); return;
                        end if;
                     end;
                  end if;

                  if not Random_Fill (MK) then
                     Secrets_Vault.Zeroize (IKM); Refuse (S_P.Storage_Failed); return;
                  end if;
                  Wrap_Slot_From_Material
                    (IKM, MK, State.Domain_Word, State.Tier,
                     Secrets_Vault.HKDF_SHA384, Secrets_Vault.Slot_Hardware_Key,
                     Slot1, Why, Wrap_OK);
                  Secrets_Vault.Zeroize (IKM);
                  if not Wrap_OK then
                     Secrets_Vault.Zeroize (MK); Refuse (Why); return;
                  end if;

                  Secrets_Vault.Clear_Slots (State.Slots);
                  State.Slots (1)             := Slot1;
                  State.HW_Meta               := New_Meta;
                  State.Persistence_Enabled   := True;
                  State.Locked                := False;
                  State.Missing_Blob_Tamper   := False;
                  State.Require_Hardware_Only := False;
                  State.Generation            := 0;
                  State.Master_Key            := MK;
                  Secrets_Vault.Zeroize (MK);
                  if not Save_HW_Meta (State)
                    or else not Persist_Vault (Table, State, Sync_Backup_To_New => True)
                  then
                     Wipe_Seal_Key (State);
                     State.Persistence_Enabled := False;
                     State.HW_Meta := SWC.Empty_HW_Meta;
                     Refuse (S_P.Storage_Failed); return;
                  end if;
                  Secrets_Vault.Record_Unlock_Success (State.Throttle);
                  if Is_Domain_Vault then
                     Elevate_Domain_Auth (Request.senderDomain, DCA.Auth_Hardware_Key);
                  end if;
                  CuBit.Log.Info
                    ("secrets: AUDIT created vault via hardware factor=" & Image (Factor) &
                     " domain=" & Hex_64 (State.Domain_Word) & " tier=" & Tier_Tag (State.Tier));
                  Send_Current
                    (S_P.Reply_OK, 2, State.Generation,
                     Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)));
                  return;
               end;
            end if;
         end;
      end if;

      case Factor is
         when S_P.HW_Factor_FIDO2_HMAC =>
            if not HWKey_Available or else not State.HW_Meta.FIDO2_Active
              or else State.HW_Meta.FIDO2_Cred_Len not in 1 .. HWP.Max_FIDO2_Cred_ID
              or else PIN_Len = 0
            then
               Zeroize_String (PIN_Copy); Refuse (S_P.Auth_Failed); return;
            end if;
            declare
               Msg : Message := NULL_MESSAGE;
               DL  : Unsigned_64;
               Tag : MessageTag;
            begin
               CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               declare
                  Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
               begin
                  Wire := (others => <>);
                  Wire.PIN_Len     := Unsigned_16 (PIN_Len);
                  Wire.Cred_ID_Len := Unsigned_16 (State.HW_Meta.FIDO2_Cred_Len);
                  Wire.PIN (1 .. Natural (PIN_Len)) := PIN_Copy (1 .. Natural (PIN_Len));
                  Wire.Salt        := State.HW_Meta.FIDO2_Salt;
                  Wire.Cred_ID     := State.HW_Meta.FIDO2_Cred_ID;
               end;
               Zeroize_String (PIN_Copy);
               Msg.tag := (label => HWP.Op_FIDO2_HMAC_Secret, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               DL  := CuBit.Deadlines.Kernel_Word
                 (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 30_000));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
               if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                 and then Msg.words (0) = HWP.FIDO2_OK
               then
                  declare
                     Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
                  begin
                     for I in 0 .. 31 loop
                        IKM (N32 (I)) := Byte (Wire.HMAC_Out (I));
                     end loop;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               else
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
                  Refuse (S_P.Auth_Failed); return;
               end if;
            end;
            Req_Kind := Secrets_Vault.Slot_Hardware_Key;

         when S_P.HW_Factor_PIV_ECDH =>
            if not HWKey_Available or else not State.HW_Meta.PIV_Active
              or else State.HW_Meta.PIV_Peer_Len not in 65 | 97
              or else PIN_Len not in 6 .. 8
            then
               Zeroize_String (PIN_Copy); Refuse (S_P.Auth_Failed); return;
            end if;
            declare
               Msg : Message := NULL_MESSAGE;
               DL  : Unsigned_64;
               Tag : MessageTag;
            begin
               CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               declare
                  Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
               begin
                  Wire := (others => <>);
                  Wire.PIN_Len  := Unsigned_16 (PIN_Len);
                  Wire.Alg_Code := State.HW_Meta.PIV_Alg_Code;
                  Wire.Peer_Len := Unsigned_8 (State.HW_Meta.PIV_Peer_Len);
                  Wire.PIN (1 .. Natural (PIN_Len)) := PIN_Copy (1 .. Natural (PIN_Len));
                  Wire.Peer_Pub := State.HW_Meta.PIV_Peer_Pub;
               end;
               Zeroize_String (PIN_Copy);
               Msg.tag := (label => HWP.Op_PIV_ECDH_Derive, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               DL  := CuBit.Deadlines.Kernel_Word
                 (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 15_000));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
               if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                 and then Msg.words (0) = HWP.Unlock_Granted
                 and then Msg.words (1) = 32
               then
                  declare
                     Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
                  begin
                     for I in 0 .. 31 loop
                        IKM (N32 (I)) := Byte (Wire.Shared_Out (I));
                     end loop;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               else
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
                  Refuse (S_P.Auth_Failed); return;
               end if;
            end;
            Req_Kind := Secrets_Vault.Slot_Hardware_Key;

         when others => --  S_P.HW_Factor_TPM2_Seal
            Zeroize_String (PIN_Copy);
            if not TPM_Available or else not State.HW_Meta.TPM_Active
              or else State.HW_Meta.TPM_Priv_Len not in 1 .. TP.Max_Sealed_Blob_Bytes
              or else State.HW_Meta.TPM_Pub_Len not in 1 .. TP.Max_Sealed_Blob_Bytes
            then
               Refuse (S_P.Auth_Failed); return;
            end if;
            declare
               Msg : Message := NULL_MESSAGE;
               DL  : Unsigned_64;
               Tag : MessageTag;
               PrL : constant Natural := State.HW_Meta.TPM_Priv_Len;
               PuL : constant Natural := State.HW_Meta.TPM_Pub_Len;
            begin
               CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               declare
                  Page : array (0 .. 4_095) of Unsigned_8 with Import, Address => HW_Loan.Base;
               begin
                  for I in 0 .. PrL - 1 loop
                     Page (I) := State.HW_Meta.TPM_Priv (I);
                  end loop;
                  for I in 0 .. PuL - 1 loop
                     Page (PrL + I) := State.HW_Meta.TPM_Pub (I);
                  end loop;
               end;
               Msg.tag   := (label => TP.Op_Unseal_Secret, length => 3,
                             protocol => 0, ipc => <>, reserved => 0);
               Msg.words := [Unsigned_64 (PrL), Unsigned_64 (PuL),
                             (if State.HW_Meta.TPM_Use_PCR11 then 1 else 0), 0];
               DL  := CuBit.Deadlines.Kernel_Word
                 (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 5_000));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (TPM_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
               if Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_OK
                 and then Msg.words (0) = 32
               then
                  declare
                     Page : array (0 .. 4_095) of Unsigned_8 with Import, Address => HW_Loan.Base;
                  begin
                     for I in 0 .. 31 loop
                        IKM (N32 (I)) := Byte (Page (I));
                     end loop;
                  end;
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
               else
                  CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
                  Refuse (S_P.Auth_Failed); return;
               end if;
            end;
            Req_Kind := Secrets_Vault.Slot_TPM_Boot;
      end case;

      --  Unseal persisted CBVT v2 enforcing TPM NV anti-rollback floor.
      declare
         NV_Floor      : constant Unsigned_64 := TPM_NV_Read_Floor (State.Tier, State.Domain_Word);
         Min_Gen       : constant Unsigned_64 := Unsigned_64'Max (State.Generation, NV_Floor);
         Blob_Len      : N32 := 0;
         File_Found, Read_OK, Unwrapped : Boolean := False;
         Hdr           : Secrets_Vault.Envelope_Header;
         V_St          : Secrets_Vault.Seal_Status := Secrets_Vault.Authentication_Failed;
         KEK, MK       : Secrets_Vault.Vault_Key := [others => 0];
         KEK_OK        : Boolean := False;
         Plain_Len     : N32 := 0;
      begin
         Read_Vault_File
           (CBVT_Path ("tier", State.Tier, State.Domain_Word, Backup => False),
            Blob_Scratch.all, Blob_Len, File_Found, Read_OK);
         if not Read_OK or else not File_Found then
            Secrets_Vault.Zeroize (IKM);
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            if not File_Found and then NV_Floor > 0 then
               State.Persistence_Enabled := True;
               State.Locked              := True;
               State.Missing_Blob_Tamper := True;
               Refuse (S_P.Auth_Failed); return;
            end if;
            Refuse (S_P.Storage_Failed); return;
         end if;
         Secrets_Vault.Inspect_Header_V2 (Blob_Scratch.all (0 .. Blob_Len - 1), Hdr, V_St);
         if V_St = Secrets_Vault.OK and then Hdr.Domain_Word = State.Domain_Word
           and then Hdr.Tier = State.Tier
           and then Hdr.Kind = Secrets_Vault.Payload_Vault_Table
           and then Hdr.Generation >= Min_Gen
         then
            for S in 1 .. Hdr.Slot_Total loop
               declare
                  Slot_Permit : Secrets_Vault.Vault_Manage_Permit;
               begin
                  Secrets_Vault.Request_Unlock_Slot_Permit
                    (Caller, Hdr.Require_Hardware_Only, Hdr.Slots (S).Kind, Slot_Permit);
                  if Hdr.Slots (S).Active and then Secrets_Vault.Is_Granted (Slot_Permit)
                    and then Hdr.Slots (S).Kind = Req_Kind
                  then
                     Derive_Slot_KEK
                       (Hdr.Slots (S).Algo, IKM, Hdr.Slots (S).Salt, Hdr.Slots (S).Iterations,
                        State.Domain_Word, State.Tier, KEK, KEK_OK);
                     if KEK_OK then
                        Secrets_Vault.Unwrap_Master_Key
                          (Hdr.Slots (S), KEK, State.Domain_Word, State.Tier, MK, V_St);
                        Secrets_Vault.Zeroize (KEK);
                        if V_St = Secrets_Vault.OK then
                           Unwrapped := True; exit;
                        end if;
                     end if;
                  end if;
               end;
            end loop;
         end if;
         Secrets_Vault.Zeroize (IKM);
         if not Unwrapped then
            Secrets_Vault.Zeroize (MK);
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
            Refuse (S_P.Auth_Failed); return;
         end if;
         Secrets_Vault.Unseal_V2
           (Blob_Scratch.all (0 .. Blob_Len - 1), State.Domain_Word, State.Tier,
            Min_Gen, MK, Plain_Scratch.all, Plain_Len, Hdr, V_St,
            Expected_Kind => Secrets_Vault.Payload_Vault_Table);
         Secrets_Vault.Zeroize (Blob_Scratch.all);
         if V_St /= Secrets_Vault.OK or else not Deserialize_Table (Plain_Scratch.all, Plain_Len, Table, State) then
            Secrets_Vault.Zeroize (MK);
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
            Refuse (S_P.Auth_Failed); return;
         end if;
         Secrets_Vault.Zeroize (Plain_Scratch.all);
         Secrets_Vault.Record_Unlock_Success (State.Throttle);
         State.Persistence_Enabled   := True;
         State.Locked                := False;
         State.Missing_Blob_Tamper   := False;
         State.Require_Hardware_Only := Hdr.Require_Hardware_Only;
         State.Generation            := Unsigned_64'Max (Min_Gen, Hdr.Generation);
         State.Slots                 := Hdr.Slots;
         State.Master_Key            := MK;
         Secrets_Vault.Zeroize (MK);
         if State.Tier /= Secrets_Vault.Tier_Vault then Load_Builder_If_Present (State); end if;
         if Is_Domain_Vault and then Admin_Auth
           and then Factor in S_P.HW_Factor_FIDO2_HMAC | S_P.HW_Factor_PIV_ECDH
         then
            Elevate_Domain_Auth (Request.senderDomain, DCA.Auth_Hardware_Key);
         end if;
         CuBit.Log.Info
           ("secrets: AUDIT unlocked via hardware factor=" & Image (Factor) &
            " for domain " & Hex_64 (State.Domain_Word) & " tier=" & Tier_Tag (State.Tier));
         Send_Current (S_P.Reply_OK, 2, State.Generation, Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)));
      end;
   end Handle_Unlock_HW_Factor;

   procedure Handle_Enroll_Slot
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Key_Len  : Unsigned_64;
      Req_Algo : Secrets_Vault.KDF_Algorithm;
      Req_Kind : Secrets_Vault.Slot_Kind;
      Args_OK  : Boolean;
      Free_Idx : Natural := 0;
      Address  : System.Address;
      Loan     : CuBit.Handles.Memory_Objects.Memory;
      Acquired : Boolean;
   begin
      if not Secrets_Vault.Claims_Satisfied (Make_Caller_Claims (Is_Domain_Vault, Meta)) then Refuse (S_P.Not_Granted); return;
      elsif not State.Persistence_Enabled or else State.Locked or else not RBG_Ready then Refuse (S_P.Vault_Locked); return;
      end if;
      Validate_Slot_Request (Request, Req_Algo, Req_Kind, Key_Len, Args_OK);
      if not Args_OK then Refuse (S_P.Malformed_Request); return; end if;
      for S in Secrets_Vault.Slot_Index loop
         if not State.Slots (S).Active then Free_Idx := S; exit; end if;
      end loop;
      if Free_Idx = 0 then Refuse (S_P.Slot_Full); return; end if;
      Map_Client_Loan (From, Key_Len, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Raw_Loan : Byte_Seq (0 .. N32 (Key_Len) - 1) with Import, Address => Address;
         Material : Byte_Seq (0 .. N32 (Key_Len) - 1) := Raw_Loan;
         New_Slot : Secrets_Vault.Wrapped_Slot;
         Wrap_OK  : Boolean;
         Why      : S_P.Refusal;
      begin
         --  SEC-029.5 TOCTOU defense: single copy out of client loan + immediate scrub.
         Secrets_Vault.Zeroize (Raw_Loan);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Wrap_Slot_From_Material
           (Material, State.Master_Key, State.Domain_Word, State.Tier, Req_Algo, Req_Kind, New_Slot, Why, Wrap_OK);
         Secrets_Vault.Zeroize (Material);
         if not Wrap_OK then
            Refuse (Why); return;
         end if;
         State.Slots (Free_Idx) := New_Slot;
         if not Persist_Vault (Table, State, Sync_Backup_To_New => True) then
            Secrets_Vault.Clear_Slot (State.Slots (Free_Idx));
            Refuse (S_P.Storage_Failed); return;
         end if;
         Send_Current (S_P.Reply_OK, 2, State.Generation, Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)));
      end;
   end Handle_Enroll_Slot;

   procedure Handle_List_Metadata
     (From            : Process_ID;
      Request         : Message;
      Table           : Secret_Array;
      State           : Seal_State;
      Is_Domain_Vault : Boolean)
   is
      Address     : System.Address;
      Loan        : CuBit.Handles.Memory_Objects.Memory;
      Acquired    : Boolean;
      Proc_Found  : Boolean := False;
      Proc        : SIP.Process_Entry;
      Is_Admin_Op : Boolean := False;
   begin
      if State.Locked then Refuse (S_P.Vault_Locked); return; end if;
      SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
      if not Proc_Found
        or else not (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                     else Proc.Domain_Word = DI.To_Word (DI.System_Domain))
      then
         Refuse (S_P.Not_Granted); return;
      end if;
      Is_Admin_Op :=
        Request.authorityTag = S_P.Secrets_Admin_Tag
        and then SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin);
      Map_Client_Loan (From, 4_096, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Page  : Byte_Seq (0 .. 4_095) with Import, Address => Address;
         Count : Unsigned_16 := 0;
         Pos   : N32 := 4;
      begin
         Page := [others => 0];
         Page (0) := Byte (S_P.Metadata_V2_Magic_Lo);
         Page (1) := Byte (S_P.Metadata_V2_Magic_Hi);
         for I in Secret_Index loop
            if Table (I).Used and then Table (I).Stored
              and then (Is_Admin_Op
                        or else SIP.Identities_Equal (Table (I).Holder_ID, Proc.Pkg_ID))
            then
               declare
                  NL    : constant N32 := N32 (Table (I).Name_Length);
                  HL    : constant N32 := N32 (Table (I).Holder_ID.Len);
                  TCnt  : constant Natural := Table (I).Target_Count;
                  Need  : N32 := 4 + NL + HL;
               begin
                  for T in 1 .. TCnt loop
                     Need := Need + 7 + N32 (Table (I).Targets (T).Peer_Len);
                  end loop;
                  exit when Pos + Need > 4_096;
                  Page (Pos)     := Byte (NL);
                  Page (Pos + 1) := Byte (HL);
                  Page (Pos + 2) := (if Table (I).Use_Revoked then 1 else 0);
                  Page (Pos + 3) := Byte (TCnt);
                  Pos := Pos + 4;
                  for K in 1 .. Table (I).Name_Length loop
                     Page (Pos) := Byte (Character'Pos (Table (I).Name (K))); Pos := Pos + 1;
                  end loop;
                  for K in 1 .. Table (I).Holder_ID.Len loop
                     Page (Pos) := Byte (Character'Pos (Table (I).Holder_ID.Data (K))); Pos := Pos + 1;
                  end loop;
                  for T in 1 .. TCnt loop
                     declare
                        Tgt : SIP.Egress_Target renames Table (I).Targets (T);
                     begin
                        Page (Pos)     := Byte (Tgt.Transport_Role and 16#FF#);
                        Page (Pos + 1) := Byte (Shift_Right (Tgt.Transport_Role, 8) and 16#FF#);
                        Page (Pos + 2) := Byte (Shift_Right (Tgt.Transport_Role, 16) and 16#FF#);
                        Page (Pos + 3) := Byte (Shift_Right (Tgt.Transport_Role, 24) and 16#FF#);
                        Put_U16_LE (Page, Pos + 4, Tgt.Port);
                        Page (Pos + 6) := Byte (Tgt.Peer_Len);
                        Pos := Pos + 7;
                        for J in 1 .. Tgt.Peer_Len loop
                           Page (Pos) := Byte (Character'Pos (Tgt.Peer (J))); Pos := Pos + 1;
                        end loop;
                     end;
                  end loop;
                  Count := Count + 1;
               end;
            end if;
         end loop;
         Put_U16_LE (Page, 2, Count);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Send_Current (S_P.Reply_OK, 2, Unsigned_64 (Count), Unsigned_64 (Pos));
      end;
   end Handle_List_Metadata;

   --  SEC-029.3: Server-side 30 s step-up re-authentication against an active
   --  KEK slot (gates Reveal_Once, Export_Backup, and Import_Backup).
   procedure Handle_Step_Up_Authenticate
     (From            : Process_ID;
      Request         : Message;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Caller   : constant Secrets_Vault.Caller_Claims := Make_Caller_Claims (Is_Domain_Vault, Meta);
      Slot_Req : constant Unsigned_64 := Request.words (1);
      Key_Len  : Unsigned_64;
      Req_Algo : Secrets_Vault.KDF_Algorithm;
      Req_Kind : Secrets_Vault.Slot_Kind;
      Args_OK  : Boolean;
      Now_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Proc_Found : Boolean := False;
      Proc     : SIP.Process_Entry;
      Address  : System.Address;
      Loan     : CuBit.Handles.Memory_Objects.Memory;
      Acquired : Boolean;
   begin
      if State.Locked then Refuse (S_P.Vault_Locked); return; end if;
      if not Secrets_Vault.Claims_Satisfied (Caller) then Refuse (S_P.Not_Granted); return; end if;
      SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
      if Request.authorityTag /= S_P.Secrets_Admin_Tag
        or else not Proc_Found
        or else not (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                     else Proc.Domain_Word = DI.To_Word (DI.System_Domain))
        or else not SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin)
      then
         Refuse (S_P.Not_Granted); return;
      end if;
      if Secrets_Vault.Is_Rate_Limited (State.Throttle, Now_Ms) then
         Refuse (S_P.Rate_Limited); return;
      end if;
      Validate_Slot_Request (Request, Req_Algo, Req_Kind, Key_Len, Args_OK);
      if not Args_OK then Refuse (S_P.Malformed_Request); return; end if;
      Map_Client_Loan (From, Key_Len, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Raw_Loan : Byte_Seq (0 .. N32 (Key_Len) - 1) with Import, Address => Address;
         Material : Byte_Seq (0 .. N32 (Key_Len) - 1) := Raw_Loan;
         HW_IKM   : Byte_Seq (0 .. 31) := [others => 0];
         HW_OK    : Boolean := False;
         KEK      : Secrets_Vault.Vault_Key := [others => 0];
         MK       : Secrets_Vault.Vault_Key := [others => 0];
         KEK_OK   : Boolean := False;
         V_Stat   : Secrets_Vault.Seal_Status := Secrets_Vault.Authentication_Failed;
         Matched  : Boolean := False;
      begin
         Secrets_Vault.Zeroize (Raw_Loan);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         if State.Persistence_Enabled and then Req_Kind = Secrets_Vault.Slot_Hardware_Key then
            if HWKey_Available and then HW_Loan_Ready and then Key_Len in 4 .. 63 then
               declare
                  PIN_Copy : String (1 .. 64) := [others => ' '];
                  Msg      : Message := NULL_MESSAGE;
                  DL       : Unsigned_64;
                  Tag      : MessageTag;
               begin
                  for I in 1 .. Natural (Key_Len) loop
                     PIN_Copy (I) := Character'Val (Natural (Material (N32 (I - 1))));
                  end loop;
                  if State.HW_Meta.PIV_Active
                    and then State.HW_Meta.PIV_Peer_Len in 65 | 97
                    and then Key_Len in 6 .. 8
                  then
                     CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                     declare
                        Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
                     begin
                        Wire := (others => <>);
                        Wire.PIN_Len         := Unsigned_16 (Key_Len);
                        Wire.Alg_Code        := State.HW_Meta.PIV_Alg_Code;
                        Wire.Peer_Len        := Unsigned_8 (State.HW_Meta.PIV_Peer_Len);
                        Wire.Allow_Provision := 0;
                        Wire.PIN (1 .. Natural (Key_Len)) := PIN_Copy (1 .. Natural (Key_Len));
                        Wire.Peer_Pub        := State.HW_Meta.PIV_Peer_Pub;
                     end;
                     Msg.tag := (label => HWP.Op_PIV_ECDH_Derive, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0);
                     DL  := CuBit.Deadlines.Kernel_Word
                       (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 15_000));
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
                     if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                       and then Msg.words (0) = HWP.Unlock_Granted
                       and then Msg.words (1) = 32
                     then
                        declare
                           Wire : HWP.Vault_PIV_ECDH_Wire with Import, Address => HW_Loan.Base;
                        begin
                           for I in 0 .. 31 loop
                              HW_IKM (N32 (I)) := Byte (Wire.Shared_Out (I));
                           end loop;
                        end;
                        HW_OK := True;
                     end if;
                     CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  elsif State.HW_Meta.FIDO2_Active
                    and then State.HW_Meta.FIDO2_Cred_Len in 1 .. HWP.Max_FIDO2_Cred_ID
                  then
                     CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                     declare
                        Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
                     begin
                        Wire := (others => <>);
                        Wire.PIN_Len     := Unsigned_16 (Key_Len);
                        Wire.Cred_ID_Len := Unsigned_16 (State.HW_Meta.FIDO2_Cred_Len);
                        Wire.PIN (1 .. Natural (Key_Len)) := PIN_Copy (1 .. Natural (Key_Len));
                        Wire.Salt        := State.HW_Meta.FIDO2_Salt;
                        Wire.Cred_ID     := State.HW_Meta.FIDO2_Cred_ID;
                     end;
                     Msg.tag := (label => HWP.Op_FIDO2_HMAC_Secret, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0);
                     DL  := CuBit.Deadlines.Kernel_Word
                       (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 30_000));
                     Tag := CuBit.Memory_Loans.Call_Lending
                       (HWKey_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
                     if Ending_Of (Tag) = Call_Answered and then Tag.label = HWP.Reply_OK
                       and then Msg.words (0) = HWP.FIDO2_OK
                     then
                        declare
                           Wire : HWP.Vault_FIDO2_Wire with Import, Address => HW_Loan.Base;
                        begin
                           for I in 0 .. 31 loop
                              HW_IKM (N32 (I)) := Byte (Wire.HMAC_Out (I));
                           end loop;
                        end;
                        HW_OK := True;
                     end if;
                     CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
                  end if;
                  Zeroize_String (PIN_Copy);
               end;
               if HW_OK then
                  for S in Secrets_Vault.Slot_Index loop
                     if State.Slots (S).Active
                       and then State.Slots (S).Kind = Secrets_Vault.Slot_Hardware_Key
                     then
                        Derive_Slot_KEK
                          (State.Slots (S).Algo, HW_IKM, State.Slots (S).Salt,
                           State.Slots (S).Iterations, State.Domain_Word, State.Tier, KEK, KEK_OK);
                        if KEK_OK then
                           Secrets_Vault.Unwrap_Master_Key
                             (State.Slots (S), KEK, State.Domain_Word, State.Tier, MK, V_Stat);
                           Secrets_Vault.Zeroize (KEK);
                           if V_Stat = Secrets_Vault.OK then
                              Matched := True;
                              Secrets_Vault.Zeroize (MK);
                              exit;
                           end if;
                           Secrets_Vault.Zeroize (MK);
                        end if;
                     end if;
                  end loop;
               end if;
            end if;
            Secrets_Vault.Zeroize (HW_IKM);
         elsif State.Persistence_Enabled then
            for S in Secrets_Vault.Slot_Index loop
               if State.Slots (S).Active
                 and then (Slot_Req = S_P.Slot_Kind_Auto or else State.Slots (S).Kind = Req_Kind)
               then
                  Derive_Slot_KEK
                    (State.Slots (S).Algo, Material, State.Slots (S).Salt,
                     State.Slots (S).Iterations, State.Domain_Word, State.Tier, KEK, KEK_OK);
                  if KEK_OK then
                     Secrets_Vault.Unwrap_Master_Key
                       (State.Slots (S), KEK, State.Domain_Word, State.Tier, MK, V_Stat);
                     Secrets_Vault.Zeroize (KEK);
                     if V_Stat = Secrets_Vault.OK then
                        Matched := True;
                        Secrets_Vault.Zeroize (MK);
                        exit;
                     end if;
                     Secrets_Vault.Zeroize (MK);
                  end if;
               end if;
            end loop;
         else
            --  RAM-only session with no persisted slots yet: require >= 8 chars.
            Matched := (Key_Len >= 8);
         end if;
         Secrets_Vault.Zeroize (Material);
         if not Matched then
            Secrets_Vault.Record_Unlock_Failure (State.Throttle, Now_Ms);
            SIP.Clear_Step_Up (Active_Step_Up);
            Refuse (S_P.Auth_Failed);
         else
            Secrets_Vault.Record_Unlock_Success (State.Throttle);
            SIP.Issue_Step_Up
              (Active_Step_Up, To_Word (From), State.Domain_Word, State.Tier, Now_Ms);
            Send_Current (S_P.Reply_OK, 1, SIP.Step_Up_Window_Ms);
         end if;
      end;
   end Handle_Step_Up_Authenticate;

   --  SEC-029.3: Step-up gated single-secret reveal for secrets.app Reveal (15s)
   --  and Sensitive Copy (45s). Requires Secrets_Admin_Tag + Right_Admin + valid
   --  server-side 30 s Step_Up_Grant.
   procedure Handle_Reveal_Once
     (From            : Process_ID;
      Request         : Message;
      Table           : Secret_Array;
      State           : Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Caller     : constant Secrets_Vault.Caller_Claims := Make_Caller_Claims (Is_Domain_Vault, Meta);
      Name_Len   : constant Unsigned_64 := Request.words (2);
      Proc_Found : Boolean := False;
      Proc       : SIP.Process_Entry;
      SU_Perm    : SIP.Step_Up_Permit;
      Address    : System.Address;
      Loan       : CuBit.Handles.Memory_Objects.Memory;
      Acquired   : Boolean;
   begin
      if State.Locked then Refuse (S_P.Vault_Locked); return; end if;
      if Name_Len not in 1 .. S_P.Maximum_Name_Bytes then
         Refuse (S_P.Malformed_Request); return;
      end if;
      SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
      SIP.Request_Step_Up_Permit
        (Caller_Claims_OK => Secrets_Vault.Claims_Satisfied (Caller),
         Locked           => State.Locked,
         Caller_Active    => Proc_Found,
         Domain_Matches   => Proc_Found
                             and then (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                                       else Proc.Domain_Word = DI.To_Word (DI.System_Domain)),
         Is_Admin_Tagged  => Request.authorityTag = S_P.Secrets_Admin_Tag,
         Has_Admin_Scope  => Proc_Found and then SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin),
         Grant_Is_Valid   => SIP.Step_Up_Valid
                               (Active_Step_Up, To_Word (From), State.Domain_Word,
                                State.Tier, CuBit.Monotonic.Milliseconds),
         Permit           => SU_Perm);
      if not SIP.Is_Granted (SU_Perm) then
         Refuse (S_P.Not_Granted); return;
      end if;
      Map_Client_Loan (From, S_P.Maximum_Value_Bytes, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Page      : String (1 .. S_P.Maximum_Value_Bytes) with Import, Address => Address;
         Name_Copy : constant String := Page (1 .. Natural (Name_Len));
         Idx       : Natural;
      begin
         Zeroize_String (Page);
         if not S_P.Valid_Name (Name_Copy) then
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Bad_Name); return;
         end if;
         Idx := Find_In (Table, Name_Copy);
         if Idx = 0 or else not Table (Idx).Stored then
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Not_Stored); return;
         end if;
         declare
            Name_B    : Byte_Seq (0 .. N32 (Name_Len) - 1);
            Plain_Buf : SRS.Secret_Buffer;
            Plain_Len : Natural;
            Sh_Stat   : SRS.Shield_Status;
         begin
            String_To_Bytes (Name_Copy, Name_B);
            SRS.Unseal_Entry
              (Ctx => State.Shield, Domain_Word => State.Domain_Word,
               Tier => State.Tier, Slot_Idx => Idx, Name => Name_B,
               Entry_In => Table (Idx).Shielded,
               Plain => Plain_Buf, Plain_Len => Plain_Len, Status => Sh_Stat);
            if Sh_Stat /= SRS.OK or else Plain_Len not in 1 .. S_P.Maximum_Value_Bytes then
               Secrets_Vault.Zeroize (Plain_Buf);
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Refuse (S_P.Storage_Failed); return;
            end if;
            for K in 1 .. Plain_Len loop
               Page (K) := Character'Val (Plain_Buf (N32 (K - 1)));
            end loop;
            Secrets_Vault.Zeroize (Plain_Buf);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Send_Current (S_P.Reply_OK, 1, Unsigned_64 (Plain_Len));
         end;
      end;
   end Handle_Reveal_Once;

   --  SEC-029.3: Step-up gated encrypted CBVT v2 Backup Export
   --  (Payload_Backup_Archive domain-separated in CBVT header + AAD).
   procedure Handle_Export_Backup
     (From            : Process_ID;
      Request         : Message;
      Table           : Secret_Array;
      State           : Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Caller     : constant Secrets_Vault.Caller_Claims := Make_Caller_Claims (Is_Domain_Vault, Meta);
      Pass_Len   : constant Unsigned_64 := Request.words (1);
      Proc_Found : Boolean := False;
      Proc       : SIP.Process_Entry;
      SU_Perm    : SIP.Step_Up_Permit;
      Address    : System.Address;
      Loan       : CuBit.Handles.Memory_Objects.Memory;
      Acquired   : Boolean;
   begin
      if State.Locked or else not RBG_Ready then Refuse (S_P.Vault_Locked); return; end if;
      if Pass_Len not in 8 .. Unsigned_64 (Secrets_Vault.Maximum_Passphrase_Bytes) then
         Refuse (S_P.Malformed_Request); return;
      end if;
      SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
      SIP.Request_Step_Up_Permit
        (Caller_Claims_OK => Secrets_Vault.Claims_Satisfied (Caller),
         Locked           => State.Locked,
         Caller_Active    => Proc_Found,
         Domain_Matches   => Proc_Found
                             and then (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                                       else Proc.Domain_Word = DI.To_Word (DI.System_Domain)),
         Is_Admin_Tagged  => Request.authorityTag = S_P.Secrets_Admin_Tag,
         Has_Admin_Scope  => Proc_Found and then SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin),
         Grant_Is_Valid   => SIP.Step_Up_Valid
                               (Active_Step_Up, To_Word (From), State.Domain_Word,
                                State.Tier, CuBit.Monotonic.Milliseconds),
         Permit           => SU_Perm);
      if not SIP.Is_Granted (SU_Perm) then
         Refuse (S_P.Not_Granted); return;
      end if;
      Map_Client_Loan (From, Unsigned_64 (S_P.Backup_Loan_Bytes), Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Loan_Bytes : Byte_Seq (0 .. N32 (S_P.Backup_Loan_Bytes) - 1) with Import, Address => Address;
         Pass_Buf   : Byte_Seq (0 .. N32 (Pass_Len) - 1) := Loan_Bytes (0 .. N32 (Pass_Len) - 1);
         Plain_Len  : N32 := 0;
         Blob_Len   : N32 := 0;
         Ser_OK     : Boolean := False;
         Bkp_MK     : Secrets_Vault.Vault_Key := [others => 0];
         Data_Nonce : Secrets_Vault.Nonce_Array := [others => 0];
         Bkp_Slots  : Secrets_Vault.Key_Slot_Array;
         Wrap_OK    : Boolean := False;
         R1, R2     : Boolean := False;
         Why        : S_P.Refusal;
         V_Stat     : Secrets_Vault.Seal_Status;
         Entry_Cnt  : Unsigned_64 := 0;
      begin
         Secrets_Vault.Zeroize (Loan_Bytes (0 .. N32 (Pass_Len) - 1));
         Secrets_Vault.Clear_Slots (Bkp_Slots);
         for I in Secret_Index loop
            if Table (I).Used and then Table (I).Stored then Entry_Cnt := Entry_Cnt + 1; end if;
         end loop;
         Serialize_Table (Table, State, Plain_Scratch.all, Plain_Len, Ser_OK);
         SPARKTLS.RBG.Random (Bkp_MK, R1);
         SPARKTLS.RBG.Random (Data_Nonce, R2);
         if not Ser_OK or else not R1 or else not R2 then
            Secrets_Vault.Zeroize (Pass_Buf);
            Secrets_Vault.Zeroize (Bkp_MK);
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Storage_Failed); return;
         end if;
         Wrap_Slot_From_Material
           (Pass_Buf, Bkp_MK, State.Domain_Word, State.Tier,
            Secrets_Vault.PBKDF2_HMAC_SHA384, Secrets_Vault.Slot_Passphrase,
            Bkp_Slots (1), Why, Wrap_OK);
         Secrets_Vault.Zeroize (Pass_Buf);
         if not Wrap_OK then
            Secrets_Vault.Zeroize (Bkp_MK);
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (Why); return;
         end if;
         Secrets_Vault.Seal_V2
           (Plaintext             => Plain_Scratch.all (0 .. Plain_Len - 1),
            Tier                  => State.Tier,
            Domain_Word           => State.Domain_Word,
            Generation            => 1,
            Require_Hardware_Only => False,
            Slots                 => Bkp_Slots,
            Data_Nonce            => Data_Nonce,
            Master_Key            => Bkp_MK,
            Blob                  => Blob_Scratch.all,
            Blob_Len              => Blob_Len,
            Status                => V_Stat,
            Kind                  => Secrets_Vault.Payload_Backup_Archive);
         Secrets_Vault.Zeroize (Bkp_MK);
         Secrets_Vault.Zeroize (Plain_Scratch.all);
         Secrets_Vault.Clear_Slots (Bkp_Slots);
         if V_Stat /= Secrets_Vault.OK or else Blob_Len > N32 (S_P.Backup_Loan_Bytes) then
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Storage_Failed); return;
         end if;
         Loan_Bytes (0 .. Blob_Len - 1) := Blob_Scratch.all (0 .. Blob_Len - 1);
         Secrets_Vault.Zeroize (Blob_Scratch.all);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Send_Current (S_P.Reply_OK, 2, Unsigned_64 (Blob_Len), Entry_Cnt);
      end;
   end Handle_Export_Backup;

   --  SEC-029.3: Step-up gated encrypted CBVT v2 Backup Import
   --  (strictly expects Payload_Backup_Archive; rejects live vault/builder blobs).
   procedure Handle_Import_Backup
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Caller     : constant Secrets_Vault.Caller_Claims := Make_Caller_Claims (Is_Domain_Vault, Meta);
      Pass_Len   : constant Unsigned_64 := Request.words (1);
      Blob_Len   : constant Unsigned_64 := Request.words (2);
      Proc_Found : Boolean := False;
      Proc       : SIP.Process_Entry;
      SU_Perm    : SIP.Step_Up_Permit;
      Address    : System.Address;
      Loan       : CuBit.Handles.Memory_Objects.Memory;
      Acquired   : Boolean;
   begin
      if State.Locked then Refuse (S_P.Vault_Locked); return; end if;
      if Pass_Len not in 8 .. Unsigned_64 (Secrets_Vault.Maximum_Passphrase_Bytes)
        or else Blob_Len < Unsigned_64 (Secrets_Vault.Minimum_Blob_Bytes)
        or else Blob_Len > Unsigned_64 (Secrets_Vault.Maximum_Blob_Bytes)
        or else Pass_Len + Blob_Len > Unsigned_64 (S_P.Backup_Loan_Bytes)
      then
         Refuse (S_P.Malformed_Request); return;
      end if;
      SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
      SIP.Request_Step_Up_Permit
        (Caller_Claims_OK => Secrets_Vault.Claims_Satisfied (Caller),
         Locked           => State.Locked,
         Caller_Active    => Proc_Found,
         Domain_Matches   => Proc_Found
                             and then (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                                       else Proc.Domain_Word = DI.To_Word (DI.System_Domain)),
         Is_Admin_Tagged  => Request.authorityTag = S_P.Secrets_Admin_Tag,
         Has_Admin_Scope  => Proc_Found and then SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin),
         Grant_Is_Valid   => SIP.Step_Up_Valid
                               (Active_Step_Up, To_Word (From), State.Domain_Word,
                                State.Tier, CuBit.Monotonic.Milliseconds),
         Permit           => SU_Perm);
      if not SIP.Is_Granted (SU_Perm) then
         Refuse (S_P.Not_Granted); return;
      end if;
      Map_Client_Loan (From, Pass_Len + Blob_Len, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Loan_Bytes : Byte_Seq (0 .. N32 (Pass_Len + Blob_Len) - 1) with Import, Address => Address;
         Pass_Buf   : Byte_Seq (0 .. N32 (Pass_Len) - 1) := Loan_Bytes (0 .. N32 (Pass_Len) - 1);
         Plain_Len  : N32 := 0;
         Hdr        : Secrets_Vault.Envelope_Header;
         V_Stat     : Secrets_Vault.Seal_Status;
         KEK        : Secrets_Vault.Vault_Key := [others => 0];
         MK         : Secrets_Vault.Vault_Key := [others => 0];
         KEK_OK     : Boolean := False;
         Unwrapped  : Boolean := False;
         Restored   : Boolean := False;
      begin
         Blob_Scratch.all (0 .. N32 (Blob_Len) - 1) :=
           Loan_Bytes (N32 (Pass_Len) .. N32 (Pass_Len + Blob_Len) - 1);
         Secrets_Vault.Zeroize (Loan_Bytes);
         CuBit.Memory_Loans.Close_Mapped (Loan);

         Secrets_Vault.Inspect_Header_V2 (Blob_Scratch.all (0 .. N32 (Blob_Len) - 1), Hdr, V_Stat);
         if V_Stat /= Secrets_Vault.OK
           or else Hdr.Kind /= Secrets_Vault.Payload_Backup_Archive
           or else Hdr.Tier /= State.Tier
           or else Hdr.Domain_Word /= State.Domain_Word
         then
            Secrets_Vault.Zeroize (Pass_Buf);
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            Refuse (S_P.Auth_Failed); return;
         end if;

         for S in Secrets_Vault.Slot_Index loop
            if Hdr.Slots (S).Active then
               Derive_Slot_KEK
                 (Hdr.Slots (S).Algo, Pass_Buf, Hdr.Slots (S).Salt, Hdr.Slots (S).Iterations,
                  State.Domain_Word, State.Tier, KEK, KEK_OK);
               if KEK_OK then
                  Secrets_Vault.Unwrap_Master_Key
                    (Hdr.Slots (S), KEK, State.Domain_Word, State.Tier, MK, V_Stat);
                  Secrets_Vault.Zeroize (KEK);
                  if V_Stat = Secrets_Vault.OK then
                     Unwrapped := True; exit;
                  end if;
                  Secrets_Vault.Zeroize (MK);
               end if;
            end if;
         end loop;
         Secrets_Vault.Zeroize (Pass_Buf);

         if not Unwrapped then
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            Refuse (S_P.Auth_Failed); return;
         end if;

         Secrets_Vault.Unseal_V2
           (Blob            => Blob_Scratch.all (0 .. N32 (Blob_Len) - 1),
            Expected_Tier   => State.Tier,
            Expected_Domain => State.Domain_Word,
            Min_Generation  => 0,
            Master_Key      => MK,
            Plaintext       => Plain_Scratch.all,
            Plain_Len       => Plain_Len,
            Header          => Hdr,
            Status          => V_Stat,
            Expected_Kind   => Secrets_Vault.Payload_Backup_Archive);
         Secrets_Vault.Zeroize (MK);
         Secrets_Vault.Zeroize (Blob_Scratch.all);

         if V_Stat /= Secrets_Vault.OK then
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Refuse (S_P.Auth_Failed); return;
         end if;

         Restored := Deserialize_Table (Plain_Scratch.all, Plain_Len, Table, State);
         Secrets_Vault.Zeroize (Plain_Scratch.all);
         if not Restored then
            Refuse (S_P.Storage_Failed); return;
         end if;
         if State.Persistence_Enabled and then not Persist_Vault (Table, State) then
            Refuse (S_P.Storage_Failed); return;
         end if;
         declare
            Cnt : Unsigned_64 := 0;
         begin
            for I in Secret_Index loop
               if Table (I).Used and then Table (I).Stored then Cnt := Cnt + 1; end if;
            end loop;
            Send_Current (S_P.Reply_OK, 1, Cnt);
         end;
      end;
   end Handle_Import_Backup;

   --  SEC-029.3 / SEC-029.8: Live-ISO-to-disk opaque sealed CBVT v2 vault seeding.
   --  System_Domain + Secrets_Admin_Tag ONLY (install.app / installer.svc).
   --  words (2) = Install_Seed_Vault_Empty (0): empty Tier_Vault CBVT v2.
   --  words (2) = Install_Seed_System_Wifi (1): carries all Live-ISO Tier_System
   --    wifi/* secrets owned by com.cubit.wifi into a sealed Tier_System CBVT v2
   --    blob (or replies OK with len=0 when no Wi-Fi secrets are present).
   --  Returns ONLY sealed CBVT v2 ciphertext (Passphrase + Recovery Key slots);
   --  zero plaintext keys ever leave secrets.svc.
   procedure Handle_Export_Install_Seed (From : Process_ID; Request : Message) is
      Pass_Len    : constant Unsigned_64 := Request.words (0);
      Rec_Len     : constant Unsigned_64 := Request.words (1);
      Seed_Kind   : constant Unsigned_64 := Request.words (2);
      Is_Sys_Wifi : constant Boolean := (Seed_Kind = S_P.Install_Seed_System_Wifi);
      Target_Tier : constant Secrets_Vault.Vault_Tier :=
        (if Is_Sys_Wifi then Secrets_Vault.Tier_System else Secrets_Vault.Tier_Vault);
      Caller_OK   : Boolean := False;
      Caller_Proc : SIP.Process_Entry;
      Address     : System.Address;
      Loan        : CuBit.Handles.Memory_Objects.Memory;
      Acquired    : Boolean;
   begin
      SIP.Lookup_Process (Proc_Table, To_Word (From), Caller_OK, Caller_Proc);
      if Request.senderDomain /= DI.System_Domain
        or else Request.authorityTag /= S_P.Secrets_Admin_Tag
        or else not Caller_OK
        or else Caller_Proc.Domain_Word /= DI.To_Word (DI.System_Domain)
        or else not SIP.Process_Has_Right (Caller_Proc, "a", S_P.Right_Admin)
      then
         Refuse (S_P.Not_Granted); return;
      end if;
      if not RBG_Ready
        or else Seed_Kind not in S_P.Install_Seed_Vault_Empty | S_P.Install_Seed_System_Wifi
        or else Pass_Len not in 8 .. Unsigned_64 (Secrets_Vault.Maximum_Passphrase_Bytes)
        or else Rec_Len /= 32
      then
         Refuse (S_P.Malformed_Request); return;
      end if;
      if Is_Sys_Wifi and then System_Tiers (Secrets_Vault.Tier_System).Seal.Locked then
         Refuse (S_P.Vault_Locked); return;
      end if;
      Map_Client_Loan (From, 4_096, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Page       : Byte_Seq (0 .. 4_095) with Import, Address => Address;
         Pass_Buf   : Byte_Seq (0 .. N32 (Pass_Len) - 1) := Page (0 .. N32 (Pass_Len) - 1);
         Rec_Buf    : Byte_Seq (0 .. 31) := Page (N32 (Pass_Len) .. N32 (Pass_Len) + 31);
         Pl_Pos     : N32 := 0;
         Pl_Len     : N32 := 0;
         Wifi_Count : Natural := 0;
         C_Stat     : SCC.Codec_Status;
         Seed_MK    : Secrets_Vault.Vault_Key := [others => 0];
         Data_Nonce : Secrets_Vault.Nonce_Array := [others => 0];
         Seed_Slots : Secrets_Vault.Key_Slot_Array;
         Blob_Len   : N32 := 0;
         R1, R2     : Boolean := False;
         W1, W2     : Boolean := False;
         Why        : S_P.Refusal;
         V_Stat     : Secrets_Vault.Seal_Status;
      begin
         Secrets_Vault.Zeroize (Page);
         Secrets_Vault.Zeroize (Plain_Scratch.all);
         Secrets_Vault.Zeroize (Blob_Scratch.all);
         Secrets_Vault.Clear_Slots (Seed_Slots);

         SCC.Begin_Encode (Plain_Scratch.all, Pl_Pos, C_Stat);
         if C_Stat = SCC.OK and then Is_Sys_Wifi then
            Ensure_Tier_Table (System_Tiers (Secrets_Vault.Tier_System));
            declare
               Sys_Tbl : Secret_Array renames System_Tiers (Secrets_Vault.Tier_System).Table.all;
               Sys_St  : Seal_State renames System_Tiers (Secrets_Vault.Tier_System).Seal;
               Wifi_ID : constant SIP.Identity_String := SIP.Make_Identity ("com.cubit.wifi");
               Item    : SCC.Plain_Entry;
            begin
               for I in Secret_Index loop
                  if Sys_Tbl (I).Used and then Sys_Tbl (I).Stored
                    and then not Sys_Tbl (I).Use_Revoked
                    and then Sys_Tbl (I).Name_Length >= 6
                    and then Sys_Tbl (I).Name (1 .. 5) = "wifi/"
                    and then SIP.Identities_Equal (Sys_Tbl (I).Holder_ID, Wifi_ID)
                  then
                     declare
                        NL        : constant N32 := N32 (Sys_Tbl (I).Name_Length);
                        Name_B    : Byte_Seq (0 .. NL - 1);
                        Plain_Buf : SRS.Secret_Buffer;
                        Val_Len   : Natural;
                        Sh_Stat   : SRS.Shield_Status;
                     begin
                        String_To_Bytes (Sys_Tbl (I).Name (1 .. Sys_Tbl (I).Name_Length), Name_B);
                        SRS.Unseal_Entry
                          (Ctx         => Sys_St.Shield,
                           Domain_Word => Sys_St.Domain_Word,
                           Tier        => Sys_St.Tier,
                           Slot_Idx    => I,
                           Name        => Name_B,
                           Entry_In    => Sys_Tbl (I).Shielded,
                           Plain       => Plain_Buf,
                           Plain_Len   => Val_Len,
                           Status      => Sh_Stat);
                        if Sh_Stat = SRS.OK and then Val_Len in 1 .. S_P.Maximum_Value_Bytes then
                           SCC.Clear_Plain_Entry (Item);
                           Item.Name_Len     := Sys_Tbl (I).Name_Length;
                           Item.Name         := Sys_Tbl (I).Name;
                           Item.Holder_ID    := Sys_Tbl (I).Holder_ID;
                           Item.Use_Revoked  := False;
                           Item.Value        := Plain_Buf;
                           Item.Value_Len    := Val_Len;
                           Item.Target_Count := Sys_Tbl (I).Target_Count;
                           Item.Targets      := Sys_Tbl (I).Targets;
                           Secrets_Vault.Zeroize (Plain_Buf);
                           if SCC.Is_Valid_Plain_Entry (Item) then
                              SCC.Append_Entry (Plain_Scratch.all, Pl_Pos, Item, C_Stat);
                              SCC.Clear_Plain_Entry (Item);
                              exit when C_Stat /= SCC.OK;
                              Wifi_Count := Wifi_Count + 1;
                           else
                              SCC.Clear_Plain_Entry (Item);
                           end if;
                        else
                           Secrets_Vault.Zeroize (Plain_Buf);
                        end if;
                     end;
                  end if;
               end loop;
            end;
            --  Always emit a sealed Tier_System CBVT v2 blob (even with 0
            --  Wi-Fi entries) so Wi-Fi passphrases added after install persist
            --  immediately once Tier_System is unlocked.
         end if;

         if C_Stat = SCC.OK then
            SCC.Finish_Encode (Plain_Scratch.all, Wifi_Count, Pl_Pos, Pl_Len, C_Stat);
         end if;
         SPARKTLS.RBG.Random (Seed_MK, R1);
         SPARKTLS.RBG.Random (Data_Nonce, R2);
         if C_Stat /= SCC.OK or else not R1 or else not R2 then
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Secrets_Vault.Zeroize (Pass_Buf);
            Secrets_Vault.Zeroize (Rec_Buf);
            Secrets_Vault.Zeroize (Seed_MK);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Storage_Failed); return;
         end if;
         Wrap_Slot_From_Material
           (Pass_Buf, Seed_MK, 0, Target_Tier,
            Secrets_Vault.PBKDF2_HMAC_SHA384, Secrets_Vault.Slot_Passphrase,
            Seed_Slots (1), Why, W1);
         Wrap_Slot_From_Material
           (Rec_Buf, Seed_MK, 0, Target_Tier,
            Secrets_Vault.HKDF_SHA384, Secrets_Vault.Slot_Recovery_Key,
            Seed_Slots (2), Why, W2);
         Secrets_Vault.Zeroize (Pass_Buf);
         Secrets_Vault.Zeroize (Rec_Buf);
         if not W1 or else not W2 then
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Secrets_Vault.Zeroize (Seed_MK);
            Secrets_Vault.Clear_Slots (Seed_Slots);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Storage_Failed); return;
         end if;
         Secrets_Vault.Seal_V2
           (Plaintext             => Plain_Scratch.all (0 .. Pl_Len - 1),
            Tier                  => Target_Tier,
            Domain_Word           => 0,
            Generation            => 1,
            Require_Hardware_Only => False,
            Slots                 => Seed_Slots,
            Data_Nonce            => Data_Nonce,
            Master_Key            => Seed_MK,
            Blob                  => Blob_Scratch.all,
            Blob_Len              => Blob_Len,
            Status                => V_Stat,
            Kind                  => Secrets_Vault.Payload_Vault_Table);
         Secrets_Vault.Zeroize (Plain_Scratch.all);
         Secrets_Vault.Zeroize (Seed_MK);
         Secrets_Vault.Clear_Slots (Seed_Slots);
         if V_Stat /= Secrets_Vault.OK or else Blob_Len > 4_096 then
            Secrets_Vault.Zeroize (Blob_Scratch.all);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Refuse (S_P.Storage_Failed); return;
         end if;
         Page (0 .. Blob_Len - 1) := Blob_Scratch.all (0 .. Blob_Len - 1);
         Secrets_Vault.Zeroize (Blob_Scratch.all);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         if Is_Sys_Wifi then
            CuBit.Log.Info
              ("secrets: exported sealed Tier_System Wi-Fi install seed (" &
               Natural'Image (Wifi_Count) & " network(s))");
         end if;
         Send_Current (S_P.Reply_OK, 1, Unsigned_64 (Blob_Len));
      end;
   end Handle_Export_Install_Seed;

   --  SEC-029.3: Trusted Enrollment Sheet atomic store for a target package
   --  identity with 0..4 pinned Egress_Targets (Secrets_Admin_Tag + Right_Admin).
   procedure Handle_Store_For_App
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Caller     : constant Secrets_Vault.Caller_Claims := Make_Caller_Claims (Is_Domain_Vault, Meta);
      Name_Len   : constant Unsigned_64 := Request.words (1);
      Val_Len    : constant Unsigned_64 := Request.words (2);
      Tgt_Cnt    : constant Unsigned_64 := Request.words (3);
      Need_Bytes : constant Unsigned_64 :=
        Unsigned_64 (S_P.Store_App_Off_Targets)
        + Tgt_Cnt * Unsigned_64 (S_P.Target_Wire_Entry_Bytes);
      Proc_Found : Boolean := False;
      Proc       : SIP.Process_Entry;
      Address    : System.Address;
      Loan       : CuBit.Handles.Memory_Objects.Memory;
      Acquired   : Boolean;
   begin
      if State.Locked then Refuse (S_P.Vault_Locked); return; end if;
      if not Secrets_Vault.Claims_Satisfied (Caller) then Refuse (S_P.Not_Granted); return; end if;
      SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
      if Request.authorityTag /= S_P.Secrets_Admin_Tag
        or else not Proc_Found
        or else not (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                     else Proc.Domain_Word = DI.To_Word (DI.System_Domain))
        or else not SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin)
      then
         Refuse (S_P.Not_Granted); return;
      end if;
      if Name_Len not in 1 .. S_P.Maximum_Name_Bytes
        or else Val_Len not in 1 .. S_P.Maximum_Value_Bytes
        or else Tgt_Cnt > Unsigned_64 (S_P.Maximum_Targets_Per_Secret)
        or else Need_Bytes > 4_096
      then
         Refuse (S_P.Malformed_Request); return;
      end if;
      Map_Client_Loan (From, Need_Bytes, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Raw_Loan : Byte_Seq (0 .. N32 (Need_Bytes) - 1) with Import, Address => Address;
         Copy_Buf : Byte_Seq (0 .. N32 (Need_Bytes) - 1) := Raw_Loan;
         Holder   : SIP.Identity_String;
         Name_Buf : String (1 .. S_P.Maximum_Name_Bytes);
         Val_Buf  : String (1 .. S_P.Maximum_Value_Bytes);
         New_Tgts : SIP.Target_List := [others => SIP.Empty_Target];
         Dec_OK   : Boolean := False;
         Idx      : Natural := 0;
         Sh_Stat  : SRS.Shield_Status;
      begin
         Secrets_Vault.Zeroize (Raw_Loan);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         SWC.Decode_Store_For_App
           (Raw          => Copy_Buf,
            Name_Len_In  => Natural (Name_Len),
            Val_Len_In   => Natural (Val_Len),
            Target_Count => Natural (Tgt_Cnt),
            Holder_ID    => Holder,
            Name         => Name_Buf,
            Value        => Val_Buf,
            Targets      => New_Tgts,
            OK           => Dec_OK);
         Secrets_Vault.Zeroize (Copy_Buf);
         if not Dec_OK then
            Zeroize_String (Val_Buf);
            Refuse (S_P.Malformed_Request); return;
         end if;
         declare
            N_Str   : constant String := Name_Buf (1 .. Natural (Name_Len));
            Name_B  : Byte_Seq (0 .. N32 (Name_Len) - 1);
            Val_B   : Byte_Seq (0 .. N32 (Val_Len) - 1);
         begin
            if not Ensure_Shield_Active (State) then
               Zeroize_String (Val_Buf); Refuse (S_P.Storage_Failed); return;
            end if;
            Idx := Entry_For_In (Table, N_Str);
            if Idx = 0 then
               Zeroize_String (Val_Buf); Refuse (S_P.Full); return;
            end if;
            --  SEC-029.7 L3: Never allow Store_For_App to hijack an existing
            --  secret owned by a different signed package identity!
            if Table (Idx).Stored
              and then SIP.Is_Valid_Identity (Table (Idx).Holder_ID)
              and then not SIP.Identities_Equal (Table (Idx).Holder_ID, Holder)
            then
               Zeroize_String (Val_Buf); Refuse (S_P.Not_Granted); return;
            end if;
            String_To_Bytes (N_Str, Name_B);
            String_To_Bytes (Val_Buf (1 .. Natural (Val_Len)), Val_B);
            Zeroize_String (Val_Buf);
            declare
               Prev : constant Secret := Table (Idx);
            begin
               SRS.Seal_Entry
                 (Ctx => State.Shield, Domain_Word => State.Domain_Word,
                  Tier => State.Tier, Slot_Idx => Idx, Name => Name_B,
                  Plain => Val_B, Entry_Out => Table (Idx).Shielded, Status => Sh_Stat);
               Secrets_Vault.Zeroize (Val_B);
               if Sh_Stat /= SRS.OK then
                  Table (Idx) := Prev;
                  Refuse (S_P.Storage_Failed); return;
               end if;
               Table (Idx).Used         := True;
               Table (Idx).Stored       := True;
               Table (Idx).Name         := [others => ' '];
               Table (Idx).Name (1 .. N_Str'Length) := N_Str;
               Table (Idx).Name_Length  := N_Str'Length;
               Table (Idx).Holder_ID    := Holder;
               Table (Idx).Use_Revoked  := False;
               Table (Idx).Targets      := New_Tgts;
               Table (Idx).Target_Count := Natural (Tgt_Cnt);
               if State.Persistence_Enabled and then not Persist_Vault (Table, State) then
                  Table (Idx) := Prev;
                  Refuse (S_P.Storage_Failed); return;
               end if;
            end;
            Send_Current (S_P.Reply_OK, 1, Tgt_Cnt);
         end;
      end;
   end Handle_Store_For_App;

   --  SEC-029.3: Return procmgr-attested signed package identity & domain for
   --  a target PID (Secrets_Admin_Tag ONLY; used by secrets.app Enrollment Sheet).
   procedure Handle_Identify_Process (From : Process_ID; Request : Message) is
      Target_PID  : constant Unsigned_64 := Request.words (0);
      Caller_OK   : Boolean := False;
      Caller_Proc : SIP.Process_Entry;
      Found       : Boolean := False;
      Proc        : SIP.Process_Entry;
      Address     : System.Address;
      Loan        : CuBit.Handles.Memory_Objects.Memory;
      Acquired    : Boolean;
   begin
      SIP.Lookup_Process (Proc_Table, To_Word (From), Caller_OK, Caller_Proc);
      if Request.authorityTag /= S_P.Secrets_Admin_Tag
        or else not Caller_OK
        or else not SIP.Process_Has_Right (Caller_Proc, "a", S_P.Right_Admin)
        or else Target_PID = 0
      then
         Refuse (S_P.Not_Granted); return;
      end if;
      SIP.Lookup_Process (Proc_Table, Target_PID, Found, Proc);
      if not Found or else not SIP.Is_Valid_Identity (Proc.Pkg_ID) then
         Refuse (S_P.Not_Stored); return;
      end if;
      Map_Client_Loan (From, 4_096, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Page : String (1 .. 64) with Import, Address => Address;
      begin
         Page := [others => ASCII.NUL];
         Page (1 .. Proc.Pkg_ID.Len) := Proc.Pkg_ID.Data (1 .. Proc.Pkg_ID.Len);
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Send_Current (S_P.Reply_OK, 2, Unsigned_64 (Proc.Pkg_ID.Len), Proc.Domain_Word);
   end Handle_Identify_Process;

   procedure Handle_Revoke_Slot
     (Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Slot_Req : constant Unsigned_64 := Request.words (1);
      Req_Kind : Secrets_Vault.Slot_Kind;
      Kind_OK  : Boolean;
      Target_I : Natural := 0;
   begin
      if not Secrets_Vault.Claims_Satisfied (Make_Caller_Claims (Is_Domain_Vault, Meta)) then
         Refuse (S_P.Not_Granted); return;
      elsif not State.Persistence_Enabled or else State.Locked then
         Refuse (S_P.Vault_Locked); return;
      end if;
      Decode_Slot_Kind_Request (Slot_Req, Secrets_Vault.PBKDF2_HMAC_SHA384, Req_Kind, Kind_OK);
      if not Kind_OK or else Slot_Req = S_P.Slot_Kind_Auto then
         Refuse (S_P.Malformed_Request); return;
      end if;
      for S in Secrets_Vault.Slot_Index loop
         if State.Slots (S).Active and then State.Slots (S).Kind = Req_Kind then
            Target_I := S; exit;
         end if;
      end loop;
      if Target_I = 0 then
         Refuse (S_P.Not_Stored); return;
      elsif not Secrets_Vault.Can_Revoke_Slot (State.Slots, Target_I) then
         Refuse (S_P.Anti_Lockout_Denied); return;
      end if;
      declare
         Saved : Secrets_Vault.Wrapped_Slot := State.Slots (Target_I);
      begin
         Secrets_Vault.Clear_Slot (State.Slots (Target_I));
         if not Persist_Vault (Table, State, Sync_Backup_To_New => True) then
            State.Slots (Target_I) := Saved;
            Secrets_Vault.Clear_Slot (Saved);
            Refuse (S_P.Storage_Failed); return;
         end if;
         Secrets_Vault.Clear_Slot (Saved);
         State.Revocation_Floor := State.Generation;
      end;
      Send_Current (S_P.Reply_OK, 2, State.Generation, Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)));
   end Handle_Revoke_Slot;

   procedure Serve_Table
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
      State           : in out Seal_State;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
      Gate_Op : constant SDG.Op_Class :=
        (case Request.tag.label is
            when S_P.Vault_Info_Operation =>
              SDG.Class_Vault_Info,
            when S_P.Lock_Vault_Operation =>
              SDG.Class_Vault_Lock,
            when S_P.Unlock_Vault_Operation
               | S_P.Unlock_TPM_Policy_Operation
               | S_P.Unlock_HW_Factor_Operation =>
              SDG.Class_Unlock,
            when S_P.Reveal_Once_Operation
               | S_P.Export_Backup_Operation
               | S_P.Import_Backup_Operation =>
              SDG.Class_Step_Up_Secret,
            when S_P.Enroll_Slot_Operation
               | S_P.Revoke_Slot_Operation
               | S_P.Enroll_HW_Factor_Operation
               | S_P.Step_Up_Authenticate_Operation =>
              SDG.Class_Vault_Manage,
            when S_P.Init_Builder_Key_Operation
               | S_P.Get_Builder_Certs_Operation
               | S_P.Sign_Program_Operation
               | S_P.Enroll_Scoped_Signer_Operation =>
              SDG.Class_Builder_Admin,
            when others =>
              SDG.Class_Secret_Data);
      Gate_Caller : constant Secrets_Vault.Caller_Claims :=
        (if Gate_Op = SDG.Class_Unlock then
           Secrets_Vault.Effective_Unlock_Claims
             (Make_Caller_Claims (Is_Domain_Vault, Meta),
              Admin_Authorized => Caller_Is_Vault_Admin (From, Request, Is_Domain_Vault, State),
              Presented_Auth   => Unlock_Presented_Auth (Request))
         else
           Make_Caller_Claims (Is_Domain_Vault, Meta));
      Gate_Proc_Found : Boolean := False;
      Gate_Proc       : SIP.Process_Entry;
      Gate_Domain_OK  : Boolean := False;
      Gate_Admin_Sc   : Boolean := False;
      Gate_Step_Up    : Boolean := False;
      Gate_Verdict    : SDG.Dispatch_Verdict;
   begin
      if Gate_Op in SDG.Class_Step_Up_Secret | SDG.Class_Vault_Manage | SDG.Class_Vault_Lock then
         SIP.Lookup_Process (Proc_Table, To_Word (From), Gate_Proc_Found, Gate_Proc);
         Gate_Domain_OK := Gate_Proc_Found
           and then (if Is_Domain_Vault then Gate_Proc.Domain_Word = State.Domain_Word
                     else Gate_Proc.Domain_Word = DI.To_Word (DI.System_Domain));
         Gate_Admin_Sc := Gate_Domain_OK
           and then SIP.Process_Has_Right (Gate_Proc, "a", S_P.Right_Admin);
         if Gate_Op = SDG.Class_Step_Up_Secret then
            Gate_Step_Up := SIP.Step_Up_Valid
              (Active_Step_Up, To_Word (From), State.Domain_Word,
               State.Tier, CuBit.Monotonic.Milliseconds);
         end if;
      end if;

      Gate_Verdict := SDG.Check_Dispatch_Gate
        (Op                  => Gate_Op,
         Tier                => State.Tier,
         Is_System_Domain    => not Is_Domain_Vault,
         Is_Policy_Tagged    => Request.authorityTag = S_P.Policy_Tag,
         Is_Admin_Tagged     => Request.authorityTag = S_P.Secrets_Admin_Tag,
         Has_Admin_Scope     => Gate_Admin_Sc,
         Step_Up_Grant_Valid => Gate_Step_Up,
         Vault_Locked        => State.Locked,
         Missing_Blob_Tamper => State.Missing_Blob_Tamper,
         Caller_Claims_OK    => Secrets_Vault.Claims_Satisfied (Gate_Caller));
      if not Gate_Verdict.Allowed then
         Refuse (Gate_Verdict.Refusal);
         return;
      end if;

      if Request.tag.label = S_P.Unlock_Vault_Operation then
         Handle_Unlock_Vault (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Unlock_TPM_Policy_Operation then
         Handle_Unlock_TPM_Policy (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Lock_Vault_Operation then
         Wipe_Table (Table);
         Wipe_Seal_Key (State);
         CuBit.Log.Info
           ("secrets: AUDIT locked & zeroized domain " & Hex_64 (State.Domain_Word) &
            " tier=" & Tier_Tag (State.Tier));
         Send_Current (S_P.Reply_OK, 0);
         return;
      elsif Request.tag.label = S_P.Vault_Info_Operation then
         Handle_Vault_Info (State);
         return;
      elsif Request.tag.label = S_P.Enroll_Slot_Operation then
         Handle_Enroll_Slot (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Revoke_Slot_Operation then
         Handle_Revoke_Slot (Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.List_Metadata_Operation then
         Handle_List_Metadata (From, Request, Table, State, Is_Domain_Vault);
         return;
      elsif Request.tag.label = S_P.Step_Up_Authenticate_Operation then
         Handle_Step_Up_Authenticate (From, Request, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Reveal_Once_Operation then
         Handle_Reveal_Once (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Export_Backup_Operation then
         Handle_Export_Backup (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Import_Backup_Operation then
         Handle_Import_Backup (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Store_For_App_Operation then
         Handle_Store_For_App (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Enroll_HW_Factor_Operation then
         Handle_Enroll_HW_Factor (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      elsif Request.tag.label = S_P.Unlock_HW_Factor_Operation then
         Handle_Unlock_HW_Factor (From, Request, Table, State, Is_Domain_Vault, Meta);
         return;
      end if;

      if State.Locked then
         Refuse (S_P.Vault_Locked);
         return;
      end if;

      if Request.tag.label = S_P.Init_Builder_Key_Operation
        or else Request.tag.label = S_P.Get_Builder_Certs_Operation
        or else Request.tag.label = S_P.Sign_Program_Operation
        or else Request.tag.label = S_P.Enroll_Scoped_Signer_Operation
      then
         declare
            Caller   : constant Secrets_Vault.Caller_Claims :=
              Make_Caller_Claims (Is_Domain_Vault, Meta);
            B_Permit : Secrets_Vault.Builder_Permit;
         begin
            Check_Builder_Permit (Request, Caller, State, B_Permit);
            if not Secrets_Vault.Is_Granted (B_Permit) then
               CuBit.Log.Warning
                 ("secrets: AUDIT refused builder operation from non-System caller/tier (process " &
                  Image (To_Word (From)) & ")");
               Refuse (S_P.Not_Granted);
               return;
            end if;
            if Request.tag.label = S_P.Init_Builder_Key_Operation then
               Handle_Init_Builder_Key (From, Request, State, B_Permit);
            elsif Request.tag.label = S_P.Get_Builder_Certs_Operation then
               Handle_Get_Builder_Certs (From, State, B_Permit);
            elsif Request.tag.label = S_P.Enroll_Scoped_Signer_Operation then
               Handle_Enroll_Scoped_Signer (From, Request, B_Permit);
            else
               Handle_Sign_Program (From, Request, State, B_Permit);
            end if;
            return;
         end;
      end if;

      --  SEC-029.7 (C1 + C2 + M4): Login Helper secret fetch
      --  (Secrets_Login_Helper_Tag ONLY!). Verifies:
      --    1. Helper's manifest Offer.Protocol_Mask authorizes Req_Proto (C2)
      --    2. tls.svc FIPS HMAC-SHA384 Loan Attestation Ticket + expiry +
      --       one-shot nonce replay guard (C1)
      --    3. Never accesses Safe Deposit Box Tier_Vault (M4)
      --    4. Zero secret-name existence oracle (M4)
      --    5. Owner active, same domain, Scope.Login_Helper (Name + Req_Proto), Holder_ID match,
      --       not revoked, pinned (TLS role, Verified_Host, Verified_Port, Proto)
      if Request.tag.label = LHP.Fetch_Secret_For_Login_Operation then
         declare
            Caller       : constant Secrets_Vault.Caller_Claims :=
              Make_Caller_Claims (Is_Domain_Vault, Meta);
            Claims_OK    : constant Boolean := Secrets_Vault.Claims_Satisfied (Caller);
            Helper_Tag   : constant Boolean :=
              (Request.authorityTag = LHP.Secrets_Login_Helper_Tag);
            Owner_PID    : constant Unsigned_64 := Request.words (1);
            Port_W       : constant Unsigned_64 := Request.words (2);
            Proto_W      : constant Unsigned_64 := Request.words (3);
            Helper_Found : Boolean := False;
            Helper_Proc  : SIP.Process_Entry;
            Helper_Dom   : Boolean := False;
            Owner_Found  : Boolean := False;
            Owner_Proc   : SIP.Process_Entry;
            Owner_Dom    : Boolean := False;
            Loan         : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
            Addr         : System.Address := System.Null_Address;
            Mapped       : Unsigned_64 := 0;
            Acquired     : Boolean := False;
            Req_Copy     : Byte_Seq (0 .. LHP.Fetch_Request_Bytes - 1) := [others => 0];
            Dec_Req      : SWC.Decoded_Login_Fetch_Request;
            Dec_OK       : Boolean := False;
            Index        : Natural := 0;
            L_Perm       : SIP.Login_Secret_Permit;
            Plain_Buf    : Byte_Seq (0 .. S_P.Maximum_Value_Bytes - 1) := [others => 0];
            Plain_Len    : Natural := 0;
            Unseal_OK    : Boolean := False;
            MAC_OK       : Boolean := False;
            Nonce_OK     : Boolean := False;
         begin
            if not Helper_Tag
              or else not Login_Attest_Key_Ready
              or else State.Tier = Secrets_Vault.Tier_Vault
            then
               Refuse (S_P.Not_Granted); return;
            end if;
            if Owner_PID = 0 or else Owner_PID = To_Word (From)
              or else Port_W not in 1 .. 65_535
              or else Proto_W > 255
              or else not LHP.Valid_Protocol_Byte (Unsigned_8 (Proto_W))
            then
               Refuse (S_P.Malformed_Request); return;
            end if;

            SIP.Lookup_Process (Proc_Table, To_Word (From), Helper_Found, Helper_Proc);
            Helper_Dom := Helper_Found
              and then (if Is_Domain_Vault then Helper_Proc.Domain_Word = State.Domain_Word
                        else Helper_Proc.Domain_Word = DI.To_Word (DI.System_Domain));

            SIP.Lookup_Process (Proc_Table, Owner_PID, Owner_Found, Owner_Proc);
            Owner_Dom := Owner_Found
              and then (if Is_Domain_Vault then Owner_Proc.Domain_Word = State.Domain_Word
                        else Owner_Proc.Domain_Word = DI.To_Word (DI.System_Domain));

            CuBit.Memory_Loans.Map_Offered
              (From, 4_096, Writable => True, Mem => Loan, Base => Addr,
               Mapped_Bytes => Mapped, OK => Acquired);
            if not Acquired then
               Refuse (S_P.Malformed_Request); return;
            end if;
            declare
               Src : constant Byte_Seq (0 .. LHP.Fetch_Request_Bytes - 1)
                 with Import, Address => Addr;
            begin
               Req_Copy := Src;
            end;
            --  Scrub entire loan immediately so no residual request/stale bytes remain.
            CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);

            SWC.Decode_Login_Fetch_Request (Req_Copy, Dec_Req, Dec_OK);
            Secrets_Vault.Zeroize (Req_Copy);
            if not Dec_OK then
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Refuse (S_P.Malformed_Request); return;
            end if;

            declare
               Name_Str          : constant String := Dec_Req.Name (1 .. Dec_Req.Name_Len);
               Peer_Str          : constant String := Dec_Req.Peer (1 .. Dec_Req.Peer_Len);
               Req_Proto         : constant LHP.Login_Protocol :=
                 LHP.To_Login_Protocol (Unsigned_8 (Proto_W));
               Helper_Proto_OK   : constant Boolean :=
                 SIP.Helper_Allows_Protocol (Helper_Proc, Req_Proto);
               Owner_Has_Egress  : constant Boolean :=
                 Owner_Found and then SIP.Process_Allows_Login_Helper
                   (Owner_Proc, Name_Str, Req_Proto);
            begin
               --  Verify tls.svc HMAC-SHA384 attestation ticket BEFORE consuming nonce.
               MAC_OK := Login_Loan_Attestation.Verify_Ticket_MAC
                 (Key         => Login_Attest_Key,
                  Helper_PID  => To_Word (From),
                  Owner_PID   => Owner_PID,
                  Channel_ID  => Dec_Req.Channel_ID,
                  Port        => Unsigned_16 (Port_W),
                  Deadline_Ms => Dec_Req.Deadline_Ms,
                  Nonce       => Dec_Req.Nonce,
                  Peer        => Peer_Str,
                  Presented   => Dec_Req.MAC);
               if MAC_OK then
                  Login_Loan_Attestation.Consume_Nonce
                    (T           => Login_Replay_Table,
                     Nonce       => Dec_Req.Nonce,
                     Deadline_Ms => Dec_Req.Deadline_Ms,
                     Now_Ms      => CuBit.Monotonic.Milliseconds,
                     Accepted    => Nonce_OK);
               end if;

               Index := Find_In (Table, Name_Str);
               SIP.Request_Login_Secret_Permit
                 (Has_Login_Helper_Tag => Helper_Tag,
                  Helper_Active        => Helper_Found,
                  Helper_Domain_OK     => Helper_Dom,
                  Helper_Allows_Proto  => Helper_Proto_OK,
                  Attestation_Valid    => (MAC_OK and then Nonce_OK),
                  Caller_Claims_OK     => Claims_OK,
                  Locked               => State.Locked,
                  Owner_Active         => Owner_Found,
                  Owner_Domain_Matches => Owner_Dom,
                  Stored               => (Index /= 0 and then Table (Index).Stored),
                  Use_Revoked          => (Index /= 0 and then Table (Index).Use_Revoked),
                  Owner_Has_Egress     => Owner_Has_Egress,
                  Holder_Valid         =>
                    (Index /= 0 and then SIP.Is_Valid_Identity (Table (Index).Holder_ID)),
                  Holder_Matches       =>
                    (Index /= 0 and then Owner_Found
                     and then SIP.Identities_Equal (Table (Index).Holder_ID, Owner_Proc.Pkg_ID)),
                  Target_Allowed       =>
                    (Index /= 0 and then SIP.Targets_Allow
                       (Table (Index).Targets, Table (Index).Target_Count,
                        Unsigned_32 (CuBit.TLS_Protocol.Service_Role),
                        Peer_Str, Unsigned_16 (Port_W), Req_Proto)),
                  Permit               => L_Perm);

               if not SIP.Is_Granted (L_Perm) then
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  --  SEC-029.7 M4: Eliminate secret-name existence oracle! Only
                  --  report Not_Stored when caller, helper, attestation, and
                  --  owner egress scope are ALL valid.
                  if Helper_Tag and then Helper_Dom and then Helper_Proto_OK
                    and then MAC_OK and then Nonce_OK
                    and then Owner_Dom and then Owner_Has_Egress
                    and then (Index = 0 or else not Table (Index).Stored)
                  then
                     Refuse (S_P.Not_Stored);
                  else
                     Refuse (S_P.Not_Granted);
                  end if;
                  return;
               end if;

               declare
                  Name_B  : Byte_Seq (0 .. N32 (Dec_Req.Name_Len) - 1);
                  Sh_Stat : SRS.Shield_Status;
               begin
                  String_To_Bytes (Name_Str, Name_B);
                  SRS.Unseal_Entry
                    (Ctx         => State.Shield,
                     Domain_Word => State.Domain_Word,
                     Tier        => State.Tier,
                     Slot_Idx    => Index,
                     Name        => Name_B,
                     Entry_In    => Table (Index).Shielded,
                     Plain       => Plain_Buf,
                     Plain_Len   => Plain_Len,
                     Status      => Sh_Stat);
                  Unseal_OK := (Sh_Stat = SRS.OK);
               end;

               if not Unseal_OK or else Plain_Len not in 1 .. S_P.Maximum_Value_Bytes then
                  Secrets_Vault.Zeroize (Plain_Buf);
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Refuse (S_P.Storage_Failed); return;
               end if;

               declare
                  Dst : Byte_Seq (0 .. N32 (LHP.Fetch_Reply_Off_Secret + S_P.Maximum_Value_Bytes) - 1)
                    with Import, Address => Addr;
               begin
                  Put_U16_LE (Dst, N32 (LHP.Fetch_Reply_Off_Len), Unsigned_16 (Plain_Len));
                  for I in 0 .. Plain_Len - 1 loop
                     Dst (N32 (LHP.Fetch_Reply_Off_Secret + I)) := Plain_Buf (N32 (I));
                  end loop;
               end;
               Secrets_Vault.Zeroize (Plain_Buf);
               CuBit.Memory_Loans.Close_Mapped (Loan);
               CuBit.Log.Info ("secrets: " & Name_Str & " used via Login Helper by " &
                               Owner_Proc.Pkg_ID.Data (1 .. Owner_Proc.Pkg_ID.Len));
               Send_Current (S_P.Reply_OK, 1, Unsigned_64 (Plain_Len));
            end;
         end;
         return;
      end if;

      --  SEC-029.8: Zero-exposure SSH Ed25519 Login Helper secret fetch.
      --  Strictly requires:
      --    1. Secrets_Login_Helper_Tag minted by procmgr
      --    2. Helper's manifest Offer.Protocol_Mask authorizes SSH_Ed25519
      --    3. Helper's procmgr-attested Per_Caller Bound_Owner_PID (NEVER
      --       helper-supplied!) is an active same-domain app declaring
      --       Scope.Login_Helper [SSH_Ed25519] for that exact secret
      --    4. Never accesses Safe Deposit Box Tier_Vault
      --    5. Zero secret-name existence oracle
      --    6. Secret's signed Holder_ID matches Owner_Proc.Pkg_ID and is not revoked
      if Request.tag.label = LHP.Fetch_Secret_For_SSH_Sign_Operation then
         declare
            Caller       : constant Secrets_Vault.Caller_Claims :=
              Make_Caller_Claims (Is_Domain_Vault, Meta);
            Claims_OK    : constant Boolean := Secrets_Vault.Claims_Satisfied (Caller);
            Helper_Tag   : constant Boolean :=
              (Request.authorityTag = LHP.Secrets_Login_Helper_Tag);
            Name_Len_W   : constant Unsigned_64 := Request.words (1);
            Helper_Found : Boolean := False;
            Helper_Proc  : SIP.Process_Entry;
            Helper_Dom   : Boolean := False;
            Owner_Found  : Boolean := False;
            Owner_Proc   : SIP.Process_Entry;
            Owner_Dom    : Boolean := False;
            Loan         : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
            Addr         : System.Address := System.Null_Address;
            Mapped       : Unsigned_64 := 0;
            Acquired     : Boolean := False;
            Name_Raw     : Byte_Seq (0 .. S_P.Maximum_Name_Bytes - 1) := [others => 0];
            Index        : Natural := 0;
            S_Perm       : SIP.SSH_Sign_Secret_Permit;
            Plain_Buf    : Byte_Seq (0 .. S_P.Maximum_Value_Bytes - 1) := [others => 0];
            Plain_Len    : Natural := 0;
            Unseal_OK    : Boolean := False;
         begin
            if not Helper_Tag
              or else State.Tier = Secrets_Vault.Tier_Vault
            then
               Refuse (S_P.Not_Granted); return;
            end if;
            if Name_Len_W not in 1 .. Unsigned_64 (S_P.Maximum_Name_Bytes)
              or else Request.words (2) /= 0
              or else Request.words (3) /= 0
            then
               Refuse (S_P.Malformed_Request); return;
            end if;

            SIP.Lookup_Process (Proc_Table, To_Word (From), Helper_Found, Helper_Proc);
            Helper_Dom := Helper_Found
              and then (if Is_Domain_Vault then Helper_Proc.Domain_Word = State.Domain_Word
                        else Helper_Proc.Domain_Word = DI.To_Word (DI.System_Domain));

            if Helper_Found and then Helper_Proc.Bound_Owner_PID /= 0
              and then Helper_Proc.Bound_Owner_PID /= To_Word (From)
            then
               SIP.Lookup_Process
                 (Proc_Table, Helper_Proc.Bound_Owner_PID, Owner_Found, Owner_Proc);
               Owner_Dom := Owner_Found
                 and then (if Is_Domain_Vault then Owner_Proc.Domain_Word = State.Domain_Word
                           else Owner_Proc.Domain_Word = DI.To_Word (DI.System_Domain));
            end if;

            CuBit.Memory_Loans.Map_Offered
              (From, 4_096, Writable => True, Mem => Loan, Base => Addr,
               Mapped_Bytes => Mapped, OK => Acquired);
            if not Acquired then
               Refuse (S_P.Malformed_Request); return;
            end if;
            declare
               Src : constant Byte_Seq (0 .. S_P.Maximum_Name_Bytes - 1)
                 with Import, Address => Addr;
            begin
               Name_Raw := Src;
            end;
            CuBit.Secure_Zero.Wipe_Span (Addr, 4_096);

            declare
               N_Len    : constant Natural := Natural (Name_Len_W);
               Name_Str : String (1 .. N_Len);
               Name_OK  : Boolean := True;
            begin
               for I in 0 .. N_Len - 1 loop
                  Name_Str (I + 1) := Character'Val (Name_Raw (N32 (I)));
               end loop;
               Secrets_Vault.Zeroize (Name_Raw);
               if not S_P.Valid_Name (Name_Str) then
                  Name_OK := False;
               end if;
               if not Name_OK then
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Refuse (S_P.Malformed_Request); return;
               end if;

               declare
                  Helper_SSH_OK : constant Boolean :=
                    SIP.Helper_Allows_Protocol (Helper_Proc, LHP.SSH_Ed25519);
                  Owner_Bound   : constant Boolean :=
                    Helper_Found and then Helper_Proc.Bound_Owner_PID /= 0
                    and then Helper_Proc.Bound_Owner_PID /= To_Word (From);
                  Owner_SSH_OK  : constant Boolean :=
                    Owner_Found and then SIP.Process_Allows_Login_Helper
                      (Owner_Proc, Name_Str, LHP.SSH_Ed25519);
               begin
                  Index := Find_In (Table, Name_Str);
                  SIP.Request_SSH_Sign_Secret_Permit
                    (Has_Login_Helper_Tag => Helper_Tag,
                     Helper_Active        => Helper_Found,
                     Helper_Domain_OK     => Helper_Dom,
                     Helper_Allows_SSH    => Helper_SSH_OK,
                     Helper_Owner_Bound   => Owner_Bound,
                     Caller_Claims_OK     => Claims_OK,
                     Locked               => State.Locked,
                     Owner_Active         => Owner_Found,
                     Owner_Domain_Matches => Owner_Dom,
                     Stored               => (Index /= 0 and then Table (Index).Stored),
                     Use_Revoked          => (Index /= 0 and then Table (Index).Use_Revoked),
                     Owner_Allows_SSH     => Owner_SSH_OK,
                     Holder_Valid         =>
                       (Index /= 0 and then SIP.Is_Valid_Identity (Table (Index).Holder_ID)),
                     Holder_Matches       =>
                       (Index /= 0 and then Owner_Found
                        and then SIP.Identities_Equal (Table (Index).Holder_ID, Owner_Proc.Pkg_ID)),
                     Permit               => S_Perm);

                  if not SIP.Is_Granted (S_Perm) then
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     if Helper_Tag and then Helper_Dom and then Helper_SSH_OK
                       and then Owner_Bound and then Owner_Dom and then Owner_SSH_OK
                       and then (Index = 0 or else not Table (Index).Stored)
                     then
                        Refuse (S_P.Not_Stored);
                     else
                        Refuse (S_P.Not_Granted);
                     end if;
                     return;
                  end if;

                  declare
                     Name_B  : Byte_Seq (0 .. N32 (N_Len) - 1);
                     Sh_Stat : SRS.Shield_Status;
                  begin
                     String_To_Bytes (Name_Str, Name_B);
                     SRS.Unseal_Entry
                       (Ctx         => State.Shield,
                        Domain_Word => State.Domain_Word,
                        Tier        => State.Tier,
                        Slot_Idx    => Index,
                        Name        => Name_B,
                        Entry_In    => Table (Index).Shielded,
                        Plain       => Plain_Buf,
                        Plain_Len   => Plain_Len,
                        Status      => Sh_Stat);
                     Unseal_OK := (Sh_Stat = SRS.OK);
                  end;

                  if not Unseal_OK or else Plain_Len not in 1 .. S_P.Maximum_Value_Bytes then
                     Secrets_Vault.Zeroize (Plain_Buf);
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     Refuse (S_P.Storage_Failed); return;
                  end if;

                  declare
                     Dst : Byte_Seq (0 .. N32 (LHP.Fetch_Reply_Off_Secret + S_P.Maximum_Value_Bytes) - 1)
                       with Import, Address => Addr;
                  begin
                     Put_U16_LE (Dst, N32 (LHP.Fetch_Reply_Off_Len), Unsigned_16 (Plain_Len));
                     for I in 0 .. Plain_Len - 1 loop
                        Dst (N32 (LHP.Fetch_Reply_Off_Secret + I)) := Plain_Buf (N32 (I));
                     end loop;
                  end;
                  Secrets_Vault.Zeroize (Plain_Buf);
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  CuBit.Log.Info ("secrets: " & Name_Str & " signed via SSH helper for " &
                                  Owner_Proc.Pkg_ID.Data (1 .. Owner_Proc.Pkg_ID.Len));
                  Send_Current (S_P.Reply_OK, 1, Unsigned_64 (Plain_Len));
               end;
            end;
         end;
         return;
      end if;

      --  SEC-029.7: Pin 0..4 authorized Egress_Targets onto an existing secret.
      --  Strictly gated on Secrets_Admin_Tag + Right_Admin ONLY (no app may
      --  self-repin its secret to another server behind the user's back!).
      if Request.tag.label = S_P.Set_Egress_Targets_Operation then
         declare
            Caller     : constant Secrets_Vault.Caller_Claims :=
              Make_Caller_Claims (Is_Domain_Vault, Meta);
            Claims_OK  : constant Boolean := Secrets_Vault.Claims_Satisfied (Caller);
            Admin_Tag  : constant Boolean := (Request.authorityTag = S_P.Secrets_Admin_Tag);
            Name_Len   : constant Unsigned_64 := Request.words (1);
            Tgt_Cnt    : constant Unsigned_64 := Request.words (2);
            Need_Bytes : constant Unsigned_64 :=
              Unsigned_64 (S_P.Target_List_Name_Bytes)
              + Tgt_Cnt * Unsigned_64 (S_P.Target_Wire_Entry_Bytes);
            Proc_Found : Boolean := False;
            Proc       : SIP.Process_Entry;
            Domain_OK  : Boolean := False;
            Loan       : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
            Addr       : System.Address := System.Null_Address;
            Mapped     : Unsigned_64 := 0;
            Acquired   : Boolean := False;
         begin
            if Name_Len not in 1 .. Unsigned_64 (S_P.Maximum_Name_Bytes)
              or else Tgt_Cnt > Unsigned_64 (S_P.Maximum_Targets_Per_Secret)
              or else Need_Bytes > 4_096
            then
               Refuse (S_P.Malformed_Request); return;
            end if;
            SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
            Domain_OK := Proc_Found
              and then (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                        else Proc.Domain_Word = DI.To_Word (DI.System_Domain));

            CuBit.Memory_Loans.Map_Offered
              (From, Need_Bytes, Writable => False, Mem => Loan, Base => Addr,
               Mapped_Bytes => Mapped, OK => Acquired);
            if not Acquired then
               Refuse (S_P.Malformed_Request); return;
            end if;
            declare
               Src      : constant Byte_Seq (0 .. N32 (Need_Bytes) - 1)
                 with Import, Address => Addr;
               Copy_Buf : Byte_Seq (0 .. N32 (Need_Bytes) - 1) := Src;
               Name_Buf : String (1 .. S_P.Maximum_Name_Bytes);
               New_Tgts : SIP.Target_List := [others => SIP.Empty_Target];
               Dec_OK   : Boolean := False;
               Index    : Natural;
               Pin_Perm : SIP.Target_Pin_Permit;
               Old_Tgts : SIP.Target_List;
               Old_Cnt  : SIP.Target_Count;
            begin
               CuBit.Memory_Loans.Close_Mapped (Loan);
               SWC.Decode_Target_List
                 (Raw          => Copy_Buf,
                  Name_Len_In  => Natural (Name_Len),
                  Target_Count => Natural (Tgt_Cnt),
                  Name         => Name_Buf,
                  Targets      => New_Tgts,
                  OK           => Dec_OK);
               Secrets_Vault.Zeroize (Copy_Buf);
               if not Dec_OK then
                  Refuse (S_P.Malformed_Request); return;
               end if;
               declare
                  Name_Str : constant String := Name_Buf (1 .. Natural (Name_Len));
               begin
                  Index := Find_In (Table, Name_Str);
                  if Index = 0 then
                     Refuse (S_P.Not_Stored); return;
                  end if;
                  SIP.Request_Target_Pin_Permit
                    (Caller_Claims_OK => Claims_OK,
                     Locked           => State.Locked,
                     Caller_Active    => Proc_Found,
                     Domain_Matches   => Domain_OK,
                     Is_Admin_Tagged  => Admin_Tag,
                     Has_Admin_Scope  =>
                       Proc_Found and then SIP.Process_Has_Right (Proc, "a", S_P.Right_Admin),
                     Entry_Exists     => True,
                     Permit           => Pin_Perm);
                  if not SIP.Is_Granted (Pin_Perm) then
                     Refuse (S_P.Not_Granted); return;
                  end if;

                  Old_Tgts := Table (Index).Targets;
                  Old_Cnt  := Table (Index).Target_Count;
                  Table (Index).Targets      := New_Tgts;
                  Table (Index).Target_Count := Natural (Tgt_Cnt);
                  if State.Persistence_Enabled and then not Persist_Vault (Table, State) then
                     Table (Index).Targets      := Old_Tgts;
                     Table (Index).Target_Count := Old_Cnt;
                     Refuse (S_P.Storage_Failed); return;
                  end if;
                  Send_Current (S_P.Reply_OK, 1, Tgt_Cnt);
               end;
            end;
         end;
         return;
      end if;

      declare
         Caller      : constant Secrets_Vault.Caller_Claims :=
           Make_Caller_Claims (Is_Domain_Vault, Meta);
         Claims_OK   : constant Boolean := Secrets_Vault.Claims_Satisfied (Caller);
         Proc_Found  : Boolean := False;
         Proc        : SIP.Process_Entry;
         Domain_OK   : Boolean := False;
         Admin_Tag   : constant Boolean := (Request.authorityTag = S_P.Secrets_Admin_Tag);
         Name_Length : constant Unsigned_64 := Request.words (2);
         Value_Length : constant Unsigned_64 :=
           (if Request.tag.label = S_P.Store_Operation then Request.words (3) else 0);
         Span : constant Unsigned_64 :=
           (if Request.tag.label = S_P.Use_Operation then S_P.Maximum_Value_Bytes
            else Name_Length + Value_Length);
         Address  : System.Address;
         Loan     : CuBit.Handles.Memory_Objects.Memory;
         Acquired : Boolean;
      begin
         if Name_Length not in 1 .. S_P.Maximum_Name_Bytes
           or else Value_Length > S_P.Maximum_Value_Bytes
           or else Span < Name_Length
         then
            Refuse (S_P.Malformed_Request); return;
         end if;
         SIP.Lookup_Process (Proc_Table, To_Word (From), Proc_Found, Proc);
         Domain_OK := Proc_Found
              and then (if Is_Domain_Vault then Proc.Domain_Word = State.Domain_Word
                        else Proc.Domain_Word = DI.To_Word (DI.System_Domain));
         Map_Client_Loan (From, Span, Loan, Address, Acquired);
         if not Acquired then return; end if;
         declare
            Page : String (1 .. Natural (Span)) with Import, Address => Address;
            Name : constant String := Page (1 .. Natural (Name_Length));
            Index : Natural;

            procedure Scrub_And_Refuse (Why : S_P.Refusal) is
            begin
               Zeroize_String (Page);
               CuBit.Memory_Loans.Close_Mapped (Loan);
               Refuse (Why);
            end Scrub_And_Refuse;
         begin
            if not S_P.Valid_Name (Name) then
               Scrub_And_Refuse (S_P.Bad_Name); return;
            end if;
            case Request.tag.label is
               when S_P.Store_Operation =>
                  declare
                     V_First  : constant Positive := Natural (Name_Length) + 1;
                     V_Len    : constant Natural := Page'Last - V_First + 1;
                     Val_Copy : String (1 .. V_Len) := Page (V_First .. Page'Last);
                     Existing : constant Natural := Find_In (Table, Name);
                     St_Perm  : SIP.Store_Permit;
                     Holder_M : constant Boolean :=
                       Existing /= 0
                       and then SIP.Identities_Equal (Table (Existing).Holder_ID, Proc.Pkg_ID);
                  begin
                     --  SEC-029.5 TOCTOU defense: single copy out of shared client
                     --  loan + immediate scrub of client page before validation.
                     Zeroize_String (Page);
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                     SIP.Request_Store_Permit
                       (Caller_Claims_OK => Claims_OK,
                        Locked           => State.Locked,
                        Caller_Active    => Proc_Found,
                        Domain_Matches   => Domain_OK,
                        Is_Admin_Tagged  => Admin_Tag,
                        Has_Admin_Scope  => SIP.Process_Has_Right (Proc, Name, S_P.Right_Admin),
                        Has_Write_Scope  => SIP.Process_Has_Right (Proc, Name, S_P.Right_Write_Only),
                        Entry_Exists     => Existing /= 0 and then Table (Existing).Stored,
                        Holder_Matches   => Holder_M,
                        Permit           => St_Perm);
                     if not SIP.Is_Granted (St_Perm) then
                        Zeroize_String (Val_Copy);
                        Refuse (S_P.Not_Granted); return;
                     end if;
                     if not S_P.Valid_Value (Val_Copy) then
                        Zeroize_String (Val_Copy);
                        Refuse (S_P.Bad_Value); return;
                     end if;
                     Index := Entry_For_In (Table, Name);
                     if Index = 0 then
                        Zeroize_String (Val_Copy);
                        Refuse (S_P.Full); return;
                     end if;
                     if not Ensure_Shield_Active (State) then
                        Zeroize_String (Val_Copy);
                        Refuse (S_P.Storage_Failed); return;
                     end if;
                     Wipe (Table (Index));
                     declare
                        Name_B  : Byte_Seq (0 .. N32 (Name'Length) - 1);
                        Val_B   : Byte_Seq (0 .. N32 (V_Len) - 1);
                        Sh_Stat : SRS.Shield_Status;
                     begin
                        String_To_Bytes (Name, Name_B);
                        String_To_Bytes (Val_Copy, Val_B);
                        Zeroize_String (Val_Copy);
                        SRS.Seal_Entry
                          (Ctx         => State.Shield,
                           Domain_Word => State.Domain_Word,
                           Tier        => State.Tier,
                           Slot_Idx    => Index,
                           Name        => Name_B,
                           Plain       => Val_B,
                           Entry_Out   => Table (Index).Shielded,
                           Status      => Sh_Stat);
                        Secrets_Vault.Zeroize (Val_B);
                        if Sh_Stat /= SRS.OK then
                           Wipe (Table (Index));
                           Refuse (S_P.Storage_Failed); return;
                        end if;
                     end;
                     Table (Index).Stored := True;
                     Table (Index).Use_Revoked := False;
                     if Table (Index).Holder_ID.Len = 0 then
                        Table (Index).Holder_ID := Proc.Pkg_ID;
                     end if;
                  end;
                  if not Persist_Vault (Table, State) then
                     Refuse (S_P.Storage_Failed); return;
                  end if;
                  CuBit.Log.Info
                    ("secrets: stored " & Name & " for process " & Image (To_Word (From)));
                  Send_Current (S_P.Reply_OK, 0);
               when S_P.Forget_Operation | S_P.Revoke_Use_Operation =>
                  Zeroize_String (Page);
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Index := Find_In (Table, Name);
                  declare
                     St_Perm  : SIP.Store_Permit;
                     Holder_M : constant Boolean :=
                       Index /= 0
                       and then SIP.Identities_Equal (Table (Index).Holder_ID, Proc.Pkg_ID);
                  begin
                     SIP.Request_Store_Permit
                       (Caller_Claims_OK => Claims_OK,
                        Locked           => State.Locked,
                        Caller_Active    => Proc_Found,
                        Domain_Matches   => Domain_OK,
                        Is_Admin_Tagged  => Admin_Tag,
                        Has_Admin_Scope  => SIP.Process_Has_Right (Proc, Name, S_P.Right_Admin),
                        Has_Write_Scope  => SIP.Process_Has_Right (Proc, Name, S_P.Right_Write_Only),
                        Entry_Exists     => Index /= 0 and then Table (Index).Stored,
                        Holder_Matches   => Holder_M,
                        Permit           => St_Perm);
                     if not SIP.Is_Granted (St_Perm) then
                        Refuse (S_P.Not_Granted); return;
                     end if;
                  end;
                  if Index /= 0 then
                     if Request.tag.label = S_P.Forget_Operation then
                        Wipe (Table (Index));
                        Table (Index).Holder_ID := SIP.Empty_Identity;
                        Table (Index).Target_Count := 0;
                        Table (Index).Targets := [others => SIP.Empty_Target];
                     elsif Request.words (3) = 1 then
                        --  Re-enabling a disabled secret is strictly admin-only;
                        --  no app can ever un-revoke its own blocked credential.
                        if not (Admin_Tag and then SIP.Process_Has_Right (Proc, Name, S_P.Right_Admin)) then
                           Refuse (S_P.Not_Granted); return;
                        end if;
                        Table (Index).Use_Revoked := False;
                     else
                        Table (Index).Use_Revoked := True;
                     end if;
                     if not Persist_Vault (Table, State) then
                        Refuse (S_P.Storage_Failed); return;
                     end if;
                  end if;
                  Send_Current (S_P.Reply_OK, 0);
               when S_P.Status_Operation =>
                  Zeroize_String (Page);
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Index := Find_In (Table, Name);
                  declare
                     Stat_Perm : SIP.Status_Permit;
                     Holder_M  : constant Boolean :=
                       Index /= 0
                       and then SIP.Identities_Equal (Table (Index).Holder_ID, Proc.Pkg_ID);
                  begin
                     SIP.Request_Status_Permit
                       (Locked          => State.Locked,
                        Caller_Active   => Proc_Found,
                        Domain_Matches  => Domain_OK,
                        Is_Admin_Tagged => Admin_Tag,
                        Has_Admin_Scope => SIP.Process_Has_Right (Proc, Name, S_P.Right_Admin),
                        Has_Any_Scope   => SIP.Process_Has_Any_Right (Proc, Name),
                        Entry_Exists    => Index /= 0 and then Table (Index).Stored,
                        Holder_Matches  => Holder_M,
                        Permit          => Stat_Perm);
                     if not SIP.Is_Granted (Stat_Perm) then
                        Refuse (S_P.Not_Granted); return;
                     end if;
                  end;
                  Send_Current (S_P.Reply_OK, 2,
                                (if Index /= 0 and then Table (Index).Stored then 1 else 0),
                                (if Index /= 0 then Metadata_Role_Hint (Table (Index).Holder_ID) else 0));
               when S_P.Use_Operation =>
                  Index := Find_In (Table, Name);
                  Zeroize_String (Page);
                  declare
                     Read_Perm : SIP.Read_Permit;
                     Holder_V  : constant Boolean :=
                       Index /= 0 and then SIP.Is_Valid_Identity (Table (Index).Holder_ID);
                     Holder_M  : constant Boolean :=
                       Holder_V and then SIP.Identities_Equal (Table (Index).Holder_ID, Proc.Pkg_ID);
                  begin
                     SIP.Request_Read_Permit
                       (Caller_Claims_OK => Claims_OK,
                        Locked           => State.Locked,
                        Caller_Active    => Proc_Found,
                        Domain_Matches   => Domain_OK,
                        Stored           => Index /= 0 and then Table (Index).Stored,
                        Use_Revoked      => (if Index /= 0 then Table (Index).Use_Revoked else True),
                        Has_Read_Scope   => SIP.Process_Has_Right (Proc, Name, S_P.Right_Read),
                        Holder_Valid     => Holder_V,
                        Holder_Matches   => Holder_M,
                        Permit           => Read_Perm);
                     if not SIP.Is_Granted (Read_Perm) then
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                        if Proc_Found and then Domain_OK
                          and then SIP.Process_Has_Right (Proc, Name, S_P.Right_Read)
                          and then (Index = 0 or else not Table (Index).Stored)
                        then
                           Refuse (S_P.Not_Stored);
                        else
                           Refuse (S_P.Not_Granted);
                        end if;
                     else
                        declare
                           Name_B    : Byte_Seq (0 .. N32 (Name'Length) - 1);
                           Plain_Buf : SRS.Secret_Buffer;
                           Plain_Len : Natural;
                           Sh_Stat   : SRS.Shield_Status;
                        begin
                           String_To_Bytes (Name, Name_B);
                           SRS.Unseal_Entry
                             (Ctx         => State.Shield,
                              Domain_Word => State.Domain_Word,
                              Tier        => State.Tier,
                              Slot_Idx    => Index,
                              Name        => Name_B,
                              Entry_In    => Table (Index).Shielded,
                              Plain       => Plain_Buf,
                              Plain_Len   => Plain_Len,
                              Status      => Sh_Stat);
                           if Sh_Stat /= SRS.OK or else Plain_Len not in 1 .. S_P.Maximum_Value_Bytes then
                              Secrets_Vault.Zeroize (Plain_Buf);
                              Zeroize_String (Page);
                              CuBit.Memory_Loans.Close_Mapped (Loan);
                              Refuse (S_P.Storage_Failed);
                           else
                              for K in 1 .. Plain_Len loop
                                 Page (K) := Character'Val (Plain_Buf (N32 (K - 1)));
                              end loop;
                              Secrets_Vault.Zeroize (Plain_Buf);
                              CuBit.Memory_Loans.Close_Mapped (Loan);
                              Send_Current (S_P.Reply_OK, 1, Unsigned_64 (Plain_Len));
                           end if;
                        end;
                     end if;
                  end;
               when others =>
                  Scrub_And_Refuse (S_P.Malformed_Request);
            end case;
         end;
      end;
   end Serve_Table;

   procedure Resolve_Tier
     (Request   : Message;
      Is_System : Boolean;
      Tier      : out Secrets_Vault.Vault_Tier;
      Lock_All  : out Boolean;
      OK        : out Boolean)
   is
      W0 : constant Unsigned_64 := Request.words (0);
      Explicit_Tier_Op : constant Boolean :=
        Request.tag.label in S_P.Unlock_Vault_Operation
                           | S_P.Lock_Vault_Operation
                           | S_P.Vault_Info_Operation
                           | S_P.Enroll_Slot_Operation
                           | S_P.Revoke_Slot_Operation
                           | S_P.List_Metadata_Operation
                           | S_P.Enroll_HW_Factor_Operation
                           | S_P.Unlock_HW_Factor_Operation;
   begin
      Tier := (if Is_System then Secrets_Vault.Tier_System else Secrets_Vault.Tier_Domain);
      Lock_All := False;
      OK := True;

      if Request.tag.label = S_P.Lock_Vault_Operation and then W0 = S_P.Tier_All then
         Lock_All := True;
         return;
      end if;

      if Explicit_Tier_Op then
         case W0 is
            when S_P.Tier_System =>
               if not Is_System then
                  OK := False;
                  return;
               end if;
               Tier := Secrets_Vault.Tier_System;
            when S_P.Tier_Domain =>
               Tier := Secrets_Vault.Tier_Domain;
            when S_P.Tier_Vault =>
               Tier := Secrets_Vault.Tier_Vault;
            when others =>
               OK := False;
         end case;
      elsif Request.tag.label in S_P.Store_Operation
                               | S_P.Forget_Operation
                               | S_P.Status_Operation
                               | S_P.Use_Operation
                               | S_P.Revoke_Use_Operation
                               | LHP.Fetch_Secret_For_Login_Operation
                               | LHP.Fetch_Secret_For_SSH_Sign_Operation
                               | S_P.Set_Egress_Targets_Operation
                               | S_P.Step_Up_Authenticate_Operation
                               | S_P.Reveal_Once_Operation
                               | S_P.Export_Backup_Operation
                               | S_P.Import_Backup_Operation
                               | S_P.Store_For_App_Operation
      then
         --  SEC-029.7 M4: Strictly reject invalid W0 tier words (no silent
         --  default fallback), and forbid Tier_Vault for Login Helpers.
         case W0 is
            when S_P.Tier_System =>
               Tier := (if Is_System then Secrets_Vault.Tier_System
                        else Secrets_Vault.Tier_Domain);
            when S_P.Tier_Domain =>
               Tier := Secrets_Vault.Tier_Domain;
            when S_P.Tier_Vault =>
               if Request.tag.label = LHP.Fetch_Secret_For_Login_Operation
                 or else Request.tag.label = LHP.Fetch_Secret_For_SSH_Sign_Operation
               then
                  OK := False;
                  return;
               end if;
               Tier := Secrets_Vault.Tier_Vault;
            when others =>
               OK := False;
         end case;
      end if;
   end Resolve_Tier;

   procedure Serve_Tier_Set
     (From            : Process_ID;
      Request         : Message;
      Tiers           : in out Domain_Tier_Set;
      Tier            : Secrets_Vault.Vault_Tier;
      Lock_All        : Boolean;
      Is_Domain_Vault : Boolean;
      Meta            : Vault_Meta)
   is
   begin
      if Lock_All then
         --  SEC-029.7 C3: Locking all tiers requires Secrets_Admin_Tag + Right_Admin!
         if not Caller_Is_Vault_Admin
           (From, Request, Is_Domain_Vault,
            Tiers ((if Is_Domain_Vault then Secrets_Vault.Tier_Domain
                    else Secrets_Vault.Tier_System)).Seal)
         then
            Refuse (S_P.Not_Granted);
            return;
         end if;
         for T in Secrets_Vault.Vault_Tier loop
            Lock_Tier_Store (Tiers (T));
         end loop;
         CuBit.Log.Info
           ("secrets: AUDIT locked & zeroized all tiers for "
            & (if Is_Domain_Vault
               then "domain " & Hex_64 (Tiers (Secrets_Vault.Tier_Domain).Seal.Domain_Word)
               else "System"));
         Send_Current (S_P.Reply_OK, 0);
         return;
      end if;
      Ensure_Tier_Table (Tiers (Tier));
      Serve_Table
        (From, Request, Tiers (Tier).Table.all, Tiers (Tier).Seal,
         Is_Domain_Vault => Is_Domain_Vault, Meta => Meta);
   end Serve_Tier_Set;

   procedure Serve (From : Process_ID; Request : Message) is
      Vetted    : Domain_Policies.Vetted_Caller;
      Is_System : Boolean;
      Meta      : Vault_Meta := Empty_Vault_Meta;
      Tier      : Secrets_Vault.Vault_Tier;
      Lock_All  : Boolean;
      Tier_OK   : Boolean;
   begin
      Domain_Policies.Admit (Policies, Request.senderDomain, Vetted);
      if not Domain_Policies.Is_Admitted (Vetted) then
         Refuse (S_P.Not_Granted); return;
      end if;
      Is_System := Domain_Policies.Is_System (Vetted);
      if not Is_System then
         Meta := Domain_Policies.Ceiling_Of (Vetted);
         if Meta.Vault_Slot = 0 then
            Refuse (S_P.Not_Granted); return;
         end if;
      end if;
      Resolve_Tier (Request, Is_System, Tier, Lock_All, Tier_OK);
      if not Tier_OK then
         CuBit.Log.Warning
           ("secrets: AUDIT refused cross-tier access (tier=" & Image (Request.words (0)) &
            ") from process " & Image (To_Word (From)));
         Refuse (S_P.Tier_Denied); return;
      end if;
      if Is_System then
         Serve_Tier_Set (From, Request, System_Tiers, Tier, Lock_All, False, Empty_Vault_Meta);
      else
         Serve_Tier_Set (From, Request, Domain_Tiers (Meta.Vault_Slot), Tier, Lock_All, True, Meta);
      end if;
   end Serve;

   procedure Handle_Domain_Control (From : Process_ID; Request : Message) is
      use type Domain_Policies.Update_Result;
      Configured, Frozen : Boolean;
   begin
      if not Is_Admin (From) then
         Send_Current (DCA.Reply_Broker_Denied, 0); return;
      end if;
      case Request.tag.label is
         when DCA.Op_Set_Domain_Ceiling =>
            declare
               Spec      : DCA.Secrets_Ceiling_Spec;
               Valid, Found : Boolean;
               Meta      : Vault_Meta;
               Alloc_New : Boolean := False;
               Status    : Domain_Policies.Update_Result;
            begin
               DCA.Decode_Secrets_Ceiling (DCI.Words_Of (Request), Natural (Request.tag.length), Spec, Valid);
               if not Valid then
                  Send_Current (DCA.Reply_Broker_Invalid, 0); return;
               end if;
               Domain_Policies.Lookup_Stored (Policies, Spec.Domain, Found, Configured, Frozen, Meta);
               if not Found then Meta := Empty_Vault_Meta; end if;
               if Meta.Vault_Slot = 0 then
                  Meta.Vault_Slot := Allocate_Vault (DI.To_Word (Spec.Domain));
                  if Meta.Vault_Slot = 0 then
                     Send_Current (DCA.Reply_Broker_Full, 0); return;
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
                  if Alloc_New and then Meta.Vault_Slot /= 0 then Vault_Used (Meta.Vault_Slot) := False; end if;
                  Send_Current ((if Status = Domain_Policies.Table_Full then DCA.Reply_Broker_Full else DCA.Reply_Broker_Invalid), 0);
               end if;
            end;

         when DCA.Op_Freeze_Domain | DCA.Op_Unfreeze_Domain | DCA.Op_Revoke_Domain =>
            declare
               Target : DI.Domain_Identity;
               Valid, Found, Removed : Boolean;
               Meta   : Vault_Meta;
               Status : Domain_Policies.Update_Result;
            begin
               DCA.Decode_Domain_Target (DCI.Words_Of (Request), Natural (Request.tag.length), Target, Valid);
               if not Valid or else not DCA.Is_Restricted_Domain (Target) then
                  Send_Current (DCA.Reply_Broker_Invalid, 0); return;
               end if;
               case Request.tag.label is
                  when DCA.Op_Freeze_Domain =>
                     Domain_Policies.Freeze (Policies, Target, Status);
                     Domain_Policies.Lookup_Stored (Policies, Target, Found, Configured, Frozen, Meta);
                     if Found and then Meta.Vault_Slot /= 0 then
                        Lock_Tier_Store (Domain_Tiers (Meta.Vault_Slot) (Secrets_Vault.Tier_Vault));
                     end if;
                     Send_Current ((if Status in Domain_Policies.Inserted | Domain_Policies.Updated
                                    then DCA.Reply_Broker_OK else DCA.Reply_Broker_Full), 0);
                  when DCA.Op_Unfreeze_Domain =>
                     Domain_Policies.Unfreeze (Policies, Target, Found);
                     Send_Current ((if Found then DCA.Reply_Broker_OK else DCA.Reply_Broker_Invalid), 0);
                  when others =>
                     Domain_Policies.Revoke (Policies, Target, Removed, Meta);
                     if Removed and then Meta.Vault_Slot /= 0 then
                        Wipe_Vault (Meta.Vault_Slot);
                        Vault_Used (Meta.Vault_Slot) := False;
                     end if;
                     Send_Current (DCA.Reply_Broker_OK, 0);
               end case;
            end;

         when others =>
            Send_Current (DCA.Reply_Broker_Invalid, 0);
      end case;
   end Handle_Domain_Control;

   ---------------------------------------------------------------------------
   --  SEC-029.1: procmgr process identity & manifest Scope.Secrets policy ops
   ---------------------------------------------------------------------------
   procedure Handle_Policy_Op (From : Process_ID; Request : Message) is
      Gate_Verdict : constant SDG.Dispatch_Verdict := SDG.Check_Dispatch_Gate
        (Op                  => SDG.Class_Policy_Admin,
         Tier                => Secrets_Vault.Tier_System,
         Is_System_Domain    => Request.senderDomain = DI.System_Domain,
         Is_Policy_Tagged    => Request.authorityTag = S_P.Policy_Tag,
         Is_Admin_Tagged     => False,
         Has_Admin_Scope     => False,
         Step_Up_Grant_Valid => False,
         Vault_Locked        => False,
         Missing_Blob_Tamper => False,
         Caller_Claims_OK    => True);
   begin
      if not Gate_Verdict.Allowed then
         Refuse (Gate_Verdict.Refusal);
         return;
      end if;

      if Request.tag.label = S_P.Revoke_Process_Operation then
         declare
            Target_PID : constant Unsigned_64 := Request.words (0);
         begin
            if Target_PID = 0 then
               Refuse (S_P.Malformed_Request);
               return;
            end if;
            SIP.Revoke_Process (Proc_Table, Target_PID);
            if Active_Step_Up.Active and then Active_Step_Up.PID = Target_PID then
               SIP.Clear_Step_Up (Active_Step_Up);
            end if;
            Send_Current (S_P.Reply_OK, 0);
         end;
         return;
      end if;

      --  SEC-029.7 C1: Export per-boot 256-bit FIPS DRBG Login Attestation Key
      --  to procmgr (System_Domain + Policy_Tag ONLY) for installation into tls.svc.
      if Request.tag.label = S_P.Export_Login_Attestation_Key_Operation then
         declare
            Loan     : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
            Addr     : System.Address := System.Null_Address;
            Mapped   : Unsigned_64 := 0;
            Acquired : Boolean := False;
         begin
            if not Login_Attest_Key_Ready then
               if not Random_Fill (Login_Attest_Key) then
                  Secrets_Vault.Zeroize (Login_Attest_Key);
                  Refuse (S_P.Storage_Failed);
                  return;
               end if;
               Login_Attest_Key_Ready := True;
            end if;
            CuBit.Memory_Loans.Map_Offered
              (From, LHP.Attest_Key_Bytes, Writable => True, Mem => Loan, Base => Addr,
               Mapped_Bytes => Mapped, OK => Acquired);
            if not Acquired then
               Refuse (S_P.Malformed_Request);
               return;
            end if;
            declare
               Dst : Byte_Seq (0 .. LHP.Attest_Key_Bytes - 1)
                 with Import, Address => Addr;
            begin
               Dst := Login_Attest_Key;
            end;
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Send_Current (S_P.Reply_OK, 0);
         end;
         return;
      end if;

      --  Set_Process_Identity_Operation:
      --  words = [client_pid, domain_word,
      --           pkg_id_len (bits 0..7) | helper_proto_mask (bits 8..15),
      --           scope_count (0..16) when helper_proto_mask = 0, OR
      --           bound_owner_pid when helper_proto_mask /= 0]
      declare
         Client_PID  : constant Unsigned_64 := Request.words (0);
         Dom_Word    : constant Unsigned_64 := Request.words (1);
         Id_Len      : constant Unsigned_64 := Request.words (2) and 16#FF#;
         H_Mask_W    : constant Unsigned_64 := Shift_Right (Request.words (2), 8) and 16#FF#;
         H_Mask      : constant LHP.Protocol_Mask := LHP.Protocol_Mask (H_Mask_W);
         Is_Helper   : constant Boolean := LHP."/=" (H_Mask, 0);
         Sc_Cnt      : constant Unsigned_64 := (if Is_Helper then 0 else Request.words (3));
         Bound_Owner : constant Unsigned_64 := (if Is_Helper then Request.words (3) else 0);
         Need_Bytes  : constant Unsigned_64 :=
           Unsigned_64 (S_P.Policy_Identity_Bytes)
           + Sc_Cnt * Unsigned_64 (S_P.Policy_Scope_Entry_Bytes);
         Address     : System.Address := System.Null_Address;
         Mapped      : Unsigned_64 := 0;
         Loan        : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
         Acquired    : Boolean := False;
      begin
         if Client_PID = 0
           or else Shift_Right (Request.words (2), 16) /= 0
           or else Id_Len not in 1 .. Unsigned_64 (S_P.Maximum_Identity_Bytes)
           or else not LHP.Valid_Protocol_Mask (H_Mask)
           or else (Is_Helper and then Bound_Owner = Client_PID)
           or else Sc_Cnt > Unsigned_64 (S_P.Maximum_Scopes_Per_Process)
           or else Need_Bytes > 4_096
         then
            Refuse (S_P.Malformed_Request);
            return;
         end if;
         CuBit.Memory_Loans.Map_Offered
           (From, Need_Bytes, Writable => False, Mem => Loan, Base => Address,
            Mapped_Bytes => Mapped, OK => Acquired);
         if not Acquired then
            Refuse (S_P.Malformed_Request);
            return;
         end if;
         declare
            Raw_Loan : constant Byte_Seq (0 .. N32 (Need_Bytes) - 1)
              with Import, Address => Address;
            Copy_Buf : Byte_Seq (0 .. N32 (Need_Bytes) - 1) := Raw_Loan;
            Pkg_ID   : SIP.Identity_String;
            Scopes   : SIP.Scope_Array := [others => SIP.Empty_Scope];
            Dec_OK   : Boolean := False;
            Reg_OK   : Boolean := False;
         begin
            CuBit.Memory_Loans.Close_Mapped (Loan);
            SWC.Decode_Process_Identity
              (Raw         => Copy_Buf,
               Id_Len_In   => Natural (Id_Len),
               Scope_Count => Natural (Sc_Cnt),
               Pkg_ID      => Pkg_ID,
               Scopes      => Scopes,
               OK          => Dec_OK);
            Secrets_Vault.Zeroize (Copy_Buf);
            if not Dec_OK then
               Refuse (S_P.Malformed_Request);
               return;
            end if;
            SIP.Register_Process
              (T                 => Proc_Table,
               PID               => Client_PID,
               Domain_Word       => Dom_Word,
               Pkg_ID            => Pkg_ID,
               Scopes            => Scopes,
               Count             => Natural (Sc_Cnt),
               OK                => Reg_OK,
               Helper_Proto_Mask => H_Mask,
               Bound_Owner_PID   => Bound_Owner);
            if not Reg_OK then
               Refuse (S_P.Full);
            else
               Send_Current (S_P.Reply_OK, 0);
            end if;
         end;
      end;
   end Handle_Policy_Op;

   --  HOTSWAP-001.5: Strictly encrypted-at-rest-only secrets.svc live replacement.
   --  SECURITY INVARIANT: No plaintext secret, no vault Master_Key, no builder
   --  private key, and no wrapped key blob EVER leaves secrets.svc or enters
   --  any handoff capsule / IPC register / procmgr memory. Before retiring,
   --  secrets.svc flushes any dirty unlocked tiers to encrypted-at-rest CBVT
   --  storage on disk (FIPS AES-256-GCM) and zeroizes all in-RAM key material.
   package SHA  renames Service_Handoff_ABI;
   package SECA renames Secrets_Handoff_ABI;
   package MO   renames CuBit.Handles.Memory_Objects;
   package HIPC renames CuBit.Handles.IPC;

   Handoff_Phase   : SHA.Handoff_Phase := SHA.Phase_Running;
   Handoff_Gen     : Unsigned_64 := 0;
   Handoff_Capsule : MO.Memory := MO.No_Memory;
   Handoff_Exit    : Boolean := False;

   procedure Close_Handoff_Capsule (Revoke_Object : Boolean := True) is
      Ignore_Rev : Memory_Object_ABI.Outcome;
      Ignore_Cls : Boolean;
   begin
      if MO.Valid (Handoff_Capsule) then
         if Revoke_Object then
            Ignore_Rev := MO.Revoke (Handoff_Capsule);
         end if;
         Ignore_Cls := MO.Close (Handoff_Capsule);
         Handoff_Capsule := MO.No_Memory;
      end if;
   end Close_Handoff_Capsule;

   procedure Flush_All_Encrypted_At_Rest (All_OK : out Boolean) is
      Ignored : Boolean;
   begin
      All_OK := True;
      for T in Secrets_Vault.Vault_Tier loop
         if System_Tiers (T).Table /= null and then not System_Tiers (T).Seal.Locked then
            if not Persist_Vault (System_Tiers (T).Table.all, System_Tiers (T).Seal) then
               All_OK := False;
            end if;
            if System_Tiers (T).Seal.Builder /= null and then System_Tiers (T).Seal.Builder.Present then
               Ignored := Persist_Builder (System_Tiers (T).Seal);
               if not Ignored then All_OK := False; end if;
            end if;
         end if;
      end loop;
      for V in Vault_Index loop
         if Vault_Used (V) then
            for T in Secrets_Vault.Vault_Tier loop
               if Domain_Tiers (V) (T).Table /= null and then not Domain_Tiers (V) (T).Seal.Locked then
                  if not Persist_Vault (Domain_Tiers (V) (T).Table.all, Domain_Tiers (V) (T).Seal) then
                     All_OK := False;
                  end if;
                  if Domain_Tiers (V) (T).Seal.Builder /= null and then Domain_Tiers (V) (T).Seal.Builder.Present then
                     Ignored := Persist_Builder (Domain_Tiers (V) (T).Seal);
                     if not Ignored then All_OK := False; end if;
                  end if;
               end if;
            end loop;
         end if;
      end loop;
   end Flush_All_Encrypted_At_Rest;

   procedure Lock_And_Zeroize_All is
   begin
      SIP.Clear_Step_Up (Active_Step_Up);
      for T in Secrets_Vault.Vault_Tier loop
         Lock_Tier_Store (System_Tiers (T));
      end loop;
      for V in Vault_Index loop
         if Vault_Used (V) then
            for T in Secrets_Vault.Vault_Tier loop
               Lock_Tier_Store (Domain_Tiers (V) (T));
            end loop;
         end if;
      end loop;
   end Lock_And_Zeroize_All;

   procedure Quiesce_And_Zeroize_On_Stop is
      Flush_OK : Boolean := False;
      pragma Warnings (Off, Flush_OK);
   begin
      Flush_All_Encrypted_At_Rest (Flush_OK);
      Lock_And_Zeroize_All;
   end Quiesce_And_Zeroize_On_Stop;

   procedure Handle_Handoff (Sender : Process_ID; Req : Message) is
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome;
      Handoff_Reply_OK  : constant Unsigned_32 := 16#F000#;
      Handoff_Reply_Err : constant Unsigned_32 := 16#F001#;

      procedure Reply_H (OK : Boolean; W0 : Unsigned_64 := 0; W1 : Unsigned_64 := 0; W2 : Unsigned_64 := 0) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then Handoff_Reply_OK else Handoff_Reply_Err),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words := [0 => W0, 1 => W1, 2 => W2, 3 => 0];
         Ignore := reply (Sender, Ans);
      end Reply_H;
   begin
      if Sender = No_Process
        or else Req.senderDomain /= DI.System_Domain
        or else Sender /= Registered_Driver (DRIVER_PROCMGR)
      then
         Reply_H (False);
         return;
      end if;

      if Req.tag.label = SHA.Op_Handoff_Export then
         declare
            Quiesced    : Boolean := False;
            Flush_OK    : Boolean := False;
            Entry_Cnt   : Natural := 0;
            Grant_Cnt   : Natural := 0;
            Off_Meta    : constant Natural := SHA.Header_Bytes + 2 * SHA.Section_Entry_Bytes;
            Off_Grants  : constant Natural := Off_Meta + SECA.Vault_Meta_Bytes;
            Grants_Len  : Natural := 0;
            Total_Bytes : Natural := 0;
            Pages_Need  : Memory_Object_ABI.Page_Count := 1;
            Cap         : MO.Memory := MO.No_Memory;
            Map_Addr    : System.Address := System.Null_Address;
            MO_St       : Memory_Object_ABI.Outcome;
            Ignore_MO   : Memory_Object_ABI.Outcome;
            Ignore_Cl   : Boolean;
         begin
            if not SHA.Admits_Mutations (Handoff_Phase) then
               Reply_H (False);
               return;
            end if;
            SHA.Enter_Quiesced_Standby (Handoff_Phase, Quiesced);
            if not Quiesced then
               Reply_H (False);
               return;
            end if;
            Close_Handoff_Capsule (Revoke_Object => True);

            --  Flush any dirty unlocked tiers to encrypted-at-rest CBVT files on disk.
            --  ZERO secret values and ZERO key material ever enter the handoff capsule!
            Flush_All_Encrypted_At_Rest (Flush_OK);
            if not Flush_OK then
               SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
               Reply_H (False);
               return;
            end if;

            for I in Secret_Index loop
               if Secrets (I).Used then
                  if Secrets (I).Stored then
                     Entry_Cnt := Entry_Cnt + 1;
                  end if;
                  if Secrets (I).Holder_ID.Len > 0 and then Secrets (I).Name_Length > 0
                    and then Grant_Cnt < SECA.Max_Grants
                  then
                     Grant_Cnt := Grant_Cnt + 1;
                  end if;
               end if;
            end loop;

            Grants_Len  := Grant_Cnt * SECA.Grant_Record_Bytes;
            Total_Bytes := Off_Grants + ((Grants_Len + 7) / 8) * 8;
            Pages_Need  := Memory_Object_ABI.Page_Count ((Total_Bytes + 4095) / 4096);
            MO_St := MO.Create (MO.Own_Process, Pages_Need, Writable => True, Item => Cap, Grant => True);
            if MO_St /= Memory_Object_ABI.Done then
               SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
               Reply_H (False);
               return;
            end if;
            MO_St := MO.Map (Cap, Writable => True, Address => Map_Addr);
            if MO_St /= Memory_Object_ABI.Done or else System."=" (Map_Addr, System.Null_Address) then
               Ignore_Cl := MO.Close (Cap);
               SHA.Resume_From_Standby (Handoff_Phase, Quiesced);
               Reply_H (False);
               return;
            end if;

            declare
               Buf  : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr  : SHA.Capsule_Header :=
                 (Magic         => SHA.Capsule_Magic,
                  ABI_Major_Ver => SHA.ABI_Major,
                  ABI_Minor_Ver => SHA.ABI_Minor,
                  Service_Kind  => SHA.Service_Secrets,
                  Digest_Alg    => SHA.Digest_Alg_SHA384,
                  Flags         => 0,
                  Generation    => Handoff_Gen + 1,
                  Total_Bytes   => Unsigned_64 (Total_Bytes),
                  Section_Count => 2,
                  Dir_Offset    => SHA.Header_Bytes,
                  Source_PID    => 0,
                  Timestamp_Ms  => CuBit.Monotonic.Milliseconds,
                  Digest        => SHA.Zero_Digest);
               Meta : constant SECA.Vault_Meta :=
                 (Flags            => SECA.Vault_Flag_At_Rest_Only or SECA.Vault_Flag_TPM2_Policy,
                  Cipher_Alg       => SECA.Cipher_AES_256_GCM,
                  KDF_Alg          => SECA.KDF_PBKDF2_HMAC_SHA384,
                  Entry_Count      => Unsigned_32 (Entry_Cnt),
                  Grant_Count      => Unsigned_32 (Grant_Cnt),
                  Session_Epoch    => Handoff_Gen + 1,
                  Vault_Generation => System_Tiers (Secrets_Vault.Tier_System).Seal.Generation,
                  Flush_Time_Ms    => CuBit.Monotonic.Milliseconds,
                  Vault_Digest_Lo  => 0);
               G_Pos   : Natural := Off_Grants;
               Written : Natural := 0;
               Copy    : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig     : SPARKTLSCrypto.Hashing.SHA384.Digest;
            begin
               Buf := [others => 0];
               SHA.Encode_Section_Entry
                 (Buf, 0, (Kind => SECA.Sec_Secrets_Vault_Meta, Version => SECA.Section_Version_V1, Flags => 0,
                           Offset => Unsigned_64 (Off_Meta), Length => Unsigned_64 (SECA.Vault_Meta_Bytes)));
               SHA.Encode_Section_Entry
                 (Buf, 1, (Kind => SECA.Sec_Secrets_Grants, Version => SECA.Section_Version_V1, Flags => 0,
                           Offset => Unsigned_64 (Off_Grants), Length => Unsigned_64 (Grants_Len)));
               SECA.Encode_Vault_Meta (Buf, Off_Meta, Meta);
               for I in Secret_Index loop
                  exit when Written >= Grant_Cnt;
                  if Secrets (I).Used and then Secrets (I).Holder_ID.Len > 0 and then Secrets (I).Name_Length > 0 then
                     declare
                        G : SECA.Grant_Record :=
                          (Holder_Role => Unsigned_32 (Metadata_Role_Hint (Secrets (I).Holder_ID) and 16#FFFF_FFFF#),
                           Flags       => (if Secrets (I).Use_Revoked then 1 else 0),
                           Name_Length => Natural'Min (Secrets (I).Name_Length, SECA.Max_Secret_Name_Bytes),
                           Name        => [others => ' ']);
                     begin
                        G.Name (1 .. G.Name_Length) := Secrets (I).Name (1 .. G.Name_Length);
                        SECA.Encode_Grant_Record (Buf, G_Pos, G);
                        G_Pos := G_Pos + SECA.Grant_Record_Bytes;
                        Written := Written + 1;
                     end;
                  end if;
               end loop;
               SHA.Encode_Header (Buf, Hdr);
               for I in 0 .. Total_Bytes - 1 loop
                  Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
               end loop;
               SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
               for I in SHA.Digest_Index loop
                  Hdr.Digest (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
               end loop;
               SHA.Encode_Header (Buf, Hdr);
            end;

            Ignore_MO := MO.Unmap (Cap);
            Handoff_Capsule := Cap;
            Handoff_Gen := Handoff_Gen + 1;

            declare
               Rep : Message := NULL_MESSAGE;
               Res : HIPC.Reply_Result;
               pragma Unreferenced (Res);
            begin
               Rep.tag := (label => Handoff_Reply_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
               Rep.words := [0 => Unsigned_64 (Total_Bytes), 1 => Unsigned_64 (Grant_Cnt),
                             2 => Unsigned_64 (SECA.Vault_Flag_At_Rest_Only), 3 => 0];
               Res := HIPC.Reply_With
                 (Sender, Rep, [1 => HIPC.Copied (MO.Copy (Cap, (Read => True, Grant => True, others => False)))]);
            end;
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Adopt then
         declare
            Cap_Bytes : constant Unsigned_64 := Req.words (0);
            Rec       : constant HIPC.Received_Handles := HIPC.Take_Offered (Sender, 1);
            Acc       : HIPC.Accepted_Memory;
            Cap       : MO.Memory := MO.No_Memory;
            Map_Addr  : System.Address := System.Null_Address;
            MO_St     : Memory_Object_ABI.Outcome;
            Ignore_MO : Memory_Object_ABI.Outcome;
            Ignore_Cl : Boolean;
            Adopted   : Boolean := False;
            Grants_N  : Unsigned_64 := 0;
            Flags_W   : Unsigned_64 := 0;
         begin
            if Rec.Count = 1 and then Cap_Bytes >= SHA.Header_Bytes and then Cap_Bytes <= 65_536 then
               Acc := HIPC.Accept_Memory (HIPC.Carried_At (Rec, 1));
               if Acc.OK then
                  Cap := Acc.Value;
                  MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
                  if MO_St = Memory_Object_ABI.Done and then not System."=" (Map_Addr, System.Null_Address) then
                     declare
                        Total_N  : constant Natural := Natural (Cap_Bytes);
                        Buf      : SHA.Byte_Buffer (0 .. Total_N - 1) with Import, Address => Map_Addr;
                        Hdr      : SHA.Capsule_Header;
                        Dir      : SHA.Section_Directory;
                        St       : SHA.Decode_Status;
                        Copy     : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_N - 1));
                        Dig      : SPARKTLSCrypto.Hashing.SHA384.Digest;
                        Calc     : SHA.Digest_Bytes;
                        Meta     : SECA.Vault_Meta;
                        Has_Meta : Boolean := False;
                        Grants   : SECA.Grant_Array (1 .. SECA.Max_Grants) := [others => <>];
                        G_Cnt    : Natural := 0;
                        Sec_OK   : Boolean := True;
                     begin
                        SHA.Decode_Header (Buf, Hdr, St);
                        if St = SHA.Status_OK and then Hdr.Service_Kind = SHA.Service_Secrets
                          and then Hdr.Total_Bytes = Cap_Bytes
                        then
                           for I in 0 .. Total_N - 1 loop
                              if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                                 Copy (SPARKNaCl.N32 (I)) := 0;
                              else
                                 Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                              end if;
                           end loop;
                           SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy);
                           for I in SHA.Digest_Index loop
                              Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                           end loop;
                           if SHA.Digests_Equal (Hdr.Digest, Calc) then
                              SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, St);
                              if St = SHA.Status_OK then
                                 for S_I in 0 .. Natural (Hdr.Section_Count) - 1 loop
                                    declare
                                       Ent : SHA.Section_Entry renames Dir (S_I);
                                       Off : constant Natural := Natural (Ent.Offset);
                                       Len : constant Natural := Natural (Ent.Length);
                                       Dec_OK : Boolean;
                                    begin
                                       if not SECA.Is_Allowed_Section_Kind (Ent.Kind) then
                                          Sec_OK := False;
                                       elsif Ent.Kind = SECA.Sec_Secrets_Vault_Meta
                                         and then Len >= SECA.Vault_Meta_Bytes
                                       then
                                          SECA.Decode_Vault_Meta (Buf, Off, Meta, Dec_OK);
                                          Has_Meta := Dec_OK;
                                       elsif Ent.Kind = SECA.Sec_Secrets_Grants then
                                          G_Cnt := Natural'Min (Len / SECA.Grant_Record_Bytes, SECA.Max_Grants);
                                          for K in 1 .. G_Cnt loop
                                             SECA.Decode_Grant_Record
                                               (Buf, Off + (K - 1) * SECA.Grant_Record_Bytes, Grants (K), Dec_OK);
                                             if not Dec_OK then Sec_OK := False; end if;
                                          end loop;
                                       else
                                          Sec_OK := False;
                                       end if;
                                    end;
                                 end loop;

                                 if Has_Meta and then Sec_OK
                                   and then SECA.Vault_Handoff_Safe (Meta, Grants (1 .. G_Cnt))
                                 then
                                    --  Enforce locked state: zero plaintext secrets or master keys
                                    --  are ever loaded from a handoff capsule! Vault reloads strictly
                                    --  from encrypted-at-rest CBVT storage on disk.
                                    Lock_And_Zeroize_All;
                                    if Meta.Vault_Generation > System_Tiers (Secrets_Vault.Tier_System).Seal.Revocation_Floor then
                                       System_Tiers (Secrets_Vault.Tier_System).Seal.Revocation_Floor :=
                                         Meta.Vault_Generation;
                                    end if;
                                    for K in 1 .. G_Cnt loop
                                       declare
                                          Nm  : constant String := Grants (K).Name (1 .. Grants (K).Name_Length);
                                          Idx : constant Natural := Entry_For (Nm);
                                       begin
                                          if Idx /= 0 then
                                             if Grants (K).Holder_Role = Unsigned_32 (CuBit.Llm_Protocol.Service_Role) then
                                                Secrets (Idx).Holder_ID := SIP.Make_Identity ("com.cubit.llm");
                                             end if;
                                             Secrets (Idx).Use_Revoked := (Grants (K).Flags and 1) /= 0;
                                          end if;
                                       end;
                                    end loop;
                                    Handoff_Gen := Hdr.Generation;
                                    Handoff_Phase := SHA.Phase_Running;
                                    Grants_N := Unsigned_64 (G_Cnt);
                                    Flags_W  := Unsigned_64 (Meta.Flags);
                                    Adopted  := True;
                                    CuBit.Log.Info
                                      ("secrets: HOTSWAP-001.5 adopted encrypted-at-rest-only SHA-384 capsule (grants=" &
                                       Image (Grants_N) & ", locked=true, zero-key-transfer)");
                                 end if;
                              end if;
                           end if;
                        end if;
                     end;
                     Ignore_MO := MO.Unmap (Cap);
                  end if;
                  Ignore_Cl := MO.Close (Cap);
               end if;
            end if;
            Reply_H (Adopted, Grants_N, Flags_W, Handoff_Gen);
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Resume then
         declare
            OK : Boolean := False;
         begin
            SHA.Resume_From_Standby (Handoff_Phase, OK);
            Close_Handoff_Capsule (Revoke_Object => False);
            Reply_H (OK, Handoff_Gen, 0, 0);
         end;

      elsif Req.tag.label = SHA.Op_Handoff_Commit then
         declare
            OK       : Boolean := False;
            Flush_OK : Boolean := False;
            pragma Warnings (Off, Flush_OK);
         begin
            SHA.Commit_Cutover (Handoff_Phase, OK);
            --  Do NOT revoke Handoff_Capsule (procmgr adopted the non-secret
            --  metadata capsule for successor), and flush + zeroize EVERY
            --  master key, builder key, and plaintext secret in RAM before exit!
            Close_Handoff_Capsule (Revoke_Object => False);
            if OK then
               Flush_All_Encrypted_At_Rest (Flush_OK);
               Lock_And_Zeroize_All;
               Handoff_Exit := True;
            end if;
            Reply_H (OK, Handoff_Gen, 0, 0);
         end;
      end if;
   end Handle_Handoff;

   procedure Try_Auto_Unlock_TPM_System_Tier is
      Store     : Tier_Store renames System_Tiers (Secrets_Vault.Tier_System);
      State     : Seal_State renames Store.Seal;
      IKM       : Byte_Seq (0 .. 31) := [others => 0];
      NV_Floor  : Unsigned_64;
      Min_Gen   : Unsigned_64;
      Blob_Len  : N32 := 0;
      Found, OK : Boolean := False;
      Unwrapped : Boolean := False;
      Hdr       : Secrets_Vault.Envelope_Header;
      V_St      : Secrets_Vault.Seal_Status := Secrets_Vault.Authentication_Failed;
      KEK, MK   : Secrets_Vault.Vault_Key := [others => 0];
      KEK_OK    : Boolean := False;
      Plain_Len : N32 := 0;
   begin
      if not (TPM_Available and then HW_Loan_Ready and then FS_Available
              and then RBG_Ready and then State.Locked)
      then
         return;
      end if;
      Load_HW_Meta (State);
      if not State.HW_Meta.TPM_Active
        or else State.HW_Meta.TPM_Priv_Len not in 1 .. TP.Max_Sealed_Blob_Bytes
        or else State.HW_Meta.TPM_Pub_Len not in 1 .. TP.Max_Sealed_Blob_Bytes
      then
         return;
      end if;

      declare
         Msg : Message := NULL_MESSAGE;
         DL  : Unsigned_64;
         Tag : MessageTag;
         PrL : constant Natural := State.HW_Meta.TPM_Priv_Len;
         PuL : constant Natural := State.HW_Meta.TPM_Pub_Len;
      begin
         CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
         declare
            Page : array (0 .. 4_095) of Unsigned_8 with Import, Address => HW_Loan.Base;
         begin
            for I in 0 .. PrL - 1 loop
               Page (I) := State.HW_Meta.TPM_Priv (I);
            end loop;
            for I in 0 .. PuL - 1 loop
               Page (PrL + I) := State.HW_Meta.TPM_Pub (I);
            end loop;
         end;
         Msg.tag   := (label => TP.Op_Unseal_Secret, length => 3,
                       protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [Unsigned_64 (PrL), Unsigned_64 (PuL),
                       (if State.HW_Meta.TPM_Use_PCR11 then 1 else 0), 0];
         DL  := CuBit.Deadlines.Kernel_Word
           (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 5_000));
         Tag := CuBit.Memory_Loans.Call_Lending
           (TPM_Endpoint, Msg, HW_Loan, Writable => True, Deadline => DL);
         CuBit.Memory_Loans.Revoke_Peers (HW_Loan);
         if Ending_Of (Tag) /= Call_Answered or else Tag.label /= TP.Reply_OK
           or else Msg.words (0) /= 32
         then
            CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
            CuBit.Log.Warning ("secrets: TPM 2.0 auto-unlock of Tier_System skipped (PCR/unseal declined)");
            return;
         end if;
         declare
            Page : array (0 .. 4_095) of Unsigned_8 with Import, Address => HW_Loan.Base;
         begin
            for I in 0 .. 31 loop
               IKM (N32 (I)) := Byte (Page (I));
            end loop;
         end;
         CuBit.Secure_Zero.Wipe_Span (HW_Loan.Base, 4_096);
      end;

      NV_Floor := TPM_NV_Read_Floor (State.Tier, State.Domain_Word);
      Min_Gen  := Unsigned_64'Max (State.Generation, NV_Floor);
      Read_Vault_File
        (CBVT_Path ("tier", State.Tier, State.Domain_Word, Backup => False),
         Blob_Scratch.all, Blob_Len, Found, OK);
      if OK and then Found and then Blob_Len > 0 then
         Secrets_Vault.Inspect_Header_V2 (Blob_Scratch.all (0 .. Blob_Len - 1), Hdr, V_St);
         if V_St = Secrets_Vault.OK and then Hdr.Domain_Word = State.Domain_Word
           and then Hdr.Tier = State.Tier
           and then Hdr.Kind = Secrets_Vault.Payload_Vault_Table
           and then Hdr.Generation >= Min_Gen
         then
            for S in 1 .. Hdr.Slot_Total loop
               if Hdr.Slots (S).Active and then Hdr.Slots (S).Kind = Secrets_Vault.Slot_TPM_Boot then
                  Derive_Slot_KEK
                    (Hdr.Slots (S).Algo, IKM, Hdr.Slots (S).Salt, Hdr.Slots (S).Iterations,
                     State.Domain_Word, State.Tier, KEK, KEK_OK);
                  if KEK_OK then
                     Secrets_Vault.Unwrap_Master_Key
                       (Hdr.Slots (S), KEK, State.Domain_Word, State.Tier, MK, V_St);
                     Secrets_Vault.Zeroize (KEK);
                     if V_St = Secrets_Vault.OK then
                        Unwrapped := True; exit;
                     end if;
                  end if;
               end if;
            end loop;
         end if;
      end if;
      Secrets_Vault.Zeroize (IKM);

      if not Unwrapped then
         Secrets_Vault.Zeroize (MK);
         Secrets_Vault.Zeroize (Blob_Scratch.all);
         return;
      end if;

      Ensure_Tier_Table (Store);
      Secrets_Vault.Unseal_V2
        (Blob_Scratch.all (0 .. Blob_Len - 1), State.Domain_Word, State.Tier,
         Min_Gen, MK, Plain_Scratch.all, Plain_Len, Hdr, V_St,
         Expected_Kind => Secrets_Vault.Payload_Vault_Table);
      Secrets_Vault.Zeroize (Blob_Scratch.all);
      if V_St = Secrets_Vault.OK
        and then Deserialize_Table (Plain_Scratch.all, Plain_Len, Store.Table.all, State)
      then
         State.Persistence_Enabled   := True;
         State.Locked                := False;
         State.Missing_Blob_Tamper   := False;
         State.Require_Hardware_Only := Hdr.Require_Hardware_Only;
         State.Generation            := Unsigned_64'Max (Min_Gen, Hdr.Generation);
         State.Slots                 := Hdr.Slots;
         State.Master_Key            := MK;
         Load_Builder_If_Present (State);
         CuBit.Log.Info ("secrets: auto-unlocked Tier_System via TPM 2.0 Slot_TPM_Boot");
      end if;
      Secrets_Vault.Zeroize (MK);
      Secrets_Vault.Zeroize (Plain_Scratch.all);
   end Try_Auto_Unlock_TPM_System_Tier;

   procedure Handle_Secrets_Handoff
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
   begin
      Client_Now := From;
      Handle_Handoff (From, Request);
      if Handoff_Exit then
         Done := True;
      end if;
   end Handle_Secrets_Handoff;

   function Dispatch_Handoff
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean) return Boolean
   is
   begin
      if Request.tag.label in SHA.Op_Handoff_Export | SHA.Op_Handoff_Adopt
                            | SHA.Op_Handoff_Resume | SHA.Op_Handoff_Commit
      then
         Handle_Secrets_Handoff (From, Request, Done);
         return True;
      end if;
      return False;
   end Dispatch_Handoff;

   procedure Dispatch_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Client_Now := From;
      --  SEC-029.7 C3 / SEC-029.8: Strictly confine Secrets_Login_Helper_Tag at
      --  the top of dispatch to Login Helper secret fetch operations ONLY!
      if Request.authorityTag = LHP.Secrets_Login_Helper_Tag then
         if Request.tag.label = LHP.Fetch_Secret_For_Login_Operation
           or else Request.tag.label = LHP.Fetch_Secret_For_SSH_Sign_Operation
         then
            Serve (From, Request);
         else
            Refuse (S_P.Not_Granted);
         end if;
      else
         case Request.tag.label is
            when S_P.Store_Operation | S_P.Forget_Operation | S_P.Status_Operation |
                 S_P.Use_Operation | S_P.Revoke_Use_Operation |
                 S_P.Unlock_Vault_Operation | S_P.Lock_Vault_Operation |
                 S_P.Vault_Info_Operation | S_P.Enroll_Slot_Operation |
                 S_P.Revoke_Slot_Operation | S_P.List_Metadata_Operation |
                 S_P.Init_Builder_Key_Operation | S_P.Get_Builder_Certs_Operation |
                 S_P.Sign_Program_Operation | S_P.Enroll_Scoped_Signer_Operation |
                 S_P.Unlock_TPM_Policy_Operation |
                 LHP.Fetch_Secret_For_Login_Operation |
                 LHP.Fetch_Secret_For_SSH_Sign_Operation |
                 S_P.Set_Egress_Targets_Operation |
                 S_P.Step_Up_Authenticate_Operation | S_P.Reveal_Once_Operation |
                 S_P.Export_Backup_Operation | S_P.Import_Backup_Operation |
                 S_P.Store_For_App_Operation |
                 S_P.Enroll_HW_Factor_Operation | S_P.Unlock_HW_Factor_Operation =>
               Serve (From, Request);
            when S_P.Export_Install_Seed_Operation =>
               Handle_Export_Install_Seed (From, Request);
            when S_P.Identify_Process_Operation =>
               Handle_Identify_Process (From, Request);
            when S_P.Set_Process_Identity_Operation | S_P.Revoke_Process_Operation
               | S_P.Export_Login_Attestation_Key_Operation =>
               Handle_Policy_Op (From, Request);
            when DCA.Op_Set_Domain_Ceiling | DCA.Op_Freeze_Domain |
                 DCA.Op_Unfreeze_Domain | DCA.Op_Revoke_Domain =>
               Handle_Domain_Control (From, Request);
            when others =>
               Refuse (S_P.Malformed_Request);
         end case;
      end if;
   end Dispatch_Request;

   package Secrets_Service is new CuBit.Foundation.Service
     (Service_Role              => F.Role_ID (S_P.Service_Role),
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Handle_Request            => Dispatch_Request,
      Quiesce                   => Quiesce_And_Zeroize_On_Stop,
      Handle_Handoff            => Dispatch_Handoff);

   Ignore : Unsigned_64;
   Loan_OK : Boolean;
   pragma Unreferenced (Ignore);
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.On_Stop (Quiesce_And_Zeroize_On_Stop'Unrestricted_Access);
   SPARKTLS.RBG.Init (RBG_Ready);
   if not RBG_Ready then
      CuBit.Log.Warning ("secrets: FIPS DRBG/integrity self-test failed; persistence disabled");
   end if;
   if Startup.Tpm.Present then
      TPM_Endpoint := Startup.Tpm.Value;
      declare
         St_Msg : Message :=
           (tag => (label => TP.Op_Status, length => 0,
                    protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0, words => [others => 0], senderDomain => <>);
         DL     : constant Unsigned_64 := CuBit.Deadlines.Kernel_Word
           (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 3_000));
         Tag    : constant MessageTag := capCall (TPM_Endpoint, St_Msg, DL);
      begin
         if Ending_Of (Tag) = Call_Answered and then Tag.label = TP.Reply_OK
           and then (St_Msg.words (0) and TP.Flag_Present) /= 0
         then
            TPM_Available         := True;
            TPM_PCR_Policy_Active := (St_Msg.words (0) and TP.Flag_PCR_Policy_Bound) /= 0;
            CuBit.Log.Info
              ("secrets: TPM 2.0 "
               & (if TPM_PCR_Policy_Active then "PCR-bound " else "")
               & "anti-rollback & sealing ACTIVE (via Ring-3 tpm.drv)");
         else
            CuBit.Log.Info ("secrets: TPM 2.0 absent — degraded anti-rollback mode");
         end if;
      end;
   end if;
   if Startup.Filesystem.Present then
      FS_Endpoint := Startup.Filesystem.Value;
      CuBit.Memory_Loans.Create_Mapped (FS_Buf_Pages, FS_Loan, Loan_OK);
      if Loan_OK then
         FS_Buf_Addr := FS_Loan.Base;
         FS_Available := True;
         Apply_Persisted_Lock_State (System_Tiers (Secrets_Vault.Tier_System));
         Apply_Persisted_Lock_State (System_Tiers (Secrets_Vault.Tier_Vault));
      end if;
   end if;
   if Startup.Hwkey.Present then
      HWKey_Endpoint  := Startup.Hwkey.Value;
      HWKey_Available := True;
   end if;
   if TPM_Available or else HWKey_Available then
      declare
         H_OK : Boolean := False;
      begin
         CuBit.Memory_Loans.Create_Mapped (1, HW_Loan, H_OK);
         HW_Loan_Ready := H_OK;
      end;
   end if;
   Try_Auto_Unlock_TPM_System_Tier;
   CuBit.Log.Info
     ("secrets: starting (v0.5: SEC-029.7 Login Helper + RAM-shielded CBVT v3 ready=" &
      (if FS_Available and then RBG_Ready then "yes" else "no") & ")");

   declare
      procedure Install_Startup_Grant
        (Granted     : String;
         Holder      : SIP.Identity_String;
         Target_Spec : String;
         PMask       : LHP.Protocol_Mask)
      is
         Index       : Natural;
         Colon_Idx   : Natural := 0;
         Port_Acc    : Natural := 0;
         Port_OK     : Boolean := False;
      begin
         if Granted'Length = 0 then
            return;
         elsif not S_P.Valid_Name (Granted) then
            CuBit.Log.Warning ("secrets: the granted secret's name is invalid; no grant");
            return;
         end if;
         Index := Entry_For (Granted);
         if Index = 0 then
            return;
         end if;
         Secrets (Index).Holder_ID := Holder;
         for I in reverse Target_Spec'Range loop
            if Target_Spec (I) = ':' then
               Colon_Idx := I;
               exit;
            end if;
         end loop;
         if Colon_Idx > Target_Spec'First and then Colon_Idx < Target_Spec'Last then
            Port_OK := True;
            for I in Colon_Idx + 1 .. Target_Spec'Last loop
               if Target_Spec (I) in '0' .. '9' and then Port_Acc < 70_000 then
                  Port_Acc := Port_Acc * 10 + (Character'Pos (Target_Spec (I)) - Character'Pos ('0'));
               else
                  Port_OK := False;
                  exit;
               end if;
            end loop;
            declare
               Host_Str : constant String := Target_Spec (Target_Spec'First .. Colon_Idx - 1);
            begin
               if Port_OK and then Port_Acc in 1 .. 65_535
                 and then Host_Str'Length in 1 .. SIP.Max_Peer_Len
                 and then S_P.Valid_Peer (Host_Str)
               then
                  Secrets (Index).Targets := [others => SIP.Empty_Target];
                  Secrets (Index).Targets (1).Active         := True;
                  Secrets (Index).Targets (1).Transport_Role :=
                    Unsigned_32 (CuBit.TLS_Protocol.Service_Role);
                  Secrets (Index).Targets (1).Port           := Unsigned_16 (Port_Acc);
                  Secrets (Index).Targets (1).Proto_Mask     := PMask;
                  Secrets (Index).Targets (1).Peer_Len       := Host_Str'Length;
                  Secrets (Index).Targets (1).Peer (1 .. Host_Str'Length) := Host_Str;
                  Secrets (Index).Target_Count := 1;
               end if;
            end;
         end if;
         CuBit.Log.Info ("secrets: " & Granted & " may be used by " &
                         Holder.Data (1 .. Holder.Len));
      end Install_Startup_Grant;
   begin
      Install_Startup_Grant
        (CuBit.Canonical_Readers.Image (Parameters.Value.grant.secret),
         Holder_Identity_Of (Parameters.Value.grant.holder),
         CuBit.Canonical_Readers.Image (Parameters.Value.grant.target),
         Protocol_Mask_Of (Parameters.Value.grant.protocol));
      Install_Startup_Grant
        (CuBit.Canonical_Readers.Image (Parameters.Value.grant2_secret),
         Holder_Identity_Of (Parameters.Value.grant2_holder),
         CuBit.Canonical_Readers.Image (Parameters.Value.grant2_target),
         Protocol_Mask_Of (Parameters.Value.grant2_proto));
      Install_Startup_Grant
        (CuBit.Canonical_Readers.Image (Parameters.Value.grant3_secret),
         Holder_Identity_Of (Parameters.Value.grant3_holder),
         CuBit.Canonical_Readers.Image (Parameters.Value.grant3_target),
         Protocol_Mask_Of (Parameters.Value.grant3_proto));
   end;
   CuBit.Log.Info ("secrets: ready");
   Secrets_Service.Run (Startup.Registration);
end Main;
