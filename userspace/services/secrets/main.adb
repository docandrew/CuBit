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
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Log;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Monotonic;
with CuBit.Canonical_Readers;
with CuBit.Llm_Protocol;
with CuBit.Secrets_Protocol;
with CuBit.System_Facts;
with CuBit.Broker_Domains;
with CuBit.Domain_Control_IPC;
with Domain_Control_ABI;
with Domain_Identities;
with Parameters;
with Startup;
with Memory_Object_ABI;
with SPARKNaCl; use SPARKNaCl;
with SPARKNaCl.AES;
with SPARKTLS.RBG;
with SPARKTLSCrypto.AES_GCM;
with SPARKTLSCrypto.Hashing.SHA384;
with Secrets_Vault;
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
   package FS renames CuBit.Filesystems;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DI renames Domain_Identities;
   package SA renames CuBit.Signed_Admission;
   package CE renames CuBit.Certificate_Encoder;
   package SK renames CuBit.Signing_Keys;
   package PS renames CuBit.Program_Signing;
   use type DCA.Wire_Auth_Level;
   use type Secrets_Vault.Seal_Status;
   use type Secrets_Vault.KDF_Algorithm;
   use type Secrets_Vault.Vault_Tier;
   use type Secrets_Vault.Slot_Kind;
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
      Value : String (1 .. S_P.Maximum_Value_Bytes) := [others => ' '];
      Value_Length : Natural range 0 .. S_P.Maximum_Value_Bytes := 0;
      --  The registered service role that may Use it (0: none).
      Holder : Unsigned_64 := 0;
      --  For non-System domain vaults: whether Revoke_Use withdrew domain use.
      Use_Revoked : Boolean := False;
   end record;
   type Secret_Array is array (Secret_Index) of Secret;
   type Secret_Array_Access is access Secret_Array;

   --  Local developer signing key + builder certs with algorithm metadata
   --  (SIGN-001 slice 5, crypto-agile). Heap-allocated on demand per vault;
   --  private key material is zeroized on lock or domain revocation and NEVER
   --  leaves secrets.svc.
   Builder_Blob_Version : constant Unsigned_16 := 1;
   type Builder_Key_State is record
      Present  : Boolean := False;
      Suite    : S_P.Signature_Suite := S_P.ECDSA_P384_SHA384;
      Digest   : S_P.Digest_Algorithm := S_P.SHA_384;
      CA_Len   : X509.N32 := 0;
      CA_DER   : CE.Encoded_Certificate := [others => 0];
      Leaf_Len : X509.N32 := 0;
      Leaf_DER : CE.Encoded_Certificate := [others => 0];
      Leaf_Key : SK.Scalar := [others => 0];
   end record;
   type Builder_Key_Access is access Builder_Key_State;

   --  Persistence & 3-tier Safe Deposit Box state attached to each tier once
   --  unlocked via Unlock_Vault (CTX-002.2: CBVT v2 multi-keyslot + rate-limit).
   type Seal_State is record
      Persistence_Enabled   : Boolean                       := False;
      Locked                : Boolean                       := False;
      Require_Hardware_Only : Boolean                       := False;
      Tier                  : Secrets_Vault.Vault_Tier      := Secrets_Vault.Tier_Domain;
      Domain_Word           : Unsigned_64                   := 0;
      Generation            : Unsigned_64                   := 0;
      Revocation_Floor      : Unsigned_64                   := 0;
      Master_Key            : Secrets_Vault.Vault_Key       := [others => 0];
      Slots                 : Secrets_Vault.Key_Slot_Array;
      Throttle              : Secrets_Vault.Unlock_Throttle := (others => <>);
      Builder               : Builder_Key_Access            := null;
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
            Tier                  => T,
            Domain_Word           => Domain_Word,
            Generation            => 0,
            Revocation_Floor      => 0,
            Master_Key            => [others => 0],
            Slots                 => <>,
            Throttle              => (others => <>),
            Builder               => null);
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

   --  Optional filesystem persistence channel (@system/secrets/).
   FS_Available : Boolean := False;
   FS_Endpoint  : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   FS_Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   FS_Buf_Addr  : System.Address := System.Null_Address;
   FS_Buf_Pages : constant := 16;  --  64 KiB (>= Secrets_Vault.Maximum_Blob_Bytes)
   FS_Buf_Bytes : constant := FS_Buf_Pages * 4_096;
   RBG_Ready    : Boolean := False;

   function Allocate_Vault (Domain_Word : Unsigned_64) return Vault_Count is
   begin
      for I in Vault_Index loop
         if not Vault_Used (I) then
            Vault_Used (I) := True;
            Domain_Tiers (I) := Make_Tier_Set (Domain_Word, Is_System => False);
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
         Secrets_Vault.Zeroize (State.Builder.Leaf_Key);
         State.Builder.Present := False;
         State.Builder.CA_Len := 0;
         State.Builder.Leaf_Len := 0;
         State.Builder.CA_DER := [others => 0];
         State.Builder.Leaf_DER := [others => 0];
      end if;
   end Wipe_Builder_Key;

   procedure Wipe_Seal_Key (State : in out Seal_State) is
   begin
      Secrets_Vault.Zeroize (State.Master_Key);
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

   procedure Zeroize_String (Text : in out String) is
   begin
      if Text'Length > 0 then
         declare
            Overlay : Byte_Seq (0 .. N32 (Text'Length) - 1)
              with Import, Address => Text'Address;
         begin
            Secrets_Vault.Zeroize (Overlay);
         end;
      end if;
   end Zeroize_String;

   procedure Wipe (S : in out Secret) is
   begin
      Zeroize_String (S.Value);
      S.Value_Length := 0;
      S.Stored := False;
   end Wipe;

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

   --  Bit 31 distinguishes direct process-PID holders from Registered_Driver
   --  role slots (1 .. 127), avoiding collision with low PIDs while fitting
   --  cleanly inside 32-bit live-handoff Grant_Record.Holder fields.
   Process_Holder_Flag : constant Unsigned_64 := 16#8000_0000#;
   Process_Holder_Mask : constant Unsigned_64 := 16#7FFF_FFFF#;

   function Holder_For (P : Process_ID) return Unsigned_64 is
   begin
      for Role in Unsigned_64 range 1 .. 127 loop
         if Registered_Driver (Role) /= No_Process and then Registered_Driver (Role) = P then
            return Role;
         end if;
      end loop;
      return Process_Holder_Flag or (To_Word (P) and Process_Holder_Mask);
   end Holder_For;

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

   procedure Put_U64_LE (Buf : in out Byte_Seq; Pos : N32; V : Unsigned_64) is
   begin
      for K in N32 range 0 .. 7 loop
         Buf (Pos + K) := Byte (Shift_Right (V, Natural (K) * 8) and 16#FF#);
      end loop;
   end Put_U64_LE;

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

      if Sync_Backup_To_New then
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

   --  Canonical payload encoder/decoder:
   --  [count: u16 LE] { [name_len: u8][val_len: u16 LE][holder: u64 LE][flags: u8][name][val] }
   procedure Serialize_Table
     (Table  : in  Secret_Array;
      Buf    : out Byte_Seq;
      Length : out N32;
      OK     : out Boolean)
   is
      Count : Unsigned_16 := 0;
      Pos   : N32 := 2;
   begin
      Buf := [others => 0];
      Length := 0;
      OK := False;

      for I in Secret_Index loop
         if Table (I).Used and then Table (I).Stored then
            declare
               NL   : constant N32 := N32 (Table (I).Name_Length);
               VL   : constant N32 := N32 (Table (I).Value_Length);
               Need : constant N32 := 12 + NL + VL;
            begin
               if Pos + Need > Buf'Length then
                  Secrets_Vault.Zeroize (Buf);
                  return;
               end if;
               Buf (Pos) := Byte (NL);
               Put_U16_LE (Buf, Pos + 1, Unsigned_16 (VL));
               Put_U64_LE (Buf, Pos + 3, Table (I).Holder);
               Buf (Pos + 11) := (if Table (I).Use_Revoked then 1 else 0);
               Pos := Pos + 12;
               for K in 1 .. Table (I).Name_Length loop
                  Buf (Pos) := Byte (Character'Pos (Table (I).Name (K)));
                  Pos := Pos + 1;
               end loop;
               for K in 1 .. Table (I).Value_Length loop
                  Buf (Pos) := Byte (Character'Pos (Table (I).Value (K)));
                  Pos := Pos + 1;
               end loop;
               Count := Count + 1;
            end;
         end if;
      end loop;

      Put_U16_LE (Buf, 0, Count);
      Length := Pos;
      OK := True;
   end Serialize_Table;

   function Deserialize_Table
     (Buf    : Byte_Seq;
      Length : N32;
      Table  : in out Secret_Array) return Boolean
   is
      Count : Unsigned_16;
      Pos   : N32 := 2;
   begin
      if Length < 2 or else Length > Buf'Length then
         return False;
      end if;
      Count := Get_U16_LE (Buf, 0);
      if Natural (Count) > Maximum_Secrets then
         return False;
      end if;

      for Item in 1 .. Natural (Count) loop
         pragma Unreferenced (Item);
         if Pos + 12 > Length then
            return False;
         end if;
         declare
            NL     : constant Natural := Natural (Buf (Pos));
            VL     : constant Natural := Natural (Get_U16_LE (Buf, Pos + 1));
            Holder : constant Unsigned_64 := Get_U64_LE (Buf, Pos + 3);
            Flags  : constant Byte := Buf (Pos + 11);
            Name   : String (1 .. S_P.Maximum_Name_Bytes) := [others => ' '];
            Val    : String (1 .. S_P.Maximum_Value_Bytes) := [others => ' '];
            Idx    : Natural;
         begin
            Pos := Pos + 12;
            if NL not in 1 .. S_P.Maximum_Name_Bytes
              or else VL not in 1 .. S_P.Maximum_Value_Bytes
              or else Pos + N32 (NL + VL) > Length
            then
               return False;
            end if;
            for K in 1 .. NL loop
               Name (K) := Character'Val (Buf (Pos));
               Pos := Pos + 1;
            end loop;
            for K in 1 .. VL loop
               Val (K) := Character'Val (Buf (Pos));
               Pos := Pos + 1;
            end loop;
            if not S_P.Valid_Name (Name (1 .. NL)) or else not S_P.Valid_Value (Val (1 .. VL)) then
               return False;
            end if;
            Idx := Entry_For_In (Table, Name (1 .. NL));
            if Idx = 0 then
               return False;
            end if;
            Wipe (Table (Idx));
            Table (Idx).Value (1 .. VL) := Val (1 .. VL);
            Table (Idx).Value_Length := VL;
            Table (Idx).Stored := True;
            if Table (Idx).Holder = 0 then
               Table (Idx).Holder := Holder;
            end if;
            Table (Idx).Use_Revoked := (Flags and 1) /= 0;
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
      Serialize_Table (Table, Plain_Scratch.all, Plain_Len, Ser_OK);
      if not Ser_OK then
         return False;
      end if;
      if Seal_And_Write_CBVT
        ("tier", Secrets_Vault.Payload_Vault_Table, Next_Gen, Plain_Len, State, Sync_Backup_To_New)
      then
         State.Generation := Next_Gen;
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
         for I in SK.Scalar'Range loop
            Plain_Scratch (Pos) := B.Leaf_Key (I); Pos := Pos + 1;
         end loop;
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
            for I in SK.Scalar'Range loop
               State.Builder.Leaf_Key (I) := Plain_Scratch (Pos); Pos := Pos + 1;
            end loop;
            State.Builder.Present := SK.Strong (State.Builder.Leaf_Key);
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
         State.Builder.all :=
           (Present => True, Suite => Chosen_Suite, Digest => Chosen_Digest,
            CA_Len => CA_Len, CA_DER => CA_DER, Leaf_Len => Leaf_Len, Leaf_DER => Leaf_DER, Leaf_Key => Leaf_D);
         Secrets_Vault.Zeroize (Leaf_D);

         if not Persist_Builder (State) then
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
            CuBit.Memory_Loans.Close_Mapped (Loan); Refuse (S_P.Signing_Failed); return;
         end if;
         PS.Sign_Digest
           (SA.File_Length (Payload_Len), Digest_In, Kind, B.Leaf_DER (0 .. B.Leaf_Len - 1),
            1, No_Interm, B.Leaf_Key, Unix_To_Date_Time (UTC_Now), Mask,
            Trailer_Scratch.all, Trailer_Len, Sign_Res);
         Secrets_Vault.Zeroize (Mask);
         if Sign_Res /= PS.Signed or else Trailer_Len > S_P.Builder_Page_Bytes then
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

   procedure Handle_Unlock_Vault
     (From            : Process_ID;
      Request         : Message;
      Table           : in out Secret_Array;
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
         Material         : Byte_Seq (0 .. N32 (Key_Len) - 1) with Import, Address => Address;
         Blob_Len         : N32 := 0;
         File_Found, Read_OK, Unwrapped : Boolean := False;
         Hdr              : Secrets_Vault.Envelope_Header;
         V_Status         : Secrets_Vault.Seal_Status;
         KEK, MK          : Secrets_Vault.Vault_Key := [others => 0];
         KEK_OK           : Boolean := False;
         Plain_Len        : N32 := 0;
         Any_File_Existed, Unlocked_Existing, Recovered_Backup : Boolean := False;
         Primary_Gen_Seen : Unsigned_64 := State.Generation;
         Bak_Floor        : constant Unsigned_64 :=
           Unsigned_64'Max ((if State.Generation > 1 then State.Generation - 1 else 0), State.Revocation_Floor);

         procedure Fail_Unlock (Why : S_P.Refusal; Count_Failure : Boolean := False) is
         begin
            Secrets_Vault.Zeroize (MK); Secrets_Vault.Zeroize (Material);
            CuBit.Memory_Loans.Close_Mapped (Loan);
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
            if V_Status /= Secrets_Vault.OK or else not Deserialize_Table (Plain_Scratch.all, Plain_Len, Table) then
               Secrets_Vault.Zeroize (MK); Secrets_Vault.Zeroize (Plain_Scratch.all); return;
            end if;
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Primary_Gen_Seen := Unsigned_64'Max (Primary_Gen_Seen, Hdr.Generation);
            OK := True;
         end Attempt_Unseal_Loaded;

         Bad_Key, Unseal_OK : Boolean := False;
      begin
         for Try_Bak in False .. True loop
            Read_Vault_File
              (CBVT_Path ("tier", State.Tier, State.Domain_Word, Backup => Try_Bak),
               Blob_Scratch.all, Blob_Len, File_Found, Read_OK);
            if not Read_OK then
               Any_File_Existed := True;
               Secrets_Vault.Zeroize (Blob_Scratch.all);
            elsif File_Found then
               Any_File_Existed := True;
               Attempt_Unseal_Loaded ((if Try_Bak then Bak_Floor else State.Generation), Bad_Key, Unseal_OK);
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

         if Unlocked_Existing then
            Secrets_Vault.Zeroize (Material);
            CuBit.Memory_Loans.Close_Mapped (Loan);
            Secrets_Vault.Record_Unlock_Success (State.Throttle);
            State.Persistence_Enabled := True;
            State.Locked := False;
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
         else
            declare
               Slot1   : Secrets_Vault.Wrapped_Slot;
               Wrap_OK : Boolean;
               Why     : S_P.Refusal;
            begin
               if not Random_Fill (MK) then Fail_Unlock (S_P.Storage_Failed); return; end if;
               Wrap_Slot_From_Material (Material, MK, State.Domain_Word, State.Tier, Req_Algo, Req_Kind, Slot1, Why, Wrap_OK);
               CuBit.Memory_Loans.Close_Mapped (Loan);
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
            end;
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
         if V_St /= Secrets_Vault.OK or else not Deserialize_Table (Plain_Scratch.all, Plain_N, Table) then
            Secrets_Vault.Zeroize (MK);
            Secrets_Vault.Zeroize (Plain_Scratch.all);
            Refuse (S_P.Auth_Failed);
            return;
         end if;
         Secrets_Vault.Zeroize (Plain_Scratch.all);

         Secrets_Vault.Record_Unlock_Success (State.Throttle);
         State.Persistence_Enabled   := True;
         State.Locked                := False;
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
        or (if State.Require_Hardware_Only then S_P.Info_Flag_Hardware_Only else 0);
   begin
      Send_Current
        (S_P.Reply_OK, 4, Flags, Unsigned_64 (Secrets_Vault.Slot_Mask (State.Slots)),
         State.Generation, State.Throttle.Total_Failures);
   end Handle_Vault_Info;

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
         Material : Byte_Seq (0 .. N32 (Key_Len) - 1) with Import, Address => Address;
         New_Slot : Secrets_Vault.Wrapped_Slot;
         Wrap_OK  : Boolean;
         Why      : S_P.Refusal;
      begin
         Wrap_Slot_From_Material
           (Material, State.Master_Key, State.Domain_Word, State.Tier, Req_Algo, Req_Kind, New_Slot, Why, Wrap_OK);
         CuBit.Memory_Loans.Close_Mapped (Loan);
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

   procedure Handle_List_Metadata (From : Process_ID; Table : Secret_Array; State : Seal_State) is
      Address  : System.Address;
      Loan     : CuBit.Handles.Memory_Objects.Memory;
      Acquired : Boolean;
   begin
      if State.Locked then Refuse (S_P.Vault_Locked); return; end if;
      Map_Client_Loan (From, 4_096, Loan, Address, Acquired);
      if not Acquired then return; end if;
      declare
         Page  : Byte_Seq (0 .. 4_095) with Import, Address => Address;
         Count : Unsigned_16 := 0;
         Pos   : N32 := 2;
      begin
         Page := [others => 0];
         for I in Secret_Index loop
            if Table (I).Used and then Table (I).Stored then
               declare
                  NL : constant N32 := N32 (Table (I).Name_Length);
               begin
                  exit when Pos + 10 + NL > 4_096;
                  Page (Pos) := Byte (NL);
                  Put_U64_LE (Page, Pos + 1, Table (I).Holder);
                  Page (Pos + 9) := (if Table (I).Use_Revoked then 1 else 0);
                  Pos := Pos + 10;
                  for K in 1 .. Table (I).Name_Length loop
                     Page (Pos) := Byte (Character'Pos (Table (I).Name (K))); Pos := Pos + 1;
                  end loop;
                  Count := Count + 1;
               end;
            end if;
         end loop;
         Put_U16_LE (Page, 0, Count);
         CuBit.Memory_Loans.Close_Mapped (Loan);
         Send_Current (S_P.Reply_OK, 2, Unsigned_64 (Count), Unsigned_64 (Pos));
      end;
   end Handle_List_Metadata;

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
   begin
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
         Handle_List_Metadata (From, Table, State);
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

      declare
         Caller      : constant Secrets_Vault.Caller_Claims :=
           Make_Caller_Claims (Is_Domain_Vault, Meta);
         Mut_Permit  : Secrets_Vault.Vault_Manage_Permit;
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

            function Require_Mutation return Boolean is
            begin
               Secrets_Vault.Request_Mutation_Permit (Caller, State.Locked, Mut_Permit);
               return Secrets_Vault.Is_Granted (Mut_Permit);
            end Require_Mutation;
         begin
            if not S_P.Valid_Name (Name) then
               Scrub_And_Refuse (S_P.Bad_Name); return;
            end if;
            case Request.tag.label is
               when S_P.Store_Operation =>
                  if not Require_Mutation then
                     Scrub_And_Refuse (S_P.Not_Granted); return;
                  end if;
                  declare
                     V_First : constant Positive := Natural (Name_Length) + 1;
                     V_Len   : constant Natural := Page'Last - V_First + 1;
                  begin
                     if not S_P.Valid_Value (Page (V_First .. Page'Last)) then
                        Scrub_And_Refuse (S_P.Bad_Value); return;
                     end if;
                     Index := Entry_For_In (Table, Name);
                     if Index = 0 then
                        Scrub_And_Refuse (S_P.Full); return;
                     end if;
                     Wipe (Table (Index));
                     Table (Index).Value (1 .. V_Len) := Page (V_First .. Page'Last);
                     Table (Index).Value_Length := V_Len;
                     Table (Index).Stored := True;
                     Table (Index).Use_Revoked := False;
                     if Table (Index).Holder = 0 then
                        Table (Index).Holder := Holder_For (From);
                     end if;
                  end;
                  Zeroize_String (Page);
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  if not Persist_Vault (Table, State) then
                     Refuse (S_P.Storage_Failed); return;
                  end if;
                  Send_Current (S_P.Reply_OK, 0);
               when S_P.Forget_Operation | S_P.Revoke_Use_Operation =>
                  Zeroize_String (Page);
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  if not Require_Mutation then
                     Refuse (S_P.Not_Granted); return;
                  end if;
                  Index := Find_In (Table, Name);
                  if Index /= 0 then
                     if Request.tag.label = S_P.Forget_Operation then
                        Wipe (Table (Index));
                     else
                        Table (Index).Holder := Unsigned_64'(0);
                        Table (Index).Use_Revoked := True;
                     end if;
                     if not Persist_Vault (Table, State) then
                        Refuse (S_P.Storage_Failed); return;
                     end if;
                  end if;
                  Send_Current (S_P.Reply_OK, 0);
               when S_P.Status_Operation =>
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Index := Find_In (Table, Name);
                  Send_Current (S_P.Reply_OK, 2,
                                (if Index /= 0 and then Table (Index).Stored then 1 else 0),
                                (if Index /= 0 then Table (Index).Holder else 0));
               when S_P.Use_Operation =>
                  Index := Find_In (Table, Name);
                  Zeroize_String (Page);
                  declare
                     Use_Permit : Secrets_Vault.Secret_Use_Permit;
                     Holder_OK  : constant Boolean :=
                       Index /= 0 and then Table (Index).Holder /= 0
                       and then (if (Table (Index).Holder and Process_Holder_Flag) /= 0
                                 then (Table (Index).Holder and Process_Holder_Mask) = To_Word (From)
                                 else Table (Index).Holder in 1 .. 127
                                      and then Registered_Driver (Table (Index).Holder) = From);
                  begin
                     Secrets_Vault.Request_Use_Permit
                       (Caller                => Caller,
                        Locked                => State.Locked,
                        Stored                => Index /= 0,
                        Use_Revoked           => (if Index /= 0 then Table (Index).Use_Revoked else True),
                        Holder_Role           => (if Index /= 0 then Table (Index).Holder else 0),
                        Caller_Matches_Holder => Holder_OK,
                        Permit                => Use_Permit);
                     if not Secrets_Vault.Is_Granted (Use_Permit) then
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                        Refuse (S_P.Not_Granted);
                     elsif not Table (Index).Stored then
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                        Refuse (S_P.Not_Stored);
                     else
                        Page (1 .. Table (Index).Value_Length) :=
                          Table (Index).Value (1 .. Table (Index).Value_Length);
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                        Send_Current (S_P.Reply_OK, 1, Unsigned_64 (Table (Index).Value_Length));
                     end if;
                  end;
               when others =>
                  CuBit.Memory_Loans.Close_Mapped (Loan);
                  Refuse (S_P.Malformed_Request);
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
                           | S_P.List_Metadata_Operation;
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
      then
         --  Word 0 = 0 (legacy/default) selects System for System callers and
         --  Domain for restricted Trust Domains; Word 0 = Tier_Vault (2)
         --  targets that domain's Safe Deposit Box tier.
         if W0 = S_P.Tier_Vault then
            Tier := Secrets_Vault.Tier_Vault;
         elsif W0 = S_P.Tier_Domain then
            Tier := Secrets_Vault.Tier_Domain;
         end if;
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

   From : Process_ID;
   Request : Message;
   Found : Boolean;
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
      Flush_OK : Boolean;
      pragma Unreferenced (Flush_OK);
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
                  if Secrets (I).Holder /= 0 and then Secrets (I).Name_Length > 0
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
                  if Secrets (I).Used and then Secrets (I).Holder /= 0 and then Secrets (I).Name_Length > 0 then
                     declare
                        G : SECA.Grant_Record :=
                          (Holder_Role => Unsigned_32 (Secrets (I).Holder and 16#FFFF_FFFF#),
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
                                             Secrets (Idx).Holder := Unsigned_64 (Grants (K).Holder_Role);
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
            pragma Unreferenced (Flush_OK);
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

   Ignore : Unsigned_64;
   Loan_OK : Boolean;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Messages.On_Stop (Quiesce_And_Zeroize_On_Stop'Unrestricted_Access);
   SPARKTLS.RBG.Init (RBG_Ready);
   if not RBG_Ready then
      CuBit.Log.Warning ("secrets: FIPS DRBG/integrity self-test failed; persistence disabled");
   end if;
   if Startup.Filesystem.Present then
      FS_Endpoint := Startup.Filesystem.Value;
      CuBit.Memory_Loans.Create_Mapped (FS_Buf_Pages, FS_Loan, Loan_OK);
      if Loan_OK then
         FS_Buf_Addr := FS_Loan.Base;
         FS_Available := True;
      end if;
   end if;
   CuBit.Log.Info
     ("secrets: starting (v0.3: CTX-002.2 3-tier FIPS AES-256-GCM CBVT v2 ready=" &
      (if FS_Available and then RBG_Ready then "yes" else "no") & ")");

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
   CuBit.Handles.IPC.Accept_Handles (4);
   Ignore := registerDriver (S_P.Service_Role, Startup.Registration);
   if Ignore = Unsigned_64'Last then
      CuBit.Log.Warning ("secrets: registration failed");
      return;
   end if;
   CuBit.Log.Info ("secrets: ready");
   loop
      exit when Handoff_Exit;
      Poll_Service_Request (From, Request, Found);
      Client_Now := From;
      if Found then
         case Request.tag.label is
            when SHA.Op_Handoff_Export | SHA.Op_Handoff_Adopt |
                 SHA.Op_Handoff_Resume | SHA.Op_Handoff_Commit =>
               Handle_Handoff (From, Request);
            when S_P.Store_Operation | S_P.Forget_Operation | S_P.Status_Operation |
                 S_P.Use_Operation | S_P.Revoke_Use_Operation |
                 S_P.Unlock_Vault_Operation | S_P.Lock_Vault_Operation |
                 S_P.Vault_Info_Operation | S_P.Enroll_Slot_Operation |
                 S_P.Revoke_Slot_Operation | S_P.List_Metadata_Operation |
                 S_P.Init_Builder_Key_Operation | S_P.Get_Builder_Certs_Operation |
                 S_P.Sign_Program_Operation | S_P.Enroll_Scoped_Signer_Operation |
                 S_P.Unlock_TPM_Policy_Operation =>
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
