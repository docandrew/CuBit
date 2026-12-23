------------------------------------------------------------------------------
--  CuBit Trust Domain ceilings & broker isolation probe (CTX-001, Slice 3)
--
--  Runs in procmgr's place (headless --test domain-ceilings) and verifies
--  live KVM enforcement across all 4 Slice 3 brokers:
--    1. filesystem.svc  (two-tier Domain_Ceiling ∩ Process_Scope + Freeze/Revoke)
--    2. netstack.svc    (two-tier RFC1918/LAN, offline, DNS, Max_Conns, Freeze)
--    3. config.svc      (broker_partitioned keyspace, System_RO, Freeze/Revoke)
--    4. secrets.svc     (broker_partitioned vault, Principal_Claims, Freeze/Revoke)
--    5. Non-admin refusal on broker Op_Set_Domain_Ceiling calls
--
--  Every worker in Work, Work_Child, Web, and Vault is intentionally given
--  OVERLY BROAD process-level ACLs (wildcard filesystem/config/netstack) so
--  that ONLY the Trust Domain ceiling or partition boundary blocks forbidden
--  operations, paired with positive assertions that allowed operations succeed.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with Bootstrap_ABI;
with Capability_ABI;
with Domain_ABI;
with Domain_Control_ABI;
with Domain_Identities;
with CuBit.Config_Protocol;
with CuBit.Domain_Control_IPC;
with CuBit.File_Access;
with CuBit.Filesystems;
with CuBit.Filesystems.Access_Control;
with CuBit.Handles; use CuBit.Handles;
with CuBit.Handles.Boot_Roots;
with CuBit.Handles.Control;
with CuBit.Handles.Domains;
with CuBit.Handles.IPC;
with CuBit.Handles.Test_Consoles;
with CuBit.Launch_Arguments;
with CuBit.Launch_Envelopes;
with CuBit.Memory_Loans;
with CuBit.Messages;
with Login_Loan_Attestation;
with CuBit.Monotonic;
with CuBit.Net_Address;
with CuBit.Network_Authority;
with CuBit.Parameter_Sections;
with CuBit.Parameter_Signatures;
with CuBit.Process_IDs;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;
with CuBit.TLS_Protocol;
with CuBit.TPM_Protocol;
with CuBit.Startup_Tables;
with CuBit.System_Facts;
with CuBit.Waits;
with HWKey_Protocol;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA256;
with SPARKTLSCrypto.P256.ECDSA;
with SPARKTLSCrypto.P256.Point;

procedure Main is
   package DA   renames Domain_ABI;
   package DCA  renames Domain_Control_ABI;
   package DCI  renames CuBit.Domain_Control_IPC;
   package DI   renames Domain_Identities;
   package CP   renames CuBit.Config_Protocol;
   package Dom  renames CuBit.Handles.Domains;
   package FA   renames CuBit.File_Access;
   package FS   renames CuBit.Filesystems;
   package HC   renames CuBit.Handles.Control;
   package IPC  renames CuBit.Handles.IPC;
   package LA   renames CuBit.Launch_Arguments;
   package LE   renames CuBit.Launch_Envelopes;
   package M    renames CuBit.Messages;
   package NA   renames CuBit.Network_Authority;
   package Addr renames CuBit.Net_Address;
   package PS   renames CuBit.Parameter_Sections;
   package SP    renames CuBit.Secrets_Protocol;
   package LHP   renames CuBit.Login_Helper_Protocol;
   package TP    renames CuBit.TLS_Protocol;
   package TPM_P renames CuBit.TPM_Protocol;
   package ST    renames CuBit.Startup_Tables;
   package HKP  renames HWKey_Protocol;

   use type DA.Outcome;
   use type DI.Domain_Identity;
   use type FS.File_Handle;
   use type FS.Open_Options;
   use type M.Call_Ending;
   use type M.Process_ID;

   Roots : constant CuBit.Handles.Boot_Roots.Launcher_Handles :=
     CuBit.Handles.Boot_Roots.Process_Manager;
   Passed : Boolean := True;

   --  Worker command labels (must match domain-ceilings-worker/main.adb).
   Cmd_Store_Endpoint : constant Unsigned_32 := 16#6102#;
   Cmd_FS_Open        : constant Unsigned_32 := 16#6103#;
   Cmd_Net_Open_UDP   : constant Unsigned_32 := 16#6104#;
   Cmd_Net_Resolve    : constant Unsigned_32 := 16#6105#;
   Cmd_Cfg_Set        : constant Unsigned_32 := 16#6106#;
   Cmd_Cfg_Get        : constant Unsigned_32 := 16#6107#;
   Cmd_Sec_Store      : constant Unsigned_32 := 16#6108#;
   Cmd_Sec_Status     : constant Unsigned_32 := 16#6109#;
   Cmd_Sec_Use        : constant Unsigned_32 := 16#610A#;
   Cmd_Sec_Forget     : constant Unsigned_32 := 16#610B#;
   Cmd_Try_Set_Ceil   : constant Unsigned_32 := 16#610C#;
   Cmd_Sec_Vault_Op    : constant Unsigned_32 := 16#610D#;
   Cmd_Sec_Set_Targets  : constant Unsigned_32 := 16#610E#;
   Cmd_Sec_Login_Fetch  : constant Unsigned_32 := 16#610F#;
   Cmd_TOCTOU_Attack    : constant Unsigned_32 := 16#6111#;
   Cmd_Try_Debug_Mint  : constant Unsigned_32 := 16#6112#;

   OP_CONFIG_SET_ACL  : constant Unsigned_32 := 16#0080#;
   REPLY_OK           : constant Unsigned_32 := 16#F000#;
   REPLY_ERR          : constant Unsigned_32 := 16#F001#;
   REPLY_ACCESS_DENIED : constant Unsigned_32 := 16#F007#;

   Read_Write_No_Grant : constant Rights :=
     (Read | Write => True, others => False);

   procedure Say (Text : String) is
      Answer : CuBit.Handles.Test_Consoles.Outcome;
      pragma Unreferenced (Answer);
   begin
      Answer := CuBit.Handles.Test_Consoles.Write
        (Roots.Test_Console_Object, "domain-ceilings: " & Text & ASCII.LF);
   end Say;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      Say (Name & (if Condition then " PASS" else " FAIL"));
      Passed := Passed and then Condition;
   end Check;

   procedure Idle with No_Return is
      Ignore : Unsigned_64;
   begin
      loop
         Ignore := CuBit.Waits.Sleep_For (1_000);
      end loop;
   end Idle;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + Delta_Ms);

   --  Reusable 2-page memory loan buffer for broker and worker IPC payloads.
   IO_Buf    : CuBit.Memory_Loans.Buffer;
   IO_Buf_OK : Boolean := False;

   --  Private BSS storage for ELF images (SEC-025: SPAWN refuses shared memory objects).
   --  4 MiB accommodates FIPS-hardened SPARKTLS services (secrets.svc ~1.2 MiB stripped).
   Max_Image_Bytes : constant := 4 * 1024 * 1024;
   Worker_Storage  : Storage_Array (1 .. Max_Image_Bytes) := [others => 0]
     with Alignment => 4096;
   Worker_Size     : Unsigned_64 := 0;
   Secrets_Storage : Storage_Array (1 .. Max_Image_Bytes) := [others => 0]
     with Alignment => 4096;
   Secrets_Size    : Unsigned_64 := 0;

   --  Read an ELF binary from Roots.Filesystem into Dest_Storage.
   function Load_ELF
     (Path         : String;
      Dest_Storage : in out Storage_Array;
      Out_Size     : out Unsigned_64) return Boolean
   is
      Path_Buf  : CuBit.Memory_Loans.Buffer;
      Win_Buf   : CuBit.Memory_Loans.Buffer;
      OK        : Boolean;
      Msg       : M.Message;
      Tag       : M.MessageTag;
      Handle    : FS.File_Handle := 0;
      File_Size : Unsigned_64 := 0;
      Offset    : Unsigned_64 := 0;
      Chunk_Max : constant Unsigned_64 := 256 * 4096;
   begin
      Out_Size := 0;
      CuBit.Memory_Loans.Create_Mapped (1, Path_Buf, OK);
      if not OK then
         return False;
      end if;
      CuBit.Memory_Loans.Create_Mapped (256, Win_Buf, OK);
      if not OK then
         return False;
      end if;

      declare
         Bytes : String (1 .. Path'Length) with Import, Address => Path_Buf.Base;
      begin
         Bytes := Path;
      end;

      for Attempt in 1 .. 40 loop
         Msg := FS.Open_Request (FS.Nonempty_Path_Byte_Count (Path'Length));
         Tag := CuBit.Memory_Loans.Call_Lending
           (Roots.Filesystem, Msg, Path_Buf, Writable => False,
            Deadline => Deadline_Ms (5_000));
         if Tag.label = FS.REPLY_OK then
            Handle := FS.File_Handle (Msg.words (0));
            File_Size := Msg.words (1);
            exit;
         end if;
         declare
            Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (100);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;

      if Handle = 0 or else File_Size = 0 or else File_Size > Max_Image_Bytes then
         CuBit.Memory_Loans.Close (Win_Buf);
         CuBit.Memory_Loans.Close (Path_Buf);
         return False;
      end if;

      while Offset < File_Size loop
         declare
            Want : constant Unsigned_64 := Unsigned_64'Min (Chunk_Max, File_Size - Offset);
            Got  : Unsigned_64;
         begin
            Msg := FS.Read_At_Request (Handle, count => Want, offset => Offset);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Roots.Filesystem, Msg, Win_Buf, Writable => True,
               Deadline => Deadline_Ms (5_000));
            if Tag.label /= FS.REPLY_OK then
               CuBit.Memory_Loans.Close (Win_Buf);
               CuBit.Memory_Loans.Close (Path_Buf);
               return False;
            end if;
            Got := Msg.words (0);
            if Got = 0 or else Offset + Got > File_Size then
               CuBit.Memory_Loans.Close (Win_Buf);
               CuBit.Memory_Loans.Close (Path_Buf);
               return False;
            end if;
            declare
               Src : Storage_Array (1 .. Storage_Offset (Got))
                 with Import, Address => Win_Buf.Base;
            begin
               Dest_Storage
                 (Storage_Offset (Offset) + 1 .. Storage_Offset (Offset + Got)) := Src;
            end;
            Offset := Offset + Got;
         end;
      end loop;

      Msg := FS.Close_Request (Handle);
      Tag := IPC.Call (Roots.Filesystem, Msg, Deadline_Ms (2_000));
      CuBit.Memory_Loans.Close (Win_Buf);
      CuBit.Memory_Loans.Close (Path_Buf);
      Out_Size := File_Size;
      return True;
   end Load_ELF;

   procedure Write_Buf_String (Text : String; Offset : Storage_Offset := 0) is
      Dst : String (1 .. Text'Length) with Import, Address => IO_Buf.Base + Offset;
   begin
      Dst := Text;
   end Write_Buf_String;

   function Read_Buf_String (Len : Natural; Offset : Storage_Offset := 0) return String is
      Src : String (1 .. Len) with Import, Address => IO_Buf.Base + Offset;
   begin
      return Src;
   end Read_Buf_String;

   --  Create directory (ignores already-exists).
   procedure FS_Mkdir (Path : String) is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
      pragma Unreferenced (Tag);
   begin
      Write_Buf_String (Path);
      Msg.tag := (label => FS.OP_MKDIR, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
   end FS_Mkdir;

   --  Create & seed a file from probe (System_Domain).
   function FS_Seed_File (Path : String) return Boolean is
      Msg : M.Message := FS.Open_Request
        (FS.Nonempty_Path_Byte_Count (Path'Length),
         options => FS.OPEN_CREATE or FS.OPEN_READ_WRITE);
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Path);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      if M.Ending_Of (Tag) /= M.Call_Answered or else Tag.label /= FS.REPLY_OK then
         return False;
      end if;
      declare
         Cls : M.Message := FS.Close_Request (FS.File_Handle (Msg.words (0)));
         Ignore_T : M.MessageTag;
      begin
         Ignore_T := IPC.Call (Roots.Filesystem, Cls, Deadline_Ms (2_000));
      end;
      return True;
   end FS_Seed_File;

   function Hex_64 (V : Unsigned_64) return String is
      Hex : constant String (1 .. 16) := "0123456789abcdef";
      Out_Str : String (1 .. 16) := [others => '0'];
      Cur : Unsigned_64 := V;
   begin
      for I in reverse 1 .. 16 loop
         Out_Str (I) := Hex (Natural (Cur and 16#F#) + 1);
         Cur := Shift_Right (Cur, 4);
      end loop;
      return Out_Str;
   end Hex_64;

   --  Overwrite an existing file on NVMe (used to simulate on-disk bit-rot / corruption).
   function FS_Overwrite_File (Path : String; Payload : String) return Boolean is
      Msg : M.Message := FS.Open_Request
        (FS.Nonempty_Path_Byte_Count (Path'Length),
         options => FS.OPEN_WRITE_ONLY or FS.OPEN_CREATE or FS.OPEN_TRUNCATE);
      Tag : M.MessageTag;
      FD  : FS.File_Handle;
      OK  : Boolean;
   begin
      Write_Buf_String (Path);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      if M.Ending_Of (Tag) /= M.Call_Answered or else Tag.label /= FS.REPLY_OK then
         return False;
      end if;
      FD := FS.File_Handle (Msg.words (0));
      Write_Buf_String (Payload);
      Msg := FS.Write_Request (FD, Unsigned_64 (Payload'Length));
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      OK := M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = FS.REPLY_OK
            and then Msg.words (0) = Unsigned_64 (Payload'Length);
      declare
         Fl : M.Message := FS.Flush_Request (FD);
         Cl : M.Message := FS.Close_Request (FD);
         Ignore_T : M.MessageTag;
      begin
         Ignore_T := IPC.Call (Roots.Filesystem, Fl, Deadline_Ms (2_000));
         Ignore_T := IPC.Call (Roots.Filesystem, Cl, Deadline_Ms (2_000));
      end;
      return OK;
   end FS_Overwrite_File;

   --  Grant a process wildcard FS ACL (0 entries = Allow_All_For_Bootstrap)
   --  pinned to its explicit Trust Domain.
   function FS_Grant_Wildcard_ACL
     (Pid : M.Process_ID; Dom_Id : DI.Domain_Identity) return Boolean
   is
      Msg : M.Message :=
        CuBit.Filesystems.Access_Control.Set_Bootstrap_Wildcard_Request
          (Target => Pid, Domain => Dom_Id);
      Tag : M.MessageTag;
   begin
      Tag := IPC.Call (Roots.Filesystem, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = FS.REPLY_OK;
   end FS_Grant_Wildcard_ACL;

   --  Grant a process wildcard Config ACL (0 entries = wildcard Read_Write).
   function Cfg_Grant_Wildcard_ACL (Pid : M.Process_ID) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Msg.tag := (label => OP_CONFIG_SET_ACL, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => CuBit.Process_IDs.To_Word (Pid), 1 => 0, 2 => 0, 3 => 0];
      Tag := IPC.Call (Roots.Config, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK;
   end Cfg_Grant_Wildcard_ACL;

   --  Seed a system key in config.svc from probe (System_Domain).
   function Cfg_Seed_System (Key, Val : String) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Key, 0);
      Write_Buf_String (Val, Storage_Offset (Key'Length));
      Msg.tag := (label => CP.Operation'Enum_Rep (CP.Set_Value), length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => Unsigned_64 (Val'Length)];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Roots.Config, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK;
   end Cfg_Seed_System;

   --  Install a broad wildcard Connect_UDP + Resolve_Names scope in netstack.svc
   --  for Pid, returning its badged authority tag.
   function Net_Install_Wildcard_Scope
     (Pid : M.Process_ID; Tag_Out : out Unsigned_64) return Boolean
   is
      Scope : constant NA.Scope :=
        (Action        => NA.Connect_UDP,
         Network       => NA.IPv4_Any,
         Prefix        => Addr.Mapped_Prefix,  --  IPv4 0.0.0.0/0
         First_Port    => 1,
         Last_Port     => Unsigned_16'Last,
         Resolve_Names => True,
         Connections   => 8);
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Tag_Out := 0;
      Msg.tag := (label => NA.OP_INSTALL_SCOPE, length => NA.Install_Scope_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [0 => CuBit.Process_IDs.To_Word (Pid),
         1 => Addr.Word (Scope.Network, 0),
         2 => Addr.Word (Scope.Network, 1),
         3 => NA.Descriptor (Scope)];
      Tag := IPC.Call (Roots.Network_Policy, Msg, Deadline_Ms (3_000));
      if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = REPLY_OK then
         Tag_Out := Msg.words (0);
         return True;
      end if;
      return False;
   end Net_Install_Wildcard_Scope;

   --  Set or append a 0-entry (deny-all) or 1-entry FS domain ceiling.
   function FS_Set_Domain_Ceiling
     (Domain : DI.Domain_Identity; Prefix : String;
      Rights : Storage_Element := 11; Append : Boolean := False) return Boolean
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Msg.tag := (label => DCA.Op_Set_Domain_Ceiling, length => (if Append then 3 else 2),
                  protocol => 0, ipc => <>, reserved => 0);
      if Prefix'Length = 0 then
         Msg.words := [0 => DI.To_Word (Domain), 1 => 0, 2 => (if Append then 1 else 0), 3 => 0];
         Tag := IPC.Call (Roots.Filesystem, Msg, Deadline_Ms (3_000));
      else
         declare
            Wire : Storage_Array (1 .. FA.Wire_Entry_Bytes)
              with Import, Address => IO_Buf.Base;
         begin
            Wire := [others => 0];
            --  Read = 1, Read + Write + Create = 11
            Wire (1) := Rights;
            Wire (2) := Storage_Element (Unsigned_16 (Prefix'Length) and 16#FF#);
            Wire (3) := Storage_Element (Shift_Right (Unsigned_16 (Prefix'Length), 8) and 16#FF#);
            for I in 0 .. Prefix'Length - 1 loop
               Wire (Storage_Offset (FA.Wire_Header_Bytes + 1 + I)) :=
                 Storage_Element (Character'Pos (Prefix (Prefix'First + I)));
            end loop;
         end;
         Msg.words := [0 => DI.To_Word (Domain), 1 => 1, 2 => (if Append then 1 else 0), 3 => 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
      end if;
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = DCA.Reply_Broker_OK;
   end FS_Set_Domain_Ceiling;

   function Net_Set_Domain_Ceiling
     (Domain       : DI.Domain_Identity;
      Policy       : DCA.Net_Access_Policy;
      Max_Conns    : DCA.Connection_Cap;
      Listen_First : DCA.Port_Cap := 0;
      Listen_Last  : DCA.Port_Cap := 0) return Boolean
   is
      Msg : M.Message := DCI.To_Message
        (DCA.Encode_Net_Ceiling
           ((Domain            => Domain,
             Access_Policy     => Policy,
             Max_Connections   => Max_Conns,
             Listen_Port_First => Listen_First,
             Listen_Port_Last  => Listen_Last)));
      Tag : M.MessageTag;
   begin
      Tag := IPC.Call (Roots.Network_Policy, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = DCA.Reply_Broker_OK;
   end Net_Set_Domain_Ceiling;

   function Cfg_Set_Domain_Ceiling
     (Domain          : DI.Domain_Identity;
      Isolated_RW     : Boolean;
      Allow_System_RO : Boolean := False;
      Allow_System_RW : Boolean := False;
      Parent_Domain   : DI.Domain_Identity := DI.No_Domain) return Boolean
   is
      Msg : M.Message := DCI.To_Message
        (DCA.Encode_Config_Ceiling
           ((Domain          => Domain,
             Isolated_RW     => Isolated_RW,
             Allow_System_RO => Allow_System_RO,
             Allow_System_RW => Allow_System_RW,
             Has_Parent      => Parent_Domain /= DI.No_Domain,
             Parent_Domain   => Parent_Domain)));
      Tag : M.MessageTag;
   begin
      Tag := IPC.Call (Roots.Config, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = DCA.Reply_Broker_OK;
   end Cfg_Set_Domain_Ceiling;

   function Sec_Set_Domain_Ceiling
     (Secrets_Ep         : Endpoint;
      Domain             : DI.Domain_Identity;
      Require_Local      : Boolean := False;
      Require_Step_Up    : Boolean := False;
      Min_Auth           : DCA.Wire_Auth_Level := DCA.Auth_Unauthenticated;
      Current_Auth       : DCA.Wire_Auth_Level := DCA.Auth_Unauthenticated;
      Local_Present      : Boolean := False;
      Confirmed_Recently : Boolean := False) return Boolean
   is
      Msg : M.Message := DCI.To_Message
        (DCA.Encode_Secrets_Ceiling
           ((Domain             => Domain,
             Require_Local      => Require_Local,
             Require_Step_Up    => Require_Step_Up,
             Min_Auth           => Min_Auth,
             Has_Claims         => True,
             Current_Auth       => Current_Auth,
             Local_Present      => Local_Present,
             Confirmed_Recently => Confirmed_Recently)));
      Tag : M.MessageTag;
   begin
      Tag := IPC.Call (Secrets_Ep, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = DCA.Reply_Broker_OK;
   end Sec_Set_Domain_Ceiling;

   function Broker_Lifecycle
     (Broker : Endpoint;
      Op     : Unsigned_32;
      Domain : DI.Domain_Identity) return Boolean
   is
      Msg : M.Message := DCI.To_Message (DCA.Encode_Domain_Target (Op, Domain));
      Tag : M.MessageTag;
   begin
      Tag := IPC.Call (Broker, Msg, Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = DCA.Reply_Broker_OK;
   end Broker_Lifecycle;

   ---------------------------------------------------------------------------
   --  Spawn live secrets.svc in System_Domain with valid Secrets_Parameters
   ---------------------------------------------------------------------------
   Secrets_Ep        : Endpoint := No_Endpoint;
   Secrets_Policy_Ep : Endpoint := No_Endpoint;
   Secrets_Admin_Ep  : Endpoint := No_Endpoint;
   HWKey_Ep          : Endpoint := No_Endpoint;
   TPM_Ep            : Endpoint := No_Endpoint;

   function Spawn_TPM_Driver return Boolean is
      Req_Msg   : M.Message := M.NULL_MESSAGE;
      Req_Tag   : M.MessageTag;
      Received  : IPC.Carried;
      Acc_Dev   : IPC.Accepted_Device_Memory;
      TPM_Mem   : Device_Memory := No_Device_Memory;
      SR        : HC.Spawn_Result;
      Child     : HC.Spawned_Child;
      Mem_Der   : HC.Derive_Result;
      Reg_Der   : HC.Derive_Result;
      Words     : HC.Bootstrap_Words (1 .. 2) := [others => Capability_ABI.No_Handle];
      T         : ST.Table := ST.Empty_Table;
      Table_Buf : ST.Bytes (1 .. ST.Maximum_Table_Bytes) := [others => 0];
      Table_Len : ST.Table_Length := 0;
      Fits      : Boolean := False;
      Block     : LE.Block (1 .. 4_096) := [others => 0];
      Block_Len : LE.Block_Length := 0;
      Env_Mem   : Unsigned_64 := Capability_ABI.No_Handle;
      Mem_OK    : Boolean := False;
      Deliv_OK  : Boolean := False;
   begin
      Req_Msg.tag := (label => TPM_P.Op_Devmgr_Get_TPM_MMIO, length => 0,
                      protocol => 0, ipc => <>, reserved => 0);
      Req_Tag := IPC.Call_Accepting
        (Target   => Roots.Device_Inspection,
         Msg      => Req_Msg,
         Deadline => Deadline_Ms (3_000),
         Received => Received);
      if M.Ending_Of (Req_Tag) /= M.Call_Answered or else Req_Tag.label /= REPLY_OK then
         return False;
      end if;
      Acc_Dev := IPC.Accept_Device_Memory (Received);
      if not Acc_Dev.OK then
         return False;
      end if;
      TPM_Mem := Acc_Dev.Value;

      SR := HC.Spawn (Roots.Process_Root, Secrets_Storage'Address, Secrets_Size, "tpm",
                      CuBit.Process_IDs.No_Process, (Kind => ST.Standard_Limit));
      if not SR.Spawned then
         return False;
      end if;
      Child := SR.Value;

      --  Strip Grant right before handing the narrowed 20 KiB TPM MMIO capability to tpm.drv!
      Mem_Der := HC.Derive_Handle (Copy (TPM_Mem, Read_Write_No_Grant));
      if not Mem_Der.Derived then
         return False;
      end if;
      Reg_Der := HC.Derive_Handle
        (Narrowed (Roots.Notifications, Read_Write_No_Grant, TPM_P.Service_Role, 1));
      if not Reg_Der.Derived then
         return False;
      end if;
      Words (1) := Mem_Der.Word;
      Words (2) := Reg_Der.Word;

      T.Count := 7;
      T.Entries (1) :=
        (Label => ST.To_Name (ST.Self_Text), Kind => ST.Endpoint,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self));
      T.Entries (2) :=
        (Label => ST.To_Name (ST.Self_Process_Text), Kind => ST.Process,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Process));
      T.Entries (3) :=
        (Label => ST.To_Name (ST.Self_Recv_Text), Kind => ST.Endpoint_Recv,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Recv));
      T.Entries (4) :=
        (Label => ST.To_Name ("logstore"), Kind => ST.Endpoint,
         Requirement => ST.Optional, State => ST.Absent,
         Handle => 0);
      T.Entries (5) :=
        (Label => ST.To_Name ("registration"), Kind => ST.Notification,
         Requirement => ST.Required, State => ST.Granted,
         Handle => Bootstrap_ABI.Pending_Word (2));
      T.Entries (6) :=
        (Label => ST.To_Name ("ready"), Kind => ST.Endpoint,
         Requirement => ST.Optional, State => ST.Absent,
         Handle => 0);
      T.Entries (7) :=
        (Label => ST.To_Name ("tpm-mmio"), Kind => ST.Device_Memory,
         Requirement => ST.Optional, State => ST.Granted,
         Handle => Bootstrap_ABI.Pending_Word (1));

      ST.Encode (T, Table_Buf, Table_Len);
      Block (1) := Unsigned_8 (Unsigned_16 (LA.Format_Version) and 16#FF#);
      Block (2) := Unsigned_8 (Shift_Right (Unsigned_16 (LA.Format_Version), 8) and 16#FF#);
      Block_Len := LA.Header_Bytes;
      LE.Append (Block, Block_Len, Table_Buf (1 .. Table_Len), Fits);
      if not Fits then
         HC.Close_Bootstrap (Words, 2);
         return False;
      end if;
      HC.Make_Envelope_Memory (Block'Address, Unsigned_64 (Block_Len), Env_Mem, Mem_OK);
      if not Mem_OK then
         HC.Close_Bootstrap (Words, 2);
         return False;
      end if;
      if not HC.Resume (Child.Child, Child.Control, 0, 0, Expect_Envelope => True) then
         HC.Close_Envelope_Memory (Env_Mem);
         HC.Close_Bootstrap (Words, 2);
         return False;
      end if;
      Deliv_OK := HC.Deliver_Bootstrap
        (Target          => Child.Mailbox,
         Words           => Words,
         Count           => 2,
         Deadline_Ms     => Deadline_Ms (5_000),
         Envelope_Mem    => Env_Mem,
         Envelope_Bytes  => Unsigned_64 (Block_Len),
         Expect_Envelope => True);
      HC.Close_Envelope_Memory (Env_Mem);
      if not Deliv_OK then
         return False;
      end if;

      for Attempt in 1 .. 100 loop
         if M.Registered_Driver (TPM_P.Service_Role) /= M.No_Process then
            TPM_Ep := Child.Mailbox;
            return Valid (TPM_Ep);
         end if;
         declare
            Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (20);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;
      return False;
   end Spawn_TPM_Driver;

   function Sec_Set_Process_Identity
     (PID               : M.Process_ID;
      Domain            : DI.Domain_Identity;
      Pkg_ID            : String;
      Rights            : Unsigned_8;
      Pattern           : String;
      Helper_Proto_Mask : LHP.Protocol_Mask := 0;
      Scope_Proto_Mask  : LHP.Protocol_Mask := 0) return Boolean
   is
      Buf : array (0 .. 4_095) of Unsigned_8 with Import, Address => IO_Buf.Base;
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
      Cnt : constant Unsigned_64 := (if Rights = 0 then 0 else 1);
   begin
      if not Valid (Secrets_Policy_Ep) then
         return False;
      end if;
      Buf := [others => 0];
      for I in 0 .. Pkg_ID'Length - 1 loop
         Buf (I) := Unsigned_8 (Character'Pos (Pkg_ID (Pkg_ID'First + I)));
      end loop;
      if Rights /= 0 then
         Buf (SP.Policy_Identity_Bytes)     := Rights;
         Buf (SP.Policy_Identity_Bytes + 1) := Unsigned_8 (Pattern'Length);
         Buf (SP.Policy_Identity_Bytes + 2) := Unsigned_8 (Scope_Proto_Mask);
         for I in 0 .. Pattern'Length - 1 loop
            Buf (SP.Policy_Identity_Bytes + 8 + I) :=
              Unsigned_8 (Character'Pos (Pattern (Pattern'First + I)));
         end loop;
      end if;
      Msg.tag := (label => SP.Set_Process_Identity_Operation, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [M.To_Word (PID), DI.To_Word (Domain),
         Unsigned_64 (Pkg_ID'Length)
           or Shift_Left (Unsigned_64 (Helper_Proto_Mask), 8),
         Cnt];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_Policy_Ep, Msg, IO_Buf, Writable => False,
         Deadline => Deadline_Ms (3_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK;
   end Sec_Set_Process_Identity;

   function Spawn_HWKey_Service return Boolean is
      SR        : HC.Spawn_Result;
      Child     : HC.Spawned_Child;
      Dev_Der   : HC.Derive_Result;
      Reg_Der   : HC.Derive_Result;
      Words     : HC.Bootstrap_Words (1 .. 2) := [others => Capability_ABI.No_Handle];
      T         : ST.Table := ST.Empty_Table;
      Table_Buf : ST.Bytes (1 .. ST.Maximum_Table_Bytes) := [others => 0];
      Table_Len : ST.Table_Length := 0;
      Fits      : Boolean := False;
      Block     : LE.Block (1 .. 4_096) := [others => 0];
      Block_Len : LE.Block_Length := 0;
      Env_Mem   : Unsigned_64 := Capability_ABI.No_Handle;
      Mem_OK    : Boolean := False;
      Deliv_OK  : Boolean := False;
   begin
      SR := HC.Spawn (Roots.Process_Root, Secrets_Storage'Address, Secrets_Size, "hwkey",
                      CuBit.Process_IDs.No_Process, (Kind => ST.Standard_Limit));
      if not SR.Spawned then
         return False;
      end if;
      Child := SR.Value;

      Dev_Der := HC.Derive_Handle (Copy (Roots.Device_Inspection, Read_Write_No_Grant));
      if not Dev_Der.Derived then
         return False;
      end if;
      Reg_Der := HC.Derive_Handle
        (Narrowed (Roots.Notifications, Read_Write_No_Grant, Unsigned_64 (HKP.Service_Role), 1));
      if not Reg_Der.Derived then
         return False;
      end if;
      Words (1) := Dev_Der.Word;
      Words (2) := Reg_Der.Word;

      T.Count := 8;
      T.Entries (1) :=
        (Label => ST.To_Name (ST.Self_Text), Kind => ST.Endpoint,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self));
      T.Entries (2) :=
        (Label => ST.To_Name (ST.Self_Process_Text), Kind => ST.Process,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Process));
      T.Entries (3) :=
        (Label => ST.To_Name (ST.Self_Recv_Text), Kind => ST.Endpoint_Recv,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Recv));
      T.Entries (4) :=
        (Label => ST.To_Name ("logstore"), Kind => ST.Endpoint,
         Requirement => ST.Optional, State => ST.Absent,
         Handle => 0);
      T.Entries (5) :=
        (Label => ST.To_Name ("devmgr"), Kind => ST.Endpoint,
         Requirement => ST.Optional, State => ST.Granted,
         Handle => Bootstrap_ABI.Pending_Word (1));
      T.Entries (6) :=
        (Label => ST.To_Name ("procmgr"), Kind => ST.Endpoint,
         Requirement => ST.Optional, State => ST.Absent,
         Handle => 0);
      T.Entries (7) :=
        (Label => ST.To_Name ("clock"), Kind => ST.Endpoint,
         Requirement => ST.Optional, State => ST.Absent,
         Handle => 0);
      T.Entries (8) :=
        (Label => ST.To_Name ("registration"), Kind => ST.Notification,
         Requirement => ST.Required, State => ST.Granted,
         Handle => Bootstrap_ABI.Pending_Word (2));

      ST.Encode (T, Table_Buf, Table_Len);
      Block (1) := Unsigned_8 (Unsigned_16 (LA.Format_Version) and 16#FF#);
      Block (2) := Unsigned_8 (Shift_Right (Unsigned_16 (LA.Format_Version), 8) and 16#FF#);
      Block_Len := LA.Header_Bytes;
      LE.Append (Block, Block_Len, Table_Buf (1 .. Table_Len), Fits);
      if not Fits then
         HC.Close_Bootstrap (Words, 2);
         return False;
      end if;
      HC.Make_Envelope_Memory (Block'Address, Unsigned_64 (Block_Len), Env_Mem, Mem_OK);
      if not Mem_OK then
         HC.Close_Bootstrap (Words, 2);
         return False;
      end if;
      if not HC.Resume (Child.Child, Child.Control, 0, 0, Expect_Envelope => True) then
         HC.Close_Envelope_Memory (Env_Mem);
         HC.Close_Bootstrap (Words, 2);
         return False;
      end if;
      Deliv_OK := HC.Deliver_Bootstrap
        (Target          => Child.Mailbox,
         Words           => Words,
         Count           => 2,
         Deadline_Ms     => Deadline_Ms (5_000),
         Envelope_Mem    => Env_Mem,
         Envelope_Bytes  => Unsigned_64 (Block_Len),
         Expect_Envelope => True);
      HC.Close_Envelope_Memory (Env_Mem);
      if not Deliv_OK then
         return False;
      end if;

      for Attempt in 1 .. 100 loop
         if M.Registered_Driver (Unsigned_64 (HKP.Service_Role)) /= M.No_Process then
            HWKey_Ep := Child.Mailbox;
            return Dom.Mark_Broker (Roots.Domain_Authority, HWKey_Ep) = DA.Done;
         end if;
         declare
            Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (20);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;
      return False;
   end Spawn_HWKey_Service;

   function Spawn_Secrets_Service return Boolean is
      --  SHA-256 signature identity matching userspace/services/secrets/manifest.ccl
      Sig_Identity : constant CuBit.Parameter_Signatures.Identity :=
        [16#53#, 16#54#, 16#A1#, 16#68#, 16#4D#, 16#C1#, 16#B7#, 16#22#,
         16#22#, 16#40#, 16#99#, 16#E7#, 16#72#, 16#48#, 16#75#, 16#0E#,
         16#7C#, 16#A5#, 16#2F#, 16#10#, 16#AF#, 16#DF#, 16#65#, 16#7C#,
         16#DD#, 16#7A#, 16#B9#, 16#92#, 16#2D#, 16#53#, 16#DB#, 16#66#];
      Param_Text : constant String :=
        "(Secrets_Parameters grant => (Secret_Grant secret => ""llm-key"" holder => Secret_Holder.Llm_Service"
        & " target => ""api.anthropic.com:443"" protocol => Secret_Protocol.HTTP_API_Key)"
        & " grant2_secret => """" grant2_holder => Secret_Holder.Login_Check"
        & " grant2_target => """" grant2_proto => Secret_Protocol.SMTP_Auth_Plain"
        & " grant3_secret => """" grant3_holder => Secret_Holder.Login_Check"
        & " grant3_target => """" grant3_proto => Secret_Protocol.HTTP_Bearer)";
      Sec_Bytes  : PS.Bytes (1 .. PS.Maximum_Section_Bytes) := [others => 0];
      Sec_Len    : PS.Section_Length := 0;
      Sec_OK     : Boolean := False;
      SR         : HC.Spawn_Result;
      Child      : HC.Spawned_Child;
      Log_Der    : HC.Derive_Result;
      Reg_Der    : HC.Derive_Result;
      FS_Der     : HC.Derive_Result;
      TPM_Der    : HC.Derive_Result;
      HW_Der     : HC.Derive_Result;
      Words      : HC.Bootstrap_Words (1 .. 5) := [others => Capability_ABI.No_Handle];
      Word_Cnt   : Natural := 3;
      TPM_Slot   : Natural := 0;
      HW_Slot    : Natural := 0;
      T          : ST.Table := ST.Empty_Table;
      Table_Buf  : ST.Bytes (1 .. ST.Maximum_Table_Bytes) := [others => 0];
      Table_Len  : ST.Table_Length := 0;
      Fits       : Boolean := False;
      Block      : LE.Block (1 .. 4_096) := [others => 0];
      Block_Len  : LE.Block_Length := 0;
      Env_Mem    : Unsigned_64 := Capability_ABI.No_Handle;
      Mem_OK     : Boolean := False;
      Deliv_OK   : Boolean := False;
   begin
      PS.Encode (Sig_Identity, Param_Text, Sec_Bytes, Sec_Len, Sec_OK);
      if not Sec_OK then
         return False;
      end if;

      SR := HC.Spawn (Roots.Process_Root, Secrets_Storage'Address, Secrets_Size, "secrets",
                      CuBit.Process_IDs.No_Process, (Kind => ST.Standard_Limit));
      if not SR.Spawned then
         return False;
      end if;
      Child := SR.Value;

      --  Derive handles to move into secrets.svc during bootstrap meeting.
      Log_Der := HC.Derive_Handle (Copy (Roots.Self_Grantable, Read_Write_No_Grant));
      if not Log_Der.Derived then
         return False;
      end if;
      Reg_Der := HC.Derive_Handle
        (Narrowed (Roots.Notifications, Read_Write_No_Grant, SP.Service_Role, 1));
      if not Reg_Der.Derived then
         return False;
      end if;
      FS_Der := HC.Derive_Handle (Copy (Roots.Filesystem, Read_Write_No_Grant));
      if not FS_Der.Derived then
         return False;
      end if;
      Words (1) := Log_Der.Word;
      Words (2) := Reg_Der.Word;
      Words (3) := FS_Der.Word;
      if Valid (TPM_Ep) then
         TPM_Der := HC.Derive_Handle
           (Badged (TPM_Ep, Read_Write_No_Grant, TPM_P.TPM_Vault_Tag));
         if not TPM_Der.Derived then
            return False;
         end if;
         Word_Cnt := Word_Cnt + 1;
         Words (Word_Cnt) := TPM_Der.Word;
         TPM_Slot := Word_Cnt;
      end if;
      if Valid (HWKey_Ep) then
         HW_Der := HC.Derive_Handle
           (Badged (HWKey_Ep, Read_Write_No_Grant, HKP.HWKey_Vault_Tag));
         if not HW_Der.Derived then
            return False;
         end if;
         Word_Cnt := Word_Cnt + 1;
         Words (Word_Cnt) := HW_Der.Word;
         HW_Slot := Word_Cnt;
      end if;

      --  Grant secrets.svc filesystem ACL so CTX-002.2 CBVT v2 vaults persist
      --  on live NVMe under @system/secrets/!
      if not FS_Grant_Wildcard_ACL (Child.Child, DI.System_Domain) then
         return False;
      end if;

      T.Count := 8;
      T.Entries (1) :=
        (Label => ST.To_Name (ST.Self_Text), Kind => ST.Endpoint,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self));
      T.Entries (2) :=
        (Label => ST.To_Name (ST.Self_Process_Text), Kind => ST.Process,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Process));
      T.Entries (3) :=
        (Label => ST.To_Name (ST.Self_Recv_Text), Kind => ST.Endpoint_Recv,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Recv));
      T.Entries (4) :=
        (Label => ST.To_Name ("logstore"), Kind => ST.Endpoint,
         Requirement => ST.Required, State => ST.Granted,
         Handle => Bootstrap_ABI.Pending_Word (1));
      T.Entries (5) :=
        (Label => ST.To_Name ("registration"), Kind => ST.Notification,
         Requirement => ST.Required, State => ST.Granted,
         Handle => Bootstrap_ABI.Pending_Word (2));
      T.Entries (6) :=
        (Label => ST.To_Name ("filesystem"), Kind => ST.Endpoint,
         Requirement => ST.Optional, State => ST.Granted,
         Handle => Bootstrap_ABI.Pending_Word (3));
      T.Entries (7) :=
        (Label => ST.To_Name ("tpm"), Kind => ST.Endpoint,
         Requirement => ST.Optional,
         State => (if TPM_Slot /= 0 then ST.Granted else ST.Absent),
         Handle => (if TPM_Slot /= 0 then Bootstrap_ABI.Pending_Word (Unsigned_64 (TPM_Slot)) else 0));
      T.Entries (8) :=
        (Label => ST.To_Name ("hwkey"), Kind => ST.Endpoint,
         Requirement => ST.Optional,
         State => (if HW_Slot /= 0 then ST.Granted else ST.Absent),
         Handle => (if HW_Slot /= 0 then Bootstrap_ABI.Pending_Word (Unsigned_64 (HW_Slot)) else 0));

      ST.Encode (T, Table_Buf, Table_Len);

      --  Build Launch_Arguments header (v4, 0 args/env/dir) + Parameter_Section trailer.
      Block (1) := Unsigned_8 (Unsigned_16 (LA.Format_Version) and 16#FF#);
      Block (2) := Unsigned_8 (Shift_Right (Unsigned_16 (LA.Format_Version), 8) and 16#FF#);
      for I in 1 .. Sec_Len loop
         Block (LA.Header_Bytes + I) := Sec_Bytes (I);
      end loop;
      Block_Len := LA.Header_Bytes + Sec_Len;

      LE.Append (Block, Block_Len, Table_Buf (1 .. Table_Len), Fits);
      if not Fits then
         HC.Close_Bootstrap (Words, Word_Cnt);
         return False;
      end if;

      HC.Make_Envelope_Memory (Block'Address, Unsigned_64 (Block_Len), Env_Mem, Mem_OK);
      if not Mem_OK then
         HC.Close_Bootstrap (Words, Word_Cnt);
         return False;
      end if;

      if not HC.Resume (Child.Child, Child.Control, 0, 0, Expect_Envelope => True) then
         HC.Close_Envelope_Memory (Env_Mem);
         HC.Close_Bootstrap (Words, Word_Cnt);
         return False;
      end if;

      Deliv_OK := HC.Deliver_Bootstrap
        (Target          => Child.Mailbox,
         Words           => Words,
         Count           => Word_Cnt,
         Deadline_Ms     => Deadline_Ms (5_000),
         Envelope_Mem    => Env_Mem,
         Envelope_Bytes  => Unsigned_64 (Block_Len),
         Expect_Envelope => True);
      HC.Close_Envelope_Memory (Env_Mem);
      if not Deliv_OK then
         return False;
      end if;

      --  Wait until secrets.svc registers SP.Service_Role, answering its
      --  non-essential logstore open request with REPLY_ERR so it never blocks.
      for Attempt in 1 .. 100 loop
         declare
            In_Msg : M.Message;
            pragma Warnings (Off, In_Msg);
            From_W : Unsigned_64;
         begin
            From_W := IPC.Receive_Request (In_Msg, 0);
            if From_W /= 0 and then From_W /= Unsigned_64'Last then
               declare
                  Ans : M.Message := M.NULL_MESSAGE;
                  Sent : Boolean;
                  pragma Unreferenced (Sent);
               begin
                  Ans.tag := (label => REPLY_ERR, length => 0, protocol => 0, ipc => <>, reserved => 0);
                  Sent := IPC.Answer_Current (CuBit.Process_IDs.From_Word (From_W), Ans);
               end;
            end if;
         end;
         if M.Registered_Driver (SP.Service_Role) /= M.No_Process then
            Secrets_Ep := Child.Mailbox;
            Secrets_Policy_Ep := HC.Derive (Badged (Secrets_Ep, Read_Write_No_Grant, SP.Policy_Tag));
            Secrets_Admin_Ep  := HC.Derive (Badged (Secrets_Ep, Read_Write_No_Grant, SP.Secrets_Admin_Tag));
            return Valid (Secrets_Policy_Ep) and then Valid (Secrets_Admin_Ep)
              and then Dom.Mark_Broker (Roots.Domain_Authority, Secrets_Ep) = DA.Done;
         end if;
         declare
            Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (25);
            pragma Unreferenced (Ignore);
         begin
            null;
         end;
      end loop;
      return False;
   end Spawn_Secrets_Service;

   ---------------------------------------------------------------------------
   --  Spawn a domain-ceilings-worker bound to Target_Domain and hand it all 4
   --  broker endpoints (with overly-broad wildcard process ACLs!).
   ---------------------------------------------------------------------------
   type Worker_Info is record
      OK      : Boolean := False;
      PID     : M.Process_ID := M.No_Process;
      Mailbox : Endpoint := No_Endpoint;
   end record;

   procedure Send_Worker_Endpoint
     (W : Worker_Info; Slot : Unsigned_64; Ep : Derivation; OK : out Boolean)
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Res : IPC.Call_Result;
   begin
      Msg.tag := (label => Cmd_Store_Endpoint, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Slot, others => 0];
      Res := IPC.Call_With
        (W.Mailbox, Msg, Deadline_Ms (3_000), [1 => IPC.Copied (Ep)], 0);
      OK := Res.Answered and then M.Ending_Of (Res.Tag) = M.Call_Answered and then Msg.words (0) = 1;
   end Send_Worker_Endpoint;

   function Spawn_Worker
     (Name              : String;
      Target_Domain     : DI.Domain_Identity;
      Pkg_ID            : String            := "";
      Sec_Rights        : Unsigned_8        := SP.Right_Read or SP.Right_Write_Only;
      Sec_Pattern       : String            := "*";
      Sec_Tag           : Unsigned_64       := 0;
      Helper_Proto_Mask : LHP.Protocol_Mask := 0;
      Scope_Proto_Mask  : LHP.Protocol_Mask := 0) return Worker_Info is
      Result    : Worker_Info;
      SR        : HC.Spawn_Result;
      Child     : HC.Spawned_Child;
      T         : ST.Table := ST.Empty_Table;
      Table_Buf : ST.Bytes (1 .. ST.Maximum_Table_Bytes) := [others => 0];
      Table_Len : ST.Table_Length := 0;
      Fits      : Boolean := False;
      Block     : LE.Block (1 .. LE.Maximum_Overhead + 64) := [others => 0];
      Block_Len : LE.Block_Length := 0;
      Env_Mem   : Unsigned_64 := Capability_ABI.No_Handle;
      Mem_OK    : Boolean := False;
      No_Words  : HC.Bootstrap_Words (1 .. 0) := [];
      Net_Tag   : Unsigned_64 := 0;
      OK_Step   : Boolean := False;
   begin
      SR := HC.Spawn (Roots.Process_Root, Worker_Storage'Address, Worker_Size, Name,
                      CuBit.Process_IDs.No_Process, (Kind => ST.Standard_Limit));
      if not SR.Spawned then
         return Result;
      end if;
      Child := SR.Value;

      --  Bind process to Target_Domain before Resume, and bridge its mailbox
      --  to System_Domain so the probe can drive it across the membrane.
      if Dom.Bind_Process (Roots.Domain_Authority, Child.Control, Target_Domain) /= DA.Done then
         return Result;
      end if;
      if Dom.Create_Bridge (Roots.Domain_Authority, Child.Mailbox, DI.System_Domain) /= DA.Done then
         return Result;
      end if;

      T.Count := 3;
      T.Entries (1) :=
        (Label => ST.To_Name (ST.Self_Text), Kind => ST.Endpoint,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self));
      T.Entries (2) :=
        (Label => ST.To_Name (ST.Self_Process_Text), Kind => ST.Process,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Process));
      T.Entries (3) :=
        (Label => ST.To_Name (ST.Self_Recv_Text), Kind => ST.Endpoint_Recv,
         Requirement => ST.Required, State => ST.Granted,
         Handle => HC.Table_Word (Child.Child_Self_Recv));

      ST.Encode (T, Table_Buf, Table_Len);
      LE.Append (Block, Block_Len, Table_Buf (1 .. Table_Len), Fits);
      if not Fits then
         return Result;
      end if;

      --  Intentionally install OVERLY BROAD wildcard process ACLs so ONLY
      --  Trust Domain ceilings/partitions restrict this worker!
      if not FS_Grant_Wildcard_ACL (Child.Child, Target_Domain) then
         return Result;
      end if;
      if not Cfg_Grant_Wildcard_ACL (Child.Child) then
         return Result;
      end if;
      if not Net_Install_Wildcard_Scope (Child.Child, Net_Tag) then
         return Result;
      end if;
      declare
         Effective_Pkg : constant String :=
           (if Pkg_ID'Length > 0 then Pkg_ID else "com.cubit.test." & Name);
      begin
         if not Sec_Set_Process_Identity
                  (Child.Child, Target_Domain, Effective_Pkg, Sec_Rights, Sec_Pattern,
                   Helper_Proto_Mask => Helper_Proto_Mask,
                   Scope_Proto_Mask  => Scope_Proto_Mask)
         then
            return Result;
         end if;
      end;

      HC.Make_Envelope_Memory (Block'Address, Unsigned_64 (Block_Len), Env_Mem, Mem_OK);
      if not Mem_OK then
         return Result;
      end if;
      if not HC.Resume (Child.Child, Child.Control, 0, 0, Expect_Envelope => True) then
         HC.Close_Envelope_Memory (Env_Mem);
         return Result;
      end if;
      OK_Step := HC.Deliver_Bootstrap
        (Target          => Child.Mailbox,
         Words           => No_Words,
         Count           => 0,
         Deadline_Ms     => Deadline_Ms (5_000),
         Envelope_Mem    => Env_Mem,
         Envelope_Bytes  => Unsigned_64 (Block_Len),
         Expect_Envelope => True);
      HC.Close_Envelope_Memory (Env_Mem);
      if not OK_Step then
         return Result;
      end if;

      Result.PID := Child.Child;
      Result.Mailbox := Child.Mailbox;

      --  Hand worker all 4 broker endpoints (slots 1..4).
      Send_Worker_Endpoint (Result, 1, Copy (Roots.Filesystem, Read_Write_No_Grant), OK_Step);
      if not OK_Step then
         return Result;
      end if;
      Send_Worker_Endpoint (Result, 2, Badged (Roots.Netstack, Read_Write_No_Grant, Net_Tag), OK_Step);
      if not OK_Step then
         return Result;
      end if;
      Send_Worker_Endpoint (Result, 3, Copy (Roots.Config, Read_Write_No_Grant), OK_Step);
      if not OK_Step then
         return Result;
      end if;
      if Sec_Tag /= 0 then
         Send_Worker_Endpoint (Result, 4, Badged (Secrets_Ep, Read_Write_No_Grant, Sec_Tag), OK_Step);
      else
         Send_Worker_Endpoint (Result, 4, Copy (Secrets_Ep, Read_Write_No_Grant), OK_Step);
      end if;
      if not OK_Step then
         return Result;
      end if;

      Result.OK := True;
      return Result;
   end Spawn_Worker;

   ---------------------------------------------------------------------------
   --  Worker RPC helpers
   ---------------------------------------------------------------------------
   function W_FS_Open (W : Worker_Info; Path : String; Create_Write : Boolean) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Path);
      Msg.tag := (label => Cmd_FS_Open, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Path'Length), 1 => (if Create_Write then 1 else 0), 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1;
   end W_FS_Open;

   function W_Net_Open_UDP
     (W : Worker_Info; Target : String; Keep_Open : Boolean := False) return Boolean
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Target);
      Msg.tag := (label => Cmd_Net_Open_UDP, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Target'Length), 1 => (if Keep_Open then 1 else 0), 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1;
   end W_Net_Open_UDP;

   function W_Net_Resolve_Admitted (W : Worker_Info) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Msg.tag := (label => Cmd_Net_Resolve, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Tag := IPC.Call (W.Mailbox, Msg, Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1;
   end W_Net_Resolve_Admitted;

   function W_Cfg_Set (W : Worker_Info; Key, Val : String) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Key, 0);
      Write_Buf_String (Val, Storage_Offset (Key'Length));
      Msg.tag := (label => Cmd_Cfg_Set, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Key'Length), 1 => Unsigned_64 (Val'Length), 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1;
   end W_Cfg_Set;

   procedure W_Cfg_Get
     (W : Worker_Info; Key : String; OK : out Boolean; Label_Out : out Unsigned_32;
      Val_Out : out String; Val_Len : out Natural)
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      OK := False;
      Label_Out := 0;
      Val_Out := [others => ' '];
      Val_Len := 0;
      Write_Buf_String (Key, 0);
      Msg.tag := (label => Cmd_Cfg_Get, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Key'Length), others => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (4_000));
      if M.Ending_Of (Tag) = M.Call_Answered then
         Label_Out := Unsigned_32 (Msg.words (1) and 16#FFFF_FFFF#);
         if Msg.words (0) = 1 and then Msg.words (2) <= Unsigned_64 (Val_Out'Length) then
            OK := True;
            Val_Len := Natural (Msg.words (2));
            if Val_Len > 0 then
               Val_Out (Val_Out'First .. Val_Out'First + Val_Len - 1) := Read_Buf_String (Val_Len);
            end if;
         end if;
      end if;
   end W_Cfg_Get;

   function W_Sec_Store
     (W : Worker_Info; Name, Val : String; Tier : Unsigned_64 := 0) return Boolean
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Name, 0);
      Write_Buf_String (Val, Storage_Offset (Name'Length));
      Msg.tag := (label => Cmd_Sec_Store, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Name'Length), 1 => Unsigned_64 (Val'Length), 2 => Tier, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1;
   end W_Sec_Store;

   function W_Sec_Is_Stored (W : Worker_Info; Name : String) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Name, 0);
      Msg.tag := (label => Cmd_Sec_Status, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Name'Length), others => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1 and then Msg.words (2) = 1;
   end W_Sec_Is_Stored;

   function W_Sec_Forget (W : Worker_Info; Name : String) return Boolean is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Write_Buf_String (Name, 0);
      Msg.tag := (label => Cmd_Sec_Forget, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Name'Length), others => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1;
   end W_Sec_Forget;

   procedure W_Sec_Use
     (W : Worker_Info; Name : String; OK : out Boolean;
      Val_Out : out String; Val_Len : out Natural; Tier : Unsigned_64 := 0)
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      OK := False;
      Val_Out := [others => ' '];
      Val_Len := 0;
      Write_Buf_String (Name, 0);
      Msg.tag := (label => Cmd_Sec_Use, length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Unsigned_64 (Name'Length), 1 => 0, 2 => Tier, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (4_000));
      if M.Ending_Of (Tag) = M.Call_Answered and then Msg.words (0) = 1
        and then Msg.words (2) <= Unsigned_64 (Val_Out'Length)
      then
         OK := True;
         Val_Len := Natural (Msg.words (2));
         if Val_Len > 0 then
            Val_Out (Val_Out'First .. Val_Out'First + Val_Len - 1) := Read_Buf_String (Val_Len);
         end if;
      end if;
   end W_Sec_Use;

   function W_Try_Set_Ceil (W : Worker_Info; Broker_Slot : Unsigned_64; Domain : DI.Domain_Identity)
     return Unsigned_32
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Msg.tag := (label => Cmd_Try_Set_Ceil, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Broker_Slot, 1 => DI.To_Word (Domain), 2 => 0, 3 => 0];
      Tag := IPC.Call (W.Mailbox, Msg, Deadline_Ms (3_000));
      if M.Ending_Of (Tag) = M.Call_Answered then
         return Unsigned_32 (Msg.words (0) and 16#FFFF_FFFF#);
      end if;
      return 0;
   end W_Try_Set_Ceil;

   procedure W_Sec_Vault_Op
     (W       : Worker_Info;
      Op      : Unsigned_32;
      Tier    : Unsigned_64;
      Slot    : Unsigned_64;
      Key_Str : String;
      KDF     : Unsigned_64;
      Rep_Lbl : out Unsigned_64;
      W0      : out Unsigned_64;
      W1      : out Unsigned_64;
      W3      : out Unsigned_64)
   is
      Msg : M.Message := M.NULL_MESSAGE;
      Tag : M.MessageTag;
   begin
      Rep_Lbl := 0;
      W0 := 0;
      W1 := 0;
      W3 := 0;
      Msg.tag := (label => Cmd_Sec_Vault_Op, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [0 => Unsigned_64 (Op) or Shift_Left (Tier, 32),
         1 => Slot,
         2 => Unsigned_64 (Key_Str'Length),
         3 => KDF];
      if Key_Str'Length > 0 then
         Write_Buf_String (Key_Str, 0);
         Tag := CuBit.Memory_Loans.Call_Lending
           (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (5_000));
      else
         Tag := IPC.Call (W.Mailbox, Msg, Deadline_Ms (5_000));
      end if;
      if M.Ending_Of (Tag) = M.Call_Answered then
         Rep_Lbl := Msg.words (0);
         W0 := Msg.words (1);
         W1 := Msg.words (2);
         W3 := Msg.words (3);
      end if;
   end W_Sec_Vault_Op;

   function W_Sec_Pin_Two_Targets
     (W     : Worker_Info;
      Name  : String;
      Role1 : Unsigned_32; Peer1 : String; Port1 : Unsigned_16; Mask1 : LHP.Protocol_Mask;
      Role2 : Unsigned_32; Peer2 : String; Port2 : Unsigned_16; Mask2 : LHP.Protocol_Mask;
      Tier  : Unsigned_64 := SP.Tier_Domain) return Boolean
   is
      Buf  : array (0 .. 4_095) of Unsigned_8 with Import, Address => IO_Buf.Base;
      Need : constant Unsigned_64 :=
        Unsigned_64 (SP.Target_List_Name_Bytes + 2 * SP.Target_Wire_Entry_Bytes);
      Msg  : M.Message := M.NULL_MESSAGE;
      Tag  : M.MessageTag;

      procedure Put_Target
        (Slot : Natural; R : Unsigned_32; P : String; Prt : Unsigned_16; Mk : LHP.Protocol_Mask)
      is
         Base : constant Natural := SP.Target_List_Name_Bytes + Slot * SP.Target_Wire_Entry_Bytes;
      begin
         Buf (Base)     := Unsigned_8 (R and 16#FF#);
         Buf (Base + 1) := Unsigned_8 (Shift_Right (R, 8) and 16#FF#);
         Buf (Base + 2) := Unsigned_8 (Shift_Right (R, 16) and 16#FF#);
         Buf (Base + 3) := Unsigned_8 (Shift_Right (R, 24) and 16#FF#);
         Buf (Base + 4) := Unsigned_8 (Prt and 16#FF#);
         Buf (Base + 5) := Unsigned_8 (Shift_Right (Prt, 8) and 16#FF#);
         Buf (Base + 6) := Unsigned_8 (P'Length);
         Buf (Base + 7) := Unsigned_8 (Mk);
         for I in 0 .. P'Length - 1 loop
            Buf (Base + 8 + I) := Unsigned_8 (Character'Pos (P (P'First + I)));
         end loop;
      end Put_Target;
   begin
      Buf := [others => 0];
      for I in 0 .. Name'Length - 1 loop
         Buf (I) := Unsigned_8 (Character'Pos (Name (Name'First + I)));
      end loop;
      Put_Target (0, Role1, Peer1, Port1, Mask1);
      Put_Target (1, Role2, Peer2, Port2, Mask2);
      Msg.tag := (label => Cmd_Sec_Set_Targets, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Tier, Unsigned_64 (Name'Length), 2, Need];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered
        and then Msg.words (0) = Unsigned_64 (SP.Reply_OK);
   end W_Sec_Pin_Two_Targets;

   function W_Sec_Set_Target
     (W    : Worker_Info;
      Name : String;
      Role : Unsigned_32;
      Peer : String;
      Port : Unsigned_16;
      Mask : LHP.Protocol_Mask := LHP.Proto_Bit_IMAP_Login;
      Tier : Unsigned_64 := SP.Tier_Domain) return Boolean
   is
      Buf  : array (0 .. 4_095) of Unsigned_8 with Import, Address => IO_Buf.Base;
      Need : constant Unsigned_64 :=
        Unsigned_64 (SP.Target_List_Name_Bytes + SP.Target_Wire_Entry_Bytes);
      Base : constant Natural := SP.Target_List_Name_Bytes;
      Msg  : M.Message := M.NULL_MESSAGE;
      Tag  : M.MessageTag;
   begin
      Buf := [others => 0];
      for I in 0 .. Name'Length - 1 loop
         Buf (I) := Unsigned_8 (Character'Pos (Name (Name'First + I)));
      end loop;
      Buf (Base)     := Unsigned_8 (Role and 16#FF#);
      Buf (Base + 1) := Unsigned_8 (Shift_Right (Role, 8) and 16#FF#);
      Buf (Base + 2) := Unsigned_8 (Shift_Right (Role, 16) and 16#FF#);
      Buf (Base + 3) := Unsigned_8 (Shift_Right (Role, 24) and 16#FF#);
      Buf (Base + 4) := Unsigned_8 (Port and 16#FF#);
      Buf (Base + 5) := Unsigned_8 (Shift_Right (Port, 8) and 16#FF#);
      Buf (Base + 6) := Unsigned_8 (Peer'Length);
      Buf (Base + 7) := Unsigned_8 (Mask);
      for I in 0 .. Peer'Length - 1 loop
         Buf (Base + 8 + I) := Unsigned_8 (Character'Pos (Peer (Peer'First + I)));
      end loop;
      Msg.tag := (label => Cmd_Sec_Set_Targets, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [Tier, Unsigned_64 (Name'Length), 1, Need];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (4_000));
      return M.Ending_Of (Tag) = M.Call_Answered
        and then Msg.words (0) = Unsigned_64 (SP.Reply_OK);
   end W_Sec_Set_Target;

   procedure W_Sec_Login_Fetch
     (W          : Worker_Info;
      Owner_PID  : M.Process_ID;
      Name       : String;
      Peer       : String;
      Port       : Unsigned_16;
      Proto      : LHP.Login_Protocol;
      Attest_Key : Login_Loan_Attestation.Attest_Key;
      Nonce_Seq  : Unsigned_64;
      Reply_Lbl  : out Unsigned_64;
      Reply_W0   : out Unsigned_64;
      Secret_Out : out String;
      Secret_Len : out Natural;
      Tier       : Unsigned_64 := SP.Tier_Domain;
      Tamper_MAC : Boolean     := False)
   is
      Buf      : array (0 .. 4_095) of Unsigned_8 with Import, Address => IO_Buf.Base;
      Msg      : M.Message := M.NULL_MESSAGE;
      Tag      : M.MessageTag;
      Chan_ID  : constant Unsigned_64 := 16#C000_0000_0000_0000# or Nonce_Seq;
      DL_Ms    : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + 10_000;
      Nonce    : Login_Loan_Attestation.Attest_Nonce := [others => 0];
      MAC      : Login_Loan_Attestation.Attest_MAC   := Login_Loan_Attestation.Zero_MAC;
   begin
      Reply_Lbl := 0; Reply_W0 := 0;
      Secret_Out := [others => ' ']; Secret_Len := 0;
      for I in 0 .. 7 loop
         Nonce (SPARKNaCl.N32 (I)) :=
           SPARKNaCl.Byte (Shift_Right (Nonce_Seq, I * 8) and 16#FF#);
      end loop;
      Nonce (15) := 16#A5#;
      Login_Loan_Attestation.Compute_Ticket_MAC
        (Key         => Attest_Key,
         Helper_PID  => M.To_Word (W.PID),
         Owner_PID   => M.To_Word (Owner_PID),
         Channel_ID  => Chan_ID,
         Port        => Port,
         Deadline_Ms => DL_Ms,
         Nonce       => Nonce,
         Peer        => Peer,
         MAC         => MAC);
      if Tamper_MAC then
         MAC (0) := MAC (0) xor 16#FF#;
      end if;

      Buf := [others => 0];
      Buf (LHP.Fetch_Off_Name_Len) := Unsigned_8 (Name'Length);
      Buf (LHP.Fetch_Off_Peer_Len) := Unsigned_8 (Peer'Length);
      for I in 0 .. Name'Length - 1 loop
         Buf (LHP.Fetch_Off_Name + I) := Unsigned_8 (Character'Pos (Name (Name'First + I)));
      end loop;
      for I in 0 .. Peer'Length - 1 loop
         Buf (LHP.Fetch_Off_Peer + I) := Unsigned_8 (Character'Pos (Peer (Peer'First + I)));
      end loop;
      for I in 0 .. 7 loop
         Buf (LHP.Fetch_Off_Channel_ID + I) := Unsigned_8 (Shift_Right (Chan_ID, I * 8) and 16#FF#);
         Buf (LHP.Fetch_Off_Deadline + I)   := Unsigned_8 (Shift_Right (DL_Ms, I * 8) and 16#FF#);
      end loop;
      for I in 0 .. LHP.Attest_Nonce_Bytes - 1 loop
         Buf (LHP.Fetch_Off_Nonce + I) := Unsigned_8 (Nonce (SPARKNaCl.N32 (I)));
      end loop;
      for I in 0 .. LHP.Attest_MAC_Bytes - 1 loop
         Buf (LHP.Fetch_Off_MAC + I) := Unsigned_8 (MAC (SPARKNaCl.N32 (I)));
      end loop;
      Msg.tag := (label => Cmd_Sec_Login_Fetch, length => 4, protocol => 0, ipc => <>, reserved => 0);
      Msg.words :=
        [Tier, M.To_Word (Owner_PID), Unsigned_64 (Port),
         Unsigned_64 (LHP.Login_Protocol'Enum_Rep (Proto))];
      Tag := CuBit.Memory_Loans.Call_Lending
        (W.Mailbox, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (4_000));
      if M.Ending_Of (Tag) = M.Call_Answered then
         Reply_Lbl := Msg.words (0);
         Reply_W0  := Msg.words (1);
         if Reply_Lbl = Unsigned_64 (SP.Reply_OK) and then Reply_W0 in 1 .. 256 then
            declare
               N : constant Natural := Natural'Min (Natural (Reply_W0), Secret_Out'Length);
            begin
               Secret_Len := N;
               for I in 0 .. N - 1 loop
                  Secret_Out (Secret_Out'First + I) :=
                    Character'Val (Buf (LHP.Fetch_Reply_Off_Secret + I));
               end loop;
            end;
         end if;
      end if;
   end W_Sec_Login_Fetch;

   ---------------------------------------------------------------------------
   --  Main test sequence
   ---------------------------------------------------------------------------
   Work_Dom, Sub_Dom, Web_Dom, Vault_Dom : Dom.Create_Result;
   Work_W, Sub_W, Web_W, Vault_W         : Worker_Info;
   Got_OK  : Boolean;
   Got_Lbl : Unsigned_32;
   Got_Buf : String (1 .. 64);
   Got_Len : Natural;
begin
   if not Roots.Valid then
      Idle;
   end if;
   HC.Use_Self_Process (Roots.Self_Process);
   IPC.Use_Own_Endpoint (Roots.Self_Recv);
   IPC.Accept_Handles (4);

   --  Register as DRIVER_PROCMGR so all brokers authenticate our admin calls.
   declare
      Ignore_Reg : constant Unsigned_64 :=
        M.registerDriver (M.DRIVER_PROCMGR, Roots.Registration);
      pragma Unreferenced (Ignore_Reg);
   begin
      null;
   end;

   --  Signal devmgr OP_READY so bootstrap completes cleanly.
   declare
      OP_READY : constant Unsigned_32 := 16#FF00#;
      Ready_Msg : M.Message := M.NULL_MESSAGE;
      Ignore_Tag : M.MessageTag;
   begin
      Ready_Msg.tag := (label => OP_READY, length => 0, protocol => 0, ipc => <>, reserved => 0);
      Ignore_Tag := M.capSend (Roots.Ready, Ready_Msg, M.Wait_Forever);
   end;

   Say ("starting Slice 3 broker ceilings & isolation probe");

   CuBit.Memory_Loans.Create_Mapped (2, IO_Buf, IO_Buf_OK);
   Check (IO_Buf_OK and then Valid (Roots.Domain_Authority),
          "Bootstrap IO buffer and CAP_DOMAIN root present");

   --  Mark live initrd brokers as kernel Broker_Endpoints.
   Check (Dom.Mark_Broker (Roots.Domain_Authority, Roots.Filesystem) = DA.Done
          and then Dom.Mark_Broker (Roots.Domain_Authority, Roots.Netstack) = DA.Done
          and then Dom.Mark_Broker (Roots.Domain_Authority, Roots.Config) = DA.Done,
          "Mark filesystem, netstack, config as kernel Broker_Endpoints");

   --  Load worker, tpm.drv, hwkey.svc, and secrets.svc ELFs from filesystem.
   Check (Load_ELF ("/domain-ceilings-worker.app", Worker_Storage, Worker_Size),
          "Load domain-ceilings-worker.app from filesystem");
   Check (Load_ELF ("/tpm.drv", Secrets_Storage, Secrets_Size)
          and then Spawn_TPM_Driver,
          "SEC-029.4: Ring-3 tpm.drv spawned with narrowed 20 KiB TPM MMIO capability");
   Check (Load_ELF ("/hwkey.svc", Secrets_Storage, Secrets_Size),
          "Slice C: Load hwkey.svc from filesystem");
   Check (Spawn_HWKey_Service,
          "Slice C: Spawn live hwkey.svc in System_Domain (role 54)");
   Check (Load_ELF ("/secrets.svc", Secrets_Storage, Secrets_Size),
          "Load secrets.svc from filesystem");
   Check (Spawn_Secrets_Service,
          "Spawn live secrets.svc and mark as kernel Broker_Endpoint");

   --  Mint 4 Trust Domains: Work, Work_Child (under Work), Web (Shielded), Vault (Shielded).
   Work_Dom := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => False);
   Sub_Dom := Dom.Create (Roots.Domain_Authority, Work_Dom.Domain, Shielded => False);
   Web_Dom := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => True);
   Vault_Dom := Dom.Create (Roots.Domain_Authority, DI.No_Domain, Shielded => True);
   Check (Work_Dom.Outcome = DA.Done and then Sub_Dom.Outcome = DA.Done
          and then Web_Dom.Outcome = DA.Done and then Vault_Dom.Outcome = DA.Done,
          "Mint Work, Work_Child, Web, and Vault Trust Domains");

   --  Spawn 4 workers with wildcard process ACLs across all 4 brokers.
   Work_W := Spawn_Worker ("work-worker", Work_Dom.Domain);
   Sub_W := Spawn_Worker ("sub-worker", Sub_Dom.Domain);
   Web_W := Spawn_Worker ("web-worker", Web_Dom.Domain);
   Vault_W := Spawn_Worker ("vault-worker", Vault_Dom.Domain);
   Check (Work_W.OK and then Sub_W.OK and then Web_W.OK and then Vault_W.OK,
          "Spawn 4 domain workers with wildcard process ACLs");

   if not (Work_W.OK and then Sub_W.OK and then Web_W.OK and then Vault_W.OK) then
      Say ("done FAIL");
      Idle;
   end if;

   ---------------------------------------------------------------------------
   --  1. Filesystem two-tier ceilings (Domain_Ceiling ∩ Process_Scope)
   ---------------------------------------------------------------------------
   FS_Mkdir ("@nvme:0/domains");
   FS_Mkdir ("@nvme:0/domains/work");
   FS_Mkdir ("@nvme:0/domains/work/sub");
   FS_Mkdir ("@nvme:0/domains/web");
   Check (FS_Seed_File ("@nvme:0/domains/work/secret.txt")
          and then FS_Seed_File ("@nvme:0/domains/work/sub/ok.txt"),
          "Seed @nvme:0/domains/work/secret.txt and sub/ok.txt");

   --  Fail-closed BEFORE any domain ceiling is installed (even with wildcard ACL!).
   Check (not W_FS_Open (Web_W, "@nvme:0/domains/work/secret.txt", Create_Write => False),
          "FS fail-closed: unconfigured domain refused despite wildcard process ACL");

   Check (FS_Set_Domain_Ceiling (Work_Dom.Domain, "@nvme:0/domains/work")
          and then FS_Set_Domain_Ceiling (Sub_Dom.Domain, "@nvme:0/domains/work/sub")
          and then FS_Set_Domain_Ceiling (Web_Dom.Domain, "@nvme:0/domains/web")
          and then FS_Set_Domain_Ceiling (Vault_Dom.Domain, ""),
          "Install FS domain ceilings (Work, Work_Child, Web, Vault=deny-all)");

   Check (W_FS_Open (Work_W, "@nvme:0/domains/work/secret.txt", Create_Write => False),
          "FS: Work reads @nvme:0/domains/work/secret.txt inside its ceiling");
   Check (W_FS_Open (Work_W, "@nvme:0/domains/work/new.txt", Create_Write => True),
          "FS: Work creates @nvme:0/domains/work/new.txt inside its ceiling");
   Check (W_FS_Open (Web_W, "@nvme:0/domains/web/cache.txt", Create_Write => True),
          "FS: Web creates @nvme:0/domains/web/cache.txt inside its ceiling");
   Check (not W_FS_Open (Web_W, "@nvme:0/domains/work/secret.txt", Create_Write => False),
          "FS: Web REFUSED @nvme:0/domains/work/secret.txt despite wildcard process ACL");
   Check (W_FS_Open (Sub_W, "@nvme:0/domains/work/sub/ok.txt", Create_Write => False),
          "FS: Work_Child reads @nvme:0/domains/work/sub/ok.txt inside narrowed ceiling");
   Check (not W_FS_Open (Sub_W, "@nvme:0/domains/work/secret.txt", Create_Write => False),
          "FS: Work_Child REFUSED parent @nvme:0/domains/work/secret.txt despite wildcard ACL");
   Check (not W_FS_Open (Vault_W, "@nvme:0/domains/work/secret.txt", Create_Write => False)
          and then not W_FS_Open (Vault_W, "@nvme:0/domains/web/cache.txt", Create_Write => False),
          "FS: Vault (0-entry ceiling) REFUSED all files");
   Check (Broker_Lifecycle (Roots.Filesystem, DCA.Op_Freeze_Domain, Work_Dom.Domain)
          and then not W_FS_Open (Work_W, "@nvme:0/domains/work/secret.txt", Create_Write => False),
          "FS: Freeze_Domain blocks Work opens");
   Check (Broker_Lifecycle (Roots.Filesystem, DCA.Op_Unfreeze_Domain, Work_Dom.Domain)
          and then W_FS_Open (Work_W, "@nvme:0/domains/work/secret.txt", Create_Write => False),
          "FS: Unfreeze_Domain restores Work opens");

   ---------------------------------------------------------------------------
   --  2. Netstack two-tier ceilings (RFC1918, offline, DNS, Max_Conns, Freeze)
   ---------------------------------------------------------------------------
   Check (Net_Set_Domain_Ceiling (Work_Dom.Domain, DCA.Net_Full, Max_Conns => 2)
          and then Net_Set_Domain_Ceiling (Web_Dom.Domain, DCA.Net_Web, Max_Conns => 4)
          and then Net_Set_Domain_Ceiling (Vault_Dom.Domain, DCA.Net_Offline, Max_Conns => 0),
          "Install Netstack ceilings (Work=Full/cap2, Web=PublicOnly, Vault=Offline)");

   Check (W_Net_Open_UDP (Web_W, "@net:udp:93.184.216.34:443"),
          "Net: Web ALLOWED public IPv4 93.184.216.34:443");
   Check (not W_Net_Open_UDP (Web_W, "@net:udp:192.168.1.1:80"),
          "Net: Web REFUSED RFC1918 192.168.1.1:80 despite 0.0.0.0/0 process scope");
   Check (not W_Net_Open_UDP (Web_W, "@net:udp:10.0.0.1:443"),
          "Net: Web REFUSED RFC1918 10.0.0.1:443 despite 0.0.0.0/0 process scope");
   Check (not W_Net_Open_UDP (Web_W, "@net:udp:172.16.0.1:80"),
          "Net: Web REFUSED RFC1918 172.16.0.1:80 despite 0.0.0.0/0 process scope");
   Check (not W_Net_Open_UDP (Web_W, "@net:udp:127.0.0.1:80"),
          "Net: Web REFUSED loopback 127.0.0.1:80 despite 0.0.0.0/0 process scope");
   Check (W_Net_Open_UDP (Work_W, "@net:udp:192.168.1.1:80", Keep_Open => True)
          and then W_Net_Open_UDP (Work_W, "@net:udp:10.0.0.1:80", Keep_Open => True),
          "Net: Work (Full/cap2) ALLOWED 2 RFC1918 connections");
   Check (not W_Net_Open_UDP (Work_W, "@net:udp:93.184.216.34:80", Keep_Open => True),
          "Net: Work (cap2) REFUSED 3rd concurrent connection");
   Check (not W_Net_Open_UDP (Vault_W, "@net:udp:93.184.216.34:443"),
          "Net: Vault (Offline) REFUSED public 93.184.216.34:443 despite 0.0.0.0/0 scope");
   Check (not W_Net_Resolve_Admitted (Vault_W),
          "Net: Vault (Offline) REFUSED OP_NET_RESOLVE");
   Check (W_Net_Resolve_Admitted (Web_W),
          "Net: Web (Allow_DNS) ADMITTED OP_NET_RESOLVE");
   Check (Broker_Lifecycle (Roots.Network_Policy, DCA.Op_Freeze_Domain, Web_Dom.Domain)
          and then not W_Net_Open_UDP (Web_W, "@net:udp:93.184.216.34:443")
          and then not W_Net_Resolve_Admitted (Web_W),
          "Net: Freeze_Domain blocks Web opens and DNS");
   Check (Broker_Lifecycle (Roots.Network_Policy, DCA.Op_Unfreeze_Domain, Web_Dom.Domain)
          and then W_Net_Open_UDP (Web_W, "@net:udp:93.184.216.34:443"),
          "Net: Unfreeze_Domain restores Web opens");

   ---------------------------------------------------------------------------
   --  3. Config broker_partitioned isolation + System_RO + Freeze
   ---------------------------------------------------------------------------
   Check (Cfg_Seed_System ("system/banner", "cubit-sys"),
          "Config: seed system/banner from System_Domain");
   Check (Cfg_Set_Domain_Ceiling (Work_Dom.Domain, Isolated_RW => True, Allow_System_RO => True)
          and then Cfg_Set_Domain_Ceiling (Web_Dom.Domain, Isolated_RW => True),
          "Config: install domain policies (Work=RW+SysRO, Web=RW-only)");

   Check (W_Cfg_Set (Work_W, "app/theme", "work-dark")
          and then W_Cfg_Set (Web_W, "app/theme", "web-light"),
          "Config: Work and Web each write same key app/theme");
   W_Cfg_Get (Work_W, "app/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
   Check (Got_OK and then Got_Len = 9 and then Got_Buf (1 .. 9) = "work-dark",
          "Config: Work reads its own app/theme = work-dark");
   W_Cfg_Get (Web_W, "app/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
   Check (Got_OK and then Got_Len = 9 and then Got_Buf (1 .. 9) = "web-light",
          "Config: Web reads its own app/theme = web-light (isolated from Work)");
   W_Cfg_Get (Work_W, "system/banner", Got_OK, Got_Lbl, Got_Buf, Got_Len);
   Check (Got_OK and then Got_Len = 9 and then Got_Buf (1 .. 9) = "cubit-sys",
          "Config: Work reads system/banner via Config_Allow_System_RO");
   W_Cfg_Get (Web_W, "system/banner", Got_OK, Got_Lbl, Got_Buf, Got_Len);
   Check (not Got_OK,
          "Config: Web cannot read system/banner (Config_Allow_System_RO clear)");
   Check (not W_Cfg_Set (Work_W, "system/banner", "pwned"),
          "Config: Work REFUSED overwriting system/banner");
   Check (Broker_Lifecycle (Roots.Config, DCA.Op_Freeze_Domain, Work_Dom.Domain),
          "Config: Freeze_Domain(Work) accepted");
   W_Cfg_Get (Work_W, "app/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
   Check (not Got_OK and then Got_Lbl = REPLY_ACCESS_DENIED,
          "Config: frozen Work receives REPLY_ACCESS_DENIED");
   Check (Broker_Lifecycle (Roots.Config, DCA.Op_Unfreeze_Domain, Work_Dom.Domain),
          "Config: Unfreeze_Domain(Work) accepted");
   W_Cfg_Get (Work_W, "app/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
   Check (Got_OK and then Got_Len = 9 and then Got_Buf (1 .. 9) = "work-dark",
          "Config: unfrozen Work reads app/theme again");

   ---------------------------------------------------------------------------
   --  4. Secrets broker_partitioned + Principal Claims + Freeze
   ---------------------------------------------------------------------------
   Check (Sec_Set_Domain_Ceiling
            (Secrets_Ep, Work_Dom.Domain, Require_Local => True,
             Min_Auth => DCA.Auth_Password_Or_PIN, Current_Auth => DCA.Auth_Password_Or_PIN,
             Local_Present => True)
          and then Sec_Set_Domain_Ceiling
            (Secrets_Ep, Web_Dom.Domain,
             Min_Auth => DCA.Auth_Unauthenticated, Current_Auth => DCA.Auth_Unauthenticated,
             Local_Present => False)
          and then Sec_Set_Domain_Ceiling
            (Secrets_Ep, Vault_Dom.Domain,
             Require_Local => True, Require_Step_Up => True,
             Min_Auth => DCA.Auth_Hardware_Key, Current_Auth => DCA.Auth_Password_Or_PIN,
             Local_Present => True),
          "Secrets: install domain policies + Principal Claims");

   Check (W_Sec_Store (Work_W, "api-key", "work-secret-42")
          and then W_Sec_Is_Stored (Work_W, "api-key"),
          "Secrets: Work stores api-key");
   Check (not W_Sec_Is_Stored (Web_W, "api-key"),
          "Secrets: Web Status(api-key) sees 0 (isolated from Work)");
   W_Sec_Use (Web_W, "api-key", Got_OK, Got_Buf, Got_Len);
   Check (not Got_OK,
          "Secrets: Web Use(api-key) REFUSED");
   Check (W_Sec_Forget (Web_W, "api-key") and then W_Sec_Is_Stored (Work_W, "api-key"),
          "Secrets: Web Forget(api-key) does NOT affect Work vault");
   W_Sec_Use (Work_W, "api-key", Got_OK, Got_Buf, Got_Len);
   Check (Got_OK and then Got_Len = 14 and then Got_Buf (1 .. 14) = "work-secret-42",
          "Secrets: Work Use(api-key) succeeds with valid claims");
   Check (Broker_Lifecycle (Secrets_Ep, DCA.Op_Freeze_Domain, Work_Dom.Domain),
          "Secrets: Freeze_Domain(Work) locks vault");
   W_Sec_Use (Work_W, "api-key", Got_OK, Got_Buf, Got_Len);
   Check (not Got_OK,
          "Secrets: locked Work Use(api-key) REFUSED");
   Check (Broker_Lifecycle (Secrets_Ep, DCA.Op_Unfreeze_Domain, Work_Dom.Domain),
          "Secrets: Unfreeze_Domain(Work) unlocks vault");
   W_Sec_Use (Work_W, "api-key", Got_OK, Got_Buf, Got_Len);
   Check (Got_OK and then Got_Len = 14 and then Got_Buf (1 .. 14) = "work-secret-42",
          "Secrets: unlocked Work Use(api-key) succeeds again");

   --  Principal Claims step-up & local-presence gating on Vault.
   --  SEC-027.3 (H3): Store ALSO requires satisfied claims (Current_Auth >= Min_Auth).
   Check (not W_Sec_Store (Vault_W, "vault-key", "top-secret"),
          "Secrets: Vault Store REFUSED when Current_Auth(1) < Min_Auth(2)");
   Check (Sec_Set_Domain_Ceiling
            (Secrets_Ep, Vault_Dom.Domain,
             Require_Local => True, Require_Step_Up => True,
             Min_Auth => DCA.Auth_Hardware_Key, Current_Auth => DCA.Auth_Hardware_Key,
             Local_Present => True, Confirmed_Recently => True)
          and then W_Sec_Store (Vault_W, "vault-key", "top-secret")
          and then Sec_Set_Domain_Ceiling
            (Secrets_Ep, Vault_Dom.Domain,
             Require_Local => True, Require_Step_Up => True,
             Min_Auth => DCA.Auth_Hardware_Key, Current_Auth => DCA.Auth_Password_Or_PIN,
             Local_Present => True, Confirmed_Recently => True),
          "Secrets: Vault stores vault-key");
   W_Sec_Use (Vault_W, "vault-key", Got_OK, Got_Buf, Got_Len);
   Check (not Got_OK,
          "Secrets: Vault Use REFUSED when Current_Auth(1) < Min_Auth(2)");
   Check (Sec_Set_Domain_Ceiling
            (Secrets_Ep, Vault_Dom.Domain,
             Require_Local => True, Require_Step_Up => True,
             Min_Auth => DCA.Auth_Hardware_Key, Current_Auth => DCA.Auth_Hardware_Key,
             Local_Present => True, Confirmed_Recently => True),
          "Secrets: step up Vault claims to Hardware_Key + Local_Present");
   W_Sec_Use (Vault_W, "vault-key", Got_OK, Got_Buf, Got_Len);
   Check (Got_OK and then Got_Len = 10 and then Got_Buf (1 .. 10) = "top-secret",
          "Secrets: Vault Use succeeds after Hardware_Key step-up");
   Check (Sec_Set_Domain_Ceiling
            (Secrets_Ep, Vault_Dom.Domain,
             Require_Local => True, Require_Step_Up => True,
             Min_Auth => DCA.Auth_Hardware_Key, Current_Auth => DCA.Auth_Hardware_Key,
             Local_Present => False),
          "Secrets: drop Local_Present on Vault");
   W_Sec_Use (Vault_W, "vault-key", Got_OK, Got_Buf, Got_Len);
   Check (not Got_OK,
          "Secrets: Vault Use REFUSED when Local_Present=False");

   ---------------------------------------------------------------------------
   --  5. Non-admin refusal on broker Op_Set_Domain_Ceiling
   ---------------------------------------------------------------------------
   Check (W_Try_Set_Ceil (Web_W, 1, Web_Dom.Domain) = DCA.Reply_Broker_Denied
          and then W_Try_Set_Ceil (Web_W, 3, Web_Dom.Domain) = DCA.Reply_Broker_Denied
          and then W_Try_Set_Ceil (Web_W, 4, Web_Dom.Domain) = DCA.Reply_Broker_Denied,
          "Non-admin Web worker REFUSED Op_Set_Domain_Ceiling on FS, Config, Secrets");

   ---------------------------------------------------------------------------
   --  6. Revoke_Domain purges state across all 4 brokers
   ---------------------------------------------------------------------------
   Check (Broker_Lifecycle (Roots.Filesystem, DCA.Op_Revoke_Domain, Work_Dom.Domain)
          and then Broker_Lifecycle (Roots.Network_Policy, DCA.Op_Revoke_Domain, Work_Dom.Domain)
          and then Broker_Lifecycle (Roots.Config, DCA.Op_Revoke_Domain, Work_Dom.Domain)
          and then Broker_Lifecycle (Secrets_Ep, DCA.Op_Revoke_Domain, Work_Dom.Domain),
          "Revoke_Domain(Work) across FS, Netstack, Config, Secrets");

   Check (not W_FS_Open (Work_W, "@nvme:0/domains/work/secret.txt", Create_Write => False),
          "FS: Work refused after Revoke_Domain");
   Check (not W_Net_Open_UDP (Work_W, "@net:udp:93.184.216.34:443"),
          "Net: Work refused after Revoke_Domain");

   --  Re-provision fresh empty ceilings for Work on Config & Secrets to prove
   --  old data was genuinely wiped (not merely hidden behind denial)!
   Check (Cfg_Set_Domain_Ceiling (Work_Dom.Domain, Isolated_RW => True)
          and then Cfg_Grant_Wildcard_ACL (Work_W.PID),
          "Config: re-provision Work after Revoke_Domain");
   W_Cfg_Get (Work_W, "app/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
   Check (not Got_OK,
          "Config: Work app/theme was purged on Revoke_Domain");

   Check (Sec_Set_Domain_Ceiling
            (Secrets_Ep, Work_Dom.Domain,
             Min_Auth => DCA.Auth_Unauthenticated, Current_Auth => DCA.Auth_Unauthenticated,
             Local_Present => False)
          and then not W_Sec_Is_Stored (Work_W, "api-key"),
          "Secrets: Work api-key was wiped on Revoke_Domain");

   ---------------------------------------------------------------------------
   --  7. Slice A: 6-level kernel nesting + simultaneous Human & Agent roots
   --     with @system/users/... ceilings and independent per-root claims
   ---------------------------------------------------------------------------
   declare
      D0, D1, D2, D3, D4, D5 : Dom.Create_Result;
      Alice_Dom, Agent_Dom   : Dom.Create_Result;
      Alice_W, Agent_W       : Worker_Info;
   begin
      --  7a. Verify 6-level Trust Domain nesting (depth 0..5 <= Max_Depth=7)
      --      and atomic O(1) subtree revocation.
      D0 := Dom.Create (Roots.Domain_Authority, DI.No_Domain, False);
      D1 := Dom.Create (Roots.Domain_Authority, D0.Domain, False);
      D2 := Dom.Create (Roots.Domain_Authority, D1.Domain, False);
      D3 := Dom.Create (Roots.Domain_Authority, D2.Domain, True);
      D4 := Dom.Create (Roots.Domain_Authority, D3.Domain, True);
      D5 := Dom.Create (Roots.Domain_Authority, D4.Domain, True);
      Check (D0.Outcome = DA.Done and then D1.Outcome = DA.Done
             and then D2.Outcome = DA.Done and then D3.Outcome = DA.Done
             and then D4.Outcome = DA.Done and then D5.Outcome = DA.Done,
             "Multi-level: create 6-level Trust Domain hierarchy (depth 0..5)");
      Check (Dom.Revoke (Roots.Domain_Authority, D0.Domain) = DA.Done,
             "Multi-level: O(1) subtree Revoke clears 6-level hierarchy");

      --  7b. Simultaneous Human (Alice) and Autonomous Agent root domains on
      --      hardware-agnostic @system/users/... storage ceilings.
      Alice_Dom := Dom.Create (Roots.Domain_Authority, DI.No_Domain, False);
      Agent_Dom := Dom.Create (Roots.Domain_Authority, DI.No_Domain, False);
      Check (Alice_Dom.Outcome = DA.Done and then Agent_Dom.Outcome = DA.Done,
             "Multi-root: create simultaneous Alice and Agent root domains");

      FS_Mkdir ("@system/users");
      FS_Mkdir ("@system/users/alice");
      FS_Mkdir ("@system/users/agent");
      Check (FS_Seed_File ("@system/users/alice/note.txt")
             and then FS_Seed_File ("@system/users/agent/task.txt"),
             "Multi-root: seed @system/users/alice/note.txt and agent/task.txt");

      Check (FS_Set_Domain_Ceiling (Alice_Dom.Domain, "@system/users/alice")
             and then FS_Set_Domain_Ceiling (Agent_Dom.Domain, "@system/users/agent"),
             "Multi-root: install @system/users/... FS ceilings");
      Check (Sec_Set_Domain_Ceiling
               (Secrets_Ep, Alice_Dom.Domain,
                Require_Local => True, Require_Step_Up => True,
                Min_Auth => DCA.Auth_Hardware_Key, Current_Auth => DCA.Auth_Hardware_Key,
                Local_Present => True, Confirmed_Recently => True)
             and then Sec_Set_Domain_Ceiling
               (Secrets_Ep, Agent_Dom.Domain,
                Require_Local => True,
                Min_Auth => DCA.Auth_Hardware_Key, Current_Auth => DCA.Auth_Unauthenticated,
                Local_Present => False),
             "Multi-root: install independent Alice (Hardware_Key) and Agent (Unattended) claims");

      Alice_W := Spawn_Worker
        ("alice-worker", Alice_Dom.Domain,
         Sec_Rights => SP.Right_Read or SP.Right_Write_Only or SP.Right_Admin,
         Sec_Tag    => SP.Secrets_Admin_Tag);
      Agent_W := Spawn_Worker ("agent-worker", Agent_Dom.Domain);
      Check (Alice_W.OK and then Agent_W.OK,
             "Multi-root: spawn simultaneous Alice and Agent workers");

      if Alice_W.OK and then Agent_W.OK then
         Check (W_FS_Open (Alice_W, "@system/users/alice/note.txt", Create_Write => False)
                and then not W_FS_Open (Alice_W, "@system/users/agent/task.txt", Create_Write => False),
                "Multi-root FS: Alice reads @system/users/alice and is REFUSED agent");
         Check (W_FS_Open (Agent_W, "@system/users/agent/task.txt", Create_Write => False)
                and then not W_FS_Open (Agent_W, "@system/users/alice/note.txt", Create_Write => False),
                "Multi-root FS: Agent reads @system/users/agent and is REFUSED alice");

         --  RO volume browsing + hard TCB secrets & cross-zone exclusions:
         --  granting RO "@system" alongside RW "@system/users/alice" allows
         --  reading system files while still refusing writes, @system/secrets,
         --  and other zones/users under @system/users/... or @system/zones/...
         FS_Mkdir ("@system/secrets");
         FS_Mkdir ("@system/zones");
         FS_Mkdir ("@system/zones/other");
         Check (FS_Seed_File ("@system/public-ro.txt")
                and then FS_Seed_File ("@system/secrets/tcb-guard.bin")
                and then FS_Seed_File ("@system/zones/other/priv.txt"),
                "RO volume guard: seed public-ro, TCB secrets, and other zone files");
         Check (FS_Set_Domain_Ceiling (Alice_Dom.Domain, "@system", Rights => 1, Append => True),
                "RO volume guard: append RO @system to Alice ceiling");
         Check (W_FS_Open (Alice_W, "@system/public-ro.txt", Create_Write => False)
                and then not W_FS_Open (Alice_W, "@system/public-ro.txt", Create_Write => True)
                and then W_FS_Open (Alice_W, "@system/users/alice/note.txt", Create_Write => False),
                "RO volume guard: Alice reads @system/public-ro.txt (RO only) and keeps own zone");
         Check (not W_FS_Open (Alice_W, "@system/secrets/tcb-guard.bin", Create_Write => False)
                and then not W_FS_Open (Alice_W, "@system/users/agent/task.txt", Create_Write => False)
                and then not W_FS_Open (Alice_W, "@system/zones/other/priv.txt", Create_Write => False),
                "RO volume guard: RO @system hard-denies @system/secrets and other Zones/Users");
         Check (FS_Set_Domain_Ceiling (Alice_Dom.Domain, "@system/users/alice"),
                "RO volume guard: restore Alice zone-only FS ceiling");

         --  SEC-027.3 (H3): Alice (Hardware_Key claims) stores owner-key;
         --  unattended Agent (Current_Auth < Min_Auth) is refused Store as well as Use.
         Check (W_Sec_Store (Alice_W, "owner-key", "alice-hw-secret")
                and then not W_Sec_Store (Agent_W, "agent-tok", "agent-secret"),
                "Multi-root Secrets: Alice stores partition secret; unattended Agent refused Store");
         W_Sec_Use (Alice_W, "owner-key", Got_OK, Got_Buf, Got_Len);
         Check (Got_OK and then Got_Len = 15 and then Got_Buf (1 .. 15) = "alice-hw-secret",
                "Multi-root Secrets: Alice unlocks owner-key with Hardware_Key claim");
         W_Sec_Use (Agent_W, "owner-key", Got_OK, Got_Buf, Got_Len);
         Check (not Got_OK,
                "Multi-root Secrets: Agent REFUSED Alice owner-key");
         W_Sec_Use (Agent_W, "agent-tok", Got_OK, Got_Buf, Got_Len);
         Check (not Got_OK,
                "Multi-root Secrets: Unattended Agent REFUSED key-gated secret");

         --  Slice B: 3-tier Config fallback (Zone -> Principal_Root -> System).
         declare
            Alice_Work_Dom : constant Dom.Create_Result :=
              Dom.Create (Roots.Domain_Authority, Alice_Dom.Domain, False);
            Alice_Work_W   : Worker_Info;
         begin
            Check (Alice_Work_Dom.Outcome = DA.Done,
                   "Config 3-tier: create Alice/Work child Zone");
            if Alice_Work_Dom.Outcome = DA.Done then
               Check (Cfg_Set_Domain_Ceiling
                        (Alice_Dom.Domain, Isolated_RW => True, Allow_System_RO => True)
                      and then Cfg_Set_Domain_Ceiling (Agent_Dom.Domain, Isolated_RW => True),
                      "Config 3-tier: provision Alice root and Agent root");
               --  Provision Alice/Work with Root_Domain = Alice_Dom.Domain.
               Check (Cfg_Set_Domain_Ceiling
                        (Alice_Work_Dom.Domain,
                         Isolated_RW     => True,
                         Allow_System_RO => True,
                         Parent_Domain   => Alice_Dom.Domain),
                      "Config 3-tier: bind Alice/Work Root_Domain = Alice");

               Alice_Work_W := Spawn_Worker ("alice-work", Alice_Work_Dom.Domain);
               Check (Alice_Work_W.OK, "Config 3-tier: spawn Alice/Work worker");
               if Alice_Work_W.OK then
                  Check (W_Cfg_Set (Alice_W, "user/theme", "alloy-alice"),
                         "Config 3-tier: Alice root stores user/theme = alloy-alice");
                  --  Tier 2 fallback: Alice/Work inherits Alice root's user/theme.
                  W_Cfg_Get (Alice_Work_W, "user/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
                  Check (Got_OK and then Got_Len = 11 and then Got_Buf (1 .. 11) = "alloy-alice",
                         "Config 3-tier: Alice/Work inherits Alice root user/theme");
                  --  Isolation: Agent CANNOT see Alice's user/theme!
                  W_Cfg_Get (Agent_W, "user/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
                  Check (not Got_OK,
                         "Config 3-tier: Agent REFUSED Alice root user/theme");
                  --  Tier 1 override: Alice/Work overrides locally without mutating Alice root.
                  Check (W_Cfg_Set (Alice_Work_W, "user/theme", "work-override"),
                         "Config 3-tier: Alice/Work overrides user/theme locally");
                  W_Cfg_Get (Alice_Work_W, "user/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
                  Check (Got_OK and then Got_Len = 13 and then Got_Buf (1 .. 13) = "work-override",
                         "Config 3-tier: Alice/Work reads its own Tier 1 override");
                  W_Cfg_Get (Alice_W, "user/theme", Got_OK, Got_Lbl, Got_Buf, Got_Len);
                  Check (Got_OK and then Got_Len = 11 and then Got_Buf (1 .. 11) = "alloy-alice",
                         "Config 3-tier: Alice root unchanged by child Zone override");
                  --  Tier 3 fallback: Alice/Work reads System default system/banner.
                  W_Cfg_Get (Alice_Work_W, "system/banner", Got_OK, Got_Lbl, Got_Buf, Got_Len);
                  Check (Got_OK and then Got_Len = 9 and then Got_Buf (1 .. 9) = "cubit-sys",
                         "Config 3-tier: Alice/Work falls back to Tier 3 system/banner");
               end if;
            end if;
         end;

         --  Revoke Agent root completely and prove Alice keeps running untouched.
         Check (Dom.Revoke (Roots.Domain_Authority, Agent_Dom.Domain) = DA.Done
                and then Broker_Lifecycle (Roots.Filesystem, DCA.Op_Revoke_Domain, Agent_Dom.Domain)
                and then Broker_Lifecycle (Secrets_Ep, DCA.Op_Revoke_Domain, Agent_Dom.Domain),
                "Multi-root: atomic Revoke of Agent root");
         Check (W_FS_Open (Alice_W, "@system/users/alice/note.txt", Create_Write => False),
                "Multi-root: Alice FS unaffected after Agent Revoke");
         W_Sec_Use (Alice_W, "owner-key", Got_OK, Got_Buf, Got_Len);
         Check (Got_OK and then Got_Len = 15 and then Got_Buf (1 .. 15) = "alice-hw-secret",
                "Multi-root: Alice Secrets unaffected after Agent Revoke");

         --  ==================================================================
         --  CTX-002.2: Live 3-Tier Safe Deposit Box (CBVT v2 AES-256-GCM +
         --  HKDF-SHA384 multi-keyslot, anti-lockout, rate-limit & zeroization)
         --  ==================================================================
         declare
            IKM_HW  : constant String := "hwkey-piv-ecdh-p384-secret-00001";
            IKM_REC : constant String := "recovery-256bit-backup-key-00002";
            IKM_BAD : constant String := "wrong-key-material-attempt-99999";
            RL, R0, R1, R3 : Unsigned_64;
         begin
            --  1. Cross-tier isolation: Alice REFUSED Tier_System (0) with Tier_Denied (13).
            W_Sec_Vault_Op (Alice_W, SP.Vault_Info_Operation, SP.Tier_System, 0, "", 0, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_Error)
                   and then R0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Tier_Denied)),
                   "CTX-002.2: non-System domain REFUSED Tier_System with Tier_Denied");

            --  2. Tier_Vault starts LOCKED and refuses Store before unlock.
            W_Sec_Vault_Op (Alice_W, SP.Vault_Info_Operation, SP.Tier_Vault, 0, "", 0, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_OK) and then (R0 and SP.Info_Flag_Locked) /= 0,
                   "CTX-002.2: Tier_Vault Safe Deposit Box starts strictly locked");
            Check (not W_Sec_Store (Alice_W, "auth/totp/alice", "JBSWY3DPEHPK3PXP", Tier => SP.Tier_Vault),
                   "CTX-002.2: Store into locked Tier_Vault refused");

            --  3. Unlock Tier_Vault with HKDF-SHA384 (initializes CBVT v2 on NVMe).
            W_Sec_Vault_Op
              (Alice_W, SP.Unlock_Vault_Operation, SP.Tier_Vault,
               SP.Slot_Kind_Hardware_Key, IKM_HW, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_OK) and then R0 = 1 and then R1 = 4,
                   "CTX-002.2: Unlock Tier_Vault initializes FIPS AES-256-GCM CBVT v2 on NVMe");

            --  4. Store hierarchical path inside Tier_Vault; prove Tier_Domain cannot see it!
            Check (W_Sec_Store (Alice_W, "auth/totp/alice", "JBSWY3DPEHPK3PXP", Tier => SP.Tier_Vault),
                   "CTX-002.2: Store hierarchical secret auth/totp/alice in Tier_Vault");
            W_Sec_Use (Alice_W, "auth/totp/alice", Got_OK, Got_Buf, Got_Len, Tier => SP.Tier_Vault);
            Check (Got_OK and then Got_Len = 16 and then Got_Buf (1 .. 16) = "JBSWY3DPEHPK3PXP",
                   "CTX-002.2: Read back auth/totp/alice from Tier_Vault");
            W_Sec_Use (Alice_W, "auth/totp/alice", Got_OK, Got_Buf, Got_Len, Tier => SP.Tier_Domain);
            Check (not Got_OK,
                   "CTX-002.2: Tier_Domain isolated from Tier_Vault secret");

            --  5. Anti-lockout: refusing to revoke the last active KEK slot!
            W_Sec_Vault_Op
              (Alice_W, SP.Revoke_Slot_Operation, SP.Tier_Vault,
               SP.Slot_Kind_Hardware_Key, "", 0, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_Error)
                   and then R0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Anti_Lockout_Denied)),
                   "CTX-002.2: Anti-lockout refuses revoking final KEK slot");

            --  6. Enroll 2nd KEK slot (256-bit Recovery Key, HKDF-SHA384).
            W_Sec_Vault_Op
              (Alice_W, SP.Enroll_Slot_Operation, SP.Tier_Vault,
               SP.Slot_Kind_Recovery_Key, IKM_REC, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_OK) and then R1 = (4 + 8),
                   "CTX-002.2: Enroll 2nd KEK slot (Recovery Key) alongside Hardware Key");

            --  7. Lock Tier_Vault -> zeroizes RAM secrets & Master Key!
            W_Sec_Vault_Op (Alice_W, SP.Lock_Vault_Operation, SP.Tier_Vault, 0, "", 0, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_OK), "CTX-002.2: Lock_Vault succeeds");
            W_Sec_Use (Alice_W, "auth/totp/alice", Got_OK, Got_Buf, Got_Len, Tier => SP.Tier_Vault);
            Check (not Got_OK, "CTX-002.2: Locked Tier_Vault refuses Use after zeroization");

            --  8. Rate-limiting: 3 bad unlock attempts trigger exponential backoff -> Rate_Limited!
            for Try in 1 .. 3 loop
               W_Sec_Vault_Op
                 (Alice_W, SP.Unlock_Vault_Operation, SP.Tier_Vault,
                  SP.Slot_Kind_Auto, IKM_BAD, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
               Check (RL = Unsigned_64 (SP.Reply_Error)
                      and then R0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed)),
                      "CTX-002.2: Bad unlock attempt fails with Auth_Failed");
            end loop;
            W_Sec_Vault_Op
              (Alice_W, SP.Unlock_Vault_Operation, SP.Tier_Vault,
               SP.Slot_Kind_Auto, IKM_REC, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_Error)
                   and then R0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Rate_Limited)),
                   "CTX-002.2: 4th attempt during 2s backoff refused with Rate_Limited");

            --  9. Wait past 2s backoff, unlock with 2nd slot (Recovery Key) & decrypt from disk!
            declare
               Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (2_150);
               pragma Unreferenced (Ignore);
            begin
               null;
            end;
            W_Sec_Vault_Op
              (Alice_W, SP.Unlock_Vault_Operation, SP.Tier_Vault,
               SP.Slot_Kind_Recovery_Key, IKM_REC, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_OK) and then R1 = (4 + 8),
                   "CTX-002.2: Recovery Key slot unwraps Master Key & decrypts CBVT v2 from NVMe");
            W_Sec_Use (Alice_W, "auth/totp/alice", Got_OK, Got_Buf, Got_Len, Tier => SP.Tier_Vault);
            Check (Got_OK and then Got_Len = 16 and then Got_Buf (1 .. 16) = "JBSWY3DPEHPK3PXP",
                   "CTX-002.2: Persisted Tier_Vault secret survives Lock -> Recovery Unlock");

            --  10. Automatic zeroization on Op_Freeze_Domain!
            Check (Broker_Lifecycle (Secrets_Ep, DCA.Op_Freeze_Domain, Alice_Dom.Domain)
                   and then Broker_Lifecycle (Secrets_Ep, DCA.Op_Unfreeze_Domain, Alice_Dom.Domain),
                   "CTX-002.2: Freeze + Unfreeze Alice domain on secrets.svc");
            W_Sec_Vault_Op (Alice_W, SP.Vault_Info_Operation, SP.Tier_Vault, 0, "", 0, RL, R0, R1, R3);
            Check (RL = Unsigned_64 (SP.Reply_OK) and then (R0 and SP.Info_Flag_Locked) /= 0,
                   "CTX-002.2: Op_Freeze_Domain automatically zeroized & locked Tier_Vault");

            --  11. Rolling .cbvt.bak corruption self-healing + revoked-slot purge on NVMe!
            declare
               Vault_File : constant String :=
                 "@system/secrets/tier-vlt-" & Hex_64 (DI.To_Word (Alice_Dom.Domain)) & ".cbvt";
            begin
               --  Corrupt the primary .cbvt file on NVMe while Tier_Vault is locked.
               Check (FS_Overwrite_File (Vault_File, "CORRUPTED-CBVT-PRIMARY-PAYLOAD!!"),
                      "CTX-002.2: Corrupt primary .cbvt on NVMe to test backup recovery");

               --  Unlocking must detect corruption, authenticate .cbvt.bak, and self-heal primary!
               W_Sec_Vault_Op
                 (Alice_W, SP.Unlock_Vault_Operation, SP.Tier_Vault,
                  SP.Slot_Kind_Recovery_Key, IKM_REC, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
               Check (RL = Unsigned_64 (SP.Reply_OK),
                      "CTX-002.2: Rolling .cbvt.bak self-heals corrupted primary CBVT v2 on NVMe");
               W_Sec_Use (Alice_W, "auth/totp/alice", Got_OK, Got_Buf, Got_Len, Tier => SP.Tier_Vault);
               Check (Got_OK and then Got_Len = 16 and then Got_Buf (1 .. 16) = "JBSWY3DPEHPK3PXP",
                      "CTX-002.2: Recovered Tier_Vault preserves verified secret after primary corruption");

               --  Revoke Hardware Key slot (must purge from BOTH primary AND .cbvt.bak!).
               W_Sec_Vault_Op
                 (Alice_W, SP.Revoke_Slot_Operation, SP.Tier_Vault,
                  SP.Slot_Kind_Hardware_Key, "", 0, RL, R0, R1, R3);
               Check (RL = Unsigned_64 (SP.Reply_OK) and then R1 = 8,
                      "CTX-002.2: Revoke_Slot purges revoked factor from both primary and .cbvt.bak");

               W_Sec_Vault_Op (Alice_W, SP.Lock_Vault_Operation, SP.Tier_Vault, 0, "", 0, RL, R0, R1, R3);
               Check (FS_Overwrite_File (Vault_File, "CORRUPTED-AGAIN-AFTER-REVOKE!!!!"),
                      "CTX-002.2: Corrupt primary .cbvt a second time after slot revocation");

               --  Revoked Hardware Key MUST FAIL even during .cbvt.bak fallback!
               W_Sec_Vault_Op
                 (Alice_W, SP.Unlock_Vault_Operation, SP.Tier_Vault,
                  SP.Slot_Kind_Auto, IKM_HW, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
               Check (RL = Unsigned_64 (SP.Reply_Error)
                      and then R0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed)),
                      "CTX-002.2: Revoked Hardware Key cannot unlock purged .cbvt.bak");

               --  Remaining valid Recovery Key recovers cleanly from .cbvt.bak!
               W_Sec_Vault_Op
                 (Alice_W, SP.Unlock_Vault_Operation, SP.Tier_Vault,
                  SP.Slot_Kind_Recovery_Key, IKM_REC, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
               Check (RL = Unsigned_64 (SP.Reply_OK),
                      "CTX-002.2: Remaining Recovery Key recovers cleanly after second primary corruption");
            end;

            --  ===============================================================
            --  SEC-029.1: Live Package-Identity Binding, Sibling Isolation &
            --  Fail-Closed Boot-Locked Tier_Domain on NVMe
            --  ===============================================================
            declare
               Mail_W1    : Worker_Info;
               Mail_W2    : Worker_Info;
               Sibling_W  : Worker_Info;
               Dom_IKM    : constant String := "domain-tier-persistence-key-0001";
               D_OK       : Boolean;
               D_Buf      : String (1 .. 64);
               D_Len      : Natural;
            begin
               Mail_W1 := Spawn_Worker
                 ("mail-1", Alice_Dom.Domain,
                  Pkg_ID      => "com.cubit-os.mail",
                  Sec_Rights  => SP.Right_Write_Only or SP.Right_Read,
                  Sec_Pattern => "mail/*");
               Sibling_W := Spawn_Worker
                 ("feeds-1", Alice_Dom.Domain,
                  Pkg_ID      => "com.cubit-os.feeds",
                  Sec_Rights  => SP.Right_Write_Only or SP.Right_Read,
                  Sec_Pattern => "feeds/*");
               Check (Mail_W1.OK and then Sibling_W.OK,
                      "SEC-029.1: Spawn mail-1 and sibling feeds-1 in same Alice Trust Domain");

               if Mail_W1.OK and then Sibling_W.OK then
                  --  Persist Alice Tier_Domain on NVMe and store mail/acc-1 as com.cubit-os.mail.
                  W_Sec_Vault_Op
                    (Mail_W1, SP.Unlock_Vault_Operation, SP.Tier_Domain,
                     SP.Slot_Kind_Hardware_Key, Dom_IKM, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
                  Check (RL = Unsigned_64 (SP.Reply_OK),
                         "SEC-029.1: Unlock & persist Alice Tier_Domain CBVT v2 on NVMe");
                  Check (W_Sec_Store (Mail_W1, "mail/acc-1", "imap-secret-2026", Tier => SP.Tier_Domain),
                         "SEC-029.1: mail-1 stores mail/acc-1 bound to com.cubit-os.mail");

                  --  Sibling app in SAME Trust Domain gets Not_Granted on Use!
                  W_Sec_Use (Sibling_W, "mail/acc-1", D_OK, D_Buf, D_Len, Tier => SP.Tier_Domain);
                  Check (not D_OK,
                         "SEC-029.1: Sibling com.cubit-os.feeds in same domain refused mail/acc-1");

                  --  Relaunched mail-2 (NEW PID, SAME package identity) accesses mail/acc-1!
                  Mail_W2 := Spawn_Worker
                    ("mail-2", Alice_Dom.Domain,
                     Pkg_ID      => "com.cubit-os.mail",
                     Sec_Rights  => SP.Right_Write_Only or SP.Right_Read,
                     Sec_Pattern => "mail/*");
                  Check (Mail_W2.OK, "SEC-029.1: Spawn relaunched mail-2 with new PID");
                  if Mail_W2.OK then
                     W_Sec_Use (Mail_W2, "mail/acc-1", D_OK, D_Buf, D_Len, Tier => SP.Tier_Domain);
                     Check (D_OK and then D_Len = 16 and then D_Buf (1 .. 16) = "imap-secret-2026",
                            "SEC-029.1: Relaunched com.cubit-os.mail (new PID) reads own saved secret");

                     --  Simulate reboot/re-attach of Alice_Dom: Tier_Domain MUST boot strictly Locked
                     --  because tier-dom-*.cbvt exists on NVMe (zero silent RAM-only overwrite)!
                     Check (Broker_Lifecycle (Secrets_Ep, DCA.Op_Revoke_Domain, Alice_Dom.Domain)
                            and then Sec_Set_Domain_Ceiling
                                       (Secrets_Ep, Alice_Dom.Domain,
                                        Require_Local => True, Min_Auth => DCA.Auth_Hardware_Key,
                                        Current_Auth => DCA.Auth_Hardware_Key, Local_Present => True,
                                        Confirmed_Recently => True),
                            "SEC-029.1: Re-register Alice_Dom on secrets.svc after disk persistence");
                     W_Sec_Vault_Op (Mail_W2, SP.Vault_Info_Operation, SP.Tier_Domain, 0, "", 0, RL, R0, R1, R3);
                     Check (RL = Unsigned_64 (SP.Reply_OK) and then (R0 and SP.Info_Flag_Locked) /= 0,
                            "SEC-029.1: Persisted Tier_Domain boots strictly Locked on re-attach");
                     Check (not W_Sec_Store (Mail_W2, "mail/acc-2", "blocked-while-locked", Tier => SP.Tier_Domain),
                            "SEC-029.1: Locked persisted Tier_Domain refuses Store before unlock");
                     W_Sec_Vault_Op
                       (Mail_W2, SP.Unlock_Vault_Operation, SP.Tier_Domain,
                        SP.Slot_Kind_Hardware_Key, Dom_IKM, SP.KDF_Mode_HKDF_SHA384, RL, R0, R1, R3);
                     Check (RL = Unsigned_64 (SP.Reply_OK),
                            "SEC-029.1: Unlock re-attached Tier_Domain from NVMe");
                     W_Sec_Use (Mail_W2, "mail/acc-1", D_OK, D_Buf, D_Len, Tier => SP.Tier_Domain);
                     Check (D_OK and then D_Len = 16 and then D_Buf (1 .. 16) = "imap-secret-2026",
                            "SEC-029.1: Persisted package-bound secret survives re-attach + unlock");

                     --  SEC-029.7 live 4-CPU KVM Login Helper + Admin-only target pinning tests!
                     declare
                        Alice_Admin : Worker_Info;
                        Mail_Egr    : Worker_Info;
                        Login_Hlp   : Worker_Info;
                        E_Lbl, E_W0 : Unsigned_64;
                        S_Sec       : String (1 .. 64);
                        S_SLen      : Natural;
                     begin
                        --  Non-admin Write_Only app MUST be REFUSED self-repinning targets!
                        Check (not W_Sec_Pin_Two_Targets
                                 (Mail_W2, "mail/acc-1",
                                  Unsigned_32 (TP.Service_Role), "evil.example.com", 993, LHP.Proto_Bit_IMAP_Login,
                                  Unsigned_32 (TP.Service_Role), "smtp.fastmail.com", 465, LHP.Proto_Bit_SMTP_Auth_Plain),
                               "SEC-029.7: Non-admin Write_Only app REFUSED self-repinning egress targets");

                        --  Trusted Secrets Admin (Secrets_Admin_Tag + Right_Admin) pins IMAP & SMTP with protocol masks!
                        Alice_Admin := Spawn_Worker
                          ("alice-sec-admin", Alice_Dom.Domain,
                           Pkg_ID      => "com.cubit.secrets-app",
                           Sec_Rights  => SP.Right_Admin or SP.Right_Write_Only,
                           Sec_Pattern => "*",
                           Sec_Tag     => SP.Secrets_Admin_Tag);
                        Check (Alice_Admin.OK
                               and then W_Sec_Pin_Two_Targets
                                 (Alice_Admin, "mail/acc-1",
                                  Unsigned_32 (TP.Service_Role), "imap.fastmail.com", 993, LHP.Proto_Bit_IMAP_Login,
                                  Unsigned_32 (TP.Service_Role), "smtp.fastmail.com", 465, LHP.Proto_Bit_SMTP_Auth_Plain),
                               "SEC-029.7: Admin pins IMAP (993/IMAP_Login) and SMTP (465/SMTP_Auth_Plain) targets");

                        --  SEC-029.7 C1: Fetch live per-boot FIPS DRBG Login
                        --  Attestation Key via Policy_Tag (unbadged REFUSED!).
                        declare
                           Attest_Key  : Login_Loan_Attestation.Attest_Key :=
                             Login_Loan_Attestation.Zero_Key;
                           Exp_Msg     : M.Message := M.NULL_MESSAGE;
                           Exp_Tag     : M.MessageTag;
                           Narrow_Hlp  : Worker_Info;
                           RL_T, R0_T, R1_T, R3_T : Unsigned_64 := 0;
                           Page_K      : array (0 .. LHP.Attest_Key_Bytes - 1) of Unsigned_8
                             with Import, Address => IO_Buf.Base;
                        begin
                           Exp_Msg.tag :=
                             (label => SP.Export_Login_Attestation_Key_Operation,
                              length => 0, protocol => 0, ipc => <>, reserved => 0);
                           Exp_Tag := CuBit.Memory_Loans.Call_Lending
                             (Secrets_Ep, Exp_Msg, IO_Buf, Writable => True,
                              Deadline => Deadline_Ms (3_000));
                           Check (M.Ending_Of (Exp_Tag) = M.Call_Answered
                                  and then Exp_Tag.label = SP.Reply_Error,
                                  "SEC-029.7 C1: Untagged caller REFUSED Export_Login_Attestation_Key");

                           Exp_Msg := M.NULL_MESSAGE;
                           Exp_Msg.tag :=
                             (label => SP.Export_Login_Attestation_Key_Operation,
                              length => 0, protocol => 0, ipc => <>, reserved => 0);
                           Exp_Tag := CuBit.Memory_Loans.Call_Lending
                             (Secrets_Policy_Ep, Exp_Msg, IO_Buf, Writable => True,
                              Deadline => Deadline_Ms (3_000));
                           Check (M.Ending_Of (Exp_Tag) = M.Call_Answered
                                  and then Exp_Tag.label = SP.Reply_OK,
                                  "SEC-029.7 C1: Policy_Tag exports 256-bit FIPS Login Attestation Key");
                           for I in 0 .. LHP.Attest_Key_Bytes - 1 loop
                              Attest_Key (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Page_K (I));
                           end loop;

                           --  Spawn real mail.app-profile worker holding STRICTLY Scope.Login_Helper
                           --  on mail/acc-* for [IMAP_Login, SMTP_Auth_Plain] (ZERO Read, ZERO Write_Only)
                           --  and two badged Login Helpers:
                           --    - Login_Hlp: authorized for IMAP_Login + SMTP_Auth_Plain
                           --    - Narrow_Hlp: authorized for IMAP_Login ONLY (tests C2!)
                           Mail_Egr := Spawn_Worker
                             ("mail-egress", Alice_Dom.Domain,
                              Pkg_ID           => "com.cubit-os.mail",
                              Sec_Rights       => SP.Right_Login_Helper,
                              Sec_Pattern      => "mail/acc-*",
                              Scope_Proto_Mask => LHP."or" (LHP.Proto_Bit_IMAP_Login, LHP.Proto_Bit_SMTP_Auth_Plain));
                           Login_Hlp := Spawn_Worker
                             ("mail-login-hlp", Alice_Dom.Domain,
                              Pkg_ID            => "com.cubit-os.login-helper.mail",
                              Sec_Rights        => 0,
                              Sec_Pattern       => "",
                              Sec_Tag           => LHP.Secrets_Login_Helper_Tag,
                              Helper_Proto_Mask => LHP."or" (LHP.Proto_Bit_IMAP_Login, LHP.Proto_Bit_SMTP_Auth_Plain));
                           Narrow_Hlp := Spawn_Worker
                             ("imap-only-hlp", Alice_Dom.Domain,
                              Pkg_ID            => "com.cubit-os.login-helper.imap",
                              Sec_Rights        => 0,
                              Sec_Pattern       => "",
                              Sec_Tag           => LHP.Secrets_Login_Helper_Tag,
                              Helper_Proto_Mask => LHP.Proto_Bit_IMAP_Login);
                           Check (Mail_Egr.OK and then Login_Hlp.OK and then Narrow_Hlp.OK,
                                  "SEC-029.7: Spawn Login_Helper-only mail.app and badged Login Helpers");
                           if Mail_Egr.OK and then Login_Hlp.OK and then Narrow_Hlp.OK then
                              W_Sec_Use (Mail_Egr, "mail/acc-1", D_OK, D_Buf, D_Len, Tier => SP.Tier_Domain);
                              Check (not D_OK,
                                     "SEC-029.7: Login_Helper-only mail.app REFUSED plaintext Use");

                              --  SEC-029.7 C3: Non-admin app & Login Helper REFUSED Lock_Vault & Enroll_Slot!
                              W_Sec_Vault_Op (Mail_Egr, SP.Lock_Vault_Operation, SP.Tier_Domain, 0, "", 0, RL_T, R0_T, R1_T, R3_T);
                              Check (RL_T = Unsigned_64 (SP.Reply_Error)
                                     and then R0_T = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7 C3: Non-admin app REFUSED Lock_Vault");
                              W_Sec_Vault_Op (Login_Hlp, SP.Vault_Info_Operation, SP.Tier_Domain, 0, "", 0, RL_T, R0_T, R1_T, R3_T);
                              Check (RL_T = Unsigned_64 (SP.Reply_Error)
                                     and then R0_T = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7 C3: Secrets_Login_Helper_Tag REFUSED non-Fetch Vault_Info");

                              --  Untagged mail.app calling Fetch_Secret_For_Login directly MUST be REFUSED!
                              W_Sec_Login_Fetch
                                (Mail_Egr, Mail_Egr.PID, "mail/acc-1", "imap.fastmail.com", 993,
                                 LHP.IMAP_Login, Attest_Key, 1, E_Lbl, E_W0, S_Sec, S_SLen);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_Error)
                                     and then E_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7: Untagged app REFUSED Fetch_Secret_For_Login_Operation");

                              --  SEC-029.7 C1: Forged HMAC-SHA384 attestation ticket MUST be REFUSED!
                              W_Sec_Login_Fetch
                                (Login_Hlp, Mail_Egr.PID, "mail/acc-1", "imap.fastmail.com", 993,
                                 LHP.IMAP_Login, Attest_Key, 2, E_Lbl, E_W0, S_Sec, S_SLen,
                                 Tamper_MAC => True);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_Error)
                                     and then E_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7 C1: Forged HMAC-SHA384 Loan Attestation Ticket REFUSED");

                              --  SEC-029.7 M4: Fetch targeting Safe Deposit Box Tier_Vault REFUSED!
                              W_Sec_Login_Fetch
                                (Login_Hlp, Mail_Egr.PID, "mail/acc-1", "imap.fastmail.com", 993,
                                 LHP.IMAP_Login, Attest_Key, 3, E_Lbl, E_W0, S_Sec, S_SLen,
                                 Tier => SP.Tier_Vault);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_Error)
                                     and then E_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Tier_Denied)),
                                     "SEC-029.7 M4: Login Helper REFUSED Tier_Vault Safe Deposit Box");

                              --  Unpinned peer REFUSED!
                              W_Sec_Login_Fetch
                                (Login_Hlp, Mail_Egr.PID, "mail/acc-1", "evil.example.com", 993,
                                 LHP.IMAP_Login, Attest_Key, 4, E_Lbl, E_W0, S_Sec, S_SLen);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_Error)
                                     and then E_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7: Login Helper REFUSED unpinned evil.example.com");

                              --  Cross-protocol confusion (SMTP_Auth_Plain on IMAP-only 993 target) REFUSED!
                              W_Sec_Login_Fetch
                                (Login_Hlp, Mail_Egr.PID, "mail/acc-1", "imap.fastmail.com", 993,
                                 LHP.SMTP_Auth_Plain, Attest_Key, 5, E_Lbl, E_W0, S_Sec, S_SLen);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_Error)
                                     and then E_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7: Cross-protocol SMTP_Auth_Plain on IMAP-pinned target REFUSED");

                              --  SEC-029.7 C2: Narrow IMAP-only Login Helper REFUSED SMTP_Auth_Plain even with valid ticket!
                              W_Sec_Login_Fetch
                                (Narrow_Hlp, Mail_Egr.PID, "mail/acc-1", "smtp.fastmail.com", 465,
                                 LHP.SMTP_Auth_Plain, Attest_Key, 6, E_Lbl, E_W0, S_Sec, S_SLen);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_Error)
                                     and then E_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7 C2: Narrow IMAP-only Login Helper REFUSED SMTP_Auth_Plain");

                              --  Pinned IMAP Login Helper fetch with valid HMAC-SHA384 ticket SUCCEEDS!
                              W_Sec_Login_Fetch
                                (Login_Hlp, Mail_Egr.PID, "mail/acc-1", "imap.fastmail.com", 993,
                                 LHP.IMAP_Login, Attest_Key, 7, E_Lbl, E_W0, S_Sec, S_SLen);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_OK)
                                     and then S_SLen = 16
                                     and then S_Sec (1 .. 16) = "imap-secret-2026",
                                     "SEC-029.7: Badged Login Helper fetches pinned IMAP secret for mail.app");

                              --  SEC-029.7 C1: Replaying exact same valid ticket (Nonce_Seq = 7) REFUSED!
                              W_Sec_Login_Fetch
                                (Login_Hlp, Mail_Egr.PID, "mail/acc-1", "imap.fastmail.com", 993,
                                 LHP.IMAP_Login, Attest_Key, 7, E_Lbl, E_W0, S_Sec, S_SLen);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_Error)
                                     and then E_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                                     "SEC-029.7 C1: One-shot Loan Attestation Ticket replay REFUSED");

                              --  Pinned SMTP Login Helper fetch with fresh ticket (Nonce_Seq = 8) SUCCEEDS!
                              W_Sec_Login_Fetch
                                (Login_Hlp, Mail_Egr.PID, "mail/acc-1", "smtp.fastmail.com", 465,
                                 LHP.SMTP_Auth_Plain, Attest_Key, 8, E_Lbl, E_W0, S_Sec, S_SLen);
                              Check (E_Lbl = Unsigned_64 (SP.Reply_OK)
                                     and then S_SLen = 16
                                     and then S_Sec (1 .. 16) = "imap-secret-2026",
                                     "SEC-029.7: Badged Login Helper fetches pinned SMTP secret for mail.app");
                           end if;
                        end;
                     end;
                  end if;
               end if;
            end;
         end;
      end if;
   end;

   ---------------------------------------------------------------------------
   --  7b. SEC-029.3: Trusted Admin Escape Hatches, Enrollment Storage,
   --      Step-Up Reveal, CBVT v2 Backup/Restore, and Live-ISO Vault Seeding
   ---------------------------------------------------------------------------
   if Valid (Secrets_Admin_Ep) then
      declare
         type Page_U8 is array (0 .. 4_095) of Unsigned_8;
         type Bkp_U8  is array (0 .. SP.Backup_Loan_Bytes - 1) of Unsigned_8;
         Bkp_Buf   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
         Bkp_OK    : Boolean := False;
         Msg       : M.Message := M.NULL_MESSAGE;
         Tag       : M.MessageTag;
         Saved_Len : Natural := 0;
         Saved_Bkp : array (0 .. 8_191) of Unsigned_8 := [others => 0];

         procedure Clear_IO is
            P : Page_U8 with Import, Address => IO_Buf.Base;
         begin
            P := [others => 0];
         end Clear_IO;
      begin
         Check (Sec_Set_Process_Identity
                  (M.Own_Process, DI.System_Domain, "com.cubit.secrets-app",
                   SP.Right_Admin or SP.Right_Read or SP.Right_Write_Only, "*"),
                "SEC-029.3: Register probe as com.cubit.secrets-app admin in System_Domain");

         --  1. Identify_Process: refused without Secrets_Admin_Tag, allowed with it.
         Clear_IO;
         Msg := M.NULL_MESSAGE;
         Msg.tag := (label => SP.Identify_Process_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [M.To_Word (M.Own_Process), 0, 0, 0];
         Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
         Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_Error
                and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                "SEC-029.3: Identify_Process REFUSED without Secrets_Admin_Tag");

         Clear_IO;
         Msg := M.NULL_MESSAGE;
         Msg.tag := (label => SP.Identify_Process_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [M.To_Word (M.Own_Process), 0, 0, 0];
         Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
         declare
            ID_Len : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), 64));
            Str_P  : constant String (1 .. 64) with Import, Address => IO_Buf.Base;
         begin
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                   and then ID_Len = 21 and then Str_P (1 .. 21) = "com.cubit.secrets-app",
                   "SEC-029.3: Identify_Process returns procmgr-attested signed package ID");
         end;

         --  2. Store_For_App: atomically store secret under Holder_ID = com.cubit-os.mail + pinned target.
         declare
            H_S   : constant String := "com.cubit-os.mail";
            N_S   : constant String := "mail/acc-enroll";
            V_S   : constant String := "enrolled-secret-42";
            P_S   : constant String := "imap.example.com";
            P     : Page_U8 with Import, Address => IO_Buf.Base;
            Base  : constant Natural := SP.Store_App_Off_Targets;
         begin
            P := [others => 0];
            for I in 1 .. H_S'Length loop P (SP.Store_App_Off_Holder + I - 1) := Unsigned_8 (Character'Pos (H_S (I))); end loop;
            P (SP.Store_App_Off_HLen) := Unsigned_8 (H_S'Length);
            for I in 1 .. N_S'Length loop P (SP.Store_App_Off_Name + I - 1) := Unsigned_8 (Character'Pos (N_S (I))); end loop;
            for I in 1 .. V_S'Length loop P (SP.Store_App_Off_Value + I - 1) := Unsigned_8 (Character'Pos (V_S (I))); end loop;
            P (Base) := 23;  --  tls.svc role
            P (Base + 4) := Unsigned_8 (Unsigned_16 (993) and 16#FF#);
            P (Base + 5) := Unsigned_8 (Shift_Right (Unsigned_16 (993), 8));
            P (Base + 6) := Unsigned_8 (P_S'Length);
            P (Base + 7) := Unsigned_8 (LHP.Proto_Bit_IMAP_Login);
            for I in 1 .. P_S'Length loop P (Base + 8 + I - 1) := Unsigned_8 (Character'Pos (P_S (I))); end loop;
            Msg := M.NULL_MESSAGE;
            Msg.tag := (label => SP.Store_For_App_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [SP.Tier_System, Unsigned_64 (N_S'Length), Unsigned_64 (V_S'Length), 1];
            Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK and then Msg.words (0) = 1,
                   "SEC-029.3: Store_For_App stores pinned secret for com.cubit-os.mail");
         end;

         --  3. List_Metadata v2 returns magic 0xCB02 and entry count >= 1.
         Clear_IO;
         Msg := M.NULL_MESSAGE;
         Msg.tag := (label => SP.List_Metadata_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [SP.Tier_System, 0, 0, 0];
         Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
         declare
            P : constant Page_U8 with Import, Address => IO_Buf.Base;
         begin
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                   and then Msg.words (0) >= 1
                   and then P (0) = SP.Metadata_V2_Magic_Lo and then P (1) = SP.Metadata_V2_Magic_Hi,
                   "SEC-029.3: List_Metadata returns v2 format with full Holder_ID + pinned targets");
         end;

         --  4. Reveal_Once REFUSED before Step_Up_Authenticate.
         declare
            N_S : constant String := "mail/acc-enroll";
            Str : String (1 .. 64) with Import, Address => IO_Buf.Base;
         begin
            Clear_IO;
            Str (1 .. N_S'Length) := N_S;
            Msg := M.NULL_MESSAGE;
            Msg.tag := (label => SP.Reveal_Once_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [SP.Tier_System, 0, Unsigned_64 (N_S'Length), 0];
            Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_Error
                   and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                   "SEC-029.3: Reveal_Once REFUSED before Step_Up_Authenticate");
         end;

         --  5. Step_Up_Authenticate grants 30 s server-side window, then Reveal_Once succeeds.
         declare
            Pass_S : constant String := "StepUpPassphrase2026!";
            Str    : String (1 .. 64) with Import, Address => IO_Buf.Base;
         begin
            Clear_IO;
            Str (1 .. Pass_S'Length) := Pass_S;
            Msg := M.NULL_MESSAGE;
            Msg.tag := (label => SP.Step_Up_Authenticate_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [SP.Tier_System, SP.Slot_Kind_Auto, Unsigned_64 (Pass_S'Length), SP.KDF_Mode_PBKDF2_SHA384];
            Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                   and then Msg.words (0) = 30_000,
                   "SEC-029.3: Step_Up_Authenticate grants 30 s server-side permit");
         end;

         declare
            N_S : constant String := "mail/acc-enroll";
            Str : String (1 .. 64) with Import, Address => IO_Buf.Base;
         begin
            Clear_IO;
            Str (1 .. N_S'Length) := N_S;
            Msg := M.NULL_MESSAGE;
            Msg.tag := (label => SP.Reveal_Once_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [SP.Tier_System, 0, Unsigned_64 (N_S'Length), 0];
            Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                   and then Msg.words (0) = 18 and then Str (1 .. 18) = "enrolled-secret-42",
                   "SEC-029.3: Reveal_Once returns exact secret after Step_Up_Authenticate");
         end;

         --  6. Export_Backup -> Forget -> wrong-passphrase Import REFUSED -> right-passphrase Import restores!
         CuBit.Memory_Loans.Create_Mapped (SP.Backup_Loan_Pages, Bkp_Buf, Bkp_OK);
         if Bkp_OK then
            declare
               BPass : constant String := "BackupPassphrase2026!";
               BP    : Bkp_U8 with Import, Address => Bkp_Buf.Base;
            begin
               BP := [others => 0];
               for I in 1 .. BPass'Length loop BP (I - 1) := Unsigned_8 (Character'Pos (BPass (I))); end loop;
               Msg := M.NULL_MESSAGE;
               Msg.tag := (label => SP.Export_Backup_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
               Msg.words := [SP.Tier_System, Unsigned_64 (BPass'Length), SP.KDF_Mode_PBKDF2_SHA384, 0];
               Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, Bkp_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
               Saved_Len := Natural (Unsigned_64'Min (Msg.words (0), Saved_Bkp'Length));
               if Saved_Len > 0 then
                  for I in 0 .. Saved_Len - 1 loop Saved_Bkp (I) := BP (I); end loop;
               end if;
               --  CBVT v2 header: bytes 0..3="CBVT", byte 4=2 (version), byte 5=tier, byte 6=slots, byte 7=4 (Flag_Backup_Payload)
               Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                      and then Saved_Len >= 128
                      and then Saved_Bkp (0) = Character'Pos ('C') and then Saved_Bkp (1) = Character'Pos ('B')
                      and then Saved_Bkp (2) = Character'Pos ('V') and then Saved_Bkp (3) = Character'Pos ('T')
                      and then Saved_Bkp (4) = 2 and then (Saved_Bkp (7) and 4) /= 0,
                      "SEC-029.3: Export_Backup produces CBVT v2 Payload_Backup_Archive blob");

               --  Forget mail/acc-enroll
               declare
                  N_S : constant String := "mail/acc-enroll";
                  Str : String (1 .. 64) with Import, Address => IO_Buf.Base;
               begin
                  Clear_IO;
                  Str (1 .. N_S'Length) := N_S;
                  Msg := M.NULL_MESSAGE;
                  Msg.tag := (label => SP.Forget_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words := [SP.Tier_System, 0, Unsigned_64 (N_S'Length), 0];
                  Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
                  Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK,
                         "SEC-029.3: Forget removes mail/acc-enroll before backup restore check");
               end;

               --  Wrong passphrase Import_Backup REFUSED
               declare
                  WPass : constant String := "WrongBackupPass2026!";
               begin
                  BP := [others => 0];
                  for I in 1 .. WPass'Length loop BP (I - 1) := Unsigned_8 (Character'Pos (WPass (I))); end loop;
                  for I in 0 .. Saved_Len - 1 loop BP (WPass'Length + I) := Saved_Bkp (I); end loop;
                  Msg := M.NULL_MESSAGE;
                  Msg.tag := (label => SP.Import_Backup_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words := [SP.Tier_System, Unsigned_64 (WPass'Length), Unsigned_64 (Saved_Len), 0];
                  Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, Bkp_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
                  Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_Error
                         and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed)),
                         "SEC-029.3: Import_Backup REFUSES wrong backup passphrase");
               end;

               --  Right passphrase Import_Backup restores mail/acc-enroll
               BP := [others => 0];
               for I in 1 .. BPass'Length loop BP (I - 1) := Unsigned_8 (Character'Pos (BPass (I))); end loop;
               for I in 0 .. Saved_Len - 1 loop BP (BPass'Length + I) := Saved_Bkp (I); end loop;
               Msg := M.NULL_MESSAGE;
               Msg.tag := (label => SP.Import_Backup_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
               Msg.words := [SP.Tier_System, Unsigned_64 (BPass'Length), Unsigned_64 (Saved_Len), 0];
               Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, Bkp_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
               Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK and then Msg.words (0) >= 1,
                      "SEC-029.3: Import_Backup restores Payload_Backup_Archive cleanly");

               --  Verify restored secret reads back identically via Reveal_Once
               declare
                  N_S : constant String := "mail/acc-enroll";
                  Str : String (1 .. 64) with Import, Address => IO_Buf.Base;
               begin
                  Clear_IO;
                  Str (1 .. N_S'Length) := N_S;
                  Msg := M.NULL_MESSAGE;
                  Msg.tag := (label => SP.Reveal_Once_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Msg.words := [SP.Tier_System, 0, Unsigned_64 (N_S'Length), 0];
                  Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
                  Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                         and then Msg.words (0) = 18 and then Str (1 .. 18) = "enrolled-secret-42",
                         "SEC-029.3: Restored secret decrypts identically after Import_Backup");
               end;
            end;
            CuBit.Memory_Loans.Close (Bkp_Buf);
         end if;

         --  7. Export_Install_Seed: refused without Secrets_Admin_Tag, returns valid Tier_Vault CBVT v2 with 2 slots.
         declare
            IPass : constant String := "InstallVaultPass2026!";
            P     : Page_U8 with Import, Address => IO_Buf.Base;
         begin
            P := [others => 0];
            for I in 1 .. IPass'Length loop P (I - 1) := Unsigned_8 (Character'Pos (IPass (I))); end loop;
            for I in 0 .. 31 loop P (IPass'Length + I) := Unsigned_8 (16#A0# + I); end loop;
            Msg := M.NULL_MESSAGE;
            Msg.tag := (label => SP.Export_Install_Seed_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [Unsigned_64 (IPass'Length), 32, 0, 0];
            Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_Error
                   and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted)),
                   "SEC-029.3: Export_Install_Seed REFUSED without Secrets_Admin_Tag");

            P := [others => 0];
            for I in 1 .. IPass'Length loop P (I - 1) := Unsigned_8 (Character'Pos (IPass (I))); end loop;
            for I in 0 .. 31 loop P (IPass'Length + I) := Unsigned_8 (16#A0# + I); end loop;
            Msg := M.NULL_MESSAGE;
            Msg.tag := (label => SP.Export_Install_Seed_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [Unsigned_64 (IPass'Length), 32, 0, 0];
            Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
            --  CBVT v2 header: bytes 0..3="CBVT", byte 4=2 (ver), byte 5=2 (Tier_Vault), byte 6=2 (slots), byte 7=0 (vault table)
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                   and then Msg.words (0) >= 128 and then Msg.words (0) <= 1_024
                   and then P (0) = Character'Pos ('C') and then P (1) = Character'Pos ('B')
                   and then P (2) = Character'Pos ('V') and then P (3) = Character'Pos ('T')
                   and then P (4) = 2 and then P (5) = 2 and then P (6) = 2 and then P (7) = 0,
                   "SEC-029.3: Export_Install_Seed produces opaque Tier_Vault CBVT v2 blob (Passphrase + Recovery slots)");

            --  7b. Export_Install_Seed (Install_Seed_System_Wifi):
            --      always emits a sealed CBVT v2 Tier_System blob (even with 0
            --      wifi/* secrets so post-install Wi-Fi persists) and carries
            --      wifi/* secrets with zero plaintext leak once stored.
            P := [others => 0];
            for I in 1 .. IPass'Length loop P (I - 1) := Unsigned_8 (Character'Pos (IPass (I))); end loop;
            for I in 0 .. 31 loop P (IPass'Length + I) := Unsigned_8 (16#A0# + I); end loop;
            Msg := M.NULL_MESSAGE;
            Msg.tag := (label => SP.Export_Install_Seed_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [Unsigned_64 (IPass'Length), 32, SP.Install_Seed_System_Wifi, 0];
            Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
            Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                   and then Msg.words (0) >= 128 and then Msg.words (0) <= 1_024
                   and then P (0) = Character'Pos ('C') and then P (1) = Character'Pos ('B')
                   and then P (2) = Character'Pos ('V') and then P (3) = Character'Pos ('T')
                   and then P (4) = 2 and then P (5) = 0 and then P (6) = 2 and then P (7) = 0,
                   "SEC-029.8: Export_Install_Seed (System_Wifi) produces sealed empty Tier_System CBVT v2 when no wifi/* secrets exist");

            declare
               Holder  : constant String := "com.cubit.wifi";
               WName   : constant String := "wifi/home-a1b2c3d4";
               WVal    : constant String := "SuperSecretWifiPass2026!";
               Leaked  : Boolean := False;
               Out_Len : Natural := 0;
            begin
               P := [others => 0];
               for I in 1 .. Holder'Length loop P (SP.Store_App_Off_Holder + I - 1) := Unsigned_8 (Character'Pos (Holder (I))); end loop;
               P (SP.Store_App_Off_HLen) := Unsigned_8 (Holder'Length);
               for I in 1 .. WName'Length loop P (SP.Store_App_Off_Name + I - 1) := Unsigned_8 (Character'Pos (WName (I))); end loop;
               for I in 1 .. WVal'Length loop P (SP.Store_App_Off_Value + I - 1) := Unsigned_8 (Character'Pos (WVal (I))); end loop;
               Msg := M.NULL_MESSAGE;
               Msg.tag := (label => SP.Store_For_App_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
               Msg.words := [SP.Tier_System, Unsigned_64 (WName'Length), Unsigned_64 (WVal'Length), 0];
               Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
               Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK,
                      "SEC-029.8: Store_For_App stores wifi/home-a1b2c3d4 for com.cubit.wifi in Tier_System");

               P := [others => 0];
               for I in 1 .. IPass'Length loop P (I - 1) := Unsigned_8 (Character'Pos (IPass (I))); end loop;
               for I in 0 .. 31 loop P (IPass'Length + I) := Unsigned_8 (16#A0# + I); end loop;
               Msg := M.NULL_MESSAGE;
               Msg.tag := (label => SP.Export_Install_Seed_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
               Msg.words := [Unsigned_64 (IPass'Length), 32, SP.Install_Seed_System_Wifi, 0];
               Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
               Out_Len := (if Msg.words (0) <= 4_096 then Natural (Msg.words (0)) else 0);
               if Out_Len >= WVal'Length then
                  for Off in 0 .. Out_Len - WVal'Length loop
                     declare
                        M_All : Boolean := True;
                     begin
                        for K in 0 .. WVal'Length - 1 loop
                           if P (Off + K) /= Unsigned_8 (Character'Pos (WVal (WVal'First + K))) then
                              M_All := False; exit;
                           end if;
                        end loop;
                        if M_All then Leaked := True; exit; end if;
                     end;
                  end loop;
               end if;
               Check (M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = SP.Reply_OK
                      and then Out_Len in 128 .. 4_096
                      and then P (0) = Character'Pos ('C') and then P (1) = Character'Pos ('B')
                      and then P (2) = Character'Pos ('V') and then P (3) = Character'Pos ('T')
                      and then P (4) = 2 and then P (5) = 0 and then P (6) = 2 and then P (7) = 0
                      and then not Leaked,
                      "SEC-029.8: Export_Install_Seed (System_Wifi) seals wifi/* into opaque Tier_System CBVT v2 (zero plaintext)");
            end;
         end;
      end;
   end if;

   ---------------------------------------------------------------------------
   --  8. Slice C: Live USB CCID (QEMU usb-ccid -> xhci.drv -> devmgr ->
   --     hwkey.svc) + SPARKPIV + RFC 6238 TOTP 2FA + BYOD key-unplug guard
   ---------------------------------------------------------------------------
   declare
      function Pack_PIN6 (S : String) return Unsigned_64 is
         Acc : Unsigned_64 := 0;
      begin
         for I in 0 .. 5 loop
            Acc := Acc or Shift_Left (Unsigned_64 (Character'Pos (S (S'First + I))), I * 8);
         end loop;
         return Acc;
      end Pack_PIN6;

      H_Msg : M.Message;
      H_Tag : M.MessageTag;
      Found_USB_CCID : Boolean := False;
   begin
      if Valid (HWKey_Ep) then
         for Try in 1 .. 30 loop
            H_Msg := M.NULL_MESSAGE;
            H_Msg.tag := (label => HKP.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
            H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
            if M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
              and then (H_Msg.words (0) and HKP.Flag_CCID_Present) /= 0
            then
               Found_USB_CCID := True;
               exit;
            end if;
            declare
               Ignore : constant Unsigned_64 := CuBit.Waits.Sleep_For (100);
               pragma Unreferenced (Ignore);
            begin
               null;
            end;
         end loop;
         Check (Found_USB_CCID,
                "Slice C: Live QEMU usb-ccid detected via xhci.drv -> devmgr -> hwkey.svc");

         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Test_Control, length => 1, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words (0) := HKP.Test_Attach_Mock_PIV;
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK,
                "Slice C: Attach simulated PIV token on hwkey.svc");

         --  Admin_User (2) REFUSED enrolling PIV key for Machine_Owner (1).
         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Enroll_PIV, length => 4, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words :=
           [0 => DI.To_Word (Work_Dom.Domain),
            1 => 1001,
            2 => 16#9A#,
            3 => 1 or 2 or Shift_Left (2, 8) or Shift_Left (1, 16)];
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_Error,
                "Slice C: Admin_User REFUSED enrolling PIV key for Machine_Owner");

         --  Machine_Owner (1) enrolls PIV key for Machine_Owner (1) with Fresh_Touch + BYOD_Freeze.
         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Enroll_PIV, length => 4, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words :=
           [0 => DI.To_Word (Work_Dom.Domain),
            1 => 1001,
            2 => 16#9A#,
            3 => 1 or 2 or Shift_Left (1, 8) or Shift_Left (1, 16)];
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK,
                "Slice C: Machine_Owner enrolls PIV X.509 cert via SPARKPIV + SHA-256");

         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Unlock_PIV, length => 4, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words := [0 => DI.To_Word (Work_Dom.Domain), 1 => 16#9A#, 2 => 6, 3 => Pack_PIN6 ("000000")];
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                and then H_Msg.words (0) /= 0,
                "Slice C: PIV unlock REFUSES wrong PIN");

         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Unlock_PIV, length => 4, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words := [0 => DI.To_Word (Work_Dom.Domain), 1 => 16#9A#, 2 => 6, 3 => Pack_PIN6 ("123456")];
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                and then H_Msg.words (0) = 0 and then H_Msg.words (1) = 2 and then H_Msg.words (2) = 3,
                "Slice C: PIV unlock GRANTS Hardware_Key + Local_Touch after PIN + Sign");

         declare
            Buf : Storage_Array (1 .. 32) with Import, Address => IO_Buf.Base;
         begin
            for I in Buf'Range loop
               Buf (I) := Storage_Element (I);
            end loop;
            H_Msg := M.NULL_MESSAGE;
            H_Msg.tag := (label => HKP.Op_Sign, length => 3, protocol => 0, ipc => <>, reserved => 0);
            H_Msg.words := [0 => 16#9A#, 1 => 16#11#, 2 => 32, 3 => 0];
            H_Tag := CuBit.Memory_Loans.Call_Lending (HWKey_Ep, H_Msg, IO_Buf, Writable => True,
                                                      Deadline => Deadline_Ms (2_000));
            Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                   and then H_Msg.words (0) = 8 and then Buf (1) = 16#30#,
                   "Slice C: PIV Op_Sign returns DER ECDSA signature (key stays on token)");
         end;

         declare
            B32 : constant String := "GEZDGNBVGY3TQOJQGEZDGNBVGY3TQOJQ";
            Buf : String (1 .. B32'Length) with Import, Address => IO_Buf.Base;
         begin
            Buf := B32;
            H_Msg := M.NULL_MESSAGE;
            H_Msg.tag := (label => HKP.Op_Enroll_TOTP, length => 4, protocol => 0, ipc => <>, reserved => 0);
            H_Msg.words := [0 => 1001, 1 => B32'Length, 2 => 1, 3 => 1];
            H_Tag := CuBit.Memory_Loans.Call_Lending (HWKey_Ep, H_Msg, IO_Buf, Writable => False,
                                                      Deadline => Deadline_Ms (2_000));
            Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                   and then H_Msg.words (0) = 20,
                   "Slice C: Enroll RFC 6238 Base32 TOTP 2FA credential");
         end;

         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Unlock_TOTP, length => 4, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words := [0 => 0, 1 => 287082, 2 => 59, 3 => HKP.TOTP_Flag_Password_OK];
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                and then H_Msg.words (0) = 0 and then H_Msg.words (2) = 1,
                "Slice C: RFC 6238 TOTP 287082 @ t=59 unlocks Personal Zone");

         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Unlock_TOTP, length => 4, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words := [0 => 0, 1 => 287082, 2 => 59, 3 => HKP.TOTP_Flag_Password_OK];
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                and then H_Msg.words (0) /= 0,
                "Slice C: Replayed TOTP code 287082 REFUSED by step guard");

         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Unlock_TOTP, length => 4, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words := [0 => DI.To_Word (Work_Dom.Domain), 1 => 081804, 2 => 1111111109,
                         3 => HKP.TOTP_Flag_Password_OK or HKP.TOTP_Flag_BYOD_Policy];
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                and then H_Msg.words (0) = 5,
                "Slice C: TOTP REFUSED on Hardware_Key-only BYOD Work Zone");

         H_Msg := M.NULL_MESSAGE;
         H_Msg.tag := (label => HKP.Op_Test_Control, length => 1, protocol => 0, ipc => <>, reserved => 0);
         H_Msg.words (0) := HKP.Test_Detach_Mock_PIV;
         H_Tag := IPC.Call (HWKey_Ep, H_Msg, Deadline_Ms (2_000));
         Check (M.Ending_Of (H_Tag) = M.Call_Answered and then H_Tag.label = HKP.Reply_OK
                and then H_Msg.words (0) >= 1,
                "Slice C: PIV unplug fires Evaluate_Key_Removal (BYOD lock/freeze)");
      end if;
   end;

   ---------------------------------------------------------------------------
   --  9. SEC-029.4: Live Ring-3 tpm.drv CRB MMIO, TPM2 Seal/Unseal, TPM NV
   --     Anti-Rollback Rejection on NVMe, and Direct PIV Slot 9D P-256 ECDH
   ---------------------------------------------------------------------------
   if Valid (TPM_Ep) and then Valid (Secrets_Admin_Ep) and then Valid (HWKey_Ep) then
      declare
         type Raw_Page is array (0 .. 8_191) of Unsigned_8;
         T_Msg, T_Msg2 : M.Message;
         T_Tag, T_Tag2 : M.MessageTag;
         Snap_Old      : array (0 .. 8_191) of Unsigned_8 := [others => 0];
         Snap_Old_Len  : Natural := 0;
         Snap_New      : array (0 .. 8_191) of Unsigned_8 := [others => 0];
         Snap_New_Len  : Natural := 0;

         function Read_CBVT_File
           (Path : String; Out_Buf : out Raw_Page; Out_Len : out Natural) return Boolean
         is
            Msg : M.Message := FS.Open_Request
              (FS.Nonempty_Path_Byte_Count (Path'Length), options => FS.OPEN_READ_ONLY);
            Tag : M.MessageTag;
            FD  : FS.File_Handle;
            Got : Natural := 0;
            P   : Raw_Page with Import, Address => IO_Buf.Base;
         begin
            Out_Buf := [others => 0]; Out_Len := 0;
            Write_Buf_String (Path);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
            if M.Ending_Of (Tag) /= M.Call_Answered or else Tag.label /= FS.REPLY_OK then
               return False;
            end if;
            FD := FS.File_Handle (Msg.words (0));
            Msg := FS.Read_Request (FD, 8_192);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Roots.Filesystem, Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            if M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = FS.REPLY_OK then
               Got := Natural (Unsigned_64'Min (Msg.words (0), 8_192));
               Out_Buf (0 .. Got - 1) := P (0 .. Got - 1);
               Out_Len := Got;
            end if;
            declare
               Cl : M.Message := FS.Close_Request (FD);
               Ig : M.MessageTag;
               pragma Unreferenced (Ig);
            begin
               Ig := IPC.Call (Roots.Filesystem, Cl, Deadline_Ms (2_000));
            end;
            return Out_Len >= 128;
         end Read_CBVT_File;

         function Write_CBVT_File (Path : String; Data : Raw_Page; Len : Natural) return Boolean is
            Msg : M.Message := FS.Open_Request
              (FS.Nonempty_Path_Byte_Count (Path'Length),
               options => FS.OPEN_WRITE_ONLY or FS.OPEN_CREATE or FS.OPEN_TRUNCATE);
            Tag : M.MessageTag;
            FD  : FS.File_Handle;
            OK  : Boolean;
            P   : Raw_Page with Import, Address => IO_Buf.Base;
         begin
            Write_Buf_String (Path);
            Tag := CuBit.Memory_Loans.Call_Lending
              (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
            if M.Ending_Of (Tag) /= M.Call_Answered or else Tag.label /= FS.REPLY_OK then
               return False;
            end if;
            FD := FS.File_Handle (Msg.words (0));
            P (0 .. Len - 1) := Data (0 .. Len - 1);
            Msg := FS.Write_Request (FD, Unsigned_64 (Len));
            Tag := CuBit.Memory_Loans.Call_Lending
              (Roots.Filesystem, Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
            OK := M.Ending_Of (Tag) = M.Call_Answered and then Tag.label = FS.REPLY_OK
                  and then Msg.words (0) = Unsigned_64 (Len);
            declare
               Fl : M.Message := FS.Flush_Request (FD);
               Cl : M.Message := FS.Close_Request (FD);
               Ig : M.MessageTag;
               pragma Unreferenced (Ig);
            begin
               Ig := IPC.Call (Roots.Filesystem, Fl, Deadline_Ms (2_000));
               Ig := IPC.Call (Roots.Filesystem, Cl, Deadline_Ms (2_000));
            end;
            return OK;
         end Write_CBVT_File;

         Snap_Old_RP : Raw_Page := [others => 0];
         Snap_New_RP : Raw_Page := [others => 0];
         pragma Unreferenced (Snap_Old, Snap_New);
      begin
         --  9a. Direct Ring-3 tpm.drv CRB MMIO status + untagged refusal
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => TPM_P.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
         T_Tag := IPC.Call (TPM_Ep, T_Msg, Deadline_Ms (3_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = TPM_P.Reply_OK
                and then (T_Msg.words (0) and (TPM_P.Flag_Present or TPM_P.Flag_CRB or TPM_P.Flag_NV_Ready))
                         = (TPM_P.Flag_Present or TPM_P.Flag_CRB or TPM_P.Flag_NV_Ready),
                "SEC-029.4: tpm.drv live CRB MMIO Op_Status reports Present + CRB + NV_Ready");

         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => TPM_P.Op_Seal_Secret, length => 1, protocol => 0, ipc => <>, reserved => 0);
         T_Tag := CuBit.Memory_Loans.Call_Lending (TPM_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
         T_Msg2 := M.NULL_MESSAGE;
         T_Msg2.tag := (label => TPM_P.Op_NV_Increment_Counter, length => 1, protocol => 0, ipc => <>, reserved => 0);
         T_Tag2 := IPC.Call (TPM_Ep, T_Msg2, Deadline_Ms (3_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = TPM_P.Reply_Error
                and then T_Msg.words (0) = TPM_P.Err_Unauthorized
                and then M.Ending_Of (T_Tag2) = M.Call_Answered and then T_Tag2.label = TPM_P.Reply_Error
                and then T_Msg2.words (0) = TPM_P.Err_Unauthorized,
                "SEC-029.4: tpm.drv REFUSES untagged Op_Seal_Secret and Op_NV_Increment_Counter");

         --  9b. secrets.svc Vault_Info reports TPM Anti-Rollback Active
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Vault_Info_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words (0) := SP.Tier_Vault;
         T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (3_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = SP.Reply_OK
                and then (T_Msg.words (0) and SP.Info_Flag_TPM_Anti_Rollback) /= 0,
                "SEC-029.4: secrets.svc Vault_Info reports TPM Anti-Rollback Active");

         --  9c. Initialize System Tier_Vault, store a secret, enroll TPM2_Seal, lock, and unlock via TPM2_Seal!
         declare
            Pass : constant String := "TPMVaultPass2026!";
         begin
            Write_Buf_String (Pass);
            T_Msg := M.NULL_MESSAGE;
            T_Msg.tag := (label => SP.Unlock_Vault_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            T_Msg.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, Unsigned_64 (Pass'Length), SP.KDF_Mode_PBKDF2_SHA384];
            T_Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
         end;

         Write_Buf_String ("tpm-secret", 0);
         Write_Buf_String ("hw-sealed-value-77", 10);
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Store_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words := [SP.Tier_Vault, 0, 10, 18];
         T_Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));

         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Enroll_HW_Factor_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words := [SP.Tier_Vault, SP.HW_Factor_TPM2_Seal, 0, 0];
         T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (10_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = SP.Reply_OK,
                "SEC-029.4: Enroll_HW_Factor (TPM2_Seal) seals vault KEK via Ring-3 tpm.drv CRB MMIO");

         --  Lock Tier_Vault and unlock directly via TPM2_Seal (zero passphrase!)
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Lock_Vault_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words (0) := SP.Tier_Vault;
         T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (3_000));

         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Unlock_HW_Factor_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words := [SP.Tier_Vault, SP.HW_Factor_TPM2_Seal, 0, 0];
         T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (10_000));
         declare
            Unsealed_OK : constant Boolean :=
              M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = SP.Reply_OK;
         begin
            Write_Buf_String ("tpm-secret", 0);
            T_Msg2 := M.NULL_MESSAGE;
            T_Msg2.tag := (label => SP.Use_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            T_Msg2.words := [SP.Tier_Vault, 0, 10, 0];
            T_Tag2 := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, T_Msg2, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Check (Unsealed_OK and then M.Ending_Of (T_Tag2) = M.Call_Answered
                   and then T_Tag2.label = SP.Reply_OK and then T_Msg2.words (0) = 18
                   and then Read_Buf_String (18) = "hw-sealed-value-77",
                   "SEC-029.4: Unlock_HW_Factor (TPM2_Seal) unseals via tpm.drv & restores secret");
         end;

         --  9d. Live NVMe Rollback Attack: snapshot gen G1, advance vault + TPM NV to G2,
         --      overwrite BOTH .cbvt and .cbvt.bak with G1, verify TPM NV floor refuses rollback!
         declare
            P_Main : constant String := "@system/secrets/tier-vlt-0000000000000000.cbvt";
            P_Bak  : constant String := "@system/secrets/tier-vlt-0000000000000000.cbvt.bak";
            R1_OK, R2_OK, W1_OK, W2_OK : Boolean := False;
         begin
            R1_OK := Read_CBVT_File (P_Main, Snap_Old_RP, Snap_Old_Len);
            --  Advance generation + TPM NV counter by storing a second secret
            Write_Buf_String ("tpm-gen2", 0);
            Write_Buf_String ("newer-generation-val", 8);
            T_Msg := M.NULL_MESSAGE;
            T_Msg.tag := (label => SP.Store_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            T_Msg.words := [SP.Tier_Vault, 0, 8, 20];
            T_Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
            R2_OK := Read_CBVT_File (P_Main, Snap_New_RP, Snap_New_Len);

            --  Lock Tier_Vault, replace both .cbvt and .cbvt.bak with the older G1 blob!
            T_Msg := M.NULL_MESSAGE;
            T_Msg.tag := (label => SP.Lock_Vault_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
            T_Msg.words (0) := SP.Tier_Vault;
            T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (3_000));

            W1_OK := R1_OK and then Write_CBVT_File (P_Main, Snap_Old_RP, Snap_Old_Len)
                     and then Write_CBVT_File (P_Bak, Snap_Old_RP, Snap_Old_Len);
            T_Msg := M.NULL_MESSAGE;
            T_Msg.tag := (label => SP.Unlock_HW_Factor_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            T_Msg.words := [SP.Tier_Vault, SP.HW_Factor_TPM2_Seal, 0, 0];
            T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (10_000));
            Check (W1_OK and then M.Ending_Of (T_Tag) = M.Call_Answered
                   and then T_Tag.label = SP.Reply_Error
                   and then T_Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed)),
                   "SEC-029.4: TPM NV anti-rollback REFUSES rolled-back .cbvt + .cbvt.bak on NVMe");

            --  Restore G2 blob and confirm unlock succeeds cleanly again
            W2_OK := R2_OK and then Write_CBVT_File (P_Main, Snap_New_RP, Snap_New_Len)
                     and then Write_CBVT_File (P_Bak, Snap_New_RP, Snap_New_Len);
            T_Msg := M.NULL_MESSAGE;
            T_Msg.tag := (label => SP.Unlock_HW_Factor_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            T_Msg.words := [SP.Tier_Vault, SP.HW_Factor_TPM2_Seal, 0, 0];
            T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (10_000));
            Check (W2_OK and then M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = SP.Reply_OK,
                   "SEC-029.4: Restoring current-generation .cbvt unlocks cleanly again");
         end;

         --  9e. Direct secrets.svc -> hwkey.svc PIV Slot 9D P-256 ECDH KEK wrap & unlock!
         --      First verify untagged caller is refused Err_Unauthorized on Op_PIV_ECDH_Derive.
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => HKP.Op_Test_Control, length => 1, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words (0) := HKP.Test_Attach_Mock_PIV;
         T_Tag := IPC.Call (HWKey_Ep, T_Msg, Deadline_Ms (2_000));

         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => HKP.Op_PIV_ECDH_Derive, length => 0, protocol => 0, ipc => <>, reserved => 0);
         T_Tag := CuBit.Memory_Loans.Call_Lending (HWKey_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = HKP.Reply_Error
                and then T_Msg.words (0) = HKP.Err_Unauthorized,
                "SEC-029.4: hwkey.svc REFUSES untagged Op_PIV_ECDH_Derive (HWKey_Vault_Tag required)");

         Write_Buf_String ("123456");
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Enroll_HW_Factor_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words := [SP.Tier_Vault, SP.HW_Factor_PIV_ECDH, 6, 0];
         T_Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = SP.Reply_OK,
                "SEC-029.4: Enroll_HW_Factor (PIV_ECDH) wraps KEK via Slot 9D P-256 ECDH");

         --  Lock Tier_Vault, verify wrong PIN refused, then unlock with real PIV Slot 9D ECDH!
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Lock_Vault_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words (0) := SP.Tier_Vault;
         T_Tag := IPC.Call (Secrets_Admin_Ep, T_Msg, Deadline_Ms (3_000));

         Write_Buf_String ("000000");
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Unlock_HW_Factor_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words := [SP.Tier_Vault, SP.HW_Factor_PIV_ECDH, 6, 0];
         T_Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = SP.Reply_Error
                and then T_Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed)),
                "SEC-029.4: Unlock_HW_Factor (PIV_ECDH) REFUSES wrong PIV PIN");

         Write_Buf_String ("123456");
         T_Msg := M.NULL_MESSAGE;
         T_Msg.tag := (label => SP.Unlock_HW_Factor_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
         T_Msg.words := [SP.Tier_Vault, SP.HW_Factor_PIV_ECDH, 6, 0];
         T_Tag := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, T_Msg, IO_Buf, Writable => True, Deadline => Deadline_Ms (10_000));
         Check (M.Ending_Of (T_Tag) = M.Call_Answered and then T_Tag.label = SP.Reply_OK,
                "SEC-029.4: Unlock_HW_Factor (PIV_ECDH) unlocks vault deterministically via Slot 9D ECDH");

         ----------------------------------------------------------------------
         --  10. SEC-029.6: Live 4-CPU KVM Adversarial Attack Suite
         ----------------------------------------------------------------------
         --  10a. Multi-CPU Concurrent TOCTOU Shared-Loan Mutation Attack against Login Fetch!
         declare
            Work_Admin : Worker_Info;
            Work_Hlp   : Worker_Info;
            TOCTOU_OK  : Boolean := False;
            Acc_N, Bad_N, Flips_N, Tot_N : Unsigned_64 := 0;
            Msg_T      : M.Message := M.NULL_MESSAGE;
            Tag_T      : M.MessageTag;
         begin
            Work_Admin := Spawn_Worker
              ("work-sec-admin", Work_Dom.Domain,
               Pkg_ID      => "com.cubit.secrets-app",
               Sec_Rights  => SP.Right_Admin or SP.Right_Write_Only,
               Sec_Pattern => "*",
               Sec_Tag     => SP.Secrets_Admin_Tag);
            Work_Hlp := Spawn_Worker
              ("work-login-hlp", Work_Dom.Domain,
               Pkg_ID            => "com.cubit-os.login-helper.mail",
               Sec_Rights        => 0,
               Sec_Pattern       => "",
               Sec_Tag           => LHP.Secrets_Login_Helper_Tag,
               Helper_Proto_Mask => LHP.Proto_Bit_IMAP_Login);

            TOCTOU_OK :=
              Work_Admin.OK and then Work_Hlp.OK
              and then Sec_Set_Process_Identity
                (Work_W.PID, Work_Dom.Domain, "com.cubit.test.work-worker",
                 SP.Right_Read or SP.Right_Write_Only or SP.Right_Login_Helper, "mail/*",
                 Scope_Proto_Mask => LHP.Proto_Bit_IMAP_Login)
              and then W_Sec_Store (Work_W, "mail/imap", "toctou-secret-val")
              and then W_Sec_Set_Target
                (Work_Admin, "mail/imap", Unsigned_32 (TP.Service_Role),
                 "mail.example.com", 993, LHP.Proto_Bit_IMAP_Login);

            if TOCTOU_OK then
               Msg_T.tag := (label => Cmd_TOCTOU_Attack, length => 3, protocol => 0, ipc => <>, reserved => 0);
               Msg_T.words := [SP.Tier_Domain, M.To_Word (Work_W.PID), 30, 0];
               Tag_T := IPC.Call (Work_Hlp.Mailbox, Msg_T, Deadline_Ms (15_000));
               if M.Ending_Of (Tag_T) = M.Call_Answered then
                  Tot_N   := Msg_T.words (0);
                  Acc_N   := Msg_T.words (1);
                  Bad_N   := Msg_T.words (2);
                  Flips_N := Msg_T.words (3);
               end if;
            end if;
            pragma Unreferenced (Acc_N);

            Check (TOCTOU_OK and then Tot_N = 30 and then Flips_N > 0 and then Bad_N = 0,
                   "SEC-029.6: Multi-CPU TOCTOU Login_Fetch loan-mutation race (30 calls) leaks 0 unpinned/malformed fetches");
         end;

         --  10b. Malformed Fetch_Secret_For_Login (reserved byte, uppercase peer, invalid protocol, untagged caller)
         declare
            type Page_U8 is array (0 .. 4_095) of Unsigned_8;
            Buf       : Page_U8 with Import, Address => IO_Buf.Base;
            Sys_Hlp   : constant Endpoint :=
              HC.Derive (Badged (Secrets_Ep, Read_Write_No_Grant, LHP.Secrets_Login_Helper_Tag));
            Nm        : constant String := "mail/imap";
            Pr        : constant String := "mail.example.com";
            Own_PID   : constant M.Process_ID := M.Registered_Driver (M.DRIVER_PROCMGR);
            Msg_E     : M.Message;
            Tag_E     : M.MessageTag;
            Res_Refused, Upper_Refused, Proto_Refused, Untagged_Refused : Boolean := False;

            procedure Fill_Base_Fetch is
            begin
               Buf := [others => 0];
               Buf (LHP.Fetch_Off_Name_Len) := Unsigned_8 (Nm'Length);
               Buf (LHP.Fetch_Off_Peer_Len) := Unsigned_8 (Pr'Length);
               for I in 1 .. Nm'Length loop Buf (LHP.Fetch_Off_Name + I - 1) := Unsigned_8 (Character'Pos (Nm (I))); end loop;
               for I in 1 .. Pr'Length loop Buf (LHP.Fetch_Off_Peer + I - 1) := Unsigned_8 (Character'Pos (Pr (I))); end loop;
            end Fill_Base_Fetch;
         begin
            --  Non-zero reserved byte
            Fill_Base_Fetch;
            Buf (LHP.Fetch_Off_Reserved + 2) := 1;
            Msg_E := M.NULL_MESSAGE;
            Msg_E.tag := (label => LHP.Fetch_Secret_For_Login_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_E.words := [SP.Tier_System, M.To_Word (Own_PID) + 999, 993, 0];
            Tag_E := CuBit.Memory_Loans.Call_Lending (Sys_Hlp, Msg_E, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Res_Refused := M.Ending_Of (Tag_E) = M.Call_Answered and then Tag_E.label = SP.Reply_Error
              and then Msg_E.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Malformed_Request));

            --  Uppercase peer rejected by Valid_Peer
            Fill_Base_Fetch;
            Buf (LHP.Fetch_Off_Peer) := Unsigned_8 (Character'Pos ('M'));
            Msg_E := M.NULL_MESSAGE;
            Msg_E.tag := (label => LHP.Fetch_Secret_For_Login_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_E.words := [SP.Tier_System, M.To_Word (Own_PID) + 999, 993, 0];
            Tag_E := CuBit.Memory_Loans.Call_Lending (Sys_Hlp, Msg_E, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Upper_Refused := M.Ending_Of (Tag_E) = M.Call_Answered and then Tag_E.label = SP.Reply_Error
              and then Msg_E.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Malformed_Request));

            --  Invalid Login_Protocol byte (99) rejected
            Fill_Base_Fetch;
            Msg_E := M.NULL_MESSAGE;
            Msg_E.tag := (label => LHP.Fetch_Secret_For_Login_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_E.words := [SP.Tier_System, M.To_Word (Own_PID) + 999, 993, 99];
            Tag_E := CuBit.Memory_Loans.Call_Lending (Sys_Hlp, Msg_E, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Proto_Refused := M.Ending_Of (Tag_E) = M.Call_Answered and then Tag_E.label = SP.Reply_Error
              and then Msg_E.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Malformed_Request));

            --  Untagged caller (no Secrets_Login_Helper_Tag) rejected
            Fill_Base_Fetch;
            Msg_E := M.NULL_MESSAGE;
            Msg_E.tag := (label => LHP.Fetch_Secret_For_Login_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_E.words := [SP.Tier_System, M.To_Word (Own_PID) + 999, 993, 0];
            Tag_E := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_E, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Untagged_Refused := M.Ending_Of (Tag_E) = M.Call_Answered and then Tag_E.label = SP.Reply_Error
              and then Msg_E.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted));

            Check (Res_Refused and then Upper_Refused and then Proto_Refused and then Untagged_Refused,
                   "SEC-029.7: Login_Fetch reserved byte, uppercase peer, bad protocol & untagged caller ALL refused");
         end;

         --  10c. Cross-App Spoofing inside SAME Trust Domain (com.evil.spoof vs work-worker)
         declare
            Evil_W : constant Worker_Info :=
              Spawn_Worker ("evil-spoof", Work_Dom.Domain, "com.evil.spoof",
                            SP.Right_Read or SP.Right_Write_Only or SP.Right_Login_Helper, "mail/*",
                            Scope_Proto_Mask => LHP.Proto_Bit_IMAP_Login);
            E_OK   : Boolean := False;
            E_Buf  : String (1 .. 64);
            E_Len  : Natural := 0;
            E_Use, E_Store, E_Forget, E_SetTgt : Boolean := True;
         begin
            if Evil_W.OK then
               W_Sec_Use (Evil_W, "mail/imap", E_OK, E_Buf, E_Len);
               E_Use    := E_OK;
               E_Store  := W_Sec_Store (Evil_W, "mail/imap", "overwritten-by-evil");
               E_Forget := W_Sec_Forget (Evil_W, "mail/imap");
               E_SetTgt := W_Sec_Set_Target
                 (Evil_W, "mail/imap", Unsigned_32 (TP.Service_Role), "evil.com", 443);
            end if;
            Check (Evil_W.OK and then not E_Use and then not E_Store
                   and then not E_Forget and then not E_SetTgt,
                   "SEC-029.6: Same-domain spoofed app (com.evil.spoof) REFUSED Use/Store/Forget/Set_Targets");
         end;

         --  10d. Step-Up Wrong-Passphrase Invalidation & Process-Revocation Invalidation
         declare
            Good_P : constant String := "TPMVaultPass2026!";
            Bad_P  : constant String := "WrongStepUpPass99";
            Msg_S  : M.Message;
            Tag_S  : M.MessageTag;
            SU1_OK, Bad_Invalidated, Rev_Invalidated : Boolean := False;
            Own_PID : constant M.Process_ID := M.Registered_Driver (M.DRIVER_PROCMGR);
         begin
            --  1. Grant step-up on System Tier_Vault with valid passphrase
            Write_Buf_String (Good_P);
            Msg_S := M.NULL_MESSAGE;
            Msg_S.tag := (label => SP.Step_Up_Authenticate_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_S.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, Unsigned_64 (Good_P'Length), SP.KDF_Mode_PBKDF2_SHA384];
            Tag_S := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_S, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
            SU1_OK := M.Ending_Of (Tag_S) = M.Call_Answered and then Tag_S.label = SP.Reply_OK;

            --  2. Failed step-up MUST immediately clear Active_Step_Up!
            Write_Buf_String (Bad_P);
            Msg_S := M.NULL_MESSAGE;
            Msg_S.tag := (label => SP.Step_Up_Authenticate_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_S.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, Unsigned_64 (Bad_P'Length), SP.KDF_Mode_PBKDF2_SHA384];
            Tag_S := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_S, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
            if M.Ending_Of (Tag_S) = M.Call_Answered and then Tag_S.label = SP.Reply_Error then
               Write_Buf_String ("tpm-secret");
               Msg_S := M.NULL_MESSAGE;
               Msg_S.tag := (label => SP.Reveal_Once_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
               Msg_S.words := [SP.Tier_Vault, 0, 10, 0];
               Tag_S := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_S, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
               Bad_Invalidated := M.Ending_Of (Tag_S) = M.Call_Answered and then Tag_S.label = SP.Reply_Error
                 and then Msg_S.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted));
            end if;

            --  3. Re-grant step-up, then Revoke_Process on our PID -> MUST clear Active_Step_Up!
            Write_Buf_String (Good_P);
            Msg_S := M.NULL_MESSAGE;
            Msg_S.tag := (label => SP.Step_Up_Authenticate_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_S.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, Unsigned_64 (Good_P'Length), SP.KDF_Mode_PBKDF2_SHA384];
            Tag_S := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_S, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));

            Msg_S := M.NULL_MESSAGE;
            Msg_S.tag := (label => SP.Revoke_Process_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Msg_S.words := [M.To_Word (Own_PID), 0, 0, 0];
            Tag_S := IPC.Call (Secrets_Policy_Ep, Msg_S, Deadline_Ms (3_000));

            Write_Buf_String ("tpm-secret");
            Msg_S := M.NULL_MESSAGE;
            Msg_S.tag := (label => SP.Reveal_Once_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_S.words := [SP.Tier_Vault, 0, 10, 0];
            Tag_S := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_S, IO_Buf, Writable => True, Deadline => Deadline_Ms (3_000));
            Rev_Invalidated := M.Ending_Of (Tag_S) = M.Call_Answered and then Tag_S.label = SP.Reply_Error
              and then Msg_S.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Granted));

            --  Restore probe admin identity for Backup-as-Vault test below
            declare
               Re_OK : constant Boolean :=
                 Sec_Set_Process_Identity
                   (Own_PID, DI.System_Domain, "com.cubit.secrets-app",
                    SP.Right_Admin or SP.Right_Read or SP.Right_Write_Only, "*");
               pragma Unreferenced (Re_OK);
            begin
               null;
            end;

            Check (SU1_OK and then Bad_Invalidated and then Rev_Invalidated,
                   "SEC-029.6: Failed step-up and Revoke_Process immediately invalidate Active_Step_Up");
         end;

         --  10e. Backup-as-Vault Replay & Vault-as-Backup Confusion Attack (live NVMe!)
         declare
            P_Main   : constant String := "@system/secrets/tier-vlt-0000000000000000.cbvt";
            P_Bak    : constant String := "@system/secrets/tier-vlt-0000000000000000.cbvt.bak";
            Good_P   : constant String := "TPMVaultPass2026!";
            Bkp_P    : constant String := "AdvBackupPass2026!";
            Bkp_Buf  : CuBit.Memory_Loans.Buffer;
            Bkp_OK   : Boolean := False;
            Bkp_Raw  : Raw_Page := [others => 0];
            Bkp_Len  : Natural := 0;
            Vlt_Raw  : Raw_Page := [others => 0];
            Vlt_Len  : Natural := 0;
            B_As_V_Refused, V_As_B_Refused : Boolean := False;
            Msg_B    : M.Message;
            Tag_B    : M.MessageTag;
         begin
            --  Re-grant step-up on Tier_Vault so Export_Backup / Import_Backup are permitted
            Write_Buf_String (Good_P);
            Msg_B := M.NULL_MESSAGE;
            Msg_B.tag := (label => SP.Step_Up_Authenticate_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Msg_B.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, Unsigned_64 (Good_P'Length), SP.KDF_Mode_PBKDF2_SHA384];
            Tag_B := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_B, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));

            CuBit.Memory_Loans.Create_Mapped (SP.Backup_Loan_Pages, Bkp_Buf, Bkp_OK);
            if Bkp_OK and then Read_CBVT_File (P_Main, Vlt_Raw, Vlt_Len) then
               declare
                  type Big_U8 is array (0 .. SP.Backup_Loan_Bytes - 1) of Unsigned_8;
                  BP : Big_U8 with Import, Address => Bkp_Buf.Base;
               begin
                  --  Export genuine Payload_Backup_Archive
                  BP := [others => 0];
                  for I in 1 .. Bkp_P'Length loop BP (I - 1) := Unsigned_8 (Character'Pos (Bkp_P (I))); end loop;
                  Msg_B := M.NULL_MESSAGE;
                  Msg_B.tag := (label => SP.Export_Backup_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Msg_B.words := [SP.Tier_Vault, Unsigned_64 (Bkp_P'Length), SP.KDF_Mode_PBKDF2_SHA384, 0];
                  Tag_B := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_B, Bkp_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
                  if M.Ending_Of (Tag_B) = M.Call_Answered and then Tag_B.label = SP.Reply_OK
                    and then Msg_B.words (0) in 128 .. 8_192
                  then
                     Bkp_Len := Natural (Msg_B.words (0));
                     for I in 0 .. Bkp_Len - 1 loop Bkp_Raw (I) := BP (I); end loop;

                     --  Attack 1: Feed raw Vault .cbvt into Import_Backup -> MUST refuse!
                     BP := [others => 0];
                     for I in 1 .. Good_P'Length loop BP (I - 1) := Unsigned_8 (Character'Pos (Good_P (I))); end loop;
                     for I in 0 .. Vlt_Len - 1 loop BP (Good_P'Length + I) := Vlt_Raw (I); end loop;
                     Msg_B := M.NULL_MESSAGE;
                     Msg_B.tag := (label => SP.Import_Backup_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                     Msg_B.words := [SP.Tier_Vault, Unsigned_64 (Good_P'Length), Unsigned_64 (Vlt_Len), 0];
                     Tag_B := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_B, Bkp_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
                     V_As_B_Refused := M.Ending_Of (Tag_B) = M.Call_Answered and then Tag_B.label = SP.Reply_Error
                       and then Msg_B.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed));

                     --  Attack 2: Replace live NVMe vault .cbvt + .bak with Backup archive & try Unlock_Vault!
                     Msg_B := M.NULL_MESSAGE;
                     Msg_B.tag := (label => SP.Lock_Vault_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
                     Msg_B.words (0) := SP.Tier_Vault;
                     Tag_B := IPC.Call (Secrets_Admin_Ep, Msg_B, Deadline_Ms (3_000));

                     if Write_CBVT_File (P_Main, Bkp_Raw, Bkp_Len)
                       and then Write_CBVT_File (P_Bak, Bkp_Raw, Bkp_Len)
                     then
                        Write_Buf_String (Bkp_P);
                        Msg_B := M.NULL_MESSAGE;
                        Msg_B.tag := (label => SP.Unlock_Vault_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                        Msg_B.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, Unsigned_64 (Bkp_P'Length), SP.KDF_Mode_PBKDF2_SHA384];
                        Tag_B := CuBit.Memory_Loans.Call_Lending (Secrets_Admin_Ep, Msg_B, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
                        B_As_V_Refused := M.Ending_Of (Tag_B) = M.Call_Answered and then Tag_B.label = SP.Reply_Error
                          and then Msg_B.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed));
                     end if;

                     --  Restore genuine vault .cbvt + .cbvt.bak
                     declare
                        Rest_OK : constant Boolean :=
                          Write_CBVT_File (P_Main, Vlt_Raw, Vlt_Len)
                          and then Write_CBVT_File (P_Bak, Vlt_Raw, Vlt_Len);
                        pragma Unreferenced (Rest_OK);
                     begin
                        null;
                     end;
                  end if;
               end;
               CuBit.Memory_Loans.Close (Bkp_Buf);
            end if;
            Check (B_As_V_Refused and then V_As_B_Refused,
                   "SEC-029.6: Backup-as-Vault replay & Vault-as-Backup confusion BOTH REFUSED");
         end;

         --  10f. Unauthorized Kernel Debug.Mint against secrets.svc, tpm.drv, hwkey.svc REFUSED!
         declare
            Sec_PID : constant M.Process_ID := M.Registered_Driver (SP.Service_Role);
            TPM_PID : constant M.Process_ID := M.Registered_Driver (TPM_P.Service_Role);
            HWK_PID : constant M.Process_ID := M.Registered_Driver (Unsigned_64 (HKP.Service_Role));

            function Worker_Debug_Refused (Target : M.Process_ID) return Boolean is
               Msg_D : M.Message := M.NULL_MESSAGE;
               Tag_D : M.MessageTag;
            begin
               if Target = M.No_Process then
                  return False;
               end if;
               Msg_D.tag := (label => Cmd_Try_Debug_Mint, length => 1, protocol => 0, ipc => <>, reserved => 0);
               Msg_D.words := [M.To_Word (Target), 0, 0, 0];
               Tag_D := IPC.Call (Work_W.Mailbox, Msg_D, Deadline_Ms (3_000));
               return M.Ending_Of (Tag_D) = M.Call_Answered and then Msg_D.words (0) = 0;
            end Worker_Debug_Refused;
         begin
            Check (Worker_Debug_Refused (Sec_PID)
                   and then Worker_Debug_Refused (TPM_PID)
                   and then Worker_Debug_Refused (HWK_PID),
                   "SEC-029.6: Kernel Debug.Mint REFUSED against secrets.svc, tpm.drv, and hwkey.svc");
         end;

         --  10g. Missing-File Tamper Detection Against TPM NV Floor (live NVMe!)
         declare
            P_Main   : constant String := "@system/secrets/tier-vlt-0000000000000000.cbvt";
            P_Bak    : constant String := "@system/secrets/tier-vlt-0000000000000000.cbvt.bak";
            Good_P   : constant String := "TPMVaultPass2026!";
            Vlt_Raw  : Raw_Page := [others => 0];
            Vlt_Len  : Natural := 0;
            Unlink_1, Unlink_2, Refused_Fresh, Flag_Set, Restored_Clean : Boolean := False;
            Msg_M    : M.Message;
            Tag_M    : M.MessageTag;

            function Unlink_File (Path : String) return Boolean is
               U_Msg : M.Message := M.NULL_MESSAGE;
               U_Tag : M.MessageTag;
            begin
               Write_Buf_String (Path);
               U_Msg.tag := (label => FS.OP_UNLINK, length => 4,
                             protocol => 0, ipc => <>, reserved => 0);
               U_Msg.words := [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0];
               U_Tag := CuBit.Memory_Loans.Call_Lending
                 (Roots.Filesystem, U_Msg, IO_Buf, Writable => False, Deadline => Deadline_Ms (3_000));
               return M.Ending_Of (U_Tag) = M.Call_Answered and then U_Tag.label = FS.REPLY_OK;
            end Unlink_File;
         begin
            if Read_CBVT_File (P_Main, Vlt_Raw, Vlt_Len) then
               Msg_M := M.NULL_MESSAGE;
               Msg_M.tag := (label => SP.Lock_Vault_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
               Msg_M.words (0) := SP.Tier_Vault;
               Tag_M := IPC.Call (Secrets_Admin_Ep, Msg_M, Deadline_Ms (3_000));

               Unlink_1 := Unlink_File (P_Main);
               Unlink_2 := Unlink_File (P_Bak);
               if Unlink_1 and then Unlink_2 then
                  --  Attempt to silently create a fresh blank vault while TPM NV floor > 0 -> MUST REFUSE!
                  Write_Buf_String ("AttackerFreshPass2026!");
                  Msg_M := M.NULL_MESSAGE;
                  Msg_M.tag := (label => SP.Unlock_Vault_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Msg_M.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, 22, SP.KDF_Mode_PBKDF2_SHA384];
                  Tag_M := CuBit.Memory_Loans.Call_Lending
                    (Secrets_Admin_Ep, Msg_M, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
                  Refused_Fresh := M.Ending_Of (Tag_M) = M.Call_Answered and then Tag_M.label = SP.Reply_Error
                    and then Msg_M.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Auth_Failed));

                  --  Vault_Info MUST report Info_Flag_Vault_Missing_Tamper + Info_Flag_PCR_Policy_Bound!
                  Msg_M := M.NULL_MESSAGE;
                  Msg_M.tag := (label => SP.Vault_Info_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg_M.words (0) := SP.Tier_Vault;
                  Tag_M := IPC.Call (Secrets_Admin_Ep, Msg_M, Deadline_Ms (3_000));
                  Flag_Set := M.Ending_Of (Tag_M) = M.Call_Answered and then Tag_M.label = SP.Reply_OK
                    and then (Msg_M.words (0) and SP.Info_Flag_Vault_Missing_Tamper) /= 0
                    and then (Msg_M.words (0) and SP.Info_Flag_PCR_Policy_Bound) /= 0;
               end if;

               --  Restore genuine vault files and verify clean unlock clears tamper flag
               if Write_CBVT_File (P_Main, Vlt_Raw, Vlt_Len)
                 and then Write_CBVT_File (P_Bak, Vlt_Raw, Vlt_Len)
               then
                  Write_Buf_String (Good_P);
                  Msg_M := M.NULL_MESSAGE;
                  Msg_M.tag := (label => SP.Unlock_Vault_Operation, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Msg_M.words := [SP.Tier_Vault, SP.Slot_Kind_Passphrase, Unsigned_64 (Good_P'Length), SP.KDF_Mode_PBKDF2_SHA384];
                  Tag_M := CuBit.Memory_Loans.Call_Lending
                    (Secrets_Admin_Ep, Msg_M, IO_Buf, Writable => True, Deadline => Deadline_Ms (15_000));
                  if M.Ending_Of (Tag_M) = M.Call_Answered and then Tag_M.label = SP.Reply_OK then
                     Msg_M := M.NULL_MESSAGE;
                     Msg_M.tag := (label => SP.Vault_Info_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
                     Msg_M.words (0) := SP.Tier_Vault;
                     Tag_M := IPC.Call (Secrets_Admin_Ep, Msg_M, Deadline_Ms (3_000));
                     Restored_Clean := M.Ending_Of (Tag_M) = M.Call_Answered and then Tag_M.label = SP.Reply_OK
                       and then (Msg_M.words (0) and SP.Info_Flag_Vault_Missing_Tamper) = 0;
                  end if;
               end if;
            end if;
            Check (Refused_Fresh and then Flag_Set and then Restored_Clean,
                   "SEC-029.6: Missing .cbvt/.bak with TPM NV floor > 0 REFUSES fresh create & sets tamper flag");
         end;

         --  10h. Evil-Maid Measured-Boot PCR Tamper Refusal on TPM2_Unseal AND TPM2_NV_Increment!
         declare
            TPM_V_Ep  : constant Endpoint :=
              HC.Derive (Badged (TPM_Ep, Read_Write_No_Grant, TPM_P.TPM_Vault_Tag));
            Msg_P     : M.Message;
            Tag_P     : M.MessageTag;
            P         : Raw_Page with Import, Address => IO_Buf.Base;
            Priv_L, Pub_L : Unsigned_64 := 0;
            Priv_Copy : array (0 .. 511) of Unsigned_8 := [others => 0];
            Pub_Copy  : array (0 .. 511) of Unsigned_8 := [others => 0];
            Status_PCR, Clean_Unseal, PCR4_Extended, Unseal_Refused, NV_Refused : Boolean := False;
         begin
            if Valid (TPM_V_Ep) then
               --  1. Verify Op_Status advertises Flag_PCR_Policy_Bound AND Flag_Session_Encrypted (Wave 3)
               Msg_P := M.NULL_MESSAGE;
               Msg_P.tag := (label => TPM_P.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
               Tag_P := IPC.Call (TPM_V_Ep, Msg_P, Deadline_Ms (3_000));
               Status_PCR := M.Ending_Of (Tag_P) = M.Call_Answered and then Tag_P.label = TPM_P.Reply_OK
                 and then (Msg_P.words (0) and TPM_P.Flag_PCR_Policy_Bound) /= 0
                 and then (Msg_P.words (0) and TPM_P.Flag_Session_Encrypted) /= 0;

               --  2. Seal 32-byte KEK under Boot_PCR_Mask (PCRs 0,2,4,7,11) & verify clean Unseal succeeds
               P (0 .. 31) := [for I in 0 .. 31 => Unsigned_8 (16#C0# + (I mod 16))];
               Msg_P := M.NULL_MESSAGE;
               Msg_P.tag := (label => TPM_P.Op_Seal_Secret, length => 1, protocol => 0, ipc => <>, reserved => 0);
               Msg_P.words := [1, 0, 0, 0];
               Tag_P := CuBit.Memory_Loans.Call_Lending
                 (TPM_V_Ep, Msg_P, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
               if M.Ending_Of (Tag_P) = M.Call_Answered and then Tag_P.label = TPM_P.Reply_OK
                 and then Msg_P.words (0) in 1 .. 512 and then Msg_P.words (1) in 1 .. 512
               then
                  Priv_L := Msg_P.words (0);
                  Pub_L  := Msg_P.words (1);
                  for I in 0 .. Natural (Priv_L) - 1 loop Priv_Copy (I) := P (4 + I); end loop;
                  for I in 0 .. Natural (Pub_L) - 1 loop Pub_Copy (I) := P (4 + Natural (Priv_L) + I); end loop;

                  for I in 0 .. Natural (Priv_L) - 1 loop P (I) := Priv_Copy (I); end loop;
                  for I in 0 .. Natural (Pub_L) - 1 loop P (Natural (Priv_L) + I) := Pub_Copy (I); end loop;
                  Msg_P := M.NULL_MESSAGE;
                  Msg_P.tag := (label => TPM_P.Op_Unseal_Secret, length => 2, protocol => 0, ipc => <>, reserved => 0);
                  Msg_P.words := [Priv_L, Pub_L, 0, 0];
                  Tag_P := CuBit.Memory_Loans.Call_Lending
                    (TPM_V_Ep, Msg_P, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                  Clean_Unseal := M.Ending_Of (Tag_P) = M.Call_Answered and then Tag_P.label = TPM_P.Reply_OK
                    and then Msg_P.words (0) = 32 and then P (0) = 16#C0#;

                  --  3. Simulate Evil-Maid boot tamper: extend PCR 4 (bootloader/kernel measurement)!
                  P (0 .. 31) := [others => 16#EE#];
                  Msg_P := M.NULL_MESSAGE;
                  Msg_P.tag := (label => TPM_P.Op_Extend_PCR, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg_P.words := [4, 0, 0, 0];
                  Tag_P := CuBit.Memory_Loans.Call_Lending
                    (TPM_V_Ep, Msg_P, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                  PCR4_Extended := M.Ending_Of (Tag_P) = M.Call_Answered and then Tag_P.label = TPM_P.Reply_OK;

                  --  4. Unseal MUST fail with Err_Policy_Failed (TPM_RC_POLICY_FAIL)!
                  for I in 0 .. Natural (Priv_L) - 1 loop P (I) := Priv_Copy (I); end loop;
                  for I in 0 .. Natural (Pub_L) - 1 loop P (Natural (Priv_L) + I) := Pub_Copy (I); end loop;
                  Msg_P := M.NULL_MESSAGE;
                  Msg_P.tag := (label => TPM_P.Op_Unseal_Secret, length => 2, protocol => 0, ipc => <>, reserved => 0);
                  Msg_P.words := [Priv_L, Pub_L, 0, 0];
                  Tag_P := CuBit.Memory_Loans.Call_Lending
                    (TPM_V_Ep, Msg_P, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                  Unseal_Refused := M.Ending_Of (Tag_P) = M.Call_Answered and then Tag_P.label = TPM_P.Reply_Error
                    and then Msg_P.words (0) = TPM_P.Err_Policy_Failed;

                  --  5. NV_Increment on existing Tier_Vault slot 1 MUST ALSO fail with Err_Policy_Failed!
                  Msg_P := M.NULL_MESSAGE;
                  Msg_P.tag := (label => TPM_P.Op_NV_Increment_Counter, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Msg_P.words := [1, 0, 0, 0];
                  Tag_P := IPC.Call (TPM_V_Ep, Msg_P, Deadline_Ms (5_000));
                  NV_Refused := M.Ending_Of (Tag_P) = M.Call_Answered and then Tag_P.label = TPM_P.Reply_Error
                    and then Msg_P.words (0) = TPM_P.Err_Policy_Failed;
               end if;
            end if;
            Check (Status_PCR and then Clean_Unseal and then PCR4_Extended
                   and then Unseal_Refused and then NV_Refused,
                   "SEC-029.6: Evil-Maid PCR-4 tamper REFUSES both TPM2_Unseal and TPM2_NV_Increment (AES-128-CFB bus encrypted)");
         end;

         --  10i. Wave 2 + Wave 3: Upgrade-Resilient Signed TPM2 PolicyAuthorize!
         --  Verifies:
         --    (a) Forged ECDSA P-256 policy approval is REFUSED (Err_Policy_Failed)
         --    (b) Valid signed PolicyAuthorize activates Flag_Policy_Authorize
         --    (c) Authority key swap is REFUSED (pinned immutable authority key)
         --    (d) Signed OS upgrade (PCR-4 extend + signed Policy_Hash_V2 rotation)
         --        seamlessly preserves BOTH Op_Unseal_Secret AND Op_NV_Increment_Counter!
         --    (e) Unsigned Evil-Maid PCR-4 tamper REFUSES both Unseal & NV_Increment!
         declare
            use type SPARKNaCl.Byte_Seq;
            TPM_V_Ep : constant Endpoint :=
              HC.Derive (Badged (TPM_Ep, Read_Write_No_Grant, TPM_P.TPM_Vault_Tag));
            P        : Raw_Page with Import, Address => IO_Buf.Base;
            D1       : constant SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half :=
              [0 => 16#12#, 1 => 16#34#, 31 => 16#7F#, others => 16#55#];
            D2       : constant SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half :=
              [0 => 16#22#, 1 => 16#44#, 31 => 16#6F#, others => 16#33#];
            K1       : constant SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half :=
              [0 => 16#21#, 1 => 16#43#, 31 => 16#33#, others => 16#66#];
            K2       : constant SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half :=
              [0 => 16#31#, 1 => 16#53#, 31 => 16#23#, others => 16#77#];
            B40      : constant SPARKNaCl.Byte_Seq (0 .. 39) :=
              [for I in 0 .. 39 => SPARKNaCl.Byte (I + 5)];
            Pub1, Pub2 : SPARKNaCl.Byte_Seq (0 .. 64) := [others => 0];
            Jac        : SPARKTLSCrypto.P256.Point.P256_Jacobian;
            R_Sig, S_Sig : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half := [others => 0];
            Pol_V1, Pol_V2 : SPARKNaCl.Bytes_32 := [others => 0];
            Hash_Pol : SPARKTLSCrypto.Hashing.SHA256.Digest := [others => 0];
            Sign_OK  : Boolean := False;
            Msg_A    : M.Message;
            Tag_A    : M.MessageTag;
            Priv_L, Pub_L : Unsigned_64 := 0;
            Priv_C   : array (0 .. 511) of Unsigned_8 := [others => 0];
            Pub_C    : array (0 .. 511) of Unsigned_8 := [others => 0];
            Forged_Refused, Auth_Installed, Swap_Refused : Boolean := False;
            V1_Sealed, V1_NV_OK, Upgrade_Rotated : Boolean := False;
            V2_Unseal_OK, V2_NV_OK : Boolean := False;
            Evil_Unseal_Refused, Evil_NV_Refused : Boolean := False;

            procedure Write_Bundle
              (Pub65 : SPARKNaCl.Byte_Seq;
               Pol   : SPARKNaCl.Bytes_32;
               R_S   : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half;
               S_S   : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half)
            is
            begin
               for I in 0 .. 31 loop
                  P (I)       := Unsigned_8 (Pub65 (SPARKNaCl.N32 (1 + I)));
                  P (32 + I)  := Unsigned_8 (Pub65 (SPARKNaCl.N32 (33 + I)));
                  P (64 + I)  := Unsigned_8 (Pol (SPARKNaCl.N32 (I)));
                  P (96 + I)  := Unsigned_8 (R_S (SPARKNaCl.N32 (I)));
                  P (128 + I) := Unsigned_8 (S_S (SPARKNaCl.N32 (I)));
               end loop;
            end Write_Bundle;
         begin
            if Valid (TPM_V_Ep) then
               SPARKTLSCrypto.P256.Point.P256_Mulgen_Blinded (Jac, D1, B40);
               SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
               SPARKTLSCrypto.P256.Point.P256_Encode (Pub1, Jac);

               SPARKTLSCrypto.P256.Point.P256_Mulgen_Blinded (Jac, D2, B40);
               SPARKTLSCrypto.P256.Point.P256_To_Affine (Jac);
               SPARKTLSCrypto.P256.Point.P256_Encode (Pub2, Jac);

               --  Read current PolicyPCR digest (V1)
               Msg_A := M.NULL_MESSAGE;
               Msg_A.tag := (label => TPM_P.Op_Get_Boot_Policy_Hash, length => 0, protocol => 0, ipc => <>, reserved => 0);
               Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
               if M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK and then Msg_A.words (0) = 32 then
                  for I in 0 .. 31 loop Pol_V1 (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (P (I)); end loop;
                  SPARKTLSCrypto.Hashing.SHA256.Hash (Hash_Pol, Pol_V1);
                  SPARKTLSCrypto.P256.ECDSA.Sign (Hash_Pol, D1, K1, B40, R_Sig, S_Sig, Sign_OK);

                  if Sign_OK then
                     --  (a) Forged signature MUST be refused!
                     Write_Bundle (Pub1, Pol_V1, R_Sig, S_Sig);
                     P (159) := P (159) xor 16#01#;
                     Msg_A := M.NULL_MESSAGE;
                     Msg_A.tag := (label => TPM_P.Op_Set_Boot_Policy, length => 0, protocol => 0, ipc => <>, reserved => 0);
                     Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                     Forged_Refused := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_Error
                       and then Msg_A.words (0) = TPM_P.Err_Policy_Failed;

                     --  (b) Install valid PolicyAuthorize V1 + verify Flag_Policy_Authorize
                     Write_Bundle (Pub1, Pol_V1, R_Sig, S_Sig);
                     Msg_A := M.NULL_MESSAGE;
                     Msg_A.tag := (label => TPM_P.Op_Set_Boot_Policy, length => 0, protocol => 0, ipc => <>, reserved => 0);
                     Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                     if M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK then
                        Msg_A := M.NULL_MESSAGE;
                        Msg_A.tag := (label => TPM_P.Op_Status, length => 0, protocol => 0, ipc => <>, reserved => 0);
                        Tag_A := IPC.Call (TPM_V_Ep, Msg_A, Deadline_Ms (3_000));
                        Auth_Installed := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK
                          and then (Msg_A.words (0) and TPM_P.Flag_Policy_Authorize) /= 0;
                     end if;

                     --  (c) Authority key swap (valid sig from D2) MUST be refused!
                     declare
                        R2, S2 : SPARKTLSCrypto.P256.ECDSA.ECDSA_Sig_Half := [others => 0];
                        S2_OK  : Boolean := False;
                     begin
                        SPARKTLSCrypto.P256.ECDSA.Sign (Hash_Pol, D2, K1, B40, R2, S2, S2_OK);
                        if S2_OK then
                           Write_Bundle (Pub2, Pol_V1, R2, S2);
                           Msg_A := M.NULL_MESSAGE;
                           Msg_A.tag := (label => TPM_P.Op_Set_Boot_Policy, length => 0, protocol => 0, ipc => <>, reserved => 0);
                           Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                           Swap_Refused := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_Error
                             and then Msg_A.words (0) = TPM_P.Err_Policy_Failed;
                        end if;
                     end;

                     --  (d) Seal KEK + create PolicyAuthorize NV slot 5 under V1
                     P (0 .. 31) := [for I in 0 .. 31 => Unsigned_8 (16#70# + (I mod 16))];
                     Msg_A := M.NULL_MESSAGE;
                     Msg_A.tag := (label => TPM_P.Op_Seal_Secret, length => 1, protocol => 0, ipc => <>, reserved => 0);
                     Msg_A.words := [1, 0, 0, 0];
                     Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                     if M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK
                       and then Msg_A.words (0) in 1 .. 512 and then Msg_A.words (1) in 1 .. 512
                     then
                        Priv_L := Msg_A.words (0);
                        Pub_L  := Msg_A.words (1);
                        for I in 0 .. Natural (Priv_L) - 1 loop Priv_C (I) := P (4 + I); end loop;
                        for I in 0 .. Natural (Pub_L) - 1 loop Pub_C (I) := P (4 + Natural (Priv_L) + I); end loop;
                        V1_Sealed := True;
                     end if;

                     Msg_A := M.NULL_MESSAGE;
                     Msg_A.tag := (label => TPM_P.Op_NV_Increment_Counter, length => 1, protocol => 0, ipc => <>, reserved => 0);
                     Msg_A.words := [5, 0, 0, 0];
                     Tag_A := IPC.Call (TPM_V_Ep, Msg_A, Deadline_Ms (5_000));
                     V1_NV_OK := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK and then Msg_A.words (0) = 1;

                     --  Simulate legitimate signed OS upgrade: extend PCR 4 -> sign Policy_Hash_V2 -> rotate!
                     P (0 .. 31) := [others => 16#AA#];
                     Msg_A := M.NULL_MESSAGE;
                     Msg_A.tag := (label => TPM_P.Op_Extend_PCR, length => 1, protocol => 0, ipc => <>, reserved => 0);
                     Msg_A.words := [4, 0, 0, 0];
                     Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));

                     Msg_A := M.NULL_MESSAGE;
                     Msg_A.tag := (label => TPM_P.Op_Get_Boot_Policy_Hash, length => 0, protocol => 0, ipc => <>, reserved => 0);
                     Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                     if M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK and then Msg_A.words (0) = 32 then
                        for I in 0 .. 31 loop Pol_V2 (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (P (I)); end loop;
                        SPARKTLSCrypto.Hashing.SHA256.Hash (Hash_Pol, Pol_V2);
                        SPARKTLSCrypto.P256.ECDSA.Sign (Hash_Pol, D1, K2, B40, R_Sig, S_Sig, Sign_OK);
                        if Sign_OK and then Pol_V2 /= Pol_V1 then
                           Write_Bundle (Pub1, Pol_V2, R_Sig, S_Sig);
                           Msg_A := M.NULL_MESSAGE;
                           Msg_A.tag := (label => TPM_P.Op_Set_Boot_Policy, length => 0, protocol => 0, ipc => <>, reserved => 0);
                           Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                           Upgrade_Rotated := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK;
                        end if;
                     end if;

                     --  BOTH V1-sealed KEK Unseal AND NV slot 5 Increment MUST SUCCEED after signed upgrade!
                     if V1_Sealed and then Upgrade_Rotated then
                        for I in 0 .. Natural (Priv_L) - 1 loop P (I) := Priv_C (I); end loop;
                        for I in 0 .. Natural (Pub_L) - 1 loop P (Natural (Priv_L) + I) := Pub_C (I); end loop;
                        Msg_A := M.NULL_MESSAGE;
                        Msg_A.tag := (label => TPM_P.Op_Unseal_Secret, length => 2, protocol => 0, ipc => <>, reserved => 0);
                        Msg_A.words := [Priv_L, Pub_L, 0, 0];
                        Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                        V2_Unseal_OK := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK
                          and then Msg_A.words (0) = 32 and then P (0) = 16#70#;

                        Msg_A := M.NULL_MESSAGE;
                        Msg_A.tag := (label => TPM_P.Op_NV_Increment_Counter, length => 1, protocol => 0, ipc => <>, reserved => 0);
                        Msg_A.words := [5, 0, 0, 0];
                        Tag_A := IPC.Call (TPM_V_Ep, Msg_A, Deadline_Ms (5_000));
                        V2_NV_OK := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_OK and then Msg_A.words (0) = 2;

                        --  (e) Unsigned Evil-Maid PCR-4 extend (no rotation!) -> BOTH MUST FAIL!
                        P (0 .. 31) := [others => 16#BB#];
                        Msg_A := M.NULL_MESSAGE;
                        Msg_A.tag := (label => TPM_P.Op_Extend_PCR, length => 1, protocol => 0, ipc => <>, reserved => 0);
                        Msg_A.words := [4, 0, 0, 0];
                        Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));

                        for I in 0 .. Natural (Priv_L) - 1 loop P (I) := Priv_C (I); end loop;
                        for I in 0 .. Natural (Pub_L) - 1 loop P (Natural (Priv_L) + I) := Pub_C (I); end loop;
                        Msg_A := M.NULL_MESSAGE;
                        Msg_A.tag := (label => TPM_P.Op_Unseal_Secret, length => 2, protocol => 0, ipc => <>, reserved => 0);
                        Msg_A.words := [Priv_L, Pub_L, 0, 0];
                        Tag_A := CuBit.Memory_Loans.Call_Lending (TPM_V_Ep, Msg_A, IO_Buf, Writable => True, Deadline => Deadline_Ms (5_000));
                        Evil_Unseal_Refused := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_Error
                          and then Msg_A.words (0) = TPM_P.Err_Policy_Failed;

                        Msg_A := M.NULL_MESSAGE;
                        Msg_A.tag := (label => TPM_P.Op_NV_Increment_Counter, length => 1, protocol => 0, ipc => <>, reserved => 0);
                        Msg_A.words := [5, 0, 0, 0];
                        Tag_A := IPC.Call (TPM_V_Ep, Msg_A, Deadline_Ms (5_000));
                        Evil_NV_Refused := M.Ending_Of (Tag_A) = M.Call_Answered and then Tag_A.label = TPM_P.Reply_Error
                          and then Msg_A.words (0) = TPM_P.Err_Policy_Failed;
                     end if;
                  end if;
               end if;
            end if;
            Check (Forged_Refused and then Auth_Installed and then Swap_Refused
                   and then V1_Sealed and then V1_NV_OK and then Upgrade_Rotated
                   and then V2_Unseal_OK and then V2_NV_OK
                   and then Evil_Unseal_Refused and then Evil_NV_Refused,
                   "SEC-029.6 Wave 2: Signed PolicyAuthorize survives PCR-4 OS upgrade & REFUSES forged/swapped/unsigned Evil-Maid");
         end;

         --  10j. Wave 1: Kernel IOMMU status propagated cleanly through System_Facts -> secrets.svc
         declare
            Sys_IOMMU : constant Boolean := CuBit.System_Facts.IOMMU_Active;
            Msg_I     : M.Message := M.NULL_MESSAGE;
            Tag_I     : M.MessageTag;
            Info_OK   : Boolean := False;
         begin
            Msg_I.tag := (label => SP.Vault_Info_Operation, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Msg_I.words (0) := SP.Tier_Vault;
            Tag_I := IPC.Call (Secrets_Admin_Ep, Msg_I, Deadline_Ms (3_000));
            Info_OK := M.Ending_Of (Tag_I) = M.Call_Answered and then Tag_I.label = SP.Reply_OK
              and then (((Msg_I.words (0) and SP.Info_Flag_IOMMU_Active) /= 0) = Sys_IOMMU);
            Check (Info_OK, "SEC-029.6 Wave 1: secrets.svc Info_Flag_IOMMU_Active matches kernel System_Facts.IOMMU_Active");
         end;

         --  10k. SEC-029.7: Self-impersonation (Login Helper passes Owner_PID = itself) REFUSED!
         declare
            Self_Hlp : constant Worker_Info := Spawn_Worker
              ("self-impersonate-hlp", Work_Dom.Domain,
               Pkg_ID            => "com.cubit-os.login-helper.mail",
               Sec_Rights        => 0,
               Sec_Pattern       => "",
               Sec_Tag           => LHP.Secrets_Login_Helper_Tag,
               Helper_Proto_Mask => LHP.Proto_Bit_IMAP_Login);
            Bad_Lbl, Bad_W0 : Unsigned_64 := 0;
            Dummy_S : String (1 .. 64);
            Dummy_L : Natural := 0;
         begin
            if Self_Hlp.OK then
               W_Sec_Login_Fetch
                 (Self_Hlp, Self_Hlp.PID, "mail/imap", "mail.example.com", 993,
                  LHP.IMAP_Login, Login_Loan_Attestation.Zero_Key, 99,
                  Bad_Lbl, Bad_W0, Dummy_S, Dummy_L);
            end if;
            Check (Self_Hlp.OK
                   and then Bad_Lbl = Unsigned_64 (SP.Reply_Error)
                   and then Bad_W0 = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Malformed_Request)),
                   "SEC-029.7: Login Helper self-impersonation (Owner_PID = Helper_PID) REFUSED");
         end;
      end;
   end if;

   if Passed then
      Say ("done PASS");
   else
      Say ("done FAIL");
   end if;
   Idle;
end Main;
