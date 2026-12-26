with ACPI_CMOS_Handover_Protocol;
with Bootstrap_ABI;
with ACPI_CMOS_Manifest_Windows;
with CCL.Resource_Sections;
with CCL.Setting_Codecs.ACPI_Firmware_Profile;
------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Process Manager Service
--
--  Handles OP_LAUNCH requests from userspace clients. Reads an ELF binary
--  from the filesystem service and calls SPAWN to load it into a
--  new process.
--
--  Capabilities (CAP-002): the handles devmgr placed before procmgr ran
--  (CuBit.Handles.Boot_Roots.Process_Manager), the per-child handles SPAWN
--  gives it, and the endpoints of the services it started. Each child gets
--  its startup table, built from its manifest (CuBit.Startup_Builder), in
--  its launch block before it first runs.
------------------------------------------------------------------------------
with CuBit.Waits;
with CuBit.Secure_Zero;
with CuBit.Filesystems.Access_Control;
with CuBit.Memory_Loans;
with CuBit.Introduction_Ledgers;
with CuBit.Late_Introduction;
with Deferred_Warnings;
with Driver_Log_Issuances;
with CuBit.Console_Route;
with Source_Notices;
with CuBit.Log_Sources;
with Ada.Unchecked_Deallocation;
with Config_Worker_Startup;
with Interfaces; use Interfaces;
with CCL.Configurations;
with GPU_Rendering_Settings;
with Plan_Restarts;
with Service_Switches;
with Manifest_Fingerprints;
with Boot_Generations;
with System_Snapshots.Reading;
with Storehouse.Hashing;
with CuBit.Signed_Admission;
with CuBit.Signed_Admission.Certificates;
with CuBit.Signed_Admission.Decisions;
with CuBit.Signed_Admission.Envelopes;
with CuBit.Signed_Admission.Trust_Lists;
with CuBit.Service_Replacement;
with Service_Handoff_ABI;
with FS_Handoff_ABI;
with Desktop_Handoff_ABI;
with Secrets_Handoff_ABI;
with Net_Handoff_ABI;
with Root_Handoff_ABI;
with Memory_Object_ABI;
with SPARKNaCl;
with SPARKTLSCrypto.Hashing.SHA384;
with CuBit.Owned_Reservations;
with CCL.Declarations;
with System; use System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Control;
with CuBit.Handles.Notifications;
with CuBit.Handles.Boot_Roots;
with CuBit.Handles.Kernel_Upgrades;
with CuBit.System_Facts;
with Kernel_Upgrade_ABI;
with CuBit.Handles.Lines;
with CuBit.ACPI_SCI_Route;
with Interrupt_Line_ABI;
with CuBit.Startup_Tables;
with CuBit.Startup_Builder;
with CuBit.Launch_Envelopes;
with CuBit.Service_Exchange;
with CuBit.Process_IDs.Text;
with CuBit.Installer_Protocol;
with CuBit.TLS_Protocol;
with CuBit.Llm_Protocol;
with CuBit.Secrets_Protocol;
with CuBit.Login_Helper_Protocol;
with CuBit.TPM_Protocol;
with CuBit.Snapshot_Protocol;
with CuBit.File_Picker_Protocol;
with CuBit.TLS_Scopes;
with CuBit.Authority_Policy;
with CuBit.Log_Protocol;
with CuBit.Metric_Protocol;
with CuBit.Authority; use CuBit.Authority;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Test_Consoles;
with CuBit.Process_Observer;
with CuBit.App_Names;
with CuBit.Boot_Milestone_Codes;
with CuBit.Boot_Milestones;
with CuBit.Launch_Arguments;
with CuBit.Launch_Failure_Text;
with CuBit.Launch_Grants;
with CuBit.Program_Descriptions;
with CuBit.Outlet_Rings;
with CuBit.Parameter_Sections;
with CuBit.Parameter_Signatures;
with CuBit.Result_Signatures;
with CuBit.Process_Result_Buffers;
with CCL.Typed_Values;
with CuBit.Stream_Regions;
with CuBit.Stream_Rings;
with CuBit.Child_Exits;
with CuBit.Startup_Check;
with CuBit.Control_Events;
with CuBit.Launch_Authority;
with CuBit.Failures;
with CuBit.Filesystems;
with Windowed_Reads;
with CuBit.File_Access;
with CuBit.Network_Authority;
with CuBit.Net_Address;
with CuBit.Network_Sections;
with CuBit.Render_Authority;
with CuBit.Firmware_Snapshot_Authority;
with CuBit.Publication_Grants;
with CuBit.Service_Publication_Catalog;
with Publication_Offers;
with CuBit.Self_Offers;
with CuBit.Launcher_Endpoints;
with CuBit.Platform_Power_Authority;
with CuBit.Trace_Authority;
with CuBit.Test_Console_Authority;
with CuBit.VM_Create_Authority;
with System_Publications;
with CuBit.Firmware_Snapshot;
with CuBit.ACPI_Hardware_Authority;
with CuBit.ACPI_Fixed_Windows;
with CuBit.ACPI_IO_Regions;
with CuBit.ACPI_Window_Exchange;
with CuBit.Firmware_Data_Exchange;
with Platform_Pool_ABI;
with ACPI_PCI_Window_Exchange;
with ACPI_PCI_Window_Approval;
with CuBit.Render_Startup;
with CuBit.Launch_Policy; use CuBit.Launch_Policy;
with CuBit.Capability_Grants;
with CuBit.Identity_Tables;
with CuBit.Process_List;
with Intel_Render_Launch_Client;
with CuBit.Channel_Contracts;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Input;
with CuBit.Input_Rings;
with CuBit.Refusal_Notes;
with CuBit.Startup_Wait_Test;
with CuBit.Net_Manager_Control;
with CuBit.Child_Specs;
with Class_Launch_Checks;
with CuBit.Interface_Declarations;
with CuBit.Interface_Activation;
with CuBit.Directory_Pages;
with Interface_Catalog;
with Activation_Table;
with Launch_Attenuation;
with Session_Launch;
with Handle_Admission;
with CCL.Service_Roles;
with CCL.Setting_Codecs.System_Policy;
with CCL.Setting_Codecs.Trust_Policy;
with CCL.Setting_Codecs.Trust_Zone;
with CuBit.Canonical_Readers;
with Zone_Config;
with CuBit.Launch_Handles;
with CuBit.Handles.Debug;
with Debug_ABI;
with Child_Parameters;
with Supervision_Edges;
with Shutdown_Sequences;
with CuBit.System_Stops;
with CuBit.Graphics_Report;
with CuBit.Graphics_Report.Posting;
with CuBit.Debug_Protocol;
with CCL.Device_Sections;
with CuBit.Monotonic;
with CuBit.Handles.Domains;
with CuBit.Domain_Control_IPC;
with Domain_ABI;
with Domain_Identities;
with Domain_Control_ABI;
with Domain_Policy;
with Domain_Registry;
with CuBit.Process_Events;
with CuBit.Readiness;
with CuBit.Foundation;
with CuBit.Foundation.Authority_Policy;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;

procedure main is
   package F   renames CuBit.Foundation;
   package FAP renames CuBit.Foundation.Authority_Policy;
   package FRT renames CuBit.Foundation.Runtime;
   use type F.Role_ID;
   function Image (Process : Process_ID) return String
     renames CuBit.Process_IDs.Text.Image;
   --  Refused mints reach logstore once it runs (the kernel's own
   --  "kernel: device-memory denied" record says why).
   --  logstore's endpoint, once it runs (defined with the process records).
   function Logstore_Collector return CuBit.Handles.Endpoint;
   --  Who each process procmgr starts is, for logstore (LOG-003): its
   --  records keep their name after it exits.
   package Sources is new Source_Notices
     (Issuance => CuBit.Log_Sources.Process_Manager_Issuance, Collector => Logstore_Collector);
   package Warnings is new Deferred_Warnings
     (Issuance => Driver_Log_Issuances.Fixed (Driver_Log_Issuances.Process_Manager),
      Collector => Logstore_Collector, Before_Bind => Sources.Pump);
   --  The same notices for metrics.svc (MET-002): a series is labelled with
   --  its program's identity and name, which only its launcher can say.
   function Metrics_Collector return CuBit.Handles.Endpoint;
   package Metric_Sources is new Source_Notices
     (Issuance => CuBit.Log_Sources.Process_Manager_Issuance, Collector => Metrics_Collector);
   use ASCII;
   --  Never reuse issuance identities within this bootstrap issuer lifetime.
   --  Independent procmgr restart requires an epoch protocol, not yet supported.
   Next_Log_Issuance : Unsigned_32 := 1;
   --  metrics.svc's package identity (MET-002): it alone registers the role.
   Metrics_Identity : constant String := "com.cubit.metrics";
   --  Same rule for metrics.svc publisher/observer tags; zero = exhausted.
   Next_Metric_Issuance : Unsigned_32 := 1;
   package GPU_Grants renames CuBit.Capability_Grants;
   package H renames CuBit.Handles;
   use all type H.Endpoint, H.Process, H.Device_Memory, H.Notification, H.Firmware_Snapshot,
                H.Platform_Power, H.Trace, H.Test_Console, H.VM_Create, H.Kernel_Upgrade,
                H.Rights, H.Derivation;
   package HIPC renames CuBit.Handles.IPC;
   package HC renames CuBit.Handles.Control;
   package ST renames CuBit.Startup_Tables;

   --  What devmgr placed in procmgr's table before it ran.
   PH : constant CuBit.Handles.Boot_Roots.Launcher_Handles :=
     CuBit.Handles.Boot_Roots.Process_Manager;

   function Render_Broker return CuBit.Handles.Endpoint is (PH.Device_Manager);
   package Render_Launch is new Intel_Render_Launch_Client
     (Render_Broker, 16#4750_2000#, 16#4750_2FFF#);
   Render_Launcher : Render_Launch.Launcher;

   --  GPU-014: the path a program that asked for a render session takes,
   --  posted to devmgr's renderer report: Hardware when its session was
   --  admitted; else Software, Policy (Render_GPU_Off) when its plan or
   --  desktop.render.gpu said no, or Admission_Refused with the broker's
   --  outcome (a retry in software keeps the withdrawn attempt's outcome).
   Withdrawn_Render_Outcome : Render_Launch.Phase := Render_Launch.Absent;
   procedure Report_Render_Path
     (Pid : Process_ID; Name : String; Admitted, Approved, Retried : Boolean;
      Outcome : Render_Launch.Phase)
   is
      package GR renames CuBit.Graphics_Report;
      Seen : constant Render_Launch.Phase := (if Retried then Withdrawn_Render_Outcome else Outcome);
      Item : GR.Report_Entry :=
        (Kind => GR.Program, Id => GR.Subject_Id (CuBit.Process_IDs.To_Word (Pid) and GR.Maximum_Word), Subject => GR.To_Name (Name),
         Path => GR.Hardware, Why => GR.None, Detail => 0, Device => GR.To_Name ("gpu"),
         Since => GR.Milliseconds'Min (CuBit.Monotonic.Milliseconds, GR.Maximum_Milliseconds),
         Stale => False);
      Delivered : Boolean;
   begin
      if not Admitted then
         Item.Device := GR.To_Name ("cpu");
         if not Approved then
            Item := (Item with delta Path => GR.Software, Why => GR.Policy,
                                     Detail => GR.Policy_Setting'Pos (GR.Render_GPU_Off));
         else
            Item := (Item with delta Path => GR.Software, Why => GR.Admission_Refused,
                       Detail => (case Seen is
                                    when Render_Launch.Rejected | Render_Launch.Absent =>
                                      GR.Admission_Outcome'Pos (GR.Rejected),
                                    when Render_Launch.Pending => GR.Admission_Outcome'Pos (GR.Unanswered),
                                    when Render_Launch.Admitted | Render_Launch.Uncertain =>
                                      GR.Admission_Outcome'Pos (GR.Uncertain)));
         end if;
      end if;
      CuBit.Graphics_Report.Posting.Post (PH.Device_Manager, Item, Delivered);
      if not Delivered then
         debugPrint ("procmgr: renderer report post for " & Name & " not delivered" & ASCII.LF);
      end if;
   end Report_Render_Path;
   type Render_Request is record
      Requested, Valid : Boolean := False;
      Demand : CuBit.Render_Startup.Requirement := CuBit.Render_Startup.Required;
   end record;

   --  Rights of the copies procmgr keeps or hands on (CuBit.Handles has
   --  Read_Only, Write_Only, Read_Write).
   Read_Write_Grant : constant H.Rights :=
     (Read => True, Write => True, Grant => True, others => False);

   --  A manifest's rights byte (CCL.Manifests Rights_Kind: 1 read, 2 write,
   --  3 both) as the rights of the copy.
   function Manifest_Rights (Mask : Unsigned_64) return H.Rights is
     ((Read => (Mask and 1) /= 0, Write => (Mask and 2) /= 0, others => False));

   --  IPC label constants
   OP_LAUNCH  : constant Unsigned_32 := CuBit.Launch_Arguments.Launch_Operation;
   REPLY_OK     : constant Unsigned_32 := 16#F000#;
   REPLY_ERR    : constant Unsigned_32 := 16#F001#;
   OP_CONFIG_SET_ACL : constant Unsigned_32 := 16#0080#;

   --  ELF buffer — reserved once as an owned region and committed as needed.
   INITIAL_BUF_PAGES : constant := 16;  --  64 KB starting size
   MAX_ELF_BUF_PAGES : constant := 65_536;  --  256 MiB virtual reservation
   PAGE_SIZE         : constant := 4096;
   bufPages    : Natural := INITIAL_BUF_PAGES;
   bufCapacity : Natural := INITIAL_BUF_PAGES * PAGE_SIZE;

   Config_Storage_Selected : Boolean := False;

   --  Bounded launch-authority provenance ledger.  This records why procmgr
   --  attempted or installed authority; live authority remains authoritative
   --  in the kernel capability table.
   MAX_AUTHORITY_RECORDS : constant := 512;

   type Authority_Record is record
      valid       : Boolean := False;
      authorityId : Unsigned_32 := 0;
      pid         : Process_ID := No_Process;
      --  The startup entry (CuBit.Startup_Tables) it explains; 0 for
      --  authority outside the table (quota, kernel self entries).
      entryIndex  : Unsigned_8 := 0;
      source      : Unsigned_8 := 0;
      reason      : Unsigned_8 := 0;
      capType     : Unsigned_8 := 0;
      requested   : Boolean := False;
      granted     : Boolean := False;
      rights      : Unsigned_8 := 0;
      objectRef   : Unsigned_64 := 0;
      objectParam : Unsigned_64 := 0;
   end record;

   type Authority_Record_Array is
      array (Natural range 0 .. MAX_AUTHORITY_RECORDS - 1) of Authority_Record;
   authorityRecords : Authority_Record_Array;
   nextAuthorityRecord : Natural := 0;
   nextAuthorityId : Unsigned_32 := 1;

   --  Service routing identifiers
   SERVICE_FS     : constant Unsigned_8 := 0;
   --  One filesystem scope in an OP_SET_ACL batch (CuBit.File_Access): the
   --  rights, the prefix length (u16), reserved bytes, then the prefix.
   FS_ENTRY_BYTES : constant := CuBit.File_Access.Wire_Entry_Bytes;
   FS_PREFIX_AT   : constant := CuBit.File_Access.Wire_Header_Bytes;
   SERVICE_CONFIG : constant Unsigned_8 := 1;
   SERVICE_TLS    : constant Unsigned_8 := 2;
   --  A metrics read scope (MET-002): a series-name prefix procmgr installs
   --  in metrics.svc (CuBit.Metric_Protocol.Set_Scopes), as TLS scopes in
   --  tls.svc.
   SERVICE_METRICS : constant Unsigned_8 := CuBit.Launch_Authority.Metrics_Service;
   --  A secrets scope (SEC-029.1): secret-name pattern & rights installed in
   --  secrets.svc (CuBit.Secrets_Protocol.Set_Process_Identity_Operation).
   SERVICE_SECRETS : constant Unsigned_8 := CuBit.Launch_Authority.Secrets_Service;

   --  The launch buffer. Its first INITIAL_BUF_PAGES are the exchange pages
   --  lent for as long as procmgr runs (paths and delegated scopes to the
   --  filesystem, keys and values to config, scope lists to tls.svc and
   --  metrics.svc), so those peers can write them at any time. Files
   --  procmgr reads (ELF images, init.ccl, generations) go after them, at
   --  imageBuf, through windows lent to the filesystem only while it reads
   --  and retired before procmgr looks at a byte (SEC-025: no peer can
   --  change an image between procmgr's checks, its fingerprint and the
   --  kernel's load).
   elfBuf : System.Address := System.Null_Address;
   EXCHANGE_BYTES : constant := INITIAL_BUF_PAGES * PAGE_SIZE;
   function imageBuf return System.Address is (elfBuf + Storage_Offset (EXCHANGE_BYTES));

   --  CAP_MEMORY exchange and read-window buffers for the filesystem server.
   --  4 MiB read window (1024 pages, with 1 MiB fallback on tight RAM) cuts
   --  IPC round-trips and peer-revocation shootdowns 4x on large ELFs.
   FS_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   FS_Window_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   FS_Window_Ready : Boolean := False;
   FS_Window_Bytes : Positive := 1024 * 1024;

   --  Identity of the executable image currently sitting in imageBuf,
   --  validated on every OP_OPEN by (objectTag, size, contentStamp) from
   --  filesystem.svc (zero extra RAM, zero-copy fast path on consecutive
   --  spawns or deferred retries of the same binary, e.g. WebContent).
   ImageBuf_Valid     : Boolean := False;
   ImageBuf_ObjectTag : Unsigned_64 := 0;
   ImageBuf_Size      : Unsigned_64 := 0;
   ImageBuf_Stamp     : Unsigned_64 := 0;

   --  Shared memory buffer for config service policy and setting queries.
   Config_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Config_Buf_Ready : Boolean := False;

   --  procmgr's own policy endpoint to tls.svc (a copy badged Policy_Tag)
   --  and a shared memory buffer for scope lists, made once tls.svc has registered.
   TLS_Policy : CuBit.Handles.Endpoint := H.No_Endpoint;
   TLS_Policy_PID : Process_ID := No_Process;
   TLS_Scope_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   TLS_Policy_Ready : Boolean := False;
   --  The same for metrics.svc's read scopes (MET-002).
   Metrics_Policy : CuBit.Handles.Endpoint := H.No_Endpoint;
   Metrics_Policy_PID : Process_ID := No_Process;
   Metrics_Scope_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Metrics_Policy_Ready : Boolean := False;
   --  The same for secrets.svc's package-identity & Scope.Secrets policy (SEC-029.1).
   Secrets_Policy : CuBit.Handles.Endpoint := H.No_Endpoint;
   Secrets_Policy_PID : Process_ID := No_Process;
   Secrets_Scope_Buf : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Secrets_Policy_Ready : Boolean := False;

   --  OP_LAUNCH: the validated launch block of the request being served
   --  (procmgr's own copy, never the requester's grant), installed into
   --  each child Spawn_Attempt creates for it. Zero bytes: no block.
   launchBlock : CuBit.Launch_Arguments.Block
     (1 .. CuBit.Launch_Arguments.Maximum_Block_Bytes) := [others => 0];
   pendingArgumentBytes : CuBit.Launch_Arguments.Block_Length := 0;
   --  The startup plan's (arguments ...) for the program being started
   --  (docs/ccl-launch-parameters.md), as written; empty for every other
   --  launch (OP_LAUNCH), which cannot give typed parameters.
   pendingParameters : CCL.Configurations.Value_Text;
   --  U-01: When launching a boot-pinned or live-switched service program,
   --  Spawn_Attempt verifies the exact SHA-256 digest of the final imageBuf
   --  bytes read from disk (closing manifest-fingerprint / pin-hash TOCTOU).
   hasPendingExpectedDigest : Boolean := False;
   pendingExpectedDigest    : Storehouse.Digest := [others => 0];
   package CMOS_Wire renames ACPI_CMOS_Handover_Protocol;
   package CMOS_Windows renames ACPI_CMOS_Manifest_Windows;
   use type CMOS_Windows.Selection_Status, CMOS_Windows.Window_Kind;
   package CMOS_Profile_Codec renames CCL.Setting_Codecs.ACPI_Firmware_Profile;
   CMOS_Boot_Ports : H.IO_Ports := H.No_IO_Ports;
   CMOS_Boot_Receipt : CMOS_Wire.Receipt;
   CMOS_Boot_Valid : Boolean := False;
   CMOS_Recipient : Process_ID := No_Process;

   --  The block a child is given: that payload, then its startup table
   --  (CuBit.Launch_Envelopes).
   launchEnvelope : CuBit.Launch_Envelopes.Block
     (1 .. CuBit.Launch_Envelopes.Maximum_Block_Bytes) := [others => 0];
   --  The places the launcher delegates to the child being started
   --  (CuBit.Launch_Grants), validated; none when pendingGrantBytes is 0.
   pendingGrants : CuBit.Launch_Grants.Bytes (1 .. CuBit.Launch_Grants.Maximum_Bytes) :=
     [others => 0];
   pendingGrantBytes : CuBit.Launch_Grants.Byte_Count := 0;
   --  The rings the launcher lends the child for its output ports
   --  (CuBit.Outlet_Rings, carried as CAP_MEMORY handles in OP_LAUNCH),
   --  validated; none when pendingRings.Count is 0.
   package MO renames CuBit.Handles.Memory_Objects;
   type Pending_Ring_Mem_Array is array (1 .. 3) of MO.Memory;
   pendingRings : CuBit.Outlet_Rings.Table;
   pendingRingMems : Pending_Ring_Mem_Array := [others => MO.No_Memory];
   pendingRingMemCount : Natural range 0 .. 3 := 0;

   procedure closePendingRingMems is
      Ignore : Boolean;
   begin
      for K in 1 .. pendingRingMemCount loop
         if MO.Valid (pendingRingMems (K)) then
            Ignore := MO.Close (pendingRingMems (K));
            pendingRingMems (K) := MO.No_Memory;
         end if;
      end loop;
      pendingRingMemCount := 0;
   end closePendingRingMems;

   --  Launch authority (CuBit.Launch_Authority), per process: the programs it
   --  may start (its .cubit.launch table; none without one) and what it was
   --  granted, so a child it starts can be held to a subset of that.
   package LAuth renames CuBit.Launch_Authority;
   package LAtt renames Launch_Attenuation;
   type Held_Scope is record
      Service, Rights, Proto_Mask : Unsigned_8 := 0;
      Length : Natural range 0 .. LAuth.Maximum_Prefix_Bytes := 0;
      Prefix : String (1 .. LAuth.Maximum_Prefix_Bytes) := [others => ' '];
      --  Delegated by its launcher (CuBit.Launch_Grants), not its manifest.
      Delegated : Boolean := False;
   end record;
   type Held_Scope_Array is array (Positive range <>) of Held_Scope;
   type Held_Scope_Array_Access is access Held_Scope_Array;
   procedure Free_Held_Scopes is new Ada.Unchecked_Deallocation
     (Held_Scope_Array, Held_Scope_Array_Access);
   --  Service roles below this are tracked as held; others never pass on.
   TRACKED_SERVICE_ROLES : constant := Domain_Policy.Max_Service_Roles;
   --  Per role, the rights of each endpoint held (Launch_Attenuation).
   type Role_Holdings is array (0 .. TRACKED_SERVICE_ROLES - 1) of LAtt.Held_Masks;
   --  The network scopes a process was granted, which a child it launches
   --  may be given within (at most this many are tracked; more never pass on).
   MAXIMUM_HELD_NETWORK : constant := 4;
   type Held_Network_Array is array (1 .. MAXIMUM_HELD_NETWORK) of CuBit.Network_Authority.Scope;
   --  netstack's tag for each: a child's scope is installed within it
   --  (Network_Grants.Install_Within), so a chain reserves only once.
   type Held_Network_Tags is array (1 .. MAXIMUM_HELD_NETWORK) of Unsigned_64;
   type Launch_Table_Access is access LAuth.Table_Bytes;
   procedure Free_Launch_Table is new Ada.Unchecked_Deallocation
     (LAuth.Table_Bytes, Launch_Table_Access);
   type Launch_State is record
      Table        : Launch_Table_Access := null;
      Services     : Role_Holdings := [others => LAtt.None_Held];
      --  Render approved for it, for its declared render request: a child
      --  it launches may then ask devmgr for a render session too.
      Render_Approved : Boolean := False;
      Network       : Held_Network_Array := [others => CuBit.Network_Authority.Denied_Scope];
      Network_Tags  : Held_Network_Tags := [others => 0];
      Network_Count : Natural range 0 .. MAXIMUM_HELD_NETWORK := 0;
      Scope_Count  : Natural := 0;
      Scopes       : Held_Scope_Array_Access := null;
      --  It holds an offerable self endpoint (CuBit.Self_Offers): a child
      --  it launches may declare one too.
      Offerable_Self : Boolean := False;
      --  SNAP-001.6: local interactive tools (ccl-console, snapshots.svc) are
      --  admitted for SIGN-001-verified staged launches/switches without the
      --  legacy remote "Allow app replacement" switch.
      Signed_Staged_Without_Switch : Boolean := False;
   end record;
   --  Keyed by process identity (KERN-003): one entry per process seen.
   Empty_Launch_State : constant Launch_State := (others => <>);
   package Launches is new CuBit.Identity_Tables
     (Element => Launch_State, Empty => Empty_Launch_State, Capacity_Bits => 9);
   --  pid's launch state, added if new; 0 if the table is full.
   function launchIndex (pid : Process_ID) return Launches.Index renames Launches.Ensure;
   --  The OP_LAUNCH requester whose authority bounds the child being
   --  spawned (0: none), and whether the child asked for more.
   attenuateFor : Process_ID := No_Process;
   --  The launch being served is a Launch-into-S (OP_LAUNCH through a
   --  Launch badge, Session_Launch): the child gets its approval within the
   --  user session's envelope, not its requester's authority (attenuateFor
   --  is then the requester, for what it introduces).
   launchSession : Boolean := False;

   --  The image's debugging gate (CCL.Interfaces.System_Policy): the
   --  startup plan's (policy ...), read once at boot (processInitCCL) and
   --  fixed for the boot. A plan without one is a development plan.
   Debugging_Gate : Handle_Admission.Debugging_Gate := Handle_Admission.Development;
   --  The first required request the envelope withheld, for the
   --  Request_Withheld refusal (CuBit.Launch_Arguments.Encode_Label).
   withheldLabel : CuBit.Launch_Arguments.Label_Text := [others => ' '];
   withheldLength : CuBit.Launch_Arguments.Label_Length := 0;
   attenuationRefused : Boolean := False;
   --  The launched child could not read the working directory its launch
   --  block names; refused like an attenuation failure.
   directoryRefused : Boolean := False;
   --  Start_Child (SUP-001, CuBit.Child_Specs) of a device-class spec: the
   --  class (an ACPI ID) the program's manifest must drive, checked once
   --  its ELF is read (Spawn_Attempt); empty for every other launch. A
   --  program that does not declare it is refused (classRefused).
   pendingClass : String (1 .. CuBit.Child_Specs.Maximum_Class_Bytes) := [others => ' '];
   pendingClassLength : Natural range 0 .. CuBit.Child_Specs.Maximum_Class_Bytes := 0;
   classRefused : Boolean := False;
   --  The device manager's badges for the child's startup labels (an I2C
   --  target, a GPIO input): the provider's endpoint for that service
   --  request is badged with it (Mint_Service). None for any other launch.
   pendingBindings : CuBit.Child_Specs.Binding_Array := [others => (others => <>)];
   pendingBindingCount : CuBit.Child_Specs.Binding_Count := 0;
   --  A device-class Start_Child's launch value (the plan's
   --  Device_Class_Launch) and the supervisor's facts, type-checked once the
   --  child's signature is read (Spawn_Attempt, Class_Launch_Checks); a
   --  refusal there is reported by classLaunchRefusal (Merged: none).
   pendingClassLaunch : CCL.Configurations.Value_Text;
   pendingFacts : CuBit.Child_Specs.Fact_Array := [others => (others => <>)];
   pendingFactCount : CuBit.Child_Specs.Fact_Count := 0;
   classLaunchRefusal : Class_Launch_Checks.Outcome := Class_Launch_Checks.Merged;
   classLaunchMessage : String (1 .. Class_Launch_Checks.Maximum_Message) := [others => ' '];
   classLaunchMessageLength : Natural range 0 .. Class_Launch_Checks.Maximum_Message := 0;
   --  A Start_Child spec with Start Held: the child is spawned and given
   --  everything but not resumed; its supervisor releases it.
   pendingHold : Boolean := False;

   --  Append one held scope to a Launch_State, growing its backing array on demand.
   procedure Add_Held_Scope (Held : in out Launch_State; Item : Held_Scope) is
      Next_Cap : Positive;
      Grown    : Held_Scope_Array_Access;
   begin
      if Held.Scopes = null then
         Held.Scopes := new Held_Scope_Array (1 .. 8);
      elsif Held.Scope_Count >= Held.Scopes'Last then
         Next_Cap := Held.Scopes'Length * 2;
         Grown := new Held_Scope_Array (1 .. Next_Cap);
         Grown (1 .. Held.Scope_Count) := Held.Scopes (1 .. Held.Scope_Count);
         Free_Held_Scopes (Held.Scopes);
         Held.Scopes := Grown;
      end if;
      Held.Scope_Count := Held.Scope_Count + 1;
      Held.Scopes (Held.Scope_Count) := Item;
   end Add_Held_Scope;

   --  pid starts afresh: no launch table, services or scopes yet.
   procedure resetLaunchState (pid : Process_ID) is
      I : constant Launches.Index := Launches.Find (pid);
   begin
      if I /= 0 then
         Free_Launch_Table (Launches.Values (I).Table);
         Launches.Values (I).Services := [others => LAtt.None_Held];
         Launches.Values (I).Render_Approved := False;
         Launches.Values (I).Network_Count := 0;
         Free_Held_Scopes (Launches.Values (I).Scopes);
         Launches.Values (I).Scope_Count := 0;
         Launches.Values (I).Signed_Staged_Without_Switch := False;
      end if;
   end resetLaunchState;

   --  pid has ended and its rings are returned: drop its entry.
   procedure forgetLaunchState (pid : Process_ID) is
      I : constant Launches.Index := Launches.Find (pid);
   begin
      if I /= 0 then
         Free_Launch_Table (Launches.Values (I).Table);
         Free_Held_Scopes (Launches.Values (I).Scopes);
         Launches.Values (I).Scope_Count := 0;
      end if;
      Launches.Remove (pid);
   end forgetLaunchState;

   ---------------------------------------------------------------------------
   --  printDec - print a small unsigned number in decimal
   ---------------------------------------------------------------------------
   procedure printDec (val : Unsigned_64) is
      buf : String (1 .. 20);
      pos : Natural := buf'Last;
      v   : Unsigned_64 := val;
   begin
      if v = 0 then
         debugPrint ("0");
         return;
      end if;
      while v > 0 loop
         buf (pos) := Character'Val (Character'Pos ('0') +
                                      Natural (v mod 10));
         v := v / 10;
         pos := pos - 1;
      end loop;
      debugPrint (buf (pos + 1 .. buf'Last));
   end printDec;

   procedure printDec (val : Unsigned_32) is
   begin
      printDec (Unsigned_64 (val));
   end printDec;

   ---------------------------------------------------------------------------
   --  sendReply - send a reply message to a waiting sender
   ---------------------------------------------------------------------------
   procedure sendReply
     (dest  : Process_ID;
      label : Unsigned_32;
      word0 : Unsigned_64)
   is
      replyMsg : Message := NULL_MESSAGE;
      ignore   : Unsigned_64;
   begin
      replyMsg.tag := (label  => label,
                       length => 1,
                       protocol  => 0, ipc => <>,
                       reserved  => 0);
      replyMsg.words := [0 => word0, others => 0];
      ignore := reply (dest, replyMsg);
   end sendReply;

   procedure recordAuthority
     (pid         : Process_ID;
      entryIndex  : Natural;
      source      : Unsigned_8;
      reason      : Unsigned_8;
      capType     : Unsigned_64;
      requested   : Boolean;
      granted     : Boolean;
      rights      : Unsigned_64;
      objectRef   : Unsigned_64;
      objectParam : Unsigned_64)
   is
      index : Natural := MAX_AUTHORITY_RECORDS;
   begin
      --  A startup entry has one launch-time explanation.  Replace an
      --  earlier record when later launch policy explains the same entry.
      for i in authorityRecords'Range loop
         if authorityRecords (i).valid and then
            authorityRecords (i).pid = pid and then
            entryIndex /= 0 and then
            Natural (authorityRecords (i).entryIndex) = entryIndex
         then
            index := i;
            exit;
         end if;
      end loop;

      if index = MAX_AUTHORITY_RECORDS then
         index := nextAuthorityRecord;
         nextAuthorityRecord :=
            (nextAuthorityRecord + 1) mod MAX_AUTHORITY_RECORDS;
      end if;

      authorityRecords (index) :=
        (valid       => True,
         authorityId => nextAuthorityId,
         pid         => pid,
         entryIndex  => Unsigned_8 (Natural'Min (entryIndex, Natural (Unsigned_8'Last))),
         source      => source,
         reason      => reason,
         capType     => Unsigned_8 (capType and 16#FF#),
         requested   => requested,
         granted     => granted,
         rights      => Unsigned_8 (rights and 16#1F#),
         objectRef   => objectRef,
         objectParam => objectParam);
      if nextAuthorityId = Unsigned_32'Last then
         nextAuthorityId := 1;
      else
         nextAuthorityId := nextAuthorityId + 1;
      end if;
   end recordAuthority;

   --  netstack releases what Owner held: channels, listeners, arenas,
   --  scopes and their reservations (CuBit.Network_Authority.OP_RELEASE_OWNER).
   procedure releaseNetworkOwner
     (owner    : Process_ID;
      Deadline : Unsigned_64 := Deadline_After (5_000))
   is
      request : Message := NULL_MESSAGE;
      tag     : MessageTag;
   begin
      if owner = No_Process then
         return;
      end if;
      request.tag.label := CuBit.Network_Authority.OP_RELEASE_OWNER;
      request.tag.length := 1;
      request.words (0) := To_Word (owner);
      tag := capCall (PH.Network_Policy, request, Deadline);
      if Ending_Of (tag) = Call_Timed_Out then
         Warnings.Warn ("procmgr: releaseNetworkOwner timed out for pid" & Image (owner));
      end if;
   end releaseNetworkOwner;

   --  filesystem.svc releases what Owner held: handles (buffered writes
   --  harvested first), its request queue and grants, its access profile
   --  (CuBit.Filesystems.OP_RELEASE_OWNER).
   procedure releaseFilesystemOwner
     (owner    : Process_ID;
      Deadline : Unsigned_64 := Deadline_After (5_000))
   is
      request : Message := NULL_MESSAGE;
      tag     : MessageTag;
   begin
      if owner = No_Process then
         return;
      end if;
      request.tag.label := CuBit.Filesystems.OP_RELEASE_OWNER;
      request.tag.length := 1;
      request.words (0) := To_Word (owner);
      tag := capCall (PH.Filesystem, request, Deadline);
      if Ending_Of (tag) = Call_Timed_Out then
         Warnings.Warn ("procmgr: releaseFilesystemOwner timed out for pid" & Image (owner));
      end if;
   end releaseFilesystemOwner;

   --  The kernel's process list still holds pid.
   Process_List_Bytes : constant := 8_192;
   Process_Entry_Bytes : constant := CuBit.Process_List.Entry_Bytes;
   processList : array (0 .. Process_List_Bytes - 1) of Unsigned_8 := [others => 0];
   function processListed (pid : Process_ID) return Boolean is
      count : constant Unsigned_64 :=
        HC.Process_List (PH.Process_List_Object, processList'Address, Process_List_Bytes);
   begin
      if count = Unsigned_64'Last then
         return True;   --  unknown: do not act on the claim
      end if;
      for i in 0 .. Natural (Unsigned_64'Min (count, Process_List_Bytes / Process_Entry_Bytes)) - 1 loop
         if CuBit.Process_List.Get (processList'Address, i).Identity = pid then
            return True;
         end if;
      end loop;
      return False;
   end processListed;

   --  What only procmgr knows about each process it started, for the
   --  process-observer role (CuBit.Process_Observer): manifest identity,
   --  launcher and start time. Cleared when the process retires.
   package PO renames CuBit.Process_Observer;
   type Process_Record is record
      Valid : Boolean := False;
      PID : Process_ID := No_Process;
      Identity : String (1 .. PO.Identity_Bytes) := [others => ' '];
      Identity_Length : Natural range 0 .. PO.Identity_Bytes := 0;
      --  The app's name for people from the same signed section (UI-061,
      --  CuBit.App_Names); empty when the manifest declares none.
      App_Name : String (1 .. CuBit.App_Names.Maximum_Name_Bytes) := [others => ' '];
      App_Name_Length : CuBit.App_Names.Name_Length := 0;
      Launcher : Process_ID := No_Process;
      Started : Unsigned_64 := 0;
      --  What SPAWN gave procmgr for it: authority over it (kill, resume,
      --  launch block) and an untagged endpoint to it (badged copies for
      --  its clients when it provides a service; its port rings' and render
      --  session's recipient). Closed when it retires.
      Control : CuBit.Handles.Process := CuBit.Handles.No_Process;
      Mailbox : CuBit.Handles.Endpoint := H.No_Endpoint;
      --  procmgr resumed it. A launch withdrawn before that (refused, or a
      --  GPU attempt that a software start replaces) never ran: its exit
      --  is not a stop, a kill or a fault.
      Resumed : Boolean := False;
      --  Started Held by Start_Child (SUP-001): unrun until its supervisor
      --  releases it (releaseChild), once.
      Held : Boolean := False;
      --  Its Start_Child spec's stop grace in ms (0: none declared; a plan
      --  entry's is its (stop-grace-ms N)), for the root stop (PWR-003).
      Stop_Grace : Unsigned_32 := 0;
      --  Launch order, from 1: a later launch stops earlier (PWR-003).
      Sequence : Unsigned_64 := 0;
      --  When the root stop stops it: declared by its plan entry's
      --  (stop-stage ...) or its Start_Child spec; a program another
      --  program launched is an app.
      Stage : CuBit.Child_Specs.Stop_Stage := CuBit.Child_Specs.Apps;
      --  Its manifest declares the com.cubit-os.stdmetric outlet (MET-002):
      --  metrics.svc hears who it is, at its start and its exit.
      Metric_Outlet : Boolean := False;
      --  Launched into the user session (Launch-into-S): procmgr is its
      --  kernel parent and tells its requester when it ends (launch
      --  handles); the debug envelope counts it a session member.
      Session_Child : Boolean := False;
      --  Declared stream bitmask (returned in OP_LAUNCH reply word 3).
      Stream_Mask : Unsigned_64 := 0;
      --  Effective Trust Domain bound for this process (CTX-002.6).
      Domain           : Domain_Identities.Domain_Identity := Domain_Identities.System_Domain;
      Domain_Counted   : Boolean := False;
      --  HOTSWAP-001.4: Process was granted an untagged DRIVER_DESKTOP
      --  endpoint at launch, so it may call LI.Refresh_Desktop_Request over
      --  its introducer endpoint after a desktop.svc or GPU hot-swap.
      Desktop_Client   : Boolean := False;
      Desktop_Rights   : Unsigned_64 := 0;
      --  Process was granted an untagged DRIVER_WIFI endpoint at launch, so
      --  it may call LI.Refresh_Wifi_Request after a live wifi.svc hot-swap.
      Wifi_Client      : Boolean := False;
      Wifi_Rights      : Unsigned_64 := 0;
      --  Process was granted a Bluetooth endpoint at launch (bluetooth-admin
      --  or bluetooth-observer), so it may call LI.Refresh_Bluetooth_Request
      --  after a live bluetooth.svc hot-swap and receive the same role badge.
      Bluetooth_Client : Boolean := False;
      Bluetooth_Rights : Unsigned_64 := 0;
      Bluetooth_Role   : F.Role_ID := F.No_Role;
      --  COMP-001: transitive-authority summary & on-demand activation depth.
      Has_Network         : Boolean := False;
      Activation_Depth    : Natural := 0;
      --  SEC-029.7 C2 & H4 / SEC-029.8: Login Helper manifest protocol mask,
      --  Per_Caller attested bound owner PID, & declared Needs.
      Login_Proto_Mask    : CuBit.Login_Helper_Protocol.Protocol_Mask := 0;
      Login_Bound_Owner   : Process_ID := No_Process;
      Declared_Need_Total : CuBit.Interface_Declarations.Need_Count := 0;
      Declared_Needs      : CuBit.Interface_Declarations.Need_Array :=
        [others => (others => <>)];
   end record;
   Empty_Process_Record : constant Process_Record := (others => <>);
   package Records is new CuBit.Identity_Tables
     (Element => Process_Record, Empty => Empty_Process_Record, Capacity_Bits => 9);
   --  Observer issuances never wrap: exhaustion denies the role.
   Next_Process_Issuance : Unsigned_32 := 1;
   --  The next launch's Sequence.
   Next_Launch_Sequence : Unsigned_64 := 1;

   --  PWR-003: a root stop (CuBit.System_Stops) has begun. From then on
   --  procmgr starts nothing (spawnByName refuses), restarts nothing, and
   --  answers a second stop Already_Stopping. It never ends: the machine
   --  goes off or halts.
   Shutting_Down : Boolean := False;

   --  Close the handles SPAWN gave procmgr for a child it no longer needs
   --  them for (it retired, or its launch failed).
   procedure closeChildHandles (Control : CuBit.Handles.Process; Mailbox : CuBit.Handles.Endpoint) is
      Ignore : HIPC.Close_Result;
   begin
      if Valid (Control) then
         Ignore := HIPC.Close (Control);
      end if;
      if Valid (Mailbox) then
         Ignore := HIPC.Close (Mailbox);
      end if;
   end closeChildHandles;

   --  Held launches (SUP-001) keep their materialized startup handles until
   --  their supervisor releases (CS.Run -> deliver) or withdraws (close) them.
   Max_Held_Bootstraps : constant := 8;
   type Held_Bootstrap is record
      Used           : Boolean := False;
      Child          : Process_ID := No_Process;
      Count          : Natural range 0 .. ST.Maximum_Entries := 0;
      Max_Batch      : Positive := H.ABI.Max_Message_Handles;
      Words          : HC.Bootstrap_Words (1 .. ST.Maximum_Entries) := [others => 0];
      Envelope_Mem   : Unsigned_64 := H.ABI.No_Handle;
      Envelope_Bytes : Unsigned_64 := 0;
      Publications   : Unsigned_64 := System_Publications.No_Publications;
   end record;
   Held_Bootstraps : array (1 .. Max_Held_Bootstraps) of Held_Bootstrap;

   function Store_Held_Bootstrap
     (Child          : Process_ID;
      Words          : in out HC.Bootstrap_Words;
      Count          : in out Natural;
      Max_Batch      : Positive;
      Envelope_Mem   : in out Unsigned_64;
      Envelope_Bytes : Unsigned_64;
      Publications   : Unsigned_64) return Boolean
   is
   begin
      for Slot of Held_Bootstraps loop
         if not Slot.Used then
            Slot.Used           := True;
            Slot.Child          := Child;
            Slot.Count          := Count;
            Slot.Max_Batch      := Max_Batch;
            Slot.Envelope_Mem   := Envelope_Mem;
            Slot.Envelope_Bytes := Envelope_Bytes;
            Slot.Publications   := Publications;
            Envelope_Mem        := H.ABI.No_Handle;
            for I in 1 .. Count loop
               Slot.Words (I) := Words (Words'First + I - 1);
               Words (Words'First + I - 1) := H.ABI.No_Handle;
            end loop;
            Count := 0;
            return True;
         end if;
      end loop;
      return False;
   end Store_Held_Bootstrap;

   function Held_Bootstrap_Publications (Child : Process_ID) return Unsigned_64 is
   begin
      for Slot of Held_Bootstraps loop
         if Slot.Used and then Slot.Child = Child then
            return Slot.Publications;
         end if;
      end loop;
      return System_Publications.No_Publications;
   end Held_Bootstrap_Publications;

   procedure Discard_Held_Bootstrap (Child : Process_ID) is
   begin
      for Slot of Held_Bootstraps loop
         if Slot.Used and then Slot.Child = Child then
            HC.Close_Bootstrap (Slot.Words, Slot.Count);
            HC.Close_Envelope_Memory (Slot.Envelope_Mem);
            Slot.Envelope_Bytes := 0;
            Slot.Publications   := System_Publications.No_Publications;
            Slot.Count := 0;
            Slot.Child := No_Process;
            Slot.Used  := False;
            return;
         end if;
      end loop;
   end Discard_Held_Bootstrap;

   function Deliver_Held_Bootstrap
     (Child : Process_ID; Target : H.Endpoint) return Boolean
   is
      OK : Boolean;
   begin
      for Slot of Held_Bootstraps loop
         if Slot.Used and then Slot.Child = Child then
            OK := HC.Deliver_Bootstrap
              (Target          => Target,
               Words           => Slot.Words,
               Count           => Slot.Count,
               Deadline_Ms     => Deadline_After (5_000),
               Max_Batch       => Slot.Max_Batch,
               Envelope_Mem    => Slot.Envelope_Mem,
               Envelope_Bytes  => Slot.Envelope_Bytes,
               Expect_Envelope => True);
            HC.Close_Envelope_Memory (Slot.Envelope_Mem);
            Slot.Envelope_Bytes := 0;
            Slot.Publications   := System_Publications.No_Publications;
            Slot.Count := 0;
            Slot.Child := No_Process;
            Slot.Used  := False;
            return OK;
         end if;
      end loop;
      return True;
   end Deliver_Held_Bootstrap;

   procedure noteProcess
     (pid, launcher : Process_ID; identity, appName : String;
      Control : CuBit.Handles.Process; Mailbox : CuBit.Handles.Endpoint)
   is
      Length : constant Natural := Natural'Min (identity'Length, PO.Identity_Bytes);
      Name_Length : constant CuBit.App_Names.Name_Length :=
        Natural'Min (appName'Length, CuBit.App_Names.Maximum_Name_Bytes);
      I : constant Records.Index := Records.Ensure (pid);
   begin
      if I = 0 then return; end if;
      Records.Values (I) := (Valid => True, PID => pid, Identity => [others => ' '], Identity_Length => Length,
                             App_Name => [others => ' '], App_Name_Length => Name_Length,
                             Launcher => launcher, Started => CuBit.Monotonic.Milliseconds,
                             Control => Control, Mailbox => Mailbox, Resumed => False, Held => False,
                             Stop_Grace => 0, Sequence => Next_Launch_Sequence,
                             Stage => CuBit.Child_Specs.Apps, Metric_Outlet => False,
                             Session_Child => False, Stream_Mask => 0,
                             Domain => Domain_Identities.System_Domain,
                             Domain_Counted => False,
                             Desktop_Client => False,
                             Desktop_Rights => 0,
                             Wifi_Client => False,
                             Wifi_Rights => 0,
                             Bluetooth_Client => False,
                             Bluetooth_Rights => 0,
                             Bluetooth_Role => F.No_Role,
                             Has_Network => False,
                             Activation_Depth => 0,
                             Login_Proto_Mask => 0,
                             Login_Bound_Owner => No_Process,
                             Declared_Need_Total => 0,
                             Declared_Needs => [others => (others => <>)]);
      if Next_Launch_Sequence < Unsigned_64'Last then
         Next_Launch_Sequence := Next_Launch_Sequence + 1;
      end if;
      Records.Values (I).Identity (1 .. Length) := identity (identity'First .. identity'First + Length - 1);
      Records.Values (I).App_Name (1 .. Name_Length) := appName (appName'First .. appName'First + Name_Length - 1);
   end noteProcess;

   --  procmgr's untagged endpoint to a process it started (null if none).
   function mailboxOf (pid : Process_ID) return CuBit.Handles.Endpoint is
      I : Records.Index;
   begin
      if pid = No_Process then
         return H.No_Endpoint;   --  e.g. a role nobody has registered
      end if;
      I := Records.Find (pid);
      return (if I /= 0 and then Records.Values (I).Valid then Records.Values (I).Mailbox
              else H.No_Endpoint);
   end mailboxOf;

   function Logstore_Collector return CuBit.Handles.Endpoint is
     (mailboxOf (Registered_Driver (DRIVER_LOGSTORE)));
   function Metrics_Collector return CuBit.Handles.Endpoint is
     (mailboxOf (Registered_Driver (CuBit.Metric_Protocol.Publisher_Service_Role)));

   --  A service-owned publication offered by its owner (Publication_Offers,
   --  CuBit.Service_Publication_Catalog): words (0) its code, carried handle
   --  is a read-only+grant CAP_MEMORY of the page. Only the program procmgr
   --  launched under the publication's owner identity may offer it.
   procedure handleOfferPublication (sender : Process_ID; msg : Message) is
      package SPC renames CuBit.Service_Publication_Catalog;
      use type Publication_Offers.Offer_Result;
      Known : constant Records.Index := Records.Find (sender);
      Result : Publication_Offers.Offer_Result := Publication_Offers.Not_The_Owner;
      Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (sender, 1);
      Mem : MO.Memory := MO.No_Memory;
      Ignore_C : HIPC.Close_Result;
      Ignore_M : Boolean;
   begin
      if Offered.Count >= 1 then
         declare
            Acc : constant HIPC.Accepted_Memory :=
              HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1));
         begin
            if Acc.OK then
               Mem := Acc.Value;
            else
               Ignore_C := HIPC.Close (HIPC.Carried_At (Offered, 1));
            end if;
         end;
      end if;
      if Known /= 0 and then Records.Values (Known).Valid and then msg.tag.length >= 2
        and then msg.words (0) <= Unsigned_64 (Unsigned_32'Last)
      then
         Publication_Offers.Offer
           (Unsigned_32 (msg.words (0)), Mem, sender,
            Records.Values (Known).Identity (1 .. Records.Values (Known).Identity_Length), Result);
      elsif MO.Valid (Mem) then
         Ignore_M := MO.Close (Mem);
      end if;
      pragma Unreferenced (Ignore_C, Ignore_M);
      if Result /= Publication_Offers.Accepted then
         Warnings.Warn ("procmgr: publication offer refused for pid" & Image (sender) & ": " &
                        Publication_Offers.Offer_Result'Image (Result));
      end if;
      sendReply (sender, (if Result = Publication_Offers.Accepted then SPC.Offer_Accepted else SPC.Offer_Refused), 0);
   end handleOfferPublication;

   --  List: the kernel's table joined with Records, written into one
   --  page the caller lends, from the process at First on (PO.List_Label's
   --  paging). Only a holder of the observer tag may ask.
   procedure handleProcessList (sender : Process_ID; msg : Message) is
      Loan : MO.Memory := MO.No_Memory;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      Ok : Boolean;
      Count, Written, Total : Natural := 0;
      First : constant Natural :=
        (if msg.tag.length >= PO.Paged_Request_Words
         then Natural (Unsigned_64'Min (msg.words (PO.First_Record_Word), Unsigned_64 (Natural'Last)))
         else 0);
      replyMsg : Message := NULL_MESSAGE;
      ignore : Unsigned_64;
      procedure Answer (Result : PO.Status) is
      begin
         replyMsg.tag := (label => Unsigned_32 (PO.Status'Enum_Rep (Result)), length => 3, protocol => 0, ipc => <>, reserved => 0);
         replyMsg.words := [0 => Unsigned_64 (PO.Status'Enum_Rep (Result)), 1 => Unsigned_64 (Written),
                            2 => Unsigned_64 (Total), others => 0];
         ignore := reply (sender, replyMsg);
      end Answer;
   begin
      if not PO.Is_Observer (msg.authorityTag) then
         Answer (PO.Denied);
         return;
      end if;
      if msg.tag.length < 1 then
         Answer (PO.Invalid_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (sender, PO.Page_Bytes, True, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         Answer (PO.Invalid_Request);
         return;
      end if;
      declare
         Page : array (0 .. PO.Page_Bytes - 1) of Unsigned_8 with Import, Address => Mapped;
         Listed : constant Unsigned_64 :=
           HC.Process_List (PH.Process_List_Object, processList'Address, Process_List_Bytes);
         procedure Put (At_Byte : Natural; Value : Unsigned_64; Bytes : Positive) is
         begin
            for I in 0 .. Bytes - 1 loop
               Page (At_Byte + I) := Unsigned_8 (Shift_Right (Value, 8 * I) and 16#FF#);
            end loop;
         end Put;
      begin
         Page := [others => 0];
         if Listed /= Unsigned_64'Last then
            Count := Natural (Unsigned_64'Min (Listed, Process_List_Bytes / Process_Entry_Bytes));
         end if;
         for I in 0 .. Count - 1 loop
            declare
               Item : constant CuBit.Process_List.Process_Entry :=
                 CuBit.Process_List.Get (processList'Address, I);
               Pid : constant Process_ID := Item.Identity;
               Name : constant String := CuBit.Process_List.Name_Of (Item);
               Name_Length : constant Natural := Name'Length;
               SUSPENDED_STATE : constant := 10;
               Known_Index : constant Records.Index := Records.Find (Pid);
            begin
               --  Reserved slots are suspended and never named.
               if not (Name_Length = 0 and then Item.State = SUSPENDED_STATE) then
                  Total := Total + 1;
                  --  Total - 1 is this process's position in the listing.
                  if Total > First and then Written < PO.Page_Records then
                     declare
                        R : constant Natural := Written * PO.Record_Bytes;
                     begin
                        Put (R + PO.Pid_Offset, To_Word (Pid), PO.Pid_Bytes);
                        Page (R + PO.State_Offset) := Item.State;
                        Page (R + PO.CPU_Offset) := Item.CPU;
                        Page (R + PO.Class_Offset) := Item.Class;
                        Put (R + PO.Frames_Offset, Unsigned_64 (Item.Frames), 4);
                        Page (R + PO.Name_Length_Offset) := Unsigned_8 (Name_Length);
                        for J in 1 .. Name_Length loop
                           Page (R + PO.Name_Offset + J - 1) := Character'Pos (Name (Name'First + J - 1));
                        end loop;
                        if Known_Index /= 0 and then Records.Values (Known_Index).Valid then
                           declare
                              Known : Process_Record renames Records.Values (Known_Index);
                           begin
                              Put (R + PO.Launcher_Offset, To_Word (Known.Launcher), PO.Pid_Bytes);
                              Put (R + PO.Started_Offset, Known.Started, 8);
                              Page (R + PO.Identity_Length_Offset) := Unsigned_8 (Known.Identity_Length);
                              for J in 1 .. Known.Identity_Length loop
                                 Page (R + PO.Identity_Offset + J - 1) := Character'Pos (Known.Identity (J));
                              end loop;
                              Put (R + PO.Domain_Offset, Domain_Identities.To_Word (Known.Domain), 8);
                           end;
                        else
                           Put (R + PO.Domain_Offset, Domain_Identities.To_Word (Domain_Identities.System_Domain), 8);
                        end if;
                        Written := Written + 1;
                     end;
                  end if;
               end if;
            end;
         end loop;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Answer ((if Count = 0 then PO.Unavailable else PO.OK));
   end handleProcessList;

   --  Describe (UI-061, CuBit.App_Names): a process's app name and identity,
   --  as its signed identity section declared them at launch, into one page
   --  the registered Desktop lends. Only Desktop may ask: it names windows'
   --  apps on its task buttons, and nothing else needs to learn what runs.
   procedure handleAppDescribe (sender : Process_ID; msg : Message) is
      package AN renames CuBit.App_Names;
      Loan : MO.Memory := MO.No_Memory;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      Ok : Boolean;
      Known_Index : Records.Index;
      replyMsg : Message := NULL_MESSAGE;
      ignore : Unsigned_64;
      procedure Answer (Result : AN.Status) is
      begin
         replyMsg.tag := (label => Unsigned_32 (AN.Status'Enum_Rep (Result)), length => 1, protocol => 0,
                          ipc => <>, reserved => 0);
         replyMsg.words := [0 => Unsigned_64 (AN.Status'Enum_Rep (Result)), others => 0];
         ignore := reply (sender, replyMsg);
      end Answer;
   begin
      if sender = No_Process or else sender /= Registered_Driver (DRIVER_DESKTOP) then
         Answer (AN.Denied);
         return;
      end if;
      if msg.tag.length /= AN.Request_Words then
         Answer (AN.Invalid_Request);
         return;
      end if;
      Known_Index := Records.Find (From_Word (msg.words (AN.Process_Word)));
      if Known_Index = 0 or else not Records.Values (Known_Index).Valid then
         Answer (AN.Unknown);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (sender, AN.Record_Bytes, True, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         Answer (AN.Invalid_Request);
         return;
      end if;
      declare
         Page : array (0 .. AN.Record_Bytes - 1) of Unsigned_8 with Import, Address => Mapped;
         Known : Process_Record renames Records.Values (Known_Index);
         Identity_Length : constant AN.Identity_Length :=
           Natural'Min (Known.Identity_Length, AN.Maximum_Identity_Bytes);
      begin
         Page := [others => 0];
         Page (AN.Name_Length_Offset) := Unsigned_8 (Known.App_Name_Length);
         for J in 1 .. Known.App_Name_Length loop
            Page (AN.Name_Offset + J - 1) := Character'Pos (Known.App_Name (J));
         end loop;
         Page (AN.Identity_Length_Offset) := Unsigned_8 (Identity_Length);
         for J in 1 .. Identity_Length loop
            Page (AN.Identity_Offset + J - 1) := Character'Pos (Known.Identity (J));
         end loop;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      Answer (AN.OK);
   end handleAppDescribe;

   procedure clearAuthorityForPID (pid : Process_ID) is
   begin
      for item of authorityRecords loop
         if item.valid and then item.pid = pid then
            item.valid := False;
         end if;
      end loop;
   end clearAuthorityForPID;

   ---------------------------------------------------------------------------
   --  Heap capacity and IPC transfer size are independent. Keep the small
   --  permanent FS grant for paths/ACLs; lend file destinations in windows.
   ---------------------------------------------------------------------------
   function ensureBuffer (needed : Unsigned_64) return Boolean is
      newPages      : Natural;
      extra         : Natural;
   begin
      if needed <= Unsigned_64 (bufCapacity) then
         return True;
      end if;

      if needed > Unsigned_64 (Natural'Last / PAGE_SIZE * PAGE_SIZE) then
         debugPrint ("procmgr: image exceeds addressable buffer size" & LF);
         return False;
      end if;

      --  Round up to page-aligned size
      newPages := Natural ((needed + Unsigned_64 (PAGE_SIZE) - 1) /
                           Unsigned_64 (PAGE_SIZE));
      extra := newPages - bufPages;

      debugPrint ("procmgr: growing buffer to ");
      printDec (Unsigned_32 (newPages));
      debugPrint (" pages" & LF);

      if extra > 0 then
         if newPages > MAX_ELF_BUF_PAGES or else
           not CuBit.Owned_Reservations.Change
             (Unsigned_64 (To_Integer (elfBuf)) +
              Unsigned_64 (bufPages) * Unsigned_64 (PAGE_SIZE),
              Unsigned_64 (extra) * Unsigned_64 (PAGE_SIZE),
              CuBit.Owned_Reservations.Commit)
         then
            debugPrint ("procmgr: elf buffer commit failed" & LF);
            return False;
         end if;

         bufPages := newPages;
      end if;
      bufCapacity := newPages * PAGE_SIZE;
      return True;
   end ensureBuffer;

   procedure shrinkBuffer (Keep_Pages : Natural := 64) is
      Keep : constant Natural := Natural'Max (Keep_Pages, INITIAL_BUF_PAGES);
   begin
      if elfBuf = System.Null_Address or else bufPages <= Keep then
         return;
      end if;
      ImageBuf_Valid := False;
      if CuBit.Owned_Reservations.Change
           (Unsigned_64 (To_Integer (elfBuf)) +
              Unsigned_64 (Keep) * Unsigned_64 (PAGE_SIZE),
            Unsigned_64 (bufPages - Keep) * Unsigned_64 (PAGE_SIZE),
            CuBit.Owned_Reservations.Decommit)
      then
         bufPages := Keep;
         bufCapacity := Keep * PAGE_SIZE;
      end if;
   end shrinkBuffer;

   ---------------------------------------------------------------------------
   --  readFileFromFS - open and read an entire file via FS IPC
   --  Reads directly into imageBuf through page-aligned, bounded loans.
   --  Returns number of bytes read, or 0 on failure.
   ---------------------------------------------------------------------------
   --  Every filesystem request procmgr makes has a deadline (IPC-000 rule
   --  6: never Wait_Forever in the startup path). One request is an open,
   --  a 1 MiB window or a close. It must outlast the storage driver's own
   --  bounded recovery of one slow command, or procmgr gives up on a read
   --  the driver is about to deliver: nvme.drv's is two 30 s attempts
   --  around an abort and a controller reset (BUG-003, NVMe_Recovery).
   File_Request_Deadline_Ms : constant := 120_000;
   --  A launch slower than this logs where its time went (Spawn_Attempt).
   Slow_Spawn_Ms : constant := 500;
   --  A file read at boot before the plan runs (the startup profile, the
   --  generation pointer and record): a missing or unreadable root must
   --  stop startup with a named error, never a silent wait (SYS-002). A
   --  missing file is answered at once; only storage that is still working
   --  on the read (recovering a slow command) uses the whole deadline.
   Boot_Read_Deadline_Ms : constant := File_Request_Deadline_Ms;

   --  The whole file Name into imageBuf; its size, or 0 when it could not be
   --  read (absent, unreadable, or a request past Within_Ms: Timed_Out).
   Last_Read_Timed_Out : Boolean := False;

   function readFileFromFS (name : String; Within_Ms : Unsigned_64) return Unsigned_64
   is
      msg          : Message;
      tag          : MessageTag;
      handle       : CuBit.Filesystems.File_Handle;
      fileSize     : Unsigned_64;
      objectTag    : Unsigned_64 := 0;
      contentStamp : Unsigned_64 := 0;
      Complete     : Boolean := False;
      Cache_Hit    : Boolean := False;

      procedure Transfer
        (Offset : Natural; Count : Positive;
         Transferred : out Natural; Success : out Boolean)
      is
      begin
         Transferred := 0;
         Success := False;
         if not FS_Window_Ready then
            CuBit.Memory_Loans.Create_Mapped (1024, FS_Window_Buf, FS_Window_Ready);
            if FS_Window_Ready then
               FS_Window_Bytes := 4 * 1024 * 1024;
            else
               CuBit.Memory_Loans.Create_Mapped (256, FS_Window_Buf, FS_Window_Ready);
               if FS_Window_Ready then
                  FS_Window_Bytes := 1024 * 1024;
               else
                  debugPrint ("procmgr: file window buffer failed" & LF);
                  return;
               end if;
            end if;
         end if;
         msg := CuBit.Filesystems.Read_Request (handle, Unsigned_64 (Count));
         tag := CuBit.Memory_Loans.Call_Lending
           (PH.Filesystem, msg, FS_Window_Buf, Writable => True,
            Deadline => Deadline_After (Within_Ms));
         Last_Read_Timed_Out := Last_Read_Timed_Out or else tag.label = REPLY_TIMEOUT;
         CuBit.Memory_Loans.Revoke_Peers (FS_Window_Buf);
         if tag.label /= REPLY_OK or else msg.words (0) /= Unsigned_64 (Count) then
            debugPrint ("procmgr: incomplete file window, refusing image" & LF);
            return;
         end if;
         declare
            subtype Chunk_Bytes is Storage_Array (1 .. Storage_Offset (Count));
            Src : constant Chunk_Bytes with Import, Address => FS_Window_Buf.Base;
            Dst : Chunk_Bytes with Import, Address => imageBuf + Storage_Offset (Offset);
         begin
            Dst := Src;
         end;
         Transferred := Count;
         Success := True;
      end Transfer;
      package Reader_4M is new Windowed_Reads (4 * 1024 * 1024, Transfer);
      package Reader_1M is new Windowed_Reads (1024 * 1024, Transfer);
   begin
      Last_Read_Timed_Out := False;
      if name'Length = 0 or else
         name'Length > CuBit.Filesystems.MAXIMUM_PATH_BYTES
      then
         debugPrint ("procmgr: invalid filesystem path length" & LF);
         return 0;
      end if;

      --  Write filename into FS_Buf.Base for OP_OPEN.
      declare
         grantBuf : array (0 .. name'Length - 1) of Unsigned_8 with
            Import, Address => FS_Buf.Base;
      begin
         for i in 0 .. name'Length - 1 loop
            grantBuf (i) := Unsigned_8 (
               Character'Pos (name (name'First + i)));
         end loop;
      end;

      msg := CuBit.Filesystems.Open_Request
        (CuBit.Filesystems.Nonempty_Path_Byte_Count (name'Length));
      tag := CuBit.Memory_Loans.Call_Lending
        (PH.Filesystem, msg, FS_Buf, Writable => False,
         Deadline => Deadline_After (Within_Ms));
      Last_Read_Timed_Out := tag.label = REPLY_TIMEOUT;

      declare
         Open_Info : CuBit.Filesystems.Open_Reply;
         Open_OK   : Boolean;
      begin
         CuBit.Filesystems.Decode_Open_Reply (tag, msg, Open_Info, Open_OK);
         if not Open_OK then
            debugPrint ("procmgr: OP_OPEN failed" & LF);
            return 0;
         end if;
         handle       := Open_Info.Handle;
         fileSize     := Open_Info.Size_Bytes;
         objectTag    := Open_Info.Object_Tag;
         contentStamp := Open_Info.Content_Stamp;
      end;

      --  Zero-copy fast path: imageBuf already holds this exact object.
      if objectTag /= 0 and then fileSize > 0 and then ImageBuf_Valid
        and then ImageBuf_ObjectTag = objectTag
        and then ImageBuf_Size = fileSize
        and then ImageBuf_Stamp = contentStamp
      then
         Complete := True;
         Cache_Hit := True;
      end if;

      if not Cache_Hit then
         ImageBuf_Valid := False;
         if fileSize > 0 and then fileSize <= Unsigned_64'Last - EXCHANGE_BYTES and then
           ensureBuffer (fileSize + EXCHANGE_BYTES)
         then
            if not FS_Window_Ready then
               CuBit.Memory_Loans.Create_Mapped (1024, FS_Window_Buf, FS_Window_Ready);
               if FS_Window_Ready then
                  FS_Window_Bytes := 4 * 1024 * 1024;
               else
                  CuBit.Memory_Loans.Create_Mapped (256, FS_Window_Buf, FS_Window_Ready);
                  if FS_Window_Ready then
                     FS_Window_Bytes := 1024 * 1024;
                  end if;
               end if;
            end if;
            if FS_Window_Ready then
               if FS_Window_Bytes = 4 * 1024 * 1024 then
                  Complete := Reader_4M.Read_All (Natural (fileSize));
               else
                  Complete := Reader_1M.Read_All (Natural (fileSize));
               end if;
            end if;
            if Complete and then objectTag /= 0 then
               ImageBuf_Valid     := True;
               ImageBuf_ObjectTag := objectTag;
               ImageBuf_Size      := fileSize;
               ImageBuf_Stamp     := contentStamp;
            end if;
         end if;
      end if;

      --  Close file handle
      msg := CuBit.Filesystems.Close_Request (handle);
      tag := capCall (PH.Filesystem, msg, Deadline_After (Within_Ms));
      Last_Read_Timed_Out := Last_Read_Timed_Out or else tag.label = REPLY_TIMEOUT;

      return (if Complete and then tag.label = REPLY_OK then fileSize else 0);
   end readFileFromFS;

   ---------------------------------------------------------------------------
   --  ELF and manifest constants
   ---------------------------------------------------------------------------
   MANIFEST_MAGIC   : constant Unsigned_32 := 16#43424954#;  -- "CBIT" LE
   ID_MAGIC         : constant Unsigned_32 := 16#44494243#;  -- "CBID" LE

   --  ELF64 header and section header fields procmgr reads.
   ELF_HEADER_BYTES     : constant := 64;
   E_SHOFF_AT           : constant := 40;
   E_SHENTSIZE_AT       : constant := 58;
   E_SHNUM_AT           : constant := 60;
   SECTION_HEADER_BYTES : constant := 64;
   SH_TYPE_AT           : constant := 4;
   SH_OFFSET_AT         : constant := 24;
   SH_SIZE_AT           : constant := 32;

   --  .cubit.caps: magic, version (u16), count (u16), then 16-byte entries
   --  (kind, rights, reserved u16, parameter u32, parameter u64).
   CAPS_HEADER_BYTES : constant := 8;
   CAPS_ENTRY_BYTES  : constant := 16;

   --  Manifest request kinds (CCL.Manifests.Model.Request_Kind codes).
   REQ_FRAMEBUFFER  : constant Unsigned_8 := 1;
   REQ_SERVICE      : constant Unsigned_8 := 2;
   REQ_NOTIFICATION : constant Unsigned_8 := 7;

   --  Config store IPC labels
   OP_CONFIG_GET    : constant Unsigned_32 := 16#0600#;
   OP_CONFIG_SET    : constant Unsigned_32 := 16#0601#;
   OP_CONFIG_DELETE : constant Unsigned_32 := 16#0602#;
   OP_CONFIG_LIST   : constant Unsigned_32 := 16#0603#;

   --  ELF section header type for PROGBITS
   SHT_PROGBITS     : constant Unsigned_32 := 1;

   --  Capability kinds, for the authority ledger (Capability_ABI.Kind codes).
   CAP_TYPE_ENDPOINT      : constant Unsigned_64 := 1;
   CAP_TYPE_NOTIFICATION  : constant Unsigned_64 := 2;
   CAP_TYPE_PROCESS       : constant Unsigned_64 := 6;
   CAP_TYPE_DEVICE_MEM    : constant Unsigned_64 := 7;
   CAP_TYPE_FIRMWARE_SNAPSHOT : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.Firmware_Snapshot);
   CAP_TYPE_PLATFORM_POWER : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.Platform_Power);
   CAP_TYPE_TRACE : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.Trace);
   CAP_TYPE_TEST_CONSOLE : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.Test_Console);
   CAP_TYPE_VM_CREATE : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.VM_Create);
   CAP_TYPE_SCHEDULING : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.Scheduling);
   CAP_TYPE_IO_PORTS : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.IO_Ports);
   --  A publication page is no capability: recorded as none, its
   --  publication code in the record's parameter.
   CAP_TYPE_PUBLICATION : constant Unsigned_64 :=
     CuBit.Handles.ABI.Kind'Enum_Rep (CuBit.Handles.ABI.No_Capability);

   ---------------------------------------------------------------------------
   --  The ACPI fixed-hardware I/O windows (coordination/acpi-region-boundary.md,
   --  slice 1): the FADT's PM1, PM timer and GPE blocks and the ECDT's EC
   --  ports, read once through procmgr's firmware snapshot reader (the
   --  snapshot is sealed at boot). devmgr grants each window
   --  (CuBit.ACPI_Window_Exchange) unless other holders have its ports.
   ---------------------------------------------------------------------------
   ACPI_Windows_Read : Boolean := False;
   ACPI_Fixed : CuBit.ACPI_Fixed_Windows.Window_List;
   ACPI_Fixed_Blocks : CuBit.ACPI_Fixed_Windows.Window_List;
   --  The most of a table read: past the FADT's last 64-bit block (ACPI 6.5's
   --  FADT is 276 bytes) and the ECDT's EC registers.
   ACPI_Table_Read_Bytes : constant := 512;

   function acpiWindows return CuBit.ACPI_Fixed_Windows.Window_List is
      package FS renames CuBit.Firmware_Snapshot;
      package AF renames CuBit.ACPI_Fixed_Windows;
      use type FS.Outcome, FS.Byte_Count;

      --  The first bytes (at most ACPI_Table_Read_Bytes) of the snapshot's
      --  table named Signature; Length 0 when there is none.
      procedure Read_Table
        (Tables : FS.Authority; Count : Unsigned_32; Signature : String;
         Into : out AF.Byte_Array; Length : out Natural)
      is
         Described : FS.Table_Description;
         Status : FS.Outcome;
      begin
         Into := [others => 0];
         Length := 0;
         for T in 1 .. FS.Table_ID (Count) loop
            FS.Describe (Tables, T, Described, Status);
            if Status = FS.Ok
              and then (for all I in FS.Signature_Index =>
                          Described.Signature (I) = Character'Pos (Signature (Signature'First + I - 1)))
            then
               declare
                  Wanted : constant Natural :=
                    Natural (FS.Byte_Count'Min (Described.Extent, FS.Byte_Count (Into'Length)));
                  Chunk : FS.Byte_Array (1 .. Wanted);
                  Copied : FS.Byte_Count;
               begin
                  FS.Copy_Part (Tables, T, 0, Chunk, Copied, Status);
                  if Status = FS.Ok and then Copied = FS.Byte_Count (Wanted) then
                     for I in 1 .. Wanted loop
                        Into (I) := Chunk (I);
                     end loop;
                     Length := Wanted;
                  end if;
               end;
               return;
            end if;
         end loop;
      end Read_Table;

      --  The static SystemIO regions of the DSDT and every SSDT
      --  (CuBit.ACPI_IO_Regions; user decision 2026-12-01: acpi.svc's I/O
      --  ports are granted at launch, never asked for at run time), added
      --  to the fixed windows (AF.Add_Regions). Each table is read in
      --  chunks, each overlapping the next by the longest region encoding,
      --  so every region is found once.
      procedure Add_AML_Regions (Tables : FS.Authority; Count : Unsigned_32) is
         package IR renames CuBit.ACPI_IO_Regions;
         Read_Bytes  : constant := FS.Chunk_Max;
         Chunk_Bytes : constant := Read_Bytes - IR.Longest_Match;   --  each read's new bytes
         Regions : IR.Region_List;
         Described : FS.Table_Description;
         Status : FS.Outcome;
         Taken, Dropped : Natural;
         Scanned : Natural := 0;
         function Named (Signature : String) return Boolean is
           (for all I in FS.Signature_Index =>
              Described.Signature (I) = Character'Pos (Signature (Signature'First + I - 1)));
      begin
         for T in 1 .. FS.Table_ID (Count) loop
            FS.Describe (Tables, T, Described, Status);
            if Status = FS.Ok and then (Named ("DSDT") or else Named ("SSDT")) then
               Scanned := Scanned + 1;
               declare
                  Offset : FS.Byte_Count := FS.Byte_Count (AF.Header_Bytes);
               begin
                  while Offset < Described.Extent loop
                     declare
                        Wanted : constant Natural :=
                          Natural (FS.Byte_Count'Min (Described.Extent - Offset, FS.Byte_Count (Read_Bytes)));
                        Chunk : FS.Byte_Array (1 .. Wanted);
                        Copied : FS.Byte_Count;
                        Data : IR.Byte_Array (1 .. Wanted);
                     begin
                        FS.Copy_Part (Tables, T, Offset, Chunk, Copied, Status);
                        exit when Status /= FS.Ok or else Copied /= FS.Byte_Count (Wanted);
                        for I in 1 .. Wanted loop
                           Data (I) := Chunk (I);
                        end loop;
                        IR.Scan (Data, Chunk_Bytes, Regions);
                     end;
                     Offset := Offset + Chunk_Bytes;
                  end loop;
               end;
            end if;
         end loop;
         AF.Add_Regions (ACPI_Fixed, Regions, Taken, Dropped);
         debugPrint ("procmgr: ACPI AML I/O regions" & Natural'Image (Regions.Count) & " in" &
                     Natural'Image (Scanned) & " tables: windows" & Natural'Image (Taken) & " taken," &
                     Natural'Image (Dropped) & " dropped," & Natural'Image (Regions.Refused) &
                     " refused (PCI configuration ports)," & Natural'Image (Regions.Dropped) & " past the list" & LF);
         if Dropped > 0 or else Regions.Refused > 0 or else Regions.Dropped > 0 then
            Warnings.Warn ("procmgr: ACPI AML I/O regions not granted:" & Natural'Image (Dropped) &
                           " dropped (room or width)," & Natural'Image (Regions.Refused) &
                           " refused (PCI configuration ports)," & Natural'Image (Regions.Dropped) &
                           " past the list; acpi.svc refuses their accesses");
         end if;
      end Add_AML_Regions;
   begin
      if not ACPI_Windows_Read then
         ACPI_Windows_Read := True;
         declare
            Tables : constant FS.Authority := FS.Held (PH.Firmware_Snapshot_Reader);
            Catalog : FS.Catalog_Info;
            Status : FS.Outcome;
            FADT, ECDT : AF.Byte_Array (1 .. ACPI_Table_Read_Bytes);
            FADT_Length, ECDT_Length : Natural := 0;
         begin
            FS.Info (Tables, Catalog, Status);
            if Status = FS.Ok and then Catalog.Ready then
               Read_Table (Tables, Catalog.Table_Count, AF.FADT_Signature, FADT, FADT_Length);
               Read_Table (Tables, Catalog.Table_Count, AF.ECDT_Signature, ECDT, ECDT_Length);
            end if;
            AF.Compute (FADT (1 .. FADT_Length), ECDT (1 .. ECDT_Length), ACPI_Fixed);
            ACPI_Fixed_Blocks := ACPI_Fixed;
            if Status = FS.Ok and then Catalog.Ready then
               Add_AML_Regions (Tables, Catalog.Table_Count);
            end if;
            debugPrint ("procmgr: ACPI fixed windows" & Natural'Image (ACPI_Fixed.Count) &
                        " (FADT" & Natural'Image (FADT_Length) & " bytes, ECDT" &
                        Natural'Image (ECDT_Length) & ")" & LF);
            if ACPI_Fixed.Count = 0 then
               Warnings.Warn ("procmgr: ACPI fixed windows 0 (snapshot " &
                              (if Status = FS.Ok and then Catalog.Ready then "ready" else "not ready") &
                              ", FADT" & Natural'Image (FADT_Length) & " bytes, ECDT" &
                              Natural'Image (ECDT_Length) & ")");
            end if;
         end;
      end if;
      return ACPI_Fixed;
   end acpiWindows;

   ---------------------------------------------------------------------------
   --  readU16 - read a little-endian Unsigned_16 from elfBuf at byte offset
   ---------------------------------------------------------------------------
   function readU16 (offset : Unsigned_64) return Unsigned_16 is
      val : Unsigned_16 with
         Import, Address => imageBuf + Storage_Offset (offset);
   begin
      return val;
   end readU16;

   ---------------------------------------------------------------------------
   --  readU32 - read a little-endian Unsigned_32 from elfBuf at byte offset
   ---------------------------------------------------------------------------
   function readU32 (offset : Unsigned_64) return Unsigned_32 is
      val : Unsigned_32 with
         Import, Address => imageBuf + Storage_Offset (offset);
   begin
      return val;
   end readU32;

   ---------------------------------------------------------------------------
   --  readU64 - read a little-endian Unsigned_64 from elfBuf at byte offset
   ---------------------------------------------------------------------------
   function readU64 (offset : Unsigned_64) return Unsigned_64 is
      val : Unsigned_64 with
         Import, Address => imageBuf + Storage_Offset (offset);
   begin
      return val;
   end readU64;

   ---------------------------------------------------------------------------
   --  readU8 - read a Unsigned_8 from elfBuf at byte offset
   ---------------------------------------------------------------------------
   function readU8 (offset : Unsigned_64) return Unsigned_8 is
      val : Unsigned_8 with
         Import, Address => imageBuf + Storage_Offset (offset);
   begin
      return val;
   end readU8;

   ---------------------------------------------------------------------------
   --  parseIdSection
   --  Parse the .cubit.id section from the ELF in elfBuf: the "id" pair
   --  into pkgId and, when the manifest declares one, the "name" pair (the
   --  app's name for people, UI-061) into appName. The section is signed
   --  with the executable; nothing at run time changes either.
   ---------------------------------------------------------------------------
   procedure parseIdSection
     (elfSize  : Unsigned_64;
      pkgId    : out String;
      pkgIdLen : out Natural;
      appName  : out String;
      appNameLen : out Natural)
   is
      e_shoff     : Unsigned_64;
      e_shnum     : Unsigned_16;
   begin
      pkgIdLen := 0;
      appNameLen := 0;

      if elfSize < 64 then
         return;
      end if;

      e_shoff := readU64 (40);
      e_shnum := readU16 (60);

      if readU16 (58) /= 64 or e_shoff = 0 or e_shnum = 0 then
         return;
      end if;

      if e_shoff + Unsigned_64 (e_shnum) * 64 > elfSize then
         return;
      end if;

      for i in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 :=
               e_shoff + Unsigned_64 (i) * 64;
            sh_type   : constant Unsigned_32 := readU32 (shBase + 4);
            sh_offset : Unsigned_64;
            sh_size   : Unsigned_64;
         begin
            if sh_type = SHT_PROGBITS then
               sh_offset := readU64 (shBase + 24);
               sh_size   := readU64 (shBase + 32);

               if sh_size >= 8 and then
                  sh_offset + sh_size <= elfSize and then
                  readU32 (sh_offset) = ID_MAGIC
               then
                  declare
                     version : constant Unsigned_16 :=
                        readU16 (sh_offset + 4);
                     count   : constant Unsigned_16 :=
                        readU16 (sh_offset + 6);
                     pos     : Unsigned_64 := sh_offset + 8;
                  begin
                     if version /= 1 then
                        return;
                     end if;

                     --  Avoid count - 1 underflow for an empty identity
                     --  section; userspace range checks are suppressed.
                     if count > 0 then
                     for j in 0 .. Unsigned_16'(count - 1) loop
                        exit when pos + 3 > sh_offset + sh_size;

                        declare
                           kLen : constant Natural :=
                              Natural (readU8 (pos));
                           vLen : constant Natural :=
                              Natural (readU16 (pos + 1));
                        begin
                           pos := pos + 3;

                           exit when pos + Unsigned_64 (kLen) +
                                     Unsigned_64 (vLen) >
                                     sh_offset + sh_size;

                           --  Check if key is "id" (2 bytes)
                           if kLen = 2 and then
                              readU8 (pos) =
                                 Unsigned_8 (Character'Pos ('i'))
                              and then
                              readU8 (pos + 1) =
                                 Unsigned_8 (Character'Pos ('d'))
                           then
                              pkgIdLen := Natural'Min (
                                 vLen, pkgId'Length);
                              for c in 0 .. pkgIdLen - 1 loop
                                 pkgId (pkgId'First + c) :=
                                    Character'Val (Natural (readU8 (
                                       pos + Unsigned_64 (kLen) +
                                       Unsigned_64 (c))));
                              end loop;

                              debugPrint ("procmgr: pkg id=");
                              debugPrint (
                                 pkgId (pkgId'First ..
                                    pkgId'First + pkgIdLen - 1));
                              debugPrint ("" & LF);
                           --  "name": only one that is a valid name, whole.
                           elsif kLen = 4 and then
                              readU8 (pos) = Unsigned_8 (Character'Pos ('n')) and then
                              readU8 (pos + 1) = Unsigned_8 (Character'Pos ('a')) and then
                              readU8 (pos + 2) = Unsigned_8 (Character'Pos ('m')) and then
                              readU8 (pos + 3) = Unsigned_8 (Character'Pos ('e')) and then
                              vLen in 1 .. Natural'Min (appName'Length, CuBit.App_Names.Maximum_Name_Bytes)
                           then
                              declare
                                 Value : String (1 .. vLen);
                              begin
                                 for c in 0 .. vLen - 1 loop
                                    Value (Value'First + c) :=
                                       Character'Val (Natural (readU8 (
                                          pos + Unsigned_64 (kLen) + Unsigned_64 (c))));
                                 end loop;
                                 if CuBit.App_Names.Valid_Name (Value) then
                                    appName (appName'First .. appName'First + vLen - 1) := Value;
                                    appNameLen := vLen;
                                 end if;
                              end;
                           end if;

                           pos := pos + Unsigned_64 (kLen) +
                                  Unsigned_64 (vLen);
                        end;
                     end loop;
                     end if;

                     return;  -- only process first matching section
                  end;
               end if;
            end if;
         end;
      end loop;
   end parseIdSection;

   ---------------------------------------------------------------------------
   --  findDescription
   --  The program's .cubit.description (CuBit.Program_Descriptions) in the
   --  ELF in elfBuf: where it is and how long (0: none), whether it decodes,
   --  and the rings of its output ports (bit N: ring N, the port's position
   --  plus one) for OP_STREAM_AVAILABLE.
   ---------------------------------------------------------------------------
   procedure findDescription
     (elfSize : Unsigned_64; Found_At : out Unsigned_64;
      Found_Length : out CuBit.Program_Descriptions.Descriptor_Length;
      Valid : out Boolean; Rings : out Unsigned_64)
   is
      package PD renames CuBit.Program_Descriptions;
      use type PD.Connector_Direction;
      Magic : constant Unsigned_32 :=
        Unsigned_32 (PD.Magic_0) or Shift_Left (Unsigned_32 (PD.Magic_1), 8)
        or Shift_Left (Unsigned_32 (PD.Magic_2), 16)
        or Shift_Left (Unsigned_32 (PD.Magic_3), 24);
      e_shoff : Unsigned_64;
      e_shnum : Unsigned_16;
   begin
      Found_At := 0;
      Found_Length := 0;
      Valid := False;
      Rings := 0;
      if elfSize < 64 then
         return;
      end if;
      e_shoff := readU64 (40);
      e_shnum := readU16 (60);
      if readU16 (58) /= 64 or else e_shoff = 0 or else e_shnum = 0
        or else e_shoff > elfSize
        or else Unsigned_64 (e_shnum) > (elfSize - e_shoff) / 64
      then
         return;
      end if;
      for i in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 := e_shoff + Unsigned_64 (i) * 64;
            sh_offset : constant Unsigned_64 := readU64 (shBase + 24);
            sh_size   : constant Unsigned_64 := readU64 (shBase + 32);
         begin
            if readU32 (shBase + 4) = SHT_PROGBITS
              and then sh_size >= PD.Header_Bytes
              and then sh_offset <= elfSize
              and then sh_size <= elfSize - sh_offset
              and then readU32 (sh_offset) = Magic
            then
               if sh_size > PD.Maximum_Descriptor_Bytes then
                  Found_Length := PD.Maximum_Descriptor_Bytes;   --  present, invalid
                  return;
               end if;
               Found_At := sh_offset;
               Found_Length := Natural (sh_size);
               declare
                  Source : constant PD.Bytes (1 .. Found_Length)
                    with Import, Address => imageBuf + Storage_Offset (sh_offset);
                  Copy : constant PD.Bytes (1 .. Found_Length) := Source;
                  Decoded : PD.Signature;
               begin
                  PD.Decode (Copy, Decoded, Valid);
                  if Valid then
                     for P in 0 .. Decoded.Connector_Total - 1 loop
                        if Decoded.Connectors (P).Direction = PD.Outlet then
                           Rings := Rings or
                             Shift_Left (Unsigned_64'(1), Natural (PD.Ring_Id (P)));
                        end if;
                     end loop;
                  end if;
               end;
               return;
            end if;
         end;
      end loop;
   end findDescription;

   ---------------------------------------------------------------------------
   --  findParameters
   --  The program's .cubit.parameters (CuBit.Parameter_Signatures) in the
   --  ELF in elfBuf: where it is and how long (0: the program declares no
   --  parameters). One too long to be a descriptor is reported one byte
   --  over the limit, so it fails validation.
   ---------------------------------------------------------------------------
   procedure findParameters
     (elfSize : Unsigned_64; Found_At : out Unsigned_64; Found_Length : out Natural)
   is
      package PS renames CuBit.Parameter_Signatures;
      Magic : constant Unsigned_32 :=
        Unsigned_32 (PS.Magic_0) or Shift_Left (Unsigned_32 (PS.Magic_1), 8)
        or Shift_Left (Unsigned_32 (PS.Magic_2), 16)
        or Shift_Left (Unsigned_32 (PS.Magic_3), 24);
      e_shoff : Unsigned_64;
      e_shnum : Unsigned_16;
   begin
      Found_At := 0;
      Found_Length := 0;
      if elfSize < 64 then
         return;
      end if;
      e_shoff := readU64 (40);
      e_shnum := readU16 (60);
      if readU16 (58) /= 64 or else e_shoff = 0 or else e_shnum = 0
        or else e_shoff > elfSize
        or else Unsigned_64 (e_shnum) > (elfSize - e_shoff) / 64
      then
         return;
      end if;
      for i in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 := e_shoff + Unsigned_64 (i) * 64;
            sh_offset : constant Unsigned_64 := readU64 (shBase + 24);
            sh_size   : constant Unsigned_64 := readU64 (shBase + 32);
         begin
            if readU32 (shBase + 4) = SHT_PROGBITS
              and then sh_size >= PS.Magic_Bytes
              and then sh_offset <= elfSize
              and then sh_size <= elfSize - sh_offset
              and then readU32 (sh_offset) = Magic
            then
               Found_At := sh_offset;
               Found_Length := Natural (Unsigned_64'Min (sh_size, PS.Maximum_Descriptor_Bytes + 1));
               return;
            end if;
         end;
      end loop;
   end findParameters;

   ---------------------------------------------------------------------------
   --  findSection
   --  The first PROGBITS section of the ELF in elfBuf whose first four
   --  bytes are Magic (a .cubit.* section): where it is and how long,
   --  capped one byte over Maximum so an overlong one fails its decoder;
   --  length 0 when there is none.
   ---------------------------------------------------------------------------
   procedure findSection
     (elfSize : Unsigned_64; Magic : Unsigned_32; Maximum : Natural;
      Found_At : out Unsigned_64; Found_Length : out Natural)
   is
      e_shoff : Unsigned_64;
      e_shnum : Unsigned_16;
   begin
      Found_At := 0;
      Found_Length := 0;
      if elfSize < 64 then
         return;
      end if;
      e_shoff := readU64 (40);
      e_shnum := readU16 (60);
      if readU16 (58) /= 64 or else e_shoff = 0 or else e_shnum = 0
        or else e_shoff > elfSize
        or else Unsigned_64 (e_shnum) > (elfSize - e_shoff) / 64
      then
         return;
      end if;
      for i in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 := e_shoff + Unsigned_64 (i) * 64;
            sh_offset : constant Unsigned_64 := readU64 (shBase + 24);
            sh_size   : constant Unsigned_64 := readU64 (shBase + 32);
         begin
            if readU32 (shBase + 4) = SHT_PROGBITS
              and then sh_size >= 4
              and then sh_offset <= elfSize
              and then sh_size <= elfSize - sh_offset
              and then readU32 (sh_offset) = Magic
            then
               Found_At := sh_offset;
               Found_Length := Natural (Unsigned_64'Min (sh_size, Unsigned_64 (Maximum) + 1));
               return;
            end if;
         end;
      end loop;
   end findSection;

   ---------------------------------------------------------------------------
   --  The manifest a child's ELF carries (CCL.Manifests): its declared
   --  startup table (.cubit.startup, CuBit.Startup_Tables) and the
   --  parameters of its requests (.cubit.caps). Declared entry i is request
   --  i; the requests of resource kinds (devices, DMA, scheduling) are in
   --  .cubit.resources are decoded separately for typed named ACPI windows.
   ---------------------------------------------------------------------------
   --  pid now holds an endpoint for a service role with manifest rights
   --  Kept (bit 0 Read, bit 1 Write): a child it launches may ask for that
   --  role with at most those rights (Launch_Attenuation).
   procedure noteService (pid : Process_ID; role : Unsigned_32; Kept : Unsigned_64) is
   begin
      if launchIndex (pid) /= 0 and then role < TRACKED_SERVICE_ROLES then
         Launches.Values (launchIndex (pid)).Services (Natural (role)) := LAtt.With_Endpoint
           (Launches.Values (launchIndex (pid)).Services (Natural (role)),
            LAtt.Rights_Mask (Kept and Unsigned_64 (LAtt.Read_Right + LAtt.Write_Right)));
      end if;
   end noteService;

   --  pid was granted the network scope Item: a child it launches may be
   --  given scopes within it.
   procedure noteNetwork
     (pid : Process_ID; Item : CuBit.Network_Authority.Scope; Tag : Unsigned_64) is
   begin
      if launchIndex (pid) /= 0 then
         declare
            Held : Launch_State renames Launches.Values (launchIndex (pid));
         begin
            if Held.Network_Count < MAXIMUM_HELD_NETWORK then
               Held.Network_Count := Held.Network_Count + 1;
               Held.Network (Held.Network_Count) := Item;
               Held.Network_Tags (Held.Network_Count) := Tag;
            end if;
         end;
      end if;
   end noteNetwork;

   --  The launcher being attenuated for holds a network scope covering
   --  Requested's reach (its action, addresses, ports and name resolution,
   --  not its channel count): the first such, by its netstack tag, or 0.
   --  The child's scope is installed within that grant (NET-001): its
   --  channels are the launcher's, so the chain reserves once, at its root,
   --  and netstack bounds the whole chain by what the root declared.
   function launcherNetworkTag (Requested : CuBit.Network_Authority.Scope) return Unsigned_64 is
   begin
      if launchIndex (attenuateFor) /= 0 then
         declare
            Held : Launch_State renames Launches.Values (launchIndex (attenuateFor));
         begin
            for I in 1 .. Held.Network_Count loop
               if CuBit.Network_Authority.Includes
                    (Held.Network (I),
                     (Requested with delta Connections =>
                        Natural'Min (Requested.Connections, Held.Network (I).Connections)))
               then
                  return Held.Network_Tags (I);
               end if;
            end loop;
         end;
      end if;
      return 0;
   end launcherNetworkTag;

   function launcherNetworkCovers (Requested : CuBit.Network_Authority.Scope) return Boolean is
     (launcherNetworkTag (Requested) /= 0);

   --  Malformed: the image's section headers, its .cubit.caps or its
   --  .cubit.startup cannot be read, or they disagree, so its requests are
   --  unknown. The launch must fail then (never run the program with
   --  whatever was granted so far, or with nothing, as if it had asked for
   --  nothing). An image without sections, or without both sections, asks
   --  for nothing and is not malformed.
   type Manifest_Reading is
     (Manifest_Read, Image_Too_Short, Bad_Section_Header_Size,
      Section_Headers_Outside_Image, Unknown_Manifest_Version, Manifest_Truncated,
      Startup_Table_Missing, Startup_Table_Invalid, Requests_Disagree);
   subtype Manifest_Malformed is Manifest_Reading
     range Image_Too_Short .. Requests_Disagree;

   --  One .cubit.caps request.
   type Caps_Request is record
      Kind   : Unsigned_8 := 0;
      Rights : Unsigned_8 := 0;
      Tier   : Domain_Policy.Role_Tier := Domain_Policy.Standard_Role;
      Param0 : Unsigned_32 := 0;
      Param1 : Unsigned_64 := 0;
      --  A network request's scope, decoded once by readManifest from its
      --  descriptor (Param1) and its .cubit.network entry (Param0, the
      --  ordinal); Denied_Scope for any other kind or an invalid scope.
      Network : CuBit.Network_Authority.Scope := CuBit.Network_Authority.Denied_Scope;
   end record;
   type Caps_Array is array (ST.Entry_Index) of Caps_Request;
   type Request_Map is array (ST.Entry_Index) of ST.Entry_Count;

   --  Every request may be a network request (CuBit.Network_Sections).
   pragma Compile_Time_Error
     (CuBit.Network_Sections.Maximum_Networks /= ST.Maximum_Entries,
      ".cubit.network must hold as many networks as a manifest makes requests");
   type Manifest_View is record
      Declared   : ST.Table := ST.Empty_Table;
      Caps       : Caps_Array;
      Caps_Count : ST.Entry_Count := 0;
      CMOS_Declaration : CMOS_Windows.Declaration;
      --  .cubit.network: each network request's network, by ordinal.
      Networks   : CuBit.Network_Sections.Network_List :=
        [others => CuBit.Net_Address.Unspecified];
      Network_Count : CuBit.Network_Sections.Network_Count := 0;
      --  Declared entry i's request in Caps; 0 for a resource kind.
      Request_Of : Request_Map := [others => 0];
      --  The manifest's first (request-scheduling NAME realtime ...): Budget
      --  microseconds every Period, from .cubit.resources; Period 0: none.
      Scheduling_Budget, Scheduling_Period : Unsigned_64 := 0;
      --  True when the signed manifest requests any raw hardware/kernel
      --  capability (MMIO, I/O ports, IRQ, DMA, Framebuffer, ACPI, firmware,
      --  platform power, VM creation). Any service role registered by such a
      --  process is automatically promoted to TCB_Hardware in Live_Role_Tiers.
      Has_Hardware : Boolean := False;
      --  COMP-001: .cubit.interfaces offers/needs and network capability summary.
      Interfaces       : CuBit.Interface_Declarations.Table;
      Interfaces_Found : Boolean := False;
      Has_Network      : Boolean := False;
   end record;

   --  The startup kinds whose requests are in .cubit.caps.
   function In_Caps (Kind : ST.Capability_Kind) return Boolean is
     (Kind in ST.Endpoint | ST.Notification | ST.Framebuffer | ST.Render | ST.Network
              | ST.Firmware_Snapshot | ST.ACPI_Hardware | ST.Publication
              | ST.Platform_Power | ST.Trace | ST.Test_Console | ST.VM_Create);

   procedure readManifest
     (elfSize : Unsigned_64;
      View    : out Manifest_View;
      reading : out Manifest_Reading)
   is
      e_shoff     : Unsigned_64;
      e_shentsize : Unsigned_16;
      e_shnum     : Unsigned_16;
      Caps_Found, Startup_Found, Network_Found : Boolean := False;
   begin
      View := (others => <>);
      reading := Manifest_Read;
      if elfSize < ELF_HEADER_BYTES then
         reading := Image_Too_Short;
         return;
      end if;
      e_shoff     := readU64 (E_SHOFF_AT);
      e_shentsize := readU16 (E_SHENTSIZE_AT);
      e_shnum     := readU16 (E_SHNUM_AT);
      if e_shentsize /= SECTION_HEADER_BYTES then
         reading := Bad_Section_Header_Size;
         return;
      end if;
      if e_shoff = 0 or else e_shnum = 0 then
         return;
      end if;
      if e_shoff > elfSize
        or else Unsigned_64 (e_shnum) > (elfSize - e_shoff) / SECTION_HEADER_BYTES
      then
         reading := Section_Headers_Outside_Image;
         return;
      end if;

      for i in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 := e_shoff + Unsigned_64 (i) * SECTION_HEADER_BYTES;
            sh_offset : constant Unsigned_64 := readU64 (shBase + SH_OFFSET_AT);
            sh_size   : constant Unsigned_64 := readU64 (shBase + SH_SIZE_AT);
         begin
            if readU32 (shBase + SH_TYPE_AT) = SHT_PROGBITS
              and then sh_size >= CAPS_HEADER_BYTES
              and then sh_offset <= elfSize
              and then sh_size <= elfSize - sh_offset
            then
               if not Caps_Found and then readU32 (sh_offset) = MANIFEST_MAGIC then
                  Caps_Found := True;
                  declare
                     version : constant Unsigned_16 := readU16 (sh_offset + 4);
                     count   : constant Unsigned_16 := readU16 (sh_offset + 6);
                  begin
                     if version /= 1 then
                        reading := Unknown_Manifest_Version;
                        return;
                     end if;
                     if Natural (count) > ST.Maximum_Entries
                       or else sh_size < CAPS_HEADER_BYTES + Unsigned_64 (count) * CAPS_ENTRY_BYTES
                     then
                        reading := Manifest_Truncated;
                        return;
                     end if;
                     View.Caps_Count := Natural (count);
                     for j in 1 .. View.Caps_Count loop
                        declare
                           At_Byte   : constant Unsigned_64 :=
                             sh_offset + CAPS_HEADER_BYTES + Unsigned_64 (j - 1) * CAPS_ENTRY_BYTES;
                           Tier_Byte : constant Unsigned_8 := readU8 (At_Byte + 2);
                           Tier_Val  : constant Domain_Policy.Role_Tier :=
                             (case Tier_Byte is
                                 when 0      => Domain_Policy.Standard_Role,
                                 when 1      => Domain_Policy.Admin_Control,
                                 when 2      => Domain_Policy.TCB_Hardware,
                                 when others => Domain_Policy.TCB_Hardware);
                        begin
                           View.Caps (j) :=
                             (Kind    => readU8 (At_Byte),
                              Rights  => readU8 (At_Byte + 1),
                              Tier    => Tier_Val,
                              Param0  => readU32 (At_Byte + 4),
                              Param1  => readU64 (At_Byte + 8),
                              Network => CuBit.Network_Authority.Denied_Scope);
                        end;
                     end loop;
                  end;
               elsif not Network_Found and then
                 readU32 (sh_offset) = CuBit.Network_Sections.Magic
               then
                  Network_Found := True;
                  if sh_size > CuBit.Network_Sections.Maximum_Bytes then
                     reading := Manifest_Truncated;
                     return;
                  end if;
                  declare
                     package NS renames CuBit.Network_Sections;
                     Length : constant NS.Section_Length := Natural (sh_size);
                     Source : constant NS.Bytes (1 .. Length)
                       with Import, Address => imageBuf + Storage_Offset (sh_offset);
                     --  One read of the image's bytes (single fetch).
                     Copy : constant NS.Bytes (1 .. Length) := Source;
                     Status : NS.Decode_Status;
                     use type NS.Decode_Status;
                  begin
                     NS.Decode (Copy, View.Networks, View.Network_Count, Status);
                     if Status = NS.Bad_Version then
                        reading := Unknown_Manifest_Version;
                        return;
                     elsif Status /= NS.Decoded then
                        reading := Manifest_Truncated;
                        return;
                     end if;
                  end;
               elsif not Startup_Found and then readU32 (sh_offset) = ST.Magic then
                  Startup_Found := True;
                  if sh_size > ST.Maximum_Table_Bytes then
                     reading := Startup_Table_Invalid;
                     return;
                  end if;
                  declare
                     Length : constant ST.Table_Length := Natural (sh_size);
                     Source : constant ST.Bytes (1 .. Length)
                       with Import, Address => imageBuf + Storage_Offset (sh_offset);
                     --  One read of the image's bytes (single fetch).
                     Copy : constant ST.Bytes (1 .. Length) := Source;
                     Outcome : ST.Decode_Result;
                     use type ST.Decode_Result;
                  begin
                     ST.Decode (Copy, View.Declared, Outcome);
                     if Outcome /= ST.Decoded or else not ST.Declaration (View.Declared) then
                        reading := Startup_Table_Invalid;
                        return;
                     end if;
                  end;
               elsif not View.Interfaces_Found
                 and then readU32 (sh_offset) = CuBit.Interface_Declarations.Magic
               then
                  View.Interfaces_Found := True;
                  if sh_size > CuBit.Interface_Declarations.Maximum_Table_Bytes then
                     reading := Startup_Table_Invalid;
                     return;
                  end if;
                  declare
                     package ID renames CuBit.Interface_Declarations;
                     Length  : constant ID.Table_Length := Natural (sh_size);
                     Source  : constant ID.Bytes (1 .. Length)
                       with Import, Address => imageBuf + Storage_Offset (sh_offset);
                     Copy    : constant ID.Bytes (1 .. Length) := Source;
                     Outcome : ID.Decode_Result;
                     use type ID.Decode_Result;
                  begin
                     ID.Decode (Copy, View.Interfaces, Outcome);
                     if Outcome /= ID.Decoded then
                        reading := Startup_Table_Invalid;
                        return;
                     end if;
                  end;
               end if;
            end if;
         end;
      end loop;

      if Caps_Found and then not Startup_Found then
         reading := Startup_Table_Missing;
         return;
      end if;
      --  Entry i of a capability kind is the next .cubit.caps request, and
      --  its kind agrees; every request is some entry's.
      declare
         Next : ST.Entry_Count := 0;
      begin
         for I in 1 .. View.Declared.Count loop
            if In_Caps (View.Declared.Entries (I).Kind) then
               if Next = View.Caps_Count then
                  reading := Requests_Disagree;
                  return;
               end if;
               Next := Next + 1;
               View.Request_Of (I) := Next;
               declare
                  Kind : constant Unsigned_8 := View.Caps (Next).Kind;
               begin
                  if (case View.Declared.Entries (I).Kind is
                        when ST.Endpoint     =>
                          Kind not in REQ_SERVICE
                                      | CuBit.Self_Offers.Manifest_Request
                                      | CuBit.Interface_Declarations.Manifest_Request,
                        when ST.Notification => Kind /= REQ_NOTIFICATION,
                        when ST.Framebuffer  => Kind /= REQ_FRAMEBUFFER,
                        when ST.Render       => Kind /= CuBit.Render_Authority.Manifest_Request,
                        when ST.Network      => Kind /= CuBit.Network_Authority.Manifest_Request,
                        when ST.Firmware_Snapshot =>
                          Kind /= CuBit.Firmware_Snapshot_Authority.Manifest_Request,
                        when ST.ACPI_Hardware =>
                          Kind /= CuBit.ACPI_Hardware_Authority.Manifest_Request,
                        when ST.Publication =>
                          Kind /= CuBit.Publication_Grants.Manifest_Request,
                        when ST.Platform_Power =>
                          Kind /= CuBit.Platform_Power_Authority.Manifest_Request,
                        when ST.Trace =>
                          Kind /= CuBit.Trace_Authority.Manifest_Request,
                        when ST.Test_Console =>
                          Kind /= CuBit.Test_Console_Authority.Manifest_Request,
                        when ST.VM_Create =>
                          Kind /= CuBit.VM_Create_Authority.Manifest_Request,
                        when others          => True)
                  then
                     reading := Requests_Disagree;
                     return;
                  end if;
               end;
            end if;
         end loop;
         if Next /= View.Caps_Count then
            reading := Requests_Disagree;
            return;
         end if;
      end;
      --  The network requests name the .cubit.network entries 0, 1, ...
      --  in order, each exactly once; each scope is decoded here, once.
      declare
         Networks : CuBit.Network_Sections.Network_Count := 0;
         Valid_Scope : Boolean;
      begin
         for J in 1 .. View.Caps_Count loop
            if View.Caps (J).Kind = CuBit.Network_Authority.Manifest_Request then
               if Networks = View.Network_Count
                 or else View.Caps (J).Param0 /= Unsigned_32 (Networks)
               then
                  reading := Requests_Disagree;
                  return;
               end if;
               Networks := Networks + 1;
               CuBit.Network_Authority.Decode
                 (CuBit.Net_Address.Word (View.Networks (Networks), 0),
                  CuBit.Net_Address.Word (View.Networks (Networks), 1),
                  View.Caps (J).Param1, View.Caps (J).Network, Valid_Scope);
            end if;
         end loop;
         if Networks /= View.Network_Count then
            reading := Requests_Disagree;
         end if;
      end;
      --  COMP-001: interface requests name .cubit.interfaces needs 0, 1, ...
      --  in order, each exactly once.
      if reading = Manifest_Read then
         declare
            Need_Ord : CuBit.Interface_Declarations.Need_Count := 0;
         begin
            for J in 1 .. View.Caps_Count loop
               if View.Caps (J).Kind = CuBit.Interface_Declarations.Manifest_Request then
                  if not View.Interfaces_Found
                    or else Need_Ord = View.Interfaces.Need_Total
                    or else View.Caps (J).Param0 /= Unsigned_32 (Need_Ord)
                  then
                     reading := Requests_Disagree;
                     return;
                  end if;
                  Need_Ord := Need_Ord + 1;
               end if;
            end loop;
            if View.Interfaces_Found and then Need_Ord /= View.Interfaces.Need_Total then
               reading := Requests_Disagree;
               return;
            end if;
         end;
      end if;
      -- CMOS is a typed device resource, never a fabricated .caps request.
      -- Copy each canonical section once, after ordinary request-map validation.
      if reading = Manifest_Read and then Startup_Found then
         declare
            package RS renames CCL.Resource_Sections;
            package DS renames CCL.Device_Sections;
            Resource_At, Device_At : Unsigned_64;
            Resource_Length, Device_Length : Natural;
         begin
            findSection (elfSize, RS.MAGIC, RS.MAX_SECTION_BYTES, Resource_At, Resource_Length);
            findSection (elfSize, DS.MAGIC, DS.MAX_SECTION_BYTES, Device_At, Device_Length);
            declare
               Resource_Source : constant RS.Byte_Array (1 .. Resource_Length)
                 with Import, Address => imageBuf + Storage_Offset (Resource_At);
               Device_Source : constant DS.Byte_Array (1 .. Device_Length)
                 with Import, Address => imageBuf + Storage_Offset (Device_At);
               Resource_Copy : constant RS.Byte_Array := Resource_Source;
               Device_Copy : constant DS.Byte_Array := Device_Source;
            begin
               View.CMOS_Declaration := CMOS_Windows.Inspect
                 (View.Declared, Resource_Copy, Device_Copy);
               if Resource_Length >= 1 then
                  declare
                     Plan : RS.Section_Plan;
                     Status : RS.Decode_Status;
                     use type RS.Decode_Status;
                     use type RS.Resource_Kind;
                  begin
                     RS.Decode (Resource_Copy, Plan, Status);
                     if Status = RS.Decoded then
                        for I in 1 .. Plan.Count loop
                           if Plan.Entries (I).Kind = RS.Scheduling then
                              View.Scheduling_Budget := Plan.Entries (I).Amount;
                              View.Scheduling_Period := Plan.Entries (I).Extra;
                              exit;
                           end if;
                        end loop;
                     end if;
                  end;
               end if;
            end;
         end;
      end if;
      if reading = Manifest_Read then
         for I in 1 .. View.Declared.Count loop
            if View.Declared.Entries (I).Kind in
              ST.Framebuffer | ST.Device_Memory | ST.IO_Ports | ST.Interrupt | ST.DMA
              | ST.Firmware_Snapshot | ST.ACPI_Hardware | ST.Platform_Power | ST.VM_Create
            then
               View.Has_Hardware := True;
               exit;
            end if;
         end loop;
         for J in 1 .. View.Caps_Count loop
            if View.Caps (J).Kind = CuBit.Network_Authority.Manifest_Request
              or else (View.Caps (J).Kind = REQ_SERVICE
                       and then (Unsigned_64 (View.Caps (J).Param0) = DRIVER_NETSTACK
                                 or else Unsigned_64 (View.Caps (J).Param0) =
                                           CuBit.TLS_Protocol.Service_Role))
            then
               View.Has_Network := True;
               exit;
            end if;
         end loop;
      end if;
   end readManifest;

   ---------------------------------------------------------------------------
   --  Service providers: an untagged endpoint (Grant kept) to the service
   --  registered for a role, from which procmgr badges or copies its
   --  children's endpoints. Fixed ones come from devmgr's handles; a
   --  registered service procmgr started is reached through its Mailbox;
   --  one devmgr started is asked of devmgr (CuBit.Service_Exchange) and
   --  kept while the same process holds the role.
   ---------------------------------------------------------------------------
   --  The kernel registry's role bound (System_Publications.Maximum_Role).
   Maximum_Role : constant := 127;
   subtype Service_Role is Unsigned_64 range 0 .. Maximum_Role;
   type Provider is record
      Service : CuBit.Handles.Endpoint := H.No_Endpoint;
      --  No_Process: one of devmgr's handles, valid for procmgr's lifetime.
      Holder  : Process_ID := No_Process;
   end record;
   Providers : array (Service_Role) of Provider;

   --  How long a launch waits for the provider of a role procmgr does not
   --  launch itself (devmgr's drivers, the free roles), whose start it does
   --  not see; and how often a waiting launch looks again. Bounded by an
   --  explicit deadline, never forever. A provider procmgr launched is
   --  waited for until its own ready deadline instead (Registrant_Ready_By).
   Registration_Wait_Ms : constant := 1_000;
   Registration_Poll_Ms : constant := 50;

   --  The roles only procmgr lets a program register (registrationAllowed's
   --  identity-gated roles, granted from a manifest's registration
   --  notification). Every process that may provide one is a Registrant.
   --  Other roles' providers may be devmgr's (gpu, input), whose start
   --  procmgr does not see.
   function Launched_Service_Role (Role : Service_Role) return Boolean is
     (Role = DRIVER_LOGSTORE or else Role = DRIVER_DESKTOP or else
      Role = DRIVER_DISPLAY or else Role = DRIVER_CCL_TEST or else
      Role = DRIVER_CLOCK or else Role = CuBit.TLS_Protocol.Service_Role or else
      Role = CuBit.Metric_Protocol.Publisher_Service_Role or else Role = DRIVER_LEXICON or else
      Role = DRIVER_ACPI or else Role = CuBit.Installer_Protocol.Service_Role or else
      Role = CuBit.Startup_Wait_Test.Service_Role or else
      Role = CuBit.Llm_Protocol.Service_Role or else Role = CuBit.Secrets_Protocol.Service_Role or else
      Role = F.Raw_Role (FAP.Provider_Power) or else
      Role = CuBit.File_Picker_Protocol.Service_Role or else
      Role = 54 or else
      Role = CuBit.Snapshot_Protocol.Service_Role or else
      Role = 60 or else
      Role = Unsigned_64 (Domain_Policy.Role_Models) or else
      Role = CuBit.TPM_Protocol.Service_Role or else
      Role = Unsigned_64 (Domain_Policy.Role_Camera) or else
      Role = Unsigned_64 (Domain_Policy.Role_Bluetooth));

   --  BOOT-003.1: On-demand activation state for lexicon.svc. When a client
   --  requests the "lexicon" service and lexicon.svc is not yet running,
   --  procmgr queues an on-demand launch from its main service loop (never
   --  re-entrantly inside Spawn_Attempt) so boot avoids eagerly loading the
   --  23 MiB English lexicon image.
   Pending_On_Demand_Lexicon  : Boolean := False;
   On_Demand_Lexicon_Retry_At : Unsigned_64 := 0;
   On_Demand_Lexicon_Retry_Ms : constant Unsigned_64 := 5_000;

   function Lexicon_In_Backoff (Now : Unsigned_64) return Boolean is
     (On_Demand_Lexicon_Retry_At /= 0 and then Now < On_Demand_Lexicon_Retry_At);

   --  For each launched-service role: the live process procmgr started with
   --  its registration, until that process exits.
   Registrants : array (Service_Role) of Process_ID := [others => No_Process];
   --  And when (monotonic milliseconds) it must have registered by: its
   --  start plus its startup entry's (ready-deadline-ms N). An entry that
   --  declares none has the plan's named ceiling,
   --  CCL.Configurations.MAX_READY_DEADLINE_MS (Launch_Entry's default).
   Registrant_Ready_By : array (Service_Role) of Unsigned_64 := [others => 0];

   --  The ready deadline of a launch the startup plan did not make (OP_LAUNCH,
   --  Start_Child), which cannot say (ready-deadline-ms N): the plan's ceiling.
   Unplanned_Ready_Deadline : constant CCL.Configurations.Ready_Deadline :=
     CCL.Configurations.MAX_READY_DEADLINE_MS;

   ---------------------------------------------------------------------------
   --  Launches waiting for a starting provider (CAP-003). A service entry
   --  whose provider has started but not registered yet does not refuse the
   --  launch: the launch is parked before its child is spawned, the service
   --  loop goes on, and the launch runs once every awaited provider has
   --  registered. A required entry refuses it, typed, when its provider ends
   --  first or misses its deadline; an optional one is then started without.
   --  A required service nothing started provides refuses it at once.
   ---------------------------------------------------------------------------
   type Provider_State is
     (Provider_Registered,   --  resolve the entry now
      Provider_Starting,     --  started, alive, not registered, before its deadline
      No_Provider,           --  nothing procmgr started provides it
      Provider_Exited,       --  the provider awaited ended before registering
      Deadline_Passed);      --  it did not register by its deadline
   subtype Wait_Refusal is Provider_State range No_Provider .. Deadline_Passed;

   --  The refusal's stable name in the log (native enumeration images are
   --  positions), and what it means.
   function Refusal_Name (Why : Wait_Refusal) return String is
     (case Why is
        when No_Provider     => "NO_PROVIDER",
        when Provider_Exited => "PROVIDER_EXITED",
        when Deadline_Passed => "DEADLINE_PASSED");
   function Refusal_Text (Why : Wait_Refusal) return String is
     (case Why is
        when No_Provider     => "no started program provides it",
        when Provider_Exited => "its provider ended before it registered",
        when Deadline_Passed => "its provider did not register by its deadline");

   --  One service entry a parked launch waits for.
   type Awaited_Service is record
      Label    : ST.Name;
      Role     : Service_Role := 0;
      --  The registrant awaited; No_Process for a role procmgr does not
      --  launch, which only its deadline ends.
      Provider : Process_ID := No_Process;
      Deadline : Unsigned_64 := 0;   --  monotonic milliseconds
      Required : Boolean := True;
      Resolved : Boolean := False;
   end record;
   type Awaited_Services is array (ST.Entry_Index range <>) of Awaited_Service;
   type Awaited_Access is access Awaited_Services;
   procedure Free is new Ada.Unchecked_Deallocation (Awaited_Services, Awaited_Access);

   --  The service role a service publication's owner registers
   --  (CuBit.Service_Publication_Catalog.Owner): a launch that asks for the
   --  publication before it is offered waits for that registration.
   function Publication_Owner_Role
     (P : CuBit.Service_Publication_Catalog.Service_Publication) return Service_Role is
     (case P is
        when CuBit.Service_Publication_Catalog.Display_Timing => DRIVER_DESKTOP);

   --  Where Role's provider is now, for a launch about to wait for it.
   procedure classifyProvider
     (Role : Service_Role; Now : Unsigned_64;
      State : out Provider_State; Provider : out Process_ID; Deadline : out Unsigned_64) is
   begin
      Provider := No_Process;
      Deadline := Now;
      --  The launcher endpoint's provider is the launch's requester, there
      --  now or never (Mint_Service): nothing to wait for.
      if Role = CuBit.Launcher_Endpoints.Service_Role
        or else (Valid (Providers (Role).Service) and then Providers (Role).Holder = No_Process)
        or else Registered_Driver (Role) /= No_Process
      then
         State := Provider_Registered;
      elsif Launched_Service_Role (Role) then
         if Registrants (Role) = No_Process then
            State := No_Provider;
         else
            Provider := Registrants (Role);
            Deadline := Registrant_Ready_By (Role);
            State := (if Now >= Deadline then Deadline_Passed else Provider_Starting);
         end if;
      else
         Deadline := Now + Registration_Wait_Ms;
         State := Provider_Starting;
      end if;
   end classifyProvider;

   --  Where an awaited provider is now.
   function awaitedState (Item : Awaited_Service; Now : Unsigned_64) return Provider_State is
     (if Registered_Driver (Item.Role) /= No_Process then Provider_Registered
      elsif Item.Role = DRIVER_LEXICON and then Lexicon_In_Backoff (Now)
      then No_Provider
      elsif Item.Provider /= No_Process and then Registrants (Item.Role) /= Item.Provider
      then Provider_Exited
      elsif Now >= Item.Deadline then Deadline_Passed
      else Provider_Starting);

   --  The role whose service answers a manifest's service request for Role.
   function Provider_Role_Of (Role : Unsigned_64) return Unsigned_64 is
     (if FAP.Has_Policy (F.Role_ID (Role)) then F.Raw_Role (FAP.Provider_Of (F.Role_ID (Role)))
      elsif Role = CuBit.Log_Protocol.Observer_Service_Role
        or else Role = CuBit.Log_Protocol.Control_Service_Role then DRIVER_LOGSTORE
      elsif Role = CuBit.Metric_Protocol.Observer_Service_Role
      then CuBit.Metric_Protocol.Publisher_Service_Role
      elsif Role = CuBit.Process_Observer.Observer_Service_Role
        or else Role = Domain_Control_ABI.Domain_Control_Role
        or else Role = Session_Launch.Launch_Role
        or else Role = Session_Launch.Remote_Launch_Role
        or else Role = CuBit.Launch_Handles.Session_Debug_Role then DRIVER_PROCMGR
      elsif Role = ACPI_PCI_Window_Exchange.Service_Role
        --  GPU-014: devmgr holds the renderer report.
        or else Role = CuBit.Graphics_Report.Observer_Role
        or else Role = CuBit.Graphics_Report.Poster_Role
        or else Role = Unsigned_64 (Domain_Policy.Role_Device_Observer) then DRIVER_DEVMGR
      elsif Role = CuBit.Snapshot_Protocol.Control_Role then CuBit.Snapshot_Protocol.Service_Role
      else Role);

   ---------------------------------------------------------------------------
   --  Whether the launcher being attenuated for holds what this manifest
   --  request asks (Launch_Attenuation): a service role through one
   --  endpoint with every right it asks, or as that role's own registered
   --  provider; an offerable self endpoint; render, when render was
   --  approved for the launcher; a network scope covering the one asked.
   --  Notifications, framebuffer, firmware, hardware and publications are
   --  never passed to a launched child.
   ---------------------------------------------------------------------------
   function launcherHolds
     (reqType : Unsigned_8; Param0 : Unsigned_32; Rights : Unsigned_8; Param1 : Unsigned_64;
      Requested : CuBit.Network_Authority.Scope := CuBit.Network_Authority.Denied_Scope)
     return Boolean
   is
      pragma Unreferenced (Param1);
      Index : constant Launches.Index := launchIndex (attenuateFor);
   begin
      if Index = 0 then
         return False;
      elsif reqType = REQ_SERVICE and then Unsigned_64 (Param0) = CuBit.Launcher_Endpoints.Service_Role then
         --  An endpoint to the launcher itself: what it gives is its own.
         return Rights <= LAtt.Read_Right + LAtt.Write_Right;
      elsif reqType = REQ_SERVICE then
         return Rights <= LAtt.Rights_Mask'Last
           and then LAtt.Service_Held
             ((if Param0 < TRACKED_SERVICE_ROLES
               then Launches.Values (Index).Services (Natural (Param0))
               else LAtt.None_Held),
              --  The provider of a role issues its own endpoint (never a
              --  role another service answers, such as display capture).
              Provider_Role_Of (Unsigned_64 (Param0)) = Unsigned_64 (Param0)
              and then Unsigned_64 (Param0) <= Maximum_Role
              and then Registered_Driver (Unsigned_64 (Param0)) = attenuateFor,
              LAtt.Rights_Mask (Rights));
      elsif reqType = CuBit.Self_Offers.Manifest_Request then
         --  An offerable self endpoint passes on only from a launcher that has one.
         return Launches.Values (Index).Offerable_Self;
      elsif reqType = CuBit.Render_Authority.Manifest_Request then
         return Launches.Values (Index).Render_Approved;
      elsif reqType = CuBit.Network_Authority.Manifest_Request then
         return CuBit.Network_Authority.Valid (Requested) and then launcherNetworkCovers (Requested);
      end if;
      return False;
   end launcherHolds;

   ---------------------------------------------------------------------------
   --  A declared request's kind for Launch-into-S (Session_Launch): what the
   --  session's envelope is checked against.
   ---------------------------------------------------------------------------
   function sessionKind
     (reqType : Unsigned_8; Param0 : Unsigned_32;
      Requested : CuBit.Network_Authority.Scope)
     return Session_Launch.Request_Kind
   is
      package SLK renames Session_Launch;
      Role : constant Unsigned_64 := Unsigned_64 (Param0);
   begin
      if reqType = REQ_SERVICE then
         if Role in SLK.Launch_Role | SLK.Remote_Launch_Role then
            return SLK.Launch_Badge;
         elsif Role = CuBit.Log_Protocol.Observer_Service_Role
           or else Role = CuBit.Log_Protocol.Control_Service_Role
           or else Role = CuBit.Metric_Protocol.Observer_Service_Role
           or else Role = CuBit.Process_Observer.Observer_Service_Role
           --  Debug-observe for the session (DBG-001): observation, within
           --  the session's debug envelope (Handle_Admission).
           or else Role = CuBit.Launch_Handles.Session_Debug_Role
           --  PWR-004: power-sources is read-only observation (no shutdown authority).
           or else Role = F.Raw_Role (FAP.Role_Power_Sources)
           --  Snapshots observer & control (control is still strictly gated by
           --  Startup_Only_Denied to System startup or delegated Admin/Owner zones).
           or else Role = CuBit.Snapshot_Protocol.Observer_Role
           or else Role = CuBit.Snapshot_Protocol.Control_Role
           or else Role = Unsigned_64 (Domain_Policy.Role_Device_Observer)
         then
            return SLK.Observation;
         elsif Role = F.Raw_Role (FAP.Role_Mixer_Control)
           or else Role = F.Raw_Role (FAP.Role_Clock_Control)
           or else Role = F.Raw_Role (FAP.Role_Disk_Install)
           or else Role = CuBit.Installer_Protocol.Service_Role
           or else Role = CuBit.Net_Manager_Control.Service_Role
           or else Role = F.Raw_Role (FAP.Role_Display_Capture)
           or else Role = F.Raw_Role (FAP.Role_Power_Desktop)
           or else Role = F.Raw_Role (FAP.Role_Power_Console)
           or else Role = CuBit.Graphics_Report.Observer_Role
           or else Role = CuBit.Graphics_Report.Poster_Role
           or else Role = F.Raw_Role (FAP.Role_ACPI_Power)
           or else Role = ACPI_PCI_Window_Exchange.Service_Role
           or else Role = Domain_Control_ABI.Domain_Control_Role
           or else FAP.Is_System_Only (F.Role_ID (Role))
         then
            return SLK.Startup_Only_Control;
         end if;
         return SLK.Service;
      elsif reqType = CuBit.Self_Offers.Manifest_Request then
         return SLK.Offerable_Self;
      elsif reqType = CuBit.Interface_Declarations.Manifest_Request then
         return SLK.Service;
      elsif reqType = CuBit.Render_Authority.Manifest_Request then
         return SLK.Render;
      elsif reqType = CuBit.Network_Authority.Manifest_Request then
         return (if CuBit.Network_Authority.Valid (Requested) and then CuBit.Network_Authority.Includes
                   (CuBit.Network_Authority.Broad_Outbound_TCP, Requested)
                 then SLK.Outbound_Network else SLK.Other_Network);
      elsif reqType = REQ_FRAMEBUFFER then
         return SLK.Framebuffer;
      elsif reqType = REQ_NOTIFICATION then
         return SLK.Notification;
      elsif reqType = CuBit.Publication_Grants.Manifest_Request then
         --  Only Desktop's display timing is its own kind (in the user
         --  session's envelope); every other publication stays outside.
         return (if Param0 = CuBit.Service_Publication_Catalog.Code
                                (CuBit.Service_Publication_Catalog.Display_Timing)
                 then SLK.Display_Timing else SLK.Publication);
      end if;
      return SLK.Hardware;
   end sessionKind;

   --  The Launch badge the requester being served holds: the session's, the
   --  remote one, or none. A launched program declaring a Launch badge gets
   --  the same kind its requester holds, so a remote requester's children
   --  keep the remote badge (and any confirmation it comes to need).
   function requesterBadge return Session_Launch.Badge is
     (if attenuateFor = No_Process then Session_Launch.No_Badge
      elsif launcherHolds (REQ_SERVICE, Session_Launch.Launch_Role, LAtt.Read_Right + LAtt.Write_Right, 0)
      then Session_Launch.Session_Badge
      elsif launcherHolds (REQ_SERVICE, Session_Launch.Remote_Launch_Role,
                           LAtt.Read_Right + LAtt.Write_Right, 0)
      then Session_Launch.Remote_Badge
      else Session_Launch.No_Badge);

   --  Whether the launch being served may give this request: within the
   --  user session's envelope for a Launch-into-S (a Launch badge only when
   --  its requester introduces one it holds); within what the supervisor
   --  holds for a supervisor's Start_Child.
   function launchGives
     (reqType : Unsigned_8; Param0 : Unsigned_32; Rights : Unsigned_8; Param1 : Unsigned_64;
      Network : CuBit.Network_Authority.Scope := CuBit.Network_Authority.Denied_Scope)
     return Boolean
   is
      Kind : constant Session_Launch.Request_Kind := sessionKind (reqType, Param0, Network);
      use type Session_Launch.Request_Kind;
   begin
      if not launchSession then
         return launcherHolds (reqType, Param0, Rights, Param1, Network);
      elsif Kind = Session_Launch.Launch_Badge then
         --  Introduced from the requester's own Launch badge, of either kind.
         return Session_Launch."/=" (requesterBadge, Session_Launch.No_Badge)
           and then Rights <= LAtt.Read_Right + LAtt.Write_Right;
      end if;
      return Rights <= Launch_Attenuation.Rights_Mask'Last
        and then Session_Launch.Within
          (Session_Launch.User_Session, Kind, Launch_Attenuation.Rights_Mask (Rights));
   end launchGives;


   --  Say why Program's launch is refused for its required service Label.
   procedure reportWaitRefusal
     (Program : String; Label : ST.Name; Role : Service_Role; Why : Wait_Refusal) is
   begin
      Warnings.Warn
        ("procmgr: launch of " & Program & " refused: required service """ &
         String (Label.Text (1 .. Label.Length)) & """ (role" & Unsigned_64'Image (Role) &
         ") " & Refusal_Name (Why) & ": " & Refusal_Text (Why) & " (CAP-003)");
   end reportWaitRefusal;

   procedure setFixedProviders is
   begin
      Providers (DRIVER_NETSTACK) := (PH.Netstack, No_Process);
      Providers (DRIVER_PROCMGR)  := (PH.Self_Grantable, No_Process);
      Providers (DRIVER_FS)       := (PH.Filesystem, No_Process);
      --  Inspection only: the broker-tagged endpoint never leaves procmgr.
      Providers (DRIVER_DEVMGR)   := (PH.Device_Inspection, No_Process);
      Providers (DRIVER_CONFIG)   := (PH.Config, No_Process);
      if Valid (PH.Mixer) then
         Providers (DRIVER_MIXER) := (PH.Mixer, No_Process);
      end if;
   end setFixedProviders;

   --  The registered provider of Role now, or none; it never waits. A
   --  launch waits for a starting provider before it gets here, parked
   --  (Spawn_Attempt's Await_Providers, resumeParked).
   function providerFor (Role : Service_Role) return CuBit.Handles.Endpoint is
      P : Provider renames Providers (Role);
      Registered : Process_ID := No_Process;
   begin
      if Valid (P.Service) and then P.Holder = No_Process then
         return P.Service;
      end if;
      Registered := Registered_Driver (Role);
      if Registered = No_Process then
         return H.No_Endpoint;
      elsif Valid (P.Service) and then P.Holder = Registered then
         return P.Service;
      end if;
      --  A service procmgr started: its own Mailbox, kept in its record.
      if Valid (mailboxOf (Registered)) then
         return mailboxOf (Registered);
      end if;
      --  A service devmgr started: ask devmgr; drop an older answer first.
      if Valid (P.Service) then
         declare
            Closed : HIPC.Close_Result;
            pragma Unreferenced (Closed);
         begin
            Closed := HIPC.Close (P.Service);
         end;
      end if;
      P := (others => <>);
      declare
         package SX renames CuBit.Service_Exchange;
         Request : Message := NULL_MESSAGE;
         Received : HIPC.Carried;
         Tag : MessageTag;
      begin
         Request.tag := (label => SX.Endpoint_Request, length => SX.Request_Words,
                         protocol => 0, ipc => <>, reserved => 0);
         Request.words (SX.Role_Word) := Role;
         Tag := HIPC.Call_Accepting
           (PH.Device_Manager, Request, CuBit.Messages.Wait_Forever, Received);
         if Tag.label = SX.Reply_OK then
            declare
               Taken : constant HIPC.Accepted_Endpoint := HIPC.Accept_Endpoint (Received);
            begin
               if Taken.OK then
                  P := (Taken.Value, Registered);
               end if;
            end;
         end if;
      end;
      return P.Service;
   end providerFor;

   --  The endpoint of one named provider of Role (a Start_Child binding's
   --  Provider, SUP-001): its Mailbox when procmgr started it, else devmgr's
   --  endpoint to that child (Service_Exchange.Endpoint_Request with the
   --  provider's identity), which Fetched says the caller must close.
   --  Several processes may serve one role (an I2C controller driver per
   --  controller); the registered one is only the last to register.
   function providerProcess
     (Role : Service_Role; Provider : Process_ID; Fetched : out Boolean) return CuBit.Handles.Endpoint
   is
      package SX renames CuBit.Service_Exchange;
      Request : Message := NULL_MESSAGE;
      Received : HIPC.Carried;
      Tag : MessageTag;
   begin
      Fetched := False;
      if Valid (mailboxOf (Provider)) then
         return mailboxOf (Provider);
      end if;
      Request.tag := (label => SX.Endpoint_Request, length => SX.Provider_Request_Words,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words (SX.Role_Word) := Role;
      Request.words (SX.Provider_Word) := To_Word (Provider);
      Tag := HIPC.Call_Accepting
        (PH.Device_Manager, Request, CuBit.Messages.Wait_Forever, Received);
      if Tag.label = SX.Reply_OK then
         declare
            Taken : constant HIPC.Accepted_Endpoint := HIPC.Accept_Endpoint (Received);
         begin
            if Taken.OK then
               Fetched := True;
               return Taken.Value;
            end if;
         end;
      end if;
      declare
         Ignore : constant HIPC.Close_Result := HIPC.Close (Received);
      begin
         return H.No_Endpoint;
      end;
   end providerProcess;

   --  Offer devmgr the endpoint of a service procmgr started, for the roles
   --  devmgr uses (CuBit.Service_Exchange.Available).
   procedure offerToDeviceManager (Role : Service_Role; Service : CuBit.Handles.Endpoint;
                                   Badge : Unsigned_64 := 0) is
      package SX renames CuBit.Service_Exchange;
      Request : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not Valid (Service) then
         return;
      end if;
      Request.tag := (label => SX.Available, length => SX.Request_Words,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words (SX.Role_Word) := Role;
      Tag := HIPC.Call_With
        (PH.Device_Manager, Request, CuBit.Messages.Wait_Forever,
         [1 => HIPC.Copied (if Badge = 0 then Copy (Service, Read_Write_Grant)
                            else Badged (Service, Read_Write_Grant, Badge))], 0).Tag;
      if Tag.label /= SX.Reply_OK then
         debugPrint ("procmgr: devmgr did not take a service endpoint" & LF);
      end if;
   end offerToDeviceManager;

   ---------------------------------------------------------------------------
   --  Late introduction (CuBit.Late_Introduction, ABI-002): the launch
   --  decisions kept for optional service entries whose provider was not
   --  running (CuBit.Introduction_Ledgers), each holder's kept Await call, and the
   --  introductions made when a provider starts.
   ---------------------------------------------------------------------------
   package LI renames CuBit.Late_Introduction;
   package LIL renames CuBit.Introduction_Ledgers;
   use type LIL.Delivery;
   Late : LIL.Ledger := LIL.Empty;
   Late_Replies : array (LIL.Slot) of H.Reply := [others => H.No_Reply];

   --  devmgr is not launched from a manifest: its declaration, until it
   --  is, is this one. It takes logstore's and the desktop's untagged
   --  endpoints, and acpi.svc's badged for the Devices role (devmgr pulls
   --  what acpi.svc's startup observed, CuBit.ACPI_Devices), offered (a
   --  call down to it), each time one starts.
   type Device_Manager_Request is record
      Role, Tag : Unsigned_64;
   end record;
   Device_Manager_Requests : constant array (1 .. 4) of Device_Manager_Request :=
     [(DRIVER_LOGSTORE, 0),
      (DRIVER_DESKTOP, 0),
      (DRIVER_ACPI, F.Raw_Badge (FAP.Badge_Of (FAP.Role_ACPI_Devices))),
      (CuBit.Secrets_Protocol.Service_Role, 0)];
   Device_Manager_Kept : Process_ID := No_Process;

   procedure keepDeviceManagerRequests is
      Holder : constant Process_ID := Registered_Driver (DRIVER_DEVMGR);
      Into : LIL.Slot_Count;
   begin
      if Holder = No_Process or else Holder = Device_Manager_Kept then
         return;
      end if;
      if Device_Manager_Kept /= No_Process then
         LIL.Forget (Late, To_Word (Device_Manager_Kept));
      end if;
      for K in Device_Manager_Requests'Range loop
         LIL.Keep (Late, (Holder => To_Word (Holder), Index => Unsigned_64 (K),
                          Role => Device_Manager_Requests (K).Role, Rights => 0,
                          Tag => Device_Manager_Requests (K).Tag,
                          Way => LIL.Offer, Waiting => False), Into);
      end loop;
      Device_Manager_Kept := Holder;
   end keepDeviceManagerRequests;

   --  What a kept decision mints from its provider's endpoint.
   function lateCopy (D : LIL.Decision; Service : CuBit.Handles.Endpoint) return H.Derivation is
     (if D.Tag /= 0 then Badged (Service, Manifest_Rights (D.Rights), D.Tag)
      else Copy (Service, Manifest_Rights (D.Rights)));

   procedure Note_Late_Refreshable (Holder : Process_ID; D : LIL.Decision) is
      Known : constant Records.Index :=
        (if Holder /= No_Process then Records.Find (Holder) else 0);
   begin
      if Known = 0 or else not Records.Values (Known).Valid then
         return;
      end if;
      if D.Role = Service_Role (Domain_Policy.Role_Bluetooth)
        and then (D.Tag = F.Raw_Badge (FAP.Badge_BT_Admin)
                  or else D.Tag = F.Raw_Badge (FAP.Badge_BT_Observer))
      then
         Records.Values (Known).Bluetooth_Client := True;
         Records.Values (Known).Bluetooth_Rights := D.Rights;
         Records.Values (Known).Bluetooth_Role :=
           (if D.Tag = F.Raw_Badge (FAP.Badge_BT_Admin)
            then FAP.Role_Bluetooth_Admin
            else FAP.Role_Bluetooth_Observer);
         return;
      end if;
      if D.Tag /= 0 then
         return;
      end if;
      if D.Role = DRIVER_DESKTOP then
         Records.Values (Known).Desktop_Client := True;
         Records.Values (Known).Desktop_Rights := D.Rights;
      elsif D.Role = DRIVER_WIFI then
         Records.Values (Known).Wifi_Client := True;
         Records.Values (Known).Wifi_Rights := D.Rights;
      end if;
   end Note_Late_Refreshable;

   function lateAnswer (Label : Unsigned_32) return Message is
     ((tag => (label => Label, length => 0, protocol => 0, ipc => <>, reserved => 0),
       authorityTag => 0, words => [others => 0], senderDomain => <>));

   --  A provider of Role started; Service is its endpoint. Every holder
   --  waiting for one is introduced: devmgr by an offer, a program by the
   --  answer to its kept call (its decision is then used up).
   procedure Ensure_System_Broker_Endpoint
     (Ep      : H.Endpoint;
      Context : String;
      OK      : out Boolean);

   procedure introduceAll (Role : Unsigned_64; Service : CuBit.Handles.Endpoint) is
      use type HIPC.Reply_Outcome;
      S : LIL.Slot_Count;
      From : LIL.Slot := LIL.Slot'First;
   begin
      if not Valid (Service) then
         return;
      end if;
      keepDeviceManagerRequests;
      loop
         S := LIL.Next_For (Late, Role, From);
         exit when S = 0;
         declare
            D : constant LIL.Decision := Late (S);
            Holder : constant Process_ID := From_Word (D.Holder);
         begin
            if D.Way = LIL.Offer then
               offerToDeviceManager (D.Role, Service, D.Tag);
            else
               declare
                  Known     : constant Records.Index := Records.Find (Holder);
                  Broker_OK : Boolean := True;
                  Sent      : HIPC.Reply_Result;
               begin
                  if Known /= 0
                    and then Records.Values (Known).Valid
                    and then Domain_Identities."/="
                               (Records.Values (Known).Domain, Domain_Identities.System_Domain)
                    and then H.Valid (PH.Domain_Authority)
                  then
                     Ensure_System_Broker_Endpoint (Service, "late introduction", Broker_OK);
                  end if;
                  if not Broker_OK then
                     if H.Valid (Late_Replies (S)) then
                        declare
                           Ignore_C : HIPC.Close_Result;
                           pragma Unreferenced (Ignore_C);
                        begin
                           Ignore_C := HIPC.Close (Late_Replies (S));
                        end;
                     end if;
                     Warnings.Warn ("procmgr: late introduction of pid" & Image (Holder) &
                                    " to role" & Unsigned_64'Image (D.Role) & " refused (broker marking)");
                  else
                     Sent := HIPC.Reply_Saved_With
                       (Late_Replies (S), lateAnswer (LI.Introduced), [HIPC.Copied (lateCopy (D, Service))]);
                     if Sent.Outcome = HIPC.Transferred then
                        Note_Late_Refreshable (Holder, D);
                        Warnings.Inform ("procmgr: pid" & Image (Holder) & " introduced late to role" &
                                         Unsigned_64'Image (D.Role) & " (its entry" &
                                         Unsigned_64'Image (D.Index) & ")");
                     else
                        Warnings.Warn ("procmgr: late introduction of pid" & Image (Holder) &
                                       " to role" & Unsigned_64'Image (D.Role) & " not delivered");
                     end if;
                  end if;
                  Late_Replies (S) := H.No_Reply;
                  LIL.Remove (Late, S);
               end;
            end if;
         end;
         exit when S = LIL.Slot'Last;
         From := S + 1;
      end loop;
   end introduceAll;

   --  The roles whose provider procmgr started and that have not registered
   --  yet: introduceRegistered introduces their waiting holders once they
   --  have (after procmgr's own registrar channel to logstore is open, so
   --  logstore names a holder's first records), polled every
   --  Registration_Poll_Ms while any is set, until the provider's ready
   --  deadline.
   Introduce_When_Registered : array (Service_Role) of Boolean := [others => False];

   function introductionsDue return Boolean is
     (for some Due of Introduce_When_Registered => Due);

   procedure introduceRegistered is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      for Role in Introduce_When_Registered'Range loop
         if Introduce_When_Registered (Role) then
            if Registered_Driver (Role) /= No_Process then
               Introduce_When_Registered (Role) := False;
               introduceAll (Role, providerFor (Role));
            elsif Registrants (Role) = No_Process or else Now >= Registrant_Ready_By (Role) then
               --  It ended, or missed its deadline: whoever provides the
               --  role next is introduced instead.
               Introduce_When_Registered (Role) := False;
            end if;
         end if;
      end loop;
   end introduceRegistered;

   --  A holder's Await call (CuBit.Late_Introduction) over its introducer
   --  endpoint: answered now, refused now, or kept until a provider starts.
   procedure handleAwaitIntroduction (Sender : Process_ID; Request : Message) is
      use type HIPC.Reply_Outcome;
      S : LIL.Slot_Count := 0;
      Service : CuBit.Handles.Endpoint;
      Ignore : Unsigned_64;
   begin
      if Request.tag.length = LI.Await_Words and then Sender /= No_Process then
         S := LIL.Find (Late, To_Word (Sender), Request.words (LI.Index_Word));
      end if;
      if S = 0 or else Late (S).Way /= LIL.Saved_Reply then
         Warnings.Warn ("procmgr: pid" & Image (Sender) &
                        " asked to be introduced for an entry it was not started without (refused)");
         Ignore := reply (Sender, lateAnswer (LI.Not_Declared));
         return;
      elsif Late (S).Waiting then
         Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
         return;
      end if;
      --  A registered provider: now. Otherwise when one registers.
      Service := providerFor (Late (S).Role);
      if Valid (Service) and then not Introduce_When_Registered (Late (S).Role) then
         declare
            Known     : constant Records.Index := Records.Find (Sender);
            Broker_OK : Boolean := True;
         begin
            if Known /= 0
              and then Records.Values (Known).Valid
              and then Domain_Identities."/="
                         (Records.Values (Known).Domain, Domain_Identities.System_Domain)
              and then H.Valid (PH.Domain_Authority)
            then
               Ensure_System_Broker_Endpoint (Service, "await introduction", Broker_OK);
            end if;
            if not Broker_OK then
               Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
               LIL.Remove (Late, S);
               return;
            end if;
            declare
               Sent : constant HIPC.Reply_Result :=
                 HIPC.Reply_With
                   (Sender, lateAnswer (LI.Introduced), [HIPC.Copied (lateCopy (Late (S), Service))]);
            begin
               if Sent.Outcome = HIPC.Refused then
                  Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
               else
                  Note_Late_Refreshable (Sender, Late (S));
                  Warnings.Inform ("procmgr: pid" & Image (Sender) & " introduced late to role" &
                                   Unsigned_64'Image (Late (S).Role) & " (its entry" &
                                   Unsigned_64'Image (Late (S).Index) & ", at once)");
               end if;
               LIL.Remove (Late, S);
            end;
         end;
         return;
      end if;
      declare
         Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
      begin
         if Saved.Saved then
            Late_Replies (S) := Saved.Handle;
            LIL.Set_Waiting (Late, S);
         else
            Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
            LIL.Remove (Late, S);
         end if;
      end;
   end handleAwaitIntroduction;

   --  Holder ended: its kept calls end with it, its decisions are dropped.
   procedure forgetLate (Holder : Process_ID) is
      Ignore : HIPC.Close_Result;
   begin
      for S in LIL.Slot loop
         if LIL.Used (Late (S)) and then Late (S).Holder = To_Word (Holder)
           and then H.Valid (Late_Replies (S))
         then
            Ignore := HIPC.Close (Late_Replies (S));
            Late_Replies (S) := H.No_Reply;
         end if;
      end loop;
      if Holder /= No_Process then
         LIL.Forget (Late, To_Word (Holder));
      end if;
   end forgetLate;

   ---------------------------------------------------------------------------
   --  Registration roles: which program may register which role, by its
   --  manifest's notification request. Package identity is self-declared,
   --  so the roles whose holder sees others' secrets also need the trusted
   --  startup plan. Free roles may be requested by any manifest.
   ---------------------------------------------------------------------------
   function registrationAllowed
     (Role : Unsigned_64; Identity : String; systemStartup : Boolean) return Boolean is
   begin
      if Role = DRIVER_KEYBOARD or else Role = DRIVER_MOUSE then
         return True;   --  input publishers and focus consumers
      elsif Role = DRIVER_IPCTEST then
         return True;   --  the IPC regression servers (and log-retire)
      elsif Role = DRIVER_LOGSTORE then
         return Identity = "com.cubit.logstore";
      elsif Role = DRIVER_DESKTOP then
         return Identity = "com.cubit.desktop";
      elsif Role = DRIVER_DISPLAY then
         return Identity = "com.cubit.display";
      elsif Role = DRIVER_CCL_TEST then
         return Identity = "com.cubit.ccl-test-host";
      elsif Role = DRIVER_CLOCK then
         return Identity = "com.cubit.clock";
      elsif Role = CuBit.TLS_Protocol.Service_Role then
         --  An impostor TLS service would see every client's plaintext.
         return systemStartup and then Identity = "com.cubit.tls";
      elsif Role = CuBit.Metric_Protocol.Publisher_Service_Role then
         return systemStartup and then Identity = Metrics_Identity;
      elsif Role = DRIVER_LEXICON then
         --  An impostor would read every text its clients spell-check.
         return systemStartup and then Identity = "com.cubit.lexicon";
      elsif Role = DRIVER_ACPI then
         --  An impostor would answer for the machine's firmware.
         return systemStartup and then Identity = "com.cubit.acpi";
      elsif Role = CuBit.Installer_Protocol.Service_Role then
         --  An impostor would see what is installed where, and refuse it.
         return systemStartup and then Identity = "com.cubit.installer";
      elsif Role = CuBit.Startup_Wait_Test.Service_Role then
         --  Test only (tests/startup-wait): from a test's startup plan.
         return systemStartup and then Identity = "com.cubit.startup-wait-test";
      elsif Role = CuBit.Llm_Protocol.Service_Role then
         --  An impostor would read every prompt, and secrets.svc grants the
         --  API key's use to whoever holds this role.
         return systemStartup and then Identity = "com.cubit.llm";
      elsif Role = CuBit.Secrets_Protocol.Service_Role then
         --  An impostor would receive every secret typed into it.
         return systemStartup and then Identity = "com.cubit.secrets";
      elsif Role = CuBit.Debug_Protocol.Service_Role then
         --  The debugger preview (DBG-001): only its demo targets (Ada and
         --  Rust) may offer themselves to debuggers, so a debugger never
         --  attaches to an impostor.
         return Identity = "com.cubit.debug-demo" or else Identity = "com.cubit.debug-demo-rs";
      elsif Role = F.Raw_Role (FAP.Provider_Power) then
         --  An impostor would take shutdown requests and could ask procmgr
         --  to stop the system (CuBit.System_Stops): the plan's power.svc only.
         return systemStartup and then Identity = "com.cubit.power";
      elsif Role = CuBit.File_Picker_Protocol.Service_Role then
         --  CTX-001: Broker-style file picker ("Powerbox"), System-domain only.
         return systemStartup and then Identity = "com.cubit.file-picker";
      elsif Role = 54 then
         --  Slice C: Hardware security key (PIV/CCID) & TOTP 2FA broker, System-domain only.
         return systemStartup and then Identity = "com.cubit.hwkey";
      elsif Role = CuBit.Snapshot_Protocol.Service_Role then
         --  System Snapshots coordinator (snapshots.svc), System-domain startup only.
         return systemStartup and then Identity = "com.cubit.snapshots";
      elsif Role = 60 then
         --  USB Audio (UAC1/UAC2) & USB MIDI 1.0 stream gateway, System-domain startup only.
         return systemStartup and then Identity = "com.cubit.usb-audio";
      elsif Role = Unsigned_64 (Domain_Policy.Role_Models) then
         --  Typed model broker & pure-Ada neural engine (models.svc), System-domain startup only.
         return systemStartup and then Identity = "com.cubit.models";
      elsif Role = CuBit.TPM_Protocol.Service_Role then
         --  SEC-029.4: Ring-3 TPM 2.0 sealing & NV anti-rollback driver.
         return Identity = "com.cubit-os.tpm";
      elsif Role = Unsigned_64 (Domain_Policy.Role_Camera) then
         --  Capability-confined UVC webcam broker (camera.svc), System-domain startup only.
         return systemStartup and then Identity = "com.cubit.camera";
      elsif Role = Unsigned_64 (Domain_Policy.Role_Bluetooth) then
         --  Native Bluetooth HCI/L2CAP/SDP/A2DP/HID daemon, System-domain startup only.
         return systemStartup and then Identity = "com.cubit.bluetooth";
      end if;
      return False;
   end registrationAllowed;

   ---------------------------------------------------------------------------
   --  Access manifest constants
   ---------------------------------------------------------------------------
   ACCESS_MAGIC : constant Unsigned_32 := 16#43434143#;  -- "CACC" LE
   MAX_ACL      : constant := CuBit.File_Access.Maximum_Entries;
   --  An access entry withheld from a launched child (its launcher does not
   --  cover it): no service is this, so no pass installs it.
   WITHHELD_SCOPE : constant Unsigned_8 := Unsigned_8'Last;

   SANDBOX_NONE       : constant Unsigned_8 := 0;
   SANDBOX_APP_FOLDER : constant Unsigned_8 := 2;

   ---------------------------------------------------------------------------
   --  ensureTLSPolicy
   --  Once tls.svc has registered, keep procmgr's own policy endpoint to it
   --  (a copy of its Mailbox badged Policy_Tag) and lend it elfBuf for scope
   --  lists. False while tls.svc is absent: TLS scopes are then not
   --  installed, so clients are denied, never broadened. A restarted
   --  tls.svc (new PID) is not yet re-bound.
   ---------------------------------------------------------------------------
   function ensureTLSPolicy return Boolean is
      TLS_PID : constant Process_ID :=
        Registered_Driver (CuBit.TLS_Protocol.Service_Role);
      Service : CuBit.Handles.Endpoint;
   begin
      if TLS_Policy_Ready then
         if TLS_PID = TLS_Policy_PID then
            return True;
         end if;
         if Valid (TLS_Policy) then
            declare
               Ignore_Close : constant HIPC.Close_Result := HIPC.Close (TLS_Policy);
               pragma Unreferenced (Ignore_Close);
            begin
               TLS_Policy := H.No_Endpoint;
            end;
         end if;
         TLS_Policy_Ready := False;
         TLS_Policy_PID := No_Process;
      end if;
      if TLS_PID = No_Process then
         return False;
      end if;
      --  Only a tls.svc procmgr started (registration needs its startup).
      Service := mailboxOf (TLS_PID);
      if Valid (Service) and then not Valid (TLS_Policy) then
         TLS_Policy := HC.Derive
           (Badged (Service, H.Read_Write, F.Raw_Badge (FAP.Badge_Of (FAP.Role_TLS_Policy))));
      end if;
      recordAuthority
        (Own_Process, 0, AUTH_SOURCE_KERNEL_BOOTSTRAP, AUTH_REASON_SELF_BOOTSTRAP,
         CAP_TYPE_ENDPOINT, False, Valid (TLS_Policy), Mask (H.Read_Write),
         To_Word (TLS_PID), F.Raw_Badge (FAP.Badge_Of (FAP.Role_TLS_Policy)));
      if not Valid (TLS_Policy) then
         debugPrint ("procmgr: tls policy endpoint unavailable" & LF);
         return False;
      end if;
      if not CuBit.Memory_Loans.Ready (TLS_Scope_Buf) then
         CuBit.Memory_Loans.Create_Mapped (1, TLS_Scope_Buf, TLS_Policy_Ready);
      else
         TLS_Policy_Ready := True;
      end if;
      if TLS_Policy_Ready then
         TLS_Policy_PID := TLS_PID;
      else
         debugPrint ("procmgr: tls policy buffer failed" & LF);
      end if;
      return TLS_Policy_Ready;
   end ensureTLSPolicy;

   ---------------------------------------------------------------------------
   --  ensureMetricsPolicy: as ensureTLSPolicy, for metrics.svc's read scopes
   --  (MET-002). False while metrics.svc is absent: a reader's scopes are then
   --  not installed, so it is refused, never broadened.
   ---------------------------------------------------------------------------
   function ensureMetricsPolicy return Boolean is
      Metrics_PID : constant Process_ID :=
        Registered_Driver (CuBit.Metric_Protocol.Publisher_Service_Role);
      Service : CuBit.Handles.Endpoint;
   begin
      if Metrics_Policy_Ready then
         if Metrics_PID = Metrics_Policy_PID then
            return True;
         end if;
         if Valid (Metrics_Policy) then
            declare
               Ignore_Close : constant HIPC.Close_Result := HIPC.Close (Metrics_Policy);
               pragma Unreferenced (Ignore_Close);
            begin
               Metrics_Policy := H.No_Endpoint;
            end;
         end if;
         Metrics_Policy_Ready := False;
         Metrics_Policy_PID := No_Process;
      end if;
      if Metrics_PID = No_Process then
         return False;
      end if;
      Service := mailboxOf (Metrics_PID);
      if Valid (Service) and then not Valid (Metrics_Policy) then
         Metrics_Policy := HC.Derive (Badged (Service, H.Read_Write, CuBit.Metric_Protocol.Policy_Tag));
      end if;
      if not Valid (Metrics_Policy) then
         debugPrint ("procmgr: metrics policy endpoint unavailable" & LF);
         return False;
      end if;
      if not CuBit.Memory_Loans.Ready (Metrics_Scope_Buf) then
         CuBit.Memory_Loans.Create_Mapped (1, Metrics_Scope_Buf, Metrics_Policy_Ready);
      else
         Metrics_Policy_Ready := True;
      end if;
      if Metrics_Policy_Ready then
         Metrics_Policy_PID := Metrics_PID;
      else
         debugPrint ("procmgr: metrics policy buffer allocation failed" & LF);
      end if;
      return Metrics_Policy_Ready;
   end ensureMetricsPolicy;

   ---------------------------------------------------------------------------
   --  ensureSecretsPolicy: kernel-badged Policy_Tag endpoint to secrets.svc
   --  for attested signed package identities and Scope.Secrets (SEC-029.1).
   ---------------------------------------------------------------------------
   function ensureSecretsPolicy return Boolean is
      Sec_PID : constant Process_ID :=
        Registered_Driver (CuBit.Secrets_Protocol.Service_Role);
      Service : CuBit.Handles.Endpoint;
   begin
      if Secrets_Policy_Ready then
         if Sec_PID = Secrets_Policy_PID then
            return True;
         end if;
         if Valid (Secrets_Policy) then
            declare
               Ignore_Close : constant HIPC.Close_Result := HIPC.Close (Secrets_Policy);
               pragma Unreferenced (Ignore_Close);
            begin
               Secrets_Policy := H.No_Endpoint;
            end;
         end if;
         Secrets_Policy_Ready := False;
         Secrets_Policy_PID := No_Process;
      end if;
      if Sec_PID = No_Process then
         return False;
      end if;
      Service := mailboxOf (Sec_PID);
      if Valid (Service) and then not Valid (Secrets_Policy) then
         Secrets_Policy := HC.Derive
           (Badged (Service, H.Read_Write, F.Raw_Badge (FAP.Badge_Of (FAP.Role_Secrets_Policy))));
      end if;
      if not Valid (Secrets_Policy) then
         debugPrint ("procmgr: secrets policy endpoint unavailable" & LF);
         return False;
      end if;
      if not CuBit.Memory_Loans.Ready (Secrets_Scope_Buf) then
         CuBit.Memory_Loans.Create_Mapped (1, Secrets_Scope_Buf, Secrets_Policy_Ready);
      else
         Secrets_Policy_Ready := True;
      end if;
      if Secrets_Policy_Ready then
         Secrets_Policy_PID := Sec_PID;
      else
         debugPrint ("procmgr: secrets policy buffer allocation failed" & LF);
      end if;
      return Secrets_Policy_Ready;
   end ensureSecretsPolicy;

   Attest_Key_Synced_TLS_PID     : Process_ID := No_Process;
   Attest_Key_Synced_Secrets_PID : Process_ID := No_Process;
   Secrets_Identities_Synced_PID : Process_ID := No_Process;
   Wifi_Secrets_Synced_PID       : Process_ID := No_Process;
   Wifi_Secrets_Policy_PID       : Process_ID := No_Process;

   procedure Sync_Secrets_Identities_If_Ready;
   procedure Sync_Wifi_Secrets_Identity_If_Ready;

   --  SEC-029.7 C1: Sync the per-boot 256-bit FIPS DRBG Login Attestation Key
   --  from secrets.svc (Policy_Tag) into tls.svc (Policy_Tag), keeping ZERO
   --  direct capability between secrets.svc and tls.svc. Re-syncs automatically
   --  if either service restarts under a new PID.
   procedure Sync_Login_Attestation_Key_If_Ready is
      package LHP renames CuBit.Login_Helper_Protocol;
      package SP  renames CuBit.Secrets_Protocol;
      package TP  renames CuBit.TLS_Protocol;
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if not ensureSecretsPolicy or else not ensureTLSPolicy then
         return;
      end if;
      Sync_Secrets_Identities_If_Ready;
      Sync_Wifi_Secrets_Identity_If_Ready;
      if TLS_Policy_PID = Attest_Key_Synced_TLS_PID
        and then Secrets_Policy_PID = Attest_Key_Synced_Secrets_PID
      then
         return;
      end if;

      declare
         type Key_Page is array (0 .. 4_095) of Unsigned_8;
         Sec_Page : Key_Page with Import, Address => Secrets_Scope_Buf.Base;
         TLS_Page : Key_Page with Import, Address => TLS_Scope_Buf.Base;
      begin
         Sec_Page (0 .. LHP.Attest_Key_Bytes - 1) := [others => 0];
         TLS_Page (0 .. LHP.Attest_Key_Bytes - 1) := [others => 0];

         Msg.tag :=
           (label => SP.Export_Login_Attestation_Key_Operation,
            length => 0, protocol => 0, ipc => <>, reserved => 0);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_Policy, Msg, Secrets_Scope_Buf, Writable => True,
            Deadline => Deadline_After (1_000));
         if Tag.label /= REPLY_OK then
            CuBit.Secure_Zero.Wipe_Span (Secrets_Scope_Buf.Base, LHP.Attest_Key_Bytes);
            debugPrint ("procmgr: secrets login attestation key export failed" & LF);
            return;
         end if;

         TLS_Page (0 .. LHP.Attest_Key_Bytes - 1) :=
           Sec_Page (0 .. LHP.Attest_Key_Bytes - 1);
         CuBit.Secure_Zero.Wipe_Span (Secrets_Scope_Buf.Base, LHP.Attest_Key_Bytes);

         Msg := NULL_MESSAGE;
         Msg.tag :=
           (label => TP.Set_Login_Attestation_Key_Operation,
            length => 0, protocol => 0, ipc => <>, reserved => 0);
         Tag := CuBit.Memory_Loans.Call_Lending
           (TLS_Policy, Msg, TLS_Scope_Buf, Writable => False,
            Deadline => Deadline_After (1_000));
         CuBit.Secure_Zero.Wipe_Span (TLS_Scope_Buf.Base, LHP.Attest_Key_Bytes);

         if Tag.label = REPLY_OK then
            Attest_Key_Synced_TLS_PID     := TLS_Policy_PID;
            Attest_Key_Synced_Secrets_PID := Secrets_Policy_PID;
            Warnings.Inform ("procmgr: synced FIPS login loan attestation key (secrets.svc -> tls.svc)");
         else
            debugPrint ("procmgr: tls login attestation key install failed" & LF);
         end if;
      end;
   end Sync_Login_Attestation_Key_If_Ready;

   procedure Push_Process_Secrets_Identity
     (PID               : Process_ID;
      Domain            : Domain_Identities.Domain_Identity;
      Pkg_ID            : String;
      Helper_Proto_Mask : CuBit.Login_Helper_Protocol.Protocol_Mask := 0;
      Bound_Owner_PID   : Process_ID := No_Process)
   is
      LIdx : constant Natural := launchIndex (PID);
      Sc_Cnt : Natural := 0;
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      if PID = No_Process
        or else Pkg_ID'Length not in 1 .. CuBit.Secrets_Protocol.Maximum_Identity_Bytes
        or else not CuBit.Secrets_Protocol.Valid_Identity (Pkg_ID)
        or else not ensureSecretsPolicy
      then
         return;
      end if;
      declare
         Page : array (0 .. 4_095) of Unsigned_8
           with Import, Address => Secrets_Scope_Buf.Base;
      begin
         Page := [others => 0];
         for I in 0 .. Pkg_ID'Length - 1 loop
            Page (I) := Unsigned_8 (Character'Pos (Pkg_ID (Pkg_ID'First + I)));
         end loop;
         --  SEC-029.7 C5(1): Login Helpers NEVER receive Scope.Secrets entries.
         if LIdx /= 0 and then CuBit.Login_Helper_Protocol."=" (Helper_Proto_Mask, 0) then
            declare
               Held : Launch_State renames Launches.Values (LIdx);
            begin
               for H_I in 1 .. Held.Scope_Count loop
                  if Held.Scopes (H_I).Service = SERVICE_SECRETS
                    and then Sc_Cnt < CuBit.Secrets_Protocol.Maximum_Scopes_Per_Process
                    and then Held.Scopes (H_I).Length in 1 .. CuBit.Secrets_Protocol.Maximum_Name_Bytes
                  then
                     declare
                        Base : constant Natural :=
                          CuBit.Secrets_Protocol.Policy_Identity_Bytes
                          + Sc_Cnt * CuBit.Secrets_Protocol.Policy_Scope_Entry_Bytes;
                     begin
                        Page (Base) := Held.Scopes (H_I).Rights;
                        Page (Base + 1) := Unsigned_8 (Held.Scopes (H_I).Length);
                        Page (Base + 2) := Held.Scopes (H_I).Proto_Mask;
                        for K in 0 .. Held.Scopes (H_I).Length - 1 loop
                           Page (Base + 8 + K) :=
                             Unsigned_8 (Character'Pos (Held.Scopes (H_I).Prefix (1 + K)));
                        end loop;
                        Sc_Cnt := Sc_Cnt + 1;
                     end;
                  end if;
               end loop;
            end;
         end if;
         Msg.tag :=
           (label => CuBit.Secrets_Protocol.Set_Process_Identity_Operation,
            length => 4, protocol => 0, ipc => <>, reserved => 0);
         --  When Helper_Proto_Mask /= 0, Login Helpers always have Sc_Cnt = 0
         --  so words (3) carries the procmgr-attested Per_Caller Bound_Owner_PID.
         Msg.words :=
           [To_Word (PID),
            Domain_Identities.To_Word (Domain),
            Unsigned_64 (Pkg_ID'Length)
              or Shift_Left (Unsigned_64 (Helper_Proto_Mask), 8),
            (if CuBit.Login_Helper_Protocol."/=" (Helper_Proto_Mask, 0) then
                (if Bound_Owner_PID /= No_Process then To_Word (Bound_Owner_PID) else 0)
             else
                Unsigned_64 (Sc_Cnt))];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_Policy, Msg, Secrets_Scope_Buf, Writable => False,
            Deadline => Deadline_After (500));
         if Tag.label /= REPLY_OK then
            debugPrint ("procmgr: secrets identity/scope install rejected for " & Pkg_ID & LF);
         end if;
      end;
   end Push_Process_Secrets_Identity;

   --  SEC-029.1 / SEC-029.7: Replay attested package identities and held
   --  Scope.Secrets / Scope.Login_Helper entries for all active processes
   --  whenever secrets.svc registers (or restarts under a new PID), including
   --  services like llm.svc that hold Scope.Login_Helper without a direct
   --  secrets.svc handle and therefore may launch before secrets.svc is ready.
   procedure Sync_Secrets_Identities_If_Ready is
   begin
      if Registrants (CuBit.Secrets_Protocol.Service_Role) = No_Process then
         return;
      end if;
      if not ensureSecretsPolicy then
         return;
      end if;
      if Secrets_Identities_Synced_PID = Secrets_Policy_PID then
         return;
      end if;
      Secrets_Identities_Synced_PID := Secrets_Policy_PID;
      for Slot in Records.Values'Range loop
         if Records.Values (Slot).Valid
           and then Records.Values (Slot).PID /= No_Process
           and then Records.Values (Slot).Identity_Length > 0
         then
            Push_Process_Secrets_Identity
              (Records.Values (Slot).PID,
               Records.Values (Slot).Domain,
               Records.Values (Slot).Identity
                 (1 .. Records.Values (Slot).Identity_Length),
               Helper_Proto_Mask => Records.Values (Slot).Login_Proto_Mask,
               Bound_Owner_PID   => Records.Values (Slot).Login_Bound_Owner);
         end if;
      end loop;
      Sync_Wifi_Secrets_Identity_If_Ready;
   end Sync_Secrets_Identities_If_Ready;

   --  SEC-029: wifi.svc is spawned by devmgr rather than procmgr, so procmgr
   --  attests the kernel-registered DRIVER_WIFI PID directly to secrets.svc
   --  with Scope.Secrets [Read Write_Only] "wifi/*" (and updates cleanly on
   --  live wifi.svc hot-swap or secrets.svc restart).
   procedure Sync_Wifi_Secrets_Identity_If_Ready is
      Wifi_PID : constant Process_ID := Registered_Driver (DRIVER_WIFI);
      Pkg_ID   : constant String := "com.cubit.wifi";
      Pat      : constant String := "wifi/*";
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
   begin
      if Registrants (CuBit.Secrets_Protocol.Service_Role) = No_Process
        or else Wifi_PID = No_Process
        or else not ensureSecretsPolicy
      then
         return;
      end if;
      if Wifi_Secrets_Synced_PID = Wifi_PID
        and then Wifi_Secrets_Policy_PID = Secrets_Policy_PID
      then
         return;
      end if;
      if Wifi_Secrets_Synced_PID /= No_Process
        and then Wifi_Secrets_Synced_PID /= Wifi_PID
        and then Wifi_Secrets_Policy_PID = Secrets_Policy_PID
      then
         declare
            Rev_Msg : Message := NULL_MESSAGE;
            Ignore  : MessageTag;
            pragma Unreferenced (Ignore);
         begin
            Rev_Msg.tag :=
              (label => CuBit.Secrets_Protocol.Revoke_Process_Operation,
               length => 1, protocol => 0, ipc => <>, reserved => 0);
            Rev_Msg.words (0) := To_Word (Wifi_Secrets_Synced_PID);
            Ignore := capCall (Secrets_Policy, Rev_Msg, Deadline_After (200));
         end;
      end if;
      declare
         Page : array (0 .. 4_095) of Unsigned_8
           with Import, Address => Secrets_Scope_Buf.Base;
         Base : constant Natural := CuBit.Secrets_Protocol.Policy_Identity_Bytes;
      begin
         Page := [others => 0];
         for I in 0 .. Pkg_ID'Length - 1 loop
            Page (I) := Unsigned_8 (Character'Pos (Pkg_ID (Pkg_ID'First + I)));
         end loop;
         Page (Base)     := CuBit.Secrets_Protocol.Right_Read or CuBit.Secrets_Protocol.Right_Write_Only;
         Page (Base + 1) := Unsigned_8 (Pat'Length);
         Page (Base + 2) := 0;
         for K in 0 .. Pat'Length - 1 loop
            Page (Base + 8 + K) := Unsigned_8 (Character'Pos (Pat (Pat'First + K)));
         end loop;
         Msg.tag :=
           (label => CuBit.Secrets_Protocol.Set_Process_Identity_Operation,
            length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words :=
           [To_Word (Wifi_PID),
            Domain_Identities.To_Word (Domain_Identities.System_Domain),
            Unsigned_64 (Pkg_ID'Length),
            1];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_Policy, Msg, Secrets_Scope_Buf, Writable => False,
            Deadline => Deadline_After (500));
         if Tag.label = REPLY_OK then
            Wifi_Secrets_Synced_PID := Wifi_PID;
            Wifi_Secrets_Policy_PID := Secrets_Policy_PID;
         else
            debugPrint ("procmgr: secrets identity/scope install rejected for com.cubit.wifi" & LF);
         end if;
      end;
   end Sync_Wifi_Secrets_Identity_If_Ready;

   ---------------------------------------------------------------------------
   --  Delegated places (CuBit.Launch_Grants): how many the launch carries,
   --  and placing them into an OP_SET_ACL batch (72-byte entries: rights,
   --  prefix length, then the prefix: FS_ENTRY_BYTES each) from entry idx. Each must
   --  be covered by a scope the launcher holds (attenuateFor); it is then
   --  recorded as held by the child, which may delegate it in turn. ok is
   --  False, and nothing should be installed, when one is not covered.
   ---------------------------------------------------------------------------
   function delegatedCount return Natural is
     (if pendingGrantBytes = 0 then 0
      else CuBit.Launch_Grants.Count_Of (pendingGrants (1 .. pendingGrantBytes)));

   procedure placeDelegated
     (childPID : Process_ID; batch : System.Address; batchEntries : Natural;
      idx : in out Natural; ok : out Boolean)
   is
      package LG renames CuBit.Launch_Grants;
      grantBuf : array (0 .. batchEntries * FS_ENTRY_BYTES - 1) of Unsigned_8
        with Import, Address => batch;
      position : Positive := LG.Header_Bytes + 1;
      rights : Unsigned_8;
      first, last : Positive;
   begin
      ok := True;
      if pendingGrantBytes = 0 or else launchIndex (attenuateFor) = 0 then
         ok := pendingGrantBytes = 0;
         return;
      end if;
      for g in 1 .. delegatedCount loop
         LG.Next (pendingGrants (1 .. pendingGrantBytes), position, rights, first, last);
         declare
            name : constant String :=
              [for k in first .. last => Character'Val (pendingGrants (k))];
            Launcher : Launch_State renames Launches.Values (launchIndex (attenuateFor));
            covered : Boolean := False;
         begin
            for h in 1 .. Launcher.Scope_Count loop
               covered := covered or else LAuth.Scope_Covered
                 (Launcher.Scopes (h).Service, Launcher.Scopes (h).Rights,
                  Launcher.Scopes (h).Prefix (1 .. Launcher.Scopes (h).Length),
                  SERVICE_FS, rights, name);
            end loop;
            if not covered or else idx >= batchEntries then
               --  A logstore line: the launcher hears only Not_Granted.
               Warnings.Warn ("procmgr: launch refused: its launcher does not hold the delegated place " & name);
               attenuationRefused := True;
               ok := False;
               return;
            end if;
            grantBuf (idx * FS_ENTRY_BYTES) := rights;
            grantBuf (idx * FS_ENTRY_BYTES + 1) := Unsigned_8 (name'Length mod 256);
            grantBuf (idx * FS_ENTRY_BYTES + 2) := Unsigned_8 (name'Length / 256);
            for c in name'Range loop
               grantBuf (idx * FS_ENTRY_BYTES + FS_PREFIX_AT + (c - name'First)) :=
                 Character'Pos (name (c));
            end loop;
            idx := idx + 1;
            if launchIndex (childPID) /= 0 then
               declare
                  Held : Launch_State renames Launches.Values (launchIndex (childPID));
                  prefix : String (1 .. LAuth.Maximum_Prefix_Bytes) := [others => ' '];
               begin
                  prefix (1 .. name'Length) := name;
                  Add_Held_Scope
                    (Held,
                     (Service => SERVICE_FS, Rights => rights, Proto_Mask => 0,
                      Length => name'Length, Prefix => prefix,
                      Delegated => True));
               end;
            end if;
         end;
      end loop;
   end placeDelegated;

   ---------------------------------------------------------------------------
   --  Trust Domain state, @home home registry & monotonic launch context
   ---------------------------------------------------------------------------
   package Dom renames CuBit.Handles.Domains;
   package DI  renames Domain_Identities;
   package DCA renames Domain_Control_ABI;
   package DCI renames CuBit.Domain_Control_IPC;
   package DP  renames Domain_Policy;
   package DR  renames Domain_Registry;

   Domains_State       : DR.Registry;
   Secrets_Synced      : Boolean := False;
   Models_Synced       : Boolean := False;
   pendingTargetDomain : DI.Domain_Identity := DI.No_Domain;
   pendingCallerDomain : DI.Domain_Identity := DI.No_Domain;

   ---------------------------------------------------------------------------
   --  COMP-001: Interface Catalog & On-Demand Component Activation Pool
   ---------------------------------------------------------------------------
   package ID   renames CuBit.Interface_Declarations;
   package IA   renames CuBit.Interface_Activation;
   package IC   renames Interface_Catalog;
   package ATab renames Activation_Table;

   On_Demand_Catalog : IC.Catalog;
   On_Demand_Pool    : ATab.Pool;
   Catalog_Scanned   : Boolean := False;

   --  COMP-001.4: Activation telemetry counters exported via OP_INTERFACE_QUERY.
   Act_Spawns      : Unsigned_64 := 0;
   Act_Promotions  : Unsigned_64 := 0;
   Act_Demotions   : Unsigned_64 := 0;
   Act_Idle_Reaps  : Unsigned_64 := 0;
   Act_Force_Reaps : Unsigned_64 := 0;
   Act_Evictions   : Unsigned_64 := 0;
   Act_Faults      : Unsigned_64 := 0;

   Query_Catalog_Entry      : constant Unsigned_64 := 3;
   Query_Activation_Metrics : constant Unsigned_64 := 4;

   --  Per-spawn modifiers set exclusively by spawnOnDemandProvider and cleared
   --  immediately upon return from spawnByName.
   pendingStripNetwork       : Boolean := False;
   pendingHeadlessActivation : Boolean := False;
   pendingPureWorker         : Boolean := False;
   pendingLoginHelper        : Boolean := False;
   pendingLoginProtoMask     : CuBit.Login_Helper_Protocol.Protocol_Mask := 0;
   pendingLoginBoundOwner    : Process_ID := No_Process;
   pendingActivationDepth    : Natural := 0;

   type Provider_Program_Name is record
      Length : Natural range 0 .. 128 := 0;
      Text   : String (1 .. 128) := [others => ' '];
   end record;
   Provider_Programs : array (IC.Component_Index) of Provider_Program_Name;

   --  Dedicated 16 KiB loan for fast header-only ELF scanning (never touches elfBuf).
   Catalog_Read_Buf   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Catalog_Read_Ready : Boolean := False;

   --  Async single-flight waiters parked while an on-demand provider is spawning.
   Max_Bind_Waiters : constant := 32;
   type Bind_Waiter is record
      Active     : Boolean := False;
      Slot_Idx   : ATab.Slot_Index := 1;
      Caller_PID : Process_ID := No_Process;
      Reply      : H.Reply := H.No_Reply;
   end record;
   Bind_Waiters : array (1 .. Max_Bind_Waiters) of Bind_Waiter;

   function Is_Domain_Offline (Dom : DI.Domain_Identity) return Boolean is
      use type DP.Network_Profile;
      Found : Boolean := False;
      Rec   : DR.Domain_Record;
   begin
      if Dom = DI.No_Domain or else Dom = DI.System_Domain then
         return False;
      end if;
      DR.Lookup (Domains_State, Dom, Found, Rec);
      return Found and then Rec.Spec.Envelope.Network.Profile = DP.No_Network;
   end Is_Domain_Offline;

   function Sanitize_Identity (Raw : String) return ID.Interface_Name is
      Out_Name : ID.Interface_Name;
      N        : Natural := 0;
   begin
      for C of Raw loop
         exit when N = ID.Maximum_Name_Bytes;
         if ID.Interface_Character (C) then
            N := N + 1;
            Out_Name.Text (N) := C;
         elsif C = '/' or else C = ' ' then
            N := N + 1;
            Out_Name.Text (N) := '.';
         end if;
      end loop;
      Out_Name.Length := N;
      return Out_Name;
   end Sanitize_Identity;

   procedure Register_Catalog_Entry
     (Pkg_Name  : String;
      File_Name : String;
      Decls     : ID.Table;
      Has_Net   : Boolean)
   is
      use type IC.Register_Status;
      Comp   : IC.Component_Entry;
      Status : IC.Register_Status;
      Ident  : constant String := (if Pkg_Name'Length > 0 then Pkg_Name else File_Name);
   begin
      if Decls.Offer_Total = 0 or else not ID.Valid_Table (Decls) then
         return;
      end if;
      Comp.Identity := Sanitize_Identity (Ident);
      if not ID.Valid_Interface_Name (Comp.Identity) then
         return;
      end if;
      Comp.Has_Network := Has_Net;
      Comp.Decls := Decls;
      IC.Register_Component (On_Demand_Catalog, Comp, Status);
      if Status = IC.Registered then
         declare
            Idx : constant IC.Component_Index := On_Demand_Catalog.Count;
            Len : constant Natural := Natural'Min (File_Name'Length, Provider_Programs (Idx).Text'Length);
         begin
            Provider_Programs (Idx).Length := Len;
            Provider_Programs (Idx).Text (1 .. Len) := File_Name (File_Name'First .. File_Name'First + Len - 1);
         end;
         debugPrint ("procmgr: interface catalog registered " & File_Name &
                     " (" & Natural'Image (Decls.Offer_Total) & " offer(s))" & LF);
      end if;
   end Register_Catalog_Entry;

   --  Policy-configured Principal Claims floor for Admin_Control delegation
   --  (`trust.policy` in config.svc; defaults to Password_Admin_Policy so a
   --  machine owner without a hardware key can administer their machine).
   System_Auth_Floor   : DP.Admin_Auth_Policy := DP.Password_Admin_Policy;

   --  Dynamic runtime Role_Tier table seeded from CCL.Service_Roles at boot
   --  and monotonically raised whenever a registered provider declares a
   --  higher Role_Tier or raw hardware capabilities in its signed manifest.
   type Role_Tier_Map is array (DP.Service_Role_Index) of DP.Role_Tier;
   Live_Role_Tiers     : Role_Tier_Map := [others => DP.Standard_Role];

   --  Config-driven shared read-only asset places (`trust.system-ro`) and
   --  per-principal spawn templates (`trust.zone.*` with `template => true`).
   Max_System_RO_Bytes : constant := 512;
   System_RO_Places    : String (1 .. Max_System_RO_Bytes) := [others => ' '];
   System_RO_Len       : Natural range 0 .. Max_System_RO_Bytes := 0;

   Default_Zone_Home     : String (1 .. 128) := [others => ' '];
   Default_Zone_Home_Len : Natural range 0 .. 128 := 0;

   Max_Template_Places : constant := 256;
   type Principal_Template_Record is record
      Loaded     : Boolean := False;
      Spec       : DP.Domain_Spec;
      Accent_RGB : Unsigned_32 := DR.Accent_User;
      Label      : String (1 .. 32) := [others => ' '];
      Label_Len  : Natural range 0 .. 32 := 0;
      Home       : String (1 .. 128) := [others => ' '];
      Home_Len   : Natural range 0 .. 128 := 0;
      Extra_RW   : String (1 .. Max_Template_Places) := [others => ' '];
      RW_Len     : Natural range 0 .. Max_Template_Places := 0;
      Extra_RO   : String (1 .. Max_Template_Places) := [others => ' '];
      RO_Len     : Natural range 0 .. Max_Template_Places := 0;
   end record;
   Principal_Templates : array (DP.Principal_Kind) of Principal_Template_Record;

   Max_Zone_Home_Bytes : constant := 128;
   type Zone_Home_Entry is record
      Used      : Boolean := False;
      Auto_Reap : Boolean := False;
      Domain    : DI.Domain_Identity := DI.No_Domain;
      Prefix    : String (1 .. Max_Zone_Home_Bytes) := [others => ' '];
      Length    : Natural range 0 .. Max_Zone_Home_Bytes := 0;
   end record;
   Domain_Homes : array (DR.Domain_Index) of Zone_Home_Entry;

   procedure Set_Domain_Home (Id : DI.Domain_Identity; Prefix : String) is
      Free_Slot : Natural := 0;
      Len       : constant Natural := Natural'Min (Prefix'Length, Max_Zone_Home_Bytes);
   begin
      if Id = DI.No_Domain or else Id = DI.System_Domain or else Len = 0 then
         return;
      end if;
      for I in Domain_Homes'Range loop
         if Domain_Homes (I).Used and then Domain_Homes (I).Domain = Id then
            Domain_Homes (I).Prefix := [others => ' '];
            Domain_Homes (I).Prefix (1 .. Len) := Prefix (Prefix'First .. Prefix'First + Len - 1);
            Domain_Homes (I).Length := Len;
            return;
         elsif not Domain_Homes (I).Used and then Free_Slot = 0 then
            Free_Slot := I;
         end if;
      end loop;
      if Free_Slot /= 0 then
         Domain_Homes (Free_Slot).Used := True;
         Domain_Homes (Free_Slot).Auto_Reap := False;
         Domain_Homes (Free_Slot).Domain := Id;
         Domain_Homes (Free_Slot).Prefix := [others => ' '];
         Domain_Homes (Free_Slot).Prefix (1 .. Len) := Prefix (Prefix'First .. Prefix'First + Len - 1);
         Domain_Homes (Free_Slot).Length := Len;
      end if;
   end Set_Domain_Home;

   procedure Mark_Domain_Auto_Reap (Id : DI.Domain_Identity) is
      Free_Slot : Natural := 0;
   begin
      if Id = DI.No_Domain or else Id = DI.System_Domain then
         return;
      end if;
      for I in Domain_Homes'Range loop
         if Domain_Homes (I).Used and then Domain_Homes (I).Domain = Id then
            Domain_Homes (I).Auto_Reap := True;
            return;
         elsif not Domain_Homes (I).Used and then Free_Slot = 0 then
            Free_Slot := I;
         end if;
      end loop;
      if Free_Slot /= 0 then
         Domain_Homes (Free_Slot).Used := True;
         Domain_Homes (Free_Slot).Auto_Reap := True;
         Domain_Homes (Free_Slot).Domain := Id;
         Domain_Homes (Free_Slot).Prefix := [others => ' '];
         Domain_Homes (Free_Slot).Length := 0;
      end if;
   end Mark_Domain_Auto_Reap;

   function Is_Domain_Auto_Reap (Id : DI.Domain_Identity) return Boolean is
   begin
      if Id = DI.No_Domain or else Id = DI.System_Domain then
         return False;
      end if;
      for I in Domain_Homes'Range loop
         if Domain_Homes (I).Used and then Domain_Homes (I).Domain = Id then
            return Domain_Homes (I).Auto_Reap;
         end if;
      end loop;
      return False;
   end Is_Domain_Auto_Reap;

   function Zone_Slug_Of (S : String) return String is
      Out_Buf : String (1 .. S'Length) := [others => '-'];
      Out_Len : Natural := 0;
   begin
      for C of S loop
         if C in 'a' .. 'z' | '0' .. '9' then
            Out_Len := Out_Len + 1;
            Out_Buf (Out_Len) := C;
         elsif C in 'A' .. 'Z' then
            Out_Len := Out_Len + 1;
            Out_Buf (Out_Len) := Character'Val (Character'Pos (C) + 32);
         elsif C in ' ' | '-' | '_' | '.' and then Out_Len > 0
           and then Out_Buf (Out_Len) /= '-'
         then
            Out_Len := Out_Len + 1;
            Out_Buf (Out_Len) := '-';
         end if;
      end loop;
      if Out_Len = 0 then
         return "zone";
      end if;
      return Out_Buf (1 .. Out_Len);
   end Zone_Slug_Of;

   procedure Clear_Domain_Home (Id : DI.Domain_Identity) is
   begin
      for I in Domain_Homes'Range loop
         if Domain_Homes (I).Used and then Domain_Homes (I).Domain = Id then
            Domain_Homes (I) := (others => <>);
         end if;
      end loop;
   end Clear_Domain_Home;

   function Domain_Home_Of (Id : DI.Domain_Identity) return String is
   begin
      for I in Domain_Homes'Range loop
         if Domain_Homes (I).Used and then Domain_Homes (I).Domain = Id then
            return Domain_Homes (I).Prefix (1 .. Domain_Homes (I).Length);
         end if;
      end loop;
      return "";
   end Domain_Home_Of;

   function Domain_Home_In_Use (Prefix : String) return Boolean is
   begin
      if Prefix'Length = 0 then
         return False;
      end if;
      for I in Domain_Homes'Range loop
         if Domain_Homes (I).Used
           and then Domain_Homes (I).Length = Prefix'Length
           and then Domain_Homes (I).Prefix (1 .. Domain_Homes (I).Length) = Prefix
         then
            return True;
         end if;
      end loop;
      return False;
   end Domain_Home_In_Use;

   --  Ensure a Trust Zone's canonical directory tree (e.g. @system/domains/work)
   --  exists on the writable @system volume so Files, Text, and CCL Console open
   --  directly into a working Zone home folder.
   procedure FS_Ensure_Dir (Path : String) is
      Msg    : Message := NULL_MESSAGE;
      Ignore : MessageTag;
      pragma Unreferenced (Ignore);
   begin
      if Path'Length = 0 or else Path'Length > 256
        or else not Valid (PH.Filesystem)
        or else System."=" (FS_Buf.Base, System.Null_Address)
      then
         return;
      end if;
      declare
         Dst : String (1 .. Path'Length) with Import, Address => FS_Buf.Base;
      begin
         Dst := Path;
      end;
      Msg.tag := (label => CuBit.Filesystems.OP_MKDIR, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => 0, 1 => Unsigned_64 (Path'Length), 2 => 0, 3 => 0];
      Ignore := CuBit.Memory_Loans.Call_Lending
        (PH.Filesystem, Msg, FS_Buf, Writable => False,
         Deadline => Deadline_After (1_000));
   end FS_Ensure_Dir;

   procedure FS_Ensure_Path_Tree (Path : String) is
      First_Slash : Natural := 0;
   begin
      if Path'Length = 0 or else Path'Length > 256 then
         return;
      end if;
      for I in Path'Range loop
         if Path (I) = '/' then
            if First_Slash = 0 then
               First_Slash := I;
            elsif I > First_Slash + 1 then
               FS_Ensure_Dir (Path (Path'First .. I - 1));
            end if;
         end if;
      end loop;
      FS_Ensure_Dir (Path);
   end FS_Ensure_Path_Tree;

   procedure Ensure_Zone_Home_Dir (Id : DI.Domain_Identity) is
      Home  : constant String := Domain_Home_Of (Id);
      Found : Boolean;
      Rec   : DR.Domain_Record;
   begin
      if Home'Length = 0 then
         return;
      end if;
      FS_Ensure_Path_Tree (Home);
      DR.Lookup (Domains_State, Id, Found, Rec);
      if Found
        and then not Rec.Spec.Envelope.Storage.Ephemeral
        and then not Is_Domain_Auto_Reap (Id)
      then
         FS_Ensure_Dir (Home & "/Documents");
         FS_Ensure_Dir (Home & "/Downloads");
         FS_Ensure_Dir (Home & "/Pictures");
         FS_Ensure_Dir (Home & "/Screenshots");
         FS_Ensure_Dir (Home & "/Music");
         FS_Ensure_Dir (Home & "/Recordings");
      end if;
   end Ensure_Zone_Home_Dir;

   procedure Push_Broker_Ceilings
     (Id                  : DI.Domain_Identity;
      Spec                : DP.Domain_Spec;
      Storage_Prefix      : String;
      Extra_RW            : String := "";
      Extra_RO            : String := "";
      Include_Personal_RO : Boolean := False);

   procedure Broadcast_Domain_Lifecycle
     (Op : Unsigned_32;
      Id : DI.Domain_Identity);

   procedure Sync_Models_Broker_If_Ready;

   --  Single System-service broker grant funnel: every shared System_Domain
   --  service endpoint handed to a non-System Trust Domain MUST be marked
   --  Broker_Endpoint (never Create_Bridge) and its Domain_ABI.Outcome MUST be
   --  checked loudly (never silently ignored via pragma Unreferenced).
   procedure Ensure_System_Broker_Endpoint
     (Ep      : H.Endpoint;
      Context : String;
      OK      : out Boolean)
   is
      use type Domain_ABI.Outcome;
      Res : Domain_ABI.Outcome;
   begin
      if not H.Valid (PH.Domain_Authority) then
         OK := True;
         return;
      end if;
      if not Valid (Ep) then
         Warnings.Warn ("procmgr: Mark_Broker skipped (" & Context & "): invalid endpoint handle");
         OK := False;
         return;
      end if;
      Res := Dom.Mark_Broker (PH.Domain_Authority, Ep);
      if Res /= Domain_ABI.Done then
         Warnings.Warn
           ("procmgr: Mark_Broker failed (" & Context & "): " &
            Domain_ABI.Outcome'Image (Res));
         OK := False;
      else
         OK := True;
      end if;
   end Ensure_System_Broker_Endpoint;

   --  HOTSWAP-001.4: A running GUI client whose desktop.svc died during a
   --  hot-swap asks over its badged introducer endpoint for the current
   --  DRIVER_DESKTOP endpoint. Only processes granted an untagged
   --  DRIVER_DESKTOP endpoint at launch are admitted; while a replacement
   --  desktop.svc is still starting or adopting its capsule, procmgr answers
   --  LI.Withdrawn so the client retries cleanly.
   procedure handleRefreshDesktop (Sender : Process_ID; Request : Message) is
      use type HIPC.Reply_Outcome;
      Known     : constant Records.Index := Records.Find (Sender);
      Service   : CuBit.Handles.Endpoint;
      Broker_OK : Boolean := True;
      Ignore    : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Request.tag.length /= LI.Refresh_Desktop_Words
        or else Sender = No_Process
        or else Known = 0
        or else not Records.Values (Known).Valid
        or else not Records.Values (Known).Desktop_Client
      then
         Ignore := reply (Sender, lateAnswer (LI.Not_Declared));
         return;
      end if;
      Service := providerFor (DRIVER_DESKTOP);
      if Registered_Driver (DRIVER_DESKTOP) = No_Process
        or else not Valid (Service)
        or else Introduce_When_Registered (DRIVER_DESKTOP)
      then
         Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
         return;
      end if;
      if Domain_Identities."/=" (Records.Values (Known).Domain, Domain_Identities.System_Domain)
        and then H.Valid (PH.Domain_Authority)
      then
         Ensure_System_Broker_Endpoint (Service, "desktop refresh", Broker_OK);
         if not Broker_OK then
            Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
            return;
         end if;
      end if;
      declare
         Kept : constant H.Rights := Manifest_Rights (Records.Values (Known).Desktop_Rights);
         Sent : constant HIPC.Reply_Result :=
           HIPC.Reply_With (Sender, lateAnswer (LI.Introduced), [HIPC.Copied (Copy (Service, Kept))]);
      begin
         if Sent.Outcome = HIPC.Refused then
            Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
         end if;
      end;
   end handleRefreshDesktop;

   --  A running client (such as desktop.svc or ccl-console) whose wifi.svc
   --  endpoint died during a live wifi.svc hot-swap asks over its badged
   --  introducer endpoint for the current DRIVER_WIFI endpoint. Only
   --  processes granted an untagged DRIVER_WIFI endpoint at launch are
   --  admitted; while wifi.svc is mid-swap, procmgr answers LI.Withdrawn.
   procedure handleRefreshWifi (Sender : Process_ID; Request : Message) is
      use type HIPC.Reply_Outcome;
      Known     : constant Records.Index := Records.Find (Sender);
      Service   : CuBit.Handles.Endpoint;
      Broker_OK : Boolean := True;
      Ignore    : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Request.tag.length /= LI.Refresh_Wifi_Words
        or else Sender = No_Process
        or else Known = 0
        or else not Records.Values (Known).Valid
        or else not Records.Values (Known).Wifi_Client
      then
         Ignore := reply (Sender, lateAnswer (LI.Not_Declared));
         return;
      end if;
      Service := providerFor (DRIVER_WIFI);
      if Registered_Driver (DRIVER_WIFI) = No_Process
        or else not Valid (Service)
      then
         Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
         return;
      end if;
      if Domain_Identities."/=" (Records.Values (Known).Domain, Domain_Identities.System_Domain)
        and then H.Valid (PH.Domain_Authority)
      then
         Ensure_System_Broker_Endpoint (Service, "wifi refresh", Broker_OK);
         if not Broker_OK then
            Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
            return;
         end if;
      end if;
      declare
         Kept : constant H.Rights := Manifest_Rights (Records.Values (Known).Wifi_Rights);
         Sent : constant HIPC.Reply_Result :=
           HIPC.Reply_With (Sender, lateAnswer (LI.Introduced), [HIPC.Copied (Copy (Service, Kept))]);
      begin
         if Sent.Outcome = HIPC.Refused then
            Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
         end if;
      end;
   end handleRefreshWifi;

   procedure handleRefreshBluetooth (Sender : Process_ID; Request : Message) is
      use type HIPC.Reply_Outcome;
      Known     : constant Records.Index := Records.Find (Sender);
      BT_Role   : constant Service_Role := Service_Role (Domain_Policy.Role_Bluetooth);
      Service   : CuBit.Handles.Endpoint;
      Broker_OK : Boolean := True;
      Ignore    : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if Request.tag.length /= LI.Refresh_Bluetooth_Words
        or else Sender = No_Process
        or else Known = 0
        or else not Records.Values (Known).Valid
        or else not Records.Values (Known).Bluetooth_Client
      then
         Ignore := reply (Sender, lateAnswer (LI.Not_Declared));
         return;
      end if;
      Service := providerFor (BT_Role);
      if Registered_Driver (BT_Role) = No_Process
        or else not Valid (Service)
      then
         Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
         return;
      end if;
      if Domain_Identities."/=" (Records.Values (Known).Domain, Domain_Identities.System_Domain)
        and then H.Valid (PH.Domain_Authority)
      then
         Ensure_System_Broker_Endpoint (Service, "bluetooth refresh", Broker_OK);
         if not Broker_OK then
            Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
            return;
         end if;
      end if;
      declare
         Kept       : constant H.Rights := Manifest_Rights (Records.Values (Known).Bluetooth_Rights);
         BT_Role_ID : constant F.Role_ID := Records.Values (Known).Bluetooth_Role;
      begin
         if not FAP.Is_Bluetooth_Role (BT_Role_ID) then
            Ignore := reply (Sender, lateAnswer (LI.Not_Declared));
            return;
         end if;
         declare
            BT_Tag : constant Unsigned_64 := F.Raw_Badge (FAP.Badge_Of (BT_Role_ID));
            Sent   : constant HIPC.Reply_Result :=
              HIPC.Reply_With (Sender, lateAnswer (LI.Introduced), [HIPC.Copied (Badged (Service, Kept, BT_Tag))]);
         begin
            if Sent.Outcome = HIPC.Refused then
               Ignore := reply (Sender, lateAnswer (LI.Withdrawn));
            end if;
         end;
      end;
   end handleRefreshBluetooth;

   --  Resolve logical "@home" / "@home/<subpath>" manifest scopes against the
   --  target Trust Domain's canonical home root (CTX-003.1/2). Only
   --  System_Domain maps @home to @system; any non-System domain with an empty
   --  home fails closed (""), which Valid_Path rejects (SEC-027.2).
   function Resolve_Home_Prefix
     (Raw    : String;
      Target : DI.Domain_Identity) return String
   is
      Home : constant String := Domain_Home_Of (Target);
      function Trim_Trailing_Slash (S : String) return String is
        (if S'Length > 1 and then S (S'Last) = '/'
         then S (S'First .. S'Last - 1)
         else S);
   begin
      if Raw = "@home" or else Raw = "@home/" then
         if Home'Length > 0 then
            return Trim_Trailing_Slash (Home);
         elsif Target = DI.System_Domain then
            return "@system";
         else
            return "";
         end if;
      elsif Raw'Length > 6 and then Raw (Raw'First .. Raw'First + 5) = "@home/" then
         declare
            Tail : constant String := Trim_Trailing_Slash (Raw (Raw'First + 5 .. Raw'Last));
         begin
            if Home'Length > 0 then
               return Trim_Trailing_Slash (Home) & Tail;
            elsif Target = DI.System_Domain then
               return "@system" & Tail;
            else
               return "";
            end if;
         end;
      else
         return Raw;
      end if;
   end Resolve_Home_Prefix;

   ---------------------------------------------------------------------------
   --  parseAccessIsolation
   --  Read .cubit.access header byte 14 (Zone_Isolation_Kind) from the ELF in
   --  elfBuf so procmgr can automatically wrap Shielded_Web / Shielded_Offline
   --  executables in an ephemeral attenuated child Trust Domain (Phase 3A).
   ---------------------------------------------------------------------------
   function parseAccessIsolation (elfSize : Unsigned_64) return DP.App_Isolation_Mode is
      e_shoff     : Unsigned_64;
      e_shentsize : Unsigned_16;
      e_shnum     : Unsigned_16;
   begin
      if elfSize < 64 then
         return DP.No_App_Isolation;
      end if;
      e_shoff     := readU64 (40);
      e_shentsize := readU16 (58);
      e_shnum     := readU16 (60);
      if e_shentsize /= 64 or else e_shoff = 0 or else e_shnum = 0 then
         return DP.No_App_Isolation;
      end if;
      if e_shoff > elfSize or else Unsigned_64 (e_shnum) > (elfSize - e_shoff) / 64 then
         return DP.No_App_Isolation;
      end if;
      for I in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 := e_shoff + Unsigned_64 (I) * 64;
            sh_type   : constant Unsigned_32 := readU32 (shBase + 4);
            sh_offset : Unsigned_64;
            sh_size   : Unsigned_64;
         begin
            if sh_type = SHT_PROGBITS then
               sh_offset := readU64 (shBase + 24);
               sh_size   := readU64 (shBase + 32);
               if sh_size >= 16
                 and then sh_offset <= elfSize
                 and then sh_size <= elfSize - sh_offset
                 and then readU32 (sh_offset) = ACCESS_MAGIC
                 and then readU16 (sh_offset + 4) = 1
               then
                  case readU8 (sh_offset + 14) is
                     when 1      => return DP.Shielded_Web_App;
                     when 2      => return DP.Shielded_Offline_App;
                     when others => return DP.No_App_Isolation;
                  end case;
               end if;
            end if;
         end;
      end loop;
      return DP.No_App_Isolation;
   end parseAccessIsolation;

   ---------------------------------------------------------------------------
   --  parseAndSendACL
   --  Parse .cubit.access section from the ELF in elfBuf and send
   --  OP_SET_ACL to the FS server. Missing/malformed sections grant nothing.
   --  binaryName enables the manifest's APP_FOLDER prefix rewriting for
   --  wildcard FS entries; RUN_FOLDER has no launch directory to use (a
   --  launcher's directory is a launch-block argument, checked separately:
   --  launchDirectoryVisible) and grants nothing.
   ---------------------------------------------------------------------------
   procedure parseAndSendACL
     (childPID        : Process_ID;
      elfSize         : Unsigned_64;
      policyReady     : out Boolean;
      binaryName      : String := "";
      --  TLS scopes reach the network through tls.svc, so they need the
      --  same launch approval as network scopes; a manifest alone never
      --  grants them.
      networkApproved : Boolean := False;
      targetDomain    : DI.Domain_Identity := DI.System_Domain)
   is
      e_shoff     : Unsigned_64;
      e_shentsize : Unsigned_16;
      e_shnum     : Unsigned_16;
   begin
      -- Missing/malformed policy still grants nothing. Once valid FS/Config
      -- scopes are requested, failure to install them must fail the launch.
      policyReady := True;
      if elfSize < 64 then
         goto No_Access_Policy;
      end if;

      e_shoff     := readU64 (40);
      e_shentsize := readU16 (58);
      e_shnum     := readU16 (60);

      if e_shentsize /= 64 or e_shoff = 0 or e_shnum = 0 then
         goto No_Access_Policy;
      end if;

      if e_shoff > elfSize or else
        Unsigned_64 (e_shnum) > (elfSize - e_shoff) / 64
      then
         goto No_Access_Policy;
      end if;

      --  Scan section headers for .cubit.access (PROGBITS with CACC magic)
      for i in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 :=
               e_shoff + Unsigned_64 (i) * 64;
            sh_type   : constant Unsigned_32 := readU32 (shBase + 4);
            sh_offset : Unsigned_64;
            sh_size   : Unsigned_64;
         begin
            if sh_type = SHT_PROGBITS then
               sh_offset := readU64 (shBase + 24);
               sh_size   := readU64 (shBase + 32);

               --  Need at least 16 bytes for access header
               if sh_size >= 16 and then
                  sh_offset <= elfSize and then
                  sh_size <= elfSize - sh_offset and then
                  readU32 (sh_offset) = ACCESS_MAGIC
               then
                  declare
                     version : constant Unsigned_16 :=
                        readU16 (sh_offset + 4);
                     count   : constant Unsigned_16 :=
                        readU16 (sh_offset + 6);
                  begin
                     if version /= 1 then
                        debugPrint ("procmgr: unknown access v" & LF);
                        goto No_Access_Policy;
                     end if;

                     if count = 0 or count > MAX_ACL then
                        goto No_Access_Policy;
                     end if;

                     --  Validate entries fit: 16 + 80*count
                     if sh_size < 16 + Unsigned_64 (count) * 80 then
                        debugPrint ("procmgr: access truncated" & LF);
                        goto No_Access_Policy;
                     end if;

                     debugPrint ("procmgr: access has ");
                     printDec (Unsigned_32 (count));
                     debugPrint (" ACL entries" & LF);

                     --  Read sandbox mode from header byte 13
                     declare
                        effectiveSandbox : constant Unsigned_8 :=
                           readU8 (sh_offset + 13);
                        sandboxPrefix    : String (1 .. 64) :=
                           (others => ' ');
                        sandboxPrefixLen : Natural := 0;
                     begin
                        --  An invalid sandbox cannot mean unrestricted.
                        if effectiveSandbox > SANDBOX_APP_FOLDER then
                           goto No_Access_Policy;
                        end if;

                        --  Compute sandbox prefix (RUN_FOLDER: none, so
                        --  refused below).
                        if effectiveSandbox = SANDBOX_APP_FOLDER
                        then
                           --  dirname(binaryName): find last '/'
                           declare
                              lastSlash : Natural := 0;
                           begin
                              for c in 0 .. binaryName'Length - 1 loop
                                 if binaryName (
                                    binaryName'First + c) = '/'
                                 then
                                    lastSlash := c + 1;
                                 end if;
                              end loop;
                              sandboxPrefixLen := lastSlash;
                              if sandboxPrefixLen > 64 then
                                 goto No_Access_Policy;
                              end if;
                              for c in 0 ..
                                 sandboxPrefixLen - 1
                              loop
                                 sandboxPrefix (1 + c) :=
                                    binaryName (
                                       binaryName'First + c);
                              end loop;
                           end;
                        end if;

                        if effectiveSandbox /= SANDBOX_NONE and then
                          sandboxPrefixLen = 0
                        then
                           goto No_Access_Policy;
                        end if;

                        if effectiveSandbox /= SANDBOX_NONE
                           and sandboxPrefixLen > 0
                        then
                           debugPrint ("procmgr: sandbox prefix=");
                           debugPrint (
                              sandboxPrefix (1 .. sandboxPrefixLen));
                           debugPrint ("" & LF);
                        end if;

                     --  Copy entries to stack-local array before
                     --  overwriting elfBuf with grant format.
                     --  Per entry: 1 byte rights + 1 byte prefixLen +
                     --  1 byte service + 64 bytes prefix.
                     declare
                        type LocalEntry is record
                           rights    : Unsigned_8;
                           prefixLen : Unsigned_8;
                           service   : Unsigned_8;
                           protoMask : Unsigned_8;
                           prefix    : String (1 .. 128);
                        end record;
                        locals : array (0 .. Natural (count) - 1)
                           of LocalEntry;
                        entBase : Unsigned_64;
                        pLen    : Natural;
                        fsCount     : Natural := 0;
                        configCount : Natural := 0;
                        tlsCount    : Natural := 0;
                        metricsCount : Natural := 0;
                     begin
                        for j in 0 .. Natural (count) - 1 loop
                           entBase := sh_offset + 16 +
                              Unsigned_64 (j) * 80;
                           locals (j).rights :=
                              readU8 (entBase);
                           locals (j).prefixLen :=
                              readU8 (entBase + 1);
                           locals (j).service :=
                              readU8 (entBase + 2);
                           locals (j).protoMask :=
                              readU8 (entBase + 3);
                           pLen := Natural (locals (j).prefixLen);
                           if pLen > 64 then
                              goto No_Access_Policy;
                           end if;
                           if locals (j).service not in
                             SERVICE_FS | SERVICE_CONFIG | SERVICE_TLS | SERVICE_METRICS | SERVICE_SECRETS
                           then
                              goto No_Access_Policy;
                           end if;
                           for c in 0 .. pLen - 1 loop
                              locals (j).prefix (1 + c) :=
                                 Character'Val (
                                    Natural (readU8 (entBase + 8 +
                                       Unsigned_64 (c))));
                           end loop;
                           if locals (j).service = SERVICE_FS then
                              declare
                                 Resolved : constant String :=
                                   Resolve_Home_Prefix
                                     (locals (j).prefix (1 .. pLen), targetDomain);
                              begin
                                 if Resolved'Length <= locals (j).prefix'Length then
                                    locals (j).prefix := [others => ' '];
                                    locals (j).prefix (1 .. Resolved'Length) := Resolved;
                                    locals (j).prefixLen := Unsigned_8 (Resolved'Length);
                                    pLen := Resolved'Length;
                                 end if;
                              end;
                              if not CuBit.File_Access.Valid_Rights (locals (j).rights)
                                or else not CuBit.File_Access.Valid_Path
                                  (locals (j).prefix (1 .. pLen))
                              then
                                 goto No_Access_Policy;
                              end if;
                           end if;
                           if locals (j).service = SERVICE_METRICS and then
                             (locals (j).rights /= CuBit.Metric_Protocol.Read_Right or else
                              (for some c in 1 .. pLen =>
                                 locals (j).prefix (c) not in 'a' .. 'z' | '0' .. '9' | '.' | '_' | '-'))
                           then
                              goto No_Access_Policy;
                           end if;
                           if locals (j).service = SERVICE_TLS then
                              declare
                                 Parsed : CuBit.TLS_Scopes.Scope;
                                 Valid : Boolean;
                              begin
                                 CuBit.TLS_Scopes.Parse
                                   (locals (j).prefix (1 .. pLen), Parsed, Valid);
                                 if not Valid or else locals (j).rights /= 1 then
                                    goto No_Access_Policy;
                                 end if;
                              end;
                           end if;
                           if locals (j).service = SERVICE_SECRETS and then
                             (locals (j).rights = 0
                              or else (locals (j).rights and not CuBit.Secrets_Protocol.Valid_Rights_Mask) /= 0
                              or else not CuBit.Secrets_Protocol.Valid_Scope_Pattern
                                            (locals (j).prefix (1 .. pLen))
                              or else ((locals (j).rights and CuBit.Secrets_Protocol.Right_Login_Helper) /= 0
                                       and then (not CuBit.Login_Helper_Protocol.Valid_Explicit_Protocol_Mask
                                                       (CuBit.Login_Helper_Protocol.Protocol_Mask (locals (j).protoMask))
                                                 or else (pLen = 1 and then locals (j).prefix (1) = '*')))
                              or else ((locals (j).rights and CuBit.Secrets_Protocol.Right_Login_Helper) = 0
                                       and then locals (j).protoMask /= 0))
                           then
                              goto No_Access_Policy;
                           end if;
                        end loop;

                        --  Sandbox rewrite: set prefix on wildcard FS
                        --  entries (prefixLen=0, service=FS)
                        if effectiveSandbox /= SANDBOX_NONE
                           and sandboxPrefixLen > 0
                        then
                           for j in 0 .. Natural (count) - 1 loop
                              if locals (j).service = SERVICE_FS
                                 and locals (j).prefixLen = 0
                              then
                                 locals (j).prefixLen :=
                                    Unsigned_8 (sandboxPrefixLen);
                                 for c in 0 ..
                                    sandboxPrefixLen - 1
                                 loop
                                    locals (j).prefix (1 + c) :=
                                       sandboxPrefix (1 + c);
                                 end loop;
                              end if;
                           end loop;
                        end if;

                        --  SEC-029.7 C5(1): Dedicated Login_Helper binaries
                        --  must NEVER carry any .cubit.access scopes or
                        --  delegated places (fail closed!). Dual-mode
                        --  Pure_Worker apps (like docs.app) may have scopes
                        --  in their ELF for GUI mode, which are stripped below
                        --  (zero Add_Held_Scope, zero FS/Config/TLS/Metrics/Secrets).
                        if pendingLoginHelper
                          and then (count > 0 or else delegatedCount > 0)
                        then
                           debugPrint ("procmgr: " & binaryName &
                                       ": non-empty access scopes refused for Login_Helper" & LF);
                           policyReady := False;
                           return;
                        end if;

                        --  A launched child's scopes must each be covered by
                        --  one its launcher holds; record what this process
                        --  holds for the children it may start.
                        if not pendingPureWorker and then not pendingLoginHelper then
                        for j in 0 .. Natural (count) - 1 loop
                           --  A Launch-into-S child gets its declared scopes
                           --  (the user session narrows none yet: CTX-001);
                           --  a supervisor's child, those it covers.
                           if attenuateFor /= No_Process and then not launchSession then
                              declare
                                 Launcher : Launch_State renames
                                   Launches.Values (launchIndex (attenuateFor));
                                 Covered : Boolean := False;
                              begin
                                 for h in 1 .. Launcher.Scope_Count loop
                                    Covered := Covered or else
                                      (LAuth.Scope_Covered
                                         (Launcher.Scopes (h).Service,
                                          Launcher.Scopes (h).Rights,
                                          Launcher.Scopes (h).Prefix
                                            (1 .. Launcher.Scopes (h).Length),
                                          locals (j).service, locals (j).rights,
                                          locals (j).prefix
                                            (1 .. Natural (locals (j).prefixLen)))
                                       and then
                                         (locals (j).service /= SERVICE_SECRETS
                                          or else (Launcher.Scopes (h).Proto_Mask and locals (j).protoMask)
                                                    = locals (j).protoMask));
                                 end loop;
                                 if not Covered then
                                    --  Withheld (Launch_Attenuation): the
                                    --  child gets the scopes its launcher
                                    --  covers, never one it does not.
                                    Warnings.Inform ("procmgr: " & binaryName &
                                      ": scope " & locals (j).prefix
                                        (1 .. Natural (locals (j).prefixLen)) &
                                      " withheld: its launcher does not hold it");
                                    locals (j).service := WITHHELD_SCOPE;
                                 end if;
                              end;
                           end if;
                           if launchIndex (childPID) /= 0 and then locals (j).service /= WITHHELD_SCOPE then
                              declare
                                 Held : Launch_State renames
                                   Launches.Values (launchIndex (childPID));
                              begin
                                 Add_Held_Scope
                                   (Held,
                                    (Service => locals (j).service,
                                     Rights => locals (j).rights,
                                     Proto_Mask => locals (j).protoMask,
                                     Length => Natural (locals (j).prefixLen),
                                     --  A manifest prefix (up to 128 bytes
                                     --  after @home expansion), padded.
                                     Prefix => locals (j).prefix &
                                       [1 .. LAuth.Maximum_Prefix_Bytes -
                                             locals (j).prefix'Length => ' '],
                                     Delegated => False));
                              end;
                           end if;
                        end loop;
                        end if;

                        --  Count entries per service (Pure_Worker and
                        --  Login_Helper get zero filesystem, config, TLS,
                        --  or metrics scopes).
                        if not pendingPureWorker and then not pendingLoginHelper then
                           for j in 0 .. Natural (count) - 1 loop
                              if locals (j).service = SERVICE_CONFIG then
                                 configCount := configCount + 1;
                              elsif locals (j).service = SERVICE_TLS then
                                 tlsCount := tlsCount + 1;
                              elsif locals (j).service = SERVICE_METRICS then
                                 metricsCount := metricsCount + 1;
                              elsif locals (j).service = SERVICE_FS then
                                 fsCount := fsCount + 1;
                              end if;
                           end loop;
                        end if;

                        --  Pass 1: Write FS entries (the manifest's, then any
                        --  the launcher delegates) to FS_Buf and send
                        if fsCount + delegatedCount > 0 then
                           declare
                              fsTotal : constant Natural := fsCount + delegatedCount;
                              grantBuf : array (0 .. fsTotal * FS_ENTRY_BYTES - 1)
                                 of Unsigned_8 with
                                 Import, Address => FS_Buf.Base;
                              base : Natural;
                              idx  : Natural := 0;
                              placed : Boolean;
                           begin
                              for b in grantBuf'Range loop
                                 grantBuf (b) := 0;
                              end loop;

                              for j in 0 .. Natural (count) - 1 loop
                                 if locals (j).service = SERVICE_FS
                                 then
                                    base := idx * FS_ENTRY_BYTES;
                                    grantBuf (base) := locals (j).rights;
                                    grantBuf (base + 1) :=
                                       locals (j).prefixLen;
                                    pLen :=
                                       Natural (locals (j).prefixLen);
                                    for c in 0 .. pLen - 1 loop
                                       grantBuf (base + FS_PREFIX_AT + c) :=
                                          Unsigned_8 (Character'Pos (
                                             locals (j).prefix (1 + c)));
                                    end loop;
                                    idx := idx + 1;
                                 end if;
                              end loop;
                              placeDelegated (childPID, FS_Buf.Base, fsTotal, idx, placed);
                              if not placed then
                                 policyReady := False;
                                 return;
                              end if;
                           end;

                           declare
                              package FS_ACL renames CuBit.Filesystems.Access_Control;
                              Total_Entries : constant Natural := fsCount + delegatedCount;
                              aclMsg : Message;
                              aclTag : MessageTag;
                           begin
                              if childPID = No_Process
                                or else targetDomain = DI.No_Domain
                                or else Total_Entries not in FS_ACL.Scope_Entry_Count
                              then
                                 debugPrint ("procmgr: invalid filesystem ACL request parameters" & LF);
                                 policyReady := False;
                                 return;
                              end if;
                              aclMsg := FS_ACL.Set_Scoped_Profile_Request
                                (Target      => childPID,
                                 Domain      => targetDomain,
                                 Entry_Count => FS_ACL.Scope_Entry_Count (Total_Entries));
                              aclTag := CuBit.Memory_Loans.Call_Lending
                                (PH.Filesystem, aclMsg, FS_Buf, Writable => False,
                                 Deadline => Deadline_After (5_000));
                              if aclTag.label /= REPLY_OK or else aclTag.length /= 1 or else
                                aclTag.protocol /= 0 or else aclTag.reserved /= 0
                              then
                                 debugPrint ("procmgr: filesystem scope installation failed" & LF);
                                 policyReady := False;
                                 return;
                              end if;
                           end;
                        end if;

                        --  Pass 2: Write CONFIG entries and send
                        if configCount > 0 then
                           if not Config_Buf_Ready then
                              debugPrint ("procmgr: config policy buffer unavailable" & LF);
                              policyReady := False;
                              return;
                           end if;
                           declare
                              grantBuf : array
                                 (0 .. configCount * 72 - 1)
                                 of Unsigned_8 with
                                 Import, Address => Config_Buf.Base;
                              base : Natural;
                              idx  : Natural := 0;
                           begin
                              for b in grantBuf'Range loop
                                 grantBuf (b) := 0;
                              end loop;

                              for j in 0 .. Natural (count) - 1 loop
                                 if locals (j).service = SERVICE_CONFIG
                                 then
                                    base := idx * 72;
                                    grantBuf (base) := locals (j).rights;
                                    grantBuf (base + 1) :=
                                       locals (j).prefixLen;
                                    pLen :=
                                       Natural (locals (j).prefixLen);
                                    for c in 0 .. pLen - 1 loop
                                       grantBuf (base + 8 + c) :=
                                          Unsigned_8 (Character'Pos (
                                             locals (j).prefix (1 + c)));
                                    end loop;
                                    idx := idx + 1;
                                 end if;
                              end loop;
                           end;

                           declare
                              aclMsg : Message := NULL_MESSAGE;
                              aclRep : Message := NULL_MESSAGE;
                              Sent   : Boolean;
                           begin
                              aclMsg.tag := (label  => OP_CONFIG_SET_ACL,
                                             length => 4,
                                             protocol  => 0, ipc => <>,
                                             reserved  => 0);
                              aclMsg.words := [
                                 0 => To_Word (childPID),
                                 1 => Unsigned_64 (configCount),
                                 2 => DI.To_Word (targetDomain),
                                 3 => 0];
                              CuBit.Memory_Loans.Call_Lending
                                (PH.Config, Config_Buf, Writable => False,
                                 Request => aclMsg, Reply => aclRep, OK => Sent);
                              if not Sent or else aclRep.tag.label /= REPLY_OK
                                or else aclRep.tag.length /= 1
                                or else aclRep.tag.protocol /= 0
                                or else aclRep.tag.reserved /= 0
                              then
                                 debugPrint ("procmgr: config scope installation failed" & LF);
                                 policyReady := False;
                                 return;
                              end if;
                           end;
                        end if;

                        --  Pass 3: TLS scopes to tls.svc, if it is running.
                        if tlsCount > 0 then
                           if not networkApproved then
                              debugPrint ("procmgr: TLS scopes need network " &
                                          "approval; not installed" & LF);
                           elsif not ensureTLSPolicy then
                              debugPrint ("procmgr: tls.svc unavailable; " &
                                          "TLS scopes not installed" & LF);
                           else
                              declare
                                 grantBuf : array
                                    (0 .. tlsCount *
                                       CuBit.TLS_Protocol.Scope_Entry_Bytes - 1)
                                    of Unsigned_8 with
                                    Import, Address => TLS_Scope_Buf.Base;
                                 base : Natural;
                                 idx  : Natural := 0;
                                 tlsMsg : Message := NULL_MESSAGE;
                                 tlsTag : MessageTag;
                              begin
                                 grantBuf := [others => 0];
                                 for j in 0 .. Natural (count) - 1 loop
                                    if locals (j).service = SERVICE_TLS then
                                       base := idx *
                                         CuBit.TLS_Protocol.Scope_Entry_Bytes;
                                       grantBuf (base) := locals (j).rights;
                                       grantBuf (base + 1) :=
                                          locals (j).prefixLen;
                                       for c in 0 .. Natural (locals (j).prefixLen) - 1 loop
                                          grantBuf (base + 8 + c) :=
                                             Unsigned_8 (Character'Pos (
                                                locals (j).prefix (1 + c)));
                                       end loop;
                                       idx := idx + 1;
                                    end if;
                                 end loop;
                                 tlsMsg.tag :=
                                   (label => CuBit.TLS_Protocol.Set_Scopes_Operation,
                                    length => 4, protocol => 0, ipc => <>, reserved => 0);
                                 tlsMsg.words :=
                                   [To_Word (childPID), Unsigned_64 (tlsCount),
                                    0, 0];
                                 tlsTag := CuBit.Memory_Loans.Call_Lending
                                   (TLS_Policy, tlsMsg, TLS_Scope_Buf, Writable => False,
                                    Deadline => Deadline_After (5_000));
                                 if tlsTag.label /= REPLY_OK then
                                    debugPrint ("procmgr: tls scopes rejected" & LF);
                                 end if;
                              end;
                           end if;
                        end if;

                        --  Pass 4: metrics read scopes to metrics.svc, if it is
                        --  running (MET-002). The observer badge alone reads
                        --  nothing: these name what the reader may read.
                        if metricsCount > 0 then
                           if not ensureMetricsPolicy then
                              debugPrint ("procmgr: metrics.svc unavailable; " &
                                          "metrics scopes not installed" & LF);
                           else
                              declare
                                 grantBuf : array
                                    (0 .. metricsCount *
                                       CuBit.Metric_Protocol.Scope_Entry_Bytes - 1)
                                    of Unsigned_8 with
                                    Import, Address => Metrics_Scope_Buf.Base;
                                 base : Natural;
                                 idx  : Natural := 0;
                                 scopeMsg : Message := NULL_MESSAGE;
                                 scopeTag : MessageTag;
                              begin
                                 grantBuf := [others => 0];
                                 for j in 0 .. Natural (count) - 1 loop
                                    if locals (j).service = SERVICE_METRICS then
                                       base := idx * CuBit.Metric_Protocol.Scope_Entry_Bytes;
                                       grantBuf (base) := locals (j).rights;
                                       grantBuf (base + 1) := locals (j).prefixLen;
                                       for c in 0 .. Natural (locals (j).prefixLen) - 1 loop
                                          grantBuf (base + CuBit.Metric_Protocol.Scope_Prefix_At + c) :=
                                             Unsigned_8 (Character'Pos (locals (j).prefix (1 + c)));
                                       end loop;
                                       idx := idx + 1;
                                    end if;
                                 end loop;
                                 scopeMsg.tag :=
                                   (label => CuBit.Metric_Protocol.Operation'Enum_Rep
                                               (CuBit.Metric_Protocol.Set_Scopes),
                                    length => CuBit.Metric_Protocol.Message_Words,
                                    protocol => 0, ipc => <>, reserved => 0);
                                 scopeMsg.words :=
                                   [To_Word (childPID), Unsigned_64 (metricsCount), 0, 0];
                                 scopeTag := CuBit.Memory_Loans.Call_Lending
                                   (Metrics_Policy, scopeMsg, Metrics_Scope_Buf,
                                    Writable => False);
                                 if scopeTag.label /= REPLY_OK then
                                    debugPrint ("procmgr: metrics scopes rejected" & LF);
                                 end if;
                              end;
                           end if;
                        end if;

                        return;  -- policy dispatched
                     end;
                     end;  -- sandbox declare
                  end;
               end if;
            end if;
         end;
      end loop;

   <<No_Access_Policy>>
      --  No .cubit.access section: deny-by-default, except for places the
      --  launcher delegates (checked against what it holds).
      if delegatedCount > 0 then
         declare
            idx : Natural := 0;
            placed : Boolean;
            batch : array (0 .. delegatedCount * FS_ENTRY_BYTES - 1) of Unsigned_8
              with Import, Address => FS_Buf.Base;
            aclMsg : Message := NULL_MESSAGE;
            aclTag : MessageTag;
         begin
            batch := [others => 0];
            placeDelegated (childPID, FS_Buf.Base, delegatedCount, idx, placed);
            if not placed then
               policyReady := False;
               return;
            end if;
            if childPID = No_Process
              or else targetDomain = DI.No_Domain
              or else delegatedCount not in CuBit.Filesystems.Access_Control.Scope_Entry_Count
            then
               debugPrint ("procmgr: invalid delegated filesystem ACL parameters" & LF);
               policyReady := False;
               return;
            end if;
            aclMsg := CuBit.Filesystems.Access_Control.Set_Scoped_Profile_Request
              (Target      => childPID,
               Domain      => targetDomain,
               Entry_Count => CuBit.Filesystems.Access_Control.Scope_Entry_Count (delegatedCount));
            aclTag := CuBit.Memory_Loans.Call_Lending
              (PH.Filesystem, aclMsg, FS_Buf, Writable => False,
               Deadline => Deadline_After (5_000));
            if aclTag.label /= REPLY_OK or else aclTag.length /= 1 or else
              aclTag.protocol /= 0 or else aclTag.reserved /= 0
            then
               debugPrint ("procmgr: delegated scope installation failed" & LF);
               policyReady := False;
            end if;
            return;
         end;
      end if;
      --  The FS server denies access for processes with no ACL profile,
      --  so we simply don't send OP_SET_ACL.
      debugPrint ("procmgr: absent/invalid .cubit.access, deny-by-default" & LF);
   end parseAndSendACL;

   ---------------------------------------------------------------------------
   --  A launched child may start only in a working directory its own
   --  filesystem scopes let it read: a launcher cannot place it anywhere
   --  else. True when there is no launch block or it names no directory.
   ---------------------------------------------------------------------------
   function launchDirectoryVisible (childPID : Process_ID) return Boolean is
      package LA renames CuBit.Launch_Arguments;
      use type LA.Validation;
      Length : constant LA.Block_Length := pendingArgumentBytes;
      Read_Only : constant CuBit.File_Access.Rights_Set :=
        [CuBit.File_Access.Read_Objects => True, others => False];
   begin
      if attenuateFor = No_Process or else Length = 0 then
         return True;
      elsif LA.Validate (launchBlock (1 .. Length)) /= LA.Valid then
         return False;
      elsif LA.Directory_Declared (launchBlock (1 .. Length)) = 0 then
         return True;
      elsif launchIndex (childPID) = 0 then
         return False;
      end if;
      declare
         Item : LA.Block renames launchBlock (1 .. Length);
         First : Positive;
         Last : Natural;
         Found : Boolean;
      begin
         LA.Locate (Item, LA.Strings_Declared (Item), First, Last, Found);
         if not Found then
            return False;
         end if;
         declare
            Directory : String (1 .. Last - First + 1);
            Held : Launch_State renames Launches.Values (launchIndex (childPID));
         begin
            for K in Directory'Range loop
               Directory (K) := Character'Val (Item (First + K - 1));
            end loop;
            for H in 1 .. Held.Scope_Count loop
               if Held.Scopes (H).Service = SERVICE_FS
                 and then CuBit.File_Access.Includes
                   (CuBit.File_Access.Rights_From_Wire (Held.Scopes (H).Rights),
                    Read_Only)
                 and then CuBit.File_Access.Scope_Matches
                   (Held.Scopes (H).Prefix (1 .. Held.Scopes (H).Length),
                    Directory)
               then
                  return True;
               end if;
            end loop;
            debugPrint ("procmgr: launched child cannot read its working " &
                        "directory: " & Directory & LF);
            return False;
         end;
      end;
   end launchDirectoryVisible;

   ---------------------------------------------------------------------------
   --  queryConfigQuota
   --  Query the config store for resource quotas keyed by package ID.
   --  Uses Config_Grant (which maps elfBuf). Safe to call after all ELF
   --  section parsing is done, since this overwrites elfBuf.
   ---------------------------------------------------------------------------
   procedure queryConfigQuota
     (pkgId       : String;
      maxFrames   : out Unsigned_32;
      cpuQuotaUs  : out Unsigned_32;
      cpuPeriodUs : out Unsigned_32)
   is
      procedure queryOne (suffix : String; result : out Unsigned_32) is
         prefix   : constant String := "resource/";
         totalLen : constant Natural :=
            prefix'Length + pkgId'Length + 1 + suffix'Length;
         cfgMsg   : Message;
      begin
         result := 0;

         if not Config_Buf_Ready or totalLen > 128 then
            return;
         end if;

         --  Write key to Config_Buf
         declare
            keyBuf : array (0 .. totalLen - 1) of Unsigned_8 with
               Import, Address => Config_Buf.Base;
            pos : Natural := 0;
         begin
            for c in prefix'Range loop
               keyBuf (pos) :=
                  Unsigned_8 (Character'Pos (prefix (c)));
               pos := pos + 1;
            end loop;
            for c in pkgId'Range loop
               keyBuf (pos) :=
                  Unsigned_8 (Character'Pos (pkgId (c)));
               pos := pos + 1;
            end loop;
            keyBuf (pos) := Unsigned_8 (Character'Pos ('/'));
            pos := pos + 1;
            for c in suffix'Range loop
               keyBuf (pos) :=
                  Unsigned_8 (Character'Pos (suffix (c)));
               pos := pos + 1;
            end loop;
         end;

         declare
            cfgRep : Message := NULL_MESSAGE;
            Sent   : Boolean;
         begin
            cfgMsg := NULL_MESSAGE;
            cfgMsg.tag := (label  => OP_CONFIG_GET,
                           length => 4,
                           protocol  => 0, ipc => <>,
                           reserved  => 0);
            cfgMsg.words := [0, 0, Unsigned_64 (totalLen), 0];
            CuBit.Memory_Loans.Call_Lending
              (PH.Config, Config_Buf, Writable => True,
               Request => cfgMsg, Reply => cfgRep, OK => Sent);
            if not Sent or else cfgRep.tag.label /= REPLY_OK
              or else cfgRep.tag.length /= 1
              or else cfgRep.words (0) > PAGE_SIZE
            then
               return;
            end if;
            cfgMsg := cfgRep;
         end;

         --  Parse decimal value from buffer
         declare
            valLen : constant Natural :=
               Natural (cfgMsg.words (0));
         begin
            if valLen > 0 and valLen <= PAGE_SIZE then
               declare
                  valBuf : array (0 .. valLen - 1) of Unsigned_8
                     with Import, Address => Config_Buf.Base;
                  acc : Unsigned_32 := 0;
                  ch  : Unsigned_8;
               begin
                  for v in 0 .. valLen - 1 loop
                     ch := valBuf (v);
                     exit when ch < Unsigned_8 (Character'Pos ('0'))
                        or ch > Unsigned_8 (Character'Pos ('9'));
                     acc := acc * 10 +
                        Unsigned_32 (ch -
                           Unsigned_8 (Character'Pos ('0')));
                  end loop;
                  result := acc;
               end;
            end if;
         end;
      end queryOne;
   begin
      queryOne ("max-frames", maxFrames);
      queryOne ("cpu-quota-us", cpuQuotaUs);
      queryOne ("cpu-period-us", cpuPeriodUs);
   end queryConfigQuota;

   ---------------------------------------------------------------------------
   --  spawnByName
   --  Read ELF from filesystem, spawn suspended, grant manifest caps, resume.
   --  Returns PID on success; No_Process on failure, with Failure saying why.
   ---------------------------------------------------------------------------
   ---------------------------------------------------------------------------
   --  loadLaunchTable
   --  Keep pid's .cubit.launch table (from the ELF in elfBuf) if it is well
   --  formed; without one, the process may start nothing with OP_LAUNCH.
   ---------------------------------------------------------------------------
   procedure loadLaunchTable (elfSize : Unsigned_64; pid : Process_ID) is
      e_shoff : Unsigned_64;
      e_shnum : Unsigned_16;
   begin
      if launchIndex (pid) = 0 or else elfSize < 64 then
         return;
      end if;
      e_shoff := readU64 (40);
      e_shnum := readU16 (60);
      if readU16 (58) /= 64 or else e_shoff = 0 or else e_shnum = 0
        or else e_shoff > elfSize
        or else Unsigned_64 (e_shnum) > (elfSize - e_shoff) / 64
      then
         return;
      end if;
      for i in 0 .. Unsigned_16'(e_shnum - 1) loop
         declare
            shBase    : constant Unsigned_64 := e_shoff + Unsigned_64 (i) * 64;
            sh_offset : constant Unsigned_64 := readU64 (shBase + 24);
            sh_size   : constant Unsigned_64 := readU64 (shBase + 32);
         begin
            if readU32 (shBase + 4) = SHT_PROGBITS
              and then sh_size >= LAuth.Header_Bytes
              and then sh_offset <= elfSize
              and then sh_size <= elfSize - sh_offset
              and then sh_size < Unsigned_64 (Positive'Last)
              and then readU32 (sh_offset) = LAuth.Magic
            then
               declare
                  Length : constant Positive := Positive (sh_size);
                  Source : constant LAuth.Table_Bytes (1 .. Length)
                    with Import, Address => imageBuf + Storage_Offset (sh_offset);
               begin
                  if LAuth.Valid (Source) then
                     declare
                        Idx : constant Launches.Index := launchIndex (pid);
                     begin
                        Free_Launch_Table (Launches.Values (Idx).Table);
                        Launches.Values (Idx).Table := new LAuth.Table_Bytes'(Source);
                     end;
                  else
                     debugPrint ("procmgr: invalid launch table" & LF);
                  end if;
               end;
               return;
            end if;
         end;
      end loop;
   end loadLaunchTable;

   --  CTX-002: Active isolated seat root (e.g., Ephemeral Guest). procmgr
   --  hardcodes zero user-facing Trust Zones and zero app -> Zone mappings:
   --  every Zone is loaded from `trust.zone.*` configuration at boot, and
   --  launchers supply an explicit Target_Domain or children inherit caller's.
   Active_Seat_Domain : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;

   --  Trust-domain-aware boot manifest & session role admission (CTX-002.1):
   --  gates TCB_Hardware and Admin_Control roles dynamically from each
   --  service's signed manifest/catalog tier under System_Auth_Floor using
   --  SPARK-proved Domain_Policy.Session_Role_Admitted.
   function Domain_Role_Admitted
     (Target_Domain : DI.Domain_Identity;
      Kind          : Session_Launch.Request_Kind;
      Param0        : Unsigned_32;
      Rights        : Unsigned_8;
      Is_Boot_Plan  : Boolean;
      Manifest_Tier : DP.Role_Tier := DP.Standard_Role) return Boolean
   is
      use type Session_Launch.Request_Kind;
      Found    : Boolean := False;
      Rec      : DR.Domain_Record;
      Role     : DP.Service_Role_Index := 0;
      Eff_Tier : DP.Role_Tier := Manifest_Tier;
   begin
      if Target_Domain = DI.No_Domain then
         return False;
      elsif Target_Domain = DI.System_Domain then
         return True;
      end if;
      DR.Lookup (Domains_State, Target_Domain, Found, Rec);
      if not Found or else Rec.Frozen
        or else DR.Any_Ancestor_Frozen (Domains_State, Target_Domain)
      then
         return False;
      end if;
      --  Shielded/untrusted compartments (e.g. Web, Vault, Guest) never gain
      --  an ambient Launch_Badge to invoke procmgr OP_LAUNCH.
      if Kind = Session_Launch.Launch_Badge then
         return not Rec.Spec.Shielded;
      end if;
      if Kind in Session_Launch.Service | Session_Launch.Observation | Session_Launch.Startup_Only_Control then
         if Unsigned_64 (Param0) > Unsigned_64 (DP.Service_Role_Index'Last) then
            return False;
         end if;
         Role := DP.Service_Role_Index (Param0);
         Eff_Tier := DP.Role_Tier'Max (Manifest_Tier, Live_Role_Tiers (Role));
      end if;
      if Rights > Launch_Attenuation.Rights_Mask'Last then
         return False;
      end if;
      return DP.Session_Role_Admitted
        (Target_Kind  => Rec.Kind,
         Target_Spec  => Rec.Spec,
         Auth_Floor   => System_Auth_Floor,
         Kind         => Kind,
         Role         => Role,
         Tier         => Eff_Tier,
         Asked_Rights => Launch_Attenuation.Rights_Mask (Rights),
         Is_Boot_Plan => Is_Boot_Plan);
   end Domain_Role_Admitted;

   --  Whether Target_Domain is a Machine_Owner or Admin_User zone satisfying
   --  System_Auth_Floor whose config explicitly delegates an Admin_Control
   --  role (determined dynamically from Manifest_Tier & Live_Role_Tiers).
   function Domain_Delegates_Admin_Role
     (Target_Domain : DI.Domain_Identity;
      Role          : Unsigned_64;
      Manifest_Tier : DP.Role_Tier := DP.Standard_Role) return Boolean
   is
      use type DP.Role_Tier;
      Found    : Boolean := False;
      Rec      : DR.Domain_Record;
      Idx      : DP.Service_Role_Index;
      Eff_Tier : DP.Role_Tier;
   begin
      if Target_Domain = DI.No_Domain or else Target_Domain = DI.System_Domain then
         return False;
      end if;
      if Role > Unsigned_64 (DP.Service_Role_Index'Last) then
         return False;
      end if;
      Idx := DP.Service_Role_Index (Role);
      Eff_Tier := DP.Role_Tier'Max (Manifest_Tier, Live_Role_Tiers (Idx));
      if Eff_Tier /= DP.Admin_Control then
         return False;
      end if;
      DR.Lookup (Domains_State, Target_Domain, Found, Rec);
      return Found
        and then not Rec.Frozen
        and then DP.Can_Delegate_Admin_Roles (Rec.Kind, Rec.Spec, System_Auth_Floor)
        and then Rec.Spec.Envelope.Allowed_Roles (Idx);
   end Domain_Delegates_Admin_Role;

   function Domain_Label_Of (Id : DI.Domain_Identity) return String is
      Found : Boolean := False;
      Rec   : DR.Domain_Record;
   begin
      DR.Lookup (Domains_State, Id, Found, Rec);
      if Found and then Rec.Label_Len > 0 then
         return String (Rec.Label (1 .. Rec.Label_Len));
      end if;
      return "Unknown";
   end Domain_Label_Of;

   --  Verify the program bytes currently loaded in imageBuf (0 .. Bytes_Len - 1).
   procedure verifyProgramInBuffer
     (Bytes_Len   : Unsigned_64;
      Is_Service  : Boolean;
      Verdict     : out CuBit.Service_Replacement.Signature_Verdict;
      Sig_Failure : out CuBit.Launch_Arguments.Launch_Failure;
      Detail_Text : out String;
      Detail_Len  : out Natural);

   function Spawn_Attempt
     (Force_Software : Boolean;
      Prior_Incarnation : Process_ID;
      Retry : out Boolean;
      Identity : out Process_ID;
      Failure : out CuBit.Launch_Arguments.Launch_Failure;
      name        : String;
      requester   : Process_ID := No_Process;
      approveNetwork : Network_Approval := No_Network;
      approveRender : Boolean := False;
      systemStartup : Boolean := False;
      startupRole : CCL.Configurations.Startup_Role := CCL.Configurations.Application;
      approveFirmwareSnapshot : Boolean := False;
      approveACPIHardware : Boolean := False;
      approvePCIConfig : Boolean := False;
      approveFirmwareData : Boolean := False;
      approveDisplayCapture : Boolean := False;
      approvePlatformPower : Boolean := False;
      approveTrace : Boolean := False;
      approveTestConsole : Boolean := False;
      approveVMCreate : Boolean := False;
      --  The time it has to register a role it provides (Registrant_Ready_By).
      readyDeadlineMs : CCL.Configurations.Ready_Deadline;
      --  Whether it may wait for a starting provider; if it must, Waits
      --  names what for, and nothing was spawned (Await_Providers).
      mayWait : Boolean;
      Waits : out Awaited_Access)
      return Process_ID
   is
      package SB renames CuBit.Startup_Builder;
      package AHA renames CuBit.ACPI_Hardware_Authority;
      package LA renames CuBit.Launch_Arguments;
      use type SB.Mint_Outcome, ST.Capability_Kind;
      use type CuBit.Service_Replacement.Signature_Verdict;
      Sig_Verdict   : CuBit.Service_Replacement.Signature_Verdict :=
        CuBit.Service_Replacement.Signature_Invalid;
      Sig_Fail      : LA.Launch_Failure := LA.Signature_Tampered;
      Sig_Detail    : String (1 .. 128) := [others => ' '];
      Sig_Len       : Natural := 0;
      elfSize       : Unsigned_64;
      newPID        : Process_ID := No_Process;
      --  What SPAWN gave procmgr for the child.
      Child         : HC.Spawned_Child;
      t0, t1        : Unsigned_64;
      --  Where a slow launch spent its time (logged at Slow_Spawn_Ms):
      --  the file read, the kernel spawn, the policy resets, the access
      --  section, the startup table and grants, and the quota query.
      Span_Start, Span_Read, Span_Spawned, Span_Reset, Span_Setup : Unsigned_64 := 0;
      pkgId         : String (1 .. 128);
      pkgIdLen      : Natural := 0;
      Target_Domain : Domain_Identities.Domain_Identity := Domain_Identities.System_Domain;
      Auto_Sandboxed_Domain : Domain_Identities.Domain_Identity := Domain_Identities.No_Domain;
      appName       : String (1 .. CuBit.App_Names.Maximum_Name_Bytes) := [others => ' '];
      appNameLen    : CuBit.App_Names.Name_Length := 0;
      streamBitmask : Unsigned_64 := 0;
      Render : Render_Request;
      Reading : Manifest_Reading;
      View : Manifest_View;
      Captured_Child : GPU_Grants.Recipient;
      Stop_Accepted : Boolean := False;
      --  The child's record holds its Control and Mailbox; without one
      --  (the table is full) they are closed here once it is stopped.
      Recorded : Boolean := False;
      --  The admitted render session (procmgr's copy) and its ticket.
      Render_Endpoint : CuBit.Handles.Endpoint := H.No_Endpoint;
      --  The kernel publications granted (System_Publications.Bit set),
      --  mapped with the launch block.
      Granted_Publications : Unsigned_64 := System_Publications.No_Publications;
      --  The service-owned publications derived for it (Publication_Offers),
      --  listed in its launch block's ring table with the lent rings.
      Derived_Publications : CuBit.Outlet_Rings.Entry_Array;
      Derived_Publication_Count : Natural range 0 .. CuBit.Outlet_Rings.Maximum_Entries := 0;
      Render_Ticket : Render_Launch.Ticket := 0;
      --  The launch block payload (arguments, description) built for it.
      Block_Length : LA.Block_Length := pendingArgumentBytes;
      --  The roles this child may register (procmgr approved them): once
      --  it runs, every holder waiting for one is introduced to it.
      Provides : array (Service_Role) of Boolean := [others => False];
      --  A decision kept for late introduction: the child gets the
      --  introducer endpoint (CuBit.Late_Introduction).
      Late_Kept : Boolean := False;
      --  HOTSWAP-001.4: Child was granted an untagged DRIVER_DESKTOP endpoint
      --  so it also gets the introducer endpoint for live desktop reconnect.
      Desktop_Client_Granted : Boolean := False;
      Desktop_Client_Rights  : Unsigned_64 := 0;
      Wifi_Client_Granted      : Boolean := False;
      Wifi_Client_Rights       : Unsigned_64 := 0;
      Bluetooth_Client_Granted : Boolean := False;
      Bluetooth_Client_Rights  : Unsigned_64 := 0;
      Bluetooth_Client_Role    : F.Role_ID := F.No_Role;
      --  Declared requests a launched child does not get: optional ones its
      --  launcher does not hold (Launch_Attenuation.Withheld).
      Withheld : array (ST.Entry_Index) of Boolean := [others => False];
      --  The ACPI hardware windows installed in the child (Mint_ACPI_Hardware),
      --  in ascending port order: appended to its startup table as
      --  AHA.IO_Label (ACPI_Binding, K).
      ACPI_Window_Words : array (AHA.IO_Window_Number) of Unsigned_64 := [others => ST.No_Handle];
      ACPI_Window_Total : Natural range 0 .. AHA.Maximum_IO_Windows := 0;
      CMOS_Window : CMOS_Windows.Selection;
      function Declares_ACPI_Hardware return Boolean is
      begin
         for I in 1 .. View.Declared.Count loop
            if View.Declared.Entries (I).Kind = ST.ACPI_Hardware
              and then View.Request_Of (I) > 0
            then
               declare R : constant Caps_Request := View.Caps (View.Request_Of (I)); begin
                  if R.Kind = AHA.Manifest_Request and then R.Param0 = 0 and then R.Param1 = 0
                    and then Manifest_Rights (Unsigned_64 (R.Rights)) = H.Read_Write
                  then return True; end if;
               end;
            end if;
         end loop;
         return False;
      end Declares_ACPI_Hardware;
      --  Then its firmware-memory windows, ascending by address, appended
      --  as AHA.Memory_Label (ACPI_Binding, K).
      ACPI_Memory_Words : array (AHA.Memory_Window_Number) of Unsigned_64 := [others => ST.No_Handle];
      ACPI_Memory_Total : Natural range 0 .. AHA.Maximum_Memory_Windows := 0;
      --  Then devmgr's firmware-data endpoint (CuBit.Firmware_Data_Exchange),
      --  when the plan approves it: appended as Data_Label (ACPI_Binding).
      ACPI_Data_Word : Unsigned_64 := ST.No_Handle;
      --  Then the SCI line (Mint_ACPI_SCI), appended as SCI_Label
      --  (ACPI_Binding): Granted with this handle, or Absent (refused, and
      --  logged why) when ACPI_SCI_Asked.
      ACPI_SCI_Word   : Unsigned_64 := ST.No_Handle;
      ACPI_SCI_Asked  : Boolean := False;
      --  Then the platform-register pool (Mint_ACPI_Pool), appended as
      --  Pool_Label (ACPI_Binding) when approveFirmwareData is granted.
      ACPI_Pool_Word  : Unsigned_64 := ST.No_Handle;
      ACPI_Pool_Asked : Boolean := False;
      ACPI_Binding : ST.Name;
      use type CuBit.Render_Startup.Requirement, CuBit.Render_Startup.Attempt;
      use type CCL.Configurations.Startup_Role;

      Bootstrap_Words : HC.Bootstrap_Words (1 .. ST.Maximum_Entries) := [others => 0];
      Bootstrap_Count : Natural range 0 .. ST.Maximum_Entries := 0;
      Envelope_Mem    : Unsigned_64 := H.ABI.No_Handle;
      Envelope_Bytes  : Unsigned_64 := 0;
      Ring_Startup_Words : array (1 .. 3) of Unsigned_64 := [others => ST.No_Handle];
      Ring_Startup_Count : Natural range 0 .. 3 := 0;

      procedure Close_Launch_Handles is
      begin
         if Bootstrap_Count > 0 then
            HC.Close_Bootstrap (Bootstrap_Words, Bootstrap_Count);
            Bootstrap_Count := 0;
         end if;
         HC.Close_Envelope_Memory (Envelope_Mem);
         Envelope_Bytes := 0;
         if Render_Ticket /= 0 then
            Render_Launch.Forget (Render_Launcher, Render_Ticket);
            Render_Ticket := 0;
         end if;
      end Close_Launch_Handles;

      procedure Revoke_Auto_Sandbox is
         Ignore_Rev : Domain_ABI.Outcome;
         Rev_Cnt    : DR.Domain_Count;
         pragma Unreferenced (Ignore_Rev);
         pragma Warnings (Off, Rev_Cnt);
      begin
         if Auto_Sandboxed_Domain /= DI.No_Domain then
            Broadcast_Domain_Lifecycle (DCA.Op_Revoke_Domain, Auto_Sandboxed_Domain);
            if H.Valid (PH.Domain_Authority) then
               Ignore_Rev := CuBit.Handles.Domains.Revoke
                 (PH.Domain_Authority, Auto_Sandboxed_Domain);
            end if;
            DR.Revoke_Subtree (Domains_State, Auto_Sandboxed_Domain, Rev_Cnt);
            Clear_Domain_Home (Auto_Sandboxed_Domain);
            Auto_Sandboxed_Domain := DI.No_Domain;
         end if;
      end Revoke_Auto_Sandbox;

      procedure Stop_Suspended_Child is
      begin
         -- The child's own Control handle: the kernel binds it to this
         -- incarnation, so it can never stop a later occupant of the PID.
         Stop_Accepted := False;
         Close_Launch_Handles;
         --  Its kept late-introduction decisions go with it.
         if newPID /= No_Process then
            forgetLate (newPID);
         end if;
         if not Valid (Child.Control) or else not HC.Kill (newPID, Child.Control) then
            debugPrint ("procmgr: failed launch process cleanup rejected" & LF);
         else
            Stop_Accepted := True;
            debugPrint ("procmgr: failed launch child stop requested" & LF);
         end if;
         if not Recorded then
            closeChildHandles (Child.Control, Child.Mailbox);
         end if;
         Revoke_Auto_Sandbox;
      end Stop_Suspended_Child;

      procedure Discard_Authorized_Child is
         type Policy_Service is (Files, Configuration);
      begin
         --  Revoke before releasing the PID. capCall overwrites its message
         --  with a reply: construct a fresh request for EACH policy service.
         for Service in Policy_Service loop
            if Service = Files or (Service = Configuration and Config_Buf_Ready) then
               declare
                  Cleanup : Message := NULL_MESSAGE;
                  Tag : MessageTag;
               begin
                  Cleanup.tag := (label => CuBit.Filesystems.OP_REVOKE_ACL,
                    length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Cleanup.words (0) := To_Word (newPID);
                  Tag := capCall
                    ((if Service = Files then PH.Filesystem else PH.Config), Cleanup,
                     Deadline_After (2_000));
                  if Tag.label /= REPLY_OK then
                     debugPrint ("procmgr: failed launch policy cleanup rejected" & LF);
                  end if;
               end;
            end if;
         end loop;
         if ensureSecretsPolicy then
            declare
               Sec_Clean : Message := NULL_MESSAGE;
               Ignore_S  : MessageTag;
               pragma Unreferenced (Ignore_S);
            begin
               Sec_Clean.tag :=
                 (label => CuBit.Secrets_Protocol.Revoke_Process_Operation,
                  length => 1, protocol => 0, ipc => <>, reserved => 0);
               Sec_Clean.words (0) := To_Word (newPID);
               Ignore_S := capCall (Secrets_Policy, Sec_Clean, Deadline_After (200));
            end;
         end if;
         Stop_Suspended_Child;
      end Discard_Authorized_Child;

      ------------------------------------------------------------------------
      --  The child's startup table (CuBit.Startup_Builder): each declared
      --  entry is obtained by procmgr's policy and installed through the
      --  child's CSPACE, never wider than procmgr's own handle.
      ------------------------------------------------------------------------
      --  Logged: Mint already said why the current entry was not granted.
      type Build_Context is record
         Logged : Boolean := False;
      end record;
      Context : Build_Context;

      procedure Install
        (Copy_Of : H.Derivation; Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         use type ST.Limit_Kind;
         use type H.ABI.Refusal;
      begin
         Handle := ST.No_Handle;
         if Bootstrap_Count = ST.Maximum_Entries then
            Outcome := SB.Out_Of_Memory;
            return;
         end if;
         if View.Declared.Limit.Kind = ST.At_Most
           and then Unsigned_32 (3 + Bootstrap_Count) >= ST.Effective_Limit (View.Declared.Limit)
         then
            Outcome := SB.Limit_Reached;
            return;
         end if;
         declare
            Derived : constant HC.Derive_Result := HC.Derive_Handle (Copy_Of);
         begin
            if Derived.Derived then
               Bootstrap_Count := Bootstrap_Count + 1;
               Bootstrap_Words (Bootstrap_Count) := Derived.Word;
               Handle := Bootstrap_ABI.Pending_Word (Unsigned_64 (Bootstrap_Count));
               Outcome := SB.Granted;
            elsif Derived.Why = H.ABI.Limit_Reached then
               Outcome := SB.Limit_Reached;
            elsif Derived.Why in H.ABI.Out_Of_Memory | H.ABI.Table_Full then
               Outcome := SB.Out_Of_Memory;
            else
               Outcome := SB.Refused_By_Policy;
            end if;
         end;
      end Install;

      --  Derive CAP_MEMORY handles for launcher-lent port rings into the
      --  child's bootstrap meeting. Each entry in the returned table carries
      --  its Bootstrap_ABI.Pending_Word; the matching ST.Memory entries are
      --  appended to Built so Bootstrap_Client resolves them on startup.
      function deriveRings
        (Description : CuBit.Launch_Arguments.Block)
         return CuBit.Outlet_Rings.Table
      is
         package PD renames CuBit.Program_Descriptions;
         package RB renames CuBit.Process_Result_Buffers;
         use type PD.Connector_Direction;
         Result : CuBit.Outlet_Rings.Table;
         S : PD.Signature;
         Decoded : Boolean := False;
      begin
         if pendingRings.Count = 0 or else attenuateFor = No_Process
           or else pendingRingMemCount = 0
           or else Description'Length > PD.Maximum_Descriptor_Bytes
         then
            if attenuateFor /= No_Process then
               debugPrint ("procmgr: port rings lent" & Natural'Image (pendingRings.Count) & LF);
            end if;
            return Result;
         end if;
         if Description'Length > 0 then
            declare
               Copy : PD.Bytes (1 .. Description'Length);
            begin
               for K in Copy'Range loop
                  Copy (K) := Description (Description'First + K - 1);
               end loop;
               PD.Decode (Copy, S, Decoded);
            end;
         end if;
         Result.Owner := Own_Process_Word;
         for E of pendingRings.Entries (1 .. pendingRings.Count) loop
            declare
               Is_Result_Page : constant Boolean := E.Outlet = RB.Ring_Index;
               Is_Connector   : constant Boolean :=
                 Decoded and then E.Outlet < S.Connector_Total
                 and then S.Connectors (E.Outlet).Direction in PD.Inlet | PD.Outlet;
            begin
               if (Is_Result_Page or else Is_Connector)
                 and then E.Grant in 1 .. Unsigned_64 (pendingRingMemCount)
                 and then Ring_Startup_Count < Ring_Startup_Words'Last
               then
                  declare
                     Ring_Index : constant Positive := Positive (E.Grant);
                     Ring_Mem : MO.Memory renames pendingRingMems (Ring_Index);
                     Pages : constant Positive :=
                       (if Is_Result_Page then 1
                        else CuBit.Stream_Rings.Region_Pages
                               (CuBit.Stream_Regions.Declared (S.Connectors (E.Outlet).Pages)));
                     Pending_Word : Unsigned_64;
                     Outcome : SB.Mint_Outcome;
                  begin
                     if MO.Valid (Ring_Mem) and then MO.Page_Count_Of (Ring_Mem) >= Unsigned_64 (Pages) then
                        Install (MO.Copy (Ring_Mem, H.Read_Write), Pending_Word, Outcome);
                        if Outcome = SB.Granted then
                           Ring_Startup_Count := Ring_Startup_Count + 1;
                           Ring_Startup_Words (Ring_Startup_Count) := Pending_Word;
                           Result.Count := Result.Count + 1;
                           Result.Entries (Result.Count) :=
                             (Outlet => E.Outlet, Grant => Pending_Word);
                        else
                           debugPrint ("procmgr: port ring not derived for the child" & LF);
                        end if;
                     else
                        debugPrint ("procmgr: port ring handle invalid or too small" & LF);
                     end if;
                  end;
               end if;
            end;
         end loop;
         debugPrint ("procmgr: port rings lent" & Natural'Image (pendingRings.Count) &
                     ", derived" & Natural'Image (Result.Count) & LF);
         return Result;
      end deriveRings;

      --  Whether a service request for Role (with manifest Rights) is for a
      --  startup-only authority this launch is not approved for: startup
      --  approval; or, for an observer role, a launcher that holds it with
      --  those rights (attenuated launches, CuBit.Authority_Policy.
      --  Launcher_Approves). Never a program's name (CAP-011). These grant
      --  observation only, not the other startup-only authorities.
      function Startup_Only_Denied (Role : Unsigned_64; Rights : Unsigned_8) return Boolean is
         isAudioControl : constant Boolean := Role = F.Raw_Role (FAP.Role_Mixer_Control);
         isLogObserver : constant Boolean := Role = CuBit.Log_Protocol.Observer_Service_Role;
         isClockControl : constant Boolean := Role = F.Raw_Role (FAP.Role_Clock_Control);
         isMetricObserver : constant Boolean :=
           Role = CuBit.Metric_Protocol.Observer_Service_Role;
         isMetricPublisher : constant Boolean :=
           Role = CuBit.Metric_Protocol.Publisher_Service_Role;
         isProcessObserver : constant Boolean :=
           Role = CuBit.Process_Observer.Observer_Service_Role;
         isLogControl : constant Boolean := Role = CuBit.Log_Protocol.Control_Service_Role;
         --  The installer's whole-disk authority: devmgr's endpoint badged
         --  for it, only for the trusted startup plan.
         isDiskInstall : constant Boolean := Role = F.Raw_Role (FAP.Role_Disk_Install);
         --  installer.svc's clients: they can ask for a disk to be erased.
         isInstaller : constant Boolean := Role = CuBit.Installer_Protocol.Service_Role;
         --  netmgr's client endpoint: it reconfigures every interface.
         isNetManager : constant Boolean := Role = CuBit.Net_Manager_Control.Service_Role;
         --  Desktop's display-capture badge: only for an entry approving it.
         isDisplayCapture : constant Boolean := Role = F.Raw_Role (FAP.Role_Display_Capture);
         Mint_Role : constant F.Role_ID :=
           FAP.Resolve_Mint_Role
             (Requested_Role   => F.Role_ID (Role),
              Package_Identity => pkgId (1 .. pkgIdLen),
              Is_Login_Helper  => pendingLoginHelper);
         use CuBit.Authority_Policy;
         Authority : constant Bootstrap_Authority :=
           (if isAudioControl then Master_Audio
            elsif isClockControl then Clock_Adjustment
            elsif isLogObserver then Log_Observation
            elsif isMetricObserver then Metric_Observation
            elsif isMetricPublisher then Metric_Publication
            elsif isProcessObserver then Process_Observation
            elsif isLogControl then Log_Control
            elsif isDiskInstall then Disk_Installation
            elsif isInstaller then Installer_Use
            elsif isNetManager then Network_Configuration
            elsif isDisplayCapture then Display_Capture
            else Log_Publication);
         Approval : constant Decision := Evaluate
           (Requested => True,
            Installation_Approved =>
              Startup_Approves
                (Authority, systemStartup,
                 isDisplayCapture and then approveDisplayCapture) or else
              Launcher_Approves
                (Authority,
                 attenuateFor /= No_Process and then launchIndex (attenuateFor) /= 0
                 and then Role <= Unsigned_64 (Unsigned_32'Last)
                 and then launchGives (REQ_SERVICE, Unsigned_32 (Role), Rights, 0)),
            Session_Approved => True,
            Issuer_Allowed => True);
      begin
         --  A Launch badge (Session_Launch): a startup plan entry declaring
         --  it, or a launched program whose requester holds it and
         --  introduces it. The remote badge only from the plan.
         --  The session's debug authority: only where the image's system
         --  policy debugs at all (Handle_Admission.Debug_Authority_Granted).
         if Role = CuBit.Launch_Handles.Session_Debug_Role
           and then not Handle_Admission.Debug_Authority_Granted (Debugging_Gate)
         then
            Warnings.Warn ("procmgr: " & name & ": debug-session withheld: " &
                           (if Handle_Admission."=" (Debugging_Gate, Handle_Admission.Production)
                            then "production debugging needs owner approval (not built yet)"
                            else "debugging is disabled for this image"));
            return True;
         end if;
         if Role = Session_Launch.Launch_Role then
            return not (systemStartup
                        or else Session_Launch."/=" (requesterBadge, Session_Launch.No_Badge));
         elsif Role = Session_Launch.Remote_Launch_Role then
            return not systemStartup;
         end if;
         --  PWR-003: shutdown requesters (Desktop's, the console's badge
         --  on power.svc) from the trusted startup plan or a config-delegated
         --  Owner/Admin zone satisfying trust.policy;
         --  GPU-014: graphics-observer likewise, graphics-poster System only.
         if Role = F.Raw_Role (FAP.Role_Power_Desktop)
           or else Role = CuBit.Graphics_Report.Poster_Role
         then
            return not systemStartup;
         elsif Role = F.Raw_Role (FAP.Role_Power_Console)
           or else Role = CuBit.Graphics_Report.Observer_Role
           or else Role = Unsigned_64 (Domain_Policy.Role_Device_Observer)
         then
            return not (systemStartup
                        or else Domain_Delegates_Admin_Role (Target_Domain, Role));
         elsif Role = F.Raw_Role (FAP.Role_ACPI_Power) then
            return not (systemStartup and then pkgId (1 .. pkgIdLen) = "com.cubit.power");
         elsif Mint_Role = FAP.Role_Secrets_Admin then
            return not (systemStartup
                        or else Domain_Delegates_Admin_Role
                          (Target_Domain, Unsigned_64 (Mint_Role),
                           Manifest_Tier => DP.Admin_Control));
         end if;
         if Role = ACPI_PCI_Window_Exchange.Service_Role then
            return not ACPI_PCI_Window_Approval.May_Issue
              (systemStartup, approveACPIHardware, approvePCIConfig,
               pkgId (1 .. pkgIdLen));
         end if;
         if Role = CuBit.Snapshot_Protocol.Control_Role
           or else Role = Domain_Control_ABI.Domain_Control_Role
         then
            --  Only System startup or an explicitly delegated Owner/Admin Zone
            --  satisfying trust.policy may obtain snapshots-control / domain-control.
            return not (systemStartup
                        or else Domain_Delegates_Admin_Role (Target_Domain, Role));
         elsif Role = CuBit.Snapshot_Protocol.Observer_Role then
            --  Read-only snapshot observation requires System startup, explicit
            --  launcher approval, or a non-System Zone whose policy admits it.
            return not (systemStartup
                        or else Approval = Approved
                        or else (Target_Domain /= DI.No_Domain
                                 and then Target_Domain /= DI.System_Domain
                                 and then Domain_Role_Admitted
                                   (Target_Domain, Session_Launch.Observation,
                                    Unsigned_32 (Role), Rights, False)));
         end if;
         if (isAudioControl or isClockControl or isInstaller or isNetManager)
           and then Domain_Delegates_Admin_Role (Target_Domain, Role)
         then
            return False;
         end if;
         return (isAudioControl or isLogObserver or isClockControl
                 or isMetricObserver or isProcessObserver or isLogControl
                 or isDiskInstall or isInstaller or isNetManager
                 or isDisplayCapture)
           and then Approval /= Approved;
      end Startup_Only_Denied;

      --  A service endpoint: the role's provider, badged with the tag the
      --  role's protocol issues (none: an untagged copy without Grant).
      procedure Mint_Service
        (R : Caps_Request; Index : ST.Entry_Index; Item : ST.Startup_Entry;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome; Logged : out Boolean)
      is
         use type ST.Need;
         Role : constant Unsigned_64 := Unsigned_64 (R.Param0);
         Mint_Role : constant F.Role_ID :=
           FAP.Resolve_Mint_Role
             (Requested_Role   => F.Role_ID (Role),
              Package_Identity => pkgId (1 .. pkgIdLen),
              Is_Login_Helper  => pendingLoginHelper);
         isLogObserver : constant Boolean := Role = CuBit.Log_Protocol.Observer_Service_Role;
         isLogPublisher : constant Boolean := Role = DRIVER_LOGSTORE;
         isMetricObserver : constant Boolean :=
           Role = CuBit.Metric_Protocol.Observer_Service_Role;
         isMetricPublisher : constant Boolean :=
           Role = CuBit.Metric_Protocol.Publisher_Service_Role;
         isProcessObserver : constant Boolean :=
           Role = CuBit.Process_Observer.Observer_Service_Role;
         isLogControl : constant Boolean := Role = CuBit.Log_Protocol.Control_Service_Role;
         --  The role whose service answers this one.
         Provider_Role : constant Unsigned_64 := Provider_Role_Of (Unsigned_64 (Mint_Role));
         Kept : constant H.Rights := Manifest_Rights (Unsigned_64 (R.Rights));
         Issued_Tag : Unsigned_64 := 0;
         Supervisor_Badged : Boolean := False;
         Bound_Provider : Unsigned_64 := CuBit.Child_Specs.No_Provider;
         Fetched : Boolean := False;
         Service : CuBit.Handles.Endpoint;

         --  An endpoint fetched for one named provider is this child's only.
         procedure Close_Fetched is
            Ignore : HIPC.Close_Result;
         begin
            if Fetched then
               Ignore := HIPC.Close (Service);
               Fetched := False;
            end if;
         end Close_Fetched;
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         Logged := False;
         --  The launcher endpoint (CuBit.Launcher_Endpoints): a copy of
         --  procmgr's endpoint to the process whose OP_LAUNCH started this
         --  child, badged Launcher_Endpoints.Tag, Read and Write at most,
         --  never Grant (the child cannot pass it on). None for a child the
         --  boot plan starts (it has no launcher).
         if Role = CuBit.Launcher_Endpoints.Service_Role then
            if pendingPureWorker or else pendingLoginHelper then
               Outcome := SB.Refused_By_Policy;
               return;
            end if;
            declare
               Launcher : constant CuBit.Handles.Endpoint := mailboxOf (requester);
               Rights : constant H.Rights := (Read => Kept.Read, Write => Kept.Write, others => False);
            begin
               Outcome := SB.Not_Available;
               if Valid (Launcher) then
                  Install (Badged (Launcher, Rights, CuBit.Launcher_Endpoints.Tag), Handle, Outcome);
               end if;
               recordAuthority
                 (newPID, Index, AUTH_SOURCE_MANIFEST,
                  (if Outcome = SB.Granted then AUTH_REASON_MANIFEST_REQUEST else AUTH_REASON_SERVICE_MISSING),
                  CAP_TYPE_ENDPOINT, True, Outcome = SB.Granted, Mask (Rights), To_Word (requester),
                  CuBit.Launcher_Endpoints.Tag);
               debugPrint ("procmgr: " & name & " pid" & Image (newPID) & ": launcher endpoint """ &
                           String (Item.Label.Text (1 .. Item.Label.Length)) & """ " &
                           (if Outcome = SB.Granted then "installed" else "absent: no launcher") & LF);
            end;
            return;
         end if;
         if Startup_Only_Denied (Role, R.Rights) then
            recordAuthority
              (newPID, Index, AUTH_SOURCE_MANIFEST, AUTH_REASON_STARTUP_REQUIRED,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), Role, 0);
            debugPrint ("procmgr: startup-only authority denied" & LF);
            return;
         end if;
         if Provider_Role > Maximum_Role then
            Outcome := SB.Not_Available;
            return;
         end if;
         --  COMP-001.5 & SEC-029.7 C5(3): Filter on EXACT Role (NOT Provider_Role!)
         --  so privileged procmgr/logstore sub-roles (launch=45, launch-remote=46,
         --  debug-session=48, domain-control=58, log-observer, log-control,
         --  process-observer) can NEVER bypass Pure_Worker or Login_Helper confinement!
         if pendingPureWorker
           and then Role /= DRIVER_PROCMGR
           and then Role /= DRIVER_LOGSTORE
         then
            Outcome := SB.Not_Available;
            recordAuthority
              (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), Role, 0);
            debugPrint ("procmgr: " & name & ": service role" &
                        Unsigned_64'Image (Role) &
                        " stripped for Pure_Worker activation" & LF);
            return;
         end if;
         if pendingLoginHelper
           and then Role /= DRIVER_PROCMGR
           and then Role /= DRIVER_LOGSTORE
           and then Role /= CuBit.TLS_Protocol.Service_Role
           and then Role /= CuBit.Secrets_Protocol.Service_Role
         then
            Outcome := SB.Not_Available;
            recordAuthority
              (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), Role, 0);
            debugPrint ("procmgr: " & name & ": service role" &
                        Unsigned_64'Image (Role) &
                        " stripped for Login_Helper activation" & LF);
            return;
         end if;
         --  COMP-001: Headless activation withholds desktop until Attach_UI;
         --  Offline/Vault Read_Only_Feed strips network services strictly.
         if pendingHeadlessActivation and then Provider_Role = DRIVER_DESKTOP then
            Outcome := SB.Not_Available;
            recordAuthority
              (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), Role, 0);
            debugPrint ("procmgr: " & name & ": desktop withheld for headless activation" & LF);
            return;
         end if;
         if pendingStripNetwork
           and then (Provider_Role = CuBit.TLS_Protocol.Service_Role
                     or else Provider_Role = DRIVER_NETSTACK)
         then
            Outcome := (if Item.Requirement = ST.Required
                        then SB.Refused_By_Policy else SB.Not_Available);
            recordAuthority
              (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), Role, 0);
            Warnings.Inform ("procmgr: " & name & ": network role" &
                             Unsigned_64'Image (Provider_Role) &
                             " stripped for Offline/Vault activation");
            return;
         end if;
         --  A Start_Child binding from the device manager (SUP-001): this
         --  request's label badged as the device it admitted says (an I2C
         --  target, a GPIO input), on the endpoint of the provider it names
         --  (the driver of that device's controller). Roles with a protocol
         --  tag keep theirs.
         for B in 1 .. pendingBindingCount loop
            declare
               Bound : CuBit.Child_Specs.Field_Text renames pendingBindings (B).Label;
            begin
               if Natural (Item.Label.Length) = Bound.Length
                 and then String (Item.Label.Text (1 .. Item.Label.Length)) = Bound.Data (1 .. Bound.Length)
               then
                  Issued_Tag := pendingBindings (B).Badge;
                  Bound_Provider := pendingBindings (B).Provider;
                  Supervisor_Badged := True;
               end if;
            end;
         end loop;
         if Bound_Provider /= CuBit.Child_Specs.No_Provider then
            Service := providerProcess (Provider_Role, From_Word (Bound_Provider), Fetched);
         else
            Service := providerFor (Provider_Role);
         end if;
         if Role = ACPI_PCI_Window_Exchange.Service_Role then
            Issued_Tag := ACPI_PCI_Window_Exchange.Backend_Tag;
         --  Debug-observe for the user session (DBG-001): procmgr's
         --  endpoint badged for Session_Debug_Operation alone; what it may
         --  observe is the session's debug envelope (Handle_Admission).
         elsif Role = CuBit.Launch_Handles.Session_Debug_Role then
            Issued_Tag := CuBit.Launch_Handles.Session_Debug_Tag;
         --  A Launch badge naming the user session (Session_Launch).
         elsif Role in Session_Launch.Launch_Role | Session_Launch.Remote_Launch_Role then
            Issued_Tag :=
              (if Session_Launch."=" (requesterBadge, Session_Launch.Remote_Badge)
               then Session_Launch.Remote_Launch_Tag
               else Session_Launch.Tag_Of (Role));
         elsif Role = CuBit.Graphics_Report.Observer_Role then
            Issued_Tag := CuBit.Graphics_Report.Observer_Tag;
         elsif Role = CuBit.Graphics_Report.Poster_Role then
            Issued_Tag := CuBit.Graphics_Report.Poster_Tag;
         elsif Role = CuBit.Snapshot_Protocol.Observer_Role then
            Issued_Tag := CuBit.Snapshot_Protocol.Observer_Tag;
         elsif Role = CuBit.Snapshot_Protocol.Control_Role then
            Issued_Tag := CuBit.Snapshot_Protocol.Control_Tag;
         elsif Role = Domain_Control_ABI.Domain_Control_Role then
            Issued_Tag := Domain_Control_ABI.Domain_Control_Tag;
         elsif FAP.Has_Policy (Mint_Role) then
            --  FOUND-001.1: Single declarative Foundation authority policy table
            --  (zero raw hex authorityTag literals, zero pkgId branching).
            --  Login Helpers run inside the caller's Trust Domain (confined by
            --  Is_Login_Helper_ELF + pendingLoginHelper), while direct requests
            --  for System_Only roles are strictly confined to System_Domain.
            if FAP.Is_System_Only (Mint_Role)
              and then Target_Domain /= DI.System_Domain
              and then not (pendingLoginHelper
                            and then (Mint_Role = FAP.Role_TLS_Login_Helper
                                      or else Mint_Role = FAP.Role_Secrets_Login_Help))
            then
               Close_Fetched;
               Outcome := SB.Refused_By_Policy;
               return;
            end if;
            if not pendingLoginHelper
              and then Mint_Role /= F.Role_ID (Role)
              and then Target_Domain /= DI.System_Domain
            then
               declare
                  Resolved_Tier : constant DP.Role_Tier :=
                    (case FAP.Policy_For (Mint_Role).Tier is
                        when FAP.Tier_Standard => DP.Standard_Role,
                        when FAP.Tier_Admin    => DP.Admin_Control,
                        when FAP.Tier_TCB      => DP.TCB_Hardware);
               begin
                  if Unsigned_64 (Mint_Role) > Unsigned_64 (Unsigned_32'Last)
                    or else not Domain_Role_Admitted
                      (Target_Domain => Target_Domain,
                       Kind          => sessionKind (REQ_SERVICE, Unsigned_32 (Mint_Role), R.Network),
                       Param0        => Unsigned_32 (Mint_Role),
                       Rights        => R.Rights,
                       Is_Boot_Plan  => attenuateFor = No_Process,
                       Manifest_Tier => DP.Role_Tier'Max (R.Tier, Resolved_Tier))
                  then
                     Close_Fetched;
                     Outcome := SB.Refused_By_Policy;
                     return;
                  end if;
               end;
            end if;
            if not Supervisor_Badged
              or else (Mint_Role /= FAP.Role_Secrets_Builder
                       and then Mint_Role /= FAP.Role_Secrets_Admin
                       and then Mint_Role /= FAP.Role_TPM_Vault)
            then
               Issued_Tag := F.Raw_Badge (FAP.Badge_Of (Mint_Role));
            end if;
         elsif (isLogObserver or isLogPublisher or isLogControl)
           and then Next_Log_Issuance /= 0
         then
            if isLogObserver then
               Issued_Tag := CuBit.Log_Protocol.Observer_Tag_Base +
                 Unsigned_64 (Next_Log_Issuance);
            elsif isLogControl then
               Issued_Tag := CuBit.Log_Protocol.Control_Tag (Unsigned_64 (Next_Log_Issuance));
            else
               Issued_Tag := CuBit.Log_Protocol.Publisher_Tag
                 (CuBit.Log_Protocol.Bootstrap_Budget, Unsigned_64 (Next_Log_Issuance));
            end if;
            if Next_Log_Issuance = Unsigned_32
              (CuBit.Log_Protocol.Publication_Issuance'Last)
            then
               Next_Log_Issuance := 0;
            else
               Next_Log_Issuance := Next_Log_Issuance + 1;
            end if;
         end if;
         if (isMetricObserver or isMetricPublisher) and then Next_Metric_Issuance /= 0 then
            Issued_Tag :=
              (if isMetricObserver
               then CuBit.Metric_Protocol.Observer_Tag (Unsigned_64 (Next_Metric_Issuance))
               else CuBit.Metric_Protocol.Publisher_Tag (Unsigned_64 (Next_Metric_Issuance)));
            --  Never wrap: exhaustion denies issuance.
            Next_Metric_Issuance :=
              (if Next_Metric_Issuance = Unsigned_32'Last then 0 else Next_Metric_Issuance + 1);
         end if;
         if isProcessObserver and then Next_Process_Issuance /= 0 then
            Issued_Tag := CuBit.Process_Observer.Observer_Tag (Next_Process_Issuance);
            Next_Process_Issuance :=
              (if Next_Process_Issuance = Unsigned_32'Last then 0 else Next_Process_Issuance + 1);
         end if;

         if (isLogObserver or isLogPublisher or isLogControl
             or isMetricObserver or isMetricPublisher or isProcessObserver)
           and then Issued_Tag = 0
         then
            recordAuthority
              (newPID, Index, AUTH_SOURCE_MANIFEST, AUTH_REASON_MINT_FAILED,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), Role, 0);
            debugPrint ("procmgr: telemetry issuance exhausted" & LF);
            Close_Fetched;
            return;
         elsif not Valid (Service) then
            recordAuthority
              (newPID, Index, AUTH_SOURCE_MANIFEST, AUTH_REASON_SERVICE_MISSING,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), Role, 0);
            Outcome := SB.Not_Available;
            if Item.Requirement = ST.Required then
               debugPrint ("procmgr: service not found, role" & Unsigned_64'Image (Role) & LF);
            else
               --  Every check passed but the provider: keep the decision,
               --  to introduce the program when a provider starts
               --  (CuBit.Late_Introduction). Not for a supervisor's binding
               --  (that names one provider instance).
               declare
                  Into : LIL.Slot_Count := 0;
               begin
                  if Bound_Provider = CuBit.Child_Specs.No_Provider then
                     LIL.Keep
                       (Late, (Holder => To_Word (newPID), Index => Unsigned_64 (Index),
                               Role => Provider_Role, Rights => Unsigned_64 (R.Rights),
                               Tag => Issued_Tag, Way => LIL.Saved_Reply,
                               Waiting => False), Into);
                  end if;
                  Late_Kept := Late_Kept or else Into /= 0;
                  Warnings.Inform
                    ("procmgr: " & name & ": optional service """ &
                     String (Item.Label.Text (1 .. Item.Label.Length)) &
                     """ not running; started without it" &
                     (if Into /= 0 then "; introduced when it starts" else ""));
               end;
               Logged := True;
            end if;
            return;
         end if;
         --  CTX-001: Ensure any System-domain service endpoint handed to a
         --  non-System child is marked as a kernel Broker_Endpoint through the
         --  single broker grant funnel; fail loudly if policy marking fails.
         if Target_Domain /= DI.System_Domain
           and then H.Valid (PH.Domain_Authority)
           and then Valid (Service)
         then
            declare
               Broker_OK : Boolean := False;
            begin
               Ensure_System_Broker_Endpoint
                 (Service,
                  "service " & String (Item.Label.Text (1 .. Item.Label.Length)) &
                  " for " & name,
                  Broker_OK);
               if not Broker_OK then
                  Close_Fetched;
                  Outcome := SB.Refused_By_Policy;
                  return;
               end if;
            end;
            if Provider_Role = Unsigned_64 (DP.Role_Models) then
               Sync_Models_Broker_If_Ready;
            end if;
         end if;
         Install ((if Issued_Tag /= 0 then Badged (Service, Kept, Issued_Tag)
                   else Copy (Service, Kept)), Handle, Outcome);
         Close_Fetched;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_MANIFEST,
            (if Outcome = SB.Granted then AUTH_REASON_MANIFEST_REQUEST else AUTH_REASON_MINT_FAILED),
            CAP_TYPE_ENDPOINT, True, Outcome = SB.Granted, Mask (Kept), Provider_Role, Issued_Tag);
         if Outcome = SB.Granted then
            noteService (newPID, R.Param0, Mask (Kept));
            if Provider_Role = DRIVER_DESKTOP and then Issued_Tag = 0 then
               Desktop_Client_Granted := True;
               Desktop_Client_Rights  := Unsigned_64 (R.Rights);
            elsif Provider_Role = DRIVER_WIFI and then Issued_Tag = 0 then
               Wifi_Client_Granted := True;
               Wifi_Client_Rights  := Unsigned_64 (R.Rights);
            elsif FAP.Is_Bluetooth_Role (F.Role_ID (Role)) then
               Bluetooth_Client_Granted := True;
               Bluetooth_Client_Rights  := Unsigned_64 (R.Rights);
               Bluetooth_Client_Role    := F.Role_ID (Role);
            end if;
            if Supervisor_Badged then
               debugPrint ("procmgr: " & name & ": " & String (Item.Label.Text (1 .. Item.Label.Length)) &
                           " badged by its supervisor's binding" & LF);
            end if;
         end if;
      end Mint_Service;

      --  A notification over one role: input publishers and focus consumers,
      --  and the registrations procmgr's policy approves for this identity.
      procedure Mint_Notification
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         Role : constant Unsigned_64 := Unsigned_64 (R.Param0);
         Kept : constant H.Rights := Manifest_Rights (Unsigned_64 (R.Rights));
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Role = 0 or else Role > Maximum_Role
           or else not registrationAllowed (Role, pkgId (1 .. pkgIdLen), systemStartup)
         then
            recordAuthority
              (newPID, Index, AUTH_SOURCE_IDENTITY_POLICY, AUTH_REASON_PACKAGE_ID,
               CAP_TYPE_NOTIFICATION, True, False, Mask (Kept), Role, 0);
            debugPrint ("procmgr: notification role" & Unsigned_64'Image (Role) &
                        " not allowed for " & pkgId (1 .. pkgIdLen) & LF);
            return;
         end if;
         --  An input role's publish notification (Read: publication; Write
         --  is registration) carries the input badge, which Desktop requires
         --  of every source report.
         Install ((if CuBit.Input.Is_Input_Role (Role) and then Kept = H.Read_Only
                   then Badged (PH.Notifications, Kept, Role, 1, CuBit.Input.Publisher_Tag)
                   else Narrowed (PH.Notifications, Kept, Role, 1)), Handle, Outcome);
         recordAuthority
           (newPID, Index, AUTH_SOURCE_IDENTITY_POLICY, AUTH_REASON_PACKAGE_ID,
            CAP_TYPE_NOTIFICATION, True, Outcome = SB.Granted, Mask (Kept), Role, 0);
         if Outcome = SB.Granted then
            --  Write is registration: this process may provide the role.
            if Kept.Write and then Role <= Unsigned_64 (DP.Service_Role_Index'Last) then
               declare
                  Idx      : constant DP.Service_Role_Index := DP.Service_Role_Index (Role);
                  Reg_Tier : constant DP.Role_Tier :=
                    DP.Role_Tier'Max
                      (R.Tier,
                       (if View.Has_Hardware then DP.TCB_Hardware else DP.Standard_Role));
               begin
                  Live_Role_Tiers (Idx) := DP.Role_Tier'Max (Live_Role_Tiers (Idx), Reg_Tier);
               end;
            end if;
            if Kept.Write and then Launched_Service_Role (Role) then
               Provides (Role) := True;
               Registrants (Role) := newPID;
               Registrant_Ready_By (Role) :=
                 CuBit.Monotonic.Milliseconds + Unsigned_64 (readyDeadlineMs);
               --  CTX-001: Mark shared System-domain broker mailboxes as kernel
               --  Broker_Endpoints so non-System Trust Domains may call them
               --  through the Trust Domain membrane.
               if H.Valid (PH.Domain_Authority)
                 and then Valid (mailboxOf (newPID))
                 and then (Role = DRIVER_DESKTOP
                           or else Role = DRIVER_DISPLAY
                           or else Role = CuBit.File_Picker_Protocol.Service_Role
                           or else Role = CuBit.Secrets_Protocol.Service_Role
                           or else Role = DRIVER_LOGSTORE
                           or else Role = DRIVER_CLOCK
                           or else Role = CuBit.TLS_Protocol.Service_Role
                           or else Role = F.Raw_Role (FAP.Provider_Power)
                           or else Role = DRIVER_LEXICON
                           or else Role = CuBit.Metric_Protocol.Publisher_Service_Role
                           or else Role = CuBit.Installer_Protocol.Service_Role
                           or else Role = CuBit.Llm_Protocol.Service_Role
                           or else Role = CuBit.Snapshot_Protocol.Service_Role
                           or else Role = Unsigned_64 (DP.Role_Models)
                           or else Role = Unsigned_64 (DP.Role_Camera)
                           or else Role = Unsigned_64 (DP.Role_Bluetooth)
                           or else Role = DRIVER_ACPI)
               then
                  declare
                     Broker_OK : Boolean := False;
                  begin
                     Ensure_System_Broker_Endpoint
                       (mailboxOf (newPID),
                        "registered broker role" & Unsigned_64'Image (Role) &
                        " (" & name & ")",
                        Broker_OK);
                     if not Broker_OK then
                        Outcome := SB.Refused_By_Policy;
                     end if;
                  end;
               end if;
            end if;
         end if;
      end Mint_Notification;

      --  The boot framebuffer's pages (devmgr's handle); MAPFB checks them.
      procedure Mint_Framebuffer
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         Kept : constant H.Rights := Manifest_Rights (Unsigned_64 (R.Rights));
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Not_Available;
         if Valid (PH.Framebuffer) then
            Install (Copy (PH.Framebuffer, Kept), Handle, Outcome);
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_MANIFEST, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_DEVICE_MEM, True, Outcome = SB.Granted, Mask (Kept), 0, 0);
         if Outcome /= SB.Granted then
            Warnings.Warn
              ("procmgr: framebuffer refused" &
               (if Valid (PH.Framebuffer) then "" else " (no framebuffer pages configured)") &
               " for pid" & Image (newPID));
         end if;
      end Mint_Framebuffer;

      --  A network scope: netstack installs it and names it by a tag, which
      --  badges the child's copy of procmgr's netstack endpoint.
      procedure Mint_Network
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         scope : CuBit.Network_Authority.Scope;
         valid_Scope : Boolean;
         request : Message := NULL_MESSAGE;
         resultTag : MessageTag;
         Kept : constant H.Rights := Manifest_Rights (Unsigned_64 (R.Rights));
         --  The launcher's grant this scope is passed on within, or 0.
         Parent_Tag : Unsigned_64;
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if pendingStripNetwork then
            declare
               use type ST.Need;
            begin
               Outcome := (if View.Declared.Entries (Index).Requirement = ST.Required
                           then SB.Refused_By_Policy else SB.Not_Available);
            end;
            recordAuthority
              (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
               CAP_TYPE_ENDPOINT, True, False, Mask (Kept), 0, 0);
            Warnings.Inform ("procmgr: " & name & ": raw network scope stripped for Offline/Vault activation");
            return;
         end if;
         --  Decoded by readManifest (Denied_Scope, never valid, if it was not).
         scope := R.Network;
         valid_Scope := CuBit.Network_Authority.Valid (scope);
         --  A launched child's scope lies within one its launcher was
         --  granted (Launch_Attenuation); a plan entry's, as the plan says.
         if not (valid_Scope
                 and then (if attenuateFor /= No_Process
                           then (if launchSession
                                 then CuBit.Network_Authority.Includes
                                   (CuBit.Network_Authority.Broad_Outbound_TCP, scope)
                                 else launcherNetworkCovers (scope))
                           else Allows (approveNetwork, scope))
                 and then R.Rights = 3 and then Valid (PH.Netstack))
         then
            debugPrint ("procmgr: network scope denied (not approved or invalid)" & LF);
            return;
         end if;
         Parent_Tag := (if attenuateFor /= No_Process then launcherNetworkTag (scope) else 0);
         --  A launched child whose launcher holds a scope covering its own
         --  (session launches included: Ladybird's Hub and RequestServers)
         --  is installed within the launcher's grant and reserves nothing
         --  more (NET-001): netstack makes it under that grant, then gives it
         --  its network, and the whole chain shares what its root reserved.
         --  Any other (a plan entry, a launch whose launcher holds no such
         --  scope) is a root, reserved from netstack's capacity.
         if Parent_Tag /= 0 then
            request.tag.label := CuBit.Network_Authority.OP_INSTALL_SCOPE_WITHIN;
            request.tag.length := CuBit.Network_Authority.Install_Within_Words;
            request.words (0) := To_Word (newPID);
            request.words (1) := Parent_Tag;
            request.words (2) := To_Word (attenuateFor);
            request.words (3) := CuBit.Network_Authority.Descriptor (scope);
         else
            request.tag.label := CuBit.Network_Authority.OP_INSTALL_SCOPE;
            request.tag.length := CuBit.Network_Authority.Install_Scope_Words;
            request.words (0) := To_Word (newPID);
            request.words (1) := CuBit.Net_Address.Word (scope.Network, 0);
            request.words (2) := CuBit.Net_Address.Word (scope.Network, 1);
            request.words (3) := CuBit.Network_Authority.Descriptor (scope);
         end if;
         resultTag := capCall (PH.Network_Policy, request, CuBit.Messages.Wait_Forever);
         if resultTag.label /= REPLY_OK or else request.words (0) not in
           CuBit.Network_Authority.First_Grant_Tag .. CuBit.Network_Authority.Last_Grant_Tag
         then
            debugPrint ("procmgr: netstack refused the network scope (NOT_AVAILABLE)" & LF);
            Outcome := SB.Not_Available;
            return;
         end if;
         if Parent_Tag /= 0 then
            declare
               Placed : constant Unsigned_64 := request.words (0);
            begin
               request := NULL_MESSAGE;
               request.tag.label := CuBit.Network_Authority.OP_PLACE_SCOPE;
               request.tag.length := CuBit.Network_Authority.Place_Scope_Words;
               request.words (0) := To_Word (newPID);
               request.words (1) := Placed;
               request.words (2) := CuBit.Net_Address.Word (scope.Network, 0);
               request.words (3) := CuBit.Net_Address.Word (scope.Network, 1);
               resultTag := capCall (PH.Network_Policy, request, CuBit.Messages.Wait_Forever);
               if resultTag.label /= REPLY_OK then
                  request := NULL_MESSAGE;
                  request.tag.label := CuBit.Network_Authority.OP_RELEASE_SCOPE;
                  request.tag.length := 2;
                  request.words (0) := To_Word (newPID);
                  request.words (1) := Placed;
                  resultTag := capCall (PH.Network_Policy, request, CuBit.Messages.Wait_Forever);
                  debugPrint ("procmgr: netstack refused the network scope's network" & LF);
                  Outcome := SB.Not_Available;
                  return;
               end if;
               request.words (0) := Placed;
            end;
         end if;
         declare
            authorityTag : constant Unsigned_64 := request.words (0);
         begin
            Install (Badged (PH.Netstack, Kept, authorityTag), Handle, Outcome);
            recordAuthority
              (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
               CAP_TYPE_ENDPOINT, True, Outcome = SB.Granted, Mask (Kept),
               DRIVER_NETSTACK, authorityTag);
            if Outcome = SB.Granted then
               noteNetwork (newPID, scope, authorityTag);
            end if;
            if Outcome /= SB.Granted then
               request := NULL_MESSAGE;
               request.tag.label := CuBit.Network_Authority.OP_RELEASE_SCOPE;
               request.tag.length := 2;
               request.words (0) := To_Word (newPID);
               request.words (1) := authorityTag;
               resultTag := capCall (PH.Network_Policy, request, Deadline_After (2_000));
            end if;
         end;
      end Mint_Network;

      --  The firmware snapshot reader (FIRMWARE_SNAPSHOT): a read-only copy
      --  of devmgr's root, only for a program the trusted startup plan
      --  started and approved, (firmware-snapshot approve-declared). The
      --  request itself (read only, no parameters) is never approval.
      procedure Mint_Firmware_Snapshot
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Manifest_Rights (Unsigned_64 (R.Rights)) /= H.Read_Only or else R.Param0 /= 0 or else R.Param1 /= 0 then
            Warnings.Warn ("procmgr: firmware snapshot request malformed for pid" & Image (newPID));
         elsif not (systemStartup and then approveFirmwareSnapshot) then
            Warnings.Warn ("procmgr: firmware snapshot refused: " & name &
                           " is not approved by the startup plan");
         elsif not Valid (PH.Firmware_Snapshot_Reader) then
            Outcome := SB.Not_Available;
            Warnings.Warn ("procmgr: firmware snapshot refused: no reader configured");
         else
            Install (Copy (PH.Firmware_Snapshot_Reader, H.Read_Only), Handle, Outcome);
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_FIRMWARE_SNAPSHOT, True, Outcome = SB.Granted, Mask (H.Read_Only), 0, 0);
      end Mint_Firmware_Snapshot;

      --  The platform power object (Request.Platform_Power, KERN-004): a
      --  Write-only copy of devmgr's root, only for a program the trusted
      --  startup plan started and approved, (platform-power
      --  approve-declared). The request itself is never approval.
      procedure Mint_Platform_Power
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Manifest_Rights (Unsigned_64 (R.Rights)) /= H.Write_Only
           or else R.Param0 /= 0 or else R.Param1 /= 0
         then
            Warnings.Warn ("procmgr: platform power request malformed for pid" & Image (newPID));
         elsif not (systemStartup and then approvePlatformPower) then
            Warnings.Warn ("procmgr: platform power refused: " & name &
                           " is not approved by the startup plan");
         elsif not Valid (PH.Platform_Power_Object) then
            Outcome := SB.Not_Available;
            Warnings.Warn ("procmgr: platform power refused: no object configured");
         else
            Install (Copy (PH.Platform_Power_Object, H.Write_Only), Handle, Outcome);
            if Outcome = SB.Granted then
               debugPrint ("procmgr: " & name & " pid" & Image (newPID) &
                           ": platform power object installed (write)" & LF);
            end if;
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_PLATFORM_POWER, True, Outcome = SB.Granted, Mask (H.Write_Only), 0, 0);
      end Mint_Platform_Power;

      --  Real-time CPU (SCHED-001): the manifest's (request-scheduling ...)
      --  share, narrowed from devmgr's program-sized copy, with no rights
      --  of its own to pass on. Any program procmgr launches may hold one
      --  within that bound (an app's audio thread, so a slow frame drops a
      --  frame and never a period); the kernel admits a reservation only
      --  while the system's real-time total stays within its share.
      procedure Mint_Scheduling
        (Index : ST.Entry_Index; Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if View.Scheduling_Period = 0 then
            Warnings.Warn ("procmgr: scheduling request without a share for pid" & Image (newPID));
         elsif not H.Valid (PH.Program_Scheduling) then
            Outcome := SB.Not_Available;
            Warnings.Warn ("procmgr: scheduling refused: no authority configured");
         else
            Install (H.Narrowed (PH.Program_Scheduling, View.Scheduling_Budget,
                                 View.Scheduling_Period),
                     Handle, Outcome);
            debugPrint ("procmgr: " & name & " pid" & Image (newPID) & ": real-time share" &
                        Unsigned_64'Image (View.Scheduling_Budget) & " us of" &
                        Unsigned_64'Image (View.Scheduling_Period) & " us " &
                        (if Outcome = SB.Granted then "installed" else "refused") & LF);
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_MANIFEST, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_SCHEDULING, True, Outcome = SB.Granted, 0,
            View.Scheduling_Budget, View.Scheduling_Period);
      end Mint_Scheduling;

      --  The kernel trace object (Request.Trace, Trace_ABI): a Write-only
      --  copy of devmgr's root, only for a program the trusted startup
      --  plan started and approved, (trace approve-declared): the
      --  benchmarks. The request itself is never approval.
      procedure Mint_Trace
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Manifest_Rights (Unsigned_64 (R.Rights)) /= H.Write_Only
           or else R.Param0 /= 0 or else R.Param1 /= 0
         then
            Warnings.Warn ("procmgr: trace request malformed for pid" & Image (newPID));
         elsif not (systemStartup and then approveTrace) then
            Warnings.Warn ("procmgr: trace refused: " & name &
                           " is not approved by the startup plan");
         elsif not Valid (PH.Trace_Object) then
            Outcome := SB.Not_Available;
            Warnings.Warn ("procmgr: trace refused: no object configured");
         else
            Install (Copy (PH.Trace_Object, H.Write_Only), Handle, Outcome);
            if Outcome = SB.Granted then
               debugPrint ("procmgr: " & name & " pid" & Image (newPID) &
                           ": trace object installed (write)" & LF);
            end if;
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_TRACE, True, Outcome = SB.Granted, Mask (H.Write_Only), 0, 0);
      end Mint_Trace;

      --  The test console object (Kernel_Object.Test_Console,
      --  Test_Console_ABI): a Write-only copy of devmgr's root, only for a
      --  program the trusted startup plan started and approved,
      --  (test-console approve-declared): test builds' logstore. The
      --  request itself is never approval.
      procedure Mint_Test_Console
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Manifest_Rights (Unsigned_64 (R.Rights)) /= H.Write_Only
           or else R.Param0 /= 0 or else R.Param1 /= 0
         then
            Warnings.Warn ("procmgr: test console request malformed for pid" & Image (newPID));
         elsif not (systemStartup and then approveTestConsole) then
            Warnings.Warn ("procmgr: test console refused: " & name &
                           " is not approved by the startup plan");
         elsif not Valid (PH.Test_Console_Object) then
            Outcome := SB.Not_Available;
            Warnings.Warn ("procmgr: test console refused: no object configured");
         else
            Install (Copy (PH.Test_Console_Object, H.Write_Only), Handle, Outcome);
            if Outcome = SB.Granted then
               debugPrint ("procmgr: " & name & " pid" & Image (newPID) &
                           ": test console object installed (write)" & LF);
            end if;
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_TEST_CONSOLE, True, Outcome = SB.Granted, Mask (H.Write_Only), 0, 0);
      end Mint_Test_Console;

      --  The VM creation authority (Kernel_Object.VM_Create, VMM-001,
      --  docs/hypervisor.md): procmgr is the root issuer of VM creation. A
      --  Write-only copy of devmgr's root, only for a program the trusted
      --  startup plan started and approved, (vm-create approve-declared).
      --  The request itself is never approval.
      procedure Mint_VM_Create
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Manifest_Rights (Unsigned_64 (R.Rights)) /= H.Write_Only
           or else R.Param0 /= 0 or else R.Param1 /= 0
         then
            Warnings.Warn ("procmgr: VM creation request malformed for pid" & Image (newPID));
         elsif not (systemStartup and then approveVMCreate) then
            Warnings.Warn ("procmgr: VM creation refused: " & name &
                           " is not approved by the startup plan");
         elsif not Valid (PH.VM_Create_Authority) then
            Outcome := SB.Not_Available;
            Warnings.Warn ("procmgr: VM creation refused: no authority configured");
         else
            Install (Copy (PH.VM_Create_Authority, H.Write_Only), Handle, Outcome);
            if Outcome = SB.Granted then
               debugPrint ("procmgr: " & name & " pid" & Image (newPID) &
                           ": VM creation authority installed (write)" & LF);
            end if;
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_VM_CREATE, True, Outcome = SB.Granted, Mask (H.Write_Only), 0, 0);
      end Mint_VM_Create;

      --  The ACPI hardware windows (Request.ACPI_Hardware): only for a program
      --  the trusted startup plan started and approved, (acpi-hardware
      --  approve-declared). Each window devmgr grants is installed as its own
      --  read-write I/O-port capability (no Grant), exactly its range; a window
      --  devmgr refuses (another holder has a port of it) is left out, never
      --  narrowed or widened. The declared entry holds the first window's
      --  handle; the windows are appended after the table is built.
      procedure Mint_ACPI_Resource_Window
        (Index : ST.Entry_Index; Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         use type H.ABI.Kind;
         Actual : constant HIPC.Description :=
           (if CMOS_Boot_Valid then HIPC.Describe (CMOS_Boot_Ports)
            else (Current => False, Why => H.ABI.Invalid_Handle));
      begin
         Handle := ST.No_Handle; Outcome := SB.Refused_By_Policy;
         if CMOS_Window.Status /= CMOS_Windows.Admitted or else CMOS_Window.Binding /= Index
           or else not CMOS_Boot_Valid
           or else (CMOS_Recipient /= No_Process and then CMOS_Recipient /= newPID)
         then return; end if;
         case CMOS_Window.Kind is
            when CMOS_Windows.System_CMOS_Window =>
               if not Actual.Current or else Actual.Kind /= H.ABI.IO_Ports
                 or else Actual.Object /= CMOS_Wire.First_Port
                 or else Actual.Parameter /= Unsigned_64 (CMOS_Window.Ports)
                 or else Actual.Parameter /= CMOS_Wire.Port_Count (CMOS_Boot_Receipt.Device)
                 or else Actual.Held /= Read_Write_Grant
               then return; end if;
               -- The selected named lane belongs to ACPI_Hardware approval,
               -- not to the ordinary SystemIO/FADT register-window list.
               Install (Copy (CMOS_Boot_Ports, H.Read_Write), Handle, Outcome);
               if Outcome = SB.Granted then
                  CMOS_Recipient := newPID;
                  debugPrint ("procmgr: ACPI CMOS window installed for " & name & LF);
               end if;
            when CMOS_Windows.No_Window => null;
         end case;
      end Mint_ACPI_Resource_Window;

      procedure Mint_ACPI_Hardware
        (R : Caps_Request; Index : ST.Entry_Index; Item : ST.Startup_Entry;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         package AX renames CuBit.ACPI_Window_Exchange;
         package AF renames CuBit.ACPI_Fixed_Windows;
         Windows : AF.Window_List;

         --  ACPI's SCI (CuBit.ACPI_Window_Exchange, SCI_Request): devmgr
         --  resolves the line from its own sealed FADT and MADT and gives
         --  it with Grant; procmgr routes it to the child (the kernel
         --  refuses a trigger/polarity another owner disagrees with) and
         --  installs a read-only copy. Every refusal is logged with its
         --  typed reason and leaves an Absent entry.
         procedure Mint_ACPI_SCI is
            package LA renames Interrupt_Line_ABI;
            use type LA.Route_Outcome;
            use type AX.SCI_Refusal;
            Request : Message := NULL_MESSAGE;
            Received : HIPC.Carried;
            Tag : MessageTag;
            Placed : SB.Mint_Outcome := SB.Not_Available;
            Data_Entries : constant Natural := (if ACPI_Data_Word /= ST.No_Handle then 1 else 0);
         begin
            ACPI_SCI_Asked := True;
            if View.Declared.Count + SB.Self_Entries + ACPI_Window_Total + ACPI_Memory_Total
                 + Data_Entries + 1 > ST.Maximum_Entries
            then
               Warnings.Warn ("procmgr: ACPI SCI refused for " & name &
                              ": STARTUP_TABLE_FULL (no entry left for it)");
               return;
            end if;
            Request.tag := (label => AX.SCI_Request, length => AX.SCI_Request_Words,
                            protocol => 0, ipc => <>, reserved => 0);
            --  devmgr reads two sealed tables and answers at once; past the
            --  deadline the SCI is refused, never waited on.
            Tag := HIPC.Call_Accepting
              (PH.Device_Manager, Request, Deadline_After (AX.SCI_Request_Deadline_Ms), Received);
            if Tag.label /= AX.Reply_OK then
               declare
                  Reason : constant Unsigned_64 := Request.words (AX.Reason_Word);
                  Detail : constant Unsigned_64 := Request.words (AX.Detail_Word);
                  Ignore : HIPC.Close_Result := HIPC.Close (Received);
               begin
                  Warnings.Warn
                    ("procmgr: ACPI SCI refused for " & name & ": " &
                     (if Tag.label = AX.Reply_Error and then Tag.length = AX.SCI_Error_Words
                        and then Reason <= AX.SCI_Refusal'Pos (AX.SCI_Refusal'Last)
                      then AX.SCI_Refusal'Image (AX.SCI_Refusal'Val (Reason)) &
                           (if AX.SCI_Refusal'Val (Reason) = AX.Firmware_Refused
                              and then Detail <= CuBit.ACPI_SCI_Route.Refusal'Pos
                                                   (CuBit.ACPI_SCI_Route.Refusal'Last)
                            then " " & CuBit.ACPI_SCI_Route.Refusal'Image
                                         (CuBit.ACPI_SCI_Route.Refusal'Val (Detail))
                            else "")
                      else "DEVICE_MANAGER_UNAVAILABLE"));
               end;
               return;
            end if;
            declare
               Taken : constant HIPC.Accepted_Interrupt := HIPC.Accept_Interrupt (Received);
               Vector : constant Unsigned_64 := Request.words (AX.Vector_Word);
               Route : constant Unsigned_64 := Request.words (AX.Route_Word);
               Routed : LA.Route_Outcome := LA.Not_A_Line;
               Ignore : HIPC.Close_Result;
            begin
               if not Taken.OK then
                  Warnings.Warn ("procmgr: ACPI SCI refused for " & name &
                                 ": NOT_TRANSFERRED " & H.Refusal'Image (Taken.Why));
                  return;
               end if;
               if Vector in LA.First_Vector .. LA.Last_Vector and then LA.Defined_Route (Route) then
                  Routed := CuBit.Handles.Lines.Route
                    (LA.Line_Vector (Vector), newPID, LA.CPU_Of (Route), LA.Trigger_Of (Route),
                     LA.Polarity_Of (Route), Child.Control, Taken.Value);
               end if;
               if Routed = LA.Routed then
                  Install (Copy (Taken.Value, H.Read_Only), ACPI_SCI_Word, Placed);
                  if Placed = SB.Granted then
                     debugPrint ("procmgr: ACPI SCI line" & Unsigned_64'Image (Vector) & " (GSI" &
                                 Unsigned_64'Image (Request.words (AX.GSI_Word)) & ", " &
                                 (case LA.Trigger_Of (Route) is
                                    when LA.Level => "level", when LA.Edge => "edge") & "/" &
                                 (case LA.Polarity_Of (Route) is
                                    when LA.Active_Low => "active-low",
                                    when LA.Active_High => "active-high") &
                                 (if Request.words (AX.Overridden_Word) = 1
                                  then ", MADT override" else ", default") &
                                 ") routed to " & name & LF);
                  else
                     ACPI_SCI_Word := ST.No_Handle;
                     Warnings.Warn ("procmgr: ACPI SCI refused for " & name & ": INSTALL_" &
                                    SB.Mint_Outcome'Image (Placed));
                  end if;
               else
                  Warnings.Warn ("procmgr: ACPI SCI refused for " & name & ": ROUTE_" &
                                 LA.Route_Outcome'Image (Routed));
               end if;
               Ignore := HIPC.Close (Taken.Value);
            end;
         end Mint_ACPI_SCI;
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Manifest_Rights (Unsigned_64 (R.Rights)) /= H.Read_Write or else R.Param0 /= 0
           or else R.Param1 /= 0 or else Item.Label.Length > AHA.Maximum_Binding_Length
         then
            Warnings.Warn ("procmgr: ACPI hardware request malformed for pid" & Image (newPID));
         elsif not (systemStartup and then approveACPIHardware) then
            Warnings.Warn ("procmgr: ACPI hardware refused: " & name &
                           " is not approved by the startup plan");
         else
            Windows := acpiWindows;
            if View.Declared.Count + SB.Self_Entries + Windows.Count > ST.Maximum_Entries then
               Outcome := SB.Limit_Reached;
               Warnings.Warn ("procmgr: ACPI hardware refused: " & name &
                              "'s startup table has no room for its windows");
            else
               Outcome := SB.Granted;
               for W of Windows.Windows (1 .. Windows.Count) loop
                  declare
                     procedure Ask_IO_Window
                       (First : Unsigned_16; Count : Unsigned_32; Placed : out SB.Mint_Outcome)
                     is
                        Request : Message := NULL_MESSAGE;
                        Received : HIPC.Carried;
                        Tag : MessageTag;
                        Word : Unsigned_64 := ST.No_Handle;
                     begin
                        Placed := SB.Not_Available;
                        if ACPI_Window_Total = AHA.Maximum_IO_Windows then
                           Placed := SB.Limit_Reached;
                           return;
                        end if;
                        Request.tag := (label => AX.Window_Request, length => AX.Request_Words,
                                        protocol => 0, ipc => <>, reserved => 0);
                        Request.words (AX.First_Word) := Unsigned_64 (First);
                        Request.words (AX.Count_Word) := Unsigned_64 (Count);
                        Tag := HIPC.Call_Accepting
                          (PH.Device_Manager, Request, CuBit.Messages.Wait_Forever, Received);
                        if Tag.label = AX.Reply_OK then
                           declare
                              Taken : constant HIPC.Accepted_IO_Ports := HIPC.Accept_IO_Ports (Received);
                              Ignore : HIPC.Close_Result;
                           begin
                              if Taken.OK then
                                 Install (Copy (Taken.Value, H.Read_Write), Word, Placed);
                                 Ignore := HIPC.Close (Taken.Value);
                              else
                                 Ignore := HIPC.Close (Received);
                              end if;
                           end;
                        else
                           declare
                              Ignore : constant HIPC.Close_Result := HIPC.Close (Received);
                              pragma Unreferenced (Ignore);
                           begin
                              null;
                           end;
                        end if;
                        if Placed = SB.Granted then
                           ACPI_Window_Total := ACPI_Window_Total + 1;
                           ACPI_Window_Words (ACPI_Window_Total) := Word;
                        end if;
                     end Ask_IO_Window;

                     Placed : SB.Mint_Outcome;
                  begin
                     Ask_IO_Window (W.First, W.Count, Placed);
                     if Placed = SB.Granted then
                        null;
                     elsif Placed in SB.Limit_Reached | SB.Out_Of_Memory then
                        Outcome := Placed;   --  the child's table: the launch fails
                     else
                        Warnings.Warn ("procmgr: ACPI window" & Unsigned_16'Image (W.First) & " +" &
                                       Unsigned_32'Image (W.Count) & " left out for " & name &
                                       ": devmgr refused it (its ports are held)");
                        --  If AML scanning widened a FADT/ECDT fixed block into a range held by
                        --  another driver (e.g., DSDT 0x60..0x64 swallowing ECDT EC port 0x62
                        --  while ps2.drv holds 0x60/0x64), still grant the original fixed block.
                        for F of ACPI_Fixed_Blocks.Windows (1 .. ACPI_Fixed_Blocks.Count) loop
                           if F.First >= W.First
                             and then AF.Last_Plus_One (F) <= AF.Last_Plus_One (W)
                             and then F.Count < W.Count
                           then
                              Ask_IO_Window (F.First, F.Count, Placed);
                              if Placed in SB.Limit_Reached | SB.Out_Of_Memory then
                                 Outcome := Placed;
                                 exit;
                              elsif Placed /= SB.Granted then
                                 Warnings.Warn ("procmgr: ACPI fixed block" & Unsigned_16'Image (F.First) &
                                                " +" & Unsigned_32'Image (F.Count) & " also refused for " & name);
                              end if;
                           end if;
                        end loop;
                     end if;
                  end;
                  exit when Outcome /= SB.Granted;
               end loop;
               --  The firmware-memory windows (slice 2): devmgr's ACPI NVS
               --  runs and FACS page, each the kernel's root exactly,
               --  installed read-write without grant, until devmgr has no
               --  further window. Each must fit the child's startup table.
               -- Then devmgr's PCI configuration roots (the MCFG allocations):
               -- installed read only, and only for a program the startup
               -- plan approves with acpi-pci-config (user decision
               -- 2026-12-01: acpi.svc reads PCI configuration from windows
               -- granted at launch, never asking at run time).
               if Outcome = SB.Granted then
                  for K in AHA.Memory_Window_Number loop
                     declare
                        Request : Message := NULL_MESSAGE;
                        Received : HIPC.Carried;
                        Tag : MessageTag;
                        Placed : SB.Mint_Outcome := SB.Not_Available;
                        Word : Unsigned_64 := ST.No_Handle;
                        Skipped_PCI : Boolean := False;
                     begin
                        Request.tag := (label => AX.Memory_Window_Request, length => AX.Request_Words,
                                        protocol => 0, ipc => <>, reserved => 0);
                        Request.words (AX.Window_Word) := Unsigned_64 (K);
                        Tag := HIPC.Call_Accepting
                          (PH.Device_Manager, Request, CuBit.Messages.Wait_Forever, Received);
                        if Tag.label /= AX.Reply_OK then
                           declare
                              Ignore : constant HIPC.Close_Result := HIPC.Close (Received);
                              pragma Unreferenced (Ignore);
                           begin
                              null;
                           end;
                           exit;
                        end if;
                        declare
                           Taken : constant HIPC.Accepted_Device_Memory :=
                             HIPC.Accept_Device_Memory (Received);
                           What : constant HIPC.Description :=
                             (if Taken.OK then HIPC.Describe (Taken.Value)
                              else (Current => False, Why => H.ABI.Invalid_Handle));
                           Ignore : HIPC.Close_Result;
                        begin
                           if What.Current and then What.Authority_Tag = H.ABI.Firmware_PCI_Config_Tag
                             and then not approvePCIConfig
                           then
                              --  Not approved: left out, the rest of the grant stands.
                              Placed := SB.Granted;
                              Skipped_PCI := True;
                           elsif View.Declared.Count + SB.Self_Entries + ACPI_Window_Total
                                   + ACPI_Memory_Total + 1 > ST.Maximum_Entries
                           then
                              Placed := SB.Limit_Reached;
                           elsif Taken.OK then
                              Install (Copy (Taken.Value,
                                             (if What.Current and then What.Authority_Tag
                                                                         = H.ABI.Firmware_PCI_Config_Tag
                                              then H.Read_Only else H.Read_Write)),
                                       Word, Placed);
                           end if;
                           if Taken.OK then
                              Ignore := HIPC.Close (Taken.Value);
                           else
                              Ignore := HIPC.Close (Received);
                           end if;
                           if Placed = SB.Granted and then Skipped_PCI then
                              Skipped_PCI := False;
                           elsif Placed = SB.Granted then
                              ACPI_Memory_Total := ACPI_Memory_Total + 1;
                              ACPI_Memory_Words (ACPI_Memory_Total) := Word;
                              debugPrint ("procmgr: ACPI memory window" & Natural'Image (ACPI_Memory_Total) &
                                          " installed for " & name & LF);
                           else
                              Outcome := (if Placed in SB.Limit_Reached | SB.Out_Of_Memory then Placed
                                          else SB.Not_Available);
                              Warnings.Warn ("procmgr: ACPI hardware refused: " & name &
                                             "'s firmware-memory window" & Natural'Image (K) &
                                             " could not be installed");
                           end if;
                        end;
                        exit when Outcome /= SB.Granted;
                     end;
                  end loop;
               end if;
               --  Table-named firmware data: devmgr's endpoint badged for
               --  the grant (CuBit.Firmware_Data_Exchange.Authority_Tag),
               --  without Grant, only when the plan also approves
               --  (acpi-firmware-data approve-declared). devmgr answers
               --  Data_Window_Request through this badge and nothing else.
               if Outcome = SB.Granted and then approveFirmwareData then
                  declare
                     Placed : SB.Mint_Outcome := SB.Not_Available;
                  begin
                     if View.Declared.Count + SB.Self_Entries + ACPI_Window_Total
                          + ACPI_Memory_Total + 1 > ST.Maximum_Entries
                     then
                        Placed := SB.Limit_Reached;
                     elsif Valid (PH.Device_Inspection) then
                        Install (Badged (PH.Device_Inspection, H.Read_Write,
                                         CuBit.Firmware_Data_Exchange.Authority_Tag),
                                 ACPI_Data_Word, Placed);
                     end if;
                     if Placed = SB.Granted then
                        debugPrint ("procmgr: ACPI firmware data approved for " & name & LF);
                     else
                        ACPI_Data_Word := ST.No_Handle;
                        Outcome := (if Placed in SB.Limit_Reached | SB.Out_Of_Memory then Placed
                                    else SB.Not_Available);
                        Warnings.Warn ("procmgr: ACPI hardware refused: " & name &
                                       "'s firmware-data endpoint could not be installed");
                     end if;
                  end;
               end if;
               --  A grant is never empty: at least one I/O or memory window
               --  (a hardware-reduced platform has no fixed I/O blocks). The
               --  declared entry holds the first one's handle.
               if Outcome = SB.Granted then
                  case AHA.Declared_Holds (ACPI_Window_Total, ACPI_Memory_Total) is
                     when AHA.First_IO_Window =>
                        Handle := ACPI_Window_Words (1);
                        ACPI_Binding := Item.Label;
                     when AHA.First_Memory_Window =>
                        Handle := ACPI_Memory_Words (1);
                        ACPI_Binding := Item.Label;
                     when AHA.No_Window =>
                        Outcome := SB.Not_Available;
                        Warnings.Warn ("procmgr: ACPI hardware refused: no admissible window for " & name);
                  end case;
               end if;
               --  The SCI comes with an admitted grant; its refusal leaves
               --  the windows as they are. When acpi-firmware-data is also
               --  approved, install the platform-register pool directly in the
               --  launch grant so acpi.svc never calls devmgr mid-AML.
               if Outcome = SB.Granted then
                  Mint_ACPI_SCI;
                  if approveFirmwareData then
                     declare
                        Request     : Message := NULL_MESSAGE;
                        Received    : HIPC.Carried;
                        Tag         : MessageTag;
                        Placed      : SB.Mint_Outcome := SB.Not_Available;
                        Data_Count  : constant Natural := (if ACPI_Data_Word /= ST.No_Handle then 1 else 0);
                        SCI_Count   : constant Natural := (if ACPI_SCI_Asked then 1 else 0);
                        Ignore      : HIPC.Close_Result;
                     begin
                        if View.Declared.Count + SB.Self_Entries + ACPI_Window_Total + ACPI_Memory_Total
                             + Data_Count + SCI_Count + 1 > ST.Maximum_Entries
                        then
                           Warnings.Warn ("procmgr: ACPI platform-register pool refused for " & name &
                                          ": STARTUP_TABLE_FULL");
                        else
                           ACPI_Pool_Asked := True;
                           Request.tag := (label => AX.Pool_Request, length => AX.Pool_Request_Words,
                                           protocol => 0, ipc => <>, reserved => 0);
                           Tag := HIPC.Call_Accepting
                             (PH.Device_Manager, Request, Deadline_After (AX.SCI_Request_Deadline_Ms), Received);
                           if Tag.label = AX.Reply_OK then
                              declare
                                 use type H.ABI.Kind;
                                 Taken : constant HIPC.Accepted_Device_Memory :=
                                   HIPC.Accept_Device_Memory (Received);
                                 What  : constant HIPC.Description :=
                                   (if Taken.OK then HIPC.Describe (Taken.Value)
                                    else (Current => False, Why => H.ABI.Invalid_Handle));
                              begin
                                 if Taken.OK and then What.Current
                                   and then What.Kind = H.ABI.Device_Memory
                                   and then What.Authority_Tag = Platform_Pool_ABI.Platform_Pool_Tag
                                   and then What.Held.Read and then What.Held.Write
                                 then
                                    Install (Copy (Taken.Value, H.Read_Write), ACPI_Pool_Word, Placed);
                                    if Placed = SB.Granted then
                                       debugPrint ("procmgr: ACPI platform-register pool installed for " & name &
                                                   " (members=" &
                                                   Unsigned_64'Image (Request.words (AX.Pool_Members_Word)) & ")" & LF);
                                    else
                                       ACPI_Pool_Word := ST.No_Handle;
                                       Warnings.Warn ("procmgr: ACPI platform-register pool install failed for " &
                                                      name & ": " & SB.Mint_Outcome'Image (Placed));
                                    end if;
                                 end if;
                                 if Taken.OK then
                                    Ignore := HIPC.Close (Taken.Value);
                                 else
                                    Ignore := HIPC.Close (Received);
                                 end if;
                              end;
                           else
                              Ignore := HIPC.Close (Received);
                           end if;
                        end if;
                     end;
                  end if;
               end if;
            end if;
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_IO_PORTS, True, Outcome = SB.Granted, Mask (H.Read_Write),
            0, Unsigned_64 (ACPI_Window_Total));
      end Mint_ACPI_Hardware;

      --  A kernel publication page (Request.Publication, KERN-002): granted
      --  to any program whose manifest declares it (it names nothing but
      --  scheduling statistics); the kernel maps it with the launch block,
      --  and the entry's handle word is the page's address.
      procedure Mint_Publication
        (R : Caps_Request; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         package PG renames CuBit.Publication_Grants;
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if Manifest_Rights (Unsigned_64 (R.Rights)) = H.Read_Only and then R.Param1 = 0
           and then CuBit.Service_Publication_Catalog.Known (R.Param0)
         then
            --  A service-owned page: the read-only memory handle installed
            --  from its owner's offer before the launch block was built,
            --  listed in its ring table. Not derived (not offered): not available.
            declare
               package SPC renames CuBit.Service_Publication_Catalog;
               P : constant SPC.Service_Publication := SPC.Publication_Of (R.Param0);
            begin
               Outcome := SB.Not_Available;
               for K in 1 .. Derived_Publication_Count loop
                  if Derived_Publications (K).Outlet = SPC.Ring_Index (P) then
                     Handle := Derived_Publications (K).Grant;
                     Outcome := SB.Granted;
                  end if;
               end loop;
            end;
         elsif Manifest_Rights (Unsigned_64 (R.Rights)) /= H.Read_Only or else not PG.Known (R.Param0)
           or else R.Param1 /= 0
         then
            Warnings.Warn ("procmgr: publication request malformed for pid" & Image (newPID));
         else
            Granted_Publications := Granted_Publications or
              System_Publications.Bit (PG.Publication_Of (R.Param0));
            Handle := PG.Page_Address (PG.Publication_Of (R.Param0));
            Outcome := SB.Granted;
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_PUBLICATION, True, Outcome = SB.Granted, Mask (H.Read_Only),
            0, Unsigned_64 (R.Param0));
      end Mint_Publication;

      --  An offerable self endpoint (Request.Offerable_Self, UI-020): a copy
      --  of procmgr's endpoint to the child, to the child, with Read and
      --  Grant only. Never Write: no holder of it, or of a copy offered on,
      --  can call the child. Installed only because the child's own
      --  manifest declares it.
      procedure Mint_Self_Offer
        (R : Caps_Request; Index : ST.Entry_Index; Item : ST.Startup_Entry;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         Kept : constant H.Rights := (Read | Grant => True, others => False);
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Refused_By_Policy;
         if R.Rights /= CuBit.Self_Offers.Manifest_Rights or else R.Param0 /= 0 or else R.Param1 /= 0
           or else not Valid (Child.Mailbox)
         then
            Warnings.Warn ("procmgr: offerable self request malformed for pid" & Image (newPID));
         else
            Install (Copy (Child.Mailbox, Kept), Handle, Outcome);
            if Outcome = SB.Granted and then launchIndex (newPID) /= 0 then
               Launches.Values (launchIndex (newPID)).Offerable_Self := True;
            end if;
            debugPrint ("procmgr: " & name & " pid" & Image (newPID) & ": offerable self endpoint """ &
                        String (Item.Label.Text (1 .. Item.Label.Length)) & """ (read, grant) " &
                        (if Outcome = SB.Granted then "installed" else "refused") & LF);
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_MANIFEST, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_ENDPOINT, True, Outcome = SB.Granted, Mask (Kept), To_Word (newPID), 0);
      end Mint_Self_Offer;

      --  COMP-001: An interface-bound endpoint (Request.Service with
      --  Role_Tier.Interface -> .cubit.interfaces need ordinal in Param0).
      --  If a ready provider for (Target_Domain, Contract) is already live in
      --  On_Demand_Pool and permitted by 4-tier purity policy, install a copy
      --  of its mailbox immediately; otherwise leave Absent (Not_Available) so
      --  the client binds on-demand via OP_INTERFACE_BIND without recursive
      --  spawning inside Spawn_Attempt.
      procedure Mint_Interface
        (R : Caps_Request; Index : ST.Entry_Index; Item : ST.Startup_Entry;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         use type IC.Resolve_Status, IC.Bind_Outcome, ID.Activation_Kind, ATab.Bind_Action;
         use type ID.Interface_Name;
         Kept      : constant H.Rights := Manifest_Rights (Unsigned_64 (R.Rights));
         Need_Ord  : constant Natural := Natural (R.Param0) + 1;
         Dom_Word  : constant IC.Domain_Word :=
           (if Target_Domain = DI.No_Domain then IC.Default_Domain
            else DI.To_Word (Target_Domain));
         Res_Stat  : IC.Resolve_Status;
         Prov_Comp : Natural := 0;
         Offer_Idx : Natural := 0;
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Not_Available;
         if not View.Interfaces_Found
           or else Need_Ord not in 1 .. View.Interfaces.Need_Total
         then
            Outcome := SB.Refused_By_Policy;
            return;
         end if;
         declare
            Need : constant ID.Need := View.Interfaces.Needs (Need_Ord);
         begin
            if not ID.Valid_Interface_Name (Need.Contract) then
               Outcome := SB.Refused_By_Policy;
               return;
            end if;
            IC.Resolve_Provider
              (On_Demand_Catalog, Dom_Word, Need.Contract, Res_Stat, Prov_Comp, Offer_Idx);
            if Res_Stat /= IC.Resolved then
               recordAuthority
                 (newPID, Index, AUTH_SOURCE_MANIFEST, AUTH_REASON_SERVICE_MISSING,
                  CAP_TYPE_ENDPOINT, True, False, Mask (Kept), 0, 0);
               return;
            end if;
            declare
               Caller_Comp : IC.Component_Entry;
               Prov_Entry  : IC.Component_Entry renames On_Demand_Catalog.Items (Prov_Comp);
               Offer       : constant ID.Offer := Prov_Entry.Decls.Offers (Offer_Idx);
               Decision    : IC.Bind_Decision;
               Found_Ready : Boolean := False;
            begin
               Caller_Comp.Has_Network := View.Has_Network and then not pendingStripNetwork;
               Decision := IC.Evaluate_Bind
                 (Caller                  => Caller_Comp,
                  Provider                => Prov_Entry,
                  Offer_Idx               => Offer_Idx,
                  Zone_Offline            => Is_Domain_Offline (Target_Domain),
                  Explicit_Proxy_Approved => False);
               if Decision.Outcome /= IC.Allowed then
                  Outcome := SB.Refused_By_Policy;
                  recordAuthority
                    (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
                     CAP_TYPE_ENDPOINT, True, False, Mask (Kept), 0, 0);
                  Warnings.Warn ("procmgr: " & name & ": interface """ &
                                 String (Need.Contract.Text (1 .. Need.Contract.Length)) &
                                 """ denied (" & IC.Bind_Outcome'Image (Decision.Outcome) & ")");
                  return;
               end if;
               if Offer.Activation /= ID.Per_Caller then
                  for S in ATab.Slot_Index loop
                     if On_Demand_Pool.Slots (S).State in ATab.Ready_Headless | ATab.Ready_GUI
                       and then On_Demand_Pool.Slots (S).Domain = Dom_Word
                       and then On_Demand_Pool.Slots (S).Contract = Offer.Contract
                     then
                        Found_Ready := True;
                        exit;
                     end if;
                  end loop;
               end if;
               if Found_Ready then
                  declare
                     Action     : ATab.Bind_Action;
                     Slot_Idx   : Natural := 0;
                     Evict_Slot : Natural := 0;
                     Evict_PID  : ATab.Process_Word := ATab.No_Process;
                  begin
                     ATab.Request_Bind
                       (P             => On_Demand_Pool,
                        Domain        => Dom_Word,
                        Provider_Comp => Prov_Comp,
                        Offer         => Offer,
                        Caller_PID    => To_Word (newPID),
                        Depth         => pendingActivationDepth + 1,
                        Strip_Network => Decision.Strip_Network,
                        Now_Ms        => CuBit.Monotonic.Milliseconds,
                        Action        => Action,
                        Slot_Idx      => Slot_Idx,
                        Evict_Slot    => Evict_Slot,
                        Evict_PID     => Evict_PID);
                     if Action = ATab.Bind_Existing_Ready and then Slot_Idx in ATab.Slot_Index then
                        declare
                           Prov_PID : constant Process_ID :=
                             From_Word (On_Demand_Pool.Slots (Slot_Idx).Provider_PID);
                           Prov_EP  : constant CuBit.Handles.Endpoint := mailboxOf (Prov_PID);
                        begin
                           if Valid (Prov_EP) then
                              Install (Copy (Prov_EP, Kept), Handle, Outcome);
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
         end;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_MANIFEST,
            (if Outcome = SB.Granted then AUTH_REASON_MANIFEST_REQUEST else AUTH_REASON_SERVICE_MISSING),
            CAP_TYPE_ENDPOINT, True, Outcome = SB.Granted, Mask (Kept), 0, Unsigned_64 (R.Param0));
         if Outcome = SB.Granted then
            debugPrint ("procmgr: " & name & " pid" & Image (newPID) & ": warm interface """ &
                        String (Item.Label.Text (1 .. Item.Label.Length)) & """ bound" & LF);
         end if;
      end Mint_Interface;

      --  SEC-029.4: Request narrowed 20 KiB TPM 2.0 MMIO window (0xFED4_0000)
      --  from devmgr strictly for System-domain com.cubit-os.tpm.
      procedure Mint_TPM_MMIO
        (Index : ST.Entry_Index; Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         use type H.ABI.Kind;
         Request  : Message := NULL_MESSAGE;
         Received : HIPC.Carried;
         Tag      : MessageTag;
         Ignore   : HIPC.Close_Result;
      begin
         Handle := ST.No_Handle;
         Outcome := SB.Not_Available;
         if not Valid (PH.Device_Manager) then
            return;
         end if;
         Request.tag :=
           (label => CuBit.TPM_Protocol.Op_Devmgr_Get_TPM_MMIO, length => 0,
            protocol => 0, ipc => <>, reserved => 0);
         Tag := HIPC.Call_Accepting
           (PH.Device_Manager, Request, Deadline_After (1_000), Received);
         if Tag.label = REPLY_OK then
            declare
               Taken : constant HIPC.Accepted_Device_Memory :=
                 HIPC.Accept_Device_Memory (Received);
               What  : constant HIPC.Description :=
                 (if Taken.OK then HIPC.Describe (Taken.Value)
                  else (Current => False, Why => H.ABI.Invalid_Handle));
            begin
               if Taken.OK and then What.Current
                 and then What.Kind = H.ABI.Device_Memory
                 and then What.Object = CuBit.TPM_Protocol.TPM_MMIO_Base
                 and then What.Parameter >= CuBit.TPM_Protocol.TPM_MMIO_Bytes
                 and then What.Held.Read and then What.Held.Write
               then
                  Install (Copy (Taken.Value, H.Read_Write), Handle, Outcome);
                  if Outcome = SB.Granted then
                     debugPrint ("procmgr: TPM 2.0 MMIO capability (0xFED40000 +20KiB) granted to " &
                                 name & LF);
                  end if;
               end if;
               if Taken.OK then
                  Ignore := HIPC.Close (Taken.Value);
               else
                  Ignore := HIPC.Close (Received);
               end if;
            end;
         else
            Ignore := HIPC.Close (Received);
         end if;
         recordAuthority
           (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
            CAP_TYPE_DEVICE_MEM, True, Outcome = SB.Granted, Mask (H.Read_Write),
            CuBit.TPM_Protocol.TPM_MMIO_Base, CuBit.TPM_Protocol.TPM_MMIO_Bytes);
      end Mint_TPM_MMIO;

      procedure Mint
        (Into : in out Build_Context; Item : ST.Startup_Entry; Index : ST.Entry_Index;
         Handle : out Unsigned_64; Outcome : out SB.Mint_Outcome)
      is
         R : Caps_Request;
      begin
         Handle := ST.No_Handle;
         Into.Logged := False;
         --  Withheld from a launched child: its launcher does not hold it
         --  (said when the requests were checked). Never introduced later.
         if Withheld (Index) then
            Outcome := SB.Refused_By_Policy;
            Into.Logged := True;
            return;
         end if;
         --  A device-resource entry is supplied only by an admitted typed
         --  ACPI window or narrowed TPM 2.0 MMIO grant. Other resources remain devmgr-owned.
         if View.Request_Of (Index) = 0 then
            if Item.Kind = ST.IO_Ports and then CMOS_Window.Binding = Index
              and then CMOS_Window.Status = CMOS_Windows.Admitted
            then
               Mint_ACPI_Resource_Window (Index, Handle, Outcome);
            elsif Item.Kind = ST.Device_Memory
              and then Target_Domain = DI.System_Domain
              and then pkgIdLen > 0
              and then pkgId (1 .. pkgIdLen) = "com.cubit-os.tpm"
              and then String (Item.Label.Text (1 .. Item.Label.Length)) = "tpm-mmio"
            then
               Mint_TPM_MMIO (Index, Handle, Outcome);
            elsif Item.Kind = ST.Scheduling then
               Mint_Scheduling (Index, Handle, Outcome);
            else
               Outcome := (if Item.Kind = ST.DMA then SB.Not_Available else SB.Refused_By_Policy);
            end if;
            return;
         end if;
         R := View.Caps (View.Request_Of (Index));
         --  SEC-029.7 C5(2): Pure_Worker and Login_Helper may ONLY receive
         --  allowed Service endpoints (never Notifications, Framebuffer, Render,
         --  Network, Firmware_Snapshot, Platform_Power, Trace, VM_Create, ACPI,
         --  Publication, Self_Offer, or nested Interface binds).
         if (pendingPureWorker or else pendingLoginHelper)
           and then (Item.Kind /= ST.Endpoint or else R.Kind /= REQ_SERVICE)
         then
            Outcome :=
              (if pendingLoginHelper or else ST."=" (Item.Requirement, ST.Required)
               then SB.Refused_By_Policy
               else SB.Not_Available);
            return;
         end if;
         case Item.Kind is
            when ST.Endpoint     =>
               if R.Kind = CuBit.Self_Offers.Manifest_Request then
                  Mint_Self_Offer (R, Index, Item, Handle, Outcome);
               elsif R.Kind = CuBit.Interface_Declarations.Manifest_Request then
                  Mint_Interface (R, Index, Item, Handle, Outcome);
               else
                  Mint_Service (R, Index, Item, Handle, Outcome, Into.Logged);
               end if;
            when ST.Notification => Mint_Notification (R, Index, Handle, Outcome);
            when ST.Framebuffer  => Mint_Framebuffer (R, Index, Handle, Outcome);
            when ST.Network      => Mint_Network (R, Index, Handle, Outcome);
            when ST.Firmware_Snapshot => Mint_Firmware_Snapshot (R, Index, Handle, Outcome);
            when ST.Platform_Power => Mint_Platform_Power (R, Index, Handle, Outcome);
            when ST.Trace => Mint_Trace (R, Index, Handle, Outcome);
            when ST.Test_Console => Mint_Test_Console (R, Index, Handle, Outcome);
            when ST.VM_Create => Mint_VM_Create (R, Index, Handle, Outcome);
            when ST.ACPI_Hardware => Mint_ACPI_Hardware (R, Index, Item, Handle, Outcome);
            when ST.Publication => Mint_Publication (R, Index, Handle, Outcome);
            when ST.Render =>
               --  The session devmgr admitted before the table was built;
               --  a software start has none.
               Outcome := SB.Not_Available;
               if Valid (Render_Endpoint) then
                  Install (Copy (Render_Endpoint, H.Read_Write), Handle, Outcome);
               end if;
               recordAuthority
                 (newPID, Index, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_MANIFEST_REQUEST,
                  CAP_TYPE_ENDPOINT, True, Outcome = SB.Granted, Mask (H.Read_Write), 0, 0);
            when others =>
               Outcome := SB.Refused_By_Policy;
         end case;
      end Mint;

      procedure Report
        (Into : in out Build_Context; Item : ST.Startup_Entry; Index : ST.Entry_Index;
         Outcome : SB.Mint_Outcome)
      is
         pragma Unreferenced (Index);
         use type ST.Need;
      begin
         if Outcome /= SB.Granted and then not Into.Logged then
            if Item.Requirement = ST.Required then
               --  The launch fails; said once per program and entry (CAP-003).
               CuBit.Refusal_Notes.Warn_Once
                 ("procmgr", name & " " & String (Item.Label.Text (1 .. Item.Label.Length)),
                  name & "'s required startup entry """ &
                  String (Item.Label.Text (1 .. Item.Label.Length)) & """ (" &
                  SB.Mint_Outcome'Image (Outcome) & "), so its launch");
            else
               debugPrint ("procmgr: " & name & ": optional capability """ &
                           String (Item.Label.Text (1 .. Item.Label.Length)) &
                           """ not granted (" & SB.Mint_Outcome'Image (Outcome) & ")" & LF);
            end if;
         end if;
      end Report;

      procedure Build is new SB.Build (Build_Context, Mint, Report);

      --  CAP-003 startup waits, before the child exists: the service entries
      --  whose provider has started but not registered yet, in Waits when
      --  this launch may wait. A required entry that nothing started
      --  provides, or whose provider is already past its deadline, refuses
      --  the launch here, typed. An entry for a startup-only authority this
      --  launch may not have is left to Mint_Service, which refuses it.
      procedure Await_Providers (Refused : out Boolean) is
         use type ST.Need;
         Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         --  Bounded by the manifest's own table (ST.Maximum_Entries); only
         --  the entries found are kept, on the heap.
         Found : Awaited_Services (ST.Entry_Index);
         Count : ST.Entry_Count := 0;
         State : Provider_State;
         Provider : Process_ID;
         Deadline : Unsigned_64;
      begin
         Refused := False;
         for I in 1 .. View.Declared.Count loop
            if View.Declared.Entries (I).Kind = ST.Endpoint and then View.Request_Of (I) /= 0
              and then View.Caps (View.Request_Of (I)).Kind = REQ_SERVICE
            then
               declare
                  Item : ST.Startup_Entry renames View.Declared.Entries (I);
                  Role : constant Unsigned_64 :=
                    Unsigned_64 (View.Caps (View.Request_Of (I)).Param0);
                  Provider_Role : constant Unsigned_64 := Provider_Role_Of (Role);
                  Required : constant Boolean := Item.Requirement = ST.Required;
               begin
                  if Provider_Role <= Maximum_Role
                    and then not Startup_Only_Denied (Role, View.Caps (View.Request_Of (I)).Rights)
                  then
                     classifyProvider (Provider_Role, Now, State, Provider, Deadline);
                     --  BOOT-003.1: Activate lexicon.svc on demand when a client
                     --  requests it while absent, avoiding eager 23 MiB load at boot.
                     if Provider_Role = DRIVER_LEXICON
                       and then State = No_Provider
                       and then not Shutting_Down
                       and then not Lexicon_In_Backoff (Now)
                     then
                        Pending_On_Demand_Lexicon := True;
                        if Required then
                           State    := Provider_Starting;
                           Provider := No_Process;
                           Deadline := Now + Unsigned_64 (Unplanned_Ready_Deadline);
                        end if;
                     end if;
                     if State in Wait_Refusal and then Required then
                        reportWaitRefusal (name, Item.Label, Provider_Role, State);
                        Refused := True;
                        return;
                     elsif State = Provider_Starting and then mayWait then
                        Count := Count + 1;
                        Found (Count) :=
                          (Label => Item.Label, Role => Provider_Role, Provider => Provider,
                           Deadline => Deadline, Required => Required, Resolved => False);
                        debugPrint ("procmgr: launch of " & name & " waits for service """ &
                                    String (Item.Label.Text (1 .. Item.Label.Length)) &
                                    """ (role" & Unsigned_64'Image (Provider_Role) &
                                    ") to register (CAP-003)" & LF);
                     end if;
                  end if;
               end;
            elsif View.Declared.Entries (I).Kind = ST.Publication and then View.Request_Of (I) /= 0
              and then CuBit.Service_Publication_Catalog.Known (View.Caps (View.Request_Of (I)).Param0)
              and then not Publication_Offers.Offered
                (CuBit.Service_Publication_Catalog.Publication_Of (View.Caps (View.Request_Of (I)).Param0))
            then
               --  A service publication not offered yet: wait, as for a
               --  service, for its owner to register (owners offer before
               --  they register, Desktop_Display_Timing.Offer).
               declare
                  Item : ST.Startup_Entry renames View.Declared.Entries (I);
                  Owner_Role : constant Service_Role :=
                    Publication_Owner_Role
                      (CuBit.Service_Publication_Catalog.Publication_Of (View.Caps (View.Request_Of (I)).Param0));
                  Required : constant Boolean := Item.Requirement = ST.Required;
               begin
                  classifyProvider (Owner_Role, Now, State, Provider, Deadline);
                  if State in Wait_Refusal and then Required then
                     reportWaitRefusal (name, Item.Label, Owner_Role, State);
                     Refused := True;
                     return;
                  elsif State = Provider_Starting and then mayWait then
                     Count := Count + 1;
                     Found (Count) :=
                       (Label => Item.Label, Role => Owner_Role, Provider => Provider,
                        Deadline => Deadline, Required => Required, Resolved => False);
                     debugPrint ("procmgr: launch of " & name & " waits for publication """ &
                                 String (Item.Label.Text (1 .. Item.Label.Length)) &
                                 """ from its owner (role" & Unsigned_64'Image (Owner_Role) &
                                 ") (CAP-003)" & LF);
                  end if;
               end;
            end if;
         end loop;
         if Count > 0 then
            Waits := new Awaited_Services'(Found (1 .. Count));
         end if;
      end Await_Providers;
   begin
      Waits := null;
      Retry := False;
      Identity := No_Process;
      --  Refined below where a failure has a more specific reason.
      Failure := LA.Spawn_Failed;
      if startupRole = CCL.Configurations.Config_Storage and then
        (not systemStartup or Config_Storage_Selected)
      then
         debugPrint ("procmgr: Config storage role not available" & LF);
         Failure := LA.Manifest_Refused;
         return No_Process;
      end if;
      debugPrint ("procmgr: spawn: ");
      debugPrint (name);
      debugPrint ("" & LF);

      t0 := CuBit.Monotonic.Milliseconds;
      Span_Start := t0;
      elfSize := readFileFromFS (name, File_Request_Deadline_Ms);
      t1 := CuBit.Monotonic.Milliseconds;
      Span_Read := t1;

      if elfSize = 0 then
         debugPrint ("procmgr: file read failed" & LF);
         Failure := LA.Executable_Not_Found;
         return No_Process;
      end if;

      --  Verify the exact bytes just read into imageBuf, immediately before
      --  they are parsed and spawned: no second filesystem read can replace
      --  the verified image (U-01).
      verifyProgramInBuffer
        (elfSize, Is_Service => systemStartup, Verdict => Sig_Verdict,
         Sig_Failure => Sig_Fail, Detail_Text => Sig_Detail, Detail_Len => Sig_Len);
      if Sig_Verdict /= CuBit.Service_Replacement.Signed_Valid then
         if Sig_Fail in LA.Startup_Table_Missing | LA.Startup_Table_Invalid | LA.Manifest_Refused then
            Warnings.Warn ("procmgr: launch of " & name & " refused: unreadable capability manifest (" &
                           Sig_Detail (1 .. Sig_Len) & ")");
         else
            Warnings.Warn ("procmgr: launch of " & name & " refused by SIGN-001: " &
                           Sig_Detail (1 .. Sig_Len));
         end if;
         Failure := Sig_Fail;
         return No_Process;
      end if;

      if hasPendingExpectedDigest then
         declare
            use type Storehouse.Digest;
            Bytes : constant Storehouse.Byte_Array (1 .. Natural (elfSize))
              with Import, Address => imageBuf;
         begin
            if elfSize > Unsigned_64 (Natural'Last / 4)
              or else Storehouse.Hashing.Of_Bytes (Bytes) /= pendingExpectedDigest
            then
               Warnings.Warn ("procmgr: launch of " & name &
                              " refused: image digest changed since admission (TOCTOU)");
               Failure := LA.Signature_Tampered;
               return No_Process;
            end if;
         end;
      end if;

      debugPrint ("procmgr: read ");
      printDec (Unsigned_32 (elfSize));
      debugPrint (" bytes in ");
      printDec (Unsigned_32 (t1 - t0));
      debugPrint ("ms" & LF);

      --  The manifest first: its handle limit sizes the child's table.
      readManifest (elfSize, View, Reading);
      if Reading in Manifest_Malformed then
         Warnings.Warn ("procmgr: launch of " & name & " refused: unreadable capability manifest (" &
                        Manifest_Reading'Image (Reading) & ")");
         Failure :=
           (case Reading is
              when Startup_Table_Missing => LA.Startup_Table_Missing,
              when Startup_Table_Invalid | Requests_Disagree => LA.Startup_Table_Invalid,
              when others => LA.Manifest_Refused);
         return No_Process;
      end if;

      --  The package identity next: whether a launch may wait for a
      --  provider depends on it (an identity-gated role such as
      --  acpi-power, Startup_Only_Denied), so it is known before the wait
      --  is decided, not only at minting.
      parseIdSection (elfSize, pkgId, pkgIdLen, appName, appNameLen);
      declare
         Vetted_Launch : DR.Vetted_Launch_Target;
      begin
         DR.Resolve_Launch
           (R                  => Domains_State,
            Caller_Domain      => pendingCallerDomain,
            Requested_Domain   => pendingTargetDomain,
            Active_Seat_Domain => (if launchSession then Active_Seat_Domain else DI.No_Domain),
            System_Startup     => systemStartup,
            Result             => Vetted_Launch);
         if not DR.Is_Allowed (Vetted_Launch) then
            debugPrint ("procmgr: launch refused: target Trust Domain not permitted for caller" & LF);
            Failure := LA.Not_Granted;
            return No_Process;
         end if;
         Target_Domain := DR.Target_Of (Vetted_Launch);
      end;

      --  A starting provider is waited for, parked, before anything runs.
      declare
         Refused : Boolean;
      begin
         Await_Providers (Refused);
         if Refused then
            Failure := LA.Service_Unavailable;
            return No_Process;
         elsif Waits /= null then
            return No_Process;
         end if;
      end;

      --  Phase 3A: Automatic shielded per-app child Trust Domain attenuation.
      --  When an executable declares isolation => Zone_Isolation.Shielded_Web
      --  or Shielded_Offline and launches into a non-System Zone (not already
      --  an auto-reaped app sandbox), mint an ephemeral attenuated child Trust
      --  Domain under Target_Domain so untrusted content stays isolated from
      --  the parent Zone's Documents, secrets, LAN, and admin capabilities.
      declare
         use type DP.App_Isolation_Mode;
         use type Domain_ABI.Outcome;
         App_Iso : constant DP.App_Isolation_Mode := parseAccessIsolation (elfSize);
      begin
         if App_Iso /= DP.No_App_Isolation
           and then Target_Domain /= DI.No_Domain
           and then Target_Domain /= DI.System_Domain
           and then not Is_Domain_Auto_Reap (Target_Domain)
           and then H.Valid (PH.Domain_Authority)
         then
            declare
               Parent_Found : Boolean;
               Parent_Rec   : DR.Domain_Record;
               Raw_Id       : constant String :=
                 (if pkgIdLen > 0 then pkgId (1 .. pkgIdLen) else name);
               Slug         : constant String := Zone_Slug_Of (Raw_Id);
               Disp_Name    : constant String :=
                 (if appNameLen > 0 then appName (1 .. appNameLen) else Slug);
               Hash_Val     : Unsigned_32 := 2166136261;
               App_Seg      : DP.Path_Segment_Id;
               Child_Spec   : DP.Domain_Spec;
               Created      : CuBit.Handles.Domains.Create_Result;
               Reg_OK       : Boolean := False;
            begin
               DR.Lookup (Domains_State, Target_Domain, Parent_Found, Parent_Rec);
               if not Parent_Found
                 or else not Parent_Rec.Spec.Envelope.Allow_Subdomains
                 or else Parent_Rec.Spec.Envelope.Subdomain_Budget = 0
                 or else (Parent_Rec.Spec.Envelope.Storage.Has_Root
                          and then (not DP.Path_Valid (Parent_Rec.Spec.Envelope.Storage.Root_Path)
                                    or else Parent_Rec.Spec.Envelope.Storage.Root_Path.Depth
                                              = DP.Max_Path_Segments))
               then
                  Warnings.Warn ("procmgr: shielded app sandbox refused for " & Raw_Id &
                                 ": parent Zone lacks subdomain budget or path depth");
                  Failure := LA.Not_Granted;
                  return No_Process;
               end if;
               for C of Slug loop
                  Hash_Val := (Hash_Val xor Unsigned_32 (Character'Pos (C))) * 16777619;
               end loop;
               App_Seg := DP.Path_Segment_Id (16#1000# + (Hash_Val mod 16#7000_0000#));
               Child_Spec := DP.Attenuate_For_App_Isolation (Parent_Rec.Spec, App_Iso, App_Seg);

               Created := CuBit.Handles.Domains.Create
                 (PH.Domain_Authority, Target_Domain, Child_Spec.Shielded);
               if Created.Outcome /= Domain_ABI.Done then
                  Warnings.Warn ("procmgr: shielded app sandbox create failed for " & Raw_Id);
                  Failure := LA.Out_Of_Memory;
                  return No_Process;
               end if;

               declare
                  Parent_Label : constant String :=
                    Domain_Label_Of (Target_Domain);
                  Full_Label   : constant String :=
                    (if Parent_Label'Length > 0 then Disp_Name & " (" & Parent_Label & ")"
                     else Disp_Name);
                  Cap_Len      : constant Natural :=
                    Natural'Min (Full_Label'Length, DCA.Max_Label_Bytes);
                  Parent_Home  : constant String := Domain_Home_Of (Target_Domain);
                  App_Root     : constant String :=
                    (if Child_Spec.Envelope.Storage.Has_Root and then Parent_Home'Length > 0
                     then Parent_Home & "/.apps/" & Slug else "");
                  Downloads_RW : constant String :=
                    (if App_Iso = DP.Shielded_Web_App
                       and then Child_Spec.Envelope.Storage.Allow_Write
                       and then Parent_Home'Length > 0
                     then Parent_Home & "/Downloads" else "");
               begin
                  DR.Register_Subdomain
                    (Domains_State, Target_Domain, Created.Domain,
                     Full_Label (Full_Label'First .. Full_Label'First + Cap_Len - 1),
                     Parent_Rec.Accent_RGB, Child_Spec, Reg_OK);
                  if not Reg_OK then
                     declare
                        Ignore_R : constant Domain_ABI.Outcome :=
                          CuBit.Handles.Domains.Revoke (PH.Domain_Authority, Created.Domain);
                        pragma Unreferenced (Ignore_R);
                     begin
                        null;
                     end;
                     Warnings.Warn ("procmgr: shielded app sandbox register failed for " & Raw_Id);
                     Failure := LA.Out_Of_Memory;
                     return No_Process;
                  end if;
                  Push_Broker_Ceilings
                    (Created.Domain, Child_Spec, App_Root,
                     Extra_RW => Downloads_RW);
                  if App_Root'Length > 0 then
                     FS_Ensure_Path_Tree (App_Root);
                  end if;
                  if Downloads_RW'Length > 0 then
                     FS_Ensure_Path_Tree (Downloads_RW);
                  end if;
                  Mark_Domain_Auto_Reap (Created.Domain);
                  Auto_Sandboxed_Domain := Created.Domain;
                  Target_Domain := Created.Domain;
                  debugPrint ("procmgr: auto-sandboxed " & Raw_Id & " into shielded domain" &
                              Unsigned_64'Image (DI.To_Word (Created.Domain)) & LF);
               end;
            end;
         end if;
      end;

      t0 := CuBit.Monotonic.Milliseconds;
      declare
         Spawned : constant HC.Spawn_Result := HC.Spawn
           (Authority => PH.Process_Root, Image => imageBuf, Bytes => elfSize,
            Name => name (name'First .. name'First + Natural'Min (name'Length, 16) - 1),
            --  Launch-into-S: the child's supervisor is the session S, a
            --  node in procmgr, so procmgr is its kernel parent; the
            --  requester gets a launch handle (answerLaunched), not the
            --  parent's place. A plan entry or a supervisor's Start_Child
            --  names its parent as before.
            Parent => (if launchSession then No_Process else requester),
            Limit => View.Declared.Limit);
      begin
         if not Spawned.Spawned then
            debugPrint ("procmgr: spawn refused: " & H.ABI.Refusal'Image (Spawned.Why) & LF);
            Revoke_Auto_Sandbox;
            if Spawned.Why in H.ABI.Out_Of_Memory then
               Failure := LA.Out_Of_Memory;
            end if;
            return No_Process;
         end if;
         Child := Spawned.Value;
      end;
      t1 := CuBit.Monotonic.Milliseconds;
      Span_Spawned := t1;
      newPID := Child.Child;

      debugPrint ("procmgr: SYSCALL_SPAWN took ");
      printDec (Unsigned_32 (t1 - t0));
      debugPrint ("ms" & LF);

      --  The child's incarnation, from its own Control handle: the launcher
      --  and the render broker match it by PID and generation.
      Captured_Child := GPU_Grants.Capture (Child.Control);
      if not GPU_Grants.Valid (Captured_Child)
        or else GPU_Grants.Process_ID (Captured_Child) /= newPID
      then
         debugPrint ("procmgr: launched child identity unavailable" & LF);
         Stop_Suspended_Child;
         return No_Process;
      end if;

      -- Select the typed CMOS named window under the same manifest request
      -- and trusted startup approval as the ACPI_Hardware grant. Ordering of
      -- manifest entries cannot turn an unapproved resource into authority.
      CMOS_Window := CMOS_Windows.Select_Window
        (View.CMOS_Declaration,
         Approved => systemStartup and then approveACPIHardware and then Declares_ACPI_Hardware,
         Receipt_Known => CMOS_Boot_Valid,
         Recipient_Available => CMOS_Recipient = No_Process or else CMOS_Recipient = newPID,
         Receipt => CMOS_Boot_Receipt);

      --  The launch block's payload: launch arguments, and a program with a
      --  description (its ports and descriptor map) gets it attached, so it
      --  learns its ports at start; it gets a block with just its name when
      --  its launcher gave none. A malformed description refuses the
      --  launch. The startup table follows the payload (installed below).
      declare
         Description_At : Unsigned_64;
         Description_Length : CuBit.Program_Descriptions.Descriptor_Length;
         Description_Valid : Boolean;
         Accepted : Boolean := True;
         Parameter_Section : CuBit.Parameter_Sections.Bytes (1 .. CuBit.Parameter_Sections.Maximum_Section_Bytes);
         Parameter_Length : CuBit.Parameter_Sections.Section_Length := 0;
      begin
         findDescription
           (elfSize, Description_At, Description_Length, Description_Valid, streamBitmask);
         if Description_Length > 0 and then not Description_Valid then
            debugPrint ("procmgr: invalid program description" & LF);
            Stop_Suspended_Child;
            Failure := LA.Manifest_Refused;
            return No_Process;
         end if;
         --  A device-class Start_Child (SUP-001): the program's own
         --  .cubit.devices must declare the class, or the supervisor's
         --  class scope does not cover it.
         if pendingClassLength > 0 then
            declare
               package DS renames CCL.Device_Sections;
               use type DS.Decode_Status;
               Section_At : Unsigned_64 := 0;
               Section_Length : Natural := 0;
               Table : DS.Match_Table;
               Status : DS.Decode_Status := DS.Invalid_Length;
               Wanted : DS.ACPI_Text := [others => ASCII.NUL];
               Drives : Boolean := False;
            begin
               findSection (elfSize, DS.MAGIC, DS.MAX_SECTION_BYTES, Section_At, Section_Length);
               if Section_Length in 1 .. DS.MAX_SECTION_BYTES then
                  declare
                     Source : constant DS.Byte_Array (1 .. Section_Length)
                       with Import, Address => imageBuf + Storage_Offset (Section_At);
                     Copy : constant DS.Byte_Array (1 .. Section_Length) := Source;
                  begin
                     DS.Decode (Copy, Table, Status);
                  end;
               end if;
               for K in 1 .. pendingClassLength loop
                  Wanted (K) := pendingClass (K);
               end loop;
               if Status = DS.Decoded then
                  for K in 1 .. Table.Count loop
                     Drives := Drives or else DS.Names_ACPI (Table.Entries (K), Wanted, pendingClassLength);
                  end loop;
               end if;
               if not Drives then
                  debugPrint ("procmgr: " & name & " does not drive ACPI_ID " &
                              pendingClass (1 .. pendingClassLength) & "; class launch refused" & LF);
                  classRefused := True;
                  Stop_Suspended_Child;
                  Failure := LA.Not_Granted;
                  return No_Process;
               end if;
            end;
         end if;
         --  Typed parameters (docs/ccl-launch-parameters.md): the
         --  launcher's value is checked against the program's signature
         --  and placed, canonical, in the trailer between the rings and
         --  the description. A program that declares parameters needs a
         --  value; one that declares none takes none.
         declare
            package PS renames CuBit.Parameter_Signatures;
            package PV renames CuBit.Parameter_Sections;
            use type PS.Validation;
            Signature_At : Unsigned_64;
            Signature_Length : Natural;
            Refused : Boolean := False;
         begin
            findParameters (elfSize, Signature_At, Signature_Length);
            --  A device-class launch (SUP-001): the plan's Device_Class_Launch
            --  typed against this program's own record less the
            --  supervisor's facts, then merged with them (Class_Launch_Checks).
            --  The merged record is then checked below like any parameters.
            if pendingClassLength > 0 then
               declare
                  use type Class_Launch_Checks.Outcome;
                  Checked : Class_Launch_Checks.Result;
               begin
                  if Signature_Length = 0 or else Signature_Length > PS.Maximum_Descriptor_Bytes then
                     Checked.Status := Class_Launch_Checks.Not_Typed;
                     Checked.Message_Length := 0;
                  else
                     declare
                        Source : constant PS.Bytes (1 .. Signature_Length)
                          with Import, Address => imageBuf + Storage_Offset (Signature_At);
                        Descriptor : constant PS.Bytes := Source;
                     begin
                        if PS.Validate (Descriptor) /= PS.Valid
                          or else PS.Signature_Of (Descriptor)'Length > Child_Parameters.Maximum_Signature_Bytes
                          or else PS.Root_Of (Descriptor)'Length not in 1 .. Child_Parameters.Maximum_Root_Bytes
                        then
                           Checked.Status := Class_Launch_Checks.Schema_Refused;
                        else
                           Class_Launch_Checks.Check
                             (PS.Signature_Of (Descriptor), PS.Root_Of (Descriptor),
                              pendingClassLaunch.Data (1 .. pendingClassLaunch.Length),
                              pendingFacts, pendingFactCount, Checked);
                        end if;
                     end;
                  end if;
                  if Checked.Status /= Class_Launch_Checks.Merged then
                     classLaunchRefusal := Checked.Status;
                     classLaunchMessageLength := Checked.Message_Length;
                     classLaunchMessage (1 .. Checked.Message_Length) := Checked.Message (1 .. Checked.Message_Length);
                     debugPrint ("procmgr: class launch refused: " & name & ": " &
                                 Checked.Message (1 .. Checked.Message_Length) & LF);
                     Stop_Suspended_Child;
                     Failure := LA.Parameters_Rejected;
                     return No_Process;
                  end if;
                  pendingParameters := (others => <>);
                  pendingParameters.Length := Checked.Length;
                  pendingParameters.Data (1 .. Checked.Length) := Checked.Merged_Value (1 .. Checked.Length);
               end;
            end if;
            declare
            Given : String renames pendingParameters.Data (1 .. pendingParameters.Length);
            begin
            if Signature_Length = 0 and then Given'Length > 0 then
               debugPrint ("procmgr: parameters refused: " & name & " declares none" & LF);
               Failure := LA.Parameters_Unexpected;
               Refused := True;
            elsif Signature_Length > 0 then
               declare
                  Source : constant PS.Bytes (1 .. Natural'Min (Signature_Length, PS.Maximum_Descriptor_Bytes))
                    with Import, Address => imageBuf + Storage_Offset (Signature_At);
                  Descriptor : constant PS.Bytes := Source;
                  Checked : CCL.Typed_Values.Check_Result;
               begin
                  Refused := True;
                  if Signature_Length > PS.Maximum_Descriptor_Bytes
                    or else PS.Validate (Descriptor) /= PS.Valid
                  then
                     debugPrint ("procmgr: parameters refused: " & name & ": malformed .cubit.parameters" & LF);
                     Failure := LA.Parameter_Signature_Invalid;
                  else
                     --  No value: the record's declared defaults, when its
                     --  type gives every field one ("(Root)" then checks
                     --  and renders with them all); otherwise refused as
                     --  Parameters_Missing (UI-062: Desktop's Apps menu
                     --  launches without typed parameters).
                     CCL.Typed_Values.Check
                       (PS.Signature_Of (Descriptor), PS.Root_Of (Descriptor),
                        (if Given'Length = 0 then "(" & PS.Root_Of (Descriptor) & ")" else Given), Checked);
                     if Given'Length = 0 and then not Checked.Success then
                        debugPrint ("procmgr: parameters refused: " & name & " requires " &
                                    PS.Root_Of (Descriptor) & " and the launch gave none" &
                                    " (its type does not give every field a default)" & LF);
                        Failure := LA.Parameters_Missing;
                     elsif Given'Length = 0 then
                        debugPrint ("procmgr: " & name & " launched with the declared defaults of " &
                                    PS.Root_Of (Descriptor) & ": " &
                                    Checked.Canonical (1 .. Checked.Length) & LF);
                     end if;
                     if Given'Length = 0 and then not Checked.Success then
                        null;
                     elsif not Checked.Success then
                        debugPrint ("procmgr: parameters refused: " & name & ": " &
                                    Checked.Message (1 .. Checked.Message_Length) & LF);
                        Failure := LA.Parameters_Rejected;
                     else
                        if PS.Root_Of (Descriptor) = "ACPI_Firmware_Profile" then
                           declare
                              Profile : CMOS_Profile_Codec.ACPI_Firmware_Profile_Value;
                              Decoded : Boolean;
                           begin
                              CMOS_Profile_Codec.Decode (Checked.Canonical (1 .. Checked.Length), Profile, Decoded);
                              if not Decoded then
                                 Failure := LA.Parameters_Rejected; Stop_Suspended_Child; return No_Process;
                              end if;
                              Profile := CMOS_Profile_Codec.Bind_CMOS
                                (Profile,
                                 (case CMOS_Boot_Receipt.Device is
                                    when CMOS_Wire.Unidentified => CMOS_Profile_Codec.No_CMOS,
                                    when CMOS_Wire.Legacy_64 => CMOS_Profile_Codec.PC_AT_64,
                                    when CMOS_Wire.Intel_128 => CMOS_Profile_Codec.Intel_128,
                                    when CMOS_Wire.Intel_256 => CMOS_Profile_Codec.Intel_256),
                                 Known => CMOS_Boot_Valid,
                                 NMI_Disabled => CMOS_Boot_Receipt.NMI_Disabled,
                                 Approved => CMOS_Window.Status = CMOS_Windows.Admitted);
                              CCL.Typed_Values.Check (PS.Signature_Of (Descriptor), PS.Root_Of (Descriptor),
                                CMOS_Profile_Codec.Encode (Profile), Checked);
                              if not Checked.Success then
                                 Failure := LA.Parameters_Rejected; Stop_Suspended_Child; return No_Process;
                              end if;
                           end;
                        end if;
                        PV.Encode (PS.Identity_Of (Descriptor), Checked.Canonical (1 .. Checked.Length),
                                   Parameter_Section, Parameter_Length, Accepted);
                        if not Accepted then
                           debugPrint ("procmgr: parameters refused: " & name &
                                       ": the value does not fit its section" & LF);
                           Failure := LA.Parameters_Rejected;
                           Accepted := True;
                        else
                           debugPrint ("procmgr: parameters " & name & ": " &
                                       Checked.Canonical (1 .. Checked.Length) & LF);
                           Refused := False;
                        end if;
                     end if;
                  end if;
               end;
            end if;
            end;
            if Refused then
               Stop_Suspended_Child;
               return No_Process;
            end if;
         end;
         --  The service-owned publications its manifest asks for, installed
         --  now as read-only CAP_MEMORY copies so their pending handle words
         --  go in the trailer below (the startup table, built later, reports
         --  them in Mint_Publication so Bootstrap_Client resolves them once).
         --  SEC-029.7 C5(2): Pure_Worker and Login_Helper get zero publications.
         if not pendingPureWorker and then not pendingLoginHelper then
         for I in 1 .. View.Declared.Count loop
            if View.Declared.Entries (I).Kind = ST.Publication and then View.Request_Of (I) /= 0
              and then CuBit.Service_Publication_Catalog.Known (View.Caps (View.Request_Of (I)).Param0)
              and then Manifest_Rights (Unsigned_64 (View.Caps (View.Request_Of (I)).Rights)) = H.Read_Only
              and then View.Caps (View.Request_Of (I)).Param1 = 0
              and then Derived_Publication_Count < CuBit.Outlet_Rings.Maximum_Entries
            then
               declare
                  package SPC renames CuBit.Service_Publication_Catalog;
                  P : constant SPC.Service_Publication :=
                    SPC.Publication_Of (View.Caps (View.Request_Of (I)).Param0);
                  Pub_Mem : constant MO.Memory := Publication_Offers.Memory_Of (P);
                  Pending_Word : Unsigned_64;
                  Outcome : SB.Mint_Outcome;
               begin
                  if MO.Valid (Pub_Mem)
                    and then not (for some K in 1 .. Derived_Publication_Count =>
                                    Derived_Publications (K).Outlet = SPC.Ring_Index (P))
                  then
                     Install (MO.Copy (Pub_Mem, H.Read_Only), Pending_Word, Outcome);
                     if Outcome = SB.Granted then
                        Derived_Publication_Count := Derived_Publication_Count + 1;
                        Derived_Publications (Derived_Publication_Count) :=
                          (Outlet => SPC.Ring_Index (P), Grant => Pending_Word);
                     end if;
                  end if;
               end;
            end if;
         end loop;
         end if;
         if Description_Length > 0 or else Parameter_Length > 0
           or else Derived_Publication_Count > 0 or else pendingRings.Count > 0
         then
            if Block_Length = 0 then
               declare
                  Builder : LA.Builder;
                  Length : LA.Present_Length;
               begin
                  LA.Start (Builder);
                  LA.Add_Argument (Builder, name, Accepted);
                  if Accepted then
                     LA.Finish (Builder, Length, Accepted);
                  end if;
                  if Accepted then
                     launchBlock (1 .. Length) := Builder.Data (1 .. Length);
                     Block_Length := Length;
                  end if;
               end;
            end if;
            if Accepted then
               declare
                  Source : constant LA.Block (1 .. Description_Length)
                    with Import, Address => imageBuf + Storage_Offset (Description_At);
                  Rings : CuBit.Outlet_Rings.Table := deriveRings (Source);
                  Ring_Table : CuBit.Outlet_Rings.Bytes (1 .. CuBit.Outlet_Rings.Maximum_Bytes);
                  Ring_Length : CuBit.Outlet_Rings.Table_Length;
                  Length : LA.Present_Length := Block_Length;
               begin
                  --  The service-owned publications derived for it, after its
                  --  rings, under their own indexes (CuBit.Service_Publications).
                  for K in 1 .. Derived_Publication_Count loop
                     if Rings.Count < CuBit.Outlet_Rings.Maximum_Entries then
                        Rings.Count := Rings.Count + 1;
                        Rings.Entries (Rings.Count) := Derived_Publications (K);
                        Rings.Owner := Own_Process_Word;
                     end if;
                  end loop;
                  CuBit.Outlet_Rings.Encode (Rings, Ring_Table, Ring_Length);
                  declare
                     --  Rings, then the parameters section, then the description.
                     Trailer : LA.Block (1 .. Ring_Length + Parameter_Length + Description_Length);
                  begin
                     for K in 1 .. Ring_Length loop
                        Trailer (K) := Ring_Table (K);
                     end loop;
                     for K in 1 .. Parameter_Length loop
                        Trailer (Ring_Length + K) := Parameter_Section (K);
                     end loop;
                     Trailer (Ring_Length + Parameter_Length + 1 .. Trailer'Last) := Source;
                     LA.Attach_Description (launchBlock, Length, Trailer, Accepted);
                  end;
                  Block_Length := Length;
               end;
            end if;
            if not Accepted then
               debugPrint ("procmgr: program description does not fit its launch block" & LF);
               Stop_Suspended_Child;
               Failure := LA.Manifest_Refused;
               return No_Process;
            end if;
         end if;
      end;
      resetLaunchState (newPID);
      loadLaunchTable (elfSize, newPID);
      --  SEC-029.7 C4(1) & C5(5): Enforce strict Login_Helper activation parity.
      --  A Login_Helper ELF can NEVER be spawned via direct OP_LAUNCH (must be
      --  activated exclusively via handleInterfaceBind / spawnOnDemandProvider),
      --  and pendingLoginHelper can ONLY spawn an authentic Login_Helper ELF
      --  with zero .cubit.launch entries!
      declare
         Is_Login_Helper_ELF : Boolean := False;
      begin
         if View.Interfaces_Found and then View.Interfaces.Offer_Total > 0 then
            for OI in 1 .. View.Interfaces.Offer_Total loop
               if ID."=" (View.Interfaces.Offers (OI).Purity, ID.Login_Helper) then
                  Is_Login_Helper_ELF := True;
                  exit;
               end if;
            end loop;
         end if;
         if Is_Login_Helper_ELF /= pendingLoginHelper then
            debugPrint ("procmgr: " & name & ": Login_Helper direct launch / mismatch refused" & LF);
            Stop_Suspended_Child;
            Failure := LA.Not_Granted;
            return No_Process;
         end if;
         if pendingLoginHelper
           and then launchIndex (newPID) /= 0
           and then Launches.Values (launchIndex (newPID)).Table /= null
         then
            debugPrint ("procmgr: " & name & ": Login_Helper with .cubit.launch refused" & LF);
            Stop_Suspended_Child;
            Failure := LA.Not_Granted;
            return No_Process;
         end if;
      end;
      if launchIndex (newPID) /= 0 and then pkgIdLen > 0 then
         Launches.Values (launchIndex (newPID)).Signed_Staged_Without_Switch :=
           (pkgId (1 .. pkgIdLen) = "com.cubit.ccl-console"
            or else pkgId (1 .. pkgIdLen) = "com.cubit.snapshots");
      end if;

      --  PIDs are reusable.  Never attribute records retained from an earlier
      --  process generation to the new child.
      clearAuthorityForPID (newPID);
      --  Nothing a previous holder of this PID had in netstack survives.
      releaseNetworkOwner (newPID);

      --  SPAWN placed the child's own endpoint and process handles; its
      --  startup table names them last ("self", "self-process").
      recordAuthority
        (newPID, View.Declared.Count + 1, AUTH_SOURCE_KERNEL_BOOTSTRAP,
         AUTH_REASON_SELF_BOOTSTRAP, CAP_TYPE_ENDPOINT, False, True,
         Mask (H.Read_Write), To_Word (newPID), 0);
      recordAuthority
        (newPID, View.Declared.Count + 2, AUTH_SOURCE_KERNEL_BOOTSTRAP,
         AUTH_REASON_SELF_BOOTSTRAP, CAP_TYPE_PROCESS, False, True,
         Mask (H.Read_Write), To_Word (newPID), 0);

      --  The package identity (.cubit.id) was parsed before the waits.
      noteProcess (newPID, requester, pkgId (1 .. pkgIdLen), appName (1 .. appNameLen),
                   Child.Control, Child.Mailbox);
      Sources.Started (newPID, pkgId (1 .. pkgIdLen), name);
      Recorded := Records.Find (newPID) /= 0;
      if Recorded then
         declare
            Rec_Idx : constant Natural := Records.Find (newPID);
         begin
            Records.Values (Rec_Idx).Login_Proto_Mask :=
              (if pendingLoginHelper then pendingLoginProtoMask else 0);
            Records.Values (Rec_Idx).Login_Bound_Owner :=
              (if pendingLoginHelper then pendingLoginBoundOwner else No_Process);
            if View.Interfaces_Found then
               Records.Values (Rec_Idx).Declared_Need_Total := View.Interfaces.Need_Total;
               Records.Values (Rec_Idx).Declared_Needs      := View.Interfaces.Needs;
            end if;
         end;
      end if;
      --  Only a program that declares the metric outlet publishes metrics;
      --  only its identity is metrics.svc's to know.
      if Recorded and then
        ST.Find (View.Declared, ST.To_Name (CuBit.Program_Descriptions.Metric_Outlet_Binding)) /= 0
      then
         Records.Values (Records.Find (newPID)).Metric_Outlet := True;
         Metric_Sources.Started (newPID, pkgId (1 .. pkgIdLen), name);
      end if;

      --  A launched child gets only what BOTH its target Trust Domain policy
      --  (CTX-002.1) AND its launcher/session envelope allow: an optional
      --  request denied by either is withheld, a required one refuses launch.
      for I in 1 .. View.Declared.Count loop
         if View.Request_Of (I) /= 0 then
            declare
               R : Caps_Request renames View.Caps (View.Request_Of (I));
               Label : constant String := String (View.Declared.Entries (I).Label.Text
                                                    (1 .. View.Declared.Entries (I).Label.Length));
               use type ST.Need, LAtt.Verdict;
               Resolved_Role : constant F.Role_ID :=
                 (if R.Kind = REQ_SERVICE and then not pendingLoginHelper
                  then FAP.Resolve_Mint_Role
                         (F.Role_ID (R.Param0), pkgId (1 .. pkgIdLen), False)
                  else F.Role_ID (R.Param0));
               Eff_Param0 : constant Unsigned_32 :=
                 (if R.Kind = REQ_SERVICE and then not pendingLoginHelper
                    and then F.Raw_Role (Resolved_Role) <= Unsigned_64 (Unsigned_32'Last)
                  then Unsigned_32 (Resolved_Role)
                  else R.Param0);
               Resolved_Tier : constant DP.Role_Tier :=
                 (if R.Kind = REQ_SERVICE and then not pendingLoginHelper
                    and then FAP.Has_Policy (Resolved_Role)
                  then (case FAP.Policy_For (Resolved_Role).Tier is
                           when FAP.Tier_Standard => DP.Standard_Role,
                           when FAP.Tier_Admin    => DP.Admin_Control,
                           when FAP.Tier_TCB      => DP.TCB_Hardware)
                  else R.Tier);
               Eff_Tier : constant DP.Role_Tier :=
                 (if R.Kind = REQ_SERVICE and then not pendingLoginHelper
                  then DP.Role_Tier'Max (R.Tier, Resolved_Tier)
                  else R.Tier);
               Req_Kind  : constant Session_Launch.Request_Kind :=
                 sessionKind (R.Kind, Eff_Param0, R.Network);
               Domain_OK : constant Boolean :=
                 (if R.Kind = CuBit.Interface_Declarations.Manifest_Request
                    or else (R.Kind = REQ_SERVICE
                             and then Unsigned_64 (R.Param0) = DRIVER_PROCMGR
                             and then (View.Interfaces_Found
                                       or else pkgId (1 .. pkgIdLen) = "com.cubit-os.tasks"
                                       or else pkgId (1 .. pkgIdLen) = "com.cubit-os.settings"))
                  then
                    Target_Domain = DI.System_Domain
                    or else (DR.Contains (Domains_State, Target_Domain)
                             and then not DR.Any_Ancestor_Frozen (Domains_State, Target_Domain))
                  else
                    Domain_Role_Admitted
                      (Target_Domain => Target_Domain,
                       Kind          => Req_Kind,
                       Param0        => Eff_Param0,
                       Rights        => R.Rights,
                       Is_Boot_Plan  => attenuateFor = No_Process,
                       Manifest_Tier => Eff_Tier));
               Launch_OK : constant Boolean :=
                 (if attenuateFor = No_Process
                    or else R.Kind = CuBit.Interface_Declarations.Manifest_Request
                  then True
                  elsif Session_Launch."=" (Req_Kind, Session_Launch.Startup_Only_Control)
                    and then Domain_OK
                    and then Domain_Delegates_Admin_Role
                      (Target_Domain, Unsigned_64 (Eff_Param0), Manifest_Tier => Eff_Tier)
                  then True
                  else launchGives (R.Kind, R.Param0, R.Rights, R.Param1, R.Network));
               Verdict   : constant LAtt.Verdict :=
                 (if Domain_OK and then Launch_OK then LAtt.Given
                  else LAtt.Decide
                    (False,
                     Optional => View.Declared.Entries (I).Requirement /= ST.Required));
            begin
               if Verdict = LAtt.Refused then
                  attenuationRefused := True;
                  if withheldLength = 0 then
                     withheldLength := Natural'Min (Label'Length, CuBit.Launch_Arguments.Withheld_Label_Bytes);
                     withheldLabel (1 .. withheldLength) :=
                       Label (Label'First .. Label'First + withheldLength - 1);
                  end if;
                  Warnings.Warn ("procmgr: launch of " & name & " refused: it requires """ &
                                 Label & """, which " &
                                 (if not Domain_OK then Domain_Label_Of (Target_Domain) & " Trust Domain policy denies"
                                  elsif launchSession then "its session withholds"
                                  else "its launcher does not hold"));
               elsif Verdict = LAtt.Withheld then
                  Withheld (I) := True;
                  Warnings.Inform ("procmgr: " & name & ": optional """ & Label &
                                   """ withheld: " &
                                   (if not Domain_OK then "denied by " & Domain_Label_Of (Target_Domain) & " Trust Domain policy"
                                    elsif launchSession then "outside its session's envelope"
                                    else "its launcher does not hold it"));
               elsif R.Kind = CuBit.Render_Authority.Manifest_Request then
                  -- A render endpoint is admitted by devmgr, never copied by
                  -- the generic service path.
                  Render.Valid := not Render.Requested and then
                    R.Rights = 3 and then R.Param0 in 0 .. 1 and then R.Param1 = 0;
                  Render.Requested := True;
                  if Render.Valid then
                     Render.Demand := (if R.Param0 = 1 then CuBit.Render_Startup.Optional
                                       else CuBit.Render_Startup.Required);
                  end if;
               end if;
            end;
         end if;
      end loop;
      --  Render approved for this child's own render request: a child it
      --  launches may ask for render too (launcherHolds).
      if launchIndex (newPID) /= 0 then
         Launches.Values (launchIndex (newPID)).Render_Approved :=
           approveRender and then Render.Requested and then Render.Valid;
      end if;

      -- A software retry must retain explicit executable opt-in. Reject
      -- malformed requests and Config storage roles before external attachment.
      if (Force_Software and then not Render.Requested) or else
        (Render.Requested and then
         (not Render.Valid or else
          (Render.Demand = CuBit.Render_Startup.Optional and then
           startupRole /= CCL.Configurations.Application) or else
          (Force_Software and then Render.Demand /= CuBit.Render_Startup.Optional)))
      then
         Stop_Suspended_Child;
         Failure := LA.Render_Denied;
         return No_Process;
      end if;

      --  A recycled PID must not inherit the previous occupant's service
      --  policy or open handles, including when this ELF has no access section.
      --  The child is still suspended: failure to establish default-deny is
      --  a launch failure, not a reason to resume with unknown authority.
      declare
         resetMessage : Message := NULL_MESSAGE;
         resetTag : MessageTag;
      begin
         resetMessage.tag :=
           (label => CuBit.Filesystems.OP_REVOKE_ACL, length => 1,
            protocol => 0, ipc => <>, reserved => 0);
         resetMessage.words (0) := To_Word (newPID);
         resetTag := capCall (PH.Filesystem, resetMessage, Deadline_After (5_000));
         if resetTag.label /= CuBit.Filesystems.REPLY_OK then
            debugPrint ("procmgr: filesystem policy reset failed" & LF);
            Stop_Suspended_Child;
            return No_Process;
         end if;
         -- Config scopes are also keyed by PID. Reset even when the new ELF
         -- declares no Config scopes; absence must mean deny, not inheritance.
         if Registered_Driver (DRIVER_CONFIG) /= No_Process then
            declare
               Config_Reset : Message := NULL_MESSAGE;
            begin
               Config_Reset.tag :=
                 (label => CuBit.Filesystems.OP_REVOKE_ACL, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
               Config_Reset.words (0) := To_Word (newPID);
               resetTag := capCall (PH.Config, Config_Reset, Deadline_After (5_000));
               if resetTag.label /= CuBit.Filesystems.REPLY_OK then
                  debugPrint ("procmgr: config policy reset failed" & LF);
                  Stop_Suspended_Child;
                  return No_Process;
               end if;
            end;
         end if;
         --  Metrics scopes likewise (MET-002).
         if ensureMetricsPolicy then
            declare
               Metrics_Reset : Message := NULL_MESSAGE;
            begin
               Metrics_Reset.tag :=
                 (label => CuBit.Metric_Protocol.Operation'Enum_Rep (CuBit.Metric_Protocol.Revoke_Scopes),
                  length => CuBit.Metric_Protocol.Message_Words, protocol => 0, ipc => <>, reserved => 0);
               Metrics_Reset.words (0) := To_Word (newPID);
               resetTag := capCall (Metrics_Policy, Metrics_Reset, Deadline_After (5_000));
               if resetTag.label /= REPLY_OK then
                  debugPrint ("procmgr: metrics policy reset failed" & LF);
                  Stop_Suspended_Child;
                  return No_Process;
               end if;
            end;
         end if;
         --  TLS scopes are keyed by PID too: a reused PID must not inherit
         --  another program's names.
         if ensureTLSPolicy then
            declare
               TLS_Reset : Message := NULL_MESSAGE;
            begin
               TLS_Reset.tag :=
                 (label => CuBit.TLS_Protocol.Revoke_Operation, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
               TLS_Reset.words (0) := To_Word (newPID);
               resetTag := capCall (TLS_Policy, TLS_Reset, Deadline_After (5_000));
               if resetTag.label /= REPLY_OK then
                  debugPrint ("procmgr: tls policy reset failed" & LF);
                  Stop_Suspended_Child;
                  return No_Process;
               end if;
            end;
         end if;
         --  SEC-029.1: Reset secrets.svc identity/scopes before resuming child.
         if ensureSecretsPolicy then
            declare
               Sec_Reset : Message := NULL_MESSAGE;
            begin
               Sec_Reset.tag :=
                 (label => CuBit.Secrets_Protocol.Revoke_Process_Operation, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
               Sec_Reset.words (0) := To_Word (newPID);
               resetTag := capCall (Secrets_Policy, Sec_Reset, Deadline_After (500));
               if resetTag.label /= REPLY_OK then
                  debugPrint ("procmgr: secrets policy reset failed" & LF);
                  Stop_Suspended_Child;
                  return No_Process;
               end if;
            end;
         end if;
      end;

      --  Parse .cubit.access and install only its validated scopes.
      Ensure_Zone_Home_Dir (Target_Domain);
      Span_Reset := CuBit.Monotonic.Milliseconds;
      declare
         Policy_Ready : Boolean;
      begin
         parseAndSendACL (newPID, elfSize, Policy_Ready,
                          binaryName => name,
                          networkApproved => approveNetwork /= No_Network or else launchSession,
                          targetDomain => Target_Domain);
         if Policy_Ready and then not attenuationRefused and then
           not launchDirectoryVisible (newPID)
         then
            directoryRefused := True;
         end if;
         if not Policy_Ready or else attenuationRefused or else directoryRefused then
            -- Child has never run. Remove partial service-side installation
            -- BEFORE killing it, while its PID is still occupied; cleanup
            -- must not accidentally address a later occupant of that PID.
            Failure :=
              (if attenuationRefused or else directoryRefused then LA.Not_Granted
               else LA.Capability_Denied);
            Discard_Authorized_Child;
            return No_Process;
         end if;
         if pkgIdLen > 0 then
            Push_Process_Secrets_Identity
              (newPID, Target_Domain, pkgId (1 .. pkgIdLen),
               Helper_Proto_Mask => (if pendingLoginHelper then pendingLoginProtoMask else 0),
               Bound_Owner_PID   => (if pendingLoginHelper then pendingLoginBoundOwner else No_Process));
         end if;
         if pendingLoginHelper then
            Sync_Login_Attestation_Key_If_Ready;
         end if;
      end;

      if startupRole = CCL.Configurations.Config_Storage then
         declare
            Attachment : Message := NULL_MESSAGE;
         begin
            --  Selected by trusted init.ccl, not by executable identity or a
            --  public spawn request. Never overwrite an installed backend.
            --  config.svc takes the worker's endpoint from this call's offer.
            Config_Storage_Selected := True;
            if Registered_Driver (DRIVER_CONFIG) = No_Process then
               Failure := LA.Service_Unavailable;
               Discard_Authorized_Child;
               return No_Process;
            end if;
            Attachment.tag := (label => Config_Worker_Startup.Operation'Enum_Rep
              (Config_Worker_Startup.Attach_Worker), length => 1, protocol => 0, ipc => <>, reserved => 0);
            Attachment.words (0) := To_Word (newPID);
            --  Badged: the worker accepts only requests carrying this tag
            --  from the registered Config (Config_Worker_Startup).
            Attachment.tag := HIPC.Call_With
              (PH.Config, Attachment, CuBit.Messages.Wait_Forever,
               [1 => HIPC.Copied (Badged (Child.Mailbox, H.Read_Write, Config_Worker_Startup.Worker_Request_Tag))], 0).Tag;
            if Attachment.tag.label /= REPLY_OK or Attachment.tag.length /= 1
              or Attachment.tag.protocol /= 0 or Attachment.tag.reserved /= 0
              or Attachment.words /= [0, 0, 0, 0]
            then
               debugPrint ("procmgr: Config storage attachment failed" & LF);
               Discard_Authorized_Child;
               return No_Process;
            end if;
         end;
      end if;

      if Render.Requested then
         declare
            use type Render_Launch.Phase, CuBit.Render_Startup.Decision;
            Accepted : Boolean := False;
            Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            Deadline : Unsigned_64 := Now;
            Mode : constant CuBit.Render_Startup.Attempt :=
              (if Force_Software then CuBit.Render_Startup.Software_Only else
               CuBit.Render_Startup.Initial_Attempt
                 (Render.Demand, approveRender));
            Next : CuBit.Render_Startup.Decision;
            Entry_State : CuBit.Render_Startup.Capability := CuBit.Render_Startup.Unknown;
         begin
            Identity := GPU_Grants.Incarnation (Captured_Child);
            if Force_Software
              and then not CuBit.Render_Startup.Fresh_Retry (Prior_Incarnation, Identity)
            then
               Discard_Authorized_Child;
               return No_Process;
            end if;
            debugPrint ("procmgr: render attempt incarnation=" & Image (Identity) &
              " software=" & Boolean'Image (Mode = CuBit.Render_Startup.Software_Only) & LF);
            -- Only a trusted startup plan supplies this approval, or a
            -- launcher it was approved for passes it on (launcherHolds).
            if Mode = CuBit.Render_Startup.With_Render and then
              approveRender and then Render.Valid and then
              Now <= Unsigned_64'Last - 6_000
            then
               Deadline := Now + 6_000;
               Render_Launch.Start
                 (Render_Launcher, True, Captured_Child, Deadline, Render_Ticket);
               Accepted := Render_Launch.State (Render_Launcher, Render_Ticket) =
                 Render_Launch.Admitted;
               if Accepted then
                  Render_Endpoint := Render_Launch.Render (Render_Launcher, Render_Ticket);
                  Accepted := Valid (Render_Endpoint);
               end if;
            end if;
            --  What the child's render entry will be: the admitted session,
            --  or nothing (a software start installs none).
            if Mode = CuBit.Render_Startup.Software_Only then
               Entry_State := CuBit.Render_Startup.Empty;
            elsif Accepted then
               Entry_State := CuBit.Render_Startup.Render_Endpoint;
            end if;
            Next := CuBit.Render_Startup.Decide
              (Render.Demand, Mode,
               approveRender and Render.Valid,
               (case Render_Launch.State (Render_Launcher, Render_Ticket) is
                  when Render_Launch.Absent => CuBit.Render_Startup.Not_Requested,
                  when Render_Launch.Pending => CuBit.Render_Startup.Pending,
                  when Render_Launch.Rejected => CuBit.Render_Startup.Rejected,
                  when Render_Launch.Admitted => CuBit.Render_Startup.Admitted,
                  when Render_Launch.Uncertain => CuBit.Render_Startup.Uncertain),
               Entry_State);
            if Next not in CuBit.Render_Startup.Resume_Render | CuBit.Render_Startup.Resume_Software then
               -- Timeout is NOT remote cancellation or retirement; this
               -- child is discarded and a late success can never resume it.
               debugPrint ("procmgr: render admission denied; child not resumed" & LF);
               declare
                  --  Discarding forgets the ticket: name its outcome first.
                  --  Named here: the runtime discards enumeration names.
                  Outcome : constant String :=
                    (case Render_Launch.State (Render_Launcher, Render_Ticket) is
                       when Render_Launch.Absent => "not requested",
                       when Render_Launch.Rejected => "rejected",
                       when Render_Launch.Pending => "unanswered",
                       when Render_Launch.Admitted => "admitted",
                       when Render_Launch.Uncertain => "uncertain");
               begin
                  Withdrawn_Render_Outcome := Render_Launch.State (Render_Launcher, Render_Ticket);
                  Discard_Authorized_Child;
                  Retry := CuBit.Render_Startup.Retry_Software (Next, Stop_Accepted);
                  Warnings.Inform
                    ("procmgr: " & name & " render admission " & Outcome &
                     "; launch attempt pid" & Image (newPID) & " withdrawn" &
                     (if Retry then ", retrying with software rendering" else ""));
               end;
               Failure := LA.Render_Denied;
               return No_Process;
            end if;
            Report_Render_Path (newPID, name, Next = CuBit.Render_Startup.Resume_Render,
                                approveRender, Mode = CuBit.Render_Startup.Software_Only,
                                Render_Launch.State (Render_Launcher, Render_Ticket));
            if Next = CuBit.Render_Startup.Resume_Render then
               if Target_Domain /= DI.System_Domain
                 and then H.Valid (PH.Domain_Authority)
                 and then Valid (Render_Endpoint)
               then
                  --  CTX-001: intel-gpu.drv's Render_Endpoint is a shared
                  --  System-domain service endpoint handed out with per-session
                  --  badges across Trust Domains, never a single-peer bridge.
                  --  Mark it Broker_Endpoint (like Mint_Service) so clients in
                  --  non-System domains can open their GPU queue channel
                  --  (which transfers a signal-only thread waker) and multiple
                  --  domains do not clobber one another's Bridge_Peer.
                  declare
                     Broker_OK : Boolean := False;
                  begin
                     Ensure_System_Broker_Endpoint
                       (Render_Endpoint, "render-endpoint for " & name, Broker_OK);
                     if not Broker_OK then
                        Discard_Authorized_Child;
                        Failure := LA.Capability_Denied;
                        return No_Process;
                     end if;
                  end;
               end if;
               debugPrint ("procmgr: render admission complete" & LF);
               Warnings.Inform ("procmgr: stage render-admission ok " & name & " GPU session admitted");
            else
               Render_Endpoint := H.No_Endpoint;
               debugPrint ("procmgr: render software-only admitted" & LF);
               if approveRender and then Mode /= CuBit.Render_Startup.Software_Only then
                  Warnings.Inform ("procmgr: stage render-admission fail " & name &
                    " admission=" & (case Render_Launch.State (Render_Launcher, Render_Ticket) is
                                       when Render_Launch.Absent => "not-requested",
                                       when Render_Launch.Rejected => "rejected",
                                       when Render_Launch.Pending => "unanswered",
                                       when Render_Launch.Admitted => "admitted",
                                       when Render_Launch.Uncertain => "uncertain") &
                    "; software rendering");
               end if;
            end if;
         end;
      end if;

      --  The startup table, appended to the launch block, which goes in
      --  before the child first runs (the kernel takes it only then, once).
      t0 := CuBit.Monotonic.Milliseconds;
      declare
         package LE renames CuBit.Launch_Envelopes;
         Built : ST.Table;
         Result : SB.Build_Result;
         Encoded : ST.Bytes (1 .. ST.Maximum_Table_Bytes);
         Encoded_Length : ST.Table_Length;
         Envelope_Length : LE.Block_Length := Block_Length;
         Fits : Boolean;
         use type SB.Build_Status;
      begin
         Build (Context, View.Declared,
                HC.Table_Word (Child.Child_Self), HC.Table_Word (Child.Child_Self_Process),
                HC.Table_Word (Child.Child_Self_Recv),
                Built, Result);
         if Result.Status /= SB.Ready then
            Warnings.Warn
              ("procmgr: launch of " & name & " refused: startup table " &
               SB.Build_Status'Image (Result.Status) &
               (if Result.Index in 1 .. View.Declared.Count
                then " at """ & String (View.Declared.Entries (Result.Index).Label.Text
                         (1 .. View.Declared.Entries (Result.Index).Label.Length)) &
                     """ (" & SB.Mint_Outcome'Image (Result.Why) & ")"
                else ""));
            Failure :=
              (if Result.Status /= SB.Required_Refused then LA.Startup_Table_Invalid
               else
                 (case Result.Why is
                    when SB.Not_Available | SB.Timed_Out => LA.Service_Unavailable,
                    when SB.Out_Of_Memory => LA.Out_Of_Memory,
                    when others => LA.Capability_Denied));
            Discard_Authorized_Child;
            return No_Process;
         end if;
         --  The introducer (CuBit.Late_Introduction): procmgr's endpoint,
         --  badged, when a decision was kept for a late introduction. Its
         --  name is never a declared one; without room it is left out (the
         --  program runs without the optional services, as before).
         if Late_Kept or else Desktop_Client_Granted
           or else Wifi_Client_Granted or else Bluetooth_Client_Granted
         then
            declare
               Label    : constant ST.Name := ST.To_Name (LI.Binding);
               Handle   : Unsigned_64;
               Outcome  : SB.Mint_Outcome;
               Intro_OK : Boolean := True;
            begin
               if Target_Domain /= DI.System_Domain and then H.Valid (PH.Domain_Authority) then
                  Ensure_System_Broker_Endpoint
                    (PH.Self_Grantable, "introducer for " & name, Intro_OK);
               end if;
               if Intro_OK and then Built.Count < ST.Maximum_Entries
                 and then ST.Find (Built, Label) = 0
               then
                  Install (Badged (PH.Self_Grantable, H.Read_Write, LI.Introducer_Tag), Handle, Outcome);
                  if Outcome = SB.Granted then
                     Built.Count := Built.Count + 1;
                     Built.Entries (Built.Count) :=
                       (Label => Label, Kind => ST.Endpoint, Requirement => ST.Optional,
                        State => ST.Granted, Handle => Handle);
                  end if;
               end if;
               if Built.Count = 0 or else ST.Find (Built, Label) = 0 then
                  if Late_Kept then
                     Warnings.Warn ("procmgr: " & name & ": no room for its introducer; " &
                                    "its optional services stay absent");
                     forgetLate (newPID);
                  end if;
               end if;
            end;
         end if;
         --  The ACPI windows, after the built entries, each under its own
         --  name (CuBit.ACPI_Hardware_Authority): never in place of a
         --  declared name, never past the table.
         for K in 1 .. ACPI_Window_Total loop
            declare
               Label : constant ST.Name := ST.To_Name
                 (AHA.IO_Label (String (ACPI_Binding.Text (1 .. ACPI_Binding.Length)), K));
            begin
               if Built.Count = ST.Maximum_Entries or else ST.Find (Built, Label) /= 0
                 or else not ST.Valid_Name (Label)
               then
                  Warnings.Warn ("procmgr: launch of " & name &
                                 " refused: its ACPI window names do not fit its startup table");
                  Failure := LA.Startup_Table_Invalid;
                  Discard_Authorized_Child;
                  return No_Process;
               end if;
               Built.Count := Built.Count + 1;
               Built.Entries (Built.Count) :=
                 (Label => Label, Kind => ST.IO_Ports, Requirement => ST.Required,
                  State => ST.Granted, Handle => ACPI_Window_Words (K));
            end;
         end loop;
         for K in 1 .. ACPI_Memory_Total loop
            declare
               Label : constant ST.Name := ST.To_Name
                 (AHA.Memory_Label (String (ACPI_Binding.Text (1 .. ACPI_Binding.Length)), K));
            begin
               if Built.Count = ST.Maximum_Entries or else ST.Find (Built, Label) /= 0
                 or else not ST.Valid_Name (Label)
               then
                  Warnings.Warn ("procmgr: launch of " & name &
                                 " refused: its ACPI memory window names do not fit its startup table");
                  Failure := LA.Startup_Table_Invalid;
                  Discard_Authorized_Child;
                  return No_Process;
               end if;
               Built.Count := Built.Count + 1;
               Built.Entries (Built.Count) :=
                 (Label => Label, Kind => ST.Device_Memory, Requirement => ST.Required,
                  State => ST.Granted, Handle => ACPI_Memory_Words (K));
            end;
         end loop;
         if ACPI_Data_Word /= ST.No_Handle then
            declare
               Label : constant ST.Name := ST.To_Name
                 (CuBit.Firmware_Data_Exchange.Data_Label
                    (String (ACPI_Binding.Text (1 .. ACPI_Binding.Length))));
            begin
               if Built.Count = ST.Maximum_Entries or else ST.Find (Built, Label) /= 0
                 or else not ST.Valid_Name (Label)
               then
                  Warnings.Warn ("procmgr: launch of " & name &
                                 " refused: its firmware-data endpoint name does not fit its startup table");
                  Failure := LA.Startup_Table_Invalid;
                  Discard_Authorized_Child;
                  return No_Process;
               end if;
               Built.Count := Built.Count + 1;
               Built.Entries (Built.Count) :=
                 (Label => Label, Kind => ST.Endpoint, Requirement => ST.Required,
                  State => ST.Granted, Handle => ACPI_Data_Word);
            end;
         end if;
         --  The SCI line: Granted, or Absent when it was asked and refused.
         if ACPI_SCI_Asked then
            declare
               Label : constant ST.Name := ST.To_Name
                 (AHA.SCI_Label (String (ACPI_Binding.Text (1 .. ACPI_Binding.Length))));
            begin
               if Built.Count = ST.Maximum_Entries or else ST.Find (Built, Label) /= 0
                 or else not ST.Valid_Name (Label)
               then
                  Warnings.Warn ("procmgr: launch of " & name &
                                 " refused: its ACPI SCI name does not fit its startup table");
                  Failure := LA.Startup_Table_Invalid;
                  Discard_Authorized_Child;
                  return No_Process;
               end if;
               Built.Count := Built.Count + 1;
               Built.Entries (Built.Count) :=
                 (if ACPI_SCI_Word /= ST.No_Handle
                  then (Label => Label, Kind => ST.Interrupt, Requirement => ST.Optional,
                        State => ST.Granted, Handle => ACPI_SCI_Word)
                  else (Label => Label, Kind => ST.Interrupt, Requirement => ST.Optional,
                        State => ST.Absent, Handle => ST.No_Handle));
            end;
         end if;
         --  The platform-register pool: Granted, or Absent when refused/unavailable.
         if ACPI_Pool_Asked then
            declare
               Label : constant ST.Name := ST.To_Name
                 (AHA.Pool_Label (String (ACPI_Binding.Text (1 .. ACPI_Binding.Length))));
            begin
               if Built.Count = ST.Maximum_Entries or else ST.Find (Built, Label) /= 0
                 or else not ST.Valid_Name (Label)
               then
                  Warnings.Warn ("procmgr: launch of " & name &
                                 " refused: its ACPI pool name does not fit its startup table");
                  Failure := LA.Startup_Table_Invalid;
                  Discard_Authorized_Child;
                  return No_Process;
               end if;
               Built.Count := Built.Count + 1;
               Built.Entries (Built.Count) :=
                 (if ACPI_Pool_Word /= ST.No_Handle
                  then (Label => Label, Kind => ST.Device_Memory, Requirement => ST.Optional,
                        State => ST.Granted, Handle => ACPI_Pool_Word)
                  else (Label => Label, Kind => ST.Device_Memory, Requirement => ST.Optional,
                        State => ST.Absent, Handle => ST.No_Handle));
            end;
         end if;
         for K in 1 .. Ring_Startup_Count loop
            declare
               Label : constant ST.Name :=
                 ST.To_Name ("cubit-ring-" & Character'Val (Character'Pos ('0') + K));
            begin
               if Built.Count < ST.Maximum_Entries and then ST.Find (Built, Label) = 0 then
                  Built.Count := Built.Count + 1;
                  Built.Entries (Built.Count) :=
                    (Label => Label, Kind => ST.Memory, Requirement => ST.Optional,
                     State => ST.Granted, Handle => Ring_Startup_Words (K));
               end if;
            end;
         end loop;
         ST.Encode (Built, Encoded, Encoded_Length);
         for K in 1 .. Block_Length loop
            launchEnvelope (K) := launchBlock (K);
         end loop;
         LE.Append (launchEnvelope, Envelope_Length, Encoded (1 .. Encoded_Length), Fits);
         if not Fits then
            debugPrint ("procmgr: launch envelope overflow" & LF);
            Discard_Authorized_Child;
            return No_Process;
         end if;
         if Envelope_Length > 0 then
            declare
               Made : Boolean := False;
            begin
               HC.Make_Envelope_Memory
                 (launchEnvelope'Address, Unsigned_64 (Envelope_Length), Envelope_Mem, Made);
               if not Made then
                  debugPrint ("procmgr: launch envelope memory allocation failed" & LF);
                  Discard_Authorized_Child;
                  return No_Process;
               end if;
               Envelope_Bytes := Unsigned_64 (Envelope_Length);
            end;
         end if;
      end;
      t1 := CuBit.Monotonic.Milliseconds;
      debugPrint ("procmgr: startup table took ");
      printDec (Unsigned_32 (t1 - t0));
      debugPrint ("ms" & LF);

      --  Resource quotas from the config store (overwrites elfBuf), given
      --  to the kernel as the child starts.
      Span_Setup := CuBit.Monotonic.Milliseconds;
      declare
         maxFrames   : Unsigned_32 := 0;
         cpuQuotaUs  : Unsigned_32 := 0;
         cpuPeriodUs : Unsigned_32 := 0;
      begin
         if pkgIdLen > 0 then
            queryConfigQuota (pkgId (1 .. pkgIdLen), maxFrames, cpuQuotaUs, cpuPeriodUs);
         else
            queryConfigQuota (name, maxFrames, cpuQuotaUs, cpuPeriodUs);
         end if;
         if maxFrames /= 0 or cpuQuotaUs /= 0 then
            recordAuthority
              (newPID, 0, AUTH_SOURCE_CONFIG_POLICY, AUTH_REASON_CONFIG_QUOTA,
               0, False, True, 0, Unsigned_64 (maxFrames),
               Unsigned_64 (cpuQuotaUs) or Shift_Left (Unsigned_64 (cpuPeriodUs), 32));
            debugPrint ("procmgr: config resource quota applied" & LF);
         end if;
         --  CTX-001: Bind interactive apps to their default Trust Domain before
         --  HC.Resume (Unstarted phase) and bridge Child.Mailbox back to
         --  System_Domain so Deliver_Bootstrap transfers startup handles cleanly.
         if Domain_Identities."/=" (Target_Domain, Domain_Identities.No_Domain)
           and then Domain_Identities."/=" (Target_Domain, Domain_Identities.System_Domain)
           and then H.Valid (PH.Domain_Authority)
         then
            declare
               use type Domain_ABI.Outcome;
               Bind_Res   : constant Domain_ABI.Outcome :=
                 CuBit.Handles.Domains.Bind_Process
                   (PH.Domain_Authority, Child.Control, Target_Domain);
               Bridge_Res : Domain_ABI.Outcome := Domain_ABI.Invalid_Target;
            begin
               if Bind_Res = Domain_ABI.Done then
                  Bridge_Res := CuBit.Handles.Domains.Create_Bridge
                    (PH.Domain_Authority, Child.Mailbox, Domain_Identities.System_Domain);
               end if;
               if Bind_Res /= Domain_ABI.Done or else Bridge_Res /= Domain_ABI.Done then
                  Warnings.Warn
                    ("procmgr: trust domain bind failed for " & pkgId (1 .. pkgIdLen) &
                     " (bind=" & Domain_ABI.Outcome'Image (Bind_Res) &
                     ", bridge=" & Domain_ABI.Outcome'Image (Bridge_Res) & ")");
                  Discard_Authorized_Child;
                  return No_Process;
               end if;
               debugPrint ("procmgr: bound " & pkgId (1 .. pkgIdLen) &
                           " pid" & Image (newPID) &
                           " to trust domain" &
                           Unsigned_64'Image (Domain_Identities.To_Word (Target_Domain)) & LF);
            end;
         end if;
         --  A held Start_Child (SUP-001) waits for its supervisor's
         --  Release (releaseChild), which applies the same quotas and
         --  delivers the child's bootstrap handles.
         if pendingHold then
            if not Store_Held_Bootstrap
              (newPID, Bootstrap_Words, Bootstrap_Count,
               Bootstrap_ABI.Max_Batch_Handles
                 (Unsigned_64 (ST.Effective_Limit (View.Declared.Limit))),
               Envelope_Mem, Envelope_Bytes, Granted_Publications)
            then
               debugPrint ("procmgr: held bootstrap slots exhausted" & LF);
               Discard_Authorized_Child;
               return No_Process;
            end if;
            debugPrint ("procmgr: held PID " & Image (newPID) & " for its supervisor" & LF);
         elsif not HC.Resume
           (newPID, Child.Control, Unsigned_64 (maxFrames),
            Unsigned_64 (cpuQuotaUs) or Shift_Left (Unsigned_64 (cpuPeriodUs), 32),
            Publications    => Granted_Publications,
            Expect_Envelope => True)
           or else not HC.Deliver_Bootstrap
             (Target          => Child.Mailbox,
              Words           => Bootstrap_Words,
              Count           => Bootstrap_Count,
              Deadline_Ms     => Deadline_After (5_000),
              Max_Batch       => Bootstrap_ABI.Max_Batch_Handles
                (Unsigned_64 (ST.Effective_Limit (View.Declared.Limit))),
              Envelope_Mem    => Envelope_Mem,
              Envelope_Bytes  => Envelope_Bytes,
              Expect_Envelope => True)
         then
            debugPrint ("procmgr: child resume or bootstrap delivery rejected" & LF);
            Discard_Authorized_Child;
            return No_Process;
         end if;
         Bootstrap_Count := 0;
         Close_Launch_Handles;
      end;
      declare
         Known      : constant Records.Index := Records.Find (newPID);
         Eff_Domain : constant DI.Domain_Identity :=
           (if Target_Domain = DI.No_Domain then DI.System_Domain else Target_Domain);
      begin
         if Known /= 0 then
            Records.Values (Known).Domain := Eff_Domain;
            Records.Values (Known).Desktop_Client := Desktop_Client_Granted;
            Records.Values (Known).Desktop_Rights := Desktop_Client_Rights;
            Records.Values (Known).Wifi_Client := Wifi_Client_Granted;
            Records.Values (Known).Wifi_Rights := Wifi_Client_Rights;
            Records.Values (Known).Bluetooth_Client := Bluetooth_Client_Granted;
            Records.Values (Known).Bluetooth_Rights := Bluetooth_Client_Rights;
            Records.Values (Known).Bluetooth_Role := Bluetooth_Client_Role;
            Records.Values (Known).Has_Network := View.Has_Network and then not pendingStripNetwork;
            Records.Values (Known).Activation_Depth := pendingActivationDepth;
            if not pendingHold then
               Records.Values (Known).Resumed := True;
            end if;
            if not Records.Values (Known).Domain_Counted then
               DR.Note_Process_Delta (Domains_State, Eff_Domain, Increment => True);
               Records.Values (Known).Domain_Counted := True;
            end if;
         end if;
         if View.Interfaces_Found and then View.Interfaces.Offer_Total > 0 then
            Register_Catalog_Entry
              (Pkg_Name  => (if pkgIdLen > 0 then pkgId (1 .. pkgIdLen) else ""),
               File_Name => name,
               Decls     => View.Interfaces,
               Has_Net   => View.Has_Network);
         end if;
      end;

      debugPrint ("procmgr: resumed PID ");
      debugPrint (Image (newPID));
      debugPrint ("" & LF);

      declare
         Done : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         function Ms (From, To : Unsigned_64) return String is
            Text : constant String := Unsigned_64'Image (if To >= From then To - From else 0);
         begin
            return Text (Text'First + 1 .. Text'Last);
         end Ms;
      begin
         if Done - Span_Start >= Slow_Spawn_Ms then
            Warnings.Inform ("procmgr: spawn " & name & " pid" & Image (newPID) & " took " &
                             Ms (Span_Start, Done) & " ms: read " & Ms (Span_Start, Span_Read) &
                             ", kernel spawn " & Ms (Span_Read, Span_Spawned) &
                             ", policy resets " & Ms (Span_Spawned, Span_Reset) &
                             ", access and grants " & Ms (Span_Reset, Span_Setup) &
                             ", quota and resume " & Ms (Span_Setup, Done));
         end if;
      end;

      --  A provider started: once it registers, every holder waiting for
      --  its role is introduced to it (devmgr: logstore and the desktop;
      --  programs: the optional entries they were started without).
      for Role in Provides'Range loop
         if Provides (Role) then
            Introduce_When_Registered (Role) := True;
         end if;
      end loop;

      --  Record declared stream bitmask for the launch reply (word 3).
      if streamBitmask /= 0 then
         declare
            Known : constant Records.Index := Records.Find (newPID);
         begin
            if Known /= 0 then
               Records.Values (Known).Stream_Mask := streamBitmask;
            end if;
         end;
      end if;

      return newPID;
   end Spawn_Attempt;

   function spawnByName
     (name        : String;
      requester   : Process_ID := No_Process;
      approveNetwork : Network_Approval := No_Network;
      approveRender : Boolean := False;
      systemStartup : Boolean := False;
      startupRole : CCL.Configurations.Startup_Role := CCL.Configurations.Application;
      approveFirmwareSnapshot : Boolean := False;
      approveACPIHardware : Boolean := False;
      approvePCIConfig : Boolean := False;
      approveFirmwareData : Boolean := False;
      approveDisplayCapture : Boolean := False;
      approvePlatformPower : Boolean := False;
      approveTrace : Boolean := False;
      approveTestConsole : Boolean := False;
      approveVMCreate : Boolean := False;
      readyDeadlineMs : CCL.Configurations.Ready_Deadline;
      mayWait : Boolean;
      Waits : out Awaited_Access;
      Failure : out CuBit.Launch_Arguments.Launch_Failure)
      return Process_ID
   is
      Retry : Boolean;
      Identity, Retry_Identity : Process_ID;
      Result : Process_ID;
   begin
      --  PWR-003: nothing starts once the system is stopping.
      if Shutting_Down then
         Waits := null;
         Failure := CuBit.Launch_Arguments.Spawn_Failed;
         Warnings.Warn ("procmgr: launch of " & name & " refused: the system is stopping");
         return No_Process;
      end if;
      Result := Spawn_Attempt
        (False, No_Process, Retry, Identity, Failure, name, requester,
         approveNetwork, approveRender, systemStartup, startupRole, approveFirmwareSnapshot,
         approveACPIHardware, approvePCIConfig, approveFirmwareData,
         approveDisplayCapture, approvePlatformPower, approveTrace, approveTestConsole,
         approveVMCreate, readyDeadlineMs, mayWait, Waits);
      if Result = No_Process and then Retry then
         -- Exactly one fresh attempt, with no broker request. The failed
         -- attempt's launcher resources stay retained independently. The
         -- first got past its waits, so this one never waits.
         debugPrint ("procmgr: render retry software with fresh child" & LF);
         Result := Spawn_Attempt
           (True, Identity, Retry, Retry_Identity, Failure, name, requester,
            approveNetwork, approveRender, systemStartup, startupRole,
            approveFirmwareSnapshot, approveACPIHardware, approvePCIConfig,
            approveFirmwareData, approveDisplayCapture, approvePlatformPower, approveTrace,
            approveTestConsole, approveVMCreate,
            readyDeadlineMs, False, Waits);
      end if;
      shrinkBuffer;
      return Result;
   end spawnByName;

   ---------------------------------------------------------------------------
   --  Parked launches (CAP-003 startup waits): launches waiting for their
   --  starting providers, oldest first, on the heap (CuAlloc), as many as
   --  are waiting. The service loop looks at them every
   --  Registration_Poll_Ms while any is parked (resumeParked); registration
   --  is the kernel's registry publication (Registered_Driver), which
   --  procmgr reads without a call, and a provider's end is its
   --  EVENT_CHILD_EXIT, which clears its Registrants entry.
   --  A startup plan entry holds the plan's later entries back (they start
   --  in order); an OP_LAUNCH request keeps its requester's
   --  reply, saved, and is served again from its message when its waits end.
   ---------------------------------------------------------------------------
   type Parked_Kind is (Plan_Launch, Launch_Request);
   type Parked_Launch;
   type Parked_Access is access Parked_Launch;
   type Parked_Launch (Name_Length : Natural) is record
      Kind         : Parked_Kind := Plan_Launch;
      --  For its refusal.
      Name         : String (1 .. Name_Length);
      --  Plan_Launch: its plan entry.
      Entry_Number : CCL.Configurations.Launch_Number := 0;
      --  Requests: the requester, its request, carried CAP_MEMORY handles,
      --  and its saved reply.
      Sender       : Process_ID := No_Process;
      Request      : Message := NULL_MESSAGE;
      Request_Mem  : MO.Memory := MO.No_Memory;
      Ring_Mems    : Pending_Ring_Mem_Array := [others => MO.No_Memory];
      Ring_Count   : Natural range 0 .. 3 := 0;
      Answer       : H.Reply := H.No_Reply;
      Waits        : Awaited_Access;
      Next         : Parked_Access;
   end record;
   procedure Free is new Ada.Unchecked_Deallocation (Parked_Launch, Parked_Access);
   Parked_First, Parked_Last : Parked_Access := null;

   procedure park (Item : Parked_Access) is
   begin
      if Parked_Last = null then
         Parked_First := Item;
      else
         Parked_Last.Next := Item;
      end if;
      Parked_Last := Item;
   end park;

   --  A request served again once its waits end: answered through the reply
   --  saved when it was parked, and never parked again.
   Deferred_Answer : H.Reply := H.No_Reply;
   Deferred_Request_Mem : MO.Memory := MO.No_Memory;
   Deferred_Ring_Mems : Pending_Ring_Mem_Array := [others => MO.No_Memory];
   Deferred_Ring_Count : Natural range 0 .. 3 := 0;
   function servingDeferred return Boolean is (H.Valid (Deferred_Answer));

   --  Answer the OP_LAUNCH request being served.
   procedure answerRequest
     (dest : Process_ID; label : Unsigned_32; word0 : Unsigned_64;
      More : CuBit.Launch_Arguments.Label_Words := [others => 0];
      Length : Unsigned_8 := 1)
   is
      Answer : Message := NULL_MESSAGE;
      Ignore : Boolean;
      Ignore_Sent : Unsigned_64;
   begin
      Answer.tag := (label => label, length => Length, protocol => 0, ipc => <>, reserved => 0);
      Answer.words := [word0, More (1), More (2), More (3)];
      if servingDeferred then
         --  Used up either way; a requester gone since has no one to tell.
         Ignore := HIPC.Answer (Deferred_Answer, Answer);
         Deferred_Answer := H.No_Reply;
      else
         Ignore_Sent := reply (dest, Answer);
      end if;
   end answerRequest;

   --  Park the request being served until its Waits end, keeping its reply
   --  and carried CAP_MEMORY handles; False (Waits freed) when the reply
   --  cannot be kept.
   function parkRequest
     (Kind : Parked_Kind; sender : Process_ID; msg : Message; Name : String;
      Waits : in out Awaited_Access;
      Request_Mem : in out MO.Memory;
      Ring_Mems : in out Pending_Ring_Mem_Array;
      Ring_Count : in out Natural) return Boolean
   is
      Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
   begin
      if not Saved.Saved then
         debugPrint ("procmgr: launch of " & Name & " cannot wait: its reply was not kept" & LF);
         Free (Waits);
         return False;
      end if;
      park (new Parked_Launch'
              (Name_Length => Name'Length, Kind => Kind, Name => Name, Entry_Number => 0,
               Sender => sender, Request => msg, Request_Mem => Request_Mem,
               Ring_Mems => Ring_Mems, Ring_Count => Ring_Count,
               Answer => Saved.Handle, Waits => Waits, Next => null));
      Request_Mem := MO.No_Memory;
      Ring_Mems := [others => MO.No_Memory];
      Ring_Count := 0;
      Waits := null;
      return True;
   end parkRequest;

   ---------------------------------------------------------------------------
   --  Staged programs (SELF-002, device builds): a launch-table directory
   --  (CuBit.Launch_Authority.Admits_Staged) admits programs beneath it
   --  while the device owner allows it: the Desktop's "Allow app
   --  replacement" switch, which only the registered Desktop sets
   --  (Staged_Switch_Operation). Off until then. The launcher must also
   --  hold a read scope covering the program's name. A staged program is
   --  not signature-checked: signed admission is not built yet.
   ---------------------------------------------------------------------------
   Staged_Switch_Operation : constant Unsigned_32 := CuBit.Launch_Authority.Staged_Switch_Operation;
   Staged_Launches_Allowed : Boolean := False;

   type Launch_Admission is (Named, Staged, Staged_Switch_Off, Not_Admitted);

   function admitLaunch (Launcher : Launch_State; Name : String) return Launch_Admission is
      Readable : Boolean := False;
   begin
      if Launcher.Table = null then
         return Not_Admitted;
      elsif LAuth.Contains (Launcher.Table.all, Name) then
         return Named;
      elsif not LAuth.Admits_Staged (Launcher.Table.all, Name) then
         return Not_Admitted;
      end if;
      for h in 1 .. Launcher.Scope_Count loop
         Readable := Readable or else LAuth.Scope_Covered
           (Launcher.Scopes (h).Service, Launcher.Scopes (h).Rights,
            Launcher.Scopes (h).Prefix (1 .. Launcher.Scopes (h).Length),
            SERVICE_FS, CuBit.Launch_Authority.Read_Right, Name);
      end loop;
      if not Readable then
         return Not_Admitted;
      end if;
      return (if Staged_Launches_Allowed or else Launcher.Signed_Staged_Without_Switch
              then Staged else Staged_Switch_Off);
   end admitLaunch;

   --  Staged_Switch_Operation: words (0) = 1 allows staged launches, 0
   --  stops them (running staged programs keep running). Only from the
   --  registered Desktop.
   procedure handleStagedSwitch (sender : Process_ID; msg : Message) is
   begin
      if sender = No_Process or else sender /= Registered_Driver (DRIVER_DESKTOP)
        or else msg.tag.length /= 1 or else msg.words (0) not in LAuth.Staged_Switch_Off | LAuth.Staged_Switch_On
      then
         sendReply (sender, REPLY_ERR, 0);
         return;
      end if;
      Staged_Launches_Allowed := msg.words (0) = LAuth.Staged_Switch_On;
      Warnings.Inform ("procmgr: staged app launches " &
                       (if Staged_Launches_Allowed then "allowed" else "stopped") &
                       " by the Desktop switch");
      sendReply (sender, REPLY_OK, 0);
   end handleStagedSwitch;

   --  procmgr's own identity (its own endpoint names it), found once.
   Own_Identity : Process_ID := No_Process;
   function ownIdentity return Process_ID is
   begin
      if Own_Identity = No_Process then
         declare
            D : constant HIPC.Description := HIPC.Describe (PH.Self_Grantable);
         begin
            if D.Current then
               Own_Identity := From_Word (D.Object);
            end if;
         end;
      end if;
      return Own_Identity;
   end ownIdentity;

   --  A process's name for the log: its manifest identity, "devmgr",
   --  "procmgr", or its identity number.
   function processName (Process : Process_ID) return String is
      Known : constant Records.Index := Records.Find (Process);
   begin
      if Process /= No_Process and then Process = Registered_Driver (DRIVER_DEVMGR) then
         return "devmgr";
      elsif Process /= No_Process and then Process = ownIdentity then
         return "procmgr";
      elsif Known /= 0 and then Records.Values (Known).Valid then
         return Records.Values (Known).Identity (1 .. Records.Values (Known).Identity_Length);
      end if;
      return "process";
   end processName;

   ---------------------------------------------------------------------------
   --  Launch handles (CAP-012, docs/authority-model.md 7.5 item 5): what a
   --  Launch-into-S launch gives its requester. A handle is procmgr's own
   --  endpoint badged with one issuance's tag (CuBit.Launch_Handles); the
   --  issuance names the child and the rights. procmgr is the child's
   --  kernel parent (its session supervisor S is a node here), so the
   --  handle is the requester's only way to it: observe it and its exit,
   --  stop or end it, and ask procmgr to mint Debug_Observe on it. The
   --  decisions are Handle_Admission's (proved); this acts on them.
   --
   --  Issuances live on the heap (CuAlloc), as many as are held, up to
   --  Issuance_Ceiling (a named ceiling: past it a launch still runs, its
   --  reply says Capacity and carries no handle). An issuance outlives its
   --  child (Child_Gone: Observe answers the exit outcome) until its holder
   --  revokes it or ends; a revoked one answers Revoked while its child
   --  runs, and goes when the child ends or the table needs the room.
   ---------------------------------------------------------------------------
   package LH renames CuBit.Launch_Handles;
   package HA renames Handle_Admission;
   package HD renames CuBit.Handles.Debug;
   use type LH.Outcome, LH.Operation, LH.Control_Request, LH.Debug_Path;
   use type HA.Issuance_State, HA.Route, HA.Target_Class;
   use type HIPC.Reply_Outcome, CuBit.Child_Exits.Termination_Kind;

   type Issuance is record
      --  An LH.Serial; 0: a free entry.
      Serial : Unsigned_64 := 0;
      --  The issuance it was narrowed from; 0: issued by a launch.
      Parent : Unsigned_64 := 0;
      Child  : Process_ID := No_Process;
      --  Who it was issued to (the requester, or who narrowed it).
      Holder : Process_ID := No_Process;
      Rights : LH.Rights := LH.No_Rights;
      State  : HA.Issuance_State := HA.Unknown;
      Ended  : CuBit.Child_Exits.Report;
   end record;
   type Issuance_Array is array (Positive range <>) of Issuance;
   type Issuance_Block is access Issuance_Array;
   procedure Free is new Ada.Unchecked_Deallocation (Issuance_Array, Issuance_Block);
   Issuances : Issuance_Block := null;
   Initial_Issuances : constant := 16;
   Issuance_Ceiling  : constant := 65_536;
   Next_Serial : Unsigned_64 := 1;

   function issuanceAt (Serial : Unsigned_64) return Natural is
   begin
      if Issuances /= null and then Serial /= 0 then
         for K in Issuances'Range loop
            if Issuances (K).Serial = Serial then
               return K;
            end if;
         end loop;
      end if;
      return 0;
   end issuanceAt;

   --  A free entry, growing the table (doubling, up to the ceiling) or
   --  dropping revoked issuances when it is full; 0 when none can be had.
   function freeIssuance return Natural is
      Grown : Issuance_Block;
   begin
      if Issuances = null then
         Issuances := new Issuance_Array (1 .. Initial_Issuances);
      end if;
      for K in Issuances'Range loop
         if Issuances (K).Serial = 0 then
            return K;
         end if;
      end loop;
      if Issuances'Length < Issuance_Ceiling then
         Grown := new Issuance_Array (1 .. Natural'Min (2 * Issuances'Length, Issuance_Ceiling));
         Grown (Issuances'Range) := Issuances.all;
         Free (Issuances);
         Issuances := Grown;
         return Issuances'Length / 2 + 1;
      end if;
      for K in Issuances'Range loop
         if Issuances (K).State = HA.Revoked then
            Issuances (K) := (others => <>);
         end if;
      end loop;
      for K in Issuances'Range loop
         if Issuances (K).Serial = 0 then
            return K;
         end if;
      end loop;
      return 0;
   end freeIssuance;

   --  A new issuance for Child; Serial 0 when the ceiling is reached or
   --  the serials are spent (never reused, never wrapped).
   procedure issue
     (Child, Holder : Process_ID; Rights : LH.Rights; Parent : Unsigned_64;
      State : HA.Issuance_State; Ended : CuBit.Child_Exits.Report; Serial : out Unsigned_64)
   is
      K : Natural;
   begin
      Serial := 0;
      if Next_Serial > LH.Serial'Last then
         return;
      end if;
      K := freeIssuance;
      if K = 0 then
         return;
      end if;
      Serial := Next_Serial;
      Next_Serial := Next_Serial + 1;
      Issuances (K) := (Serial => Serial, Parent => Parent, Child => Child, Holder => Holder,
                        Rights => Rights, State => State, Ended => Ended);
   end issue;

   procedure forgetIssuance (Serial : Unsigned_64) is
      K : constant Natural := issuanceAt (Serial);
   begin
      if K /= 0 then
         Issuances (K) := (others => <>);
      end if;
   end forgetIssuance;

   --  Serial descends from Ancestor (or is it) through Parent links.
   function descends (Serial, Ancestor : Unsigned_64) return Boolean is
      Current : Unsigned_64 := Serial;
      K : Natural;
   begin
      --  Parents are always older (smaller serials), so this ends.
      while Current /= 0 loop
         if Current = Ancestor then
            return True;
         end if;
         K := issuanceAt (Current);
         exit when K = 0 or else Issuances (K).Parent >= Current;
         Current := Issuances (K).Parent;
      end loop;
      return False;
   end descends;

   ---------------------------------------------------------------------------
   --  Debug sessions procmgr minted (DBG-001): the published state the
   --  Desktop reads to show "being debugged by" (Debug_Records_Operation),
   --  and what revoking a launch handle ends. procmgr keeps its own copy of
   --  each session to see whether it still lives (a detached or ended
   --  session answers Revoked) and revokes through the target's Control.
   ---------------------------------------------------------------------------
   type Debug_Record is record
      Live         : Boolean := False;
      Target       : Process_ID := No_Process;
      Holder       : Process_ID := No_Process;
      Kind         : Debug_ABI.Debug_Kind := Debug_ABI.Observe;
      Path         : LH.Debug_Path := LH.Session_Authority_Path;
      --  The launch handle it was minted through (0: the session's debug
      --  authority).
      Via          : Unsigned_64 := 0;
      Session_Word : Unsigned_64 := 0;
      Own          : HD.Session;
   end record;
   type Debug_Record_Array is array (Positive range <>) of Debug_Record;
   type Debug_Record_Block is access Debug_Record_Array;
   procedure Free is new Ada.Unchecked_Deallocation (Debug_Record_Array, Debug_Record_Block);
   Debug_Records : Debug_Record_Block := null;
   Initial_Debug_Records : constant := 8;
   Debug_Record_Ceiling  : constant := 4_096;

   procedure endDebugRecord (K : Positive; Revoke : Boolean) is
      R : Debug_Record renames Debug_Records (K);
      Known : constant Records.Index := Records.Find (R.Target);
      Ignore_Word : Unsigned_64;
      Ignore : Boolean;
   begin
      if Revoke and then Known /= 0 and then Records.Values (Known).Valid
        and then Valid (Records.Values (Known).Control)
      then
         Ignore_Word := HD.Revoke (Records.Values (Known).Control, R.Session_Word);
      end if;
      if HD.Valid (R.Own) then
         Ignore := HD.Close (R.Own);
      end if;
      R := (others => <>);
   end endDebugRecord;

   --  Forget sessions that ended by themselves (Detach, the viewer's end).
   procedure pruneDebugRecords is
   begin
      if Debug_Records = null then
         return;
      end if;
      for K in Debug_Records'Range loop
         if Debug_Records (K).Live
           and then not HD.Outcome_Is (HD.Call (Debug_Records (K).Own, Debug_ABI.Describe),
                                       Debug_ABI.Done)
         then
            Warnings.Inform ("procmgr: debug: session on pid" & Image (Debug_Records (K).Target) &
                             " for pid" & Image (Debug_Records (K).Holder) & " has ended");
            endDebugRecord (K, Revoke => False);
         end if;
      end loop;
   end pruneDebugRecords;

   procedure keepDebugRecord (Item : Debug_Record; Kept : out Boolean) is
      Grown : Debug_Record_Block;
   begin
      Kept := False;
      if Debug_Records = null then
         Debug_Records := new Debug_Record_Array (1 .. Initial_Debug_Records);
      end if;
      for Pass in 1 .. 2 loop
         for K in Debug_Records'Range loop
            if not Debug_Records (K).Live then
               Debug_Records (K) := Item;
               Kept := True;
               return;
            end if;
         end loop;
         exit when Debug_Records'Length >= Debug_Record_Ceiling;
         Grown := new Debug_Record_Array
           (1 .. Natural'Min (2 * Debug_Records'Length, Debug_Record_Ceiling));
         Grown (Debug_Records'Range) := Debug_Records.all;
         Free (Debug_Records);
         Debug_Records := Grown;
      end loop;
   end keepDebugRecord;

   --  The answer to a handle or session-debug request: words (0) the
   --  outcome, the rest as the operation says.
   function handleAnswer
     (What : LH.Outcome; W1, W2, W3 : Unsigned_64 := 0; Length : Unsigned_8 := 1) return Message
   is
      Answer : Message := NULL_MESSAGE;
   begin
      Answer.tag := (label => REPLY_OK, length => Length, protocol => 0, ipc => <>, reserved => 0);
      Answer.words := [LH.Outcome_Word (What), W1, W2, W3];
      return Answer;
   end handleAnswer;

   procedure answerHandle
     (sender : Process_ID; What : LH.Outcome; W1, W2, W3 : Unsigned_64 := 0;
      Length : Unsigned_8 := 1)
   is
      Ignore : Unsigned_64;
   begin
      Ignore := reply (sender, handleAnswer (What, W1, W2, W3, Length));
   end answerHandle;

   --  What the target is, for the debug envelope. The trusted path, the
   --  secrets store and devmgr by the roles only they may register (the
   --  same identities registrationAllowed admits); a program launched into
   --  the session by its record; anything else procmgr started is a
   --  system service.
   function targetClass (Target : Process_ID; Known : Records.Index) return HA.Target_Class is
      function Is_Identity (Name : String) return Boolean is
        (Known /= 0 and then Records.Values (Known).Valid
         and then Records.Values (Known).Identity (1 .. Records.Values (Known).Identity_Length) = Name);
   begin
      if Target = No_Process or else Target = ownIdentity then
         return HA.Process_Manager;
      elsif Target = Registered_Driver (DRIVER_DEVMGR) then
         return HA.Device_Manager;
      elsif Target = Registrants (CuBit.Secrets_Protocol.Service_Role)
        or else Is_Identity ("com.cubit.secrets")
        or else Target = Registrants (54)
        or else Is_Identity ("com.cubit.hwkey")
        or else Target = Registrants (CuBit.TPM_Protocol.Service_Role)
        or else Is_Identity ("com.cubit-os.tpm")
      then
         return HA.Secrets_Service;
      elsif Target = Registrants (DRIVER_DESKTOP) or else Is_Identity ("com.cubit.desktop") then
         return HA.Trusted_Path;
      elsif Known /= 0 and then Records.Values (Known).Valid
        and then Records.Values (Known).Session_Child
      then
         return HA.Session_Member;
      end if;
      return HA.System_Service;
   end targetClass;

   function debugKindName (Kind : Debug_ABI.Debug_Kind) return String is
     (case Kind is
        when Debug_ABI.Observe => "Debug_Observe", when Debug_ABI.Pause => "Debug_Pause",
        when Debug_ABI.Modify => "Debug_Modify", when Debug_ABI.Instrument => "Debug_Instrument");

   function debugPathName (Path : LH.Debug_Path) return String is
     (if Path = LH.Launch_Handle_Path then "through its launch handle"
      else "through the session's debug authority");

   --  Mint a debug session of the kind msg asks (Kind_Word) on Target for
   --  sender, if the session's debug envelope allows it, and hand it over
   --  in the reply (the request must accept a capability). Every mint and
   --  every refusal is logged (logstore, through Warnings).
   procedure mintDebug
     (sender : Process_ID; Target : Process_ID; Kind_Word : Unsigned_64;
      Path : LH.Debug_Path; Via : Unsigned_64)
   is
      Known : constant Records.Index := (if Target = No_Process then 0 else Records.Find (Target));
      Facts : HA.Debug_Facts;
      Decision : LH.Outcome;
   begin
      if not Debug_ABI.Is_Kind_Word (Kind_Word) then
         answerHandle (sender, LH.Malformed);
         return;
      end if;
      --  SEC-027.6 (H7): Enforce Trust Domain subtree + Shielded isolation
      --  before consulting the session debug envelope.
      declare
         Sender_Known : constant Records.Index :=
           (if sender = No_Process then 0 else Records.Find (sender));
         Caller_Dom   : constant DI.Domain_Identity :=
           (if Sender_Known /= 0 and then Records.Values (Sender_Known).Valid
            then Records.Values (Sender_Known).Domain
            else DI.No_Domain);
         Target_Dom   : constant DI.Domain_Identity :=
           (if Known /= 0 and then Records.Values (Known).Valid
            then Records.Values (Known).Domain
            else DI.No_Domain);
         T_Found      : Boolean := False;
         T_Rec        : DR.Domain_Record;
      begin
         if Target_Dom /= DI.No_Domain then
            DR.Lookup (Domains_State, Target_Dom, T_Found, T_Rec);
            if T_Found and then T_Rec.Spec.Shielded then
               Warnings.Warn ("procmgr: debug: refused on hardware-shielded domain target pid" &
                              Image (Target));
               answerHandle (sender, LH.Never_Debuggable);
               return;
            end if;
         end if;
         if Caller_Dom /= DI.System_Domain then
            if Caller_Dom = DI.No_Domain
              or else Target_Dom = DI.No_Domain
              or else not DR.Is_Within_Subtree (Domains_State, Caller_Dom, Target_Dom)
            then
               Warnings.Warn ("procmgr: debug: cross-domain debug refused for pid" &
                              Image (sender) & " targeting pid" & Image (Target));
               answerHandle (sender, LH.Right_Missing);
               return;
            end if;
         end if;
      end;
      Facts := (Path => Path, Class => targetClass (Target, Known),
                Held_Control => Known /= 0 and then Records.Values (Known).Valid
                                and then Records.Values (Known).Resumed
                                and then Valid (Records.Values (Known).Control),
                Kind => Debug_ABI.To_Kind (Kind_Word));
      Decision := HA.Debug_Decision (Facts, HA.User_Session_Debug, Debugging_Gate);
      if Decision /= LH.Done then
         Warnings.Warn ("procmgr: debug: " & debugKindName (Facts.Kind) & " on " &
                        processName (Target) & " pid" & Image (Target) & " refused for " &
                        processName (sender) & " pid" & Image (sender) & " " &
                        debugPathName (Path) & ": " &
                        (case Decision is
                           when LH.Approval_Needed =>
                             "production debugging needs owner approval (not built yet)",
                           when LH.Debugging_Disabled => "debugging is disabled for this image",
                           when others => LH.Outcome'Image (Decision)));
         answerHandle (sender, Decision);
         return;
      end if;
      pruneDebugRecords;
      declare
         Minted : constant HD.Mint_Result :=
           HD.Mint (Records.Values (Known).Control, Facts.Kind);
         Kept : Boolean;
         Ignore_Word : Unsigned_64;
         Ignore : Boolean;
         Result : HIPC.Reply_Result;
      begin
         if not Minted.Minted then
            Warnings.Warn ("procmgr: debug: the kernel refused " & debugKindName (Facts.Kind) &
                           " on " & processName (Target) & " pid" & Image (Target) &
                           " (outcome" & Unsigned_64'Image (Minted.Why_Word) & ")");
            answerHandle (sender, LH.Failed, Minted.Why_Word, Length => 2);
            return;
         end if;
         keepDebugRecord
           ((Live => True, Target => Target, Holder => sender, Kind => Facts.Kind, Path => Path,
             Via => Via, Session_Word => Minted.Session_Word, Own => Minted.Handle), Kept);
         if not Kept then
            Ignore_Word := HD.Revoke (Records.Values (Known).Control, Minted.Session_Word);
            Ignore := HD.Close (Minted.Handle);
            answerHandle (sender, LH.Capacity);
            return;
         end if;
         --  Read only, no Grant: the holder may not pass it on.
         Result := HIPC.Reply_With
           (sender, handleAnswer (LH.Done, To_Word (Target), Debug_ABI.Kind_Word (Facts.Kind),
                                  Length => 3),
            [HIPC.Copied (HD.Copy (Minted.Handle, Facts.Kind, (Read => True, others => False)))]);
         if Result.Outcome = HIPC.Transferred then
            Warnings.Inform ("procmgr: debug: " & debugKindName (Facts.Kind) & " on " &
                             processName (Target) & " pid" & Image (Target) & " minted for " &
                             processName (sender) & " pid" & Image (sender) & " " &
                             debugPathName (Path) & "; " & processName (Target) &
                             " is being debugged by " & processName (sender));
            return;
         end if;
         --  Not taken: end the session at once.
         for K in Debug_Records'Range loop
            if Debug_Records (K).Live and then Debug_Records (K).Session_Word = Minted.Session_Word
              and then Debug_Records (K).Target = Target
            then
               endDebugRecord (K, Revoke => True);
            end if;
         end loop;
         if Result.Outcome = HIPC.Refused then
            answerHandle (sender, LH.Not_Accepted);
         end if;
         Warnings.Warn ("procmgr: debug: " & processName (sender) & " pid" & Image (sender) &
                        " did not take the session on " & processName (Target));
      end;
   end mintDebug;

   --  Revoke an issuance and every issuance narrowed from it, and end the
   --  debug sessions minted through any of them.
   procedure revokeIssuance (Serial : Unsigned_64) is
   begin
      for K in Issuances'Range loop
         if Issuances (K).Serial /= 0 and then descends (Issuances (K).Serial, Serial) then
            if Debug_Records /= null then
               for D in Debug_Records'Range loop
                  if Debug_Records (D).Live and then Debug_Records (D).Via = Issuances (K).Serial then
                     endDebugRecord (D, Revoke => True);
                  end if;
               end loop;
            end if;
            Issuances (K).State := HA.Revoked;
         end if;
      end loop;
      --  An ended child's revoked issuances have nothing left to answer.
      for K in Issuances'Range loop
         if Issuances (K).State = HA.Revoked
           and then not processListed (Issuances (K).Child)
         then
            Issuances (K) := (others => <>);
         end if;
      end loop;
   end revokeIssuance;

   --  The child's state for Observe: (state, exit code).
   procedure observed (Item : Issuance; State, Code : out Unsigned_64) is
   begin
      if Item.State = HA.Child_Gone then
         State := LH.State_Word
           (if Item.Ended.Kind = CuBit.Child_Exits.Exited then LH.Exited else LH.Stopped);
         Code := Item.Ended.Code;
      else
         State := LH.State_Word (LH.Running);
         Code := 0;
      end if;
   end observed;

   --  A request through a launch handle (Handle_Admission.Route_Of said so).
   procedure handleHandleRequest (sender : Process_ID; msg : Message) is
      Serial : constant Unsigned_64 := LH.Serial_Of (msg.authorityTag);
      At_Index : constant Natural := issuanceAt (Serial);
      Op : constant LH.Operation := LH.To_Operation (msg.tag.label);
      Facts : constant HA.Facts :=
        (if At_Index = 0 then (State => HA.Unknown, Rights => LH.No_Rights)
         else (State => Issuances (At_Index).State, Rights => Issuances (At_Index).Rights));
      Decision : constant LH.Outcome := HA.Decide (Facts, Op, msg.tag.length);
   begin
      if Decision /= LH.Done then
         answerHandle (sender, Decision);
         return;
      end if;
      declare
         Item : constant Issuance := Issuances (At_Index);
         Known : constant Records.Index := Records.Find (Item.Child);
         Has_Control : constant Boolean :=
           Known /= 0 and then Records.Values (Known).Valid and then Valid (Records.Values (Known).Control);
      begin
         case Op is
            when LH.Observe_Op =>
               declare
                  State, Code : Unsigned_64;
               begin
                  observed (Item, State, Code);
                  answerHandle (sender, LH.Done, To_Word (Item.Child), State, Code, Length => 4);
               end;
            when LH.Control_Op =>
               if not LH.Is_Control_Word (msg.words (0)) then
                  answerHandle (sender, LH.Malformed);
               elsif not Has_Control then
                  answerHandle (sender, LH.Failed);
               elsif LH.To_Control (msg.words (0)) = LH.End_Now then
                  declare
                     Keep_Headless : Boolean := False;
                     use type ATab.Slot_State;
                  begin
                     if sender = Registered_Driver (DRIVER_DESKTOP) then
                        for S in ATab.Slot_Index loop
                           if On_Demand_Pool.Slots (S).State = ATab.Ready_Headless
                             and then On_Demand_Pool.Slots (S).Provider_PID = To_Word (Item.Child)
                             and then On_Demand_Pool.Slots (S).Num_Clients > 0
                           then
                              Keep_Headless := True;
                              exit;
                           end if;
                        end loop;
                     end if;
                     if Keep_Headless then
                        debugPrint ("procmgr: preserving demoted headless provider " &
                                    processName (Item.Child) & " pid" & Image (Item.Child) &
                                    " for active on-demand clients" & LF);
                        answerHandle (sender, LH.Done);
                     else
                        Warnings.Inform ("procmgr: ending " & processName (Item.Child) & " pid" &
                                         Image (Item.Child) & " for its launch handle's holder " &
                                         processName (sender) & " pid" & Image (sender));
                        answerHandle
                          (sender, (if killProcess (Item.Child, Records.Values (Known).Control) = 0
                                    then LH.Done else LH.Failed));
                     end if;
                  end;
               else
                  declare
                     Kind : constant CuBit.Control_Events.Control_Kind :=
                       (case LH.To_Control (msg.words (0)) is
                          when LH.Ask_Stop      => CuBit.Control_Events.Stop,
                          when LH.Ask_Interrupt => CuBit.Control_Events.Interrupt,
                          when others           => CuBit.Control_Events.Reload);
                     Answer : constant Unsigned_64 := HC.Send_Control
                       (Item.Child, CuBit.Control_Events.Control_Kind'Enum_Rep (Kind),
                        Records.Values (Known).Control);
                  begin
                     answerHandle (sender, (if Answer = 0 then LH.Done
                                            elsif Answer = HC.Busy_Word then LH.Busy
                                            else LH.Failed));
                  end;
               end if;
            when LH.Attach_Op =>
               --  Post-hoc outlet attach (7.5 item 7): the right and the
               --  request exist; connecting arrives with the outlet ledger.
               answerHandle (sender, LH.Not_Yet);
            when LH.Introduce_Op =>
               --  A late introduction from the holder's own holdings
               --  through the ledger: procmgr does not yet keep a running
               --  child's manifest entries to check the index against.
               answerHandle (sender, LH.Not_Yet);
            when LH.Debug_Op =>
               mintDebug (sender, Item.Child, msg.words (0), LH.Launch_Handle_Path, Serial);
            when LH.Narrow_Op =>
               if not LH.Valid_Rights_Word (msg.words (0)) then
                  answerHandle (sender, LH.Malformed);
                  return;
               end if;
               declare
                  Rights : constant LH.Rights :=
                    HA.Narrowed (Item.Rights, LH.Rights_Of (msg.words (0)));
                  New_Serial : Unsigned_64;
                  Result : HIPC.Reply_Result;
               begin
                  issue (Item.Child, sender, Rights, Serial, Item.State, Item.Ended, New_Serial);
                  if New_Serial = 0 then
                     answerHandle (sender, LH.Capacity);
                     return;
                  end if;
                  Result := HIPC.Reply_With
                    (sender, handleAnswer (LH.Done, LH.Word_Of (Rights), To_Word (Item.Child),
                                           Length => 3),
                     [HIPC.Copied (Badged (PH.Self_Grantable, Read_Write_Grant, LH.Tag_Of (New_Serial)))]);
                  if Result.Outcome /= HIPC.Transferred then
                     forgetIssuance (New_Serial);
                  end if;
                  if Result.Outcome = HIPC.Refused then
                     answerHandle (sender, LH.Not_Accepted);
                  end if;
               end;
            when LH.Revoke_Op =>
               revokeIssuance (Serial);
               answerHandle (sender, LH.Done);
         end case;
      end;
   end handleHandleRequest;

   --  Session_Debug_Operation through the session's debug badge: words (0)
   --  the target's identity, (1) a debug kind word.
   procedure handleSessionDebug (sender : Process_ID; msg : Message) is
   begin
      if msg.tag.length /= LH.Session_Debug_Words then
         answerHandle (sender, LH.Malformed);
         return;
      end if;
      mintDebug (sender, From_Word (msg.words (0)), msg.words (1), LH.Session_Authority_Path, 0);
   end handleSessionDebug;

   --  Debug_Records_Operation (a process observer): record words (0).
   procedure handleDebugRecords (sender : Process_ID; msg : Message) is
      Wanted : Unsigned_64;
      Seen : Unsigned_64 := 0;
   begin
      if not PO.Is_Observer (msg.authorityTag) then
         answerHandle (sender, LH.Right_Missing);
         return;
      elsif msg.tag.length /= LH.Debug_Records_Words then
         answerHandle (sender, LH.Malformed);
         return;
      end if;
      Wanted := msg.words (0);
      pruneDebugRecords;
      if Debug_Records /= null then
         for K in Debug_Records'Range loop
            if Debug_Records (K).Live then
               if Seen = Wanted then
                  declare
                     More : Boolean := False;
                  begin
                     for J in K + 1 .. Debug_Records'Last loop
                        More := More or else Debug_Records (J).Live;
                     end loop;
                     answerHandle
                       (sender, LH.Done, To_Word (Debug_Records (K).Target),
                        To_Word (Debug_Records (K).Holder),
                        LH.Record_Word (Debug_ABI.Kind_Word (Debug_Records (K).Kind),
                                        Debug_Records (K).Path, More),
                        Length => 4);
                     return;
                  end;
               end if;
               Seen := Seen + 1;
            end if;
         end loop;
      end if;
      --  Past the last record: no target.
      answerHandle (sender, LH.Done, 0, 0, 0, Length => 4);
   end handleDebugRecords;

   ---------------------------------------------------------------------------
   --  Exit notices (IPC revision 2, E4): a child launched into the session has
   --  procmgr as its kernel parent, so procmgr queues its exit report for the
   --  requester, rings any registered notification waker (nonblocking), and
   --  answers Take_Exit_Notice_Op Calls in FIFO order.
   ---------------------------------------------------------------------------
   type Pending_Notice;
   type Pending_Notice_Access is access Pending_Notice;
   type Pending_Notice is record
      Requester : Process_ID := No_Process;
      Report    : CuBit.Child_Exits.Report;
      Next      : Pending_Notice_Access;
   end record;
   procedure Free is new Ada.Unchecked_Deallocation (Pending_Notice, Pending_Notice_Access);
   Notices_First : Pending_Notice_Access := null;

   type Notice_Waker_Slot is record
      Used      : Boolean := False;
      Requester : Process_ID := No_Process;
      Waker     : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
   end record;
   Notice_Wakers : array (1 .. 64) of Notice_Waker_Slot;

   procedure wakeNoticeRequester (Requester : Process_ID) is
      package N renames CuBit.Handles.Notifications;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      for Slot of Notice_Wakers loop
         if Slot.Used and then Slot.Requester = Requester and then N.Valid (Slot.Waker) then
            Ignore := N.Wake (Slot.Waker);
            return;
         end if;
      end loop;
   end wakeNoticeRequester;

   procedure dropNoticeWaker (Requester : Process_ID) is
      package N renames CuBit.Handles.Notifications;
      Ignore : Boolean;
      pragma Unreferenced (Ignore);
   begin
      for Slot of Notice_Wakers loop
         if Slot.Used and then Slot.Requester = Requester then
            if N.Valid (Slot.Waker) then
               Ignore := N.Close (Slot.Waker);
            end if;
            Slot := (others => <>);
         end if;
      end loop;
   end dropNoticeWaker;

   procedure queueNotice (Requester : Process_ID; Report : CuBit.Child_Exits.Report) is
      Last : Pending_Notice_Access := Notices_First;
      Item : constant Pending_Notice_Access :=
        new Pending_Notice'(Requester => Requester, Report => Report, Next => null);
   begin
      if Last = null then
         Notices_First := Item;
      else
         while Last.Next /= null loop
            Last := Last.Next;
         end loop;
         Last.Next := Item;
      end if;
      wakeNoticeRequester (Requester);
   end queueNotice;

   procedure handleBindNoticeWake (From : Process_ID) is
      package N renames CuBit.Handles.Notifications;
      Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 1);
      Taken   : constant HIPC.Accepted_Waker := HIPC.Accept_Waker (HIPC.Carried_At (Offered, 1));
      Placed  : Boolean := False;
      Ignore  : Boolean;
      pragma Unreferenced (Ignore);
   begin
      if not Taken.OK then
         sendReply (From, REPLY_ERR, 0);
         return;
      end if;
      dropNoticeWaker (From);
      for Slot of Notice_Wakers loop
         if not Slot.Used then
            Slot := (Used => True, Requester => From, Waker => Taken.Value);
            Placed := True;
            exit;
         end if;
      end loop;
      if not Placed then
         Ignore := N.Close (Taken.Value);
         sendReply (From, REPLY_ERR, 0);
         return;
      end if;
      sendReply (From, REPLY_OK, 0);
      declare
         Scan : Pending_Notice_Access := Notices_First;
      begin
         while Scan /= null loop
            if Scan.Requester = From then
               wakeNoticeRequester (From);
               exit;
            end if;
            Scan := Scan.Next;
         end loop;
      end;
   end handleBindNoticeWake;

   procedure handleTakeExitNotice (From : Process_ID) is
      Item   : Pending_Notice_Access := Notices_First;
      Prior  : Pending_Notice_Access := null;
      Answer : Message := NULL_MESSAGE;
      Ignore : Unsigned_64;
   begin
      Answer.tag := (label => REPLY_OK, length => 4, protocol => 0, ipc => <>, reserved => 0);
      while Item /= null loop
         if Item.Requester = From then
            if Prior = null then
               Notices_First := Item.Next;
            else
               Prior.Next := Item.Next;
            end if;
            Answer.words :=
              [1,
               To_Word (Item.Report.Process),
               Unsigned_64 (CuBit.Child_Exits.Termination_Kind'Enum_Rep (Item.Report.Kind)),
               Item.Report.Code];
            Free (Item);
            Ignore := reply (From, Answer);
            return;
         end if;
         Prior := Item;
         Item := Item.Next;
      end loop;
      Ignore := reply (From, Answer);
   end handleTakeExitNotice;

   --  A process ended: its launch handles answer its exit from now on, its
   --  requester hears of it, and what it held or was told goes.
   procedure launchHandlesExited (Exited : Process_ID; Known : Records.Index;
                                  Report : CuBit.Child_Exits.Report) is
      Item, Prior, Next : Pending_Notice_Access;
   begin
      if Known /= 0 and then Records.Values (Known).Valid
        and then Records.Values (Known).Session_Child
        and then Records.Values (Known).Launcher /= No_Process
      then
         queueNotice (Records.Values (Known).Launcher, Report);
      end if;
      dropNoticeWaker (Exited);
      --  Notices for it as a requester have no one to go to.
      Item := Notices_First;
      Prior := null;
      while Item /= null loop
         Next := Item.Next;
         if Item.Requester = Exited then
            if Prior = null then
               Notices_First := Next;
            else
               Prior.Next := Next;
            end if;
            Free (Item);
         else
            Prior := Item;
         end if;
         Item := Next;
      end loop;
      if Issuances /= null then
         for K in Issuances'Range loop
            if Issuances (K).Serial /= 0 and then Issuances (K).Child = Exited then
               if Issuances (K).State = HA.Revoked
                 or else (Issuances (K).Holder /= No_Process
                          and then not processListed (Issuances (K).Holder))
               then
                  Issuances (K) := (others => <>);
               else
                  Issuances (K).State := HA.Child_Gone;
                  Issuances (K).Ended := Report;
               end if;
            elsif Issuances (K).Serial /= 0 and then Issuances (K).Holder = Exited
              and then Issuances (K).State /= HA.Live
            then
               Issuances (K) := (others => <>);
            end if;
         end loop;
      end if;
      if Debug_Records /= null then
         for K in Debug_Records'Range loop
            if Debug_Records (K).Live
              and then (Debug_Records (K).Target = Exited or else Debug_Records (K).Holder = Exited)
            then
               Warnings.Inform ("procmgr: debug: session on " & processName (Debug_Records (K).Target) &
                                " pid" & Image (Debug_Records (K).Target) & " ended with pid" &
                                Image (Exited));
               endDebugRecord (K, Revoke => False);
            end if;
         end loop;
      end if;
   end launchHandlesExited;

   --  Answer a launch into the session: the child's identity, the rights
   --  of its launch handle, and the handle itself when the request accepts
   --  a capability. words (0) = the child's identity, (1) = the handle's
   --  rights word, (2) = an LH outcome word for the handle (Done: carried;
   --  Not_Accepted: the request took none; Capacity: none could be issued).
   procedure answerLaunched (dest : Process_ID; Child : Process_ID; Badge : Session_Launch.Badge) is
      Rights : constant LH.Rights := HA.Issued (Badge);
      Known : constant Records.Index := Records.Find (Child);
      Serial : Unsigned_64;
      Answer : Message := NULL_MESSAGE;
      Result : HIPC.Reply_Result;
      Ignore : Boolean;
      Ignore_Sent : Unsigned_64;
   begin
      if Known /= 0 then
         Records.Values (Known).Session_Child := True;
      end if;
      issue (Child, dest, Rights, 0, HA.Live, (others => <>), Serial);
      Answer.tag := (label => REPLY_OK, length => 4, protocol => 0, ipc => <>,
                     reserved => 0);
      Answer.words := [To_Word (Child), LH.Word_Of (Rights),
                       LH.Outcome_Word (if Serial = 0 then LH.Capacity else LH.Done),
                       (if Known /= 0 then Records.Values (Known).Stream_Mask else 0)];
      if Serial = 0 then
         Warnings.Warn ("procmgr: launch handle for pid" & Image (Child) &
                        " not issued: the handle table is at its ceiling");
         if servingDeferred then
            Ignore := HIPC.Answer (Deferred_Answer, Answer);
            Deferred_Answer := H.No_Reply;
         else
            Ignore_Sent := reply (dest, Answer);
         end if;
         return;
      end if;
      if servingDeferred then
         Result := HIPC.Reply_Saved_With
           (Deferred_Answer, Answer,
            [HIPC.Copied (Badged (PH.Self_Grantable, Read_Write_Grant, LH.Tag_Of (Serial)))]);
      else
         Result := HIPC.Reply_With
           (dest, Answer, [HIPC.Copied (Badged (PH.Self_Grantable, Read_Write_Grant, LH.Tag_Of (Serial)))]);
      end if;
      if Result.Outcome = HIPC.Transferred then
         Deferred_Answer := H.No_Reply;
         return;
      end if;
      --  Nobody holds it.
      forgetIssuance (Serial);
      if Result.Outcome = HIPC.Refused then
         Answer.words (2) := LH.Outcome_Word (LH.Not_Accepted);
         if servingDeferred then
            Ignore := HIPC.Answer (Deferred_Answer, Answer);
         else
            Ignore_Sent := reply (dest, Answer);
         end if;
      end if;
      Deferred_Answer := H.No_Reply;
   end answerLaunched;


   ---------------------------------------------------------------------------
   --  handleLaunch
   --  OP_LAUNCH (CuBit.Launch_Arguments): spawn a program with launch
   --  arguments. The name and block are copied out of the requester's grant
   --  first, and the block is validated in procmgr's copy; arguments are
   --  data and never change what authority the child receives.
   ---------------------------------------------------------------------------
   procedure loadImageTrustList;
   procedure loadEnrolledBuilders;
   procedure loadTrustList is
   begin
      loadImageTrustList;
      loadEnrolledBuilders;
   end loadTrustList;

   --  COMP-001.3: If a headless on-demand instance of Program_Name is already
   --  active in Target_Dom (Ready_Headless), promote it to Ready_GUI and hand
   --  it a policy-checked desktop endpoint via OP_ATTACH_UI so the user gets
   --  the warm native window with zero duplicate process spawn.
   function Try_Promote_Headless_App
     (Program_Name : String;
      Target_Dom   : DI.Domain_Identity;
      Promoted_PID : out Process_ID) return Boolean
   is
      use type ATab.Slot_State, ID.Activation_Kind;
      Dom_Word   : constant IC.Domain_Word :=
        (if Target_Dom = DI.No_Domain then IC.Default_Domain else DI.To_Word (Target_Dom));
      Desktop_EP : constant CuBit.Handles.Endpoint := providerFor (DRIVER_DESKTOP);
   begin
      Promoted_PID := No_Process;
      if not Valid (Desktop_EP) or else Program_Name'Length = 0 then
         return False;
      end if;
      for S in ATab.Slot_Index loop
         if On_Demand_Pool.Slots (S).State = ATab.Ready_Headless
           and then On_Demand_Pool.Slots (S).Activation /= ID.Per_Caller
           and then On_Demand_Pool.Slots (S).Domain = Dom_Word
           and then On_Demand_Pool.Slots (S).Provider_PID /= ATab.No_Process
         then
            declare
               Comp_Idx : constant IC.Component_Index := On_Demand_Pool.Slots (S).Provider_Comp;
               PLen     : constant Natural := Provider_Programs (Comp_Idx).Length;
               --  SEC-029.7 C4(2): NEVER warm-promote a Login_Helper or
               --  Pure_Worker to Ready_GUI (never hand Desktop_EP to them!).
               Confined_Helper : Boolean := False;
            begin
               for OI in 1 .. On_Demand_Catalog.Items (Comp_Idx).Decls.Offer_Total loop
                  if ID."=" (On_Demand_Catalog.Items (Comp_Idx).Decls.Offers (OI).Purity,
                             ID.Login_Helper)
                    or else ID."=" (On_Demand_Catalog.Items (Comp_Idx).Decls.Offers (OI).Purity,
                                    ID.Pure_Worker)
                  then
                     Confined_Helper := True;
                     exit;
                  end if;
               end loop;
               if not Confined_Helper
                 and then PLen = Program_Name'Length
                 and then Provider_Programs (Comp_Idx).Text (1 .. PLen) = Program_Name
               then
                  declare
                     Contract  : constant ID.Interface_Name := On_Demand_Pool.Slots (S).Contract;
                     Prov_PID  : constant Process_ID :=
                       From_Word (On_Demand_Pool.Slots (S).Provider_PID);
                     Prov_EP   : constant CuBit.Handles.Endpoint := mailboxOf (Prov_PID);
                     Found     : Boolean := False;
                     Slot_Out  : Natural := 0;
                     Prov_W    : ATab.Process_Word := ATab.No_Process;
                     Broker_OK : Boolean := True;
                     Attach    : Message := NULL_MESSAGE;
                     Call_Res  : HIPC.Call_Result;
                  begin
                     if not Valid (Prov_EP) then
                        return False;
                     end if;
                     if Target_Dom /= DI.No_Domain
                       and then Target_Dom /= DI.System_Domain
                       and then H.Valid (PH.Domain_Authority)
                     then
                        Ensure_System_Broker_Endpoint
                          (Desktop_EP, "Attach_UI desktop for " & Program_Name, Broker_OK);
                        if not Broker_OK then
                           return False;
                        end if;
                     end if;
                     ATab.Promote_To_GUI
                       (On_Demand_Pool, Dom_Word, Contract, Found, Slot_Out, Prov_W);
                     if not Found then
                        return False;
                     end if;
                     Attach.tag := (label => IA.OP_ATTACH_UI, length => 1,
                                    protocol => 0, ipc => <>, reserved => 0);
                     Attach.words (0) := Unsigned_64 (Slot_Out);
                     Call_Res := HIPC.Call_With
                       (Prov_EP, Attach, Deadline_After (1_500),
                        [1 => HIPC.Copied (Copy (Desktop_EP, H.Read_Write))], Capacity => 0);
                     if Call_Res.Tag.label = REPLY_OK then
                        Act_Promotions := Act_Promotions + 1;
                        Promoted_PID := Prov_PID;
                        Warnings.Inform
                          ("procmgr: warm-promoted headless " & Program_Name &
                           " pid" & Image (Prov_PID) & " -> Ready_GUI (Attach_UI)");
                        return True;
                     else
                        declare
                           Dem_Found : Boolean := False;
                           Dem_Drain : Boolean := False;
                           Dem_Slot  : Natural := 0;
                        begin
                           ATab.Demote_From_GUI
                             (On_Demand_Pool, To_Word (Prov_PID), CuBit.Monotonic.Milliseconds,
                              Dem_Found, Dem_Drain, Dem_Slot);
                        end;
                        return False;
                     end if;
                  end;
               end if;
            end;
         end if;
      end loop;
      return False;
   end Try_Promote_Headless_App;

   procedure handleLaunch (sender : Process_ID; msg : Message) is
      package LA renames CuBit.Launch_Arguments;
      use type LA.Validation;
      use type MO.ABI.Outcome;
      Name_Bytes     : constant Unsigned_64 := msg.words (1);
      Argument_Bytes : constant Unsigned_64 := msg.words (2);
      Grant_Bytes    : constant Unsigned_64 :=
        CuBit.Launch_Grants.Request_Grant_Bytes (msg.words (3));
      Ring_Bytes     : constant Unsigned_64 :=
        CuBit.Launch_Grants.Request_Ring_Bytes (msg.words (3));
      --  The program's typed parameter value, after the ring table.
      Parameter_Bytes : constant Unsigned_64 :=
        CuBit.Launch_Grants.Request_Parameter_Bytes (msg.words (3));
      Given_Value : CCL.Configurations.Value_Text;
      Request_Mem : MO.Memory := MO.No_Memory;
      Mapped    : System.Address := System.Null_Address;
      Need_Bytes : constant Unsigned_64 :=
        Name_Bytes + Argument_Bytes + Grant_Bytes + Ring_Bytes + Parameter_Bytes;
      newPID    : Process_ID;
      Failure   : LA.Launch_Failure := LA.Spawn_Failed;
      Waits     : Awaited_Access;
      use type Session_Launch.Badge;

      procedure Release_Carried is
         Ignore : Boolean;
      begin
         if MO.Valid (Request_Mem) then
            Ignore := MO.Close (Request_Mem);
            Request_Mem := MO.No_Memory;
         end if;
         closePendingRingMems;
      end Release_Carried;

      procedure Fail (Reason : LA.Launch_Failure) is
      begin
         Release_Carried;
         answerRequest (sender, REPLY_ERR, LA.Launch_Failure'Enum_Rep (Reason));
      end Fail;
   begin
      if servingDeferred then
         Request_Mem := Deferred_Request_Mem;
         Deferred_Request_Mem := MO.No_Memory;
         pendingRingMems := Deferred_Ring_Mems;
         Deferred_Ring_Mems := [others => MO.No_Memory];
         pendingRingMemCount := Deferred_Ring_Count;
         Deferred_Ring_Count := 0;
      else
         declare
            Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (sender, 4);
            Ignore_Close : HIPC.Close_Result;
         begin
            if Offered.Count >= 1 then
               declare
                  Acc : constant HIPC.Accepted_Memory :=
                    HIPC.Accept_Memory (HIPC.Carried_At (Offered, 1));
               begin
                  if Acc.OK then
                     Request_Mem := Acc.Value;
                  else
                     Ignore_Close := HIPC.Close (HIPC.Carried_At (Offered, 1));
                  end if;
               end;
            end if;
            pendingRingMemCount := 0;
            for K in 2 .. Offered.Count loop
               declare
                  Acc : constant HIPC.Accepted_Memory :=
                    HIPC.Accept_Memory (HIPC.Carried_At (Offered, K));
               begin
                  if Acc.OK and then pendingRingMemCount < pendingRingMems'Last then
                     pendingRingMemCount := pendingRingMemCount + 1;
                     pendingRingMems (pendingRingMemCount) := Acc.Value;
                  else
                     Ignore_Close := HIPC.Close (HIPC.Carried_At (Offered, K));
                  end if;
               end;
            end loop;
            pragma Unreferenced (Ignore_Close);
         end;
      end if;

      if msg.tag.length /= LA.Launch_Request_Words
        or else not LA.Request_Valid (Name_Bytes, Argument_Bytes)
        or else not CuBit.Launch_Grants.Request_Reserved_Clear (msg.words (3))
        or else not CuBit.Launch_Grants.Grant_Bytes_Valid (Grant_Bytes)
        or else Ring_Bytes > CuBit.Outlet_Rings.Maximum_Bytes
        or else Parameter_Bytes > Unsigned_64 (pendingParameters.Data'Length)
      then
         Fail (LA.Malformed_Request);
         return;
      end if;
      if launchIndex (sender) = 0 then
         Fail (LA.Malformed_Request);
         return;
      end if;
      --  Launch-into-S (CAP-012, Session_Launch): only through a Launch
      --  badge on procmgr's endpoint. Holding procmgr's endpoint is not
      --  launch authority.
      if Session_Launch.Badge_Of (msg.authorityTag) = Session_Launch.No_Badge then
         Warnings.Warn ("procmgr: launch refused: the request came without a Launch badge");
         Fail (LA.Not_Granted);
         return;
      elsif Session_Launch.Needs_Device_Confirmation (Session_Launch.Badge_Of (msg.authorityTag)) then
         --  The typed hook for confirmation on the device: none needs it yet.
         Fail (LA.Not_Granted);
         return;
      end if;
      if not MO.Valid (Request_Mem)
        or else MO.Page_Count_Of (Request_Mem) * PAGE_SIZE < Need_Bytes
        or else MO.Map (Request_Mem, Writable => False, Address => Mapped) /= MO.ABI.Done
        or else Mapped = System.Null_Address
      then
         Fail (LA.Grant_Unavailable);
         return;
      end if;

      declare
         Name_Length : constant LA.Name_Length := LA.Name_Length (Name_Bytes);
         Arguments_Length : constant LA.Block_Length :=
           LA.Block_Length (Argument_Bytes);
         Source_Name : constant String (1 .. Name_Length)
           with Import, Address => Mapped;
         Name : constant String (1 .. Name_Length) := Source_Name;
         Ignore_Unmap : MO.ABI.Outcome;
      begin
         if Arguments_Length > 0 then
            declare
               Source_Block : constant LA.Block (1 .. Arguments_Length)
                 with Import,
                      Address => Mapped + Storage_Offset (Name_Length);
            begin
               launchBlock (1 .. Arguments_Length) := Source_Block;
            end;
         end if;
         pendingGrantBytes := 0;
         if Grant_Bytes > 0 then
            declare
               Source_Grants : constant CuBit.Launch_Grants.Bytes
                 (1 .. Natural (Grant_Bytes))
                 with Import,
                      Address => Mapped + Storage_Offset (Name_Length) +
                                 Storage_Offset (Arguments_Length);
            begin
               pendingGrants (1 .. Natural (Grant_Bytes)) := Source_Grants;
            end;
         end if;
         pendingRings := (others => <>);
         if Ring_Bytes > 0 then
            declare
               Source_Rings : constant CuBit.Outlet_Rings.Bytes (1 .. Natural (Ring_Bytes))
                 with Import,
                      Address => Mapped + Storage_Offset (Name_Length) +
                                 Storage_Offset (Arguments_Length) +
                                 Storage_Offset (Grant_Bytes);
               Copy : constant CuBit.Outlet_Rings.Bytes (1 .. Natural (Ring_Bytes)) := Source_Rings;
               Rings_Valid : Boolean;
            begin
               CuBit.Outlet_Rings.Decode (Copy, pendingRings, Rings_Valid);
               if not Rings_Valid then
                  Ignore_Unmap := MO.Unmap (Request_Mem);
                  debugPrint ("procmgr: port rings rejected" & LF);
                  Fail (LA.Arguments_Rejected);
                  return;
               end if;
            end;
         end if;
         if Parameter_Bytes > 0 then
            declare
               Source_Value : constant String (1 .. Natural (Parameter_Bytes))
                 with Import,
                      Address => Mapped + Storage_Offset (Name_Length) +
                                 Storage_Offset (Arguments_Length) +
                                 Storage_Offset (Grant_Bytes) + Storage_Offset (Ring_Bytes);
            begin
               --  Checked against the program's signature at spawn.
               Given_Value.Length := Natural (Parameter_Bytes);
               Given_Value.Data (1 .. Natural (Parameter_Bytes)) := Source_Value;
            end;
         end if;
         Ignore_Unmap := MO.Unmap (Request_Mem);
         pragma Unreferenced (Ignore_Unmap);
         if Grant_Bytes > 0 then
            if not CuBit.Launch_Grants.Valid
              (pendingGrants (1 .. Natural (Grant_Bytes)))
            then
               debugPrint ("procmgr: delegated places rejected" & LF);
               Fail (LA.Arguments_Rejected);
               return;
            end if;
            pendingGrantBytes := Natural (Grant_Bytes);
         end if;
         if Arguments_Length > 0
           and then LA.Validate (launchBlock (1 .. Arguments_Length)) /= LA.Valid
         then
            debugPrint ("procmgr: launch arguments rejected" & LF);
            Fail (LA.Arguments_Rejected);
            return;
         end if;

         --  Only programs the requester's manifest names, by exact name:
         --  no search path. Refused before anything is read or runs.
         declare
            Launcher : Launch_State renames Launches.Values (launchIndex (sender));
            Admission : constant Launch_Admission := admitLaunch (Launcher, Name);
         begin
            if Admission = Staged_Switch_Off then
               Warnings.Warn ("procmgr: " & CuBit.Failures.Explain
                 ("Starting the staged program " & Name,
                  CuBit.Failures.Failed
                    (CuBit.Failures.Not_Granted,
                     "the Desktop's Allow app replacement switch is off",
                     "turn on Allow app replacement in the Desktop's status panel")));
               Fail (LA.Not_Granted);
               return;
            elsif Admission = Staged then
               --  SIGN-001: enforce cryptographic signature verification on
               --  staged launches too, refreshing @system/trust/local-builders
               --  so newly enrolled local builder keys work with zero reboot.
               declare
                  use type CuBit.Service_Replacement.Signature_Verdict;
                  Staged_Size : Unsigned_64;
                  Verdict : CuBit.Service_Replacement.Signature_Verdict := CuBit.Service_Replacement.Unsigned;
                  Sig_Fail : LA.Launch_Failure := LA.Signature_Tampered;
                  Sig_Detail : String (1 .. 128) := [others => ' '];
                  Sig_Len : Natural := 0;
               begin
                  loadTrustList;
                  Staged_Size := readFileFromFS (Name, File_Request_Deadline_Ms);
                  if Staged_Size < 64 or else Staged_Size > Unsigned_64 (Natural'Last / 4) then
                     Warnings.Warn ("procmgr: staged program " & Name & " unreadable for SIGN-001 check");
                     Fail (LA.Executable_Not_Found);
                     return;
                  end if;
                  verifyProgramInBuffer (Staged_Size, Is_Service => False, Verdict => Verdict,
                                         Sig_Failure => Sig_Fail,
                                         Detail_Text => Sig_Detail, Detail_Len => Sig_Len);
                  if Verdict /= CuBit.Service_Replacement.Signed_Valid then
                     Warnings.Warn ("procmgr: staged program " & Name & " refused by SIGN-001: " &
                                    Sig_Detail (1 .. Sig_Len));
                     Fail (Sig_Fail);
                     return;
                  end if;
                  Warnings.Inform ("procmgr: staged program " & Name & " admitted by SIGN-001 (signer: " &
                                   Sig_Detail (1 .. Sig_Len) & ")");
               end;
            elsif Admission = Not_Admitted then
               debugPrint ("procmgr: " & CuBit.Failures.Explain
                 ("Starting " & Name,
                  CuBit.Failures.Failed
                    (CuBit.Failures.Not_Granted,
                     "the launcher's manifest does not name it",
                     "add (may-launch " & '"' & Name & '"' &
                     ") to the launcher's manifest")) & LF);
               Fail (LA.Not_Granted);
               return;
            end if;
         end;

         --  Optional explicit Target_Domain in words (0): legacy callers pass
         --  0 or 1; valid Domain_Identity words always carry Generation >= 1.
         declare
            Requested_Domain : constant DI.Domain_Identity :=
              (if msg.words (0) > 1 then DI.From_Word (msg.words (0)) else DI.No_Domain);
         begin
            if Requested_Domain /= DI.No_Domain
              and then not DR.Can_Launch_Into
                (Domains_State, msg.senderDomain, Requested_Domain, System_Startup => False)
            then
               Warnings.Warn ("procmgr: " & CuBit.Failures.Explain
                 ("Starting " & Name & " in requested Trust Domain",
                  CuBit.Failures.Failed
                    (CuBit.Failures.Not_Granted,
                     "a launcher may only target its own Trust Domain or a child sub-domain, " &
                     "and target must be active and unfrozen",
                     "launch from the Desktop Apps menu (Trusted Path) to cross Zones")));
               Fail (LA.Not_Granted);
               return;
            end if;
            pendingTargetDomain := Requested_Domain;
            pendingCallerDomain := msg.senderDomain;
         end;

         --  The child holds a subset of its launcher's authority: each
         --  request is checked against the user session's envelope, rights
         --  included (Session_Launch); what the requester introduces
         --  (delegated places, rings, its Launch badge) against what it
         --  holds (attenuateFor).
         pendingArgumentBytes := Arguments_Length;
         attenuateFor := sender;
         launchSession := True;
         withheldLength := 0;
         attenuationRefused := False;
         directoryRefused := False;
         pendingParameters := Given_Value;
         --  COMP-001.3: Check if a headless on-demand instance of Name is
         --  already warm in the target Trust Domain; if so, promote it to GUI
         --  via OP_ATTACH_UI instead of spawning a duplicate process.
         newPID := No_Process;
         if Arguments_Length = 0 and then Grant_Bytes = 0
           and then Ring_Bytes = 0 and then Parameter_Bytes = 0
         then
            declare
               Vetted : DR.Vetted_Launch_Target;
               Promo  : Process_ID := No_Process;
            begin
               DR.Resolve_Launch
                 (R                  => Domains_State,
                  Caller_Domain      => pendingCallerDomain,
                  Requested_Domain   => pendingTargetDomain,
                  Active_Seat_Domain => Active_Seat_Domain,
                  System_Startup     => False,
                  Result             => Vetted);
               if DR.Is_Allowed (Vetted)
                 and then Try_Promote_Headless_App (Name, DR.Target_Of (Vetted), Promo)
               then
                  newPID := Promo;
               end if;
            end;
         end if;
         if newPID = No_Process then
            newPID := spawnByName
              (Name, sender,
               approveRender => Session_Launch.Within
                 (Session_Launch.User_Session, Session_Launch.Render, 0),
               readyDeadlineMs => Unplanned_Ready_Deadline,
               mayWait => not servingDeferred, Waits => Waits, Failure => Failure);
         end if;
         pendingTargetDomain := DI.No_Domain;
         pendingCallerDomain := DI.No_Domain;
         pendingArgumentBytes := 0;
         pendingGrantBytes := 0;
         pendingRings := (others => <>);
         pendingParameters := (others => <>);
         attenuateFor := No_Process;
         launchSession := False;
         --  Waiting for a starting provider: served again from this
         --  request once it registers (resumeParked).
         if Waits /= null then
            if parkRequest (Launch_Request, sender, msg, Name, Waits,
                            Request_Mem, pendingRingMems, pendingRingMemCount)
            then
               return;
            end if;
            Failure := LA.Service_Unavailable;
         end if;
         Release_Carried;
      end;

      if newPID = No_Process and then directoryRefused then
         debugPrint ("procmgr: " & CuBit.Failures.Explain
           ("Starting a program",
            CuBit.Failures.Failed
              (CuBit.Failures.Not_Granted,
               "its working directory is outside what it may read",
               "start it in a directory its manifest grants, or grant " &
               "that directory")) & LF);
         directoryRefused := False;
         Fail (LA.Not_Granted);
      elsif newPID = No_Process and then attenuationRefused and then withheldLength = 0 then
         --  A delegated place the requester does not hold.
         debugPrint ("procmgr: " & CuBit.Failures.Explain
           ("Starting a program",
            CuBit.Failures.Failed
              (CuBit.Failures.Not_Granted,
               "its launcher delegates a place it does not hold",
               "delegate only places the launcher holds")) & LF);
         attenuationRefused := False;
         Fail (LA.Not_Granted);
      elsif newPID = No_Process and then attenuationRefused then
         --  A required request the session withholds, named (Request_Withheld).
         attenuationRefused := False;
         declare
            Words : LA.Label_Words;
         begin
            LA.Encode_Label (withheldLabel (1 .. withheldLength), Words);
            debugPrint ("procmgr: " & CuBit.Failures.Explain
              ("Starting a program",
               CuBit.Failures.Failed
                 (CuBit.Failures.Not_Granted,
                  "it requires """ & withheldLabel (1 .. withheldLength) &
                  """, which its session withholds",
                  "make the request optional, or start it where it is approved")) & LF);
            answerRequest (sender, REPLY_ERR, LA.Launch_Failure'Enum_Rep (LA.Request_Withheld),
                           Words, Length => 4);
         end;
      elsif newPID = No_Process then
         Fail (Failure);
      else
         --  The child's identity (KERN-003): its exit notice names it
         --  alike; and its launch handle (CuBit.Launch_Handles).
         answerLaunched (sender, newPID, Session_Launch.Badge_Of (msg.authorityTag));
      end if;
   end handleLaunch;

   ---------------------------------------------------------------------------
   --  handleLaunchTable
   --  OP_LAUNCH_TABLE (CuBit.Launch_Authority): the requester's own launch
   --  table, written into the CAP_MEMORY buffer it lends.
   ---------------------------------------------------------------------------
   procedure handleLaunchTable (sender : Process_ID; msg : Message) is
      Loan : MO.Memory := MO.No_Memory;
      Mapped    : System.Address;
      Mapped_Bytes : Unsigned_64;
      Ok : Boolean;
   begin
      if msg.tag.length /= LAuth.Table_Request_Words
        or else launchIndex (sender) = 0
      then
         sendReply (sender, REPLY_ERR, CuBit.Launch_Arguments.Launch_Failure'Enum_Rep
                      (CuBit.Launch_Arguments.Malformed_Request));
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (sender, 1, True, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         sendReply (sender, REPLY_ERR, CuBit.Launch_Arguments.Launch_Failure'Enum_Rep
                      (CuBit.Launch_Arguments.Grant_Unavailable));
         return;
      end if;
      declare
         Launcher : Launch_State renames Launches.Values (launchIndex (sender));
         Table_Len : constant Natural :=
           (if Launcher.Table = null then 0 else Launcher.Table'Length);
      begin
         if Table_Len > 0 and then Unsigned_64 (Table_Len) <= Mapped_Bytes then
            declare
               Target : LAuth.Table_Bytes (1 .. Table_Len)
                 with Import, Address => Mapped;
            begin
               Target := Launcher.Table.all;
            end;
         end if;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         sendReply (sender, REPLY_OK, Unsigned_64 (Table_Len));
      end;
   end handleLaunchTable;

   ---------------------------------------------------------------------------
   --  handleDelegatedPlaces
   --  OP_DELEGATED_PLACES (CuBit.Launch_Grants): the places the requester's
   --  launcher delegated to it, as a region written into the CAP_MEMORY it lends.
   ---------------------------------------------------------------------------
   procedure handleDelegatedPlaces (sender : Process_ID; msg : Message) is
      package LG renames CuBit.Launch_Grants;
      Loan : MO.Memory := MO.No_Memory;
      Mapped    : System.Address;
      Mapped_Bytes : Unsigned_64;
      Ok, Added : Boolean;
      Places : LG.Builder;
      Region : LG.Bytes (1 .. LG.Maximum_Bytes);
      Length : LG.Byte_Count;
   begin
      if msg.tag.length /= LG.Places_Request_Words
        or else launchIndex (sender) = 0
      then
         sendReply (sender, REPLY_ERR, CuBit.Launch_Arguments.Launch_Failure'Enum_Rep
                      (CuBit.Launch_Arguments.Malformed_Request));
         return;
      end if;
      LG.Start (Places);
      declare
         Held : Launch_State renames Launches.Values (launchIndex (sender));
      begin
         for h in 1 .. Held.Scope_Count loop
            if Held.Scopes (h).Delegated and then Held.Scopes (h).Service = SERVICE_FS then
               LG.Add (Places, Held.Scopes (h).Rights,
                       Held.Scopes (h).Prefix (1 .. Held.Scopes (h).Length), Added);
               --  Each was a valid delegation when it was recorded.
               pragma Assert (Added);
            end if;
         end loop;
      end;
      LG.Finish (Places, Region, Length);
      CuBit.Memory_Loans.Map_Offered
        (sender, LG.Maximum_Bytes, True, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         sendReply (sender, REPLY_ERR, CuBit.Launch_Arguments.Launch_Failure'Enum_Rep
                      (CuBit.Launch_Arguments.Grant_Unavailable));
         return;
      end if;
      declare
         Target : LG.Bytes (1 .. LG.Maximum_Bytes) with Import, Address => Mapped;
      begin
         Target (1 .. Length) := Region (1 .. Length);
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      sendReply (sender, REPLY_OK, Unsigned_64 (Length));
   end handleDelegatedPlaces;

   ---------------------------------------------------------------------------
   --  handleProgramDescription
   --  OP_PROGRAM_DESCRIPTION (CuBit.Program_Descriptions): a program's
   --  parameters, for a requester that may launch it. The descriptor is
   --  validated with Decode before it is written back after the name.
   ---------------------------------------------------------------------------
   procedure handleProgramDescription (sender : Process_ID; msg : Message) is
      package LA renames CuBit.Launch_Arguments;
      package PP renames CuBit.Program_Descriptions;
      Name_Bytes : constant Unsigned_64 := msg.words (1);
      Loan : MO.Memory := MO.No_Memory;
      Mapped    : System.Address;
      Mapped_Bytes : Unsigned_64;
      Ok : Boolean;
      elfSize   : Unsigned_64;
      Found_Length : PP.Descriptor_Length := 0;
      Found_At  : Unsigned_64 := 0;
      Valid     : Boolean := False;
      Rings     : Unsigned_64;

      procedure Fail (Reason : LA.Launch_Failure) is
      begin
         sendReply (sender, REPLY_ERR, LA.Launch_Failure'Enum_Rep (Reason));
      end Fail;
   begin
      if msg.tag.length /= PP.Description_Request_Words
        or else Name_Bytes not in 1 .. LA.Maximum_Name_Bytes
        or else launchIndex (sender) = 0
      then
         Fail (LA.Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (sender, Name_Bytes + PP.Maximum_Descriptor_Bytes, True, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         Fail (LA.Grant_Unavailable);
         return;
      end if;

      declare
         Name_Length : constant LA.Name_Length := LA.Name_Length (Name_Bytes);
         Source_Name : constant String (1 .. Name_Length)
           with Import, Address => Mapped;
         Name : constant String (1 .. Name_Length) := Source_Name;
         Launcher : Launch_State renames Launches.Values (launchIndex (sender));
         Reason : LA.Launch_Failure := LA.Malformed_Request;
         Answered : Boolean := False;
      begin
         --  Only programs the requester may launch: the same check as
         --  OP_LAUNCH, before anything is read.
         if admitLaunch (Launcher, Name) not in Named | Staged then
            Reason := LA.Not_Granted;
         else
            elfSize := readFileFromFS (Name, File_Request_Deadline_Ms);
            if elfSize < 64 then
               Reason := LA.Spawn_Failed;
            else
               findDescription (elfSize, Found_At, Found_Length, Valid, Rings);
               Answered := Found_Length = 0 or else Valid;
               if not Answered then
                  debugPrint ("procmgr: invalid program description" & LF);
                  Reason := LA.Arguments_Rejected;
               end if;
            end if;
         end if;

         if Answered and then Found_Length > 0 then
            declare
               Source : constant PP.Bytes (1 .. Found_Length)
                 with Import, Address => imageBuf + Storage_Offset (Found_At);
               Target : PP.Bytes (1 .. Found_Length)
                 with Import, Address => Mapped + Storage_Offset (Name_Length);
            begin
               Target := Source;
            end;
         end if;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         if Answered then
            sendReply (sender, REPLY_OK, Unsigned_64 (Found_Length));
         else
            Fail (Reason);
         end if;
      end;
   end handleProgramDescription;

   ---------------------------------------------------------------------------
   --  handleProgramSignatures
   --  OP_PROGRAM_SIGNATURES (CuBit.Result_Signatures): returns a program's
   --  .cubit.parameters and .cubit.result descriptors in one call, for a
   --  requester admitted to launch the program.
   ---------------------------------------------------------------------------
   procedure handleProgramSignatures (sender : Process_ID; msg : Message) is
      package LA renames CuBit.Launch_Arguments;
      package PS renames CuBit.Parameter_Signatures;
      package RS renames CuBit.Result_Signatures;
      use type PS.Validation;
      use type RS.Validation;
      Result_Magic : constant Unsigned_32 :=
        Unsigned_32 (RS.Magic_0) or Shift_Left (Unsigned_32 (RS.Magic_1), 8)
        or Shift_Left (Unsigned_32 (RS.Magic_2), 16)
        or Shift_Left (Unsigned_32 (RS.Magic_3), 24);
      Name_Bytes : constant Unsigned_64 := msg.words (1);
      Loan : MO.Memory := MO.No_Memory;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      Ok : Boolean;
      elfSize : Unsigned_64;
      Param_At : Unsigned_64 := 0;
      Param_Len : Natural := 0;
      Result_At : Unsigned_64 := 0;
      Result_Len : Natural := 0;

      procedure Fail (Reason : LA.Launch_Failure) is
      begin
         sendReply (sender, REPLY_ERR, LA.Launch_Failure'Enum_Rep (Reason));
      end Fail;
   begin
      if msg.tag.length /= RS.Signatures_Request_Words
        or else Name_Bytes not in 1 .. LA.Maximum_Name_Bytes
        or else launchIndex (sender) = 0
      then
         Fail (LA.Malformed_Request);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (sender,
         Name_Bytes + PS.Maximum_Descriptor_Bytes + RS.Maximum_Descriptor_Bytes,
         True, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         Fail (LA.Grant_Unavailable);
         return;
      end if;

      declare
         Name_Length : constant LA.Name_Length := LA.Name_Length (Name_Bytes);
         Source_Name : constant String (1 .. Name_Length)
           with Import, Address => Mapped;
         Name : constant String (1 .. Name_Length) := Source_Name;
         Launcher : Launch_State renames Launches.Values (launchIndex (sender));
         Reason : LA.Launch_Failure := LA.Malformed_Request;
         Answered : Boolean := False;
      begin
         if admitLaunch (Launcher, Name) not in Named | Staged then
            Reason := LA.Not_Granted;
         else
            elfSize := readFileFromFS (Name, File_Request_Deadline_Ms);
            if elfSize < 64 then
               Reason := LA.Spawn_Failed;
            else
               findParameters (elfSize, Param_At, Param_Len);
               findSection (elfSize, Result_Magic, RS.Maximum_Descriptor_Bytes, Result_At, Result_Len);
               Answered := True;
               if Param_Len > 0 then
                  if Param_Len > PS.Maximum_Descriptor_Bytes then
                     Answered := False;
                     Reason := LA.Parameter_Signature_Invalid;
                  else
                     declare
                        Src : constant PS.Bytes (1 .. Param_Len)
                          with Import, Address => imageBuf + Storage_Offset (Param_At);
                        Copy : constant PS.Bytes (1 .. Param_Len) := Src;
                     begin
                        if PS.Validate (Copy) /= PS.Valid then
                           Answered := False;
                           Reason := LA.Parameter_Signature_Invalid;
                        end if;
                     end;
                  end if;
               end if;
               if Answered and then Result_Len > 0 then
                  if Result_Len > RS.Maximum_Descriptor_Bytes then
                     Answered := False;
                     Reason := LA.Arguments_Rejected;
                  else
                     declare
                        Src : constant RS.Bytes (1 .. Result_Len)
                          with Import, Address => imageBuf + Storage_Offset (Result_At);
                        Copy : constant RS.Bytes (1 .. Result_Len) := Src;
                     begin
                        if RS.Validate (Copy) /= RS.Valid then
                           Answered := False;
                           Reason := LA.Arguments_Rejected;
                        end if;
                     end;
                  end if;
               end if;
            end if;
         end if;

         if Answered then
            if Param_Len > 0 then
               declare
                  Src : constant PS.Bytes (1 .. Param_Len)
                    with Import, Address => imageBuf + Storage_Offset (Param_At);
                  Dst : PS.Bytes (1 .. Param_Len)
                    with Import, Address => Mapped + Storage_Offset (Name_Length);
               begin
                  Dst := Src;
               end;
            end if;
            if Result_Len > 0 then
               declare
                  Src : constant RS.Bytes (1 .. Result_Len)
                    with Import, Address => imageBuf + Storage_Offset (Result_At);
                  Dst : RS.Bytes (1 .. Result_Len)
                    with Import, Address => Mapped + Storage_Offset (Name_Length + Param_Len);
               begin
                  Dst := Src;
               end;
            end if;
         end if;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         if Answered then
            declare
               replyMsg : Message := NULL_MESSAGE;
               ignore   : Unsigned_64;
            begin
               replyMsg.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
               replyMsg.words := [0 => Unsigned_64 (Param_Len), 1 => Unsigned_64 (Result_Len), others => 0];
               ignore := reply (sender, replyMsg);
               pragma Unreferenced (ignore);
            end;
         else
            Fail (Reason);
         end if;
      end;
   end handleProgramSignatures;

   ---------------------------------------------------------------------------
   --  Whether a startup entry may render on the GPU (HW-002): as its plan
   --  says, or, when the plan delegates it, (render setting "<key>"), as the
   --  GPU_Rendering setting says. Absent means enabled; one that does not
   --  decode refuses. Either way devmgr still admits the session only for a
   --  present, supported GPU (otherwise the program renders in software).
   ---------------------------------------------------------------------------
   function Render_Granted (Item : CCL.Configurations.Launch_Entry; Name : String) return Boolean is
      use CCL.Configurations;
      Key : String renames Item.Render_Setting.Data (1 .. Item.Render_Setting.Length);
      cfgMsg : Message := NULL_MESSAGE;
      Enabled, Decoded : Boolean;
   begin
      case Item.Render is
         when Render_Denied => return False;
         when Render_Declared => return True;
         when Render_By_Setting => null;
      end case;
      if not Config_Buf_Ready or else Key'Length > PAGE_SIZE then
         Warnings.Warn ("procmgr: stage render-grant fail " & Name & " setting=" & Key & " unreadable");
         return False;
      end if;
      declare
         Buffer : String (1 .. Key'Length) with Import, Address => Config_Buf.Base;
      begin
         Buffer := Key;
      end;
      declare
         cfgRep : Message := NULL_MESSAGE;
         Sent   : Boolean;
      begin
         cfgMsg.tag := (label => OP_CONFIG_GET, length => 4, protocol => 0, ipc => <>, reserved => 0);
         cfgMsg.words := [0, 0, Unsigned_64 (Key'Length), 0];
         CuBit.Memory_Loans.Call_Lending
           (PH.Config, Config_Buf, Writable => True,
            Request => cfgMsg, Reply => cfgRep, OK => Sent);
         if not Sent or else cfgRep.tag.label /= REPLY_OK or else cfgRep.tag.length /= 1 then
            Warnings.Inform ("procmgr: stage render-grant ok " & Name & " setting=" & Key &
                             " absent, default enabled");
            return GPU_Rendering_Settings.Default_Enabled;
         end if;
         cfgMsg := cfgRep;
      end;
      if cfgMsg.words (0) not in 1 .. PAGE_SIZE then
         Warnings.Warn ("procmgr: stage render-grant fail " & Name & " setting=" & Key & " empty");
         return False;
      end if;
      declare
         Value : String (1 .. Natural (cfgMsg.words (0))) with Import, Address => Config_Buf.Base;
      begin
         GPU_Rendering_Settings.Decode (Value, Enabled, Decoded);
      end;
      if not Decoded then
         Warnings.Warn ("procmgr: stage render-grant fail " & Name & " setting=" & Key &
                        " is not a GPU_Rendering");
         return False;
      end if;
      if Enabled then
         Warnings.Inform ("procmgr: stage render-grant ok " & Name & " setting=" & Key & " enabled");
      else
         Warnings.Inform ("procmgr: stage render-grant fail " & Name & " setting=" & Key &
                          " disabled; software rendering");
      end if;
      return Enabled;
   end Render_Granted;

   ---------------------------------------------------------------------------
   --  processInitCCL
   --  Read init.ccl from the filesystem, compile it, and start its entries
   --  in order (continuePlan). An entry waiting for a starting provider is
   --  parked and holds the later ones back, while the service loop runs.
   ---------------------------------------------------------------------------
   --  The compiled startup plan; it owns its strings before spawnByName
   --  overwrites elfBuf.
   Startup_Plan : CCL.Configurations.Compilation_Result;
   --  How many of its entries were started or refused; the plan is running
   --  until all were.
   Plan_Done : CCL.Configurations.Launch_Number := 0;
   Plan_Running : Boolean := False;
   --  Diagnostics never depend on what they diagnose (ABI-002): once the
   --  plan has started logstore, its later entries (each a read from
   --  storage) wait until logstore registered and was offered to devmgr
   --  and the holders waiting for it (introduceRegistered), or ended, or
   --  missed its ready deadline. A stalled disk then still has its
   --  drivers' lines reach the log.
   Plan_Awaits_Logstore : Boolean := False;
   --  Supervision (Plan_Restarts, BUG-001): each plan entry's current
   --  process, and its restart state when the entry says (restart on-failure).
   subtype Plan_Entry is Positive range 1 .. CCL.Configurations.MAX_LAUNCHES;
   Plan_PIDs : array (Plan_Entry) of Process_ID := [others => No_Process];
   Plan_Runs : array (Plan_Entry) of Plan_Restarts.Run;
   use type Plan_Restarts.Phase;

   --  Service switches (CuBit.Service_Replacement, Service_Switches): the
   --  program each plan entry runs when it is not its image's (a system
   --  generation's pin, switched to while running; empty: the image's),
   --  and the one switch in progress.
   Maximum_Program_Bytes : constant := CuBit.Service_Replacement.Maximum_Program_Bytes;
   type Program_Text is record
      Length     : Natural range 0 .. Maximum_Program_Bytes := 0;
      Data       : String (1 .. Maximum_Program_Bytes) := [others => ' '];
      Has_Digest : Boolean := False;
      Digest     : Storehouse.Digest := [others => 0];
   end record;
   Plan_Programs : array (Plan_Entry) of Program_Text;
   Switch : Service_Switches.Switch;
   --  Its plan entry (0: none), the program it switches to, the program
   --  the entry ran before (for a rollback), and the requester's saved reply.
   Switch_Entry : CCL.Configurations.Launch_Number := 0;
   --  HOTSWAP-001.4/5: Universal adopted SHA-384 stateful handoff capsule
   --  carried across Service_Switches old -> new replacement for stateful
   --  procmgr-supervised services (desktop.svc, secrets.svc, tls.svc).
   --  SECURITY: For secrets.svc, the capsule carries ONLY non-secret metadata
   --  (at-rest generation + grant policy bindings); procmgr NEVER sees any
   --  secret values, vault master keys, or wrapping keys.
   Switch_Handoff_Capsule   : CuBit.Handles.Memory_Objects.Memory := CuBit.Handles.Memory_Objects.No_Memory;
   Switch_Handoff_Cap_Bytes : Unsigned_64 := 0;
   Switch_Handoff_Role      : Service_Role := 0;

   procedure Release_Switch_Handoff_Capsule is
      package MO renames CuBit.Handles.Memory_Objects;
      Ignore_MO : Memory_Object_ABI.Outcome;
      Ignore_Cl : Boolean;
   begin
      if MO.Valid (Switch_Handoff_Capsule) then
         Ignore_MO := MO.Unadopt (Switch_Handoff_Capsule);
         Ignore_Cl := MO.Close (Switch_Handoff_Capsule);
         Switch_Handoff_Capsule := MO.No_Memory;
      end if;
      Switch_Handoff_Cap_Bytes := 0;
      Switch_Handoff_Role      := 0;
   end Release_Switch_Handoff_Capsule;
   Switch_Program, Switch_Previous : Program_Text;
   Switch_Reply : H.Reply := H.No_Reply;
   --  Late stops (graceful entries): a switch that ended Stop_Failed because
   --  the running instance did not end within the caller's stop grace left
   --  it running, as the generation it is. The Stop it was sent cannot be
   --  taken back (a control event is one-way and carries no deadline), so
   --  it may still stop later. Its entry is then the aborted switch's
   --  generation with nothing running: procmgr starts the entry's current
   --  program again at once (relaunchLateStop), so an aborted replacement
   --  always leaves the old generation running. The typed Ready / Delay /
   --  Refuse answer to Stop, which would let the service decline instead
   --  (and remove this case), is the follow-up (LIVE-001).
   Late_Stop : array (Plan_Entry) of Process_ID := [others => No_Process];

   function Text_Of (Item : Program_Text) return String is (Item.Data (1 .. Item.Length));

   --  Start plan entry Number; Waits: it waits, parked, instead. Program:
   --  the program to start for it (empty: the entry's current one, its
   --  switched program or else its image's).
   procedure launchPlanEntry
     (Number          : Positive;
      mayWait         : Boolean;
      Waits           : out Awaited_Access;
      Program         : String := "";
      Has_Expected    : Boolean := False;
      Expected_Digest : Storehouse.Digest := [others => 0])
   is
      use CCL.Configurations;
      Item : Launch_Entry renames Startup_Plan.Plan.Launches (Number);
      Image : String renames Item.Executable.Data (1 .. Item.Executable.Length);
      Name : constant String :=
        (if Program'Length > 0 then Program
         elsif Plan_Programs (Number).Length > 0 then Text_Of (Plan_Programs (Number))
         else Image);
      PID : Process_ID;
      Failure : CuBit.Launch_Arguments.Launch_Failure;
   begin
      --  These bounded milestones are also retained by the firmware
      --  boot panel until display.svc takes ownership.  They make a
      --  physical boot stall attributable to one launch boundary,
      --  without turning the panel into an unbounded serial log.
      debugPrint ("procmgr: init launch ");
      printDec (Unsigned_32 (Number));
      debugPrint ("/" & Unsigned_32'Image (Unsigned_32 (Startup_Plan.Plan.Launch_Count)) & ": " & Name & LF);
      pendingParameters := Item.Arguments;
      if Program'Length > 0 then
         hasPendingExpectedDigest := Has_Expected;
         pendingExpectedDigest    := Expected_Digest;
      elsif Plan_Programs (Number).Length > 0 and then Plan_Programs (Number).Has_Digest then
         hasPendingExpectedDigest := True;
         pendingExpectedDigest    := Plan_Programs (Number).Digest;
      else
         hasPendingExpectedDigest := False;
         pendingExpectedDigest    := [others => 0];
      end if;
      PID := spawnByName
        (Name, systemStartup => True, startupRole => Item.Role,
         approveRender => Render_Granted (Item, Name),
         approveFirmwareSnapshot => Item.Approve_Firmware_Snapshot,
         approveACPIHardware => Item.Approve_ACPI_Hardware,
         approvePCIConfig => Item.Approve_ACPI_PCI_Config,
         approveFirmwareData => Item.Approve_ACPI_Firmware_Data,
         approveDisplayCapture => Item.Approve_Display_Capture,
         approvePlatformPower => Item.Approve_Platform_Power,
         approveTrace => Item.Approve_Trace,
         approveTestConsole => Item.Approve_Test_Console,
         approveVMCreate => Item.Approve_VM_Create,
         approveNetwork =>
           (if Item.Approval = Approve_Declared then Declared_Network
            else No_Network),
         readyDeadlineMs => Item.Ready_Deadline_Ms,
         mayWait => mayWait, Waits => Waits,
         Failure => Failure);
      pendingParameters := (others => <>);
      hasPendingExpectedDigest := False;
      pendingExpectedDigest    := [others => 0];
      if Waits /= null then
         debugPrint ("procmgr: init launch waits: " & Name & LF);
      elsif PID = No_Process then
         debugPrint ("procmgr: init spawn failed: " & Name & ": " &
                     CuBit.Launch_Failure_Text.Explanation (Failure) & LF);
      else
         debugPrint ("procmgr: init launched: " & Name & LF);
         Plan_PIDs (Number) := PID;
         --  Its declared stop stage (PWR-003).
         declare
            Known : constant Records.Index := Records.Find (PID);
         begin
            if Known /= 0 and then Records.Values (Known).Valid then
               Records.Values (Known).Stage :=
                 (case Item.Stage is
                    when CCL.Configurations.Services_Stage   => CuBit.Child_Specs.Services,
                    when CCL.Configurations.Apps_Stage       => CuBit.Child_Specs.Apps,
                    when CCL.Configurations.Power_Tail_Stage => CuBit.Child_Specs.Power_Tail);
            end if;
         end;
         Plan_Restarts.Started (Plan_Runs (Number), CuBit.Monotonic.Milliseconds);
      end if;
   end launchPlanEntry;

   --  Start the plan's next entries until one waits or none is left.
   procedure continuePlan is
      Waits : Awaited_Access;
   begin
      while Plan_Running and then Plan_Done < Startup_Plan.Plan.Launch_Count loop
         launchPlanEntry (Plan_Done + 1, True, Waits);
         if Waits /= null then
            declare
               Item : CCL.Configurations.Launch_Entry renames
                 Startup_Plan.Plan.Launches (Plan_Done + 1);
            begin
               park (new Parked_Launch'
                       (Name_Length => Item.Executable.Length, Kind => Plan_Launch,
                        Name => Item.Executable.Data (1 .. Item.Executable.Length),
                        Entry_Number => Plan_Done + 1, Sender => No_Process,
                        Request => NULL_MESSAGE,
                        Request_Mem => MO.No_Memory,
                        Ring_Mems => [others => MO.No_Memory],
                        Ring_Count => 0,
                        Answer => H.No_Reply, Waits => Waits,
                        Next => null));
            end;
            return;
         end if;
         Plan_Done := Plan_Done + 1;
         if Plan_PIDs (Plan_Done) /= No_Process
           and then Registrants (DRIVER_LOGSTORE) = Plan_PIDs (Plan_Done)
           and then Introduce_When_Registered (DRIVER_LOGSTORE)
         then
            if Registered_Driver (DRIVER_LOGSTORE) /= No_Process then
               --  Registered already: introduce it now (procmgr's own
               --  registrar first, as in the service loop).
               Warnings.Pump;
               Sources.Pump;
               introduceRegistered;
            end if;
            if Introduce_When_Registered (DRIVER_LOGSTORE) then
               debugPrint ("procmgr: init waits for logstore's registration before reading more" & LF);
               Plan_Awaits_Logstore := True;
               return;
            end if;
         end if;
      end loop;
      if Plan_Running then
         Plan_Running := False;
         shrinkBuffer;
         CuBit.Boot_Milestones.Mark (CuBit.Boot_Milestone_Codes.Startup_Profile_Launched, PH.Registration);
      end if;
   end continuePlan;

   --  SYS-002: the startup profile is read within an explicit deadline.
   --  Absent (an install that never finished, or the wrong disk booted)
   --  or unreadable, startup stops with a named error on the boot panel
   --  (the "procmgr: bootstrap" line is its CURRENT STEP) and in the log;
   --  never a silent wait. The read is retried every Profile_Retry_Ms
   --  until Startup_Profile_Deadline_Ms (the filesystem may still be
   --  attaching the system volume). That window bounds the retries only:
   --  a read the storage is still serving gets Boot_Read_Deadline_Ms.
   Startup_Profile_Name : constant String := "init.ccl";
   Startup_Profile_Deadline_Ms : constant := 10_000;
   Profile_Retry_Ms : constant := 100;

   --  SIGN-001 runtime trust store (loaded before processInitCCL so init.ccl
   --  and all subsequent services/staged launches are verified against it).
   Trust_List_Name : constant String := "trust-list";
   Enrolled_Trust_Path : constant String := "@system/trust/local-builders";
   package SA renames CuBit.Signed_Admission;
   package SATL renames CuBit.Signed_Admission.Trust_Lists;
   type Trust_Store_Access is access SATL.Trust_Store;
   Trust_List : Trust_Store_Access := null;

   --  BOOT-001.11: True when booted under UEFI Secure Boot with a locked
   --  Authenticode-bound trust anchor (Sec_Secure_Boot_On | Sec_Anchor_Locked).
   function isEnforcingSecureBoot return Boolean is
      Flags : constant Unsigned_64 := CuBit.System_Facts.Kernel_Boot_Security_Flags;
      Mask  : constant Unsigned_64 := 16#11#;
   begin
      return (Flags and Mask) = Mask;
   end isEnforcingSecureBoot;

   procedure processInitCCL (Compiled : out Boolean) is
      use CCL.Configurations;
      Source_Size : Unsigned_64 := 0;
      Started_At : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Deadline : constant Unsigned_64 := Started_At + Startup_Profile_Deadline_Ms;
      Now : Unsigned_64 := Started_At;
      Timed_Out : Boolean := False;

      procedure Stop (Why : String; Deadline_Ms : Unsigned_64 := Startup_Profile_Deadline_Ms) is
         Line : constant String :=
           "procmgr: bootstrap STOPPED: startup profile " & Startup_Profile_Name & " on the system volume " &
           Why & " (deadline" & Unsigned_64'Image (Deadline_Ms) & " ms)";
      begin
         debugPrint (Line & LF);
         Warnings.Warn (Line);
         if Valid (PH.Test_Console_Object) then
            declare
               Ign : constant CuBit.Handles.Test_Consoles.Outcome :=
                 CuBit.Handles.Test_Consoles.Write (PH.Test_Console_Object, Line & LF);
               pragma Unreferenced (Ign);
            begin
               null;
            end;
         end if;
      end Stop;
   begin
      Compiled := False;
      CuBit.Boot_Milestones.Mark (CuBit.Boot_Milestone_Codes.Startup_Profile_Started, PH.Registration);
      debugPrint ("procmgr: reading init.ccl..." & LF);
      loop
         Source_Size := readFileFromFS
           (Startup_Profile_Name, Boot_Read_Deadline_Ms);
         Timed_Out := Last_Read_Timed_Out;
         exit when Source_Size > 0 or else Timed_Out;
         Now := CuBit.Monotonic.Milliseconds;
         exit when Now + Profile_Retry_Ms >= Deadline;
         declare
            Ignore : Unsigned_64;
         begin
            Ignore := CuBit.Waits.Sleep_For (Profile_Retry_Ms);
         end;
         Now := CuBit.Monotonic.Milliseconds;
      end loop;
      if Source_Size = 0 then
         if Timed_Out then
            Stop ("did not answer in time: the system volume's storage is not responding",
                  Boot_Read_Deadline_Ms);
         else
            Stop ("is missing: the install looks incomplete, or this is not a CuBit system disk");
         end if;
         return;
      elsif Source_Size > Unsigned_64 (SA.Max_File_Length) then
         Stop ("is larger than SIGN-001 maximum size");
         return;
      end if;

      --  BOOT-001.11: Authenticate init.ccl when signed with SIGN-001
      --  (Purpose => Generation_Record), and require a valid signature
      --  fail-closed whenever Secure Boot + locked anchor is enforced.
      declare
         use type SA.Envelopes.Parse_Status;
         File_Bytes : constant SA.Bytes (0 .. SA.File_Index (Source_Size) - 1)
           with Import, Address => imageBuf;
         Env         : constant SA.Envelopes.Envelope := SA.Envelopes.Parse (File_Bytes);
         Enforcing   : constant Boolean := isEnforcingSecureBoot;
         Compile_Len : Unsigned_64 := Source_Size;
      begin
         if Env.Status /= SA.Envelopes.Unsigned then
            if Trust_List = null or else Trust_List.Anchor_Count = 0 then
               Stop ("SECURITY REFUSAL: init.ccl is signed but SIGN-001 trust-list is empty");
               return;
            end if;
            declare
               Rev_Set : SA.Revocation_Set
                 (Keys         => Trust_List.Revoked_Key_Count,
                  Certificates => Trust_List.Revoked_Cert_Count,
                  Programs     => Trust_List.Revoked_Prog_Count);
            begin
               if Trust_List.Revoked_Key_Count > 0 then
                  Rev_Set.Revoked_Keys := Trust_List.Revoked_Keys (1 .. Trust_List.Revoked_Key_Count);
               end if;
               if Trust_List.Revoked_Cert_Count > 0 then
                  Rev_Set.Revoked_Certificates := Trust_List.Revoked_Certs (1 .. Trust_List.Revoked_Cert_Count);
               end if;
               if Trust_List.Revoked_Prog_Count > 0 then
                  Rev_Set.Revoked_Programs := Trust_List.Revoked_Progs (1 .. Trust_List.Revoked_Prog_Count);
               end if;
               declare
                  V : constant SA.Verification :=
                    SA.Decisions.Verify
                      (File        => File_Bytes,
                       Expected    => SA.Generation_Record,
                       Anchors     => Trust_List.Anchors (1 .. Trust_List.Anchor_Count),
                       Revoked_Set => Rev_Set);
                  Init_Id : SA.Identity_Text := (Length => 17, Data => [others => ' ']);
               begin
                  if not V.Verified then
                     Stop ("SECURITY REFUSAL: init.ccl signature failed (" &
                           SA.Refusal_Reason'Image (V.Reason) & " / " &
                           SA.Refusal_Detail'Image (V.Detail) & ")");
                     return;
                  end if;
                  Init_Id.Data (1 .. 17) := "com.cubit-os.init";
                  declare
                     A : constant SA.Admission :=
                       SA.Decisions.Admit
                         (V                   => V,
                          Anchors             => Trust_List.Anchors (1 .. Trust_List.Anchor_Count),
                          Prefixes            => Trust_List.Prefixes (1 .. Trust_List.Prefix_Count),
                          Identity            => Init_Id,
                          Requested           => SA.Hardware_Or_System_Authority,
                          Allow_Test_Builders => not Enforcing);
                  begin
                     if not A.Admitted then
                        Stop ("SECURITY REFUSAL: init.ccl signer refused (" &
                              SA.Refusal_Reason'Image (A.Reason) & " / " &
                              SA.Refusal_Detail'Image (A.Detail) & ")");
                        return;
                     end if;
                     Compile_Len := Unsigned_64 (V.Signer.Payload_Length);
                     declare
                        OK_Msg : constant String :=
                          "procmgr: init.ccl SIGN-001 verified OK (signer: " &
                          A.Signer.Name.Data (1 .. A.Signer.Name.Length) & ")";
                     begin
                        debugPrint (OK_Msg & LF);
                        Warnings.Inform (OK_Msg);
                        if Valid (PH.Test_Console_Object) then
                           declare
                              Ign : constant CuBit.Handles.Test_Consoles.Outcome :=
                                CuBit.Handles.Test_Consoles.Write (PH.Test_Console_Object, OK_Msg & LF);
                              pragma Unreferenced (Ign);
                           begin
                              null;
                           end;
                        end if;
                     end;
                  end;
               end;
            end;
         elsif Enforcing then
            Stop ("SECURITY REFUSAL: unsigned init.ccl refused under Secure Boot");
            return;
         else
            debugPrint ("procmgr: init.ccl unsigned (allowed: Secure Boot not enforced)" & LF);
         end if;

         if Compile_Len = 0 or else Compile_Len > CCL.Declarations.MAX_SOURCE then
            Stop ("is larger than" & Natural'Image (CCL.Declarations.MAX_SOURCE) & " bytes");
            return;
         end if;
         declare
            Source : String (1 .. Natural (Compile_Len))
              with Import, Address => imageBuf;
         begin
            Compile (Source, Startup_Plan);
         end;
      end;
      if not Startup_Plan.Success or else Startup_Plan.Plan.Kind /= Startup_Profile then
         debugPrint ("procmgr: init.ccl rejected at" & Startup_Plan.Position'Image &
                     ": " & Diagnostic_Name (Startup_Plan.Diagnostic) &
                     " (expected startup profile)" & LF);
         Stop ("does not check: " & Diagnostic_Name (Startup_Plan.Diagnostic));
         return;
      end if;
      debugPrint ("procmgr: init.ccl: ");
      printDec (Unsigned_32 (Startup_Plan.Plan.Launch_Count));
      debugPrint (" entries" & LF);
      --  The image's system policy, once, fixed for the boot.
      if Startup_Plan.Plan.Has_Policy then
         declare
            package SPC renames CCL.Setting_Codecs.System_Policy;
            Policy : SPC.System_Policy_Value;
            Decoded : Boolean;
         begin
            SPC.Decode (Startup_Plan.Plan.Policy.Data (1 .. Startup_Plan.Plan.Policy.Length), Policy, Decoded);
            if not Decoded then
               Stop ("its (policy ...) does not decode as a System_Policy");
               return;
            end if;
            Debugging_Gate :=
              (case Policy.debugging is
                 when SPC.Disabled    => Handle_Admission.Disabled,
                 when SPC.Production  => Handle_Admission.Production,
                 when SPC.Development => Handle_Admission.Development);
         end;
      end if;
      Warnings.Inform
        ("procmgr: system policy: debugging " &
         (case Debugging_Gate is
            when Handle_Admission.Disabled => "Disabled: debugging is disabled for this image",
            when Handle_Admission.Production =>
              "Production: production debugging needs owner approval (not built yet)",
            when Handle_Admission.Development =>
              "Development: Debug_Observe within the session's debug envelope") &
         (if Startup_Plan.Plan.Has_Policy then "" else " (no (policy ...): a development plan)"));
      Compiled := True;
   end processInitCCL;

   --  Run the plan from its first entry.
   procedure startPlan is
   begin
      Plan_Done := 0;
      Plan_Running := True;
      continuePlan;
   end startPlan;

   --  The instance a Stop_Failed switch left running has ended after all
   --  (it obeyed the Stop late, see Late_Stop): start the entry's current
   --  program again, the generation the aborted switch kept. Not a restart
   --  under the entry's (restart ..) policy: the switch was aborted, so the
   --  generation must still be running.
   procedure relaunchLateStop (Number : Positive; Failed : Boolean) is
      Item : CCL.Configurations.Launch_Entry renames Startup_Plan.Plan.Launches (Number);
      Name : String renames Item.Executable.Data (1 .. Item.Executable.Length);
      Waits : Awaited_Access;
      Ignore : Boolean;
   begin
      if Plan_Runs (Number).State = Plan_Restarts.Running then
         Plan_Restarts.Ended (Plan_Runs (Number), CuBit.Monotonic.Milliseconds, False, False, Ignore);
      end if;
      Warnings.Warn ("procmgr: " & Name & " ended after its stop grace (" &
                     (if Failed then "failing" else "cleanly") &
                     "; the switch was aborted): starting it again");
      --  Its providers are running already: never park it.
      launchPlanEntry (Number, False, Waits);
      if Waits /= null then
         Free (Waits);
      end if;
      if Plan_PIDs (Number) /= No_Process then
         Warnings.Inform ("procmgr: " & Name & " runs again pid" & Image (Plan_PIDs (Number)) &
                          " (its generation kept by the aborted switch)");
      else
         Warnings.Warn ("procmgr: " & Name & " did not start again after its late stop");
      end if;
   end relaunchLateStop;

   ---------------------------------------------------------------------------
   --  Supervision: a plan entry's process ended. Failed: a nonzero code, or
   --  killed or faulted. An entry with (restart on-failure) is started again
   --  when its delay ends (restartDue); procmgr never restarts anything else.
   ---------------------------------------------------------------------------
   procedure superviseExit (Exited : Process_ID; Failed : Boolean) is
      Scheduled : Boolean;
   begin
      for Number in 1 .. Startup_Plan.Plan.Launch_Count loop
         if Plan_PIDs (Number) = Exited and then Exited /= No_Process
           and then Service_Switches.Active (Switch) and then Switch_Entry = Number
         then
            --  The switch in progress decides what runs next.
            Plan_PIDs (Number) := No_Process;
            if Plan_Runs (Number).State = Plan_Restarts.Running then
               declare
                  Ignore : Boolean;
               begin
                  Plan_Restarts.Ended (Plan_Runs (Number), CuBit.Monotonic.Milliseconds, False, False, Ignore);
               end;
            end if;
         elsif Plan_PIDs (Number) = Exited and then Exited /= No_Process
           and then Late_Stop (Number) = Exited
         then
            Plan_PIDs (Number) := No_Process;
            Late_Stop (Number) := No_Process;
            if not Shutting_Down then
               relaunchLateStop (Number, Failed);
            end if;
         elsif Plan_PIDs (Number) = Exited and then Exited /= No_Process then
            Plan_PIDs (Number) := No_Process;
            declare
               use type CCL.Configurations.Restart_Policy;
               Item : CCL.Configurations.Launch_Entry renames Startup_Plan.Plan.Launches (Number);
               Name : String renames Item.Executable.Data (1 .. Item.Executable.Length);
               Run : Plan_Restarts.Run renames Plan_Runs (Number);
            begin
               if Run.State = Plan_Restarts.Running then
                  --  Nothing restarts while the system stops (PWR-003).
                  Plan_Restarts.Ended
                    (Run, CuBit.Monotonic.Milliseconds, Failed,
                     Item.Restart = CCL.Configurations.On_Failure and then not Shutting_Down, Scheduled);
                  if Scheduled then
                     Warnings.Warn ("procmgr: restarting " & Name & " in" &
                                    Unsigned_64'Image (Run.Delay_Ms) & " ms (restart" &
                                    Natural'Image (Run.Restarts + 1) & ")");
                  end if;
               end if;
            end;
         end if;
      end loop;
   end superviseExit;

   --  The earliest restart time, or 0 when none is waiting.
   function nextRestart return Unsigned_64 is
      Earliest : Unsigned_64 := 0;
   begin
      --  Nothing restarts while the system stops (PWR-003).
      if Shutting_Down then
         return 0;
      end if;
      for Run of Plan_Runs loop
         if Run.State = Plan_Restarts.Waiting and then
           (Earliest = 0 or else Run.Due_At < Earliest)
         then
            Earliest := Unsigned_64'Max (1, Run.Due_At);
         end if;
      end loop;
      return Earliest;
   end nextRestart;

   --  Start every entry whose restart delay ended. Not while the plan is
   --  still starting: its own order and waits come first.
   procedure restartDue is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Waits : Awaited_Access;
   begin
      if Plan_Running or else Shutting_Down then return; end if;
      for Number in 1 .. Startup_Plan.Plan.Launch_Count loop
         if Plan_Restarts.Due (Plan_Runs (Number), Now) then
            declare
               Item : CCL.Configurations.Launch_Entry renames Startup_Plan.Plan.Launches (Number);
               Name : String renames Item.Executable.Data (1 .. Item.Executable.Length);
               Restarts : constant Natural := Plan_Runs (Number).Restarts;
            begin
               --  Its providers are running already: never park a restart.
               launchPlanEntry (Number, False, Waits);
               if Plan_PIDs (Number) /= No_Process then
                  Plan_Runs (Number).Restarts := Natural'Min (Restarts, Natural'Last - 1) + 1;
                  Warnings.Inform ("procmgr: restarted " & Name & " pid" &
                                   Image (Plan_PIDs (Number)) & " (restart" &
                                   Natural'Image (Plan_Runs (Number).Restarts) & ")");
               else
                  Plan_Restarts.Refused (Plan_Runs (Number), Now);
                  Warnings.Warn ("procmgr: restart of " & Name & " refused; again in" &
                                 Unsigned_64'Image (Plan_Runs (Number).Delay_Ms) & " ms");
               end if;
            end;
         end if;
      end loop;
   end restartDue;

   ---------------------------------------------------------------------------
   --  Service switches (CuBit.Service_Replacement): a startup-plan service
   --  switched to another program while it runs, the first piece of system
   --  generations (a generation's pin changed). Admitted by
   --  CuBit.Service_Replacement.Authorize and Content_Admits; driven by
   --  Service_Switches (stop, start as the same entry, health window,
   --  rollback to the program the entry ran before). procmgr never waits
   --  for an instance: each step is one action, and the requester's reply
   --  is saved until the switch ends (within Answer_Bound_Ms).
   ---------------------------------------------------------------------------
   package SR renames CuBit.Service_Replacement;
   package SS renames Service_Switches;
   use type SR.Refusal;
   use type SR.Outcome;
   use type SS.Action;
   use type SS.Phase;

   --  The role Process provides (registers), if any: its Registrants entry.
   function providedRole (Process : Process_ID; Role : out Service_Role) return Boolean is
   begin
      Role := 0;
      for R in Service_Role loop
         if Registrants (R) = Process and then Process /= No_Process then
            Role := R;
            return True;
         end if;
      end loop;
      return False;
   end providedRole;

   --  The manifest fingerprint of the program procmgr reads by Name, into
   --  Into (heap, Maximum_Fingerprint_Bytes): Readable False when it could
   --  not be read or its sections do not decode.
   procedure fingerprintOf
     (Name : String; Into : in out Manifest_Fingerprints.Bytes;
      Length : out Manifest_Fingerprints.Fingerprint_Length; Readable : out Boolean)
   is
      use type Manifest_Fingerprints.Reading;
      Size : constant Unsigned_64 := readFileFromFS (Name, File_Request_Deadline_Ms);
      Result : Manifest_Fingerprints.Reading := Manifest_Fingerprints.Not_ELF64;
   begin
      Length := 0;
      Readable := False;
      if Size < 64 or else Size > Unsigned_64 (Natural'Last / 4) then
         Warnings.Warn ("procmgr: switch: " & Name & " could not be read");
         return;
      end if;
      declare
         Elf : Manifest_Fingerprints.Bytes (1 .. Natural (Size))
           with Import, Address => imageBuf;
      begin
         Manifest_Fingerprints.Fingerprint (Elf, Into, Length, Result);
      end;
      Readable := Result = Manifest_Fingerprints.Read;
      if not Readable then
         Warnings.Warn ("procmgr: switch: the manifest sections of " & Name &
                        " do not read (" & Manifest_Fingerprints.Reading'Image (Result) & ")");
      end if;
   end fingerprintOf;

   function Failure_Text (Why : SR.Health_Failure) return String is
     (case Why is
        when SR.Healthy => "healthy",
        when SR.Start_Refused => "the program did not start",
        when SR.Exited_Early => "the program ended inside its health window",
        when SR.Not_Registered => "the program did not register its service in time");

   function Outcome_Text (Item : SS.Switch) return String is
     (case Item.Result is
        when SR.Switched => "switched",
        when SR.Rolled_Back => "rolled back (" & Failure_Text (Item.Failure) & ")",
        when SR.Stop_Failed =>
          (if Item.Old_Unclean then "not switched: the running instance did not quiesce cleanly; " &
                                    "the program before was started again"
           else "not switched: the running instance did not end"),
        when SR.Rollback_Failed => "FAILED (" & Failure_Text (Item.Failure) &
                                   ") and the program before did not start again");

   --  Take the action First asks for, and every action that follows at once.
   procedure driveSwitch (First : SS.Action) is
      Next : SS.Action := First;
      Number : constant Positive := Positive'Max (1, Switch_Entry);
      Item : CCL.Configurations.Launch_Entry renames Startup_Plan.Plan.Launches (Number);
      Entry_Name : String renames Item.Executable.Data (1 .. Item.Executable.Length);
      Now : SS.Time;

      function Program_Or_Image (P : Program_Text) return String is
        (if P.Length = 0 then Entry_Name else Text_Of (P));

      procedure End_Process (Process : SS.Process_Word) is
         Known : constant Records.Index := Records.Find (From_Word (Process));
      begin
         if Known /= 0 and then Records.Values (Known).Valid then
            if killProcess (From_Word (Process), Records.Values (Known).Control) /= 0 then
               Warnings.Warn ("procmgr: switch: ending pid" & Image (From_Word (Process)) & " was refused");
            end if;
         end if;
      end End_Process;

      procedure Start (Target : Program_Text) is
         Waits : Awaited_Access;
         Role : Service_Role;
         pragma Warnings (Off, Role);   --  only whether it has one matters here
         Must : Boolean;
      begin
         launchPlanEntry
           (Number, False, Waits, Program_Or_Image (Target),
            Has_Expected => Target.Has_Digest, Expected_Digest => Target.Digest);
         if Waits /= null then
            Free (Waits);
         end if;
         Must := providedRole (Plan_PIDs (Number), Role);
         Now := Unsigned_64'Min (CuBit.Monotonic.Milliseconds, SS.Latest_Time);
         SS.Started (Switch, To_Word (Plan_PIDs (Number)), Must, Now, Next);
      end Start;
   begin
      if Switch_Entry = 0 then
         return;
      end if;
      while Next /= SS.Nothing loop
         case Next is
            when SS.Nothing => null;
            when SS.Ask_Stop =>
               --  HOTSWAP-001.4/5: Before stopping a stateful procmgr-supervised
               --  service (desktop.svc, secrets.svc, tls.svc), quiesce and export
               --  its FIPS 180-4 SHA-384 capsule so the successor seamlessly adopts
               --  live state (window tree, AES-256-GCM wrapped vault key, or TLS policy).
               declare
                  Old_PID    : constant Process_ID := From_Word (Switch.Old_Process);
                  Match_Role : Service_Role := 0;
                  Is_Stateful : Boolean := False;
               begin
                  if Old_PID /= No_Process then
                     if Registrants (DRIVER_DESKTOP) = Old_PID then
                        Match_Role := DRIVER_DESKTOP;
                        Is_Stateful := True;
                     elsif Registrants (CuBit.Secrets_Protocol.Service_Role) = Old_PID then
                        Match_Role := CuBit.Secrets_Protocol.Service_Role;
                        Is_Stateful := True;
                     elsif Registrants (CuBit.TLS_Protocol.Service_Role) = Old_PID then
                        Match_Role := CuBit.TLS_Protocol.Service_Role;
                        Is_Stateful := True;
                     end if;
                  end if;

                  if Is_Stateful then
                     declare
                        package SHA renames Service_Handoff_ABI;
                        package MO  renames CuBit.Handles.Memory_Objects;
                        use type Memory_Object_ABI.Outcome;
                        Svc_Ep     : constant H.Endpoint := mailboxOf (Old_PID);
                        No_Handles : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                        Exp_Req    : Message := NULL_MESSAGE;
                        Exp_Res    : HIPC.Call_Result;
                        Acc        : HIPC.Accepted_Memory;
                     begin
                        Release_Switch_Handoff_Capsule;
                        if H.Valid (Svc_Ep) then
                           Exp_Req.tag := (label => SHA.Op_Handoff_Export, length => 1,
                                           protocol => 0, ipc => <>, reserved => 0);
                           Exp_Req.words (0) := 1;
                           Exp_Res := HIPC.Call_With
                             (Svc_Ep, Exp_Req, CuBit.Monotonic.Milliseconds + 5_000, No_Handles, 1);
                           if Exp_Res.Answered and then Exp_Res.Tag.label = REPLY_OK
                             and then Exp_Res.Received.Count = 1
                           then
                              Acc := HIPC.Accept_Memory (HIPC.Carried_At (Exp_Res.Received, 1));
                              if Acc.OK then
                                 if MO.Adopt (Acc.Value) = Memory_Object_ABI.Done then
                                    Switch_Handoff_Capsule   := Acc.Value;
                                    Switch_Handoff_Cap_Bytes := Exp_Req.words (0);
                                    Switch_Handoff_Role      := Match_Role;
                                    Warnings.Inform
                                      ("procmgr: switch " & Entry_Name & ": exported SHA-384 handoff capsule (" &
                                       Unsigned_64'Image (Switch_Handoff_Cap_Bytes) & " B, items=" &
                                       Unsigned_64'Image (Exp_Req.words (1)) & ")");
                                    --  For secrets.svc, send Op_Handoff_Commit so old vault flushes
                                    --  encrypted-at-rest CBVT storage and zeroizes all RAM keys before exit.
                                    if Match_Role = CuBit.Secrets_Protocol.Service_Role then
                                       declare
                                          Com_Req : Message := NULL_MESSAGE;
                                          Com_Tag : MessageTag;
                                          pragma Unreferenced (Com_Tag);
                                       begin
                                          Com_Req.tag := (label => SHA.Op_Handoff_Commit, length => 0,
                                                          protocol => 0, ipc => <>, reserved => 0);
                                          Com_Tag := capCall (Svc_Ep, Com_Req, CuBit.Monotonic.Milliseconds + 2_000);
                                       end;
                                    end if;
                                 else
                                    declare
                                       Ignore_C : constant Boolean := MO.Close (Acc.Value);
                                       pragma Unreferenced (Ignore_C);
                                    begin
                                       null;
                                    end;
                                 end if;
                              end if;
                           end if;
                        end if;
                     end;
                  end if;
               end;
               declare
                  Answer : constant Unsigned_64 := HC.Send_Control
                    (From_Word (Switch.Old_Process),
                     CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
                     PH.Process_Root);
               begin
                  Warnings.Inform ("procmgr: switch " & Entry_Name & ": Stop sent to pid" &
                                   Image (From_Word (Switch.Old_Process)) &
                                   (if Answer = 0 then "" else " (not taken; ended at the grace deadline)"));
               end;
               Next := SS.Nothing;
            when SS.End_Old =>
               Warnings.Inform ("procmgr: switch " & Entry_Name & ": ending pid" &
                                Image (From_Word (Switch.Old_Process)));
               End_Process (Switch.Old_Process);
               Next := SS.Nothing;
            when SS.Ask_Stop_New =>
               declare
                  Answer : constant Unsigned_64 := HC.Send_Control
                    (From_Word (Switch.New_Process),
                     CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
                     PH.Process_Root);
               begin
                  Warnings.Warn ("procmgr: switch " & Entry_Name & ": " & Failure_Text (Switch.Failure) &
                                 "; Stop sent to pid" & Image (From_Word (Switch.New_Process)) &
                                 (if Answer = 0 then "" else " (not taken; ended at the grace deadline)"));
               end;
               Next := SS.Nothing;
            when SS.End_New =>
               Warnings.Warn ("procmgr: switch " & Entry_Name & ": ending pid" &
                              Image (From_Word (Switch.New_Process)) & ", which failed its health window");
               End_Process (Switch.New_Process);
               Next := SS.Nothing;
            when SS.Start_Program =>
               Warnings.Inform ("procmgr: switch " & Entry_Name & ": starting " &
                                Program_Or_Image (Switch_Program) & " as the entry; health window" &
                                Unsigned_64'Image (Switch.Health) & " ms");
               Start (Switch_Program);
            when SS.Start_Previous =>
               Warnings.Warn ("procmgr: switch " & Entry_Name & ": " & Failure_Text (Switch.Failure) &
                              "; starting the program before again: " & Program_Or_Image (Switch_Previous));
               Start (Switch_Previous);
            when SS.Answer =>
               declare
                  Reply : Message := NULL_MESSAGE;
                  Ignore : Boolean;
               begin
                  if Switch.Result = SR.Switched then
                     Plan_Programs (Number) := Switch_Program;
                  elsif Switch.Result = SR.Rolled_Back then
                     Plan_Programs (Number) := Switch_Previous;
                  end if;
                  --  Graceful stop (Grace > 0) and not ended in its grace: it
                  --  was sent Stop and still runs; if it ends later, it runs
                  --  again.
                  if Switch.Result = SR.Stop_Failed and then not Switch.Old_Unclean
                    and then Switch.Grace > 0 and then Plan_PIDs (Number) /= No_Process
                    and then To_Word (Plan_PIDs (Number)) = Switch.Old_Process
                  then
                     Late_Stop (Number) := Plan_PIDs (Number);
                  end if;
                  declare
                     Line : constant String :=
                       "procmgr: switch " & Entry_Name & " " & Outcome_Text (Switch) & "; it runs " &
                       (if Plan_PIDs (Number) = No_Process then "nothing"
                        else Program_Or_Image (Plan_Programs (Number)) & " pid" & Image (Plan_PIDs (Number)));
                  begin
                     if Switch.Result = SR.Switched then
                        Warnings.Inform (Line);
                     else
                        Warnings.Warn (Line);
                     end if;
                  end;
                  Reply.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
                  Reply.words (0) := SR.Outcome'Enum_Rep (Switch.Result);
                  Reply.words (1) := SR.Health_Failure'Enum_Rep (Switch.Failure);
                  Reply.words (2) := To_Word (Plan_PIDs (Number));
                  if H.Valid (Switch_Reply) then
                     Ignore := HIPC.Answer (Switch_Reply, Reply);
                  end if;
                  Switch_Reply := H.No_Reply;
                  Release_Switch_Handoff_Capsule;
                  SS.Answered (Switch);
                  Switch_Entry := 0;
               end;
               Next := SS.Nothing;
         end case;
      end loop;
   end driveSwitch;

   --  A process ended: the switch's instances move it on.
   procedure switchExited (Exited : Process_ID; Clean : Boolean) is
      Next : SS.Action;
   begin
      if SS.Active (Switch) and then Exited /= No_Process then
         SS.Exited (Switch, To_Word (Exited), Clean, Next);
         driveSwitch (Next);
      end if;
   end switchExited;

   --  Time passed: deadlines and the new instance's registration.
   procedure switchTick is
      Next : SS.Action;
      Role : Service_Role;
      Registered : Boolean := False;
   begin
      if SS.Active (Switch) and then Switch.State = SS.Checking then
         Registered := providedRole (From_Word (Switch.New_Process), Role)
           and then Registered_Driver (Role) = From_Word (Switch.New_Process);
         --  HOTSWAP-001.4/5: As soon as a stateful successor registers its role
         --  (desktop.svc, secrets.svc, tls.svc), offer the adopted SHA-384 capsule
         --  (and ephemeral KEK for secrets.svc) so it restores state seamlessly!
         if Registered and then Switch_Handoff_Role /= 0 and then Role = Switch_Handoff_Role
           and then CuBit.Handles.Memory_Objects.Valid (Switch_Handoff_Capsule)
         then
            declare
               package SHA renames Service_Handoff_ABI;
               package MO  renames CuBit.Handles.Memory_Objects;
               Svc_Ep  : constant H.Endpoint := mailboxOf (From_Word (Switch.New_Process));
               Adp_Req : Message := NULL_MESSAGE;
               Adp_Res : HIPC.Call_Result;
            begin
               if H.Valid (Svc_Ep) then
                  Adp_Req.tag := (label => SHA.Op_Handoff_Adopt, length => 1,
                                  protocol => 0, ipc => <>, reserved => 0);
                  Adp_Req.words (0) := Switch_Handoff_Cap_Bytes;
                  Adp_Res := HIPC.Call_With
                    (Svc_Ep, Adp_Req, CuBit.Monotonic.Milliseconds + 5_000,
                     [1 => HIPC.Copied (MO.Copy (Switch_Handoff_Capsule, H.Read_Only))], 0);
                  if Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK then
                     Warnings.Inform
                       ("procmgr: switch role" & Unsigned_64'Image (Role) &
                        ": successor adopted SHA-384 handoff capsule (w0=" &
                        Unsigned_64'Image (Adp_Req.words (0)) & ")");
                  else
                     Warnings.Warn
                       ("procmgr: switch role" & Unsigned_64'Image (Role) &
                        ": successor refused SHA-384 handoff capsule");
                  end if;
               end if;
               Release_Switch_Handoff_Capsule;
            end;
         end if;
         --  Deliver the new desktop.svc endpoint to devmgr (for input sources)
         --  and open Refresh_Desktop_Request only AFTER capsule adoption so
         --  reconnecting GUI apps always reclaim their preserved window slots.
         if Registered and then Role = DRIVER_DESKTOP
           and then Introduce_When_Registered (DRIVER_DESKTOP)
         then
            Introduce_When_Registered (DRIVER_DESKTOP) := False;
            introduceAll (DRIVER_DESKTOP, providerFor (DRIVER_DESKTOP));
         end if;
      end if;
      if SS.Active (Switch) then
         SS.Tick (Switch, Unsigned_64'Min (CuBit.Monotonic.Milliseconds, SS.Latest_Time), Registered, Next);
         driveSwitch (Next);
      end if;
   end switchTick;

   --  Who may switch a service: a launcher that stages programs (its
   --  launch table has the staging directory, as for staged app launches)
   --  and reads the program it names (a read scope covering it, as the
   --  storehouse's programs, @system/storehouse/executables/<sha256>, are
   --  for ccl-remote).
   Staging_Probe : constant String := "@system/work/generations/probe";

   ---------------------------------------------------------------------------
   --  SIGN-001 runtime trust list and signature admission
   ---------------------------------------------------------------------------
   --  SIGN-001 runtime trust-list loader and verifier (SNAP-001.2 / BOOT-001.11)
   ---------------------------------------------------------------------------
   procedure loadImageTrustList is
      use type SATL.Decode_Status;
      Size : Unsigned_64;
      Status : SATL.Decode_Status;
   begin
      if Trust_List = null then
         Trust_List := new SATL.Trust_Store;
      else
         Trust_List.all := (others => <>);
      end if;

      Size := readFileFromFS (Trust_List_Name, Boot_Read_Deadline_Ms);
      if Size = 0 or else Size > Unsigned_64 (SATL.Max_Trust_List_Bytes) then
         Warnings.Warn ("procmgr: SIGN-001 trust-list missing or oversized; failing closed (0 anchors)");
         debugPrint ("procmgr: SIGN-001 trust-list missing; 0 anchors" & LF);
         return;
      end if;

      declare
         Blob : constant SA.Bytes (0 .. SA.File_Index (Size) - 1)
           with Import, Address => imageBuf;
      begin
         SATL.Decode (Blob, Trust_List.all, Status);
      end;
      if Status /= SATL.Decoded then
         Trust_List.all := (others => <>);
         Warnings.Warn ("procmgr: SIGN-001 trust-list invalid (" &
                        SATL.Decode_Status'Image (Status) & "); failing closed");
         return;
      end if;

      Warnings.Inform ("procmgr: SIGN-001 trust-list loaded:" &
                       Natural'Image (Trust_List.Anchor_Count) & " anchor(s)," &
                       Natural'Image (Trust_List.Prefix_Count) & " prefix(es)");
   end loadImageTrustList;

   procedure loadEnrolledBuilders is
      use type SATL.Decode_Status;
      Size : Unsigned_64;
   begin
      if Trust_List = null then
         return;
      end if;
      --  Enrolled trust anchors on @system/trust are merged only after
      --  init.ccl has been verified strictly against the read-only image
      --  trust list, and use the exact same Trust_Store admission path as
      --  image anchors once their CA certificate profile is validated.
      Size := readFileFromFS (Enrolled_Trust_Path, Boot_Read_Deadline_Ms);
      if Size > 0 and then Size <= Unsigned_64 (SATL.Max_Trust_List_Bytes) then
         declare
            Extra : Trust_Store_Access := new SATL.Trust_Store;
            procedure Release_Extra is new Ada.Unchecked_Deallocation
              (SATL.Trust_Store, Trust_Store_Access);
            Extra_Blob : constant SA.Bytes (0 .. SA.File_Index (Size) - 1)
              with Import, Address => imageBuf;
            Extra_Status : SATL.Decode_Status;
            Added_Count : Natural := 0;
         begin
            SATL.Decode (Extra_Blob, Extra.all, Extra_Status);
            if Extra_Status = SATL.Decoded then
               for A in 1 .. Extra.Anchor_Count loop
                  declare
                     Item : SA.Anchor renames Extra.Anchors (A);
                     Added : Boolean := False;
                     Pfx : constant SA.Identity_Text :=
                       (if Item.Last_Prefix >= Item.First_Prefix
                          and then Item.First_Prefix <= Extra.Prefix_Count
                        then Extra.Prefixes (Item.First_Prefix)
                        else (Length => 0, Data => [others => ' ']));
                  begin
                     if Item.Length'Valid
                       and then Pfx.Length > 0
                       and then SA.Certificates.Profile_Holds
                         (Item.DER (0 .. Item.Length - 1), SA.Certificates.Anchor_Role)
                     then
                        SATL.Add_Anchor
                          (Trust_List.all, Item.Kind, Item.Ceiling,
                           Item.DER (0 .. Item.Length - 1), Pfx, Added);
                     end if;
                     if Added then
                        Added_Count := Added_Count + 1;
                     end if;
                  end;
               end loop;
               Warnings.Inform ("procmgr: SIGN-001 enrolled trust anchors merged:" &
                                Natural'Image (Added_Count) & " anchor(s)");
            else
               Warnings.Warn ("procmgr: ignoring invalid enrolled trust-list at " &
                              Enrolled_Trust_Path & " (" &
                              SATL.Decode_Status'Image (Extra_Status) & ")");
            end if;
            Release_Extra (Extra);
         end;
      end if;
   end loadEnrolledBuilders;


   function requestedAuthorityOf
     (View : Manifest_View; Is_Service : Boolean) return SA.Requested_Authority
   is
      use type ST.Capability_Kind;
   begin
      for I in 1 .. View.Declared.Count loop
         if View.Declared.Entries (I).Kind in
           ST.ACPI_Hardware | ST.Firmware_Snapshot | ST.Platform_Power
           | ST.VM_Create | ST.Trace | ST.Test_Console
         then
            return SA.Hardware_Or_System_Authority;
         end if;
      end loop;
      if Is_Service then
         return SA.Service_Authority;
      end if;
      for I in 1 .. View.Declared.Count loop
         if View.Declared.Entries (I).Kind = ST.Publication then
            return SA.Service_Authority;
         end if;
      end loop;
      return SA.Application_Authority;
   end requestedAuthorityOf;

   --  Verify the program bytes currently loaded in imageBuf (0 .. Bytes_Len - 1)
   --  against the image's SIGN-001 trust list, then check manifest identity
   --  scope and authority ceiling. Verifies cryptography BEFORE parsing ELF.
   function classifySignFailure (Reason : SA.Refusal_Reason) return CuBit.Launch_Arguments.Launch_Failure is
     (case Reason is
        when SA.Not_Signed            => CuBit.Launch_Arguments.Signature_Unsigned,
        when SA.Revoked               => CuBit.Launch_Arguments.Signature_Revoked,
        when SA.Untrusted_Builder     => CuBit.Launch_Arguments.Signature_Untrusted_Signer,
        when SA.Envelope_Malformed | SA.Digest_Mismatch | SA.Signature_Invalid
           | SA.Outside_Builder_Scope | SA.Below_Security_Floor
                                      => CuBit.Launch_Arguments.Signature_Tampered);

   procedure verifyProgramInBuffer
     (Bytes_Len   : Unsigned_64;
      Is_Service  : Boolean;
      Verdict     : out SR.Signature_Verdict;
      Sig_Failure : out CuBit.Launch_Arguments.Launch_Failure;
      Detail_Text : out String;
      Detail_Len  : out Natural)
   is
      use type SA.Refusal_Reason;

      procedure Set_Detail (S : String) is
         N : constant Natural := Natural'Min (S'Length, Detail_Text'Length);
      begin
         Detail_Text := [others => ' '];
         Detail_Text (Detail_Text'First .. Detail_Text'First + N - 1) :=
           S (S'First .. S'First + N - 1);
         Detail_Len := N;
      end Set_Detail;
   begin
      Verdict := SR.Signature_Invalid;
      Sig_Failure := CuBit.Launch_Arguments.Signature_Tampered;
      Detail_Text := [others => ' '];
      Detail_Len := 0;

      if Trust_List = null or else Trust_List.Anchor_Count = 0 then
         Sig_Failure := CuBit.Launch_Arguments.Signature_Untrusted_Signer;
         Set_Detail ("trust-list empty (no trusted anchors)");
         return;
      end if;
      if Bytes_Len = 0 or else Bytes_Len > Unsigned_64 (SA.Max_File_Length) then
         Set_Detail ("program size outside SIGN-001 bounds");
         return;
      end if;

      declare
         File_Bytes : constant SA.Bytes (0 .. SA.File_Index (Bytes_Len) - 1)
           with Import, Address => imageBuf;
         Rev_Set : SA.Revocation_Set
           (Keys         => Trust_List.Revoked_Key_Count,
            Certificates => Trust_List.Revoked_Cert_Count,
            Programs     => Trust_List.Revoked_Prog_Count);
      begin
         if Trust_List.Revoked_Key_Count > 0 then
            Rev_Set.Revoked_Keys := Trust_List.Revoked_Keys (1 .. Trust_List.Revoked_Key_Count);
         end if;
         if Trust_List.Revoked_Cert_Count > 0 then
            Rev_Set.Revoked_Certificates := Trust_List.Revoked_Certs (1 .. Trust_List.Revoked_Cert_Count);
         end if;
         if Trust_List.Revoked_Prog_Count > 0 then
            Rev_Set.Revoked_Programs := Trust_List.Revoked_Progs (1 .. Trust_List.Revoked_Prog_Count);
         end if;

         declare
            V : constant SA.Verification :=
              SA.Decisions.Verify
                (File        => File_Bytes,
                 Expected    => SA.Program,
                 Anchors     => Trust_List.Anchors (1 .. Trust_List.Anchor_Count),
                 Revoked_Set => Rev_Set);
         begin
            if not V.Verified then
               if V.Reason = SA.Not_Signed then
                  Verdict := SR.Unsigned;
               else
                  Verdict := SR.Signature_Invalid;
               end if;
               Sig_Failure := classifySignFailure (V.Reason);
               Set_Detail (SA.Refusal_Reason'Image (V.Reason) & " / " &
                           SA.Refusal_Detail'Image (V.Detail));
               return;
            end if;

            --  Cryptographic signature verified; now parse manifest identity &
            --  requested authority and enforce builder scope/ceiling.
            declare
               Pkg_Id    : String (1 .. 128) := [others => ' '];
               Pkg_Len   : Natural := 0;
               App_Name  : String (1 .. 64) := [others => ' '];
               App_Len   : Natural := 0;
               View      : Manifest_View;
               Reading   : Manifest_Reading;
               Id_Text   : SA.Identity_Text;
               Requested : SA.Requested_Authority;
            begin
               parseIdSection (Bytes_Len, Pkg_Id, Pkg_Len, App_Name, App_Len);
               readManifest (Bytes_Len, View, Reading);
               if Reading in Manifest_Malformed then
                  Verdict := SR.Signature_Invalid;
                  Sig_Failure :=
                    (case Reading is
                       when Startup_Table_Missing =>
                         CuBit.Launch_Arguments.Startup_Table_Missing,
                       when Startup_Table_Invalid | Requests_Disagree =>
                         CuBit.Launch_Arguments.Startup_Table_Invalid,
                       when others =>
                         CuBit.Launch_Arguments.Manifest_Refused);
                  Set_Detail (Manifest_Reading'Image (Reading));
                  return;
               end if;
               if Pkg_Len = 0 or else Pkg_Len > SA.Max_Identity_Length then
                  Verdict := SR.Signature_Invalid;
                  Set_Detail ("manifest identity missing/invalid after signature verify");
                  return;
               end if;
               Id_Text.Length := Pkg_Len;
               Id_Text.Data (1 .. Pkg_Len) := Pkg_Id (1 .. Pkg_Len);
               Requested := requestedAuthorityOf (View, Is_Service);

               declare
                  A : constant SA.Admission :=
                    SA.Decisions.Admit
                      (V                   => V,
                       Anchors             => Trust_List.Anchors (1 .. Trust_List.Anchor_Count),
                       Prefixes            => Trust_List.Prefixes (1 .. Trust_List.Prefix_Count),
                       Identity            => Id_Text,
                       Requested           => Requested,
                       Allow_Test_Builders =>
                         (not isEnforcingSecureBoot)
                         and then Handle_Admission."=" (Debugging_Gate, Handle_Admission.Development));
               begin
                  if not A.Admitted then
                     Verdict := SR.Signature_Invalid;
                     Sig_Failure := classifySignFailure (A.Reason);
                     Set_Detail (SA.Refusal_Reason'Image (A.Reason) & " / " &
                                 SA.Refusal_Detail'Image (A.Detail));
                     return;
                  end if;
                  Verdict := SR.Signed_Valid;
                  Set_Detail (A.Signer.Name.Data (1 .. A.Signer.Name.Length));
               end;
            end;
         end;
      end;
   end verifyProgramInBuffer;

   function launcherReads (Launcher : Launch_State; Name : String) return Boolean is
   begin
      for h in 1 .. Launcher.Scope_Count loop
         if LAuth.Scope_Covered
              (Launcher.Scopes (h).Service, Launcher.Scopes (h).Rights,
               Launcher.Scopes (h).Prefix (1 .. Launcher.Scopes (h).Length),
               SERVICE_FS, CuBit.Launch_Authority.Read_Right, Name)
         then
            return True;
         end if;
      end loop;
      return False;
   end launcherReads;

   --  SR.Switch_Operation: switch a plan entry to a program (or back to its
   --  image's). Refused at once, typed; admitted, the reply is saved and
   --  given when the switch ends.
   --  SR.Boot_Stage_Operation (Stage): the same admission, without
   --  Entry_Replaceable or In_Progress, for the next boot; nothing is
   --  stopped or started.
   ---------------------------------------------------------------------------
   --  HOTSWAP-001.3: Stateful filesystem.svc Handoff Live Verification
   ---------------------------------------------------------------------------
   --  System-domain-only: exercises live Op_Handoff_Export -> Memory_Object
   --  Adopt + FIPS 180-4 SHA-384 verification + SPARK FS_Handoff_ABI schema
   --  decode + Op_Handoff_Export_Endpoints transfer -> Op_Handoff_Resume
   --  atomic rollback on the live running filesystem.svc.
   procedure handleVerifyFSHandoff (sender : Process_ID; msg : Message) is
      package SHA renames Service_Handoff_ABI;
      package FHA renames FS_Handoff_ABI;
      package MO  renames CuBit.Handles.Memory_Objects;
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome;

      No_Handles   : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
      Exp_Req      : Message := NULL_MESSAGE;
      Exp_Res      : HIPC.Call_Result;
      Acc_Cap      : HIPC.Accepted_Memory;
      Cap          : MO.Memory := MO.No_Memory;
      Map_Addr     : System.Address := System.Null_Address;
      MO_St        : Memory_Object_ABI.Outcome;
      Ignore_MO    : Memory_Object_ABI.Outcome;
      Ignore_Close : Boolean;
      Total_Bytes  : Natural := 0;
      Vol_Count    : Unsigned_64 := 0;
      Hdl_Count    : Unsigned_64 := 0;
      Ep_Exported  : Unsigned_64 := 0;
      Verified     : Boolean := False;
      Resumed_OK   : Boolean := False;

      procedure Send_Res (OK : Boolean) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then REPLY_OK else REPLY_ERR),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := Vol_Count;
         Ans.words (1) := Hdl_Count;
         Ans.words (2) := Ep_Exported;
         Ignore := reply (sender, Ans);
      end Send_Res;
   begin
      if sender = No_Process
        or else msg.senderDomain /= Domain_Identities.System_Domain
        or else not H.Valid (PH.Filesystem)
      then
         Send_Res (False);
         return;
      end if;

      --  1. Ask live filesystem.svc to quiesce, flush, and export SHA-384 capsule.
      Exp_Req.tag := (label => SHA.Op_Handoff_Export, length => 1,
                      protocol => 0, ipc => <>, reserved => 0);
      Exp_Req.words (0) := (if msg.words (0) = 0 then 1 else msg.words (0));
      Exp_Res := HIPC.Call_With
        (Target => PH.Filesystem, Msg => Exp_Req,
         Deadline => CuBit.Monotonic.Milliseconds + 10_000,
         Handles => No_Handles, Capacity => 1);
      if not Exp_Res.Answered
        or else Exp_Res.Tag.label /= REPLY_OK
        or else Exp_Res.Received.Count /= 1
        or else Exp_Req.words (0) < SHA.Header_Bytes
        or else Exp_Req.words (0) > SHA.Max_Capsule_Bytes
      then
         Warnings.Warn ("procmgr: FS handoff export failed or refused");
         Send_Res (False);
         return;
      end if;
      Total_Bytes := Natural (Exp_Req.words (0));

      Acc_Cap := HIPC.Accept_Memory (HIPC.Carried_At (Exp_Res.Received, 1));
      if Acc_Cap.OK then
         Cap := Acc_Cap.Value;
         MO_St := MO.Adopt (Cap);
         if MO_St = Memory_Object_ABI.Done then
            MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
         end if;
         if MO_St = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
            declare
               Buf  : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr  : SHA.Capsule_Header;
               Dir  : SHA.Section_Directory;
               St   : SHA.Decode_Status;
               Calc : SHA.Digest_Bytes;
               type Byte_Seq_Ptr is access SPARKNaCl.Byte_Seq;
               procedure Free_Seq is new Ada.Unchecked_Deallocation
                 (SPARKNaCl.Byte_Seq, Byte_Seq_Ptr);
               Copy : Byte_Seq_Ptr := new SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig  : SPARKTLSCrypto.Hashing.SHA384.Digest;
            begin
               SHA.Decode_Header (Buf, Hdr, St);
               if St = SHA.Status_OK
                 and then Hdr.Service_Kind = SHA.Service_Filesystem
                 and then Hdr.Total_Bytes = Unsigned_64 (Total_Bytes)
               then
                  for I in 0 .. Total_Bytes - 1 loop
                     if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                        Copy (SPARKNaCl.N32 (I)) := 0;
                     else
                        Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                     end if;
                  end loop;
                  SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy.all);
                  for I in SHA.Digest_Index loop
                     Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                  end loop;
                  if SHA.Digests_Equal (Calc, Hdr.Digest) then
                     SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, St);
                     if St = SHA.Status_OK then
                        Verified := True;
                        for S in 0 .. Natural (Hdr.Section_Count) - 1 loop
                           if Dir (S).Kind = FHA.Sec_FS_Volumes
                             and then Dir (S).Length >= FHA.Volume_Header_Bytes
                           then
                              declare
                                 VM : FHA.Volume_Meta;
                                 OK : Boolean;
                              begin
                                 FHA.Decode_Volume_Meta (Buf, Natural (Dir (S).Offset), VM, OK);
                                 if OK then
                                    Vol_Count := Unsigned_64 (VM.Volume_Count);
                                    Ep_Exported := Unsigned_64 (VM.Endpoint_Count);
                                 else
                                    Verified := False;
                                 end if;
                              end;
                           elsif Dir (S).Kind = FHA.Sec_FS_Handles
                             and then Dir (S).Length >= FHA.Handle_Header_Bytes
                           then
                              declare
                                 HM : FHA.Handle_Meta;
                                 OK : Boolean;
                              begin
                                 FHA.Decode_Handle_Meta (Buf, Natural (Dir (S).Offset), HM, OK);
                                 if OK then
                                    Hdl_Count := Unsigned_64 (HM.Handle_Count);
                                 else
                                    Verified := False;
                                 end if;
                              end;
                           end if;
                        end loop;
                     end if;
                  end if;
               end if;
               Free_Seq (Copy);
            end;
            Ignore_MO := MO.Unmap (Cap);
         end if;
         Ignore_MO := MO.Unadopt (Cap);
         Ignore_Close := MO.Close (Cap);
      end if;

      --  2. Verify Quiesced_Standby blocks non-handoff requests fail-closed
      --     (REPLY_BUSY) while preserving least-privilege block endpoints
      --     (filesystem.svc intentionally holds Read_Write without Grant;
      --     devmgr re-attaches master block endpoints during full cutover).
      if Verified then
         declare
            Probe_Req : Message := NULL_MESSAGE;
            Probe_Tag : MessageTag;
         begin
            Probe_Req.tag := (label => CuBit.Filesystems.OP_CLOSE, length => 1,
                              protocol => 0, ipc => <>, reserved => 0);
            Probe_Req.words (0) := 0;
            Probe_Tag := capCall (PH.Filesystem, Probe_Req, CuBit.Monotonic.Milliseconds + 5_000);
            if Probe_Tag.label /= CuBit.Filesystems.REPLY_BUSY then
               Warnings.Warn ("procmgr: FS handoff quiesce probe did not return REPLY_BUSY");
               Verified := False;
            end if;
         end;
      end if;

      --  3. Always roll back predecessor filesystem.svc from Quiesced_Standby -> Running.
      declare
         Res_Req : Message := NULL_MESSAGE;
         Res_Tag : MessageTag;
      begin
         Res_Req.tag := (label => SHA.Op_Handoff_Resume, length => 0,
                         protocol => 0, ipc => <>, reserved => 0);
         Res_Tag := capCall (PH.Filesystem, Res_Req, CuBit.Monotonic.Milliseconds + 5_000);
         Resumed_OK := Res_Tag.label = REPLY_OK;
      end;

      if Verified and then Resumed_OK then
         Warnings.Inform ("procmgr: FS handoff verified (SHA-384 OK, volumes=" &
                          Unsigned_64'Image (Vol_Count) & ", handles=" &
                          Unsigned_64'Image (Hdl_Count) & ", endpoints=" &
                          Unsigned_64'Image (Ep_Exported) & ", resumed=OK)");
         Send_Res (True);
      else
         Warnings.Warn ("procmgr: FS handoff verification FAILED");
         Send_Res (False);
      end if;
   end handleVerifyFSHandoff;

   ---------------------------------------------------------------------------
   --  HOTSWAP-001.4: Live stateful desktop.svc handoff verification
   --  (Op_Handoff_Export -> SHA-384 + SPARK Window_Tree_Consistent ->
   --  Op_Handoff_Resume). Strictly System-domain only.
   ---------------------------------------------------------------------------
   procedure handleVerifyDesktopHandoff (sender : Process_ID; msg : Message) is
      package SHA renames Service_Handoff_ABI;
      package DHA renames Desktop_Handoff_ABI;
      package MO  renames CuBit.Handles.Memory_Objects;
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome;

      No_Handles   : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
      Desk_Ep      : constant H.Endpoint :=
        (if Registrants (DRIVER_DESKTOP) /= No_Process
         then mailboxOf (Registrants (DRIVER_DESKTOP))
         else H.No_Endpoint);
      Exp_Req      : Message := NULL_MESSAGE;
      Exp_Res      : HIPC.Call_Result;
      Acc_Cap      : HIPC.Accepted_Memory;
      Cap          : MO.Memory := MO.No_Memory;
      Map_Addr     : System.Address := System.Null_Address;
      MO_St        : Memory_Object_ABI.Outcome;
      Ignore_MO    : Memory_Object_ABI.Outcome;
      Ignore_Close : Boolean;
      Total_Bytes  : Natural := 0;
      Win_Count    : Unsigned_64 := 0;
      Z_Count      : Unsigned_64 := 0;
      Focus_Id     : Unsigned_64 := 0;
      Stage        : Unsigned_64 := 0;
      Verified     : Boolean := False;
      Resumed_OK   : Boolean := False;
      Adopted_OK   : Boolean := False;

      procedure Send_Res (OK : Boolean) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then REPLY_OK else REPLY_ERR),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := Win_Count;
         Ans.words (1) := Z_Count;
         Ans.words (2) := (if OK then Focus_Id else Stage);
         Ignore := reply (sender, Ans);
      end Send_Res;
   begin
      if sender = No_Process
        or else msg.senderDomain /= Domain_Identities.System_Domain
        or else not H.Valid (Desk_Ep)
      then
         Stage := 1;
         Send_Res (False);
         return;
      end if;

      --  1. Ask live desktop.svc to quiesce and export SHA-384 compositor capsule.
      Stage := 2;
      Exp_Req.tag := (label => SHA.Op_Handoff_Export, length => 1,
                      protocol => 0, ipc => <>, reserved => 0);
      Exp_Req.words (0) := (if msg.words (0) = 0 then 1 else msg.words (0));
      Exp_Res := HIPC.Call_With
        (Target => Desk_Ep, Msg => Exp_Req,
         Deadline => CuBit.Monotonic.Milliseconds + 10_000,
         Handles => No_Handles, Capacity => 1);
      if not Exp_Res.Answered
        or else Exp_Res.Tag.label /= REPLY_OK
        or else Exp_Res.Received.Count /= 1
        or else Exp_Req.words (0) < SHA.Header_Bytes
        or else Exp_Req.words (0) > SHA.Max_Capsule_Bytes
      then
         Stage := (if not Exp_Res.Answered then 21
                   elsif Exp_Res.Tag.label /= REPLY_OK then
                     16#2200_0000# or Unsigned_64 (Exp_Res.Tag.label)
                   elsif Exp_Res.Received.Count /= 1 then 23
                   else 24);
         Warnings.Warn ("procmgr: desktop handoff export failed or refused");
         Send_Res (False);
         return;
      end if;
      Total_Bytes := Natural (Exp_Req.words (0));
      Stage := 3;

      Acc_Cap := HIPC.Accept_Memory (HIPC.Carried_At (Exp_Res.Received, 1));
      if Acc_Cap.OK then
         Cap := Acc_Cap.Value;
         MO_St := MO.Adopt (Cap);
         if MO_St = Memory_Object_ABI.Done then
            MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
         end if;
         if MO_St = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
            Stage := 4;
            declare
               Buf  : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr  : SHA.Capsule_Header;
               Dir  : SHA.Section_Directory;
               St   : SHA.Decode_Status;
               Calc : SHA.Digest_Bytes;
               type Byte_Seq_Ptr is access SPARKNaCl.Byte_Seq;
               procedure Free_Seq is new Ada.Unchecked_Deallocation
                 (SPARKNaCl.Byte_Seq, Byte_Seq_Ptr);
               Copy : Byte_Seq_Ptr := new SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig  : SPARKTLSCrypto.Hashing.SHA384.Digest;
               Meta : DHA.Display_Meta;
               Has_Meta : Boolean := False;
               Meta_OK : Boolean := False;
               Win_OK : Boolean := True;
               Wins : DHA.Window_Array (1 .. DHA.Max_Windows) := [others => <>];
               Z_Ids : DHA.ZOrder_Array (1 .. DHA.Max_Windows) := [others => 0];
               W_N : Natural := 0;
               Z_N : Natural := 0;
            begin
               SHA.Decode_Header (Buf, Hdr, St);
               if St = SHA.Status_OK
                 and then Hdr.Service_Kind = SHA.Service_Desktop
                 and then Hdr.Total_Bytes = Unsigned_64 (Total_Bytes)
               then
                  for I in 0 .. Total_Bytes - 1 loop
                     if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                        Copy (SPARKNaCl.N32 (I)) := 0;
                     else
                        Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                     end if;
                  end loop;
                  SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy.all);
                  for I in SHA.Digest_Index loop
                     Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                  end loop;
                  if SHA.Digests_Equal (Hdr.Digest, Calc) then
                     SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, St);
                     if St = SHA.Status_OK then
                        for S_Idx in 0 .. Natural (Hdr.Section_Count) - 1 loop
                           declare
                              Ent : SHA.Section_Entry renames Dir (S_Idx);
                              Off : constant Natural := Natural (Ent.Offset);
                              Len : constant Natural := Natural (Ent.Length);
                           begin
                              if Ent.Kind = DHA.Sec_Desktop_Display and then Len >= DHA.Display_Meta_Bytes then
                                 DHA.Decode_Display_Meta (Buf, Off, Meta, Meta_OK);
                                 Has_Meta := Meta_OK;
                              elsif Ent.Kind = DHA.Sec_Desktop_Windows then
                                 W_N := Natural'Min (Len / DHA.Window_Record_Bytes, DHA.Max_Windows);
                                 for W_I in 1 .. W_N loop
                                    declare
                                       Item_OK : Boolean;
                                    begin
                                       DHA.Decode_Window_Record
                                         (Buf, Off + (W_I - 1) * DHA.Window_Record_Bytes, Wins (W_I), Item_OK);
                                       if not Item_OK then
                                          Win_OK := False;
                                       end if;
                                    end;
                                 end loop;
                              elsif Ent.Kind = DHA.Sec_Desktop_ZOrder then
                                 Z_N := Natural'Min (Len / 8, DHA.Max_Windows);
                                 for Z_I in 1 .. Z_N loop
                                    Z_Ids (Z_I) := SHA.Read_LE64 (Buf, Off + (Z_I - 1) * 8);
                                 end loop;
                              end if;
                           end;
                        end loop;
                        if Has_Meta and then Win_OK
                          and then Natural (Meta.Window_Count) = W_N
                          and then Natural (Meta.ZOrder_Count) = Z_N
                          and then DHA.Window_Tree_Consistent
                            (Meta, Wins (1 .. W_N), Z_Ids (1 .. Z_N))
                        then
                           Win_Count := Unsigned_64 (W_N);
                           Z_Count   := Unsigned_64 (Z_N);
                           Focus_Id  := Meta.Focus_Surface_Id;
                           Verified  := True;
                        end if;
                     end if;
                  end if;
               end if;
               Free_Seq (Copy);
            end;
            Ignore_MO := MO.Unmap (Cap);
         end if;
      end if;

      --  2. Resume live desktop.svc from standby cleanly.
      if Verified then
         Stage := 5;
      end if;
      declare
         Res_Req : Message := NULL_MESSAGE;
         Res_Tag : MessageTag;
      begin
         Res_Req.tag := (label => SHA.Op_Handoff_Resume, length => 0,
                         protocol => 0, ipc => <>, reserved => 0);
         Res_Tag := capCall (Desk_Ep, Res_Req, CuBit.Monotonic.Milliseconds + 5_000);
         Resumed_OK := Res_Tag.label = REPLY_OK;
      end;

      --  3. Live round-trip Op_Handoff_Adopt on desktop.svc offering the
      --     verified SHA-384 capsule to prove full decode + Window_Tree_Consistent
      --     + window-tree restore + redraw on the live compositor!
      if Verified and then Resumed_OK and then MO.Valid (Cap) then
         Stage := 6;
         declare
            Adp_Req : Message := NULL_MESSAGE;
            Adp_Res : HIPC.Call_Result;
         begin
            Adp_Req.tag := (label => SHA.Op_Handoff_Adopt, length => 1,
                            protocol => 0, ipc => <>, reserved => 0);
            Adp_Req.words (0) := Unsigned_64 (Total_Bytes);
            Adp_Res := HIPC.Call_With
              (Desk_Ep, Adp_Req, CuBit.Monotonic.Milliseconds + 5_000,
               [1 => HIPC.Copied (MO.Copy (Cap, H.Read_Only))], 0);
            Adopted_OK := Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK;
            if not Adopted_OK then
               Stage := (if not Adp_Res.Answered then 61 else 62);
            end if;
         end;
      end if;

      if MO.Valid (Cap) then
         Ignore_MO := MO.Unadopt (Cap);
         Ignore_Close := MO.Close (Cap);
      end if;

      if Verified and then Resumed_OK and then Adopted_OK then
         Warnings.Inform
           ("procmgr: HOTSWAP-001.4 live desktop.svc SHA-384 handoff verified (windows=" &
            Unsigned_64'Image (Win_Count) & ", z=" & Unsigned_64'Image (Z_Count) & ", adopted=OK)");
      end if;
      Send_Res (Verified and then Resumed_OK and then Adopted_OK);
   end handleVerifyDesktopHandoff;

   ---------------------------------------------------------------------------
   --  HOTSWAP-001.5: Live encrypted-at-rest-only secrets.svc handoff
   --  verification (Op_Handoff_Export -> SHA-384 + SPARK Vault_Handoff_Safe
   --  proving zero key/secret material & At_Rest_Only -> Op_Handoff_Resume ->
   --  Op_Handoff_Adopt round-trip). Strictly System-domain only.
   ---------------------------------------------------------------------------
   procedure handleVerifySecretsHandoff (sender : Process_ID; msg : Message) is
      package SHA  renames Service_Handoff_ABI;
      package SECA renames Secrets_Handoff_ABI;
      package MO   renames CuBit.Handles.Memory_Objects;
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome;

      No_Handles   : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
      Sec_Ep       : constant H.Endpoint :=
        (if Registrants (CuBit.Secrets_Protocol.Service_Role) /= No_Process
         then mailboxOf (Registrants (CuBit.Secrets_Protocol.Service_Role))
         else H.No_Endpoint);
      Exp_Req      : Message := NULL_MESSAGE;
      Exp_Res      : HIPC.Call_Result;
      Acc_Cap      : HIPC.Accepted_Memory;
      Cap          : MO.Memory := MO.No_Memory;
      Map_Addr     : System.Address := System.Null_Address;
      MO_St        : Memory_Object_ABI.Outcome;
      Ignore_MO    : Memory_Object_ABI.Outcome;
      Ignore_Close : Boolean;
      Total_Bytes  : Natural := 0;
      Entry_Cnt    : Unsigned_64 := 0;
      Grant_Cnt    : Unsigned_64 := 0;
      Flags_W      : Unsigned_64 := 0;
      Stage        : Unsigned_64 := 0;
      Verified     : Boolean := False;
      Resumed_OK   : Boolean := False;
      Adopted_OK   : Boolean := False;

      procedure Send_Res (OK : Boolean) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then REPLY_OK else REPLY_ERR),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := Entry_Cnt;
         Ans.words (1) := Grant_Cnt;
         Ans.words (2) := (if OK then Flags_W else Stage);
         Ignore := reply (sender, Ans);
      end Send_Res;
   begin
      if sender = No_Process
        or else msg.senderDomain /= Domain_Identities.System_Domain
        or else not H.Valid (Sec_Ep)
      then
         Stage := 1;
         Send_Res (False);
         return;
      end if;

      Stage := 2;
      Exp_Req.tag := (label => SHA.Op_Handoff_Export, length => 1,
                      protocol => 0, ipc => <>, reserved => 0);
      Exp_Req.words (0) := 1;
      Exp_Res := HIPC.Call_With
        (Target => Sec_Ep, Msg => Exp_Req,
         Deadline => CuBit.Monotonic.Milliseconds + 10_000,
         Handles => No_Handles, Capacity => 1);
      if not Exp_Res.Answered
        or else Exp_Res.Tag.label /= REPLY_OK
        or else Exp_Res.Received.Count /= 1
        or else Exp_Req.words (0) < SHA.Header_Bytes
        or else Exp_Req.words (0) > SHA.Max_Capsule_Bytes
      then
         Stage := (if not Exp_Res.Answered then 21
                   elsif Exp_Res.Tag.label /= REPLY_OK then
                     16#2200_0000# or Unsigned_64 (Exp_Res.Tag.label)
                   elsif Exp_Res.Received.Count /= 1 then 23
                   else 24);
         Send_Res (False);
         return;
      end if;
      Total_Bytes := Natural (Exp_Req.words (0));
      Stage := 3;

      Acc_Cap := HIPC.Accept_Memory (HIPC.Carried_At (Exp_Res.Received, 1));
      if Acc_Cap.OK then
         Cap := Acc_Cap.Value;
         MO_St := MO.Adopt (Cap);
         if MO_St = Memory_Object_ABI.Done then
            MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
         end if;
         if MO_St = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
            Stage := 4;
            declare
               Buf  : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr  : SHA.Capsule_Header;
               Dir  : SHA.Section_Directory;
               St   : SHA.Decode_Status;
               Calc : SHA.Digest_Bytes;
               type Byte_Seq_Ptr is access SPARKNaCl.Byte_Seq;
               procedure Free_Seq is new Ada.Unchecked_Deallocation
                 (SPARKNaCl.Byte_Seq, Byte_Seq_Ptr);
               Copy : Byte_Seq_Ptr := new SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig  : SPARKTLSCrypto.Hashing.SHA384.Digest;
               Meta : SECA.Vault_Meta;
               Has_Meta : Boolean := False;
               Meta_OK  : Boolean := False;
               Grants : SECA.Grant_Array (1 .. SECA.Max_Grants) := [others => <>];
               G_N    : Natural := 0;
               Sec_OK : Boolean := True;
            begin
               SHA.Decode_Header (Buf, Hdr, St);
               if St = SHA.Status_OK
                 and then Hdr.Service_Kind = SHA.Service_Secrets
                 and then Hdr.Total_Bytes = Unsigned_64 (Total_Bytes)
               then
                  for I in 0 .. Total_Bytes - 1 loop
                     if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                        Copy (SPARKNaCl.N32 (I)) := 0;
                     else
                        Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                     end if;
                  end loop;
                  SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy.all);
                  for I in SHA.Digest_Index loop
                     Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                  end loop;
                  if SHA.Digests_Equal (Hdr.Digest, Calc) then
                     SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, St);
                     if St = SHA.Status_OK then
                        for S_Idx in 0 .. Natural (Hdr.Section_Count) - 1 loop
                           declare
                              Ent : SHA.Section_Entry renames Dir (S_Idx);
                              Off : constant Natural := Natural (Ent.Offset);
                              Len : constant Natural := Natural (Ent.Length);
                           begin
                              if not SECA.Is_Allowed_Section_Kind (Ent.Kind) then
                                 Sec_OK := False;
                              elsif Ent.Kind = SECA.Sec_Secrets_Vault_Meta and then Len >= SECA.Vault_Meta_Bytes then
                                 SECA.Decode_Vault_Meta (Buf, Off, Meta, Meta_OK);
                                 Has_Meta := Meta_OK;
                              elsif Ent.Kind = SECA.Sec_Secrets_Grants then
                                 G_N := Natural'Min (Len / SECA.Grant_Record_Bytes, SECA.Max_Grants);
                                 for G_I in 1 .. G_N loop
                                    declare
                                       Item_OK : Boolean;
                                    begin
                                       SECA.Decode_Grant_Record
                                         (Buf, Off + (G_I - 1) * SECA.Grant_Record_Bytes, Grants (G_I), Item_OK);
                                       if not Item_OK then
                                          Sec_OK := False;
                                       end if;
                                    end;
                                 end loop;
                              else
                                 Sec_OK := False;
                              end if;
                           end;
                        end loop;
                        if Has_Meta and then Sec_OK
                          and then SECA.Vault_Handoff_Safe (Meta, Grants (1 .. G_N))
                        then
                           Entry_Cnt := Unsigned_64 (Meta.Entry_Count);
                           Grant_Cnt := Unsigned_64 (G_N);
                           Flags_W   := Unsigned_64 (Meta.Flags);
                           Verified  := True;
                        end if;
                     end if;
                  end if;
               end if;
               Free_Seq (Copy);
            end;
            Ignore_MO := MO.Unmap (Cap);
         end if;
      end if;

      if Verified then
         Stage := 5;
      end if;
      declare
         Res_Req : Message := NULL_MESSAGE;
         Res_Tag : MessageTag;
      begin
         Res_Req.tag := (label => SHA.Op_Handoff_Resume, length => 0,
                         protocol => 0, ipc => <>, reserved => 0);
         Res_Tag := capCall (Sec_Ep, Res_Req, CuBit.Monotonic.Milliseconds + 5_000);
         Resumed_OK := Res_Tag.label = REPLY_OK;
      end;

      if Verified and then Resumed_OK and then MO.Valid (Cap) then
         Stage := 6;
         declare
            Adp_Req : Message := NULL_MESSAGE;
            Adp_Res : HIPC.Call_Result;
         begin
            Adp_Req.tag := (label => SHA.Op_Handoff_Adopt, length => 1,
                            protocol => 0, ipc => <>, reserved => 0);
            Adp_Req.words (0) := Unsigned_64 (Total_Bytes);
            Adp_Res := HIPC.Call_With
              (Sec_Ep, Adp_Req, CuBit.Monotonic.Milliseconds + 5_000,
               [1 => HIPC.Copied (MO.Copy (Cap, H.Read_Only))], 0);
            Adopted_OK := Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK;
            if not Adopted_OK then
               Stage := (if not Adp_Res.Answered then 61 else 62);
            end if;
         end;
      end if;

      if MO.Valid (Cap) then
         Ignore_MO := MO.Unadopt (Cap);
         Ignore_Close := MO.Close (Cap);
      end if;

      if Verified and then Resumed_OK and then Adopted_OK then
         Warnings.Inform
           ("procmgr: HOTSWAP-001.5 live secrets.svc encrypted-at-rest-only SHA-384 handoff verified (entries=" &
            Unsigned_64'Image (Entry_Cnt) & ", grants=" & Unsigned_64'Image (Grant_Cnt) &
            ", at_rest_only=true, zero_key_transfer=true, adopted=OK)");
      end if;
      Send_Res (Verified and then Resumed_OK and then Adopted_OK);
   end handleVerifySecretsHandoff;

   ---------------------------------------------------------------------------
   --  HOTSWAP-001.5: Live stateful tls.svc handoff verification
   --  (Op_Handoff_Export -> SHA-384 + Net_Handoff_ABI.Decode_TLS_Policy ->
   --  Op_Handoff_Resume -> Op_Handoff_Adopt round-trip). System-domain only.
   ---------------------------------------------------------------------------
   procedure handleVerifyTLSHandoff (sender : Process_ID; msg : Message) is
      package SHA renames Service_Handoff_ABI;
      package NA  renames Net_Handoff_ABI;
      package MO  renames CuBit.Handles.Memory_Objects;
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome;

      No_Handles   : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
      TLS_Ep       : constant H.Endpoint :=
        (if Registrants (CuBit.TLS_Protocol.Service_Role) /= No_Process
         then mailboxOf (Registrants (CuBit.TLS_Protocol.Service_Role))
         else H.No_Endpoint);
      Exp_Req      : Message := NULL_MESSAGE;
      Exp_Res      : HIPC.Call_Result;
      Acc_Cap      : HIPC.Accepted_Memory;
      Cap          : MO.Memory := MO.No_Memory;
      Map_Addr     : System.Address := System.Null_Address;
      MO_St        : Memory_Object_ABI.Outcome;
      Ignore_MO    : Memory_Object_ABI.Outcome;
      Ignore_Close : Boolean;
      Total_Bytes  : Natural := 0;
      Root_CAs     : Unsigned_64 := 0;
      Active_Conns : Unsigned_64 := 0;
      Pol_Flags    : Unsigned_64 := 0;
      Stage        : Unsigned_64 := 0;
      Verified     : Boolean := False;
      Resumed_OK   : Boolean := False;
      Adopted_OK   : Boolean := False;

      procedure Send_Res (OK : Boolean) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then REPLY_OK else REPLY_ERR),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := Root_CAs;
         Ans.words (1) := Active_Conns;
         Ans.words (2) := (if OK then Pol_Flags else Stage);
         Ignore := reply (sender, Ans);
      end Send_Res;
   begin
      if sender = No_Process
        or else msg.senderDomain /= Domain_Identities.System_Domain
        or else not H.Valid (TLS_Ep)
      then
         Stage := 1;
         Send_Res (False);
         return;
      end if;

      Stage := 2;
      Exp_Req.tag := (label => SHA.Op_Handoff_Export, length => 1,
                      protocol => 0, ipc => <>, reserved => 0);
      Exp_Req.words (0) := 1;
      Exp_Res := HIPC.Call_With
        (Target => TLS_Ep, Msg => Exp_Req,
         Deadline => CuBit.Monotonic.Milliseconds + 10_000,
         Handles => No_Handles, Capacity => 1);
      if not Exp_Res.Answered
        or else Exp_Res.Tag.label /= REPLY_OK
        or else Exp_Res.Received.Count /= 1
        or else Exp_Req.words (0) < SHA.Header_Bytes
        or else Exp_Req.words (0) > 4096
      then
         Stage := (if not Exp_Res.Answered then 21
                   elsif Exp_Res.Tag.label /= REPLY_OK then
                     16#2200_0000# or Unsigned_64 (Exp_Res.Tag.label)
                   elsif Exp_Res.Received.Count /= 1 then 23
                   else 24);
         Send_Res (False);
         return;
      end if;
      Total_Bytes := Natural (Exp_Req.words (0));
      Stage := 3;

      Acc_Cap := HIPC.Accept_Memory (HIPC.Carried_At (Exp_Res.Received, 1));
      if Acc_Cap.OK then
         Cap := Acc_Cap.Value;
         MO_St := MO.Adopt (Cap);
         if MO_St = Memory_Object_ABI.Done then
            MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
         end if;
         if MO_St = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
            Stage := 4;
            declare
               Buf    : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr    : SHA.Capsule_Header;
               Dir    : SHA.Section_Directory;
               St     : SHA.Decode_Status;
               Calc   : SHA.Digest_Bytes;
               Copy   : SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig    : SPARKTLSCrypto.Hashing.SHA384.Digest;
               Pol    : NA.TLS_Policy_State;
               Pol_OK : Boolean := False;
            begin
               SHA.Decode_Header (Buf, Hdr, St);
               if St = SHA.Status_OK
                 and then Hdr.Service_Kind = SHA.Service_TLS
                 and then Hdr.Total_Bytes = Unsigned_64 (Total_Bytes)
               then
                  for I in 0 .. Total_Bytes - 1 loop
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
                     if St = SHA.Status_OK and then Hdr.Section_Count = 1
                       and then Dir (0).Kind = NA.Sec_TLS_Policy_State
                       and then Dir (0).Length >= NA.TLS_Policy_Bytes
                     then
                        NA.Decode_TLS_Policy (Buf, Natural (Dir (0).Offset), Pol, Pol_OK);
                        if Pol_OK then
                           Root_CAs     := Unsigned_64 (Pol.Root_CA_Count);
                           Active_Conns := Unsigned_64 (Pol.Active_Conn_Count);
                           Pol_Flags    := Unsigned_64 (Pol.Policy_Flags);
                           Verified     := True;
                        end if;
                     end if;
                  end if;
               end if;
            end;
            Ignore_MO := MO.Unmap (Cap);
         end if;
      end if;

      if Verified then
         Stage := 5;
      end if;
      declare
         Res_Req : Message := NULL_MESSAGE;
         Res_Tag : MessageTag;
      begin
         Res_Req.tag := (label => SHA.Op_Handoff_Resume, length => 0,
                         protocol => 0, ipc => <>, reserved => 0);
         Res_Tag := capCall (TLS_Ep, Res_Req, CuBit.Monotonic.Milliseconds + 5_000);
         Resumed_OK := Res_Tag.label = REPLY_OK;
      end;

      if Verified and then Resumed_OK and then MO.Valid (Cap) then
         Stage := 6;
         declare
            Adp_Req : Message := NULL_MESSAGE;
            Adp_Res : HIPC.Call_Result;
         begin
            Adp_Req.tag := (label => SHA.Op_Handoff_Adopt, length => 1,
                            protocol => 0, ipc => <>, reserved => 0);
            Adp_Req.words (0) := Unsigned_64 (Total_Bytes);
            Adp_Res := HIPC.Call_With
              (TLS_Ep, Adp_Req, CuBit.Monotonic.Milliseconds + 5_000,
               [1 => HIPC.Copied (MO.Copy (Cap, H.Read_Only))], 0);
            Adopted_OK := Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK;
            if not Adopted_OK then
               Stage := (if not Adp_Res.Answered then 61 else 62);
            end if;
         end;
      end if;

      if MO.Valid (Cap) then
         Ignore_MO := MO.Unadopt (Cap);
         Ignore_Close := MO.Close (Cap);
      end if;

      if Verified and then Resumed_OK and then Adopted_OK then
         Warnings.Inform
           ("procmgr: HOTSWAP-001.5 live tls.svc SHA-384 FIPS policy handoff verified (cas=" &
            Unsigned_64'Image (Root_CAs) & ", flags=" & Unsigned_64'Image (Pol_Flags) & ", adopted=OK)");
      end if;
      Send_Res (Verified and then Resumed_OK and then Adopted_OK);
   end handleVerifyTLSHandoff;

   ---------------------------------------------------------------------------
   --  HOTSWAP-001.5: Live stateful netmgr.svc handoff verification
   --  (Op_Handoff_Export -> SHA-384 + SPARK Network_State_Consistent ->
   --  Op_Handoff_Resume -> Op_Handoff_Adopt round-trip). System-domain only.
   ---------------------------------------------------------------------------
   procedure handleVerifyNetmgrHandoff (sender : Process_ID; msg : Message) is
      package SHA renames Service_Handoff_ABI;
      package NA  renames Net_Handoff_ABI;
      package MO  renames CuBit.Handles.Memory_Objects;
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome;

      No_Handles   : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
      Net_Ep       : constant H.Endpoint := providerFor (DRIVER_NETMGR);
      Exp_Req      : Message := NULL_MESSAGE;
      Exp_Res      : HIPC.Call_Result;
      Acc_Cap      : HIPC.Accepted_Memory;
      Cap          : MO.Memory := MO.No_Memory;
      Map_Addr     : System.Address := System.Null_Address;
      MO_St        : Memory_Object_ABI.Outcome;
      Ignore_MO    : Memory_Object_ABI.Outcome;
      Ignore_Close : Boolean;
      Total_Bytes  : Natural := 0;
      If_Count     : Unsigned_64 := 0;
      Rt_Count     : Unsigned_64 := 0;
      Gen_Out      : Unsigned_64 := 0;
      Stage        : Unsigned_64 := 0;
      Verified     : Boolean := False;
      Resumed_OK   : Boolean := False;
      Adopted_OK   : Boolean := False;

      procedure Send_Res (OK : Boolean) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then REPLY_OK else REPLY_ERR),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := If_Count;
         Ans.words (1) := Rt_Count;
         Ans.words (2) := (if OK then Gen_Out else Stage);
         Ignore := reply (sender, Ans);
      end Send_Res;
   begin
      if sender = No_Process
        or else msg.senderDomain /= Domain_Identities.System_Domain
        or else not H.Valid (Net_Ep)
      then
         Stage := 1;
         Send_Res (False);
         return;
      end if;

      Stage := 2;
      Exp_Req.tag := (label => SHA.Op_Handoff_Export, length => 1,
                      protocol => 0, ipc => <>, reserved => 0);
      Exp_Req.words (0) := 1;
      Exp_Res := HIPC.Call_With
        (Target => Net_Ep, Msg => Exp_Req,
         Deadline => CuBit.Monotonic.Milliseconds + 10_000,
         Handles => No_Handles, Capacity => 1);
      if not Exp_Res.Answered
        or else Exp_Res.Tag.label /= REPLY_OK
        or else Exp_Res.Received.Count /= 1
        or else Exp_Req.words (0) < SHA.Header_Bytes
        or else Exp_Req.words (0) > SHA.Max_Capsule_Bytes
      then
         Stage := (if not Exp_Res.Answered then 21
                   elsif Exp_Res.Tag.label /= REPLY_OK then
                     16#2200_0000# or Unsigned_64 (Exp_Res.Tag.label)
                   elsif Exp_Res.Received.Count /= 1 then 23
                   else 24);
         Send_Res (False);
         return;
      end if;
      Total_Bytes := Natural (Exp_Req.words (0));
      Stage := 3;

      Acc_Cap := HIPC.Accept_Memory (HIPC.Carried_At (Exp_Res.Received, 1));
      if Acc_Cap.OK then
         Cap := Acc_Cap.Value;
         MO_St := MO.Adopt (Cap);
         if MO_St = Memory_Object_ABI.Done then
            MO_St := MO.Map (Cap, Writable => False, Address => Map_Addr);
         end if;
         if MO_St = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
            Stage := 4;
            declare
               Buf  : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
               Hdr  : SHA.Capsule_Header;
               Dir  : SHA.Section_Directory;
               St   : SHA.Decode_Status;
               Calc : SHA.Digest_Bytes;
               type Byte_Seq_Ptr is access SPARKNaCl.Byte_Seq;
               procedure Free_Seq is new Ada.Unchecked_Deallocation
                 (SPARKNaCl.Byte_Seq, Byte_Seq_Ptr);
               Copy : Byte_Seq_Ptr := new SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
               Dig  : SPARKTLSCrypto.Hashing.SHA384.Digest;
               Ifs  : NA.Interface_Array (1 .. NA.Max_Interfaces) := [others => <>];
               Rts  : NA.Route_Array (1 .. NA.Max_Routes) := [others => <>];
               If_N : Natural := 0;
               Rt_N : Natural := 0;
               Dec_OK : Boolean := True;
            begin
               SHA.Decode_Header (Buf, Hdr, St);
               if St = SHA.Status_OK
                 and then Hdr.Service_Kind = SHA.Service_Netmgr
                 and then Hdr.Total_Bytes = Unsigned_64 (Total_Bytes)
               then
                  for I in 0 .. Total_Bytes - 1 loop
                     if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                        Copy (SPARKNaCl.N32 (I)) := 0;
                     else
                        Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                     end if;
                  end loop;
                  SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy.all);
                  for I in SHA.Digest_Index loop
                     Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                  end loop;
                  if SHA.Digests_Equal (Hdr.Digest, Calc) then
                     SHA.Decode_And_Validate_Directory (Buf, Hdr, Dir, St);
                     if St = SHA.Status_OK then
                        for S_Idx in 0 .. Natural (Hdr.Section_Count) - 1 loop
                           declare
                              Ent : SHA.Section_Entry renames Dir (S_Idx);
                              Off : constant Natural := Natural (Ent.Offset);
                              Len : constant Natural := Natural (Ent.Length);
                           begin
                              if Ent.Kind = NA.Sec_Net_Interfaces then
                                 If_N := Natural'Min (Len / NA.Interface_Record_Bytes, NA.Max_Interfaces);
                                 for J in 1 .. If_N loop
                                    declare
                                       Item_OK : Boolean;
                                    begin
                                       NA.Decode_Interface
                                         (Buf, Off + (J - 1) * NA.Interface_Record_Bytes, Ifs (J), Item_OK);
                                       if not Item_OK then Dec_OK := False; end if;
                                    end;
                                 end loop;
                              elsif Ent.Kind = NA.Sec_Net_Routes then
                                 Rt_N := Natural'Min (Len / NA.Route_Record_Bytes, NA.Max_Routes);
                                 for J in 1 .. Rt_N loop
                                    declare
                                       Item_OK : Boolean;
                                    begin
                                       NA.Decode_Route
                                         (Buf, Off + (J - 1) * NA.Route_Record_Bytes, Rts (J), Item_OK);
                                       if not Item_OK then Dec_OK := False; end if;
                                    end;
                                 end loop;
                              end if;
                           end;
                        end loop;
                        if Dec_OK and then NA.Network_State_Consistent (Ifs (1 .. If_N), Rts (1 .. Rt_N)) then
                           If_Count := Unsigned_64 (If_N);
                           Rt_Count := Unsigned_64 (Rt_N);
                           Gen_Out  := Hdr.Generation;
                           Verified := True;
                        end if;
                     end if;
                  end if;
               end if;
               Free_Seq (Copy);
            end;
            Ignore_MO := MO.Unmap (Cap);
         end if;
      end if;

      if Verified then
         Stage := 5;
      end if;
      declare
         Res_Req : Message := NULL_MESSAGE;
         Res_Tag : MessageTag;
      begin
         Res_Req.tag := (label => SHA.Op_Handoff_Resume, length => 0,
                         protocol => 0, ipc => <>, reserved => 0);
         Res_Tag := capCall (Net_Ep, Res_Req, CuBit.Monotonic.Milliseconds + 5_000);
         Resumed_OK := Res_Tag.label = REPLY_OK;
      end;

      if Verified and then Resumed_OK and then MO.Valid (Cap) then
         Stage := 6;
         declare
            Adp_Req : Message := NULL_MESSAGE;
            Adp_Res : HIPC.Call_Result;
         begin
            Adp_Req.tag := (label => SHA.Op_Handoff_Adopt, length => 1,
                            protocol => 0, ipc => <>, reserved => 0);
            Adp_Req.words (0) := Unsigned_64 (Total_Bytes);
            Adp_Res := HIPC.Call_With
              (Net_Ep, Adp_Req, CuBit.Monotonic.Milliseconds + 5_000,
               [1 => HIPC.Copied (MO.Copy (Cap, H.Read_Only))], 0);
            Adopted_OK := Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK;
            if not Adopted_OK then
               Stage := (if not Adp_Res.Answered then 61 else 62);
            end if;
         end;
      end if;

      if MO.Valid (Cap) then
         Ignore_MO := MO.Unadopt (Cap);
         Ignore_Close := MO.Close (Cap);
      end if;

      if Verified and then Resumed_OK and then Adopted_OK then
         Warnings.Inform
           ("procmgr: HOTSWAP-001.5 live netmgr.svc SHA-384 handoff verified (ifs=" &
            Unsigned_64'Image (If_Count) & ", routes=" & Unsigned_64'Image (Rt_Count) & ", adopted=OK)");
      end if;
      Send_Res (Verified and then Resumed_OK and then Adopted_OK);
   end handleVerifyNetmgrHandoff;

   ---------------------------------------------------------------------------
   --  HOTSWAP-001.6: Live self-export & SPARK Root_Handoff_ABI verification
   --  of procmgr.svc supervisor state (live processes, Trust Domains, roles).
   --  Strictly System-domain only.
   ---------------------------------------------------------------------------
   procedure handleVerifyProcmgrHandoff (sender : Process_ID; msg : Message) is
      package SHA renames Service_Handoff_ABI;
      package RHA renames Root_Handoff_ABI;
      package MO  renames CuBit.Handles.Memory_Objects;
      use type SHA.Decode_Status, Memory_Object_ABI.Outcome;

      Listed       : constant Unsigned_64 :=
        HC.Process_List (PH.Process_List_Object, processList'Address, Process_List_Bytes);
      Proc_List_N  : constant Natural :=
        (if Listed /= Unsigned_64'Last
         then Natural (Unsigned_64'Min (Listed, Process_List_Bytes / Process_Entry_Bytes))
         else 0);
      Procs        : RHA.Process_Array (1 .. RHA.Max_Processes) := [others => <>];
      P_Cnt        : Natural := 0;
      Roles        : RHA.Role_Array (1 .. RHA.Max_Roles) := [others => <>];
      R_Cnt        : Natural := 0;
      Cap          : MO.Memory := MO.No_Memory;
      Map_Addr     : System.Address := System.Null_Address;
      MO_St        : Memory_Object_ABI.Outcome;
      Ignore_MO    : Memory_Object_ABI.Outcome;
      Ignore_Close : Boolean;
      Verified     : Boolean := False;
      Total_Bytes  : Natural := 0;
      Stage        : Unsigned_64 := 0;

      procedure Send_Res (OK : Boolean) is
         Ans    : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Ans.tag := (label => (if OK then REPLY_OK else REPLY_ERR),
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := Unsigned_64 (P_Cnt);
         Ans.words (1) := Unsigned_64 (R_Cnt);
         Ans.words (2) := (if OK then Unsigned_64 (Total_Bytes) else Stage);
         Ignore := reply (sender, Ans);
      end Send_Res;
   begin
      if sender = No_Process
        or else msg.senderDomain /= Domain_Identities.System_Domain
      then
         Stage := 1;
         Send_Res (False);
         return;
      end if;

      --  1. Snapshot live process records (deduplicated by PID).
      for I in 0 .. Proc_List_N - 1 loop
         exit when P_Cnt >= RHA.Max_Processes;
         declare
            Item : constant CuBit.Process_List.Process_Entry :=
              CuBit.Process_List.Get (processList'Address, I);
            Pid  : constant Process_ID := Item.Identity;
            PidW : constant Unsigned_64 := To_Word (Pid);
            Name : constant String := CuBit.Process_List.Name_Of (Item);
            Known_Idx : constant Records.Index := Records.Find (Pid);
            Dup  : Boolean := False;
         begin
            if PidW /= 0 and then not (Name'Length = 0 and then Item.State = 10) then
               for K in 1 .. P_Cnt loop
                  if Procs (K).PID = PidW then
                     Dup := True;
                     exit;
                  end if;
               end loop;
               if not Dup then
                  P_Cnt := P_Cnt + 1;
                  Procs (P_Cnt).PID := PidW;
                  Procs (P_Cnt).Flags := Unsigned_32 (Item.State);
                  if Known_Idx /= 0 and then Records.Values (Known_Idx).Valid then
                     Procs (P_Cnt).Domain_Id :=
                       Domain_Identities.To_Word (Records.Values (Known_Idx).Domain);
                     if Records.Values (Known_Idx).Identity_Length > 0 then
                        declare
                           L : constant Natural :=
                             Natural'Min (Records.Values (Known_Idx).Identity_Length, RHA.Max_Identity_Bytes);
                        begin
                           Procs (P_Cnt).Identity_Length := L;
                           Procs (P_Cnt).Identity (1 .. L) := Records.Values (Known_Idx).Identity (1 .. L);
                        end;
                     elsif Name'Length > 0 then
                        declare
                           L : constant Natural := Natural'Min (Name'Length, RHA.Max_Identity_Bytes);
                        begin
                           Procs (P_Cnt).Identity_Length := L;
                           Procs (P_Cnt).Identity (1 .. L) := Name (Name'First .. Name'First + L - 1);
                        end;
                     else
                        Procs (P_Cnt).Identity_Length := 7;
                        Procs (P_Cnt).Identity (1 .. 7) := "unknown";
                     end if;
                  else
                     Procs (P_Cnt).Domain_Id :=
                       Domain_Identities.To_Word (Domain_Identities.System_Domain);
                     if Name'Length > 0 then
                        declare
                           L : constant Natural := Natural'Min (Name'Length, RHA.Max_Identity_Bytes);
                        begin
                           Procs (P_Cnt).Identity_Length := L;
                           Procs (P_Cnt).Identity (1 .. L) := Name (Name'First .. Name'First + L - 1);
                        end;
                     else
                        Procs (P_Cnt).Identity_Length := 6;
                        Procs (P_Cnt).Identity (1 .. 6) := "kernel";
                     end if;
                  end if;
               end if;
            end if;
         end;
      end loop;

      --  2. Snapshot active registered service roles (Role_Id >= 1, PID /= 0).
      for R in Service_Role range 1 .. Maximum_Role loop
         exit when R_Cnt >= RHA.Max_Roles;
         if Registrants (R) /= No_Process and then To_Word (Registrants (R)) /= 0 then
            R_Cnt := R_Cnt + 1;
            Roles (R_Cnt) := (Role_Id => Unsigned_32 (R), Flags => 0, PID => To_Word (Registrants (R)));
         end if;
      end loop;

      --  3. Encode FIPS 180-4 SHA-384 capsule into a Memory_Object, then re-decode
      --     and verify SHA-384 + SPARK-proved Root_Handoff_ABI.Procmgr_State_Consistent!
      declare
         Off_Meta  : constant Natural := SHA.Header_Bytes + 3 * SHA.Section_Entry_Bytes;
         Off_Procs : constant Natural := Off_Meta + RHA.Procmgr_Meta_Bytes;
         Procs_Len : constant Natural := P_Cnt * RHA.Process_Record_Bytes;
         Off_Roles : constant Natural := Off_Procs + ((Procs_Len + 7) / 8) * 8;
         Roles_Len : constant Natural := R_Cnt * RHA.Role_Record_Bytes;
         Pages_N   : Memory_Object_ABI.Page_Count := 1;
         Meta      : constant RHA.Procmgr_Meta :=
           (Active_Generation => 1,
            Process_Count     => Unsigned_32 (P_Cnt),
            Role_Count        => Unsigned_32 (R_Cnt),
            Plan_Entry_Count  => Unsigned_32 (Plan_Done),
            Policy_Flags      => (if Staged_Launches_Allowed then RHA.Policy_Flag_Allow_App_Replace else 0),
            Domain_Count      => 1,
            Uptime_Ms         => CuBit.Monotonic.Milliseconds);
      begin
         Total_Bytes := Off_Roles + ((Roles_Len + 7) / 8) * 8;
         Pages_N := Memory_Object_ABI.Page_Count ((Total_Bytes + 4095) / 4096);
         Stage := 2;
         MO_St := MO.Create (MO.Own_Process, Pages_N, Writable => True, Item => Cap, Grant => True);
         if MO_St = Memory_Object_ABI.Done then
            MO_St := MO.Map (Cap, Writable => True, Address => Map_Addr);
            if MO_St = Memory_Object_ABI.Done and then Map_Addr /= System.Null_Address then
               Stage := 3;
               declare
                  Buf : SHA.Byte_Buffer (0 .. Total_Bytes - 1) with Import, Address => Map_Addr;
                  Hdr : SHA.Capsule_Header :=
                    (Magic         => SHA.Capsule_Magic,
                     ABI_Major_Ver => SHA.ABI_Major,
                     ABI_Minor_Ver => SHA.ABI_Minor,
                     Service_Kind  => SHA.Service_Procmgr,
                     Digest_Alg    => SHA.Digest_Alg_SHA384,
                     Flags         => 0,
                     Generation    => 1,
                     Total_Bytes   => Unsigned_64 (Total_Bytes),
                     Section_Count => 3,
                     Dir_Offset    => SHA.Header_Bytes,
                     Source_PID    => To_Word (Registered_Driver (DRIVER_PROCMGR)),
                     Timestamp_Ms  => CuBit.Monotonic.Milliseconds,
                     Digest        => SHA.Zero_Digest);
                  type Byte_Seq_Ptr is access SPARKNaCl.Byte_Seq;
                  procedure Free_Seq is new Ada.Unchecked_Deallocation
                    (SPARKNaCl.Byte_Seq, Byte_Seq_Ptr);
                  Copy : Byte_Seq_Ptr := new SPARKNaCl.Byte_Seq (0 .. SPARKNaCl.N32 (Total_Bytes - 1));
                  Dig  : SPARKTLSCrypto.Hashing.SHA384.Digest;
                  Dec_Hdr  : SHA.Capsule_Header;
                  Dec_Dir  : SHA.Section_Directory;
                  Dec_St   : SHA.Decode_Status;
                  Dec_Calc : SHA.Digest_Bytes;
                  Dec_Meta : RHA.Procmgr_Meta;
                  Dec_M_OK : Boolean := False;
                  Dec_P    : RHA.Process_Array (1 .. RHA.Max_Processes) := [others => <>];
                  Dec_R    : RHA.Role_Array (1 .. RHA.Max_Roles) := [others => <>];
                  Dec_PN   : Natural := 0;
                  Dec_RN   : Natural := 0;
                  Dec_All  : Boolean := True;
               begin
                  Buf := [others => 0];
                  SHA.Encode_Section_Entry
                    (Buf, 0, (Kind => RHA.Sec_Procmgr_Meta, Version => RHA.Section_Version_V1, Flags => 0,
                              Offset => Unsigned_64 (Off_Meta), Length => Unsigned_64 (RHA.Procmgr_Meta_Bytes)));
                  SHA.Encode_Section_Entry
                    (Buf, 1, (Kind => RHA.Sec_Procmgr_Processes, Version => RHA.Section_Version_V1, Flags => 0,
                              Offset => Unsigned_64 (Off_Procs), Length => Unsigned_64 (Procs_Len)));
                  SHA.Encode_Section_Entry
                    (Buf, 2, (Kind => RHA.Sec_Procmgr_Roles, Version => RHA.Section_Version_V1, Flags => 0,
                              Offset => Unsigned_64 (Off_Roles), Length => Unsigned_64 (Roles_Len)));
                  RHA.Encode_Procmgr_Meta (Buf, Off_Meta, Meta);
                  for I in 1 .. P_Cnt loop
                     RHA.Encode_Process_Record (Buf, Off_Procs + (I - 1) * RHA.Process_Record_Bytes, Procs (I));
                  end loop;
                  for I in 1 .. R_Cnt loop
                     RHA.Encode_Role_Record (Buf, Off_Roles + (I - 1) * RHA.Role_Record_Bytes, Roles (I));
                  end loop;
                  SHA.Encode_Header (Buf, Hdr);
                  for I in 0 .. Total_Bytes - 1 loop
                     Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                  end loop;
                  SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy.all);
                  for I in SHA.Digest_Index loop
                     Hdr.Digest (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                  end loop;
                  SHA.Encode_Header (Buf, Hdr);

                  --  Round-trip decode + SHA-384 + SPARK Procmgr_State_Consistent verification.
                  Stage := 4;
                  SHA.Decode_Header (Buf, Dec_Hdr, Dec_St);
                  if Dec_St = SHA.Status_OK and then Dec_Hdr.Service_Kind = SHA.Service_Procmgr
                    and then Dec_Hdr.Total_Bytes = Unsigned_64 (Total_Bytes)
                  then
                     for I in 0 .. Total_Bytes - 1 loop
                        if I in SHA.Digest_Field_Offset .. SHA.Digest_Field_End then
                           Copy (SPARKNaCl.N32 (I)) := 0;
                        else
                           Copy (SPARKNaCl.N32 (I)) := SPARKNaCl.Byte (Buf (I));
                        end if;
                     end loop;
                     SPARKTLSCrypto.Hashing.SHA384.Hash (Dig, Copy.all);
                     for I in SHA.Digest_Index loop
                        Dec_Calc (I) := Unsigned_8 (Dig (SPARKNaCl.N32 (I)));
                     end loop;
                     if SHA.Digests_Equal (Dec_Hdr.Digest, Dec_Calc) then
                        SHA.Decode_And_Validate_Directory (Buf, Dec_Hdr, Dec_Dir, Dec_St);
                        if Dec_St = SHA.Status_OK then
                           RHA.Decode_Procmgr_Meta (Buf, Natural (Dec_Dir (0).Offset), Dec_Meta, Dec_M_OK);
                           Dec_PN := Natural'Min (Natural (Dec_Dir (1).Length) / RHA.Process_Record_Bytes, RHA.Max_Processes);
                           for I in 1 .. Dec_PN loop
                              declare
                                 OK_I : Boolean;
                              begin
                                 RHA.Decode_Process_Record
                                   (Buf, Natural (Dec_Dir (1).Offset) + (I - 1) * RHA.Process_Record_Bytes, Dec_P (I), OK_I);
                                 if not OK_I then Dec_All := False; end if;
                              end;
                           end loop;
                           Dec_RN := Natural'Min (Natural (Dec_Dir (2).Length) / RHA.Role_Record_Bytes, RHA.Max_Roles);
                           for I in 1 .. Dec_RN loop
                              declare
                                 OK_I : Boolean;
                              begin
                                 RHA.Decode_Role_Record
                                   (Buf, Natural (Dec_Dir (2).Offset) + (I - 1) * RHA.Role_Record_Bytes, Dec_R (I), OK_I);
                                 if not OK_I then Dec_All := False; end if;
                              end;
                           end loop;
                           if Dec_M_OK and then Dec_All
                             and then RHA.Procmgr_State_Consistent
                               (Dec_Meta, Dec_P (1 .. Dec_PN), Dec_R (1 .. Dec_RN))
                           then
                              Verified := True;
                           end if;
                        end if;
                     end if;
                  end if;
                  Free_Seq (Copy);
               end;
               Ignore_MO := MO.Unmap (Cap);
            end if;
            Ignore_Close := MO.Close (Cap);
         end if;
      end;

      if Verified then
         Warnings.Inform
           ("procmgr: HOTSWAP-001.6 self-export SHA-384 Root_Handoff_ABI verified (procs=" &
            Natural'Image (P_Cnt) & ", roles=" & Natural'Image (R_Cnt) & ", bytes=" &
            Natural'Image (Total_Bytes) & ")");
      end if;
      Send_Res (Verified);
   end handleVerifyProcmgrHandoff;

   procedure handleServiceSwitch (sender : Process_ID; msg : Message; Stage : Boolean := False) is
      Service_Bytes : constant Unsigned_64 := msg.words (1);
      Program_Bytes : constant Unsigned_64 := msg.words (2);
      Grace : constant Unsigned_64 := SR.Grace_Of (msg.words (3));
      Health : constant Unsigned_64 := SR.Health_Window_Of (msg.words (3));
      Loan : MO.Memory := MO.No_Memory;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      Ok : Boolean;

      procedure Refuse (Why : SR.Refusal; Detail : String := "") is
      begin
         Warnings.Warn ("procmgr: switch refused: " & SR.Refusal_Name (Why) &
                        (if Detail'Length > 0 then ": " & Detail else ""));
         sendReply (sender, REPLY_ERR, SR.Refusal'Enum_Rep (Why));
      end Refuse;
   begin
      if msg.tag.length /= SR.Request_Words
        or else (if Stage then not SR.Stage_Request_Valid (Service_Bytes, Program_Bytes, msg.words (3))
                 else not SR.Request_Valid (Service_Bytes, Program_Bytes, Grace, Health))
        or else launchIndex (sender) = 0
      then
         Refuse (SR.Malformed);
         return;
      end if;
      CuBit.Memory_Loans.Map_Offered
        (sender, Service_Bytes + Program_Bytes, False, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         Refuse (SR.Grant_Unavailable);
         return;
      end if;
      declare
         Service_Source : constant String (1 .. Natural (Service_Bytes)) with Import, Address => Mapped;
         Program_Source : constant String (1 .. Natural (Program_Bytes))
           with Import, Address => Mapped + Storage_Offset (Service_Bytes);
         Service : constant String (1 .. Natural (Service_Bytes)) := Service_Source;
         Program : constant String (1 .. Natural (Program_Bytes)) := Program_Source;
         Number : CCL.Configurations.Launch_Number := 0;
         Facts : SR.Authority_Facts;
         Verdict : SR.Decision;
         Launcher : Launch_State renames Launches.Values (launchIndex (sender));
      begin
         CuBit.Memory_Loans.Close_Mapped (Loan);

         --  First-class live kernel hot-swap (com.cubit-os.kernel) via
         --  CAP_KERNEL_UPGRADE: stages & verifies candidate ELF64 (+ optional
         --  FIPS 186-5 .cbsig) in-kernel, commits live SMP cutover, waits for
         --  Kernel_Swap_Generation to advance in the new kernel, confirms
         --  healthy (disarming hardware watchdog & reclaiming old kernel RAM),
         --  and replies SR.Switched directly from inside the new kernel!
         if Service = "com.cubit-os.kernel" then
            if Stage then
               Refuse (SR.Not_Replaceable, "com.cubit-os.kernel uses live hot-swap, not boot staging");
               return;
            end if;
            declare
               package KU renames CuBit.Handles.Kernel_Upgrades;
               package KU_ABI renames Kernel_Upgrade_ABI;
               use type KU_ABI.Outcome;
               Kernel_Path : constant String :=
                 (if Program'Length > 0 then Program
                  else "@system/storehouse/executables/base-kernel");
               Sig_Path : constant String := Kernel_Path & ".cbsig";
               Req_Stages : constant Boolean :=
                 admitLaunch (Launcher, Staging_Probe) in Staged | Staged_Switch_Off
                 and then (Program'Length = 0 or else launcherReads (Launcher, Program));
               Allow_Switch : constant Boolean :=
                 Staged_Launches_Allowed or else Launcher.Signed_Staged_Without_Switch;
               ELF_Bytes : Unsigned_64 := 0;
               Sig_Bytes : Unsigned_64 := 0;
               ELF_Buf   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
               Sig_Buf   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
               ELF_OK    : Boolean := False;
               Sig_OK    : Boolean := False;
               Stg_Res   : KU.Stage_Info;
               Com_Res   : KU.Commit_Info;
               Wait_Ms   : Unsigned_64 := 0;
               Landed    : Boolean := False;
               Aborted   : Boolean := False;
               K_Reply   : Message := NULL_MESSAGE;
               Ignore_U  : Unsigned_64;
               Ignore_O  : KU_ABI.Outcome;
               pragma Unreferenced (Ignore_U, Ignore_O);
            begin
               if not H.Valid (PH.Kernel_Upgrade_Authority) then
                  Refuse (SR.Not_Granted, "procmgr does not hold CAP_KERNEL_UPGRADE");
                  return;
               end if;
               if not Req_Stages then
                  Refuse (SR.Not_Granted, "com.cubit-os.kernel -> " & Kernel_Path);
                  return;
               end if;
               if not Allow_Switch then
                  Refuse (SR.Switch_Off, "com.cubit-os.kernel -> " & Kernel_Path);
                  return;
               end if;
               if SS.Active (Switch) or else Plan_Running then
                  Refuse (SR.Busy, "com.cubit-os.kernel");
                  return;
               end if;

               --  1. Read candidate kernel ELF into a CAP_MEMORY object
               ELF_Bytes := readFileFromFS (Kernel_Path, File_Request_Deadline_Ms);
               if ELF_Bytes < 64 or else ELF_Bytes > 16 * 1024 * 1024 then
                  Refuse ((if Program'Length > 0 then SR.Program_Unreadable else SR.Image_Unreadable),
                          "com.cubit-os.kernel -> " & Kernel_Path);
                  return;
               end if;
               CuBit.Memory_Loans.Create_Mapped ((ELF_Bytes + 4095) / 4096, ELF_Buf, ELF_OK);
               if not ELF_OK then
                  Refuse (SR.Busy, "out of memory staging kernel ELF");
                  return;
               end if;
               declare
                  subtype Raw_Bytes is Storage_Array (1 .. Storage_Offset (ELF_Bytes));
                  Src : constant Raw_Bytes with Import, Address => imageBuf;
                  Dst : Raw_Bytes with Import, Address => ELF_Buf.Base;
               begin
                  Dst := Src;
               end;

               --  2. Read optional detached FIPS 140-3 .cbsig envelope
               Sig_Bytes := readFileFromFS (Sig_Path, File_Request_Deadline_Ms);
               if Sig_Bytes >= 128 and then Sig_Bytes <= 8192 then
                  CuBit.Memory_Loans.Create_Mapped ((Sig_Bytes + 4095) / 4096, Sig_Buf, Sig_OK);
                  if Sig_OK then
                     declare
                        subtype Sig_Raw is Storage_Array (1 .. Storage_Offset (Sig_Bytes));
                        Src : constant Sig_Raw with Import, Address => imageBuf;
                        Dst : Sig_Raw with Import, Address => Sig_Buf.Base;
                     begin
                        Dst := Src;
                     end;
                  else
                     Sig_Bytes := 0;
                  end if;
               else
                  Sig_Bytes := 0;
               end if;

               --  3. Stage in-kernel (ELF64 + .note.cubit.hotswap + FIPS signature)
               Warnings.Inform ("procmgr: hot-swapping com.cubit-os.kernel from " & Kernel_Path &
                                " (" & Unsigned_64'Image (ELF_Bytes) & " B, sig=" &
                                Unsigned_64'Image (Sig_Bytes) & " B)");
               Stg_Res := KU.Stage
                 (Object    => PH.Kernel_Upgrade_Authority,
                  ELF_Mem   => ELF_Buf.Mem,
                  ELF_Bytes => ELF_Bytes,
                  Sig_Mem   => (if Sig_OK then Sig_Buf.Mem else MO.No_Memory),
                  Sig_Bytes => Sig_Bytes);
               CuBit.Memory_Loans.Close (ELF_Buf);
               if Sig_OK then
                  CuBit.Memory_Loans.Close (Sig_Buf);
               end if;

               if not Stg_Res.Answered or else Stg_Res.Outcome /= KU_ABI.OK then
                  declare
                     Why : constant SR.Refusal :=
                       (if not Stg_Res.Answered then SR.Busy
                        elsif Stg_Res.Outcome in KU_ABI.Bad_Signature | KU_ABI.Rollback_Refused then
                          SR.Unsigned_Refused
                        elsif Stg_Res.Outcome = KU_ABI.Bad_ELF then SR.Program_Unreadable
                        elsif Stg_Res.Outcome = KU_ABI.ABI_Incompatible then SR.Manifest_Changed
                        elsif Stg_Res.Outcome = KU_ABI.Not_Permitted then SR.Not_Granted
                        else SR.Busy);
                  begin
                     Refuse (Why, "kernel Stage failed (" &
                             KU_ABI.Outcome'Image (Stg_Res.Outcome) & ")");
                     return;
                  end;
               end if;

               --  4. Commit live cutover with hardware watchdog armed
               Com_Res := KU.Commit
                 (Object      => PH.Kernel_Upgrade_Authority,
                  Watchdog_Ms => Unsigned_64'Max (15_000, Health + 10_000));
               if not Com_Res.Answered or else Com_Res.Outcome /= KU_ABI.OK then
                  Ignore_O := KU.Abort_Stage (PH.Kernel_Upgrade_Authority);
                  Refuse (SR.Busy, "kernel Commit refused (" &
                          KU_ABI.Outcome'Image (Com_Res.Outcome) & ")");
                  return;
               end if;

               --  5. Wait for live cutover to complete in Kernel B (zero-syscall
               --     Facts_Page poll), detecting Layer-1 abort-back promptly.
               while Wait_Ms < Health loop
                  if CuBit.System_Facts.Kernel_Swap_Generation >= Com_Res.Target_Generation then
                     Landed := True;
                     exit;
                  end if;
                  Ignore_U := CuBit.Waits.Sleep_For (25);
                  Wait_Ms := Wait_Ms + 25;
                  if Wait_Ms >= 300 and then Wait_Ms mod 100 = 0 then
                     declare
                        QS : constant KU.Status_Info := KU.Query_Status (PH.Kernel_Upgrade_Authority);
                     begin
                        if QS.Answered
                          and then QS.Swap_Generation < Com_Res.Target_Generation
                          and then QS.Phase_Code <= 1
                        then
                           Aborted := True;
                           exit;
                        end if;
                     end;
                  end if;
               end loop;

               if not Landed then
                  Ignore_O := KU.Abort_Stage (PH.Kernel_Upgrade_Authority);
                  Warnings.Warn ("procmgr: com.cubit-os.kernel hot-swap " &
                                 (if Aborted then "aborted back (Layer-1)" else "timed out"));
                  K_Reply.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
                  K_Reply.words (0) := SR.Outcome'Enum_Rep (SR.Rolled_Back);
                  K_Reply.words (1) := SR.Health_Failure'Enum_Rep (SR.Start_Refused);
                  K_Reply.words (2) := 0;
                  Ignore_U := reply (sender, K_Reply);
                  return;
               end if;

               --  6. Now executing live inside the new kernel! Verify identity
               --     & status, then Confirm_Healthy to disarm Layer-3 watchdog
               --     and reclaim the previous kernel's physical RAM.
               declare
                  ID   : constant KU.Identity_Info := KU.Query_Identity (PH.Kernel_Upgrade_Authority);
                  Conf : constant KU.Confirm_Info  :=
                    KU.Confirm_Healthy (PH.Kernel_Upgrade_Authority, Com_Res.Target_Generation);
                  Maj  : constant Unsigned_64 := Shift_Right (ID.Version_Packed, 32) and 16#FFFF#;
                  Min  : constant Unsigned_64 := Shift_Right (ID.Version_Packed, 16) and 16#FFFF#;
                  Pat  : constant Unsigned_64 := ID.Version_Packed and 16#FFFF#;
               begin
                  Warnings.Inform
                    ("procmgr: com.cubit-os.kernel LIVE HOT-SWAP COMPLETE -> " &
                     Unsigned_64'Image (Maj) & "." & Unsigned_64'Image (Min) & "." &
                     Unsigned_64'Image (Pat) & " gen=" &
                     Unsigned_64'Image (Com_Res.Target_Generation) &
                     " confirm=" & KU_ABI.Outcome'Image (Conf.Outcome) &
                     (if Conf.Reclaimed then " reclaimed_bytes=" &
                        Unsigned_64'Image (Conf.Reclaimed_Bytes) else ""));
                  debugPrint
                    ("procmgr: com.cubit-os.kernel live hot-swap OK (gen" &
                     Unsigned_64'Image (Com_Res.Target_Generation) & ", confirmed)" & LF);
               end;

               K_Reply.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
               K_Reply.words (0) := SR.Outcome'Enum_Rep (SR.Switched);
               K_Reply.words (1) := SR.Health_Failure'Enum_Rep (SR.Healthy);
               K_Reply.words (2) := 0;
               Ignore_U := reply (sender, K_Reply);
               return;
            end;
         elsif Service = "radeon-gpu.drv" or else Service = "intel-gpu.drv" then
            if Stage then
               Refuse (SR.Not_Replaceable, Service & " uses live hot-swap, not boot staging");
               return;
            end if;
            declare
               use type SR.Signature_Verdict;
               package MO renames CuBit.Handles.Memory_Objects;
               Swap_Op : constant Unsigned_32 :=
                 (if Service = "intel-gpu.drv"
                  then SR.Handoff_Swap_Intel_GPU_Operation
                  else SR.Handoff_Swap_Radeon_GPU_Operation);
               Req_Stages : constant Boolean :=
                 admitLaunch (Launcher, Staging_Probe) in Staged | Staged_Switch_Off
                 and then (Program'Length = 0 or else launcherReads (Launcher, Program));
               Allow_Switch : constant Boolean :=
                 Staged_Launches_Allowed or else Launcher.Signed_Staged_Without_Switch;
               Sig_Verdict : SR.Signature_Verdict := SR.Unsigned;
               Sig_Detail  : String (1 .. 128) := [others => ' '];
               Sig_Det_Len : Natural := 0;
               ELF_Bytes   : Unsigned_64 := 0;
               ELF_Buf     : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
               ELF_OK      : Boolean := False;
               Desktop_Num : Natural := 0;
               Display_Num : Natural := 0;
               New_GPU_PID : Process_ID := No_Process;
               Final_PID   : Process_ID := No_Process;
               GPU_Ready   : Boolean := False;
               Rolled_Back : Boolean := False;
               Swap_Reply  : H.Reply := H.No_Reply;
               R_Reply     : Message := NULL_MESSAGE;
               Ignore_U    : Unsigned_64;
               Ignore_B    : Boolean;
               pragma Unreferenced (Ignore_U, Ignore_B);

               procedure Stop_Entry_Sync (Num : Natural; Role : Service_Role) is
                  PID   : Process_ID;
                  Known : Records.Index;
                  Dead  : Unsigned_64;
               begin
                  if Num = 0 then
                     return;
                  end if;
                  PID := Plan_PIDs (Num);
                  if PID = No_Process then
                     return;
                  end if;
                  Ignore_U := HC.Send_Control
                    (PID, CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
                     PH.Process_Root);
                  Dead := CuBit.Monotonic.Milliseconds + Unsigned_64'Max (Grace, 1_000);
                  while CuBit.Monotonic.Milliseconds < Dead loop
                     exit when Registered_Driver (Role) /= PID;
                     Ignore_U := CuBit.Waits.Sleep_For (10);
                  end loop;
                  if Registered_Driver (Role) = PID then
                     Known := Records.Find (PID);
                     if Known /= 0 and then Records.Values (Known).Valid then
                        Ignore_U := killProcess (PID, Records.Values (Known).Control);
                     end if;
                     Dead := CuBit.Monotonic.Milliseconds + 1_000;
                     while CuBit.Monotonic.Milliseconds < Dead loop
                        exit when Registered_Driver (Role) /= PID;
                        Ignore_U := CuBit.Waits.Sleep_For (10);
                     end loop;
                  end if;
                  Plan_PIDs (Num) := No_Process;
               end Stop_Entry_Sync;

               procedure Pump_Swap_IPC is
                  P_Sender   : Process_ID := No_Process;
                  P_Msg      : Message := NULL_MESSAGE;
                  P_Received : Boolean := False;
                  P_Route    : HA.Route;
                  Ignore_R   : Unsigned_64;
                  pragma Unreferenced (Ignore_R);
               begin
                  for Iter in 1 .. 16 loop
                     FRT.Poll_Request (P_Sender, P_Msg, P_Received);
                     exit when not P_Received;
                     if P_Sender /= No_Process then
                        P_Route := HA.Route_Of (P_Msg.authorityTag, P_Msg.tag.label);
                        if P_Route /= HA.Ordinary then
                           if LH.Is_Operation_Label (P_Msg.tag.label)
                             or else P_Msg.tag.label = LH.Session_Debug_Operation
                           then
                              answerHandle (P_Sender, LH.Not_A_Handle);
                           else
                              sendReply (P_Sender, REPLY_ERR, 0);
                           end if;
                        else
                           case P_Msg.tag.label is
                              when CuBit.Service_Publication_Catalog.Offer_Operation =>
                                 handleOfferPublication (P_Sender, P_Msg);
                              when CuBit.Process_Observer.List_Label =>
                                 handleProcessList (P_Sender, P_Msg);
                              when CuBit.App_Names.Describe_Operation =>
                                 handleAppDescribe (P_Sender, P_Msg);
                              when CuBit.Program_Descriptions.Description_Operation =>
                                 handleProgramDescription (P_Sender, P_Msg);
                              when CuBit.Result_Signatures.Signatures_Operation =>
                                 handleProgramSignatures (P_Sender, P_Msg);
                              when LI.Await_Request =>
                                 if P_Msg.authorityTag = LI.Introducer_Tag then
                                    handleAwaitIntroduction (P_Sender, P_Msg);
                                 else
                                    sendReply (P_Sender, REPLY_ERR, 0);
                                 end if;
                              when LI.Refresh_Desktop_Request =>
                                 if P_Msg.authorityTag = LI.Introducer_Tag then
                                    Ignore_R := reply (P_Sender, lateAnswer (LI.Withdrawn));
                                 else
                                    sendReply (P_Sender, REPLY_ERR, 0);
                                 end if;
                              when LI.Refresh_Wifi_Request =>
                                 if P_Msg.authorityTag = LI.Introducer_Tag then
                                    handleRefreshWifi (P_Sender, P_Msg);
                                 else
                                    sendReply (P_Sender, REPLY_ERR, 0);
                                 end if;
                              when LI.Refresh_Bluetooth_Request =>
                                 if P_Msg.authorityTag = LI.Introducer_Tag then
                                    handleRefreshBluetooth (P_Sender, P_Msg);
                                 else
                                    sendReply (P_Sender, REPLY_ERR, 0);
                                 end if;
                              when others =>
                                 sendReply (P_Sender, REPLY_ERR, 0);
                           end case;
                        end if;
                        FRT.Drain_Carried_Handles (P_Sender, 4);
                     end if;
                  end loop;
               end Pump_Swap_IPC;

               procedure Restart_Entry (Num : Natural; Wait_Role : Service_Role; Wait_Ms : Unsigned_64) is
                  Waits : Awaited_Access;
                  Dead  : Unsigned_64;
               begin
                  if Num = 0 then
                     return;
                  end if;
                  launchPlanEntry (Num, False, Waits);
                  if Waits /= null then
                     Free (Waits);
                  end if;
                  if Wait_Ms > 0 and then Plan_PIDs (Num) /= No_Process then
                     Dead := CuBit.Monotonic.Milliseconds + Wait_Ms;
                     while CuBit.Monotonic.Milliseconds < Dead loop
                        Pump_Swap_IPC;
                        exit when Registered_Driver (Wait_Role) = Plan_PIDs (Num);
                        Ignore_U := CuBit.Waits.Sleep_For (10);
                     end loop;
                     Pump_Swap_IPC;
                  end if;
               end Restart_Entry;
            begin
               if not H.Valid (PH.Device_Manager) then
                  Refuse (SR.Not_Granted, "devmgr endpoint unavailable");
                  return;
               end if;
               if not Req_Stages then
                  Refuse (SR.Not_Granted, Service & " -> " & Program);
                  return;
               end if;
               if not Allow_Switch then
                  Refuse (SR.Switch_Off, Service & " (turn on Allow app replacement in Desktop)");
                  return;
               end if;
               if SS.Active (Switch) or else Plan_Running then
                  Refuse (SR.Busy, Service);
                  return;
               end if;

               if Program'Length > 0 then
                  loadTrustList;
                  ELF_Bytes := readFileFromFS (Program, File_Request_Deadline_Ms);
                  if ELF_Bytes < 64 or else ELF_Bytes > Unsigned_64 (Natural'Last / 4) then
                     Refuse (SR.Program_Unreadable, Service & " -> " & Program);
                     return;
                  end if;
                  declare
                     Sig_Fail : CuBit.Launch_Arguments.Launch_Failure;
                  begin
                     verifyProgramInBuffer
                       (ELF_Bytes, Is_Service => True, Verdict => Sig_Verdict,
                        Sig_Failure => Sig_Fail,
                        Detail_Text => Sig_Detail, Detail_Len => Sig_Det_Len);
                  end;
                  if Sig_Verdict /= SR.Signed_Valid then
                     Refuse (SR.Unsigned_Refused,
                             Service & " (SIGN-001: " & Sig_Detail (1 .. Sig_Det_Len) & ")");
                     return;
                  end if;
                  CuBit.Memory_Loans.Create_Mapped ((ELF_Bytes + 4095) / 4096, ELF_Buf, ELF_OK);
                  if not ELF_OK then
                     Refuse (SR.Busy, "out of memory staging " & Service & " ELF");
                     return;
                  end if;
                  declare
                     type Byte_Arr is array (1 .. Natural (ELF_Bytes)) of Unsigned_8;
                     Src : Byte_Arr with Import, Address => imageBuf;
                     Dst : Byte_Arr with Import, Address => ELF_Buf.Base;
                  begin
                     Dst := Src;
                  end;
               end if;

               for N in 1 .. Startup_Plan.Plan.Launch_Count loop
                  declare
                     E : CCL.Configurations.Executable_Text renames Startup_Plan.Plan.Launches (N).Executable;
                  begin
                     if E.Data (1 .. E.Length) = "desktop.svc" then
                        Desktop_Num := N;
                     elsif E.Data (1 .. E.Length) = "display.svc" then
                        Display_Num := N;
                     end if;
                  end;
               end loop;

               --  Save caller's reply capability BEFORE Pump_Swap_IPC calls
               --  FRT.Poll_Request (Receive_Request overwrites the thread's
               --  implicit current reply slot, which previously caused the final
               --  reply(sender, R_Reply) to miss the caller -> refused Malformed).
               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     if ELF_OK then
                        CuBit.Memory_Loans.Close (ELF_Buf);
                     end if;
                     Refuse (SR.Busy, Service & " reply could not be kept");
                     return;
                  end if;
                  Swap_Reply := Saved.Handle;
               end;

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     if ELF_OK then
                        CuBit.Memory_Loans.Close (ELF_Buf);
                     end if;
                     Refuse (SR.Busy, Service & " reply could not be kept");
                     return;
                  end if;
                  Swap_Reply := Saved.Handle;
               end;

               Warnings.Inform ("procmgr: live hot-swap " & Service & " -> " &
                                (if Program'Length = 0 then "boot image" else Program) &
                                " (exporting desktop.svc capsule, stopping desktop.svc + display.svc)");
               --  HOTSWAP-001.4: Export desktop.svc's SHA-384 compositor capsule
               --  (window positions, geometry, z-order, workspaces) before stop so
               --  the restarted desktop.svc adopts it seamlessly after GPU swap.
               if Desktop_Num /= 0 and then Plan_PIDs (Desktop_Num) /= No_Process then
                  declare
                     package SHA renames Service_Handoff_ABI;
                     use type Memory_Object_ABI.Outcome;
                     Svc_Ep     : constant H.Endpoint := mailboxOf (Plan_PIDs (Desktop_Num));
                     No_Handles : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                     Exp_Req    : Message := NULL_MESSAGE;
                     Exp_Res    : HIPC.Call_Result;
                     Acc        : HIPC.Accepted_Memory;
                  begin
                     Release_Switch_Handoff_Capsule;
                     if H.Valid (Svc_Ep) then
                        Exp_Req.tag := (label => SHA.Op_Handoff_Export, length => 1,
                                        protocol => 0, ipc => <>, reserved => 0);
                        Exp_Req.words (0) := 1;
                        Exp_Res := HIPC.Call_With
                          (Svc_Ep, Exp_Req, CuBit.Monotonic.Milliseconds + 5_000, No_Handles, 1);
                        if Exp_Res.Answered and then Exp_Res.Tag.label = REPLY_OK
                          and then Exp_Res.Received.Count = 1
                        then
                           Acc := HIPC.Accept_Memory (HIPC.Carried_At (Exp_Res.Received, 1));
                           if Acc.OK then
                              if MO.Adopt (Acc.Value) = Memory_Object_ABI.Done then
                                 Switch_Handoff_Capsule   := Acc.Value;
                                 Switch_Handoff_Cap_Bytes := Exp_Req.words (0);
                                 Switch_Handoff_Role      := DRIVER_DESKTOP;
                                 Warnings.Inform
                                   ("procmgr: " & Service & " swap: exported desktop.svc SHA-384 capsule (" &
                                    Unsigned_64'Image (Switch_Handoff_Cap_Bytes) & " B, windows=" &
                                    Unsigned_64'Image (Exp_Req.words (1)) & ")");
                              else
                                 declare
                                    Ignore_C : constant Boolean := MO.Close (Acc.Value);
                                    pragma Unreferenced (Ignore_C);
                                 begin
                                    null;
                                 end;
                              end if;
                           end if;
                        end if;
                     end if;
                  end;
               end if;
               Stop_Entry_Sync (Desktop_Num, DRIVER_DESKTOP);
               Stop_Entry_Sync (Display_Num, DRIVER_DISPLAY);

               declare
                  Swap_Req   : Message := NULL_MESSAGE;
                  No_Handles : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                  Res        : HIPC.Call_Result;
               begin
                  Swap_Req.tag := (label => Swap_Op,
                                   length => 2, protocol => 0, ipc => <>, reserved => 0);
                  Swap_Req.words (0) := ELF_Bytes;
                  Swap_Req.words (1) := Grace;
                  if ELF_OK then
                     Res := HIPC.Call_With
                       (PH.Device_Manager, Swap_Req, CuBit.Monotonic.Milliseconds + 15_000,
                        [1 => HIPC.Copied (MO.Copy (ELF_Buf.Mem, H.Read_Only))], 0);
                     CuBit.Memory_Loans.Close (ELF_Buf);
                  else
                     Res := HIPC.Call_With
                       (PH.Device_Manager, Swap_Req, CuBit.Monotonic.Milliseconds + 15_000,
                        No_Handles, 0);
                  end if;
                  if Res.Answered and then Res.Tag.label = REPLY_OK then
                     New_GPU_PID := From_Word (Swap_Req.words (0));
                  end if;
               end;

               if New_GPU_PID /= No_Process then
                  declare
                     Dead : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + Health;
                  begin
                     while CuBit.Monotonic.Milliseconds < Dead loop
                        if Registered_Driver (DRIVER_GPU) = New_GPU_PID then
                           GPU_Ready := True;
                           Final_PID := New_GPU_PID;
                           exit;
                        end if;
                        Ignore_U := CuBit.Waits.Sleep_For (15);
                     end loop;
                  end;
               end if;

               if not GPU_Ready and then Program'Length > 0 then
                  Warnings.Warn ("procmgr: live " & Service & " failed health window; rolling back to boot image");
                  Rolled_Back := True;
                  declare
                     RB_Req     : Message := NULL_MESSAGE;
                     No_Handles : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                     RB_Res     : HIPC.Call_Result;
                     RB_PID     : Process_ID := No_Process;
                     Dead       : Unsigned_64;
                  begin
                     RB_Req.tag := (label => Swap_Op,
                                    length => 2, protocol => 0, ipc => <>, reserved => 0);
                     RB_Req.words (0) := 0;
                     RB_Req.words (1) := Grace;
                     RB_Res := HIPC.Call_With
                       (PH.Device_Manager, RB_Req, CuBit.Monotonic.Milliseconds + 15_000,
                        No_Handles, 0);
                     if RB_Res.Answered and then RB_Res.Tag.label = REPLY_OK then
                        RB_PID := From_Word (RB_Req.words (0));
                        Dead := CuBit.Monotonic.Milliseconds + 8_000;
                        while RB_PID /= No_Process and then CuBit.Monotonic.Milliseconds < Dead loop
                           if Registered_Driver (DRIVER_GPU) = RB_PID then
                              Final_PID := RB_PID;
                              exit;
                           end if;
                           Ignore_U := CuBit.Waits.Sleep_For (15);
                        end loop;
                     end if;
                  end;
               end if;

               Restart_Entry (Display_Num, DRIVER_DISPLAY, 5_000);
               Restart_Entry (Desktop_Num, DRIVER_DESKTOP, 5_000);
               if Desktop_Num /= 0 and then Plan_PIDs (Desktop_Num) /= No_Process
                 and then Registered_Driver (DRIVER_DESKTOP) = Plan_PIDs (Desktop_Num)
                 and then Switch_Handoff_Role = DRIVER_DESKTOP
                 and then MO.Valid (Switch_Handoff_Capsule)
               then
                  declare
                     package SHA renames Service_Handoff_ABI;
                     Svc_Ep  : constant H.Endpoint := mailboxOf (Plan_PIDs (Desktop_Num));
                     Adp_Req : Message := NULL_MESSAGE;
                     Adp_Res : HIPC.Call_Result;
                  begin
                     if H.Valid (Svc_Ep) then
                        Adp_Req.tag := (label => SHA.Op_Handoff_Adopt, length => 1,
                                        protocol => 0, ipc => <>, reserved => 0);
                        Adp_Req.words (0) := Switch_Handoff_Cap_Bytes;
                        Adp_Res := HIPC.Call_With
                          (Svc_Ep, Adp_Req, CuBit.Monotonic.Milliseconds + 5_000,
                           [1 => HIPC.Copied (MO.Copy (Switch_Handoff_Capsule, H.Read_Only))], 0);
                        if Adp_Res.Answered and then Adp_Res.Tag.label = REPLY_OK then
                           Warnings.Inform
                             ("procmgr: " & Service & " swap: desktop.svc adopted SHA-384 capsule (windows=" &
                              Unsigned_64'Image (Adp_Req.words (0)) & ")");
                        end if;
                     end if;
                  end;
               end if;
               Release_Switch_Handoff_Capsule;
               --  Deliver the new desktop.svc endpoint to devmgr (so input
               --  drivers reconnect immediately) and allow GUI clients to
               --  refresh their desktop handle now that capsule adopt is done.
               if Desktop_Num /= 0 and then Plan_PIDs (Desktop_Num) /= No_Process
                 and then Registered_Driver (DRIVER_DESKTOP) = Plan_PIDs (Desktop_Num)
               then
                  Introduce_When_Registered (DRIVER_DESKTOP) := False;
                  introduceAll (DRIVER_DESKTOP, providerFor (DRIVER_DESKTOP));
               end if;
               Warnings.Inform ("procmgr: live " & Service & " swap " &
                                (if GPU_Ready then "COMPLETE pid=" & Image (New_GPU_PID)
                                 else "ROLLED BACK"));

               R_Reply.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
               R_Reply.words (0) := SR.Outcome'Enum_Rep
                 (if GPU_Ready then SR.Switched
                  elsif Rolled_Back then SR.Rolled_Back
                  else SR.Rollback_Failed);
               R_Reply.words (1) := SR.Health_Failure'Enum_Rep
                 (if GPU_Ready then SR.Healthy else SR.Not_Registered);
               R_Reply.words (2) := To_Word (Final_PID);
               if H.Valid (Swap_Reply) then
                  Ignore_B := HIPC.Answer (Swap_Reply, R_Reply);
               end if;
               return;
            end;
         elsif Service = "wifi.svc" then
            if Stage then
               Refuse (SR.Not_Replaceable, Service & " uses live hot-swap, not boot staging");
               return;
            end if;
            declare
               use type SR.Signature_Verdict;
               package MO renames CuBit.Handles.Memory_Objects;
               Req_Stages : constant Boolean :=
                 admitLaunch (Launcher, Staging_Probe) in Staged | Staged_Switch_Off
                 and then (Program'Length = 0 or else launcherReads (Launcher, Program));
               Allow_Switch : constant Boolean :=
                 Staged_Launches_Allowed or else Launcher.Signed_Staged_Without_Switch;
               Sig_Verdict : SR.Signature_Verdict := SR.Unsigned;
               Sig_Detail  : String (1 .. 128) := [others => ' '];
               Sig_Det_Len : Natural := 0;
               ELF_Bytes   : Unsigned_64 := 0;
               ELF_Buf     : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
               ELF_OK      : Boolean := False;
               Swap_Msg    : Message := NULL_MESSAGE;
               Swap_Res    : HIPC.Call_Result;
               New_PID     : Process_ID := No_Process;
               Final_PID   : Process_ID := No_Process;
               Healthy_OK  : Boolean := False;
               Rolled_Back : Boolean := False;
               Swap_Reply  : H.Reply := H.No_Reply;
               R_Reply     : Message := NULL_MESSAGE;
               Ignore_Ep   : H.Endpoint;
               Ignore_U    : Unsigned_64;
               Ignore_B    : Boolean;
               pragma Unreferenced (Ignore_Ep, Ignore_U, Ignore_B);
            begin
               if not H.Valid (PH.Device_Manager) then
                  Refuse (SR.Not_Granted, "devmgr endpoint unavailable");
                  return;
               end if;
               if not Req_Stages then
                  Refuse (SR.Not_Granted, Service & " -> " & Program);
                  return;
               end if;
               if not Allow_Switch then
                  Refuse (SR.Switch_Off, Service & " (turn on Allow app replacement in Desktop)");
                  return;
               end if;
               if SS.Active (Switch) or else Plan_Running then
                  Refuse (SR.Busy, Service);
                  return;
               end if;

               if Program'Length > 0 then
                  loadTrustList;
                  ELF_Bytes := readFileFromFS (Program, File_Request_Deadline_Ms);
                  if ELF_Bytes < 64 or else ELF_Bytes > Unsigned_64 (Natural'Last / 4) then
                     Refuse (SR.Program_Unreadable, Service & " -> " & Program);
                     return;
                  end if;
                  declare
                     Sig_Fail : CuBit.Launch_Arguments.Launch_Failure;
                  begin
                     verifyProgramInBuffer
                       (ELF_Bytes, Is_Service => True, Verdict => Sig_Verdict,
                        Sig_Failure => Sig_Fail,
                        Detail_Text => Sig_Detail, Detail_Len => Sig_Det_Len);
                  end;
                  if Sig_Verdict /= SR.Signed_Valid then
                     Refuse (SR.Unsigned_Refused,
                             Service & " (SIGN-001: " & Sig_Detail (1 .. Sig_Det_Len) & ")");
                     return;
                  end if;
                  CuBit.Memory_Loans.Create_Mapped ((ELF_Bytes + 4095) / 4096, ELF_Buf, ELF_OK);
                  if not ELF_OK then
                     Refuse (SR.Busy, "out of memory staging wifi.svc ELF");
                     return;
                  end if;
                  declare
                     type Byte_Arr is array (1 .. Natural (ELF_Bytes)) of Unsigned_8;
                     Src : Byte_Arr with Import, Address => imageBuf;
                     Dst : Byte_Arr with Import, Address => ELF_Buf.Base;
                  begin
                     Dst := Src;
                  end;
               end if;

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     if ELF_OK then
                        CuBit.Memory_Loans.Close (ELF_Buf);
                     end if;
                     Refuse (SR.Busy, Service & " reply could not be kept");
                     return;
                  end if;
                  Swap_Reply := Saved.Handle;
               end;

               Warnings.Inform ("procmgr: live hot-swap wifi.svc -> " &
                                (if Program'Length = 0 then "boot image" else Program));
               Swap_Msg.tag := (label => SR.Handoff_Swap_Wifi_Operation, length => 1,
                                protocol => 0, ipc => <>, reserved => 0);
               Swap_Msg.words (0) := ELF_Bytes;
               if ELF_OK then
                  Swap_Res := HIPC.Call_With
                    (PH.Device_Manager, Swap_Msg, CuBit.Monotonic.Milliseconds + 15_000,
                     [1 => HIPC.Copied (MO.Copy (ELF_Buf.Mem, H.Read_Only))], 0);
                  CuBit.Memory_Loans.Close (ELF_Buf);
               else
                  declare
                     No_H : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                  begin
                     Swap_Res := HIPC.Call_With
                       (PH.Device_Manager, Swap_Msg, CuBit.Monotonic.Milliseconds + 15_000,
                        No_H, 0);
                  end;
               end if;

               if Swap_Res.Answered and then Swap_Res.Tag.label = REPLY_OK then
                  New_PID := From_Word (Swap_Msg.words (0));
                  Final_PID := New_PID;
                  declare
                     Check_End : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + Health;
                  begin
                     Healthy_OK := New_PID /= No_Process;
                     while Healthy_OK and then CuBit.Monotonic.Milliseconds < Check_End loop
                        if Registered_Driver (DRIVER_WIFI) /= New_PID then
                           Healthy_OK := False;
                           exit;
                        end if;
                        Ignore_U := CuBit.Waits.Sleep_For (25);
                     end loop;
                  end;
               end if;

               if not Healthy_OK and then Program'Length > 0 then
                  Warnings.Warn ("procmgr: wifi.svc live swap unhealthy; rolling back to boot image");
                  declare
                     RB_Msg : Message := NULL_MESSAGE;
                     RB_Res : HIPC.Call_Result;
                     No_H   : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                  begin
                     RB_Msg.tag := (label => SR.Handoff_Swap_Wifi_Operation, length => 1,
                                    protocol => 0, ipc => <>, reserved => 0);
                     RB_Msg.words (0) := 0;
                     RB_Res := HIPC.Call_With
                       (PH.Device_Manager, RB_Msg, CuBit.Monotonic.Milliseconds + 15_000, No_H, 0);
                     if RB_Res.Answered and then RB_Res.Tag.label = REPLY_OK then
                        Final_PID := From_Word (RB_Msg.words (0));
                        Rolled_Back := Final_PID /= No_Process;
                     end if;
                  end;
               end if;

               --  Refresh procmgr's cached DRIVER_WIFI provider immediately.
               Ignore_Ep := providerFor (DRIVER_WIFI);

               R_Reply.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
               R_Reply.words (0) := SR.Outcome'Enum_Rep
                 (if Healthy_OK then SR.Switched
                  elsif Rolled_Back then SR.Rolled_Back
                  else SR.Rollback_Failed);
               R_Reply.words (1) := SR.Health_Failure'Enum_Rep
                 (if Healthy_OK then SR.Healthy else SR.Exited_Early);
               R_Reply.words (2) := To_Word (Final_PID);
               if H.Valid (Swap_Reply) then
                  Ignore_B := HIPC.Answer (Swap_Reply, R_Reply);
               end if;
               return;
            end;
         elsif Service = "rtw89.drv" or else Service = "igc.drv" then
            if Stage then
               Refuse (SR.Not_Replaceable, Service & " uses live hot-swap, not boot staging");
               return;
            end if;
            declare
               use type SR.Signature_Verdict;
               package MO renames CuBit.Handles.Memory_Objects;
               Req_Stages : constant Boolean :=
                 admitLaunch (Launcher, Staging_Probe) in Staged | Staged_Switch_Off
                 and then (Program'Length = 0 or else launcherReads (Launcher, Program));
               Allow_Switch : constant Boolean :=
                 Staged_Launches_Allowed or else Launcher.Signed_Staged_Without_Switch;
               Sig_Verdict : SR.Signature_Verdict := SR.Unsigned;
               Sig_Detail  : String (1 .. 128) := [others => ' '];
               Sig_Det_Len : Natural := 0;
               ELF_Bytes   : Unsigned_64 := 0;
               ELF_Buf     : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
               ELF_OK      : Boolean := False;
               Name_Words  : SR.Driver_Name_Words := [others => 0];
               Name_OK     : Boolean := False;
               Swap_Msg    : Message := NULL_MESSAGE;
               Swap_Res    : HIPC.Call_Result;
               New_PID     : Process_ID := No_Process;
               Final_PID   : Process_ID := No_Process;
               Swapped_OK  : Boolean := False;
               Rolled_Back : Boolean := False;
               Swap_Reply  : H.Reply := H.No_Reply;
               R_Reply     : Message := NULL_MESSAGE;
               Ignore_U    : Unsigned_64;
               Ignore_B    : Boolean;
               pragma Unreferenced (Ignore_U, Ignore_B);
            begin
               if not H.Valid (PH.Device_Manager) then
                  Refuse (SR.Not_Granted, "devmgr endpoint unavailable");
                  return;
               end if;
               if not Req_Stages then
                  Refuse (SR.Not_Granted, Service & " -> " & Program);
                  return;
               end if;
               if not Allow_Switch then
                  Refuse (SR.Switch_Off, Service & " (turn on Allow app replacement in Desktop)");
                  return;
               end if;
               if SS.Active (Switch) or else Plan_Running then
                  Refuse (SR.Busy, Service);
                  return;
               end if;
               SR.Pack_Driver_Name (Service, Name_Words, Name_OK);
               if not Name_OK then
                  Refuse (SR.Malformed, Service);
                  return;
               end if;

               if Program'Length > 0 then
                  loadTrustList;
                  ELF_Bytes := readFileFromFS (Program, File_Request_Deadline_Ms);
                  if ELF_Bytes < 64 or else ELF_Bytes > Unsigned_64 (Natural'Last / 4) then
                     Refuse (SR.Program_Unreadable, Service & " -> " & Program);
                     return;
                  end if;
                  declare
                     Sig_Fail : CuBit.Launch_Arguments.Launch_Failure;
                  begin
                     verifyProgramInBuffer
                       (ELF_Bytes, Is_Service => True, Verdict => Sig_Verdict,
                        Sig_Failure => Sig_Fail,
                        Detail_Text => Sig_Detail, Detail_Len => Sig_Det_Len);
                  end;
                  if Sig_Verdict /= SR.Signed_Valid then
                     Refuse (SR.Unsigned_Refused,
                             Service & " (SIGN-001: " & Sig_Detail (1 .. Sig_Det_Len) & ")");
                     return;
                  end if;
                  CuBit.Memory_Loans.Create_Mapped ((ELF_Bytes + 4095) / 4096, ELF_Buf, ELF_OK);
                  if not ELF_OK then
                     Refuse (SR.Busy, "out of memory staging " & Service & " ELF");
                     return;
                  end if;
                  declare
                     type Byte_Arr is array (1 .. Natural (ELF_Bytes)) of Unsigned_8;
                     Src : Byte_Arr with Import, Address => imageBuf;
                     Dst : Byte_Arr with Import, Address => ELF_Buf.Base;
                  begin
                     Dst := Src;
                  end;
               end if;

               declare
                  Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               begin
                  if not Saved.Saved then
                     if ELF_OK then
                        CuBit.Memory_Loans.Close (ELF_Buf);
                     end if;
                     Refuse (SR.Busy, Service & " reply could not be kept");
                     return;
                  end if;
                  Swap_Reply := Saved.Handle;
               end;

               Warnings.Inform ("procmgr: live hot-swap " & Service & " -> " &
                                (if Program'Length = 0 then "boot image" else Program));
               Swap_Msg.tag := (label => SR.Handoff_Swap_Generic_PCI_Operation, length => 4,
                                protocol => 0, ipc => <>, reserved => 0);
               Swap_Msg.words := [0 => ELF_Bytes, 1 => Name_Words (1),
                                  2 => Name_Words (2), 3 => Name_Words (3)];
               if ELF_OK then
                  Swap_Res := HIPC.Call_With
                    (PH.Device_Manager, Swap_Msg, CuBit.Monotonic.Milliseconds + 20_000,
                     [1 => HIPC.Copied (MO.Copy (ELF_Buf.Mem, H.Read_Only))], 0);
                  CuBit.Memory_Loans.Close (ELF_Buf);
               else
                  declare
                     No_H : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                  begin
                     Swap_Res := HIPC.Call_With
                       (PH.Device_Manager, Swap_Msg, CuBit.Monotonic.Milliseconds + 20_000,
                        No_H, 0);
                  end;
               end if;

               if Swap_Res.Answered and then Swap_Res.Tag.label = REPLY_OK then
                  New_PID := From_Word (Swap_Msg.words (0));
                  Final_PID := New_PID;
                  Swapped_OK := New_PID /= No_Process;
               end if;

               if not Swapped_OK and then Program'Length > 0 then
                  Warnings.Warn ("procmgr: " & Service & " live swap failed; rolling back to boot image");
                  declare
                     RB_Msg : Message := NULL_MESSAGE;
                     RB_Res : HIPC.Call_Result;
                     No_H   : constant HIPC.Sent_Handles (1 .. 0) := [others => <>];
                  begin
                     RB_Msg.tag := (label => SR.Handoff_Swap_Generic_PCI_Operation, length => 4,
                                    protocol => 0, ipc => <>, reserved => 0);
                     RB_Msg.words := [0 => 0, 1 => Name_Words (1),
                                      2 => Name_Words (2), 3 => Name_Words (3)];
                     RB_Res := HIPC.Call_With
                       (PH.Device_Manager, RB_Msg, CuBit.Monotonic.Milliseconds + 20_000, No_H, 0);
                     if RB_Res.Answered and then RB_Res.Tag.label = REPLY_OK then
                        Final_PID := From_Word (RB_Msg.words (0));
                        Rolled_Back := Final_PID /= No_Process;
                     end if;
                  end;
               end if;

               R_Reply.tag := (label => REPLY_OK, length => 3, protocol => 0, ipc => <>, reserved => 0);
               R_Reply.words (0) := SR.Outcome'Enum_Rep
                 (if Swapped_OK then SR.Switched
                  elsif Rolled_Back then SR.Rolled_Back
                  else SR.Rollback_Failed);
               R_Reply.words (1) := SR.Health_Failure'Enum_Rep
                 (if Swapped_OK then SR.Healthy else SR.Start_Refused);
               R_Reply.words (2) := To_Word (Final_PID);
               if H.Valid (Swap_Reply) then
                  Ignore_B := HIPC.Answer (Swap_Reply, R_Reply);
               end if;
               return;
            end;
         end if;

         for N in 1 .. Startup_Plan.Plan.Launch_Count loop
            declare
               E : CCL.Configurations.Executable_Text renames Startup_Plan.Plan.Launches (N).Executable;
            begin
               if E.Data (1 .. E.Length) = Service then
                  Number := N;
               end if;
            end;
         end loop;
         Facts.Entry_Known := Number /= 0;
         --  Every startup-plan service (At_Startup, non-Per_Device) is live-replaceable.
         Facts.Entry_Replaceable := Number /= 0 and then CCL.Configurations."="
           (Startup_Plan.Plan.Launches (Positive'Max (1, Number)).Mode,
            CCL.Configurations.At_Startup);
         --  The requester stages the program (as for a staged app); a switch
         --  back to the image needs a staging directory of its own.
         Facts.Requester_Stages :=
           admitLaunch (Launcher, Staging_Probe) in Staged | Staged_Switch_Off
           and then (Program'Length = 0 or else launcherReads (Launcher, Program));
         Facts.Switch_On :=
           Staged_Launches_Allowed or else Launcher.Signed_Staged_Without_Switch;
         Facts.In_Progress := SS.Active (Switch) or else Plan_Running;

         --  SIGN-001: verify the target program's cryptographic signature,
         --  builder CA chain, revocation status, and manifest scope BEFORE
         --  admitting the switch (and only after entry/requester/switch pass
         --  so an unauthorized caller cannot drive filesystem reads).
         declare
            use type SR.Signature_Verdict;
            type Fingerprint_Access is access Manifest_Fingerprints.Bytes;
            procedure Release is new Ada.Unchecked_Deallocation
              (Manifest_Fingerprints.Bytes, Fingerprint_Access);
            Image_Print : Fingerprint_Access := null;
            Program_Print : Fingerprint_Access := null;
            Image_Length, Program_Length : Manifest_Fingerprints.Fingerprint_Length := 0;
            Image_Readable : Boolean := False;
            Program_Readable : Boolean := False;
            Sig_Detail : String (1 .. 128) := [others => ' '];
            Sig_Detail_Len : Natural := 0;
            Has_Switch_Digest : Boolean := False;
            Switch_Digest : Storehouse.Digest := [others => 0];
            Pre_OK : constant Boolean :=
              Facts.Entry_Known
              and then (Stage or else Facts.Entry_Replaceable)
              and then Facts.Requester_Stages
              and then Facts.Switch_On
              and then (Stage or else not Facts.In_Progress);
            Target_Size : Unsigned_64 := 0;
         begin
            Facts.Signature := SR.Unsigned;
            if Pre_OK then
               --  Refresh trust-list (including any newly enrolled
               --  @system/trust/local-builders) before reading the program
               --  into imageBuf so zero-reboot local builder keys work live.
               loadTrustList;
               Target_Size := readFileFromFS
                 ((if Program'Length > 0 then Program else Service), File_Request_Deadline_Ms);
               if Target_Size < 64 or else Target_Size > Unsigned_64 (Natural'Last / 4) then
                  Refuse ((if Program'Length > 0 then SR.Program_Unreadable else SR.Image_Unreadable),
                          Service & " -> " & (if Program'Length = 0 then "its image" else Program));
                  return;
               end if;
               declare
                  Switch_Sig_Fail : CuBit.Launch_Arguments.Launch_Failure;
               begin
                  verifyProgramInBuffer
                    (Target_Size, Is_Service => True, Verdict => Facts.Signature,
                     Sig_Failure => Switch_Sig_Fail,
                     Detail_Text => Sig_Detail, Detail_Len => Sig_Detail_Len);
               end;
               if Program'Length > 0 and then Facts.Signature = SR.Signed_Valid then
                  Program_Print := new Manifest_Fingerprints.Bytes
                    (1 .. Manifest_Fingerprints.Maximum_Fingerprint_Bytes);
                  declare
                     use type Manifest_Fingerprints.Reading;
                     Bytes : constant Storehouse.Byte_Array (1 .. Natural (Target_Size))
                       with Import, Address => imageBuf;
                     Elf : Manifest_Fingerprints.Bytes (1 .. Natural (Target_Size))
                       with Import, Address => imageBuf;
                     MF_Res : Manifest_Fingerprints.Reading;
                  begin
                     Switch_Digest := Storehouse.Hashing.Of_Bytes (Bytes);
                     Has_Switch_Digest := True;
                     Manifest_Fingerprints.Fingerprint (Elf, Program_Print.all, Program_Length, MF_Res);
                     Program_Readable := MF_Res = Manifest_Fingerprints.Read;
                  end;
               end if;
            end if;

            Verdict := (if Stage then SR.Authorize_For_Boot (Facts) else SR.Authorize (Facts));
            if not Verdict.Admitted then
               if Program_Print /= null then Release (Program_Print); end if;
               Refuse (Verdict.Why, Service & " -> " & (if Program'Length = 0 then "its image" else Program) &
                       (if Verdict.Why = SR.Switch_Off
                        then " (turn on Allow app replacement in the Desktop's status panel)"
                        elsif Verdict.Why = SR.Unsigned_Refused and then Sig_Detail_Len > 0
                        then " (SIGN-001: " & Sig_Detail (1 .. Sig_Detail_Len) & ")"
                        else ""));
               return;
            end if;
            --  The content: the program's manifest must be the image's.
            if Program'Length > 0 then
               Image_Print := new Manifest_Fingerprints.Bytes
                 (1 .. Manifest_Fingerprints.Maximum_Fingerprint_Bytes);
               fingerprintOf (Service, Image_Print.all, Image_Length, Image_Readable);
               Verdict := SR.Content_Admits
                 (Image_Readable, Program_Readable,
                  Image_Readable and then Program_Readable and then Manifest_Fingerprints.Same
                    (Image_Print (1 .. Image_Length), Program_Print (1 .. Program_Length)));
               Release (Image_Print);
               Release (Program_Print);
               if not Verdict.Admitted then
                  Refuse (Verdict.Why, Service & " -> " & Program);
                  return;
               end if;
            end if;
            if Stage then
               --  Admitted for the next boot: Boot_Generations takes the pin
               --  when the plan next starts (and checks it again then).
               Warnings.Inform ("procmgr: " & Service & " -> " & Program &
                                " admitted for the next boot (pid" & Image (sender) &
                                "; SIGN-001 verified: '" & Sig_Detail (1 .. Sig_Detail_Len) & "')");
               sendReply (sender, REPLY_OK, 0);
               return;
            end if;
            --  Admitted: keep the reply, and go.
            declare
               Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
               Next : SS.Action;
            begin
               if not Saved.Saved then
                  Refuse (SR.Busy, "its reply could not be kept");
                  return;
               end if;
               Switch_Reply := Saved.Handle;
               Switch_Entry := Number;
               --  This switch watches the running instance itself now.
               Late_Stop (Number) := No_Process;
               Switch_Program := (others => <>);
               Switch_Program.Length := Program'Length;
               Switch_Program.Data (1 .. Program'Length) := Program;
               Switch_Program.Has_Digest := Has_Switch_Digest;
               Switch_Program.Digest := Switch_Digest;
               Switch_Previous := Plan_Programs (Number);
               Warnings.Inform ("procmgr: switch " & Service & " to " &
                                (if Program'Length = 0 then "its image's program" else Program) &
                                " for pid" & Image (sender) & " (stop grace" & Unsigned_64'Image (Grace) &
                                " ms, health window" & Unsigned_64'Image (Health) &
                                " ms; SIGN-001 verified: '" & Sig_Detail (1 .. Sig_Detail_Len) & "')");
               SS.Begin_Switch
                 (Switch, To_Word (Plan_PIDs (Number)), Grace, Health,
                  Unsigned_64'Min (CuBit.Monotonic.Milliseconds, SS.Latest_Time), Next);
               driveSwitch (Next);
            end;
         end;
      end;
   end handleServiceSwitch;

   ---------------------------------------------------------------------------
   --  The current system generation at boot (SYS-003, Boot_Generations):
   --  its pins choose the programs plan entries start from, before the plan
   --  runs. Every pin is checked as a live switch's program is (its manifest
   --  is the image program's) and against its content address; a pin that
   --  does not check is not taken: the entry runs its image's program and
   --  the drift is logged (logstore keeps an installed system's log on its
   --  disk). Reads here have Boot_Read_Deadline_Ms each.
   ---------------------------------------------------------------------------
   Storehouse_Root : constant String := "@system/storehouse";
   Current_Generation_Name : constant String := Storehouse_Root & "/profiles/system/current";
   Generation_Directory : constant String := Storehouse_Root & "/profiles/system/";
   Executables_Directory : constant String := Storehouse_Root & "/executables/";
   --  Named ceilings on what is read: the pointer and one record.
   Maximum_Pointer_Bytes : constant := 16;
   Maximum_Record_Bytes : constant := System_Snapshots.Maximum_Record_Bytes;
   --  Pins not taken at this boot (drift), for the log's summary line.
   Generation_Drift : Natural := 0;

   procedure applyCurrentGeneration is
      package BG renames Boot_Generations;
      package Records renames System_Snapshots;
      package Reading renames System_Snapshots.Reading;
      use type BG.Pin_Verdict;
      Size : Unsigned_64;
      Reading_State : BG.Generation_Reading := BG.No_Generation;
      Number : Reading.Kept_Snapshot := Records.Image_Snapshot;
      G : Records.Snapshot_Value;
      Valid : Boolean;

      function Decimal (Value : Unsigned_64) return String is
         Text : constant String := Value'Image;
      begin
         return Text (Text'First + 1 .. Text'Last);
      end Decimal;

      function Generation_Text return String is ("generation " & Decimal (Unsigned_64 (Number)));

      --  Text of the file just read (in imageBuf).
      function Read_Text return String is
         Text : constant String (1 .. Natural (Size)) with Import, Address => imageBuf;
      begin
         return Text;
      end Read_Text;
   begin
      Size := readFileFromFS (Current_Generation_Name, Boot_Read_Deadline_Ms);
      if Size = 0 and then not Last_Read_Timed_Out then
         Warnings.Inform ("procmgr: no current system generation (" & Current_Generation_Name &
                          "): every entry runs its image's program");
         return;
      elsif Size = 0 or else Size > Maximum_Pointer_Bytes then
         Reading_State := (if Size = 0 then BG.Record_Missing else BG.Pointer_Invalid);
      else
         Reading.Parse_Current (Read_Text, Number, Valid);
         if not Valid then
            Reading_State := BG.Pointer_Invalid;
         elsif Number = Records.Image_Snapshot then
            Warnings.Inform ("procmgr: generation 0 (the image's) is current");
            return;
         else
            Size := readFileFromFS (Generation_Directory & Decimal (Unsigned_64 (Number)), Boot_Read_Deadline_Ms);
            if Size = 0 or else Size > Maximum_Record_Bytes then
               Reading_State := BG.Record_Missing;
            else
               Reading.Parse (Read_Text, Number, G, Valid);
               Reading_State := (if Valid then BG.Read else BG.Record_Invalid);
            end if;
         end if;
      end if;
      if not BG.Applies (Reading_State) then
         Generation_Drift := Generation_Drift + 1;
         Warnings.Warn ("procmgr: DRIFT: system generation not applied at boot (" &
                        BG.Reading_Name (Reading_State) & "; " & Current_Generation_Name &
                        "): every entry runs its image's program");
         debugPrint ("procmgr: generation drift: " & BG.Reading_Name (Reading_State) & LF);
         return;
      end if;
      for P in 1 .. G.Count loop
         declare
            Service : constant String := G.Pins (P).Service (1 .. G.Pins (P).Length);
            Program : constant String := Executables_Directory & Records.Hex (G.Pins (P).Program);
            Facts : BG.Pin_Facts;
            Verdict : BG.Pin_Verdict;
            Number_Of_Entry : CCL.Configurations.Launch_Number := 0;
            use type SR.Signature_Verdict;
            type Fingerprint_Access is access Manifest_Fingerprints.Bytes;
            procedure Release is new Ada.Unchecked_Deallocation
              (Manifest_Fingerprints.Bytes, Fingerprint_Access);
            Image_Print : Fingerprint_Access;
            Program_Print : Fingerprint_Access;
            Image_Length, Program_Length : Manifest_Fingerprints.Fingerprint_Length := 0;
         begin
            if Service = "com.cubit-os.kernel" then
               Warnings.Inform ("procmgr: " & Generation_Text &
                                ": kernel pin com.cubit-os.kernel -> " & Program &
                                " (live swap_gen=" &
                                Unsigned_64'Image (CuBit.System_Facts.Kernel_Swap_Generation) & ")");
            else
            for N in 1 .. Startup_Plan.Plan.Launch_Count loop
               declare
                  E : CCL.Configurations.Executable_Text renames Startup_Plan.Plan.Launches (N).Executable;
               begin
                  if E.Data (1 .. E.Length) = Service then
                     Number_Of_Entry := N;
                  end if;
               end;
            end loop;
            Facts.Entry_Known := Number_Of_Entry /= 0;
            --  Reading.Parse admits each service once.
            Facts.First_For_Entry := Facts.Entry_Known;
            if Facts.First_For_Entry then
               Program_Print := new Manifest_Fingerprints.Bytes (1 .. Manifest_Fingerprints.Maximum_Fingerprint_Bytes);
               Image_Print := new Manifest_Fingerprints.Bytes (1 .. Manifest_Fingerprints.Maximum_Fingerprint_Bytes);
               --  The pinned program: whole, its SHA-256, SIGN-001, then its manifest.
               Size := readFileFromFS (Program, Boot_Read_Deadline_Ms);
               Facts.Program_Readable := Size >= 64 and then Size <= Unsigned_64 (Natural'Last / 4);
               if Facts.Program_Readable then
                  declare
                     Bytes : constant Storehouse.Byte_Array (1 .. Natural (Size)) with Import, Address => imageBuf;
                     Elf : constant Manifest_Fingerprints.Bytes (1 .. Natural (Size)) with Import, Address => imageBuf;
                     Result : Manifest_Fingerprints.Reading;
                     Sig_Verdict : SR.Signature_Verdict := SR.Signature_Invalid;
                     Sig_Detail : String (1 .. 128) := [others => ' '];
                     Sig_Detail_Len : Natural := 0;
                     use type Storehouse.Digest;
                     use type Manifest_Fingerprints.Reading;
                  begin
                     Facts.Content_Matches :=
                       Storehouse.Hashing.Of_Bytes (Bytes) = Storehouse.Digest (G.Pins (P).Program);
                     if Facts.Content_Matches then
                        declare
                           Pin_Sig_Fail : CuBit.Launch_Arguments.Launch_Failure;
                        begin
                           verifyProgramInBuffer
                             (Size, Is_Service => True, Verdict => Sig_Verdict,
                              Sig_Failure => Pin_Sig_Fail,
                              Detail_Text => Sig_Detail, Detail_Len => Sig_Detail_Len);
                        end;
                        Facts.Signature_Valid := Sig_Verdict = SR.Signed_Valid;
                        if not Facts.Signature_Valid then
                           Warnings.Warn ("procmgr: boot pin SIGN-001 refused for " & Service &
                                          ": " & Sig_Detail (1 .. Sig_Detail_Len));
                        end if;
                     end if;
                     if Facts.Content_Matches and then Facts.Signature_Valid then
                        Manifest_Fingerprints.Fingerprint (Elf, Program_Print.all, Program_Length, Result);
                        Facts.Program_Readable := Result = Manifest_Fingerprints.Read;
                     end if;
                  end;
               end if;
               if Facts.Program_Readable and then Facts.Content_Matches and then Facts.Signature_Valid then
                  fingerprintOf (Service, Image_Print.all, Image_Length, Facts.Image_Readable);
                  Facts.Same_Manifest := Facts.Image_Readable and then Manifest_Fingerprints.Same
                    (Image_Print (1 .. Image_Length), Program_Print (1 .. Program_Length));
               end if;
               Release (Program_Print);
               Release (Image_Print);
            end if;
            Verdict := BG.Judge (Facts);
            if Verdict = BG.Applied then
               Plan_Programs (Number_Of_Entry) := (others => <>);
               Plan_Programs (Number_Of_Entry).Length := Program'Length;
               Plan_Programs (Number_Of_Entry).Data (1 .. Program'Length) := Program;
               Plan_Programs (Number_Of_Entry).Has_Digest := True;
               Plan_Programs (Number_Of_Entry).Digest := Storehouse.Digest (G.Pins (P).Program);
               Warnings.Inform ("procmgr: " & Generation_Text & ": " & Service & " runs " & Program &
                                " (pinned; manifest and SIGN-001 verified)");
               debugPrint ("procmgr: generation pin applied: " & Service & LF);
            else
               Generation_Drift := Generation_Drift + 1;
               Warnings.Warn ("procmgr: DRIFT: " & Generation_Text & " pins " & Service & " to " &
                              Program & ", not applied: " & BG.Verdict_Name (Verdict) &
                              "; it runs its image's program");
               debugPrint ("procmgr: generation drift: " & Service & ": " & BG.Verdict_Name (Verdict) & LF);
            end if;
            end if;
         end;
      end loop;
      Warnings.Inform ("procmgr: " & Generation_Text & " is current:" & Natural'Image (G.Count) & " pin(s)," &
                       Natural'Image (Generation_Drift) & " not applied");
   end applyCurrentGeneration;

   ---------------------------------------------------------------------------
   --  Start_Child (SUP-001, CuBit.Child_Specs; docs/otp-supervision-study.md).
   --  procmgr is the only process creator; supervision is the typed edge
   --  it records here (Supervision_Edges), supervisor -> child. The child
   --  is spawned with its supervisor as the kernel's parent, so the kernel
   --  sends the supervisor the child's EVENT_CHILD_EXIT, asynchronously:
   --  procmgr never calls a supervisor. When a supervisor ends (normal
   --  exit, exception or crash), procmgr reaps its children (stops them);
   --  foster care during a supervisor's replacement is a later slice.
   --
   --  The start-children scope: a program's launch table (may_launch)
   --  names the programs it may start with a value it gives; the device
   --  manager may start device-class children only (Source Device_Class),
   --  and only programs whose own manifest drives the class, with the
   --  startup plan's class launch block for their policy parameters. Only
   --  the device manager may give badge bindings.
   ---------------------------------------------------------------------------
   package CS renames CuBit.Child_Specs;
   package SE renames Supervision_Edges;
   use type CS.Decode_Status, CS.Parameter_Source, CS.Start_Mode, CS.Sink_Kind;
   use type Class_Launch_Checks.Outcome;

   --  The edges, in a heap block that doubles as needed (CuAlloc), up to a
   --  named ceiling of supervised processes alive at once.
   Maximum_Supervised : constant := 65_536;
   Initial_Edges : constant := 32;
   type Edge_Block is access SE.Edge_Array;
   procedure Free is new Ada.Unchecked_Deallocation (SE.Edge_Array, Edge_Block);
   Edges : Edge_Block := null;
   Edge_Length : Natural := 0;
   Next_Rank : Unsigned_64 := 1;

   --  Room for one more edge; False (nothing changed) at the ceiling or
   --  when the heap refuses.
   function edgeRoom return Boolean is
      Grown : Edge_Block;
   begin
      if Edges /= null and then Edge_Length < Edges'Last then
         return True;
      end if;
      declare
         Capacity : constant Natural :=
           (if Edges = null then Initial_Edges else Natural'Min (Edges'Length * 2, Maximum_Supervised));
      begin
         if Capacity <= Edge_Length then
            return False;
         end if;
         Grown := new SE.Edge_Array'(1 .. Capacity => (others => <>));
         if Edges /= null then
            Grown (1 .. Edge_Length) := Edges (1 .. Edge_Length);
            Free (Edges);
         end if;
         Edges := Grown;
         return True;
      end;
   exception
      when Storage_Error =>
         return False;
   end edgeRoom;


   procedure executeStartChild
     (sender       : Process_ID;
      msg          : Message;
      Spec_Carried : HIPC.Carried;
      Send_Direct  : Boolean;
      Reply_Label  : out Unsigned_32;
      Reply_Word0  : out Unsigned_64;
      Reply_Word1  : out Unsigned_64;
      Carry_Sink   : out Boolean;
      Sink_Mailbox : out H.Endpoint;
      Sink_Badge   : out Unsigned_64;
      Started_PID  : out Process_ID)
   is
      package LA renames CuBit.Launch_Arguments;
      Spec_Bytes : constant Unsigned_64 := msg.words (1);
      Spec : CS.Spec;
      Status : CS.Decode_Status := CS.Too_Short;
      From_Device_Manager : constant Boolean :=
        sender /= No_Process and then sender = Registered_Driver (DRIVER_DEVMGR);

      procedure Answer (Label : Unsigned_32; Word0, Word1 : Unsigned_64) is
         Reply_Message : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Reply_Label := Label;
         Reply_Word0 := Word0;
         Reply_Word1 := Word1;
         if Send_Direct then
            Reply_Message.tag := (label => Label, length => CS.Reply_Words, protocol => 0, ipc => <>, reserved => 0);
            Reply_Message.words := [0 => Word0, 1 => Word1, others => 0];
            Ignore := reply (sender, Reply_Message);
         end if;
      end Answer;

      procedure Refuse (Why : CS.Refusal; Detail : Unsigned_64 := 0; Text : String := "") is
      begin
         Warnings.Warn ("procmgr: start_child from " & processName (sender) & " pid" & Image (sender) &
                        (if Spec.Name_Bytes > 0 then " for " & Spec.Name (1 .. Spec.Name_Bytes) else "") &
                        " refused: " & CS.Refusal_Name (Why) &
                        (if Text'Length > 0 then " (" & Text & ")" else ""));
         Answer (REPLY_ERR, CS.Refusal'Enum_Rep (Why), Detail);
      end Refuse;
   begin
      Reply_Label := REPLY_ERR;
      Reply_Word0 := CS.Refusal'Enum_Rep (CS.Malformed_Request);
      Reply_Word1 := 0;
      Carry_Sink := False;
      Sink_Mailbox := H.No_Endpoint;
      Sink_Badge := 0;
      Started_PID := No_Process;
      if msg.tag.length /= CS.Request_Words
        or else Spec_Bytes not in 1 .. CS.Maximum_Spec_Bytes
        or else launchIndex (sender) = 0
      then
         declare
            Ignore_Close : constant HIPC.Close_Result := HIPC.Close (Spec_Carried);
            pragma Unreferenced (Ignore_Close);
         begin
            null;
         end;
         Refuse (CS.Malformed_Request);
         return;
      end if;

      --  The spec, copied out of the caller's carried CAP_MEMORY before it is decoded.
      declare
         Loan : MO.Memory := MO.No_Memory;
         Mapped : System.Address;
         Mapped_Bytes : Unsigned_64;
         Ok : Boolean;
         Copy : CS.Byte_Array (1 .. Natural (Spec_Bytes));
      begin
         CuBit.Memory_Loans.Map_Carried
           (Spec_Carried, Spec_Bytes, False, Loan, Mapped, Mapped_Bytes, Ok);
         if not Ok then
            Refuse (CS.Grant_Unavailable);
            return;
         end if;
         declare
            Source : constant CS.Byte_Array (1 .. Natural (Spec_Bytes)) with Import, Address => Mapped;
         begin
            Copy := Source;
         end;
         CuBit.Memory_Loans.Close_Mapped (Loan);
         CS.Decode (Copy, Spec, Status);
      end;
      if Status /= CS.Decoded then
         Spec := (others => <>);
         Refuse (CS.Malformed_Spec, CS.Decode_Status'Pos (Status), CS.Status_Name (Status));
         return;
      end if;

      declare
         Name : constant String := Spec.Name (1 .. Spec.Name_Bytes);
         Merged : String (1 .. Child_Parameters.Maximum_Merged_Bytes);
         Merged_Length : Natural := 0;
         newPID : Process_ID;
         Failure : LA.Launch_Failure := LA.Spawn_Failed;
         Waits : Awaited_Access;
         Class_Line : Natural := 0;
      begin
         --  Badges come only from the device manager, which admitted the
         --  device they name.
         if Spec.Bindings > 0 and then not From_Device_Manager then
            Refuse (CS.Bindings_Not_Granted);
            return;
         end if;
         --  A sink (an endpoint to the child, for its supervisor to hand on)
         --  and a held start are the device manager's: it sets up what a
         --  driver needs (its GPIO sink admission) before the driver runs.
         if (Spec.Sink /= CS.No_Sink or else Spec.Start = CS.Held) and then not From_Device_Manager then
            Refuse (CS.Sink_Not_Granted, 0, "only the device manager starts a child held or asks for its sink");
            return;
         end if;
         case Spec.Source is
            when CS.Device_Class =>
               declare
                  Class : constant String := Spec.Value (1 .. Spec.Value_Bytes);
               begin
                  if not From_Device_Manager then
                     Refuse (CS.Class_Not_Granted, 0, "only the device manager starts device-class children");
                     return;
                  end if;
                  for K in 1 .. Startup_Plan.Plan.Class_Total loop
                     declare
                        Block : CCL.Configurations.Class_Block renames Startup_Plan.Plan.Classes (K);
                     begin
                        if Block.Class.Data (1 .. Block.Class.Length) = Class then
                           Class_Line := K;
                        end if;
                     end;
                  end loop;
                  if Class_Line = 0 then
                     Refuse (CS.No_Class_Block, 0, "no (driver-class """ & Class & """ ...) in the startup plan");
                     return;
                  end if;
                  --  The launch value is typed against the child's own
                  --  record once its file is read (Spawn_Attempt).
                  pendingClassLaunch := Startup_Plan.Plan.Classes (Class_Line).Launch;
                  pendingFacts := Spec.Fact_List;
                  pendingFactCount := Spec.Facts;
                  pendingClassLength := Class'Length;
                  pendingClass (1 .. Class'Length) := Class;
               end;
            when CS.Given | CS.No_Parameters =>
               --  The device manager starts device-class children only.
               if From_Device_Manager then
                  Refuse (CS.Not_Granted, 0, "the device manager starts device-class children only");
                  return;
               end if;
               declare
                  Launcher : Launch_State renames Launches.Values (launchIndex (sender));
               begin
                  if admitLaunch (Launcher, Name) /= Named then
                     Refuse (CS.Not_Granted, 0, "its manifest's may_launch does not name it");
                     return;
                  end if;
               end;
               Merged_Length := Spec.Value_Bytes;
               Merged (1 .. Merged_Length) := Spec.Value (1 .. Spec.Value_Bytes);
         end case;

         --  Dependencies: running children of the same supervisor (their
         --  order is what rest-for-one strategies will follow).
         for D in 1 .. Spec.Dependencies loop
            declare
               At_Edge : constant Natural :=
                 (if Edges = null then 0
                  else SE.Find_Child (Edges.all, Edge_Length, Spec.Dependency_List (D)));
            begin
               if At_Edge = 0 or else Edges (At_Edge).Supervisor /= To_Word (sender)
                 or else Edges (At_Edge).Reaping
               then
                  pendingClassLength := 0;
                  Refuse (CS.Dependency_Unknown);
                  return;
               end if;
            end;
         end loop;
         --  Room to record the edge before anything is spawned.
         if not edgeRoom then
            pendingClassLength := 0;
            Refuse (CS.Supervision_Capacity);
            return;
         end if;

         pendingParameters := (others => <>);
         pendingParameters.Length := Merged_Length;
         pendingParameters.Data (1 .. Merged_Length) := Merged (1 .. Merged_Length);
         pendingBindingCount := Spec.Bindings;
         pendingBindings := Spec.Binding_List;
         pendingHold := Spec.Start = CS.Held;
         classRefused := False;
         classLaunchRefusal := Class_Launch_Checks.Merged;
         attenuationRefused := False;
         --  A program's child holds a subset of its supervisor's authority
         --  (as OP_LAUNCH); the device manager's drivers get what their
         --  manifests ask, as from its own launches.
         attenuateFor := (if From_Device_Manager then No_Process else sender);
         pendingTargetDomain := DI.No_Domain;
         pendingCallerDomain :=
           (if From_Device_Manager then DI.System_Domain else msg.senderDomain);
         --  Never parked: the receipt is bounded. A provider still starting
         --  refuses it (the supervisor may ask again).
         newPID := spawnByName
           (Name, sender,
            approveRender => not From_Device_Manager and then launchIndex (sender) /= 0
                             and then Launches.Values (launchIndex (sender)).Render_Approved,
            readyDeadlineMs => Unplanned_Ready_Deadline,
            mayWait => False, Waits => Waits, Failure => Failure);
         pendingTargetDomain := DI.No_Domain;
         pendingCallerDomain := DI.No_Domain;
         attenuateFor := No_Process;
         pendingParameters := (others => <>);
         pendingBindingCount := 0;
         pendingClassLength := 0;
         pendingClassLaunch := (others => <>);
         pendingFactCount := 0;
         pendingHold := False;
         if Waits /= null then
            Free (Waits);
         end if;
         if newPID = No_Process then
            if classLaunchRefusal /= Class_Launch_Checks.Merged then
               declare
                  Why : constant Class_Launch_Checks.Outcome := classLaunchRefusal;
                  Text : constant String := classLaunchMessage (1 .. classLaunchMessageLength);
               begin
                  classLaunchRefusal := Class_Launch_Checks.Merged;
                  case Why is
                     when Class_Launch_Checks.Facts_Differ | Class_Launch_Checks.Schema_Refused =>
                        Refuse (CS.Facts_Mismatch, 0, Text);
                     when Class_Launch_Checks.Too_Long =>
                        Refuse (CS.Parameters_Too_Long, 0, Text);
                     when Class_Launch_Checks.Not_Typed | Class_Launch_Checks.Merged =>
                        Refuse (CS.Launch_Refused, LA.Launch_Failure'Enum_Rep (LA.Parameters_Rejected), Text);
                  end case;
               end;
            elsif classRefused then
               classRefused := False;
               Refuse (CS.Class_Not_Granted, 0, Name & " does not drive " & Spec.Value (1 .. Spec.Value_Bytes));
            elsif attenuationRefused then
               attenuationRefused := False;
               Refuse (CS.Launch_Refused, LA.Launch_Failure'Enum_Rep (LA.Not_Granted),
                       "it asks for authority its supervisor does not hold");
            else
               Refuse (CS.Launch_Refused, LA.Launch_Failure'Enum_Rep (Failure),
                       CuBit.Launch_Failure_Text.Explanation (Failure));
            end if;
            return;
         end if;

         --  The edge. A fresh identity is never in an edge (KERN-003); one
         --  that is would break the proved invariant, so it is refused.
         if not SE.Fresh (Edges.all, Edge_Length, To_Word (newPID))
           or else Edge_Length >= Edges'Last or else Next_Rank = Unsigned_64'Last
           or else To_Word (newPID) = To_Word (sender)
         then
            declare
               Known : constant Records.Index := Records.Find (newPID);
               Ignore : Unsigned_64;
            begin
               if Known /= 0 and then Valid (Records.Values (Known).Control) then
                  Ignore := killProcess (newPID, Records.Values (Known).Control);
               end if;
            end;
            Refuse (CS.Supervision_Capacity, 0, "the new process could not be recorded");
            return;
         end if;
         SE.Add (Edges.all, Edge_Length, Next_Rank, To_Word (newPID), To_Word (sender), Spec.Restart);
         if Spec.Start = CS.Held then
            declare
               Known : constant Records.Index := Records.Find (newPID);
            begin
               if Known /= 0 then
                  Records.Values (Known).Held := True;
               end if;
            end;
         end if;
         --  Its declared stop grace, for the root stop (PWR-003).
         declare
            Known : constant Records.Index := Records.Find (newPID);
         begin
            if Known /= 0 and then Records.Values (Known).Valid then
               Records.Values (Known).Stop_Grace := Spec.Stop_Grace;
               Records.Values (Known).Stage := Spec.Stage;
            end if;
         end;
         Warnings.Inform
           ("procmgr: start_child " & Name & " pid" & Image (newPID) & " supervised by " &
            processName (sender) & " pid" & Image (sender) & " (restart " & CS.Restart_Name (Spec.Restart) &
            ", stop grace" & Unsigned_32'Image (Spec.Stop_Grace) & " ms" &
            (if Spec.Source = CS.Device_Class
             then ", class " & Spec.Value (1 .. Spec.Value_Bytes) & ":" & Natural'Image (Spec.Facts) & " facts"
             else "") & (if Spec.Start = CS.Held then ", held for its supervisor" else "") & ")");
         if Spec.Sink = CS.No_Sink then
            Answer (REPLY_OK, To_Word (newPID), 0);
            return;
         end if;
         --  The receipt carries the sink: procmgr's own endpoint to the
         --  child (SPAWN's untagged Mailbox), Write and Grant, badged as the
         --  device manager asked. Grant lets it hand a Write-only copy on.
         declare
            Known : constant Records.Index := Records.Find (newPID);
            Reply_Message : Message := NULL_MESSAGE;
            Given : HIPC.Reply_Result;
            Ignore : Unsigned_64;
         begin
            if not Send_Direct then
               if Known = 0 or else not Valid (Records.Values (Known).Mailbox) then
                  if Known /= 0 and then Valid (Records.Values (Known).Control) then
                     Ignore := killProcess (newPID, Records.Values (Known).Control);
                  end if;
                  Refuse (CS.Sink_Not_Granted, 0, "its sink could not be given");
               else
                  Reply_Label := REPLY_OK;
                  Reply_Word0 := To_Word (newPID);
                  Reply_Word1 := 0;
                  Carry_Sink := True;
                  Sink_Mailbox := Records.Values (Known).Mailbox;
                  Sink_Badge := Spec.Sink_Badge;
                  Started_PID := newPID;
               end if;
               return;
            end if;
            Reply_Message.tag := (label => REPLY_OK, length => CS.Reply_Words, protocol => 0, ipc => <>, reserved => 0);
            Reply_Message.words := [0 => To_Word (newPID), others => 0];
            if Known /= 0 and then Valid (Records.Values (Known).Mailbox) then
               Given := HIPC.Reply_With
                 (sender, Reply_Message,
                  [1 => HIPC.Copied
                          (Badged (Records.Values (Known).Mailbox,
                                   H.Rights'(Write | Grant => True, others => False),
                                   Spec.Sink_Badge))]);
            end if;
            if Known = 0 or else not Valid (Records.Values (Known).Mailbox)
              or else Given.Outcome = HIPC.Refused
            then
               --  Nothing was answered: the child never runs without its sink.
               if Known /= 0 and then Valid (Records.Values (Known).Control) then
                  Ignore := killProcess (newPID, Records.Values (Known).Control);
               end if;
               Refuse (CS.Sink_Not_Granted, 0, "its sink could not be given");
            elsif Given.Outcome = HIPC.Delivered_Refused then
               Warnings.Warn ("procmgr: start_child " & Name & " pid" & Image (newPID) &
                              ": the supervisor's table refused its sink; the receipt went without it");
            end if;
         end;
      end;
   end executeStartChild;

   procedure handleStartChild (sender : Process_ID; msg : Message) is
      Offered : constant HIPC.Received_Handles := HIPC.Take_Offered (sender, 1);
      Spec_Carried : constant HIPC.Carried :=
        (if Offered.Count >= 1 then HIPC.Carried_At (Offered, 1) else (Kind => HIPC.Absent));
      RLabel : Unsigned_32;
      RW0, RW1, SBadge : Unsigned_64;
      CSink : Boolean;
      SMail : H.Endpoint;
      SPID : Process_ID;
      pragma Warnings (Off, RLabel);
      pragma Warnings (Off, RW0);
      pragma Warnings (Off, RW1);
      pragma Warnings (Off, SBadge);
      pragma Warnings (Off, CSink);
      pragma Warnings (Off, SMail);
      pragma Warnings (Off, SPID);
   begin
      executeStartChild (sender, msg, Spec_Carried, True, RLabel, RW0, RW1, CSink, SMail, SBadge, SPID);
   end handleStartChild;

   ---------------------------------------------------------------------------
   --  Release_Operation (CuBit.Child_Specs): a held child's supervisor
   --  starts it (Run, with the quotas any launch gets) or ends it unrun
   --  (Withdraw), once. Answered at once.
   ---------------------------------------------------------------------------
   procedure executeReleaseChild
     (sender      : Process_ID;
      msg         : Message;
      Send_Direct : Boolean;
      Reply_Label : out Unsigned_32;
      Reply_Word0 : out Unsigned_64)
   is
      Child_Word : constant Unsigned_64 := msg.words (0);
      Child : constant Process_ID := From_Word (Child_Word);

      procedure Answer (Label : Unsigned_32; Word0 : Unsigned_64) is
         Reply_Message : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Reply_Label := Label;
         Reply_Word0 := Word0;
         if Send_Direct then
            Reply_Message.tag := (label => Label, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Reply_Message.words := [0 => Word0, others => 0];
            Ignore := reply (sender, Reply_Message);
         end if;
      end Answer;

      procedure Refuse (Why : CS.Release_Refusal) is
      begin
         Warnings.Warn ("procmgr: release of pid" & Image (Child) & " by " & processName (sender) &
                        " refused: " & CS.Release_Refusal_Name (Why));
         Answer (REPLY_ERR, CS.Release_Refusal'Enum_Rep (Why));
      end Refuse;

      At_Edge : Natural;
      Known : Records.Index;
   begin
      Reply_Label := REPLY_ERR;
      Reply_Word0 := CS.Release_Refusal'Enum_Rep (CS.Malformed_Release);
      if msg.tag.length /= CS.Release_Words or else not CS.Is_Decision (msg.words (1))
        or else not CuBit.Process_IDs.Is_Process (Child)
      then
         Refuse (CS.Malformed_Release);
         return;
      end if;
      At_Edge := (if Edges = null then 0 else SE.Find_Child (Edges.all, Edge_Length, Child_Word));
      if At_Edge = 0 or else Edges (At_Edge).Supervisor /= To_Word (sender) or else Edges (At_Edge).Reaping then
         Refuse (CS.Not_Supervised);
         return;
      end if;
      Known := Records.Find (Child);
      if Known = 0 or else not Records.Values (Known).Valid or else not Records.Values (Known).Held
        or else Records.Values (Known).Resumed
      then
         Refuse (CS.Not_Held);
         return;
      end if;
      Records.Values (Known).Held := False;
      case CS.Decision_Of (msg.words (1)) is
         when CS.Withdraw =>
            Discard_Held_Bootstrap (Child);
            declare
               Ignore : Unsigned_64;
            begin
               Ignore := killProcess (Child, Records.Values (Known).Control);
            end;
            Warnings.Inform ("procmgr: held pid" & Image (Child) & " withdrawn by " & processName (sender));
            Answer (REPLY_OK, Child_Word);
         when CS.Run =>
            declare
               Identity : constant String :=
                 Records.Values (Known).Identity (1 .. Records.Values (Known).Identity_Length);
               maxFrames, cpuQuotaUs, cpuPeriodUs : Unsigned_32 := 0;
               Ignore : Unsigned_64;
            begin
               if Identity'Length > 0 then
                  queryConfigQuota (Identity, maxFrames, cpuQuotaUs, cpuPeriodUs);
               end if;
               --  Said before it runs, so the line precedes anything it says.
               Warnings.Inform ("procmgr: held pid" & Image (Child) & " released by " & processName (sender));
               if not HC.Resume
                 (Child, Records.Values (Known).Control, Unsigned_64 (maxFrames),
                  Unsigned_64 (cpuQuotaUs) or Shift_Left (Unsigned_64 (cpuPeriodUs), 32),
                  Publications    => Held_Bootstrap_Publications (Child),
                  Expect_Envelope => True)
                 or else not Deliver_Held_Bootstrap (Child, Records.Values (Known).Mailbox)
               then
                  Discard_Held_Bootstrap (Child);
                  Ignore := killProcess (Child, Records.Values (Known).Control);
                  Refuse (CS.Resume_Failed);
                  return;
               end if;
               Records.Values (Known).Resumed := True;
               Answer (REPLY_OK, Child_Word);
            end;
      end case;
   end executeReleaseChild;

   procedure releaseChild (sender : Process_ID; msg : Message) is
      RLabel : Unsigned_32;
      RW0 : Unsigned_64;
      pragma Warnings (Off, RLabel);
      pragma Warnings (Off, RW0);
   begin
      executeReleaseChild (sender, msg, True, RLabel, RW0);
   end releaseChild;

   --  IPC rev 2: pull devmgr's queued HID Start/Release child actions and post
   --  back their receipts (devmgr never calls or submits to procmgr).
   procedure drainDevmgrChildActions is
      Devmgr_PID : constant Process_ID := Registered_Driver (DRIVER_DEVMGR);
   begin
      if Devmgr_PID = No_Process or else not Valid (PH.Device_Manager) then
         return;
      end if;
      for Step in 1 .. 16 loop
         declare
            Take_Msg : Message := NULL_MESSAGE;
            Tag : MessageTag;
            Spec_Carried : HIPC.Carried := (Kind => HIPC.Absent);
            Ignore_Close : HIPC.Close_Result;
            pragma Unreferenced (Ignore_Close);
         begin
            Take_Msg.tag := (label => CS.Take_Action_Operation, length => 0,
                             protocol => 0, ipc => <>, reserved => 0);
            Tag := HIPC.Call_Accepting
              (PH.Device_Manager, Take_Msg, Deadline_After (1_000), Spec_Carried);
            if Tag.label /= REPLY_OK or else Tag.length /= 4 then
               Ignore_Close := HIPC.Close (Spec_Carried);
               exit;
            end if;
            declare
               Kind : constant Unsigned_64 := Take_Msg.words (0);
               W1   : constant Unsigned_64 := Take_Msg.words (1);
               W2   : constant Unsigned_64 := Take_Msg.words (2);
               Tok  : constant Unsigned_64 := Take_Msg.words (3);
               Sub_Msg : Message := NULL_MESSAGE;
               RLabel  : Unsigned_32 := REPLY_ERR;
               RW0, RW1 : Unsigned_64 := 0;
               Carry_Sink : Boolean := False;
               Sink_Mailbox : H.Endpoint := H.No_Endpoint;
               Sink_Badge : Unsigned_64 := 0;
               Started_PID : Process_ID := No_Process;
               Receipt_Msg : Message := NULL_MESSAGE;
               Res : HIPC.Call_Result;
               Ignore : Unsigned_64;
            begin
               if Kind = CS.Action_Start then
                  Sub_Msg.tag := (label => CS.Start_Operation, length => CS.Request_Words,
                                  protocol => 0, ipc => <>, reserved => 0);
                  Sub_Msg.words := [0 => W1, 1 => W2, others => 0];
                  executeStartChild
                    (Devmgr_PID, Sub_Msg, Spec_Carried, False, RLabel, RW0, RW1,
                     Carry_Sink, Sink_Mailbox, Sink_Badge, Started_PID);
               elsif Kind = CS.Action_Release then
                  Ignore_Close := HIPC.Close (Spec_Carried);
                  Sub_Msg.tag := (label => CS.Release_Operation, length => CS.Release_Words,
                                  protocol => 0, ipc => <>, reserved => 0);
                  Sub_Msg.words := [0 => W1, 1 => W2, others => 0];
                  executeReleaseChild (Devmgr_PID, Sub_Msg, False, RLabel, RW0);
               else
                  Ignore_Close := HIPC.Close (Spec_Carried);
               end if;
               Receipt_Msg.tag := (label => CS.Action_Receipt_Operation, length => 4,
                                   protocol => 0, ipc => <>, reserved => 0);
               Receipt_Msg.words := [Tok, Unsigned_64 (RLabel), RW0, RW1];
               if Carry_Sink and then Valid (Sink_Mailbox) then
                  Res := HIPC.Call_With
                    (PH.Device_Manager, Receipt_Msg, Deadline_After (5_000),
                     [1 => HIPC.Copied
                             (Badged (Sink_Mailbox,
                                      H.Rights'(Write | Grant => True, others => False),
                                      Sink_Badge))], 0);
                  if not Res.Answered or else not Res.Sent_Taken then
                     declare
                        Known : constant Records.Index := Records.Find (Started_PID);
                     begin
                        if Known /= 0 and then Valid (Records.Values (Known).Control) then
                           Ignore := killProcess (Started_PID, Records.Values (Known).Control);
                        end if;
                     end;
                  end if;
               else
                  Res := HIPC.Call_With
                    (PH.Device_Manager, Receipt_Msg, Deadline_After (5_000),
                     HIPC.Sent_Handles'(1 .. 0 => <>), 0);
               end if;
               pragma Unreferenced (Res);
            end;
         end;
      end loop;
   end drainDevmgrChildActions;

   ---------------------------------------------------------------------------
   --  A process ended (procmgr's EVENT_CHILD_EXIT): its own supervision
   --  edge goes (its supervisor got the kernel's exit event itself), and
   --  if it supervised children, they are reaped: procmgr stops each with
   --  the process authority it holds, and their own ends cascade to
   --  theirs. Called before Exited's record is forgotten (its name).
   ---------------------------------------------------------------------------
   procedure superviseEnded (Exited : Process_ID; Abnormal : Boolean) is
      Word : constant Unsigned_64 := To_Word (Exited);
      At_Edge : Natural;
   begin
      -- Called only after the kernel child-exit receipt is validated below.
      -- A live recipient or an unconfirmed stop never releases this binding.
      if CMOS_Recipient = Exited then CMOS_Recipient := No_Process; end if;
      if Edges = null or else Edge_Length = 0 then
         return;
      end if;
      At_Edge := SE.Find_Child (Edges.all, Edge_Length, Word);
      if At_Edge /= 0 then
         declare
            Item : constant SE.Edge := Edges (At_Edge);
            History : SE.Restart_History;
            Decision : SE.Restart_Decision;
            use type SE.Restart_Decision;
         begin
            --  Restart strategies arrive in slice 2: the decision is
            --  recorded in the log, a temporary child is never restarted.
            SE.Decide (Item.Restart, 1, 1, Abnormal, Item.Reaping, CuBit.Monotonic.Milliseconds,
                       History, Decision);
            Warnings.Inform
              ("procmgr: supervised child " & processName (Exited) & " pid" & Image (Exited) &
               (if Item.Reaping
                then " reaped (its supervisor pid" & Image (From_Word (Item.Supervisor)) & " ended)"
                else " ended; its supervisor pid" & Image (From_Word (Item.Supervisor)) & " has its exit event") &
               (if Decision = SE.Stay_Ended then ""
                else " (restart " & CS.Restart_Name (Item.Restart) &
                     ": not restarted, restarts arrive with SUP-001 slice 2)"));
            SE.Remove (Edges.all, Edge_Length, Next_Rank, At_Edge);
         end;
      end if;
      --  Its children, if it supervised any.
      for K in 1 .. Edge_Length loop
         if Edges (K).Supervisor = Word and then not Edges (K).Reaping then
            SE.Mark_Reaping (Edges.all, Edge_Length, Next_Rank, K);
            declare
               Child : constant Process_ID := From_Word (Edges (K).Child);
               Known : constant Records.Index := Records.Find (Child);
               Killed : Boolean := False;
            begin
               if Known /= 0 and then Records.Values (Known).Valid
                 and then Valid (Records.Values (Known).Control)
               then
                  Killed := killProcess (Child, Records.Values (Known).Control) = 0;
               end if;
               Warnings.Inform
                 ("procmgr: supervisor " & processName (Exited) & " pid" & Image (Exited) &
                  " ended; reaping its child " & processName (Child) & " pid" & Image (Child) &
                  (if Killed then "" else " (it could not be stopped)"));
            end;
         end if;
      end loop;
   end superviseEnded;

   ---------------------------------------------------------------------------
   --  The root stop (PWR-003 slice 1, CuBit.System_Stops): the power manager
   --  asks; procmgr stops what it started, one process at a time in reverse
   --  startup order (Shutdown_Sequences decides; this drives it), each within
   --  its declared grace, then has the filesystem commit and devmgr stop its
   --  drivers, and answers with the typed outcome. Calls go down only:
   --  procmgr never waits on the power manager.
   ---------------------------------------------------------------------------
   package SQ renames Shutdown_Sequences;
   package STP renames CuBit.System_Stops;
   use type SQ.Action, SQ.Unit_State, SQ.Phase;

   --  The units, on the heap, exactly as many as procmgr had running; their
   --  names alongside, kept for the log after a process's record is gone.
   type Unit_Block is access SQ.Unit_Array;
   type Unit_Name is record
      Text   : String (1 .. PO.Identity_Bytes) := [others => ' '];
      Length : Natural range 0 .. PO.Identity_Bytes := 0;
   end record;
   type Name_Array is array (Positive range <>) of Unit_Name;
   type Name_Block is access Name_Array;
   type Flag_Array is array (Positive range <>) of Boolean;
   type Flag_Block is access Flag_Array;

   Stop_Sequence : SQ.Sequence;
   Stop_Units : Unit_Block := null;
   Stop_Names : Name_Block := null;
   Stop_Logged : Flag_Block := null;
   Stop_Length : Natural := 0;
   Stop_Reply : H.Reply := H.No_Reply;
   Stop_Request_Id : Unsigned_64 := 0;
   Stop_Storage_Ms : Unsigned_64 := 0;
   Stop_Began : Unsigned_64 := 0;
   Volumes_Committed, Volumes_Failed : Natural := 0;
   Driver_Counts : Unsigned_64 := 0;
   --  The request being served (Stop_Operation or Stop_Apps_Operation), and
   --  the firmware step's provider whose protected tail is kept (none for
   --  Halt).
   Stop_Label : Unsigned_32 := STP.Stop_Operation;
   Stop_Keep_Tail : Boolean := False;
   --  How long devmgr has to answer each of procmgr's calls (it answers at
   --  once; this bounds a devmgr that does not).
   Driver_Answer_Ms : constant := 1_000;

   function stopNow return SQ.Time is
     (Unsigned_64'Min (CuBit.Monotonic.Milliseconds, SQ.Latest_Time));

   function Stage_Name (Stage : SQ.Stop_Stage) return String is
     (case Stage is
        when SQ.Apps => "app", when SQ.Services => "service", when SQ.Power_Tail => "power tail");

   function Outcome_Name (State : SQ.Unit_State) return String is
     (case State is
        when SQ.Stopped_Clean  => "STOPPED_CLEAN",
        when SQ.Exited_Failing => "EXITED_FAILING",
        when SQ.Ended_Early    => "ENDED_EARLY",
        when SQ.Forced         => "FORCED",
        when SQ.Force_Failed   => "NOT_ENDED",
        when SQ.Kept           => "KEPT",
        when others            => "OPEN");

   function unitName (K : Positive) return String is
     (Stop_Names (K).Text (1 .. Stop_Names (K).Length));

   --  One line per unit as it is decided: who, how, how long, its grace.
   procedure reportUnits is
   begin
      for K in 1 .. Stop_Length loop
         declare
            U : SQ.Unit renames Stop_Units (K);
         begin
            if not Stop_Logged (K) and then U.State in SQ.Decided then
               Stop_Logged (K) := True;
               declare
                  Line : constant String :=
                    "procmgr: shutdown: " & unitName (K) & " pid" & Image (From_Word (U.Process)) & " " &
                    Outcome_Name (U.State) &
                    (if U.State = SQ.Ended_Early then ""
                     else " after" & Unsigned_64'Image (U.Decided_At - U.Stop_At) & " ms") &
                    " (" & Stage_Name (U.Stage) & ", grace" & Unsigned_32'Image (U.Grace) & " ms" &
                    (if U.State in SQ.Forced | SQ.Force_Failed and then not U.Stop_Taken
                     then ", Stop not taken" else "") & ")";
               begin
                  if U.State in SQ.Forced | SQ.Force_Failed | SQ.Exited_Failing then
                     Warnings.Warn (Line);
                  else
                     Warnings.Inform (Line);
                  end if;
               end;
            end if;
         end;
      end loop;
   end reportUnits;

   --  logstore keeps running to the end (its unit is Kept: the system's
   --  final lines, procmgr's own among them, go there), but its log file
   --  is on the storage about to stop: it persists what it holds and
   --  closes the file first (CuBit.Log_Sources.Detach_Storage), within
   --  Log_Detach_Ms.
   Log_Detach_Ms : constant := 5_000;
   procedure detachLogStorage is
      Collector : constant CuBit.Handles.Endpoint := Logstore_Collector;
      Via : CuBit.Handles.Endpoint;
      Request : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Ignore : HIPC.Close_Result;
   begin
      if not Valid (Collector) then
         return;
      end if;
      Via := HC.Derive (Badged (Collector, H.Read_Write,
                                CuBit.Log_Sources.Registrar_Tag
                                  (CuBit.Log_Sources.Process_Manager_Issuance)));
      if not Valid (Via) then
         Warnings.Warn ("procmgr: shutdown: logstore not asked to detach its storage (no endpoint)");
         return;
      end if;
      Request.tag := (label => CuBit.Log_Sources.Detach_Storage, length => 0,
                      protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (Via, Request, CuBit.Messages.Deadline_After (Log_Detach_Ms));
      Ignore := HIPC.Close (Via);
      Warnings.Inform
        ("procmgr: shutdown: logstore detached its storage: " &
         (if Ending_Of (Tag) /= Call_Answered then "no answer"
          elsif Request.words (0) = 1 then "log file persisted and closed"
          else "no log file open"));
   end detachLogStorage;

   --  The filesystem's commit, within the request's storage deadline.
   procedure commitStorage (Result : out STP.Storage_Outcome) is
      Request : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      Request.tag := (label => STP.Storage_Operation, length => STP.Storage_Request_Words,
                      protocol => 0, ipc => <>, reserved => 0);
      Request.words (STP.Request_Word) := Stop_Request_Id;
      Warnings.Inform ("procmgr: shutdown: the filesystem commits (deadline" &
                       Unsigned_64'Image (Stop_Storage_Ms) & " ms)");
      --  ABI-002: procmgr's lines so far reach logstore before the
      --  filesystem's (the console mirror keeps the order of the steps).
      CuBit.Console_Route.Flush;
      Tag := capCall (PH.Filesystem, Request, CuBit.Messages.Deadline_After (Stop_Storage_Ms));
      if Ending_Of (Tag) = Call_Timed_Out then
         Result := STP.Storage_Timed_Out;
      elsif Ending_Of (Tag) = Call_Answered and then Tag.label = STP.Storage_Operation
        and then Request.words (STP.Reply_Request_Word) = Stop_Request_Id
        and then STP.Valid_Storage (Request.words (STP.Storage_Status_Word))
        and then Request.words (STP.Storage_Status_Word) /=
                   STP.Storage_Outcome'Enum_Rep (STP.Not_Asked)
      then
         Result := STP.Storage_Outcome'Enum_Val (Request.words (STP.Storage_Status_Word));
         Volumes_Committed := STP.Field_Of (Request.words (STP.Volumes_Word), 0);
         Volumes_Failed := STP.Field_Of (Request.words (STP.Volumes_Word), 1);
      else
         Result := STP.Storage_Refused;
      end if;
      Warnings.Inform ("procmgr: shutdown: storage " & STP.Name (Result) & " (" &
                       Natural'Image (Volumes_Committed) & " committed," &
                       Natural'Image (Volumes_Failed) & " failed)");
   end commitStorage;

   --  devmgr's drivers: a receipt at once, then polls.
   procedure callDevmgr (Label : Unsigned_32; Length : Unsigned_8; Word1, Word2 : Unsigned_64;
                         Answered : out Boolean; Reply : out Message) is
      Tag : MessageTag;
   begin
      Reply := NULL_MESSAGE;
      Reply.tag := (label => Label, length => Length, protocol => 0, ipc => <>, reserved => 0);
      Reply.words (STP.Request_Word) := Stop_Request_Id;
      Reply.words (1) := Word1;
      Reply.words (2) := Word2;
      --  ABI-002: procmgr's lines so far reach logstore before devmgr's.
      CuBit.Console_Route.Flush;
      Tag := capCall (PH.Device_Manager, Reply, CuBit.Messages.Deadline_After (Driver_Answer_Ms));
      Answered := Ending_Of (Tag) = Call_Answered and then Tag.label = Label
        and then Reply.words (STP.Reply_Request_Word) = Stop_Request_Id;
   end callDevmgr;

   procedure answerStop is
      Reply : Message := NULL_MESSAGE;
      Ignore : Boolean;
      Clean : constant Natural := SQ.Count (Stop_Units.all, Stop_Length, SQ.Stopped_Clean);
      Failing : constant Natural := SQ.Count (Stop_Units.all, Stop_Length, SQ.Exited_Failing);
      Forced : constant Natural := SQ.Count (Stop_Units.all, Stop_Length, SQ.Forced);
      Not_Ended : constant Natural := SQ.Count (Stop_Units.all, Stop_Length, SQ.Force_Failed);
      Early : constant Natural := SQ.Count (Stop_Units.all, Stop_Length, SQ.Ended_Early);
      Kept : constant Natural := SQ.Count (Stop_Units.all, Stop_Length, SQ.Kept);
      Driver_Clean : constant Natural := STP.Field_Of (Driver_Counts, 0);
      Driver_Failing : constant Natural := STP.Field_Of (Driver_Counts, 1);
      Driver_Forced : constant Natural := STP.Field_Of (Driver_Counts, 2);
      Driver_Running : constant Natural := STP.Field_Of (Driver_Counts, 3);
   begin
      pragma Assert (Stop_Sequence.State = SQ.Finished);
      Warnings.Inform
        ("procmgr: shutdown: " & (if Stop_Sequence.Apps_Only then "apps " else "") &
         "stopped in" & Unsigned_64'Image (CuBit.Monotonic.Milliseconds - Stop_Began) &
         " ms:" & Natural'Image (Clean) & " clean," & Natural'Image (Failing) & " failing," &
         Natural'Image (Forced) & " forced," & Natural'Image (Not_Ended) & " not ended," &
         Natural'Image (Early) & " ended early," & Natural'Image (Kept) & " kept; storage " &
         STP.Name (Stop_Sequence.Storage) & "; drivers " & STP.Name (Stop_Sequence.Drivers) & " (" &
         Natural'Image (Driver_Clean) & " clean," & Natural'Image (Driver_Failing) & " failing," &
         Natural'Image (Driver_Forced) & " forced," & Natural'Image (Driver_Running) & " still running)");
      Reply.tag := (label => Stop_Label, length => STP.Stop_Reply_Words,
                    protocol => 0, ipc => <>, reserved => 0);
      Reply.words (STP.Reply_Request_Word) := Stop_Request_Id;
      Reply.words (STP.Result_Word) := STP.Stop_Result'Enum_Rep (STP.Stopped);
      Reply.words (STP.Processes_Word) := STP.Counts_Word (Clean, Failing, Forced, Not_Ended);
      Reply.words (STP.Stages_Word) := STP.Stages_Word_Of
        (Stop_Sequence.Storage, Volumes_Committed, Volumes_Failed, Stop_Sequence.Drivers,
         Driver_Clean + Driver_Failing, Driver_Forced);
      --  The final lines reach logstore before the requester hears the
      --  stop (power.svc then asks for S5).
      CuBit.Console_Route.Flush;
      if H.Valid (Stop_Reply) then
         Ignore := HIPC.Answer (Stop_Reply, Reply);
      end if;
      Stop_Reply := H.No_Reply;
   end answerStop;

   --  Take the action First asks for, and every action that follows at once.
   procedure driveShutdown (First : SQ.Action) is
      Next : SQ.Action := First;
   begin
      while Next /= SQ.Nothing loop
         reportUnits;
         case Next is
            when SQ.Nothing =>
               null;
            when SQ.Send_Stop =>
               declare
                  K : constant Positive := Stop_Sequence.Current;
                  U : SQ.Unit renames Stop_Units (K);
                  Known : constant Records.Index := Records.Find (From_Word (U.Process));
                  --  With procmgr's process authority: a Start_Child
                  --  child's kernel parent is its supervisor, not procmgr.
                  Answer : constant Unsigned_64 := HC.Send_Control
                    (From_Word (U.Process),
                     CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
                     (if Known /= 0 and then Records.Values (Known).Valid
                      then Records.Values (Known).Control else CuBit.Handles.No_Process));
               begin
                  SQ.Stop_Sent (Stop_Sequence, Stop_Units.all, Stop_Length, Answer = 0);
                  Warnings.Inform ("procmgr: shutdown: stopping " & unitName (K) & " pid" &
                                   Image (From_Word (U.Process)) & " (" & Stage_Name (U.Stage) &
                                   ", grace" & Unsigned_32'Image (U.Grace) & " ms)" &
                                   (if Answer = 0 then "" else "; Stop not taken"));
               end;
               Next := SQ.Nothing;
            when SQ.End_Unit =>
               declare
                  K : constant Positive := Stop_Sequence.Current;
                  Process : constant Process_ID := From_Word (Stop_Units (K).Process);
                  Known : constant Records.Index := Records.Find (Process);
                  Accepted : constant Boolean :=
                    Known /= 0 and then Records.Values (Known).Valid
                    and then Valid (Records.Values (Known).Control)
                    and then killProcess (Process, Records.Values (Known).Control) = 0;
               begin
                  Warnings.Warn ("procmgr: shutdown: " & unitName (K) & " pid" & Image (Process) &
                                 " did not end within its grace of" & Unsigned_32'Image (Stop_Units (K).Grace) &
                                 " ms; ending it" & (if Accepted then "" else " (refused)"));
                  SQ.End_Sent (Stop_Sequence, Stop_Units.all, Stop_Length, Accepted, stopNow, Next);
               end;
            when SQ.Commit_Storage =>
               declare
                  Result : STP.Storage_Outcome;
               begin
                  detachLogStorage;
                  commitStorage (Result);
                  SQ.Storage_Done (Stop_Sequence, Stop_Units.all, Stop_Length, Result, stopNow, Next);
               end;
            when SQ.Ask_Drivers =>
               declare
                  Reply : Message;
                  Answered : Boolean;
               begin
                  --  devmgr keeps its own Power_Tail children for a power-off
                  --  (it declared them when it started them).
                  callDevmgr (STP.Driver_Stop_Operation, STP.Driver_Request_Words,
                              Unsigned_64 (Stop_Sequence.Driver_Grace),
                              (if Stop_Keep_Tail then STP.Keep_Tail else STP.Stop_Tail),
                              Answered, Reply);
                  Answered := Answered and then Reply.words (STP.Receipt_Word) =
                    STP.Driver_Receipt'Enum_Rep (STP.Accepted);
                  Warnings.Inform ("procmgr: shutdown: devmgr stops its drivers" &
                                   (if Answered
                                    then " (" & Unsigned_64'Image (Reply.words (STP.Asked_Word)) &
                                         " asked, grace" & Unsigned_32'Image (Stop_Sequence.Driver_Grace) & " ms)"
                                    else ": refused or no answer"));
                  SQ.Drivers_Asked (Stop_Sequence, Stop_Units.all, Stop_Length, Answered, stopNow, Next);
               end;
            when SQ.Poll_Drivers =>
               declare
                  Reply : Message;
                  Answered : Boolean;
               begin
                  callDevmgr (STP.Driver_Status_Operation, STP.Driver_Status_Words, 0, 0, Answered, Reply);
                  if Answered then
                     Driver_Counts := Reply.words (STP.Driver_Counts_Word);
                  end if;
                  SQ.Drivers_Polled
                    (Stop_Sequence, Stop_Units.all, Stop_Length,
                     Answered and then Reply.words (STP.Phase_Word) =
                       STP.Driver_Phase'Enum_Rep (STP.Finished),
                     stopNow, Next);
               end;
            when SQ.Answer =>
               answerStop;
               Next := SQ.Nothing;
         end case;
      end loop;
      reportUnits;
   end driveShutdown;

   --  A process ended: the stop moves on when it was the one stopping.
   procedure shutdownExited (Exited : Process_ID; Clean : Boolean) is
      Next : SQ.Action;
   begin
      if SQ.Active (Stop_Sequence) and then Exited /= No_Process then
         SQ.Exited (Stop_Sequence, Stop_Units.all, Stop_Length, To_Word (Exited), Clean, stopNow, Next);
         driveShutdown (Next);
      end if;
   end shutdownExited;

   --  Time passed: graces, end deadlines, devmgr's polls.
   procedure shutdownTick is
      Next : SQ.Action;
   begin
      if SQ.Active (Stop_Sequence) then
         SQ.Tick (Stop_Sequence, Stop_Units.all, Stop_Length, stopNow, Next);
         driveShutdown (Next);
      end if;
   end shutdownTick;

   --  STP.Stop_Operation: refused at once, typed; admitted, the reply is
   --  kept and given when the stop ends.
   --  Apps_Only: STP.Stop_Apps_Operation (the Apps stage alone).
   procedure handleSystemStop (sender : Process_ID; msg : Message; Apps_Only : Boolean) is
      Power_Manager : constant Process_ID := Registered_Driver (F.Raw_Role (FAP.Provider_Power));

      procedure Refuse (Why : STP.Stop_Result; Detail : String) is
         Answer : Message := NULL_MESSAGE;
         Ignore : Unsigned_64;
      begin
         Warnings.Warn ("procmgr: shutdown refused for pid" & Image (sender) & ": " & STP.Name (Why) &
                        " (" & Detail & ")");
         Answer.tag := (label => msg.tag.label, length => STP.Stop_Reply_Words,
                        protocol => 0, ipc => <>, reserved => 0);
         Answer.words (STP.Reply_Request_Word) := msg.words (STP.Request_Word);
         Answer.words (STP.Result_Word) := STP.Stop_Result'Enum_Rep (Why);
         Ignore := reply (sender, Answer);
      end Refuse;
   begin
      if sender = No_Process or else Power_Manager = No_Process or else sender /= Power_Manager then
         Refuse (STP.Not_Approved, "only the registered power manager may stop the system");
         return;
      elsif not STP.Request_Valid (Unsigned_64 (msg.tag.length), msg.words (0), msg.words (1),
                                   msg.words (2), msg.words (3))
      then
         Refuse (STP.Malformed, "request id, final step or a grace out of range");
         return;
      --  One stop: Stop_Apps_Operation may come first, then one
      --  Stop_Operation once the apps' stop has ended.
      elsif Shutting_Down
        and then (Apps_Only or else not Stop_Sequence.Apps_Only
                  or else Stop_Sequence.State /= SQ.Finished)
      then
         Refuse (STP.Already_Stopping, "a stop is in progress");
         return;
      end if;
      declare
         Final : constant STP.Final_Step := STP.To_Final (msg.words (STP.Final_Word));
         Undeclared : constant SQ.Grace_Ms :=
           SQ.Grace_Ms (STP.Undeclared_Of (msg.words (STP.Grace_Word)));
         --  A power-off keeps the declared Power_Tail for the firmware step.
         Keep_Tail : constant Boolean := STP."=" (Final, STP.Power_Off);
         Listed : constant Unsigned_64 :=
           HC.Process_List (PH.Process_List_Object, processList'Address, Process_List_Bytes);
         Count : constant Natural :=
           (if Listed = Unsigned_64'Last then 0
            else Natural (Unsigned_64'Min (Listed, Process_List_Bytes / Process_Entry_Bytes)));
         Total : Natural := 0;
         Saved : HIPC.Saved_Reply;
         Next : SQ.Action;

         --  A process procmgr started and resumed: one of its units.
         function Candidate (I : Natural) return Records.Index is
            Known : constant Records.Index :=
              Records.Find (CuBit.Process_List.Get (processList'Address, I).Identity);
         begin
            return (if Known /= 0 and then Records.Values (Known).Valid and then Records.Values (Known).Resumed
                    then Known else 0);
         end Candidate;
         --  Whether Process is a plan entry, and which.
         function Entry_Of (Process : Process_ID) return Natural is
         begin
            for N in 1 .. Startup_Plan.Plan.Launch_Count loop
               if Plan_PIDs (N) = Process then
                  return N;
               end if;
            end loop;
            return 0;
         end Entry_Of;

         --  The stage a process stops in: its declared one.
         function Stage_Of (Known : Records.Index) return SQ.Stop_Stage is
           (case Records.Values (Known).Stage is
              when CuBit.Child_Specs.Apps       => SQ.Apps,
              when CuBit.Child_Specs.Services   => SQ.Services,
              when CuBit.Child_Specs.Power_Tail => SQ.Power_Tail);

         function Wanted (I : Natural) return Records.Index is
            Known : constant Records.Index := Candidate (I);
         begin
            return (if Known /= 0 and then (not Apps_Only or else SQ."=" (Stage_Of (Known), SQ.Apps))
                    then Known else 0);
         end Wanted;
      begin
         for I in 0 .. Count - 1 loop
            if Wanted (I) /= 0 then
               Total := Total + 1;
            end if;
         end loop;
         begin
            Stop_Units := new SQ.Unit_Array (1 .. Natural'Max (1, Total));
            Stop_Names := new Name_Array (1 .. Natural'Max (1, Total));
            Stop_Logged := new Flag_Array'(1 .. Natural'Max (1, Total) => False);
         exception
            when Storage_Error =>
               Refuse (STP.Unanswerable, "no memory for the stop's records");
               return;
         end;
         Saved := HIPC.Save_Reply;
         if not Saved.Saved then
            Refuse (STP.Unanswerable, "its reply could not be kept");
            return;
         end if;
         Stop_Reply := Saved.Handle;
         Stop_Label := msg.tag.label;
         Stop_Keep_Tail := Keep_Tail;
         Stop_Request_Id := msg.words (STP.Request_Word);
         Stop_Storage_Ms := STP.Storage_Of (msg.words (STP.Grace_Word));
         Stop_Began := CuBit.Monotonic.Milliseconds;
         Shutting_Down := True;
         Plan_Running := False;
         Stop_Length := 0;
         for I in 0 .. Count - 1 loop
            declare
               Known : constant Records.Index := Wanted (I);
            begin
               if Known /= 0 and then Stop_Length < Total then
                  declare
                     Process : constant Process_ID := CuBit.Process_List.Get (processList'Address, I).Identity;
                     R : Process_Record renames Records.Values (Known);
                     Number : constant Natural := Entry_Of (Process);
                     U : SQ.Unit;
                  begin
                     U.Process := To_Word (Process);
                     --  Its declared stage; within it, reverse launch order.
                     U.Stage := Stage_Of (Known);
                     U.Key := R.Sequence;
                     U.Grace :=
                       (if Number /= 0 and then Startup_Plan.Plan.Launches (Number).Has_Stop_Grace
                        then SQ.Grace_Ms (Startup_Plan.Plan.Launches (Number).Stop_Grace_Ms)
                        elsif Number = 0 and then R.Stop_Grace in SQ.Grace_Ms then R.Stop_Grace
                        else Undeclared);
                     --  logstore is never stopped by a system stop: it
                     --  takes the final lines (drivers', procmgr's, S5)
                     --  until the machine stops (detachLogStorage).
                     U.State :=
                       (if Process = sender or else (Keep_Tail and then SQ."=" (U.Stage, SQ.Power_Tail))
                          or else (not Apps_Only and then Process = Registered_Driver (DRIVER_LOGSTORE))
                        then SQ.Kept else SQ.Pending);
                     Stop_Length := Stop_Length + 1;
                     Stop_Units (Stop_Length) := U;
                     Stop_Names (Stop_Length).Length := R.Identity_Length;
                     Stop_Names (Stop_Length).Text := R.Identity;
                     if U.State = SQ.Kept then
                        Warnings.Inform ("procmgr: shutdown: keeping " & unitName (Stop_Length) & " pid" &
                                         Image (Process) &
                                         (if Process = sender then " (the requester)"
                                          elsif Process = Registered_Driver (DRIVER_LOGSTORE)
                                          then " (logstore: the final lines)"
                                          else " (Power_Tail: the firmware step)"));
                     end if;
                  end;
               end if;
            end;
         end loop;
         Warnings.Inform
           ("procmgr: shutdown requested by " & processName (sender) & " pid" & Image (sender) & ": " &
            (case Final is when STP.Power_Off => "power off", when STP.Halt => "halt") &
            (if Apps_Only then ", apps first" else "") & ";" &
            Natural'Image (Stop_Length) & " processes (undeclared grace" & Unsigned_32'Image (Undeclared) &
            " ms, storage deadline" & Unsigned_64'Image (Stop_Storage_Ms) & " ms, drivers' grace" &
            Unsigned_64'Image (msg.words (STP.Driver_Word)) & " ms)");
         SQ.Begin_Stop (Stop_Sequence, Stop_Units.all, Stop_Length,
                        SQ.Grace_Ms (msg.words (STP.Driver_Word)), Apps_Only, stopNow, Next);
         driveShutdown (Next);
      end;
   end handleSystemStop;

   ---------------------------------------------------------------------------
   --  resumeParked
   --  Look at every parked launch: one whose required provider ended or
   --  missed its deadline is refused, typed; one whose waits all ended is
   --  started (a plan entry, then the plan's next entries) or its request
   --  served again, answering through its saved reply.
   ---------------------------------------------------------------------------
   procedure resumeParked is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Previous : Parked_Access := null;
      Item : Parked_Access := Parked_First;
      Following : Parked_Access;
      Refusal : Provider_State;
      Refused_At : Natural;
      Pending : Boolean;
      Resume_Plan : Boolean := False;
   begin
      while Item /= null loop
         Following := Item.Next;
         Refused_At := 0;
         Refusal := Provider_Registered;
         Pending := False;
         for I in Item.Waits'Range loop
            if not Item.Waits (I).Resolved then
               declare
                  State : constant Provider_State := awaitedState (Item.Waits (I), Now);
               begin
                  if State = Provider_Starting then
                     Pending := True;
                  elsif State in Wait_Refusal and then Item.Waits (I).Required then
                     Refusal := State;
                     Refused_At := I;
                     exit;
                  else
                     --  Registered; or an optional entry it starts without.
                     Item.Waits (I).Resolved := True;
                  end if;
               end;
            end if;
         end loop;
         if Refused_At /= 0 or else not Pending then
            --  Done waiting: off the list first, so serving it (which may
            --  park other launches) never sees it.
            if Previous = null then
               Parked_First := Following;
            else
               Previous.Next := Following;
            end if;
            if Parked_Last = Item then
               Parked_Last := Previous;
            end if;
            if Refused_At /= 0 then
               reportWaitRefusal
                 (Item.Name, Item.Waits (Refused_At).Label, Item.Waits (Refused_At).Role, Refusal);
            end if;
            case Item.Kind is
               when Plan_Launch =>
                  if Refused_At /= 0 then
                     debugPrint ("procmgr: init spawn failed: " & Item.Name & ": " &
                                 CuBit.Launch_Failure_Text.Explanation
                                   (CuBit.Launch_Arguments.Service_Unavailable) & LF);
                  else
                     declare
                        Again : Awaited_Access;
                     begin
                        launchPlanEntry (Item.Entry_Number, False, Again);
                     end;
                  end if;
                  Plan_Done := Item.Entry_Number;
                  Resume_Plan := True;
               when Launch_Request =>
                  Deferred_Answer := Item.Answer;
                  if Refused_At /= 0 then
                     declare
                        Ignore_Close : Boolean;
                        pragma Unreferenced (Ignore_Close);
                     begin
                        if MO.Valid (Item.Request_Mem) then
                           Ignore_Close := MO.Close (Item.Request_Mem);
                        end if;
                        for K in 1 .. Item.Ring_Count loop
                           if MO.Valid (Item.Ring_Mems (K)) then
                              Ignore_Close := MO.Close (Item.Ring_Mems (K));
                           end if;
                        end loop;
                     end;
                     answerRequest
                       (Item.Sender, REPLY_ERR, CuBit.Launch_Arguments.Launch_Failure'Enum_Rep
                          (CuBit.Launch_Arguments.Service_Unavailable));
                  else
                     Deferred_Request_Mem := Item.Request_Mem;
                     Deferred_Ring_Mems := Item.Ring_Mems;
                     Deferred_Ring_Count := Item.Ring_Count;
                     Item.Request_Mem := MO.No_Memory;
                     Item.Ring_Mems := [others => MO.No_Memory];
                     Item.Ring_Count := 0;
                     handleLaunch (Item.Sender, Item.Request);
                  end if;
                  --  Every path answers; never leave the requester waiting.
                  if servingDeferred then
                     answerRequest
                       (Item.Sender, REPLY_ERR, CuBit.Launch_Arguments.Launch_Failure'Enum_Rep
                          (CuBit.Launch_Arguments.Spawn_Failed));
                  end if;
            end case;
            Free (Item.Waits);
            Free (Item);
         else
            Previous := Item;
         end if;
         Item := Following;
      end loop;
      if Resume_Plan then
         continuePlan;
      end if;
   end resumeParked;

   procedure startOnDemandLexicon is
      Waits   : Awaited_Access := null;
      Failure : CuBit.Launch_Arguments.Launch_Failure := CuBit.Launch_Arguments.Spawn_Failed;
      PID     : Process_ID := No_Process;
   begin
      if not Pending_On_Demand_Lexicon then
         return;
      end if;
      Pending_On_Demand_Lexicon := False;
      if Shutting_Down
        or else Registered_Driver (DRIVER_LEXICON) /= No_Process
        or else Registrants (DRIVER_LEXICON) /= No_Process
      then
         return;
      end if;
      debugPrint ("procmgr: on-demand activating lexicon.svc" & LF);
      PID := spawnByName
        (name            => "lexicon.svc",
         requester       => No_Process,
         approveNetwork  => No_Network,
         approveRender   => False,
         systemStartup   => True,
         readyDeadlineMs => Unplanned_Ready_Deadline,
         mayWait         => False,
         Waits           => Waits,
         Failure         => Failure);
      if Waits /= null then
         Free (Waits);
      end if;
      if PID = No_Process then
         declare
            Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
         begin
            On_Demand_Lexicon_Retry_At :=
              (if Now_Ms <= Unsigned_64'Last - On_Demand_Lexicon_Retry_Ms
               then Now_Ms + On_Demand_Lexicon_Retry_Ms
               else Unsigned_64'Last);
         end;
         Warnings.Warn ("procmgr: on-demand lexicon.svc launch failed: " &
                        CuBit.Launch_Failure_Text.Explanation (Failure));
      else
         On_Demand_Lexicon_Retry_At := 0;
      end if;
   end startOnDemandLexicon;

   ---------------------------------------------------------------------------
   --  Trust Domain policy plane, broker ceiling push & Trust Map (CTX-001)
   ---------------------------------------------------------------------------

   function Secrets_Endpoint return H.Endpoint is
      Pid : constant Process_ID := Registrants (CuBit.Secrets_Protocol.Service_Role);
   begin
      if Pid /= No_Process then
         return mailboxOf (Pid);
      end if;
      return H.No_Endpoint;
   end Secrets_Endpoint;

   function Models_Endpoint return H.Endpoint is
      Pid : constant Process_ID := Registrants (Unsigned_64 (DP.Role_Models));
   begin
      if Pid /= No_Process then
         return mailboxOf (Pid);
      end if;
      return H.No_Endpoint;
   end Models_Endpoint;

   procedure Write_FS_Ceiling_Entry
     (Buf    : in out Storage_Array;
      Slot   : Natural;
      Rights : Unsigned_8;
      Prefix : String)
   is
      Base : constant Storage_Offset :=
        Buf'First + Storage_Offset (Slot * FS_ENTRY_BYTES);
      Len  : constant Natural :=
        Natural'Min (Prefix'Length, CuBit.File_Access.Maximum_Prefix_Bytes);
   begin
      for B in 0 .. FS_ENTRY_BYTES - 1 loop
         Buf (Base + Storage_Offset (B)) := 0;
      end loop;
      Buf (Base) := Storage_Element (Rights);
      Buf (Base + 1) := Storage_Element (Unsigned_16 (Len) and 16#FF#);
      Buf (Base + 2) := Storage_Element (Shift_Right (Unsigned_16 (Len), 8) and 16#FF#);
      for I in 0 .. Len - 1 loop
         Buf (Base + Storage_Offset (FS_PREFIX_AT + I)) :=
           Storage_Element (Character'Pos (Prefix (Prefix'First + I)));
      end loop;
   end Write_FS_Ceiling_Entry;

   function To_Wire_Auth (A : DP.Auth_Strength) return DCA.Wire_Auth_Level is
     (case A is
         when DP.Unauthenticated => DCA.Auth_Unauthenticated,
         when DP.Password_Or_PIN => DCA.Auth_Password_Or_PIN,
         when DP.Hardware_Key    => DCA.Auth_Hardware_Key,
         when DP.Federated_MFA   => DCA.Auth_Federated_MFA);

   function From_Wire_Auth (A : DCA.Wire_Auth_Level) return DP.Auth_Strength is
     (case A is
         when DCA.Auth_Unauthenticated => DP.Unauthenticated,
         when DCA.Auth_Password_Or_PIN => DP.Password_Or_PIN,
         when DCA.Auth_Hardware_Key    => DP.Hardware_Key,
         when DCA.Auth_Federated_MFA   => DP.Federated_MFA);

   function From_Wire_Presence (P : DCA.Wire_Presence) return DP.Presence_Kind is
     (case P is
         when DCA.Presence_Unattended     => DP.Unattended,
         when DCA.Presence_Remote         => DP.Remote,
         when DCA.Presence_Local_Keyboard => DP.Local_Keyboard,
         when DCA.Presence_Local_Touch    => DP.Local_Touch);

   function From_Wire_Issuer (I : DCA.Wire_Issuer) return DP.Claim_Issuer is
     (case I is
         when DCA.Issuer_None           => DP.Issuer_None,
         when DCA.Issuer_Local_Owner    => DP.Issuer_Local_Owner,
         when DCA.Issuer_Local_Password => DP.Issuer_Local_Password,
         when DCA.Issuer_Hardware_Key   => DP.Issuer_Hardware_Key,
         when DCA.Issuer_Federated_IdP  => DP.Issuer_Federated_IdP);

   function From_Wire_Principal (K : DCA.Wire_Principal_Kind) return DP.Principal_Kind is
     (case K is
         when DCA.Principal_System           => DP.System_Principal,
         when DCA.Principal_Machine_Owner    => DP.Machine_Owner,
         when DCA.Principal_Admin_User       => DP.Admin_User,
         when DCA.Principal_Standard_User    => DP.Standard_User,
         when DCA.Principal_Autonomous_Agent => DP.Autonomous_Agent,
         when DCA.Principal_Ephemeral_Guest  => DP.Ephemeral_Guest);

   procedure Push_Secrets_Domain_Ceiling
     (Id   : DI.Domain_Identity;
      Spec : DP.Domain_Spec)
   is
      Ep         : constant H.Endpoint := Secrets_Endpoint;
      Eff_Claims : constant DP.Principal_Claims :=
        DR.Effective_Claims (Domains_State, Id);
      Req        : Message;
      Ignore     : MessageTag;
   begin
      if not Valid (Ep) or else not DCA.Is_Restricted_Domain (Id) then
         return;
      end if;
      Req := DCI.To_Message
        (DCA.Encode_Secrets_Ceiling
           ((Domain             => Id,
             Require_Local      => Spec.Unlock_Claims.Require_Local_Presence,
             Require_Step_Up    => Spec.Unlock_Claims.Require_Recent_Confirm,
             Min_Auth           => To_Wire_Auth (Spec.Unlock_Claims.Min_Auth),
             Has_Claims         => True,
             Current_Auth       =>
               (if Eff_Claims.Authenticated then To_Wire_Auth (Eff_Claims.Auth)
                else DCA.Auth_Unauthenticated),
             Local_Present      =>
               Eff_Claims.Authenticated and then DP.Is_Local_Presence (Eff_Claims.Presence),
             Confirmed_Recently =>
               Eff_Claims.Authenticated and then Eff_Claims.Confirmed_Recently)));
      Ignore := capCall (Ep, Req, Deadline_After (500));
   end Push_Secrets_Domain_Ceiling;

   procedure Sync_Secrets_Broker_If_Ready is
      Ep        : constant H.Endpoint := Secrets_Endpoint;
      Broker_OK : Boolean := False;
   begin
      if Secrets_Synced or else not Valid (Ep) or else not H.Valid (PH.Domain_Authority) then
         return;
      end if;
      Ensure_System_Broker_Endpoint (Ep, "secrets.svc", Broker_OK);
      if not Broker_OK then
         return;
      end if;
      for I in DR.Domain_Index loop
         if Domains_State.Slots (I).Used and then
            Domains_State.Slots (I).Identity /= DI.System_Domain
         then
            Push_Secrets_Domain_Ceiling
              (Domains_State.Slots (I).Identity, Domains_State.Slots (I).Spec);
         end if;
      end loop;
      --  SEC-029.1: Replay attested package identities and held Scope.Secrets
      --  for all active processes spawned before secrets.svc registered.
      Sync_Secrets_Identities_If_Ready;
      Sync_Wifi_Secrets_Identity_If_Ready;
      Secrets_Synced := True;
   end Sync_Secrets_Broker_If_Ready;

   procedure Push_Models_Domain_Ceiling
     (Id   : DI.Domain_Identity;
      Spec : DP.Domain_Spec)
   is
      use type DP.Network_Profile;
      use type DP.Principal_Kind;
      Ep     : constant H.Endpoint := Models_Endpoint;
      Found  : Boolean := False;
      Rec    : DR.Domain_Record;
      P_Kind : DP.Principal_Kind := DP.Standard_User;
      Net_OK : Boolean;
      LAN_OK : Boolean;
      Max_L  : DCA.Wire_Model_Locality;
      Req    : Message;
      Ignore : MessageTag;
   begin
      if not Valid (Ep) or else not DCA.Is_Restricted_Domain (Id) then
         return;
      end if;
      DR.Lookup (Domains_State, Id, Found, Rec);
      if Found then
         P_Kind := Rec.Kind;
      end if;
      Net_OK := not Spec.Shielded and then Spec.Envelope.Network.Profile /= DP.No_Network;
      LAN_OK := Net_OK and then Spec.Envelope.Network.Allow_LAN;
      if Spec.Shielded then
         Max_L := DCA.Locality_Local_Shielded;
      elsif not Net_OK then
         Max_L := DCA.Locality_Local_Standard;
      else
         Max_L := DCA.Locality_Remote_Cloud;
      end if;
      Req := DCI.To_Message
        (DCA.Encode_Models_Ceiling
           ((Domain                   => Id,
             Shielded                 => Spec.Shielded,
             Network_Allowed          => Net_OK,
             LAN_Allowed              => LAN_OK,
             Allow_Open_Text_To_Agent => P_Kind not in DP.Autonomous_Agent | DP.Ephemeral_Guest,
             Max_Locality             => Max_L,
             Ram_Ceiling_MiB          => (if P_Kind = DP.Ephemeral_Guest then 512 else 32_768))));
      Ignore := capCall (Ep, Req, Deadline_After (500));
   end Push_Models_Domain_Ceiling;

   procedure Sync_Models_Broker_If_Ready is
      Ep        : constant H.Endpoint := Models_Endpoint;
      Broker_OK : Boolean := False;
   begin
      if Models_Synced or else not Valid (Ep) or else not H.Valid (PH.Domain_Authority) then
         return;
      end if;
      Ensure_System_Broker_Endpoint (Ep, "models.svc", Broker_OK);
      if not Broker_OK then
         return;
      end if;
      for I in DR.Domain_Index loop
         if Domains_State.Slots (I).Used and then
            Domains_State.Slots (I).Identity /= DI.System_Domain
         then
            Push_Models_Domain_Ceiling
              (Domains_State.Slots (I).Identity, Domains_State.Slots (I).Spec);
         end if;
      end loop;
      Models_Synced := True;
   end Sync_Models_Broker_If_Ready;

   procedure Push_Broker_Ceilings
     (Id                  : DI.Domain_Identity;
      Spec                : DP.Domain_Spec;
      Storage_Prefix      : String;
      Extra_RW            : String := "";
      Extra_RO            : String := "";
      Include_Personal_RO : Boolean := False)
   is
      Req    : Message := NULL_MESSAGE;
      Ignore : MessageTag;
   begin
      if Id = DI.No_Domain or else Id = DI.System_Domain then
         return;
      end if;

      Set_Domain_Home (Id, Storage_Prefix);

      --  1. Filesystem two-tier ceiling: unbounded chunked streaming over
      --     FS_Buf (248 entries/chunk; words (2) = 1 appends additional chunks).
      --     App-blind and Zone-blind: every Zone gets its configured @home home
      --     plus its config-declared RW/RO union places (Extra_RW / Extra_RO),
      --     plus uniform read-only system assets when Allow_System_RO is True.
      if Valid (PH.Filesystem) then
         declare
            Max_Chunk : constant Natural := EXCHANGE_BYTES / FS_ENTRY_BYTES;
            Buf       : Storage_Array (1 .. Storage_Offset (Max_Chunk * FS_ENTRY_BYTES))
              with Import, Address => FS_Buf.Base;
            Count     : Natural := 0;
            Sent_Any  : Boolean := False;
            Has_Home  : constant Boolean :=
              Spec.Envelope.Storage.Has_Root and then Storage_Prefix'Length > 0;
            Root_Rights : constant Unsigned_8 :=
              (if Spec.Envelope.Storage.Allow_Write then 11 else 1);

            procedure Flush_Chunk is
            begin
               if Count = 0 and then Sent_Any then
                  return;
               end if;
               Req := NULL_MESSAGE;
               Req.tag := (label    => DCA.Op_Set_Domain_Ceiling,
                           length   => 4,
                           protocol => 0, ipc => <>, reserved => 0);
               Req.words := [0 => DI.To_Word (Id),
                             1 => Unsigned_64 (Count),
                             2 => (if Sent_Any then 1 else 0),
                             3 => (if not Sent_Any and then Has_Home then 1 else 0)];
               if Count > 0 then
                  Ignore := CuBit.Memory_Loans.Call_Lending
                    (PH.Filesystem, Req, FS_Buf, Writable => False,
                     Deadline => Deadline_After (500));
               else
                  Ignore := capCall (PH.Filesystem, Req, Deadline_After (500));
               end if;
               Count := 0;
               Sent_Any := True;
            end Flush_Chunk;

            procedure Emit_Place (Rights : Unsigned_8; Prefix : String) is
            begin
               if Prefix'Length = 0 then
                  return;
               end if;
               if Count >= Max_Chunk then
                  Flush_Chunk;
               end if;
               Write_FS_Ceiling_Entry (Buf, Count, Rights, Prefix);
               Count := Count + 1;
            end Emit_Place;

            procedure Emit_Place_List (Rights : Unsigned_8; List : String) is
               Pos   : Integer := List'First;
               Start : Integer;
               Stop  : Integer;
            begin
               if List'Length = 0 then
                  return;
               end if;
               while Pos <= List'Last loop
                  while Pos <= List'Last
                    and then (List (Pos) = ' ' or else List (Pos) = ',' or else List (Pos) = ASCII.HT)
                  loop
                     exit when Pos = List'Last;
                     Pos := Pos + 1;
                  end loop;
                  exit when Pos > List'Last
                    or else List (Pos) = ' ' or else List (Pos) = ',' or else List (Pos) = ASCII.HT;
                  Start := Pos;
                  Stop := Pos;
                  while Stop < List'Last
                    and then List (Stop + 1) /= ' '
                    and then List (Stop + 1) /= ','
                    and then List (Stop + 1) /= ASCII.HT
                  loop
                     Stop := Stop + 1;
                  end loop;
                  if Zone_Config.Safe_Place_Path (List (Start .. Stop)) then
                     Emit_Place (Rights, List (Start .. Stop));
                  else
                     Warnings.Warn ("procmgr: ignoring unsafe Zone place """ &
                                    List (Start .. Stop) & """");
                  end if;
                  exit when Stop = List'Last;
                  Pos := Stop + 1;
               end loop;
            end Emit_Place_List;

            procedure Emit_Uniform_System_RO is
               Dom_Found : Boolean;
               Dom_Rec   : DR.Domain_Record;
            begin
               if not Spec.Envelope.Storage.Allow_System_RO then
                  return;
               end if;
               --  Machine_Owner / Admin_User zones that satisfy System_Auth_Floor
               --  may explore attached system volumes read-only; filesystem.svc
               --  still hard-denies @system/secrets and cross-zone directories.
               DR.Lookup (Domains_State, Id, Dom_Found, Dom_Rec);
               if Dom_Found
                 and then DP.Can_Browse_System_Volumes_RO (Dom_Rec.Kind, Spec, System_Auth_Floor)
               then
                  Emit_Place (1, "@system");
                  Emit_Place (1, "@mem:0");
                  Emit_Place (1, "@boot");
                  Emit_Place (1, "@cd:0");
                  Emit_Place (1, "@nvme:1");
                  Emit_Place (1, "@ata:0");
                  Emit_Place (1, "@ufs:0");
               end if;
               if System_RO_Len > 0 then
                  Emit_Place_List (1, System_RO_Places (1 .. System_RO_Len));
               end if;
            end Emit_Uniform_System_RO;
         begin
            --  Canonical @home home root first.
            if Spec.Envelope.Storage.Has_Root and then Storage_Prefix'Length > 0 then
               Emit_Place (Root_Rights, Storage_Prefix);
            end if;

            --  Config-declared RW and RO union places for this Zone.
            Emit_Place_List (11, Extra_RW);
            Emit_Place_List (1, Extra_RO);
            Emit_Uniform_System_RO;
            if Include_Personal_RO then
               if Default_Zone_Home_Len > 0 then
                  Emit_Place (1, Default_Zone_Home (1 .. Default_Zone_Home_Len) & "/Documents");
               else
                  Emit_Place (1, "@system/zones/home/Documents");
               end if;
            end if;

            Flush_Chunk;
         end;
      end if;

      --  2. Netstack two-tier ceiling
      if Valid (PH.Network_Policy) then
         Req := DCI.To_Message
           (DCA.Encode_Net_Ceiling
              ((Domain            => Id,
                Access_Policy     => DR.Net_Policy_Of (Spec.Envelope.Network),
                Max_Connections   => DCA.Connection_Cap (Spec.Envelope.Network.Max_Connections),
                Listen_Port_First => DCA.Port_Cap (Spec.Envelope.Network.Listen_Port_First),
                Listen_Port_Last  => DCA.Port_Cap (Spec.Envelope.Network.Listen_Port_Last))));
         Ignore := capCall (PH.Network_Policy, Req, Deadline_After (500));
      end if;

      --  3. Config broker_partitioned ceiling (with 3-tier Principal_Root word
      --     and scoped System Config RW for eligible Owner/Admin root zones)
      if Valid (PH.Config) then
         declare
            Dom_Found    : Boolean;
            Dom_Rec      : DR.Domain_Record;
            Root_Id      : DI.Domain_Identity := DI.No_Domain;
            Allow_Sys_RW : Boolean := False;
         begin
            DR.Lookup (Domains_State, Id, Dom_Found, Dom_Rec);
            if Dom_Found then
               Root_Id := Dom_Rec.Root_Domain;
               Allow_Sys_RW :=
                 Dom_Rec.Depth = 0
                 and then Root_Id = Id
                 and then DP.Can_Write_System_Config (Dom_Rec.Kind, Spec, System_Auth_Floor);
            end if;
            Req := DCI.To_Message
              (DCA.Encode_Config_Ceiling
                 ((Domain          => Id,
                   Isolated_RW     => True,
                   Allow_System_RO => Spec.Envelope.Storage.Allow_System_RO,
                   Allow_System_RW => Allow_Sys_RW,
                   Has_Parent      => Root_Id /= DI.No_Domain,
                   Parent_Domain   => Root_Id)));
            Ignore := capCall (PH.Config, Req, Deadline_After (500));
         end;
      end if;

      --  4. Secrets broker_partitioned policy (if already registered)
      Push_Secrets_Domain_Ceiling (Id, Spec);

      --  5. Models broker Trust Domain locality & privacy ceiling (if registered)
      Push_Models_Domain_Ceiling (Id, Spec);
   end Push_Broker_Ceilings;

   procedure Broadcast_Domain_Lifecycle
     (Op : Unsigned_32;
      Id : DI.Domain_Identity)
   is
      Req    : Message := DCI.To_Message (DCA.Encode_Domain_Target (Op, Id));
      Ep     : constant H.Endpoint := Secrets_Endpoint;
      Mod_Ep : constant H.Endpoint := Models_Endpoint;
      Ignore : MessageTag;
   begin
      if Valid (PH.Filesystem) then
         Ignore := capCall (PH.Filesystem, Req, Deadline_After (500));
      end if;
      if Valid (PH.Network_Policy) then
         Ignore := capCall (PH.Network_Policy, Req, Deadline_After (500));
      end if;
      if Valid (PH.Config) then
         Ignore := capCall (PH.Config, Req, Deadline_After (500));
      end if;
      if Valid (Ep) then
         Ignore := capCall (Ep, Req, Deadline_After (500));
      end if;
      if Valid (Mod_Ep) then
         Ignore := capCall (Mod_Ep, Req, Deadline_After (500));
      end if;
   end Broadcast_Domain_Lifecycle;

   procedure Initialize_Trust_Domains is
      use type Domain_ABI.Outcome;
      package TP renames CCL.Setting_Codecs.Trust_Policy;
      package TZ renames CCL.Setting_Codecs.Trust_Zone;
      package CR renames CuBit.Canonical_Readers;

      Prefix : constant String := "trust.zone.";
      Max_Cfg_Zones : constant := 32;
      type Zone_Key_Entry is record
         Text   : String (1 .. 64) := [others => ' '];
         Length : Natural range 0 .. 64 := 0;
      end record;
      Keys      : array (1 .. Max_Cfg_Zones) of Zone_Key_Entry;
      Key_Count : Natural := 0;
      Loaded    : Natural := 0;

      procedure Config_Call
        (Op    : Unsigned_32;
         Key   : String;
         Count : out Unsigned_64;
         OK    : out Boolean)
      is
         Msg : Message := NULL_MESSAGE;
         Tag : MessageTag;
         Buf : String (1 .. 4096) with Import, Address => Config_Buf.Base;
      begin
         Count := 0;
         OK := False;
         Buf := [others => ASCII.NUL];
         Buf (1 .. Key'Length) := Key;
         Msg.tag := (label => Op, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (PH.Config, Msg, Config_Buf, Writable => True, Deadline => Deadline_After (2_000));
         if Tag /= NULL_TAG and then Tag.label = 16#F000# then
            Count := Msg.words (0);
            OK := True;
         end if;
      end Config_Call;

      procedure Copy_Fixed (Dst : out String; Dst_Len : out Natural; Src : String) is
         N : constant Natural := Natural'Min (Src'Length, Dst'Length);
      begin
         Dst := [others => ' '];
         if N > 0 then
            Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
         end if;
         Dst_Len := N;
      end Copy_Fixed;

      procedure Config_Set (Key : String; Value : String) is
         Msg : Message := NULL_MESSAGE;
         Tag : MessageTag;
         Buf : String (1 .. 4096) with Import, Address => Config_Buf.Base;
         pragma Unreferenced (Tag);
      begin
         if Key'Length = 0 or else Key'Length + Value'Length > 4096 then
            return;
         end if;
         Buf (1 .. Key'Length) := Key;
         if Value'Length > 0 then
            Buf (Key'Length + 1 .. Key'Length + Value'Length) := Value;
         end if;
         Msg.tag := (label => OP_CONFIG_SET, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => Unsigned_64 (Value'Length)];
         Tag := CuBit.Memory_Loans.Call_Lending
           (PH.Config, Msg, Config_Buf, Writable => False, Deadline => Deadline_After (2_000));
      end Config_Set;

      procedure Config_Delete (Key : String) is
         Msg : Message := NULL_MESSAGE;
         Tag : MessageTag;
         Buf : String (1 .. 4096) with Import, Address => Config_Buf.Base;
         pragma Unreferenced (Tag);
      begin
         if Key'Length = 0 or else Key'Length > 4096 then
            return;
         end if;
         Buf (1 .. Key'Length) := Key;
         Msg.tag := (label => OP_CONFIG_DELETE, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (PH.Config, Msg, Config_Buf, Writable => False, Deadline => Deadline_After (2_000));
      end Config_Delete;

      --  Phase 4: On an installed disk, installer.svc writes the user's chosen
      --  Machine Profile to @system/config/machine-profile.ccl. If present and
      --  valid, overlay its `trust.*` settings onto config.svc (replacing the
      --  initrd seed's `trust.zone.*` entries) before materializing Trust Zones.
      procedure Overlay_Installed_Machine_Profile is
         Path   : constant String := "@system/config/machine-profile.ccl";
         Max_Sz : constant := 8_192;
         Source : String (1 .. Max_Sz) := [others => ' '];
         Total  : Natural := 0;
         Handle : CuBit.Filesystems.File_Handle := 0;
         Msg    : Message;
         Tag    : MessageTag;
         type Plan_Access is access CCL.Configurations.Compilation_Result;
         procedure Free_Plan is new Ada.Unchecked_Deallocation
           (CCL.Configurations.Compilation_Result, Plan_Access);
         Plan   : Plan_Access := null;
         use type CCL.Configurations.Profile_Kind;
      begin
         if not Valid (PH.Filesystem) or else System."=" (FS_Buf.Base, System.Null_Address) then
            return;
         end if;
         declare
            Dst : String (1 .. Path'Length) with Import, Address => FS_Buf.Base;
         begin
            Dst := Path;
         end;
         Msg := CuBit.Filesystems.Open_Request (Path'Length);
         Tag := CuBit.Memory_Loans.Call_Lending
           (PH.Filesystem, Msg, FS_Buf, Writable => False, Deadline => Deadline_After (1_000));
         declare
            Open_Info : CuBit.Filesystems.Open_Reply;
            Open_OK   : Boolean;
         begin
            CuBit.Filesystems.Decode_Open_Reply (Tag, Msg, Open_Info, Open_OK);
            if not Open_OK then
               return;
            end if;
            Handle := Open_Info.Handle;
         end;
         while Total < Max_Sz loop
            declare
               Want    : constant Natural := Natural'Min (4096, Max_Sz - Total);
               Chunk   : String (1 .. Want) with Import, Address => FS_Buf.Base;
               Read_N  : Unsigned_64;
               Read_OK : Boolean;
            begin
               Msg := CuBit.Filesystems.Read_At_Request
                 (Handle, Unsigned_64 (Want), Unsigned_64 (Total));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (PH.Filesystem, Msg, FS_Buf, Writable => True, Deadline => Deadline_After (1_000));
               CuBit.Filesystems.Decode_Transfer_Reply
                 (Tag, Msg, Unsigned_64 (Want), Read_N, Read_OK);
               exit when not Read_OK;
               declare
                  Got : constant Natural := Natural (Read_N);
               begin
                  exit when Got = 0;
                  Source (Total + 1 .. Total + Got) := Chunk (1 .. Got);
                  Total := Total + Got;
               end;
            end;
         end loop;
         declare
            Close_Msg : Message := CuBit.Filesystems.Close_Request (Handle);
            Ignore_T  : MessageTag;
            pragma Unreferenced (Ignore_T);
         begin
            Ignore_T := capCall (PH.Filesystem, Close_Msg, Deadline_After (1_000));
         end;
         if Total = 0 then
            return;
         end if;

         Plan := new CCL.Configurations.Compilation_Result;
         CCL.Configurations.Compile (Source (1 .. Total), Plan.all);
         if not Plan.Success or else Plan.Plan.Kind /= CCL.Configurations.System_Profile then
            Warnings.Warn ("procmgr: ignoring invalid @system/config/machine-profile.ccl (" &
                           CCL.Configurations.Diagnostic_Name (Plan.Diagnostic) & ")");
            Free_Plan (Plan);
            return;
         end if;

         --  Remove seeded initrd `trust.zone.*` keys before writing the
         --  installed profile's zones so stale defaults do not linger.
         declare
            Old_Keys  : array (1 .. Max_Cfg_Zones) of Zone_Key_Entry;
            Old_Count : Natural := 0;
            List_N    : Unsigned_64 := 0;
            List_OK   : Boolean := False;
            List_Buf  : String (1 .. 4096) with Import, Address => Config_Buf.Base;
         begin
            Config_Call (OP_CONFIG_LIST, Prefix, List_N, List_OK);
            if List_OK and then List_N <= 256 then
               declare
                  Pos   : Positive := 1;
                  First : Positive;
               begin
                  for I in 1 .. Natural (List_N) loop
                     First := Pos;
                     while Pos <= List_Buf'Last and then List_Buf (Pos) /= ASCII.NUL loop
                        Pos := Pos + 1;
                     end loop;
                     exit when Pos > List_Buf'Last or else Pos = First;
                     if Old_Count < Max_Cfg_Zones and then Pos - First in 1 .. 64 then
                        Old_Count := Old_Count + 1;
                        Copy_Fixed
                          (Old_Keys (Old_Count).Text, Old_Keys (Old_Count).Length,
                           List_Buf (First .. Pos - 1));
                     end if;
                     exit when Pos = List_Buf'Last;
                     Pos := Pos + 1;
                  end loop;
               end;
               for I in 1 .. Old_Count loop
                  Config_Delete (Old_Keys (I).Text (1 .. Old_Keys (I).Length));
               end loop;
            end if;
         end;

         for Item of Plan.Plan.Settings (1 .. Plan.Plan.Setting_Count) loop
            declare
               K : constant String := Item.Key.Data (1 .. Item.Key.Length);
               V : constant String := Item.Value.Data (1 .. Item.Value.Length);
            begin
               if K'Length >= 6 and then K (K'First .. K'First + 5) = "trust." then
                  Config_Set (K, V);
               end if;
            end;
         end loop;
         debugPrint ("procmgr: overlaid @system/config/machine-profile.ccl" & LF);
         Free_Plan (Plan);
      end Overlay_Installed_Machine_Profile;

      Broker_OK : Boolean := False;
      Reg_OK    : Boolean;
      Cfg_N     : Unsigned_64 := 0;
      Cfg_OK    : Boolean := False;
      Cfg_Buf   : String (1 .. 4096) with Import, Address => Config_Buf.Base;
      pragma Warnings (Off, Reg_OK);
   begin
      --  Seed dynamic role tiers from the generated built-in service catalog.
      for R in DP.Service_Role_Index loop
         Live_Role_Tiers (R) :=
           Zone_Config.To_DP_Tier (CCL.Service_Roles.Catalog_Tier_Of (Unsigned_32 (R)));
      end loop;

      if not H.Valid (PH.Domain_Authority) then
         return;
      end if;
      declare
         type Broker_Entry is record
            Ep   : H.Endpoint;
            Name : access constant String;
         end record;
         Self_Name : aliased constant String := "procmgr self";
         Insp_Name : aliased constant String := "devmgr inspection";
         Dev_Name  : aliased constant String := "devmgr";
         FS_Name   : aliased constant String := "filesystem.svc";
         Net_Name  : aliased constant String := "netstack.svc";
         Cfg_Name  : aliased constant String := "config.svc";
         Mix_Name  : aliased constant String := "mixer.svc";
         Brokers   : constant array (1 .. 7) of Broker_Entry :=
           [(PH.Self_Grantable, Self_Name'Access),
            (PH.Device_Inspection, Insp_Name'Access),
            (PH.Device_Manager, Dev_Name'Access),
            (PH.Filesystem, FS_Name'Access),
            (PH.Netstack, Net_Name'Access),
            (PH.Config, Cfg_Name'Access),
            (PH.Mixer, Mix_Name'Access)];
      begin
         for B of Brokers loop
            if Valid (B.Ep) then
               Ensure_System_Broker_Endpoint (B.Ep, B.Name.all, Broker_OK);
            end if;
         end loop;
      end;
      pragma Unreferenced (Broker_OK);

      --  Only the irreducible TCB root (System) is built in. Every user-facing
      --  Trust Zone is spelled out in system configuration (`trust.zone.*`).
      DR.Register_Root_Domain
        (Domains_State, DI.System_Domain, "System", DR.Accent_System, DR.System_Spec, Reg_OK,
         Kind => DP.System_Principal);
      FS_Ensure_Dir ("@system/zones");

      if not Valid (PH.Config) or else not Config_Buf_Ready then
         debugPrint ("procmgr: Trust Domains initialized (System only; config unavailable)" & LF);
         return;
      end if;

      Overlay_Installed_Machine_Profile;

      --  0a. Optional `trust.policy` (Principal Claims floor for Admin_Control).
      Config_Call (OP_CONFIG_GET, "trust.policy", Cfg_N, Cfg_OK);
      if Cfg_OK and then Cfg_N in 1 .. 4096 then
         declare
            Pol_Cfg : TP.Trust_Policy_Value;
            Pol_OK  : Boolean := False;
         begin
            TP.Decode (Cfg_Buf (1 .. Positive (Cfg_N)), Pol_Cfg, Pol_OK);
            if Pol_OK then
               System_Auth_Floor := Zone_Config.To_Admin_Auth_Policy (Pol_Cfg);
               debugPrint ("procmgr: trust.policy admin_min_auth=" &
                           DP.Auth_Strength'Image (System_Auth_Floor.Min_Auth) & LF);
            else
               Warnings.Warn ("procmgr: invalid trust.policy config; keeping default");
            end if;
         end;
      end if;

      --  0b. Optional `trust.system-ro` (shared RO asset places for `sys_ro => true`).
      Config_Call (OP_CONFIG_GET, "trust.system-ro", Cfg_N, Cfg_OK);
      if Cfg_OK and then Cfg_N in 1 .. Unsigned_64 (Max_System_RO_Bytes) then
         Copy_Fixed (System_RO_Places, System_RO_Len, Cfg_Buf (1 .. Natural (Cfg_N)));
      end if;

      --  1. List all `trust.zone.*` keys from config.svc.
      Config_Call (OP_CONFIG_LIST, Prefix, Cfg_N, Cfg_OK);
      if Cfg_OK and then Cfg_N <= 256 then
         declare
            Pos   : Positive := 1;
            First : Positive;
         begin
            for I in 1 .. Natural (Cfg_N) loop
               First := Pos;
               while Pos <= Cfg_Buf'Last and then Cfg_Buf (Pos) /= ASCII.NUL loop
                  Pos := Pos + 1;
               end loop;
               exit when Pos > Cfg_Buf'Last or else Pos = First;
               if Key_Count < Max_Cfg_Zones and then Pos - First in 1 .. 64 then
                  Key_Count := Key_Count + 1;
                  Copy_Fixed
                    (Keys (Key_Count).Text, Keys (Key_Count).Length,
                     Cfg_Buf (First .. Pos - 1));
               end if;
               exit when Pos = Cfg_Buf'Last;
               Pos := Pos + 1;
            end loop;
         end;
      end if;

      --  2. Sort keys lexicographically so Zone ordering matches system.ccl.
      for I in 2 .. Key_Count loop
         declare
            Cur : constant Zone_Key_Entry := Keys (I);
            J   : Natural := I;
         begin
            while J > 1
              and then Keys (J - 1).Text (1 .. Keys (J - 1).Length) >
                       Cur.Text (1 .. Cur.Length)
            loop
               Keys (J) := Keys (J - 1);
               J := J - 1;
            end loop;
            Keys (J) := Cur;
         end;
      end loop;

      --  3. Read, decode, validate, and mint each configured Trust Zone.
      for I in 1 .. Key_Count loop
         declare
            Key_Str : constant String := Keys (I).Text (1 .. Keys (I).Length);
         begin
            Config_Call (OP_CONFIG_GET, Key_Str, Cfg_N, Cfg_OK);
            if Cfg_OK and then Cfg_N in 1 .. 4096 then
               declare
                  Cfg       : TZ.Trust_Zone_Value;
                  Dec_OK    : Boolean := False;
                  Principal : DP.Principal_Kind := DP.Standard_User;
                  Spec      : DP.Domain_Spec;
                  Accent    : Unsigned_32 := 0;
                  Spec_OK   : Boolean := False;
               begin
                  TZ.Decode (Cfg_Buf (1 .. Positive (Cfg_N)), Cfg, Dec_OK);
                  if not Dec_OK then
                     Warnings.Warn ("procmgr: invalid Trust_Zone config at " & Key_Str);
                  else
                     Zone_Config.To_Domain_Spec
                       (Cfg => Cfg, Segment_Slot => DP.Path_Segment_Id (100 + I),
                        Principal => Principal, Spec => Spec, Accent_RGB => Accent,
                        Valid => Spec_OK, Auth_Floor => System_Auth_Floor);
                     if not Spec_OK then
                        Warnings.Warn ("procmgr: rejected unsafe Trust_Zone config at " & Key_Str);
                     else
                        declare
                           Lbl     : constant String := CR.Image (Cfg.label);
                           Home    : constant String := CR.Image (Cfg.storage.home);
                           RW_List : constant String := CR.Image (Cfg.storage.rw);
                           RO_List : constant String := CR.Image (Cfg.storage.ro);
                        begin
                           if Cfg.template then
                              declare
                                 T : Principal_Template_Record renames Principal_Templates (Principal);
                              begin
                                 if not T.Loaded then
                                    T.Loaded := True;
                                    T.Spec := Spec;
                                    T.Accent_RGB := Accent;
                                    Copy_Fixed (T.Label, T.Label_Len, Lbl);
                                    Copy_Fixed (T.Home, T.Home_Len, Home);
                                    Copy_Fixed (T.Extra_RW, T.RW_Len, RW_List);
                                    Copy_Fixed (T.Extra_RO, T.RO_Len, RO_List);
                                    debugPrint ("procmgr: loaded Principal template """ & Lbl &
                                                """ for " & DP.Principal_Kind'Image (Principal) & LF);
                                 end if;
                              end;
                           else
                              declare
                                 Created : constant Dom.Create_Result :=
                                   Dom.Create (PH.Domain_Authority, DI.No_Domain, Spec.Shielded);
                                 M_OK    : Boolean := False;
                              begin
                                 if Created.Outcome = Domain_ABI.Done then
                                    DR.Register_Root_Domain
                                      (Domains_State, Created.Domain, Lbl, Accent, Spec, M_OK,
                                       Kind => Principal);
                                    if M_OK then
                                       if Cfg.default or else Default_Zone_Home_Len = 0 then
                                          Copy_Fixed (Default_Zone_Home, Default_Zone_Home_Len, Home);
                                       end if;
                                       if Cfg.default or else Active_Seat_Domain = DI.No_Domain then
                                          Active_Seat_Domain := Created.Domain;
                                       end if;
                                       Push_Broker_Ceilings
                                         (Created.Domain, Spec, Home,
                                          Extra_RW => RW_List, Extra_RO => RO_List);
                                       Ensure_Zone_Home_Dir (Created.Domain);
                                       Loaded := Loaded + 1;
                                       debugPrint ("procmgr: configured Trust Zone """ & Lbl &
                                                   """ (" & Home & ")" & LF);
                                    end if;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;
                  end if;
               end;
            end if;
         end;
      end loop;

      debugPrint ("procmgr: Trust Domains initialized from config (System +" &
                  Natural'Image (Loaded) & " zones)" & LF);
   end Initialize_Trust_Domains;

   procedure Reply_Domain_Control
     (Dest  : Process_ID;
      Label : Unsigned_32;
      W0    : Unsigned_64 := 0;
      W1    : Unsigned_64 := 0)
   is
      Ans    : Message := NULL_MESSAGE;
      Ignore : Unsigned_64;
   begin
      Ans.tag := (label => Label, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Ans.words := [0 => W0, 1 => W1, 2 => 0, 3 => 0];
      Ignore := reply (Dest, Ans);
   end Reply_Domain_Control;

   --  Build a 5-W Effective Authority snapshot (Who, Where, When, What, Why)
   --  for a live process (Target_PID /= 0) or a Trust Zone directly.
   procedure Build_Authority_Snapshot
     (Target_PID    : Process_ID;
      Target_Domain : DI.Domain_Identity;
      Snap          : out DCA.Authority_Snapshot;
      OK            : out Boolean)
   is
      use type DCA.Authority_Flags;
      use type DP.Network_Profile;
      use type DP.Auth_Strength;
      use type DP.Presence_Kind;
      use type DP.Principal_Kind;

      Known      : constant Records.Index :=
        (if Target_PID /= No_Process then Records.Find (Target_PID) else 0);
      Eff_Domain : DI.Domain_Identity := Target_Domain;
      Found_Dom  : Boolean := False;
      Rec        : DR.Domain_Record;
      Claims     : DP.Principal_Claims;
      Flags      : DCA.Authority_Flags := 0;
      Roles      : Unsigned_32 := 0;
      FS_Sum      : String (1 .. DCA.Max_FS_Summary_Bytes) := [others => ' '];
      FS_Sum_Len  : Natural := 0;
      Net_Sum     : String (1 .. DCA.Max_Net_Summary_Bytes) := [others => ' '];
      Net_Sum_Len : Natural := 0;
      FS_Cnt      : Natural := 0;
      Net_Cnt     : Natural := 0;

      procedure Append_FS (Text : String) is
         Room : constant Natural := DCA.Max_FS_Summary_Bytes - FS_Sum_Len;
         Take : constant Natural := Natural'Min (Text'Length, Room);
      begin
         if Take > 0 then
            FS_Sum (FS_Sum_Len + 1 .. FS_Sum_Len + Take) :=
              Text (Text'First .. Text'First + Take - 1);
            FS_Sum_Len := FS_Sum_Len + Take;
         end if;
      end Append_FS;

      procedure Append_Net (Text : String) is
         Room : constant Natural := DCA.Max_Net_Summary_Bytes - Net_Sum_Len;
         Take : constant Natural := Natural'Min (Text'Length, Room);
      begin
         if Take > 0 then
            Net_Sum (Net_Sum_Len + 1 .. Net_Sum_Len + Take) :=
              Text (Text'First .. Text'First + Take - 1);
            Net_Sum_Len := Net_Sum_Len + Take;
         end if;
      end Append_Net;

      function U16_Img (V : Unsigned_16) return String is
         S : constant String := Unsigned_16'Image (V);
      begin
         return (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
      end U16_Img;

      procedure Set_Field
        (Dst_Addr : System.Address;
         Dst_Cap  : Positive;
         Dst_Len  : out Unsigned_8;
         Src      : String)
      is
         Dst : String (1 .. Dst_Cap) with Import, Address => Dst_Addr;
         N   : constant Natural := Natural'Min (Src'Length, Dst_Cap);
      begin
         Dst := [others => ' '];
         if N > 0 then
            Dst (1 .. N) := Src (Src'First .. Src'First + N - 1);
         end if;
         Dst_Len := Unsigned_8 (N);
      end Set_Field;
   begin
      Snap := (others => <>);
      OK := False;

      if Target_PID /= No_Process then
         Snap.Process_PID := To_Word (Target_PID);
         if Known /= 0 and then Records.Values (Known).Valid then
            declare
               P : Process_Record renames Records.Values (Known);
               Label_S : constant String :=
                 (if P.App_Name_Length > 0 then P.App_Name (1 .. P.App_Name_Length)
                  elsif P.Identity_Length > 0 then P.Identity (1 .. P.Identity_Length)
                  else "pid" & Image (Target_PID));
            begin
               Snap.Launcher_PID := To_Word (P.Launcher);
               Snap.Started_Ms := P.Started;
               Set_Field (Snap.App_Name'Address, DCA.Max_App_Name_Bytes, Snap.App_Name_Len, Label_S);
               Eff_Domain := (if P.Domain /= DI.No_Domain then P.Domain else DI.System_Domain);
            end;
         else
            if not processListed (Target_PID) then
               return;
            end if;
            Set_Field (Snap.App_Name'Address, DCA.Max_App_Name_Bytes, Snap.App_Name_Len, "system-pid" & Image (Target_PID));
            Eff_Domain := DI.System_Domain;
         end if;

         --  Extract effective FS/Net scopes installed for this process.
         if launchIndex (Target_PID) /= 0 then
            declare
               Held : Launch_State renames Launches.Values (launchIndex (Target_PID));
            begin
               Net_Cnt := Held.Network_Count;
               for I in 1 .. Held.Network_Count loop
                  declare
                     NS : CuBit.Network_Authority.Scope renames Held.Network (I);
                  begin
                     if Net_Sum_Len > 0 then
                        Append_Net (", ");
                     end if;
                     case NS.Action is
                        when CuBit.Network_Authority.Listen_TCP =>
                           Append_Net ("LISTEN tcp:");
                           Append_Net (U16_Img (NS.First_Port));
                           if NS.Last_Port > NS.First_Port then
                              Append_Net ("-" & U16_Img (NS.Last_Port));
                           end if;
                        when CuBit.Network_Authority.Connect_TCP =>
                           Append_Net ("CONNECT tcp:");
                           Append_Net (U16_Img (NS.First_Port));
                           if NS.Last_Port > NS.First_Port then
                              Append_Net ("-" & U16_Img (NS.Last_Port));
                           end if;
                           if NS.Resolve_Names then
                              Append_Net ("+dns");
                           end if;
                        when CuBit.Network_Authority.Connect_UDP =>
                           Append_Net ("UDP:");
                           Append_Net (U16_Img (NS.First_Port));
                           if NS.Last_Port > NS.First_Port then
                              Append_Net ("-" & U16_Img (NS.Last_Port));
                           end if;
                        when CuBit.Network_Authority.Resolve =>
                           Append_Net ("DNS");
                     end case;
                  end;
               end loop;
               for I in 1 .. Held.Scope_Count loop
                  if Held.Scopes (I).Service = SERVICE_FS then
                     FS_Cnt := FS_Cnt + 1;
                     if FS_Sum_Len > 0 then
                        Append_FS (", ");
                     end if;
                     if (Held.Scopes (I).Rights and 2) /= 0 then
                        Append_FS ("RW ");
                     else
                        Append_FS ("RO ");
                     end if;
                     if Held.Scopes (I).Length > 0 then
                        Append_FS (Held.Scopes (I).Prefix (1 .. Held.Scopes (I).Length));
                     else
                        Append_FS ("@system/");
                     end if;
                  end if;
               end loop;
            end;
         end if;
      end if;

      if Eff_Domain = DI.No_Domain then
         Eff_Domain := DI.System_Domain;
      end if;
      DR.Lookup (Domains_State, Eff_Domain, Found_Dom, Rec);
      if not Found_Dom then
         return;
      end if;

      Claims := DR.Effective_Claims (Domains_State, Eff_Domain);
      Snap.Domain_Word := DI.To_Word (Rec.Identity);
      Snap.Parent_Word := DI.To_Word (Rec.Parent);
      Snap.Now_Ms := CuBit.Monotonic.Milliseconds;
      Snap.Accent_RGB := Rec.Accent_RGB;
      Snap.Rank := Unsigned_8 (Rec.Spec.Rank);
      Snap.Depth := Unsigned_8 (Rec.Depth);
      Snap.Subdomain_Budget := Unsigned_8 (Rec.Spec.Envelope.Subdomain_Budget);
      Snap.Max_Connections := Unsigned_16 (Rec.Spec.Envelope.Network.Max_Connections);
      Snap.Listen_Port_First := Unsigned_16 (Rec.Spec.Envelope.Network.Listen_Port_First);
      Snap.Listen_Port_Last := Unsigned_16 (Rec.Spec.Envelope.Network.Listen_Port_Last);
      Snap.FS_Scope_Count := Unsigned_8 (Natural'Min (FS_Cnt, 255));
      Snap.Net_Scope_Count := Unsigned_8 (Natural'Min (Net_Cnt, 255));
      Snap.Zone_Label := Rec.Label;
      Snap.Zone_Label_Len := Unsigned_8 (Rec.Label_Len);

      Snap.Principal_Kind :=
        (case Rec.Kind is
            when DP.System_Principal => 0,
            when DP.Machine_Owner    => 1,
            when DP.Admin_User       => 2,
            when DP.Standard_User    => 3,
            when DP.Autonomous_Agent => 4,
            when DP.Ephemeral_Guest  => 5);
      Snap.Auth_Level :=
        (case Claims.Auth is
            when DP.Unauthenticated => 0,
            when DP.Password_Or_PIN => 1,
            when DP.Hardware_Key    => 2,
            when DP.Federated_MFA   => 3);
      Snap.Presence :=
        (case Claims.Presence is
            when DP.Unattended     => 0,
            when DP.Remote         => 1,
            when DP.Local_Keyboard => 2,
            when DP.Local_Touch    => 3);

      Flags := DCA.Auth_Flag_Active
        or (if Rec.Identity = DI.System_Domain then DCA.Auth_Flag_Is_System else 0)
        or (if Rec.Frozen then DCA.Auth_Flag_Frozen else 0)
        or (if Rec.Spec.Shielded then DCA.Auth_Flag_Shielded else 0)
        or (if Rec.Spec.Envelope.Network.Profile /= DP.No_Network
            then DCA.Auth_Flag_Allow_Net or DCA.Auth_Flag_Allow_DNS else 0)
        or (if Rec.Spec.Envelope.Network.Allow_LAN then DCA.Auth_Flag_Allow_LAN else 0)
        or (if Rec.Spec.Envelope.Storage.Allow_Write then DCA.Auth_Flag_Allow_Write else 0)
        or (if Rec.Spec.Envelope.Storage.Allow_System_RO then DCA.Auth_Flag_System_RO else 0)
        or (if Rec.Spec.Envelope.Storage.Ephemeral then DCA.Auth_Flag_Ephemeral else 0)
        or (if Rec.Spec.Unlock_Claims.Min_Auth >= DP.Hardware_Key then DCA.Auth_Flag_Require_HW else 0)
        or (if Claims.Confirmed_Recently then DCA.Auth_Flag_Confirmed else 0)
        or (if Rec.Spec.Envelope.Allow_Debug_Observe then DCA.Auth_Flag_Allow_Debug else 0);
      Snap.Flags := Flags;

      Roles :=
        (if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Desktop) then DCA.Role_Bit_Desktop else 0)
        or (if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Filesystem) then DCA.Role_Bit_Filesystem else 0)
        or (if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Netstack) then DCA.Role_Bit_Netstack else 0)
        or (if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Mixer) then DCA.Role_Bit_Mixer else 0)
        or (if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Config) then DCA.Role_Bit_Config else 0)
        or (if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Secrets) then DCA.Role_Bit_Secrets else 0)
        or (if Rec.Spec.Envelope.Allowed_Roles (DP.Role_Printer) then DCA.Role_Bit_Printer else 0)
        or (if Rec.Spec.Envelope.Allow_Debug_Observe then DCA.Role_Bit_Debug else 0);
      Snap.Allowed_Roles_Mask := Roles;

      declare
         Home : constant String := Domain_Home_Of (Eff_Domain);
         Root : constant String :=
           (if Rec.Identity = DI.System_Domain then "@system/ (full system root)"
            elsif Home'Length > 0 then Home
            elsif not Rec.Spec.Envelope.Storage.Has_Root then "(no storage root)"
            else "@system/zones/");
      begin
         Set_Field (Snap.Storage_Root'Address, DCA.Max_Storage_Root_Bytes, Snap.Storage_Root_Len, Root);
      end;

      if FS_Sum_Len = 0 then
         if Rec.Identity = DI.System_Domain then
            Append_FS ("System service (unrestricted FS ceiling)");
         elsif Target_PID = No_Process then
            Append_FS (if Rec.Spec.Envelope.Storage.Has_Root
                       then (if Rec.Spec.Envelope.Storage.Allow_Write
                             then "Zone ceiling: RW home + RO @system/Assets"
                             else "Zone ceiling: RO home only")
                       else "Zone ceiling: deny-all filesystem");
         else
            Append_FS ("(no manifest FS scopes)");
         end if;
      end if;
      Set_Field (Snap.FS_Summary'Address, DCA.Max_FS_Summary_Bytes, Snap.FS_Summary_Len, FS_Sum (1 .. FS_Sum_Len));
      Set_Field (Snap.Net_Summary'Address, DCA.Max_Net_Summary_Bytes, Snap.Net_Summary_Len, Net_Sum (1 .. Net_Sum_Len));

      declare
         Z_Name : constant String := String (Rec.Label (1 .. Rec.Label_Len));
         Why    : constant String :=
           (if Rec.Frozen then
               "FROZEN: " & Z_Name & " Zone locked (broker operations denied)"
            elsif Rec.Identity = DI.System_Domain then
               "Trusted Base: System service (full broker ceiling)"
            elsif Rec.Spec.Shielded and then Rec.Spec.Envelope.Network.Profile = DP.No_Network then
               "Manifest & " & Z_Name & " Zone (Shielded, Offline, HW-key gated)"
            elsif Rec.Spec.Shielded then
               "Manifest & " & Z_Name & " Zone (Shielded, public net only, no LAN)"
            else
               "Manifest & " & Z_Name & " Zone (isolated home, RO @system assets)");
      begin
         Set_Field (Snap.Basis'Address, DCA.Max_Basis_Bytes, Snap.Basis_Len, Why);
      end;

      OK := True;
   end Build_Authority_Snapshot;

   procedure Handle_Domain_Control (Sender : Process_ID; Msg : Message) is
      use type Domain_ABI.Outcome;
      Is_System_Caller     : constant Boolean :=
        Msg.senderDomain = DI.System_Domain;
      Has_Control_Badge    : constant Boolean :=
        Msg.authorityTag = DCA.Domain_Control_Tag;
      Is_Domain_Controller : constant Boolean :=
        Is_System_Caller or else Has_Control_Badge;
      Is_Observer          : constant Boolean :=
        Is_Domain_Controller or else PO.Is_Observer (Msg.authorityTag);
   begin
      Sync_Secrets_Broker_If_Ready;
      Sync_Models_Broker_If_Ready;

      case Msg.tag.label is
         when DCA.Op_Domain_List =>
            if not Is_Observer then
               Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
               return;
            end if;
            declare
               Entries : DR.Trust_Map_Array;
               Count   : DR.Domain_Count;
               Loan    : MO.Memory := MO.No_Memory;
               Addr    : System.Address;
               Mapped  : Unsigned_64;
               OK      : Boolean := False;
            begin
               DR.Snapshot_Trust_Map (Domains_State, Entries, Count);
               if HIPC.Offers (Msg) and then Count > 0 then
                  CuBit.Memory_Loans.Map_Offered
                    (Sender, Unsigned_64 (Count) * (DCA.Trust_Map_Entry'Size / 8),
                     Writable => True, Mem => Loan, Base => Addr,
                     Mapped_Bytes => Mapped, OK => OK);
                  if not OK then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  declare
                     Out_Arr : array (1 .. Count) of DCA.Trust_Map_Entry
                       with Import, Address => Addr;
                  begin
                     for I in 1 .. Count loop
                        Out_Arr (I) := Entries (I);
                     end loop;
                  end;
                  CuBit.Memory_Loans.Close_Mapped (Loan);
               end if;
               Reply_Domain_Control (Sender, DCA.Reply_Broker_OK, Unsigned_64 (Count), 0);
            end;

         when DCA.Op_Domain_Inspect =>
            declare
               Target  : constant DI.Domain_Identity := DI.From_Word (Msg.words (0));
               Found   : Boolean;
               Rec     : DR.Domain_Record;
               Entries : DR.Trust_Map_Array;
               Count   : DR.Domain_Count;
               Loan    : MO.Memory := MO.No_Memory;
               Addr    : System.Address;
               Mapped  : Unsigned_64;
               OK      : Boolean := False;
            begin
               if not Is_Observer and then Target /= Msg.senderDomain then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                  return;
               end if;
               DR.Lookup (Domains_State, Target, Found, Rec);
               if not Found then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               DR.Snapshot_Trust_Map (Domains_State, Entries, Count);
               for I in 1 .. Count loop
                  if Entries (I).Domain_Word = DI.To_Word (Target) then
                     if HIPC.Offers (Msg) then
                        CuBit.Memory_Loans.Map_Offered
                          (Sender, DCA.Trust_Map_Entry'Size / 8,
                           Writable => True, Mem => Loan, Base => Addr,
                           Mapped_Bytes => Mapped, OK => OK);
                        if not OK then
                           Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                           return;
                        end if;
                        declare
                           Out_Entry : DCA.Trust_Map_Entry
                             with Import, Address => Addr;
                        begin
                           Out_Entry := Entries (I);
                        end;
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                     end if;
                     Reply_Domain_Control
                       (Sender, DCA.Reply_Broker_OK,
                        Unsigned_64 (Entries (I).Flags),
                        Unsigned_64 (Entries (I).Process_Count));
                     return;
                  end if;
               end loop;
               Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
            end;

         when DCA.Op_Domain_Authority =>
            declare
               Q        : DCA.Authority_Query;
               Q_Valid  : Boolean := False;
               Req_PID  : Process_ID := No_Process;
               Req_Dom  : DI.Domain_Identity := DI.No_Domain;
               Snap     : DCA.Authority_Snapshot;
               Built_OK : Boolean := False;
               Loan     : MO.Memory := MO.No_Memory;
               Addr     : System.Address;
               Mapped   : Unsigned_64;
               Map_OK   : Boolean := False;
            begin
               DCA.Decode_Authority_Query
                 (DCI.Words_Of (Msg), Natural (Msg.tag.length), Q, Q_Valid);
               if not Q_Valid then
                  --  Allow 0-word shorthand for "self".
                  Q := (Target_PID => 0, Target_Domain => DI.No_Domain);
               end if;
               if Q.Target_PID = 0 and then Q.Target_Domain = DI.No_Domain then
                  if Msg.senderDomain = DI.No_Domain then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                     return;
                  end if;
                  Req_PID := Sender;
                  Req_Dom := Msg.senderDomain;
               elsif Q.Target_PID /= 0 then
                  Req_PID := From_Word (Q.Target_PID);
                  Req_Dom := Q.Target_Domain;
                  if not Is_System_Caller and then not Is_Observer
                    and then Req_PID /= Sender
                  then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                     return;
                  end if;
               else
                  Req_PID := No_Process;
                  Req_Dom := Q.Target_Domain;
                  if not Is_System_Caller and then not Is_Observer
                    and then Req_Dom /= Msg.senderDomain
                  then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                     return;
                  end if;
               end if;

               Build_Authority_Snapshot (Req_PID, Req_Dom, Snap, Built_OK);
               if not Built_OK then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               if HIPC.Offers (Msg) then
                  CuBit.Memory_Loans.Map_Offered
                    (Sender, DCA.Authority_Snapshot'Size / 8,
                     Writable => True, Mem => Loan, Base => Addr,
                     Mapped_Bytes => Mapped, OK => Map_OK);
                  if not Map_OK then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  declare
                     Out_Snap : DCA.Authority_Snapshot with Import, Address => Addr;
                  begin
                     Out_Snap := Snap;
                  end;
                  CuBit.Memory_Loans.Close_Mapped (Loan);
               end if;
               Reply_Domain_Control
                 (Sender, DCA.Reply_Broker_OK,
                  Snap.Domain_Word, Unsigned_64 (Snap.Flags));
            end;

         when DCA.Op_Domain_Spawn_Sub =>
            declare
               Sp        : DCA.Spawn_Sub_Spec;
               Sp_Valid  : Boolean;
               Parent_Id : DI.Domain_Identity;
               Found     : Boolean;
               Parent    : DR.Domain_Record;
               Req_Spec  : DP.Domain_Spec;
               Created   : Dom.Create_Result;
               Reg_OK    : Boolean;
               Seg_Id    : DP.Path_Segment_Id;
               New_Kind  : DP.Principal_Kind;
               use type DP.Auth_Strength;
               use type DP.Path_Segment_Id;
               use type DP.Principal_Kind;
            begin
               DCA.Decode_Spawn_Sub (DCI.Words_Of (Msg), Natural (Msg.tag.length), Sp, Sp_Valid);
               if not H.Valid (PH.Domain_Authority) or else not Sp_Valid then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               Parent_Id := Sp.Parent_Domain;
               Seg_Id := DP.Path_Segment_Id (Sp.Storage.Segment_Id);
               --  Optional 128-byte loaned Domain_Create_Meta carrying custom
               --  caller-chosen Zone label, accent RGB, child subpath, and
               --  delegated inbound listen port range (CTX-002.3 / Phase 3B).
               declare
                  Has_Custom_Meta    : Boolean := False;
                  Custom_Label       : String (1 .. DCA.Max_Label_Bytes) := [others => ' '];
                  Custom_Len         : Natural range 0 .. DCA.Max_Label_Bytes := 0;
                  Custom_Accent      : Unsigned_32 := 0;
                  Has_Custom_Subpath : Boolean := False;
                  Custom_Subpath     : String (1 .. DCA.Max_Sub_Path_Bytes) := [others => ' '];
                  Custom_Subpath_Len : Natural range 0 .. DCA.Max_Sub_Path_Bytes := 0;
                  Meta_Listen_First  : Unsigned_16 := 0;
                  Meta_Listen_Last   : Unsigned_16 := 0;

                  function Dom_Tag_Image (Id : DI.Domain_Identity) return String is
                     Img : constant String := Unsigned_64'Image (DI.To_Word (Id));
                  begin
                     return (if Img'Length > 0 and then Img (Img'First) = ' '
                             then Img (Img'First + 1 .. Img'Last) else Img);
                  end Dom_Tag_Image;

                  procedure Revoke_Quietly (Id : DI.Domain_Identity) is
                     Ignore_Rev : constant Domain_ABI.Outcome :=
                       Dom.Revoke (PH.Domain_Authority, Id);
                     pragma Unreferenced (Ignore_Rev);
                  begin
                     null;
                  end Revoke_Quietly;

                  --  Build a requested Domain_Spec from Base and wire Spawn_Sub_Spec.
                  --  When Clamp_To_Base is True (principal roots), monotonically
                  --  attenuates against the template ceiling (SEC-027.2); otherwise
                  --  populates exact requested bounds for DP.Can_Spawn_Subdomain.
                  function Build_Spawn_Spec
                    (Base          : DP.Domain_Spec;
                     Clamp_To_Base : Boolean) return DP.Domain_Spec
                  is
                     S              : DP.Domain_Spec := Base;
                     Req_Listen     : Boolean := False;
                     Req_Port_First : DP.Port_Number := DP.No_Port;
                     Req_Port_Last  : DP.Port_Number := DP.No_Port;
                     Req_Net        : DP.Network_Ceiling;
                  begin
                     if Sp.Network.Allow_Network and then Sp.Network.Allow_Listen then
                        if Meta_Listen_First >= 1 and then Meta_Listen_Last >= Meta_Listen_First then
                           Req_Listen := True;
                           Req_Port_First := DP.Port_Number (Meta_Listen_First);
                           Req_Port_Last  := DP.Port_Number (Meta_Listen_Last);
                        elsif Meta_Listen_First = 0 and then Meta_Listen_Last = 0 then
                           if Base.Envelope.Network.Allow_Listen then
                              Req_Listen := True;
                              Req_Port_First := Base.Envelope.Network.Listen_Port_First;
                              Req_Port_Last  := Base.Envelope.Network.Listen_Port_Last;
                           elsif not Clamp_To_Base then
                              --  Preserve escalation attempt so DP.Can_Spawn_Subdomain denies it.
                              Req_Listen := True;
                              Req_Port_First := 1;
                              Req_Port_Last  := 65535;
                           end if;
                        end if;
                     end if;

                     if not Sp.Network.Allow_Network then
                        Req_Net := DP.No_Network_Ceiling;
                     elsif Sp.Network.Allow_LAN_RFC1918 then
                        Req_Net :=
                          (Profile           => DP.Standard_Outbound,
                           Allow_LAN         => True,
                           Max_Connections   => Base.Envelope.Network.Max_Connections,
                           Allow_Listen      => Req_Listen,
                           Listen_Port_First => Req_Port_First,
                           Listen_Port_Last  => Req_Port_Last);
                     else
                        Req_Net :=
                          (Profile           => DP.Public_Web_Only,
                           Allow_LAN         => False,
                           Max_Connections   => Base.Envelope.Network.Max_Connections,
                           Allow_Listen      => Req_Listen,
                           Listen_Port_First => Req_Port_First,
                           Listen_Port_Last  => Req_Port_Last);
                     end if;

                     if Sp.Headless then
                        S.Envelope.Allowed_Roles :=
                          DP.Strip_Desktop_Roles (S.Envelope.Allowed_Roles);
                     end if;
                     if Sp.Require_Hardware_Key then
                        S.Unlock_Claims.Require_Auth := True;
                        if S.Unlock_Claims.Min_Auth < DP.Hardware_Key then
                           S.Unlock_Claims.Min_Auth := DP.Hardware_Key;
                        end if;
                        S.Unlock_Claims.Require_Local_Presence := True;
                        S.Unlock_Claims.Require_Recent_Confirm := True;
                     end if;
                     if Clamp_To_Base then
                        S.Shielded := Base.Shielded or else Sp.Shielded;
                        S.Rank := DP.Classification_Rank'Max (Base.Rank, DP.Classification_Rank (Sp.Rank));
                        S.Envelope.Subdomain_Budget :=
                          DP.Subdomain_Depth'Min
                            (Base.Envelope.Subdomain_Budget, DP.Subdomain_Depth (Sp.Subdomain_Budget));
                        S.Envelope.Allow_Subdomains :=
                          Base.Envelope.Allow_Subdomains and then S.Envelope.Subdomain_Budget > 0;
                        S.Envelope.Network := DP.Attenuate_Network (Base.Envelope.Network, Req_Net);
                        S.Envelope.Storage.Has_Root :=
                          Base.Envelope.Storage.Has_Root and then Sp.Storage.Has_Root;
                        S.Envelope.Storage.Allow_Write :=
                          Base.Envelope.Storage.Allow_Write
                          and then Sp.Storage.Allow_Write
                          and then S.Envelope.Storage.Has_Root;
                        S.Envelope.Storage.Allow_System_RO :=
                          Base.Envelope.Storage.Allow_System_RO and then Sp.Storage.Allow_System_RO;
                        S.Envelope.Storage.Ephemeral :=
                          Base.Envelope.Storage.Ephemeral or else Sp.Storage.Ephemeral;
                        if not S.Envelope.Storage.Has_Root then
                           S.Envelope.Storage.Root_Path := DP.Empty_Path;
                        elsif Seg_Id /= DP.No_Segment then
                           S.Envelope.Storage.Root_Path :=
                             (Depth    => 2,
                              Segments => [1 => DR.Seg_Domains, 2 => Seg_Id, others => DP.No_Segment]);
                        end if;
                     else
                        S.Shielded := Sp.Shielded;
                        S.Rank := DP.Classification_Rank (Sp.Rank);
                        S.Envelope.Subdomain_Budget := DP.Subdomain_Depth (Sp.Subdomain_Budget);
                        S.Envelope.Allow_Subdomains := S.Envelope.Subdomain_Budget > 0;
                        S.Envelope.Network := Req_Net;
                        S.Envelope.Storage.Has_Root := Sp.Storage.Has_Root;
                        S.Envelope.Storage.Allow_Write := Sp.Storage.Allow_Write;
                        S.Envelope.Storage.Allow_System_RO := Sp.Storage.Allow_System_RO;
                        S.Envelope.Storage.Ephemeral := Sp.Storage.Ephemeral;
                        if not S.Envelope.Storage.Has_Root then
                           S.Envelope.Storage.Root_Path := DP.Empty_Path;
                        elsif Seg_Id /= DP.No_Segment
                          and then S.Envelope.Storage.Root_Path.Depth < DP.Max_Path_Segments
                        then
                           S.Envelope.Storage.Root_Path.Depth := S.Envelope.Storage.Root_Path.Depth + 1;
                           S.Envelope.Storage.Root_Path.Segments
                             (S.Envelope.Storage.Root_Path.Depth) := Seg_Id;
                        end if;
                     end if;
                     return S;
                  end Build_Spawn_Spec;
               begin
                  if HIPC.Offers (Msg) then
                     declare
                        Meta_Loan   : MO.Memory := MO.No_Memory;
                        Meta_Addr   : System.Address;
                        Meta_Mapped : Unsigned_64;
                        Meta_OK     : Boolean := False;
                     begin
                        CuBit.Memory_Loans.Map_Offered
                          (Sender, DCA.Domain_Create_Meta'Size / 8,
                           Writable => False, Mem => Meta_Loan, Base => Meta_Addr,
                           Mapped_Bytes => Meta_Mapped, OK => Meta_OK);
                        if Meta_OK then
                           declare
                              M     : DCA.Domain_Create_Meta with Import, Address => Meta_Addr;
                              L     : constant Natural := Natural (M.Label_Len);
                              Clean : Boolean := L in 1 .. DCA.Max_Label_Bytes;
                              SL    : constant Natural := Natural (M.Sub_Path_Len);
                           begin
                              if Clean then
                                 for J in 1 .. L loop
                                    if M.Label (J) not in ' ' .. '~' then
                                       Clean := False;
                                       exit;
                                    end if;
                                    Custom_Label (J) := M.Label (J);
                                 end loop;
                              end if;
                              if Clean then
                                 Has_Custom_Meta := True;
                                 Custom_Len := L;
                                 Custom_Accent := M.Accent_RGB and 16#00FF_FFFF#;
                              end if;
                              if SL in 1 .. DCA.Max_Sub_Path_Bytes then
                                 declare
                                    Cand : String (1 .. SL);
                                 begin
                                    for J in 1 .. SL loop
                                       Cand (J) := M.Sub_Path (J);
                                    end loop;
                                    if Zone_Config.Safe_Relative_Subpath (Cand) then
                                       Has_Custom_Subpath := True;
                                       Custom_Subpath (1 .. SL) := Cand;
                                       Custom_Subpath_Len := SL;
                                    end if;
                                 end;
                              end if;
                              Meta_Listen_First := M.Listen_Port_First;
                              Meta_Listen_Last  := M.Listen_Port_Last;
                           end;
                           CuBit.Memory_Loans.Close_Mapped (Meta_Loan);
                        end if;
                     end;
                  end if;

                  if Parent_Id = DI.No_Domain then
                     --  Slice A: Mint a new isolated Principal Root Domain.
                     New_Kind := From_Wire_Principal (Sp.Principal);
                     declare
                        Mint_Auth : DR.Vetted_Control_Decision;
                        Tmpl      : Principal_Template_Record renames Principal_Templates (New_Kind);
                     begin
                        DR.Authorize_Mint_Principal
                          (Domains_State, Msg.senderDomain, Has_Control_Badge, New_Kind, Mint_Auth);
                        if not DR.Is_Authorized (Mint_Auth) then
                           Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                           return;
                        end if;
                        Req_Spec := Build_Spawn_Spec
                          ((if Tmpl.Loaded then Tmpl.Spec else DR.Minimal_Fallback_Spec),
                           Clamp_To_Base => True);

                        declare
                           Root_Label : constant String :=
                             (if Has_Custom_Meta and then Custom_Len > 0
                              then Custom_Label (1 .. Custom_Len)
                              elsif Tmpl.Loaded and then Tmpl.Label_Len > 0
                              then Tmpl.Label (1 .. Tmpl.Label_Len)
                              else (case New_Kind is
                                       when DP.Machine_Owner    => "Owner",
                                       when DP.Admin_User       => "Admin",
                                       when DP.Autonomous_Agent => "Agent",
                                       when DP.Ephemeral_Guest  => "Guest",
                                       when others              => "User"));
                           Root_Accent : constant Unsigned_32 :=
                             (if Has_Custom_Meta and then Custom_Accent /= 0
                              then Custom_Accent
                              elsif Tmpl.Loaded then Tmpl.Accent_RGB
                              else (case New_Kind is
                                       when DP.Autonomous_Agent => DR.Accent_Agent,
                                       when DP.Ephemeral_Guest  => DR.Accent_Guest,
                                       when DP.Admin_User       => DR.Accent_Admin,
                                       when others              => DR.Accent_User));
                           Is_Work_Agent : constant Boolean :=
                             New_Kind = DP.Autonomous_Agent and then Sp.Storage.Agent_Work_Scope;
                           Raw_Prefix : constant String :=
                             (if Is_Work_Agent then "@system/work"
                              elsif Has_Custom_Meta and then Custom_Len > 0
                              then "@system/zones/" & Zone_Slug_Of (Custom_Label (1 .. Custom_Len))
                              elsif Tmpl.Loaded and then Tmpl.Home_Len > 0
                              then Tmpl.Home (1 .. Tmpl.Home_Len)
                              else "@system/zones/user");
                           Tmpl_RW : constant String :=
                             (if Tmpl.Loaded and then Tmpl.RW_Len > 0
                              then Tmpl.Extra_RW (1 .. Tmpl.RW_Len) else "");
                           Tmpl_RO : constant String :=
                             (if Tmpl.Loaded and then Tmpl.RO_Len > 0
                              then Tmpl.Extra_RO (1 .. Tmpl.RO_Len) else "");
                        begin
                           if not Is_Work_Agent and then Has_Custom_Meta
                             and then Domain_Home_In_Use (Raw_Prefix)
                           then
                              Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                              return;
                           end if;

                           Created := Dom.Create (PH.Domain_Authority, DI.No_Domain, Req_Spec.Shielded);
                           if Created.Outcome /= Domain_ABI.Done then
                              Reply_Domain_Control (Sender, DCA.Reply_Broker_Full);
                              return;
                           end if;

                           declare
                              Root_Prefix : constant String :=
                                (if not Is_Work_Agent and then Domain_Home_In_Use (Raw_Prefix)
                                 then Raw_Prefix & "-" & Dom_Tag_Image (Created.Domain)
                                 else Raw_Prefix);
                           begin
                              DR.Register_Root_Domain
                                (Domains_State, Created.Domain, Root_Label, Root_Accent,
                                 Req_Spec, Reg_OK, Kind => New_Kind, Isolate_Claims => True);
                              if not Reg_OK then
                                 Revoke_Quietly (Created.Domain);
                                 Reply_Domain_Control (Sender, DCA.Reply_Broker_Full);
                                 return;
                              end if;
                              Push_Broker_Ceilings
                                (Created.Domain, Req_Spec, Root_Prefix,
                                 Extra_RW            => Tmpl_RW,
                                 Extra_RO            => Tmpl_RO,
                                 Include_Personal_RO =>
                                   New_Kind = DP.Autonomous_Agent and then Sp.Storage.Agent_Personal_RO);
                              FS_Ensure_Path_Tree (Root_Prefix);
                           end;
                        end;
                     end;
                     Reply_Domain_Control
                       (Sender, DCA.Reply_Broker_OK, DI.To_Word (Created.Domain), 0);
                     return;
                  end if;

                  declare
                     Sub_Auth : DR.Vetted_Control_Decision;
                  begin
                     DR.Authorize_Spawn_Subdomain
                       (Domains_State, Msg.senderDomain, Has_Control_Badge, Parent_Id, Sub_Auth);
                     if not DR.Is_Authorized (Sub_Auth) then
                        Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                        return;
                     end if;
                  end;
                  DR.Lookup (Domains_State, Parent_Id, Found, Parent);
                  if not Found then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  Req_Spec := Build_Spawn_Spec (Parent.Spec, Clamp_To_Base => False);
                  if not DP.Can_Spawn_Subdomain (Parent.Spec, Req_Spec) then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                     return;
                  end if;

                  Created := Dom.Create (PH.Domain_Authority, Parent_Id, Req_Spec.Shielded);
                  if Created.Outcome /= Domain_ABI.Done then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Full);
                     return;
                  end if;
                  DR.Register_Subdomain
                    (Domains_State, Parent_Id, Created.Domain,
                     (if Has_Custom_Meta and then Custom_Len > 0
                      then Custom_Label (1 .. Custom_Len) else "Subdomain"),
                     (if Has_Custom_Meta and then Custom_Accent /= 0
                      then Custom_Accent else Parent.Accent_RGB),
                     Req_Spec, Reg_OK);
                  if not Reg_OK then
                     Revoke_Quietly (Created.Domain);
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                     return;
                  end if;
                  declare
                     Parent_Home : constant String := Domain_Home_Of (Parent_Id);
                     Sub_Slug    : constant String :=
                       (if Has_Custom_Meta and then Custom_Len > 0
                        then Zone_Slug_Of (Custom_Label (1 .. Custom_Len)) else "sub");
                     Sub_Prefix  : constant String :=
                       (if not Req_Spec.Envelope.Storage.Has_Root or else Parent_Home'Length = 0
                        then ""
                        elsif Has_Custom_Subpath and then Custom_Subpath_Len > 0
                        then Parent_Home & "/" & Custom_Subpath (1 .. Custom_Subpath_Len)
                        else Parent_Home & "/" & Sub_Slug & "-" & Dom_Tag_Image (Created.Domain));
                  begin
                     Push_Broker_Ceilings (Created.Domain, Req_Spec, Sub_Prefix);
                     if Sub_Prefix'Length > 0 then
                        FS_Ensure_Path_Tree (Sub_Prefix);
                     end if;
                  end;
                  Reply_Domain_Control
                    (Sender, DCA.Reply_Broker_OK, DI.To_Word (Created.Domain), 0);
               end;
            end;

         when DCA.Op_Domain_Freeze | DCA.Op_Domain_Unfreeze | DCA.Op_Domain_Revoke =>
            declare
               Target     : constant DI.Domain_Identity := DI.From_Word (Msg.words (0));
               Ctrl_Auth  : DR.Vetted_Control_Decision;
               K_Res      : Domain_ABI.Outcome;
               Reg_OK     : Boolean;
               Frz_Cnt    : DR.Domain_Count;
               Rev_Cnt    : DR.Domain_Count;
               Sub_Ids   : array (DR.Domain_Index) of DI.Domain_Identity := [others => DI.No_Domain];
               Sub_Count : DR.Domain_Count := 0;
               pragma Warnings (Off, Reg_OK);
               pragma Warnings (Off, Frz_Cnt);
            begin
               if not H.Valid (PH.Domain_Authority) or else Msg.tag.length < 1 or else
                  Target = DI.No_Domain or else Target = DI.System_Domain
               then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               DR.Authorize_Control_Target
                 (Domains_State, Msg.senderDomain, Has_Control_Badge, Target, Ctrl_Auth);
               if not DR.Is_Authorized (Ctrl_Auth) then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                  return;
               end if;
               --  Snapshot Target and every descendant before mutating Domains_State.
               for I in DR.Domain_Index loop
                  if Domains_State.Slots (I).Used
                    and then Domains_State.Slots (I).Identity /= DI.System_Domain
                    and then DR.Is_Within_Subtree
                               (Domains_State, Domains_State.Slots (I).Identity, Target)
                    and then Sub_Count < DR.Max_Domains
                  then
                     Sub_Count := Sub_Count + 1;
                     Sub_Ids (Sub_Count) := Domains_State.Slots (I).Identity;
                  end if;
               end loop;

               if Msg.tag.label = DCA.Op_Domain_Freeze then
                  K_Res := Dom.Freeze (PH.Domain_Authority, Target);
                  if K_Res /= Domain_ABI.Done then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  DR.Freeze_Subtree (Domains_State, Target, Frz_Cnt);
                  if Sub_Count = 0 then
                     Broadcast_Domain_Lifecycle (DCA.Op_Freeze_Domain, Target);
                  else
                     for K in 1 .. Sub_Count loop
                        Broadcast_Domain_Lifecycle (DCA.Op_Freeze_Domain, Sub_Ids (K));
                     end loop;
                  end if;
               elsif Msg.tag.label = DCA.Op_Domain_Unfreeze then
                  declare
                     T_Found : Boolean;
                     T_Rec   : DR.Domain_Record;
                  begin
                     DR.Lookup (Domains_State, Target, T_Found, T_Rec);
                     if T_Found and then T_Rec.Parent /= DI.No_Domain
                       and then T_Rec.Parent /= DI.System_Domain
                       and then DR.Any_Ancestor_Frozen (Domains_State, T_Rec.Parent)
                     then
                        Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                        return;
                     end if;
                  end;
                  K_Res := Dom.Unfreeze (PH.Domain_Authority, Target);
                  if K_Res /= Domain_ABI.Done then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  DR.Set_Frozen (Domains_State, Target, False, Reg_OK);
                  Broadcast_Domain_Lifecycle (DCA.Op_Unfreeze_Domain, Target);
               else
                  K_Res := Dom.Revoke (PH.Domain_Authority, Target);
                  if K_Res /= Domain_ABI.Done then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  DR.Revoke_Subtree (Domains_State, Target, Rev_Cnt);
                  Clear_Domain_Home (Target);
                  if Active_Seat_Domain = Target
                    or else (Active_Seat_Domain /= DI.No_Domain
                             and then not DR.Contains (Domains_State, Active_Seat_Domain))
                  then
                     Active_Seat_Domain := DI.No_Domain;
                  end if;
                  if Sub_Count = 0 then
                     Broadcast_Domain_Lifecycle (DCA.Op_Revoke_Domain, Target);
                  else
                     for K in 1 .. Sub_Count loop
                        Clear_Domain_Home (Sub_Ids (K));
                        Broadcast_Domain_Lifecycle (DCA.Op_Revoke_Domain, Sub_Ids (K));
                     end loop;
                  end if;
               end if;
               Reply_Domain_Control (Sender, DCA.Reply_Broker_OK);
            end;

         when DCA.Op_Domain_Create_Bridge =>
            declare
               Src_Id    : constant DI.Domain_Identity := DI.From_Word (Msg.words (0));
               Dst_Id    : constant DI.Domain_Identity := DI.From_Word (Msg.words (1));
               Guard_OK  : constant Boolean := Msg.tag.length >= 3 and then Msg.words (2) /= 0;
               Accepted  : HIPC.Accepted_Endpoint;
               K_Res     : Domain_ABI.Outcome;
            begin
               if not Is_System_Caller then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                  return;
               end if;
               if not H.Valid (PH.Domain_Authority) or else Msg.tag.length < 2 then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               if not DR.Can_Create_Bridge (Domains_State, Src_Id, Dst_Id, Guard_OK) then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                  return;
               end if;
               if HIPC.Offers (Msg) then
                  Accepted := HIPC.Accept_Endpoint
                    (HIPC.Carried_At (HIPC.Take_Offered (Sender, 1), 1));
                  if not Accepted.OK then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  K_Res := Dom.Create_Bridge (PH.Domain_Authority, Accepted.Value, Dst_Id);
                  declare
                     Ignore_Close : constant HIPC.Close_Result :=
                       HIPC.Close (Accepted.Value);
                     pragma Unreferenced (Ignore_Close);
                  begin
                     null;
                  end;
                  if K_Res /= Domain_ABI.Done then
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                     return;
                  end if;
               end if;
               Reply_Domain_Control (Sender, DCA.Reply_Broker_OK);
            end;

         when DCA.Op_Domain_Update_Claims =>
            declare
               UC         : DCA.Update_Claims_Spec;
               UC_Valid   : Boolean;
               New_Claims : DP.Principal_Claims;
               Claims_OK  : Boolean := True;
               use type DCA.Principal_ID;
            begin
               if not Is_System_Caller then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Denied);
                  return;
               end if;
               DCA.Decode_Update_Claims (DCI.Words_Of (Msg), Natural (Msg.tag.length), UC, UC_Valid);
               if not UC_Valid then
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                  return;
               end if;
               --  Slice B: Seat switch notification from Desktop.
               if UC.Seat_Switch then
                  if UC.Target_Domain = DI.No_Domain or else UC.Target_Domain = DI.System_Domain then
                     Active_Seat_Domain := DI.No_Domain;
                  elsif DR.Contains (Domains_State, UC.Target_Domain) then
                     Active_Seat_Domain := UC.Target_Domain;
                  else
                     Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                     return;
                  end if;
                  Reply_Domain_Control (Sender, DCA.Reply_Broker_OK);
                  return;
               end if;
               New_Claims :=
                 (Authenticated      => UC.Principal_Id /= DCA.No_Principal,
                  Principal_Id       => UC.Principal_Id,
                  Auth               => From_Wire_Auth (UC.Auth),
                  Presence           => From_Wire_Presence (UC.Presence),
                  Confirmed_Recently => UC.Confirmed_Recently,
                  Issuer             => From_Wire_Issuer (UC.Issuer));
               declare
                  Targeted : constant Boolean :=
                    UC.Has_Target and then UC.Target_Domain /= DI.No_Domain;
               begin
                  if Targeted then
                     if UC.Principal_Id = DCA.No_Principal then
                        DR.Lock_Principal_Claims (Domains_State, UC.Target_Domain, Claims_OK);
                     else
                        DR.Update_Domain_Claims (Domains_State, UC.Target_Domain, New_Claims, Claims_OK);
                     end if;
                     if not Claims_OK then
                        Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
                        return;
                     end if;
                  else
                     DR.Update_Claims (Domains_State, New_Claims);
                  end if;
                  for I in DR.Domain_Index loop
                     if Domains_State.Slots (I).Used
                       and then Domains_State.Slots (I).Identity /= DI.System_Domain
                       and then (not Targeted
                                 or else Domains_State.Slots (I).Identity = UC.Target_Domain
                                 or else Domains_State.Slots (I).Root_Domain = UC.Target_Domain)
                     then
                        Push_Secrets_Domain_Ceiling
                          (Domains_State.Slots (I).Identity, Domains_State.Slots (I).Spec);
                     end if;
                  end loop;
               end;
               Reply_Domain_Control (Sender, DCA.Reply_Broker_OK);
            end;

         when others =>
            Reply_Domain_Control (Sender, DCA.Reply_Broker_Invalid);
      end case;
   end Handle_Domain_Control;

   ---------------------------------------------------------------------------
   --  COMP-001.2: On-Demand Component Catalog Scanner, Activation Engine,
   --  Async Single-Flight Coalescer, Idle/Caller-Death Reaper & IPC Handlers
   ---------------------------------------------------------------------------

   procedure Read_U16_LE (Buf : Storage_Array; Off : Storage_Offset; Val : out Unsigned_16) is
      B0 : constant Unsigned_16 := Unsigned_16 (Buf (Buf'First + Off));
      B1 : constant Unsigned_16 := Unsigned_16 (Buf (Buf'First + Off + 1));
   begin
      Val := B0 or Shift_Left (B1, 8);
   end Read_U16_LE;

   procedure Read_U32_LE (Buf : Storage_Array; Off : Storage_Offset; Val : out Unsigned_32) is
      B0 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off));
      B1 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off + 1));
      B2 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off + 2));
      B3 : constant Unsigned_32 := Unsigned_32 (Buf (Buf'First + Off + 3));
   begin
      Val := B0 or Shift_Left (B1, 8) or Shift_Left (B2, 16) or Shift_Left (B3, 24);
   end Read_U32_LE;

   procedure Read_U64_LE (Buf : Storage_Array; Off : Storage_Offset; Val : out Unsigned_64) is
      Lo, Hi : Unsigned_32;
   begin
      Read_U32_LE (Buf, Off, Lo);
      Read_U32_LE (Buf, Off + 4, Hi);
      Val := Unsigned_64 (Lo) or Shift_Left (Unsigned_64 (Hi), 32);
   end Read_U64_LE;

   function Ends_With (S, Suffix : String) return Boolean is
   begin
      if S'Length < Suffix'Length then
         return False;
      end if;
      return S (S'Last - Suffix'Length + 1 .. S'Last) = Suffix;
   end Ends_With;

   procedure Scan_ELF_Interfaces (File_Name : String) is
      package FS renames CuBit.Filesystems;
      use type FS.File_Handle;
      Msg    : Message;
      Tag    : MessageTag;
      Handle : FS.File_Handle := FS.INVALID_FILE_HANDLE;
      FSize  : Unsigned_64 := 0;
      IO_Ms  : constant Unsigned_64 := 2_000;

      function Read_Chunk (Off : Unsigned_64; Count : Natural) return Boolean is
      begin
         if Count = 0 or else Count > 16_384 or else Off > FSize or else Unsigned_64 (Count) > FSize - Off then
            return False;
         end if;
         Msg := FS.Read_At_Request (Handle, Unsigned_64 (Count), Off);
         Tag := CuBit.Memory_Loans.Call_Lending
           (PH.Filesystem, Msg, Catalog_Read_Buf, Writable => True,
            Deadline => Deadline_After (IO_Ms));
         CuBit.Memory_Loans.Revoke_Peers (Catalog_Read_Buf);
         return Tag.label = FS.REPLY_OK and then Msg.words (0) = Unsigned_64 (Count);
      end Read_Chunk;

      procedure Close_File is
         C_Msg : Message := FS.Close_Request (Handle);
         C_Tag : MessageTag;
         pragma Unreferenced (C_Tag);
      begin
         if Handle /= FS.INVALID_FILE_HANDLE then
            C_Tag := capCall (PH.Filesystem, C_Msg, Deadline_After (IO_Ms));
            Handle := FS.INVALID_FILE_HANDLE;
         end if;
      end Close_File;
   begin
      if File_Name'Length = 0 or else File_Name'Length > FS.MAXIMUM_PATH_BYTES then
         return;
      end if;
      if not Catalog_Read_Ready then
         CuBit.Memory_Loans.Create_Mapped (4, Catalog_Read_Buf, Catalog_Read_Ready);
         if not Catalog_Read_Ready then
            return;
         end if;
      end if;

      declare
         Path_Buf : array (0 .. File_Name'Length - 1) of Unsigned_8
           with Import, Address => FS_Buf.Base;
      begin
         for I in 0 .. File_Name'Length - 1 loop
            Path_Buf (I) := Unsigned_8 (Character'Pos (File_Name (File_Name'First + I)));
         end loop;
      end;

      Msg := FS.Open_Request (FS.Nonempty_Path_Byte_Count (File_Name'Length));
      Tag := CuBit.Memory_Loans.Call_Lending
        (PH.Filesystem, Msg, FS_Buf, Writable => False, Deadline => Deadline_After (IO_Ms));
      CuBit.Memory_Loans.Revoke_Peers (FS_Buf);
      if Tag.label /= FS.REPLY_OK then
         return;
      end if;
      Handle := FS.File_Handle (Msg.words (0));
      FSize := Msg.words (1);
      if FSize < ELF_HEADER_BYTES then
         Close_File;
         return;
      end if;

      if not Read_Chunk (0, Natural (ELF_HEADER_BYTES)) then
         Close_File;
         return;
      end if;

      declare
         Hdr_View : constant Storage_Array (1 .. Storage_Offset (ELF_HEADER_BYTES))
           with Import, Address => Catalog_Read_Buf.Base;
         Hdr      : constant Storage_Array (1 .. Storage_Offset (ELF_HEADER_BYTES)) := Hdr_View;
         E_Shoff  : Unsigned_64;
         E_Shent  : Unsigned_16;
         E_Shnum  : Unsigned_16;
      begin
         if Hdr (1) /= 16#7F#
           or else Hdr (2) /= Character'Pos ('E')
           or else Hdr (3) /= Character'Pos ('L')
           or else Hdr (4) /= Character'Pos ('F')
         then
            Close_File;
            return;
         end if;
         Read_U64_LE (Hdr, Storage_Offset (E_SHOFF_AT), E_Shoff);
         Read_U16_LE (Hdr, Storage_Offset (E_SHENTSIZE_AT), E_Shent);
         Read_U16_LE (Hdr, Storage_Offset (E_SHNUM_AT), E_Shnum);
         if E_Shent /= SECTION_HEADER_BYTES
           or else E_Shoff = 0
           or else E_Shnum = 0
           or else E_Shnum > 255
         then
            Close_File;
            return;
         end if;

         declare
            SH_Bytes : constant Natural := Natural (E_Shnum) * Natural (SECTION_HEADER_BYTES);
         begin
            if SH_Bytes > 16_384 or else not Read_Chunk (E_Shoff, SH_Bytes) then
               Close_File;
               return;
            end if;
            declare
               SH_View : constant Storage_Array (1 .. Storage_Offset (SH_Bytes))
                 with Import, Address => Catalog_Read_Buf.Base;
               SH_Copy : constant Storage_Array (1 .. Storage_Offset (SH_Bytes)) := SH_View;
               Found_If  : Boolean := False;
               Decls     : ID.Table;
               Has_Net   : Boolean := False;
               Pkg_Buf   : String (1 .. 64) := [others => ' '];
               Pkg_Len   : Natural := 0;
            begin
               for S in 0 .. Natural (E_Shnum) - 1 loop
                  declare
                     Base      : constant Storage_Offset := Storage_Offset (S * Natural (SECTION_HEADER_BYTES));
                     Sh_Type   : Unsigned_32;
                     Sh_Offset : Unsigned_64;
                     Sh_Size   : Unsigned_64;
                  begin
                     Read_U32_LE (SH_Copy, Base + Storage_Offset (SH_TYPE_AT), Sh_Type);
                     Read_U64_LE (SH_Copy, Base + Storage_Offset (SH_OFFSET_AT), Sh_Offset);
                     Read_U64_LE (SH_Copy, Base + Storage_Offset (SH_SIZE_AT), Sh_Size);
                     if Sh_Type = SHT_PROGBITS
                       and then Sh_Size >= 8
                       and then Sh_Size <= 4_096
                       and then Read_Chunk (Sh_Offset, Natural (Sh_Size))
                     then
                        declare
                           Sec_Len  : constant Natural := Natural (Sh_Size);
                           Sec_View : constant Storage_Array (1 .. Storage_Offset (Sec_Len))
                             with Import, Address => Catalog_Read_Buf.Base;
                           Sec_Copy : constant Storage_Array (1 .. Storage_Offset (Sec_Len)) := Sec_View;
                           Magic_W  : Unsigned_32;
                        begin
                           Read_U32_LE (Sec_Copy, 0, Magic_W);
                           if not Found_If and then Magic_W = ID.Magic
                             and then Sec_Len <= ID.Maximum_Table_Bytes
                           then
                              declare
                                 Raw_Bytes : ID.Bytes (1 .. Sec_Len);
                                 Dec_Res   : ID.Decode_Result;
                                 use type ID.Decode_Result;
                              begin
                                 for K in 1 .. Sec_Len loop
                                    Raw_Bytes (K) := Unsigned_8 (Sec_Copy (Storage_Offset (K)));
                                 end loop;
                                 ID.Decode (Raw_Bytes, Decls, Dec_Res);
                                 if Dec_Res = ID.Decoded then
                                    Found_If := True;
                                 end if;
                              end;
                           elsif Magic_W = MANIFEST_MAGIC then
                              declare
                                 Ver, Cnt : Unsigned_16;
                              begin
                                 Read_U16_LE (Sec_Copy, 4, Ver);
                                 Read_U16_LE (Sec_Copy, 6, Cnt);
                                 if Ver = 1
                                   and then Natural (Cnt) <= ST.Maximum_Entries
                                   and then Sec_Len >= Natural (CAPS_HEADER_BYTES) +
                                                       Natural (Cnt) * Natural (CAPS_ENTRY_BYTES)
                                 then
                                    for J in 0 .. Natural (Cnt) - 1 loop
                                       declare
                                          Off  : constant Storage_Offset :=
                                            Storage_Offset (Natural (CAPS_HEADER_BYTES) +
                                                            J * Natural (CAPS_ENTRY_BYTES));
                                          Kind : constant Unsigned_8 := Unsigned_8 (Sec_Copy (1 + Off));
                                          P0   : Unsigned_32;
                                       begin
                                          Read_U32_LE (Sec_Copy, Off + 4, P0);
                                          if Kind = CuBit.Network_Authority.Manifest_Request
                                            or else (Kind = REQ_SERVICE
                                                     and then (Unsigned_64 (P0) = DRIVER_NETSTACK
                                                               or else Unsigned_64 (P0) =
                                                                         CuBit.TLS_Protocol.Service_Role))
                                          then
                                             Has_Net := True;
                                          end if;
                                       end;
                                    end loop;
                                 end if;
                              end;
                           elsif Magic_W = ID_MAGIC and then Pkg_Len = 0 then
                              declare
                                 Ver, Cnt : Unsigned_16;
                                 Pos      : Storage_Offset := 8;
                              begin
                                 Read_U16_LE (Sec_Copy, 4, Ver);
                                 Read_U16_LE (Sec_Copy, 6, Cnt);
                                 if Ver = 1 and then Cnt > 0 then
                                    for J in 1 .. Natural (Cnt) loop
                                       exit when Pos + 3 > Storage_Offset (Sec_Len);
                                       declare
                                          KLen : constant Natural := Natural (Sec_Copy (1 + Pos));
                                          VLen : Unsigned_16;
                                       begin
                                          Read_U16_LE (Sec_Copy, Pos + 1, VLen);
                                          Pos := Pos + 3;
                                          exit when Pos + Storage_Offset (KLen) + Storage_Offset (VLen)
                                                    > Storage_Offset (Sec_Len);
                                          if KLen = 2
                                            and then Sec_Copy (1 + Pos) = Character'Pos ('i')
                                            and then Sec_Copy (2 + Pos) = Character'Pos ('d')
                                          then
                                             Pkg_Len := Natural'Min (Natural (VLen), Pkg_Buf'Length);
                                             for C in 1 .. Pkg_Len loop
                                                Pkg_Buf (C) := Character'Val
                                                  (Sec_Copy (1 + Pos + Storage_Offset (KLen + C - 1)));
                                             end loop;
                                             exit;
                                          end if;
                                          Pos := Pos + Storage_Offset (KLen) + Storage_Offset (VLen);
                                       end;
                                    end loop;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;
                  end;
               end loop;
               if Found_If and then Decls.Offer_Total > 0 then
                  Register_Catalog_Entry
                    (Pkg_Name  => (if Pkg_Len > 0 then Pkg_Buf (1 .. Pkg_Len) else ""),
                     File_Name => File_Name,
                     Decls     => Decls,
                     Has_Net   => Has_Net);
               end if;
            end;
         end;
      end;
      Close_File;
   end Scan_ELF_Interfaces;

   procedure Ensure_Interface_Catalog (Force_Rescan : Boolean := False) is
      package FS  renames CuBit.Filesystems;
      package DPg renames CuBit.Directory_Pages;
      IO_Ms  : constant Unsigned_64 := 2_000;
      Report : IC.Graph_Report;

      procedure Scan_Directory (Dir_Path : String) is
         Msg : Message;
         Tag : MessageTag;
         Dir : FS.Directory_Handle := FS.INVALID_DIRECTORY_HANDLE;
      begin
         if Dir_Path'Length > 0 then
            declare
               Path_Buf : array (0 .. Dir_Path'Length - 1) of Unsigned_8
                 with Import, Address => FS_Buf.Base;
            begin
               for I in 0 .. Dir_Path'Length - 1 loop
                  Path_Buf (I) := Unsigned_8 (Character'Pos (Dir_Path (Dir_Path'First + I)));
               end loop;
            end;
            Msg := FS.Open_Directory_Request (FS.Path_Byte_Count (Dir_Path'Length));
            Tag := CuBit.Memory_Loans.Call_Lending
              (PH.Filesystem, Msg, FS_Buf, Writable => False, Deadline => Deadline_After (IO_Ms));
            CuBit.Memory_Loans.Revoke_Peers (FS_Buf);
         else
            Msg := FS.Open_Directory_Request (0);
            Tag := capCall (PH.Filesystem, Msg, Deadline_After (IO_Ms));
         end if;
         if Tag.label /= FS.REPLY_OK then
            debugPrint ("procmgr: interface catalog could not open dir """ &
                        Dir_Path & """ (label=" & Unsigned_32'Image (Tag.label) & ")" & LF);
            return;
         end if;
         Dir := FS.Directory_Handle (Msg.words (0));
         for Page_No in 1 .. 16 loop
            Msg := FS.Read_Directory_Page_Request (Dir);
            Tag := CuBit.Memory_Loans.Call_Lending
              (PH.Filesystem, Msg, FS_Buf, Writable => True, Deadline => Deadline_After (IO_Ms));
            CuBit.Memory_Loans.Revoke_Peers (FS_Buf);
            exit when Tag.label /= FS.REPLY_OK;
            declare
               Shared   : constant DPg.Page with Import, Address => FS_Buf.Base;
               Copy     : constant DPg.Page := Shared;
               Is_Valid : Boolean := False;
               Ended    : Boolean := False;
               Count    : DPg.Entry_Count := 0;
               Used     : DPg.Used_Bytes := DPg.Header_Bytes;
               Resume   : Unsigned_64 := 0;
               Stamp    : Unsigned_64 := 0;
               Offset   : Natural := DPg.Header_Bytes;
               Obj      : Unsigned_64 := 0;
               Kind     : Unsigned_8 := 0;
               Name_Off : Natural := 0;
               Name_Len : DPg.Name_Length := 0;
               Next_Off : Natural := 0;
               Got_It   : Boolean := False;
            begin
               DPg.Check (Copy, Is_Valid, Count, Used, Ended, Resume, Stamp);
               exit when not Is_Valid;
               for E in 1 .. Count loop
                  DPg.Get_Entry_Meta (Copy, Offset, Used, Obj, Kind, Name_Off, Name_Len, Next_Off, Got_It);
                  exit when not Got_It;
                  if Kind = DPg.Kind_File and then Name_Len in 5 .. 128 then
                     declare
                        Entry_Name : String (1 .. Name_Len);
                     begin
                        for C in 1 .. Name_Len loop
                           Entry_Name (C) := Character'Val (Copy (Name_Off + C - 1));
                        end loop;
                        if Ends_With (Entry_Name, ".app") or else Ends_With (Entry_Name, ".svc") then
                           Scan_ELF_Interfaces (Entry_Name);
                        end if;
                     end;
                  end if;
                  Offset := Next_Off;
               end loop;
               exit when Ended;
            end;
         end loop;
         declare
            C_Msg : Message := FS.Close_Directory_Request (Dir);
            C_Tag : MessageTag;
            pragma Unreferenced (C_Tag);
         begin
            C_Tag := capCall (PH.Filesystem, C_Msg, Deadline_After (IO_Ms));
         end;
      end Scan_Directory;
   begin
      if Catalog_Scanned and then not Force_Rescan then
         return;
      end if;
      Catalog_Scanned := True;
      if not Valid (PH.Filesystem) then
         return;
      end if;
      --  Scan @system (ext2 volume holding installed .app/.svc binaries) and
      --  the boot archive ("") so all installed interface providers are indexed.
      Scan_Directory ("@system/");
      Scan_Directory ("");
      IC.Validate_Graph (On_Demand_Catalog, IC.Default_Domain, On_Demand_Pool.RAM_Budget_MB, Report);
      debugPrint ("procmgr: interface catalog scan complete:" &
                  Natural'Image (On_Demand_Catalog.Count) & " provider(s), graph=" &
                  IC.Graph_Status'Image (Report.Status) & LF);
   end Ensure_Interface_Catalog;

   procedure stopActivationProcess (PID : Process_ID; Force_Kill : Boolean) is
      Known : constant Records.Index := Records.Find (PID);
      Ans   : Unsigned_64;
      pragma Unreferenced (Ans);
   begin
      if PID = No_Process or else Known = 0 or else not Records.Values (Known).Valid then
         return;
      end if;
      if Force_Kill then
         if Valid (Records.Values (Known).Control) then
            Ans := killProcess (PID, Records.Values (Known).Control);
         end if;
      else
         Ans := HC.Send_Control
           (PID,
            CuBit.Control_Events.Control_Kind'Enum_Rep (CuBit.Control_Events.Stop),
            Records.Values (Known).Control);
      end if;
   end stopActivationProcess;

   procedure answerWaitersForSlot
     (Slot_Idx     : ATab.Slot_Index;
      Succeed      : Boolean;
      Provider_PID : Process_ID;
      Err_Status   : IA.Activation_Status)
   is
      Prov_EP : constant CuBit.Handles.Endpoint :=
        (if Succeed and then Provider_PID /= No_Process then mailboxOf (Provider_PID)
         else H.No_Endpoint);
   begin
      for W in Bind_Waiters'Range loop
         if Bind_Waiters (W).Active and then Bind_Waiters (W).Slot_Idx = Slot_Idx then
            declare
               Ans   : Message := NULL_MESSAGE;
               R_Res : HIPC.Reply_Result;
               Ok    : Boolean;
               pragma Unreferenced (R_Res, Ok);
            begin
               if Succeed and then Valid (Prov_EP) and then H.Valid (Bind_Waiters (W).Reply) then
                  Ans.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
                  Ans.words (0) := To_Word (Provider_PID);
                  Ans.words (1) := Unsigned_64 (Slot_Idx);
                  R_Res := HIPC.Reply_Saved_With
                    (Bind_Waiters (W).Reply, Ans, [HIPC.Copied (Copy (Prov_EP, H.Read_Write))]);
               elsif H.Valid (Bind_Waiters (W).Reply) then
                  Ans.tag := (label => REPLY_ERR, length => 1, protocol => 0, ipc => <>, reserved => 0);
                  Ans.words (0) := IA.Activation_Status'Enum_Rep (Err_Status);
                  Ok := HIPC.Answer (Bind_Waiters (W).Reply, Ans);
               end if;
            end;
            Bind_Waiters (W).Active := False;
            Bind_Waiters (W).Caller_PID := No_Process;
            Bind_Waiters (W).Reply := H.No_Reply;
         end if;
      end loop;
   end answerWaitersForSlot;

   function spawnOnDemandProvider
     (Program_Name      : String;
      Target_Dom        : DI.Domain_Identity;
      Strip_Net         : Boolean;
      Depth             : Natural;
      Pure_Worker       : Boolean := False;
      Login_Helper      : Boolean := False;
      Login_Proto_Mask  : CuBit.Login_Helper_Protocol.Protocol_Mask := 0;
      Login_Bound_Owner : Process_ID := No_Process) return Process_ID
   is
      Waits   : Awaited_Access := null;
      Failure : CuBit.Launch_Arguments.Launch_Failure := CuBit.Launch_Arguments.Spawn_Failed;
      New_PID : Process_ID := No_Process;
   begin
      if Target_Dom = DI.System_Domain then
         pendingTargetDomain := DI.No_Domain;
         pendingCallerDomain := DI.System_Domain;
      else
         pendingTargetDomain := Target_Dom;
         pendingCallerDomain := Target_Dom;
      end if;
      pendingArgumentBytes      := 0;
      pendingGrantBytes         := 0;
      pendingRings              := (others => <>);
      pendingParameters         := (others => <>);
      attenuateFor              := No_Process;
      launchSession             := False;
      withheldLength            := 0;
      attenuationRefused        := False;
      directoryRefused          := False;
      pendingStripNetwork       := Strip_Net or else Pure_Worker;
      pendingHeadlessActivation := True;
      pendingPureWorker         := Pure_Worker;
      pendingLoginHelper        := Login_Helper;
      pendingLoginProtoMask     := (if Login_Helper then Login_Proto_Mask else 0);
      pendingLoginBoundOwner    := (if Login_Helper then Login_Bound_Owner else No_Process);
      pendingActivationDepth    := Depth;

      New_PID := spawnByName
        (name            => Program_Name,
         requester       => No_Process,
         approveNetwork  => (if Strip_Net or else Pure_Worker or else Login_Helper
                             then No_Network else Declared_Network),
         approveRender   => False,
         systemStartup   => False,
         readyDeadlineMs => Unplanned_Ready_Deadline,
         mayWait         => False,
         Waits           => Waits,
         Failure         => Failure);

      pendingTargetDomain       := DI.No_Domain;
      pendingCallerDomain       := DI.No_Domain;
      pendingStripNetwork       := False;
      pendingHeadlessActivation := False;
      pendingPureWorker         := False;
      pendingLoginHelper        := False;
      pendingLoginProtoMask     := 0;
      pendingLoginBoundOwner    := No_Process;
      pendingActivationDepth    := 0;
      if Waits /= null then
         Free (Waits);
      end if;
      return New_PID;
   end spawnOnDemandProvider;

   function Read_Contract_From_Loan
     (Sender : Process_ID;
      Len_W  : Unsigned_64;
      Name   : out ID.Interface_Name) return Boolean
   is
      Loan         : MO.Memory := MO.No_Memory;
      Mapped       : System.Address := System.Null_Address;
      Mapped_Bytes : Unsigned_64 := 0;
      Ok           : Boolean := False;
   begin
      Name := (others => <>);
      if Len_W = 0 or else Len_W > Unsigned_64 (ID.Maximum_Name_Bytes) then
         return False;
      end if;
      CuBit.Memory_Loans.Map_Offered (Sender, Len_W, False, Loan, Mapped, Mapped_Bytes, Ok);
      if not Ok then
         return False;
      end if;
      declare
         Src : constant array (1 .. Natural (Len_W)) of Unsigned_8 with Import, Address => Mapped;
      begin
         Name.Length := Natural (Len_W);
         for I in 1 .. Name.Length loop
            Name.Text (I) := Character'Val (Src (I));
         end loop;
      end;
      CuBit.Memory_Loans.Close_Mapped (Loan);
      return ID.Valid_Interface_Name (Name);
   end Read_Contract_From_Loan;

   function Is_Activation_Admin (Sender : Process_ID; Sender_Dom : DI.Domain_Identity) return Boolean is
      Found : Boolean := False;
      Rec   : DR.Domain_Record;
   begin
      if Sender = No_Process then
         return False;
      end if;
      if Sender_Dom = DI.System_Domain or else Sender = Registered_Driver (DRIVER_DESKTOP) then
         return True;
      end if;
      DR.Lookup (Domains_State, Sender_Dom, Found, Rec);
      return Found and then not Rec.Frozen
        and then DP.Can_Delegate_Admin_Roles (Rec.Kind, Rec.Spec, System_Auth_Floor);
   end Is_Activation_Admin;

   procedure handleInterfaceReady (sender : Process_ID; msg : Message) is
      As_GUI   : constant Boolean := (msg.tag.length >= 1 and then msg.words (0) /= 0);
      Found    : Boolean := False;
      Slot_Idx : Natural := 0;
      Ans      : Message := NULL_MESSAGE;
      Ignore   : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if sender = No_Process then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
         return;
      end if;
      ATab.Mark_Ready
        (P            => On_Demand_Pool,
         Provider_PID => To_Word (sender),
         As_GUI       => As_GUI,
         Now_Ms       => CuBit.Monotonic.Milliseconds,
         Found        => Found,
         Slot_Idx     => Slot_Idx);
      --  COMP-001.3: If a user-launched GUI app providing an On_Demand offer
      --  announces Ready (As_GUI => True) before any client bound it, register
      --  its live Ready_GUI slot so subsequent OP_INTERFACE_BIND callers reuse
      --  the open GUI process instead of spawning a duplicate headless copy.
      if not Found and then As_GUI then
         declare
            use type ID.Interface_Name, ID.Activation_Kind, ATab.Bind_Action;
            Known : constant Records.Index := Records.Find (sender);
         begin
            if Known /= 0 and then Records.Values (Known).Valid then
               declare
                  Ident    : constant ID.Interface_Name := Sanitize_Identity
                    (Records.Values (Known).Identity (1 .. Records.Values (Known).Identity_Length));
                  Dom_Word : constant IC.Domain_Word := DI.To_Word (Records.Values (Known).Domain);
                  Now_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
               begin
                  for C in 1 .. On_Demand_Catalog.Count loop
                     if On_Demand_Catalog.Items (C).Identity = Ident then
                        for O in 1 .. On_Demand_Catalog.Items (C).Decls.Offer_Total loop
                           declare
                              Offer      : constant ID.Offer := On_Demand_Catalog.Items (C).Decls.Offers (O);
                              Action     : ATab.Bind_Action;
                              New_Slot   : Natural := 0;
                              Ev_Slot    : Natural := 0;
                              Ev_PID     : ATab.Process_Word := ATab.No_Process;
                              Reap_PIDs  : ATab.PID_List;
                              Reap_Cnt   : ATab.Slot_Count := 0;
                              pragma Warnings (Off, Ev_Slot);
                              pragma Warnings (Off, Ev_PID);
                              pragma Warnings (Off, Reap_PIDs);
                              pragma Warnings (Off, Reap_Cnt);
                           begin
                              if Offer.Activation = ID.On_Demand then
                                 ATab.Request_Bind
                                   (P             => On_Demand_Pool,
                                    Domain        => Dom_Word,
                                    Provider_Comp => C,
                                    Offer         => Offer,
                                    Caller_PID    => To_Word (sender),
                                    Depth         => 1,
                                    Strip_Network => Is_Domain_Offline (Records.Values (Known).Domain),
                                    Now_Ms        => Now_Ms,
                                    Action        => Action,
                                    Slot_Idx      => New_Slot,
                                    Evict_Slot    => Ev_Slot,
                                    Evict_PID     => Ev_PID);
                                 if Action = ATab.Spawn_New and then New_Slot in ATab.Slot_Index then
                                    ATab.Mark_Spawned (On_Demand_Pool, New_Slot, To_Word (sender));
                                    ATab.Mark_Ready
                                      (On_Demand_Pool, To_Word (sender), As_GUI => True,
                                       Now_Ms => Now_Ms, Found => Found, Slot_Idx => Slot_Idx);
                                    ATab.Disconnect_Client
                                      (On_Demand_Pool, To_Word (sender), Now_Ms, Reap_PIDs, Reap_Cnt);
                                 end if;
                                 exit;
                              end if;
                           end;
                        end loop;
                        exit;
                     end if;
                  end loop;
               end;
            end if;
         end;
      end if;
      if not Found or else Slot_Idx not in ATab.Slot_Index then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
         return;
      end if;
      Ans.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Ans.words (0) := Unsigned_64 (Slot_Idx);
      Ans.words (1) := (if On_Demand_Pool.Slots (Slot_Idx).Strip_Network then 1 else 0);
      Ignore := reply (sender, Ans);
      answerWaitersForSlot (Slot_Idx, True, sender, IA.Status_OK);
      debugPrint ("procmgr: on-demand provider pid" & Image (sender) &
                  " ready in slot" & Natural'Image (Slot_Idx) & LF);
   end handleInterfaceReady;

   procedure handleInterfaceQuery (sender : Process_ID; msg : Message) is
      use type ATab.Slot_State, IC.Resolve_Status, ID.Interface_Name;
      Q_Kind : constant Unsigned_64 := (if msg.tag.length >= 1 then msg.words (0) else 0);
      Ans    : Message := NULL_MESSAGE;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
      Is_Sys : constant Boolean := (msg.senderDomain = DI.System_Domain
                                    or else sender = Registered_Driver (DRIVER_DESKTOP)
                                    or else Is_Activation_Admin (sender, msg.senderDomain));
      My_Dom : constant IC.Domain_Word :=
        (if msg.senderDomain = DI.No_Domain then IC.Default_Domain
         else DI.To_Word (msg.senderDomain));
   begin
      if Q_Kind = IA.Query_Pool_Summary then
         Ensure_Interface_Catalog (Force_Rescan => False);
         declare
            Active_Cnt : Unsigned_64 := 0;
         begin
            for S in ATab.Slot_Index loop
               if On_Demand_Pool.Slots (S).State /= ATab.Dormant
                 and then (Is_Sys or else On_Demand_Pool.Slots (S).Domain = My_Dom)
               then
                  Active_Cnt := Active_Cnt + 1;
               end if;
            end loop;
            Ans.tag := (label => REPLY_OK, length => 4, protocol => 0, ipc => <>, reserved => 0);
            Ans.words (0) := Active_Cnt;
            Ans.words (1) := Unsigned_64 (On_Demand_Pool.Reserved_RAM_MB);
            Ans.words (2) := Unsigned_64 (On_Demand_Pool.RAM_Budget_MB);
            Ans.words (3) := Unsigned_64 (On_Demand_Catalog.Count);
            Ignore := reply (sender, Ans);
         end;
      elsif Q_Kind = IA.Query_Slot_Detail and then msg.tag.length >= 2 then
         declare
            Req_Idx : constant Unsigned_64 := msg.words (1);
         begin
            if Req_Idx not in 1 .. Unsigned_64 (ATab.Max_Slots) then
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
               return;
            end if;
            declare
               S   : ATab.Slot renames On_Demand_Pool.Slots (ATab.Slot_Index (Req_Idx));
               Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
               Rem_Ms : Unsigned_64 := 0;
            begin
               if S.State = ATab.Dormant or else (not Is_Sys and then S.Domain /= My_Dom) then
                  sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
                  return;
               end if;
               if S.Deadline_Ms > Now then
                  Rem_Ms := S.Deadline_Ms - Now;
               end if;
               --  COMP-001.4: Optional 1-page writable loan returns Contract (0..63),
               --  Program_Name (64..127), Contract_Len (128), Program_Len (129).
               if msg.tag.length >= 3 and then msg.words (2) /= 0 then
                  declare
                     Loan   : MO.Memory := MO.No_Memory;
                     Mapped : System.Address := System.Null_Address;
                     MBytes : Unsigned_64 := 0;
                     Ok     : Boolean := False;
                  begin
                     CuBit.Memory_Loans.Map_Offered (sender, 4_096, True, Loan, Mapped, MBytes, Ok);
                     if Ok and then MBytes >= 130 then
                        declare
                           Out_Buf : array (0 .. 195) of Unsigned_8 with Import, Address => Mapped;
                           CLen    : constant Natural := Natural'Min (S.Contract.Length, 64);
                           Comp_I  : constant IC.Component_Index := S.Provider_Comp;
                           PLen    : constant Natural :=
                             Natural'Min (Provider_Programs (Comp_I).Length, 64);
                        begin
                           Out_Buf := [others => 0];
                           for K in 1 .. CLen loop
                              Out_Buf (K - 1) := Unsigned_8 (Character'Pos (S.Contract.Text (K)));
                           end loop;
                           for K in 1 .. PLen loop
                              Out_Buf (64 + K - 1) :=
                                Unsigned_8 (Character'Pos (Provider_Programs (Comp_I).Text (K)));
                           end loop;
                           Out_Buf (128) := Unsigned_8 (CLen);
                           Out_Buf (129) := Unsigned_8 (PLen);
                        end;
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                     elsif Ok then
                        CuBit.Memory_Loans.Close_Mapped (Loan);
                     end if;
                  end;
               end if;
               Ans.tag := (label => REPLY_OK, length => 4, protocol => 0, ipc => <>, reserved => 0);
               Ans.words (0) := IA.Pack_Slot_Meta
                 (State_Code     => Unsigned_8 (ATab.Slot_State'Pos (S.State)),
                  Activation_Val => Unsigned_8 (ID.Activation_Kind'Enum_Rep (S.Activation)),
                  Purity_Val     => Unsigned_8 (ID.Purity_Class'Enum_Rep (S.Purity)),
                  Num_Clients    => Unsigned_8 (S.Num_Clients),
                  RAM_Ceiling_MB => Unsigned_16 (S.RAM_Ceiling_MB),
                  Max_Clients    => Unsigned_8 (S.Max_Clients),
                  Strip_Network  => S.Strip_Network);
               Ans.words (1) := S.Provider_PID;
               Ans.words (2) := S.Domain;
               Ans.words (3) := Rem_Ms;
               Ignore := reply (sender, Ans);
            end;
         end;
      elsif Q_Kind = IA.Query_Catalog_Summary then
         Ensure_Interface_Catalog (Force_Rescan => False);
         Ans.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := Unsigned_64 (On_Demand_Catalog.Count);
         Ans.words (1) := Unsigned_64 (On_Demand_Catalog.Default_Count);
         Ignore := reply (sender, Ans);
      elsif Q_Kind = Query_Catalog_Entry and then msg.tag.length >= 3 then
         Ensure_Interface_Catalog (Force_Rescan => False);
         declare
            Comp_W : constant Unsigned_64 := msg.words (1);
            Off_W  : constant Unsigned_64 := msg.words (2);
         begin
            if Comp_W not in 1 .. Unsigned_64 (On_Demand_Catalog.Count) then
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
               return;
            end if;
            declare
               Comp_I : constant IC.Component_Index := IC.Component_Index (Comp_W);
               Comp   : IC.Component_Entry renames On_Demand_Catalog.Items (Comp_I);
            begin
               if Off_W not in 1 .. Unsigned_64 (Comp.Decls.Offer_Total) then
                  sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
                  return;
               end if;
               declare
                  Offer      : constant ID.Offer := Comp.Decls.Offers (Positive (Off_W));
                  R_Stat     : IC.Resolve_Status;
                  R_Prov     : Natural := 0;
                  R_Off      : Natural := 0;
                  Is_Default : Boolean := False;
                  Is_Active  : Boolean := False;
                  Zone_Off   : constant Boolean := Is_Domain_Offline (msg.senderDomain);
                  Flags      : Unsigned_64 := 0;
                  Loan       : MO.Memory := MO.No_Memory;
                  Mapped     : System.Address := System.Null_Address;
                  MBytes     : Unsigned_64 := 0;
                  Ok         : Boolean := False;
               begin
                  IC.Resolve_Provider (On_Demand_Catalog, My_Dom, Offer.Contract, R_Stat, R_Prov, R_Off);
                  Is_Default := (R_Stat = IC.Resolved and then R_Prov = Comp_I);
                  for S in ATab.Slot_Index loop
                     if On_Demand_Pool.Slots (S).State /= ATab.Dormant
                       and then On_Demand_Pool.Slots (S).Provider_Comp = Comp_I
                       and then On_Demand_Pool.Slots (S).Contract = Offer.Contract
                       and then (Is_Sys or else On_Demand_Pool.Slots (S).Domain = My_Dom)
                     then
                        Is_Active := True;
                        exit;
                     end if;
                  end loop;
                  if Comp.Has_Network then
                     Flags := Flags or 1;
                  end if;
                  if Is_Default then
                     Flags := Flags or 2;
                  end if;
                  if Zone_Off then
                     Flags := Flags or 4;
                  end if;
                  if Is_Active then
                     Flags := Flags or 8;
                  end if;

                  CuBit.Memory_Loans.Map_Offered (sender, 4_096, True, Loan, Mapped, MBytes, Ok);
                  if Ok and then MBytes >= 196 then
                     declare
                        Out_Buf : array (0 .. 195) of Unsigned_8 with Import, Address => Mapped;
                        CLen    : constant Natural := Natural'Min (Offer.Contract.Length, 64);
                        PLen    : constant Natural := Natural'Min (Provider_Programs (Comp_I).Length, 64);
                        ILen    : constant Natural := Natural'Min (Comp.Identity.Length, 64);
                     begin
                        Out_Buf := [others => 0];
                        for K in 1 .. CLen loop
                           Out_Buf (K - 1) := Unsigned_8 (Character'Pos (Offer.Contract.Text (K)));
                        end loop;
                        for K in 1 .. PLen loop
                           Out_Buf (64 + K - 1) :=
                             Unsigned_8 (Character'Pos (Provider_Programs (Comp_I).Text (K)));
                        end loop;
                        for K in 1 .. ILen loop
                           Out_Buf (128 + K - 1) := Unsigned_8 (Character'Pos (Comp.Identity.Text (K)));
                        end loop;
                        Out_Buf (192) := Unsigned_8 (CLen);
                        Out_Buf (193) := Unsigned_8 (PLen);
                        Out_Buf (194) := Unsigned_8 (ILen);
                     end;
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                  elsif Ok then
                     CuBit.Memory_Loans.Close_Mapped (Loan);
                  end if;

                  Ans.tag := (label => REPLY_OK, length => 4, protocol => 0, ipc => <>, reserved => 0);
                  Ans.words (0) :=
                    Unsigned_64 (Comp.Decls.Offer_Total)
                    or Shift_Left (Unsigned_64 (ID.Activation_Kind'Enum_Rep (Offer.Activation)), 8)
                    or Shift_Left (Unsigned_64 (ID.Purity_Class'Enum_Rep (Offer.Purity)), 16)
                    or Shift_Left (Unsigned_64 (Offer.Max_Clients), 24)
                    or Shift_Left (Unsigned_64 (Offer.RAM_Ceiling_MB), 32)
                    or Shift_Left (Flags, 48);
                  Ans.words (1) := Unsigned_64 (Offer.Idle_Seconds);
                  Ans.words (2) := Comp_W;
                  Ans.words (3) := Off_W;
                  Ignore := reply (sender, Ans);
               end;
            end;
         end;
      elsif Q_Kind = Query_Activation_Metrics then
         Ans.tag := (label => REPLY_OK, length => 4, protocol => 0, ipc => <>, reserved => 0);
         Ans.words (0) := (Act_Spawns and 16#FFFF_FFFF#) or Shift_Left (Act_Promotions and 16#FFFF_FFFF#, 32);
         Ans.words (1) := (Act_Demotions and 16#FFFF_FFFF#) or Shift_Left (Act_Idle_Reaps and 16#FFFF_FFFF#, 32);
         Ans.words (2) := (Act_Force_Reaps and 16#FFFF_FFFF#) or Shift_Left (Act_Evictions and 16#FFFF_FFFF#, 32);
         Ans.words (3) := Act_Faults;
         Ignore := reply (sender, Ans);
      else
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
      end if;
   end handleInterfaceQuery;

   procedure handleInterfacePromoteGUI (sender : Process_ID; msg : Message) is
      Contract : ID.Interface_Name;
      Dom_Word : IC.Domain_Word := IC.Default_Domain;
      Found    : Boolean := False;
      Slot_Idx : Natural := 0;
      Prov_W   : ATab.Process_Word := ATab.No_Process;
      Ans      : Message := NULL_MESSAGE;
      Ignore   : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if not Is_Activation_Admin (sender, msg.senderDomain) then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Denied));
         return;
      end if;
      if msg.tag.length < 1 or else not Read_Contract_From_Loan (sender, msg.words (0), Contract) then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
         return;
      end if;
      if msg.tag.length >= 2 and then msg.words (1) /= 0 then
         Dom_Word := msg.words (1);
      elsif msg.senderDomain /= DI.No_Domain then
         Dom_Word := DI.To_Word (msg.senderDomain);
      end if;
      ATab.Promote_To_GUI (On_Demand_Pool, Dom_Word, Contract, Found, Slot_Idx, Prov_W);
      if not Found or else Prov_W = ATab.No_Process then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
         return;
      end if;
      Act_Promotions := Act_Promotions + 1;
      Ans.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Ans.words (0) := Prov_W;
      Ans.words (1) := Unsigned_64 (Slot_Idx);
      declare
         Prov_EP : constant CuBit.Handles.Endpoint := mailboxOf (From_Word (Prov_W));
      begin
         if msg.tag.ipc.Accepts_Capability and then Valid (Prov_EP) then
            declare
               R_Res : constant HIPC.Reply_Result := HIPC.Reply_With
                 (sender, Ans, [HIPC.Copied (Copy (Prov_EP, H.Read_Write))]);
               pragma Unreferenced (R_Res);
            begin
               null;
            end;
         else
            Ignore := reply (sender, Ans);
         end if;
      end;
      debugPrint ("procmgr: promoted headless provider pid" & Image (From_Word (Prov_W)) &
                  " to Ready_GUI (slot" & Natural'Image (Slot_Idx) & ")" & LF);
   end handleInterfacePromoteGUI;

   procedure handleInterfaceDemoteGUI (sender : Process_ID; msg : Message) is
      pragma Unreferenced (msg);
      Found        : Boolean := False;
      Should_Drain : Boolean := False;
      Slot_Idx     : Natural := 0;
      Ans          : Message := NULL_MESSAGE;
      Ignore       : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if sender = No_Process then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
         return;
      end if;
      ATab.Demote_From_GUI
        (P            => On_Demand_Pool,
         Provider_PID => To_Word (sender),
         Now_Ms       => CuBit.Monotonic.Milliseconds,
         Found        => Found,
         Should_Drain => Should_Drain,
         Slot_Idx     => Slot_Idx);
      if not Found or else Slot_Idx not in ATab.Slot_Index then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
         return;
      end if;
      Act_Demotions := Act_Demotions + 1;
      Ans.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
      Ans.words (0) := (if Should_Drain then 1 else 0);
      Ans.words (1) := Unsigned_64 (On_Demand_Pool.Slots (Slot_Idx).Idle_Seconds);
      Ignore := reply (sender, Ans);
      debugPrint ("procmgr: demoted GUI provider pid" & Image (sender) &
                  (if Should_Drain then " -> Draining" else " -> Ready_Headless") & LF);
   end handleInterfaceDemoteGUI;

   procedure handleInterfaceForceReap (sender : Process_ID; msg : Message) is
      use type ATab.Slot_State;
      Target_PID : Process_ID := No_Process;
   begin
      if not Is_Activation_Admin (sender, msg.senderDomain) then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Denied));
         return;
      end if;
      if msg.tag.length >= 1 and then msg.words (0) /= 0 then
         Target_PID := From_Word (msg.words (0));
      elsif msg.tag.length >= 2 and then msg.words (1) in 1 .. Unsigned_64 (ATab.Max_Slots) then
         declare
            S : ATab.Slot renames On_Demand_Pool.Slots (ATab.Slot_Index (msg.words (1)));
         begin
            if S.State /= ATab.Dormant and then S.Provider_PID /= ATab.No_Process then
               Target_PID := From_Word (S.Provider_PID);
            end if;
         end;
      end if;
      if Target_PID = No_Process then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
         return;
      end if;
      stopActivationProcess (Target_PID, Force_Kill => False);
      Act_Force_Reaps := Act_Force_Reaps + 1;
      sendReply (sender, REPLY_OK, To_Word (Target_PID));
      Warnings.Inform ("procmgr: force-reap requested for on-demand pid" & Image (Target_PID));
   end handleInterfaceForceReap;

   procedure handleInterfaceSetDefault (sender : Process_ID; msg : Message) is
      use type IC.Default_Status;
      Contract : ID.Interface_Name;
      Dom_Word : IC.Domain_Word := IC.Default_Domain;
      Prov_Idx : Unsigned_64 := 0;
      Status   : IC.Default_Status;
   begin
      if not Is_Activation_Admin (sender, msg.senderDomain) then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Denied));
         return;
      end if;
      Ensure_Interface_Catalog (Force_Rescan => False);
      if msg.tag.length < 3 or else not Read_Contract_From_Loan (sender, msg.words (0), Contract) then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
         return;
      end if;
      Dom_Word :=
        (if msg.words (1) /= 0 then msg.words (1)
         elsif msg.senderDomain /= DI.No_Domain then DI.To_Word (msg.senderDomain)
         else IC.Default_Domain);
      Prov_Idx := msg.words (2);
      if Prov_Idx not in 1 .. Unsigned_64 (On_Demand_Catalog.Count) then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Found));
         return;
      end if;
      IC.Set_Default_Provider
        (On_Demand_Catalog, Dom_Word, Contract, IC.Component_Index (Prov_Idx), Status);
      if Status = IC.Set_OK then
         sendReply (sender, REPLY_OK, Prov_Idx);
      else
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
      end if;
   end handleInterfaceSetDefault;

   procedure handleInterfaceScanCatalog (sender : Process_ID; msg : Message) is
   begin
      if not Is_Activation_Admin (sender, msg.senderDomain) then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Denied));
         return;
      end if;
      Ensure_Interface_Catalog (Force_Rescan => True);
      sendReply (sender, REPLY_OK, Unsigned_64 (On_Demand_Catalog.Count));
   end handleInterfaceScanCatalog;

   procedure handleInterfaceBind (sender : Process_ID; msg : Message) is
      use type IC.Resolve_Status, IC.Bind_Outcome, ATab.Bind_Action;
      Contract  : ID.Interface_Name;
      Known     : constant Records.Index := Records.Find (sender);
      Caller_Dom : constant DI.Domain_Identity :=
        (if Known /= 0 and then Records.Values (Known).Valid then Records.Values (Known).Domain
         elsif msg.senderDomain /= DI.No_Domain then msg.senderDomain
         else DI.System_Domain);
      Dom_Word  : constant IC.Domain_Word := DI.To_Word (Caller_Dom);
      Res_Stat  : IC.Resolve_Status;
      Prov_Comp : Natural := 0;
      Offer_Idx : Natural := 0;

      procedure Park_Waiter (Slot_Idx : ATab.Slot_Index; Parked : out Boolean) is
         Saved : constant HIPC.Saved_Reply := HIPC.Save_Reply;
      begin
         Parked := False;
         if not Saved.Saved then
            return;
         end if;
         for W in Bind_Waiters'Range loop
            if not Bind_Waiters (W).Active then
               Bind_Waiters (W) :=
                 (Active => True, Slot_Idx => Slot_Idx, Caller_PID => sender, Reply => Saved.Handle);
               Parked := True;
               return;
            end if;
         end loop;
         declare
            Ans : Message := NULL_MESSAGE;
            Ok  : Boolean;
            pragma Unreferenced (Ok);
         begin
            Ans.tag := (label => REPLY_ERR, length => 1, protocol => 0, ipc => <>, reserved => 0);
            Ans.words (0) := IA.Activation_Status'Enum_Rep (IA.Status_Refused_Slot_Full);
            Ok := HIPC.Answer (Saved.Handle, Ans);
         end;
      end Park_Waiter;
   begin
      if sender = No_Process or else msg.tag.length < 1
        or else not Read_Contract_From_Loan (sender, msg.words (0), Contract)
      then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
         return;
      end if;

      Ensure_Interface_Catalog (Force_Rescan => False);
      IC.Resolve_Provider (On_Demand_Catalog, Dom_Word, Contract, Res_Stat, Prov_Comp, Offer_Idx);
      if Res_Stat = IC.Not_Available then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Available));
         return;
      elsif Res_Stat = IC.Ambiguous then
         sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Ambiguous_Provider));
         return;
      end if;

      declare
         Caller_Comp  : IC.Component_Entry;
         Prov_Entry   : IC.Component_Entry renames On_Demand_Catalog.Items (Prov_Comp);
         Offer        : constant ID.Offer := Prov_Entry.Decls.Offers (Offer_Idx);
         Caller_Depth : constant Natural :=
           (if Known /= 0 and then Records.Values (Known).Valid
            then Records.Values (Known).Activation_Depth else 0);
         Decision     : IC.Bind_Decision;
         Action       : ATab.Bind_Action;
         Slot_Idx     : Natural := 0;
         Evict_Slot   : Natural := 0;
         Evict_PID    : ATab.Process_Word := ATab.No_Process;
      begin
         Caller_Comp.Has_Network :=
           (Known /= 0 and then Records.Values (Known).Valid and then Records.Values (Known).Has_Network);
         --  SEC-029.7 H4: Binding a Login_Helper strictly requires that the
         --  caller's signed manifest declared a Need for this exact contract!
         if ID."=" (Offer.Purity, ID.Login_Helper) then
            declare
               Has_Need : Boolean := False;
            begin
               if Known /= 0 and then Records.Values (Known).Valid then
                  for NI in 1 .. Records.Values (Known).Declared_Need_Total loop
                     if ID."=" (Records.Values (Known).Declared_Needs (NI).Contract, Contract) then
                        Has_Need := True;
                        exit;
                     end if;
                  end loop;
               end if;
               if not Has_Need then
                  Warnings.Warn ("procmgr: Login_Helper bind denied (undeclared manifest Need) for " &
                                 String (Contract.Text (1 .. Contract.Length)));
                  sendReply (sender, REPLY_ERR,
                             IA.Activation_Status'Enum_Rep (IA.Status_Denied_Authority_Amplification));
                  return;
               end if;
               Sync_Login_Attestation_Key_If_Ready;
            end;
         end if;
         Decision := IC.Evaluate_Bind
           (Caller                  => Caller_Comp,
            Provider                => Prov_Entry,
            Offer_Idx               => Offer_Idx,
            Zone_Offline            => Is_Domain_Offline (Caller_Dom),
            Explicit_Proxy_Approved => False);
         if Decision.Outcome = IC.Denied_Offline_Zone then
            Warnings.Warn ("procmgr: interface bind denied (Offline Zone) for " &
                           String (Contract.Text (1 .. Contract.Length)));
            sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Denied_Offline_Zone));
            return;
         elsif Decision.Outcome = IC.Denied_Authority_Amplification then
            Warnings.Warn ("procmgr: interface bind denied (Authority Amplification) for " &
                           String (Contract.Text (1 .. Contract.Length)));
            sendReply (sender, REPLY_ERR,
                       IA.Activation_Status'Enum_Rep (IA.Status_Denied_Authority_Amplification));
            return;
         end if;

         ATab.Request_Bind
           (P             => On_Demand_Pool,
            Domain        => Dom_Word,
            Provider_Comp => Prov_Comp,
            Offer         => Offer,
            Caller_PID    => To_Word (sender),
            Depth         => Caller_Depth + 1,
            Strip_Network => Decision.Strip_Network,
            Now_Ms        => CuBit.Monotonic.Milliseconds,
            Action        => Action,
            Slot_Idx      => Slot_Idx,
            Evict_Slot    => Evict_Slot,
            Evict_PID     => Evict_PID);

         case Action is
            when ATab.Bind_Existing_Ready =>
               declare
                  Prov_PID : constant Process_ID := From_Word (On_Demand_Pool.Slots (Slot_Idx).Provider_PID);
                  Prov_EP  : constant CuBit.Handles.Endpoint := mailboxOf (Prov_PID);
                  Ans      : Message := NULL_MESSAGE;
               begin
                  if Valid (Prov_EP) and then msg.tag.ipc.Accepts_Capability then
                     Ans.tag := (label => REPLY_OK, length => 2, protocol => 0, ipc => <>, reserved => 0);
                     Ans.words (0) := To_Word (Prov_PID);
                     Ans.words (1) := Unsigned_64 (Slot_Idx);
                     declare
                        R_Res : constant HIPC.Reply_Result := HIPC.Reply_With
                          (sender, Ans, [HIPC.Copied (Copy (Prov_EP, H.Read_Write))]);
                        pragma Unreferenced (R_Res);
                     begin
                        null;
                     end;
                  else
                     sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Not_Available));
                  end if;
               end;

            when ATab.Coalesce_Spawning =>
               declare
                  Parked : Boolean := False;
               begin
                  Park_Waiter (Slot_Idx, Parked);
                  if not Parked then
                     sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Refused_Slot_Full));
                  end if;
               end;

            when ATab.Spawn_New =>
               declare
                  Prog_Len : constant Natural := Provider_Programs (Prov_Comp).Length;
                  Prov_PID : Process_ID := No_Process;
                  Parked   : Boolean := False;
               begin
                  if Prog_Len > 0 then
                     Prov_PID := spawnOnDemandProvider
                       (Program_Name      => Provider_Programs (Prov_Comp).Text (1 .. Prog_Len),
                        Target_Dom        => Caller_Dom,
                        Strip_Net         => Decision.Strip_Network,
                        Depth             => Caller_Depth + 1,
                        Pure_Worker       => ID."=" (Offer.Purity, ID.Pure_Worker),
                        Login_Helper      => ID."=" (Offer.Purity, ID.Login_Helper),
                        Login_Proto_Mask  =>
                          CuBit.Login_Helper_Protocol.Protocol_Mask (Offer.Protocol_Mask and 16#FF#),
                        Login_Bound_Owner =>
                          (if ID."=" (Offer.Purity, ID.Login_Helper)
                              and then ID."=" (Offer.Activation, ID.Per_Caller)
                           then sender else No_Process));
                  end if;
                  if Prov_PID = No_Process then
                     --  Roll back slot cleanly by clearing via Note_Provider_Exit fallback.
                     On_Demand_Pool.Reserved_RAM_MB :=
                       On_Demand_Pool.Reserved_RAM_MB - On_Demand_Pool.Slots (Slot_Idx).RAM_Ceiling_MB;
                     On_Demand_Pool.Slots (Slot_Idx) := (others => <>);
                     sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Spawn_Failed));
                     return;
                  end if;
                  ATab.Mark_Spawned (On_Demand_Pool, Slot_Idx, To_Word (Prov_PID));
                  Act_Spawns := Act_Spawns + 1;
                  Park_Waiter (Slot_Idx, Parked);
                  if not Parked then
                     sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Refused_Slot_Full));
                  end if;
               end;

            when ATab.Evict_Idle_First =>
               if Evict_PID /= ATab.No_Process then
                  Act_Evictions := Act_Evictions + 1;
                  stopActivationProcess (From_Word (Evict_PID), Force_Kill => False);
               end if;
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Retry_Evicting));

            when ATab.Refused_Depth_Limit =>
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Refused_Depth_Limit));
            when ATab.Refused_Domain_Cap =>
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Refused_Domain_Cap));
            when ATab.Refused_Slot_Full =>
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Refused_Slot_Full));
            when ATab.Refused_RAM_Budget =>
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Refused_RAM_Budget));
            when ATab.Refused_Max_Clients =>
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Refused_Max_Clients));
            when ATab.Refused_Invalid =>
               sendReply (sender, REPLY_ERR, IA.Activation_Status'Enum_Rep (IA.Status_Malformed_Request));
         end case;
      end;
   end handleInterfaceBind;

   procedure activationExited (Exited : Process_ID) is
      Now        : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Reap_PIDs  : ATab.PID_List;
      Reap_Count : ATab.Slot_Count := 0;
      Tracked    : Boolean := False;
      Had_Wait   : Boolean := False;
      Waiters    : ATab.Client_Array;
      Wait_Cnt   : ATab.Client_Count := 0;
      Slot_Of    : Natural := 0;
      use type ATab.Slot_State, ID.Activation_Kind;
   begin
      if Exited = No_Process then
         return;
      end if;
      --  Drop any parked waiter owned by the exited caller.
      for W in Bind_Waiters'Range loop
         if Bind_Waiters (W).Active and then Bind_Waiters (W).Caller_PID = Exited then
            if H.Valid (Bind_Waiters (W).Reply) then
               declare
                  Ignore_C : constant HIPC.Close_Result := HIPC.Close (Bind_Waiters (W).Reply);
                  pragma Unreferenced (Ignore_C);
               begin
                  null;
               end;
            end if;
            Bind_Waiters (W).Active := False;
            Bind_Waiters (W).Caller_PID := No_Process;
            Bind_Waiters (W).Reply := H.No_Reply;
         end if;
      end loop;
      --  Remember slot index before Note_Provider_Exit clears it so we can wake waiters.
      for S in ATab.Slot_Index loop
         if On_Demand_Pool.Slots (S).State /= ATab.Dormant
           and then On_Demand_Pool.Slots (S).Provider_PID = To_Word (Exited)
         then
            Slot_Of := S;
            if On_Demand_Pool.Slots (S).State = ATab.Spawning
              or else (On_Demand_Pool.Slots (S).Activation = ID.Per_Caller
                       and then On_Demand_Pool.Slots (S).State = ATab.Ready_Headless
                       and then On_Demand_Pool.Slots (S).Num_Clients > 0)
            then
               Act_Faults := Act_Faults + 1;
            end if;
            exit;
         end if;
      end loop;
      ATab.Disconnect_Client (On_Demand_Pool, To_Word (Exited), Now, Reap_PIDs, Reap_Count);
      for I in 1 .. Reap_Count loop
         if Reap_PIDs (I) /= ATab.No_Process then
            stopActivationProcess (From_Word (Reap_PIDs (I)), Force_Kill => False);
         end if;
      end loop;
      ATab.Note_Provider_Exit (On_Demand_Pool, To_Word (Exited), Tracked, Had_Wait, Waiters, Wait_Cnt);
      if Tracked and then Slot_Of in ATab.Slot_Index then
         answerWaitersForSlot (Slot_Of, False, No_Process, IA.Status_Provider_Exited);
      end if;
   end activationExited;

   procedure activationTick is
      use type ATab.Tick_Action;
      Now    : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Action : ATab.Tick_Action := ATab.Tick_None;
      Slot_I : Natural := 0;
      Prov_W : ATab.Process_Word := ATab.No_Process;
   begin
      for Step in 1 .. ATab.Max_Slots loop
         ATab.Tick (On_Demand_Pool, Now, Action, Slot_I, Prov_W);
         exit when Action = ATab.Tick_None;
         case Action is
            when ATab.Tick_None =>
               exit;
            when ATab.Tick_Idle_Shutdown =>
               if Prov_W /= ATab.No_Process then
                  Act_Idle_Reaps := Act_Idle_Reaps + 1;
                  debugPrint ("procmgr: idle-reaping on-demand provider pid" &
                              Image (From_Word (Prov_W)) & LF);
                  stopActivationProcess (From_Word (Prov_W), Force_Kill => False);
               end if;
            when ATab.Tick_Force_Reap =>
               if Prov_W /= ATab.No_Process then
                  Act_Force_Reaps := Act_Force_Reaps + 1;
                  Warnings.Warn ("procmgr: force-killing unresponsive on-demand provider pid" &
                                 Image (From_Word (Prov_W)));
                  stopActivationProcess (From_Word (Prov_W), Force_Kill => True);
               end if;
            when ATab.Tick_Spawn_Timeout =>
               Act_Faults := Act_Faults + 1;
               if Slot_I in ATab.Slot_Index then
                  answerWaitersForSlot (Slot_I, False, No_Process, IA.Status_Timed_Out);
               end if;
               if Prov_W /= ATab.No_Process then
                  Warnings.Warn ("procmgr: on-demand provider pid" & Image (From_Word (Prov_W)) &
                                 " timed out before Ready; killing");
                  stopActivationProcess (From_Word (Prov_W), Force_Kill => True);
               end if;
         end case;
      end loop;
   end activationTick;

   ---------------------------------------------------------------------------
   --  CuBit.Foundation.Service lifecycle hooks & child-exit draining
   ---------------------------------------------------------------------------
   Exits_Notification : CuBit.Handles.Notifications.Waitable :=
     CuBit.Handles.Notifications.No_Waitable;
   Init_Failed : Boolean := False;

   Max_External_PIDs  : constant := 128;
   External_PIDs      : array (1 .. Max_External_PIDs) of Process_ID := [others => No_Process];
   Last_Known_Drivers : array (Service_Role) of Process_ID := [others => No_Process];
   Last_Events_Seen   : CuBit.Readiness.Count := 0;
   Last_Proc_Scan_Ms  : Unsigned_64 := 0;

   procedure Track_External_PID (Pid : Process_ID) is
   begin
      if Pid = No_Process or else Pid = Own_Process or else Records.Find (Pid) /= 0 then
         return;
      end if;
      for K in External_PIDs'Range loop
         if External_PIDs (K) = Pid then
            return;
         end if;
      end loop;
      for K in External_PIDs'Range loop
         if External_PIDs (K) = No_Process then
            External_PIDs (K) := Pid;
            return;
         end if;
      end loop;
   end Track_External_PID;

   procedure Observe_Process_List is
      Listed : constant Unsigned_64 :=
        HC.Process_List (PH.Process_List_Object, processList'Address, Process_List_Bytes);
      Count  : Natural := 0;
   begin
      for R in Service_Role range 1 .. Maximum_Role loop
         declare
            Cur : constant Process_ID := Registered_Driver (R);
         begin
            if Last_Known_Drivers (R) /= No_Process
              and then Last_Known_Drivers (R) /= Cur
            then
               Track_External_PID (Last_Known_Drivers (R));
            end if;
            if Cur /= No_Process then
               Track_External_PID (Cur);
            end if;
            Last_Known_Drivers (R) := Cur;
         end;
      end loop;
      if Listed /= Unsigned_64'Last then
         Count := Natural (Unsigned_64'Min (Listed, Process_List_Bytes / Process_Entry_Bytes));
         for I in 0 .. Count - 1 loop
            Track_External_PID (CuBit.Process_List.Get (processList'Address, I).Identity);
         end loop;
      end if;
   end Observe_Process_List;

   procedure Handle_Child_Exit
     (Exited : Process_ID;
      Report : CuBit.Child_Exits.Report)
   is
      Known : constant Records.Index := Records.Find (Exited);
   begin
      if processListed (Exited) then
         return;
      end if;
      --  What it offered (a service-owned publication) goes with it.
      Publication_Offers.Owner_Ended (Exited);
      --  Processes procmgr launched, by manifest identity; the
      --  kernel's "kernel: process killed" record says why when
      --  one faulted. Others (devmgr's) are devmgr's to log.
      --  A launch procmgr withdrew before resuming it never ran;
      --  the withdrawal was reported where procmgr decided it.
      if Known /= 0 and then Records.Values (Known).Valid
        and then not Records.Values (Known).Resumed
      then
         Warnings.Inform
           ("procmgr: launch attempt " &
            Records.Values (Known).Identity (1 .. Records.Values (Known).Identity_Length) &
            " pid" & Image (Exited) & " withdrawn before it ran");
      elsif Known /= 0 and then Records.Values (Known).Valid then
         declare
            Line : constant String :=
              "procmgr: process " &
              Records.Values (Known).Identity (1 .. Records.Values (Known).Identity_Length) &
              " pid" & Image (Exited) &
              (if Report.Kind = CuBit.Child_Exits.Stopped
               then " stopped (killed or faulted)"
               else " exited code" & Unsigned_64'Image (Report.Code)) &
              --  Its own reason goes to its logstore ring, if
              --  it has one: the kernel console is gone (ABI-002).
              (if Report.Kind /= CuBit.Child_Exits.Stopped
                 and then Report.Code = CuBit.Startup_Check.Startup_Refused
               then " (stopped by its CAP-003 startup check)" else "") &
              --  Why, filed under it in logstore (LOG-004): the
              --  kernel's typed fault report, its own last words.
              (if Report.Kind = CuBit.Child_Exits.Stopped or else Report.Code /= 0
               then "; why: (logs.recent """ &
                    Records.Values (Known).Identity
                      (1 .. Records.Values (Known).Identity_Length) & """)"
               else "");
         begin
            if Report.Kind = CuBit.Child_Exits.Stopped or else Report.Code /= 0 then
               Warnings.Warn (Line);
            else
               Warnings.Inform (Line);
            end if;
         end;
      end if;
      --  Supervision (SUP-001): its edge, and its children reaped.
      superviseEnded
        (Exited, Report.Kind = CuBit.Child_Exits.Stopped or else Report.Code /= 0);
      if Known /= 0 then
         --  How it ended: logstore tells its last records
         --  when that was abnormal (LOG-003).
         Sources.Exited
           (Exited,
            (if Report.Kind = CuBit.Child_Exits.Stopped
             then (Outcome => CuBit.Log_Sources.Stopped, Code => 0)
             elsif Report.Code /= 0
             then (Outcome => CuBit.Log_Sources.Failed,
                   Code => CuBit.Log_Sources.Exit_Code (Report.Code))
             else (Outcome => CuBit.Log_Sources.Normal, Code => 0)));
         if Records.Values (Known).Metric_Outlet then
            Metric_Sources.Exited (Exited);
         end if;
      end if;
      forgetLate (Exited);
      --  Its launch handles, its requester's notice, its
      --  debug sessions (before its record goes).
      launchHandlesExited (Exited, Known, Report);
      for Registrant of Registrants loop
         if Registrant = Exited then
            Registrant := No_Process;
         end if;
      end loop;
      forgetLaunchState (Exited);
      Discard_Held_Bootstrap (Exited);
      if Known /= 0 and then Records.Values (Known).Valid then
         if Records.Values (Known).Domain_Counted then
            declare
               Exit_Dom  : constant DI.Domain_Identity := Records.Values (Known).Domain;
               Dom_Found : Boolean;
               Dom_Rec   : DR.Domain_Record;
               Rev_Cnt   : DR.Domain_Count;
            begin
               DR.Note_Process_Delta
                 (Domains_State, Exit_Dom, Increment => False);
               Records.Values (Known).Domain_Counted := False;
               --  Phase 3A: Auto-reap ephemeral shielded app sandboxes
               --  when their last process exits.
               if Is_Domain_Auto_Reap (Exit_Dom) then
                  DR.Lookup (Domains_State, Exit_Dom, Dom_Found, Dom_Rec);
                  if Dom_Found and then Dom_Rec.Process_Count = 0 then
                     Broadcast_Domain_Lifecycle (DCA.Op_Revoke_Domain, Exit_Dom);
                     if H.Valid (PH.Domain_Authority) then
                        declare
                           Ignore_R : constant Domain_ABI.Outcome :=
                             CuBit.Handles.Domains.Revoke
                               (PH.Domain_Authority, Exit_Dom);
                           pragma Unreferenced (Ignore_R);
                        begin
                           null;
                        end;
                     end if;
                     DR.Revoke_Subtree (Domains_State, Exit_Dom, Rev_Cnt);
                     Clear_Domain_Home (Exit_Dom);
                     debugPrint ("procmgr: auto-reaped shielded app domain" &
                                 Unsigned_64'Image (DI.To_Word (Exit_Dom)) & LF);
                  end if;
               end if;
            end;
         end if;
         closeChildHandles
           (Records.Values (Known).Control, Records.Values (Known).Mailbox);
      end if;
      Records.Remove (Exited);
      clearAuthorityForPID (Exited);
      declare
         Cleanup_Deadline : constant Unsigned_64 :=
           (if Shutting_Down then Deadline_After (2_000)
            else Deadline_After (5_000));
      begin
         releaseNetworkOwner (Exited, Cleanup_Deadline);
         releaseFilesystemOwner (Exited, Cleanup_Deadline);
      end;
      if Valid (PH.Config) then
         declare
            Cfg_Clean : Message := NULL_MESSAGE;
            Ignore_T  : MessageTag;
            pragma Unreferenced (Ignore_T);
         begin
            Cfg_Clean.tag := (label => CuBit.Filesystems.OP_REVOKE_ACL,
                              length => 1, protocol => 0, ipc => <>, reserved => 0);
            Cfg_Clean.words (0) := To_Word (Exited);
            Ignore_T := capCall (PH.Config, Cfg_Clean, Deadline_After (200));
         end;
      end if;
      if not Valid (Secrets_Endpoint) then
         Secrets_Synced := False;
      elsif ensureSecretsPolicy then
         declare
            Sec_Clean : Message := NULL_MESSAGE;
            Ignore_ST : MessageTag;
            pragma Unreferenced (Ignore_ST);
         begin
            Sec_Clean.tag :=
              (label => CuBit.Secrets_Protocol.Revoke_Process_Operation,
               length => 1, protocol => 0, ipc => <>, reserved => 0);
            Sec_Clean.words (0) := To_Word (Exited);
            Ignore_ST := capCall (Secrets_Policy, Sec_Clean, Deadline_After (200));
         end;
      end if;
      if not Valid (Models_Endpoint) then
         Models_Synced := False;
      end if;
      --  GPU-014: what it posted to the renderer report, and
      --  its own entry, turn stale (devmgr keeps them).
      declare
         Delivered : Boolean;
      begin
         CuBit.Graphics_Report.Posting.Gone
           (PH.Device_Manager,
            CuBit.Graphics_Report.Subject_Id
              (CuBit.Process_IDs.To_Word (Exited) and CuBit.Graphics_Report.Maximum_Word),
            Delivered);
      end;
      superviseExit
        (Exited, Report.Kind = CuBit.Child_Exits.Stopped or else Report.Code /= 0);
      switchExited
        (Exited, Report.Kind /= CuBit.Child_Exits.Stopped and then Report.Code = 0);
      activationExited (Exited);
      --  Last: its filesystem owner was released above, so
      --  a commit this starts sees its writes (PWR-003).
      shutdownExited
        (Exited, Report.Kind /= CuBit.Child_Exits.Stopped and then Report.Code = 0);
   end Handle_Child_Exit;

   procedure Drain_Child_Exits is
      use type CuBit.Readiness.Count;
      Now_Events  : constant CuBit.Readiness.Count :=
        CuBit.Readiness.Produced (CuBit.Readiness.Events);
      Drained_Any : Boolean := False;
      Found       : Boolean := False;
      Report      : CuBit.Child_Exits.Report;
      Live_PIDs   : array (1 .. Records.Capacity) of Process_ID := [others => No_Process];
      Live_Count  : Natural := 0;
   begin
      if Now_Events = Last_Events_Seen then
         return;
      end if;
      Last_Events_Seen := Now_Events;

      for R in Service_Role range 1 .. Maximum_Role loop
         declare
            Cur : constant Process_ID := Registered_Driver (R);
         begin
            if Last_Known_Drivers (R) /= No_Process
              and then Last_Known_Drivers (R) /= Cur
            then
               Track_External_PID (Last_Known_Drivers (R));
            end if;
            if Cur /= No_Process then
               Track_External_PID (Cur);
            end if;
            Last_Known_Drivers (R) := Cur;
         end;
      end loop;

      loop
         Drained_Any := False;
         Live_Count := 0;
         for I in Records.Values'Range loop
            if Records.Values (I).Valid then
               Live_Count := Live_Count + 1;
               Live_PIDs (Live_Count) := Records.Values (I).PID;
            end if;
         end loop;
         for I in 1 .. Live_Count loop
            CuBit.Process_Events.Take_Exit (Live_PIDs (I), Found, Report);
            if Found then
               Drained_Any := True;
               Handle_Child_Exit (Report.Process, Report);
            end if;
         end loop;
         for K in External_PIDs'Range loop
            if External_PIDs (K) /= No_Process then
               CuBit.Process_Events.Take_Exit (External_PIDs (K), Found, Report);
               if Found then
                  Drained_Any := True;
                  External_PIDs (K) := No_Process;
                  Handle_Child_Exit (Report.Process, Report);
               end if;
            end if;
         end loop;
         exit when not Drained_Any;
      end loop;
   end Drain_Child_Exits;

   procedure Init_Procmgr (OK : out Boolean) is
   begin
      --  ABI-002: this process's debug text goes into its logstore ring, never
      --  the kernel console. It starts before logstore: the lines wait in the
      --  route's queue until logstore is known (Warnings binds it), and the
      --  registrar channel, opened first, names this process to logstore.
      CuBit.Console_Route.Route_Awaiting;
      Sources.Started (Own_Process, "com.cubit.procmgr", "procmgr.svc");
      debugPrint ("procmgr: starting..." & LF);
      if not PH.Valid then
         --  Without devmgr's handles procmgr can start nothing.
         debugPrint ("procmgr: launch configuration missing its handles; stopping" & LF);
         Init_Failed := True;
         OK := False;
         return;
      end if;
      HC.Use_Self_Process (PH.Self_Process);
      HIPC.Use_Own_Endpoint (PH.Self_Recv);
      setFixedProviders;

      --  Register as DRIVER_PROCMGR
      declare
         ignore : Unsigned_64;
      begin
         ignore := registerDriver (DRIVER_PROCMGR, PH.Registration);
      end;

      --  IPC revision 2, E3: create procmgr's exits/faults notification, bind it
      --  to this thread, and register a Wake handle via Call on Self_Process so
      --  child retirements wake procmgr cleanly.
      declare
         package N renames CuBit.Handles.Notifications;
         use type N.ABI.Outcome;
         Waker : N.Waker;
         Bind_OK : Boolean;
      begin
         if N.Create (PH.Self_Process, Exits_Notification) = N.ABI.Ok
           and then N.Bind_Leaf_To_Thread (Exits_Notification, N.Reports_Root_Badge) = N.ABI.Ok
           and then N.Mint_Waker (Exits_Notification, 1, Grant => False, Result => Waker) = N.ABI.Ok
         then
            Bind_OK := HC.Bind_Reports_Notification (N.Word_Of (Waker));
            pragma Unreferenced (Bind_OK);
            Bind_OK := N.Close (Waker);
         end if;
      end;

      --  Cache CMOS at the bootstrap rendezvous, before OP_READY/startPlan.
      --  devmgr is receiving here, not synchronously launching a child through us.
      --  No later ACPI or driver launch makes this handover request.
      declare
         Request  : Message := NULL_MESSAGE;
         Received : HIPC.Carried;
         Tag      : MessageTag;
         use type H.ABI.Kind;
      begin
         Request.tag := (label => CMOS_Wire.Request_Label, length => CMOS_Wire.Request_Words,
                         protocol => 0, ipc => <>, reserved => 0);
         Tag := HIPC.Call_Accepting (PH.Ready, Request, Deadline_After (1_000), Received);
         declare
            Taken : constant HIPC.Accepted_IO_Ports := HIPC.Accept_IO_Ports (Received);
            Actual : constant HIPC.Description :=
              (if Taken.OK then HIPC.Describe (Taken.Value)
               else (Current => False, Why => H.ABI.Invalid_Handle));
            Frame : constant CMOS_Wire.Decoded := CMOS_Wire.Decode
              ([Request.words (0), Request.words (1), Request.words (2), Request.words (3)]);
         begin
            --  Retain every received handle until process teardown, even on bad
            --  metadata. Invalid carriage is never installed or used for access.
            if Taken.OK then
               CMOS_Boot_Ports := Taken.Value;
            end if;
            if Tag.label = CMOS_Wire.Reply_Label and then Tag.length = CMOS_Wire.Reply_Words
              and then Tag.protocol = 0 and then Frame.Valid and then Actual.Current
              and then Actual.Kind = H.ABI.IO_Ports and then Actual.Object = CMOS_Wire.First_Port
              and then Actual.Parameter = CMOS_Wire.Port_Count (Frame.Value.Device)
              and then Actual.Held = Read_Write_Grant
            then
               CMOS_Boot_Receipt := Frame.Value;
               CMOS_Boot_Valid := True;
               debugPrint ("procmgr: cmos bootstrap receipt cached" & LF);
            else
               debugPrint ("procmgr: optional cmos handover unavailable" & LF);
            end if;
         end;
      end;

      --  Signal devmgr that we are ready
      declare
         OP_READY : constant Unsigned_32 := 16#FF00#;
         ignore   : MessageTag;
      begin
         --  This is intentionally before the synchronous ready handoff. The
         --  firmware diagnostic panel retains the bounded bootstrap line, so a
         --  headless physical boot distinguishes "blocked in handoff" from
         --  "resumed and failed during bootstrap" without relying on serial.
         debugPrint ("procmgr: bootstrap handoff sent" & LF);
         ignore := capSend (PH.Ready,
            (tag          => (label => OP_READY, length => 0,
                              protocol => 0, ipc => <>, reserved => 0),
             authorityTag => 0,
             words        => [others => 0], senderDomain => <>), CuBit.Messages.Wait_Forever);
         debugPrint ("procmgr: bootstrap handoff returned" & LF);
      end;

      debugPrint ("procmgr: registered as driver" & LF);

      --  Reserve ELF buffer owned region and commit initial pages
      debugPrint ("procmgr: bootstrap 1/4 allocating launch buffer" & LF);
      declare
         ret : Unsigned_64;
      begin
         ret := CuBit.Owned_Reservations.Reserve
           (Unsigned_64 (MAX_ELF_BUF_PAGES) * Unsigned_64 (PAGE_SIZE));
         if ret = 0 or else
           not CuBit.Owned_Reservations.Change
             (ret, Unsigned_64 (INITIAL_BUF_PAGES) * Unsigned_64 (PAGE_SIZE),
              CuBit.Owned_Reservations.Commit)
         then
            debugPrint ("procmgr: launch buffer reserve/commit failed" & LF);
            Init_Failed := True;
            OK := False;
            return;
         end if;
         elfBuf := To_Address (Integer_Address (ret));
      end;
      debugPrint ("procmgr: bootstrap 1/4 launch buffer ready" & LF);

      --  CAP_MEMORY exchange buffer for filesystem path and scope calls.
      debugPrint ("procmgr: bootstrap 2/4 creating filesystem buffer" & LF);
      declare
         Loan_OK : Boolean;
      begin
         CuBit.Memory_Loans.Create_Mapped (INITIAL_BUF_PAGES, FS_Buf, Loan_OK);
         if not Loan_OK then
            debugPrint ("procmgr: FS buffer creation failed" & LF);
            Init_Failed := True;
            OK := False;
            return;
         end if;
      end;
      debugPrint ("procmgr: bootstrap 2/4 filesystem buffer ready" & LF);

      --  CAP_MEMORY exchange buffer for Config policy and setting queries.
      debugPrint ("procmgr: bootstrap 3/4 creating config buffer" & LF);
      CuBit.Memory_Loans.Create_Mapped (INITIAL_BUF_PAGES, Config_Buf, Config_Buf_Ready);
      if not Config_Buf_Ready then
         debugPrint ("procmgr: config buffer unavailable" & LF);
      else
         debugPrint ("procmgr: bootstrap 3/4 config buffer ready" & LF);
      end if;

      Initialize_Trust_Domains;
      ATab.Init (On_Demand_Pool, RAM_Budget_MB => 128);

      --  Process init.ccl to spawn Stage 2 programs
      debugPrint ("procmgr: bootstrap 4/4 reading startup profile" & LF);
      declare
         Compiled : Boolean;
      begin
         --  Verify init.ccl strictly against the read-only image trust list;
         --  device-local enrolled builders are merged only after that check.
         loadImageTrustList;
         processInitCCL (Compiled);
         if Compiled then
            loadEnrolledBuilders;
            --  The current system generation's pins, before anything starts.
            applyCurrentGeneration;
            startPlan;
         end if;
      end;

      if Valid (PH.Kernel_Upgrade_Authority) then
         declare
            package KU renames CuBit.Handles.Kernel_Upgrades;
            use type Kernel_Upgrade_ABI.Outcome;
            St : constant KU.Status_Info := KU.Query_Status (PH.Kernel_Upgrade_Authority);
            Id : constant KU.Identity_Info := KU.Query_Identity (PH.Kernel_Upgrade_Authority);
         begin
            if St.Answered and then St.Outcome = Kernel_Upgrade_ABI.OK
              and then Id.Answered and then Id.Outcome = Kernel_Upgrade_ABI.OK
            then
               declare
                  Maj  : constant Unsigned_64 := Shift_Right (Id.Version_Packed, 32) and 16#FFFF#;
                  Min  : constant Unsigned_64 := Shift_Right (Id.Version_Packed, 16) and 16#FFFF#;
                  Pat  : constant Unsigned_64 := Id.Version_Packed and 16#FFFF#;
                  AMaj : constant Unsigned_64 := Shift_Right (St.ABI_Packed, 16) and 16#FFFF#;
                  AMin : constant Unsigned_64 := St.ABI_Packed and 16#FFFF#;
               begin
                  debugPrint ("procmgr: CAP_KERNEL_UPGRADE ready: com.cubit-os.kernel"
                              & Unsigned_64'Image (Maj) & "."
                              & Unsigned_64'Image (Min) & "."
                              & Unsigned_64'Image (Pat)
                              & " gen=" & Unsigned_64'Image (St.Swap_Generation)
                              & " abi=" & Unsigned_64'Image (AMaj) & "."
                              & Unsigned_64'Image (AMin) & LF);
               end;
            else
               debugPrint ("procmgr: CAP_KERNEL_UPGRADE query refused" & LF);
            end if;
         end;
      end if;

      debugPrint ("procmgr: ready, entering receive loop" & LF);

      --  IPC rev 2: register a waker on Exits_Notification (badge 2) with devmgr
      --  so devmgr can wake procmgr when a HID Start/Release child action is queued.
      if CuBit.Handles.Notifications.Valid (Exits_Notification)
        and then Valid (PH.Device_Manager)
      then
         declare
            package N renames CuBit.Handles.Notifications;
            use type N.ABI.Outcome;
            Devmgr_Waker : N.Waker := N.No_Waker;
            Watch_Msg    : Message := NULL_MESSAGE;
            Watch_Res    : HIPC.Call_Result;
            Ignore_Close : Boolean;
            pragma Unreferenced (Ignore_Close);
         begin
            if N.Mint_Waker (Exits_Notification, 2, Grant => False, Result => Devmgr_Waker) = N.ABI.Ok then
               Watch_Msg.tag := (label => CS.Watch_Actions_Operation, length => 0,
                                 protocol => 0, ipc => <>, reserved => 0);
               Watch_Res := HIPC.Call_With
                 (PH.Device_Manager, Watch_Msg, Deadline_After (1_000),
                  [1 => HIPC.Moved (Devmgr_Waker)], 0);
               if not Watch_Res.Sent_Taken then
                  Ignore_Close := N.Close (Devmgr_Waker);
               end if;
            end if;
         end;
         drainDevmgrChildActions;
      end if;

      Observe_Process_List;
      Last_Proc_Scan_Ms := CuBit.Monotonic.Milliseconds;
      OK := True;
   end Init_Procmgr;

   procedure Tick_Procmgr
     (Now  : F.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      Now_Ms : constant Unsigned_64 := Unsigned_64 (Now);
   begin
      if CuBit.Handles.Notifications.Valid (Exits_Notification) then
         declare
            Bits : constant Unsigned_64 :=
              CuBit.Handles.Notifications.Wait
                (Exits_Notification, CuBit.Handles.Notifications.Now);
         begin
            if (Bits and 2) /= 0 then
               drainDevmgrChildActions;
            end if;
         end;
      end if;
      if Now_Ms >= Last_Proc_Scan_Ms + 50 then
         Observe_Process_List;
         Last_Proc_Scan_Ms := Now_Ms;
      end if;
      Drain_Child_Exits;
      Warnings.Pump;
      Sources.Pump;
      Metric_Sources.Pump;
      if Pending_On_Demand_Lexicon then
         startOnDemandLexicon;
      end if;
      if Parked_First /= null then
         resumeParked;
      end if;
      if introductionsDue then
         --  After this pass's Warnings.Pump: procmgr's registrar is open.
         introduceRegistered;
      end if;
      Sync_Secrets_Identities_If_Ready;
      Sync_Wifi_Secrets_Identity_If_Ready;
      if Plan_Awaits_Logstore and then not Introduce_When_Registered (DRIVER_LOGSTORE) then
         --  logstore registered and was introduced (or will not be): the
         --  plan goes on.
         Plan_Awaits_Logstore := False;
         continuePlan;
      end if;
      restartDue;
      switchTick;
      activationTick;
      shutdownTick;
   end Tick_Procmgr;

   procedure Handle_Procmgr_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Route : constant Handle_Admission.Route :=
        HA.Route_Of (Request.authorityTag, Request.tag.label);
   begin
      if Route = HA.Handle_Request then
         handleHandleRequest (From, Request);
      elsif Route = HA.Session_Debug_Request then
         handleSessionDebug (From, Request);
      elsif Route = HA.Refused then
         if LH.Is_Operation_Label (Request.tag.label)
           or else Request.tag.label = LH.Session_Debug_Operation
         then
            answerHandle (From, LH.Not_A_Handle);
         else
            sendReply (From, REPLY_ERR, 0);
         end if;
      else
         case Request.tag.label is
            when OP_LAUNCH =>
               handleLaunch (From, Request);
            when LAuth.Table_Operation =>
               handleLaunchTable (From, Request);
            when Staged_Switch_Operation =>
               handleStagedSwitch (From, Request);
            when LH.Debug_Records_Operation =>
               handleDebugRecords (From, Request);
            when LH.Bind_Notice_Wake_Op =>
               handleBindNoticeWake (From);
            when LH.Take_Exit_Notice_Op =>
               handleTakeExitNotice (From);
            when CuBit.Channel_Protocol.OP_INTRODUCE =>
               declare
                  use type CuBit.Channel_Contracts.Contract;
                  Is_Intro, Valid_Intro : Boolean;
                  Wanted                : CuBit.Channel_Contracts.Contract;
                  Ignore_Conn           : Unsigned_16;
                  Known                 : constant Records.Index := Records.Find (From);
                  Allowed               : constant Boolean :=
                    Known /= 0 and then Records.Values (Known).Valid
                    and then (Records.Values (Known).Identity
                                (1 .. Records.Values (Known).Identity_Length) = "com.cubit.bench-input"
                              or else Records.Values (Known).Identity
                                (1 .. Records.Values (Known).Identity_Length) = "com.cubit.input-stress");
                  Desktop_Ep : constant CuBit.Handles.Endpoint :=
                    (if Registrants (DRIVER_DESKTOP) /= No_Process
                     then mailboxOf (Registrants (DRIVER_DESKTOP))
                     else H.No_Endpoint);
                  Replied    : Boolean := False;
                  Ignore_Ret : Unsigned_64;
               begin
                  CuBit.Channels.Decode_Introduce (Request, Is_Intro, Valid_Intro, Wanted, Ignore_Conn);
                  if Valid_Intro and then Wanted = CuBit.Input_Rings.Contract
                    and then Request.tag.ipc.Accepts_Capability and then Allowed and then Valid (Desktop_Ep)
                  then
                     declare
                        Res : constant HIPC.Reply_Result := HIPC.Reply_With
                          (From, CuBit.Channels.Introduction_Reply,
                           [HIPC.Copied (Badged (Desktop_Ep, Read_Write_Grant,
                                                 CuBit.Input.Source_Ring_Tag))]);
                     begin
                        Replied := Res.Outcome /= HIPC.Refused;
                     end;
                  end if;
                  if not Replied then
                     Ignore_Ret := reply (From, CuBit.Channels.Refusal_Reply
                       (if not Allowed then CuBit.Channel_Protocol.Not_Admitted
                        else CuBit.Channel_Protocol.No_Room));
                  end if;
               end;
            when CuBit.Child_Specs.Start_Operation =>
               handleStartChild (From, Request);
            when CuBit.Child_Specs.Release_Operation =>
               releaseChild (From, Request);
            when CuBit.System_Stops.Stop_Operation =>
               handleSystemStop (From, Request, Apps_Only => False);
            when CuBit.System_Stops.Stop_Apps_Operation =>
               handleSystemStop (From, Request, Apps_Only => True);
            when CuBit.Service_Replacement.Switch_Operation =>
               handleServiceSwitch (From, Request);
            when CuBit.Service_Replacement.Boot_Stage_Operation =>
               handleServiceSwitch (From, Request, Stage => True);
            when CuBit.Service_Replacement.Handoff_Verify_FS_Operation =>
               handleVerifyFSHandoff (From, Request);
            when CuBit.Service_Replacement.Handoff_Verify_Desktop_Operation =>
               handleVerifyDesktopHandoff (From, Request);
            when CuBit.Service_Replacement.Handoff_Verify_Secrets_Operation =>
               handleVerifySecretsHandoff (From, Request);
            when CuBit.Service_Replacement.Handoff_Verify_TLS_Operation =>
               handleVerifyTLSHandoff (From, Request);
            when CuBit.Service_Replacement.Handoff_Verify_Netmgr_Operation =>
               handleVerifyNetmgrHandoff (From, Request);
            when CuBit.Service_Replacement.Handoff_Verify_Procmgr_Operation =>
               handleVerifyProcmgrHandoff (From, Request);
            when CuBit.Service_Replacement.Handoff_Swap_NVMe_Operation
               | CuBit.Service_Replacement.Handoff_Swap_Devmgr_Service_Operation =>
               declare
                  Fwd    : Message := NULL_MESSAGE;
                  Tag    : MessageTag;
                  Ans    : Message := NULL_MESSAGE;
                  Ignore : Unsigned_64;
               begin
                  if From /= No_Process
                    and then Request.senderDomain = Domain_Identities.System_Domain
                    and then H.Valid (PH.Device_Manager)
                  then
                     Fwd.tag := (label => Request.tag.label,
                                 length => 2, protocol => 0, ipc => <>, reserved => 0);
                     Fwd.words (0) := Request.words (0);
                     Fwd.words (1) := Request.words (1);
                     Tag := capCall (PH.Device_Manager, Fwd, CuBit.Monotonic.Milliseconds + 20_000);
                     Ans.tag := (label => (if Tag.label = REPLY_OK then REPLY_OK else REPLY_ERR),
                                 length => 3, protocol => 0, ipc => <>, reserved => 0);
                     Ans.words (0) := Fwd.words (0);
                     Ans.words (1) := Fwd.words (1);
                     Ans.words (2) := Fwd.words (2);
                  else
                     Ans.tag := (label => REPLY_ERR, length => 0, protocol => 0, ipc => <>, reserved => 0);
                  end if;
                  Ignore := reply (From, Ans);
               end;
            when CuBit.Launch_Grants.Places_Operation =>
               handleDelegatedPlaces (From, Request);
            when CuBit.Program_Descriptions.Description_Operation =>
               handleProgramDescription (From, Request);
            when CuBit.Result_Signatures.Signatures_Operation =>
               handleProgramSignatures (From, Request);
            when CuBit.Process_Observer.List_Label =>
               handleProcessList (From, Request);
            when CuBit.Service_Publication_Catalog.Offer_Operation =>
               handleOfferPublication (From, Request);
            when LI.Await_Request =>
               if Request.authorityTag = LI.Introducer_Tag then
                  handleAwaitIntroduction (From, Request);
               else
                  sendReply (From, REPLY_ERR, 0);
               end if;
            when LI.Refresh_Desktop_Request =>
               if Request.authorityTag = LI.Introducer_Tag then
                  handleRefreshDesktop (From, Request);
               else
                  sendReply (From, REPLY_ERR, 0);
               end if;
            when LI.Refresh_Wifi_Request =>
               if Request.authorityTag = LI.Introducer_Tag then
                  handleRefreshWifi (From, Request);
               else
                  sendReply (From, REPLY_ERR, 0);
               end if;
            when LI.Refresh_Bluetooth_Request =>
               if Request.authorityTag = LI.Introducer_Tag then
                  handleRefreshBluetooth (From, Request);
               else
                  sendReply (From, REPLY_ERR, 0);
               end if;
            when CuBit.App_Names.Describe_Operation =>
               handleAppDescribe (From, Request);
            when DCA.Op_Domain_List | DCA.Op_Domain_Inspect |
                 DCA.Op_Domain_Spawn_Sub | DCA.Op_Domain_Freeze |
                 DCA.Op_Domain_Unfreeze | DCA.Op_Domain_Revoke |
                 DCA.Op_Domain_Create_Bridge | DCA.Op_Domain_Update_Claims |
                 DCA.Op_Domain_Authority =>
               Handle_Domain_Control (From, Request);
            when IA.OP_INTERFACE_READY =>
               handleInterfaceReady (From, Request);
            when IA.OP_INTERFACE_QUERY =>
               handleInterfaceQuery (From, Request);
            when IA.OP_INTERFACE_PROMOTE_GUI =>
               handleInterfacePromoteGUI (From, Request);
            when IA.OP_INTERFACE_DEMOTE_GUI =>
               handleInterfaceDemoteGUI (From, Request);
            when IA.OP_INTERFACE_FORCE_REAP =>
               handleInterfaceForceReap (From, Request);
            when IA.OP_INTERFACE_SET_DEFAULT =>
               handleInterfaceSetDefault (From, Request);
            when IA.OP_INTERFACE_BIND =>
               handleInterfaceBind (From, Request);
            when IA.OP_INTERFACE_SCAN_CATALOG =>
               handleInterfaceScanCatalog (From, Request);
            when others =>
               sendReply (From, REPLY_ERR, 0);
         end case;
      end if;
   end Handle_Procmgr_Request;

   function Procmgr_Deadline (Now : F.Milliseconds) return F.Milliseconds is
      Now_Ms            : constant Unsigned_64 := Unsigned_64 (Now);
      Awaiting_Logstore : constant Boolean :=
        (Warnings.Pending and then Registrants (DRIVER_LOGSTORE) /= No_Process)
        or else introductionsDue;
      Deadline          : Unsigned_64 := Unsigned_64 (FRT.Wait_Forever_Ms);
      Restart_At        : constant Unsigned_64 := nextRestart;
      Wake_At           : constant Unsigned_64 := SQ.Wake_At (Stop_Sequence);
      Act_Deadline      : constant Unsigned_64 := ATab.Next_Deadline (On_Demand_Pool);
   begin
      if Pending_On_Demand_Lexicon then
         return Now;
      end if;
      if Parked_First /= null or else Awaiting_Logstore or else Service_Switches.Active (Switch) then
         Deadline := Unsigned_64'Min (Deadline, Now_Ms + Registration_Poll_Ms);
      end if;
      if Restart_At /= 0 then
         Deadline := Unsigned_64'Min (Deadline, Restart_At);
      end if;
      if Wake_At /= 0 then
         Deadline := Unsigned_64'Min (Deadline, Wake_At);
      end if;
      if Act_Deadline /= 0 then
         Deadline := Unsigned_64'Min (Deadline, Act_Deadline);
      end if;
      return F.Milliseconds (Deadline);
   end Procmgr_Deadline;

   procedure Quiesce_Procmgr is
      Ignore_N : Boolean;
      Ignore_C : HIPC.Close_Result;
      pragma Unreferenced (Ignore_N, Ignore_C);
   begin
      CuBit.Console_Route.Flush;
      if CuBit.Handles.Notifications.Valid (Exits_Notification) then
         Ignore_N := CuBit.Handles.Notifications.Close (Exits_Notification);
         Exits_Notification := CuBit.Handles.Notifications.No_Waitable;
      end if;
      if Valid (TLS_Policy) then
         Ignore_C := HIPC.Close (TLS_Policy);
         TLS_Policy := H.No_Endpoint;
      end if;
      if Valid (Metrics_Policy) then
         Ignore_C := HIPC.Close (Metrics_Policy);
         Metrics_Policy := H.No_Endpoint;
      end if;
      if Valid (Secrets_Policy) then
         Ignore_C := HIPC.Close (Secrets_Policy);
         Secrets_Policy := H.No_Endpoint;
      end if;
   end Quiesce_Procmgr;

   package Procmgr_Service is new CuBit.Foundation.Service
     (Service_Role              => F.No_Role,
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Deliver_Control_Events    => False,
      Init                      => Init_Procmgr,
      Handle_Request            => Handle_Procmgr_Request,
      Tick                      => Tick_Procmgr,
      Next_Deadline             => Procmgr_Deadline,
      Quiesce                   => Quiesce_Procmgr,
      Use_Before_Request_Tick   => True);

begin
   Procmgr_Service.Run;
   if Init_Failed then
      declare
         Ignore : Unsigned_64;
         pragma Unreferenced (Ignore);
      begin
         Ignore := syscall (SYSCALL_EXIT, 1);
      end;
   end if;
end main;
