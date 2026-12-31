with Interfaces;
with CCL.Resource_Sections;
with CCL.Device_Sections;
with CuBit.Network_Authority;
with CuBit.Render_Authority;
with CuBit.Firmware_Snapshot_Authority;
with CuBit.ACPI_Hardware_Authority;
with CuBit.Publication_Grants;
with CuBit.Self_Offers;
with CuBit.Platform_Power_Authority;
with CuBit.Trace_Authority;
with CuBit.Test_Console_Authority;
with CuBit.VM_Create_Authority;
with CuBit.Program_Descriptions;
with CuBit.Startup_Tables;
with CuBit.Channel_Limits;
with CuBit.Interface_Declarations;

--  The checked content of an executable manifest and of a service catalog,
--  whatever notation it was read from. CCL.Manifests.Encoding writes the
--  ELF sections from it, so every frontend produces the same bytes for the
--  same declaration (docs/ccl-typed-manifests.md).
package CCL.Manifests.Model with SPARK_Mode => On is
   use Interfaces;

   MAX_REQUESTS : constant := MAX_BINDINGS;
   type Rights_Kind is (Read_Only, Write_Only, Read_Write);
   for Rights_Kind use (Read_Only => 1, Write_Only => 2, Read_Write => 3);
   --  Manifest / catalog declared role sensitivity (encoded into byte +2 of
   --  each 16-byte .cubit.caps entry; CTX-002).
   type Role_Tier is (Standard_Role, Admin_Control, TCB_Hardware);
   for Role_Tier use (Standard_Role => 0, Admin_Control => 1, TCB_Hardware => 2);
   --  Device and scheduling requests travel in .cubit.resources, never in
   --  .cubit.caps: device resources are authorized by a path separate from
   --  endpoint delegation (docs/ccl-driver-manifests.md).
   type Request_Kind is
     (Framebuffer_Request, Service_Request, Notification_Request, Network_Request,
      Render_Request, Firmware_Snapshot_Request, ACPI_Hardware_Request, Publication_Request,
      Offerable_Self_Request, Device_Memory_Request, IO_Port_Request, Interrupt_Request, DMA_Request, Scheduling_Request,
      Platform_Power_Request, Trace_Request, Test_Console_Request, VM_Create_Request,
      Interface_Request);
   package Sections renames CCL.Resource_Sections;
   for Request_Kind use
     (Framebuffer_Request => 1, Service_Request => 2, Notification_Request => 7,
      Network_Request => CuBit.Network_Authority.Manifest_Request,
      Render_Request => CuBit.Render_Authority.Manifest_Request,
      Firmware_Snapshot_Request => CuBit.Firmware_Snapshot_Authority.Manifest_Request,
      ACPI_Hardware_Request => CuBit.ACPI_Hardware_Authority.Manifest_Request,
      Publication_Request => CuBit.Publication_Grants.Manifest_Request,
      Offerable_Self_Request => CuBit.Self_Offers.Manifest_Request,
      Device_Memory_Request => Sections.Resource_Kind'Enum_Rep (Sections.Device_Memory),
      IO_Port_Request => Sections.Resource_Kind'Enum_Rep (Sections.IO_Ports),
      Interrupt_Request => Sections.Resource_Kind'Enum_Rep (Sections.Interrupt),
      DMA_Request => Sections.Resource_Kind'Enum_Rep (Sections.DMA),
      Scheduling_Request => Sections.Resource_Kind'Enum_Rep (Sections.Scheduling),
      Platform_Power_Request => CuBit.Platform_Power_Authority.Manifest_Request,
      Trace_Request => CuBit.Trace_Authority.Manifest_Request,
      Test_Console_Request => CuBit.Test_Console_Authority.Manifest_Request,
      VM_Create_Request => CuBit.VM_Create_Authority.Manifest_Request,
      Interface_Request => CuBit.Interface_Declarations.Manifest_Request);
   subtype Resource_Request is Request_Kind
     range Device_Memory_Request .. Scheduling_Request;
   subtype Device_Request is Request_Kind
     range Device_Memory_Request .. DMA_Request;

   --  Which devices a driver may be bound to (its `drives`, written to
   --  .cubit.devices; docs/device-matching.md), and what its resource
   --  indexes refer to, derived from them. devmgr's discovery supplies the
   --  actual device; a manifest never names an address or a vector. The wire
   --  codes and limits are CCL.Resource_Sections' and CCL.Device_Sections'.
   package Devices renames CCL.Device_Sections;
   subtype Basis_Kind is Sections.Basis_Kind;
   use all type Sections.Basis_Kind;
   subtype Platform_Device is Sections.Platform_Device;
   subtype Interrupt_Mode is Sections.Interrupt_Mode;
   PAGE_BYTES : constant := Sections.PAGE_BYTES;
   PCI_BAR_COUNT : constant := Sections.PCI_BAR_COUNT;
   MAX_PLATFORM_RESOURCES : constant := Sections.MAX_PLATFORM_RESOURCES;
   MAX_DEVICE_MEMORY_BYTES : constant := Sections.MAX_DEVICE_MEMORY_BYTES;
   MAX_DMA_BYTES : constant := Sections.MAX_DMA_BYTES;
   IO_PORT_SPACE : constant := Sections.IO_PORT_SPACE;
   MAX_INTERRUPT_VECTORS : constant := Sections.MAX_INTERRUPT_VECTORS;
   PCI_ID_LAST : constant := Sections.PCI_ID_LAST;
   PCI_CODE_LAST : constant := Sections.PCI_CODE_LAST;

   type Request is record
      Kind : Request_Kind := Service_Request;
      Service : Unsigned_32 := 0;
      Network : CuBit.Network_Authority.Scope;
      Rights : Rights_Kind := Read_Only;
      Name : Binding_Name;
      --  Resource requests: BAR or platform resource index (or interrupt
      --  mode), size/count/budget, and the scheduling period.
      Index : Unsigned_32 := 0;
      Amount : Unsigned_64 := 0;
      Extra : Unsigned_64 := 0;
      --  Whether the launch fails without it (the manifest's `optional`).
      Requirement : CuBit.Startup_Tables.Need := CuBit.Startup_Tables.Required;
      --  The catalog service's typed client (its startup function's type).
      Client : Service_Client := Plain;
      --  Effective role sensitivity tier (max of catalog and manifest tier).
      Tier   : Role_Tier := Standard_Role;
      --  Interface contract name for Interface_Request entries (COMP-001.1).
      Interface_Contract : Binding_Name;
   end record;
   type Request_Array is array (Positive range 1 .. MAX_REQUESTS) of Request;
   subtype Metadata_Text is Binding_Name;

   type Service_Binding is record
      Kind : Request_Kind := Service_Request;
      Name : Metadata_Text;
      ID : Unsigned_32 := 0;
      Rights : Rights_Kind := Read_Only;
      Client : Service_Client := Plain;
      Tier   : Role_Tier := Standard_Role;
   end record;
   --  A service catalog names each kernel registry role (0 .. MAXIMUM_ROLE,
   --  System_Publications.Maximum_Role) at most once as a service and once
   --  as a notification: its bound is the registry's, not one manifest's.
   MAXIMUM_ROLE : constant := 127;
   MAX_CATALOG_ENTRIES : constant := 2 * (MAXIMUM_ROLE + 1);
   subtype Catalog_Count is Natural range 0 .. MAX_CATALOG_ENTRIES;
   type Service_Array is array (Positive range 1 .. MAX_CATALOG_ENTRIES) of Service_Binding;
   MAX_SCOPES : constant := 64;
   type Access_Right is (Read_File, Write_File, Execute_File, Create_File);
   for Access_Right use (Read_File => 1, Write_File => 2, Execute_File => 4, Create_File => 8);
   type Access_Rights is array (Access_Right) of Boolean;
   --  Tls_Domain entries carry a CuBit.TLS_Scopes pattern ("host:port")
   --  with the Read_File bit meaning "connect"; see Add_TLS_Scope.
   --  Metrics_Domain entries name the series a reader may read from
   --  metrics.svc (MET-002): a series-name prefix (CuBit.Metric_Outlet's
   --  charset), or every series (empty path, spelled out as all /
   --  Scope_Place.Everything); Read_File is the only right.
   type Access_Domain is
     (Filesystem_Domain, Config_Domain, Tls_Domain, Metrics_Domain, Secrets_Domain);
   for Access_Domain use
     (Filesystem_Domain => 0, Config_Domain => 1, Tls_Domain => 2, Metrics_Domain => 3,
      Secrets_Domain => 4);
   type Zone_Isolation_Kind is (No_Isolation, Shielded_Web, Shielded_Offline);
   for Zone_Isolation_Kind use (No_Isolation => 0, Shielded_Web => 1, Shielded_Offline => 2);
   type Scope is record
      Domain     : Access_Domain := Filesystem_Domain;
      Path       : Metadata_Text;
      Rights     : Access_Rights := [others => False];
      Proto_Mask : Unsigned_8 := 0;
   end record;
   type Scope_Array is array (Positive range 1 .. MAX_SCOPES) of Scope;

   subtype Request_Count is Natural range 0 .. MAX_REQUESTS;
   subtype Scope_Count_Type is Natural range 0 .. MAX_SCOPES;

   --  A server's limits on one contract's channels (Channel_Servers): opens
   --  past an At_Most Per_Client from one client, or past an At_Most Total,
   --  are refused; Server_Limit is the server's own live capacity, spelled
   --  out (CuBit.Channel_Limits).
   MAX_CHANNEL_OFFERS : constant := 8;
   MAX_CHANNEL_TOTAL : constant := CuBit.Channel_Limits.Maximum_Total;
   subtype Channel_Limit is CuBit.Channel_Limits.Channel_Limit;
   subtype Channel_Class is CuBit.Channel_Limits.Channel_Class;
   type Channel_Offer is record
      Contract : Metadata_Text;
      Per_Client : Channel_Limit := (Kind => CuBit.Channel_Limits.At_Most, Count => 1);
      Total : Channel_Limit := (Kind => CuBit.Channel_Limits.At_Most, Count => 1);
      Class : Channel_Class := CuBit.Channel_Limits.Normal;
   end record;
   subtype Channel_Offer_Count is Natural range 0 .. MAX_CHANNEL_OFFERS;
   type Channel_Offer_Array is array (Positive range 1 .. MAX_CHANNEL_OFFERS) of Channel_Offer;

   --  One executable's requests, in declaration order: capability slots are
   --  assigned in this order across kinds.
   type Declaration is record
      Identity, Version : Metadata_Text;
      --  The app's name for people (UI-061): what Desktop's task button
      --  shows. Empty when the manifest declares none. It is written into
      --  the identity section beside the identity, so it is signed with the
      --  executable and no process can change it at run time.
      App_Name : Metadata_Text;
      Requests : Request_Array := [others => (others => <>)];
      Count : Request_Count := 0;
      Scopes : Scope_Array := [others => (others => <>)];
      Scope_Count : Scope_Count_Type := 0;
      Isolation : Zone_Isolation_Kind := No_Isolation;
      --  An explicit statement that the executable requests no capabilities:
      --  an empty .cubit.caps section rather than none.
      Explicit_No_Requests : Boolean := False;
      Drives : Devices.Match_Table;
      Basis : Sections.Basis_Info;
      --  The program's description: typed parameters and how they render
      --  into argv, its ports and its descriptor map; no section when it
      --  declares none of these.
      Description : CuBit.Program_Descriptions.Signature;
      --  The process's handle limit, strict W^X owned-execute opt-in, and the channels it serves.
      Handles : CuBit.Startup_Tables.Handle_Limit;
      Owned_Execute : Boolean := False;
      Channels : Channel_Offer_Array := [others => (others => <>)];
      Channel_Count : Channel_Offer_Count := 0;
      --  Exported interface offers and interface needs (COMP-001.1).
      Interfaces : CuBit.Interface_Declarations.Table;
   end record;

   --  The build's service catalog: names, service roles and offered rights.
   type Catalog_Model is record
      Services : Service_Array := [others => (others => <>)];
      Service_Count : Catalog_Count := 0;
   end record;

   --  Rules every frontend applies, so they accept exactly the same values.
   --  Identity and version: 1 .. 64 of [A-Za-z0-9._-].
   function Valid_Metadata_Text (Item : String) return Boolean is
     (Item'Length in 1 .. Binding_Name_Length'Last and then
      (for all C of Item => C in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '.' | '-' | '_'));
   --  An app name (UI-061): 1 .. MAX_APP_NAME printable ASCII characters,
   --  neither starting nor ending with a space and with no two spaces in a
   --  row, so two names that look alike are alike.
   MAX_APP_NAME : constant := 32;
   function Valid_App_Name (Item : String) return Boolean is
     (Item'Length in 1 .. MAX_APP_NAME and then Item'Length <= Binding_Name_Length'Last
      and then (for all C of Item => C in ' ' .. '~')
      and then Item (Item'First) /= ' ' and then Item (Item'Last) /= ' '
      and then (for all I in Item'First .. Item'Last - 1 =>
                  not (Item (I) = ' ' and then Item (I + 1) = ' ')));
   --  Lowercase kebab names map injectively to the generated Startup
   --  package's function names: a leading letter, no trailing or doubled
   --  hyphens.
   function Valid_Binding_Name (Item : String) return Boolean;
   --  Add a `drives` entry: Accepted False (with Diagnostic) for an invalid
   --  entry, a duplicate, a 17th entry, or one whose resource basis
   --  conflicts with an earlier entry's (PCI and Platform, or two Platform
   --  devices). PCI entries give the PCI basis, a Platform entry the
   --  platform basis; ACPI entries the ACPI basis unless a PCI or Platform
   --  entry gives one; USB entries none.
   procedure Add_Drive
     (Decl : in out Declaration; Item : Devices.Device_Match;
      Accepted : out Boolean; Diagnostic : out Diagnostic_Code);
   --  An authority scope's exact bytes: 1 .. 64 printable ASCII, no
   --  wildcards or backslash, no "." or ".." components, no "//".
   function Valid_Scope_Path (Path : String) return Boolean;
   --  A metrics scope's series-name prefix.
   function Valid_Metric_Prefix (Path : String) return Boolean is
     (Path'Length in 1 .. Binding_Name_Length'Last
      and then (for all C of Path => C in 'a' .. 'z' | '0' .. '9' | '.' | '_' | '-'));
end CCL.Manifests.Model;
