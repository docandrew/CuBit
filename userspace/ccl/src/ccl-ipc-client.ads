------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Generic Host Client & Endpoint Directory
--
--  Eliminates per-service hardcoded ccl-interfaces-*.adb / ccl_*_bindings.adb
--  glue:
--    * Calls DESCRIBE (Op 0) on any endpoint handle, parses the pure-CCL
--      descriptor locally via CCL.IPC.Descriptors (local FIPS SHA-256 digest
--      and Schema_Key computation -- never trusting wire keys).
--    * Publishes discovered FQN interfaces into CCL.Catalog and binds their
--      RPC operations into CCL.Catalog.Granted_Bindings under the dedicated
--      CCL.Binding_Blocks.IPC_Dynamic block.
--    * Records discovered Inlet/Outlet Port_Contracts for CCL.IPC.Patchbay.
--    * Dispatches ALL dynamic endpoint calls through ONE generic
--      CCL.Host_Values path with strict reply Schema_Key + Validate checks.
--    * Supports hot-swapping an endpoint's backend (e.g. swapping logstore
--      for a DB-backed implementation) while verifying contract compatibility.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Host_Values;
with CCL.IPC.Descriptors;
with CCL.IPC.Patchbay;
with CCL.IPC.Wire;

package CCL.IPC.Client is

   MAX_ATTACHED_ENDPOINTS : constant := 16;
   BINDINGS_PER_ENDPOINT  : constant := MAX_OPS_PER_ENDPOINT + MAX_PORTS_PER_ENDPOINT;

   subtype Endpoint_Count is Natural range 0 .. MAX_ATTACHED_ENDPOINTS;
   subtype Endpoint_Slot  is Natural range 0 .. MAX_ATTACHED_ENDPOINTS - 1;

   FIRST_BINDING : constant Unsigned_32 :=
     CCL.Binding_Blocks.Base (CCL.Binding_Blocks.IPC_Dynamic);

   function Binding_Of (Slot : Endpoint_Slot; Ordinal : Op_Ordinal) return Unsigned_32 is
     (FIRST_BINDING + Unsigned_32 (Slot) * BINDINGS_PER_ENDPOINT + Unsigned_32 (Ordinal - 1));

   function Port_Binding_Of (Slot : Endpoint_Slot; Port : Port_Index) return Unsigned_32 is
     (FIRST_BINDING + Unsigned_32 (Slot) * BINDINGS_PER_ENDPOINT +
      Unsigned_32 (MAX_OPS_PER_ENDPOINT) + Unsigned_32 (Port - 1));

   function Handles (Binding : Unsigned_32) return Boolean is
     (Binding in FIRST_BINDING ..
        FIRST_BINDING + MAX_ATTACHED_ENDPOINTS * BINDINGS_PER_ENDPOINT - 1);

   function Slot_Of (Binding : Unsigned_32) return Endpoint_Slot is
     (Endpoint_Slot ((Binding - FIRST_BINDING) / BINDINGS_PER_ENDPOINT))
   with Pre => Handles (Binding);

   function Is_Port_Binding (Binding : Unsigned_32) return Boolean is
     (Handles (Binding) and then
      Natural ((Binding - FIRST_BINDING) mod BINDINGS_PER_ENDPOINT) >= MAX_OPS_PER_ENDPOINT);

   function Ordinal_Of (Binding : Unsigned_32) return Op_Ordinal is
     (Op_Ordinal (((Binding - FIRST_BINDING) mod BINDINGS_PER_ENDPOINT) + 1))
   with Pre => Handles (Binding) and then not Is_Port_Binding (Binding);

   function Port_Index_Of (Binding : Unsigned_32) return Port_Index is
     (Port_Index (((Binding - FIRST_BINDING) mod BINDINGS_PER_ENDPOINT) -
                    MAX_OPS_PER_ENDPOINT + 1))
   with Pre => Is_Port_Binding (Binding);

   --  Host-local typed Stream<T> handle encoding for live CCL.IPC Outlets.
   STREAM_HANDLE_BASE : constant Integer_64 := 16#4950_4300#;

   function Stream_Handle_Of
     (Slot : Endpoint_Slot;
      Port : Port_Index) return Integer_64 is
     (STREAM_HANDLE_BASE + Integer_64 (Slot) * 16 + Integer_64 (Port));

   procedure Decode_Stream_Handle
     (Handle : Integer_64;
      Slot   : out Endpoint_Slot;
      Port   : out Port_Index;
      Valid  : out Boolean);

   type Attach_Status is
     (Attached,
      Describe_Denied,
      Describe_Failed,
      Invalid_Descriptor,
      Registry_Full,
      Grant_Failed,
      Swap_Incompatible);

   type Attached_Endpoint is record
      Active     : Boolean := False;
      Endpoint   : Descriptors.Parsed_Endpoint;
      Generation : Unsigned_32 := 0;
   end record;

   type Endpoint_Table is array (Endpoint_Slot) of Attached_Endpoint;

   type Registry is record
      Count : Endpoint_Count := 0;
      Slots : Endpoint_Table := [others => <>];
   end record;

   procedure Initialize (R : out Registry);

   --  Attach an endpoint from its Op 0 (DESCRIBE) reply, publishing its FQN
   --  interface into Catalog and binding its operations into Grants.
   procedure Attach_From_Describe
     (R              : in out Registry;
      Describe_Reply : Wire.Reply_Envelope;
      Catalog        : in out CCL.Catalog.Interface_Catalog;
      Grants         : in out CCL.Catalog.Granted_Bindings;
      Slot           : out Endpoint_Slot;
      Status         : out Attach_Status;
      Override_Name  : String := "");

   procedure Detach
     (R    : in out Registry;
      Slot : Endpoint_Slot);

   --  Hot-swap an already-attached endpoint slot to a replacement backend
   --  (e.g. replacing in-memory logstore with a DB-backed implementation)
   --  without changing any binding numbers, catalog entries, or client CCL.
   --  Verifies the replacement's DESCRIBE matches the exact FQN and every
   --  previously bound operation's name, payload kinds, and FIPS Schema_Keys.
   procedure Verify_Backend_Swap
     (R                  : in out Registry;
      Slot               : Endpoint_Slot;
      Replacement_Reply  : Wire.Reply_Envelope;
      Status             : out Attach_Status);

   --  Look up a discovered Inlet or Outlet port on any attached endpoint.
   procedure Find_Port
     (R             : Registry;
      Endpoint_FQN  : String;
      Port_Name     : String;
      Direction     : Port_Direction;
      Port          : out Port_Contract;
      Found         : out Boolean);

   --  Generic CCL.Host_Values call dispatcher for all dynamic IPC endpoints
   --  (both control-plane RPC Operations and typed Stream<T> Outlet/Inlet splices).
   generic
      type Transport_Context is limited private;
      with procedure Invoke_Transport
        (Context : in out Transport_Context;
         Slot    : Endpoint_Slot;
         Request : Wire.Request_Envelope;
         Reply   : out Wire.Reply_Envelope);
      with procedure Splice_Transport
        (Context   : in out Transport_Context;
         From_Slot : Endpoint_Slot;
         From_Port : Port_Index;
         To_Slot   : Endpoint_Slot;
         To_Port   : Port_Index;
         Plan      : Patchbay.Ring_Wiring_Plan;
         OK        : out Boolean;
         Detail    : out CCL.Host_Values.Text);
   procedure Dispatch_Call
     (R        : Registry;
      Context  : in out Transport_Context;
      Binding  : Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result);

end CCL.IPC.Client;
