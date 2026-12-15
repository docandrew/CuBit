------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Pure-CCL Endpoint Descriptors
--
--  A service's advertisement is ~10 lines of plain CCL evaluated against
--  ENDPOINT_SCHEMA_SOURCE (zero hand-written Ada glue):
--
--    (type Severity (enum Debug Info Warn Error Critical))
--    (type LogItem (record (seq Integer) (source String) (severity Severity)
--                          (message String)))
--    (Endpoint
--      name => "com.cubit-os.logstore.observer"
--      tier => Role_Tier.Standard
--      ops => [
--        (Op "recent" (Value_Spec.Text 64) (Value_Spec.Object "List<LogItem>"))
--        (Op "minimum" Value_Spec.Unit (Value_Spec.Object "Severity"))]
--      outlets => [
--        (Port "events" "LogItem" Ring.Broadcast 4)])
--
--  Servers never parse descriptors at runtime (they return static pre-baked
--  CCL strings on DESCRIBE). Clients parse untrusted descriptor text locally
--  and compute all FIPS 140-3 SHA-256 digests and Schema_Keys locally via
--  SPARKTLSCrypto.Hashing.SHA256 -- never trusting any wire schema key.
------------------------------------------------------------------------------
pragma Ada_2022;
with CCL.Catalog;
with CCL.Host_Values;
with CCL.Objects;
with CCL.Types;
with CCL.IPC.Wire;

package CCL.IPC.Descriptors is

   ENDPOINT_SCHEMA_SOURCE : constant String :=
     "(type Role_Tier (enum Standard Admin_Control TCB_Hardware)) " &
     "(type Authority_Kind (enum Observe Control Secret_Use Network)) " &
     "(type Ring (enum Lossless Broadcast Realtime)) " &
     "(type Signal (enum Stream Level Edge)) " &
     "(type Producers (enum Single_Producer Multiple_Producers)) " &
     "(type Consumers (enum Single_Consumer Multiple_Consumers)) " &
     "(type Value_Spec (variant (Unit) (Int) (Bool) (Text Integer) (Object String))) " &
     "(type Op (record (name String) (arg Value_Spec) (result Value_Spec) " &
     "  (authority Authority_Kind Authority_Kind.Observe))) " &
     "(type Inlet (record (name String) (element String) " &
     "  (mode Ring Ring.Lossless) (pages Integer 4) " &
     "  (producers Producers Producers.Single_Producer) " &
     "  (signal Signal Signal.Stream))) " &
     "(type Outlet (record (name String) (element String) " &
     "  (mode Ring Ring.Broadcast) (pages Integer 4) " &
     "  (consumers Consumers Consumers.Multiple_Consumers) " &
     "  (signal Signal Signal.Stream))) " &
     "(type Endpoint (record (name String) (major Integer 1) (minor Integer 0) " &
     "  (tier Role_Tier Role_Tier.Standard) " &
     "  (ops (List Op) []) (inlets (List Inlet) []) (outlets (List Outlet) [])))";

   type Operation_Spec is record
      Defined           : Boolean := False;
      Name              : CCL.Types.Name;
      Ordinal           : Op_Ordinal := 1;
      Parameters        : CCL.Catalog.Parameter_Count := 0;
      Arg_Kind          : Wire.Payload_Kind := Wire.None_Payload;
      Arg_Text_Limit    : CCL.Host_Values.Text_Length := 0;
      Arg_Binding       : CCL.Objects.Binding;
      Result_Kind       : Wire.Payload_Kind := Wire.Integer_Payload;
      Result_Text_Limit : CCL.Host_Values.Text_Length := 0;
      Result_Binding    : CCL.Objects.Binding;
      Import            : CCL.Host_Values.Import_Declaration := (others => <>);
   end record;

   type Operation_Array is array (Op_Ordinal) of Operation_Spec;

   type Parsed_Endpoint is record
      Valid      : Boolean := False;
      Name       : Endpoint_Name;
      Major      : Unsigned_16 := 1;
      Minor      : Unsigned_16 := 0;
      Tier       : Role_Tier := Standard;
      Digest     : CCL.Catalog.Descriptor_Digest := CCL.Catalog.EMPTY_DIGEST;
      Op_Total   : Op_Count := 0;
      Operations : Operation_Array := [others => <>];
      Port_Total : Port_Count := 0;
      Ports      : Port_Array := [others => <>];
   end record;

   type Parse_Status is
     (Descriptor_Valid,
      Descriptor_Malformed,
      Descriptor_Type_Error,
      Descriptor_Catalog_Error,
      Descriptor_Too_Many_Ops,
      Descriptor_Too_Many_Ports);

   --  Deterministic FIPS 140-3 SHA-256 Schema_Key computed from the canonical
   --  nominal/structural closure of Root in Types (independent of local
   --  Type_Reference numbering or unrelated sibling types in the registry).
   function Canonical_Schema_Key
     (Types : CCL.Types.Registry;
      Root  : CCL.Types.Type_Reference) return CCL.Objects.Schema_Key;

   --  FIPS 140-3 SHA-256 Descriptor_Digest for an Endpoint descriptor source.
   function Canonical_Descriptor_Digest
     (Descriptor_Text : String) return CCL.Catalog.Descriptor_Digest;

   --  Resolve a type name (including "List<Elem>") in Types, specializing
   --  List<Elem> if needed. Returns Invalid_Type if unknown or unsupported.
   procedure Resolve_Type_Spec
     (Types : in out CCL.Types.Registry;
      Spec  : String;
      Ref   : out CCL.Types.Type_Reference);

   --  If Port_Index is the primary (first) Inlet of an endpoint that exposes
   --  exactly one Outlet with the identical Element_Schema (e.g. a pass-through
   --  filter, FX, or oscilloscope), returns that Outlet's index; else 0.
   function Pass_Through_Outlet
     (Endpoint   : Parsed_Endpoint;
      Port_Idx   : Port_Index) return Natural;

   --  Parse an untrusted pure-CCL Endpoint descriptor, compute all FIPS
   --  SHA-256 digests and Schema_Keys locally, publish its types/schemas,
   --  RPC operations, and typed Stream<T> Inlet/Outlet port operations into
   --  Catalog, and return the parsed endpoint metadata.
   --  On failure, Catalog is left unchanged.
   procedure Parse_And_Publish
     (Descriptor_Text : String;
      Catalog         : in out CCL.Catalog.Interface_Catalog;
      Endpoint        : out Parsed_Endpoint;
      Status          : out Parse_Status;
      Override_Name   : String := "");

end CCL.IPC.Descriptors;
