------------------------------------------------------------------------------
--  CuBit CCL-over-IPC Core Types
--
--  Two primitives for composable, type-safe, zero-copy CuBit services:
--    1. Operations    -- one-shot typed control-plane RPCs (arg -> result)
--    2. Inlets/Outlets -- typed Stream<T> data-plane ports spliced directly
--                         into shared-memory rings (Lossless, Broadcast,
--                         Realtime) once schemas, delivery policies, and
--                         Trust Domain approvals match.
--
--  Pure SPARK data definitions; grants no capabilities or authority.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CCL.Catalog;
with CCL.Objects;
with CCL.Types;
with CuBit.Protocols;
with CuBit.Protocols.Stream_Policies;
with CuBit.Protocols.Stream_Connections;

package CCL.IPC with
   SPARK_Mode => On
is
   use type CCL.Objects.Schema_Key;

   --  Role sensitivity tier (matches executable-manifest.ccl Role_Tier):
   --    Standard      : ordinary user-session service role
   --    Admin_Control : delegatable administrative control role
   --    TCB_Hardware  : irreducible TCB / hardware role (System_Domain only)
   type Role_Tier is (Standard, Admin_Control, TCB_Hardware);

   MAX_ROLES : constant := 8;
   subtype Role_Count is Natural range 0 .. MAX_ROLES;
   subtype Role_Index is Natural range 0 .. MAX_ROLES - 1;

   subtype Role_Bitmask is Unsigned_32;
   All_Roles_Mask : constant Role_Bitmask := 16#0000_00FF#;

   function Role_Bit (Role : Role_Index) return Role_Bitmask is
     (Shift_Left (1, Role));

   --  Per-Trust-Domain ceiling stored in CuBit.Broker_Domains:
   --  gates BOTH the highest Role_Tier and the specific role bitmask a
   --  non-System Trust Domain may discover (DESCRIBE) or invoke (INVOKE).
   type Role_Ceiling is record
      Max_Tier  : Role_Tier    := Standard;
      Role_Mask : Role_Bitmask := 0;
   end record;

   Empty_Role_Ceiling : constant Role_Ceiling :=
     (Max_Tier => Standard, Role_Mask => 0);

   function Ceiling_Allows
     (Limit : Role_Ceiling; Tier : Role_Tier; Role : Role_Index) return Boolean
   is
     (Tier /= TCB_Hardware
      and then Tier <= Limit.Max_Tier
      and then (Limit.Role_Mask and Role_Bit (Role)) /= 0);

   --  Human-meaningful data-plane ring modes mapping onto CuBit's proved
   --  shared-memory ring machinery and Stream_Policies:
   --    Lossless  -> CuBit.Inlet_Rings (back-pressured, Defer_Producer)
   --    Broadcast -> CuBit.Stream_Rings (non-blocking, Drop_Oldest_Pending)
   --    Realtime  -> CuBit.Audio_Ring / fixed-slot RT ring (Drop_Oldest_Pending)
   type Ring_Mode is (Lossless, Broadcast, Realtime);

   type Signal_Kind is (Stream, Level, Edge);
   type Producers_Mode is (Single_Producer, Multiple_Producers);
   type Consumers_Mode is (Single_Consumer, Multiple_Consumers);
   subtype Port_Direction is CuBit.Protocols.Stream_Connections.Connector_Direction;
   subtype Ring_Page_Count is Positive range 1 .. 128;

   MAX_PORTS_PER_ENDPOINT : constant := 8;
   subtype Port_Count is Natural range 0 .. MAX_PORTS_PER_ENDPOINT;
   subtype Port_Index is Positive range 1 .. MAX_PORTS_PER_ENDPOINT;

   MAX_OPS_PER_ENDPOINT : constant := CCL.Catalog.MAX_OPERATIONS;
   subtype Op_Count is Natural range 0 .. MAX_OPS_PER_ENDPOINT;
   subtype Op_Ordinal is Unsigned_16 range 1 .. MAX_OPS_PER_ENDPOINT;

   --  Maximum size of one pure-CCL Endpoint descriptor returned by DESCRIBE
   --  (fits inside a single 4 KiB Request_Channels payload page).
   MAX_DESCRIPTOR_BYTES : constant := 4_096;
   subtype Descriptor_Length is Natural range 0 .. MAX_DESCRIPTOR_BYTES;

   subtype Endpoint_Name_Length is Natural range 0 .. CCL.Catalog.MAX_NAME_LENGTH;
   type Endpoint_Name is record
      Length : Endpoint_Name_Length := 0;
      Data   : String (1 .. CCL.Catalog.MAX_NAME_LENGTH) := [others => ' '];
   end record;

   function Make_Endpoint_Name (Text : String) return Endpoint_Name
   with Pre => Text'Length <= CCL.Catalog.MAX_NAME_LENGTH;

   function Image (Item : Endpoint_Name) return String is
     (Item.Data (1 .. Item.Length));

   function Same_Endpoint (Left, Right : Endpoint_Name) return Boolean is
     (Left.Length = Right.Length
      and then (Left.Length = 0
                or else Left.Data (1 .. Left.Length) = Right.Data (1 .. Right.Length)));

   --  A single typed Stream<T> Inlet or Outlet advertised by an endpoint.
   type Port_Contract is record
      Defined           : Boolean := False;
      Name              : CCL.Types.Name;
      Direction         : Port_Direction := CuBit.Protocols.Stream_Connections.Inlet;
      Element_Type_Name : CCL.Types.Name;
      Element_Schema    : CCL.Objects.Schema_Key := CCL.Objects.No_Schema;
      Element_Wire_Size : Unsigned_32 := 16;
      Signal            : Signal_Kind := Stream;
      Mode              : Ring_Mode := Broadcast;
      Pages             : Ring_Page_Count := 4;
      Producers         : Producers_Mode := Single_Producer;
      Consumers         : Consumers_Mode := Multiple_Consumers;
   end record;

   type Port_Array is array (Port_Index) of Port_Contract;

   function Valid_Port (Port : Port_Contract) return Boolean is
     (Port.Defined
      and then Port.Name.Length > 0
      and then Port.Element_Type_Name.Length > 0
      and then Port.Element_Schema /= CCL.Objects.No_Schema
      and then Port.Element_Wire_Size > 0
      and then Port.Element_Wire_Size <= Unsigned_32 (Port.Pages) * 4_096);

   --  Project a CCL.IPC Port_Contract onto CuBit's proved Stream_Policies.Policy.
   --  Uses the first 64-bit word of the FIPS SHA-256 Element_Schema as the
   --  wire Schema_Id (never zero when Valid_Port holds; patchbay also checks
   --  full 256-bit Element_Schema equality).
   function Schema_Id_Of (Key : CCL.Objects.Schema_Key) return CuBit.Protocols.Schema_Id is
     (if Key (0) /= 0 then CuBit.Protocols.Schema_Id (Key (0))
      elsif Key (1) /= 0 then CuBit.Protocols.Schema_Id (Key (1))
      elsif Key (2) /= 0 then CuBit.Protocols.Schema_Id (Key (2))
      else CuBit.Protocols.Schema_Id (Key (3)));

   function Delivery_Of (Mode : Ring_Mode) return CuBit.Protocols.Stream_Policies.Delivery_Policy is
     (case Mode is
         when Lossless =>
           (Kind      => CuBit.Protocols.Stream_Policies.Lossless_Ordered,
            When_Full => CuBit.Protocols.Stream_Policies.Defer_Producer),
         when Broadcast | Realtime =>
           (Kind            => CuBit.Protocols.Stream_Policies.Ordered_With_Gaps,
            When_Lossy_Full => CuBit.Protocols.Stream_Policies.Drop_Oldest_Pending));

   function To_Stream_Policy
     (Port : Port_Contract) return CuBit.Protocols.Stream_Policies.Policy
   with Pre => Valid_Port (Port);

end CCL.IPC;
