------------------------------------------------------------------------------
--  CuBit Dynamic CCL-over-IPC Host Bindings
--
--  Discovers self-describing CuBit service endpoints at startup via Op 0
--  (DESCRIBE) over CuBit.Memory_Loans, publishes their FQN interfaces and
--  Inlet/Outlet Port_Contracts into CCL.Catalog, binds their operations into
--  CCL.Binding_Blocks.IPC_Dynamic, and dispatches all calls through ONE
--  generic CCL.IPC.Client path.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Protocols.Stream_Connections;
with CCL.Catalog;
with CCL.Host_Values;
with CCL.IPC;
with CCL.IPC.Client;
with CCL.Objects;

package CCL_IPC_Bindings is
   PUBLISHED_INTERFACES : constant := CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS;
   PUBLISHED_SCHEMAS    : constant := 32;
   PUBLISHED_TYPES      : constant := 64;

   MAX_TOPOLOGY_PORTS : constant := CCL.IPC.MAX_PORTS_PER_ENDPOINT;
   MAX_TOPOLOGY_EDGES : constant := 32;

   type Port_Snapshot is record
      Defined        : Boolean := False;
      Port_Num       : CCL.IPC.Port_Index := 1;
      Direction      : CCL.IPC.Port_Direction := CuBit.Protocols.Stream_Connections.Inlet;
      Name           : String (1 .. 32) := [others => ' '];
      Name_Len       : Natural range 0 .. 32 := 0;
      Type_Name      : String (1 .. 48) := [others => ' '];
      Type_Len       : Natural range 0 .. 48 := 0;
      Element_Schema : CCL.Objects.Schema_Key := CCL.Objects.No_Schema;
      Mode           : CCL.IPC.Ring_Mode := CCL.IPC.Lossless;
      Pages          : CCL.IPC.Ring_Page_Count := 1;
      Producers      : CCL.IPC.Producers_Mode := CCL.IPC.Single_Producer;
      Consumers      : CCL.IPC.Consumers_Mode := CCL.IPC.Single_Consumer;
   end record;
   type Port_Snapshot_Array is array (1 .. MAX_TOPOLOGY_PORTS) of Port_Snapshot;

   type Endpoint_Snapshot is record
      Active      : Boolean := False;
      Slot        : CCL.IPC.Client.Endpoint_Slot := 0;
      Pid         : Interfaces.Integer_64 := 0;
      Name        : String (1 .. 64) := [others => ' '];
      Name_Len    : Natural range 0 .. 64 := 0;
      Program     : String (1 .. 48) := [others => ' '];
      Program_Len : Natural range 0 .. 48 := 0;
      Op_Count    : Natural := 0;
      Port_Count  : Natural range 0 .. MAX_TOPOLOGY_PORTS := 0;
      Ports       : Port_Snapshot_Array;
   end record;
   type Endpoint_Snapshot_Array is
     array (1 .. CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS) of Endpoint_Snapshot;

   type Stream_Edge is record
      Active         : Boolean := False;
      From_Slot      : CCL.IPC.Client.Endpoint_Slot := 0;
      From_Port      : CCL.IPC.Port_Index := 1;
      From_Name      : String (1 .. 64) := [others => ' '];
      From_Name_Len  : Natural range 0 .. 64 := 0;
      From_Port_Name : String (1 .. 32) := [others => ' '];
      From_Port_Len  : Natural range 0 .. 32 := 0;
      To_Slot        : CCL.IPC.Client.Endpoint_Slot := 0;
      To_Port        : CCL.IPC.Port_Index := 1;
      To_Name        : String (1 .. 64) := [others => ' '];
      To_Name_Len    : Natural range 0 .. 64 := 0;
      To_Port_Name   : String (1 .. 32) := [others => ' '];
      To_Port_Len    : Natural range 0 .. 32 := 0;
      Generation     : Interfaces.Unsigned_64 := 0;
      Type_Name      : String (1 .. 48) := [others => ' '];
      Type_Len       : Natural range 0 .. 48 := 0;
      Mode           : CCL.IPC.Ring_Mode := CCL.IPC.Lossless;
      Pages          : CCL.IPC.Ring_Page_Count := 1;
   end record;
   type Stream_Edge_Array is array (1 .. MAX_TOPOLOGY_EDGES) of Stream_Edge;

   type Stream_Topology is record
      Endpoint_Count : Natural range 0 .. CCL.IPC.Client.MAX_ATTACHED_ENDPOINTS := 0;
      Endpoints      : Endpoint_Snapshot_Array;
      Edge_Count     : Natural range 0 .. MAX_TOPOLOGY_EDGES := 0;
      Edges          : Stream_Edge_Array;
      Version        : Interfaces.Unsigned_64 := 0;
   end record;

   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean);

   function Handles (Binding : Interfaces.Unsigned_32) return Boolean;

   procedure Invoke
     (Binding  : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result);

   procedure Find_Port
     (Endpoint_FQN : String;
      Port_Name    : String;
      Direction    : CCL.IPC.Port_Direction;
      Port         : out CCL.IPC.Port_Contract;
      Found        : out Boolean);

   procedure Snapshot_Topology (Top : out Stream_Topology);

   function Ports_Compatible
     (From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index) return Boolean;

   procedure Splice_Ports
     (From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index;
      OK        : out Boolean;
      Message   : out String;
      Msg_Len   : out Natural);

   procedure Unsplice_Edge
     (Edge_Index : Positive;
      OK         : out Boolean;
      Message    : out String;
      Msg_Len    : out Natural);

   function Attached_Count return Natural;
   function Refresh_Requested return Boolean;
   function Topology_Version return Interfaces.Unsigned_64;
end CCL_IPC_Bindings;
