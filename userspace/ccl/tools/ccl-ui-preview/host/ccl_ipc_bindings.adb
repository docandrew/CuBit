pragma Ada_2022;
with CuBit.Failures;

--  Linux-hosted UI preview stub: no live CuBit IPC endpoints exist on Linux.
package body CCL_IPC_Bindings is
   procedure Install
     (Catalog : in out CCL.Catalog.Interface_Catalog;
      Grants  : in out CCL.Catalog.Granted_Bindings;
      Success : out Boolean)
   is
      pragma Unreferenced (Catalog, Grants);
   begin
      Success := True;
   end Install;

   function Handles (Binding : Interfaces.Unsigned_32) return Boolean is
      pragma Unreferenced (Binding);
   begin
      return False;
   end Handles;

   procedure Invoke
     (Binding  : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value;
      Reply    : out CCL.Host_Values.Call_Result)
   is
      pragma Unreferenced (Binding, Argument);
   begin
      Reply :=
        (Value   => CCL.Host_Values.Integer_Constant (0),
         Success => False,
         Why     => CuBit.Failures.Failed (CuBit.Failures.Unavailable, "no live CuBit IPC endpoints on host preview"));
   end Invoke;

   procedure Find_Port
     (Endpoint_FQN : String;
      Port_Name    : String;
      Direction    : CCL.IPC.Port_Direction;
      Port         : out CCL.IPC.Port_Contract;
      Found        : out Boolean)
   is
      pragma Unreferenced (Endpoint_FQN, Port_Name, Direction);
   begin
      Port := (others => <>);
      Found := False;
   end Find_Port;

   procedure Snapshot_Topology (Top : out Stream_Topology) is
   begin
      Top := (others => <>);
   end Snapshot_Topology;

   function Ports_Compatible
     (From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index) return Boolean
   is
      pragma Unreferenced (From_Slot, From_Port, To_Slot, To_Port);
   begin
      return False;
   end Ports_Compatible;

   procedure Splice_Ports
     (From_Slot : CCL.IPC.Client.Endpoint_Slot;
      From_Port : CCL.IPC.Port_Index;
      To_Slot   : CCL.IPC.Client.Endpoint_Slot;
      To_Port   : CCL.IPC.Port_Index;
      OK        : out Boolean;
      Message   : out String;
      Msg_Len   : out Natural)
   is
      pragma Unreferenced (From_Slot, From_Port, To_Slot, To_Port);
   begin
      OK := False;
      Message := [others => ' '];
      Msg_Len := 0;
   end Splice_Ports;

   procedure Unsplice_Edge
     (Edge_Index : Positive;
      OK         : out Boolean;
      Message    : out String;
      Msg_Len    : out Natural)
   is
      pragma Unreferenced (Edge_Index);
   begin
      OK := False;
      Message := [others => ' '];
      Msg_Len := 0;
   end Unsplice_Edge;

   function Attached_Count return Natural is (0);
   function Refresh_Requested return Boolean is (False);
   function Topology_Version return Interfaces.Unsigned_64 is (0);
end CCL_IPC_Bindings;
