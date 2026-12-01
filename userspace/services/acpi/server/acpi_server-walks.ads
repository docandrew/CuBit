-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Reading acpi.svc's namespace for the service's walks (startup, routes,
-- the device table): whether a node is live, its children, its parent,
-- and the next node depth first. Read only; every walk is bounded.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Executions;

package ACPI_Server.Walks
    with SPARK_Mode
is

    package Names renames Machine.Names;

    function Live (Node : Core.Node_Index) return Boolean is
        (Node /= Core.No_Node and then Names.Is_Live (Executions.Data.Space, Node))
        with Global => (Input => Executions.Data);

    --  A Device, Processor or Thermal zone: what _STA, _INI and the device
    --  table are about.
    function Is_Device (Node : Core.Node_Index) return Boolean is
        (Live (Node)
         and then Machine.Kind_Of (Executions.Data, Node)
                  in AML.Device_Kind | AML.Processor_Kind | AML.Thermal_Zone_Kind)
        with Global => (Input => Executions.Data);

    --  Node's child named Name (No_Node: none, or Node is not live).
    function Child (Node : Core.Node_Index; Name : AML.Name_Segment) return Core.Node_Index is
        (if Live (Node) then Names.Child (Executions.Data.Space, Node, Name) else Core.No_Node)
        with Global => (Input => Executions.Data);

    function Parent (Node : Core.Node_Index) return Core.Node_Index is
        (if Live (Node) then Names.Parent_Of (Executions.Data.Space, Node) else Core.No_Node)
        with Global => (Input => Executions.Data);

    --  The node after Node depth first: its first child (when Descend),
    --  else the next sibling of it or of its nearest ancestor that has one,
    --  without leaving Within's subtree (the root's: the whole namespace);
    --  No_Node at the end.
    function Following
        (Node    : Core.Node_Id;
         Descend : Boolean;
         Within  : Core.Node_Index := Names.Root) return Core.Node_Index
        with Global => (Input => Executions.Data);

end ACPI_Server.Walks;
