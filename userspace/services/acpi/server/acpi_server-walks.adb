-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Reading acpi.svc's namespace for the service's walks.
-------------------------------------------------------------------------------
pragma Ada_2022;

package body ACPI_Server.Walks
    with SPARK_Mode
is

    function Following
        (Node    : Core.Node_Id;
         Descend : Boolean;
         Within  : Core.Node_Index := Names.Root) return Core.Node_Index
    is
        At_Node : Core.Node_Index := Node;
    begin
        if Descend and then Names.First_Child (Executions.Data.Space, Node) /= Core.No_Node then
            return Names.First_Child (Executions.Data.Space, Node);
        end if;

        for Climb in Core.Node_Id loop
            pragma Unreferenced (Climb);
            exit when At_Node = Core.No_Node or else At_Node = Within or else At_Node = Names.Root;

            if Names.Next_Sibling (Executions.Data.Space, At_Node) /= Core.No_Node then
                return Names.Next_Sibling (Executions.Data.Space, At_Node);
            end if;

            At_Node := Names.Parent_Of (Executions.Data.Space, At_Node);
        end loop;

        return Core.No_Node;
    end Following;

end ACPI_Server.Walks;
