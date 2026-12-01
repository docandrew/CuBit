-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The executions acpi.svc runs over its one machine data: table loads and
-- the startup walk, clients' evaluations, GPE handlers, EC queries, Notify
-- handlers and PCI route setup; and the rule for which runs next.
--
-- @description
-- One thread runs AML. Executions interleave only where one blocks (the
-- user's decision, as ACPICA's interpreter lock): an execution whose turn
-- ran out goes on before any other (Current). Otherwise the next to run is
-- one that can go on (blocked, and its wait is over; or not yet started),
-- events before setup before clients, and among those of one kind the one
-- that has waited longest. A region wait goes on only once its provider
-- says the space is ready.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML;
with AML.Exceptions;

package ACPI_Server.Executions
    with SPARK_Mode,
         Abstract_State => Execution_State,   --  the executions, their requests, which goes on next
         Initializes    => (Data, Execution_State)
is

    subtype Status is AML.Exceptions.Exception_Kind;

    subtype Slot       is AML.Execution_Id range 1 .. Max_Executions;
    subtype Slot_Index is AML.Execution_Index range 0 .. Max_Executions;

    No_Slot : constant Slot_Index := 0;

    --  What an execution is for; the order is the order they run in.
    type Work_Kind is (Event_Work, Setup_Work, Client_Work);

    --  What an execution does: run a method (or read an object), or load a
    --  table (its module-level code).
    type Work is (Evaluate_Node, Load_Code);

    type Request is record
        Kind  : Work_Kind := Client_Work;
        Does  : Work      := Evaluate_Node;
        Node  : Core.Node_Index := Core.No_Node;   --  Evaluate_Node
        Args  : Machine.Arg_Values := [others => Core.Uninitialized_Value];
        Count : Machine.Arg_Count := 0;
        Table : Core.Object_Index := Core.No_Object;   --  Load_Code: the table's handle (Add_Table)
    end record;

    --  The machine's shared data.
    Data : Machine.Data_State;

    --  What every operation here keeps: the data is valid; every execution's
    --  control state is valid, idle unless its evaluation has started, and
    --  not idle once it has.
    function Consistent return Boolean
        with Global => (Input => (Data, Execution_State)),
             Post   => (if Consistent'Result then Machine.Data_Valid (Data));

    --  Prepares the machine (its predefined objects).
    procedure Initialize (Result : out Status)
        with Pre => Consistent, Post => Consistent;

    --  Takes Item for a free execution (Taken; No_Slot if none is free).
    --  Nothing runs until Step.
    procedure Submit (Item : Request; Taken : out Slot_Index)
        with Pre => Consistent, Post => Consistent;

    --  Records a table (into the machine's code arena) for a Load_Code
    --  request to load, naming it by Handle.
    procedure Add_Table (Table : Machine.Text.Byte_String; Handle : out Core.Object_Index; Result : out Status)
        with Pre  => Consistent and then Table'First = 1 and then Table'Length <= Code_Bytes,
             Post => Consistent;

    --  Every field access in Space holds \_GL (the EC's _GLK).
    procedure Set_Locked_Space (Space : AML.Word)
        with Pre => Consistent, Post => Consistent;

    --  The tables are loaded (ACPICA's AcpiGbl_NamespaceInitialized): an
    --  OperationRegion a method creates from now on has its _REG run.
    procedure Set_Initialized
        with Pre => Consistent, Post => Consistent;

    --  Runs one turn of the execution that should run next, at most Fuel
    --  steps; Ran is False if none can go on now (all blocked).
    procedure Step (Fuel : Natural; Ran : out Boolean)
        with Pre => Consistent, Post => Consistent;

    --  Whether the execution in Item has ended; then Take gives its result
    --  (owned by the caller: let it go through Release) and frees it.
    function Ended (Item : Slot) return Boolean
        with Global => (Input => Execution_State);

    procedure Take (Item : Slot; Result : out Core.Value; Outcome : out Status)
        with Pre => Consistent and then Ended (Item), Post => Consistent;

    procedure Release (Item : in out Core.Value)
        with Pre => Consistent, Post => Consistent;

    --  A Buffer holding Bytes, or an empty Package, for a request's
    --  arguments (Machine.Make_Buffer, Make_Empty_Package): the caller's to
    --  Release once the execution that takes it ended.
    procedure Make_Buffer (Bytes : Machine.Text.Byte_String; Item : out Core.Value; Result : out Status)
        with Pre => Consistent, Post => Consistent;

    procedure Make_Empty_Package (Item : out Core.Value; Result : out Status)
        with Pre => Consistent, Post => Consistent;

    --  The oldest Notify request AML made (Found False: none), which makes
    --  room for an execution waiting to Notify.
    procedure Take_Notice (Node : out Core.Node_Index; Value : out AML.Word; Found : out Boolean)
        with Pre => Consistent, Post => Consistent;

    --  The earliest time a blocked execution's wait ends on its own
    --  (AML.Word'Last if none): the service's loop sleeps until then, or
    --  until an interrupt, a request, or a provider's readiness.
    function Next_Wake return AML.Word
        with Global => (Input => Execution_State);

end ACPI_Server.Executions;
