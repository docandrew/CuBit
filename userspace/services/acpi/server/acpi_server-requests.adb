-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's client requests (see the spec).
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_Server.Walks;

package body ACPI_Server.Requests
    with SPARK_Mode,
         Refined_State => (Request_State => Tickets)
is

    use type AML.Value_Kind;
    use type Executions.Slot_Index;

    package Names renames Walks.Names;

    type Ticket_State is record
        Open : Boolean := False;
        Slot : Executions.Slot_Index := Executions.No_Slot;
    end record
        with Predicate => (if Open then Slot /= Executions.No_Slot);

    type Ticket_Table is array (Ticket) of Ticket_State;

    Tickets : Ticket_Table := [others => (others => <>)];

    ---------------------------------------------------------------------------
    --  Policy.
    ---------------------------------------------------------------------------

    type Name_List is array (Positive range <>) of AML.Name_Segment;

    --  Methods that only identify or report (ACPI 6.5, 6.1, 6.2, 6.3, 10.2).
    Inspect_Methods : constant Name_List :=
        [Segment_Of ("_HID"), Segment_Of ("_CID"), Segment_Of ("_UID"), Segment_Of ("_ADR"), Segment_Of ("_STA"),
         Segment_Of ("_CRS"), Segment_Of ("_PRS"), Segment_Of ("_PRW"), Segment_Of ("_BST"), Segment_Of ("_BIF"),
         Segment_Of ("_BIX"), Segment_Of ("_PSR"), Segment_Of ("_LID")];

    --  What power.svc reads (ACPI 6.5, 10.2, 10.3, 9.4).
    Power_Methods : constant Name_List :=
        [Segment_Of ("_PSR"), Segment_Of ("_BST"), Segment_Of ("_BIF"), Segment_Of ("_BIX"), Segment_Of ("_STA"),
         Segment_Of ("_LID"), Segment_Of ("_HID"), Segment_Of ("_UID")];

    function Listed (List : Name_List; Name : AML.Name_Segment) return Boolean is
        (for some N of List => N = Name);

    function Allowed (Who : Role; Node : Core.Node_Id) return Boolean is
        (Walks.Live (Node)
         and then (case Who is
                       when Devices_Role  => True,
                       when Platform_Role => False,
                       when Power_Role    =>
                           Machine.Kind_Of (Executions.Data, Node) /= AML.Method_Kind
                           or else Listed (Power_Methods, Names.Name_Of (Executions.Data.Space, Node)),
                       when Inspect_Role  =>
                           Machine.Kind_Of (Executions.Data, Node) /= AML.Method_Kind
                           or else Listed (Inspect_Methods, Names.Name_Of (Executions.Data.Space, Node))));

    ---------------------------------------------------------------------------

    procedure Evaluate
        (Who        : Role;
         Node       : Core.Node_Index;
         Generation : AML.Word;
         Args       : Integer_Args;
         Count      : Integer_Count;
         Taken      : out Ticket_Index;
         Result     : out Submission)
        with Refined_Global => (In_Out => (Tickets, Executions.Execution_State), Input => Executions.Data)
    is
        Slot   : Executions.Slot_Index;
        Values : Machine.Arg_Values := [others => Core.Uninitialized_Value];
    begin
        Taken := No_Ticket;

        if Node = Core.No_Node or else not Walks.Live (Node)
          or else AML.Word (Names.Generation_Of (Executions.Data.Space, Node)) /= Generation
        then
            Result := Stale;
            return;
        elsif not Allowed (Who, Node) then
            Result := Not_Allowed;
            return;
        end if;

        for T in Ticket loop
            if not Tickets (T).Open then
                Taken := T;
                exit;
            end if;
        end loop;

        if Taken = No_Ticket then
            Result := No_Room;
            return;
        end if;

        for I in 1 .. Count loop
            Values (I - 1) := Core.Integer_Value (Args (I));
        end loop;

        Executions.Submit
            ((Kind => Executions.Client_Work, Does => Executions.Evaluate_Node, Node => Node, Args => Values,
              Count => Count, Table => Core.No_Object),
             Slot);

        if Slot = Executions.No_Slot then
            Taken := No_Ticket;
            Result := No_Room;
            return;
        end if;

        Tickets (Taken) := (Open => True, Slot => Slot);
        Result := Accepted;
    end Evaluate;

    procedure Next_Ended (Taken : out Ticket; Found : out Boolean)
        with Refined_Global => (Input => (Tickets, Executions.Execution_State))
    is
    begin
        Taken := Ticket'First;
        Found := False;

        for T in Ticket loop
            if Tickets (T).Open and then Executions.Ended (Tickets (T).Slot) then
                Taken := T;
                Found := True;
                return;
            end if;
        end loop;
    end Next_Ended;

    procedure Finish
        (Taken   : Ticket;
         Outcome : out AML.Exceptions.Exception_Kind;
         Into    : in out Encoding.Byte_Array;
         Used    : out Encoding.Encoded_Length;
         Fits    : out Boolean;
         Needed  : out Encoding.Encoded_Length)
        with Refined_Global => (In_Out => (Tickets, Executions.Execution_State, Executions.Data))
    is
        Item : Core.Value;
    begin
        Used := 0;
        Fits := False;
        Needed := 0;

        if not Tickets (Taken).Open or else not Executions.Ended (Tickets (Taken).Slot) then
            Outcome := AML.Exceptions.AML_Internal;   --  not ended: the loop asks only for ended ones
            return;
        end if;

        Executions.Take (Tickets (Taken).Slot, Item, Outcome);
        Tickets (Taken) := (others => <>);
        Encoding.Encode (Item, Into, Used, Fits, Needed);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "Release clears what it lets go");
        Executions.Release (Item);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Finish;

end ACPI_Server.Requests;
