-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- acpi.svc's client requests, apart from how they travel: a client's
-- evaluation becomes a ticket, runs as a Client_Work execution, and is
-- answered when it ends, its result encoded (ACPI_Server.Encoding) into
-- what the client lent.
--
-- @description
-- Authority is the caller's role, which its badge names (the manifest
-- grants it):
--   * Devices (devmgr): any evaluation.
--   * Power (power.svc): the power objects (_PSR, _BST, _BIF, _BIX, _STA,
--     _LID, _HID, _UID) and any data object.
--   * Inspect (CCL, agents): any data object; of methods only the
--     side-effect-free identification and status ones (_HID, _CID, _UID,
--     _ADR, _STA, _CRS, _PRS, _PRW, _BST, _BIF, _BIX, _PSR, _LID).
--   * Platform (procmgr): none (it asks for sleep states).
-- A node is named with its generation: a node reused since the client
-- learned it is another node, and the request is refused (Stale), never
-- run on the wrong object. At most Max_Tickets requests are open at once.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML.Exceptions;
with ACPI_Server.Encoding;
with ACPI_Server.Executions;

package ACPI_Server.Requests
    with SPARK_Mode,
         Abstract_State => Request_State,   --  the open tickets
         Initializes    => Request_State
is

    type Role is (Devices_Role, Power_Role, Inspect_Role, Platform_Role);

    Max_Tickets : constant := 32;

    subtype Ticket       is Positive range 1 .. Max_Tickets;
    subtype Ticket_Index is Natural range 0 .. Max_Tickets;

    No_Ticket : constant Ticket_Index := 0;

    type Submission is (Accepted, Not_Allowed, Stale, No_Room);

    subtype Integer_Count is Natural range 0 .. 7;

    type Integer_Args is array (1 .. 7) of AML.Word;

    --  Starts evaluating Node (at Generation) with Count integer arguments.
    procedure Evaluate
        (Who        : Role;
         Node       : Core.Node_Index;
         Generation : AML.Word;
         Args       : Integer_Args;
         Count      : Integer_Count;
         Taken      : out Ticket_Index;
         Result     : out Submission)
        with Global => (In_Out => (Request_State, Executions.Execution_State), Input => Executions.Data),
             Pre    => Executions.Consistent,
             Post   => Executions.Consistent and then (if Result = Accepted then Taken /= No_Ticket);

    --  A ticket whose evaluation ended (Found False: none now).
    procedure Next_Ended (Taken : out Ticket; Found : out Boolean)
        with Global => (Input => (Request_State, Executions.Execution_State));

    --  Answers an ended ticket: its outcome, and its result encoded into
    --  Into (Fits False: not written; Needed is what it takes). The ticket
    --  is closed.
    procedure Finish
        (Taken   : Ticket;
         Outcome : out AML.Exceptions.Exception_Kind;
         Into    : in out Encoding.Byte_Array;
         Used    : out Encoding.Encoded_Length;
         Fits    : out Boolean;
         Needed  : out Encoding.Encoded_Length)
        with Global => (In_Out => (Request_State, Executions.Execution_State, Executions.Data)),
             Pre    => Executions.Consistent and then Into'First = 0 and then Into'Length <= Encoding.Max_Encoded,
             Post   => Executions.Consistent;

    --  Whether a role may evaluate this node (exposed for tests and for
    --  the inspection catalog).
    function Allowed (Who : Role; Node : Core.Node_Id) return Boolean
        with Global => (Input => Executions.Data);

end ACPI_Server.Requests;
