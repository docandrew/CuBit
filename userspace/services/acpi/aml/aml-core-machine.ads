-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The AML execution machine: one loop over the code arena, with explicit
-- stacks instead of recursion.
--
--   Pending   operators whose operands are still being read, each holding
--             the operands it has so far.
--   Blocks    open If/Else/While/Scope bodies, each with its end.
--   Frames    method invocations: Args, Locals, return point, and the
--             owner chain of the objects the method created.
--
-- AML is prefix-encoded: an opcode is followed by its operands, which are
-- themselves expressions. The loop reads one item per step: an operand
-- for the top pending operator (pushing a value, or a new pending
-- operator), or, when the top operator has all its operands, executes it.
-- With no pending operator it reads the next statement of the innermost
-- block. Native stack use is constant whatever the AML does; every depth
-- is a ranged index, and exceeding one is an ordinary AML error.
--
-- Table bytes are hostile: every read is checked against the span it lies
-- in, every operand's kind against what its operator accepts. Internal
-- state is safe by type.
-------------------------------------------------------------------------------
pragma Ada_2022;

with ACPI_FADT.Transactions;

with AML.Core.Code;
with AML.Exceptions;
with AML.Opcodes;
with AML.Core.Objects;
with AML.Core.Space;

generic
    Pending_Depth : Positive;   --  operators in flight across all frames
    Block_Depth   : Positive;   --  open blocks across all frames
    Call_Depth    : Positive;   --  nested method invocations
    Notice_Depth  : Positive;   --  Notify requests waiting for the service
    Executions    : Execution_Id;   --  executions over one data: their ids run 1 .. Executions

    --  The platform clock, in the 100 ns units AML's Timer returns.
    with function Read_Timer return Word;

    --  Operation region access, one datum at a time, for the execution Who:
    --  Region is the OperationRegion's node (No_Node for a Load from a
    --  region's bytes) and Generation that node's (a node reused after its
    --  region went is another region), through which the service finds what
    --  a space needs beyond an address
    --  (a PCI_Config region's segment, bus, device and function, from
    --  _SEG, _BBN and _ADR: until it has them it answers Busy); Space is the
    --  region's ACPI address space ID, Address the datum's address within it.
    --  Outcome Refused fails the access; Busy means nothing was done yet
    --  (the field access waits and goes on from that datum later).
    --  Assumed, not proved here: every provider returns, within a bounded
    --  time, and does not re-enter the machine.
    with procedure Read_Region
        (Who        : Execution_Index;
         Region     : Node_Index;
         Generation : Word;
         Space   : Byte;
         Address : Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : out Word;
         Outcome : out Region_Outcome);

    with procedure Write_Region
        (Who        : Execution_Index;
         Region     : Node_Index;
         Generation : Word;
         Space   : Byte;
         Address : Word;
         Width   : ACPI_FADT.Transactions.Access_Width;
         Datum   : Word;
         Outcome : out Region_Outcome);

    --  The FACS Global Lock, the hardware half of \_GL (ACPI 6.5, 5.2.10.1):
    --  Take acquires it (Busy: firmware holds it, and has been told it is
    --  wanted; the service resumes the execution on GBL_RLS; Refused: there
    --  is no FACS lock, so \_GL is a plain Mutex), Take = False releases it
    --  (signalling firmware if it was pending). Assumed, not proved here: it
    --  returns in bounded time and does not re-enter the machine.
    with procedure Global_Lock (Take : Boolean; Outcome : out Region_Outcome);

    --  Whether a provider handles the address space (an OperationRegion a
    --  method creates in it then has its _REG run, as ACPICA's
    --  AcpiEvInitializeRegion does once a handler is found). Passive.
    with function Has_Handler (Space : Byte) return Boolean;

    --  Where Store (x, Debug) goes: one line of text per store. Passive: it
    --  must return normally and must not re-enter the machine.
    with procedure Debug_Output (Text : String);

    --  Fatal (Type, Code, Argument): the AML asks the platform to handle a
    --  fatal firmware error. As in ACPICA, execution continues afterwards.
    with procedure Report_Fatal (Kind : Byte; Code : Word; Argument : Word);

    --  \_OSI (Interface_Name): True when the host supports the named ACPI
    --  interface string (ACPI 6.5, 5.7.2). Passive.
    with function Supports_Interface (Name : String) return Boolean;
package AML.Core.Machine with SPARK_Mode is

    package Pool  is new AML.Core.Objects;
    package Names is new AML.Core.Space;
    package Text  is new AML.Core.Code;

    use type AML.Exceptions.Exception_Kind;
    use type Names.Owner_Tag;

    ---------------------------------------------------------------------------
    --  Outcomes
    ---------------------------------------------------------------------------

    --  ACPICA's exceptions, so firmware and ASLTS see the codes ACPICA
    --  reports (AML.Exceptions).
    subtype Status is AML.Exceptions.Exception_Kind;

    ---------------------------------------------------------------------------
    --  State
    ---------------------------------------------------------------------------

    subtype Pending_Index is Natural range 0 .. Pending_Depth;
    subtype Block_Index   is Natural range 0 .. Block_Depth;
    subtype Frame_Index   is Natural range 0 .. Call_Depth;

    Max_Args   : constant := 7;

    --  A Notify (Object, Value) waiting for the service, in the order AML
    --  made them (ACPICA queues them too, to run after the method). Node's
    --  generation tells whether the object is still there when it is taken.
    type Notice is record
        Node       : Node_Index      := No_Node;
        Generation : Node_Generation := 0;
        Value      : Word            := 0;
    end record;

    subtype Notice_Count is Natural range 0 .. Notice_Depth;
    subtype Notice_Slot  is Positive range 1 .. Notice_Depth;

    type Notice_Ring is array (Notice_Slot) of Notice;
    Max_Locals : constant := 8;

    subtype Arg_Number   is Natural range 0 .. Max_Args - 1;
    subtype Local_Number is Natural range 0 .. Max_Locals - 1;
    subtype Arg_Count    is Natural range 0 .. Max_Args;

    type Arg_Values   is array (Arg_Number) of Value;
    type Local_Values is array (Local_Number) of Value;

    --  A pending operator reads plain operands (an opcode's signature),
    --  calls a method (its Args, all Terms), or fills a Package (one
    --  element at a time, straight into the package).
    --  A buffer field's C: made by CreateField, so it always reads as a Buffer.
    Whole_Buffer_Field : constant Word := 1;

    --  Handler: waits for what \_ERR returned for a failed operator (hosted
    --  test runs only; see Enable_Error_Method).
    --  Storing marks an operator that has computed and has stores to field
    --  units left to make, one a step: its storing phase, kept in the
    --  execution's Stores (at most one is open, on top, until it ends).
    type Pending_Kind is (Operator, Invocation, Package_Build, Handler, Storing);

    Max_Operands : constant := 7;   --  a method's Args are the most

    subtype Operand_Count is Natural range 0 .. Max_Operands;
    subtype Operand_Slot  is Positive range 1 .. Max_Operands;

    type Operand_Values is array (Operand_Slot) of Value;

    type Pending_Operator is record
        Kind      : Pending_Kind       := Operator;
        Op        : AML.Opcodes.Opcode := 0;
        Needed    : Operand_Count      := 0;
        Collected : Operand_Count      := 0;
        Operands  : Operand_Values     := [others => Uninitialized_Value];
        Method    : Node_Index         := No_Node;
        Built     : Object_Index       := No_Object;   --  Package_Build: the package
        Filled    : Natural            := 0;           --  Package_Build: elements so far
        Extent    : Code_Span          := Empty_Span;  --  its PkgLength's extent
        Restart   : Code_Cursor        := 1;           --  While: its opcode, to re-test
        Partner   : Node_Index         := No_Node;     --  BankField: the bank selector
    end record
        with Dynamic_Predicate => Pending_Operator.Collected <= Pending_Operator.Needed;

    type Pending_Stack is array (Pending_Index range 1 .. Pending_Depth) of Pending_Operator;

    --  An operator's storing phase: the stores to field units it left (each
    --  target and value held by a reference of its own), how many are made,
    --  and its result, for its waiter once all are.
    Max_Stores : constant := 3;

    subtype Store_Count is Natural range 0 .. Max_Stores;
    subtype Store_Slot  is Positive range 1 .. Max_Stores;

    type Store_Values is array (Store_Slot) of Value;

    type Storing_Phase is record
        Op       : AML.Opcodes.Opcode := 0;
        Targets  : Store_Values := [others => Uninitialized_Value];
        Sources  : Store_Values := [others => Uninitialized_Value];
        Count    : Store_Count  := 0;
        Made     : Store_Count  := 0;
        Item     : Value        := Uninitialized_Value;
        Produces : Boolean      := False;
    end record;

    --  For each pending operator, the frame its method runs in once it is a
    --  started method call, else 0. Kept beside the operators, not in them:
    --  results and operands change operators, never this, so the frames'
    --  invariant is untouched by them.
    type Start_Stack is array (Pending_Index range 1 .. Pending_Depth) of Frame_Index;

    type Block_Kind is (Body_Block, If_Block, Else_Block, While_Block, Scope_Block);

    type Block is record
        Kind       : Block_Kind := Body_Block;
        Extent     : Code_Span  := Empty_Span;
        Loop_Start : Code_Cursor := 1;    --  While: the While opcode
        Deadline   : Word       := 0;     --  While: when the loop times out
        Scope      : Node_Id    := Names.Root;
    end record;

    type Block_Stack is array (Block_Index range 1 .. Block_Depth) of Block;

    --  A While's block ends with each pass and is pushed again when its
    --  predicate is tested again; its deadline, set when the loop began,
    --  waits here in between, at the block's depth: the loop's opcode, the
    --  call it runs in (owner tags are never reused), and the deadline.
    --  Nothing else pushes a While at that depth in between: a method its
    --  predicate calls has its body block there.
    type Loop_Mark is record
        Start    : Code_Cursor     := 1;
        Owner    : Names.Owner_Tag := Names.No_Owner;
        Deadline : Word            := 0;
    end record;

    type Loop_Mark_Stack is array (Block_Index range 1 .. Block_Depth) of Loop_Mark;

    --  What a frame's statements change: its Args and Locals, and the chain
    --  of nodes the call created. Kept apart from the frames themselves,
    --  which change only when a call starts or ends.
    type Frame_Slots is record
        Args   : Arg_Values   := [others => Uninitialized_Value];
        Locals : Local_Values := [others => Uninitialized_Value];
        Owned  : Node_Index   := No_Node;   --  newest node this call created
        Owner  : Names.Owner_Tag := Names.No_Owner;   --  the call these slots belong to
    end record;

    type Frame is record
        Method       : Node_Index    := No_Node;
        Scope        : Node_Id       := Names.Root;
        Return_At    : Code_Cursor   := 1;
        Return_Span  : Code_Span     := Empty_Span;
        Owner        : Names.Owner_Tag := Names.No_Owner;
        Temporary    : Boolean       := True;      --  a method call: its nodes go at return
        Block_Base   : Block_Index   := 0;
        Pending_Base : Pending_Index := 0;
        Table        : Object_Index  := No_Object; --  a table LoadTable is loading: its record
    end record;

    --  Frame 0 is no frame: outside any method, a store's slots are its
    --  (unused) ones, so a store always has slots to take.
    type Frame_Stack is array (Frame_Index) of Frame;
    type Slot_Stack  is array (Frame_Index) of Frame_Slots;

    --  A field access in progress, as ACPICA's lives on its thread's stack
    --  while a region handler blocks: the datums it has done (each read
    --  with its value), so that taken up again after its provider was Busy
    --  it does none twice. A field access is deterministic (its geometry is
    --  fixed, its selectors are constants, its source is held), so it walks
    --  the same datums again; those done come from here, and only the rest
    --  reach the provider. One per execution; empty between accesses.
    Log_Depth : constant := 512;   --  datums of one field access that can wait

    subtype Log_Count is Natural range 0 .. Log_Depth;
    subtype Log_Slot  is Positive range 1 .. Log_Depth;

    type Logged_Datum is record
        Space   : Byte    := 0;
        Address : Word    := 0;
        Width   : ACPI_FADT.Transactions.Access_Width := ACPI_FADT.Transactions.Byte_Access;
        Writing : Boolean := False;
        Datum   : Word    := 0;
    end record;

    type Logged_Datums is array (Log_Slot) of Logged_Datum;

    type Access_Log is record
        Field    : Object_Index := No_Object;   --  the access: its field unit
        Writing  : Boolean      := False;
        Done     : Log_Count    := 0;           --  datums done so far
        Next     : Log_Count    := 0;           --  datums walked again so far
        Full     : Boolean      := False;       --  more done than Log_Depth: cannot wait
        Locked   : Boolean      := False;       --  it holds \_GL (LockRule Lock), until it ends
        Datums   : Logged_Datums;
    end record;

    subtype Execution_Slot is Execution_Id range 1 .. Executions;

    type Access_Logs is array (Execution_Slot) of Access_Log;

    --  The Timer counts 100 ns ticks (ACPI 6.5, 19.6.141).
    Ticks_Per_Second : constant := 10_000_000;

    --  ACPICA's default While timeout (ACPI_MAX_LOOP_TIMEOUT); acpiexec's
    --  -to sets it, up to 16 bits of seconds.
    Default_Loop_Seconds : constant := 30;

    subtype Loop_Seconds is Word range 1 .. 16#FFFF#;

    --  No address space: an OperationRegion node's space ID is one byte, so
    --  this is none (Region_Space_Of of any other node; Set_Locked_Space).
    No_Space : constant Word := 16#100#;

    --  A Package element naming an object not declared yet while a table
    --  loads (a forward reference, as q35's _PRT naming its link devices):
    --  resolved once the tables are loaded (Set_Initialized), as ACPICA's
    --  AcpiNsInitOnePackage. Its package and element, where the name lies
    --  in the loaded code, and the scope it is read in. The element holds a
    --  marker meanwhile (uninitialized, numbered Deferred_Marker + its
    --  entry): only an element still holding it is resolved, so a package
    --  freed (or its slot reused) meanwhile is never written. No reference
    --  is held: one would make a Name declaring the package copy it.
    Deferred_Depth  : constant := 1_024;
    Deferred_Marker : constant Word := 16#4445_4645_0000_0000#;   --  "DEFE

    subtype Deferred_Count is Natural range 0 .. Deferred_Depth;

    type Deferred_Element is record
        Owner   : Object_Index := No_Object;
        Element : Natural      := 0;
        Name_At : Code_Cursor  := Code_Cursor'First;
        Span    : Code_Span    := Empty_Span;
        Scope   : Node_Index   := No_Node;
    end record;

    type Deferred_List is array (1 .. Deferred_Depth) of Deferred_Element;

    --  Which table each loaded table's code ran as (its owner tag): a node's
    --  owner tag names the table that declared it (Defining_Table).
    Table_Owner_Depth : constant := 64;

    subtype Table_Owner_Count is Natural range 0 .. Table_Owner_Depth;

    type Table_Owner is record
        Owner : Names.Owner_Tag := Names.No_Owner;
        Table : Object_Index    := No_Object;
    end record;

    type Table_Owner_List is array (1 .. Table_Owner_Depth) of Table_Owner;

    --  The machine's data: objects, names, loaded code, and the settings
    --  every value operation needs. Value, field and store operations take
    --  only this part, so they cannot disturb execution state, and callers
    --  keep every fact about it across them.
    type Data_State is record
        Objects    : Pool.Pool;
        Space      : Names.Namespace;
        Code       : Text.Code_Store;
        Width      : Integer_Width := Bits_64;
        Tables     : Object_Index := No_Object;   --  newest loaded table's handle
        Predefined : Node_Index   := No_Node;     --  the predefined root objects' owner chain
        Next_Owner : Names.Owner_Tag := 1;        --  the next table's or call's owner tag
        Loop_Ticks : Word := Default_Loop_Seconds * Ticks_Per_Second;   --  a While's longest run
        Handle_Errors : Boolean := False;         --  route exceptions through \_ERR (hosted tests)
        Initialized   : Boolean := False;         --  the namespace is initialized (Set_Initialized)
        Locked_Space  : Word    := No_Space;      --  a space whose accesses hold \_GL (Set_Locked_Space)
        Table_Owners  : Table_Owner_List;         --  each loaded table's owner tag
        Owned_Tables  : Table_Owner_Count := 0;
        Deferred      : Deferred_List;            --  Package elements naming what is not declared yet
        Deferrals     : Deferred_Count := 0;
        Running    : Execution_Index := No_Execution;   --  the execution Run is running
        Logs       : Access_Logs;                 --  each execution's field access in progress
        Step_Accesses : Natural := 0;             --  field accesses the running step has completed
        Busy_On    : Object_Index := No_Object;   --  a field access waits for this Mutex (\_GL), not a provider
        Busy_Space : Byte := 0;                   --  else the space whose provider was Busy
        Global_Lock : Object_Index := No_Object;  --  \_GL's Mutex
        OSI_Node    : Node_Index   := No_Node;    --  \_OSI built-in
        Notices    : Notice_Ring;                 --  Notify requests not yet taken, from Oldest on
        Oldest     : Notice_Slot  := Notice_Slot'First;
        Waiting_Notices : Notice_Count := 0;
    end record;

    --  How long a While may run before it fails with AE_AML_LOOP_TIMEOUT
    --  (ACPICA's AcpiGbl_MaxLoopIterations, in seconds).
    procedure Set_Loop_Timeout (D : in out Data_State; Seconds : Loop_Seconds);

    function Data_Valid (D : Data_State) return Boolean is
        (Pool.Valid (D.Objects));

    --  A String's or Buffer's bytes, read (for the service: a _CRS, an ID).
    function Is_Bytes (Item : Value) return Boolean is
        (Item.Kind in String_Kind | Buffer_Kind and then Item.Object /= No_Object);

    function Byte_Length (D : Data_State; Item : Value) return Natural is
        (if Is_Bytes (Item) then Pool.Byte_Length (D.Objects, Item.Object) else 0);

    function Byte_Of (D : Data_State; Item : Value; Offset : Natural) return Byte is
        (Pool.Byte_At (D.Objects.Bytes.Data, D.Objects.Records (Item.Object).Bytes, Offset))
        with Pre => Is_Bytes (Item) and then Offset < Byte_Length (D, Item);

    --  Running: no wait under way (an execution whose turn ended before it
    --  finished is Running too: Resume goes on). Waiting: blocked (Blocked).
    --  Due: the wait is over and the waiting operator runs next.
    type Wait_State is (Running, Waiting, Due);

    --  One execution context: an evaluation's control state over the
    --  shared data. Several contexts can be under way at once (a client's
    --  evaluation, a GPE handler, an EC query), each blocked or running;
    --  the service picks which one runs next.
    type Execution is record
        --  Which execution this is: what owns the locks it takes. Distinct
        --  for every execution over the same data.
        Id          : Execution_Id    := Execution_Id'First;

        --  Execution state; empty between evaluations.
        Pending     : Pending_Stack;
        Started     : Start_Stack     := [others => 0];
        Pending_Top : Pending_Index   := 0;
        Blocks      : Block_Stack;
        Block_Top   : Block_Index     := 0;
        Loop_Marks  : Loop_Mark_Stack;
        Frames      : Frame_Stack;
        Slots       : Slot_Stack;
        Frame_Top   : Frame_Index     := 0;
        Position    : Code_Cursor     := 1;
        Span        : Code_Span       := Empty_Span;
        Final       : Value           := Uninitialized_Value;   --  an evaluation's result
        Fault       : AML.Opcodes.Opcode := 0;      --  the opcode behind the last Unsupported
        Handling      : Boolean := False;           --  a \_ERR call is under way
        Operand_Failed : Boolean := False;          --  it is for an operand's own reading

        --  Sleep, Stall and Wait: the top operator waits until Wake_At (on
        --  the Timer's clock), or for a signal of Wait_On; Spin when the
        --  caller must busy-wait (Stall) rather than run anything else.
        --  The evaluation's sync level (ACPI 6.5, 19.6.87) and the Mutexes it
        --  holds, newest first (linked by Lock_Next); all let go when it ends.
        Sync_Level    : Word         := 0;
        Held          : Object_Index := No_Object;

        Wait          : Wait_State   := Running;
        Wake_At       : Word         := 0;
        Wait_On       : Object_Index := No_Object;
        Spin          : Boolean      := False;
        Wait_Notice   : Boolean      := False;   --  a Notify waits for room in the queue
        Wait_Region   : Boolean      := False;   --  a field access waits for its provider (Busy)
        Wait_Space    : Byte         := 0;       --  that provider's space
        Stores        : Storing_Phase;           --  the open storing phase, if any
        Acquire_By    : Word         := Word'Last;   --  an Acquire's timeout, on the Timer's clock
        Gave_Up       : Boolean      := False;   --  that timeout passed while \_GL's firmware half was held
    end record;

    --  Waiting for time to pass or an Event's signal; Resume goes on.
    function Blocked (C : Execution) return Boolean is
        (C.Wait = Waiting);

    --  When a blocked machine is due to go on, on the Timer's clock.
    function Wake_Time (C : Execution) return Word is
        (C.Wake_At);

    --  Whether a blocked execution waits on a region whose provider was
    --  Busy: no clock ends that wait; the service resumes it once the
    --  provider says the space is ready.
    function On_Region (C : Execution) return Boolean is
        (C.Wait = Waiting and then C.Wait_Region);

    --  The space whose provider an execution On_Region waits for (Global_Lock
    --  waits name no space: Global_Lock_Space).
    Global_Lock_Space : constant Byte := 16#FF#;

    function Region_Space (C : Execution) return Byte is
        (C.Wait_Space);

    --  Whether a blocked machine is in a Stall, which busy-waits.
    function Spinning (C : Execution) return Boolean is
        (C.Spin);

    --  Between evaluations: no frame or pending operator is open.
    function Idle (C : Execution) return Boolean is
        (C.Frame_Top = 0 and then C.Pending_Top = 0);

    --  The pending stack's invariant: every operator below the top is
    --  waiting on the one above it, so has room for its next operand; and a
    --  started invocation has room too, so its method's statements can
    --  start on it.
    function Stack_Valid (Pending : Pending_Stack; Started : Start_Stack; Top : Pending_Index) return Boolean is
        (for all I in 1 .. Top =>
             (if I < Top or else Started (I) /= 0 then
                  Pending (I).Kind = Package_Build or else Pending (I).Collected < Pending (I).Needed));

    --  Whether the top operator (if any) can take one more result.
    function Has_Room (Pending : Pending_Stack; Top : Pending_Index) return Boolean is
        (Top = 0 or else Pending (Top).Kind = Package_Build or else Pending (Top).Collected < Pending (Top).Needed);

    --  The frames' invariant. A method's frame and the invocation that
    --  started it point at each other: the frame's pending base is that
    --  invocation, whose Started names the frame back. A table's module-level
    --  code runs in a frame with base 0 and no invocation. Bases rise
    --  strictly from frame to frame, so only the outermost frame can be
    --  module-level, above the innermost frame's base no invocation has
    --  started, and no two frames share a base.
    --  Frame bases sit on the stack, at or below the innermost frame's, and
    --  rise strictly from frame to frame.
    function Bases_Ordered (Frames : Frame_Stack; Frame_Top : Frame_Index; Pending_Top : Pending_Index)
        return Boolean
    is
        (for all F in 1 .. Frame_Top =>
             Frames (F).Pending_Base <= Pending_Top
             and then Frames (F).Pending_Base <= Frames (Frame_Top).Pending_Base
             and then (for all G in F + 1 .. Frame_Top => Frames (F).Pending_Base < Frames (G).Pending_Base));

    --  A method's frame base is the invocation that started it, which names
    --  the frame back.
    function Bases_Invoked (Frames : Frame_Stack; Frame_Top : Frame_Index; Started : Start_Stack)
        return Boolean
    is
        (for all F in 1 .. Frame_Top =>
             Frames (F).Pending_Base = 0 or else Started (Frames (F).Pending_Base) = F);

    --  A started invocation names a live frame whose base it is.
    function Starts_Framed
        (Frames : Frame_Stack; Frame_Top : Frame_Index; Started : Start_Stack; Pending_Top : Pending_Index)
        return Boolean
    is
        (for all I in 1 .. Pending_Top =>
             Started (I) = 0
             or else (Started (I) <= Frame_Top and then Frames (Started (I)).Pending_Base = I));

    --  Above the innermost frame's base no invocation has started. This
    --  follows from the parts above; stated directly, it is what pushing a
    --  result needs without reasoning across every frame.
    function Above_Base_Fresh
        (Frames : Frame_Stack; Frame_Top : Frame_Index; Started : Start_Stack; Pending_Top : Pending_Index)
        return Boolean
    is
        (for all I in (if Frame_Top = 0 then 0 else Frames (Frame_Top).Pending_Base) + 1 .. Pending_Top =>
             Started (I) = 0);

    function Frames_Valid
        (Frames : Frame_Stack; Frame_Top : Frame_Index; Started : Start_Stack; Pending_Top : Pending_Index)
        return Boolean
    is
        (Bases_Ordered (Frames, Frame_Top, Pending_Top)
         and then Bases_Invoked (Frames, Frame_Top, Started)
         and then Starts_Framed (Frames, Frame_Top, Started, Pending_Top)
         and then Above_Base_Fresh (Frames, Frame_Top, Started, Pending_Top));

    --  An execution's own invariant, which no change to the data touches.
    function Control_Valid (C : Execution) return Boolean is
        (Stack_Valid (C.Pending, C.Started, C.Pending_Top)
         and then Frames_Valid (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));

    function Valid (D : Data_State; C : Execution) return Boolean is
        (Data_Valid (D) and then Control_Valid (C));

    --  Gives an idle execution its id (each execution over one data needs its
    --  own, as what owns the locks it takes).
    procedure Set_Id (C : in out Execution; Id : Execution_Id)
        with Pre  => Control_Valid (C) and then Idle (C),
             Post => Control_Valid (C) and then Idle (C) and then C.Id = Id;

    --  Prepares a freshly allocated (default-initialized) machine. Works in
    --  place: a machine is large and is never copied.
    --  Result is No_Memory if the capacities cannot hold even the
    --  predefined root objects.
    procedure Initialize (D : in out Data_State; Result : out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    --  Hosted test runs only: an AML exception calls \_ERR (code, name,
    --  thread) as acpiexec's handler does for ASLTS, and \_ERR returning 0
    --  lets execution go on past the failed operator. Off by default; the
    --  ACPI service never enables it, so there an exception aborts the
    --  method, as in ACPICA without a handler.
    procedure Enable_Error_Method (D : in out Data_State)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    --  Every field access in Space holds \_GL, as one with LockRule Lock does
    --  (No_Space: none). The service sets it for the EC space when the EC
    --  device's _GLK is nonzero (ACPI 6.5, 6.5.9), as Linux's EC driver
    --  takes the Global Lock around each transaction.
    procedure Set_Locked_Space (D : in out Data_State; Space : Word)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    --  The namespace is initialized (the tables are loaded; ACPICA's
    --  AcpiGbl_NamespaceInitialized): the Package elements that named what
    --  was not declared yet are resolved now (one still missing stays
    --  uninitialized), and from now on an OperationRegion a method creates
    --  has its _REG (Space, connect) run there and then.
    procedure Set_Initialized (D : in out Data_State)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    ---------------------------------------------------------------------------
    --  Use
    ---------------------------------------------------------------------------

    --  Loads a DefinitionBlock (DSDT or SSDT, header included) and runs its
    --  module-level code. The first table loaded sets the integer width.
    procedure Load_Table
        (D      : in out Data_State;
         C      : in out Execution;
         Table  : Text.Byte_String;
         Fuel   : Natural;
         Result : out Status)
        with Pre  => Valid (D, C) and then Idle (C) and then Table'First = 1 and then Table'Length <= Code_Bytes,
             Post => Valid (D, C) and then (if Result /= AML.Exceptions.Ok then Idle (C));

    --  Records a table without loading it, for LoadTable to find (as the
    --  host's table list has tables firmware loads only on request).
    procedure Install_Table
        (D      : in out Data_State;
         Table  : Text.Byte_String;
         Handle : out Object_Index;
         Result : out Status)
        with Pre  => Data_Valid (D) and then Table'First = 1 and then Table'Length <= Code_Bytes,
             Post => Data_Valid (D);

    --  Loads a table Install_Table recorded (Handle): runs its module-level
    --  code, as Load_Table does, in C. AE_ALREADY_EXISTS if it is loaded.
    procedure Load_Installed
        (D      : in out Data_State;
         C      : in out Execution;
         Handle : Object_Id;
         Fuel   : Natural;
         Result : out Status)
        with Pre  => Valid (D, C) and then Idle (C),
             Post => Valid (D, C) and then (if Result /= AML.Exceptions.Ok then Idle (C));

    --  Runs the method at Node with Args (Count of them), or reads the
    --  object at Node if it is not a method. Value is owned by the caller
    --  (release it through Release).
    procedure Evaluate
        (D      : in out Data_State;
         C      : in out Execution;
         Node   : Node_Id;
         Args   : Arg_Values;
         Count  : Arg_Count;
         Fuel   : Natural;
         Item   : out Value;
         Result : out Status)
        with Pre  => Valid (D, C) and then Idle (C),
             Post => Valid (D, C) and then (if Result /= AML.Exceptions.Ok then Idle (C));

    --  A Load_Table or Evaluate runs for at most Fuel steps a turn, and can
    --  stop sooner, Blocked in a Sleep, Stall, Wait, Acquire, or a call of a
    --  Serialized method another execution is in: the machine never waits
    --  itself. Resume gives it another turn: at once if its turn just ran
    --  out; once the clock reaches Wake_Time, or sooner when what it waits
    --  on is released, if Blocked (until then it returns at once, still
    --  blocked). Item is the evaluation's result once it is Idle.
    --  Executions interleave only where one blocks: a caller holding several
    --  resumes a Running one (whose turn merely ran out) before any other,
    --  as ACPICA's interpreter lock allows a switch only at those points.
    procedure Resume
        (D      : in out Data_State;
         C      : in out Execution;
         Fuel   : Natural;
         Item   : out Value;
         Result : out Status)
        with Pre  => Valid (D, C) and then not Idle (C),
             Post => Valid (D, C) and then (if Result /= AML.Exceptions.Ok then Idle (C));

    procedure Release (D : in out Data_State; Item : in out Value)
        with Pre  => Data_Valid (D),
             Post => Data_Valid (D) and then Item = Uninitialized_Value;

    --  A Buffer holding Data, or an empty Package, for a caller's argument
    --  (a _DSM's UUID and its empty argument package): one reference, the
    --  caller's; Result is No_Memory, and Item Uninitialized, when the pool
    --  is full.
    procedure Make_Buffer (D : in out Data_State; Data : Text.Byte_String; Item : out Value; Result : out Status)
        with Pre  => Data_Valid (D),
             Post => Data_Valid (D);

    procedure Make_Empty_Package (D : in out Data_State; Item : out Value; Result : out Status)
        with Pre  => Data_Valid (D),
             Post => Data_Valid (D);

    --  Takes the oldest Notify request: its object (No_Node if that is gone
    --  since, as a method's own Device is when the method returns) and its
    --  value, Notified. Found is False when none is waiting. A Notify whose queue is
    --  full waits (Blocked) until one is taken, so none is ever dropped.
    procedure Take_Notice (D : in out Data_State; Node : out Node_Index; Notified : out Word; Found : out Boolean)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    --  Whether a blocked execution would go on if resumed now: its wake time
    --  came, or what it waits on (an Event's signal, a lock, room in the
    --  Notify queue) is there. A region wait goes on when its provider says
    --  the space is ready (the service asks it): this says True for one.
    function Can_Go_On (D : Data_State; C : Execution; Now : Word) return Boolean
        with Pre => Data_Valid (D);

    --  Finds a node by its absolute path, as name segments from the root.
    type Segment_List is array (Positive range <>) of Name_Segment;

    function Find (D : Data_State; Path : Segment_List) return Node_Index;

    ---------------------------------------------------------------------------
    --  Read-only views of the namespace for the service's walks (device
    --  initialization, PCI routes); Names reads the links.
    ---------------------------------------------------------------------------

    --  What a node holds (Uninitialized when it is not live).
    function Kind_Of (D : Data_State; Node : Node_Id) return Value_Kind is
        (if Names.Is_Live (D.Space, Node) then Names.Value_Of (D.Space, Node).Kind else Uninitialized);

    --  The loaded table whose code declared Node (No_Object: none known, as
    --  a node a method or a dynamic Load declared).
    function Defining_Table (D : Data_State; Node : Node_Id) return Object_Index
        with Pre => Data_Valid (D);

    --  A loaded table's signature (its four bytes, the first lowest), and a
    --  byte of its header (Offset 0 .. 35: ACPI 6.5, 5.2.6; 0 past it).
    function Table_Signature (D : Data_State; Table : Object_Id) return Word
        with Pre => Data_Valid (D);

    function Table_Header_Byte (D : Data_State; Table : Object_Id; Offset : Natural) return Byte
        with Pre => Data_Valid (D);

    --  An OperationRegion node's address space ID (No_Space for any other).
    function Region_Space_Of (D : Data_State; Node : Node_Id) return Word
        with Pre => Data_Valid (D);

    --  Whether Item, a _HID or _CID value, names the device ID whose EISA
    --  form is Number and whose text is Text: an integer (an EISA ID), a
    --  string, or (a _CID) a package of those (ACPI 6.5, 6.1.2, 6.1.5).
    function Has_Id (D : Data_State; Item : Value; Number : Word; Text : String) return Boolean
        with Pre => Data_Valid (D) and then Text'Length < Natural'Last;

end AML.Core.Machine;
