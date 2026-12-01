-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Reading statements: control flow and declarations at block level.
-------------------------------------------------------------------------------
pragma Ada_2022;

separate (AML.Core.Machine)
procedure Begin_Statement (D : in out Data_State; C : in out Execution; Result : in out Status) is

    --  Opens a named scope (Device, Processor, ...) over the rest of its
    --  PkgLength extent.
    procedure Open_Scope (C : in out Execution; Node : Node_Index; Extent : Code_Span; Result : in out Status) is
    begin
        if Result /= Ok then
            return;
        end if;

        if Node = No_Node then
            Result := Not_Found;
            return;
        end if;

        --  The body runs from here to the end of the PkgLength; malformed
        --  AML can put that end before here.
        if Extent.Last < C.Position - 1 then
            Result := AML_Bad_Opcode;
            return;
        end if;

        Push_Block
            (C.Blocks, C.Block_Top,
             (Kind => Scope_Block, Extent => (First => C.Position, Last => Extent.Last), Scope => Node, others => <>),
             Result);
    end Open_Scope;

    --  Declares a payload-free or object-backed named scope and opens it.
    procedure Declare_Scope
        (D      : in out Data_State;
         C      : in out Execution;
         Kind   : Value_Kind;
         Path   : Text.Name_Path;
         Object : Object_Index;
         Extent : Code_Span;
         Result : in out Status)
        with Pre => Valid (D, C), Post => Valid (D, C)
    is
        Site : Declaration_Site;
        Item : Value := (Kind => Kind, Object => Object, others => <>);
        Node : Node_Index;
    begin
        Locate (D, C, Path, Site);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Declare_At (D, C.Slots (C.Frame_Top), Site, Item, Result);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

        if Result /= Ok then
            return;
        end if;

        Resolve (D, C, Path, Node);
        Open_Scope (C, Node, Extent, Result);
    end Declare_Scope;

    --  Field (Region, Flags) {...}, IndexField (Index, Data, Flags) {...}
    --  and BankField (Region, Bank, BankValue, Flags) {...}. BankValue is a
    --  TermArg, so a BankField's list is read once it has been evaluated.
    procedure Begin_Field (Op : Opcode; Result : in out Status)
        with Pre => Valid (D, C) and then C.Pending_Top <= Pending_Base (C), Post => Valid (D, C)
    is
        Extent : Code_Span;
        Path   : Text.Name_Path;
        First  : Node_Index := No_Node;
        Second : Node_Index := No_Node;
        Flags  : Word;
    begin
        Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

        if Result = Ok then
            Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);
            Resolve (D, C, Path, First);
        end if;

        if Result = Ok and then Op /= Field_Op then
            Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);
            Resolve (D, C, Path, Second);
        end if;

        if Result /= Ok then
            return;
        end if;

        if Op = Bank_Field_Op then
            Push_Pending
                (C.Pending, C.Started, C.Pending_Top,
                 (Kind => Operator, Op => Bank_Field_Op, Needed => 1, Extent => Extent, Method => First,
                     Partner => Second, others => <>),
                 Result);
            return;
        end if;

        Read_Data (D.Code.Data, C.Span, C.Position, 1, Flags, Result);

        if Result = Ok then
            Declare_Field_List
                (D, C.Slots (C.Frame_Top), Context_Of (C), C.Position, C.Fault,
                 (if Op = Field_Op then Ordinary_Field else Index_Field), First, Second, 0, Flags, Extent, Result);
        end if;
    end Begin_Field;

    Start  : constant Code_Cursor := C.Position;
    Op     : Opcode;
    Next   : Text.Cursor;
    Status : Text.Read_Status;
    Extent : Code_Span;
    Path   : Text.Name_Path;
    Node   : Node_Index;
    Flags  : Word := 0;
    Data   : Word;
    Object : Object_Index;
    --  A Processor's ProcID and PblkLen, or a PowerResource's SystemLevel
    --  (with no third datum).
    First_Datum : Word;
    Third_Datum : Word := 0;
    Done   : Boolean;
    Item   : Value;
    Site     : Declaration_Site;
begin
    if Text.In_Span (C.Position, C.Span) and then D.Code.Data (C.Position) /= 0
      and then Text.Starts_Name (D.Code.Data (C.Position))
    then
        Begin_Term (D, C, Result);
        pragma Assert (Valid (D, C));   --  proof step
        return;
    end if;

    Text.Read_Opcode (D.Code.Data, C.Position, C.Span, Op, Next, Status);

    if Status /= Text.Read then
        Result := AML_Bad_Opcode;
        pragma Assert (Valid (D, C));   --  proof step
        return;
    end if;

    C.Position := Next;

    case Op is
        when If_Op | While_Op =>
            Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

            if Result = Ok then
                Push_Pending
                    (C.Pending, C.Started, C.Pending_Top,
                     (Kind => Operator, Op => Op, Needed => 1, Extent => Extent, Restart => Start,
                         others => <>),
                         Result);
            end if;
            pragma Assert (Valid (D, C));   --  proof step

        when Else_Op =>
            --  The Else of an If whose body ran: skip it.
            Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

            if Result = Ok then
                C.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
            end if;
            pragma Assert (Valid (D, C));   --  proof step

        when Return_Op =>
            Push_Pending
                (C.Pending, C.Started, C.Pending_Top,
                 (Kind => Operator, Op => Return_Op, Needed => 1, others => <>), Result);
            pragma Assert (Valid (D, C));   --  proof step

        when Break_Op =>
            Leave_Loop
                (C.Blocks, C.Loop_Marks, Current_Owner (C), C.Block_Top, Block_Base (C), C.Position, False, Result);
            pragma Assert (Valid (D, C));   --  proof step

        when Continue_Op =>
            Leave_Loop
                (C.Blocks, C.Loop_Marks, Current_Owner (C), C.Block_Top, Block_Base (C), C.Position, True, Result);
            pragma Assert (Valid (D, C));   --  proof step

        when Noop_Op | Break_Point_Op =>
            null;
            pragma Assert (Valid (D, C));   --  proof step

        when Method_Op =>
            Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

            if Result = Ok then
                Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);
            end if;

            if Result = Ok then
                Read_Data (D.Code.Data, C.Span, C.Position, 1, Flags, Result);
            end if;

            if Result /= Ok then
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            --  The body is what follows the flags, up to the method's end.
            if Extent.Last < C.Position - 1 then
                Result := AML_Bad_Opcode;
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            Pool.Create (D.Objects, Method_Kind, Object, Done);

            if not Done then
                Result := No_Memory;
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            Pool.Describe
                (D.Objects, Object,
                 (A => Flags, Code => (First => C.Position, Last => Extent.Last), others => <>));
            Item := (Kind => Method_Kind, Object => Object, others => <>);
            Locate (D, C, Path, Site);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Declare_At (D, C.Slots (C.Frame_Top), Site, Item, Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            C.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
            pragma Assert (Valid (D, C));   --  proof step

        when Scope_Op =>
            Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

            if Result = Ok then
                Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);
            end if;

            if Result = Ok then
                Resolve (D, C, Path, Node);
                Open_Scope (C, Node, Extent, Result);
            end if;
            pragma Assert (Valid (D, C));   --  proof step

        when Device_Op | Thermal_Zone_Op =>
            Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

            if Result = Ok then
                Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);
            end if;

            if Result = Ok then
                Declare_Scope (D, C, (if Op = Device_Op then Device_Kind else Thermal_Zone_Kind), Path, No_Object,
                               Extent, Result);
            end if;
            pragma Assert (Valid (D, C));   --  proof step

        when Processor_Op | Power_Resource_Op =>
            Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

            if Result = Ok then
                Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);
            end if;

            if Result /= Ok then
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            Pool.Create (D.Objects, (if Op = Processor_Op then Processor_Kind else Power_Resource_Kind), Object,
                         Done);

            if not Done then
                Result := No_Memory;
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            --  Processor: ProcID, PblkAddr, PblkLen. PowerResource:
            --  SystemLevel, ResourceOrder.
            Read_Data (D.Code.Data, C.Span, C.Position, 1, First_Datum, Result);
            Read_Data (D.Code.Data, C.Span, C.Position, (if Op = Processor_Op then 4 else 2), Data, Result);

            if Op = Processor_Op then
                Read_Data (D.Code.Data, C.Span, C.Position, 1, Third_Datum, Result);
            end if;

            Pool.Describe (D.Objects, Object, (A => First_Datum, B => Data, C => Third_Datum, others => <>));

            Declare_Scope (D, C, (if Op = Processor_Op then Processor_Kind else Power_Resource_Kind), Path,
                           Object, Extent, Result);
            pragma Assert (Valid (D, C));   --  proof step

        when Field_Op | Index_Field_Op | Bank_Field_Op =>
            Begin_Field (Op, Result);
            pragma Assert (Valid (D, C));   --  proof step

        when others =>
            --  An expression used as a statement.
            C.Position := Start;
            Begin_Term (D, C, Result);
            pragma Assert (Valid (D, C));   --  proof step
    end case;
end Begin_Statement;
