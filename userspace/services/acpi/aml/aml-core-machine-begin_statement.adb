-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Reading statements: control flow and declarations at block level.
-------------------------------------------------------------------------------
pragma Ada_2022;

separate (AML.Core.Machine)
procedure Begin_Statement (M : in out Machine; Result : in out Status) is

    --  Opens a named scope (Device, Processor, ...) over the rest of its
    --  PkgLength extent.
    procedure Open_Scope (M : in out Machine; Node : Node_Index; Extent : Code_Span; Result : in out Status) is
    begin
        if Result /= Ok then
            return;
        end if;

        if Node = No_Node then
            Result := Undefined_Name;
            return;
        end if;

        Push_Block
            (M, (Kind => Scope_Block, Extent => (First => M.Position, Last => Extent.Last), Scope => Node,
                 others => <>),
             Result);
    end Open_Scope;

    --  Declares a payload-free or object-backed named scope and opens it.
    procedure Declare_Scope
        (M      : in out Machine;
         Kind   : Value_Kind;
         Path   : Text.Name_Path;
         Object : Object_Index;
         Extent : Code_Span;
         Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Item : Value := (Kind => Kind, Object => Object, others => <>);
        Node : Node_Index;
    begin
        Declare_Node (M, Path, Item, Node, Result);
        Open_Scope (M, Node, Extent, Result);
    end Declare_Scope;

    Start  : constant Code_Cursor := M.Position;
    Op     : Opcode;
    Next   : Text.Cursor;
    Status : Text.Read_Status;
    Extent : Code_Span;
    Path   : Text.Name_Path;
    Node   : Node_Index;
    Flags  : Word;
    Data   : Word;
    Object : Object_Index;
    Done   : Boolean;
    Item   : Value;
begin
    if Text.In_Span (M.Position, M.Span) and then M.Code.Data (M.Position) /= 0
      and then Text.Starts_Name (M.Code.Data (M.Position))
    then
        Begin_Term (M, Result);
        return;
    end if;

    Text.Read_Opcode (M.Code.Data, M.Position, M.Span, Op, Next, Status);

    if Status /= Text.Read then
        Result := Malformed_AML;
        return;
    end if;

    M.Position := Next;

    case Op is
        when If_Op | While_Op =>
            Read_Package (M, Extent, Result);

            if Result = Ok then
                Push_Pending
                    (M, (Kind => Operator, Op => Op, Needed => 1, Extent => Extent, Restart => Start,
                         others => <>),
                     Result);
            end if;

        when Else_Op =>
            --  The Else of an If whose body ran: skip it.
            Read_Package (M, Extent, Result);

            if Result = Ok then
                M.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
            end if;

        when Return_Op =>
            Push_Pending (M, (Kind => Operator, Op => Return_Op, Needed => 1, others => <>), Result);

        when Break_Op =>
            Leave_Loop (M, False, Result);

        when Continue_Op =>
            Leave_Loop (M, True, Result);

        when Noop_Op | Break_Point_Op =>
            null;

        when Method_Op =>
            Read_Package (M, Extent, Result);

            if Result = Ok then
                Read_Name (M, Path, Result);
            end if;

            if Result = Ok then
                Read_Data (M, 1, Flags, Result);
            end if;

            if Result /= Ok then
                return;
            end if;

            Pool.Create (M.Objects, Method_Kind, Object, Done);

            if not Done then
                Result := Out_Of_Memory;
                return;
            end if;

            M.Objects.Records (Object).A := Flags;
            M.Objects.Records (Object).B := Word (M.Position);
            M.Objects.Records (Object).C := Word (Extent.Last);
            Item := (Kind => Method_Kind, Object => Object, others => <>);
            Declare_Node (M, Path, Item, Node, Result);
            M.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);

        when Scope_Op =>
            Read_Package (M, Extent, Result);

            if Result = Ok then
                Read_Name (M, Path, Result);
            end if;

            if Result = Ok then
                Resolve (M, Path, Node);
                Open_Scope (M, Node, Extent, Result);
            end if;

        when Device_Op | Thermal_Zone_Op =>
            Read_Package (M, Extent, Result);

            if Result = Ok then
                Read_Name (M, Path, Result);
            end if;

            if Result = Ok then
                Declare_Scope (M, (if Op = Device_Op then Device_Kind else Thermal_Zone_Kind), Path, No_Object,
                               Extent, Result);
            end if;

        when Processor_Op | Power_Resource_Op =>
            Read_Package (M, Extent, Result);

            if Result = Ok then
                Read_Name (M, Path, Result);
            end if;

            if Result /= Ok then
                return;
            end if;

            Pool.Create (M.Objects, (if Op = Processor_Op then Processor_Kind else Power_Resource_Kind), Object,
                         Done);

            if not Done then
                Result := Out_Of_Memory;
                return;
            end if;

            --  Processor: ProcID, PblkAddr, PblkLen. PowerResource:
            --  SystemLevel, ResourceOrder.
            Read_Data (M, 1, Data, Result);
            M.Objects.Records (Object).A := Data;
            Read_Data (M, (if Op = Processor_Op then 4 else 2), Data, Result);
            M.Objects.Records (Object).B := Data;

            if Op = Processor_Op then
                Read_Data (M, 1, Data, Result);
                M.Objects.Records (Object).C := Data;
            end if;

            Declare_Scope (M, (if Op = Processor_Op then Processor_Kind else Power_Resource_Kind), Path,
                           Object, Extent, Result);

        when Field_Op | Index_Field_Op | Bank_Field_Op =>
            Result := Unsupported;

        when others =>
            --  An expression used as a statement.
            M.Position := Start;
            Begin_Term (M, Result);
    end case;
end Begin_Statement;
