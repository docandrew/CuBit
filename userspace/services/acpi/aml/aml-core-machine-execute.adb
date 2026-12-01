-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Operator semantics: what each AML operator does once its operands are in.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML_BCD;
with AML.Resource_Rules;

separate (AML.Core.Machine)
procedure Execute (D : in out Data_State; C : in out Execution; Result : in out Status) is

    use type AML_BCD.Conversion_Status;

    Signature_Length : constant := 4;

    --  ACPICA refuses a Stall longer than this many microseconds.
    Stall_Limit : constant := 255;

    function Truth (D : Data_State; On : Boolean) return Value is
        (Integer_Value (if On then Width_Mask (D) else 0));

    --  What the current frame's Local or Arg that Target names holds.
    function Slot_Kind (Target : Value) return Value_Kind is
        (if C.Frame_Top = 0 then Uninitialized
         elsif Target.Kind = Local_Slot and then Target.Number <= Word (Local_Number'Last)
         then C.Slots (C.Frame_Top).Locals (Local_Number (Target.Number)).Kind
         elsif Target.Kind = Arg_Slot and then Target.Number <= Word (Arg_Number'Last)
         then C.Slots (C.Frame_Top).Args (Arg_Number (Target.Number)).Kind
         else Uninitialized);

    --  The top operator's operands, moved out once so the operator's body
    --  works on them and the data without touching the machine's stacks; the
    --  context it may read; and the opcode to record if it is unsupported.
    Ops   : Operand_Values := C.Pending (C.Pending_Top).Operands;
    Ctx   : constant Context := Context_Of (C);
    Fault : Opcode := 0;

    --  Stores to field units are not made while the operator computes but
    --  after, one a step (its storing phase), so that an operator never
    --  writes a region in the middle of its work and a region that waits
    --  never makes it compute twice.
    Kept_Targets   : Store_Values := [others => Uninitialized_Value];
    Kept_Sources   : Store_Values := [others => Uninitialized_Value];
    Kept_Count_Now : Store_Count  := 0;

    --  Keeps a store of Source to Target for the storing phase if Target
    --  reaches a field unit, taking Source's reference (Kept_It) and one of
    --  its own to Target (a reference object Index made, say, outlives the
    --  operator's operands).
    procedure Keep_Store
        (D       : in out Data_State;
         Slots   : Slot_Stack;
         Target  : Value;
         Source  : in out Value;
         Kept_It : out Boolean)
        with Pre  => Data_Valid (D),
             Post => Data_Valid (D) and then (if Kept_It then Source = Uninitialized_Value)
    is
        Held : constant Value := Target;
    begin
        Kept_It := Kept_Count_Now < Max_Stores and then Reaches_Field (D, Slots, Ctx.Frame, Target);

        if Kept_It then
            Pool.Retain (D.Objects.Refs, Held);
            Kept_Count_Now := Kept_Count_Now + 1;
            Kept_Targets (Kept_Count_Now) := Held;
            Kept_Sources (Kept_Count_Now) := Source;
            Source := Uninitialized_Value;
        end if;
    end Keep_Store;

    --  Takes operand I.
    procedure Take_Op (I : Operand_Slot; Item : out Value) is
    begin
        Item := Ops (I);
        Ops (I) := Uninitialized_Value;
    end Take_Op;

    --  Stores a copy of Item to the operand at Slot (a Target), keeping Item
    --  (Fixed: an explicit operator's target, Store_To's).
    procedure Store_Copy
        (D     : in out Data_State;
         Slots : in out Slot_Stack;
         Slot  : Operand_Slot;
         Item  : Value;
         Fixed : Boolean := False)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Target : constant Value := Ops (Slot);
        Copy   : Value := Item;
        Stored : Boolean;
    begin
        if Target.Kind in No_Target | Uninitialized then
            return;
        end if;

        --  The target takes a reference of its own.
        Pool.Retain (D.Objects.Refs, Copy);
        Keep_Store (D, Slots, Target, Copy, Stored);

        if Stored then
            return;
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Store_To (D, Slots, Ctx.Frame, Target, Copy, Result, Fixed => Fixed);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Store_Copy;

    --  How two values order: less, equal or greater.
    subtype Ordering is Integer range -1 .. 1;

    --  Compares two Strings or Buffers bytewise.
    function Compare_Bytes (D : Data_State; Left, Right : Value) return Ordering
        with Pre => Is_Bytes (Left) and then Is_Bytes (Right)
    is
        Left_Length  : constant Natural := Byte_Length (D, Left);
        Right_Length : constant Natural := Byte_Length (D, Right);
        A, B         : Byte;
    begin
        for I in 0 .. Natural'Min (Left_Length, Right_Length) - 1 loop
            exit when I >= Byte_Length (D, Left) or else I >= Byte_Length (D, Right);
            A := Byte_Of (D, Left, I);
            B := Byte_Of (D, Right, I);

            if A /= B then
                return (if A < B then -1 else 1);
            end if;
        end loop;

        return (if Left_Length < Right_Length then -1 elsif Left_Length > Right_Length then 1 else 0);
    end Compare_Bytes;

    --  Orders Left against Right, converting Right to Left's type as AML's
    --  comparisons do (ACPI 6.5, 19.3.5.4): Strings and Buffers bytewise,
    --  everything else as Integers. Right's reference is taken.
    procedure Order_Of
        (D      : in out Data_State;
         Left   : Value;
         Right  : in out Value;
         Order  : out Ordering;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        A, B : Word;
    begin
        Order := 0;

        if Left.Kind in String_Kind | Buffer_Kind then
            Convert (D, Right, Left.Kind, Result);

            if Result = Ok and then Is_Bytes (Left) and then Is_Bytes (Right) then
                Order := Compare_Bytes (D, Left, Right);
            elsif Result = Ok then
                Result := AML_Operand_Type;
            end if;
        else
            To_Integer (D, Left, A, Result);
            To_Integer (D, Right, B, Result);
            Order := (if A < B then -1 elsif A > B then 1 else 0);
        end if;
    end Order_Of;

    --  Match's comparison operators (ACPI 6.5, 19.6.83).
    Match_True          : constant Word := 0;
    Match_Equal         : constant Word := 1;
    Match_Less_Equal    : constant Word := 2;
    Match_Less          : constant Word := 3;
    Match_Greater_Equal : constant Word := 4;
    Match_Greater       : constant Word := 5;

    function Satisfies (Operator : Word; Order : Ordering) return Boolean is
        (case Operator is
            when Match_True          => True,
            when Match_Equal         => Order = 0,
            when Match_Less_Equal    => Order <= 0,
            when Match_Less          => Order < 0,
            when Match_Greater_Equal => Order >= 0,
            when others              => Order > 0);

    --  Whether Element compares as Operator against Object; an element of
    --  another type, or one that cannot convert to Object's type, does not
    --  match. As in ACPICA (AcpiExDoMatch), Object is the left operand, so
    --  the element converts to Object's type, and the order is turned round.
    procedure Element_Matches
        (D        : in out Data_State;
         Element  : Value;
         Operator : Word;
         Object   : Value;
         Matched  : out Boolean)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Copy    : Value := Element;
        Order   : Ordering;
        Outcome : Status := Ok;
    begin
        Matched := Operator = Match_True;

        if Matched or else Element.Kind not in Integer_Kind | String_Kind | Buffer_Kind then
            return;
        end if;

        Pool.Retain (D.Objects.Refs, Copy);
        Order_Of (D, Object, Copy, Order, Outcome);
        Matched := Outcome = Ok and then Satisfies (Operator, -Order);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Copy);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Element_Matches;

    --  The length of a resource template before its end tag (ACPI 6.5,
    --  6.4.2.9), walking and checking its descriptors as ACPICA does
    --  (AcpiUtWalkAmlResources): an empty template has no body; otherwise
    --  each descriptor must be a known type of a valid length that fits.
    End_Tag    : constant Byte := 16#79#;
    Byte_Radix : constant := 256;

    procedure Template_Body (D : Data_State; Item : Value; Length : out Natural; Outcome : out Status)
        with Pre => Is_Bytes (Item)
    is
        package Rules renames AML.Resource_Rules;

        use type Rules.Length_Policy;

        Total     : constant Natural := Byte_Length (D, Item);
        Position  : Natural := 0;
        Remaining : Natural;
        Tag       : Byte;
        Is_Large  : Boolean;
        Name      : Rules.Large_Name;
        Size      : Rules.Payload_Length;
        Header    : Natural;
        Item_Rule : Rules.Rule;
    begin
        Length := 0;
        Outcome := Ok;

        if Total = 0 then
            return;
        elsif Total < Rules.End_Tag_Size then
            Outcome := AML_No_Resource_End_Tag;
            return;
        end if;

        for Step in 1 .. Total loop
            pragma Loop_Invariant (Position < Total);
            Remaining := Total - Position;

            if Remaining < Rules.End_Tag_Size then
                Outcome := AML_Buffer_Length;
                return;
            end if;

            Tag := Byte_Of (D, Item, Position);
            Is_Large := (Tag and Rules.Large_Bit) /= 0;

            if Is_Large then
                if Remaining < Rules.Large_Window then
                    Outcome := AML_Buffer_Length;
                    return;
                end if;

                Header := Rules.Large_Header;
                Name := Natural (Tag and Rules.Large_Name_Mask);
                Item_Rule := Rules.Large_Rules (Name);
                Size := Natural (Byte_Of (D, Item, Position + 1))
                        + Byte_Radix * Natural (Byte_Of (D, Item, Position + 2));
            else
                Header := Rules.Small_Header;
                Name := Natural (Interfaces.Shift_Right (Tag, Rules.Small_Name_Shift));
                Item_Rule := Rules.Small_Rules (Name);
                Size := Natural (Tag and Rules.Small_Length_Mask);
            end if;

            if Item_Rule.Policy = Rules.Reserved then
                Outcome := AML_Invalid_Resource_Type;
                return;
            elsif not Rules.Length_Valid (Item_Rule, Size) then
                Outcome := AML_Bad_Resource_Length;
                return;
            elsif Is_Large and then Name = Rules.Serial_Name
              and then Byte_Of (D, Item, Position + Rules.Serial_Type_Offset)
                         not in Rules.Serial_First_Type .. Rules.Serial_Last_Type
            then
                Outcome := AML_Invalid_Resource_Type;
                return;
            elsif Size > Remaining - Header then
                Outcome := AML_Buffer_Length;
                return;
            elsif not Is_Large and then Name = Rules.End_Tag_Name then
                Length := Position;
                return;
            end if;

            Position := Position + Header + Size;
            exit when Position >= Total;
        end loop;

        Outcome := AML_No_Resource_End_Tag;
    end Template_Body;

    --  Concatenate: the result takes the first operand's type (an Integer
    --  first makes a Buffer of both integers).
    procedure Concatenate (D : in out Data_State; Left, Right : in out Value; Item : out Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Kind        : constant Value_Kind := (if Left.Kind = String_Kind then String_Kind else Buffer_Kind);
        Length      : Natural;
        Left_Bytes  : Pool.Byte_Payload;
        Right_Bytes : Pool.Byte_Payload;
    begin
        Item := Uninitialized_Value;

        if Left.Kind not in Integer_Kind | String_Kind | Buffer_Kind then
            Result := AML_Operand_Type;
            return;
        end if;

        if Left.Kind = Integer_Kind then
            Convert (D, Right, Integer_Kind, Result);
        end if;

        Convert (D, Left, Kind, Result);
        Convert (D, Right, Kind, Result);

        if Result /= Ok or else not Is_Bytes (Left) or else not Is_Bytes (Right)
          or else Byte_Length (D, Right) > Natural'Last - Byte_Length (D, Left)
        then
            Result := (if Result = Ok then No_Memory else Result);
            return;
        end if;

        Left_Bytes := Payload (D, Left);
        Right_Bytes := Payload (D, Right);
        Length := Left_Bytes.Length + Right_Bytes.Length;
        New_Bytes (D, Kind, Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (D, Item) = Length then
            Pool.Copy_Bytes (D.Objects.Bytes.Data, Left_Bytes, 0, Payload (D, Item), 0, Left_Bytes.Length);
            Pool.Copy_Bytes (D.Objects.Bytes.Data, Right_Bytes, 0, Payload (D, Item), Left_Bytes.Length,
                             Right_Bytes.Length);
        end if;
    end Concatenate;

    --  Creates a reference object of Class to Source (whose reference it
    --  takes) at Index.
    procedure New_Reference
        (D      : in out Data_State;
         Class  : Pool.Reference_Class;
         Source : in out Value;
         Index  : Word;
         Item   : out Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Object : Object_Index;
        Done   : Boolean;
    begin
        Item := Uninitialized_Value;
        Pool.Create (D.Objects, Reference_Kind, Object, Done);

        if not Done then
            Result := No_Memory;
            Drop (D, Source);
            return;
        end if;

        Pool.Describe (D.Objects, Object, (Class => Class, Target => Source.Object, A => Index, others => <>));
        Source := Uninitialized_Value;
        Item := (Kind => Reference_Kind, Object => Object, others => <>);
    end New_Reference;

    --  Resolves a String holding an external name path (ACPI 6.5, 5.3; the
    --  form ACPICA's AcpiNsGetNode takes): an optional root prefix '\' or
    --  parent prefixes '^', then segments of at most four characters joined
    --  by '.', each padded with '_'. A lone segment searches outward from
    --  the scope From, as a name in code does; a lone prefix names the node
    --  it reaches. No_Node if malformed (Malformed: a segment of more than
    --  four characters, or an empty one, ACPICA's AE_BAD_PATHNAME) or absent.
    procedure Resolve_String
        (D         : Data_State;
         Item      : Value;
         From      : Node_Index;
         Node      : out Node_Index;
         Malformed : out Boolean)
        with Pre => Is_Bytes (Item)
    is
        Root_Prefix   : constant Byte := Character'Pos ('\');
        Parent_Prefix : constant Byte := Character'Pos ('^');
        Separator     : constant Byte := Character'Pos ('.');
        Pad           : constant Byte := Character'Pos ('_');
        Lower_A       : constant Byte := Character'Pos ('a');
        Lower_Z       : constant Byte := Character'Pos ('z');
        Case_Offset   : constant Byte := Character'Pos ('a') - Character'Pos ('A');
        Segment_Bytes : constant := 4;

        Length   : constant Natural := Byte_Length (D, Item);
        Position : Natural := 0;
        Start    : Node_Index := From;
        Prefixed : Boolean := False;
        Current  : Node_Index;
        Segment  : Name_Segment;
        Taken    : Natural;
        Datum    : Byte;
        Weight   : Name_Segment;   --  where the next character goes: little-endian
        Count    : Natural := 0;
    begin
        Node := No_Node;
        Malformed := False;

        if Length > 0 and then Byte_Of (D, Item, 0) = Root_Prefix then
            Start := Names.Root;
            Prefixed := True;
            Position := 1;
        else
            for Up in 1 .. Length loop
                exit when Position >= Length or else Byte_Of (D, Item, Position) /= Parent_Prefix;

                if Start = No_Node then
                    return;
                end if;

                Start := Names.Parent_Of (D.Space, Start);
                Prefixed := True;
                Position := Position + 1;
            end loop;
        end if;

        Current := Start;

        --  Each segment: up to four name characters, then '.' or the end.
        for Step in 1 .. Length loop
            pragma Loop_Invariant (Count < Step);   --  one segment per step: Count cannot overflow
            exit when Position >= Length or else Current = No_Node;
            Segment := 0;
            Taken := 0;
            Weight := 1;

            for K in 1 .. Segment_Bytes loop
                exit when Position >= Length;
                Datum := Byte_Of (D, Item, Position);
                exit when Datum = Separator;

                --  ACPICA upper-cases a path it is given (AcpiNsBuildInternalName).
                if Datum in Lower_A .. Lower_Z then
                    Datum := Datum - Case_Offset;
                end if;

                Segment := Segment + Name_Segment (Datum) * Weight;
                Weight := Weight * 16#100#;
                Taken := Taken + 1;
                Position := Position + 1;
            end loop;

            --  Five name characters, or an empty segment, is no name.
            if Taken = 0 or else (Position < Length and then Byte_Of (D, Item, Position) /= Separator) then
                Node := No_Node;
                Malformed := True;
                return;
            end if;

            for K in Taken .. Segment_Bytes - 1 loop
                Segment := Segment + Name_Segment (Pad) * Weight;
                Weight := Weight * 16#100#;
            end loop;

            if Position < Length then
                Position := Position + 1;   --  the separator
            end if;

            Count := Count + 1;

            --  A lone, unprefixed segment searches outward; a path walks down.
            if Count = 1 and then not Prefixed and then Position >= Length then
                Current := Names.Search (D.Space, Current, Segment);
            else
                Current := Names.Child (D.Space, Current, Segment);
            end if;
        end loop;

        if Count > 0 then
            Node := Current;
        elsif Prefixed then
            Node := Start;
        end if;
    end Resolve_String;

    --  DerefOf: the value a reference refers to; a String names the object
    --  by path (ACPI 6.5, 19.6.30), resolved from the current scope.
    procedure Dereference
        (D      : in out Data_State;
         Slots  : Slot_Stack;
         Ref    : Value;
         Item   : out Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Object : constant Object_Index := Ref.Object;
        Target : Object_Index;
        Index  : Natural;
        Held      : Value;
        Named     : Node_Index;
        Malformed : Boolean;
    begin
        Item := Uninitialized_Value;

        if Ref.Kind = String_Kind and then Is_Bytes (Ref) then
            Resolve_String (D, Ref, Ctx.Scope, Named, Malformed);

            if Named = No_Node then
                Result := (if Malformed then Bad_Pathname else Not_Found);
            else
                Read_Node (D, Named, Item, Result);
            end if;

            return;
        end if;

        if Ref.Kind /= Reference_Kind then
            Result := AML_Operand_Type;
            return;
        end if;

        if Object = No_Object then
            if Node_Of (D, Ref) = No_Node then
                Result := AML_Operand_Type;
            else
                Read_Node (D, Node_Of (D, Ref), Item, Result);
            end if;

            return;
        end if;

        Target := D.Objects.Records (Object).Target;
        Index := (if D.Objects.Records (Object).A <= Word (Natural'Last)
                  then Natural (D.Objects.Records (Object).A) else Natural'Last);

        case D.Objects.Records (Object).Class is
            when Pool.Element_Reference =>
                if Target = No_Object or else Index >= Pool.Element_Count (D.Objects, Target) then
                    Result := AML_Package_Limit;
                    return;
                end if;

                Held := Pool.Element_At (D.Objects, Target, Index);

                if Held.Kind = Uninitialized then
                    Result := AML_Uninitialized_Element;
                elsif Is_Kept_Name (Held) then
                    --  A name kept in a package: its object, unless the node
                    --  it named is gone.
                    declare
                        Kept : constant Node_Index := Node_Of (D, Held);
                    begin
                        if Kept = No_Node then
                            Result := AML_Operand_Type;
                        else
                            Read_Node (D, Kept, Item, Result);
                        end if;
                    end;
                else
                    Item := Held;
                    Pool.Retain (D.Objects.Refs, Item);
                end if;

            when Pool.Byte_Reference =>
                if Target = No_Object or else Index >= Pool.Byte_Length (D.Objects, Target) then
                    Result := AML_Buffer_Limit;
                else
                    Item := Integer_Value
                        (Word (Pool.Byte_At (D.Objects.Bytes.Data, D.Objects.Records (Target).Bytes, Index)));
                end if;

            when Pool.Named_Reference =>
                if D.Objects.Records (Object).N1 = No_Node then
                    Result := AML_Operand_Type;
                else
                    Read_Node (D, D.Objects.Records (Object).N1, Item, Result);
                end if;

            when Pool.Slot_Reference =>
                Read_Slot (D, Slots, Object, Item, Result);
        end case;
    end Dereference;

    --  ObjectType (ACPI 6.5, 19.6.97) of an operand: the type of the object
    --  it finally names, following aliases and references as ACPICA does
    --  (AcpiExResolveMultiple). An Index into a Buffer or String is a Buffer
    --  Field; an empty package element, a scope and anything unknown are 0.
    procedure Type_Of (D : Data_State; Slots : Slot_Stack; Frame : Frame_Index; Target : Value; Code : out Word)
        with Pre => Data_Valid (D)
    is
        Item   : Value := Uninitialized_Value;
        Ref    : Object_Index;
        Holder : Object_Index;
        Index  : Word;
    begin
        Code := 0;

        case Target.Kind is
            when Name_Target =>
                if Node_Of (D, Target) /= No_Node then
                    Item := Names.Value_Of (D.Space, Node_Of (D, Target));
                end if;

            when Local_Slot =>
                if Frame > 0 and then Target.Number <= Word (Local_Number'Last) then
                    Item := Slots (Frame).Locals (Local_Number (Target.Number));
                end if;

            when Arg_Slot =>
                if Frame > 0 and then Target.Number <= Word (Arg_Number'Last) then
                    Item := Slots (Frame).Args (Arg_Number (Target.Number));
                end if;

            when others =>
                Item := Target;
        end case;

        --  References and aliases chain; each step names a different object
        --  or node, so the walk ends within the pool's and namespace's size.
        for Step in 1 .. Object_Count + Node_Count loop
            exit when Item.Kind not in Alias_Kind | Reference_Kind;

            if Item.Kind = Alias_Kind or else Item.Object = No_Object then
                exit when Node_Of (D, Item) = No_Node;
                Item := Names.Value_Of (D.Space, Node_Of (D, Item));
            else
                Ref := Item.Object;

                case D.Objects.Records (Ref).Class is
                    when Pool.Named_Reference =>
                        exit when D.Objects.Records (Ref).N1 = No_Node;
                        Item := Names.Value_Of (D.Space, D.Objects.Records (Ref).N1);

                    when Pool.Slot_Reference =>
                        declare
                            Live     : Boolean;
                            Frame_Of : Frame_Index;
                            Is_Arg   : Boolean;
                            Arg      : Arg_Number;
                            Local    : Local_Number;
                        begin
                            Locate_Slot (D, Slots, Ref, Live, Frame_Of, Is_Arg, Arg, Local);

                            if not Live then
                                return;
                            end if;

                            Item := (if Is_Arg then Slots (Frame_Of).Args (Arg)
                                     else Slots (Frame_Of).Locals (Local));
                        end;

                    when Pool.Element_Reference =>
                        Holder := D.Objects.Records (Ref).Target;
                        Index := D.Objects.Records (Ref).A;

                        if Holder = No_Object then
                            return;
                        end if;

                        declare
                            Count : constant Natural := Pool.Element_Count (D.Objects, Holder);
                        begin
                            if Count = 0 or else Index >= Word (Count) then
                                return;
                            end if;

                            Item := Pool.Element_At (D.Objects, Holder, Clamp (Index, Count - 1));
                        end;

                    when Pool.Byte_Reference =>
                        Code := Object_Type_Code (Buffer_Field_Kind);
                        return;
                end case;
            end if;
        end loop;

        if Item.Kind not in Scope_Kind | Alias_Kind | Reference_Kind and then Item.Kind in Object_Type_Kind then
            Code := Object_Type_Code (Item.Kind);
        end if;
    end Type_Of;

    --  A Buffer for Buffer (Size) {bytes}: the larger of Size and the
    --  initializer, zero-filled, then the initializer copied in.
    procedure Build_Buffer
        (D        : in out Data_State;
         Position : in out Code_Cursor;
         Size     : Word;
         Extent   : Code_Span;
         Item     : out Value;
         Result   : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        --  The initializer: what is left of the package after the size.
        Given  : constant Natural :=
            (if Position <= Extent.Last then Extent.Last - Position + 1 else 0);
        Length : Natural;
    begin
        Item := Uninitialized_Value;

        if Size > Word (Natural'Last) then
            Result := No_Memory;
            return;
        end if;

        Length := Natural'Max (Natural (Size), Given);
        New_Bytes (D, Buffer_Kind, Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Given <= Byte_Length (D, Item) then
            Copy_Code (D.Objects.Bytes.Data, Payload (D, Item), D.Code.Data, Position, Given);
        end if;

        Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
    end Build_Buffer;

    --  Declares a buffer field over Buffer at bit First, Count bits long.
    --  Whole marks a field made by CreateField, which always reads as a
    --  Buffer (ACPICA's IsCreateField); the sized forms read as Integers
    --  when they fit.
    procedure Create_Field
        (D      : in out Data_State;
         Slots  : in out Frame_Slots;
         Site   : Declaration_Site;
         Buffer : in out Value;
         First  : Word;
         Count  : Word;
         Whole  : Boolean;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Object : Object_Index;
        Done   : Boolean;
        Item   : Value;
    begin
        if Buffer.Kind /= Buffer_Kind or else Buffer.Object = No_Object then
            Result := AML_Operand_Type;
            Drop (D, Buffer);
            return;
        end if;

        if Count = 0 or else First > Word (Natural'Last) or else Count > Word (Natural'Last) - First
          or else First + Count > Word (Byte_Length (D, Buffer)) * Bits_Per_Byte
        then
            Result := AML_Buffer_Limit;
            Drop (D, Buffer);
            return;
        end if;

        Pool.Create (D.Objects, Buffer_Field_Kind, Object, Done);

        if not Done then
            Result := No_Memory;
            Drop (D, Buffer);
            return;
        end if;

        Pool.Describe
            (D.Objects, Object,
             (Target => Buffer.Object, A => First, B => Count, C => (if Whole then Whole_Buffer_Field else 0),
              others => <>));
        Buffer := Uninitialized_Value;
        Item := (Kind => Buffer_Field_Kind, Object => Object, others => <>);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Declare_At (D, Slots, Site, Item, Result);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Create_Field;

    --  Declares a region object of Space at Base, Length bytes long.
    procedure Declare_Region
        (D            : in out Data_State;
         Slots        : in out Frame_Slots;
         Site         : Declaration_Site;
         Space        : Byte;
         Base, Length : Word;
         Result       : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Object : Object_Index;
        Done   : Boolean;
        Item   : Value;
    begin
        Pool.Create (D.Objects, Region_Kind, Object, Done);

        if not Done then
            Result := No_Memory;
            return;
        end if;

        Pool.Describe (D.Objects, Object, (A => Word (Space), B => Base, C => Length, others => <>));
        Item := (Kind => Region_Kind, Object => Object, others => <>);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Declare_At (D, Slots, Site, Item, Result);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Declare_Region;

    OEM_ID_Size       : constant := 6;
    OEM_Table_ID_Size : constant := 8;
    OEM_ID_Offset     : constant := 10;
    OEM_Table_Offset  : constant := 16;

    --  Where an ID lies in a table's header, and how long it is.
    subtype Header_Offset is Natural range 1 .. Header_Bytes;
    subtype ID_Size       is Natural range 1 .. OEM_Table_ID_Size;

    --  The byte of Item at Offset, or 0 past its end (the C string's NUL).
    function Text_Byte (D : Data_State; Item : Value; Offset : Natural) return Byte is
        (if Is_Bytes (Item) and then Offset < Byte_Length (D, Item) then Byte_Of (D, Item, Offset) else 0)
        with Pre => Data_Valid (D);

    --  Whether the table's header field at Offset, Size bytes, is ID (an
    --  empty ID matches any).
    function Matches (D : Data_State; Start : Word; Offset : Header_Offset; Size : ID_Size; ID : Value)
        return Boolean
    is
        (Byte_Length (D, ID) = 0
         or else (Offset + Size <= Code_Bytes
                  and then Start in 1 .. Word (Code_Bytes - (Offset + Size))
                  and then (for all I in 0 .. Size - 1 =>
                                D.Code.Data (Clamp (Start, Code_Bytes - (Offset + Size)) + Offset + I)
                                = Text_Byte (D, ID, I))))
        with Pre => Data_Valid (D) and then Is_Bytes (ID);

    --  The oldest installed table with this signature, OEM ID and OEM table
    --  ID (an empty ID matching any), as ACPICA's AcpiTbFindTable searches
    --  its table list in order; No_Object if none. The texts are Strings.
    function Find_Table (D : Data_State; Signature, OEM, OEM_Table : Value) return Object_Index
        with Pre => Data_Valid (D) and then Is_Bytes (Signature) and then Is_Bytes (OEM)
                    and then Is_Bytes (OEM_Table)
    is
        Wanted : constant Word :=
            Word (Text_Byte (D, Signature, 0)) or Interfaces.Shift_Left (Word (Text_Byte (D, Signature, 1)), 8)
            or Interfaces.Shift_Left (Word (Text_Byte (D, Signature, 2)), 16)
            or Interfaces.Shift_Left (Word (Text_Byte (D, Signature, 3)), 24);
        Table  : Object_Index := D.Tables;
        Found  : Object_Index := No_Object;
    begin
        --  The list is newest first: the last match is the oldest.
        for Step in 1 .. Object_Count loop
            exit when Table = No_Object;

            if D.Objects.Records (Table).A = Wanted
              and then Matches (D, D.Objects.Records (Table).B, OEM_ID_Offset, OEM_ID_Size, OEM)
              and then Matches (D, D.Objects.Records (Table).B, OEM_Table_Offset, OEM_Table_ID_Size, OEM_Table)
            then
                Found := Table;
            end if;

            Table := D.Objects.Records (Table).Target;
        end loop;

        return Found;
    end Find_Table;

    --  DataTableRegion: the installed table Find_Table finds, as a region
    --  over its bytes (ACPICA's AcpiExCreateTableRegion; AE_NOT_FOUND if
    --  none, AE_AML_STRING_LIMIT for an ID too long).
    procedure Declare_Table_Region
        (D         : in out Data_State;
         Slots     : in out Frame_Slots;
         Site      : Declaration_Site;
         Signature : Value;
         OEM       : Value;
         OEM_Table : Value;
         Result    : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Table : Object_Index;
    begin
        if not Is_Bytes (Signature) or else not Is_Bytes (OEM) or else not Is_Bytes (OEM_Table)
          or else Byte_Length (D, Signature) /= Signature_Length
        then
            Result := AML_Operand_Type;
            return;
        end if;

        if Byte_Length (D, OEM) > OEM_ID_Size or else Byte_Length (D, OEM_Table) > OEM_Table_ID_Size then
            Result := AML_String_Limit;
            return;
        end if;

        Table := Find_Table (D, Signature, OEM, OEM_Table);

        if Table = No_Object then
            Result := Not_Found;
            return;
        end if;

        Declare_Region
            (D, Slots, Site, Data_Table_Space, D.Objects.Records (Table).B, D.Objects.Records (Table).C, Result);
    end Declare_Table_Region;

    Op       : constant Opcode := C.Pending (C.Pending_Top).Op;
    Extent   : constant Code_Span := C.Pending (C.Pending_Top).Extent;
    Restart  : constant Code_Cursor := C.Pending (C.Pending_Top).Restart;
    A, B, Third  : Value := Uninitialized_Value;
    Item     : Value := Uninitialized_Value;
    Left     : Word;
    Object   : Object_Index;
    Produces : Boolean := True;   --  whether the operator yields a value

    Else_Extent : Code_Span;
    --  Integer arithmetic and bitwise operators; Divide stores remainder and quotient.
    procedure Do_Arithmetic (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D)
                     and then Op in Add_Op | Subtract_Op | Multiply_Op | Shift_Left_Op | Shift_Right_Op | And_Op |
                        NAnd_Op | Or_Op | NOr_Op | XOr_Op | Mod_Op | Divide_Op,
             Post => Data_Valid (D)
    is
        Left  : Word;
        Right : Word;
    begin
        Take_Op (1, A);
        Take_Op (2, B);
        To_Integer (D, A, Left, Result);
        To_Integer (D, B, Right, Result);

        if Result = Ok and then Op in Divide_Op | Mod_Op and then Right = 0 then
            Result := AML_Divide_By_Zero;
        end if;

        if Result = Ok then
            if Op = Divide_Op then
                --  Divide (Dividend, Divisor, Remainder, Result).
                Item := Integer_Value
                    (AML_Integers.Apply (Byte (Mod_Op), Left, Right, Decode_Width (D)));
                Store_Copy (D, Slots, 3, Item);
                Item := Integer_Value
                    (AML_Integers.Apply (Byte (Divide_Op), Left, Right, Decode_Width (D)));
                Store_Copy (D, Slots, 4, Item);
            else
                Item := Integer_Value (AML_Integers.Apply (Byte (Op), Left, Right, Decode_Width (D)));
                Store_Copy (D, Slots, 3, Item);
            end if;
        end if;
    end Do_Arithmetic;

    --  CopyObject (Source, Destination): a deep copy, replacing the target's type.
    procedure Do_Copy_Object (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Copy_Object_Op,
             Post => Data_Valid (D)
    is
        Stored : Boolean;
    begin
        Take_Op (1, A);
        Item := A;
        Pool.Retain (D.Objects.Refs, Item);
        B := Ops (2);
        Keep_Store (D, Slots, B, A, Stored);

        if Stored then
            return;
        elsif B.Kind = Name_Target and then Node_Of (D, B) /= No_Node then
            --  No conversion: the target takes the source's type, except a
            --  field or buffer field, which is written through (ACPICA's
            --  AcpiExStoreObjectToNode).
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Store_Unconverted (D, Node_Of (D, B), A, False, Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        else
            Store_To (D, Slots, Ctx.Frame, B, A, Result, Checked => False);
        end if;
    end Do_Copy_Object;

    --  LAnd, LOr, LNot on integer operands.
    procedure Do_Logical (Op : Opcode; D : Data_State)
        with Pre => Op in LAnd_Op | LOr_Op | LNot_Op
    is
        Left  : Word;
        Right : Word := 0;
    begin
        Take_Op (1, A);
        To_Integer (D, A, Left, Result);

        if Op /= LNot_Op then
            Take_Op (2, B);
            To_Integer (D, B, Right, Result);
        end if;

        Item := Truth (D, (case Op is
                              when LAnd_Op => Left /= 0 and then Right /= 0,
                              when LOr_Op => Left /= 0 or else Right /= 0,
                              when others => Left = 0));
    end Do_Logical;

    --  SizeOf (ACPI 6.5, 19.6.125) of what its operand finally names, as
    --  ACPICA's AcpiExResolveMultiple finds it: through references to the
    --  object at the end of the chain. Only an Integer (its width in bytes),
    --  String, Buffer or Package has a size; a field unit, buffer field or
    --  byte of a Buffer is AE_AML_OPERAND_TYPE, and is not read.
    procedure Do_Size_Of (Op : Opcode; D : in out Data_State; Slots : Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Size_Of_Op,
             Post => Data_Valid (D)
    is
        Integer_Code : constant Word := Object_Type_Code (Integer_Kind);
        Package_Code : constant Word := Object_Type_Code (Package_Kind);
        Code         : Word;
        Next         : Value;
    begin
        Type_Of (D, Slots, Ctx.Frame, Ops (1), Code);

        if Code not in Integer_Code .. Package_Code then
            --  An uninitialized Local or Arg is reported as such.
            if Ops (1).Kind in Local_Slot | Arg_Slot then
                Read_Target (D, Slots, Ctx.Frame, Ops (1), A, Result);
            end if;

            if Result = Ok then
                Result := AML_Operand_Type;
            end if;

            return;
        end if;

        Read_Target (D, Slots, Ctx.Frame, Ops (1), A, Result);

        for Step in 1 .. Object_Count loop
            pragma Loop_Invariant (Data_Valid (D));
            exit when Result /= Ok or else A.Kind /= Reference_Kind;
            Dereference (D, Slots, A, Next, Result);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, A);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            A := Next;
        end loop;

        if Result /= Ok then
            return;
        elsif Is_Bytes (A) then
            Item := Integer_Value (Word (Byte_Length (D, A)));
        elsif A.Kind = Package_Kind then
            Item := Integer_Value (Word (Element_Count (D, A)));
        elsif A.Kind = Integer_Kind then
            Item := Integer_Value (Word (Width_Bits (D) / Bits_Per_Byte));
        else
            Result := AML_Operand_Type;
        end if;
    end Do_Size_Of;

    --  Index (Source, Index, Result): a reference to one byte or element.
    procedure Do_Index (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Index_Op,
             Post => Data_Valid (D)
    is
        Right  : Word;
    begin
        Take_Op (1, A);
        Take_Op (2, B);
        To_Integer (D, B, Right, Result);

        if Result = Ok then
            if Is_Bytes (A) and then Right < Word (Byte_Length (D, A)) then
                New_Reference (D, Pool.Byte_Reference, A, Right, Item, Result);
            elsif A.Kind = Package_Kind and then A.Object /= No_Object
              and then Right < Word (Element_Count (D, A))
            then
                New_Reference (D, Pool.Element_Reference, A, Right, Item, Result);
            elsif Is_Bytes (A) or else A.Kind = Package_Kind then
                --  Past the end: ACPICA names the limit by the source's type.
                Result := (case A.Kind is
                              when Package_Kind => AML_Package_Limit,
                              when String_Kind => AML_String_Limit,
                              when others => AML_Buffer_Limit);
            else
                Result := AML_Operand_Type;
            end if;
        end if;

        Store_Copy (D, Slots, 3, Item);
    end Do_Index;

    --  RefOf and CondRefOf: a reference to a named object, Local or Arg.
    procedure Do_Ref_Of (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Ref_Of_Op | Cond_Ref_Of_Op,
             Post => Data_Valid (D)
    is
        Object : Object_Index;
        Done   : Boolean;
    begin
        A := Ops (1);

        case A.Kind is
            when Name_Target =>
                Item := (Named (D, Reference_Kind, Node_Of (D, A)) with delta Number => Ref_Of_Marker);

            when Reference_Kind =>
                Item := A;
                Pool.Retain (D.Objects.Refs, Item);

            when No_Target =>
                Item := Uninitialized_Value;

            when Local_Slot | Arg_Slot =>
                --  RefOf (LocalX/ArgX): a reference to the Local or Arg itself,
                --  initialized or not, in this call (ACPICA's method data node).
                if not Ctx.In_Method
                  or else A.Number > Word (if A.Kind = Local_Slot then Local_Number'Last else Arg_Number'Last)
                then
                    Result := AML_Operand_Type;
                else
                    Pool.Create (D.Objects, Reference_Kind, Object, Done);

                    if Done then
                        Pool.Describe
                            (D.Objects, Object,
                             (Class  => Pool.Slot_Reference,
                              A      => (if A.Kind = Arg_Slot then Arg_Slot_Base + A.Number else A.Number),
                              B      => Word (Ctx.Frame),
                              C      => Word (Slots (Ctx.Frame).Owner),
                              others => <>));
                        Item := (Kind => Reference_Kind, Object => Object, others => <>);
                    else
                        Result := No_Memory;
                    end if;
                end if;

            when others =>
                Result := Not_Implemented;
                Fault := Op;
        end case;

        A := Uninitialized_Value;

        if Op = Cond_Ref_Of_Op then
            Store_Copy (D, Slots, 2, Item);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            Item := Truth (D, Ops (1).Kind /= No_Target);
        end if;
    end Do_Ref_Of;

    --  ToHexString and ToDecimalString.
    procedure Do_Format_Integer (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D)
                     and then Op in To_Hex_String_Op | To_Decimal_String_Op,
             Post => Data_Valid (D)
    is
    begin
        Take_Op (1, A);

        case A.Kind is
            when Integer_Kind =>
                if Op = To_Hex_String_Op then
                    Formats.Hex_Integer (D, A.Number, Item, Result);
                else
                    Formats.Decimal_Integer (D, A.Number, Item, Result);
                end if;

            when String_Kind =>
                Item := A;
                A := Uninitialized_Value;

            when Buffer_Kind =>
                if not Is_Bytes (A) then
                    Result := AML_Operand_Type;
                elsif Op = To_Hex_String_Op then
                    Formats.Hex_Buffer (D, A, Character'Pos (','), Item, Result);
                else
                    Formats.Decimal_Buffer (D, A, Item, Result);
                end if;

            when others =>
                Result := AML_Operand_Type;
        end case;

        Store_Copy (D, Slots, 2, Item, Fixed => True);
    end Do_Format_Integer;

    --  ToString (Buffer, Length).
    procedure Do_To_String (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in To_String_Op,
             Post => Data_Valid (D)
    is
        Right : Word;
    begin
        --  ToString (Source, Length, Result); Ones means no limit.
        Take_Op (1, A);
        Take_Op (2, B);
        Convert (D, A, Buffer_Kind, Result);
        To_Integer (D, B, Right, Result);

        if Result = Ok and then Is_Bytes (A) then
            Formats.Buffer_Text (D, A, Right, Item, Result);
        end if;

        Store_Copy (D, Slots, 3, Item, Fixed => True);
    end Do_To_String;

    --  Mid (Source, Index, Length, Result).
    procedure Do_Mid (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Mid_Op,
             Post => Data_Valid (D)
    is
        Left  : Word;
        Right : Word;
    begin
        --  Mid (Source, Index, Length, Result).
        Take_Op (1, A);
        Take_Op (2, B);
        Take_Op (3, Third);

        if A.Kind = Integer_Kind then
            Convert (D, A, Buffer_Kind, Result);
        end if;

        To_Integer (D, B, Left, Result);
        To_Integer (D, Third, Right, Result);

        if Result = Ok and then Is_Bytes (A) then
            Formats.Middle (D, A, Left, Right, Item, Result);
        elsif Result = Ok then
            Result := AML_Operand_Type;
        end if;

        Store_Copy (D, Slots, 4, Item);
    end Do_Mid;

    --  FromBCD and ToBCD.
    procedure Do_BCD (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in From_BCD_Op | To_BCD_Op,
             Post => Data_Valid (D)
    is
        Left : Word;
    begin
        Take_Op (1, A);
        To_Integer (D, A, Left, Result);

        if Result = Ok then
            declare
                Converted : constant AML_BCD.Result :=
                    (if Op = From_BCD_Op then AML_BCD.From_BCD (Left, Decode_Width (D))
                     else AML_BCD.To_BCD (Left, Decode_Width (D)));
            begin
                if Converted.Status = AML_BCD.Converted then
                    Item := Integer_Value (Converted.Value);
                else
                    Result := AML_Numeric_Overflow;
                end if;
            end;
        end if;

        Store_Copy (D, Slots, 2, Item, Fixed => True);
    end Do_BCD;

    --  Match (Package, Op1, Value1, Op2, Value2, Start): the first matching element.
    procedure Do_Match (Op : Opcode; D : in out Data_State)
        with Pre  => Data_Valid (D) and then Op in Match_Op,
             Post => Data_Valid (D)
    is
        Left   : Word;
        Right  : Word;
    begin
        --  Match (Package, Op1, Object1, Op2, Object2, StartIndex).
        Take_Op (1, A);
        Take_Op (3, B);
        Take_Op (5, Third);
        Left := Ops (2).Number;
        Right := Ops (4).Number;
        Item := Integer_Value (Width_Mask (D));

        declare
            Start_Value : Value;
            Start       : Word;
            Count       : Natural;
        begin
            Take_Op (6, Start_Value);
            To_Integer (D, Start_Value, Start, Result);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Start_Value);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            if A.Kind /= Package_Kind or else A.Object = No_Object then
                Result := AML_Operand_Type;
            elsif Left > Match_Greater or else Right > Match_Greater then
                Result := AML_Operand_Type;
            elsif Result = Ok and then Start >= Word (Element_Count (D, A)) then
                Result := AML_Package_Limit;   --  as ACPICA: the start lies past the package
            elsif Result = Ok then
                Count := Element_Count (D, A);

                for I in Natural (Start) .. Count - 1 loop
                    pragma Loop_Invariant (Data_Valid (D));
                    exit when A.Object = No_Object or else I >= Pool.Element_Count (D.Objects, A.Object);

                    declare
                        Element       : constant Value := Pool.Element_At (D.Objects, A.Object, I);
                        First, Second : Boolean;
                    begin
                        Element_Matches (D, Element, Left, B, First);
                        Element_Matches (D, Element, Right, Third, Second);

                        if First and then Second then
                            Item := Integer_Value (Word (I));
                            exit;
                        end if;
                    end;
                end loop;
            end if;
        end;
    end Do_Match;

    --  ConcatenateResTemplate: two resource templates joined with one end tag.
    procedure Do_Concat_Res (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Concat_Res_Op,
             Post => Data_Valid (D)
    is
    begin
        --  ConcatenateResTemplate (Source1, Source2, Result): both bodies,
        --  then one end tag with a zero checksum.
        Take_Op (1, A);
        Take_Op (2, B);
        Convert (D, A, Buffer_Kind, Result);
        Convert (D, B, Buffer_Kind, Result);

        if Result = Ok and then Is_Bytes (A) and then Is_Bytes (B) then
            declare
                First_Length, Second_Length : Natural;
                Second_Outcome : Status;
                First_Bytes  : constant Pool.Byte_Payload := Payload (D, A);
                Second_Bytes : constant Pool.Byte_Payload := Payload (D, B);
            begin
                Template_Body (D, A, First_Length, Result);

                if Result = Ok then
                    Template_Body (D, B, Second_Length, Second_Outcome);
                    Result := Second_Outcome;
                else
                    Second_Length := 0;
                end if;

                if Result /= Ok then
                    null;
                elsif First_Length > Natural'Last - Second_Length - 2 then
                    Result := No_Memory;
                else
                    New_Bytes (D, Buffer_Kind, First_Length + Second_Length + 2, Item, Result);

                    if Result = Ok and then Is_Bytes (Item)
                      and then Byte_Length (D, Item) = First_Length + Second_Length + 2
                      and then First_Length <= First_Bytes.Length and then Second_Length <= Second_Bytes.Length
                    then
                        declare
                            Joined : constant Pool.Byte_Payload := Payload (D, Item);
                            Bytes  : AML.Core.Machine.Pool.Heap.Byte_Arena renames D.Objects.Bytes.Data;
                        begin
                            Pool.Copy_Bytes (Bytes, First_Bytes, 0, Joined, 0, First_Length);
                            Pool.Copy_Bytes (Bytes, Second_Bytes, 0, Joined, First_Length, Second_Length);
                            Pool.Set_Byte (Bytes, Joined, First_Length + Second_Length, End_Tag);
                            Pool.Set_Byte (Bytes, Joined, First_Length + Second_Length + 1, 0);
                        end;
                    end if;
                end if;
            end;
        elsif Result = Ok then
            Result := AML_Operand_Type;
        end if;

        Store_Copy (D, Slots, 3, Item);
    end Do_Concat_Res;

    --  Alias (Source, Name).
    procedure Do_Alias (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Alias_Op,
             Post => Data_Valid (D)
    is
        Site : Declaration_Site;
        Path : Text.Name_Path;
        Node : Node_Index;
    begin
        Path_Of (D, Ctx, Ops (1), Path, Result);

        if Result = Ok then
            Resolve (D, Ctx, Path, Node);

            if Node = No_Node then
                Result := Not_Found;
            else
                Path_Of (D, Ctx, Ops (2), Path, Result);
                A := Named (D, Alias_Kind, Node);
                Locate (D, Ctx, Path, Site);
                Declare_At (D, Slots (Ctx.Frame), Site, A, Result);
            end if;
        end if;

        Produces := False;
    end Do_Alias;

    --  Mutex and Event declarations.
    procedure Do_Sync_Object (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Mutex_Op | Event_Op,
             Post => Data_Valid (D)
    is
        Site : Declaration_Site;
        Path   : Text.Name_Path;
        Object : Object_Index;
        Done   : Boolean;
    begin
        Path_Of (D, Ctx, Ops (1), Path, Result);
        Pool.Create (D.Objects, (if Op = Mutex_Op then Mutex_Kind else Event_Kind), Object, Done);

        if not Done then
            Result := No_Memory;
        elsif Result = Ok then
            --  Mutex: A = sync level.
            if Op = Mutex_Op then
                Pool.Describe
                    (D.Objects, Object, (A => Ops (2).Number, others => <>));
            end if;

            A := (Kind => (if Op = Mutex_Op then Mutex_Kind else Event_Kind), Object => Object, others => <>);
            Locate (D, Ctx, Path, Site);
            Declare_At (D, Slots (Ctx.Frame), Site, A, Result);
        end if;

        Produces := False;
    end Do_Sync_Object;

    --  OperationRegion (Name, Space, Offset, Length).
    --  OperationRegion; Scope and Space: a region declared in a method, its
    --  scope and space (for its _REG), else Scope is No_Node.
    procedure Do_Region
        (Op    : Opcode;
         D     : in out Data_State;
         Slots : in out Slot_Stack;
         Scope : out Node_Index;
         Space : out Byte)
        with Pre  => Data_Valid (D) and then Op in Region_Op,
             Post => Data_Valid (D)
    is
        Site : Declaration_Site;
        Left  : Word;
        Right : Word;
        Path  : Text.Name_Path;
    begin
        Scope := No_Node;
        Space := 0;

        --  OperationRegion (Name, Space, Offset, Length).
        Path_Of (D, Ctx, Ops (1), Path, Result);
        Take_Op (3, A);
        Take_Op (4, B);
        To_Integer (D, A, Left, Result);
        To_Integer (D, B, Right, Result);

        if Result = Ok then
            Locate (D, Ctx, Path, Site);
            Declare_Region
                (D, Slots (Ctx.Frame), Site, Byte (Ops (2).Number and 16#FF#),
                 Left, Right, Result);
            Scope := (if Site.In_Method then Site.Parent else No_Node);
            Space := Byte (Ops (2).Number and 16#FF#);
        end if;

        Produces := False;
    end Do_Region;

    --  BankField, once its BankValue has been evaluated: declares the field list.
    procedure Do_Bank_Field (Op : Opcode)
        with Pre  => Valid (D, C) and then C.Pending_Top > Pending_Base (C) and then Op in Bank_Field_Op,
             Post => Valid (D, C) and then C.Pending_Top > Pending_Base (C)
    is
        Left  : Word;
        Right : Word := 0;
    begin
        Take_Op (1, A);
        To_Integer (D, A, Left, Result);

        if Result = Ok then
            Read_Data (D.Code.Data, C.Span, C.Position, 1, Right, Result);
        end if;

        if Result = Ok then
            Declare_Field_List
                (D, C.Slots (C.Frame_Top), Ctx, C.Position, Fault, Bank_Field, C.Pending (C.Pending_Top).Method,
                 C.Pending (C.Pending_Top).Partner, Left, Right, Extent, Result);
        end if;

        --  A failed BankField's field list is skipped, as a Buffer's data is.
        if Result /= Ok then
            C.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
        end if;

        Produces := False;
    end Do_Bank_Field;

    --  Not, Find_Set_Left, Find_Set_Right.
    procedure Do_Not (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Not_Op | Find_Set_Left_Op | Find_Set_Right_Op,
             Post => Data_Valid (D)
    is
        Left  : Word;
    begin
        Take_Op (1, A);
        To_Integer (D, A, Left, Result);

        if Result = Ok then
            --  AML_Integers takes a unary operator's operand as Right.
            Item := Integer_Value (AML_Integers.Apply (Byte (Op), 0, Left, Decode_Width (D)));
            Store_Copy (D, Slots, 2, Item);
        end if;
    end Do_Not;

    --  Increment, Decrement.
    procedure Do_Increment (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Increment_Op | Decrement_Op,
             Post => Data_Valid (D)
    is
        Left : Word;
    begin
        B := Ops (1);
        Read_Target (D, Slots, Ctx.Frame, B, A, Result);
        B := Uninitialized_Value;

        if Result = Ok then
            To_Integer (D, A, Left, Result);

            if Result = Ok then
                Item := Integer_Value
                    ((if Op = Increment_Op then Left + 1 else Left - 1) and Width_Mask (D));
                Store_Copy (D, Slots, 1, Item);
            end if;
        end if;
    end Do_Increment;

    --  Store. Its source must be data or a reference (ACPICA's
    --  ARGI_DATAREFOBJ): a Device, Event, Mutex, OperationRegion,
    --  PowerResource, Processor, ThermalZone or Method object (one CopyObject
    --  put in a Local, say) is AE_AML_OPERAND_TYPE and the target is left
    --  alone. (CopyObject takes any of them.)
    procedure Do_Store (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Store_Op,
             Post => Data_Valid (D)
    is
        Stored : Boolean;
    begin
        Take_Op (1, A);

        --  A Store's source is data or a reference; only Debug takes any
        --  object (ACPICA's AcpiExResolveOperands, ARGI_DATAREFOBJ).
        if A.Kind in Device_Kind | Event_Kind | Mutex_Kind | Region_Kind | Power_Resource_Kind | Processor_Kind
                   | Thermal_Zone_Kind | Method_Kind
          and then Ops (2).Kind /= Debug_Kind
        then
            Result := AML_Operand_Type;
            return;
        end if;

        Item := A;
        Pool.Retain (D.Objects.Refs, Item);
        B := Ops (2);
        Keep_Store (D, Slots, B, A, Stored);

        if not Stored then
            Store_To (D, Slots, Ctx.Frame, B, A, Result);
        end if;

        B := Uninitialized_Value;
    end Do_Store;

    --  LEqual, LGreater, LLess.
    procedure Do_LEqual (Op : Opcode; D : in out Data_State)
        with Pre  => Data_Valid (D) and then Op in LEqual_Op | LGreater_Op | LLess_Op,
             Post => Data_Valid (D)
    is
        Order : Ordering;
    begin
        Take_Op (1, A);
        Take_Op (2, B);
        Order_Of (D, A, B, Order, Result);

        Item := Truth (D, (case Op is
                              when LEqual_Op => Order = 0,
                              when LGreater_Op => Order > 0,
                              when others => Order < 0));
    end Do_LEqual;

    --  Concat.
    procedure Do_Concat (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Concat_Op,
             Post => Data_Valid (D)
    is
    begin
        Take_Op (1, A);
        Take_Op (2, B);
        Concatenate (D, A, B, Item, Result);
        Store_Copy (D, Slots, 3, Item);
    end Do_Concat;

    --  Acquire and Release take a Mutex; Signal, Reset and Wait an Event
    --  (ACPICA ARGI_MUTEX, ARGI_EVENT): anything else is
    --  AE_AML_OPERAND_TYPE. A reference is let through.
    procedure Check_Sync_Object (Op : Opcode; D : in out Data_State; Slots : Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Acquire_Op | Release_Op | Signal_Op | Reset_Op | Wait_Op,
             Post => Data_Valid (D)
    is
        Expected : constant Value_Kind := (if Op in Acquire_Op | Release_Op then Mutex_Kind else Event_Kind);
    begin
        Read_Target (D, Slots, Ctx.Frame, Ops (1), A, Result);

        if Result = Ok and then A.Kind /= Expected and then A.Kind /= Reference_Kind then
            Result := AML_Operand_Type;
        end if;
    end Check_Sync_Object;

    --  DerefOf. A Local or Arg operand comes as its slot: one holding
    --  neither a reference nor a String is AE_TYPE, as in ACPICA (an
    --  "unknown class in reference"); any other operand that is neither is
    --  AE_AML_OPERAND_TYPE (Dereference).
    procedure Do_Deref_Of (Op : Opcode; D : in out Data_State; Slots : Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Deref_Of_Op,
             Post => Data_Valid (D)
    is
    begin
        if Ops (1).Kind in Local_Slot | Arg_Slot then
            Read_Target (D, Slots, Ctx.Frame, Ops (1), A, Result);

            if Result = Ok and then A.Kind not in String_Kind | Reference_Kind then
                Result := Type_Error;
            end if;
        else
            Take_Op (1, A);
        end if;

        if Result = Ok then
            Dereference (D, Slots, A, Item, Result);
        end if;
    end Do_Deref_Of;

    --  To_Integer.
    procedure Do_To_Integer (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in To_Integer_Op,
             Post => Data_Valid (D)
    is
        Number : Word;
    begin
        Take_Op (1, A);

        if A.Kind = String_Kind then
            --  ToInteger reads a String as decimal unless it says 0x
            --  (explicit conversion; every other String is hexadecimal).
            To_Integer (D, A, Number, Result, Explicit => True);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, A);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            Item := Integer_Value (Number);
        else
            Convert (D, A, Integer_Kind, Result);
            Item := A;
        end if;

        A := Uninitialized_Value;
        Store_Copy (D, Slots, 2, Item, Fixed => True);
    end Do_To_Integer;

    --  To_Buffer.
    procedure Do_To_Buffer (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in To_Buffer_Op,
             Post => Data_Valid (D)
    is
    begin
        Take_Op (1, A);
        Convert (D, A, Buffer_Kind, Result);
        Item := A;
        A := Uninitialized_Value;
        Store_Copy (D, Slots, 2, Item, Fixed => True);
    end Do_To_Buffer;

    --  Name.
    procedure Do_Name (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Name_Op,
             Post => Data_Valid (D)
    is
        Path : Text.Name_Path;
        Site : Declaration_Site;
    begin
        Path_Of (D, Ctx, Ops (1), Path, Result);
        Take_Op (2, A);
        Own (D, A, Result);

        if Result = Ok then
            Locate (D, Ctx, Path, Site);
            Declare_At (D, Slots (Ctx.Frame), Site, A, Result);
        end if;

        Produces := False;
    end Do_Name;

    --  Data_Region.
    procedure Do_Data_Region (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D) and then Op in Data_Region_Op,
             Post => Data_Valid (D)
    is
        Path : Text.Name_Path;
        Site : Declaration_Site;
    begin
        --  DataTableRegion (Name, Signature, OEMID, OEMTableID).
        Path_Of (D, Ctx, Ops (1), Path, Result);
        Take_Op (2, A);
        Take_Op (3, B);
        Take_Op (4, Third);
        Convert (D, A, String_Kind, Result);
        Convert (D, B, String_Kind, Result);
        Convert (D, Third, String_Kind, Result);

        if Result = Ok then
            Locate (D, Ctx, Path, Site);
            Declare_Table_Region (D, Slots (Ctx.Frame), Site, A, B, Third, Result);
        end if;

        Produces := False;
    end Do_Data_Region;

    --  Create_Bit_Field, Create_Byte_Field, Create_Word_Field, Create_DWord_Field, Create_QWord_Field, Create_Field.
    procedure Do_Create_Bit_Field (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre  => Data_Valid (D)
                     and then Op in Create_Bit_Field_Op | Create_Byte_Field_Op | Create_Word_Field_Op |
                                    Create_DWord_Field_Op | Create_QWord_Field_Op | Create_Field_Op,
             Post => Data_Valid (D)
    is
        Left  : Word;
        Right : Word;
        Path  : Text.Name_Path;
        Site  : Declaration_Site;
    begin
        Take_Op (1, A);
        Take_Op (2, B);
        To_Integer (D, B, Left, Result);

        if Op = Create_Field_Op then
            Take_Op (3, Third);
            To_Integer (D, Third, Right, Result);
            Path_Of (D, Ctx, Ops (4), Path, Result);
        else
            Path_Of (D, Ctx, Ops (3), Path, Result);
            Right := (case Op is
                         when Create_Bit_Field_Op => 1,
                         when Create_Byte_Field_Op => 8,
                         when Create_Word_Field_Op => 16,
                         when Create_DWord_Field_Op => 32,
                         when others => 64);

            if Op /= Create_Bit_Field_Op then
                --  Byte-indexed fields: the index is in bytes.
                Left := (if Left <= Word'Last / Bits_Per_Byte then Left * Bits_Per_Byte else Word'Last);
            end if;
        end if;

        if Result = Ok then
            Locate (D, Ctx, Path, Site);
            Create_Field (D, Slots (Ctx.Frame), Site, A, Left, Right, Op = Create_Field_Op, Result);
        end if;

        Produces := False;
    end Do_Create_Bit_Field;

    --  Fatal.
    procedure Do_Fatal (Op : Opcode; D : Data_State)
        with Pre => Op in Fatal_Op
    is
        Right  : Word;
    begin
        --  Fatal (Type, Code, Argument): reported, then execution goes on.
        Take_Op (3, A);
        To_Integer (D, A, Right, Result);

        if Result = Ok then
            Report_Fatal (Byte (Ops (1).Number and 16#FF#),
                          Ops (2).Number, Right);
        end if;

        Produces := False;
    end Do_Fatal;

    --  Load (Object, Target)'s data half, as ACPICA's AcpiExLoadOp: Target
    --  must hold an Integer (a name, or a Local or Arg); the table is read
    --  from Object (Stage_Table). Load_Of names it, staged, for its code to
    --  run (No_Object if none).
    procedure Do_Load (Op : Opcode; D : in out Data_State; Load_Of : out Object_Index)
        with Pre  => Data_Valid (D) and then Op in Load_Op,
             Post => Data_Valid (D)
    is
        Target : constant Value := Ops (2);
        Path   : Text.Name_Path;
        Source : Node_Index;
        Held   : Value := Uninitialized_Value;
    begin
        Load_Of := No_Object;

        if not (case Target.Kind is
                    when Name_Target =>
                        Node_Of (D, Target) /= No_Node
                        and then Names.Value_Of (D.Space, Node_Of (D, Target)).Kind = Integer_Kind,
                    when Local_Slot | Arg_Slot =>
                        Slot_Kind (Target) in Integer_Kind | Uninitialized,
                    when others => False)
        then
            Result := AML_Operand_Type;
            return;
        end if;

        Path_Of (D, Ctx, Ops (1), Path, Result);

        if Result = Ok then
            Resolve (D, Ctx, Path, Source);

            if Source = No_Node then
                Result := Not_Found;
            else
                Read_Node (D, Source, Held, Result);
            end if;
        end if;

        if Result = Ok then
            Stage_Table (D, Held, Load_Of, Result);
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Held);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Do_Load;

    --  VarPackage's data half: the package of the size its operand says.
    procedure Do_Var_Package (Op : Opcode; D : in out Data_State; Object : out Object_Index)
        with Pre  => Data_Valid (D) and then Op in Var_Package_Op,
             Post => Data_Valid (D) and then (if Result = Ok then Object /= No_Object)
    is
        Count : Word;
        Done  : Boolean;
    begin
        Object := No_Object;
        Take_Op (1, A);
        To_Integer (D, A, Count, Result);

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, A);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

        if Result /= Ok then
            return;
        elsif Count > Word (Natural'Last) then
            Result := No_Memory;
            return;
        end if;

        Pool.Create_Package (D.Objects, Natural (Count), Object, Done);

        if not Done or else Object = No_Object then
            Result := No_Memory;
        end if;
    end Do_Var_Package;

    --  LoadTable (Signature, OEMID, OEMTableID, RootPath, ParameterPath,
    --  ParameterData), as ACPICA's AcpiExLoadTableOp checks it, in its
    --  order: an OEMID over 6 or an OEMTableID over 8 characters is
    --  AE_AML_STRING_LIMIT; a Signature that is not a name segment
    --  AE_BAD_SIGNATURE; no matching table (an empty ID matches any) yields
    --  0 and no exception; the RootPath (from the current scope) and the
    --  ParameterPath (from the RootPath unless it starts with \ or ^) must
    --  resolve (AE_BAD_PATHNAME, AE_NOT_FOUND); a table already loaded is
    --  AE_ALREADY_EXISTS. A table only installed is to be loaded: Load_Of
    --  names it, Under the node its code runs under, and Parameter the node
    --  its ParameterData goes to (No_Node: none).
    procedure Do_Load_Table
        (Op        : Opcode;
         D         : in out Data_State;
         Load_Of   : out Object_Index;
         Under     : out Node_Index;
         Parameter : out Node_Index)
        with Pre  => Data_Valid (D) and then Op in Load_Table_Op,
             Post => Data_Valid (D)
    is
        Name_Bytes        : constant := 4;
        Last_Name_Byte    : constant := 3;

        type Text_Operands is array (1 .. 5) of Value;

        Texts     : Text_Operands := [others => Uninitialized_Value];
        Found     : Object_Index := No_Object;
        Root      : Node_Index := Names.Root;
        Malformed : Boolean;

        --  Whether Datum may stand at Position in a name segment
        --  (AcpiUtValidNameChar: '!' only last).
        function Name_Byte (Datum : Byte; Position : Natural) return Boolean is
            (Datum in Character'Pos ('A') .. Character'Pos ('Z') | Character'Pos ('0') .. Character'Pos ('9')
                    | Character'Pos ('_')
             or else (Datum = Character'Pos ('!') and then Position = Last_Name_Byte));

        --  The byte of Item at Offset, or 0 past its end.
        function Text_Byte (Item : Value; Offset : Natural) return Byte is (Text_Byte (D, Item, Offset))
            with Pre => Data_Valid (D);
    begin
        Item := Integer_Value (0);
        Load_Of := No_Object;
        Under := No_Node;
        Parameter := No_Node;

        for I in Text_Operands'Range loop
            pragma Loop_Invariant (Data_Valid (D));
            Take_Op (I, Texts (I));
            Convert (D, Texts (I), String_Kind, Result);
        end loop;

        if Result /= Ok then
            null;
        elsif Byte_Length (D, Texts (2)) > OEM_ID_Size or else Byte_Length (D, Texts (3)) > OEM_Table_ID_Size then
            Result := AML_String_Limit;
        elsif not (for all I in 0 .. Name_Bytes - 1 => Name_Byte (Text_Byte (Texts (1), I), I)) then
            Result := Bad_Signature;
        else
            Found := Find_Table (D, Texts (1), Texts (2), Texts (3));
        end if;

        if Result = Ok and then Found /= No_Object then
            if Byte_Length (D, Texts (4)) > 0 then
                Resolve_String (D, Texts (4), Ctx.Scope, Root, Malformed);

                if Root = No_Node then
                    Result := (if Malformed then Bad_Pathname else Not_Found);
                end if;
            end if;

            if Result = Ok and then Byte_Length (D, Texts (5)) > 0 then
                Resolve_String
                    (D, Texts (5),
                     (if Text_Byte (Texts (5), 0) in Character'Pos ('\') | Character'Pos ('^') then Ctx.Scope
                      else Root),
                     Parameter, Malformed);

                if Parameter = No_Node then
                    Result := (if Malformed then Bad_Pathname else Not_Found);
                end if;
            end if;

            if Result /= Ok then
                null;
            elsif D.Objects.Records (Found).N1 /= No_Node then
                Result := Already_Exists;
            else
                Load_Of := Found;
                Under := Root;
            end if;
        end if;

        for I in Text_Operands'Range loop
            pragma Loop_Invariant (Data_Valid (D));
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Texts (I));
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end loop;
    end Do_Load_Table;

    --  The operators that work on the data and the slots alone, apart, so
    --  that what they keep (the data's invariant) is shown in one place and
    --  Execute's own case joins few branches.
    procedure Run_Data_Operator (Op : Opcode; D : in out Data_State; Slots : in out Slot_Stack)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
    begin
        case Op is
            when Add_Op | Subtract_Op | Multiply_Op | Shift_Left_Op | Shift_Right_Op | And_Op | NAnd_Op | Or_Op
               | NOr_Op | XOr_Op | Mod_Op | Divide_Op =>
                Do_Arithmetic (Op, D, Slots);

            when Not_Op | Find_Set_Left_Op | Find_Set_Right_Op =>
                Do_Not (Op, D, Slots);

            when Increment_Op | Decrement_Op =>
                Do_Increment (Op, D, Slots);

            when Store_Op =>
                Do_Store (Op, D, Slots);

            when Copy_Object_Op =>
                Do_Copy_Object (Op, D, Slots);

            when LAnd_Op | LOr_Op | LNot_Op =>
                Do_Logical (Op, D);

            when LEqual_Op | LGreater_Op | LLess_Op =>
                Do_LEqual (Op, D);

            when Concat_Op =>
                Do_Concat (Op, D, Slots);

            when Size_Of_Op =>
                Do_Size_Of (Op, D, Slots);

            when Index_Op =>
                Do_Index (Op, D, Slots);

            when Deref_Of_Op =>
                Do_Deref_Of (Op, D, Slots);

            when Ref_Of_Op | Cond_Ref_Of_Op =>
                Do_Ref_Of (Op, D, Slots);

            when To_Hex_String_Op | To_Decimal_String_Op =>
                Do_Format_Integer (Op, D, Slots);

            when To_String_Op =>
                Do_To_String (Op, D, Slots);

            when Mid_Op =>
                Do_Mid (Op, D, Slots);

            when From_BCD_Op | To_BCD_Op =>
                Do_BCD (Op, D, Slots);

            when Match_Op =>
                Do_Match (Op, D);

            when Concat_Res_Op =>
                Do_Concat_Res (Op, D, Slots);

            when To_Integer_Op =>
                Do_To_Integer (Op, D, Slots);

            when To_Buffer_Op =>
                Do_To_Buffer (Op, D, Slots);

            when Name_Op =>
                Do_Name (Op, D, Slots);

            when Alias_Op =>
                Do_Alias (Op, D, Slots);

            when Mutex_Op | Event_Op =>
                Do_Sync_Object (Op, D, Slots);

            when External_Op =>
                Produces := False;

            when Data_Region_Op =>
                Do_Data_Region (Op, D, Slots);

            when Create_Bit_Field_Op | Create_Byte_Field_Op | Create_Word_Field_Op | Create_DWord_Field_Op
               | Create_QWord_Field_Op | Create_Field_Op =>
                Do_Create_Bit_Field (Op, D, Slots);

            when others =>
                null;
        end case;
    end Run_Data_Operator;

    --  The synchronization operators on an Event or Mutex and Stall, on the
    --  data and the evaluation's sync level and held Mutexes alone, apart,
    --  as Run_Data_Operator is.
    --  ACPICA takes a Notify's value as 32 bits.
    Notify_Mask : constant Word := 16#FFFF_FFFF#;

    procedure Queue_Notice (D : in out Data_State; Object : Value; Number : Value)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Target   : constant Node_Index := (if Object.Kind = Name_Target then Node_Of (D, Object) else No_Node);
        Notified : Word;
        Slot     : Notice_Slot;
    begin
        if Target = No_Node
          or else Names.Value_Of (D.Space, Target).Kind not in Device_Kind | Processor_Kind | Thermal_Zone_Kind
        then
            Result := AML_Operand_Type;
            return;
        end if;

        To_Integer (D, Number, Notified, Result);

        if Result /= Ok then
            return;
        elsif D.Waiting_Notices = Notice_Depth then
            --  Begin_Wait let the Notify run only once there was room.
            Result := AML_Internal;
            return;
        end if;

        Slot := (if D.Oldest > Notice_Depth - D.Waiting_Notices then D.Oldest - (Notice_Depth - D.Waiting_Notices)
                 else D.Oldest + D.Waiting_Notices);
        D.Notices (Slot) :=
            (Node => Target, Generation => Names.Generation_Of (D.Space, Target), Value => Notified and Notify_Mask);
        D.Waiting_Notices := D.Waiting_Notices + 1;
    end Queue_Notice;

    procedure Run_Sync_Operator
        (Op         : Opcode;
         D          : in out Data_State;
         Owner      : Execution_Id;
         Gave_Up    : Boolean;
         Slots      : Slot_Stack;
         Sync_Level : in out Word;
         Held       : in out Object_Index)
        with Pre  => Data_Valid (D)
                     and then Op in Stall_Op | Release_Op | Signal_Op | Reset_Op | Acquire_Op | Wait_Op,
             Post => Data_Valid (D)
    is
        Microseconds : Word;
    begin
        case Op is
            when Stall_Op =>
                Produces := False;
                Take_Op (1, A);
                To_Integer (D, A, Microseconds, Result);

                if Result = Ok and then Microseconds > Stall_Limit then
                    Result := AML_Operand_Value;
                end if;

            when Release_Op =>
                Produces := False;
                Check_Sync_Object (Op, D, Slots);

                if Result = Ok and then A.Kind = Mutex_Kind and then A.Object /= No_Object then
                    Give_Mutex (D, Owner, Sync_Level, Held, A.Object, Result);
                end if;

            when Signal_Op | Reset_Op =>
                Produces := False;
                Check_Sync_Object (Op, D, Slots);

                --  An Event counts its signals; Reset forgets them.
                if Result = Ok and then A.Kind = Event_Kind and then A.Object /= No_Object then
                    Pool.Set_Signals
                        (D.Objects, A.Object,
                         (if Op = Reset_Op then 0
                          elsif Pool.Signals (D.Objects, A.Object) = Word'Last then Word'Last
                          else Pool.Signals (D.Objects, A.Object) + 1));
                end if;

            when Acquire_Op =>
                --  Run waited while another execution held the Mutex, until it
                --  was free or the timeout passed (Begin_Wait): taken, Acquire
                --  yields 0; still held, it timed out (True).
                Check_Sync_Object (Op, D, Slots);

                declare
                    Taken : Boolean := False;
                begin
                    if Result = Ok and then A.Kind = Mutex_Kind and then A.Object /= No_Object then
                        --  Waits for \_GL's firmware half only with a timeout
                        --  that has not passed.
                        Take_Mutex
                            (D, Owner, Sync_Level, Held, A.Object,
                             (Ops (2).Number and Timeout_Mask) /= 0 and then not Gave_Up, Taken, Result);
                    end if;

                    if Result = Ok then
                        Item := (if Taken then Integer_Value (0) else Truth (D, True));
                    end if;
                end;

            when Wait_Op =>
                --  Run waited until a signal or the timeout (Begin_Wait): a signal
                --  is taken and Wait yields 0; none left means it timed out (True).
                Check_Sync_Object (Op, D, Slots);

                if Result = Ok and then A.Kind = Event_Kind and then A.Object /= No_Object
                  and then Pool.Signals (D.Objects, A.Object) > 0
                then
                    Pool.Set_Signals (D.Objects, A.Object, Pool.Signals (D.Objects, A.Object) - 1);
                    Item := Integer_Value (0);
                elsif Result = Ok then
                    Item := Truth (D, True);
                end if;

            when others =>
                null;
        end case;
    end Run_Sync_Operator;

begin
    --  The operands are Ops now.
    C.Pending (C.Pending_Top).Operands := [others => Uninitialized_Value];

    case Op is
        when Add_Op | Subtract_Op | Multiply_Op | Shift_Left_Op | Shift_Right_Op | And_Op | NAnd_Op | Or_Op | NOr_Op
           | XOr_Op | Mod_Op | Divide_Op | Not_Op | Find_Set_Left_Op | Find_Set_Right_Op | Increment_Op
           | Decrement_Op | Store_Op | Copy_Object_Op | LAnd_Op | LOr_Op | LNot_Op | LEqual_Op | LGreater_Op
           | LLess_Op | Concat_Op | Size_Of_Op | Index_Op | Deref_Of_Op | Ref_Of_Op | Cond_Ref_Of_Op
           | To_Hex_String_Op | To_Decimal_String_Op | To_String_Op | Mid_Op | From_BCD_Op | To_BCD_Op | Match_Op
           | Concat_Res_Op | To_Integer_Op | To_Buffer_Op | Name_Op | Alias_Op | Mutex_Op | Event_Op | External_Op
           | Data_Region_Op | Create_Bit_Field_Op | Create_Byte_Field_Op | Create_Word_Field_Op
           | Create_DWord_Field_Op | Create_QWord_Field_Op | Create_Field_Op =>
            Run_Data_Operator (Op, D, C.Slots);
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Region_Op =>
            declare
                Region_Scope : Node_Index;
                Region_Space : Byte;
            begin
                Do_Region (Op, D, C.Slots, Region_Scope, Region_Space);
                pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

                --  A region a method creates once the namespace is initialized:
                --  its scope's _REG (Space, connect) runs now, the operator
                --  becoming its invocation in place (ACPICA's AcpiEvInitializeRegion
                --  and AcpiEvExecuteRegMethod).
                if Result = Ok and then D.Initialized and then Region_Scope /= No_Node
                  and then Has_Handler (Region_Space)
                then
                    declare
                        Reg_Segment : constant Name_Segment := 16#4745_525F#;   --  "_REG"
                        Reg_Args    : constant := 2;
                        Connect     : constant := 1;
                        Reg  : constant Node_Index := Names.Child (D.Space, Region_Scope, Reg_Segment);
                        Held : constant Value := (if Reg = No_Node then Uninitialized_Value
                                                  else Names.Value_Of (D.Space, Reg));
                    begin
                        if Held.Kind = Method_Kind and then Held.Object /= No_Object
                          and then (D.Objects.Records (Held.Object).A and Method_Arg_Mask) = Reg_Args
                        then
                            Replace_Top
                                (C.Pending, C.Started, C.Pending_Top,
                                 (Kind      => Invocation,
                                  Method    => Reg,
                                  Needed    => Reg_Args,
                                  Collected => Reg_Args,
                                  Operands  => [1      => Integer_Value (Word (Region_Space)),
                                                2      => Integer_Value (Connect),
                                                others => Uninitialized_Value],
                                  others    => <>));
                            pragma Assert (Valid (D, C));   --  proof step
                            return;
                        end if;
                    end;
                end if;
            end;

        when Object_Type_Op =>
            declare
                Code : Word;
            begin
                Type_Of (D, C.Slots, C.Frame_Top, Ops (1), Code);
                Item := Integer_Value (Code);
            end;
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Bank_Field_Op =>
            Do_Bank_Field (Op);

        when Buffer_Op =>
            Take_Op (1, A);
            To_Integer (D, A, Left, Result);

            if Result = Ok then
                Build_Buffer (D, C.Position, Left, Extent, Item, Result);
            else
                --  Execution can go on past a failed Buffer (\_ERR, module-level
                --  code): past its initializer too, which is data, not terms.
                C.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
            end if;
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Load_Op =>
            --  Load (Object, Target), as ACPICA's AcpiExLoadOp (Do_Load): the
            --  table read from Object, its code runs; once it has, Target
            --  is True. Load yields no value.
            declare
                Load_Of : Object_Index;
            begin
                Do_Load (Op, D, Load_Of);

                if Result = Ok and then Load_Of /= No_Object then
                    --  The operator becomes the table's invocation in place.
                    Replace_Top
                        (C.Pending, C.Started, C.Pending_Top,
                         (Kind      => Invocation,
                          Op        => Load_Op,
                          Needed    => 2,
                          Collected => 2,
                          Operands  => [1      => Truth (D, True),
                                        2      => Ops (2),
                                        others => Uninitialized_Value],
                          Built     => Load_Of,
                          Partner   => Names.Root,
                          others    => <>));
                    pragma Assert (Valid (D, C));   --  proof step
                    return;
                end if;
            end;

            Produces := False;
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Unload_Op =>
            --  Unload (DDBHandle): only a table's handle can be unloaded, and
            --  Load gives none, as in ACPICA, where Unload is unsupported.
            Produces := False;
            Read_Target (D, C.Slots, C.Frame_Top, Ops (1), A, Result);

            if Result = Ok and then A.Kind = Table_Handle_Kind and then A.Object /= No_Object then
                Unload_Table (D, A.Object);
            elsif Result = Ok then
                Result := AML_Operand_Type;
            end if;

            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Load_Table_Op =>
            declare
                Load_Of   : Object_Index;
                Under     : Node_Index;
                Parameter : Node_Index;
            begin
                Do_Load_Table (Op, D, Load_Of, Under, Parameter);

                if Result = Ok and then Load_Of /= No_Object then
                    --  The operator becomes the table's invocation in place
                    --  (Call runs its code); it yields True when that ends.
                    --  ParameterData moves from Ops into the invocation.
                    Replace_Top
                        (C.Pending, C.Started, C.Pending_Top,
                         (Kind      => Invocation,
                          Op        => Load_Table_Op,
                          Needed    => 2,
                          Collected => 2,
                          Operands  => [1      => Ops (6),
                                        2      => (if Parameter = No_Node then (Kind => No_Target, others => <>)
                                                   else Named (D, Name_Target, Parameter)),
                                        others => Uninitialized_Value],
                          Built     => Load_Of,
                          Partner   => Under,
                          others    => <>));
                    pragma Assert (Valid (D, C));   --  proof step
                    return;
                end if;
            end;

            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Var_Package_Op =>
            --  The package is made (Do_Var_Package); then the operator becomes
            --  its builder in place, to collect the elements, like Package.
            --  Its operands were moved to Ops, so it holds nothing to release,
            --  and the stacks' shape does not change.
            Do_Var_Package (Op, D, Object);

            if Result = Ok then
                Replace_Top
                    (C.Pending, C.Started, C.Pending_Top,
                     (Kind   => Package_Build,
                      Op     => Var_Package_Op,
                      Built  => Object,
                      Extent => Extent,
                      others => <>));
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when If_Op | While_Op =>
            pragma Warnings
                (GNATprove, Off, "unused assignment",
                 Reason => "the branch returns before the tail; its one operand is taken, the rest are empty");
            Take_Op (1, A);
            pragma Warnings (GNATprove, On, "unused assignment");
            To_Integer (D, A, Left, Result);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, A);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);

            if Result /= Ok then
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            if Left /= 0 then
                --  Malformed AML can end the body before it starts.
                if Extent.Last < C.Position - 1 then
                    Result := AML_Bad_Opcode;
                    pragma Assert (Valid (D, C));   --  proof step
                    return;
                end if;

                --  A While's deadline: set when the loop begins, kept from
                --  pass to pass (Loop_Mark); a pass that starts after it is
                --  AE_AML_LOOP_TIMEOUT, as ACPICA's AcpiDsExecEndControlOp.
                declare
                    Depth    : constant Block_Index := (if C.Block_Top < Block_Depth then C.Block_Top + 1 else 0);
                    Now      : constant Word := Read_Timer;
                    Deadline : Word := Later (Now, D.Loop_Ticks);
                begin
                    if Op = While_Op and then Depth /= 0
                      and then C.Loop_Marks (Depth).Start = Restart
                      and then C.Loop_Marks (Depth).Owner = Current_Owner (C)
                      and then Current_Owner (C) /= Names.No_Owner
                    then
                        Deadline := C.Loop_Marks (Depth).Deadline;

                        if Now > Deadline then
                            C.Loop_Marks (Depth) := (others => <>);
                            Result := AML_Loop_Timeout;
                            pragma Assert (Valid (D, C));   --  proof step
                            return;
                        end if;
                    end if;

                    Push_Block
                        (C.Blocks, C.Block_Top, (Kind => (if Op = If_Op then If_Block else While_Block),
                             Extent => (First => C.Position, Last => Extent.Last),
                             Loop_Start => Restart, Deadline => Deadline, Scope => Current_Scope (C)),
                         Result);
                end;
            else
                --  A While whose predicate fails is over: its mark goes.
                if Op = While_Op and then C.Block_Top < Block_Depth then
                    C.Loop_Marks (C.Block_Top + 1) := (others => <>);
                end if;

                C.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);

                if Op = If_Op and then Else_Follows (D, C) then
                    --  A not-taken If runs its Else.
                    C.Position := C.Position + 1;
                    Read_Package (D.Code.Data, C.Span, C.Position, Else_Extent, Result);

                    if Result = Ok and then Else_Extent.Last < C.Position - 1 then
                        Result := AML_Bad_Opcode;
                    elsif Result = Ok then
                        Push_Block
                            (C.Blocks, C.Block_Top,
                             (Kind => Else_Block, Extent => (First => C.Position, Last => Else_Extent.Last),
                                 Scope => Current_Scope (C), others => <>),
                             Result);
                    end if;
                end if;
            end if;

            pragma Assert (Valid (D, C));   --  proof step
            return;

        when Return_Op =>
            pragma Warnings
                (GNATprove, Off, "unused assignment",
                 Reason => "the branch returns before the tail; its one operand is taken, the rest are empty");
            Take_Op (1, A);
            pragma Warnings (GNATprove, On, "unused assignment");
            Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Return_From (D, C, A, Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            pragma Assert (Valid (D, C));   --  proof step
            return;

        when Sleep_Op =>
            --  A Sleep's time has passed: Run waited for it (Begin_Wait).
            Produces := False;
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Notify_Op =>
            --  Notify (Object, Value), as ACPICA's: only a Device, Processor
            --  or ThermalZone takes one (else AE_AML_OPERAND_TYPE); it is
            --  queued for the service, in order. Run waited for room in the
            --  queue first (Begin_Wait).
            Produces := False;
            Queue_Notice (D, Ops (1), Ops (2));
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Stall_Op | Release_Op | Signal_Op | Reset_Op | Acquire_Op | Wait_Op =>
            Run_Sync_Operator (Op, D, C.Id, C.Gave_Up, C.Slots, C.Sync_Level, C.Held);
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when Fatal_Op =>
            Do_Fatal (Op, D);
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step

        when others =>
            Result := Not_Implemented;
            C.Fault := Op;
            pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));   --  proof step
    end case;

    if Fault /= 0 then
        C.Fault := Fault;
    end if;

    --  Proof step: the invariant, carried out of the case.
    pragma Assert (Valid (D, C) and then C.Pending_Top > Pending_Base (C));

    --  Whatever operands the operator did not take.
    for I in Operand_Slot loop
        pragma Loop_Invariant (Valid (D, C) and then C.Pending_Top > Pending_Base (C));
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Ops (I));
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end loop;

    pragma Warnings
        (GNATprove, Off, "* is set by * but not used after the call",
         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
    Drop (D, A);
    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    pragma Warnings
        (GNATprove, Off, "* is set by * but not used after the call",
         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
    Drop (D, B);
    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    pragma Warnings
        (GNATprove, Off, "* is set by * but not used after the call",
         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
    Drop (D, Third);
    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

    --  Stores left for the storing phase: they and the result go to the
    --  execution's Stores, and the operator stays, as Storing, to mark it;
    --  Run makes them one a step (Store_Next).
    if Result = Ok and then Kept_Count_Now > 0 and then C.Stores.Count = 0 then
        C.Stores :=
            (Op       => Op,
             Targets  => Kept_Targets,
             Sources  => Kept_Sources,
             Count    => Kept_Count_Now,
             Made     => 0,
             Item     => Uninitialized_Value,
             Produces => Produces);

        if Produces then
            C.Stores.Item := Item;
        end if;
        pragma Assert (Stack_Valid (C.Pending, C.Started, C.Pending_Top));   --  proof step
        pragma Assert (C.Started (C.Pending_Top) = 0);   --  proof step: above the frame's base
        Replace_Top
            (C.Pending, C.Started, C.Pending_Top,
             (Kind => Storing, Op => Op, Needed => 1, Collected => 0, others => <>));

        if not Produces then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;

        pragma Assert (Valid (D, C));   --  proof step
        return;
    elsif Kept_Count_Now > 0 and then Result = Ok then
        --  A storing phase already open: never (one is on top until it ends).
        Result := AML_Internal;
    end if;

    --  A failed operator's stores are not made.
    for I in Store_Slot loop
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Kept_Targets (I));
        Drop (D, Kept_Sources (I));
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end loop;

    Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
    pragma Assert (Valid (D, C));   --  proof step

    if Result = Ok and then Produces then
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Push_Result (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Item);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        pragma Assert (Valid (D, C));   --  proof step
    else
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Item);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        pragma Assert (Valid (D, C));   --  proof step
    end if;
end Execute;
