-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Field units: reading and writing a field of an operation region, datum by
-- datum (ACPI 6.5, 19.6.48). AML_Field_Datums plans the datums; this unit
-- moves them. Ordinary fields access their region directly; a BankField
-- first writes its bank value to the bank selector; an IndexField writes
-- each datum's offset to its index field and moves the datum through its
-- data field.
-------------------------------------------------------------------------------
pragma Ada_2022;

with AML_Field_Datums;

separate (AML.Core.Machine)
package body Fields is

    package Datums renames AML_Field_Datums;
    package Widths renames ACPI_FADT.Transactions;

    use type Widths.Access_Width;
    use type Datums.Datum_Index;

    --  AccessType values (ACPI 6.5, 20.2.5.2).
    Any_Access    : constant Word := 0;
    Byte_Access   : constant Word := 1;
    Word_Access   : constant Word := 2;
    DWord_Access  : constant Word := 3;
    QWord_Access  : constant Word := 4;
    Access_Mask   : constant Word := 16#0F#;
    Update_Shift  : constant := 5;
    Update_Mask   : constant Word := 16#03#;

    Bits_Per_Datum_Byte : constant := 8;

    --  An IndexField's index and data fields are ordinary fields; selector
    --  fields reached through another selector are refused, so the nesting
    --  is at most this deep.
    Max_Selector_Depth : constant := 2;

    subtype Selector_Depth is Natural range 0 .. Max_Selector_Depth;

    type Geometry is record
        Node   : Node_Index := No_Node;   --  the OperationRegion's node
        Space  : Byte := 0;
        Base   : Word := 0;
        Length : Word := 0;
    end record;

    function Form_Of (Packed : Word) return Field_Form is
        (case Interfaces.Shift_Right (Packed, Form_Shift) and 16#3# is
            when 1 => Bank_Field,
            when 2 => Index_Field,
            when others => Ordinary_Field);

    function Rule_Of (Packed : Word) return Datums.Update_Rule is
        (case Interfaces.Shift_Right (Packed, Update_Shift) and Update_Mask is
            when 1 => Datums.Write_As_Ones,
            when 2 => Datums.Write_As_Zeros,
            when others => Datums.Preserve);

    function Octets (Width : Widths.Access_Width) return Word is
        (Word (Widths.Octets (Width)));

    --  The region a node holds, if it holds one.
    procedure Region_Of (D : Data_State; Node : Node_Index; Region : out Geometry; Found : out Boolean) is
        Held : Value;
    begin
        Region := (others => <>);
        Found := False;

        if Node = No_Node then
            return;
        end if;

        Held := Names.Value_Of (D.Space, Node);

        if Held.Kind /= Region_Kind or else Held.Object = No_Object then
            return;
        end if;

        Region :=
            (Node   => Node,
             Space  => Byte (D.Objects.Records (Held.Object).A and 16#FF#),
             Base   => D.Objects.Records (Held.Object).B,
             Length => D.Objects.Records (Held.Object).C);
        Found := True;
    end Region_Of;

    --  The access width for a field. Explicit widths are used as given.
    --  AnyAcc follows ACPICA (AcpiExGenerateAccess): the narrowest width
    --  that reaches the whole field in one access within the region, else
    --  bytes. BufferAcc moves bytes.
    function Width_For (Flags : Word; First, Count, Region_Length : Word) return Widths.Access_Width is
        First_Byte : constant Word := First / Bits_Per_Datum_Byte;
        End_Byte   : constant Word := (First + Count + Bits_Per_Datum_Byte - 1) / Bits_Per_Datum_Byte;
    begin
        case Flags and Access_Mask is
            when Byte_Access  => return Widths.Byte_Access;
            when Word_Access  => return Widths.Word_Access;
            when DWord_Access => return Widths.Dword_Access;
            when QWord_Access => return Widths.Qword_Access;

            when Any_Access =>
                for Width in Widths.Access_Width loop
                    declare
                        Size  : constant Word := Octets (Width);
                        Start : constant Word := First_Byte - First_Byte mod Size;
                    begin
                        exit when Start + Size > Region_Length;

                        if End_Byte <= Start + Size then
                            return Width;
                        end if;
                    end;
                end loop;

                return Widths.Byte_Access;

            when others =>
                return Widths.Byte_Access;
        end case;
    end Width_For;

    ---------------------------------------------------------------------------
    --  Datums through the running execution's access log (Access_Log): a
    --  datum the field access did before it waited comes from the log; one
    --  it has not reaches the provider, and is logged once Done. Busy ends
    --  the access with Region_Busy, its log kept; Run takes the step up
    --  again later and the access walks its datums again.
    ---------------------------------------------------------------------------

    --  Whether the running execution's log has a datum done that this walk
    --  has not reached yet; if so it is the next one, and must be this one.
    procedure Replay
        (D       : in out Data_State;
         Space   : Byte;
         Address : Word;
         Width   : Widths.Access_Width;
         Writing : Boolean;
         Datum   : in out Word;
         Taken   : out Boolean;
         Result  : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
    begin
        Taken := False;

        if D.Running not in Execution_Slot then
            return;
        end if;

        if D.Logs (D.Running).Next < D.Logs (D.Running).Done and then D.Logs (D.Running).Next < Log_Depth then
            Taken := True;

            declare
                Logged : constant Logged_Datum := D.Logs (D.Running).Datums (D.Logs (D.Running).Next + 1);
            begin
                --  The same walk asks for the same datum: anything else is a
                --  fault of this machine, never a datum done twice.
                if Logged.Space /= Space or else Logged.Address /= Address or else Logged.Width /= Width
                  or else Logged.Writing /= Writing
                then
                    Result := AML_Internal;
                    return;
                end if;

                if not Writing then
                    Datum := Logged.Datum;
                end if;
            end;

            D.Logs (D.Running).Next := D.Logs (D.Running).Next + 1;
        end if;
    end Replay;

    --  Records a datum the provider did, or ends the access on Busy.
    procedure Record_Outcome
        (D       : in out Data_State;
         Space   : Byte;
         Address : Word;
         Width   : Widths.Access_Width;
         Writing : Boolean;
         Datum   : Word;
         Outcome : Region_Outcome;
         Result  : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
    begin
        case Outcome is
            when Refused =>
                --  No provider reaches it (ACPICA: no handler for the
                --  region's space).
                Result := Not_Exist;

            when Busy =>
                D.Busy_Space := Space;

                --  Only the running execution's one field access of this
                --  step can wait: one done before it in the same step would
                --  be done again when the step is taken up.
                Result := (if D.Running in Execution_Slot and then D.Step_Accesses = 0
                             and then not D.Logs (D.Running).Full
                           then Region_Busy else AML_Internal);

            when Done =>
                if D.Running in Execution_Slot then
                    if D.Logs (D.Running).Done < Log_Depth then
                        D.Logs (D.Running).Done := D.Logs (D.Running).Done + 1;
                        D.Logs (D.Running).Datums (D.Logs (D.Running).Done) :=
                            (Space => Space, Address => Address, Width => Width, Writing => Writing, Datum => Datum);
                        D.Logs (D.Running).Next := D.Logs (D.Running).Done;
                    else
                        D.Logs (D.Running).Full := True;
                    end if;
                end if;
        end case;
    end Record_Outcome;

    --  One datum of a region: from the platform, or for a DataTableRegion
    --  from the table's bytes in the code arena (little-endian).
    procedure Read_Datum
        (D      : in out Data_State;
         Region : Geometry;
         Offset : Word;
         Width  : Widths.Access_Width;
         Datum  : out Word;
         Result : in out Status)
    is
        Outcome : Region_Outcome;
        Taken   : Boolean;
        Size : constant Word := Octets (Width);
    begin
        Datum := 0;

        if Offset > Region.Length or else Size > Region.Length - Offset then
            Result := AML_Region_Limit;
            return;
        end if;

        if Region.Space = Data_Table_Space then
            --  Bound everything by the arena once, then index in Naturals.
            if Region.Base = 0 or else Region.Base > Word (Code_Bytes) or else Offset > Word (Code_Bytes) - Region.Base
            then
                Result := AML_Region_Limit;
                return;
            end if;

            declare
                First : constant Natural := Natural (Region.Base + Offset);
                Count : constant Positive := Widths.Octets (Width);
            begin
                if First > Code_Bytes - Count + 1 then
                    Result := AML_Region_Limit;
                    return;
                end if;

                for I in reverse 0 .. Count - 1 loop
                    Datum := Interfaces.Shift_Left (Datum, Bits_Per_Datum_Byte) or Word (D.Code.Data (First + I));
                end loop;
            end;

            return;
        end if;

        Replay (D, Region.Space, Region.Base + Offset, Width, False, Datum, Taken, Result);

        if not Taken and then Result = Ok then
            Read_Region
                (D.Running, Region.Node, Generation_Word (D, Region.Node), Region.Space, Region.Base + Offset, Width,
                 Datum, Outcome);
            Record_Outcome (D, Region.Space, Region.Base + Offset, Width, False, Datum, Outcome, Result);
        end if;
    end Read_Datum;

    --  Writes one datum of a region. A DataTableRegion is read-only: its
    --  table is part of the immutable code arena.
    procedure Write_Datum
        (D      : in out Data_State;
         Region : Geometry;
         Offset : Word;
         Width  : Widths.Access_Width;
         Datum  : Word;
         Result : in out Status)
    is
        Outcome : Region_Outcome;
        Taken   : Boolean;
        Kept    : Word := Datum;   --  a write's datum; a replay leaves it
        Size : constant Word := Octets (Width);
    begin
        if Offset > Region.Length or else Size > Region.Length - Offset then
            Result := AML_Region_Limit;
            return;
        end if;

        if Region.Space = Data_Table_Space then
            Result := Error;
            return;
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "a write's datum is its own; a replay only confirms it was done");
        Replay (D, Region.Space, Region.Base + Offset, Width, True, Kept, Taken, Result);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

        if not Taken and then Result = Ok then
            Write_Region
                (D.Running, Region.Node, Generation_Word (D, Region.Node), Region.Space, Region.Base + Offset, Width,
                 Datum, Outcome);
            Record_Outcome (D, Region.Space, Region.Base + Offset, Width, True, Datum, Outcome, Result);
        end if;
    end Write_Datum;

    --  Bit Index of a String or Buffer, as the low bit of a word; 0 past
    --  the end.
    function Source_Bit (D : Data_State; Source : Value; Index : Word) return Word is
        Length : constant Natural := Byte_Length (D, Source);
        Octet  : constant Natural := Clamp (Index / Bits_Per_Datum_Byte, Length);
    begin
        if not Is_Bytes (Source) or else Octet >= Length then
            return 0;
        end if;

        return Interfaces.Shift_Right (Word (Byte_Of (D, Source, Octet)), Natural (Index mod Bits_Per_Datum_Byte))
               and 1;
    end Source_Bit;

    --  The Count bits of Source starting at bit Index, as an integer.
    function Source_Bits (D : Data_State; Source : Value; Number : Word; Index : Word; Count : Positive) return Word
        with Pre => Count <= 64
    is
        Bits : Word := 0;
    begin
        if not Is_Bytes (Source) then
            return (if Index >= 64 then 0 else Interfaces.Shift_Right (Number, Natural (Index)))
                and (if Count = 64 then Word'Last else Interfaces.Shift_Left (1, Count) - 1);
        end if;

        for I in reverse 0 .. Count - 1 loop
            exit when Index > Word'Last - Word (I);
            Bits := Interfaces.Shift_Left (Bits, 1) or Source_Bit (D, Source, Index + Word (I));
        end loop;

        return Bits;
    end Source_Bits;

    procedure Read_Unit_At
        (D      : in out Data_State;
         Field  : Object_Id;
         Depth  : Selector_Depth;
         Item   : out Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    procedure Write_Unit_At
        (D      : in out Data_State;
         Field  : Object_Id;
         Depth  : Selector_Depth;
         Source : Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    --  The field unit a node holds, if any.
    function Unit_Of (D : Data_State; Node : Node_Index) return Object_Index is
        (if Node = No_Node then No_Object
         elsif Names.Value_Of (D.Space, Node).Kind = Field_Unit_Kind then Names.Value_Of (D.Space, Node).Object
         else No_Object);

    --  Writes an integer to the selector field at Node.
    procedure Select_With (D : in out Data_State; Node : Node_Index; Number : Word; Depth : Selector_Depth;
                           Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Unit : constant Object_Index := Unit_Of (D, Node);
        Integer_Bits : constant := 64;
    begin
        if Unit = No_Object or else Depth = Max_Selector_Depth then
            Result := AML_Operand_Type;
            return;
        end if;

        --  The bank or index value must fit its register (ACPICA's
        --  AcpiExRegisterOverflow): a value the field would truncate selects
        --  another bank or datum than the one asked for.
        if D.Objects.Records (Unit).B < Integer_Bits
          and then Interfaces.Shift_Right (Number, Natural (D.Objects.Records (Unit).B)) /= 0
        then
            Result := AML_Register_Limit;
            return;
        end if;

        Write_Unit_At (D, Unit, Depth + 1, Integer_Value (Number), Result);
    end Select_With;

    --  Moves one datum of a field in or out, by its form.
    procedure Transfer
        (D       : in out Data_State;
         Field   : Object_Id;
         Depth   : Selector_Depth;
         Region  : Geometry;
         Offset  : Word;
         Width   : Widths.Access_Width;
         Writing : Boolean;
         Datum   : in out Word;
         Result  : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Form  : constant Field_Form := Form_Of (D.Objects.Records (Field).C);
        Data  : constant Object_Index := Unit_Of (D, Link_2 (D, Field));
        Item  : Value;
    begin
        if Form /= Index_Field then
            if Writing then
                Write_Datum (D, Region, Offset, Width, Datum, Result);
            else
                Read_Datum (D, Region, Offset, Width, Datum, Result);
            end if;

            return;
        end if;

        --  IndexField: the datum's offset goes to the index field, the datum
        --  itself through the data field.
        if Data = No_Object or else Depth = Max_Selector_Depth then
            Result := AML_Operand_Type;
            return;
        end if;

        Select_With (D, Link_1 (D, Field), Offset, Depth, Result);

        if Result /= Ok then
            return;
        end if;

        if Writing then
            Write_Unit_At (D, Data, Depth + 1, Integer_Value (Datum), Result);
        else
            Read_Unit_At (D, Data, Depth + 1, Item, Result);
            To_Integer (D, Item, Datum, Result);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Transfer;

    --  Where a field's datums go: its region, or for an IndexField an
    --  unbounded window behind its index register.
    procedure Locate
        (D      : in out Data_State;
         Field  : Object_Id;
         Depth  : Selector_Depth;
         Region : out Geometry;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Found : Boolean;
    begin

        case Form_Of (D.Objects.Records (Field).C) is
            when Index_Field =>
                Region := (Node => No_Node, Space => 0, Base => 0, Length => Word'Last);

            when Ordinary_Field | Bank_Field =>
                Region_Of (D, Link_1 (D, Field), Region, Found);

                if not Found then
                    Result := AML_Operand_Type;
                    return;
                end if;

                if Form_Of (D.Objects.Records (Field).C) = Bank_Field then
                    Select_With (D, Link_2 (D, Field), D.Objects.Records (Field).Held.Number, Depth,
                                 Result);
                end if;
        end case;
    end Locate;

    procedure Read_Unit_At
        (D      : in out Data_State;
         Field  : Object_Id;
         Depth  : Selector_Depth;
         Item   : out Value;
         Result : in out Status)
    is
        First  : constant Word := D.Objects.Records (Field).A;
        Count  : constant Word := D.Objects.Records (Field).B;
        Flags  : constant Word := D.Objects.Records (Field).C;
        Region : Geometry;
        Width  : Widths.Access_Width;
        Plan   : Datums.Plan;
        Datum  : Datums.Datum;
        Raw    : Word;
        Bits   : Word;
        Number : Word := 0;
        Wide   : Boolean;
    begin
        Item := Uninitialized_Value;

        if Count = 0 or else Count > Max_Field_Bits or else First > Max_Field_Bits * Bits_Per_Datum_Byte then
            Result := AML_Region_Limit;
            return;
        end if;

        Locate (D, Field, Depth, Region, Result);

        if Result /= Ok then
            return;
        end if;

        Width := Width_For (Flags, First, Count, Region.Length);
        Plan := Datums.Prepare (0, Region.Length, Datums.Bit_Position (First), Datums.Bit_Length (Count), Width);

        if not Datums.Valid (Plan) then
            Result := AML_Region_Limit;
            return;
        end if;

        --  A field wider than an integer reads as a Buffer.
        Wide := Count > Word (Width_Bits (D));

        if Wide then
            New_Bytes (D, Buffer_Kind, Natural ((Count + Bits_Per_Datum_Byte - 1) / Bits_Per_Datum_Byte), Item,
                       Result);

            if Result /= Ok then
                return;
            end if;
        end if;

        for Index in 0 .. Datums.Count (Plan) - 1 loop
            pragma Loop_Invariant (Data_Valid (D));

            Datum := Datums.At_Index (Plan, Index);
            Raw := 0;
            Transfer (D, Field, Depth, Region, Word (Datum.Offset), Width, False, Raw, Result);
            exit when Result /= Ok;

            Bits := Interfaces.Shift_Right (Raw, Datum.First_Bit)
                and (if Datum.Bits = 64 then Word'Last else Interfaces.Shift_Left (1, Datum.Bits) - 1);

            if not Wide then
                if Word (Datum.Source_Bit) < 64 then
                    Number := Number or Interfaces.Shift_Left (Bits, Natural (Datum.Source_Bit));
                end if;
            elsif Is_Bytes (Item) then
                for Bit in 0 .. Datum.Bits - 1 loop
                    declare
                        Position : constant Word := Word (Datum.Source_Bit) + Word (Bit);
                    begin
                        if (Interfaces.Shift_Right (Bits, Bit) and 1) = 1 and then Position <= Word (Natural'Last) then
                            Set_Field_Bit (D.Objects.Bytes.Data, Payload (D, Item), Natural (Position), True);
                        end if;
                    end;
                end loop;
            end if;
        end loop;

        if Result /= Ok then
            Drop (D, Item);
        elsif not Wide then
            Item := Integer_Value (Number);
        end if;
    end Read_Unit_At;

    procedure Write_Unit_At
        (D      : in out Data_State;
         Field  : Object_Id;
         Depth  : Selector_Depth;
         Source : Value;
         Result : in out Status)
    is
        First  : constant Word := D.Objects.Records (Field).A;
        Count  : constant Word := D.Objects.Records (Field).B;
        Flags  : constant Word := D.Objects.Records (Field).C;
        Rule   : constant Datums.Update_Rule := Rule_Of (Flags);
        Region : Geometry;
        Width  : Widths.Access_Width;
        Plan   : Datums.Plan;
        Datum  : Datums.Datum;
        Number : Word := 0;
        Old    : Word;
        Fresh  : Word;
    begin
        if Count = 0 or else Count > Max_Field_Bits or else First > Max_Field_Bits * Bits_Per_Datum_Byte then
            Result := AML_Region_Limit;
            return;
        end if;

        if Source.Kind = Integer_Kind then
            Number := Source.Number;
        elsif not Is_Bytes (Source) then
            Result := AML_Operand_Type;
            return;
        end if;

        Locate (D, Field, Depth, Region, Result);

        if Result /= Ok then
            return;
        end if;

        Width := Width_For (Flags, First, Count, Region.Length);
        Plan := Datums.Prepare (0, Region.Length, Datums.Bit_Position (First), Datums.Bit_Length (Count), Width);

        if not Datums.Valid (Plan) then
            Result := AML_Region_Limit;
            return;
        end if;

        for Index in 0 .. Datums.Count (Plan) - 1 loop
            pragma Loop_Invariant (Data_Valid (D));

            Datum := Datums.At_Index (Plan, Index);
            Fresh := Interfaces.Shift_Left
                (Source_Bits (D, Source, Number, Word (Datum.Source_Bit), Datum.Bits), Datum.First_Bit);
            Old := 0;

            if Datums.Needs_Read (Width, Datum.Mask, Rule) then
                Transfer (D, Field, Depth, Region, Word (Datum.Offset), Width, False, Old, Result);
                exit when Result /= Ok;
            end if;

            Fresh := Datums.Merge (Width, Datum.Mask, Old, Fresh, Rule);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Transfer (D, Field, Depth, Region, Word (Datum.Offset), Width, True, Fresh, Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            exit when Result /= Ok;
        end loop;
    end Write_Unit_At;

    --  A field access begins: the running execution's log goes on with it if
    --  this is the access that waited (the same field, the same way), and is
    --  otherwise started afresh.
    procedure Begin_Access (D : in out Data_State; Field : Object_Id; Writing : Boolean)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Who : constant Execution_Index := D.Running;
    begin
        if Who in Execution_Slot then
            if D.Logs (Who).Field = Field and then D.Logs (Who).Writing = Writing then
                D.Logs (Who).Next := 0;
            else
                Give_Field_Lock (D, Who);
                D.Logs (Who).Field := Field;
                D.Logs (Who).Writing := Writing;
                D.Logs (Who).Done := 0;
                D.Logs (Who).Next := 0;
                D.Logs (Who).Full := False;
            end if;
        end if;
    end Begin_Access;

    --  LockRule Lock (FieldFlags bit 4), on the field or on the fields an
    --  IndexField or BankField writes through: the access holds \_GL.
    Lock_Rule : constant Word := 16#10#;

    function Locks (D : Data_State; Unit : Object_Index) return Boolean is
        (Unit /= No_Object and then (D.Objects.Records (Unit).C and Lock_Rule) /= 0);

    --  A field whose region is in the space whose accesses hold \_GL.
    function In_Locked_Space (D : Data_State; Unit : Object_Index) return Boolean is
        (D.Locked_Space /= No_Space and then Unit /= No_Object
         and then Form_Of (D.Objects.Records (Unit).C) /= Index_Field
         and then Link_1 (D, Unit) /= No_Node
         and then Region_Space_Of (D, Link_1 (D, Unit)) = D.Locked_Space)
        with Pre => Data_Valid (D);

    function Wants_Lock (D : Data_State; Field : Object_Id) return Boolean is
        (Locks (D, Field)
         or else In_Locked_Space (D, Field)
         or else (Form_Of (D.Objects.Records (Field).C) = Index_Field
                  and then (In_Locked_Space (D, Unit_Of (D, Link_1 (D, Field)))
                            or else In_Locked_Space (D, Unit_Of (D, Link_2 (D, Field)))))
         or else (Form_Of (D.Objects.Records (Field).C) = Index_Field
                  and then (Locks (D, Unit_Of (D, Link_1 (D, Field)))
                            or else Locks (D, Unit_Of (D, Link_2 (D, Field)))))
         or else (Form_Of (D.Objects.Records (Field).C) = Bank_Field
                  and then Locks (D, Unit_Of (D, Link_2 (D, Field)))))
        with Pre => Data_Valid (D);

    --  A field access ends: done or failed, its log goes, and \_GL if it held
    --  it; waiting, both stay.
    procedure End_Access (D : in out Data_State; Result : Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Who : constant Execution_Index := D.Running;
    begin
        if Who in Execution_Slot and then Result /= Region_Busy then
            Give_Field_Lock (D, Who);
            D.Logs (Who).Field := No_Object;
            D.Logs (Who).Done := 0;
            D.Logs (Who).Next := 0;
            D.Logs (Who).Full := False;

            if Result = Ok and then D.Step_Accesses < Natural'Last then
                D.Step_Accesses := D.Step_Accesses + 1;
            end if;
        end if;
    end End_Access;

    procedure Read_Unit (D : in out Data_State; Field : Object_Id; Item : out Value; Result : in out Status) is
    begin
        Item := Uninitialized_Value;
        Begin_Access (D, Field, False);

        if Wants_Lock (D, Field) then
            Take_Field_Lock (D, Result);
        end if;

        if Result = Ok then
            Read_Unit_At (D, Field, 0, Item, Result);
        end if;

        End_Access (D, Result);
    end Read_Unit;

    procedure Write_Unit (D : in out Data_State; Field : Object_Id; Source : Value; Result : in out Status) is
    begin
        Begin_Access (D, Field, True);

        if Wants_Lock (D, Field) then
            Take_Field_Lock (D, Result);
        end if;

        if Result = Ok then
            Write_Unit_At (D, Field, 0, Source, Result);
        end if;

        End_Access (D, Result);
    end Write_Unit;

end Fields;
