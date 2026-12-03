-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The AML execution machine.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

with AML_Decode;
with AML_Integers;

package body AML.Core.Machine with SPARK_Mode is

    use type Pool.Reference_Class;

    --  Giving a value up (an in out parameter, Post Uninitialized) clears
    --  the holder's copy, so the same reference cannot be given up twice.
    --  Where the cleared copy is not used again flow analysis says so; each
    --  such call, and only it, is bracketed by pragma Warnings Off and On
    --  for that one message.

    use AML.Exceptions;

    use AML.Opcodes;
    use type Interfaces.Unsigned_8;
    use type Text.Read_Status;
    use type Names.Add_Status;
    use type Pool.Ref_Count;

    ---------------------------------------------------------------------------
    --  Constants
    ---------------------------------------------------------------------------

    --  DefinitionBlock header (ACPI 6.5, 5.2.6).
    Header_Bytes    : constant := 36;
    Length_Offset   : constant := 4;
    Revision_Offset : constant := 8;
    Wide_Revision   : constant := 2;   --  revision 2 and later use 64-bit integers

    --  What Revision returns: this interpreter's build, in ACPICA's form.
    Interpreter_Revision : constant Word := 16#2026_1129#;

    --  MethodFlags (ACPI 6.5, 20.2.5.2).
    Method_Arg_Mask : constant Word := 16#07#;

    Bits_Per_Byte : constant := 8;

    --  The most aliases followed when reading a name.
    Alias_Hops : constant := 16;

    ---------------------------------------------------------------------------
    --  Frame and block context
    ---------------------------------------------------------------------------

    --  An opcode's signature. Only this body reads the opcode table: with
    --  its 512 entries in a proof's context the provers have no steps left
    --  for anything else, so callers see only this function (its contract
    --  keeps the prover from inlining it).
    function Signature_Of (Op : Opcode) return Signature
        with Pre => True;

    function Signature_Of (Op : Opcode) return Signature is
    begin
        return Signatures (Op);
    end Signature_Of;

    function Pending_Base (C : Execution) return Pending_Index is
        (if C.Frame_Top = 0 then 0 else C.Frames (C.Frame_Top).Pending_Base);

    function Block_Base (C : Execution) return Block_Index is
        (if C.Frame_Top = 0 then 0 else C.Frames (C.Frame_Top).Block_Base);

    --  The node a value names, if it is still the one the value was made
    --  for: else No_Node, as if the name had never resolved.
    function Node_Of (D : Data_State; Item : Value) return Node_Index is
        (if Item.Node /= No_Node and then Names.Is_Live (D.Space, Item.Node)
            and then Names.Generation_Of (D.Space, Item.Node) = Item.Generation
         then Item.Node else No_Node);

    --  A field's region or index node (N1) and its data or bank node (N2),
    --  if still the ones it was declared with: else No_Node.
    function Link_1 (D : Data_State; Object : Object_Id) return Node_Index is
        (if D.Objects.Records (Object).N1 /= No_Node
            and then Names.Is_Live (D.Space, D.Objects.Records (Object).N1)
            and then Names.Generation_Of (D.Space, D.Objects.Records (Object).N1) = D.Objects.Records (Object).G1
         then D.Objects.Records (Object).N1 else No_Node);

    function Link_2 (D : Data_State; Object : Object_Id) return Node_Index is
        (if D.Objects.Records (Object).N2 /= No_Node
            and then Names.Is_Live (D.Space, D.Objects.Records (Object).N2)
            and then Names.Generation_Of (D.Space, D.Objects.Records (Object).N2) = D.Objects.Records (Object).G2
         then D.Objects.Records (Object).N2 else No_Node);

    --  A value of Kind naming Node, as it is now.
    function Named (D : Data_State; Kind : Value_Kind; Node : Node_Index) return Value is
        (if Node = No_Node then (Kind => Kind, others => <>)
         else (Kind => Kind, Node => Node, Generation => Names.Generation_Of (D.Space, Node), others => <>));

    --  The call the execution's code runs in, as its owner tag.
    function Current_Owner (C : Execution) return Names.Owner_Tag is
        (if C.Frame_Top = 0 then Names.No_Owner else C.Frames (C.Frame_Top).Owner);

    --  The Timer counts 100 ns ticks (ACPI 6.5, 19.6.141).
    Ticks_Per_Millisecond : constant := 10_000;
    Ticks_Per_Microsecond : constant := 10;

    --  As in ACPICA: a Sleep is at most two seconds (ACPI_MAX_SLEEP); a Stall
    --  over 255 microseconds is refused when it runs; a Wait's timeout is 16
    --  bits, and its largest value waits for ever.
    Longest_Sleep  : constant := 2_000;
    Longest_Stall  : constant := 255;
    Timeout_Mask   : constant Word := 16#FFFF#;
    Wait_For_Ever  : constant Word := 16#FFFF#;

    --  The time Ticks after Now, or the end of time.
    function Later (Now, Ticks : Word) return Word is
        (if Now > Word'Last - Ticks then Word'Last else Now + Ticks);

    --  The scope names resolve in: the innermost block's, else the frame's.
    function Current_Scope (C : Execution) return Node_Id is
        (if C.Block_Top > Block_Base (C) then C.Blocks (C.Block_Top).Scope
         elsif C.Frame_Top > 0 then C.Frames (C.Frame_Top).Scope
         else Names.Root);

    --  What an operator's body may read of the machine besides the data: the
    --  span its code runs in, the scope names resolve in, and whether a
    --  method is running (whose frame owns what it declares). Operators take
    --  this instead of the machine, so they cannot disturb its control state.
    type Context is record
        Span      : Code_Span       := Empty_Span;
        Scope     : Node_Id         := Names.Root;
        In_Method : Boolean         := False;
        Frame     : Frame_Index     := 0;
        Owner     : Names.Owner_Tag := Names.No_Owner;
    end record;

    function Context_Of (C : Execution) return Context is
        (Span      => C.Span,
         Scope     => Current_Scope (C),
         In_Method => C.Frame_Top > 0,
         Frame     => C.Frame_Top,
         Owner     => (if C.Frame_Top > 0 then C.Frames (C.Frame_Top).Owner else Names.No_Owner));

    --  X as a Natural, or Limit if X is Limit or more: an AML-supplied
    --  count or index, bounded by what it indexes.
    function Clamp (X : Word; Limit : Natural) return Natural is
        (Natural'Min (Limit, Natural (Word'Min (X, Word (Limit)))))
        with Post => Clamp'Result <= Limit;

    function Width_Mask (D : Data_State) return Word is
        (if D.Width = Bits_32 then 16#FFFF_FFFF# else Word'Last);

    --  True, an Integer of all ones at the table's width.
    function Truth_Value (D : Data_State) return Value is
        (Integer_Value (Width_Mask (D)));

    function Width_Bits (D : Data_State) return Positive is
        (if D.Width = Bits_32 then 32 else 64);

    function Decode_Width (D : Data_State) return AML_Decode.Integer_Width is
        (if D.Width = Bits_32 then AML_Decode.Bits_32 else AML_Decode.Bits_64);

    ---------------------------------------------------------------------------
    --  Values
    ---------------------------------------------------------------------------

    --  Gives up a holder's reference to Item. Item becomes Uninitialized, so
    --  the same reference cannot be given up twice.
    procedure Drop (D : in out Data_State; Item : in out Value)
        with Pre => Data_Valid (D), Post => Data_Valid (D) and then Item = Uninitialized_Value
    is
    begin
        if Is_Pooled (Item) then
            Pool.Release (D.Objects, Item);
        else
            Item := Uninitialized_Value;
        end if;
    end Drop;

    --  A region node's generation, as the region providers take it: a node
    --  reused after its region went is another region.
    function Generation_Word (D : Data_State; Node : Node_Index) return Word is
        (if Node = No_Node then 0 else Word (Names.Generation_Of (D.Space, Node)));

    --  A String's or Buffer's payload: what byte writes and copies take, so
    --  they touch nothing but the byte arena.
    function Payload (D : Data_State; Item : Value) return Pool.Byte_Payload is
        (D.Objects.Records (Item.Object).Bytes)
        with Pre  => Is_Bytes (Item),
             Post => Payload'Result.Length = Byte_Length (D, Item);

    function Element_Count (D : Data_State; Item : Value) return Natural is
        (if Item.Kind = Package_Kind and then Item.Object /= No_Object
         then Pool.Element_Count (D.Objects, Item.Object) else 0);

    --  A new String or Buffer of Length bytes.
    procedure New_Bytes
        (D      : in out Data_State;
         Kind   : Value_Kind;
         Length : Natural;
         Item   : out Value;
         Result : in out Status)
        with Pre  => Data_Valid (D) and then Kind in String_Kind | Buffer_Kind,
             Post => Data_Valid (D)
                     and then (if Result = Ok then Is_Bytes (Item) and then Item.Kind = Kind
                                   and then Byte_Length (D, Item) = Length)
    is
        Object : Object_Index;
        Done   : Boolean;
    begin
        Item := Uninitialized_Value;

        if Kind = String_Kind then
            Pool.Create_String (D.Objects, Length, Object, Done);
        else
            Pool.Create_Buffer (D.Objects, Length, Object, Done);
        end if;

        if Done then
            Item := (Kind => Kind, Object => Object, others => <>);
        else
            Result := No_Memory;
        end if;
    end New_Bytes;

    --  An independent copy of a String or Buffer.
    procedure Copy_Bytes (D : in out Data_State; Source : Value; Item : out Value; Result : in out Status)
        with Pre  => Data_Valid (D) and then Is_Bytes (Source),
             Post => Data_Valid (D)
    is
        --  Blocks never move, so the source's payload stays good across the
        --  allocation below.
        From : constant Pool.Byte_Payload := Payload (D, Source);
    begin
        New_Bytes (D, Source.Kind, From.Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (D, Item) = From.Length then
            Pool.Copy_Bytes (D.Objects.Bytes.Data, From, 0, Payload (D, Item), 0, From.Length);
        end if;
    end Copy_Bytes;

    --  A new Package whose elements share the source's (each retained).
    procedure Copy_Package (D : in out Data_State; Source : Value; Item : out Value; Result : in out Status)
        with Pre  => Data_Valid (D) and then Source.Kind = Package_Kind and then Source.Object /= No_Object,
             Post => Data_Valid (D)
    is
        Count  : constant Natural := Element_Count (D, Source);
        Object : Object_Index;
        Done   : Boolean;
        Element : Value;
    begin
        Item := Uninitialized_Value;
        Pool.Create_Package (D.Objects, Count, Object, Done);

        if not Done then
            Result := No_Memory;
            return;
        end if;

        Item := (Kind => Package_Kind, Object => Object, others => <>);

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Object /= No_Object);
            exit when I >= Element_Count (D, Source) or else I >= Pool.Element_Count (D.Objects, Object);
            Element := Pool.Element_At (D.Objects, Source.Object, I);
            Pool.Retain (D.Objects.Refs, Element);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Pool.Put_Element (D.Objects, Object, I, Element);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end loop;
    end Copy_Package;

    procedure Make_Buffer (D : in out Data_State; Data : Text.Byte_String; Item : out Value; Result : out Status)
    is
    begin
        Result := Ok;
        New_Bytes (D, Buffer_Kind, Data'Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (D, Item) = Data'Length then
            for I in 0 .. Data'Length - 1 loop
                pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item)
                                       and then Byte_Length (D, Item) = Data'Length);
                Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Item), I, Data (Data'First + I));
            end loop;
        end if;
    end Make_Buffer;

    procedure Make_Empty_Package (D : in out Data_State; Item : out Value; Result : out Status)
    is
        Object : Object_Index;
        Done   : Boolean;
    begin
        Item := Uninitialized_Value;
        Result := Ok;
        Pool.Create_Package (D.Objects, 0, Object, Done);

        if Done then
            Item := (Kind => Package_Kind, Object => Object, others => <>);
        else
            Result := No_Memory;
        end if;
    end Make_Empty_Package;

    --  The Value to keep when storing Source into a Local, Arg or name: a
    --  shared String, Buffer or Package is copied, so later writes through
    --  either holder stay apart; a sole holder's object is simply moved.
    procedure Own (D : in out Data_State; Source : in out Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Copy : Value;
    begin
        if not Is_Pooled (Source) or else D.Objects.Refs (Source.Object) <= 1 then
            return;
        end if;

        if Is_Bytes (Source) then
            Copy_Bytes (D, Source, Copy, Result);
        elsif Source.Kind = Package_Kind then
            Copy_Package (D, Source, Copy, Result);
        else
            return;
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Source);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        Source := Copy;
    end Own;

    ---------------------------------------------------------------------------
    --  Conversions
    ---------------------------------------------------------------------------

    function Hex_Digit (Datum : Byte) return Integer is
        (case Datum is
            when Character'Pos ('0') .. Character'Pos ('9') => Integer (Datum) - Character'Pos ('0'),
            when Character'Pos ('A') .. Character'Pos ('F') => Integer (Datum) - Character'Pos ('A') + 10,
            when Character'Pos ('a') .. Character'Pos ('f') => Integer (Datum) - Character'Pos ('a') + 10,
            when others => -1);

    --  Conversion to Integer (ACPI 6.5, 19.3.5.7): a String is read as
    --  hexadecimal up to its first non-hex character, a Buffer as its first
    --  bytes, little-endian. Explicit (ToInteger, 19.6.140): a String without
    --  a 0x prefix is decimal instead, read up to its first non-digit or the
    --  digit that would overflow the integer width (ACPICA's
    --  AcpiUtExplicitStrtoul64 truncates there).
    procedure To_Integer
        (D        : Data_State;
         Item     : Value;
         Number   : out Word;
         Result   : in out Status;
         Explicit : Boolean := False)
        with Pre => Data_Valid (D)   --  a contract: proved once, not inlined at each call
    is
        Bits_Per_Hex_Digit : constant := 4;
        Decimal_Base       : constant := 10;

        --  C's isspace: space, tab, newline, vertical tab, form feed, return.
        function Is_Space (Datum : Byte) return Boolean is
            (Datum = Character'Pos (' ') or else Datum in 16#09# .. 16#0D#);

        Digit : Integer;
        Count : Natural;
        Start : Natural;
    begin
        Number := 0;

        case Item.Kind is
            when Integer_Kind =>
                Number := Item.Number;

            when String_Kind =>
                --  As ACPICA's AcpiUtImplicitStrtoul64: leading white space,
                --  a 0x prefix and leading zeros are skipped; then hex digits
                --  up to the first other character, at most as many as the
                --  integer width holds (8 or 16; more would overflow).
                Count := Byte_Length (D, Item);
                Start := 0;

                while Start < Count and then Is_Space (Byte_Of (D, Item, Start)) loop
                    pragma Loop_Invariant (Start < Count and then Count = Byte_Length (D, Item));
                    Start := Start + 1;
                end loop;

                if Count - Start >= 2 and then Byte_Of (D, Item, Start) = Character'Pos ('0')
                  and then Byte_Of (D, Item, Start + 1) in Character'Pos ('x') | Character'Pos ('X')
                then
                    Start := Start + 2;
                elsif Explicit then
                    for I in Start .. Count - 1 loop
                        pragma Loop_Invariant (Count = Byte_Length (D, Item) and then Number <= Width_Mask (D));
                        Digit := Hex_Digit (Byte_Of (D, Item, I));
                        exit when Digit not in 0 .. Decimal_Base - 1
                          or else Number > (Width_Mask (D) - Word (Digit)) / Decimal_Base;
                        Number := Number * Decimal_Base + Word (Digit);
                    end loop;

                    return;
                end if;

                while Start < Count and then Byte_Of (D, Item, Start) = Character'Pos ('0') loop
                    pragma Loop_Invariant (Start < Count and then Count = Byte_Length (D, Item));
                    Start := Start + 1;
                end loop;

                for I in Start .. Start + Natural'Min (Count - Start, Width_Bits (D) / Bits_Per_Hex_Digit) - 1 loop
                    exit when I >= Byte_Length (D, Item);
                    Digit := Hex_Digit (Byte_Of (D, Item, I));
                    exit when Digit < 0;
                    Number := Interfaces.Shift_Left (Number, 4) or Word (Digit);
                end loop;

            when Buffer_Kind =>
                Count := Natural'Min (Byte_Length (D, Item), Width_Bits (D) / Bits_Per_Byte);

                for I in reverse 0 .. Count - 1 loop
                    exit when not Is_Bytes (Item) or else I >= Byte_Length (D, Item);
                    Number := Interfaces.Shift_Left (Number, Bits_Per_Byte) or Word (Byte_Of (D, Item, I));
                end loop;

            when others =>
                --  The first failure stands: an operand read that already
                --  failed is not reported again as a type error.
                if Result = Ok then
                    Result := AML_Operand_Type;
                end if;
        end case;

        Number := Number and Width_Mask (D);
    end To_Integer;

    --  An integer as AML's implicit String: uppercase hexadecimal, 8 or 16
    --  digits by integer width.
    procedure Integer_String (D : in out Data_State; Number : Word; Item : out Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Count  : constant Positive := Width_Bits (D) / 4;
        Nibble : Word;
    begin
        New_Bytes (D, String_Kind, Count, Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) or else Byte_Length (D, Item) /= Count then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item) and then Byte_Length (D, Item) = Count);
            Nibble := Interfaces.Shift_Right (Number, 4 * (Count - 1 - I)) and 16#F#;
            Pool.Set_Byte
                (D.Objects.Bytes.Data, Payload (D, Item), I,
                 (if Nibble < 10 then Character'Pos ('0') + Byte (Nibble)
                  else Character'Pos ('A') + Byte (Nibble - 10)));
        end loop;
    end Integer_String;

    --  An integer as AML's implicit Buffer: 4 or 8 bytes, little-endian.
    procedure Integer_Buffer (D : in out Data_State; Number : Word; Item : out Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Count : constant Positive := Width_Bits (D) / Bits_Per_Byte;
    begin
        New_Bytes (D, Buffer_Kind, Count, Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) or else Byte_Length (D, Item) /= Count then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item) and then Byte_Length (D, Item) = Count);
            Pool.Set_Byte
                (D.Objects.Bytes.Data, Payload (D, Item), I,
                 Byte (Interfaces.Shift_Right (Number, Bits_Per_Byte * I) and 16#FF#));
        end loop;
    end Integer_Buffer;

    ---------------------------------------------------------------------------
    --  String formatting (aml-core-machine-formats.adb), following ACPICA's
    --  AcpiExConvertToString and the ACPI 6.5 operator definitions.
    ---------------------------------------------------------------------------

    --  Copies Count bytes of From, from First, into the String or Buffer
    --  Into, from its start. Only byte contents change, so the data stays
    --  valid: proved here once, for every caller.
    procedure Copy_Into
        (D     : in out Data_State;
         From  : Pool.Byte_Payload;
         First : Natural;
         Into  : Value;
         Count : Natural)
        with Pre  => Data_Valid (D) and then Is_Bytes (Into) and then Count <= Byte_Length (D, Into)
                     and then First <= From.Length and then Count <= From.Length - First,
             Post => Data_Valid (D)
    is
    begin
        Pool.Copy_Bytes (D.Objects.Bytes.Data, From, First, Payload (D, Into), 0, Count);
    end Copy_Into;

    package Formats is

        --  ToHexString (Integer): "0x" and hex digits, no leading zeros.
        procedure Hex_Integer (D : in out Data_State; Number : Word; Item : out Value; Result : in out Status)
            with Pre => Data_Valid (D), Post => Data_Valid (D);

        --  ToDecimalString (Integer): decimal digits, no leading zeros.
        procedure Decimal_Integer (D : in out Data_State; Number : Word; Item : out Value; Result : in out Status)
            with Pre => Data_Valid (D), Post => Data_Valid (D);

        --  A Buffer as "0xHH" per byte, joined by Separator: a space for the
        --  implicit conversion, a comma for ToHexString.
        procedure Hex_Buffer
            (D         : in out Data_State;
             Source    : Value;
             Separator : Byte;
             Item      : out Value;
             Result    : in out Status)
            with Pre => Data_Valid (D) and then Is_Bytes (Source), Post => Data_Valid (D);

        --  ToDecimalString (Buffer): each byte in decimal, joined by commas.
        procedure Decimal_Buffer (D : in out Data_State; Source : Value; Item : out Value; Result : in out Status)
            with Pre => Data_Valid (D) and then Is_Bytes (Source), Post => Data_Valid (D);

        --  ToString (Buffer, Length): the bytes up to the first zero or
        --  Limit, whichever comes first.
        procedure Buffer_Text
            (D      : in out Data_State;
             Source : Value;
             Limit  : Word;
             Item   : out Value;
             Result : in out Status)
            with Pre => Data_Valid (D) and then Is_Bytes (Source), Post => Data_Valid (D);

        --  Mid (Source, Index, Length): up to Length bytes from Index, of
        --  Source's own type; empty if Index is past the end.
        procedure Middle
            (D      : in out Data_State;
             Source : Value;
             Index  : Word;
             Length : Word;
             Item   : out Value;
             Result : in out Status)
            with Pre => Data_Valid (D) and then Is_Bytes (Source), Post => Data_Valid (D);

    end Formats;

    package body Formats is separate;

    --  Converts Item in place to Kind (Integer, String or Buffer), taking
    --  over Item's reference.
    procedure Convert (D : in out Data_State; Item : in out Value; Kind : Value_Kind; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Number : Word;
        Output : Value := Uninitialized_Value;
        From   : Pool.Byte_Payload;
    begin
        if Item.Kind = Kind then
            return;
        end if;

        case Kind is
            when Integer_Kind =>
                To_Integer (D, Item, Number, Result);
                Output := Integer_Value (Number);

            when String_Kind =>
                if Item.Kind = Integer_Kind then
                    Integer_String (D, Item.Number, Output, Result);
                elsif Is_Bytes (Item) then
                    --  Buffer to String, implicitly: "0xHH 0xHH ...".
                    Formats.Hex_Buffer (D, Item, Character'Pos (' '), Output, Result);
                else
                    Result := AML_Operand_Type;
                end if;

            when Buffer_Kind =>
                if Item.Kind = Integer_Kind then
                    Integer_Buffer (D, Item.Number, Output, Result);
                elsif Is_Bytes (Item) and then Byte_Length (D, Item) < Natural'Last then
                    --  String to Buffer: the characters, then a zero.
                    From := Payload (D, Item);
                    New_Bytes (D, Buffer_Kind, From.Length + 1, Output, Result);

                    if Result = Ok and then Is_Bytes (Output) and then Byte_Length (D, Output) = From.Length + 1 then
                        Pool.Copy_Bytes (D.Objects.Bytes.Data, From, 0, Payload (D, Output), 0, From.Length);
                    end if;
                else
                    Result := AML_Operand_Type;
                end if;

            when others =>
                Result := AML_Operand_Type;
        end case;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Item);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        Item := Output;
    end Convert;

    ---------------------------------------------------------------------------
    --  Names
    ---------------------------------------------------------------------------

    --  Resolves a NameString read at Path, from Scope, to an existing node.
    procedure Resolve_From (D : Data_State; Scope : Node_Id; Path : Text.Name_Path; Node : out Node_Index)
        with No_Inline   --  keeps proof from copying it into every caller
    is
        Start : Node_Index := (if Path.Absolute then Names.Root else Scope);
    begin
        Node := No_Node;

        for Up in 1 .. Path.Ups loop
            if Start = No_Node or else Names.Parent_Of (D.Space, Start) = No_Node then
                return;
            end if;

            Start := Names.Parent_Of (D.Space, Start);
        end loop;

        if Start = No_Node then
            return;
        end if;

        if Path.Count = 0 then
            Node := Start;
        elsif Path.Count = 1 and then not Path.Absolute and then Path.Ups = 0 then
            Node := Names.Search (D.Space, Start, Text.Segment (D.Code.Data, Path, 1));
        else
            --  Walk the segments; Current is a node by type, never "none".
            declare
                Current : Node_Id := Start;
                Next    : Node_Index;
            begin
                for I in 1 .. Path.Count loop
                    Next := Names.Child (D.Space, Current, Text.Segment (D.Code.Data, Path, I));

                    if Next = No_Node then
                        return;
                    end if;

                    Current := Next;
                end loop;

                Node := Current;
            end;
        end if;
    end Resolve_From;

    --  Resolves a NameString read at Path to an existing node, from the
    --  scope the code runs in.
    procedure Resolve (D : Data_State; Ctx : Context; Path : Text.Name_Path; Node : out Node_Index)
        with No_Inline
    is
    begin
        Resolve_From (D, Ctx.Scope, Path, Node);
    end Resolve;

    procedure Resolve (D : Data_State; C : Execution; Path : Text.Name_Path; Node : out Node_Index) is
    begin
        Resolve (D, Context_Of (C), Path, Node);
    end Resolve;

    --  Resolves all but the last segment of a declaration's name: the new
    --  node's parent and its own segment.
    procedure Resolve_Parent
        (D       : Data_State;
         Ctx     : Context;
         Path    : Text.Name_Path;
         Parent  : out Node_Index;
         Segment : out Name_Segment)
        with No_Inline   --  keeps proof from copying it into every caller
    is
        Start : Node_Index := (if Path.Absolute then Names.Root else Ctx.Scope);
    begin
        Parent := No_Node;
        Segment := 0;

        if Path.Count = 0 then
            return;
        end if;

        for Up in 1 .. Path.Ups loop
            if Start = No_Node or else Names.Parent_Of (D.Space, Start) = No_Node then
                return;
            end if;

            Start := Names.Parent_Of (D.Space, Start);
        end loop;

        for I in 1 .. Path.Count - 1 loop
            exit when Start = No_Node;
            Start := Names.Child (D.Space, Start, Text.Segment (D.Code.Data, Path, I));
        end loop;

        Parent := Start;
        Segment := Text.Segment (D.Code.Data, Path, Path.Count);
    end Resolve_Parent;

    --  Where a declaration goes: the resolved parent and last segment, and
    --  whether a method is running (its frame then owns the new node).
    type Declaration_Site is record
        Parent    : Node_Index      := No_Node;
        Segment   : Name_Segment;
        In_Method : Boolean         := False;
        Owner     : Names.Owner_Tag := Names.No_Owner;
    end record;

    --  Resolves Path for a declaration. Reads the machine only.
    procedure Locate (D : Data_State; Ctx : Context; Path : Text.Name_Path; Site : out Declaration_Site)
        with No_Inline   --  keeps proof from copying it into every caller
    is
    begin
        Resolve_Parent (D, Ctx, Path, Site.Parent, Site.Segment);
        Site.In_Method := Ctx.In_Method;
        Site.Owner := Ctx.Owner;
    end Locate;

    procedure Locate (D : Data_State; C : Execution; Path : Text.Name_Path; Site : out Declaration_Site) is
    begin
        Locate (D, Context_Of (C), Path, Site);
    end Locate;

    --  Adds the node Site names, holding Item (whose reference it takes); in
    --  a method it joins the frame's chain of created nodes. Takes only the
    --  data and the frame's slots, so callers keep every other fact.
    procedure Declare_At
        (D      : in out Data_State;
         Slots  : in out Frame_Slots;
         Site   : Declaration_Site;
         Item   : in out Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D) and then Item = Uninitialized_Value
    is
        Added : Names.Add_Status;
        Head  : Node_Index := (if Site.In_Method then Slots.Owned else No_Node);
    begin
        if Site.Parent = No_Node then
            Result := Not_Found;
            Drop (D, Item);
            return;
        end if;

        Names.Add (D.Space, Site.Parent, Site.Segment, Item, Site.Owner, Head, Added);

        case Added is
            when Names.Added =>
                --  The node holds the reference now.
                Item := Uninitialized_Value;

                if Site.In_Method then
                    Slots.Owned := Head;
                end if;

            when Names.Exists =>
                Result := Already_Exists;
                Drop (D, Item);

            when Names.Full =>
                Result := No_Memory;
                Drop (D, Item);
        end case;
    end Declare_At;

    ---------------------------------------------------------------------------
    --  Buffer fields: Target = the buffer, A = first bit, B = bit count.
    ---------------------------------------------------------------------------

    function Field_Fits (D : Data_State; Field : Object_Id) return Boolean is
        (D.Objects.Records (Field).Target /= No_Object
         and then D.Objects.Records (Field).A <= Word (Natural'Last)
         and then D.Objects.Records (Field).B <= Word (Natural'Last)
         and then D.Objects.Records (Field).A + D.Objects.Records (Field).B
                  <= Word (Pool.Byte_Length (D.Objects, D.Objects.Records (Field).Target)) * Bits_Per_Byte);

    function Field_Bit (D : Data_State; Buffer : Object_Id; Bit : Natural) return Boolean is
        (Bit / Bits_Per_Byte < Pool.Byte_Length (D.Objects, Buffer)
         and then (Pool.Byte_At (D.Objects.Bytes.Data, D.Objects.Records (Buffer).Bytes, Bit / Bits_Per_Byte)
                   and Interfaces.Shift_Left (1, Bit mod Bits_Per_Byte)) /= 0);

    --  Sets or clears bit Bit of Target. Takes only the byte arena, so
    --  callers keep every fact about the data.
    procedure Set_Field_Bit
        (Bytes  : in out Pool.Heap.Byte_Arena;
         Target : Pool.Byte_Payload;
         Bit    : Natural;
         On     : Boolean)
    is
        Offset : constant Natural := Bit / Bits_Per_Byte;
        Mask   : constant Byte := Interfaces.Shift_Left (1, Bit mod Bits_Per_Byte);
        Datum  : Byte;
    begin
        if Offset >= Target.Length then
            return;
        end if;

        Datum := Pool.Byte_At (Bytes, Target, Offset);
        Datum := (if On then Datum or Mask else Datum and not Mask);
        Pool.Set_Byte (Bytes, Target, Offset, Datum);
    end Set_Field_Bit;

    --  A field's value: an Integer if it fits the integer width, else a
    --  Buffer of its bytes.
    procedure Read_Field (D : in out Data_State; Field : Object_Id; Item : out Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Buffer : Object_Index;
        First  : Natural;
        Count  : Natural;
        Number : Word := 0;
    begin
        Item := Uninitialized_Value;

        if not Field_Fits (D, Field) then
            Result := AML_Buffer_Limit;
            return;
        end if;

        Buffer := D.Objects.Records (Field).Target;
        First := Natural (D.Objects.Records (Field).A);
        Count := Natural (D.Objects.Records (Field).B);

        if Count <= Width_Bits (D) and then D.Objects.Records (Field).C /= Whole_Buffer_Field then
            for I in reverse 0 .. Count - 1 loop
                Number := Interfaces.Shift_Left (Number, 1)
                    or (if Buffer /= No_Object and then I <= Natural'Last - First
                          and then Field_Bit (D, Buffer, First + I) then 1 else 0);
            end loop;

            Item := Integer_Value (Number);
            return;
        end if;

        New_Bytes (D, Buffer_Kind, Count / Bits_Per_Byte + (if Count mod Bits_Per_Byte = 0 then 0 else 1), Item,
                   Result);

        if Result /= Ok or else not Is_Bytes (Item) or else Buffer = No_Object then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item));
            exit when I > Natural'Last - First;

            if Field_Bit (D, Buffer, First + I) then
                Set_Field_Bit (D.Objects.Bytes.Data, Payload (D, Item), I, True);
            end if;
        end loop;
    end Read_Field;

    --  Writes Item (converted to an Integer, or taken as bytes) into a
    --  field, zero-extending or truncating to the field's width.
    procedure Write_Field (D : in out Data_State; Field : Object_Id; Item : Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Buffer : Object_Index;
        First  : Natural;
        Count  : Natural;
        Number : Word;
    begin
        if not Field_Fits (D, Field) then
            Result := AML_Buffer_Limit;
            return;
        end if;

        Buffer := D.Objects.Records (Field).Target;
        First := Natural (D.Objects.Records (Field).A);
        Count := Natural (D.Objects.Records (Field).B);

        if Buffer = No_Object then
            return;
        end if;

        --  As ACPICA's AcpiExWriteDataToField: a Buffer's bytes, a String's
        --  characters (not converted), or an Integer's value.
        if Is_Bytes (Item) then
            for I in 0 .. Count - 1 loop
                exit when I > Natural'Last - First;
                Set_Field_Bit
                    (D.Objects.Bytes.Data, D.Objects.Records (Buffer).Bytes, First + I,
                     I / Bits_Per_Byte < Byte_Length (D, Item) and then Field_Bit (D, Item.Object, I));
            end loop;
        else
            To_Integer (D, Item, Number, Result);

            for I in 0 .. Count - 1 loop
                exit when I > Natural'Last - First;
                Set_Field_Bit
                    (D.Objects.Bytes.Data, D.Objects.Records (Buffer).Bytes, First + I,
                     I < 64 and then (Interfaces.Shift_Right (Number, I) and 1) = 1);
            end loop;
        end if;
    end Write_Field;

    ---------------------------------------------------------------------------
    --  Operation regions and field units (aml-core-machine-fields.adb)
    --
    --  Region object: A = address space ID, B = base address, C = length in
    --  bytes. A DataTableRegion uses ACPICA's internal space ID and its base
    --  is the table's first byte in the code arena.
    --
    --  Field unit object: A = first bit, B = bit count, C = Field_Flags
    --  (Packed_Flags below), N1 = its region (Index_Field: the index
    --  field), N2 = the bank selector field (Bank_Field) or the data field
    --  (Index_Field), Held = the bank value.
    ---------------------------------------------------------------------------

    type Field_Form is (Ordinary_Field, Bank_Field, Index_Field);

    Data_Table_Space : constant Byte := 16#7E#;

    --  Field_Flags (ACPI 6.5, 20.2.5.2): AccessType in bits 0 .. 3, LockRule
    --  in bit 4, UpdateRule in bits 5 .. 6; the field's form above them.
    Form_Shift : constant := 16;

    function Packed_Flags (Flags : Word; Form : Field_Form) return Word is
        ((Flags and 16#FF#) or Interfaces.Shift_Left (Word (Field_Form'Pos (Form)), Form_Shift));

    --  The longest field AML can declare: a field length is a PkgLength-style
    --  count of at most 28 bits.
    Max_Field_Bits : constant := 2 ** 28 - 1;

    function Deeper (Depth : Word) return Word is
        (if Depth = Word'Last then Depth else Depth + 1);

    --  Lets the FACS lock go with \_GL's last holding.
    procedure Give_Hardware (D : Data_State; Mutex : Object_Id) is
        Outcome : Region_Outcome;
    begin
        if Mutex = D.Global_Lock then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "a release cannot be refused in a way AML could act on");
            Global_Lock (False, Outcome);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Give_Hardware;

    ---------------------------------------------------------------------------
    --  \_GL for a field access with LockRule Lock, as ACPICA's
    --  AcpiExAcquireGlobalLock: the Mutex (by the running execution, nested
    --  in any holding of its own, no sync level) and the FACS lock with its
    --  first holding. Held, it stays held while the access waits on a
    --  region, and goes when the access ends or its execution is abandoned.
    ---------------------------------------------------------------------------

    --  Takes \_GL for the running execution's field access: another
    --  execution holding the Mutex, or firmware the FACS lock, makes the
    --  access wait (Region_Busy; Busy_On names the Mutex in the first case).
    procedure Take_Field_Lock (D : in out Data_State; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Lock    : constant Object_Index := D.Global_Lock;
        Outcome : Region_Outcome;
    begin
        if Lock = No_Object or else D.Running not in Execution_Slot or else D.Logs (D.Running).Locked then
            return;
        end if;

        --  A wait now, after another access this step completed, would do
        --  that one again.
        if Pool.Lock_Depth (D.Objects, Lock) > 0 and then Pool.Lock_Owner (D.Objects, Lock) /= D.Running then
            D.Busy_On := Lock;
            Result := (if D.Step_Accesses = 0 then Region_Busy else AML_Internal);
            return;
        end if;

        if Pool.Lock_Depth (D.Objects, Lock) = 0 then
            Global_Lock (True, Outcome);

            if Outcome = Busy then
                D.Busy_On := No_Object;
                D.Busy_Space := Global_Lock_Space;
                Result := (if D.Step_Accesses = 0 then Region_Busy else AML_Internal);
                return;
            end if;

            Pool.Set_Lock (D.Objects, Lock, 1, 0, No_Object);
            Pool.Set_Owner (D.Objects, Lock, D.Running);
        else
            Pool.Set_Lock
                (D.Objects, Lock, Deeper (Pool.Lock_Depth (D.Objects, Lock)), Pool.Lock_Origin (D.Objects, Lock),
                 Pool.Lock_Next (D.Objects, Lock));
        end if;

        D.Logs (D.Running).Locked := True;
    end Take_Field_Lock;

    --  Gives back \_GL if Who's field access took it.
    procedure Give_Field_Lock (D : in out Data_State; Who : Execution_Slot)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Lock  : constant Object_Index := D.Global_Lock;
        Depth : Word;
    begin
        if Lock = No_Object or else not D.Logs (Who).Locked then
            return;
        end if;

        D.Logs (Who).Locked := False;
        Depth := Pool.Lock_Depth (D.Objects, Lock);

        if Depth > 1 then
            Pool.Set_Lock
                (D.Objects, Lock, Depth - 1, Pool.Lock_Origin (D.Objects, Lock), Pool.Lock_Next (D.Objects, Lock));
        elsif Depth = 1 then
            Pool.Set_Lock (D.Objects, Lock, 0, 0, No_Object);
            Give_Hardware (D, Lock);
        end if;
    end Give_Field_Lock;

    --  An execution abandoned (failed, unwound) gives up its field access in
    --  progress: the log goes, with \_GL if the access held it.
    procedure Abandon_Access (D : in out Data_State; Who : Execution_Index)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
    begin
        if Who in Execution_Slot then
            Give_Field_Lock (D, Who);
            D.Logs (Who).Field := No_Object;
            D.Logs (Who).Done := 0;
            D.Logs (Who).Next := 0;
            D.Logs (Who).Full := False;
        end if;
    end Abandon_Access;

    package Fields is

        procedure Read_Unit (D : in out Data_State; Field : Object_Id; Item : out Value; Result : in out Status)
            with Pre => Data_Valid (D), Post => Data_Valid (D);

        procedure Write_Unit (D : in out Data_State; Field : Object_Id; Source : Value; Result : in out Status)
            with Pre => Data_Valid (D), Post => Data_Valid (D);

    end Fields;

    package body Fields is separate;

    ---------------------------------------------------------------------------
    --  Reading named objects
    ---------------------------------------------------------------------------

    --  The value a name evaluates to, owned by the caller.
    procedure Read_Node (D : in out Data_State; Node : Node_Id; Item : out Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Current : Node_Id := Node;
        Held    : Value;
    begin
        Item := Uninitialized_Value;

        for Hop in 1 .. Alias_Hops loop
            Held := Names.Value_Of (D.Space, Current);
            exit when Held.Kind /= Alias_Kind or else Node_Of (D, Held) = No_Node;
            Current := Node_Of (D, Held);
        end loop;

        case Held.Kind is
            when Buffer_Field_Kind =>
                if Held.Object = No_Object then
                    Result := AML_Operand_Type;
                else
                    Read_Field (D, Held.Object, Item, Result);
                end if;

            when Field_Unit_Kind =>
                if Held.Object = No_Object then
                    Result := AML_Operand_Type;
                else
                    Fields.Read_Unit (D, Held.Object, Item, Result);
                end if;

            when Uninitialized =>
                Result := AML_Uninitialized_Local;

            when others =>
                Item := Held;
                Pool.Retain (D.Objects.Refs, Item);
        end case;
    end Read_Node;

    ---------------------------------------------------------------------------
    --  Storing
    ---------------------------------------------------------------------------

    --  Store into a named object (ACPI 6.5, 19.3.5.8): Integers, Strings
    --  and Buffers keep their type, converting the source; a Buffer is
    --  overwritten in place, so fields over it stay valid; a buffer field
    --  or field unit is written through; a Device, Event, Mutex, Region,
    --  power resource, Processor or ThermalZone, or a Package given anything
    --  but a Package, refuses it (AE_AML_TARGET_TYPE); anything else is
    --  replaced. Takes over Source's reference.
    procedure Store_To_Node (D : in out Data_State; Node : Node_Id; Source : in out Value; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D) and then Source = Uninitialized_Value
    is
        Held   : constant Value := Names.Value_Of (D.Space, Node);
        Work   : Value := Source;
        Old    : Value;
        Length : Natural;
    begin
        --  Work holds the reference now; each branch gives it up once.
        Source := Uninitialized_Value;

        case Held.Kind is
            when Integer_Kind | String_Kind =>
                Convert (D, Work, Held.Kind, Result);
                Own (D, Work, Result);

            when Buffer_Kind =>
                --  ACPICA (AcpiExStoreBufferToBuffer): an empty Buffer takes
                --  the source's length; any other keeps its own.
                if Is_Bytes (Held) then
                    if Work.Kind in Integer_Kind | String_Kind then
                        Convert (D, Work, Buffer_Kind, Result);
                    end if;

                    if Result = Ok and then Is_Bytes (Work) and then Byte_Length (D, Held) = 0 then
                        Own (D, Work, Result);
                    elsif Result = Ok and then Is_Bytes (Work) then
                        Length := Natural'Min (Byte_Length (D, Work), Byte_Length (D, Held));

                        for I in 0 .. Byte_Length (D, Held) - 1 loop
                            exit when I >= Byte_Length (D, Held);
                            Pool.Set_Byte
                                (D.Objects.Bytes.Data, Payload (D, Held), I,
                                 (if I < Length and then I < Byte_Length (D, Work) then Byte_Of (D, Work, I) else 0));
                        end loop;
                    elsif Result = Ok then
                        Result := AML_Operand_Type;
                    end if;

                    if Result /= Ok or else Byte_Length (D, Held) > 0 then
                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Drop (D, Work);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                        return;
                    end if;
                else
                    Own (D, Work, Result);
                end if;

            when Buffer_Field_Kind =>
                if Held.Object /= No_Object then
                    Write_Field (D, Held.Object, Work, Result);
                end if;

                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Work);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                return;

            when Field_Unit_Kind =>
                if Held.Object /= No_Object then
                    Fields.Write_Unit (D, Held.Object, Work, Result);
                end if;

                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Work);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                return;

            --  As ACPICA's AcpiExStoreObjectToNode: these have no value to
            --  store over, and a Package takes only a Package.
            when Device_Kind | Event_Kind | Mutex_Kind | Region_Kind | Power_Resource_Kind | Processor_Kind
               | Thermal_Zone_Kind =>
                Result := AML_Target_Type;

            when Package_Kind =>
                if Work.Kind = Package_Kind then
                    Own (D, Work, Result);
                else
                    Result := AML_Target_Type;
                end if;

            when others =>
                Own (D, Work, Result);
        end case;

        if Result /= Ok then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Work);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        Names.Replace (D.Space, Node, Work, Old);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Old);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Store_To_Node;

    --  Stores Source into a named object without implicit conversion, as a
    --  store through an Arg's RefOf reference does (ACPI 6.5, 19.3.5.8;
    --  ACPICA AcpiDsStoreObjectToLocal) and CopyObject does: a field or
    --  buffer field is written through, anything else is replaced. A store
    --  (not CopyObject: Checked) into an object without a value, or into a
    --  Package from anything but a Package, is AE_AML_TARGET_TYPE, as in
    --  ACPICA's AcpiExStoreObjectToNode. Takes over Source's reference.
    procedure Store_Unconverted
        (D       : in out Data_State;
         Node    : Node_Id;
         Source  : in out Value;
         Checked : Boolean;
         Result  : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D) and then Source = Uninitialized_Value
    is
        Work : Value := Source;
        Old  : Value;
        Kind : constant Value_Kind := Names.Value_Of (D.Space, Node).Kind;
    begin
        Source := Uninitialized_Value;

        if Checked
          and then (Kind in Device_Kind | Event_Kind | Mutex_Kind | Region_Kind | Power_Resource_Kind | Processor_Kind
                           | Thermal_Zone_Kind
                    or else (Kind = Package_Kind and then Work.Kind /= Package_Kind))
        then
            Result := AML_Target_Type;
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Work);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        if Names.Value_Of (D.Space, Node).Kind in Buffer_Field_Kind | Field_Unit_Kind then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Store_To_Node (D, Node, Work, Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        Own (D, Work, Result);

        if Result /= Ok then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Work);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Names.Replace (D.Space, Node, Work, Old);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Old);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Store_Unconverted;

    --  Hands a stored value's text to Debug_Output: an Integer in hex, a
    --  String as itself, a Buffer as "0xHH 0xHH ...", anything else by kind.
    Debug_Text_Limit : constant := 4_096;

    --  The characters of a String or Buffer, up to Debug_Text_Limit.
    function Text_Of (D : Data_State; Item : Value) return String
        with Pre => Is_Bytes (Item)
    is
        Length : constant Natural := Natural'Min (Byte_Length (D, Item), Debug_Text_Limit);
    begin
        return [for I in 1 .. Length => Character'Val (Byte_Of (D, Item, I - 1))];
    end Text_Of;

    procedure Show_Debug (D : in out Data_State; Item : Value)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Shown   : Value := Uninitialized_Value;
        Outcome : Status := Ok;
    begin
        case Item.Kind is
            when Integer_Kind =>
                Formats.Hex_Integer (D, Item.Number, Shown, Outcome);

            when String_Kind =>
                Shown := Item;
                Pool.Retain (D.Objects.Refs, Shown);

            when Buffer_Kind =>
                if Is_Bytes (Item) then
                    Formats.Hex_Buffer (D, Item, Character'Pos (' '), Shown, Outcome);
                end if;

            when others =>
                Debug_Output ("[" & (case Item.Kind is
                                        when Package_Kind => "Package",
                                        when Reference_Kind => "Reference",
                                        when Uninitialized => "Uninitialized",
                                        when Device_Kind => "Device",
                                        when Event_Kind => "Event",
                                        when Method_Kind => "Method",
                                        when Mutex_Kind => "Mutex",
                                        when Region_Kind => "Operation Region",
                                        when Power_Resource_Kind => "Power Resource",
                                        when Processor_Kind => "Processor",
                                        when Thermal_Zone_Kind => "Thermal Zone",
                                        when Field_Unit_Kind => "Field Unit",
                                        when Buffer_Field_Kind => "Buffer Field",
                                        when Table_Handle_Kind => "DDB Handle",
                                        when others => "Object") & "]");
                return;
        end case;

        if Outcome = Ok and then Is_Bytes (Shown) then
            Debug_Output (Text_Of (D, Shown));
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Shown);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Show_Debug;

    --  A Slot_Reference's A: Locals 0 .. 7, Args 16 + 0 .. 6.
    Arg_Slot_Base : constant Word := 16;

    --  Where a Slot_Reference points, if the call it was made in is still
    --  running (its frame's slots carry the same call tag); otherwise Live
    --  is False and the reference names nothing.
    procedure Locate_Slot
        (D        : Data_State;
         Slots    : Slot_Stack;
         Ref      : Object_Id;
         Live     : out Boolean;
         Frame_Of : out Frame_Index;
         Is_Arg   : out Boolean;
         Arg      : out Arg_Number;
         Local    : out Local_Number)
        with Pre => Data_Valid (D)
    is
        Code  : constant Word := D.Objects.Records (Ref).A;
        Frame : constant Word := D.Objects.Records (Ref).B;
        Tag   : constant Word := D.Objects.Records (Ref).C;
    begin
        Live := False;
        Frame_Of := 0;
        Is_Arg := Code >= Arg_Slot_Base;
        Arg := 0;
        Local := 0;

        if Frame = 0 or else Frame > Word (Call_Depth) then
            return;
        end if;

        Frame_Of := Clamp (Frame, Call_Depth);

        if (Is_Arg and then Code - Arg_Slot_Base > Word (Arg_Number'Last))
          or else (not Is_Arg and then Code > Word (Local_Number'Last))
        then
            return;
        end if;

        if Is_Arg then
            Arg := Arg_Number (Code - Arg_Slot_Base);
        else
            Local := Local_Number (Code);
        end if;

        Live := Slots (Frame_Of).Owner /= Names.No_Owner and then Word (Slots (Frame_Of).Owner) = Tag;
    end Locate_Slot;

    --  The value a Slot_Reference's slot holds, owned by the caller.
    procedure Read_Slot
        (D      : in out Data_State;
         Slots  : Slot_Stack;
         Ref    : Object_Id;
         Item   : out Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Live     : Boolean;
        Frame_Of : Frame_Index;
        Is_Arg   : Boolean;
        Arg      : Arg_Number;
        Local    : Local_Number;
    begin
        Item := Uninitialized_Value;
        Locate_Slot (D, Slots, Ref, Live, Frame_Of, Is_Arg, Arg, Local);

        if not Live then
            Result := AML_Operand_Type;
            return;
        end if;

        Item := (if Is_Arg then Slots (Frame_Of).Args (Arg) else Slots (Frame_Of).Locals (Local));

        if Item.Kind = Uninitialized then
            Result := (if Is_Arg then AML_Uninitialized_Arg else AML_Uninitialized_Local);
            Item := Uninitialized_Value;
        else
            Pool.Retain (D.Objects.Refs, Item);
        end if;
    end Read_Slot;

    --  Stores Source (whose reference this takes) into a Slot_Reference's
    --  slot, as storing into that Local or Arg directly would.
    procedure Write_Slot
        (D      : in out Data_State;
         Slots  : in out Slot_Stack;
         Ref    : Object_Id;
         Source : in out Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D) and then Source = Uninitialized_Value
    is
        Work     : Value := Source;
        Old      : Value;
        Live     : Boolean;
        Frame_Of : Frame_Index;
        Is_Arg   : Boolean;
        Arg      : Arg_Number;
        Local    : Local_Number;
    begin
        Source := Uninitialized_Value;
        Locate_Slot (D, Slots, Ref, Live, Frame_Of, Is_Arg, Arg, Local);

        if not Live then
            Result := AML_Operand_Type;
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Work);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        Own (D, Work, Result);

        if Is_Arg then
            Old := Slots (Frame_Of).Args (Arg);
            Slots (Frame_Of).Args (Arg) := Work;
        else
            Old := Slots (Frame_Of).Locals (Local);
            Slots (Frame_Of).Locals (Local) := Work;
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Old);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Write_Slot;

    --  A store into a named object: as Store_To_Node, except for an explicit
    --  operator's target (Fixed: ToBCD, FromBCD, ToBuffer, ToDecimalString,
    --  ToHexString, ToInteger, ToString; ACPICA's ARGI_FIXED_TARGET), where a
    --  named Integer, String or Buffer of another type is replaced by the
    --  result, type and all, unconverted (AcpiExConvertToTargetType: "store
    --  over existing type"); a field still converts.
    procedure Store_To_Named
        (D      : in out Data_State;
         Node   : Node_Id;
         Source : in out Value;
         Fixed  : Boolean;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D) and then Source = Uninitialized_Value
    is
        Kind : constant Value_Kind := Names.Value_Of (D.Space, Node).Kind;
    begin
        if Fixed and then Kind in Integer_Kind | String_Kind | Buffer_Kind and then Source.Kind /= Kind then
            Store_Unconverted (D, Node, Source, True, Result);
        else
            Store_To_Node (D, Node, Source, Result);
        end if;
    end Store_To_Named;

    --  Stores Source into a Target operand, taking over its reference. Each
    --  branch gives the reference up exactly once.
    procedure Store_To
        (D       : in out Data_State;
         Slots   : in out Slot_Stack;
         Frame   : Frame_Index;
         Target  : Value;
         Source  : in out Value;
         Result  : in out Status;
         Checked : Boolean := True;    --  False for CopyObject: no target type is refused
         Fixed   : Boolean := False)   --  an explicit operator's target: see Store_To_Named
        with Pre => Data_Valid (D), Post => Data_Valid (D) and then Source = Uninitialized_Value
    is
        Work   : Value := Source;
        Old    : Value;
        Ref    : Object_Index;
        Index  : Natural;
        Number : Word;
    begin
        --  Work holds the reference now; each branch gives it up once.
        Source := Uninitialized_Value;

        case Target.Kind is
            when No_Target =>
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Work);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            when Integer_Kind =>
                --  A store to a constant does nothing (ACPICA's AcpiExStore);
                --  to any other value it is AE_AML_OPERAND_TYPE.
                if not Target.From_Constant then
                    Result := AML_Operand_Type;
                end if;

                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Work);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            when Debug_Kind =>
                Show_Debug (D, Work);
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Work);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            when Local_Slot | Arg_Slot =>
                if Frame = 0
                  or else Target.Number > Word (if Target.Kind = Local_Slot then Local_Number'Last else Arg_Number'Last)
                then
                    Result := AML_Operand_Type;
                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                    Drop (D, Work);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                    return;
                end if;

                --  An Arg holding a RefOf reference is stored through, unconverted;
                --  a Local is simply overwritten (ACPICA AcpiDsStoreObjectToLocal).
                if Target.Kind = Arg_Slot
                  and then Slots (Frame).Args (Arg_Number (Target.Number)).Kind = Reference_Kind
                then
                    Ref := Slots (Frame).Args (Arg_Number (Target.Number)).Object;

                    if Ref = No_Object
                      and then Node_Of (D, Slots (Frame).Args (Arg_Number (Target.Number))) /= No_Node
                    then
                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Store_Unconverted
                            (D, Node_Of (D, Slots (Frame).Args (Arg_Number (Target.Number))), Work, Checked, Result);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                        return;
                    elsif Ref /= No_Object and then D.Objects.Records (Ref).Class = Pool.Named_Reference
                      and then D.Objects.Records (Ref).N1 /= No_Node
                    then
                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Store_Unconverted (D, D.Objects.Records (Ref).N1, Work, Checked, Result);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                        return;
                    elsif Ref /= No_Object and then D.Objects.Records (Ref).Class = Pool.Slot_Reference then
                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Write_Slot (D, Slots, Ref, Work, Result);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                        return;
                    end if;
                end if;

                Own (D, Work, Result);

                if Target.Kind = Local_Slot then
                    Old := Slots (Frame).Locals (Local_Number (Target.Number));
                    Slots (Frame).Locals (Local_Number (Target.Number)) := Work;
                else
                    Old := Slots (Frame).Args (Arg_Number (Target.Number));
                    Slots (Frame).Args (Arg_Number (Target.Number)) := Work;
                end if;

                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Old);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            when Name_Target =>
                if Node_Of (D, Target) = No_Node then
                    Result := Not_Found;
                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                    Drop (D, Work);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                else
                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                    Store_To_Named (D, Node_Of (D, Target), Work, Fixed, Result);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                end if;

            when Reference_Kind =>
                Ref := Target.Object;

                if Ref = No_Object then
                    --  A plain reference to a named object.
                    if Node_Of (D, Target) = No_Node then
                        Result := AML_Operand_Type;
                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Drop (D, Work);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                    else
                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Store_To_Named (D, Node_Of (D, Target), Work, Fixed, Result);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                    end if;

                    return;
                end if;

                Index := (if D.Objects.Records (Ref).A <= Word (Natural'Last)
                          then Natural (D.Objects.Records (Ref).A) else Natural'Last);

                case D.Objects.Records (Ref).Class is
                    when Pool.Element_Reference =>
                        --  Copy first: copying can allocate, and the index is
                        --  checked against the package as it is when stored.
                        Own (D, Work, Result);

                        declare
                            Package_Object : constant Object_Index := D.Objects.Records (Ref).Target;
                        begin
                            if Package_Object /= No_Object
                              and then Index < Pool.Element_Count (D.Objects, Package_Object)
                            then
                                pragma Warnings
                                    (GNATprove, Off, "* is set by * but not used after the call",
                                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                                Pool.Put_Element (D.Objects, Package_Object, Index, Work);
                                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                            else
                                Result := AML_Package_Limit;
                                pragma Warnings
                                    (GNATprove, Off, "* is set by * but not used after the call",
                                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                                Drop (D, Work);
                                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                            end if;
                        end;

                    when Pool.Byte_Reference =>
                        To_Integer (D, Work, Number, Result);

                        declare
                            Buffer : constant Object_Index := D.Objects.Records (Ref).Target;
                        begin
                            if Buffer /= No_Object and then Index < Pool.Byte_Length (D.Objects, Buffer) then
                                Pool.Set_Byte
                                    (D.Objects.Bytes.Data, D.Objects.Records (Buffer).Bytes, Index,
                                     Byte (Number and 16#FF#));
                            else
                                Result := AML_Buffer_Limit;
                            end if;
                        end;

                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Drop (D, Work);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

                    when Pool.Named_Reference =>
                        if D.Objects.Records (Ref).N1 = No_Node then
                            Result := AML_Operand_Type;
                            pragma Warnings
                                (GNATprove, Off, "* is set by * but not used after the call",
                                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                            Drop (D, Work);
                            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                        else
                            pragma Warnings
                                (GNATprove, Off, "* is set by * but not used after the call",
                                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                            Store_To_Node (D, D.Objects.Records (Ref).N1, Work, Result);
                            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                        end if;

                    when Pool.Slot_Reference =>
                        --  RefOf (LocalX/ArgX): the store goes to that Local or Arg.
                        pragma Warnings
                            (GNATprove, Off, "* is set by * but not used after the call",
                             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                        Write_Slot (D, Slots, Ref, Work, Result);
                        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                end case;

            when others =>
                Result := AML_Operand_Type;
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Work);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end case;
    end Store_To;

    --  The current value a SuperName operand names, owned by the caller.
    procedure Read_Target
        (D      : in out Data_State;
         Slots  : Slot_Stack;
         Frame  : Frame_Index;
         Target : Value;
         Item   : out Value;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
    begin
        Item := Uninitialized_Value;

        case Target.Kind is
            when Local_Slot | Arg_Slot =>
                if Frame = 0 then
                    Result := AML_Operand_Type;
                    return;
                end if;

                if Target.Kind = Local_Slot and then Target.Number <= Word (Local_Number'Last) then
                    Item := Slots (Frame).Locals (Local_Number (Target.Number));
                elsif Target.Kind = Arg_Slot and then Target.Number <= Word (Arg_Number'Last) then
                    Item := Slots (Frame).Args (Arg_Number (Target.Number));
                end if;

                if Item.Kind = Uninitialized then
                    Result := (if Target.Kind = Arg_Slot then AML_Uninitialized_Arg else AML_Uninitialized_Local);
                else
                    Pool.Retain (D.Objects.Refs, Item);
                end if;

            when Name_Target =>
                if Node_Of (D, Target) = No_Node then
                    Result := Not_Found;
                else
                    Read_Node (D, Node_Of (D, Target), Item, Result);
                end if;

            when others =>
                Item := Target;
                Pool.Retain (D.Objects.Refs, Item);
        end case;
    end Read_Target;

    ---------------------------------------------------------------------------
    --  Results
    ---------------------------------------------------------------------------

    --  The routines below take only the parts of the machine they change,
    --  and say which pending operators they leave as they were, so callers
    --  keep every other fact about the machine.

    --  Hands a finished value to whatever is waiting for it: the top pending
    --  operator above Base, else (Outermost) the evaluation's result; a
    --  statement's own value is dropped. An operator above Base is still
    --  collecting operands; none of them has started a method call.
    procedure Push_Result
        (D         : in out Data_State;
         Final     : in out Value;
         Pending   : in out Pending_Stack;
         Started   : Start_Stack;
         Top       : Pending_Index;
         Base      : Pending_Index;
         Outermost : Boolean;
         Item      : in out Value)
        with Pre  => Data_Valid (D) and then Stack_Valid (Pending, Started, Top)
                     and then (Top <= Base or else (Has_Room (Pending, Top) and then Started (Top) = 0)),
             Post => Data_Valid (D) and then Stack_Valid (Pending, Started, Top) and then Item = Uninitialized_Value
                     and then (for all I in 1 .. Top =>
                                   (if I < Top or else Top <= Base then Pending (I) = Pending'Old (I))
                                   and then Pending (I).Kind = Pending'Old (I).Kind)
    is
        Old : Value;
    begin
        if Top <= Base then
            if Outermost then
                Old := Final;
                Final := Item;
                Item := Uninitialized_Value;
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Old);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            else
                Drop (D, Item);
            end if;

            return;
        end if;

        if Pending (Top).Kind = Package_Build then
            if Pending (Top).Built /= No_Object
              and then Pending (Top).Filled < Pool.Element_Count (D.Objects, Pending (Top).Built)
            then
                Pool.Put_Element (D.Objects, Pending (Top).Built, Pending (Top).Filled, Item);
            else
                Drop (D, Item);
            end if;

            if Pending (Top).Filled < Natural'Last then
                Pending (Top).Filled := Pending (Top).Filled + 1;
            end if;
        else
            Pending (Top).Operands (Pending (Top).Collected + 1) := Item;
            Pending (Top).Collected := Pending (Top).Collected + 1;
            Item := Uninitialized_Value;
        end if;
    end Push_Result;

    --  Rewrites the top operator in place (Load, LoadTable and VarPackage
    --  become an invocation or a package builder). An operator that has not
    --  started a call has no part in the stack's invariant, so any entry
    --  can take its place; only the stack is passed, so the rest of the
    --  execution is plainly unchanged.
    procedure Replace_Top
        (Pending : in out Pending_Stack;
         Started : Start_Stack;
         Top     : Pending_Index;
         Item    : Pending_Operator)
        with Pre  => Top > 0 and then Stack_Valid (Pending, Started, Top) and then Started (Top) = 0,
             Post => Stack_Valid (Pending, Started, Top)
    is
    begin
        Pending (Top) := Item;
    end Replace_Top;

    --  Starts a pending operator above the current top. A new operator has
    --  not started any method call.
    procedure Push_Pending
        (Pending : in out Pending_Stack;
         Started : in out Start_Stack;
         Top     : in out Pending_Index;
         Item    : Pending_Operator;
         Result  : in out Status)
        with Pre  => Stack_Valid (Pending, Started, Top) and then Has_Room (Pending, Top),
             Post => Stack_Valid (Pending, Started, Top)
                     and then (if Top'Old < Pending_Depth then Top = Top'Old + 1 and then Result = Result'Old)
                     and then (Top = Top'Old
                               or else (Top > 0 and then Top - 1 = Top'Old and then Pending (Top) = Item
                                        and then Started (Top) = 0))
                     and then (for all I in 1 .. Top'Old =>
                                   Pending (I) = Pending'Old (I) and then Started (I) = Started'Old (I))
    is
    begin
        if Top = Pending_Depth then
            Result := AML_Method_Limit;
            return;
        end if;

        Top := Top + 1;
        Pending (Top) := Item;
        Started (Top) := 0;
    end Push_Pending;

    --  Drops the top pending operator's operands and removes it.
    procedure Pop_Pending
        (D       : in out Data_State;
         Pending : in out Pending_Stack;
         Started : Start_Stack;
         Top     : in out Pending_Index)
        with Pre  => Data_Valid (D) and then Stack_Valid (Pending, Started, Top) and then Top > 0,
             Post => Data_Valid (D) and then Stack_Valid (Pending, Started, Top) and then Top = Top'Old - 1
                     and then (for all I in 1 .. Top => Pending (I) = Pending'Old (I))
    is
        Item : Value;
    begin
        --  Only pooled operands hold references. The entry is not reset:
        --  entries above the top are never read, and a push writes all of
        --  one.
        for I in Operand_Slot loop
            pragma Loop_Invariant (Data_Valid (D));

            if Is_Pooled (Pending (Top).Operands (I)) then
                Item := Pending (Top).Operands (I);
                Pending (Top).Operands (I) := Uninitialized_Value;
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Item);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            end if;
        end loop;

        if Pending (Top).Built /= No_Object then
            Item := (Kind => Package_Kind, Object => Pending (Top).Built, others => <>);
            Pending (Top).Built := No_Object;
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;

        Top := Top - 1;
    end Pop_Pending;

    ---------------------------------------------------------------------------
    --  Blocks and frames
    ---------------------------------------------------------------------------

    --  Opens a block. Takes only the block stack, so a caller keeps every
    --  other fact about its machine.
    procedure Push_Block (Blocks : in out Block_Stack; Top : in out Block_Index; Item : Block; Result : in out Status)
    is
    begin
        if Top = Block_Depth then
            Result := AML_Method_Limit;
            return;
        end if;

        Top := Top + 1;
        Blocks (Top) := Item;
    end Push_Block;

    --  Releases what an ended frame held: its Args and Locals, and the
    --  objects a method created. Touches only the data.
    procedure Release_Frame (D : in out Data_State; Ending : Frame_Slots; Temporary : Boolean)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Item    : Value;
        Head    : Node_Index := Ending.Owned;
        Removed : Boolean;
    begin
        for I in Arg_Number loop
            pragma Loop_Invariant (Data_Valid (D));
            Item := Ending.Args (I);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end loop;

        for I in Local_Number loop
            pragma Loop_Invariant (Data_Valid (D));
            Item := Ending.Locals (I);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end loop;

        if Temporary then
            for Step in 1 .. Node_Count loop
                pragma Loop_Invariant (Data_Valid (D));
                Names.Remove_Newest (D.Space, Head, Item, Removed);
                exit when not Removed;
                pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Item);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            end loop;
        end if;
    end Release_Frame;

    --  Ends the top frame: removes the pending operators above it and the
    --  invocation that started it (module-level code has none), resumes the
    --  caller, then releases what the frame held. The operator now on top,
    --  if any, was waiting on the one above it, so has room for a result.
    ---------------------------------------------------------------------------
    --  Locks (ACPI 6.5, 19.6.2 Acquire, 19.6.117 Release; 19.6.85 Method's
    --  SyncLevel), as ACPICA's exmutex.c and dsmethod.c apply them. A lock
    --  is owned by one execution; another that wants it waits (Begin_Wait)
    --  until it is free.
    ---------------------------------------------------------------------------

    Sync_Level_Mask   : constant Word := 16#0F#;
    Method_Serialized : constant Word := 16#08#;
    Method_Sync_Shift : constant := 4;

    --  Acquire of a Mutex by Owner: refused when the evaluation's sync level
    --  is above the Mutex's; again by its holder, one deeper; held by another
    --  execution, not Taken; else taken, remembering the level to go back to
    --  and raising the evaluation's to the Mutex's.
    --  For \_GL the FACS lock is taken too, with the Mutex's first taking:
    --  firmware holding it, a Patient Acquire (a timeout, not yet passed)
    --  waits for it (Region_Busy), any other is not Taken (timed out), as
    --  ACPICA's AcpiEvAcquireGlobalLock.
    procedure Take_Mutex
        (D          : in out Data_State;
         Owner      : Execution_Id;
         Sync_Level : in out Word;
         Held       : in out Object_Index;
         Mutex      : Object_Id;
         Patient    : Boolean;
         Taken      : out Boolean;
         Result     : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Level : constant Word := D.Objects.Records (Mutex).A and Sync_Level_Mask;
        Depth : constant Word := Pool.Lock_Depth (D.Objects, Mutex);
    begin
        Taken := False;

        if Sync_Level > Level then
            Result := AML_Mutex_Order;
        elsif Depth > 0 and then Pool.Lock_Owner (D.Objects, Mutex) /= Owner then
            --  Taken by another since Begin_Wait let this one go: a Patient
            --  Acquire waits for it again; any other is not Taken.
            if Patient then
                D.Busy_On := Mutex;
                Result := Region_Busy;
            end if;

            return;
        elsif Depth > 0 then
            Pool.Set_Lock (D.Objects, Mutex, Deeper (Depth), Pool.Lock_Origin (D.Objects, Mutex),
                           Pool.Lock_Next (D.Objects, Mutex));
            Taken := True;
        else
            if Mutex = D.Global_Lock then
                declare
                    Outcome : Region_Outcome;
                begin
                    Global_Lock (True, Outcome);

                    if Outcome = Busy then
                        D.Busy_On := No_Object;
                        D.Busy_Space := Global_Lock_Space;
                        Result := (if Patient then Region_Busy else Ok);
                        return;
                    end if;
                end;
            end if;

            Pool.Set_Lock (D.Objects, Mutex, 1, Sync_Level, Held);
            Pool.Set_Owner (D.Objects, Mutex, Owner);
            Held := Mutex;
            Sync_Level := Level;
            Taken := True;
        end if;
    end Take_Mutex;

    --  Release of a Mutex: refused when not held, or when its level is not
    --  the evaluation's (a Mutex taken later is still held); else one
    --  shallower, and let go at depth 0, the evaluation's level going back
    --  to what the newest held Mutex remembered.
    procedure Give_Mutex
        (D          : in out Data_State;
         Owner      : Execution_Id;
         Sync_Level : in out Word;
         Held       : in out Object_Index;
         Mutex      : Object_Id;
         Result     : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Level    : constant Word := D.Objects.Records (Mutex).A and Sync_Level_Mask;
        Depth    : constant Word := Pool.Lock_Depth (D.Objects, Mutex);
        Previous : Word;
        Cursor   : Object_Index;
        Next     : Object_Index;
    begin
        if Depth = 0 then
            Result := AML_Mutex_Not_Acquired;
            return;
        elsif Pool.Lock_Owner (D.Objects, Mutex) /= Owner then
            Result := AML_Not_Owner;
            return;
        elsif Level /= Sync_Level then
            Result := AML_Mutex_Order;
            return;
        elsif Depth > 1 then
            Pool.Set_Lock (D.Objects, Mutex, Depth - 1, Pool.Lock_Origin (D.Objects, Mutex),
                           Pool.Lock_Next (D.Objects, Mutex));
            return;
        end if;

        Previous := (if Held = No_Object then 0 else Pool.Lock_Origin (D.Objects, Held));

        --  Out of the held list: it is the head, or follows one that is.
        if Held = Mutex then
            Held := Pool.Lock_Next (D.Objects, Mutex);
        else
            Cursor := Held;

            for Step in 1 .. Object_Count loop
                pragma Loop_Invariant (Data_Valid (D));
                exit when Cursor = No_Object;
                Next := Pool.Lock_Next (D.Objects, Cursor);

                if Next = Mutex then
                    Pool.Set_Lock (D.Objects, Cursor, Pool.Lock_Depth (D.Objects, Cursor),
                                   Pool.Lock_Origin (D.Objects, Cursor), Pool.Lock_Next (D.Objects, Mutex));
                    exit;
                end if;

                Cursor := Next;
            end loop;
        end if;

        Pool.Set_Lock (D.Objects, Mutex, 0, 0, No_Object);
        Give_Hardware (D, Mutex);
        Sync_Level := Previous;
    end Give_Mutex;

    --  Lets go every Mutex the evaluation still holds, as ACPICA does when
    --  an evaluation ends (AcpiExReleaseAllMutexes).
    procedure Give_All (D : in out Data_State; Sync_Level : out Word; Held : in out Object_Index)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Next : Object_Index;
    begin
        for Step in 1 .. Object_Count loop
            pragma Loop_Invariant (Data_Valid (D));
            exit when Held = No_Object;
            Next := Pool.Lock_Next (D.Objects, Held);
            Pool.Set_Lock (D.Objects, Held, 0, 0, No_Object);
            Give_Hardware (D, Held);
            Held := Next;
        end loop;

        Held := No_Object;
        Sync_Level := 0;
    end Give_All;

    --  Entering a Serialized method takes its own lock: refused when the
    --  evaluation's level is above the method's SyncLevel; the outermost
    --  call (from Evaluate) is not checked and does not raise the level,
    --  as in ACPICA's AcpiDsBeginMethodExecution without a walk state.
    ---------------------------------------------------------------------------
    --  Auto-serialization (ACPICA's AcpiDsAutoSerializeMethod): a
    --  NotSerialized method whose body creates a name is made Serialized at
    --  its first call, so two executions never run it at once and create
    --  the same name twice. Its lock is exempt from sync levels (ACPICA's
    --  ACPI_METHOD_IGNORE_SYNC_LEVEL). Marks kept beside MethodFlags in the
    --  method object's A.
    ---------------------------------------------------------------------------

    Method_Scanned : constant Word := 16#100#;   --  its body has been looked at
    Method_Auto    : constant Word := 16#200#;   --  Serialized by that look

    --  Operands a scan expects next, one entry per enclosing operator or call.
    Scan_Depth : constant := 64;

    --  An operator's operands (the opcode table's classes) or a call's
    --  arguments (up to 7 terms, one more than any operator takes).
    subtype Scan_Count is Natural range 0 .. Max_Args;
    subtype Scan_Next  is Positive range 1 .. Max_Args + 1;

    type Scan_Need is record
        Classes : Class_List := [others => Term];   --  beyond its last, Term
        Count   : Scan_Count := 0;
        Next    : Scan_Next  := 1;                  --  the operand to read next
    end record;

    type Scan_Stack is array (1 .. Scan_Depth) of Scan_Need;

    --  The opcodes that create a name (ACPICA's AML_NAMED, AML_CREATE and
    --  AML_FIELD opcodes).
    function Names_Something (Op : Opcode) return Boolean is
        (Op in Name_Op | Alias_Op | Scope_Op | Method_Op | External_Op | Mutex_Op | Event_Op | Region_Op
             | Data_Region_Op | Field_Op | Index_Field_Op | Bank_Field_Op | Device_Op | Processor_Op
             | Power_Resource_Op | Thermal_Zone_Op | Create_Bit_Field_Op | Create_Byte_Field_Op
             | Create_Word_Field_Op | Create_DWord_Field_Op | Create_QWord_Field_Op | Create_Field_Op);

    --  Whether the method body Code (at Method, the scope its names resolve
    --  in) has an opcode that creates a name, read term by term as ACPICA's
    --  parser does: a name that resolves to a method is a call taking its
    --  argument count of terms, inline data is skipped, a Buffer's or
    --  Package's contents are skipped whole. Anything it cannot read
    --  (malformed AML, nesting past Scan_Depth) counts as True, which only
    --  serializes the method.
    function Creates_Names (D : Data_State; Method : Node_Id; Code : Code_Span) return Boolean
        with Pre => Data_Valid (D)   --  a contract, so proof does not inline the scan into its caller
    is
        Stack    : Scan_Stack;
        Top      : Natural range 0 .. Scan_Depth := 0;
        Position : Code_Cursor := Code.First;
        Class    : Operand_Class;
        Op       : Opcode;
        Next     : Code_Cursor;
        Status   : Text.Read_Status;
        Path     : Text.Name_Path;
        Node     : Node_Index;
        Held     : Value;
        Extent   : Code_Span;
        Text_Of  : Code_Span;
        Number   : Word;
        Args     : Scan_Count;
        Opens    : Boolean;   --  this term starts an operator or call with operands
        Opened   : Scan_Need;

        Data_Bytes : constant array (Operand_Class range Byte_Data .. DWord_Data) of Text.Data_Size := [1, 2, 4];
    begin
        for Step in 1 .. Code_Bytes loop
            --  Operators whose operands are all in are done.
            while Top > 0 and then Stack (Top).Next > Stack (Top).Count loop
                pragma Loop_Variant (Decreases => Top);
                Top := Top - 1;
            end loop;

            exit when not Text.In_Span (Position, Code);

            if Top > 0 then
                Class := (if Stack (Top).Next <= Class_List'Last then Stack (Top).Classes (Stack (Top).Next) else Term);
                Stack (Top).Next := Stack (Top).Next + 1;
            else
                Class := Term;
            end if;

            Opens := False;

            case Class is
                when Byte_Data | Word_Data | DWord_Data =>
                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "the scan only skips past what it reads");
                    Text.Read_Data (D.Code.Data, Position, Code, Data_Bytes (Class), Number, Next, Status);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

                when Name_String =>
                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "the scan only skips past what it reads");
                    Text.Read_Name (D.Code.Data, Position, Code, Path, Next, Status);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

                when others =>
                    if Text.Starts_Name (D.Code.Data (Position)) and then D.Code.Data (Position) /= 0 then
                        --  A name: a call if it is a method and the slot
                        --  evaluates it (not a SimpleName).
                        Text.Read_Name (D.Code.Data, Position, Code, Path, Next, Status);
                        Args := 0;

                        if Status = Text.Read and then Class /= Simple_Name then
                            Resolve_From (D, Method, Path, Node);
                            Held := (if Node = No_Node then Uninitialized_Value else Names.Value_Of (D.Space, Node));

                            if Held.Kind = Method_Kind and then Held.Object /= No_Object then
                                Args := Scan_Count (D.Objects.Records (Held.Object).A and Method_Arg_Mask);
                            end if;
                        end if;

                        if Args > 0 then
                            Opens := True;
                            Opened := (Classes => [others => Term], Count => Args, Next => 1);
                        end if;
                    else
                        Text.Read_Opcode (D.Code.Data, Position, Code, Op, Next, Status);

                        if Status = Text.Read then
                            if Names_Something (Op) then
                                return True;
                            end if;

                            case Op is
                                when Byte_Prefix | Word_Prefix | DWord_Prefix | QWord_Prefix =>
                                    pragma Warnings
                                        (GNATprove, Off, "* is set by * but not used after the call",
                                         Reason => "the scan only skips past what it reads");
                                    Text.Read_Data
                                        (D.Code.Data, Next, Code,
                                         (case Op is
                                              when Byte_Prefix  => 1,
                                              when Word_Prefix  => 2,
                                              when DWord_Prefix => 4,
                                              when others       => 8),
                                         Number, Next, Status);
                                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

                                when String_Prefix =>
                                    pragma Warnings
                                        (GNATprove, Off, "* is set by * but not used after the call",
                                         Reason => "the scan only skips past what it reads");
                                    Text.Read_String (D.Code.Data, Next, Code, Text_Of, Next, Status);
                                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

                                when If_Op | Else_Op | While_Op =>
                                    --  Their contents are terms, read on in turn.
                                    Text.Read_Package_Length (D.Code.Data, Next, Code, Extent, Status);

                                    if Status = Text.Read then
                                        Next := Extent.First;
                                    end if;

                                when Buffer_Op | Package_Op | Var_Package_Op =>
                                    --  Data, and names that are references: no names made.
                                    Text.Read_Package_Length (D.Code.Data, Next, Code, Extent, Status);

                                    if Status = Text.Read then
                                        Next := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
                                    end if;

                                when Return_Op =>
                                    Opens := True;
                                    Opened := (Classes => [others => Term], Count => 1, Next => 1);

                                when Zero_Op | One_Op | Ones_Op | Local0_Op .. Local7_Op | Arg0_Op .. Arg6_Op
                                   | Revision_Op | Debug_Op | Timer_Op | Continue_Op | Noop_Op | Break_Op
                                   | Break_Point_Op =>
                                    null;

                                when others =>
                                    if Signature_Of (Op).Form /= Expression then
                                        return True;
                                    elsif Signature_Of (Op).Count > 0 then
                                        Opens := True;
                                        Opened :=
                                            (Classes => Signature_Of (Op).Operands, Count => Signature_Of (Op).Count,
                                             Next => 1);
                                    end if;
                            end case;
                        end if;
                    end if;
            end case;

            if Status /= Text.Read or else Next <= Position then
                return True;
            end if;

            Position := Next;

            if Opens then
                if Top = Scan_Depth then
                    return True;
                end if;

                Top := Top + 1;
                Stack (Top) := Opened;
            end if;
        end loop;

        return False;
    end Creates_Names;

    --  At a NotSerialized method's first call, looks at its body once and,
    --  if it creates a name, makes it Serialized for good.
    procedure Scan_Method (D : in out Data_State; Method : Node_Id; Object : Object_Id)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Flags : constant Word := D.Objects.Records (Object).A;
    begin
        if (Flags and (Method_Scanned or Method_Serialized)) /= 0 then
            return;
        end if;

        D.Objects.Records (Object).A :=
            Flags or Method_Scanned
            or (if Creates_Names (D, Method, D.Objects.Records (Object).Code)
                then Method_Serialized or Method_Auto else 0);
    end Scan_Method;

    --  A Serialized method whose lock another execution holds: the caller
    --  waits for it (Begin_Wait).
    function Method_Busy (D : Data_State; Owner : Execution_Id; Method : Node_Index) return Boolean is
        (Method /= No_Node
         and then Names.Value_Of (D.Space, Method).Kind = Method_Kind
         and then Names.Value_Of (D.Space, Method).Object /= No_Object
         and then (D.Objects.Records (Names.Value_Of (D.Space, Method).Object).A and Method_Serialized) /= 0
         and then Pool.Lock_Depth (D.Objects, Names.Value_Of (D.Space, Method).Object) > 0
         and then Pool.Lock_Owner (D.Objects, Names.Value_Of (D.Space, Method).Object) /= Owner);

    procedure Enter_Method
        (D          : in out Data_State;
         Owner      : Execution_Id;
         Sync_Level : in out Word;
         Method     : Object_Id;
         Outermost  : Boolean;
         Result     : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Flags : constant Word := D.Objects.Records (Method).A;
        Level : constant Word := Interfaces.Shift_Right (Flags, Method_Sync_Shift) and Sync_Level_Mask;
        Depth : constant Word := Pool.Lock_Depth (D.Objects, Method);
    begin
        if (Flags and Method_Serialized) = 0 then
            return;
        elsif not Outermost and then Sync_Level > Level and then (Flags and Method_Auto) = 0 then
            Result := AML_Mutex_Order;
        elsif Depth > 0 and then Pool.Lock_Owner (D.Objects, Method) /= Owner then
            --  Begin_Wait let the call start only once the lock was free.
            Result := AML_Internal;
        elsif Depth > 0 then
            Pool.Set_Lock (D.Objects, Method, Deeper (Depth), Pool.Lock_Origin (D.Objects, Method), No_Object);
        else
            Pool.Set_Lock (D.Objects, Method, 1, (if Outermost then Level else Sync_Level), No_Object);
            Pool.Set_Owner (D.Objects, Method, Owner);

            --  An auto-serialized method's lock leaves the level alone.
            if not Outermost and then (Flags and Method_Auto) = 0 then
                Sync_Level := Level;
            end if;
        end if;
    end Enter_Method;

    --  Leaving a Serialized method: its lock one shallower, and at depth 0
    --  the evaluation's level goes back to what entering it remembered.
    procedure Leave_Method (D : in out Data_State; Sync_Level : in out Word; Method : Node_Index)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Held  : constant Value := (if Method = No_Node then Uninitialized_Value else Names.Value_Of (D.Space, Method));
        Depth : Word;
    begin
        if Held.Kind /= Method_Kind or else Held.Object = No_Object
          or else (D.Objects.Records (Held.Object).A and Method_Serialized) = 0
        then
            return;
        end if;

        Depth := Pool.Lock_Depth (D.Objects, Held.Object);

        if Depth = 1 then
            Sync_Level := Pool.Lock_Origin (D.Objects, Held.Object);
            Pool.Set_Lock (D.Objects, Held.Object, 0, 0, No_Object);
        elsif Depth > 1 then
            Pool.Set_Lock (D.Objects, Held.Object, Depth - 1, Pool.Lock_Origin (D.Objects, Held.Object), No_Object);
        end if;
    end Leave_Method;

    procedure Pop_Frame (D : in out Data_State; C : in out Execution)
        with Pre  => Valid (D, C) and then C.Frame_Top > 0,
             Post => Valid (D, C) and then C.Frame_Top = C.Frame_Top'Old - 1
                     and then Has_Room (C.Pending, C.Pending_Top)
    is
        Top    : constant Frame_Index := C.Frame_Top;
        Base   : constant Pending_Index := C.Frames (Top).Pending_Base;
        Ending : constant Frame := C.Frames (Top);
        Held   : constant Frame_Slots := C.Slots (Top);
    begin
        --  Pending operators left by an abrupt exit.
        while C.Pending_Top > Base loop
            pragma Loop_Invariant (Valid (D, C) and then C.Frame_Top = Top and then C.Frames (Top).Pending_Base = Base);
            Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
        end loop;

        C.Block_Top := Natural'Min (C.Block_Top, Ending.Block_Base);
        C.Position := Ending.Return_At;
        C.Span := Ending.Return_Span;
        C.Frames (Top) := (others => <>);
        C.Slots (Top) := (others => <>);
        C.Frame_Top := Top - 1;

        --  The starting invocation, now on top; its operands went to Args.
        if Base > 0 then
            Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
        end if;

        Release_Frame (D, Held, Ending.Temporary);
        Leave_Method (D, C.Sync_Level, Ending.Method);
    end Pop_Frame;

    --  Moves an invocation's operands into a new frame's Args.
    procedure Take_Args (Operator : in out Pending_Operator; Args : in out Arg_Values)
        with Post => Operator.Kind = Operator'Old.Kind
    is
    begin
        for I in 1 .. Operand_Slot'Min (Operator.Needed, Max_Args) loop
            pragma Loop_Invariant (Operator.Kind = Operator'Loop_Entry.Kind
                                   and then Operator.Needed = Operator'Loop_Entry.Needed);
            Args (I - 1) := Operator.Operands (I);
            Operator.Operands (I) := Uninitialized_Value;
        end loop;
    end Take_Args;

    --  Starts running Method with the top pending invocation's operands as
    --  its Args. The invocation then stays below the new frame until it
    --  returns. An invocation of no method that names a table (Built) runs
    --  that table's module-level code instead, under the node Partner names,
    --  for LoadTable: its nodes are the table's, and go if the load fails.
    --  The data half of a call: what the invocation names (a method, or a
    --  table LoadTable or Load is loading) gives the code to run (Body_Of)
    --  and the scope its names resolve in; a Serialized method's lock is
    --  taken (Enter_Method), after its first-call scan (Scan_Method); and
    --  the call gets its owner tag. Kept apart from the frame push, so
    --  the push's proof has no data work in its way.
    procedure Enter_Body
        (D          : in out Data_State;
         Owner      : Execution_Id;
         Sync_Level : in out Word;
         Outermost  : Boolean;
         Method     : Node_Index;
         Table      : Object_Index;
         Partner    : Node_Index;
         Body_Of    : out Code_Span;
         Scope      : out Node_Id;
         Tag        : out Names.Owner_Tag;
         Result     : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Held : Value;
    begin
        Body_Of := Empty_Span;
        Scope := Names.Root;
        Tag := D.Next_Owner;

        if Table /= No_Object then
            --  A table's body: what follows its header in the code arena.
            declare
                --  The table's place in the arena, as recorded (Register_Table),
                --  checked in Naturals: Start .. Start + Count - 1 lies in the
                --  arena, and the header within it.
                Start : constant Natural := Clamp (D.Objects.Records (Table).B, Code_Bytes);
                Count : constant Natural := Clamp (D.Objects.Records (Table).C, Code_Bytes);
            begin
                if D.Objects.Records (Table).Kind /= Table_Handle_Kind
                  or else Word (Start) /= D.Objects.Records (Table).B
                  or else Word (Count) /= D.Objects.Records (Table).C
                  or else Start = 0 or else Count < Header_Bytes or else Count - 1 > Code_Bytes - Start
                then
                    Result := AML_Internal;
                    return;
                end if;

                Body_Of := (First => Start + Header_Bytes, Last => Start + Count - 1);
            end;

            if Partner /= No_Node then
                Scope := Partner;
            end if;
        elsif Method = No_Node then
            Result := Not_Found;
            return;
        else
            Held := Names.Value_Of (D.Space, Method);

            if Held.Kind /= Method_Kind or else Held.Object = No_Object then
                Result := AML_Operand_Type;
                return;
            end if;

            Scan_Method (D, Method, Held.Object);
            Enter_Method (D, Owner, Sync_Level, Held.Object, Outermost, Result);

            if Result /= Ok then
                return;
            end if;

            Body_Of := D.Objects.Records (Held.Object).Code;
            Scope := Method;
        end if;

        if D.Next_Owner < Names.Owner_Tag'Last then
            D.Next_Owner := D.Next_Owner + 1;
        end if;
    end Enter_Body;

    procedure Call (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C) and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind = Invocation,
             Post => Valid (D, C)
    is
        Top          : constant Pending_Index := C.Pending_Top;
        Method       : constant Node_Index := C.Pending (Top).Method;
        Table        : constant Object_Index := (if Method = No_Node then C.Pending (Top).Built else No_Object);
        Invoked      : Pending_Operator := C.Pending (Top);
        Callee_Slots : Frame_Slots;
        Callee       : Frame;
        Body_Of      : Code_Span;
        Scope        : Node_Id;
        Tag          : Names.Owner_Tag;
    begin
        if Method /= No_Node and then Method = D.OSI_Node then
            declare
                Answer : Value := Integer_Value (0);
                Arg    : constant Value := C.Pending (Top).Operands (1);
                Max_OSI : constant := 64;
                Buf    : String (1 .. Max_OSI) := [others => ' '];
                Len    : Natural;
            begin
                if Arg.Kind = String_Kind and then Is_Bytes (Arg) then
                    Len := Byte_Length (D, Arg);

                    if Len <= Max_OSI then
                        for I in 1 .. Len loop
                            pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Arg)
                                                   and then Byte_Length (D, Arg) = Len);
                            Buf (I) := Character'Val (Pool.Byte_At (D.Objects.Bytes.Data, Payload (D, Arg), I - 1));
                        end loop;

                        if Supports_Interface (Buf (1 .. Len)) then
                            Answer := Integer_Value ((if D.Width = Bits_32 then 16#FFFF_FFFF# else Word'Last));
                        end if;
                    end if;
                end if;

                Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Push_Result
                    (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Answer);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                return;
            end;
        end if;

        if C.Frame_Top = Call_Depth then
            Result := AML_Method_Limit;
            return;
        end if;

        Enter_Body
            (D, C.Id, C.Sync_Level, C.Frame_Top = 0, Method, Table, C.Pending (Top).Partner, Body_Of, Scope, Tag,
             Result);

        if Result /= Ok then
            return;
        end if;

        pragma Assert (Valid (D, C));   --  proof step: the frames as they were

        Callee :=
            (Method       => Method,
             Scope        => Scope,
             Return_At    => C.Position,
             Return_Span  => C.Span,
             Owner        => Tag,
             Block_Base   => C.Block_Top,
             Pending_Base => Top,
             Table        => Table,
             others       => <>);

        --  The invocation, started: its operands are the Args, it waits on
        --  no operands of its own, and it and its frame name each other.
        Take_Args (Invoked, Callee_Slots.Args);
        Callee_Slots.Owner := Tag;
        Invoked.Collected := 0;
        Invoked.Needed := 1;

        --  A table's record is the table list's; the frame only names it, so
        --  popping the invocation must not let it go.
        Invoked.Built := No_Object;

        C.Frame_Top := C.Frame_Top + 1;
        C.Frames (C.Frame_Top) := Callee;
        C.Slots (C.Frame_Top) := Callee_Slots;
        C.Pending (Top) := Invoked;
        C.Started (Top) := C.Frame_Top;
        C.Span := Body_Of;
        C.Position := Body_Of.First;

        --  Proof steps: the frame invariant, part by part, with the new frame.
        pragma Assert (Bases_Ordered (C.Frames, C.Frame_Top, C.Pending_Top));
        pragma Assert (Bases_Invoked (C.Frames, C.Frame_Top, C.Started));
        pragma Assert (Starts_Framed (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));
        pragma Assert (Above_Base_Fresh (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));

        Push_Block
            (C.Blocks, C.Block_Top, (Kind => Body_Block, Extent => Body_Of, Scope => Scope, others => <>), Result);
    end Call;

    --  Takes a loaded table's nodes away again, newest first, and leaves it
    --  installed but not loaded, as ACPICA's AcpiExUnloadTable does.
    procedure Unload_Table (D : in out Data_State; Table : Object_Id)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Head    : Node_Index := D.Objects.Records (Table).N2;
        Item    : Value;
        Removed : Boolean;
    begin
        for Step in 1 .. Node_Count loop
            pragma Loop_Invariant (Data_Valid (D));
            Names.Remove_Newest (D.Space, Head, Item, Removed);
            exit when not Removed;
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end loop;

        Pool.Set_Loaded (D.Objects, Table, No_Node, No_Node);
    end Unload_Table;

    --  Finishes a table LoadTable loaded, as its frame ends: the table is
    --  loaded and keeps its nodes (an Unload removes them), and LoadTable's
    --  ParameterData (the frame's Arg0) is stored into its ParameterPath
    --  (Arg1, when it names one), as ACPICA's AcpiExLoadTableOp does after
    --  the load, or Load's True into its target. Data and Target (a
    --  target's form, as an operator's operand is) are what is left to
    --  store, once the frame is gone.
    procedure Finish_Table (D : in out Data_State; C : in out Execution; Data : out Value; Target : out Value)
        with Pre  => Valid (D, C) and then C.Frame_Top > 0 and then C.Frames (C.Frame_Top).Table /= No_Object,
             Post => Valid (D, C) and then C.Frame_Top = C.Frame_Top'Old
    is
        Top : constant Frame_Index := C.Frame_Top;
    begin
        Pool.Set_Loaded
            (D.Objects, C.Frames (Top).Table, C.Frames (Top).Scope, C.Slots (Top).Owned);
        C.Slots (Top).Owned := No_Node;
        Data := C.Slots (Top).Args (0);
        C.Slots (Top).Args (0) := Uninitialized_Value;
        Target := (if Is_Pooled (C.Slots (Top).Args (1)) then (Kind => No_Target, others => <>)
                   else C.Slots (Top).Args (1));
        pragma Assert (Valid (D, C));   --  proof step
    end Finish_Table;

    --  What a table's load leaves to store once its frame is gone: Data
    --  (LoadTable's ParameterData, or Load's True) into Target, in the frame
    --  now on top. A store that fails takes the table's nodes away again
    --  and Returned is no value (the loading operator fails).
    procedure Store_Loaded
        (D         : in out Data_State;
         Slots     : in out Slot_Stack;
         Frame_Top : Frame_Index;
         Table     : Object_Id;
         Target    : Value;
         Data      : in out Value;
         Returned  : in out Value;
         Result    : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
    begin
        if Target.Kind in Name_Target | Local_Slot | Arg_Slot then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Store_To (D, Slots, Frame_Top, Target, Data, Result);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

            if Result /= Ok then
                Unload_Table (D, Table);
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Returned);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                Returned := Missing_Value;
            end if;
        end if;
    end Store_Loaded;

    --  Returns from the top frame with Item. A table LoadTable loaded
    --  yields True instead, once its ParameterData is stored; a store that
    --  fails takes the table's nodes away again and fails the LoadTable.
    procedure Return_From (D : in out Data_State; C : in out Execution; Item : in out Value; Result : in out Status)
        with Pre => Valid (D, C), Post => Valid (D, C) and then Item = Uninitialized_Value
    is
        --  A method that returns nothing yields no value: using it is
        --  AE_AML_NO_RETURN_VALUE, as in ACPICA without interpreter slack.
        Returned  : Value := (if Item.Kind = Uninitialized then Missing_Value else Item);
        Data      : Value := Uninitialized_Value;
        Target    : Value := (Kind => No_Target, others => <>);
        Table     : Object_Index := No_Object;
    begin
        --  Returned holds the reference now.
        Item := Uninitialized_Value;

        if C.Frame_Top > 0 and then C.Frames (C.Frame_Top).Table /= No_Object
          and then C.Frames (C.Frame_Top).Pending_Base > 0
        then
            Table := C.Frames (C.Frame_Top).Table;
            Finish_Table (D, C, Data, Target);
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Returned);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            Returned := Truth_Value (D);
        end if;

        --  Module-level code finishing has nowhere to send a value.
        if C.Frame_Top = 0 or else C.Frames (C.Frame_Top).Pending_Base = 0 then
            if C.Frame_Top > 0 then
                Pop_Frame (D, C);
            end if;

            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Returned);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        --  The frame and the invocation that started it are gone; the result
        --  goes straight to what was waiting for the invocation.
        Pop_Frame (D, C);

        if Table /= No_Object then
            Store_Loaded (D, C.Slots, C.Frame_Top, Table, Target, Data, Returned, Result);
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Data);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        pragma Assert (Valid (D, C) and then Has_Room (C.Pending, C.Pending_Top));   --  proof step
        pragma Assert (Above_Base_Fresh (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));   --  proof step
        pragma Assert   --  proof step: Above_Base_Fresh, at the top
            (if C.Pending_Top > Pending_Base (C) then C.Started (C.Pending_Top) = 0);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Push_Result (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Returned);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

        --  Proof steps: the frame invariant, part by part, so the prover
        --  carries it across the pop and the push.
        pragma Assert (Bases_Ordered (C.Frames, C.Frame_Top, C.Pending_Top));
        pragma Assert (Bases_Invoked (C.Frames, C.Frame_Top, C.Started));
        pragma Assert (Starts_Framed (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));
        pragma Assert (Above_Base_Fresh (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));
        pragma Assert (Stack_Valid (C.Pending, C.Started, C.Pending_Top));
        pragma Assert (Control_Valid (C));
    end Return_From;

    --  Returns from a method that ends without a Return.
    procedure Return_Nothing (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre => Valid (D, C), Post => Valid (D, C)
    is
        Nothing : Value := Uninitialized_Value;
    begin
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Return_From (D, C, Nothing, Result);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Return_Nothing;

    --  Leaves the innermost While, for Break (resume after it) or Continue
    --  (re-test its predicate).
    procedure Leave_Loop
        (Blocks   : Block_Stack;
         Marks    : in out Loop_Mark_Stack;
         Owner    : Names.Owner_Tag;
         Top      : in out Block_Index;
         Base     : Block_Index;
         Position : in out Code_Cursor;
         Again    : Boolean;
         Result   : in out Status)
    is
    begin
        for Step in 1 .. Block_Depth loop
            if Top <= Base then
                Result := AML_No_While;
                return;
            end if;

            if Blocks (Top).Kind = While_Block then
                Position :=
                    (if Again then Blocks (Top).Loop_Start
                     else Code_Cursor'Min (Code_Cursor'Last, Blocks (Top).Extent.Last + 1));
                Marks (Top) :=
                    (if Again then (Start => Blocks (Top).Loop_Start, Owner => Owner, Deadline => Blocks (Top).Deadline)
                     else (others => <>));
                Top := Top - 1;
                return;
            end if;

            Top := Top - 1;
        end loop;
    end Leave_Loop;

    ---------------------------------------------------------------------------
    --  Reading code
    ---------------------------------------------------------------------------

    function Next_Byte_Is (D : Data_State; C : Execution; Datum : Byte) return Boolean is
        (Text.In_Span (C.Position, C.Span) and then D.Code.Data (C.Position) = Datum);

    --  Whether an Else follows at Position for the If just finished: it
    --  must lie inside the innermost enclosing block, since an Else just
    --  past that block's end belongs to an If further out.
    function Else_Follows (D : Data_State; C : Execution) return Boolean is
        (Next_Byte_Is (D, C, Byte (Else_Op))
         and then (C.Block_Top = 0 or else C.Position <= C.Blocks (C.Block_Top).Extent.Last));

    --  Position holds the two-byte Debug opcode.
    function Next_Is_Debug (Code : Text.Code_Arena; Span : Code_Span; Position : Code_Cursor) return Boolean is
        (Text.In_Span (Position, Span)
         and then Position < Span.Last
         and then Code (Position + 1) = Byte (Debug_Op - Extended));

    --  Readers of the code at Position. Each takes only the code, the span
    --  it may read and the position it advances, so a caller keeps every
    --  other fact about its machine.
    procedure Read_Name
        (Data     : Text.Code_Arena;
         Span     : Code_Span;
         Position : in out Code_Cursor;
         Path     : out Text.Name_Path;
         Result   : in out Status)
    is
        Next   : Text.Cursor;
        Status : Text.Read_Status;
    begin
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Text.Read_Name (Data, Position, Span, Path, Next, Status);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

        if Status /= Text.Read then
            Result := AML_Bad_Opcode;
        else
            Position := Next;
        end if;
    end Read_Name;

    procedure Read_Package
        (Data     : Text.Code_Arena;
         Span     : Code_Span;
         Position : in out Code_Cursor;
         Extent   : out Code_Span;
         Result   : in out Status)
    is
        Status : Text.Read_Status;
    begin
        Text.Read_Package_Length (Data, Position, Span, Extent, Status);

        if Status /= Text.Read then
            Result := AML_Bad_Opcode;
        else
            Position := Extent.First;
        end if;
    end Read_Package;

    procedure Read_Data
        (Data     : Text.Code_Arena;
         Span     : Code_Span;
         Position : in out Code_Cursor;
         Size     : Text.Data_Size;
         Number   : out Word;
         Result   : in out Status)
        with Post => Number <= Text.Data_Limits (Size)
    is
        Next   : Text.Cursor;
        Status : Text.Read_Status;
    begin
        Text.Read_Data (Data, Position, Span, Size, Number, Next, Status);

        if Status /= Text.Read then
            Result := AML_Bad_Opcode;
        else
            Position := Next;
        end if;
    end Read_Data;

    --  Copies Count code bytes from From into the start of Target. Takes
    --  only the byte arena, so callers keep every fact about the data; its
    --  contract also keeps proof from inlining the loop into callers.
    procedure Copy_Code
        (Bytes  : in out Pool.Heap.Byte_Arena;
         Target : Pool.Byte_Payload;
         Code   : Text.Code_Arena;
         From   : Code_Cursor;
         Count  : Natural)
        with Pre => Count <= Target.Length and then Count <= Code_Bytes - From + 1
    is
    begin
        for I in 0 .. Count - 1 loop
            Pool.Set_Byte (Bytes, Target, I, Code (From + I));
        end loop;
    end Copy_Code;

    --  A String literal at Position, as a new String object.
    procedure Read_String_Literal
        (D        : in out Data_State;
         Span     : Code_Span;
         Position : in out Code_Cursor;
         Item     : out Value;
         Result   : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Text_Span : Code_Span;
        Next      : Text.Cursor;
        Status    : Text.Read_Status;
    begin
        Item := Uninitialized_Value;
        Text.Read_String (D.Code.Data, Position, Span, Text_Span, Next, Status);

        if Status /= Text.Read then
            Result := AML_Bad_Opcode;
            return;
        end if;

        Position := Next;
        New_Bytes (D, String_Kind, Text_Span.Last - Text_Span.First + 1, Item, Result);

        if Result = Ok and then Is_Bytes (Item) then
            Copy_Code
                (D.Objects.Bytes.Data, Payload (D, Item), D.Code.Data, Text_Span.First,
                 Natural'Min (Byte_Length (D, Item), Text_Span.Last - Text_Span.First + 1));
        end if;
    end Read_String_Literal;

    ---------------------------------------------------------------------------
    --  Starting terms
    ---------------------------------------------------------------------------

    --  What reading a term yields: a value for whatever waits on it, or an
    --  operator, method call or package to start (a started package's
    --  object is Start.Built).
    type Term_Kind is (Term_Value, Term_Start);

    --  An operator, call or package to start: a pending operator without
    --  its operands, which start empty. Kept small, since every term
    --  passes one along.
    type Start_Info is record
        Kind    : Pending_Kind       := Operator;
        Op      : AML.Opcodes.Opcode := 0;
        Needed  : Operand_Count      := 0;
        Method  : Node_Index         := No_Node;
        Built   : Object_Index       := No_Object;
        Extent  : Code_Span          := Empty_Span;
    end record;

    type Scanned is record
        Kind  : Term_Kind  := Term_Value;
        Item  : Value      := Uninitialized_Value;
        Start : Start_Info;
    end record;

    function Starting (Operator : Start_Info) return Scanned is
        (Kind => Term_Start, Start => Operator, others => <>);

    --  Pushes the operator Item describes, its operands empty: the stack
    --  entry is written once, in place.
    procedure Push_Start
        (Pending : in out Pending_Stack;
         Started : in out Start_Stack;
         Top     : in out Pending_Index;
         Item    : Start_Info;
         Result  : in out Status)
        with Pre  => Stack_Valid (Pending, Started, Top) and then Has_Room (Pending, Top),
             Post => Stack_Valid (Pending, Started, Top)
                     and then (Top = Top'Old or else (Top > 0 and then Top - 1 = Top'Old and then Started (Top) = 0))
                     and then (for all I in 1 .. Top'Old =>
                                   Pending (I) = Pending'Old (I) and then Started (I) = Started'Old (I))
    is
    begin
        if Top = Pending_Depth then
            Result := AML_Method_Limit;
            return;
        end if;

        Top := Top + 1;
        Pending (Top) :=
            (Kind      => Item.Kind,
             Op        => Item.Op,
             Needed    => Item.Needed,
             Collected => 0,
             Operands  => [others => Uninitialized_Value],
             Method    => Item.Method,
             Built     => Item.Built,
             Filled    => 0,
             Extent    => Item.Extent,
             Restart   => 1,
             Partner   => No_Node);
        Started (Top) := 0;
    end Push_Start;

    --  Reads a term that starts with a NameString: a method call to start,
    --  or a named object's value. Works on the data and the code position.
    procedure Scan_Name_Term
        (D        : in out Data_State;
         Ctx      : Context;
         Position : in out Code_Cursor;
         Found    : out Scanned;
         Result   : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Path : Text.Name_Path;
        Node : Node_Index;
        Held : Value;
    begin
        Found := (others => <>);
        Read_Name (D.Code.Data, Ctx.Span, Position, Path, Result);

        if Result /= Ok then
            return;
        end if;

        Resolve (D, Ctx, Path, Node);

        if Node = No_Node then
            Result := Not_Found;
            return;
        end if;

        Held := Names.Value_Of (D.Space, Node);

        if Held.Kind = Method_Kind and then Held.Object /= No_Object then
            Found :=
                (Kind   => Term_Start,
                 Start  => (Kind   => Invocation,
                            Needed => Operand_Count (D.Objects.Records (Held.Object).A and Method_Arg_Mask),
                            Method => Node,
                            others => <>),
                 others => <>);
        else
            Read_Node (D, Node, Found.Item, Result);
        end if;
    end Scan_Name_Term;

    --  Reads a term that starts with an opcode: a constant, a Local or Arg,
    --  a String, or the start of an operator, Buffer or Package. Works on
    --  the data, the frame's slots and the code position.
    procedure Scan_Opcode_Term
        (D        : in out Data_State;
         Slots    : Frame_Slots;
         Ctx      : Context;
         Position : in out Code_Cursor;
         Fault    : in out Opcode;
         Found    : out Scanned;
         Result   : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Op     : Opcode;
        Next   : Text.Cursor;
        Status : Text.Read_Status;
        Item   : Value;
        Number : Word;
        Extent : Code_Span;
        Count  : Word := 0;
        Object : Object_Index;
        Done   : Boolean;
    begin
        Found := (others => <>);
        Text.Read_Opcode (D.Code.Data, Position, Ctx.Span, Op, Next, Status);

        if Status /= Text.Read then
            Result := AML_Bad_Opcode;
            return;
        end if;

        Position := Next;

        case Op is
            when Zero_Op =>
                Item := (Kind => Integer_Kind, From_Constant => True, Number => 0, others => <>);

            when One_Op =>
                Item := (Kind => Integer_Kind, From_Constant => True, Number => 1, others => <>);

            when Ones_Op =>
                Item := (Kind => Integer_Kind, From_Constant => True, Number => Width_Mask (D), others => <>);

            when Byte_Prefix | Word_Prefix | DWord_Prefix | QWord_Prefix =>
                Read_Data
                    (D.Code.Data, Ctx.Span, Position,
                     (case Op is
                         when Byte_Prefix => 1,
                         when Word_Prefix => 2,
                         when DWord_Prefix => 4,
                         when others => 8),
                     Number, Result);
                Item := Integer_Value (Number and Width_Mask (D));

            when String_Prefix =>
                Read_String_Literal (D, Ctx.Span, Position, Item, Result);

            when Local0_Op .. Local7_Op =>
                if not Ctx.In_Method then
                    Result := AML_Operand_Type;
                    return;
                end if;

                Item := Slots.Locals (Op - Local0_Op);

                if Item.Kind = Uninitialized then
                    Result := AML_Uninitialized_Local;
                    return;
                end if;

                Pool.Retain (D.Objects.Refs, Item);

            when Arg0_Op .. Arg6_Op =>
                if not Ctx.In_Method then
                    Result := AML_Operand_Type;
                    return;
                end if;

                Item := Slots.Args (Op - Arg0_Op);

                if Item.Kind = Uninitialized then
                    Result := AML_Uninitialized_Arg;
                    return;
                end if;

                Pool.Retain (D.Objects.Refs, Item);

            when Revision_Op =>
                Item := (Kind => Integer_Kind, From_Constant => True, Number => Interpreter_Revision, others => <>);

            when Timer_Op =>
                Item := Integer_Value (Read_Timer);

            when Debug_Op =>
                Item := Debug_Value;

            when Buffer_Op =>
                Read_Package (D.Code.Data, Ctx.Span, Position, Extent, Result);

                if Result = Ok then
                    Found :=
                        Starting
                            ((Kind => Operator, Op => Buffer_Op, Needed => 1, Extent => Extent, others => <>));
                end if;

                return;

            when Package_Op =>
                Read_Package (D.Code.Data, Ctx.Span, Position, Extent, Result);

                if Result = Ok then
                    Read_Data (D.Code.Data, Ctx.Span, Position, 1, Count, Result);
                end if;

                if Result /= Ok then
                    return;
                end if;

                Pool.Create_Package (D.Objects, Natural (Count), Object, Done);

                if not Done then
                    Result := No_Memory;
                    return;
                end if;

                Found :=
                    Starting
                        ((Kind => Package_Build, Op => Package_Op, Built => Object, Extent => Extent, others => <>));

                return;

            when Var_Package_Op =>
                Read_Package (D.Code.Data, Ctx.Span, Position, Extent, Result);

                if Result = Ok then
                    Found :=
                        Starting
                            ((Kind => Operator, Op => Var_Package_Op, Needed => 1, Extent => Extent, others => <>));
                end if;

                return;

            when others =>
                if Signature_Of (Op).Form = Expression then
                    Found := Starting ((Kind => Operator, Op => Op, Needed => Signature_Of (Op).Count, others => <>));
                else
                    Result := (if Signature_Of (Op).Form = Structured then AML_Operand_Type else Not_Implemented);
                    Fault := Op;
                end if;

                return;
        end case;

        if Result = Ok then
            Found := (Kind => Term_Value, Item => Item, others => <>);
        else
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Scan_Opcode_Term;

    --  Reads a TermArg at Position, then hands its value to whatever waits
    --  or starts its operator or method call: the one change to the stacks.
    procedure Begin_Term (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C)
                     and then (C.Pending_Top <= Pending_Base (C)
                               or else C.Pending (C.Pending_Top).Kind = Package_Build
                               or else C.Pending (C.Pending_Top).Collected < C.Pending (C.Pending_Top).Needed),
             Post => Valid (D, C)
    is
        Found : Scanned;
        Fault : Opcode := C.Fault;
        Built : Value;
    begin
        if Text.In_Span (C.Position, C.Span) and then Text.Starts_Name (D.Code.Data (C.Position))
          and then D.Code.Data (C.Position) /= 0
        then
            Scan_Name_Term (D, Context_Of (C), C.Position, Found, Result);
        else
            Scan_Opcode_Term (D, C.Slots (C.Frame_Top), Context_Of (C), C.Position, Fault, Found, Result);
            C.Fault := Fault;
        end if;

        if Result /= Ok then
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Found.Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        case Found.Kind is
            when Term_Value =>
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Push_Result
                    (D, C.Final, C.Pending, C.Started, C.Pending_Top,
                     Pending_Base (C), C.Frame_Top = 0, Found.Item);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                --  Proof steps: each part of the invariant, on this branch.
                pragma Assert (Data_Valid (D));
                pragma Assert (Stack_Valid (C.Pending, C.Started, C.Pending_Top));
                pragma Assert (Frames_Valid (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));

            when Term_Start =>
                Push_Start (C.Pending, C.Started, C.Pending_Top, Found.Start, Result);

                --  A package that could not start is let go.
                if Result /= Ok and then Found.Start.Kind = Package_Build then
                    Built := (Kind => Package_Kind, Object => Found.Start.Built, others => <>);
                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                    Drop (D, Built);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                end if;
                --  Proof steps: each part of the invariant, on this branch.
                pragma Assert (Data_Valid (D));
                pragma Assert (Stack_Valid (C.Pending, C.Started, C.Pending_Top));
                pragma Assert (Frames_Valid (C.Frames, C.Frame_Top, C.Started, C.Pending_Top));
        end case;
    end Begin_Term;

    --  Reads a SuperName or Target operand at Position as a target value,
    --  or finds a reference-producing expression (Index, RefOf, DerefOf) or
    --  a method call that must be read as a term (Is_Term). A SimpleName
    --  (Simple) names a method without calling it, as in RefOf (M000); in
    --  any other SuperName or Target a method name is a call (ACPICA
    --  AcpiPsGetNextNamepath, ACPI_POSSIBLE_METHOD_CALL). Reads the data only.
    procedure Scan_Target
        (D           : Data_State;
         Ctx         : Context;
         Position    : in out Code_Cursor;
         Conditional : Boolean;
         Simple      : Boolean;
         Item        : out Value;
         Is_Term     : out Boolean;
         Result      : in out Status)
    is
        Path       : Text.Name_Path;
        Node       : Node_Index;
        Lead       : Byte;
        Name_Start : constant Code_Cursor := Position;
    begin
        Item := Uninitialized_Value;
        Is_Term := False;

        if not Text.In_Span (Position, Ctx.Span) then
            Result := AML_Bad_Opcode;
            return;
        end if;

        Lead := D.Code.Data (Position);

        if Lead = 0 then
            --  NullName: no target.
            Position := Position + 1;
            Item := (Kind => No_Target, others => <>);
        elsif Text.Starts_Name (Lead) then
            Read_Name (D.Code.Data, Ctx.Span, Position, Path, Result);

            if Result /= Ok then
                return;
            end if;

            Resolve (D, Ctx, Path, Node);

            if Node /= No_Node and then Names.Value_Of (D.Space, Node).Kind = Method_Kind and then Simple then
                Item := Named (D, Name_Target, Node);
            elsif Node /= No_Node and then Names.Value_Of (D.Space, Node).Kind = Method_Kind then
                --  A method call: read again from its name, as a term.
                Position := Name_Start;
                Is_Term := True;
            elsif Node = No_Node and then Conditional then
                Item := (Kind => No_Target, others => <>);
            elsif Node = No_Node then
                Result := Not_Found;
            else
                Item := Named (D, Name_Target, Node);
            end if;
        elsif Lead in Byte (Local0_Op) .. Byte (Local7_Op) then
            Position := Position + 1;
            Item := (Kind => Local_Slot, Number => Word (Lead) - Word (Local0_Op), others => <>);
        elsif Lead in Byte (Arg0_Op) .. Byte (Arg6_Op) then
            Position := Position + 1;
            Item := (Kind => Arg_Slot, Number => Word (Lead) - Word (Arg0_Op), others => <>);
        elsif Lead = Byte (Text.Extended_Prefix) and then Next_Is_Debug (D.Code.Data, Ctx.Span, Position) then
            Position := Position + 2;
            Item := Debug_Value;
        else
            Is_Term := True;
        end if;
    end Scan_Target;

    ---------------------------------------------------------------------------
    --  Operands
    ---------------------------------------------------------------------------

    --  Re-reads the NameString an operand recorded (Path_Literal).
    procedure Path_Of (D : Data_State; Ctx : Context; Item : Value; Path : out Text.Name_Path; Result : in out Status)
        with No_Inline   --  keeps proof from copying it into every caller
    is
        Next   : Text.Cursor;
        Status : Text.Read_Status;
        --  Where the NameString starts; 0 or past the code is not a path.
        Start  : constant Natural := Clamp (Item.Number, Code_Bytes + 1);
    begin
        Path := (others => <>);

        if Item.Kind /= Path_Literal or else Start = 0 or else Start > Code_Bytes then
            Result := AML_Operand_Type;
            return;
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Text.Read_Name (D.Code.Data, Code_Cursor (Start), Ctx.Span, Path, Next, Status);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");

        if Status /= Text.Read then
            Result := AML_Bad_Opcode;
        end if;
    end Path_Of;

    --  A SuperName or Target operand: a target value for the top operator,
    --  or a reference-producing expression read as a term.
    procedure Read_Target_Operand
        (D      : in out Data_State;
         C      : in out Execution;
         Simple : Boolean;
         Result : in out Status)
        with Pre  => Valid (D, C)
                     and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind /= Package_Build
                     and then C.Pending (C.Pending_Top).Collected < C.Pending (C.Pending_Top).Needed,
             Post => Valid (D, C)
    is
        Item    : Value;
        Is_Term : Boolean;
    begin
        Scan_Target
            (D, Context_Of (C), C.Position, C.Pending (C.Pending_Top).Op = Cond_Ref_Of_Op, Simple, Item, Is_Term,
             Result);

        if Result /= Ok then
            return;
        elsif Is_Term then
            Begin_Term (D, C, Result);
        else
            pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Push_Result
                (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Read_Target_Operand;

    --  A NameString (kept as the code position it starts at) or a data
    --  operand of the given width, for the top operator.
    procedure Read_Literal_Operand
        (D      : in out Data_State;
         C      : in out Execution;
         Class  : Operand_Class;
         Result : in out Status)
        with Pre  => Valid (D, C)
                     and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind /= Package_Build
                     and then C.Pending (C.Pending_Top).Collected < C.Pending (C.Pending_Top).Needed,
             Post => Valid (D, C)
    is
        Start  : constant Code_Cursor := C.Position;
        Path   : Text.Name_Path;
        Number : Word;
        Item   : Value;
    begin
        if Class = Name_String then
            Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);
            Item := (Kind => Path_Literal, Number => Word (Start), others => <>);
        else
            Read_Data
                (D.Code.Data, C.Span, C.Position,
                 (case Class is when Byte_Data => 1, when Word_Data => 2, when others => 4), Number, Result);
            Item := Integer_Value (Number);
        end if;

        if Result = Ok then
            pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Push_Result
                (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Item);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end if;
    end Read_Literal_Operand;

    --  Reads the next operand of the top pending operator, by the class its
    --  signature gives that operand.
    procedure Read_Operand (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C)
                     and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind /= Package_Build
                     and then C.Pending (C.Pending_Top).Collected < C.Pending (C.Pending_Top).Needed,
             Post => Valid (D, C)
    is
        Top   : constant Pending_Index := C.Pending_Top;
        Class : Operand_Class := Term;
    begin
        if C.Pending (Top).Kind = Operator and then C.Pending (Top).Collected < AML.Opcodes.Max_Operands then
            Class := Signature_Of (C.Pending (Top).Op).Operands (C.Pending (Top).Collected + 1);
        end if;

        case Class is
            when Term =>
                Begin_Term (D, C, Result);

            when Super_Name | Target | Simple_Name =>
                Read_Target_Operand (D, C, Class = Simple_Name, Result);

            when Slot_Or_Term =>
                if Text.In_Span (C.Position, C.Span)
                  and then D.Code.Data (C.Position) in Byte (Local0_Op) .. Byte (Local7_Op)
                                                            | Byte (Arg0_Op) .. Byte (Arg6_Op)
                then
                    Read_Target_Operand (D, C, False, Result);
                else
                    Begin_Term (D, C, Result);
                end if;

            when Name_String | Byte_Data | Word_Data | DWord_Data =>
                Read_Literal_Operand (D, C, Class, Result);
        end case;
    end Read_Operand;

    --  Reads one Package element: data objects are evaluated. A name is
    --  resolved now, as ACPICA's AcpiDsResolvePackageElement does: a field
    --  unit or buffer field becomes the value it reads; any other name stays
    --  a reference to its object, so an element naming data reads that
    --  object as it is then (ACPICA shares the object itself). An Alias
    --  names its target.
    procedure Begin_Element (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C)
                     and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind = Package_Build,
             Post => Valid (D, C)
    is
        Path  : Text.Name_Path;
        Node  : Node_Index;
        Item  : Value;
        Held  : Value;
        Start : constant Code_Cursor := C.Position;
    begin
        if Text.In_Span (C.Position, C.Span) and then D.Code.Data (C.Position) /= 0
          and then Text.Starts_Name (D.Code.Data (C.Position))
        then
            Read_Name (D.Code.Data, C.Span, C.Position, Path, Result);

            if Result = Ok then
                Resolve (D, C, Path, Node);
                Held := (if Node = No_Node then Uninitialized_Value else Names.Value_Of (D.Space, Node));

                if Held.Kind = Alias_Kind then
                    Node := Node_Of (D, Held);
                    Held := (if Node = No_Node then Uninitialized_Value else Names.Value_Of (D.Space, Node));
                end if;

                if Node /= No_Node and then Held.Kind in Field_Unit_Kind | Buffer_Field_Kind then
                    Read_Node (D, Node, Item, Result);
                else
                    Item := (if Node = No_Node then Uninitialized_Value
                             else Named (D, Reference_Kind, Node));
                end if;

                --  Not declared yet while the tables load: resolved once they
                --  are (Set_Initialized), the element marked until then.
                if Node = No_Node and then not D.Initialized and then D.Deferrals < Deferred_Depth
                  and then C.Pending (C.Pending_Top).Built /= No_Object
                then
                    D.Deferrals := D.Deferrals + 1;
                    D.Deferred (D.Deferrals) :=
                        (Owner   => C.Pending (C.Pending_Top).Built,
                         Element => C.Pending (C.Pending_Top).Filled,
                         Name_At => Start,
                         Span    => C.Span,
                         Scope   => Context_Of (C).Scope);
                    Item := (Kind => Uninitialized, Number => Deferred_Marker + Word (D.Deferrals), others => <>);
                end if;
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Push_Result
                    (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Item);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            end if;
        else
            Begin_Term (D, C, Result);
        end if;
    end Begin_Element;

    ---------------------------------------------------------------------------
    --  Statements
    ---------------------------------------------------------------------------

    --  Declares the field units of a FieldList read from Position to the
    --  end of Extent (aml-core-machine-declare_field_list.adb).
    procedure Declare_Field_List
        (D        : in out Data_State;
         Slots    : in out Frame_Slots;
         Ctx      : Context;
         Position : in out Code_Cursor;
         Fault    : in out Opcode;
         Form     : Field_Form;
         First    : Node_Index;
         Second   : Node_Index;
         Bank     : Word;
         Flags    : Word;
         Extent   : Code_Span;
         Result   : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    procedure Declare_Field_List
        (D        : in out Data_State;
         Slots    : in out Frame_Slots;
         Ctx      : Context;
         Position : in out Code_Cursor;
         Fault    : in out Opcode;
         Form     : Field_Form;
         First    : Node_Index;
         Second   : Node_Index;
         Bank     : Word;
         Flags    : Word;
         Extent   : Code_Span;
         Result   : in out Status) is separate;

    procedure Begin_Statement (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C) and then C.Pending_Top <= Pending_Base (C),
             Post => Valid (D, C);

    procedure Begin_Statement (D : in out Data_State; C : in out Execution; Result : in out Status) is separate;

    --  Ends the innermost block when Position has passed its end.
    procedure End_Block (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C) and then C.Block_Top > Block_Base (C) and then C.Pending_Top <= Pending_Base (C),
             Post => Valid (D, C)
    is
        Ending : constant Block := C.Blocks (C.Block_Top);
        Extent : Code_Span;
    begin
        C.Block_Top := C.Block_Top - 1;

        case Ending.Kind is
            when Body_Block =>
                Return_Nothing (D, C, Result);

            when While_Block =>
                --  A pass ends: the predicate is tested again, keeping the
                --  loop's deadline (Loop_Mark).
                C.Position := Ending.Loop_Start;
                C.Loop_Marks (C.Block_Top + 1) :=
                    (Start => Ending.Loop_Start, Owner => Current_Owner (C), Deadline => Ending.Deadline);

            when If_Block =>
                --  A taken If skips its Else.
                if Else_Follows (D, C) then
                    C.Position := C.Position + 1;
                    Read_Package (D.Code.Data, C.Span, C.Position, Extent, Result);

                    if Result = Ok then
                        C.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
                    end if;
                end if;

            when Else_Block | Scope_Block =>
                null;
        end case;
    end End_Block;

    ---------------------------------------------------------------------------
    --  Executing operators (aml-core-machine-execute.adb)
    ---------------------------------------------------------------------------

    --  Runs the top pending operator, whose operands are all in.
    procedure Execute (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C) and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind = Operator,
             Post => Valid (D, C);

    --  Reads a table for Load (below, with the other table routines).
    procedure Stage_Table (D : in out Data_State; Source : Value; Load_Of : out Object_Index; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D);

    --  Whether a store to Target may write a field unit: a name holding one
    --  (or an Alias, which may), a Local or Arg holding a reference (a store
    --  through it), or a reference. Such a store waits for the operator's
    --  storing phase (Execute keeps it; Store_Next makes it).
    function Reaches_Field (D : Data_State; Slots : Slot_Stack; Frame : Frame_Index; Target : Value) return Boolean is
        (case Target.Kind is
             when Name_Target =>
                 Node_Of (D, Target) /= No_Node
                 and then Names.Value_Of (D.Space, Node_Of (D, Target)).Kind in Field_Unit_Kind | Alias_Kind,
             when Local_Slot =>
                 Frame > 0 and then Target.Number <= Word (Local_Number'Last)
                 and then Slots (Frame).Locals (Local_Number (Target.Number)).Kind = Reference_Kind,
             when Arg_Slot =>
                 Frame > 0 and then Target.Number <= Word (Arg_Number'Last)
                 and then Slots (Frame).Args (Arg_Number (Target.Number)).Kind = Reference_Kind,
             when Reference_Kind => True,
             when others => False);

    procedure Execute (D : in out Data_State; C : in out Execution; Result : in out Status) is separate;

    --  Lets go what an open storing phase holds, and closes it.
    procedure Clear_Stores (D : in out Data_State; Stores : in out Storing_Phase)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
    begin
        for I in Store_Slot loop
            pragma Loop_Invariant (Data_Valid (D));
            pragma Warnings
                (GNATprove, Off, "* is set by * but not used after the call",
                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Stores.Targets (I));
            Drop (D, Stores.Sources (I));
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end loop;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Stores.Item);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        Stores := (others => <>);
    end Clear_Stores;

    --  Makes one store of an open storing phase (Stores), then, once all are
    --  made, gives the operator's result to its waiter. Only Stores changes
    --  until then: a store that waits on a region (Region_Busy) leaves it as
    --  it is, and taken up again the same store goes on from where its field
    --  access stopped. A store that fails ends the operator, as a failed
    --  operator ends.
    procedure Make_Store
        (D      : in out Data_State;
         Slots  : in out Slot_Stack;
         Frame  : Frame_Index;
         Stores : in out Storing_Phase;
         Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Next   : Store_Slot;
        Target : Value;
        Copy   : Value;
    begin
        if Stores.Made >= Stores.Count then
            return;
        end if;

        Next := Stores.Made + 1;
        Target := Stores.Targets (Next);
        Copy := Stores.Sources (Next);
        Pool.Retain (D.Objects.Refs, Copy);

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        if Stores.Op /= Copy_Object_Op then
            Store_To (D, Slots, Frame, Target, Copy, Result);
        elsif Target.Kind = Name_Target and then Node_Of (D, Target) /= No_Node then
            Store_Unconverted (D, Node_Of (D, Target), Copy, False, Result);
        else
            Store_To (D, Slots, Frame, Target, Copy, Result, Checked => False);
        end if;

        if Result = Ok then
            Drop (D, Stores.Targets (Next));
            Drop (D, Stores.Sources (Next));
            Stores.Made := Next;
        end if;
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Make_Store;

    procedure Store_Next (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C) and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind = Storing,
             Post => Valid (D, C)
    is
        Item     : Value;
        Produces : Boolean;
    begin
        Make_Store (D, C.Slots, C.Frame_Top, C.Stores, Result);

        if Result = Region_Busy or else (Result = Ok and then C.Stores.Made < C.Stores.Count) then
            return;
        end if;

        --  All made, or one failed: the operator ends, its result going to
        --  what waits for it.
        Item := C.Stores.Item;
        Produces := C.Stores.Produces;
        C.Stores.Item := Uninitialized_Value;
        Clear_Stores (D, C.Stores);
        Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
        pragma Assert (Valid (D, C));   --  proof step

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        if Result = Ok and then Produces then
            Push_Result (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Item);
        else
            Drop (D, Item);
        end if;
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Store_Next;

    --  The operators that may read a field while they compute (through a
    --  reference or their target): Run keeps their operands, so that one
    --  whose read waits on a region can run again, its read going on from
    --  where it stopped. What they do before that read changes nothing.
    function Reads_Through (Op : Opcode) return Boolean is
        (Op in Size_Of_Op | Deref_Of_Op | Increment_Op | Decrement_Op | Acquire_Op | Release_Op | Signal_Op
             | Reset_Op | Wait_Op | Load_Op | Unload_Op);

    --  A finished Package or VarPackage: its object goes to whatever waits.
    procedure Finish_Package (D : in out Data_State; C : in out Execution)
        with Pre  => Valid (D, C) and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind = Package_Build,
             Post => Valid (D, C)
    is
        Top  : constant Pending_Index := C.Pending_Top;
        Item : Value := (Kind => Package_Kind, Object => C.Pending (Top).Built, others => <>);
    begin
        C.Pending (Top).Built := No_Object;
        C.Position := Code_Cursor'Min (Code_Cursor'Last, C.Pending (Top).Extent.Last + 1);
        Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Push_Result (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Item);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
    end Finish_Package;

    --  Packs a four-character name as a Name_Segment.
    function Segment_Of (Name : String) return Name_Segment is
        (Name_Segment (Character'Pos (Name (Name'First)))
         or Name_Segment (Character'Pos (Name (Name'First + 1))) * 16#100#
         or Name_Segment (Character'Pos (Name (Name'First + 2))) * 16#1_0000#
         or Name_Segment (Character'Pos (Name (Name'First + 3))) * 16#100_0000#)
        with Pre => Name'Length = 4;

    --  The \_ERR method's name.
    Error_Method_Name : constant String := "_ERR";

    --  The thread id \_ERR receives: one interpreter thread.
    Error_Thread : constant Word := 1;

    --  Routes a failed operator through \_ERR when the hosted runner asked
    --  for it: the operator is popped, a Handler waits for \_ERR's answer,
    --  and \_ERR (code, name, thread) is started. Result is Ok again if the
    --  call is under way; otherwise the failure stands.
    --  Routes a failure through \_ERR when the hosted runner asked for it: a
    --  Handler waits for \_ERR's answer on top of whatever waited for the
    --  failed operator, and \_ERR (code, name, thread) is started. Result is
    --  Ok again if the call is under way; otherwise the failure stands.
    procedure Divert (D : in out Data_State; C : in out Execution; Result : in out Status; In_Operand : Boolean)
        with Pre => Valid (D, C), Post => Valid (D, C)
    is
        Node    : Node_Index;
        Failure : constant Status := Result;
        Name    : constant String := AML.Exceptions.Name (Failure);
        Text    : Value;
        Made    : Status := Ok;
    begin
        if not D.Handle_Errors or else C.Handling or else Failure in Ok | AML_Loop_Timeout | Region_Busy then
            return;
        end if;

        Node := Names.Child (D.Space, Names.Root, Segment_Of (Error_Method_Name));

        if Node = No_Node or else Names.Value_Of (D.Space, Node).Kind /= Method_Kind then
            return;
        end if;

        --  Hosted diagnostics: what failed and where, before \_ERR sees it.
        Debug_Output
            ("[exception] " & Name & " opcode"
             & (if C.Pending_Top > 0 then AML.Opcodes.Opcode'Image (C.Pending (C.Pending_Top).Op) else " none")
             & " at" & Code_Cursor'Image (C.Position));

        --  A Handler and the \_ERR call go on top of whatever waits for the
        --  failed operator (which is gone, or never completed); without room
        --  for both, the failure stands.
        if not Has_Room (C.Pending, C.Pending_Top) or else C.Pending_Top > Pending_Depth - 2 then
            return;
        end if;

        New_Bytes (D, String_Kind, Name'Length, Text, Made);

        if Made /= Ok or else not Is_Bytes (Text) or else Byte_Length (D, Text) /= Name'Length then
            pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Drop (D, Text);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            return;
        end if;

        for I in 0 .. Name'Length - 1 loop
            pragma Loop_Invariant
                (Valid (D, C) and then Is_Bytes (Text) and then Byte_Length (D, Text) = Name'Length);
            Pool.Set_Byte (D.Objects.Bytes.Data, Payload (D, Text), I, Character'Pos (Name (Name'First + I)));
        end loop;

        --  The call is under way: with space for both entries the pushes keep
        --  Result as it is.
        Result := Ok;
        C.Handling := True;
        C.Operand_Failed := In_Operand;
        Push_Pending (C.Pending, C.Started, C.Pending_Top, (Kind => Handler, Needed => 1, others => <>), Result);
        Push_Pending
            (C.Pending, C.Started, C.Pending_Top,
             (Kind      => Invocation,
              Method    => Node,
              Needed    => 3,
              Collected => 3,
              Operands  => [1 => Integer_Value (AML.Exceptions.Code (Failure)), 2 => Text,
                            3 => Integer_Value (Error_Thread), others => Uninitialized_Value],
              others    => <>),
             Result);
    end Divert;

    --  \_ERR has answered: 0 lets execution go on, the failed operator's
    --  waiter getting nothing (an uninitialized value); anything else is the
    --  status the failure becomes.
    procedure Finish_Handler (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C) and then C.Pending_Top > Pending_Base (C)
                     and then C.Pending (C.Pending_Top).Kind = Handler,
             Post => Valid (D, C)
    is
        Answer  : Value := C.Pending (C.Pending_Top).Operands (1);
        Nothing : Value := (if C.Operand_Failed then Failed_Value else Missing_Value);
    begin
        C.Pending (C.Pending_Top).Operands (1) := Uninitialized_Value;
        Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
        C.Handling := False;

        if Answer.Kind = Integer_Kind and then Answer.Number = 0
          and then C.Pending_Top > Pending_Base (C) and then not Has_Room (C.Pending, C.Pending_Top)
        then
            --  Divert left room in the waiter; anything else is a machine fault.
            Result := AML_Internal;
        elsif Answer.Kind = Integer_Kind and then Answer.Number = 0 then
            pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
            Push_Result
                (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0, Nothing);
            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        else
            Result := (if Answer.Kind = Integer_Kind then AML.Exceptions.From_Code (Answer.Number) else Error);
        end if;

        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Answer);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        pragma Assert (Valid (D, C));   --  proof step
    end Finish_Handler;

    --  Finishes the top pending operator.
    procedure Complete (D : in out Data_State; C : in out Execution; Result : in out Status)
        with Pre  => Valid (D, C) and then C.Pending_Top > Pending_Base (C),
             Post => Valid (D, C)
    is
        Top : constant Pending_Index := C.Pending_Top;
    begin
        --  An operand whose reading failed and was handled: the operator or
        --  call fails with it, already reported, and its waiter gets nothing.
        if C.Pending (Top).Kind in Operator | Invocation
          and then (for some I in 1 .. C.Pending (Top).Collected => Is_Failed (C.Pending (Top).Operands (I)))
        then
            --  A Buffer's initializer or a BankField's field list after its
            --  operands is data, not terms: execution going on (\_ERR,
            --  module-level code) goes on past it.
            if C.Pending (Top).Kind = Operator and then C.Pending (Top).Op in Buffer_Op | Bank_Field_Op then
                C.Position := Code_Cursor'Min (Code_Cursor'Last, C.Pending (Top).Extent.Last + 1);
            end if;
            Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);

            if C.Pending_Top > Pending_Base (C) then
                declare
                    Nothing : Value := Missing_Value;
                begin
                    pragma Warnings
                        (GNATprove, Off, "* is set by * but not used after the call",
                         Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                    Push_Result
                        (D, C.Final, C.Pending, C.Started, C.Pending_Top, Pending_Base (C), C.Frame_Top = 0,
                         Nothing);
                    pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                end;
            end if;

            pragma Assert (Valid (D, C));   --  proof step
            return;
        end if;

        --  An operand a handled exception left missing: the operator or call
        --  cannot run, and its own waiter is left missing in turn. A Return
        --  still returns, with nothing, and reports nothing, as in ACPICA.
        if C.Pending (Top).Kind in Operator | Invocation
          and then not (C.Pending (Top).Kind = Operator and then C.Pending (Top).Op = Return_Op)
          and then (for some I in 1 .. C.Pending (Top).Collected => Is_Missing (C.Pending (Top).Operands (I)))
        then
            --  A Buffer's initializer or a BankField's field list after its
            --  operands is data, not terms: execution going on (\_ERR,
            --  module-level code) goes on past it.
            if C.Pending (Top).Kind = Operator and then C.Pending (Top).Op in Buffer_Op | Bank_Field_Op then
                C.Position := Code_Cursor'Min (Code_Cursor'Last, C.Pending (Top).Extent.Last + 1);
            end if;

            --  Module-level code: a Name whose value failed is not declared,
            --  and the table load goes on, the failure already reported
            --  (ACPICA's AcpiPsParseLoop "ignoring error and continuing
            --  table load").
            if C.Pending (Top).Kind = Operator and then C.Pending (Top).Op = Name_Op
              and then C.Frame_Top > 0 and then not C.Frames (C.Frame_Top).Temporary
            then
                Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
                pragma Assert (Valid (D, C));   --  proof step
                return;
            end if;

            Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
            Result := AML_No_Return_Value;
            pragma Assert (Valid (D, C));   --  proof step
            return;
        end if;

        case C.Pending (C.Pending_Top).Kind is
            when Package_Build =>
                Finish_Package (D, C);

            when Invocation =>
                --  Above the frame's base no invocation has started yet.
                Call (D, C, Result);

                --  A call refused before it started (no such method, a sync
                --  level too high) goes, as a failed operator does, so its
                --  waiter is on top for what comes next.
                if Result /= Ok and then C.Pending_Top = Top and then C.Started (Top) = 0 then
                    Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
                end if;

                pragma Assert (Valid (D, C));   --  proof step

            when Operator =>
                Execute (D, C, Result);

            when Handler =>
                Finish_Handler (D, C, Result);

            when Storing =>
                Store_Next (D, C, Result);
        end case;
    end Complete;

    ---------------------------------------------------------------------------
    --  The loop
    ---------------------------------------------------------------------------

    --  Abandons an evaluation: every frame, block and pending operator.
    procedure Unwind (D : in out Data_State; C : in out Execution)
        with Pre => Valid (D, C), Post => Valid (D, C) and then C.Frame_Top = 0 and then C.Pending_Top = 0
    is
    begin
        while C.Frame_Top > 0 loop
            pragma Loop_Invariant (Valid (D, C));
            Pop_Frame (D, C);
        end loop;

        while C.Pending_Top > 0 loop
            pragma Loop_Invariant (Valid (D, C) and then C.Frame_Top = 0);
            Pop_Pending (D, C.Pending, C.Started, C.Pending_Top);
        end loop;

        C.Block_Top := 0;
    end Unwind;

    --  Decides whether the top operator, a Sleep, Stall or Wait with all
    --  its operands in, must wait, and until when: Blocked if so, else Due,
    --  so it runs at once (an operand it cannot use is refused when it runs).
    --  Whether what an execution waits on lets it go on: an Event with a
    --  signal to take; a lock that is free or its own; anything else at
    --  once. A Mutex whose level is below the execution's lets it go on
    --  too, to be refused (AE_AML_MUTEX_ORDER) rather than waited for.
    function Released (D : Data_State; C : Execution; Object : Object_Id) return Boolean is
        (case D.Objects.Records (Object).Kind is
             when Event_Kind => Pool.Signals (D.Objects, Object) > 0,
             when Mutex_Kind =>
                 Pool.Lock_Depth (D.Objects, Object) = 0
                 or else Pool.Lock_Owner (D.Objects, Object) = C.Id
                 or else C.Sync_Level > (D.Objects.Records (Object).A and Sync_Level_Mask),
             when Method_Kind =>
                 Pool.Lock_Depth (D.Objects, Object) = 0 or else Pool.Lock_Owner (D.Objects, Object) = C.Id,
             when others => True);

    --  Whether the top pending entry must first wait: a Sleep, Stall, Wait
    --  or Acquire; or a call of a Serialized method another execution is in.
    function Must_Wait (D : Data_State; C : Execution) return Boolean is
        (C.Pending_Top > 0
         and then (case C.Pending (C.Pending_Top).Kind is
                       when Operator =>
                           C.Pending (C.Pending_Top).Op in Sleep_Op | Stall_Op | Wait_Op | Acquire_Op
                           or else (C.Pending (C.Pending_Top).Op = Notify_Op
                                    and then D.Waiting_Notices = Notice_Depth),
                       when Invocation =>
                           Method_Busy (D, C.Id, C.Pending (C.Pending_Top).Method),
                       when others => False));

    procedure Begin_Wait (D : in out Data_State; C : in out Execution)
        with Pre  => Valid (D, C) and then C.Pending_Top > 0,
             Post => Valid (D, C) and then C.Pending_Top = C.Pending_Top'Old
    is
        Op       : constant Opcode := C.Pending (C.Pending_Top).Op;
        First    : constant Value := C.Pending (C.Pending_Top).Operands (1);
        Second   : constant Value := C.Pending (C.Pending_Top).Operands (2);
        Now      : constant Word := Read_Timer;
        Amount   : Word;
        Outcome  : Status := Ok;
        Event    : Value;
    begin
        C.Wait := Due;
        C.Wake_At := Now;
        C.Wait_On := No_Object;
        C.Wait_Notice := False;
        C.Wait_Region := False;
        C.Spin := C.Pending (C.Pending_Top).Kind = Operator and then Op = Stall_Op;

        --  A Notify whose queue is full waits until the service takes one.
        if C.Pending (C.Pending_Top).Kind = Operator and then Op = Notify_Op then
            if D.Waiting_Notices = Notice_Depth then
                C.Wait_Notice := True;
                C.Wake_At := Word'Last;
                C.Wait := Waiting;
            end if;

            return;
        end if;

        --  A Serialized method's call waits, for as long as it takes, until
        --  its lock is free (ACPICA's AcpiDsBeginMethodExecution).
        if C.Pending (C.Pending_Top).Kind = Invocation then
            if Method_Busy (D, C.Id, C.Pending (C.Pending_Top).Method) then
                C.Wait_On := Names.Value_Of (D.Space, C.Pending (C.Pending_Top).Method).Object;
                C.Wake_At := Word'Last;
                C.Wait := Waiting;
            end if;

            return;
        end if;

        case Op is
            when Sleep_Op =>
                To_Integer (D, First, Amount, Outcome);
                C.Wake_At := Later (Now, Word'Min (Amount, Longest_Sleep) * Ticks_Per_Millisecond);

            when Stall_Op =>
                To_Integer (D, First, Amount, Outcome);

                if Amount <= Longest_Stall then
                    C.Wake_At := Later (Now, Amount * Ticks_Per_Microsecond);
                end if;

            when others =>
                Read_Target (D, C.Slots, C.Frame_Top, First, Event, Outcome);
                To_Integer (D, Second, Amount, Outcome);
                Amount := Amount and Timeout_Mask;
                C.Gave_Up := False;
                C.Acquire_By :=
                    (if Amount = Wait_For_Ever then Word'Last else Later (Now, Amount * Ticks_Per_Millisecond));

                --  Wait waits on an Event, Acquire on a Mutex; any other
                --  object is refused when the operator runs, without waiting.
                if Outcome = Ok and then Event.Kind = (if Op = Acquire_Op then Mutex_Kind else Event_Kind)
                  and then Event.Object /= No_Object
                  and then not Released (D, C, Event.Object) and then Amount > 0
                then
                    C.Wait_On := Event.Object;
                    C.Wake_At :=
                        (if Amount = Wait_For_Ever then Word'Last else Later (Now, Amount * Ticks_Per_Millisecond));
                end if;

                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Event);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        end case;

        if Outcome = Ok and then C.Wake_At > Now then
            C.Wait := Waiting;
        end if;
    end Begin_Wait;

    procedure Run (D : in out Data_State; C : in out Execution; Fuel : Natural; Result : in out Status)
        with Pre => Valid (D, C), Post => Valid (D, C) and then (if Result /= Ok then Idle (C))
    is
        Steps      : Natural := Fuel;
        Top        : Pending_Index;
        In_Operand : Boolean;       --  this step reads an operand of the top operator
        Restart    : Code_Cursor;   --  where this step began, to take it up again
        Retakeable : Boolean;       --  a step that, waiting on a region, can begin again
        Keeping    : Boolean;       --  an operator's operands are kept (Reads_Through)
        Kept       : Pending_Operator;
    begin
        --  The field accesses that follow are this execution's.
        if C.Id not in Execution_Slot then
            Result := AML_Internal;
            pragma Assert (Valid (D, C));   --  proof step
        end if;

        D.Running := C.Id;

        while Result = Ok loop
            pragma Loop_Invariant (Valid (D, C));

            exit when C.Frame_Top = 0 and then C.Pending_Top = 0;
            exit when C.Wait = Waiting;
            In_Operand := False;
            Retakeable := False;
            Restart := C.Position;
            D.Step_Accesses := 0;

            --  The turn is over; Resume goes on.
            exit when Steps = 0;

            Steps := Steps - 1;

            if C.Pending_Top > Pending_Base (C) then
                Top := C.Pending_Top;

                if C.Pending (Top).Kind = Package_Build then
                    if C.Position <= C.Pending (Top).Extent.Last then
                        Retakeable := True;
                        Begin_Element (D, C, Result);
                        pragma Assert (Valid (D, C));   --  proof step
                    else
                        Complete (D, C, Result);
                        pragma Assert (Valid (D, C));   --  proof step
                    end if;
                elsif C.Pending (Top).Kind = Storing then
                    Retakeable := True;
                    Store_Next (D, C, Result);
                    pragma Assert (Valid (D, C));   --  proof step
                elsif C.Pending (Top).Kind = Handler and then C.Pending (Top).Collected < C.Pending (Top).Needed then
                    --  \_ERR's answer arrives from its call, never from the code.
                    Result := AML_Internal;
                elsif C.Pending (Top).Collected < C.Pending (Top).Needed then
                    In_Operand := True;
                    Retakeable := True;
                    Read_Operand (D, C, Result);
                    pragma Assert (Valid (D, C));   --  proof step
                elsif C.Wait = Running and then Must_Wait (D, C) then
                    Begin_Wait (D, C);
                    pragma Assert (Valid (D, C));   --  proof step
                else
                    C.Wait := Running;
                    Keeping := C.Pending (Top).Kind = Operator and then Reads_Through (C.Pending (Top).Op);

                    if Keeping then
                        Kept := C.Pending (Top);

                        for I in Operand_Slot loop
                            Pool.Retain (D.Objects.Refs, Kept.Operands (I));
                        end loop;
                    end if;

                    Complete (D, C, Result);

                    if Keeping and then Result = Region_Busy and then Has_Room (C.Pending, C.Pending_Top) then
                        --  Back as it was, to run again once the region is ready.
                        Push_Pending (C.Pending, C.Started, C.Pending_Top, Kept, Result);
                        Retakeable := Result = Region_Busy;
                    elsif Keeping then
                        for I in Operand_Slot loop
                            pragma Loop_Invariant (Valid (D, C));
                            pragma Warnings
                                (GNATprove, Off, "* is set by * but not used after the call",
                                 Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                            Drop (D, Kept.Operands (I));
                            pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
                        end loop;
                    end if;

                    pragma Assert (Valid (D, C));   --  proof step
                end if;
            elsif C.Block_Top > Block_Base (C) then
                if C.Position > C.Blocks (C.Block_Top).Extent.Last then
                    End_Block (D, C, Result);
                    pragma Assert (Valid (D, C));   --  proof step
                else
                    Begin_Statement (D, C, Result);
                    pragma Assert (Valid (D, C));   --  proof step
                end if;
            else
                Return_Nothing (D, C, Result);
                pragma Assert (Valid (D, C));   --  proof step
            end if;

            pragma Assert (Valid (D, C));   --  proof step: every step keeps the invariant

            --  A field access found its provider Busy. An operand or element
            --  read pushed nothing before its access: from where the step
            --  began it reads the same name again, and the access goes on from
            --  its log. The execution waits until the service takes it up.
            if Result = Region_Busy then
                if Retakeable then
                    C.Position := Restart;
                    C.Wait := Waiting;
                    C.Wait_Region := True;
                    C.Wake_At := Word'Last;

                    --  A field access waiting for \_GL's Mutex, which
                    --  another execution holds: it waits on that Mutex.
                    C.Wait_On := D.Busy_On;
                    C.Wait_Space := D.Busy_Space;
                    D.Busy_On := No_Object;
                    Result := Ok;
                else
                    Result := AML_Internal;
                end if;
            end if;

            --  Hosted test runs may route the failure through \_ERR.
            if Result /= Ok then
                Divert (D, C, Result, In_Operand);
            end if;
        end loop;

        if Result /= Ok then
            C.Wait := Running;
            Abandon_Access (D, C.Id);
            Clear_Stores (D, C.Stores);
            Unwind (D, C);
        end if;

        --  An evaluation that has ended holds nothing.
        if Idle (C) then
            Give_All (D, C.Sync_Level, C.Held);
        end if;
    end Run;

    ---------------------------------------------------------------------------
    --  Use
    ---------------------------------------------------------------------------

    --  What \_OS evaluates to; ACPICA reports the same, and firmware
    --  written for it expects nothing else.
    Operating_System_Name : constant String := "Microsoft Windows NT";

    --  \_REV: the ACPI revision this interpreter implements (2 = ACPI 2.0+
    --  64-bit integers, as ACPICA reports).
    Supported_Revision : constant Word := 2;

    --  The root objects ACPI predefines (ACPI 6.5, 5.3.1), owned by no
    --  table, so no Unload removes them.
    procedure Predefine (D : in out Data_State; Result : in out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Head   : Node_Index := No_Node;
        Item   : Value;
        Object : Object_Index;
        Done   : Boolean;

        --  Adds a root object, taking Held's reference either way.
        procedure Add (Name : String; Held : Value)
            with Pre => Name'Length = 4 and then Data_Valid (D), Post => Data_Valid (D)
        is
            Added : Names.Add_Status;
            Owned : Value := Held;
        begin
            Names.Add (D.Space, Names.Root, Segment_Of (Name), Owned, Names.No_Owner, Head, Added);

            if Added /= Names.Added then
                Result := No_Memory;
                pragma Warnings
                    (GNATprove, Off, "* is set by * but not used after the call",
                     Reason => "clear-on-give-up: a cleared reference cannot be released twice");
                Drop (D, Owned);
                pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
            end if;
        end Add;

    begin
        Add ("_GPE", (Kind => Scope_Kind, others => <>));
        Add ("_PR_", (Kind => Scope_Kind, others => <>));
        Add ("_SB_", (Kind => Device_Kind, others => <>));
        Add ("_SI_", (Kind => Device_Kind, others => <>));
        Add ("_TZ_", (Kind => Device_Kind, others => <>));
        Add ("_REV", Integer_Value (Supported_Revision));

        Pool.Create (D.Objects, Mutex_Kind, Object, Done);

        if Done then
            D.Global_Lock := Object;
            Add ("_GL_", (Kind => Mutex_Kind, Object => Object, others => <>));
        else
            Result := No_Memory;
        end if;

        New_Bytes (D, String_Kind, Operating_System_Name'Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (D, Item) = Operating_System_Name'Length then
            for I in 0 .. Operating_System_Name'Length - 1 loop
                pragma Loop_Invariant (Data_Valid (D) and then Is_Bytes (Item)
                                       and then Byte_Length (D, Item) = Operating_System_Name'Length);
                Pool.Set_Byte
                    (D.Objects.Bytes.Data, Payload (D, Item), I,
                     Character'Pos (Operating_System_Name (Operating_System_Name'First + I)));
            end loop;

            Add ("_OS_", Item);
        end if;

        Pool.Create (D.Objects, Method_Kind, Object, Done);

        if Done then
            declare
                Prev_Head : constant Node_Index := Head;
            begin
                D.Objects.Records (Object).A := 1 or Method_Scanned;
                Add ("_OSI", (Kind => Method_Kind, Object => Object, others => <>));

                if Head /= Prev_Head then
                    D.OSI_Node := Head;
                end if;
            end;
        else
            Result := No_Memory;
        end if;

        --  The predefined objects' owner chain, newest first.
        D.Predefined := Head;
    end Predefine;

    procedure Initialize (D : in out Data_State; Result : out Status) is
    begin
        Result := Ok;
        Names.Initialize (D.Space);
        D.Width := Bits_64;
        D.Next_Owner := 1;
        Predefine (D, Result);
    end Initialize;

    --  Records a table for DataTableRegion and LoadTable: a Table_Handle
    --  object with A = its signature, B = its first byte in the code arena,
    --  C = its length, N1 = the node it was loaded under (No_Node: installed
    --  but not loaded), Target = the table recorded before it.
    Signature_Bytes : constant := 4;

    procedure Register_Table
        (D         : in out Data_State;
         Signature : Text.Byte_String;
         Span      : Code_Span;
         Under     : Node_Index;
         Result    : in out Status)
        with Pre  => Data_Valid (D) and then Signature'First = 1 and then Signature'Length = Signature_Bytes,
             Post => Data_Valid (D)
    is
        Object : Object_Index;
        Done   : Boolean;
    begin
        Pool.Create (D.Objects, Table_Handle_Kind, Object, Done);

        if not Done then
            Result := No_Memory;
            return;
        end if;

        Pool.Describe
            (D.Objects, Object,
             (A      => Word (Signature (1)) or Interfaces.Shift_Left (Word (Signature (2)), 8)
                        or Interfaces.Shift_Left (Word (Signature (3)), 16)
                        or Interfaces.Shift_Left (Word (Signature (4)), 24),
              B      => Word (Span.First),
              C      => (if Span.Last >= Span.First then Word (Span.Last - Span.First + 1) else 0),
              N1     => Under,
              Target => D.Tables,
              others => <>));
        D.Tables := Object;
    end Register_Table;

    --  Reads a table for Load from Source, as ACPICA's AcpiExLoadOp does: a
    --  SystemMemory region, or a Buffer; anything else is
    --  AE_AML_OPERAND_TYPE. The header's length must cover a header
    --  (AE_INVALID_TABLE_LENGTH) and lie within the source: a Buffer's
    --  (AE_AML_BUFFER_LIMIT), or a region's (AE_AML_REGION_LIMIT, where
    --  ACPICA would read past it). A table identical to one recorded is that
    --  one (ACPICA's AcpiTbCheckDuplication): AE_ALREADY_EXISTS if loaded.
    --  Otherwise the table is recorded, installed but not loaded. Load_Of
    --  names the table to load.
    procedure Stage_Table (D : in out Data_State; Source : Value; Load_Of : out Object_Index; Result : in out Status)
    is
        System_Memory : constant Byte := 0;
        Space_Mask    : constant Word := 16#FF#;
        Byte_Mask     : constant Word := 16#FF#;

        Is_Region : constant Boolean := Source.Kind = Region_Kind and then Source.Object /= No_Object;
        Header    : Text.Byte_String (1 .. Header_Bytes) := [others => 0];
        Available : Word;
        Length    : Natural;
        Span      : Code_Span;
        Done      : Boolean;
        Datum     : Byte;
        Table     : Object_Index;
        Same      : Boolean;

        --  The source's byte at Offset (below Available).
        procedure Byte_At (Offset : Natural; Item : out Byte; Read : out Boolean) is
            Word_Read : Word;
            Outcome   : Region_Outcome;
        begin
            Item := 0;
            Read := False;

            if Is_Region then
                --  SystemMemory, which never waits: Busy fails like Refused.
                Read_Region
                    (D.Running, No_Node, 0, Byte (D.Objects.Records (Source.Object).A and Space_Mask),
                     D.Objects.Records (Source.Object).B + Word (Offset), ACPI_FADT.Transactions.Byte_Access,
                     Word_Read, Outcome);
                Read := Outcome = AML.Done;
                Item := Byte (Word_Read and Byte_Mask);
            elsif Is_Bytes (Source) and then Offset < Byte_Length (D, Source) then
                Item := Byte_Of (D, Source, Offset);
                Read := True;
            end if;
        end Byte_At;
    begin
        Load_Of := No_Object;

        if Is_Region and then (D.Objects.Records (Source.Object).A and Space_Mask) = Word (System_Memory) then
            Available := D.Objects.Records (Source.Object).C;
        elsif Source.Kind = Buffer_Kind and then Is_Bytes (Source) then
            Available := Word (Byte_Length (D, Source));
        else
            Result := AML_Operand_Type;
            return;
        end if;

        if Available < Header_Bytes then
            Result := Invalid_Table_Length;
            return;
        end if;

        for I in Header'Range loop
            Byte_At (I - 1, Header (I), Done);

            if not Done then
                Result := AML_Region_Limit;
                return;
            end if;
        end loop;

        Length := Natural (Header (Length_Offset + 1)) + Natural (Header (Length_Offset + 2)) * 16#100#
            + Natural (Header (Length_Offset + 3)) * 16#1_0000#
            + Natural'Min (Natural (Header (Length_Offset + 4)), 16#7F#) * 16#100_0000#;

        if Length < Header_Bytes then
            Result := Invalid_Table_Length;
            return;
        elsif Word (Length) > Available then
            Result := (if Is_Region then AML_Region_Limit else AML_Buffer_Limit);
            return;
        end if;

        Text.Reserve (D.Code, Length, Span, Done);

        if not Done then
            Result := No_Memory;
            return;
        end if;

        for I in 0 .. Length - 1 loop
            pragma Loop_Invariant (Data_Valid (D) and then Span.Last - Span.First + 1 = Length);
            Byte_At (I, Datum, Done);

            if not Done then
                Text.Release_Top (D.Code, Span);
                Result := AML_Region_Limit;
                return;
            end if;

            D.Code.Data (Span.First + I) := Datum;
        end loop;

        --  The same table recorded before is that table.
        Table := D.Tables;

        for Step in 1 .. Object_Count loop
            pragma Loop_Invariant (Data_Valid (D) and then Span.Last - Span.First + 1 = Length);
            exit when Table = No_Object;
            Same := D.Objects.Records (Table).C = Word (Length)
                and then D.Objects.Records (Table).B in 1 .. Word (Code_Bytes - Length + 1)
                and then (for all I in 0 .. Length - 1 =>
                              D.Code.Data (Clamp (D.Objects.Records (Table).B, Code_Bytes - Length + 1) + I)
                              = D.Code.Data (Span.First + I));

            if Same then
                Text.Release_Top (D.Code, Span);

                if D.Objects.Records (Table).N1 /= No_Node then
                    Result := Already_Exists;
                else
                    Load_Of := Table;
                end if;

                return;
            end if;

            Table := D.Objects.Records (Table).Target;
        end loop;

        Register_Table
            (D, [D.Code.Data (Span.First), D.Code.Data (Span.First + 1), D.Code.Data (Span.First + 2),
                 D.Code.Data (Span.First + 3)],
             Span, No_Node, Result);

        if Result = Ok then
            Load_Of := D.Tables;
        else
            Text.Release_Top (D.Code, Span);
        end if;
    end Stage_Table;

    --  Copies a table, as long as its header says, into the code arena:
    --  Span holds at least the header.
    procedure Append_Table
        (Code   : in out Text.Code_Store;
         Table  : Text.Byte_String;
         Span   : out Code_Span;
         Result : out Status)
        with Pre  => Table'First = 1 and then Table'Length <= Code_Bytes,
             Post => (if Result = Ok
                      then Table'Length >= Header_Bytes
                           and then Span.Last >= Span.First and then Span.Last - Span.First + 1 >= Header_Bytes)
    is
        Done   : Boolean;
        Length : Natural;
    begin
        Result := Ok;
        Span := Empty_Span;

        if Table'Length < Header_Bytes then
            Result := AML_Bad_Opcode;
            return;
        end if;

        Length := Natural (Table (Length_Offset + 1)) + Natural (Table (Length_Offset + 2)) * 16#100#
            + Natural (Table (Length_Offset + 3)) * 16#1_0000#
            + Natural'Min (Natural (Table (Length_Offset + 4)), 16#7F#) * 16#100_0000#;

        if Length < Header_Bytes or else Length > Table'Length then
            Result := AML_Bad_Opcode;
            return;
        end if;

        Text.Append (Code, Table (1 .. Length), Span, Done);

        if not Done then
            Result := No_Memory;
        end if;
    end Append_Table;

    procedure Install_Table
        (D      : in out Data_State;
         Table  : Text.Byte_String;
         Handle : out Object_Index;
         Result : out Status)
    is
        Span : Code_Span;
    begin
        Handle := No_Object;
        Append_Table (D.Code, Table, Span, Result);

        if Result = Ok then
            Register_Table (D, Table (1 .. Signature_Bytes), Span, No_Node, Result);
        end if;

        if Result = Ok then
            Handle := D.Tables;
        end if;
    end Install_Table;

    --  Begins a table's module-level code (its body, Code) in C, loaded
    --  under the root, and runs it for a turn.
    procedure Begin_Module
        (D      : in out Data_State;
         C      : in out Execution;
         Code   : Code_Span;
         Table  : Object_Index;
         Fuel   : Natural;
         Result : in out Status)
        with Pre  => Valid (D, C) and then Idle (C) and then Result = Ok,
             Post => Valid (D, C) and then (if Result /= Ok then Idle (C))
    is
    begin
        if Table /= No_Object and then D.Owned_Tables < Table_Owner_Depth then
            D.Owned_Tables := D.Owned_Tables + 1;
            D.Table_Owners (D.Owned_Tables) := (Owner => D.Next_Owner, Table => Table);
        end if;

        C.Frame_Top := 1;
        C.Frames (1) := (Owner => D.Next_Owner, Temporary => False, Return_At => C.Position,
                         Return_Span => C.Span, others => <>);
        C.Slots (1) := (Owner => D.Next_Owner, others => <>);

        if D.Next_Owner < Names.Owner_Tag'Last then
            D.Next_Owner := D.Next_Owner + 1;
        end if;

        C.Span := Code;
        C.Position := Code.First;
        Push_Block
            (C.Blocks, C.Block_Top, (Kind => Body_Block, Extent => Code, Scope => Names.Root, others => <>), Result);

        if Result = Ok then
            Run (D, C, Fuel, Result);
        else
            Unwind (D, C);
        end if;
    end Begin_Module;

    --  The data half of loading an installed table: its body (Code), the
    --  integer width if it is the first table, and its record marked loaded.
    procedure Mark_Installed_Loaded
        (D      : in out Data_State;
         Handle : Object_Id;
         Code   : out Code_Span;
         Result : out Status)
        with Pre => Data_Valid (D), Post => Data_Valid (D)
    is
        Start : constant Natural := Clamp (D.Objects.Records (Handle).B, Code_Bytes);
        Count : constant Natural := Clamp (D.Objects.Records (Handle).C, Code_Bytes);
    begin
        Code := Empty_Span;
        Result := Ok;

        if D.Objects.Records (Handle).Kind /= Table_Handle_Kind
          or else Word (Start) /= D.Objects.Records (Handle).B or else Word (Count) /= D.Objects.Records (Handle).C
          or else Start = 0 or else Count < Header_Bytes or else Count - 1 > Code_Bytes - Start
        then
            --  A table is its header at least; one with no body (acpiexec's
            --  own DSDT) loads, and runs nothing.
            Result := AML_Internal;
            return;
        elsif D.Objects.Records (Handle).N1 /= No_Node then
            Result := Already_Exists;
            return;
        end if;

        Pool.Set_Loaded (D.Objects, Handle, Names.Root, No_Node);

        --  The first table loaded sets the integer width (its revision).
        if D.Next_Owner = 1 then
            D.Width := (if D.Code.Data (Start + Revision_Offset) < Wide_Revision then Bits_32 else Bits_64);
        end if;

        Code := (First => Start + Header_Bytes, Last => Start + Count - 1);
    end Mark_Installed_Loaded;

    procedure Load_Installed
        (D      : in out Data_State;
         C      : in out Execution;
         Handle : Object_Id;
         Fuel   : Natural;
         Result : out Status)
    is
        Code : Code_Span;
    begin
        Mark_Installed_Loaded (D, Handle, Code, Result);

        if Result = Ok then
            Begin_Module (D, C, Code, Handle, Fuel, Result);
        end if;
    end Load_Installed;

    procedure Load_Table
        (D      : in out Data_State;
         C      : in out Execution;
         Table  : Text.Byte_String;
         Fuel   : Natural;
         Result : out Status)
    is
        Span    : Code_Span;
        Body_Of : Code_Span;
    begin
        Append_Table (D.Code, Table, Span, Result);

        if Result /= Ok then
            return;
        end if;

        if D.Next_Owner = 1 then
            D.Width := (if Table (Revision_Offset + 1) < Wide_Revision then Bits_32 else Bits_64);
        end if;

        Register_Table (D, Table (1 .. Signature_Bytes), Span, Names.Root, Result);

        if Result /= Ok then
            return;
        end if;

        Body_Of := (First => Span.First + Header_Bytes, Last => Span.Last);
        Begin_Module (D, C, Body_Of, D.Tables, Fuel, Result);
    end Load_Table;

    procedure Evaluate
        (D      : in out Data_State;
         C      : in out Execution;
         Node   : Node_Id;
         Args   : Arg_Values;
         Count  : Arg_Count;
         Fuel   : Natural;
         Item   : out Value;
         Result : out Status)
    is
        Held    : constant Value := Names.Value_Of (D.Space, Node);
        Call_Of : Pending_Operator;
        Needed  : Operand_Count;
    begin
        Result := Ok;

        if Held.Kind /= Method_Kind or else Held.Object = No_Object then
            Read_Node (D, Node, Item, Result);
            return;
        end if;

        Needed := Operand_Count (D.Objects.Records (Held.Object).A and Method_Arg_Mask);
        Call_Of := (Kind => Invocation, Method => Node, Needed => Needed, Collected => Needed, others => <>);

        for I in 1 .. Needed loop
            if I <= Count then
                Call_Of.Operands (I) := Args (I - 1);
                Pool.Retain (D.Objects.Refs, Call_Of.Operands (I));
            end if;
        end loop;

        Item := C.Final;
        C.Final := Uninitialized_Value;
        pragma Warnings
            (GNATprove, Off, "* is set by * but not used after the call",
             Reason => "clear-on-give-up: a cleared reference cannot be released twice");
        Drop (D, Item);
        pragma Warnings (GNATprove, On, "* is set by * but not used after the call");
        Push_Pending (C.Pending, C.Started, C.Pending_Top, Call_Of, Result);

        if Result = Ok then
            Run (D, C, Fuel, Result);
        end if;

        Item := C.Final;
        C.Final := Uninitialized_Value;
    end Evaluate;

    procedure Resume
        (D      : in out Data_State;
         C      : in out Execution;
         Fuel   : Natural;
         Item   : out Value;
         Result : out Status)
    is
    begin
        Item := Uninitialized_Value;
        Result := Ok;

        if C.Wait /= Waiting then
            Run (D, C, Fuel, Result);
        elsif C.Wait_Region then
            --  The service takes a step that waited on a region up again when
            --  its provider is ready; Busy again, it waits again. One waiting
            --  for \_GL's Mutex goes on only once that is free. The step
            --  begins anew, so nothing is Due; an Acquire waiting for \_GL's
            --  firmware half past its timeout gives up.
            if C.Wait_On = No_Object or else Released (D, C, C.Wait_On) or else Read_Timer >= C.Acquire_By then
                C.Gave_Up := Read_Timer >= C.Acquire_By;
                C.Wait_Region := False;
                C.Wait_On := No_Object;

                --  An Acquire already went through Begin_Wait, which set its
                --  deadline: it completes now, keeping that deadline.
                C.Wait :=
                    (if C.Pending_Top > 0 and then C.Pending (C.Pending_Top).Kind = Operator
                       and then C.Pending (C.Pending_Top).Op = Acquire_Op
                     then Due else Running);
                Run (D, C, Fuel, Result);
            end if;
        elsif Read_Timer >= C.Wake_At or else (C.Wait_On /= No_Object and then Released (D, C, C.Wait_On))
          or else (C.Wait_Notice and then D.Waiting_Notices < Notice_Depth)
        then
            C.Wait := Due;
            Run (D, C, Fuel, Result);
        end if;

        if Idle (C) then
            Item := C.Final;
            C.Final := Uninitialized_Value;
        end if;
    end Resume;

    procedure Take_Notice (D : in out Data_State; Node : out Node_Index; Notified : out Word; Found : out Boolean) is
        Taken : constant Notice := D.Notices (D.Oldest);
    begin
        Found := D.Waiting_Notices > 0;
        Node := No_Node;
        Notified := 0;

        if Found then
            Node := Node_Of (D, (Kind => Reference_Kind, Node => Taken.Node, Generation => Taken.Generation,
                                 others => <>));
            Notified := Taken.Value;
            D.Notices (D.Oldest) := (others => <>);
            D.Oldest := (if D.Oldest = Notice_Depth then Notice_Slot'First else D.Oldest + 1);
            D.Waiting_Notices := D.Waiting_Notices - 1;
        end if;
    end Take_Notice;

    procedure Set_Loop_Timeout (D : in out Data_State; Seconds : Loop_Seconds) is
    begin
        D.Loop_Ticks := Seconds * Ticks_Per_Second;
    end Set_Loop_Timeout;

    function Can_Go_On (D : Data_State; C : Execution; Now : Word) return Boolean is
        (C.Wait /= Waiting
         or else C.Wait_Region
         or else Now >= C.Wake_At
         or else (C.Wait_On /= No_Object and then Released (D, C, C.Wait_On))
         or else (C.Wait_Notice and then D.Waiting_Notices < Notice_Depth));

    procedure Set_Id (C : in out Execution; Id : Execution_Id) is
    begin
        C.Id := Id;
    end Set_Id;

    procedure Set_Locked_Space (D : in out Data_State; Space : Word) is
    begin
        D.Locked_Space := Space;
    end Set_Locked_Space;

    procedure Set_Initialized (D : in out Data_State) is
        Path   : Text.Name_Path;
        Node   : Node_Index;
        Held   : Value;
        Item   : Value;
        At_Pos : Code_Cursor;
        Status : AML.Exceptions.Exception_Kind;
    begin
        D.Initialized := True;

        for I in 1 .. D.Deferrals loop
            pragma Loop_Invariant (Data_Valid (D));

            declare
                Entry_Of : constant Deferred_Element := D.Deferred (I);
            begin
                At_Pos := Entry_Of.Name_At;
                Status := Ok;
                Read_Name (D.Code.Data, Entry_Of.Span, At_Pos, Path, Status);
                Node := No_Node;

                if Status = Ok and then Entry_Of.Scope /= No_Node then
                    Resolve_From (D, Entry_Of.Scope, Path, Node);
                end if;

                Held := (if Node = No_Node then Uninitialized_Value else Names.Value_Of (D.Space, Node));

                if Held.Kind = Alias_Kind then
                    Node := Node_Of (D, Held);
                end if;

                --  Only the element still holding this entry's marker: a name
                --  found becomes a reference to its object, one still
                --  missing a plain uninitialized element.
                if Entry_Of.Owner /= No_Object
                  and then D.Objects.Records (Entry_Of.Owner).Kind = Package_Kind
                  and then Entry_Of.Element < Pool.Element_Count (D.Objects, Entry_Of.Owner)
                  and then Pool.Element_At (D.Objects, Entry_Of.Owner, Entry_Of.Element)
                           = (Kind => Uninitialized, Number => Deferred_Marker + Word (I), others => <>)
                then
                    Item := (if Node = No_Node then Uninitialized_Value else Named (D, Reference_Kind, Node));
                    Pool.Put_Element (D.Objects, Entry_Of.Owner, Entry_Of.Element, Item);
                end if;
            end;
        end loop;

        D.Deferrals := 0;
    end Set_Initialized;

    procedure Enable_Error_Method (D : in out Data_State) is
    begin
        D.Handle_Errors := True;
    end Enable_Error_Method;

    procedure Release (D : in out Data_State; Item : in out Value) is
    begin
        Drop (D, Item);
    end Release;

    function Defining_Table (D : Data_State; Node : Node_Id) return Object_Index is
        Owner : constant Names.Owner_Tag := Names.Owner_Of (D.Space, Node);
    begin
        for I in 1 .. D.Owned_Tables loop
            if D.Table_Owners (I).Owner = Owner and then Owner /= Names.No_Owner then
                return D.Table_Owners (I).Table;
            end if;
        end loop;

        return No_Object;
    end Defining_Table;

    function Table_Signature (D : Data_State; Table : Object_Id) return Word is
        (if D.Objects.Records (Table).Kind = Table_Handle_Kind then D.Objects.Records (Table).A else 0);

    function Table_Header_Byte (D : Data_State; Table : Object_Id; Offset : Natural) return Byte is
        Start : constant Word := D.Objects.Records (Table).B;
    begin
        if D.Objects.Records (Table).Kind /= Table_Handle_Kind or else Offset >= Header_Bytes
          or else Start = 0 or else Start > Word (Code_Bytes - Header_Bytes)
        then
            return 0;
        end if;

        return D.Code.Data (Natural (Start) + Offset);
    end Table_Header_Byte;

    function Region_Space_Of (D : Data_State; Node : Node_Id) return Word is
        Region_Space_Mask : constant Word := 16#FF#;   --  a region record's A: its space in the low byte
        Item : constant Value := Names.Value_Of (D.Space, Node);
    begin
        if Names.Is_Live (D.Space, Node) and then Item.Kind = Region_Kind and then Item.Object /= No_Object then
            return D.Objects.Records (Item.Object).A and Region_Space_Mask;
        end if;

        return No_Space;
    end Region_Space_Of;

    --  One ID: an EISA ID's 32 bits, or a string's text (its NUL, if
    --  stored, not counted).
    function Names_Id (D : Data_State; Item : Value; Number : Word; Text : String) return Boolean
        with Pre => Data_Valid (D) and then Text'Length < Natural'Last
    is
        Eisa_Mask : constant Word := 16#FFFF_FFFF#;
    begin
        case Item.Kind is
            when Integer_Kind =>
                return (Item.Number and Eisa_Mask) = Number;

            when String_Kind =>
                if not Is_Bytes (Item)
                  or else Byte_Length (D, Item) not in Text'Length | Text'Length + 1
                  or else (Byte_Length (D, Item) = Text'Length + 1 and then Byte_Of (D, Item, Text'Length) /= 0)
                then
                    return False;
                end if;

                for I in 0 .. Text'Length - 1 loop
                    if Byte_Of (D, Item, I) /= Character'Pos (Text (Text'First + I)) then
                        return False;
                    end if;
                end loop;

                return True;

            when others =>
                return False;
        end case;
    end Names_Id;

    function Has_Id (D : Data_State; Item : Value; Number : Word; Text : String) return Boolean is
    begin
        if Item.Kind = Package_Kind and then Item.Object /= No_Object then
            for I in 0 .. Pool.Element_Count (D.Objects, Item.Object) - 1 loop
                if Names_Id (D, Pool.Element_At (D.Objects, Item.Object, I), Number, Text) then
                    return True;
                end if;
            end loop;

            return False;
        end if;

        return Names_Id (D, Item, Number, Text);
    end Has_Id;

    function Find (D : Data_State; Path : Segment_List) return Node_Index is
        Node : Node_Index := Names.Root;
    begin
        for Segment of Path loop
            exit when Node = No_Node;
            Node := Names.Child (D.Space, Node, Segment);
        end loop;

        return (if Node = Names.Root then No_Node else Node);
    end Find;

end AML.Core.Machine;
