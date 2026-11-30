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

    use AML.Opcodes;
    use type Interfaces.Unsigned_8;
    use type Interfaces.Unsigned_64;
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

    function Pending_Base (M : Machine) return Pending_Index is
        (if M.Frame_Top = 0 then 0 else M.Frames (M.Frame_Top).Pending_Base);

    function Block_Base (M : Machine) return Block_Index is
        (if M.Frame_Top = 0 then 0 else M.Frames (M.Frame_Top).Block_Base);

    --  The scope names resolve in: the innermost block's, else the frame's.
    function Current_Scope (M : Machine) return Node_Id is
        (if M.Block_Top > Block_Base (M) then M.Blocks (M.Block_Top).Scope
         elsif M.Frame_Top > 0 then M.Frames (M.Frame_Top).Scope
         else Names.Root);

    function Width_Mask (M : Machine) return Word is
        (if M.Width = Bits_32 then 16#FFFF_FFFF# else Word'Last);

    function Width_Bits (M : Machine) return Positive is
        (if M.Width = Bits_32 then 32 else 64);

    function Decode_Width (M : Machine) return AML_Decode.Integer_Width is
        (if M.Width = Bits_32 then AML_Decode.Bits_32 else AML_Decode.Bits_64);

    ---------------------------------------------------------------------------
    --  Values
    ---------------------------------------------------------------------------

    procedure Retain (M : in out Machine; Item : Value) is
    begin
        Pool.Retain (M.Objects, Item);
    end Retain;

    procedure Drop (M : in out Machine; Item : in out Value)
        with Pre => Valid (M), Post => Valid (M) and then Item = Uninitialized_Value
    is
    begin
        if Is_Pooled (Item) then
            Pool.Release (M.Objects, Item);
        else
            Item := Uninitialized_Value;
        end if;
    end Drop;

    function Is_Bytes (Item : Value) return Boolean is
        (Item.Kind in String_Kind | Buffer_Kind and then Item.Object /= No_Object);

    function Byte_Length (M : Machine; Item : Value) return Natural is
        (if Is_Bytes (Item) then Pool.Byte_Length (M.Objects, Item.Object) else 0);

    function Byte_Of (M : Machine; Item : Value; Offset : Natural) return Byte is
        (Pool.Byte_At (M.Objects.Bytes.Data, M.Objects.Records (Item.Object).Bytes, Offset))
        with Pre => Is_Bytes (Item) and then Offset < Byte_Length (M, Item);

    procedure Set_Byte_Of (M : in out Machine; Item : Value; Offset : Natural; Datum : Byte)
        with Pre => Is_Bytes (Item) and then Offset < Byte_Length (M, Item)
    is
    begin
        Pool.Set_Byte (M.Objects.Bytes.Data, M.Objects.Records (Item.Object).Bytes, Offset, Datum);
    end Set_Byte_Of;

    function Element_Count (M : Machine; Item : Value) return Natural is
        (if Item.Kind = Package_Kind and then Item.Object /= No_Object
         then Pool.Element_Count (M.Objects, Item.Object) else 0);

    --  A new String or Buffer of Length bytes.
    procedure New_Bytes
        (M      : in out Machine;
         Kind   : Value_Kind;
         Length : Natural;
         Item   : out Value;
         Result : in out Status)
        with Pre  => Valid (M) and then Kind in String_Kind | Buffer_Kind,
             Post => Valid (M)
                     and then (if Result = Ok then Is_Bytes (Item) and then Item.Kind = Kind
                                   and then Byte_Length (M, Item) = Length)
    is
        Object : Object_Index;
        Done   : Boolean;
    begin
        Item := Uninitialized_Value;

        if Kind = String_Kind then
            Pool.Create_String (M.Objects, Length, Object, Done);
        else
            Pool.Create_Buffer (M.Objects, Length, Object, Done);
        end if;

        if Done then
            Item := (Kind => Kind, Object => Object, others => <>);
        else
            Result := Out_Of_Memory;
        end if;
    end New_Bytes;

    --  An independent copy of a String or Buffer.
    procedure Copy_Bytes (M : in out Machine; Source : Value; Item : out Value; Result : in out Status)
        with Pre  => Valid (M) and then Is_Bytes (Source),
             Post => Valid (M)
    is
        Length : constant Natural := Byte_Length (M, Source);
    begin
        New_Bytes (M, Source.Kind, Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (M, Item) = Length then
            Pool.Copy_Bytes
                (M.Objects.Bytes.Data, M.Objects.Records (Source.Object).Bytes, 0,
                 M.Objects.Records (Item.Object).Bytes, 0, Length);
        end if;
    end Copy_Bytes;

    --  A new Package whose elements share the source's (each retained).
    procedure Copy_Package (M : in out Machine; Source : Value; Item : out Value; Result : in out Status)
        with Pre  => Valid (M) and then Source.Kind = Package_Kind and then Source.Object /= No_Object,
             Post => Valid (M)
    is
        Count  : constant Natural := Element_Count (M, Source);
        Object : Object_Index;
        Done   : Boolean;
        Element : Value;
    begin
        Item := Uninitialized_Value;
        Pool.Create_Package (M.Objects, Count, Object, Done);

        if not Done then
            Result := Out_Of_Memory;
            return;
        end if;

        Item := (Kind => Package_Kind, Object => Object, others => <>);

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Valid (M) and then Object /= No_Object);
            exit when I >= Element_Count (M, Source) or else I >= Pool.Element_Count (M.Objects, Object);
            Element := Pool.Element_At (M.Objects, Source.Object, I);
            Retain (M, Element);
            Pool.Put_Element (M.Objects, Object, I, Element);
        end loop;
    end Copy_Package;

    --  The Value to keep when storing Source into a Local, Arg or name: a
    --  shared String, Buffer or Package is copied, so later writes through
    --  either holder stay apart; a sole holder's object is simply moved.
    procedure Own (M : in out Machine; Source : in out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Copy : Value;
    begin
        if not Is_Pooled (Source) or else M.Objects.Refs (Source.Object) <= 1 then
            return;
        end if;

        if Is_Bytes (Source) then
            Copy_Bytes (M, Source, Copy, Result);
        elsif Source.Kind = Package_Kind then
            Copy_Package (M, Source, Copy, Result);
        else
            return;
        end if;

        Drop (M, Source);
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

    --  Implicit conversion to Integer (ACPI 6.5, 19.3.5.7): a String is read
    --  as hexadecimal up to its first non-hex character, a Buffer as its
    --  first bytes, little-endian.
    procedure To_Integer (M : Machine; Item : Value; Number : out Word; Result : in out Status) is
        Digits_Read : Natural := 0;
        Digit       : Integer;
        Count       : Natural;
    begin
        Number := 0;

        case Item.Kind is
            when Integer_Kind =>
                Number := Item.Number;

            when String_Kind =>
                for I in 0 .. Byte_Length (M, Item) - 1 loop
                    exit when not Is_Bytes (Item) or else I >= Byte_Length (M, Item);
                    Digit := Hex_Digit (Byte_Of (M, Item, I));
                    exit when Digit < 0 or else Digits_Read = Width_Bits (M) / 4;
                    Number := Interfaces.Shift_Left (Number, 4) or Word (Digit);
                    Digits_Read := Digits_Read + 1;
                end loop;

            when Buffer_Kind =>
                Count := Natural'Min (Byte_Length (M, Item), Width_Bits (M) / Bits_Per_Byte);

                for I in reverse 0 .. Count - 1 loop
                    exit when not Is_Bytes (Item) or else I >= Byte_Length (M, Item);
                    Number := Interfaces.Shift_Left (Number, Bits_Per_Byte) or Word (Byte_Of (M, Item, I));
                end loop;

            when others =>
                Result := Wrong_Operand;
        end case;

        Number := Number and Width_Mask (M);
    end To_Integer;

    --  An integer as AML's implicit String: uppercase hexadecimal, 8 or 16
    --  digits by integer width.
    procedure Integer_String (M : in out Machine; Number : Word; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Count  : constant Positive := Width_Bits (M) / 4;
        Nibble : Word;
    begin
        New_Bytes (M, String_Kind, Count, Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) or else Byte_Length (M, Item) /= Count then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Valid (M) and then Is_Bytes (Item) and then Byte_Length (M, Item) = Count);
            Nibble := Interfaces.Shift_Right (Number, 4 * (Count - 1 - I)) and 16#F#;
            Set_Byte_Of
                (M, Item, I,
                 (if Nibble < 10 then Character'Pos ('0') + Byte (Nibble)
                  else Character'Pos ('A') + Byte (Nibble - 10)));
        end loop;
    end Integer_String;

    --  An integer as AML's implicit Buffer: 4 or 8 bytes, little-endian.
    procedure Integer_Buffer (M : in out Machine; Number : Word; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Count : constant Positive := Width_Bits (M) / Bits_Per_Byte;
    begin
        New_Bytes (M, Buffer_Kind, Count, Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) or else Byte_Length (M, Item) /= Count then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Valid (M) and then Is_Bytes (Item) and then Byte_Length (M, Item) = Count);
            Set_Byte_Of (M, Item, I, Byte (Interfaces.Shift_Right (Number, Bits_Per_Byte * I) and 16#FF#));
        end loop;
    end Integer_Buffer;

    --  Converts Item in place to Kind (Integer, String or Buffer), taking
    --  over Item's reference.
    procedure Convert (M : in out Machine; Item : in out Value; Kind : Value_Kind; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Number : Word;
        Output : Value := Uninitialized_Value;
        Length : Natural;
    begin
        if Item.Kind = Kind then
            return;
        end if;

        case Kind is
            when Integer_Kind =>
                To_Integer (M, Item, Number, Result);
                Output := Integer_Value (Number);

            when String_Kind =>
                if Item.Kind = Integer_Kind then
                    Integer_String (M, Item.Number, Output, Result);
                elsif Is_Bytes (Item) then
                    --  Buffer to String: the bytes up to the first zero.
                    Length := 0;

                    for I in 0 .. Byte_Length (M, Item) - 1 loop
                        exit when I >= Byte_Length (M, Item) or else Byte_Of (M, Item, I) = 0;
                        Length := I + 1;
                    end loop;

                    New_Bytes (M, String_Kind, Length, Output, Result);

                    if Result = Ok and then Is_Bytes (Output) and then Byte_Length (M, Output) = Length
                      and then Length <= Byte_Length (M, Item)
                    then
                        Pool.Copy_Bytes
                            (M.Objects.Bytes.Data, M.Objects.Records (Item.Object).Bytes, 0,
                             M.Objects.Records (Output.Object).Bytes, 0, Length);
                    end if;
                else
                    Result := Wrong_Operand;
                end if;

            when Buffer_Kind =>
                if Item.Kind = Integer_Kind then
                    Integer_Buffer (M, Item.Number, Output, Result);
                elsif Is_Bytes (Item) then
                    --  String to Buffer: the characters, then a zero.
                    Length := Byte_Length (M, Item);
                    New_Bytes (M, Buffer_Kind, Length + 1, Output, Result);

                    if Result = Ok and then Is_Bytes (Output) and then Byte_Length (M, Output) = Length + 1 then
                        Pool.Copy_Bytes
                            (M.Objects.Bytes.Data, M.Objects.Records (Item.Object).Bytes, 0,
                             M.Objects.Records (Output.Object).Bytes, 0, Length);
                    end if;
                else
                    Result := Wrong_Operand;
                end if;

            when others =>
                Result := Wrong_Operand;
        end case;

        Drop (M, Item);
        Item := Output;
    end Convert;

    ---------------------------------------------------------------------------
    --  Names
    ---------------------------------------------------------------------------

    --  Resolves a NameString read at Path to an existing node.
    procedure Resolve (M : Machine; Path : Text.Name_Path; Node : out Node_Index) is
        Start : Node_Index := (if Path.Absolute then Names.Root else Current_Scope (M));
    begin
        Node := No_Node;

        for Up in 1 .. Path.Ups loop
            if Start = No_Node or else Names.Parent_Of (M.Space, Start) = No_Node then
                return;
            end if;

            Start := Names.Parent_Of (M.Space, Start);
        end loop;

        if Start = No_Node then
            return;
        end if;

        if Path.Count = 0 then
            Node := Start;
        elsif Path.Count = 1 and then not Path.Absolute and then Path.Ups = 0 then
            Node := Names.Search (M.Space, Start, Text.Segment (M.Code.Data, Path, 1));
        else
            Node := Start;

            for I in 1 .. Path.Count loop
                Node := Names.Child (M.Space, Node, Text.Segment (M.Code.Data, Path, I));
                exit when Node = No_Node;
            end loop;
        end if;
    end Resolve;

    --  Resolves all but the last segment of a declaration's name: the new
    --  node's parent and its own segment.
    procedure Resolve_Parent
        (M       : Machine;
         Path    : Text.Name_Path;
         Parent  : out Node_Index;
         Segment : out Name_Segment)
    is
        Start : Node_Index := (if Path.Absolute then Names.Root else Current_Scope (M));
    begin
        Parent := No_Node;
        Segment := 0;

        if Path.Count = 0 then
            return;
        end if;

        for Up in 1 .. Path.Ups loop
            if Start = No_Node or else Names.Parent_Of (M.Space, Start) = No_Node then
                return;
            end if;

            Start := Names.Parent_Of (M.Space, Start);
        end loop;

        for I in 1 .. Path.Count - 1 loop
            exit when Start = No_Node;
            Start := Names.Child (M.Space, Start, Text.Segment (M.Code.Data, Path, I));
        end loop;

        Parent := Start;
        Segment := Text.Segment (M.Code.Data, Path, Path.Count);
    end Resolve_Parent;

    --  The frame (or table) that owns declarations made now.
    procedure Declare_Node
        (M      : in out Machine;
         Path   : Text.Name_Path;
         Item   : in out Value;
         Node   : out Node_Index;
         Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Parent  : Node_Index;
        Segment : Name_Segment;
        Status  : Names.Add_Status;
        Owner   : constant Names.Owner_Tag :=
            (if M.Frame_Top > 0 then M.Frames (M.Frame_Top).Owner else Names.No_Owner);
        Head    : Node_Index := (if M.Frame_Top > 0 then M.Frames (M.Frame_Top).Owned else No_Node);
    begin
        Node := No_Node;
        Resolve_Parent (M, Path, Parent, Segment);

        if Parent = No_Node then
            Result := Undefined_Name;
            Drop (M, Item);
            return;
        end if;

        Names.Add (M.Space, Parent, Segment, Item, Owner, Head, Node, Status);

        case Status is
            when Names.Added =>
                Item := Uninitialized_Value;

                if M.Frame_Top > 0 then
                    M.Frames (M.Frame_Top).Owned := Head;
                end if;

            when Names.Exists =>
                Result := Duplicate_Name;
                Drop (M, Item);

            when Names.Full =>
                Result := Out_Of_Memory;
                Drop (M, Item);
        end case;
    end Declare_Node;

    ---------------------------------------------------------------------------
    --  Buffer fields: Target = the buffer, A = first bit, B = bit count.
    ---------------------------------------------------------------------------

    function Field_Fits (M : Machine; Field : Object_Id) return Boolean is
        (M.Objects.Records (Field).Target /= No_Object
         and then M.Objects.Records (Field).A <= Word (Natural'Last)
         and then M.Objects.Records (Field).B <= Word (Natural'Last)
         and then M.Objects.Records (Field).A + M.Objects.Records (Field).B
                  <= Word (Pool.Byte_Length (M.Objects, M.Objects.Records (Field).Target)) * Bits_Per_Byte);

    function Field_Bit (M : Machine; Buffer : Object_Id; Bit : Natural) return Boolean is
        (Bit / Bits_Per_Byte < Pool.Byte_Length (M.Objects, Buffer)
         and then (Pool.Byte_At (M.Objects.Bytes.Data, M.Objects.Records (Buffer).Bytes, Bit / Bits_Per_Byte)
                   and Interfaces.Shift_Left (1, Bit mod Bits_Per_Byte)) /= 0);

    procedure Set_Field_Bit (M : in out Machine; Buffer : Object_Id; Bit : Natural; On : Boolean) is
        Offset : constant Natural := Bit / Bits_Per_Byte;
        Mask   : constant Byte := Interfaces.Shift_Left (1, Bit mod Bits_Per_Byte);
        Datum  : Byte;
    begin
        if Offset >= Pool.Byte_Length (M.Objects, Buffer) then
            return;
        end if;

        Datum := Pool.Byte_At (M.Objects.Bytes.Data, M.Objects.Records (Buffer).Bytes, Offset);
        Datum := (if On then Datum or Mask else Datum and not Mask);
        Pool.Set_Byte (M.Objects.Bytes.Data, M.Objects.Records (Buffer).Bytes, Offset, Datum);
    end Set_Field_Bit;

    --  A field's value: an Integer if it fits the integer width, else a
    --  Buffer of its bytes.
    procedure Read_Field (M : in out Machine; Field : Object_Id; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Buffer : Object_Index;
        First  : Natural;
        Count  : Natural;
        Number : Word := 0;
    begin
        Item := Uninitialized_Value;

        if not Field_Fits (M, Field) then
            Result := Index_Out_Of_Range;
            return;
        end if;

        Buffer := M.Objects.Records (Field).Target;
        First := Natural (M.Objects.Records (Field).A);
        Count := Natural (M.Objects.Records (Field).B);

        if Count <= Width_Bits (M) then
            for I in reverse 0 .. Count - 1 loop
                Number := Interfaces.Shift_Left (Number, 1)
                    or (if Buffer /= No_Object and then I <= Natural'Last - First
                          and then Field_Bit (M, Buffer, First + I) then 1 else 0);
            end loop;

            Item := Integer_Value (Number);
            return;
        end if;

        New_Bytes (M, Buffer_Kind, (Count + Bits_Per_Byte - 1) / Bits_Per_Byte, Item, Result);

        if Result /= Ok or else not Is_Bytes (Item) or else Buffer = No_Object then
            return;
        end if;

        for I in 0 .. Count - 1 loop
            pragma Loop_Invariant (Valid (M) and then Is_Bytes (Item));
            exit when I > Natural'Last - First;

            if Field_Bit (M, Buffer, First + I) then
                Set_Field_Bit (M, Item.Object, I, True);
            end if;
        end loop;
    end Read_Field;

    --  Writes Item (converted to an Integer, or taken as bytes) into a
    --  field, zero-extending or truncating to the field's width.
    procedure Write_Field (M : in out Machine; Field : Object_Id; Item : Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Buffer : Object_Index;
        First  : Natural;
        Count  : Natural;
        Number : Word;
    begin
        if not Field_Fits (M, Field) then
            Result := Index_Out_Of_Range;
            return;
        end if;

        Buffer := M.Objects.Records (Field).Target;
        First := Natural (M.Objects.Records (Field).A);
        Count := Natural (M.Objects.Records (Field).B);

        if Buffer = No_Object then
            return;
        end if;

        if Is_Bytes (Item) and then Item.Kind = Buffer_Kind then
            for I in 0 .. Count - 1 loop
                exit when I > Natural'Last - First;
                Set_Field_Bit
                    (M, Buffer, First + I,
                     I / Bits_Per_Byte < Byte_Length (M, Item) and then Field_Bit (M, Item.Object, I));
            end loop;
        else
            To_Integer (M, Item, Number, Result);

            for I in 0 .. Count - 1 loop
                exit when I > Natural'Last - First;
                Set_Field_Bit
                    (M, Buffer, First + I, I < 64 and then (Interfaces.Shift_Right (Number, I) and 1) = 1);
            end loop;
        end if;
    end Write_Field;

    ---------------------------------------------------------------------------
    --  Reading named objects
    ---------------------------------------------------------------------------

    --  The value a name evaluates to, owned by the caller.
    procedure Read_Node (M : in out Machine; Node : Node_Id; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Current : Node_Id := Node;
        Held    : Value;
    begin
        Item := Uninitialized_Value;

        for Hop in 1 .. Alias_Hops loop
            Held := Names.Value_Of (M.Space, Current);
            exit when Held.Kind /= Alias_Kind or else Held.Node = No_Node;
            Current := Held.Node;
        end loop;

        case Held.Kind is
            when Buffer_Field_Kind =>
                if Held.Object = No_Object then
                    Result := Wrong_Operand;
                else
                    Read_Field (M, Held.Object, Item, Result);
                end if;

            when Uninitialized =>
                Result := Uninitialized_Use;

            when others =>
                Item := Held;
                Retain (M, Item);
        end case;
    end Read_Node;

    ---------------------------------------------------------------------------
    --  Storing
    ---------------------------------------------------------------------------

    --  Store into a named object (ACPI 6.5, 19.3.5.8): Integers, Strings
    --  and Buffers keep their type, converting the source; a Buffer is
    --  overwritten in place, so fields over it stay valid; a buffer field
    --  is written through; anything else is replaced.
    procedure Store_To_Node (M : in out Machine; Node : Node_Id; Source : in out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M) and then Source = Uninitialized_Value
    is
        Held   : constant Value := Names.Value_Of (M.Space, Node);
        Old    : Value;
        Length : Natural;
    begin
        case Held.Kind is
            when Integer_Kind | String_Kind =>
                Convert (M, Source, Held.Kind, Result);
                Own (M, Source, Result);

            when Buffer_Kind =>
                if Is_Bytes (Held) then
                    if Source.Kind = Integer_Kind then
                        Convert (M, Source, Buffer_Kind, Result);
                    end if;

                    if Result = Ok and then Is_Bytes (Source) then
                        Length := Natural'Min (Byte_Length (M, Source), Byte_Length (M, Held));

                        for I in 0 .. Byte_Length (M, Held) - 1 loop
                            exit when I >= Byte_Length (M, Held);
                            Set_Byte_Of
                                (M, Held, I,
                                 (if I < Length and then I < Byte_Length (M, Source)
                                  then Byte_Of (M, Source, I) else 0));
                        end loop;
                    elsif Result = Ok then
                        Result := Wrong_Operand;
                    end if;

                    Drop (M, Source);
                    return;
                end if;

            when Buffer_Field_Kind =>
                if Held.Object /= No_Object then
                    Write_Field (M, Held.Object, Source, Result);
                end if;

                Drop (M, Source);
                return;

            when others =>
                Own (M, Source, Result);
        end case;

        if Result /= Ok then
            Drop (M, Source);
            return;
        end if;

        Names.Replace (M.Space, Node, Source, Old);
        Source := Uninitialized_Value;
        Drop (M, Old);
    end Store_To_Node;

    --  Stores Source (whose reference this takes) into a Target operand.
    procedure Store_To (M : in out Machine; Target : Value; Source : in out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M) and then Source = Uninitialized_Value
    is
        Old    : Value;
        Ref    : Object_Index;
        Index  : Natural;
        Number : Word;
    begin
        case Target.Kind is
            when No_Target | Debug_Kind =>
                Drop (M, Source);

            when Local_Slot =>
                if M.Frame_Top = 0 or else Target.Number > Word (Local_Number'Last) then
                    Result := Wrong_Operand;
                    Drop (M, Source);
                    return;
                end if;

                Own (M, Source, Result);
                Old := M.Frames (M.Frame_Top).Locals (Local_Number (Target.Number));
                M.Frames (M.Frame_Top).Locals (Local_Number (Target.Number)) := Source;
                Source := Uninitialized_Value;
                Drop (M, Old);

            when Arg_Slot =>
                if M.Frame_Top = 0 or else Target.Number > Word (Arg_Number'Last) then
                    Result := Wrong_Operand;
                    Drop (M, Source);
                    return;
                end if;

                Own (M, Source, Result);
                Old := M.Frames (M.Frame_Top).Args (Arg_Number (Target.Number));
                M.Frames (M.Frame_Top).Args (Arg_Number (Target.Number)) := Source;
                Source := Uninitialized_Value;
                Drop (M, Old);

            when Name_Target =>
                if Target.Node = No_Node then
                    Result := Undefined_Name;
                    Drop (M, Source);
                else
                    Store_To_Node (M, Target.Node, Source, Result);
                end if;

            when Reference_Kind =>
                Ref := Target.Object;

                if Ref = No_Object then
                    --  A plain reference to a named object.
                    if Target.Node = No_Node then
                        Result := Wrong_Operand;
                        Drop (M, Source);
                    else
                        Store_To_Node (M, Target.Node, Source, Result);
                    end if;

                    return;
                end if;

                Index := (if M.Objects.Records (Ref).A <= Word (Natural'Last)
                          then Natural (M.Objects.Records (Ref).A) else Natural'Last);

                case M.Objects.Records (Ref).Class is
                    when Pool.Element_Reference =>
                        if M.Objects.Records (Ref).Target /= No_Object
                          and then Index < Pool.Element_Count (M.Objects, M.Objects.Records (Ref).Target)
                        then
                            Own (M, Source, Result);
                            Pool.Put_Element (M.Objects, M.Objects.Records (Ref).Target, Index, Source);
                        else
                            Result := Index_Out_Of_Range;
                        end if;

                    when Pool.Byte_Reference =>
                        To_Integer (M, Source, Number, Result);

                        if M.Objects.Records (Ref).Target /= No_Object
                          and then Index < Pool.Byte_Length (M.Objects, M.Objects.Records (Ref).Target)
                        then
                            Pool.Set_Byte
                                (M.Objects.Bytes.Data,
                                 M.Objects.Records (M.Objects.Records (Ref).Target).Bytes, Index,
                                 Byte (Number and 16#FF#));
                        else
                            Result := Index_Out_Of_Range;
                        end if;

                    when Pool.Named_Reference =>
                        if M.Objects.Records (Ref).N1 = No_Node then
                            Result := Wrong_Operand;
                        else
                            Store_To_Node (M, M.Objects.Records (Ref).N1, Source, Result);
                        end if;

                    when Pool.Value_Reference =>
                        Result := Unsupported;
                end case;

                Drop (M, Source);

            when others =>
                Result := Wrong_Operand;
                Drop (M, Source);
        end case;
    end Store_To;

    --  The current value a SuperName operand names, owned by the caller.
    procedure Read_Target (M : in out Machine; Target : Value; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
    begin
        Item := Uninitialized_Value;

        case Target.Kind is
            when Local_Slot | Arg_Slot =>
                if M.Frame_Top = 0 then
                    Result := Wrong_Operand;
                    return;
                end if;

                if Target.Kind = Local_Slot and then Target.Number <= Word (Local_Number'Last) then
                    Item := M.Frames (M.Frame_Top).Locals (Local_Number (Target.Number));
                elsif Target.Kind = Arg_Slot and then Target.Number <= Word (Arg_Number'Last) then
                    Item := M.Frames (M.Frame_Top).Args (Arg_Number (Target.Number));
                end if;

                if Item.Kind = Uninitialized then
                    Result := Uninitialized_Use;
                else
                    Retain (M, Item);
                end if;

            when Name_Target =>
                if Target.Node = No_Node then
                    Result := Undefined_Name;
                else
                    Read_Node (M, Target.Node, Item, Result);
                end if;

            when others =>
                Item := Target;
                Retain (M, Item);
        end case;
    end Read_Target;

    ---------------------------------------------------------------------------
    --  Results
    ---------------------------------------------------------------------------

    --  Hands a finished value to whatever is waiting for it: the top pending
    --  operator of this frame, else (at the outermost level) the
    --  evaluation's result; a statement's own value is dropped.
    procedure Push_Result (M : in out Machine; Item : in out Value)
        with Pre  => Valid (M)
                     and then (M.Pending_Top <= Pending_Base (M)
                               or else M.Pending (M.Pending_Top).Kind = Package_Build
                               or else M.Pending (M.Pending_Top).Collected < M.Pending (M.Pending_Top).Needed),
             Post => Valid (M) and then Item = Uninitialized_Value
    is
        Top : Pending_Index;
        Old : Value;
    begin
        if M.Pending_Top <= Pending_Base (M) then
            if M.Frame_Top = 0 then
                Old := M.Final;
                M.Final := Uninitialized_Value;
                Drop (M, Old);
                M.Final := Item;
                Item := Uninitialized_Value;
            else
                Drop (M, Item);
            end if;

            return;
        end if;

        Top := M.Pending_Top;

        if M.Pending (Top).Kind = Package_Build then
            if M.Pending (Top).Built /= No_Object
              and then M.Pending (Top).Filled < Pool.Element_Count (M.Objects, M.Pending (Top).Built)
            then
                Pool.Put_Element (M.Objects, M.Pending (Top).Built, M.Pending (Top).Filled, Item);
            else
                Drop (M, Item);
            end if;

            if M.Pending (Top).Filled < Natural'Last then
                M.Pending (Top).Filled := M.Pending (Top).Filled + 1;
            end if;
        else
            M.Pending (Top).Operands (M.Pending (Top).Collected + 1) := Item;
            M.Pending (Top).Collected := M.Pending (Top).Collected + 1;
            Item := Uninitialized_Value;
        end if;
    end Push_Result;

    --  Starts a pending operator above the current top.
    procedure Push_Pending (M : in out Machine; Item : Pending_Operator; Result : in out Status)
        with Pre  => Valid (M)
                     and then (M.Pending_Top <= Pending_Base (M)
                               or else M.Pending (M.Pending_Top).Kind = Package_Build
                               or else M.Pending (M.Pending_Top).Collected < M.Pending (M.Pending_Top).Needed),
             Post => Valid (M)
    is
    begin
        if M.Pending_Top = Pending_Depth then
            Result := Stack_Exhausted;
            return;
        end if;

        M.Pending_Top := M.Pending_Top + 1;
        M.Pending (M.Pending_Top) := Item;
    end Push_Pending;

    --  Drops a pending operator's operands and removes it.
    procedure Pop_Pending (M : in out Machine)
        with Pre  => Valid (M) and then M.Pending_Top > 0,
             Post => Valid (M) and then M.Pending_Top = M.Pending_Top'Old - 1
    is
        Top : constant Pending_Index := M.Pending_Top;
        Item : Value;
    begin
        for I in Operand_Slot loop
            Item := M.Pending (Top).Operands (I);
            M.Pending (Top).Operands (I) := Uninitialized_Value;
            Drop (M, Item);
        end loop;

        Item := (Kind => Package_Kind, Object => M.Pending (Top).Built, others => <>);
        Drop (M, Item);
        M.Pending (Top) := (others => <>);
        M.Pending_Top := Top - 1;
    end Pop_Pending;

    --  Takes operand I of the top pending operator out of it.
    procedure Take (M : in out Machine; I : Operand_Slot; Item : out Value)
        with Pre => M.Pending_Top > 0
    is
    begin
        Item := M.Pending (M.Pending_Top).Operands (I);
        M.Pending (M.Pending_Top).Operands (I) := Uninitialized_Value;
    end Take;

    ---------------------------------------------------------------------------
    --  Blocks and frames
    ---------------------------------------------------------------------------

    procedure Push_Block (M : in out Machine; Item : Block; Result : in out Status) is
    begin
        if M.Block_Top = Block_Depth then
            Result := Stack_Exhausted;
            return;
        end if;

        M.Block_Top := M.Block_Top + 1;
        M.Blocks (M.Block_Top) := Item;
    end Push_Block;

    --  Ends the top frame: drops its Args and Locals, removes the objects a
    --  method created, and resumes the caller.
    procedure Pop_Frame (M : in out Machine)
        with Pre  => Valid (M) and then M.Frame_Top > 0,
             Post => Valid (M)
    is
        Top     : constant Frame_Index := M.Frame_Top;
        Item    : Value;
        Head    : Node_Index := M.Frames (Top).Owned;
        Removed : Boolean;
    begin
        for I in Arg_Number loop
            Item := M.Frames (Top).Args (I);
            M.Frames (Top).Args (I) := Uninitialized_Value;
            Drop (M, Item);
        end loop;

        for I in Local_Number loop
            Item := M.Frames (Top).Locals (I);
            M.Frames (Top).Locals (I) := Uninitialized_Value;
            Drop (M, Item);
        end loop;

        if M.Frames (Top).Temporary then
            for Step in 1 .. Node_Count loop
                Names.Remove_Newest (M.Space, Head, Item, Removed);
                exit when not Removed;
                Drop (M, Item);
            end loop;
        end if;

        --  Blocks and pending operators left by an abrupt exit.
        while M.Pending_Top > M.Frames (Top).Pending_Base loop
            pragma Loop_Invariant (Valid (M) and then M.Frame_Top = Top);
            Pop_Pending (M);
        end loop;

        M.Block_Top := Natural'Min (M.Block_Top, M.Frames (Top).Block_Base);
        M.Position := M.Frames (Top).Return_At;
        M.Span := M.Frames (Top).Return_Span;
        M.Frames (Top) := (others => <>);
        M.Frame_Top := Top - 1;
    end Pop_Frame;

    --  Starts running Method with the top pending invocation's operands as
    --  its Args. The invocation then waits for one operand: the return value.
    procedure Call (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M) and then M.Pending_Top > 0,
             Post => Valid (M)
    is
        Top      : constant Pending_Index := M.Pending_Top;
        Method   : constant Node_Index := M.Pending (Top).Method;
        Held     : Value;
        Callee   : Frame;
        Body_Of  : Code_Span;
    begin
        if Method = No_Node or else M.Frame_Top = Call_Depth then
            Result := (if Method = No_Node then Undefined_Name else Stack_Exhausted);
            return;
        end if;

        Held := Names.Value_Of (M.Space, Method);

        if Held.Kind /= Method_Kind or else Held.Object = No_Object
          or else M.Objects.Records (Held.Object).B > Word (Code_Bytes + 1)
          or else M.Objects.Records (Held.Object).C > Word (Code_Bytes)
          or else M.Objects.Records (Held.Object).B = 0
          or else M.Objects.Records (Held.Object).C + 1 < M.Objects.Records (Held.Object).B
        then
            Result := Wrong_Operand;
            return;
        end if;

        Body_Of := (First => Code_Cursor (M.Objects.Records (Held.Object).B),
                    Last  => Code_Index (M.Objects.Records (Held.Object).C));

        Callee :=
            (Method       => Method,
             Scope        => Method,
             Return_At    => M.Position,
             Return_Span  => M.Span,
             Owner        => M.Next_Owner,
             Block_Base   => M.Block_Top,
             Pending_Base => Top,
             others       => <>);

        for I in 1 .. M.Pending (Top).Needed loop
            exit when I > Max_Args;
            Take (M, I, Callee.Args (I - 1));
        end loop;

        if M.Next_Owner < Names.Owner_Tag'Last then
            M.Next_Owner := M.Next_Owner + 1;
        end if;

        M.Pending (Top).Called := True;
        M.Pending (Top).Collected := 0;
        M.Pending (Top).Needed := 1;

        M.Frame_Top := M.Frame_Top + 1;
        M.Frames (M.Frame_Top) := Callee;
        M.Span := Body_Of;
        M.Position := Body_Of.First;
        Push_Block (M, (Kind => Body_Block, Extent => Body_Of, Scope => Method, others => <>), Result);
    end Call;

    --  Returns from the top frame with Item.
    procedure Return_From (M : in out Machine; Item : in out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
    begin
        if M.Frame_Top = 0 then
            Drop (M, Item);
            return;
        end if;

        Pop_Frame (M);

        if M.Pending_Top > Pending_Base (M)
          and then M.Pending (M.Pending_Top).Kind = Invocation
          and then M.Pending (M.Pending_Top).Called
          and then M.Pending (M.Pending_Top).Collected < M.Pending (M.Pending_Top).Needed
        then
            if Item.Kind = Uninitialized then
                --  A method that returns nothing yields Integer 0.
                Item := Integer_Value (0);
            end if;

            Push_Result (M, Item);
        else
            --  Module-level code finishing.
            Drop (M, Item);
            pragma Unreferenced (Result);
        end if;
    end Return_From;

    --  Leaves the innermost While, for Break (resume after it) or Continue
    --  (re-test its predicate).
    procedure Leave_Loop (M : in out Machine; Again : Boolean; Result : in out Status) is
    begin
        for Step in 1 .. Block_Depth loop
            if M.Block_Top <= Block_Base (M) then
                Result := Break_Outside_Loop;
                return;
            end if;

            if M.Blocks (M.Block_Top).Kind = While_Block then
                M.Position :=
                    (if Again then M.Blocks (M.Block_Top).Loop_Start
                     else Code_Cursor'Min (Code_Cursor'Last, M.Blocks (M.Block_Top).Extent.Last + 1));
                M.Block_Top := M.Block_Top - 1;
                return;
            end if;

            M.Block_Top := M.Block_Top - 1;
        end loop;
    end Leave_Loop;

    ---------------------------------------------------------------------------
    --  Reading code
    ---------------------------------------------------------------------------

    function Next_Byte_Is (M : Machine; Datum : Byte) return Boolean is
        (Text.In_Span (M.Position, M.Span) and then M.Code.Data (M.Position) = Datum);

    --  Position holds the two-byte Debug opcode.
    function Next_Is_Debug (M : Machine) return Boolean is
        (Text.In_Span (M.Position, M.Span)
         and then M.Position < M.Span.Last
         and then M.Code.Data (M.Position + 1) = Byte (Debug_Op - Extended));

    procedure Read_Name (M : in out Machine; Path : out Text.Name_Path; Result : in out Status) is
        Next   : Text.Cursor;
        Status : Text.Read_Status;
    begin
        Text.Read_Name (M.Code.Data, M.Position, M.Span, Path, Next, Status);

        if Status /= Text.Read then
            Result := Malformed_AML;
        else
            M.Position := Next;
        end if;
    end Read_Name;

    procedure Read_Package (M : in out Machine; Extent : out Code_Span; Result : in out Status) is
        Status : Text.Read_Status;
    begin
        Text.Read_Package_Length (M.Code.Data, M.Position, M.Span, Extent, Status);

        if Status /= Text.Read then
            Result := Malformed_AML;
        else
            M.Position := Extent.First;
        end if;
    end Read_Package;

    procedure Read_Data (M : in out Machine; Size : Text.Data_Size; Number : out Word; Result : in out Status) is
        Next   : Text.Cursor;
        Status : Text.Read_Status;
    begin
        Text.Read_Data (M.Code.Data, M.Position, M.Span, Size, Number, Next, Status);

        if Status /= Text.Read then
            Result := Malformed_AML;
        else
            M.Position := Next;
        end if;
    end Read_Data;

    --  A String literal at Position, as a new String object.
    procedure Read_String_Literal (M : in out Machine; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Text_Span : Code_Span;
        Next      : Text.Cursor;
        Status    : Text.Read_Status;
        Length    : Natural;
    begin
        Item := Uninitialized_Value;
        Text.Read_String (M.Code.Data, M.Position, M.Span, Text_Span, Next, Status);

        if Status /= Text.Read then
            Result := Malformed_AML;
            return;
        end if;

        M.Position := Next;
        Length := Text_Span.Last - Text_Span.First + 1;
        New_Bytes (M, String_Kind, Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (M, Item) = Length then
            for I in 0 .. Length - 1 loop
                pragma Loop_Invariant (Valid (M) and then Is_Bytes (Item) and then Byte_Length (M, Item) = Length);
                Set_Byte_Of (M, Item, I, M.Code.Data (Text_Span.First + I));
            end loop;
        end if;
    end Read_String_Literal;

    ---------------------------------------------------------------------------
    --  Starting terms
    ---------------------------------------------------------------------------

    --  Reads a TermArg at Position: pushes its value, or starts its
    --  operator or method call.
    procedure Begin_Term (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M)
                     and then (M.Pending_Top <= Pending_Base (M)
                               or else M.Pending (M.Pending_Top).Kind = Package_Build
                               or else M.Pending (M.Pending_Top).Collected < M.Pending (M.Pending_Top).Needed),
             Post => Valid (M)
    is
        Op     : Opcode;
        Next   : Text.Cursor;
        Status : Text.Read_Status;
        Item   : Value := Uninitialized_Value;
        Number : Word;
        Path   : Text.Name_Path;
        Node   : Node_Index;
        Held   : Value;
        Extent : Code_Span;
        Count  : Word;
        Object : Object_Index;
        Done   : Boolean;
    begin
        if Text.In_Span (M.Position, M.Span) and then Text.Starts_Name (M.Code.Data (M.Position))
          and then M.Code.Data (M.Position) /= 0
        then
            Read_Name (M, Path, Result);

            if Result /= Ok then
                return;
            end if;

            Resolve (M, Path, Node);

            if Node = No_Node then
                Result := Undefined_Name;
                return;
            end if;

            Held := Names.Value_Of (M.Space, Node);

            if Held.Kind = Method_Kind and then Held.Object /= No_Object then
                Push_Pending
                    (M,
                     (Kind   => Invocation,
                      Needed => Operand_Count (M.Objects.Records (Held.Object).A and Method_Arg_Mask),
                      Method => Node,
                      others => <>),
                     Result);
            else
                Read_Node (M, Node, Item, Result);

                if Result = Ok then
                    Push_Result (M, Item);
                end if;
            end if;

            return;
        end if;

        Text.Read_Opcode (M.Code.Data, M.Position, M.Span, Op, Next, Status);

        if Status /= Text.Read then
            Result := Malformed_AML;
            return;
        end if;

        M.Position := Next;

        case Op is
            when Zero_Op =>
                Item := Integer_Value (0);

            when One_Op =>
                Item := Integer_Value (1);

            when Ones_Op =>
                Item := Integer_Value (Width_Mask (M));

            when Byte_Prefix | Word_Prefix | DWord_Prefix | QWord_Prefix =>
                Read_Data
                    (M, (case Op is
                            when Byte_Prefix => 1,
                            when Word_Prefix => 2,
                            when DWord_Prefix => 4,
                            when others => 8),
                     Number, Result);
                Item := Integer_Value (Number and Width_Mask (M));

            when String_Prefix =>
                Read_String_Literal (M, Item, Result);

            when Local0_Op .. Local7_Op =>
                if M.Frame_Top = 0 then
                    Result := Wrong_Operand;
                    return;
                end if;

                Item := M.Frames (M.Frame_Top).Locals (Op - Local0_Op);

                if Item.Kind = Uninitialized then
                    Result := Uninitialized_Use;
                    return;
                end if;

                Retain (M, Item);

            when Arg0_Op .. Arg6_Op =>
                if M.Frame_Top = 0 then
                    Result := Wrong_Operand;
                    return;
                end if;

                Item := M.Frames (M.Frame_Top).Args (Op - Arg0_Op);

                if Item.Kind = Uninitialized then
                    Result := Uninitialized_Use;
                    return;
                end if;

                Retain (M, Item);

            when Revision_Op =>
                Item := Integer_Value (Interpreter_Revision);

            when Timer_Op =>
                Item := Integer_Value (Read_Timer);

            when Debug_Op =>
                Item := Debug_Value;

            when Buffer_Op =>
                Read_Package (M, Extent, Result);

                if Result = Ok then
                    Push_Pending (M, (Kind => Operator, Op => Buffer_Op, Needed => 1, Extent => Extent, others => <>),
                                  Result);
                end if;

                return;

            when Package_Op =>
                Read_Package (M, Extent, Result);

                if Result = Ok then
                    Read_Data (M, 1, Count, Result);
                end if;

                if Result /= Ok then
                    return;
                end if;

                Pool.Create_Package (M.Objects, Natural (Count), Object, Done);

                if not Done then
                    Result := Out_Of_Memory;
                    return;
                end if;

                Push_Pending (M, (Kind => Package_Build, Op => Package_Op, Built => Object, Extent => Extent,
                                  others => <>), Result);

                if Result /= Ok then
                    Item := (Kind => Package_Kind, Object => Object, others => <>);
                    Drop (M, Item);
                end if;

                return;

            when Var_Package_Op =>
                Read_Package (M, Extent, Result);

                if Result = Ok then
                    Push_Pending
                        (M, (Kind => Operator, Op => Var_Package_Op, Needed => 1, Extent => Extent, others => <>),
                         Result);
                end if;

                return;

            when others =>
                if Signatures (Op).Form = Expression then
                    Push_Pending
                        (M, (Kind => Operator, Op => Op, Needed => Signatures (Op).Count, others => <>), Result);
                else
                    Result := (if Signatures (Op).Form = Structured then Wrong_Operand else Unsupported);
                end if;

                return;
        end case;

        if Result = Ok then
            Push_Result (M, Item);
        else
            Drop (M, Item);
        end if;
    end Begin_Term;

    --  Reads a SuperName or Target operand at Position.
    procedure Begin_Target (M : in out Machine; Class : Operand_Class; Result : in out Status)
        with Pre  => Valid (M)
                     and then M.Pending_Top > Pending_Base (M)
                     and then M.Pending (M.Pending_Top).Kind /= Package_Build
                     and then M.Pending (M.Pending_Top).Collected < M.Pending (M.Pending_Top).Needed,
             Post => Valid (M)
    is
        Item : Value := Uninitialized_Value;
        Path : Text.Name_Path;
        Node : Node_Index;
        Lead : Byte;
    begin
        if not Text.In_Span (M.Position, M.Span) then
            Result := Malformed_AML;
            return;
        end if;

        Lead := M.Code.Data (M.Position);

        if Lead = 0 then
            --  NullName: no target.
            M.Position := M.Position + 1;
            Item := (Kind => No_Target, others => <>);
        elsif Text.Starts_Name (Lead) then
            Read_Name (M, Path, Result);

            if Result /= Ok then
                return;
            end if;

            Resolve (M, Path, Node);

            if Node /= No_Node and then Names.Value_Of (M.Space, Node).Kind = Method_Kind then
                --  A method call used as a reference (ACPI's UserTermObj).
                Item := (Kind => Name_Target, Node => Node, others => <>);
            elsif Node = No_Node and then M.Pending (M.Pending_Top).Op = Cond_Ref_Of_Op then
                Item := (Kind => No_Target, others => <>);
            elsif Node = No_Node then
                Result := Undefined_Name;
                return;
            else
                Item := (Kind => Name_Target, Node => Node, others => <>);
            end if;
        elsif Lead in Byte (Local0_Op) .. Byte (Local7_Op) then
            M.Position := M.Position + 1;
            Item := (Kind => Local_Slot, Number => Word (Lead) - Word (Local0_Op), others => <>);
        elsif Lead in Byte (Arg0_Op) .. Byte (Arg6_Op) then
            M.Position := M.Position + 1;
            Item := (Kind => Arg_Slot, Number => Word (Lead) - Word (Arg0_Op), others => <>);
        elsif Lead = Byte (Text.Extended_Prefix) and then Next_Is_Debug (M) then
            M.Position := M.Position + 2;
            Item := Debug_Value;
        else
            --  A reference-producing expression: Index, RefOf, DerefOf.
            pragma Unreferenced (Class);
            Begin_Term (M, Result);
            return;
        end if;

        Push_Result (M, Item);
    end Begin_Target;

    ---------------------------------------------------------------------------
    --  Operands
    ---------------------------------------------------------------------------

    --  Re-reads the NameString an operand recorded (Path_Literal).
    procedure Path_Of (M : Machine; Item : Value; Path : out Text.Name_Path; Result : in out Status) is
        Next   : Text.Cursor;
        Status : Text.Read_Status;
    begin
        Path := (others => <>);

        if Item.Kind /= Path_Literal or else Item.Number = 0 or else Item.Number > Word (Code_Bytes) then
            Result := Wrong_Operand;
            return;
        end if;

        Text.Read_Name (M.Code.Data, Code_Cursor (Item.Number), M.Span, Path, Next, Status);

        if Status /= Text.Read then
            Result := Malformed_AML;
        end if;
    end Path_Of;

    --  Reads the next operand of the top pending operator.
    procedure Read_Operand (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M)
                     and then M.Pending_Top > Pending_Base (M)
                     and then M.Pending (M.Pending_Top).Kind /= Package_Build
                     and then M.Pending (M.Pending_Top).Collected < M.Pending (M.Pending_Top).Needed,
             Post => Valid (M)
    is
        Top    : constant Pending_Index := M.Pending_Top;
        Class  : Operand_Class := Term;
        Start  : constant Code_Cursor := M.Position;
        Path   : Text.Name_Path;
        Number : Word;
        Item   : Value;
    begin
        if M.Pending (Top).Kind = Operator and then M.Pending (Top).Collected < Max_Operands then
            Class := Signatures (M.Pending (Top).Op).Operands (M.Pending (Top).Collected + 1);
        end if;

        case Class is
            when Term =>
                Begin_Term (M, Result);

            when Super_Name | Target =>
                Begin_Target (M, Class, Result);

            when Name_String =>
                Read_Name (M, Path, Result);

                if Result = Ok then
                    Item := (Kind => Path_Literal, Number => Word (Start), others => <>);
                    Push_Result (M, Item);
                end if;

            when Byte_Data | Word_Data | DWord_Data =>
                Read_Data (M, (case Class is when Byte_Data => 1, when Word_Data => 2, when others => 4), Number,
                           Result);

                if Result = Ok then
                    Item := Integer_Value (Number);
                    Push_Result (M, Item);
                end if;
        end case;
    end Read_Operand;

    --  Reads one Package element: data objects are evaluated; a name is
    --  kept as a reference to its object, not evaluated.
    procedure Begin_Element (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M)
                     and then M.Pending_Top > Pending_Base (M)
                     and then M.Pending (M.Pending_Top).Kind = Package_Build,
             Post => Valid (M)
    is
        Path : Text.Name_Path;
        Node : Node_Index;
        Item : Value;
    begin
        if Text.In_Span (M.Position, M.Span) and then M.Code.Data (M.Position) /= 0
          and then Text.Starts_Name (M.Code.Data (M.Position))
        then
            Read_Name (M, Path, Result);

            if Result = Ok then
                Resolve (M, Path, Node);
                Item := (if Node = No_Node then Uninitialized_Value
                         else (Kind => Reference_Kind, Node => Node, others => <>));
                Push_Result (M, Item);
            end if;
        else
            Begin_Term (M, Result);
        end if;
    end Begin_Element;

    ---------------------------------------------------------------------------
    --  Statements
    ---------------------------------------------------------------------------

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

    procedure Begin_Statement (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M) and then M.Pending_Top <= Pending_Base (M),
             Post => Valid (M)
    is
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

    --  Ends the innermost block when Position has passed its end.
    procedure End_Block (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M) and then M.Block_Top > Block_Base (M) and then M.Pending_Top <= Pending_Base (M),
             Post => Valid (M)
    is
        Ending : constant Block := M.Blocks (M.Block_Top);
        Item   : Value := Uninitialized_Value;
        Extent : Code_Span;
    begin
        M.Block_Top := M.Block_Top - 1;

        case Ending.Kind is
            when Body_Block =>
                Return_From (M, Item, Result);

            when While_Block =>
                M.Position := Ending.Loop_Start;

            when If_Block =>
                --  A taken If skips its Else.
                if Next_Byte_Is (M, Byte (Else_Op)) then
                    M.Position := M.Position + 1;
                    Read_Package (M, Extent, Result);

                    if Result = Ok then
                        M.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
                    end if;
                end if;

            when Else_Block | Scope_Block =>
                null;
        end case;
    end End_Block;

    ---------------------------------------------------------------------------
    --  Executing operators
    ---------------------------------------------------------------------------

    function Truth (M : Machine; On : Boolean) return Value is
        (Integer_Value (if On then Width_Mask (M) else 0));

    --  Stores a copy of Item to the operand at Slot (a Target), keeping Item.
    procedure Store_Copy (M : in out Machine; Slot : Operand_Slot; Item : Value; Result : in out Status)
        with Pre => Valid (M) and then M.Pending_Top > 0, Post => Valid (M)
    is
        Target : constant Value := M.Pending (M.Pending_Top).Operands (Slot);
        Copy   : Value := Item;
    begin
        if Target.Kind in No_Target | Uninitialized then
            return;
        end if;

        Retain (M, Copy);
        Store_To (M, Target, Copy, Result);
    end Store_Copy;

    --  Compares two Strings or Buffers bytewise: -1, 0 or 1.
    function Compare_Bytes (M : Machine; Left, Right : Value) return Integer
        with Pre => Is_Bytes (Left) and then Is_Bytes (Right)
    is
        Left_Length  : constant Natural := Byte_Length (M, Left);
        Right_Length : constant Natural := Byte_Length (M, Right);
        A, B         : Byte;
    begin
        for I in 0 .. Natural'Min (Left_Length, Right_Length) - 1 loop
            exit when I >= Byte_Length (M, Left) or else I >= Byte_Length (M, Right);
            A := Byte_Of (M, Left, I);
            B := Byte_Of (M, Right, I);

            if A /= B then
                return (if A < B then -1 else 1);
            end if;
        end loop;

        return (if Left_Length < Right_Length then -1 elsif Left_Length > Right_Length then 1 else 0);
    end Compare_Bytes;

    --  Concatenate: the result takes the first operand's type (an Integer
    --  first makes a Buffer of both integers).
    procedure Concatenate (M : in out Machine; Left, Right : in out Value; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Kind   : constant Value_Kind := (if Left.Kind = String_Kind then String_Kind else Buffer_Kind);
        Length : Natural;
    begin
        Item := Uninitialized_Value;

        if Left.Kind not in Integer_Kind | String_Kind | Buffer_Kind then
            Result := Wrong_Operand;
            return;
        end if;

        if Left.Kind = Integer_Kind then
            Convert (M, Right, Integer_Kind, Result);
        end if;

        Convert (M, Left, Kind, Result);
        Convert (M, Right, Kind, Result);

        if Result /= Ok or else not Is_Bytes (Left) or else not Is_Bytes (Right)
          or else Byte_Length (M, Right) > Natural'Last - Byte_Length (M, Left)
        then
            Result := (if Result = Ok then Out_Of_Memory else Result);
            return;
        end if;

        Length := Byte_Length (M, Left) + Byte_Length (M, Right);
        New_Bytes (M, Kind, Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (M, Item) = Length
          and then Is_Bytes (Left) and then Is_Bytes (Right)
          and then Byte_Length (M, Left) + Byte_Length (M, Right) = Length
        then
            Pool.Copy_Bytes (M.Objects.Bytes.Data, M.Objects.Records (Left.Object).Bytes, 0,
                             M.Objects.Records (Item.Object).Bytes, 0, Byte_Length (M, Left));
            Pool.Copy_Bytes (M.Objects.Bytes.Data, M.Objects.Records (Right.Object).Bytes, 0,
                             M.Objects.Records (Item.Object).Bytes, Byte_Length (M, Left), Byte_Length (M, Right));
        end if;
    end Concatenate;

    --  Creates a reference object of Class to Source (whose reference it
    --  takes) at Index.
    procedure New_Reference
        (M      : in out Machine;
         Class  : Pool.Reference_Class;
         Source : in out Value;
         Index  : Word;
         Item   : out Value;
         Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Object : Object_Index;
        Done   : Boolean;
    begin
        Item := Uninitialized_Value;
        Pool.Create (M.Objects, Reference_Kind, Object, Done);

        if not Done then
            Result := Out_Of_Memory;
            Drop (M, Source);
            return;
        end if;

        M.Objects.Records (Object).Class := Class;
        M.Objects.Records (Object).Target := Source.Object;
        M.Objects.Records (Object).A := Index;
        Source := Uninitialized_Value;
        Item := (Kind => Reference_Kind, Object => Object, others => <>);
    end New_Reference;

    --  DerefOf: the value a reference refers to.
    procedure Dereference (M : in out Machine; Ref : Value; Item : out Value; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Object : constant Object_Index := Ref.Object;
        Target : Object_Index;
        Index  : Natural;
        Held   : Value;
    begin
        Item := Uninitialized_Value;

        if Ref.Kind /= Reference_Kind then
            Result := Wrong_Operand;
            return;
        end if;

        if Object = No_Object then
            if Ref.Node = No_Node then
                Result := Wrong_Operand;
            else
                Read_Node (M, Ref.Node, Item, Result);
            end if;

            return;
        end if;

        Target := M.Objects.Records (Object).Target;
        Index := (if M.Objects.Records (Object).A <= Word (Natural'Last)
                  then Natural (M.Objects.Records (Object).A) else Natural'Last);

        case M.Objects.Records (Object).Class is
            when Pool.Element_Reference =>
                if Target = No_Object or else Index >= Pool.Element_Count (M.Objects, Target) then
                    Result := Index_Out_Of_Range;
                    return;
                end if;

                Held := Pool.Element_At (M.Objects, Target, Index);

                if Held.Kind = Uninitialized then
                    Result := Uninitialized_Use;
                elsif Held.Kind = Reference_Kind and then Held.Object = No_Object and then Held.Node /= No_Node then
                    --  A name kept in a package: its object.
                    Read_Node (M, Held.Node, Item, Result);
                else
                    Item := Held;
                    Retain (M, Item);
                end if;

            when Pool.Byte_Reference =>
                if Target = No_Object or else Index >= Pool.Byte_Length (M.Objects, Target) then
                    Result := Index_Out_Of_Range;
                else
                    Item := Integer_Value
                        (Word (Pool.Byte_At (M.Objects.Bytes.Data, M.Objects.Records (Target).Bytes, Index)));
                end if;

            when Pool.Named_Reference =>
                if M.Objects.Records (Object).N1 = No_Node then
                    Result := Wrong_Operand;
                else
                    Read_Node (M, M.Objects.Records (Object).N1, Item, Result);
                end if;

            when Pool.Value_Reference =>
                Item := M.Objects.Records (Object).Held;
                Retain (M, Item);
        end case;
    end Dereference;

    --  The ObjectType of a SuperName operand.
    function Type_Of (M : Machine; Target : Value) return Word is
        Kind : Value_Kind := Uninitialized;
    begin
        case Target.Kind is
            when Name_Target =>
                if Target.Node /= No_Node then
                    Kind := Names.Value_Of (M.Space, Target.Node).Kind;
                end if;

            when Local_Slot =>
                if M.Frame_Top > 0 and then Target.Number <= Word (Local_Number'Last) then
                    Kind := M.Frames (M.Frame_Top).Locals (Local_Number (Target.Number)).Kind;
                end if;

            when Arg_Slot =>
                if M.Frame_Top > 0 and then Target.Number <= Word (Arg_Number'Last) then
                    Kind := M.Frames (M.Frame_Top).Args (Arg_Number (Target.Number)).Kind;
                end if;

            when Debug_Kind =>
                Kind := Debug_Kind;

            when others =>
                Kind := Target.Kind;
        end case;

        if Kind = Scope_Kind or else Kind = Alias_Kind then
            Kind := Uninitialized;
        end if;

        return (if Kind in Object_Type_Kind then Object_Type_Code (Kind) else 0);
    end Type_Of;

    --  A Buffer for Buffer (Size) {bytes}: the larger of Size and the
    --  initializer, zero-filled, then the initializer copied in.
    procedure Build_Buffer (M : in out Machine; Size : Word; Extent : Code_Span; Item : out Value;
                            Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Given  : constant Natural :=
            (if M.Position <= Extent.Last then Extent.Last - M.Position + 1 else 0);
        Length : Natural;
    begin
        Item := Uninitialized_Value;

        if Size > Word (Natural'Last) then
            Result := Out_Of_Memory;
            return;
        end if;

        Length := Natural'Max (Natural (Size), Given);
        New_Bytes (M, Buffer_Kind, Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (M, Item) = Length then
            for I in 0 .. Given - 1 loop
                pragma Loop_Invariant (Valid (M) and then Is_Bytes (Item) and then Byte_Length (M, Item) = Length);
                exit when I >= Length or else M.Position > Code_Bytes - I;
                Set_Byte_Of (M, Item, I, M.Code.Data (M.Position + I));
            end loop;
        end if;

        M.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);
    end Build_Buffer;

    --  Declares a buffer field over Buffer at bit First, Count bits long.
    procedure Create_Field
        (M      : in out Machine;
         Buffer : in out Value;
         First  : Word;
         Count  : Word;
         Path   : Text.Name_Path;
         Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Object : Object_Index;
        Done   : Boolean;
        Item   : Value;
        Node   : Node_Index;
    begin
        if Buffer.Kind /= Buffer_Kind or else Buffer.Object = No_Object then
            Result := Wrong_Operand;
            Drop (M, Buffer);
            return;
        end if;

        if Count = 0 or else First > Word (Natural'Last) or else Count > Word (Natural'Last) - First
          or else First + Count > Word (Byte_Length (M, Buffer)) * Bits_Per_Byte
        then
            Result := Index_Out_Of_Range;
            Drop (M, Buffer);
            return;
        end if;

        Pool.Create (M.Objects, Buffer_Field_Kind, Object, Done);

        if not Done then
            Result := Out_Of_Memory;
            Drop (M, Buffer);
            return;
        end if;

        M.Objects.Records (Object).Target := Buffer.Object;
        M.Objects.Records (Object).A := First;
        M.Objects.Records (Object).B := Count;
        Buffer := Uninitialized_Value;
        Item := (Kind => Buffer_Field_Kind, Object => Object, others => <>);
        Declare_Node (M, Path, Item, Node, Result);
    end Create_Field;

    --  Runs the top pending operator, whose operands are all in.
    procedure Execute (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M) and then M.Pending_Top > Pending_Base (M)
                     and then M.Pending (M.Pending_Top).Kind = Operator,
             Post => Valid (M)
    is
        Op       : constant Opcode := M.Pending (M.Pending_Top).Op;
        Extent   : constant Code_Span := M.Pending (M.Pending_Top).Extent;
        Restart  : constant Code_Cursor := M.Pending (M.Pending_Top).Restart;
        A, B, C  : Value := Uninitialized_Value;
        Item     : Value := Uninitialized_Value;
        Left     : Word := 0;
        Right    : Word := 0;
        Path     : Text.Name_Path;
        Node     : Node_Index;
        Object   : Object_Index;
        Done     : Boolean;
        Produces : Boolean := True;   --  whether the operator yields a value
        Order    : Integer;
        Else_Extent : Code_Span;
    begin
        case Op is
            when Add_Op | Subtract_Op | Multiply_Op | Shift_Left_Op | Shift_Right_Op | And_Op | NAnd_Op | Or_Op
               | NOr_Op | XOr_Op | Mod_Op | Divide_Op =>
                Take (M, 1, A);
                Take (M, 2, B);
                To_Integer (M, A, Left, Result);
                To_Integer (M, B, Right, Result);

                if Result = Ok and then Op in Divide_Op | Mod_Op and then Right = 0 then
                    Result := Divide_By_Zero;
                end if;

                if Result = Ok then
                    if Op = Divide_Op then
                        --  Divide (Dividend, Divisor, Remainder, Result).
                        Item := Integer_Value
                            (AML_Integers.Apply (Byte (Mod_Op), Left, Right, Decode_Width (M)));
                        Store_Copy (M, 3, Item, Result);
                        Item := Integer_Value
                            (AML_Integers.Apply (Byte (Divide_Op), Left, Right, Decode_Width (M)));
                        Store_Copy (M, 4, Item, Result);
                    else
                        Item := Integer_Value (AML_Integers.Apply (Byte (Op), Left, Right, Decode_Width (M)));
                        Store_Copy (M, 3, Item, Result);
                    end if;
                end if;

            when Not_Op | Find_Set_Left_Op | Find_Set_Right_Op =>
                Take (M, 1, A);
                To_Integer (M, A, Left, Result);

                if Result = Ok then
                    Item := Integer_Value (AML_Integers.Apply (Byte (Op), Left, 0, Decode_Width (M)));
                    Store_Copy (M, 2, Item, Result);
                end if;

            when Increment_Op | Decrement_Op =>
                B := M.Pending (M.Pending_Top).Operands (1);
                Read_Target (M, B, A, Result);
                B := Uninitialized_Value;
                To_Integer (M, A, Left, Result);

                if Result = Ok then
                    Item := Integer_Value
                        ((if Op = Increment_Op then Left + 1 else Left - 1) and Width_Mask (M));
                    Store_Copy (M, 1, Item, Result);
                end if;

            when Store_Op =>
                Take (M, 1, A);
                Item := A;
                Retain (M, Item);
                B := M.Pending (M.Pending_Top).Operands (2);
                Store_To (M, B, A, Result);
                B := Uninitialized_Value;

            when Copy_Object_Op =>
                Take (M, 1, A);
                Item := A;
                Retain (M, Item);
                B := M.Pending (M.Pending_Top).Operands (2);

                if B.Kind = Name_Target and then B.Node /= No_Node then
                    --  No conversion: the target takes the source's type.
                    Own (M, A, Result);
                    Names.Replace (M.Space, B.Node, A, C);
                    A := Uninitialized_Value;
                    Drop (M, C);
                else
                    Store_To (M, B, A, Result);
                end if;

            when LAnd_Op | LOr_Op | LNot_Op =>
                Take (M, 1, A);
                To_Integer (M, A, Left, Result);

                if Op /= LNot_Op then
                    Take (M, 2, B);
                    To_Integer (M, B, Right, Result);
                end if;

                Item := Truth (M, (case Op is
                                      when LAnd_Op => Left /= 0 and then Right /= 0,
                                      when LOr_Op => Left /= 0 or else Right /= 0,
                                      when others => Left = 0));

            when LEqual_Op | LGreater_Op | LLess_Op =>
                Take (M, 1, A);
                Take (M, 2, B);

                if A.Kind in String_Kind | Buffer_Kind then
                    Convert (M, B, A.Kind, Result);

                    if Result = Ok and then Is_Bytes (A) and then Is_Bytes (B) then
                        Order := Compare_Bytes (M, A, B);
                    else
                        Order := 0;
                        Result := (if Result = Ok then Wrong_Operand else Result);
                    end if;
                else
                    To_Integer (M, A, Left, Result);
                    To_Integer (M, B, Right, Result);
                    Order := (if Left < Right then -1 elsif Left > Right then 1 else 0);
                end if;

                Item := Truth (M, (case Op is
                                      when LEqual_Op => Order = 0,
                                      when LGreater_Op => Order > 0,
                                      when others => Order < 0));

            when Concat_Op =>
                Take (M, 1, A);
                Take (M, 2, B);
                Concatenate (M, A, B, Item, Result);
                Store_Copy (M, 3, Item, Result);

            when Size_Of_Op =>
                B := M.Pending (M.Pending_Top).Operands (1);
                Read_Target (M, B, A, Result);
                B := Uninitialized_Value;

                if Result = Ok then
                    if Is_Bytes (A) then
                        Item := Integer_Value (Word (Byte_Length (M, A)));
                    elsif A.Kind = Package_Kind then
                        Item := Integer_Value (Word (Element_Count (M, A)));
                    else
                        Result := Wrong_Operand;
                    end if;
                end if;

            when Index_Op =>
                Take (M, 1, A);
                Take (M, 2, B);
                To_Integer (M, B, Right, Result);

                if Result = Ok then
                    if Is_Bytes (A) and then Right < Word (Byte_Length (M, A)) then
                        New_Reference (M, Pool.Byte_Reference, A, Right, Item, Result);
                    elsif A.Kind = Package_Kind and then A.Object /= No_Object
                      and then Right < Word (Element_Count (M, A))
                    then
                        New_Reference (M, Pool.Element_Reference, A, Right, Item, Result);
                    elsif Is_Bytes (A) or else A.Kind = Package_Kind then
                        Result := Index_Out_Of_Range;
                    else
                        Result := Wrong_Operand;
                    end if;
                end if;

                Store_Copy (M, 3, Item, Result);

            when Deref_Of_Op =>
                Take (M, 1, A);
                Dereference (M, A, Item, Result);

            when Ref_Of_Op | Cond_Ref_Of_Op =>
                A := M.Pending (M.Pending_Top).Operands (1);

                case A.Kind is
                    when Name_Target =>
                        Item := (Kind => Reference_Kind, Node => A.Node, others => <>);

                    when Reference_Kind =>
                        Item := A;
                        Retain (M, Item);

                    when No_Target =>
                        Item := Uninitialized_Value;

                    when others =>
                        Result := Unsupported;
                end case;

                A := Uninitialized_Value;

                if Op = Cond_Ref_Of_Op then
                    Store_Copy (M, 2, Item, Result);
                    Drop (M, Item);
                    Item := Truth (M, M.Pending (M.Pending_Top).Operands (1).Kind /= No_Target);
                end if;

            when Object_Type_Op =>
                Item := Integer_Value (Type_Of (M, M.Pending (M.Pending_Top).Operands (1)));

            when To_Integer_Op =>
                Take (M, 1, A);
                Convert (M, A, Integer_Kind, Result);
                Item := A;
                A := Uninitialized_Value;
                Store_Copy (M, 2, Item, Result);

            when To_Buffer_Op =>
                Take (M, 1, A);
                Convert (M, A, Buffer_Kind, Result);
                Item := A;
                A := Uninitialized_Value;
                Store_Copy (M, 2, Item, Result);

            when Name_Op =>
                Path_Of (M, M.Pending (M.Pending_Top).Operands (1), Path, Result);
                Take (M, 2, A);
                Own (M, A, Result);

                if Result = Ok then
                    Declare_Node (M, Path, A, Node, Result);
                end if;

                Produces := False;

            when Alias_Op =>
                Path_Of (M, M.Pending (M.Pending_Top).Operands (1), Path, Result);

                if Result = Ok then
                    Resolve (M, Path, Node);

                    if Node = No_Node then
                        Result := Undefined_Name;
                    else
                        Path_Of (M, M.Pending (M.Pending_Top).Operands (2), Path, Result);
                        A := (Kind => Alias_Kind, Node => Node, others => <>);
                        Declare_Node (M, Path, A, Node, Result);
                    end if;
                end if;

                Produces := False;

            when Mutex_Op | Event_Op =>
                Path_Of (M, M.Pending (M.Pending_Top).Operands (1), Path, Result);
                Pool.Create (M.Objects, (if Op = Mutex_Op then Mutex_Kind else Event_Kind), Object, Done);

                if not Done then
                    Result := Out_Of_Memory;
                elsif Result = Ok then
                    --  Mutex: A = sync level.
                    if Op = Mutex_Op then
                        M.Objects.Records (Object).A := M.Pending (M.Pending_Top).Operands (2).Number;
                    end if;

                    A := (Kind => (if Op = Mutex_Op then Mutex_Kind else Event_Kind), Object => Object, others => <>);
                    Declare_Node (M, Path, A, Node, Result);
                end if;

                Produces := False;

            when External_Op =>
                Produces := False;

            when Create_Bit_Field_Op | Create_Byte_Field_Op | Create_Word_Field_Op | Create_DWord_Field_Op
               | Create_QWord_Field_Op | Create_Field_Op =>
                Take (M, 1, A);
                Take (M, 2, B);
                To_Integer (M, B, Left, Result);

                if Op = Create_Field_Op then
                    Take (M, 3, C);
                    To_Integer (M, C, Right, Result);
                    Path_Of (M, M.Pending (M.Pending_Top).Operands (4), Path, Result);
                else
                    Path_Of (M, M.Pending (M.Pending_Top).Operands (3), Path, Result);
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
                    Create_Field (M, A, Left, Right, Path, Result);
                end if;

                Produces := False;

            when Buffer_Op =>
                Take (M, 1, A);
                To_Integer (M, A, Left, Result);

                if Result = Ok then
                    Build_Buffer (M, Left, Extent, Item, Result);
                end if;

            when Var_Package_Op =>
                Take (M, 1, A);
                To_Integer (M, A, Left, Result);

                if Result = Ok and then Left > Word (Natural'Last) then
                    Result := Out_Of_Memory;
                end if;

                if Result = Ok then
                    Pool.Create_Package (M.Objects, Natural (Left), Object, Done);

                    if Done then
                        --  Now collect the elements, like Package.
                        Pop_Pending (M);
                        Push_Pending (M, (Kind => Package_Build, Op => Var_Package_Op, Built => Object,
                                          Extent => Extent, others => <>), Result);
                        Drop (M, A);
                        return;
                    end if;

                    Result := Out_Of_Memory;
                end if;

            when If_Op | While_Op =>
                Take (M, 1, A);
                To_Integer (M, A, Left, Result);
                Drop (M, A);
                Pop_Pending (M);

                if Result /= Ok then
                    return;
                end if;

                if Left /= 0 then
                    Push_Block
                        (M, (Kind => (if Op = If_Op then If_Block else While_Block),
                             Extent => (First => M.Position, Last => Extent.Last),
                             Loop_Start => Restart, Scope => Current_Scope (M)),
                         Result);
                else
                    M.Position := Code_Cursor'Min (Code_Cursor'Last, Extent.Last + 1);

                    if Op = If_Op and then Next_Byte_Is (M, Byte (Else_Op)) then
                        --  A not-taken If runs its Else.
                        M.Position := M.Position + 1;
                        Read_Package (M, Else_Extent, Result);

                        if Result = Ok then
                            Push_Block
                                (M, (Kind => Else_Block, Extent => (First => M.Position, Last => Else_Extent.Last),
                                     Scope => Current_Scope (M), others => <>),
                                 Result);
                        end if;
                    end if;
                end if;

                return;

            when Return_Op =>
                Take (M, 1, A);
                Pop_Pending (M);
                Return_From (M, A, Result);
                return;

            when Notify_Op | Sleep_Op | Stall_Op | Signal_Op | Reset_Op | Release_Op =>
                Produces := False;

            when Acquire_Op | Wait_Op =>
                --  One thread: an Acquire or Wait always succeeds at once.
                Item := Integer_Value (0);

            when Fatal_Op =>
                Result := Fatal_Requested;

            when others =>
                Result := Unsupported;
        end case;

        Drop (M, A);
        Drop (M, B);
        Drop (M, C);
        Pop_Pending (M);

        if Result = Ok and then Produces then
            Push_Result (M, Item);
        else
            Drop (M, Item);
        end if;
    end Execute;

    --  Finishes the top pending operator.
    procedure Complete (M : in out Machine; Result : in out Status)
        with Pre  => Valid (M) and then M.Pending_Top > Pending_Base (M),
             Post => Valid (M)
    is
        Top  : constant Pending_Index := M.Pending_Top;
        Item : Value;
    begin
        case M.Pending (Top).Kind is
            when Package_Build =>
                Item := (Kind => Package_Kind, Object => M.Pending (Top).Built, others => <>);
                M.Pending (Top).Built := No_Object;
                M.Position := Code_Cursor'Min (Code_Cursor'Last, M.Pending (Top).Extent.Last + 1);
                Pop_Pending (M);
                Push_Result (M, Item);

            when Invocation =>
                if M.Pending (Top).Called then
                    Take (M, 1, Item);
                    Pop_Pending (M);
                    Push_Result (M, Item);
                else
                    Call (M, Result);
                end if;

            when Operator =>
                Execute (M, Result);
        end case;
    end Complete;

    ---------------------------------------------------------------------------
    --  The loop
    ---------------------------------------------------------------------------

    --  Abandons an evaluation: every frame, block and pending operator.
    procedure Unwind (M : in out Machine)
        with Pre => Valid (M), Post => Valid (M) and then M.Frame_Top = 0 and then M.Pending_Top = 0
    is
    begin
        while M.Frame_Top > 0 loop
            pragma Loop_Invariant (Valid (M));
            Pop_Frame (M);
        end loop;

        while M.Pending_Top > 0 loop
            pragma Loop_Invariant (Valid (M) and then M.Frame_Top = 0);
            Pop_Pending (M);
        end loop;

        M.Block_Top := 0;
    end Unwind;

    procedure Run (M : in out Machine; Fuel : Natural; Result : in out Status)
        with Pre => Valid (M), Post => Valid (M)
    is
        Steps : Natural := Fuel;
        Top   : Pending_Index;
    begin
        while Result = Ok loop
            pragma Loop_Invariant (Valid (M));

            exit when M.Frame_Top = 0 and then M.Pending_Top = 0;

            if Steps = 0 then
                Result := Fuel_Exhausted;
                exit;
            end if;

            Steps := Steps - 1;

            if M.Pending_Top > Pending_Base (M) then
                Top := M.Pending_Top;

                if M.Pending (Top).Kind = Package_Build then
                    if M.Position <= M.Pending (Top).Extent.Last then
                        Begin_Element (M, Result);
                    else
                        Complete (M, Result);
                    end if;
                elsif M.Pending (Top).Collected < M.Pending (Top).Needed then
                    Read_Operand (M, Result);
                else
                    Complete (M, Result);
                end if;
            elsif M.Block_Top > Block_Base (M) then
                if M.Position > M.Blocks (M.Block_Top).Extent.Last then
                    End_Block (M, Result);
                else
                    Begin_Statement (M, Result);
                end if;
            else
                declare
                    Nothing : Value := Uninitialized_Value;
                begin
                    Return_From (M, Nothing, Result);
                end;
            end if;
        end loop;

        if Result /= Ok then
            Unwind (M);
        end if;
    end Run;

    ---------------------------------------------------------------------------
    --  Use
    ---------------------------------------------------------------------------

    --  Packs a four-character name as a Name_Segment.
    function Segment_Of (Name : String) return Name_Segment is
        (Name_Segment (Character'Pos (Name (Name'First)))
         or Name_Segment (Character'Pos (Name (Name'First + 1))) * 16#100#
         or Name_Segment (Character'Pos (Name (Name'First + 2))) * 16#1_0000#
         or Name_Segment (Character'Pos (Name (Name'First + 3))) * 16#100_0000#)
        with Pre => Name'Length = 4;

    --  What \_OS evaluates to; ACPICA reports the same, and firmware
    --  written for it expects nothing else.
    Operating_System_Name : constant String := "Microsoft Windows NT";

    --  \_REV: the ACPI revision this interpreter implements (2 = ACPI 2.0+
    --  64-bit integers, as ACPICA reports).
    Supported_Revision : constant Word := 2;

    --  The root objects ACPI predefines (ACPI 6.5, 5.3.1), owned by no
    --  table, so no Unload removes them.
    procedure Predefine (M : in out Machine)
        with Pre => Valid (M), Post => Valid (M)
    is
        Head   : Node_Index := No_Node;
        Node   : Node_Index;
        Added  : Names.Add_Status;
        Item   : Value;
        Result : Status := Ok;
        Object : Object_Index;
        Done   : Boolean;

        procedure Add (Name : String; Held : Value)
            with Pre => Name'Length = 4
        is
        begin
            Names.Add (M.Space, Names.Root, Segment_Of (Name), Held, Names.No_Owner, Head, Node, Added);
        end Add;

    begin
        Add ("_GPE", (Kind => Scope_Kind, others => <>));
        Add ("_PR_", (Kind => Scope_Kind, others => <>));
        Add ("_SB_", (Kind => Device_Kind, others => <>));
        Add ("_SI_", (Kind => Device_Kind, others => <>));
        Add ("_TZ_", (Kind => Device_Kind, others => <>));
        Add ("_REV", Integer_Value (Supported_Revision));

        Pool.Create (M.Objects, Mutex_Kind, Object, Done);

        if Done then
            Add ("_GL_", (Kind => Mutex_Kind, Object => Object, others => <>));
        end if;

        New_Bytes (M, String_Kind, Operating_System_Name'Length, Item, Result);

        if Result = Ok and then Is_Bytes (Item) and then Byte_Length (M, Item) = Operating_System_Name'Length then
            for I in 0 .. Operating_System_Name'Length - 1 loop
                pragma Loop_Invariant (Valid (M) and then Is_Bytes (Item)
                                       and then Byte_Length (M, Item) = Operating_System_Name'Length);
                Set_Byte_Of (M, Item, I, Character'Pos (Operating_System_Name (Operating_System_Name'First + I)));
            end loop;

            Add ("_OS_", Item);
        end if;
    end Predefine;

    procedure Initialize (M : in out Machine) is
    begin
        Names.Initialize (M.Space);
        M.Width := Bits_64;
        M.Next_Owner := 1;
        M.Pending_Top := 0;
        M.Block_Top := 0;
        M.Frame_Top := 0;
        Predefine (M);
    end Initialize;

    procedure Load_Table
        (M      : in out Machine;
         Table  : Text.Byte_String;
         Fuel   : Natural;
         Result : out Status)
    is
        Span   : Code_Span;
        Done   : Boolean;
        Length : Natural;
        Body_Of : Code_Span;
    begin
        Result := Ok;

        if Table'Length < Header_Bytes then
            Result := Malformed_AML;
            return;
        end if;

        Length := Natural (Table (Length_Offset + 1)) + Natural (Table (Length_Offset + 2)) * 16#100#
            + Natural (Table (Length_Offset + 3)) * 16#1_0000#
            + Natural'Min (Natural (Table (Length_Offset + 4)), 16#7F#) * 16#100_0000#;

        if Length < Header_Bytes or else Length > Table'Length then
            Result := Malformed_AML;
            return;
        end if;

        Text.Append (M.Code, Table (1 .. Length), Span, Done);

        if not Done then
            Result := Out_Of_Memory;
            return;
        end if;

        if M.Next_Owner = 1 then
            M.Width := (if Table (Revision_Offset + 1) < Wide_Revision then Bits_32 else Bits_64);
        end if;

        Body_Of := (First => Span.First + Header_Bytes, Last => Span.Last);

        M.Frame_Top := 1;
        M.Frames (1) := (Owner => M.Next_Owner, Temporary => False, Return_At => M.Position,
                         Return_Span => M.Span, others => <>);

        if M.Next_Owner < Names.Owner_Tag'Last then
            M.Next_Owner := M.Next_Owner + 1;
        end if;

        M.Span := Body_Of;
        M.Position := Body_Of.First;
        Push_Block (M, (Kind => Body_Block, Extent => Body_Of, Scope => Names.Root, others => <>), Result);

        if Result = Ok then
            Run (M, Fuel, Result);
        end if;
    end Load_Table;

    procedure Evaluate
        (M      : in out Machine;
         Node   : Node_Id;
         Args   : Arg_Values;
         Count  : Arg_Count;
         Fuel   : Natural;
         Item   : out Value;
         Result : out Status)
    is
        Held    : constant Value := Names.Value_Of (M.Space, Node);
        Call_Of : Pending_Operator;
        Needed  : Operand_Count;
    begin
        Result := Ok;
        Item := Uninitialized_Value;

        if Held.Kind /= Method_Kind or else Held.Object = No_Object then
            Read_Node (M, Node, Item, Result);
            return;
        end if;

        Needed := Operand_Count (M.Objects.Records (Held.Object).A and Method_Arg_Mask);
        Call_Of := (Kind => Invocation, Method => Node, Needed => Needed, Collected => Needed, others => <>);

        for I in 1 .. Needed loop
            if I <= Count then
                Call_Of.Operands (I) := Args (I - 1);
                Retain (M, Call_Of.Operands (I));
            end if;
        end loop;

        Item := M.Final;
        M.Final := Uninitialized_Value;
        Drop (M, Item);
        Push_Pending (M, Call_Of, Result);

        if Result = Ok then
            Run (M, Fuel, Result);
        end if;

        Item := M.Final;
        M.Final := Uninitialized_Value;
    end Evaluate;

    procedure Release (M : in out Machine; Item : in out Value) is
    begin
        Drop (M, Item);
    end Release;

    function Find (M : Machine; Path : String) return Node_Index is
        Node    : Node_Index := Names.Root;
        Segment : Name_Segment;
        Start   : Natural := Path'First;
    begin
        if Path'Length > 0 and then Path (Path'First) = '\' then
            Start := Path'First + 1;
        end if;

        while Start <= Path'Last loop
            exit when Path'Last - Start < 3 or else Node = No_Node;
            Segment := Name_Segment (Character'Pos (Path (Start)))
                or Name_Segment (Character'Pos (Path (Start + 1))) * 16#100#
                or Name_Segment (Character'Pos (Path (Start + 2))) * 16#1_0000#
                or Name_Segment (Character'Pos (Path (Start + 3))) * 16#100_0000#;
            Node := Names.Child (M.Space, Node, Segment);
            exit when Path'Last - Start < 5;
            Start := Start + 5;
        end loop;

        return (if Node = Names.Root then No_Node else Node);
    end Find;

end AML.Core.Machine;
