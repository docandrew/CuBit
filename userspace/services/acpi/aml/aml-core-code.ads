-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The code arena and AML's encodings. Loaded tables are copied into one
-- immutable arena; methods, packages and buffers are spans of it, read in
-- place, never copied.
--
-- AML bytes are hostile input. Every reader takes the span it may read
-- (the enclosing method, package or table) and checks the encoding against
-- that span's end; a malformed or truncated encoding is reported, never
-- read past. Positions themselves are Code_Positions, so a read can never
-- leave the arena.
-------------------------------------------------------------------------------
pragma Ada_2022;

generic
package AML.Core.Code with SPARK_Mode is

    type Byte_String is array (Positive range <>) of Byte;
    subtype Code_Arena  is Byte_String (Code_Position);

    type Code_Store is record
        Data : Code_Arena := [others => 0];
        Top  : Code_Index := 0;
    end record;

    --  Copies a table into the arena and returns its span; Done is False
    --  if the arena cannot hold it.
    procedure Append (Store : in out Code_Store; Table : Byte_String; Span : out Code_Span; Done : out Boolean)
        with Pre  => Table'First = 1 and then Table'Length <= Code_Bytes,
             Post => (if Done and then Table'Length > 0
                      then Span.Last >= Span.First and then Span.Last - Span.First + 1 = Table'Length);

    --  Claims Length bytes at the top of the arena, for a table to be read
    --  into in place; Done is False if the arena cannot hold them.
    procedure Reserve (Store : in out Code_Store; Length : Positive; Span : out Code_Span; Done : out Boolean)
        with Post => (if Done then Span.Last >= Span.First and then Span.Last - Span.First + 1 = Length);

    --  Gives back the newest claim, Span, when nothing is to keep it.
    procedure Release_Top (Store : in out Code_Store; Span : Code_Span);

    ---------------------------------------------------------------------------
    --  Cursor reads. Each takes the position to read at and the span it may
    --  read within; on success, Next is the first position after the
    --  encoding (Within.Last + 1 when it ends the span).
    ---------------------------------------------------------------------------

    type Read_Status is (Read, Malformed, Truncated);

    --  Where a reader stands: any position, or one past the arena's end.
    subtype Cursor is Code_Cursor;

    function In_Span (At_Position : Cursor; Within : Code_Span) return Boolean is
        (At_Position >= Within.First and then At_Position <= Within.Last);

    --  Opcodes: one byte, or the extended prefix 16#5B# and a second byte,
    --  which reads as 16#100# + that byte.
    Extended_Prefix : constant := 16#5B#;

    subtype Opcode is Natural range 0 .. 16#1FF#;

    procedure Read_Opcode
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Op          : out Opcode;
         Next        : out Cursor;
         Status      : out Read_Status);

    --  A PkgLength and the span it encloses: from the PkgLength's first byte
    --  to its end, minus the encoding. Rejected unless that extent lies
    --  within Within.
    procedure Read_Package_Length
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Body_Span   : out Code_Span;
         Status      : out Read_Status);

    --  A field element's length: PkgLength's encoding, read as a count of
    --  bits rather than an extent (ACPI 6.5, 20.2.5.2).
    Max_Field_Bits : constant := 2 ** 28 - 1;

    subtype Field_Bits is Natural range 0 .. Max_Field_Bits;

    procedure Read_Field_Bits
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Bits        : out Field_Bits;
         Next        : out Cursor;
         Status      : out Read_Status);

    --  A NameString, unresolved: an absolute flag, the number of parent
    --  prefixes (^), and where its segments sit in the arena.
    Max_Segments : constant := 255;
    Max_Ups      : constant := 255;

    subtype Segment_Count is Natural range 0 .. Max_Segments;
    subtype Up_Count      is Natural range 0 .. Max_Ups;

    type Name_Path is record
        Absolute : Boolean       := False;
        Ups      : Up_Count      := 0;
        Count    : Segment_Count := 0;
        Segments : Code_Position := 1;
    end record
        with Dynamic_Predicate =>
            Name_Path.Count = 0 or else 4 * Name_Path.Count <= Code_Bytes - Name_Path.Segments + 1;

    procedure Read_Name
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Path        : out Name_Path;
         Next        : out Cursor;
         Status      : out Read_Status);

    --  Segment Index (1-based) of a path, packed as Name_Segment.
    function Segment (Data : Code_Arena; Path : Name_Path; Index : Positive) return Name_Segment
        with Pre => Index <= Path.Count;

    --  Whether the byte at a position can start a NameString.
    function Starts_Name (Item : Byte) return Boolean is
        (Item in 16#5C# | 16#5E# | 16#2E# | 16#2F# | 16#00# | Character'Pos ('A') .. Character'Pos ('Z')
                | Character'Pos ('_'));

    --  A ByteData/WordData/DWordData/QWordData constant of Size bytes,
    --  little-endian.
    subtype Data_Size is Positive range 1 .. 8;

    --  The largest value Size bytes hold.
    Data_Limits : constant array (Data_Size) of Word :=
        [16#FF#, 16#FFFF#, 16#FF_FFFF#, 16#FFFF_FFFF#, 16#FF_FFFF_FFFF#, 16#FFFF_FFFF_FFFF#,
         16#FF_FFFF_FFFF_FFFF#, Word'Last];

    procedure Read_Data
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Size        : Data_Size;
         Number      : out Word;
         Next        : out Cursor;
         Status      : out Read_Status)
        with Post => Number <= Data_Limits (Size);

    --  A String literal's text (ASCII 1 .. 16#7F#, then a NUL), as a span
    --  excluding the NUL.
    procedure Read_String
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Text        : out Code_Span;
         Next        : out Cursor;
         Status      : out Read_Status);

end AML.Core.Code;
