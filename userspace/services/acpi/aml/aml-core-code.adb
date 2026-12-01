-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- The code arena and AML encoding readers.
-------------------------------------------------------------------------------
pragma Ada_2022;

with Interfaces;

package body AML.Core.Code with SPARK_Mode is

    use type Interfaces.Unsigned_8;

    Root_Char         : constant Byte := 16#5C#;   --  '\'
    Parent_Char       : constant Byte := 16#5E#;   --  '^'
    Dual_Name_Prefix  : constant Byte := 16#2E#;
    Multi_Name_Prefix : constant Byte := 16#2F#;
    Null_Name         : constant Byte := 16#00#;
    Highest_Ascii     : constant Byte := 16#7F#;

    Segment_Bytes : constant := 4;

    function Is_Lead_Char (Item : Byte) return Boolean is
        (Item in Character'Pos ('A') .. Character'Pos ('Z') | Character'Pos ('_'));

    procedure Append (Store : in out Code_Store; Table : Byte_String; Span : out Code_Span; Done : out Boolean) is
    begin
        Span := Empty_Span;
        Done := False;

        if Table'Length > Code_Bytes - Store.Top then
            return;
        end if;

        if Table'Length > 0 then
            Span := (First => Store.Top + 1, Last => Store.Top + Table'Length);
            Store.Data (Span.First .. Span.Last) := Table;
            Store.Top := Span.Last;
        end if;

        Done := True;
    end Append;

    procedure Reserve (Store : in out Code_Store; Length : Positive; Span : out Code_Span; Done : out Boolean) is
    begin
        Span := Empty_Span;
        Done := Length <= Code_Bytes - Store.Top;

        if Done then
            Span := (First => Store.Top + 1, Last => Store.Top + Length);
            Store.Top := Span.Last;
        end if;
    end Reserve;

    procedure Release_Top (Store : in out Code_Store; Span : Code_Span) is
    begin
        if Span.Last = Store.Top and then Span.Last >= Span.First then
            Store.Top := Span.First - 1;
        end if;
    end Release_Top;

    procedure Read_Opcode
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Op          : out Opcode;
         Next        : out Cursor;
         Status      : out Read_Status)
    is
        Lead : Byte;
    begin
        Op := 0;
        Next := At_Position;
        Status := Truncated;

        if not In_Span (At_Position, Within) then
            return;
        end if;

        Lead := Data (At_Position);

        if Lead /= Extended_Prefix then
            Op := Opcode (Lead);
            Next := At_Position + 1;
        elsif At_Position < Within.Last then
            Op := 16#100# + Opcode (Data (At_Position + 1));
            Next := At_Position + 2;
        else
            return;
        end if;

        Status := Read;
    end Read_Opcode;

    procedure Read_Package_Length
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Body_Span   : out Code_Span;
         Status      : out Read_Status)
    is
        Lead   : Byte;
        Extra  : Natural range 0 .. 3;
        Length : Natural;
    begin
        Body_Span := Empty_Span;
        Status := Truncated;

        if not In_Span (At_Position, Within) then
            return;
        end if;

        Lead := Data (At_Position);
        Extra := Natural (Lead / 64);

        if Extra > Within.Last - At_Position then
            return;
        end if;

        --  One byte holds six bits of length; with extra bytes the lead
        --  holds the low four bits and each extra byte eight more.
        if Extra = 0 then
            Length := Natural (Lead mod 64);
        else
            Length := Natural (Lead mod 16) + Natural (Data (At_Position + 1)) * 16;

            if Extra >= 2 then
                Length := Length + Natural (Data (At_Position + 2)) * 4_096;
            end if;

            if Extra = 3 then
                Length := Length + Natural (Data (At_Position + 3)) * 1_048_576;
            end if;
        end if;

        --  The length counts its own encoding and must end inside Within.
        if Length < Extra + 1 then
            Status := Malformed;
            return;
        end if;

        if Length - 1 > Within.Last - At_Position then
            return;
        end if;

        Body_Span := (First => At_Position + Extra + 1, Last => At_Position + Length - 1);
        Status := Read;
    end Read_Package_Length;

    procedure Read_Field_Bits
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Bits        : out Field_Bits;
         Next        : out Cursor;
         Status      : out Read_Status)
    is
        Lead  : Byte;
        Extra : Natural range 0 .. 3;
    begin
        Bits := 0;
        Next := At_Position;
        Status := Truncated;

        if not In_Span (At_Position, Within) then
            return;
        end if;

        Lead := Data (At_Position);
        Extra := Natural (Lead / 64);

        if Extra > Within.Last - At_Position then
            return;
        end if;

        if Extra = 0 then
            Bits := Natural (Lead mod 64);
        else
            Bits := Natural (Lead mod 16) + Natural (Data (At_Position + 1)) * 16;

            if Extra >= 2 then
                Bits := Bits + Natural (Data (At_Position + 2)) * 4_096;
            end if;

            if Extra = 3 then
                Bits := Bits + Natural (Data (At_Position + 3)) * 1_048_576;
            end if;
        end if;

        Next := At_Position + Extra + 1;
        Status := Read;
    end Read_Field_Bits;

    procedure Read_Name
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Path        : out Name_Path;
         Next        : out Cursor;
         Status      : out Read_Status)
    is
        Position : Cursor := At_Position;
        Lead     : Byte;
        Count    : Segment_Count;
        First    : Cursor;
    begin
        Path := (others => <>);
        Next := At_Position;
        Status := Truncated;

        if not In_Span (Position, Within) then
            return;
        end if;

        --  Prefix: one root character, or any number of parent prefixes.
        if Data (Position) = Root_Char then
            Path.Absolute := True;
            Position := Position + 1;
        else
            for Up in 1 .. Max_Ups + 1 loop
                pragma Loop_Invariant (Path.Ups = Up - 1 and then Position = At_Position + (Up - 1));
                pragma Loop_Invariant (Position <= Within.Last + 1);

                exit when Position > Within.Last or else Data (Position) /= Parent_Char;

                if Up > Max_Ups then
                    Status := Malformed;
                    return;
                end if;

                Path.Ups := Up;
                Position := Position + 1;
            end loop;
        end if;

        if not In_Span (Position, Within) then
            return;
        end if;

        Lead := Data (Position);

        if Lead = Null_Name then
            Count := 0;
            First := Position + 1;
        elsif Lead = Dual_Name_Prefix then
            Count := 2;
            First := Position + 1;
        elsif Lead = Multi_Name_Prefix then
            if Position = Within.Last then
                return;
            end if;

            Count := Segment_Count (Data (Position + 1));
            First := Position + 2;
        elsif Is_Lead_Char (Lead) then
            Count := 1;
            First := Position;
        else
            Status := Malformed;
            return;
        end if;

        --  The segments must lie in Within.
        if Count > 0 and then (First > Within.Last or else Segment_Bytes * Count > Within.Last - First + 1) then
            return;
        end if;

        if Count > 0 then
            Path.Count := Count;
            Path.Segments := First;
        end if;

        Next := First + Segment_Bytes * Count;
        Status := Read;
    end Read_Name;

    function Segment (Data : Code_Arena; Path : Name_Path; Index : Positive) return Name_Segment is
        At_Position : constant Code_Position := Path.Segments + Segment_Bytes * (Index - 1);
    begin
        return Name_Segment (Data (At_Position))
            or Name_Segment (Data (At_Position + 1)) * 16#100#
            or Name_Segment (Data (At_Position + 2)) * 16#1_0000#
            or Name_Segment (Data (At_Position + 3)) * 16#100_0000#;
    end Segment;

    procedure Read_Data
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Size        : Data_Size;
         Number      : out Word;
         Next        : out Cursor;
         Status      : out Read_Status)
    is
    begin
        Number := 0;
        Next := At_Position;
        Status := Truncated;

        if not In_Span (At_Position, Within) or else Size - 1 > Within.Last - At_Position then
            return;
        end if;

        for I in reverse 0 .. Size - 1 loop
            Number := Interfaces.Shift_Left (Number, 8) or Word (Data (At_Position + I));
        end loop;

        Number := Number and Data_Limits (Size);

        Next := At_Position + Size;
        Status := Read;
    end Read_Data;

    procedure Read_String
        (Data        : Code_Arena;
         At_Position : Cursor;
         Within      : Code_Span;
         Text        : out Code_Span;
         Next        : out Cursor;
         Status      : out Read_Status)
    is
    begin
        Text := Empty_Span;
        Next := At_Position;
        Status := Truncated;

        if not In_Span (At_Position, Within) then
            return;
        end if;

        for Position in At_Position .. Within.Last loop
            if Data (Position) = 0 then
                Text := (First => At_Position, Last => Position - 1);
                Next := Position + 1;
                Status := Read;
                return;
            elsif Data (Position) > Highest_Ascii then
                Status := Malformed;
                return;
            end if;
        end loop;
    end Read_String;

end AML.Core.Code;
