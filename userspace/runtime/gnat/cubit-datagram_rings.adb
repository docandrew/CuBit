------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body CuBit.Datagram_Rings with SPARK_Mode is

   procedure Write_Header
     (Ring : in out Bytes; At_Position : Natural; Length, Kind : Natural)
   with
     Pre  => Ring'First = 0 and then At_Position < Natural'Last - 3 and then
             At_Position + 3 <= Ring'Last and then
             Length <= Maximum_Payload and then Kind <= 1,
     Post => Ring'First = Ring'Old'First and then Ring'Last = Ring'Old'Last and then
             Header_Length_At (Ring, At_Position) = Length and then
             Header_Kind_At (Ring, At_Position) = Kind and then
             (for all Pos in Ring'Range =>
                (if Pos not in At_Position .. At_Position + 3
                 then Ring (Pos) = Ring'Old (Pos)));

   procedure Write_Header
     (Ring : in out Bytes; At_Position : Natural; Length, Kind : Natural)
   is
      Lo : constant Natural := Length mod 256;
      Hi : constant Natural := Length / 256;
   begin
      Ring (At_Position) := Unsigned_8 (Lo);
      Ring (At_Position + 1) := Unsigned_8 (Hi);
      Ring (At_Position + 2) := Unsigned_8 (Kind);
      Ring (At_Position + 3) := 0;
      pragma Assert (Natural (Ring (At_Position)) = Lo);
      pragma Assert (Natural (Ring (At_Position + 1)) = Hi);
      pragma Assert (Lo + 256 * Hi = Length);
   end Write_Header;

   procedure Put
     (P : in out Producer; Ring : in out Bytes; Data : Bytes;
      Result : out Put_Result)
   is
      Needed : constant Positive := Record_Bytes (Data'Length);
      First, L1, L2 : Natural;
      Tail : Natural;     --  bytes padded at the end, if any
      Start : Natural;    --  where the record goes
   begin
      if Needed > P.Size then
         Result := Too_Large;
         return;
      end if;
      Free_Slices (P, First, L1, L2);
      if First mod 4 /= 0 then
         Result := No_Room;   --  not reached: we only commit multiples of 4
         return;
      end if;
      if L1 >= Needed then
         Tail := 0;
         Start := First;
      elsif L1 + L2 = Space (P) and then L1 = P.Size - First and then
        L2 >= Needed and then L1 >= Header_Bytes
      then
         --  Pad the end; the record starts the ring.
         Tail := L1;
         Start := 0;
      else
         Result := No_Room;
         return;
      end if;
      declare
         Pad_B0, Pad_B1, Pad_B2 : Unsigned_8 := 0 with Ghost;
      begin
         if Tail > 0 then
            Write_Header (Ring, First, Tail - Header_Bytes, Kind_Pad);
            Pad_B0 := Ring (First);
            Pad_B1 := Ring (First + 1);
            Pad_B2 := Ring (First + 2);
         end if;
         Write_Header (Ring, Start, Data'Length, Kind_Data);
         declare
            Hdr_B0 : constant Unsigned_8 := Ring (Start) with Ghost;
            Hdr_B1 : constant Unsigned_8 := Ring (Start + 1) with Ghost;
            Hdr_B2 : constant Unsigned_8 := Ring (Start + 2) with Ghost;
         begin
            if Data'Length > 0 then
               Ring (Start + Header_Bytes ..
                     Start + Header_Bytes + Data'Length - 1) := Data;
            end if;
            pragma Assert (Ring (Start) = Hdr_B0);
            pragma Assert (Ring (Start + 1) = Hdr_B1);
            pragma Assert (Ring (Start + 2) = Hdr_B2);
            pragma Assert (Header_Length_At (Ring, Start) = Data'Length);
            pragma Assert (Header_Kind_At (Ring, Start) = Kind_Data);
            if Tail > 0 then
               pragma Assert (Ring (First) = Pad_B0);
               pragma Assert (Ring (First + 1) = Pad_B1);
               pragma Assert (Ring (First + 2) = Pad_B2);
               pragma Assert (Header_Length_At (Ring, First) = Tail - Header_Bytes);
               pragma Assert (Header_Kind_At (Ring, First) = Kind_Pad);
            end if;
         end;
      end;
      Commit (P, Tail + Needed);
      Result := Put;
   end Put;

   procedure Take
     (C : in out Consumer; Ring : Bytes; Into : in out Bytes;
      Length : out Natural; Truncated : out Boolean;
      Result : out Take_Result)
   is
      First, L1, L2 : Natural;
      Header_Length, Kind, Needed : Natural;
      D : constant Integer := Into'First;
      Init_Pos : Natural with Ghost;
   begin
      Length := 0;
      Truncated := False;
      Data_Slices (C, First, L1, L2);
      Init_Pos := First;
      if L1 = 0 then
         Result := Empty;
         return;
      elsif L1 < Header_Bytes or else First mod 4 /= 0 then
         Result := Malformed;   --  a partial or misaligned record
         return;
      end if;
      Header_Length :=
        Natural (Ring (First)) + 256 * Natural (Ring (First + 1));
      Kind := Natural (Ring (First + 2));
      if Kind = Kind_Pad then
         --  A pad runs exactly to the end of the ring; at most one pad precedes
         --  a data record at offset 0.
         if Header_Length + Header_Bytes /= C.Size - First or else
           L1 /= C.Size - First
         then
            Result := Malformed;
            return;
         end if;
         Consume_To_End (C);
         Data_Slices (C, First, L1, L2);
         if L1 = 0 then
            Result := Empty;
            return;
         elsif L1 < Header_Bytes then
            Result := Malformed;
            return;
         end if;
         Header_Length :=
           Natural (Ring (First)) + 256 * Natural (Ring (First + 1));
         Kind := Natural (Ring (First + 2));
         if Kind /= Kind_Data then
            Result := Malformed;
            return;
         end if;
      elsif Kind /= Kind_Data then
         Result := Malformed;
         return;
      end if;
      Needed := Record_Bytes (Header_Length);
      if Needed > L1 then
         Result := Malformed;
         return;
      end if;
      Length := Natural'Min (Header_Length, Into'Length);
      Truncated := Header_Length > Into'Length;
      if Length > 0 then
         Into (D .. D + Length - 1) :=
           Ring (First + Header_Bytes ..
                 First + Header_Bytes + Length - 1);
      end if;
      pragma Assert
        (for all K in 0 .. Length - 1 =>
           Into (Into'First + K) = Ring (First + Header_Bytes + K));
      pragma Assert
        (if Header_Kind_At (Ring, Init_Pos) = Kind_Data
         then First = Init_Pos
         else First = 0);
      pragma Assert
        (if Header_Kind_At (Ring, Init_Pos) = Kind_Data then
           (for all K in 0 .. Length - 1 =>
              Into (Into'First + K) = Ring (Init_Pos + Header_Bytes + K)));
      pragma Assert
        (if Header_Kind_At (Ring, Init_Pos) = Kind_Pad then
           (for all K in 0 .. Length - 1 =>
              Into (Into'First + K) = Ring (Header_Bytes + K)));
      Consume (C, Needed);
      Result := Taken;
   end Take;

   procedure Reserve
     (P : Producer; Ring : in out Bytes; Length : Payload_Length;
      Item : out Reservation; Result : out Put_Result)
   is
      Needed : constant Positive := Record_Bytes (Length);
      First, L1, L2 : Natural;
      Tail : Natural;     --  bytes padded at the end, if any
      Start : Natural;    --  where the record goes
   begin
      Item := (others => <>);
      if Needed > P.Size then
         Result := Too_Large;
         return;
      end if;
      Free_Slices (P, First, L1, L2);
      if First mod 4 /= 0 then
         Result := No_Room;   --  not reached: records are multiples of 4
         return;
      end if;
      if L1 >= Needed then
         Tail := 0;
         Start := First;
      elsif L1 + L2 = Space (P) and then L1 = P.Size - First and then
        L2 >= Needed and then L1 >= Header_Bytes
      then
         Tail := L1;
         Start := 0;
      else
         Result := No_Room;
         return;
      end if;
      if Tail > 0 then
         Write_Header (Ring, First, Tail - Header_Bytes, Kind_Pad);
      end if;
      Write_Header (Ring, Start, Length, Kind_Data);
      Item := (Payload_At => Start + Header_Bytes, Length => Length, Bytes => Tail + Needed);
      Result := Put;
   end Reserve;

   procedure Publish (P : in out Producer; Item : Reservation) is
   begin
      Commit (P, Item.Bytes);
   end Publish;

   procedure Peek
     (C : in out Consumer; Ring : Bytes; Item : out Record_View;
      Result : out Take_Result)
   is
      First, L1, L2 : Natural;
      Header_Length, Kind, Needed : Natural;
   begin
      Item := (others => <>);
      --  At most one pad before a record.
      for Pass in 1 .. 2 loop
         pragma Loop_Invariant (Valid (C) and then C.Size = C'Loop_Entry.Size);
         Data_Slices (C, First, L1, L2);
         if L1 = 0 then
            Result := Empty;
            return;
         elsif L1 < Header_Bytes or else First mod 4 /= 0 then
            Result := Malformed;
            return;
         end if;
         Header_Length := Natural (Ring (First)) + 256 * Natural (Ring (First + 1));
         Kind := Natural (Ring (First + 2));
         if Kind = Kind_Pad then
            if Header_Length + Header_Bytes /= C.Size - First or else
              L1 /= C.Size - First or else Pass = 2
            then
               Result := Malformed;
               return;
            end if;
            Consume (C, L1);
         elsif Kind = Kind_Data then
            Needed := Record_Bytes (Header_Length);
            if Needed > L1 then
               Result := Malformed;
               return;
            end if;
            Item := (Payload_At => First + Header_Bytes, Length => Header_Length, Bytes => Needed);
            Result := Taken;
            return;
         else
            Result := Malformed;
            return;
         end if;
      end loop;
      Result := Empty;
   end Peek;

   procedure Release (C : in out Consumer; Item : Record_View) is
   begin
      Consume (C, Item.Bytes);
   end Release;

   function Room_For (P : Producer; Length : Payload_Length) return Boolean is
      Needed : constant Positive := Record_Bytes (Length);
      First, L1, L2 : Natural;
   begin
      if Needed > P.Size then
         return False;
      end if;
      Free_Slices (P, First, L1, L2);
      return First mod 4 = 0 and then
        (L1 >= Needed or else
         (L1 + L2 = Space (P) and then L1 = P.Size - First and then
          L2 >= Needed and then L1 >= Header_Bytes));
   end Room_For;

   procedure Lemma_Put_Take_Intact
     (Size       : Ring_Size;
      Origin     : Index;
      Ring_In    : Bytes;
      Data       : Bytes;
      Into_In    : Bytes;
      Byte_Index : Natural;
      Length     : out Natural;
      Truncated  : out Boolean;
      Out_Byte   : out Unsigned_8)
   is
      P        : Producer := New_Producer (Size, Origin);
      C        : Consumer := New_Consumer (Size, Origin);
      Ring     : Bytes := Ring_In;
      Into     : Bytes := Into_In;
      Put_Res  : Put_Result;
      Take_Res : Take_Result;
      OK       : Boolean;
   begin
      Out_Byte := 0;
      pragma Assert (Space (P) = Size);
      pragma Assert
        (Natural'Min (Space (P), Size - Position (Origin, Size)) =
           Size - Position (Origin, Size));
      Put (P, Ring, Data, Put_Res);
      pragma Assert (Put_Res = Put);
      pragma Assert (P.Produced = Origin + Index (P.Fill));
      pragma Assert (C.Consumed = Origin);
      pragma Assert (C.Available = 0);
      pragma Assert (C.Size = Size);
      Lemma_Distance_Step (Origin, P.Fill);
      pragma Assert (Distance (C.Consumed, P.Produced) = Count (P.Fill));
      pragma Assert (Count (P.Fill) <= Count (C.Size));
      Accept_Produced (C, P.Produced, OK);
      pragma Assert (OK);
      pragma Assert (C.Available = P.Fill);
      if Size - Position (Origin, Size) >= Record_Bytes (Data'Length) then
         pragma Assert (Header_Length_At (Ring, Position (Origin, Size)) = Data'Length);
         pragma Assert_And_Cut
           (Valid (C) and then C.Size = Size and then
            C.Consumed = Origin and then
            C.Available = Record_Bytes (Data'Length) and then
            C.Available >= Header_Bytes and then
            Position (Origin, Size) mod 4 = 0 and then
            Size - Position (Origin, Size) >= Record_Bytes (Data'Length) and then
            Size - Position (Origin, Size) >= Header_Bytes and then
            Ring'First = 0 and then Ring'Last = Size - 1 and then
            Into'First = Into_In'First and then Into'Last = Into_In'Last and then
            Into'Last < Natural'Last and then
            Header_Kind_At (Ring, Position (Origin, Size)) = Kind_Data and then
            Header_Length_At (Ring, Position (Origin, Size)) = Data'Length and then
            (if Byte_Index < Data'Length then
               Ring (Position (Origin, Size) + Header_Bytes + Byte_Index) =
                 Data (Data'First + Byte_Index)));
         Take (C, Ring, Into, Length, Truncated, Take_Res);
         pragma Assert (Valid (C));
         pragma Assert (Take_Res = Taken);
         pragma Assert (Length = Natural'Min (Data'Length, Into'Length));
         pragma Assert (Truncated = (Data'Length > Into'Length));
         if Byte_Index < Length then
            pragma Assert
              (Into (Into'First + Byte_Index) =
                 Ring (Position (Origin, Size) + Header_Bytes + Byte_Index));
            pragma Assert
              (Ring (Position (Origin, Size) + Header_Bytes + Byte_Index) =
                 Data (Data'First + Byte_Index));
            Out_Byte := Into (Into'First + Byte_Index);
         end if;
      else
         pragma Assert_And_Cut
           (Valid (C) and then C.Size = Size and then
            C.Consumed = Origin and then
            C.Available = (Size - Position (Origin, Size)) + Record_Bytes (Data'Length) and then
            C.Available >= Header_Bytes and then
            Position (Origin, Size) mod 4 = 0 and then
            Size - Position (Origin, Size) >= Header_Bytes and then
            Ring'First = 0 and then Ring'Last = Size - 1 and then
            Into'First = Into_In'First and then Into'Last = Into_In'Last and then
            Into'Last < Natural'Last and then
            Header_Kind_At (Ring, Position (Origin, Size)) = Kind_Pad and then
            Header_Length_At (Ring, Position (Origin, Size)) + Header_Bytes
              = Size - Position (Origin, Size) and then
            Header_Kind_At (Ring, 0) = Kind_Data and then
            Header_Length_At (Ring, 0) = Data'Length and then
            (if Byte_Index < Data'Length then
               Ring (Header_Bytes + Byte_Index) = Data (Data'First + Byte_Index)));
         Take (C, Ring, Into, Length, Truncated, Take_Res);
         pragma Assert (Valid (C));
         pragma Assert (Take_Res = Taken);
         pragma Assert (Length = Natural'Min (Data'Length, Into'Length));
         pragma Assert (Truncated = (Data'Length > Into'Length));
         if Byte_Index < Length then
            pragma Assert
              (Into (Into'First + Byte_Index) = Ring (Header_Bytes + Byte_Index));
            pragma Assert
              (Ring (Header_Bytes + Byte_Index) = Data (Data'First + Byte_Index));
            Out_Byte := Into (Into'First + Byte_Index);
         end if;
      end if;
   end Lemma_Put_Take_Intact;

end CuBit.Datagram_Rings;
