------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
package body CuBit.Channel_Rings with SPARK_Mode is

   procedure Prove_Mask_Step (Base, D, Mask : Index)
   with
     Ghost, Global => null,
     Pre  => Mask in 16#0000_0FFF# | 16#0000_1FFF# | 16#0000_3FFF# |
                     16#0000_7FFF# | 16#0000_FFFF# | 16#0001_FFFF# |
                     16#0003_FFFF# | 16#0007_FFFF# | 16#000F_FFFF#
             and then D <= Mask,
     Post => ((Base + D) and Mask) =
               (if (Base and Mask) + D <= Mask
                then (Base and Mask) + D
                else (Base and Mask) + D - (Mask + 1));

   procedure Prove_Mask_Step (Base, D, Mask : Index) is
      A : constant Index := Base and Mask;
   begin
      pragma Assert (((Base + D) and Mask) = ((A + D) and Mask));
      if A + D <= Mask then
         pragma Assert (((A + D) and Mask) = A + D);
      else
         pragma Assert (((A + D) and Mask) = A + D - (Mask + 1));
      end if;
   end Prove_Mask_Step;

   procedure Prove_Mask_Wrap (Base, Mask : Index)
   with
     Ghost, Global => null,
     Pre  => Mask in 16#0000_0FFF# | 16#0000_1FFF# | 16#0000_3FFF# |
                     16#0000_7FFF# | 16#0000_FFFF# | 16#0001_FFFF# |
                     16#0003_FFFF# | 16#0007_FFFF# | 16#000F_FFFF#,
     Post => ((Base + (Mask + 1)) and Mask) = (Base and Mask);

   procedure Prove_Mask_Wrap (Base, Mask : Index) is
      pragma Unreferenced (Base, Mask);
   begin
      null;
   end Prove_Mask_Wrap;

   procedure Lemma_Mask_Plus_One (Size : Ring_Size)
   with
     Ghost, Global => null,
     Post => Index (Size - 1) + 1 = Index (Size);

   procedure Lemma_Mask_Plus_One (Size : Ring_Size) is
   begin
      case Size is
         when 4_096     => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 8_192     => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 16_384    => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 32_768    => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 65_536    => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 131_072   => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 262_144   => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 524_288   => pragma Assert (Index (Size - 1) + 1 = Index (Size));
         when 1_048_576 => pragma Assert (Index (Size - 1) + 1 = Index (Size));
      end case;
   end Lemma_Mask_Plus_One;

   procedure Lemma_Position_Step (Base, Offset : Index; Size : Ring_Size) is
      Mask : constant Index := Index (Size - 1);
   begin
      Lemma_Mask_Plus_One (Size);
      Prove_Mask_Step (Base, Offset, Mask);
   end Lemma_Position_Step;

   procedure Lemma_Position_Distinct (I, J : Index; Size : Ring_Size) is
      Mask : constant Index := Index (Size - 1);
      D    : constant Index := J - I;
      A    : constant Index := I and Mask;
   begin
      pragma Assert (J = I + D);
      pragma Assert (D in 1 .. Mask);
      Lemma_Position_Step (I, D, Size);
      if A + D <= Mask then
         pragma Assert ((J and Mask) = A + D);
      else
         pragma Assert ((J and Mask) = A + D - Index (Size));
      end if;
      pragma Assert ((J and Mask) /= A);
      pragma Assert (Natural (J and Mask) /= Natural (A));
   end Lemma_Position_Distinct;

   procedure Lemma_Position_Wrap (Base : Index; Size : Ring_Size) is
      Mask : constant Index := Index (Size - 1);
   begin
      Lemma_Mask_Plus_One (Size);
      Prove_Mask_Wrap (Base, Mask);
   end Lemma_Position_Wrap;

   procedure Prove_Mask_To_End (Base, Mask : Index)
   with
     Ghost, Global => null,
     Pre  => Mask in 16#0000_0FFF# | 16#0000_1FFF# | 16#0000_3FFF# |
                     16#0000_7FFF# | 16#0000_FFFF# | 16#0001_FFFF# |
                     16#0003_FFFF# | 16#0007_FFFF# | 16#000F_FFFF#,
     Post => ((Base + ((Mask + 1) - (Base and Mask))) and Mask) = 0;

   procedure Prove_Mask_To_End (Base, Mask : Index) is
      pragma Unreferenced (Base, Mask);
   begin
      null;
   end Prove_Mask_To_End;

   procedure Lemma_Distance_Step (Origin : Index; N : Natural) is
      Step : constant Index := Index (N);
   begin
      pragma Assert ((Origin + Step) - Origin = Step);
      pragma Assert (Count (Step) = Count (N));
   end Lemma_Distance_Step;

   procedure Accept_Consumed
     (P : in out Producer; Value : Index; OK : out Boolean)
   is
      Freed : constant Count := Released (P, Value);
   begin
      OK := Freed <= Count (P.Fill);
      if OK then
         P.Fill := P.Fill - Natural (Freed);
      end if;
   end Accept_Consumed;

   procedure Free_Slices
     (P : Producer; First, First_Length, Second_Length : out Natural)
   is
      Free : constant Natural := Space (P);
   begin
      First := Position (P.Produced, P.Size);
      First_Length := Natural'Min (Free, P.Size - First);
      Second_Length := Free - First_Length;
   end Free_Slices;

   procedure Commit (P : in out Producer; N : Natural) is
   begin
      P.Produced := P.Produced + Index (N);
      P.Fill := P.Fill + N;
   end Commit;

   procedure Write
     (P : in out Producer; Ring : in out Bytes; Data : Bytes;
      Written : out Natural)
   is
      First, First_Length, Second_Length : Natural;
      N1, N2 : Natural;
      D : constant Integer := Data'First;
   begin
      Free_Slices (P, First, First_Length, Second_Length);
      Written := Natural'Min (Data'Length, First_Length + Second_Length);
      N1 := Natural'Min (Written, First_Length);
      N2 := Written - N1;
      if N1 > 0 then
         Ring (First .. First + N1 - 1) := Data (D .. D + (N1 - 1));
      end if;
      if N2 > 0 then
         Ring (0 .. N2 - 1) := Data (D + N1 .. D + N1 + (N2 - 1));
      end if;
      Commit (P, Written);
   end Write;

   procedure Accept_Produced
     (C : in out Consumer; Value : Index; OK : out Boolean)
   is
      Ahead : constant Count := Distance (C.Consumed, Value);
   begin
      OK := Ahead <= Count (C.Size) and then Ahead >= Count (C.Available);
      if OK then
         C.Available := Natural (Ahead);
      end if;
   end Accept_Produced;

   procedure Data_Slices
     (C : Consumer; First, First_Length, Second_Length : out Natural)
   is
      Ready : constant Natural := C.Available;
   begin
      First := Position (C.Consumed, C.Size);
      First_Length := Natural'Min (Ready, C.Size - First);
      Second_Length := Ready - First_Length;
   end Data_Slices;

   procedure Consume (C : in out Consumer; N : Natural) is
   begin
      C.Consumed := C.Consumed + Index (N);
      C.Available := C.Available - N;
   end Consume;

   procedure Consume_To_End (C : in out Consumer) is
      Mask : constant Index := Index (C.Size - 1);
      Pos  : constant Natural := Position (C.Consumed, C.Size);
      Step : constant Index := (Mask + 1) - (C.Consumed and Mask);
   begin
      Lemma_Mask_Plus_One (C.Size);
      Prove_Mask_To_End (C.Consumed, Mask);
      C.Consumed := C.Consumed + Step;
      C.Available := C.Available - (C.Size - Pos);
   end Consume_To_End;

   procedure Read
     (C : in out Consumer; Ring : Bytes; Data : in out Bytes;
      Copied : out Natural)
   is
      First, First_Length, Second_Length : Natural;
      N1, N2 : Natural;
      D : constant Integer := Data'First;
   begin
      Data_Slices (C, First, First_Length, Second_Length);
      Copied := Natural'Min (Data'Length, First_Length + Second_Length);
      N1 := Natural'Min (Copied, First_Length);
      N2 := Copied - N1;
      if N1 > 0 then
         Data (D .. D + (N1 - 1)) := Ring (First .. First + N1 - 1);
      end if;
      if N2 > 0 then
         Data (D + N1 .. D + N1 + (N2 - 1)) := Ring (0 .. N2 - 1);
      end if;
      Consume (C, Copied);
   end Read;

   procedure Lemma_Write_Read_FIFO
     (Size       : Ring_Size;
      Origin     : Index;
      Ring_In    : Bytes;
      Source     : Bytes;
      Dest_In    : Bytes;
      Byte_Index : Natural;
      Copied     : out Natural;
      Dest_Byte  : out Unsigned_8)
   is
      P       : Producer := New_Producer (Size, Origin);
      C       : Consumer := New_Consumer (Size, Origin);
      Ring    : Bytes := Ring_In;
      Dest    : Bytes := Dest_In;
      Written : Natural;
      OK      : Boolean;
   begin
      Write (P, Ring, Source, Written);
      pragma Assert_And_Cut
        (Valid (C) and then C.Size = Size and then
         C.Consumed = Origin and then C.Available = 0 and then
         P.Produced = Origin + Index (Written) and then
         Written = Natural'Min (Source'Length, Size) and then
         Written <= Size and then
         Ring'First = 0 and then Ring'Last = Size - 1 and then
         Dest'First = Dest_In'First and then Dest'Last = Dest_In'Last and then
         Dest (Dest'First + Byte_Index) = Dest_In (Dest_In'First + Byte_Index) and then
         (if Byte_Index < Written then
            Ring (Wrapped_Position (Position (Origin, Size), Byte_Index, Size)) =
              Source (Source'First + Byte_Index)));
      Lemma_Distance_Step (Origin, Written);
      pragma Assert (P.Produced - C.Consumed = Index (Written));
      pragma Assert (Distance (C.Consumed, P.Produced) = Count (Written));
      pragma Assert (Count (Written) <= Count (C.Size));
      Accept_Produced (C, P.Produced, OK);
      pragma Assert (OK);
      pragma Assert_And_Cut
        (Valid (C) and then C.Size = Size and then
         C.Consumed = Origin and then C.Available = Written and then
         Written = Natural'Min (Source'Length, Size) and then
         Ring'First = 0 and then Ring'Last = Size - 1 and then
         Dest'First = Dest_In'First and then Dest'Last = Dest_In'Last and then
         Dest (Dest'First + Byte_Index) = Dest_In (Dest_In'First + Byte_Index) and then
         (if Byte_Index < Written then
            Ring (Wrapped_Position (Position (Origin, Size), Byte_Index, Size)) =
              Source (Source'First + Byte_Index)));
      Read (C, Ring, Dest, Copied);
      pragma Assert (Valid (C));
      Dest_Byte := Dest (Dest'First + Byte_Index);
   end Lemma_Write_Read_FIFO;

end CuBit.Channel_Rings;
