pragma Ada_2022;
with Interfaces; use Interfaces;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Barriers;
package body Compositor_Stream_Copy with SPARK_Mode => Off is
   Line : constant := 64;

   --  4-byte-aligned 64-bit word wrapper so GCC never emits aligned 16-byte
   --  loads/stores against unaligned source/target pixel offsets.
   type U64_Pixel_Pair is record
      Val : Unsigned_64;
   end record with Pack, Size => 64, Alignment => 4;

   --  Ordinary stores for the unaligned edges of a row.
   procedure Copy_Words (Target, Source : System.Address; Words : Natural) is
      type Words_Array is array (1 .. Words) of Unsigned_32;
      --  SEC-025: own T is only written (the lent scanout buffer, never read
      --  back here); S is Desktop's private compose buffer, no peer maps it.
      T : Words_Array with Import, Address => Target;
      --  SEC-025: own (Desktop's private compose buffer).
      S : constant Words_Array with Import, Address => Source;
   begin
      T := S;
   end Copy_Words;

   --  Chunks of 64 bytes via 64-bit word copies.
   procedure Stream_Chunks (Target, Source : System.Address; Chunks : Natural) is
      type Pair_Array is array (Natural range <>) of U64_Pixel_Pair;
   begin
      if Chunks = 0 then return; end if;
      declare
         Total : constant Natural := Chunks * 8;
         T : Pair_Array (0 .. Total - 1) with Import, Address => Target;
         S : constant Pair_Array (0 .. Total - 1) with Import, Address => Source;
         I : Natural := 0;
      begin
         while I < Total loop
            T (I)     := S (I);
            T (I + 1) := S (I + 1);
            T (I + 2) := S (I + 2);
            T (I + 3) := S (I + 3);
            T (I + 4) := S (I + 4);
            T (I + 5) := S (I + 5);
            T (I + 6) := S (I + 6);
            T (I + 7) := S (I + 7);
            I := I + 8;
         end loop;
      end;
   end Stream_Chunks;

   procedure Copy_Box
     (Target : System.Address; Target_Pitch : Natural;
      Source : System.Address; Source_Pitch : Natural;
      X, Y, Width, Height : Natural)
   is
   begin
      if Width = 0 or else Height = 0 then return; end if;
      for Row in Y .. Y + Height - 1 loop
         declare
            T : constant System.Address := Target + Storage_Offset (Row * Target_Pitch + X * 4);
            S : constant System.Address := Source + Storage_Offset (Row * Source_Pitch + X * 4);
            Bytes : constant Natural := Width * 4;
            --  Words until T is 16-byte aligned (pixels are 4-byte aligned).
            Head : constant Natural :=
              Natural'Min (Width, Natural ((16 - To_Integer (T) mod 16) mod 16) / 4);
            Chunks : constant Natural := (Bytes - Head * 4) / Line;
            Tail : constant Natural := (Bytes - Head * 4 - Chunks * Line) / 4;
         begin
            Copy_Words (T, S, Head);
            Stream_Chunks (T + Storage_Offset (Head * 4), S + Storage_Offset (Head * 4), Chunks);
            Copy_Words (T + Storage_Offset (Head * 4 + Chunks * Line),
                        S + Storage_Offset (Head * 4 + Chunks * Line), Tail);
         end;
      end loop;
   end Copy_Box;

   procedure Fence is
   begin
      CuBit.Barriers.Write_Barrier;
   end Fence;
end Compositor_Stream_Copy;
