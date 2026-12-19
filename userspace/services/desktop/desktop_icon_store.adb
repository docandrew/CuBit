with CuBit.CVIF;
with Desktop_Icon_Store.Atlas_Memory;
package body Desktop_Icon_Store with SPARK_Mode,
  Refined_State => (State => (Phase_Now, Pack_Buf, Pack_Len, Overflowed, Starved, Desktop_Icon_Store.Atlas_Memory.Block))
is
   package CV     renames CuBit.CVIF;
   package Memory renames Desktop_Icon_Store.Atlas_Memory;
   use type CC.Decode_Status;

   Phase_Now  : Status  := Not_Loaded;
   Pack_Buf   : CC.Byte_Array (0 .. Max_Pack_File_Bytes - 1) := [others => 0];
   Pack_Len   : Natural := 0;
   Overflowed : Boolean := False;
   Starved    : Boolean := False;

   function Current return Status is (Phase_Now) with Refined_Global => Phase_Now;

   function Pixel (Icon : Desktop_Icons.Icon_ID; Edge : Edge_Index; X, Y : Coordinate)
     return Interfaces.Unsigned_32 is
     (if Phase_Now = Loaded
      then Memory.Read
        ((Desktop_Icons.Icon_ID'Pos (Icon) * Desktop_Icons.Edges (Edge) + Y) * Atlas_Width +
         Desktop_Icons.Columns (Edge) + X)
      else Fallback (Desktop_Icons.Edges (Edge), X, Y))
     with Refined_Global => (Phase_Now, Memory.Block);

   procedure Begin_Load is
      Reserved : Boolean;
   begin
      Memory.Reserve (Reserved);
      Pack_Len := 0;
      Overflowed := False;
      Starved := not Reserved;
      Phase_Now := (if Reserved then Loading else Unavailable);
   end Begin_Load;

   procedure Feed (Input : CuBit.QOI.Byte_Array) is
   begin
      if Overflowed or else not Memory.Reserved then
         return;
      end if;
      if Input'Length > Max_Pack_File_Bytes - Pack_Len then
         Overflowed := True;
         return;
      end if;
      for I in Input'Range loop
         pragma Loop_Invariant (Pack_Len <= Max_Pack_File_Bytes);
         if Pack_Len < Max_Pack_File_Bytes then
            Pack_Buf (Pack_Len) := Input (I);
            Pack_Len := Pack_Len + 1;
         end if;
      end loop;
   end Feed;

   function Wants_More return Boolean is
     (not Overflowed and then Memory.Reserved)
     with Refined_Global => (Input => (Overflowed, Memory.Block), Proof_In => Phase_Now);

   procedure End_Load (Read_Failed : Boolean; Result : out Load_Result) is
      Pack     : CC.Pack_View;
      St       : CC.Decode_Status;
      Prog     : CV.Icon_Program;
      Found    : Boolean;
      Idx      : CC.Pack_Icon_Count;
      Flat     : CV.Flat_Pixels (0 .. Desktop_Icons.MAX_EDGE * Desktop_Icons.MAX_EDGE - 1) :=
        [others => 0];
   begin
      Result := (No_Memory => Starved, others => <>);
      if not Memory.Reserved or else Starved then
         Phase_Now := Unavailable;
         return;
      end if;
      if Overflowed then
         Result.Error := CC.Too_Large;
         Phase_Now := Unavailable;
         return;
      end if;
      if Read_Failed or else Pack_Len = 0 then
         Result.Error := CC.Too_Small;
         Phase_Now := Unavailable;
         return;
      end if;

      CC.Inspect_Pack (Pack_Buf (0 .. Pack_Len - 1), Pack, St);
      if St /= CC.OK or else not Pack.Valid then
         Result.Error := St;
         Phase_Now := Unavailable;
         return;
      end if;

      Result.Icon_Count := Pack.Icon_Count;

      for Icon in Desktop_Icons.Icon_ID loop
         pragma Loop_Invariant (Memory.Reserved);
         CC.Find_Pack_Icon_By_Name
           (Pack_Buf (0 .. Pack_Len - 1), Pack, Desktop_Icons.Pack_Name_Of (Icon), Found, Idx);
         if not Found or else Idx = 0 then
            Result.Missing_Icon := True;
            Result.Error := CC.Bad_Pack_Name;
            Phase_Now := Unavailable;
            return;
         end if;
         CC.Decode_Pack_Icon (Pack_Buf (0 .. Pack_Len - 1), Pack, Idx, Prog, St);
         if St /= CC.OK then
            Result.Error := St;
            Phase_Now := Unavailable;
            return;
         end if;
         for E in Edge_Index loop
            pragma Loop_Invariant (Memory.Reserved);
            declare
               Edge : constant Positive := Desktop_Icons.Edges (E);
               Col  : constant Natural  := Desktop_Icons.Columns (E);
               Base : constant Natural  := Desktop_Icons.Icon_ID'Pos (Icon) * Edge;
            begin
               CV.Rasterize_Flat (Prog, Edge, Flat (0 .. Edge * Edge - 1));
               for Y in 0 .. Edge - 1 loop
                  pragma Loop_Invariant (Memory.Reserved);
                  for X in 0 .. Edge - 1 loop
                     pragma Loop_Invariant (Memory.Reserved);
                     Memory.Write
                       ((Base + Y) * Atlas_Width + Col + X,
                        Flat (Y * Edge + X));
                  end loop;
               end loop;
            end;
         end loop;
      end loop;

      Result.Loaded := True;
      Result.Error := CC.OK;
      Phase_Now := Loaded;
   end End_Load;
end Desktop_Icon_Store;
