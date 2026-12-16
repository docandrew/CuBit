------------------------------------------------------------------------------
--  CuBitOS — AArch64 ACPI MADT Type 15 (GIC ITS) & IORT DeviceID Discovery
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Virtmem;

package body Acpi_Its with SPARK_Mode => Off is

   IORT_Node_ITS_Group    : constant Unsigned_8 := 0;
   IORT_Node_Root_Complex : constant Unsigned_8 := 2;
   IORT_ID_Single_Mapping : constant Unsigned_32 := 16#0000_0001#;

   ITS_List      : ITS_Entry_Array    := [others => <>];
   Num_ITS       : Natural            := 0;

   IORT_Loaded   : Boolean            := False;
   IORT_Valid    : Boolean            := False;
   Nodes         : IORT_Node_Array    := [others => <>];
   Num_Nodes_Rec : Natural            := 0;
   Mappings      : IORT_Mapping_Array := [others => <>];
   Num_Maps_Rec  : Natural            := 0;
   RC_Map_Total  : Natural            := 0;

   function Read_U8 (Addr : Integer_Address) return Unsigned_8 is
      B : Unsigned_8 with Import, Address => To_Address (Addr);
   begin
      return B;
   end Read_U8;

   function Read_U16 (Addr : Integer_Address) return Unsigned_16 is
   begin
      return Unsigned_16 (Read_U8 (Addr))
        or Shift_Left (Unsigned_16 (Read_U8 (Addr + 1)), 8);
   end Read_U16;

   function Read_U32 (Addr : Integer_Address) return Unsigned_32 is
   begin
      return Unsigned_32 (Read_U8 (Addr))
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 1)), 8)
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 2)), 16)
        or Shift_Left (Unsigned_32 (Read_U8 (Addr + 3)), 24);
   end Read_U32;

   procedure Reset is
   begin
      ITS_List := [others => <>];
      Num_ITS := 0;
      IORT_Loaded := False;
      IORT_Valid := False;
      Nodes := [others => <>];
      Num_Nodes_Rec := 0;
      Mappings := [others => <>];
      Num_Maps_Rec := 0;
      RC_Map_Total := 0;
   end Reset;

   procedure Record_MADT_ITS
     (ITS_ID    : Unsigned_32;
      Phys_Base : Unsigned_64)
   is
      Max_Phys : constant Unsigned_64 := Unsigned_64 (Virtmem.PhysAddress'Last);
   begin
      if Phys_Base = 0
        or else (Phys_Base mod 16#1000#) /= 0
        or else Phys_Base > Max_Phys - (ITS_MMIO_Bytes - 1)
        or else Num_ITS >= Max_ITS_Controllers
      then
         return;
      end if;

      for I in 0 .. Num_ITS - 1 loop
         if ITS_List (I).ITS_ID = ITS_ID or else ITS_List (I).Phys_Base = Phys_Base then
            return;
         end if;
      end loop;

      ITS_List (Num_ITS) :=
        (Valid     => True,
         ITS_ID    => ITS_ID,
         Phys_Base => Phys_Base);
      Num_ITS := Num_ITS + 1;
   end Record_MADT_ITS;

   procedure Parse_IORT
     (Table_Addr   : System.Address;
      Table_Length : Unsigned_32)
   is
      Base       : constant Integer_Address := To_Integer (Table_Addr);
      Node_Count : Unsigned_32;
      Node_Off   : Unsigned_32;
      Pos        : Unsigned_32;
   begin
      if IORT_Loaded then
         return;
      end if;
      IORT_Loaded := True;
      IORT_Valid := False;
      Num_Nodes_Rec := 0;
      Num_Maps_Rec := 0;
      RC_Map_Total := 0;

      if Table_Length < 48 then
         return;
      end if;

      Node_Count := Read_U32 (Base + 36);
      Node_Off   := Read_U32 (Base + 40);
      if Node_Off < 48 or else Node_Off > Table_Length then
         return;
      end if;
      if Node_Count > (Table_Length - Node_Off) / 16 then
         return;
      end if;

      Pos := Node_Off;
      for N in 1 .. Node_Count loop
         exit when Pos > Table_Length - 16;
         declare
            N_Addr    : constant Integer_Address := Base + Integer_Address (Pos);
            N_Type    : constant Unsigned_8 := Read_U8 (N_Addr);
            N_Len     : constant Unsigned_32 := Unsigned_32 (Read_U16 (N_Addr + 1));
            Num_Maps  : constant Unsigned_32 := Read_U32 (N_Addr + 8);
            Map_Off   : constant Unsigned_32 := Read_U32 (N_Addr + 12);
            Rec       : IORT_Node;
         begin
            if N_Len < 16 or else N_Len > Table_Length - Pos then
               return;
            end if;

            Rec.Valid     := True;
            Rec.Offset    := Pos;
            Rec.Node_Type := N_Type;
            Rec.First_Map := Num_Maps_Rec + 1;
            Rec.Map_Count := 0;

            if N_Type = IORT_Node_ITS_Group then
               if N_Len < 20 then
                  return;
               end if;
               declare
                  ITS_Count : constant Unsigned_32 := Read_U32 (N_Addr + 16);
               begin
                  if ITS_Count = 0 or else ITS_Count > (N_Len - 20) / 4 then
                     return;
                  end if;
                  Rec.ITS_ID := Read_U32 (N_Addr + 20);
               end;
            elsif N_Type = IORT_Node_Root_Complex then
               if N_Len < 36 then
                  return;
               end if;
               Rec.Segment := Read_U32 (N_Addr + 28);
            end if;

            if Num_Maps > 0 then
               if Map_Off < 16 or else Map_Off > N_Len then
                  return;
               end if;
               if Num_Maps > (N_Len - Map_Off) / 20 then
                  return;
               end if;
               if N_Type = IORT_Node_Root_Complex and then Map_Off < 36 then
                  return;
               end if;

               for M in 0 .. Num_Maps - 1 loop
                  declare
                     M_Addr   : constant Integer_Address :=
                       N_Addr + Integer_Address (Map_Off + M * 20);
                     In_Base  : constant Unsigned_32 := Read_U32 (M_Addr);
                     ID_Cnt   : constant Unsigned_32 := Read_U32 (M_Addr + 4);
                     Out_Base : constant Unsigned_32 := Read_U32 (M_Addr + 8);
                     Out_Ref  : constant Unsigned_32 := Read_U32 (M_Addr + 12);
                     Flags    : constant Unsigned_32 := Read_U32 (M_Addr + 16);
                     Single   : constant Boolean := (Flags and IORT_ID_Single_Mapping) /= 0;
                  begin
                     if Out_Ref < Node_Off or else Out_Ref > Table_Length - 16 then
                        return;
                     end if;
                     if not Single and then In_Base > Unsigned_32'Last - ID_Cnt then
                        return;
                     end if;
                     if not Single and then Out_Base > Unsigned_32'Last - ID_Cnt then
                        return;
                     end if;
                     if Num_Maps_Rec < Max_IORT_Mappings then
                        Num_Maps_Rec := Num_Maps_Rec + 1;
                        Mappings (Num_Maps_Rec) :=
                          (Input_Base     => In_Base,
                           ID_Count       => ID_Cnt,
                           Output_Base    => Out_Base,
                           Output_Ref     => Out_Ref,
                           Single_Mapping => Single);
                        Rec.Map_Count := Rec.Map_Count + 1;
                        if N_Type = IORT_Node_Root_Complex then
                           RC_Map_Total := RC_Map_Total + 1;
                        end if;
                     end if;
                  end;
               end loop;
            end if;

            if Num_Nodes_Rec < Max_IORT_Nodes then
               Num_Nodes_Rec := Num_Nodes_Rec + 1;
               Nodes (Num_Nodes_Rec) := Rec;
            end if;

            Pos := Pos + N_Len;
         end;
      end loop;

      IORT_Valid := Num_Nodes_Rec > 0;
   end Parse_IORT;

   function Present return Boolean is (Num_ITS > 0);
   function IORT_Present return Boolean is (IORT_Valid);
   function ITS_Count return Natural is (Num_ITS);

   function ITS_Phys_Base (Index : Natural := 0) return Unsigned_64 is
   begin
      if Index < Num_ITS then
         return ITS_List (Index).Phys_Base;
      end if;
      return 0;
   end ITS_Phys_Base;

   function ITS_ID (Index : Natural := 0) return Unsigned_32 is
   begin
      if Index < Num_ITS then
         return ITS_List (Index).ITS_ID;
      end if;
      return 0;
   end ITS_ID;

   function RC_Mapping_Count return Natural is (RC_Map_Total);

   function Find_Node_By_Offset (Offset : Unsigned_32) return Natural is
   begin
      for I in 1 .. Num_Nodes_Rec loop
         if Nodes (I).Valid and then Nodes (I).Offset = Offset then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Node_By_Offset;

   function Find_ITS_Index (Target_ITS_ID : Unsigned_32) return Integer is
   begin
      for I in 0 .. Num_ITS - 1 loop
         if ITS_List (I).Valid and then ITS_List (I).ITS_ID = Target_ITS_ID then
            return I;
         end if;
      end loop;
      return -1;
   end Find_ITS_Index;

   procedure Map_PCI_Requester
     (Segment       : Unsigned_16;
      Requester_ID  : Unsigned_16;
      Out_ITS_ID    : out Unsigned_32;
      Out_Device_ID : out Unsigned_32;
      Mapped        : out Boolean)
   is
      Curr_Node : Natural := 0;
      Curr_ID   : Unsigned_32 := Unsigned_32 (Requester_ID);
   begin
      Out_ITS_ID := 0;
      Out_Device_ID := 0;
      Mapped := False;

      if Num_ITS = 0 then
         return;
      end if;

      if not IORT_Loaded then
         --  Firmware supplied MADT Type 15 without IORT: identity fallback on ITS 0.
         if Segment = 0 then
            Out_ITS_ID := ITS_List (0).ITS_ID;
            Out_Device_ID := Unsigned_32 (Requester_ID);
            Mapped := True;
         end if;
         return;
      end if;

      if not IORT_Valid then
         return;
      end if;

      for I in 1 .. Num_Nodes_Rec loop
         if Nodes (I).Valid
           and then Nodes (I).Node_Type = IORT_Node_Root_Complex
           and then Nodes (I).Segment = Unsigned_32 (Segment)
         then
            Curr_Node := I;
            exit;
         end if;
      end loop;

      if Curr_Node = 0 then
         return;
      end if;

      for Hop in 1 .. 8 loop
         declare
            Node    : constant IORT_Node := Nodes (Curr_Node);
            Matched : Boolean := False;
            Next_ID : Unsigned_32 := 0;
            Ref_Off : Unsigned_32 := 0;
            Target  : Natural := 0;
         begin
            if Node.Map_Count = 0 then
               return;
            end if;

            for M in Node.First_Map .. Node.First_Map + Node.Map_Count - 1 loop
               exit when M > Num_Maps_Rec;
               declare
                  Map : constant IORT_Mapping := Mappings (M);
               begin
                  if Map.Single_Mapping then
                     Next_ID := Map.Output_Base;
                     Ref_Off := Map.Output_Ref;
                     Matched := True;
                     exit;
                  elsif Curr_ID >= Map.Input_Base
                    and then Curr_ID - Map.Input_Base <= Map.ID_Count
                  then
                     Next_ID := Map.Output_Base + (Curr_ID - Map.Input_Base);
                     Ref_Off := Map.Output_Ref;
                     Matched := True;
                     exit;
                  end if;
               end;
            end loop;

            if not Matched then
               return;
            end if;

            Target := Find_Node_By_Offset (Ref_Off);
            if Target = 0 then
               return;
            end if;

            if Nodes (Target).Node_Type = IORT_Node_ITS_Group then
               if Find_ITS_Index (Nodes (Target).ITS_ID) >= 0 then
                  Out_ITS_ID := Nodes (Target).ITS_ID;
                  Out_Device_ID := Next_ID;
                  Mapped := True;
               end if;
               return;
            end if;

            Curr_Node := Target;
            Curr_ID := Next_ID;
         end;
      end loop;
   end Map_PCI_Requester;

   procedure Export_Facts (Dest : out ITS_Facts) is
   begin
      Dest.ITS_List      := ITS_List;
      Dest.Num_ITS       := Num_ITS;
      Dest.IORT_Loaded   := IORT_Loaded;
      Dest.IORT_Valid    := IORT_Valid;
      Dest.Nodes         := Nodes;
      Dest.Num_Nodes_Rec := Num_Nodes_Rec;
      Dest.Mappings      := Mappings;
      Dest.Num_Maps_Rec  := Num_Maps_Rec;
      Dest.RC_Map_Total  := RC_Map_Total;
   end Export_Facts;

   procedure Adopt_Facts (Saved : ITS_Facts) is
   begin
      ITS_List      := Saved.ITS_List;
      Num_ITS       := Saved.Num_ITS;
      IORT_Loaded   := Saved.IORT_Loaded;
      IORT_Valid    := Saved.IORT_Valid;
      Nodes         := Saved.Nodes;
      Num_Nodes_Rec := Saved.Num_Nodes_Rec;
      Mappings      := Saved.Mappings;
      Num_Maps_Rec  := Saved.Num_Maps_Rec;
      RC_Map_Total  := Saved.RC_Map_Total;
   end Adopt_Facts;

end Acpi_Its;
