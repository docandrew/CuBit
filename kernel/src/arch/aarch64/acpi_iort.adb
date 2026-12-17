-------------------------------------------------------------------------------
-- CuBitOS — AArch64 ACPI IORT (I/O Remapping Table) Discovery
-- Copyright (C) 2026 Jon Andrew
-------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with TextIO; use TextIO;
with Virtmem;

package body ACPI_IORT with SPARK_Mode => Off is

   IORT_Header_Min_Bytes  : constant Unsigned_32 := 48;
   Node_Header_Min_Bytes  : constant Unsigned_32 := 16;
   ID_Mapping_Bytes       : constant Unsigned_32 := 20;

   IORT_Node_PCI_RC       : constant Unsigned_8 := 2;
   IORT_Node_SMMUv3       : constant Unsigned_8 := 4;

   PCI_RC_Min_Bytes       : constant Unsigned_32 := 32;
   SMMUv3_Min_Bytes       : constant Unsigned_32 := 60;

   SMMUv3_Flag_COHACC     : constant Unsigned_32 := 16#0000_0001#;
   Mapping_Flag_Single    : constant Unsigned_32 := 16#0000_0001#;

   Facts : IORT_Facts;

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

   function Read_U64 (Addr : Integer_Address) return Unsigned_64 is
   begin
      return Unsigned_64 (Read_U32 (Addr))
        or Shift_Left (Unsigned_64 (Read_U32 (Addr + 4)), 32);
   end Read_U64;

   procedure Reset is
   begin
      Facts := (others => <>);
   end Reset;

   procedure Reject (Reason : String) is
   begin
      Facts := (Status => IORT_Rejected, others => <>);
      println ("IORT: rejected (" & Reason & ")");
   end Reject;

   function Find_Unit_By_Offset (Table_Off : Unsigned_32) return Natural is
   begin
      for U in 1 .. Facts.Unit_Count loop
         if Facts.Units (U).Present and then Facts.Units (U).Table_Offset = Table_Off then
            return U;
         end if;
      end loop;
      return 0;
   end Find_Unit_By_Offset;

   procedure Parse
     (Table_Addr   : System.Address;
      Table_Length : Unsigned_32)
   is
      use type System.Address;
      Base_Int    : Integer_Address;
      Node_Count  : Unsigned_32;
      Node_Offset : Unsigned_32;
      Offset      : Unsigned_32;
      Max_Phys    : constant Unsigned_64 := Unsigned_64 (Virtmem.PhysAddress'Last);
   begin
      if Facts.Status /= IORT_Absent then
         return;
      end if;

      if Table_Addr = System.Null_Address or else Table_Length < IORT_Header_Min_Bytes then
         Reject ("header shorter than 48 bytes");
         return;
      end if;

      Base_Int := To_Integer (Table_Addr);
      Node_Count  := Read_U32 (Base_Int + 36);
      Node_Offset := Read_U32 (Base_Int + 40);

      if Node_Count = 0 then
         Facts.Status := IORT_Accepted;
         return;
      end if;

      if Node_Offset < IORT_Header_Min_Bytes or else Node_Offset >= Table_Length then
         Reject ("invalid node array offset");
         return;
      end if;

      --  Pass 1: validate node chain and discover all SMMUv3 nodes (Type 4).
      Offset := Node_Offset;
      for N in 1 .. Node_Count loop
         exit when Offset = Table_Length;
         if Table_Length - Offset < Node_Header_Min_Bytes then
            Reject ("truncated node header");
            return;
         end if;

         declare
            Node_Base : constant Integer_Address := Base_Int + Integer_Address (Offset);
            Node_Type : constant Unsigned_8 := Read_U8 (Node_Base);
            Node_Len  : constant Unsigned_16 := Read_U16 (Node_Base + 1);
            Num_Maps  : constant Unsigned_32 := Read_U32 (Node_Base + 8);
            Maps_Off  : constant Unsigned_32 := Read_U32 (Node_Base + 12);
         begin
            if Unsigned_32 (Node_Len) < Node_Header_Min_Bytes
              or else Unsigned_32 (Node_Len) > Table_Length - Offset
            then
               Reject ("invalid node length");
               return;
            end if;

            if Num_Maps > 0 then
               if Maps_Off < Node_Header_Min_Bytes
                 or else Maps_Off > Unsigned_32 (Node_Len)
                 or else Num_Maps > (Unsigned_32 (Node_Len) - Maps_Off) / ID_Mapping_Bytes
               then
                  Reject ("ID mappings exceed node bounds");
                  return;
               end if;
            end if;

            if Node_Type = IORT_Node_SMMUv3 then
               if Unsigned_32 (Node_Len) < SMMUv3_Min_Bytes then
                  Reject ("SMMUv3 node shorter than 60 bytes");
                  return;
               end if;
               if Num_Maps > 0 and then Maps_Off < SMMUv3_Min_Bytes then
                  Reject ("SMMUv3 ID mappings overlap fixed header");
                  return;
               end if;

               declare
                  MMIO_Base : constant Unsigned_64 := Read_U64 (Node_Base + 16);
                  Flags     : constant Unsigned_32 := Read_U32 (Node_Base + 24);
               begin
                  if MMIO_Base = 0
                    or else (MMIO_Base mod Unsigned_64 (Virtmem.PAGE_SIZE)) /= 0
                    or else MMIO_Base > Max_Phys - (SMMU_MMIO_Bytes - 1)
                  then
                     Reject ("invalid SMMUv3 MMIO base");
                     return;
                  end if;

                  if Facts.Unit_Count >= Maximum_SMMU_Units then
                     Reject ("too many SMMUv3 nodes");
                     return;
                  end if;

                  Facts.Unit_Count := Facts.Unit_Count + 1;
                  Facts.Units (Facts.Unit_Count) :=
                    (Present      => True,
                     Table_Offset => Offset,
                     MMIO_Base    => MMIO_Base,
                     Flags        => Flags,
                     Coherent     => (Flags and SMMUv3_Flag_COHACC) /= 0,
                     Model        => Read_U32 (Node_Base + 40),
                     Event_GSIV   => Read_U32 (Node_Base + 44),
                     PRI_GSIV     => Read_U32 (Node_Base + 48),
                     GError_GSIV  => Read_U32 (Node_Base + 52),
                     Sync_GSIV    => Read_U32 (Node_Base + 56),
                     Segment      => 0);
               end;
            end if;

            Offset := Offset + Unsigned_32 (Node_Len);
         end;

         if N < Node_Count and then Offset >= Table_Length then
            Reject ("node count exceeds table length");
            return;
         end if;
      end loop;

      --  Pass 2: collect PCI Root Complex (Type 2) -> SMMUv3 StreamID mappings.
      Offset := Node_Offset;
      for N in 1 .. Node_Count loop
         exit when Offset = Table_Length;
         declare
            Node_Base : constant Integer_Address := Base_Int + Integer_Address (Offset);
            Node_Type : constant Unsigned_8 := Read_U8 (Node_Base);
            Node_Len  : constant Unsigned_16 := Read_U16 (Node_Base + 1);
            Num_Maps  : constant Unsigned_32 := Read_U32 (Node_Base + 8);
            Maps_Off  : constant Unsigned_32 := Read_U32 (Node_Base + 12);
         begin
            if Node_Type = IORT_Node_PCI_RC then
               if Unsigned_32 (Node_Len) < PCI_RC_Min_Bytes then
                  Reject ("PCI RC node shorter than 32 bytes");
                  return;
               end if;
               if Num_Maps > 0 and then Maps_Off < PCI_RC_Min_Bytes then
                  Reject ("PCI RC ID mappings overlap fixed header");
                  return;
               end if;

               declare
                  Segment : constant Unsigned_32 := Read_U32 (Node_Base + 28);
               begin
                  if Num_Maps > 0 then
                  for M in 0 .. Num_Maps - 1 loop
                     exit when M >= Unsigned_32 (Maximum_RC_Mappings);
                     declare
                        Map_Base  : constant Integer_Address :=
                          Node_Base + Integer_Address (Maps_Off + M * ID_Mapping_Bytes);
                        In_Base   : constant Unsigned_32 := Read_U32 (Map_Base);
                        Num_IDs   : constant Unsigned_32 := Read_U32 (Map_Base + 4);
                        Out_Base  : constant Unsigned_32 := Read_U32 (Map_Base + 8);
                        Out_Ref   : constant Unsigned_32 := Read_U32 (Map_Base + 12);
                        M_Flags   : constant Unsigned_32 := Read_U32 (Map_Base + 16);
                        Target_U  : constant Natural := Find_Unit_By_Offset (Out_Ref);
                     begin
                        if Target_U /= 0 then
                           if Facts.Mapping_Count >= Maximum_RC_Mappings then
                              Reject ("too many PCI RC -> SMMUv3 mappings");
                              return;
                           end if;
                           Facts.Mapping_Count := Facts.Mapping_Count + 1;
                           Facts.Mappings (Facts.Mapping_Count) :=
                             (Present        => True,
                              Segment        => Segment,
                              Input_Base     => In_Base,
                              Num_IDs        => Num_IDs,
                              Output_Base    => Out_Base,
                              Single_Mapping => (M_Flags and Mapping_Flag_Single) /= 0,
                              Unit           => Target_U);
                           if Segment <= 16#FFFF# then
                              Facts.Units (Target_U).Segment := Unsigned_16 (Segment);
                           end if;
                        end if;
                     end;
                  end loop;
                  end if;
               end;
            end if;

            Offset := Offset + Unsigned_32 (Node_Len);
         end;
      end loop;

      Facts.Status := IORT_Accepted;

      for U in 1 .. Facts.Unit_Count loop
         declare
            Info : SMMU_Unit renames Facts.Units (U);
         begin
            print ("IORT: SMMUv3 unit");
            print (Integer (U));
            print (" base=");
            print (Info.MMIO_Base);
            print (" event_gsiv=");
            print (Natural (Info.Event_GSIV));
            print (" gerror_gsiv=");
            print (Natural (Info.GError_GSIV));
            print (" cohacc=");
            println (if Info.Coherent then "1" else "0");
         end;
      end loop;
   end Parse;

   function Status return IORT_Status is (Facts.Status);
   function Unit_Count return Natural is (Facts.Unit_Count);
   function Get_Unit (U : Unit_Index) return SMMU_Unit is (Facts.Units (U));
   function Mapping_Count return Natural is (Facts.Mapping_Count);

   procedure Resolve_Stream_ID
     (Segment   : Unsigned_16;
      Requester : Unsigned_16;
      Unit      : out Natural;
      Stream_ID : out Unsigned_32;
      Found     : out Boolean)
   is
      Req32 : constant Unsigned_64 := Unsigned_64 (Requester);
   begin
      Unit := 0;
      Stream_ID := 0;
      Found := False;
      if Facts.Status /= IORT_Accepted then
         return;
      end if;

      for I in 1 .. Facts.Mapping_Count loop
         declare
            M : RC_Mapping renames Facts.Mappings (I);
         begin
            if M.Present and then M.Segment = Unsigned_32 (Segment) then
               declare
                  In_First : constant Unsigned_64 := Unsigned_64 (M.Input_Base);
                  In_Last  : constant Unsigned_64 :=
                    In_First + Unsigned_64 (M.Num_IDs);
               begin
                  if M.Single_Mapping then
                     Unit := M.Unit;
                     Stream_ID := M.Output_Base;
                     Found := True;
                     return;
                  elsif Req32 >= In_First and then Req32 <= In_Last then
                     declare
                        Mapped : constant Unsigned_64 :=
                          Unsigned_64 (M.Output_Base) + (Req32 - In_First);
                     begin
                        if Mapped <= Unsigned_64 (Unsigned_32'Last) then
                           Unit := M.Unit;
                           Stream_ID := Unsigned_32 (Mapped);
                           Found := True;
                           return;
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Resolve_Stream_ID;

   procedure Export_Facts (Dest : out IORT_Facts) is
   begin
      Dest := Facts;
   end Export_Facts;

   procedure Adopt_Facts (Saved : IORT_Facts) is
   begin
      Facts := Saved;
   end Adopt_Facts;

end ACPI_IORT;
