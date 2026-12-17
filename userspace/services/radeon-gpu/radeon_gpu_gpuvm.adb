------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK implementation of GMC 10.3.6 4-level 48-bit GPUVM PTE/PDE
--  encoding and VMID 1..15 per-session isolation & LRU recycling.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_GPUVM with SPARK_Mode is
   function Max_Fragment_Log2
     (VA           : Unsigned_64;
      PA           : Unsigned_64;
      Contig_Pages : Unsigned_64) return PTE_Fragment_Log2
   is
      Mask_2MiB   : constant Unsigned_64 := 2 * 1_024 * 1_024 - 1;
      Mask_256KiB : constant Unsigned_64 := 256 * 1_024 - 1;
      Mask_64KiB  : constant Unsigned_64 := 64 * 1_024 - 1;
   begin
      if Contig_Pages >= 512 and then ((VA or PA) and Mask_2MiB) = 0 then
         return 9;
      elsif Contig_Pages >= 64 and then ((VA or PA) and Mask_256KiB) = 0 then
         return 6;
      elsif Contig_Pages >= 16 and then ((VA or PA) and Mask_64KiB) = 0 then
         return 4;
      else
         return 0;
      end if;
   end Max_Fragment_Log2;

   function Encode_GART_PTE
     (Sysmem_Phys : Unsigned_64;
      Writeable   : Boolean := True;
      Snooped     : Boolean := True;
      Fragment    : PTE_Fragment_Log2 := 0) return Unsigned_64
   is
   begin
      --  Match Linux gmc_v10_0.c gart_pte_flags (MTYPE_UC + SNOOPED) so DCN
      --  HUBP always fetches live coherent DDR5 lines without GPU L2 staleness.
      return Encode_Sysmem_PTE
        (Phys_Addr  => Sysmem_Phys,
         Readable   => True,
         Writeable  => Writeable,
         Executable => False,
         Snooped    => Snooped,
         MTYPE      => MTYPE_UC,
         Huge_2MiB  => False,
         Fragment   => Fragment);
   end Encode_GART_PTE;

   function Split_VA (VA : Unsigned_64) return VA_Indices is
   begin
      return
        (PDB2   => Level_Index (Shift_Right (VA, 39) and 16#1FF#),
         PDB1   => Level_Index (Shift_Right (VA, 30) and 16#1FF#),
         PDB0   => Level_Index (Shift_Right (VA, 21) and 16#1FF#),
         PTB    => Level_Index (Shift_Right (VA, 12) and 16#1FF#),
         Offset => Page_Offset (VA and 16#FFF#));
   end Split_VA;

   function Encode_Sysmem_PTE
     (Phys_Addr  : Unsigned_64;
      Readable   : Boolean;
      Writeable  : Boolean;
      Executable : Boolean := False;
      Snooped    : Boolean := True;
      MTYPE      : Memory_Type := MTYPE_NC;
      Huge_2MiB  : Boolean := False;
      Fragment   : PTE_Fragment_Log2 := 0) return Unsigned_64
   is
      W : Unsigned_64 := Phys_Addr or PTE_Valid_Bit or PTE_System_Bit or Encode_MTYPE (MTYPE)
        or Shift_Left (Unsigned_64 (Fragment), PTE_Fragment_Shift);
   begin
      if Snooped then
         W := W or PTE_Snooped_Bit;
      end if;
      if Readable then
         W := W or PTE_Readable_Bit;
      end if;
      if Writeable then
         W := W or PTE_Writeable_Bit;
      end if;
      if Executable then
         W := W or PTE_Executable_Bit;
      end if;
      if Huge_2MiB then
         W := W or PTE_PDE_PTE_Bit;
      end if;
      return W;
   end Encode_Sysmem_PTE;

   function Encode_VRAM_PTE
     (VRAM_PA    : Unsigned_64;
      Readable   : Boolean;
      Writeable  : Boolean;
      Executable : Boolean := False;
      MTYPE      : Memory_Type := MTYPE_NC;
      Huge_2MiB  : Boolean := False;
      Fragment   : PTE_Fragment_Log2 := 0) return Unsigned_64
   is
      W : Unsigned_64 := VRAM_PA or PTE_Valid_Bit or Encode_MTYPE (MTYPE)
        or Shift_Left (Unsigned_64 (Fragment), PTE_Fragment_Shift);
   begin
      if Readable then
         W := W or PTE_Readable_Bit;
      end if;
      if Writeable then
         W := W or PTE_Writeable_Bit;
      end if;
      if Executable then
         W := W or PTE_Executable_Bit;
      end if;
      if Huge_2MiB then
         W := W or PTE_PDE_PTE_Bit;
      end if;
      return W;
   end Encode_VRAM_PTE;

   function Encode_PDE
     (Next_Table_Addr : Unsigned_64;
      In_Sysmem       : Boolean := True) return Unsigned_64
   is
      W : Unsigned_64 := Next_Table_Addr or PTE_Valid_Bit;
   begin
      if In_Sysmem then
         W := W or PTE_System_Bit or PTE_Snooped_Bit;
      end if;
      return W;
   end Encode_PDE;

   procedure Bump_Tick (A : in out VMID_Allocator) is
   begin
      if A.Clock_Tick < Unsigned_64'Last then
         A.Clock_Tick := A.Clock_Tick + 1;
      end if;
   end Bump_Tick;

   procedure Bump_Flush (A : in out VMID_Allocator) is
   begin
      if A.Global_Flush < Unsigned_64'Last then
         A.Global_Flush := A.Global_Flush + 1;
      end if;
   end Bump_Flush;

   procedure Acquire_VMID
     (A          : in out VMID_Allocator;
      Session    : Session_ID;
      PT_Root_PA : Unsigned_64;
      Result     : out Acquire_Result)
   is
      Found_Free : Boolean   := False;
      Free_Idx   : User_VMID := 1;
      Found_LRU  : Boolean   := False;
      LRU_Idx    : User_VMID := 1;
      LRU_Tick   : Unsigned_64 := Unsigned_64'Last;
   begin
      Bump_Tick (A);

      --  1. Reuse existing hardware VMID if Session is already bound.
      for I in User_VMID loop
         pragma Loop_Invariant
           (for all K in User_VMID'First .. I - 1 =>
              not (A.Slots (K).Assigned and then A.Slots (K).Session = Session));
         if A.Slots (I).Assigned and then A.Slots (I).Session = Session then
            declare
               Root_Changed : constant Boolean := A.Slots (I).PT_Root_PA /= PT_Root_PA;
            begin
               A.Slots (I).PT_Root_PA := PT_Root_PA;
               A.Slots (I).Last_Use   := A.Clock_Tick;
               if A.Slots (I).Active_Jobs < Natural'Last then
                  A.Slots (I).Active_Jobs := A.Slots (I).Active_Jobs + 1;
               end if;
               if A.Reuses < Unsigned_64'Last then
                  A.Reuses := A.Reuses + 1;
               end if;
               if Root_Changed then
                  Bump_Flush (A);
                  A.Slots (I).Flush_Gen := A.Global_Flush;
               end if;
               Result :=
                 (Outcome     => Bound_Existing,
                  VMID        => I,
                  Needs_Flush => Root_Changed,
                  Evicted_ID  => No_Session);
               return;
            end;
         end if;
      end loop;

      --  2. Prefer any unassigned slot; simultaneously track oldest idle slot.
      for I in User_VMID loop
         pragma Loop_Invariant
           (for all K in User_VMID'First .. I - 1 =>
              not (A.Slots (K).Assigned and then A.Slots (K).Session = Session));
         if not A.Slots (I).Assigned then
            if not Found_Free then
               Found_Free := True;
               Free_Idx   := I;
            end if;
         elsif A.Slots (I).Active_Jobs = 0 then
            if not Found_LRU or else A.Slots (I).Last_Use < LRU_Tick then
               Found_LRU := True;
               LRU_Idx   := I;
               LRU_Tick  := A.Slots (I).Last_Use;
            end if;
         end if;
      end loop;

      if Found_Free then
         Bump_Flush (A);
         A.Slots (Free_Idx) :=
           (Assigned    => True,
            Session     => Session,
            PT_Root_PA  => PT_Root_PA,
            Last_Use    => A.Clock_Tick,
            Active_Jobs => 1,
            Flush_Gen   => A.Global_Flush);
         Result :=
           (Outcome     => Allocated_Fresh,
            VMID        => Free_Idx,
            Needs_Flush => True,
            Evicted_ID  => No_Session);
         return;
      end if;

      if Found_LRU then
         declare
            Prev : constant Session_ID := A.Slots (LRU_Idx).Session;
         begin
            Bump_Flush (A);
            if A.Evictions < Unsigned_64'Last then
               A.Evictions := A.Evictions + 1;
            end if;
            A.Slots (LRU_Idx) :=
              (Assigned    => True,
               Session     => Session,
               PT_Root_PA  => PT_Root_PA,
               Last_Use    => A.Clock_Tick,
               Active_Jobs => 1,
               Flush_Gen   => A.Global_Flush);
            Result :=
              (Outcome     => Evicted_LRU,
               VMID        => LRU_Idx,
               Needs_Flush => True,
               Evicted_ID  => Prev);
            return;
         end;
      end if;

      Result := (Outcome => All_Busy, VMID => 1, Needs_Flush => False, Evicted_ID => No_Session);
   end Acquire_VMID;

   procedure Complete_Job
     (A    : in out VMID_Allocator;
      VMID : User_VMID)
   is
   begin
      if A.Slots (VMID).Assigned and then A.Slots (VMID).Active_Jobs > 0 then
         A.Slots (VMID).Active_Jobs := A.Slots (VMID).Active_Jobs - 1;
      end if;
   end Complete_Job;

   procedure Release_Session
     (A       : in out VMID_Allocator;
      Session : Session_ID)
   is
   begin
      for I in User_VMID loop
         if A.Slots (I).Assigned and then A.Slots (I).Session = Session then
            if A.Slots (I).Active_Jobs = 0 then
               Bump_Flush (A);
               A.Slots (I) := (others => <>);
            end if;
            exit;
         end if;
      end loop;
   end Release_Session;

   procedure Alloc_PT_Page
     (Pool  : in out PT_Pool;
      OK    : out Boolean;
      Index : out PT_Page_Index)
   is
   begin
      OK    := False;
      Index := 0;
      for I in PT_Page_Index loop
         if not Pool.Used (I) then
            Pool.Used (I) := True;
            if Pool.Used_Count < PT_Pool_Pages then
               Pool.Used_Count := Pool.Used_Count + 1;
            end if;
            OK    := True;
            Index := I;
            return;
         end if;
      end loop;
   end Alloc_PT_Page;

   procedure Free_PT_Page
     (Pool  : in out PT_Pool;
      Index : PT_Page_Index)
   is
   begin
      if Pool.Used (Index) then
         Pool.Used (Index) := False;
         if Pool.Used_Count > 0 then
            Pool.Used_Count := Pool.Used_Count - 1;
         end if;
      end if;
   end Free_PT_Page;
end Radeon_GPU_GPUVM;
