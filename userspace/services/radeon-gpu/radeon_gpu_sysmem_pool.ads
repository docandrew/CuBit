------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK coherent WB DDR5 sysmem slab & 4 KiB page pool (RADEON-001.11).
--  Tracks up to 256 x 2 MiB pinned DMA slabs (512 MiB virtually contiguous
--  arena) so render BOs and display surfaces map zero-copy into GC 10.3.6
--  GPUVM (PTE_System | PTE_Snooped) and wrap cleanly via MO.Wrap_Owned.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Radeon_GPU_Boot;

package Radeon_GPU_Sysmem_Pool with SPARK_Mode, Pure is
   package Boot renames Radeon_GPU_Boot;

   Max_Slabs    : constant := Boot.Sysmem_Max_Slabs;    -- 256
   Slab_Pages   : constant := Boot.Sysmem_Slab_Pages;   -- 512 (2 MiB)
   Total_Pages  : constant := Boot.Sysmem_Total_Pages;  -- 131_072 (512 MiB)
   Bitmap_Words : constant := Total_Pages / 64;         -- 2_048 (16 KiB)
   Page_Bytes   : constant Unsigned_64 := 4_096;
   Slab_Bytes   : constant Unsigned_64 := Boot.Sysmem_Slab_Bytes;

   subtype Slab_Index  is Natural range 0 .. Max_Slabs - 1;
   subtype Page_Index  is Natural range 0 .. Total_Pages - 1;
   subtype Word_Index  is Natural range 0 .. Bitmap_Words - 1;
   subtype Alloc_Pages is Positive range 1 .. Total_Pages;

   type Slab_Phys_Array is array (Slab_Index) of Unsigned_64;
   type Bitmap_Array    is array (Word_Index) of Unsigned_64;

   type Pool_State is record
      Slab_Phys  : Slab_Phys_Array := [others => 0];
      Slab_Count : Natural range 0 .. Max_Slabs := 0;
      Used_Bits  : Bitmap_Array    := [others => 0];
      Used_Pages : Natural range 0 .. Total_Pages := 0;
   end record;

   function Slab_Of (Page : Page_Index) return Slab_Index is
     (Page / Slab_Pages);

   function Slab_Ready (P : Pool_State; S : Slab_Index) return Boolean is
     (P.Slab_Phys (S) /= 0);

   function Page_Is_Used (P : Pool_State; Page : Page_Index) return Boolean is
     ((P.Used_Bits (Page / 64) and Shift_Left (Unsigned_64'(1), Page mod 64)) /= 0);

   function Page_Virtual (Page : Page_Index) return Unsigned_64 is
     (Boot.Sysmem_Arena_Virtual + Unsigned_64 (Page) * Page_Bytes);

   --  Resolve the exact 4 KiB-aligned physical address of Page (0 if its 2 MiB
   --  owning slab has not yet been committed by devmgr).
   function Resolve_Page_Phys (P : Pool_State; Page : Page_Index) return Unsigned_64 is
     (if P.Slab_Phys (Page / Slab_Pages) = 0
        or else P.Slab_Phys (Page / Slab_Pages) mod Slab_Bytes /= 0
        or else P.Slab_Phys (Page / Slab_Pages) > 16#0000_FFFF_FFE0_0000#
      then 0
      else P.Slab_Phys (Page / Slab_Pages) + Unsigned_64 (Page mod Slab_Pages) * Page_Bytes)
     with Post => Resolve_Page_Phys'Result mod Page_Bytes = 0;

   --  Record a 2 MiB-aligned DMA physical base returned by devmgr for slab S.
   procedure Register_Slab
     (P         : in out Pool_State;
      S         : Slab_Index;
      Phys_Addr : Unsigned_64)
     with Pre  => Phys_Addr /= 0
                  and then Phys_Addr mod Slab_Bytes = 0
                  and then Phys_Addr <= 16#0000_FFFF_FFE0_0000#,
          Post => Slab_Ready (P, S) and then P.Slab_Phys (S) = Phys_Addr;

   --  First-fit allocation of Count contiguous virtual 4 KiB pages.
   procedure Alloc_Run
     (P          : in out Pool_State;
      Count      : Alloc_Pages;
      Start_Page : out Page_Index;
      First_Slab : out Slab_Index;
      Last_Slab  : out Slab_Index;
      OK         : out Boolean)
     with Post => (if OK then
                     Start_Page <= Total_Pages - Count
                     and then First_Slab = Slab_Of (Start_Page)
                     and then Last_Slab = Slab_Of (Start_Page + Count - 1)
                     and then First_Slab <= Last_Slab);

   --  Release Count contiguous pages starting at Start_Page back to the pool.
   procedure Free_Run
     (P          : in out Pool_State;
      Start_Page : Page_Index;
      Count      : Alloc_Pages)
     with Pre => Start_Page <= Total_Pages - Count;
end Radeon_GPU_Sysmem_Pool;
