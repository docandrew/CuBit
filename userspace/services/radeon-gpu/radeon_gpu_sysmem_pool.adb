------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-SPARK coherent WB DDR5 sysmem slab & 4 KiB page pool implementation.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Radeon_GPU_Sysmem_Pool with SPARK_Mode is
   procedure Register_Slab
     (P         : in out Pool_State;
      S         : Slab_Index;
      Phys_Addr : Unsigned_64)
   is
   begin
      if P.Slab_Phys (S) = 0 and then P.Slab_Count < Max_Slabs then
         P.Slab_Count := P.Slab_Count + 1;
      end if;
      P.Slab_Phys (S) := Phys_Addr;
   end Register_Slab;

   procedure Alloc_Run
     (P          : in out Pool_State;
      Count      : Alloc_Pages;
      Start_Page : out Page_Index;
      First_Slab : out Slab_Index;
      Last_Slab  : out Slab_Index;
      OK         : out Boolean)
   is
      Run_Start : Natural := 0;
      Run_Len   : Natural := 0;
      W_Idx     : Natural := 0;
      procedure Find_Word_Aligned
        (Step_Words : Positive;
         Found      : out Boolean;
         Found_Start : out Page_Index)
        with Pre  => Step_Words in 1 | 8,
             Post => (if Found then Found_Start <= Total_Pages - Count)
      is
         Full_Words : constant Natural := Count / 64;
         Rem_Bits   : constant Natural := Count mod 64;
         Rem_Mask   : constant Unsigned_64 :=
           (if Rem_Bits = 0 then 0 else Shift_Left (Unsigned_64'(1), Rem_Bits) - 1);
         Need_Words : constant Natural := Full_Words + (if Rem_Bits > 0 then 1 else 0);
         Base_W     : Natural := 0;
      begin
         Found       := False;
         Found_Start := 0;
         if Need_Words > Bitmap_Words then
            return;
         end if;
         while Base_W <= Bitmap_Words - Need_Words loop
            pragma Loop_Invariant (Base_W <= Bitmap_Words - Need_Words);
            declare
               OK_Here : Boolean := True;
            begin
               for Off_W in 0 .. Full_Words - 1 loop
                  if P.Used_Bits (Base_W + Off_W) /= 0 then
                     OK_Here := False;
                     exit;
                  end if;
               end loop;
               if OK_Here and then Rem_Bits > 0 then
                  if (P.Used_Bits (Base_W + Full_Words) and Rem_Mask) /= 0 then
                     OK_Here := False;
                  end if;
               end if;
               if OK_Here and then Base_W * 64 <= Total_Pages - Count then
                  Found       := True;
                  Found_Start := Base_W * 64;
                  return;
               end if;
            end;
            exit when Base_W > Bitmap_Words - Need_Words - Step_Words;
            Base_W := Base_W + Step_Words;
         end loop;
      end Find_Word_Aligned;

      Aligned_Found : Boolean := False;
      Aligned_Start : Page_Index := 0;
   begin
      Start_Page := 0;
      First_Slab := 0;
      Last_Slab  := 0;
      OK         := False;

      if Count > Total_Pages - P.Used_Pages then
         return;
      end if;

      --  Prefer 2 MiB slab alignment for >= 2 MiB BOs and 256 KiB alignment for
      --  >= 256 KiB BOs so GMC 10.3.6 GPUVM can use BigK/2 MiB PTE fragments.
      if Count >= Slab_Pages then
         Find_Word_Aligned (8, Aligned_Found, Aligned_Start);
      end if;
      if not Aligned_Found and then Count >= 64 then
         Find_Word_Aligned (1, Aligned_Found, Aligned_Start);
      end if;
      if Aligned_Found then
         Run_Start := Aligned_Start;
         Run_Len   := Count;
      else
         --  Fast 64-page word scan: skip completely full 64-bit words in O(1),
         --  and accumulate completely empty 64-bit words in O(1).
         while W_Idx < Bitmap_Words loop
            pragma Loop_Invariant (Run_Start <= W_Idx * 64);
            pragma Loop_Invariant (Run_Len <= W_Idx * 64 - Run_Start);
            pragma Loop_Invariant (Run_Len < Count);
            declare
               Word : constant Unsigned_64 := P.Used_Bits (W_Idx);
            begin
               if Word = 16#FFFF_FFFF_FFFF_FFFF# then
                  Run_Len   := 0;
                  Run_Start := (W_Idx + 1) * 64;
               elsif Word = 0 then
                  if Run_Len = 0 then
                     Run_Start := W_Idx * 64;
                  end if;
                  if 64 >= Count - Run_Len then
                     Run_Len := Count;
                     exit;
                  end if;
                  Run_Len := Run_Len + 64;
               else
                  for Bit in 0 .. 63 loop
                     pragma Loop_Invariant (Run_Start <= W_Idx * 64 + Bit);
                     pragma Loop_Invariant (Run_Len <= W_Idx * 64 + Bit - Run_Start);
                     pragma Loop_Invariant (Run_Len < Count);
                     if (Word and Shift_Left (Unsigned_64'(1), Bit)) = 0 then
                        if Run_Len = 0 then
                           Run_Start := W_Idx * 64 + Bit;
                        end if;
                        Run_Len := Run_Len + 1;
                        if Run_Len = Count then
                           exit;
                        end if;
                     else
                        Run_Len   := 0;
                        Run_Start := W_Idx * 64 + Bit + 1;
                     end if;
                  end loop;
                  exit when Run_Len = Count;
               end if;
            end;
            W_Idx := W_Idx + 1;
         end loop;
      end if;

      if Run_Len < Count or else Run_Start > Total_Pages - Count then
         return;
      end if;

      for Off in 0 .. Count - 1 loop
         declare
            Pg  : constant Page_Index := Run_Start + Off;
            W   : constant Word_Index := Pg / 64;
            Bit : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), Pg mod 64);
         begin
            if (P.Used_Bits (W) and Bit) = 0 then
               P.Used_Bits (W) := P.Used_Bits (W) or Bit;
               if P.Used_Pages < Total_Pages then
                  P.Used_Pages := P.Used_Pages + 1;
               end if;
            end if;
         end;
      end loop;

      Start_Page := Run_Start;
      First_Slab := Slab_Of (Run_Start);
      Last_Slab  := Slab_Of (Run_Start + Count - 1);
      OK         := True;
   end Alloc_Run;

   procedure Free_Run
     (P          : in out Pool_State;
      Start_Page : Page_Index;
      Count      : Alloc_Pages)
   is
   begin
      for Off in 0 .. Count - 1 loop
         declare
            Pg  : constant Page_Index := Start_Page + Off;
            W   : constant Word_Index := Pg / 64;
            Bit : constant Unsigned_64 := Shift_Left (Unsigned_64'(1), Pg mod 64);
         begin
            if (P.Used_Bits (W) and Bit) /= 0 then
               P.Used_Bits (W) := P.Used_Bits (W) and not Bit;
               if P.Used_Pages > 0 then
                  P.Used_Pages := P.Used_Pages - 1;
               end if;
            end if;
         end;
      end loop;
   end Free_Run;
end Radeon_GPU_Sysmem_Pool;
