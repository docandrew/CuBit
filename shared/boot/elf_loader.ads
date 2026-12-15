------------------------------------------------------------------------------
--  CuBit UEFI Bootloader (cubit-boot)
--  Copyright (C) 2026 Jon Andrew
--
--  SPARK-proved ELF64 kernel loader validator: parses ET_EXEC x86-64 or
--  AArch64 program headers and produces a bounded physical load plan (with
--  physical entry translated from virtual entry via the matching PT_LOAD
--  segment).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package ELF_Loader with SPARK_Mode, Pure is

   type Target_Arch is (Arch_X86_64, Arch_AArch64);

   EM_X86_64  : constant Unsigned_16 := 62;
   EM_AARCH64 : constant Unsigned_16 := 183;

   Max_Kernel_Bytes       : constant := 64 * 1024 * 1024;
   Max_Phys_Limit_X86_64  : constant Unsigned_64 := 16#4000_0000#; --  1 GiB bootstrap window
   Max_Phys_Limit_AArch64 : constant Unsigned_64 := 16#8000_0000#; --  QEMU virt kernel window (1..2 GiB)
   Max_Phys_Limit         : constant Unsigned_64 := Max_Phys_Limit_X86_64;
   Max_Segments           : constant := 8;

   function Min_Phys_For (Arch : Target_Arch) return Unsigned_64 is
     (case Arch is
        when Arch_X86_64  => 0,
        when Arch_AArch64 => 16#4000_0000#);

   function Phys_Limit_For (Arch : Target_Arch) return Unsigned_64 is
     (case Arch is
        when Arch_X86_64  => Max_Phys_Limit_X86_64,
        when Arch_AArch64 => Max_Phys_Limit_AArch64);

   subtype Byte is Unsigned_8;
   type Byte_Array is array (Natural range <>) of Byte;

   type Segment_Plan is record
      File_Offset : Unsigned_64 := 0;
      Phys_Addr   : Unsigned_64 := 0;
      File_Size   : Unsigned_64 := 0;
      Mem_Size    : Unsigned_64 := 0;
   end record;

   subtype Segment_Index is Positive range 1 .. Max_Segments;
   subtype Segment_Count is Natural range 0 .. Max_Segments;
   type Segment_Array is array (Segment_Index) of Segment_Plan;

   type Load_Plan is record
      Entry_Virt : Unsigned_64   := 0;
      Entry_Phys : Unsigned_64   := 0;
      Count      : Segment_Count := 0;
      Segments   : Segment_Array := [others => <>];
   end record;

   type Status is
     (Valid,
      Too_Small,
      Bad_Header,
      Unsupported_Machine,
      Bad_Program_Headers,
      Too_Many_Segments,
      No_Load_Segments,
      Segment_Out_Of_Range,
      Segment_Overlap,
      Bad_Entry_Point);

   function Status_Image (S : Status) return String is
     (case S is
        when Valid                => "valid",
        when Too_Small            => "kernel ELF too small",
        when Bad_Header           => "invalid ELF64 little-endian header",
        when Unsupported_Machine  => "unsupported ELF machine or non-ET_EXEC kernel ELF",
        when Bad_Program_Headers  => "invalid or out-of-bounds program headers",
        when Too_Many_Segments    => "kernel exceeds 8 PT_LOAD segments",
        when No_Load_Segments     => "kernel has no PT_LOAD segments",
        when Segment_Out_Of_Range => "PT_LOAD physical range outside bootstrap window",
        when Segment_Overlap      => "overlapping PT_LOAD physical ranges",
        when Bad_Entry_Point      => "kernel entry point not inside any PT_LOAD segment");

   --  Validate the ELF64 header and program header table (first Header'Length
   --  bytes of the kernel file, against Total_File_Bytes) and build Plan.
   procedure Parse_Plan
     (Header           : Byte_Array;
      Total_File_Bytes : Unsigned_64;
      Plan             : out Load_Plan;
      Result           : out Status;
      Arch             : Target_Arch := Arch_X86_64)
   with Pre  => Header'First = 0 and then Header'Length <= 65536
                and then Total_File_Bytes <= Unsigned_64 (Max_Kernel_Bytes),
        Post => (if Result /= Valid then Plan.Count = 0
                 else Plan.Count in 1 .. Max_Segments
                      and then Plan.Entry_Virt /= 0
                      and then Plan.Entry_Phys >= Min_Phys_For (Arch)
                      and then Plan.Entry_Phys < Phys_Limit_For (Arch)
                      and then (for all S in 1 .. Plan.Count =>
                                  Plan.Segments (S).Mem_Size > 0
                                  and then Plan.Segments (S).File_Size <= Plan.Segments (S).Mem_Size
                                  and then Plan.Segments (S).File_Offset <= Total_File_Bytes
                                  and then Plan.Segments (S).File_Size <=
                                             Total_File_Bytes - Plan.Segments (S).File_Offset
                                  and then Plan.Segments (S).Phys_Addr >= Min_Phys_For (Arch)
                                  and then Plan.Segments (S).Phys_Addr < Phys_Limit_For (Arch)
                                  and then Plan.Segments (S).Mem_Size <=
                                             Phys_Limit_For (Arch) - Plan.Segments (S).Phys_Addr));

end ELF_Loader;
