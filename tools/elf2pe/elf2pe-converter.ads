------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Pure SPARK converter from a position-independent x86-64 or AArch64 ELF64 binary
--  (linked by CuBit's existing ELF ld) into a W^X PE32+ UEFI application
--  (EFI_IMAGE_SUBSYSTEM_EFI_APPLICATION) with base relocations translated
--  from .rela.dyn. Zero I/O and zero unchecked conversions.
------------------------------------------------------------------------------
pragma Ada_2022;

package ELF2PE.Converter with SPARK_Mode, Pure is

   Page_Size : constant := 4096;
   Max_ELF_Bytes : constant := 4 * 1024 * 1024;
   Max_PE_Bytes  : constant := 4 * 1024 * 1024 + 65536;
   Max_Load_Segments : constant := 8;
   Max_Relocations   : constant := 4096;

   type Status is
     (Success,
      Too_Small,
      Too_Large,
      Bad_ELF_Header,
      Unsupported_Machine,
      Bad_Program_Headers,
      Bad_Section_Headers,
      Too_Many_Segments,
      No_Load_Segments,
      Segment_Not_Aligned,
      Segment_Overlap,
      Bad_Entry_Point,
      Unsupported_Relocation,
      Too_Many_Relocations,
      Bad_Relocation_Offset,
      Output_Too_Small);

   function Status_Image (S : Status) return String is
     (case S is
        when Success                => "success",
        when Too_Small              => "ELF input too small",
        when Too_Large              => "ELF input exceeds bound",
        when Bad_ELF_Header         => "invalid ELF64 little-endian header",
        when Unsupported_Machine    => "unsupported ELF machine or type (need x86-64 or AArch64 ET_DYN)",
        when Bad_Program_Headers    => "invalid or out-of-bounds ELF program headers",
        when Bad_Section_Headers    => "invalid or out-of-bounds ELF section headers",
        when Too_Many_Segments      => "too many PT_LOAD segments",
        when No_Load_Segments       => "no PT_LOAD segments present",
        when Segment_Not_Aligned    => "PT_LOAD segment is not 4 KiB aligned or starts below 0x1000",
        when Segment_Overlap        => "PT_LOAD segments are out of order or overlapping",
        when Bad_Entry_Point        => "entry point does not fall inside an executable PT_LOAD segment",
        when Unsupported_Relocation => "unsupported ELF relocation type (only RELATIVE/NONE allowed)",
        when Too_Many_Relocations   => "relocation count exceeds bound",
        when Bad_Relocation_Offset  => "relocation target offset does not fall inside a loaded segment",
        when Output_Too_Small       => "PE output buffer too small");

   --  Convert an x86-64 or AArch64 PIE ELF64 image in Input into a valid PE32+
   --  UEFI application in Output (0-based slice Output (0 .. Out_Length - 1)).
   procedure Convert
     (Input      : Byte_Array;
      Output     : out Byte_Array;
      Out_Length : out Natural;
      Result     : out Status)
   with Pre  => Input'First = 0 and then Output'First = 0
                and then Input'Length <= Max_ELF_Bytes
                and then Output'Length <= Max_PE_Bytes,
        Post => Out_Length <= Output'Length
                and then (if Result /= Success then Out_Length = 0)
                and then (if Result = Success then Out_Length >= Page_Size);

end ELF2PE.Converter;
