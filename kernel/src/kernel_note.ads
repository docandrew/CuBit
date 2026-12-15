-------------------------------------------------------------------------------
-- CuBitOS
-- Copyright (C) 2026 Jon Andrew
--
-- @summary
-- Static .note.cubit.hotswap ELF64 note for com.cubit-os.kernel and runtime
-- Running_Identity helper (Kernel_Identity_ABI).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Build;
with CuBit_Kernel_State_ABI;
with Kernel_Identity_ABI;

package Kernel_Note with SPARK_Mode => Off is
   pragma Preelaborate;

   package KIA renames Kernel_Identity_ABI;
   package KSA renames CuBit_Kernel_State_ABI;

   type Reserved_Tail is array (1 .. 20) of Unsigned_8;

   -- Static 148-byte ELF64 note matching Kernel_Identity_ABI.Encode_ELF_Note
   -- byte-for-byte, emitted at link time into .note.cubit.hotswap inside .rodata.
   type ELF_Hotswap_Note is record
      N_Namesz           : Unsigned_32;
      N_Descsz           : Unsigned_32;
      N_Type             : Unsigned_32;
      Name               : String (1 .. 8);
      Magic              : Unsigned_64;
      Format_Version     : Unsigned_16;
      Version_Major      : Unsigned_16;
      Version_Minor      : Unsigned_16;
      Version_Patch      : Unsigned_16;
      Handoff_ABI_Major  : Unsigned_16;
      Handoff_ABI_Minor  : Unsigned_16;
      Min_From_ABI_Major : Unsigned_16;
      Flags              : Unsigned_16;
      Package_ID_Len     : Unsigned_8;
      Package_ID_Text    : String (1 .. 31);
      Commit_Hex         : String (1 .. 16);
      Source_Hash_Hex    : String (1 .. 32);
      Security_Version   : Unsigned_32;
      Reserved           : Reserved_Tail;
   end record with Size => KIA.Note_Total_Bytes * 8, Alignment => 4;

   for ELF_Hotswap_Note use record
      N_Namesz           at   0 range 0 .. 31;
      N_Descsz           at   4 range 0 .. 31;
      N_Type             at   8 range 0 .. 31;
      Name               at  12 range 0 .. 63;
      Magic              at  20 range 0 .. 63;
      Format_Version     at  28 range 0 .. 15;
      Version_Major      at  30 range 0 .. 15;
      Version_Minor      at  32 range 0 .. 15;
      Version_Patch      at  34 range 0 .. 15;
      Handoff_ABI_Major  at  36 range 0 .. 15;
      Handoff_ABI_Minor  at  38 range 0 .. 15;
      Min_From_ABI_Major at  40 range 0 .. 15;
      Flags              at  42 range 0 .. 15;
      Package_ID_Len     at  44 range 0 .. 7;
      Package_ID_Text    at  45 range 0 .. 31 * 8 - 1;
      Commit_Hex         at  76 range 0 .. 16 * 8 - 1;
      Source_Hash_Hex    at  92 range 0 .. 32 * 8 - 1;
      Security_Version   at 124 range 0 .. 31;
      Reserved           at 128 range 0 .. 20 * 8 - 1;
   end record;

   Package_ID_31 : constant String (1 .. 31) :=
     "com.cubit-os.kernel"
     & ASCII.NUL & ASCII.NUL & ASCII.NUL & ASCII.NUL
     & ASCII.NUL & ASCII.NUL & ASCII.NUL & ASCII.NUL
     & ASCII.NUL & ASCII.NUL & ASCII.NUL & ASCII.NUL;

   Hotswap_Note : aliased constant ELF_Hotswap_Note :=
     (N_Namesz           => KIA.Note_Name_Len,
      N_Descsz           => KIA.Note_Payload_Bytes,
      N_Type             => KIA.Note_Type,
      Name               => "CUBIT" & ASCII.NUL & ASCII.NUL & ASCII.NUL,
      Magic              => KIA.Note_Magic,
      Format_Version     => KIA.Format_Version_V1,
      Version_Major      => Build.VERSION_MAJOR,
      Version_Minor      => Build.VERSION_MINOR,
      Version_Patch      => Build.VERSION_PATCH,
      Handoff_ABI_Major  => KSA.ABI_Major,
      Handoff_ABI_Minor  => KSA.ABI_Minor,
      Min_From_ABI_Major => 1,
      Flags              => 0,
      Package_ID_Len     => Build.PACKAGE_ID'Length,
      Package_ID_Text    => Package_ID_31,
      Commit_Hex         => Build.COMMIT_16,
      Source_Hash_Hex    => Build.HASH_32,
      Security_Version   => Build.SECURITY_VERSION,
      Reserved           => [others => 0])
     with Export => True,
          Convention => C,
          External_Name => "cubit_kernel_hotswap_note",
          Linker_Section => ".note.cubit.hotswap";

   function Running_Identity return KIA.Kernel_Identity;

end Kernel_Note;
