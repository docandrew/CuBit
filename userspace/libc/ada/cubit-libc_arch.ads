------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Architecture-specific libc constants and struct stat layout (x86-64).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Libc_ABI;

package CuBit.Libc_Arch with Pure, SPARK_Mode is

   Machine_Name : constant String := "x86_64";

   Default_Block_Size : constant := 4_096;

   subtype Link_Count is Unsigned_64;

   --  struct stat (musl, arch/x86_64/bits/stat.h).
   type Unused_Words is array (1 .. 3) of Integer_64;
   type Stat_Record is record
      Device, Inode, Links        : Unsigned_64;
      Mode, Owner, Group, Padding : Unsigned_32;
      Special_Device              : Unsigned_64;
      Size, Block_Size, Blocks    : Integer_64;
      Accessed, Modified, Changed : CuBit.Libc_ABI.Timespec;
      Unused                      : Unused_Words;
   end record with Convention => C;
   Stat_Bytes : constant := 144;
   pragma Compile_Time_Error (Stat_Record'Size /= Stat_Bytes * 8, "struct stat");

   function Empty_Stat return Stat_Record is
     ((Device | Inode | Special_Device => 0, Links => 1,
       Mode | Owner | Group | Padding => 0,
       Size | Blocks => 0, Block_Size => Default_Block_Size,
       Accessed | Modified | Changed => (0, 0), Unused => [others => 0]));

end CuBit.Libc_Arch;
