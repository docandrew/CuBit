------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Architecture-specific libc constants and struct stat layout (AArch64).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Libc_ABI;

package CuBit.Libc_Arch with Pure, SPARK_Mode is

   Machine_Name : constant String := "aarch64";

   Default_Block_Size : constant := 4_096;

   subtype Link_Count is Unsigned_32;

   --  struct stat / struct kstat (musl, arch/generic/bits/stat.h,
   --  arch/aarch64/kstat.h).
   type Unused_Words is array (1 .. 2) of Unsigned_32;
   type Stat_Record is record
      Device, Inode               : Unsigned_64;
      Mode, Links, Owner, Group   : Unsigned_32;
      Special_Device, Padding     : Unsigned_64;
      Size                        : Integer_64;
      Block_Size, Padding2        : Integer_32;
      Blocks                      : Integer_64;
      Accessed, Modified, Changed : CuBit.Libc_ABI.Timespec;
      Unused                      : Unused_Words;
   end record with Convention => C;
   Stat_Bytes : constant := 128;
   pragma Compile_Time_Error (Stat_Record'Size /= Stat_Bytes * 8, "struct stat");

   function Empty_Stat return Stat_Record is
     ((Device | Inode | Special_Device | Padding => 0,
       Mode | Owner | Group => 0, Links => 1,
       Size | Blocks => 0, Block_Size => Default_Block_Size, Padding2 => 0,
       Accessed | Modified | Changed => (0, 0), Unused => [others => 0]));

end CuBit.Libc_Arch;
