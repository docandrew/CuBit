------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  A GPT disk's root volume: the first Linux filesystem partition (the
--  installer's root, SYS-001). Read through the device's Block.Device.V1
--  endpoint and the volume's grant, decoded by Partition_Tables (the same
--  decoder the UFS driver logs the table with); without one, the first
--  basic data partition (FAT32, FS-030). A disk with an MBR (not a FAT32
--  boot sector at block 0) is its first FAT32 partition (types 0B, 0C);
--  any other disk is one volume, as before.
------------------------------------------------------------------------------
with CuBit.Handles;
with CuBit.Memory_Loans;
with System;
with Interfaces; use Interfaces;

package Fs_Partitions is
   type Window_Result is (Whole_Device, Partition, Device_Error, No_Root_Partition);

   type Volume_Window is record
      First  : Unsigned_64 := 0;
      Blocks : Unsigned_64 := 0;   --  0: the whole device
   end record;

   Whole_Device_Window : constant Volume_Window := (First => 0, Blocks => 0);

   procedure Find_Root
     (Endpoint : CuBit.Handles.Endpoint; Loan : CuBit.Memory_Loans.Buffer;
      Buffer : System.Address; Buffer_Bytes : Unsigned_32;
      Window : out Volume_Window; Result : out Window_Result);
end Fs_Partitions;
