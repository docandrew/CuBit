--  The instances gnatprove analyses: the service's own capacities
--  (Fs_Handle_Codes.Maximum_Handles, 2,048 slots for flock; 512 locks and
--  64 waiters for POSIX byte-range locks).
with File_Locks;
with Byte_Range_Locks;
package Locks_Proof with SPARK_Mode is
   Service_Slots : constant := 2_048;
   package Service_Locks is new File_Locks (Capacity => Service_Slots);
   package Service_Byte_Locks is new Byte_Range_Locks (Lock_Capacity => 512, Wait_Capacity => 64);
end Locks_Proof;
