------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-verified split-virtqueue descriptor pool and ring index tracker.
--
--  @description
--  Tracks free descriptors, available/used ring indices, and in-flight
--  request accounting for any power-of-two VirtIO 1.0 split virtqueue up to
--  256 descriptors. Enforces fail-closed validation of device-supplied used
--  indices and descriptor IDs so a buggy or hostile virtual device cannot
--  corrupt driver state or trigger out-of-bounds memory accesses.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Virtio_Types; use CuBit.Virtio_Types;

package CuBit.Virtio_Split_Queue with Pure, SPARK_Mode is

   type Desc_Bitmap is array (Desc_Index) of Boolean;

   type Queue_Tracker is record
      Initialized : Boolean          := False;
      Capacity    : Ring_Capacity    := 2;
      Avail_Idx   : Unsigned_16      := 0;
      Used_Seen   : Unsigned_16      := 0;
      Allocated   : Desc_Bitmap      := [others => False];
      Free_Count  : Natural range 0 .. Max_Ring_Size := 0;
      In_Flight   : Natural range 0 .. Max_Ring_Size := 0;
   end record;

   function Valid (Q : Queue_Tracker) return Boolean is
     (Q.Initialized
      and then Is_Power_Of_Two (Q.Capacity)
      and then Q.Free_Count <= Q.Capacity
      and then Q.In_Flight <= Q.Capacity);

   --  Ring slot index for any 16-bit wrapping avail/used counter.
   function Ring_Slot (Idx : Unsigned_16; Capacity : Ring_Capacity) return Desc_Index is
     (Desc_Index (Natural (Idx) mod Capacity))
     with Pre  => Is_Power_Of_Two (Capacity),
          Post => Natural (Ring_Slot'Result) < Capacity;

   --  Initialize tracker for a queue of power-of-two Capacity.
   procedure Init
     (Q        : out Queue_Tracker;
      Capacity : Ring_Capacity)
     with Pre  => Is_Power_Of_Two (Capacity),
          Post => Valid (Q)
                  and then Q.Capacity = Capacity
                  and then Q.Free_Count = Capacity
                  and then Q.In_Flight = 0
                  and then Q.Avail_Idx = 0
                  and then Q.Used_Seen = 0;

   --  Allocate one free descriptor index.
   procedure Alloc_Desc
     (Q  : in out Queue_Tracker;
      Id : out Desc_Index;
      OK : out Boolean)
     with Pre  => Valid (Q),
          Post => Valid (Q)
                  and then Q.Capacity = Q.Capacity'Old
                  and then (if OK then Natural (Id) < Q.Capacity
                                       and then Q.Allocated (Id)
                                       and then not Q.Allocated'Old (Id)
                                       and then Q.Free_Count = Q.Free_Count'Old - 1
                            else Q.Free_Count = Q.Free_Count'Old);

   --  Return an allocated descriptor index to the free pool.
   procedure Free_Desc
     (Q  : in out Queue_Tracker;
      Id : Desc_Index;
      OK : out Boolean)
     with Pre  => Valid (Q),
          Post => Valid (Q)
                  and then Q.Capacity = Q.Capacity'Old
                  and then (if OK then Natural (Id) < Q.Capacity
                                       and then not Q.Allocated (Id)
                                       and then Q.Allocated'Old (Id)
                                       and then Q.Free_Count = Q.Free_Count'Old + 1
                            else Q.Free_Count = Q.Free_Count'Old);

   --  Record submission of one head descriptor onto the available ring;
   --  returns the slot in avail.ring to write Head into before bumping avail.idx.
   procedure Note_Submit
     (Q    : in out Queue_Tracker;
      Slot : out Desc_Index;
      OK   : out Boolean)
     with Pre  => Valid (Q),
          Post => Valid (Q)
                  and then Q.Capacity = Q.Capacity'Old
                  and then (if OK then Natural (Slot) < Q.Capacity
                                       and then Q.In_Flight = Q.In_Flight'Old + 1
                                       and then Q.Avail_Idx = Q.Avail_Idx'Old + 1
                            else Q.In_Flight = Q.In_Flight'Old
                                 and then Q.Avail_Idx = Q.Avail_Idx'Old);

   --  Validate device-reported Used_Idx against our Used_Seen and Capacity.
   --  Returns Pending = number of new used entries, or Valid_Idx = False if
   --  the device advanced beyond Capacity (or beyond In_Flight).
   procedure Check_Used
     (Q         : Queue_Tracker;
      Used_Idx  : Unsigned_16;
      Pending   : out Natural;
      Valid_Idx : out Boolean)
     with Pre  => Valid (Q),
          Post => (if Valid_Idx then Pending <= Q.In_Flight
                                     and then Pending <= Q.Capacity
                   else Pending = 0);

   --  Advance Used_Seen by one entry and return the ring slot to read.
   procedure Take_Used
     (Q    : in out Queue_Tracker;
      Slot : out Desc_Index;
      OK   : out Boolean)
     with Pre  => Valid (Q),
          Post => Valid (Q)
                  and then Q.Capacity = Q.Capacity'Old
                  and then (if OK then Natural (Slot) < Q.Capacity
                                       and then Q.In_Flight = Q.In_Flight'Old - 1
                                       and then Q.Used_Seen = Q.Used_Seen'Old + 1
                            else Q.In_Flight = Q.In_Flight'Old
                                 and then Q.Used_Seen = Q.Used_Seen'Old);

   --  Validate a device-supplied Used_Elem.Id against Capacity.
   function Valid_Used_Id
     (Q  : Queue_Tracker;
      Id : Unsigned_32) return Boolean
     is (Valid (Q) and then Id < Unsigned_32 (Q.Capacity));

end CuBit.Virtio_Split_Queue;
