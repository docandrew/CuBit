pragma Ada_2022;
with Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.Virtio_Types; use CuBit.Virtio_Types;
with CuBit.Virtio_Split_Queue; use CuBit.Virtio_Split_Queue;

procedure Virtio_Tests is
   Passed, Failed : Natural := 0;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      if Condition then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   Q       : Queue_Tracker;
   Id1     : Desc_Index;
   Id2     : Desc_Index;
   Slot    : Desc_Index;
   Pending : Natural;
   OK      : Boolean;
begin
   Init (Q, 16);
   Check (Valid (Q) and then Q.Free_Count = 16 and then Q.In_Flight = 0, "init capacity 16");

   --  Allocate and free descriptors, check double-free rejection.
   Alloc_Desc (Q, Id1, OK);
   Check (OK and then Id1 = 0 and then Q.Free_Count = 15, "alloc first desc");
   Alloc_Desc (Q, Id2, OK);
   Check (OK and then Id2 = 1 and then Q.Free_Count = 14, "alloc second desc");
   Free_Desc (Q, Id1, OK);
   Check (OK and then Q.Free_Count = 15, "free first desc");
   Free_Desc (Q, Id1, OK);
   Check (not OK and then Q.Free_Count = 15, "reject double free");
   Free_Desc (Q, 20, OK);
   Check (not OK, "reject out-of-range free");

   --  16-bit wraparound across 65535 -> 0.
   Init (Q, 8);
   for Round in 1 .. 70_000 loop
      Note_Submit (Q, Slot, OK);
      if not OK then
         Check (False, "wrap submit");
         exit;
      end if;
      Check_Used (Q, Q.Avail_Idx, Pending, OK);
      if not OK or else Pending /= 1 then
         Check (False, "wrap check_used");
         exit;
      end if;
      Take_Used (Q, Slot, OK);
      if not OK then
         Check (False, "wrap take_used");
         exit;
      end if;
   end loop;
   Check (Q.In_Flight = 0 and then Q.Avail_Idx = Q.Used_Seen, "70000 wraparound rounds");

   --  Hostile device advancing Used_Idx beyond In_Flight.
   Note_Submit (Q, Slot, OK);
   Check (OK and then Q.In_Flight = 1, "submit 1 for hostile test");
   Check_Used (Q, Q.Used_Seen + 2, Pending, OK);
   Check (not OK and then Pending = 0, "reject used_idx > in_flight");
   Check_Used (Q, Q.Used_Seen + 100, Pending, OK);
   Check (not OK and then Pending = 0, "reject used_idx > capacity");

   --  Descriptor ID bounds check.
   Check (Valid_Used_Id (Q, 0) and then Valid_Used_Id (Q, 7), "valid used ids");
   Check (not Valid_Used_Id (Q, 8) and then not Valid_Used_Id (Q, 16#FFFF_FFFF#), "reject invalid used ids");

   --  Pair32 / Low32 / High32 round-trip.
   Check (Low32 (Pair32 (16#1234_5678#, 16#ABCD_EF01#)) = 16#1234_5678#, "Low32 round-trip");
   Check (High32 (Pair32 (16#1234_5678#, 16#ABCD_EF01#)) = 16#ABCD_EF01#, "High32 round-trip");

   Put_Line ("VirtIO split-queue tests:" & Natural'Image (Passed) & " passed," &
             Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Virtio_Tests;
