pragma Ada_2022;
with Spinlocks;
with BuddyAllocator;
with Process_Frames;
with Process_Pool;
with Virtmem;
with TextIO;
with DMA_Remapping;
package body Process.DMA is
   use type Records.Reference;
   use type Records.Arena;
   Arenas : array (ProcessID) of Records.Arena := [others => Records.No_Arena];
   Owned : array (ProcessID) of Records.List;
   Orphans : Records.List;
   Poison : Records.List;
   Poisoned : array (ProcessID) of Boolean := [others => False];
   Current : array (ProcessID) of Records.Reference := [others => null];
   Positions : array (ProcessID) of Retirement.Cursor;
   Registry_Lock : Spinlocks.Spinlock;
   Pending : array (ProcessID) of Boolean := [others => False];
   Active : array (ProcessID) of Boolean := [others => False];
   Next_PID : ProcessID := 1;
   procedure Enqueue (PID : ProcessID) is
   begin
      Spinlocks.enterCriticalSection (Registry_Lock);
      if PID /= NO_PROCESS and then not Active (PID) then
         Active (PID) := True;
         Pending (PID) := True;
      end if;
      Spinlocks.exitCriticalSection (Registry_Lock);
   end Enqueue;
   procedure Take_Ready (PID : out ProcessID) is
      Candidate : ProcessID;
   begin
      PID := NO_PROCESS;
      Spinlocks.enterCriticalSection (Registry_Lock);
      -- Bounded by the existing process namespace, not allocation count.
      for I in 1 .. Natural (ProcessID'Last) loop
         Candidate := Next_PID;
         Next_PID := (if Next_PID = ProcessID'Last then 1 else Next_PID + 1);
         if Pending (Candidate) then
            Pending (Candidate) := False;
            PID := Candidate;
            exit;
         end if;
      end loop;
      Spinlocks.exitCriticalSection (Registry_Lock);
   end Take_Ready;
   procedure Finish_Step (PID : ProcessID; Complete : Boolean) is
   begin
      Spinlocks.enterCriticalSection (Registry_Lock);
      Pending (PID) := not Complete and then not Poisoned (PID);
      -- A poisoned owner remains active but never queued: no automatic
      -- retry, duplicate wake, or PID reuse can turn rejection into progress.
      Active (PID) := not Complete or else Poisoned (PID);
      Spinlocks.exitCriticalSection (Registry_Lock);
   end Finish_Step;
   Metadata_Share_Divisor : constant Unsigned_64 := 1024;
   procedure Release_Owner (Physical_Page, Owner : Unsigned_64) is
   begin
      BuddyAllocator.releaseUserFrame (Virtmem.PhysAddress (Physical_Page), BuddyAllocator.Frame_Owner (Owner));
   end Release_Owner;
   procedure Free_Block (Physical : Unsigned_64; Order : Natural) is
   begin
      Process_Pool.Free_Run (Process_Frames.Make (Physical), Order);
   end Free_Block;
   procedure Reserve
     (PID : ProcessID; Order : Natural; Retained : Boolean;
      Item : out Ticket; Success : out Boolean) is
      Limit : constant Unsigned_64 :=
        Unsigned_64 (BuddyAllocator.getTotalBytes) / Metadata_Share_Divisor;
   begin
      Item := (Ref => null);
      Success := False;
      if PID = NO_PROCESS or else Order > Retirement.Allocation_Order'Last then return; end if;
      Spinlocks.enterCriticalSection (Registry_Lock);
      if Arenas (PID) = Records.No_Arena then
         Records.Open (proctab(PID).memoryAccount, Limit, Arenas (PID), Success);
         if not Success then
            Spinlocks.exitCriticalSection (Registry_Lock);
            return;
         end if;
      end if;
      Records.Reserve (Arenas (PID),
        (Physical => 0, Owner => Unsigned_64 (PID),
         Generation => Unsigned_64 (generationOf (PID)), Order => Order, Retained => Retained,
         Domain => 0),
        Limit, Item.Ref, Success);
      if not Success and then Records.Empty (Arenas (PID)) then
         Records.Close (Arenas (PID));
      end if;
      Spinlocks.exitCriticalSection (Registry_Lock);
   end Reserve;
   procedure Commit (Item : in out Ticket; Physical : Unsigned_64; Domain : Unsigned_64) is
      Data : Retirement.Allocation := Records.Value (Item.Ref);
   begin
      -- Both procedures are called while the target mailbox remains held.
      Data.Physical := Physical;
      Data.Domain := Domain;
      Spinlocks.enterCriticalSection (Registry_Lock);
      Records.Set_Value (Item.Ref, Data);
      Records.Push (Owned (ProcessID (Data.Owner)), Item.Ref);
      Item.Ref := null;
      Spinlocks.exitCriticalSection (Registry_Lock);
   end Commit;
   procedure Cancel (Item : in out Ticket) is
   begin
      Spinlocks.enterCriticalSection (Registry_Lock);
      if Item.Ref /= null then
         declare PID : constant ProcessID := ProcessID (Records.Value (Item.Ref).Owner); begin
            Records.Release (Item.Ref);
            if Records.Empty (Arenas (PID)) then Records.Close (Arenas (PID)); end if;
         end;
      end if;
      Spinlocks.exitCriticalSection (Registry_Lock);
   end Cancel;
   function Has_Records (PID : ProcessID) return Boolean is
      Result : Boolean;
   begin
      Spinlocks.enterCriticalSection (Registry_Lock);
      Result := Current (PID) /= null or else not Records.Empty (Owned (PID));
      Spinlocks.exitCriticalSection (Registry_Lock);
      return Result;
   end Has_Records;
   procedure Retire_Step
     (PID : ProcessID; CPU_And_Grants_Retired : Boolean; Complete : out Boolean) is
      Finished : Boolean;
   begin
      Complete := False;
      if PID = NO_PROCESS or else not CPU_And_Grants_Retired then return; end if;
      Spinlocks.enterCriticalSection (Registry_Lock);
      if Poisoned (PID) then
         Spinlocks.exitCriticalSection (Registry_Lock);
         return;
      end if;
      -- Called only after CPU/grant retirement. Detach the PID's handle now;
      -- live and orphan records keep their immutable original arena alive.
      Records.Close (Arenas (PID));
      if Current (PID) = null then
         Records.Pop (Owned (PID), Current (PID));
         declare Fresh : Retirement.Cursor; begin Positions (PID) := Fresh; end;
         -- IOMMU-001: out of the device's domain, IOTLB invalidated and
         -- waited for, before Step may free a frame. Retained blocks stay
         -- mapped: they are never freed.
         if Current (PID) /= null then
            declare
               Data : Retirement.Allocation := Records.Value (Current (PID));
               Released : Boolean;
            begin
               if Data.Domain /= 0 and then not Data.Retained then
                  DMA_Remapping.Unmap_Grant
                    (Data.Domain, Data.Physical, 2 ** Data.Order, Released);
                  if Released then
                     Data.Domain := 0;
                     Records.Set_Value (Current (PID), Data);
                  else
                     Poisoned (PID) := True;
                     Records.Push (Poison, Current (PID));
                     Current (PID) := null;
                     Records.Move (Owned (PID), Poison);
                     Spinlocks.exitCriticalSection (Registry_Lock);
                     TextIO.println ("DMA retirement: IOMMU unmap incomplete; backing and PID quarantined" &
                       ProcessID'Image (PID));
                     return;
                  end if;
               end if;
            end;
         end if;
      end if;
      if Current (PID) /= null then
         Retirement.Step (Records.Value (Current (PID)), Positions (PID), True, Finished);
         if Retirement.Rejected (Positions (PID)) then
            Poisoned (PID) := True;
            Records.Push (Poison, Current (PID));
            Current (PID) := null;
            Records.Move (Owned (PID), Poison);
            Spinlocks.exitCriticalSection (Registry_Lock);
            TextIO.println ("DMA retirement: poisoned record; backing and PID quarantined" &
              ProcessID'Image (PID));
            return;
         end if;
         if Finished then
            if Records.Value (Current (PID)).Retained then
               Records.Push (Orphans, Current (PID));
               Current (PID) := null;
            else
               Records.Release (Current (PID));
            end if;
         end if;
      end if;
      Complete := Current (PID) = null and then Records.Empty (Owned (PID));
      Spinlocks.exitCriticalSection (Registry_Lock);
   end Retire_Step;

   procedure Release_Quiesced
     (PID : ProcessID; Generation : Unsigned_64; Reclaimed : out Unsigned_64) is
      type Freed_Block is record
         Physical : Unsigned_64 := 0;
         Order    : Natural     := 0;
      end record;
      Batch_Max : constant := 64;
      Batch     : array (1 .. Batch_Max) of Freed_Block;
      Count     : Natural;
      More      : Boolean;
   begin
      Reclaimed := 0;
      if PID = NO_PROCESS or else Generation = 0 then
         return;
      end if;
      --  1. Flip Retained => False on any live Owned blocks for this exact
      --  incarnation so Retire_Step frees them upon exit.
      Spinlocks.enterCriticalSection (Registry_Lock);
      declare
         Keep : Records.List;
         Node : Records.Reference;
      begin
         loop
            Records.Pop (Owned (PID), Node);
            exit when Node = null;
            declare
               Data : Retirement.Allocation := Records.Value (Node);
            begin
               if Data.Retained and then Data.Owner = Unsigned_64 (PID)
                 and then Data.Generation = Generation
               then
                  Data.Retained := False;
                  Records.Set_Value (Node, Data);
                  Reclaimed := Reclaimed + 1;
               end if;
            end;
            Records.Push (Keep, Node);
         end loop;
         Records.Move (Keep, Owned (PID));
      end;
      Spinlocks.exitCriticalSection (Registry_Lock);

      --  2. Reclaim any blocks already retired into Orphans for this exact
      --  quiesced incarnation (whose page owner tags were already released by
      --  Retire_Step). Free physical runs outside Registry_Lock.
      loop
         Count := 0;
         More  := False;
         Spinlocks.enterCriticalSection (Registry_Lock);
         declare
            Keep : Records.List;
            Node : Records.Reference;
         begin
            loop
               Records.Pop (Orphans, Node);
               exit when Node = null;
               declare
                  Data : constant Retirement.Allocation := Records.Value (Node);
               begin
                  if Data.Retained and then Data.Domain = 0
                    and then Data.Owner = Unsigned_64 (PID)
                    and then Data.Generation = Generation
                  then
                     if Count < Batch_Max then
                        Count := Count + 1;
                        Batch (Count) := (Physical => Data.Physical, Order => Data.Order);
                        Records.Release (Node);
                        Reclaimed := Reclaimed + 1;
                     else
                        More := True;
                        Records.Push (Keep, Node);
                     end if;
                  else
                     Records.Push (Keep, Node);
                  end if;
               end;
            end loop;
            Records.Move (Keep, Orphans);
         end;
         Spinlocks.exitCriticalSection (Registry_Lock);
         for I in 1 .. Count loop
            Free_Block (Batch (I).Physical, Batch (I).Order);
         end loop;
         exit when not More or else Count = 0;
      end loop;
   end Release_Quiesced;

   Arena_Bytes    : constant Storage_Count :=
     Storage_Count ((Arenas'Size + System.Storage_Unit - 1) / System.Storage_Unit);
   Owned_Bytes    : constant Storage_Count :=
     Storage_Count ((Owned'Size + System.Storage_Unit - 1) / System.Storage_Unit);
   List_Bytes     : constant Storage_Count :=
     Storage_Count ((Orphans'Size + System.Storage_Unit - 1) / System.Storage_Unit);
   Poisoned_Bytes : constant Storage_Count :=
     Storage_Count ((Poisoned'Size + System.Storage_Unit - 1) / System.Storage_Unit);
   Current_Bytes  : constant Storage_Count :=
     Storage_Count ((Current'Size + System.Storage_Unit - 1) / System.Storage_Unit);
   Pos_Bytes      : constant Storage_Count :=
     Storage_Count ((Positions'Size + System.Storage_Unit - 1) / System.Storage_Unit);
   Flag_Bytes     : constant Storage_Count :=
     Storage_Count ((Pending'Size + System.Storage_Unit - 1) / System.Storage_Unit);

   type DMA_Wire is record
      W_Arenas   : Storage_Array (1 .. Arena_Bytes);
      W_Owned    : Storage_Array (1 .. Owned_Bytes);
      W_Orphans  : Storage_Array (1 .. List_Bytes);
      W_Poison   : Storage_Array (1 .. List_Bytes);
      W_Poisoned : Storage_Array (1 .. Poisoned_Bytes);
      W_Current  : Storage_Array (1 .. Current_Bytes);
      W_Pos      : Storage_Array (1 .. Pos_Bytes);
      W_Pending    : Storage_Array (1 .. Flag_Bytes);
      W_Active     : Storage_Array (1 .. Flag_Bytes);
      W_Next_PID   : ProcessID;
      W_Meta_Bytes : Unsigned_64;
   end record;

   function Hot_Swap_State_Bytes return Unsigned_64 is
     (Unsigned_64 (DMA_Wire'Size / System.Storage_Unit));

   procedure Export_Hot_Swap_State
     (Dest      : System.Address;
      Max_Bytes : Unsigned_64;
      Written   : out Unsigned_64)
   is
      Need : constant Unsigned_64 := Hot_Swap_State_Bytes;
   begin
      Written := 0;
      if Dest = System.Null_Address or else Max_Bytes < Need then
         return;
      end if;
      declare
         Wire : DMA_Wire with Import, Address => Dest;
      begin
         Util.memCopy (Wire.W_Arenas'Address,   Arenas'Address,    Arena_Bytes);
         Util.memCopy (Wire.W_Owned'Address,    Owned'Address,     Owned_Bytes);
         Util.memCopy (Wire.W_Orphans'Address,  Orphans'Address,   List_Bytes);
         Util.memCopy (Wire.W_Poison'Address,   Poison'Address,    List_Bytes);
         Util.memCopy (Wire.W_Poisoned'Address, Poisoned'Address,  Poisoned_Bytes);
         Util.memCopy (Wire.W_Current'Address,  Current'Address,   Current_Bytes);
         Util.memCopy (Wire.W_Pos'Address,      Positions'Address, Pos_Bytes);
         Util.memCopy (Wire.W_Pending'Address,  Pending'Address,   Flag_Bytes);
         Util.memCopy (Wire.W_Active'Address,   Active'Address,    Flag_Bytes);
         Wire.W_Next_PID   := Next_PID;
         Wire.W_Meta_Bytes := Records.Metadata_Bytes;
      end;
      Written := Need;
   end Export_Hot_Swap_State;

   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean)
   is
   begin
      OK := False;
      if Src = System.Null_Address or else Bytes /= Hot_Swap_State_Bytes then
         return;
      end if;
      Spinlocks.Initialize (Registry_Lock);
      declare
         Wire : DMA_Wire with Import, Address => Src;
      begin
         Util.memCopy (Arenas'Address,    Wire.W_Arenas'Address,   Arena_Bytes);
         Util.memCopy (Owned'Address,     Wire.W_Owned'Address,    Owned_Bytes);
         Util.memCopy (Orphans'Address,   Wire.W_Orphans'Address,  List_Bytes);
         Util.memCopy (Poison'Address,    Wire.W_Poison'Address,   List_Bytes);
         Util.memCopy (Poisoned'Address,  Wire.W_Poisoned'Address, Poisoned_Bytes);
         Util.memCopy (Current'Address,   Wire.W_Current'Address,  Current_Bytes);
         Util.memCopy (Positions'Address, Wire.W_Pos'Address,      Pos_Bytes);
         Util.memCopy (Pending'Address,   Wire.W_Pending'Address,  Flag_Bytes);
         Util.memCopy (Active'Address,    Wire.W_Active'Address,   Flag_Bytes);
         Next_PID := Wire.W_Next_PID;
         Records.Restore_Metadata_Bytes (Wire.W_Meta_Bytes);
      end;
      OK := True;
   end Adopt_Hot_Swap_State;
end Process.DMA;
