with Owned_Record_Tables;
with Capabilities;
with Owned_Memory_Layout;
with BuddyAllocator;
with Heap_Admission;
with Region_Release;
with TLB_Shootdown;
with Spinlocks;
with Process_Pool;
with Interrupt_Windows;
with Owned_Release_Walk;
with TextIO;
with Virtmem.Regions;
package body Process.Owned_Memory is
   package Policy renames Owned_Reservation_Policy;
   use type FrameLists.NodePtr;
   use type Policy.Page_Access;

   -- Building: a run being backed by a commit, or a record reserved for
   -- the upper part of a decommit's middle cut. Quarantined: a page-table
   -- retirement failed part way; the run keeps its frames (and the frame
   -- list keeps them for process exit) and is never retried piecemeal.
   type Phase is (Empty, Building, Live, Releasing, Quarantined);
   -- A Region is reserved address space (no RAM). A Run is a committed,
   -- page-backed part of one region: Count pages from Base, whose frames
   -- are consecutive in the owner's frame list, the highest page first
   -- (tryAddPage prepends, and a commit backs its pages upward), so
   -- First_Node is the highest page's frame and Last_Node the lowest's.
   -- Runs of a region never overlap (a commit is refused over any run).
   -- A Demand entry is a demand-zero subrange [Base, Base + Bytes) of a
   -- region with strict W^X access Demand_Mode (0 physical frames upfront;
   -- pages fault in on first touch via Try_Fault_Page). Explicit regions
   -- (CuAlloc) have no Demand entries, preserving use-after-decommit faults.
   type Entry_Kind is (Region, Run, Demand);
   subtype Slot is Positive range 1 .. 65_536;
   type Entry_Record is record
      Status : Phase := Empty;
      Kind : Entry_Kind := Region;
      Parent : Natural range 0 .. Slot'Last := 0;    -- a run's or demand's region
      Owner : ProcessID := NO_PROCESS;
      Generation : Capabilities.Generation := 0;
      Region_ID : Unsigned_64 := 0;
      Base, Bytes : Unsigned_64 := 0;                -- a run's Bytes: Count pages
      Count : Natural := 0;
      First_Node, Last_Node : FrameLists.NodePtr := null;
      -- Demand-zero access mode (Demand entries only; never RWX).
      Demand_Mode  : Policy.Page_Access := Policy.Inaccessible;
      -- Kernel-verified read-only seal (Region only): non-zero solely while
      -- every page of the region is committed, hardware read-only, and
      -- unpinned. Mutation_Seq increments on every range mutation or writable
      -- wrap so concurrent edits between multi-step Make_Read_Only prevent
      -- stale seals.
      RO_Seal_ID   : Unsigned_64 := 0;
      Mutation_Seq : Unsigned_64 := 0;
   end record;
   -- Process-local metadata ceilings; backing is allocated on demand and
   -- returned when its block becomes empty. No shared fixed record pool.
   procedure Allocate_Metadata (Bytes : Positive; Address : out System.Address) is
   begin BuddyAllocator.alloc (BuddyAllocator.getOrder (Storage_Count (Bytes)), Address); end;
   procedure Free_Metadata (Bytes : Positive; Address : System.Address) is
   begin BuddyAllocator.free (BuddyAllocator.getOrder (Storage_Count (Bytes)), Address); end;
   package Records is new Owned_Record_Tables
     (Entry_Record, Slot'Last, 24, Allocate_Metadata, Free_Metadata);
   Tables : array (ProcessID) of aliased Records.Table;
   function Entries (PID : ProcessID; Index : Slot) return Records.Reference is
     (Records.Get (Tables(PID), Index));
   Registry_Lock : Spinlocks.Spinlock;
   Next_Region_ID : Unsigned_64 := 0;
   Next_RO_Seal_ID : Unsigned_64 := 0;
   function New_Region_ID return Unsigned_64 is
   begin
      Next_Region_ID := Next_Region_ID + 1;
      return Next_Region_ID;
   end New_Region_ID;
   function New_RO_Seal_ID return Unsigned_64 is
   begin
      Next_RO_Seal_ID := Next_RO_Seal_ID + 1;
      if Next_RO_Seal_ID = 0 then
         Next_RO_Seal_ID := 1;
      end if;
      return Next_RO_Seal_ID;
   end New_RO_Seal_ID;
   procedure Lock is
   begin Spinlocks.enterCriticalSection (Registry_Lock); end Lock;
   procedure Unlock is
   begin Spinlocks.exitCriticalSection (Registry_Lock); end Unlock;

   Page : constant Unsigned_64 := Policy.Page_Bytes;
   function Bytes_Of (Pages : Natural) return Unsigned_64 is (Unsigned_64 (Pages) * Page);

   function Physical_Conflict (Base, Bytes : Unsigned_64) return Boolean is
      Node : FrameLists.NodePtr;
   begin
      if Bytes = 0 or else Bytes > Unsigned_64'Last - Base then return True; end if;
      for PID in ProcessID loop
       for Index of Records.Iterate (Tables(PID)'Access) loop
        declare
         Item : Entry_Record renames Entries(PID, Index).Value.all;
        begin
         if Item.Status /= Empty and then Item.Kind = Run then
            Node := Item.First_Node;
            for I in 1 .. Item.Count loop
               if Node = null then return True; end if;
               declare
                  Frame : constant Unsigned_64 := Unsigned_64 (Node.element);
               begin
                  if Base < Frame + Page and then Frame < Base + Bytes then return True; end if;
               end;
               Node := Node.next;
            end loop;
         end if;
        end;
       end loop;
      end loop;
      return False;
   end Physical_Conflict;

   -- The run's frames are still a contiguous segment of the owner's frame
   -- list, in descending address order, and the Pages pages below its
   -- highest Skip each map their frame; when they reach its lowest page,
   -- the segment ends at Last_Node. A step checks only the pages it
   -- changes or frees, so a step of a long release, decommit or access
   -- change costs its own pages, not the whole run's.
   function Inventory_Valid (Item : Entry_Record; Skip, Pages : Natural) return Boolean is
      Node : FrameLists.NodePtr := proctab(Item.Owner).frames.head;
      Position : Natural := 0;
   begin
      if Item.Kind /= Run or Item.Count = 0 or Item.First_Node = null
        or Pages = 0 or Skip > Item.Count or Pages > Item.Count - Skip
      then return False; end if;
      for I in 1 .. proctab(Item.Owner).frames.length loop
         if Node = Item.First_Node then Position := I; exit; end if;
         Node := Node.next;
      end loop;
      if Position = 0 or else Item.Count > proctab(Item.Owner).frames.length - Position + 1
      then return False; end if;
      for I in 0 .. Skip + Pages - 1 loop
         if I >= Skip and then not Virtmem.Regions.Matches
           (addrtab(proctab(Item.Owner).pgTable),
            Integer_Address (Item.Base) + Integer_Address (Item.Count - I - 1) * 4096,
            Virtmem.PFN (Node.element / 4096)) then return False; end if;
         if I = Item.Count - 1 then return Node = Item.Last_Node; end if;
         Node := Node.next;
      end loop;
      return True;
   end Inventory_Valid;

   -- Policy.Run_Split in the frame-list's terms (a run's Count).
   type Run_Cut is record
      Lower, Dropped, Upper : Natural := 0;
   end record;
   function Cut_Of (Item : Entry_Record; Address, Bytes : Unsigned_64) return Run_Cut is
      Split : constant Policy.Run_Split :=
        Policy.Split (Item.Base, Policy.Page_Count (Item.Count), Address, Bytes);
   begin
      return (Natural (Split.Lower), Natural (Split.Dropped), Natural (Split.Upper));
   end Cut_Of;

   -- Drop the Cut.Dropped pages of run Index (Policy.Split), keeping its
   -- Cut.Lower and Cut.Upper pages as runs. Order: every PTE removed, then
   -- the TLBs invalidated, then the frames detached from the frame list
   -- and freed (Region_Release); freeing returns each frame's quota charge,
   -- deferred while a grant pins it. The run keeps the lower part (or the
   -- upper one when there is no lower); Spare, a record the caller
   -- reserved, takes the upper part of a middle cut. On failure the run is
   -- quarantined with all its frames, and Spare is left for the caller.
   procedure Drop (PID : ProcessID; Index : Slot; Cut : Run_Cut;
                   Spare : Natural; Success : out Boolean;
                   Unmapped : Boolean := False) is
      Item : Entry_Record renames Entries(PID, Index).Value.all;
      Drop_Base : constant Unsigned_64 := Item.Base + Bytes_Of (Cut.Lower);
      Upper_Base : constant Unsigned_64 := Drop_Base + Bytes_Of (Cut.Dropped);
      Highest : constant FrameLists.NodePtr := Item.First_Node;
      Upper_Last, Drop_First, Drop_Last, Lower_First : FrameLists.NodePtr := null;
      Node : FrameLists.NodePtr;
      Freed : FrameLists.List := (null, null, 0, 0);
      -- Unmapped: the caller already cleared the pages' entries and
      -- completed a TLB round since (Release); only the frames go.
      procedure Unmap (Page_Index : Natural; OK : out Boolean) is
      begin
         if Unmapped then
            OK := Virtmem.tableWalk
              (Integer_Address (Drop_Base) + Integer_Address (Page_Index) * 4096,
               addrtab(proctab(PID).pgTable)) = 0;
            return;
         end if;
         Virtmem.unmapPage (Integer_Address (Drop_Base) + Integer_Address (Page_Index) * 4096,
                            addrtab(proctab(PID).pgTable), OK);
      end Unmap;
      procedure Synchronize (OK : out Boolean) is
      begin
         if not Unmapped then
            TLB_Shootdown.Invalidate_Address_Space
              (Unsigned_64 (rootPhysical (PID)), Drop_Base, Cut.Dropped);
         end if;
         OK := True;
      end Synchronize;
      procedure Free (OK : out Boolean) is
      begin
         FrameLists.detachRange (proctab(PID).frames, Drop_First, Drop_Last,
                                 Cut.Dropped, Freed, OK);
         if not OK then return; end if;
         publishOwnedBytes (PID);
         while Freed.length > 0 loop
            BuddyAllocator.freeFrame (FrameLists.front (Freed));
            FrameLists.popFront (Freed);
         end loop;
      end Free;
      package Retirement is new Region_Release (Unmap, Synchronize, Free);
      use type Retirement.Phase;
      Attempt : Retirement.Attempt;
   begin
      Success := False;
      if Cut.Dropped = 0 or else Cut.Lower + Cut.Dropped + Cut.Upper /= Item.Count
        or else (Cut.Lower > 0 and Cut.Upper > 0 and Spare = 0)
        or else not Inventory_Valid (Item, Cut.Upper, Cut.Dropped)
      then
         Item.Status := Quarantined;
         return;
      end if;
      -- Frame-list positions, highest page first: Upper, Dropped, Lower.
      Node := Highest;
      for Position in 0 .. Item.Count - 1 loop
         if Position + 1 = Cut.Upper then Upper_Last := Node; end if;
         if Position = Cut.Upper then Drop_First := Node; end if;
         if Position + 1 = Cut.Upper + Cut.Dropped then Drop_Last := Node; end if;
         if Position = Cut.Upper + Cut.Dropped then Lower_First := Node; end if;
         -- Nothing below the first kept lower page is needed: a release
         -- steps down a long run from its top (Release), one step each.
         exit when Position = Cut.Upper + Cut.Dropped;
         Node := Node.next;
      end loop;
      Item.Status := Quarantined;
      Retirement.Apply (Attempt, Cut.Dropped, True);
      if Retirement.State (Attempt) /= Retirement.Released then return; end if;
      Success := True;
      if Cut.Lower = 0 and Cut.Upper = 0 then
         Records.Release (Tables(PID), Index);
         return;
      end if;
      if Cut.Lower > 0 then
         Item.First_Node := Lower_First;
         Item.Count := Cut.Lower;
         if Cut.Upper > 0 then
            Entries(PID, Spare).Value.all :=
              (Status => Live, Kind => Run, Parent => Item.Parent, Owner => Item.Owner,
               Generation => Item.Generation, Region_ID => New_Region_ID, Base => Upper_Base,
               Bytes => Bytes_Of (Cut.Upper), Count => Cut.Upper,
               First_Node => Highest, Last_Node => Upper_Last,
               others => <>);
         end if;
      else
         -- The record's table key stays its old base; Find_Base orders by
         -- regions only, so a run's key is never used for placement.
         Item.Base := Upper_Base;
         Item.Last_Node := Upper_Last;
         Item.Count := Cut.Upper;
      end if;
      Item.Bytes := Bytes_Of (Item.Count);
      Item.Status := Live;
   end Drop;

   function Is_Run_Of (Item : Entry_Record; Region_Index : Slot) return Boolean is
     (Item.Status /= Empty and then Item.Kind = Run and then Item.Parent = Region_Index);

   function Is_Demand_Of (Item : Entry_Record; Region_Index : Slot) return Boolean is
     (Item.Status = Live and then Item.Kind = Demand and then Item.Parent = Region_Index);

   function Cuts (Item : Entry_Record; Address, Bytes : Unsigned_64) return Boolean is
     (Item.Count > 0 and then Policy.Overlaps (Item.Base, Policy.Page_Count (Item.Count), Address, Bytes));

   function Cuts_Demand (Item : Entry_Record; Address, Bytes : Unsigned_64) return Boolean is
     (Item.Kind = Demand and then Item.Bytes > 0 and then Bytes > 0
      and then Address < Item.Base + Item.Bytes and then Item.Base < Address + Bytes);

   function Has_Demand_Overlap
     (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64) return Boolean is
   begin
      for I of Records.Iterate (Tables(PID)'Access) loop
         if Is_Demand_Of (Entries(PID, I).Value.all, Region_Index)
           and then Cuts_Demand (Entries(PID, I).Value.all, Address, Bytes)
         then
            return True;
         end if;
      end loop;
      return False;
   end Has_Demand_Overlap;

   function Is_Demand_Page
     (PID : ProcessID; Region_Index : Slot; Page_Addr : Unsigned_64) return Boolean is
   begin
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Demand_Of (Item, Region_Index)
              and then Page_Addr >= Item.Base
              and then Page_Addr - Item.Base < Item.Bytes
            then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Is_Demand_Page;

   -- The lowest free range of Bytes in the aperture whose base is a
   -- multiple of Alignment (a page multiple), or 0. Runs lie inside their
   -- regions, so only regions take part.
   function Find_Base (PID : ProcessID; Bytes, Alignment : Unsigned_64) return Unsigned_64 is
      use Owned_Reservation_Policy;
      Candidate : Unsigned_64 := Align_Up (Owned_Memory_Layout.First, Alignment);
   begin
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Item.Kind = Region then
               if Candidate = 0 or else Candidate > Owned_Memory_Layout.Limit - Bytes then return 0; end if;
               if Candidate <= Item.Base and then Bytes <= Item.Base - Candidate then
                  return Candidate;
               end if;
               Candidate := Align_Up (Unsigned_64'Max (Candidate, Item.Base + Item.Bytes), Alignment);
            end if;
         end;
      end loop;
      return (if Candidate /= 0 and then Candidate <= Owned_Memory_Layout.Limit - Bytes then Candidate
              else 0);
   end Find_Base;

   -- Refused reservations and commits go to the kernel log (BUG-009: a
   -- refused commit left no trace, and the allocator's null reached
   -- libgcc): the first Logged_Refusals in full, then every
   -- Refusal_Sample'th, with the running count.
   Logged_Refusals : constant := 32;
   Refusal_Sample : constant := 1_024;
   Refusals_Seen : Natural := 0 with Atomic;
   function Count_Refusal return Natural is
      Seen : constant Natural := Refusals_Seen;
   begin
      if Seen < Natural'Last then
         Refusals_Seen := Seen + 1;
      end if;
      return Seen + 1;
   end Count_Refusal;
   function Logged (Count : Natural) return Boolean is
     (Count <= Logged_Refusals or else Count mod Refusal_Sample = 0);

   procedure Reserve (PID : ProcessID; Bytes, Alignment : Unsigned_64; Base : out Unsigned_64;
                      Why : out Owned_Memory_ABI.Refusal) is
      Candidate : Unsigned_64 := 0;
      Index : Records.Id := 0;
      Admitted : Boolean;
   begin
      Base := 0;
      Why := Owned_Memory_ABI.Invalid_Range;
      if PID = NO_PROCESS then return; end if;
      if not Policy.Valid_Capacity (Bytes) or else not Policy.Valid_Alignment (Alignment) then
         Why := (if not Policy.Valid_Alignment (Alignment) then Owned_Memory_ABI.Invalid_Alignment
                 elsif Bytes > Policy.Maximum_Reserved_Bytes and then Bytes mod Page = 0
                 then Owned_Memory_ABI.Too_Large
                 else Owned_Memory_ABI.Invalid_Range);
         if Logged (Count_Refusal) then TextIO.println
           ("owned-memory: reserve refused pid=" & Natural'Image (Natural (PID)) &
            " bytes=" & Unsigned_64'Image (Bytes) & " alignment=" & Unsigned_64'Image (Alignment) &
            " reason=invalid-size-or-alignment"); end if;
         return;
      end if;
      Lock;
      lockAddressSpace (PID);
      Admitted := proctab(PID).admitted;
      if Admitted then
         Candidate := Find_Base (PID, Bytes, Policy.Effective_Alignment (Alignment));
         if Candidate /= 0 then
            Records.Insert (Tables(PID), Candidate,
              (Status => Live, Kind => Region, Owner => PID,
               Generation => generationOf (PID), Region_ID => New_Region_ID,
               Base => Candidate, Bytes => Bytes, others => <>), Index);
            if Index /= 0 then Base := Candidate; end if;
         end if;
      end if;
      unlockAddressSpace (PID);
      Unlock;
      Why := (if not Admitted then Owned_Memory_ABI.Not_Admitted
              elsif Candidate = 0 then Owned_Memory_ABI.No_Address_Space
              else Owned_Memory_ABI.No_Record);
      if Base = 0 and then Logged (Count_Refusal) then
         -- As a refused commit: no address range, or no record.
         TextIO.println
           ("owned-memory: reserve refused pid=" & Natural'Image (Natural (PID)) &
            " bytes=" & Unsigned_64'Image (Bytes) &
            " reason=" & (if not Admitted then "process-not-admitted"
                          elsif Candidate = 0 then "no-address-range" else "no-region-record"));
      end if;
   end Reserve;

   -- Back every page of [Address, Address + Bytes) with a fresh zero page,
   -- read/write. Refused if any run of the region overlaps the range: a
   -- page is never mapped twice. A run that ends at Address and whose
   -- frames lead the frame list grows in place (one record for a region
   -- grown upward in steps); otherwise the range is a new run. All or
   -- nothing: the pages this call backed are dropped again on failure.
   -- Hand-off (huge pages): a commit of a 2 MiB-aligned, 2 MiB-multiple
   -- range is where a 2 MiB leaf could be chosen automatically, with no
   -- new parameter; that needs a run kind with one frame per 2 MiB and a
   -- Drop that splits a leaf, so it is not done here (ABI-002 results).
   -- Why a commit was refused (BUG-009: a commit refused left no trace, and
   -- the allocator's null reached libgcc). Page: tryAddPage's answer.
   -- (MEM-007) Also why a decommit or access change was refused; each maps
   -- to the typed reason the caller gets (Owned_Memory_ABI, To_ABI).
   type Commit_Refusal is
     (No_Refusal, No_Region, Not_Admitted, Overlaps_Backed, No_Tracking_Capacity,
      No_Run_Record, Page_Refused, Process_Gone, Not_Backed_Range, Retire_Failed,
      Execute_Not_Permitted);
   Last_Refusal : Commit_Refusal := No_Refusal;
   Last_Page_Result : Page_Allocation_Result := Page_Added;

   -- The kernel has no enumeration images (No_Enumeration_Maps).
   function Name (Why : Commit_Refusal) return String is
     (case Why is
        when No_Refusal => "none",
        when No_Region => "no-live-region",
        when Not_Admitted => "not-admitted",
        when Overlaps_Backed => "overlaps-backed-pages",
        when No_Tracking_Capacity => "no-frame-tracking-capacity",
        when No_Run_Record => "no-run-record",
        when Page_Refused => "page-refused",
        when Process_Gone => "process-not-admitted",
        when Not_Backed_Range => "pages-not-committed",
        when Retire_Failed => "retirement-failed",
        when Execute_Not_Permitted => "execute-not-permitted");
   function Name (Why : Page_Allocation_Result) return String is
     (case Why is
        when Page_Added => "added",
        when Frame_Tracking_Full => "frame-tracking-full",
        when Frame_Quota_Full => "frame-quota-full",
        when Physical_Memory_Exhausted => "physical-memory-exhausted",
        when Tracking_Storage_Exhausted => "tracking-storage-exhausted",
        when Frame_Ownership_Failed => "frame-ownership-failed",
        when Page_Table_Exhausted => "page-table-exhausted",
        when Mapping_Already_Present => "mapping-already-present");

   -- The reason the caller is told (Owned_Memory_ABI).
   function To_ABI (Why : Commit_Refusal; Page_Answer : Page_Allocation_Result)
                    return Owned_Memory_ABI.Refusal is
     (case Why is
        when No_Refusal | No_Region => Owned_Memory_ABI.No_Region,
        when Not_Admitted => Owned_Memory_ABI.Invalid_Range,
        when Overlaps_Backed => Owned_Memory_ABI.Already_Backed,
        when No_Tracking_Capacity | No_Run_Record => Owned_Memory_ABI.No_Record,
        when Process_Gone => Owned_Memory_ABI.Not_Admitted,
        when Not_Backed_Range => Owned_Memory_ABI.Not_Backed,
        when Retire_Failed => Owned_Memory_ABI.Retirement_Failed,
        when Execute_Not_Permitted => Owned_Memory_ABI.Not_Permitted,
        when Page_Refused =>
          (case Page_Answer is
             when Frame_Quota_Full => Owned_Memory_ABI.Over_Quota,
             when Frame_Tracking_Full => Owned_Memory_ABI.No_Record,
             when Mapping_Already_Present => Owned_Memory_ABI.Already_Backed,
             when Frame_Ownership_Failed => Owned_Memory_ABI.Retirement_Failed,
             when Page_Added | Physical_Memory_Exhausted | Tracking_Storage_Exhausted |
                  Page_Table_Exhausted => Owned_Memory_ABI.Out_Of_Memory));

   -- Remove/split any Demand entries of Region_Index overlapping [Address, Address + Bytes).
   procedure Clear_Demand
     (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64;
      Success : out Boolean)
   is
      Range_End : constant Unsigned_64 := Address + Bytes;
      Middle_Base : Unsigned_64 := 0;
      Middle_Bytes : Unsigned_64 := 0;
      Middle_Mode : Policy.Page_Access := Policy.Inaccessible;
      Spare : Records.Id := 0;
   begin
      Success := False;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Demand_Of (Item, Region_Index) and then Cuts_Demand (Item, Address, Bytes) then
               if Item.Base < Address and then Range_End < Item.Base + Item.Bytes then
                  Middle_Base := Range_End;
                  Middle_Bytes := (Item.Base + Item.Bytes) - Range_End;
                  Middle_Mode := Item.Demand_Mode;
                  exit;
               end if;
            end if;
         end;
      end loop;
      if Middle_Base /= 0 then
         Records.Insert (Tables(PID), Middle_Base,
           (Status => Building, Kind => Demand, Parent => Region_Index, Owner => PID,
            Generation => generationOf (PID), Region_ID => New_Region_ID,
            Base => Middle_Base, Bytes => Middle_Bytes, Demand_Mode => Middle_Mode,
            others => <>), Spare);
         if Spare = 0 then
            Last_Refusal := No_Run_Record;
            return;
         end if;
      end if;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Demand_Of (Item, Region_Index) and then Cuts_Demand (Item, Address, Bytes) then
               declare
                  Item_End : constant Unsigned_64 := Item.Base + Item.Bytes;
               begin
                  if Item.Base >= Address and then Item_End <= Range_End then
                     Records.Release (Tables(PID), I);
                  elsif Item.Base < Address and then Range_End < Item_End then
                     Item.Bytes := Address - Item.Base;
                     Entries(PID, Spare).Status := Live;
                     exit;
                  elsif Item.Base < Address then
                     Item.Bytes := Address - Item.Base;
                  else
                     Item.Base := Range_End;
                     Item.Bytes := Item_End - Range_End;
                  end if;
               end;
            end if;
         end;
      end loop;
      if Spare /= 0 and then Entries(PID, Spare).Status = Building then
         Records.Release (Tables(PID), Spare);
      end if;
      Success := True;
   end Clear_Demand;

   -- Install Demand_Mode over [Address, Address + Bytes), coalescing with
   -- adjacent Demand entries of the same mode so record count stays bounded.
   procedure Set_Demand
     (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64;
      Mode : Policy.Page_Access; Success : out Boolean)
   is
      Range_End : constant Unsigned_64 := Address + Bytes;
      Lower_Idx, Upper_Idx : Natural := 0;
      Fresh : Records.Id := 0;
   begin
      Clear_Demand (PID, Region_Index, Address, Bytes, Success);
      if not Success then
         return;
      end if;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Demand_Of (Item, Region_Index) and then Item.Demand_Mode = Mode then
               if Item.Base + Item.Bytes = Address then
                  Lower_Idx := I;
               elsif Item.Base = Range_End then
                  Upper_Idx := I;
               end if;
            end if;
         end;
      end loop;
      if Lower_Idx /= 0 and then Upper_Idx /= 0 then
         Entries(PID, Lower_Idx).Bytes :=
           Entries(PID, Lower_Idx).Bytes + Bytes + Entries(PID, Upper_Idx).Bytes;
         Records.Release (Tables(PID), Upper_Idx);
      elsif Lower_Idx /= 0 then
         Entries(PID, Lower_Idx).Bytes := Entries(PID, Lower_Idx).Bytes + Bytes;
      elsif Upper_Idx /= 0 then
         Entries(PID, Upper_Idx).Base := Address;
         Entries(PID, Upper_Idx).Bytes := Entries(PID, Upper_Idx).Bytes + Bytes;
      else
         Records.Insert (Tables(PID), Address,
           (Status => Live, Kind => Demand, Parent => Region_Index, Owner => PID,
            Generation => generationOf (PID), Region_ID => New_Region_ID,
            Base => Address, Bytes => Bytes, Demand_Mode => Mode, others => <>), Fresh);
         if Fresh = 0 then
            Last_Refusal := No_Run_Record;
            Success := False;
            return;
         end if;
      end if;
      Success := True;
   end Set_Demand;

   procedure Commit (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64;
                     Success : out Boolean) is
      Index : Records.Id := 0;
      Extending : Boolean := False;
      Before, Added : Natural := 0;
      Storage : Process_Frames.Process_Frame;
      Result : Page_Allocation_Result;
      Capacity : Natural;
      Undone : Boolean;
   begin
      Success := False;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Run_Of (Item, Region_Index) then
               if Cuts (Item, Address, Bytes) then
                  Last_Refusal := Overlaps_Backed;
                  return;
               end if;
               if Item.Status = Live and then Item.Count > 0
                 and then Policy.Adjoins (Item.Base, Policy.Page_Count (Item.Count), Address)
                 and then Item.First_Node = proctab(PID).frames.head
               then
                  Index := I;
                  Extending := True;
               end if;
            end if;
         end;
      end loop;
      Capacity := Heap_Admission.Expanded_Capacity
        (Positive'Max (1, proctab(PID).frames.length),
         Natural (Bytes / Page) + Natural (proctab(PID).stackSize / 4096) +
           INITIAL_HEAP_FRAME_HEADROOM);
      if Capacity = 0 then
         Last_Refusal := No_Tracking_Capacity;
         return;
      end if;
      if not Extending then
         Records.Insert (Tables(PID), Address,
           (Status => Building, Kind => Run, Parent => Region_Index, Owner => PID,
            Generation => generationOf (PID), Region_ID => New_Region_ID,
            Base => Address, others => <>), Index);
         if Index = 0 then
            Last_Refusal := No_Run_Record;
            return;
         end if;
      end if;
      Before := Entries(PID, Index).Count;
      proctab(PID).frames.capacity := Natural'Max (Capacity, proctab(PID).frames.capacity);
      for Page_Index in 0 .. Natural (Bytes / Page) - 1 loop
         tryAddPage (proctab(PID), To_Address (Integer_Address (Address) +
                       Integer_Address (Page_Index) * 4096), Storage, Result);
         if Result /= Page_Added then
            Last_Refusal := Page_Refused;
            Last_Page_Result := Result;
            Added := Entries(PID, Index).Count - Before;
            if Added > 0 then
               -- A new run is dropped whole (and its record released); an
               -- extended one goes back to its Before pages. A failed drop
               -- quarantines the run with its frames, kept until exit.
               Drop (PID, Index, (Lower => Before, Dropped => Added, Upper => 0), 0, Undone);
            elsif not Extending then
               Records.Release (Tables(PID), Index);
            end if;
            return;
         end if;
         declare
            Item : Entry_Record renames Entries(PID, Index).Value.all;
         begin
            if Item.Count = 0 then Item.Last_Node := proctab(PID).frames.head; end if;
            Item.First_Node := proctab(PID).frames.head;
            Item.Count := Item.Count + 1;
            Item.Bytes := Bytes_Of (Item.Count);
         end;
      end loop;
      Entries(PID, Index).Status := Live;
      Success := True;
   end Commit;

   -- Drop every backed page of [Address, Address + Bytes); the range stays
   -- reserved. Every run it cuts must be live, checked before any change.
   -- Runs are disjoint, so only a range strictly inside one run cuts it in
   -- the middle; that cut's upper part needs a record, reserved first, so
   -- a refusal changes nothing.
   procedure Decommit (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64;
                       Success : out Boolean) is
      Spare : Records.Id := 0;
      Cut : Run_Cut;
      Middle_Base : Unsigned_64 := 0;
      Dropped : Boolean;
   begin
      Success := False;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Run_Of (Item, Region_Index) and then Cuts (Item, Address, Bytes) then
               if Item.Status /= Live then Last_Refusal := Retire_Failed; return; end if;
               Cut := Cut_Of (Item, Address, Bytes);
               if Cut.Lower > 0 and Cut.Upper > 0 then Middle_Base := Address + Bytes; end if;
            end if;
         end;
      end loop;
      if Middle_Base /= 0 then
         Records.Insert (Tables(PID), Middle_Base,
           (Status => Building, Kind => Run, Parent => Region_Index, Owner => PID,
            Generation => generationOf (PID), Region_ID => New_Region_ID,
            Base => Middle_Base, others => <>), Spare);
         if Spare = 0 then
            Last_Refusal := No_Run_Record;
            return;
         end if;
      end if;
      Success := True;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Run_Of (Item, Region_Index) and then Item.Status = Live
              and then Cuts (Item, Address, Bytes)
            then
               Cut := Cut_Of (Item, Address, Bytes);
               Drop (PID, I, Cut, Spare, Dropped);
               Success := Success and Dropped;
               if not Dropped then Last_Refusal := Retire_Failed; end if;
               -- A middle cut is the only run the range touches.
               exit when Cut.Lower > 0 and Cut.Upper > 0;
            end if;
         end;
      end loop;
      if Spare /= 0 and then Entries(PID, Spare).Status = Building then
         Records.Release (Tables(PID), Spare);
      end if;
   end Decommit;

   -- Set the access of every page of [Address, Address + Bytes), which must
   -- all be committed (the runs cutting it cover it exactly). Revoke before
   -- installing, so no CPU keeps a wider translation; retain backing on
   -- every failure. Existing grants are unchanged.
   procedure Set_Access (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64;
                         Wanted : Policy.Page_Access; Success : out Boolean;
                         All_Unpinned : in out Boolean;
                         Require_Full_Coverage : Boolean := True) is
      -- Strict W^X: never writable and executable simultaneously.
      Selected : constant Virtmem.Regions.Access_Mode :=
        (case Wanted is
           when Policy.Inaccessible => Virtmem.Regions.Inaccessible,
           when Policy.Read_Only    => Virtmem.Regions.Read_Only,
           when Policy.Read_Write   => Virtmem.Regions.Read_Write,
           when Policy.Read_Execute => Virtmem.Regions.Read_Execute);
      Check_Pins : constant Boolean := Wanted = Policy.Read_Only;
      Covered : Natural := 0;
      procedure Change (Item : Entry_Record; Access_Value : Virtmem.Regions.Access_Mode;
                        OK : out Boolean; Scan_Pins : Boolean := False) is
         Node : FrameLists.NodePtr := Item.First_Node;
         Address_Of_Page : Unsigned_64;
         Changed : Boolean;
      begin
         OK := True;
         -- Highest page first, as the frame list runs; done below the range.
         for I in reverse 0 .. Item.Count - 1 loop
            Address_Of_Page := Item.Base + Bytes_Of (I);
            exit when Address_Of_Page < Address;
            if Address_Of_Page - Address < Bytes then
               if Scan_Pins and then All_Unpinned
                 and then BuddyAllocator.isFramePinned (Node.element)
               then
                  All_Unpinned := False;
               end if;
               Virtmem.Regions.Set_Access
                 (addrtab(proctab(PID).pgTable), Integer_Address (Address_Of_Page),
                  Virtmem.PFN (Node.element / 4096), Access_Value, Changed);
               OK := OK and Changed;
            end if;
            Node := Node.next;
         end loop;
      end Change;
      OK : Boolean;
   begin
      Success := False;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Run_Of (Item, Region_Index) and then Cuts (Item, Address, Bytes) then
               if Item.Status /= Live then Last_Refusal := Retire_Failed; return; end if;
               declare
                  Cut : constant Run_Cut := Cut_Of (Item, Address, Bytes);
               begin
                  if not Inventory_Valid (Item, Cut.Upper, Cut.Dropped) then
                     Item.Status := Quarantined;
                     Last_Refusal := Retire_Failed;
                     return;
                  end if;
               end;
               Covered := Covered + Cut_Of (Item, Address, Bytes).Dropped;
            end if;
         end;
      end loop;
      if Require_Full_Coverage and then Bytes_Of (Covered) /= Bytes then
         Last_Refusal := Not_Backed_Range;
         return;
      end if;
      Success := True;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Run_Of (Item, Region_Index) and then Cuts (Item, Address, Bytes) then
               declare
                  Cut      : constant Run_Cut := Cut_Of (Item, Address, Bytes);
                  Cut_Base : constant Unsigned_64 := Item.Base + Bytes_Of (Cut.Lower);
                  Root     : constant Unsigned_64 := Unsigned_64 (rootPhysical (PID));
               begin
                  Item.Status := Quarantined;
                  Change (Item, Virtmem.Regions.Inaccessible, OK);
                  TLB_Shootdown.Invalidate_Address_Space (Root, Cut_Base, Cut.Dropped);
                  if OK and Wanted /= Policy.Inaccessible then
                     --  All leaves are now P=0 and retired on every active CPU;
                     --  x86-64 never caches non-present leaf PTEs (SDM 3A 4.10.2.3),
                     --  so installing the P=1 target mode needs no second shootdown.
                     Change (Item, Selected, OK, Scan_Pins => Check_Pins);
                  end if;
                  if OK then
                     Item.Status := Live;
                  else
                     Success := False;
                     Last_Refusal := Retire_Failed;
                  end if;
               end;
            end if;
         end;
      end loop;
   end Set_Access;

   -- Before a decommit or access change goes in steps, under the locks:
   -- what the one-step call checks before it changes anything, over the
   -- whole range. Every run that cuts the range is live, and for an access
   -- change (Covered) the runs back every page of it. Reports the exact
   -- Commit_Refusal (Not_Backed_Range vs Retire_Failed) so multi-step
   -- mprotect (> Step_Bytes) on an uncommitted MAP_NORESERVE region gets
   -- Owned_Memory_ABI.Not_Backed and commits cleanly instead of No_Region.
   procedure Check_Range_Acceptable
     (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64;
      Covered : Boolean; OK : out Boolean; Why : out Commit_Refusal) is
      Backed : Natural := 0;
   begin
      OK := False;
      Why := No_Refusal;
      for I of Records.Iterate (Tables(PID)'Access) loop
         declare
            Item : Entry_Record renames Entries(PID, I).Value.all;
         begin
            if Is_Run_Of (Item, Region_Index) and then Cuts (Item, Address, Bytes) then
               if Item.Status /= Live then
                  Why := Retire_Failed;
                  return;
               end if;
               Backed := Backed + Cut_Of (Item, Address, Bytes).Dropped;
            end if;
         end;
      end loop;
      if Covered and then Bytes_Of (Backed) /= Bytes then
         Why := Not_Backed_Range;
         return;
      end if;
      OK := True;
   end Check_Range_Acceptable;

   -- Whether any run of the region backs a page of [Address, Address +
   -- Bytes): a commit of the whole range is then refused before its first
   -- step, so a refusal changes nothing.
   function Range_Backed (PID : ProcessID; Region_Index : Slot; Address, Bytes : Unsigned_64)
                          return Boolean is
   begin
      for I of Records.Iterate (Tables(PID)'Access) loop
         if Is_Run_Of (Entries(PID, I).Value.all, Region_Index)
           and then Cuts (Entries(PID, I).Value.all, Address, Bytes)
         then
            return True;
         end if;
      end loop;
      return False;
   end Range_Backed;

   -- A refused commit, in the kernel log: which process, where, how much
   -- and why. No lock is held here. Last_Refusal and Last_Page_Result are
   -- read unlocked: diagnostics only.
   procedure Report_Refused_Commit (PID : ProcessID; Address, Bytes : Unsigned_64) is
      Seen : constant Natural := Count_Refusal;
   begin
      if Logged (Seen) then
         TextIO.println
           ("owned-memory: commit refused pid=" & Natural'Image (Natural (PID)) &
            " address=" & Unsigned_64'Image (Address) & " bytes=" & Unsigned_64'Image (Bytes) &
            " reason=" & Name (Last_Refusal) &
            (if Last_Refusal = Page_Refused then " page=" & Name (Last_Page_Result) else "") &
            " refusals=" & Natural'Image (Seen));
         if Last_Refusal = Page_Refused
           and then Last_Page_Result = Physical_Memory_Exhausted
           and then (Seen = 1 or else Seen mod Refusal_Sample = 0)
         then
            TextIO.println
              ("owned-memory: physical-memory-exhausted free-frames=" &
               Natural'Image (BuddyAllocator.getFreeFrames));
            for Holder in ProcessID loop
               if proctab (Holder).frames.length > 0 then
                  TextIO.println
                    ("  frames=" & Natural'Image (proctab (Holder).frames.length) &
                     " pid=" & Natural'Image (Holder) &
                     " " & proctab (Holder).name);
               end if;
            end loop;
         end if;
      end if;
   end Report_Refused_Commit;

   -- Drop committed runs of [Address, Address + Bytes) in bounded steps while
   -- preserving Demand entries (used by Discard_Range for demand-zero MADV_DONTNEED).
   procedure Decommit_Runs_Only
     (PID : ProcessID; Address, Bytes : Unsigned_64;
      Success : out Boolean; Why : out Owned_Memory_ABI.Refusal)
   is
      Pages_Per_Range_Step : constant := 4096;
      Step_Bytes : constant Unsigned_64 := Pages_Per_Range_Step * Page;
      Top, Step_Base : Unsigned_64;
      Region_Index : Natural;
      Step_OK : Boolean;
   begin
      Success := False;
      Why := Owned_Memory_ABI.Invalid_Range;
      if PID = NO_PROCESS or else Bytes = 0 or else Bytes mod Page /= 0
        or else Address mod Page /= 0 or else Address > Unsigned_64'Last - Bytes
      then
         return;
      end if;
      Top := Address + Bytes;
      loop
         Step_Base := (if Top - Address > Step_Bytes then Top - Step_Bytes else Address);
         Spinlocks.enterCriticalSection (grantLock);
         Lock;
         lockAddressSpace (PID);
         Region_Index := 0;
         Step_OK := False;
         if proctab(PID).admitted then
            for I of Records.Iterate (Tables(PID)'Access) loop
               declare
                  Item : Entry_Record renames Entries(PID, I).Value.all;
               begin
                  if Item.Status = Live and then Item.Kind = Region and then Item.Owner = PID
                    and then Item.Generation = generationOf (PID)
                    and then Policy.Within (Item.Base, Item.Bytes, Step_Base, Top - Step_Base)
                  then
                     Region_Index := I;
                     exit;
                  end if;
               end;
            end loop;
         end if;
         Last_Refusal := (if Region_Index /= 0 then No_Refusal
                          elsif not proctab(PID).admitted then Process_Gone else No_Region);
         if Region_Index /= 0 then
            Entries(PID, Region_Index).RO_Seal_ID := 0;
            Entries(PID, Region_Index).Mutation_Seq :=
              Entries(PID, Region_Index).Mutation_Seq + 1;
            Decommit (PID, Region_Index, Step_Base, Top - Step_Base, Step_OK);
         end if;
         if not Step_OK then
            Why := To_ABI (Last_Refusal, Last_Page_Result);
         end if;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         if not Step_OK then
            return;
         end if;
         exit when Step_Base = Address;
         Top := Step_Base;
         Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
      end loop;
      Success := True;
   end Decommit_Runs_Only;

   procedure Discard_Range (PID : ProcessID; Address, Bytes : Unsigned_64;
                            Success : out Boolean; Why : out Owned_Memory_ABI.Refusal);

   procedure Change_Range (PID : ProcessID; Address, Bytes : Unsigned_64;
                           Operation : Owned_Reservation_Policy.Range_Operation;
                           Success : out Boolean; Why : out Owned_Memory_ABI.Refusal) is
      -- A commit whose frames another CPU took between Prepare and the
      -- locks gives the locks back and prepares again, up to this many
      -- times; the last attempt goes ahead and may launder or grow under
      -- the locks (one batch, one region), so the commit still succeeds.
      Commit_Attempts : constant := 8;
      -- A decommit or access change of a larger range goes in steps of
      -- this many pages (16 MiB), highest first, each under the locks with
      -- one targeted TLB round, the locks given back and an interrupt window
      -- opened between steps. A step that fails ends the call; the steps
      -- before it stay done.
      Pages_Per_Range_Step : constant := 4096;
      Step_Bytes : constant Unsigned_64 := Pages_Per_Range_Step * Page;
      -- A commit of any size goes in locked steps of at most
      -- Policy.Maximum_Commit_Bytes (MEM-007): Frames is the step's.
      Frames : Natural := 0;
      Is_Commit : constant Boolean := Policy."=" (Operation, Policy.Commit);
      Is_Make_RO : constant Boolean := Policy."=" (Operation, Policy.Make_Read_Only);
      Is_Demand : constant Boolean := Policy.Is_Demand_Operation (Operation);
      Short : Boolean := False;
      Fast_Unbacked : Boolean := False;
      Seal_Candidate : Boolean := Is_Make_RO;
      Seal_Region_Index : Natural := 0;
      Seal_Region_ID : Unsigned_64 := 0;
      Seal_Mutation_Seq : Unsigned_64 := 0;
      Seal_All_Unpinned : Boolean := True;

      -- One locked step over [From, From + Length); First_Step: the first
      -- of several, which checks the whole range first (Range_Acceptable).
      procedure Locked_Attempt (From, Length : Unsigned_64; Last_Attempt : Boolean;
                                First_Step : Boolean := False;
                                Seal_Start : Boolean := False) is
         Region_Index : Natural := 0;
      begin
         Short := False;
         Success := False;
         -- Exclude grant acquisition throughout mapping changes and rollback.
         Spinlocks.enterCriticalSection (grantLock);
         Lock;
         lockAddressSpace (PID);
         if proctab(PID).admitted then
            for I of Records.Iterate (Tables(PID)'Access) loop
               declare
                  Item : Entry_Record renames Entries(PID, I).Value.all;
               begin
                  if Item.Status = Live and then Item.Kind = Region and then Item.Owner = PID
                    and then Item.Generation = generationOf (PID)
                    and then Policy.Within (Item.Base, Item.Bytes, From, Length)
                  then Region_Index := I; exit; end if;
               end;
            end loop;
         end if;
         Last_Refusal := (if Region_Index /= 0 then No_Refusal
                          elsif not proctab(PID).admitted then Process_Gone else No_Region);
         if Region_Index /= 0 and then First_Step then
            if not Policy.Within (Entries(PID, Region_Index).Base, Entries(PID, Region_Index).Bytes,
                                  Address, Bytes)
            then
               Last_Refusal := No_Region;
               Region_Index := 0;
            elsif Is_Commit then
               if Range_Backed (PID, Region_Index, Address, Bytes) then
                  Last_Refusal := Overlaps_Backed;
                  Region_Index := 0;
               end if;
            else
               declare
                  Range_OK   : Boolean;
                  Range_Why  : Commit_Refusal;
                  Has_Demand : constant Boolean :=
                    Has_Demand_Overlap (PID, Region_Index, Address, Bytes);
                  Need_Full  : constant Boolean :=
                    not Policy."=" (Operation, Policy.Decommit)
                    and then not Is_Demand
                    and then not (Policy."=" (Operation, Policy.Make_Inaccessible) and then Has_Demand);
               begin
                  Check_Range_Acceptable
                    (PID, Region_Index, Address, Bytes,
                     Covered => Need_Full,
                     OK      => Range_OK,
                     Why     => Range_Why);
                  if not Range_OK then
                     Last_Refusal := Range_Why;
                     Region_Index := 0;
                  end if;
               end;
            end if;
         end if;
         if Region_Index /= 0 then
            -- Any range operation clears an existing read-only seal.
            declare
               Reg : Entry_Record renames Entries(PID, Region_Index).Value.all;
            begin
               Reg.RO_Seal_ID := 0;
               if Is_Make_RO then
                  if Seal_Start then
                     if Reg.Base = Address and then Reg.Bytes = Bytes then
                        Reg.Mutation_Seq := Reg.Mutation_Seq + 1;
                        Seal_Region_Index := Region_Index;
                        Seal_Region_ID := Reg.Region_ID;
                        Seal_Mutation_Seq := Reg.Mutation_Seq;
                     else
                        Seal_Candidate := False;
                     end if;
                  elsif Seal_Candidate then
                     if Region_Index /= Seal_Region_Index
                       or else Reg.Region_ID /= Seal_Region_ID
                       or else Reg.Mutation_Seq /= Seal_Mutation_Seq
                     then
                        Seal_Candidate := False;
                     end if;
                  end if;
               else
                  Reg.Mutation_Seq := Reg.Mutation_Seq + 1;
               end if;
            end;
            case Operation is
               when Policy.Commit =>
                  if not Policy.Commit_Admitted
                    (Entries(PID, Region_Index).Base, Entries(PID, Region_Index).Bytes, From, Length)
                  then
                     Last_Refusal := Not_Admitted;
                  elsif not Last_Attempt and then BuddyAllocator.poolCleanFrames < Frames then
                     -- Laundering or growing here would zero and run a
                     -- TLB round under grantLock, which every CPU's
                     -- waits take: try again after preparing unlocked.
                     Short := True;
                  else
                     Commit (PID, Region_Index, From, Length, Success);
                  end if;
               when Policy.Decommit =>
                  declare
                     Demand_OK : Boolean;
                  begin
                     Decommit (PID, Region_Index, From, Length, Success);
                     if Success then
                        Clear_Demand (PID, Region_Index, From, Length, Demand_OK);
                        Success := Demand_OK;
                     end if;
                  end;
               when Policy.Make_Inaccessible =>
                  declare
                     Has_Demand : constant Boolean :=
                       Has_Demand_Overlap (PID, Region_Index, From, Length);
                     Demand_OK : Boolean;
                  begin
                     Set_Access (PID, Region_Index, From, Length, Policy.Inaccessible,
                                 Success, Seal_All_Unpinned,
                                 Require_Full_Coverage => not Has_Demand);
                     if Success and then Has_Demand then
                        Clear_Demand (PID, Region_Index, From, Length, Demand_OK);
                        Success := Demand_OK;
                     end if;
                  end;
               when Policy.Make_Read_Only | Policy.Make_Read_Write =>
                  Set_Access (PID, Region_Index, From, Length, Policy.Access_Of (Operation),
                              Success, Seal_All_Unpinned);
               when Policy.Make_Read_Execute =>
                  if not proctab(PID).allowOwnedExecute then
                     Last_Refusal := Execute_Not_Permitted;
                  else
                     Set_Access (PID, Region_Index, From, Length, Policy.Read_Execute,
                                 Success, Seal_All_Unpinned);
                  end if;
               when Policy.Demand_Read_Only | Policy.Demand_Read_Write | Policy.Demand_Read_Execute =>
                  if Policy."=" (Operation, Policy.Demand_Read_Execute)
                    and then not proctab(PID).allowOwnedExecute
                  then
                     Last_Refusal := Execute_Not_Permitted;
                  else
                     declare
                        Mode : constant Policy.Page_Access := Policy.Access_Of (Operation);
                        Demand_OK : Boolean;
                     begin
                        Set_Access (PID, Region_Index, From, Length, Mode,
                                    Success, Seal_All_Unpinned,
                                    Require_Full_Coverage => False);
                        if Success then
                           Set_Demand (PID, Region_Index, From, Length, Mode, Demand_OK);
                           Success := Demand_OK;
                        end if;
                     end;
                  end if;
               when Policy.Discard =>
                  -- Discard_Range's own steps; never a locked attempt.
                  null;
            end case;
         end if;
         -- Why, while the locks still serialize Last_Refusal.
         if not Success and then not Short then
            Why := To_ABI (Last_Refusal, Last_Page_Result);
         end if;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
      end Locked_Attempt;

      Top, Step_Base : Unsigned_64;
      Done, Length : Unsigned_64 := 0;
      Rolled_Back : Boolean;
      Undo_Why : Owned_Memory_ABI.Refusal;
   begin
      Success := False;
      Why := Owned_Memory_ABI.Invalid_Range;
      if PID = NO_PROCESS then return; end if;
      if Policy."=" (Operation, Policy.Discard) then
         Discard_Range (PID, Address, Bytes, Success, Why);
         return;
      end if;
      if Is_Commit then
         -- Any size, in one call (MEM-007): the kernel commits the range in
         -- locked steps of at most Policy.Maximum_Commit_Bytes, upward, the
         -- locks given back and an interrupt window opened between steps
         -- (the first step checks that no page of the whole range is
         -- backed). Each step extends the run the one before it made, so
         -- the range is one run unless another thread's commit came between
         -- them. All or nothing: when a step is refused, the pages the
         -- steps before it backed are decommitted again.
         if Bytes = 0 or else Bytes mod Page /= 0 or else Address mod Page /= 0
           or else Address > Unsigned_64'Last - Bytes
         then
            Why := Owned_Memory_ABI.Invalid_Range;
            if Logged (Count_Refusal) then
               TextIO.println ("owned-memory: commit refused pid=" & Natural'Image (Natural (PID)) &
                               " address=" & Unsigned_64'Image (Address) &
                               " bytes=" & Unsigned_64'Image (Bytes) & " reason=invalid-range");
            end if;
            return;
         end if;
         loop
            Length := Unsigned_64'Min (Bytes - Done, Policy.Maximum_Commit_Bytes);
            Frames := Natural (Length / Page);
            for Attempt in 1 .. Commit_Attempts loop
               -- A step's frames are made clean first, with no lock held:
               -- the laundering and any pool growth (zeroing, TLB rounds)
               -- stay out of the locked step, which every CPU's wait path
               -- contends for.
               Process_Pool.Prepare (Frames);
               Locked_Attempt (Address + Done, Length, Last_Attempt => Attempt = Commit_Attempts,
                               First_Step => Done = 0);
               exit when not Short;
               Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
            end loop;
            exit when not Success;
            Done := Done + Length;
            exit when Done = Bytes;
            Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
         end loop;
         if not Success then
            Report_Refused_Commit (PID, Address, Bytes);
            if Done > 0 then
               -- Undo the steps already done (a decommit, in its own steps).
               Change_Range (PID, Address, Done, Policy.Decommit, Rolled_Back, Undo_Why);
               if not Rolled_Back then
                  TextIO.println ("owned-memory: a refused commit's first steps were not undone pid=" &
                                  Natural'Image (Natural (PID)) & " address=" & Unsigned_64'Image (Address) &
                                  " bytes=" & Unsigned_64'Image (Done) & " reason=" &
                                  Unsigned_64'Image (Owned_Memory_ABI.Refusal_Word (Undo_Why)));
               end if;
            end if;
         end if;
      elsif Bytes <= Step_Bytes or else Address > Unsigned_64'Last - Bytes
        or else Address mod Page /= 0 or else Bytes mod Page /= 0
      then
         -- One step (or a range the locked step refuses as it is). Keep
         -- First_Step => False so Set_Access reports Not_Backed_Range rather
         -- than No_Region on uncommitted ranges (mprotect relies on it).
         Locked_Attempt (Address, Bytes, Last_Attempt => True,
                         First_Step => False, Seal_Start => True);
      else
         -- Fast O(1) path for large unbacked Demand / Decommit / Make_Inaccessible
         -- ranges (e.g. 512 MiB or 64 GiB reservations with zero committed runs):
         -- avoids looping in 16 MiB steps when there are no PTEs to touch.
         if Is_Demand or else Policy."=" (Operation, Policy.Decommit)
           or else Policy."=" (Operation, Policy.Make_Inaccessible)
         then
            Spinlocks.enterCriticalSection (grantLock);
            Lock;
            lockAddressSpace (PID);
            if proctab(PID).admitted then
               for I of Records.Iterate (Tables(PID)'Access) loop
                  declare
                     Item : Entry_Record renames Entries(PID, I).Value.all;
                  begin
                     if Item.Status = Live and then Item.Kind = Region and then Item.Owner = PID
                       and then Item.Generation = generationOf (PID)
                       and then Policy.Within (Item.Base, Item.Bytes, Address, Bytes)
                     then
                        Fast_Unbacked := not Range_Backed (PID, I, Address, Bytes);
                        exit;
                     end if;
                  end;
               end loop;
            end if;
            unlockAddressSpace (PID);
            Unlock;
            Spinlocks.exitCriticalSection (grantLock);
         end if;
         if Fast_Unbacked then
            Locked_Attempt (Address, Bytes, Last_Attempt => True,
                            First_Step => False, Seal_Start => True);
         else
            Top := Address + Bytes;
            loop
               Step_Base := (if Top - Address > Step_Bytes then Top - Step_Bytes else Address);
               Locked_Attempt (Step_Base, Top - Step_Base, Last_Attempt => True,
                               First_Step => Top = Address + Bytes,
                               Seal_Start => Top = Address + Bytes);
               exit when not Success or else Step_Base = Address;
               Top := Step_Base;
               Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
            end loop;
         end if;
      end if;

      -- Stamp a monotonic kernel read-only seal if the whole region was
      -- transitioned to Read_Only with zero external pins and no concurrent
      -- mutation occurred between steps.
      if Success and then Is_Make_RO and then Seal_Candidate
        and then Seal_All_Unpinned and then Seal_Region_Index /= 0
      then
         Spinlocks.enterCriticalSection (grantLock);
         Lock;
         if proctab(PID).admitted
           and then Records.Present (Tables(PID), Seal_Region_Index)
         then
            declare
               Reg : Entry_Record renames Entries(PID, Seal_Region_Index).Value.all;
               Backed_Pages : Unsigned_64 := 0;
               Runs_OK : Boolean := True;
            begin
               if Reg.Status = Live and then Reg.Kind = Region
                 and then Reg.Owner = PID and then Reg.Generation = generationOf (PID)
                 and then Reg.Region_ID = Seal_Region_ID
                 and then Reg.Mutation_Seq = Seal_Mutation_Seq
                 and then Reg.Base = Address and then Reg.Bytes = Bytes
               then
                  for I of Records.Iterate (Tables(PID)'Access) loop
                     declare
                        Item : Entry_Record renames Entries(PID, I).Value.all;
                     begin
                        if Is_Run_Of (Item, Seal_Region_Index) then
                           if Item.Status /= Live then
                              Runs_OK := False;
                              exit;
                           end if;
                           Backed_Pages := Backed_Pages + Unsigned_64 (Item.Count);
                        end if;
                     end;
                  end loop;
                  if Runs_OK and then Backed_Pages * Page = Reg.Bytes then
                     Reg.RO_Seal_ID := New_RO_Seal_ID;
                  end if;
               end if;
            end;
         end if;
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
      end if;
   end Change_Range;

   -- Discard (MEM-007, K12; MADV_DONTNEED): every committed page of
   -- [Address, Address + Bytes) reads zero from then on and keeps its access
   -- (read/write, read-only or inaccessible); reserved pages stay reserved
   -- and access is never upgraded. Across regions and the holes between
   -- them, as Release; a range that touches no region is refused
   -- (No_Region). Each step takes one segment, the highest left, at most
   -- Discard_Step_Pages committed pages of one run with one access, found
   -- under the locks:
   -- it is decommitted, committed again (fresh zero pages, read/write) and
   -- given its access back, each in Change_Range's own bounded steps. Fresh
   -- frames rather than zeroing in place: a page granted to another
   -- process keeps the receiver's view (its pin), as a decommit does, and a
   -- user frame is not in the kernel's linear map to clear. A refused
   -- recommit (no memory) leaves the segment decommitted and says why.
   procedure Discard_Range (PID : ProcessID; Address, Bytes : Unsigned_64;
                            Success : out Boolean; Why : out Owned_Memory_ABI.Refusal) is
      Discard_Step_Pages : constant := 4096;
      Cursor : Unsigned_64;
      Touched : Boolean := False;
      Seg_Base, Seg_Bytes : Unsigned_64;
      Seg_Access : Virtmem.Regions.Access_Mode;
      Seg_Is_Demand : Boolean := False;
      Found_Region : Boolean;
      Changed : Boolean;

      procedure Take_Locks is
      begin
         Spinlocks.enterCriticalSection (grantLock);
         Lock;
         lockAddressSpace (PID);
      end Take_Locks;
      procedure Drop_Locks is
      begin
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
      end Drop_Locks;

      -- Under the locks: the next segment, the highest below Cursor (the
      -- range is walked downward, as a run's frames are listed, highest
      -- page first). Seg_Bytes 0: none in this step (Cursor moves down past
      -- a region part with nothing committed). Found_Region: a region
      -- overlaps what is left of the range, [Address, Cursor).
      procedure Next_Segment is
         Region_Index, Run_Index : Natural := 0;
         Run_Base, Run_End, Low, High, Top, Page_Address : Unsigned_64 := 0;
         Node : FrameLists.NodePtr;
         Mode : Virtmem.Regions.Access_Mode;
         Mapped : Boolean;
      begin
         Seg_Bytes := 0;
         Seg_Is_Demand := False;
         Found_Region := False;
         Seg_Access := Virtmem.Regions.Read_Write;
         -- The highest live region overlapping [Address, Cursor).
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Item.Status = Live and then Item.Kind = Region and then Item.Owner = PID
                 and then Item.Generation = generationOf (PID)
                 and then Item.Base < Cursor and then Item.Base + Item.Bytes > Address
                 and then (Region_Index = 0 or else Item.Base > Entries(PID, Region_Index).Base)
               then
                  Region_Index := I;
               end if;
            end;
         end loop;
         if Region_Index = 0 then return; end if;
         Found_Region := True;
         Low := Unsigned_64'Max (Address, Entries(PID, Region_Index).Base);
         High := Unsigned_64'Min (Cursor, Entries(PID, Region_Index).Base + Entries(PID, Region_Index).Bytes);
         -- Its highest live run reaching into [Low, High).
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Is_Run_Of (Item, Region_Index) and then Item.Status = Live
                 and then Item.Count > 0
                 and then Item.Base < High and then Item.Base + Bytes_Of (Item.Count) > Low
                 and then (Run_Index = 0 or else Item.Base > Entries(PID, Run_Index).Base)
               then
                  Run_Index := I;
               end if;
            end;
         end loop;
         if Run_Index = 0 then
            -- Nothing committed in this region's part: on below it.
            Cursor := Low;
            return;
         end if;
         Run_Base := Entries(PID, Run_Index).Base;
         Run_End := Run_Base + Bytes_Of (Entries(PID, Run_Index).Count);
         Top := Unsigned_64'Min (High, Run_End);
         -- The frame of the segment's highest page: skip the run's pages
         -- above Top (its frames are listed highest page first).
         Node := Entries(PID, Run_Index).First_Node;
         Page_Address := Run_End - Page;
         while Page_Address >= Top and then Node /= null loop
            Node := Node.next;
            Page_Address := Page_Address - Page;
         end loop;
         if Node = null then return; end if;
         Virtmem.Regions.Current_Access
           (addrtab(proctab(PID).pgTable), Integer_Address (Page_Address),
            Virtmem.PFN (Node.element / 4096), Seg_Access, Mapped);
         if not Mapped then return; end if;
         Seg_Is_Demand := Is_Demand_Page (PID, Region_Index, Page_Address);
         -- Down while the access and demand-zero state stay the same, within
         -- the run, the range and the step's bound.
         Seg_Bytes := Page;
         loop
            exit when Page_Address <= Unsigned_64'Max (Low, Run_Base)
              or else Seg_Bytes >= Discard_Step_Pages * Page;
            Node := Node.next;
            exit when Node = null;
            Virtmem.Regions.Current_Access
              (addrtab(proctab(PID).pgTable), Integer_Address (Page_Address - Page),
               Virtmem.PFN (Node.element / 4096), Mode, Mapped);
            exit when not Mapped or else Virtmem.Regions."/=" (Mode, Seg_Access)
              or else Is_Demand_Page (PID, Region_Index, Page_Address - Page) /= Seg_Is_Demand;
            Page_Address := Page_Address - Page;
            Seg_Bytes := Seg_Bytes + Page;
         end loop;
         Seg_Base := Page_Address;
      end Next_Segment;

      function Operation_Of (Mode : Virtmem.Regions.Access_Mode) return Policy.Range_Operation is
        (case Mode is
           when Virtmem.Regions.Inaccessible => Policy.Make_Inaccessible,
           when Virtmem.Regions.Read_Only    => Policy.Make_Read_Only,
           when Virtmem.Regions.Read_Write   => Policy.Make_Read_Write,
           when Virtmem.Regions.Read_Execute => Policy.Make_Read_Execute);
   begin
      Success := False;
      Why := Owned_Memory_ABI.Invalid_Range;
      if PID = NO_PROCESS or else Bytes = 0 or else Bytes mod Page /= 0
        or else Address mod Page /= 0 or else Address > Unsigned_64'Last - Bytes
      then
         return;
      end if;
      Cursor := Address + Bytes;
      while Cursor > Address loop
         Take_Locks;
         Next_Segment;
         Drop_Locks;
         Touched := Touched or else Found_Region;
         exit when not Found_Region;
         if Seg_Bytes > 0 then
            if Seg_Is_Demand then
               -- Demand-zero MADV_DONTNEED / MADV_FREE: return physical frames
               -- immediately while keeping the Demand entry intact so any
               -- future touch faults in fresh zero pages on demand.
               Decommit_Runs_Only (PID, Seg_Base, Seg_Bytes, Changed, Why);
               if not Changed then return; end if;
            else
               Change_Range (PID, Seg_Base, Seg_Bytes, Policy.Decommit, Changed, Why);
               if not Changed then return; end if;
               Change_Range (PID, Seg_Base, Seg_Bytes, Policy.Commit, Changed, Why);
               if not Changed then return; end if;
               if Virtmem.Regions."/=" (Seg_Access, Virtmem.Regions.Read_Write) then
                  Change_Range (PID, Seg_Base, Seg_Bytes, Operation_Of (Seg_Access), Changed, Why);
                  if not Changed then return; end if;
               end if;
            end if;
            Cursor := Seg_Base;
            Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
         end if;
      end loop;
      Success := Touched;
      if not Touched then
         Why := Owned_Memory_ABI.No_Region;
      end if;
   end Discard_Range;

   -- A whole region: exact base and capacity.
   procedure Release_Region (PID : ProcessID; Base, Bytes : Unsigned_64; Success : out Boolean;
                             Why : out Owned_Memory_ABI.Refusal) is
      Region_Index : Natural := 0;
      Region_Serial : Unsigned_64 := 0;
      Reclaimed : Boolean;

      -- Region_Index still names this release's exclusive transition while
      -- no lock was held.
      function Still_Ours return Boolean is
        (Records.Present (Tables(PID), Region_Index)
         and then Entries(PID, Region_Index).Status = Releasing
         and then Entries(PID, Region_Index).Kind = Region
         and then Entries(PID, Region_Index).Owner = PID
         and then Entries(PID, Region_Index).Generation = generationOf (PID)
         and then Entries(PID, Region_Index).Region_ID = Region_Serial
         and then Entries(PID, Region_Index).Base = Base
         and then Entries(PID, Region_Index).Bytes = Bytes);

      procedure Take_Locks is
      begin
         Spinlocks.enterCriticalSection (grantLock);
         Lock;
         lockAddressSpace (PID);
      end Take_Locks;
      procedure Drop_Locks is
      begin
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
      end Drop_Locks;

      -- The region's run with the lowest base at or above From, or 0.
      function Run_From (From : Unsigned_64) return Natural is
         Found : Natural := 0;
      begin
         for I of Records.Iterate (Tables(PID)'Access) loop
            if Is_Run_Of (Entries(PID, I).Value.all, Region_Index)
              and then Entries(PID, I).Base >= From
              and then (Found = 0 or else Entries(PID, I).Base < Entries(PID, Found).Base)
            then
               Found := I;
            end if;
         end loop;
         return Found;
      end Run_From;

      -- Phase 1, under the locks: clear the entries of at most
      -- Pages_Per_Locked_Step pages, continuing at (Next_Base, Next_Page);
      -- the frames stay the process's. Done when every run is unmapped.
      Next_Base : Unsigned_64 := 0;
      Next_Page : Natural := 0;
      procedure Unmap_Step (Done, Failed : out Boolean) is
         Child : constant Natural := Run_From (Next_Base);
         OK : Boolean;
         Last : Natural;
      begin
         Done := Child = 0;
         Failed := False;
         if Done then return; end if;
         if Entries(PID, Child).Base /= Next_Base then
            Next_Base := Entries(PID, Child).Base;
            Next_Page := 0;
         end if;
         Last := Natural'Min (Entries(PID, Child).Count,
                              Next_Page + Policy.Pages_Per_Locked_Step);
         for Page_Index in Next_Page .. Last - 1 loop
            Virtmem.unmapPage (Integer_Address (Next_Base) + Integer_Address (Page_Index) * 4096,
                               addrtab(proctab(PID).pgTable), OK);
            if not OK then
               Entries(PID, Child).Status := Quarantined;
               Entries(PID, Region_Index).Status := Quarantined;
               Failed := True;
               return;
            end if;
         end loop;
         if Last >= Entries(PID, Child).Count then
            -- This run is done: the next one has a higher base.
            Next_Base := Next_Base + 1;
            Next_Page := 0;
         else
            Next_Page := Last;
         end if;
      end Unmap_Step;

      -- Phase 3, under the locks: free at most Pages_Per_Locked_Step frames
      -- of the (unmapped, flushed) runs, the highest pages of one run
      -- first. Done when no run is left (the region record is then
      -- released); Failed when a run's retirement failed (it stays
      -- quarantined, with the region).
      procedure Free_Step (Done, Failed : out Boolean) is
         Child : constant Natural := Run_From (0);
      begin
         Done := False;
         Failed := False;
         if Child = 0 then
            for I of Records.Iterate (Tables(PID)'Access) loop
               if Is_Demand_Of (Entries(PID, I).Value.all, Region_Index) then
                  Records.Release (Tables(PID), I);
               end if;
            end loop;
            Records.Release (Tables(PID), Region_Index);
            Done := True;
            return;
         end if;
         declare
            Count : constant Natural := Entries(PID, Child).Count;
            Taken : constant Natural := Natural'Min (Count, Policy.Pages_Per_Locked_Step);
         begin
            if Count = 0 then
               Records.Release (Tables(PID), Child);
               return;
            end if;
            Drop (PID, Child, (Lower => Count - Taken, Dropped => Taken, Upper => 0), 0, Reclaimed,
                  Unmapped => True);
            Failed := not Reclaimed;
            if Failed then Entries(PID, Region_Index).Status := Quarantined; end if;
         end;
      end Free_Step;

      -- Give the locks back and take them again: every CPU's wait and
      -- grant paths take grantLock, so one locked step is the longest a
      -- release holds them up. The break is an interrupt window of
      -- Interrupt_Windows.Lock_Break_Us (spinning waiters take the locks;
      -- without the window a 64 MiB release held off this CPU's
      -- interrupts, the audio controller's and the timer's, for its whole
      -- ~30 ms, MEM-006). The thread may be switched away and back there,
      -- so Still_Ours checks the region again after.
      -- False when another thread releasing the same region finished it
      -- meanwhile.
      function Break return Boolean is
      begin
         Drop_Locks;
         Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
         Take_Locks;
         return Still_Ours;
      end Break;

      Done, Failed : Boolean := False;
   begin
      Success := False;
      Why := Owned_Memory_ABI.Invalid_Range;
      if PID = NO_PROCESS or else not Policy.Valid_Capacity (Bytes) then return; end if;
      -- Refused below: no such region, or (after Failed) a retirement.
      Why := Owned_Memory_ABI.No_Region;
      -- Quarantine the region (no commit, access change or grant reaches it
      -- again); unmap its pages in bounded steps; one TLB round for the
      -- whole region (a round interrupts every CPU, so one per region, not
      -- one per step); then free its frames in bounded steps.
      Take_Locks;
      for I of Records.Iterate (Tables(PID)'Access) loop
         if Entries(PID, I).Status = Live and then Entries(PID, I).Kind = Region
           and then Entries(PID, I).Owner = PID and then
           Entries(PID, I).Generation = generationOf (PID) and then
           Entries(PID, I).Base = Base and then Entries(PID, I).Bytes = Bytes
         then
            Entries(PID, I).Status := Releasing;
            Region_Serial := Entries(PID, I).Region_ID;
            Region_Index := I;
            exit;
         end if;
      end loop;
      if Region_Index = 0 then
         Drop_Locks;
         return;
      end if;
      loop
         Unmap_Step (Done, Failed);
         exit when Done or else Failed;
         if not Break then
            Drop_Locks;
            return;
         end if;
      end loop;
      Drop_Locks;
      if Failed then
         Why := Owned_Memory_ABI.Retirement_Failed;
         return;
      end if;
      -- No CPU may still translate an unmapped page when its frame is freed.
      declare
         Release_Root  : constant Unsigned_64 := Unsigned_64 (rootPhysical (PID));
         Release_Pages : constant Natural :=
           (if Bytes / 4096 <= 32 then Natural (Bytes / 4096) else 0);
      begin
         TLB_Shootdown.Invalidate_Address_Space (Release_Root, Base, Release_Pages);
      end;
      Take_Locks;
      if not Still_Ours then
         Drop_Locks;
         return;
      end if;
      loop
         Free_Step (Done, Failed);
         exit when Done or else Failed;
         if not Break then
            Drop_Locks;
            return;
         end if;
      end loop;
      Drop_Locks;
      Success := Done;
      if Failed then Why := Owned_Memory_ABI.Retirement_Failed; end if;
   end Release_Region;

   -- munmap semantics (MEM-007, K5): every page of [Base, Base + Bytes)
   -- that lies in a live region of PID stops being part of it, across
   -- regions and the holes between them. A region the range covers is
   -- released whole (Release_Region); one it overlaps is first decommitted
   -- there (Change_Range, in its bounded steps), then shrinks: the range
   -- takes its head (the region moves to a record keyed by its new base,
   -- its runs following it), its tail, or its middle (the region splits:
   -- a second record, reserved before anything changes, takes the upper
   -- part and the runs above the range). Policy.Split names the parts, as
   -- it does a run's. Regions go lowest first; one that fails ends the
   -- call, the ones before it stay released (as munmap). A range that
   -- touches no region is refused (No_Region), so the caller can tell.
   procedure Release_Range (PID : ProcessID; Base, Bytes : Unsigned_64; Success : out Boolean;
                            Why : out Owned_Memory_ABI.Refusal) is
      -- A decommit can race another thread's commit into the range; give
      -- up after this many rounds rather than loop.
      Shrink_Attempts : constant := 3;

      procedure Take_Locks is
      begin
         Spinlocks.enterCriticalSection (grantLock);
         Lock;
         lockAddressSpace (PID);
      end Take_Locks;
      procedure Drop_Locks is
      begin
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
      end Drop_Locks;

      function Live_Region (Item : Entry_Record) return Boolean is
        (Item.Status = Live and then Item.Kind = Region and then Item.Owner = PID
         and then Item.Generation = generationOf (PID));

      -- The region Next_Region last gave (its record; it may move or go
      -- while no lock is held, so Apply checks it again).
      Region_Index : Natural := 0;

      procedure Next_Region (From, Limit : Unsigned_64; Found : out Boolean;
                             Region_Base, Region_Bytes : out Unsigned_64) is
      begin
         Region_Index := 0;
         Region_Base := 0;
         Region_Bytes := 0;
         Take_Locks;
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Live_Region (Item) and then Item.Base < Limit
                 and then Item.Base + Item.Bytes > From
                 and then (Region_Index = 0 or else Item.Base < Entries(PID, Region_Index).Base)
               then
                  Region_Index := I;
               end if;
            end;
         end loop;
         Found := Region_Index /= 0;
         if Found then
            Region_Base := Entries(PID, Region_Index).Base;
            Region_Bytes := Entries(PID, Region_Index).Bytes;
         end if;
         Drop_Locks;
      end Next_Region;

      procedure Apply (Region_Base, Region_Bytes : Unsigned_64; Cut : Policy.Run_Split;
                       Done : out Boolean) is
         Cut_Base : constant Unsigned_64 := Region_Base + Cut.Lower * Page;
         Cut_Bytes : constant Unsigned_64 := Cut.Dropped * Page;
         Upper_Base : constant Unsigned_64 := Cut_Base + Cut_Bytes;
         Spare, Moved : Records.Id := 0;
         Decommitted : Boolean;
      begin
         Done := False;
         if Cut.Lower = 0 and then Cut.Upper = 0 then
            Release_Region (PID, Region_Base, Region_Bytes, Done, Why);
            return;
         end if;
         for Attempt in 1 .. Shrink_Attempts loop
            Change_Range (PID, Cut_Base, Cut_Bytes, Policy.Decommit, Decommitted, Why);
            if not Decommitted then return; end if;
            Take_Locks;
            -- The region as it was, with nothing backed in the cut now.
            if not Records.Present (Tables(PID), Region_Index)
              or else not Live_Region (Entries(PID, Region_Index).Value.all)
              or else Entries(PID, Region_Index).Base /= Region_Base
              or else Entries(PID, Region_Index).Bytes /= Region_Bytes
            then
               Drop_Locks;
               Why := Owned_Memory_ABI.No_Region;
               return;
            end if;
            if not Range_Backed (PID, Region_Index, Cut_Base, Cut_Bytes) then
               if Cut.Lower > 0 and then Cut.Upper > 0 then
                  -- A middle cut: the upper part becomes a region of its own.
                  Records.Insert (Tables(PID), Upper_Base,
                    (Status => Live, Kind => Region, Owner => PID,
                     Generation => generationOf (PID), Region_ID => New_Region_ID,
                     Base => Upper_Base, Bytes => Cut.Upper * Page, others => <>), Spare);
                  if Spare = 0 then
                     Drop_Locks;
                     Why := Owned_Memory_ABI.No_Record;
                     return;
                  end if;
                  for I of Records.Iterate (Tables(PID)'Access) loop
                     if (Is_Run_Of (Entries(PID, I).Value.all, Region_Index)
                         or else Is_Demand_Of (Entries(PID, I).Value.all, Region_Index))
                       and then Entries(PID, I).Base >= Upper_Base
                     then
                        Entries(PID, I).Parent := Spare;
                     end if;
                  end loop;
                  Entries(PID, Region_Index).Bytes := Cut.Lower * Page;
                  Entries(PID, Region_Index).RO_Seal_ID := 0;
                  Entries(PID, Region_Index).Mutation_Seq :=
                    Entries(PID, Region_Index).Mutation_Seq + 1;
               elsif Cut.Upper = 0 then
                  -- The tail: the region keeps its base (and its key).
                  Entries(PID, Region_Index).Bytes := Cut.Lower * Page;
                  Entries(PID, Region_Index).RO_Seal_ID := 0;
                  Entries(PID, Region_Index).Mutation_Seq :=
                    Entries(PID, Region_Index).Mutation_Seq + 1;
               else
                  -- The head: the region moves to a record keyed by its new
                  -- base (the table orders regions by base), its runs
                  -- following it.
                  declare
                     Copy : Entry_Record := Entries(PID, Region_Index).Value.all;
                  begin
                     Copy.Base := Upper_Base;
                     Copy.Bytes := Cut.Upper * Page;
                     Copy.RO_Seal_ID := 0;
                     Copy.Mutation_Seq := Copy.Mutation_Seq + 1;
                     Records.Insert (Tables(PID), Upper_Base, Copy, Moved);
                  end;
                  if Moved = 0 then
                     Drop_Locks;
                     Why := Owned_Memory_ABI.No_Record;
                     return;
                  end if;
                  for I of Records.Iterate (Tables(PID)'Access) loop
                     if Is_Run_Of (Entries(PID, I).Value.all, Region_Index)
                       or else Is_Demand_Of (Entries(PID, I).Value.all, Region_Index)
                     then
                        Entries(PID, I).Parent := Moved;
                     end if;
                  end loop;
                  Records.Release (Tables(PID), Region_Index);
               end if;
               Drop_Locks;
               Done := True;
               -- Between regions, an interrupt window (the walk takes the
               -- next one with the locks taken again).
               Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
               return;
            end if;
            Drop_Locks;
            -- Another thread committed into the cut meanwhile: again.
            Interrupt_Windows.Open (Hold_Us => Interrupt_Windows.Lock_Break_Us);
         end loop;
         Why := Owned_Memory_ABI.Already_Backed;
      end Apply;

      procedure Walk is new Owned_Release_Walk (Next_Region, Apply);
      Touched : Boolean;
   begin
      Success := False;
      Why := Owned_Memory_ABI.Invalid_Range;
      if PID = NO_PROCESS or else Bytes = 0 or else Bytes mod Page /= 0
        or else Base mod Page /= 0 or else Base > Unsigned_64'Last - Bytes
      then
         return;
      end if;
      Walk (Base, Bytes, Touched, Success);
      if not Touched then
         Success := False;
         Why := Owned_Memory_ABI.No_Region;
      end if;
   end Release_Range;

   procedure Release (PID : ProcessID; Base, Bytes : Unsigned_64; Success : out Boolean;
                      Why : out Owned_Memory_ABI.Refusal) is
      Exact : Boolean := False;
   begin
      Lock;
      for I of Records.Iterate (Tables(PID)'Access) loop
         if Entries(PID, I).Status = Live and then Entries(PID, I).Kind = Region
           and then Entries(PID, I).Owner = PID
           and then Entries(PID, I).Base = Base and then Entries(PID, I).Bytes = Bytes
         then
            Exact := True;
            exit;
         end if;
      end loop;
      Unlock;
      if Exact then
         -- The common case: one region, whole (its retirement in steps).
         Release_Region (PID, Base, Bytes, Success, Why);
      else
         Release_Range (PID, Base, Bytes, Success, Why);
      end if;
   end Release;

   procedure Try_Fault_Page
     (PID      : ProcessID;
      Addr     : Unsigned_64;
      Write    : Boolean;
      Execute  : Boolean;
      Decision : out Fault_Decision;
      Result   : out Page_Allocation_Result)
   is
      Fault_Cluster_Pages : constant Unsigned_64 := 4;  --  16 KiB cluster
      Fault_Cluster_Bytes : constant Unsigned_64 := Fault_Cluster_Pages * Page;
      Page_Addr           : constant Unsigned_64 := Addr and not (Page - 1);

      Region_Index : Natural := 0;
      Demand_Base  : Unsigned_64 := 0;
      Demand_End   : Unsigned_64 := 0;
      Mode         : Policy.Page_Access := Policy.Inaccessible;
      Cluster_Base : Unsigned_64 := Page_Addr;
      Cluster_End  : Unsigned_64 := Page_Addr + Page;

      procedure Locate_Demand (Found : out Boolean) is
      begin
         Found := False;
         Region_Index := 0;
         if not proctab(PID).admitted then
            return;
         end if;
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Item.Status = Live and then Item.Kind = Region
                 and then Item.Owner = PID and then Item.Generation = generationOf (PID)
                 and then Page_Addr >= Item.Base
                 and then Page_Addr - Item.Base < Item.Bytes
               then
                  Region_Index := I;
                  exit;
               end if;
            end;
         end loop;
         if Region_Index = 0 then
            return;
         end if;
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Is_Demand_Of (Item, Region_Index)
                 and then Page_Addr >= Item.Base
                 and then Page_Addr - Item.Base < Item.Bytes
               then
                  Demand_Base := Item.Base;
                  Demand_End := Item.Base + Item.Bytes;
                  Mode := Item.Demand_Mode;
                  Found := True;
                  return;
               end if;
            end;
         end loop;
      end Locate_Demand;

      procedure Clip_Cluster is
         Aligned_Base : constant Unsigned_64 := Page_Addr and not (Fault_Cluster_Bytes - 1);
      begin
         Cluster_Base := Unsigned_64'Max (Aligned_Base, Demand_Base);
         Cluster_End  := Unsigned_64'Min (Aligned_Base + Fault_Cluster_Bytes, Demand_End);
         -- Never overlap an already-committed Run; keep Page_Addr inside.
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Is_Run_Of (Item, Region_Index) and then Item.Count > 0 then
                  declare
                     R_Base : constant Unsigned_64 := Item.Base;
                     R_End  : constant Unsigned_64 := Item.Base + Bytes_Of (Item.Count);
                  begin
                     if R_End <= Page_Addr then
                        if R_End > Cluster_Base then
                           Cluster_Base := R_End;
                        end if;
                     elsif R_Base >= Page_Addr + Page then
                        if R_Base < Cluster_End then
                           Cluster_End := R_Base;
                        end if;
                     end if;
                  end;
               end if;
            end;
         end loop;
         if Cluster_Base > Page_Addr or else Cluster_End < Page_Addr + Page then
            Cluster_Base := Page_Addr;
            Cluster_End  := Page_Addr + Page;
         end if;
      end Clip_Cluster;

      Found      : Boolean := False;
      Existing   : Virtmem.PhysAddress := 0;
      Cur_Mode   : Virtmem.Regions.Access_Mode := Virtmem.Regions.Inaccessible;
      Cur_Mapped : Boolean := False;
      Committed  : Boolean := False;
      Access_OK  : Boolean := False;
      Unpinned   : Boolean := True;
      Prep_Count : Natural := 1;
   begin
      Decision := Outside_Demand;
      Result   := Page_Added;
      if PID = NO_PROCESS or else Addr < Owned_Memory_Layout.First
        or else Addr >= Owned_Memory_Layout.Limit
      then
         return;
      end if;

      -- Pass 1: inspect Demand entry and clip cluster under locks.
      Spinlocks.enterCriticalSection (grantLock);
      Lock;
      lockAddressSpace (PID);
      Locate_Demand (Found);
      if not Found then
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      if Write and then Mode /= Policy.Read_Write then
         Decision := Write_Denied;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      if Execute and then (Mode /= Policy.Read_Execute or else not proctab(PID).allowOwnedExecute) then
         Decision := Execute_Denied;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      Existing := Virtmem.tableWalk
        (Integer_Address (Page_Addr), addrtab(proctab(PID).pgTable), Allow_Big => True);
      if Existing /= 0 then
         Virtmem.Regions.Current_Access
           (addrtab(proctab(PID).pgTable), Integer_Address (Page_Addr),
            Virtmem.PFN (Existing / 4096), Cur_Mode, Cur_Mapped);
         if Cur_Mapped
           and then (if Write then Virtmem.Regions."=" (Cur_Mode, Virtmem.Regions.Read_Write)
                     elsif Execute then Virtmem.Regions."=" (Cur_Mode, Virtmem.Regions.Read_Execute)
                     else Virtmem.Regions."/=" (Cur_Mode, Virtmem.Regions.Inaccessible))
         then
            Decision := Mapped;
         elsif Write then
            Decision := Write_Denied;
         else
            Decision := Execute_Denied;
         end if;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      Clip_Cluster;
      Prep_Count := Natural ((Cluster_End - Cluster_Base) / Page);
      unlockAddressSpace (PID);
      Unlock;
      Spinlocks.exitCriticalSection (grantLock);

      -- Prepare clean zeroed frames unlocked (zero lock contention).
      Process_Pool.Prepare (Prep_Count);

      -- Pass 2: re-validate and commit under locks.
      Spinlocks.enterCriticalSection (grantLock);
      Lock;
      lockAddressSpace (PID);
      Locate_Demand (Found);
      if not Found then
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      if Write and then Mode /= Policy.Read_Write then
         Decision := Write_Denied;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      if Execute and then (Mode /= Policy.Read_Execute or else not proctab(PID).allowOwnedExecute) then
         Decision := Execute_Denied;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      Existing := Virtmem.tableWalk
        (Integer_Address (Page_Addr), addrtab(proctab(PID).pgTable), Allow_Big => True);
      if Existing /= 0 then
         Virtmem.Regions.Current_Access
           (addrtab(proctab(PID).pgTable), Integer_Address (Page_Addr),
            Virtmem.PFN (Existing / 4096), Cur_Mode, Cur_Mapped);
         if Cur_Mapped
           and then (if Write then Virtmem.Regions."=" (Cur_Mode, Virtmem.Regions.Read_Write)
                     elsif Execute then Virtmem.Regions."=" (Cur_Mode, Virtmem.Regions.Read_Execute)
                     else Virtmem.Regions."/=" (Cur_Mode, Virtmem.Regions.Inaccessible))
         then
            Decision := Mapped;
         elsif Write then
            Decision := Write_Denied;
         else
            Decision := Execute_Denied;
         end if;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      Clip_Cluster;
      if Range_Backed (PID, Region_Index, Cluster_Base, Cluster_End - Cluster_Base) then
         Cluster_Base := Page_Addr;
         Cluster_End  := Page_Addr + Page;
      end if;
      Entries(PID, Region_Index).RO_Seal_ID := 0;
      Entries(PID, Region_Index).Mutation_Seq :=
        Entries(PID, Region_Index).Mutation_Seq + 1;
      Commit (PID, Region_Index, Cluster_Base, Cluster_End - Cluster_Base, Committed);
      if not Committed and then Cluster_End - Cluster_Base > Page then
         -- Tight memory fallback: commit just the single faulted page.
         Cluster_Base := Page_Addr;
         Cluster_End  := Page_Addr + Page;
         Commit (PID, Region_Index, Cluster_Base, Page, Committed);
      end if;
      if not Committed then
         Result := (if Last_Refusal = Page_Refused then Last_Page_Result
                    elsif Last_Refusal = No_Tracking_Capacity then Frame_Tracking_Full
                    else Physical_Memory_Exhausted);
         Decision := Out_Of_Memory;
         unlockAddressSpace (PID);
         Unlock;
         Spinlocks.exitCriticalSection (grantLock);
         return;
      end if;
      if Mode /= Policy.Read_Write then
         -- Strict W^X: tighten Read_Only or Read_Execute before returning to user.
         Set_Access (PID, Region_Index, Cluster_Base, Cluster_End - Cluster_Base,
                     Mode, Access_OK, Unpinned);
         if not Access_OK then
            Decision := Out_Of_Memory;
            Result   := Page_Table_Exhausted;
            unlockAddressSpace (PID);
            Unlock;
            Spinlocks.exitCriticalSection (grantLock);
            return;
         end if;
      end if;
      Decision := Mapped;
      unlockAddressSpace (PID);
      Unlock;
      Spinlocks.exitCriticalSection (grantLock);
   end Try_Fault_Page;

   procedure Forget_Exited (PID : ProcessID; Retired : out Natural) is
   begin
      Retired := 0;
      if proctab(PID).frames.length /= 0 then
         raise ProcessException with "Owned region exit before frame reclamation";
      end if;
      for Index of Records.Iterate (Tables(PID)'Access) loop
       declare
         Item : Entry_Record renames Entries(PID, Index).Value.all;
       begin
         if Item.Status /= Empty and Item.Owner = PID then
            -- Counted in regions; their runs' frames went with the list.
            if Item.Kind = Region then Retired := Retired + 1; end if;
            Records.Release (Tables(PID), Index);
         end if;
       end;
      end loop;
   end Forget_Exited;

   function Lookup_Read_Only_Seal
     (PID : ProcessID; Address, Bytes : Unsigned_64) return Unsigned_64
   is
      Result : Unsigned_64 := 0;
   begin
      if PID = NO_PROCESS or else Bytes = 0 or else Address > Unsigned_64'Last - Bytes then
         return 0;
      end if;
      Lock;
      if proctab(PID).admitted then
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Item.Status = Live and then Item.Kind = Region
                 and then Item.Owner = PID
                 and then Item.Generation = generationOf (PID)
                 and then Item.RO_Seal_ID /= 0
                 and then Address >= Item.Base
                 and then Address - Item.Base < Item.Bytes
                 and then Bytes <= Item.Bytes - (Address - Item.Base)
               then
                  Result := Item.RO_Seal_ID;
                  exit;
               end if;
            end;
         end loop;
      end if;
      Unlock;
      return Result;
   end Lookup_Read_Only_Seal;

   procedure Invalidate_Seal (PID : ProcessID; Address, Bytes : Unsigned_64) is
   begin
      if PID = NO_PROCESS or else Bytes = 0 or else Address > Unsigned_64'Last - Bytes then
         return;
      end if;
      Lock;
      if proctab(PID).admitted then
         for I of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, I).Value.all;
            begin
               if Item.Status /= Empty and then Item.Kind = Region
                 and then Item.Owner = PID
                 and then Item.Base < Address + Bytes
                 and then Address < Item.Base + Item.Bytes
               then
                  Item.RO_Seal_ID := 0;
                  Item.Mutation_Seq := Item.Mutation_Seq + 1;
               end if;
            end;
         end loop;
      end if;
      Unlock;
   end Invalidate_Seal;

   Tables_Bytes : constant Storage_Count :=
     Storage_Count ((Tables'Size + System.Storage_Unit - 1) / System.Storage_Unit);

   function Hot_Swap_State_Bytes return Unsigned_64 is
     (Unsigned_64 (Tables_Bytes));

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
      Util.memCopy (Dest, Tables'Address, Tables_Bytes);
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
      Util.memCopy (Tables'Address, Src, Tables_Bytes);
      Next_RO_Seal_ID := 0;
      for PID in ProcessID loop
         for Index of Records.Iterate (Tables(PID)'Access) loop
            declare
               Item : Entry_Record renames Entries(PID, Index).Value.all;
            begin
               if Item.Status /= Empty and then Item.Kind = Region
                 and then Item.RO_Seal_ID > Next_RO_Seal_ID
               then
                  Next_RO_Seal_ID := Item.RO_Seal_ID;
               end if;
            end;
         end loop;
      end loop;
      OK := True;
   end Adopt_Hot_Swap_State;
end Process.Owned_Memory;
