pragma Ada_2022;
with BuddyAllocator;
with Image_Shares;
with Interrupt_Windows;
with Kernel_Window;
with Mem_mgr;
with TLB_Context;
with TLB_Shootdown;
with Virtmem;

package body Process_Pool is
   use type Virtmem.PhysAddress;

   Region_Order  : constant := 9;
   Region_Frames : constant := 512;
   Max_Large_Regions : constant := 2 ** (Config.MAX_BUDDY_ORDER - Region_Order);

   function Regions return Natural is (BuddyAllocator.getPoolRegions);

   procedure Round is
   begin
      -- A batch's entries are cleared; every CPU drops what it cached.
      if TLB_Shootdown.This_CPU_Online then
         TLB_Shootdown.Invalidate_All;
      else
         -- Boot, one CPU (the others start with empty TLBs).
         TLB_Context.Flush_All;
      end if;
   end Round;

   -- Take one region from the kernel's lists (takeRegion zeroes its 2 MiB
   -- through the linear map), clear its linear-map entries, one TLB round,
   -- then its frames join the pool clean; Grew when one joined. One region
   -- at a time: Alloc_Run calls this under its callers' spinlocks
   -- (tryAddPage under an address-space lock, or grantLock on a commit's
   -- last attempt; DMA under a mailbox lock), and Prepare opens an
   -- interrupt window between regions.
   procedure Grow (Grew : out Boolean; Ceiling : Unsigned_64) is
      Base : Virtmem.PhysAddress := 0;
      Saved : Virtmem.PageTableEntry := Virtmem.EMPTY_PTE;
   begin
      BuddyAllocator.takeRegion (Base, Ceiling);
      Grew := Base /= 0;
      if not Grew then
         return;
      end if;
      Mem_mgr.detachLinearRegion (Base, Saved);
      Round;
      BuddyAllocator.joinPool (Base, Saved);
   end Grow;

   -- Zero up to Batch free dirty frames through this CPU's window,
   -- then one TLB round, then they go back clean: no CPU can still
   -- translate one through its window slot when a process gets it
   -- (Kernel_Map_Ownership: Window_Zero, Window_Unmap, Complete_Round,
   -- Mark_Clean). Laundered when any were.
   Launder_Batch : constant := 64;
   -- Prepare's batch (no lock held): one TLB round per this many frames.
   -- Each round interrupts every CPU, and under a busy host it can take
   -- milliseconds, so fewer rounds matter more than the batch's zeroing
   -- time. The list is on the kernel stack: 8 bytes a frame.
   Prepare_Launder_Batch : constant := 256;

   procedure Launder (Laundered : out Boolean; Batch : Positive := Launder_Batch) is
      Frames : BuddyAllocator.Frame_List (1 .. Batch);
      Count : Natural;
   begin
      BuddyAllocator.takeDirty (Frames, Count);
      Laundered := Count > 0;
      if not Laundered then
         return;
      end if;
      declare
         Pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
      begin
         for I in 1 .. Count loop
            Kernel_Window.Zero (Process_Frames.Make (Unsigned_64 (Frames (I))));
            Interrupt_Windows.Point (Pace);
         end loop;
      end;
      Round;
      for I in 1 .. Count loop
         BuddyAllocator.returnClean (Frames (I));
      end loop;
   end Launder;

   procedure Prepare (Frames : Natural) is
      More : Boolean := True;
      Freed : Natural := 0;
      Pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
   begin
      -- Evict idle cached shared images before running low on free RAM
      -- (no lock held here).
      if BuddyAllocator.getFreeFrames < Frames + 1024 then
         Image_Shares.Evict_Cached
           (Target_Pages => (Frames + 1024) - BuddyAllocator.getFreeFrames,
            Freed_Pages  => Freed,
            Allow_Interrupt_Window => True);
      end if;
      -- Each pass launders one batch or grows by one region; it ends when
      -- enough is clean or nothing more can be made clean. No lock is
      -- held, so this CPU's interrupts get a window between passes.
      while More and then BuddyAllocator.poolCleanFrames < Frames loop
         if BuddyAllocator.poolFreeFrameCount > BuddyAllocator.poolCleanFrames then
            Launder (More, Prepare_Launder_Batch);
         else
            More := False;
         end if;
         if not More then
            Grow (More, 0);
         end if;
         if not More then
            Image_Shares.Evict_Cached
              (Target_Pages => Frames,
               Freed_Pages  => Freed,
               Allow_Interrupt_Window => True);
            if Freed > 0 then
               More := True;
            end if;
         end if;
         Interrupt_Windows.Point (Pace);
      end loop;
   end Prepare;

   procedure Alloc_Large_Run
     (Order : Natural; Ceiling : Unsigned_64; Base : out Process_Frames.Process_Frame)
   is
      Raw_Base : Virtmem.PhysAddress := 0;
      Count : constant Positive := 2 ** (Order - Region_Order);
      Saved : array (0 .. Max_Large_Regions - 1) of Virtmem.PageTableEntry :=
        [others => Virtmem.EMPTY_PTE];
   begin
      Base := Process_Frames.No_Frame;
      BuddyAllocator.Take_Large_Regions (BuddyAllocator.Order (Order), Raw_Base, Ceiling);
      if Raw_Base = 0 then
         return;
      end if;
      for R in 0 .. Count - 1 loop
         Mem_mgr.detachLinearRegion
           (Raw_Base + Virtmem.PhysAddress (R) * Virtmem.BIG_FRAME_SIZE, Saved (R));
      end loop;
      Round;
      for R in 0 .. Count - 1 loop
         BuddyAllocator.Join_Pool_Allocated
           (Raw_Base + Virtmem.PhysAddress (R) * Virtmem.BIG_FRAME_SIZE, Saved (R));
      end loop;
      Base := Process_Frames.Make (Unsigned_64 (Raw_Base));
   end Alloc_Large_Run;

   procedure Alloc_Run
     (Order : Natural; Ceiling : Unsigned_64; Base : out Process_Frames.Process_Frame)
   is
      Raw_Base : Virtmem.PhysAddress := 0;
      Clean, More : Boolean;
   begin
      if Order > Region_Order then
         Alloc_Large_Run (Order, Ceiling, Base);
         return;
      end if;
      -- Clean frames first; else launder dirty ones; else grow. A run of
      -- several frames may need a fresh region (laundering goes frame by
      -- frame), so each step is tried once more after the one before.
      for Attempt in 1 .. 3 loop
         BuddyAllocator.allocFromPool
           (BuddyAllocator.Order (Order), Ceiling, True, Raw_Base, Clean);
         if Raw_Base /= 0 then
            Base := Process_Frames.Make (Unsigned_64 (Raw_Base));
            return;
         end if;
         exit when Attempt = 3;
         if Attempt = 1 then
            Launder (More);
            if not More then
               Grow (More, Ceiling);
            end if;
         else
            Grow (More, Ceiling);
         end if;
         exit when not More;
      end loop;
      Base := Process_Frames.No_Frame;
   end Alloc_Run;

   procedure Alloc_Frame (Frame : out Process_Frames.Process_Frame) is
   begin
      Alloc_Run (0, 0, Frame);
   end Alloc_Frame;

   procedure Free_Frame (Frame : Process_Frames.Process_Frame) is
   begin
      BuddyAllocator.freeFrame (Virtmem.PhysAddress (Process_Frames.Base (Frame)));
   end Free_Frame;

   procedure Free_Run (Base : Process_Frames.Process_Frame; Order : Natural) is
   begin
      if Order = 0 then
         BuddyAllocator.freeFrame (Virtmem.PhysAddress (Process_Frames.Base (Base)));
      else
         BuddyAllocator.free
           (BuddyAllocator.Order (Order),
            Virtmem.P2Va (Virtmem.PhysAddress (Process_Frames.Base (Base))));
      end if;
   end Free_Run;

   -- Up to Regions wholly free regions back to the kernel: dirty frames zeroed through
   -- the window first, so the kernel's map never shows process data.
   procedure Reclaim (Regions : Positive; Released : out Boolean) is
      Base : Virtmem.PhysAddress;
      Saved : Virtmem.PageTableEntry;
      Found : Boolean;
      Freed : Natural := 0;
   begin
      Released := False;
      for Count in 1 .. Regions loop
         BuddyAllocator.leavePool (Base, Saved, Found);
         if not Found then
            -- Reclaim idle cached shared images (Users = 0) so wholly-free
            -- pool regions can return to the kernel before an OOM refusal.
            Image_Shares.Evict_Cached
              (Target_Pages           => Regions * Region_Frames,
               Freed_Pages            => Freed,
               Allow_Interrupt_Window => False);
            if Freed > 0 then
               BuddyAllocator.leavePool (Base, Saved, Found);
            end if;
         end if;
         exit when not Found;
         declare
            Pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
         begin
            for I in 0 .. Region_Frames - 1 loop
               declare
                  Frame : constant Virtmem.PhysAddress :=
                    Base + Virtmem.PhysAddress (I) * Virtmem.PhysAddress (Virtmem.FRAME_SIZE);
               begin
                  if not BuddyAllocator.poolFrameClean (Frame) then
                     Kernel_Window.Zero (Process_Frames.Make (Unsigned_64 (Frame)));
                  end if;
               end;
               Interrupt_Windows.Point (Pace);
            end loop;
         end;
         Mem_mgr.attachLinearRegion (Base, Saved);
         BuddyAllocator.free (9, Virtmem.P2Va (Base));
         Released := True;
      end loop;
   end Reclaim;

   procedure Setup is
   begin
      BuddyAllocator.installPoolReclaimHandler (Reclaim'Access);
   end Setup;

end Process_Pool;
