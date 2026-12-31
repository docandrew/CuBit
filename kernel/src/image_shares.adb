-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
-------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with BuddyAllocator;
with Interrupt_Windows;
with Kernel_Window;
with Memory_Accounting;
with Process_Frames;
with Process_Memory_Budget;
with Process_Pool;
with Spinlocks;
with TextIO;
with Util;
with x86;

package body Image_Shares is

   use type System.Address;
   use type Policy.User_Count;
   use type Policy.Isolation_Scope;
   use type Policy.Content_Identity;
   use type Policy.Source_Seal_ID;
   use type Policy.Release_Action;
   use type Policy.Fault_Decision;

   type State is (Free, Filling, Ready, Cached);

   type Image is record
      Status     : State := Free;
      Key        : Policy.Key;
      Users      : Policy.User_Count := 0;
      Pages      : Natural := 0;
      -- The frame table: Pages physical addresses, in the kernel's map.
      Table      : System.Address := System.Null_Address;
      Order      : BuddyAllocator.Order := 0;
      -- The image's ledger, and the charge its frames are bound to.
      Ledger     : Memory_Accounting.Identity := 0;
      Charge     : Memory_Accounting.Identity := 0;
      -- Content identity (shared across Trust-Domain clones of the same bytes),
      -- whether this share has been committed to a running/bound Trust Domain
      -- (False while only held provisionally by a single Unstarted spawn),
      -- optional kernel-verified read-only source seal, and LRU sequence.
      Content_ID      : Policy.Content_Identity := Policy.No_Content;
      Committed_Scope : Boolean := False;
      Seal_ID         : Policy.Source_Seal_ID := Policy.No_Seal;
      Seal_Base       : Unsigned_64 := 0;
      Seal_Bytes      : Unsigned_64 := 0;
      Last_Used       : Unsigned_64 := 0;
   end record;

   Images : array (Live_Share) of Image;
   -- An accounting step that cannot fail did: a broken ledger.
   Ledger_Broken : exception;
   Table_Lock : Spinlocks.Spinlock;

   Next_Content_ID : Policy.Content_Identity := Policy.No_Content;
   Next_LRU        : Unsigned_64 := 0;
   Cached_Pages    : Natural := 0;

   Address_Bytes : constant := 8;
   type Frame_Table is array (Page_Index range <>) of Virtmem.PhysAddress;

   function Current_Cache_Budget return Policy.Page_Count is
      Total_Bytes : constant Unsigned_64 := Unsigned_64 (BuddyAllocator.getTotalBytes);
      Total_Pages : constant Unsigned_64 := Total_Bytes / Policy.Page_Bytes;
   begin
      if Total_Pages > Policy.Page_Count'Last then
         return Policy.Max_Cache_Budget_Pages;
      end if;
      return Policy.Cache_Budget (Policy.Page_Count (Total_Pages));
   end Current_Cache_Budget;

   function Alloc_Content_ID_Locked return Policy.Content_Identity is
   begin
      Next_Content_ID := Next_Content_ID + 1;
      if Next_Content_ID = Policy.No_Content then
         Next_Content_ID := 1;
      end if;
      return Next_Content_ID;
   end Alloc_Content_ID_Locked;

   function Bump_LRU_Locked return Unsigned_64 is
   begin
      Next_LRU := Next_LRU + 1;
      return Next_LRU;
   end Bump_LRU_Locked;

   type Detached_Backing is record
      Table  : System.Address := System.Null_Address;
      Order  : BuddyAllocator.Order := 0;
      Pages  : Natural := 0;
      Ledger : Memory_Accounting.Identity := 0;
      Charge : Memory_Accounting.Identity := 0;
   end record;

   function Detach_Of (Img : Image) return Detached_Backing is
     ((Table  => Img.Table,
       Order  => Img.Order,
       Pages  => Img.Pages,
       Ledger => Img.Ledger,
       Charge => Img.Charge));

   -- Free all frames, ledger, and frame table of a detached Image backing
   -- (called with NO locks held; keeps kernel stack tiny).
   procedure Free_Detached
     (Gone                   : Detached_Backing;
      Allow_Interrupt_Window : Boolean := True)
   is
      Unused : Memory_Accounting.Identity := 0;
      Closed, Cancelled : Boolean;
      Pace : Interrupt_Windows.Pace := Interrupt_Windows.Start;
   begin
      if Gone.Table = System.Null_Address or else Gone.Pages = 0 then
         if Gone.Ledger /= 0 then
            Memory_Accounting.Close (Gone.Ledger, Closed);
            if not Closed then raise Ledger_Broken with "image ledger close"; end if;
         end if;
         return;
      end if;
      -- Nobody finds the image now: its frames go (a pinned one, under a
      -- debug view, when the view goes), each refunding the ledger.
      declare
         Frames : Frame_Table (0 .. Gone.Pages - 1) with Import, Address => Gone.Table;
      begin
         for F of Frames loop
            if F /= 0 then
               BuddyAllocator.freeFrame (F);
            else
               Unused := Unused + 1;
            end if;
            if Allow_Interrupt_Window then
               Interrupt_Windows.Point (Pace);
            end if;
         end loop;
      end;
      -- Pages a failed fill never bound: their reservation goes unbound.
      if Unused > 0 then
         Memory_Accounting.Cancel_Unbound (Gone.Charge, Unused, Cancelled);
         if not Cancelled then raise Ledger_Broken with "image charge cancel"; end if;
      end if;
      Memory_Accounting.Close (Gone.Ledger, Closed);
      if not Closed then raise Ledger_Broken with "image ledger close"; end if;
      BuddyAllocator.free (Gone.Order, Gone.Table);
   end Free_Detached;

   -- Under Table_Lock: detach the oldest Cached (Users = 0) entry into Victim.
   procedure Detach_Oldest_Cached_Locked (Victim : out Detached_Backing; Found : out Boolean) is
      Best : Share := No_Share;
      Best_LRU : Unsigned_64 := Unsigned_64'Last;
   begin
      Victim := (others => <>);
      Found := False;
      for I in Images'Range loop
         if Images (I).Status = Cached and then Images (I).Users = 0 then
            if Best = No_Share or else Images (I).Last_Used <= Best_LRU then
               Best := I;
               Best_LRU := Images (I).Last_Used;
            end if;
         end if;
      end loop;
      if Best /= No_Share then
         Victim := Detach_Of (Images (Best));
         if Cached_Pages >= Victim.Pages then
            Cached_Pages := Cached_Pages - Victim.Pages;
         else
            Cached_Pages := 0;
         end if;
         Images (Best) := (others => <>);
         Found := True;
      end if;
   end Detach_Oldest_Cached_Locked;

   procedure Trim_Cache_To_Budget (Allow_Interrupt_Window : Boolean := True) is
      Budget : constant Natural := Natural (Current_Cache_Budget);
      Victim : Detached_Backing;
      Found  : Boolean;
   begin
      loop
         Spinlocks.enterCriticalSection (Table_Lock);
         if Cached_Pages > Budget then
            Detach_Oldest_Cached_Locked (Victim, Found);
         else
            Found := False;
         end if;
         Spinlocks.exitCriticalSection (Table_Lock);
         exit when not Found;
         Free_Detached (Victim, Allow_Interrupt_Window);
      end loop;
   end Trim_Cache_To_Budget;

   -- Allocate frame table + ledger for a reserved Filling slot S (no lock held).
   procedure Init_Filling_Backing
     (S     : Live_Share;
      Pages : Policy.Page_Count;
      OK    : out Boolean)
   is
      Block  : System.Address;
      Order  : BuddyAllocator.Order;
      Ledger, Charge : Memory_Accounting.Identity := 0;
      Closed : Boolean;
   begin
      OK := False;
      Order := BuddyAllocator.getOrder (Storage_Count (Pages) * Address_Bytes);
      BuddyAllocator.alloc (Order, Block);
      if Block /= BuddyAllocator.NO_BLOCK_AVAILABLE then
         declare
            Frames : Frame_Table (0 .. Natural (Pages) - 1) with Import, Address => Block;
         begin
            Frames := [others => 0];
         end;
         Memory_Accounting.Open (Ledger, OK);
         if OK then
            Memory_Accounting.Reserve (Ledger, Process_Memory_Budget.Ordinary,
                                       Memory_Accounting.Identity (Pages), Charge, OK);
            if not OK then
               Memory_Accounting.Close (Ledger, Closed);
               if not Closed then raise Ledger_Broken with "image ledger close"; end if;
               Ledger := 0;
            end if;
         end if;
      else
         OK := False;
      end if;
      Spinlocks.enterCriticalSection (Table_Lock);
      if OK then
         Images (S).Table := Block;
         Images (S).Order := Order;
         Images (S).Ledger := Ledger;
         Images (S).Charge := Charge;
      else
         Images (S) := (others => <>);
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
      if not OK and then Block /= BuddyAllocator.NO_BLOCK_AVAILABLE then
         BuddyAllocator.free (Order, Block);
      end if;
   end Init_Filling_Backing;

   procedure Acquire
     (K            : Policy.Key;
      Pages        : Policy.Page_Count;
      Source_Seal  : Policy.Source_Seal_ID := Policy.No_Seal;
      Source_Base  : Unsigned_64 := 0;
      Source_Bytes : Unsigned_64 := 0;
      S            : out Share;
      Fresh        : out Boolean;
      Seal_Matched : out Boolean)
   is
      Joined, OK : Boolean;
      Evicted : Detached_Backing;
      Has_Evicted : Boolean := False;
   begin
      S := No_Share;
      Fresh := False;
      Seal_Matched := False;
      if Pages = 0 or else not Policy.Valid (K) then
         return;
      end if;
      Spinlocks.enterCriticalSection (Table_Lock);

      -- Pass 1: exact kernel-verified read-only seal match (O(1), no byte compare).
      -- Unstarted processes map zero PTEs until Bind_Process / Resume_Process
      -- enforces their final Trust Domain scope, so provisionally joining any
      -- same-layout sealed share here never leaks across domains and avoids
      -- duplicate fills before Bind_Process sets the child's Trust Domain.
      if Source_Seal /= Policy.No_Seal then
         for Exact_Scope in reverse False .. True loop
            for I in Images'Range loop
               if Images (I).Status in Ready | Cached
                 and then (if Exact_Scope
                           then Policy.Same (Images (I).Key, K)
                           else Policy.Same_Layout (Images (I).Key, K))
                 and then Unsigned_64 (Images (I).Pages) = Pages
                 and then Images (I).Seal_ID = Source_Seal
                 and then Images (I).Seal_Base = Source_Base
                 and then Images (I).Seal_Bytes = Source_Bytes
               then
                  Policy.Join (Images (I).Users, Joined);
                  if Joined then
                     if Images (I).Status = Cached then
                        Images (I).Status := Ready;
                        if Cached_Pages >= Images (I).Pages then
                           Cached_Pages := Cached_Pages - Images (I).Pages;
                        else
                           Cached_Pages := 0;
                        end if;
                     end if;
                     Images (I).Last_Used := Bump_LRU_Locked;
                     S := I;
                     Seal_Matched := True;
                     Spinlocks.exitCriticalSection (Table_Lock);
                     return;
                  end if;
               end if;
            end loop;
         end loop;
      end if;

      -- Pass 2: layout match (caller verifies bytes against existing frames;
      -- prefer matching scope first, then any same-layout share).
      for Exact_Scope in reverse False .. True loop
         for I in Images'Range loop
            if Images (I).Status in Ready | Cached
              and then (if Exact_Scope
                        then Policy.Same (Images (I).Key, K)
                        else Policy.Same_Layout (Images (I).Key, K))
              and then Unsigned_64 (Images (I).Pages) = Pages
            then
               Policy.Join (Images (I).Users, Joined);
               if Joined then
                  if Images (I).Status = Cached then
                     Images (I).Status := Ready;
                     if Cached_Pages >= Images (I).Pages then
                        Cached_Pages := Cached_Pages - Images (I).Pages;
                     else
                        Cached_Pages := 0;
                     end if;
                  end if;
                  Images (I).Last_Used := Bump_LRU_Locked;
                  S := I;
                  Spinlocks.exitCriticalSection (Table_Lock);
                  return;
               end if;
            end if;
         end loop;
      end loop;

      -- Pass 3: reserve a Free slot, or steal the oldest idle Cached slot.
      for I in Images'Range loop
         if Images (I).Status = Free then
            Images (I) := (Status     => Filling,
                           Key        => K,
                           Users      => 1,
                           Pages      => Natural (Pages),
                           Content_ID => Alloc_Content_ID_Locked,
                           Seal_ID    => Source_Seal,
                           Seal_Base  => Source_Base,
                           Seal_Bytes => Source_Bytes,
                           Last_Used  => Bump_LRU_Locked,
                           others     => <>);
            S := I;
            exit;
         end if;
      end loop;
      if S = No_Share then
         Detach_Oldest_Cached_Locked (Evicted, Has_Evicted);
         if Has_Evicted then
            for I in Images'Range loop
               if Images (I).Status = Free then
                  Images (I) := (Status     => Filling,
                                 Key        => K,
                                 Users      => 1,
                                 Pages      => Natural (Pages),
                                 Content_ID => Alloc_Content_ID_Locked,
                                 Seal_ID    => Source_Seal,
                                 Seal_Base  => Source_Base,
                                 Seal_Bytes => Source_Bytes,
                                 Last_Used  => Bump_LRU_Locked,
                                 others     => <>);
                  S := I;
                  exit;
               end if;
            end loop;
         end if;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);

      if Has_Evicted then
         Free_Detached (Evicted);
      end if;
      if S = No_Share then
         return;
      end if;

      Init_Filling_Backing (S, Pages, OK);
      if OK then
         Fresh := True;
      else
         S := No_Share;
      end if;
   end Acquire;

   procedure Record_Seal
     (S            : Live_Share;
      Source_Seal  : Policy.Source_Seal_ID;
      Source_Base  : Unsigned_64;
      Source_Bytes : Unsigned_64)
   is
   begin
      if Source_Seal = Policy.No_Seal then
         return;
      end if;
      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (S).Status = Ready and then Images (S).Users > 0 then
         Images (S).Seal_ID := Source_Seal;
         Images (S).Seal_Base := Source_Base;
         Images (S).Seal_Bytes := Source_Bytes;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
   end Record_Seal;

   function Pages (S : Live_Share) return Natural is (Images (S).Pages);

   function Frame (S : Live_Share; Page : Page_Index) return Virtmem.PhysAddress is
      Frames : Frame_Table (0 .. Images (S).Pages - 1) with Import, Address => Images (S).Table;
   begin
      return Frames (Page);
   end Frame;

   procedure Set_Frame (S : Live_Share; Page : Page_Index; Frame : Virtmem.PhysAddress;
                        OK : out Boolean) is
      Frames : Frame_Table (0 .. Images (S).Pages - 1) with Import, Address => Images (S).Table;
   begin
      OK := False;
      if Images (S).Status /= Filling or else Frames (Page) /= 0 then
         return;
      end if;
      -- No process owns it, so the kernel binding (bindFrameCharge is for
      -- a frame a process owns, and refuses this one).
      BuddyAllocator.bindKernelFrameCharge (Frame, Images (S).Charge, OK);
      if OK then
         Frames (Page) := Frame;
      end if;
   end Set_Frame;

   procedure Publish (S : Live_Share) is
   begin
      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (S).Status = Filling then
         Images (S).Status := Ready;
         Images (S).Last_Used := Bump_LRU_Locked;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
   end Publish;

   procedure Release (S : Live_Share; Force_Free : Boolean := False) is
      Action : Policy.Release_Action := Policy.Keep_Active;
      Gone : Detached_Backing;
      Budget : constant Policy.Page_Count := Current_Cache_Budget;
   begin
      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (S).Status /= Free and then Images (S).Users > 0 then
         Policy.Release_Step
           (Users       => Images (S).Users,
            Published   => Images (S).Status = Ready and then not Force_Free,
            Image_Pages => Policy.Page_Count (Images (S).Pages),
            Budget      => Budget,
            Action      => Action);
         case Action is
            when Policy.Keep_Active =>
               null;
            when Policy.Retain_Cached =>
               Images (S).Status := Cached;
               Images (S).Last_Used := Bump_LRU_Locked;
               Cached_Pages := Cached_Pages + Images (S).Pages;
            when Policy.Free_Now =>
               Gone := Detach_Of (Images (S));
               Images (S) := (others => <>);
         end case;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);

      case Action is
         when Policy.Keep_Active =>
            null;
         when Policy.Retain_Cached =>
            Trim_Cache_To_Budget;
         when Policy.Free_Now =>
            Free_Detached (Gone);
      end case;
   end Release;

   function Matches_Scope
     (S : Live_Share; Expected : Policy.Isolation_Scope) return Boolean
   is
      Result : Boolean := False;
   begin
      Spinlocks.enterCriticalSection (Table_Lock);
      Result := Images (S).Status = Ready
        and then Images (S).Users > 0
        and then Images (S).Committed_Scope
        and then Images (S).Key.Scope = Expected;
      Spinlocks.exitCriticalSection (Table_Lock);
      return Result;
   end Matches_Scope;

   procedure Retain (S : Live_Share; Retained : out Boolean) is
   begin
      Retained := False;
      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (S).Status = Ready and then Images (S).Users > 0 then
         Policy.Join (Images (S).Users, Retained);
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
   end Retain;

   procedure Rebind_Scope
     (Old_S        : Live_Share;
      Target_Scope : Policy.Isolation_Scope;
      New_S        : out Share;
      OK           : out Boolean)
   is
      Old_Content : Policy.Content_Identity := Policy.No_Content;
      Old_Pages   : Natural := 0;
      Joined      : Boolean := False;
      Backing_OK  : Boolean := False;
      Has_Evicted : Boolean := False;
      Evicted     : Detached_Backing;
      Scratch     : System.Address := BuddyAllocator.NO_BLOCK_AVAILABLE;
      Has_Exec    : Boolean := False;
      Pace        : Interrupt_Windows.Pace := Interrupt_Windows.Start;
   begin
      New_S := Old_S;
      OK := False;

      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (Old_S).Status /= Ready or else Images (Old_S).Users = 0 then
         Spinlocks.exitCriticalSection (Table_Lock);
         return;
      end if;
      if Images (Old_S).Committed_Scope and then Images (Old_S).Key.Scope = Target_Scope then
         Policy.Join (Images (Old_S).Users, Joined);
         Spinlocks.exitCriticalSection (Table_Lock);
         if Joined then
            New_S := Old_S;
            OK := True;
         end if;
         return;
      end if;

      Old_Content := Images (Old_S).Content_ID;
      Old_Pages := Images (Old_S).Pages;
      for K in 1 .. Images (Old_S).Key.Count loop
         if Images (Old_S).Key.Segments (K).Executable then
            Has_Exec := True;
         end if;
      end loop;

      -- Fast path 1 (O(1)): reuse an existing Ready/Cached share in Target_Scope
      -- with identical Content_ID.
      if Old_Content /= Policy.No_Content then
         for I in Images'Range loop
            if I /= Old_S
              and then Images (I).Status in Ready | Cached
              and then Images (I).Committed_Scope
              and then Images (I).Key.Scope = Target_Scope
              and then Policy.Same_Layout (Images (I).Key, Images (Old_S).Key)
              and then Images (I).Pages = Old_Pages
              and then Images (I).Content_ID = Old_Content
            then
               Policy.Join (Images (I).Users, Joined);
               if Joined then
                  if Images (I).Status = Cached then
                     Images (I).Status := Ready;
                     if Cached_Pages >= Images (I).Pages then
                        Cached_Pages := Cached_Pages - Images (I).Pages;
                     else
                        Cached_Pages := 0;
                     end if;
                  end if;
                  Images (I).Last_Used := Bump_LRU_Locked;
                  New_S := I;
                  Spinlocks.exitCriticalSection (Table_Lock);
                  OK := True;
                  return;
               end if;
            end if;
         end loop;
      end if;

      -- Fast path 2 (O(1) zero-copy in-place commit): if Old_S was freshly
      -- spawned and has never been committed to any running process (Users = 2:
      -- this unstarted process + caller's Retain ref), move Old_S directly
      -- into Target_Scope with zero frames allocated and zero bytes copied.
      if not Images (Old_S).Committed_Scope and then Images (Old_S).Users = 2 then
         Policy.Join (Images (Old_S).Users, Joined);
         if Joined then
            Images (Old_S).Key.Scope := Target_Scope;
            Images (Old_S).Committed_Scope := True;
            Images (Old_S).Last_Used := Bump_LRU_Locked;
            New_S := Old_S;
            Spinlocks.exitCriticalSection (Table_Lock);
            OK := True;
            return;
         end if;
      end if;

      -- Reserve a fresh Filling slot in Target_Scope (stealing an idle Cached
      -- slot if the table is full). Copy Key directly in-place to keep the
      -- 4 KiB kernel stack frame small.
      New_S := No_Share;
      for I in Images'Range loop
         if Images (I).Status = Free then
            New_S := I;
            exit;
         end if;
      end loop;
      if New_S = No_Share then
         Detach_Oldest_Cached_Locked (Evicted, Has_Evicted);
         if Has_Evicted then
            for I in Images'Range loop
               if Images (I).Status = Free then
                  New_S := I;
                  exit;
               end if;
            end loop;
         end if;
      end if;
      if New_S /= No_Share then
         Images (New_S) := (others => <>);
         Images (New_S).Status := Filling;
         Images (New_S).Key := Images (Old_S).Key;
         Images (New_S).Key.Scope := Target_Scope;
         Images (New_S).Users := 1;
         Images (New_S).Pages := Old_Pages;
         Images (New_S).Content_ID := Old_Content;
         Images (New_S).Committed_Scope := True;
         Images (New_S).Seal_ID := Images (Old_S).Seal_ID;
         Images (New_S).Seal_Base := Images (Old_S).Seal_Base;
         Images (New_S).Seal_Bytes := Images (Old_S).Seal_Bytes;
         Images (New_S).Last_Used := Bump_LRU_Locked;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);

      if Has_Evicted then
         Free_Detached (Evicted);
      end if;
      if New_S = No_Share then
         New_S := Old_S;
         return;
      end if;

      Init_Filling_Backing (New_S, Policy.Page_Count (Old_Pages), Backing_OK);
      if not Backing_OK then
         New_S := Old_S;
         return;
      end if;

      BuddyAllocator.alloc (0, Scratch);
      if Scratch = BuddyAllocator.NO_BLOCK_AVAILABLE then
         Release (New_S, Force_Free => True);
         New_S := Old_S;
         return;
      end if;

      declare
         Src_Frame  : Virtmem.PhysAddress;
         Dst_Frame  : Process_Frames.Process_Frame;
         Win        : System.Address;
         Bound      : Boolean;
         Copy_Good  : Boolean := True;
      begin
         for P in 0 .. Old_Pages - 1 loop
            Interrupt_Windows.Point (Pace);
            Process_Pool.Alloc_Frame (Dst_Frame);
            if not Process_Frames.Is_Frame (Dst_Frame) then
               Copy_Good := False;
               exit;
            end if;
            Src_Frame := Frame (Old_S, P);
            Kernel_Window.Open (Process_Frames.Make (Unsigned_64 (Src_Frame)), Win);
            Util.memCopy (Scratch, Win, Storage_Count (Policy.Page_Bytes));
            Kernel_Window.Close;

            Kernel_Window.Open (Dst_Frame, Win);
            Util.memCopy (Win, Scratch, Storage_Count (Policy.Page_Bytes));
            if Has_Exec then
               x86.cleanDCachePoC (Win, Policy.Page_Bytes);
            end if;
            Kernel_Window.Close;

            Set_Frame (New_S, P, Virtmem.PhysAddress (Process_Frames.Base (Dst_Frame)), Bound);
            if not Bound then
               Process_Pool.Free_Frame (Dst_Frame);
               Copy_Good := False;
               exit;
            end if;
         end loop;

         BuddyAllocator.free (0, Scratch);
         if not Copy_Good then
            Release (New_S, Force_Free => True);
            New_S := Old_S;
            return;
         end if;
      end;

      if Has_Exec then
         x86.invalidateICacheAllIS;
      end if;
      Publish (New_S);
      OK := True;
   end Rebind_Scope;

   procedure Evict_Cached
     (Target_Pages           : Natural;
      Freed_Pages            : out Natural;
      Allow_Interrupt_Window : Boolean := True)
   is
      Victim : Detached_Backing;
      Found  : Boolean;
   begin
      Freed_Pages := 0;
      if Target_Pages = 0 then
         return;
      end if;
      loop
         exit when Freed_Pages >= Target_Pages;
         Spinlocks.enterCriticalSection (Table_Lock);
         Detach_Oldest_Cached_Locked (Victim, Found);
         Spinlocks.exitCriticalSection (Table_Lock);
         exit when not Found;
         Free_Detached (Victim, Allow_Interrupt_Window);
         if Victim.Pages <= Natural'Last - Freed_Pages then
            Freed_Pages := Freed_Pages + Victim.Pages;
         else
            Freed_Pages := Natural'Last;
         end if;
      end loop;
   end Evict_Cached;

   procedure Purge_Scope (Scope : Policy.Isolation_Scope) is
      Victim : Detached_Backing;
      Found  : Boolean;
   begin
      loop
         Found := False;
         Spinlocks.enterCriticalSection (Table_Lock);
         for I in Images'Range loop
            if Images (I).Status = Cached and then Images (I).Users = 0
              and then Images (I).Key.Scope = Scope
            then
               Victim := Detach_Of (Images (I));
               if Cached_Pages >= Victim.Pages then
                  Cached_Pages := Cached_Pages - Victim.Pages;
               else
                  Cached_Pages := 0;
               end if;
               Images (I) := (others => <>);
               Found := True;
               exit;
            end if;
         end loop;
         Spinlocks.exitCriticalSection (Table_Lock);
         exit when not Found;
         Free_Detached (Victim);
      end loop;
   end Purge_Scope;

   procedure Fault_Plan
     (S          : Live_Share;
      Address    : Unsigned_64;
      Kind       : Policy.Access_Kind;
      Decision   : out Policy.Fault_Decision;
      Base_VA    : out Unsigned_64;
      First_Page : out Page_Index;
      Count      : out Natural;
      Executable : out Boolean)
   is
      FP, Cnt : Policy.Page_Count := 0;
      Img_Pages : Natural := 0;
   begin
      Decision := Policy.Outside_Image;
      Base_VA := 0;
      First_Page := 0;
      Count := 0;
      Executable := False;

      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (S).Status = Ready and then Images (S).Users > 0
        and then Policy.Valid (Images (S).Key)
      then
         Img_Pages := Images (S).Pages;
         Policy.Plan_Fault
           (K          => Images (S).Key,
            Address    => Address,
            Kind       => Kind,
            Decision   => Decision,
            Base_VA    => Base_VA,
            First_Page => FP,
            Count      => Cnt,
            Executable => Executable);
         if Decision = Policy.Map_Cluster then
            if FP + Cnt <= Policy.Page_Count (Img_Pages) then
               First_Page := Page_Index (FP);
               Count := Natural (Cnt);
            else
               Decision := Policy.Outside_Image;
               Base_VA := 0;
               Executable := False;
            end if;
         end if;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
   end Fault_Plan;

   procedure Pin_View (S : Live_Share; Page : Page_Index; Frame : Virtmem.PhysAddress;
                       Pinned : out Boolean) is
   begin
      Pinned := False;
      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (S).Status = Ready and then Images (S).Users > 0
        and then Page < Images (S).Pages
      then
         declare
            Frames : Frame_Table (0 .. Images (S).Pages - 1)
              with Import, Address => Images (S).Table;
         begin
            if Frames (Page) = Frame and then Frame /= 0 then
               BuddyAllocator.pinKernelHeldFrame (Frame, Pinned);
            end if;
         end;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
   end Pin_View;

   procedure Page_Of (S : Live_Share; Address : Unsigned_64; Page : out Page_Index;
                      Inside : out Boolean) is
      Base : Natural := 0;
      Span : Unsigned_64;
   begin
      Page := 0;
      Inside := False;
      Spinlocks.enterCriticalSection (Table_Lock);
      if Images (S).Status /= Free then
         for K in 1 .. Images (S).Key.Count loop
            declare
               Seg : Policy.Segment renames Images (S).Key.Segments (K);
            begin
               Span := Policy.Pages_Of (Seg);
               if Address >= Seg.Address and then (Address - Seg.Address) / Policy.Page_Bytes < Span then
                  Page := Base + Natural ((Address - Seg.Address) / Policy.Page_Bytes);
                  Inside := True;
                  exit;
               end if;
               Base := Base + Natural (Span);
            end;
         end loop;
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
   end Page_Of;

   -- The (key, reason) pairs already said, newest over oldest.
   Said_Capacity : constant := 32;
   type Said_Entry is record
      Used : Boolean := False;
      Key  : Policy.Key;
      Why  : Fallback := No_Room;
   end record;
   Said : array (1 .. Said_Capacity) of Said_Entry;
   Said_Next : Positive range 1 .. Said_Capacity := 1;

   function Reason_Name (Why : Fallback) return String is
     (case Why is
        when Quota_Refused => "quota-refused",
        when No_Room => "no-room",
        when Frame_Refused => "frame-refused",
        when Charge_Refused => "charge-refused",
        when Source_Unreadable => "source-unreadable",
        when Bytes_Differ => "bytes-differ");

   procedure Note_Fallback (K : Policy.Key; Why : Fallback; Name : String) is
      Seen : Boolean := False;
      Last : Natural := Name'First - 1;
   begin
      Spinlocks.enterCriticalSection (Table_Lock);
      for E of Said loop
         if E.Used and then E.Why = Why and then Policy.Same (E.Key, K) then
            Seen := True;
         end if;
      end loop;
      if not Seen then
         Said (Said_Next) := (Used => True, Key => K, Why => Why);
         Said_Next := (if Said_Next = Said_Capacity then 1 else Said_Next + 1);
      end if;
      Spinlocks.exitCriticalSection (Table_Lock);
      if Seen then
         return;
      end if;
      -- The name up to its first NUL (a fixed 16-character field).
      for I in Name'Range loop
         exit when Name (I) = ASCII.NUL;
         Last := I;
      end loop;
      TextIO.println ("Process.Loader: image not shared: " & Name (Name'First .. Last) &
                      " reason=" & Reason_Name (Why));
   end Note_Fallback;

   procedure Statistics (Count, Frames : out Natural) is
   begin
      Count := 0;
      Frames := 0;
      Spinlocks.enterCriticalSection (Table_Lock);
      for I of Images loop
         if I.Status /= Free then
            Count := Count + 1;
            Frames := Frames + I.Pages;
         end if;
      end loop;
      Spinlocks.exitCriticalSection (Table_Lock);
   end Statistics;

   type Images_Array is array (Live_Share) of Image;

   function Hot_Swap_State_Bytes return Unsigned_64 is
     (Unsigned_64 (Images_Array'Size / System.Storage_Unit));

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
         Wire : Images_Array with Import, Address => Dest;
      begin
         for I in Live_Share loop
            Wire (I) := Images (I);
         end loop;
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
      Spinlocks.Initialize (Table_Lock);
      Cached_Pages := 0;
      Next_Content_ID := Policy.No_Content;
      Next_LRU := 0;
      declare
         Wire : Images_Array with Import, Address => Src;
      begin
         for I in Live_Share loop
            Images (I) := Wire (I);
            if Images (I).Status = Cached then
               Cached_Pages := Cached_Pages + Images (I).Pages;
            end if;
            if Images (I).Content_ID > Next_Content_ID then
               Next_Content_ID := Images (I).Content_ID;
            end if;
            if Images (I).Last_Used > Next_LRU then
               Next_LRU := Images (I).Last_Used;
            end if;
         end loop;
      end;
      OK := True;
   end Adopt_Hot_Swap_State;

end Image_Shares;
