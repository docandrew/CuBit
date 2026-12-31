-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- @summary
-- KERN-006 layers 1 & 2: the kernel's table of shared images. Processes
-- loaded from the same image within the same Trust Domain isolation scope
-- share one set of frames for its read-only segments, demand-mapped in
-- aligned RAM clusters and retained in a bounded LRU cache when idle.
--
-- @description
-- An image's frames are the kernel's, not a process's: no process owns
-- them (BuddyAllocator's owner stays No_Owner), so no process can grant,
-- lend or DMA them, and a debug view reaches them only through Pin_View.
-- They are mapped read-only (text read+execute) and never writable, so
-- nothing is copy-on-write: writable segments are copied at load.
--
-- Charges, one explicit rule:
--  * physically once: the frames are charged to the image's own ledger
--    (a Memory_Accounting account opened for it), freed with the image;
--  * each process mapping the image is charged its pages in its own
--    quota, as if they were private (Process.Loader reserves them): a
--    quota never depends on what else runs, and is the same whether a
--    load shares or not. The process reads the shared part as
--    Shared_Image_Bytes in its readiness page, beside Owned_Bytes.
--
-- States:
--  * Free: unused table slot;
--  * Filling: the first loader copies the image into fresh frames (invisible
--    to other loaders until Publish);
--  * Ready: published with Users > 0;
--  * Cached: published with Users = 0, retained in RAM up to Cache_Budget
--    and automatically evicted oldest-first under memory pressure or Trust
--    Domain revocation.
--
-- Locking: one leaf lock (Table_Lock) over the table; under it, only the
-- buddy allocator's lock (pins). Frames and ledgers are allocated/freed
-- with no lock held.
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with Virtmem;
with Image_Share_Policy;

package Image_Shares is
   package Policy renames Image_Share_Policy;

   -- Images shared or cached at once: one per distinct (Scope, Image) entry.
   -- A load finding the table full of active images copies privately.
   Capacity : constant := 256;
   type Share is range 0 .. Capacity;
   No_Share : constant Share := 0;
   subtype Live_Share is Share range 1 .. Capacity;

   -- A page of an image: its segments' pages in order, from 0.
   subtype Page_Index is Natural;

   -- Join a Ready/Cached image matching K (Fresh False), or reserve a new one
   -- of Pages pages for the caller to fill (Fresh True; Set_Frame every page,
   -- then Publish). When Source_Seal /= No_Seal matches the existing image's
   -- kernel-verified read-only seal and source range, Seal_Matched is True
   -- and the caller may skip the byte-by-byte source comparison.
   procedure Acquire
     (K            : Policy.Key;
      Pages        : Policy.Page_Count;
      Source_Seal  : Policy.Source_Seal_ID := Policy.No_Seal;
      Source_Base  : Unsigned_64 := 0;
      Source_Bytes : Unsigned_64 := 0;
      S            : out Share;
      Fresh        : out Boolean;
      Seal_Matched : out Boolean);

   -- Upgrade an already-verified Ready image with a kernel-verified read-only
   -- source seal so subsequent spawns from the same sealed cache slot hit in O(1).
   procedure Record_Seal
     (S            : Live_Share;
      Source_Seal  : Policy.Source_Seal_ID;
      Source_Base  : Unsigned_64;
      Source_Bytes : Unsigned_64);

   function Pages (S : Live_Share) return Natural;

   -- The frame of one page (0 if not yet set).
   function Frame (S : Live_Share; Page : Page_Index) return Virtmem.PhysAddress
     with Pre => Page < Pages (S);

   -- While Filling, by the filler: a fresh, unpublished frame becomes
   -- page Page of the image, charged to the image's ledger (OK False: the
   -- charge could not be bound; the caller frees the frame).
   procedure Set_Frame (S : Live_Share; Page : Page_Index; Frame : Virtmem.PhysAddress;
                        OK : out Boolean)
     with Pre => Page < Pages (S);

   -- Filled: others may join now.
   procedure Publish (S : Live_Share);

   -- A user stops mapping the image. The last user either retains a published
   -- image in the bounded idle cache (unless Force_Free is True) or frees
   -- every frame and the ledger immediately.
   procedure Release (S : Live_Share; Force_Free : Boolean := False);

   -- True when S is Ready, has Scope = Expected, and is committed to that scope
   -- (fast O(1) check before Resume_Process or Bind_Process).
   function Matches_Scope
     (S : Live_Share; Expected : Policy.Isolation_Scope) return Boolean;

   -- Increment Users on a Ready share (used by Process.Domains before dropping
   -- Process.lock during Trust-Domain scope rebinding).
   procedure Retain (S : Live_Share; Retained : out Boolean);

   -- Acquire or clone an immutable share with the same content as Old_S in
   -- Target_Scope so distinct Trust Domains never share physical code/rodata
   -- frames. Caller holds a live reference to Old_S (not released by this
   -- call). On OK True, New_S carries a new caller reference (or equals Old_S
   -- with Users incremented if already in Target_Scope).
   procedure Rebind_Scope
     (Old_S        : Live_Share;
      Target_Scope : Policy.Isolation_Scope;
      New_S        : out Share;
      OK           : out Boolean);

   -- Evict oldest idle Cached (Users = 0) images until at least Target_Pages
   -- frames have been released or no cached images remain. Never touches
   -- active (Users > 0) or Filling images.
   procedure Evict_Cached
     (Target_Pages           : Natural;
      Freed_Pages            : out Natural;
      Allow_Interrupt_Window : Boolean := True);

   -- Immediately drop every idle Cached (Users = 0) image belonging to Scope
   -- (called on Trust Domain revocation).
   procedure Purge_Scope (Scope : Policy.Isolation_Scope);

   -- RAM-only demand-mapping plan (KERN-006 layer 2): delegates to SPARK-proved
   -- Image_Share_Policy.Plan_Fault for a Ready share S.
   procedure Fault_Plan
     (S          : Live_Share;
      Address    : Unsigned_64;
      Kind       : Policy.Access_Kind;
      Decision   : out Policy.Fault_Decision;
      Base_VA    : out Unsigned_64;
      First_Page : out Page_Index;
      Count      : out Natural;
      Executable : out Boolean);

   -- For a debug view of a target that maps S: pin page Page's frame if it
   -- is Frame and the image is still mapped by someone (Pinned False
   -- otherwise). The view holds the pin as it holds an owned frame's.
   procedure Pin_View (S : Live_Share; Page : Page_Index; Frame : Virtmem.PhysAddress;
                       Pinned : out Boolean);

   -- The image page at user address Address of a process mapping S
   -- (Inside False: none of S's segments holds it).
   procedure Page_Of (S : Live_Share; Address : Unsigned_64; Page : out Page_Index;
                      Inside : out Boolean);

   -- Why a load copied its read-only segments privately instead:
   --  Quota_Refused: the process's quota could not take its pages;
   --  No_Room: the table or the kernel's memory for it was full;
   --  Frame_Refused: no frame for a fresh image's page;
   --  Charge_Refused: a fresh frame's charge could not be bound;
   --  Source_Unreadable: the load's own bytes could not be read;
   --  Bytes_Differ: the image under the same key holds other bytes.
   type Fallback is (Quota_Refused, No_Room, Frame_Refused, Charge_Refused,
                     Source_Unreadable, Bytes_Differ);

   -- Say on the console that a load of Name was not shared, and Why, once
   -- per image (its key) and reason: "image not shared: NAME reason=WHY".
   procedure Note_Fallback (K : Policy.Key; Why : Fallback; Name : String);

   -- Images in the table and their frames (for the boot log and tests).
   procedure Statistics (Count, Frames : out Natural);

   -- Hot-swap state snapshot (SEC_IMAGE_SHARES).
   function Hot_Swap_State_Bytes return Unsigned_64;
   procedure Export_Hot_Swap_State
     (Dest      : System.Address;
      Max_Bytes : Unsigned_64;
      Written   : out Unsigned_64);
   procedure Adopt_Hot_Swap_State
     (Src   : System.Address;
      Bytes : Unsigned_64;
      OK    : out Boolean);

end Image_Shares;
