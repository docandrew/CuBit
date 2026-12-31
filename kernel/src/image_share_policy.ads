-------------------------------------------------------------------------------
-- CuBit OS
-- Copyright (C) 2026 Jon Andrew
-- SPDX-License-Identifier: GPL-3.0-or-later
--
-- @summary
-- KERN-006 layers 1 & 2, the rules: processes loaded from the same image
-- within the same Trust Domain isolation scope share the frames of its
-- read-only segments, demand-mapped in bounded RAM clusters and retained in a
-- bounded reclaimable cache when idle.
--
-- @description
-- What may be shared: a PT_LOAD segment that is read-only (R or R+X, never
-- W) and starts on a page. Writable segments are copied at load, as before;
-- nothing is ever copy-on-write.
--
-- Isolation: each Trust Domain gets its own Isolation_Scope so processes in
-- different Trust Domains never share physical code/rodata frames (blocking
-- cross-domain Flush+Reload instruction-cache side channels).
--
-- Demand mapping: Plan_Fault admits read and execute faults inside a shared
-- image in aligned clusters of at most Cluster_Pages pages strictly clamped
-- to one segment. Write faults inside a shared image and execute faults on
-- non-executable segments are always denied (Permission_Denied), preserving
-- strict W^X and NXE by proof.
--
-- Users: how many processes map an image's frames. When the last user leaves,
-- Release_Step decides whether a published image is retained in the bounded
-- idle cache (Retain_Cached) or freed immediately (Free_Now).
-------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Image_Share_Policy with SPARK_Mode => On, Pure is

   Page_Bytes : constant := 4096;

   -- An image's read-only segments the kernel shares: Ladybird's and the
   -- native programs' links have two (text, rodata); more are loaded
   -- privately, as before.
   Maximum_Segments : constant := 8;
   type Segment_Count is range 0 .. Maximum_Segments;
   subtype Segment_Index is Segment_Count range 1 .. Maximum_Segments;

   -- Distinct strong types for Trust Domain isolation, image content identity,
   -- and kernel-verified read-only source seals.
   type Isolation_Scope is new Unsigned_64;
   System_Scope : constant Isolation_Scope := 0;

   type Content_Identity is new Unsigned_64;
   No_Content : constant Content_Identity := 0;

   type Source_Seal_ID is new Unsigned_64;
   No_Seal : constant Source_Seal_ID := 0;

   -- Bounded RAM-only demand-mapping cluster size (64 KiB), always clamped to
   -- one segment so flags never cross segment boundaries.
   Cluster_Pages : constant := 16;

   type Access_Kind is (Read_Access, Write_Access, Execute_Access);
   type Fault_Decision is (Outside_Image, Permission_Denied, Map_Cluster);

   -- ELF program-header flags (ELF.PF_*), as the loader reads them.
   Flag_Execute : constant := 1;
   Flag_Write   : constant := 2;
   Flag_Read    : constant := 4;

   -- Pages in one image: the loader's frame count is a Natural.
   subtype Page_Count is Unsigned_64 range 0 .. Unsigned_64 (Natural'Last);

   type Segment is record
      Address      : Unsigned_64 := 0;
      Offset       : Unsigned_64 := 0;
      File_Bytes   : Unsigned_64 := 0;
      Memory_Bytes : Unsigned_64 := 0;
      Executable   : Boolean := False;
   end record;
   type Segment_Array is array (Segment_Index) of Segment;

   type Key is record
      Scope       : Isolation_Scope := System_Scope;
      Entry_Point : Unsigned_64 := 0;
      Count       : Segment_Count := 0;
      Segments    : Segment_Array := [others => <>];
   end record;

   -- A segment the kernel may share: read-only, on a page, not empty, its
   -- file part within its memory part (ELF_Admission checked the image), and
   -- its mapped virtual span does not wrap the 64-bit address space.
   function Shareable (Flags : Unsigned_32; Address, File_Bytes, Memory_Bytes : Unsigned_64)
     return Boolean is
     ((Flags = Flag_Read or else Flags = (Flag_Read or Flag_Execute))
      and then Address mod Page_Bytes = 0
      and then Memory_Bytes > 0
      and then File_Bytes <= Memory_Bytes
      and then Memory_Bytes <= Unsigned_64'Last - (Page_Bytes - 1)
      and then ((Memory_Bytes + (Page_Bytes - 1)) / Page_Bytes) * Page_Bytes
               <= Unsigned_64'Last - Address)
   with Post => (if Shareable'Result then (Flags and Flag_Write) = 0);

   function Pages_Of (S : Segment) return Unsigned_64 is
     ((S.Memory_Bytes + (Page_Bytes - 1)) / Page_Bytes)
   with Pre => S.Memory_Bytes <= Unsigned_64'Last - (Page_Bytes - 1);

   -- A well-formed key: every used segment shareable (so never writable) and
   -- its page-rounded virtual span does not wrap 64-bit addresses.
   function Valid (K : Key) return Boolean is
     (for all I in 1 .. K.Count =>
        K.Segments (I).Memory_Bytes > 0
        and then K.Segments (I).Memory_Bytes <= Unsigned_64'Last - (Page_Bytes - 1)
        and then K.Segments (I).File_Bytes <= K.Segments (I).Memory_Bytes
        and then K.Segments (I).Address mod Page_Bytes = 0
        and then Pages_Of (K.Segments (I)) * Page_Bytes
                 <= Unsigned_64'Last - K.Segments (I).Address);

   -- Two loads with identical ELF layout (independent of Trust Domain scope).
   function Same_Layout (A, B : Key) return Boolean is
     (A.Entry_Point = B.Entry_Point
      and then A.Count = B.Count
      and then (for all I in 1 .. A.Count => A.Segments (I) = B.Segments (I)));

   -- Two loads of the same image in the same Trust Domain scope.
   function Same (A, B : Key) return Boolean is
     (A.Scope = B.Scope and then Same_Layout (A, B));

   function With_Scope (K : Key; Scope : Isolation_Scope) return Key is
     ((Scope       => Scope,
       Entry_Point => K.Entry_Point,
       Count       => K.Count,
       Segments    => K.Segments))
   with Post => With_Scope'Result.Scope = Scope
                and then Same_Layout (With_Scope'Result, K)
                and then Valid (With_Scope'Result) = Valid (K);

   -- The pages all of K's segments need (Fits: representable as a Page_Count).
   procedure Total_Pages (K : Key; Pages : out Page_Count; Fits : out Boolean)
     with Pre => Valid (K),
          Post => (if Fits then Pages > 0 or else K.Count = 0);

   -- Pure demand-mapping decision for a user/kernel access at Address against
   -- a shared image described by K.
   procedure Plan_Fault
     (K          : Key;
      Address    : Unsigned_64;
      Kind       : Access_Kind;
      Decision   : out Fault_Decision;
      Base_VA    : out Unsigned_64;
      First_Page : out Page_Count;
      Count      : out Page_Count;
      Executable : out Boolean)
     with Pre  => Valid (K),
          Post =>
            (if Decision = Map_Cluster then
                Kind /= Write_Access
                and then (Kind /= Execute_Access or else Executable)
                and then Base_VA mod Page_Bytes = 0
                and then Count >= 1
                and then Count <= Cluster_Pages
                and then Base_VA <= Address
                and then Count * Page_Bytes <= Unsigned_64'Last - Base_VA
                and then Address - Base_VA < Count * Page_Bytes
                and then First_Page <= Page_Count'Last - Count
             else
                Base_VA = 0
                and then First_Page = 0
                and then Count = 0
                and then not Executable);

   -- Users of one image's frames.
   Maximum_Users : constant := 65_536;
   type User_Count is range 0 .. Maximum_Users;

   -- Another process maps the image (Joined False: it is full; then the
   -- load copies privately).
   procedure Join (Users : in out User_Count; Joined : out Boolean)
     with Post => (if Users'Old < User_Count'Last
                   then Joined and then Users = Users'Old + 1
                   else not Joined and then Users = Users'Old);

   -- A process stops mapping it: Last when it was the only one (the
   -- frames go now).
   procedure Leave (Users : in out User_Count; Last : out Boolean)
     with Pre  => Users > 0,
          Post => Users = Users'Old - 1 and then Last = (Users = 0);

   -- Retained idle image cache budget: disabled under 512 MiB total RAM,
   -- otherwise up to Total_RAM / 8 capped at 256 MiB.
   Min_RAM_For_Cache_Pages : constant Page_Count := 131_072;
   Max_Cache_Budget_Pages  : constant Page_Count := 65_536;

   function Cache_Budget (Total_RAM_Pages : Page_Count) return Page_Count is
     (if Total_RAM_Pages < Min_RAM_For_Cache_Pages then 0
      elsif Total_RAM_Pages / 8 > Max_Cache_Budget_Pages then Max_Cache_Budget_Pages
      else Total_RAM_Pages / 8)
   with Post => Cache_Budget'Result <= Max_Cache_Budget_Pages
                and then (if Total_RAM_Pages < Min_RAM_For_Cache_Pages
                          then Cache_Budget'Result = 0);

   type Release_Action is (Keep_Active, Retain_Cached, Free_Now);

   -- Transition when a user leaves an image: retain published images in the
   -- bounded idle cache if they fit the budget; free immediately otherwise.
   procedure Release_Step
     (Users       : in out User_Count;
      Published   : Boolean;
      Image_Pages : Page_Count;
      Budget      : Page_Count;
      Action      : out Release_Action)
     with Pre  => Users > 0,
          Post => Users = Users'Old - 1
                  and then (if Users > 0 then Action = Keep_Active
                            elsif Published and then Budget > 0
                              and then Image_Pages > 0
                              and then Image_Pages <= Budget
                            then Action = Retain_Cached
                            else Action = Free_Now);

end Image_Share_Policy;
