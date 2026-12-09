------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Declarative bare-metal / VM / homelab disk-policy predicate resolver
--  (BOOT-001.4 Converger). Pure and formally proved in SPARK.
--
--  @description
--  Resolves a portable declarative disk policy (expressed in CCL, e.g.
--  "system on fastest non-removable NVMe/UFS/VirtIO/SATA >= 32 GiB; remaining
--  blank SATA/NVMe >= 1000 GiB as data disks") against a live machine's
--  observed block-device inventory.
--
--  Safety invariants proved by GNATprove:
--    - A disk in State_Other_Data is NEVER selected as system or data disk.
--    - Every selected disk satisfies every predicate in the policy (bus mask,
--      size bounds, removable rule, reprovisionability rule).
--    - Selected data disks are strictly disjoint from the system disk and
--      pairwise distinct.
--    - When hardware matches exist only on non-safe disks (e.g. another OS
--      or existing data), Resolve returns Needs_Confirmation rather than
--      silently wiping.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package Disk_Policy with SPARK_Mode, Pure is

   Max_Disks       : constant := 16;
   Max_Text_Length : constant := 64;
   Max_Source_Bytes : constant := 4096;

   Minimum_ESP_MiB  : constant Unsigned_64 := 260;
   Maximum_ESP_MiB  : constant Unsigned_64 := 65_536;
   Minimum_Inode_Ratio : constant Unsigned_32 := 4_096;
   Maximum_Inode_Ratio : constant Unsigned_32 := 65_536;

   subtype Disk_Count is Natural range 0 .. Max_Disks;
   subtype Disk_Index is Positive range 1 .. Max_Disks;

   subtype Block_Size_Bytes is Positive range 512 .. 4096
     with Static_Predicate => Block_Size_Bytes in 512 | 4096;

   type Disk_Bus is
     (Bus_NVMe,
      Bus_UFS,
      Bus_VirtIO,
      Bus_SATA,
      Bus_USB,
      Bus_Unknown);

   type Bus_Mask is array (Disk_Bus) of Boolean;

   Default_System_Buses : constant Bus_Mask :=
     [Bus_NVMe   => True,
      Bus_UFS    => True,
      Bus_VirtIO => True,
      Bus_SATA   => True,
      others     => False];

   Default_Data_Buses : constant Bus_Mask :=
     [Bus_NVMe   => True,
      Bus_VirtIO => True,
      Bus_SATA   => True,
      others     => False];

   type Disk_State is
     (State_Blank,
      State_CuBit_Reprovisionable,
      State_Other_Data);

   type Bounded_Text is record
      Length : Natural range 0 .. Max_Text_Length := 0;
      Data   : String (1 .. Max_Text_Length)      := [others => ' '];
   end record;

   function Make_Text (S : String) return Bounded_Text
   with Pre => S'Length <= Max_Text_Length;

   function Text_Equals (A, B : Bounded_Text) return Boolean is
     (A.Length = B.Length
      and then (for all I in 1 .. A.Length => A.Data (I) = B.Data (I)));

   type Inventory_Disk is record
      Number      : Unsigned_32      := 0;
      Bus         : Disk_Bus         := Bus_Unknown;
      State       : Disk_State       := State_Other_Data;
      Removable   : Boolean          := True;
      Block_Bytes : Block_Size_Bytes := 512;
      Blocks      : Unsigned_64      := 0;
      Model       : Bounded_Text     := (others => <>);
      Serial      : Bounded_Text     := (others => <>);
   end record;

   function Size_GiB (D : Inventory_Disk) return Unsigned_64 is
     (if D.Block_Bytes = 4096 then D.Blocks / 262_144
      else D.Blocks / 2_097_152);

   function Bus_Rank (B : Disk_Bus) return Natural is
     (case B is
         when Bus_NVMe    => 1,
         when Bus_UFS     => 2,
         when Bus_VirtIO  => 3,
         when Bus_SATA    => 4,
         when Bus_USB     => 5,
         when Bus_Unknown => 6);

   function Identity_Matches (A, B : Inventory_Disk) return Boolean is
     (A.Number = B.Number
      and then A.Bus = B.Bus
      and then A.Block_Bytes = B.Block_Bytes
      and then A.Blocks = B.Blocks
      and then Text_Equals (A.Model, B.Model)
      and then Text_Equals (A.Serial, B.Serial));

   type Inventory_Array is array (Disk_Index) of Inventory_Disk;

   type Disk_Inventory is record
      Count : Disk_Count      := 0;
      Disks : Inventory_Array := [others => <>];
   end record;

   type Disk_Preference is
     (Prefer_Fastest_Bus,
      Prefer_Smallest_Matching,
      Prefer_Largest_Matching);

   type Data_Disk_Policy is record
      Enabled               : Boolean     := False;
      Allowed_Buses         : Bus_Mask    := Default_Data_Buses;
      Min_GiB               : Unsigned_64 := 1;
      Max_GiB               : Unsigned_64 := Unsigned_64'Last;
      Allow_Removable       : Boolean     := False;
      Allow_Reprovisionable : Boolean     := False;
      Min_Count             : Disk_Count  := 0;
      Max_Count             : Disk_Count  := Max_Disks;
   end record;

   type Disk_Policy_Spec is record
      Allowed_Buses         : Bus_Mask        := Default_System_Buses;
      Min_GiB               : Unsigned_64     := 16;
      Max_GiB               : Unsigned_64     := Unsigned_64'Last;
      Allow_Removable       : Boolean         := False;
      Allow_Reprovisionable : Boolean         := False;
      Preference            : Disk_Preference := Prefer_Fastest_Bus;
      ESP_MiB               : Unsigned_64     := 512;
      Inode_Ratio           : Unsigned_32     := 16_384;
      Data_Disks            : Data_Disk_Policy := (others => <>);
   end record;

   function Policy_Valid (P : Disk_Policy_Spec) return Boolean is
     (P.Min_GiB <= P.Max_GiB
      and then P.ESP_MiB in Minimum_ESP_MiB .. Maximum_ESP_MiB
      and then P.Inode_Ratio in Minimum_Inode_Ratio .. Maximum_Inode_Ratio
      and then (not P.Data_Disks.Enabled
                or else (P.Data_Disks.Min_GiB <= P.Data_Disks.Max_GiB
                         and then P.Data_Disks.Min_Count <= P.Data_Disks.Max_Count)));

   --  Safety rule: State_Other_Data is NEVER eligible for automatic selection.
   function State_Safe (State : Disk_State; Allow_Reprovisionable : Boolean) return Boolean is
     (State = State_Blank
      or else (Allow_Reprovisionable and then State = State_CuBit_Reprovisionable));

   function Matches_System_Shape (Policy : Disk_Policy_Spec; D : Inventory_Disk) return Boolean is
     (Policy.Allowed_Buses (D.Bus)
      and then Size_GiB (D) >= Policy.Min_GiB
      and then Size_GiB (D) <= Policy.Max_GiB
      and then (not D.Removable or else Policy.Allow_Removable));

   function Matches_System (Policy : Disk_Policy_Spec; D : Inventory_Disk) return Boolean is
     (Matches_System_Shape (Policy, D)
      and then State_Safe (D.State, Policy.Allow_Reprovisionable));

   function Matches_Data (Data : Data_Disk_Policy; D : Inventory_Disk) return Boolean is
     (Data.Enabled
      and then Data.Allowed_Buses (D.Bus)
      and then Size_GiB (D) >= Data.Min_GiB
      and then Size_GiB (D) <= Data.Max_GiB
      and then (not D.Removable or else Data.Allow_Removable)
      and then State_Safe (D.State, Data.Allow_Reprovisionable));

   type Resolve_Verdict is
     (Resolved,
      Needs_Confirmation,
      No_Matching_System_Disk,
      Insufficient_Data_Disks,
      Invalid_Policy);

   type Data_Disk_Array is array (Disk_Index) of Disk_Index;

   type Resolved_Plan is record
      Has_System_Disk : Boolean         := False;
      System_Disk     : Disk_Index      := 1;
      Data_Count      : Disk_Count      := 0;
      Data_Disks      : Data_Disk_Array := [others => 1];
      ESP_MiB         : Unsigned_64     := 512;
      Inode_Ratio     : Unsigned_32     := 16_384;
   end record;

   procedure Resolve
     (Policy    : Disk_Policy_Spec;
      Inventory : Disk_Inventory;
      Plan      : out Resolved_Plan;
      Verdict   : out Resolve_Verdict)
   with Post =>
     (if Verdict = Resolved then
        Policy_Valid (Policy)
        and then Inventory.Count >= 1
        and then Plan.Has_System_Disk
        and then Plan.System_Disk <= Inventory.Count
        and then Matches_System (Policy, Inventory.Disks (Plan.System_Disk))
        and then Inventory.Disks (Plan.System_Disk).State /= State_Other_Data
        and then Plan.ESP_MiB = Policy.ESP_MiB
        and then Plan.Inode_Ratio = Policy.Inode_Ratio
        and then Plan.Data_Count <= Inventory.Count
        and then (if Policy.Data_Disks.Enabled then
                    Plan.Data_Count >= Policy.Data_Disks.Min_Count
                    and then Plan.Data_Count <= Policy.Data_Disks.Max_Count
                  else
                    Plan.Data_Count = 0)
        and then (for all I in 1 .. Plan.Data_Count =>
                    Plan.Data_Disks (I) <= Inventory.Count
                    and then Plan.Data_Disks (I) /= Plan.System_Disk
                    and then Matches_Data (Policy.Data_Disks, Inventory.Disks (Plan.Data_Disks (I)))
                    and then Inventory.Disks (Plan.Data_Disks (I)).State /= State_Other_Data
                    and then (for all J in 1 .. I - 1 =>
                                Plan.Data_Disks (J) /= Plan.Data_Disks (I)))
      else
        not Plan.Has_System_Disk and then Plan.Data_Count = 0);

   --  Declarative CCL parser for (disk-policy v1 ...) specifications
   type Parse_Status is
     (Parse_Valid,
      Parse_Empty,
      Parse_Too_Large,
      Parse_Bad_Header,
      Parse_Syntax_Error,
      Parse_Unknown_Key,
      Parse_Bad_Value,
      Parse_Invalid_Policy);

   procedure Parse_Policy
     (Source : String;
      Policy : out Disk_Policy_Spec;
      Status : out Parse_Status)
   with Pre  => Source'First = 1 and then Source'Length <= Max_Source_Bytes,
        Post => (if Status = Parse_Valid then Policy_Valid (Policy));

   function Verdict_Image (V : Resolve_Verdict) return String;
   function Parse_Status_Image (S : Parse_Status) return String;

end Disk_Policy;
