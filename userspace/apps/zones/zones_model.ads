------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK model, DFS hierarchy ordering, and deterministic 3D floorplan
--  layout for zones.app (CTX-002.3 Slice 1).
--
--  @description
--  100% deployment-agnostic: knows zero hardcoded zone names (works identically
--  on PC, Server, and Embedded deployments). Computes non-overlapping room card
--  bounds guaranteed to fit within Canvas_Bounds and DFS tree rows preserving
--  parent-before-child ordering.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Domain_Control_ABI;

package Zones_Model with
   SPARK_Mode => On
is
   package DCA renames Domain_Control_ABI;
   use type DCA.Trust_Map_Flags;
   use type DCA.Authority_Flags;

   Max_Zones      : constant := 32;
   Max_Room_Procs : constant := 8;
   Max_Templates  : constant := 8;
   Max_Audit_Rows : constant := 40;

   subtype Zone_Count is Natural range 0 .. Max_Zones;
   subtype Zone_Index is Positive range 1 .. Max_Zones;
   subtype Room_Proc_Count is Natural range 0 .. Max_Room_Procs;
   subtype Room_Proc_Index is Positive range 1 .. Max_Room_Procs;
   subtype Template_Count is Natural range 0 .. Max_Templates;
   subtype Template_Index is Positive range 1 .. Max_Templates;
   subtype Audit_Count is Natural range 0 .. Max_Audit_Rows;
   subtype Audit_Index is Positive range 1 .. Max_Audit_Rows;

   type Layout_Rect is record
      X : Natural := 0;
      Y : Natural := 0;
      W : Natural := 0;
      H : Natural := 0;
   end record;

   type Proc_Sample is record
      PID      : Unsigned_64 := 0;
      Name     : String (1 .. 20) := [others => ' '];
      Name_Len : Natural range 0 .. 20 := 0;
      Mem_KiB  : Unsigned_64 := 0;
   end record;
   type Room_Proc_Array is array (Room_Proc_Index) of Proc_Sample;

   type Zone_Record is record
      Domain_Word        : Unsigned_64 := 0;
      Parent_Word        : Unsigned_64 := 0;
      Accent_RGB         : Unsigned_32 := 16#2E7180#;
      Flags              : DCA.Trust_Map_Flags := 0;
      Auth_Flags         : DCA.Authority_Flags := 0;
      Rank               : Unsigned_8 := 0;
      Depth              : Unsigned_8 := 0;
      Principal_Kind     : Unsigned_8 := 0;
      Auth_Level         : Unsigned_8 := 0;
      Subdomain_Budget   : Unsigned_8 := 0;
      Allowed_Roles_Mask : Unsigned_32 := 0;
      Max_Connections    : Unsigned_16 := 0;
      Process_Count      : Natural := 0;
      Memory_KiB         : Unsigned_64 := 0;
      Label              : String (1 .. 24) := [others => ' '];
      Label_Len          : Natural range 0 .. 24 := 0;
      Storage_Root       : String (1 .. 64) := [others => ' '];
      Storage_Root_Len   : Natural range 0 .. 64 := 0;
      FS_Summary         : String (1 .. 128) := [others => ' '];
      FS_Summary_Len     : Natural range 0 .. 128 := 0;
      Basis              : String (1 .. 96) := [others => ' '];
      Basis_Len          : Natural range 0 .. 96 := 0;
      Authority_Loaded   : Boolean := False;
      Procs              : Room_Proc_Array;
      Proc_Count         : Room_Proc_Count := 0;
   end record;
   type Zone_Array is array (Zone_Index) of Zone_Record;

   type Template_Record is record
      Label            : String (1 .. 24) := [others => ' '];
      Label_Len        : Natural range 0 .. 24 := 0;
      Principal        : DCA.Wire_Principal_Kind := DCA.Principal_Standard_User;
      Accent_RGB       : Unsigned_32 := 16#2563EB#;
      Shielded         : Boolean := False;
      Allow_Network    : Boolean := True;
      Allow_LAN        : Boolean := True;
      Ephemeral        : Boolean := False;
      Require_HWKey    : Boolean := False;
      Rank             : DCA.Wire_Rank := 0;
      Subdomain_Budget : DCA.Wire_Subdomain_Depth := 2;
   end record;
   type Template_Array is array (Template_Index) of Template_Record;

   type Audit_Record is record
      Time_Ms  : Unsigned_64 := 0;
      Severity : Unsigned_8 := 0;
      Is_Trust : Boolean := False;
      Text     : String (1 .. 120) := [others => ' '];
      Text_Len : Natural range 0 .. 120 := 0;
   end record;
   type Audit_Array is array (Audit_Index) of Audit_Record;

   type Order_Array is array (Zone_Index) of Zone_Index;
   type Depth_Array is array (Zone_Index) of Natural;
   type Room_Rect_Array is array (Zone_Index) of Layout_Rect;

   function Is_Frozen (Z : Zone_Record) return Boolean is
     ((Z.Flags and DCA.TM_Flag_Frozen) /= 0);

   function Is_Shielded (Z : Zone_Record) return Boolean is
     ((Z.Flags and DCA.TM_Flag_Shielded) /= 0);

   function Allows_Net (Z : Zone_Record) return Boolean is
     ((Z.Flags and DCA.TM_Flag_Allow_Net) /= 0);

   function Allows_LAN (Z : Zone_Record) return Boolean is
     ((Z.Flags and DCA.TM_Flag_Allow_LAN) /= 0);

   function Is_System_Zone (Z : Zone_Record) return Boolean is
     ((Z.Auth_Flags and DCA.Auth_Flag_Is_System) /= 0
      or else Z.Domain_Word = 1);

   function Is_Ephemeral (Z : Zone_Record) return Boolean is
     ((Z.Auth_Flags and DCA.Auth_Flag_Ephemeral) /= 0);

   --  DFS parent-before-child hierarchy ordering for the left Domain Hierarchy
   --  tree. Every index in Order (1 .. Out_Count) is a valid index in 1 .. Count.
   procedure Build_Hierarchy_Order
     (Zones     : Zone_Array;
      Count     : Zone_Count;
      Order     : out Order_Array;
      Depths    : out Depth_Array;
      Out_Count : out Zone_Count)
   with
      Global => null,
      Post   =>
        Out_Count <= Count
        and then (for all K in 1 .. Out_Count => Order (K) <= Count);

   --  Deterministic 3D floorplan room layout for arbitrary Count zones inside
   --  Canvas_Bounds. Guarantees every placed room card fits strictly inside
   --  Canvas_Bounds when Canvas_Bounds is large enough (>= 160x100).
   procedure Compute_Floorplan_Layout
     (Order         : Order_Array;
      Count         : Zone_Count;
      Canvas_Bounds : Layout_Rect;
      Scroll_Y      : Natural;
      Rects         : out Room_Rect_Array;
      Content_H     : out Natural)
   with
      Global => null,
      Pre    => Canvas_Bounds.X <= 16_384
                and then Canvas_Bounds.Y <= 16_384
                and then Canvas_Bounds.W <= 16_384
                and then Canvas_Bounds.H <= 16_384
                and then Scroll_Y <= 16_384
                and then (for all K in 1 .. Count => Order (K) <= Max_Zones),
      Post   => Content_H <= 16_384;

   --  Derive lighter/darker 24-bit RGB bevel tones from a zone's Accent_RGB.
   function Scale_RGB (RGB : Unsigned_32; Num, Den : Positive) return Unsigned_32
   with
      Global => null,
      Pre    => Num <= 512 and then Den <= 512,
      Post   => Scale_RGB'Result <= 16#FFFFFF#;

   --  Bounded decimal formatting (pure SPARK, zero heap).
   function Format_Natural (V : Natural) return String
   with Global => null,
        Post   => Format_Natural'Result'First = 1
                  and then Format_Natural'Result'Length in 1 .. 12;

   function Format_MiB (KiB : Unsigned_64) return String
   with Global => null,
        Post   => Format_MiB'Result'First = 1
                  and then Format_MiB'Result'Length in 1 .. 32;

   function Principal_Label (Code : Unsigned_8) return String
   with Global => null;

   function Auth_Label (Code : Unsigned_8) return String
   with Global => null;

   subtype World_Coord is Integer range -16_384 .. 16_384;

   Node_World_W : constant Positive := 196;
   Node_World_H : constant Positive := 104;

   type Node_Position is record
      X      : World_Coord := 0;
      Y      : World_Coord := 0;
      W      : Positive range 120 .. 480 := Node_World_W;
      H      : Positive range 80 .. 320  := Node_World_H;
      Placed : Boolean := False;
   end record;
   type Node_Position_Array is array (Zone_Index) of Node_Position;

   type Boundary_Kind is
     (Kind_Core,       --  System Core solid membrane
      Kind_Internet,   --  Online / Internet Access Venn region
      Kind_Protected,  --  Passphrase / Security Key Venn region (overlaps Internet!)
      Kind_Offline);   --  Strict Offline Air-Gap solid membrane

   type Boundary_Box is record
      Active : Boolean     := False;
      Min_X  : World_Coord := 0;
      Min_Y  : World_Coord := 0;
      Max_X  : World_Coord := 0;
      Max_Y  : World_Coord := 0;
      Count  : Zone_Count  := 0;
   end record;
   type Boundary_Array is array (Boundary_Kind) of Boundary_Box;

   --  Deterministic, deployment-agnostic Venn-diagram world-space placement:
   --    Col 0: System Core
   --    Col 1: Online & Open (Internet Venn only)
   --    Col 2: Online & Protected (Internet ∩ Protected Venn intersection)
   --    Col 3: Offline / Air-Gapped (Protected + Offline Membrane)
   procedure Compute_Venn_Layout
     (Zones : Zone_Array;
      Order : Order_Array;
      Count : Zone_Count;
      Nodes : out Node_Position_Array)
   with
      Global => null,
      Pre    => (for all K in 1 .. Count => Order (K) <= Max_Zones);

   --  Dynamically recompute Venn & Membrane bounding boxes from live node
   --  positions (works even after users drag room nodes interactively!).
   procedure Compute_Venn_Boundaries
     (Zones      : Zone_Array;
      Nodes      : Node_Position_Array;
      Count      : Zone_Count;
      Boundaries : out Boundary_Array)
   with
      Global => null;

   --  Plain-English user-story summaries (matching secrets.app tone).
   function Access_Summary (Z : Zone_Record) return String
   with Global => null;

   function Network_Summary (Z : Zone_Record) return String
   with Global => null;

   function Storage_Summary (Z : Zone_Record) return String
   with Global => null;

   function Room_Tag (Z : Zone_Record) return String
   with Global => null;

   function Network_Label (Z : Zone_Record) return String
   with Global => null;

end Zones_Model;
