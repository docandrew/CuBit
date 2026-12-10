------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Typed CCL interface for snapshots.svc (system generations, Storehouse
--  inspection, live app/service activation with Try-It rollback safety, and
--  Storehouse garbage collection). Published only when the program holds
--  snapshots-observer.
------------------------------------------------------------------------------
with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;

package CCL.Interfaces.Snapshots with SPARK_Mode is
   use Standard.Interfaces;

   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS : constant := 7;
   PUBLISHED_TYPES : constant := 6;

   TYPE_SOURCE : constant String :=
     "(type Snapshot_Status (record (current Integer) (latest Integer) (try_active Boolean) " &
     "(try_remaining_s Integer))) (type Snapshot_Info (record (number Integer) (current Boolean) " &
     "(starred Boolean) (label String) (summary String))) (type Snapshot_Switch_Report (record " &
     "(ok Boolean) (current Integer) (message String))) (type Storehouse_GC_Report (record " &
     "(ok Boolean) (removed Integer) (kept Integer))) (type Activate_Request (record " &
     "(service String) (digest String) (try_seconds Integer) (label String)))";

   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#37D7_3A8F_6B65_5F84#,
      16#CCD1_C65A_FDD6_039B#,
      16#EE39_3DE4_D523_1993#,
      16#66C2_D934_3FD3_021E#];
   STATUS_KEY : constant CCL.Objects.Schema_Key :=
     [16#1C8D_535E_9734_C640#,
      16#BE18_B523_EC42_712F#,
      16#8D21_AC2A_B540_2C87#,
      16#B62D_DEEB_8C16_0374#];
   INFO_KEY : constant CCL.Objects.Schema_Key :=
     [16#D2E7_F38D_FB66_7F87#,
      16#A369_E08E_7C51_A86E#,
      16#C22E_827C_EB46_624D#,
      16#F737_22F7_AB38_10F6#];
   LIST_KEY : constant CCL.Objects.Schema_Key :=
     [16#5E38_706C_8ADC_5D9F#,
      16#9F91_D142_4722_636A#,
      16#6EEC_CFC1_2874_DC22#,
      16#BB8A_A694_FA2F_42A3#];
   SWITCH_KEY : constant CCL.Objects.Schema_Key :=
     [16#3452_312E_97FC_8012#,
      16#B941_4ED0_8D28_45B9#,
      16#32B7_E641_12F1_E31F#,
      16#14CF_01B1_0CC1_4F5F#];
   GC_KEY : constant CCL.Objects.Schema_Key :=
     [16#6D0F_A2A5_FE68_A714#,
      16#B226_E25E_5FEC_1235#,
      16#064F_42C5_6BE6_F9FD#,
      16#9C10_786A_256A_F14A#];
   ACTIVATE_KEY : constant CCL.Objects.Schema_Key :=
     [16#9DE3_23A2_5F98_DC19#,
      16#A998_E961_295C_9AD9#,
      16#2F41_65B3_EF18_F8A2#,
      16#CF8B_F91A_83E0_26EB#];
   TEXT_KEY : constant CCL.Objects.Schema_Key :=
     [16#0E2B_AE02_041B_6B28#,
      16#D0FA_D504_F5E9_6ADF#,
      16#CEC0_A966_76ED_C6CC#,
      16#27DD_5AAF_04A5_D888#];

   --  Activate_Request field positions (1-based).
   ACTIVATE_SERVICE     : constant := 1;
   ACTIVATE_DIGEST      : constant := 2;
   ACTIVATE_TRY_SECONDS : constant := 3;
   ACTIVATE_LABEL       : constant := 4;

   MAX_LABEL   : constant := 64;
   MAX_SUMMARY : constant := 160;
   MAX_ENTRIES : constant := 48;

   type Snapshot_Entry is record
      Number      : Integer_64 := 0;
      Current     : Boolean := False;
      Starred     : Boolean := False;
      Label       : String (1 .. MAX_LABEL) := [others => ' '];
      Label_Len   : Natural := 0;
      Summary     : String (1 .. MAX_SUMMARY) := [others => ' '];
      Summary_Len : Natural := 0;
   end record;

   type Snapshot_Entry_Array is array (Positive range <>) of Snapshot_Entry;

   type Operation is
     (Status, List, Show, Diff, Record_Snap, Activate, Switch, Confirm, Rollback, GC);

   function Name (Item : Operation) return String is
     (case Item is
         when Status      => "status",
         when List        => "list",
         when Show        => "show",
         when Diff        => "diff",
         when Record_Snap => "record",
         when Activate    => "activate",
         when Switch      => "switch",
         when Confirm     => "confirm",
         when Rollback    => "rollback",
         when GC          => "gc");

   FIRST_BINDING : constant Unsigned_32 := CCL.Binding_Blocks.First (CCL.Binding_Blocks.Snapshots);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));

   type Contracts is record
      Status, Info, List, Switch, GC, Activate, Text : CCL.Objects.Binding;
   end record;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean);

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);

   procedure Status_Value
     (Contract        : CCL.Objects.Binding;
      Current         : Integer_64;
      Latest          : Integer_64;
      Try_Active      : Boolean;
      Try_Remaining_S : Integer_64;
      Result          : out CCL.Objects.Image;
      Built           : out Boolean);

   procedure List_Value
     (Contract : CCL.Objects.Binding;
      Entries  : Snapshot_Entry_Array;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
     with Pre => Entries'Length <= MAX_ENTRIES;

   procedure Switch_Value
     (Contract : CCL.Objects.Binding;
      OK       : Boolean;
      Current  : Integer_64;
      Message  : String;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

   procedure GC_Value
     (Contract : CCL.Objects.Binding;
      OK       : Boolean;
      Removed  : Integer_64;
      Kept     : Integer_64;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

   procedure Text_Value
     (Contract : CCL.Objects.Binding;
      Content  : String;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

end CCL.Interfaces.Snapshots;
