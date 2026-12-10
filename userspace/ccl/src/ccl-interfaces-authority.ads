------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Typed CCL interface for 5-W Effective Authority & Trust Zone inspection
--  (CTX-002.6): authority.zones, authority.self, and authority.of <pid>.
------------------------------------------------------------------------------
with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;

package CCL.Interfaces.Authority with SPARK_Mode is
   use Standard.Interfaces;

   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS    : constant := 3;
   PUBLISHED_TYPES      : constant := 3;

   TYPE_SOURCE : constant String :=
     "(type Trust_Zone (record (name String) (processes Integer) (shielded Boolean) " &
     "(frozen Boolean) (network Boolean) (lan Boolean) (depth Integer))) " &
     "(type Effective_Authority (record (pid Integer) (zone String) (who String) " &
     "(where String) (when_active String) (what_network String) (what_fs String) " &
     "(what_brokers String) (why String) (shielded Boolean) (frozen Boolean)))";

   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#E577_245E_808D_F76F#,
      16#7205_C1D1_F4DA_4B53#,
      16#A3C5_E045_E45A_5830#,
      16#0865_8146_2AF1_178C#];
   ZONE_KEY : constant CCL.Objects.Schema_Key :=
     [16#D543_F5CE_2B87_F0DF#,
      16#470F_6E4B_761B_1DB7#,
      16#1B8F_DB46_0F78_63C3#,
      16#CF81_3658_9DC9_9274#];
   ZONES_KEY : constant CCL.Objects.Schema_Key :=
     [16#48BB_8EBB_2DA9_C72D#,
      16#7878_0C8B_4F4B_DC3F#,
      16#E925_B77E_E7C3_0BD1#,
      16#5DA5_037F_6654_D511#];
   AUTHORITY_KEY : constant CCL.Objects.Schema_Key :=
     [16#5A1B_BFA6_AC68_8077#,
      16#0CCF_0E8A_1032_1F61#,
      16#3BDA_6E58_AD6A_C029#,
      16#BDC4_E55F_F589_2396#];

   MAX_ZONES    : constant := 32;
   MAX_NAME     : constant := 32;
   MAX_TEXT     : constant := 128;

   type Zone_Entry is record
      Name      : String (1 .. MAX_NAME) := [others => ' '];
      Name_Len  : Natural := 0;
      Processes : Integer_64 := 0;
      Shielded  : Boolean := False;
      Frozen    : Boolean := False;
      Network   : Boolean := False;
      LAN       : Boolean := False;
      Depth     : Integer_64 := 0;
   end record;

   type Zone_Entry_Array is array (Positive range <>) of Zone_Entry;

   type Authority_Record is record
      PID              : Integer_64 := 0;
      Zone             : String (1 .. MAX_NAME) := [others => ' '];
      Zone_Len         : Natural := 0;
      Who              : String (1 .. MAX_TEXT) := [others => ' '];
      Who_Len          : Natural := 0;
      Where            : String (1 .. MAX_TEXT) := [others => ' '];
      Where_Len        : Natural := 0;
      When_Active      : String (1 .. MAX_TEXT) := [others => ' '];
      When_Active_Len  : Natural := 0;
      What_Network     : String (1 .. MAX_TEXT) := [others => ' '];
      What_Network_Len : Natural := 0;
      What_FS          : String (1 .. MAX_TEXT) := [others => ' '];
      What_FS_Len      : Natural := 0;
      What_Brokers     : String (1 .. MAX_TEXT) := [others => ' '];
      What_Brokers_Len : Natural := 0;
      Why              : String (1 .. MAX_TEXT) := [others => ' '];
      Why_Len          : Natural := 0;
      Shielded         : Boolean := False;
      Frozen           : Boolean := False;
   end record;

   type Operation is
     (Zones, Self, Of_Pid, Zone_By_Name, Create_Zone, Pause_Zone, Resume_Zone, Wipe_Zone, Export_CCL);

   function Name (Item : Operation) return String is
     (case Item is
         when Zones        => "zones",
         when Self         => "self",
         when Of_Pid       => "of",
         when Zone_By_Name => "zone",
         when Create_Zone  => "create",
         when Pause_Zone   => "pause",
         when Resume_Zone  => "resume",
         when Wipe_Zone    => "wipe",
         when Export_CCL   => "export");

   FIRST_BINDING : constant Unsigned_32 := CCL.Binding_Blocks.First (CCL.Binding_Blocks.Authority);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));

   type Contracts is record
      Zone, Zones, Authority : CCL.Objects.Binding;
   end record;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean);

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);

   procedure Zones_Value
     (Contract : CCL.Objects.Binding;
      Entries  : Zone_Entry_Array;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
     with Pre => Entries'Length <= MAX_ZONES;

   procedure Authority_Value
     (Contract : CCL.Objects.Binding;
      Info     : Authority_Record;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

end CCL.Interfaces.Authority;
