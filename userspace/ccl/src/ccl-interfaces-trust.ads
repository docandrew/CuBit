------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Strongly typed CCL interface for Visual Provenance & Trust Chains
--  (TRUST-001.3): trust.kernel, trust.of <target>, trust.signers, and
--  trust.signer <id>.
--
--  @description
--  Exposes Trust_Status, Trust_Link, Trust_Chain, and Trusted_Signer as
--  first-class strongly typed CCL values so ccl-console, ccl-workbench,
--  Settings, and Observatory can both render rich 3D beveled provenance
--  diagrams (CCL.Presentations.Trust_Chain) and query/filter fields directly.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CCL.Binding_Blocks;
with CCL.Catalog;
with CCL.Objects;

package CCL.Interfaces.Trust with SPARK_Mode is
   use Standard.Interfaces;

   PUBLISHED_INTERFACES : constant := 1;
   PUBLISHED_SCHEMAS    : constant := 5;
   PUBLISHED_TYPES      : constant := 6;

   TYPE_SOURCE : constant String :=
     "(type Trust_Status (enum Trusted Needs_Approval Dev_Build Blocked)) " &
     "(type Trust_Link (record (subject String) (relation String) (summary String) " &
     "(fingerprint String) (technical String) (status Trust_Status))) " &
     "(type Trust_Chain (record (title String) (status Trust_Status) " &
     "(links (List Trust_Link)))) " &
     "(type Trusted_Signer (record (id String) (name String) (protects String) " &
     "(origin String) (fingerprint String) (algorithm String) (status Trust_Status)))";

   --  Members of Trust_Status in declaration order (Variant_Cell is 1-based).
   type Trust_Status is (Trusted, Needs_Approval, Dev_Build, Blocked);

   DIGEST : constant CCL.Catalog.Descriptor_Digest :=
     [16#DB86_AFEA_2370_A994#,
      16#C2BF_485C_5C17_B6B6#,
      16#DC3D_B7C8_6610_D25E#,
      16#CCBD_32B8_7C8B_C137#];
   LINK_KEY : constant CCL.Objects.Schema_Key :=
     [16#3EBF_DBC8_D39D_C673#,
      16#530F_6676_B0AB_A107#,
      16#795B_CDF5_AD2C_96A8#,
      16#0FDE_F259_1161_3263#];
   LINKS_KEY : constant CCL.Objects.Schema_Key :=
     [16#F3E5_17E2_9947_A151#,
      16#9C18_A736_0DA7_4A1B#,
      16#FBBF_E517_5968_178B#,
      16#9912_522B_FD2B_1374#];
   CHAIN_KEY : constant CCL.Objects.Schema_Key :=
     [16#EBC7_9319_442A_CF6F#,
      16#A54A_06C2_C93B_88B3#,
      16#A6AE_62CB_6CA6_8DAF#,
      16#78DE_AB8F_D48B_97C0#];
   SIGNER_KEY : constant CCL.Objects.Schema_Key :=
     [16#5197_9D2F_FF4A_F78C#,
      16#5CC6_4282_AA43_6655#,
      16#FD16_981D_409E_66F0#,
      16#5926_DCDF_5A2F_8370#];
   SIGNERS_KEY : constant CCL.Objects.Schema_Key :=
     [16#35C5_8A25_7C75_F752#,
      16#AA1F_2A11_455D_9332#,
      16#FA4F_5B3E_029D_CBF0#,
      16#F774_3A77_F17D_CFF8#];

   MAX_LINKS   : constant := 6;
   MAX_SIGNERS : constant := 24;
   MAX_SHORT   : constant := 48;
   MAX_TEXT    : constant := 128;

   type Trust_Link_Record is record
      Subject         : String (1 .. MAX_TEXT) := [others => ' '];
      Subject_Len     : Natural := 0;
      Relation        : String (1 .. MAX_SHORT) := [others => ' '];
      Relation_Len    : Natural := 0;
      Summary         : String (1 .. MAX_TEXT) := [others => ' '];
      Summary_Len     : Natural := 0;
      Fingerprint     : String (1 .. MAX_TEXT) := [others => ' '];
      Fingerprint_Len : Natural := 0;
      Technical       : String (1 .. MAX_TEXT) := [others => ' '];
      Technical_Len   : Natural := 0;
      Status          : Trust_Status := Blocked;
   end record;

   type Trust_Link_Array is array (Positive range 1 .. MAX_LINKS) of Trust_Link_Record;

   type Trust_Chain_Record is record
      Title      : String (1 .. MAX_TEXT) := [others => ' '];
      Title_Len  : Natural := 0;
      Status     : Trust_Status := Blocked;
      Link_Count : Natural range 0 .. MAX_LINKS := 0;
      Links      : Trust_Link_Array := [others => (others => <>)];
   end record;

   type Trusted_Signer_Record is record
      ID              : String (1 .. MAX_SHORT) := [others => ' '];
      ID_Len          : Natural := 0;
      Name            : String (1 .. MAX_TEXT) := [others => ' '];
      Name_Len        : Natural := 0;
      Protects        : String (1 .. MAX_TEXT) := [others => ' '];
      Protects_Len    : Natural := 0;
      Origin          : String (1 .. MAX_TEXT) := [others => ' '];
      Origin_Len      : Natural := 0;
      Fingerprint     : String (1 .. MAX_TEXT) := [others => ' '];
      Fingerprint_Len : Natural := 0;
      Algorithm       : String (1 .. MAX_SHORT) := [others => ' '];
      Algorithm_Len   : Natural := 0;
      Status          : Trust_Status := Blocked;
   end record;

   type Trusted_Signer_Array is array (Positive range <>) of Trusted_Signer_Record;

   type Operation is (Kernel, Of_Target, Signers, Signer_By_Id);

   function Name (Item : Operation) return String is
     (case Item is
         when Kernel       => "kernel",
         when Of_Target    => "of",
         when Signers      => "signers",
         when Signer_By_Id => "signer");

   FIRST_BINDING : constant Unsigned_32 := CCL.Binding_Blocks.First (CCL.Binding_Blocks.Trust);
   function Binding_Of (Item : Operation) return Unsigned_32 is
     (FIRST_BINDING + Operation'Pos (Item));

   type Contracts is record
      Link, Links, Chain, Signer, Signers : CCL.Objects.Binding;
   end record;

   procedure Define_Types (Bound : out Contracts; Accepted : out Boolean);

   procedure Publish
     (Item : in out CCL.Catalog.Interface_Catalog; Error : out CCL.Catalog.Catalog_Error);

   procedure Chain_Value
     (Contract : CCL.Objects.Binding;
      Info     : Trust_Chain_Record;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

   procedure Signer_Value
     (Contract : CCL.Objects.Binding;
      Info     : Trusted_Signer_Record;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean);

   procedure Signers_Value
     (Contract : CCL.Objects.Binding;
      Entries  : Trusted_Signer_Array;
      Result   : out CCL.Objects.Image;
      Built    : out Boolean)
     with Pre => Entries'Length <= MAX_SIGNERS;

end CCL.Interfaces.Trust;
