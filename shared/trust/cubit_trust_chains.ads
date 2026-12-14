------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure SPARK reusable Provenance & Trust Chain model + text diagram formatter
--  (TRUST-001). Shared identically across cubit-boot (UEFI GOP & serial),
--  userspace CuBit.UI 3D beveled modals, shell, and ccl-console.
--
--  @description
--  Models an explicit human-readable chain of custody from an artifact down to
--  its trust root ("Artifact -> SIGNED BY -> Key -> TRUSTED BY -> Authority"),
--  capturing WHO signed it, WHEN, with WHAT algorithm, and WHERE the trust
--  anchor came from (UEFI NVRAM db, Authenticode-locked boot anchor, OS trust
--  bundle, local secrets.svc CA, or hardware PIV token).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit_Trust_Chains with SPARK_Mode => On, Pure is

   Max_Links : constant := 6;
   Max_Text  : constant := 96;

   subtype Link_Index is Positive range 1 .. Max_Links;
   subtype Link_Count is Natural range 0 .. Max_Links;
   subtype Text_Length is Natural range 0 .. Max_Text;

   type Bounded_Text is record
      Length : Text_Length := 0;
      Data   : String (1 .. Max_Text) := [others => ' '];
   end record;

   Empty_Text : constant Bounded_Text := (others => <>);

   function Make_Text (S : String) return Bounded_Text
   with Post => Make_Text'Result.Length <= Max_Text;

   function Text_Slice (T : Bounded_Text) return String is
     (T.Data (1 .. T.Length));

   type Link_Role is
     (Role_Artifact,
      Role_Service,
      Role_Loader,
      Role_Signing_Key,
      Role_Authority,
      Role_Trust_Root);

   type Link_Relation is
     (Rel_None,
      Rel_Signed_By,
      Rel_Embedded_In,
      Rel_Issued_By,
      Rel_Trusted_By,
      Rel_Enroll_Into);

   type Link_Verdict is
     (Verdict_Trusted,
      Verdict_Needs_Approval,
      Verdict_Dev_Build,
      Verdict_Blocked);

   type Trust_Link is record
      Role            : Link_Role     := Role_Artifact;
      Relation        : Link_Relation := Rel_None;
      Relation_Detail : Bounded_Text  := Empty_Text;
      Subject         : Bounded_Text  := Empty_Text;
      Detail_Line     : Bounded_Text  := Empty_Text;
      Origin_Line     : Bounded_Text  := Empty_Text;
      Technical_Line  : Bounded_Text  := Empty_Text;
      Verdict         : Link_Verdict  := Verdict_Blocked;
   end record;

   Empty_Link : constant Trust_Link := (others => <>);

   type Link_Array is array (Link_Index) of Trust_Link;

   type Trust_Chain is record
      Title : Bounded_Text := Empty_Text;
      Count : Link_Count   := 0;
      Links : Link_Array   := [others => Empty_Link];
   end record;

   Empty_Chain : constant Trust_Chain := (others => <>);

   procedure Append_Link
     (Chain : in out Trust_Chain;
      Link  : Trust_Link;
      OK    : out Boolean)
   with Post => (if OK then Chain.Count = Chain'Old.Count + 1
                 else Chain.Count = Chain'Old.Count);

   function Role_Tag (R : Link_Role) return String is
     (case R is
        when Role_Artifact    => "ARTIFACT",
        when Role_Service     => "SERVICE",
        when Role_Loader      => "LOADER",
        when Role_Signing_Key => "KEY ANCHOR",
        when Role_Authority   => "AUTHORITY",
        when Role_Trust_Root  => "TRUST ROOT");

   function Relation_Tag (R : Link_Relation) return String is
     (case R is
        when Rel_None        => "",
        when Rel_Signed_By   => "Signed by",
        when Rel_Embedded_In => "Built into",
        when Rel_Issued_By   => "Issued by",
        when Rel_Trusted_By  => "Protected by",
        when Rel_Enroll_Into => "Will be trusted by");

   function Verdict_Tag (V : Link_Verdict) return String is
     (case V is
        when Verdict_Trusted        => "TRUSTED",
        when Verdict_Needs_Approval => "NEEDS APPROVAL",
        when Verdict_Dev_Build      => "DEV BUILD",
        when Verdict_Blocked        => "BLOCKED");

   --  Format a hex fingerprint into readable 4-char groups (e.g.
   --  "a8bb-3755-227c-5e21-4550-c8a2...").
   function Format_Grouped_Hex
     (Hex        : String;
      Max_Groups : Positive := 8) return Bounded_Text;

   --  Format a 64-bit Key_ID into grouped hex ("0xabd1-1698-c9d3-91e4").
   function Format_Key_ID (Key_ID : Unsigned_64) return Bounded_Text;

   --  Render a Trust_Chain into a deterministic plain-ASCII box-drawing
   --  provenance diagram (suitable for serial console, shell, and logs).
   procedure Format_Text
     (Chain        : Trust_Chain;
      Out_Buf      : out String;
      Out_Len      : out Natural;
      Show_Details : Boolean := False)
   with Pre  => Out_Buf'First = 1 and then Out_Buf'Length >= 256,
        Post => Out_Len <= Out_Buf'Length;

end CuBit_Trust_Chains;
