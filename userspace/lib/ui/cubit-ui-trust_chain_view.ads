------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable 3D beveled Visual Provenance & Trust Chain widget + OS-to-User
--  TOTP verification banner (TRUST-001.2 / TRUST-001.3).
--
--  @description
--  Renders plain-English provenance cards ("What -> Signed by -> Protected by")
--  with 4 unmistakable status pills (TRUSTED, NEEDS APPROVAL, DEV BUILD,
--  BLOCKED), directional connector arrows, and toggleable technical details
--  using CuBit.UI's themed 3D beveled controls.
------------------------------------------------------------------------------
pragma Ada_2022;

package CuBit.UI.Trust_Chain_View is

   Max_Links : constant := 6;
   Max_Text  : constant := 128;

   subtype Link_Count is Natural range 0 .. Max_Links;

   type Card_Status is (Trusted, Needs_Approval, Dev_Build, Blocked);

   type Card_Entry is record
      Subject         : String (1 .. Max_Text) := [others => ' '];
      Subject_Len     : Natural := 0;
      Relation        : String (1 .. 48) := [others => ' '];
      Relation_Len    : Natural := 0;
      Summary         : String (1 .. Max_Text) := [others => ' '];
      Summary_Len     : Natural := 0;
      Fingerprint     : String (1 .. Max_Text) := [others => ' '];
      Fingerprint_Len : Natural := 0;
      Technical       : String (1 .. Max_Text) := [others => ' '];
      Technical_Len   : Natural := 0;
      Status          : Card_Status := Blocked;
   end record;

   type Card_Array is array (Positive range 1 .. Max_Links) of Card_Entry;

   type Chain_Model is record
      Count : Link_Count := 0;
      Cards : Card_Array := [others => (others => <>)];
   end record;

   procedure Set_Card
     (Model       : in out Chain_Model;
      Index       : Positive;
      Subject     : String;
      Relation    : String;
      Summary     : String;
      Fingerprint : String := "";
      Technical   : String := "";
      Status      : Card_Status := Trusted);

   function Status_Label (S : Card_Status) return String is
     (case S is
        when Trusted        => "TRUSTED",
        when Needs_Approval => "NEEDS APPROVAL",
        when Dev_Build      => "DEV BUILD",
        when Blocked        => "BLOCKED");

   --  Exact pixel height needed to render Model with or without technical lines.
   function Measure_Height
     (Model        : Chain_Model;
      Show_Details : Boolean := False) return Natural;

   --  Render the 3D beveled provenance chain cards starting at (X, Origin_Y)
   --  with width Width (Origin_Y may be negative when scrolled upward; cards
   --  outside the canvas clip are skipped safely).
   procedure Draw_Chain
     (C            : CuBit.UI.Canvas;
      X            : Natural;
      Origin_Y     : Integer;
      Width        : Natural;
      Colors       : CuBit.UI.Theme;
      Model        : Chain_Model;
      Show_Details : Boolean := False);

   --  OS-to-User Reverse-TOTP anti-spoofing verification banner for compositor
   --  secure prompts (desktop.svc System_Domain only, TRUST-001.2).
   OS_Verify_Strip_Height : constant Natural := 68;

   procedure Draw_OS_Verify_Strip
     (C             : CuBit.UI.Canvas;
      Bounds        : CuBit.UI.Rect;
      Colors        : CuBit.UI.Theme;
      Code_Text     : String;
      Paired        : Boolean;
      Remaining_Sec : Natural;
      Period_Sec    : Positive := 30);

end CuBit.UI.Trust_Chain_View;
