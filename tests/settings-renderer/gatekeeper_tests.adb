------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Host regression tests and real CuBit.UI screenshot renderer for
--  Desktop_Gatekeeper (TRUST-001.2 / TRUST-001.4).
------------------------------------------------------------------------------
pragma Ada_2022;

with Ada.Sequential_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with System;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Trust_Chain_View;
with CuBit_Gatekeeper_Policy;
with Desktop_Gatekeeper;

procedure Gatekeeper_Tests is
   package UI  renames CuBit.UI;
   package TCV renames CuBit.UI.Trust_Chain_View;
   package GK  renames CuBit_Gatekeeper_Policy;
   package DG  renames Desktop_Gatekeeper;
   use type DG.Action, DG.Button_Kind, GK.Approved_Ceiling;

   W : constant Natural := 820;
   H : constant Natural := 620;
   Screen : constant UI.Rect := (0, 0, W, H);
   Pixels : array (0 .. W * H - 1) of Unsigned_32 := [others => 16#FF1A_202C#];

   Canvas : constant UI.Canvas :=
     (addr   => Pixels (0)'Address,
      width  => W,
      height => H,
      pitch  => W * 4,
      clip   => Screen,
      others => <>);

   procedure Write_PPM (Path : String) is
      package Byte_IO is new Ada.Sequential_IO (Unsigned_8);
      F : Byte_IO.File_Type;
      Header : constant String := "P6" & ASCII.LF & "820 620" & ASCII.LF & "255" & ASCII.LF;
   begin
      Byte_IO.Create (F, Byte_IO.Out_File, Path);
      for Ch of Header loop
         Byte_IO.Write (F, Character'Pos (Ch));
      end loop;
      for Px of Pixels loop
         Byte_IO.Write (F, Unsigned_8 (Shift_Right (Px, 16) and 16#FF#));
         Byte_IO.Write (F, Unsigned_8 (Shift_Right (Px, 8) and 16#FF#));
         Byte_IO.Write (F, Unsigned_8 (Px and 16#FF#));
      end loop;
      Byte_IO.Close (F);
   end Write_PPM;

   procedure Draw_Backdrop is
   begin
      UI.Fill_Vertical_Gradient (Canvas, Screen, 16#FF1C_2331#, 16#FF12_1722#);
   end Draw_Backdrop;

   S        : DG.State;
   Changed  : Boolean;
   Resolved : DG.Action;
   Checks   : Natural := 0;
begin
   --  1. Unknown Publisher (valid signature): all 3 graduated options + .well-known URL
   DG.Open_App_Gatekeeper
     (S              => S,
      Failure        => GK.Fail_Unknown_Signer,
      App_Title      => "Acme Notes 1.4.2",
      App_ID         => "com.acme-notes.app",
      Publisher_Name => "Acme Notes Release Signer",
      Fingerprint    => "FPR 4F91-8A2C-77D0-19E4",
      Technical      => "SIGN-001 ECDSA-P384  valid payload digest  untrusted CA");
   pragma Assert (DG.Is_Open (S));
   pragma Assert (not S.Options.Hard_Block);
   pragma Assert (S.Options.Allow_Run_Sandboxed);
   pragma Assert (S.Options.Allow_Trust_This_App);
   pragma Assert (S.Options.Allow_Lookup_Publisher);
   pragma Assert (S.Options.Max_Grant_Ceiling = GK.Ceiling_Application_Only);
   pragma Assert (S.Lookup_URL (1 .. S.Lookup_URL_Len) = "https://acme-notes.com/.well-known/cubit-ca.ccl");
   pragma Assert (S.Button_Count = 5);
   Checks := Checks + 8;

   --  Render real screenshots of Unknown Publisher Gatekeeper modal (Dark Mirage + Light Alloy)
   Draw_Backdrop;
   DG.Draw (S, Canvas, Screen, UI.Mirage, "482 917", True, 21);
   Write_PPM ("/tmp/gatekeeper_unknown.ppm");

   UI.Fill_Vertical_Gradient (Canvas, Screen, 16#FF6B_7782#, 16#FF4E_5861#);
   DG.Draw (S, Canvas, Screen, UI.CuBit_Alloy, "482 917", True, 21);
   Write_PPM ("/tmp/gatekeeper_unknown_light.ppm");

   --  Dynamic resize on [D] Technical details toggle
   declare
      Before_H : constant Natural := DG.Modal_Rect (S, Screen).h;
   begin
      DG.Handle_Key (S, CuBit.Keys.D, Changed, Resolved);
      pragma Assert (Changed and then Resolved = DG.Act_None and then S.Show_Details);
      pragma Assert (DG.Modal_Rect (S, Screen).h > Before_H, "Modal dynamically grows for details");
      Draw_Backdrop;
      DG.Draw (S, Canvas, Screen, UI.Mirage, "482 917", True, 19);
      Write_PPM ("/tmp/gatekeeper_unknown_details.ppm");
      Checks := Checks + 2;
   end;

   --  Keyboard navigation & shortcut [3] Look Up Publisher
   DG.Handle_Key (S, CuBit.Keys.Tab, Changed, Resolved);
   pragma Assert (Changed and then Resolved = DG.Act_None and then S.Focused = 3);
   DG.Handle_Key (S, CuBit.Keys.Digit_3, Changed, Resolved);
   pragma Assert (Resolved = DG.Act_Lookup_Publisher and then not DG.Is_Open (S));
   Checks := Checks + 2;

   --  2. Tampered binary: HARD BLOCK with ZERO override buttons
   DG.Open_App_Gatekeeper
     (S              => S,
      Failure        => GK.Fail_Tampered,
      App_Title      => "Acme Notes 1.4.2",
      App_ID         => "com.acme-notes.app",
      Publisher_Name => "Acme Notes Release Signer",
      Technical      => "SIGN-001 DIGEST_MISMATCH (payload modified after signing)");
   pragma Assert (S.Options.Hard_Block);
   pragma Assert (not S.Options.Allow_Run_Sandboxed);
   pragma Assert (not S.Options.Allow_Trust_This_App);
   pragma Assert (not S.Options.Allow_Lookup_Publisher);
   pragma Assert (S.Button_Count = 2);
   DG.Handle_Key (S, CuBit.Keys.Digit_1, Changed, Resolved);
   pragma Assert (Resolved = DG.Act_None and then DG.Is_Open (S));
   DG.Handle_Key (S, CuBit.Keys.Digit_2, Changed, Resolved);
   pragma Assert (Resolved = DG.Act_None and then DG.Is_Open (S));
   Draw_Backdrop;
   DG.Draw (S, Canvas, Screen, UI.Mirage, "482 917", True, 15);
   Write_PPM ("/tmp/gatekeeper_blocked.ppm");
   DG.Handle_Key (S, CuBit.Keys.Escape, Changed, Resolved);
   pragma Assert (Resolved = DG.Act_Cancel and then not DG.Is_Open (S));
   Checks := Checks + 8;

   --  3. Reserved OS namespace spoof: third-party trust & lookup strictly forbidden
   DG.Open_App_Gatekeeper
     (S              => S,
      Failure        => GK.Fail_Unknown_Signer,
      App_Title      => "Fake System Update",
      App_ID         => "com.cubit-os.updater",
      Publisher_Name => "Untrusted Signer");
   pragma Assert (not S.Options.Allow_Trust_This_App);
   pragma Assert (not S.Options.Allow_Lookup_Publisher);
   DG.Close (S);
   Checks := Checks + 2;

   --  4. Unsigned dev build: Run Sandboxed only, never permanent trust
   DG.Open_App_Gatekeeper
     (S                      => S,
      Failure                => GK.Fail_Unsigned,
      App_Title              => "my-app.elf",
      App_ID                 => "com.local.my-app",
      Policy_Allows_Unsigned => True);
   pragma Assert (not S.Options.Hard_Block);
   pragma Assert (S.Options.Allow_Run_Sandboxed);
   pragma Assert (not S.Options.Allow_Trust_This_App);
   pragma Assert (not S.Options.Allow_Lookup_Publisher);
   DG.Handle_Key (S, CuBit.Keys.Digit_1, Changed, Resolved);
   pragma Assert (Resolved = DG.Act_Run_Sandboxed);
   Checks := Checks + 5;

   --  5. System Snapshot Switch Confirmation with live OS-to-User Reverse-TOTP strip
   declare
      Chain : TCV.Chain_Model;
   begin
      TCV.Set_Card
        (Chain, 1, "CuBit Operating System (Snapshot #14)", "",
         "Verified update ready to activate without rebooting",
         Technical => "v0.1.0-alpha  ECDSA-P384  SVN 2  hot-swap ready",
         Status => TCV.Trusted);
      TCV.Set_Card
        (Chain, 2, "CuBit OS Release Signing Key", "Signed by",
         "Official release signing key",
         Fingerprint => "FPR 6E21-A531-0348-C19E",
         Technical => "UEFI db + embedded CA  ECDSA-P384",
         Status => TCV.Trusted);
      DG.Open_System_Switch
        (S        => S,
         Title    => "Confirm System Snapshot Switch",
         Subtitle => "Verify this 6-digit OS code matches your authenticator before switching.",
         Chain    => Chain);
      pragma Assert (DG.Is_Open (S));
      pragma Assert (S.Button_Count = 3);
      pragma Assert (S.Focused = 2);  --  Safe default focus on Cancel
      Draw_Backdrop;
      DG.Draw (S, Canvas, Screen, UI.Mirage, "482 917", True, 24);
      Write_PPM ("/tmp/gatekeeper_switch.ppm");

      --  Pointer click on Confirm Switch button (button 3)
      declare
         BR : constant UI.Rect := DG.Button_Rect (S, Screen, 3);
      begin
         pragma Assert (BR.w > 0 and then BR.h > 0);
         DG.Handle_Pointer (S, Screen, BR.x + BR.w / 2, BR.y + BR.h / 2, True, False, Changed, Resolved);
         pragma Assert (Changed and then Resolved = DG.Act_None);
         DG.Handle_Pointer (S, Screen, BR.x + BR.w / 2, BR.y + BR.h / 2, False, True, Changed, Resolved);
         pragma Assert (Resolved = DG.Act_Confirm_Switch and then not DG.Is_Open (S));
         Checks := Checks + 6;
      end;
   end;

   Ada.Text_IO.Put_Line ("PASS Desktop_Gatekeeper (TRUST-001.2 / TRUST-001.4):" & Checks'Image & " checks");
end Gatekeeper_Tests;
