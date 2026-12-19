------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Hosted unit tests for CTX-003.1 Fs_Home_Alias & Volume_Lists.Home_Name.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Text_IO; use Ada.Text_IO;
with Fs_Home_Alias;
with Volume_Lists;

procedure Fs_Home_Alias_Tests is
   function Dummy_Valid (X : Natural) return Boolean is (X /= 0);
   package VL is new Volume_Lists
     (Endpoint_Type => Natural,
      No_Endpoint   => 0,
      Valid         => Dummy_Valid);
   use type VL.Registration_Result;

   Passed : Natural := 0;
   Failed : Natural := 0;

   procedure Check (Cond : Boolean; Label : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("  [FAIL] " & Label);
      end if;
   end Check;

   Buf : String (1 .. 256);
   Len : Natural := 0;
   OK  : Boolean := False;
begin
   --  1. Non-@home paths pass through unchanged (including lookalikes).
   Fs_Home_Alias.Expand_Home_Path ("@system/Assets/logo.qoi", "@system/zones/home", False, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@system/Assets/logo.qoi", "Pass-through @system path");

   Fs_Home_Alias.Expand_Home_Path ("@home2/foo", "@system/zones/home", False, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@home2/foo", "Pass-through @home2 lookalike");

   Fs_Home_Alias.Expand_Home_Path ("@homedir/bar", "", False, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@homedir/bar", "Pass-through @homedir lookalike");

   --  2. Active Trust Domain expansion (Home, Work, Auditor).
   Fs_Home_Alias.Expand_Home_Path ("@home", "@system/zones/home", False, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@system/zones/home", "Bare @home -> Home root");

   Fs_Home_Alias.Expand_Home_Path ("@home/", "@system/zones/home", False, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@system/zones/home/", "Trailing slash @home/ -> Home root/");

   Fs_Home_Alias.Expand_Home_Path ("@home/Notes/notes.md", "@system/zones/home", False, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@system/zones/home/Notes/notes.md", "Home Notes path");

   Fs_Home_Alias.Expand_Home_Path
     ("@home/LogWizard/audit.log", "@system/zones/auditor_steve", False, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@system/zones/auditor_steve/LogWizard/audit.log",
          "Custom Auditor zone @home expansion");

   --  3. System domain maps @home -> @system.
   Fs_Home_Alias.Expand_Home_Path ("@home/config/init.ccl", "", True, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@system/config/init.ccl", "System domain @home -> @system");

   Fs_Home_Alias.Expand_Home_Path ("@home", "", True, Buf, Len, OK);
   Check (OK and then Buf (1 .. Len) = "@system", "System domain bare @home -> @system");

   --  4. Zero-storage domain fails closed!
   Fs_Home_Alias.Expand_Home_Path ("@home/Notes/notes.md", "", False, Buf, Len, OK);
   Check (not OK and then Len = 0, "Zero-storage domain fails closed on @home/...");

   Fs_Home_Alias.Expand_Home_Path ("@home", "", False, Buf, Len, OK);
   Check (not OK and then Len = 0, "Zero-storage domain fails closed on bare @home");

   --  5. Traversal attempts fail closed!
   Fs_Home_Alias.Expand_Home_Path ("@home/../work/secret.txt", "@system/zones/home", False, Buf, Len, OK);
   Check (not OK and then Len = 0, "Traversal @home/../work fails closed");

   Fs_Home_Alias.Expand_Home_Path ("@home/Notes/../../secrets", "@system/zones/home", False, Buf, Len, OK);
   Check (not OK and then Len = 0, "Nested traversal @home/Notes/../../secrets fails closed");

   Fs_Home_Alias.Expand_Home_Path ("@home/..", "@system/zones/home", False, Buf, Len, OK);
   Check (not OK and then Len = 0, "Trailing traversal @home/.. fails closed");

   --  6. Recursive / invalid Home_Root fails closed!
   Fs_Home_Alias.Expand_Home_Path ("@home/x", "@home", False, Buf, Len, OK);
   Check (not OK and then Len = 0, "Recursive Home_Root @home fails closed");

   Fs_Home_Alias.Expand_Home_Path ("@home/x", "@system/zones/home/", False, Buf, Len, OK);
   Check (not OK and then Len = 0, "Trailing-slash Home_Root rejected by Valid_Home_Root");

   --  7. Buffer overflow fails closed without truncation!
   declare
      Tiny : String (1 .. 16);
   begin
      Fs_Home_Alias.Expand_Home_Path ("@home/Notes/notes.md", "@system/zones/home", False, Tiny, Len, OK);
      Check (not OK and then Len = 0, "Overflow beyond Out_Buf fails closed");
   end;

   --  8. Volume_Lists rejects registering a block volume named "home".
   declare
      List : VL.State;
      Vol  : VL.Volume_Reference;
      Res  : VL.Registration_Result;
   begin
      VL.Register (List, "home", (Endpoint => 1, Ready_Role => 0, Transfer_Pages => 1), Vol, Res);
      Check (Res = VL.Invalid_Name, "Volume_Lists reserves 'home' alias");
      VL.Register (List, "nvme:0", (Endpoint => 1, Ready_Role => 0, Transfer_Pages => 1), Vol, Res);
      Check (Res = VL.Registered, "Volume_Lists still registers 'nvme:0'");
   end;

   Put_Line ("fs_home_alias_tests:" & Natural'Image (Passed) & " passed," &
             Natural'Image (Failed) & " failed");
   if Failed > 0 then
      raise Program_Error;
   end if;
end Fs_Home_Alias_Tests;
