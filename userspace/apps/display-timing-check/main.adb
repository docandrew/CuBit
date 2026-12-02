------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Display timing publication checks (headless test display-timing): the
--  page Desktop offers procmgr is mapped into this program because its
--  manifest asks for it, read only, and carries Desktop's latches as the
--  display presents frames. Each check is one PASS or FAIL line.
------------------------------------------------------------------------------
with Interfaces; use Interfaces;
with System;
with CuBit.Console_Route;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Service_Publications;
with Display_Timing_Publication;
with Notification_ABI;

procedure Main is
   package DTP renames Display_Timing_Publication;
   use type System.Address;
   --  How long to wait for Desktop's first latch, and how often to look.
   LATCH_WAIT_MS : constant := 20_000;
   POLL_MS : constant := 50;

   LF : constant Character := Character'Val (10);
   MICROSECONDS_PER_MILLISECOND : constant := 1_000;
   procedure Print (Text : String) renames CuBit.Messages.debugPrint;

   procedure Check (Ok : Boolean; What : String) is
   begin
      Print ("display-timing-check: " & What & (if Ok then " PASS" else " FAIL") & LF);
   end Check;

   procedure Sleep (Milliseconds : Unsigned_64) is
      package K renames CuBit.Kernel_ABI;
      Ignore : constant Unsigned_64 := CuBit.Kernel_Calls.Call
        (K.Wait_One, Notification_ABI.Timer, 0, 0,
         CuBit.Monotonic.Microseconds + Milliseconds * MICROSECONDS_PER_MILLISECOND);
      pragma Unreferenced (Ignore);
   begin
      null;
   end Sleep;

   Where : constant System.Address := CuBit.Service_Publications.Address (CuBit.Service_Publications.Display_Timing);
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Check (Where /= System.Null_Address, "the display timing page is mapped");
   if Where = System.Null_Address then
      return;
   end if;
   declare
      Published : constant DTP.Page with Import, Address => Where;
      Sample : DTP.Sample;
      Found : Boolean := False;
      Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + LATCH_WAIT_MS;
      First_Latch : Unsigned_64 := 0;
   begin
      DTP.Read (Published, 0, Sample, Found);
      Check (Found, "it is Desktop's page (its magic) and readable");
      --  Desktop publishes a latch per presented frame: a hardware latch
      --  with its period, or a virtual GPU's fence without one.
      loop
         DTP.Read (Published, 0, Sample, Found);
         exit when (Found and then Sample.Latch_Us /= 0) or else CuBit.Monotonic.Milliseconds > Deadline;
         Sleep (POLL_MS);
      end loop;
      Print ("display-timing-check: latch_us=" & Unsigned_64'Image (Sample.Latch_Us) & " period_us=" &
             Unsigned_64'Image (Sample.Period_Us) & " lead_us=" & Unsigned_64'Image (Sample.Lead_Us) & LF);
      First_Latch := Sample.Latch_Us;
      Check (First_Latch /= 0, "Desktop published a latch");
      Sleep (POLL_MS * 4);
      DTP.Read (Published, 0, Sample, Found);
      Check (Found and then Sample.Latch_Us >= First_Latch, "the latches it publishes move forward");
      declare
         Now : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      begin
         Check (DTP.Fire_At (Sample, Now, 0) >= Now, "a renderer can pace by it");
      end;
      --  Read only: a write to it faults and ends this program (the test
      --  looks for the fault after this line).
      Print ("display-timing-check: write to the display timing page armed" & LF);
      declare
         Writable : DTP.Word with Import, Volatile, Address => Where;
      begin
         Writable := 0;
      end;
      Check (False, "the display timing page refused a write");
   end;
end Main;
