--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Ladybird headless on CuBit (WEB-006 phases d, e): first runs
--  ladybird-sandbox-check.app (cubit-ladybird: compat/tests/sandbox-check.cpp:
--  the helpers' CuBit sandbox refuses a WebContent holding more than its own
--  and lets one through that does not), then, unless Page_Bundle.Sandbox_Only
--  (the test ladybird-sandbox), ladybird-cubit-browser-smoke.app, the browser window's core without the
--  window (cubit-ladybird: frontend/tests/hub_smoke.cpp), which starts the
--  Hub; the Hub starts WebContent, RequestServer, ImageDecoder and the
--  Compositor. It loads each page of Page_Bundle.URLs, waits for it to
--  settle, and saves the frame the window would show as PNG files in
--  @system/ladybird-page. This launcher shows what it writes to its
--  unix.stdout and unix.stderr outlets on the kernel console and reports
--  its verdict; the host compares the PNG files with the Linux-hosted
--  twin's (tests/ladybird/page/compare.py, tests/headless/run.sh).
pragma Ada_2022;
with CuBit.Console_Route;
with Notification_ABI;
with Interfaces; use Interfaces;
with CuBit.Child_Exits;
with CuBit.Launch_Arguments;
with CuBit.Launch_Grants;
with CuBit.Kernel_ABI;
with CuBit.Kernel_Calls;
with CuBit.Launching;
with Startup;
with CuBit.Handles.Memory_Objects;
with Memory_Object_ABI;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Outlet_Rings;
with CuBit.Program_Descriptions;
with CuBit.Stream_Regions;
with CuBit.Streams;
with CuBit.Monotonic;
with Page_Bundle;

procedure Main is
   Launcher : constant CuBit.Launching.Launcher := CuBit.Launching.Using (Startup.Process_Manager);
   package LA renames CuBit.Launch_Arguments;
   package LG renames CuBit.Launch_Grants;
   package PP renames CuBit.Program_Descriptions;
   use type CuBit.Launching.Launch_Result;
   use type CuBit.Child_Exits.Termination_Kind;

   Smoke_Program : constant String := "ladybird-cubit-browser-smoke.app";
   Sandbox_Program : constant String := "ladybird-sandbox-check.app";
   Hub_Program   : constant String := "ladybird-hub.app";
   --  The bundle (read-only), the browser's profile (read-write, empty at
   --  first) and where the PNG files go (read-write).
   Install_Root : constant String := "@system/ladybird";
   Profile      : constant String := "@system/ladybird-profile";
   Output       : constant String := "@system/ladybird-page";
   Parameters : constant String :=
     "(Ladybird_Parameters icu_data => """ & Install_Root & "/data/" & Page_Bundle.ICU_Data & """" &
     " certificate => """ & Install_Root & "/certs/" & Page_Bundle.Certificate & """" &
     " install_root => """ & Install_Root & """ profile => """ & Profile & """ time_zone => """")";
   --  The smoke's options (hub_smoke.cpp): the Hub by its manifest name (no
   --  --theme: pages get Ladybird's default system theme, as on the twin),
   --  the window's size, the wheel notches each page scrolls by
   --  (hub_smoke checks that scrolling moves the page), and how long a page
   --  may take.
   Size    : constant String := "1024x768";
   Notches : constant String := "3";
   Page_Timeout_Seconds : constant String := "240";
   --  The smoke's verdict line (hub_smoke.cpp: "PASS: 0 failure(s)").
   Pass_Line : constant String := "PASS: 0 failure(s)";
   --  The whole run's limit, past which the smoke counts as hung.
   Run_Limit_Milliseconds : constant := 600_000;

   Failed : Boolean := False;

   procedure Say (Text : String; Pass : Boolean) is
   begin
      debugPrint ("ladybird-page-check: " & Text & (if Pass then " PASS" else " FAIL") & ASCII.LF);
      Failed := Failed or else not Pass;
   end Say;

   --  One lent ring per outlet the smoke declares (unix.stdout,
   --  unix.stderr), in this program's memory.
   Outlet_Name_Length : constant := 11;
   Outlet_Names : constant array (1 .. 2) of String (1 .. Outlet_Name_Length) := ["unix.stdout", "unix.stderr"];
   Ring_Pages : constant := 4;
   Page_Bytes : constant := 4096;
   Rings : CuBit.Outlet_Rings.Table;
   Ring_Bases : array (1 .. 2) of Unsigned_64 := [others => 0];
   Ring_References : array (1 .. 2) of CuBit.Handles.Memory_Objects.Memory :=
     [others => CuBit.Handles.Memory_Objects.No_Memory];
   Ring_Of_Entry : array (1 .. 2) of Positive := [others => 1];
   Saw_Pass : Boolean := False;
   Pages_Shown : Natural := 0;
   Lines : Natural := 0;

   procedure Lend_Rings (Program : String) is
      Descriptor : PP.Bytes (1 .. PP.Maximum_Descriptor_Bytes);
      Length : PP.Descriptor_Length;
      Result : CuBit.Launching.Launch_Result;
      Failure : LA.Launch_Failure;
      S : PP.Signature;
      Index : PP.Connector_Index;
      Ok, Found : Boolean;
      Grant : Unsigned_64;
   begin
      Rings.Count := 0;
      CuBit.Launching.Describe (Launcher, Program, Descriptor, Length, Result, Failure);
      if Result /= CuBit.Launching.Launched or else Length = 0 then
         return;
      end if;
      PP.Decode (Descriptor (1 .. Length), S, Ok);
      if not Ok then
         return;
      end if;
      for K in Outlet_Names'Range loop
         PP.Find_Connector (S, Outlet_Names (K), Index, Found);
         if Found then
            CuBit.Launching.Lend_Ring
              (Launcher, Ring_Pages, CuBit.Streams.TYPE_TEXT_LINE, Ring_Bases (K), Grant,
               Ring_References (K), Ok);
            if Ok then
               Rings.Count := Rings.Count + 1;
               Rings.Entries (Rings.Count) := (Outlet => Index, Grant => Grant);
               Ring_Of_Entry (Rings.Count) := K;
            end if;
         end if;
      end loop;
   end Lend_Rings;

   Buffer : String (1 .. Ring_Pages * Page_Bytes);

   --  At most this many of the smoke's lines go to the console (the log
   --  sheds the newest lines when flooded, the verdict among them); its
   --  PAGE, LATENCY, FRAMES and verdict lines always do.
   Shown_Lines : constant := 400;

   function Starts_With (Text, Prefix : String) return Boolean is
     (Text'Length >= Prefix'Length
      and then Text (Text'First .. Text'First + Prefix'Length - 1) = Prefix);

   --  Whose lines Drain shows: the smoke's, or the sandbox check's.
   Running_Smoke : Boolean := False;
   function Running_Label return String is (if Running_Smoke then "smoke" else "sandbox-check");

   procedure Show_Line (Outlet : String; Text : String) is
      Result_Line : constant Boolean :=
        Starts_With (Text, "PAGE ") or else Starts_With (Text, "LATENCY ")
        or else Starts_With (Text, "FRAMES ") or else Starts_With (Text, "PASS")
        or else Starts_With (Text, "FAIL");
   begin
      Lines := Lines + 1;
      if Lines <= Shown_Lines or else Result_Line then
         debugPrint ("ladybird-page-check: " & Running_Label & " " & Outlet & ": " & Text & ASCII.LF);
      end if;
      if Running_Smoke and then Starts_With (Text, Pass_Line) then
         Saw_Pass := True;
      end if;
      if Running_Smoke and then Starts_With (Text, "PAGE ") then
         Pages_Shown := Pages_Shown + 1;
      end if;
   end Show_Line;

   procedure Drain is
      Read : Natural;
      First : Positive;
   begin
      for E in 1 .. Rings.Count loop
         declare
            K : constant Positive := Ring_Of_Entry (E);
         begin
            loop
               Read := CuBit.Stream_Regions.Read_Owned
                 (Ring_Bases (K), Ring_Pages, Buffer'Address, Buffer'Length);
               exit when Read = 0;
               First := 1;
               for Last in 1 .. Read loop
                  if Buffer (Last) = ASCII.LF or else Last = Read then
                     declare
                        Ends : constant Natural := (if Buffer (Last) = ASCII.LF then Last - 1 else Last);
                     begin
                        if Ends >= First then
                           Show_Line (Outlet_Names (K), Buffer (First .. Ends));
                        end if;
                     end;
                     First := Last + 1;
                  end if;
               end loop;
            end loop;
         end;
      end loop;
   end Drain;

   procedure Return_Rings is
      Revoked : Memory_Object_ABI.Outcome;
      Closed : Boolean;
      pragma Unreferenced (Revoked, Closed);
   begin
      Drain;
      for E in 1 .. Rings.Count loop
         Revoked := CuBit.Handles.Memory_Objects.Revoke (Ring_References (Ring_Of_Entry (E)));
         Closed := CuBit.Handles.Memory_Objects.Close (Ring_References (Ring_Of_Entry (E)));
         Ring_References (Ring_Of_Entry (E)) := CuBit.Handles.Memory_Objects.No_Memory;
      end loop;
      Rings.Count := 0;
   end Return_Rings;

   procedure Sleep_Milliseconds (Milliseconds : Natural) is
      Microseconds_Per_Millisecond : constant := 1_000;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Ignore := CuBit.Kernel_Calls.Call
        (CuBit.Kernel_ABI.Wait_One, Notification_ABI.Timer, 0, 0,
         CuBit.Monotonic.Microseconds
           + Unsigned_64 (Milliseconds) * Microseconds_Per_Millisecond);
   end Sleep_Milliseconds;

   Not_Exited : constant Integer := -1;
   Poll_Milliseconds : constant := 10;

   --  Program (the smoke with its options and every page; the sandbox
   --  check with none), with the bundle and the profile delegated (and, to
   --  the smoke, the PNG files' place): its exit code, or Not_Exited (not
   --  launched, ended otherwise, or still running at the run's limit).
   function Run (Program : String) return Integer is
      Smoke : constant Boolean := Program = Smoke_Program;
      Block : LA.Builder;
      Length : LA.Present_Length;
      Added, Accepted : Boolean;
      Child : CuBit.Launching.Child;
      Result : CuBit.Launching.Launch_Result;
      Failure : LA.Launch_Failure;
      Ended : CuBit.Child_Exits.Report;
      Has_Ended : Boolean;
      Places : LG.Builder;
      Region : LG.Bytes (1 .. LG.Maximum_Bytes);
      Region_Length : LG.Byte_Count;
      Waited : Natural := 0;

      procedure Argument (Text : String) is
      begin
         LA.Add_Argument (Block, Text, Added);
         Accepted := Accepted and Added;
      end Argument;

      procedure Place (Rights : Unsigned_8; Name : String) is
      begin
         LG.Add (Places, Rights, Name, Added);
         Accepted := Accepted and Added;
      end Place;
   begin
      Accepted := True;
      Running_Smoke := Smoke;
      LA.Start (Block);
      Argument (Program);
      if Smoke then
         Argument ("--hub");
         Argument (Hub_Program);
         Argument ("--out");
         Argument (Output);
         Argument ("--size");
         Argument (Size);
         Argument ("--notches");
         Argument (Notches);
         Argument ("--timeout");
         Argument (Page_Timeout_Seconds);
         for URL of Page_Bundle.URLs loop
            Argument (URL.all);
         end loop;
      end if;
      LA.Finish (Block, Length, Added);
      Accepted := Accepted and Added;
      LG.Start (Places);
      Place (LG.Read_Right, Install_Root);
      Place (LG.All_Rights, Profile);
      if Smoke then
         Place (LG.All_Rights, Output);
      end if;
      LG.Finish (Places, Region, Region_Length);
      if not Accepted then
         Say (Program & "'s arguments and places fit their blocks", False);
         return Not_Exited;
      end if;
      Lend_Rings (Program);
      CuBit.Launching.Launch
        (Launcher, Program, Block.Data (1 .. Length), Region (1 .. Region_Length), Child, Result,
         Failure, Rings, Parameters);
      Say ("procmgr launches " & Program, Result = CuBit.Launching.Launched);
      if Result /= CuBit.Launching.Launched then
         debugPrint ("ladybird-page-check: launch failure " & Failure'Image & ASCII.LF);
         Rings.Count := 0;
         return Not_Exited;
      end if;
      loop
         CuBit.Launching.Poll_Exit (Child, Has_Ended, Ended);
         exit when Has_Ended;
         Drain;
         if Waited >= Run_Limit_Milliseconds then
            Drain;
            Say (Program & " ends within its limit", False);
            return Not_Exited;
         end if;
         Sleep_Milliseconds (Poll_Milliseconds);
         Waited := Waited + Poll_Milliseconds;
      end loop;
      Return_Rings;
      debugPrint ("ladybird-page-check: " & Running_Label & " ended: " & Ended.Kind'Image & " code" &
                  Ended.Code'Image & ASCII.LF);
      return (if Ended.Kind = CuBit.Child_Exits.Exited then Integer (Ended.Code) else Not_Exited);
   end Run;

   Code : Integer;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   Code := Run (Sandbox_Program);
   Say ("the sandbox check exits with 0", Code = 0);
   if not Page_Bundle.Sandbox_Only then
      Code := Run (Smoke_Program);
      Say ("the smoke exits with 0", Code = 0);
      Say ("the smoke reports every page shown", Saw_Pass and then Pages_Shown = Page_Bundle.URLs'Length);
   end if;
   debugPrint ((if Failed then "LADYBIRD-PAGE-CHECK: FAIL" else "LADYBIRD-PAGE-CHECK: PASS") & ASCII.LF);
end Main;
