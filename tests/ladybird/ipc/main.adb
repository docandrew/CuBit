--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Ladybird's LibIPC on CuBit (WEB-006 phase b): runs
--  ladybird-testconnection.app, Ladybird's Tests/LibIPC/TestConnection
--  built unmodified for CuBit (its transport is the port's TransportCuBit
--  over <cubit/channels.h>), and shows each line it writes to its
--  unix.stdout and unix.stderr outlets, through rings lent for the run. It
--  passes when the test program exits with 0 (LibTest: every case passed).
--  Results go to the kernel console.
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

procedure Main is
   Launcher : constant CuBit.Launching.Launcher := CuBit.Launching.Using (Startup.Process_Manager);
   package LA renames CuBit.Launch_Arguments;
   package LG renames CuBit.Launch_Grants;
   package PP renames CuBit.Program_Descriptions;
   use type CuBit.Launching.Launch_Result;
   use type CuBit.Child_Exits.Termination_Kind;

   Test_Program : constant String := "ladybird-testconnection.app";
   Peer_Program : constant String := "ladybird-ipc-peer.app";
   --  ICU's data file, which every Ladybird program loads at start, in the
   --  one place delegated to them read-only.
   Place : constant String := "@nvme:0/ladybird";
   Parameters : constant String :=
     "(Ladybird_Parameters icu_data => """ & Place & "/icudt78l.dat"" certificate => """"" &
     " install_root => """" profile => """" time_zone => """")";
   Pass_Line : constant String := " tests passed.";   --  LibTest: "All N tests passed."

   Failed : Boolean := False;

   procedure Say (Text : String; Pass : Boolean) is
   begin
      debugPrint ("ladybird-ipc-check: " & Text & (if Pass then " PASS" else " FAIL") & ASCII.LF);
      Failed := Failed or else not Pass;
   end Say;

   --  One lent ring per outlet the program declares (unix.stdout,
   --  unix.stderr), in this program's memory; the pages are its own.
   Outlet_Names : constant array (1 .. 2) of String (1 .. 11) := ["unix.stdout", "unix.stderr"];
   Ring_Pages : constant := 4;
   Rings : CuBit.Outlet_Rings.Table;
   Ring_Bases : array (1 .. 2) of Unsigned_64 := [others => 0];
   Ring_References : array (1 .. 2) of CuBit.Handles.Memory_Objects.Memory :=
     [others => CuBit.Handles.Memory_Objects.No_Memory];
   Ring_Of_Entry : array (1 .. 2) of Positive := [others => 1];
   Saw_Pass : Boolean := False;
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

   --  Show what the rings hold now; the run goes on (a full ring would
   --  hold up the program writing to it).
   --  A record may hold several lines (one write of js's output): each is
   --  shown on its own.
   Buffer : String (1 .. Ring_Pages * 4096);

   --  At most this many of a run's lines go to the console: a case that
   --  logs thousands (async_posts_racing_close_are_safe) would otherwise
   --  flood the log, which sheds the newest lines, the verdicts among them.
   Shown_Lines : constant := 24;

   procedure Show_Line (Outlet : String; Text : String) is
   begin
      Lines := Lines + 1;
      if Lines <= Shown_Lines then
         debugPrint ("ladybird-ipc-check: TestConnection " & Outlet & ": " & Text & ASCII.LF);
      end if;
      for First in Text'First .. Text'Last - Pass_Line'Length + 1 loop
         if Text (First .. First + Pass_Line'Length - 1) = Pass_Line then
            Saw_Pass := True;
         end if;
      end loop;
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
   Poll_Milliseconds : constant := 1;

   --  Program with the argument Name (none when empty): its exit code, or
   --  Not_Exited.
   function Run (Program, Name : String) return Integer is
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
   begin
      LA.Start (Block);
      LA.Add_Argument (Block, Program, Added);
      Accepted := Added;
      if Name'Length > 0 then
         LA.Add_Argument (Block, Name, Added);
         Accepted := Accepted and Added;
      end if;
      LA.Finish (Block, Length, Added);
      Accepted := Accepted and Added;
      LG.Start (Places);
      LG.Add (Places, LG.Read_Right, Place, Added);
      Accepted := Accepted and Added;
      LG.Finish (Places, Region, Region_Length);
      if not Accepted then
         return Not_Exited;
      end if;
      Lend_Rings (Program);
      CuBit.Launching.Launch
        (Launcher, Program, Block.Data (1 .. Length), Region (1 .. Region_Length), Child, Result, Failure,
         Rings, Parameters);
      if Result /= CuBit.Launching.Launched then
         Rings.Count := 0;
         return Not_Exited;
      end if;
      loop
         CuBit.Launching.Poll_Exit (Child, Has_Ended, Ended);
         exit when Has_Ended;
         Drain;
         Sleep_Milliseconds (Poll_Milliseconds);
      end loop;
      Return_Rings;
      return (if Ended.Kind = CuBit.Child_Exits.Exited then Integer (Ended.Code) else Not_Exited);
   end Run;

   --  TestConnection's cases, each run on its own (LibTest's pattern).
   type Case_Name is access constant String;
   C01 : aliased constant String := "taking_unprocessed_messages_includes_the_current_dispatch_batch";
   C02 : aliased constant String :=
     "taking_unprocessed_messages_preserves_nested_batch_order_and_unrelated_messages";
   C03 : aliased constant String := "shutdown_stops_current_dispatch_batch";
   C04 : aliased constant String := "shutdown_discards_pending_messages_from_all_batches";
   C05 : aliased constant String := "sync_wait_failure_does_not_dispatch_queued_messages";
   C06 : aliased constant String := "cancelled_thread_does_not_take_a_late_response";
   C07 : aliased constant String := "async_posts_from_many_threads_all_arrive";
   C08 : aliased constant String := "async_posts_racing_close_are_safe";
   C09 : aliased constant String := "messages_sent_before_the_peer_closed_are_dispatched_before_shutdown";
   C10 : aliased constant String := "messages_sent_before_a_peer_that_owns_this_process_closed_are_dropped";
   C11 : aliased constant String := "sync_request_to_a_closed_peer_that_owns_this_process_shuts_down";
   C12 : aliased constant String := "sync_wait_on_a_closed_peer_that_owns_this_process_shuts_down";
   --  Core::AnonymousBuffer (the port's shared memory descriptors).
   C13 : aliased constant String := "anonymous_buffer_size_uses_64_bits";
   C14 : aliased constant String := "payloads_of_any_size_arrive_intact_with_their_attachments";
   Cases : constant array (1 .. 14) of Case_Name :=
     [C01'Access, C02'Access, C03'Access, C04'Access, C05'Access, C06'Access,
      C07'Access, C08'Access, C09'Access, C10'Access, C11'Access, C12'Access,
      C13'Access, C14'Access];
   Code : Integer;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   --  LibIPC between two CuBit processes (its verdicts are its own lines).
   Code := Run (Peer_Program, "");
   Say ("ladybird-ipc-peer launches itself, talks to its child, and exits with 0", Code = 0);
   for Name of Cases loop
      Saw_Pass := False;
      Lines := 0;
      Code := Run (Test_Program, Name.all);
      Say ("TestConnection " & Name.all & " exits with 0", Code = 0);
      Say ("TestConnection " & Name.all & ": LibTest reports it passed", Saw_Pass and then Lines > 0);
   end loop;
   debugPrint ((if Failed then "LADYBIRD-IPC-CHECK: FAIL" else "LADYBIRD-IPC-CHECK: PASS") & ASCII.LF);
end Main;
