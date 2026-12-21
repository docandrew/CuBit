------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native Task Manager application (tasks.app, APP-001.11).
--
--  @description
--  Platform glue over Tasks_Model, Tasks_CCL, and Tasks_View:
--    * Reads full 128-byte process records from procmgr's process-observer
--    * Reads zero-syscall per-core CPU ticks and RAM total from CuBit.CPU_Times
--    * Reads live Trust Zone metadata and executes confirmed Freeze/Thaw via
--      Domain_Control_ABI when domain-control is granted
--    * Reads live system power draw (mW) and AC/Battery from power.svc
--    * Joins live microsecond latency metrics from metrics.svc when available
--    * Publishes own latency on com.cubit-os.stdmetric and CCL snapshots on
--      com.cubit-os.tasks.snapshot
--    * Single Activity_Wait event loop (1 Hz live, 0% idle when paused)
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.CPU_Load;
with CuBit.CPU_Times;
with CuBit.Domain_Control_IPC;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Startup;
with CuBit.Interface_Activation;
with CuBit.Kernel_ABI;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metric_Protocol;
with CuBit.Metric_Queries;
with CuBit.Metric_Query_Pages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Power_Sources;
with CuBit.Process_Calls;
with CuBit.Process_Observer;
with CuBit.Streams;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Clipboard;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Domain_Control_ABI;
with Domain_Identities;
with Startup;
with Tasks_CCL;
with Tasks_Model;
with Tasks_View;

procedure Main is
   use ASCII;
   package M    renames Tasks_Model;
   package V    renames Tasks_View;
   package PO   renames CuBit.Process_Observer;
   package PS   renames CuBit.Power_Sources;
   package CL   renames CuBit.CPU_Load;
   package DCA  renames Domain_Control_ABI;
   package DCI  renames CuBit.Domain_Control_IPC;
   package DI   renames Domain_Identities;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package IA   renames CuBit.Interface_Activation;
   package ABI  renames CuBit.Kernel_ABI;
   package MO   renames CuBit.Handles.Memory_Objects;
   package MQ   renames CuBit.Metric_Queries;
   package MQP  renames CuBit.Metric_Query_Pages;
   package MP   renames CuBit.Metric_Protocol;
   use type MO.ABI.Outcome, MP.Status, CuBit.Streams.StreamId,
            V.Host_Action, PS.Supply, DCA.Trust_Map_Flags,
            CuBit.UI.Clipboard.Outcome;

   INITIAL_WIDTH    : constant Positive := 960;
   INITIAL_HEIGHT   : constant Positive := 640;
   MIN_WIDTH        : constant Positive := 720;
   MIN_HEIGHT       : constant Positive := 480;
   POLL_INTERVAL_MS : constant Unsigned_64 := 1_000;

   Sample_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("tasks.sample_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);
   Render_Series : constant CuBit.Metrics.Series :=
     CuBit.Metrics.Series_Named ("tasks.render_us", CuBit.Metrics.Distribution, CuBit.Metrics.Microseconds);

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   type View_Access is access V.View_State;
   View     : constant View_Access := new V.View_State;

   --  Optional service endpoints (fail-closed when absent).
   Proc_Observer_EP  : H.Endpoint := H.No_Endpoint;
   Domain_Control_EP : H.Endpoint := H.No_Endpoint;
   Procmgr_EP        : H.Endpoint := H.No_Endpoint;
   Power_Sources_EP  : H.Endpoint := H.No_Endpoint;
   type Reader_Access is access MQ.Reader;
   Metric_Reader     : Reader_Access := null;
   Has_Metrics       : Boolean := False;
   Snapshot_Outlet   : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;

   --  Reusable page buffers off the stack.
   Proc_Page   : array (0 .. PO.Page_Bytes - 1) of Unsigned_8 := [others => 0]
     with Alignment => PO.Page_Bytes;
   Loan_Buf    : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Loan_Ready  : Boolean := False;
   Metric_Page : MQP.Page;

   --  Previous zero-syscall CPU snapshot for delta load %.
   Prev_CPU_Snap  : CL.Snapshot;
   Has_CPU_Snap   : Boolean := False;

   Next_IPC_Id    : Unsigned_64 := 1;
   Next_Poll_Ms   : Unsigned_64 := 0;
   Pending_Action : V.Action_Request := (others => <>);

   function Next_Request_Id return Unsigned_64 is
      Id : constant Unsigned_64 := Next_IPC_Id;
   begin
      Next_IPC_Id := (if Next_IPC_Id = Unsigned_64'Last then 1 else Next_IPC_Id + 1);
      return Id;
   end Next_Request_Id;

   function Little (Offset, Bytes : Natural) return Unsigned_64 is
      Val : Unsigned_64 := 0;
   begin
      for I in reverse 0 .. Bytes - 1 loop
         Val := Shift_Left (Val, 8) or Unsigned_64 (Proc_Page (Offset + I));
      end loop;
      return Val;
   end Little;

   function Unwrap_Endpoint (Opt : H.Startup.Optional_Endpoint) return H.Endpoint is
     (if Opt.Present then Opt.Value else H.No_Endpoint);

   ---------------------------------------------------------------------------
   --  1. Zero-syscall CPU load & physical RAM sampling (CuBit.CPU_Times)
   ---------------------------------------------------------------------------
   procedure Sample_CPU_Load is
      Curr      : CL.Snapshot;
      RAM_Bytes : Unsigned_64;
   begin
      if not CuBit.CPU_Times.Available then
         return;
      end if;
      RAM_Bytes := CuBit.CPU_Times.Memory_Bytes;
      if RAM_Bytes > 0 then
         View.Model.Summary.RAM_Total_MiB :=
           Natural (Unsigned_64'Min (RAM_Bytes / 1_048_576, Unsigned_64 (Natural'Last)));
      end if;
      CuBit.CPU_Times.Read (Curr);
      if not Has_CPU_Snap then
         Prev_CPU_Snap := Curr;
         Has_CPU_Snap := True;
         View.Model.Summary.Core_Count :=
           Natural'Min (Natural (Curr.Count), M.Max_Cores);
         return;
      end if;

      declare
         N_Cores   : constant Natural := Natural'Min (Natural (Curr.Count), M.Max_Cores);
         Total_Pct : Natural := 0;
         Known_N   : Natural := 0;
      begin
         View.Model.Summary.Core_Count := N_Cores;
         for C in 0 .. N_Cores - 1 loop
            if C < Natural (Prev_CPU_Snap.Count)
              and then CL.Comparable (Prev_CPU_Snap.CPUs (C), Curr.CPUs (C))
            then
               declare
                  L : constant CL.Load := CL.CPU (Prev_CPU_Snap.CPUs (C), Curr.CPUs (C));
               begin
                  if L.Known then
                     View.Model.Summary.Core_Load (C + 1) := Natural'Min (100, Natural (L.Busy));
                     Total_Pct := Total_Pct + Natural'Min (100, Natural (L.Busy));
                     Known_N := Known_N + 1;
                  end if;
               end;
            end if;
         end loop;
         if Known_N > 0 then
            View.Model.Summary.CPU_Busy_Percent := Natural'Min (100, Total_Pct / Known_N);
         end if;
      end;
      Prev_CPU_Snap := Curr;
   end Sample_CPU_Load;

   ---------------------------------------------------------------------------
   --  2. Trust Zones map (Op_Domain_List)
   ---------------------------------------------------------------------------
   procedure Sample_Zones is
      Query_EP : constant H.Endpoint :=
        (if H.Valid (Domain_Control_EP) then Domain_Control_EP else Proc_Observer_EP);
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
   begin
      M.Clear_Zones (View.Model);
      if not H.Valid (Query_EP) or else not Loan_Ready then
         return;
      end if;
      Msg.tag := (label => DCA.Op_Domain_List, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Query_EP, Msg, Loan_Buf, Writable => True, Deadline => Deadline_After (500));
      if Tag = NULL_TAG or else Tag.label /= DCA.Reply_Broker_OK then
         return;
      end if;
      declare
         Raw_Count : constant Natural := Natural'Min (Natural (Msg.words (0)), M.Max_Zones);
         Entries   : array (1 .. M.Max_Zones) of DCA.Trust_Map_Entry
           with Import, Address => Loan_Buf.Base;
      begin
         for I in 1 .. Raw_Count loop
            declare
               E    : DCA.Trust_Map_Entry renames Entries (I);
               LLen : constant Natural := Natural'Min (Natural (E.Label_Len), M.Max_Zone_Len);
               Lbl  : String (1 .. M.Max_Zone_Len) := [others => ' '];
            begin
               for J in 1 .. LLen loop
                  Lbl (J) := E.Label (J);
               end loop;
               M.Register_Zone
                 (View.Model,
                  Domain_Word => E.Domain_Word,
                  Label       => (if LLen > 0 then Lbl (1 .. LLen) else "System"),
                  Is_System   => E.Domain_Word = 0,
                  Frozen      => (E.Flags and DCA.TM_Flag_Frozen) /= 0);
            end;
         end loop;
      end;
   end Sample_Zones;

   ---------------------------------------------------------------------------
   --  3. Full 128-byte Process_Observer snapshot
   ---------------------------------------------------------------------------
   procedure Sample_Processes is
      Count   : Unsigned_64 := 0;
      Written : Natural := 0;
      Total   : Unsigned_64 := 0;
   begin
      M.Clear_Processes (View.Model);
      if not H.Valid (Proc_Observer_EP) then
         return;
      end if;
      loop
         declare
            Loan_Mem : MO.Memory := MO.No_Memory;
            Wrap_Res : MO.ABI.Outcome;
            Req      : Message := NULL_MESSAGE;
            Call_Res : HIPC.Call_Result;
            Closed   : Boolean;
            pragma Unreferenced (Closed);
         begin
            Wrap_Res := MO.Wrap_Owned
              (MO.Own_Process, Proc_Page'Address, 1, True, Loan_Mem, Grant => True);
            exit when Wrap_Res /= MO.ABI.Done or else not MO.Valid (Loan_Mem);

            Req.tag := (label => PO.List_Label, length => PO.Paged_Request_Words,
                        protocol => 0, ipc => <>, reserved => 0);
            Req.words (0) := 1;
            Req.words (PO.First_Record_Word) := Count;
            Call_Res := HIPC.Call_With
              (Proc_Observer_EP, Req, Deadline_After (500),
               [1 => HIPC.Copied (MO.Copy (Loan_Mem, H.Read_Write))], Capacity => 0);
            Wrap_Res := MO.Revoke (Loan_Mem);
            Closed := MO.Close (Loan_Mem);
            exit when Call_Res.Tag.label /= Unsigned_32 (PO.Status'Enum_Rep (PO.OK));

            Written := Natural (Unsigned_64'Min (Req.words (1), PO.Page_Records));
            Total := Req.words (2);
         end;

         for Idx in 0 .. Written - 1 loop
            exit when View.Model.Process_Total = M.Max_Processes;
            declare
               Base   : constant Natural := Idx * PO.Record_Bytes;
               N_Len  : constant Natural :=
                 Natural'Min (Natural (Proc_Page (Base + PO.Name_Length_Offset)), PO.Name_Bytes);
               Id_Len : constant Natural :=
                 Natural'Min (Natural (Proc_Page (Base + PO.Identity_Length_Offset)), PO.Identity_Bytes);
               Name_S : String (1 .. PO.Name_Bytes) := [others => ' '];
               Id_S   : String (1 .. PO.Identity_Bytes) := [others => ' '];
               Item   : M.Process_Info;
            begin
               Item.Pid := Little (Base + PO.Pid_Offset, 8);
               Item.Launcher_Pid := Little (Base + PO.Launcher_Offset, 8);
               Item.State := M.State_From_Kernel_Byte (Proc_Page (Base + PO.State_Offset));
               Item.CPU_Core := Proc_Page (Base + PO.CPU_Offset);
               Item.Sched_Class := M.Sched_From_Kernel_Byte (Proc_Page (Base + PO.Class_Offset));
               Item.Frames := Unsigned_32 (Little (Base + PO.Frames_Offset, 4));
               Item.Started_Ms := Little (Base + PO.Started_Offset, 8);
               Item.Domain_Word := Little (Base + PO.Domain_Offset, 8);

               for I in 1 .. N_Len loop
                  Name_S (I) := Character'Val (Proc_Page (Base + PO.Name_Offset + I - 1));
               end loop;
               for I in 1 .. Id_Len loop
                  Id_S (I) := Character'Val (Proc_Page (Base + PO.Identity_Offset + I - 1));
               end loop;
               M.Set_Name (Item, Name_S (1 .. N_Len));
               M.Set_Identity (Item, Id_S (1 .. Id_Len));
               M.Add_Process (View.Model, Item);
               Count := Count + 1;
            end;
         end loop;
         exit when Written = 0 or else Count >= Total or else View.Model.Process_Total = M.Max_Processes;
      end loop;
   end Sample_Processes;

   ---------------------------------------------------------------------------
   --  3b. COMP-001.4: On-Demand Component Activation Pool (OP_INTERFACE_QUERY)
   ---------------------------------------------------------------------------
   procedure Sample_On_Demand_Pool is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      View.Model.Summary.Pool_Active := 0;
      View.Model.Summary.Pool_Reserved_MB := 0;
      View.Model.Summary.Pool_Budget_MB := 0;
      View.Model.Summary.Pool_Catalog_Count := 0;
      if not H.Valid (Procmgr_EP) or else not Loan_Ready then
         return;
      end if;

      --  1. Pool summary (active count, reserved MiB, budget MiB, catalog count).
      Msg := NULL_MESSAGE;
      Msg.tag := (label => IA.OP_INTERFACE_QUERY, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := IA.Query_Pool_Summary;
      Tag := capCall (Procmgr_EP, Msg, Deadline_After (300));
      if Ending_Of (Tag) /= Call_Answered or else Tag.label /= ABI.Reply_OK then
         return;
      end if;
      View.Model.Summary.Pool_Active := Natural (Unsigned_64'Min (Msg.words (0), 255));
      View.Model.Summary.Pool_Reserved_MB := Natural (Unsigned_64'Min (Msg.words (1), 65_535));
      View.Model.Summary.Pool_Budget_MB := Natural (Unsigned_64'Min (Msg.words (2), 65_535));
      View.Model.Summary.Pool_Catalog_Count := Natural (Unsigned_64'Min (Msg.words (3), 255));

      if View.Model.Summary.Pool_Active = 0 then
         return;
      end if;

      --  2. Slot detail join onto matching Process_Info records by PID.
      for Slot in 1 .. 32 loop
         Msg := NULL_MESSAGE;
         Msg.tag := (label => IA.OP_INTERFACE_QUERY, length => 3, protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := IA.Query_Slot_Detail;
         Msg.words (1) := Unsigned_64 (Slot);
         Msg.words (2) := 1;  -- Request contract/program text in writable loan.
         Tag := CuBit.Memory_Loans.Call_Lending
           (Procmgr_EP, Msg, Loan_Buf, Writable => True, Deadline => Deadline_After (200));
         CuBit.Memory_Loans.Revoke_Peers (Loan_Buf);
         if Ending_Of (Tag) = Call_Answered and then Tag.label = ABI.Reply_OK then
            declare
               Meta_W     : constant Unsigned_64 := Msg.words (0);
               State_Code : constant Unsigned_8 := IA.Unpack_Slot_State (Meta_W);
               Act_Val    : constant Unsigned_8 := IA.Unpack_Slot_Activation (Meta_W);
               Purity_Val : constant Unsigned_8 := IA.Unpack_Slot_Purity (Meta_W);
               Clients    : constant Unsigned_8 := IA.Unpack_Slot_Clients (Meta_W);
               RAM_MB     : constant Unsigned_16 := IA.Unpack_Slot_RAM_MB (Meta_W);
               Max_Cli    : constant Unsigned_8 := IA.Unpack_Slot_Max_Clients (Meta_W);
               Strip_Net  : constant Boolean := IA.Unpack_Slot_Strip_Network (Meta_W);
               Prov_PID   : constant Unsigned_64 := Msg.words (1);
               Rem_Ms     : constant Unsigned_64 := Msg.words (3);
               Raw_Buf    : array (0 .. 195) of Unsigned_8 with Import, Address => Loan_Buf.Base;
               CLen       : constant Natural := Natural'Min (Natural (Raw_Buf (128)), 64);
               CStr       : String (1 .. 64) := [others => ' '];
            begin
               for K in 1 .. CLen loop
                  CStr (K) := Character'Val (Raw_Buf (K - 1));
               end loop;
               for I in 1 .. View.Model.Process_Total loop
                  if View.Model.Processes (I).Pid = Prov_PID then
                     View.Model.Processes (I).Is_Component := True;
                     View.Model.Processes (I).Comp_Slot := Slot;
                     View.Model.Processes (I).Comp_State_Code := State_Code;
                     View.Model.Processes (I).Comp_Activation := Act_Val;
                     View.Model.Processes (I).Comp_Purity := Purity_Val;
                     View.Model.Processes (I).Comp_Clients := Natural (Clients);
                     View.Model.Processes (I).Comp_Max_Clients := Natural (Max_Cli);
                     View.Model.Processes (I).Comp_RAM_Ceiling_MB := Natural (RAM_MB);
                     View.Model.Processes (I).Comp_Idle_Rem_Ms := Rem_Ms;
                     View.Model.Processes (I).Comp_Strip_Net := Strip_Net;
                     if CLen > 0 then
                        M.Set_Component_Contract (View.Model.Processes (I), CStr (1 .. CLen));
                     end if;
                     exit;
                  end if;
               end loop;
            end;
         end if;
      end loop;
   end Sample_On_Demand_Pool;

   ---------------------------------------------------------------------------
   --  4. System Power summary + milliwatt rate (power.svc power-sources)
   ---------------------------------------------------------------------------
   procedure Sample_Power is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Req : constant Unsigned_64 := Next_Request_Id;
   begin
      if not H.Valid (Power_Sources_EP) then
         View.Model.Summary.Power_Known := False;
         return;
      end if;
      Msg.tag := (label => PS.Summary_Label, length => PS.Summary_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (PS.Request_Word) := Req;
      Msg.words (PS.Seen_Word) := 0;
      Msg.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Read_Now);
      Tag := capCall (Power_Sources_EP, Msg, Deadline_After (300));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= PS.Summary_Label
        or else Msg.words (PS.Reply_Request_Word) /= Req
      then
         return;
      end if;
      declare
         A   : constant Unsigned_64 := Msg.words (PS.Payload_Word);
         B   : constant Unsigned_64 := Msg.words (PS.Payload_Word + 1);
         Gen : constant Unsigned_64 := Msg.words (PS.Generation_Word);
      begin
         if not PS.Valid_Summary (A, B) then
            return;
         end if;
         declare
            Sum        : constant PS.Summary := PS.To_Summary (A, B);
            Total_Mw   : Unsigned_64 := 0;
            Any_Rate   : Boolean := False;
         begin
            View.Model.Summary.On_AC := Sum.Runs_On = PS.Mains;
            View.Model.Summary.Battery_Known := Sum.Charge.Known;
            if Sum.Charge.Known then
               View.Model.Summary.Battery_Permille :=
                 Natural'Min (1_000, Natural (Sum.Charge.Value));
            end if;
            --  Read Design_And_Rate page from each source to sum present mW draw.
            for Idx in 1 .. Sum.Sources loop
               declare
                  SMsg  : Message := NULL_MESSAGE;
                  STag  : MessageTag;
                  SReq  : constant Unsigned_64 := Next_Request_Id;
                  Src   : PS.Source;
                  Valid : Boolean := False;
               begin
                  SMsg.tag := (label => PS.Source_Label, length => PS.Source_Request_Words,
                               protocol => 0, ipc => <>, reserved => 0);
                  SMsg.words (PS.Request_Word) := SReq;
                  SMsg.words (PS.Expected_Word) := Gen;
                  SMsg.words (PS.Index_Word) := Unsigned_64 (Idx);
                  SMsg.words (PS.Page_Word) := PS.Page'Enum_Rep (PS.Design_And_Rate);
                  STag := capCall (Power_Sources_EP, SMsg, Deadline_After (200));
                  if Ending_Of (STag) = Call_Answered
                    and then STag.label = PS.Source_Label
                    and then SMsg.words (PS.Reply_Request_Word) = SReq
                    and then SMsg.words (PS.Payload_Word) <= PS.Maximum_Word
                    and then SMsg.words (PS.Payload_Word + 1) <= PS.Maximum_Word
                  then
                     PS.Read_Page
                       (PS.Design_And_Rate,
                        [0 => SMsg.words (PS.Payload_Word),
                         1 => SMsg.words (PS.Payload_Word + 1)],
                        Src, Valid);
                     if Valid and then Src.Rate.Known then
                        Total_Mw := Total_Mw + Unsigned_64 (Src.Rate.Value);
                        Any_Rate := True;
                     end if;
                  end if;
               end;
            end loop;
            View.Model.Summary.Power_Known := Any_Rate;
            View.Model.Summary.Power_Mw := Total_Mw;
         end;
      end;
   end Sample_Power;

   ---------------------------------------------------------------------------
   --  5. Join live microsecond latency metrics (metrics-observer)
   ---------------------------------------------------------------------------
   procedure Sample_Metrics is
      Rows, All_Rows : Unsigned_64 := 0;
      Answered       : MP.Status := MP.Unavailable;
   begin
      if not Has_Metrics or else Metric_Reader = null then
         return;
      end if;
      MQ.List (Metric_Reader.all, MQ.Name_Prefix, "", "", 0, Metric_Page, Rows, All_Rows, Answered);
      if Answered /= MP.OK then
         return;
      end if;
      for R in 0 .. Natural (Unsigned_64'Min (Rows, 64)) - 1 loop
         declare
            Base   : constant Natural := R * MQP.List_Row_Words;
            Unit_W : constant Unsigned_64 := Metric_Page (Base + MQP.Row_Unit);
            Last_V : constant Unsigned_64 := Metric_Page (Base + MQP.Row_Last);
            Name_S : constant String := MQP.Get_Text (Metric_Page, Base + MQP.Row_Name, MQP.Text_Bytes);
            Src_S  : constant String := MQP.Get_Text (Metric_Page, Base + MQP.Row_Source, MQP.Text_Bytes);
            Is_Us  : constant Boolean := (Unit_W = 2); -- Microseconds
         begin
            for I in 1 .. View.Model.Process_Total loop
               if Src_S'Length > 0 and then M.Process_Identity (View.Model.Processes (I)) = Src_S then
                  M.Add_Metric_Series
                    (View.Model.Processes (I), Name_S, Last_V, Is_Micros => Is_Us, Count_Val => Last_V);
                  if Is_Us and then Last_V > 0 then
                     if not View.Model.Processes (I).Latency_Known
                       or else Last_V > View.Model.Processes (I).Latency_Us
                     then
                        View.Model.Processes (I).Latency_Known := True;
                        View.Model.Processes (I).Latency_Us := Last_V;
                     end if;
                  end if;
               end if;
            end loop;
         end;
      end loop;
   end Sample_Metrics;

   ---------------------------------------------------------------------------
   --  6. Publish CCL snapshot on com.cubit-os.tasks.snapshot outlet
   ---------------------------------------------------------------------------
   procedure Publish_CCL_Snapshot is
      Buf : String (1 .. 512);
      Len : Natural := 0;
   begin
      if Snapshot_Outlet = CuBit.Streams.NO_STREAM then
         return;
      end if;
      Tasks_CCL.Format_Snapshot_Record (View.Model, Buf, Len);
      if Len > 0 then
         CuBit.Streams.streamPrint (Snapshot_Outlet, Buf (1 .. Len) & LF);
      end if;
   end Publish_CCL_Snapshot;

   procedure Refresh_All is
      Start_Us : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
   begin
      View.Model.Summary.Now_Ms := CuBit.Monotonic.Milliseconds;
      Sample_CPU_Load;
      Sample_Zones;
      Sample_Processes;
      Sample_On_Demand_Pool;
      Sample_Metrics;
      M.Rebuild_View (View.Model);
      Sample_Power;
      View.Model.Summary.Sample_Us := CuBit.Monotonic.Microseconds - Start_Us;
      CuBit.Metrics.Observe (Sample_Series, View.Model.Summary.Sample_Us);
      Publish_CCL_Snapshot;
   end Refresh_All;

   procedure Execute_Action (Req : V.Action_Request) is
   begin
      case Req.Kind is
         when V.Action_None =>
            null;
         when V.Action_Refresh_Now =>
            Refresh_All;
            V.Set_Notice (View.all, "Refreshed live process & telemetry snapshot.");
         when V.Action_Copy_Selected =>
            if M.Has_Selection (View.Model) then
               declare
                  Clip     : constant String :=
                    M.Format_Process_Clipboard (View.Model, M.Selected_Process (View.Model));
                  Clip_Res : CuBit.UI.Clipboard.Outcome := CuBit.UI.Clipboard.Unavailable;
               begin
                  CuBit.UI.Clipboard.Copy_Text
                    (CuBit.UI.App.Surface_ID (Win), Clip, CuBit.UI.Clipboard.Ordinary, Clip_Res);
                  V.Set_Notice
                    (View.all,
                     (if Clip_Res = CuBit.UI.Clipboard.Done
                      then "Copied process details to clipboard."
                      else "Clipboard copy " & CuBit.UI.Clipboard.Image (Clip_Res) & "."));
               end;
            end if;
         when V.Action_Freeze_Zone | V.Action_Thaw_Zone =>
            if not H.Valid (Domain_Control_EP) then
               V.Set_Notice (View.all, "Authority denied: domain-control role not granted.");
               return;
            end if;
            declare
               Op  : constant Unsigned_32 :=
                 (if Req.Kind = V.Action_Freeze_Zone
                  then DCA.Op_Domain_Freeze else DCA.Op_Domain_Unfreeze);
               Msg : Message := DCI.To_Message
                 (DCA.Encode_Domain_Target (Op, DI.From_Word (Req.Target_Zone)));
               Tag : constant MessageTag :=
                 capCall (Domain_Control_EP, Msg, Deadline_After (1_000));
            begin
               if Ending_Of (Tag) = Call_Answered and then Tag.label = DCA.Reply_Broker_OK then
                  V.Set_Notice
                    (View.all,
                     (if Req.Kind = V.Action_Freeze_Zone
                      then "Trust Zone frozen by procmgr."
                      else "Trust Zone thawed by procmgr."));
                  Refresh_All;
               else
                  V.Set_Notice (View.all, "procmgr refused Trust Zone control request.");
               end if;
            end;
         when V.Action_Force_Reap =>
            if not H.Valid (Procmgr_EP) then
               V.Set_Notice (View.all, "Authority denied: procmgr control handle not granted.");
               return;
            end if;
            declare
               Msg : Message := NULL_MESSAGE;
               Tag : MessageTag;
            begin
               Msg.tag := (label => IA.OP_INTERFACE_FORCE_REAP, length => 1,
                           protocol => 0, ipc => <>, reserved => 0);
               Msg.words (0) := Req.Target_Pid;
               Tag := capCall (Procmgr_EP, Msg, Deadline_After (1_000));
               if Ending_Of (Tag) = Call_Answered and then Tag.label = ABI.Reply_OK then
                  V.Set_Notice (View.all, "On-demand component force-reaped by procmgr.");
                  Refresh_All;
               else
                  V.Set_Notice (View.all, "procmgr refused Force Reap request.");
               end if;
            end;
         when V.Action_Close =>
            null;
      end case;
   end Execute_Action;

   ---------------------------------------------------------------------------
   --  7. CuBit.UI.App.Run Callbacks
   ---------------------------------------------------------------------------
   procedure Render
     (Win_Arg : in out CuBit.UI.App.Window;
      Damage  : CuBit.UI.Rect)
   is
      Start_Us : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
      Colors   : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Full     : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Canvas   : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Repair_Clip (CuBit.UI.App.Canvas (Win_Arg), Damage);
      Req      : V.Action_Request;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      V.Render (View.all, Canvas, UI_St, Controls, Full, Full, Colors, Req);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Req.Kind /= V.Action_None then
         Pending_Action := Req;
      end if;
      CuBit.Metrics.Observe (Render_Series, CuBit.Monotonic.Microseconds - Start_Us);
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Changed  : Boolean := False;
      Consumed : Boolean := False;
      Req      : V.Action_Request := (others => <>);
      X, Y     : Natural;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Chord : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            V.Handle_Key (View.all, Chord, UI_St, Changed, Req);
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         declare
            Code : constant Unsigned_64 := Event.payload0;
         begin
            if Code in 32 .. 126 then
               V.Handle_Text (View.all, [1 => Character'Val (Natural (Code))], Changed);
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         declare
            Tip_Dmg : CuBit.UI.Rect;
         begin
            X := CuBit.UI.Input.Pointer_X (Event);
            Y := CuBit.UI.Input.Pointer_Y (Event);
            V.Handle_Pointer (View.all, Controls, UI_St, CuBit.UI.Controls.Pointer_Move, X, Y, Consumed, Changed, Req);
            V.Pointer_Moved (View.all, Controls, X, Y, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            if not CuBit.UI.Is_Empty (Tip_Dmg) then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View.all, Controls, UI_St, CuBit.UI.Controls.Pointer_Press, X, Y, Consumed, Changed, Req);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Pointer (View.all, Controls, UI_St, CuBit.UI.Controls.Pointer_Release, X, Y, Consumed, Changed, Req);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         X := CuBit.UI.Input.Pointer_X (Event);
         Y := CuBit.UI.Input.Pointer_Y (Event);
         V.Handle_Wheel (View.all, X, Y, CuBit.UI.Input.Pointer_Wheel_Delta (Event), Changed);
      end if;

      if Req.Kind = V.Action_Close then
         Running := False;
         return;
      elsif Req.Kind /= V.Action_None then
         Execute_Action (Req);
         Changed := True;
      end if;
      if Pending_Action.Kind = V.Action_Close then
         Pending_Action := (others => <>);
         Running := False;
         return;
      elsif Pending_Action.Kind /= V.Action_None then
         declare
            Act : constant V.Action_Request := Pending_Action;
         begin
            Pending_Action := (others => <>);
            Execute_Action (Act);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Tip_Ms  : constant Unsigned_64 := V.Next_Tooltip_Deadline (View.all);
      Poll_Ms : constant Unsigned_64 := (if View.Model.Paused then 0 else Next_Poll_Ms);
   begin
      if Pending_Action.Kind /= V.Action_None then
         return 1;
      elsif Tip_Ms > 0 and then (Poll_Ms = 0 or else Tip_Ms < Poll_Ms) then
         return Tip_Ms;
      else
         return Poll_Ms;
      end if;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect;
   begin
      V.Tick_Tooltip (View.all, Now_Ms, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
      if Pending_Action.Kind = V.Action_Close then
         Pending_Action := (others => <>);
         Running := False;
         return;
      elsif Pending_Action.Kind /= V.Action_None then
         declare
            Act : constant V.Action_Request := Pending_Action;
         begin
            Pending_Action := (others => <>);
            Execute_Action (Act);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
      if not View.Model.Paused and then Now_Ms >= Next_Poll_Ms then
         Refresh_All;
         Next_Poll_Ms := Now_Ms + POLL_INTERVAL_MS;
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("tasks-app: starting Task Manager" & LF);
   CuBit.Logging.Announce ("tasks-app: started", Announced, Startup.Logstore);

   Proc_Observer_EP := Unwrap_Endpoint (H.Startup.Optional_Endpoint_Named ("process-observer"));
   Domain_Control_EP := Unwrap_Endpoint (H.Startup.Optional_Endpoint_Named ("domain-control"));
   Procmgr_EP := Unwrap_Endpoint (H.Startup.Optional_Endpoint_Named ("procmgr"));
   Power_Sources_EP := Unwrap_Endpoint (H.Startup.Optional_Endpoint_Named ("power-sources"));
   Metric_Reader := new MQ.Reader'
     (MQ.Bound_To (H.Startup.Optional_Endpoint_Named (MQ.Observer_Binding)));
   Has_Metrics := MQ.Available (Metric_Reader.all);
   Snapshot_Outlet := CuBit.Streams.Open_Outlet ("com.cubit-os.tasks.snapshot");

   CuBit.Memory_Loans.Create_Mapped (1, Loan_Buf, Loan_Ready);

   V.Initialize
     (View.all,
      Can_Control_Zones   => H.Valid (Domain_Control_EP),
      Can_Reap_Components => H.Valid (Procmgr_EP));
   Refresh_All;
   Next_Poll_Ms := CuBit.Monotonic.Milliseconds + POLL_INTERVAL_MS;

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      title            => "Task Manager",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome not in CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   debugPrint ("tasks-app: window ready" & LF);
   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
