------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Log;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.Waits;
with USB_HID_Raw_Protocol;
with USB_UPS_HID;

package body Power_USB_UPS is
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package ML   renames CuBit.Memory_Loans;
   package N    renames CuBit.Handles.Notifications;
   package PS   renames CuBit.Power_Sources;
   package RAW  renames USB_HID_Raw_Protocol;
   package UPS  renames USB_UPS_HID;
   use type N.ABI.Outcome, PS.Source, PS.Flag, UPS.Report_Kind;

   Max_Controllers : constant := 8;
   IPC_Timeout_Ms  : constant Unsigned_64 := 6_000;
   Poll_Mains_Ms   : constant Unsigned_64 := 5_000;
   Poll_Battery_Ms : constant Unsigned_64 := 2_000;
   Scan_Idle_Ms    : constant Unsigned_64 := 2_000;

   Devmgr_EP       : CuBit.Handles.Startup.Optional_Endpoint;
   Main_Wake       : N.Waker := N.No_Waker;
   Worker_Wake     : N.Waker := N.No_Waker;
   Started         : Boolean := False;
   Stop_Flag       : Boolean := False with Atomic;

   --  Seqlock-protected latest UPS snapshot (written by watcher thread,
   --  read by Power_Source_Service.Advance on main thread).
   Snap_Seq        : Unsigned_64 := 0 with Atomic;
   Snap_Present    : Boolean := False with Volatile;
   Snap_Source     : PS.Source with Volatile;
   Snap_Updated_Ms : Unsigned_64 := 0 with Volatile;
   Last_Read_Seq   : Unsigned_64 := 0;

   Hex_Digits : constant String := "0123456789ABCDEF";
   function Hex16 (V : Unsigned_16) return String is
      S : String (1 .. 4);
   begin
      for I in S'Range loop
         S (I) := Hex_Digits (Natural (Shift_Right (V, (4 - I) * 4) and 16#F#) + 1);
      end loop;
      return S;
   end Hex16;

   function U64_Img (V : Unsigned_64) return String is
      S : constant String := Unsigned_64'Image (V);
   begin
      return S (S'First + 1 .. S'Last);
   end U64_Img;

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      return (if Now > Unsigned_64'Last - Delta_Ms then Unsigned_64'Last else Now + Delta_Ms);
   end Deadline_Ms;

   procedure Publish_Snapshot
     (Present    : Boolean;
      Source     : PS.Source;
      Updated_Ms : Unsigned_64)
   is
      Next_Odd : constant Unsigned_64 := Snap_Seq + 1;
      Ignore   : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Snap_Seq := Next_Odd;
      Snap_Present := Present;
      Snap_Source := Source;
      Snap_Updated_Ms := Updated_Ms;
      Snap_Seq := Next_Odd + 1;
      if N.Valid (Main_Wake) then
         Ignore := N.Wake (Main_Wake);
      end if;
   end Publish_Snapshot;

   procedure UPS_Watcher (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);

      type Controller_State is record
         Endpoint    : H.Endpoint := H.No_Endpoint;
         Wake_Linked : Boolean := False;
      end record;

      Controllers      : array (1 .. Max_Controllers) of Controller_State;
      Controller_Count : Natural range 0 .. Max_Controllers := 0;

      Loan             : ML.Buffer;
      Loan_OK          : Boolean := False;
      Wake_Leaf        : N.Waitable := N.No_Waitable;
      N_Res            : N.ABI.Outcome;
      pragma Unreferenced (N_Res);

      Active_Ctrl      : Natural range 0 .. Max_Controllers := 0;
      Active_Gen       : Unsigned_64 := 0;
      Active_VID       : Unsigned_16 := 0;
      Field_Map        : UPS.UPS_Field_Map;
      Telemetry        : UPS.UPS_Telemetry;
      Published_Valid  : Boolean := False;
      Last_Published   : PS.Source;
      Last_Publish_Ms  : Unsigned_64 := 0;
      Next_Poll_Ms     : Unsigned_64 := 0;
      Next_Scan_Ms     : Unsigned_64 := 0;
      Ignore_U64       : Unsigned_64;
      Ignore_B         : Boolean;
      pragma Unreferenced (Ignore_U64, Ignore_B);

      procedure Attach_Wake_To (Idx : Positive) is
         Waker : N.Waker := N.No_Waker;
         Msg   : Message := NULL_MESSAGE;
         Res   : HIPC.Call_Result;
      begin
         if Controllers (Idx).Wake_Linked or else not N.Valid (Wake_Leaf) then
            return;
         end if;
         if N.Mint_Waker (Wake_Leaf, Badge => 1, Grant => False, Result => Waker) /= N.ABI.Ok then
            return;
         end if;
         Msg.tag := (label => RAW.Op_HID_Power_Attach_Wake, length => 0,
                     protocol => 0, ipc => <>, reserved => 0);
         Res := HIPC.Call_With
           (Target   => Controllers (Idx).Endpoint,
            Msg      => Msg,
            Deadline => Deadline_Ms (2_000),
            Handles  => [1 => HIPC.Moved (Waker)],
            Capacity => 0);
         if not Res.Sent_Taken then
            Ignore_B := N.Close (Waker);
         end if;
         if Res.Answered and then Msg.tag.label = RAW.Reply_OK then
            Controllers (Idx).Wake_Linked := True;
         end if;
      end Attach_Wake_To;

      procedure Discover_XHCI_Controllers is
         Total : Unsigned_64 := 0;
         Msg   : Message;
         Res   : HIPC.Call_Result;
      begin
         if not Devmgr_EP.Present or else Controller_Count = Max_Controllers then
            return;
         end if;
         for Idx in Controller_Count .. Max_Controllers - 1 loop
            Msg := NULL_MESSAGE;
            Msg.tag := (label => RAW.Op_Devmgr_Get_USB_HID_Power, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Unsigned_64 (Idx);
            Res := HIPC.Call_With
              (Target   => Devmgr_EP.Value,
               Msg      => Msg,
               Deadline => Deadline_Ms (2_000),
               Handles  => [],
               Capacity => 1);
            exit when not Res.Answered or else Msg.tag.label /= RAW.Reply_OK;
            Total := Msg.words (0);
            if Msg.words (1) = 1 and then Res.Received.Count = 1 then
               declare
                  Acc : constant HIPC.Accepted_Endpoint :=
                    HIPC.Accept_Endpoint (HIPC.Carried_At (Res.Received, 1));
               begin
                  if Acc.OK and then Controller_Count < Max_Controllers then
                     Controller_Count := Controller_Count + 1;
                     Controllers (Controller_Count) := (Endpoint => Acc.Value, Wake_Linked => False);
                     Attach_Wake_To (Controller_Count);
                  end if;
               end;
            else
               exit;
            end if;
            exit when Unsigned_64 (Idx + 1) >= Total;
         end loop;
      end Discover_XHCI_Controllers;

      procedure Emit_State (Force : Boolean := False) is
         Source : constant PS.Source :=
           UPS.To_Power_Source (Telemetry, Active_VID, PS.Fresh, Slot => 1);
         Now    : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      begin
         if Active_Ctrl = 0 or else not Field_Map.Valid then
            return;
         end if;
         if not Force and then Published_Valid and then Source = Last_Published
           and then Now < Last_Publish_Ms + Poll_Mains_Ms
         then
            return;
         end if;
         Last_Published := Source;
         Published_Valid := True;
         Last_Publish_Ms := Now;
         Publish_Snapshot (Present => True, Source => Source, Updated_Ms => Now);
      end Emit_State;

      procedure Fetch_Report_Descriptor (Ctrl_Idx : Positive; OK : out Boolean) is
         Req      : Message := NULL_MESSAGE;
         Rep      : Message := NULL_MESSAGE;
         Answered : Boolean;
         Actual   : Natural;
      begin
         OK := False;
         if not ML.Ready (Loan) then
            return;
         end if;
         Req.tag := (label => RAW.Op_HID_Power_Get_Report_Desc, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Req.words (0) := RAW.Max_Report_Desc_Bytes;
         ML.Call_Lending
           (Controllers (Ctrl_Idx).Endpoint, Loan, Writable => True,
            Request => Req, Reply => Rep, OK => Answered,
            Deadline => Deadline_After (IPC_Timeout_Ms));
         if not Answered or else Rep.tag.label /= RAW.Reply_OK then
            CuBit.Log.Warning ("power: usb-ups GET_DESCRIPTOR(HID_REPORT) failed");
            return;
         end if;
         Actual := Natural (Unsigned_64'Min (Rep.words (0), RAW.Max_Report_Desc_Bytes));
         if Actual < 2 then
            return;
         end if;
         declare
            Raw_Buf : array (0 .. Actual - 1) of Unsigned_8 with Import, Address => Loan.Base;
            Desc    : UPS.Bytes (0 .. Actual - 1);
         begin
            for I in Desc'Range loop
               Desc (I) := Raw_Buf (I);
            end loop;
            UPS.Analyze_Descriptor (Desc, Field_Map);
         end;
         if Field_Map.Valid then
            CuBit.Log.Info
              ("power: usb-ups HID report descriptor parsed (" & U64_Img (Unsigned_64 (Actual)) &
               " B, " & U64_Img (Unsigned_64 (Field_Map.Field_Count)) & " fields, " &
               U64_Img (Unsigned_64 (Field_Map.Poll_Count)) & " poll reports)");
            OK := True;
         else
            CuBit.Log.Warning
              ("power: usb-ups HID report descriptor (" & U64_Img (Unsigned_64 (Actual)) &
               " B) did not yield valid UPS fields");
         end if;
      end Fetch_Report_Descriptor;

      procedure Poll_Feature_Reports (Any_Updated : out Boolean) is
         Req      : Message;
         Rep      : Message;
         Answered : Boolean;
         Actual   : Natural;
         Matched  : Boolean;
      begin
         Any_Updated := False;
         if Active_Ctrl = 0 or else not Field_Map.Valid or else not ML.Ready (Loan) then
            return;
         end if;
         for I in 1 .. Field_Map.Poll_Count loop
            declare
               PE      : UPS.Poll_Entry renames Field_Map.Polls (I);
               R_Type  : constant Unsigned_64 :=
                 (if PE.Kind = UPS.Report_Input then RAW.Report_Type_Input
                  else RAW.Report_Type_Feature);
               Req_Len : constant Natural := Natural'Min (PE.Byte_Count, RAW.Max_Report_Bytes);
            begin
               Req := NULL_MESSAGE;
               Req.tag := (label => RAW.Op_HID_Power_Get_Report, length => 3,
                           protocol => 0, ipc => <>, reserved => 0);
               Req.words (0) := R_Type;
               Req.words (1) := Unsigned_64 (PE.Report_ID);
               Req.words (2) := Unsigned_64 (Req_Len);
               Rep := NULL_MESSAGE;
               ML.Call_Lending
                 (Controllers (Active_Ctrl).Endpoint, Loan, Writable => True,
                  Request => Req, Reply => Rep, OK => Answered,
                  Deadline => Deadline_After (IPC_Timeout_Ms));
               if Answered and then Rep.tag.label = RAW.Reply_OK then
                  Actual := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (Req_Len)));
                  if Actual > 0 then
                     declare
                        Raw_Buf : array (0 .. Actual - 1) of Unsigned_8 with Import, Address => Loan.Base;
                        Buf     : UPS.Bytes (0 .. Actual - 1);
                     begin
                        for B in Buf'Range loop
                           Buf (B) := Raw_Buf (B);
                        end loop;
                        UPS.Apply_Report (Field_Map, PE.Kind, Buf, Telemetry, Matched);
                        if Matched then
                           Any_Updated := True;
                        end if;
                     end;
                  end if;
               end if;
            end;
         end loop;
      end Poll_Feature_Reports;

      procedure Drain_Interrupt_Reports (Any_Updated : out Boolean) is
         Req      : Message;
         Rep      : Message;
         Answered : Boolean;
         Actual   : Natural;
         Matched  : Boolean;
      begin
         Any_Updated := False;
         if Active_Ctrl = 0 or else not Field_Map.Valid or else not ML.Ready (Loan) then
            return;
         end if;
         for Step in 1 .. 16 loop
            Req := NULL_MESSAGE;
            Req.tag := (label => RAW.Op_HID_Power_Poll_Intr, length => 1,
                        protocol => 0, ipc => <>, reserved => 0);
            Req.words (0) := RAW.Max_Intr_Packet_Bytes;
            Rep := NULL_MESSAGE;
            ML.Call_Lending
              (Controllers (Active_Ctrl).Endpoint, Loan, Writable => True,
               Request => Req, Reply => Rep, OK => Answered,
               Deadline => Deadline_After (2_000));
            exit when not Answered or else Rep.tag.label /= RAW.Reply_OK;
            Actual := Natural (Unsigned_64'Min (Rep.words (0), RAW.Max_Intr_Packet_Bytes));
            exit when Actual = 0;
            declare
               Raw_Buf : array (0 .. Actual - 1) of Unsigned_8 with Import, Address => Loan.Base;
               Buf     : UPS.Bytes (0 .. Actual - 1);
            begin
               for B in Buf'Range loop
                  Buf (B) := Raw_Buf (B);
               end loop;
               UPS.Apply_Report (Field_Map, UPS.Report_Input, Buf, Telemetry, Matched);
               if Matched then
                  Any_Updated := True;
               end if;
            end;
            exit when Rep.words (2) = 0;
         end loop;
      end Drain_Interrupt_Reports;

      procedure Reset_Active is
         Empty : PS.Source;
      begin
         Active_Ctrl := 0;
         Active_Gen := 0;
         Active_VID := 0;
         Field_Map := (Valid => False, Has_Report_IDs => False, Field_Count => 0,
                       Fields => [others => <>], Poll_Count => 0, Polls => [others => <>]);
         Telemetry := (others => <>);
         if Published_Valid then
            Published_Valid := False;
            CuBit.Log.Info ("power: usb-ups disconnected");
            Publish_Snapshot (Present => False, Source => Empty, Updated_Ms => 0);
         end if;
      end Reset_Active;

      procedure Scan_Controllers is
         Msg     : Message;
         Tag     : MessageTag;
         Updated : Boolean;
      begin
         Discover_XHCI_Controllers;
         if Controller_Count = 0 then
            return;
         end if;

         if Active_Ctrl /= 0 then
            Msg := NULL_MESSAGE;
            Msg.tag := (label => RAW.Op_HID_Power_Status, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Tag := capCall (Controllers (Active_Ctrl).Endpoint, Msg, Deadline_After (1_000));
            if Ending_Of (Tag) /= Call_Answered
              or else Tag.label /= RAW.Reply_OK
              or else (Msg.words (0) and RAW.Flag_Present) = 0
              or else Msg.words (1) /= Active_Gen
            then
               Reset_Active;
            end if;
         end if;

         if Active_Ctrl /= 0 then
            return;
         end if;

         for I in 1 .. Controller_Count loop
            Attach_Wake_To (I);
            Msg := NULL_MESSAGE;
            Msg.tag := (label => RAW.Op_HID_Power_Status, length => 0,
                        protocol => 0, ipc => <>, reserved => 0);
            Tag := capCall (Controllers (I).Endpoint, Msg, Deadline_After (1_000));
            if Ending_Of (Tag) = Call_Answered
              and then Tag.label = RAW.Reply_OK
              and then (Msg.words (0) and RAW.Flag_Present) /= 0
            then
               declare
                  Gen : constant Unsigned_64 := Msg.words (1);
                  VID : constant Unsigned_16 := RAW.Vendor_ID_Of (Msg.words (2));
                  PID : constant Unsigned_16 := RAW.Product_ID_Of (Msg.words (2));
                  OK  : Boolean := False;
               begin
                  CuBit.Log.Info
                    ("power: usb-ups found HID Power Device id=" & Hex16 (VID) & ":" & Hex16 (PID) &
                     " on xhci #" & U64_Img (Unsigned_64 (I)) & " gen=" & U64_Img (Gen));
                  Active_Ctrl := I;
                  Active_Gen := Gen;
                  Active_VID := VID;
                  Telemetry := (others => <>);
                  Fetch_Report_Descriptor (I, OK);
                  if OK then
                     Poll_Feature_Reports (Updated);
                     Emit_State (Force => True);
                     Next_Poll_Ms := Deadline_Ms
                       (if Telemetry.AC_Present = PS.Clear or else Telemetry.Discharging = PS.Set
                        then Poll_Battery_Ms else Poll_Mains_Ms);
                     return;
                  else
                     Reset_Active;
                  end if;
               end;
            end if;
         end loop;
      end Scan_Controllers;

   begin
      ML.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK then
         CuBit.Log.Warning ("power: usb-ups could not allocate 4 KiB IPC loan buffer");
         return;
      end if;

      if N.Create (N.Own_Process, Wake_Leaf) = N.ABI.Ok then
         N_Res := N.Mint_Waker (Wake_Leaf, Badge => 2, Grant => False, Result => Worker_Wake);
      end if;

      Scan_Controllers;
      Next_Scan_Ms := Deadline_Ms (Scan_Idle_Ms);

      while not Stop_Flag loop
         declare
            Now          : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            Intr_Updated : Boolean := False;
            Feat_Updated : Boolean := False;
            Prev_AC      : constant PS.Flag := Telemetry.AC_Present;
            Next_Wake_Ms : Unsigned_64;
         begin
            if Active_Ctrl /= 0 then
               Drain_Interrupt_Reports (Intr_Updated);
               if Intr_Updated then
                  Emit_State (Force => Telemetry.AC_Present /= Prev_AC);
                  if Telemetry.AC_Present /= Prev_AC then
                     Poll_Feature_Reports (Feat_Updated);
                     if Feat_Updated then
                        Emit_State (Force => True);
                     end if;
                  end if;
               end if;
            end if;

            if Now >= Next_Scan_Ms then
               Scan_Controllers;
               Next_Scan_Ms := Deadline_Ms (Scan_Idle_Ms);
            end if;

            if Active_Ctrl /= 0 and then Now >= Next_Poll_Ms then
               Poll_Feature_Reports (Feat_Updated);
               if Feat_Updated then
                  Emit_State (Force => False);
               end if;
               Next_Poll_Ms := Deadline_Ms
                 (if Telemetry.AC_Present = PS.Clear or else Telemetry.Discharging = PS.Set
                  then Poll_Battery_Ms else Poll_Mains_Ms);
            end if;

            exit when Stop_Flag;

            Next_Wake_Ms :=
              (if Active_Ctrl /= 0 then Unsigned_64'Min (Next_Scan_Ms, Next_Poll_Ms)
               else Next_Scan_Ms);

            if N.Valid (Wake_Leaf) then
               declare
                  Cur_Ms   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
                  Wait_Ms  : constant Unsigned_64 :=
                    (if Next_Wake_Ms > Cur_Ms then Next_Wake_Ms - Cur_Ms else 1);
                  Now_Us   : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
                  Wait_Us  : constant Unsigned_64 := Wait_Ms * 1_000;
                  Limit_Us : constant Unsigned_64 :=
                    (if Now_Us > Unsigned_64'Last - Wait_Us then N.Forever else Now_Us + Wait_Us);
               begin
                  Ignore_U64 := N.Wait (Wake_Leaf, Limit_Us);
               end;
            else
               Ignore_U64 := CuBit.Waits.Sleep_For (250);
            end if;
         end;
      end loop;

      ML.Close (Loan);
      if N.Valid (Wake_Leaf) then
         Ignore_B := N.Close (Wake_Leaf);
      end if;
   end UPS_Watcher;

   procedure Start
     (Devmgr    : CuBit.Handles.Startup.Optional_Endpoint;
      Wake_Main : CuBit.Handles.Notifications.Waker)
   is
      OK : Boolean := False;
   begin
      if Started then
         return;
      end if;
      Devmgr_EP := Devmgr;
      Main_Wake := Wake_Main;
      if not Devmgr_EP.Present then
         CuBit.Log.Info ("power: no devmgr endpoint; USB HID UPS watching disabled");
         return;
      end if;
      Stop_Flag := False;
      CuBit.Threads.Start (UPS_Watcher'Access, 0, OK);
      Started := OK;
      if OK then
         CuBit.Log.Info ("power: watching USB HID Power Devices via xhci.drv");
      else
         CuBit.Log.Warning ("power: could not start USB HID UPS watcher thread");
      end if;
   end Start;

   procedure Stop is
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      Stop_Flag := True;
      if N.Valid (Worker_Wake) then
         Ignore := N.Wake (Worker_Wake);
      end if;
   end Stop;

   procedure Take_Update
     (Changed       : out Boolean;
      Present       : out Boolean;
      Source        : out CuBit.Power_Sources.Source;
      Updated_At_Ms : out Unsigned_64)
   is
      S1, S2 : Unsigned_64;
      P      : Boolean := False;
      Src    : PS.Source;
      Ts     : Unsigned_64 := 0;
   begin
      Changed := False;
      Present := False;
      Source := (others => <>);
      Updated_At_Ms := 0;

      for Try in 1 .. 4 loop
         S1 := Snap_Seq;
         if S1 = Last_Read_Seq then
            return;
         end if;
         if (S1 and 1) = 0 then
            P := Snap_Present;
            Src := Snap_Source;
            Ts := Snap_Updated_Ms;
            S2 := Snap_Seq;
            if S1 = S2 then
               Last_Read_Seq := S2;
               Changed := True;
               Present := P;
               Source := Src;
               Updated_At_Ms := Ts;
               return;
            end if;
         end if;
      end loop;
   end Take_Update;
end Power_USB_UPS;
