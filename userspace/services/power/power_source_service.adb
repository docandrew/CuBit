pragma Ada_2022;
with CuBit.Log;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Notifications;
with CuBit.Introductions;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.Waits;
with Power_ACPI_Facts;
with Power_ACPI_Sources;
with Power_ACPI_Watch;
with Power_Source_Mapping;
with Power_USB_UPS;

package body Power_Source_Service is
   use CuBit.Messages;
   package PS renames CuBit.Power_Sources;
   package AF renames Power_ACPI_Facts;
   package PW renames Power_ACPI_Watch;
   package PM renames Power_Source_Mapping;
   use type PS.Generation, PS.Source_Array, PS.Summary_Mode, PS.Runtime_Kind,
            PS.Source_Kind, PS.Freshness, PW.Step;

   --  Each request to acpi.svc: cached observer pages answer at once; a
   --  Demand read may trigger an EC/AML battery pass (~60ms on laptop ECs).
   ACPI_Read_Budget_Milliseconds   : constant := 500;
   ACPI_Demand_Budget_Milliseconds : constant := 1_000;
   Microseconds_Per_Millisecond    : constant := 1_000;

   --  The startup-table entry acpi.svc's observer endpoint arrives in.
   Observer_Entry : constant String := "acpi-observer";

   --  Named ceiling: the watches kept at once (one per reader).
   Maximum_Watchers : constant := 8;

   type Kept is record
      Present : Boolean := False;
      Handle  : CuBit.Handles.Reply;
      From    : Process_ID := No_Process;
      Id      : Unsigned_64 := 0;
   end record;
   type Kept_Array is array (1 .. Maximum_Watchers) of Kept;
   Watchers : Kept_Array;

   type Waker_Watcher is record
      Present : Boolean := False;
      From    : Process_ID := No_Process;
      Waker   : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;
   end record;
   Waker_Watchers : array (1 .. Maximum_Watchers) of Waker_Watcher;

   procedure Ring_Waker_Watchers is
      package N renames CuBit.Handles.Notifications;
      Status : Unsigned_64;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      for W of Waker_Watchers loop
         if W.Present and then N.Valid (W.Waker) then
            Status := N.Wake (W.Waker);
            if Status /= N.ABI.Signalled then
               Ignore_Close := N.Close (W.Waker);
               W := (others => <>);
            end if;
         end if;
      end loop;
   end Ring_Waker_Watchers;

   ACPI : CuBit.Handles.Startup.Optional_Endpoint;
   --  Written by the introduction thread, then Arrived_Late set and the
   --  main thread woken via Wake_Main: Advance takes the endpoint on main.
   Introduced : CuBit.Handles.Endpoint with Volatile;
   Arrived_Late : Boolean := False with Atomic;
   Wake_Main : CuBit.Handles.Notifications.Waker := CuBit.Handles.Notifications.No_Waker;

   --  Periodic battery fallback interval (for ECs that do not emit Notify
   --  during discharge): every 30 s, bounded by reading_age_ms and >= 5 s.
   Default_ACPI_Poll_Interval_Ms : constant Unsigned_64 := 30_000;
   Min_ACPI_Poll_Interval_Ms     : constant Unsigned_64 := 5_000;

   Age_Us : AF.Word := 0;
   Max_Age_Ms : Unsigned_64 := 60_000;
   ACPI_Poll_Interval_Ms : Unsigned_64 := Default_ACPI_Poll_Interval_Ms;
   ACPI_Last_Read_Ms : Unsigned_64 := 0;
   Current : PS.Generation := PS.No_Generation;
   ACPI_Sources : PS.Source_Array := [others => (others => <>)];
   ACPI_Count : PS.Source_Count := 0;

   UPS_Present        : Boolean := False;
   UPS_Source         : PS.Source;
   UPS_Last_Update_Ms : Unsigned_64 := 0;

   Sources : PS.Source_Array := [others => (others => <>)];
   Count : PS.Source_Count := 0;
   Summary : PS.Summary;

   --  Background watch worker state (written by watcher thread, read on main).
   Watch_Started : Boolean := False;
   Watch_Dirty : Boolean := False with Atomic;
   Watch_Changed_Gen : Unsigned_64 := 0 with Volatile;
   Watch_Changed_Refusals : Natural := 0 with Volatile;
   Watch_First_Refusal : Boolean := False with Atomic;
   Watch_First_Why : PW.Status := PW.Status'First with Volatile;
   Watch_Resync_Notice : Boolean := False with Atomic;
   Watch_Lost_Flag : Boolean := False with Atomic;
   Watch_Lost_Code : Unsigned_64 := 0 with Volatile;
   Watch_Lost_Answered : Boolean := False with Volatile;
   Watch_Lost_Why : PW.Status := PW.Status'First with Volatile;
   --  acpi.svc answered the watch Changed: it serves its sources.
   Serving : Boolean := False;

   --  Requests acpi.svc did not answer during one reading (and first failure's detail).
   Unanswered : Natural := 0;
   First_Fail_Ending : Call_Ending := Call_Answered;
   First_Fail_Label  : Unsigned_32 := 0;
   First_Fail_Length : Unsigned_8  := 0;
   First_Fail_Page   : Unsigned_64 := 0;

   function Image (V : Unsigned_64) return String is
      T : constant String := Unsigned_64'Image (V);
   begin
      return T (T'First + 1 .. T'Last);
   end Image;

   procedure Ask
     (Request : AF.Words; Label : out Unsigned_32; Reply : out AF.Words; Delivered : out Boolean)
   is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      Label := 0;
      Reply := [others => 0];
      Delivered := False;
      if not ACPI.Present then
         return;
      end if;
      Msg.tag := (label => AF.Read_Metrics, length => AF.Request_Words, protocol => 0, ipc => <>, reserved => 0);
      for I in AF.Words'Range loop
         Msg.words (I) := Request (I);
      end loop;
      Tag := capCall (ACPI.Value, Msg, Deadline_After (ACPI_Read_Budget_Milliseconds));
      if Ending_Of (Tag) = Call_Answered and then Tag.length = AF.Request_Words then
         Delivered := True;
         Label := Tag.label;
         for I in AF.Words'Range loop
            Reply (I) := Msg.words (I);
         end loop;
      else
         if Unanswered = 0 then
            First_Fail_Ending := Ending_Of (Tag);
            First_Fail_Label  := Tag.label;
            First_Fail_Length := Tag.length;
            First_Fail_Page   := Request (0);
         end if;
         if Unanswered < Natural'Last then
            Unanswered := Unanswered + 1;
         end if;
      end if;
   end Ask;
   package Reader is new Power_ACPI_Sources (Ask);

   function Quantity_Image (Q : PS.Quantity; Unit : String) return String is
     (if Q.Known then Image (Unsigned_64 (Q.Value)) & " " & Unit else "unknown");

   procedure Log_Source (S : PS.Source) is
   begin
      CuBit.Log.Info
        ("power: source " & PS.Image (S.Name) & " " & PS.Source_Kind'Image (S.Kind) & " " &
         PS.Source_State'Image (S.State) &
         (if PS.Is_Battery (S.Kind) then
            " charge " & (if S.Charge.Known then Image (Unsigned_64 (S.Charge.Value)) & "/1000" else "unknown") &
            " left " & PS.Runtime_Kind'Image (S.Left.Kind) &
            (if S.Left.Kind = PS.Unknown then "" else " " & Image (Unsigned_64 (S.Left.Seconds)) & " s") &
            " energy " & Quantity_Image (S.Energy_Now, "mWh") & " of " & Quantity_Image (S.Energy_Full, "mWh") &
            " rate " & Quantity_Image (S.Rate, "mW") & " low " & PS.Flag'Image (S.Condition.Low)
          elsif S.Kind = PS.UPS then
            " charge " & (if S.Charge.Known then Image (Unsigned_64 (S.Charge.Value)) & "/1000" else "unknown") &
            " left " & PS.Runtime_Kind'Image (S.Left.Kind) &
            (if S.Left.Kind = PS.Unknown then "" else " " & Image (Unsigned_64 (S.Left.Seconds)) & " s") &
            " load " & (if S.Load.Known then Image (Unsigned_64 (S.Load.Value)) & "/1000" else "unknown") &
            " batt " & Quantity_Image (S.Voltage, "mV") &
            " in " & Quantity_Image (S.Input_Voltage, "mV") &
            " low " & PS.Flag'Image (S.Condition.Low)
          else "") &
         " " & PS.Freshness'Image (S.Fresh));
   end Log_Source;

   procedure Log_Summary (Why : String; Requests : Natural) is
   begin
      CuBit.Log.Info
        ("power: sources generation " & Image (Unsigned_64 (Current)) & ":" & Natural'Image (Count) &
         " sources," & Natural'Image (Summary.Batteries) & " batteries, " &
         PS.Source_State'Image (Summary.State) & ", runs on " & PS.Supply'Image (Summary.Runs_On) &
         ", charge " & (if Summary.Charge.Known then Image (Unsigned_64 (Summary.Charge.Value)) & "/1000"
                        else "unknown") &
         ", " & PS.Freshness'Image (Summary.Fresh) & " (" & Why & "," & Natural'Image (Requests) &
         " acpi.svc requests)");
      for I in 1 .. Count loop
         Log_Source (Sources (I));
      end loop;
   end Log_Summary;

   function Summary_Answer (Id : Unsigned_64) return Message is
      Msg : Message := NULL_MESSAGE;
   begin
      Msg.tag := (label => PS.Summary_Label, length => PS.Reply_Words, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (PS.Reply_Request_Word) := Id;
      Msg.words (PS.Generation_Word) := Unsigned_64 (Current);
      Msg.words (PS.Payload_Word) := PS.Summary_A (Summary);
      Msg.words (PS.Payload_Word + 1) := PS.Summary_B (Summary);
      return Msg;
   end Summary_Answer;

   function Refusal_Answer (Id : Unsigned_64; Why : PS.Refusal) return Message is
      Msg : Message := NULL_MESSAGE;
   begin
      Msg.tag := (label => PS.Refused_Label, length => PS.Refusal_Words, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (PS.Reply_Request_Word) := Id;
      Msg.words (PS.Refusal_Word) := PS.Refusal'Enum_Rep (Why);
      return Msg;
   end Refusal_Answer;

   --  Every kept answer of List, with the snapshot now.
   procedure Answer_All (List : in out Kept_Array) is
      Ignore : Boolean;
   begin
      for K of List loop
         if K.Present then
            Ignore := CuBit.Handles.IPC.Answer (K.Handle, Summary_Answer (K.Id));
            K := (others => <>);
         end if;
      end loop;
   end Answer_All;

   --  The snapshot is Next now; the generation moves on when it changed.
   procedure Publish (Next : PS.Source_Array; Next_Count : PS.Source_Count; Why : String; Requests : Natural) is
   begin
      if Next_Count /= Count or else Next /= Sources then
         Sources := Next;
         Count := Next_Count;
         Summary := PM.Summarize (Sources, Count);
         if Current < PS.Generation'Last then
            Current := Current + 1;
         end if;
         Log_Summary (Why, Requests);
         Answer_All (Watchers);
         Ring_Waker_Watchers;
      end if;
   end Publish;

   --  Combine ACPI_Sources and active USB HID UPS source into one snapshot
   --  and publish if anything changed.
   procedure Merge_And_Publish (Why : String; Requests : Natural) is
      Combined : PS.Source_Array := [others => (others => <>)];
      Combined_Count : PS.Source_Count := 0;
   begin
      for I in 1 .. ACPI_Count loop
         Combined_Count := Combined_Count + 1;
         Combined (Combined_Count) := ACPI_Sources (I);
      end loop;
      if UPS_Present and then Combined_Count < PS.Maximum_Sources then
         Combined_Count := Combined_Count + 1;
         Combined (Combined_Count) := UPS_Source;
      end if;
      Publish (Combined, Combined_Count, Why, Requests);
   end Merge_And_Publish;

   --  One reading (after the demand read): acpi.svc answers each page at
   --  once. One it did not answer in full keeps the snapshot, marked Stale.
   procedure Read_Sources (Why : String) is
      Reading : Reader.Reading;
   begin
      Unanswered := 0;
      --  While the watch is live, the adapter's state is acpi.svc's copy
      --  as its last Notify left it: current, whatever its age.
      Reader.Read (Age_Us, Reading, AC_Maximum_Age => (if Serving then AF.Any_Age else 0));
      ACPI_Last_Read_Ms := CuBit.Monotonic.Milliseconds;
      if Unanswered = 0 then
         ACPI_Sources := Reading.Sources;
         ACPI_Count := Reading.Count;
         Merge_And_Publish (Why, Reading.Requests);
      else
         CuBit.Log.Warning ("power: acpi.svc did not answer" & Natural'Image (Unanswered) &
                            " of its sources' requests (first: " & Call_Ending'Image (First_Fail_Ending) &
                            " page=" & Image (First_Fail_Page) &
                            " label=" & Image (Unsigned_64 (First_Fail_Label)) &
                            " len=" & Image (Unsigned_64 (First_Fail_Length)) &
                            "); the last reading is kept, as Stale");
         ACPI_Sources := PM.Aged (ACPI_Sources);
         Merge_And_Publish (Why & ", incomplete", Reading.Requests);
      end if;
   end Read_Sources;

   --  acpi.svc no longer serves its sources: what was read stays, Stale.
   procedure Lose_Sources (Why : String) is
   begin
      Serving := False;
      CuBit.Log.Warning ("power: acpi.svc's power-source watch ended (" & Why &
                         "); the last reading is kept, as Stale");
      ACPI_Sources := PM.Aged (ACPI_Sources);
      Merge_And_Publish ("watch ended", 0);
   end Lose_Sources;

   --  Synchronous demand read (acpi.svc's battery inventory within Max_Age_Us).
   procedure Demand (Max_Age_Us : AF.Word := Age_Us) is
      Msg : Message := NULL_MESSAGE;
      Words : constant AF.Words := AF.Inventory_Request (Max_Age_Us);
      Tag : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if ACPI.Present then
         Msg.tag := (label => AF.Read_Metrics, length => AF.Request_Words, protocol => 0, ipc => <>,
                     reserved => 0);
         for I in AF.Words'Range loop
            Msg.words (I) := Words (I);
         end loop;
         Tag := capCall (ACPI.Value, Msg, Deadline_After (ACPI_Demand_Budget_Milliseconds));
      end if;
   end Demand;

   procedure Wake_Main_Thread is
      package N renames CuBit.Handles.Notifications;
      Ignore : Unsigned_64;
      pragma Unreferenced (Ignore);
   begin
      if N.Valid (Wake_Main) then
         Ignore := N.Wake (Wake_Main);
      end if;
   end Wake_Main_Thread;

   --  Dedicated watcher thread: registers a notification waker with acpi.svc's
   --  power-source watch and sleeps on its own notification (never holding a
   --  parked synchronous Call); wakes main on each generation change.
   procedure Source_Watcher (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      package HIPC renames CuBit.Handles.IPC;
      package N renames CuBit.Handles.Notifications;
      use type N.ABI.Outcome;
      Watch_Id : Unsigned_64 := 1;
      Seen_Local : PW.Generation := 0;
      Refusals_Local : Natural := 0;
      Msg : Message;
      Tag : MessageTag;
      Words : PW.Words;
      Next : PW.Step;
      New_Seen : PW.Generation;
      Why : PW.Status;
      Answered : Boolean;
      Leaf : N.Waitable := N.No_Waitable;
      Waker : N.Waker := N.No_Waker;
      Call_Res : HIPC.Call_Result;
      Used_Waker : Boolean := False;
      Peer_Accepts_Waker : Boolean := True;
      Ignore : Unsigned_64;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore, Ignore_Close);
   begin
      if N.Create (N.Own_Process, Leaf) /= N.ABI.Ok then
         Leaf := N.No_Waitable;
      end if;
      loop
         if Watch_Id = Unsigned_64'Last then
            Watch_Lost_Answered := False;
            Watch_Lost_Code := 0;
            Watch_Lost_Flag := True;
            Wake_Main_Thread;
            if N.Valid (Leaf) then
               Ignore_Close := N.Close (Leaf);
            end if;
            return;
         end if;
         Words := PW.Request (Watch_Id, Seen_Local);
         Msg := NULL_MESSAGE;
         Msg.tag := (label => PW.Watch_Label, length => PW.Request_Words,
                     protocol => 0, ipc => <>, reserved => 0);
         for I in PW.Words'Range loop
            Msg.words (I) := Words (I);
         end loop;
         Used_Waker := False;
         if Peer_Accepts_Waker and then N.Valid (Leaf)
           and then N.Mint_Waker (Leaf, Badge => 1, Grant => False, Result => Waker) = N.ABI.Ok
         then
            Call_Res := HIPC.Call_With (ACPI.Value, Msg, Wait_Forever,
                                        [1 => HIPC.Moved (Waker)], Capacity => 0);
            if not Call_Res.Sent_Taken then
               Ignore_Close := N.Close (Waker);
            end if;
            if Ending_Of (Call_Res.Tag) /= Call_Answered and then not Call_Res.Sent_Taken then
               Peer_Accepts_Waker := False;
               Msg := NULL_MESSAGE;
               Msg.tag := (label => PW.Watch_Label, length => PW.Request_Words,
                           protocol => 0, ipc => <>, reserved => 0);
               for I in PW.Words'Range loop
                  Msg.words (I) := Words (I);
               end loop;
               Tag := capCall (ACPI.Value, Msg, Wait_Forever);
            else
               Tag := Call_Res.Tag;
               Used_Waker := Call_Res.Sent_Taken;
            end if;
         else
            Tag := capCall (ACPI.Value, Msg, Wait_Forever);
         end if;
         if Ending_Of (Tag) /= Call_Answered then
            Watch_Lost_Answered := False;
            Watch_Lost_Code := Unsigned_64 (Call_Ending'Enum_Rep (Ending_Of (Tag)));
            Watch_Lost_Flag := True;
            Wake_Main_Thread;
            if N.Valid (Leaf) then
               Ignore_Close := N.Close (Leaf);
            end if;
            return;
         end if;
         declare
            Reply : constant PW.Words := [for I in PW.Words'Range => Msg.words (I)];
         begin
            PW.Decide (Msg.tag.label, Natural (Msg.tag.length), Reply, Watch_Id, Seen_Local,
                       Next, New_Seen, Why, Answered);
         end;
         Watch_Id := Watch_Id + 1;
         case Next is
            when PW.Read_Then_Watch =>
               Seen_Local := New_Seen;
               Watch_Changed_Gen := New_Seen;
               Watch_Changed_Refusals := Refusals_Local;
               Refusals_Local := 0;
               Watch_Dirty := True;
               Wake_Main_Thread;
            when PW.Watch_Again =>
               if Used_Waker then
                  loop
                     declare
                        Liveness_Us : constant Unsigned_64 := 5_000_000;
                        Now_Us      : constant Unsigned_64 := CuBit.Monotonic.Microseconds;
                        Limit_Us    : constant Unsigned_64 :=
                          (if Now_Us > Unsigned_64'Last - Liveness_Us then N.Forever
                           else Now_Us + Liveness_Us);
                        Bits        : constant Unsigned_64 := N.Wait (Leaf, Limit_Us);
                     begin
                        exit when Bits /= 0;
                        if not HIPC.Describe (ACPI.Value).Current then
                           Watch_Lost_Answered := False;
                           Watch_Lost_Code := Unsigned_64 (Call_Ending'Enum_Rep (Call_Ended));
                           Watch_Lost_Flag := True;
                           Wake_Main_Thread;
                           if N.Valid (Leaf) then
                              Ignore_Close := N.Close (Leaf);
                           end if;
                           return;
                        end if;
                     end;
                  end loop;
               end if;
            when PW.Retry_Later =>
               if Refusals_Local = 0 then
                  Watch_First_Why := Why;
                  Watch_First_Refusal := True;
                  Wake_Main_Thread;
               end if;
               if Refusals_Local < Natural'Last then
                  Refusals_Local := Refusals_Local + 1;
               end if;
               Ignore := CuBit.Waits.Sleep_For (PW.Unavailable_Retry_Milliseconds);
            when PW.Resynchronize =>
               Seen_Local := New_Seen;
               Watch_Resync_Notice := True;
               Wake_Main_Thread;
            when PW.Give_Up =>
               Watch_Lost_Answered := Answered;
               Watch_Lost_Why := Why;
               Watch_Lost_Code := Unsigned_64 (Msg.tag.label);
               Watch_Lost_Flag := True;
               Wake_Main_Thread;
               if N.Valid (Leaf) then
                  Ignore_Close := N.Close (Leaf);
               end if;
               return;
         end case;
      end loop;
   end Source_Watcher;

   procedure Start_Watcher is
      Started : Boolean;
   begin
      if not ACPI.Present or else Watch_Started then
         return;
      end if;
      CuBit.Threads.Start (Source_Watcher'Access, 0, Started);
      Watch_Started := Started;
      if not Started then
         CuBit.Log.Warning ("power: could not start acpi.svc power-source watcher thread");
      end if;
   end Start_Watcher;

   function Current_Generation return PS.Generation is (Current);
   function Current_Summary return PS.Summary is (Summary);

   function Next_Due return Unsigned_64 is
      Due : Unsigned_64 := 0;
      procedure Consider (T : Unsigned_64) is
      begin
         if T /= 0 and then (Due = 0 or else T < Due) then
            Due := T;
         end if;
      end Consider;
   begin
      if Serving and then ACPI.Present and then Summary.Batteries > 0
        and then ACPI_Last_Read_Ms /= 0
      then
         Consider
           (if ACPI_Last_Read_Ms > Unsigned_64'Last - ACPI_Poll_Interval_Ms
            then Unsigned_64'Last
            else ACPI_Last_Read_Ms + ACPI_Poll_Interval_Ms);
      end if;
      if UPS_Present and then UPS_Source.Fresh = PS.Fresh then
         Consider
           (if UPS_Last_Update_Ms > Unsigned_64'Last - Max_Age_Ms
            then Unsigned_64'Last
            else UPS_Last_Update_Ms + Max_Age_Ms);
      end if;
      return Due;
   end Next_Due;

   procedure Advance (Now : Unsigned_64) is
      UPS_Changed : Boolean := False;
      New_Present : Boolean := False;
      New_Source  : PS.Source;
      New_Ts      : Unsigned_64 := 0;
   begin
      if Arrived_Late and then not ACPI.Present then
         ACPI := (Present => True, Value => Introduced);
         CuBit.Log.Info ("power: introduced to acpi.svc's observer endpoint");
         Start_Watcher;
      end if;
      if Watch_First_Refusal then
         Watch_First_Refusal := False;
         CuBit.Log.Info ("power: acpi.svc does not take the power-source watch yet (" &
                         PW.Name (Watch_First_Why) & "); watching again every" &
                         Unsigned_64'Image (PW.Unavailable_Retry_Milliseconds) & " ms until it does");
      end if;
      if Watch_Resync_Notice then
         Watch_Resync_Notice := False;
         CuBit.Log.Info ("power: acpi.svc's watch generation is behind the one seen (a new acpi.svc); " &
                         "watching from its start");
      end if;
      if Watch_Dirty then
         Watch_Dirty := False;
         if not Serving then
            CuBit.Log.Info ("power: acpi.svc serves its power sources (watch generation " &
                            Image (Watch_Changed_Gen) & ", after" &
                            Natural'Image (Watch_Changed_Refusals) & " refusals)");
         end if;
         Serving := True;
         Demand;
         Read_Sources ("watched");
      elsif Serving and then ACPI.Present and then Summary.Batteries > 0
        and then ACPI_Last_Read_Ms /= 0
        and then Now >= ACPI_Last_Read_Ms
        and then Now - ACPI_Last_Read_Ms >= ACPI_Poll_Interval_Ms
      then
         Demand (AF.Word'Min (Age_Us, (ACPI_Poll_Interval_Ms / 2) * Microseconds_Per_Millisecond));
         Read_Sources ("periodic");
      end if;
      if Watch_Lost_Flag then
         Watch_Lost_Flag := False;
         Lose_Sources (if Watch_Lost_Answered then PW.Name (Watch_Lost_Why)
                       else "not delivered, status " & Image (Watch_Lost_Code));
      end if;
      Power_USB_UPS.Take_Update (UPS_Changed, New_Present, New_Source, New_Ts);
      if UPS_Changed then
         UPS_Present := New_Present;
         UPS_Source := New_Source;
         UPS_Last_Update_Ms := New_Ts;
         Merge_And_Publish ((if New_Present then "usb-ups" else "usb-ups detached"), 0);
      elsif UPS_Present
        and then UPS_Source.Fresh = PS.Fresh
        and then Now >= UPS_Last_Update_Ms
        and then Now - UPS_Last_Update_Ms >= Max_Age_Ms
      then
         UPS_Source.Fresh := PS.Stale;
         Merge_And_Publish ("usb-ups stale", 0);
      end if;
   end Advance;

   --  On the introduction thread: keep the endpoint and wake the main
   --  thread, which takes it (Advance). Nothing else is touched here.
   procedure Arrived (Value : CuBit.Handles.Endpoint) is
   begin
      Introduced := Value;
      Arrived_Late := True;
      Wake_Main_Thread;
   end Arrived;

   procedure Start
     (Observer       : CuBit.Handles.Startup.Optional_Endpoint;
      Devmgr         : CuBit.Handles.Startup.Optional_Endpoint;
      Maximum_Age_Ms : Unsigned_64)
   is
      package N renames CuBit.Handles.Notifications;
      Waits : Boolean := False;
      Outcome : N.ABI.Outcome;
      pragma Unreferenced (Outcome);
   begin
      ACPI := Observer;
      Max_Age_Ms := (if Maximum_Age_Ms > 0 then Maximum_Age_Ms else 60_000);
      ACPI_Poll_Interval_Ms :=
        Unsigned_64'Max (Min_ACPI_Poll_Interval_Ms,
                         Unsigned_64'Min (Max_Age_Ms, Default_ACPI_Poll_Interval_Ms));
      ACPI_Last_Read_Ms := 0;
      Age_Us := AF.Word'Min (AF.Any_Age, Maximum_Age_Ms * Microseconds_Per_Millisecond);
      Outcome := N.Mint_Thread_Waker (N.Self_Root_Badge, Grant => False, Result => Wake_Main);
      --  The snapshot before anything is read: no sources yet.
      Current := 1;
      Summary := PM.Summarize (Sources, Count);
      if ACPI.Present then
         CuBit.Log.Info ("power: watching acpi.svc's power sources (no sources until it serves them)");
         Start_Watcher;
      else
         CuBit.Introductions.In_Background (Observer_Entry, Arrived'Access, Waits);
         CuBit.Log.Info (if Waits then "power: acpi.svc is not running yet: its power sources are watched " &
                                       "when procmgr introduces it"
                         else "power: no acpi.svc observer endpoint: no ACPI power sources");
      end if;
      Power_USB_UPS.Start (Devmgr, Wake_Main);
   end Start;

   procedure Stop is
   begin
      Power_USB_UPS.Stop;
   end Stop;

   function Handles (Label : Unsigned_32) return Boolean is
     (Label in PS.Summary_Label | PS.Source_Label);

   procedure Watch (From : Process_ID; Request : Message; Id, Seen_By_Reader : Unsigned_64) is
      package HIPC renames CuBit.Handles.IPC;
      package N renames CuBit.Handles.Notifications;
      Free : Natural := 0;
      Ignore : Unsigned_64;
      Ignore_Answer : Boolean;
      Ignore_Close : Boolean;
      pragma Unreferenced (Ignore_Close);
   begin
      if HIPC.Offers (Request) then
         declare
            Taken : constant HIPC.Received_Handles := HIPC.Take_Offered (From, 1);
            Accepted : HIPC.Accepted_Waker;
            Registered : Boolean := False;
            Full : Boolean := False;
            Ignore_C : HIPC.Close_Result;
            pragma Unreferenced (Ignore_C);
         begin
            if Taken.Count = 1 then
               Accepted := HIPC.Accept_Waker (HIPC.Carried_At (Taken, 1));
               if Accepted.OK then
                  for I in Waker_Watchers'Range loop
                     if Waker_Watchers (I).Present and then Waker_Watchers (I).From = From then
                        if N.Valid (Waker_Watchers (I).Waker) then
                           Ignore_Close := N.Close (Waker_Watchers (I).Waker);
                        end if;
                        Waker_Watchers (I).Waker := Accepted.Value;
                        Free := I;
                        Registered := True;
                        exit;
                     elsif not Waker_Watchers (I).Present and then Free = 0 then
                        Free := I;
                     end if;
                  end loop;
                  if not Registered and then Free /= 0 then
                     Waker_Watchers (Free) := (Present => True, From => From, Waker => Accepted.Value);
                     Registered := True;
                  elsif not Registered then
                     Ignore_Close := N.Close (Accepted.Value);
                     Full := True;
                  end if;
               else
                  Ignore_C := HIPC.Close (HIPC.Carried_At (Taken, 1));
               end if;
            else
               for K in 1 .. Taken.Count loop
                  Ignore_C := HIPC.Close (HIPC.Carried_At (Taken, K));
               end loop;
            end if;
            if Registered then
               --  Supersede any prior legacy parked watch from this same client.
               for I in Watchers'Range loop
                  if Watchers (I).Present and then Watchers (I).From = From then
                     Ignore_Answer :=
                       CuBit.Handles.IPC.Answer (Watchers (I).Handle, Refusal_Answer (Watchers (I).Id, PS.Superseded));
                     Watchers (I) := (others => <>);
                  end if;
               end loop;
               Ignore := reply (From, Summary_Answer (Id));
            elsif Full then
               Ignore := reply (From, Refusal_Answer (Id, PS.No_Room));
            else
               Ignore := reply (From, Refusal_Answer (Id, PS.Malformed));
            end if;
         end;
         return;
      end if;
      for I in Watchers'Range loop
         if Watchers (I).Present and then Watchers (I).From = From then
            --  One watch per reader: the newer one takes its place.
            Ignore_Answer := CuBit.Handles.IPC.Answer (Watchers (I).Handle, Refusal_Answer (Watchers (I).Id, PS.Superseded));
            Watchers (I) := (others => <>);
         end if;
         if not Watchers (I).Present and then Free = 0 then
            Free := I;
         end if;
      end loop;
      if Seen_By_Reader /= Unsigned_64 (Current) then
         Ignore := reply (From, Summary_Answer (Id));
         return;
      end if;
      if Free = 0 then
         Ignore := reply (From, Refusal_Answer (Id, PS.No_Room));
         return;
      end if;
      declare
         Saved : constant CuBit.Handles.IPC.Saved_Reply := CuBit.Handles.IPC.Save_Reply;
      begin
         if Saved.Saved then
            Watchers (Free) := (Present => True, Handle => Saved.Handle, From => From, Id => Id);
         else
            Ignore := reply (From, Refusal_Answer (Id, PS.No_Room));
         end if;
      end;
   end Watch;

   --  Read_Now: while acpi.svc serves its sources, perform one synchronous
   --  demand read and snapshot refresh, then reply immediately.
   procedure Read_Now (From : Process_ID; Id : Unsigned_64) is
      Ignore : Unsigned_64;
   begin
      if Serving and then ACPI.Present then
         Demand;
         Read_Sources ("read");
      end if;
      Ignore := reply (From, Summary_Answer (Id));
   end Read_Now;

   procedure Serve (From : Process_ID; Request : Message) is
      Id : constant Unsigned_64 := Request.words (PS.Request_Word);
      Ignore : Unsigned_64;
      Msg : Message := NULL_MESSAGE;
   begin
      if not PS.Is_Observer (Request.authorityTag) then
         Ignore := reply (From, Refusal_Answer (Id, PS.Not_Approved));
         return;
      end if;
      if Request.tag.label = PS.Summary_Label then
         if Request.tag.length /= PS.Summary_Request_Words or else Id = 0
           or else not PS.Valid_Mode (Request.words (PS.Mode_Word))
         then
            Ignore := reply (From, Refusal_Answer (Id, PS.Malformed));
         elsif PS.To_Mode (Request.words (PS.Mode_Word)) = PS.Read_Now then
            Read_Now (From, Id);
         else
            Watch (From, Request, Id, Request.words (PS.Seen_Word));
         end if;
         return;
      end if;
      --  A page of one source.
      if Request.tag.length /= PS.Source_Request_Words or else Id = 0
        or else not PS.Valid_Page (Request.words (PS.Page_Word))
      then
         Ignore := reply (From, Refusal_Answer (Id, PS.Malformed));
      elsif Request.words (PS.Expected_Word) /= Unsigned_64 (Current) then
         Ignore := reply (From, Refusal_Answer (Id, PS.Stale_Generation));
      elsif Request.words (PS.Index_Word) not in 1 .. Unsigned_64 (Count) then
         Ignore := reply (From, Refusal_Answer (Id, PS.No_Such_Source));
      else
         declare
            Data : constant PS.Payload :=
              PS.Page_Words (Sources (PS.Source_Index (Request.words (PS.Index_Word))),
                             PS.To_Page (Request.words (PS.Page_Word)));
         begin
            Msg.tag := (label => PS.Source_Label, length => PS.Reply_Words, protocol => 0, ipc => <>,
                        reserved => 0);
            Msg.words (PS.Reply_Request_Word) := Id;
            Msg.words (PS.Generation_Word) := Unsigned_64 (Current);
            Msg.words (PS.Payload_Word) := Data (0);
            Msg.words (PS.Payload_Word + 1) := Data (1);
            Ignore := reply (From, Msg);
         end;
      end if;
   end Serve;
end Power_Source_Service;
