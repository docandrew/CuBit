------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.CPU_Power;
with CuBit.Deadlines;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Power_Sources;
with CuBit.Secrets_Protocol;
with CuBit.Snapshot_Client;
with CuBit.TLS_Protocol;
with CuBit.UI.Async_Worker;

package body Settings_Worker is
   use ASCII;
   package M  renames Settings_Model;
   package CP renames CuBit.CPU_Power;
   package PS renames CuBit.Power_Sources;
   package SP renames CuBit.Secrets_Protocol;
   package SC renames CuBit.Snapshot_Client;
   use type CuBit.Handles.Endpoint, CP.Reply_Status, PS.Supply;

   TLS_Endpoint        : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Power_Prof_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Power_Src_Endpoint  : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Secrets_Endpoint    : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;

   Next_Power_Req_Id   : Unsigned_64 := 1;

   DATA_BUF_PAGES : constant := 2; -- 8 KiB bounded TLS loan buffer
   DATA_BUF_SIZE  : constant := DATA_BUF_PAGES * 4096;
   GEOIP_TIMEOUT  : constant := 2_500;
   CLOSE_TIMEOUT  : constant := 250;

   function To_UI_Profile (P : CP.CPU_Profile) return M.Power_Profile is
     (case P is
        when CP.ABI.Efficiency  => M.Profile_Efficiency,
        when CP.ABI.Balanced    => M.Profile_Balanced,
        when CP.ABI.Performance => M.Profile_Performance);

   function To_ABI_Profile (P : M.Power_Profile) return CP.CPU_Profile is
     (case P is
        when M.Profile_Efficiency  => CP.ABI.Efficiency,
        when M.Profile_Balanced    => CP.ABI.Balanced,
        when M.Profile_Performance => CP.ABI.Performance);

   procedure Run_Detect_GeoIP (Res : out Job_Result) is
      Host     : constant String := "get.geojs.io";
      Scheme   : constant String := Host & ":443";
      HTTP_Req : constant String :=
        "GET /v1/ip/geo.json HTTP/1.1" & CR & LF
        & "Host: " & Host & CR & LF
        & "User-Agent: CuBit-Settings/1.0" & CR & LF
        & "Accept: application/json" & CR & LF
        & "Connection: close" & CR & LF & CR & LF;
      Transfer : CuBit.Memory_Loans.Buffer;
      Loan_OK  : Boolean := False;
      Msg      : Message;
      Tag      : MessageTag;
      Chan     : Unsigned_64 := 0;
      Resp     : String (1 .. 4096) := [others => ' '];
      Resp_Len : Natural := 0;
      Deadline : constant Unsigned_64 :=
        CuBit.Deadlines.Kernel_Word
          (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + GEOIP_TIMEOUT));
   begin
      Res := (Kind => Job_Detect_GeoIP, others => <>);
      if not CuBit.Handles.Valid (TLS_Endpoint) then
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (DATA_BUF_PAGES, Transfer, Loan_OK);
      if not Loan_OK then
         return;
      end if;

      --  1. Open TLS channel to get.geojs.io:443
      declare
         Bytes : array (0 .. Scheme'Length - 1) of Unsigned_8
           with Import, Address => Transfer.Base;
      begin
         for I in 0 .. Scheme'Length - 1 loop
            Bytes (I) := Unsigned_8 (Character'Pos (Scheme (Scheme'First + I)));
         end loop;
      end;

      Msg := NULL_MESSAGE;
      Msg.tag := (label => CuBit.TLS_Protocol.Open_Operation,
                  length => Unsigned_8 (Scheme'Length),
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := 0;
      Msg.words (1) := Unsigned_64 (DATA_BUF_SIZE);
      Msg.words (3) := 0;
      Tag := CuBit.Memory_Loans.Call_Lending
        (TLS_Endpoint, Msg, Transfer, Writable => True, Deadline => Deadline);
      if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
         CuBit.Memory_Loans.Close (Transfer);
         return;
      end if;
      Chan := Msg.words (0);

      --  2. Write HTTPS GET request
      declare
         Bytes : array (0 .. HTTP_Req'Length - 1) of Unsigned_8
           with Import, Address => Transfer.Base;
      begin
         for I in 0 .. HTTP_Req'Length - 1 loop
            Bytes (I) := Unsigned_8 (Character'Pos (HTTP_Req (HTTP_Req'First + I)));
         end loop;
      end;

      Msg := NULL_MESSAGE;
      Msg.tag := (label => CuBit.TLS_Protocol.Write_Operation,
                  length => 3, protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Chan;
      Msg.words (1) := 0;
      Msg.words (2) := Unsigned_64 (HTTP_Req'Length);
      Tag := capCall (TLS_Endpoint, Msg, Deadline);
      if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
         goto Close_Channel;
      end if;

      --  3. Read bounded HTTP response
      loop
         exit when Resp_Len >= Resp'Length;
         Msg := NULL_MESSAGE;
         Msg.tag := (label => CuBit.TLS_Protocol.Read_Operation,
                     length => 3, protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Chan;
         Msg.words (1) := 0;
         Msg.words (2) := Unsigned_64 (Natural'Min (DATA_BUF_SIZE, Resp'Length - Resp_Len));
         Tag := capCall (TLS_Endpoint, Msg, Deadline);
         exit when Tag.label = CuBit.TLS_Protocol.Reply_EOF
           or else Tag.label /= CuBit.TLS_Protocol.Reply_OK;
         declare
            Got : constant Natural :=
              Natural (Unsigned_64'Min (Unsigned_64 (Resp'Length - Resp_Len), Msg.words (0)));
            Bytes : array (0 .. DATA_BUF_SIZE - 1) of Unsigned_8
              with Import, Address => Transfer.Base;
         begin
            exit when Got = 0;
            for I in 0 .. Got - 1 loop
               Resp_Len := Resp_Len + 1;
               Resp (Resp_Len) := Character'Val (Bytes (I));
            end loop;
         end;
      end loop;

      M.Parse_GeoIP_HTTP_Response (Resp (1 .. Resp_Len), Res.Geo_Loc, Res.OK);

   <<Close_Channel>>
      declare
         Close_Deadline : constant Unsigned_64 :=
           CuBit.Deadlines.Kernel_Word
             (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + CLOSE_TIMEOUT));
         Close_Tag : MessageTag;
      begin
         Msg := NULL_MESSAGE;
         Msg.tag := (label => CuBit.TLS_Protocol.Shut_Operation,
                     length => 1, protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Chan;
         Close_Tag := capCall (TLS_Endpoint, Msg, Close_Deadline);
         pragma Unreferenced (Close_Tag);
      end;
      CuBit.Memory_Loans.Close (Transfer);
   end Run_Detect_GeoIP;

   function Query_Power_Summary return M.Short_Line is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Sum : PS.Summary;
   begin
      if not CuBit.Handles.Valid (Power_Src_Endpoint) then
         return M.Make_Line ("");
      end if;
      Msg.tag := (label => PS.Summary_Label, length => PS.Summary_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (PS.Request_Word) := 1;
      Msg.words (PS.Seen_Word) := 0;
      Msg.words (PS.Mode_Word) := PS.Summary_Mode'Enum_Rep (PS.Read_Now);
      Tag := capCall (Power_Src_Endpoint, Msg, Deadline_After (500));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= PS.Summary_Label
        or else Tag.length /= PS.Reply_Words
        or else not PS.Valid_Summary (Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1))
      then
         return M.Make_Line ("");
      end if;
      Sum := PS.To_Summary (Msg.words (PS.Payload_Word), Msg.words (PS.Payload_Word + 1));
      if Sum.Sources = 0 then
         return M.Make_Line ("AC / Desktop Power");
      end if;
      case Sum.Runs_On is
         when PS.Mains =>
            return M.Make_Line ("On AC Power");
         when PS.Battery =>
            return M.Make_Line ("On Battery");
         when PS.Unknown =>
            return M.Make_Line ("Power sources detected");
      end case;
   end Query_Power_Summary;

   procedure Run_Refresh_Power (Res : out Job_Result) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
   begin
      Res := (Kind => Job_Refresh_Power, others => <>);
      Res.Power.Source_Summary := Query_Power_Summary;
      if not CuBit.Handles.Valid (Power_Prof_Endpoint) then
         return;
      end if;
      Msg.tag := (label => CP.Get_Performance_Label, length => CP.Get_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := capCall (Power_Prof_Endpoint, Msg, Deadline_After (CP.Call_Budget_Milliseconds));
      if Ending_Of (Tag) /= Call_Answered
        or else Tag.label /= CP.Get_Performance_Label
        or else Tag.length /= CP.Get_Reply_Words
        or else not CP.ABI.Valid_Flags_Word (Msg.words (CP.ABI.Perf_Flags_Word))
      then
         return;
      end if;
      declare
         Perf : constant CP.CPU_Performance_Info :=
           CP.ABI.Unpack_Performance
             (Msg.words (CP.ABI.Perf_Flags_Word),
              Msg.words (CP.ABI.Perf_Frequencies_Word),
              Msg.words (CP.ABI.Perf_Caps_Word),
              Msg.words (CP.ABI.Perf_Request_Word));
      begin
         Res.OK := True;
         Res.Power :=
           (Available       => True,
            HWP_Supported   => Perf.HWP_Supported,
            HWP_Active      => Perf.HWP_Active,
            Turbo_Supported => Perf.Turbo_Supported,
            Turbo_Enabled   => Perf.Turbo_Enabled,
            Active_Profile  => To_UI_Profile (Perf.Profile),
            Min_MHz         => Natural (Perf.Min_MHz),
            Base_MHz        => Natural (Perf.Base_MHz),
            Max_MHz         => Natural (Perf.Max_MHz),
            Effective_MHz   => Natural (Perf.Effective_MHz),
            Online_CPUs     => Natural (Perf.Online_CPUs),
            Source_Summary  => Res.Power.Source_Summary);
         Res.Profile := Res.Power.Active_Profile;
      end;
   end Run_Refresh_Power;

   procedure Run_Set_Power_Profile (Prof : M.Power_Profile; Res : out Job_Result) is
      Msg : Message := NULL_MESSAGE;
      Tag : MessageTag;
      Id  : constant Unsigned_64 := Next_Power_Req_Id;
   begin
      Res := (Kind => Job_Set_Power_Profile, Profile => Prof, others => <>);
      if not CuBit.Handles.Valid (Power_Prof_Endpoint) then
         Res.Message := M.Make_Line ("Saved profile to Config (power.svc unavailable)");
         return;
      end if;
      Next_Power_Req_Id := Next_Power_Req_Id + 1;
      Msg.tag := (label => CP.Set_Profile_Label, length => CP.Set_Request_Words,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (CP.Request_Word) := Id;
      Msg.words (CP.Profile_Word) := CP.ABI.Profile_Word (To_ABI_Profile (Prof));
      Tag := capCall (Power_Prof_Endpoint, Msg, Deadline_After (CP.Call_Budget_Milliseconds));
      if Ending_Of (Tag) = Call_Answered
        and then Tag.label = CP.Set_Profile_Label
        and then Tag.length = CP.Set_Reply_Words
        and then Msg.words (CP.Reply_Request_Word) = Id
        and then CP.Valid_Reply_Status (Msg.words (CP.Reply_Status_Word))
        and then CP.To_Reply_Status (Msg.words (CP.Reply_Status_Word)) = CP.Applied
      then
         Res.OK := True;
         Res.Message := M.Make_Line ("Applied " & M.Profile_Label (Prof) & " CPU profile");
      else
         Res.Message := M.Make_Line ("Saved profile to Config (hardware HWP unavailable)");
      end if;
      --  Piggyback fresh telemetry
      declare
         Tel : Job_Result;
      begin
         Run_Refresh_Power (Tel);
         Res.Power := Tel.Power;
      end;
   end Run_Set_Power_Profile;

   procedure Query_Builder_Status (Res : in out Job_Result) is
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
   begin
      Res.Builder_Avail := CuBit.Handles.Valid (Secrets_Endpoint);
      Res.Builder_Ready := False;
      if not Res.Builder_Avail then
         Res.Message := M.Make_Line ("secrets.svc unavailable on this profile");
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Res.Message := M.Make_Line ("Could not allocate secrets buffer");
         return;
      end if;
      Msg.tag := (label => SP.Get_Builder_Certs_Operation, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0, 0, 0, 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (Secrets_Endpoint, Msg, Buf, Writable => True, Deadline => Deadline_After (1_500));
      CuBit.Memory_Loans.Close (Buf);
      if Tag.label = SP.Reply_OK then
         Res.Builder_Ready := True;
         Res.Message := M.Make_Line ("Active local builder key sealed in secrets.svc");
      elsif Tag.label = SP.Reply_Error
        and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Not_Stored))
      then
         Res.Message := M.Make_Line ("No local builder key yet (click Init Builder Key)");
      elsif Tag.label = SP.Reply_Error
        and then Msg.words (0) = Unsigned_64 (SP.Refusal'Enum_Rep (SP.Vault_Locked))
      then
         Res.Message := M.Make_Line ("Vault locked: unlock secrets.svc first");
      else
         Res.Message := M.Make_Line ("Builder key status unavailable");
      end if;
   end Query_Builder_Status;

   procedure Run_Refresh_System (Res : out Job_Result) is
      Cur : Unsigned_64 := 0;
      Len : Natural := 0;
      OK  : Boolean := False;
   begin
      Res := (Kind => Job_Refresh_System, others => <>);
      Res.Snap_Available := SC.Has_Observer;
      Res.Snap_Control := SC.Has_Control;
      if Res.Snap_Available then
         SC.List (Res.Snap_Text, Len, Cur, OK);
         if OK then
            Res.OK := True;
            Res.Snap_Text_Len := Natural'Min (Len, Max_List_Text);
            Res.Snap_Current := Natural (Unsigned_64'Min (Cur, Unsigned_64 (Natural'Last)));
         end if;
      end if;
      Query_Builder_Status (Res);
   end Run_Refresh_System;

   procedure Run_Init_Builder_Key (Res : out Job_Result) is
      Buf  : CuBit.Memory_Loans.Buffer;
      Lent : Boolean := False;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
      Name : constant String := "local-builder";
   begin
      Res := (Kind => Job_Init_Builder_Key, others => <>);
      Res.Builder_Avail := CuBit.Handles.Valid (Secrets_Endpoint);
      if not Res.Builder_Avail then
         Res.Message := M.Make_Line ("secrets.svc unavailable");
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Buf, Lent);
      if not Lent then
         Res.Message := M.Make_Line ("Could not allocate secrets buffer");
         return;
      end if;
      declare
         Loan_Page : String (1 .. SP.Builder_Page_Bytes) with Import, Address => Buf.Base;
      begin
         Loan_Page (1 .. Name'Length) := Name;
         Msg.tag := (label => SP.Init_Builder_Key_Operation, length => 4,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words := [Unsigned_64 (SP.Signature_Suite'Enum_Rep (SP.Suite_Default)),
                       0, Unsigned_64 (Name'Length), 0];
         Tag := CuBit.Memory_Loans.Call_Lending
           (Secrets_Endpoint, Msg, Buf, Writable => True, Deadline => Deadline_After (5_000));
      end;
      CuBit.Memory_Loans.Close (Buf);
      if Tag.label = SP.Reply_OK then
         Res.OK := True;
         Res.Builder_Ready := True;
         Res.Message := M.Make_Line ("Initialized local builder key in secrets.svc");
      else
         Res.Message := M.Make_Line ("Builder key initialization failed");
      end if;
   end Run_Init_Builder_Key;

   procedure Execute_Job (Job : Job_Request; Res : out Job_Result) is
      New_Num : Unsigned_64 := 0;
      Starred : Boolean := False;
      OK      : Boolean := False;
   begin
      Res := (Kind => Job.Kind, others => <>);
      case Job.Kind is
         when Job_None =>
            null;
         when Job_Detect_GeoIP =>
            Run_Detect_GeoIP (Res);
         when Job_Refresh_Power =>
            Run_Refresh_Power (Res);
         when Job_Set_Power_Profile =>
            Run_Set_Power_Profile (Job.Profile, Res);
         when Job_Refresh_System =>
            Run_Refresh_System (Res);
         when Job_Snapshot_Record =>
            if SC.Has_Control then
               SC.Record_Snapshot ("settings-manual", New_Num, OK);
            end if;
            Run_Refresh_System (Res);
            Res.Kind := Job_Snapshot_Record;
            Res.OK := OK;
            if OK then
               Res.Message := M.Make_Line ("Recorded new system snapshot");
            else
               Res.Message := M.Make_Line ("Snapshot record refused or unavailable");
            end if;
         when Job_Snapshot_Star =>
            if SC.Has_Control and then Job.Snap_Number > 0 then
               SC.Toggle_Star (Unsigned_64 (Job.Snap_Number), Starred, OK);
            end if;
            Run_Refresh_System (Res);
            Res.Kind := Job_Snapshot_Star;
            Res.OK := OK;
            if OK then
               Res.Message := M.Make_Line (if Starred then "Starred snapshot" else "Unstarred snapshot");
            else
               Res.Message := M.Make_Line ("Snapshot star update failed");
            end if;
         when Job_Snapshot_GC =>
            declare
               Pruned : Unsigned_64 := 0;
               Kept   : Unsigned_64 := 0;
            begin
               if SC.Has_Control then
                  SC.GC_Storehouse (5, Pruned, Kept, OK);
               end if;
               pragma Unreferenced (Pruned, Kept);
            end;
            Run_Refresh_System (Res);
            Res.Kind := Job_Snapshot_GC;
            Res.OK := OK;
            if OK then
               Res.Message := M.Make_Line ("Pruned unstarred old snapshots");
            else
               Res.Message := M.Make_Line ("Snapshot prune failed");
            end if;
         when Job_Init_Builder_Key =>
            Run_Init_Builder_Key (Res);
      end case;
   exception
      when others =>
         Res := (Kind => Job.Kind, OK => False,
                 Message => M.Make_Line ("Background operation failed safely"),
                 others => <>);
   end Execute_Job;

   Empty_Job    : constant Job_Request := (others => <>);
   Empty_Result : constant Job_Result := (others => <>);

   package Worker is new CuBit.UI.Async_Worker
     (Job_Type       => Job_Request,
      Result_Type    => Job_Result,
      Empty_Job      => Empty_Job,
      Empty_Result   => Empty_Result,
      Execute        => Execute_Job,
      Queue_Capacity => 16);

   procedure Bind_Endpoints
     (TLS_EP          : CuBit.Handles.Endpoint;
      Power_Prof_EP   : CuBit.Handles.Endpoint;
      Power_Src_EP    : CuBit.Handles.Endpoint;
      Snap_Obs_EP     : CuBit.Handles.Endpoint;
      Snap_Ctrl_EP    : CuBit.Handles.Endpoint;
      Secrets_EP      : CuBit.Handles.Endpoint)
   is
   begin
      TLS_Endpoint := TLS_EP;
      Power_Prof_Endpoint := Power_Prof_EP;
      Power_Src_Endpoint := Power_Src_EP;
      Secrets_Endpoint := Secrets_EP;
      SC.Bind (Snap_Obs_EP, Snap_Ctrl_EP);
   end Bind_Endpoints;

   procedure Start (Started : out Boolean) is
   begin
      Worker.Start (Started);
   end Start;

   procedure Stop is
   begin
      Worker.Stop;
   end Stop;

   procedure Submit (Job : Job_Request; Accepted : out Boolean) is
   begin
      Worker.Submit (Job, Accepted);
   end Submit;

   procedure Take_Result (Res : out Job_Result; Available : out Boolean) is
   begin
      Worker.Take_Result (Res, Available);
   end Take_Result;
end Settings_Worker;
