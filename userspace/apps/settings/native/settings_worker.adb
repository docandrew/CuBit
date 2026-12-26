------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.CPU_Power;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Secrets;
with CuBit.Memory_Loans;
with CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Power.Client;
with CuBit.Power_Sources;
with CuBit.Secrets.Client;
with CuBit.Secrets_Protocol;
with CuBit.Snapshot_Client;
with CuBit.TLS.Client;
with CuBit.UI.Async_Worker;

package body Settings_Worker is
   use ASCII;
   package M   renames Settings_Model;
   package F   renames CuBit.Foundation;
   package CP  renames CuBit.CPU_Power;
   package PC  renames CuBit.Power.Client;
   package PS  renames CuBit.Power_Sources;
   package SP  renames CuBit.Secrets_Protocol;
   package SC  renames CuBit.Snapshot_Client;
   package Sec renames CuBit.Secrets.Client;
   package FCS renames CuBit.Foundation.Contracts.Secrets;
   package TC  renames CuBit.TLS.Client;
   use type CP.Reply_Status, PS.Supply, SP.Refusal, TC.Channel_ID;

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
      Chan     : TC.Channel_ID := TC.No_Channel;
      Out_C    : TC.Call_Outcome;
      Written  : Unsigned_64 := 0;
      Got_U64  : Unsigned_64 := 0;
      Resp     : String (1 .. 4096) := [others => ' '];
      Resp_Len : Natural := 0;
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
      TC.Open
        (Target      => TLS_Endpoint,
         Host_Port   => Scheme,
         Loan        => Transfer,
         Channel     => Chan,
         Outcome     => Out_C,
         Deadline_Ms => GEOIP_TIMEOUT);
      if not TC.Succeeded (Out_C) or else Chan = TC.No_Channel then
         CuBit.Memory_Loans.Close (Transfer);
         return;
      end if;

      --  2. Write HTTPS GET request
      declare
         Bytes : array (0 .. HTTP_Req'Length - 1) of Unsigned_8
           with Import, Address => Transfer.Base;
      begin
         for I in 0 .. HTTP_Req'Length - 1 loop
            Bytes (I) := Unsigned_8 (Character'Pos (HTTP_Req (HTTP_Req'First + I)));
         end loop;
      end;

      TC.Write
        (Target      => TLS_Endpoint,
         Channel     => Chan,
         Offset      => 0,
         Length      => Unsigned_64 (HTTP_Req'Length),
         Written     => Written,
         Outcome     => Out_C,
         Deadline_Ms => GEOIP_TIMEOUT);
      pragma Unreferenced (Written);
      if not TC.Succeeded (Out_C) then
         goto Close_Channel;
      end if;

      --  3. Read bounded HTTP response
      loop
         exit when Resp_Len >= Resp'Length;
         TC.Read
           (Target        => TLS_Endpoint,
            Channel       => Chan,
            Offset        => 0,
            Max_Bytes     => Unsigned_64 (Natural'Min (DATA_BUF_SIZE, Resp'Length - Resp_Len)),
            Bytes_Read    => Got_U64,
            Outcome       => Out_C,
            Read_Deadline => CuBit.Monotonic.Milliseconds + GEOIP_TIMEOUT,
            Deadline_Ms   => GEOIP_TIMEOUT);
         exit when TC.Is_EOF (Out_C) or else not TC.Succeeded (Out_C);
         declare
            Got : constant Natural :=
              Natural (Unsigned_64'Min (Unsigned_64 (Resp'Length - Resp_Len), Got_U64));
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
      TC.Shut
        (Target      => TLS_Endpoint,
         Channel     => Chan,
         Outcome     => Out_C,
         Loan        => Transfer,
         Deadline_Ms => CLOSE_TIMEOUT);
      CuBit.Memory_Loans.Close (Transfer);
   end Run_Detect_GeoIP;

   function Query_Power_Summary return M.Short_Line is
      Gen   : PS.Generation := PS.No_Generation;
      Sum   : PS.Summary;
      Out_P : PC.Call_Outcome;
   begin
      if not CuBit.Handles.Valid (Power_Src_Endpoint) then
         return M.Make_Line ("");
      end if;
      PC.Get_Sources_Summary
        (Target      => Power_Src_Endpoint,
         Request_ID  => 1,
         Seen_Gen    => PS.No_Generation,
         Mode        => PS.Read_Now,
         Generation  => Gen,
         Summary     => Sum,
         Outcome     => Out_P,
         Deadline_Ms => 500);
      pragma Unreferenced (Gen);
      if not PC.Succeeded (Out_P) then
         return M.Make_Line ("");
      end if;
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
      Perf  : CP.CPU_Performance_Info;
      Out_P : PC.Call_Outcome;
   begin
      Res := (Kind => Job_Refresh_Power, others => <>);
      Res.Power.Source_Summary := Query_Power_Summary;
      if not CuBit.Handles.Valid (Power_Prof_Endpoint) then
         return;
      end if;
      PC.Get_CPU_Performance
        (Target      => Power_Prof_Endpoint,
         Info        => Perf,
         Outcome     => Out_P,
         Deadline_Ms => F.Milliseconds (CP.Call_Budget_Milliseconds));
      if not PC.Succeeded (Out_P) then
         return;
      end if;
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
   end Run_Refresh_Power;

   procedure Run_Set_Power_Profile (Prof : M.Power_Profile; Res : out Job_Result) is
      Id     : constant Unsigned_64 := Next_Power_Req_Id;
      Status : CP.Reply_Status := CP.Malformed;
      Out_P  : PC.Call_Outcome;
   begin
      Res := (Kind => Job_Set_Power_Profile, Profile => Prof, others => <>);
      if not CuBit.Handles.Valid (Power_Prof_Endpoint) then
         Res.Message := M.Make_Line ("Saved profile to Config (power.svc unavailable)");
         return;
      end if;
      Next_Power_Req_Id := Next_Power_Req_Id + 1;
      PC.Set_CPU_Profile
        (Target      => Power_Prof_Endpoint,
         Request_ID  => Id,
         Profile     => To_ABI_Profile (Prof),
         Status      => Status,
         Outcome     => Out_P,
         Deadline_Ms => F.Milliseconds (CP.Call_Budget_Milliseconds));
      if PC.Succeeded (Out_P) and then Status = CP.Applied then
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
      Buf     : CuBit.Memory_Loans.Buffer;
      Lent    : Boolean := False;
      Reply_W : CuBit.Messages.MessageWords;
      Out_S   : Sec.Call_Outcome;
      use type Sec.Outcome_Kind;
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
      Sec.Call_Contract
        (Target      => Secrets_Endpoint,
         Op          => FCS.Op_Get_Builder_Certs,
         Words       => [0, 0, 0, 0],
         Word_Count  => 4,
         Loan        => Buf,
         Reply_Words => Reply_W,
         Outcome     => Out_S,
         Deadline_Ms => 1_500,
         Wipe_After  => False);
      pragma Unreferenced (Reply_W);
      CuBit.Memory_Loans.Close (Buf);
      if Sec.Succeeded (Out_S) then
         Res.Builder_Ready := True;
         Res.Message := M.Make_Line ("Active local builder key sealed in secrets.svc");
      elsif Out_S.Kind = Sec.Protocol_Refused and then Out_S.Refusal = SP.Not_Stored then
         Res.Message := M.Make_Line ("No local builder key yet (click Init Builder Key)");
      elsif Out_S.Kind = Sec.Protocol_Refused and then Out_S.Refusal = SP.Vault_Locked then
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
      Buf     : CuBit.Memory_Loans.Buffer;
      Lent    : Boolean := False;
      Reply_W : CuBit.Messages.MessageWords;
      Out_S   : Sec.Call_Outcome;
      Name    : constant String := "local-builder";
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
         Sec.Call_Contract
           (Target      => Secrets_Endpoint,
            Op          => FCS.Op_Init_Builder_Key,
            Words       => [Unsigned_64 (SP.Signature_Suite'Enum_Rep (SP.Suite_Default)),
                          0, Unsigned_64 (Name'Length), 0],
            Word_Count  => 4,
            Loan        => Buf,
            Reply_Words => Reply_W,
            Outcome     => Out_S,
            Deadline_Ms => 5_000,
            Wipe_After  => True);
      end;
      CuBit.Memory_Loans.Close (Buf);
      if Sec.Succeeded (Out_S) then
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
