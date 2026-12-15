------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;
with Bridge_Topology;
with CCL_Native_Bindings;
with CPU_Times_Publication;
with CuBit.CPU_Load;
with CuBit.CPU_Times;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Metrics;
with CuBit.Monotonic;
with CuBit.Net_Management;
with Domain_Identities;

package body Bridge_Telemetry is
   package BT  renames Bridge_Topology;
   package CL  renames CuBit.CPU_Load;
   package CTP renames CPU_Times_Publication;
   package DI  renames Domain_Identities;
   package M   renames CuBit.Metrics;
   package ML  renames CuBit.Memory_Loans;
   package NM  renames CuBit.Net_Management;

   REPLY_OK : constant Unsigned_32 := 16#F000#;

   --  CPU load interval state (two consecutive CuBit.CPU_Times readings).
   Prev_Snap    : CL.Snapshot;
   Curr_Snap    : CL.Snapshot;
   Have_Prev    : Boolean := False;
   Last_CPU_Pct : Natural := 0;
   CPU_Count    : Natural := 0;
   Per_CPU_Pct  : array (1 .. 64) of Natural := [others => 0];

   --  Cached socket summary for metrics publication.
   Last_Sock_Count : Natural := 0;
   Last_Net_Drops  : Unsigned_64 := 0;

   --  Default stdmetric series published to metrics.svc (MET-002).
   Metrics_Init     : Boolean := False;
   Last_Publish_Ms  : Unsigned_64 := 0;
   Publish_Interval : constant Unsigned_64 := 2_000;
   S_CPU_Pct        : M.Series := M.No_Series;
   S_Mem_Pct        : M.Series := M.No_Series;
   S_Mem_Used       : M.Series := M.No_Series;
   S_Net_Sockets    : M.Series := M.No_Series;
   S_Net_Drops      : M.Series := M.No_Series;
   S_Procs          : M.Series := M.No_Series;
   S_Zones          : M.Series := M.No_Series;

   --  Lent 4 KiB page for NM.Socket_List inspection.
   Sock_Loan      : ML.Buffer := ML.Empty_Buffer;
   Sock_Loan_Init : Boolean := False;

   procedure Ensure_Sock_Loan is
      OK : Boolean;
   begin
      if not Sock_Loan_Init then
         ML.Create_Mapped (1, Sock_Loan, OK);
         Sock_Loan_Init := OK;
      end if;
   end Ensure_Sock_Loan;

   procedure Ensure_Metrics is
   begin
      if Metrics_Init then
         return;
      end if;
      Metrics_Init  := True;
      S_CPU_Pct     := M.Series_Named ("host.cpu.busy_pct", M.Gauge, M.Count);
      S_Mem_Pct     := M.Series_Named ("host.memory.used_pct", M.Gauge, M.Count);
      S_Mem_Used    := M.Series_Named ("host.memory.used_bytes", M.Gauge, M.Bytes);
      S_Net_Sockets := M.Series_Named ("host.net.sockets", M.Gauge, M.Count);
      S_Net_Drops   := M.Series_Named ("host.net.drops", M.Gauge, M.Count);
      S_Procs       := M.Series_Named ("host.processes", M.Gauge, M.Count);
      S_Zones       := M.Series_Named ("host.zones", M.Gauge, M.Count);
   end Ensure_Metrics;

   procedure Sample_CPU is
      Agg : CL.Load;
      N   : Natural := 0;
   begin
      if not CuBit.CPU_Times.Available then
         return;
      end if;
      CuBit.CPU_Times.Read (Curr_Snap);
      if not Have_Prev then
         Prev_Snap := Curr_Snap;
         Have_Prev := True;
         CPU_Count := Natural'Min (Natural (Curr_Snap.Count), Per_CPU_Pct'Length);
         return;
      end if;
      Agg := CL.Aggregate (Prev_Snap, Curr_Snap);
      if Agg.Known then
         Last_CPU_Pct := Agg.Busy;
      end if;
      for C in CTP.Processor loop
         exit when N >= Per_CPU_Pct'Length or else Natural (C) >= Natural (Curr_Snap.Count);
         declare
            L : constant CL.Load := CL.CPU (Prev_Snap.CPUs (C), Curr_Snap.CPUs (C));
         begin
            N := N + 1;
            if L.Known then
               Per_CPU_Pct (N) := L.Busy;
            end if;
         end;
      end loop;
      CPU_Count := N;
      Prev_Snap := Curr_Snap;
   end Sample_CPU;

   function Read_LE_U64 (Raw : Storage_Array; Off : Natural) return Unsigned_64 is
      V : Unsigned_64 := 0;
   begin
      for I in 0 .. 7 loop
         V := V or Shift_Left (Unsigned_64 (Raw (Storage_Offset (Off + I + 1))), I * 8);
      end loop;
      return V;
   end Read_LE_U64;

   function Read_LE_U32 (Raw : Storage_Array; Off : Natural) return Unsigned_32 is
      V : Unsigned_32 := 0;
   begin
      for I in 0 .. 3 loop
         V := V or Shift_Left (Unsigned_32 (Raw (Storage_Offset (Off + I + 1))), I * 8);
      end loop;
      return V;
   end Read_LE_U32;

   function Read_LE_U16 (Raw : Storage_Array; Off : Natural) return Unsigned_16 is
     (Unsigned_16 (Raw (Storage_Offset (Off + 1)))
      or Shift_Left (Unsigned_16 (Raw (Storage_Offset (Off + 2))), 8));

   function Dec_U8 (V : Unsigned_8) return String is
      S : constant String := Unsigned_8'Image (V);
   begin
      return (if S'Length > 0 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Dec_U8;

   function IPv4_String (W : Unsigned_32) return String is
     (Dec_U8 (Unsigned_8 (W and 16#FF#)) & "." &
      Dec_U8 (Unsigned_8 (Shift_Right (W, 8) and 16#FF#)) & "." &
      Dec_U8 (Unsigned_8 (Shift_Right (W, 16) and 16#FF#)) & "." &
      Dec_U8 (Unsigned_8 (Shift_Right (W, 24) and 16#FF#)));

   function TCP_State_Name (Proto, Kind, St : Unsigned_8) return String is
   begin
      if Kind = 1 then
         return "LISTEN";
      elsif Proto = 17 then
         return "UDP_OPEN";
      end if;
      case St is
         when 0  => return "CLOSED";
         when 1  => return "LISTEN";
         when 2  => return "SYN_SENT";
         when 3  => return "SYN_RECV";
         when 4  => return "ESTABLISHED";
         when 5  => return "FIN_WAIT_1";
         when 6  => return "FIN_WAIT_2";
         when 7  => return "CLOSE_WAIT";
         when 8  => return "CLOSING";
         when 9  => return "LAST_ACK";
         when 10 => return "TIME_WAIT";
         when others => return "ACTIVE";
      end case;
   end TCP_State_Name;

   procedure Tick (Zone_Count : Natural := 0; Proc_Count : Natural := 0) is
      Now   : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Total : Unsigned_64;
      Free  : Unsigned_64;
      Used  : Unsigned_64;
      MPct  : Unsigned_64 := 0;
   begin
      if Last_Publish_Ms /= 0 and then Now < Last_Publish_Ms + Publish_Interval then
         return;
      end if;
      Last_Publish_Ms := Now;
      Sample_CPU;
      Ensure_Metrics;

      Total := CuBit.CPU_Times.Memory_Bytes;
      Free  := CuBit.CPU_Times.Free_Memory_Bytes;
      Used  := (if Total > Free then Total - Free else 0);
      if Total > 0 then
         MPct := (Used * 100) / Total;
      end if;

      if M.Valid (S_CPU_Pct) then
         M.Observe (S_CPU_Pct, Unsigned_64 (Last_CPU_Pct));
      end if;
      if Total > 0 then
         if M.Valid (S_Mem_Pct) then
            M.Observe (S_Mem_Pct, MPct);
         end if;
         if M.Valid (S_Mem_Used) then
            M.Observe (S_Mem_Used, Used);
         end if;
      end if;
      if M.Valid (S_Net_Sockets) then
         M.Observe (S_Net_Sockets, Unsigned_64 (Last_Sock_Count));
      end if;
      if M.Valid (S_Net_Drops) then
         M.Observe (S_Net_Drops, Last_Net_Drops);
      end if;
      if Proc_Count > 0 and then M.Valid (S_Procs) then
         M.Observe (S_Procs, Unsigned_64 (Proc_Count));
      end if;
      if Zone_Count > 0 and then M.Valid (S_Zones) then
         M.Observe (S_Zones, Unsigned_64 (Zone_Count));
      end if;
   end Tick;

   procedure Append_Telemetry_And_Sockets_JSON
     (Buf        : in out String;
      Len        : in out Natural;
      Vis        : BP.Visibility_Mode;
      Viewer_Dom : Unsigned_64)
   is
      Netstack : constant CuBit.Handles.Endpoint := CCL_Native_Bindings.Network_Stack;
      Total    : Unsigned_64;
      Free     : Unsigned_64;
      Used     : Unsigned_64;
      MPct     : Unsigned_64 := 0;
      First    : Boolean := True;
      Sock_Cnt : Natural := 0;
      Drops    : Unsigned_64 := 0;
   begin
      Sample_CPU;
      Ensure_Sock_Loan;

      --  1. Live runtime sockets from netstack.svc (NM.Socket_List)
      BT.Append_Text (Buf, Len, ",""sockets"":[");
      if Sock_Loan_Init and then CuBit.Handles.Valid (Netstack) then
         declare
            Msg : Message := NULL_MESSAGE;
            Tag : MessageTag;
         begin
            Msg.tag := (label => NM.Label (NM.Socket_List),
                        length => Unsigned_8 (NM.Request_Words (NM.Socket_List)),
                        protocol => 0, ipc => <>, reserved => 0);
            Msg.words := [0 => 0, others => 0];
            Tag := ML.Call_Lending
              (Netstack, Msg, Sock_Loan, Writable => True, Deadline => Deadline_After (1_000));
            if Tag /= NULL_TAG and then Tag.label = REPLY_OK then
               declare
                  Written : constant Natural :=
                    Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (NM.Socket_Page_Records)));
                  Raw     : Storage_Array (1 .. NM.Socket_Page_Bytes)
                    with Import, Address => Sock_Loan.Base;
               begin
                  Drops := Msg.words (2);
                  Last_Net_Drops := Drops;
                  for R in 0 .. Written - 1 loop
                     declare
                        Off   : constant Natural := R * NM.Socket_Record_Bytes;
                        Pid   : constant Unsigned_64 := Read_LE_U64 (Raw, Off + NM.Sock_Pid_Off);
                        Dom   : constant Unsigned_64 := Read_LE_U64 (Raw, Off + NM.Sock_Domain_Off);
                        LocIP : constant Unsigned_32 := Read_LE_U32 (Raw, Off + NM.Sock_Local_IP_Off);
                        RemIP : constant Unsigned_32 := Read_LE_U32 (Raw, Off + NM.Sock_Remote_IP_Off);
                        LocP  : constant Unsigned_16 := Read_LE_U16 (Raw, Off + NM.Sock_Local_Port_Off);
                        RemP  : constant Unsigned_16 := Read_LE_U16 (Raw, Off + NM.Sock_Remote_Port_Off);
                        Proto : constant Unsigned_8  := Unsigned_8 (Raw (Storage_Offset (Off + NM.Sock_Proto_Off + 1)));
                        Kind  : constant Unsigned_8  := Unsigned_8 (Raw (Storage_Offset (Off + NM.Sock_Kind_Off + 1)));
                        St    : constant Unsigned_8  := Unsigned_8 (Raw (Storage_Offset (Off + NM.Sock_State_Off + 1)));
                        IsSys : constant Boolean :=
                          Dom = 0 or else DI."=" (DI.From_Word (Dom), DI.System_Domain);
                     begin
                        if BP.Zone_Visible (Vis, Viewer_Dom, Dom, 0, IsSys) then
                           Sock_Cnt := Sock_Cnt + 1;
                           if not First then
                              BT.Append_Text (Buf, Len, ",");
                           end if;
                           First := False;
                           BT.Append_Text (Buf, Len, "{""pid"":""");
                           BT.Append_Hex64 (Buf, Len, Pid);
                           BT.Append_Text (Buf, Len, """,""domain"":""");
                           BT.Append_Hex64 (Buf, Len, Dom);
                           BT.Append_Text (Buf, Len, """,""proto"":");
                           BT.Append_JSON_String (Buf, Len, (if Proto = 17 then "udp" else "tcp"));
                           BT.Append_Text (Buf, Len, ",""kind"":");
                           BT.Append_JSON_String
                             (Buf, Len,
                              (if Kind = 1 then "listen"
                               elsif Kind = 2 then "client"
                               else "server"));
                           BT.Append_Text (Buf, Len, ",""state"":");
                           BT.Append_JSON_String (Buf, Len, TCP_State_Name (Proto, Kind, St));
                           BT.Append_Text (Buf, Len, ",""local_ip"":");
                           BT.Append_JSON_String (Buf, Len, IPv4_String (LocIP));
                           BT.Append_Text (Buf, Len, ",""local_port"":");
                           BT.Append_U64 (Buf, Len, Unsigned_64 (LocP));
                           BT.Append_Text (Buf, Len, ",""remote_ip"":");
                           BT.Append_JSON_String (Buf, Len, IPv4_String (RemIP));
                           BT.Append_Text (Buf, Len, ",""remote_port"":");
                           BT.Append_U64 (Buf, Len, Unsigned_64 (RemP));
                           BT.Append_Text (Buf, Len, "}");
                        end if;
                     end;
                  end loop;
                  Last_Sock_Count := Sock_Cnt;
               end;
            end if;
         end;
      end if;
      BT.Append_Text (Buf, Len, "]");

      --  2. Live host CPU & RAM telemetry (CuBit.CPU_Times)
      Total := CuBit.CPU_Times.Memory_Bytes;
      Free  := CuBit.CPU_Times.Free_Memory_Bytes;
      Used  := (if Total > Free then Total - Free else 0);
      if Total > 0 then
         MPct := (Used * 100) / Total;
      end if;

      BT.Append_Text (Buf, Len, ",""host_telemetry"":{""cpu_available"":");
      BT.Append_Text (Buf, Len, (if CuBit.CPU_Times.Available then "true" else "false"));
      BT.Append_Text (Buf, Len, ",""cpu_pct"":");
      BT.Append_U64 (Buf, Len, Unsigned_64 (Last_CPU_Pct));
      BT.Append_Text (Buf, Len, ",""cpus"":[");
      for I in 1 .. CPU_Count loop
         if I > 1 then
            BT.Append_Text (Buf, Len, ",");
         end if;
         BT.Append_U64 (Buf, Len, Unsigned_64 (Per_CPU_Pct (I)));
      end loop;
      BT.Append_Text (Buf, Len, "],""ram_total_bytes"":");
      BT.Append_U64 (Buf, Len, Total);
      BT.Append_Text (Buf, Len, ",""ram_free_bytes"":");
      BT.Append_U64 (Buf, Len, Free);
      BT.Append_Text (Buf, Len, ",""ram_used_pct"":");
      BT.Append_U64 (Buf, Len, MPct);
      BT.Append_Text (Buf, Len, ",""active_sockets"":");
      BT.Append_U64 (Buf, Len, Unsigned_64 (Sock_Cnt));
      BT.Append_Text (Buf, Len, ",""net_drops"":");
      BT.Append_U64 (Buf, Len, Drops);
      BT.Append_Text (Buf, Len, "}");
   end Append_Telemetry_And_Sockets_JSON;

end Bridge_Telemetry;
