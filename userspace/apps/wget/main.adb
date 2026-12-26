------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Userspace wget app: an HTTPS GET of https://example.com/, printed to
--  its progress connector and the serial console.
--
--  All networking goes through tls.svc via CuBit.TLS.Client: OPEN resolves,
--  connects and verifies the certificate in one deferred call; WRITE, READ
--  and SHUT relay plaintext. wget holds no network scope and no TLS code,
--  only its tls-scope for example.com:443.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System; use System;

with CuBit.Foundation;
with CuBit.Foundation.App;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_Calls;
with CuBit.Streams;
with CuBit.TLS.Client;
with Startup;

procedure main is
   use ASCII;
   package F  renames CuBit.Foundation;
   package TC renames CuBit.TLS.Client;
   use type CuBit.Streams.StreamId;
   use type TC.Channel_ID;

   --  Data buffer size (8 KB = 2 pages)
   DATA_BUF_PAGES : constant := 2;
   DATA_BUF_SIZE  : constant := DATA_BUF_PAGES * 4096;

   TLS_Service : constant CuBit.Handles.Endpoint := Startup.Tls;

   dataBuf         : System.Address := System.Null_Address;
   transfer        : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   chan            : TC.Channel_ID := TC.No_Channel;
   Progress        : CuBit.Streams.StreamId := CuBit.Streams.NO_STREAM;
   statusLogged    : Boolean := False;
   Succeeded_Fetch : Boolean := False;
   Exit_Status     : CuBit.Process_Calls.Exit_Code := CuBit.Process_Calls.Failure;

   SCHEME   : constant String := "example.com:443";
   HTTP_REQ : constant String :=
      "GET / HTTP/1.1" & CR & LF &
      "Host: example.com" & CR & LF &
      "Connection: close" & CR & LF &
      CR & LF;

   ---------------------------------------------------------------------------
   --  Format_U64 - format a full 64-bit unsigned value safely in decimal
   ---------------------------------------------------------------------------
   function Format_U64 (val : Unsigned_64) return String is
      buf : String (1 .. 20);
      pos : Natural := buf'Last;
      v   : Unsigned_64 := val;
   begin
      if v = 0 then
         return "0";
      end if;
      while v > 0 loop
         buf (pos) := Character'Val (Character'Pos ('0') +
                                      Natural (v mod 10));
         v := v / 10;
         pos := pos - 1;
      end loop;
      return buf (pos + 1 .. buf'Last);
   end Format_U64;

   procedure printDec64 (val : Unsigned_64) is
   begin
      debugPrint (Format_U64 (val));
   end printDec64;

   procedure streamDec64 (val : Unsigned_64) is
   begin
      CuBit.Streams.streamPrint (Progress, Format_U64 (val));
   end streamDec64;

   procedure Drain_Stream_IPC is
      ignore : Boolean;
   begin
      for I in 1 .. 16 loop
         ignore := CuBit.Streams.streamHandleSubscription;
         exit when not ignore;
      end loop;
   end Drain_Stream_IPC;

   procedure Init_Wget (OK : out Boolean) is
      Loan_OK : Boolean := False;
      Outcome : TC.Call_Outcome;
      Written : Unsigned_64 := 0;
   begin
      OK := False;
      debugPrint ("wget: starting..." & LF);

      --  The progress connector its manifest declares (a 4-page ring of text).
      Progress := CuBit.Streams.Open_Outlet ("com.cubit.wget.progress");
      CuBit.Streams.streamPrint (Progress, "wget: connecting..." & LF);

      --  Allocate shared transfer buffer for tls.svc
      CuBit.Memory_Loans.Create_Mapped (DATA_BUF_PAGES, transfer, Loan_OK);
      if not Loan_OK then
         debugPrint ("wget: transfer buffer creation failed" & LF);
         return;
      end if;
      dataBuf := transfer.Base;
      debugPrint ("wget: grant created" & LF);

      --  Open TLS channel (DNS resolve + TCP connect + WebPKI verify)
      debugPrint ("wget: opening " & SCHEME & "..." & LF);
      CuBit.Streams.streamPrint (Progress, "Connecting to " & SCHEME & "..." & LF);

      TC.Open
        (Target      => TLS_Service,
         Host_Port   => SCHEME,
         Loan        => transfer,
         Channel     => chan,
         Outcome     => Outcome,
         Deadline_Ms => F.Milliseconds (60_000));
      if not TC.Succeeded (Outcome) then
         declare
            Reason : constant String := TC.Describe (Outcome);
         begin
            debugPrint ("wget: open failed: " & Reason & LF);
            CuBit.Streams.streamPrint (Progress, "Connection failed: " & Reason & LF);
         end;
         return;
      end if;

      debugPrint ("wget: channel open, handle=");
      printDec64 (Unsigned_64 (chan));
      debugPrint (", sending HTTP GET" & LF);
      CuBit.Streams.streamPrint (Progress, "Connected, sending request..." & LF);

      --  Write HTTP request into loan buffer, then send via CuBit.TLS.Client.Write
      declare
         buf : array (0 .. HTTP_REQ'Length - 1) of Unsigned_8 with
            Import, Address => dataBuf;
      begin
         for i in 0 .. HTTP_REQ'Length - 1 loop
            buf (i) := Unsigned_8 (Character'Pos (HTTP_REQ (HTTP_REQ'First + i)));
         end loop;
      end;

      TC.Write
        (Target      => TLS_Service,
         Channel     => chan,
         Offset      => 0,
         Length      => Unsigned_64 (HTTP_REQ'Length),
         Written     => Written,
         Outcome     => Outcome,
         Deadline_Ms => F.Milliseconds (60_000));
      if not TC.Succeeded (Outcome) then
         debugPrint ("wget: write failed: " & TC.Describe (Outcome) & LF);
         return;
      end if;

      debugPrint ("wget: sent ");
      printDec64 (Written);
      debugPrint (" bytes" & LF);
      OK := True;
   end Init_Wget;

   procedure Step_Wget
     (Now  : F.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Now);
      Recv_U64 : Unsigned_64 := 0;
      Outcome  : TC.Call_Outcome;
   begin
      --  Handle any pending stream IPC (e.g. OP_STREAM_LIST) before blocking
      Drain_Stream_IPC;

      TC.Read
        (Target        => TLS_Service,
         Channel       => chan,
         Offset        => 0,
         Max_Bytes     => Unsigned_64 (DATA_BUF_SIZE),
         Bytes_Read    => Recv_U64,
         Outcome       => Outcome,
         Read_Deadline => CuBit.Messages.Deadline_After (60_000),
         Deadline_Ms   => F.Milliseconds (60_000));

      if TC.Is_EOF (Outcome) then
         debugPrint ("wget: EOF, closing" & LF);
         CuBit.Streams.streamPrint (Progress, "[EOF]" & LF);
         Succeeded_Fetch := True;
         Done := True;
         return;
      end if;

      if not TC.Succeeded (Outcome) then
         debugPrint ("wget: read error: " & TC.Describe (Outcome) & LF);
         CuBit.Streams.streamPrint (Progress, "[read error]" & LF);
         Done := True;
         return;
      end if;

      declare
         recvLen : constant Natural :=
           Natural (Unsigned_64'Min (Recv_U64, Unsigned_64 (DATA_BUF_SIZE)));
      begin
         debugPrint ("wget: received ");
         printDec64 (Unsigned_64 (recvLen));
         debugPrint (" bytes" & LF);

         CuBit.Streams.streamPrint (Progress, "Received ");
         streamDec64 (Unsigned_64 (recvLen));
         CuBit.Streams.streamPrint (Progress, " bytes" & LF);

         --  Log the HTTP status line once, for the serial console.
         if not statusLogged and then recvLen > 0 then
            declare
               text : String (1 .. recvLen) with Import, Address => dataBuf;
               stop : Natural := 0;
            begin
               for i in text'Range loop
                  exit when text (i) = CR or else text (i) = LF or else i > 80;
                  stop := i;
               end loop;
               debugPrint ("wget: status " & text (1 .. stop) & LF);
               statusLogged := True;
            end;
         end if;

         --  Write received data to stdout stream
         if recvLen > 0 then
            declare
               ignore : Unsigned_32;
            begin
               ignore := CuBit.Streams.streamWrite
                 (Progress,
                  dataBuf,
                  Unsigned_32 (recvLen),
                  CuBit.Streams.TYPE_TEXT_LINE);
            end;
         end if;
      end;
   end Step_Wget;

   procedure Quiesce_Wget is
      Shut_Out : TC.Call_Outcome;
   begin
      if chan /= TC.No_Channel then
         TC.Shut
           (Target      => TLS_Service,
            Channel     => chan,
            Outcome     => Shut_Out,
            Loan        => transfer,
            Deadline_Ms => 2_000);
         chan := TC.No_Channel;
      end if;

      if CuBit.Memory_Loans.Ready (transfer) then
         CuBit.Memory_Loans.Close (transfer);
         dataBuf := System.Null_Address;
      end if;

      Drain_Stream_IPC;

      if Succeeded_Fetch then
         debugPrint ("wget: done" & LF);
         if Progress /= CuBit.Streams.NO_STREAM then
            CuBit.Streams.streamPrint (Progress, "Done." & LF);
         end if;
         Exit_Status := CuBit.Process_Calls.Success;
      end if;
   end Quiesce_Wget;

   package Wget_App is new CuBit.Foundation.App
     (Route_Console_To_Logstore => True,
      Skip_Activity_Wait        => True,
      Init                      => Init_Wget,
      Step                      => Step_Wget,
      Quiesce                   => Quiesce_Wget);

begin
   Wget_App.Run;
   CuBit.Process_Calls.Exit_Process (Exit_Status);
end main;
