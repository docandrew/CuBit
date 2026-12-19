------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Implementation of Weather_Net: background tls.svc HTTPS client for
--  Open-Meteo and NOAA Aviation Weather Center (METAR & TAF).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Exceptions;
with Interfaces; use Interfaces;
with CuBit.Deadlines;
with CuBit.Futex_Locks;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Threads;
with CuBit.TLS_Protocol;

package body Weather_Net is
   use ASCII;
   package H renames CuBit.Handles;
   use type H.Endpoint;
   use type CuBit.Threads.Thread_Handle;

   DATA_BUF_PAGES : constant := 4;  --  16 KiB shared loan buffer for tls.svc
   DATA_BUF_SIZE  : constant := DATA_BUF_PAGES * 4096;
   MAX_RESP_BYTES : constant := 16_384;
   TLS_TIMEOUT_MS : constant := 4_000;

   State_Lock    : CuBit.Futex_Locks.Mutex;
   Wake_Cond     : CuBit.Futex_Locks.Condvar;
   Active        : Boolean := False;
   Stopping      : Boolean := False;
   Has_Request   : Boolean := False;
   Has_Result    : Boolean := False;
   Worker_Handle : CuBit.Threads.Thread_Handle := CuBit.Threads.No_Thread;

   TLS_EP : H.Endpoint := H.No_Endpoint;

   Req_Idx  : Weather_Model.City_Index := 1;
   Req_City : Weather_Model.City_Weather;

   Res_Idx  : Weather_Model.City_Index := 1;
   Res_City : Weather_Model.City_Weather;

   --  Extract the HTTP response body after the "\r\n\r\n" header separator.
   function Body_Start (Resp : String) return Natural is
   begin
      if Resp'Length < 4 then
         return 0;
      end if;
      for I in Resp'First .. Resp'Last - 3 loop
         if Resp (I) = CR and then Resp (I + 1) = LF
           and then Resp (I + 2) = CR and then Resp (I + 3) = LF
         then
            return I + 4;
         end if;
      end loop;
      return 0;
   end Body_Start;

   function Is_Stopping return Boolean is
      Result : Boolean;
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      Result := Stopping;
      CuBit.Futex_Locks.Unlock (State_Lock);
      return Result;
   end Is_Stopping;

   --  Perform one bounded HTTPS GET via tls.svc into Out_Buf (1 .. Out_Len).
   procedure HTTPS_Get
     (EP      : H.Endpoint;
      Host    : String;
      Path    : String;
      Out_Buf : out String;
      Out_Len : out Natural;
      OK      : out Boolean)
   is
      Scheme   : constant String := Host & ":443";
      HTTP_Req : constant String :=
        "GET " & Path & " HTTP/1.1" & CR & LF
        & "Host: " & Host & CR & LF
        & "User-Agent: CuBit-Weather/1.0 (+https://cubit-os.org)" & CR & LF
        & "Accept: application/json, text/plain" & CR & LF
        & "Connection: close" & CR & LF & CR & LF;
      Transfer : CuBit.Memory_Loans.Buffer;
      Loan_OK  : Boolean := False;
      Msg      : Message;
      Tag      : MessageTag;
      Chan     : Unsigned_64 := 0;
      Deadline : constant Unsigned_64 :=
        CuBit.Deadlines.Kernel_Word
          (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + TLS_TIMEOUT_MS));
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      OK := False;

      if EP = H.No_Endpoint or else HTTP_Req'Length >= DATA_BUF_SIZE then
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (DATA_BUF_PAGES, Transfer, Loan_OK);
      if not Loan_OK then
         return;
      end if;

      begin
         --  1. OP_NET_OPEN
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
         Tag := CuBit.Memory_Loans.Call_Lending (EP, Msg, Transfer, Writable => True, Deadline => Deadline);
         if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
            CuBit.Memory_Loans.Close (Transfer);
            return;
         end if;
         Chan := Msg.words (0);

         --  2. OP_NET_WRITE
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
         Tag := capCall (EP, Msg, Deadline);
         if Tag.label /= CuBit.TLS_Protocol.Reply_OK then
            goto Close_Channel;
         end if;

         --  3. OP_NET_READ loop up to Out_Buf'Length
         loop
            exit when Out_Len >= Out_Buf'Length;
            Msg := NULL_MESSAGE;
            Msg.tag := (label => CuBit.TLS_Protocol.Read_Operation,
                        length => 3, protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Chan;
            Msg.words (1) := 0;
            Msg.words (2) := Unsigned_64 (DATA_BUF_SIZE);
            Tag := capCall (EP, Msg, Deadline);
            if Tag.label = CuBit.TLS_Protocol.Reply_EOF then
               OK := Out_Len > 0;
               exit;
            elsif Tag.label /= CuBit.TLS_Protocol.Reply_OK then
               exit;
            end if;

            declare
               Recv : constant Natural := Natural'Min (Natural (Msg.words (0)), DATA_BUF_SIZE);
               Copy : constant Natural := Natural'Min (Recv, Out_Buf'Length - Out_Len);
            begin
               if Copy > 0 then
                  declare
                     Src : String (1 .. Copy) with Import, Address => Transfer.Base;
                  begin
                     Out_Buf (Out_Buf'First + Out_Len .. Out_Buf'First + Out_Len + Copy - 1) := Src;
                     Out_Len := Out_Len + Copy;
                  end;
               end if;
               exit when Recv = 0;
            end;
         end loop;

         <<Close_Channel>>
         declare
            Close_Deadline : constant Unsigned_64 :=
              CuBit.Deadlines.Kernel_Word
                (CuBit.Deadlines.At_Monotonic (CuBit.Monotonic.Milliseconds + 250));
            Ignore : MessageTag;
         begin
            Msg := NULL_MESSAGE;
            Msg.tag := (label => CuBit.TLS_Protocol.Shut_Operation,
                        length => 1, protocol => 0, ipc => <>, reserved => 0);
            Msg.words (0) := Chan;
            Ignore := capCall (EP, Msg, Close_Deadline);
            pragma Unreferenced (Ignore);
         end;
         CuBit.Memory_Loans.Close (Transfer);
      exception
         when others =>
            CuBit.Memory_Loans.Close (Transfer);
            raise;
      end;
   end HTTPS_Get;

   procedure Worker_Loop (Argument : Unsigned_64) is
      pragma Unreferenced (Argument);
      Resp_Buf  : String (1 .. MAX_RESP_BYTES);
      Resp_Len  : Natural := 0;
      Work_Idx  : Weather_Model.City_Index := 1;
      Work_City : Weather_Model.City_Weather;
      Work_EP   : H.Endpoint := H.No_Endpoint;
      Got_Any   : Boolean;
      Net_OK    : Boolean;
      Parse_OK  : Boolean;
   begin
      loop
         CuBit.Futex_Locks.Lock (State_Lock);
         while not Has_Request and then not Stopping loop
            CuBit.Futex_Locks.Wait (Wake_Cond, State_Lock);
         end loop;
         if Stopping then
            Active := False;
            CuBit.Futex_Locks.Unlock (State_Lock);
            exit;
         end if;
         Work_Idx    := Req_Idx;
         Work_City   := Req_City;
         Work_EP     := TLS_EP;
         Has_Request := False;
         CuBit.Futex_Locks.Unlock (State_Lock);

         Got_Any := False;
         begin
            --  1. Fetch Open-Meteo 24h + 7-day forecast JSON.
            HTTPS_Get (Work_EP, "api.open-meteo.com",
                       Weather_Model.Open_Meteo_Path (Work_City),
                       Resp_Buf, Resp_Len, Net_OK);
            if Net_OK and then Resp_Len > 0 then
               declare
                  B_Start : constant Natural := Body_Start (Resp_Buf (1 .. Resp_Len));
               begin
                  if B_Start > 0 and then B_Start <= Resp_Len then
                     Weather_Model.Parse_Open_Meteo_JSON
                       (Resp_Buf (B_Start .. Resp_Len), Work_City, Parse_OK);
                     if Parse_OK then
                        Got_Any := True;
                     end if;
                  end if;
               end;
            end if;

            --  2. Fetch NOAA Aviation Weather Center raw METAR.
            if not Is_Stopping then
               HTTPS_Get (Work_EP, "aviationweather.gov",
                          Weather_Model.NOAA_METAR_Path (Work_City),
                          Resp_Buf, Resp_Len, Net_OK);
               if Net_OK and then Resp_Len > 0 then
                  declare
                     B_Start : constant Natural := Body_Start (Resp_Buf (1 .. Resp_Len));
                  begin
                     if B_Start > 0 and then B_Start <= Resp_Len then
                        Weather_Model.Parse_METAR
                          (Resp_Buf (B_Start .. Resp_Len), Work_City.Aviation, Parse_OK);
                        if Parse_OK then
                           Got_Any := True;
                        end if;
                     end if;
                  end;
               end if;
            end if;

            --  3. Fetch NOAA Aviation Weather Center raw TAF.
            if not Is_Stopping then
               HTTPS_Get (Work_EP, "aviationweather.gov",
                          Weather_Model.NOAA_TAF_Path (Work_City),
                          Resp_Buf, Resp_Len, Net_OK);
               if Net_OK and then Resp_Len > 0 then
                  declare
                     B_Start : constant Natural := Body_Start (Resp_Buf (1 .. Resp_Len));
                  begin
                     if B_Start > 0 and then B_Start <= Resp_Len then
                        Weather_Model.Set_Raw_TAF (Work_City.Aviation, Resp_Buf (B_Start .. Resp_Len));
                     end if;
                  end;
               end if;
            end if;
         exception
            when E : others =>
               debugPrint
                 ("weather-app: worker request exception: "
                  & Ada.Exceptions.Exception_Information (E) & LF);
               Got_Any := False;
         end;

         if Got_Any then
            Work_City.Freshness := Weather_Model.Fresh_Live;
            Work_City.Age_Minutes := 0;
         else
            Work_City.Freshness := Weather_Model.Fresh_Cached;
         end if;

         CuBit.Futex_Locks.Lock (State_Lock);
         if not Stopping then
            Res_Idx    := Work_Idx;
            Res_City   := Work_City;
            Has_Result := True;
         end if;
         CuBit.Futex_Locks.Unlock (State_Lock);
      end loop;
   exception
      when E : others =>
         debugPrint
           ("weather-app: worker thread exception: "
            & Ada.Exceptions.Exception_Information (E) & LF);
         CuBit.Futex_Locks.Lock (State_Lock);
         Active := False;
         CuBit.Futex_Locks.Unlock (State_Lock);
   end Worker_Loop;

   procedure Start (TLS_Endpoint : CuBit.Handles.Endpoint; Started : out Boolean) is
      Spawned : Boolean := False;
   begin
      Started := False;
      if TLS_Endpoint = H.No_Endpoint then
         return;
      end if;

      --  Ensure any prior worker is retired cleanly before starting a new one.
      Stop;

      CuBit.Futex_Locks.Lock (State_Lock);
      TLS_EP      := TLS_Endpoint;
      Stopping    := False;
      Has_Request := False;
      Has_Result  := False;
      Active      := True;
      CuBit.Threads.Start_Managed
        (Entry_Point        => Worker_Loop'Access,
         Argument           => 0,
         Handle             => Worker_Handle,
         Started            => Spawned,
         Isolate_Exceptions => True);
      if not Spawned then
         Active        := False;
         Stopping      := False;
         TLS_EP        := H.No_Endpoint;
         Worker_Handle := CuBit.Threads.No_Thread;
         CuBit.Futex_Locks.Unlock (State_Lock);
         return;
      end if;
      CuBit.Futex_Locks.Unlock (State_Lock);
      Started := True;
   end Start;

   procedure Stop is
      Handle : CuBit.Threads.Thread_Handle := CuBit.Threads.No_Thread;
      Exited : Boolean := False;
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      Stopping      := True;
      Active        := False;
      Has_Request   := False;
      Handle        := Worker_Handle;
      Worker_Handle := CuBit.Threads.No_Thread;
      CuBit.Futex_Locks.Broadcast (Wake_Cond);
      CuBit.Futex_Locks.Unlock (State_Lock);

      if Handle /= CuBit.Threads.No_Thread then
         CuBit.Threads.Join (Handle, CuBit.Deadlines.Forever, Exited);
         pragma Unreferenced (Exited);
      end if;
   end Stop;

   procedure Request_Refresh
     (City_Idx : Weather_Model.City_Index;
      Snapshot : Weather_Model.City_Weather)
   is
   begin
      CuBit.Futex_Locks.Lock (State_Lock);
      if not Active or else Stopping or else TLS_EP = H.No_Endpoint then
         CuBit.Futex_Locks.Unlock (State_Lock);
         return;
      end if;
      Req_Idx     := City_Idx;
      Req_City    := Snapshot;
      Has_Request := True;
      CuBit.Futex_Locks.Signal (Wake_Cond);
      CuBit.Futex_Locks.Unlock (State_Lock);
   end Request_Refresh;

   procedure Take_Completed
     (City_Idx : out Weather_Model.City_Index;
      Updated  : out Weather_Model.City_Weather;
      Ready    : out Boolean)
   is
   begin
      City_Idx := 1;
      Ready := False;
      CuBit.Futex_Locks.Lock (State_Lock);
      if Has_Result then
         City_Idx   := Res_Idx;
         Updated    := Res_City;
         Has_Result := False;
         Ready      := True;
      end if;
      CuBit.Futex_Locks.Unlock (State_Lock);
   end Take_Completed;
end Weather_Net;
