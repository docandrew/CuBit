------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Single-threaded, zero-blocking async HTTP/1.1 keep-alive web server for
--  stress-testing CuBit's scaled netstack.svc and filesystem.svc.
--
--  @description
--  Uses one CuBit.Net_Channels.Arena with 129 buffers (buffer 0 = listener on
--  10.0.2.15:8080; buffers 1..128 = pre-offered concurrent keep-alive client
--  streams). Never blocks per-socket; drives all active connections from one
--  Wait_For_Activity_Until reactor loop over lock-free shared-memory rings.
--
--  Routes:
--    GET /               -> 200 OK "OK" (fast pure-netstack path)
--    GET /health         -> 200 OK "OK"
--    GET /static/cached  -> 200 OK 4 KiB cached static payload from @nvme:0/www/
--    GET /static/disk    -> 200 OK live read from filesystem.svc (@nvme:0/www/payload.bin)
--    GET /metrics        -> 200 OK JSON counters
--    GET /shutdown       -> 200 OK "BYE" + prints final stats and exits cleanly
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.Net_Channel_Layout;
with CuBit.Net_Channels;
with CuBit.Waits;
with Startup;

procedure Main is
   package NC  renames CuBit.Net_Channels;
   package NCL renames CuBit.Net_Channel_Layout;
   package FS  renames CuBit.Filesystems;
   use type FS.Open_Options;

   Max_Conns  : constant := 1_020;
   Max_Offers : constant := 200;
   Ring_Size  : constant := 4_096;
   RX_Cap     : constant := 2_048;
   TX_Cap     : constant := 6_144;
   Static_Cap : constant := 4_096;

   subtype Slot_Index is Positive range 1 .. Max_Conns;

   type Conn_Slot is record
      Active      : Boolean := False;
      Active_Pos  : Natural range 0 .. Max_Conns := 0;
      Close_After : Boolean := False;
      Stream      : NC.Stream;
      RX          : String (1 .. RX_Cap) := [others => ' '];
      RX_Len      : Natural := 0;
      TX          : String (1 .. TX_Cap) := [others => ' '];
      TX_Off      : Natural := 0;
      TX_Len      : Natural := 0;
   end record;

   type Conn_Array is array (Slot_Index) of Conn_Slot;
   type Conn_Array_Access is access Conn_Array;

   procedure Say (Msg : String) is
   begin
      debugPrint ("httpd-bench: " & Msg & ASCII.LF);
   end Say;

   function Trim_Img (V : Unsigned_64) return String is
      S : constant String := V'Image;
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Img;

   --  Shared reusable memory loan for zero-allocation /static/disk reads.
   FS_Loan     : CuBit.Memory_Loans.Buffer;
   FS_Loan_OK  : Boolean := False;
   Static_Data : String (1 .. Static_Cap) := [others => 'A'];
   Static_Len  : Natural := 0;

   procedure Read_FS_File
     (Path    : String;
      Out_Buf : out String;
      Out_Len : out Natural;
      OK      : out Boolean)
   is
      Req   : Message;
      FD    : FS.File_Handle;
      Ign   : Unsigned_32;
      pragma Unreferenced (Ign);
      Max_N : constant Natural := Natural'Min (Out_Buf'Length, Static_Cap);
   begin
      Out_Len := 0;
      OK := False;
      if not Startup.Filesystem.Present or else not FS_Loan_OK then
         return;
      end if;
      declare
         View : String (1 .. Path'Length) with Import, Address => FS_Loan.Base;
      begin
         View := Path;
      end;
      Req := FS.Open_Request (Path'Length, FS.OPEN_READ_ONLY);
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Filesystem.Value, Req, FS_Loan, Writable => False, Deadline => Wait_Forever);
      if Req.tag.label /= FS.REPLY_OK then
         return;
      end if;
      FD := FS.File_Handle (Req.words (0));

      Req := FS.Read_Request (FD, Unsigned_64 (Max_N));
      Req.tag := CuBit.Memory_Loans.Call_Lending
        (Startup.Filesystem.Value, Req, FS_Loan, Writable => True, Deadline => Wait_Forever);
      if Req.tag.label = FS.REPLY_OK then
         declare
            Got : constant Natural := Natural'Min (Natural (Req.words (0)), Max_N);
         begin
            if Got > 0 then
               declare
                  View : String (1 .. Got) with Import, Address => FS_Loan.Base;
               begin
                  Out_Buf (Out_Buf'First .. Out_Buf'First + Got - 1) := View;
               end;
            end if;
            Out_Len := Got;
            OK := True;
         end;
      end if;
      Req := FS.Close_Request (FD);
      Ign := capCall (Startup.Filesystem.Value, Req, Wait_Forever).label;
   end Read_FS_File;

   function Contains_CI (Haystack : String; Needle : String) return Boolean is
      function Lower (C : Character) return Character is
        (if C in 'A' .. 'Z'
         then Character'Val (Character'Pos (C) + 32)
         else C);
   begin
      if Needle'Length = 0 or else Haystack'Length < Needle'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if Lower (Haystack (I + J)) /= Lower (Needle (Needle'First + J)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   Net_EP         : constant CuBit.Handles.Endpoint := Startup.Network;
   Arena          : NC.Arena;
   Listener       : NC.Stream;
   Arena_OK       : Boolean := False;
   Opened         : Boolean := False;
   Conns          : constant Conn_Array_Access := new Conn_Array;
   Start_MS       : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;

   Total_Reqs     : Unsigned_64 := 0;
   Accepted_Conns : Unsigned_64 := 0;
   Active_Conns   : Natural := 0;
   Peak_Conns     : Natural := 0;
   FS_Reads       : Unsigned_64 := 0;
   Bytes_RX       : Unsigned_64 := 0;
   Bytes_TX       : Unsigned_64 := 0;
   Shutting_Down  : Boolean := False;

   --  O(1) active-slot dense list & free-slot offer queue.
   Active_List    : array (Slot_Index) of Slot_Index := [others => 1];
   Free_Stack     : array (Slot_Index) of Slot_Index := [others => 1];
   Free_Top       : Natural range 0 .. Max_Conns := 0;
   Offered_Flight : Natural := 0;

   procedure Top_Up_Offers is
      Off_OK : Boolean;
   begin
      while Offered_Flight < Max_Offers and then Free_Top > 0 loop
         declare
            Idx : constant Slot_Index := Free_Stack (Free_Top);
         begin
            NC.Offer (Listener, Arena, Idx, Off_OK);
            exit when not Off_OK;
            Free_Top := Free_Top - 1;
            Offered_Flight := Offered_Flight + 1;
         end;
      end loop;
   end Top_Up_Offers;

   procedure Queue_TX (C : in out Conn_Slot; Text : String) is
      Avail : constant Natural := TX_Cap - C.TX_Len;
      N     : constant Natural := Natural'Min (Text'Length, Avail);
   begin
      if N > 0 then
         C.TX (C.TX_Len + 1 .. C.TX_Len + N) := Text (Text'First .. Text'First + N - 1);
         C.TX_Len := C.TX_Len + N;
      end if;
   end Queue_TX;

   procedure Flush_Conn (C : in out Conn_Slot; Progressed : in out Boolean) is
      Put : Natural;
   begin
      while C.TX_Off < C.TX_Len loop
         NC.Write (C.Stream, C.TX (C.TX_Off + 1)'Address, C.TX_Len - C.TX_Off, Put);
         exit when Put = 0;
         C.TX_Off := C.TX_Off + Put;
         Bytes_TX := Bytes_TX + Unsigned_64 (Put);
         Progressed := True;
      end loop;
      if C.TX_Off = C.TX_Len then
         C.TX_Off := 0;
         C.TX_Len := 0;
      end if;
   end Flush_Conn;

   procedure Recycle_Slot (I : Slot_Index) is
   begin
      if Conns (I).Active then
         NC.Close (Conns (I).Stream, Net_EP);
         Conns (I).Active := False;
         Conns (I).Close_After := False;
         Conns (I).RX_Len := 0;
         Conns (I).TX_Off := 0;
         Conns (I).TX_Len := 0;
         declare
            Pos : constant Natural := Conns (I).Active_Pos;
         begin
            if Pos in 1 .. Active_Conns then
               if Pos < Active_Conns then
                  declare
                     Moved : constant Slot_Index := Active_List (Active_Conns);
                  begin
                     Active_List (Pos) := Moved;
                     Conns (Moved).Active_Pos := Pos;
                  end;
               end if;
               Active_Conns := Active_Conns - 1;
            end if;
            Conns (I).Active_Pos := 0;
         end;
         NC.Reset (Conns (I).Stream);
         if Free_Top < Max_Conns then
            Free_Top := Free_Top + 1;
            Free_Stack (Free_Top) := I;
         end if;
         Top_Up_Offers;
      end if;
   end Recycle_Slot;

   procedure Build_Response
     (C          : in out Conn_Slot;
      Status_Ln  : String;
      CType      : String;
      Body_Text  : String;
      Keep_Alive : Boolean)
   is
      Conn_Hdr : constant String :=
        (if Keep_Alive then "keep-alive" else "close");
   begin
      Queue_TX
        (C,
         "HTTP/1.1 " & Status_Ln & ASCII.CR & ASCII.LF &
         "Content-Type: " & CType & ASCII.CR & ASCII.LF &
         "Content-Length: " & Trim_Img (Unsigned_64 (Body_Text'Length)) & ASCII.CR & ASCII.LF &
         "Connection: " & Conn_Hdr & ASCII.CR & ASCII.LF &
         ASCII.CR & ASCII.LF);
      Queue_TX (C, Body_Text);
   end Build_Response;

   procedure Handle_Request
     (C   : in out Conn_Slot;
      Req : String)
   is
      --  Parse first line: METHOD SP PATH SP VERSION CRLF
      SP1  : Natural := 0;
      SP2  : Natural := 0;
      EOL  : Natural := Req'Last;
   begin
      for P in Req'Range loop
         if Req (P) = ASCII.CR or else Req (P) = ASCII.LF then
            EOL := P - 1;
            exit;
         end if;
         if Req (P) = ' ' then
            if SP1 = 0 then
               SP1 := P;
            elsif SP2 = 0 then
               SP2 := P;
            end if;
         end if;
      end loop;

      if SP1 = 0 or else SP2 <= SP1 + 1 then
         Build_Response (C, "400 Bad Request", "text/plain", "Bad Request", False);
         C.Close_After := True;
         return;
      end if;

      declare
         Path       : constant String := Req (SP1 + 1 .. SP2 - 1);
         Is_HTTP10  : constant Boolean :=
           EOL >= SP2 + 8 and then Req (SP2 + 1 .. SP2 + 8) = "HTTP/1.0";
         Want_Close : constant Boolean :=
           Is_HTTP10 or else Contains_CI (Req, "connection: close");
         Keep_Alive : constant Boolean := not Want_Close;
      begin
         Total_Reqs := Total_Reqs + 1;
         if Want_Close then
            C.Close_After := True;
         end if;

         if Path = "/" or else Path = "/health" then
            Build_Response (C, "200 OK", "text/plain", "OK", Keep_Alive);

         elsif Path = "/static/cached" then
            Build_Response
              (C, "200 OK", "application/octet-stream",
               Static_Data (1 .. Static_Len), Keep_Alive);

         elsif Path = "/static/disk" then
            declare
               Buf : String (1 .. Static_Cap);
               Len : Natural;
               OK  : Boolean;
            begin
               Read_FS_File ("@nvme:0/www/payload.bin", Buf, Len, OK);
               if OK then
                  FS_Reads := FS_Reads + 1;
                  Build_Response
                    (C, "200 OK", "application/octet-stream",
                     Buf (1 .. Len), Keep_Alive);
               else
                  Build_Response (C, "404 Not Found", "text/plain", "No disk fixture", Keep_Alive);
               end if;
            end;

         elsif Path = "/metrics" then
            declare
               Up : constant Unsigned_64 := CuBit.Monotonic.Milliseconds - Start_MS;
               JS : constant String :=
                 "{""total_requests"":" & Trim_Img (Total_Reqs) &
                 ",""active_conns"":" & Trim_Img (Unsigned_64 (Active_Conns)) &
                 ",""peak_conns"":" & Trim_Img (Unsigned_64 (Peak_Conns)) &
                 ",""accepted_conns"":" & Trim_Img (Accepted_Conns) &
                 ",""fs_reads"":" & Trim_Img (FS_Reads) &
                 ",""bytes_rx"":" & Trim_Img (Bytes_RX) &
                 ",""bytes_tx"":" & Trim_Img (Bytes_TX) &
                 ",""uptime_ms"":" & Trim_Img (Up) & "}";
            begin
               Build_Response (C, "200 OK", "application/json", JS, Keep_Alive);
            end;

         elsif Path = "/shutdown" then
            Build_Response (C, "200 OK", "text/plain", "BYE", False);
            C.Close_After := True;
            Shutting_Down := True;

         else
            Build_Response (C, "404 Not Found", "text/plain", "Not Found", Keep_Alive);
         end if;
      end;
   end Handle_Request;

   procedure Drain_Requests (C : in out Conn_Slot; Progressed : in out Boolean) is
   begin
      loop
         exit when C.RX_Len < 4;
         --  Don't queue another response if TX buffer doesn't have headroom.
         exit when TX_Cap - C.TX_Len < 5_120;
         declare
            Found : Natural := 0;
         begin
            for P in 1 .. C.RX_Len - 3 loop
               if C.RX (P) = ASCII.CR and then C.RX (P + 1) = ASCII.LF
                 and then C.RX (P + 2) = ASCII.CR and then C.RX (P + 3) = ASCII.LF
               then
                  Found := P + 3;
                  exit;
               end if;
            end loop;
            exit when Found = 0;

            Handle_Request (C, C.RX (1 .. Found));
            Progressed := True;
            declare
               Rem_N : constant Natural := C.RX_Len - Found;
            begin
               if Rem_N > 0 then
                  C.RX (1 .. Rem_N) := C.RX (Found + 1 .. C.RX_Len);
               end if;
               C.RX_Len := Rem_N;
            end;
            Flush_Conn (C, Progressed);
            exit when C.Close_After;
         end;
      end loop;
   end Drain_Requests;

   procedure Accept_All (Progressed : in out Boolean) is
      Item  : NC.Arrival;
      Found : Boolean;
   begin
      loop
         NC.Take_Arrival (Listener, Item, Found);
         exit when not Found;
         if Offered_Flight > 0 then
            Offered_Flight := Offered_Flight - 1;
         end if;
         if Item.Buffer in Slot_Index then
            declare
               Idx : constant Slot_Index := Item.Buffer;
            begin
               Conns (Idx).Active := True;
               Conns (Idx).Close_After := False;
               Conns (Idx).Stream.Handle := Item.Channel;
               Conns (Idx).RX_Len := 0;
               Conns (Idx).TX_Off := 0;
               Conns (Idx).TX_Len := 0;
               Accepted_Conns := Accepted_Conns + 1;
               Active_Conns := Active_Conns + 1;
               Active_List (Active_Conns) := Idx;
               Conns (Idx).Active_Pos := Active_Conns;
               if Active_Conns > Peak_Conns then
                  Peak_Conns := Active_Conns;
               end if;
               Progressed := True;
            end;
         end if;
         Top_Up_Offers;
      end loop;
   end Accept_All;

   function Any_Ready return Boolean is
   begin
      if NC.Has_Input (Listener) then
         return True;
      end if;
      for K in 1 .. Active_Conns loop
         declare
            I : constant Slot_Index := Active_List (K);
         begin
            if NC.Has_Input (Conns (I).Stream) then
               return True;
            end if;
            if Conns (I).TX_Off < Conns (I).TX_Len and then NC.Has_Room (Conns (I).Stream) then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Any_Ready;

   Offered_N : Natural := 0;
begin
   if Startup.Logstore.Present then
      CuBit.Console_Route.Route_Named ("logstore");
   end if;

   --  Pre-allocate a 2-page reusable loan for /static/disk reads and load the
   --  cached payload from @nvme:0/www/payload.bin if present.
   if Startup.Filesystem.Present then
      CuBit.Memory_Loans.Create_Mapped (2, FS_Loan, FS_Loan_OK);
      if FS_Loan_OK then
         declare
            OK : Boolean;
         begin
            Read_FS_File ("@nvme:0/www/payload.bin", Static_Data, Static_Len, OK);
            if OK and then Static_Len > 0 then
               Say ("loaded static fixture " & Trim_Img (Unsigned_64 (Static_Len)) & " bytes");
            else
               Static_Len := 1024;
            end if;
         end;
      else
         Static_Len := 1024;
      end if;
   else
      Static_Len := 1024;
   end if;

   NC.Create_Arena (Arena, Net_EP, Ring_Size, Ring_Size, Max_Conns + 1, Arena_OK);
   if not Arena_OK then
      Say ("FAIL: Create_Arena failed");
      return;
   end if;

   NC.Prepare (Listener, Arena, 0, 0, Net_EP);
   --  Wait briefly for DHCP/interface bringup before binding 10.0.2.15:8080.
   for Attempt in 1 .. 100 loop
      pragma Unreferenced (Attempt);
      NC.Open (Listener, Net_EP, "@net:tcp-listen:10.0.2.15:8080",
               CuBit.Monotonic.Milliseconds + 2_000, Opened);
      exit when Opened;
      CuBit.Waits.Sleep_For (100);
      NC.Reset (Listener);
   end loop;

   if not Opened then
      Say ("FAIL: could not bind @net:tcp-listen:10.0.2.15:8080");
      return;
   end if;

   --  Prepare all 1,020 connection slots and pre-offer the first batch.
   for I in reverse Slot_Index loop
      declare
         Bit : constant NC.Wait_Bit := 1 + ((I - 1) mod 63);
      begin
         NC.Prepare (Conns (I).Stream, Arena, I, Bit, Net_EP);
         Free_Top := Free_Top + 1;
         Free_Stack (Free_Top) := I;
      end;
   end loop;
   Top_Up_Offers;

   Say ("READY 10.0.2.15:8080 slots=" & Trim_Img (Unsigned_64 (Max_Conns)) &
        " offered=" & Trim_Img (Unsigned_64 (Offered_Flight)));

   --  Zero-blocking O(active) async reactor loop.
   loop
      declare
         Progressed : Boolean := False;
         K          : Natural := 1;
      begin
         Accept_All (Progressed);

         while K <= Active_Conns loop
            declare
               I         : constant Slot_Index := Active_List (K);
               Recycled  : Boolean := False;
            begin
               Flush_Conn (Conns (I), Progressed);

               if Conns (I).Close_After then
                  if Conns (I).TX_Off = Conns (I).TX_Len or else NC.Failed (Conns (I).Stream) then
                     Recycle_Slot (I);
                     Recycled := True;
                     Progressed := True;
                  end if;
               else
                  declare
                     Got : Natural := 0;
                  begin
                     if Conns (I).RX_Len < RX_Cap then
                        NC.Read
                          (Conns (I).Stream,
                           Conns (I).RX (Conns (I).RX_Len + 1)'Address,
                           RX_Cap - Conns (I).RX_Len,
                           Got);
                        if Got > 0 then
                           Conns (I).RX_Len := Conns (I).RX_Len + Got;
                           Bytes_RX := Bytes_RX + Unsigned_64 (Got);
                           Progressed := True;
                        end if;
                     end if;

                     Drain_Requests (Conns (I), Progressed);

                     if Conns (I).Close_After
                       and then (Conns (I).TX_Off = Conns (I).TX_Len or else NC.Failed (Conns (I).Stream))
                     then
                        Recycle_Slot (I);
                        Recycled := True;
                        Progressed := True;
                     elsif Got = 0 and then Conns (I).RX_Len < RX_Cap
                       and then NC.Final (Conns (I).Stream)
                       and then (Conns (I).TX_Off = Conns (I).TX_Len or else NC.Failed (Conns (I).Stream))
                     then
                        Recycle_Slot (I);
                        Recycled := True;
                        Progressed := True;
                     end if;
                  end;
               end if;
               if not Recycled then
                  K := K + 1;
               end if;
            end;
         end loop;

         exit when Shutting_Down and then Active_Conns = 0;

         if not Progressed then
            NC.Want (Listener, NCL.Want_Readable);
            for A_Idx in 1 .. Active_Conns loop
               declare
                  I : constant Slot_Index := Active_List (A_Idx);
               begin
                  if Conns (I).TX_Off < Conns (I).TX_Len then
                     NC.Want (Conns (I).Stream, NCL.Want_Readable or NCL.Want_Writable);
                  else
                     NC.Want (Conns (I).Stream, NCL.Want_Readable);
                  end if;
               end;
            end loop;

            if not Any_Ready then
               declare
                  Ign : Activity_Result;
                  pragma Unreferenced (Ign);
               begin
                  Ign := Wait_For_Activity_Until (CuBit.Monotonic.Milliseconds + 100);
               end;
            end if;
         end if;
      end;
   end loop;

   NC.Close (Listener, Net_EP);
   NC.Release_Arena (Arena, Net_EP, Arena_OK);
   Say ("DONE reqs=" & Trim_Img (Total_Reqs) &
        " accepted=" & Trim_Img (Accepted_Conns) &
        " peak_conns=" & Trim_Img (Unsigned_64 (Peak_Conns)) &
        " fs_reads=" & Trim_Img (FS_Reads) &
        " rx=" & Trim_Img (Bytes_RX) &
        " tx=" & Trim_Img (Bytes_TX));
end Main;
