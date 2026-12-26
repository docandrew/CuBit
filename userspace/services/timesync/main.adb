pragma Ada_2022;
with CuBit.Foundation;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Process_Calls;
with CuBit.Log;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;
with CuBit.Handles;
with Startup;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Net_Channels;
with CuBit.Settings;
with CuBit.Clocks;
with CuBit.Clock_Control; use CuBit.Clock_Control;
with CuBit.Clock_Control.Client;
with SNTP;
with Server_List;
with Nonces;
with CuBit.Monotonic;

--  SNTP time synchronization. Queries the servers named by the time.servers
--  setting over peer-bound UDP channels, requires agreement among a
--  majority of at least two, and submits the combined estimate to
--  clock.svc through the separately authorized clock-control endpoint.
--  clock.svc applies its own floor, step bound and authentication policy.
procedure Main is

   package RT       renames CuBit.Foundation.Runtime;
   package Channels renames CuBit.Net_Channels;

   Network    : constant CuBit.Handles.Endpoint := Startup.Ntp;
   OK_Label   : constant Unsigned_32 := 16#F000#;
   Open_Label : constant Unsigned_32 := 16#0420#;

   Default_Poll_Seconds : constant := 1_024;
   Minimum_Poll_Seconds : constant := 64;
   Maximum_Poll_Seconds : constant := 86_400;
   First_Retry_Seconds  : constant := 16;
   Initial_Delay_Ms     : constant CuBit.Foundation.Milliseconds := 3_000;
   Reply_Timeout_MS     : constant := 2_000;
   Buffer_Size          : constant := 4_096;
   Ring_Size            : constant := 4_096;

   Buffer_Address  : System.Address := System.Null_Address;
   Arena           : Channels.Arena;
   Stream          : Channels.Stream;
   Arena_Ready     : Boolean := False;
   Granted         : Boolean := False;
   Hardware_Nonces : Boolean := False;

   --  Servers that answered Kiss-o'-Death are not asked again until the
   --  setting changes or the service restarts (RFC 4330 section 8).
   Kissed       : array (1 .. SNTP.Maximum_Servers) of Boolean := [others => False];
   Last_Setting : String (1 .. 256) := [others => ' '];
   Last_Length  : Natural := 0;
   Failures     : Natural := 0;
   Next_Poll_Ms : CuBit.Foundation.Milliseconds := 0;

   function Add_Ms
     (Base      : CuBit.Foundation.Milliseconds;
      Offset_Ms : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      use type CuBit.Foundation.Milliseconds;
      Max_Finite : constant CuBit.Foundation.Milliseconds :=
        CuBit.Foundation.Milliseconds'Last - 1;
   begin
      if Base >= Max_Finite or else Offset_Ms > Max_Finite - Base then
         return Max_Finite;
      else
         return Base + Offset_Ms;
      end if;
   end Add_Ms;

   --  time.servers into Data (Found False when absent or refused).
   procedure Servers_Setting (Data : out String; Length : out Natural; Found : out Boolean) is
      use all type CuBit.Settings.Outcome;
      Stored : constant Startup.Settings.Time_Servers.Reading := Startup.Settings.Time_Servers.Read;
   begin
      Data := [others => ' '];
      Length := 0;
      Found := Stored.Kind = Present and then Stored.Item.Length in 1 .. Data'Length;
      if Found then
         Length := Stored.Item.Length;
         Data (Data'First .. Data'First + Length - 1) := CuBit.Settings.Image (Stored.Item);
      end if;
   end Servers_Setting;

   function Poll_Seconds return Unsigned_64 is
      use all type CuBit.Settings.Outcome;
      Stored : constant Startup.Settings.Time_Poll_Seconds.Reading := Startup.Settings.Time_Poll_Seconds.Read;
   begin
      return (if Stored.Kind = Present
                and then Unsigned_64 (Stored.Item) in Minimum_Poll_Seconds .. Maximum_Poll_Seconds
              then Unsigned_64 (Stored.Item) else Default_Poll_Seconds);
   end Poll_Seconds;

   procedure Channel_Call (Label : Unsigned_32; Length : Unsigned_8;
                           W0, W1, W2, W3 : Unsigned_64; Reply : out Message) is
   begin
      Reply := NULL_MESSAGE;
      Reply.tag.label := Label;
      Reply.tag.length := Length;
      Reply.words := [W0, W1, W2, W3];
      Reply.tag := capCall (Network, Reply, CuBit.Messages.Deadline_After (5_000));
   end Channel_Call;

   procedure Query
     (Item : Server_List.Server; Result : out SNTP.Estimate;
      Status : out SNTP.Rejection; Reached : out Boolean)
   is
      Buffer : SNTP.Byte_Array (1 .. Buffer_Size)
        with Import, Address => Buffer_Address;
      Scheme : String (1 .. Server_List.Maximum_Scheme_Length);
      Scheme_Length : Natural;
      Reply : Message;
      Nonce : constant Unsigned_64 := Nonces.Next;
      Sent, Received : Unsigned_64;
      Delivered, Ready, Truncated, Found : Boolean;
      Got : Natural;
   begin
      Result := (others => <>);
      Status := SNTP.Wrong_Length;
      Reached := False;
      Server_List.Scheme (Item, Scheme, Scheme_Length);
      Channels.Reset (Stream);
      declare
         Name : String (1 .. Scheme_Length) with Import,
           Address => Stream.Base + Storage_Offset (Channels.Layout.Target_At);
      begin
         Name := Scheme (1 .. Scheme_Length);
      end;
      Channel_Call (Open_Label, Unsigned_8 (Scheme_Length), Stream.Arena,
                    Unsigned_64 (Stream.Buffer), 0, 0, Reply);
      if Reply.tag.label /= OK_Label then
         CuBit.Log.Warning ("timesync: cannot open " & Scheme (1 .. Scheme_Length));
         return;
      end if;
      Stream.Handle := Reply.words (0);
      Buffer (1 .. SNTP.Packet_Length) := SNTP.Request (Nonce);
      Sent := CuBit.Monotonic.Milliseconds;
      Channels.Send_Datagram (Stream, Buffer_Address, SNTP.Packet_Length, Delivered);
      if Delivered then
         --  Read more than a bare packet so extension fields are detected
         --  (and rejected) rather than silently truncated.
         Channels.Await (Stream, Network, Channels.Layout.Want_Readable,
                         Sent + Reply_Timeout_MS, Ready);
         Channels.Receive_Datagram (Stream, Buffer_Address, 512, Got, Truncated, Found);
         Received := CuBit.Monotonic.Milliseconds;
         if Ready and then Found and then not Truncated then
            Reached := True;
            SNTP.Evaluate (Buffer (1 .. Got), Nonce, Sent, Received, Result, Status);
         end if;
      end if;
      Channels.Close (Stream, Network);
      if not Reached then
         CuBit.Log.Warning ("timesync: no reply from " & Scheme (1 .. Scheme_Length));
      end if;
   end Query;

   --  One poll of every configured server. True when the clock accepted
   --  the combined estimate.
   function Poll return Boolean is
      Text : String (1 .. 256);
      Length : Natural;
      Found, Parsed : Boolean;
      Servers : Server_List.Server_Array;
      Count : SNTP.Server_Count;
      Estimates : SNTP.Estimate_Array := [others => <>];
      Usable : SNTP.Server_Count := 0;
      Combined : SNTP.Estimate;
      Agreeing : SNTP.Server_Count;
      Agreed, Submitted : Boolean;
      Result : Outcome;
      Quality : CuBit.Clocks.Time_Quality;
      Before, After : CuBit.Clocks.Snapshot;
      Before_OK, After_OK : Boolean;
      use type SNTP.Rejection;
   begin
      Servers_Setting (Text, Length, Found);
      if not Found then
         CuBit.Log.Warning ("timesync: time.servers not set; not synchronizing");
         return False;
      end if;
      if Length /= Last_Length or else Text (1 .. Length) /= Last_Setting (1 .. Length) then
         Kissed := [others => False];
         Last_Setting (1 .. Length) := Text (1 .. Length);
         Last_Length := Length;
      end if;
      Server_List.Parse (Text (1 .. Length), Servers, Count, Parsed);
      if not Parsed then
         CuBit.Log.Warning ("timesync: time.servers is malformed; not synchronizing");
         return False;
      end if;
      for I in 1 .. Count loop
         if not Kissed (I) then
            declare
               One : SNTP.Estimate;
               Status : SNTP.Rejection;
               Reached : Boolean;
            begin
               Query (Servers (I), One, Status, Reached);
               if Reached and then Status = SNTP.Accepted then
                  Usable := Usable + 1;
                  Estimates (Usable) := One;
               elsif Reached then
                  CuBit.Log.Info ("timesync: server " & Servers (I).Host (1 .. Servers (I).Length) &
                              " reply rejected: " & SNTP.Name (Status));
                  if Status = SNTP.Kiss_Of_Death then
                     Kissed (I) := True;
                  end if;
               end if;
            end;
         end if;
      end loop;
      SNTP.Combine (Estimates, Usable, Combined, Agreeing, Agreed);
      if not Agreed then
         CuBit.Log.Warning ("timesync: no majority agreement among" & Usable'Image &
                     " usable replies");
         return False;
      end if;
      CuBit.Clocks.Read (Startup.Clock, Before, Before_OK);
      CuBit.Clock_Control.Client.Submit
        (Startup.Clock_Control,
         (UTC_MS => Combined.UTC_MS,
          Observed_Monotonic_MS => Combined.Observed_MS,
          Uncertainty_MS => Combined.Uncertainty_MS,
          Sources => Agreeing,
          Authenticated => False),
         Result, Quality, Submitted);
      if not Submitted then
         CuBit.Log.Warning ("timesync: clock refused the adjustment request");
         return False;
      end if;
      CuBit.Log.Info ("timesync: " & Agreeing'Image & " of" & Count'Image &
                  " servers agree, uncertainty" & Combined.Uncertainty_MS'Image &
                  " ms; clock: " & Name (Result));
      if Result = Stepped then
         CuBit.Clocks.Read (Startup.Clock, After, After_OK);
         if Before_OK and then After_OK then
            CuBit.Log.Info ("timesync: clock stepped from UTC" & Before.UTC_Seconds'Image &
                        " to" & After.UTC_Seconds'Image & " quality " &
                        CuBit.Clocks.Name (After.Quality));
         end if;
      end if;
      return Result = Stepped;
   end Poll;

   procedure Init_Timesync (OK : out Boolean) is
      Allocation : Unsigned_64;
   begin
      CuBit.Log.Info ("timesync: started");
      Allocation := CuBit.Process_Calls.Grow_Heap (Buffer_Size);
      if Allocation = Unsigned_64'Last then
         CuBit.Log.Warning ("timesync: buffer allocation failed");
         OK := False;
         return;
      end if;
      Buffer_Address := To_Address (Integer_Address (Allocation));
      Channels.Create_Arena
        (Arena, Network, Ring_Size, Ring_Size, 1, Granted);
      if not Granted then
         CuBit.Log.Warning ("timesync: no network authority; exiting");
         OK := False;
         return;
      end if;
      Arena_Ready := True;
      Channels.Prepare (Stream, Arena, 0, 0, Network);
      Nonces.Initialize (Hardware_Nonces);
      if not Hardware_Nonces then
         CuBit.Log.Warning ("timesync: RDRAND unavailable; using weaker TSC-derived nonces");
      end if;
      CuBit.Log.Info ("timesync: network ready; first poll in 3 s");
      --  Give netmgr a moment to configure the interface before the first poll.
      --  Schedule via Next_Poll_Ms so Stop wakes immediately during the delay.
      Next_Poll_Ms := Add_Ms (RT.Now_Ms, Initial_Delay_Ms);
      OK := True;
   end Init_Timesync;

   procedure Timesync_Tick
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
      use type CuBit.Foundation.Milliseconds;
      Wait_Seconds : Unsigned_64;
   begin
      if Now < Next_Poll_Ms then
         return;
      end if;
      if Poll then
         Failures := 0;
         --  Spread polls from many machines: up to 63 s of jitter.
         Wait_Seconds := Poll_Seconds + (Nonces.Next and 63);
      else
         Failures := Natural'Min (Failures + 1, 16);
         Wait_Seconds := Unsigned_64'Min
           (Poll_Seconds, First_Retry_Seconds * 2 ** Natural'Min (Failures - 1, 10));
      end if;
      Next_Poll_Ms := Add_Ms
        (RT.Now_Ms, CuBit.Foundation.Milliseconds (Wait_Seconds * 1_000));
   end Timesync_Tick;

   function Timesync_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      pragma Unreferenced (Now);
   begin
      return Next_Poll_Ms;
   end Timesync_Deadline;

   procedure Quiesce_Timesync is
      Released : Boolean;
      pragma Warnings (Off, Released);
   begin
      if RT.Stop_Requested then
         CuBit.Log.Info ("timesync: stop requested; exiting");
      end if;
      if Stream.Handle /= 0 then
         Channels.Close (Stream, Network);
      end if;
      if Arena_Ready then
         Arena_Ready := False;
         Channels.Release_Arena (Arena, Network, Released);
      end if;
   end Quiesce_Timesync;

   package Timesync_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.No_Role,
      Max_Carried_Handles       => 0,
      Route_Console_To_Logstore => True,
      Init                      => Init_Timesync,
      Handle_Request            => CuBit.Foundation.Lifecycle.Refuse_Unexpected_Request,
      Tick                      => Timesync_Tick,
      Next_Deadline             => Timesync_Deadline,
      Quiesce                   => Quiesce_Timesync);

begin
   Timesync_Service.Run;
end Main;
