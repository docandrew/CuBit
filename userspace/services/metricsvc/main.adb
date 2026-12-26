pragma Ada_2022;
with CuBit.Foundation;
with CuBit.Foundation.Service;
with Interfaces; use Interfaces;
with System;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with CuBit.Metric_Records;
with CuBit.Metric_Protocol; use CuBit.Metric_Protocol;
with CuBit.Metric_Query_Pages;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Control_Events;
with CuBit.Process_IDs.Text;
with CuBit.Log_Sources;
with CuBit.Refusal_Notes;
with CuBit.Log;
with Metric_Store;
with Metric_Raw_Query;
with Metric_Series;
with Metric_Outlets;
with Metric_Sources;
with Metric_Scopes;
with Metric_Reads;
with Metric_Subscriptions;

--  metrics.svc (MET-001, MET-002): typed metric collection and the series
--  store. Each declared com.cubit-os.stdmetric outlet's ring is accepted
--  here and drained into Metric_Series every Metric_Outlets.Drain_Interval_Ms;
--  the launchers' registrar channels say who each publisher is
--  (Metric_Sources); procmgr installs each reader's read scopes
--  (Metric_Scopes) and readers query the store through a lent page
--  (List_Series, Read_Range, Read_Window). The older page publication
--  (Publish_Batch, Query_Summaries, Query_Raw over Metric_Store) is kept
--  for its existing users. Every request is authenticated by the
--  kernel-stamped peer and tag, gated by May_Invoke, and every grant
--  acquisition is returned before the reply.
with Startup;
with CuBit.Monotonic;
procedure Main is
   package Loans renames CuBit.Memory_Loans;
   package MO renames CuBit.Handles.Memory_Objects;
   package Records renames CuBit.Metric_Records;
   package Pages renames CuBit.Metric_Query_Pages;
   package Channels renames CuBit.Channels;

   --  With no outlet open, wake only to advance the lease clock.
   Idle_Wake_Ms : constant Unsigned_64 := 1_000;
   Service_Name : constant String := "metrics";

   Store : Metric_Store.Store;
   Series : Metric_Series.Store;
   Outlets : Metric_Outlets.Table;
   Sources : Metric_Sources.Table;
   Scopes : Metric_Scopes.Table;
   --  Push subscriptions (DESIGN-metrics-push.md, CuBit.Metric_Updates).
   Fanout : Metric_Subscriptions.Table;
   From : Process_ID;
   Request, Response : Message;
   Known, Acquired, Pending : Boolean;
   Now_Ms, Ignore, Mapped_Bytes : Unsigned_64;
   Op : Operation := Publish_Batch;
   Result : Status;
   Loan_Mem : MO.Memory := MO.No_Memory;
   Address : System.Address;
   Batch : Records.Page_Words;
   Outcome : Metric_Store.Ingest_Outcome;
   Rows : Summary_Page;
   Written : Row_Count;
   Next : Metric_Store.Series_Cursor;
   Raw_Rows : Raw_Page;
   Raw_Written : Raw_Row_Count;
   Raw_Next, Raw_Gap : Unsigned_64;
   Raw_Valid : Boolean;
   Query : Pages.Page;
   Reported_Totals : Metric_Outlets.Totals;
   Reply_Words : MessageWords := [others => 0];
   --  A ring still held elements after the last pass: look again at once.
   Backlog : Boolean := False;

   function Valid_Batch_Length (Bytes : Unsigned_64) return Boolean is
     (Bytes mod Records.Slot_Bytes = 0 and then
      Bytes in Records.Batch_Bytes (Records.Batch_Record_Count'First) ..
               Records.Batch_Bytes (Records.Batch_Record_Count'Last));
   function Decimal (Value : Unsigned_64) return String;
   function Decimal (Value : Unsigned_64) return String is
      Text : constant String := Value'Image;
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Decimal;

   --  A refusal, logged once per reader and operation (CAP-003).
   procedure Report_Refusal (Reader : Process_ID; What : String);
   procedure Report_Refusal (Reader : Process_ID; What : String) is
      Who : constant String := CuBit.Process_IDs.Text.Image (Reader);
   begin
      CuBit.Refusal_Notes.Warn_Once
        (Service_Name, Who & " " & What,
         "process " & Who & " " & What & ": outside the read scopes its manifest declares (metrics-scope)");
   end Report_Refusal;

   --  The reader's page, privately: map offered CAP_MEMORY, copy in, answer,
   --  copy out, close. Done False when no valid page was offered.
   generic
      with procedure Answer (Item : in out Pages.Page);
   procedure With_Page (Reader : Process_ID; Done : out Boolean);
   procedure With_Page (Reader : Process_ID; Done : out Boolean) is
      Mem : MO.Memory;
      Base : System.Address;
      Bytes : Unsigned_64;
      OK : Boolean;
   begin
      Done := False;
      Loans.Map_Offered (Reader, Pages.Page_Bytes, Writable => True,
                         Mem => Mem, Base => Base, Mapped_Bytes => Bytes, OK => OK);
      if not OK then
         return;
      end if;
      declare
         Shared : Pages.Page with Import, Address => Base;
      begin
         Query := Shared;
         Answer (Query);
         Shared := Query;
      end;
      Loans.Close_Mapped (Mem);
      Done := True;
   end With_Page;

   procedure List_Answer (Item : in out Pages.Page);
   procedure List_Answer (Item : in out Pages.Page) is
   begin
      Metric_Reads.List (Series, Scopes, To_Word (From), Request.words (1), Item,
                         Reply_Words (0), Reply_Words (1), Result);
   end List_Answer;
   procedure Range_Answer (Item : in out Pages.Page);
   procedure Range_Answer (Item : in out Pages.Page) is
   begin
      Metric_Reads.Read_Range (Series, Scopes, To_Word (From), Request.words (1), Request.words (2),
                               Request.words (3), Item, Reply_Words (0), Reply_Words (1), Reply_Words (2),
                               Reply_Words (3), Result);
   end Range_Answer;
   procedure Window_Answer (Item : in out Pages.Page);
   procedure Window_Answer (Item : in out Pages.Page) is
   begin
      Metric_Reads.Read_Window (Series, Scopes, To_Word (From), Request.words (1), Request.words (2),
                                Request.words (3), Item, Reply_Words (0), Result);
   end Window_Answer;
   procedure Subscribe_Answer (Item : in out Pages.Page);
   procedure Subscribe_Answer (Item : in out Pages.Page) is
   begin
      Metric_Subscriptions.Subscribe (Fanout, Scopes, From, Request.words (1), Metric_Reads.Selector_Of (Item), Result);
   end Subscribe_Answer;
   procedure List_Page is new With_Page (List_Answer);
   procedure Subscribe_Page is new With_Page (Subscribe_Answer);
   procedure Range_Page is new With_Page (Range_Answer);
   procedure Window_Page is new With_Page (Window_Answer);

   --  procmgr's scope list for one process (Set_Scopes).
   procedure Install_Scopes (Process, Count : Unsigned_64; Done : out Boolean);
   procedure Install_Scopes (Process, Count : Unsigned_64; Done : out Boolean) is
      Prefixes : Metric_Scopes.Prefix_List (1 .. Natural (Unsigned_64'Min (Count, Maximum_Scopes)));
      Accepted : Boolean := True;
      Mem : MO.Memory;
      Base : System.Address;
      Bytes : Unsigned_64;
      OK : Boolean;
   begin
      Done := False;
      if Count > Maximum_Scopes or else Process = 0 then
         return;
      end if;
      if Count = 0 then
         Metric_Scopes.Revoke (Scopes, Process);
         Done := True;
         return;
      end if;
      Loans.Map_Offered (From, Count * Scope_Entry_Bytes, Writable => False,
                         Mem => Mem, Base => Base, Mapped_Bytes => Bytes, OK => OK);
      if not OK then
         return;
      end if;
      declare
         Shared : constant array (0 .. Natural (Count) * Scope_Entry_Bytes - 1) of Unsigned_8
           with Import, Address => Base;
      begin
         for I in Prefixes'Range loop
            declare
               Base_Off : constant Natural := (I - 1) * Scope_Entry_Bytes;
               Length : constant Natural := Natural (Shared (Base_Off + 1));
            begin
               if Shared (Base_Off) /= Read_Right or else Length > Metric_Scopes.Maximum_Prefix then
                  Accepted := False;
               else
                  Prefixes (I).Length := Length;
                  for C in 1 .. Length loop
                     Prefixes (I).Text (C) := Character'Val (Shared (Base_Off + Scope_Prefix_At + C - 1));
                  end loop;
               end if;
            end;
         end loop;
      end;
      Loans.Close_Mapped (Mem);
      if Accepted then
         Metric_Scopes.Set (Scopes, Process, Prefixes, Done);
      end if;
   end Install_Scopes;

   --  The outlets' accounting changed: one record says what.
   procedure Report_Accounting;
   procedure Report_Accounting is
      Now_Totals : constant Metric_Outlets.Totals := Metric_Outlets.Accounting (Outlets);
   begin
      if Now_Totals.Malformed /= Reported_Totals.Malformed or else
        Now_Totals.Unknown_Key /= Reported_Totals.Unknown_Key or else
        Now_Totals.Refused_Outlets /= Reported_Totals.Refused_Outlets
      then
         CuBit.Log.Warning
           ("metricsvc: elements malformed=" & Decimal (Now_Totals.Malformed) &
            " for undescribed or refused series=" & Decimal (Now_Totals.Unknown_Key) &
            " outlets refused=" & Decimal (Now_Totals.Refused_Outlets) &
            " series refused=" & Decimal (Metric_Series.Series_Refused (Series)));
         Reported_Totals := Now_Totals;
      end if;
   end Report_Accounting;

   procedure Serve_Store_Read;
   procedure Serve_Store_Read is
      Done : Boolean;
   begin
      --  The latest samples first.
      Metric_Outlets.Drain (Outlets, Series, Sources, Fanout, Scopes, Now_Ms, Pending);
      Reply_Words := [others => 0];
      Result := Unavailable;
      case Op is
         when List_Series => List_Page (From, Done);
         when Read_Range => Range_Page (From, Done);
         when others => Window_Page (From, Done);
      end case;
      if not Done then
         Result := Invalid_Request;
      elsif Result = Out_Of_Scope then
         Report_Refusal (From, Operation'Image (Op));
      elsif Result = OK then
         Response.words := Reply_Words;
      end if;
   end Serve_Store_Read;
   procedure Init_Metrics (OK : out Boolean) is
   begin
      CuBit.Log.Info ("metricsvc: typed metrics ready; series store in RAM, outlets drained every" &
                      Metric_Outlets.Drain_Interval_Ms'Image & " ms");
      Now_Ms := CuBit.Monotonic.Milliseconds;
      OK := True;
   end Init_Metrics;

   procedure On_Metrics_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Metric_Sources.Ended (Sources, Item);
      Metric_Outlets.Ended (Outlets, Series, Sources, Fanout, Scopes, Item, Now_Ms);
      Metric_Subscriptions.Ended (Fanout, Item);
   end On_Metrics_Event;

   procedure Handle_Metrics_Request
     (Caller  : Process_ID;
      Req     : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      From := Caller;
      Request := Req;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Metric_Store.Advance_Time (Store, Now_Ms);
      Metric_Sources.Drain (Sources, Pending);
      if Request.tag.label = CuBit.Channel_Protocol.OP_OPEN_PRODUCING then
         if From /= No_Process and then CuBit.Log_Sources.Is_Registrar (Request.authorityTag) then
            Metric_Sources.Open (Sources, From, Request.authorityTag, Request, Response);
         elsif From /= No_Process and then Is_Publisher (Request.authorityTag) then
            Metric_Outlets.Open (Outlets, From, Request.authorityTag, Request, Now_Ms, Response);
         else
            Response := Channels.Refusal_Reply (CuBit.Channel_Protocol.Unsupported);
         end if;
         Ignore := Channels.Reply_Open (From, Response);
      elsif Request.tag.label = CuBit.Channel_Protocol.OP_OPEN_CONSUMING then
         if From /= No_Process and then Is_Observer (Request.authorityTag) then
            Metric_Subscriptions.Open (Fanout, From, Request.authorityTag, Request, Response);
         else
            Response := Channels.Refusal_Reply (CuBit.Channel_Protocol.Unsupported);
         end if;
         Ignore := Channels.Reply_Open (From, Response);
      elsif Request.tag.label = CuBit.Channel_Protocol.OP_CLOSE then
         if Metric_Sources.Owns (Channels.Number_Of (Request)) then
            Metric_Sources.Close (Sources, From, Request);
         elsif Metric_Subscriptions.Owns (Channels.Number_Of (Request)) then
            Metric_Subscriptions.Close (Fanout, From, Request);
         else
            Metric_Outlets.Close (Outlets, Series, Sources, Fanout, Scopes, From, Request, Now_Ms);
         end if;
      elsif Request.tag.label = CuBit.Channel_Protocol.OP_KICK then
         null;
      else
         Response := NULL_MESSAGE;
         Known := False;
         for Candidate in Operation loop
            if Request.tag.label = Operation'Enum_Rep (Candidate) then
               Op := Candidate;
               Known := True;
            end if;
         end loop;
         Result := Denied;
         if From /= No_Process and then Known and then
           May_Invoke (Request.authorityTag, Op)
         then
            Result := Invalid_Request;
            if Request.tag.length = Message_Words and then
              Request.tag.protocol = 0 and then Request.tag.reserved = 0
            then
               case Op is
                  when Publish_Batch =>
                     if Request.words (3) = 0 and then
                       Valid_Batch_Length (Request.words (2))
                     then
                        Loans.Map_Offered (From, Request.words (2), Writable => False,
                                           Mem => Loan_Mem, Base => Address,
                                           Mapped_Bytes => Mapped_Bytes, OK => Acquired);
                        if Acquired then
                           Batch := [others => 0];
                           declare
                              Shared : Records.Page_Words
                                with Import, Address => Address;
                              Used : constant Records.Page_Word_Index :=
                                Natural (Request.words (2)) /
                                  Records.Bytes_Per_Word - 1;
                           begin
                              --  Validate only a private snapshot.
                              Batch (0 .. Used) := Shared (0 .. Used);
                           end;
                           Loans.Close_Mapped (Loan_Mem);
                           Metric_Store.Ingest
                             (Store, To_Word (From),
                              Request.authorityTag, Batch,
                              Request.words (2), Outcome);
                           Result := Outcome.Result;
                           if Result = OK then
                              Response.words :=
                                [Unsigned_64 (Outcome.Accepted),
                                 Unsigned_64 (Outcome.Rejected), 0, 0];
                           end if;
                        end if;
                     end if;
                  when Query_Summaries =>
                     if Request.words (0) <= Metric_Store.Series_Slots
                       and then Request.words (3) = Records.Page_Bytes
                     then
                        Loans.Map_Offered (From, Records.Page_Bytes, Writable => True,
                                           Mem => Loan_Mem, Base => Address,
                                           Mapped_Bytes => Mapped_Bytes, OK => Acquired);
                        if Acquired then
                           Metric_Store.Fill_Summaries
                             (Store,
                              Metric_Store.Series_Cursor (Request.words (0)),
                              Rows, Written, Next);
                           declare
                              Shared : Summary_Page
                                with Import, Address => Address;
                           begin
                              Shared := Rows;
                           end;
                           Loans.Close_Mapped (Loan_Mem);
                           Result := OK;
                           Response.words :=
                             [Unsigned_64 (Written), Unsigned_64 (Next),
                              Metric_Store.Series_Slots, 0];
                        end if;
                     end if;
                  when Query_Raw =>
                     if Request.words (0) /= 0 and then
                       Request.words (0) <= Metric_Store.History_Next (Store) and then
                       Request.words (3) = Records.Page_Bytes
                     then
                        Loans.Map_Offered (From, Records.Page_Bytes, Writable => True,
                                           Mem => Loan_Mem, Base => Address,
                                           Mapped_Bytes => Mapped_Bytes, OK => Acquired);
                        if Acquired then
                           Metric_Raw_Query.Fill (Store, Request.words (0),
                             Raw_Rows, Raw_Written, Raw_Next, Raw_Gap, Raw_Valid);
                           if Raw_Valid then
                              declare
                                 Shared : Raw_Page with Import, Address => Address;
                              begin
                                 Shared := Raw_Rows;
                              end;
                           end if;
                           Loans.Close_Mapped (Loan_Mem);
                           if Raw_Valid then
                              Result := OK;
                              Response.words := [Unsigned_64 (Raw_Written),
                                Raw_Next, Raw_Gap, Metric_Store.History_Dropped (Store)];
                           else Result := Unavailable;
                           end if;
                        else Result := Unavailable;
                        end if;
                     end if;
                  when List_Series | Read_Range | Read_Window =>
                     Serve_Store_Read;
                  when Subscribe =>
                     declare
                        Done : Boolean;
                     begin
                        Result := Unavailable;
                        Subscribe_Page (From, Done);
                        if not Done then
                           Result := Invalid_Request;
                        elsif Result = Out_Of_Scope then
                           Report_Refusal (From, "Subscribe");
                        end if;
                     end;
                  when Set_Scopes =>
                     declare
                        Done : Boolean;
                     begin
                        Install_Scopes (Request.words (0), Request.words (1), Done);
                        Result := (if Done then OK else Invalid_Request);
                     end;
                  when Revoke_Scopes =>
                     if Request.words (1 .. 3) = [0, 0, 0] then
                        Metric_Scopes.Revoke (Scopes, Request.words (0));
                        Result := OK;
                     end if;
               end case;
            end if;
         elsif Known and then From /= No_Process then
            CuBit.Refusal_Notes.Warn_Once
              (Service_Name, CuBit.Process_IDs.Text.Image (From) & " " & Operation'Image (Op),
               "process " & CuBit.Process_IDs.Text.Image (From) & " " & Operation'Image (Op) &
               ": its endpoint lacks the badge for it (the metrics-observer entry its manifest requests)");
         end if;
         Response.tag := (label => Status'Enum_Rep (Result),
                          length => Message_Words, protocol => 0, ipc => <>,
                          reserved => 0);
         Ignore := reply (From, Response);
      end if;
      Metric_Outlets.Drain (Outlets, Series, Sources, Fanout, Scopes, Now_Ms, Backlog);
      Metric_Subscriptions.Flush (Fanout);
      Report_Accounting;
   end Handle_Metrics_Request;

   procedure Tick_Metrics
     (Now_Tick : CuBit.Foundation.Milliseconds;
      Done     : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Now_Ms := Unsigned_64 (Now_Tick);
      Metric_Store.Advance_Time (Store, Now_Ms);
      Metric_Sources.Drain (Sources, Pending);
      Metric_Outlets.Drain (Outlets, Series, Sources, Fanout, Scopes, Now_Ms, Backlog);
      Metric_Subscriptions.Flush (Fanout);
      Report_Accounting;
   end Tick_Metrics;

   function Metrics_Deadline
     (Now_Tick : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      Cur : constant Unsigned_64 := Unsigned_64 (Now_Tick);
   begin
      if Backlog then
         return Now_Tick;
      end if;
      return CuBit.Foundation.Milliseconds
        (Cur + Unsigned_64'Min
           ((if Metric_Subscriptions.Active (Fanout) then Metric_Subscriptions.Live_Drain_Interval_Ms
             elsif Metric_Outlets.Open_Count (Outlets) > 0 then Metric_Outlets.Drain_Interval_Ms
             else Idle_Wake_Ms),
            Unsigned_64'Last - Cur));
   end Metrics_Deadline;

   package Metrics_Service is new CuBit.Foundation.Service
     (Service_Role           => CuBit.Foundation.Role_ID (Publisher_Service_Role),
      Max_Carried_Handles    => 4,
      Deliver_Control_Events => True,
      Init                   => Init_Metrics,
      Handle_Request         => Handle_Metrics_Request,
      Tick                   => Tick_Metrics,
      On_Event               => On_Metrics_Event,
      Next_Deadline          => Metrics_Deadline,
      Quiesce                => CuBit.Foundation.Stateless_Exit);
begin
   Metrics_Service.Run (Startup.Registration);
end Main;
