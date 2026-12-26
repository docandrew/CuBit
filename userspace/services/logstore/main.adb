pragma Ada_2022;
with CuBit.Foundation;
with CuBit.Foundation.Service;
with Interfaces; use Interfaces;
with CuBit.Broker_Domains;
with CuBit.Messages; use CuBit.Messages;
with Domain_Identities;
with CuBit.Process_IDs.Text;
with CuBit.Log_Protocol; use CuBit.Log_Protocol;
with CuBit.Log_Records;
with CuBit.Log_Records.Texts;
with CuBit.Settings;
with Log_Fanout;
with Log_Persistence;
with Log_Budgets;
with Stream_Writers;
with Publisher_Rings;
with CuBit.Channel_Protocol;
with CuBit.Channels;
with CuBit.Handles.Devices;
with CuBit.Control_Events;
with Kernel_Device_Memory;
with Kernel_Log_Publication;
with Kernel_Log_Reader;
with Startup;
with CuBit.Refusal_Notes;
with CuBit.Log_Sources;
with CuBit.Handles.Memory_Objects;
with CuBit.Memory_Loans;
with System;
with Source_Identities;
with Source_Registrars;
with CuBit.Monotonic;
with CuBit.Console_Lines;
with CuBit.Handles.Startup;
with CuBit.Handles.Test_Consoles;
with CuBit.Test_Console_Authority;
with Test_Console_ABI;
with CuBit.Protocols;
with CCL.Interface_Sources;
with CCL.Interfaces.Logs;
with CCL.IPC;
with CCL.IPC.Logstore_Contract;
with CCL.IPC.Server;
with CCL.IPC.Wire;
with CCL.Objects;
with CCL.Objects.Holders;
with CCL.Types;

procedure Main is
   function Image (Process : Process_ID) return String
     renames CuBit.Process_IDs.Text.Image;
   package Logs renames CuBit.Log_Records;
   package DI renames Domain_Identities;
   package Log_Domains is new CuBit.Broker_Domains
     (Ceiling        => Boolean,
      Empty_Ceiling  => True,
      Max_Partitions => 64);
   Domain_Policies : Log_Domains.Table;
   --  A request refused for want of the badge its operation needs, logged
   --  once per process and operation (CAP-003).
   procedure Report_Refusal (From : Process_ID; What : String) is
   begin
      CuBit.Refusal_Notes.Warn_Once
        ("logstore", Image (From) & " " & What,
         "process " & Image (From) & " " & What &
         ": its endpoint lacks the badge for it (the logstore, log-observer or " &
         "log-control entry its manifest requests)");
   end Report_Refusal;
   use type Logs.Severity;
   --  The setting naming the least severe record kept, as a CCL Severity
   --  value ("Severity.Information"). Without it everything is kept.
   MINIMUM_SETTING : constant String := Startup.Settings.Logs_Minimum_Level.Setting_Key;
   --  Kept: records at Minimum and above. Others are acknowledged and dropped.
   Minimum : Logs.Severity := Logs.Trace;
   --  Until Config answers (or log-control sets it), the setting is retried.
   Minimum_Settled : Boolean := False;
   type Broker_Access is access Log_Fanout.Broker;
   Store_Ptr : constant Broker_Access := new Log_Fanout.Broker;
   Store : Log_Fanout.Broker renames Store_Ptr.all;
   Writers : Stream_Writers.Table;
   --  Publishers' channels: drained every pass.
   Publishers : Publisher_Rings.Table;
   --  Who each source is, from the launchers' registrar channels (LOG-003).
   Identities : Source_Identities.Table;
   Registrars : Source_Registrars.Table;
   --  A registrar channel still held notices, or some arrived while arming.
   Waiting_Notices : Boolean := False;
   --  A publisher ring still held records after a pass, or records arrived
   --  while arming: do not sleep.
   Waiting_Records : Boolean := False;
   --  Whether registrar/publisher rings are currently armed for sleep wakeup.
   Rings_Armed : Boolean := False;
   --  True once kernel log & device-memory pages are mapped.
   Kernel_Logs_Mapped : Boolean := False;
   --  A reader's ring was full: drain again soon rather than in a second.
   Backlog : Boolean := False;
   IDLE_WAKE_MS : constant := 1_000;
   --  During boot, wake more often so the kernel's device-memory records
   --  (Kernel_Device_Memory) reach the Desktop bootstrap screen.
   STARTUP_WAKE_MS   : constant := 200;
   STARTUP_WINDOW_MS : constant := 15_000;
   Started_Ms : Unsigned_64 := 0;
   BACKLOG_WAKE_MS : constant := 20;
   Budgets : Log_Budgets.Limiter;
   Now_Ms : Unsigned_64 := 0;

   --  Test builds only (Test_Console_ABI): the serial console logstore
   --  mirrors console text onto, as "<source>: <text>", so the headless
   --  tests keep their markers. Granted by name only when logstore's test
   --  manifest declares it and a test plan approves it; the shipped
   --  manifest never does, and then there is no mirror.
   Console : constant CuBit.Handles.Test_Console :=
     CuBit.Handles.Startup.Test_Console_Named (CuBit.Test_Console_Authority.Binding);
   Mirroring : constant Boolean := CuBit.Handles.Valid (Console);

   procedure Mirror_Text (Name, Text : String) is
      Line : constant String := Name & ": " & Text & ASCII.LF;
      Answer : CuBit.Handles.Test_Consoles.Outcome;
      pragma Unreferenced (Answer);
   begin
      if Line'Length <= Test_Console_ABI.Maximum_Bytes then
         Answer := CuBit.Handles.Test_Consoles.Write (Console, Line);
      else
         Answer := CuBit.Handles.Test_Consoles.Write
           (Console, Line (Line'First .. Line'First + Test_Console_ABI.Maximum_Bytes - 2) & ASCII.LF);
      end if;
   end Mirror_Text;

   --  A publisher's console text (Publisher_Rings), under its name.
   procedure Mirror_Record (Owner : Process_ID; Value : Logs.Log_Record) is
      Name : constant String := Source_Identities.Name_Of (Identities, CuBit.Process_IDs.To_Word (Owner));
   begin
      Mirror_Text ((if Name'Length > 0 then Name else Image (Owner)), Logs.Texts.Text (Value));
   end Mirror_Record;

   --  logstore's own debugPrint text (ABI-002): never through a ring (it
   --  would be its own publisher). Each line is mirrored at once, and kept
   --  as a Debug console record, published into the store at the start of
   --  the next pass (never in the middle of a store operation); at most
   --  Own_Lines_Pending wait, the rest are counted and reported.
   Own_Lines_Pending : constant := 16;
   Own_Framer : CuBit.Console_Lines.Framer;
   Own_Lines : array (1 .. Own_Lines_Pending) of Logs.Log_Record;
   Own_Count : Natural range 0 .. Own_Lines_Pending := 0;
   Own_Lost : Unsigned_64 := 0;

   procedure Own_Text (Text : String) is
      Complete : Boolean;
      Made : Logs.Decoded;
   begin
      for C of Text loop
         CuBit.Console_Lines.Feed (Own_Framer, C, Complete);
         if Complete then
            declare
               Framed : CuBit.Console_Lines.Line_Buffer;
               Used : CuBit.Console_Lines.Line_Length;
            begin
               CuBit.Console_Lines.Line (Own_Framer, Framed, Used);
               CuBit.Console_Lines.Plain (Framed (1 .. Used));
               CuBit.Console_Lines.Clear (Own_Framer);
               declare
                  Line : String renames Framed (1 .. Used);
               begin
               if Line'Length > 0 then
                  if Mirroring then
                     Mirror_Text ("logstore", Line);
                  end if;
                  Made := Logs.Make (Line, Logs.Debug);
                  if Made.Success then
                     Made := Logs.With_Field
                       (Made.Value, CuBit.Console_Lines.Console_Field, Logs.Truth, 1);
                  end if;
                  if Made.Success and then Own_Count < Own_Lines_Pending then
                     Own_Count := Own_Count + 1;
                     Own_Lines (Own_Count) := Made.Value;
                  elsif Own_Lost < Unsigned_64'Last then
                     Own_Lost := Own_Lost + 1;
                  end if;
               end if;
               end;
            end;
         end if;
      end loop;
   end Own_Text;


   --  List_Sources (LOG-003): who the sources logstore knows are, newest
   --  first after Skip, written as CuBit.Log_Sources entries into the page
   --  Reference names, which Reader lends. Written and Total for the reply.
   procedure List_Sources
     (Reader : Process_ID; Skip : Unsigned_64;
      Written, Total : out Unsigned_64; Result : out Status)
   is
      package LS renames CuBit.Log_Sources;
      Mem : CuBit.Handles.Memory_Objects.Memory;
      Mapped : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired : Boolean;
      Known : constant Natural := Source_Identities.Count (Identities);
      Bytes : LS.Entry_Buffer;
   begin
      Written := 0;
      Total := Unsigned_64 (Known);
      Result := Invalid_Request;
      CuBit.Memory_Loans.Map_Offered
        (Reader, LS.Page_Bytes, Writable => True,
         Mem => Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then
         return;
      end if;
      declare
         Page : array (0 .. LS.Page_Bytes - 1) of Unsigned_8 with Import, Address => Mapped;
      begin
         Page := [others => 0];
         for Position in LS.Page_Position loop
            exit when Skip >= Unsigned_64 (Known) - Written;
            LS.Encode
              (Source_Identities.Newest (Identities, Natural (Skip + Written) + 1), Bytes);
            for I in Bytes'Range loop
               Page (LS.Entry_Offset (Position) + I) := Bytes (I);
            end loop;
            Written := Written + 1;
         end loop;
      end;
      CuBit.Memory_Loans.Close_Mapped (Mem);
      Result := OK;
   end List_Sources;

   --  logstore's own record about what it keeps, published straight into
   --  the store and never itself subject to the minimum.
   procedure Note (Text : String; Level : Logs.Severity := Logs.Information) is
      Made : constant Logs.Decoded := Logs.Make (Text, Level);
   begin
      if Made.Success then
         Log_Fanout.Publish
           (Store, (Source => Own_Process_Word, Node => This_Node, Publication_Tag => 0,
                    Monotonic_Ms => Now_Ms, Data => Made.Value));
      end if;
   end Note;

   --  The kernel's device-memory refusals and physical map (CAP-001): kept
   --  as logstore's records, and (test builds) mirrored once, as console
   --  text (they used to be echoed with debugPrint; now that debugPrint
   --  stores too, that would keep each twice).
   procedure Note_Console (Text : String; Level : Logs.Severity) is
   begin
      if Mirroring then
         Mirror_Text ("logstore", Text);
      end if;
      Note (Text, Level);
   end Note_Console;
   package Kernel_Records is new Kernel_Device_Memory (Note_Console);

   --  The kernel log ring (LOG-004): the kernel's lines, and the last words
   --  of processes that ended abnormally, at the kernel's own times. They
   --  are kept like any publisher's (the minimum applies).
   procedure Publish_Kernel_Record
     (Source, Time_Ms : Unsigned_64; Level : Logs.Severity; Text : String)
   is
      Made : constant Logs.Decoded := Logs.Make (Text, Level);
   begin
      if Made.Success and then Level >= Minimum then
         Log_Fanout.Publish
           (Store, (Source => Source, Node => This_Node, Publication_Tag => 0,
                    Monotonic_Ms => Time_Ms, Data => Made.Value));
      end if;
   end Publish_Kernel_Record;

   --  A process the kernel named that no launcher told logstore about (or
   --  one already forgotten): known by the kernel's name for it, as an
   --  exited source, so (logs.recent "<name>") still finds its last words.
   procedure Learn_Kernel_Source (Source : Unsigned_64; Name : String) is
      package LS renames CuBit.Log_Sources;
   begin
      if Source /= LS.No_Source and then Name'Length > 0
        and then Name'Last < Positive'Last
        and then not Source_Identities.Knows (Identities, Source)
      then
         declare
            Who : constant LS.Source_Identity := LS.Make (Source, "", Name);
         begin
            if LS.Named (Who) then
               Source_Identities.Started (Identities, Who, Now_Ms);
               Source_Identities.Exited (Identities, Source, Now_Ms);
            end if;
         end;
      end if;
   end Learn_Kernel_Source;

   procedure Publish_Kernel_Fields
     (Source, Time_Ms : Unsigned_64; Value : Logs.Log_Record) is
   begin
      if Logs.Level (Value) >= Minimum then
         Log_Fanout.Publish
           (Store, (Source => Source, Node => This_Node, Publication_Tag => 0,
                    Monotonic_Ms => Time_Ms, Data => Value));
      end if;
   end Publish_Kernel_Fields;

   function Kernel_Source_Name (Source : Unsigned_64; Fallback : String) return String is
      Known : constant String := Source_Identities.Identity_Of (Identities, Source);
   begin
      return (if Known'Length > 0 then Known else Fallback);
   end Kernel_Source_Name;

   package Kernel_Log is new Kernel_Log_Reader
     (Publish_Kernel_Record, Publish_Kernel_Fields, Learn_Kernel_Source, Kernel_Source_Name);
   Kernel_More : Boolean := False;

   --  storage.system-volume: where the persistent log goes ("" or absent:
   --  nowhere, as on a live boot). Read until Config answers.
   Volume_Settled : Boolean := False;
   procedure Read_Volume_Setting is
      use all type CuBit.Settings.Outcome;
      Stored : constant Startup.Settings.Storage_System_Volume.Reading :=
        Startup.Settings.Storage_System_Volume.Read;
   begin
      if Stored.Kind = Present then
         Volume_Settled := True;
         declare
            Raw : constant String := CuBit.Settings.Image (Stored.Item);
            Value : constant String :=
              (if Raw'Length >= 2 and then Raw (Raw'First) = '"' and then Raw (Raw'Last) = '"'
               then Raw (Raw'First + 1 .. Raw'Last - 1) else Raw);
         begin
            Log_Persistence.Configure (Value);
            Note ("logstore: persisting to @" & Value & "/logstore.log once it attaches");
         end;
      elsif Stored.Kind in Absent | Denied then
         Volume_Settled := True;
      end if;
   end Read_Volume_Setting;

   function Decimal (Value : Unsigned_64) return String is
      Raw : constant String := Unsigned_64'Image (Value);
   begin
      return Raw (Raw'First + 1 .. Raw'Last);
   end Decimal;

   --  logs.retention (Logstore_Retention_Settings): the retained history's
   --  ceilings. Until Config answers, Log_Fanout.Until_Configured; read
   --  until it does. Each outcome is logstore's own record, so what it
   --  retains is never a guess.
   Retention_Settled : Boolean := False;
   procedure Read_Retention_Setting is
      use all type CuBit.Settings.Outcome;
      package Setting renames Startup.Settings.Logs_Retention;
      Stored : constant Setting.Reading := Setting.Read;
      function Described (Limits : Log_Fanout.Ceilings) return String is
        (Decimal (Unsigned_64 (Limits.Per_Source)) & " records per source (its first" & Natural'Image (Limits.Boot) &
         " always kept)," & Natural'Image (Limits.Total) & " in all");
   begin
      case Stored.Kind is
         when Present =>
            Retention_Settled := True;
            if Log_Fanout.Raises (Stored.Item, Log_Fanout.Limits (Store)) then
               Log_Fanout.Configure (Store, Stored.Item);
               Note ("logstore: retaining up to " & Described (Stored.Item) & " (" & Setting.Setting_Key & ")");
            else
               Note ("logstore: " & Setting.Setting_Key & " would lower the ceilings already in force; retaining up to " &
                     Described (Log_Fanout.Limits (Store)), Logs.Warning);
            end if;
         when Invalid =>
            Retention_Settled := True;
            Note ("logstore: " & Setting.Setting_Key & " is not a consistent Log_Retention (boot below per_source, " &
                  "per_source within total); retaining up to " & Described (Log_Fanout.Limits (Store)), Logs.Warning);
         when Absent | Denied =>
            Retention_Settled := True;
            Note ("logstore: " & Setting.Setting_Key & " is " &
                  (if Stored.Kind = Absent then "not in the plan" else "not readable") &
                  "; retaining up to the startup ceilings, " & Described (Log_Fanout.Limits (Store)), Logs.Warning);
         when Unavailable =>
            null;
      end case;
   end Read_Retention_Setting;

   --  A history that gave way to a new source (Log_Fanout.Source_Slots):
   --  logstore's own record says whose and how much.
   procedure Report_Reclaimed is
      Gone : CuBit.Log_Protocol.Source_Tally;
      Found : Boolean;
      Missed : Unsigned_64;
   begin
      Log_Fanout.Take_Reclaimed (Store, Gone, Found, Missed);
      if Found then
         Note ("logstore: gave up the history of " &
               Kernel_Source_Name (Gone.Source, "source " & Decimal (Gone.Source)) &
               " for a new source:" & Unsigned_64'Image (Gone.Retained) & " records retained," &
               Unsigned_64'Image (Gone.Published) & " published" &
               (if Missed > 0 then ";" & Unsigned_64'Image (Missed) & " more histories given up before this"
                else ""), Logs.Warning);
      end if;
   end Report_Reclaimed;

   --  A process that ended abnormally (its launcher's registrar notice,
   --  LOG-003): its last records, as logstore's own (mirrored on test
   --  consoles), so a failed program's reason is seen without asking
   --  (logs.recent). At most LAST_WORDS records, each cut to
   --  LAST_WORDS_LINE_BYTES; records given up among them are counted, so
   --  nothing is silently missing.
   LAST_WORDS : constant := 8;
   LAST_WORDS_LINE_BYTES : constant := 200;
   procedure Report_Last_Words (Source : Unsigned_64; Ended : CuBit.Log_Sources.Ending) is
      package LS renames CuBit.Log_Sources;
      use type LS.Exit_Outcome;
      Who : constant String := Kernel_Source_Name (Source, "source " & Decimal (Source));
      How : constant String :=
        (if Ended.Outcome = LS.Stopped then "stopped (killed, faulted or its main thread ended)"
         else "exited with code" & Natural'Image (Ended.Code));
      Value : CuBit.Log_Protocol.Event;
      Gap : Unsigned_64;
      Found : Boolean;
      Shown : Natural := 0;
      Given_Up : Unsigned_64 := 0;
   begin
      --  How many there are to show, and the records given up between them.
      while Shown < LAST_WORDS loop
         Log_Fanout.Recent_Record (Store, Source, Shown, Value, Gap, Found);
         exit when not Found;
         Shown := Shown + 1;
         if Shown < LAST_WORDS and then Gap > 0 then
            Given_Up := (if Given_Up > Unsigned_64'Last - Gap then Unsigned_64'Last else Given_Up + Gap);
         end if;
      end loop;
      Note_Console
        ("logstore: last words of " & Who & ", which " & How & ": " &
         (if Shown = 0 then "none retained"
          else Decimal (Unsigned_64 (Shown)) & " of its last " &
               Decimal (Unsigned_64 (Shown) + Given_Up) & " records retained" &
               (if Given_Up > 0 then " (" & Decimal (Given_Up) & " given up)" else "")),
         Logs.Warning);
      --  Oldest first.
      for Back in reverse 0 .. Shown - 1 loop
         Log_Fanout.Recent_Record (Store, Source, Back, Value, Gap, Found);
         if Found then
            declare
               Text : Logs.Text_Buffer;
               Length : Logs.Text_Count;
            begin
               Logs.Text_Into (Value.Data, Text, Length);
               Note_Console
                 ("logstore: last words of " & Who & " [" & Decimal (Unsigned_64 (Shown - Back)) & "/" &
                  Decimal (Unsigned_64 (Shown)) & "]: " &
                  Text (1 .. Natural'Min (Length, LAST_WORDS_LINE_BYTES)) &
                  (if Length > LAST_WORDS_LINE_BYTES then " [cut]" else ""),
                  Logs.Warning);
            end;
         end if;
      end loop;
   end Report_Last_Words;

   procedure Report_Due_Endings is
      Source : Unsigned_64;
      Ended : CuBit.Log_Sources.Ending;
      Found : Boolean;
   begin
      loop
         Source_Identities.Take_Report (Identities, Now_Ms, Source, Ended, Found);
         exit when not Found;
         Report_Last_Words (Source, Ended);
      end loop;
   end Report_Due_Endings;

   procedure Read_Minimum_Setting is
      use all type CuBit.Settings.Outcome;
      Stored : constant Startup.Settings.Logs_Minimum_Level.Reading := Startup.Settings.Logs_Minimum_Level.Read;
      Value : constant String := (if Stored.Kind = Present then CuBit.Settings.Image (Stored.Item) else "");
   begin
      if Stored.Kind = Present then
         Minimum_Settled := True;
         if Logs.Texts.Is_Severity_Literal (Value) then
            Minimum := Logs.Texts.Severity_Of (Value);
            Note ("logstore: keeping " & Logs.Texts.Severity_Literal (Minimum) & " and above (" & MINIMUM_SETTING & ")");
         else
            Note ("logstore: " & MINIMUM_SETTING & " is not a Severity (for example Severity.Information); " &
                  "keeping everything", Logs.Warning);
         end if;
      elsif Stored.Kind in Absent | Denied then
         --  Nothing to wait for: no setting, or no grant to read it.
         Minimum_Settled := True;
      end if;
   end Read_Minimum_Setting;
   --  logstore's own lines into its store (Own_Text), those at the minimum
   --  and above, and what could not wait.
   procedure Publish_Own_Lines is
   begin
      for Index in 1 .. Own_Count loop
         if Logs.Level (Own_Lines (Index)) >= Minimum then
            Log_Fanout.Publish
              (Store, (Source => Own_Process_Word, Node => This_Node, Publication_Tag => 0,
                       Monotonic_Ms => Now_Ms, Data => Own_Lines (Index)));
         end if;
      end loop;
      Own_Count := 0;
      if Own_Lost > 0 then
         Note ("logstore: " & Unsigned_64'Image (Own_Lost) & " of its own debug lines lost (more than" &
               Natural'Image (Own_Lines_Pending) & " in one pass)", Logs.Warning);
         Own_Lost := 0;
      end if;
   end Publish_Own_Lines;

   --  Self-describing CCL-over-IPC control plane (CuBit.Protocols.CCL_IPC_LABEL):
   --  exposes com.cubit-os.logstore.{observer,control,publisher} with Trust Domain
   --  & badge enforcement via CCL.IPC.Server (zero runtime descriptor parsing).
   IPC_Server    : CCL.IPC.Server.Instance;
   IPC_Sev_Bind  : CCL.Objects.Binding;
   IPC_List_Bind : CCL.Objects.Binding;
   IPC_Wire_Req  : CCL.IPC.Wire.Request_Envelope;
   IPC_Wire_Rep  : CCL.IPC.Wire.Reply_Envelope;
   IPC_Ready     : Boolean := False;

   function Severity_To_CCL (Level : Logs.Severity) return CCL.Interfaces.Logs.Severity is
     (CCL.Interfaces.Logs.Severity'Val (Logs.Severity'Pos (Level)));

   function CCL_To_Severity (Level : CCL.Interfaces.Logs.Severity) return Logs.Severity is
     (Logs.Severity'Val (CCL.Interfaces.Logs.Severity'Pos (Level)));

   procedure Init_CCL_IPC is
      use type CCL.Types.List_Result;
      use type CCL.Types.Type_Reference;
      Types_Reg : CCL.Types.Registry;
      Ok        : Boolean := False;
      Sev_Ref   : CCL.Types.Type_Reference;
      Item_Ref  : CCL.Types.Type_Reference;
      List_Ref  : CCL.Types.Type_Reference;
      List_Stat : CCL.Types.List_Result;
      Bind_Ok   : Boolean;
      Role_Obs, Role_Ctl, Role_Pub : CCL.IPC.Role_Index;
      Added     : Boolean;
      Ord       : CCL.IPC.Op_Ordinal;
   begin
      --  Multi-tenant partitioned system broker: explicitly enforce Broker_Ceilings.
      CCL.IPC.Server.Initialize (IPC_Server, Policy => CCL.IPC.Server.Broker_Ceilings);
      CCL.Interface_Sources.Declare_Types (CCL.Interfaces.Logs.TYPE_SOURCE, Types_Reg, Ok);
      if not Ok then
         return;
      end if;
      Sev_Ref := CCL.Interface_Sources.Named_Type (Types_Reg, "Severity");
      Item_Ref := CCL.Interface_Sources.Named_Type (Types_Reg, "LogItem");
      if Sev_Ref = CCL.Types.Invalid_Type or else Item_Ref = CCL.Types.Invalid_Type then
         return;
      end if;
      CCL.Types.Specialize_List (Types_Reg, Item_Ref, List_Ref, List_Stat);
      if List_Stat not in CCL.Types.List_Specialized | CCL.Types.List_Already_Specialized then
         return;
      end if;
      CCL.Objects.Bind
        (Types_Reg, Sev_Ref, CCL.IPC.Logstore_Contract.SEVERITY_SCHEMA_KEY, IPC_Sev_Bind, Bind_Ok);
      if not Bind_Ok then
         return;
      end if;
      CCL.Objects.Bind
        (Types_Reg, List_Ref, CCL.IPC.Logstore_Contract.LIST_LOGITEM_SCHEMA_KEY, IPC_List_Bind, Bind_Ok);
      if not Bind_Ok then
         return;
      end if;

      CCL.IPC.Server.Add_Role
        (IPC_Server, CCL.IPC.Logstore_Contract.OBSERVER_ROLE_BADGE,
         CCL.IPC.Standard, CCL.IPC.Logstore_Contract.OBSERVER_DESCRIPTOR, Role_Obs, Added);
      if not Added then
         return;
      end if;
      CCL.IPC.Server.Add_Operation
        (IPC_Server, Role_Obs,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Text_Payload,
          Arg_Text_Limit => CCL.Interfaces.Logs.MAX_SERVICE_NAME, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => IPC_List_Bind),
         Ord, Added);
      if not Added then
         return;
      end if;
      CCL.IPC.Server.Add_Operation
        (IPC_Server, Role_Obs,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => IPC_Sev_Bind),
         Ord, Added);
      if not Added then
         return;
      end if;

      CCL.IPC.Server.Add_Role
        (IPC_Server, CCL.IPC.Logstore_Contract.CONTROL_ROLE_BADGE,
         CCL.IPC.Admin_Control, CCL.IPC.Logstore_Contract.CONTROL_DESCRIPTOR, Role_Ctl, Added);
      if not Added then
         return;
      end if;
      CCL.IPC.Server.Add_Operation
        (IPC_Server, Role_Ctl,
         (Defined => True, Has_Param => False, Arg_Kind => CCL.IPC.Wire.None_Payload,
          Arg_Text_Limit => 0, Arg_Binding => <>,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => IPC_Sev_Bind),
         Ord, Added);
      if not Added then
         return;
      end if;
      CCL.IPC.Server.Add_Operation
        (IPC_Server, Role_Ctl,
         (Defined => True, Has_Param => True, Arg_Kind => CCL.IPC.Wire.Object_Payload,
          Arg_Text_Limit => 0, Arg_Binding => IPC_Sev_Bind,
          Result_Kind => CCL.IPC.Wire.Object_Payload, Result_Text_Limit => 0,
          Result_Binding => IPC_Sev_Bind),
         Ord, Added);
      if not Added then
         return;
      end if;

      CCL.IPC.Server.Add_Role
        (IPC_Server, CCL.IPC.Logstore_Contract.PUBLISHER_ROLE_BADGE,
         CCL.IPC.Standard, CCL.IPC.Logstore_Contract.PUBLISHER_DESCRIPTOR, Role_Pub, Added);
      if not Added then
         return;
      end if;

      IPC_Ready := True;
   end Init_CCL_IPC;

   procedure Find_IPC_Source
     (Name : String; Source : out Unsigned_64; Found : out Boolean)
   is
      Known : constant Natural := Source_Identities.Count (Identities);
      Suffix : constant String := "." & Name;
      function First_Dot (Text : String) return Natural is
      begin
         for K in Text'Range loop
            if Text (K) = '.' then
               return K;
            end if;
         end loop;
         return 0;
      end First_Dot;
   begin
      Source := 0;
      Found := False;
      if Name'Length = 0 then
         return;
      end if;
      if Name = "logstore" or else Name = "com.cubit.logstore" then
         Source := Own_Process_Word;
         Found := True;
         return;
      elsif Name = "kernel" or else Name = "com.cubit.kernel" then
         Source := Kernel_Log_Publication.Kernel_Source;
         Found := True;
         return;
      end if;
      for Pos in 1 .. Known loop
         declare
            Entry_Val : constant CuBit.Log_Sources.Source_Entry :=
              Source_Identities.Newest (Identities, Pos);
            N : constant String :=
              Entry_Val.Who.Name (1 .. Entry_Val.Who.Name_Used);
            Id : constant String :=
              Entry_Val.Who.Identity (1 .. Entry_Val.Who.Identity_Used);
            Dot : constant Natural := First_Dot (N);
            Stem : constant String := (if Dot = 0 then N else N (N'First .. Dot - 1));
         begin
            if N = Name or else Stem = Name or else Id = Name
              or else (Id'Length > Suffix'Length
                       and then Id (Id'Last - Suffix'Length + 1 .. Id'Last) = Suffix)
            then
               Source := Entry_Val.Who.Source;
               Found := True;
               return;
            end if;
         end;
      end loop;
   end Find_IPC_Source;

   type Live_IPC_State is record
      Caller : Process_ID := No_Process;
   end record;

   procedure Execute_CCL_IPC_Op
     (State   : in out Live_IPC_State;
      Role    : CCL.IPC.Role_Index;
      Ordinal : CCL.IPC.Op_Ordinal;
      Req     : CCL.IPC.Wire.Request_Envelope;
      Rep     : out CCL.IPC.Wire.Reply_Envelope)
   is
      Img   : CCL.Objects.Image;
      Built : Boolean;
   begin
      if Role = 0 and then Ordinal = 1 then
         --  com.cubit-os.logstore.observer.recent (service: String) -> List<LogItem>
         declare
            Service : constant String := Req.Text_Arg (1 .. Req.Text_Length);
            Src     : Unsigned_64;
            Found   : Boolean;
            Held    : CCL.Objects.Holders.Holder;
            Max_Items : constant := 24;
            Count   : Natural := 0;
            Ev      : CuBit.Log_Protocol.Event;
            Gap     : Unsigned_64;
            Has_Rec : Boolean;
            Added_Item : Boolean;
         begin
            Publisher_Rings.Drain (Publishers, Store, Budgets, Minimum, Now_Ms, Waiting_Records);
            CCL.Interfaces.Logs.Start (IPC_List_Bind, Held);
            Find_IPC_Source (Service, Src, Found);
            if Found then
               while Count < Max_Items loop
                  Log_Fanout.Recent_Record (Store, Src, Count, Ev, Gap, Has_Rec);
                  exit when not Has_Rec;
                  Count := Count + 1;
               end loop;
               for Back in reverse 0 .. Count - 1 loop
                  Log_Fanout.Recent_Record (Store, Src, Back, Ev, Gap, Has_Rec);
                  if Has_Rec then
                     declare
                        Txt : Logs.Text_Buffer;
                        Len : Logs.Text_Count;
                        Next_Held : CCL.Objects.Holders.Holder := Held;
                     begin
                        Logs.Text_Into (Ev.Data, Txt, Len);
                        CCL.Interfaces.Logs.Add
                          (Next_Held, Ev.Monotonic_Ms,
                           Severity_To_CCL (Logs.Level (Ev.Data)),
                           Ev.Source, Txt (1 .. Len), Added_Item);
                        if Added_Item and then CCL.Objects.Holders.Fits_Page (Next_Held) then
                           Held := Next_Held;
                        else
                           exit;
                        end if;
                     end;
                  end if;
               end loop;
            end if;
            if CCL.Objects.Holders.Fits_Page (Held) then
               Rep := CCL.IPC.Wire.Ok_Object_Reply
                 (CCL.Objects.Holders.Page (Held),
                  CCL.IPC.Logstore_Contract.LIST_LOGITEM_SCHEMA_KEY);
            else
               Rep := CCL.IPC.Wire.Invalid_Request_Reply ("log result exceeded page");
            end if;
         end;
      elsif (Role = 0 and then Ordinal = 2) or else (Role = 1 and then Ordinal = 1) then
         --  observer.minimum / control.minimum -> Severity
         CCL.Interfaces.Logs.Severity_Value
           (IPC_Sev_Bind, Severity_To_CCL (Minimum), Img, Built);
         if Built then
            Rep := CCL.IPC.Wire.Ok_Object_Reply
              (Img, CCL.IPC.Logstore_Contract.SEVERITY_SCHEMA_KEY);
         else
            Rep := CCL.IPC.Wire.Invalid_Request_Reply ("could not encode severity");
         end if;
      elsif Role = 1 and then Ordinal = 2 then
         --  com.cubit-os.logstore.control.set-minimum (Severity) -> previous Severity
         declare
            Next_Level : CCL.Interfaces.Logs.Severity;
            Valid_Lvl  : Boolean;
            Prev_Level : constant Logs.Severity := Minimum;
         begin
            CCL.Interfaces.Logs.Severity_Of
              (IPC_Sev_Bind, Req.Object_Arg, Next_Level, Valid_Lvl);
            if not Valid_Lvl then
               Rep := CCL.IPC.Wire.Invalid_Request_Reply ("invalid severity value");
               return;
            end if;
            Minimum := CCL_To_Severity (Next_Level);
            Minimum_Settled := True;
            Note ("logstore: keeping " & Logs.Texts.Severity_Literal (Minimum) &
                  " and above (set via CCL.IPC by pid" & Image (State.Caller) & ")",
                  Logs.Warning);
            CCL.Interfaces.Logs.Severity_Value
              (IPC_Sev_Bind, Severity_To_CCL (Prev_Level), Img, Built);
            if Built then
               Rep := CCL.IPC.Wire.Ok_Object_Reply
                 (Img, CCL.IPC.Logstore_Contract.SEVERITY_SCHEMA_KEY);
            else
               Rep := CCL.IPC.Wire.Invalid_Request_Reply ("could not encode previous severity");
            end if;
         end;
      else
         Rep := CCL.IPC.Wire.Unsupported_Op_Reply;
      end if;
   end Execute_CCL_IPC_Op;

   procedure Dispatch_CCL_IPC is new CCL.IPC.Server.Handle_Request
     (Service_State => Live_IPC_State,
      Execute_Op    => Execute_CCL_IPC_Op);

   procedure Handle_CCL_IPC
     (Caller : Process_ID; Req_Msg : Message; Rep_Msg : out Message)
   is
      Mem          : CuBit.Handles.Memory_Objects.Memory;
      Mapped       : System.Address;
      Mapped_Bytes : Unsigned_64;
      Acquired     : Boolean;
      Role_Badge   : Unsigned_64 := 0;
      Call_State   : Live_IPC_State := (Caller => Caller);
   begin
      Rep_Msg := NULL_MESSAGE;
      Rep_Msg.tag := (label => Status'Enum_Rep (Denied), length => 1,
                      protocol => 0, ipc => <>, reserved => 0);

      if not IPC_Ready or else Caller = No_Process
        or else Req_Msg.tag.length /= 1
        or else Req_Msg.words (0) /= CuBit.Protocols.CCL_IPC_VERSION
      then
         Rep_Msg.tag.label := Status'Enum_Rep (Invalid_Request);
         return;
      end if;

      CuBit.Memory_Loans.Map_Offered
        (Caller, CCL.IPC.Wire.Loan_Bytes, Writable => True,
         Mem => Mem, Base => Mapped, Mapped_Bytes => Mapped_Bytes, OK => Acquired);
      if not Acquired then
         Rep_Msg.tag.label := Status'Enum_Rep (Invalid_Request);
         return;
      end if;

      declare
         Req_Overlay : CCL.IPC.Wire.Request_Envelope with Import, Address => Mapped;
      begin
         IPC_Wire_Req := Req_Overlay;
      end;

      --  Normalize kernel-stamped issuance badges onto canonical role badges.
      if Is_Observer (Req_Msg.authorityTag) then
         Role_Badge := CCL.IPC.Logstore_Contract.OBSERVER_ROLE_BADGE;
      elsif Is_Control (Req_Msg.authorityTag) then
         Role_Badge := CCL.IPC.Logstore_Contract.CONTROL_ROLE_BADGE;
      elsif Is_Publisher (Req_Msg.authorityTag) then
         Role_Badge := CCL.IPC.Logstore_Contract.PUBLISHER_ROLE_BADGE;
      end if;

      Dispatch_CCL_IPC
        (IPC_Server, Call_State, Req_Msg.senderDomain, Role_Badge,
         IPC_Wire_Req, IPC_Wire_Rep);

      declare
         Rep_Overlay : CCL.IPC.Wire.Reply_Envelope with Import, Address => Mapped;
      begin
         Rep_Overlay := IPC_Wire_Rep;
      end;

      CuBit.Memory_Loans.Close_Mapped (Mem);
      Rep_Msg.tag.label := Status'Enum_Rep (OK);
   end Handle_CCL_IPC;

   procedure Disarm_If_Armed is
   begin
      if Rings_Armed then
         Publisher_Rings.Disarm (Publishers);
         Source_Registrars.Disarm (Registrars);
         Rings_Armed := False;
      end if;
   end Disarm_If_Armed;

   procedure Refresh_Time (Current_Ms : Unsigned_64) is
   begin
      Now_Ms := Current_Ms;
      if not Minimum_Settled then
         Read_Minimum_Setting;
      end if;
      if not Volume_Settled then
         Read_Volume_Setting;
      end if;
      if not Retention_Settled then
         Read_Retention_Setting;
      end if;
      Log_Fanout.Advance_Time (Store, Now_Ms);
      Log_Budgets.Advance_Time (Budgets, Now_Ms);
   end Refresh_Time;

   procedure Init_Logstore (OK : out Boolean) is
      Decoded : Logs.Decoded;
   begin
      CuBit.Messages.Set_Console_Sink (Own_Text'Unrestricted_Access);
      if Mirroring then
         Publisher_Rings.Set_Mirror (Mirror_Record'Unrestricted_Access);
      end if;
      Now_Ms := CuBit.Monotonic.Milliseconds;
      Started_Ms := Now_Ms;
      Decoded := Logs.Make ("logstore: typed diagnostics ready");
      if Decoded.Success then
         Log_Fanout.Publish
           (Store, (Source => Own_Process_Word, Node => This_Node, Publication_Tag => 0,
                    Monotonic_Ms => Now_Ms, Data => Decoded.Value));
      end if;
      if not CuBit.Handles.Devices.Map_Logstore (Startup.Registration) then
         debugPrint ("logstore: kernel log mapping failed" & ASCII.LF);
         OK := False;
         return;
      end if;
      Kernel_Logs_Mapped := True;
      OK := True;
   end Init_Logstore;

   procedure On_Logstore_Registered is
   begin
      debugPrint ("logstore: authorized typed diagnostics ready" & ASCII.LF);
      --  The kernel's records go under this source: (logs.recent "kernel").
      Source_Identities.Started
        (Identities,
         CuBit.Log_Sources.Make (Kernel_Log_Publication.Kernel_Source, "com.cubit.kernel", "kernel"),
         Now_Ms);
      Kernel_Log.Set_Started (Started_Ms);
      Read_Minimum_Setting;
      Read_Retention_Setting;
      Init_CCL_IPC;
   end On_Logstore_Registered;

   procedure On_Logstore_Event
     (Item : CuBit.Control_Events.Event;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Disarm_If_Armed;
      Refresh_Time (CuBit.Monotonic.Milliseconds);
      Publisher_Rings.Ended (Publishers, Store, Budgets, Item, Minimum, Now_Ms);
      Source_Registrars.Ended (Registrars, Identities, Item, Now_Ms);
      Stream_Writers.Ended (Writers, Item);
   end On_Logstore_Event;

   procedure Handle_Logstore_Request
     (From    : Process_ID;
      Request : Message;
      Done    : in out Boolean)
   is
      pragma Unreferenced (Done);
      Response : Message;
      Known, Acquired : Boolean;
      Handle, Ignore : Unsigned_64;
      Result : Status;
      Op : Operation := Get_Minimum;
      Send_Reply : Boolean;
   begin
      Disarm_If_Armed;
      Refresh_Time (CuBit.Monotonic.Milliseconds);
      if Request.tag.label = CuBit.Channel_Protocol.OP_OPEN_PRODUCING then
         --  A launcher opening its registrar channel (LOG-003), or a
         --  publisher opening its channel (SEC-027.7 H10: refuse No_Domain
         --  and frozen domains).
         if From /= No_Process and then CuBit.Log_Sources.Is_Registrar (Request.authorityTag)
           and then Log_Domains.Is_System_Domain (Request.senderDomain)
         then
            Source_Registrars.Open
              (Registrars, Identities, From, Request.authorityTag, Request, Now_Ms, Response);
         elsif From /= No_Process and then May_Publish (Request.authorityTag)
           and then DI."/=" (Request.senderDomain, DI.No_Domain)
           and then not Log_Domains.Is_Frozen (Domain_Policies, Request.senderDomain)
         then
            Publisher_Rings.Open (Publishers, Store, Budgets, From, Request.authorityTag, Request,
                                  Minimum, Now_Ms, Response);
         else
            Report_Refusal (From, "opening a publisher channel");
            Response := CuBit.Channels.Refusal_Reply (CuBit.Channel_Protocol.Unsupported);
         end if;
         Ignore := CuBit.Channels.Reply_Open (From, Response);
      elsif Request.tag.label = CuBit.Channel_Protocol.OP_OPEN_CONSUMING then
         --  A reader opening its stream (Subscribe binds it).
         --  Authorized by the kernel-minted log-observer capability badge
         --  (granted only to Trust Zones whose policy includes log-observer),
         --  rejecting unidentified or frozen domains.
         if From /= No_Process and then May_Invoke (Request.authorityTag, Subscribe)
           and then DI."/=" (Request.senderDomain, DI.No_Domain)
           and then not Log_Domains.Is_Frozen (Domain_Policies, Request.senderDomain)
         then
            Stream_Writers.Open (Writers, From, Request.authorityTag, Request, Response);
         else
            Report_Refusal (From, "opening a reader stream");
            Response := CuBit.Channels.Refusal_Reply (CuBit.Channel_Protocol.Unsupported);
         end if;
         Ignore := CuBit.Channels.Reply_Open (From, Response);
      elsif Request.tag.label = CuBit.Channel_Protocol.OP_CLOSE then
         if CuBit.Channels.Number_Of (Request) > Stream_Writers.First_Number then
            Stream_Writers.Close (Writers, From, Request);
         elsif Source_Registrars.Owns (CuBit.Channels.Number_Of (Request)) then
            Source_Registrars.Close (Registrars, Identities, From, Request, Now_Ms);
         else
            Publisher_Rings.Close (Publishers, Store, Budgets, From, Request, Minimum, Now_Ms);
         end if;
      elsif Request.tag.label = CuBit.Log_Sources.Detach_Storage then
         --  Shutdown, before storage stops (procmgr only, under its
         --  registrar tag): what the publishers wrote, then the file.
         Response := NULL_MESSAGE;
         Response.tag := (label => Status'Enum_Rep (Denied), length => 1,
                          protocol => 0, ipc => <>, reserved => 0);
         if From /= No_Process and then Request.tag.length = 0
           and then Request.authorityTag =
                    CuBit.Log_Sources.Registrar_Tag (CuBit.Log_Sources.Process_Manager_Issuance)
         then
            declare
               Was_Open : Boolean;
            begin
               Publish_Own_Lines;
               Publisher_Rings.Drain (Publishers, Store, Budgets, Minimum, Now_Ms, Waiting_Records);
               Log_Persistence.Detach (Store, Now_Ms, Was_Open);
               Response.tag.label := Status'Enum_Rep (OK);
               Response.words (0) := (if Was_Open then 1 else 0);
               Note_Console ("logstore: storage stopping: " &
                             (if Was_Open then "persisted and closed the log file" else "no log file open") &
                             "; keeping the final lines in memory", Logs.Information);
            end;
         else
            Report_Refusal (From, "detaching storage");
         end if;
         Ignore := reply (From, Response);
      elsif Request.tag.label = CuBit.Channel_Protocol.OP_KICK then
         --  Records are waiting: drained every pass in Tick.
         null;
      elsif Request.tag.label = CuBit.Protocols.CCL_IPC_LABEL then
         Handle_CCL_IPC (From, Request, Response);
         Ignore := reply (From, Response);
      else
         Response := NULL_MESSAGE;
         Response.tag := (label => Status'Enum_Rep (Denied), length => 4,
                          protocol => 0, ipc => <>, reserved => 0);
         Known := False;
         for Candidate in Operation loop
            if Request.tag.label = Operation'Enum_Rep (Candidate) then
               Op := Candidate;
               Known := True;
            end if;
         end loop;
         Result := Denied;
         Send_Reply := True;
         if Known and then not May_Invoke (Request.authorityTag, Op) then
            Report_Refusal (From, Operation'Image (Op));
         end if;
         if From /= No_Process and then Known and then
           May_Invoke (Request.authorityTag, Op) and then
           (Op = Get_Minimum
            or else (DI."/=" (Request.senderDomain, DI.No_Domain)
                     and then not Log_Domains.Is_Frozen (Domain_Policies, Request.senderDomain)))
         then
            Result := Invalid_Request;
            if Request.tag.length = 4 and then Request.tag.protocol = 0
              and then Request.tag.reserved = 0
            then
               case Op is
                  when Subscribe =>
                     --  Words: minimum, source, the reader's stream channel,
                     --  whether the replay ends with tallies.
                     if Request.words (0) <= Logs.Severity'Pos (Logs.Severity'Last) and then
                       Request.words (3) in Replay_Report'Enum_Rep (Records_Only) |
                                            Replay_Report'Enum_Rep (With_Tallies)
                     then
                        --  Drain pending publisher rings before taking the
                        --  initial replay snapshot.
                        Publisher_Rings.Drain (Publishers, Store, Budgets, Minimum, Now_Ms, Waiting_Records);
                        Log_Fanout.Subscribe
                          (Store, From, Request.authorityTag, Handle, Result,
                           Logs.Severity'Val (Request.words (0)), Request.words (1),
                           (if Request.words (3) = Replay_Report'Enum_Rep (With_Tallies)
                            then With_Tallies else Records_Only));
                        if Result = OK then
                           --  The reader's stream channel, filled by Drain.
                           Stream_Writers.Bind
                             (Writers, Request.words (2), Handle, From, Request.authorityTag,
                              Acquired);
                           if Acquired then
                              --  The handle, and the source filter it applies.
                              Response.words (0) := Handle;
                              Response.words (1) := Request.words (1);
                              --  Replay is in the ring when the reply arrives.
                              Stream_Writers.Drain (Writers, Store, Backlog);
                           else
                              Log_Fanout.Close (Store, From, Request.authorityTag, Handle, Result);
                              Result := Invalid_Request;
                           end if;
                        end if;
                     end if;
                  when Set_Minimum =>
                     if Request.words (0) <= Logs.Severity'Pos (Logs.Severity'Last) and then
                       Request.words (1 .. 3) = [0, 0, 0]
                     then
                        Response.words (0) := Logs.Severity'Pos (Minimum);
                        Minimum := Logs.Severity'Val (Request.words (0));
                        Minimum_Settled := True;
                        Result := OK;
                        --  Who changed it, kept whatever the new minimum.
                        Note ("logstore: keeping " & Logs.Texts.Severity_Literal (Minimum) &
                              " and above (set by pid" & Image (From) & ")",
                              Logs.Warning);
                     end if;
                  when Get_Minimum =>
                     if Request.words = [0, 0, 0, 0] then
                        Response.words (0) := Logs.Severity'Pos (Minimum);
                        Result := OK;
                     end if;
                  when List_Sources =>
                     --  Words: [0, skip, 0, 0] + offered CAP_MEMORY page.
                     if Request.words (2 .. 3) = [0, 0] then
                        List_Sources (From, Request.words (1),
                                      Response.words (0), Response.words (1), Result);
                     end if;
                  when Close =>
                     if Request.words (1 .. 3) = [0, 0, 0] then
                        Log_Fanout.Close (Store, From, Request.authorityTag,
                          Request.words (0), Result);
                        if Result = OK then
                           Stream_Writers.Unbind (Writers, Request.words (0));
                        end if;
                     end if;
               end case;
            end if;
         end if;
         if Send_Reply then
            Response.tag.label := Status'Enum_Rep (Result);
            Ignore := reply (From, Response);
         end if;
      end if;
   end Handle_Logstore_Request;

   procedure Tick_Logstore
     (Now  : CuBit.Foundation.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Disarm_If_Armed;
      Refresh_Time (Unsigned_64 (Now));
      Publish_Own_Lines;
      Kernel_Records.Poll;
      Kernel_Log.Poll (Now_Ms, Kernel_More);
      --  Who started and exited: before readers ask, and kept while their
      --  records are; before the records, so a process's first records
      --  (mirrored at once in test builds) already carry its name.
      Source_Registrars.Drain (Registrars, Identities, Now_Ms, Waiting_Notices);
      --  Published records, new events, freed ring space, ended
      --  subscriptions: every pass.
      Publisher_Rings.Drain (Publishers, Store, Budgets, Minimum, Now_Ms, Waiting_Records);
      --  The kernel log still held records after this pass's share.
      Waiting_Records := Waiting_Records or else Kernel_More or else Waiting_Notices;
      Report_Reclaimed;
      --  After this pass's records: an ended process's last ones are in.
      Report_Due_Endings;
      Source_Identities.Prune (Identities, Store, Now_Ms);
      Stream_Writers.Drain (Writers, Store, Backlog);
      Log_Persistence.Pump (Store, Now_Ms);
      Publisher_Rings.Release (Publishers);
   end Tick_Logstore;

   procedure Before_Sleep_Logstore
     (Skip_Sleep  : out Boolean;
      From        : out Process_ID;
      Request     : out Message;
      Got_Request : out Boolean;
      Done        : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      Skip_Sleep := False;
      From := No_Process;
      Request := NULL_MESSAGE;
      Got_Request := False;

      if Waiting_Records then
         Skip_Sleep := True;
         return;
      end if;

      --  Ask publishers and launchers for a Kick while asleep; records or
      --  notices that arrived while arming mean there is no sleeping.
      Publisher_Rings.Arm (Publishers, Waiting_Records);
      Source_Registrars.Arm (Registrars, Waiting_Notices);
      Waiting_Records := Waiting_Records or else Waiting_Notices;
      if Waiting_Records then
         Publisher_Rings.Disarm (Publishers);
         Source_Registrars.Disarm (Registrars);
         Skip_Sleep := True;
      else
         Rings_Armed := True;
      end if;
   end Before_Sleep_Logstore;

   function Logstore_Deadline
     (Now : CuBit.Foundation.Milliseconds) return CuBit.Foundation.Milliseconds
   is
      Cur  : constant Unsigned_64 := Unsigned_64 (Now);
      Step : constant Unsigned_64 :=
        (if Backlog then BACKLOG_WAKE_MS
         elsif Cur >= Started_Ms and then Cur - Started_Ms < STARTUP_WINDOW_MS
         then STARTUP_WAKE_MS
         else IDLE_WAKE_MS);
      Wake_Ms : constant Unsigned_64 :=
        Cur + Unsigned_64'Min (Step, Unsigned_64'Last - Cur);
   begin
      --  An ended process's last words, when due.
      return CuBit.Foundation.Milliseconds
        (Unsigned_64'Min (Wake_Ms, Source_Identities.Next_Report_Ms (Identities)));
   end Logstore_Deadline;

   procedure Quiesce_Logstore is
   begin
      Disarm_If_Armed;
      if Kernel_Logs_Mapped then
         Now_Ms := CuBit.Monotonic.Milliseconds;
         Log_Fanout.Advance_Time (Store, Now_Ms);
         Log_Budgets.Advance_Time (Budgets, Now_Ms);
         Publish_Own_Lines;
         Kernel_Records.Poll;
         Kernel_Log.Poll (Now_Ms, Kernel_More);
         Source_Registrars.Drain (Registrars, Identities, Now_Ms, Waiting_Notices);
         Publisher_Rings.Drain (Publishers, Store, Budgets, Minimum, Now_Ms, Waiting_Records);
         Report_Reclaimed;
         Report_Due_Endings;
         Source_Identities.Prune (Identities, Store, Now_Ms);
         Stream_Writers.Drain (Writers, Store, Backlog);
         Note ("logstore: Stop: drained and persisted; exiting");
         Log_Persistence.Pump (Store, Now_Ms);
         Publisher_Rings.Release (Publishers);
      end if;
      Publish_Own_Lines;
   end Quiesce_Logstore;

   package Logstore_Service is new CuBit.Foundation.Service
     (Service_Role              => CuBit.Foundation.Role_ID (DRIVER_LOGSTORE),
      Max_Carried_Handles       => 4,
      Route_Console_To_Logstore => False,
      Deliver_Control_Events    => True,
      Init                      => Init_Logstore,
      On_Registered             => On_Logstore_Registered,
      Handle_Request            => Handle_Logstore_Request,
      Tick                      => Tick_Logstore,
      On_Event                  => On_Logstore_Event,
      Next_Deadline             => Logstore_Deadline,
      Quiesce                   => Quiesce_Logstore,
      Use_Before_Request_Tick   => True,
      Before_Sleep              => Before_Sleep_Logstore);
begin
   Logstore_Service.Run (Startup.Registration);
end Main;
