with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Logging;
with CuBit.Handles.Services;
with CuBit.Log_Protocol;
with CuBit.Log_Records;
with CuBit.Log_Sources;
with CuBit.Log_Sources.Texts;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Process_Observer;
with CuBit.Desktop_Protocol;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.State;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Clipboard;
with CuBit.UI.Editor;
with CuBit.UI.Editor_Clipboard;
with Clipboard_Chords;
with Clipboard_Text;
with Log_View;
with Startup;
with CuBit.Monotonic;

--  Logs (docs/logs-app.md): every service's records, live, through the
--  log-observer role; sources named through procmgr's process-observer
--  role. The view (Log_View) holds the records, filters and drawing.
procedure Main is
   package P renames CuBit.Log_Protocol;
   package PO renames CuBit.Process_Observer;
   use type P.Status;
   use type Log_View.Key_Name;
   use type Clipboard_Chords.Command;

   --  How often the stream ring is read, and the most records taken each
   --  time (local memory: no IPC per record).
   POLL_MS : constant := 100;
   BATCH : constant := 1_024;
   --  How often unnamed sources, and what logstore keeps, are looked up again.
   NAMES_MS : constant := 2_000;
   --  While records stream in, the window is redrawn at most this often;
   --  records are still taken every POLL_MS.
   STREAM_FRAME_MS : constant := 250;
   WINDOW_WIDTH : constant := 1_040;
   WINDOW_HEIGHT : constant := 640;

   Win : CuBit.UI.App.Window;
   UI : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Reader : CuBit.Logging.Reader := CuBit.Logging.Bound_To (Startup.Log_Observer);
   Status : P.Status := P.Unavailable;
   --  About 1.4 MiB of records, on the 16 MiB main stack (no heap here).
   View : aliased Log_View.View_State;
   --  The two forms of a copied record (a record's text is far shorter).
   COPY_CAPACITY : constant := 4_096;
   Copy_Text_Form, Copy_Literal : Clipboard_Text.Builder (COPY_CAPACITY);
   Due, Names_Due, Last_Frame : Unsigned_64 := 0;
   --  The view revision last drawn.
   Drawn : Unsigned_64 := 0;
   Opened : Boolean;
   --  A source seen since the names were last looked up.
   Unnamed : Boolean := False;
   Page : array (0 .. PO.Page_Bytes - 1) of Unsigned_8 := [others => 0] with Alignment => PO.Page_Bytes;

   --  Names for every running process: its manifest identity, else its
   --  name. procmgr lends a page of records at a time: every page is read.
   procedure Refresh_Names is
      --  Reply words: records written, processes in total.
      Written_Word : constant := 1;
      Total_Word : constant := 2;
      First, Written : Natural := 0;
      Total : Unsigned_64;
   begin
      loop
         declare
            package HIPC renames CuBit.Handles.IPC;
            package MO renames CuBit.Handles.Memory_Objects;
            use type MO.ABI.Outcome;
            Loan_Mem : MO.Memory := MO.No_Memory;
            Wrap_Res : MO.ABI.Outcome;
            Request : Message := NULL_MESSAGE;
            Call_Res : HIPC.Call_Result;
            Reply_Tag : MessageTag;
            Closed : Boolean;
            pragma Unreferenced (Closed);
         begin
            Wrap_Res := MO.Wrap_Owned
              (MO.Own_Process, Page'Address, 1, True, Loan_Mem, Grant => True);
            if Wrap_Res /= MO.ABI.Done or else not MO.Valid (Loan_Mem) then return; end if;
            Request.tag := (label => PO.List_Label, length => PO.Paged_Request_Words, protocol => 0, ipc => <>,
                            reserved => 0);
            Request.words (0) := 1;
            Request.words (PO.First_Record_Word) := Unsigned_64 (First);
            Call_Res := HIPC.Call_With
              (Startup.Process_Observer, Request, CuBit.Messages.Wait_Forever,
               [1 => HIPC.Copied (MO.Copy (Loan_Mem, CuBit.Handles.Read_Write))], Capacity => 0);
            Reply_Tag := Call_Res.Tag;
            Wrap_Res := MO.Revoke (Loan_Mem);
            Closed := MO.Close (Loan_Mem);
            if Reply_Tag.label /= Unsigned_32 (PO.Status'Enum_Rep (PO.OK)) then return; end if;
            Written := Natural (Unsigned_64'Min (Request.words (Written_Word), PO.Page_Records));
            Total := Request.words (Total_Word);
         end;
         for Index in 0 .. Written - 1 loop
            declare
               Base : constant Natural := Index * PO.Record_Bytes;
               Pid : constant Unsigned_64 :=
                 Unsigned_64 (Page (Base)) or Shift_Left (Unsigned_64 (Page (Base + 1)), 8) or
                 Shift_Left (Unsigned_64 (Page (Base + 2)), 16) or Shift_Left (Unsigned_64 (Page (Base + 3)), 24);
               Identity_Length : constant Natural :=
                 Natural'Min (Natural (Page (Base + PO.Identity_Length_Offset)), PO.Identity_Bytes);
               Name_Length : constant Natural := Natural'Min (Natural (Page (Base + PO.Name_Length_Offset)), PO.Name_Bytes);
               Started : Unsigned_64 := 0;
               Name : String (1 .. PO.Identity_Bytes);
               Length : Natural := 0;
            begin
               for I in reverse 0 .. 7 loop
                  Started := Shift_Left (Started, 8) or Unsigned_64 (Page (Base + PO.Started_Offset + I));
               end loop;
               if Identity_Length > 0 then
                  for I in 1 .. Identity_Length loop
                     Name (I) := Character'Val (Page (Base + PO.Identity_Offset + I - 1));
                  end loop;
                  Length := Identity_Length;
               else
                  for I in 1 .. Name_Length loop
                     Name (I) := Character'Val (Page (Base + PO.Name_Offset + I - 1));
                  end loop;
                  Length := Name_Length;
               end if;
               if Length > 0 then
                  Log_View.Name_Source (View, Pid, Name (1 .. Length), Started);
               end if;
            end;
         end loop;
         First := First + Written;
         exit when Written = 0 or else Unsigned_64 (First) >= Total;
      end loop;
   end Refresh_Names;

   --  Names logstore's launchers recorded (LOG-003): a source that has
   --  exited keeps its name, marked as exited, which the running process
   --  list above no longer has.
   procedure Refresh_Logged_Names is
      package LS renames CuBit.Log_Sources;
      Listed : CuBit.Logging.Source_Page;
      Written : LS.Page_Count;
      Total, Skip : Natural := 0;
      Result : P.Status;
   begin
      loop
         CuBit.Logging.List_Sources (Reader, Skip, Listed, Written, Total, Result);
         exit when Result /= P.OK or else Written = 0;
         for Position in 1 .. Written loop
            declare
               use type LS.Entry_Kind;
               Who : LS.Source_Identity renames Listed (Position).Who;
               Name : constant String :=
                 (if Who.Identity_Used > 0 then LS.Texts.Identity_Of (Who) else LS.Texts.Name_Of (Who));
            begin
               --  Running ones are named from procmgr's process list.
               if Listed (Position).Kind = LS.Exited then
                  Log_View.Name_Source (View, Who.Source, Name & " (exited)", 0);
               end if;
            end;
         end loop;
         Skip := Skip + Written;
         exit when Skip >= Total;
      end loop;
   end Refresh_Logged_Names;

   --  What logstore keeps, through the observer's endpoint.
   procedure Refresh_Kept is
      Level : CuBit.Log_Records.Severity;
      Result : P.Status;
   begin
      CuBit.Logging.Get_Minimum
        (Level, Result, CuBit.Handles.Services.Logstore.Handle (Startup.Logstore));
      if Result = P.OK then
         Log_View.Set_Kept (View, Level);
      end if;
   end Refresh_Kept;

   --  A change the person chose in the keep box, through log-control.
   procedure Apply_Keep_Request is
      Level, Previous : CuBit.Log_Records.Severity;
      Requested : Boolean;
      Result : P.Status;
   begin
      Log_View.Take_Keep_Request (View, Level, Requested);
      if not Requested then
         return;
      end if;
      CuBit.Logging.Set_Minimum (Level, Previous, Result, Startup.Log_Control);
      case Result is
         when P.OK => null;
         when P.Denied | P.Unavailable =>
            Log_View.Set_Keep_Refused
              (View, "Not changed: this program needs log-control (request-service log-control read-write log-control)");
         when others =>
            Log_View.Set_Keep_Refused (View, "Not changed: logstore refused the request");
      end case;
      Refresh_Kept;
   end Apply_Keep_Request;

   procedure Copy_Selected_Record (Win_Arg : CuBit.UI.App.Window) is
      Present : Boolean;
      Result : CuBit.UI.Clipboard.Outcome;
   begin
      Log_View.Selected_Copy (View, Copy_Text_Form, Copy_Literal, Present);
      if Present then
         CuBit.UI.Clipboard.Copy_Built
           (CuBit.UI.App.Surface_ID (Win_Arg), Log_View.LOG_ENTRY_TYPE, Copy_Text_Form, Copy_Literal, Result);
         Log_View.Set_Notice (View, "Copied record to clipboard");
         debugPrint ("logs: copy record " & CuBit.UI.Clipboard.Image (Result) & ASCII.LF);
      end if;
   end Copy_Selected_Record;

   procedure Apply_Copy_Request (Win_Arg : CuBit.UI.App.Window) is
      Requested : Boolean;
   begin
      Log_View.Take_Copy_Request (View, Requested);
      if Requested then
         Copy_Selected_Record (Win_Arg);
      end if;
   end Apply_Copy_Request;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
   begin
      Log_View.Render (View, CuBit.UI.App.Canvas (Win, Damage), CuBit.UI.App.Full_Rect (Win), UI, Controls);
   end Render;

   procedure Handle_Event (Win : in out CuBit.UI.App.Window;
     Event : CuBit.UI.App.Input_Event; Dirty : in out Rect; Running : in out Boolean)
   is
      Redraw : Boolean := False;
      procedure Send (Item : Log_View.Event) is
      begin
         Log_View.Handle (View, Item, Controls, Redraw);
      end Send;
      package Keys renames CuBit.Keys;
      Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
      Shift : constant Boolean := Mods (Keys.Shift);
      Control : constant Boolean := Mods (Keys.Ctrl);
      function Key_Of (Item : Keys.Key) return Log_View.Key_Name is
        (case Item is
            when Keys.Escape => Log_View.Escape,
            when Keys.Enter | Keys.Keypad_Enter => Log_View.Enter,
            when Keys.Backspace => Log_View.Backspace,
            when Keys.Tab => Log_View.Tab,
            when Keys.Space => Log_View.Space,
            when Keys.Left => Log_View.Left,
            when Keys.Right => Log_View.Right,
            when Keys.Delete => Log_View.Delete,
            when Keys.Up => Log_View.Up,
            when Keys.Down => Log_View.Down,
            when Keys.Page_Up => Log_View.Page_Up,
            when Keys.Page_Down => Log_View.Page_Down,
            when Keys.Home => Log_View.Home,
            when Keys.End_Key => Log_View.End_Key,
            when Keys.F3 => Log_View.F3,
            when others => Log_View.No_Key);
      Command : constant Clipboard_Chords.Command :=
        (if Event.kind = CuBit.UI.Input.INPUT_KEY_DOWN
         then CuBit.UI.Clipboard.Command_Of (Event.payload0, Event.payload1)
         else Clipboard_Chords.No_Command);

      --  A clipboard chord on the search field: the toolkit's editor chords.
      procedure Search_Chord (Field : in out CuBit.UI.Editor.Edit_State; Changed : out Boolean) is
         R : constant CuBit.UI.Editor_Clipboard.Result :=
           CuBit.UI.Editor_Clipboard.Handle_Key
             (Field, CuBit.UI.App.Surface_ID (Win), Event.payload0, Event.payload1);
      begin
         Changed := R.Changed;
         debugPrint ("logs: search chord " & CuBit.UI.Clipboard.Image (R.Outcome) & ASCII.LF);
      end Search_Chord;
      procedure Edit_Search is new Log_View.Edit_Search_Field (Search_Chord);

      --  Copy, cut or paste with the table focused: the selected record is
      --  copied as a typed LogEntry; a paste goes to the search field.
      procedure Clipboard_Key is
      begin
         if Log_View.Search_Focused (View) or else Command = Clipboard_Chords.Paste_Command then
            Edit_Search (View, Focus => True);
            Redraw := True;
         elsif Command in Clipboard_Chords.Copy_Command | Clipboard_Chords.Cut_Command then
            Copy_Selected_Record (Win);
            Redraw := True;
         end if;
      end Clipboard_Key;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
      elsif Command /= Clipboard_Chords.No_Command and then
        (Command /= Clipboard_Chords.Select_All_Command or else Log_View.Search_Focused (View))
      then
         Clipboard_Key;
      elsif Event.kind = CuBit.UI.Input.INPUT_CONFIGURE then
         Send ((Kind => Log_View.Resize, X => CuBit.UI.App.Width (Win), Y => CuBit.UI.App.Height (Win), others => <>));
      elsif Event.kind = CuBit.UI.Input.INPUT_KEY_DOWN then
         declare
            K : constant Log_View.Key_Name := Key_Of (CuBit.UI.Input.Key_Of (Event));
         begin
            if K /= Log_View.No_Key then
               Send ((Kind => Log_View.Key_Event, Key => K, Shift => Shift,
                      Control => Control, others => <>));
            end if;
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_TEXT then
         if (Event.payload0 and 16#FFFF_FFFF#) in 32 .. 126 then
            Send ((Kind => Log_View.Text_Event,
                   Character_Value => Character'Val (Event.payload0 and 16#FF#), others => <>));
         end if;
      elsif Event.kind in CuBit.UI.Input.INPUT_POINTER_DOWN | CuBit.UI.Input.INPUT_POINTER_UP |
                          CuBit.UI.Input.INPUT_POINTER_MOVE
      then
         if Event.kind = CuBit.UI.Input.INPUT_POINTER_MOVE then
            declare
               Tip_Dmg : Rect;
            begin
               Log_View.Handle_Tooltip_Pointer
                 (View, Controls, CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event),
                  CuBit.Monotonic.Milliseconds, Tip_Dmg);
               if not Is_Empty (Tip_Dmg) then
                  Dirty := CuBit.UI.App.Full_Rect (Win);
               end if;
            end;
         end if;
         --  After App.Run's retained dispatch; the view handles what it means.
         Send ((Kind => Log_View.Pointer_Event,
                Action => (if Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN then CuBit.UI.Controls.Pointer_Press
                           elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_UP then CuBit.UI.Controls.Pointer_Release
                           else CuBit.UI.Controls.Pointer_Move),
                X => CuBit.UI.Input.Pointer_X (Event), Y => CuBit.UI.Input.Pointer_Y (Event), others => <>));
      elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_WHEEL then
         Send ((Kind => Log_View.Wheel, Steps => CuBit.UI.Input.Pointer_Wheel_Delta (Event),
                X => CuBit.UI.Input.Pointer_X (Event), Y => CuBit.UI.Input.Pointer_Y (Event), others => <>));
      end if;
      Apply_Keep_Request;
      Apply_Copy_Request (Win);
      if Redraw then Dirty := CuBit.UI.App.Full_Rect (Win); end if;
   end Handle_Event;

   function Deadline return Unsigned_64 is
      Tip_Due : constant Unsigned_64 := Log_View.Next_Tooltip_Deadline (View);
   begin
      if Tip_Due /= 0 and then (Due = 0 or else Tip_Due < Due) then
         return Tip_Due;
      end if;
      return Due;
   end Deadline;

   --  A gap read just before the record it belongs before (Tick).
   Held_Gap : P.Omission := P.No_Omission;

   procedure Tick (Win : in out CuBit.UI.App.Window; Dirty : in out Rect; Running : in out Boolean) is
      pragma Unreferenced (Running);
      Event : P.Event;
      Missing : P.Omission;
      Tally : P.Source_Tally;
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : Rect;
   begin
      Log_View.Tick_Tooltip (View, Now, Tip_Dmg);
      if not Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win);
      end if;
      Due := Now + POLL_MS;
      Log_View.Set_Time (View, Now);
      if Status not in P.OK | P.Empty | P.Gap then
         CuBit.Logging.Subscribe (Reader, Status);
         Log_View.Set_Connection
           (View, (if Status in P.OK | P.Empty | P.Gap then Log_View.Connected
                       elsif Status = P.Denied then Log_View.Denied else Log_View.Unavailable));
         Dirty := CuBit.UI.App.Full_Rect (Win);
      end if;
      if Status in P.OK | P.Empty | P.Gap then
         for I in 1 .. BATCH loop
            CuBit.Logging.Read_Next (Reader, Event, Missing, Tally, Status);
            if Status = P.Gap and then Missing.Not_Retained > 0 and then Missing.Lost = 0 then
               --  Records of a source not retained: shown just before its
               --  next record, at that record's time.
               Held_Gap := Missing;
            elsif Status = P.Gap then
               Log_View.Add_Gap (View, Missing.Lost, Missing.Not_Retained, Missing.Source);
            elsif Status = P.OK then
               if P.Omits (Held_Gap) then
                  Log_View.Add_Gap (View, Held_Gap.Lost, Held_Gap.Not_Retained, Held_Gap.Source,
                                    Event.Monotonic_Ms);
                  Held_Gap := P.No_Omission;
               end if;
               Log_View.Add (View, Event.Monotonic_Ms, Event.Source, Event.Data, Event.Node);
               Unnamed := True;
            end if;
            exit when Status not in P.OK | P.Gap;
         end loop;
         if Status not in P.OK | P.Empty | P.Gap then
            Log_View.Set_Connection (View, Log_View.Unavailable);
         end if;
      end if;
      if Unnamed then
         Refresh_Logged_Names;
         Refresh_Names;
         Unnamed := False;
      end if;
      if Now >= Names_Due then
         --  Every time: a source that exits keeps its name, now marked.
         Refresh_Logged_Names;
         Refresh_Names;
         --  Another log-control holder may have changed what logstore keeps.
         Refresh_Kept;
         Names_Due := Now + NAMES_MS;
      end if;
      --  Only what changed, and not more often than STREAM_FRAME_MS.
      if Log_View.Revision (View) /= Drawn and then Now >= Last_Frame + STREAM_FRAME_MS then
         Dirty := CuBit.UI.Union_Rect (Dirty, Log_View.Content_Area (CuBit.UI.App.Full_Rect (Win)));
         Drawn := Log_View.Revision (View);
         Last_Frame := Now;
      end if;
   end Tick;

   --  Run never blocks in a call to Desktop (Activity_Wait): its input
   --  wait is submitted, and completes when input, or the deadline, arrives.
   procedure Run is new CuBit.UI.App.Run
     (UI, Controls, Render => Render, Handle_Event => Handle_Event,
      Next_Deadline => Deadline, On_Deadline => Tick, Activity_Wait => True);
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   declare
      Announced : Boolean;
      pragma Warnings (Off, Announced);
   begin
      CuBit.Logging.Announce ("logs: started", Announced, Startup.Logstore);
   end;
   Log_View.Initialize (View);
   declare
      Open_Outcome : CuBit.UI.App.Open_Result;
   begin
      CuBit.UI.App.Open (Win, WINDOW_WIDTH, WINDOW_HEIGHT,
        CuBit.Desktop_Protocol.Feature_Bits
          ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
            CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Maximizable |
            CuBit.Desktop_Protocol.Closeable | CuBit.Desktop_Protocol.Graceful_Close => True,
            others => False]),
        Open_Outcome, title => "Logs", protected_frames => True);
      Opened := Open_Outcome in CuBit.UI.App.Opened;
   end;
   if Opened then
      Log_View.Handle
        (View, (Kind => Log_View.Resize, X => CuBit.UI.App.Width (Win), Y => CuBit.UI.App.Height (Win),
                    others => <>), Controls, Opened);
      Due := CuBit.Monotonic.Milliseconds + 1;
      debugPrint ("logs: window ready" & ASCII.LF);
      Run (Win);
      CuBit.UI.App.Close (Win);
   end if;
end Main;
