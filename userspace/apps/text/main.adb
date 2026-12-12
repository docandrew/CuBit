------------------------------------------------------------------------------
--  CuBit Text (docs/text-editor.md)
--  The platform glue only: the shell (Text_Shell) and the editor core
--  (userspace/lib/text) are the units the hosted harness runs
--  (tests/text-editor). This translates the desktop's input into shell
--  events, runs the shell's pump between frames, and waits once, in
--  CuBit.UI.App.Run (Activity_Wait), for input, the filesystem's wake or
--  the shell's next deadline. Nothing here blocks on the filesystem: files
--  load and save through Text_Host_Native, a request at a time.
------------------------------------------------------------------------------
with Ada.Command_Line;
with CuBit.Console_Route;
with CuBit.Keys;
with CuBit.Waits;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Desktop_Protocol;
with CuBit.Logging;
with CuBit.Monotonic;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Recovery;
with CuBit.UI.State;
with Text_Hosts;
with Startup;
with Text_Commands; use Text_Commands;
with Text_Documents;
with Text_Host_Native;
with Text_Limits;
with Text_Shell;

procedure Main is
   package Keys renames CuBit.Keys;
   use type Text_Documents.Document_Access;

   CODE_POINT_MASK : constant Unsigned_64 := 16#FFFF_FFFF#;
   FIRST_PRINTABLE : constant := 16#20#;
   DELETE_CODE : constant := 16#7F#;

   INITIAL_WIDTH : constant := 900;
   INITIAL_HEIGHT : constant := 600;
   MINIMUM_WIDTH : constant := 480;
   MINIMUM_HEIGHT : constant := 280;
   --  Room per document for typing and pasting beyond its file (explicit;
   --  the store grows in chunks only as text arrives).
   EDIT_BYTES : constant := 64 * 1_048_576;
   PUMP_BUDGET : constant Text_Limits.Work_Budget := 50_000;
   MICROSECONDS_PER_MILLISECOND : constant := 1_000;

   Win : CuBit.UI.App.Window;
   UI : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Host : aliased Text_Host_Native.Host;
   App : Text_Shell.Shell;
   Opened : Boolean;
   Busy : Boolean := True;
   First_Frame : Boolean := True;
   Last_Pump_Us : Unsigned_64 := 0;
   --  What the markers last reported.
   Was_Loading, Was_Saving : Boolean := False;
   Last_Cursors : Natural := 1;
   Last_Message : String (1 .. 240) := [others => ' '];
   Last_Message_Length : Natural := 0;

   function Now_Us return Unsigned_64 is
      Reading : constant CuBit.Monotonic.Reading := CuBit.Monotonic.Read;
   begin
      return (if Reading.Available then Reading.Microseconds
              else CuBit.Monotonic.Milliseconds * MICROSECONDS_PER_MILLISECOND);
   end Now_Us;

   Started_Us : Unsigned_64 := 0;

   --  Microseconds since Text started, for the serial markers.
   function Since (Moment : Unsigned_64) return String;

   function Decimal (Value : Unsigned_64) return String is
      Image : constant String := Unsigned_64'Image (Value);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Since (Moment : Unsigned_64) return String is
     (if Moment >= Started_Us and then Moment /= 0 then Decimal (Moment - Started_Us) else "-");

   function Key_Of (Item : Keys.Key) return Text_Commands.Key is
     (case Item is
         when Keys.A .. Keys.Z =>
           Text_Commands.Key'Val (Text_Commands.Key'Pos (Key_A) + (Keys.Key'Pos (Item) - Keys.Key'Pos (Keys.A))),
         when Keys.Digit_0 .. Keys.Digit_9 =>
           Text_Commands.Key'Val (Text_Commands.Key'Pos (Key_0) + (Keys.Key'Pos (Item) - Keys.Key'Pos (Keys.Digit_0))),
         when Keys.F1 .. Keys.F12 =>
           Text_Commands.Key'Val (Text_Commands.Key'Pos (F1) + (Keys.Key'Pos (Item) - Keys.Key'Pos (Keys.F1))),
         when Keys.Escape => Escape, when Keys.Enter | Keys.Keypad_Enter => Enter,
         when Keys.Backspace => Backspace, when Keys.Tab => Tab, when Keys.Space => Space,
         when Keys.Up => Up, when Keys.Down => Down, when Keys.Left => Left, when Keys.Right => Right,
         when Keys.Page_Up => Page_Up, when Keys.Page_Down => Page_Down,
         when Keys.Home => Home, when Keys.End_Key => End_Key,
         when Keys.Insert => Insert_Key, when Keys.Delete => Delete,
         when Keys.Minus => Minus, when Keys.Equals => Equals,
         when Keys.Left_Bracket => Left_Bracket, when Keys.Right_Bracket => Right_Bracket,
         when Keys.Semicolon => Semicolon, when Keys.Apostrophe => Quote,
         when Keys.Grave => Grave, when Keys.Backslash => Backslash,
         when Keys.Comma => Comma, when Keys.Period => Period, when Keys.Slash => Slash,
         when others => No_Key);

   --  A code point as UTF-8.
   function UTF_8 (Code : Unsigned_64) return String is
      function B (Value : Unsigned_64) return Character is (Character'Val (Natural (Value and 16#FF#)));
   begin
      if Code < 16#80# then
         return [1 => B (Code)];
      elsif Code < 16#800# then
         return [B (16#C0# or Shift_Right (Code, 6)), B (16#80# or (Code and 16#3F#))];
      elsif Code < 16#1_0000# then
         return [B (16#E0# or Shift_Right (Code, 12)), B (16#80# or (Shift_Right (Code, 6) and 16#3F#)),
                 B (16#80# or (Code and 16#3F#))];
      elsif Code <= 16#10_FFFF# then
         return [B (16#F0# or Shift_Right (Code, 18)), B (16#80# or (Shift_Right (Code, 12) and 16#3F#)),
                 B (16#80# or (Shift_Right (Code, 6) and 16#3F#)), B (16#80# or (Code and 16#3F#))];
      end if;
      return "";
   end UTF_8;

   --  Visibility: serial markers (tests/headless) and log records follow
   --  what the shell shows; nothing in the shell depends on them.
   procedure Report is
      D : constant Text_Documents.Document_Access := Text_Shell.Active_Document (App);
      Message : constant String := Text_Shell.Status_Message (App);
   begin
      if Was_Loading and then not Text_Shell.Loading (App) and then D /= null then
         declare
            Times : constant Text_Host_Native.Load_Times := Text_Host_Native.Last_Load (Host);
         begin
            debugPrint ("text: opened " & Text_Documents.Name (D.all) & " lines="
                        & Decimal (Unsigned_64 (Text_Documents.Line_Total (D.all)))
                        & " bytes=" & Decimal (Unsigned_64 (Text_Documents.Length (D.all)))
                        & " t_us=" & Since (Now_Us) & " open_sent=" & Since (Times.Open_Sent)
                        & " open_reaped=" & Since (Times.Open_Reaped) & " read_sent=" & Since (Times.Read_Sent)
                        & " read_reaped=" & Since (Times.Read_Reaped) & ASCII.LF);
         end;
      end if;
      Was_Loading := Text_Shell.Loading (App);
      if Was_Saving and then not Text_Shell.Saving (App) and then D /= null then
         debugPrint ((if Text_Documents.Modified (D.all) then "text: save failed " else "text: saved ")
                     & Text_Documents.Name (D.all) & " bytes=" & Decimal (Unsigned_64 (Text_Documents.Length (D.all)))
                     & " reply=" & Decimal (Unsigned_64 (Text_Host_Native.Last_Reply (Host))) & ASCII.LF);
      end if;
      Was_Saving := Text_Shell.Saving (App);
      if D /= null and then Text_Documents.Selection_Count (D.all) /= Last_Cursors then
         Last_Cursors := Text_Documents.Selection_Count (D.all);
         debugPrint ("text: cursors " & Decimal (Unsigned_64 (Last_Cursors)) & ASCII.LF);
      end if;
      if Message'Length /= Last_Message_Length
        or else Message /= Last_Message (1 .. Natural'Min (Last_Message_Length, Last_Message'Length))
      then
         Last_Message_Length := Natural'Min (Message'Length, Last_Message'Length);
         Last_Message (1 .. Last_Message_Length) := Message (Message'First .. Message'First + Last_Message_Length - 1);
         if Message'Length > 0 then
            debugPrint ("text: status " & Message & ASCII.LF);
         end if;
      end if;
   end Report;

   procedure Collect (Dirty : in out Rect) is
      Area : Rect;
   begin
      Text_Shell.Set_Bounds (App, CuBit.UI.App.Full_Rect (Win));
      Text_Shell.Take_Damage (App, Area);
      if not Is_Empty (Area) then
         Dirty := Union_Rect (Dirty, Area);
      end if;
      Report;
   end Collect;

   ---------------------------------------------------------------------------
   --  Recovery copies (PWR-003, CuBit.UI.Recovery): at a System_Shutdown
   --  close every modified document is written, as it would be saved, to
   --  Text's recovery place, never over its own file; at the next launch
   --  each copy there is opened again with a note.
   ---------------------------------------------------------------------------
   IDENTITY : constant String := "com.cubit.text";
   --  Between polls of a recovery write (the filesystem queue answers).
   RECOVERY_POLL_MS : constant := 2;
   Copy_Chunk : String (1 .. 65_536);
   --  The next recovery copy to look for at launch (0: done).
   Restore_Next : Natural := 1;

   --  Write Document's bytes to Copy within Deadline (GETTIME ms).
   procedure Write_Copy
     (D : Text_Documents.Document; Copy : String; Deadline : Unsigned_64; Ok : out Boolean)
   is
      use type Text_Hosts.File_Status;
      Status : Text_Hosts.File_Status;
      Total : constant Natural := Natural (Text_Documents.Length (D));
      Step : constant Positive := Positive'Min (Copy_Chunk'Length, Text_Host_Native.Chunk_Limit (Host));
      Offset : Natural := 0;
      Ignore : Unsigned_64;
      function Late return Boolean is (CuBit.Monotonic.Milliseconds >= Deadline);
   begin
      Ok := False;
      Text_Host_Native.Start_Save (Host, Copy, Status);
      if Status not in Text_Hosts.Done | Text_Hosts.Pending then
         return;
      end if;
      while Offset < Total loop
         declare
            Count : constant Positive := Natural'Min (Step, Total - Offset);
         begin
            Text_Documents.Read (D, Text_Limits.Byte_Offset (Offset), Copy_Chunk (1 .. Count));
            loop
               Text_Host_Native.Save_Chunk (Host, Copy_Chunk (1 .. Count), Status);
               exit when Status /= Text_Hosts.Busy;
               Text_Host_Native.Poll_Save (Host, Status);
               if Status not in Text_Hosts.Pending | Text_Hosts.Done or else Late then
                  return;
               end if;
               Ignore := CuBit.Waits.Sleep_For (RECOVERY_POLL_MS);
            end loop;
            if Status not in Text_Hosts.Done | Text_Hosts.Pending then
               return;
            end if;
            Offset := Offset + Count;
         end;
      end loop;
      Text_Host_Native.Finish_Save (Host, Status);
      loop
         Text_Host_Native.Poll_Save (Host, Status);
         exit when Status /= Text_Hosts.Pending or else Late;
         Ignore := CuBit.Waits.Sleep_For (RECOVERY_POLL_MS);
      end loop;
      Ok := Status = Text_Hosts.Done;
   end Write_Copy;

   procedure Save_Recovery (Win : in out CuBit.UI.App.Window; Reason : CuBit.UI.Input.Close_Reason) is
      pragma Unreferenced (Win);
      use type CuBit.UI.Input.Close_Reason;
      Deadline : constant Unsigned_64 := CuBit.Monotonic.Milliseconds + CuBit.UI.Recovery.Budget_Milliseconds;
      Written : Natural := 0;
   begin
      if Reason /= CuBit.UI.Input.System_Shutdown then
         return;
      end if;
      for T in 1 .. Text_Shell.Tabs (App) loop
         declare
            D : constant Text_Documents.Document_Access := Text_Shell.Document (App, T);
            Ok : Boolean;
         begin
            if D /= null and then Text_Documents.Modified (D.all) then
               if Written = CuBit.UI.Recovery.Maximum_Copies then
                  debugPrint ("text: recovery: more unsaved documents than copies; "
                              & Text_Documents.Name (D.all) & " is left out" & ASCII.LF);
               else
                  Written := Written + 1;
                  declare
                     Copy : constant String := CuBit.UI.Recovery.Copy_Name (IDENTITY, Written);
                  begin
                     Write_Copy (D.all, Copy, Deadline, Ok);
                     debugPrint ("text: recovery copy of " & Text_Documents.Name (D.all) & " -> " & Copy
                                 & (if Ok then " written bytes=" & Decimal (Unsigned_64 (Text_Documents.Length (D.all)))
                                    else " FAILED") & ASCII.LF);
                  end;
               end if;
            end if;
         end;
      end loop;
      debugPrint ("text: shutdown: " & Decimal (Unsigned_64 (Written)) & " recovery copies; exiting" & ASCII.LF);
   end Save_Recovery;

   --  At launch, after the first document: open each recovery copy there,
   --  one at a time, until one is missing.
   procedure Restore_Step is
      use type Text_Shell.Probe_Result;
   begin
      if Restore_Next = 0 or else Text_Shell.Loading (App) then
         return;
      elsif Text_Shell.Probe (App) = Text_Shell.Missing or else Restore_Next > CuBit.UI.Recovery.Maximum_Copies then
         Restore_Next := 0;
      elsif Text_Shell.Probe (App) /= Text_Shell.Probing then
         Text_Shell.Open_If_Present (App, CuBit.UI.Recovery.Copy_Name (IDENTITY, Restore_Next));
         Restore_Next := Restore_Next + 1;
      end if;
   end Restore_Step;

   procedure Pump_Shell (Dirty : in out Rect) is
      Start : constant Unsigned_64 := Now_Us;
      Changed : Boolean;
   begin
      Text_Shell.Set_Clock (App, Start);
      Text_Shell.Pump (App, PUMP_BUDGET, Busy, Changed);
      Restore_Step;
      Last_Pump_Us := Now_Us - Start;
      Text_Host_Native.Arm_Wake (Host);
      Collect (Dirty);
   end Pump_Shell;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
      Start : constant Unsigned_64 := Now_Us;
   begin
      Text_Shell.Follow_Theme (App);
      Text_Shell.Render (App, CuBit.UI.App.Canvas (Win, Damage), CuBit.UI.App.Full_Rect (Win));
      Text_Shell.Note_Frame (App, Now_Us - Start, Last_Pump_Us);
      if First_Frame then
         First_Frame := False;
         debugPrint ("text: first frame presented render_us=" & Decimal (Now_Us - Start) & " t_us=" & Since (Now_Us)
                     & ASCII.LF);
      end if;
   end Render;

   procedure Handle_Event
     (Win : in out CuBit.UI.App.Window; Event : CuBit.UI.App.Input_Event; Dirty : in out Rect;
      Running : in out Boolean)
   is
      --  This event's own modifiers; none are remembered across events.
      Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
      Shift : constant Boolean := Mods (Keys.Shift);
      Control : constant Boolean := Mods (Keys.Ctrl);
      Alt : constant Boolean := Mods (Keys.Alt);
      Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
      Time_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      Text_Shell.Set_Clock (App, Now_Us);
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
      elsif Event.kind = CuBit.UI.Input.INPUT_CONFIGURE then
         Text_Shell.Set_Bounds (App, CuBit.UI.App.Full_Rect (Win));
         Text_Shell.Handle (App, (Kind => Text_Shell.Resize_Event, others => <>));
         Dirty := CuBit.UI.App.Full_Rect (Win);
      elsif Event.kind in CuBit.UI.Input.INPUT_KEY_DOWN | CuBit.UI.Input.INPUT_KEY_UP
        and then Pressed in Keys.Left_Alt | Keys.Right_Alt
      then
         --  Alt alone: the menu bar's keyboard cues show while it is held.
         Text_Shell.Handle (App, (Kind => Text_Shell.Modifier_Event, Alt => Alt, others => <>));
      elsif Event.kind = CuBit.UI.Input.INPUT_KEY_DOWN then
         declare
            K : constant Text_Commands.Key := Key_Of (Pressed);
         begin
            --  Printable keys without Ctrl or Alt arrive as text events.
            if K /= No_Key and then (Control or else Alt or else K not in Key_A .. Key_9 | Space .. Grave) then
               Text_Shell.Handle (App, Text_Shell.Key (K, Control, Shift, Alt));
            end if;
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_TEXT then
         declare
            Code : constant Unsigned_64 := Event.payload0 and CODE_POINT_MASK;
         begin
            if not Control and then not Alt and then Code >= FIRST_PRINTABLE and then Code /= DELETE_CODE then
               Text_Shell.Handle (App, Text_Shell.Typed (UTF_8 (Code)));
            end if;
         end;
      elsif Event.kind in CuBit.UI.Input.INPUT_POINTER_DOWN | CuBit.UI.Input.INPUT_POINTER_UP
                          | CuBit.UI.Input.INPUT_POINTER_MOVE
      then
         Text_Shell.Handle
           (App, (Kind => Text_Shell.Pointer_Event,
                  Action => (if Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN then Text_Shell.Press
                             elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_UP then Text_Shell.Release
                             else Text_Shell.Move),
                  X => CuBit.UI.Input.Pointer_X (Event), Y => CuBit.UI.Input.Pointer_Y (Event), Time_Ms => Time_Ms,
                  Control => Control, Shift => Shift, Alt => Alt, others => <>));
         if Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN and then Text_Shell.Active_Document (App) /= null then
            --  Visibility: each press, its modifiers and the cursors after it.
            debugPrint ("text: press ctrl=" & (if Control then "1" else "0") & " alt=" & (if Alt then "1" else "0")
                        & " cursors="
                        & Decimal (Unsigned_64 (Text_Documents.Selection_Count (Text_Shell.Active_Document (App).all)))
                        & ASCII.LF);
         end if;
      elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_WHEEL then
         Text_Shell.Handle (App, (Kind => Text_Shell.Wheel_Event, Steps => CuBit.UI.Input.Pointer_Wheel_Delta (Event),
                                  X => CuBit.UI.Input.Pointer_X (Event), Y => CuBit.UI.Input.Pointer_Y (Event),
                                  others => <>));
      end if;
      --  Input often submits requests (a save): move them now.
      Pump_Shell (Dirty);
      if Text_Shell.Quit_Requested (App) then
         Running := False;
      end if;
   end Handle_Event;

   --  Run's deadline, in GETTIME milliseconds: now while pump work waits,
   --  the shell's own deadline otherwise; zero for none.
   function Deadline return Unsigned_64 is
      Due_Us : constant Unsigned_64 := Text_Shell.Next_Deadline_Us (App);
      Now_Ms : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Current_Us : Unsigned_64;
   begin
      if Busy then
         return Now_Ms;
      elsif Due_Us = Unsigned_64'Last then
         return 0;
      end if;
      Current_Us := Now_Us;
      return (if Due_Us <= Current_Us then Now_Ms
              else Now_Ms + (Due_Us - Current_Us) / MICROSECONDS_PER_MILLISECOND + 1);
   end Deadline;

   procedure Tick (Win : in out CuBit.UI.App.Window; Dirty : in out Rect; Running : in out Boolean) is
      pragma Unreferenced (Win);
   begin
      Pump_Shell (Dirty);
      if Text_Shell.Quit_Requested (App) then
         Running := False;
      end if;
   end Tick;

   procedure Run is new CuBit.UI.App.Run
     (UI, Controls, Render => Render, Handle_Event => Handle_Event, Next_Deadline => Deadline,
      On_Deadline => Tick, Activity_Wait => True, On_Activity => Tick,
      Save_Recovery => Save_Recovery);

   Queue_Ready : Boolean;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   Started_Us := Now_Us;
   debugPrint ("text: starting" & ASCII.LF);
   CuBit.Logging.Announce ("text: started", Opened, Startup.Logstore);
   Text_Host_Native.Open (Host, Startup.Text_Filesystem, Queue_Ready);
   debugPrint ((if Queue_Ready then "text: filesystem queue ready" else "text: no filesystem queue")
               & " t_us=" & Since (Now_Us) & ASCII.LF);
      declare
         Has_Arg : constant Boolean :=
           Ada.Command_Line.Argument_Count >= 1
           and then Ada.Command_Line.Argument (1)'Length > 0;
      begin
         Text_Shell.Initialize (App, Host'Unchecked_Access, Dark => False, Edit_Bytes => EDIT_BYTES);
         debugPrint ("text: shell ready t_us=" & Since (Now_Us) & ASCII.LF);
         Text_Shell.Set_Clock (App, Now_Us);
         if Has_Arg then
            declare
               Doc_Path : constant String := Ada.Command_Line.Argument (1);
            begin
               debugPrint ("text: opening " & Doc_Path & ASCII.LF);
               Text_Host_Native.Offer (Host, Doc_Path);
               Text_Shell.Open (App, Doc_Path);
            end;
         else
            debugPrint ("text: starting with blank New Document" & ASCII.LF);
            Text_Shell.New_Document (App, "New Document");
         end if;
      end;
   Was_Loading := Text_Shell.Loading (App);
   declare
      Open_Outcome : CuBit.UI.App.Open_Result;
   begin
      CuBit.UI.App.Open
        (Win, INITIAL_WIDTH, INITIAL_HEIGHT,
         CuBit.Desktop_Protocol.Feature_Bits
           ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
             CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Maximizable |
             CuBit.Desktop_Protocol.Closeable | CuBit.Desktop_Protocol.Graceful_Close => True,
             others => False]),
         Open_Outcome, title => "Text", protected_frames => True,
         minimum_width => MINIMUM_WIDTH, minimum_height => MINIMUM_HEIGHT);
      Opened := Open_Outcome in CuBit.UI.App.Opened;
   end;
   if Opened then
      debugPrint ("text: native window ready t_us=" & Since (Now_Us) & ASCII.LF);
      Text_Host_Native.Set_Surface (Host, CuBit.UI.App.Surface_ID (Win));
      Text_Shell.Set_Bounds (App, CuBit.UI.App.Full_Rect (Win));
      --  The document's open was answered while the window was being
      --  made: take the answer and ask for the first bytes before the
      --  first frame, not after it.
      declare
         Dirty : Rect := (others => 0);
      begin
         Pump_Shell (Dirty);
      end;
      Run (Win);
      CuBit.UI.App.Close (Win);
   end if;
   Text_Host_Native.Close (Host);
   debugPrint ("text: closed" & ASCII.LF);
end Main;
