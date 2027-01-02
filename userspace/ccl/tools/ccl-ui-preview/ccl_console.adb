with CCL_Log_IO;
with Interfaces; use Interfaces;
with System;
with CCL.Catalog;
with CCL.Host_Replay;
with CCL.Host_Values;
with CCL.Language;
with CCL.Sessions;
with CCL.Streams;
with CCL_Console_Shell;
with CCL_Console_View;
with CCL_FS_Watches;
with CCL_Workspace;
with CuBit.File_Selection;
with CCL_Desktop_Platform;
with CCL_Window;
with CCL_Execution;
with CCL_Host_Environment;
with CCL_IPC_Bindings;
with CCL_Program_Bindings;
with CCL_Llm_Bindings;
with CCL_Agent_Bindings;
with CCL_Console_Bindings;
with CCL.Interfaces.Console;
with CCL_REPL_Commands;
with CCL.Failures;
with CuBit.Failures;
with CuBit.UI;

package body CCL_Console is
   package Platform renames CCL_Desktop_Platform;
   use type System.Address;
   use type Platform.Window_Event;
   use type CuBit.UI.Pointer_Cursor_Style;

   WIDTH  : constant := 880;
   HEIGHT : constant := 600;
   MAXIMUM_WIDTH  : constant := 1_280;
   MAXIMUM_HEIGHT : constant := 720;

   --  The window platform's monotonic clock, for clock.monotonic-ms.
   function Live_Clock (Available : out Boolean) return Unsigned_64 is
      Answered : aliased Integer_32 := 0;
      Milliseconds : constant Unsigned_64 := CCL_Window.Clock_Monotonic (Answered'Access);
   begin
      Available := Answered /= 0;
      return Milliseconds;
   end Live_Clock;
   package Host is new CCL_Host_Environment (Live_Clock);

   Visible_Interfaces : CCL.Catalog.Interface_Catalog;
   Granted_Interfaces : CCL.Catalog.Granted_Bindings;

   Shell : CCL_Console_Shell.Shell_State;
   function Console return access CCL_Console_View.View_State is
     (CCL_Console_Shell.Active_View (Shell));
   Window_Handle : System.Address := System.Null_Address;

   --  console.*: this console, programmable from its own cells.
   procedure Set_Title (Text : String) is
   begin
      if Window_Handle /= System.Null_Address and then Text'Length > 0 then
         CCL_Window.Set_Title (Window_Handle, Text'Address, Integer_32 (Text'Length));
      end if;
   end Set_Title;
   function Notation return CCL.Interfaces.Console.Notation is (CCL_Console_View.Notation (Console.all));
   procedure Set_Notation (Value : CCL.Interfaces.Console.Notation) is
   begin
      CCL_Console_View.Set_Notation (Console.all, Value);
   end Set_Notation;
   function Stats return CCL.Interfaces.Console.Statistics is
      Result : CCL.Interfaces.Console.Statistics := CCL_Console_View.Statistics (Console.all);
   begin
      Result.Streams := Host.Open_Streams;
      return Result;
   end Stats;
   package Endpoints is new CCL_Console_Bindings
     (Set_Title, Notation, Set_Notation, CCL_Console_View.Theme, CCL_Console_View.Set_Theme, Stats);

   --  Everything the console can call: the shared host environment, and
   --  console.* for itself.
   type Live_Context is null record;
   Live_Host : Live_Context;
   procedure Invoke_Live
     (Context : in out Live_Context; Binding : Unsigned_32;
      Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
   is
      pragma Unreferenced (Context);
   begin
      Reply.Value := CCL.Host_Values.Integer_Constant (0);
      Reply.Success := False;
      if Endpoints.Handles (Binding) then
         Endpoints.Invoke (Binding, Argument, Reply);
      elsif Host.Handles (Binding) then
         Host.Invoke (Binding, Argument, Reply);
      end if;
   end Invoke_Live;
   procedure Read_Live
     (Context : in out Live_Context; Request : CCL.Streams.View_Request;
      Reply : in out CCL.Streams.View_Reply)
   is
      pragma Unreferenced (Context);
   begin
      Host.Read_Stream (Request, Reply);
   end Read_Live;
   --  Every entry's host calls are logged, so one that stops at (wait t)
   --  on a pending task can run again once t completes without making
   --  them twice (CCL.Host_Replay, CCL.Sessions.Resume_With_Values).
   package Replay is new CCL.Host_Replay (Live_Context, Invoke_Live, Read_Live);
   procedure Submit_Live is new CCL.Sessions.Submit_With_Values
     (Replay.Context, Replay.Invoke_Logged, Read_Stream => Replay.Read_Logged);
   procedure Resume_Live is new CCL.Sessions.Resume_With_Values
     (Replay.Context, Replay.Invoke_Logged, Read_Stream => Replay.Read_Logged);
   Fresh : Replay.Context;
   --  Entries waiting on a task: the task, and the calls to answer again.
   MAXIMUM_PENDING_AWAITS : constant := 4;
   type Pending_Index is range 1 .. MAXIMUM_PENDING_AWAITS;
   Pending : array (Pending_Index) of Replay.Context;
   Waited_On : array (Pending_Index) of CCL.Streams.Handle := [others => CCL.Streams.No_Handle];

   function Not_Resumable (Why : String) return CCL.Failures.Failure is
     (CCL.Failures.Failed (CCL.Failures.Exhausted, Why,
        "wait in an entry of its own, or wait for fewer tasks at a time"));

   --  Entry Index stopped waiting on task Handle; its calls are in Calls.
   procedure Keep_Wait
     (Item : in out CCL.Sessions.Session; Handle : CCL.Streams.Handle; Calls : Replay.Log)
   is
      use type CCL.Streams.Handle;
      Index : constant CCL.Sessions.History_Count := CCL.Sessions.Waiting_Entry (Item, Handle);
      Free : Pending_Index'Base := 0;
   begin
      if Index = 0 then return; end if;
      if Replay.Overflowed (Calls) then
         CCL.Sessions.Abandon_Wait
           (Item, Index, Not_Resumable ("the entry made more than" &
              Natural'Image (Replay.MAX_CALLS) & " service calls before it waited"));
         return;
      end if;
      for P in Pending_Index loop
         --  A slot whose entry is gone (cleared, or scrolled away) is free.
         if Waited_On (P) /= CCL.Streams.No_Handle
           and then CCL.Sessions.Waiting_Entry (Item, Waited_On (P)) = 0
         then
            Waited_On (P) := CCL.Streams.No_Handle;
         end if;
         if Waited_On (P) = CCL.Streams.No_Handle and then Free = 0 then
            Free := P;
         end if;
      end loop;
      if Free = 0 then
         CCL.Sessions.Abandon_Wait
           (Item, Index, Not_Resumable ("more than" & Natural'Image (MAXIMUM_PENDING_AWAITS) &
              " entries are waiting on tasks"));
         return;
      end if;
      Waited_On (Free) := Handle;
      Pending (Free).Calls := Calls;
   end Keep_Wait;

   --  Resume every entry whose task completed.
   procedure Resume_Ready (Item : in out CCL.Sessions.Session; Changed : out Boolean) is
      use type CCL.Streams.Handle;
      use type CCL.Language.Interpretation_Status;
      Outcome : CCL.Language.Interpretation_Result;
      Index : CCL.Sessions.History_Count;
      Resumed : Boolean;
   begin
      Changed := False;
      for P in Pending_Index loop
         if Waited_On (P) /= CCL.Streams.No_Handle and then Host.Task_Done (Waited_On (P)) then
            Index := CCL.Sessions.Waiting_Entry (Item, Waited_On (P));
            Waited_On (P) := CCL.Streams.No_Handle;
            if Index > 0 then
               Replay.Rewind (Pending (P).Calls);
               Resume_Live (Item, Index, CCL.Sessions.Default_Fuel, Granted_Interfaces,
                            Pending (P), Outcome, Resumed);
               Changed := Changed or else Resumed;
               if Resumed and then Outcome.Status = CCL.Language.Waiting_On_Task then
                  Keep_Wait (Item, Outcome.Waited_On, Pending (P).Calls);
               elsif Resumed then
                  --  Reported like an entry that completed when submitted.
                  Platform.REPL_Completed (CCL.Sessions.Result_Image (Outcome));
               end if;
            end if;
         end if;
      end loop;
   end Resume_Ready;
   procedure Submit_Granted
     (Item : in out CCL.Sessions.Session; Source : String;
      Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result;
      Shown : String := "");
   procedure Submit_Granted
     (Item : in out CCL.Sessions.Session; Source : String;
      Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result;
      Shown : String := "") is
   begin
      Replay.Clear (Fresh);
      Submit_Live (Item, Source, Fuel, Granted_Interfaces, Fresh, Outcome, Shown);
      if CCL.Language."=" (Outcome.Status, CCL.Language.Waiting_On_Task) then
         Keep_Wait (Item, Outcome.Waited_On, Fresh.Calls);
      end if;
   end Submit_Granted;
   procedure Submit_Entry is new CCL_REPL_Commands (Submit_Granted);
   function Now_Ms return Unsigned_64 is (CCL_Window.Ticks);
   procedure List_WS_Files
     (Files : out CuBit.File_Selection.File_List; Location : out String; Loc_Len : out Natural)
   is
      Res : CCL_Workspace.Storage_Result;
      Loc : constant String := CCL_Workspace.Location;
   begin
      CCL_Workspace.List_Files (Files, Res);
      pragma Unreferenced (Res);
      Location := [others => ' '];
      Loc_Len := Natural'Min (Loc'Length, Location'Length);
      Location (Location'First .. Location'First + Loc_Len - 1) :=
        Loc (Loc'First .. Loc'First + Loc_Len - 1);
   end List_WS_Files;

   procedure Load_WS_File
     (Name : String; Text : out String; Len : out Natural;
      OK : out Boolean; Err : out String; Err_Len : out Natural)
   is
      use type CCL_Workspace.Storage_Result;
      Buf : CCL_Workspace.Source_Buffer;
      BL  : CCL_Workspace.Source_Length;
      Res : CCL_Workspace.Storage_Result;
   begin
      Text := [others => ' '];
      Len := 0;
      Err := [others => ' '];
      Err_Len := 0;
      CCL_Workspace.Load (Name, Buf, BL, Res);
      OK := Res = CCL_Workspace.Succeeded;
      if OK then
         Len := Natural'Min (BL, Text'Length);
         Text (Text'First .. Text'First + Len - 1) := Buf (1 .. Len);
      else
         declare
            Msg : constant String :=
              CuBit.Failures.Explain
                ("Open " & Name, CCL_Workspace.Failure_Of (Res, Name));
         begin
            Err_Len := Natural'Min (Msg'Length, Err'Length);
            Err (Err'First .. Err'First + Err_Len - 1) := Msg (Msg'First .. Msg'First + Err_Len - 1);
         end;
      end if;
   end Load_WS_File;

   procedure Save_WS_File
     (Name, Text : String; OK : out Boolean; Err : out String; Err_Len : out Natural)
   is
      use type CCL_Workspace.Storage_Result;
      Res : CCL_Workspace.Storage_Result;
   begin
      Err := [others => ' '];
      Err_Len := 0;
      CCL_Workspace.Save_New (Name, Text, Res);
      OK := Res = CCL_Workspace.Succeeded;
      if not OK then
         declare
            Msg : constant String :=
              CuBit.Failures.Explain
                ("Save " & Name, CCL_Workspace.Failure_Of (Res, Name));
         begin
            Err_Len := Natural'Min (Msg'Length, Err'Length);
            Err (Err'First .. Err'First + Err_Len - 1) := Msg (Msg'First .. Msg'First + Err_Len - 1);
         end;
      end if;
   end Save_WS_File;

   procedure Shell_Handle is new CCL_Console_Shell.Handle_Event
     (Submit_Entry, Now_Ms, List_WS_Files, Load_WS_File, Save_WS_File);
   procedure Shell_Command is new CCL_Console_Shell.Run_Command
     (Submit_Entry, Now_Ms, List_WS_Files, Save_WS_File);
   procedure Follow is new CCL_Console_View.Follow (Submit_Entry, Now_Ms);

   --  Every outlet of a program the last entry started gets its own live
   --  card (docs/ccl-launch-parameters.md, "Every outlet gets a card"):
   --  by the run's name when the entry defined one, as in
   --  (window 64 (as.unix.stderr bad)), else by its session stream. Its
   --  outcome gets a live card showing its state: (as.outcome bad).
   procedure Follow_Started (State : in out CCL_Console_View.View_State) is
      Items : CCL_Program_Bindings.Started_Array;
      Count : Natural;
      Source : constant String := CCL_Console_View.Latest_Source (State);
      DEFINE : constant String := "(define ";
      function Defined_Name return String is
      begin
         if Source'Length > DEFINE'Length
           and then Source (Source'First .. Source'First + DEFINE'Length - 1) = DEFINE
         then
            for K in Source'First + DEFINE'Length .. Source'Last loop
               if Source (K) = ' ' then
                  return Source (Source'First + DEFINE'Length .. K - 1);
               elsif Source (K) not in 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' then
                  return "";
               end if;
            end loop;
         end if;
         return "";
      end Defined_Name;
      Name : constant String := Defined_Name;
   begin
      CCL_Program_Bindings.Take_Started (Items, Count);
      for I in 1 .. Count loop
         declare
            use type CCL_Program_Bindings.Started_Kind;
            O : CCL_Program_Bindings.Started_Outlet renames Items (I);
            Program : constant String := O.Program (1 .. O.Program_Length);
            function Image (Value : Integer_64) return String is
               Text : constant String := Integer_64'Image (Value);
            begin
               return Text (Text'First + 1 .. Text'Last);
            end Image;
            --  The run: by its name, else as a Run value.
            Run : constant String :=
              (if Name'Length > 0 then Name
               else "(Run program => """ & O.Launched (1 .. O.Launched_Length) & """ pid => " &
                    Image (O.Pid) & ")");
         begin
            if O.Kind = CCL_Program_Bindings.Outcome_Started then
               --  Its state, live: Running until it ends, then Done with
               --  how it ended (at once, for a run that was already over).
               Follow (State, "(" & Program & ".outcome " & Run & ")");
            else
               declare
                  Accessor : constant String := Program & "." & O.Outlet (1 .. O.Outlet_Length);
                  Reference : constant String :=
                    (if Name'Length > 0 and then Program /= "programs" then "(" & Accessor & " " & Name & ")"
                     else "(stream " & (if O.Integers then "Integer" else "String") & " " &
                          Image (O.Stream) & ")");
               begin
                  Follow (State, (if O.Integers then "(latest " & Reference & ")"
                                  else "(window 64 " & Reference & ")"));
               end;
            end if;
         end;
      end loop;
      --  Each exchange (llm.ask) gets two live cards: its text as it
      --  streams, and its reply once it ends.
      declare
         Exchanges : CCL_Llm_Bindings.Started_Array;
         Started : Natural;
         function Image (Value : Unsigned_64) return String is
            Text : constant String := Unsigned_64'Image (Value);
         begin
            return Text (Text'First + 1 .. Text'Last);
         end Image;
      begin
         CCL_Llm_Bindings.Take_Started (Exchanges, Started);
         for I in 1 .. Started loop
            declare
               Exchange : constant String :=
                 (if Name'Length > 0 and then Started = 1 then Name
                  else "(Llm_Exchange id => " & Image (Exchanges (I)) & ")");
            begin
               Follow (State, "(window 64 (llm.text " & Exchange & "))");
               Follow (State, "(llm.reply " & Exchange & ")");
            end;
         end loop;
      end;
      --  Each agent mission (agent.ask) gets two live cards: its transcript
      --  (text and tool-call cards) as it runs, and its typed reply.
      declare
         Missions : CCL_Agent_Bindings.Started_Array;
         Started : Natural;
         function Image (Value : Unsigned_64) return String is
            Text : constant String := Unsigned_64'Image (Value);
         begin
            return Text (Text'First + 1 .. Text'Last);
         end Image;
      begin
         CCL_Agent_Bindings.Take_Started (Missions, Started);
         for I in 1 .. Started loop
            declare
               Session : constant String :=
                 (if Name'Length > 0 and then Started = 1 then Name
                  else "(Agent_Session id => " & Image (Missions (I)) & ")");
            begin
               Follow (State, "(window 64 (agent.transcript " & Session & "))");
               Follow (State, "(agent.reply " & Session & ")");
            end;
         end loop;
      end;
   end Follow_Started;
   procedure Reevaluate_Live is new CCL.Sessions.Reevaluate_With_Values
     (Live_Context, Invoke_Live, Read_Stream => Read_Live);
   procedure Reevaluate
     (Item : in out CCL.Sessions.Session; Index : CCL.Sessions.History_Index;
      Fuel : CCL.Sessions.Fuel_Budget;
      Outcome : out CCL.Language.Interpretation_Result; Reevaluated : out Boolean;
      Allow_Effectful : Boolean := False) is
   begin
      Reevaluate_Live (Item, Index, Fuel, Granted_Interfaces, Live_Host, Outcome, Reevaluated, Allow_Effectful);
   end Reevaluate;
   procedure Refresh is new CCL_Console_View.Refresh (Reevaluate, Now_Ms);
   procedure Resume_Waits is new CCL_Console_View.Update_Session (Resume_Ready);

   function Console_Holds (Handle : CCL.Streams.Handle) return Boolean is
     ((Console /= null and then CCL_Console_View.Holds_Stream (Console.all, Handle)) or else
      (for some Task_Handle of Waited_On => CCL.Streams."=" (Task_Handle, Handle)));
   --  After every entry and live run: close the streams nothing binds.
   procedure Retain_Streams is new Host.Retain_Streams (Console_Holds);
   --  programs.refresh asked for its programs to be published: build the
   --  catalog anew, every interface with them, now that the entry ended,
   --  and give it to the session. A catalog that does not build leaves the
   --  old one in place.
   Rebuilt_Interfaces : CCL.Catalog.Interface_Catalog;
   Rebuilt_Grants : CCL.Catalog.Granted_Bindings;
   procedure Apply_Program_Refresh is
      Installed : Boolean;
   begin
      if not CCL_Program_Bindings.Refresh_Requested
        and then not CCL_IPC_Bindings.Refresh_Requested
      then
         return;
      end if;
      CCL.Catalog.Initialize (Rebuilt_Interfaces);
      CCL.Catalog.Initialize (Rebuilt_Grants);
      Host.Install (Rebuilt_Interfaces, Rebuilt_Grants, Installed);
      if Installed then Endpoints.Install (Rebuilt_Interfaces, Rebuilt_Grants, Installed); end if;
      if Installed then
         Visible_Interfaces := Rebuilt_Interfaces;
         Granted_Interfaces := Rebuilt_Grants;
         CCL_Console_Shell.Replace_Catalog (Shell, Visible_Interfaces);
         CCL_Log_IO.Announce ("ccl-console: programs republished");
      else
         CCL_Log_IO.Announce ("ccl-console: programs not republished: the catalog did not build");
      end if;
   end Apply_Program_Refresh;

   Canvas : CuBit.UI.Canvas :=
     (addr => System.Null_Address, width => WIDTH, height => HEIGHT,
      pitch => 0, clipEnabled => False, clip => (others => 0), others => <>);

   --  The view's event for a platform event, or No_Event.
   function View_Event_Of
     (Event : Platform.Window_Event; Code, Modifiers : Unsigned_32; X, Y : Integer_32)
      return CCL_Console_View.View_Event
   is
      use CCL_Console_View;
      Shift : constant Boolean := (Modifiers and Platform.SHIFT_MODIFIER) /= 0;
      Control : constant Boolean := (Modifiers and Platform.CONTROL_MODIFIER) /= 0;
      Kind : constant Event_Kind :=
        (case Event is
            when Platform.Text_Input => Text_Input,
            when Platform.Backspace => Backspace,
            when Platform.Delete => Delete,
            when Platform.Left => Left,
            when Platform.Right => Right,
            when Platform.Home => Home,
            when Platform.End_Key => End_Key,
            when Platform.Up => Up,
            when Platform.Down => Down,
            when Platform.Page_Up => Page_Up,
            when Platform.Page_Down => Page_Down,
            when Platform.Enter => Enter,
            when Platform.Run_Source => Run,
            when Platform.Tab => Tab,
            when Platform.Complete_Operation => Complete,
            when Platform.Toggle_Syntax => Toggle_Notation,
            when Platform.Escape => Escape,
            when Platform.Select_All => Select_All,
            when Platform.Pointer_Hover => Pointer_Move,
            when Platform.Pointer_Down | Platform.Double_Click | Platform.Triple_Click => Pointer_Down,
            when Platform.Pointer_Drag => Pointer_Drag,
            when Platform.Pointer_Up => Pointer_Up,
            when Platform.Wheel_Up => Wheel_Up,
            when Platform.Wheel_Down => Wheel_Down,
            when others => No_Event);
   begin
      return (Kind => Kind,
              Character_Value => (if Code <= 127 then Character'Val (Code) else ' '),
              X => (if X > 0 then Natural (X) else 0),
              Y => (if Y > 0 then Natural (Y) else 0),
              Shift => Shift, Control => Control);
   end View_Event_Of;

   --  Copy, cut and paste (docs/clipboard.md). A result copies as a typed
   --  value; a paste of one inserts its literal, so it reads back with its
   --  type. Called only for the event the user's own chord produced.
   MAXIMUM_PASTE : constant := 8_192;
   procedure Clipboard_Event
     (Event : Platform.Window_Event; Redraw : in out Boolean)
   is
      use CCL_Console_View;
      Copied, Changed, Typed, Pasted : Boolean := False;
      Text : String (1 .. MAXIMUM_PASTE);
      Last : Natural;
   begin
      if Event = Platform.Paste_Clipboard then
         Platform.Paste (Text, Last, Typed, Pasted);
         if Pasted then
            Insert_Pasted (Console.all, Text (1 .. Last), Changed);
         end if;
      else
         case Copy_Source (Console.all) is
            when Input_Selection =>
               Copied := Platform.Copy_Text (Copy_Text (Console.all));
               if Copied and then Event = Platform.Cut_Selection then
                  Delete_Selection (Console.all, Changed);
               end if;
            when Typed_Result =>
               Copied := Platform.Copy_Value
                 (Copy_Type (Console.all), Copy_Text (Console.all), Copy_Literal (Console.all));
            when Nothing_To_Copy =>
               null;
         end case;
      end if;
      Redraw := Redraw or else Changed;
   end Clipboard_Event;

   procedure Run is
      Installed : Boolean;
   begin
      CCL_Log_IO.Announce ("ccl-console: started");
      Platform.Activate (Name => "ccl-console", Title => "CCL Console");
      CCL.Catalog.Initialize (Visible_Interfaces);
      CCL.Catalog.Initialize (Granted_Interfaces);
      Host.Install (Visible_Interfaces, Granted_Interfaces, Installed);
      if Installed then Endpoints.Install (Visible_Interfaces, Granted_Interfaces, Installed); end if;
      if not Installed then raise Program_Error with "invalid CCL host environment"; end if;
      CCL_Console_Shell.Initialize (Shell, Visible_Interfaces);
      declare
         Handle_Window : constant System.Address :=
           CCL_Window.Open (Integer_32 (WIDTH), Integer_32 (HEIGHT));
         Surface_Width : aliased Integer_32 := Integer_32 (WIDTH);
         Surface_Height : aliased Integer_32 := Integer_32 (HEIGHT);
         Running : Boolean := Handle_Window /= System.Null_Address;
         Needs_Render : Boolean := True;
         Last_Pointer : CuBit.UI.Pointer_Cursor_Style := CuBit.UI.Pointer_Default;

         procedure Prepare_Surface is
            Old_Width : constant Natural := Canvas.width;
            Old_Height : constant Natural := Canvas.height;
         begin
            if CCL_Window.Prepare_Frame
              (Handle_Window, Integer_32 (WIDTH), Integer_32 (HEIGHT),
               Integer_32 (MAXIMUM_WIDTH), Integer_32 (MAXIMUM_HEIGHT),
               Surface_Width'Access, Surface_Height'Access) /= 0
            then
               Running := False;
            else
               Canvas.width := Natural (Surface_Width);
               Canvas.height := Natural (Surface_Height);
               Needs_Render := Needs_Render or else
                 Canvas.width /= Old_Width or else Canvas.height /= Old_Height;
            end if;
         end Prepare_Surface;

         --  One input event (UI-039: the platform's loop polls and waits).
         procedure Handle_Input
           (Polled : Platform.Window_Event; Event_Code, Event_Modifiers : Unsigned_32;
            X, Y : Integer_32)
         is
            Submitted, Redraw : Boolean;
            Bounds : constant CuBit.UI.Rect := (0, 0, Canvas.width, Canvas.height);
            Shift_Held : constant Boolean := (Event_Modifiers and Platform.SHIFT_MODIFIER) /= 0;
         begin
            if Polled = Platform.Close_Request then
               Running := False;
            elsif Polled = Platform.Copy_Selection
              and then CCL_Console_View.Graph_Mode (Console.all)
              and then CCL_Console_View.Input_Text (Console.all)'Length = 0
              and then CCL_Console_View.Selected_Count (Console.all) > 0
            then
               Shell_Command
                 (Shell,
                  (if Shift_Held then CCL_Console_Shell.Cmd_Copy_Pipeline else CCL_Console_Shell.Cmd_Copy_Nodes),
                  Submitted, Redraw);
               Needs_Render := Needs_Render or else Redraw;
            elsif Polled = Platform.Paste_Clipboard
              and then CCL_Console_View.Graph_Mode (Console.all)
              and then CCL_Console_View.Input_Text (Console.all)'Length = 0
              and then CCL_Console_Shell.Clipboard_Node_Count (Shell) > 0
            then
               Shell_Command
                 (Shell,
                  (if Shift_Held then CCL_Console_Shell.Cmd_Paste_And_Wire else CCL_Console_Shell.Cmd_Paste_Nodes),
                  Submitted, Redraw);
               Needs_Render := Needs_Render or else Redraw;
               if Submitted then
                  Follow_Started (Console.all);
                  Apply_Program_Refresh;
                  Retain_Streams;
                  Platform.REPL_Completed (CCL_Console_View.Latest_Result (Console.all));
               end if;
            elsif Polled in Platform.Copy_Selection | Platform.Cut_Selection |
              Platform.Paste_Clipboard
            then
               Clipboard_Event (Polled, Needs_Render);
            else
               Shell_Handle
                 (Shell, View_Event_Of (Polled, Event_Code, Event_Modifiers, X, Y),
                  Bounds, Submitted, Redraw);
               Needs_Render := Needs_Render or else Redraw;
               if Submitted then
                  Follow_Started (Console.all);
                  Apply_Program_Refresh;
                  Retain_Streams;
                  Platform.REPL_Completed (CCL_Console_View.Latest_Result (Console.all));
               end if;
            end if;
         end Handle_Input;

         --  After input and when a deadline passes: the window's size,
         --  the pointer, stream elements, finished tasks and live cells.
         procedure Work is
         begin
            Prepare_Surface;
            if not Running then return; end if;
            if CCL_Console_Shell.Pointer_Style (Shell) /= Last_Pointer then
               Last_Pointer := CCL_Console_Shell.Pointer_Style (Shell);
               CCL_Window.Set_Cursor
                 (Handle_Window, Integer_32 (CuBit.UI.Pointer_Cursor_Style'Enum_Rep (Last_Pointer)));
            end if;
            --  Stream elements that are due; live cells read them next.
            declare
               Arrived : Boolean;
            begin
               Host.Pump_Streams (Arrived);
               if Arrived then CCL_Console_View.Note_Arrival (Console.all); end if;
            end;
            --  Filesystem watch events (Queue_Watch): invalidate matching live FS cells.
            declare
               FS_Changed : Boolean;
               FS_Path    : String (1 .. CCL_FS_Watches.Maximum_Path);
               FS_Len     : Natural;
            begin
               CCL_FS_Watches.Poll_Changed (FS_Changed, FS_Path, FS_Len);
               if FS_Changed then
                  CCL_Console_View.Note_FS_Change (Console.all, FS_Path (1 .. FS_Len));
               end if;
            end;
            --  Entries whose task completed.
            declare
               Redraw : Boolean;
            begin
               Resume_Waits (Console.all, Redraw);
               if Redraw then
                  Follow_Started (Console.all);
                  Apply_Program_Refresh;
                  Retain_Streams;
               end if;
               Needs_Render := Needs_Render or else Redraw;
            end;
            --  Live cells whose time has come.
            declare
               Due : constant Unsigned_64 := CCL_Console_View.Next_Deadline (Console.all);
               Redraw : Boolean;
            begin
               if Due /= 0 and then CCL_Window.Ticks >= Due then
                  Refresh (Console.all, Redraw);
                  Retain_Streams;
                  Needs_Render := Needs_Render or else Redraw;
               end if;
            end;
         end Work;

         function Take_Damage return CuBit.UI.Rect is
            Bounds : constant CuBit.UI.Rect := (0, 0, Canvas.width, Canvas.height);
            Area   : CuBit.UI.Rect;
         begin
            if not Needs_Render then return (others => 0); end if;
            Needs_Render := False;
            Area := CCL_Console_Shell.Take_Damage (Shell, Bounds);
            if CuBit.UI.Is_Empty (Area) then
               return Bounds;
            end if;
            return Area;
         end Take_Damage;

         procedure Draw (Target : in out CuBit.UI.Canvas; Area : CuBit.UI.Rect) is
            Clipped : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (Target, Area);
         begin
            Canvas := Target;
            CCL_Console_Shell.Draw (Shell, Clipped, (0, 0, Target.width, Target.height));
         end Draw;

         --  The next live cell, or the next stream element.
         function Wake_At return Unsigned_64 is
            Due : constant Unsigned_64 := CCL_Console_View.Next_Deadline (Console.all);
            Stream_Delay : constant Unsigned_64 := Host.Next_Stream_Delay;
            Ticks : constant Unsigned_64 := CCL_Window.Ticks;
            Next : constant Unsigned_64 := Unsigned_64'Min
              ((if Due = 0 then Unsigned_64'Last else Due),
               (if Stream_Delay > Unsigned_64'Last - Ticks then Unsigned_64'Last
                else Ticks + Stream_Delay));
         begin
            return (if Next = Unsigned_64'Last then 0 else Next);
         end Wake_At;

         function Is_Running return Boolean is (Running);

         procedure Event_Loop is new Platform.Run_Window
           (Handle => Handle_Input, Work => Work, Take_Damage => Take_Damage, Draw => Draw,
            Wake_At => Wake_At, Running => Is_Running);
      begin
         Window_Handle := Handle_Window;
         Prepare_Surface;
         if Running then
            Event_Loop (Handle_Window);
         end if;
         CCL_FS_Watches.Clear;
         CCL_Execution.Stop;
         CCL_Window.Close (Handle_Window);
      end;
   end Run;
end CCL_Console;
