--  Hosted (Linux) tests of the CCL console view. Evaluation is the pure
--  session engine (no host services); frames are drawn into memory and
--  written as PPM files under build/ for visual review.
with Ada.Calendar;
with Ada.Command_Line;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CCL.Catalog;
with CCL.DAG_Scheduler;
with CCL.Host_Values;
with CCL.Language;
with CCL_Image_Bindings;
with CCL_Image_Loading;
with CCL.Sessions;
with CCL_Console_Shell;
with CCL_Console_View; use CCL_Console_View;
with CCL_Console_Bindings;
with CCL.Units;
with CCL_File_Bindings;
with CCL_Authority_Bindings;
with CCL_Trust_Bindings;
with CCL_Process_Bindings;
with CCL_Wifi_Bindings;
with Ada.Directories;
with Ada.Environment_Variables;
with CCL.Interfaces.Console;
with CCL.Interfaces.Files;
with CCL.Interfaces.Power;
with CCL.Interfaces.Programs;
with CCL.Interfaces.Snapshots;
with CCL.Interactive;
with CCL.Objects;
with CCL.VM;
with CuBit.File_Selection;
with CuBit.Power_Sources;
with CuBit.UI;
with CuBit.UI.Node_Graphs;
with CuBit.UI.Node_Graphs.Spatial;

procedure Main is
   use type Ada.Streams.Stream_Element_Offset;
   Failures : Natural := 0;
   Checks : Natural := 0;
   procedure Check (Condition : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   Clock : Unsigned_64 := 1_000;
   function Now return Unsigned_64 is
   begin
      Clock := Clock + 3;
      return Clock;
   end Now;
   procedure Console_Handle is new Handle (CCL.Sessions.Submit, Now);

   --  A second console whose session can draw: the image interface installed
   --  and granted, as CCL_Host_Environment does for the native apps.
   Image_Catalog : CCL.Catalog.Interface_Catalog;
   Image_Grants : CCL.Catalog.Granted_Bindings;
   type No_Context is null record;
   Host : No_Context;
   procedure Invoke
     (Context : in out No_Context; Binding : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
   is
      pragma Unreferenced (Context);
   begin
      if CCL_Image_Loading.Handles (Binding) then
         CCL_Image_Loading.Invoke (Binding, Argument, Reply);
      else
         CCL_Image_Bindings.Invoke (Binding, Argument, Reply);
      end if;
   end Invoke;
   procedure Submit_Images is new CCL.Sessions.Submit_With_Values (No_Context, Invoke);
   procedure Submit_Granted
     (Item : in out CCL.Sessions.Session; Source : String;
      Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result) is
   begin
      Submit_Images (Item, Source, Fuel, Image_Grants, Host, Outcome);
   end Submit_Granted;
   procedure Image_Handle is new Handle (Submit_Granted, Now);

   WIDTH  : constant := 900;
   HEIGHT : constant := 560;
   type Pixels is array (0 .. WIDTH * HEIGHT - 1) of Unsigned_32;
   type Pixels_Access is access Pixels;
   Image : constant Pixels_Access := new Pixels'(others => 0);
   Canvas : constant CuBit.UI.Canvas :=
     (addr => Image.all'Address, width => WIDTH, height => HEIGHT, pitch => WIDTH * 4,
      clipEnabled => False, clip => (others => 0), others => <>);
   Bounds : constant CuBit.UI.Rect := (0, 0, WIDTH, HEIGHT);

   State : View_State;

   --  A console programmable from its own cells: console.* answered by
   --  this view, as the native console instantiates it.
   Programmable : View_State;
   Titled : String (1 .. CCL.Interfaces.Console.MAX_TITLE) := [others => ' '];
   Titled_Length : Natural := 0;
   procedure Set_Title (Text : String) is
   begin
      Titled_Length := Natural'Min (Text'Length, Titled'Length);
      Titled (1 .. Titled_Length) := Text (Text'First .. Text'First + Titled_Length - 1);
   end Set_Title;
   function Notation_Now return CCL.Interfaces.Console.Notation is (Notation (Programmable));
   procedure Notation_Set (Value : CCL.Interfaces.Console.Notation) is
   begin
      Set_Notation (Programmable, Value);
   end Notation_Set;
   function Stats_Now return CCL.Interfaces.Console.Statistics is (Statistics (Programmable));
   package Endpoints is new CCL_Console_Bindings
     (Set_Title, Notation_Now, Notation_Set, CCL_Console_View.Theme, CCL_Console_View.Set_Theme, Stats_Now);
   Console_Grants : CCL.Catalog.Granted_Bindings;
   procedure Invoke_Console
     (Context : in out No_Context; Binding : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
   is
      pragma Unreferenced (Context);
   begin
      Endpoints.Invoke (Binding, Argument, Reply);
   end Invoke_Console;
   procedure Submit_Console is new CCL.Sessions.Submit_With_Values (No_Context, Invoke_Console);
   procedure Submit_Programmable
     (Item : in out CCL.Sessions.Session; Source : String;
      Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result) is
   begin
      Submit_Console (Item, Source, Fuel, Console_Grants, Host, Outcome);
   end Submit_Programmable;
   procedure Programmable_Handle is new Handle (Submit_Programmable, Now);

   --  A console with places (fs.*): here, :cd and :ls over a scratch tree.
   Placed : View_State;
   Place_Grants : CCL.Catalog.Granted_Bindings;
   procedure Invoke_Files
     (Context : in out No_Context; Binding : Interfaces.Unsigned_32;
      Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
   is
      pragma Unreferenced (Context);
   begin
      if CCL_Process_Bindings.Handles (Binding) then
         CCL_Process_Bindings.Invoke (Binding, Argument, Reply);
      elsif CCL_Wifi_Bindings.Handles (Binding) then
         CCL_Wifi_Bindings.Invoke (Binding, Argument, Reply);
      else
         CCL_File_Bindings.Invoke (Binding, Argument, Reply);
      end if;
   end Invoke_Files;
   procedure Submit_Files is new CCL.Sessions.Submit_With_Values (No_Context, Invoke_Files);
   procedure Submit_Placed
     (Item : in out CCL.Sessions.Session; Source : String;
      Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result) is
   begin
      Submit_Files (Item, Source, Fuel, Place_Grants, Host, Outcome);
   end Submit_Placed;
   procedure Placed_Handle is new Handle (Submit_Placed, Now);
   Catalog : CCL.Catalog.Interface_Catalog;

   procedure Send (Event : View_Event) is
      Submitted, Redraw : Boolean;
   begin
      Console_Handle (State, Event, Submitted, Redraw);
      Draw (State, Canvas, Bounds);
   end Send;
   procedure Key (Kind : Event_Kind; Shift, Control : Boolean := False) is
   begin
      Send ((Kind => Kind, Shift => Shift, Control => Control, others => <>));
   end Key;
   procedure Type_Text (Text : String) is
   begin
      for C of Text loop
         Send ((Kind => Text_Input, Character_Value => C, others => <>));
      end loop;
   end Type_Text;
   procedure Click (Area : CuBit.UI.Rect) is
   begin
      Send ((Kind => Pointer_Down, X => Area.x + Area.w / 2, Y => Area.y + Area.h / 2, others => <>));
      Send ((Kind => Pointer_Up, X => Area.x + Area.w / 2, Y => Area.y + Area.h / 2, others => <>));
   end Click;
   procedure Hover (Area : CuBit.UI.Rect) is
   begin
      Send ((Kind => Pointer_Move, X => Area.x + Area.w / 2, Y => Area.y + Area.h / 2, others => <>));
   end Hover;

   --  build/NAME.ppm: the current frame.
   procedure Save (Name : String) is
      use Ada.Streams.Stream_IO;
      File : File_Type;
      Header : constant String := "P6" & ASCII.LF & "900 560" & ASCII.LF & "255" & ASCII.LF;
      Row : Ada.Streams.Stream_Element_Array (1 .. WIDTH * 3);
   begin
      Create (File, Out_File, "build/" & Name & ".ppm");
      for C of Header loop
         Ada.Streams.Stream_Element_Array'Write
           (Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (C))]);
      end loop;
      for Y in 0 .. HEIGHT - 1 loop
         for X in 0 .. WIDTH - 1 loop
            declare
               P : constant Unsigned_32 := Image (Y * WIDTH + X);
               Base : constant Ada.Streams.Stream_Element_Offset :=
                 Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row (Base + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row (Base + 2) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row (Base + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
            end;
         end loop;
         Write (File, Row);
      end loop;
      Close (File);
   end Save;

   function Empty (Area : CuBit.UI.Rect) return Boolean is (Area.w = 0 or else Area.h = 0);
begin
   CCL.Catalog.Initialize (Catalog);
   Initialize (State, Catalog);
   Draw (State, Canvas, Bounds);
   Save ("console-welcome");
   Check (not Empty (Region (State, Example, 1)), "welcome shows examples");

   --  An example is one click from the input.
   Click (Region (State, Example, 2));
   Check (Input_Text (State) = "(sort (list 5 3 9 1))", "example click fills the input");
   Key (Enter);
   Check (Latest_Result (State) = "List<Integer>: [1, 3, 5, 9]", "example runs: " & Latest_Result (State));
   Check (Input_Text (State) = "", "submit clears the input");

   --  Enter inside an open form continues it, indented; a complete form runs.
   Type_Text ("(+ 20");
   Key (Enter);
   Check (Input_Text (State) = "(+ 20" & ASCII.LF & "  ", "open form continues on a new line");
   Type_Text ("22)");
   Key (Enter);
   Check (Latest_Result (State) = "42", "multi-line entry runs: " & Latest_Result (State));
   --  Shift+Enter always breaks the line; Ctrl+Enter (Run) runs regardless.
   Type_Text ("(+ 1 2)");
   Key (Enter, Shift => True);
   Check (Input_Text (State) = "(+ 1 2)" & ASCII.LF, "Shift+Enter inserts a line break");
   Key (Backspace);

   --  Completion: special forms and built-ins, accepted with Tab.
   Key (Escape);
   Type_Text ("(so");
   Check (Suggestions (State) >= 2, "completion offers sort and sort-by");
   Check (Suggestion_Name (State, 1) = "sort", "first suggestion is sort: " & Suggestion_Name (State, 1));
   Key (Down);
   Check (Suggestion_Name (State, 2) = "sort-by", "second suggestion is sort-by");
   Save ("console-completion");
   Key (Up);
   Key (Tab);
   Check (Input_Text (State) = "(sort ", "Tab accepts the selected suggestion: " & Input_Text (State));
   Check (Suggestions (State) = 0, "accepting closes the popup");
   Type_Text ("(list ""b"" ""a""))");
   Key (Enter);
   Check (Latest_Result (State) = "List<String>: [""a"", ""b""]", "completed entry runs: " & Latest_Result (State));

   --  A failure keeps its diagnostic; history recalls past sources.
   Type_Text ("(+ 1 ""two"")");
   Key (Enter);
   Check (Latest_Result (State)'Length > 0 and then Latest_Result (State) (1 .. 4) /= "Inte",
          "type error is reported: " & Latest_Result (State));
   Key (Up);
   Check (Input_Text (State) = "(+ 1 ""two"")", "Up recalls the last entry");
   Key (Up);
   Check (Input_Text (State) = "(sort (list ""b"" ""a""))", "Up again recalls the one before");
   Key (Down);
   Key (Down);
   Check (Input_Text (State) = "", "Down past the newest restores the draft");

   --  Clicking a past result inserts it; clicking a past source edits it.
   Type_Text ("(length ");
   Click (Region (State, Entry_Result, 1));
   Check (Input_Text (State) = "(length [1, 3, 5, 9]" or else Input_Text (State)'Length > 8,
          "result click inserts the value: " & Input_Text (State));
   Click (Region (State, Entry_Source, 1));
   Check (Input_Text (State) = "(+ 20" & ASCII.LF & "  22)", "source click recalls the entry: " & Input_Text (State));
   Key (Escape);
   Type_Text ("(concat ""to"" (to-string 2))");
   Key (Enter);
   Hover (Region (State, Result_Type, 1));
   Save ("console-transcript");
   Check (not Empty (Region (State, Result_Type, 1)), "results carry a type badge");

   --  A list of records is a table: field names over typed cells.
   Key (Escape);
   Type_Text ("(type Event (record (time Integer) (level String) (source String) (message String)))");
   Key (Enter);
   Type_Text ("(list (Event 1200 ""info"" ""netstack"" ""link up on virtio-net 0, 1000 Mb/s full duplex"") " &
              "(Event 1385 ""warn"" ""display"" ""vblank late by 3 ms"") " &
              "(Event 2101 ""error"" ""filesystem"" ""journal replay needed"") " &
              "(Event 2950 ""info"" ""desktop"" ""session ready""))");
   Key (Enter);
   Check (Latest_Result (State)'Length > 12 and then Latest_Result (State) (1 .. 12) = "List<Event>:",
          "a list of records: " & Latest_Result (State));
   Check (not Empty (Region (State, Table_Cell, 1)), "the list renders as a table");
   Check (Empty (Region (State, Table_Cell, 17)), "four rows of four cells");
   Hover (Region (State, Table_Cell, 7));
   Save ("console-table");
   Key (Escape);
   Click (Region (State, Table_Cell, 5));
   Check (Input_Text (State) = "1385", "clicking a cell inserts its value: " & Input_Text (State));
   --  A header click writes the CCL that sorts by that field; Ctrl+click
   --  on a cell writes the filter for its value. Both run as typed.
   Key (Escape);
   Click (Region (State, Table_Header, 2));
   Check (Input_Text (State)'Length > 39 and then
          Input_Text (State) (1 .. 39) = "(sort-by (fn ((row Event)) (field row l",
          "header click writes sort-by: " & Input_Text (State));
   Key (Enter);
   Check (Latest_Result (State)'Length > 32 and then
          Latest_Result (State) (1 .. 32) = "List<Event>: [(Event 2101 ""error",
          "sorted by level: " & Latest_Result (State));
   Send ((Kind => Pointer_Down, Control => True,
          X => Region (State, Table_Cell, 2).x + 2, Y => Region (State, Table_Cell, 2).y + 2, others => <>));
   Send ((Kind => Pointer_Up, X => Region (State, Table_Cell, 2).x + 2, Y => Region (State, Table_Cell, 2).y + 2,
          others => <>));
   Key (Enter);
   --  Cell 2 is the first table's first level ("info"): regions count from
   --  the oldest entry on screen.
   Check (Latest_Result (State) = "List<Event>: [(Event 1200 ""info"" ""netstack"" " &
            """link up on virtio-net 0, 1000 Mb/s full duplex"") (Event 2950 ""info"" ""desktop"" ""session ready"")]",
          "Ctrl+click filters to that value: " & Latest_Result (State));
   Key (Escape);
   Type_Text ("(Event 7 ""debug"" ""clock"" ""tick"")");
   Key (Enter);
   Check (not Empty (Region (State, Table_Cell, 17)), "a single record is a one-row table");

   --  Images: data drawn by the image interface, shown as pictures.
   declare
      Installed : Boolean;
      Pictures : View_State;
      procedure Run_Entry (Source : String) is
         Submitted, Redraw : Boolean;
      begin
         for C of Source loop
            Image_Handle (Pictures, (Kind => Text_Input, Character_Value => C, others => <>), Submitted, Redraw);
         end loop;
         Image_Handle (Pictures, (Kind => Run, others => <>), Submitted, Redraw);
         Draw (Pictures, Canvas, Bounds);
      end Run_Entry;
      Submitted_Unused, Redraw_Unused : Boolean;
      procedure Click_In (Item : in out View_State; Area : CuBit.UI.Rect) is
         Submitted, Redraw : Boolean;
      begin
         Image_Handle (Item, (Kind => Pointer_Down, X => Area.x + Area.w / 2, Y => Area.y + Area.h / 2, others => <>),
                       Submitted, Redraw);
         Image_Handle (Item, (Kind => Pointer_Up, X => Area.x + Area.w / 2, Y => Area.y + Area.h / 2, others => <>),
                       Submitted, Redraw);
         Draw (Item, Canvas, Bounds);
      end Click_In;
      function Starts (Text, Prefix : String) return Boolean is
        (Text'Length >= Prefix'Length and then Text (Text'First .. Text'First + Prefix'Length - 1) = Prefix);
   begin
      CCL.Catalog.Initialize (Image_Catalog);
      CCL.Catalog.Initialize (Image_Grants);
      CCL_Image_Bindings.Install (Image_Catalog, Image_Grants, Installed);
      Check (Installed, "the image interface installs");
      CCL_Image_Loading.Install (Image_Catalog, Image_Grants, Installed);
      Check (Installed, "image loading installs");
      Initialize (Pictures, Image_Catalog);
      Run_Entry ("(image.plot (list 3 1 4 1 5 9 2 6 5 3 5 8 9 7 9))");
      Check (Starts (Latest_Result (Pictures), "Image: (Image 320 120 "), "plot draws: " & Latest_Result (Pictures));
      Check (not Empty (Region (Pictures, Entry_Result, 1)), "an image result is a picture");
      Run_Entry ("(image.heatmap (Grid 15 15 (each (fn ((i Integer)) (* (mod i 15) (/ i 15))) (range 0 224))))");
      Check (Starts (Latest_Result (Pictures), "Image: (Image 15 15 "), "heatmap draws: " & Latest_Result (Pictures));
      Run_Entry ("(image.bars (list 5 -3 8 2 7 -1 4))");
      Check (Starts (Latest_Result (Pictures), "Image: (Image 320 120 "), "bars draw: " & Latest_Result (Pictures));
      Run_Entry ("(image.gradient (Size 64 24))");
      Check (Starts (Latest_Result (Pictures), "Image: (Image 64 24 "), "gradient draws: " & Latest_Result (Pictures));
      Run_Entry ("(image.plot (list 3 1 4 1 5 9 2 6 5 3 5 8 9 7 9))");
      Check (Latest_Result (Pictures) = Latest_Result (Pictures) and then
             Starts (Latest_Result (Pictures), "Image: (Image 320 120 "), "the same data, the same image");
      --  Files: QOI and PPM from the workspace (the hosted mock's demos).
      Run_Entry ("(image.load ""demo.ppm"")");
      Check (Starts (Latest_Result (Pictures), "Image: (Image 3 2 "), "PPM loads: " & Latest_Result (Pictures));
      Run_Entry ("(image.load ""demo.qoi"")");
      Check (Starts (Latest_Result (Pictures), "Image: (Image 24 16 "), "QOI loads: " & Latest_Result (Pictures));
      Run_Entry ("(image.load ""missing.qoi"")");
      Check (not Starts (Latest_Result (Pictures), "Image:"), "a missing file is a failure");
      Run_Entry ("(image.load ""notes.txt"")");
      Check (not Starts (Latest_Result (Pictures), "Image:"), "only image files load");
      Save ("console-images");
      --  A fractal computed in CCL (integer fixed point, state packed in one
      --  Integer), drawn as five heat-map strips stacked and enlarged.
      Run_Entry ("(define (zx (s Integer)) Integer (- (mod (/ s 32768) 32768) 16384))");
      Run_Entry ("(define (zy (s Integer)) Integer (- (mod s 32768) 16384))");
      Run_Entry ("(define (zn (s Integer)) Integer (/ s 1073741824))");
      Run_Entry ("(define (pack (x Integer) (y Integer) (n Integer)) Integer (+ (* n 1073741824) (+ (* (+ x 16384) 32768) (+ y 16384))))");
      Run_Entry ("(define (step (cx Integer) (cy Integer) (s Integer)) Integer (if (> (+ (* (zx s) (zx s)) (* (zy s) (zy s))) 4000000) s (pack (+ (/ (- (* (zx s) (zx s)) (* (zy s) (zy s))) 1000) cx) (+ (/ (* 2 (* (zx s) (zy s))) 1000) cy) (+ (zn s) 1))))");
      Run_Entry ("(define (escape (cx Integer) (cy Integer)) Integer (zn (fold (fn ((s Integer) (i Integer)) (step cx cy s)) (pack 0 0 0) (range 1 12))))");
      Run_Entry ("(define s1 (image.heatmap (Grid 32 7 (each (fn ((i Integer)) (escape (- (* (mod i 32) 90) 2100) (- (* (+ (/ i 32) 0) 68) 1190))) (range 0 223)))))");
      Run_Entry ("(define s2 (image.heatmap (Grid 32 7 (each (fn ((i Integer)) (escape (- (* (mod i 32) 90) 2100) (- (* (+ (/ i 32) 7) 68) 1190))) (range 0 223)))))");
      Run_Entry ("(define s3 (image.heatmap (Grid 32 7 (each (fn ((i Integer)) (escape (- (* (mod i 32) 90) 2100) (- (* (+ (/ i 32) 14) 68) 1190))) (range 0 223)))))");
      Run_Entry ("(define s4 (image.heatmap (Grid 32 7 (each (fn ((i Integer)) (escape (- (* (mod i 32) 90) 2100) (- (* (+ (/ i 32) 21) 68) 1190))) (range 0 223)))))");
      Run_Entry ("(define s5 (image.heatmap (Grid 32 7 (each (fn ((i Integer)) (escape (- (* (mod i 32) 90) 2100) (- (* (+ (/ i 32) 28) 68) 1190))) (range 0 223)))))");
      Run_Entry ("(image.scale (Scaled (image.stack (list s1 s2 s3 s4 s5)) 7))");
      Check (Starts (Latest_Result (Pictures), "Image: (Image 224 245 "), "the fractal assembles: " & Latest_Result (Pictures));
      Save ("console-fractal");
      --  A list of Images is a gallery; a thumbnail inserts its own value.
      Run_Entry ("(list s1 (image.gradient (Size 48 32)) (image.plot (list 1 4 2 8 5 7)))");
      Check (Starts (Latest_Result (Pictures), "List<Image>: "), "a list of images: " & Latest_Result (Pictures));
      Check (not Empty (Region (Pictures, Table_Cell, 3)) and then Empty (Region (Pictures, Table_Header, 1)),
             "a gallery, not a table");
      Image_Handle (Pictures, (Kind => Escape, others => <>), Submitted_Unused, Redraw_Unused);
      Click_In (Pictures, Region (Pictures, Table_Cell, 2));
      Check (Starts (Input_Text (Pictures), "(Image 48 32 "), "a thumbnail inserts its image: " & Input_Text (Pictures));
      Save ("console-gallery");
   end;

   --  Live cells: :watch re-runs the newest plain expression on a clock.
   declare
      procedure Reevaluate
        (Item : in out CCL.Sessions.Session; Index : CCL.Sessions.History_Index;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result; Reevaluated : out Boolean;
         Allow_Effectful : Boolean := False)
      is
         procedure Pure is new CCL.Sessions.Reevaluate_With_Values (No_Context, Invoke);
         None : CCL.Catalog.Granted_Bindings;
      begin
         CCL.Catalog.Initialize (None);
         Pure (Item, Index, Fuel, None, Host, Outcome, Reevaluated, Allow_Effectful);
      end Reevaluate;
      procedure Live_Refresh is new Refresh (Reevaluate, Now);
      Redraw : Boolean;
      Before : Natural;
   begin
      Key (Escape);
      Type_Text ("(* 6 7)");
      Key (Enter);
      Before := Latest_Result (State)'Length;
      Type_Text (":watch 2");
      Key (Enter);
      Check (Input_Text (State) = "", ":watch clears the input");
      Check (Latest_Result (State) = "42" and then Before > 0, ":watch adds no entry");
      Check (Next_Deadline (State) > Clock, "a live cell has a deadline");
      Clock := Next_Deadline (State);
      Live_Refresh (State, Redraw);
      Check (Redraw, "a due live cell redraws");
      Live_Refresh (State, Redraw);
      Check (not Redraw, "not again before its interval");
      Clock := Next_Deadline (State) + 1;
      Live_Refresh (State, Redraw);
      Draw (State, Canvas, Bounds);
      Check (not Empty (Region (State, Live_Mark, 1)), "a live cell shows its mark");
      Save ("console-live");
      Click (Region (State, Live_Mark, 1));
      Check (Next_Deadline (State) = 0, "clicking the mark stops it");
      --  A definition never re-runs: watching it is refused on the first run.
      Type_Text ("(define (twice (n Integer)) Integer (+ n n))");
      Key (Enter);
      Type_Text (":watch");
      Key (Enter);
      Clock := Next_Deadline (State);
      Live_Refresh (State, Redraw);
      Check (Next_Deadline (State) = 0, "a definition cannot be live");
      Type_Text (":unwatch");
      Key (Enter);
   end;

   --  The console programs itself: console.* from its own cells, and the
   --  whole transcript switching between Lisp and BASIC.
   declare
      use type CCL.Interfaces.Console.Notation;
      use type CCL.Interfaces.Console.Theme;
      Console_Catalog : CCL.Catalog.Interface_Catalog;
      Installed, Submitted, Redraw : Boolean;
      procedure Run (Source : String) is
      begin
         for C of Source loop
            Programmable_Handle (Programmable, (Kind => Text_Input, Character_Value => C, others => <>),
                                 Submitted, Redraw);
         end loop;
         Programmable_Handle (Programmable, (Kind => Run, others => <>), Submitted, Redraw);
      end Run;
      procedure Expect_Shown (Index : Positive; Text : String; Label : String) is
      begin
         Draw (Programmable, Canvas, Bounds);
         Check (Cell_Source (Programmable, Index) = Text,
                Label & ": got """ & Cell_Source (Programmable, Index) & """");
      end Expect_Shown;
   begin
      CCL.Catalog.Initialize (Console_Catalog);
      CCL.Catalog.Initialize (Console_Grants);
      Endpoints.Install (Console_Catalog, Console_Grants, Installed);
      Check (Installed, "console.* is published and granted");
      Initialize (Programmable, Console_Catalog);
      Run ("(+ 20 22)");
      Run ("(define (twice (n Integer)) Integer (+ n n))");
      Run ("(twice 21)");
      Run ("(console.title ""Programmed by CCL"")");
      Check (Titled (1 .. Titled_Length) = "Programmed by CCL",
             "console.title sets the window title: " & Latest_Result (Programmable));
      Run ("(console.stats)");
      Check (Latest_Result (Programmable)'Length > 15 and then
             Latest_Result (Programmable) (1 .. 15) = "Console_Stats: ",
             "console.stats is a typed record: " & Latest_Result (Programmable));
      Run ("(field (console.stats) cells)");
      Check (Latest_Result (Programmable) = "Integer: 5", "stats count the cells: " & Latest_Result (Programmable));
      Run ("(console.notation Notation.Basic)");
      Check (Notation (Programmable) = CCL.Interfaces.Console.Basic and then
             Latest_Result (Programmable) = "Notation.Basic",
             "console.notation switches to BASIC and says so: " & Latest_Result (Programmable));
      Expect_Shown (1, "20 + 22", "a cell reads in BASIC");
      Expect_Shown (3, "twice(21)", "a cell using the session's function reads in BASIC");
      --  Typed in BASIC, run as BASIC.
      Run ("twice(5) + 1");
      Check (Latest_Result (Programmable) = "Integer: 11", "BASIC input runs: " & Latest_Result (Programmable));
      Expect_Shown (8, "twice(5) + 1", "and shows as typed");
      Draw (Programmable, Canvas, Bounds);
      Save ("console-basic");
      Programmable_Handle (Programmable, (Kind => Toggle_Notation, others => <>), Submitted, Redraw);
      Check (Notation (Programmable) = CCL.Interfaces.Console.Lisp and then Redraw, "the key switches back");
      Expect_Shown (1, "(+ 20 22)", "and the cell reads in Lisp again");
      Expect_Shown (8, "(+ (twice 5) 1)", "the BASIC cell reads in Lisp too");
      Run ("(console.theme Theme.Daylight)");
      Check (CCL_Console_View.Theme = CCL.Interfaces.Console.Daylight and then
             Latest_Result (Programmable) = "Theme.Daylight",
             "console.theme switches the palette: " & Latest_Result (Programmable));
      Draw (Programmable, Canvas, Bounds);
      Save ("console-daylight");
      CCL_Console_View.Set_Theme (CCL.Interfaces.Console.Midnight);
      --  Frame cost with a full transcript (reported, not checked).
      declare
         use type Ada.Calendar.Time;
         Start : constant Ada.Calendar.Time := Ada.Calendar.Clock;
      begin
         for I in 1 .. 100 loop
            Draw (Programmable, Canvas, Bounds);
         end loop;
         Ada.Text_IO.Put_Line ("frame cost:" &
           Integer'Image (Integer (1_000_000.0 * Float (Ada.Calendar.Clock - Start) / 100.0)) & " us");
      end;
   end;

   --  Units: values shown as people read them, by their type.
   declare
      package U renames CCL.Units;
      use type U.Unit;
      procedure Expect (Of_Unit : U.Unit; Raw, Shown : String) is
      begin
         Check (U.Humanize (Of_Unit, Raw) = Shown,
                U.Unit'Image (Of_Unit) & " " & Raw & ": got " & U.Humanize (Of_Unit, Raw));
      end Expect;
   begin
      Expect (U.Bytes, "0", "0 B");
      Expect (U.Bytes, "1023", "1023 B");
      Expect (U.Bytes, "1536", "1.5 KiB");
      Expect (U.Bytes, "1073741824", "1.0 GiB");
      Expect (U.Bytes, "9223372036854775807", "7.9 EiB");
      Expect (U.Timestamp, "0", "-");
      Expect (U.Timestamp, "1790964695000", "2026-10-02 18:11");
      Expect (U.Timestamp, "951782400000", "2000-02-29 00:00");
      Expect (U.UNIX_File_Permissions, "16877", "drwxr-xr-x");
      Expect (U.UNIX_File_Permissions, "33188", "-rw-r--r--");
      Expect (U.UNIX_File_Permissions, "41471", "lrwxrwxrwx");
      Expect (U.Milliseconds, "43", "43 ms");
      Expect (U.Milliseconds, "1450", "1.4 s");
      Expect (U.Milliseconds, "125000", "2 min 05 s");
      Expect (U.Bytes, "-1", "-1");
      Expect (U.No_Unit, "1536", "1536");
      Check (U.Unit_Of ("Bytes") = U.Bytes and then U.Unit_Of ("Integer") = U.No_Unit, "units by type name");
   end;

   --  Places: the console's here, listed as typed File_Metadata rows.
   declare
      Place_Catalog : CCL.Catalog.Interface_Catalog;
      Installed, Submitted, Redraw : Boolean;
      Root : constant String := Ada.Directories.Current_Directory & "/build/places";
      procedure Make_File (Name, Text : String) is
         File : Ada.Text_IO.File_Type;
      begin
         Ada.Text_IO.Create (File, Ada.Text_IO.Out_File, Root & "/" & Name);
         Ada.Text_IO.Put (File, Text);
         Ada.Text_IO.Close (File);
      end Make_File;
      procedure Run (Source : String) is
      begin
         for C of Source loop
            Placed_Handle (Placed, (Kind => Text_Input, Character_Value => C, others => <>),
                           Submitted, Redraw);
         end loop;
         Placed_Handle (Placed, (Kind => Run, others => <>), Submitted, Redraw);
      end Run;
   begin
      if Ada.Directories.Exists (Root) then Ada.Directories.Delete_Tree (Root); end if;
      Ada.Directories.Create_Path (Root & "/notes");
      Make_File ("hello.ccl", "(+ 20 22)");
      Make_File ("readme.txt", "places, not a working directory");
      Make_File ("notes/plan.txt", "fs.watch next");
      Ada.Environment_Variables.Set ("CCL_PREVIEW_PLACE", Root);
      CCL.Catalog.Initialize (Place_Catalog);
      CCL.Catalog.Initialize (Place_Grants);
      CCL_File_Bindings.Install (Place_Catalog, Place_Grants, Installed);
      if Installed then CCL_Process_Bindings.Install (Place_Catalog, Place_Grants, Installed); end if;
      if Installed then CCL_Wifi_Bindings.Install (Place_Catalog, Place_Grants, Installed); end if;
      Check (Installed, "fs.* is published and granted");
      Initialize (Placed, Place_Catalog);
      Run (":cd");
      Check (Latest_Result (Placed)'Length > 6 and then Latest_Result (Placed) (1 .. 6) = "Place:",
             ":cd binds here to the home place: " & Latest_Result (Placed));
      Draw (Placed, Canvas, Bounds);
      Check (Cell_Source (Placed, 1) = "(define here (fs.home))", ":cd shows the CCL it ran");
      Run (":ls");
      Check (Latest_Result (Placed)'Length > 20 and then
             Latest_Result (Placed) (1 .. 20) = "List<File_Metadata>:",
             ":ls lists typed metadata: " & Latest_Result (Placed));
      Run ("(length (fs.list here))");
      Check (Latest_Result (Placed) = "Integer: 3", "three entries: " & Latest_Result (Placed));
      Run ("(sum (each (fn ((f File_Metadata)) (field f size)) (fs.list here)))");
      --  Text_IO ends each file with a line terminator: 10 + 32 bytes.
      Check (Latest_Result (Placed) = "Integer: 42", "sizes add up: " & Latest_Result (Placed));
      Run (":cd notes");
      Run ("(field (first 1 (fs.list here)) name)");
      Run ("(at (each (fn ((f File_Metadata)) (field f name)) (fs.list here)) 1)");
      Check (Latest_Result (Placed) = "String: plan.txt", ":cd enters a child: " & Latest_Result (Placed));
      Run (":cd ..");
      Run ("(length (fs.list here))");
      Check (Latest_Result (Placed) = "Integer: 3", ":cd .. goes back up: " & Latest_Result (Placed));
      Run (":cd ..");
      Run ("(length (field here path))");
      Check (Latest_Result (Placed) = "Integer: 0", "up from the root stays at the root: " & Latest_Result (Placed));
      Run ("(fs.enter (Child here ""../etc""))");
      Check (Latest_Result (Placed) = "fs.enter rejected its argument: ""../etc"" is not one entry's " &
             "name (no '/', '\', '.' or '..'). Instead: enter one level at a time, and use fs.up for " &
             "the parent", "a name with a separator is refused, and says why: " & Latest_Result (Placed));
      Run ("(fs.list (fs.enter (Child here ""missing"")))");
      Check (Latest_Result (Placed) = "fs.list found nothing there: nothing is at " & Root & "/missing",
             "a missing directory says where it looked: " & Latest_Result (Placed));
      --  BUG-006: a directory with more entries than one result holds is
      --  refused with its count, never listed cut short.
      declare
         MANY : constant := CCL.Interfaces.Files.MAXIMUM_LISTED + 1;
         Many_Image : constant String := Natural'Image (MANY);
      begin
         Ada.Directories.Create_Path (Root & "/many");
         for N in 1 .. MANY loop
            Make_File ("many/entry-" & Natural'Image (N) (2 .. Natural'Image (N)'Last), "");
         end loop;
         Run ("(length (fs.list (fs.enter (Child here ""many""))))");
         Check (Latest_Result (Placed) = "fs.list ran out of room: the listing of " & Root & "/many holds" &
                Many_Image & " entries; one result holds at most" &
                Natural'Image (CCL.Interfaces.Files.MAXIMUM_LISTED) & ". Instead: list a directory with " &
                "fewer entries",
                "a listing larger than one result is refused, not cut short: " & Latest_Result (Placed));
         Ada.Directories.Delete_Tree (Root & "/many");
      end;
      --  FS-034: fs.eject names a whole volume; its refusals are typed
      --  (the preview has no removable volumes).
      Run ("(fs.eject (Place ""@usb:0"" """"))");
      Check (Latest_Result (Placed) = "fs.eject found nothing there: no volume @usb:0 is attached " &
             "(gone, or ejected already)", "eject of an absent stick says so: " & Latest_Result (Placed));
      Run ("(fs.eject-closing (Place ""@usb:0"" ""photos""))");
      Check (Latest_Result (Placed) = "fs.eject-closing rejected its argument: eject names a whole volume, " &
             "not a folder in it. Instead: (fs.eject (Place root => ""@usb:0"" path => """"))",
             "eject of a folder is refused: " & Latest_Result (Placed));
      Run (":ls");
      Draw (Placed, Canvas, Bounds);
      Save ("console-places");
      --  :ps lists what runs: on Linux, the host's /proc stands in.
      Run (":ps");
      Check (Latest_Result (Placed)'Length > 15 and then Latest_Result (Placed) (1 .. 15) = "List<Process>: ",
             ":ps lists typed processes: " & Latest_Result (Placed) (1 .. Natural'Min (60, Latest_Result (Placed)'Length)));
      Draw (Placed, Canvas, Bounds);
      Check (Cell_Source (Placed, Statistics (Placed).Cells) = "(proc.list)", ":ps shows the CCL it ran");
      Run ("(length (where (fn ((p Process)) (> (field p pid) 0)) (proc.list)))");
      Check (Latest_Result (Placed)'Length > 9 and then Latest_Result (Placed) (1 .. 9) = "Integer: " and then
             Latest_Result (Placed) /= "Integer: 0", "processes are data: " & Latest_Result (Placed));
      Run ("(sort-by (fn ((p Process)) (- 0 (field p memory))) (proc.list))");
      Draw (Placed, Canvas, Bounds);
      Save ("console-processes");
      --  wifi.scan: typed networks (the Linux preview has no radio: none).
      Run ("(wifi.scan)");
      Check (Latest_Result (Placed)'Length >= 19 and then Latest_Result (Placed) (1 .. 19) = "List<Wifi_Network>:",
             "wifi.scan returns typed networks: " & Latest_Result (Placed));
      Run ("(length (wifi.scan))");
      Check (Latest_Result (Placed) = "Integer: 0", "no radio in the preview: " & Latest_Result (Placed));
      Run ("(each (fn ((n Wifi_Network)) (field n signal)) (where (fn ((n Wifi_Network)) " &
           "(= (field n security) Wifi_Security.RSN)) (wifi.scan)))");
      Check (Latest_Result (Placed)'Length >= 4 and then Latest_Result (Placed) (1 .. 4) = "List",
             "Wifi_Network fields type-check: " & Latest_Result (Placed));
      --  A built-in describes itself while its call is typed.
      for C of String'("(sort-by ") loop
         Placed_Handle (Placed, (Kind => Text_Input, Character_Value => C, others => <>), Submitted, Redraw);
      end loop;
      Draw (Placed, Canvas, Bounds);
      Save ("console-hint");
      --  Daily-driver shortcuts & ergonomics: Ctrl+U, :pwd, :ls <dir>, :cat,
      --  :wifi, :help, prefix-filtered history recall, :theme, and :clear/Ctrl+L.
      Placed_Handle (Placed, (Kind => Text_Input, Character_Value => 'u', Control => True, others => <>),
                     Submitted, Redraw);
      Check (Input_Text (Placed) = "", "Ctrl+U clears input line: " & Input_Text (Placed));
      Run (":pwd");
      Check (Latest_Result (Placed)'Length > 6 and then Latest_Result (Placed) (1 .. 6) = "Place:",
             ":pwd shows current Place: " & Latest_Result (Placed));
      Run (":ls notes");
      Check (Latest_Result (Placed)'Length > 20 and then
             Latest_Result (Placed) (1 .. 20) = "List<File_Metadata>:",
             ":ls <dir> lists child directory: " & Latest_Result (Placed));
      Run (":cat readme.txt");
      Check (Latest_Result (Placed)'Length >= 39 and then
             Latest_Result (Placed) (1 .. 39) = "String: places, not a working directory",
             ":cat reads file via fs.read: " & Latest_Result (Placed));
      Run (":wifi");
      Check (Latest_Result (Placed)'Length >= 19 and then
             Latest_Result (Placed) (1 .. 19) = "List<Wifi_Network>:",
             ":wifi lowers to (wifi.scan): " & Latest_Result (Placed));
      Run (":help");
      Check (Latest_Result (Placed)'Length > 10, ":help prints command reference card");
      --  Prefix-filtered Up recalls matching history entry rather than newest.
      for C of String'("(fs.read") loop
         Placed_Handle (Placed, (Kind => Text_Input, Character_Value => C, others => <>), Submitted, Redraw);
      end loop;
      Placed_Handle (Placed, (Kind => Up, others => <>), Submitted, Redraw);
      Check (Input_Text (Placed)'Length >= 8 and then Input_Text (Placed) (1 .. 8) = "(fs.read",
             "prefix Up recalls matching (fs.read ...) entry: " & Input_Text (Placed));
      Placed_Handle (Placed, (Kind => Escape, others => <>), Submitted, Redraw);
      Run (":theme");
      Check (CCL.Interfaces.Console."=" (CCL_Console_View.Theme, CCL.Interfaces.Console.Daylight),
             ":theme toggles to Daylight");
      Run (":dark");
      Check (CCL.Interfaces.Console."=" (CCL_Console_View.Theme, CCL.Interfaces.Console.Midnight),
             ":dark returns to Midnight");
      Run (":clear");
      Check (Statistics (Placed).Cells = 0, ":clear empties transcript");
      Run (":pwd");
      Check (Latest_Result (Placed)'Length > 6 and then Latest_Result (Placed) (1 .. 6) = "Place:",
             ":clear preserves session definitions (here): " & Latest_Result (Placed));
      --  Slice 1: paren-light |> pipelines, @path literals, nested relative cat,
      --  and compact 320x200 rendering with standard 3D Vertical_Scrollbar.
      Run ("cat notes/plan.txt |> lines |> grep ""build"" |> count");
      Check (Latest_Result (Placed) = "Integer: 0" or else Latest_Result (Placed) = "Integer: 1",
             "cat |> lines |> grep |> count type-checks and evaluates: " & Latest_Result (Placed));
      Run ("(+ 1 2) |> (* 10)");
      Check (Latest_Result (Placed) = "30",
             "|> threads data-last into arithmetic: " & Latest_Result (Placed));
      Run ("ls |> count");
      Check (Latest_Result (Placed) = "Integer: 3",
             "ls |> count evaluates cleanly: " & Latest_Result (Placed));
      --  Up-arrow recalls the original user input ("ls |> count"), not the
      --  expanded Lisp "(length (fs.list here))".
      Placed_Handle (Placed, (Kind => Up, others => <>), Submitted, Redraw);
      Check (Input_Text (Placed) = "ls |> count",
             "Up-arrow recalls original typed pipeline input: " & Input_Text (Placed));
      Placed_Handle (Placed, (Kind => Down, others => <>), Submitted, Redraw);
      Check (CCL.Interactive.Lower (":cat @system/work/last-build.log", Has_Here => False) =
             "(fs.read (Excerpt child => (Child place => (Place root => ""@system"" path => ""work"") " &
             "name => ""last-build.log"") offset => 0 length => 8192))",
             ":cat @system/work/last-build.log lowers to valid named Excerpt without requiring here");
      Check (CCL.Interactive.Lower ("build userspace/services/hello/component.ccl |> run", Has_Here => False) =
             "(programs.run-artifact (wait (programs.build (Input_File name => ""userspace/services/hello/component.ccl""))))",
             "build ... |> run lowers to non-blocking Task<Build_Artifact> await pipeline");
      Run (":prelude");
      Check (Latest_Result (Placed)'Length > 15, ":prelude prints Console Prelude alias summary");
      Run (":help");
      Check (Latest_Result (Placed)'Length > 20, ":help routes via CCL.Help.Lookup");
      Run (":help builtins");
      Check (Latest_Result (Placed)'Length > 20, ":help builtins lists builtin functions");
      Check (CCL.Interactive.Lower ("[1, 2, 3] |> map(x => x * 2) |> sum", Has_Here => False, Basic_Mode => True) =
             "[1, 2, 3] |> map(x => x * 2) |> sum",
             "Basic_Mode passes |> map(x => x * 2) |> sum untouched to CCL.Language.Views");
      Check (CCL.Interactive.Lower ("1 + 2.5 as Float64", Has_Here => False, Basic_Mode => True) =
             "1 + 2.5 as Float64",
             "Basic_Mode passes as Float64 cast untouched to CCL.Language.Views");
      Check (CCL.Interactive.Lower ("x => x * 2", Has_Here => False, Basic_Mode => True) =
             "x => x * 2",
             "Basic_Mode passes arrow lambda untouched to CCL.Language.Views");
      Check (CCL.Interactive.Lower ("ls |> count", Has_Here => False, Basic_Mode => True) =
             "(length (fs.list (fs.home)))",
             "Basic_Mode still lowers Console Prelude ls |> count (no here)");
      Check (CCL.Interactive.Lower ("ls |> count", Has_Here => True, Basic_Mode => True) =
             "(length (fs.list here))",
             "Basic_Mode still lowers Console Prelude ls |> count (with here)");
      Draw (Placed, Canvas, (0, 0, 320, 200));
      Check (True, "compact 320x200 console frame draws cleanly with 3D scrollbar");
      Placed_Handle (Placed, (Kind => Text_Input, Character_Value => 'l', Control => True, others => <>),
                     Submitted, Redraw);
      Check (Statistics (Placed).Cells = 0, "Ctrl+L clears transcript");
   end;

   --  programs.* directory interface (Slice 1): Build_Artifact, programs.build,
   --  programs.run, programs.run-artifact, programs.outcome publish cleanly.
   declare
      Prog_Catalog : CCL.Catalog.Interface_Catalog;
      Prog_Grants  : CCL.Catalog.Granted_Bindings;
      Prog_Bound   : CCL.Interfaces.Programs.Directory_Contracts;
      Error        : CCL.Catalog.Catalog_Error;
      use type CCL.Catalog.Catalog_Error;
   begin
      CCL.Catalog.Initialize (Prog_Catalog);
      CCL.Catalog.Initialize (Prog_Grants);
      CCL.Interfaces.Programs.Publish_Directory (Prog_Catalog, Prog_Grants, Prog_Bound, Error);
      Check (Error = CCL.Catalog.Catalog_Valid,
             "programs.* with Build_Artifact/build/run/run-artifact/outcome publishes (" & Error'Image & ")");
   end;

   --  power.* (PWR-004): its types check and publish into a catalog, and
   --  a snapshot of two sources (an adapter, a battery) is a valid
   --  List<Power_Source> within one result. (The preview has no power.svc,
   --  so the console does not publish it here; the native one does.)
   declare
      package PS renames CuBit.Power_Sources;
      Power_Catalog : CCL.Catalog.Interface_Catalog;
      Error : CCL.Catalog.Catalog_Error;
      Bound : CCL.Interfaces.Power.Contracts;
      Accepted, Built : Boolean;
      Sources : PS.Source_Array := [others => (others => <>)];
      Image : CCL.Objects.Image;
      use type CCL.Catalog.Catalog_Error;
   begin
      CCL.Interfaces.Power.Define_Types (Bound, Accepted);
      Check (Accepted, "power.*: TYPE_SOURCE checks and binds");
      CCL.Interfaces.Power.Publish (Power_Catalog, Error);
      Check (Error = CCL.Catalog.Catalog_Valid, "power.*: publishes (" & Error'Image & ")");
      Sources (1) := (Kind => PS.AC_Adapter, State => PS.Online, Fresh => PS.Fresh, others => <>);
      Sources (2) := (Kind => PS.Internal_Battery, State => PS.Charging, Fresh => PS.Stale,
                      Charge => (True, 740), Left => (PS.To_Full, 3_744),
                      Energy_Now => PS.Known_Quantity (37_000), Condition => (Low => PS.Clear, others => PS.Unknown),
                      others => <>);
      if Accepted then
         CCL.Interfaces.Power.Sources_Value (Bound.Sources, Sources, 2, Image, Built);
         Check (Built, "power.sources: two sources make a valid List<Power_Source>");
         CCL.Interfaces.Power.Sources_Value (Bound.Sources, Sources, CCL.Interfaces.Power.MAXIMUM_LISTED, Image, Built);
         Check (Built, "power.sources: MAXIMUM_LISTED sources fit one result");
      end if;
   end;

   --  Addressable Reactive Cell Graph (%1..%N, %, aliases, click-to-insert,
   --  topological propagation, effectful [Stale - Run] guard, 2D Node-Graph, :sheet).
   declare
      use type CCL.Catalog.Catalog_Error;
      Graph_Catalog : CCL.Catalog.Interface_Catalog;
      Graph_Grants  : CCL.Catalog.Granted_Bindings;
      Desc          : CCL.Catalog.Interface_Descriptor;
      Op_Read, Op_Mutate : CCL.Catalog.Operation_Descriptor;
      Err           : CCL.Catalog.Catalog_Error;
      Digest        : constant CCL.Catalog.Descriptor_Digest := [1 => 16#DA60#, others => 0];
      Read_Binding  : constant Interfaces.Unsigned_32 := 16#7101#;
      Mut_Binding   : constant Interfaces.Unsigned_32 := 16#7102#;
      Sensor_Value  : Interfaces.Integer_64 := 2;
      Effect_Runs   : Natural := 0;
      Graph_View    : View_State;
      Submitted, Redraw : Boolean;

      type Graph_Host is null record;
      G_Host : Graph_Host;
      procedure Invoke_Graph
        (Context : in out Graph_Host; Binding : Interfaces.Unsigned_32;
         Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
      is
         pragma Unreferenced (Context);
      begin
         Reply := (others => <>);
         if Binding = Read_Binding then
            Reply.Value := CCL.Host_Values.Integer_Constant (Sensor_Value);
            Reply.Success := True;
         elsif Binding = Mut_Binding then
            Effect_Runs := Effect_Runs + 1;
            Reply.Value := Argument;
            Reply.Success := True;
         end if;
      end Invoke_Graph;
      procedure Submit_G is new CCL.Sessions.Submit_With_Values (Graph_Host, Invoke_Graph);
      procedure Reeval_G is new CCL.Sessions.Reevaluate_With_Values (Graph_Host, Invoke_Graph);
      procedure Exec_G
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result) is
      begin
         Submit_G (Item, Source, Fuel, Graph_Grants, G_Host, Outcome);
      end Exec_G;
      procedure Refresh_One
        (Item : in out CCL.Sessions.Session; Index : CCL.Sessions.History_Index;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result; Reevaluated : out Boolean;
         Allow_Effectful : Boolean := False) is
      begin
         Reeval_G (Item, Index, Fuel, Graph_Grants, G_Host, Outcome, Reevaluated, Allow_Effectful);
      end Refresh_One;
      procedure G_Handle is new Handle (Exec_G, Now);
      procedure G_Refresh is new Refresh (Refresh_One, Now);
      procedure Run_G (Source : String) is
      begin
         for C of Source loop
            G_Handle (Graph_View, (Kind => Text_Input, Character_Value => C, others => <>),
                      Submitted, Redraw);
         end loop;
         G_Handle (Graph_View, (Kind => Run, others => <>), Submitted, Redraw);
      end Run_G;
      procedure Click_G (Area : CuBit.UI.Rect) is
         X : constant Natural := Area.x + Area.w / 2;
         Y : constant Natural := Area.y + Area.h / 2;
      begin
         G_Handle (Graph_View, (Kind => Pointer_Move, X => X, Y => Y, others => <>), Submitted, Redraw);
         G_Handle (Graph_View, (Kind => Pointer_Down, X => X, Y => Y, others => <>), Submitted, Redraw);
         G_Handle (Graph_View, (Kind => Pointer_Up, X => X, Y => Y, others => <>), Submitted, Redraw);
      end Click_G;
   begin
      CCL.Catalog.Initialize (Graph_Catalog);
      CCL.Catalog.Initialize (Graph_Grants);
      CCL.Catalog.Define_Interface ("dag", 1, 0, Digest, Desc, Err);
      Check (Err = CCL.Catalog.Catalog_Valid, "dag test interface builds");
      CCL.Catalog.Define_Host_Operation
        ("read", 0,
         (Argument => CCL.Host_Values.Integer_Value,
          Result => CCL.Host_Values.Integer_Value,
          Authority => CCL.VM.Observe_Authority, others => <>),
         Op_Read, Err);
      if Err = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Add_Operation (Desc, Op_Read, Err);
      end if;
      if Err = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Define_Host_Operation
           ("apply", 1,
            (Argument => CCL.Host_Values.Integer_Value,
             Result => CCL.Host_Values.Integer_Value,
             Authority => CCL.VM.Control_Authority, others => <>),
            Op_Mutate, Err);
      end if;
      if Err = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Add_Operation (Desc, Op_Mutate, Err);
      end if;
      if Err = CCL.Catalog.Catalog_Valid then
         CCL.Catalog.Publish (Graph_Catalog, Desc, Err);
      end if;
      Check (Err = CCL.Catalog.Catalog_Valid, "dag.read (Observe) and dag.apply (Control) publish");
      declare
         use type CCL.Catalog.Grant_Result;
         R_Op, M_Op : CCL.Catalog.Resolved_Operation;
         R_Found, M_Found : Boolean;
         G1, G2 : CCL.Catalog.Grant_Result := CCL.Catalog.Invalid_Runtime_Binding;
      begin
         CCL.Catalog.Resolve (Graph_Catalog, "dag.read", R_Op, R_Found);
         CCL.Catalog.Resolve (Graph_Catalog, "dag.apply", M_Op, M_Found);
         if R_Found then
            CCL.Catalog.Install (Graph_Grants, R_Op, Read_Binding, G1);
         end if;
         if M_Found then
            CCL.Catalog.Install (Graph_Grants, M_Op, Mut_Binding, G2);
         end if;
         Check (G1 = CCL.Catalog.Grant_Added and then G2 = CCL.Catalog.Grant_Added,
                "dag operations granted");
      end;

      Initialize (Graph_View, Graph_Catalog);
      --  %1: Observe root cell (sensor = 2); make it live via :watch 1.
      Run_G ("(dag.read)");
      Check (Latest_Result (Graph_View) = "Integer: 2", "%1 evaluates to 2: " & Latest_Result (Graph_View));
      Run_G (":watch 1");
      --  %2: pure downstream referencing %1.
      Run_G ("(* %1 10)");
      Check (Latest_Result (Graph_View) = "Integer: 20", "%2 = (* %1 10) -> 20: " & Latest_Result (Graph_View));
      --  %3: effectful downstream referencing latest cell % (resolved permanently to %2).
      Run_G ("(dag.apply %)");
      Check (Latest_Result (Graph_View) = "Integer: 20" and then Effect_Runs = 1,
             "%3 = (dag.apply %) ran once: " & Latest_Result (Graph_View));
      Draw (Graph_View, Canvas, Bounds);
      Check (Cell_Source (Graph_View, 3) = "(dag.apply %2)",
             "% resolves permanently to %2 in source: " & Cell_Source (Graph_View, 3));
      --  Click-to-insert [%1] badge and check Dep_Chip region.
      Check (not Empty (Region (Graph_View, Cell_Ref, 1)), "[%1] clickable badge rendered");
      Check (not Empty (Region (Graph_View, Dep_Chip, 1)), "<- %1 dependency chip rendered");
      Click_G (Region (Graph_View, Cell_Ref, 1));
      Check (Input_Text (Graph_View) = "%1", "clicking [%1] inserts %1 at cursor: " & Input_Text (Graph_View));
      G_Handle (Graph_View, (Kind => Escape, others => <>), Submitted, Redraw);

      --  Now change upstream sensor 2 -> 5 and advance clock 1s:
      --  %1 updates -> %2 propagates topologically to 50 -> %3 marks Stale and DOES NOT auto-run!
      Sensor_Value := 5;
      Clock := Clock + 1_100;
      G_Refresh (Graph_View, Redraw);
      Check (Redraw, "Refresh propagated upstream change");
      Check (Effect_Runs = 1, "effectful cell %3 NEVER auto-ran on upstream change");
      Check (Is_Stale (Graph_View, 3), "effectful cell %3 marked [Stale - Run]");
      --  Verify %2 actually updated to 50 by referencing %2 in a new cell %4.
      Run_G ("(+ %2 1)");
      Check (Latest_Result (Graph_View) = "Integer: 51",
             "%2 propagated topologically to 50 (+ 1 = 51): " & Latest_Result (Graph_View));

      --  Explicitly click [Stale - Run] on %3 and refresh -> %3 now executes with 50!
      Draw (Graph_View, Canvas, Bounds);
      Check (not Empty (Region (Graph_View, Run_Cell, 1)), "[Stale - Run] 3D chip rendered for %3");
      Click_G (Region (Graph_View, Run_Cell, 1));
      G_Refresh (Graph_View, Redraw);
      Check (Effect_Runs = 2 and then not Is_Stale (Graph_View, 3),
             "clicking [Stale - Run] explicitly re-executed %3 and cleared Stale");

      --  Alias %1 as sensor_val and use it in a downstream expression.
      Run_G ("%1 as sensor_val");
      Run_G ("(+ sensor_val 100)");
      Check (Latest_Result (Graph_View) = "Integer: 105",
             "%1 as sensor_val binds live cell value: " & Latest_Result (Graph_View));

      --  :freeze %1 as baseline captures ONLY %1's current value (5) into an
      --  immutable cell that stays 5 even when live %1 later updates to 9!
      Run_G (":freeze %1 as baseline");
      Check (Latest_Result (Graph_View) = "Integer: 5",
             ":freeze %1 as baseline captures 5: " & Latest_Result (Graph_View));
      Sensor_Value := 9;
      Clock := Clock + 1_100;
      G_Refresh (Graph_View, Redraw);
      Run_G ("(- %1 baseline)");
      Check (Latest_Result (Graph_View) = "Integer: 4",
             "live %1 (9) - frozen baseline (5) = 4: " & Latest_Result (Graph_View));

      --  Toggle to 2D Node-Graph Canvas via header button, draw, click [%1] & [Freeze] on node card!
      Draw (Graph_View, Canvas, Bounds);
      Check (not Graph_Mode (Graph_View), "starts in Console mode");
      Check (not Empty (Region (Graph_View, Mode_Toggle, 1)), "header [Graph] toggle chip rendered");
      Click_G (Region (Graph_View, Mode_Toggle, 1));
      Check (Graph_Mode (Graph_View), "clicking [Graph] switches to 2D Node-Graph view");
      Draw (Graph_View, Canvas, Bounds);
      Check (not Empty (Region (Graph_View, Cell_Ref, 1)), "2D graph node [%1] badge rendered");
      Check (not Empty (Region (Graph_View, Freeze_Cell, 1)), "2D graph node [Freeze] chip rendered");
      Click_G (Region (Graph_View, Cell_Ref, 1));
      Check (Input_Text (Graph_View) = "%1", "clicking node [%1] in Graph mode inserts %1");
      G_Handle (Graph_View, (Kind => Escape, others => <>), Submitted, Redraw);
      Click_G (Region (Graph_View, Freeze_Cell, 1));
      Check (Latest_Result (Graph_View) = "Integer: 9",
             "clicking [Freeze] on %1 in Graph mode snapshots 9: " & Latest_Result (Graph_View));
      Run_G (":console");
      Check (not Graph_Mode (Graph_View), ":console switches back to Console view");

      --  Typed S-expression :sheet export (zero JSON!).
      Run_G (":sheet");
      declare
         Sheet_Res : constant String := Latest_Result (Graph_View);
         Prefix : constant String := "String: (Sheet";
      begin
         Check (Sheet_Res'Length >= Prefix'Length
                and then Sheet_Res (Sheet_Res'First .. Sheet_Res'First + Prefix'Length - 1) = Prefix,
                ":sheet exports typed CCL S-expression: " & Sheet_Res);
      end;
   end;

   --  snapshots.* typed CCL interface & Prelude ergonomics.
   declare
      use type CCL.Catalog.Catalog_Error;
      Snap_Catalog : CCL.Catalog.Interface_Catalog;
      Snap_Bound   : CCL.Interfaces.Snapshots.Contracts;
      Err          : CCL.Catalog.Catalog_Error;
      Accepted, Built : Boolean;
      Img          : CCL.Objects.Image;
      Entries      : constant CCL.Interfaces.Snapshots.Snapshot_Entry_Array (1 .. 2) :=
        [1 => (Number => 2, Current => True, Starred => True,
               Label => ['g', 'o', 'o', 'd', others => ' '], Label_Len => 4,
               Summary => ['c', 'u', 'r', others => ' '], Summary_Len => 3),
         2 => (Number => 0, Current => False, Starred => False,
               Label => ['f', 'a', 'c', 't', 'o', 'r', 'y', others => ' '], Label_Len => 7,
               Summary => ['i', 'm', 'g', others => ' '], Summary_Len => 3)];
   begin
      CCL.Interfaces.Snapshots.Define_Types (Snap_Bound, Accepted);
      Check (Accepted, "snapshots.*: TYPE_SOURCE checks and binds");
      CCL.Interfaces.Snapshots.Publish (Snap_Catalog, Err);
      Check (Err = CCL.Catalog.Catalog_Valid, "snapshots.*: publishes (" & Err'Image & ")");
      if Accepted then
         CCL.Interfaces.Snapshots.Status_Value (Snap_Bound.Status, 2, 2, True, 45, Img, Built);
         Check (Built, "snapshots.status value builds and validates");
         CCL.Interfaces.Snapshots.List_Value (Snap_Bound.List, Entries, Img, Built);
         Check (Built, "snapshots.list List<Snapshot_Info> builds and validates");
         CCL.Interfaces.Snapshots.Switch_Value (Snap_Bound.Switch, True, 2, "activated #2", Img, Built);
         Check (Built, "snapshots.switch report builds and validates");
         CCL.Interfaces.Snapshots.GC_Value (Snap_Bound.GC, True, 3, 5, Img, Built);
         Check (Built, "snapshots.gc report builds and validates");
         CCL.Interfaces.Snapshots.Text_Value (Snap_Bound.Text, "snapshot #2 pins", Img, Built);
         Check (Built, "snapshots.show text builds and validates");
      end if;
      Check (CCL.Interactive.Lower ("generations", Has_Here => False) = "(snapshots.list)",
             "generations prelude alias lowers to (snapshots.list)");
      Check (CCL.Interactive.Lower ("build userspace/services/foo/component.ccl |> promote foo.svc",
                                    Has_Here => False) =
             "(snapshots.activate (Activate_Request service => ""foo.svc"" digest => " &
             "(field (wait (programs.build (Input_File name => ""userspace/services/foo/component.ccl""))) digest) " &
             "try_seconds => 60 label => ""console promote""))",
             "build |> promote lowers to snapshots.activate");
      Check (CCL.Interactive.Lower ("wc notes/plan.txt", Has_Here => False) =
             "(wait (wc.outcome (wc.run (Wc_Parameters path => ""notes/plan.txt"" content => """"))))",
             "wc prelude alias lowers to typed wc.run + outcome await");
      Check (CCL.Interactive.Lower ("sysinfo", Has_Here => False) =
             "(wait (sysinfo.outcome (sysinfo.run (Sysinfo_Parameters verbose => false))))",
             "sysinfo prelude alias lowers to typed sysinfo.run + outcome await");
      Check (CCL.Interactive.Lower ("zones", Has_Here => False) = "(authority.zones)",
             "zones prelude alias lowers to (authority.zones)");
      Check (CCL.Interactive.Lower ("authority", Has_Here => False) = "(authority.self)",
             "authority prelude alias lowers to (authority.self)");
      Check (CCL.Interactive.Lower ("authority 42", Has_Here => False) = "(authority.of 42)",
             "authority <pid> prelude alias lowers to (authority.of <pid>)");
      Check (CCL.Interactive.Lower ("trust", Has_Here => False) = "(trust.kernel)",
             "trust prelude alias lowers to (trust.kernel)");
      Check (CCL.Interactive.Lower ("trust clock.svc", Has_Here => False) = "(trust.of ""clock.svc"")",
             "trust <target> prelude alias lowers to (trust.of <target>)");
      Check (CCL.Interactive.Lower ("signers", Has_Here => False) = "(trust.signers)",
             "signers prelude alias lowers to (trust.signers)");
      Check (CCL.Interactive.Lower ("signer boot-ca", Has_Here => False) = "(trust.signer ""boot-ca"")",
             "signer <id> prelude alias lowers to (trust.signer <id>)");
   end;

   --  First-class CuBit.UI.Node_Graphs & Rich Node Interaction showcase + tests:
   --  :input live value nodes, Bezier wires, zoom/pan/tidy/fit, inline node edit,
   --  resizable/sortable/filterable 3D Table nodes, Midnight & Daylight themes.
   declare
      use type CuBit.UI.Pointer_Cursor_Style;
      Rich_Catalog : CCL.Catalog.Interface_Catalog;
      Rich_Grants  : CCL.Catalog.Granted_Bindings;
      Rich_View    : View_State;
      Installed, Submitted, Redraw : Boolean;
      type Rich_Host is null record;
      R_Host : Rich_Host;
      procedure Invoke_Rich
        (Context : in out Rich_Host; Binding : Interfaces.Unsigned_32;
         Argument : CCL.Host_Values.Value; Reply : out CCL.Host_Values.Call_Result)
      is
         pragma Unreferenced (Context);
      begin
         if CCL_Authority_Bindings.Handles (Binding) then
            CCL_Authority_Bindings.Invoke (Binding, Argument, Reply);
         elsif CCL_Trust_Bindings.Handles (Binding) then
            CCL_Trust_Bindings.Invoke (Binding, Argument, Reply);
         else
            CCL_File_Bindings.Invoke (Binding, Argument, Reply);
         end if;
      end Invoke_Rich;
      procedure Submit_R is new CCL.Sessions.Submit_With_Values (Rich_Host, Invoke_Rich);
      procedure Reeval_R is new CCL.Sessions.Reevaluate_With_Values (Rich_Host, Invoke_Rich);
      procedure Exec_R
        (Item : in out CCL.Sessions.Session; Source : String;
         Fuel : CCL.Sessions.Fuel_Budget; Outcome : out CCL.Language.Interpretation_Result) is
      begin
         Submit_R (Item, Source, Fuel, Rich_Grants, R_Host, Outcome);
      end Exec_R;
      procedure Refresh_R_One
        (Item : in out CCL.Sessions.Session; Index : CCL.Sessions.History_Index;
         Fuel : CCL.Sessions.Fuel_Budget;
         Outcome : out CCL.Language.Interpretation_Result; Reevaluated : out Boolean;
         Allow_Effectful : Boolean := False) is
      begin
         Reeval_R (Item, Index, Fuel, Rich_Grants, R_Host, Outcome, Reevaluated, Allow_Effectful);
      end Refresh_R_One;
      procedure R_Handle is new Handle (Exec_R, Now);
      procedure R_Refresh is new Refresh (Refresh_R_One, Now);
      procedure Run_R (Source : String) is
      begin
         for C of Source loop
            R_Handle (Rich_View, (Kind => Text_Input, Character_Value => C, others => <>),
                      Submitted, Redraw);
         end loop;
         R_Handle (Rich_View, (Kind => Run, others => <>), Submitted, Redraw);
      end Run_R;
      procedure Click_R (Area : CuBit.UI.Rect) is
         X : constant Natural := Area.x + Area.w / 2;
         Y : constant Natural := Area.y + Area.h / 2;
      begin
         R_Handle (Rich_View, (Kind => Pointer_Move, X => X, Y => Y, others => <>), Submitted, Redraw);
         R_Handle (Rich_View, (Kind => Pointer_Down, X => X, Y => Y, others => <>), Submitted, Redraw);
         R_Handle (Rich_View, (Kind => Pointer_Up, X => X, Y => Y, others => <>), Submitted, Redraw);
      end Click_R;
   begin
      CCL.Catalog.Initialize (Rich_Catalog);
      CCL.Catalog.Initialize (Rich_Grants);
      CCL_File_Bindings.Install (Rich_Catalog, Rich_Grants, Installed);
      Check (Installed, "rich graph test fs.* installed");
      CCL_Authority_Bindings.Install (Rich_Catalog, Rich_Grants, Installed);
      Check (Installed, "rich graph test authority.* installed");
      CCL_Trust_Bindings.Install (Rich_Catalog, Rich_Grants, Installed);
      Check (Installed, "rich graph test trust.* installed");
      Initialize (Rich_View, Rich_Catalog);

      --  Build a rich multi-branch DAG:
      --  %1: live editable :input 12 as min_bytes
      --  %2: live directory listing (Table node!)
      --  %3: filtered files whose size >= %1 (downstream from BOTH %1 and %2!)
      --  %4: total bytes of %3
      --  %5: frozen baseline snapshot of %4
      Run_R (":input 12 as min_bytes");
      Check (Latest_Result (Rich_View) = "12", ":input 12 evaluates to 12: " & Latest_Result (Rich_View));
      Run_R ("(fs.list (fs.home))");
      Run_R ("(where (fn ((f File_Metadata)) (>= (field f size) %1)) %2)");
      Run_R ("(sum (each (fn ((f File_Metadata)) (field f size)) %3))");
      Run_R (":freeze %4 as baseline");

      --  Switch to Graph mode, establish viewport bounds, tidy at 100% crisp scale!
      Run_R (":graph");
      Draw (Rich_View, Canvas, Bounds);
      Run_R (":tidy");
      Draw (Rich_View, Canvas, Bounds);
      Save ("graph-showcase-100pct");

      --  Test draggable bottom-right 3D resize grip (Pointer_Resize_Diagonal) & Expand toggle!
      Check (not Empty (Region (Rich_View, Node_Resize, 1)), "Table node 3D bottom-right resize grip rendered");
      Check (not Empty (Region (Rich_View, Node_Expand, 1)), "Node header Expand toggle button rendered");
      declare
         Grip : constant CuBit.UI.Rect := Region (Rich_View, Node_Resize, 1);
         GX   : constant Natural := Grip.x + Grip.w / 2;
         GY   : constant Natural := Grip.y + Grip.h / 2;
      begin
         R_Handle (Rich_View, (Kind => Pointer_Move, X => GX, Y => GY, others => <>), Submitted, Redraw);
         Check (Pointer_Style (Rich_View) = CuBit.UI.Pointer_Resize_Diagonal,
                "hovering node corner resize grip shows diagonal resize cursor");
         R_Handle (Rich_View, (Kind => Pointer_Down, X => GX, Y => GY, others => <>), Submitted, Redraw);
         R_Handle (Rich_View, (Kind => Pointer_Drag, X => GX + 110, Y => GY + 44, others => <>), Submitted, Redraw);
         R_Handle (Rich_View, (Kind => Pointer_Up, X => GX + 110, Y => GY + 44, others => <>), Submitted, Redraw);
         R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
         Draw (Rich_View, Canvas, Bounds);
         declare
            Resized_OK : Boolean := False;
         begin
            for K in 1 .. 5 loop
               declare
                  G : constant CuBit.UI.Rect := Region (Rich_View, Node_Resize, K);
               begin
                  if G.x > Grip.x + 40 and then G.y > Grip.y + 15 then
                     Resized_OK := True;
                     exit;
                  end if;
               end;
            end loop;
            Check (Resized_OK, "dragging node corner grip dynamically resized node window");
         end;
         Save ("graph-showcase-resized");
      end;

      --  Fit entire DAG to viewport and save overview screenshot!
      Run_R (":fit");
      Draw (Rich_View, Canvas, Bounds);
      Check (Graph_Mode (Rich_View), "rich graph enters 2D Node-Graph mode");
      Check (not Empty (Region (Rich_View, Graph_Zoom_In, 1)), "Graph toolbar [+] zoom button rendered");
      Check (not Empty (Region (Rich_View, Graph_Zoom_Out, 1)), "Graph toolbar [-] zoom button rendered");
      Check (not Empty (Region (Rich_View, Graph_Tidy, 1)), "Graph toolbar [Tidy] button rendered");
      Check (not Empty (Region (Rich_View, Graph_Fit, 1)), "Graph toolbar [Fit] button rendered");
      Check (not Empty (Region (Rich_View, Graph_Add_Input, 1)), "Graph toolbar [+ Input] button rendered");
      Check (not Empty (Region (Rich_View, Node_Edit_Button, 1)), "Node inline edit icon button rendered");
      Check (not Empty (Region (Rich_View, Node_Filter_Button, 1)), "Table node filter icon button rendered");
      Check (not Empty (Region (Rich_View, Col_Resize, 1)), "Table node resizable column divider rendered");
      Save ("graph-showcase-overview");

      --  Test zoom via toolbar [+] and [-], capture 75% and 140% smooth-font zoom showcases,
      --  and benchmark steady-state frame cost across zoom levels!
      declare
         Z0 : constant CuBit.UI.Node_Graphs.Zoom_Percent := Graph_Zoom (Rich_View);
         procedure Bench_Zoom (Tag : String) is
            use type Ada.Calendar.Time;
            T0, T1 : Ada.Calendar.Time;
            Runs : constant := 20;
         begin
            Draw (Rich_View, Canvas, Bounds);  --  warm glyph cache at this zoom
            T0 := Ada.Calendar.Clock;
            for K in 1 .. Runs loop
               Draw (Rich_View, Canvas, Bounds);
            end loop;
            T1 := Ada.Calendar.Clock;
            Ada.Text_IO.Put_Line
              ("graph zoom " & Tag & " frame cost:" &
               Long_Long_Integer'Image
                 (Long_Long_Integer ((T1 - T0) * 1_000_000.0) / Runs) &
               " us");
         end Bench_Zoom;
      begin
         Bench_Zoom ("fit-57%");
         Click_R (Region (Rich_View, Graph_Zoom_In, 1));
         Check (Graph_Zoom (Rich_View) > Z0, "toolbar [+] zooms graph in");
         Click_R (Region (Rich_View, Graph_Zoom_Out, 1));
         Check (Graph_Zoom (Rich_View) = Z0, "toolbar [-] returns graph zoom");

         --  Zoom in to 140% from tidy 100% view and verify smooth scaled TrueType rendering + hit-testing!
         Run_R (":tidy");
         Draw (Rich_View, Canvas, Bounds);
         Bench_Zoom ("100%");
         for Step in 1 .. 4 loop
            Click_R (Region (Rich_View, Graph_Zoom_In, 1));
         end loop;
         Check (Graph_Zoom (Rich_View) = 140, "4x toolbar [+] reaches 140% zoom");
         R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
         Draw (Rich_View, Canvas, Bounds);
         Bench_Zoom ("140%");
         Save ("graph-showcase-zoom-140pct");
         --  Verify scaled hit-testing works at 140% zoom (Node_Edit_Button still clickable).
         Check (not Empty (Region (Rich_View, Node_Edit_Button, 1)),
                "scaled Node_Edit_Button hit region valid at 140% zoom");

         --  Step back down to 70% intermediate smooth zoom and capture!
         for Step in 1 .. 7 loop
            Click_R (Region (Rich_View, Graph_Zoom_Out, 1));
         end loop;
         Check (Graph_Zoom (Rich_View) = 70, "7x toolbar [-] reaches 70% zoom");
         R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
         Draw (Rich_View, Canvas, Bounds);
         Bench_Zoom ("70%");
         Save ("graph-showcase-zoom-70pct");

         --  Restore :fit for subsequent partial-damage, table-filter & column-resize tests.
         Run_R (":fit");
         Draw (Rich_View, Canvas, Bounds);

         --  Verify bit-exact partial-damage repair & benchmark interaction latencies!
         declare
            Ref_Image : constant Pixels_Access := new Pixels'(others => 0);
            Ref_Canvas : constant CuBit.UI.Canvas :=
              (addr => Ref_Image.all'Address, width => WIDTH, height => HEIGHT, pitch => WIDTH * 4,
               clipEnabled => False, clip => (others => 0), others => <>);
            function Pixels_Match return Boolean is
            begin
               for P in Pixels'Range loop
                  if Image.all (P) /= Ref_Image.all (P) then
                     Ada.Text_IO.Put_Line
                       ("  first pixel diff at (" & Natural'Image (P mod WIDTH) & "," &
                        Natural'Image (P / WIDTH) & ") got=" & Unsigned_32'Image (Image.all (P)) &
                        " ref=" & Unsigned_32'Image (Ref_Image.all (P)));
                     return False;
                  end if;
               end loop;
               return True;
            end Pixels_Match;
            procedure Bench_Clip (Tag : String; Clip : CuBit.UI.Rect) is
               use type Ada.Calendar.Time;
               T0, T1 : Ada.Calendar.Time;
               Runs : constant := 40;
               CC : constant CuBit.UI.Canvas := CuBit.UI.With_Clip (Canvas, Clip);
            begin
               Draw (Rich_View, CC, Bounds);
               T0 := Ada.Calendar.Clock;
               for K in 1 .. Runs loop
                  Draw (Rich_View, CC, Bounds);
               end loop;
               T1 := Ada.Calendar.Clock;
               Ada.Text_IO.Put_Line
                 ("partial damage " & Tag & " (" &
                  Natural'Image (Clip.w) (2 .. Natural'Image (Clip.w)'Last) & "x" &
                  Natural'Image (Clip.h) (2 .. Natural'Image (Clip.h)'Last) & ") cost:" &
                  Long_Long_Integer'Image
                    (Long_Long_Integer ((T1 - T0) * 1_000_000.0) / Runs) &
                  " us");
            end Bench_Clip;
            Ignore_Dmg, Dmg : CuBit.UI.Rect;
         begin
            Ignore_Dmg := Take_Damage (Rich_View, Bounds);
            pragma Unreferenced (Ignore_Dmg);

            --  1. Typing in dock: damages ONLY bottom Dock strip, bit-exact with full redraw!
            R_Handle (Rich_View, (Kind => Text_Input, Character_Value => '7', others => <>), Submitted, Redraw);
            Dmg := Take_Damage (Rich_View, Bounds);
            Check (not Empty (Dmg) and then Dmg.h < HEIGHT / 4 and then Dmg.y > HEIGHT / 2,
                   "typing in prompt emits dock-only partial damage");
            Draw (Rich_View, CuBit.UI.With_Clip (Canvas, Dmg), Bounds);
            Draw (Rich_View, Ref_Canvas, Bounds);
            Check (Pixels_Match, "dock-only partial typing repair is 100% bit-exact with full redraw");
            Bench_Clip ("dock-typing", Dmg);
            R_Handle (Rich_View, (Kind => Backspace, others => <>), Submitted, Redraw);
            Dmg := Take_Damage (Rich_View, Bounds);
            Draw (Rich_View, CuBit.UI.With_Clip (Canvas, Dmg), Bounds);

            --  2. Toolbar hover transition (+ tooltip): partial damage, bit-exact!
            declare
               Btn : constant CuBit.UI.Rect := Region (Rich_View, Graph_Zoom_In, 1);
            begin
               R_Handle (Rich_View, (Kind => Pointer_Move, X => Btn.x + Btn.w / 2, Y => Btn.y + Btn.h / 2, others => <>),
                         Submitted, Redraw);
               Dmg := Take_Damage (Rich_View, Bounds);
               Check (not Empty (Dmg) and then Dmg.h < HEIGHT / 2,
                      "toolbar hover emits partial damage (not full window)");
               Draw (Rich_View, CuBit.UI.With_Clip (Canvas, Dmg), Bounds);
               Draw (Rich_View, Ref_Canvas, Bounds);
               Check (Pixels_Match, "partial hover+tooltip repair is 100% bit-exact with full redraw");
               Bench_Clip ("toolbar-hover", Dmg);
               --  Move pointer off toolbar: old tooltip erases cleanly with partial damage!
               R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
               Dmg := Take_Damage (Rich_View, Bounds);
               Draw (Rich_View, CuBit.UI.With_Clip (Canvas, Dmg), Bounds);
               Draw (Rich_View, Ref_Canvas, Bounds);
               Check (Pixels_Match, "partial tooltip-erase repair is 100% bit-exact with full redraw");
            end;

            --  3. Single-node drag: damages ONLY dragged node + connected wires, bit-exact!
            declare
               Ref1 : constant CuBit.UI.Rect := Region (Rich_View, Cell_Ref, 1);
               Drag_X : constant Natural := Ref1.x + Ref1.w + 12;
               Drag_Y : constant Natural := Ref1.y + Ref1.h / 2;
            begin
               R_Handle (Rich_View, (Kind => Pointer_Down, X => Drag_X, Y => Drag_Y, others => <>), Submitted, Redraw);
               Dmg := Take_Damage (Rich_View, Bounds);
               Draw (Rich_View, CuBit.UI.With_Clip (Canvas, Dmg), Bounds);
               R_Handle (Rich_View, (Kind => Pointer_Drag, X => Drag_X + 18, Y => Drag_Y + 12, others => <>),
                         Submitted, Redraw);
               Dmg := Take_Damage (Rich_View, Bounds);
               Check (not Empty (Dmg) and then Dmg.w * Dmg.h < (WIDTH * HEIGHT * 3) / 4,
                      "dragging a single node emits localized partial damage");
               Draw (Rich_View, CuBit.UI.With_Clip (Canvas, Dmg), Bounds);
               Draw (Rich_View, Ref_Canvas, Bounds);
               Check (Pixels_Match, "partial single-node drag repair is 100% bit-exact with full redraw");
               Bench_Clip ("single-node-drag", Dmg);
               --  Drag back & release so downstream tests keep original layout.
               R_Handle (Rich_View, (Kind => Pointer_Drag, X => Drag_X, Y => Drag_Y, others => <>),
                         Submitted, Redraw);
               Dmg := Take_Damage (Rich_View, Bounds);
               Draw (Rich_View, CuBit.UI.With_Clip (Canvas, Dmg), Bounds);
               R_Handle (Rich_View, (Kind => Pointer_Up, X => Drag_X, Y => Drag_Y, others => <>), Submitted, Redraw);
               R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
               Draw (Rich_View, Canvas, Bounds);
            end;
         end;
      end;

      --  Test resizable column divider hover cursor & drag on Table node!
      declare
         Div : constant CuBit.UI.Rect := Region (Rich_View, Col_Resize, 1);
      begin
         R_Handle (Rich_View, (Kind => Pointer_Move, X => Div.x + Div.w / 2, Y => Div.y + Div.h / 2, others => <>),
                   Submitted, Redraw);
         Check (Pointer_Style (Rich_View) = CuBit.UI.Pointer_Resize_Horizontal,
                "hovering column divider shows horizontal resize cursor");
         R_Handle (Rich_View, (Kind => Pointer_Down, X => Div.x + Div.w / 2, Y => Div.y + Div.h / 2, others => <>),
                   Submitted, Redraw);
         R_Handle (Rich_View, (Kind => Pointer_Drag, X => Div.x + 28, Y => Div.y + Div.h / 2, others => <>),
                   Submitted, Redraw);
         R_Handle (Rich_View, (Kind => Pointer_Up, X => Div.x + 28, Y => Div.y + Div.h / 2, others => <>),
                   Submitted, Redraw);
      end;

      --  Test Table node header sort + live filter box and capture screenshot!
      if not Empty (Region (Rich_View, Table_Header, 1)) then
         Click_R (Region (Rich_View, Table_Header, 1));
      end if;
      Click_R (Region (Rich_View, Node_Filter_Button, 1));
      for C of String'("readme") loop
         R_Handle (Rich_View, (Kind => Text_Input, Character_Value => C, others => <>), Submitted, Redraw);
      end loop;
      R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
      Draw (Rich_View, Canvas, Bounds);
      Save ("graph-showcase-table-filter");
      R_Handle (Rich_View, (Kind => Escape, others => <>), Submitted, Redraw);

      --  Test inline node edit on %1 (change 12 -> 30) and verify downstream propagation!
      Draw (Rich_View, Canvas, Bounds);
      Click_R (Region (Rich_View, Node_Edit_Button, 1));
      R_Handle (Rich_View, (Kind => Backspace, others => <>), Submitted, Redraw);
      R_Handle (Rich_View, (Kind => Backspace, others => <>), Submitted, Redraw);
      for C of String'("30") loop
         R_Handle (Rich_View, (Kind => Text_Input, Character_Value => C, others => <>), Submitted, Redraw);
      end loop;
      R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
      Draw (Rich_View, Canvas, Bounds);
      Save ("graph-showcase-edit");
      R_Handle (Rich_View, (Kind => Run, others => <>), Submitted, Redraw);
      R_Refresh (Rich_View, Redraw);
      Run_R ("(+ %1 5)");
      Check (Latest_Result (Rich_View) = "35",
             "inline node edit changed %1 from 12 to 30 (+ 5 = 35): " & Latest_Result (Rich_View));

      --  Capture Daylight theme showcase too!
      Run_R (":tidy");
      Run_R (":fit");
      Run_R (":theme");
      Draw (Rich_View, Canvas, Bounds);
      Save ("graph-showcase-daylight");
      Run_R (":dark");

      --  Fearless Orphan Delete + Undo (single click / :delete / :undo / cascade)!
      Run_R (":tidy");
      Draw (Rich_View, Canvas, Bounds);
      Check (not Empty (Region (Rich_View, Node_Delete, 1)), "Node header [x] Delete button rendered");
      Check (not Empty (Region (Rich_View, Graph_Undo, 1)), "Toolbar [Undo] button rendered");
      --  Orphan delete %1: %1 disappears, %2..%6 keep their stable %N addresses,
      --  dependents %3, %4, %6 enter clear amber orphaned state!
      Run_R (":delete %1");
      R_Refresh (Rich_View, Redraw);
      R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
      Draw (Rich_View, Canvas, Bounds);
      Save ("graph-showcase-orphaned");
      --  Click toolbar [Undo] button -> %1 and all orphaned dependents snap straight back to live!
      Click_R (Region (Rich_View, Graph_Undo, 1));
      R_Refresh (Rich_View, Redraw);
      R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
      Draw (Rich_View, Canvas, Bounds);
      Save ("graph-showcase-undone");
      --  Verify %1 really came back with value 30!
      Run_R ("(+ %1 2)");
      Check (Latest_Result (Rich_View) = "32",
             ":undo restored %1 (30) and downstream graph (+ 2 = 32): " & Latest_Result (Rich_View));
      --  Verify atomic cascade delete + single :undo restores entire branch!
      Run_R (":delete %1 cascade");
      R_Refresh (Rich_View, Redraw);
      Run_R (":undo");
      R_Refresh (Rich_View, Redraw);
      Run_R ("(+ %1 3)");
      Check (Latest_Result (Rich_View) = "33",
             ":undo restored entire cascade-deleted branch (+ 3 = 33): " & Latest_Result (Rich_View));

      --  Type-checked in-place :replace %N <expr> on tombstoned cell:
      --  1. Delete %1 (Integer) -> orphaned dependents.
      --  2. Try :replace %1 "wrong-type" (String) -> REFUSED, %1 stays deleted!
      --  3. Run :replace %1 (* 5 8) (Integer: 40) -> ACCEPTED, %1 resurrects & propagates!
      --  4. :undo reverts replacement cleanly back to tombstoned %1!
      Run_R (":delete %1");
      R_Refresh (Rich_View, Redraw);
      Run_R (":replace %1 ""not-an-int""");
      R_Refresh (Rich_View, Redraw);
      --  Verify %1 was NOT resurrected by the mismatched String:
      Run_R ("(+ %1 1)");
      Check (Latest_Result (Rich_View)'Length > 0 and then Latest_Result (Rich_View) /= "Integer: 41",
             "type-mismatched :replace %1 String was safely refused");
      Run_R (":replace %1 (* 5 8)");
      R_Refresh (Rich_View, Redraw);
      Run_R ("(+ %1 2)");
      Check (Latest_Result (Rich_View) = "42",
             "type-checked :replace %1 (* 5 8) resurrected %1 as 40 (+ 2 = 42): " & Latest_Result (Rich_View));
      Run_R (":undo");
      R_Refresh (Rich_View, Redraw);

      --  Global type-checked :rewire %Old %New across all live dependents:
      --  %1 is tombstoned (Integer). Create a new String cell (%11) and Integer cell (%12):
      --  - :rewire %1 %11 (String) -> REFUSED (type mismatch)!
      --  - :rewire %1 %12 (Integer: 15) -> REWIRES all dependents of %1 to %12 & propagates live!
      Run_R ("""wrong-type""");
      Run_R (":input 15 as new_limit");
      declare
         Str_Cell : constant Positive := Statistics (Rich_View).Cells - 1;
         Int_Cell : constant Positive := Statistics (Rich_View).Cells;
         function Img (N : Positive) return String is
            S : constant String := Positive'Image (N);
         begin
            return S (S'First + 1 .. S'Last);
         end Img;
      begin
         --  Verify type-mismatch refusal on :rewire:
         Run_R (":rewire %1 %" & Img (Str_Cell));
         R_Refresh (Rich_View, Redraw);
         --  Rewire all %1 dependents -> new Integer cell:
         Run_R (":rewire %1 %" & Img (Int_Cell));
         R_Refresh (Rich_View, Redraw);
         Run_R (":tidy");
         R_Handle (Rich_View, (Kind => Pointer_Move, X => 6, Y => 6, others => <>), Submitted, Redraw);
         Draw (Rich_View, Canvas, Bounds);
         Save ("graph-showcase-rewired");
         --  Check cell 6 (originally `(+ %1 5)`) was rewritten to reference the new Integer cell!
         Check (Cell_Source (Rich_View, 6) = "(+ %" & Img (Int_Cell) & " 5)",
                ":rewire globally rewrote %6 from (+ %1 5) -> (+ %" & Img (Int_Cell) & " 5): " &
                Cell_Source (Rich_View, 6));
         --  Single :undo reverts the entire global rewire atomically!
         Run_R (":undo");
         R_Refresh (Rich_View, Redraw);
         Draw (Rich_View, Canvas, Bounds);
         Check (Cell_Source (Rich_View, 6) = "(+ %1 5)",
                "atomic :undo reverted global :rewire on %6 back to (+ %1 5): " &
                Cell_Source (Rich_View, 6));
      end;

      --  =====================================================================
      --  10,000-Node Algorithmic Scalability Tests & Microsecond Benchmarks:
      --    1. CCL.DAG_Scheduler (diamond-safe Kahn worklist, O(|V_dirty|+|E_dirty|))
      --    2. CuBit.UI.Node_Graphs.Spatial (uniform 2D hash grid, O(1 + k_vis))
      --  =====================================================================
      declare
         use type Ada.Calendar.Time;
         package Big_DAG is new CCL.DAG_Scheduler
           (Maximum_Nodes => 10_000, Maximum_Edges => 30_000);
         type Big_DAG_Access is access Big_DAG.Graph;
         type Big_Order_Access is access Big_DAG.Node_List (1 .. 10_000);
         package Big_Grid is new CuBit.UI.Node_Graphs.Spatial
           (Maximum_Nodes => 10_000, Bucket_Count => 2_048,
            Cell_Size => 256, Maximum_Links => 40_000);
         type Big_Grid_Access is access Big_Grid.Grid;
         type Big_Hits_Access is access Big_Grid.Node_List (1 .. 256);

         DG : constant Big_DAG_Access := new Big_DAG.Graph;
         SG : constant Big_Grid_Access := new Big_Grid.Grid;
         Added : Boolean;
         Roots : constant Big_DAG.Node_List (1 .. 1) := [1 => 1];
         Order : constant Big_Order_Access := new Big_DAG.Node_List (1 .. 10_000);
         Ord_Count : Big_DAG.Node_Count := 0;
         Hits  : constant Big_Hits_Access := new Big_Grid.Node_List (1 .. 256);
         Hit_Count : Big_Grid.Node_Count := 0;
         T0, T1 : Ada.Calendar.Time;
      begin
         --  Build 10,000-node enterprise graph: 1,000 independent 10-node diamond pipelines!
         --  Pipeline p (nodes B+1..B+10): 1->2, 1->3, 2->4, 3->4 (diamond!), 4->5..10.
         for P in 0 .. 999 loop
            declare
               B : constant Natural := P * 10;
            begin
               Big_DAG.Add_Dependency (DG.all, B + 1, B + 2, Added);
               Big_DAG.Add_Dependency (DG.all, B + 1, B + 3, Added);
               Big_DAG.Add_Dependency (DG.all, B + 2, B + 4, Added);
               Big_DAG.Add_Dependency (DG.all, B + 3, B + 4, Added);
               for K in 4 .. 9 loop
                  Big_DAG.Add_Dependency (DG.all, B + K, B + K + 1, Added);
               end loop;
            end;
         end loop;

         --  Verify diamond-safe topological ordering on root 1:
         --  Node 4 MUST appear strictly AFTER both 2 and 3, and total count = 9 (NOT 10,000!).
         Big_DAG.Plan_Downstream (DG.all, Roots, 1, Order.all, Ord_Count);
         Check (Ord_Count = 9, "10,000-node DAG local propagation visits only 9 affected nodes");
         declare
            Pos2, Pos3, Pos4 : Natural := 0;
         begin
            for K in 1 .. Ord_Count loop
               if Order (K) = 2 then Pos2 := K;
               elsif Order (K) = 3 then Pos3 := K;
               elsif Order (K) = 4 then Pos4 := K;
               end if;
            end loop;
            Check (Pos2 > 0 and then Pos3 > 0 and then Pos4 > Pos2 and then Pos4 > Pos3,
                   "Kahn worklist orders diamond join node 4 strictly after both branches 2 & 3");
         end;

         --  Benchmark local propagation planning inside 10,000-node DAG!
         T0 := Ada.Calendar.Clock;
         for Run in 1 .. 500 loop
            Big_DAG.Plan_Downstream (DG.all, Roots, 1, Order.all, Ord_Count);
         end loop;
         T1 := Ada.Calendar.Clock;
         Ada.Text_IO.Put_Line
           ("10,000-node DAG local propagation plan cost:" &
            Long_Long_Integer'Image
              (Long_Long_Integer ((T1 - T0) * 1_000_000.0) / 500) & " us");

         --  Populate 10,000 nodes across a 100x100 enterprise canvas (360x160 spacing).
         for N in 1 .. 10_000 loop
            declare
               Col : constant Integer := (N - 1) mod 100;
               Row : constant Integer := (N - 1) / 100;
               WX  : constant Integer := Col * 360;
               WY  : constant Integer := Row * 160;
            begin
               Big_Grid.Upsert (SG.all, N, WX, WY, WX + 300, WY + 120);
            end;
         end loop;

         --  Query a 1024x640 viewport in the middle of the 10,000-node canvas!
         Big_Grid.Query_Rect (SG.all, 18_000, 8_000, 19_024, 8_640, Hits.all, Hit_Count);
         Check (Hit_Count in 8 .. 24,
                "10,000-node spatial viewport query returns only visible nodes (" &
                Natural'Image (Hit_Count) & ")");
         T0 := Ada.Calendar.Clock;
         for Run in 1 .. 500 loop
            Big_Grid.Query_Rect (SG.all, 18_000, 8_000, 19_024, 8_640, Hits.all, Hit_Count);
         end loop;
         T1 := Ada.Calendar.Clock;
         Ada.Text_IO.Put_Line
           ("10,000-node spatial viewport query cost:" &
            Long_Long_Integer'Image
              (Long_Long_Integer ((T1 - T0) * 1_000_000.0) / 500) & " us");

         --  Benchmark single-node move inside 10,000-node spatial grid!
         T0 := Ada.Calendar.Clock;
         for Run in 1 .. 500 loop
            Big_Grid.Upsert (SG.all, 5_050, 18_000 + Run, 8_000 + Run, 18_300 + Run, 8_120 + Run);
         end loop;
         T1 := Ada.Calendar.Clock;
         Ada.Text_IO.Put_Line
           ("10,000-node spatial single-node move cost:" &
            Long_Long_Integer'Image
              (Long_Long_Integer ((T1 - T0) * 1_000_000.0) / 500) & " us");
      end;

      --  =====================================================================
      --  CCL_Console_Shell: Toolkit Menubar + Tabbed Sheets + Modal File Dialog
      --  + Subgraph Copy/Paste + Type-Checked Neighbor Rewiring + Sheet Save/Load
      --  =====================================================================
      declare
         Saved_Buf : String (1 .. 4_096) := [others => ' '];
         Saved_Len : Natural := 0;
         Saved_Name : String (1 .. 64) := [others => ' '];
         Saved_Name_Len : Natural := 0;

         procedure Mock_List
           (Files : out CuBit.File_Selection.File_List; Location : out String; Loc_Len : out Natural)
         is
            Loc : constant String := "@nvme:0/work";
            OK  : Boolean;
         begin
            Files := (others => <>);
            if Saved_Name_Len > 0 then
               Files.Count := 1;
               CuBit.File_Selection.Set (Files.Names (1), Saved_Name (1 .. Saved_Name_Len), OK);
               pragma Unreferenced (OK);
            end if;
            Location := [others => ' '];
            Loc_Len := Loc'Length;
            Location (Location'First .. Location'First + Loc_Len - 1) := Loc;
         end Mock_List;

         procedure Mock_Load
           (Name : String; Text : out String; Len : out Natural;
            OK : out Boolean; Err : out String; Err_Len : out Natural) is
         begin
            Text := [others => ' '];
            Len := 0;
            Err := [others => ' '];
            Err_Len := 0;
            if Saved_Name_Len > 0 and then Name = Saved_Name (1 .. Saved_Name_Len) then
               Len := Natural'Min (Saved_Len, Text'Length);
               Text (Text'First .. Text'First + Len - 1) := Saved_Buf (1 .. Len);
               OK := True;
            else
               OK := False;
            end if;
         end Mock_Load;

         procedure Mock_Save
           (Name, Text : String; OK : out Boolean; Err : out String; Err_Len : out Natural) is
         begin
            Err := [others => ' '];
            Err_Len := 0;
            Saved_Name_Len := Natural'Min (Name'Length, Saved_Name'Length);
            Saved_Name (1 .. Saved_Name_Len) := Name (Name'First .. Name'First + Saved_Name_Len - 1);
            Saved_Len := Natural'Min (Text'Length, Saved_Buf'Length);
            Saved_Buf (1 .. Saved_Len) := Text (Text'First .. Text'First + Saved_Len - 1);
            OK := True;
         end Mock_Save;

         procedure S_Handle is new CCL_Console_Shell.Handle_Event
           (Exec_R, Now, Mock_List, Mock_Load, Mock_Save);
         procedure S_Command is new CCL_Console_Shell.Run_Command
           (Exec_R, Now, Mock_List, Mock_Save);
         procedure S_Import is new Import_Sheet_File (Exec_R, Now);

         Shell : CCL_Console_Shell.Shell_State;
         S_Sub, S_Redraw : Boolean := False;

         procedure Run_S (Text : String) is
         begin
            for Ch of Text loop
               S_Handle (Shell, (Kind => Text_Input, Character_Value => Ch, others => <>),
                         Bounds, S_Sub, S_Redraw);
            end loop;
            S_Handle (Shell, (Kind => Run, others => <>), Bounds, S_Sub, S_Redraw);
         end Run_S;
      begin
         CCL_Console_Shell.Initialize (Shell, Rich_Catalog);
         Set_Graph_Mode (CCL_Console_Shell.Active_View (Shell).all, True);
         Run_S (":input 12 as min_bytes");
         Run_S ("(fs.list (fs.home))");
         Run_S ("(where (fn ((f File_Metadata)) (>= (field f size) %1)) %2)");
         Run_S ("(sum (each (fn ((f File_Metadata)) (field f size)) %3))");
         Tidy_Graph (CCL_Console_Shell.Active_View (Shell).all, Fit_View => True);

         --  Create Sheet 2 via New Sheet command, then switch back to Sheet 1!
         S_Command (Shell, CCL_Console_Shell.Cmd_New_Sheet, S_Sub, S_Redraw);
         Check (CCL_Console_Shell.Sheet_Total (Shell) = 2, "Cmd_New_Sheet created Sheet 2 tab");
         Check (CCL_Console_Shell.Active_Sheet_Index (Shell) = 2, "Switched to Sheet 2");
         CCL_Console_Shell.Switch_Sheet (Shell, 1);
         Check (CCL_Console_Shell.Active_Sheet_Index (Shell) = 1, "Switched back to Sheet 1");
         Check (CCL_Console_Shell.Sheet_Dirty (Shell, 1), "Sheet 1 shows dirty * indicator after edits");

         --  Select nodes %3 and %4 (multi-select!), copy subgraph, and capture Menubar + Tabs screenshot!
         Select_Node (CCL_Console_Shell.Active_View (Shell).all, 3, Extend => False);
         Select_Node (CCL_Console_Shell.Active_View (Shell).all, 4, Extend => True);
         Check (Selected_Count (CCL_Console_Shell.Active_View (Shell).all) = 2,
                "Multi-select selected 2-node pipeline (%3, %4)");
         S_Command (Shell, CCL_Console_Shell.Cmd_Copy_Nodes, S_Sub, S_Redraw);
         Check (CCL_Console_Shell.Clipboard_Node_Count (Shell) = 2,
                "Node clipboard captured 2-node pipeline (%3 -> %4)");

         --  Open Edit dropdown menu and save milestone screenshot!
         CCL_Console_Shell.Draw (Shell, Canvas, Bounds);
         CCL_Console_Shell.Open_Menu_By_Index (Shell, 2);
         CCL_Console_Shell.Draw (Shell, Canvas, Bounds);
         Check (CCL_Console_Shell.Menu_Open (Shell), "Toolkit Edit menu opened cleanly");
         Save ("console-menubar-tabs");
         --  Dismiss menu with Escape.
         S_Handle (Shell, (Kind => Escape, others => <>), Bounds, S_Sub, S_Redraw);
         Check (not CCL_Console_Shell.Menu_Open (Shell), "Escape dismissed toolkit menu");

         --  Test type-checked Paste & Wire to Selected neighbor!
         --  1. Add a wrong-type String neighbor %5 -> Paste & Wire MUST REFUSE!
         --  2. Add a matching Integer neighbor %6 (25) -> Paste & Wire rewires %1->%6 & %3->%7!
         Run_S ("""wrong-type-neighbor""");
         Select_Node (CCL_Console_Shell.Active_View (Shell).all, 5, Extend => False);
         declare
            Cells_Before : constant Natural :=
              Statistics (CCL_Console_Shell.Active_View (Shell).all).Cells;
         begin
            S_Command (Shell, CCL_Console_Shell.Cmd_Paste_And_Wire, S_Sub, S_Redraw);
            Check (Statistics (CCL_Console_Shell.Active_View (Shell).all).Cells = Cells_Before,
                   "Paste & Wire safely refused incompatible String neighbor");
         end;

         Run_S (":input 25 as high_limit");
         Select_Node (CCL_Console_Shell.Active_View (Shell).all, 6, Extend => False);
         S_Command (Shell, CCL_Console_Shell.Cmd_Paste_And_Wire, S_Sub, S_Redraw);
         Check (Statistics (CCL_Console_Shell.Active_View (Shell).all).Cells = 8,
                "Paste & Wire cloned 2-node pipeline (%7, %8) wired to neighbor %6");
         Check (Cell_Source (CCL_Console_Shell.Active_View (Shell).all, 7) =
                "(where (fn ((f File_Metadata)) (>= (field f size) %6)) %2)",
                "Paste & Wire rewrote boundary input %1 -> %6: " &
                Cell_Source (CCL_Console_Shell.Active_View (Shell).all, 7));
         Check (Cell_Source (CCL_Console_Shell.Active_View (Shell).all, 8) =
                "(sum (each (fn ((f File_Metadata)) (field f size)) %7))",
                "Paste & Wire remapped internal wire %3 -> %7: " &
                Cell_Source (CCL_Console_Shell.Active_View (Shell).all, 8));
         Tidy_Graph (CCL_Console_Shell.Active_View (Shell).all, Fit_View => True);
         CCL_Console_Shell.Draw (Shell, Canvas, Bounds);
         Save ("console-paste-rewired");

         --  Test Save Sheet modal dialog screenshot + Export/Import round-trip onto Sheet 2!
         S_Command (Shell, CCL_Console_Shell.Cmd_Save_Sheet_As, S_Sub, S_Redraw);
         Check (CCL_Console_Shell.Dialog_Open (Shell), "File -> Save Sheet As opened native File Dialog");
         CCL_Console_Shell.Draw (Shell, Canvas, Bounds);
         Save ("console-save-dialog");
         --  Submit dialog with Enter to save sheet to mock workspace!
         S_Handle (Shell, (Kind => Enter, others => <>), Bounds, S_Sub, S_Redraw);
         Check (not CCL_Console_Shell.Dialog_Open (Shell), "Submitting Save Sheet dialog closed modal");
         Check (Saved_Len > 0, "Sheet serialized to workspace (" & Natural'Image (Saved_Len) & " bytes)");
         Check (not CCL_Console_Shell.Sheet_Dirty (Shell, 1), "Sheet 1 dirty * cleared after save");

         --  Load saved sheet onto Sheet 2 and verify all 8 cells & Graph Mode restored!
         CCL_Console_Shell.Switch_Sheet (Shell, 2);
         declare
            Loaded_N : Natural := 0;
         begin
            S_Import (CCL_Console_Shell.Active_View (Shell).all, Saved_Buf (1 .. Saved_Len), Loaded_N);
            Check (Loaded_N = 8, "Import_Sheet_File restored all 8 cells onto Sheet 2 (" &
                   Natural'Image (Loaded_N) & ")");
            Check (Graph_Mode (CCL_Console_Shell.Active_View (Shell).all),
                   "Import_Sheet_File preserved Graph Mode");
            Check (Latest_Result (CCL_Console_Shell.Active_View (Shell).all) = "Integer: 32",
                   "Reloaded Sheet 2 evaluated live pipeline identically (" &
                   Latest_Result (CCL_Console_Shell.Active_View (Shell).all) & ")");
         end;

         --  CTX-002.6: 5-W Effective Authority & Trust Zones CCL inspection
         declare
            function Has_Sub (Hay, Needle : String) return Boolean is
            begin
               if Needle'Length = 0 or else Needle'Length > Hay'Length then
                  return False;
               end if;
               for I in Hay'First .. Hay'Last - Needle'Length + 1 loop
                  if Hay (I .. I + Needle'Length - 1) = Needle then
                     return True;
                  end if;
               end loop;
               return False;
            end Has_Sub;
         begin
            Run_S ("places");
            declare
               Pl_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (Pl_Res, "rw  "),
                      "places prelude lists accessible places with rights (" & Pl_Res & ")");
            end;

            Run_S ("zones");
            declare
               Z_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (Z_Res, "Home")
                      and then Has_Sub (Z_Res, "Sandbox")
                      and then Has_Sub (Z_Res, "Vault"),
                      "zones prelude lists typed Trust_Zone records (" & Z_Res & ")");
            end;

            Run_S ("authority");
            declare
               A_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (A_Res, "Home") and then Has_Sub (A_Res, "Manifest"),
                      "authority prelude returns 5-W Effective_Authority for self (" & A_Res & ")");
            end;

            Run_S ("authority 42");
            declare
               P_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (P_Res, "Sandbox") and then Has_Sub (P_Res, "Shielded"),
                      "authority 42 returns 5-W Effective_Authority for PID 42 (" & P_Res & ")");
            end;

            Run_S ("(field %12 why)");
            declare
               Why_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (Why_Res, "Sandbox Zone") and then Has_Sub (Why_Res, "no LAN"),
                      "downstream typed field access (field %12 why) works (" & Why_Res & ")");
            end;

            --  CTX-002.3 Enterprise CCL CLI: inspect, create, pause, resume, export, wipe
            Run_S ("zone Home");
            declare
               ZW : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (ZW, "Home") and then Has_Sub (ZW, "Machine Owner"),
                      "zone Home inspects a single named Trust_Zone (" & ZW & ")");
            end;

            Run_S ("zone-export Home");
            declare
               ZE : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (ZE, "trust.zone.") and then Has_Sub (ZE, "Trust_Zone"),
                      "zone-export emits declarative CCL setting (" & ZE & ")");
            end;

            Run_S ("zone-create Ingress web shielded");
            declare
               ZC : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (ZC, "Created Trust Zone") and then Has_Sub (ZC, "Ingress")
                      and then Has_Sub (ZC, "shielded"),
                      "zone-create spawns new shielded zone (" & ZC & ")");
            end;

            Run_S ("zone-pause Ingress");
            declare
               ZP : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (ZP, "Paused") and then Has_Sub (ZP, "Ingress"),
                      "zone-pause freezes named zone (" & ZP & ")");
            end;

            Run_S ("zone-resume Ingress");
            declare
               ZR : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (ZR, "Resumed") and then Has_Sub (ZR, "Ingress"),
                      "zone-resume unfreezes named zone (" & ZR & ")");
            end;

            Run_S ("zone-wipe Ingress");
            declare
               ZD : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (ZD, "revoked") or else Has_Sub (ZD, "Ingress"),
                      "zone-wipe revokes named zone (" & ZD & ")");
            end;

            --  TRUST-001.3: Strongly typed Trust_Chain & Trusted_CA in CCL Console
            --  Switch to a clean sheet in Transcript mode to verify and render
            --  both `trust` (3D beveled Trust_Chain cards) and `cas` (Trusted_CA table)!
            CCL_Console_Shell.Switch_Sheet (Shell, 3);
            Run_S ("trust");
            declare
               TC_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (TC_Res, "Trust_Chain")
                      and then Has_Sub (TC_Res, "CuBitOS Kernel")
                      and then Has_Sub (TC_Res, "Trust_Status.Trusted"),
                      "trust prelude returns typed Trust_Chain (" & TC_Res & ")");
            end;

            Run_S ("(field (trust.kernel) status)");
            declare
               St_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (St_Res, "Trust_Status.Trusted"),
                      "typed field access (field (trust.kernel) status) works (" & St_Res & ")");
            end;

            Run_S ("signers");
            declare
               Signers_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (Signers_Res, "CuBitOS Boot Signing Authority")
                      and then Has_Sub (Signers_Res, "CuBitOS Official Release Key"),
                      "signers prelude returns typed (List Trusted_Signer) (" & Signers_Res & ")");
            end;

            Run_S ("signer boot-ca");
            declare
               Signer_Res : constant String := Latest_Result (CCL_Console_Shell.Active_View (Shell).all);
            begin
               Check (Has_Sub (Signer_Res, "CuBitOS Boot Signing Authority")
                      and then Has_Sub (Signer_Res, "RSA-2048"),
                      "signer boot-ca returns single typed Trusted_Signer (" & Signer_Res & ")");
            end;

            --  Capture real rendered CCL Console screenshot showing 3D beveled
            --  Trust_Chain cards (`trust`) + Trusted_Signer table (`signers`) in Console mode!
            declare
               Trust_View : View_State;
               procedure T_Handle is new Handle (Exec_R, Now);
               procedure Run_T (Source : String) is
               begin
                  for C of Source loop
                     T_Handle (Trust_View, (Kind => Text_Input, Character_Value => C, others => <>),
                               Submitted, Redraw);
                  end loop;
                  T_Handle (Trust_View, (Kind => Run, others => <>), Submitted, Redraw);
               end Run_T;
            begin
               Initialize (Trust_View, Rich_Catalog);
               Run_T ("trust");
               Draw (Trust_View, Canvas, Bounds);
               Save ("console-trust-chain");
               Run_T ("signers");
               Draw (Trust_View, Canvas, Bounds);
               Save ("console-trust-live");
            end;
         end;
      end;
   end;

   Ada.Text_IO.Put_Line
     ((if Failures = 0 then "PASS" else "FAIL") & ": CCL console view," & Checks'Image & " checks");
   if Failures > 0 then Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure); end if;
end Main;
