pragma Ada_2022;
with CuBit.Console_Route;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Lexicon_Client;
with Startup;

package body Dictionary_App is
   package Keys renames CuBit.Keys;
   use Interfaces;
   use type Lexicon_Client.Ask_Status;
   use type Views.Key_Name;

   WINDOW_WIDTH   : constant := 900;
   WINDOW_HEIGHT  : constant := 660;
   MINIMUM_WIDTH  : constant := 520;
   MINIMUM_HEIGHT : constant := 320;

   procedure Ask
     (Op : Lexicon_Answers.Operation; Text : String; Resume : Unsigned_32;
      Suggestions : Lexicon_Answers.Suggestion_Count; Into : out Lexicon_Wire.Answer_Bytes;
      Used : out Natural; Available : out Boolean)
   is
      Page   : Lexicon_Channel.Page;
      Status : Lexicon_Client.Ask_Status;
   begin
      Lexicon_Client.Ask (Startup.Lexicon, Op, Text, Resume, Suggestions, Page, Used, Status);
      Available := Status = Lexicon_Client.Answered;
      Into := [others => 0];
      if Available then
         Into (Into'First .. Into'First + Used - 1) := Page (0 .. Used - 1);
      else
         Used := 0;
      end if;
   end Ask;

   Win  : CuBit.UI.App.Window;
   UI   : CuBit.UI.State.UI_State;
   Map  : CuBit.UI.Controls.Control_Map;
   View : Views.View_State;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
   begin
      Views.Render (View, CuBit.UI.App.Canvas (Win, Damage), CuBit.UI.App.Full_Rect (Win), UI, Map);
   end Render;

   procedure Handle_Event
     (Win : in out CuBit.UI.App.Window; Event : CuBit.UI.App.Input_Event; Dirty : in out Rect;
      Running : in out Boolean)
   is
      Redraw  : Boolean := False;
      Tip_Dmg : Rect := (others => 0);
      Mods    : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
      Shift   : constant Boolean := Mods (Keys.Shift);
      Control : constant Boolean := Mods (Keys.Ctrl);
      Alt     : constant Boolean := Mods (Keys.Alt);
      function Key_Of (Item : Keys.Key) return Views.Key_Name is
        (case Item is
            when Keys.Escape => Views.Escape,
            when Keys.Enter | Keys.Keypad_Enter => Views.Enter,
            when Keys.Backspace => Views.Backspace,
            when Keys.Tab => Views.Tab,
            when Keys.Space => Views.Space,
            when Keys.Left => Views.Left,
            when Keys.Right => Views.Right,
            when Keys.Delete => Views.Delete,
            when Keys.Up => Views.Up,
            when Keys.Down => Views.Down,
            when Keys.Page_Up => Views.Page_Up,
            when Keys.Page_Down => Views.Page_Down,
            when Keys.Home => Views.Home,
            when Keys.End_Key => Views.End_Key,
            when others => Views.No_Key);
      procedure Send (Item : Views.Event) is
      begin
         Views.Handle (View, Item, Map, Redraw);
      end Send;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
      elsif Event.kind = CuBit.UI.Input.INPUT_CONFIGURE then
         Send ((Kind => Views.Resize, X => CuBit.UI.App.Width (Win), Y => CuBit.UI.App.Height (Win), others => <>));
      elsif Event.kind = CuBit.UI.Input.INPUT_KEY_DOWN then
         declare
            K : constant Views.Key_Name := Key_Of (CuBit.UI.Input.Key_Of (Event));
         begin
            if K /= Views.No_Key then
               Send ((Kind => Views.Key_Event, Key => K, Shift => Shift, Control => Control,
                      Alt => Alt, others => <>));
            end if;
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_TEXT then
         if (Event.payload0 and 16#FFFF_FFFF#) in 32 .. 126 then
            Send ((Kind => Views.Text_Event, Character_Value => Character'Val (Event.payload0 and 16#FF#),
                   others => <>));
         end if;
      elsif Event.kind in CuBit.UI.Input.INPUT_POINTER_DOWN | CuBit.UI.Input.INPUT_POINTER_UP |
                          CuBit.UI.Input.INPUT_POINTER_MOVE
      then
         declare
            PX : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            PY : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
         begin
            if Event.kind = CuBit.UI.Input.INPUT_POINTER_MOVE then
               Views.Pointer_Moved (View, Map, PX, PY, CuBit.Monotonic.Milliseconds, Tip_Dmg);
            end if;
            Send ((Kind => Views.Pointer_Event,
                   Action => (if Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN then CuBit.UI.Controls.Pointer_Press
                              elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_UP then CuBit.UI.Controls.Pointer_Release
                              else CuBit.UI.Controls.Pointer_Move),
                   X => PX, Y => PY, others => <>));
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_WHEEL then
         Send ((Kind => Views.Wheel, Steps => CuBit.UI.Input.Pointer_Wheel_Delta (Event), others => <>));
      end if;
      if Redraw or else not Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
     (Views.Next_Tooltip_Deadline (View));

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      Tip_Dmg : Rect;
   begin
      Views.Tick_Tooltip (View, CuBit.Monotonic.Milliseconds, Tip_Dmg);
      if not Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI,
      controls      => Map,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   procedure Run is
      Opened, Announced : Boolean;
      Name : constant String := "dictionary";
   begin
      CuBit.Console_Route.Route_To (Startup.Logstore);
      debugPrint (Name & ": starting" & ASCII.LF);
      CuBit.Logging.Announce (Name & ": started", Announced, Startup.Logstore);
      Views.Initialize (View, Views.Dictionary_Mode);
      declare
         Open_Outcome : CuBit.UI.App.Open_Result;
      begin
         CuBit.UI.App.Open (Win, WINDOW_WIDTH, WINDOW_HEIGHT,
           CuBit.Desktop_Protocol.Feature_Bits
             ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
               CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Maximizable |
               CuBit.Desktop_Protocol.Closeable | CuBit.Desktop_Protocol.Graceful_Close => True,
               others => False]),
           Open_Outcome, title => "Dictionary", protected_frames => True,
           minimum_width => MINIMUM_WIDTH, minimum_height => MINIMUM_HEIGHT);
         Opened := Open_Outcome in CuBit.UI.App.Opened;
      end;
      if Opened then
         Views.Handle (View, (Kind => Views.Resize, X => CuBit.UI.App.Width (Win),
                              Y => CuBit.UI.App.Height (Win), others => <>), Map, Opened);
         debugPrint (Name & ": window ready" & ASCII.LF);
         Run_UI (Win);
         CuBit.UI.App.Close (Win);
      end if;
   end Run;
end Dictionary_App;
