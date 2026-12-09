------------------------------------------------------------------------------
--  CuBit Calculator (docs/calculator.md)
--  The platform glue only: the window (Calc_Shells) and the calculator core
--  (userspace/lib/calc) are the units the hosted harness runs
--  (tests/calculator). This translates the desktop's input into shell
--  events and waits once, in CuBit.UI.App.Run (Activity_Wait), for input.
------------------------------------------------------------------------------
with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Keys;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Desktop_Protocol;
with CuBit.Logging;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Calc_Host_Native;
with Calc_Shell;
with Startup;
with CuBit.Monotonic;

procedure Main is
   package Keys renames CuBit.Keys;
   package Shell renames Calc_Shell;

   CODE_POINT_MASK : constant Unsigned_64 := 16#FFFF_FFFF#;
   FIRST_PRINTABLE : constant := 16#20#;
   LAST_PRINTABLE : constant := 16#7E#;

   --  The app's explicit limits (docs/calculator.md, "Limits"): results up
   --  to 32,768 limbs (about 315,000 digits) on Enter; the live preview of
   --  each keystroke within 2,048 limbs, so typing never waits.
   RESULT_LIMBS : constant := 32_768;
   PREVIEW_LIMBS : constant := 2_048;
   APPROXIMATE_DIGITS : constant := 50;
   HISTORY_ENTRIES : constant := 1_000;
   DECIMAL_PLACES : constant := 20;

   Win : CuBit.UI.App.Window;
   UI : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   Host : aliased Calc_Host_Native.Host;
   App : Shell.Shell;
   Opened : Boolean;
   First_Frame : Boolean := True;
   Shown_Count : Natural := 0;
   Size : Shell.Window_Size;
   Shown_Mode : Shell.Calc.Mode_Member := Shell.Calc.Standard;

   function Decimal (Value : Natural) return String is
      Image : constant String := Natural'Image (Value);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Decimal;

   function Letter_Of (Item : Keys.Key) return Character is
     (if Item in Keys.Letter_Key then Keys.Letter_Of (Item)
      elsif Item in Keys.Digit_Key then
        Character'Val (Character'Pos ('0') + (Keys.Key'Pos (Item) - Keys.Key'Pos (Keys.Digit_0)))
      else ' ');

   function Key_Of (Item : Keys.Key) return Shell.Key is
     (case Item is
         when Keys.Enter | Keys.Keypad_Enter => Shell.Enter,
         when Keys.Escape => Shell.Escape,
         when Keys.Backspace => Shell.Backspace,
         when Keys.Delete => Shell.Delete,
         when Keys.Left => Shell.Left,
         when Keys.Right => Shell.Right,
         when Keys.Up => Shell.Up,
         when Keys.Down => Shell.Down,
         when Keys.Home => Shell.Home,
         when Keys.End_Key => Shell.End_Key,
         when Keys.Page_Up => Shell.Page_Up,
         when Keys.Page_Down => Shell.Page_Down,
         when Keys.Tab => Shell.Tab,
         when Keys.F1 => Shell.F1,
         when Keys.F10 => Shell.F10,
         when others => Shell.No_Key);

   --  Visibility: serial markers (tests/headless) follow what the window
   --  shows; nothing in the shell depends on them.
   procedure Report is
      Count : constant Natural := Shell.History_Count (App);
      Mode : constant Shell.Calc.Mode_Member := Shell.Options (App).Mode;
      use type Shell.Calc.Mode_Member;
   begin
      if Mode /= Shown_Mode then
         Shown_Mode := Mode;
         debugPrint ("calculator: mode "
                     & (case Mode is
                           when Shell.Calc.Standard => "STANDARD", when Shell.Calc.Scientific => "SCIENTIFIC",
                           when Shell.Calc.Programmer => "PROGRAMMER") & ASCII.LF);
      end if;
      if Count /= Shown_Count then
         Shown_Count := Count;
         if Count > 0 then
            debugPrint ("calculator: evaluated " & Shell.History_Source (App, 1) & " = "
                        & Shell.History_Result (App, 1) & " entries=" & Decimal (Count) & ASCII.LF);
         end if;
      end if;
   end Report;

   procedure Collect (Dirty : in out Rect) is
      Area : Rect;
   begin
      Shell.Pump (App);
      Shell.Take_Damage (App, Area);
      if not Is_Empty (Area) then
         Dirty := (if Is_Empty (Dirty) then Area else Union_Rect (Dirty, Area));
      end if;
      Report;
   end Collect;

   --  A mode switch: the window takes the new mode's size.
   procedure Follow_Mode (Win : in out CuBit.UI.App.Window) is
      Size : Shell.Window_Size;
      Wanted, Resized : Boolean;
   begin
      Shell.Take_Size_Request (App, Size, Wanted);
      if Wanted then
         CuBit.UI.App.Request_Size (Win, Size.Width, Size.Height, Size.Minimum_Width, Size.Minimum_Height, Resized);
         if not Resized then
            debugPrint ("calculator: the desktop refused the mode's size" & ASCII.LF);
         end if;
      end if;
   end Follow_Mode;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
   begin
      Shell.Render (App, CuBit.UI.App.Canvas (Win, Damage));
      if First_Frame then
         First_Frame := False;
         debugPrint ("calculator: first frame presented" & ASCII.LF);
      end if;
   end Render;

   procedure Handle_Event
     (Win : in out CuBit.UI.App.Window; Event : CuBit.UI.App.Input_Event; Dirty : in out Rect;
      Running : in out Boolean)
   is
      Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
      Shift : constant Boolean := Mods (Keys.Shift);
      Control : constant Boolean := Mods (Keys.Ctrl);
      Alt : constant Boolean := Mods (Keys.Alt);
      Pressed : constant Keys.Key := CuBit.UI.Input.Key_Of (Event);
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
      elsif Event.kind = CuBit.UI.Input.INPUT_CONFIGURE then
         Shell.Set_Bounds (App, CuBit.UI.App.Full_Rect (Win));
         Shell.Handle (App, (Kind => Shell.Resize_Event, others => <>));
      elsif Event.kind in CuBit.UI.Input.INPUT_KEY_DOWN | CuBit.UI.Input.INPUT_KEY_UP
        and then Pressed in Keys.Left_Alt | Keys.Right_Alt
      then
         Shell.Handle (App, (Kind => Shell.Modifier_Event, Alt => Alt, others => <>));
      elsif Event.kind = CuBit.UI.Input.INPUT_KEY_DOWN then
         declare
            K : constant Shell.Key := Key_Of (Pressed);
            Letter : constant Character := Letter_Of (Pressed);
            use type Shell.Key;
         begin
            --  Printable keys without Ctrl or Alt arrive as text events.
            if K /= Shell.No_Key or else ((Control or else Alt) and then Letter /= ' ') then
               Shell.Handle (App, (Kind => Shell.Key_Event, Pressed => K, Typed => Letter,
                                   Control => Control, Shift => Shift, Alt => Alt, others => <>));
            end if;
         end;
      elsif Event.kind = CuBit.UI.Input.INPUT_TEXT then
         declare
            Code : constant Unsigned_64 := Event.payload0 and CODE_POINT_MASK;
         begin
            if not Control and then not Alt and then Code in FIRST_PRINTABLE .. LAST_PRINTABLE then
               Shell.Handle (App, Shell.Text (Character'Val (Natural (Code))));
            end if;
         end;
      elsif Event.kind in CuBit.UI.Input.INPUT_POINTER_DOWN | CuBit.UI.Input.INPUT_POINTER_UP
                          | CuBit.UI.Input.INPUT_POINTER_MOVE
      then
         Shell.Handle
           (App, (Kind => Shell.Pointer_Event,
                  Action => (if Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN then Shell.Press
                             elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_UP then Shell.Release
                             else Shell.Move),
                  X => CuBit.UI.Input.Pointer_X (Event), Y => CuBit.UI.Input.Pointer_Y (Event),
                  Time_Ms => CuBit.Monotonic.Milliseconds, Control => Control, Shift => Shift, Alt => Alt,
                  others => <>));
      elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_WHEEL then
         Shell.Handle (App, (Kind => Shell.Wheel_Event, Steps => CuBit.UI.Input.Pointer_Wheel_Delta (Event),
                             X => CuBit.UI.Input.Pointer_X (Event), Y => CuBit.UI.Input.Pointer_Y (Event),
                             others => <>));
      end if;
      Collect (Dirty);
      Follow_Mode (Win);
      if Shell.Quit_Requested (App) then
         Running := False;
      end if;
   end Handle_Event;

   procedure Run is new CuBit.UI.App.Run
     (UI, Controls, Render => Render, Handle_Event => Handle_Event, Activity_Wait => True);
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("calculator: starting" & ASCII.LF);
   declare
      Announced : Boolean;
      pragma Warnings (Off, Announced);
   begin
      CuBit.Logging.Announce ("calculator: started", Announced, Startup.Logstore);
   end;
   Shell.Initialize
     (App, Host'Unchecked_Access,
      (Result_Budget => (Budget => RESULT_LIMBS, Precision => APPROXIMATE_DIGITS),
       Preview_Budget => (Budget => PREVIEW_LIMBS, Precision => APPROXIMATE_DIGITS),
       History_Capacity => HISTORY_ENTRIES, Places => DECIMAL_PLACES));
   Size := Shell.Size_Of (Shell.Options (App).Mode);
   --  The window opens at the remembered mode's designed size (a compact
   --  tool, not the desktop's default share of the screen).
   declare
      Open_Outcome : CuBit.UI.App.Open_Result;
   begin
      CuBit.UI.App.Open
        (Win, Size.Width, Size.Height,
         CuBit.Desktop_Protocol.Feature_Bits
           ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
             CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Maximizable |
             CuBit.Desktop_Protocol.Closeable | CuBit.Desktop_Protocol.Graceful_Close => True,
             others => False]),
         Open_Outcome, title => "Calculator", protected_frames => True,
         minimum_width => Size.Minimum_Width, minimum_height => Size.Minimum_Height, preferred_size => True);
      Opened := Open_Outcome in CuBit.UI.App.Opened;
   end;
   if Opened then
      Calc_Host_Native.Set_Surface (Host, CuBit.UI.App.Surface_ID (Win));
      Shell.Set_Bounds (App, CuBit.UI.App.Full_Rect (Win));
      debugPrint ("calculator: window ready" & ASCII.LF);
      Run (Win);
      CuBit.UI.App.Close (Win);
   end if;
   debugPrint ("calculator: closed" & ASCII.LF);
end Main;
