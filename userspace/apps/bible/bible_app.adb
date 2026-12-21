with Interfaces;
with CuBit.Desktop_Protocol;
with CuBit.Keys;
with System;
with CuBit.Reading_Faces;
with CuBit.Console_Route;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with Bible_References;
with Bible_Translations;
with Embedded;
with Startup;

package body Bible_App is
   package Keys renames CuBit.Keys;
   use Interfaces;
   use type Views.Key_Name;

   --  A reading window: the desktop cuts it to fit a smaller work area.
   WINDOW_WIDTH  : constant := 1_440;
   WINDOW_HEIGHT : constant := 920;
   MINIMUM_WIDTH : constant := 640;
   MINIMUM_HEIGHT : constant := 360;

   Win : CuBit.UI.App.Window;
   UI : CuBit.UI.State.UI_State;
   Map : CuBit.UI.Controls.Control_Map;
   View : aliased Views.View_State;
   Name : constant String := "bible";
   Reported : Bible_References.Passage := ((Bible_References.Reference'(others => <>)),
                                           (Bible_References.Reference'(others => <>)));
   Reported_Which : Bible_Translations.Translation := Bible_Translations.DEFAULT;
   Reported_Face : CuBit.Reading_Faces.Face_Count := 0;

   procedure Render (Win : in out CuBit.UI.App.Window; Damage : Rect) is
   begin
      Views.Render (View, CuBit.UI.App.Canvas (Win, Damage), CuBit.UI.App.Full_Rect (Win), UI, Map);
   end Render;

   --  One line per passage opened, the headless test's marker.
   procedure Report is
      use type Bible_References.Passage;
      use type Views.Page_Mode;
      use type Bible_Translations.Translation;
   begin
      if Views.Mode (View) = Views.Reading and then
        (Views.Shown (View) /= Reported or else Views.Current_Translation (View) /= Reported_Which
         or else CuBit.Reading_Faces.Chosen /= Reported_Face)
      then
         Reported_Face := CuBit.Reading_Faces.Chosen;
         Reported := Views.Shown (View);
         Reported_Which := Views.Current_Translation (View);
         debugPrint (Name & ": showing " & Views.Heading (View) & " (" &
                     Bible_Translations.Abbreviation (Views.Current_Translation (View)) & ", " & Views.Face_Name & ")" &
                     ASCII.LF);
      end if;
   end Report;

   procedure Handle_Event
     (Win : in out CuBit.UI.App.Window; Event : CuBit.UI.App.Input_Event; Dirty : in out Rect;
      Running : in out Boolean)
   is
      Redraw : Boolean := False;
      Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
      Shift : constant Boolean := Mods (Keys.Shift);
      Control : constant Boolean := Mods (Keys.Ctrl);
      Alt : constant Boolean := Mods (Keys.Alt);
      function Key_Of (Item : Keys.Key) return Views.Key_Name is
        (case Item is
            when Keys.Escape => Views.Escape,
            when Keys.Enter | Keys.Keypad_Enter => Views.Enter,
            when Keys.Backspace => Views.Backspace,
            when Keys.Tab => Views.Tab,
            when Keys.Left => Views.Left,
            when Keys.Right => Views.Right,
            when Keys.Delete => Views.Delete,
            when Keys.Up => Views.Up,
            when Keys.Down => Views.Down,
            when Keys.Page_Up => Views.Page_Up,
            when Keys.Page_Down => Views.Page_Down,
            when Keys.Home => Views.Home,
            when Keys.End_Key => Views.End_Key,
            when Keys.F4 => Views.Translations_Key,
            when Keys.F8 => Views.Next_Face_Key,
            when Keys.F9 => Views.Red_Letters_Key,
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
         Send ((Kind => Views.Pointer_Event,
                Action => (if Event.kind = CuBit.UI.Input.INPUT_POINTER_DOWN then CuBit.UI.Controls.Pointer_Press
                           elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_UP then CuBit.UI.Controls.Pointer_Release
                           else CuBit.UI.Controls.Pointer_Move),
                X => CuBit.UI.Input.Pointer_X (Event), Y => CuBit.UI.Input.Pointer_Y (Event), others => <>));
      elsif Event.kind = CuBit.UI.Input.INPUT_POINTER_WHEEL then
         Send ((Kind => Views.Wheel, Steps => CuBit.UI.Input.Pointer_Wheel_Delta (Event), others => <>));
      end if;
      if Redraw then
         Dirty := CuBit.UI.App.Full_Rect (Win);
         Report;
      end if;
   end Handle_Event;

   procedure Run_UI is new CuBit.UI.App.Run
     (UI, Map, Render => Render, Handle_Event => Handle_Event, Activity_Wait => True);

   procedure Offer (Face : String; Bytes : System.Address; Length : Natural) is
      Index : CuBit.Reading_Faces.Face_Index;
      Status : CuBit.Reading_Faces.Offer_Status;
      use type CuBit.Reading_Faces.Offer_Status;
   begin
      CuBit.Reading_Faces.Offer (Face, Bytes, Length, Index, Status);
      if Status /= CuBit.Reading_Faces.Offered then
         debugPrint (Name & ": the reading face " & Face & " was not offered (" & Status'Image & ")" & ASCII.LF);
      end if;
   end Offer;

   procedure Run is
      Opened, Announced : Boolean;
   begin
      CuBit.Console_Route.Route_To (Startup.Logstore);
      debugPrint (Name & ": starting" & ASCII.LF);
      CuBit.Logging.Announce (Name & ": started", Announced, Startup.Logstore);
      --  The reading faces, Literata first (the default): the embedded
      --  blobs, offered for the process (the font store, UI-034, later).
      Offer ("Literata", Embedded.Literata'Address, Embedded.Literata_Bytes);
      Offer ("Source Serif 4", Embedded.Source_Serif_4'Address, Embedded.Source_Serif_4_Bytes);
      Offer ("EB Garamond", Embedded.Eb_Garamond'Address, Embedded.Eb_Garamond_Bytes);
      Views.Initialize (View);
      debugPrint (Name & ": " & Bible_Translations.Abbreviation (Views.Current_Translation (View)) & " " &
                  Views.Status_Text (View) & ", read" & Bible_Loading.Last_Bytes'Image & " bytes in" &
                  Bible_Loading.Last_Milliseconds'Image & " ms" & ASCII.LF);
      declare
         Open_Outcome : CuBit.UI.App.Open_Result;
      begin
         CuBit.UI.App.Open (Win, WINDOW_WIDTH, WINDOW_HEIGHT,
           CuBit.Desktop_Protocol.Feature_Bits
             ([CuBit.Desktop_Protocol.Decorated | CuBit.Desktop_Protocol.Resizable |
               CuBit.Desktop_Protocol.Minimizable | CuBit.Desktop_Protocol.Maximizable |
               CuBit.Desktop_Protocol.Closeable | CuBit.Desktop_Protocol.Graceful_Close => True,
               others => False]),
           Open_Outcome, title => "Bible", protected_frames => True,
           minimum_width => MINIMUM_WIDTH, minimum_height => MINIMUM_HEIGHT);
         Opened := Open_Outcome in CuBit.UI.App.Opened;
      end;
      if Opened then
         Views.Handle (View, (Kind => Views.Resize, X => CuBit.UI.App.Width (Win),
                              Y => CuBit.UI.App.Height (Win), others => <>), Map, Opened);
         debugPrint (Name & ": window ready" & ASCII.LF);
         Report;
         Run_UI (Win);
         CuBit.UI.App.Close (Win);
      end if;
   end Run;
end Bible_App;
