--  The Dictionary and Thesaurus apps' view, hosted (docs/lexicon.md): the
--  image answered in process by Lexicon_Answers, keys and clicks in, state
--  and frames out. Clicks go through the toolkit's retained dispatch first,
--  as CuBit.UI.App.Run does on CuBit. Linux only: natively the view asks
--  lexicon.svc through Lexicon_Client.
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Environment_Variables;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.UI;
with CuBit.UI.Accessibility;
with CuBit.UI.State;
with CuBit.UI.Test_Audit;
with Dictionary_Views;
with Lexicon_Answers;
with Lexicon_Images;
with Lexicon_Support;
with Lexicon_Wire;

procedure Dictionary_App_Tests is
   use type Ada.Streams.Stream_Element_Offset;
   use type Lexicon_Images.Open_Status;
   Path : constant String :=
     (if Ada.Environment_Variables.Exists ("LEXICON_IMAGE")
      then Ada.Environment_Variables.Value ("LEXICON_IMAGE") else "../lexicon/build/english.lexicon");
   Image_Data : constant Lexicon_Support.Image_Access := Lexicon_Support.Load (Path);
   Layout : Lexicon_Images.Layout;
   Opened : Lexicon_Images.Open_Status;
   Asks : Natural := 0;

   PAGE : constant := 4_084;
   procedure Ask
     (Op : Lexicon_Answers.Operation; Text : String; Resume : Unsigned_32;
      Suggestions : Lexicon_Answers.Suggestion_Count; Into : out Lexicon_Wire.Answer_Bytes;
      Used : out Natural; Available : out Boolean) is
   begin
      Asks := Asks + 1;
      Available := Opened = Lexicon_Images.Opened;
      if Available then
         Lexicon_Answers.Answer (Image_Data.all, Layout, Op, Text, Resume, Suggestions, Into, Used);
      else
         Into := [others => 0];
         Used := 0;
      end if;
   end Ask;
   package Views is new Dictionary_Views (Ask, PAGE);
   use Views;
   use type Controls.Pointer_Action;

   WIDTH         : constant := 980;
   HEIGHT        : constant := 680;
   NARROW_WIDTH  : constant := 520;
   NARROW_HEIGHT : constant := 420;

   type Pixels is array (0 .. WIDTH * HEIGHT - 1) of Unsigned_32;
   type Pixels_Access is access Pixels;
   Image : constant Pixels_Access := new Pixels'(others => 0);

   type View_Access is access View_State;
   State : constant View_Access := new View_State;
   type UI_Access is access CuBit.UI.State.UI_State;
   UI : constant UI_Access := new CuBit.UI.State.UI_State;
   type Map_Access is access Controls.Control_Map;
   Map : constant Map_Access := new Controls.Control_Map;
   A11y : constant Controls.Accessibility_Sink := new CuBit.UI.Accessibility.Snapshot;

   Cur_W : Natural := WIDTH;
   Cur_H : Natural := HEIGHT;
   Checks, Failures : Natural := 0;
   Redraw : Boolean;

   function Trimmed (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trimmed;

   function Active_Canvas return CuBit.UI.Canvas is
     ((addr => Image.all'Address, width => Cur_W, height => Cur_H, pitch => Cur_W * 4,
       clipEnabled => False, clip => (others => 0), others => <>));

   function Active_Bounds return CuBit.UI.Rect is
     ((0, 0, Cur_W, Cur_H));

   procedure Check (Condition : Boolean; Label : String) is
   begin
      Checks := Checks + 1;
      if not Condition then
         Failures := Failures + 1;
         Ada.Text_IO.Put_Line ("FAIL: " & Label);
      end if;
   end Check;

   procedure Frame is
   begin
      CuBit.UI.Reset_Truncation_Audit (Enable => True);
      Render (State.all, Active_Canvas, Active_Bounds, UI.all, Map.all);
   end Frame;

   procedure Resize_To (W, H : Positive) is
   begin
      Cur_W := W;
      Cur_H := H;
      Handle (State.all, (Kind => Resize, X => W, Y => H, others => <>), Map.all, Redraw);
      Frame;
   end Resize_To;

   procedure Audit_Current (Label : String) is
      Res : CuBit.UI.Test_Audit.Layout_Audit_Result;
   begin
      Frame;
      Res := Views.Audit_Layout (State.all, Map.all, A11y.all, Check_Truncations => True);
      Check (CuBit.UI.Test_Audit.Healthy (Res),
             Label & " (" & CuBit.UI.Test_Audit.Layout_Audit_Summary (Res) & ")");
   end Audit_Current;

   procedure Key (Name : Key_Name; Alt : Boolean := False) is
   begin
      Handle (State.all, (Kind => Key_Event, Key => Name, Alt => Alt, others => <>), Map.all, Redraw);
      Frame;
   end Key;

   procedure Type_Text (Text : String) is
   begin
      for C of Text loop
         Handle (State.all, (Kind => Text_Event, Character_Value => C, others => <>), Map.all, Redraw);
         Frame;
      end loop;
   end Type_Text;

   procedure Pointer_At (X, Y : Natural; Action : Controls.Pointer_Action) is
      Target : constant Controls.Control_ID := Controls.Hit (Map.all, X, Y);
      Visual, Dispatched : Boolean;
   begin
      CuBit.UI.State.Set_Pointer (UI.all, X, Y, down => Action = Controls.Pointer_Press);
      Controls.Dispatch_Pointer (Map.all, Target, Action, X, Y, Visual, Dispatched);
      Handle (State.all, (Kind => Pointer_Event, Action => Action, X => X, Y => Y, others => <>), Map.all, Redraw);
   end Pointer_At;

   procedure Click_At (X, Y : Natural) is
   begin
      Frame;
      Pointer_At (X, Y, Controls.Pointer_Move);
      Pointer_At (X, Y, Controls.Pointer_Press);
      Frame;
      Pointer_At (X, Y, Controls.Pointer_Release);
      Frame;
   end Click_At;

   procedure Click (Target : Controls.Control_ID) is
      Box : CuBit.UI.Rect;
   begin
      Frame;
      Box := Controls.Bounds (Map.all, Target);
      Check (Box.w > 0, "control" & Target'Image & " is on screen");
      Click_At (Box.x + Box.w / 2, Box.y + Box.h / 2);
   end Click;

   procedure Click_Link (Index : Positive) is
      Box : constant CuBit.UI.Rect := Link_Area (State.all, Index);
   begin
      Check (Box.w > 0, "link" & Index'Image & " is on screen");
      Click_At (Box.x + 2, Box.y + Box.h / 2);
   end Click_Link;

   function Link_Index (Text : String) return Natural is
   begin
      for Idx in 1 .. Links (State.all) loop
         if Link_Text (State.all, Idx) = Text and then Link_Area (State.all, Idx).w > 0 then
            return Idx;
         end if;
      end loop;
      return 0;
   end Link_Index;

   procedure Save (Name : String) is
      use Ada.Streams.Stream_IO;
      File   : File_Type;
      W      : constant Natural := Cur_W;
      H      : constant Natural := Cur_H;
      Header : constant String :=
        "P6" & ASCII.LF & Trimmed (W) & " " & Trimmed (H) & ASCII.LF & "255" & ASCII.LF;
      Row_Bytes : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (W * 3));
   begin
      Frame;
      Create (File, Out_File, "build/" & Name & ".ppm");
      for C of Header loop
         Ada.Streams.Stream_Element_Array'Write
           (Stream (File), [1 => Ada.Streams.Stream_Element (Character'Pos (C))]);
      end loop;
      for Y in 0 .. H - 1 loop
         for X in 0 .. W - 1 loop
            declare
               P    : constant Unsigned_32 := Image (Y * W + X);
               Base : constant Ada.Streams.Stream_Element_Offset := Ada.Streams.Stream_Element_Offset (X * 3);
            begin
               Row_Bytes (Base + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
               Row_Bytes (Base + 2) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
               Row_Bytes (Base + 3) := Ada.Streams.Stream_Element (P and 16#FF#);
            end;
         end loop;
         Write (File, Row_Bytes);
      end loop;
      Close (File);
   end Save;

   procedure Clear_Field is
   begin
      Key (Escape);
   end Clear_Field;
begin
   Controls.Attach_Accessibility (Map.all, A11y);
   CuBit.UI.Set_Theme (CuBit.UI.CuBit_Alloy);

   Lexicon_Images.Open (Image_Data.all, Layout, Opened);
   Check (Opened = Lexicon_Images.Opened, "image opens");
   Initialize (State.all, Dictionary_Mode);
   Resize_To (WIDTH, HEIGHT);
   Check (Status (State.all) = Idle and then Links (State.all) = 4, "an empty page offers sample words");
   Audit_Current ("light default welcome");
   Save ("dictionary-welcome");

   --  Typing looks up as you type; Enter records it for Back.
   Type_Text ("cataract");
   Check (Status (State.all) = Found and then Headword (State.all) = "cataract" and then Senses (State.all) = 2,
          "cataract: an entry with 2 senses");
   Key (Enter);
   Audit_Current ("light default cataract");
   Save ("dictionary-cataract");

   Clear_Field;
   Type_Text ("wharf");
   Key (Enter);
   Check (Senses (State.all) = 6, "wharf: 6 senses, got" & Senses (State.all)'Image);
   Check (Link_Index ("pier") > 0, "wharf: pier is a link");
   Audit_Current ("light default wharf");
   Save ("dictionary-wharf");

   --  A synonym is a link: it looks the word up, and Back returns.
   Click_Link (Link_Index ("pier"));
   Check (Query (State.all) = "pier" and then Status (State.all) = Found, "clicking pier looks it up");
   Check (Can_Go_Back (State.all), "Back is possible after a link");
   Click (BACK_ID);
   Check (Query (State.all) = "wharf", "Back returns to wharf: " & Query (State.all));
   Click (FORWARD_ID);
   Check (Query (State.all) = "pier", "Forward returns to pier: " & Query (State.all));
   Key (Left, Alt => True);
   Check (Query (State.all) = "wharf", "Alt+Left is Back");

   --  The thesaurus mode: the same word, its synonym groups.
   Click (THESAURUS_ID);
   Check (Current_Mode (State.all) = Thesaurus_Mode and then Status (State.all) = Found, "thesaurus mode");
   Check (Link_Index ("platform") > 0, "thesaurus wharf: broader platform");
   Audit_Current ("light default thesaurus wharf");
   Save ("thesaurus-wharf");

   --  Clear button in toolbar clears the search field.
   Click (CLEAR_ID);
   Check (Status (State.all) = Idle and then Query (State.all) = "", "Clear button resets search");
   Type_Text ("accipitrine");
   Save ("thesaurus-accipitrine");
   Check (Status (State.all) = Found, "thesaurus accipitrine");
   Key (Tab);
   Check (Current_Mode (State.all) = Dictionary_Mode, "Tab switches back to the dictionary");

   --  An unknown word: near spellings, each a link.
   Clear_Field;
   Type_Text ("recieve");
   Check (Status (State.all) = Not_Found and then Link_Index ("receive") > 0, "recieve: did you mean receive");
   Audit_Current ("light default not-found");
   Save ("dictionary-not-found");
   Click_Link (Link_Index ("receive"));
   Check (Query (State.all) = "receive" and then Status (State.all) = Found, "the suggestion looks receive up");

   --  Contextual help (more-info) bubble opens modal, audits clean, and closes on Esc.
   Click (HELP_ID);
   Check (Help_Open (State.all), "more-info bubble opens help modal");
   Audit_Current ("light default help modal");
   Save ("dictionary-help-modal");
   Key (Escape);
   Check (not Help_Open (State.all), "Escape closes help modal");

   --  A long entry scrolls.
   Clear_Field;
   Type_Text ("break");
   Check (Senses (State.all) = 75, "break: 75 senses");
   Handle (State.all, (Kind => Wheel, Steps => -10, others => <>), Map.all, Redraw);
   Audit_Current ("light default break scrolled");
   Save ("dictionary-break-scrolled");

   --  Inflections: the base forms' entries.
   Clear_Field;
   Type_Text ("geese");
   Check (Headword (State.all) = "goose", "geese shows goose");

   --  HIG quality gate: Dark theme (default & narrow) + Light theme (narrow).
   Clear_Field;
   Type_Text ("wharf");
   Key (Enter);

   CuBit.UI.Set_Theme (CuBit.UI.CuBit_Alloy_Dark);
   Resize_To (WIDTH, HEIGHT);
   Audit_Current ("dark default wharf");
   Save ("dictionary-wharf-dark");

   Resize_To (NARROW_WIDTH, NARROW_HEIGHT);
   Audit_Current ("dark narrow wharf");

   Clear_Field;
   Audit_Current ("dark narrow welcome");
   Type_Text ("recieve");
   Audit_Current ("dark narrow not-found");

   CuBit.UI.Set_Theme (CuBit.UI.CuBit_Alloy);
   Clear_Field;
   Audit_Current ("light narrow welcome");
   Type_Text ("wharf");
   Key (Enter);
   Audit_Current ("light narrow wharf");
   Save ("dictionary-wharf-narrow");
   Clear_Field;
   Type_Text ("recieve");
   Audit_Current ("light narrow not-found");

   Controls.Attach_Accessibility (Map.all, null);
   Ada.Text_IO.Put_Line ("dictionary app tests:" & Checks'Image & " checks," & Failures'Image & " failures," &
                         Asks'Image & " pages asked");
   if Failures > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Dictionary_App_Tests;
