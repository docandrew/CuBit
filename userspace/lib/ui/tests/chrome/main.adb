pragma Ada_2022;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with System;
with Client_Text_Fold; use Client_Text_Fold;
with CuBit.UI.Busy_Bars;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.Keys;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.Editor;
with CuBit.UI.Icons;
with CuBit.UI.Tab_Strips;
with Client_Input_Provenance;
with Client_Text_Encoding;
with Compositor_Pacing;
with Display_Timing_Publication;
with Display_Timing_C;
with Interfaces.C;

--  Linux-hosted checks for Client_Text_Fold and CuBit.UI.Busy_Bars
--  (assertions enabled): folding against a table of cases, its bounds on
--  every byte pair and random byte strings, and the busy segment staying
--  inside its strip at every time and width.
procedure Main is
   Checks : Natural := 0;
   --  UTF-8 test text, each the RFC 3629 encoding of the named code point.
   function U (A, B : Natural) return String is (Character'Val (A) & Character'Val (B));
   function U (A, B, C : Natural) return String is (Character'Val (A) & Character'Val (B) & Character'Val (C));
   E_ACUTE : constant String := U (16#C3#, 16#A9#);                --  U+00E9
   E_DIAERESIS : constant String := U (16#C3#, 16#AB#);            --  U+00EB
   I_DIAERESIS : constant String := U (16#C3#, 16#AF#);            --  U+00EF
   O_ACUTE : constant String := U (16#C3#, 16#B3#);                --  U+00F3
   L_STROKE : constant String := U (16#C5#, 16#81#);               --  U+0141
   Z_ACUTE : constant String := U (16#C5#, 16#BA#);                --  U+017A
   SOFT_HYPHEN_CODE : constant := 16#AD#;
   SOFT_HYPHEN : constant String := U (16#C2#, 16#AD#);            --  U+00AD
   LEFT_QUOTE : constant String := U (16#E2#, 16#80#, 16#9C#);     --  U+201C
   RIGHT_QUOTE : constant String := U (16#E2#, 16#80#, 16#9D#);    --  U+201D
   EM_DASH : constant String := U (16#E2#, 16#80#, 16#94#);        --  U+2014
   ELLIPSIS_MARK : constant String := U (16#E2#, 16#80#, 16#A6#);  --  U+2026
   EURO : constant String := U (16#E2#, 16#82#, 16#AC#);           --  U+20AC

   procedure Expect (Input, Wanted : String) is
      Got : constant String := Fold (Input);
   begin
      if Got /= Wanted then
         Ada.Text_IO.Put_Line ("FAIL: fold of """ & Input & """ is """ & Got & """, wanted """ & Wanted & """");
         raise Program_Error;
      end if;
      Checks := Checks + 1;
   end Expect;

   function U (Code : Natural) return String is
     (if Code < 16#80# then [Character'Val (Code)]
      elsif Code < 16#800# then
        [Character'Val (16#C0# + Code / 64), Character'Val (16#80# + Code mod 64)]
      elsif Code < 16#1_0000# then
        [Character'Val (16#E0# + Code / 4096), Character'Val (16#80# + (Code / 64) mod 64),
         Character'Val (16#80# + Code mod 64)]
      else
        [Character'Val (16#F0# + Code / 262_144), Character'Val (16#80# + (Code / 4096) mod 64),
         Character'Val (16#80# + (Code / 64) mod 64), Character'Val (16#80# + Code mod 64)]);

   procedure Check_Bounds (Input : String) is
      Got : constant String := Fold (Input);
   begin
      pragma Assert (Got'Length <= Input'Length);
      pragma Assert (Is_Plain (Got));
      Checks := Checks + 1;
   end Check_Bounds;

   Seed : Unsigned_64 := 16#2545_F491_4F6C_DD1D#;
   function Next_Byte return Character is
   begin
      Seed := Seed xor Shift_Left (Seed, 13);
      Seed := Seed xor Shift_Right (Seed, 7);
      Seed := Seed xor Shift_Left (Seed, 17);
      return Character'Val (Natural (Seed mod 256));
   end Next_Byte;
   RANDOM_STRINGS : constant := 20_000;
   RANDOM_LENGTH : constant := 24;
begin
   --  Plain text stays as it is.
   Expect ("", "");
   Expect ("Wikipedia, the free encyclopedia", "Wikipedia, the free encyclopedia");
   --  Typographic punctuation.
   Expect ("GitHub " & U (16#00B7#) & " Change is constant", "GitHub . Change is constant");
   Expect ("A " & U (16#2014#) & " B " & U (16#2013#) & " C", "A - B - C");
   Expect (U (16#201C#) & "quoted" & U (16#201D#) & " it" & U (16#2019#) & "s", """quoted"" it's");
   Expect ("Wait" & U (16#2026#), "Wait...");
   Expect ("x" & U (16#2122#), "xTM");
   --  Spaces and invisible joiners.
   Expect ("a" & U (16#00A0#) & "b" & U (16#200B#) & "c", "a bc");
   --  Latin letters with marks.
   Expect ("Caf" & U (16#E9#) & " na" & U (16#EF#) & "ve", "Cafe naive");
   Expect ("Stra" & U (16#DF#) & "e", "Strasse");
   Expect (U (16#141#) & U (16#F3#) & "d" & U (16#17A#), "Lodz");
   Expect ("e" & U (16#0301#), "e");
   --  What the faces cannot show stays visible as '?', one per character.
   Expect (U (16#4E2D#) & U (16#6587#), "??");
   Expect ("smile " & U (16#1F600#), "smile ?");
   --  Not well-formed: each bad byte is one '?'.
   Expect ([Character'Val (16#FF#)], "?");
   Expect ([Character'Val (16#C3#)], "?");
   Expect ([Character'Val (16#E2#), Character'Val (16#80#)], "??");
   Expect ([Character'Val (16#C0#), Character'Val (16#AF#)], "??");          --  overlong
   Expect ([Character'Val (16#ED#), Character'Val (16#A0#), Character'Val (16#80#)], "???");  --  surrogate
   --  Controls keep a label on one line.
   Expect ("a" & ASCII.LF & "b" & ASCII.HT & "c", "a b c");
   --  Every pair of bytes, and random strings: never longer, always plain.
   for A in Character loop
      for B in Character loop
         Check_Bounds ([A, B]);
      end loop;
   end loop;
   for N in 1 .. RANDOM_STRINGS loop
      declare
         S : String (1 .. 1 + N mod RANDOM_LENGTH);
      begin
         for C of S loop
            C := Next_Byte;
         end loop;
         Check_Bounds (S);
      end;
   end loop;

   --  The busy segment: inside the strip at every phase and width.
   for Width in 0 .. 400 loop
      for Time in 0 .. CuBit.UI.Busy_Bars.PERIOD_MS + 10 loop
         declare
            First, Length : Natural;
         begin
            CuBit.UI.Busy_Bars.Segment (Width, Unsigned_64 (Time), First, Length);
            pragma Assert (First <= Width and then Length <= Width - First);
         end;
      end loop;
      Checks := Checks + 1;
   end loop;
   --  It sweeps: across a period it starts at the left and reaches the right.
   declare
      First, Length : Natural;
      WIDTH : constant := 400;
   begin
      CuBit.UI.Busy_Bars.Segment (WIDTH, 0, First, Length);
      pragma Assert (First = 0 and then Length = 0);
      CuBit.UI.Busy_Bars.Segment (WIDTH, CuBit.UI.Busy_Bars.PERIOD_MS / 2, First, Length);
      pragma Assert (Length = WIDTH / CuBit.UI.Busy_Bars.SEGMENT_DIVISOR);
      CuBit.UI.Busy_Bars.Segment (WIDTH, CuBit.UI.Busy_Bars.PERIOD_MS - 1, First, Length);
      pragma Assert (First + Length = WIDTH or else Length = 0);
      Checks := Checks + 3;
   end;
   --  The display timing publication: a sample round-trips; a reader
   --  never takes one mid-write; Fire_At lands Desktop's lead, the
   --  reader's cost and the margin before the next latch, or now.
   declare
      package DTP renames Display_Timing_Publication;
      use type DTP.Sample, DTP.Word, Interfaces.C.int;
      P : aliased DTP.Page;
      S : DTP.Sample;
      Found : Boolean;
      PERIOD : constant := 16_667;
      LEAD : constant := 3_000;
      COST : constant := 2_000;
      LATCH : constant := 1_000_000;
      T : Display_Timing_C.Timing;
   begin
      DTP.Read (P, 0, S, Found);
      pragma Assert (not Found);  --  not Desktop's page yet
      DTP.Initialize (P);
      DTP.Read (P, 1, S, Found);
      pragma Assert (Found and then S = DTP.No_Sample);
      DTP.Publish (P, 1, (Latch_Us => LATCH, Period_Us => PERIOD, Lead_Us => LEAD));
      DTP.Read (P, 1, S, Found);
      pragma Assert (Found and then S = (LATCH, PERIOD, LEAD));
      DTP.Read (P, 0, S, Found);
      pragma Assert (Found and then S = DTP.No_Sample);
      --  Mid-write (odd sequence): no sample.
      P.Slots (1).Sequence := P.Slots (1).Sequence + 1;
      DTP.Read (P, 1, S, Found);
      pragma Assert (not Found);
      P.Slots (1).Sequence := P.Slots (1).Sequence + 1;
      --  A frame pending a quarter period after the latch starts at the
      --  next latch less the lead, the cost and the margin.
      pragma Assert (DTP.Fire_At ((LATCH, PERIOD, LEAD), LATCH + PERIOD / 4, COST)
                     = LATCH + PERIOD - LEAD - COST - Compositor_Pacing.Margin_Us);
      --  Too close to that: at once.
      pragma Assert (DTP.Fire_At ((LATCH, PERIOD, LEAD), LATCH + PERIOD - 1_000, COST) = LATCH + PERIOD - 1_000);
      --  A stale grid (older than Stale_Periods refreshes) or none: at once.
      pragma Assert (DTP.Fire_At ((LATCH, PERIOD, LEAD), LATCH + 10 * PERIOD, COST) = LATCH + 10 * PERIOD);
      pragma Assert (DTP.Fire_At (DTP.No_Sample, 5_000, COST) = 5_000);
      --  Through the C interface, as the browser's Compositor reads it.
      pragma Assert (Display_Timing_C.Fire_At (P'Address, 1, LATCH + PERIOD / 4, COST, T) = 1);
      pragma Assert (T.Fire_Us = LATCH + PERIOD - LEAD - COST - Compositor_Pacing.Margin_Us
                     and then T.Period_Us = PERIOD);
      --  No such display, or no page: no timing (the caller starts at once).
      pragma Assert (Display_Timing_C.Fire_At (P'Address, 2, 0, COST, T) = 0 and then T.Fire_Us = 0);
      if Display_Timing_C.Fire_At (System'To_Address (0), 0, 0, COST, T) /= 0 or else T.Fire_Us /= 0 then
         raise Program_Error with "a missing page gave a timing";
      end if;
      Checks := Checks + 12;
   end;
   --  Message dialogs: keys, focus trapping, the pointer, drawing.
   declare
      package MD renames CuBit.UI.Message_Dialogs;
      package Keys renames CuBit.Keys;
      use type MD.Answer, MD.Focus, Keys.Key, Keys.Modifier;
      D : MD.Dialog;
      A : MD.Answer;
      WINDOW : constant CuBit.UI.Rect := (0, 0, 800, 600);
      W : constant := 800;
      H : constant := 600;
      type Pixels is array (0 .. H - 1, 0 .. W - 1) of CuBit.UI.Color;
      Buffer : Pixels := [others => [others => 0]];
      Screen : constant CuBit.UI.Canvas :=
        (addr => Buffer'Address, width => W, height => H, pitch => W * 4, others => <>);
      Long : constant String (1 .. 5_000) := [others => 'x'];
   begin
      --  An alert: Enter or Escape accept it; Tab stays on its one button.
      MD.Open (D, MD.Alert, "Page says", "Hello");
      pragma Assert (MD.Is_Open (D) and then MD.Focused (D) = MD.Accept_Focus);
      MD.Handle_Key (D, +Keys.Tab, A);
      pragma Assert (A = MD.No_Answer and then MD.Focused (D) = MD.Accept_Focus);
      MD.Handle_Key (D, +Keys.Escape, A);
      pragma Assert (A = MD.Accepted and then not MD.Is_Open (D));
      --  A confirm: Escape cancels, Enter accepts, Tab goes round OK and
      --  Cancel, Space presses the focused one; letters do nothing.
      MD.Open (D, MD.Confirm, "Leave?", "Changes you made may not be saved.");
      MD.Handle_Key (D, +Keys.Q, A);
      pragma Assert (A = MD.No_Answer and then MD.Is_Open (D));
      MD.Handle_Key (D, +Keys.Tab, A);
      pragma Assert (MD.Focused (D) = MD.Cancel_Focus);
      MD.Handle_Key (D, +Keys.Tab, A);
      pragma Assert (MD.Focused (D) = MD.Accept_Focus);
      MD.Handle_Key (D, Keys.Shift + Keys.Tab, A);
      pragma Assert (MD.Focused (D) = MD.Cancel_Focus);
      MD.Handle_Key (D, +Keys.Space, A);
      pragma Assert (A = MD.Cancelled and then not MD.Is_Open (D));
      MD.Open (D, MD.Confirm, "Leave?", "Sure?");
      MD.Handle_Key (D, +Keys.Enter, A);
      pragma Assert (A = MD.Accepted);
      --  A prompt: its default is selected and typing replaces it; Tab
      --  goes field, OK, Cancel, field; Enter accepts from anywhere.
      MD.Open (D, MD.Prompt, "Name", "Your name?", "anon");
      pragma Assert (MD.Focused (D) = MD.Field_Focus and then MD.Response (D) = "anon");
      MD.Handle_Text (D, "Ada");
      pragma Assert (MD.Response (D) = "Ada");
      MD.Handle_Key (D, +Keys.Backspace, A);
      MD.Handle_Text (D, "a " & E_ACUTE);
      pragma Assert (MD.Response (D) = "Ada " & E_ACUTE);
      MD.Handle_Key (D, +Keys.Backspace, A);
      pragma Assert (MD.Response (D) = "Ada ", "Backspace takes the whole character");
      for Step in 1 .. 3 loop
         MD.Handle_Key (D, +Keys.Tab, A);
      end loop;
      pragma Assert (MD.Focused (D) = MD.Field_Focus);
      MD.Handle_Key (D, +Keys.Enter, A);
      pragma Assert (A = MD.Accepted and then MD.Response (D) = "Ada ");
      --  The pointer: a press outside does nothing (modal); a press and
      --  release on OK accepts; a release elsewhere after a press on OK
      --  does not.
      MD.Open (D, MD.Confirm, "Leave?", "Sure?");
      MD.Layout (D, WINDOW);
      declare
         Box : constant CuBit.UI.Rect := MD.Area (D);
      begin
         pragma Assert (Box.x + Box.w <= WINDOW.w and then Box.y + Box.h <= WINDOW.h);
         MD.Handle_Pointer (D, CuBit.UI.Controls.Pointer_Press, 1, 1, A);
         MD.Handle_Pointer (D, CuBit.UI.Controls.Pointer_Release, 1, 1, A);
         pragma Assert (A = MD.No_Answer and then MD.Is_Open (D));
         --  OK is the bottom-right button.
         MD.Handle_Pointer
           (D, CuBit.UI.Controls.Pointer_Press, Box.x + Box.w - MD.PADDING - 4,
            Box.y + Box.h - MD.PADDING - MD.BUTTON_HEIGHT / 2, A);
         MD.Handle_Pointer (D, CuBit.UI.Controls.Pointer_Release, 1, 1, A);
         pragma Assert (A = MD.No_Answer);
         MD.Handle_Pointer
           (D, CuBit.UI.Controls.Pointer_Press, Box.x + Box.w - MD.PADDING - 4,
            Box.y + Box.h - MD.PADDING - MD.BUTTON_HEIGHT / 2, A);
         MD.Handle_Pointer
           (D, CuBit.UI.Controls.Pointer_Release, Box.x + Box.w - MD.PADDING - 4,
            Box.y + Box.h - MD.PADDING - MD.BUTTON_HEIGHT / 2, A);
         pragma Assert (A = MD.Accepted);
      end;
      --  A long message wraps to at most MAXIMUM_LINES lines, cut with
      --  "...", and draws inside the window.
      MD.Open (D, MD.Alert, "Long", Long);
      MD.Draw (Screen, D, WINDOW, CuBit.UI.Current_Theme, 0, 0);
      pragma Assert (MD.Line_Count (D) = MD.MAXIMUM_LINES);
      pragma Assert (Buffer (MD.Area (D).y + 1, MD.Area (D).x + 1) /= 0);
      --  UTF-8 in the message is kept (the toolkit draws it), and its own
      --  line breaks start lines; the title is one line.
      MD.Open (D, MD.Alert, "a" & ASCII.LF & "b", "caf" & E_ACUTE & ASCII.CR & ASCII.LF & "two");
      pragma Assert (MD.Message (D) = "caf" & E_ACUTE & ASCII.LF & "two");
      pragma Assert (MD.Title (D) = "a b");
      MD.Draw (Screen, D, WINDOW, CuBit.UI.Current_Theme, 0, 0);
      pragma Assert (MD.Line_Count (D) = 2);
      --  A prompt answers in UTF-8, and its default is kept whole.
      MD.Open (D, MD.Prompt, "x", "Name?", "Jos" & E_ACUTE);
      pragma Assert (MD.Response (D) = "Jos" & E_ACUTE);
      MD.Handle_Text (D, "Zo" & E_DIAERESIS);
      pragma Assert (MD.Response (D) = "Zo" & E_DIAERESIS);
      Checks := Checks + 21;
   end;

   --  UI text is UTF-8: the faces draw Latin-1 and Windows-1252's
   --  punctuation as one byte each, anything else folds (Client_Text_Encoding).
   declare
      package TE renames Client_Text_Encoding;
      package Ed renames CuBit.UI.Editor;
      function B (Code : Natural) return String is ([1 => Character'Val (Code)]);
      Cafe : constant String := "Caf" & E_ACUTE;
      Quoted : constant String :=
        LEFT_QUOTE & "Hi" & RIGHT_QUOTE & " " & EM_DASH & " ok" & ELLIPSIS_MARK & " " & EURO;
      Lodz : constant String := L_STROKE & O_ACUTE & "d" & Z_ACUTE;
      CJK : constant String := U (16#E6#, 16#97#, 16#A5#);  --  U+65E5
      Invalid : constant String := "a" & Character'Val (16#C3#) & "(";
      Field : Ed.Edit_State;
      Accepted, Changed : Boolean;
   begin
      pragma Assert (TE.Face_Text ("plain") = "plain");
      pragma Assert (TE.Face_Text (Cafe) = "Caf" & B (16#E9#));
      pragma Assert (TE.Face_Text (Quoted) = B (16#93#) & "Hi" & B (16#94#) & " " & B (16#97#) & " ok" & B (16#85#)
                     & " " & B (16#80#));
      --  Latin Extended-A folds to the base letter; Latin-1's o-acute stays.
      pragma Assert (TE.Face_Text (Lodz) = "L" & B (16#F3#) & "dz");
      pragma Assert (TE.Face_Text (CJK) = "?");
      pragma Assert (TE.Face_Text (Invalid) = Invalid, "not UTF-8: the faces' bytes already");
      pragma Assert (TE.Face_Text ("a" & ASCII.HT & "b") = "a b");
      pragma Assert (TE.Face_Text ("soft" & SOFT_HYPHEN & "hyphen") = "softhyphen");
      pragma Assert (TE.Is_UTF_8 (Quoted) and then not TE.Is_UTF_8 (Invalid));
      pragma Assert (not TE.Is_UTF_8 (Character'Val (16#ED#) & Character'Val (16#A0#) & Character'Val (16#80#)),
                     "a surrogate");
      pragma Assert (not TE.Is_UTF_8 (Character'Val (16#C0#) & Character'Val (16#AF#)), "overlong");
      --  Positions: bytes of the UTF-8 against bytes of the face text.
      pragma Assert (TE.Face_Count (Cafe, 3) = 3 and then TE.Face_Count (Cafe, 5) = 4);
      pragma Assert (TE.Source_Count (Cafe, 3) = 3 and then TE.Source_Count (Cafe, 4) = 5);
      pragma Assert (TE.Source_Count (Quoted, 1) = 3, "the left quote is three bytes, one glyph");
      pragma Assert (TE.Source_Start (Cafe, 4) = 5 and then TE.Source_Start (Cafe, 3) = 3);
      pragma Assert (TE.Whole_Characters (Cafe, 4) = 3 and then TE.Whole_Characters (Cafe, 5) = 5);
      pragma Assert (TE.Character_Last (Cafe, 4) = 5 and then TE.Character_Last (Cafe, 1) = 1);
      --  Every Windows-1252 byte round-trips through its code point.
      for Code in 16#A0# .. 16#FF# loop
         pragma Assert (Code = SOFT_HYPHEN_CODE or else TE.Byte_Of (Code) = Code);
      end loop;
      pragma Assert (TE.Byte_Of (16#2026#) = 16#85# and then TE.Byte_Of (16#0141#) = 0);

      --  Measuring and drawing take the UTF-8: the accented letter has its
      --  own width (not '?'), and a fit never splits a character.
      pragma Assert (CuBit.UI.UI_Text_Width (Cafe) = CuBit.UI.UI_Text_Width ("Caf" & B (16#E9#)));
      pragma Assert (CuBit.UI.UI_Text_Width (E_ACUTE) = CuBit.UI.UI_Text_Width ("e"),
                     "Plex Sans: e-acute advances as e");
      pragma Assert (CuBit.UI.UI_Text_Width (E_ACUTE) /= CuBit.UI.UI_Text_Width ("?"));
      declare
         Long : constant String := Cafe & Cafe & Cafe & Cafe & Cafe & Cafe;
         Fitted : constant String := CuBit.UI.Fit_UI_Text (Long, CuBit.UI.UI_Text_Width (Long) / 2);
         Tail : constant String := CuBit.UI.Fit_UI_Text_Tail (Long, CuBit.UI.UI_Text_Width (Long) / 2);
      begin
         pragma Assert (Fitted'Length < Long'Length and then TE.Is_UTF_8 (Fitted));
         pragma Assert (Fitted (Fitted'Last - 2 .. Fitted'Last) = "...");
         pragma Assert (CuBit.UI.UI_Text_Width (Fitted) <= CuBit.UI.UI_Text_Width (Long) / 2);
         pragma Assert (Tail'Length < Long'Length and then TE.Is_UTF_8 (Tail));
         pragma Assert (CuBit.UI.UI_Text_Width (Tail) <= CuBit.UI.UI_Text_Width (Long) / 2);
         pragma Assert (CuBit.UI.Fit_UI_Text (Long, CuBit.UI.UI_Text_Width (Long)) = Long);
         pragma Assert (CuBit.UI.Kept_Code_Text (Long, CuBit.UI.Code_Text_Width (Long)) = Long'Length);
         pragma Assert (TE.Is_UTF_8 (Long (Long'First .. Long'First - 1
                          + CuBit.UI.Kept_Code_Text (Long, CuBit.UI.Code_Text_Width (Long) / 2))));
      end;
      --  Carets: after "Caf" + e-acute is the whole width; a click past the
      --  middle of the e-acute lands after it, never inside it.
      pragma Assert (CuBit.UI.UI_Text_Caret_X (Cafe, 5) = CuBit.UI.UI_Text_Width (Cafe));
      pragma Assert (CuBit.UI.UI_Text_Position_At (Cafe, CuBit.UI.UI_Text_Width (Cafe)) = 5);
      pragma Assert (CuBit.UI.UI_Text_Position_At (Cafe, CuBit.UI.UI_Text_Width ("Caf") + 1) in 3 | 5);

      --  The one-line editor steps, deletes and cuts whole characters.
      Ed.Initialize (Field, Cafe, Accepted);
      pragma Assert (Accepted and then Ed.Cursor (Field) = 6);
      Ed.Move (Field, Ed.Move_Left);
      pragma Assert (Ed.Cursor (Field) = 4, "left over e-acute's two bytes");
      Ed.Move (Field, Ed.Move_Right);
      pragma Assert (Ed.Cursor (Field) = 6);
      Ed.Place_Cursor (Field, 5);
      pragma Assert (Ed.Cursor (Field) = 4, "never inside a character");
      Ed.Delete_Forward (Field, Changed);
      pragma Assert (Changed and then Ed.Content (Field) = "Caf");
      Ed.Insert (Field, EURO, Changed);
      Ed.Backspace (Field, Changed);
      pragma Assert (Changed and then Ed.Content (Field) = "Caf");
      Ed.Initialize (Field, [1 .. Ed.MAX_TEXT_LENGTH - 1 => 'x'], Accepted);
      Ed.Insert (Field, E_ACUTE, Changed);
      pragma Assert (not Changed and then Ed.Length (Field) = Ed.MAX_TEXT_LENGTH - 1,
                     "no room for both bytes: none goes in");
      Ed.Initialize (Field, "na" & I_DIAERESIS & "ve x", Accepted);
      Ed.Select_Word_At (Field, 1);
      pragma Assert (Ed.Selected_Text (Field) = "na" & I_DIAERESIS & "ve", "accented letters are word letters");
      Checks := Checks + 45;
   end;
   --  At density 2 too, an accented letter is drawn (the density masks),
   --  not '?'.
   declare
      W : constant := 32;
      H : constant := 20;
      SCALE : constant := 2;
      type Pixels is array (0 .. SCALE * H - 1, 0 .. SCALE * W - 1) of CuBit.UI.Color;
      --  Written through the canvases' addresses.
      Accent, Question : Pixels := [others => [others => 0]];
      pragma Warnings (Off, Accent, Reason => "written through its canvas's address");
      pragma Warnings (Off, Question, Reason => "written through its canvas's address");
      On_Accent : constant CuBit.UI.Canvas :=
        (addr => Accent'Address, width => W, height => H, pitch => SCALE * W * 4,
         densityNumerator => SCALE, densityDenominator => 1, others => <>);
      On_Question : constant CuBit.UI.Canvas := (On_Accent with delta addr => Question'Address);
   begin
      CuBit.UI.Draw_UI_Text (On_Accent, 2, 2, E_ACUTE, 16#FFFFFF#, 0);
      CuBit.UI.Draw_UI_Text (On_Question, 2, 2, "?", 16#FFFFFF#, 0);
      pragma Assert (Accent /= Question, "e-acute at density 2 is its own glyph");
      pragma Assert ((for some Y in Pixels'Range (1) => (for some X in Pixels'Range (2) => Accent (Y, X) /= 0)),
                     "and it has ink");
      Checks := Checks + 2;
   end;

   --  Held inputs: a frame's watermark stops short of inputs handed on to
   --  another process until they are shown, and never moves back.
   declare
      package IP renames Client_Input_Provenance;
      S : IP.State;
      Ok : Boolean;
      Mark : IP.Serial;
      procedure Event (ID : IP.Serial) is
      begin
         IP.Begin_Event (S, ID, Ok);
         pragma Assert (Ok);
         IP.Finish_Event (S, ID, Ok);
         pragma Assert (Ok);
      end Event;
      function Frame return IP.Serial is
         Watermark : IP.Serial;
      begin
         IP.Begin_Paint (S, Ok);
         pragma Assert (Ok);
         IP.End_Paint (S, True, Watermark);
         return Watermark;
      end Frame;
   begin
      Event (1);
      Event (2);
      pragma Assert (Frame = 2, "nothing held: every handled input");
      Event (3);
      IP.Hold_From (S, 3);
      Event (4);
      pragma Assert (Frame = 2, "3 handed on: the frame stops at 2");
      IP.Hold_From (S, 4);
      pragma Assert (Frame = 3, "3 shown: up to it");
      IP.Hold_From (S, 1);
      Mark := Frame;
      pragma Assert (Mark = 3, "a hold below what was published never moves the watermark back");
      IP.Hold_From (S, 0);
      pragma Assert (Frame = 4, "all shown: every handled input");
      Checks := Checks + 7;
   end;

   --  The stop glyph: a red octagon with a white bar, not the close button.
   declare
      SIZE : constant := CuBit.UI.Icons.ICON_SIZE;
      type Pixels is array (0 .. SIZE - 1, 0 .. 2 * SIZE - 1) of CuBit.UI.Color;
      Buffer : Pixels := [others => [others => 0]];
      Screen : constant CuBit.UI.Canvas :=
        (addr => Buffer'Address, width => 2 * SIZE, height => SIZE, pitch => 2 * SIZE * 4, others => <>);
      --  0x00RRGGBB.
      function Red (C : CuBit.UI.Color) return Natural is (Natural (Shift_Right (Unsigned_32 (C), 16) and 16#FF#));
      function Green (C : CuBit.UI.Color) return Natural is (Natural (Shift_Right (Unsigned_32 (C), 8) and 16#FF#));
      Reddish : Natural := 0;
      Same : Boolean := True;
   begin
      CuBit.UI.Icons.Draw (Screen, 0, 0, CuBit.UI.Icons.Stop);
      CuBit.UI.Icons.Draw (Screen, SIZE, 0, CuBit.UI.Icons.Close);
      for Y in 0 .. SIZE - 1 loop
         for X in 0 .. SIZE - 1 loop
            if Red (Buffer (Y, X)) > 2 * Green (Buffer (Y, X)) + 40 then
               Reddish := Reddish + 1;
            end if;
            Same := Same and then Buffer (Y, X) = Buffer (Y, X + SIZE);
         end loop;
      end loop;
      pragma Assert (Reddish > SIZE * SIZE / 4, "the stop glyph is mostly red");
      pragma Assert (not Same, "the stop glyph is not the close button");
      Checks := Checks + 2;
   end;
   --  The tab strip's "+" (Icons.Add): a lime plus, clear at its corners;
   --  the bookmarks list (Icons.Bookmarks) is not the bookmark star.
   declare
      SIZE : constant := CuBit.UI.Icons.ICON_SIZE;
      type Pixels is array (0 .. SIZE - 1, 0 .. 2 * SIZE - 1) of CuBit.UI.Color;
      BACKDROP : constant CuBit.UI.Color := 16#0000FF#;
      Buffer : Pixels := [others => [others => BACKDROP]];
      Screen : constant CuBit.UI.Canvas :=
        (addr => Buffer'Address, width => 2 * SIZE, height => SIZE, pitch => 2 * SIZE * 4, others => <>);
      function Red (C : CuBit.UI.Color) return Natural is (Natural (Shift_Right (Unsigned_32 (C), 16) and 16#FF#));
      function Green (C : CuBit.UI.Color) return Natural is (Natural (Shift_Right (Unsigned_32 (C), 8) and 16#FF#));
      function Blue (C : CuBit.UI.Color) return Natural is (Natural (Unsigned_32 (C) and 16#FF#));
      Centre : CuBit.UI.Color;
      Same : Boolean := True;
   begin
      CuBit.UI.Icons.Draw (Screen, 0, 0, CuBit.UI.Icons.Add);
      Centre := Buffer (SIZE / 2 - 1, SIZE / 2 - 1);
      pragma Assert (Green (Centre) > Red (Centre) and then Green (Centre) > Blue (Centre) + 64,
                     "the plus is lime at its centre");
      pragma Assert (Buffer (0, 0) = BACKDROP and then Buffer (0, SIZE - 1) = BACKDROP
                     and then Buffer (SIZE - 1, 0) = BACKDROP,
                     "the plus leaves its corners clear");
      Buffer := [others => [others => BACKDROP]];
      CuBit.UI.Icons.Draw (Screen, 0, 0, CuBit.UI.Icons.Bookmarks);
      CuBit.UI.Icons.Draw (Screen, SIZE, 0, CuBit.UI.Icons.Favorites);
      for Y in 0 .. SIZE - 1 loop
         for X in 0 .. SIZE - 1 loop
            Same := Same and then Buffer (Y, X) = Buffer (Y, X + SIZE);
         end loop;
      end loop;
      pragma Assert (not Same, "the bookmarks list is not the bookmark star");
      Checks := Checks + 3;
   end;
   --  The tab strip (CuBit.UI.Tab_Strips): each close box inside its own
   --  tab (the browser drew it past the tab's frame), the new-tab button on
   --  the tabs' baseline (it sat centred, off their baseline), shown tabs
   --  clear of each other and of the button, hits only on shown tabs.
   declare
      package TS renames CuBit.UI.Tab_Strips;
      function Inside (A, B : CuBit.UI.Rect) return Boolean is
        (A.x >= B.x and then A.y >= B.y and then A.x + A.w <= B.x + B.w and then A.y + A.h <= B.y + B.h);
   begin
      for Width in 1 .. 120 loop
         for Count in 0 .. 20 loop
            declare
               Strip : constant CuBit.UI.Rect := (37, 11, 16 * Width, TS.ROW_HEIGHT);
               Plus : constant CuBit.UI.Rect := TS.New_Tab_Rect (Strip, Count);
            begin
               pragma Assert (Inside (Plus, Strip) or else Strip.w < Plus.w, "the new-tab button is in the strip");
               for K in 1 .. Count loop
                  declare
                     Tab : constant CuBit.UI.Rect := TS.Tab_Rect (Strip, Count, K);
                  begin
                     pragma Assert (Inside (TS.Close_Rect (Strip, Count, K), Tab), "the close box is in its tab");
                     pragma Assert (Tab.y = Plus.y and then Tab.h = Plus.h, "the new-tab button is on the tabs' line");
                     pragma Assert (Tab.y + Tab.h = Strip.y + Strip.h, "tabs sit on the strip's bottom");
                     if TS.Shown (Strip, Count, K) then
                        pragma Assert (Tab.x + Tab.w <= Plus.x, "a shown tab ends before the new-tab button");
                        pragma Assert (TS.Tab_At (Strip, Count, Tab.x + Tab.w / 2, Tab.y + Tab.h / 2) = K,
                                       "a shown tab is found at its centre");
                     else
                        pragma Assert (TS.Tab_At (Strip, Count, Tab.x + Tab.w / 2, Tab.y + Tab.h / 2) = 0,
                                       "a hidden tab is never found");
                     end if;
                     if K > 1 then
                        declare
                           Before : constant CuBit.UI.Rect := TS.Tab_Rect (Strip, Count, K - 1);
                        begin
                           pragma Assert (Before.x + Before.w < Tab.x, "tabs never overlap");
                        end;
                     end if;
                  end;
               end loop;
               pragma Assert (TS.Tab_At (Strip, Count, Plus.x + Plus.w / 2, Plus.y + Plus.h / 2) = 0,
                              "the new-tab button is no tab");
               Checks := Checks + 1;
            end;
         end loop;
      end loop;
   end;

   --  Drawn: the close glyph's ink stays inside the tab; nothing between
   --  the tab and the "+" but the strip; the "+" is lime.
   declare
      package TS renames CuBit.UI.Tab_Strips;
      W : constant := 600;
      H : constant := TS.ROW_HEIGHT;
      type Pixels is array (0 .. H - 1, 0 .. W - 1) of CuBit.UI.Color;
      Buffer : Pixels := [others => [others => 0]];
      Screen : constant CuBit.UI.Canvas :=
        (addr => Buffer'Address, width => W, height => H, pitch => W * 4, others => <>);
      Colors : constant CuBit.UI.Theme := CuBit.UI.CuBit_Alloy;
      Strip : constant CuBit.UI.Rect := (0, 0, W, H);
      Tab : constant CuBit.UI.Rect := TS.Tab_Rect (Strip, 1, 1);
      Plus : constant CuBit.UI.Rect := TS.New_Tab_Rect (Strip, 1);
      function Green (C : CuBit.UI.Color) return Natural is (Natural (Shift_Right (Unsigned_32 (C), 8) and 16#FF#));
      function Blue (C : CuBit.UI.Color) return Natural is (Natural (Unsigned_32 (C) and 16#FF#));
      Lime : Natural := 0;
   begin
      TS.Draw_Strip (Screen, Strip, Colors);
      TS.Draw_Tab (Screen, Strip, 1, 1, Colors, "about:blank", True, False, TS.Close_Shown);
      TS.Draw_New_Tab (Screen, Strip, 1, Colors, True, False, False);
      for Y in Tab.y .. Tab.y + Tab.h - 2 loop
         for X in Tab.x + Tab.w .. Plus.x - 1 loop
            pragma Assert (Buffer (Y, X) = Colors.panel, "only the strip between the tab and the new-tab button");
         end loop;
      end loop;
      for Y in Plus.y .. Plus.y + Plus.h - 1 loop
         for X in Plus.x .. Plus.x + Plus.w - 1 loop
            if Green (Buffer (Y, X)) > Blue (Buffer (Y, X)) + 64 then
               Lime := Lime + 1;
            end if;
         end loop;
      end loop;
      pragma Assert (Lime > 20, "the new-tab button shows the lime plus");
      Checks := Checks + 2;
   end;
   Ada.Text_IO.Put_Line ("chrome: PASS," & Natural'Image (Checks) & " checks");
end Main;
