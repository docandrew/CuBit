pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with CuBit.CVIF.Codec;
with CuBit.Keys;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Status_Lines;
with CuBit.UI.Symbols;
with CuBit.UI.Widgets;
with CuBit.UI_Metrics;

package body Dictionary_Views is
   use CuBit.UI;

   package Acc   renames CuBit.UI.Accessibility;
   package B     renames CuBit.UI.Boxes;
   package BR    renames CuBit.UI.Boxes.Render;
   package Codec renames CuBit.CVIF.Codec;
   package Ed    renames CuBit.UI.Editor;
   package I     renames CuBit.UI.Icons;
   package K     renames CuBit.Keys;
   package LA    renames Lexicon_Answers;
   package M     renames CuBit.UI_Metrics;
   package MD    renames CuBit.UI.Message_Dialogs;
   package SL    renames CuBit.UI.Status_Lines;
   package TT    renames CuBit.UI.Tooltips;
   package W     renames Lexicon_Wire;
   package Wdg   renames CuBit.UI.Widgets;

   use type BR.Icon_Object_Access;
   use type Controls.Pointer_Action;
   use type Codec.Decode_Status;
   use type K.Key;
   use type W.Item_Kind;

   ---------------------------------------------------------------------------
   --  Geometry (logical pixels from CuBit.UI_Metrics).
   ---------------------------------------------------------------------------
   CONTROL_HEIGHT  : constant := M.Control_Height;
   NAV_WIDTH       : constant := CONTROL_HEIGHT + 4;
   SCROLLBAR_WIDTH : constant := B.Scrollbar_Track_Width;
   WIDE_MARGIN     : constant := 28;
   NARROW_MARGIN   : constant := M.Space_L;
   TOP_PAD         : constant := 20;
   BOTTOM_PAD      : constant := 28;
   NUMBER_WIDTH    : constant := 2 * M.Base_Em;
   EXAMPLE_INDENT  : constant := 14;
   LABEL_WIDTH     : constant := 6 * M.Base_Em;
   COUNT_GAP       : constant := 12;
   HEAD_ICON_EDGE  : constant := 24;
   HERO_ICON_EDGE  : constant := 48;
   PART_GAP        : constant := 10;
   SECTION_GAP     : constant := 22;
   LIST_GAP        : constant := 3;
   ROW_EXTRA       : constant := 6;
   WHEEL_ROWS      : constant := 3;

   --  The store's first size; it doubles as entries need.
   FIRST_STORE_BYTES : constant := 16 * 1_024;
   FIRST_OPS         : constant := 256;
   --  Near spellings asked for with an unknown word.
   SUGGESTIONS       : constant := 8;
   --  Words offered on an empty page.
   SAMPLES           : constant String := "cataract wharf serendipity accipitrine";

   --  Boxes widget IDs (non-overlapping with public Control_IDs 1 .. 8).
   TB_BOX_ID     : constant B.Widget_Id := 20;
   NAV_B_BOX_ID  : constant B.Widget_Id := 21;
   NAV_F_BOX_ID  : constant B.Widget_Id := 22;
   FIELD_BOX_ID  : constant B.Widget_Id := 23;
   PAGE_BOX_ID   : constant B.Widget_Id := 24;
   STATUS_BOX_ID : constant B.Widget_Id := 25;

   --  Cached CuBit Isometric icon slots.
   Slot_Toolbar_Base : constant Natural := 1;
   Slot_Header_Base  : constant Natural := 10;
   Slot_Hero_Base    : constant Natural := 20;

   function Toolbar_Slot (Kind : Toolbar_Icon_Kind) return Natural is
     (Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Kind));

   function Header_Slot (Kind : Header_Icon_Kind) return Natural is
     (Slot_Header_Base + Header_Icon_Kind'Pos (Kind));

   function Hero_Slot (Kind : Hero_Icon_Kind) return Natural is
     (Slot_Hero_Base + Hero_Icon_Kind'Pos (Kind));

   type View_Access is access all View_State;
   Current_View : View_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_View = null then
         return null;
      end if;
      if Slot >= Slot_Toolbar_Base
        and then Slot < Slot_Toolbar_Base + Toolbar_Icon_Kind'Pos (Toolbar_Icon_Kind'Last) + 1
      then
         declare
            Idx : constant Toolbar_Icon_Kind := Toolbar_Icon_Kind'Val (Slot - Slot_Toolbar_Base);
         begin
            return Current_View.Toolbar_Icons (Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Header_Base
        and then Slot < Slot_Header_Base + Header_Icon_Kind'Pos (Header_Icon_Kind'Last) + 1
      then
         declare
            Idx : constant Header_Icon_Kind := Header_Icon_Kind'Val (Slot - Slot_Header_Base);
         begin
            return Current_View.Header_Icons (Idx)'Unchecked_Access;
         end;
      elsif Slot >= Slot_Hero_Base
        and then Slot < Slot_Hero_Base + Hero_Icon_Kind'Pos (Hero_Icon_Kind'Last) + 1
      then
         declare
            Idx : constant Hero_Icon_Kind := Hero_Icon_Kind'Val (Slot - Slot_Hero_Base);
         begin
            return Current_View.Hero_Icons (Idx)'Unchecked_Access;
         end;
      end if;
      return null;
   end Lookup_Icon;

   procedure Load_Icons (State : in out View_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_TB (Slot : Toolbar_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (State.Toolbar_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (State.Toolbar_Icons (Slot));
            end if;
         end if;
      end Load_TB;

      procedure Load_Hdr (Slot : Header_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (State.Header_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (State.Header_Icons (Slot));
            end if;
         end if;
      end Load_Hdr;

      procedure Load_Hero (Slot : Hero_Icon_Kind; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name
              (State.Hero_Icons (Slot), CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (State.Hero_Icons (Slot));
            end if;
         end if;
      end Load_Hero;
   begin
      if State.Icons_Loaded then
         return;
      end if;
      State.Icons_Loaded := True;
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_TB   (Icon_Dictionary,   "dictionary");
      Load_TB   (Icon_Thesaurus,    "thesaurus");
      Load_TB   (Icon_Arrow_Back,   "arrow-back");
      Load_TB   (Icon_Arrow_Fwd,    "arrow-fwd");
      Load_Hdr  (Header_Dictionary, "dictionary");
      Load_Hdr  (Header_Thesaurus,  "thesaurus");
      Load_Hero (Hero_Dictionary,   "dictionary");
      Load_Hero (Hero_Thesaurus,    "thesaurus");
      Load_Hero (Hero_Not_Found,    "question");
      Load_Hero (Hero_Unavailable,  "warning");
   end Load_Icons;

   function Row return Positive is (UI_Text_Height + ROW_EXTRA);

   procedure Free_Store is new Ada.Unchecked_Deallocation (W.Answer_Bytes, Store_Access);
   procedure Free_Ops is new Ada.Unchecked_Deallocation (Op_Array, Ops_Access);

   ---------------------------------------------------------------------------
   --  Text.
   ---------------------------------------------------------------------------
   function Trimmed (Value : Natural) return String is
      Image : constant String := Natural'Image (Value);
   begin
      return Image (Image'First + 1 .. Image'Last);
   end Trimmed;

   function Label_Image (Label : Label_Name; Number : Natural) return String is
     (case Label is
         when No_Label => "",
         when Senses_Label => (if Number = 1 then "1 sense" else Trimmed (Number) & " senses"),
         when Synonyms_Label => "Synonyms",
         when Antonyms_Label => "Antonyms",
         when Related_Label => "Related",
         when Broader_Label => "Broader",
         when Narrower_Label => "Narrower",
         when Also_Label => "See also",
         when Suggestions_Label => "Did you mean",
         when Missing_Label => "No entry for",
         when Welcome_Label => "Type a word to look it up: senses, examples, synonyms, and antonyms.",
         when Welcome_Thesaurus_Label => "Type a word to explore synonyms, antonyms, and related terms.",
         when Welcome_Title_Dict_Label => "Dictionary",
         when Welcome_Title_Thes_Label => "Thesaurus",
         when Try_Label => "Try",
         when Unavailable_Label => "The offline lexicon service is unavailable.",
         when Unavailable_Hint_Label =>
           "Start lexicon.svc with the English lexicon image to enable dictionary and thesaurus lookups.",
         when Not_A_Word_Label => "Type a single word or short phrase to look it up.",
         when Separator_Label => ",",
         when Not_Found_Badge_Label => "Not Found",
         when Unavailable_Badge_Label => "Unavailable",
         when Noun_Label => "noun",
         when Verb_Label => "verb",
         when Adjective_Label => "adjective",
         when Adverb_Label => "adverb");

   function Store_Text (State : View_State; First, Length : Natural) return String is
      Result : String (1 .. Length);
   begin
      for Idx in Result'Range loop
         Result (Idx) := Character'Val (State.Store (First + Idx - 1));
      end loop;
      return Result;
   end Store_Text;

   function Op_Text (State : View_State; Item : Op) return String is
     (if Item.Kind = Static_Op then
        (if Item.Length > 0 and then Item.First >= State.Scratch'First
           and then Item.First + Item.Length - 1 <= State.Scratch_Used
         then State.Scratch (Item.First .. Item.First + Item.Length - 1)
         else "")
      elsif Item.Label /= No_Label then Label_Image (Item.Label, Item.Number)
      elsif Item.Style = Number_Style then Trimmed (Item.Number) & "."
      else Store_Text (State, Item.First, Item.Length));

   function Emphasis (Style : Op_Style) return Boolean is
     (Style in Headword_Style | Part_Style | Missing_Style);

   function Measure (Style : Op_Style; Text : String) return Natural is
     (if Emphasis (Style) then Emphasis_Text_Width (Text) else UI_Text_Width (Text));

   ---------------------------------------------------------------------------
   --  The store and the layout.
   ---------------------------------------------------------------------------
   procedure Append_Bytes (State : in out View_State; Bytes : W.Answer_Bytes) is
   begin
      if State.Store = null then
         State.Store := new W.Answer_Bytes (0 .. FIRST_STORE_BYTES - 1);
      end if;
      if State.Store'Length - State.Store_Used < Bytes'Length then
         declare
            Size : Natural := State.Store'Length;
            Larger : Store_Access;
         begin
            while Size - State.Store_Used < Bytes'Length loop
               Size := 2 * Size;
            end loop;
            Larger := new W.Answer_Bytes (0 .. Size - 1);
            Larger (0 .. State.Store_Used - 1) := State.Store (0 .. State.Store_Used - 1);
            Free_Store (State.Store);
            State.Store := Larger;
         end;
      end if;
      State.Store (State.Store_Used .. State.Store_Used + Bytes'Length - 1) := Bytes;
      State.Store_Used := State.Store_Used + Bytes'Length;
   end Append_Bytes;

   procedure Add_Op (State : in out View_State; Item : Op) is
   begin
      if State.Ops = null then
         State.Ops := new Op_Array (1 .. FIRST_OPS);
      elsif State.Op_Count = State.Ops'Length then
         declare
            Larger : constant Ops_Access := new Op_Array (1 .. 2 * State.Ops'Length);
         begin
            Larger (1 .. State.Op_Count) := State.Ops (1 .. State.Op_Count);
            Free_Ops (State.Ops);
            State.Ops := Larger;
         end;
      end if;
      State.Op_Count := State.Op_Count + 1;
      State.Ops (State.Op_Count) := Item;
   end Add_Op;

   procedure Add_Scratch (State : in out View_State; Text : String; First, Length : out Natural) is
      Avail : constant Natural := State.Scratch'Length - State.Scratch_Used;
      Take  : constant Natural := Natural'Min (Text'Length, Avail);
   begin
      First := State.Scratch_Used + 1;
      Length := Take;
      if Take > 0 then
         State.Scratch (First .. First + Take - 1) := Text (Text'First .. Text'First + Take - 1);
         State.Scratch_Used := State.Scratch_Used + Take;
      end if;
   end Add_Scratch;

   --  Every item of every page of Op on Word into the store.
   procedure Fetch (State : in out View_State; Operation : LA.Operation; Word : String) is
      Page : W.Answer_Bytes (0 .. PAGE_BYTES - 1);
      Used, Position, Start : Natural;
      Resume : Unsigned_32 := 0;
      Available, Present, Damaged, More : Boolean;
      Got : W.Item;
      Heads, Queries : Natural := 0;
   begin
      State.Store_Used := 0;
      State.Sense_Total := 0;
      loop
         Ask (Operation, Word, Resume, SUGGESTIONS, Page, Used, Available);
         if not Available then
            State.Status := Unavailable;
            State.Store_Used := 0;
            return;
         end if;
         More := False;
         Position := 0;
         loop
            Start := Position;
            W.Next (Page (0 .. Used - 1), Position, Present, Damaged, Got);
            exit when not Present;
            if Got.Kind = W.Continue_At then
               if W.Number (Page (0 .. Used - 1), Got) > Resume then
                  Resume := W.Number (Page (0 .. Used - 1), Got);
                  More := True;
               end if;
            else
               Append_Bytes (State, Page (Start .. Position - 1));
               if Got.Kind = W.Headword then Heads := Heads + 1; end if;
               if Got.Kind = W.Query then Queries := Queries + 1; end if;
               if Got.Kind = W.Sense_Start then State.Sense_Total := State.Sense_Total + 1; end if;
            end if;
         end loop;
         exit when not More or else Damaged;
      end loop;
      State.Status := (if Heads > 0 then Found elsif Queries > 0 then Not_Found else Not_A_Word);
   end Fetch;

   procedure Set_Asked (State : in out View_State; Word : String) is
      N : constant Natural := Natural'Min (Word'Length, Ed.MAX_TEXT_LENGTH);
   begin
      State.Asked.Length := N;
      State.Asked.Text (1 .. N) := Word (Word'First .. Word'First + N - 1);
   end Set_Asked;

   --  Show the entry for Word in the current mode (no history).
   procedure Show (State : in out View_State; Word : String) is
      Trimmed_Word : Natural := 0;
   begin
      for C of Word loop
         if C /= ' ' then Trimmed_Word := Trimmed_Word + 1; end if;
      end loop;
      Set_Asked (State, Word);
      State.Asked_Mode := State.Current;
      if Trimmed_Word = 0 then
         State.Status := Idle;
         State.Store_Used := 0;
         --  The sample words, as near-spelling items the layout links.
         declare
            From : Positive := SAMPLES'First;
         begin
            for Idx in SAMPLES'First .. SAMPLES'Last + 1 loop
               if Idx > SAMPLES'Last or else SAMPLES (Idx) = ' ' then
                  declare
                     Sample : constant String := SAMPLES (From .. Idx - 1);
                     Item : W.Answer_Bytes (0 .. W.ITEM_HEADER_BYTES + Sample'Length - 1);
                  begin
                     Item (0) := W.Item_Kind'Pos (W.Suggestion);
                     Item (1) := Unsigned_8 (Sample'Length mod 256);
                     Item (2) := Unsigned_8 (Sample'Length / 256);
                     for Pos in Sample'Range loop
                        Item (W.ITEM_HEADER_BYTES + Pos - Sample'First) := Character'Pos (Sample (Pos));
                     end loop;
                     Append_Bytes (State, Item);
                  end;
                  From := Idx + 1;
               end if;
            end loop;
         end;
      else
         Fetch (State, (if State.Current = Thesaurus_Mode then LA.Thesaurus else LA.Define), Word);
      end if;
      State.Laid_Out_Width := 0;
      State.Laid_Out_Height := 0;
      State.Scroll := 0;
   end Show;

   procedure Set_Field (State : in out View_State; Word : String) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      Ed.Initialize (State.Search, Word (Word'First .. Word'First + Natural'Min (Word'Length, Ed.MAX_TEXT_LENGTH) - 1),
                     Accepted);
      Ed.Move (State.Search, Ed.Move_End);
   end Set_Field;

   --  Record the shown word for Back, after the entry now shown.
   procedure Remember (State : in out View_State) is
      Word : constant String := Ed.Content (State.Search);
   begin
      if Word'Length = 0 then return; end if;
      if State.History_At > 0 and then
        State.History (State.History_At).Text (1 .. State.History (State.History_At).Length) = Word
      then
         return;
      end if;
      State.History_Used := State.History_At;   --  forward entries are dropped
      if State.History_Used = HISTORY_DEPTH then
         State.History (1 .. HISTORY_DEPTH - 1) := State.History (2 .. HISTORY_DEPTH);
         State.History_Used := HISTORY_DEPTH - 1;
      end if;
      State.History_Used := State.History_Used + 1;
      State.History (State.History_Used).Length := Natural'Min (Word'Length, Ed.MAX_TEXT_LENGTH);
      State.History (State.History_Used).Text (1 .. State.History (State.History_Used).Length) :=
        Word (Word'First .. Word'First + State.History (State.History_Used).Length - 1);
      State.History_At := State.History_Used;
   end Remember;

   procedure Go (State : in out View_State; To : History_Count) is
   begin
      if To in 1 .. State.History_Used then
         State.History_At := To;
         Set_Field (State, State.History (To).Text (1 .. State.History (To).Length));
         Show (State, Ed.Content (State.Search));
      end if;
   end Go;

   procedure Look_Up (State : in out View_State; Word : String) is
   begin
      Set_Field (State, Word);
      Show (State, Ed.Content (State.Search));
      Remember (State);
   end Look_Up;

   procedure Set_Mode (State : in out View_State; Value : Mode) is
   begin
      if Value /= State.Current then
         State.Current := Value;
         Show (State, Ed.Content (State.Search));
      end if;
   end Set_Mode;

   procedure Initialize (State : out View_State; Start : Mode) is
      Accepted : Boolean;
      pragma Warnings (Off, Accepted);
   begin
      State.Current := Start;
      TT.Clear (State.Tips);
      Ed.Initialize (State.Search, "", Accepted);
      Load_Icons (State);
      Show (State, "");
   end Initialize;

   ---------------------------------------------------------------------------
   --  Layout: the entry as operations, for the page width Width.
   ---------------------------------------------------------------------------
   procedure Lay_Out (State : in out View_State; Width : Positive) is
      Page_Margin : constant Natural := (if Width < 560 then NARROW_MARGIN else WIDE_MARGIN);
      Right       : constant Natural :=
        (if Width > 2 * Page_Margin + 140 then Width - Page_Margin else Page_Margin + 140);
      Y           : Natural := TOP_PAD;
      Heads       : Natural := 0;
      Number      : Natural := 0;
      Last_Part   : Natural := Natural'Last;
      Sense_Open  : Boolean := False;
      Sense_First : Natural := 0;
      Head_Y      : Natural := 0;
      Head_Right  : Natural := 0;
      Query_First, Query_Length : Natural := 0;
      Has_Query   : Boolean := False;

      --  Store text at First (Length bytes) from X0, wrapped at Right.
      procedure Flow (Style : Op_Style; First, Length : Natural; X0 : Natural; Quoted : Boolean := False) is
         T     : constant String := Store_Text (State, First, Length);
         Quote : constant Natural := (if Quoted then UI_Text_Width ("""") else 0);
         Room  : constant Natural := (if Right > X0 + 2 * Quote + 40 then Right - X0 - 2 * Quote else 40);
         Row_Start : Positive := 1;
         Last_Fit, Space : Natural;
         Pos : Positive;
      begin
         if Length = 0 then
            Y := Y + Row;
            return;
         end if;
         while Row_Start <= T'Last loop
            Last_Fit := 0;
            Pos := Row_Start;
            loop
               Space := Pos;
               while Space <= T'Last and then T (Space) /= ' ' loop Space := Space + 1; end loop;
               exit when Last_Fit > 0 and then Measure (Style, T (Row_Start .. Space - 1)) > Room;
               Last_Fit := Space - 1;
               exit when Space > T'Last;
               Pos := Space + 1;
            end loop;
            Add_Op (State, (Kind => Text_Op, Style => Style, X => X0 + Quote, Y => Y,
                            W => Measure (Style, T (Row_Start .. Last_Fit)),
                            First => First + Row_Start - 1, Length => Last_Fit - Row_Start + 1,
                            Open_Quote => Quoted and then Row_Start = 1,
                            Close_Quote => Quoted and then Last_Fit = T'Last, others => <>));
            Y := Y + Row;
            Row_Start := Last_Fit + 2;
         end loop;
      end Flow;

      --  Static or formatted string wrapped at Right into Scratch.
      procedure Flow_Static (Style : Op_Style; Text : String; X0 : Natural) is
         Room      : constant Natural := (if Right > X0 + 40 then Right - X0 else 40);
         Row_Start : Positive := Text'First;
         Last_Fit, Space : Natural;
         Pos       : Positive;
         S_First, S_Len : Natural;
      begin
         if Text'Length = 0 then
            Y := Y + Row;
            return;
         end if;
         while Row_Start <= Text'Last loop
            Last_Fit := 0;
            Pos := Row_Start;
            loop
               Space := Pos;
               while Space <= Text'Last and then Text (Space) /= ' ' loop Space := Space + 1; end loop;
               exit when Last_Fit > 0 and then Measure (Style, Text (Row_Start .. Space - 1)) > Room;
               Last_Fit := Space - 1;
               exit when Space > Text'Last;
               Pos := Space + 1;
            end loop;
            Add_Scratch (State, Text (Row_Start .. Last_Fit), S_First, S_Len);
            Add_Op (State, (Kind => Static_Op, Style => Style, X => X0, Y => Y,
                            W => Measure (Style, Text (Row_Start .. Last_Fit)),
                            First => S_First, Length => S_Len, others => <>));
            Y := Y + Row;
            Row_Start := Last_Fit + 2;
         end loop;
      end Flow_Static;

      --  The items of Kind between From and Upto as a labelled list of links.
      procedure Links_Of (Kind : W.Item_Kind; Label : Label_Name; From, Upto : Natural; X0 : Natural) is
         Position : Natural := From;
         Present, Damaged : Boolean;
         Got : W.Item;
         Count : Natural := 0;
         Lbl_W : constant Natural := UI_Text_Width (Label_Image (Label, 0));
         Col_W : constant Natural :=
           (if Label = Try_Label then Lbl_W + M.Space_M
            else Natural'Max (LABEL_WIDTH, Lbl_W + M.Space_M));
         Stack : constant Boolean := X0 + Col_W + 100 > Right;
         List_X : constant Natural := (if Stack then X0 + M.Space_M else X0 + Col_W);
         X : Natural := List_X;
         Separator : constant Natural := UI_Text_Width (", ");
         Previous : Boolean := False;
      begin
         loop
            W.Next (State.Store (0 .. Upto - 1), Position, Present, Damaged, Got);
            exit when not Present;
            if Got.Kind = Kind then Count := Count + 1; end if;
         end loop;
         if Count = 0 then return; end if;
         Add_Op (State, (Kind => Text_Op, Style => Label_Style, X => X0, Y => Y,
                         W => Lbl_W, Label => Label, others => <>));
         if Stack then
            Y := Y + Row;
         end if;
         Position := From;
         loop
            W.Next (State.Store (0 .. Upto - 1), Position, Present, Damaged, Got);
            exit when not Present;
            if Got.Kind = Kind then
               declare
                  Word_W : constant Natural := UI_Text_Width (Store_Text (State, Got.First, Got.Length));
               begin
                  if Previous then
                     Add_Op (State, (Kind => Text_Op, Style => Label_Style, X => X, Y => Y, W => Separator,
                                     Label => Separator_Label, others => <>));
                     X := X + Separator;
                  end if;
                  if X > List_X and then X + Word_W > Right then
                     Y := Y + Row;
                     X := List_X;
                  end if;
                  Add_Op (State, (Kind => Link_Op, Style => Link_Style, X => X, Y => Y, W => Word_W,
                                  First => Got.First, Length => Got.Length, others => <>));
                  X := X + Word_W;
                  Previous := True;
               end;
            end if;
         end loop;
         Y := Y + Row + LIST_GAP;
      end Links_Of;

      --  The word lists of the sense from Sense_First up to Upto.
      procedure Close_Sense (Upto : Natural) is
         X0 : constant Natural := Page_Margin + NUMBER_WIDTH;
      begin
         if not Sense_Open then return; end if;
         Sense_Open := False;
         Links_Of (W.Synonym, Synonyms_Label, Sense_First, Upto, X0);
         Links_Of (W.Antonym, Antonyms_Label, Sense_First, Upto, X0);
         if State.Asked_Mode = Thesaurus_Mode then
            Links_Of (W.Similar, Related_Label, Sense_First, Upto, X0);
            Links_Of (W.Broader, Broader_Label, Sense_First, Upto, X0);
            Links_Of (W.Narrower, Narrower_Label, Sense_First, Upto, X0);
         end if;
         Y := Y + PART_GAP / 2;
      end Close_Sense;

      function Part_Label (Part : Natural) return Label_Name is
        (case Part is when 0 => Noun_Label, when 1 => Verb_Label, when 2 => Adjective_Label,
                      when others => Adverb_Label);

      Position, Start : Natural := 0;
      Present, Damaged : Boolean;
      Got : W.Item;
   begin
      State.Op_Count := 0;
      State.Scratch_Used := 0;

      case State.Status is
         when Unavailable =>
            declare
               Icon_Y : constant Natural := Y + M.Space_S;
               Text_X : constant Natural := Page_Margin + HERO_ICON_EDGE + M.Space_L;
               Bdg_W  : constant Natural := Wdg.Badge_Width (Label_Image (Unavailable_Badge_Label, 0));
            begin
               Add_Op (State, (Kind => Icon_Op, X => Page_Margin, Y => Icon_Y, W => HERO_ICON_EDGE,
                               Icon_Slot => Hero_Slot (Hero_Unavailable), others => <>));
               Add_Op (State, (Kind => Badge_Op, X => Text_X, Y => Icon_Y, W => Bdg_W,
                               Label => Unavailable_Badge_Label, others => <>));
               Y := Icon_Y + M.Compact_Row_Height + M.Space_S;
               Flow_Static (Missing_Style, Label_Image (Unavailable_Label, 0), Text_X);
               Flow_Static (Muted_Body_Style, Label_Image (Unavailable_Hint_Label, 0), Text_X);
               Y := Natural'Max (Y, Icon_Y + HERO_ICON_EDGE) + M.Space_M;
            end;

         when Not_A_Word =>
            declare
               Icon_Y : constant Natural := Y + M.Space_S;
               Text_X : constant Natural := Page_Margin + HERO_ICON_EDGE + M.Space_L;
            begin
               Add_Op (State, (Kind => Icon_Op, X => Page_Margin, Y => Icon_Y, W => HERO_ICON_EDGE,
                               Icon_Slot => Hero_Slot (Hero_Not_Found), others => <>));
               Y := Icon_Y + M.Space_S;
               Flow_Static (Muted_Body_Style, Label_Image (Not_A_Word_Label, 0), Text_X);
               Y := Natural'Max (Y, Icon_Y + HERO_ICON_EDGE) + M.Space_M;
            end;

         when Idle =>
            declare
               Icon_Y     : constant Natural := Y + M.Space_S;
               Text_X     : constant Natural := Page_Margin + HERO_ICON_EDGE + M.Space_L;
               Hero_Kind  : constant Hero_Icon_Kind :=
                 (if State.Current = Thesaurus_Mode then Hero_Thesaurus else Hero_Dictionary);
               Title_Lbl  : constant Label_Name :=
                 (if State.Current = Thesaurus_Mode then Welcome_Title_Thes_Label
                  else Welcome_Title_Dict_Label);
               Copy_Lbl   : constant Label_Name :=
                 (if State.Current = Thesaurus_Mode then Welcome_Thesaurus_Label else Welcome_Label);
            begin
               Add_Op (State, (Kind => Icon_Op, X => Page_Margin, Y => Icon_Y, W => HERO_ICON_EDGE,
                               Icon_Slot => Hero_Slot (Hero_Kind), others => <>));
               Y := Icon_Y + 2;
               Add_Op (State, (Kind => Text_Op, Style => Missing_Style, X => Text_X, Y => Y,
                               W => Emphasis_Text_Width (Label_Image (Title_Lbl, 0)),
                               Label => Title_Lbl, others => <>));
               Y := Y + Row;
               Flow_Static (Muted_Body_Style, Label_Image (Copy_Lbl, 0), Text_X);
               Y := Natural'Max (Y, Icon_Y + HERO_ICON_EDGE) + M.Space_M;
               Add_Op (State, (Kind => Rule_Op, X => Page_Margin, Y => Y, W => Right - Page_Margin,
                               others => <>));
               Y := Y + M.Space_M;
               Links_Of (W.Suggestion, Try_Label, 0, State.Store_Used, Page_Margin);
            end;

         when Found | Not_Found =>
            loop
               Start := Position;
               W.Next (State.Store (0 .. State.Store_Used - 1), Position, Present, Damaged, Got);
               exit when not Present;
               case Got.Kind is
                  when W.Query =>
                     Query_First := Got.First;
                     Query_Length := Got.Length;
                     Has_Query := True;
                  when W.Headword =>
                     Close_Sense (Start);
                     if Heads > 0 then Y := Y + SECTION_GAP; end if;
                     Heads := Heads + 1;
                     declare
                        Hdr_Kind : constant Header_Icon_Kind :=
                          (if State.Asked_Mode = Thesaurus_Mode then Header_Thesaurus
                           else Header_Dictionary);
                        Text_X   : constant Natural := Page_Margin + HEAD_ICON_EDGE + M.Space_S;
                        Word_W   : constant Natural :=
                          Emphasis_Text_Width (Store_Text (State, Got.First, Got.Length));
                     begin
                        Add_Op (State, (Kind => Icon_Op, X => Page_Margin, Y => Y, W => HEAD_ICON_EDGE,
                                        Icon_Slot => Header_Slot (Hdr_Kind), others => <>));
                        Head_Y := Y + (if HEAD_ICON_EDGE > UI_Text_Height
                                       then (HEAD_ICON_EDGE - UI_Text_Height) / 2 else 0);
                        Head_Right := Text_X + Word_W;
                        Add_Op (State, (Kind => Text_Op, Style => Headword_Style, X => Text_X, Y => Head_Y,
                                        W => Word_W, First => Got.First, Length => Got.Length,
                                        others => <>));
                        Add_Op (State, (Kind => Rule_Op, X => Page_Margin, Y => Y + HEAD_ICON_EDGE + M.Space_S,
                                        W => Right - Page_Margin, others => <>));
                        Y := Y + HEAD_ICON_EDGE + M.Space_S + M.Space_M;
                     end;
                     Number := 0;
                     Last_Part := Natural'Last;
                  when W.Sense_Total =>
                     declare
                        Count_N : constant Natural :=
                          Natural (W.Number (State.Store (0 .. State.Store_Used - 1), Got));
                        Count_W : constant Natural := UI_Text_Width (Label_Image (Senses_Label, Count_N));
                        Count_X : constant Natural :=
                          (if Head_Right + COUNT_GAP + Count_W <= Right
                           then Head_Right + COUNT_GAP
                           elsif Right > Count_W then Right - Count_W
                           else Page_Margin);
                     begin
                        Add_Op (State, (Style => Count_Style, X => Count_X, Y => Head_Y, W => Count_W,
                                        Label => Senses_Label, Number => Count_N, others => <>));
                     end;
                  when W.Sense_Start =>
                     Close_Sense (Start);
                     declare
                        Part : constant Natural :=
                          (if Got.Length = 1 then Natural (State.Store (Got.First)) else 0);
                     begin
                        if Part /= Last_Part then
                           if Last_Part /= Natural'Last then Y := Y + PART_GAP; end if;
                           Add_Op (State, (Style => Part_Style, X => Page_Margin, Y => Y,
                                           Label => Part_Label (Part), others => <>));
                           Y := Y + Row;
                           Last_Part := Part;
                        end if;
                     end;
                     Number := Number + 1;
                     Sense_Open := True;
                     Sense_First := Position;
                  when W.Definition =>
                     Add_Op (State, (Style => Number_Style, X => Page_Margin, Y => Y, Number => Number,
                                     others => <>));
                     Flow ((if State.Asked_Mode = Thesaurus_Mode then Muted_Body_Style else Body_Style),
                           Got.First, Got.Length, Page_Margin + NUMBER_WIDTH);
                  when W.Example =>
                     if State.Asked_Mode = Dictionary_Mode then
                        Flow (Example_Style, Got.First, Got.Length,
                              Page_Margin + NUMBER_WIDTH + EXAMPLE_INDENT, Quoted => True);
                     end if;
                  when others =>
                     null;
               end case;
            end loop;
            Close_Sense (State.Store_Used);
            if Heads = 0 and then Has_Query then
               declare
                  Icon_Y    : constant Natural := Y + M.Space_S;
                  Text_X    : constant Natural := Page_Margin + HERO_ICON_EDGE + M.Space_L;
                  Bdg_W     : constant Natural := Wdg.Badge_Width (Label_Image (Not_Found_Badge_Label, 0));
                  Query_Str : constant String := Store_Text (State, Query_First, Query_Length);
               begin
                  Add_Op (State, (Kind => Icon_Op, X => Page_Margin, Y => Icon_Y, W => HERO_ICON_EDGE,
                                  Icon_Slot => Hero_Slot (Hero_Not_Found), others => <>));
                  Add_Op (State, (Kind => Badge_Op, X => Text_X, Y => Icon_Y, W => Bdg_W,
                                  Label => Not_Found_Badge_Label, others => <>));
                  Y := Icon_Y + M.Compact_Row_Height + M.Space_S;
                  Flow_Static (Missing_Style, "No entry for """ & Query_Str & """", Text_X);
                  Y := Natural'Max (Y, Icon_Y + HERO_ICON_EDGE) + M.Space_M;
                  Add_Op (State, (Kind => Rule_Op, X => Page_Margin, Y => Y, W => Right - Page_Margin,
                                  others => <>));
                  Y := Y + M.Space_M;
                  Links_Of (W.Suggestion, Suggestions_Label, 0, State.Store_Used, Page_Margin);
               end;
            end if;
      end case;
      State.Content_Height := Y + BOTTOM_PAD;
      State.Laid_Out_Width := Width;
   end Lay_Out;

   ---------------------------------------------------------------------------
   --  Rendering helpers.
   ---------------------------------------------------------------------------
   function Max_Scroll (State : View_State) return Natural is
     (if State.Content_Height > State.Content.h then State.Content_Height - State.Content.h else 0);

   function Over_Link (State : View_State; X, Y : Natural) return Natural is
   begin
      if not Point_In_Rect (X, Y, State.Content) then return 0; end if;
      for Idx in 1 .. State.Op_Count loop
         declare
            O   : Op renames State.Ops (Idx);
            Top : constant Integer := State.Content.y + O.Y - State.Scroll;
         begin
            if O.Kind = Link_Op
              and then X >= State.Content.x + O.X and then X < State.Content.x + O.X + O.W
              and then Y >= Top and then Y < Top + Row
            then
               return Idx;
            end if;
         end;
      end loop;
      return 0;
   end Over_Link;

   procedure Draw_Nav_Arrow_Button
     (C        : Canvas;
      UI       : CuBit.UI.State.UI_State;
      Map      : in out Controls.Control_Map;
      Tips     : in out TT.Tip_Table;
      ID       : Controls.Control_ID;
      R        : Rect;
      Toolbar  : Rect;
      Colors   : Theme;
      Icon     : in out I.Icon_Object;
      Enabled  : Boolean;
      Name     : String;
      Shortcut : K.Chord)
   is
      Hot : constant Boolean :=
        Enabled and then UI.pointer.enabled and then Point_In_Rect (UI.pointer.x, UI.pointer.y, R);
      Act : Boolean := False;
      AX, AY : Natural;
   begin
      if Is_Empty (R) then
         return;
      end if;
      if Enabled then
         Controls.Add_Button (Map, ID, R, Toolbar);
         Act := Controls.Is_Active (Map, ID);
         Draw_Button_Frame
           (C, R, Colors,
            (if Act then Button_Pressed elsif Hot then Button_Hot else Button_Normal));
         Controls.Set_Shortcut (Map, ID, Shortcut);
         TT.Set (Tips, ID, Name, Shortcut);
      else
         Draw_Button (C, R, Colors, Button_Disabled, "");
      end if;
      Controls.Record_Semantic
        (Map, ID, Acc.Role_Button, R, Name,
         state    => (Disabled => not Enabled, others => False),
         shortcut => Shortcut);
      if R.w >= 16 and then R.h >= 16 then
         AX := R.x + (R.w - 16) / 2;
         AY := R.y + (R.h - 16) / 2 + (if Act then 1 else 0);
         I.Draw_Icon (C, (AX, AY, 16, 16), Icon, Enabled => Enabled, Use_Tint => False);
      end if;
   end Draw_Nav_Arrow_Button;

   procedure Draw_Page_Content
     (State  : in out View_State;
      C      : Canvas;
      Page   : Rect;
      Colors : Theme)
   is
      PC      : constant Canvas := With_Clip (C, Page);
      Dark    : constant Boolean := Is_Dark_Theme (Colors);
      Hovered : constant Natural :=
        (if MD.Is_Open (State.Help_Dialog) then 0
         else Over_Link (State, State.Hover_X, State.Hover_Y));
      Rule_Top : constant Color := (if Dark then Colors.edge else Colors.shadow);
      Rule_Bot : constant Color :=
        Blend (Colors.highlight, Colors.field, (if Dark then 24 else 160));
   begin
      Fill_Rect (C, Page, Colors.field);
      Current_View := State'Unrestricted_Access;
      for Idx in 1 .. State.Op_Count loop
         declare
            O   : Op renames State.Ops (Idx);
            Top : constant Integer := Page.y + O.Y - State.Scroll;
            X   : constant Natural := Page.x + O.X;
         begin
            case O.Kind is
               when Rule_Op =>
                  if Top >= Page.y and then Top + 1 < Page.y + Page.h then
                     Fill_Rect (PC, (X, Natural (Top), O.W, 1), Rule_Top);
                     Fill_Rect (PC, (X, Natural (Top) + 1, O.W, 1), Rule_Bot);
                  end if;

               when Icon_Op =>
                  if Top + Integer (O.W) > Page.y and then Top < Page.y + Page.h then
                     declare
                        Obj : constant BR.Icon_Object_Access := Lookup_Icon (O.Icon_Slot);
                     begin
                        if Obj /= null and then Top >= 0 then
                           I.Draw_Icon (PC, (X, Natural (Top), O.W, O.W), Obj.all, Use_Tint => False);
                        end if;
                     end;
                  end if;

               when Badge_Op =>
                  if Top + M.Compact_Row_Height > Page.y and then Top < Page.y + Page.h
                    and then Top >= 0
                  then
                     Wdg.Badge
                       (PC, (X, Natural (Top), O.W, M.Compact_Row_Height),
                        Colors, Label_Image (O.Label, 0), Wdg.Badge_Danger);
                  end if;

               when Text_Op | Static_Op | Link_Op =>
                  if Top + Row > Page.y and then Top < Page.y + Page.h then
                     declare
                        Txt : constant String := Op_Text (State, O);
                        Y   : constant Natural := Natural (Integer'Max (0, Top));
                        Hue : constant Color :=
                          (case O.Style is
                              when Headword_Style | Body_Style | Missing_Style => Colors.text,
                              when Part_Style | Link_Style => Colors.accent,
                              when Count_Style | Number_Style | Muted_Body_Style
                                 | Example_Style | Label_Style => Colors.muted);
                     begin
                        if Emphasis (O.Style) then
                           Draw_Emphasis_Text_Transparent (PC, X, Y, Txt, Hue);
                        else
                           if O.Open_Quote then
                              Draw_UI_Text_Transparent (PC, X - UI_Text_Width (""""), Y, """", Hue);
                           end if;
                           Draw_UI_Text_Transparent (PC, X, Y, Txt, Hue);
                           if O.Close_Quote then
                              Draw_UI_Text_Transparent (PC, X + O.W, Y, """", Hue);
                           end if;
                        end if;
                        if O.Kind = Link_Op and then Idx = Hovered then
                           Fill_Rect (PC, (X, Y + UI_Text_Height, O.W, 1), Colors.accent);
                        end if;
                     end;
                  end if;
            end case;
         end;
      end loop;
      Current_View := null;
   end Draw_Page_Content;

   procedure Draw_Shell
     (State  : in out View_State;
      C      : Canvas;
      Bounds : Rect;
      UI     : in out CuBit.UI.State.UI_State;
      Map    : in out Controls.Control_Map;
      Colors : Theme)
   is
      Text       : constant String := Ed.Content (State.Search);
      Can_Back   : constant Boolean := State.History_At > 1;
      Can_Fwd    : constant Boolean := State.History_At < State.History_Used;
      Toolbar, Back_R, Fwd_R, Field, Full_Page, Page, Scroll_R, Status_R : Rect;
      Result     : Widget_Result;
      pragma Warnings (Off, Result);
   begin
      B.Clear (State.Layout);
      B.Begin_App_Shell (State.Layout, Margin => M.Space_S, Spacing => M.Space_S);
         --  1. Machined Alloy Toolbar: Back, Forward, Search, optional Clear, Mode Switcher, Help.
         B.Begin_Toolbar (State.Layout, Id => TB_BOX_ID, Spacing => M.Space_S,
                          Pad_X => M.Space_S, Pad_Y => M.Space_S);
            B.Add_Block (State.Layout, NAV_B_BOX_ID, B.Fixed_Hint (NAV_WIDTH), B.Fixed_Hint (CONTROL_HEIGHT));
            B.Add_Block (State.Layout, NAV_F_BOX_ID, B.Fixed_Hint (NAV_WIDTH), B.Fixed_Hint (CONTROL_HEIGHT));
            B.Add_Block (State.Layout, FIELD_BOX_ID,
                         B.Expand_Hint (Minimum => 76, Preferred => 260),
                         B.Fixed_Hint (CONTROL_HEIGHT));
            if Text'Length > 0 then
               B.Add_Button (State.Layout, "Clear", B.Widget_Id (CLEAR_ID), Tone => B.Button_Quiet);
            end if;
            B.Add_Separator (State.Layout);
            BR.Add_Icon_Button
              (State.Layout, "Dictionary", B.Widget_Id (DICTIONARY_ID),
               Icon_Slot => Toolbar_Slot (Icon_Dictionary),
               Icon_Size => 16,
               Selected  => State.Current = Dictionary_Mode);
            BR.Add_Icon_Button
              (State.Layout, "Thesaurus", B.Widget_Id (THESAURUS_ID),
               Icon_Slot => Toolbar_Slot (Icon_Thesaurus),
               Icon_Size => 16,
               Selected  => State.Current = Thesaurus_Mode);
            B.Add_Context_Help
              (State.Layout, B.Widget_Id (HELP_ID),
               Title => "Dictionary & Thesaurus",
               Text  => "Offline English lexicon powered by WordNet 3.0 and SCOWL." & ASCII.LF
                        & "Type any word or inflection (such as ""geese"") to look it up live, "
                        & "and press Enter to save it to history. Click any highlighted synonym, "
                        & "antonym, or related word to follow it." & ASCII.LF
                        & "Shortcuts: Tab switches Dictionary/Thesaurus, Alt+Left/Right steps "
                        & "through history, and Esc clears the search field.");
         B.End_Box (State.Layout);

         --  2. Sunken Machined Alloy Page Well.
         B.Begin_Panel (State.Layout, Sunken => True, Padding => 2, Spacing => 0,
                        Width_Growth => B.Fill, Height_Growth => B.Fill);
            B.Add_Block (State.Layout, PAGE_BOX_ID,
                         B.Expand_Hint (Minimum => 120),
                         B.Expand_Hint (Minimum => 80),
                         Scrolls => True);
         B.End_Box (State.Layout);

         --  3. Quiet Status Bar with raised shortcut keycaps.
         B.Add_Status_Bar (State.Layout, STATUS_BOX_ID);
      B.End_Box (State.Layout);
      B.Arrange (State.Layout, Bounds);

      declare
         Extras : constant BR.Render_Extras :=
           (Icons            => Lookup_Icon'Unrestricted_Access,
            Badges           => null,
            Tips             => State.Tips'Unchecked_Access,
            Dialog           => State.Help_Dialog'Unchecked_Access,
            Help_Art         => State.Help_Art'Unchecked_Access,
            Full_Bounds      => Bounds,
            Activate_Help_ID => State.Activate_Help_ID,
            others => <>);
      begin
         Current_View := State'Unrestricted_Access;
         BR.Draw (C, UI, Map, State.Layout, Colors, Bounds, Retained_Input => True, Extras => Extras);
         Current_View := null;
         State.Activate_Help_ID := Controls.NO_CONTROL;
      end;

      Toolbar   := B.Bounds (State.Layout, TB_BOX_ID);
      Back_R    := B.Bounds (State.Layout, NAV_B_BOX_ID);
      Fwd_R     := B.Bounds (State.Layout, NAV_F_BOX_ID);
      Field     := B.Bounds (State.Layout, FIELD_BOX_ID);
      Full_Page := B.Bounds (State.Layout, PAGE_BOX_ID);
      Status_R  := B.Bounds (State.Layout, STATUS_BOX_ID);

      --  Toolbar custom controls (Back, Forward, Search) with full A11y & tooltips.
      Draw_Nav_Arrow_Button
        (C, UI, Map, State.Tips, BACK_ID, Back_R, Toolbar, Colors,
         Icon => State.Toolbar_Icons (Icon_Arrow_Back), Enabled => Can_Back, Name => "Back",
         Shortcut => K."+" (K.Alt, K.Left));
      Draw_Nav_Arrow_Button
        (C, UI, Map, State.Tips, FORWARD_ID, Fwd_R, Toolbar, Colors,
         Icon => State.Toolbar_Icons (Icon_Arrow_Fwd), Enabled => Can_Fwd, Name => "Forward",
         Shortcut => K."+" (K.Alt, K.Right));

      if not Is_Empty (Field) then
         declare
            Placeholder : constant String :=
              (if State.Current = Thesaurus_Mode then "Find synonyms" else "Look up a word");
         begin
            Controls.Add (Map, SEARCH_ID, Field, Toolbar, Pointer_Text);
            Controls.Record_Semantic
              (Map, SEARCH_ID, Acc.Role_Text_Field, Field, Placeholder,
               value => Text,
               state => (Focused => not MD.Is_Open (State.Help_Dialog), others => False));
            Draw_Text_Edit_Field
              (C, Field, Colors, Text,
               Ed.Cursor (State.Search) - 1,
               Ed.Selection_First (State.Search) - 1,
               Ed.Selection_Last (State.Search) - 1,
               focused     => not MD.Is_Open (State.Help_Dialog),
               hot         => False,
               placeholder => Placeholder);
         end;
      end if;

      TT.Set (State.Tips, DICTIONARY_ID, "Definitions and examples", K."+" (K.Tab));
      TT.Set (State.Tips, THESAURUS_ID, "Synonyms, antonyms, and relations", K."+" (K.Tab));
      if Text'Length > 0 then
         TT.Set (State.Tips, CLEAR_ID, "Clear search", K."+" (K.Escape));
      end if;

      --  Page layout with auto-hiding scrollbar.
      if not Is_Empty (Full_Page) then
         if State.Laid_Out_Width /= Full_Page.w or else State.Laid_Out_Height /= Full_Page.h then
            Lay_Out (State, Full_Page.w);
            State.Needs_Scrollbar :=
              State.Content_Height > Full_Page.h and then Full_Page.w > SCROLLBAR_WIDTH + 80;
            if State.Needs_Scrollbar then
               Lay_Out (State, Full_Page.w - SCROLLBAR_WIDTH);
            end if;
            State.Laid_Out_Width := Full_Page.w;
            State.Laid_Out_Height := Full_Page.h;
         end if;

         if State.Needs_Scrollbar then
            Page := (Full_Page.x, Full_Page.y, Full_Page.w - SCROLLBAR_WIDTH, Full_Page.h);
            Scroll_R := (Full_Page.x + Full_Page.w - SCROLLBAR_WIDTH, Full_Page.y, SCROLLBAR_WIDTH, Full_Page.h);
         else
            Page := Full_Page;
            Scroll_R := (others => 0);
            State.Scroll := 0;
         end if;

         State.Content := Page;
         State.Scroll := Natural'Min (State.Scroll, Max_Scroll (State));

         if State.Needs_Scrollbar then
            Fill_Rect (C, Scroll_R, Colors.field);
            Wdg.Vertical_Scrollbar
              (C, UI, Map, SCROLL_ID, Scroll_R, Bounds, Colors,
               0, (if State.Content_Height > 0 then State.Content_Height - 1 else 0),
               State.Scroll, Result, Positive'Max (1, Page.h),
               retainedInput => True,
               wheelArea     => Full_Page,
               wheelStep     => WHEEL_ROWS * Row);
            State.Scroll := Natural'Min (State.Scroll, Max_Scroll (State));
         end if;

         Draw_Page_Content (State, C, Page, Colors);
      end if;

      --  Quiet status bar with raised shortcut keycaps (lead only for exceptions).
      declare
         Hints : SL.Line;
         Lead  : constant String :=
           (case State.Status is
               when Idle | Found => "",
               when Not_Found    => "Not in the lexicon",
               when Unavailable  => "Lexicon unavailable",
               when Not_A_Word   => "Not a word");
      begin
         SL.Clear (Hints);
         SL.Add_Hint (Hints, K."+" (K.Tab), "Switch mode");
         SL.Add_Hint (Hints, K."+" (K.Escape), "Clear");
         SL.Add_Hint (Hints, K."+" (K.Alt, K.Left), "Back");
         SL.Add_Hint (Hints, K."+" (K.Alt, K.Right), "Forward");
         SL.Draw (C, Status_R, Colors, Lead, Hints, "WordNet 3.0 · SCOWL");
      end;
   end Draw_Shell;

   procedure Render
     (State : in out View_State; C : CuBit.UI.Canvas; Bounds : CuBit.UI.Rect;
      UI : in out CuBit.UI.State.UI_State; Map : in out Controls.Control_Map)
   is
      Colors : constant Theme := Current_Theme;
   begin
      if not State.Icons_Loaded then
         Load_Icons (State);
      end if;

      CuBit.UI.State.Begin_Frame (UI);
      Controls.Clear (Map);
      TT.Clear (State.Tips);
      Fill_Rect (C, Bounds, Colors.face);

      if MD.Is_Open (State.Help_Dialog) then
         declare
            Idle_UI : CuBit.UI.State.UI_State;
            Bg_Map  : Controls.Control_Map;
         begin
            Draw_Shell (State, C, Bounds, Idle_UI, Bg_Map, Colors);
         end;
         --  Keep Map clear while modal is open so background controls never overlap it.
         Controls.Clear (Map);
         MD.Draw (C, State.Help_Dialog, Bounds, Colors, UI.pointer.x, UI.pointer.y);
      else
         Draw_Shell (State, C, Bounds, UI, Map, Colors);
         if MD.Is_Open (State.Help_Dialog) then
            --  Opened on this frame via Context_Help.Button click/activation.
            Controls.Clear (Map);
            MD.Draw (C, State.Help_Dialog, Bounds, Colors, UI.pointer.x, UI.pointer.y);
         else
            TT.Draw (C, State.Tip, State.Tips, Bounds, Colors);
         end if;
      end if;

      CuBit.UI.State.Finish_Frame (UI);
   end Render;

   ---------------------------------------------------------------------------
   --  Events.
   ---------------------------------------------------------------------------
   function Chord_Of (Item : Event) return K.Chord is
      Base : constant K.Key :=
        (case Item.Key is
            when Enter     => K.Enter,
            when Escape    => K.Escape,
            when Tab       => K.Tab,
            when Space     => K.Space,
            when Backspace => K.Backspace,
            when Delete    => K.Delete,
            when Left      => K.Left,
            when Right     => K.Right,
            when Up        => K.Up,
            when Down      => K.Down,
            when Page_Up   => K.Page_Up,
            when Page_Down => K.Page_Down,
            when Home      => K.Home,
            when End_Key   => K.End_Key,
            when No_Key    => K.Unknown);
      Mods : constant K.Modifier_Set :=
        [K.Shift => Item.Shift, K.Ctrl => Item.Control, K.Alt => Item.Alt, K.Super => False];
   begin
      if Base = K.Unknown then
         return K.No_Chord;
      end if;
      return (Modifiers => Mods, Pressed => Base);
   end Chord_Of;

   procedure Handle
     (State : in out View_State; Item : Event; Map : in out Controls.Control_Map; Redraw : out Boolean)
   is
      Changed : Boolean := False;
      Tip_Dmg : Rect;
      pragma Warnings (Off, Tip_Dmg);

      procedure Edited is
      begin
         Show (State, Ed.Content (State.Search));
      end Edited;

      procedure Scroll_By (Delta_Pixels : Integer) is
      begin
         State.Scroll := Natural (Integer'Max (0, Integer'Min (Integer (Max_Scroll (State)),
                                                              Integer (State.Scroll) + Delta_Pixels)));
      end Scroll_By;
   begin
      Redraw := True;

      --  Route all input to open contextual help modal first.
      if MD.Is_Open (State.Help_Dialog) then
         declare
            Ans : MD.Answer;
            pragma Warnings (Off, Ans);
         begin
            case Item.Kind is
               when Resize =>
                  State.Width := Item.X;
                  State.Height := Item.Y;
                  State.Laid_Out_Width := 0;
                  State.Laid_Out_Height := 0;
                  MD.Layout (State.Help_Dialog, (0, 0, State.Width, State.Height));
               when Key_Event =>
                  MD.Handle_Key (State.Help_Dialog, Chord_Of (Item), Ans);
               when Pointer_Event =>
                  MD.Handle_Pointer (State.Help_Dialog, Item.Action, Item.X, Item.Y, Ans);
               when Text_Event | Wheel =>
                  Redraw := False;
            end case;
         end;
         return;
      end if;

      case Item.Kind is
         when Resize =>
            State.Width := Item.X;
            State.Height := Item.Y;
            State.Laid_Out_Width := 0;
            State.Laid_Out_Height := 0;
         when Text_Event =>
            TT.Dismiss (State.Tip, Tip_Dmg);
            if Item.Character_Value in ' ' .. '~' then
               Ed.Insert (State.Search, [1 => Item.Character_Value], Changed);
               if Changed then Edited; end if;
            end if;
         when Key_Event =>
            TT.Dismiss (State.Tip, Tip_Dmg);
            case Item.Key is
               when Enter => Remember (State);
               when Escape =>
                  Ed.Select_All (State.Search);
                  Ed.Backspace (State.Search, Changed);
                  if Changed then Edited; end if;
               when Backspace =>
                  Ed.Backspace (State.Search, Changed);
                  if Changed then Edited; end if;
               when Delete =>
                  Ed.Delete_Forward (State.Search, Changed);
                  if Changed then Edited; end if;
               when Left =>
                  if Item.Alt then
                     if State.History_At > 1 then Go (State, State.History_At - 1); end if;
                  else Ed.Move (State.Search, (if Item.Control then Ed.Move_Word_Left else Ed.Move_Left), Item.Shift);
                  end if;
               when Right =>
                  if Item.Alt then
                     if State.History_At < State.History_Used then Go (State, State.History_At + 1); end if;
                  else Ed.Move (State.Search, (if Item.Control then Ed.Move_Word_Right else Ed.Move_Right), Item.Shift);
                  end if;
               when Home =>
                  if Item.Control then State.Scroll := 0; else Ed.Move (State.Search, Ed.Move_Start, Item.Shift); end if;
               when End_Key =>
                  if Item.Control then State.Scroll := Max_Scroll (State);
                  else Ed.Move (State.Search, Ed.Move_End, Item.Shift);
                  end if;
               when Up => Scroll_By (-Row);
               when Down => Scroll_By (Row);
               when Page_Up => Scroll_By (-Integer (Natural'Max (Row, State.Content.h - Row)));
               when Page_Down => Scroll_By (Natural'Max (Row, State.Content.h - Row));
               when Tab =>
                  Set_Mode (State, (if State.Current = Dictionary_Mode then Thesaurus_Mode else Dictionary_Mode));
               when Space =>
                  Ed.Insert (State.Search, " ", Changed);
                  if Changed then Edited; end if;
               when No_Key => Redraw := False;
            end case;
         when Wheel =>
            TT.Dismiss (State.Tip, Tip_Dmg);
            Scroll_By (-(Item.Steps * WHEEL_ROWS * Row));
         when Pointer_Event =>
            declare
               Target : constant Controls.Control_ID := Controls.Hit (Map, Item.X, Item.Y);
               Link   : constant Natural := Over_Link (State, Item.X, Item.Y);
               Was    : constant Natural := Over_Link (State, State.Hover_X, State.Hover_Y);
            begin
               State.Hover_X := Item.X;
               State.Hover_Y := Item.Y;
               case Item.Action is
                  when Controls.Pointer_Press =>
                     TT.Dismiss (State.Tip, Tip_Dmg);
                     State.Pressed_Link := Link;
                     State.Pressed_Control := Target;
                  when Controls.Pointer_Release =>
                     if Target = BACK_ID and then Controls.Take_Activated (Map, Target) then
                        if State.History_At > 1 then Go (State, State.History_At - 1); end if;
                     elsif Target = FORWARD_ID and then Controls.Take_Activated (Map, Target) then
                        if State.History_At < State.History_Used then Go (State, State.History_At + 1); end if;
                     elsif Target = CLEAR_ID and then Controls.Take_Activated (Map, Target) then
                        Ed.Select_All (State.Search);
                        Ed.Backspace (State.Search, Changed);
                        if Changed then Edited; end if;
                     elsif Target = DICTIONARY_ID and then State.Pressed_Control = DICTIONARY_ID then
                        Set_Mode (State, Dictionary_Mode);
                     elsif Target = THESAURUS_ID and then State.Pressed_Control = THESAURUS_ID then
                        Set_Mode (State, Thesaurus_Mode);
                     elsif Target = HELP_ID and then State.Pressed_Control = HELP_ID then
                        State.Activate_Help_ID := HELP_ID;
                     elsif Link > 0 and then Link = State.Pressed_Link then
                        Remember (State);
                        Look_Up (State, Op_Text (State, State.Ops (Link)));
                     end if;
                     State.Pressed_Link := 0;
                     State.Pressed_Control := Controls.NO_CONTROL;
                  when Controls.Pointer_Move =>
                     Redraw := Link /= Was or else Target = SCROLL_ID;
                  when Controls.Pointer_Cancel =>
                     State.Pressed_Link := 0;
                     State.Pressed_Control := Controls.NO_CONTROL;
               end case;
            end;
      end case;
   end Handle;

   ---------------------------------------------------------------------------
   --  Tooltips, modal state, and HIG layout audit.
   ---------------------------------------------------------------------------
   function Help_Open (State : View_State) return Boolean is
     (MD.Is_Open (State.Help_Dialog));

   procedure Pointer_Moved
     (State  : in out View_State;
      Map    : Controls.Control_Map;
      X, Y   : Natural;
      Now_Ms : Unsigned_64;
      Damage : out Rect)
   is
   begin
      if MD.Is_Open (State.Help_Dialog) then
         Damage := (others => 0);
         return;
      end if;
      TT.Pointer_At (State.Tip, State.Tips, Map, X, Y, Now_Ms, Damage);
   end Pointer_Moved;

   function Next_Tooltip_Deadline (State : View_State) return Unsigned_64 is
     (TT.Next_Deadline (State.Tip));

   procedure Tick_Tooltip
     (State  : in out View_State;
      Now_Ms : Unsigned_64;
      Damage : out Rect)
   is
   begin
      TT.Tick (State.Tip, State.Tips, Now_Ms, Damage);
   end Tick_Tooltip;

   procedure Dismiss_Tooltip (State : in out View_State; Damage : out Rect) is
   begin
      TT.Dismiss (State.Tip, Damage);
   end Dismiss_Tooltip;

   function Audit_Layout
     (State             : View_State;
      Map               : Controls.Control_Map;
      A11y              : Acc.Snapshot;
      Check_Truncations : Boolean := True) return CuBit.UI.Test_Audit.Layout_Audit_Result
   is
   begin
      return CuBit.UI.Test_Audit.Audit_Layout
        (State.Layout, Map, A11y, Check_Truncations => Check_Truncations);
   end Audit_Layout;

   ---------------------------------------------------------------------------
   --  Queries.
   ---------------------------------------------------------------------------
   function Status (State : View_State) return Lookup_Status is (State.Status);
   function Query (State : View_State) return String is (Ed.Content (State.Search));
   function Current_Mode (State : View_State) return Mode is (State.Current);
   function Headword (State : View_State) return String is
   begin
      if State.Status /= Found then
         return "";
      end if;
      for Idx in 1 .. State.Op_Count loop
         if State.Ops (Idx).Style = Headword_Style and then State.Ops (Idx).Label = No_Label then
            return Op_Text (State, State.Ops (Idx));
         end if;
      end loop;
      return "";
   end Headword;

   function Senses (State : View_State) return Natural is (State.Sense_Total);

   function Links (State : View_State) return Natural is
      N : Natural := 0;
   begin
      for Idx in 1 .. State.Op_Count loop
         if State.Ops (Idx).Kind = Link_Op then N := N + 1; end if;
      end loop;
      return N;
   end Links;

   function Nth_Link (State : View_State; Index : Positive) return Natural is
      N : Natural := 0;
   begin
      for Idx in 1 .. State.Op_Count loop
         if State.Ops (Idx).Kind = Link_Op then
            N := N + 1;
            if N = Index then return Idx; end if;
         end if;
      end loop;
      return 0;
   end Nth_Link;

   function Link_Text (State : View_State; Index : Positive) return String is
     (if Nth_Link (State, Index) = 0 then "" else Op_Text (State, State.Ops (Nth_Link (State, Index))));

   function Link_Area (State : View_State; Index : Positive) return CuBit.UI.Rect is
      Idx : constant Natural := Nth_Link (State, Index);
   begin
      if Idx = 0 then return (others => 0); end if;
      declare
         O   : Op renames State.Ops (Idx);
         Top : constant Integer := State.Content.y + O.Y - State.Scroll;
      begin
         if Top < State.Content.y or else Top + Row > State.Content.y + State.Content.h then
            return (others => 0);
         end if;
         return (State.Content.x + O.X, Natural (Top), O.W, Row);
      end;
   end Link_Area;

   function Can_Go_Back (State : View_State) return Boolean is (State.History_At > 1);
end Dictionary_Views;
