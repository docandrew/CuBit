pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with System;
with Client_Canvas_Geometry;
with CuBit.CVIF.Codec;
with CuBit.Fonts;
with CuBit.Keys;
with CuBit.UI_Metrics;
with CuBit.UI.Accessibility;
with CuBit.UI.Boxes;
with CuBit.UI.Boxes.Render;
with CuBit.UI.Context_Help;
with CuBit.UI.Controls;
with CuBit.UI.Editor;
with CuBit.UI.Icons;
with CuBit.UI.Keycaps;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Status_Lines;
with CuBit.UI.Surfaces;
with CuBit.UI.Symbols;
with CuBit.UI.Tooltips;
with CuBit.UI.Vector_Icons;
with CuBit.UI.Widgets;
with Calc_Balls;
with Calc_History;
with Calc_Symbols;
with Calc_Syntax;
with Calc_Words;

package body Calc_Shells is
   use CuBit.UI;
   package A11y     renames CuBit.UI.Accessibility;
   package B        renames CuBit.UI.Boxes;
   package BR       renames CuBit.UI.Boxes.Render;
   package Codec    renames CuBit.CVIF.Codec;
   package Controls renames CuBit.UI.Controls;
   package Editor   renames CuBit.UI.Editor;
   package I        renames CuBit.UI.Icons;
   package K        renames CuBit.Keys;
   package Keys     renames CuBit.Keys;
   package M        renames CuBit.UI_Metrics;
   package MD       renames CuBit.UI.Message_Dialogs;
   package Menus    renames CuBit.UI.Menus;
   package SL       renames CuBit.UI.Status_Lines;
   package TT       renames CuBit.UI.Tooltips;
   package VI       renames CuBit.UI.Vector_Icons;
   package W        renames CuBit.UI.Widgets;

   use type K.Modifier, K.Modifier_Set, K.Key, K.Chord;
   use type Menus.Text;
   use type Codec.Decode_Status;
   use type MD.Answer;
   use type Calc_Engine.Failure_Kind;
   use type Calc_Format.Decimal_Form;
   use type Calc_History.Text_Access;
   use type Calc.Mode_Member;
   use type Calc.Angle_Member;
   use type Calc.Word_Member;
   use type Calc.Base_Member;
   use type System.Address;

   ---------------------------------------------------------------------------
   --  Geometry (logical pixels from CuBit.UI_Metrics; Boxes arranges all).

   MENU_BAR_HEIGHT    : constant := M.Menu_Bar_Height;
   MENU_ROW_HEIGHT    : constant := M.Row_Height;
   MENU_MINIMUM_WIDTH : constant := 13 * M.Base_Em;
   MENU_BASE          : constant := 1;
   STATUS_HEIGHT      : constant := M.Compact_Row_Height;

   SHELL_MARGIN       : constant := M.Space_S;
   SHELL_SPACING      : constant := M.Space_S;
   PANEL_PAD          : constant := M.Space_S;
   TOOLBAR_PAD_X      : constant := M.Space_S + 2;
   TOOLBAR_PAD_Y      : constant := M.Space_XS + 1;
   TOOLBAR_HEIGHT     : constant := B.Context_Help_Target_Size + 2 * TOOLBAR_PAD_Y;

   --  Keypad button geometry (grid stretches buttons evenly to fill width).
   BUTTON_WIDTH       : constant := 3 * M.Base_Em + M.Space_M;
   BUTTON_HEIGHT      : constant := M.Control_Height + 1;
   KEY_GAP            : constant := M.Space_S;

   ENTRY_HEIGHT       : constant := M.Control_Height;
   ENTRY_INSET        : constant := 6;
   --  The big result readout: 2x UI face.
   BIG_NUMERATOR      : constant := 2;
   BIG_DENOMINATOR    : constant := 1;
   BIG_HEIGHT         : constant := BIG_NUMERATOR * M.Line_Height / BIG_DENOMINATOR;
   --  Digits on the pad: 1.25x UI face.
   KEY_NUMERATOR      : constant := 5;
   KEY_DENOMINATOR    : constant := 4;
   SECONDARY_HEIGHT   : constant := M.Default_Badge_Height;

   --  Programmer mode: 4 base rows + 4 bit rows (16 bits per row).
   BASE_ROW_HEIGHT    : constant := M.Line_Height;
   BASE_LABEL_WIDTH   : constant := 36;
   BIT_ROW_HEIGHT     : constant := M.Line_Height;
   BITS_PER_ROW       : constant := 16;
   BITS_PER_NIBBLE    : constant := 4;
   NIBBLE_GAP         : constant := 5;
   BIT_LABEL_WIDTH    : constant := 22;
   UNBOUNDED_BITS     : constant := 64;
   BIT_ROWS           : constant := UNBOUNDED_BITS / BITS_PER_ROW;

   --  History tape row geometry.
   ROW_HEIGHT         : constant := 2 * M.Line_Height + M.Space_XS;
   ROW_INSET          : constant := M.Space_M;
   DOUBLE_CLICK_MS    : constant := 400;

   --  F1 full reference modal geometry.
   HELP_WIDTH         : constant := 21 * M.Base_Em;
   HELP_LINE          : constant := M.Line_Height;

   --  Key symbols (Calc_Symbols).
   SYMBOL_BOX         : constant := 14;
   WIDE_SYMBOL_BOX    : constant := 18;
   STROKE_NUMERATOR   : constant := 3;
   STROKE_DENOMINATOR : constant := 2;
   MAXIMUM_STATUS     : constant := 160;

   --  Calculator identity teal accent (matches system.ccl launcher entry).
   APP_COLOR          : constant Color := 16#12A58F#;
   WHITE              : constant Color := 16#FFFFFF#;
   ALPHA_SHIFT        : constant := 24;
   RGB_MASK           : constant Color := 16#FFFFFF#;

   ---------------------------------------------------------------------------
   --  Disjoint Widget / Control IDs (1..80 reserved for Menus).

   Menu_Area_ID       : constant B.Widget_Id := 100;
   Toolbar_ID         : constant B.Widget_Id := 101;
   Mode_Seg_ID        : constant B.Widget_Id := 110;  --  110 .. 112 (Std|Sci|Prog)
   Copy_Btn_ID        : constant B.Widget_Id := 115;
   Help_Btn_ID        : constant B.Widget_Id := 116;
   History_Panel_ID   : constant B.Widget_Id := 119;
   History_Area_ID    : constant B.Widget_Id := 120;
   Display_Panel_ID   : constant B.Widget_Id := 125;
   Angle_Seg_ID       : constant B.Widget_Id := 130;  --  130 .. 132 (RAD|DEG|GRAD)
   Word_Seg_ID        : constant B.Widget_Id := 135;  --  135 .. 139 (8|16|32|64|Unb)
   Signed_Toggle_ID   : constant B.Widget_Id := 142;
   Entry_Area_ID      : constant B.Widget_Id := 145;
   Readout_Panel_ID   : constant B.Widget_Id := 146;
   Big_Area_ID        : constant B.Widget_Id := 147;
   Secondary_Area_ID  : constant B.Widget_Id := 148;
   Bases_Area_ID      : constant B.Widget_Id := 150;
   Base_Row_Base_ID   : constant Controls.Control_ID := 151;  --  151 .. 154
   Bits_Area_ID       : constant B.Widget_Id := 160;
   Pad_Panel_ID       : constant B.Widget_Id := 165;
   Status_ID          : constant B.Widget_Id := 170;
   Pad_Key_Base_ID    : constant B.Widget_Id := 200;  --  200 .. 250

   --  Cached CVIF icon slots.
   Slot_Calc_Icon     : constant Natural := 1;
   Slot_Copy_Icon     : constant Natural := 2;
   Slot_Hero_Icon     : constant Natural := 3;

   HELP_DIALOG_TITLE  : constant String := "Calculator";
   HELP_DIALOG_TEXT   : constant String :=
     "Exact rational, scientific, and programmer calculator." & ASCII.LF
     & "Standard computes exact fractions and big integers (try 2/3 + 1/6 or 100!). "
     & "Scientific displays approximations (~) with guaranteed error bounds. "
     & "Programmer adds HEX/DEC/OCT/BIN rows and an interactive bit grid (Tab)." & ASCII.LF
     & "Shortcuts: Ctrl+1/2/3 switch mode, Enter evaluates, Up/Down recall history, "
     & "Ctrl+C copies exact result, Ctrl+Shift+C copies decimal, F1 opens the full key guide.";

   ---------------------------------------------------------------------------
   --  Modes and their options.

   function Base_Of (Item : Calc.Base_Member) return Calc_Format.Display_Base is
     (case Item is
         when Calc.Decimal => 10, when Calc.Hexadecimal => 16, when Calc.Octal => 8, when Calc.Binary => 2);
   function Prefix (Item : Calc.Base_Member) return String is
     (case Item is
         when Calc.Decimal => "", when Calc.Hexadecimal => "0x", when Calc.Octal => "0o",
         when Calc.Binary => "0b");
   function Base_Caption (Item : Calc.Base_Member) return String is
     (case Item is
         when Calc.Decimal => "DEC", when Calc.Hexadecimal => "HEX", when Calc.Octal => "OCT",
         when Calc.Binary => "BIN");
   function Base_Accessible_Name (Item : Calc.Base_Member) return String is
     (case Item is
         when Calc.Decimal => "Decimal base", when Calc.Hexadecimal => "Hexadecimal base",
         when Calc.Octal => "Octal base", when Calc.Binary => "Binary base");
   function Word_Caption (Item : Calc.Word_Member) return String is
     (case Item is
         when Calc.Unbounded => "unbounded", when Calc.Bits_8 => "8-bit", when Calc.Bits_16 => "16-bit",
         when Calc.Bits_32 => "32-bit", when Calc.Bits_64 => "64-bit");
   function Mode_Index (Item : Calc.Mode_Member) return Natural is
     (case Item is
         when Calc.Standard => 0, when Calc.Scientific => 1, when Calc.Programmer => 2);
   function Mode_From_Index (Index : Natural) return Calc.Mode_Member is
     (case Index is
         when 0 => Calc.Standard, when 1 => Calc.Scientific, when others => Calc.Programmer);
   function Angle_Index (Item : Calc.Angle_Member) return Natural is
     (case Item is
         when Calc.Radians => 0, when Calc.Degrees => 1, when Calc.Gradians => 2);
   function Word_Index (Item : Calc.Word_Member) return Natural is
     (case Item is
         when Calc.Bits_8 => 0, when Calc.Bits_16 => 1, when Calc.Bits_32 => 2,
         when Calc.Bits_64 => 3, when Calc.Unbounded => 4);

   type Base_Order is array (Positive range <>) of Calc.Base_Member;
   BASE_ROWS : constant Base_Order := [Calc.Hexadecimal, Calc.Decimal, Calc.Octal, Calc.Binary];

   function Next (Item : Calc.Angle_Member) return Calc.Angle_Member is
     (if Item = Calc.Angle_Member'Last then Calc.Angle_Member'First else Calc.Angle_Member'Succ (Item));
   function Next (Item : Calc.Word_Member) return Calc.Word_Member is
     (if Item = Calc.Word_Member'Last then Calc.Word_Member'First else Calc.Word_Member'Succ (Item));
   function Next (Item : Calc.Base_Member) return Calc.Base_Member is
     (if Item = Calc.Base_Member'Last then Calc.Base_Member'First else Calc.Base_Member'Succ (Item));

   ---------------------------------------------------------------------------
   --  Commands and menus.

   type Command is
     (No_Command, Clear_History_Command, Quit_Command,
      Copy_Result_Command, Copy_Decimal_Command, Copy_Expression_Command, Paste_Command, Select_All_Command,
      Clear_Entry_Command,
      Standard_Command, Scientific_Command, Programmer_Command, Fraction_First_Command,
      Places_10_Command, Places_20_Command, Places_50_Command, Places_100_Command,
      Radians_Command, Degrees_Command, Gradians_Command,
      Bits_8_Command, Bits_16_Command, Bits_32_Command, Bits_64_Command, Unbounded_Command, Signed_Command,
      Hexadecimal_Command, Decimal_Command, Octal_Command, Binary_Command,
      Help_Command);
   subtype Mode_Command is Command range Standard_Command .. Programmer_Command;
   subtype Places_Command is Command range Places_10_Command .. Places_100_Command;
   subtype Angle_Command is Command range Radians_Command .. Gradians_Command;
   subtype Word_Command is Command range Bits_8_Command .. Unbounded_Command;
   subtype Base_Command is Command range Hexadecimal_Command .. Binary_Command;
   type Menu_Name is (Calculator_Menu, Edit_Menu, View_Menu, Options_Menu, Help_Menu);

   function Menu_Of (Item : Command) return Menu_Name is
     (case Item is
         when No_Command | Clear_History_Command | Quit_Command => Calculator_Menu,
         when Copy_Result_Command .. Clear_Entry_Command => Edit_Menu,
         when Standard_Command .. Places_100_Command => View_Menu,
         when Radians_Command .. Binary_Command => Options_Menu,
         when Help_Command => Help_Menu);
   function Caption (Item : Command) return String is
     (case Item is
         when No_Command => "",
         when Clear_History_Command => "Clear History",
         when Quit_Command => "Quit",
         when Copy_Result_Command => "Copy Result",
         when Copy_Decimal_Command => "Copy as Decimal",
         when Copy_Expression_Command => "Copy Expression",
         when Paste_Command => "Paste",
         when Select_All_Command => "Select All",
         when Clear_Entry_Command => "Clear Entry",
         when Standard_Command => "Standard",
         when Scientific_Command => "Scientific",
         when Programmer_Command => "Programmer",
         when Fraction_First_Command => "Fractions First",
         when Places_10_Command => "10 Decimal Places",
         when Places_20_Command => "20 Decimal Places",
         when Places_50_Command => "50 Decimal Places",
         when Places_100_Command => "100 Decimal Places",
         when Radians_Command => "Radians",
         when Degrees_Command => "Degrees",
         when Gradians_Command => "Gradians",
         when Bits_8_Command => "8-bit Word",
         when Bits_16_Command => "16-bit Word",
         when Bits_32_Command => "32-bit Word",
         when Bits_64_Command => "64-bit Word",
         when Unbounded_Command => "Unbounded",
         when Signed_Command => "Signed",
         when Hexadecimal_Command => "Hexadecimal",
         when Decimal_Command => "Decimal",
         when Octal_Command => "Octal",
         when Binary_Command => "Binary",
         when Help_Command => "Keys and Functions");
   function Shortcut (Item : Command) return Keys.Chord is
     (case Item is
         when Clear_History_Command => (K.Ctrl + K.L),
         when Quit_Command => (K.Ctrl + K.Q),
         when Copy_Result_Command => (K.Ctrl + K.C),
         when Copy_Decimal_Command => (K.Ctrl + K.Shift + K.C),
         when Paste_Command => (K.Ctrl + K.V),
         when Select_All_Command => (K.Ctrl + K.A),
         when Clear_Entry_Command => (+K.Escape),
         when Standard_Command => (K.Ctrl + K.Digit_1),
         when Scientific_Command => (K.Ctrl + K.Digit_2),
         when Programmer_Command => (K.Ctrl + K.Digit_3),
         when Fraction_First_Command => (K.Ctrl + K.D),
         when Signed_Command => (K.Ctrl + K.S),
         when Help_Command => (+K.F1),
         when others => Keys.No_Chord);
   function Starts_Group (Item : Command) return Boolean is
     (Item in Quit_Command | Paste_Command | Clear_Entry_Command | Fraction_First_Command | Places_10_Command
            | Bits_8_Command | Signed_Command | Hexadecimal_Command);
   function Title (Item : Menu_Name) return String is
     (case Item is
         when Calculator_Menu => "Calculator", when Edit_Menu => "Edit", when View_Menu => "View",
         when Options_Menu => "Options", when Help_Menu => "Help");
   function Places_Of (Item : Places_Command) return Calc_Format.Places_Count is
     (case Item is
         when Places_10_Command => 10, when Places_20_Command => 20, when Places_50_Command => 50,
         when Places_100_Command => 100);
   function Mode_Of (Item : Mode_Command) return Calc.Mode_Member is
     (case Item is
         when Standard_Command => Calc.Standard, when Scientific_Command => Calc.Scientific,
         when Programmer_Command => Calc.Programmer);
   function Angle_Of (Item : Angle_Command) return Calc.Angle_Member is
     (case Item is
         when Radians_Command => Calc.Radians, when Degrees_Command => Calc.Degrees,
         when Gradians_Command => Calc.Gradians);
   function Word_Of (Item : Word_Command) return Calc.Word_Member is
     (case Item is
         when Bits_8_Command => Calc.Bits_8, when Bits_16_Command => Calc.Bits_16,
         when Bits_32_Command => Calc.Bits_32, when Bits_64_Command => Calc.Bits_64,
         when Unbounded_Command => Calc.Unbounded);
   function Base_Of (Item : Base_Command) return Calc.Base_Member is
     (case Item is
         when Hexadecimal_Command => Calc.Hexadecimal, when Decimal_Command => Calc.Decimal,
         when Octal_Command => Calc.Octal, when Binary_Command => Calc.Binary);

   type Command_Texts is array (Command) of Menus.Text;
   type Title_Texts is array (Menu_Name) of Menus.Text;
   Captions : Command_Texts := [others => null];
   Titles   : Title_Texts   := [others => null];
   Menu_Popup_Width : Positive := MENU_MINIMUM_WIDTH;

   function Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) - Character'Pos ('A') + Character'Pos ('a')) else C);

   procedure Prepare_Menu_Texts is
   begin
      if Titles (Menu_Name'First) /= null then
         return;
      end if;
      for Item in Menu_Name loop
         Titles (Item) := new String'(Title (Item));
      end loop;
      for Cmd in Command range Clear_History_Command .. Command'Last loop
         Captions (Cmd) := new String'(Caption (Cmd));
      end loop;
   end Prepare_Menu_Texts;

   ---------------------------------------------------------------------------
   --  The pads.

   type Pad_Key is
     (Clear_Pad, Erase_Pad, Open_Pad, Close_Pad, Comma_Pad, Power_Pad, Divide_Pad, Times_Pad, Minus_Pad, Plus_Pad,
      Equals_Pad, Root_Pad, Factorial_Pad, Pi_Pad, Euler_Pad, Ans_Pad, Point_Pad, Modulo_Pad,
      Zero_Pad, One_Pad, Two_Pad, Three_Pad, Four_Pad, Five_Pad, Six_Pad, Seven_Pad, Eight_Pad, Nine_Pad,
      A_Pad, B_Pad, C_Pad, D_Pad, E_Pad, F_Pad,
      Sine_Pad, Cosine_Pad, Tangent_Pad, Arcsine_Pad, Arccosine_Pad, Arctangent_Pad, Ln_Pad, Log_Pad, Exp_Pad,
      And_Pad, Or_Pad, Xor_Pad, Not_Pad, Shift_Left_Pad, Shift_Right_Pad, Rotate_Left_Pad, Rotate_Right_Pad);
   subtype Digit_Pad is Pad_Key range Zero_Pad .. F_Pad;
   subtype Function_Pad is Pad_Key range Sine_Pad .. Exp_Pad;
   subtype Bitwise_Pad is Pad_Key range And_Pad .. Rotate_Right_Pad;
   subtype Operator_Pad is Pad_Key with Static_Predicate =>
     Operator_Pad in Divide_Pad | Times_Pad | Minus_Pad | Plus_Pad | Power_Pad | Modulo_Pad;
   subtype Large_Pad is Pad_Key with Static_Predicate =>
     Large_Pad in Digit_Pad | Point_Pad | Open_Pad | Close_Pad | Comma_Pad | Clear_Pad | Power_Pad
                | Factorial_Pad | Euler_Pad;

   function Pad_Button_ID (K : Pad_Key) return B.Widget_Id is
     (Pad_Key_Base_ID + Pad_Key'Pos (K));

   function Label (K : Pad_Key) return String is
     (case K is
         when Clear_Pad => "C", when Erase_Pad => "del", when Open_Pad => "(", when Close_Pad => ")",
         when Comma_Pad => ",", when Power_Pad => "^", when Divide_Pad => "/", when Times_Pad => "*",
         when Minus_Pad => "-", when Plus_Pad => "+", when Equals_Pad => "=", when Root_Pad => "sqrt",
         when Factorial_Pad => "!", when Pi_Pad => "pi", when Euler_Pad => "e", when Ans_Pad => "ans",
         when Point_Pad => ".", when Modulo_Pad => "mod",
         when Zero_Pad => "0", when One_Pad => "1", when Two_Pad => "2", when Three_Pad => "3",
         when Four_Pad => "4", when Five_Pad => "5", when Six_Pad => "6", when Seven_Pad => "7",
         when Eight_Pad => "8", when Nine_Pad => "9",
         when A_Pad => "A", when B_Pad => "B", when C_Pad => "C", when D_Pad => "D", when E_Pad => "E",
         when F_Pad => "F",
         when Sine_Pad => "sin", when Cosine_Pad => "cos", when Tangent_Pad => "tan", when Arcsine_Pad => "asin",
         when Arccosine_Pad => "acos", when Arctangent_Pad => "atan", when Ln_Pad => "ln", when Log_Pad => "log",
         when Exp_Pad => "exp",
         when And_Pad => "&", when Or_Pad => "|", when Xor_Pad => "xor", when Not_Pad => "~",
         when Shift_Left_Pad => "<<", when Shift_Right_Pad => ">>", when Rotate_Left_Pad => "rotl",
         when Rotate_Right_Pad => "rotr");

   function Caption (K : Pad_Key; Mode : Calc.Mode_Member) return String is
     (case K is
         when Clear_Pad => (if Mode = Calc.Programmer then "AC" else "C"),
         when Factorial_Pad => "n!", when Power_Pad => "x^y",
         when And_Pad => "AND", when Or_Pad => "OR", when Xor_Pad => "XOR", when Not_Pad => "NOT",
         when Rotate_Left_Pad => "ROL", when Rotate_Right_Pad => "ROR",
         when others => Label (K));

   function Accessible_Name (K : Pad_Key) return String is
     (case K is
         when Clear_Pad => "Clear", when Erase_Pad => "Backspace",
         when Open_Pad => "Open parenthesis", when Close_Pad => "Close parenthesis",
         when Comma_Pad => "Comma", when Power_Pad => "Power",
         when Divide_Pad => "Divide", when Times_Pad => "Multiply",
         when Minus_Pad => "Subtract", when Plus_Pad => "Add",
         when Equals_Pad => "Equals", when Root_Pad => "Square root",
         when Factorial_Pad => "Factorial", when Pi_Pad => "Pi",
         when Euler_Pad => "Euler's number", when Ans_Pad => "Previous answer",
         when Point_Pad => "Decimal point", when Modulo_Pad => "Modulo",
         when Sine_Pad => "Sine", when Cosine_Pad => "Cosine", when Tangent_Pad => "Tangent",
         when Arcsine_Pad => "Arcsine", when Arccosine_Pad => "Arccosine", when Arctangent_Pad => "Arctangent",
         when Ln_Pad => "Natural logarithm", when Log_Pad => "Base-10 logarithm", when Exp_Pad => "Exponential",
         when And_Pad => "Bitwise AND", when Or_Pad => "Bitwise OR", when Xor_Pad => "Bitwise XOR",
         when Not_Pad => "Bitwise NOT", when Shift_Left_Pad => "Shift left",
         when Shift_Right_Pad => "Shift right", when Rotate_Left_Pad => "Rotate left",
         when Rotate_Right_Pad => "Rotate right",
         when Digit_Pad => Label (K));

   function Inserts (K : Pad_Key) return String is
     (case K is
         when Root_Pad | Function_Pad | Rotate_Left_Pad | Rotate_Right_Pad => Label (K) & "(",
         when And_Pad | Or_Pad | Xor_Pad | Shift_Left_Pad | Shift_Right_Pad | Modulo_Pad => " " & Label (K) & " ",
         when Clear_Pad | Erase_Pad | Equals_Pad => "",
         when others => Label (K));
   function Has_Symbol (K : Pad_Key) return Boolean is
     (K in Divide_Pad | Times_Pad | Minus_Pad | Plus_Pad | Root_Pad | Pi_Pad | Erase_Pad | Equals_Pad);
   function Symbol_Of (K : Pad_Key) return Calc_Symbols.Symbol is
     (case K is
         when Divide_Pad => Calc_Symbols.Divide_Symbol, when Times_Pad => Calc_Symbols.Times_Symbol,
         when Minus_Pad => Calc_Symbols.Minus_Symbol, when Plus_Pad => Calc_Symbols.Plus_Symbol,
         when Root_Pad => Calc_Symbols.Root_Symbol, when Pi_Pad => Calc_Symbols.Pi_Symbol,
         when Erase_Pad => Calc_Symbols.Erase_Symbol, when others => Calc_Symbols.Equals_Symbol);
   function Digit_Value (K : Digit_Pad) return Natural is (Pad_Key'Pos (K) - Pad_Key'Pos (Zero_Pad));

   type Key_Grid is array (Natural range <>, Natural range <>) of Pad_Key;
   STANDARD_PAD : constant Key_Grid :=
     [[Clear_Pad, Open_Pad, Close_Pad, Power_Pad, Divide_Pad],
      [Seven_Pad, Eight_Pad, Nine_Pad, Times_Pad, Root_Pad],
      [Four_Pad, Five_Pad, Six_Pad, Minus_Pad, Factorial_Pad],
      [One_Pad, Two_Pad, Three_Pad, Plus_Pad, Pi_Pad],
      [Zero_Pad, Point_Pad, Erase_Pad, Ans_Pad, Equals_Pad]];
   SCIENTIFIC_PAD : constant Key_Grid :=
     [[Sine_Pad, Arcsine_Pad, Clear_Pad, Open_Pad, Close_Pad, Power_Pad, Divide_Pad],
      [Cosine_Pad, Arccosine_Pad, Seven_Pad, Eight_Pad, Nine_Pad, Times_Pad, Root_Pad],
      [Tangent_Pad, Arctangent_Pad, Four_Pad, Five_Pad, Six_Pad, Minus_Pad, Factorial_Pad],
      [Ln_Pad, Exp_Pad, One_Pad, Two_Pad, Three_Pad, Plus_Pad, Pi_Pad],
      [Log_Pad, Euler_Pad, Zero_Pad, Point_Pad, Erase_Pad, Ans_Pad, Equals_Pad]];
   PROGRAMMER_PAD : constant Key_Grid :=
     [[And_Pad, Or_Pad, Xor_Pad, Not_Pad, Clear_Pad, Erase_Pad],
      [Shift_Left_Pad, Shift_Right_Pad, Rotate_Left_Pad, Rotate_Right_Pad, Open_Pad, Close_Pad],
      [A_Pad, B_Pad, Seven_Pad, Eight_Pad, Nine_Pad, Divide_Pad],
      [C_Pad, D_Pad, Four_Pad, Five_Pad, Six_Pad, Times_Pad],
      [E_Pad, F_Pad, One_Pad, Two_Pad, Three_Pad, Minus_Pad],
      [Modulo_Pad, Comma_Pad, Zero_Pad, Ans_Pad, Equals_Pad, Plus_Pad]];

   function Grid (Mode : Calc.Mode_Member) return Key_Grid is
     (case Mode is
         when Calc.Standard => STANDARD_PAD, when Calc.Scientific => SCIENTIFIC_PAD,
         when Calc.Programmer => PROGRAMMER_PAD);
   function Pad_Rows (Mode : Calc.Mode_Member) return Positive is (Grid (Mode)'Length (1));
   function Pad_Columns (Mode : Calc.Mode_Member) return Positive is (Grid (Mode)'Length (2));

   --  Heights derived from the exact Boxes tree metrics so every mode fits
   --  cleanly at both default and minimum window sizes.
   function Pad_Panel_Height (Mode : Calc.Mode_Member) return Positive is
     (Pad_Rows (Mode) * BUTTON_HEIGHT + (Pad_Rows (Mode) - 1) * KEY_GAP + 2 * PANEL_PAD);

   function Display_Panel_Height (Mode : Calc.Mode_Member) return Positive is
      Readout_H : constant Positive := BIG_HEIGHT + SECONDARY_HEIGHT + 2 * PANEL_PAD;
      Strip_H   : constant Natural := (if Mode = Calc.Standard then 0 else M.Control_Height + M.Space_XS);
      Prog_H    : constant Natural :=
        (if Mode = Calc.Programmer
         then BASE_ROWS'Length * BASE_ROW_HEIGHT + M.Space_XS
              + BIT_ROWS * BIT_ROW_HEIGHT + M.Space_XS
         else 0);
   begin
      return 2 * PANEL_PAD + Strip_H + ENTRY_HEIGHT + M.Space_XS + Readout_H + Prog_H;
   end Display_Panel_Height;

   function History_Rows (Mode : Calc.Mode_Member) return Positive is
     (if Mode = Calc.Programmer then 2 else 2);

   function Size_Of (Mode : Calc.Mode_Member) return Window_Size is
      Shell_Chrome : constant Positive :=
        MENU_BAR_HEIGHT + 2 * SHELL_MARGIN + 3 * SHELL_SPACING + TOOLBAR_HEIGHT
        + Display_Panel_Height (Mode) + Pad_Panel_Height (Mode) + STATUS_HEIGHT + 2 * M.Space_XS;
      Min_W : constant Positive :=
        (case Mode is
            when Calc.Standard   => 336,
            when Calc.Scientific => 420,
            when Calc.Programmer => 408);
      Pref_W : constant Positive :=
        (case Mode is
            when Calc.Standard   => 336,
            when Calc.Scientific => 456,
            when Calc.Programmer => 424);
   begin
      return (Width          => Pref_W,
              Height         => Shell_Chrome + History_Rows (Mode) * ROW_HEIGHT,
              Minimum_Width  => Min_W,
              Minimum_Height => Shell_Chrome + ROW_HEIGHT);
   end Size_Of;

   ---------------------------------------------------------------------------
   --  Mode strip chips (rendered via Machined Alloy Segmented / Toggle widgets).

   type Chip is
     (Radians_Chip, Degrees_Chip, Gradians_Chip, Bits_8_Chip, Bits_16_Chip, Bits_32_Chip, Bits_64_Chip,
      Unbounded_Chip, Signed_Chip);
   subtype Angle_Chip is Chip range Radians_Chip .. Gradians_Chip;
   subtype Word_Chip is Chip range Bits_8_Chip .. Unbounded_Chip;
   function Angle_Of (Item : Angle_Chip) return Calc.Angle_Member is
     (case Item is
         when Radians_Chip => Calc.Radians, when Degrees_Chip => Calc.Degrees, when Gradians_Chip => Calc.Gradians);
   function Word_Of (Item : Word_Chip) return Calc.Word_Member is
     (case Item is
         when Bits_8_Chip => Calc.Bits_8, when Bits_16_Chip => Calc.Bits_16, when Bits_32_Chip => Calc.Bits_32,
         when Bits_64_Chip => Calc.Bits_64, when Unbounded_Chip => Calc.Unbounded);
   SIGNED_TEXT   : constant String := "Signed";
   UNSIGNED_TEXT : constant String := "Unsigned";

   function Segment_Rect (Whole : Rect; Count : Positive; Index : Natural) return Rect is
      Seg_W : constant Natural := Whole.w / Count;
      Rem_W : constant Natural := Whole.w mod Count;
      X     : Natural := Whole.x;
   begin
      if Is_Empty (Whole) or else Index >= Count then
         return (others => 0);
      end if;
      for I in 0 .. Index - 1 loop
         X := X + Seg_W + (if I < Rem_W then 1 else 0);
      end loop;
      return (X, Whole.y, Seg_W + (if Index < Rem_W then 1 else 0), Whole.h);
   end Segment_Rect;

   ---------------------------------------------------------------------------
   --  State.

   type Text_Access is access String;
   procedure Release is new Ada.Unchecked_Deallocation (String, Text_Access);
   procedure Set (Into : in out Text_Access; Value : String);

   SHOWN_CHARACTERS : constant := 256;
   function Head (Text : String) return String is
     (Text (Text'First .. Text'First + Natural'Min (Text'Length, SHOWN_CHARACTERS) - 1));
   function Tail (Text : String) return String is
     (Text (Text'Last - Natural'Min (Text'Length, SHOWN_CHARACTERS) + 1 .. Text'Last));
   function Head (Text : Calc_History.Text_Access) return String is (if Text = null then "" else Head (Text.all));
   function Tail (Text : Calc_History.Text_Access) return String is (if Text = null then "" else Tail (Text.all));
   function Length (Text : Calc_History.Text_Access) return Natural is (if Text = null then 0 else Text'Length);

   type Key_Artwork is record
      Ink    : Color := 0;
      Stroke : Natural := 0;
      Image  : VI.Raster_Cache (VI.Cache_Size (WIDE_SYMBOL_BOX + 1));
   end record;
   type Key_Art_Array is array (Calc_Symbols.Symbol) of Key_Artwork;

   type Shell_State is limited record
      Key_Art          : Key_Art_Array;
      Host             : access Host_Type;
      Config           : Settings;
      Choice           : CCL_Calc_Options.Choice;
      Field            : Editor.Edit_State;
      History          : Calc_History.History;
      Places           : Calc_Format.Places_Count := 20;
      Fraction_First   : Boolean := True;
      Preview          : Calc_History.Texts;
      Has_Preview      : Boolean := False;
      Preview_Own      : Boolean := False;
      Failure          : Calc_Engine.Failure_Kind := Calc_Engine.No_Failure;
      Failure_Column   : Natural := 0;
      Recall           : Natural := 0;
      Draft            : Text_Access;
      Selected         : Natural := 0;
      Scroll           : Natural := 0;
      Entry_Scroll     : Natural := 0;
      Bounds           : Rect := (others => 0);
      --  Boxes layout tree and arranged region cache.
      Layout           : B.Tree (Capacity => 192, Text_Capacity => 4_096);
      Menu_Area, History_Area, Display_Area, Entry_Area, Big_Area, Secondary_Area,
        Bases_Area, Bits_Area, Pad_Area, Status_Area : Rect := (others => 0);
      --  Keypad hover / press state.
      Hot_Key          : Pad_Key := Clear_Pad;
      Pressed_Key      : Pad_Key := Clear_Pad;
      Hot              : Boolean := False;
      Pressed          : Boolean := False;
      Pressed_Toolbar  : B.Widget_Id := B.No_Id;
      --  Programmer mode bit field focus.
      Bit_Focus        : Boolean := False;
      Bit_Cursor       : Natural := 0;
      --  Toolkit UI state, controls, menus, tooltips, help modal, and icons.
      UI               : CuBit.UI.State.UI_State;
      Map              : Controls.Control_Map;
      A11y_Snap        : aliased A11y.Snapshot;
      Menu_Model       : Menus.Model;
      Menu             : Menus.Menu_State;
      Menu_Block_Release : Boolean := False;
      Popup_Area       : Rect := (others => 0);
      Calc_Icon        : aliased I.Icon_Object (24);
      Copy_Icon        : aliased I.Icon_Object (24);
      Hero_Icon        : aliased I.Icon_Object (32);
      Tips             : aliased TT.Tip_Table;
      Tip              : TT.Tooltip;
      Help_Dialog      : aliased MD.Dialog;
      Help_Art         : aliased CuBit.UI.Context_Help.Cache;
      Activate_Help_ID : Controls.Control_ID := Controls.NO_CONTROL;
      --  Status feedback.
      Status           : String (1 .. MAXIMUM_STATUS) := [others => ' '];
      Status_Length    : Natural := 0;
      Status_Failure   : Boolean := False;
      Status_Transient : Boolean := False;
      Help_On          : Boolean := False;
      Quit             : Boolean := False;
      Size_Wanted      : Boolean := False;
      Dirty            : Rect := (others => 0);
      Last_Click_Ms    : Unsigned_64 := 0;
      Last_Click_Row   : Natural := 0;
      Paste_Pending    : Boolean := False;
      Paste_Buffer     : Text_Access;
      Theme_Seen       : Theme;
   end record;

   Current_Shell : Shell_State_Access := null;

   function Lookup_Icon (Slot : Natural) return BR.Icon_Object_Access is
   begin
      if Current_Shell = null then
         return null;
      end if;
      case Slot is
         when Slot_Calc_Icon => return Current_Shell.Calc_Icon'Unchecked_Access;
         when Slot_Copy_Icon => return Current_Shell.Copy_Icon'Unchecked_Access;
         when Slot_Hero_Icon => return Current_Shell.Hero_Icon'Unchecked_Access;
         when others         => return null;
      end case;
   end Lookup_Icon;

   procedure Load_Isometric_Icons (S : in out Shell_State) is
      Pack   : Codec.Pack_View;
      Status : Codec.Decode_Status;

      procedure Load_One (Obj : in out I.Icon_Object; Name : String) is
         Found : Boolean := False;
         St    : Codec.Decode_Status;
      begin
         if Status = Codec.OK then
            I.Load_From_Pack_Name (Obj, CuBit.UI.Symbols.Bytes, Pack, Name, Found, St);
            if not (Found and then St = Codec.OK) then
               I.Clear (Obj);
            end if;
         end if;
      end Load_One;
   begin
      Codec.Inspect_Pack (CuBit.UI.Symbols.Bytes, Pack, Status);
      Load_One (S.Calc_Icon, "calculator");
      Load_One (S.Copy_Icon, "clipboard");
      Load_One (S.Hero_Icon, "calculator");
   end Load_Isometric_Icons;

   procedure Set (Into : in out Text_Access; Value : String) is
   begin
      Release (Into);
      Into := new String'(Value);
   end Set;

   function Mode (S : Shell_State) return Calc.Mode_Member is (S.Choice.Mode);
   function Programmer (S : Shell_State) return Boolean is (S.Choice.Mode = Calc.Programmer);
   function Engine_Options (S : Shell_State) return Calc_Engine.Options is
     (CCL_Calc_Options.Engine_Options (S.Choice));
   function View_Bits (S : Shell_State) return Positive is
     (if Calc_Words.Width (Engine_Options (S).Word) = 0 then UNBOUNDED_BITS
      else Calc_Words.Width (Engine_Options (S).Word));

   procedure Damage (S : in out Shell_State; Area : Rect) is
   begin
      if not Is_Empty (Area) then
         S.Dirty := (if Is_Empty (S.Dirty) then Area else Union_Rect (S.Dirty, Area));
      end if;
   end Damage;

   procedure Damage_All (S : in out Shell_State) is
   begin
      Damage (S, S.Bounds);
   end Damage_All;

   procedure Say
     (S         : in out Shell_State;
      Message   : String;
      Failure   : Boolean := False;
      Transient : Boolean := True)
   is
      Len : constant Natural := Natural'Min (Message'Length, MAXIMUM_STATUS);
   begin
      S.Status (1 .. Len) := Message (Message'First .. Message'First + Len - 1);
      S.Status_Length := Len;
      S.Status_Failure := Failure;
      S.Status_Transient := Transient;
      Damage (S, S.Status_Area);
   end Say;

   function Ready_Message (S : Shell_State) return String is
     (case Mode (S) is
         when Calc.Standard   => "Enter evaluates, exactly",
         when Calc.Scientific => "Every digit shown is guaranteed",
         when Calc.Programmer => "Tab: the bits by keyboard");

   function Image (Value : Natural) return String is
      Text : constant String := Natural'Image (Value);
   begin
      return Text (Text'First + 1 .. Text'Last);
   end Image;

   ---------------------------------------------------------------------------
   --  Colours.

   function Channel (C : Color; Shift : Natural) return Natural is
     (Natural (Shift_Right (C, Shift) and 16#FF#));
   function Mix (A, B : Color; Share : Natural) return Color is
      function Part (Shift : Natural) return Color is
        (Color ((Channel (A, Shift) * (100 - Share) + Channel (B, Shift) * Share) / 100));
   begin
      return Shift_Left (Part (16), 16) or Shift_Left (Part (8), 8) or Part (0);
   end Mix;
   function Dark (Colors : Theme) return Boolean is (Is_Dark_Theme (Colors));

   ---------------------------------------------------------------------------
   --  Results & Exception Badges.

   NO_TEXTS : constant Calc_History.Texts := (others => <>);

   function Current (S : Shell_State) return Calc_History.Texts is
     (if S.Has_Preview and then S.Preview_Own then S.Preview
      elsif S.Has_Preview and then Calc_History.Count (S.History) > 0 then Calc_History.Shown (S.History, 1)
      else NO_TEXTS);

   function Incomplete (S : Shell_State) return Boolean is
     (S.Failure in Calc_Engine.Expected_Operand | Calc_Engine.Unclosed_Parenthesis | Calc_Engine.Empty_Expression);

   function Has_Error_Badge (S : Shell_State) return Boolean is
     (S.Failure /= Calc_Engine.No_Failure and then not Incomplete (S));

   function Error_Badge_Text (Kind : Calc_Engine.Failure_Kind) return String is
     (case Kind is
         when Calc_Engine.Too_Large      => "Overflow",
         when Calc_Engine.Outside_Domain => "Domain Error",
         when others                     => "Error");

   function Has_Wrapped_Badge (S : Shell_State) return Boolean is
     (not Has_Error_Badge (S)
      and then S.Failure = Calc_Engine.No_Failure
      and then Programmer (S)
      and then Current (S).Wrapped);

   function Can_Copy (S : Shell_State) return Boolean is
     (Editor.Selected_Text (S.Field)'Length > 0 or else Calc_History.Count (S.History) > 0);

   function Based_Text (T : Calc_History.Texts; Base : Calc.Base_Member; Bare : Boolean := False) return String is
      Digits_Text : constant Calc_History.Text_Access :=
        (case Base is
            when Calc.Decimal => T.Fraction, when Calc.Hexadecimal => T.Hexadecimal,
            when Calc.Octal => T.Octal, when Calc.Binary => T.Binary);
      Shown : constant String := Tail (Digits_Text);
   begin
      if not T.Programmer or else Shown'Length = 0 then
         return "";
      elsif Bare or else Base = Calc.Decimal then
         return Shown;
      elsif Shown (Shown'First) = '-' then
         return "-" & Prefix (Base) & Shown (Shown'First + 1 .. Shown'Last);
      end if;
      return Prefix (Base) & Shown;
   end Based_Text;

   function Primary_Of (S : Shell_State; T : Calc_History.Texts) return String is
      Rounded : constant Boolean := T.Form in Calc_Format.Rounded | Calc_Format.Scientific_Rounded;
   begin
      if T.Decimal = null then
         return "";
      elsif T.Programmer and then Programmer (S) then
         return Based_Text (T, S.Choice.Base, Bare => True);
      elsif not T.Exact or else T.Whole or else not S.Fraction_First then
         return Head (T.Decimal) & (if Rounded or else Length (T.Decimal) > SHOWN_CHARACTERS then "..." else "");
      end if;
      return Head (T.Fraction) & (if Length (T.Fraction) > SHOWN_CHARACTERS then "..." else "");
   end Primary_Of;

   function Digit_Count (Text : Calc_History.Text_Access) return Natural is
     (if Text = null or else Text'Length = 0 then 0
      else Text'Length - (if Text (Text'First) = '-' then 1 else 0));

   function Secondary_Of (S : Shell_State; T : Calc_History.Texts) return String is
      Rounded : constant Boolean := T.Form in Calc_Format.Rounded | Calc_Format.Scientific_Rounded;
      Word : constant String := Word_Caption (S.Choice.Word) & (if S.Choice.Signed then " signed" else " unsigned");
   begin
      if T.Decimal = null then
         return "";
      elsif not T.Exact then
         return "approximate: error <= " & Head (T.Bound);
      elsif T.Programmer and then Programmer (S) then
         return (if T.Wrapped then Word & " word" else "exact, " & Word);
      elsif T.Whole then
         return "exact integer" & (if Digit_Count (T.Decimal) > SHOWN_CHARACTERS / 8
                                   then ", " & Image (Digit_Count (T.Decimal)) & " digits" else "");
      elsif S.Fraction_First then
         return Head (T.Decimal) & (if Rounded or else Length (T.Decimal) > SHOWN_CHARACTERS then "..." else "");
      end if;
      return Head (T.Fraction) & (if Length (T.Fraction) > SHOWN_CHARACTERS then "..." else "");
   end Secondary_Of;

   function Preview_Primary (S : Shell_State) return String is
     (if not S.Has_Preview then ""
      elsif Current (S).Decimal = null then "0"
      else Primary_Of (S, Current (S)));

   ---------------------------------------------------------------------------
   --  Canonical CuBit.UI.Boxes Layout Tree.

   procedure Build_Layout (S : in out Shell_State) is
      M_Mode   : constant Calc.Mode_Member := Mode (S);
      G        : constant Key_Grid := Grid (M_Mode);
      Sign_W   : constant B.Extent :=
        Natural'Max (W.Toggle_Button_Width (SIGNED_TEXT), W.Toggle_Button_Width (UNSIGNED_TEXT));
   begin
      B.Clear (S.Layout);
      if Is_Empty (S.Bounds) then
         return;
      end if;

      B.Begin_Column
        (S.Layout, Spacing => 0, Margin => 0,
         Width_Growth => B.Fill, Height_Growth => B.Fill);
         --  Menu bar block at top (drawn last via Menus.Draw so popups float above all).
         B.Add_Block
           (S.Layout, Menu_Area_ID,
            B.Expand_Hint (Minimum => 200),
            B.Fixed_Hint (MENU_BAR_HEIGHT));

         --  Main Machined Alloy App Shell.
         B.Begin_App_Shell (S.Layout, Margin => SHELL_MARGIN, Spacing => SHELL_SPACING);
            --  1. Top Toolbar: Isometric calculator icon, mode switcher, Copy button, Contextual Help.
            B.Begin_Toolbar
              (S.Layout, Id => Toolbar_ID,
               Spacing => M.Space_S, Pad_X => TOOLBAR_PAD_X, Pad_Y => TOOLBAR_PAD_Y);
               B.Add_Icon (S.Layout, Slot_Calc_Icon, Edge => 20);
               B.Add_Segmented (S.Layout, "Std|Sci|Prog", Mode_Index (M_Mode), Mode_Seg_ID);
               B.Add_Glue (S.Layout);
               BR.Add_Icon_Button
                 (S.Layout, "", Copy_Btn_ID,
                  Icon_Slot       => Slot_Copy_Icon,
                  Icon_Size       => 16,
                  Enabled         => Can_Copy (S),
                  Accessible_Name => "Copy result");
               B.Add_Context_Help
                 (S.Layout, Help_Btn_ID,
                  Title => HELP_DIALOG_TITLE,
                  Text  => HELP_DIALOG_TEXT);
            B.End_Box (S.Layout);

            --  2. History Tape (sunken well expanding to take available height).
            B.Begin_Panel
              (S.Layout, Id => History_Panel_ID, Sunken => True,
               Padding => M.Space_XS, Spacing => 0,
               Width_Growth => B.Fill, Height_Growth => B.Fill);
               B.Add_Block
                 (S.Layout, History_Area_ID,
                  B.Expand_Hint (Minimum => 160),
                  B.Expand_Hint (Minimum => ROW_HEIGHT),
                  Scrolls => True);
            B.End_Box (S.Layout);

            --  3. Display Panel: mode strip, expression input, sunken live readout, bases & bits.
            B.Begin_Panel
              (S.Layout, Id => Display_Panel_ID, Sunken => False,
               Padding => PANEL_PAD, Spacing => M.Space_XS,
               Width_Growth => B.Fill, Height_Growth => B.From_Content);
               if M_Mode = Calc.Scientific then
                  B.Begin_Row (S.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                     B.Add_Label (S.Layout, "Angle", B.Muted_Text);
                     B.Add_Segmented (S.Layout, "RAD|DEG|GRAD", Angle_Index (S.Choice.Angle), Angle_Seg_ID);
                     B.Add_Glue (S.Layout);
                  B.End_Box (S.Layout);
               elsif M_Mode = Calc.Programmer then
                  B.Begin_Flow_Row
                    (S.Layout, Spacing => M.Space_S, Row_Spacing => M.Space_XS, Align => B.Align_Center);
                     B.Add_Label (S.Layout, "Bits", B.Muted_Text);
                     B.Add_Segmented (S.Layout, "8|16|32|64|Unb", Word_Index (S.Choice.Word), Word_Seg_ID);
                     B.Add_Block
                       (S.Layout, Signed_Toggle_ID,
                        B.Fixed_Hint (Sign_W),
                        B.Fixed_Hint (M.Control_Height));
                  B.End_Box (S.Layout);
               end if;

               B.Add_Block
                 (S.Layout, Entry_Area_ID,
                  B.Expand_Hint (Minimum => 160),
                  B.Fixed_Hint (ENTRY_HEIGHT));

               --  High-contrast sunken readout well.
               B.Begin_Panel
                 (S.Layout, Id => Readout_Panel_ID, Sunken => True,
                  Padding => PANEL_PAD, Spacing => 0,
                  Width_Growth => B.Fill, Height_Growth => B.From_Content);
                  B.Add_Block
                    (S.Layout, Big_Area_ID,
                     B.Expand_Hint (Minimum => 160),
                     B.Fixed_Hint (BIG_HEIGHT));
                  B.Begin_Row (S.Layout, Spacing => M.Space_S, Align => B.Align_Center, Width_Growth => B.Fill);
                     if Has_Error_Badge (S) then
                        B.Add_Badge (S.Layout, Error_Badge_Text (S.Failure), B.Badge_Danger);
                     elsif Has_Wrapped_Badge (S) then
                        B.Add_Badge (S.Layout, "Wrapped", B.Badge_Danger);
                     end if;
                     B.Add_Block
                       (S.Layout, Secondary_Area_ID,
                        B.Expand_Hint (Minimum => 80),
                        B.Fixed_Hint (SECONDARY_HEIGHT));
                  B.End_Box (S.Layout);
               B.End_Box (S.Layout);

               if M_Mode = Calc.Programmer then
                  B.Add_Block
                    (S.Layout, Bases_Area_ID,
                     B.Expand_Hint (Minimum => 160),
                     B.Fixed_Hint (BASE_ROWS'Length * BASE_ROW_HEIGHT));
                  B.Add_Block
                    (S.Layout, Bits_Area_ID,
                     B.Expand_Hint (Minimum => 160),
                     B.Fixed_Hint (BIT_ROWS * BIT_ROW_HEIGHT));
               end if;
            B.End_Box (S.Layout);

            --  4. Machined Alloy 3D Beveled Keypad Grid.
            B.Begin_Panel
              (S.Layout, Id => Pad_Panel_ID, Sunken => False,
               Padding => PANEL_PAD, Spacing => 0,
               Width_Growth => B.Fill, Height_Growth => B.From_Content);
               B.Begin_Grid
                 (S.Layout, Columns => Pad_Columns (M_Mode),
                  Spacing => KEY_GAP, Row_Spacing => KEY_GAP, Margin => 0,
                  Width_Growth => B.Fill, Height_Growth => B.From_Content);
                  for Row in G'Range (1) loop
                     for Column in G'Range (2) loop
                        B.Add_Block
                          (S.Layout, Pad_Button_ID (G (Row, Column)),
                           B.Expand_Hint (Minimum => 36, Preferred => BUTTON_WIDTH),
                           B.Fixed_Hint (BUTTON_HEIGHT));
                     end loop;
                  end loop;
               B.End_Box (S.Layout);
            B.End_Box (S.Layout);
         B.End_Box (S.Layout);

         --  5. Quiet Status Bar with raised shortcut keycaps.
         B.Add_Status_Bar (S.Layout, Status_ID);
      B.End_Box (S.Layout);

      B.Arrange (S.Layout, S.Bounds);

      S.Menu_Area      := B.Bounds (S.Layout, Menu_Area_ID);
      S.History_Area   := B.Bounds (S.Layout, History_Area_ID);
      S.Display_Area   := B.Bounds (S.Layout, Display_Panel_ID);
      S.Entry_Area     := B.Bounds (S.Layout, Entry_Area_ID);
      S.Big_Area       := B.Bounds (S.Layout, Big_Area_ID);
      S.Secondary_Area := B.Bounds (S.Layout, Secondary_Area_ID);
      S.Bases_Area     := (if M_Mode = Calc.Programmer then B.Bounds (S.Layout, Bases_Area_ID) else (others => 0));
      S.Bits_Area      := (if M_Mode = Calc.Programmer then B.Bounds (S.Layout, Bits_Area_ID) else (others => 0));
      S.Pad_Area       := B.Bounds (S.Layout, Pad_Panel_ID);
      S.Status_Area    := B.Bounds (S.Layout, Status_ID);
   end Build_Layout;

   function Key_Area (S : Shell_State; K : Pad_Key) return Rect is
     (B.Bounds (S.Layout, Pad_Button_ID (K)));

   function Key_Enabled (S : Shell_State; K : Pad_Key) return Boolean is
     (if not Programmer (S) then True
      elsif K in Digit_Pad then Digit_Value (K) < Natural (Base_Of (S.Choice.Base))
      else True);

   function Chip_Visible (S : Shell_State; Item : Chip) return Boolean is
     (case Mode (S) is
         when Calc.Standard => False,
         when Calc.Scientific => Item in Angle_Chip,
         when Calc.Programmer => Item not in Angle_Chip);

   function Chip_Caption (S : Shell_State; Item : Chip) return String is
     (case Item is
         when Radians_Chip => "RAD", when Degrees_Chip => "DEG", when Gradians_Chip => "GRAD",
         when Bits_8_Chip => "8", when Bits_16_Chip => "16", when Bits_32_Chip => "32", when Bits_64_Chip => "64",
         when Unbounded_Chip => "Unbounded",
         when Signed_Chip => (if S.Choice.Signed then SIGNED_TEXT else UNSIGNED_TEXT));

   function Chip_Area (S : Shell_State; Item : Chip) return Rect is
   begin
      if not Chip_Visible (S, Item) then
         return (others => 0);
      end if;
      case Item is
         when Angle_Chip =>
            return Segment_Rect (B.Bounds (S.Layout, Angle_Seg_ID), 3, Angle_Index (Angle_Of (Item)));
         when Word_Chip =>
            return Segment_Rect (B.Bounds (S.Layout, Word_Seg_ID), 5, Word_Index (Word_Of (Item)));
         when Signed_Chip =>
            return B.Bounds (S.Layout, Signed_Toggle_ID);
      end case;
   end Chip_Area;

   function Base_Row_Area (S : Shell_State; Base : Calc.Base_Member) return Rect is
   begin
      if Is_Empty (S.Bases_Area) then
         return (others => 0);
      end if;
      for Index in BASE_ROWS'Range loop
         if BASE_ROWS (Index) = Base then
            return (S.Bases_Area.x, S.Bases_Area.y + (Index - BASE_ROWS'First) * BASE_ROW_HEIGHT, S.Bases_Area.w,
                    BASE_ROW_HEIGHT);
         end if;
      end loop;
      return (others => 0);
   end Base_Row_Area;

   function Bit_Cell_Width (S : Shell_State) return Natural is
     (if S.Bits_Area.w > BIT_LABEL_WIDTH + (BITS_PER_ROW / BITS_PER_NIBBLE - 1) * NIBBLE_GAP
      then (S.Bits_Area.w - BIT_LABEL_WIDTH - (BITS_PER_ROW / BITS_PER_NIBBLE - 1) * NIBBLE_GAP) / BITS_PER_ROW
      else 0);

   function Bit_Area (S : Shell_State; Bit : Natural) return Rect is
      Width : constant Positive := View_Bits (S);
   begin
      if Is_Empty (S.Bits_Area) or else Bit >= Width then
         return (others => 0);
      end if;
      declare
         From_Top : constant Natural := Width - 1 - Bit;
         Row      : constant Natural := From_Top / BITS_PER_ROW;
         Column   : constant Natural := From_Top mod BITS_PER_ROW;
         Cell     : constant Natural := Bit_Cell_Width (S);
      begin
         return (S.Bits_Area.x + BIT_LABEL_WIDTH + Column * Cell + (Column / BITS_PER_NIBBLE) * NIBBLE_GAP,
                 S.Bits_Area.y + Row * BIT_ROW_HEIGHT, Cell, BIT_ROW_HEIGHT);
      end;
   end Bit_Area;

   function Visible_Rows (S : Shell_State) return Natural is (S.History_Area.h / ROW_HEIGHT);

   function Maximum_Scroll (S : Shell_State) return Natural is
     (if Calc_History.Count (S.History) > Visible_Rows (S)
      then Calc_History.Count (S.History) - Visible_Rows (S) else 0);

   function Row_At (S : Shell_State; Y : Natural) return Natural is
      Bottom : constant Natural := S.History_Area.y + S.History_Area.h;
   begin
      if Y < S.History_Area.y or else Y >= Bottom then
         return 0;
      end if;
      declare
         From_Bottom : constant Natural := (Bottom - 1 - Y) / ROW_HEIGHT;
         Index       : constant Natural := From_Bottom + 1 + S.Scroll;
      begin
         return (if Index <= Calc_History.Count (S.History) then Index else 0);
      end;
   end Row_At;

   function Row_Area (S : Shell_State; Index : Positive) return Rect is
      Bottom : constant Integer := S.History_Area.y + S.History_Area.h;
      Top    : constant Integer := Bottom - (Index - S.Scroll) * ROW_HEIGHT;
   begin
      if Index <= S.Scroll or else Top < S.History_Area.y then
         return (others => 0);
      end if;
      return (S.History_Area.x, Top, S.History_Area.w, ROW_HEIGHT);
   end Row_Area;

   ---------------------------------------------------------------------------
   --  Preview & Editing.

   procedure Refresh_Preview (S : in out Shell_State) is
      Text     : constant String := Editor.Content (S.Field);
      Result   : Calc_Balls.Ball;
      Wrapped  : Boolean;
      Position : Calc_Syntax.Column;
   begin
      S.Failure := Calc_Engine.No_Failure;
      S.Failure_Column := 0;
      S.Has_Preview := False;
      S.Preview_Own := False;
      if (for all C of Text => C = ' ') then
         S.Has_Preview := True;
         if Programmer (S) and then Calc_History.Count (S.History) > 0 then
            Calc_History.Evaluate
              (S.History, Calc_Syntax.PREVIOUS_RESULT_NAME, S.Config.Preview_Budget, Engine_Options (S), Result,
               Wrapped, S.Failure, Position);
            if S.Failure = Calc_Engine.No_Failure then
               Calc_History.Describe (Result, Engine_Options (S), Wrapped, S.Places, S.Preview);
               Calc_Balls.Free (Result);
               S.Preview_Own := True;
            end if;
            S.Failure := Calc_Engine.No_Failure;
         end if;
      else
         Calc_History.Evaluate
           (S.History, Text, S.Config.Preview_Budget, Engine_Options (S), Result, Wrapped, S.Failure, Position);
         if S.Failure = Calc_Engine.No_Failure then
            Calc_History.Describe (Result, Engine_Options (S), Wrapped, S.Places, S.Preview);
            Calc_Balls.Free (Result);
            S.Has_Preview := True;
            S.Preview_Own := True;
         else
            S.Failure_Column := Position;
         end if;
      end if;
      Damage (S, S.Display_Area);
   end Refresh_Preview;

   procedure Edited (S : in out Shell_State) is
   begin
      S.Recall := 0;
      if S.Status_Failure or else S.Status_Transient then
         Say (S, Ready_Message (S), Failure => False, Transient => False);
      end if;
      Refresh_Preview (S);
   end Edited;

   procedure Replace_Entry (S : in out Shell_State; Text : String) is
      Accepted : Boolean;
   begin
      Editor.Initialize
        (S.Field, Text (Text'First .. Text'First + Natural'Min (Text'Length, Editor.MAX_TEXT_LENGTH) - 1), Accepted);
      Editor.Move (S.Field, Editor.Move_End);
      S.Entry_Scroll := 0;
      if S.Status_Failure then
         Say (S, Ready_Message (S), Failure => False, Transient => False);
      end if;
      Refresh_Preview (S);
   end Replace_Entry;

   procedure Insert (S : in out Shell_State; Text : String) is
      Changed : Boolean;
   begin
      Editor.Insert (S.Field, Text, Changed);
      if Changed then
         Edited (S);
      end if;
   end Insert;

   procedure Insert_Digit (S : in out Shell_State; Digit : String) is
      Text     : constant String := Editor.Content (S.Field);
      Before   : constant Natural := Natural'Min (Editor.Cursor (S.Field) - 1, Text'Length);
      Previous : constant Character := (if Before > 0 then Text (Text'First + Before - 1) else ' ');
      Starts   : constant Boolean := Previous not in '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' | '_' | '.';
   begin
      if Programmer (S) and then S.Choice.Base /= Calc.Decimal and then Starts then
         Insert (S, Prefix (S.Choice.Base) & Digit);
      else
         Insert (S, Digit);
      end if;
   end Insert_Digit;

   procedure Evaluate_Entry (S : in out Shell_State) is
      Text     : constant String := Editor.Content (S.Field);
      Based    : constant String (1 .. Text'Length) := Text;
      Terms    : Calc_Syntax.Term_Array (1 .. Text'Length);
      Count    : Natural;
      Error    : Calc_Syntax.Syntax_Error;
      Position : Calc_Syntax.Column;
      Previous, Result : Calc_Balls.Ball;
      Wrapped  : Boolean;
      Failure  : Calc_Engine.Failure_Kind;
      use type Calc_Syntax.Syntax_Error;
   begin
      if (for all C of Text => C = ' ') then
         return;
      end if;
      Calc_Syntax.Parse (Based, Terms, Count, Error, Position);
      if Error /= Calc_Syntax.No_Error then
         S.Failure := Calc_Engine.Failure_Of (Error);
         S.Failure_Column := Position;
         Say (S, Calc_Engine.Message (S.Failure) & " (column " & Image (Position) & ")", Failure => True);
         Damage (S, S.Display_Area);
         return;
      end if;
      if Calc_History.Has_Previous (S.History) then
         Calc_History.Copy_Latest (S.History, Previous);
      end if;
      Calc_Engine.Evaluate_Terms
        (Based, Terms (1 .. Count), Previous, Calc_History.Has_Previous (S.History), S.Config.Result_Budget,
         Engine_Options (S), Result, Wrapped, Failure, Position);
      Calc_Balls.Free (Previous);
      if Failure /= Calc_Engine.No_Failure then
         S.Failure := Failure;
         S.Failure_Column := Position;
         Say (S, Calc_Engine.Message (Failure) & " (column " & Image (Position) & ")", Failure => True);
         Damage (S, S.Display_Area);
         return;
      end if;
      Calc_History.Add (S.History, Based, Terms (1 .. Count), Result, Engine_Options (S), Wrapped, S.Places);
      S.Scroll := 0;
      S.Selected := 0;
      Say (S, Ready_Message (S), Failure => False, Transient => False);
      Replace_Entry (S, "");
      Damage_All (S);
   end Evaluate_Entry;

   procedure Recall (S : in out Shell_State; Older : Boolean) is
      Count : constant Natural := Calc_History.Count (S.History);
   begin
      if Older and then S.Recall < Count then
         if S.Recall = 0 then
            Set (S.Draft, Editor.Content (S.Field));
         end if;
         S.Recall := S.Recall + 1;
      elsif not Older and then S.Recall > 0 then
         S.Recall := S.Recall - 1;
      else
         return;
      end if;
      declare
         Kept : constant Natural := S.Recall;
      begin
         if Kept = 0 then
            Replace_Entry (S, (if S.Draft = null then "" else S.Draft.all));
         else
            Replace_Entry (S, Calc_History.Source (S.History, Kept).all);
         end if;
         S.Recall := Kept;
         S.Selected := Kept;
         if Kept > 0 then
            if Kept <= S.Scroll then
               S.Scroll := Kept - 1;
            elsif Kept > S.Scroll + Visible_Rows (S) then
               S.Scroll := Kept - Visible_Rows (S);
            end if;
         end if;
         Damage (S, S.History_Area);
      end;
   end Recall;

   procedure Copy_Result (S : in out Shell_State; Decimal : Boolean) is
      Selection : constant String := Editor.Selected_Text (S.Field);
      Index     : constant Natural := (if S.Selected > 0 then S.Selected else 1);
   begin
      if Selection'Length > 0 and then not Decimal then
         Copy (S.Host.all, Selection);
         Say (S, "Copied selection");
      elsif Calc_History.Count (S.History) >= Index then
         declare
            T     : constant Calc_History.Texts := Calc_History.Shown (S.History, Index);
            Text  : constant Calc_History.Text_Access :=
              (if Decimal or else not T.Exact then T.Decimal else T.Fraction);
            Shown : constant Natural := Natural'Min (Text'Length, 32);
         begin
            if T.Programmer and then Programmer (S) and then not Decimal then
               Copy (S.Host.all, Based_Text (T, S.Choice.Base));
               Say (S, "Copied " & Based_Text (T, S.Choice.Base));
            else
               Copy (S.Host.all, Text.all);
               Say (S, "Copied " & Text (Text'First .. Text'First + Shown - 1)
                       & (if Text'Length > Shown then "..." else ""));
            end if;
         end;
      else
         Say (S, "Nothing to copy yet");
      end if;
   end Copy_Result;

   procedure Set_Places (S : in out Shell_State; Places : Calc_Format.Places_Count) is
   begin
      S.Places := Places;
      Calc_History.Reformat (S.History, Places);
      Refresh_Preview (S);
      Say (S, Image (Places) & " decimal places");
      Damage_All (S);
   end Set_Places;

   procedure Options_Changed (S : in out Shell_State; Message : String; Show_Notice : Boolean := False) is
   begin
      Save_Options (S.Host.all, S.Choice);
      S.Bit_Cursor := Natural'Min (S.Bit_Cursor, View_Bits (S) - 1);
      Refresh_Preview (S);
      Build_Layout (S);
      Say (S, Message, Failure => False, Transient => Show_Notice);
      Damage_All (S);
   end Options_Changed;

   procedure Set_Mode (S : in out Shell_State; Item : Calc.Mode_Member) is
   begin
      if Item = S.Choice.Mode then
         return;
      end if;
      S.Choice.Mode := Item;
      S.Bit_Focus := False;
      S.Hot := False;
      S.Pressed := False;
      S.Size_Wanted := True;
      Options_Changed (S, Ready_Message (S), Show_Notice => False);
   end Set_Mode;

   procedure Set_Angle (S : in out Shell_State; Item : Calc.Angle_Member) is
   begin
      S.Choice.Angle := Item;
      Options_Changed (S, Ready_Message (S), Show_Notice => False);
   end Set_Angle;

   procedure Set_Word (S : in out Shell_State; Item : Calc.Word_Member) is
   begin
      S.Choice.Word := Item;
      Options_Changed (S, Ready_Message (S), Show_Notice => False);
   end Set_Word;

   procedure Set_Signed (S : in out Shell_State; Signed : Boolean) is
   begin
      S.Choice.Signed := Signed;
      Options_Changed (S, Ready_Message (S), Show_Notice => False);
   end Set_Signed;

   procedure Set_Base (S : in out Shell_State; Item : Calc.Base_Member) is
   begin
      S.Choice.Base := Item;
      Options_Changed (S, Ready_Message (S), Show_Notice => False);
   end Set_Base;

   procedure Toggle_Bit (S : in out Shell_State; Bit : Natural) is
      Value    : constant String := Based_Text (Current (S), Calc.Hexadecimal);
      Text     : constant String :=
        (if Value'Length = 0 then "0" else "(" & Value & ")") & " xor (1 << " & Image (Bit) & ")";
      Result   : Calc_Balls.Ball;
      Wrapped  : Boolean;
      Failure  : Calc_Engine.Failure_Kind;
      Position : Calc_Syntax.Column;
      Shown    : Calc_History.Texts;
   begin
      Calc_History.Evaluate
        (S.History, Text, S.Config.Preview_Budget, Engine_Options (S), Result, Wrapped, Failure, Position);
      if Failure /= Calc_Engine.No_Failure then
         Say (S, Calc_Engine.Message (Failure), Failure => True);
         return;
      end if;
      Calc_History.Describe (Result, Engine_Options (S), Wrapped, S.Places, Shown);
      Calc_Balls.Free (Result);
      Replace_Entry (S, Based_Text (Shown, S.Choice.Base));
      Calc_History.Release (Shown);
      S.Bit_Cursor := Bit;
      Say (S, "Bit " & Image (Bit) & " flipped");
   end Toggle_Bit;

   procedure Run_Command (S : in out Shell_State; Item : Command) is
   begin
      case Item is
         when No_Command => null;
         when Clear_History_Command =>
            Calc_History.Clear (S.History);
            S.Scroll := 0;
            S.Selected := 0;
            S.Recall := 0;
            Refresh_Preview (S);
            Say (S, "History cleared");
            Damage_All (S);
         when Quit_Command => S.Quit := True;
         when Copy_Result_Command => Copy_Result (S, Decimal => False);
         when Copy_Decimal_Command => Copy_Result (S, Decimal => True);
         when Copy_Expression_Command =>
            if Calc_History.Count (S.History) >= Natural'Max (S.Selected, 1) then
               Copy (S.Host.all, Calc_History.Source (S.History, Natural'Max (S.Selected, 1)).all);
               Say (S, "Copied expression");
            end if;
         when Paste_Command =>
            Request_Paste (S.Host.all);
            S.Paste_Pending := True;
         when Select_All_Command =>
            Editor.Select_All (S.Field);
            Damage (S, S.Display_Area);
         when Clear_Entry_Command =>
            Replace_Entry (S, "");
            S.Recall := 0;
            if S.Status_Transient then
               Say (S, Ready_Message (S), Failure => False, Transient => False);
            end if;
         when Mode_Command => Set_Mode (S, Mode_Of (Item));
         when Fraction_First_Command =>
            S.Fraction_First := not S.Fraction_First;
            Refresh_Preview (S);
            Say (S, (if S.Fraction_First then "Fractions first" else "Decimals first"));
            Damage_All (S);
         when Places_Command => Set_Places (S, Places_Of (Item));
         when Angle_Command => Set_Angle (S, Angle_Of (Item));
         when Word_Command => Set_Word (S, Word_Of (Item));
         when Signed_Command => Set_Signed (S, not S.Choice.Signed);
         when Base_Command => Set_Base (S, Base_Of (Item));
         when Help_Command =>
            S.Help_On := not S.Help_On;
            Damage_All (S);
      end case;
   end Run_Command;

   procedure Press_Key (S : in out Shell_State; K : Pad_Key) is
      Changed : Boolean;
   begin
      if not Key_Enabled (S, K) then
         return;
      end if;
      case K is
         when Clear_Pad => Run_Command (S, Clear_Entry_Command);
         when Erase_Pad =>
            Editor.Backspace (S.Field, Changed);
            if Changed then
               Edited (S);
            end if;
         when Equals_Pad => Evaluate_Entry (S);
         when Digit_Pad => Insert_Digit (S, Label (K));
         when others => Insert (S, Inserts (K));
      end case;
   end Press_Key;

   procedure Press_Chip (S : in out Shell_State; Item : Chip) is
   begin
      case Item is
         when Angle_Chip  => Set_Angle (S, Angle_Of (Item));
         when Word_Chip   => Set_Word (S, Word_Of (Item));
         when Signed_Chip => Set_Signed (S, not S.Choice.Signed);
      end case;
   end Press_Chip;

   ---------------------------------------------------------------------------
   --  Menus.

   function Build_Menus (S : Shell_State) return Menus.Model is
      Result : Menus.Model;
      Taken  : array (Character range 'a' .. 'z') of Boolean := [others => False];
      function Mnemonic_Of (Text : String) return Character is
      begin
         for C of Text loop
            if Lower (C) in Taken'Range and then not Taken (Lower (C)) then
               Taken (Lower (C)) := True;
               return Lower (C);
            end if;
         end loop;
         return ' ';
      end Mnemonic_Of;
   begin
      for Menu in Menu_Name loop
         Taken := [others => False];
         Result.Menu_Count := Result.Menu_Count + 1;
         Result.Menus (Result.Menu_Count) := (Caption => Titles (Menu), Mnemonic => Lower (Title (Menu) (1)));
         for Cmd in Command range Clear_History_Command .. Command'Last loop
            if Menu_Of (Cmd) = Menu and then Result.Item_Count + 2 <= Menus.Max_Items then
               if Starts_Group (Cmd) then
                  Result.Item_Count := Result.Item_Count + 1;
                  Result.Items (Result.Item_Count) := (Parent => Result.Menu_Count, Separator => True, others => <>);
               end if;
               Result.Item_Count := Result.Item_Count + 1;
               Result.Items (Result.Item_Count) :=
                 (Parent => Result.Menu_Count, Caption => Captions (Cmd), Hint => Shortcut (Cmd),
                  Mnemonic => Mnemonic_Of (Caption (Cmd)), Command => Command'Pos (Cmd),
                  Enabled => (case Cmd is
                                 when Copy_Result_Command | Copy_Decimal_Command | Copy_Expression_Command
                                    | Clear_History_Command => Calc_History.Count (S.History) > 0,
                                 when Word_Command | Signed_Command | Base_Command => Programmer (S),
                                 when Places_Command | Fraction_First_Command => not Programmer (S),
                                 when others => True),
                  Checked => (case Cmd is
                                 when Mode_Command => Mode (S) = Mode_Of (Cmd),
                                 when Fraction_First_Command => S.Fraction_First,
                                 when Places_Command => S.Places = Places_Of (Cmd),
                                 when Angle_Command => S.Choice.Angle = Angle_Of (Cmd),
                                 when Word_Command => S.Choice.Word = Word_Of (Cmd),
                                 when Signed_Command => S.Choice.Signed,
                                 when Base_Command => S.Choice.Base = Base_Of (Cmd),
                                 when Help_Command => S.Help_On,
                                 when others => False),
                  Separator => False, Shade => CuBit.UI.Keycaps.Neutral);
            end if;
         end loop;
      end loop;
      return Result;
   end Build_Menus;

   function Popup_Of (S : Shell_State) return Rect is
     (Menus.Popup_Bounds (S.Menu, S.Menu_Model, S.Menu_Area, S.Bounds, Menu_Popup_Width, MENU_ROW_HEIGHT));

   procedure Menu_Changed (S : in out Shell_State) is
      Popup : constant Rect := Popup_Of (S);
   begin
      Damage (S, S.Menu_Area);
      Damage (S, S.Popup_Area);
      Damage (S, Popup);
      S.Popup_Area := Popup;
   end Menu_Changed;

   procedure Menu_Key (S : in out Shell_State; Item : Event; Handled : out Boolean) is
      Was_Open  : constant Boolean := Menus.Is_Open (S.Menu);
      Event_Key : Menus.Key := Menus.Mnemonic;
      Letter    : Character := ' ';
      Chosen    : Natural := 0;
   begin
      Handled := False;
      if Was_Open then
         case Item.Pressed is
            when F10 => Event_Key := Menus.Activate;
            when Left => Event_Key := Menus.Left;
            when Right => Event_Key := Menus.Right;
            when Up => Event_Key := Menus.Up;
            when Down => Event_Key := Menus.Down;
            when Home => Event_Key := Menus.Home;
            when End_Key => Event_Key := Menus.End_Key;
            when Enter => Event_Key := Menus.Enter;
            when Escape => Event_Key := Menus.Escape;
            when Tab => Event_Key := Menus.Tab_Key;
            when others =>
               if Item.Typed in 'a' .. 'z' then
                  Letter := Item.Typed;
               else
                  Handled := True;
                  return;
               end if;
         end case;
      elsif Item.Pressed = F10 then
         Event_Key := Menus.Activate;
      elsif Item.Alt and then Item.Typed in 'a' .. 'z' then
         Letter := Item.Typed;
      else
         return;
      end if;
      S.Menu_Model := Build_Menus (S);
      Menus.Handle_Key (S.Menu, S.Menu_Model, Event_Key, Chosen, Handled, Letter);
      if Handled then
         Menu_Changed (S);
      end if;
      if Chosen /= 0 then
         Run_Command (S, Command'Val (Chosen));
      end if;
   end Menu_Key;

   procedure Menu_Pointer (S : in out Shell_State; Item : Event; Handled : out Boolean) is
      Target   : constant Controls.Control_ID := Controls.Hit (S.Map, Item.X, Item.Y);
      Was_Open : constant Boolean := Menus.Is_Open (S.Menu);
      Ours     : constant Boolean := Menus.Is_Menu_Control (MENU_BASE, Target);
      Action   : constant Controls.Pointer_Action :=
        (case Item.Action is
            when Press => Controls.Pointer_Press,
            when Release => Controls.Pointer_Release,
            when Move => Controls.Pointer_Move);
      Chosen   : Natural := 0;
      Changed, Dispatched : Boolean;
      Old_Hot  : constant Natural := Menus.Hot_Title (S.Menu);
   begin
      Handled := False;
      if not Was_Open and then not Ours and then not S.Menu_Block_Release
        and then (Item.Action /= Move or else Menus.Hot_Title (S.Menu) = 0)
      then
         return;
      end if;
      if Item.Action = Release and then S.Menu_Block_Release then
         S.Menu_Block_Release := False;
         Handled := True;
         return;
      end if;
      S.Menu_Model := Build_Menus (S);
      if Item.Action = Press and then Was_Open and then not Ours then
         S.Menu_Block_Release := True;
      else
         Controls.Dispatch_Pointer (S.Map, Target, Action, Item.X, Item.Y, Changed, Dispatched);
      end if;
      Menus.Handle_Pointer (S.Menu, S.Menu_Model, S.Map, MENU_BASE, Target, Action, Chosen, Handled);
      Handled := Handled or else Was_Open or else (Ours and then Item.Action /= Move);
      if Was_Open /= Menus.Is_Open (S.Menu) or else Old_Hot /= Menus.Hot_Title (S.Menu) or else Handled then
         Menu_Changed (S);
      end if;
      if Chosen /= 0 then
         Run_Command (S, Command'Val (Chosen));
      end if;
   end Menu_Pointer;

   ---------------------------------------------------------------------------
   --  Input.

   function Chord_Of_Event (Item : Event) return Keys.Chord is
   begin
      case Item.Pressed is
         when Enter     => return +K.Enter;
         when Escape    => return +K.Escape;
         when Tab       => return (if Item.Shift then K.Shift + K.Tab else +K.Tab);
         when Left      => return +K.Left;
         when Right     => return +K.Right;
         when Up        => return +K.Up;
         when Down      => return +K.Down;
         when Backspace => return +K.Backspace;
         when Delete    => return +K.Delete;
         when Home      => return +K.Home;
         when End_Key   => return +K.End_Key;
         when others    => return K.No_Chord;
      end case;
   end Chord_Of_Event;

   procedure Bit_Key (S : in out Shell_State; Item : Event; Handled : out Boolean) is
      Width : constant Positive := View_Bits (S);
   begin
      Handled := True;
      case Item.Pressed is
         when Left => S.Bit_Cursor := Natural'Min (S.Bit_Cursor + 1, Width - 1);
         when Right => S.Bit_Cursor := (if S.Bit_Cursor > 0 then S.Bit_Cursor - 1 else 0);
         when Up => S.Bit_Cursor := Natural'Min (S.Bit_Cursor + BITS_PER_ROW, Width - 1);
         when Down => S.Bit_Cursor := (if S.Bit_Cursor >= BITS_PER_ROW then S.Bit_Cursor - BITS_PER_ROW else 0);
         when Home => S.Bit_Cursor := Width - 1;
         when End_Key => S.Bit_Cursor := 0;
         when Enter => Toggle_Bit (S, S.Bit_Cursor);
         when Escape | Tab =>
            S.Bit_Focus := False;
            Say (S, Ready_Message (S), Failure => False, Transient => False);
         when others => Handled := False;
      end case;
      Damage (S, S.Bits_Area);
      Damage (S, S.Entry_Area);
   end Bit_Key;

   procedure Handle_Key (S : in out Shell_State; Item : Event) is
      Changed : Boolean;
      Handled : Boolean;
      Tip_Dmg : Rect;
   begin
      TT.Dismiss (S.Tip, Tip_Dmg);
      Damage (S, Tip_Dmg);

      if MD.Is_Open (S.Help_Dialog) then
         declare
            Ans : MD.Answer := MD.No_Answer;
         begin
            MD.Handle_Key (S.Help_Dialog, Chord_Of_Event (Item), Ans);
            if Ans /= MD.No_Answer then
               MD.Close (S.Help_Dialog);
            end if;
            Damage_All (S);
         end;
         return;
      end if;

      Menu_Key (S, Item, Handled);
      if Handled then
         return;
      end if;
      if S.Help_On and then Item.Pressed in Escape | F1 then
         S.Help_On := False;
         Damage_All (S);
         return;
      end if;
      if Item.Control then
         case Item.Typed is
            when 'a' => Run_Command (S, Select_All_Command);
            when 'c' => Run_Command (S, (if Item.Shift then Copy_Decimal_Command else Copy_Result_Command));
            when 'x' =>
               declare
                  Selection : constant String := Editor.Selected_Text (S.Field);
               begin
                  if Selection'Length > 0 then
                     Copy (S.Host.all, Selection);
                     Editor.Backspace (S.Field, Changed);
                     Edited (S);
                  end if;
               end;
            when 'v' => Run_Command (S, Paste_Command);
            when 'l' => Run_Command (S, Clear_History_Command);
            when 'd' => Run_Command (S, Fraction_First_Command);
            when 'q' => Run_Command (S, Quit_Command);
            when '1' => Set_Mode (S, Calc.Standard);
            when '2' => Set_Mode (S, Calc.Scientific);
            when '3' => Set_Mode (S, Calc.Programmer);
            when 'u' => Set_Angle (S, Next (S.Choice.Angle));
            when 'w' => if Programmer (S) then Set_Word (S, Next (S.Choice.Word)); end if;
            when 'b' => if Programmer (S) then Set_Base (S, Next (S.Choice.Base)); end if;
            when 's' => if Programmer (S) then Set_Signed (S, not S.Choice.Signed); end if;
            when others => null;
         end case;
         if Item.Pressed in Left | Right then
            Editor.Move (S.Field, (if Item.Pressed = Left then Editor.Move_Word_Left else Editor.Move_Word_Right),
                         Item.Shift);
            Damage (S, S.Display_Area);
         end if;
         return;
      end if;
      if S.Bit_Focus then
         Bit_Key (S, Item, Handled);
         if Handled then
            return;
         end if;
         S.Bit_Focus := False;
         Damage (S, S.Bits_Area);
      end if;
      case Item.Pressed is
         when Enter => Evaluate_Entry (S);
         when Escape =>
            if Editor.Length (S.Field) > 0 then
               Run_Command (S, Clear_Entry_Command);
            elsif S.Selected > 0 then
               S.Selected := 0;
               Damage (S, S.History_Area);
            end if;
         when Backspace =>
            Editor.Backspace (S.Field, Changed);
            if Changed then
               Edited (S);
            end if;
         when Delete =>
            Editor.Delete_Forward (S.Field, Changed);
            if Changed then
               Edited (S);
            end if;
         when Left | Right | Home | End_Key =>
            Editor.Move (S.Field,
                         (case Item.Pressed is
                             when Left => Editor.Move_Left, when Right => Editor.Move_Right,
                             when Home => Editor.Move_Start, when others => Editor.Move_End),
                         Item.Shift);
            Damage (S, S.Display_Area);
         when Up => Recall (S, Older => True);
         when Down => Recall (S, Older => False);
         when Page_Up | Page_Down =>
            declare
               Page : constant Natural := Natural'Max (Visible_Rows (S), 1);
            begin
               S.Scroll := (if Item.Pressed = Page_Up then Natural'Min (S.Scroll + Page, Maximum_Scroll (S))
                            elsif S.Scroll > Page then S.Scroll - Page else 0);
               Damage (S, S.History_Area);
            end;
         when Tab =>
            if Programmer (S) then
               S.Bit_Focus := True;
               Say (S, "Bits: arrows move, Space flips, Esc returns");
               Damage (S, S.Bits_Area);
               Damage (S, S.Entry_Area);
            end if;
         when F1 => Run_Command (S, Help_Command);
         when others => null;
      end case;
   end Handle_Key;

   function Key_At (S : Shell_State; X, Y : Natural; Found : out Boolean) return Pad_Key is
      G : constant Key_Grid := Grid (Mode (S));
   begin
      Found := False;
      if Point_In_Rect (X, Y, S.Pad_Area) then
         for Row in G'Range (1) loop
            for Column in G'Range (2) loop
               if Point_In_Rect (X, Y, Key_Area (S, G (Row, Column))) then
                  Found := True;
                  return G (Row, Column);
               end if;
            end loop;
         end loop;
      end if;
      return Clear_Pad;
   end Key_At;

   procedure Handle_Pointer (S : in out Shell_State; Item : Event) is
      Menu_Handled, Found : Boolean;
      K_Hit   : Pad_Key;
      Tip_Dmg : Rect;
      Ctl_Act : constant Controls.Pointer_Action :=
        (case Item.Action is
            when Press => Controls.Pointer_Press,
            when Release => Controls.Pointer_Release,
            when Move => Controls.Pointer_Move);
   begin
      S.UI.pointer.x := Item.X;
      S.UI.pointer.y := Item.Y;
      S.UI.pointer.enabled := True;
      S.UI.pointer.pressed := False;
      S.UI.pointer.released := False;
      if Item.Action = Press then
         S.UI.pointer.down := True;
      elsif Item.Action = Release then
         S.UI.pointer.down := False;
      end if;

      if MD.Is_Open (S.Help_Dialog) then
         declare
            Ans : MD.Answer := MD.No_Answer;
         begin
            MD.Layout (S.Help_Dialog, S.Bounds);
            MD.Handle_Pointer (S.Help_Dialog, Ctl_Act, Item.X, Item.Y, Ans);
            if Ans /= MD.No_Answer then
               MD.Close (S.Help_Dialog);
            end if;
            Damage_All (S);
         end;
         return;
      end if;

      if Item.Action = Move then
         TT.Pointer_At (S.Tip, S.Tips, S.Map, Item.X, Item.Y, Item.Time_Ms, Tip_Dmg);
         Damage (S, Tip_Dmg);
      else
         TT.Dismiss (S.Tip, Tip_Dmg);
         Damage (S, Tip_Dmg);
      end if;

      Menu_Pointer (S, Item, Menu_Handled);
      if Menu_Handled then
         return;
      end if;
      if S.Help_On and then Item.Action = Press then
         S.Help_On := False;
         Damage_All (S);
         return;
      end if;

      K_Hit := Key_At (S, Item.X, Item.Y, Found);
      Found := Found and then Key_Enabled (S, K_Hit);

      case Item.Action is
         when Move =>
            if Found /= S.Hot or else (Found and then K_Hit /= S.Hot_Key) then
               if S.Hot then
                  Damage (S, Key_Area (S, S.Hot_Key));
               end if;
               S.Hot := Found;
               S.Hot_Key := K_Hit;
               if Found then
                  Damage (S, Key_Area (S, K_Hit));
               end if;
            end if;
            if Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, Toolbar_ID)) then
               Damage (S, B.Bounds (S.Layout, Toolbar_ID));
            end if;

         when Press =>
            --  Toolbar Mode switcher (Std | Sci | Prog).
            declare
               Mode_Box : constant Rect := B.Bounds (S.Layout, Mode_Seg_ID);
            begin
               if Point_In_Rect (Item.X, Item.Y, Mode_Box) then
                  for Idx in 0 .. 2 loop
                     if Point_In_Rect (Item.X, Item.Y, Segment_Rect (Mode_Box, 3, Idx)) then
                        Set_Mode (S, Mode_From_Index (Idx));
                        return;
                     end if;
                  end loop;
               end if;
            end;

            --  Toolbar Copy & Contextual Help buttons (activate on Release).
            if Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, Copy_Btn_ID)) and then Can_Copy (S) then
               S.Pressed_Toolbar := Copy_Btn_ID;
               Damage (S, B.Bounds (S.Layout, Toolbar_ID));
               return;
            end if;
            if Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, Help_Btn_ID)) then
               S.Pressed_Toolbar := Help_Btn_ID;
               Damage (S, B.Bounds (S.Layout, Toolbar_ID));
               return;
            end if;

            --  Keypad press.
            if Found then
               S.Pressed := True;
               S.Pressed_Key := K_Hit;
               Damage (S, Key_Area (S, K_Hit));
               return;
            end if;

            --  Mode strip (Angle / Word / Signed).
            for C_Item in Chip loop
               if Point_In_Rect (Item.X, Item.Y, Chip_Area (S, C_Item)) then
                  Press_Chip (S, C_Item);
                  return;
               end if;
            end loop;

            --  Programmer bases & bits.
            if Programmer (S) then
               for B_Item of BASE_ROWS loop
                  if Point_In_Rect (Item.X, Item.Y, Base_Row_Area (S, B_Item)) then
                     Set_Base (S, B_Item);
                     return;
                  end if;
               end loop;
               for Bit in 0 .. View_Bits (S) - 1 loop
                  if Point_In_Rect (Item.X, Item.Y, Bit_Area (S, Bit)) then
                     Toggle_Bit (S, Bit);
                     Damage (S, S.Bits_Area);
                     return;
                  end if;
               end loop;
            end if;

            --  Expression input caret placement.
            if Point_In_Rect (Item.X, Item.Y, S.Entry_Area) then
               declare
                  Text     : constant String := Editor.Content (S.Field);
                  Offset   : constant Integer := Integer (Item.X) - Integer (S.Entry_Area.x + ENTRY_INSET)
                    + Integer (S.Entry_Scroll);
                  Boundary : constant Natural :=
                    (if Offset <= 0 then 0 else CuBit.Fonts.Boundary_At (CuBit.Fonts.Sans, Text, Offset));
               begin
                  S.Bit_Focus := False;
                  Editor.Place_Cursor (S.Field, Boundary + 1, Item.Shift);
                  Damage (S, S.Display_Area);
               end;
            else
               declare
                  Row : constant Natural := Row_At (S, Item.Y);
               begin
                  if Row > 0 then
                     if Row = S.Last_Click_Row and then Item.Time_Ms >= S.Last_Click_Ms
                       and then Item.Time_Ms - S.Last_Click_Ms <= DOUBLE_CLICK_MS
                     then
                        Replace_Entry (S, Calc_History.Source (S.History, Row).all);
                        Say (S, "Recalled; Enter evaluates");
                     end if;
                     S.Selected := Row;
                     S.Last_Click_Row := Row;
                     S.Last_Click_Ms := Item.Time_Ms;
                     Damage (S, S.History_Area);
                  end if;
               end;
            end if;

         when Release =>
            if S.Pressed_Toolbar /= B.No_Id then
               declare
                  Target : constant B.Widget_Id := S.Pressed_Toolbar;
               begin
                  S.Pressed_Toolbar := B.No_Id;
                  Damage (S, B.Bounds (S.Layout, Toolbar_ID));
                  if Target = Copy_Btn_ID
                    and then Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, Copy_Btn_ID))
                  then
                     Run_Command (S, Copy_Result_Command);
                  elsif Target = Help_Btn_ID
                    and then Point_In_Rect (Item.X, Item.Y, B.Bounds (S.Layout, Help_Btn_ID))
                  then
                     MD.Open (S.Help_Dialog, MD.Alert, HELP_DIALOG_TITLE, HELP_DIALOG_TEXT);
                     Damage_All (S);
                  end if;
               end;
               return;
            end if;
            if S.Pressed then
               S.Pressed := False;
               Damage (S, Key_Area (S, S.Pressed_Key));
               if Found and then K_Hit = S.Pressed_Key then
                  Press_Key (S, K_Hit);
               end if;
            end if;
      end case;
   end Handle_Pointer;

   ---------------------------------------------------------------------------
   --  Public operations.

   procedure Initialize (S : in out Shell; Host : not null access Host_Type; Config : Settings) is
      Accepted, Found : Boolean;
      Remembered      : CCL_Calc_Options.Choice;
   begin
      S.State := new Shell_State;
      S.State.Host := Host;
      S.State.Config := Config;
      S.State.Places := Config.Places;
      Load_Options (Host.all, Remembered, Found);
      if Found then
         S.State.Choice := Remembered;
      end if;
      Calc_History.Create (S.State.History, Config.History_Capacity);
      Editor.Initialize (S.State.Field, "", Accepted);
      S.State.Paste_Buffer := new String (1 .. Editor.MAX_TEXT_LENGTH);
      Load_Isometric_Icons (S.State.all);
      TT.Clear (S.State.Tips);
      Prepare_Menu_Texts;
      Menu_Popup_Width := Positive'Max (MENU_MINIMUM_WIDTH, Menus.Required_Width (Build_Menus (S.State.all)));
      S.State.Menu_Model := Build_Menus (S.State.all);
      Say (S.State.all, Ready_Message (S.State.all), Failure => False, Transient => False);
      Refresh_Preview (S.State.all);
   end Initialize;

   procedure Handle (S : in out Shell; Item : Event) is
      St      : Shell_State renames S.State.all;
      Tip_Dmg : Rect;
   begin
      case Item.Kind is
         when Key_Event => Handle_Key (St, Item);
         when Text_Event =>
            if MD.Is_Open (St.Help_Dialog) then
               MD.Handle_Text (St.Help_Dialog, [1 => Item.Typed]);
               Damage_All (St);
            elsif Menus.Is_Open (St.Menu) then
               declare
                  Handled : Boolean;
               begin
                  Menu_Key (St, (Kind => Key_Event, Typed => Lower (Item.Typed), others => <>), Handled);
               end;
            elsif St.Bit_Focus and then Item.Typed = ' ' then
               Toggle_Bit (St, St.Bit_Cursor);
               Damage (St, St.Bits_Area);
            elsif Item.Typed in ' ' .. '~' then
               if St.Help_On then
                  St.Help_On := False;
                  Damage_All (St);
               end if;
               if St.Bit_Focus then
                  St.Bit_Focus := False;
                  Damage (St, St.Bits_Area);
               end if;
               Insert (St, [1 => Item.Typed]);
            end if;
         when Pointer_Event => Handle_Pointer (St, Item);
         when Wheel_Event =>
            TT.Dismiss (St.Tip, Tip_Dmg);
            Damage (St, Tip_Dmg);
            if Point_In_Rect (Item.X, Item.Y, St.History_Area) then
               St.Scroll := Natural'Max (0, Natural'Min (Integer (St.Scroll) + Item.Steps, Maximum_Scroll (St)));
               Damage (St, St.History_Area);
            end if;
         when Resize_Event => Damage_All (St);
         when Modifier_Event =>
            declare
               Old_Cues : constant Boolean := Menus.Cues_Shown (St.Menu);
            begin
               Menus.Set_Alt_Held (St.Menu, Item.Alt);
               if Menus.Cues_Shown (St.Menu) /= Old_Cues then
                  Menu_Changed (St);
               end if;
            end;
      end case;
   end Handle;

   procedure Pump (S : in out Shell) is
      St     : Shell_State renames S.State.all;
      Length : Natural;
      Ready  : Boolean;
   begin
      if not St.Paste_Pending then
         return;
      end if;
      Poll_Paste (St.Host.all, St.Paste_Buffer.all, Length, Ready);
      if Ready then
         St.Paste_Pending := False;
         declare
            Pasted : String := St.Paste_Buffer (1 .. Length);
         begin
            for C of Pasted loop
               if C not in ' ' .. '~' then
                  C := ' ';
               end if;
            end loop;
            Insert (St, Pasted);
         end;
      end if;
   end Pump;

   procedure Set_Bounds (S : in out Shell; Bounds : Rect) is
   begin
      if Bounds /= S.State.Bounds then
         S.State.Bounds := Bounds;
         Build_Layout (S.State.all);
         S.State.Scroll := Natural'Min (S.State.Scroll, Maximum_Scroll (S.State.all));
         Damage_All (S.State.all);
      end if;
   end Set_Bounds;

   procedure Take_Damage (S : in out Shell; Area : out Rect) is
   begin
      if Current_Theme /= S.State.Theme_Seen then
         S.State.Theme_Seen := Current_Theme;
         Damage_All (S.State.all);
      end if;
      Area := S.State.Dirty;
      S.State.Dirty := (others => 0);
   end Take_Damage;

   procedure Take_Size_Request (S : in out Shell; Size : out Window_Size; Wanted : out Boolean) is
   begin
      Size := Size_Of (S.State.Choice.Mode);
      Wanted := S.State.Size_Wanted;
      S.State.Size_Wanted := False;
   end Take_Size_Request;

   function Options (S : Shell) return CCL_Calc_Options.Choice is (S.State.Choice);
   function Quit_Requested (S : Shell) return Boolean is (S.State.Quit);
   function Help_Dialog_Open (S : Shell) return Boolean is (MD.Is_Open (S.State.Help_Dialog));
   function Entry_Text (S : Shell) return String is (Editor.Content (S.State.Field));
   function Preview_Text (S : Shell) return String is (Preview_Primary (S.State.all));
   function Preview_Bound (S : Shell) return String is (Head (Current (S.State.all).Bound));
   function Preview_In (S : Shell; Base : Calc.Base_Member) return String is
     (Based_Text (Current (S.State.all), Base, Bare => True));
   function Preview_Wrapped (S : Shell) return Boolean is (Current (S.State.all).Wrapped);
   function Preview_Failure (S : Shell) return Calc_Engine.Failure_Kind is (S.State.Failure);
   function History_Count (S : Shell) return Natural is (Calc_History.Count (S.State.History));
   function History_Source (S : Shell; Index : Positive) return String is
     (Calc_History.Source (S.State.History, Index).all);
   function History_Result (S : Shell; Index : Positive) return String is
     (if Calc_History.Shown (S.State.History, Index).Exact then Head (Calc_History.Shown (S.State.History, Index).Fraction)
      else Head (Calc_History.Shown (S.State.History, Index).Decimal));
   function Status_Message (S : Shell) return String is (S.State.Status (1 .. S.State.Status_Length));
   function Places (S : Shell) return Calc_Format.Places_Count is (S.State.Places);
   function Menu_Bar (S : Shell) return Menus.Model is (Build_Menus (S.State.all));
   function Open_Menu (S : Shell) return Natural is (Menus.Open_Menu (S.State.Menu));
   function Help_Shown (S : Shell) return Boolean is (S.State.Help_On);
   function Bit_Focus (S : Shell) return Boolean is (S.State.Bit_Focus);

   function Button_Area (S : Shell; Label : String) return Rect is
   begin
      for K in Pad_Key loop
         if Calc_Shells.Label (K) = Label and then not Is_Empty (Key_Area (S.State.all, K)) then
            return Key_Area (S.State.all, K);
         end if;
      end loop;
      return (others => 0);
   end Button_Area;

   function Bit_Area (S : Shell; Bit : Natural) return Rect is (Bit_Area (S.State.all, Bit));

   function Chip_Area (S : Shell; Caption : String) return Rect is
   begin
      for C_Item in Chip loop
         if Chip_Visible (S.State.all, C_Item) and then Chip_Caption (S.State.all, C_Item) = Caption then
            return Chip_Area (S.State.all, C_Item);
         end if;
      end loop;
      return (others => 0);
   end Chip_Area;

   function Base_Row_Area (S : Shell; Base : Calc.Base_Member) return Rect is (Base_Row_Area (S.State.all, Base));

   ---------------------------------------------------------------------------
   --  Drawing.

   function Scaled (C : Canvas; Area : Rect; Numerator, Denominator : Positive) return Canvas is
      V : Canvas := CuBit.UI.Surfaces.View (C, Area);
      N : constant Natural := V.densityNumerator * Numerator;
      D : constant Natural := V.densityDenominator * Denominator;
      function Common (A, B : Natural) return Natural is
         X : Natural := A;
         Y : Natural := B;
         T : Natural;
      begin
         while Y /= 0 loop
            T := X mod Y;
            X := Y;
            Y := T;
         end loop;
         return Natural'Max (X, 1);
      end Common;
      G : constant Natural := Common (N, D);
   begin
      if V.addr = System.Null_Address or else N / G > Client_Canvas_Geometry.Component'Last
        or else D / G > Client_Canvas_Geometry.Component'Last
      then
         return V;
      end if;
      V.densityNumerator := N / G;
      V.densityDenominator := D / G;
      V.originX := 0;
      V.originY := 0;
      V.width := V.width * Denominator / Numerator;
      V.height := V.height * Denominator / Numerator;
      if V.clipEnabled then
         V.clip := (V.clip.x * Denominator / Numerator, V.clip.y * Denominator / Numerator,
                    (V.clip.w * Denominator + Numerator - 1) / Numerator,
                    (V.clip.h * Denominator + Numerator - 1) / Numerator);
      end if;
      V.inputClipEnabled := False;
      return V;
   end Scaled;

   procedure Draw_Symbol
     (S : in out Shell_State; C : Canvas; Face : Rect; Item : Calc_Symbols.Symbol; Ink : Color)
   is
      Art : Key_Artwork renames S.Key_Art (Item);
      N        : constant Positive := C.densityNumerator;
      D        : constant Positive := C.densityDenominator;
      Box_Size : constant Positive :=
        (if Item in Calc_Symbols.Erase_Symbol | Calc_Symbols.Root_Symbol then WIDE_SYMBOL_BOX else SYMBOL_BOX);
      Stroke   : constant Positive :=
        Positive'Max (1, (STROKE_NUMERATOR * N * 2 + STROKE_DENOMINATOR * D) / (2 * STROKE_DENOMINATOR * D));
      Rounded  : constant Positive := Positive'Max (1, (Box_Size * N + D / 2) / D);
      Edge     : constant Calc_Symbols.Edge :=
        Natural'Min (Calc_Symbols.MAXIMUM_EDGE, (if (Rounded - Stroke) mod 2 = 0 then Rounded else Rounded + 1));
      Box      : constant Rect :=
        (Face.x + (if Face.w > Box_Size then (Face.w - Box_Size) / 2 else 0),
         Face.y + (if Face.h > Box_Size then (Face.h - Box_Size) / 2 else 0), Box_Size, Box_Size);
      --  Preserve pixel parity and the same stroke weight as the key font.
      procedure Render (Size : Positive; Pixels : out ARGB_Bitmap) is
         Map : Calc_Symbols.Coverage_Map (0 .. Size - 1, 0 .. Size - 1);
      begin
         Calc_Symbols.Rasterize
           (Item, Natural'Min (Calc_Symbols.Stroke_Width'Last, Stroke * Calc_Symbols.SUBPIXEL), Map);
         for Row in Map'Range (1) loop
            for Column in Map'Range (2) loop
               Pixels (Row, Column) := Shift_Left (Color (Map (Row, Column)), ALPHA_SHIFT) or (Ink and RGB_MASK);
            end loop;
         end loop;
      end Render;
      procedure Draw is new VI.Draw_Cached (Render);
   begin
      if Art.Stroke /= Stroke or else Art.Ink /= Ink then
         VI.Invalidate (Art.Image);
         Art.Stroke := Stroke;
         Art.Ink := Ink;
      end if;
      Draw (With_Clip (C, Face), Box, Art.Image, Hinted_Edge => Edge);
   end Draw_Symbol;

   procedure Draw_Approximately (C : Canvas; X, Y : Natural; Ink : Color) is
   begin
      Draw_UI_Text_Transparent (C, X, (if Y > 3 then Y - 3 else 0), "~", Ink);
      Draw_UI_Text_Transparent (C, X, Y + 3, "~", Ink);
   end Draw_Approximately;
   APPROXIMATELY_WIDTH : constant := 14;

   --  3D beveled Machined Alloy keypad button using Draw_Button_Frame with
   --  clean semantic visual grouping (Digits, Operators, Functions, Equals, Clear).
   procedure Draw_Key
     (S      : in out Shell_State;
      C      : Canvas;
      K      : Pad_Key;
      Box    : Rect;
      Colors : Theme;
      Paint  : Boolean)
   is
      ID      : constant Controls.Control_ID := Controls.Control_ID (Pad_Button_ID (K));
      Enabled : constant Boolean := Key_Enabled (S, K);
      Down    : constant Boolean := Enabled and then S.Pressed and then S.Pressed_Key = K;
      Hot     : constant Boolean := Enabled and then S.Hot and then S.Hot_Key = K;
      Night   : constant Boolean := Dark (Colors);
      Style   : constant Button_Style :=
        (if not Enabled then Button_Disabled
         elsif Down then Button_Pressed
         elsif K = Equals_Pad then Button_Active
         elsif Hot then Button_Hot
         else Button_Normal);
      Key_Theme : Theme := Colors;
      Ink       : Color;
      Text      : constant String := Caption (K, Mode (S));
   begin
      if Is_Empty (Box) then
         return;
      end if;

      --  Always register in Control_Map + Accessibility for audit & hit integrity.
      Controls.Add_Button (S.Map, ID, Box, S.Bounds);
      Controls.Record_Semantic
        (S.Map, ID, A11y.Role_Button, Box, Accessible_Name (K),
         state => (Disabled => not Enabled, others => False));

      if not Paint or else Box.w < 4 or else Box.h < 4 then
         return;
      end if;

      if K = Equals_Pad then
         Key_Theme.selection := (if Hot then Scale_Color (APP_COLOR, 110, 100) else APP_COLOR);
         Ink := WHITE;
      elsif K in Operator_Pad then
         Key_Theme.face := Mix (Colors.face, APP_COLOR, (if Night then 24 else 18));
         Ink := (if Enabled then Mix (Colors.text, APP_COLOR, (if Night then 35 else 55)) else Colors.muted);
      elsif K in Digit_Pad | Point_Pad then
         Key_Theme.face :=
           (if Night then Mix (Colors.face, Colors.highlight, 18)
            else Mix (Colors.field, Colors.face, 28));
         Ink := (if Enabled then Colors.text else Colors.muted);
      elsif K = Clear_Pad then
         Key_Theme.face := Mix (Colors.face, Colors.danger, (if Night then 14 else 8));
         Ink := Colors.danger;
      elsif K in Bitwise_Pad | Function_Pad then
         Key_Theme.face := Mix (Colors.panel, Colors.face, 40);
         Ink := (if Enabled then Mix (Colors.text, APP_COLOR, (if Night then 24 else 35)) else Colors.muted);
      else
         Key_Theme.face := Mix (Colors.panel, Colors.face, 55);
         Ink := (if Enabled then Colors.text else Colors.muted);
      end if;

      Draw_Button_Frame (C, Box, Key_Theme, Style);

      declare
         Face : constant Rect := (Box.x, Box.y + (if Down then 1 else 0), Box.w, Box.h);
      begin
         if Has_Symbol (K) then
            Draw_Symbol (S, C, Face, Symbol_Of (K), Ink);
         elsif K in Large_Pad then
            declare
               Big     : constant Canvas := Scaled (C, Face, KEY_NUMERATOR, KEY_DENOMINATOR);
               W_Text  : constant Natural := UI_Text_Width (Text);
               Inner_W : constant Natural := Face.w * KEY_DENOMINATOR / KEY_NUMERATOR;
               Inner_H : constant Natural := Face.h * KEY_DENOMINATOR / KEY_NUMERATOR;
            begin
               Draw_UI_Text_Transparent
                 (Big, (if Inner_W > W_Text then (Inner_W - W_Text) / 2 else 0),
                  (if Inner_H > UI_Text_Height then (Inner_H - UI_Text_Height) / 2 else 0), Text, Ink);
            end;
         else
            declare
               W_Text : constant Natural := UI_Text_Width (Text);
            begin
               Draw_UI_Text_Transparent
                 (C, Face.x + (if Face.w > W_Text then (Face.w - W_Text) / 2 else 0),
                  Face.y + (if Face.h > UI_Text_Height then (Face.h - UI_Text_Height) / 2 else 0), Text, Ink);
            end;
         end if;
      end;
   end Draw_Key;

   --  Numeric result elision for arbitrary-precision outputs (which can span
   --  tens of thousands of digits like 2^100000 or 100!) without falsely
   --  tripping UI label truncation telemetry.
   function Elide_Number_Head (Text : String; Max_W : Natural) return String is
      Dots_W : constant Natural := UI_Text_Width ("...");
      Lo, Hi, Mid : Natural;
   begin
      if Text'Length = 0 or else Max_W = 0 then
         return "";
      end if;
      if UI_Text_Width (Text) <= Max_W then
         return Text;
      end if;
      if Dots_W > Max_W then
         return "";
      end if;
      Lo := 0;
      Hi := Text'Length;
      while Lo < Hi loop
         Mid := (Lo + Hi + 1) / 2;
         if UI_Text_Width (Text (Text'First .. Text'First + Mid - 1)) + Dots_W <= Max_W then
            Lo := Mid;
         else
            Hi := Mid - 1;
         end if;
      end loop;
      if Lo = 0 then
         return "...";
      end if;
      return Text (Text'First .. Text'First + Lo - 1) & "...";
   end Elide_Number_Head;

   function Elide_Number_Tail (Text : String; Max_W : Natural) return String is
      Dots_W : constant Natural := UI_Text_Width ("...");
      Lo, Hi, Mid : Natural;
   begin
      if Text'Length = 0 or else Max_W = 0 then
         return "";
      end if;
      if UI_Text_Width (Text) <= Max_W then
         return Text;
      end if;
      if Dots_W > Max_W then
         return "";
      end if;
      Lo := 0;
      Hi := Text'Length;
      while Lo < Hi loop
         Mid := (Lo + Hi + 1) / 2;
         if Dots_W + UI_Text_Width (Text (Text'Last - Mid + 1 .. Text'Last)) <= Max_W then
            Lo := Mid;
         else
            Hi := Mid - 1;
         end if;
      end loop;
      if Lo = 0 then
         return "...";
      end if;
      return "..." & Text (Text'Last - Lo + 1 .. Text'Last);
   end Elide_Number_Tail;

   procedure Draw_History (S : in out Shell_State; C : Canvas; Colors : Theme) is
      Area  : constant Rect := S.History_Area;
      Night : constant Boolean := Dark (Colors);
      Field : constant Color := Colors.field;
      Rule  : constant Color := Mix (Colors.field, Colors.edge, 45);
   begin
      if Is_Empty (Area) then
         return;
      end if;
      Fill_Rect (C, Area, Field);
      if Calc_History.Count (S.History) = 0 then
         declare
            Hint1 : constant String :=
              (case Mode (S) is
                  when Calc.Standard   => "Exact arithmetic: 1/3 + 1/6 = 1/2",
                  when Calc.Scientific => "Guaranteed precision error bounds",
                  when Calc.Programmer => "Fixed-width & unbounded integers");
            Hint2 : constant String :=
              (case Mode (S) is
                  when Calc.Standard   => "Try 2^100, 100!, gcd(12, 18)",
                  when Calc.Scientific => "Try sin(30) in DEG, ln(2), e^pi",
                  when Calc.Programmer => "Try 0xFF + 1, ~0, 1 << 63");
            Clip  : constant Canvas := With_Clip (C, Area);
            procedure Centered (Text : String; Y : Natural; Ink : Color) is
               W_T : constant Natural := UI_Text_Width (Text);
            begin
               if W_T <= Area.w then
                  Draw_UI_Text_Transparent (Clip, Area.x + (Area.w - W_T) / 2, Y, Text, Ink);
               else
                  Draw_UI_Text_Transparent (Clip, Area.x, Y, Fit_UI_Text (Text, Area.w), Ink);
               end if;
            end Centered;
         begin
            if Area.h >= 78 and then I.Is_Loaded (S.Hero_Icon) then
               declare
                  Icon_R : constant Rect := (Area.x + (if Area.w > 32 then (Area.w - 32) / 2 else 0),
                                             Area.y + (Area.h - 74) / 2, 32, 32);
                  Text_Y : constant Natural := Icon_R.y + 34;
               begin
                  I.Draw_Icon (Clip, Icon_R, S.Hero_Icon, Enabled => True, Use_Tint => False);
                  Centered (Hint1, Text_Y, Colors.muted);
                  Centered (Hint2, Text_Y + M.Line_Height, Mix (Colors.muted, APP_COLOR, 45));
               end;
            elsif Area.h >= 2 * M.Line_Height + 2 then
               declare
                  Top_Y : constant Natural := Area.y + (Area.h - 2 * M.Line_Height) / 2;
               begin
                  Centered (Hint1, Top_Y, Colors.muted);
                  Centered (Hint2, Top_Y + M.Line_Height, Mix (Colors.muted, APP_COLOR, 45));
               end;
            elsif Area.h >= M.Line_Height then
               Centered (Hint2, Area.y + (Area.h - M.Line_Height) / 2, Mix (Colors.muted, APP_COLOR, 45));
            end if;
         end;
         return;
      end if;

      for Index in S.Scroll + 1 .. Natural'Min (Calc_History.Count (S.History), S.Scroll + Visible_Rows (S) + 1) loop
         declare
            Row : constant Rect := Row_Area (S, Index);
         begin
            if not Is_Empty (Row) then
               declare
                  Selected    : constant Boolean := Index = S.Selected;
                  Back        : constant Color :=
                    (if Selected then Mix (Field, APP_COLOR, (if Night then 28 else 16))
                     elsif Index mod 2 = 0 then Mix (Field, Colors.panel, 35)
                     else Field);
                  Clip        : constant Canvas := With_Clip (C, Row);
                  T           : constant Calc_History.Texts := Calc_History.Shown (S.History, Index);
                  Approximate : constant Boolean := not T.Exact;
                  Based       : constant Boolean := T.Programmer and then Programmer (S);
                  Width       : constant Natural := (if Row.w > 2 * ROW_INSET then Row.w - 2 * ROW_INSET else 0);
               begin
                  Fill_Rect (C, Row, Back);
                  Fill_Rect (C, (Row.x, Row.y + Row.h - 1, Row.w, 1), Rule);
                  if Selected then
                     Fill_Rect (C, (Row.x, Row.y, 3, Row.h - 1), APP_COLOR);
                  end if;
                  Draw_Code_Text_Transparent
                    (Clip, Row.x + ROW_INSET, Row.y + 3,
                     Fit_Code_Text (Calc_History.Source (S.History, Index).all, Width), Colors.muted);
                  declare
                     Room  : constant Natural :=
                       (if Width > APPROXIMATELY_WIDTH then Width - APPROXIMATELY_WIDTH else 0);
                     Shown : constant String :=
                       (if Based then Elide_Number_Tail (Based_Text (T, S.Choice.Base), Room)
                        else Elide_Number_Head (Primary_Of (S, T), Room));
                     W_Res : constant Natural := UI_Text_Width (Shown);
                     X     : constant Natural := Row.x + Row.w - ROW_INSET - W_Res;
                     Y     : constant Natural := Row.y + Row.h - UI_Text_Height - 3;
                     Other : constant String :=
                       (if Approximate then "within " & Head (T.Bound)
                        elsif Based then (if T.Wrapped then "wrapped" else "")
                        elsif T.Whole then (if UI_Text_Width (Head (T.Decimal)) > Width
                                              or else Length (T.Decimal) > SHOWN_CHARACTERS
                                            then Image (Digit_Count (T.Decimal)) & " digits"
                                            else "")
                        else Secondary_Of (S, T));
                     Left_Room : constant Natural :=
                       (if X > Row.x + 2 * ROW_INSET + APPROXIMATELY_WIDTH
                        then X - Row.x - 2 * ROW_INSET - APPROXIMATELY_WIDTH else 0);
                  begin
                     Draw_UI_Text_Transparent (Clip, X, Y, Shown, Colors.text);
                     if Approximate and then X > APPROXIMATELY_WIDTH then
                        Draw_Approximately (Clip, X - APPROXIMATELY_WIDTH, Y, Mix (Colors.text, APP_COLOR, 60));
                     end if;
                     if (T.Whole and then not Approximate) and then Other'Length > 0 then
                        Draw_UI_Text_Transparent
                          (Clip, Row.x + Row.w - ROW_INSET - UI_Text_Width (Other), Row.y + 3, Other,
                           Mix (Colors.muted, APP_COLOR, 35));
                     elsif Other'Length > 0 and then UI_Text_Width (Other) <= Left_Room then
                        declare
                           OW   : constant Natural := UI_Text_Width (Other);
                           Left : constant Natural :=
                             X - OW - ROW_INSET - (if Approximate then APPROXIMATELY_WIDTH else 0);
                        begin
                           Draw_UI_Text_Transparent (Clip, Left, Y, Other, Mix (Colors.muted, Back, 15));
                        end;
                     end if;
                  end;
               end;
            end if;
         end;
      end loop;

      --  Subtle top scroll indicator when older entries sit above viewport.
      if S.Scroll + Visible_Rows (S) < Calc_History.Count (S.History) then
         declare
            Hint : constant String := Image (Calc_History.Count (S.History) - S.Scroll - Visible_Rows (S)) & " more";
            W_H  : constant Natural := UI_Text_Width (Hint);
            Left : constant Natural := Area.x + (if Area.w > W_H then (Area.w - W_H) / 2 else 0);
         begin
            Fill_Rect (C, (Left - ROW_INSET, Area.y, W_H + 2 * ROW_INSET, UI_Text_Height + 2),
                       Mix (Field, Colors.panel, 65));
            Draw_UI_Text_Transparent (C, Left, Area.y + 1, Hint, Colors.muted);
         end;
      end if;
   end Draw_History;

   procedure Draw_Entry (S : in out Shell_State; C : Canvas; Colors : Theme; Paint : Boolean) is
      Box    : constant Rect := S.Entry_Area;
      Text   : constant String := Editor.Content (S.Field);
      Inner  : constant Natural := (if Box.w > 2 * ENTRY_INSET then Box.w - 2 * ENTRY_INSET else 0);
      Caret  : constant Natural := CuBit.Fonts.Boundary (CuBit.Fonts.Sans, Text, Editor.Cursor (S.Field) - 1);
      From   : constant Natural := CuBit.Fonts.Boundary (CuBit.Fonts.Sans, Text, Editor.Selection_First (S.Field) - 1);
      To     : constant Natural := CuBit.Fonts.Boundary (CuBit.Fonts.Sans, Text, Editor.Selection_Last (S.Field) - 1);
      Text_Y : constant Natural := Box.y + (if Box.h > UI_Text_Height then (Box.h - UI_Text_Height) / 2 else 0);
   begin
      if Is_Empty (Box) then
         return;
      end if;

      Controls.Add (S.Map, Controls.Control_ID (Entry_Area_ID), Box, S.Bounds, Pointer_Text);
      Controls.Record_Semantic
        (S.Map, Controls.Control_ID (Entry_Area_ID), A11y.Role_Text_Field, Box, "Expression",
         value => Text, state => (Focused => not S.Bit_Focus, others => False));

      if not Paint then
         return;
      end if;

      if Caret < S.Entry_Scroll then
         S.Entry_Scroll := Caret;
      elsif Caret > S.Entry_Scroll + Inner then
         S.Entry_Scroll := Caret - Inner;
      end if;

      Draw_Sunken_Box (C, Box, Colors.field, Colors);
      if not S.Bit_Focus and then Box.w > 2 and then Box.h > 2 then
         Stroke_Rect (C, Box, APP_COLOR, APP_COLOR);
      end if;

      declare
         Area : constant Rect := (Box.x + ENTRY_INSET, Box.y + 2, Inner, (if Box.h > 4 then Box.h - 4 else 0));
         Clip : constant Canvas := With_Clip (C, Area);
         X0   : constant Integer := Integer (Area.x) - Integer (S.Entry_Scroll);
         function At_X (Offset : Natural) return Natural is
           (Natural (Integer'Max (0, X0 + Integer (Offset))));
         Placeholder : constant String :=
           (case Mode (S) is
               when Calc.Standard   => "Expression (e.g. 2/3 + 1/6)",
               when Calc.Scientific => "Expression (e.g. sin(pi/6))",
               when Calc.Programmer => "Expression (e.g. 0xF0 | 0b1010)");
      begin
         if From < To then
            Fill_Rect (Clip, (At_X (From), Text_Y, To - From, UI_Text_Height), Mix (Colors.field, APP_COLOR, 30));
         end if;
         if Text'Length = 0 then
            Draw_UI_Text_Transparent (Clip, Area.x, Text_Y, Fit_UI_Text (Placeholder, Area.w), Colors.muted);
         elsif X0 >= 0 then
            Draw_UI_Text_Transparent (Clip, Natural (X0), Text_Y, Text, Colors.text);
         else
            declare
               First : constant Natural := CuBit.Fonts.Boundary_At (CuBit.Fonts.Sans, Text, S.Entry_Scroll);
               Skip  : constant Natural := CuBit.Fonts.Boundary (CuBit.Fonts.Sans, Text, First);
            begin
               Draw_UI_Text_Transparent
                 (Clip, At_X (Skip), Text_Y, Text (Text'First + First .. Text'Last), Colors.text);
            end;
         end if;
         if Has_Error_Badge (S) and then S.Failure_Column in 1 .. Text'Length then
            declare
               Left  : constant Natural := CuBit.Fonts.Boundary (CuBit.Fonts.Sans, Text, S.Failure_Column - 1);
               Right : constant Natural := CuBit.Fonts.Boundary (CuBit.Fonts.Sans, Text, S.Failure_Column);
            begin
               Fill_Rect (Clip, (At_X (Left), Text_Y + UI_Text_Height, Natural'Max (Right - Left, 4), 2), Colors.danger);
            end;
         end if;
         if not S.Bit_Focus then
            Fill_Rect (Clip, (At_X (Caret), Text_Y - 1, 2, UI_Text_Height + 2), APP_COLOR);
         end if;
      end;
   end Draw_Entry;

   procedure Draw_Readout (S : Shell_State; C : Canvas; Colors : Theme) is
      T       : constant Calc_History.Texts := Current (S);
      Big     : constant Rect := S.Big_Area;
      Line    : constant Rect := S.Secondary_Area;
      Waiting : constant Boolean := S.Failure /= Calc_Engine.No_Failure;
   begin
      if not Is_Empty (Big) and then not Waiting then
         declare
            View    : constant Canvas := Scaled (C, Big, BIG_NUMERATOR, BIG_DENOMINATOR);
            Inner_W : constant Natural := Big.w * BIG_DENOMINATOR / BIG_NUMERATOR;
            Text    : constant String := Preview_Primary (S);
            Room    : constant Natural :=
              (if Inner_W > APPROXIMATELY_WIDTH + 2 then Inner_W - APPROXIMATELY_WIDTH - 2 else 0);
            Based   : constant Boolean := T.Programmer and then Programmer (S);
            Shown   : constant String :=
              (if Based then Elide_Number_Tail (Text, Room) else Elide_Number_Head (Text, Room));
            W_Res   : constant Natural := UI_Text_Width (Shown);
            Ink     : constant Color :=
              (if Editor.Length (S.Field) = 0 then Mix (Colors.text, Colors.field, 30) else Colors.text);
         begin
            Draw_UI_Text_Transparent (View, (if Inner_W > W_Res then Inner_W - W_Res else 0), 0, Shown, Ink);
            if T.Decimal /= null and then not T.Exact and then Inner_W >= W_Res + APPROXIMATELY_WIDTH then
               Draw_Approximately (View, Inner_W - W_Res - APPROXIMATELY_WIDTH, 0, Mix (Ink, APP_COLOR, 60));
            end if;
         end;
      end if;

      if not Is_Empty (Line) then
         declare
            Message : constant String :=
              (if S.Failure = Calc_Engine.No_Failure then Secondary_Of (S, T)
               elsif Incomplete (S) then "..."
               else Calc_Engine.Message (S.Failure));
            Shown   : constant String := Fit_UI_Text (Message, Line.w);
            W_Msg   : constant Natural := UI_Text_Width (Shown);
            Text_Y  : constant Natural := Line.y + (if Line.h > UI_Text_Height then (Line.h - UI_Text_Height) / 2 else 0);
            Ink     : constant Color :=
              (if Has_Error_Badge (S) then Colors.danger
               elsif Has_Wrapped_Badge (S) then Mix (Colors.danger, Colors.muted, 40)
               else Colors.muted);
         begin
            Draw_UI_Text_Transparent
              (With_Clip (C, Line), Line.x + (if Line.w > W_Msg then Line.w - W_Msg else 0), Text_Y, Shown, Ink);
         end;
      end if;
   end Draw_Readout;

   procedure Draw_Bases (S : in out Shell_State; C : Canvas; Colors : Theme; Paint : Boolean) is
      T    : constant Calc_History.Texts := Current (S);
      Back : constant Color := Colors.panel;
   begin
      if Is_Empty (S.Bases_Area) then
         return;
      end if;
      for Index in BASE_ROWS'Range loop
         declare
            Base   : constant Calc.Base_Member := BASE_ROWS (Index);
            Row    : constant Rect := Base_Row_Area (S, Base);
            ID     : constant Controls.Control_ID := Base_Row_Base_ID + (Index - BASE_ROWS'First);
            Chosen : constant Boolean := Base = S.Choice.Base;
         begin
            Controls.Add_Button (S.Map, ID, Row, S.Bounds);
            Controls.Record_Semantic
              (S.Map, ID, A11y.Role_Button, Row, Base_Accessible_Name (Base),
               state => (Selected => Chosen, others => False));
            if Paint then
               declare
                  Value  : constant String := Based_Text (T, Base, Bare => True);
                  Room   : constant Natural :=
                    (if Row.w > BASE_LABEL_WIDTH + ROW_INSET then Row.w - BASE_LABEL_WIDTH - ROW_INSET else 0);
                  Shown  : constant String := Elide_Number_Tail (Value, Room);
                  W_Val  : constant Natural := UI_Text_Width (Shown);
                  Text_Y : constant Natural := Row.y + (if Row.h > UI_Text_Height then (Row.h - UI_Text_Height) / 2 else 0);
               begin
                  if Chosen then
                     Fill_Rect (C, Row, Mix (Back, APP_COLOR, 18));
                     Fill_Rect (C, (Row.x, Row.y, 3, Row.h), APP_COLOR);
                  end if;
                  Draw_Code_Text_Transparent
                    (C, Row.x + ROW_INSET / 2 + 2, Text_Y, Base_Caption (Base),
                     (if Chosen then APP_COLOR else Colors.muted));
                  Draw_UI_Text_Transparent
                    (With_Clip (C, Row), Row.x + Row.w - W_Val - ROW_INSET / 2, Text_Y, Shown,
                     (if Chosen then Colors.text else Mix (Colors.text, Back, 25)));
               end;
            end if;
         end;
      end loop;
   end Draw_Bases;

   procedure Draw_Bits (S : in out Shell_State; C : Canvas; Colors : Theme; Paint : Boolean) is
      T     : constant Calc_History.Texts := Current (S);
      Width : constant Positive := View_Bits (S);
      Bits  : constant String := Tail (T.Bits);
      Live  : constant Boolean := T.Programmer and then Bits'Length = Width;
      Back  : constant Color := Colors.panel;
      One   : constant Color := Mix (Back, APP_COLOR, 30);
   begin
      if Is_Empty (S.Bits_Area) then
         return;
      end if;
      Controls.Add_Button (S.Map, Controls.Control_ID (Bits_Area_ID), S.Bits_Area, S.Bounds);
      Controls.Record_Semantic
        (S.Map, Controls.Control_ID (Bits_Area_ID), A11y.Role_Button, S.Bits_Area, "Bit field",
         state => (Focused => S.Bit_Focus, others => False));

      if not Paint then
         return;
      end if;

      for Row in 0 .. (Width + BITS_PER_ROW - 1) / BITS_PER_ROW - 1 loop
         declare
            High       : constant Natural := Width - 1 - Row * BITS_PER_ROW;
            Label_Text : constant String := Image (High);
            First      : constant Rect := Bit_Area (S, High);
            LW         : constant Natural := Code_Text_Width (Label_Text);
         begin
            Draw_Code_Text_Transparent
              (C, S.Bits_Area.x + (if BIT_LABEL_WIDTH > LW + 4 then BIT_LABEL_WIDTH - LW - 4 else 0),
               First.y + (if First.h > Code_Text_Height then (First.h - Code_Text_Height) / 2 else 0), Label_Text,
               Colors.muted);
         end;
      end loop;
      for Bit in 0 .. Width - 1 loop
         declare
            Cell    : constant Rect := Bit_Area (S, Bit);
            Set_Bit : constant Boolean := Live and then Bits (Bits'Last - Bit) = '1';
            Digit   : constant String := (if Set_Bit then "1" else "0");
            W_Dig   : constant Natural := Code_Text_Width (Digit);
         begin
            if Set_Bit and then Cell.w > 2 and then Cell.h > 2 then
               Fill_Rect (C, (Cell.x + 1, Cell.y + 1, Cell.w - 2, Cell.h - 2), One);
               Stroke_Rect (C, (Cell.x + 1, Cell.y + 1, Cell.w - 2, Cell.h - 2),
                            Mix (One, Colors.highlight, 35), Mix (One, Colors.shadow, 35));
            end if;
            if S.Bit_Focus and then Bit = S.Bit_Cursor then
               Stroke_Rect (C, Cell, APP_COLOR, APP_COLOR);
            end if;
            Draw_Code_Text_Transparent
              (C, Cell.x + (if Cell.w > W_Dig then (Cell.w - W_Dig) / 2 else 0),
               Cell.y + (if Cell.h > Code_Text_Height then (Cell.h - Code_Text_Height) / 2 else 0), Digit,
               (if Set_Bit then Colors.text elsif Live then Mix (Colors.muted, Back, 20)
                else Mix (Colors.muted, Back, 50)));
         end;
      end loop;
   end Draw_Bits;

   procedure Draw_Help (S : Shell_State; C : Canvas; Colors : Theme) is
      LINES : constant := 18;
      function Line_Text (Row : Positive) return String is
        (case Row is
            when 1 => "Keys",
            when 2 => "Enter  evaluate      Esc  clear",
            when 3 => "Up / Down  recall history",
            when 4 => "Ctrl+C  copy    Ctrl+Shift+C  decimal",
            when 5 => "Ctrl+1/2/3  Std / Sci / Prog",
            when 6 => "Ctrl+U  angle   Ctrl+D  fractions",
            when 7 => "Ctrl+W  word   Ctrl+B  base   Ctrl+S  sign",
            when 8 => "Tab  bit field (Programmer)",
            when 10 => "Expressions",
            when 11 => "+ - * / ^ mod ! ( )  ans pi e",
            when 12 => "sqrt root(x,n) abs floor ceil round",
            when 13 => "sin cos tan asin acos atan ln log exp",
            when 14 => "& | xor ~ << >> rotl(x,n) rotr(x,n)",
            when 15 => "0x1F 0o17 0b101   1.5e-3   -2^2 = -4",
            when 17 => "Exact unless marked (~); all digits",
            when 18 => "shown stay within the error bound.",
            when others => "");
      HEADINGS : constant array (1 .. LINES) of Boolean := [1 | 10 => True, others => False];
      Client   : constant Rect :=
        (S.Bounds.x,
         S.Bounds.y + MENU_BAR_HEIGHT,
         S.Bounds.w,
         (if S.Bounds.h > MENU_BAR_HEIGHT then S.Bounds.h - MENU_BAR_HEIGHT else 0));
      Step_Y   : constant Positive := HELP_LINE - 1;
      Title_H  : constant Positive := M.Title_Bar_Height + M.Space_S;
      W_Box    : constant Natural :=
        Natural'Min (HELP_WIDTH, (if Client.w > 2 * M.Space_M then Client.w - 2 * M.Space_M else 0));
      H_Box    : constant Natural :=
        Natural'Min
          (LINES * Step_Y + Title_H + M.Space_M,
           (if Client.h > 2 * M.Space_S then Client.h - 2 * M.Space_S else Client.h));
      Frame    : Rect;
   begin
      if Is_Empty (Client) then
         return;
      end if;
      Draw_Modal_Frame (C, Client, Colors, W_Box, H_Box, "Keys and Functions", Frame);
      declare
         Body_R : constant Rect :=
           (Frame.x,
            Frame.y + Title_H,
            Frame.w,
            (if Frame.h > Title_H then Frame.h - Title_H else 0));
         Clip   : constant Canvas := With_Clip (C, Body_R);
         Inner  : constant Natural := (if Frame.w > 2 * M.Space_M then Frame.w - 2 * M.Space_M else 0);
      begin
         for Row in 1 .. LINES loop
            Draw_UI_Text_Transparent
              (Clip, Frame.x + M.Space_M, Body_R.y + (Row - 1) * Step_Y,
               Fit_UI_Text (Line_Text (Row), Inner),
               (if HEADINGS (Row) then APP_COLOR else Colors.text));
         end loop;
      end;
   end Draw_Help;

   procedure Draw_Quiet_Status (S : Shell_State; C : Canvas; Colors : Theme) is
      Hints : SL.Line;
      Lead  : constant String :=
        (if S.Status_Failure or else S.Status_Transient then S.Status (1 .. S.Status_Length) else "");
      Right : constant String :=
        (case Mode (S) is
            when Calc.Standard | Calc.Scientific => Image (S.Places) & " dp",
            when Calc.Programmer => "");
   begin
      if Is_Empty (S.Status_Area) then
         return;
      end if;
      SL.Clear (Hints);
      SL.Add_Hint (Hints, +K.Enter, "Eval");
      if Programmer (S) then
         SL.Add_Hint (Hints, +K.Tab, "Bits");
      end if;
      SL.Add_Hint (Hints, K.Ctrl + K.C, "Copy");
      SL.Add_Hint (Hints, +K.Escape, "Clear");
      SL.Add_Hint (Hints, +K.F1, "Help");
      SL.Draw (C, S.Status_Area, Colors, Lead, Hints, Right);
   end Draw_Quiet_Status;

   procedure Render_Internal
     (St      : aliased in out Shell_State;
      C       : Canvas;
      Audited : Boolean)
   is
      Colors : constant Theme := Current_Theme;
      Clip   : constant Rect := (if C.clipEnabled then C.clip else St.Bounds);
      function Touches (Area : Rect) return Boolean is
        (not Is_Empty (Area) and then not Is_Empty (Clip)
         and then Area.x < Clip.x + Clip.w and then Clip.x < Area.x + Area.w
         and then Area.y < Clip.y + Clip.h and then Clip.y < Area.y + Area.h);
      Modal_Active : constant Boolean := MD.Is_Open (St.Help_Dialog) or else St.Help_On;
      Idle_UI      : CuBit.UI.State.UI_State;
      Extras       : constant BR.Render_Extras :=
        (Icons            => Lookup_Icon'Unrestricted_Access,
         Badges           => null,
         Tips             => St.Tips'Unchecked_Access,
         Dialog           => St.Help_Dialog'Unchecked_Access,
         Help_Art         => St.Help_Art'Unchecked_Access,
         Full_Bounds      => St.Bounds,
         Activate_Help_ID => St.Activate_Help_ID,
            others => <>);
   begin
      Build_Layout (St);
      Controls.Clear (St.Map);
      TT.Clear (St.Tips);
      if Audited then
         A11y.Reset (St.A11y_Snap);
         Controls.Attach_Accessibility (St.Map, St.A11y_Snap'Unchecked_Access);
      else
         Controls.Attach_Accessibility (St.Map, null);
      end if;

      Fill_Rect (C, St.Bounds, Colors.face);

      --  1. Render entire Boxes tree (toolbar, chrome panels, segmented controls,
      --     exception badges, isometric icons, contextual help bubble).
      Current_Shell := St'Unchecked_Access;
      if Modal_Active then
         BR.Draw (C, Idle_UI, St.Map, St.Layout, Colors, St.Bounds, Retained_Input => True, Extras => Extras);
      else
         BR.Draw (C, St.UI, St.Map, St.Layout, Colors, St.Bounds, Retained_Input => True, Extras => Extras);
      end if;
      Current_Shell := null;
      St.Activate_Help_ID := Controls.NO_CONTROL;

      --  Hover tooltip for Copy icon button.
      TT.Set (St.Tips, Controls.Control_ID (Copy_Btn_ID), "Copy result", Hint => K.Ctrl + K.C);

      --  2. History tape custom canvas.
      if Touches (St.History_Area) then
         Draw_History (St, C, Colors);
      end if;

      --  3. Programmer Signed/Unsigned 3D beveled toggle button.
      if Programmer (St) then
         declare
            Sign_Box : constant Rect := B.Bounds (St.Layout, Signed_Toggle_ID);
            Sign_Res : Widget_Result;
            pragma Warnings (Off, Sign_Res);
         begin
            if not Is_Empty (Sign_Box) then
               if Modal_Active then
                  W.Toggle_Button
                    (C, Idle_UI, St.Map,
                     Controls.Control_ID (Signed_Toggle_ID), Sign_Box, St.Bounds, Colors,
                     (if St.Choice.Signed then SIGNED_TEXT else UNSIGNED_TEXT),
                     active => St.Choice.Signed, result => Sign_Res);
               else
                  W.Toggle_Button
                    (C, St.UI, St.Map,
                     Controls.Control_ID (Signed_Toggle_ID), Sign_Box, St.Bounds, Colors,
                     (if St.Choice.Signed then SIGNED_TEXT else UNSIGNED_TEXT),
                     active => St.Choice.Signed, result => Sign_Res);
               end if;
            end if;
         end;
      end if;

      --  4. Expression entry & sunken readout.
      Draw_Entry (St, C, Colors, Paint => Touches (St.Entry_Area));
      if Touches (St.Display_Area) then
         Draw_Readout (St, C, Colors);
      end if;

      --  5. Programmer bases & bit grid.
      if Programmer (St) then
         Draw_Bases (St, C, Colors, Paint => Touches (St.Bases_Area));
         Draw_Bits (St, C, Colors, Paint => Touches (St.Bits_Area));
      end if;

      --  6. 3D beveled Machined Alloy keypad grid.
      declare
         G : constant Key_Grid := Grid (Mode (St));
      begin
         for Row in G'Range (1) loop
            for Column in G'Range (2) loop
               declare
                  K_Item : constant Pad_Key := G (Row, Column);
                  K_Box  : constant Rect := Key_Area (St, K_Item);
               begin
                  Draw_Key (St, C, K_Item, K_Box, Colors, Paint => Touches (K_Box));
               end;
            end loop;
         end loop;
      end;

      --  7. Quiet status bar with raised shortcut keycaps.
      if Touches (St.Status_Area) then
         Draw_Quiet_Status (St, C, Colors);
      end if;

      --  8. F1 full reference modal (Machined Alloy Draw_Modal_Frame).
      if St.Help_On then
         Draw_Help (St, C, Colors);
      end if;

      --  9. Top Menu Bar & popup overlay.
      St.Menu_Model := Build_Menus (St);
      declare
         Whole : Canvas := C;
      begin
         Whole.inputClipEnabled := True;
         Whole.inputClip := St.Bounds;
         Menus.Draw (Whole, St.Map, St.Menu, St.Menu_Model, MENU_BASE, St.Menu_Area, Colors, Menu_Popup_Width,
                     MENU_ROW_HEIGHT);
      end;
      St.Popup_Area := Popup_Of (St);

      --  10. Contextual help dialog or hover tooltip drawn last.
      if MD.Is_Open (St.Help_Dialog) then
         MD.Draw (C, St.Help_Dialog, St.Bounds, Colors, St.UI.pointer.x, St.UI.pointer.y);
      elsif not Menus.Is_Open (St.Menu) and then not St.Help_On then
         TT.Draw (C, St.Tip, St.Tips, St.Bounds, Colors);
      end if;

      if Audited then
         Controls.Attach_Accessibility (St.Map, null);
      end if;
   end Render_Internal;

   procedure Render (S : in out Shell; C : Canvas) is
   begin
      Render_Internal (S.State.all, C, Audited => False);
   end Render;

   procedure Render_Audited
     (S                 : in out Shell;
      C                 : Canvas;
      Audit             : out CuBit.UI.Test_Audit.Layout_Audit_Result;
      Check_Truncations : Boolean := True)
   is
   begin
      Reset_Truncation_Audit (Enable => Check_Truncations);
      Render_Internal (S.State.all, C, Audited => True);
      Audit := CuBit.UI.Test_Audit.Audit_Layout
        (S.State.Layout, S.State.Map, S.State.A11y_Snap, Check_Truncations => Check_Truncations);
      Reset_Truncation_Audit (Enable => False);
   end Render_Audited;
end Calc_Shells;
