------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure data-driven keyboard layouts for osk.app: QWERTY (ABC), Symbols (123),
--  International accented Latin (Intl), Greek (Ελλ), Cyrillic (Рус), and
--  Emoji Picker — all sharing the same Unicode scalar (Inject_IME_Text) +
--  HID key (Inject_IME_Key) protocol.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Desktop_Protocol;

package OSK_Layouts with SPARK_Mode is
   package DP renames CuBit.Desktop_Protocol;

   type Keyboard_Mode is
     (Mode_ABC,
      Mode_Symbols,
      Mode_Intl,
      Mode_Greek,
      Mode_Cyrillic,
      Mode_Emoji);

   type Key_Kind is
     (Key_None,
      Key_Char,      --  Commits Unicode scalar Codepoint via Inject_IME_Text
      Key_HID,       --  Commits non-Super HID key via Inject_IME_Key
      Key_Shift,     --  Toggles one-shot Shift (double-tap = Caps Lock)
      Key_Mode_ABC,
      Key_Mode_Sym,
      Key_Mode_Intl,
      Key_Mode_Greek,
      Key_Mode_Cyrillic,
      Key_Mode_Emoji,
      Key_Hide);

   Max_Label_Len : constant := 12;
   subtype Label_Length is Natural range 0 .. Max_Label_Len;
   subtype Label_String is String (1 .. Max_Label_Len);

   type Key_Def is record
      Kind        : Key_Kind := Key_None;
      Label       : Label_String := [others => ' '];
      Label_Len   : Label_Length := 0;
      Codepoint   : Unsigned_32 := 0;
      Shift_CP    : Unsigned_32 := 0;
      Shift_Label : Label_String := [others => ' '];
      Shift_Len   : Label_Length := 0;
      HID         : DP.HID_Usage := DP.No_HID_Usage;
      Weight      : Positive := 10; --  Relative key width (10 = 1u, 15 = 1.5u, 42 = Space)
      Accent      : Boolean := False;
   end record;

   Max_Rows : constant := 4;
   Max_Cols : constant := 11;
   subtype Row_Index is Positive range 1 .. Max_Rows;
   subtype Col_Index is Positive range 1 .. Max_Cols;

   type Key_Row is array (Col_Index) of Key_Def;
   type Key_Grid is array (Row_Index) of Key_Row;

   function Pad12 (S : String) return Label_String is
     ([for I in 1 .. Max_Label_Len =>
         (if I <= S'Length then S (S'First + (I - 1)) else ' ')]);

   function Ch
     (Low, High : Character; Weight : Positive := 10) return Key_Def is
     ((Kind        => Key_Char,
       Label       => Pad12 ([1 => Low]),
       Label_Len   => 1,
       Codepoint   => Character'Pos (Low),
       Shift_CP    => Character'Pos (High),
       Shift_Label => Pad12 ([1 => High]),
       Shift_Len   => 1,
       HID         => DP.No_HID_Usage,
       Weight      => Weight,
       Accent      => False));

   function Uni
     (Lbl : String; CP : Unsigned_32; Weight : Positive := 10) return Key_Def is
     ((Kind        => Key_Char,
       Label       => Pad12 (Lbl),
       Label_Len   => Natural'Min (Lbl'Length, Max_Label_Len),
       Codepoint   => CP,
       Shift_CP    => CP,
       Shift_Label => Pad12 (Lbl),
       Shift_Len   => Natural'Min (Lbl'Length, Max_Label_Len),
       HID         => DP.No_HID_Usage,
       Weight      => Weight,
       Accent      => False));

   function Uni_Pair
     (Low_Lbl : String; Low_CP : Unsigned_32;
      High_Lbl : String; High_CP : Unsigned_32;
      Weight : Positive := 10) return Key_Def is
     ((Kind        => Key_Char,
       Label       => Pad12 (Low_Lbl),
       Label_Len   => Natural'Min (Low_Lbl'Length, Max_Label_Len),
       Codepoint   => Low_CP,
       Shift_CP    => High_CP,
       Shift_Label => Pad12 (High_Lbl),
       Shift_Len   => Natural'Min (High_Lbl'Length, Max_Label_Len),
       HID         => DP.No_HID_Usage,
       Weight      => Weight,
       Accent      => False));

   function Special
     (K : Key_Kind; Lbl : String; Usage_ID : DP.HID_Usage_ID := 0;
      Weight : Positive := 14; Accent : Boolean := False) return Key_Def is
     ((Kind        => K,
       Label       => Pad12 (Lbl),
       Label_Len   => Natural'Min (Lbl'Length, Max_Label_Len),
       Codepoint   => 0,
       Shift_CP    => 0,
       Shift_Label => Pad12 (Lbl),
       Shift_Len   => Natural'Min (Lbl'Length, Max_Label_Len),
       HID         => (if K = Key_HID then (Usage_ID, DP.HID_Page_Keyboard) else DP.No_HID_Usage),
       Weight      => Weight,
       Accent      => Accent));

   Empty_Key : constant Key_Def :=
     (Kind        => Key_None,
      Label       => [others => ' '],
      Label_Len   => 0,
      Codepoint   => 0,
      Shift_CP    => 0,
      Shift_Label => [others => ' '],
      Shift_Len   => 0,
      HID         => DP.No_HID_Usage,
      Weight      => 10,
      Accent      => False);

   --  Shared bottom action row (Space, punctuation, arrows, Enter).
   Bottom_Row : constant Key_Row :=
     [1  => Special (Key_HID, "Tab", 16#002B#, Weight => 13),
      2  => Special (Key_HID, "Esc", 16#0029#, Weight => 13),
      3  => Ch (',', '<', Weight => 10),
      4  => Uni ("Space", 16#0020#, Weight => 42),
      5  => Ch ('.', '>', Weight => 10),
      6  => Special (Key_HID, "←", 16#0050#, Weight => 11),
      7  => Special (Key_HID, "→", 16#004F#, Weight => 11),
      8  => Special (Key_HID, "Enter", 16#0028#, Weight => 18, Accent => True),
      9  => Empty_Key,
      10 => Empty_Key,
      11 => Empty_Key];

   ABC_Grid : constant Key_Grid :=
     [1 => [Ch ('q', 'Q'), Ch ('w', 'W'), Ch ('e', 'E'), Ch ('r', 'R'), Ch ('t', 'T'),
            Ch ('y', 'Y'), Ch ('u', 'U'), Ch ('i', 'I'), Ch ('o', 'O'), Ch ('p', 'P'),
            Special (Key_HID, "Bksp", 16#002A#, Weight => 16)],
      2 => [Ch ('a', 'A'), Ch ('s', 'S'), Ch ('d', 'D'), Ch ('f', 'F'), Ch ('g', 'G'),
            Ch ('h', 'H'), Ch ('j', 'J'), Ch ('k', 'K'), Ch ('l', 'L'), Ch (';', ':'),
            Ch (''', '"')],
      3 => [Special (Key_Shift, "Shift", Weight => 16),
            Ch ('z', 'Z'), Ch ('x', 'X'), Ch ('c', 'C'), Ch ('v', 'V'), Ch ('b', 'B'),
            Ch ('n', 'N'), Ch ('m', 'M'), Ch ('-', '_'), Ch ('/', '?'),
            Special (Key_HID, "Del", 16#004C#, Weight => 14)],
      4 => Bottom_Row];

   Symbols_Grid : constant Key_Grid :=
     [1 => [Ch ('1', '!'), Ch ('2', '@'), Ch ('3', '#'), Ch ('4', '$'), Ch ('5', '%'),
            Ch ('6', '^'), Ch ('7', '&'), Ch ('8', '*'), Ch ('9', '('), Ch ('0', ')'),
            Special (Key_HID, "Bksp", 16#002A#, Weight => 16)],
      2 => [Ch ('@', '@'), Ch ('#', '#'), Ch ('$', '$'), Ch ('%', '%'), Ch ('&', '&'),
            Ch ('-', '_'), Ch ('+', '='), Ch ('(', '['), Ch (')', ']'), Ch ('/', '\'),
            Ch (':', ';')],
      3 => [Ch ('!', '!'), Ch ('?', '?'), Ch ('"', '"'), Ch (''', '''), Ch ('~', '`'),
            Ch ('[', '{'), Ch (']', '}'), Ch ('<', '<'), Ch ('>', '>'), Ch ('|', '|'),
            Special (Key_HID, "Del", 16#004C#, Weight => 14)],
      4 => Bottom_Row];

   --  International accented Latin & currency (real UTF-8 glyphs rendered natively!)
   Intl_Grid : constant Key_Grid :=
     [1 => [Uni_Pair ("á", 16#00E1#, "Á", 16#00C1#),
            Uni_Pair ("é", 16#00E9#, "É", 16#00C9#),
            Uni_Pair ("í", 16#00ED#, "Í", 16#00CD#),
            Uni_Pair ("ó", 16#00F3#, "Ó", 16#00D3#),
            Uni_Pair ("ú", 16#00FA#, "Ú", 16#00DA#),
            Uni_Pair ("ñ", 16#00F1#, "Ñ", 16#00D1#),
            Uni_Pair ("ü", 16#00FC#, "Ü", 16#00DC#),
            Uni_Pair ("ç", 16#00E7#, "Ç", 16#00C7#),
            Uni ("ß", 16#00DF#),
            Uni ("¿", 16#00BF#),
            Special (Key_HID, "Bksp", 16#002A#, Weight => 16)],
      2 => [Uni_Pair ("à", 16#00E0#, "À", 16#00C0#),
            Uni_Pair ("è", 16#00E8#, "È", 16#00C8#),
            Uni_Pair ("ì", 16#00EC#, "Ì", 16#00CC#),
            Uni_Pair ("ò", 16#00F2#, "Ò", 16#00D2#),
            Uni_Pair ("ù", 16#00F9#, "Ù", 16#00D9#),
            Uni_Pair ("ê", 16#00EA#, "Ê", 16#00CA#),
            Uni_Pair ("ô", 16#00F4#, "Ô", 16#00D4#),
            Uni_Pair ("ł", 16#0142#, "Ł", 16#0141#),
            Uni_Pair ("č", 16#010D#, "Č", 16#010C#),
            Uni_Pair ("š", 16#0161#, "Š", 16#0160#),
            Uni ("¡", 16#00A1#)],
      3 => [Special (Key_Shift, "Shift", Weight => 16),
            Uni_Pair ("ä", 16#00E4#, "Ä", 16#00C4#),
            Uni_Pair ("ö", 16#00F6#, "Ö", 16#00D6#),
            Uni_Pair ("å", 16#00E5#, "Å", 16#00C5#),
            Uni_Pair ("ø", 16#00F8#, "Ø", 16#00D8#),
            Uni_Pair ("æ", 16#00E6#, "Æ", 16#00C6#),
            Uni_Pair ("œ", 16#0153#, "Œ", 16#0152#),
            Uni ("€", 16#20AC#),
            Uni ("£", 16#00A3#),
            Uni ("¥", 16#00A5#),
            Special (Key_HID, "Del", 16#004C#, Weight => 14)],
      4 => Bottom_Row];

   --  Greek layout (Ελληνικά) using IBM Plex native Greek Unicode glyphs
   Greek_Grid : constant Key_Grid :=
     [1 => [Uni_Pair ("ς", 16#03C2#, "Σ", 16#03A3#),
            Uni_Pair ("ε", 16#03B5#, "Ε", 16#0395#),
            Uni_Pair ("ρ", 16#03C1#, "Ρ", 16#03A1#),
            Uni_Pair ("τ", 16#03C4#, "Τ", 16#03A4#),
            Uni_Pair ("υ", 16#03C5#, "Υ", 16#03A5#),
            Uni_Pair ("θ", 16#03B8#, "Θ", 16#0398#),
            Uni_Pair ("ι", 16#03B9#, "Ι", 16#0399#),
            Uni_Pair ("ο", 16#03BF#, "Ο", 16#039F#),
            Uni_Pair ("π", 16#03C0#, "Π", 16#03A0#),
            Uni_Pair ("ω", 16#03C9#, "Ω", 16#03A9#),
            Special (Key_HID, "Bksp", 16#002A#, Weight => 16)],
      2 => [Uni_Pair ("α", 16#03B1#, "Α", 16#0391#),
            Uni_Pair ("σ", 16#03C3#, "Σ", 16#03A3#),
            Uni_Pair ("δ", 16#03B4#, "Δ", 16#0394#),
            Uni_Pair ("φ", 16#03C6#, "Φ", 16#03A6#),
            Uni_Pair ("γ", 16#03B3#, "Γ", 16#0393#),
            Uni_Pair ("η", 16#03B7#, "Η", 16#0397#),
            Uni_Pair ("ξ", 16#03BE#, "Ξ", 16#039E#),
            Uni_Pair ("κ", 16#03BA#, "Κ", 16#039A#),
            Uni_Pair ("λ", 16#03BB#, "Λ", 16#039B#),
            Uni ("€", 16#20AC#),
            Ch (';', ':')],
      3 => [Special (Key_Shift, "Shift", Weight => 16),
            Uni_Pair ("ζ", 16#03B6#, "Ζ", 16#0396#),
            Uni_Pair ("χ", 16#03C7#, "Χ", 16#03A7#),
            Uni_Pair ("ψ", 16#03C8#, "Ψ", 16#03A8#),
            Uni_Pair ("β", 16#03B2#, "Β", 16#0392#),
            Uni_Pair ("ν", 16#03BD#, "Ν", 16#039D#),
            Uni_Pair ("μ", 16#03BC#, "Μ", 16#039C#),
            Uni ("ά", 16#03AC#),
            Uni ("έ", 16#03AD#),
            Uni ("ώ", 16#03CE#),
            Special (Key_HID, "Del", 16#004C#, Weight => 14)],
      4 => Bottom_Row];

   --  Cyrillic layout (Русский ЙЦУКЕН) using IBM Plex native Cyrillic glyphs
   Cyrillic_Grid : constant Key_Grid :=
     [1 => [Uni_Pair ("й", 16#0439#, "Й", 16#0419#),
            Uni_Pair ("ц", 16#0446#, "Ц", 16#0426#),
            Uni_Pair ("у", 16#0443#, "У", 16#0423#),
            Uni_Pair ("к", 16#043A#, "К", 16#041A#),
            Uni_Pair ("е", 16#0435#, "Е", 16#0415#),
            Uni_Pair ("н", 16#043D#, "Н", 16#041D#),
            Uni_Pair ("г", 16#0433#, "Г", 16#0413#),
            Uni_Pair ("ш", 16#0448#, "Ш", 16#0428#),
            Uni_Pair ("щ", 16#0449#, "Щ", 16#0429#),
            Uni_Pair ("з", 16#0437#, "З", 16#0417#),
            Special (Key_HID, "Bksp", 16#002A#, Weight => 16)],
      2 => [Uni_Pair ("ф", 16#0444#, "Ф", 16#0424#),
            Uni_Pair ("ы", 16#044B#, "Ы", 16#042B#),
            Uni_Pair ("в", 16#0432#, "В", 16#0412#),
            Uni_Pair ("а", 16#0430#, "А", 16#0410#),
            Uni_Pair ("п", 16#043F#, "П", 16#041F#),
            Uni_Pair ("р", 16#0440#, "Р", 16#0420#),
            Uni_Pair ("о", 16#043E#, "О", 16#041E#),
            Uni_Pair ("л", 16#043B#, "Л", 16#041B#),
            Uni_Pair ("д", 16#0434#, "Д", 16#0414#),
            Uni_Pair ("ж", 16#0436#, "Ж", 16#0416#),
            Uni_Pair ("э", 16#044D#, "Э", 16#042D#)],
      3 => [Special (Key_Shift, "Shift", Weight => 16),
            Uni_Pair ("я", 16#044F#, "Я", 16#042F#),
            Uni_Pair ("ч", 16#0447#, "Ч", 16#0427#),
            Uni_Pair ("с", 16#0441#, "С", 16#0421#),
            Uni_Pair ("м", 16#043C#, "М", 16#041C#),
            Uni_Pair ("и", 16#0438#, "И", 16#0418#),
            Uni_Pair ("т", 16#0442#, "Т", 16#0422#),
            Uni_Pair ("ь", 16#044C#, "Ь", 16#042C#),
            Uni_Pair ("б", 16#0431#, "Б", 16#0411#),
            Uni_Pair ("ю", 16#044E#, "Ю", 16#042E#),
            Special (Key_HID, "Del", 16#004C#, Weight => 14)],
      4 => Bottom_Row];

   --  Emoji picker using the exact same Unicode Inject_IME_Text protocol!
   Emoji_Grid : constant Key_Grid :=
     [1 => [Uni ("Grin", 16#1F600#, Weight => 13), Uni ("Joy", 16#1F602#, Weight => 13),
            Uni ("Smile", 16#1F60A#, Weight => 13), Uni ("Cool", 16#1F60E#, Weight => 13),
            Uni ("Think", 16#1F914#, Weight => 13), Uni ("Party", 16#1F389#, Weight => 13),
            Uni ("Star", 16#2B50#, Weight => 13), Uni ("Fire", 16#1F525#, Weight => 13),
            Special (Key_HID, "Bksp", 16#002A#, Weight => 16), Empty_Key, Empty_Key],
      2 => [Uni ("+1", 16#1F44D#, Weight => 13), Uni ("-1", 16#1F44E#, Weight => 13),
            Uni ("Clap", 16#1F44F#, Weight => 13), Uni ("Pray", 16#1F64F#, Weight => 13),
            Uni ("Heart", 16#2764#, Weight => 13), Uni ("Check", 16#2705#, Weight => 13),
            Uni ("Warn", 16#26A0#, Weight => 13), Uni ("Idea", 16#1F4A1#, Weight => 13),
            Empty_Key, Empty_Key, Empty_Key],
      3 => [Uni ("Rocket", 16#1F680#, Weight => 13), Uni ("Laptop", 16#1F4BB#, Weight => 13),
            Uni ("Lock", 16#1F512#, Weight => 13), Uni ("Key", 16#1F511#, Weight => 13),
            Uni ("Doc", 16#1F4C4#, Weight => 13), Uni ("Gear", 16#2699#, Weight => 13),
            Uni ("Globe", 16#1F310#, Weight => 13), Uni ("Mail", 16#2709#, Weight => 13),
            Empty_Key, Empty_Key, Empty_Key],
      4 => Bottom_Row];

   function Grid_For (Mode : Keyboard_Mode) return Key_Grid is
     (case Mode is
         when Mode_ABC      => ABC_Grid,
         when Mode_Symbols  => Symbols_Grid,
         when Mode_Intl     => Intl_Grid,
         when Mode_Greek    => Greek_Grid,
         when Mode_Cyrillic => Cyrillic_Grid,
         when Mode_Emoji    => Emoji_Grid);

   function Key_Label (K : Key_Def; Shifted : Boolean) return String is
     (if Shifted and then K.Shift_Len > 0 then K.Shift_Label (1 .. K.Shift_Len)
      elsif K.Label_Len > 0 then K.Label (1 .. K.Label_Len)
      else "");

   function Key_Codepoint (K : Key_Def; Shifted : Boolean) return Unsigned_32 is
     (if Shifted and then K.Shift_CP /= 0 then K.Shift_CP else K.Codepoint);
end OSK_Layouts;
