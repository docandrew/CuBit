------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
with CuBit.Keys.Labels;

package body CuBit.UI.Keymap_Settings with SPARK_Mode is
   package Key_Labels renames CuBit.Keys.Labels;
   use type Keys.Key;

   function Encode_Chord (Item : Keys.Chord) return String is
      Text : constant String := Key_Labels.Image (Item);
      Out_Text : String (1 .. MAXIMUM_CHORD_TEXT) := [others => ' '];
      Last : Natural := 0;
   begin
      if not Keys.Is_Chord (Item) then
         return "";
      end if;
      for I in Text'Range loop
         exit when Last >= MAXIMUM_CHORD_TEXT;
         Last := Last + 1;
         Out_Text (Last) := Text (I);
         pragma Loop_Invariant (Last <= MAXIMUM_CHORD_TEXT);
      end loop;
      return Out_Text (1 .. Last);
   end Encode_Chord;

   function Starts_At (Text : String; Pos : Positive; Prefix : String) return Boolean is
     (Prefix'Length > 0
      and then Pos <= Text'Last
      and then Text'Last - Pos + 1 >= Prefix'Length
      and then Text (Pos .. Pos + (Prefix'Length - 1)) = Prefix)
     with Pre => Text'Length > 0 and then Pos in Text'Range;

   procedure Decode_Chord
     (Text        : String;
      Item        : out Keys.Chord;
      Success     : out Boolean;
      Allow_Empty : Boolean := False)
   is
      Mods : Keys.Modifier_Set := Keys.No_Modifiers;
      Pos  : Positive;
   begin
      Item := Keys.No_Chord;
      Success := False;
      if Text'Length = 0 then
         Success := Allow_Empty;
         return;
      end if;
      if Text'Length > MAXIMUM_CHORD_TEXT then
         return;
      end if;

      Pos := Text'First;
      for Position in Keys.DISPLAY_ORDER'Range loop
         pragma Loop_Invariant (Pos in Text'Range);
         declare
            M      : constant Keys.Modifier := Keys.DISPLAY_ORDER (Position);
            Prefix : constant String := Key_Labels.Label (M) & "+";
         begin
            if Pos <= Text'Last and then Starts_At (Text, Pos, Prefix) then
               Mods (M) := True;
               if Text'Last - Pos + 1 <= Prefix'Length then
                  --  Trailing "+" with no key label after it.
                  return;
               end if;
               Pos := Pos + Prefix'Length;
            end if;
         end;
      end loop;

      declare
         Key_Text : constant String := Text (Pos .. Text'Last);
      begin
         for K in Keys.Known_Key loop
            if K not in Keys.Modifier_Key and then Key_Labels.Label (K) = Key_Text then
               Item := (Modifiers => Mods, Pressed => K);
               Success := True;
               return;
            end if;
         end loop;
      end;
   end Decode_Chord;

   function Make
     (Command_Name : String;
      From_Chord   : Keys.Chord;
      To_Chord     : Keys.Chord := Keys.No_Chord) return Value
   is
      Result : Value := EMPTY_VALUE;
   begin
      Result.Command_Len := Command_Name'Length;
      for I in 1 .. Command_Name'Length loop
         Result.Command_Name (I) := Command_Name (Command_Name'First + (I - 1));
      end loop;
      Result.From_Chord := From_Chord;
      Result.To_Chord := To_Chord;
      return Result;
   end Make;

   function Encode (Item : Value) return String is
      Out_Text : String (1 .. MAXIMUM_ENCODED) := [others => ' '];
      Last     : Natural range 0 .. MAXIMUM_ENCODED := 0;

      procedure Put (Text : String)
        with Post => Last in Last'Old .. MAXIMUM_ENCODED
                     and then (if Text'Length > 0 and then Last'Old < MAXIMUM_ENCODED
                               then Last > Last'Old)
      is
      begin
         for I in Text'Range loop
            pragma Loop_Invariant (Last in Last'Loop_Entry .. MAXIMUM_ENCODED);
            pragma Loop_Invariant
              (if I > Text'First and then Last'Loop_Entry < MAXIMUM_ENCODED then Last > Last'Loop_Entry);
            exit when Last = MAXIMUM_ENCODED;
            Last := Last + 1;
            Out_Text (Last) := Text (I);
         end loop;
      end Put;

      procedure Put_Quoted (Text : String)
        with Post => Last in Last'Old .. MAXIMUM_ENCODED
      is
      begin
         Put ("""");
         for I in Text'Range loop
            pragma Loop_Invariant (Last in Last'Loop_Entry .. MAXIMUM_ENCODED);
            if Text (I) = '"' then
               Put ("\""");
            elsif Text (I) = '\' then
               Put ("\\");
            elsif Text (I) = ASCII.LF then
               Put ("\n");
            elsif Text (I) = ASCII.CR then
               Put ("\r");
            else
               exit when Last = MAXIMUM_ENCODED;
               Last := Last + 1;
               Out_Text (Last) := Text (I);
            end if;
         end loop;
         Put ("""");
      end Put_Quoted;
   begin
      Put ("(Keymap_Override command => ");
      Put_Quoted (Command_Of (Item));
      Put (" from_chord => ");
      Put_Quoted (Encode_Chord (Item.From_Chord));
      Put (" to_chord => ");
      Put_Quoted (Encode_Chord (Item.To_Chord));
      Put (")");
      return Out_Text (1 .. Last);
   end Encode;

   procedure Expect
     (Source : String; Pos : in out Positive; OK : in out Boolean; Literal : String)
     with Always_Terminates,
          Pre  => Source'Length > 0 and then Source'Last < Positive'Last
                  and then Pos in Source'First .. Source'Last + 1,
          Post => Pos in Source'First .. Source'Last + 1 and then Pos >= Pos'Old
   is
   begin
      if not OK then
         return;
      end if;
      if Pos > Source'Last
        or else Source'Last - Pos + 1 < Literal'Length
        or else Source (Pos .. Pos + Literal'Length - 1) /= Literal
      then
         OK := False;
         return;
      end if;
      Pos := Pos + Literal'Length;
   end Expect;

   procedure Read_Quoted
     (Source   : String;
      Pos      : in out Positive;
      OK       : in out Boolean;
      Max_Len  : Positive;
      Buffer   : out String;
      Out_Len  : out Natural)
     with Always_Terminates,
          Pre  => Source'Length > 0 and then Source'Last < Positive'Last
                  and then Pos in Source'First .. Source'Last + 1
                  and then Buffer'First = 1 and then Buffer'Length = Max_Len,
          Post => Pos in Source'First .. Source'Last + 1 and then Pos >= Pos'Old
                  and then Out_Len <= Max_Len
   is
      Cursor : Positive;
   begin
      Buffer := [others => ' '];
      Out_Len := 0;
      if not OK then
         return;
      end if;
      if Pos > Source'Last or else Source (Pos) /= '"' then
         OK := False;
         return;
      end if;
      Cursor := Pos + 1;
      loop
         pragma Loop_Invariant (Cursor in Pos + 1 .. Source'Last + 1);
         pragma Loop_Invariant (Out_Len <= Max_Len);
         pragma Loop_Variant (Increases => Cursor);
         if Cursor > Source'Last then
            OK := False;
            return;
         end if;
         exit when Source (Cursor) = '"';
         if Source (Cursor) in ASCII.LF | ASCII.CR or else Out_Len = Max_Len then
            OK := False;
            return;
         end if;
         Out_Len := Out_Len + 1;
         if Source (Cursor) /= '\' then
            Buffer (Out_Len) := Source (Cursor);
         elsif Cursor < Source'Last and then Source (Cursor + 1) in '"' | '\' then
            Cursor := Cursor + 1;
            Buffer (Out_Len) := Source (Cursor);
         elsif Cursor < Source'Last and then Source (Cursor + 1) = 'n' then
            Cursor := Cursor + 1;
            Buffer (Out_Len) := ASCII.LF;
         elsif Cursor < Source'Last and then Source (Cursor + 1) = 'r' then
            Cursor := Cursor + 1;
            Buffer (Out_Len) := ASCII.CR;
         else
            OK := False;
            return;
         end if;
         Cursor := Cursor + 1;
      end loop;
      Pos := Cursor + 1;
   end Read_Quoted;

   procedure Decode (Source : String; Item : out Value; Success : out Boolean) is
      Pos        : Positive;
      OK         : Boolean;
      Cmd_Buf    : Command_Buffer;
      Cmd_Len    : Natural;
      From_Buf   : String (1 .. MAXIMUM_CHORD_TEXT);
      From_Len   : Natural;
      To_Buf     : String (1 .. MAXIMUM_CHORD_TEXT);
      To_Len     : Natural;
      From_Chord : Keys.Chord;
      To_Chord   : Keys.Chord;
      Chord_OK   : Boolean;
   begin
      Item := EMPTY_VALUE;
      Success := False;
      if Source'Length = 0 or else Source'Length > MAXIMUM_ENCODED or else Source'Last = Positive'Last then
         return;
      end if;

      Pos := Source'First;
      OK := True;
      Expect (Source, Pos, OK, "(Keymap_Override command => ");
      Read_Quoted (Source, Pos, OK, MAXIMUM_COMMAND_NAME, Cmd_Buf, Cmd_Len);
      Expect (Source, Pos, OK, " from_chord => ");
      Read_Quoted (Source, Pos, OK, MAXIMUM_CHORD_TEXT, From_Buf, From_Len);
      Expect (Source, Pos, OK, " to_chord => ");
      Read_Quoted (Source, Pos, OK, MAXIMUM_CHORD_TEXT, To_Buf, To_Len);
      Expect (Source, Pos, OK, ")");
      if not OK or else Pos /= Source'Last + 1 or else Cmd_Len = 0 then
         return;
      end if;

      Decode_Chord (From_Buf (1 .. From_Len), From_Chord, Chord_OK, Allow_Empty => False);
      if not Chord_OK then
         return;
      end if;
      Decode_Chord (To_Buf (1 .. To_Len), To_Chord, Chord_OK, Allow_Empty => True);
      if not Chord_OK then
         return;
      end if;

      Item := (Command_Name => Cmd_Buf,
               Command_Len  => Cmd_Len,
               From_Chord   => From_Chord,
               To_Chord     => To_Chord);
      Success := True;
   end Decode;

end CuBit.UI.Keymap_Settings;
