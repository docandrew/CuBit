------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  Structural, zero-heap, non-recursive RFC 8259 JSON object decoder and
--  reply formatter for the strictly-allowlisted QEMU Guest Agent protocol.
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.QGA_Protocol with SPARK_Mode is

   Max_Nesting : constant := 16;

   function Is_WS (C : Character) return Boolean is
     (C = ' ' or else C = ASCII.HT or else C = ASCII.LF or else C = ASCII.CR);

   function Is_Hex (C : Character) return Boolean is
     (C in '0' .. '9' or else C in 'a' .. 'f' or else C in 'A' .. 'F');

   procedure Skip_WS
     (Line : String;
      Pos  : in out Positive)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1,
          Post => Pos <= Line'Last + 1 and then Pos >= Pos'Old
   is
   begin
      while Pos <= Line'Last and then Is_WS (Line (Pos)) loop
         pragma Loop_Invariant (Pos in Pos'Loop_Entry .. Line'Last);
         Pos := Pos + 1;
      end loop;
   end Skip_WS;

   --  Parse an RFC 8259 JSON string starting at Line (Pos) = '"'.
   --  Unescaped plain ASCII characters are copied into Out_Buf (setting
   --  Plain := False if any backslash escape occurred or if the string
   --  exceeded Out_Buf'Length). Valid escapes are still validated lexically.
   procedure Read_JSON_String
     (Line    : String;
      Pos     : in out Positive;
      Out_Buf : out String;
      Out_Len : out Natural;
      Plain   : out Boolean;
      OK      : out Boolean)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1
                  and then Out_Buf'First = 1 and then Out_Buf'Length <= 64,
          Post => Pos <= Line'Last + 1
                  and then Pos >= Pos'Old
                  and then Out_Len <= Out_Buf'Length
                  and then (if OK then Pos > Pos'Old)
   is
      C : Character;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      Plain := True;
      OK := False;

      if Pos > Line'Last or else Line (Pos) /= '"' then
         return;
      end if;
      Pos := Pos + 1;

      while Pos <= Line'Last loop
         pragma Loop_Invariant
           (Pos in Pos'Loop_Entry .. Line'Last
            and then Out_Len <= Out_Buf'Length);
         C := Line (Pos);
         if C = '"' then
            Pos := Pos + 1;
            OK := True;
            return;
         elsif Character'Pos (C) < 16#20# then
            --  RFC 8259 forbids unescaped control characters (U+0000..U+001F).
            return;
         elsif C = '\' then
            Plain := False;
            Pos := Pos + 1;
            if Pos > Line'Last then
               return;
            end if;
            case Line (Pos) is
               when '"' | '\' | '/' | 'b' | 'f' | 'n' | 'r' | 't' =>
                  Pos := Pos + 1;
               when 'u' =>
                  if Line'Last - Pos < 4 then
                     return;
                  end if;
                  if not (Is_Hex (Line (Pos + 1))
                          and then Is_Hex (Line (Pos + 2))
                          and then Is_Hex (Line (Pos + 3))
                          and then Is_Hex (Line (Pos + 4)))
                  then
                     return;
                  end if;
                  Pos := Pos + 5;
               when others =>
                  return;
            end case;
         else
            if Out_Len < Out_Buf'Length then
               Out_Len := Out_Len + 1;
               Out_Buf (Out_Len) := C;
            else
               Plain := False;
            end if;
            Pos := Pos + 1;
         end if;
      end loop;
   end Read_JSON_String;

   --  Parse a non-negative JSON integer into Unsigned_64 (RFC 8259 integer
   --  subset: "0" or [1-9][0-9]*, with no sign, fraction, or exponent).
   procedure Read_JSON_U64
     (Line  : String;
      Pos   : in out Positive;
      Value : out Unsigned_64;
      OK    : out Boolean)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1,
          Post => Pos <= Line'Last + 1
                  and then Pos >= Pos'Old
                  and then (if OK then Pos > Pos'Old)
   is
      Acc   : Unsigned_64 := 0;
      Digit : Unsigned_64;
   begin
      Value := 0;
      OK := False;

      if Pos > Line'Last or else Line (Pos) not in '0' .. '9' then
         return;
      end if;

      if Line (Pos) = '0' then
         Pos := Pos + 1;
         --  RFC 8259 forbids leading zeros like 01; also reject floats/exponents.
         if Pos <= Line'Last
           and then (Line (Pos) in '0' .. '9'
                     or else Line (Pos) = '.'
                     or else Line (Pos) = 'e'
                     or else Line (Pos) = 'E')
         then
            return;
         end if;
         Value := 0;
         OK := True;
         return;
      end if;

      while Pos <= Line'Last and then Line (Pos) in '0' .. '9' loop
         pragma Loop_Invariant (Pos in Pos'Loop_Entry .. Line'Last);
         Digit := Unsigned_64 (Character'Pos (Line (Pos)) - Character'Pos ('0'));
         if Acc > (Unsigned_64'Last - Digit) / 10 then
            return;
         end if;
         Acc := Acc * 10 + Digit;
         Pos := Pos + 1;
      end loop;

      --  Reject floating-point / scientific notation where an integer is required.
      if Pos <= Line'Last
        and then (Line (Pos) = '.' or else Line (Pos) = 'e' or else Line (Pos) = 'E')
      then
         return;
      end if;

      Value := Acc;
      OK := True;
   end Read_JSON_U64;

   --  Skip any syntactically valid RFC 8259 JSON number.
   procedure Skip_JSON_Number
     (Line : String;
      Pos  : in out Positive;
      OK   : out Boolean)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1,
          Post => Pos <= Line'Last + 1
                  and then Pos >= Pos'Old
                  and then (if OK then Pos > Pos'Old)
   is
   begin
      OK := False;
      if Pos > Line'Last then
         return;
      end if;
      if Line (Pos) = '-' then
         Pos := Pos + 1;
         if Pos > Line'Last then
            return;
         end if;
      end if;

      if Line (Pos) = '0' then
         Pos := Pos + 1;
      elsif Line (Pos) in '1' .. '9' then
         Pos := Pos + 1;
         while Pos <= Line'Last and then Line (Pos) in '0' .. '9' loop
            pragma Loop_Invariant (Pos in Pos'Loop_Entry .. Line'Last);
            Pos := Pos + 1;
         end loop;
      else
         return;
      end if;

      if Pos <= Line'Last and then Line (Pos) = '.' then
         Pos := Pos + 1;
         if Pos > Line'Last or else Line (Pos) not in '0' .. '9' then
            return;
         end if;
         while Pos <= Line'Last and then Line (Pos) in '0' .. '9' loop
            pragma Loop_Invariant (Pos in Pos'Loop_Entry .. Line'Last);
            Pos := Pos + 1;
         end loop;
      end if;

      if Pos <= Line'Last and then (Line (Pos) = 'e' or else Line (Pos) = 'E') then
         Pos := Pos + 1;
         if Pos <= Line'Last and then (Line (Pos) = '+' or else Line (Pos) = '-') then
            Pos := Pos + 1;
         end if;
         if Pos > Line'Last or else Line (Pos) not in '0' .. '9' then
            return;
         end if;
         while Pos <= Line'Last and then Line (Pos) in '0' .. '9' loop
            pragma Loop_Invariant (Pos in Pos'Loop_Entry .. Line'Last);
            Pos := Pos + 1;
         end loop;
      end if;

      OK := True;
   end Skip_JSON_Number;

   procedure Match_Literal
     (Line : String;
      Pos  : in out Positive;
      Lit  : String;
      OK   : out Boolean)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1
                  and then Lit'First = 1 and then Lit'Length in 1 .. 8,
          Post => Pos <= Line'Last + 1
                  and then Pos >= Pos'Old
                  and then (if OK then Pos > Pos'Old)
   is
   begin
      OK := False;
      if Pos > Line'Last or else Line'Last - Pos + 1 < Lit'Length then
         return;
      end if;
      for I in 0 .. Lit'Length - 1 loop
         if Line (Pos + I) /= Lit (1 + I) then
            return;
         end if;
      end loop;
      Pos := Pos + Lit'Length;
      OK := True;
   end Match_Literal;

   procedure Skip_JSON_String
     (Line : String;
      Pos  : in out Positive;
      OK   : out Boolean)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1,
          Post => Pos <= Line'Last + 1
                  and then Pos >= Pos'Old
                  and then (if OK then Pos > Pos'Old)
   is
      C : Character;
   begin
      OK := False;
      if Pos > Line'Last or else Line (Pos) /= '"' then
         return;
      end if;
      Pos := Pos + 1;

      while Pos <= Line'Last loop
         pragma Loop_Invariant (Pos in Pos'Loop_Entry .. Line'Last);
         C := Line (Pos);
         if C = '"' then
            Pos := Pos + 1;
            OK := True;
            return;
         elsif Character'Pos (C) < 16#20# then
            return;
         elsif C = '\' then
            Pos := Pos + 1;
            if Pos > Line'Last then
               return;
            end if;
            case Line (Pos) is
               when '"' | '\' | '/' | 'b' | 'f' | 'n' | 'r' | 't' =>
                  Pos := Pos + 1;
               when 'u' =>
                  if Line'Last - Pos < 4 then
                     return;
                  end if;
                  if not (Is_Hex (Line (Pos + 1))
                          and then Is_Hex (Line (Pos + 2))
                          and then Is_Hex (Line (Pos + 3))
                          and then Is_Hex (Line (Pos + 4)))
                  then
                     return;
                  end if;
                  Pos := Pos + 5;
               when others =>
                  return;
            end case;
         else
            Pos := Pos + 1;
         end if;
      end loop;
   end Skip_JSON_String;

   --  Non-recursive, bounded-depth RFC 8259 JSON value skipper.
   --  Validates full JSON grammar up to Max_Nesting levels without recursion.
   procedure Skip_JSON_Value
     (Line : String;
      Pos  : in out Positive;
      OK   : out Boolean)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1,
          Post => Pos <= Line'Last + 1 and then Pos >= Pos'Old
   is
      type Container_Kind is (In_Object, In_Array);
      type Parse_Mode is (Need_Value, Need_Key_Or_End, Need_Val_Or_End, After_Item);

      Stack   : array (1 .. Max_Nesting) of Container_Kind := [others => In_Array];
      Depth   : Natural range 0 .. Max_Nesting := 0;
      Mode    : Parse_Mode := Need_Value;
      Step_OK : Boolean;
      --  Upper bound on state transitions: at most 2 * Line'Length + 2 steps.
      Steps   : Natural := 0;
      Max_Stp : constant Natural := 2 * Max_Line_Bytes + 4;
   begin
      OK := False;
      while Steps < Max_Stp loop
         pragma Loop_Invariant
           (Pos <= Line'Last + 1
            and then Pos >= Pos'Loop_Entry
            and then Depth <= Max_Nesting
            and then Steps <= Max_Stp);
         Steps := Steps + 1;
         Skip_WS (Line, Pos);

         case Mode is
            when Need_Key_Or_End =>
               if Pos > Line'Last then
                  return;
               elsif Line (Pos) = '}' then
                  Pos := Pos + 1;
                  if Depth = 0 then
                     return;
                  end if;
                  Depth := Depth - 1;
                  if Depth = 0 then
                     OK := True;
                     return;
                  end if;
                  Mode := After_Item;
               elsif Line (Pos) = '"' then
                  Skip_JSON_String (Line, Pos, Step_OK);
                  if not Step_OK then
                     return;
                  end if;
                  Skip_WS (Line, Pos);
                  if Pos > Line'Last or else Line (Pos) /= ':' then
                     return;
                  end if;
                  Pos := Pos + 1;
                  Mode := Need_Value;
               else
                  return;
               end if;

            when Need_Val_Or_End =>
               if Pos > Line'Last then
                  return;
               elsif Line (Pos) = ']' then
                  Pos := Pos + 1;
                  if Depth = 0 then
                     return;
                  end if;
                  Depth := Depth - 1;
                  if Depth = 0 then
                     OK := True;
                     return;
                  end if;
                  Mode := After_Item;
               else
                  Mode := Need_Value;
               end if;

            when Need_Value =>
               if Pos > Line'Last then
                  return;
               end if;
               case Line (Pos) is
                  when '{' =>
                     if Depth = Max_Nesting then
                        return;
                     end if;
                     Depth := Depth + 1;
                     Stack (Depth) := In_Object;
                     Pos := Pos + 1;
                     Mode := Need_Key_Or_End;
                  when '[' =>
                     if Depth = Max_Nesting then
                        return;
                     end if;
                     Depth := Depth + 1;
                     Stack (Depth) := In_Array;
                     Pos := Pos + 1;
                     Mode := Need_Val_Or_End;
                  when '"' =>
                     Skip_JSON_String (Line, Pos, Step_OK);
                     if not Step_OK then
                        return;
                     end if;
                     if Depth = 0 then
                        OK := True;
                        return;
                     end if;
                     Mode := After_Item;
                  when 't' =>
                     Match_Literal (Line, Pos, "true", Step_OK);
                     if not Step_OK then
                        return;
                     end if;
                     if Depth = 0 then
                        OK := True;
                        return;
                     end if;
                     Mode := After_Item;
                  when 'f' =>
                     Match_Literal (Line, Pos, "false", Step_OK);
                     if not Step_OK then
                        return;
                     end if;
                     if Depth = 0 then
                        OK := True;
                        return;
                     end if;
                     Mode := After_Item;
                  when 'n' =>
                     Match_Literal (Line, Pos, "null", Step_OK);
                     if not Step_OK then
                        return;
                     end if;
                     if Depth = 0 then
                        OK := True;
                        return;
                     end if;
                     Mode := After_Item;
                  when '-' | '0' .. '9' =>
                     Skip_JSON_Number (Line, Pos, Step_OK);
                     if not Step_OK then
                        return;
                     end if;
                     if Depth = 0 then
                        OK := True;
                        return;
                     end if;
                     Mode := After_Item;
                  when others =>
                     return;
               end case;

            when After_Item =>
               if Depth = 0 or else Pos > Line'Last then
                  return;
               end if;
               if Stack (Depth) = In_Object then
                  if Line (Pos) = ',' then
                     Pos := Pos + 1;
                     Skip_WS (Line, Pos);
                     --  After ',', a key string is mandatory (no trailing comma).
                     if Pos > Line'Last or else Line (Pos) /= '"' then
                        return;
                     end if;
                     Skip_JSON_String (Line, Pos, Step_OK);
                     if not Step_OK then
                        return;
                     end if;
                     Skip_WS (Line, Pos);
                     if Pos > Line'Last or else Line (Pos) /= ':' then
                        return;
                     end if;
                     Pos := Pos + 1;
                     Mode := Need_Value;
                  elsif Line (Pos) = '}' then
                     Pos := Pos + 1;
                     Depth := Depth - 1;
                     if Depth = 0 then
                        OK := True;
                        return;
                     end if;
                  else
                     return;
                  end if;
               else
                  if Line (Pos) = ',' then
                     Pos := Pos + 1;
                     Mode := Need_Value;
                  elsif Line (Pos) = ']' then
                     Pos := Pos + 1;
                     Depth := Depth - 1;
                     if Depth = 0 then
                        OK := True;
                        return;
                     end if;
                  else
                     return;
                  end if;
               end if;
         end case;
      end loop;
   end Skip_JSON_Value;

   --  Parse the depth-2 "arguments": { ... } object.
   procedure Parse_Arguments_Object
     (Line      : String;
      Pos       : in out Positive;
      ID_Val    : out Unsigned_64;
      Got_ID    : out Boolean;
      Time_Val  : out Unsigned_64;
      Got_Time  : out Boolean;
      Mode_Buf  : out String;
      Mode_Len  : out Natural;
      Got_Mode  : out Boolean;
      OK        : out Boolean)
     with Pre  => Line'First = 1 and then Line'Length <= Max_Line_Bytes
                  and then Pos <= Line'Last + 1
                  and then Mode_Buf'First = 1 and then Mode_Buf'Length = 32,
          Post => Pos <= Line'Last + 1
                  and then Pos >= Pos'Old
                  and then Mode_Len <= Mode_Buf'Length
   is
      Key_Buf   : String (1 .. 32);
      Key_Len   : Natural;
      Key_Plain : Boolean;
      Val_Plain : Boolean;
      Step_OK   : Boolean;
      First_Key : Boolean := True;
   begin
      ID_Val := 0;
      Got_ID := False;
      Time_Val := 0;
      Got_Time := False;
      Mode_Buf := [others => ' '];
      Mode_Len := 0;
      Got_Mode := False;
      OK := False;

      Skip_WS (Line, Pos);
      if Pos > Line'Last or else Line (Pos) /= '{' then
         return;
      end if;
      Pos := Pos + 1;
      Skip_WS (Line, Pos);

      if Pos <= Line'Last and then Line (Pos) = '}' then
         Pos := Pos + 1;
         OK := True;
         return;
      end if;

      while Pos <= Line'Last loop
         pragma Loop_Invariant
           (Pos in Pos'Loop_Entry .. Line'Last
            and then Mode_Len <= Mode_Buf'Length);
         if not First_Key then
            if Line (Pos) /= ',' then
               return;
            end if;
            Pos := Pos + 1;
            Skip_WS (Line, Pos);
            if Pos > Line'Last then
               return;
            end if;
         end if;
         First_Key := False;

         Read_JSON_String (Line, Pos, Key_Buf, Key_Len, Key_Plain, Step_OK);
         if not Step_OK then
            return;
         end if;
         Skip_WS (Line, Pos);
         if Pos > Line'Last or else Line (Pos) /= ':' then
            return;
         end if;
         Pos := Pos + 1;
         Skip_WS (Line, Pos);

         if Key_Plain and then Key_Len = 2 and then Key_Buf (1 .. 2) = "id" then
            if Got_ID then
               return;
            end if;
            Read_JSON_U64 (Line, Pos, ID_Val, Step_OK);
            if not Step_OK then
               return;
            end if;
            Got_ID := True;
         elsif Key_Plain and then Key_Len = 4 and then Key_Buf (1 .. 4) = "time" then
            if Got_Time then
               return;
            end if;
            Read_JSON_U64 (Line, Pos, Time_Val, Step_OK);
            if not Step_OK then
               return;
            end if;
            Got_Time := True;
         elsif Key_Plain and then Key_Len = 4 and then Key_Buf (1 .. 4) = "mode" then
            if Got_Mode then
               return;
            end if;
            Read_JSON_String (Line, Pos, Mode_Buf, Mode_Len, Val_Plain, Step_OK);
            if not Step_OK or else not Val_Plain then
               return;
            end if;
            Got_Mode := True;
         else
            Skip_JSON_Value (Line, Pos, Step_OK);
            if not Step_OK then
               return;
            end if;
         end if;

         Skip_WS (Line, Pos);
         if Pos > Line'Last then
            return;
         elsif Line (Pos) = '}' then
            Pos := Pos + 1;
            OK := True;
            return;
         end if;
      end loop;
   end Parse_Arguments_Object;

   procedure Parse_Line
     (Line : String;
      Req  : out Parsed_Request)
   is
      Pos       : Positive := 1;
      Key_Buf   : String (1 .. 32);
      Key_Len   : Natural;
      Key_Plain : Boolean;
      Cmd_Buf   : String (1 .. 64) := [others => ' '];
      Cmd_Len   : Natural := 0;
      Cmd_Plain : Boolean;
      Got_Cmd   : Boolean := False;
      Got_Args  : Boolean := False;
      Mode_Buf  : String (1 .. 32) := [others => ' '];
      Mode_Len  : Natural := 0;
      Got_Mode  : Boolean := False;
      ID_Val    : Unsigned_64 := 0;
      Got_ID    : Boolean := False;
      Time_Val  : Unsigned_64 := 0;
      Got_Time  : Boolean := False;
      Step_OK   : Boolean;
      First_Key : Boolean := True;
      Closed    : Boolean := False;
   begin
      Req := (others => <>);
      if Line'Length = 0 then
         return;
      end if;

      --  Strip leading 0xFF sync sentinel bytes (used before guest-sync-delimited).
      while Pos <= Line'Last and then Line (Pos) = Sync_Sentinel loop
         pragma Loop_Invariant (Pos in 1 .. Line'Last);
         Pos := Pos + 1;
      end loop;
      Skip_WS (Line, Pos);

      --  Top-level value must be a JSON object '{ ... }'.
      if Pos > Line'Last or else Line (Pos) /= '{' then
         return;
      end if;
      Pos := Pos + 1;
      Skip_WS (Line, Pos);

      if Pos <= Line'Last and then Line (Pos) = '}' then
         return;  --  Empty object has no "execute" member.
      end if;

      while Pos <= Line'Last loop
         pragma Loop_Invariant
           (Pos in 1 .. Line'Last
            and then Cmd_Len <= Cmd_Buf'Length
            and then Mode_Len <= Mode_Buf'Length);
         if not First_Key then
            if Line (Pos) /= ',' then
               return;
            end if;
            Pos := Pos + 1;
            Skip_WS (Line, Pos);
            if Pos > Line'Last then
               return;
            end if;
         end if;
         First_Key := False;

         Read_JSON_String (Line, Pos, Key_Buf, Key_Len, Key_Plain, Step_OK);
         if not Step_OK then
            return;
         end if;
         Skip_WS (Line, Pos);
         if Pos > Line'Last or else Line (Pos) /= ':' then
            return;
         end if;
         Pos := Pos + 1;
         Skip_WS (Line, Pos);

         if Key_Plain and then Key_Len = 7 and then Key_Buf (1 .. 7) = "execute" then
            if Got_Cmd then
               return;
            end if;
            Read_JSON_String (Line, Pos, Cmd_Buf, Cmd_Len, Cmd_Plain, Step_OK);
            if not Step_OK or else not Cmd_Plain or else Cmd_Len = 0 then
               return;
            end if;
            Got_Cmd := True;
         elsif Key_Plain and then Key_Len = 9 and then Key_Buf (1 .. 9) = "arguments" then
            if Got_Args then
               return;
            end if;
            Parse_Arguments_Object
              (Line, Pos, ID_Val, Got_ID, Time_Val, Got_Time,
               Mode_Buf, Mode_Len, Got_Mode, Step_OK);
            if not Step_OK then
               return;
            end if;
            Got_Args := True;
         else
            Skip_JSON_Value (Line, Pos, Step_OK);
            if not Step_OK then
               return;
            end if;
         end if;

         Skip_WS (Line, Pos);
         if Pos > Line'Last then
            return;
         elsif Line (Pos) = '}' then
            Pos := Pos + 1;
            Closed := True;
            exit;
         end if;
      end loop;

      if not Closed or else not Got_Cmd then
         return;
      end if;

      --  Reject any trailing non-whitespace characters after the closing '}'.
      Skip_WS (Line, Pos);
      if Pos <= Line'Last then
         return;
      end if;

      declare
         Name : constant String := Cmd_Buf (1 .. Cmd_Len);
      begin
         if Name = "guest-sync-delimited" then
            if Got_ID then
               Req.Command := Cmd_Sync_Delimited;
               Req.Sync_ID := ID_Val;
            else
               Req.Command := Cmd_Invalid;
            end if;
         elsif Name = "guest-sync" then
            if Got_ID then
               Req.Command := Cmd_Sync;
               Req.Sync_ID := ID_Val;
            else
               Req.Command := Cmd_Invalid;
            end if;
         elsif Name = "guest-ping" then
            Req.Command := Cmd_Ping;
         elsif Name = "guest-info" then
            Req.Command := Cmd_Info;
         elsif Name = "guest-get-osinfo" then
            Req.Command := Cmd_Get_OS_Info;
         elsif Name = "guest-set-time" then
            Req.Command := Cmd_Set_Time;
            Req.Time_Ns := Time_Val;
            Req.Has_Time := Got_Time;
         elsif Name = "guest-shutdown" then
            if not Got_Mode then
               Req.Command := Cmd_Shutdown;
               Req.Shut_Mode := Mode_Powerdown;
            else
               declare
                  M : constant String := Mode_Buf (1 .. Mode_Len);
               begin
                  if M = "powerdown" or else M = "halt" then
                     Req.Command := Cmd_Shutdown;
                     Req.Shut_Mode := Mode_Powerdown;
                  elsif M = "reboot" then
                     Req.Command := Cmd_Shutdown;
                     Req.Shut_Mode := Mode_Reboot;
                  else
                     Req.Command := Cmd_Invalid;
                  end if;
               end;
            end if;
         else
            --  Explicitly refuse guest-exec, guest-file-*, and all unknown cmds.
            Req.Command := Cmd_Unknown;
         end if;
      end;
   end Parse_Line;

   procedure Append
     (Dst : in out String;
      Len : in out Natural;
      Src : String)
     with Pre  => Dst'First = 1 and then Len <= Dst'Length,
          Post => Len <= Dst'Length
   is
   begin
      if Src'Length <= Dst'Length - Len then
         for I in 0 .. Src'Length - 1 loop
            Dst (Len + 1 + I) := Src (Src'First + I);
         end loop;
         Len := Len + Src'Length;
      end if;
   end Append;

   procedure Append_U64
     (Dst : in out String;
      Len : in out Natural;
      Val : Unsigned_64)
     with Pre  => Dst'First = 1 and then Len <= Dst'Length,
          Post => Len <= Dst'Length
   is
      Digits_Buf : String (1 .. 20) := [others => '0'];
      Count      : Natural := 0;
      Rem_Val    : Unsigned_64 := Val;
      D          : Unsigned_64;
   begin
      if Rem_Val = 0 then
         Append (Dst, Len, "0");
         return;
      end if;
      while Rem_Val > 0 and then Count < 20 loop
         D := Rem_Val mod 10;
         Count := Count + 1;
         Digits_Buf (Count) := Character'Val (Character'Pos ('0') + Natural (D));
         Rem_Val := Rem_Val / 10;
      end loop;
      for I in reverse 1 .. Count loop
         pragma Loop_Invariant (Len <= Dst'Length);
         if Len < Dst'Length then
            Len := Len + 1;
            Dst (Len) := Digits_Buf (I);
         end if;
      end loop;
   end Append_U64;

   procedure Format_Reply
     (Req     : Parsed_Request;
      Reply   : out String;
      Length  : out Natural)
   is
      LF : constant String (1 .. 1) := [1 => ASCII.LF];
   begin
      Reply := [others => ' '];
      Length := 0;

      case Req.Command is
         when Cmd_Sync_Delimited =>
            Append (Reply, Length, [1 => Sync_Sentinel]);
            Append (Reply, Length, "{""return"": ");
            Append_U64 (Reply, Length, Req.Sync_ID);
            Append (Reply, Length, "}" & LF);
         when Cmd_Sync =>
            Append (Reply, Length, "{""return"": ");
            Append_U64 (Reply, Length, Req.Sync_ID);
            Append (Reply, Length, "}" & LF);
         when Cmd_Ping | Cmd_Set_Time | Cmd_Shutdown =>
            Append (Reply, Length, "{""return"": {}}" & LF);
         when Cmd_Info =>
            Append (Reply, Length,
              "{""return"": {""version"": ""0.1.0-cubit"", ""supported_commands"": [" &
              "{""name"": ""guest-sync-delimited"", ""enabled"": true, ""success-response"": true}," &
              "{""name"": ""guest-sync"", ""enabled"": true, ""success-response"": true}," &
              "{""name"": ""guest-ping"", ""enabled"": true, ""success-response"": true}," &
              "{""name"": ""guest-info"", ""enabled"": true, ""success-response"": true}," &
              "{""name"": ""guest-get-osinfo"", ""enabled"": true, ""success-response"": true}," &
              "{""name"": ""guest-set-time"", ""enabled"": true, ""success-response"": true}," &
              "{""name"": ""guest-shutdown"", ""enabled"": true, ""success-response"": false}" &
              "]}}" & LF);
         when Cmd_Get_OS_Info =>
            Append (Reply, Length,
              "{""return"": {""name"": ""CuBit OS"", ""pretty-name"": ""CuBit OS"", " &
              """id"": ""cubit"", ""version"": ""0.1.0"", ""version-id"": ""0.1.0"", " &
              """kernel-release"": ""0.1.0"", ""machine"": ""x86_64""}}" & LF);
         when Cmd_Unknown =>
            Append (Reply, Length,
              "{""error"": {""class"": ""CommandNotFound"", " &
              """desc"": ""Command is not permitted by CuBit guest-tools""}}" & LF);
         when Cmd_Invalid =>
            Append (Reply, Length,
              "{""error"": {""class"": ""GenericError"", " &
              """desc"": ""Invalid QGA request""}}" & LF);
      end case;
   end Format_Reply;

end CuBit.QGA_Protocol;
