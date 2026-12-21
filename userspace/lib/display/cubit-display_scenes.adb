------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package body CuBit.Display_Scenes with SPARK_Mode is
   use type Interfaces.Unsigned_32;

   Hex_Digits : constant String := "0123456789ABCDEF";

   subtype Hex4_Str is String (1 .. 4);
   subtype Hex8_Str is String (1 .. 8);

   function Hex_4 (Value : Interfaces.Unsigned_16) return Hex4_Str is
      Result : Hex4_Str;
      Rest   : Interfaces.Unsigned_32 := Interfaces.Unsigned_32 (Value);
   begin
      for I in reverse 1 .. 4 loop
         Result (I) := Hex_Digits (Natural (Rest mod 16) + 1);
         Rest := Rest / 16;
      end loop;
      return Result;
   end Hex_4;

   function Hex_8 (Value : Interfaces.Unsigned_32) return Hex8_Str is
      Result : Hex8_Str;
      Rest   : Interfaces.Unsigned_32 := Value;
   begin
      for I in reverse 1 .. 8 loop
         Result (I) := Hex_Digits (Natural (Rest mod 16) + 1);
         Rest := Rest / 16;
      end loop;
      return Result;
   end Hex_8;

   function Make_Monitor_Key (Monitor : OM.Monitor_Identity) return Monitor_Key is
      P : constant Hex4_Str := Hex_4 (Monitor.Product);
      S : constant Hex8_Str := Hex_8 (Monitor.Serial);
   begin
      return
        [1 => Monitor.Vendor (1), 2 => Monitor.Vendor (2), 3 => Monitor.Vendor (3),
         4 => '-',
         5 => P (1), 6 => P (2), 7 => P (3), 8 => P (4),
         9 => '-',
         10 => S (1), 11 => S (2), 12 => S (3), 13 => S (4),
         14 => S (5), 15 => S (6), 16 => S (7), 17 => S (8)];
   end Make_Monitor_Key;

   function Slot_Monitor_Key (Slot : Natural) return Monitor_Key is
      D : constant Character := Character'Val (Character'Pos ('0') + Slot);
   begin
      return
        [1 => 'S', 2 => 'L', 3 => 'T', 4 => '-',
         5 => '0', 6 => '0', 7 => '0', 8 => D,
         9 => '-',
         10 => '0', 11 => '0', 12 => '0', 13 => '0',
         14 => '0', 15 => '0', 16 => '0', 17 => '0'];
   end Slot_Monitor_Key;

   function Key_Less (Left, Right : Monitor_Key) return Boolean is
   begin
      for I in Monitor_Key_Index loop
         if Left (I) < Right (I) then
            return True;
         elsif Left (I) > Right (I) then
            return False;
         end if;
      end loop;
      return False;
   end Key_Less;

   function Make_Scene_Key
     (Keys  : Monitor_Key_Array;
      Count : Scene_Output_Count) return Scene_Key
   is
      Sorted : Monitor_Key_Array := Keys;
      Result : Scene_Key := Empty_Scene_Key;
      Pos    : Natural := 0;
   begin
      if Count = 0 then
         return Result;
      end if;

      --  Insertion sort on 1 .. Count (at most 4 elements).
      for I in 2 .. Count loop
         declare
            Cur : constant Monitor_Key := Sorted (I);
            J   : Natural := I - 1;
         begin
            while J >= 1 and then Key_Less (Cur, Sorted (J)) loop
               pragma Loop_Invariant (J in 1 .. I - 1);
               pragma Loop_Variant (Decreases => J);
               Sorted (J + 1) := Sorted (J);
               J := J - 1;
            end loop;
            Sorted (J + 1) := Cur;
         end;
      end loop;

      for I in 1 .. Count loop
         pragma Loop_Invariant
           (Pos = (if I = 1 then 0 else (I - 1) * Monitor_Key_Length + (I - 2)));
         if I > 1 then
            Pos := Pos + 1;
            Result.Data (Pos) := '+';
         end if;
         for C in Monitor_Key_Index loop
            pragma Loop_Invariant
              (Pos = (I - 1) * Monitor_Key_Length + (I - 1) + (C - 1));
            Pos := Pos + 1;
            Result.Data (Pos) := Sorted (I) (C);
         end loop;
      end loop;
      Result.Len := Pos;
      return Result;
   end Make_Scene_Key;

   function Find_Output
     (Item : Scene;
      Key  : Monitor_Key) return Scene_Output_Count
   is
   begin
      for I in 1 .. Item.Count loop
         if Item.Outputs (I).Key = Key then
            return I;
         end if;
      end loop;
      return 0;
   end Find_Output;

   procedure Append_Char
     (Buf  : in out Encoded_Buffer;
      Last : in out Natural;
      Ch   : Character)
     with Pre => Last <= Max_Encoded_Length,
          Post => Last <= Max_Encoded_Length
   is
   begin
      if Last < Max_Encoded_Length then
         Last := Last + 1;
         Buf (Last) := Ch;
      end if;
   end Append_Char;

   procedure Append_Str
     (Buf  : in out Encoded_Buffer;
      Last : in out Natural;
      Text : String)
     with Pre => Last <= Max_Encoded_Length,
          Post => Last <= Max_Encoded_Length
   is
   begin
      for I in Text'Range loop
         pragma Loop_Invariant (Last <= Max_Encoded_Length);
         Append_Char (Buf, Last, Text (I));
      end loop;
   end Append_Str;

   procedure Append_Int
     (Buf   : in out Encoded_Buffer;
      Last  : in out Natural;
      Value : Coord_Value)
     with Pre => Last <= Max_Encoded_Length,
          Post => Last <= Max_Encoded_Length
   is
      Mag    : Natural;
      Digits_Buf : String (1 .. 6) := [others => '0'];
      Len    : Natural range 0 .. 6 := 0;
   begin
      if Value < 0 then
         Append_Char (Buf, Last, '-');
         Mag := Natural (-(Value + 1)) + 1;
      else
         Mag := Natural (Value);
      end if;
      if Mag = 0 then
         Append_Char (Buf, Last, '0');
         return;
      end if;
      for Step in 1 .. 5 loop
         pragma Loop_Invariant (Len = Step - 1);
         exit when Mag = 0;
         Len := Len + 1;
         Digits_Buf (Len) := Character'Val (Character'Pos ('0') + (Mag mod 10));
         Mag := Mag / 10;
      end loop;
      for I in reverse 1 .. Len loop
         pragma Loop_Invariant (Last <= Max_Encoded_Length);
         Append_Char (Buf, Last, Digits_Buf (I));
      end loop;
   end Append_Int;

   function Digit_Char (V : Natural) return Character is
     (Character'Val (Character'Pos ('0') + V))
     with Pre => V <= 9;

   function Format_Timestamp (Item : Scene_Timestamp) return String is
   begin
      if not Item.Valid then
         return "";
      end if;
      return
        [1  => Digit_Char ((Item.Year / 1_000) mod 10),
         2  => Digit_Char ((Item.Year / 100) mod 10),
         3  => Digit_Char ((Item.Year / 10) mod 10),
         4  => Digit_Char (Item.Year mod 10),
         5  => '-',
         6  => Digit_Char (Item.Month / 10),
         7  => Digit_Char (Item.Month mod 10),
         8  => '-',
         9  => Digit_Char (Item.Day / 10),
         10 => Digit_Char (Item.Day mod 10),
         11 => ' ',
         12 => Digit_Char (Item.Hour / 10),
         13 => Digit_Char (Item.Hour mod 10),
         14 => ':',
         15 => Digit_Char (Item.Minute / 10),
         16 => Digit_Char (Item.Minute mod 10)];
   end Format_Timestamp;

   procedure Append_Timestamp
     (Buf  : in out Encoded_Buffer;
      Last : in out Natural;
      Ts   : Scene_Timestamp)
     with Pre => Last <= Max_Encoded_Length,
          Post => Last <= Max_Encoded_Length
   is
      S : constant String := Format_Timestamp (Ts);
   begin
      if Ts.Valid and then S'Length = 16 then
         Append_Str (Buf, Last, " @");
         for I in S'Range loop
            pragma Loop_Invariant (Last <= Max_Encoded_Length);
            Append_Char (Buf, Last, (if S (I) = ' ' then '_' else S (I)));
         end loop;
      end if;
   end Append_Timestamp;

   procedure Parse_Optional_Timestamp
     (Source    : String;
      Last_Used : Positive;
      Ts        : out Scene_Timestamp;
      OK        : out Boolean)
     with Pre => Source'Length > 0 and then Last_Used in Source'Range
   is
      function Is_Digit (C : Character) return Boolean is (C in '0' .. '9');
      function Dig (C : Character) return Natural is
        (Character'Pos (C) - Character'Pos ('0'))
        with Pre => C in '0' .. '9';
      Start : Positive;
   begin
      Ts := No_Timestamp;
      if Last_Used = Source'Last then
         OK := True;
         return;
      end if;
      --  Optional trailing " @YYYY-MM-DD_HH:MM" (exactly 18 chars after Last_Used).
      if Source'Last - Last_Used /= 18 then
         OK := False;
         return;
      end if;
      Start := Last_Used + 1;
      if Source (Start) /= ' '
        or else Source (Start + 1) /= '@'
        or else Source (Start + 6) /= '-'
        or else Source (Start + 9) /= '-'
        or else Source (Start + 12) /= '_'
        or else Source (Start + 15) /= ':'
      then
         OK := False;
         return;
      end if;
      if not (Is_Digit (Source (Start + 2))
              and then Is_Digit (Source (Start + 3))
              and then Is_Digit (Source (Start + 4))
              and then Is_Digit (Source (Start + 5))
              and then Is_Digit (Source (Start + 7))
              and then Is_Digit (Source (Start + 8))
              and then Is_Digit (Source (Start + 10))
              and then Is_Digit (Source (Start + 11))
              and then Is_Digit (Source (Start + 13))
              and then Is_Digit (Source (Start + 14))
              and then Is_Digit (Source (Start + 16))
              and then Is_Digit (Source (Start + 17)))
      then
         OK := False;
         return;
      end if;
      declare
         Y : constant Natural :=
           Dig (Source (Start + 2)) * 1_000
           + Dig (Source (Start + 3)) * 100
           + Dig (Source (Start + 4)) * 10
           + Dig (Source (Start + 5));
         Mo : constant Natural := Dig (Source (Start + 7)) * 10 + Dig (Source (Start + 8));
         D  : constant Natural := Dig (Source (Start + 10)) * 10 + Dig (Source (Start + 11));
         H  : constant Natural := Dig (Source (Start + 13)) * 10 + Dig (Source (Start + 14));
         Mi : constant Natural := Dig (Source (Start + 16)) * 10 + Dig (Source (Start + 17));
      begin
         if Y not in Timestamp_Year
           or else Mo not in Timestamp_Month
           or else D not in Timestamp_Day
           or else H not in Timestamp_Hour
           or else Mi not in Timestamp_Minute
         then
            OK := False;
            return;
         end if;
         Ts :=
           (Valid  => True,
            Year   => Y,
            Month  => Mo,
            Day    => D,
            Hour   => H,
            Minute => Mi);
         OK := True;
      end;
   end Parse_Optional_Timestamp;

   procedure Encode
     (Item   : Scene;
      Buffer : out Encoded_Buffer;
      Last   : out Natural)
   is
   begin
      Buffer := [others => ' '];
      Last := 0;
      Append_Str (Buffer, Last, "v1 ");
      if Item.Topology = Extend then
         Append_Str (Buffer, Last, "extend ");
      else
         Append_Str (Buffer, Last, "mirror ");
      end if;
      Append_Char (Buffer, Last, Character'Val (Character'Pos ('0') + Item.Count));
      if Item.Count > 0 then
         Append_Char (Buffer, Last, ' ');
      end if;
      for I in 1 .. Item.Count loop
         pragma Loop_Invariant (Last <= Max_Encoded_Length);
         if I > 1 then
            Append_Char (Buffer, Last, ';');
         end if;
         declare
            O : Output_Placement renames Item.Outputs (I);
         begin
            Append_Str (Buffer, Last, O.Key);
            Append_Char (Buffer, Last, ',');
            Append_Int (Buffer, Last, O.X);
            Append_Char (Buffer, Last, ',');
            Append_Int (Buffer, Last, O.Y);
            Append_Char (Buffer, Last, ',');
            Append_Char (Buffer, Last, (if O.Primary then '1' else '0'));
            Append_Char (Buffer, Last, ',');
            Append_Char (Buffer, Last, Character'Val (Character'Pos ('0') + O.Scale_Num));
            Append_Char (Buffer, Last, '/');
            Append_Char (Buffer, Last, Character'Val (Character'Pos ('0') + O.Scale_Den));
         end;
      end loop;
      Append_Timestamp (Buffer, Last, Item.Saved_At);
   end Encode;

   function Is_Key_Char (Ch : Character) return Boolean is
     (Ch in 'A' .. 'Z' | '0' .. '9' | '?' | '-');

   procedure Parse_Int
     (Source : String;
      Pos    : in out Positive;
      Value  : out Coord_Value;
      OK     : out Boolean)
     with Pre => Source'Length > 0 and then Pos in Source'Range,
          Post => Pos in Source'Range
   is
      Neg   : Boolean := False;
      Acc   : Integer := 0;
      Any_D : Boolean := False;
   begin
      Value := 0;
      OK := False;
      if Source (Pos) = '-' then
         Neg := True;
         if Pos = Source'Last then
            return;
         end if;
         Pos := Pos + 1;
      end if;
      loop
         pragma Loop_Invariant (Pos in Source'Range and then Acc in 0 .. 32_768);
         pragma Loop_Variant (Increases => Pos);
         exit when Source (Pos) not in '0' .. '9';
         Any_D := True;
         declare
            D : constant Natural := Character'Pos (Source (Pos)) - Character'Pos ('0');
         begin
            if Acc > (32_768 - D) / 10 then
               return;
            end if;
            Acc := Acc * 10 + D;
         end;
         if Pos = Source'Last then
            exit;
         end if;
         if Source (Pos + 1) not in '0' .. '9' then
            Pos := Pos + 1;
            exit;
         end if;
         Pos := Pos + 1;
      end loop;
      if not Any_D then
         return;
      end if;
      if Neg then
         if Acc > 32_768 then
            return;
         end if;
         Value := -Acc;
      else
         if Acc > 32_767 then
            return;
         end if;
         Value := Acc;
      end if;
      OK := True;
   end Parse_Int;

   procedure Decode
     (Source : String;
      Item   : out Scene;
      Valid  : out Boolean)
   is
      Pos   : Positive;
      Count : Scene_Output_Count;
   begin
      Item := (Topology => Extend, Count => 0, Outputs => [others => <>], Saved_At => No_Timestamp);
      Valid := False;
      if Source'Length < 11 or else Source'Length > Max_Encoded_Length then
         return;
      end if;
      Pos := Source'First;
      if Source (Pos) /= 'v' or else Source (Pos + 1) /= '1' or else Source (Pos + 2) /= ' ' then
         return;
      end if;
      Pos := Pos + 3;
      if Source'Last - Pos + 1 < 8 then
         return;
      end if;
      if Source (Pos .. Pos + 6) = "extend " then
         Item.Topology := Extend;
         Pos := Pos + 7;
      elsif Source (Pos .. Pos + 6) = "mirror " then
         Item.Topology := Mirror;
         Pos := Pos + 7;
      else
         return;
      end if;
      if Source (Pos) not in '0' .. '4' then
         return;
      end if;
      Count := Character'Pos (Source (Pos)) - Character'Pos ('0');
      Item.Count := Count;
      if Count = 0 then
         declare
            Ts    : Scene_Timestamp;
            Ts_OK : Boolean;
         begin
            Parse_Optional_Timestamp (Source, Pos, Ts, Ts_OK);
            if Ts_OK then
               Item.Saved_At := Ts;
               Valid := True;
            end if;
         end;
         return;
      end if;
      if Source'Last - Pos < 2 or else Source (Pos + 1) /= ' ' then
         return;
      end if;
      Pos := Pos + 2;
      for I in 1 .. Count loop
         pragma Loop_Invariant (Pos in Source'Range);
         if I > 1 then
            if Source (Pos) /= ';' or else Pos = Source'Last then
               return;
            end if;
            Pos := Pos + 1;
         end if;
         if Source'Last - Pos + 1 < Monitor_Key_Length + 8 then
            return;
         end if;
         declare
            O   : Output_Placement;
            OK  : Boolean;
            X_V : Coord_Value;
            Y_V : Coord_Value;
         begin
            for K in Monitor_Key_Index loop
               if not Is_Key_Char (Source (Pos + K - 1)) then
                  return;
               end if;
               O.Key (K) := Source (Pos + K - 1);
            end loop;
            Pos := Pos + Monitor_Key_Length;
            if Pos >= Source'Last or else Source (Pos) /= ',' then
               return;
            end if;
            Pos := Pos + 1;
            Parse_Int (Source, Pos, X_V, OK);
            if not OK or else Pos >= Source'Last or else Source (Pos) /= ',' then
               return;
            end if;
            O.X := X_V;
            Pos := Pos + 1;
            Parse_Int (Source, Pos, Y_V, OK);
            if not OK or else Pos >= Source'Last or else Source (Pos) /= ',' then
               return;
            end if;
            O.Y := Y_V;
            Pos := Pos + 1;
            if Source'Last - Pos < 4 then
               return;
            end if;
            if Source (Pos) = '1' then
               O.Primary := True;
            elsif Source (Pos) = '0' then
               O.Primary := False;
            else
               return;
            end if;
            if Source (Pos + 1) /= ',' or else
              Source (Pos + 2) not in '1' .. '8' or else
              Source (Pos + 3) /= '/' or else
              Source (Pos + 4) not in '1' .. '4'
            then
               return;
            end if;
            O.Scale_Num := Character'Pos (Source (Pos + 2)) - Character'Pos ('0');
            O.Scale_Den := Character'Pos (Source (Pos + 4)) - Character'Pos ('0');
            Item.Outputs (I) := O;
            if I = Count then
               declare
                  Ts    : Scene_Timestamp;
                  Ts_OK : Boolean;
               begin
                  Parse_Optional_Timestamp (Source, Pos + 4, Ts, Ts_OK);
                  if Ts_OK then
                     Item.Saved_At := Ts;
                     Valid := True;
                  end if;
               end;
               return;
            end if;
            if Source'Last - Pos < 5 then
               return;
            end if;
            Pos := Pos + 5;
         end;
      end loop;
   end Decode;

   procedure Save
     (Table : in out Scene_Store;
      Key   : Scene_Key;
      Value : Scene)
   is
   begin
      for I in 1 .. Table.Count loop
         if Table.Slots (I).Used and then Same_Key (Table.Slots (I).Key, Key) then
            Table.Slots (I).Value := Value;
            return;
         end if;
      end loop;
      if Table.Count < Max_Stored_Scenes then
         Table.Count := Table.Count + 1;
         Table.Slots (Table.Count) := (Used => True, Key => Key, Value => Value);
      else
         for I in 1 .. Max_Stored_Scenes - 1 loop
            Table.Slots (I) := Table.Slots (I + 1);
         end loop;
         Table.Slots (Max_Stored_Scenes) := (Used => True, Key => Key, Value => Value);
      end if;
   end Save;

   procedure Lookup
     (Table : Scene_Store;
      Key   : Scene_Key;
      Value : out Scene;
      Found : out Boolean)
   is
   begin
      Value := (Topology => Extend, Count => 0, Outputs => [others => <>], Saved_At => No_Timestamp);
      Found := False;
      if Key.Len = 0 then
         return;
      end if;
      for I in 1 .. Table.Count loop
         if Table.Slots (I).Used and then Same_Key (Table.Slots (I).Key, Key) then
            Value := Table.Slots (I).Value;
            Found := True;
            return;
         end if;
      end loop;
   end Lookup;

   procedure Delete
     (Table : in out Scene_Store;
      Key   : Scene_Key)
   is
   begin
      if Key.Len = 0 then
         return;
      end if;
      for I in 1 .. Table.Count loop
         if Table.Slots (I).Used and then Same_Key (Table.Slots (I).Key, Key) then
            for J in I .. Table.Count - 1 loop
               Table.Slots (J) := Table.Slots (J + 1);
            end loop;
            Table.Slots (Table.Count) := (Used => False, Key => Empty_Scene_Key, Value => <>);
            Table.Count := Table.Count - 1;
            return;
         end if;
      end loop;
   end Delete;

   procedure Note_Displaced
     (State     : in out Window_Home;
      Display   : Monitor_Key;
      Screen    : DL.Viewport_Index;
      Local_X   : Coord_Value;
      Local_Y   : Coord_Value;
      Maximized : Boolean)
   is
   begin
      if not State.Displaced then
         State :=
           (Displaced     => True,
            Home_Key      => Display,
            Home_Screen   => Screen,
            Local_X       => Local_X,
            Local_Y       => Local_Y,
            Was_Maximized => Maximized);
      end if;
   end Note_Displaced;

   procedure Note_User_Moved (State : in out Window_Home) is
   begin
      State.Displaced := False;
   end Note_User_Moved;

   procedure Mark_Restored (State : in out Window_Home) is
   begin
      State.Displaced := False;
   end Mark_Restored;

   function Reconcile
     (Desired  : Desired_State;
      Observed : Observed_State) return Reconcile_Action
   is
   begin
      if Observed.Busy then
         return Wait_Until_Ready;
      elsif Observed.Key.Len > 0
        and then (not Desired.Has_Scene or else not Same_Key (Desired.Key, Observed.Key))
      then
         return Load_Scene;
      elsif Observed.Secondary_Connected
        and then Desired.Has_Scene
        and then Desired.Topology = Mirror
        and then Observed.Secondary_Active
      then
         return Switch_To_Mirror;
      elsif Observed.Secondary_Connected
        and then Desired.Has_Scene
        and then Desired.Topology = Extend
        and then not Observed.Secondary_Active
        and then not Observed.Secondary_Powered_Off
      then
         return Switch_To_Extend;
      elsif Observed.Secondary_Active /= Observed.Compositor_Has_Two
        or else Observed.Mode_Change_Pending
      then
         return Reload_Outputs;
      else
         return Converged;
      end if;
   end Reconcile;
end CuBit.Display_Scenes;
