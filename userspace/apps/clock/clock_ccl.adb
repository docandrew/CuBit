------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Clock_CCL: CCL RPC operations and com.cubit-os.clock.events
--  outlet codec.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with Civil_Time;
with Time_Zones;

package body Clock_CCL is

   function To_Lower (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z'
      then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
      else Ch);

   function Same_CI (A, B : String) return Boolean is
   begin
      if A'Length /= B'Length then
         return False;
      end if;
      for I in 0 .. A'Length - 1 loop
         if To_Lower (A (A'First + I)) /= To_Lower (B (B'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Same_CI;

   function Trim (Text : String) return String is
      First : Natural := Text'First;
      Last  : Natural := Text'Last;
   begin
      while First <= Last and then (Text (First) = ' ' or else Text (First) = ASCII.HT) loop
         First := First + 1;
      end loop;
      while Last >= First and then (Text (Last) = ' ' or else Text (Last) = ASCII.HT) loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return "";
      end if;
      return Text (First .. Last);
   end Trim;

   procedure Append (Buf : in out String; Len : in out Natural; Text : String) is
      Avail : constant Natural := (if Len < Buf'Length then Buf'Length - Len else 0);
      Take  : constant Natural := Natural'Min (Avail, Text'Length);
   begin
      if Take > 0 then
         Buf (Buf'First + Len .. Buf'First + Len + Take - 1) :=
           Text (Text'First .. Text'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append;

   procedure Append_Quoted (Buf : in out String; Len : in out Natural; Text : String) is
   begin
      Append (Buf, Len, """");
      for Ch of Text loop
         if Ch = '"' or else Ch = '\' then
            Append (Buf, Len, "\");
         end if;
         if Ch >= ' ' and then Ch <= '~' then
            Append (Buf, Len, [1 => Ch]);
         end if;
      end loop;
      Append (Buf, Len, """");
   end Append_Quoted;

   procedure Parse_Nat (Text : String; Value : out Natural; OK : out Boolean) is
      T   : constant String := Trim (Text);
      Acc : Unsigned_64 := 0;
   begin
      Value := 0;
      OK := False;
      if T'Length = 0 or else T'Length > 9 then
         return;
      end if;
      for Ch of T loop
         if Ch not in '0' .. '9' then
            return;
         end if;
         Acc := Acc * 10 + Unsigned_64 (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      Value := Natural (Unsigned_64'Min (Acc, Unsigned_64 (Natural'Last)));
      OK := True;
   end Parse_Nat;

   function Parse_Op (Name : String) return RPC_Op is
      T : constant String := Trim (Name);
   begin
      if Same_CI (T, "now") or else Same_CI (T, "clock-app.now") then return Op_Now;
      elsif Same_CI (T, "world-list") or else Same_CI (T, "clock-app.world-list") then return Op_World_List;
      elsif Same_CI (T, "world-add") or else Same_CI (T, "clock-app.world-add") then return Op_World_Add;
      elsif Same_CI (T, "timer-list") or else Same_CI (T, "clock-app.timer-list") then return Op_Timer_List;
      elsif Same_CI (T, "timer-add") or else Same_CI (T, "clock-app.timer-add") then return Op_Timer_Add;
      elsif Same_CI (T, "timer-start") or else Same_CI (T, "clock-app.timer-start") then return Op_Timer_Start;
      elsif Same_CI (T, "timer-pause") or else Same_CI (T, "clock-app.timer-pause") then return Op_Timer_Pause;
      elsif Same_CI (T, "timer-reset") or else Same_CI (T, "clock-app.timer-reset") then return Op_Timer_Reset;
      elsif Same_CI (T, "stopwatch-status") or else Same_CI (T, "clock-app.stopwatch-status") then return Op_Stopwatch_Status;
      elsif Same_CI (T, "stopwatch-toggle") or else Same_CI (T, "clock-app.stopwatch-toggle") then return Op_Stopwatch_Toggle;
      elsif Same_CI (T, "stopwatch-lap") or else Same_CI (T, "clock-app.stopwatch-lap") then return Op_Stopwatch_Lap;
      elsif Same_CI (T, "stopwatch-reset") or else Same_CI (T, "clock-app.stopwatch-reset") then return Op_Stopwatch_Reset;
      elsif Same_CI (T, "alarm-list") or else Same_CI (T, "clock-app.alarm-list") then return Op_Alarm_List;
      elsif Same_CI (T, "alarm-add") or else Same_CI (T, "clock-app.alarm-add") then return Op_Alarm_Add;
      elsif Same_CI (T, "alarm-toggle") or else Same_CI (T, "clock-app.alarm-toggle") then return Op_Alarm_Toggle;
      elsif Same_CI (T, "format-24h") or else Same_CI (T, "clock-app.format-24h") then return Op_Format_24h;
      end if;
      return Op_Unknown;
   end Parse_Op;

   procedure Split_First (Text : String; Head_Last : out Natural; Tail_First : out Natural) is
   begin
      Head_Last := Text'Last;
      Tail_First := Text'Last + 1;
      for I in Text'Range loop
         if Text (I) = ' ' or else Text (I) = ASCII.HT then
            Head_Last := I - 1;
            Tail_First := I + 1;
            return;
         end if;
      end loop;
   end Split_First;

   procedure Dispatch
     (Model : in out M.Model_State;
      Op    : RPC_Op;
      Arg   : String;
      Reply : out RPC_Reply)
   is
      T : constant String := Trim (Arg);
   begin
      Reply := (others => <>);
      case Op is
         when Op_Now =>
            declare
               DT  : constant Civil_Time.Date_Time := M.Local_Date_Time (Model.Local_Zone, Model.Now_UTC);
               Off : constant Integer_32 := M.Zone_Offset_Seconds (Model.Local_Zone, Model.Now_UTC);
            begin
               Append (Reply.Body_Text, Reply.Body_Len, "(Clock_Now utc => ");
               Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Unsigned_64 (Model.Now_UTC)));
               Append (Reply.Body_Text, Reply.Body_Len, " local => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Format_Time (DT, Model.Use_24h));
               Append (Reply.Body_Text, Reply.Body_Len, " date => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Format_Date_Full (DT));
               Append (Reply.Body_Text, Reply.Body_Len, " zone => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, Time_Zones.Name (Model.Local_Zone));
               Append (Reply.Body_Text, Reply.Body_Len, " offset => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Format_UTC_Offset (Off));
               Append (Reply.Body_Text, Reply.Body_Len, " quality => ");
               Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Quality_Label (Model.Quality));
               Append (Reply.Body_Text, Reply.Body_Len, ")");
               Reply.OK := True;
            end;

         when Op_World_List =>
            Append (Reply.Body_Text, Reply.Body_Len, "[");
            for I in 1 .. Model.City_Total loop
               declare
                  C   : M.World_City renames Model.Cities (I);
                  CDT : constant Civil_Time.Date_Time := M.Local_Date_Time (C.Zone, Model.Now_UTC);
               begin
                  if I > 1 then
                     Append (Reply.Body_Text, Reply.Body_Len, " ");
                  end if;
                  Append (Reply.Body_Text, Reply.Body_Len, "(City label => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.City_Label (C));
                  Append (Reply.Body_Text, Reply.Body_Len, " zone => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, Time_Zones.Name (C.Zone));
                  Append (Reply.Body_Text, Reply.Body_Len, " time => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Format_Time (CDT, Model.Use_24h));
                  Append (Reply.Body_Text, Reply.Body_Len, ")");
               end;
            end loop;
            Append (Reply.Body_Text, Reply.Body_Len, "]");
            Reply.OK := True;

         when Op_World_Add =>
            declare
               HL, TF : Natural;
               Added  : Boolean := False;
            begin
               Split_First (T, HL, TF);
               if T'Length = 0 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected IANA zone"")");
                  return;
               end if;
               declare
                  Z_Str : constant String := T (T'First .. HL);
                  L_Str : constant String := (if TF <= T'Last then Trim (T (TF .. T'Last)) else Z_Str);
               begin
                  M.Add_City_By_Name (Model, Z_Str, L_Str, Added);
                  if Added then
                     Reply.OK := True;
                     Reply.Changed_UI := True;
                     Append (Reply.Body_Text, Reply.Body_Len, "(Ok added => ");
                     Append_Quoted (Reply.Body_Text, Reply.Body_Len, Z_Str);
                     Append (Reply.Body_Text, Reply.Body_Len, ")");
                  else
                     Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown or duplicate zone"")");
                  end if;
               end;
            end;

         when Op_Timer_List =>
            Append (Reply.Body_Text, Reply.Body_Len, "[");
            for I in 1 .. Model.Timer_Total loop
               declare
                  Tm : M.Timer_Item renames Model.Timers (I);
               begin
                  if I > 1 then
                     Append (Reply.Body_Text, Reply.Body_Len, " ");
                  end if;
                  Append (Reply.Body_Text, Reply.Body_Len, "(Timer index => ");
                  Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Unsigned_64 (I)));
                  Append (Reply.Body_Text, Reply.Body_Len, " label => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Timer_Label (Tm));
                  Append (Reply.Body_Text, Reply.Body_Len, " remaining_ms => ");
                  Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Tm.Remaining_Ms));
                  Append (Reply.Body_Text, Reply.Body_Len, " state => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Timer_State_Label (Tm.State));
                  Append (Reply.Body_Text, Reply.Body_Len, ")");
               end;
            end loop;
            Append (Reply.Body_Text, Reply.Body_Len, "]");
            Reply.OK := True;

         when Op_Timer_Add =>
            --  Format: "<seconds> [label]"
            declare
               HL, TF : Natural;
               Secs   : Natural := 0;
               Valid  : Boolean := False;
               Idx    : M.Timer_Count := 0;
            begin
               Split_First (T, HL, TF);
               if T'Length = 0 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected seconds"")");
                  return;
               end if;
               Parse_Nat (T (T'First .. HL), Secs, Valid);
               if not Valid or else Secs = 0 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""invalid seconds"")");
                  return;
               end if;
               declare
                  Lbl : constant String := (if TF <= T'Last then Trim (T (TF .. T'Last)) else "Timer");
               begin
                  M.Add_Timer (Model, Lbl, Unsigned_64 (Secs) * 1_000, Auto_Start => True, Created_Idx => Idx);
                  if Idx > 0 then
                     Reply.OK := True;
                     Reply.Changed_UI := True;
                     Append (Reply.Body_Text, Reply.Body_Len,
                             "(Ok timer => " & M.Format_Unsigned (Unsigned_64 (Idx)) & ")");
                  else
                     Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""timer list full"")");
                  end if;
               end;
            end;

         when Op_Timer_Start | Op_Timer_Pause | Op_Timer_Reset =>
            declare
               Idx   : Natural := 0;
               Valid : Boolean := False;
            begin
               if T'Length = 0 then
                  Idx := Model.Selected_Timer;
                  Valid := Idx in 1 .. Model.Timer_Total;
               else
                  Parse_Nat (T, Idx, Valid);
                  Valid := Valid and then Idx in 1 .. Model.Timer_Total;
               end if;
               if not Valid then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""invalid timer index"")");
                  return;
               end if;
               if Op = Op_Timer_Start then
                  M.Start_Timer (Model, Idx);
               elsif Op = Op_Timer_Pause then
                  M.Pause_Timer (Model, Idx);
               else
                  M.Reset_Timer (Model, Idx);
               end if;
               Reply.OK := True;
               Reply.Changed_UI := True;
               Append (Reply.Body_Text, Reply.Body_Len,
                       "(Ok state => """ & M.Timer_State_Label (Model.Timers (Idx).State) & """)");
            end;

         when Op_Stopwatch_Status =>
            Append (Reply.Body_Text, Reply.Body_Len, "(Stopwatch running => ");
            Append (Reply.Body_Text, Reply.Body_Len, (if Model.Stopwatch.Running then "true" else "false"));
            Append (Reply.Body_Text, Reply.Body_Len, " elapsed => ");
            Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Format_Stopwatch_Us (Model.Stopwatch.Elapsed_Us));
            Append (Reply.Body_Text, Reply.Body_Len, " laps => ");
            Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Unsigned_64 (Model.Stopwatch.Lap_Total)));
            Append (Reply.Body_Text, Reply.Body_Len, ")");
            Reply.OK := True;

         when Op_Stopwatch_Toggle =>
            M.Stopwatch_Toggle (Model);
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len,
                    "(Ok running => " & (if Model.Stopwatch.Running then "true)" else "false)"));

         when Op_Stopwatch_Lap =>
            M.Stopwatch_Lap (Model);
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len,
                    "(Ok laps => " & M.Format_Unsigned (Unsigned_64 (Model.Stopwatch.Lap_Total)) & ")");

         when Op_Stopwatch_Reset =>
            M.Stopwatch_Reset (Model);
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len, "(Ok reset => true)");

         when Op_Alarm_List =>
            Append (Reply.Body_Text, Reply.Body_Len, "[");
            for I in 1 .. Model.Alarm_Total loop
               declare
                  A : M.Alarm_Item renames Model.Alarms (I);
               begin
                  if I > 1 then
                     Append (Reply.Body_Text, Reply.Body_Len, " ");
                  end if;
                  Append (Reply.Body_Text, Reply.Body_Len, "(Alarm index => ");
                  Append (Reply.Body_Text, Reply.Body_Len, M.Format_Unsigned (Unsigned_64 (I)));
                  Append (Reply.Body_Text, Reply.Body_Len, " time => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Format_Hour_Min (A.Hour, A.Minute, Model.Use_24h));
                  Append (Reply.Body_Text, Reply.Body_Len, " label => ");
                  Append_Quoted (Reply.Body_Text, Reply.Body_Len, M.Alarm_Label (A));
                  Append (Reply.Body_Text, Reply.Body_Len, " enabled => ");
                  Append (Reply.Body_Text, Reply.Body_Len, (if A.Enabled then "true)" else "false)"));
               end;
            end loop;
            Append (Reply.Body_Text, Reply.Body_Len, "]");
            Reply.OK := True;

         when Op_Alarm_Add =>
            --  Format: "HH:MM [label]"
            declare
               HL, TF   : Natural;
               Colon    : Natural := 0;
               Hr, Min  : Natural := 0;
               H_Ok, M_Ok : Boolean := False;
               Idx      : M.Alarm_Count := 0;
            begin
               Split_First (T, HL, TF);
               if T'Length < 3 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected HH:MM [label]"")");
                  return;
               end if;
               for I in T'First .. HL loop
                  if T (I) = ':' then
                     Colon := I;
                     exit;
                  end if;
               end loop;
               if Colon <= T'First or else Colon >= HL then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected HH:MM"")");
                  return;
               end if;
               Parse_Nat (T (T'First .. Colon - 1), Hr, H_Ok);
               Parse_Nat (T (Colon + 1 .. HL), Min, M_Ok);
               if not H_Ok or else not M_Ok or else Hr > 23 or else Min > 59 then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""hour/minute out of range"")");
                  return;
               end if;
               declare
                  Lbl : constant String := (if TF <= T'Last then Trim (T (TF .. T'Last)) else "Alarm");
               begin
                  M.Add_Alarm (Model, Hr, Min, Lbl, M.Repeat_Daily, Enabled => True, Created_Idx => Idx);
                  if Idx > 0 then
                     Reply.OK := True;
                     Reply.Changed_UI := True;
                     Append (Reply.Body_Text, Reply.Body_Len,
                             "(Ok alarm => " & M.Format_Unsigned (Unsigned_64 (Idx)) & ")");
                  else
                     Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""alarm list full"")");
                  end if;
               end;
            end;

         when Op_Alarm_Toggle =>
            declare
               Idx   : Natural := 0;
               Valid : Boolean := False;
            begin
               Parse_Nat (T, Idx, Valid);
               if not Valid or else Idx not in 1 .. Model.Alarm_Total then
                  Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""invalid alarm index"")");
                  return;
               end if;
               M.Toggle_Alarm (Model, Idx);
               Reply.OK := True;
               Reply.Changed_UI := True;
               Append (Reply.Body_Text, Reply.Body_Len,
                       "(Ok enabled => " & (if Model.Alarms (Idx).Enabled then "true)" else "false)"));
            end;

         when Op_Format_24h =>
            if Same_CI (T, "true") or else Same_CI (T, "24") or else Same_CI (T, "on") then
               Model.Use_24h := True;
            elsif Same_CI (T, "false") or else Same_CI (T, "12") or else Same_CI (T, "off") then
               Model.Use_24h := False;
            else
               Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""expected true or false"")");
               return;
            end if;
            Reply.OK := True;
            Reply.Changed_UI := True;
            Append (Reply.Body_Text, Reply.Body_Len,
                    "(Ok use_24h => " & (if Model.Use_24h then "true)" else "false)"));

         when Op_Unknown =>
            Append (Reply.Body_Text, Reply.Body_Len, "(Refused reason => ""unknown operation"")");
      end case;
   end Dispatch;

   procedure Execute_Command
     (Model   : in out M.Model_State;
      Command : String;
      Reply   : out RPC_Reply)
   is
      T      : constant String := Trim (Command);
      HL, TF : Natural;
   begin
      if T'Length = 0 then
         Dispatch (Model, Op_Unknown, "", Reply);
         return;
      end if;
      Split_First (T, HL, TF);
      if TF > T'Last then
         Dispatch (Model, Parse_Op (T (T'First .. HL)), "", Reply);
      else
         Dispatch (Model, Parse_Op (T (T'First .. HL)), T (TF .. T'Last), Reply);
      end if;
   end Execute_Command;

   procedure Format_Event_Record
     (Model  : M.Model_State;
      Event  : M.Triggered_Event;
      Buffer : out String;
      Length : out Natural)
   is
      Kind_Str : constant String :=
        (case Event.Kind is
           when M.Event_None        => "Status",
           when M.Event_Timer_Done  => "Timer_Done",
           when M.Event_Alarm_Fired => "Alarm_Fired");
   begin
      Buffer := [others => ' '];
      Length := 0;
      Append (Buffer, Length, "(Clock_Event kind => ");
      Append_Quoted (Buffer, Length, Kind_Str);
      Append (Buffer, Length, " label => ");
      Append_Quoted (Buffer, Length, M.Event_Label (Event));
      Append (Buffer, Length, " utc => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (Model.Now_UTC)));
      Append (Buffer, Length, " timers_running => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (M.Running_Timer_Count (Model))));
      Append (Buffer, Length, " alarms_armed => ");
      Append (Buffer, Length, M.Format_Unsigned (Unsigned_64 (M.Armed_Alarm_Count (Model))));
      Append (Buffer, Length, " stopwatch_running => ");
      Append (Buffer, Length, (if Model.Stopwatch.Running then "true)" else "false)"));
   end Format_Event_Record;

end Clock_CCL;
