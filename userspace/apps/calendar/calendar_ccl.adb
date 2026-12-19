------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Calendar_CCL RPC operations and reminder outlet formatter.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Calendar_Grids;

package body Calendar_CCL is
   package M  renames Calendar_Model;
   package CG renames CuBit.UI.Calendar_Grids;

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

   procedure Append_Line (Buf : in out String; Len : in out Natural; Text : String) is
   begin
      Append (Buf, Len, Text);
      Append (Buf, Len, [1 => ASCII.LF]);
   end Append_Line;

   function Int_Img (V : Integer) return String is
      Raw : constant String := Integer'Image (V);
   begin
      if Raw'Length > 0 and then Raw (Raw'First) = ' ' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Int_Img;

   function To_Lower (S : String) return String is
      R : String (S'Range) := S;
   begin
      for I in R'Range loop
         if R (I) in 'A' .. 'Z' then
            R (I) := Character'Val (Character'Pos (R (I)) + 32);
         end if;
      end loop;
      return R;
   end To_Lower;

   procedure Parse_HHMM (S : String; Minutes : out Natural; OK : out Boolean) is
      function Dig (C : Character) return Natural is (Character'Pos (C) - Character'Pos ('0'));
      HH, MM : Natural;
   begin
      Minutes := 540;
      OK := False;
      if S'Length = 5 and then S (S'First + 2) = ':'
        and then S (S'First) in '0' .. '9' and then S (S'First + 1) in '0' .. '9'
        and then S (S'First + 3) in '0' .. '9' and then S (S'First + 4) in '0' .. '9'
      then
         HH := Dig (S (S'First)) * 10 + Dig (S (S'First + 1));
         MM := Dig (S (S'First + 3)) * 10 + Dig (S (S'First + 4));
         if HH <= 23 and then MM <= 59 then
            Minutes := HH * 60 + MM;
            OK := True;
         end if;
      end if;
   end Parse_HHMM;

   procedure Format_Day_Summary
     (S      : M.Calendar_State;
      D      : CG.Calendar_Date;
      Buf    : in out String;
      Len    : in out Natural)
   is
      Ev_Slots : M.Slot_List;
      Ev_Cnt   : Natural;
      Td_Slots : M.Slot_List;
      Td_Cnt   : Natural;
      W_Idx    : constant Natural := M.Weather_For_Date (S, D);
   begin
      Append_Line (Buf, Len, "DATE|" & CG.Format_ISO (D));
      if W_Idx > 0 then
         declare
            W : M.Day_Weather renames S.Forecast (W_Idx);
         begin
            Append_Line (Buf, Len,
              "WEATHER|" & S.City_Name (1 .. S.City_Len) & "|"
              & W.Cond (1 .. W.Cond_Len) & "|"
              & M.Format_Temp_Unit (W.Low_C10, S.Use_Metric) & "|"
              & M.Format_Temp_Unit (W.High_C10, S.Use_Metric) & "|"
              & Int_Img (W.Precip_Pct) & "%|" & S.ICAO & " " & S.Flight_Cat (1 .. S.Flight_Cat_Len));
         end;
      end if;

      M.Events_For_Date (S, D, Ev_Slots, Ev_Cnt);
      for I in 1 .. Ev_Cnt loop
         declare
            E : M.Calendar_Event renames S.Events (Ev_Slots (I));
         begin
            Append_Line (Buf, Len,
              "EVENT|" & Int_Img (E.Id) & "|"
              & (if E.All_Day then "ALLDAY" else M.Format_Time (E.Start_Min) & "-" & M.Format_Time (E.End_Min))
              & "|" & M.Category_Label (E.Category) & "|"
              & E.Title (1 .. E.Title_Len));
         end;
      end loop;

      M.Todos_For_Date (S, D, Td_Slots, Td_Cnt);
      for I in 1 .. Td_Cnt loop
         declare
            T : M.Synced_Todo renames S.Todos (Td_Slots (I));
         begin
            Append_Line (Buf, Len,
              "TODO|" & Int_Img (T.Note_Index) & "|"
              & (if T.Checked then "done" else "open") & "|"
              & T.Text (1 .. T.Text_Len) & "|"
              & T.Source (1 .. T.Source_Len));
         end;
      end loop;
   end Format_Day_Summary;

   procedure Format_Reminders_Outlet
     (S      : Calendar_Model.Calendar_State;
      Buffer : out String;
      Length : out Natural)
   is
      Ev_Slots : M.Slot_List;
      Ev_Cnt   : Natural;
      Td_Slots : M.Slot_List;
      Td_Cnt   : Natural;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Append_Line (Buffer, Length,
        "CALENDAR_REMINDERS|" & CG.Format_ISO (S.Today)
        & "|events=" & Int_Img (S.Event_Count)
        & "|open_todos=" & Int_Img (S.Open_Todos));

      for Offset in 0 .. 2 loop
         declare
            D : constant CG.Calendar_Date := CG.Add_Days (S.Today, Offset);
         begin
            M.Events_For_Date (S, D, Ev_Slots, Ev_Cnt);
            for I in 1 .. Ev_Cnt loop
               declare
                  E : M.Calendar_Event renames S.Events (Ev_Slots (I));
               begin
                  Append_Line (Buffer, Length,
                    "REMINDER|event|" & CG.Format_ISO (D) & "|"
                    & (if E.All_Day then "00:00" else M.Format_Time (E.Start_Min))
                    & "|lead=" & Int_Img (E.Reminder_Min) & "m|"
                    & E.Title (1 .. E.Title_Len));
               end;
            end loop;
            M.Todos_For_Date (S, D, Td_Slots, Td_Cnt);
            for I in 1 .. Td_Cnt loop
               declare
                  T : M.Synced_Todo renames S.Todos (Td_Slots (I));
               begin
                  if not T.Checked then
                     Append_Line (Buffer, Length,
                       "REMINDER|todo|" & CG.Format_ISO (D) & "|note_idx="
                       & Int_Img (T.Note_Index) & "|" & T.Text (1 .. T.Text_Len));
                  end if;
               end;
            end loop;
         end;
      end loop;
   end Format_Reminders_Outlet;

   procedure Dispatch
     (S      : in out Calendar_Model.Calendar_State;
      Op     : String;
      Arg    : String;
      Result : out RPC_Result)
   is
      Op_L : constant String := To_Lower (Op);
   begin
      Result := (OK => False, Changed => False, Body_Text => [others => ' '], Body_Len => 0);

      if Op_L = "calendar.list" then
         Result.OK := True;
         for I in 1 .. M.Max_Events loop
            if S.Events (I).Active then
               declare
                  E : M.Calendar_Event renames S.Events (I);
               begin
                  Append_Line (Result.Body_Text, Result.Body_Len,
                    Int_Img (E.Id) & "|" & CG.Format_ISO (E.Date) & "|"
                    & (if E.All_Day then "ALLDAY" else M.Format_Time (E.Start_Min) & "-" & M.Format_Time (E.End_Min))
                    & "|" & M.Category_Label (E.Category) & "|"
                    & E.Title (1 .. E.Title_Len));
               end;
            end if;
         end loop;

      elsif Op_L = "calendar.today" then
         Result.OK := True;
         Format_Day_Summary (S, S.Today, Result.Body_Text, Result.Body_Len);

      elsif Op_L = "calendar.day" then
         declare
            D  : CG.Calendar_Date;
            Ok : Boolean;
         begin
            CG.Parse_ISO (Arg, D, Ok);
            if Ok then
               Result.OK := True;
               Format_Day_Summary (S, D, Result.Body_Text, Result.Body_Len);
            else
               Append_Line (Result.Body_Text, Result.Body_Len, "error: expected YYYY-MM-DD");
            end if;
         end;

      elsif Op_L = "calendar.add" then
         --  Format: YYYY-MM-DD|HH:MM|HH:MM|Category|Title|Location
         declare
            Bars : array (1 .. 5) of Natural := [others => 0];
            Cnt  : Natural := 0;
            D    : CG.Calendar_Date := S.Selected_Date;
            D_Ok : Boolean := False;
            S_Min : Natural := 540;
            E_Min : Natural := 600;
            T1_Ok, T2_Ok : Boolean := False;
            Cat   : M.Event_Category := M.Cat_Work;
            Id    : Natural := 0;
         begin
            for I in Arg'Range loop
               if Arg (I) = '|' and then Cnt < 5 then
                  Cnt := Cnt + 1;
                  Bars (Cnt) := I;
               end if;
            end loop;
            if Cnt >= 4 then
               CG.Parse_ISO (Arg (Arg'First .. Bars (1) - 1), D, D_Ok);
               Parse_HHMM (Arg (Bars (1) + 1 .. Bars (2) - 1), S_Min, T1_Ok);
               Parse_HHMM (Arg (Bars (2) + 1 .. Bars (3) - 1), E_Min, T2_Ok);
               declare
                  C_S : constant String := To_Lower (Arg (Bars (3) + 1 .. Bars (4) - 1));
                  Title_End : constant Integer := (if Cnt >= 5 then Bars (5) - 1 else Arg'Last);
                  Title_S : constant String := Arg (Bars (4) + 1 .. Title_End);
                  Loc_S : constant String :=
                    (if Cnt >= 5 and then Bars (5) < Arg'Last then Arg (Bars (5) + 1 .. Arg'Last) else "");
               begin
                  if C_S = "personal" then Cat := M.Cat_Personal;
                  elsif C_S = "meal" or else C_S = "errand" then Cat := M.Cat_Meal_Errand;
                  elsif C_S = "holiday" then Cat := M.Cat_Holiday;
                  else Cat := M.Cat_Work;
                  end if;
                  if D_Ok and then Title_S'Length > 0 then
                     M.Add_Event (S, D, Title_S, S_Min, E_Min,
                                  All_Day => (not T1_Ok and then not T2_Ok),
                                  Category => Cat, Location => Loc_S, Created_Id => Id);
                     if Id > 0 then
                        Result.OK := True;
                        Result.Changed := True;
                        Append_Line (Result.Body_Text, Result.Body_Len, "created=" & Int_Img (Id));
                        return;
                     end if;
                  end if;
               end;
            end if;
            Append_Line (Result.Body_Text, Result.Body_Len,
                         "error: expected YYYY-MM-DD|HH:MM|HH:MM|Category|Title|Location");
         end;

      elsif Op_L = "calendar.delete" then
         declare
            Id : Natural := 0;
            Deleted : Boolean := False;
         begin
            for Ch of Arg loop
               if Ch in '0' .. '9' then
                  Id := Id * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
               end if;
            end loop;
            M.Delete_Event (S, Id, Deleted);
            if Deleted then
               Result.OK := True;
               Result.Changed := True;
               Append_Line (Result.Body_Text, Result.Body_Len, "deleted=" & Int_Img (Id));
            else
               Append_Line (Result.Body_Text, Result.Body_Len, "error: event not found");
            end if;
         end;

      elsif Op_L = "calendar.toggle-todo" then
         declare
            Idx : Natural := 0;
         begin
            for Ch of Arg loop
               if Ch in '0' .. '9' then
                  Idx := Idx * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
               end if;
            end loop;
            if Idx >= 1 and then Idx <= S.Todo_Count then
               M.Toggle_Todo_Slot (S, Idx);
               Result.OK := True;
               Result.Changed := True;
               Append_Line (Result.Body_Text, Result.Body_Len,
                            "toggled=" & Int_Img (Idx) & "|open=" & Int_Img (S.Open_Todos));
            else
               Append_Line (Result.Body_Text, Result.Body_Len, "error: invalid todo index");
            end if;
         end;

      elsif Op_L = "calendar.import-ics" then
         declare
            Imp : Natural := 0;
         begin
            M.Import_ICS (S, Arg, Imp);
            Result.OK := Imp > 0;
            Result.Changed := Imp > 0;
            Append_Line (Result.Body_Text, Result.Body_Len, "imported=" & Int_Img (Imp));
         end;

      elsif Op_L = "calendar.export-ics" then
         Result.OK := True;
         M.Export_ICS (S, Result.Body_Text, Result.Body_Len);

      else
         Append_Line (Result.Body_Text, Result.Body_Len, "error: unknown operation '" & Op & "'");
      end if;
   end Dispatch;
end Calendar_CCL;
