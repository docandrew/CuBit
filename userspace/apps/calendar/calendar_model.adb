------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Calendar_Model: recurrence expansion, RFC 5545 (.ics)
--  parser/exporter, and live weather.app + notes.app CCL IPC feed parsers.
------------------------------------------------------------------------------
pragma Ada_2022;
with Natural_Due_Dates;

package body Calendar_Model is
   use type CG.Calendar_Date;

   Deg_UTF8 : constant String := Character'Val (16#C2#) & Character'Val (16#B0#);

   procedure Copy_Bounded (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Dst'Length, Src'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Bounded;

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

   function Trim (S : String) return String is
      F : Integer := S'First;
      L : Integer := S'Last;
   begin
      while F <= L and then (S (F) = ' ' or else S (F) = ASCII.HT
                             or else S (F) = ASCII.CR or else S (F) = ASCII.LF)
      loop
         F := F + 1;
      end loop;
      while L >= F and then (S (L) = ' ' or else S (L) = ASCII.HT
                             or else S (L) = ASCII.CR or else S (L) = ASCII.LF)
      loop
         L := L - 1;
      end loop;
      if F > L then
         return "";
      end if;
      return S (F .. L);
   end Trim;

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

   function Int_Img (V : Integer) return String is
      Raw : constant String := Integer'Image (V);
   begin
      if Raw'Length > 0 and then Raw (Raw'First) = ' ' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Int_Img;

   function Two_Dig (N : Natural) return String is
      V : constant Natural := N mod 100;
   begin
      return [1 => Character'Val (Character'Pos ('0') + V / 10),
              2 => Character'Val (Character'Pos ('0') + V mod 10)];
   end Two_Dig;

   procedure Parse_Int (S : String; Val : out Integer; OK : out Boolean) is
      T   : constant String := Trim (S);
      Neg : Boolean := False;
      P   : Integer := T'First;
      Acc : Integer := 0;
      Saw : Boolean := False;
   begin
      Val := 0;
      OK := False;
      if T'Length = 0 then
         return;
      end if;
      if T (P) = '-' then
         Neg := True;
         P := P + 1;
      elsif T (P) = '+' then
         P := P + 1;
      end if;
      while P <= T'Last loop
         if T (P) not in '0' .. '9' then
            return;
         end if;
         Saw := True;
         if Acc < 100_000_000 then
            Acc := Acc * 10 + (Character'Pos (T (P)) - Character'Pos ('0'));
         end if;
         P := P + 1;
      end loop;
      if Saw then
         Val := (if Neg then -Acc else Acc);
         OK := True;
      end if;
   end Parse_Int;

   ---------------------------------------------------------------------------
   --  Formatters & Helpers
   ---------------------------------------------------------------------------
   function WMO_To_Icon (WMO : Natural) return Weather_Icon_Kind is
   begin
      case WMO is
         when 0 | 1                      => return WIcon_Sun;
         when 2                          => return WIcon_Partly_Cloudy;
         when 3                          => return WIcon_Overcast;
         when 45 | 48                    => return WIcon_Fog;
         when 51 .. 67 | 80 .. 82        => return WIcon_Rain;
         when 71 .. 77 | 85 | 86         => return WIcon_Snow;
         when 95 | 96 | 99               => return WIcon_Storm;
         when others                     => return WIcon_Partly_Cloudy;
      end case;
   end WMO_To_Icon;

   function Category_Label (C : Event_Category) return String is
   begin
      case C is
         when Cat_Work        => return "Work";
         when Cat_Personal    => return "Personal";
         when Cat_Meal_Errand => return "Errand / Meal";
         when Cat_Holiday     => return "Holiday";
      end case;
   end Category_Label;

   function Format_Time (Minutes : Natural) return String is
      M : constant Natural := Natural'Min (1439, Minutes);
   begin
      return Two_Dig (M / 60) & ":" & Two_Dig (M mod 60);
   end Format_Time;

   function C10_To_F (C10 : Integer) return Integer is
      Num : constant Integer := C10 * 9 + 1600;
   begin
      return (if Num >= 0 then (Num + 25) / 50 else (Num - 25) / 50);
   end C10_To_F;

   function C10_To_C (C10 : Integer) return Integer is
     (if C10 >= 0 then (C10 + 5) / 10 else (C10 - 5) / 10);

   function Format_Temp_Short (C10 : Integer; Metric : Boolean) return String is
     (Int_Img ((if Metric then C10_To_C (C10) else C10_To_F (C10))) & Deg_UTF8);

   function Format_Temp_Unit (C10 : Integer; Metric : Boolean) return String is
     (Format_Temp_Short (C10, Metric) & (if Metric then "C" else "F"));

   function Wind_Card (Deg : Natural) return String is
      Idx : constant Natural := ((Deg + 22) mod 360) / 45;
   begin
      case Idx is
         when 0 => return "N";
         when 1 => return "NE";
         when 2 => return "E";
         when 3 => return "SE";
         when 4 => return "S";
         when 5 => return "SW";
         when 6 => return "W";
         when others => return "NW";
      end case;
   end Wind_Card;

   function Format_Wind_Short (Kph10 : Natural; Deg : Natural; Metric : Boolean) return String is
   begin
      if Metric then
         return Int_Img ((Kph10 + 5) / 10) & " km/h " & Wind_Card (Deg);
      else
         return Int_Img ((Kph10 * 6214 + 50_000) / 100_000) & " mph " & Wind_Card (Deg);
      end if;
   end Format_Wind_Short;

   ---------------------------------------------------------------------------
   --  Navigation & Event CRUD
   ---------------------------------------------------------------------------
   procedure Go_Today (S : in out Calendar_State) is
   begin
      S.Selected_Date := S.Today;
      S.View_Year := S.Today.Year;
      S.View_Month := S.Today.Month;
      if S.Holidays_Loaded and then S.View_Year /= S.Holidays_Year then
         Populate_Holidays (S, S.View_Year, S.Holidays_Region);
      end if;
      S.Revision := S.Revision + 1;
   end Go_Today;

   procedure Select_Date (S : in out Calendar_State; D : CG.Calendar_Date) is
   begin
      S.Selected_Date := D;
      S.Selected_Ev_Id := 0;
      S.View_Year := D.Year;
      S.View_Month := D.Month;
      if S.Holidays_Loaded and then S.View_Year /= S.Holidays_Year then
         Populate_Holidays (S, S.View_Year, S.Holidays_Region);
      end if;
      S.Revision := S.Revision + 1;
   end Select_Date;

   procedure Step_Period (S : in out Calendar_State; Delta_Step : Integer) is
   begin
      if S.Mode = Mode_Week then
         S.Selected_Date := CG.Add_Days (S.Selected_Date, Delta_Step * 7);
         S.View_Year := S.Selected_Date.Year;
         S.View_Month := S.Selected_Date.Month;
      else
         CG.Step_Month (S.View_Year, S.View_Month, Delta_Step);
         S.Selected_Date :=
           (S.View_Year, S.View_Month,
            CG.Day_Number'Min (S.Selected_Date.Day, CG.Days_In_Month (S.View_Year, S.View_Month)));
      end if;
      if S.Holidays_Loaded and then S.View_Year /= S.Holidays_Year then
         Populate_Holidays (S, S.View_Year, S.Holidays_Region);
      end if;
      S.Revision := S.Revision + 1;
   end Step_Period;

   procedure Set_Mode (S : in out Calendar_State; M : View_Mode) is
   begin
      if S.Mode /= M then
         S.Mode := M;
         S.Revision := S.Revision + 1;
      end if;
   end Set_Mode;

   procedure Add_Event
     (S            : in out Calendar_State;
      Date         : CG.Calendar_Date;
      Title        : String;
      Start_Min    : Natural := 540;
      End_Min      : Natural := 600;
      All_Day      : Boolean := False;
      Category     : Event_Category := Cat_Work;
      Location     : String := "";
      Recurrence   : Recurrence_Kind := Recur_None;
      Reminder_Min : Natural := 15;
      Created_Id   : out Natural)
   is
      T : constant String := Trim (Title);
   begin
      Created_Id := 0;
      if T'Length = 0 then
         return;
      end if;
      for I in 1 .. Max_Events loop
         if not S.Events (I).Active then
            S.Events (I).Active := True;
            S.Events (I).Id := S.Next_Event_Id;
            S.Next_Event_Id := S.Next_Event_Id + 1;
            S.Events (I).Date := Date;
            S.Events (I).All_Day := All_Day;
            S.Events (I).Start_Min := Natural'Min (1439, Start_Min);
            S.Events (I).End_Min := Natural'Max (S.Events (I).Start_Min + 15, Natural'Min (1440, End_Min));
            S.Events (I).Category := Category;
            S.Events (I).Recurrence := Recurrence;
            S.Events (I).Reminder_Min := Reminder_Min;
            Copy_Bounded (S.Events (I).Title, S.Events (I).Title_Len, T);
            Copy_Bounded (S.Events (I).Location, S.Events (I).Loc_Len, Trim (Location));
            S.Event_Count := S.Event_Count + 1;
            Created_Id := S.Events (I).Id;
            S.Selected_Ev_Id := Created_Id;
            S.Revision := S.Revision + 1;
            return;
         end if;
      end loop;
   end Add_Event;

   procedure Delete_Event (S : in out Calendar_State; Event_Id : Natural; Deleted : out Boolean) is
   begin
      Deleted := False;
      for I in 1 .. Max_Events loop
         if S.Events (I).Active and then S.Events (I).Id = Event_Id then
            S.Events (I).Active := False;
            if S.Event_Count > 0 then
               S.Event_Count := S.Event_Count - 1;
            end if;
            if S.Selected_Ev_Id = Event_Id then
               S.Selected_Ev_Id := 0;
            end if;
            S.Revision := S.Revision + 1;
            Deleted := True;
            return;
         end if;
      end loop;
   end Delete_Event;

   function Occurs_On (E : Calendar_Event; D : CG.Calendar_Date) return Boolean is
      Cmp : constant Integer := CG.Compare (D, E.Date);
   begin
      if not E.Active or else Cmp < 0 then
         return False;
      end if;
      if Cmp = 0 then
         return True;
      end if;
      case E.Recurrence is
         when Recur_None    => return False;
         when Recur_Daily   => return True;
         when Recur_Weekly  => return CG.Weekday_Of (D) = CG.Weekday_Of (E.Date);
         when Recur_Monthly => return D.Day = E.Date.Day;
         when Recur_Yearly  => return D.Month = E.Date.Month and then D.Day = E.Date.Day;
      end case;
   end Occurs_On;

   procedure Events_For_Date
     (S       : Calendar_State;
      D       : CG.Calendar_Date;
      Matches : out Slot_List;
      Count   : out Natural)
   is
   begin
      Matches := [others => 0];
      Count := 0;
      for I in 1 .. Max_Events loop
         if Occurs_On (S.Events (I), D) and then Count < Max_Day_Matches then
            Count := Count + 1;
            Matches (Count) := I;
         end if;
      end loop;
      --  Insertion sort by All_Day first, then Start_Min.
      for I in 2 .. Count loop
         declare
            Key_Slot : constant Natural := Matches (I);
            J        : Natural := I;
            function Less (A, B : Natural) return Boolean is
            begin
               if S.Events (A).All_Day /= S.Events (B).All_Day then
                  return S.Events (A).All_Day;
               end if;
               return S.Events (A).Start_Min < S.Events (B).Start_Min;
            end Less;
         begin
            while J > 1 and then Less (Key_Slot, Matches (J - 1)) loop
               Matches (J) := Matches (J - 1);
               J := J - 1;
            end loop;
            Matches (J) := Key_Slot;
         end;
      end loop;
   end Events_For_Date;

   procedure Todos_For_Date
     (S       : Calendar_State;
      D       : CG.Calendar_Date;
      Matches : out Slot_List;
      Count   : out Natural)
   is
   begin
      Matches := [others => 0];
      Count := 0;
      for I in 1 .. S.Todo_Count loop
         if S.Todos (I).Active and then S.Todos (I).Has_Due
           and then S.Todos (I).Due_Date = D
           and then Count < Max_Day_Matches
         then
            Count := Count + 1;
            Matches (Count) := I;
         end if;
      end loop;
   end Todos_For_Date;

   function Weather_For_Date (S : Calendar_State; D : CG.Calendar_Date) return Natural is
   begin
      for I in 1 .. S.Forecast_Count loop
         if S.Forecast (I).Valid and then S.Forecast (I).Date = D then
            return I;
         end if;
      end loop;
      return 0;
   end Weather_For_Date;

   procedure Recount_Open_Todos (S : in out Calendar_State) is
      Open : Natural := 0;
   begin
      for I in 1 .. S.Todo_Count loop
         if S.Todos (I).Active and then not S.Todos (I).Checked then
            Open := Open + 1;
         end if;
      end loop;
      S.Open_Todos := Open;
   end Recount_Open_Todos;

   procedure Toggle_Todo_Slot (S : in out Calendar_State; Slot : Positive) is
   begin
      if Slot <= S.Todo_Count and then S.Todos (Slot).Active then
         S.Todos (Slot).Checked := not S.Todos (Slot).Checked;
         S.Last_Toggled_Todo_Idx := S.Todos (Slot).Note_Index;
         Recount_Open_Todos (S);
         S.Revision := S.Revision + 1;
      end if;
   end Toggle_Todo_Slot;

   ---------------------------------------------------------------------------
   --  Live IPC Feed 1: weather.app com.cubit-os.weather.forecast
   ---------------------------------------------------------------------------
   procedure Split_Pipe_Field
     (Line  : String;
      Pos   : in out Integer;
      First : out Integer;
      Last  : out Integer;
      Found : out Boolean)
   is
   begin
      if Pos > Line'Last then
         First := 1;
         Last := 0;
         Found := False;
         return;
      end if;
      First := Pos;
      while Pos <= Line'Last and then Line (Pos) /= '|' loop
         Pos := Pos + 1;
      end loop;
      Last := Pos - 1;
      if Pos <= Line'Last and then Line (Pos) = '|' then
         Pos := Pos + 1;
      end if;
      Found := True;
   end Split_Pipe_Field;

   procedure Ingest_Weather_Forecast
     (S       : in out Calendar_State;
      Payload : String;
      Count   : out Natural)
   is
      Pos      : Integer := Payload'First;
      Days_Got : Natural := 0;
      Temp_F   : Forecast_Array;
   begin
      Count := 0;
      for I in Temp_F'Range loop
         Temp_F (I).Valid := False;
      end loop;

      while Pos <= Payload'Last loop
         declare
            L_Start : constant Integer := Pos;
            L_End   : Integer;
         begin
            while Pos <= Payload'Last and then Payload (Pos) /= ASCII.LF loop
               Pos := Pos + 1;
            end loop;
            L_End := Pos - 1;
            if Pos <= Payload'Last then
               Pos := Pos + 1;
            end if;
            declare
               Line : constant String := Trim (Payload (L_Start .. L_End));
               P    : Integer := Line'First;
               F1, L1 : Integer;
               Ok   : Boolean;
            begin
               Split_Pipe_Field (Line, P, F1, L1, Ok);
               if Ok and then L1 >= F1 then
                  declare
                     Tag : constant String := Line (F1 .. L1);
                  begin
                     if Tag = "WEATHER_CITY" then
                        declare
                           F2, L2, F3, L3, F4, L4, F5, L5 : Integer;
                           O2, O3, O4, O5 : Boolean;
                        begin
                           Split_Pipe_Field (Line, P, F2, L2, O2);
                           Split_Pipe_Field (Line, P, F3, L3, O3);
                           Split_Pipe_Field (Line, P, F4, L4, O4);
                           Split_Pipe_Field (Line, P, F5, L5, O5);
                           if O2 and then L2 >= F2 then
                              Copy_Bounded (S.City_Name, S.City_Len, Line (F2 .. L2));
                           end if;
                           if O3 and then L3 - F3 + 1 = 4 then
                              S.ICAO := Line (F3 .. L3);
                           end if;
                           if O4 and then L4 >= F4 then
                              Copy_Bounded (S.Flight_Cat, S.Flight_Cat_Len, Line (F4 .. L4));
                           end if;
                           if O5 and then L5 >= F5 then
                              S.Use_Metric := (Line (F5 .. L5) = "metric");
                           end if;
                        end;
                     elsif Tag = "DAY" and then Days_Got < Max_Forecast then
                        declare
                           FD, LD, FW, LW, FC, LC, FL, LL, FH, LH, FP, LP, FWN, LWN, FDG, LDG : Integer;
                           OD, OW, OC, OL, OH, OP, OWN, ODG : Boolean;
                           Dt : CG.Calendar_Date;
                           D_Ok, N_Ok : Boolean;
                           V  : Integer;
                           DW : Day_Weather;
                        begin
                           Split_Pipe_Field (Line, P, FD, LD, OD);
                           Split_Pipe_Field (Line, P, FW, LW, OW);
                           Split_Pipe_Field (Line, P, FC, LC, OC);
                           Split_Pipe_Field (Line, P, FL, LL, OL);
                           Split_Pipe_Field (Line, P, FH, LH, OH);
                           Split_Pipe_Field (Line, P, FP, LP, OP);
                           Split_Pipe_Field (Line, P, FWN, LWN, OWN);
                           Split_Pipe_Field (Line, P, FDG, LDG, ODG);
                           if OD and then LD >= FD then
                              CG.Parse_ISO (Line (FD .. LD), Dt, D_Ok);
                              if D_Ok then
                                 DW.Valid := True;
                                 DW.Date := Dt;
                                 if OW then
                                    Parse_Int (Line (FW .. LW), V, N_Ok);
                                    if N_Ok and then V >= 0 then
                                       DW.WMO_Code := V;
                                       DW.Icon := WMO_To_Icon (V);
                                    end if;
                                 end if;
                                 if OC and then LC >= FC then
                                    Copy_Bounded (DW.Cond, DW.Cond_Len, Line (FC .. LC));
                                 end if;
                                 if OL then
                                    Parse_Int (Line (FL .. LL), V, N_Ok);
                                    if N_Ok then DW.Low_C10 := V; end if;
                                 end if;
                                 if OH then
                                    Parse_Int (Line (FH .. LH), V, N_Ok);
                                    if N_Ok then DW.High_C10 := V; end if;
                                 end if;
                                 if OP then
                                    Parse_Int (Line (FP .. LP), V, N_Ok);
                                    if N_Ok and then V >= 0 then DW.Precip_Pct := V; end if;
                                 end if;
                                 if OWN then
                                    Parse_Int (Line (FWN .. LWN), V, N_Ok);
                                    if N_Ok and then V >= 0 then DW.Wind_Kph10 := V; end if;
                                 end if;
                                 if ODG then
                                    Parse_Int (Line (FDG .. LDG), V, N_Ok);
                                    if N_Ok and then V >= 0 then DW.Wind_Deg := V mod 360; end if;
                                 end if;
                                 Days_Got := Days_Got + 1;
                                 Temp_F (Days_Got) := DW;
                              end if;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
         end;
      end loop;

      if Days_Got > 0 then
         S.Forecast := Temp_F;
         S.Forecast_Count := Days_Got;
         S.Weather_Synced := True;
         S.Revision := S.Revision + 1;
         Count := Days_Got;
      end if;
   end Ingest_Weather_Forecast;

   ---------------------------------------------------------------------------
   --  Live IPC Feed 2: notes.app com.cubit-os.notes.todos (typed CCL records)
   ---------------------------------------------------------------------------
   procedure Parse_Friendly_Due
     (Text  : String;
      Today : CG.Calendar_Date;
      D     : out CG.Calendar_Date;
      Has_D : out Boolean)
   is
      P : constant Natural_Due_Dates.Parsed_Due :=
        Natural_Due_Dates.Parse (Text, Today.Year, Today.Month, Today.Day);
   begin
      if P.Valid then
         D := (Year => P.Year, Month => P.Month, Day => P.Day);
         Has_D := True;
      else
         D := Today;
         Has_D := False;
      end if;
   end Parse_Friendly_Due;

   procedure Read_CCL_Quoted
     (Src   : String;
      From  : Integer;
      Key   : String;
      Dst   : out String;
      Len   : out Natural)
   is
      Pat : constant String := Key & " => """;
   begin
      Dst := [others => ' '];
      Len := 0;
      if From > Src'Last or else Pat'Length > Src'Last - From + 1 then
         return;
      end if;
      for I in From .. Src'Last - Pat'Length + 1 loop
         if Src (I .. I + Pat'Length - 1) = Pat then
            declare
               P : Integer := I + Pat'Length;
            begin
               while P <= Src'Last and then Src (P) /= '"' loop
                  if Src (P) = '\' and then P < Src'Last then
                     P := P + 1;
                  end if;
                  if Len < Dst'Length then
                     Len := Len + 1;
                     Dst (Dst'First + Len - 1) := Src (P);
                  end if;
                  P := P + 1;
               end loop;
               return;
            end;
         end if;
      end loop;
   end Read_CCL_Quoted;

   procedure Read_CCL_Token
     (Src  : String;
      From : Integer;
      Key  : String;
      Dst  : out String;
      Len  : out Natural)
   is
      Pat : constant String := Key & " => ";
   begin
      Dst := [others => ' '];
      Len := 0;
      if From > Src'Last or else Pat'Length > Src'Last - From + 1 then
         return;
      end if;
      for I in From .. Src'Last - Pat'Length + 1 loop
         if Src (I .. I + Pat'Length - 1) = Pat then
            declare
               P : Integer := I + Pat'Length;
            begin
               while P <= Src'Last and then Src (P) /= ' ' and then Src (P) /= ')' loop
                  if Len < Dst'Length then
                     Len := Len + 1;
                     Dst (Dst'First + Len - 1) := Src (P);
                  end if;
                  P := P + 1;
               end loop;
               return;
            end;
         end if;
      end loop;
   end Read_CCL_Token;

   procedure Ingest_Notes_Todos
     (S       : in out Calendar_State;
      Payload : String;
      Count   : out Natural)
   is
      Pos      : Integer := Payload'First;
      Got      : Natural := 0;
      New_List : Todo_Array;
      Marker   : constant String := "(Todo ";
   begin
      Count := 0;
      for I in New_List'Range loop
         New_List (I).Active := False;
      end loop;

      while Pos <= Payload'Last - Marker'Length + 1 and then Got < Max_Todos loop
         if Payload (Pos .. Pos + Marker'Length - 1) = Marker then
            --  Find matching ')' outside quoted strings.
            declare
               In_Q : Boolean := False;
               End_P : Integer := Pos + Marker'Length;
            begin
               while End_P <= Payload'Last loop
                  if Payload (End_P) = '\' and then In_Q and then End_P < Payload'Last then
                     End_P := End_P + 2;
                  elsif Payload (End_P) = '"' then
                     In_Q := not In_Q;
                     End_P := End_P + 1;
                  elsif Payload (End_P) = ')' and then not In_Q then
                     exit;
                  else
                     End_P := End_P + 1;
                  end if;
               end loop;

               declare
                  Rec   : constant String := Payload (Pos .. Integer'Min (End_P, Payload'Last));
                  Tok   : String (1 .. 16);
                  T_Len : Natural;
                  Due_S : String (1 .. 32);
                  D_Len : Natural;
                  TD    : Synced_Todo;
                  V     : Integer;
                  Ok    : Boolean;
               begin
                  TD.Active := True;
                  Read_CCL_Token (Rec, Rec'First, "index", Tok, T_Len);
                  Parse_Int (Tok (1 .. T_Len), V, Ok);
                  if Ok and then V > 0 then TD.Note_Index := V; end if;

                  Read_CCL_Token (Rec, Rec'First, "note_id", Tok, T_Len);
                  Parse_Int (Tok (1 .. T_Len), V, Ok);
                  if Ok and then V > 0 then TD.Note_Id := V; end if;

                  Read_CCL_Token (Rec, Rec'First, "done", Tok, T_Len);
                  TD.Checked := (Tok (1 .. T_Len) = "true");

                  Read_CCL_Quoted (Rec, Rec'First, "text", TD.Text, TD.Text_Len);
                  Read_CCL_Quoted (Rec, Rec'First, "source", TD.Source, TD.Source_Len);
                  Read_CCL_Quoted (Rec, Rec'First, "due", Due_S, D_Len);
                  Parse_Friendly_Due (Due_S (1 .. D_Len), S.Today, TD.Due_Date, TD.Has_Due);

                  if TD.Text_Len > 0 then
                     Got := Got + 1;
                     New_List (Got) := TD;
                  end if;
               end;
               Pos := End_P + 1;
            end;
         else
            Pos := Pos + 1;
         end if;
      end loop;

      if Got > 0 then
         S.Todos := New_List;
         S.Todo_Count := Got;
         S.Notes_Synced := True;
         Recount_Open_Todos (S);
         S.Revision := S.Revision + 1;
         Count := Got;
      end if;
   end Ingest_Notes_Todos;

   ---------------------------------------------------------------------------
   --  RFC 5545 (.ics) Importer & Exporter
   ---------------------------------------------------------------------------
   procedure Parse_ICS_DateTime
     (Val     : String;
      D       : out CG.Calendar_Date;
      Minutes : out Natural;
      All_Day : out Boolean;
      OK      : out Boolean)
   is
      T : constant String := Trim (Val);
      function Dig (C : Character) return Natural is (Character'Pos (C) - Character'Pos ('0'));
      Y, M, Dy, HH, MM : Natural;
   begin
      D := (2026, 12, 16);
      Minutes := 540;
      All_Day := True;
      OK := False;
      if T'Length < 8 then
         return;
      end if;
      for K in 0 .. 7 loop
         if T (T'First + K) not in '0' .. '9' then
            return;
         end if;
      end loop;
      Y := Dig (T (T'First)) * 1000 + Dig (T (T'First + 1)) * 100
         + Dig (T (T'First + 2)) * 10 + Dig (T (T'First + 3));
      M := Dig (T (T'First + 4)) * 10 + Dig (T (T'First + 5));
      Dy := Dig (T (T'First + 6)) * 10 + Dig (T (T'First + 7));
      if Y not in CG.Year_Number or else M not in CG.Month_Number
        or else Dy < 1 or else Dy > CG.Days_In_Month (Y, M)
      then
         return;
      end if;
      D := (Y, M, Dy);
      OK := True;
      if T'Length >= 13 and then T (T'First + 8) = 'T'
        and then T (T'First + 9) in '0' .. '9' and then T (T'First + 10) in '0' .. '9'
        and then T (T'First + 11) in '0' .. '9' and then T (T'First + 12) in '0' .. '9'
      then
         HH := Dig (T (T'First + 9)) * 10 + Dig (T (T'First + 10));
         MM := Dig (T (T'First + 11)) * 10 + Dig (T (T'First + 12));
         if HH <= 23 and then MM <= 59 then
            Minutes := HH * 60 + MM;
            All_Day := False;
         end if;
      end if;
   end Parse_ICS_DateTime;

   procedure Import_ICS
     (S        : in out Calendar_State;
      ICS_Text : String;
      Imported : out Natural)
   is
      Pos      : Integer := ICS_Text'First;
      In_Ev    : Boolean := False;
      Ev_Date  : CG.Calendar_Date := S.Today;
      Has_Dt   : Boolean := False;
      Start_M  : Natural := 540;
      End_M    : Natural := 600;
      All_D    : Boolean := True;
      Cat      : Event_Category := Cat_Personal;
      Recur    : Recurrence_Kind := Recur_None;
      Title_B  : String (1 .. Max_Title_Len) := [others => ' '];
      Title_L  : Natural := 0;
      Loc_B    : String (1 .. Max_Loc_Len) := [others => ' '];
      Loc_L    : Natural := 0;
      Created  : Natural;
   begin
      Imported := 0;
      while Pos <= ICS_Text'Last loop
         declare
            L_Start : constant Integer := Pos;
            L_End   : Integer;
         begin
            while Pos <= ICS_Text'Last and then ICS_Text (Pos) /= ASCII.LF loop
               Pos := Pos + 1;
            end loop;
            L_End := Pos - 1;
            if Pos <= ICS_Text'Last then
               Pos := Pos + 1;
            end if;
            declare
               Line : constant String := Trim (ICS_Text (L_Start .. L_End));
            begin
               if Line = "BEGIN:VEVENT" then
                  In_Ev := True;
                  Has_Dt := False;
                  Start_M := 540;
                  End_M := 600;
                  All_D := True;
                  Cat := Cat_Personal;
                  Recur := Recur_None;
                  Title_L := 0;
                  Loc_L := 0;
               elsif Line = "END:VEVENT" and then In_Ev then
                  if Has_Dt and then Title_L > 0 then
                     Add_Event (S, Ev_Date, Title_B (1 .. Title_L), Start_M, End_M, All_D,
                                Cat, Loc_B (1 .. Loc_L), Recur, 15, Created);
                     if Created > 0 then
                        Imported := Imported + 1;
                     end if;
                  end if;
                  In_Ev := False;
               elsif In_Ev then
                  declare
                     Colon : Natural := 0;
                  begin
                     for I in Line'Range loop
                        if Line (I) = ':' then
                           Colon := I;
                           exit;
                        end if;
                     end loop;
                     if Colon > Line'First and then Colon < Line'Last then
                        declare
                           Key_Full : constant String := Line (Line'First .. Colon - 1);
                           Val_Str  : constant String := Line (Colon + 1 .. Line'Last);
                           D_Tmp    : CG.Calendar_Date;
                           M_Tmp    : Natural;
                           AD_Tmp, Ok : Boolean;
                        begin
                           if Key_Full = "SUMMARY" then
                              Copy_Bounded (Title_B, Title_L, Val_Str);
                           elsif Key_Full = "LOCATION" then
                              Copy_Bounded (Loc_B, Loc_L, Val_Str);
                           elsif Key_Full = "DTSTART"
                             or else (Key_Full'Length >= 8 and then Key_Full (Key_Full'First .. Key_Full'First + 7) = "DTSTART;")
                           then
                              Parse_ICS_DateTime (Val_Str, D_Tmp, M_Tmp, AD_Tmp, Ok);
                              if Ok then
                                 Ev_Date := D_Tmp;
                                 Start_M := M_Tmp;
                                 End_M := Natural'Min (1440, M_Tmp + 60);
                                 All_D := AD_Tmp;
                                 Has_Dt := True;
                              end if;
                           elsif Key_Full = "DTEND"
                             or else (Key_Full'Length >= 6 and then Key_Full (Key_Full'First .. Key_Full'First + 5) = "DTEND;")
                           then
                              Parse_ICS_DateTime (Val_Str, D_Tmp, M_Tmp, AD_Tmp, Ok);
                              if Ok and then not AD_Tmp then
                                 End_M := M_Tmp;
                              end if;
                           elsif Key_Full = "CATEGORIES" then
                              declare
                                 CL : constant String := To_Lower (Val_Str);
                              begin
                                 if CL = "work" then Cat := Cat_Work;
                                 elsif CL = "holiday" then Cat := Cat_Holiday;
                                 elsif CL = "meal" or else CL = "errand" then Cat := Cat_Meal_Errand;
                                 else Cat := Cat_Personal;
                                 end if;
                              end;
                           elsif Key_Full = "RRULE" then
                              declare
                                 RL : constant String := To_Lower (Val_Str);
                              begin
                                 if RL'Length >= 10 then
                                    if RL = "freq=daily" or else (RL'Length >= 10 and then RL (RL'First .. RL'First + 9) = "freq=daily") then
                                       Recur := Recur_Daily;
                                    elsif RL'Length >= 11 and then RL (RL'First .. RL'First + 10) = "freq=weekly" then
                                       Recur := Recur_Weekly;
                                    elsif RL'Length >= 12 and then RL (RL'First .. RL'First + 11) = "freq=monthly" then
                                       Recur := Recur_Monthly;
                                    elsif RL'Length >= 11 and then RL (RL'First .. RL'First + 10) = "freq=yearly" then
                                       Recur := Recur_Yearly;
                                    end if;
                                 end if;
                              end;
                           end if;
                        end;
                     end if;
                  end;
               end if;
            end;
         end;
      end loop;
   end Import_ICS;

   procedure Export_ICS
     (S      : Calendar_State;
      Buffer : out String;
      Length : out Natural)
   is
      CRLF : constant String := ASCII.CR & ASCII.LF;
      function ICS_Date (D : CG.Calendar_Date) return String is
         Y : constant String := CG.Year_Number'Image (D.Year);
      begin
         return Y (Y'First + 1 .. Y'Last) & Two_Dig (D.Month) & Two_Dig (D.Day);
      end ICS_Date;
   begin
      Buffer := [others => ' '];
      Length := 0;
      Append (Buffer, Length, "BEGIN:VCALENDAR" & CRLF);
      Append (Buffer, Length, "VERSION:2.0" & CRLF);
      Append (Buffer, Length, "PRODID:-//CuBit OS//Calendar 1.0//EN" & CRLF);
      for I in 1 .. Max_Events loop
         if S.Events (I).Active then
            declare
               E : Calendar_Event renames S.Events (I);
            begin
               Append (Buffer, Length, "BEGIN:VEVENT" & CRLF);
               Append (Buffer, Length, "UID:cubit-cal-" & Int_Img (E.Id) & "@cubit.local" & CRLF);
               Append (Buffer, Length, "SUMMARY:" & E.Title (1 .. E.Title_Len) & CRLF);
               if E.All_Day then
                  Append (Buffer, Length, "DTSTART;VALUE=DATE:" & ICS_Date (E.Date) & CRLF);
               else
                  Append (Buffer, Length, "DTSTART:" & ICS_Date (E.Date) & "T"
                          & Two_Dig (E.Start_Min / 60) & Two_Dig (E.Start_Min mod 60) & "00" & CRLF);
                  Append (Buffer, Length, "DTEND:" & ICS_Date (E.Date) & "T"
                          & Two_Dig (E.End_Min / 60) & Two_Dig (E.End_Min mod 60) & "00" & CRLF);
               end if;
               if E.Loc_Len > 0 then
                  Append (Buffer, Length, "LOCATION:" & E.Location (1 .. E.Loc_Len) & CRLF);
               end if;
               Append (Buffer, Length, "CATEGORIES:" & Category_Label (E.Category) & CRLF);
               case E.Recurrence is
                  when Recur_None    => null;
                  when Recur_Daily   => Append (Buffer, Length, "RRULE:FREQ=DAILY" & CRLF);
                  when Recur_Weekly  => Append (Buffer, Length, "RRULE:FREQ=WEEKLY" & CRLF);
                  when Recur_Monthly => Append (Buffer, Length, "RRULE:FREQ=MONTHLY" & CRLF);
                  when Recur_Yearly  => Append (Buffer, Length, "RRULE:FREQ=YEARLY" & CRLF);
               end case;
               Append (Buffer, Length, "END:VEVENT" & CRLF);
            end;
         end if;
      end loop;
      Append (Buffer, Length, "END:VCALENDAR" & CRLF);
   end Export_ICS;

   ---------------------------------------------------------------------------
   --  Home Locale & User-Selectable Public Holidays (independent of travel)
   ---------------------------------------------------------------------------
   function Holiday_Region_From_Locale (Locale_Tag : String) return Holiday_Region is
   begin
      if Locale_Tag = "en-US" or else Locale_Tag = "en_US" or else Locale_Tag'Length = 0 then
         return Region_US;
      elsif Locale_Tag = "en-CA" or else Locale_Tag = "fr-CA" then
         return Region_CA;
      elsif Locale_Tag = "en-GB" or else Locale_Tag = "en_GB" then
         return Region_UK;
      elsif Locale_Tag = "ja-JP" or else Locale_Tag = "ja_JP" then
         return Region_JP;
      else
         return Region_Intl;
      end if;
   end Holiday_Region_From_Locale;

   function Effective_Holiday_Region (S : Calendar_State) return Holiday_Region is
   begin
      case S.Holiday_Setting is
         when Pref_Auto => return S.Home_Locale_Region;
         when Pref_US   => return Region_US;
         when Pref_CA   => return Region_CA;
         when Pref_UK   => return Region_UK;
         when Pref_JP   => return Region_JP;
         when Pref_Intl => return Region_Intl;
         when Pref_None => return Region_None;
      end case;
   end Effective_Holiday_Region;

   function Parse_Holiday_Pref (Text : String) return Holiday_Pref is
   begin
      if Text = "US" or else Text = "us" then
         return Pref_US;
      elsif Text = "CA" or else Text = "ca" then
         return Pref_CA;
      elsif Text = "UK" or else Text = "uk" or else Text = "GB" then
         return Pref_UK;
      elsif Text = "JP" or else Text = "jp" then
         return Pref_JP;
      elsif Text = "INTL" or else Text = "intl" or else Text = "EU" then
         return Pref_Intl;
      elsif Text = "none" or else Text = "off" or else Text = "NONE" then
         return Pref_None;
      else
         return Pref_Auto;
      end if;
   end Parse_Holiday_Pref;

   function Format_Holiday_Pref (Pref : Holiday_Pref) return String is
   begin
      case Pref is
         when Pref_Auto => return "auto";
         when Pref_US   => return "US";
         when Pref_CA   => return "CA";
         when Pref_UK   => return "UK";
         when Pref_JP   => return "JP";
         when Pref_Intl => return "INTL";
         when Pref_None => return "none";
      end case;
   end Format_Holiday_Pref;

   procedure Apply_Home_Locale
     (S          : in out Calendar_State;
      Locale_Tag : String;
      Changed    : out Boolean)
   is
      New_Home : constant Holiday_Region := Holiday_Region_From_Locale (Locale_Tag);
      Eff      : Holiday_Region;
   begin
      Changed := False;
      if New_Home /= S.Home_Locale_Region then
         S.Home_Locale_Region := New_Home;
         Eff := Effective_Holiday_Region (S);
         if not S.Holidays_Loaded or else S.Holidays_Region /= Eff then
            Populate_Holidays (S, S.View_Year, Eff);
            S.Revision := S.Revision + 1;
            Changed := True;
         end if;
      end if;
   end Apply_Home_Locale;

   procedure Set_Holiday_Pref
     (S       : in out Calendar_State;
      Pref    : Holiday_Pref;
      Changed : out Boolean)
   is
      Eff : Holiday_Region;
   begin
      Changed := False;
      if Pref /= S.Holiday_Setting then
         S.Holiday_Setting := Pref;
         Eff := Effective_Holiday_Region (S);
         if not S.Holidays_Loaded or else S.Holidays_Region /= Eff then
            Populate_Holidays (S, S.View_Year, Eff);
         end if;
         S.Revision := S.Revision + 1;
         Changed := True;
      end if;
   end Set_Holiday_Pref;

   function Nth_Weekday
     (Year        : CG.Year_Number;
      Month       : CG.Month_Number;
      Target_Wday : CG.Weekday;
      Nth         : Positive) return CG.Calendar_Date
   is
      First_W : constant CG.Weekday := CG.Weekday_Of ((Year, Month, 1));
      Delta_D : constant Natural := (Natural (Target_Wday) + 7 - Natural (First_W)) mod 7;
      Day_Val : constant Positive := 1 + Delta_D + (Nth - 1) * 7;
   begin
      return (Year, Month, CG.Day_Number'Min (Day_Val, CG.Days_In_Month (Year, Month)));
   end Nth_Weekday;

   function Last_Weekday
     (Year        : CG.Year_Number;
      Month       : CG.Month_Number;
      Target_Wday : CG.Weekday) return CG.Calendar_Date
   is
      Last_D  : constant CG.Day_Number := CG.Days_In_Month (Year, Month);
      Last_W  : constant CG.Weekday := CG.Weekday_Of ((Year, Month, Last_D));
      Back_D  : constant Natural := (Natural (Last_W) + 7 - Natural (Target_Wday)) mod 7;
   begin
      return (Year, Month, Last_D - Back_D);
   end Last_Weekday;

   procedure Populate_Holidays
     (S      : in out Calendar_State;
      Year   : CG.Year_Number;
      Region : Holiday_Region)
   is
      Id : Natural;

      procedure Put_Holiday (D : CG.Calendar_Date; Name : String; Loc : String) is
      begin
         Add_Event (S, D, Name, 0, 1440, True, Cat_Holiday, Loc, Recur_None, 0, Id);
      end Put_Holiday;
   begin
      --  Remove previously auto-populated holidays while preserving all user events.
      for I in 1 .. Max_Events loop
         if S.Events (I).Active and then S.Events (I).Category = Cat_Holiday then
            if S.Selected_Ev_Id = S.Events (I).Id then
               S.Selected_Ev_Id := 0;
            end if;
            S.Events (I).Active := False;
            if S.Event_Count > 0 then
               S.Event_Count := S.Event_Count - 1;
            end if;
         end if;
      end loop;

      case Region is
         when Region_US =>
            Put_Holiday ((Year, 1, 1),                      "New Year's Day",            "United States");
            Put_Holiday (Nth_Weekday (Year, 1, 1, 3),       "Martin Luther King Jr. Day","United States");
            Put_Holiday (Nth_Weekday (Year, 2, 1, 3),       "Presidents' Day",           "United States");
            Put_Holiday (Last_Weekday (Year, 5, 1),         "Memorial Day",              "United States");
            Put_Holiday ((Year, 6, 19),                     "Juneteenth",                "United States");
            Put_Holiday ((Year, 7, 4),                      "Independence Day",          "United States");
            Put_Holiday (Nth_Weekday (Year, 9, 1, 1),       "Labor Day",                 "United States");
            Put_Holiday (Nth_Weekday (Year, 10, 1, 2),      "Indigenous Peoples' Day",   "United States");
            Put_Holiday ((Year, 11, 11),                    "Veterans Day",              "United States");
            Put_Holiday (Nth_Weekday (Year, 11, 4, 4),      "Thanksgiving Day",          "United States");
            Put_Holiday ((Year, 12, 25),                    "Christmas Day",             "United States");

         when Region_CA =>
            Put_Holiday ((Year, 1, 1),                      "New Year's Day",            "Canada");
            Put_Holiday (Nth_Weekday (Year, 2, 1, 3),       "Family Day",                "Canada");
            declare
               --  Victoria Day: Monday preceding May 25.
               May24_W : constant CG.Weekday := CG.Weekday_Of ((Year, 5, 24));
               Back_D  : constant Natural := (Natural (May24_W) + 7 - 1) mod 7;
            begin
               Put_Holiday ((Year, 5, 24 - Back_D),         "Victoria Day",              "Canada");
            end;
            Put_Holiday ((Year, 7, 1),                      "Canada Day",                "Canada");
            Put_Holiday (Nth_Weekday (Year, 9, 1, 1),       "Labour Day",                "Canada");
            Put_Holiday ((Year, 9, 30),                     "Truth & Reconciliation",    "Canada");
            Put_Holiday (Nth_Weekday (Year, 10, 1, 2),      "Thanksgiving",              "Canada");
            Put_Holiday ((Year, 11, 11),                    "Remembrance Day",           "Canada");
            Put_Holiday ((Year, 12, 25),                    "Christmas Day",             "Canada");
            Put_Holiday ((Year, 12, 26),                    "Boxing Day",                "Canada");

         when Region_UK =>
            Put_Holiday ((Year, 1, 1),                      "New Year's Day",            "United Kingdom");
            Put_Holiday (Nth_Weekday (Year, 5, 1, 1),       "Early May Bank Holiday",    "United Kingdom");
            Put_Holiday (Last_Weekday (Year, 5, 1),         "Spring Bank Holiday",       "United Kingdom");
            Put_Holiday (Last_Weekday (Year, 8, 1),         "Summer Bank Holiday",       "United Kingdom");
            Put_Holiday ((Year, 12, 25),                    "Christmas Day",             "United Kingdom");
            Put_Holiday ((Year, 12, 26),                    "Boxing Day",                "United Kingdom");

         when Region_JP =>
            Put_Holiday ((Year, 1, 1),                      "New Year's Day",            "Japan");
            Put_Holiday (Nth_Weekday (Year, 1, 1, 2),       "Coming of Age Day",         "Japan");
            Put_Holiday ((Year, 2, 11),                     "National Foundation Day",   "Japan");
            Put_Holiday ((Year, 2, 23),                     "Emperor's Birthday",        "Japan");
            Put_Holiday ((Year, 4, 29),                     "Showa Day",                 "Japan");
            Put_Holiday ((Year, 5, 3),                      "Constitution Day",          "Japan");
            Put_Holiday ((Year, 5, 4),                      "Greenery Day",              "Japan");
            Put_Holiday ((Year, 5, 5),                      "Children's Day",            "Japan");
            Put_Holiday (Nth_Weekday (Year, 7, 1, 3),       "Marine Day",                "Japan");
            Put_Holiday ((Year, 8, 11),                     "Mountain Day",              "Japan");
            Put_Holiday (Nth_Weekday (Year, 9, 1, 3),       "Respect for the Aged Day",  "Japan");
            Put_Holiday (Nth_Weekday (Year, 10, 1, 2),      "Sports Day",                "Japan");
            Put_Holiday ((Year, 11, 3),                     "Culture Day",               "Japan");
            Put_Holiday ((Year, 11, 23),                    "Labor Thanksgiving Day",    "Japan");

         when Region_Intl =>
            Put_Holiday ((Year, 1, 1),                      "New Year's Day",            "Public Holiday");
            Put_Holiday ((Year, 5, 1),                      "International Workers' Day","Public Holiday");
            Put_Holiday ((Year, 12, 25),                    "Christmas Day",             "Public Holiday");
            Put_Holiday ((Year, 12, 26),                    "Boxing / St. Stephen's Day","Public Holiday");

         when Region_None =>
            null;
      end case;

      S.Holidays_Region := Region;
      S.Holidays_Year := Year;
      S.Holidays_Loaded := True;
      pragma Unreferenced (Id);
   end Populate_Holidays;

   ---------------------------------------------------------------------------
   --  Default Clean Initialization (major holidays only; optional test seed)
   ---------------------------------------------------------------------------
   procedure Init_Default (S : out Calendar_State; Seed_Examples : Boolean := False) is
      Id  : Natural;
      Cnt : Natural;
      LF  : constant Character := ASCII.LF;
   begin
      S.Today := (2026, 12, 16);
      S.Selected_Date := (2026, 12, 16);
      S.View_Year := 2026;
      S.View_Month := 12;
      S.Mode := Mode_Month;
      for I in 1 .. Max_Events loop
         S.Events (I).Active := False;
      end loop;
      S.Event_Count := 0;
      S.Next_Event_Id := 1;
      S.Selected_Ev_Id := 0;
      for I in 1 .. Max_Todos loop
         S.Todos (I).Active := False;
      end loop;
      S.Todo_Count := 0;
      S.Open_Todos := 0;
      S.Notes_Synced := False;
      Copy_Bounded (S.City_Name, S.City_Len, "Denver, CO");
      S.ICAO := "KDEN";
      Copy_Bounded (S.Flight_Cat, S.Flight_Cat_Len, "VFR");
      S.Use_Metric := False;
      for I in 1 .. Max_Forecast loop
         S.Forecast (I).Valid := False;
      end loop;
      S.Forecast_Count := 0;
      S.Weather_Synced := False;
      S.Home_Locale_Region := Region_US;
      S.Holiday_Setting := Pref_Auto;
      S.Holidays_Region := Region_US;
      S.Holidays_Year := S.View_Year;
      S.Holidays_Loaded := False;
      S.Last_Toggled_Todo_Idx := 0;
      S.Revision := 1;

      --  Always populate location-appropriate major public holidays.
      Populate_Holidays (S, S.View_Year, S.Holidays_Region);

      if not Seed_Examples then
         return;
      end if;

      --  Optional demo/test fixture seed (hosted UI tests only).
      Add_Event (S, (2026, 12, 10), "Team Lunch",            720,  780, False, Cat_Work,        "Downtown Bistro", Recur_None, 15, Id);
      Add_Event (S, (2026, 12, 16), "Design Review",         600,  660, False, Cat_Work,        "Room B",          Recur_None, 15, Id);
      Add_Event (S, (2026, 12, 16), "Dentist Appt",          930,  975, False, Cat_Personal,    "Pearl St Dental", Recur_None, 30, Id);
      Add_Event (S, (2026, 12, 17), "Kernel Sync",           660,  720, False, Cat_Work,        "CCL Audio Room",  Recur_Weekly, 10, Id);
      Add_Event (S, (2026, 12, 18), "Dinner w/ Alex",       1080, 1170, False, Cat_Personal,    "LoHi Kitchen",    Recur_None, 30, Id);
      Add_Event (S, (2026, 12, 19), "Ski Trip",              570,  960, False, Cat_Personal,    "Loveland Pass",   Recur_None, 60, Id);
      Add_Event (S, (2026, 12, 20), "Meal Prep & Groceries", 630,  750, False, Cat_Meal_Errand, "Home / Market",   Recur_None, 15, Id);
      Add_Event (S, (2026, 12, 21), "Sprint Planning",       840,  900, False, Cat_Work,        "Main Conf",       Recur_None, 15, Id);

      --  Seed live wire-format weather snapshot (same schema as weather.app).
      Ingest_Weather_Forecast
        (S,
         "WEATHER_CITY|Denver, CO|KDEN|VFR|imperial|89|2|Partly Cloudy" & LF
         & "DAY|2026-12-16|2|Partly Cloudy|-17|117|10|145|315" & LF
         & "DAY|2026-12-17|0|Sunny|-6|133|5|97|180" & LF
         & "DAY|2026-12-18|71|Light Snow|-61|22|65|225|0" & LF
         & "DAY|2026-12-19|1|Mostly Sunny|-78|56|0|113|270" & LF
         & "DAY|2026-12-20|1|Mostly Sunny|-33|94|10|129|225" & LF
         & "DAY|2026-12-21|2|Partly Cloudy|-11|106|20|161|270" & LF
         & "DAY|2026-12-22|61|Rain Showers|6|78|55|193|315" & LF,
         Cnt);

      --  Seed live wire-format Notes To-Dos snapshot (exact schema of notes.app).
      Ingest_Notes_Todos
        (S,
         "(Notes_Todos revision => 1 open => 4 items => ["
         & "(Todo index => 1 note_id => 1 done => false text => ""Review snapshot schedule"" due => ""2026-12-16"" source => ""Welcome"") "
         & "(Todo index => 2 note_id => 1 done => true text => ""Explore CuBit trust zones"" due => ""2026-12-16"" source => ""Welcome"") "
         & "(Todo index => 3 note_id => 1 done => false text => ""Organize winter travel"" due => ""2026-12-17"" source => ""Welcome"") "
         & "(Todo index => 4 note_id => 2 done => false text => ""Confirm dental appointment"" due => ""2026-12-18"" source => ""Personal"") "
         & "(Todo index => 5 note_id => 3 done => false text => ""Pick up fresh espresso beans"" due => ""2026-12-22"" source => ""Grocery List"")"
         & "])",
         Cnt);
      pragma Unreferenced (Id, Cnt);
   end Init_Default;

   procedure Apply_System_Location
     (S       : in out Calendar_State;
      Loc     : CuBit.Location.Location_Record;
      Changed : out Boolean)
   is
      New_Name : constant String := CuBit.Location.Name_Text (Loc);
      Old_Name : constant String := S.City_Name (1 .. S.City_Len);
   begin
      --  Current travel location updates weather/city header only;
      --  holidays follow Home Locale (system.locale) or calendar-app.holidays.
      Changed := False;
      if not Loc.Valid or else New_Name'Length = 0 then
         return;
      end if;
      if Old_Name /= New_Name or else S.ICAO /= Loc.ICAO then
         Copy_Bounded (S.City_Name, S.City_Len, New_Name);
         S.ICAO := Loc.ICAO;
         S.Weather_Synced := True;
         S.Revision := S.Revision + 1;
         Changed := True;
      end if;
   end Apply_System_Location;
end Calendar_Model;
