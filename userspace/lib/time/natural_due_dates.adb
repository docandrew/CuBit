------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Natural_Due_Dates is
   function To_Lower_Char (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z'
      then Character'Val (Character'Pos (Ch) + 32)
      else Ch);

   function Is_Digit (Ch : Character) return Boolean is
     (Ch in '0' .. '9');

   function Is_Space (Ch : Character) return Boolean is
     (Ch = ' ' or else Ch = ASCII.HT or else Ch = ',');

   function Clamp_DT
     (Y : Civil_Time.Year_Number;
      M : Civil_Time.Month_Number;
      D : Civil_Time.Day_Number) return Civil_Time.Date_Time
   is
      Max_D : constant Civil_Time.Day_Number := Civil_Time.Days (Y, M);
   begin
      return (Year   => Y,
              Month  => M,
              Day    => (if D <= Max_D then D else Max_D),
              Hour   => 12,
              Minute => 0,
              Second => 0);
   end Clamp_DT;

   procedure Add_Days
     (Y          : Civil_Time.Year_Number;
      M          : Civil_Time.Month_Number;
      D          : Civil_Time.Day_Number;
      Delta_Days : Integer;
      OY         : out Civil_Time.Year_Number;
      OM         : out Civil_Time.Month_Number;
      OD         : out Civil_Time.Day_Number)
   is
      Base   : constant Integer_64 := Integer_64 (Civil_Time.Seconds (Clamp_DT (Y, M, D)));
      Shift  : constant Integer_64 := Base + Integer_64 (Delta_Days) * 86_400;
      Clamped : constant Civil_Time.Timestamp :=
        (if Shift < Integer_64 (Civil_Time.Timestamp'First) then Civil_Time.Timestamp'First
         elsif Shift > Integer_64 (Civil_Time.Timestamp'Last) then Civil_Time.Timestamp'Last
         else Civil_Time.Timestamp (Shift));
      Res : constant Civil_Time.Date_Time := Civil_Time.Split (Clamped);
   begin
      OY := Res.Year;
      OM := Res.Month;
      OD := Res.Day;
   end Add_Days;

   function Weekday_Of
     (Y : Civil_Time.Year_Number;
      M : Civil_Time.Month_Number;
      D : Civil_Time.Day_Number) return Natural
   is
      Secs : constant Integer_64 := Integer_64 (Civil_Time.Seconds (Clamp_DT (Y, M, D)));
      Days : constant Integer_64 := Secs / 86_400;
   begin
      --  1970-01-01 was Thursday (4); 0=Sun, 1=Mon, ..., 6=Sat.
      return Natural ((Days + 4) mod 7);
   end Weekday_Of;

   function Parse_Month (Tok : String) return Natural is
   begin
      if Tok = "jan" or else Tok = "january" then return 1;
      elsif Tok = "feb" or else Tok = "february" then return 2;
      elsif Tok = "mar" or else Tok = "march" then return 3;
      elsif Tok = "apr" or else Tok = "april" then return 4;
      elsif Tok = "may" then return 5;
      elsif Tok = "jun" or else Tok = "june" then return 6;
      elsif Tok = "jul" or else Tok = "july" then return 7;
      elsif Tok = "aug" or else Tok = "august" then return 8;
      elsif Tok = "sep" or else Tok = "sept" or else Tok = "september" then return 9;
      elsif Tok = "oct" or else Tok = "october" then return 10;
      elsif Tok = "nov" or else Tok = "november" then return 11;
      elsif Tok = "dec" or else Tok = "december" then return 12;
      else return 0;
      end if;
   end Parse_Month;

   --  Returns 0..6 for Sun..Sat, or 7 if not a weekday.
   function Parse_Weekday (Tok : String) return Natural is
   begin
      if Tok = "sun" or else Tok = "sunday" then return 0;
      elsif Tok = "mon" or else Tok = "monday" then return 1;
      elsif Tok = "tue" or else Tok = "tues" or else Tok = "tuesday" then return 2;
      elsif Tok = "wed" or else Tok = "weds" or else Tok = "wednesday" then return 3;
      elsif Tok = "thu" or else Tok = "thur" or else Tok = "thurs" or else Tok = "thursday" then return 4;
      elsif Tok = "fri" or else Tok = "friday" then return 5;
      elsif Tok = "sat" or else Tok = "saturday" then return 6;
      else return 7;
      end if;
   end Parse_Weekday;

   --  Parse positive integer with optional English ordinal suffix (1st, 2nd, 3rd, 23rd).
   procedure Parse_Day_Or_Num (Tok : String; Val : out Natural; OK : out Boolean) is
      Last : Natural := Tok'Last;
      Acc  : Natural := 0;
   begin
      Val := 0;
      OK := False;
      if Tok'Length = 0 then
         return;
      end if;
      if Tok'Length >= 3 then
         declare
            Tail : constant String := Tok (Tok'Last - 1 .. Tok'Last);
         begin
            if Tail = "st" or else Tail = "nd" or else Tail = "rd" or else Tail = "th" then
               Last := Tok'Last - 2;
            end if;
         end;
      end if;
      if Last < Tok'First or else Last - Tok'First + 1 > 4 then
         return;
      end if;
      for I in Tok'First .. Last loop
         if not Is_Digit (Tok (I)) then
            return;
         end if;
         Acc := Acc * 10 + (Character'Pos (Tok (I)) - Character'Pos ('0'));
      end loop;
      Val := Acc;
      OK := True;
   end Parse_Day_Or_Num;

   function Is_HHMM (Tok : String) return Boolean is
      H, Mn : Natural;
   begin
      if Tok'Length = 5 and then Tok (Tok'First + 2) = ':'
        and then Is_Digit (Tok (Tok'First)) and then Is_Digit (Tok (Tok'First + 1))
        and then Is_Digit (Tok (Tok'First + 3)) and then Is_Digit (Tok (Tok'First + 4))
      then
         H := (Character'Pos (Tok (Tok'First)) - Character'Pos ('0')) * 10
            + (Character'Pos (Tok (Tok'First + 1)) - Character'Pos ('0'));
         Mn := (Character'Pos (Tok (Tok'First + 3)) - Character'Pos ('0')) * 10
             + (Character'Pos (Tok (Tok'First + 4)) - Character'Pos ('0'));
         return H <= 23 and then Mn <= 59;
      elsif Tok'Length = 4 and then Tok (Tok'First + 1) = ':'
        and then Is_Digit (Tok (Tok'First))
        and then Is_Digit (Tok (Tok'First + 2)) and then Is_Digit (Tok (Tok'First + 3))
      then
         Mn := (Character'Pos (Tok (Tok'First + 2)) - Character'Pos ('0')) * 10
             + (Character'Pos (Tok (Tok'First + 3)) - Character'Pos ('0'));
         return Mn <= 59;
      end if;
      return False;
   end Is_HHMM;

   function Compare_YMD
     (Y1 : Civil_Time.Year_Number; M1 : Civil_Time.Month_Number; D1 : Civil_Time.Day_Number;
      Y2 : Civil_Time.Year_Number; M2 : Civil_Time.Month_Number; D2 : Civil_Time.Day_Number) return Integer
   is
   begin
      if Y1 /= Y2 then return (if Y1 < Y2 then -1 else 1); end if;
      if M1 /= M2 then return (if M1 < M2 then -1 else 1); end if;
      if D1 /= D2 then return (if D1 < D2 then -1 else 1); end if;
      return 0;
   end Compare_YMD;

   function Parse
     (Raw     : String;
      Today_Y : Civil_Time.Year_Number;
      Today_M : Civil_Time.Month_Number;
      Today_D : Civil_Time.Day_Number) return Parsed_Due
   is
      Res : Parsed_Due;
      --  Lowercase clean copy + split up to 6 whitespace/comma tokens.
      Max_Toks : constant := 6;
      type Tok_Rec is record
         Text : String (1 .. 16) := [others => ' '];
         Len  : Natural range 0 .. 16 := 0;
      end record;
      Toks  : array (1 .. Max_Toks) of Tok_Rec;
      Count : Natural range 0 .. Max_Toks := 0;

      function T (I : Positive) return String is
        (Toks (I).Text (1 .. Toks (I).Len));

      procedure Set_Date
        (Y : Natural; M : Natural; D : Natural; OK : out Boolean)
      is
      begin
         OK := False;
         if Y in Civil_Time.Year_Number and then M in Civil_Time.Month_Number
           and then D in Civil_Time.Day_Number
           and then D <= Civil_Time.Days (Y, M)
         then
            Res.Valid := True;
            Res.Year := Y;
            Res.Month := M;
            Res.Day := D;
            OK := True;
         end if;
      end Set_Date;

      procedure Resolve_Month_Day
        (M : Natural; D : Natural; Has_Year : Boolean; Y_In : Natural)
      is
         Y  : Natural;
         OK : Boolean := False;
      begin
         if M not in Civil_Time.Month_Number or else D not in Civil_Time.Day_Number then
            return;
         end if;
         if Has_Year then
            Y := (if Y_In < 100 then 2000 + Y_In else Y_In);
            Set_Date (Y, M, D, OK);
         else
            --  When year is omitted, choose Today_Y if on/after today, else next year.
            Y := Today_Y;
            if D <= Civil_Time.Days (Y, M) then
               if Compare_YMD (Y, M, D, Today_Y, Today_M, Today_D) < 0
                 and then Y < Civil_Time.Year_Number'Last
               then
                  Y := Y + 1;
               end if;
               Set_Date (Y, M, D, OK);
            elsif M = 2 and then D = 29 then
               --  Next leap year
               for Cand in Today_Y .. Civil_Time.Year_Number'Min (Today_Y + 8, Civil_Time.Year_Number'Last) loop
                  if Civil_Time.Leap (Cand) and then Compare_YMD (Cand, 2, 29, Today_Y, Today_M, Today_D) >= 0 then
                     Set_Date (Cand, 2, 29, OK);
                     exit;
                  end if;
               end loop;
            end if;
         end if;
      end Resolve_Month_Day;

      I : Integer := Raw'First;
   begin
      while I <= Raw'Last and then Count < Max_Toks loop
         while I <= Raw'Last and then Is_Space (Raw (I)) loop
            I := I + 1;
         end loop;
         exit when I > Raw'Last;
         Count := Count + 1;
         while I <= Raw'Last and then not Is_Space (Raw (I)) loop
            if Toks (Count).Len < Toks (Count).Text'Length then
               Toks (Count).Len := Toks (Count).Len + 1;
               Toks (Count).Text (Toks (Count).Len) := To_Lower_Char (Raw (I));
            end if;
            I := I + 1;
         end loop;
      end loop;

      if Count = 0 then
         return Res;
      end if;

      --  Extract optional trailing HH:MM time token.
      if Count >= 2 and then Is_HHMM (T (Count)) then
         declare
            TS : constant String := T (Count);
         begin
            if TS'Length = 4 then
               Res.Time_Str (1 .. 5) := "0" & TS;
               Res.Time_Len := 5;
            else
               Res.Time_Str (1 .. 5) := TS;
               Res.Time_Len := 5;
            end if;
            Count := Count - 1;
         end;
      end if;

      --  1. Single-token ISO YYYY-MM-DD or slash MM/DD[/YYYY]
      if Count = 1 then
         declare
            S  : constant String := T (1);
            OK : Boolean := False;
         begin
            if S'Length = 10 and then S (S'First + 4) = '-' and then S (S'First + 7) = '-' then
               declare
                  Y_V, M_V, D_V : Natural := 0;
                  OK1, OK2, OK3 : Boolean := False;
               begin
                  Parse_Day_Or_Num (S (S'First .. S'First + 3), Y_V, OK1);
                  Parse_Day_Or_Num (S (S'First + 5 .. S'First + 6), M_V, OK2);
                  Parse_Day_Or_Num (S (S'First + 8 .. S'First + 9), D_V, OK3);
                  if OK1 and then OK2 and then OK3 then
                     Set_Date (Y_V, M_V, D_V, OK);
                     if OK then
                        return Res;
                     end if;
                  end if;
               end;
            end if;

            --  Slash form: M/D or M/D/Y
            declare
               S1, S2 : Natural := 0;
            begin
               for K in S'Range loop
                  if S (K) = '/' then
                     if S1 = 0 then
                        S1 := K;
                     elsif S2 = 0 then
                        S2 := K;
                     end if;
                  end if;
               end loop;
               if S1 > S'First and then S1 < S'Last then
                  declare
                     M_V, D_V, Y_V : Natural := 0;
                     OK1, OK2, OK3 : Boolean := False;
                  begin
                     Parse_Day_Or_Num (S (S'First .. S1 - 1), M_V, OK1);
                     if S2 > S1 + 1 and then S2 < S'Last then
                        Parse_Day_Or_Num (S (S1 + 1 .. S2 - 1), D_V, OK2);
                        Parse_Day_Or_Num (S (S2 + 1 .. S'Last), Y_V, OK3);
                        if OK1 and then OK2 and then OK3 then
                           Resolve_Month_Day (M_V, D_V, True, Y_V);
                           if Res.Valid then
                              return Res;
                           end if;
                        end if;
                     elsif S2 = 0 then
                        Parse_Day_Or_Num (S (S1 + 1 .. S'Last), D_V, OK2);
                        if OK1 and then OK2 then
                           Resolve_Month_Day (M_V, D_V, False, 0);
                           if Res.Valid then
                              return Res;
                           end if;
                        end if;
                     end if;
                  end;
               end if;
            end;

            --  Relative keywords: today, tomorrow, yesterday, +Nd
            if S = "today" then
               Res.Valid := True;
               Res.Year := Today_Y; Res.Month := Today_M; Res.Day := Today_D;
               return Res;
            elsif S = "tomorrow" or else S = "tmrw" or else S = "tom" then
               Add_Days (Today_Y, Today_M, Today_D, 1, Res.Year, Res.Month, Res.Day);
               Res.Valid := True;
               return Res;
            elsif S = "yesterday" then
               Add_Days (Today_Y, Today_M, Today_D, -1, Res.Year, Res.Month, Res.Day);
               Res.Valid := True;
               return Res;
            elsif S'Length >= 3 and then S (S'First) = '+' and then S (S'Last) = 'd' then
               declare
                  N_V : Natural := 0;
                  N_OK : Boolean := False;
               begin
                  Parse_Day_Or_Num (S (S'First + 1 .. S'Last - 1), N_V, N_OK);
                  if N_OK and then N_V <= 3650 then
                     Add_Days (Today_Y, Today_M, Today_D, Integer (N_V), Res.Year, Res.Month, Res.Day);
                     Res.Valid := True;
                     return Res;
                  end if;
               end;
            end if;

            --  Single weekday: "Monday", "Fri", etc. -> next occurrence (1..7 days ahead)
            declare
               Target_WD : constant Natural := Parse_Weekday (S);
            begin
               if Target_WD <= 6 then
                  declare
                     Cur_WD : constant Natural := Weekday_Of (Today_Y, Today_M, Today_D);
                     Delta_D : Natural := (Target_WD + 7 - Cur_WD) mod 7;
                  begin
                     if Delta_D = 0 then
                        Delta_D := 7;
                     end if;
                     Add_Days (Today_Y, Today_M, Today_D, Integer (Delta_D), Res.Year, Res.Month, Res.Day);
                     Res.Valid := True;
                     return Res;
                  end;
               end if;
            end;
         end;
         return Res;
      end if;

      --  2. Multi-token relative forms: "next week", "next Monday", "this Friday", "in N days"
      if Count = 2 and then (T (1) = "next" or else T (1) = "this") then
         if T (1) = "next" and then T (2) = "week" then
            Add_Days (Today_Y, Today_M, Today_D, 7, Res.Year, Res.Month, Res.Day);
            Res.Valid := True;
            return Res;
         end if;
         declare
            Target_WD : constant Natural := Parse_Weekday (T (2));
         begin
            if Target_WD <= 6 then
               declare
                  Cur_WD  : constant Natural := Weekday_Of (Today_Y, Today_M, Today_D);
                  Delta_D : Natural := (Target_WD + 7 - Cur_WD) mod 7;
               begin
                  if Delta_D = 0 then
                     Delta_D := (if T (1) = "this" then 0 else 7);
                  end if;
                  Add_Days (Today_Y, Today_M, Today_D, Integer (Delta_D), Res.Year, Res.Month, Res.Day);
                  Res.Valid := True;
                  return Res;
               end;
            end if;
         end;
      end if;

      if Count = 3 and then T (1) = "in"
        and then (T (3) = "day" or else T (3) = "days" or else T (3) = "week" or else T (3) = "weeks")
      then
         declare
            N_V  : Natural := 0;
            N_OK : Boolean := False;
            Mult : constant Natural := (if T (3) = "week" or else T (3) = "weeks" then 7 else 1);
         begin
            Parse_Day_Or_Num (T (2), N_V, N_OK);
            if N_OK and then N_V <= 520 then
               Add_Days (Today_Y, Today_M, Today_D, Integer (N_V * Mult), Res.Year, Res.Month, Res.Day);
               Res.Valid := True;
               return Res;
            end if;
         end;
      end if;

      --  3. Day Month [Year] ("23 Dec", "23 Dec 2026", "23rd December 2026")
      --     or Month Day [Year] ("Dec 23", "Dec 23 2026", "December 23, 2026")
      if Count in 2 | 3 then
         declare
            M1 : constant Natural := Parse_Month (T (1));
            M2 : constant Natural := Parse_Month (T (2));
            D_V, Y_V : Natural := 0;
            D_OK, Y_OK : Boolean := False;
         begin
            if M1 > 0 then
               Parse_Day_Or_Num (T (2), D_V, D_OK);
               if D_OK then
                  if Count = 3 then
                     Parse_Day_Or_Num (T (3), Y_V, Y_OK);
                     if Y_OK then
                        Resolve_Month_Day (M1, D_V, True, Y_V);
                     end if;
                  else
                     Resolve_Month_Day (M1, D_V, False, 0);
                  end if;
               end if;
            elsif M2 > 0 then
               Parse_Day_Or_Num (T (1), D_V, D_OK);
               if D_OK then
                  if Count = 3 then
                     Parse_Day_Or_Num (T (3), Y_V, Y_OK);
                     if Y_OK then
                        Resolve_Month_Day (M2, D_V, True, Y_V);
                     end if;
                  else
                     Resolve_Month_Day (M2, D_V, False, 0);
                  end if;
               end if;
            end if;
         end;
      end if;

      return Res;
   end Parse;

   procedure Format_ISO
     (P   : Parsed_Due;
      Buf : out String;
      Len : out Natural)
   is
      procedure Put (Ch : Character) is
      begin
         if Len < Buf'Length then
            Buf (Buf'First + Len) := Ch;
            Len := Len + 1;
         end if;
      end Put;

      procedure Put_2 (N : Natural) is
      begin
         Put (Character'Val (Character'Pos ('0') + (N / 10) mod 10));
         Put (Character'Val (Character'Pos ('0') + N mod 10));
      end Put_2;

      procedure Put_4 (N : Natural) is
      begin
         Put (Character'Val (Character'Pos ('0') + (N / 1000) mod 10));
         Put (Character'Val (Character'Pos ('0') + (N / 100) mod 10));
         Put (Character'Val (Character'Pos ('0') + (N / 10) mod 10));
         Put (Character'Val (Character'Pos ('0') + N mod 10));
      end Put_4;
   begin
      Buf := [others => ' '];
      Len := 0;
      if not P.Valid then
         return;
      end if;
      Put_4 (P.Year);
      Put ('-');
      Put_2 (P.Month);
      Put ('-');
      Put_2 (P.Day);
      if P.Time_Len > 0 then
         Put (' ');
         for K in 1 .. P.Time_Len loop
            Put (P.Time_Str (K));
         end loop;
      end if;
   end Format_ISO;

   procedure Normalize_Due
     (Raw      : String;
      Today_Y  : Civil_Time.Year_Number;
      Today_M  : Civil_Time.Month_Number;
      Today_D  : Civil_Time.Day_Number;
      Out_Buf  : out String;
      Out_Len  : out Natural;
      Anchored : out Boolean)
   is
      P : constant Parsed_Due := Parse (Raw, Today_Y, Today_M, Today_D);
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      if P.Valid then
         Format_ISO (P, Out_Buf, Out_Len);
         Anchored := True;
      else
         Anchored := False;
         declare
            First : Integer := Raw'First;
            Last  : Integer := Raw'Last;
         begin
            while First <= Last and then Raw (First) = ' ' loop
               First := First + 1;
            end loop;
            while Last >= First and then Raw (Last) = ' ' loop
               Last := Last - 1;
            end loop;
            if Last >= First then
               Out_Len := Natural'Min (Out_Buf'Length, Last - First + 1);
               Out_Buf (Out_Buf'First .. Out_Buf'First + Out_Len - 1) :=
                 Raw (First .. First + Out_Len - 1);
            end if;
         end;
      end if;
   end Normalize_Due;
end Natural_Due_Dates;
