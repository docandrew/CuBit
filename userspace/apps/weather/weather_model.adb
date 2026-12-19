------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Implementation of Weather_Model: fixed-point unit conversion, default
--  cached city forecasts, NOAA METAR parser, and Open-Meteo JSON parser.
------------------------------------------------------------------------------
pragma Ada_2022;

package body Weather_Model is
   Deg_UTF8 : constant String := Character'Val (16#C2#) & Character'Val (16#B0#);

   ---------------------------------------------------------------------------
   --  Internal string helpers (zero heap churn)
   ---------------------------------------------------------------------------
   procedure Copy_Bounded (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Dst'Length, Src'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Bounded;

   function To_Lower_ASCII (Ch : Character) return Character is
   begin
      if Ch in 'A' .. 'Z' then
         return Character'Val (Character'Pos (Ch) + 32);
      end if;
      return Ch;
   end To_Lower_ASCII;

   function To_Upper_ASCII (Ch : Character) return Character is
   begin
      if Ch in 'a' .. 'z' then
         return Character'Val (Character'Pos (Ch) - 32);
      end if;
      return Ch;
   end To_Upper_ASCII;

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      elsif Needle'Length > Haystack'Length then
         return False;
      end if;
      for Start in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for K in 0 .. Needle'Length - 1 loop
               if To_Lower_ASCII (Haystack (Start + K)) /=
                  To_Lower_ASCII (Needle (Needle'First + K))
               then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Trim_Spaces (S : String) return String is
      First : Integer := S'First;
      Last  : Integer := S'Last;
   begin
      while First <= Last and then (S (First) = ' ' or else S (First) = ASCII.HT
                                    or else S (First) = ASCII.CR or else S (First) = ASCII.LF)
      loop
         First := First + 1;
      end loop;
      while Last >= First and then (S (Last) = ' ' or else S (Last) = ASCII.HT
                                    or else S (Last) = ASCII.CR or else S (Last) = ASCII.LF)
      loop
         Last := Last - 1;
      end loop;
      if First > Last then
         return "";
      end if;
      return S (First .. Last);
   end Trim_Spaces;

   function Int_Image (V : Integer) return String is
      Raw : constant String := Integer'Image (V);
   begin
      if Raw'Length > 0 and then Raw (Raw'First) = ' ' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Int_Image;

   function Two_Digits (N : Natural) return String is
      V : constant Natural := N mod 100;
   begin
      return [1 => Character'Val (Character'Pos ('0') + V / 10),
              2 => Character'Val (Character'Pos ('0') + V mod 10)];
   end Two_Digits;

   function Parse_Nat_Exact (S : String; Ok : out Boolean) return Natural is
      Acc : Natural := 0;
   begin
      if S'Length = 0 or else S'Length > 7 then
         Ok := False;
         return 0;
      end if;
      for Ch of S loop
         if Ch not in '0' .. '9' then
            Ok := False;
            return 0;
         end if;
         Acc := Acc * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      Ok := True;
      return Acc;
   end Parse_Nat_Exact;

   --  Parse a signed decimal number into tenths (e.g. "-4.4" -> -44, "12" -> 120).
   procedure Parse_Fixed10
     (S     : String;
      Pos   : in out Positive;
      Value : out Integer;
      Ok    : out Boolean)
   is
      Neg    : Boolean := False;
      Whole  : Integer := 0;
      Frac   : Integer := 0;
      Digits_Seen : Boolean := False;
   begin
      Value := 0;
      Ok := False;
      while Pos <= S'Last and then (S (Pos) = ' ' or else S (Pos) = ASCII.HT
                                    or else S (Pos) = ASCII.CR or else S (Pos) = ASCII.LF)
      loop
         Pos := Pos + 1;
      end loop;
      if Pos > S'Last then
         return;
      end if;
      if S (Pos) = '-' then
         Neg := True;
         Pos := Pos + 1;
      elsif S (Pos) = '+' then
         Pos := Pos + 1;
      end if;
      while Pos <= S'Last and then S (Pos) in '0' .. '9' loop
         Digits_Seen := True;
         if Whole < 100_000 then
            Whole := Whole * 10 + (Character'Pos (S (Pos)) - Character'Pos ('0'));
         end if;
         Pos := Pos + 1;
      end loop;
      if Pos <= S'Last and then S (Pos) = '.' then
         Pos := Pos + 1;
         if Pos <= S'Last and then S (Pos) in '0' .. '9' then
            Digits_Seen := True;
            Frac := Character'Pos (S (Pos)) - Character'Pos ('0');
            Pos := Pos + 1;
            while Pos <= S'Last and then S (Pos) in '0' .. '9' loop
               Pos := Pos + 1;
            end loop;
         end if;
      end if;
      if not Digits_Seen then
         return;
      end if;
      Value := Whole * 10 + Frac;
      if Neg then
         Value := -Value;
      end if;
      Ok := True;
   end Parse_Fixed10;

   ---------------------------------------------------------------------------
   --  WMO & Labels
   ---------------------------------------------------------------------------
   function WMO_To_Condition (WMO : Natural) return Condition_Kind is
   begin
      case WMO is
         when 0 => return Cond_Clear;
         when 1 => return Cond_Mostly_Clear;
         when 2 => return Cond_Partly_Cloudy;
         when 3 => return Cond_Overcast;
         when 45 | 48 => return Cond_Fog;
         when 51 | 53 | 55 | 56 | 57 => return Cond_Drizzle;
         when 61 | 63 | 66 | 80 | 81 => return Cond_Rain;
         when 65 | 67 | 82 => return Cond_Heavy_Rain;
         when 71 | 73 | 75 | 77 | 85 | 86 => return Cond_Snow;
         when 95 | 96 | 99 => return Cond_Thunderstorm;
         when others => return Cond_Partly_Cloudy;
      end case;
   end WMO_To_Condition;

   function Condition_Label (C : Condition_Kind) return String is
   begin
      case C is
         when Cond_Clear         => return "Sunny";
         when Cond_Mostly_Clear  => return "Mostly Sunny";
         when Cond_Partly_Cloudy => return "Partly Cloudy";
         when Cond_Overcast      => return "Overcast";
         when Cond_Fog           => return "Fog & Mist";
         when Cond_Drizzle       => return "Light Drizzle";
         when Cond_Rain          => return "Rain Showers";
         when Cond_Heavy_Rain    => return "Heavy Rain";
         when Cond_Snow          => return "Light Snow";
         when Cond_Thunderstorm  => return "Thunderstorm";
         when Cond_Windy         => return "Breezy & Clear";
      end case;
   end Condition_Label;

   function Flight_Cat_Label (F : Flight_Category) return String is
   begin
      case F is
         when Cat_VFR  => return "VFR";
         when Cat_MVFR => return "MVFR";
         when Cat_IFR  => return "IFR";
         when Cat_LIFR => return "LIFR";
      end case;
   end Flight_Cat_Label;

   function Wind_Cardinal (Deg : Natural) return String is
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
   end Wind_Cardinal;

   function UV_Label (UV : Natural) return String is
   begin
      if UV <= 2 then
         return "UV " & Int_Image (UV) & " Low";
      elsif UV <= 5 then
         return "UV " & Int_Image (UV) & " Moderate";
      elsif UV <= 7 then
         return "UV " & Int_Image (UV) & " High";
      elsif UV <= 10 then
         return "UV " & Int_Image (UV) & " Very High";
      else
         return "UV " & Int_Image (UV) & " Extreme";
      end if;
   end UV_Label;

   function AQI_Label (AQI : Natural) return String is
   begin
      if AQI <= 50 then
         return "AQI " & Int_Image (AQI) & " Good";
      elsif AQI <= 100 then
         return "AQI " & Int_Image (AQI) & " Moderate";
      elsif AQI <= 150 then
         return "AQI " & Int_Image (AQI) & " Sensitive";
      else
         return "AQI " & Int_Image (AQI) & " Unhealthy";
      end if;
   end AQI_Label;

   ---------------------------------------------------------------------------
   --  Unit conversions & formatting
   ---------------------------------------------------------------------------
   function C10_To_F_Rounded (C10 : Integer) return Integer is
      Num : constant Integer := C10 * 9 + 1600;
   begin
      if Num >= 0 then
         return (Num + 25) / 50;
      else
         return (Num - 25) / 50;
      end if;
   end C10_To_F_Rounded;

   function C10_To_C_Rounded (C10 : Integer) return Integer is
   begin
      if C10 >= 0 then
         return (C10 + 5) / 10;
      else
         return (C10 - 5) / 10;
      end if;
   end C10_To_C_Rounded;

   function Kph10_To_Mph_Rounded (Kph10 : Natural) return Natural is
   begin
      --  1 km/h = 0.621371 mph -> Kph10 * 6214 / 100000
      return (Kph10 * 6214 + 50_000) / 100_000;
   end Kph10_To_Mph_Rounded;

   function Kph10_To_Kph_Rounded (Kph10 : Natural) return Natural is
   begin
      return (Kph10 + 5) / 10;
   end Kph10_To_Kph_Rounded;

   function Format_Temp (C10 : Integer; U : Unit_System; Include_Unit : Boolean := True) return String is
   begin
      if U = Units_Imperial then
         if Include_Unit then
            return Int_Image (C10_To_F_Rounded (C10)) & Deg_UTF8 & "F";
         else
            return Int_Image (C10_To_F_Rounded (C10)) & Deg_UTF8;
         end if;
      else
         if Include_Unit then
            return Int_Image (C10_To_C_Rounded (C10)) & Deg_UTF8 & "C";
         else
            return Int_Image (C10_To_C_Rounded (C10)) & Deg_UTF8;
         end if;
      end if;
   end Format_Temp;

   function Format_Wind_Speed (Kph10 : Natural; U : Unit_System) return String is
   begin
      if U = Units_Imperial then
         return Int_Image (Kph10_To_Mph_Rounded (Kph10)) & " mph";
      else
         return Int_Image (Kph10_To_Kph_Rounded (Kph10)) & " km/h";
      end if;
   end Format_Wind_Speed;

   function Format_Wind (Kph10 : Natural; Deg : Natural; U : Unit_System) return String is
   begin
      return Format_Wind_Speed (Kph10, U) & " " & Wind_Cardinal (Deg);
   end Format_Wind;

   function Format_Visibility (Km10 : Natural; U : Unit_System) return String is
   begin
      if U = Units_Imperial then
         declare
            Mi10 : constant Natural := (Km10 * 6214 + 5_000) / 10_000;
         begin
            return Int_Image (Mi10 / 10) & "." & Int_Image (Mi10 mod 10) & " mi";
         end;
      else
         return Int_Image (Km10 / 10) & "." & Int_Image (Km10 mod 10) & " km";
      end if;
   end Format_Visibility;

   function Format_Altimeter (In100 : Natural) return String is
   begin
      return Int_Image (In100 / 100) & "." & Two_Digits (In100 mod 100) & " inHg";
   end Format_Altimeter;

   function Format_Pressure (Hpa : Natural; In100 : Natural; U : Unit_System) return String is
   begin
      if U = Units_Imperial then
         return Int_Image (Hpa) & " hPa (" & Format_Altimeter (In100) & ")";
      else
         return Int_Image (Hpa) & " hPa";
      end if;
   end Format_Pressure;

   function Format_Coords (Lat_E2, Lon_E2 : Integer) return String is
      Lat_Abs : constant Natural := abs Lat_E2;
      Lon_Abs : constant Natural := abs Lon_E2;
      NS      : constant String := (if Lat_E2 >= 0 then "N" else "S");
      EW      : constant String := (if Lon_E2 >= 0 then "E" else "W");
   begin
      return Int_Image (Lat_Abs / 100) & "." & Two_Digits (Lat_Abs mod 100) & Deg_UTF8 & NS
        & ", "
        & Int_Image (Lon_Abs / 100) & "." & Two_Digits (Lon_Abs mod 100) & Deg_UTF8 & EW;
   end Format_Coords;

   function Format_Ceiling (Av : Aviation_Report) return String is
   begin
      if Av.Ceiling_Ft = 0 then
         return "Unlimited (" & Av.Sky_Code (1 .. Av.Sky_Len) & ")";
      else
         return Int_Image (Av.Ceiling_Ft) & " ft AGL (" & Av.Sky_Code (1 .. Av.Sky_Len) & ")";
      end if;
   end Format_Ceiling;

   ---------------------------------------------------------------------------
   --  METAR Parser (NOAA Aviation Weather Center standard format)
   ---------------------------------------------------------------------------
   procedure Set_Raw_TAF (Av : in out Aviation_Report; Line : String) is
   begin
      Copy_Bounded (Av.Raw_TAF, Av.Raw_TAF_Len, Trim_Spaces (Line));
   end Set_Raw_TAF;

   procedure Derive_Flight_Category (Av : in out Aviation_Report) is
      --  FAA flight categories:
      --  LIFR: ceiling < 500 ft OR vis < 1.0 SM
      --  IFR:  ceiling 500..999 ft OR vis 1.0..2.9 SM
      --  MVFR: ceiling 1000..3000 ft OR vis 3.0..5.0 SM
      --  VFR:  ceiling > 3000 ft (or 0=unlimited) AND vis > 5.0 SM
      Ceil : constant Natural := (if Av.Ceiling_Ft = 0 then 99_999 else Av.Ceiling_Ft);
   begin
      if Ceil < 500 or else Av.Vis_SM10 < 10 then
         Av.Flight_Cat := Cat_LIFR;
      elsif Ceil < 1000 or else Av.Vis_SM10 < 30 then
         Av.Flight_Cat := Cat_IFR;
      elsif Ceil <= 3000 or else Av.Vis_SM10 <= 50 then
         Av.Flight_Cat := Cat_MVFR;
      else
         Av.Flight_Cat := Cat_VFR;
      end if;
   end Derive_Flight_Category;

   procedure Recompute_Density_Alt (Av : in out Aviation_Report) is
      --  Pressure alt ~= Elev + (29.92 - Alt_inHg) * 1000
      --  ISA temp at Elev ~= 15 - 2 * (Elev / 1000)
      --  DA ~= PA + 120 * (OAT - ISA)
      PA  : constant Integer := Av.Elevation_Ft + (2992 - Integer (Av.Altimeter_In100)) * 10;
      ISA : constant Integer := 15 - (Av.Elevation_Ft * 2) / 1000;
   begin
      Av.Density_Alt_Ft := PA + 120 * (Av.Temp_C - ISA);
   end Recompute_Density_Alt;

   procedure Parse_METAR
     (Line    : String;
      Av      : in out Aviation_Report;
      Success : out Boolean)
   is
      Clean   : constant String := Trim_Spaces (Line);
      Pos     : Integer := Clean'First;
      Tok_Idx : Natural := 0;
      Lowest_Ceil : Natural := 0;
      First_Sky_Set : Boolean := False;
      Got_Station : Boolean := False;
      Got_Any_Field : Boolean := False;

      procedure Parse_Signed_METAR_Temp (S : String; Val : out Integer; Ok : out Boolean) is
         N : Natural;
      begin
         if S'Length >= 2 and then S (S'First) = 'M' then
            N := Parse_Nat_Exact (S (S'First + 1 .. S'Last), Ok);
            Val := -Integer (N);
         else
            N := Parse_Nat_Exact (S, Ok);
            Val := Integer (N);
         end if;
      end Parse_Signed_METAR_Temp;

      procedure Handle_Token (Tok : String) is
         Ok : Boolean;
      begin
         if Tok'Length = 0 then
            return;
         end if;
         Tok_Idx := Tok_Idx + 1;

         --  Skip leading "METAR" / "SPECI" keyword.
         if Tok_Idx = 1 and then (Tok = "METAR" or else Tok = "SPECI") then
            Tok_Idx := 0;
            return;
         end if;

         --  Token 1: 4-char ICAO station identifier.
         if Tok_Idx = 1 and then Tok'Length = 4 then
            for K in 0 .. 3 loop
               Av.ICAO (1 + K) := To_Upper_ASCII (Tok (Tok'First + K));
            end loop;
            Got_Station := True;
            return;
         end if;

         --  Observation timestamp DDHHMMZ.
         if Tok'Length = 7 and then Tok (Tok'Last) = 'Z' then
            Copy_Bounded (Av.Observed_UTC, Av.Obs_Len, Tok);
            Got_Any_Field := True;
            return;
         end if;

         --  Wind: dddssKT or dddssGggKT or VRBssKT.
         if Tok'Length >= 7 and then Tok (Tok'Last - 1 .. Tok'Last) = "KT" then
            declare
               Body_Str : constant String := Tok (Tok'First .. Tok'Last - 2);
               G_Pos    : Natural := 0;
               Dir_N    : Natural := 0;
               Spd_N    : Natural := 0;
               Gst_N    : Natural := 0;
            begin
               if Body_Str'Length >= 5 then
                  if Body_Str (Body_Str'First .. Body_Str'First + 2) = "VRB" then
                     Dir_N := 0;
                     Ok := True;
                  else
                     Dir_N := Parse_Nat_Exact (Body_Str (Body_Str'First .. Body_Str'First + 2), Ok);
                  end if;
                  if Ok then
                     for I in Body_Str'First + 3 .. Body_Str'Last loop
                        if Body_Str (I) = 'G' then
                           G_Pos := I;
                           exit;
                        end if;
                     end loop;
                     if G_Pos > Body_Str'First + 3 and then G_Pos < Body_Str'Last then
                        Spd_N := Parse_Nat_Exact (Body_Str (Body_Str'First + 3 .. G_Pos - 1), Ok);
                        if Ok then
                           Gst_N := Parse_Nat_Exact (Body_Str (G_Pos + 1 .. Body_Str'Last), Ok);
                        end if;
                     else
                        Spd_N := Parse_Nat_Exact (Body_Str (Body_Str'First + 3 .. Body_Str'Last), Ok);
                        Gst_N := 0;
                     end if;
                     if Ok then
                        Av.Wind_Deg := Dir_N mod 360;
                        Av.Wind_Kt := Spd_N;
                        Av.Gust_Kt := Gst_N;
                        Got_Any_Field := True;
                     end if;
                  end if;
               end if;
            end;
            return;
         end if;

         --  Visibility in statute miles: e.g. 10SM, 3SM, 1/2SM, M1/4SM.
         if Tok'Length >= 3 and then Tok (Tok'Last - 1 .. Tok'Last) = "SM" then
            declare
               V_Str : constant String := Tok (Tok'First .. Tok'Last - 2);
               Slash : Natural := 0;
               Num, Den : Natural;
            begin
               if V_Str'Length >= 2 and then V_Str (V_Str'First) = 'M' then
                  Av.Vis_SM10 := 2;  --  < 1/4 SM
                  Got_Any_Field := True;
                  return;
               end if;
               for I in V_Str'Range loop
                  if V_Str (I) = '/' then
                     Slash := I;
                     exit;
                  end if;
               end loop;
               if Slash > V_Str'First and then Slash < V_Str'Last then
                  Num := Parse_Nat_Exact (V_Str (V_Str'First .. Slash - 1), Ok);
                  if Ok then
                     Den := Parse_Nat_Exact (V_Str (Slash + 1 .. V_Str'Last), Ok);
                     if Ok and then Den > 0 then
                        Av.Vis_SM10 := (Num * 10) / Den;
                        Got_Any_Field := True;
                     end if;
                  end if;
               else
                  Num := Parse_Nat_Exact (V_Str, Ok);
                  if Ok then
                     Av.Vis_SM10 := Num * 10;
                     Got_Any_Field := True;
                  end if;
               end if;
            end;
            return;
         end if;

         --  ICAO visibility in meters: 9999 (>= 10 km -> 10.0 SM) or 4 digits.
         if Tok'Length = 4 and then Tok_Idx >= 3 and then Tok_Idx <= 6 then
            declare
               Meters : constant Natural := Parse_Nat_Exact (Tok, Ok);
            begin
               if Ok and then Meters >= 50 then
                  if Meters >= 9999 then
                     Av.Vis_SM10 := 100;
                  else
                     Av.Vis_SM10 := Natural'Max (1, (Meters * 10 + 804) / 1609);
                  end if;
                  Got_Any_Field := True;
                  return;
               end if;
            end;
         end if;

         --  Sky condition layers: CLR / SKC / CAVOK / FEWnnn / SCTnnn / BKNnnn / OVCnnn / VVnnn.
         if Tok = "CLR" or else Tok = "SKC" or else Tok = "CAVOK" then
            if not First_Sky_Set then
               Copy_Bounded (Av.Sky_Code, Av.Sky_Len, Tok);
               First_Sky_Set := True;
            end if;
            if Tok = "CAVOK" then
               Av.Vis_SM10 := 100;
            end if;
            Got_Any_Field := True;
            return;
         elsif Tok'Length >= 6 and then
           (Tok (Tok'First .. Tok'First + 2) = "FEW"
            or else Tok (Tok'First .. Tok'First + 2) = "SCT"
            or else Tok (Tok'First .. Tok'First + 2) = "BKN"
            or else Tok (Tok'First .. Tok'First + 2) = "OVC")
         then
            declare
               Pref : constant String := Tok (Tok'First .. Tok'First + 2);
               H100 : constant Natural := Parse_Nat_Exact (Tok (Tok'First + 3 .. Tok'First + 5), Ok);
            begin
               if Ok then
                  if not First_Sky_Set then
                     Copy_Bounded (Av.Sky_Code, Av.Sky_Len, Tok);
                     First_Sky_Set := True;
                  end if;
                  if Pref = "BKN" or else Pref = "OVC" then
                     declare
                        Ft : constant Natural := H100 * 100;
                     begin
                        if Lowest_Ceil = 0 or else Ft < Lowest_Ceil then
                           Lowest_Ceil := Ft;
                           Copy_Bounded (Av.Sky_Code, Av.Sky_Len, Tok);
                        end if;
                     end;
                  end if;
                  Got_Any_Field := True;
                  return;
               end if;
            end;
         elsif Tok'Length >= 5 and then Tok (Tok'First .. Tok'First + 1) = "VV" then
            declare
               H100 : constant Natural := Parse_Nat_Exact (Tok (Tok'First + 2 .. Tok'First + 4), Ok);
            begin
               if Ok then
                  Lowest_Ceil := H100 * 100;
                  Copy_Bounded (Av.Sky_Code, Av.Sky_Len, Tok);
                  First_Sky_Set := True;
                  Got_Any_Field := True;
                  return;
               end if;
            end;
         end if;

         --  Temperature / Dewpoint: e.g. 09/M04 or M02/M07.
         declare
            Slash : Natural := 0;
         begin
            for I in Tok'Range loop
               if Tok (I) = '/' then
                  Slash := I;
                  exit;
               end if;
            end loop;
            if Slash > Tok'First and then Slash < Tok'Last and then Tok'Length <= 7 then
               declare
                  T_Val, D_Val : Integer;
                  Ok1, Ok2     : Boolean;
               begin
                  Parse_Signed_METAR_Temp (Tok (Tok'First .. Slash - 1), T_Val, Ok1);
                  Parse_Signed_METAR_Temp (Tok (Slash + 1 .. Tok'Last), D_Val, Ok2);
                  if Ok1 and then Ok2 and then T_Val in -80 .. 65 and then D_Val in -80 .. 65 then
                     Av.Temp_C := T_Val;
                     Av.Dewpoint_C := D_Val;
                     Got_Any_Field := True;
                     return;
                  end if;
               end;
            end if;
         end;

         --  Altimeter: A3015 (inHg*100) or Q1021 (hPa -> inHg*100).
         if Tok'Length = 5 and then Tok (Tok'First) = 'A' then
            declare
               Val : constant Natural := Parse_Nat_Exact (Tok (Tok'First + 1 .. Tok'Last), Ok);
            begin
               if Ok and then Val in 2500 .. 3300 then
                  Av.Altimeter_In100 := Val;
                  Got_Any_Field := True;
                  return;
               end if;
            end;
         elsif Tok'Length = 5 and then Tok (Tok'First) = 'Q' then
            declare
               Hpa : constant Natural := Parse_Nat_Exact (Tok (Tok'First + 1 .. Tok'Last), Ok);
            begin
               if Ok and then Hpa in 850 .. 1100 then
                  --  1 hPa = 0.02953 inHg -> Hpa * 2953 / 1000
                  Av.Altimeter_In100 := (Hpa * 2953 + 500) / 1000;
                  Got_Any_Field := True;
                  return;
               end if;
            end;
         end if;
      end Handle_Token;
   begin
      Success := False;
      if Clean'Length < 10 then
         return;
      end if;

      Copy_Bounded (Av.Raw_METAR, Av.Raw_METAR_Len, Clean);
      Av.Ceiling_Ft := 0;

      while Pos <= Clean'Last loop
         while Pos <= Clean'Last and then Clean (Pos) = ' ' loop
            Pos := Pos + 1;
         end loop;
         exit when Pos > Clean'Last;
         declare
            Start : constant Integer := Pos;
         begin
            while Pos <= Clean'Last and then Clean (Pos) /= ' ' loop
               Pos := Pos + 1;
            end loop;
            declare
               Tok : constant String := Clean (Start .. Pos - 1);
            begin
               --  Stop at RMK (remarks) section so remark numbers don't overwrite primary fields.
               exit when Tok = "RMK";
               Handle_Token (Tok);
            end;
         end;
      end loop;

      if Got_Station and then Got_Any_Field then
         Av.Ceiling_Ft := Lowest_Ceil;
         Derive_Flight_Category (Av);
         Recompute_Density_Alt (Av);
         Success := True;
      end if;
   end Parse_METAR;

   ---------------------------------------------------------------------------
   --  Bounded Open-Meteo JSON Parser (zero heap allocations)
   ---------------------------------------------------------------------------
   function Find_Key (Body_Text : String; From : Positive; Key : String) return Natural is
      Pattern : constant String := '"' & Key & '"';
   begin
      if From > Body_Text'Last or else Pattern'Length > Body_Text'Last - From + 1 then
         return 0;
      end if;
      for I in From .. Body_Text'Last - Pattern'Length + 1 loop
         if Body_Text (I .. I + Pattern'Length - 1) = Pattern then
            --  Verify a ':' follows (ignoring whitespace) so we match object keys.
            declare
               J : Integer := I + Pattern'Length;
            begin
               while J <= Body_Text'Last and then Body_Text (J) = ' ' loop
                  J := J + 1;
               end loop;
               if J <= Body_Text'Last and then Body_Text (J) = ':' then
                  return J + 1;
               end if;
            end;
         end if;
      end loop;
      return 0;
   end Find_Key;

   procedure Read_JSON_Number10
     (Body_Text : String;
      From      : Positive;
      Key       : String;
      Val       : out Integer;
      Ok        : out Boolean)
   is
      Pos : constant Natural := Find_Key (Body_Text, From, Key);
      P   : Positive;
   begin
      Val := 0;
      Ok := False;
      if Pos = 0 or else Pos > Body_Text'Last then
         return;
      end if;
      P := Pos;
      Parse_Fixed10 (Body_Text, P, Val, Ok);
   end Read_JSON_Number10;

   type Int_Array is array (Positive range <>) of Integer;

   procedure Read_JSON_Array10
     (Body_Text : String;
      From      : Positive;
      Key       : String;
      Into      : out Int_Array;
      Count     : out Natural)
   is
      Pos : constant Natural := Find_Key (Body_Text, From, Key);
      P   : Integer;
      V   : Integer;
      Ok  : Boolean;
   begin
      Into := [others => 0];
      Count := 0;
      if Pos = 0 then
         return;
      end if;
      P := Pos;
      while P <= Body_Text'Last and then Body_Text (P) /= '[' loop
         P := P + 1;
      end loop;
      if P > Body_Text'Last then
         return;
      end if;
      P := P + 1;
      while P <= Body_Text'Last and then Count < Into'Length loop
         while P <= Body_Text'Last and then
           (Body_Text (P) = ' ' or else Body_Text (P) = ',' or else Body_Text (P) = ASCII.LF
            or else Body_Text (P) = ASCII.CR or else Body_Text (P) = ASCII.HT)
         loop
            P := P + 1;
         end loop;
         exit when P > Body_Text'Last or else Body_Text (P) = ']';
         declare
            P_Pos : Positive := P;
         begin
            Parse_Fixed10 (Body_Text, P_Pos, V, Ok);
            if Ok then
               Count := Count + 1;
               Into (Into'First + Count - 1) := V;
               P := P_Pos;
            else
               --  Skip "null" or unexpected token safely.
               while P <= Body_Text'Last and then Body_Text (P) /= ',' and then Body_Text (P) /= ']' loop
                  P := P + 1;
               end loop;
            end if;
         end;
      end loop;
   end Read_JSON_Array10;

   procedure Read_JSON_String_At
     (Body_Text : String;
      From      : Positive;
      Key       : String;
      Index     : Positive;
      Dst       : out String;
      Dst_Len   : out Natural)
   is
      Pos : constant Natural := Find_Key (Body_Text, From, Key);
      P   : Integer;
      Seen : Natural := 0;
   begin
      Dst := [others => ' '];
      Dst_Len := 0;
      if Pos = 0 then
         return;
      end if;
      P := Pos;
      while P <= Body_Text'Last and then Body_Text (P) /= '[' loop
         P := P + 1;
      end loop;
      if P > Body_Text'Last then
         return;
      end if;
      P := P + 1;
      while P <= Body_Text'Last and then Body_Text (P) /= ']' loop
         if Body_Text (P) = '"' then
            P := P + 1;
            declare
               Start : constant Integer := P;
            begin
               while P <= Body_Text'Last and then Body_Text (P) /= '"' loop
                  P := P + 1;
               end loop;
               Seen := Seen + 1;
               if Seen = Index and then P <= Body_Text'Last then
                  Copy_Bounded (Dst, Dst_Len, Body_Text (Start .. P - 1));
                  return;
               end if;
               if P <= Body_Text'Last then
                  P := P + 1;
               end if;
            end;
         else
            P := P + 1;
         end if;
      end loop;
   end Read_JSON_String_At;

   procedure Parse_Open_Meteo_JSON
     (Body_Text : String;
      City      : in out City_Weather;
      Success   : out Boolean)
   is
      Cur_Pos  : constant Natural := Find_Key (Body_Text, Body_Text'First, "current");
      Hr_Pos   : constant Natural := Find_Key (Body_Text, Body_Text'First, "hourly");
      Day_Pos  : constant Natural := Find_Key (Body_Text, Body_Text'First, "daily");
      Val      : Integer;
      Ok       : Boolean;
      Any_Read : Boolean := False;
   begin
      Success := False;
      if Body_Text'Length < 20 then
         return;
      end if;

      if Cur_Pos > 0 then
         Read_JSON_Number10 (Body_Text, Cur_Pos, "temperature_2m", Val, Ok);
         if Ok then
            City.Temp_C10 := Val;
            Any_Read := True;
         end if;
         Read_JSON_Number10 (Body_Text, Cur_Pos, "apparent_temperature", Val, Ok);
         if Ok then
            City.Feels_C10 := Val;
         end if;
         Read_JSON_Number10 (Body_Text, Cur_Pos, "relative_humidity_2m", Val, Ok);
         if Ok and then Val >= 0 then
            City.Humidity_Pct := Natural'Min (100, Val / 10);
         end if;
         Read_JSON_Number10 (Body_Text, Cur_Pos, "surface_pressure", Val, Ok);
         if Ok and then Val > 0 then
            City.Pressure_Hpa := Val / 10;
         end if;
         Read_JSON_Number10 (Body_Text, Cur_Pos, "wind_speed_10m", Val, Ok);
         if Ok and then Val >= 0 then
            City.Wind_Kph10 := Val;
         end if;
         Read_JSON_Number10 (Body_Text, Cur_Pos, "wind_gusts_10m", Val, Ok);
         if Ok and then Val >= 0 then
            City.Gust_Kph10 := Val;
         end if;
         Read_JSON_Number10 (Body_Text, Cur_Pos, "wind_direction_10m", Val, Ok);
         if Ok and then Val >= 0 then
            City.Wind_Deg := (Val / 10) mod 360;
         end if;
         Read_JSON_Number10 (Body_Text, Cur_Pos, "weather_code", Val, Ok);
         if Ok and then Val >= 0 then
            City.WMO_Code := Val / 10;
            City.Cond := WMO_To_Condition (City.WMO_Code);
         end if;
      end if;

      if Hr_Pos > 0 then
         declare
            Temps  : Int_Array (1 .. Max_Hourly);
            Precip : Int_Array (1 .. Max_Hourly);
            Winds  : Int_Array (1 .. Max_Hourly);
            NT, NP, NW : Natural;
         begin
            Read_JSON_Array10 (Body_Text, Hr_Pos, "temperature_2m", Temps, NT);
            Read_JSON_Array10 (Body_Text, Hr_Pos, "precipitation_probability", Precip, NP);
            Read_JSON_Array10 (Body_Text, Hr_Pos, "wind_speed_10m", Winds, NW);
            for I in 1 .. Natural'Min (Max_Hourly, NT) loop
               City.Hourly (I).Temp_C10 := Temps (I);
               Any_Read := True;
            end loop;
            for I in 1 .. Natural'Min (Max_Hourly, NP) loop
               City.Hourly (I).Precip_Pct := Natural'Min (100, Natural'Max (0, Precip (I) / 10));
            end loop;
            if NP >= 1 then
               City.Precip_Pct := City.Hourly (1).Precip_Pct;
            end if;
            for I in 1 .. Natural'Min (Max_Hourly, NW) loop
               City.Hourly (I).Wind_Kph10 := Natural'Max (0, Winds (I));
            end loop;
         end;
      end if;

      if Day_Pos > 0 then
         declare
            Highs  : Int_Array (1 .. Max_Daily);
            Lows   : Int_Array (1 .. Max_Daily);
            Precip : Int_Array (1 .. Max_Daily);
            Winds  : Int_Array (1 .. Max_Daily);
            Codes  : Int_Array (1 .. Max_Daily);
            NH, NL, NP, NW, NC : Natural;
            Buf    : String (1 .. 24);
            BLen   : Natural;
         begin
            Read_JSON_Array10 (Body_Text, Day_Pos, "temperature_2m_max", Highs, NH);
            Read_JSON_Array10 (Body_Text, Day_Pos, "temperature_2m_min", Lows, NL);
            Read_JSON_Array10 (Body_Text, Day_Pos, "precipitation_probability_max", Precip, NP);
            Read_JSON_Array10 (Body_Text, Day_Pos, "wind_speed_10m_max", Winds, NW);
            Read_JSON_Array10 (Body_Text, Day_Pos, "weather_code", Codes, NC);
            for I in 1 .. Max_Daily loop
               if I <= NH then
                  City.Daily (I).High_C10 := Highs (I);
                  Any_Read := True;
               end if;
               if I <= NL then
                  City.Daily (I).Low_C10 := Lows (I);
               end if;
               if I <= NP then
                  City.Daily (I).Precip_Pct := Natural'Min (100, Natural'Max (0, Precip (I) / 10));
               end if;
               if I <= NW then
                  City.Daily (I).Wind_Kph10 := Natural'Max (0, Winds (I));
               end if;
               if I <= NC and then Codes (I) >= 0 then
                  City.Daily (I).WMO_Code := Codes (I) / 10;
                  City.Daily (I).Cond := WMO_To_Condition (City.Daily (I).WMO_Code);
               end if;
               Read_JSON_String_At (Body_Text, Day_Pos, "time", I, Buf, BLen);
               if BLen >= 10 then
                  City.Daily (I).ISO_Date := Buf (1 .. 10);
               end if;
            end loop;

            Read_JSON_String_At (Body_Text, Day_Pos, "sunrise", 1, Buf, BLen);
            if BLen >= 16 then
               City.Sunrise := Buf (12 .. 16);
            end if;
            Read_JSON_String_At (Body_Text, Day_Pos, "sunset", 1, Buf, BLen);
            if BLen >= 16 then
               City.Sunset := Buf (12 .. 16);
            end if;
         end;
      end if;

      if Any_Read then
         City.Freshness := Fresh_Live;
         City.Age_Minutes := 0;
         Success := True;
      end if;
   end Parse_Open_Meteo_JSON;

   ---------------------------------------------------------------------------
   --  HTTPS Request Path Builders
   ---------------------------------------------------------------------------
   function Format_Deg_E2 (E2 : Integer) return String is
      A : constant Natural := abs E2;
      Sign : constant String := (if E2 < 0 then "-" else "");
   begin
      return Sign & Int_Image (A / 100) & "." & Two_Digits (A mod 100);
   end Format_Deg_E2;

   function Open_Meteo_Path (City : City_Weather) return String is
   begin
      return "/v1/forecast?latitude=" & Format_Deg_E2 (City.Lat_E2)
        & "&longitude=" & Format_Deg_E2 (City.Lon_E2)
        & "&current=temperature_2m,relative_humidity_2m,apparent_temperature,"
        & "weather_code,surface_pressure,wind_speed_10m,wind_direction_10m,wind_gusts_10m"
        & "&hourly=temperature_2m,precipitation_probability,wind_speed_10m"
        & "&daily=weather_code,temperature_2m_max,temperature_2m_min,"
        & "precipitation_probability_max,wind_speed_10m_max,sunrise,sunset"
        & "&forecast_days=7&timezone=auto";
   end Open_Meteo_Path;

   function NOAA_METAR_Path (City : City_Weather) return String is
   begin
      return "/api/data/metar?ids=" & City.Aviation.ICAO & "&format=raw";
   end NOAA_METAR_Path;

   function NOAA_TAF_Path (City : City_Weather) return String is
   begin
      return "/api/data/taf?ids=" & City.Aviation.ICAO & "&format=raw";
   end NOAA_TAF_Path;

   ---------------------------------------------------------------------------
   --  Default Cities & Built-in City/ICAO Catalog
   ---------------------------------------------------------------------------
   procedure Set_Hour_Labels (City : in out City_Weather; Start_Hour : Natural) is
      H  : Natural;
   begin
      for I in Hour_Index loop
         H := (Start_Hour + I - 1) mod 24;
         if H = 0 then
            Copy_Bounded (City.Hourly (I).Hour_Label, City.Hourly (I).Hour_Len, "12 AM");
         elsif H < 12 then
            Copy_Bounded (City.Hourly (I).Hour_Label, City.Hourly (I).Hour_Len, Int_Image (H) & " AM");
         elsif H = 12 then
            Copy_Bounded (City.Hourly (I).Hour_Label, City.Hourly (I).Hour_Len, "12 PM");
         else
            Copy_Bounded (City.Hourly (I).Hour_Label, City.Hourly (I).Hour_Len, Int_Image (H - 12) & " PM");
         end if;
      end loop;
   end Set_Hour_Labels;

   procedure Set_Day
     (D          : out Daily_Forecast;
      ISO        : String;
      Label      : String;
      WMO        : Natural;
      Low_C10    : Integer;
      High_C10   : Integer;
      Precip_Pct : Natural;
      Wind_Kph10 : Natural;
      Wind_Deg   : Natural)
   is
   begin
      D.ISO_Date := ISO;
      Copy_Bounded (D.Day_Label, D.Day_Len, Label);
      D.WMO_Code := WMO;
      D.Cond := WMO_To_Condition (WMO);
      D.Low_C10 := Low_C10;
      D.High_C10 := High_C10;
      D.Precip_Pct := Precip_Pct;
      D.Wind_Kph10 := Wind_Kph10;
      D.Wind_Deg := Wind_Deg;
   end Set_Day;

   procedure Build_Denver (C : out City_Weather) is
      Ok : Boolean;
      --  24h curve in tenths of C matching 37F -> 53F -> 32F -> 48F
      Hr_T : constant array (Hour_Index) of Integer :=
        [28, 41, 63, 83, 96, 108, 117, 110, 88, 66, 46, 35,
         27, 21, 16, 12, 8, 5, 8, 22, 43, 66, 86, 94];
      Hr_P : constant array (Hour_Index) of Natural :=
        [0, 5, 5, 8, 12, 16, 20, 26, 32, 24, 15, 5,
         0, 0, 0, 5, 5, 5, 10, 12, 15, 20, 20, 18];
      Hr_W : constant array (Hour_Index) of Natural :=
        [145, 160, 175, 190, 210, 225, 240, 215, 180, 145, 120, 105,
         95, 90, 85, 80, 95, 110, 130, 145, 160, 175, 185, 170];
   begin
      Copy_Bounded (C.Name, C.Name_Len, "Denver, CO");
      C.Lat_E2 := 3974;
      C.Lon_E2 := -10499;
      C.Temp_C10 := 89;       --  48 F
      C.Feels_C10 := 67;      --  44 F
      C.Dew_C10 := -44;       --  24 F
      C.Humidity_Pct := 38;
      C.Precip_Pct := 10;
      C.Pressure_Hpa := 1021;
      Copy_Bounded (C.Pressure_Trend, C.Trend_Len, "Steady");
      C.Vis_Km10 := 161;      --  10.0 mi
      C.Wind_Kph10 := 145;    --  9 mph
      C.Gust_Kph10 := 241;    --  15 mph
      C.Wind_Deg := 315;      --  NW
      C.UV_Index := 3;
      C.AQI := 28;
      C.WMO_Code := 2;
      C.Cond := Cond_Partly_Cloudy;
      C.Sunrise := "07:14";
      C.Sunset := "16:37";
      C.Freshness := Fresh_Cached;
      C.Age_Minutes := 2;
      Copy_Bounded (C.Source_Tag, C.Source_Len, "Open-Meteo + NOAA AWC");

      Set_Hour_Labels (C, 11);
      for I in Hour_Index loop
         C.Hourly (I).Temp_C10 := Hr_T (I);
         C.Hourly (I).Precip_Pct := Hr_P (I);
         C.Hourly (I).Wind_Kph10 := Hr_W (I);
         C.Hourly (I).WMO_Code := 2;
      end loop;

      Set_Day (C.Daily (1), "2026-12-16", "Today - Wed Dec 16", 2,  -17, 117, 10, 145, 315);
      Set_Day (C.Daily (2), "2026-12-17", "Thu Dec 17",         0,   -6, 133,  5,  97, 180);
      Set_Day (C.Daily (3), "2026-12-18", "Fri Dec 18",        71,  -61,  22, 65, 225,   0);
      Set_Day (C.Daily (4), "2026-12-19", "Sat Dec 19",         1,  -78,  56,  0, 113, 270);
      Set_Day (C.Daily (5), "2026-12-20", "Sun Dec 20",         1,  -33,  94, 10, 129, 225);
      Set_Day (C.Daily (6), "2026-12-21", "Mon Dec 21",         2,  -11, 106, 20, 161, 270);
      Set_Day (C.Daily (7), "2026-12-22", "Tue Dec 22",        61,    6,  78, 55, 193, 315);

      C.Aviation.Elevation_Ft := 5434;
      Parse_METAR ("KDEN 161753Z 31508G13KT 10SM FEW065 SCT120 09/M04 A3015 RMK AO2 SLP211",
                   C.Aviation, Ok);
      Set_Raw_TAF (C.Aviation,
        "TAF KDEN 161720Z 1618/1724 31010KT P6SM FEW070 SCT120 FM170200 21007KT P6SM SCT100 FM171600 18009KT P6SM FEW090");
   end Build_Denver;

   procedure Build_Seattle (C : out City_Weather) is
      Ok : Boolean;
      Hr_T : constant array (Hour_Index) of Integer :=
        [72, 75, 79, 84, 86, 84, 80, 76, 72, 69, 65, 62,
         60, 58, 57, 56, 56, 58, 61, 64, 68, 72, 75, 78];
      Hr_P : constant array (Hour_Index) of Natural :=
        [65, 70, 75, 80, 85, 80, 75, 65, 55, 50, 45, 40,
         45, 50, 55, 60, 65, 70, 75, 70, 65, 60, 55, 50];
      Hr_W : constant array (Hour_Index) of Natural :=
        [195, 210, 220, 235, 240, 225, 210, 195, 180, 170, 160, 150,
         155, 160, 165, 175, 185, 195, 205, 210, 200, 190, 185, 180];
   begin
      Copy_Bounded (C.Name, C.Name_Len, "Seattle, WA");
      C.Lat_E2 := 4761;
      C.Lon_E2 := -12233;
      C.Temp_C10 := 78;       --  46 F
      C.Feels_C10 := 55;      --  42 F
      C.Dew_C10 := 61;        --  43 F
      C.Humidity_Pct := 88;
      C.Precip_Pct := 75;
      C.Pressure_Hpa := 1008;
      Copy_Bounded (C.Pressure_Trend, C.Trend_Len, "Falling");
      C.Vis_Km10 := 64;       --  4.0 mi (MVFR!)
      C.Wind_Kph10 := 210;    --  13 mph
      C.Gust_Kph10 := 322;    --  20 mph
      C.Wind_Deg := 195;      --  S
      C.UV_Index := 1;
      C.AQI := 19;
      C.WMO_Code := 61;
      C.Cond := Cond_Rain;
      C.Sunrise := "07:53";
      C.Sunset := "16:19";
      C.Freshness := Fresh_Cached;
      C.Age_Minutes := 4;
      Copy_Bounded (C.Source_Tag, C.Source_Len, "Open-Meteo + NOAA AWC");

      Set_Hour_Labels (C, 10);
      for I in Hour_Index loop
         C.Hourly (I).Temp_C10 := Hr_T (I);
         C.Hourly (I).Precip_Pct := Hr_P (I);
         C.Hourly (I).Wind_Kph10 := Hr_W (I);
         C.Hourly (I).WMO_Code := 61;
      end loop;

      Set_Day (C.Daily (1), "2026-12-16", "Today - Wed Dec 16", 61, 56,  89, 75, 210, 195);
      Set_Day (C.Daily (2), "2026-12-17", "Thu Dec 17",        63, 50,  83, 85, 241, 200);
      Set_Day (C.Daily (3), "2026-12-18", "Fri Dec 18",        51, 44,  78, 55, 161, 210);
      Set_Day (C.Daily (4), "2026-12-19", "Sat Dec 19",         3, 39,  72, 30, 129, 180);
      Set_Day (C.Daily (5), "2026-12-20", "Sun Dec 20",         2, 33,  78, 20, 113, 170);
      Set_Day (C.Daily (6), "2026-12-21", "Mon Dec 21",        61, 44,  83, 70, 193, 190);
      Set_Day (C.Daily (7), "2026-12-22", "Tue Dec 22",        65, 50,  89, 90, 274, 205);

      C.Aviation.Elevation_Ft := 433;
      Parse_METAR ("KSEA 161753Z 19511G17KT 4SM -RA BR BKN018 OVC026 08/06 A2977 RMK AO2",
                   C.Aviation, Ok);
      Set_Raw_TAF (C.Aviation,
        "TAF KSEA 161730Z 1618/1724 19012G19KT 4SM -RA BR BKN016 OVC024 FM170600 20010KT 6SM -DZ OVC022");
   end Build_Seattle;

   procedure Build_Austin (C : out City_Weather) is
      Ok : Boolean;
      Hr_T : constant array (Hour_Index) of Integer :=
        [185, 201, 214, 222, 228, 224, 212, 194, 176, 162, 150, 141,
         134, 128, 124, 121, 120, 126, 138, 152, 168, 182, 196, 208];
      Hr_P : constant array (Hour_Index) of Natural :=
        [0, 0, 0, 5, 5, 5, 5, 0, 0, 0, 0, 0,
         0, 0, 0, 0, 5, 5, 5, 5, 0, 0, 0, 0];
      Hr_W : constant array (Hour_Index) of Natural :=
        [110, 125, 135, 145, 150, 145, 130, 115, 100, 95, 90, 85,
         80, 80, 75, 80, 85, 95, 105, 115, 125, 135, 140, 130];
   begin
      Copy_Bounded (C.Name, C.Name_Len, "Austin, TX");
      C.Lat_E2 := 3027;
      C.Lon_E2 := -9774;
      C.Temp_C10 := 211;      --  70 F
      C.Feels_C10 := 211;
      C.Dew_C10 := 105;       --  51 F
      C.Humidity_Pct := 50;
      C.Precip_Pct := 5;
      C.Pressure_Hpa := 1018;
      Copy_Bounded (C.Pressure_Trend, C.Trend_Len, "Steady");
      C.Vis_Km10 := 161;
      C.Wind_Kph10 := 129;    --  8 mph
      C.Gust_Kph10 := 193;
      C.Wind_Deg := 165;      --  S
      C.UV_Index := 6;
      C.AQI := 34;
      C.WMO_Code := 0;
      C.Cond := Cond_Clear;
      C.Sunrise := "07:17";
      C.Sunset := "17:34";
      C.Freshness := Fresh_Cached;
      C.Age_Minutes := 1;
      Copy_Bounded (C.Source_Tag, C.Source_Len, "Open-Meteo + NOAA AWC");

      Set_Hour_Labels (C, 12);
      for I in Hour_Index loop
         C.Hourly (I).Temp_C10 := Hr_T (I);
         C.Hourly (I).Precip_Pct := Hr_P (I);
         C.Hourly (I).Wind_Kph10 := Hr_W (I);
         C.Hourly (I).WMO_Code := 0;
      end loop;

      Set_Day (C.Daily (1), "2026-12-16", "Today - Wed Dec 16",  0, 122, 228,  5, 129, 165);
      Set_Day (C.Daily (2), "2026-12-17", "Thu Dec 17",          1, 133, 239, 10, 145, 175);
      Set_Day (C.Daily (3), "2026-12-18", "Fri Dec 18",          2, 111, 206, 25, 193, 350);
      Set_Day (C.Daily (4), "2026-12-19", "Sat Dec 19",         95,  89, 172, 70, 257, 340);
      Set_Day (C.Daily (5), "2026-12-20", "Sun Dec 20",          0,  67, 183,  0, 113, 180);
      Set_Day (C.Daily (6), "2026-12-21", "Mon Dec 21",          0,  83, 200,  0, 129, 160);
      Set_Day (C.Daily (7), "2026-12-22", "Tue Dec 22",          2, 100, 211, 15, 145, 170);

      C.Aviation.Elevation_Ft := 542;
      Parse_METAR ("KAUS 161753Z 16507KT 10SM CLR 21/11 A3006 RMK AO2", C.Aviation, Ok);
      Set_Raw_TAF (C.Aviation,
        "TAF KAUS 161735Z 1618/1724 17008KT P6SM SKC FM170300 16005KT P6SM FEW045");
   end Build_Austin;

   procedure Build_New_York (C : out City_Weather) is
      Ok : Boolean;
      Hr_T : constant array (Hour_Index) of Integer :=
        [34, 41, 46, 50, 48, 42, 35, 28, 22, 18, 15, 12,
         10, 8, 7, 6, 8, 12, 18, 25, 32, 38, 44, 48];
      Hr_P : constant array (Hour_Index) of Natural :=
        [15, 15, 20, 25, 30, 35, 30, 20, 15, 10, 10, 10,
         5, 5, 5, 10, 15, 20, 25, 30, 25, 20, 15, 15];
      Hr_W : constant array (Hour_Index) of Natural :=
        [225, 240, 255, 260, 250, 235, 220, 205, 190, 180, 170, 165,
         160, 155, 160, 170, 180, 195, 210, 220, 230, 235, 225, 215];
   begin
      Copy_Bounded (C.Name, C.Name_Len, "New York, NY");
      C.Lat_E2 := 4071;
      C.Lon_E2 := -7401;
      C.Temp_C10 := 44;       --  40 F
      C.Feels_C10 := 6;       --  33 F
      C.Dew_C10 := -28;
      C.Humidity_Pct := 58;
      C.Precip_Pct := 20;
      C.Pressure_Hpa := 1015;
      Copy_Bounded (C.Pressure_Trend, C.Trend_Len, "Rising");
      C.Vis_Km10 := 161;
      C.Wind_Kph10 := 241;    --  15 mph
      C.Gust_Kph10 := 354;    --  22 mph
      C.Wind_Deg := 290;      --  W/NW
      C.UV_Index := 2;
      C.AQI := 31;
      C.WMO_Code := 3;
      C.Cond := Cond_Overcast;
      C.Sunrise := "07:13";
      C.Sunset := "16:29";
      C.Freshness := Fresh_Cached;
      C.Age_Minutes := 3;
      Copy_Bounded (C.Source_Tag, C.Source_Len, "Open-Meteo + NOAA AWC");

      Set_Hour_Labels (C, 13);
      for I in Hour_Index loop
         C.Hourly (I).Temp_C10 := Hr_T (I);
         C.Hourly (I).Precip_Pct := Hr_P (I);
         C.Hourly (I).Wind_Kph10 := Hr_W (I);
         C.Hourly (I).WMO_Code := 3;
      end loop;

      Set_Day (C.Daily (1), "2026-12-16", "Today - Wed Dec 16",  3,   6,  50, 20, 241, 290);
      Set_Day (C.Daily (2), "2026-12-17", "Thu Dec 17",          2,  -6,  44, 10, 177, 300);
      Set_Day (C.Daily (3), "2026-12-18", "Fri Dec 18",         61,  11,  67, 65, 225, 190);
      Set_Day (C.Daily (4), "2026-12-19", "Sat Dec 19",         71, -22,  28, 50, 257, 320);
      Set_Day (C.Daily (5), "2026-12-20", "Sun Dec 20",          0, -33,  33,  0, 145, 290);
      Set_Day (C.Daily (6), "2026-12-21", "Mon Dec 21",          1, -17,  50,  5, 129, 250);
      Set_Day (C.Daily (7), "2026-12-22", "Tue Dec 22",          2,   0,  61, 15, 161, 230);

      C.Aviation.Elevation_Ft := 13;
      Parse_METAR ("KJFK 161751Z 29013G19KT 10SM BKN042 OVC060 04/M03 A2997 RMK AO2",
                   C.Aviation, Ok);
      Set_Raw_TAF (C.Aviation,
        "TAF KJFK 161730Z 1618/1724 29014G21KT P6SM BKN045 FM170100 30010KT P6SM SCT050");
   end Build_New_York;

   procedure Build_Tokyo (C : out City_Weather) is
      Ok : Boolean;
      Hr_T : constant array (Hour_Index) of Integer :=
        [68, 65, 62, 60, 58, 57, 59, 64, 72, 84, 96, 108,
         116, 121, 122, 118, 110, 100, 92, 86, 81, 77, 74, 71];
      Hr_P : constant array (Hour_Index) of Natural :=
        [0, 0, 0, 0, 0, 5, 5, 5, 5, 0, 0, 0,
         0, 0, 0, 0, 5, 5, 5, 5, 5, 0, 0, 0];
      Hr_W : constant array (Hour_Index) of Natural :=
        [130, 125, 120, 115, 110, 115, 125, 140, 155, 165, 175, 180,
         185, 180, 170, 160, 150, 145, 140, 135, 130, 125, 120, 120];
   begin
      Copy_Bounded (C.Name, C.Name_Len, "Tokyo, JP");
      C.Lat_E2 := 3568;
      C.Lon_E2 := 13969;
      C.Temp_C10 := 111;      --  52 F
      C.Feels_C10 := 100;
      C.Dew_C10 := 22;
      C.Humidity_Pct := 54;
      C.Precip_Pct := 5;
      C.Pressure_Hpa := 1024;
      Copy_Bounded (C.Pressure_Trend, C.Trend_Len, "Steady");
      C.Vis_Km10 := 161;
      C.Wind_Kph10 := 161;    --  10 mph
      C.Gust_Kph10 := 225;
      C.Wind_Deg := 35;       --  NE
      C.UV_Index := 4;
      C.AQI := 24;
      C.WMO_Code := 1;
      C.Cond := Cond_Mostly_Clear;
      C.Sunrise := "06:44";
      C.Sunset := "16:30";
      C.Freshness := Fresh_Cached;
      C.Age_Minutes := 5;
      Copy_Bounded (C.Source_Tag, C.Source_Len, "Open-Meteo + NOAA AWC");

      Set_Hour_Labels (C, 3);
      for I in Hour_Index loop
         C.Hourly (I).Temp_C10 := Hr_T (I);
         C.Hourly (I).Precip_Pct := Hr_P (I);
         C.Hourly (I).Wind_Kph10 := Hr_W (I);
         C.Hourly (I).WMO_Code := 1;
      end loop;

      Set_Day (C.Daily (1), "2026-12-16", "Today - Wed Dec 16",  1, 56, 122,  5, 161,  35);
      Set_Day (C.Daily (2), "2026-12-17", "Thu Dec 17",          0, 50, 128,  0, 129,  45);
      Set_Day (C.Daily (3), "2026-12-18", "Fri Dec 18",          2, 61, 133, 15, 145,  60);
      Set_Day (C.Daily (4), "2026-12-19", "Sat Dec 19",         61, 72, 117, 65, 225,  20);
      Set_Day (C.Daily (5), "2026-12-20", "Sun Dec 20",          0, 44, 111,  5, 193, 330);
      Set_Day (C.Daily (6), "2026-12-21", "Mon Dec 21",          0, 39, 117,  0, 113, 350);
      Set_Day (C.Daily (7), "2026-12-22", "Tue Dec 22",          1, 50, 122, 10, 129,  25);

      C.Aviation.Elevation_Ft := 35;
      Parse_METAR ("RJTT 161730Z 03509KT 9999 FEW040 11/02 Q1024 NOSIG", C.Aviation, Ok);
      Set_Raw_TAF (C.Aviation,
        "TAF RJTT 161700Z 1618/1724 03010KT 9999 FEW040 BECMG 1703/1705 06012KT");
   end Build_Tokyo;

   procedure Init_Default (S : out Weather_State; Seed_Demo : Boolean := False) is
   begin
      S.Active_City := 1;
      S.Units := Units_Imperial;
      S.Chart := Chart_Temperature;
      S.Selected_Day := 1;
      S.Hovered_Hour := 0;
      S.Last_Revision := 1;
      Build_Denver (S.Cities (1));
      if Seed_Demo then
         S.Count := 5;
         Build_Seattle (S.Cities (2));
         Build_Austin (S.Cities (3));
         Build_New_York (S.Cities (4));
         Build_Tokyo (S.Cities (5));
      else
         S.Count := 1;
      end if;
   end Init_Default;

   procedure Select_City (S : in out Weather_State; Idx : City_Index) is
   begin
      if Idx <= S.Count then
         S.Active_City := Idx;
         S.Selected_Day := 1;
         S.Hovered_Hour := 0;
         S.Last_Revision := S.Last_Revision + 1;
      end if;
   end Select_City;

   procedure Next_City (S : in out Weather_State) is
   begin
      if S.Count = 0 then
         return;
      end if;
      if S.Active_City >= S.Count then
         Select_City (S, 1);
      else
         Select_City (S, S.Active_City + 1);
      end if;
   end Next_City;

   procedure Prev_City (S : in out Weather_State) is
   begin
      if S.Count = 0 then
         return;
      end if;
      if S.Active_City = 1 then
         Select_City (S, S.Count);
      else
         Select_City (S, S.Active_City - 1);
      end if;
   end Prev_City;

   procedure Toggle_Units (S : in out Weather_State) is
   begin
      if S.Units = Units_Imperial then
         S.Units := Units_Metric;
      else
         S.Units := Units_Imperial;
      end if;
      S.Last_Revision := S.Last_Revision + 1;
   end Toggle_Units;

   procedure Set_Units (S : in out Weather_State; U : Unit_System) is
   begin
      if S.Units /= U then
         S.Units := U;
         S.Last_Revision := S.Last_Revision + 1;
      end if;
   end Set_Units;

   procedure Set_Chart (S : in out Weather_State; M : Chart_Mode) is
   begin
      if S.Chart /= M then
         S.Chart := M;
         S.Last_Revision := S.Last_Revision + 1;
      end if;
   end Set_Chart;

   function Find_City (S : Weather_State; Query : String) return Natural is
      Q : constant String := Trim_Spaces (Query);
   begin
      if Q'Length = 0 then
         return 0;
      end if;
      for I in 1 .. S.Count loop
         if Contains_CI (S.Cities (I).Name (1 .. S.Cities (I).Name_Len), Q)
           or else Contains_CI (S.Cities (I).Aviation.ICAO, Q)
         then
            return I;
         end if;
      end loop;
      return 0;
   end Find_City;

   --  Built-in catalog of popular cities + ICAO stations for instant Add City.
   type Catalog_Entry is record
      Name         : String (1 .. 24);
      Name_Len     : Natural;
      ICAO         : String (1 .. 4);
      Lat_E2       : Integer;
      Lon_E2       : Integer;
      Elev_Ft      : Integer;
      Base_Temp_C10 : Integer;
      WMO          : Natural;
      Wind_Kph10   : Natural;
      Wind_Deg     : Natural;
      Humidity     : Natural;
      Precip       : Natural;
   end record;

   function Make_Cat
     (N : String; ICAO : String; Lat, Lon, Elev, T10 : Integer;
      WMO, Wind, Deg, Hum, Prec : Natural) return Catalog_Entry
   is
      R : Catalog_Entry := (Name => [others => ' '], Name_Len => 0, ICAO => ICAO,
                            Lat_E2 => Lat, Lon_E2 => Lon, Elev_Ft => Elev,
                            Base_Temp_C10 => T10, WMO => WMO, Wind_Kph10 => Wind,
                            Wind_Deg => Deg, Humidity => Hum, Precip => Prec);
   begin
      Copy_Bounded (R.Name, R.Name_Len, N);
      return R;
   end Make_Cat;

   Catalog : constant array (1 .. 14) of Catalog_Entry :=
     [Make_Cat ("Chicago, IL",       "KORD",  4188,  -8763,  672,  -15,  3, 255, 295, 68, 25),
      Make_Cat ("Boston, MA",        "KBOS",  4236,  -7106,   20,   22,  2, 210, 280, 62, 15),
      Make_Cat ("Miami, FL",         "KMIA",  2576,  -8019,    8,  256,  1, 175, 110, 72, 15),
      Make_Cat ("San Francisco, CA", "KSFO",  3777, -12242,   13,  133, 45, 190, 285, 82, 20),
      Make_Cat ("Anchorage, AK",     "PANC",  6122, -14990,  152,  -89, 71, 115,  25, 78, 55),
      Make_Cat ("Phoenix, AZ",       "KPHX",  3345, -11207, 1135,  194,  0,  95, 120, 26,  0),
      Make_Cat ("Salt Lake City, UT","KSLC",  4076, -11189, 4227,   33,  2, 130, 320, 52, 15),
      Make_Cat ("Atlanta, GA",       "KATL",  3375,  -8439, 1026,  128,  1, 120, 220, 55, 10),
      Make_Cat ("Dallas, TX",        "KDFW",  3278,  -9680,  607,  167,  0, 160, 175, 48,  5),
      Make_Cat ("Minneapolis, MN",   "KMSP",  4498,  -9327,  841,  -67, 71, 210, 315, 74, 45),
      Make_Cat ("London, UK",        "EGLL",  5151,    -13,   83,   72, 51, 185, 240, 84, 55),
      Make_Cat ("Paris, FR",         "LFPG",  4886,    235,  392,   67,  3, 145, 225, 79, 30),
      Make_Cat ("Zurich, CH",        "LSZH",  4737,    854, 1416,   17, 45,  95,  60, 88, 25),
      Make_Cat ("Honolulu, HI",      "PHNL",  2131, -15786,   13,  267,  1, 225,  65, 64, 10)];

   procedure Populate_From_Catalog (C : out City_Weather; E : Catalog_Entry) is
      Ok : Boolean;
      Deg_Str : constant String :=
        Int_Image ((E.Wind_Deg / 100) mod 10) & Int_Image ((E.Wind_Deg / 10) mod 10) & "0";
      Kt_Val : constant Natural := Natural'Max (3, (E.Wind_Kph10 * 54 + 500) / 1000);
      Kt_Str : constant String := Two_Digits (Kt_Val);
      T_C    : constant Integer := C10_To_C_Rounded (E.Base_Temp_C10);
      D_C    : constant Integer := T_C - (if E.Humidity >= 80 then 2 else 7);
      T_Str  : constant String := (if T_C < 0 then "M" & Two_Digits (abs T_C) else Two_Digits (T_C));
      D_Str  : constant String := (if D_C < 0 then "M" & Two_Digits (abs D_C) else Two_Digits (D_C));
      Sky_S  : constant String :=
        (if E.WMO = 0 then "CLR"
         elsif E.WMO = 45 then "OVC008"
         elsif E.WMO >= 51 then "BKN022"
         else "FEW055");
      Vis_S  : constant String :=
        (if E.WMO = 45 then "2SM BR" elsif E.WMO >= 51 then "5SM -RA" else "10SM");
   begin
      Copy_Bounded (C.Name, C.Name_Len, E.Name (1 .. E.Name_Len));
      C.Lat_E2 := E.Lat_E2;
      C.Lon_E2 := E.Lon_E2;
      C.Temp_C10 := E.Base_Temp_C10;
      C.Feels_C10 := E.Base_Temp_C10 - 15;
      C.Dew_C10 := D_C * 10;
      C.Humidity_Pct := E.Humidity;
      C.Precip_Pct := E.Precip;
      C.Pressure_Hpa := 1016;
      Copy_Bounded (C.Pressure_Trend, C.Trend_Len, "Steady");
      C.Vis_Km10 := (if E.WMO = 45 then 32 else 161);
      C.Wind_Kph10 := E.Wind_Kph10;
      C.Gust_Kph10 := E.Wind_Kph10 + 65;
      C.Wind_Deg := E.Wind_Deg;
      C.UV_Index := (if E.WMO <= 1 then 4 else 2);
      C.AQI := 26;
      C.WMO_Code := E.WMO;
      C.Cond := WMO_To_Condition (E.WMO);
      C.Sunrise := "07:20";
      C.Sunset := "16:40";
      C.Freshness := Fresh_Cached;
      C.Age_Minutes := 0;
      Copy_Bounded (C.Source_Tag, C.Source_Len, "Open-Meteo + NOAA AWC");

      Set_Hour_Labels (C, 11);
      for I in Hour_Index loop
         --  Smooth diurnal wave around Base_Temp_C10.
         declare
            Wave : constant Integer :=
              (if I <= 7 then (I - 1) * 6
               elsif I <= 17 then (17 - I) * 4 - 15
               else (I - 17) * 5 - 15);
         begin
            C.Hourly (I).Temp_C10 := E.Base_Temp_C10 + Wave;
            C.Hourly (I).Precip_Pct := Natural'Min (100, E.Precip + ((I * 7) mod 15));
            C.Hourly (I).Wind_Kph10 := E.Wind_Kph10 + ((I * 11) mod 40);
            C.Hourly (I).WMO_Code := E.WMO;
         end;
      end loop;

      Set_Day (C.Daily (1), "2026-12-16", "Today - Wed Dec 16", E.WMO, E.Base_Temp_C10 - 45, E.Base_Temp_C10 + 35, E.Precip, E.Wind_Kph10, E.Wind_Deg);
      Set_Day (C.Daily (2), "2026-12-17", "Thu Dec 17",         1,     E.Base_Temp_C10 - 35, E.Base_Temp_C10 + 45, 10,       E.Wind_Kph10 - 15, E.Wind_Deg);
      Set_Day (C.Daily (3), "2026-12-18", "Fri Dec 18",         2,     E.Base_Temp_C10 - 40, E.Base_Temp_C10 + 25, 25,       E.Wind_Kph10 + 20, (E.Wind_Deg + 30) mod 360);
      Set_Day (C.Daily (4), "2026-12-19", "Sat Dec 19",         E.WMO, E.Base_Temp_C10 - 50, E.Base_Temp_C10 + 20, E.Precip, E.Wind_Kph10 + 30, (E.Wind_Deg + 45) mod 360);
      Set_Day (C.Daily (5), "2026-12-20", "Sun Dec 20",         0,     E.Base_Temp_C10 - 45, E.Base_Temp_C10 + 35,  5,       E.Wind_Kph10,      E.Wind_Deg);
      Set_Day (C.Daily (6), "2026-12-21", "Mon Dec 21",         1,     E.Base_Temp_C10 - 30, E.Base_Temp_C10 + 40, 10,       E.Wind_Kph10,      E.Wind_Deg);
      Set_Day (C.Daily (7), "2026-12-22", "Tue Dec 22",         2,     E.Base_Temp_C10 - 25, E.Base_Temp_C10 + 45, 20,       E.Wind_Kph10 + 15, E.Wind_Deg);

      C.Aviation.Elevation_Ft := E.Elev_Ft;
      Parse_METAR (E.ICAO & " 161753Z " & Deg_Str & Kt_Str & "KT " & Vis_S & " " & Sky_S
                   & " " & T_Str & "/" & D_Str & " A3000 RMK AO2",
                   C.Aviation, Ok);
      Set_Raw_TAF (C.Aviation,
        "TAF " & E.ICAO & " 161730Z 1618/1724 " & Deg_Str & Kt_Str & "KT " & Vis_S & " " & Sky_S);
   end Populate_From_Catalog;

   procedure Add_City_By_Query
     (S            : in out Weather_State;
      Query        : String;
      Added        : out Boolean;
      Selected_Idx : out City_Index)
   is
      Q        : constant String := Trim_Spaces (Query);
      Existing : constant Natural := Find_City (S, Q);
   begin
      Added := False;
      Selected_Idx := S.Active_City;
      if Q'Length = 0 then
         return;
      end if;

      if Existing > 0 then
         Select_City (S, Existing);
         Selected_Idx := Existing;
         Added := True;
         return;
      end if;

      if S.Count = Max_Cities then
         return;
      end if;

      --  Check built-in city / ICAO catalog first.
      for E of Catalog loop
         if Contains_CI (E.Name (1 .. E.Name_Len), Q) or else Contains_CI (E.ICAO, Q) then
            S.Count := S.Count + 1;
            Populate_From_Catalog (S.Cities (S.Count), E);
            Select_City (S, S.Count);
            Selected_Idx := S.Count;
            Added := True;
            return;
         end if;
      end loop;

      --  Check CuBit.Location (any 5-digit US ZIP code, major US/world city, or ICAO).
      declare
         Loc    : CuBit.Location.Location_Record;
         Loc_OK : Boolean := False;
      begin
         CuBit.Location.Resolve_Query (Q, Loc, Loc_OK);
         if Loc_OK then
            declare
               Loc_Chg : Boolean := False;
            begin
               Apply_System_Location (S, Loc, Loc_Chg);
               pragma Unreferenced (Loc_Chg);
               Selected_Idx := S.Active_City;
               Added := True;
               return;
            end;
         end if;
      end;

      --  Support explicit "Name|lat_e2|lon_e2|ICAO" or custom city name fallback.
      declare
         Bars : array (1 .. 3) of Natural := [0, 0, 0];
         B_Cnt : Natural := 0;
      begin
         for I in Q'Range loop
            if Q (I) = '|' and then B_Cnt < 3 then
               B_Cnt := B_Cnt + 1;
               Bars (B_Cnt) := I;
            end if;
         end loop;
         S.Count := S.Count + 1;
         Populate_From_Catalog (S.Cities (S.Count), Catalog (1));
         if B_Cnt = 3 and then Bars (1) > Q'First and then Bars (3) < Q'Last then
            declare
               P1 : Positive := Bars (1) + 1;
               P2 : Positive := Bars (2) + 1;
               Lat_V, Lon_V : Integer;
               Ok1, Ok2 : Boolean;
               ICAO_S : constant String := Trim_Spaces (Q (Bars (3) + 1 .. Q'Last));
            begin
               Copy_Bounded (S.Cities (S.Count).Name, S.Cities (S.Count).Name_Len,
                             Trim_Spaces (Q (Q'First .. Bars (1) - 1)));
               Parse_Fixed10 (Q (Bars (1) + 1 .. Bars (2) - 1), P1, Lat_V, Ok1);
               Parse_Fixed10 (Q (Bars (2) + 1 .. Bars (3) - 1), P2, Lon_V, Ok2);
               if Ok1 then
                  S.Cities (S.Count).Lat_E2 := Lat_V * 10;
               end if;
               if Ok2 then
                  S.Cities (S.Count).Lon_E2 := Lon_V * 10;
               end if;
               if ICAO_S'Length = 4 then
                  for K in 0 .. 3 loop
                     S.Cities (S.Count).Aviation.ICAO (1 + K) := To_Upper_ASCII (ICAO_S (ICAO_S'First + K));
                  end loop;
               end if;
            end;
         else
            Copy_Bounded (S.Cities (S.Count).Name, S.Cities (S.Count).Name_Len, Q);
         end if;
         Select_City (S, S.Count);
         Selected_Idx := S.Count;
         Added := True;
      end;
   end Add_City_By_Query;

   procedure Apply_System_Location
     (S       : in out Weather_State;
      Loc     : CuBit.Location.Location_Record;
      Changed : out Boolean)
   is
      Loc_Name : constant String := CuBit.Location.Name_Text (Loc);
      Found    : Natural := 0;
   begin
      Changed := False;
      if not Loc.Valid or else Loc_Name'Length = 0 then
         return;
      end if;

      Found := Find_City (S, Loc_Name);
      if Found = 0 then
         Found := Find_City (S, Loc.ICAO);
      end if;

      if Found >= 1 and then Found <= S.Count then
         declare
            C : City_Weather renames S.Cities (Found);
            Prev_Active : constant City_Index := S.Active_City;
            Prev_Lat    : constant Integer := C.Lat_E2;
            Prev_Lon    : constant Integer := C.Lon_E2;
         begin
            Copy_Bounded (C.Name, C.Name_Len, Loc_Name);
            C.Lat_E2 := Loc.Lat_E2;
            C.Lon_E2 := Loc.Lon_E2;
            C.Aviation.ICAO := Loc.ICAO;
            Select_City (S, Found);
            Changed := Prev_Active /= Found or else Prev_Lat /= Loc.Lat_E2 or else Prev_Lon /= Loc.Lon_E2;
            return;
         end;
      end if;

      --  Add a new slot (or replace the last slot if full)
      declare
         Slot : City_Index;
      begin
         if S.Count < Max_Cities then
            S.Count := S.Count + 1;
            Slot := S.Count;
         else
            Slot := Max_Cities;
         end if;
         Populate_From_Catalog (S.Cities (Slot), Catalog (1));
         Copy_Bounded (S.Cities (Slot).Name, S.Cities (Slot).Name_Len, Loc_Name);
         S.Cities (Slot).Lat_E2 := Loc.Lat_E2;
         S.Cities (Slot).Lon_E2 := Loc.Lon_E2;
         S.Cities (Slot).Aviation.ICAO := Loc.ICAO;
         Select_City (S, Slot);
         Changed := True;
      end;
   end Apply_System_Location;
end Weather_Model;
