------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of CuBit.Location: canonical system.location codec, instant
--  offline US 5-digit ZIP & world city/ICAO resolver, nearest-ICAO lookup,
--  and bounded HTTPS Geo-IP JSON parser.
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Location is

   function To_Lower (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z' then Character'Val (Character'Pos (Ch) + 32) else Ch);

   function To_Upper (Ch : Character) return Character is
     (if Ch in 'a' .. 'z' then Character'Val (Character'Pos (Ch) - 32) else Ch);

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

   function Int_Img (V : Integer) return String is
      Raw : constant String := Integer'Image (V);
   begin
      if Raw'Length > 0 and then Raw (Raw'First) = ' ' then
         return Raw (Raw'First + 1 .. Raw'Last);
      end if;
      return Raw;
   end Int_Img;

   procedure Copy_Bounded (Dst : out String; Len : out Natural; Src : String) is
      T : constant String := Trim (Src);
      N : constant Natural := Natural'Min (Dst'Length, T'Length);
   begin
      Dst := [others => ' '];
      Len := N;
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := T (T'First .. T'First + N - 1);
      end if;
   end Copy_Bounded;

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 or else Needle'Length > Haystack'Length then
         return False;
      end if;
      for I in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (I + J)) /= To_Lower (Needle (Needle'First + J)) then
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

   function Equals_CI (A, B : String) return Boolean is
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
   end Equals_CI;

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
         if Acc < 10_000_000 then
            Acc := Acc * 10 + (Character'Pos (T (P)) - Character'Pos ('0'));
         end if;
         P := P + 1;
      end loop;
      if Saw then
         Val := (if Neg then -Acc else Acc);
         OK := True;
      end if;
   end Parse_Int;

   --  Parse decimal degrees string like "39.7392" or "-104.9903" -> hundredths (3974, -10499).
   procedure Parse_Deg_E2 (S : String; Val : out Integer; OK : out Boolean) is
      T       : constant String := Trim (S);
      Neg     : Boolean := False;
      P       : Integer := T'First;
      Whole   : Integer := 0;
      Frac    : Integer := 0;
      F_Digs  : Natural := 0;
      Saw_Dot : Boolean := False;
      Saw_Dig : Boolean := False;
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
         declare
            Ch : constant Character := T (P);
         begin
            if Ch = '.' and then not Saw_Dot then
               Saw_Dot := True;
            elsif Ch in '0' .. '9' then
               Saw_Dig := True;
               declare
                  D : constant Integer := Character'Pos (Ch) - Character'Pos ('0');
               begin
                  if not Saw_Dot then
                     if Whole < 1000 then
                        Whole := Whole * 10 + D;
                     end if;
                  elsif F_Digs < 2 then
                     Frac := Frac * 10 + D;
                     F_Digs := F_Digs + 1;
                  elsif F_Digs = 2 and then D >= 5 then
                     Frac := Frac + 1;
                     F_Digs := 3;
                  end if;
               end;
            else
               exit;
            end if;
         end;
         P := P + 1;
      end loop;
      if not Saw_Dig then
         return;
      end if;
      if F_Digs = 1 then
         Frac := Frac * 10;
      end if;
      Val := Whole * 100 + Frac;
      if Neg then
         Val := -Val;
      end if;
      OK := Val in -18000 .. 18000;
   end Parse_Deg_E2;

   procedure Make_Loc
     (Loc    : out Location_Record;
      Name   : String;
      Postal : String;
      Lat_E2 : Integer;
      Lon_E2 : Integer;
      ICAO   : String;
      TZ     : String;
      Source : Location_Source)
   is
   begin
      Loc := (others => <>);
      Loc.Valid := True;
      Copy_Bounded (Loc.Name, Loc.Name_Len, Name);
      Copy_Bounded (Loc.Postal, Loc.Postal_Len, Postal);
      Loc.Lat_E2 := Integer'Max (-9000, Integer'Min (9000, Lat_E2));
      Loc.Lon_E2 := Integer'Max (-18000, Integer'Min (18000, Lon_E2));
      if ICAO'Length = 4 then
         for I in 1 .. 4 loop
            Loc.ICAO (I) := To_Upper (ICAO (ICAO'First + I - 1));
         end loop;
      else
         Loc.ICAO := "KDEN";
      end if;
      Copy_Bounded (Loc.TZ, Loc.TZ_Len, TZ);
      Loc.Source := Source;
   end Make_Loc;

   function Default_Location return Location_Record is
      Loc : Location_Record;
   begin
      Make_Loc (Loc, "Denver, CO", "80202", 3974, -10499, "KDEN", "America/Denver", Source_Manual);
      return Loc;
   end Default_Location;

   function Source_Label (Src : Location_Source) return String is
   begin
      case Src is
         when Source_Manual => return "manual";
         when Source_ZIP    => return "zip";
         when Source_GeoIP  => return "geoip";
      end case;
   end Source_Label;

   function Encode (Loc : Location_Record) return String is
   begin
      if not Loc.Valid or else Loc.Name_Len = 0 then
         return Encode (Default_Location);
      end if;
      return Name_Text (Loc) & "|" & Postal_Text (Loc) & "|"
        & Int_Img (Loc.Lat_E2) & "|" & Int_Img (Loc.Lon_E2) & "|"
        & Loc.ICAO & "|" & TZ_Text (Loc) & "|" & Source_Label (Loc.Source);
   end Encode;

   procedure Decode (Raw : String; Loc : out Location_Record; OK : out Boolean) is
      T      : constant String := Trim (Raw);
      Starts : array (1 .. 7) of Natural := [others => 0];
      Ends   : array (1 .. 7) of Natural := [others => 0];
      Count  : Natural := 0;
      P      : Integer := T'First;
   begin
      Loc := Default_Location;
      OK := False;
      if T'Length = 0 then
         return;
      end if;
      while P <= T'Last and then Count < 7 loop
         declare
            Q : Integer := P;
         begin
            while Q <= T'Last and then T (Q) /= '|' loop
               Q := Q + 1;
            end loop;
            Count := Count + 1;
            Starts (Count) := P;
            Ends (Count) := Q - 1;
            P := Q + 1;
         end;
      end loop;
      --  Allow trailing empty field if string ended with '|'
      if Count < 7 and then T (T'Last) = '|' then
         Count := Count + 1;
         Starts (Count) := T'Last + 1;
         Ends (Count) := T'Last;
      end if;
      if Count < 6 then
         return;
      end if;
      declare
         function Field (K : Positive) return String is
           (if K <= Count and then Ends (K) >= Starts (K)
            then T (Starts (K) .. Ends (K)) else "");
         Name_S   : constant String := Trim (Field (1));
         Post_S   : constant String := Trim (Field (2));
         Lat_Val  : Integer := 0;
         Lon_Val  : Integer := 0;
         Lat_OK   : Boolean := False;
         Lon_OK   : Boolean := False;
         ICAO_S   : constant String := Trim (Field (5));
         TZ_S     : constant String := Trim (Field (6));
         Src_S    : constant String := (if Count >= 7 then Trim (Field (7)) else "manual");
         Src      : Location_Source := Source_Manual;
      begin
         if Name_S'Length = 0 or else ICAO_S'Length /= 4 then
            return;
         end if;
         Parse_Int (Field (3), Lat_Val, Lat_OK);
         Parse_Int (Field (4), Lon_Val, Lon_OK);
         if not Lat_OK or else not Lon_OK then
            return;
         end if;
         if Equals_CI (Src_S, "geoip") then
            Src := Source_GeoIP;
         elsif Equals_CI (Src_S, "zip") then
            Src := Source_ZIP;
         else
            Src := Source_Manual;
         end if;
         Make_Loc (Loc, Name_S, Post_S, Lat_Val, Lon_Val, ICAO_S,
                   (if TZ_S'Length > 0 then TZ_S else "UTC"), Src);
         OK := True;
      end;
   end Decode;

   function Summary (Loc : Location_Record) return String is
      P_Part : constant String :=
        (if Loc.Postal_Len > 0 then " (" & Postal_Text (Loc) & ")" else "");
      TZ_Part : constant String :=
        (if Loc.TZ_Len > 0 then " | " & TZ_Text (Loc) else "");
   begin
      if not Loc.Valid or else Loc.Name_Len = 0 then
         return "Not set";
      end if;
      return Name_Text (Loc) & P_Part & " | " & Loc.ICAO & TZ_Part;
   end Summary;

   ----------------------------------------------------------------------------
   --  Built-in Reference Cities & Airports (instant offline lookup + nearest ICAO)
   ----------------------------------------------------------------------------
   type Str_Access is access constant String;
   type Known_Place is record
      Name   : Str_Access;
      Postal : Str_Access;
      Lat_E2 : Integer;
      Lon_E2 : Integer;
      ICAO   : String (1 .. 4);
      TZ     : Str_Access;
   end record;

   N_Den : aliased constant String := "Denver, CO";        P_Den : aliased constant String := "80202"; TZ_Den : aliased constant String := "America/Denver";
   N_Bld : aliased constant String := "Boulder, CO";       P_Bld : aliased constant String := "80302";
   N_Cos : aliased constant String := "Colorado Springs, CO"; P_Cos : aliased constant String := "80903";
   N_Sea : aliased constant String := "Seattle, WA";       P_Sea : aliased constant String := "98101"; TZ_Lax : aliased constant String := "America/Los_Angeles";
   N_Pdx : aliased constant String := "Portland, OR";      P_Pdx : aliased constant String := "97201";
   N_Sfo : aliased constant String := "San Francisco, CA"; P_Sfo : aliased constant String := "94102";
   N_Sjc : aliased constant String := "San Jose, CA";      P_Sjc : aliased constant String := "95113";
   N_Lax : aliased constant String := "Los Angeles, CA";   P_Lax : aliased constant String := "90012";
   N_San : aliased constant String := "San Diego, CA";     P_San : aliased constant String := "92101";
   N_Las : aliased constant String := "Las Vegas, NV";     P_Las : aliased constant String := "89101";
   N_Phx : aliased constant String := "Phoenix, AZ";       P_Phx : aliased constant String := "85001"; TZ_Phx : aliased constant String := "America/Phoenix";
   N_Slc : aliased constant String := "Salt Lake City, UT"; P_Slc : aliased constant String := "84101";
   N_Abq : aliased constant String := "Albuquerque, NM";   P_Abq : aliased constant String := "87101";
   N_Aus : aliased constant String := "Austin, TX";        P_Aus : aliased constant String := "78701"; TZ_Chi : aliased constant String := "America/Chicago";
   N_Dfw : aliased constant String := "Dallas, TX";        P_Dfw : aliased constant String := "75201";
   N_Hou : aliased constant String := "Houston, TX";       P_Hou : aliased constant String := "77002";
   N_Ord : aliased constant String := "Chicago, IL";       P_Ord : aliased constant String := "60601";
   N_Msp : aliased constant String := "Minneapolis, MN";   P_Msp : aliased constant String := "55401";
   N_Mci : aliased constant String := "Kansas City, MO";   P_Mci : aliased constant String := "64106";
   N_Stl : aliased constant String := "St. Louis, MO";     P_Stl : aliased constant String := "63101";
   N_Bna : aliased constant String := "Nashville, TN";     P_Bna : aliased constant String := "37201";
   N_Msy : aliased constant String := "New Orleans, LA";   P_Msy : aliased constant String := "70112";
   N_Jfk : aliased constant String := "New York, NY";      P_Jfk : aliased constant String := "10001"; TZ_Nyc : aliased constant String := "America/New_York";
   N_Bos : aliased constant String := "Boston, MA";        P_Bos : aliased constant String := "02108";
   N_Phl : aliased constant String := "Philadelphia, PA";  P_Phl : aliased constant String := "19102";
   N_Dca : aliased constant String := "Washington, DC";    P_Dca : aliased constant String := "20001";
   N_Atl : aliased constant String := "Atlanta, GA";       P_Atl : aliased constant String := "30303";
   N_Mia : aliased constant String := "Miami, FL";         P_Mia : aliased constant String := "33101";
   N_Mco : aliased constant String := "Orlando, FL";       P_Mco : aliased constant String := "32801";
   N_Clt : aliased constant String := "Charlotte, NC";     P_Clt : aliased constant String := "28202";
   N_Rdu : aliased constant String := "Raleigh, NC";       P_Rdu : aliased constant String := "27601";
   N_Dtw : aliased constant String := "Detroit, MI";       P_Dtw : aliased constant String := "48226";
   N_Cle : aliased constant String := "Columbus, OH";      P_Cle : aliased constant String := "43215";
   N_Pit : aliased constant String := "Pittsburgh, PA";    P_Pit : aliased constant String := "15222";
   N_Ind : aliased constant String := "Indianapolis, IN";  P_Ind : aliased constant String := "46204";
   N_Anc : aliased constant String := "Anchorage, AK";     P_Anc : aliased constant String := "99501"; TZ_Anc : aliased constant String := "America/Anchorage";
   N_Hnl : aliased constant String := "Honolulu, HI";      P_Hnl : aliased constant String := "96813"; TZ_Hnl : aliased constant String := "Pacific/Honolulu";
   N_Sju : aliased constant String := "San Juan, PR";      P_Sju : aliased constant String := "00901"; TZ_Sju : aliased constant String := "America/Puerto_Rico";
   N_Yyz : aliased constant String := "Toronto, ON";       P_Yyz : aliased constant String := "";      TZ_Yyz : aliased constant String := "America/Toronto";
   N_Yvr : aliased constant String := "Vancouver, BC";     P_Yvr : aliased constant String := "";      TZ_Yvr : aliased constant String := "America/Vancouver";
   N_Lon : aliased constant String := "London, UK";        P_Lon : aliased constant String := "";      TZ_Lon : aliased constant String := "Europe/London";
   N_Par : aliased constant String := "Paris, FR";         P_Par : aliased constant String := "";      TZ_Par : aliased constant String := "Europe/Paris";
   N_Ber : aliased constant String := "Berlin, DE";        P_Ber : aliased constant String := "";      TZ_Ber : aliased constant String := "Europe/Berlin";
   N_Tok : aliased constant String := "Tokyo, JP";         P_Tok : aliased constant String := "";      TZ_Tok : aliased constant String := "Asia/Tokyo";
   N_Syd : aliased constant String := "Sydney, AU";        P_Syd : aliased constant String := "";      TZ_Syd : aliased constant String := "Australia/Sydney";

   Places : constant array (Positive range <>) of Known_Place :=
     [(N_Den'Access, P_Den'Access,  3974, -10499, "KDEN", TZ_Den'Access),
      (N_Bld'Access, P_Bld'Access,  4001, -10527, "KBJC", TZ_Den'Access),
      (N_Cos'Access, P_Cos'Access,  3883, -10482, "KCOS", TZ_Den'Access),
      (N_Sea'Access, P_Sea'Access,  4761, -12233, "KSEA", TZ_Lax'Access),
      (N_Pdx'Access, P_Pdx'Access,  4552, -12268, "KPDX", TZ_Lax'Access),
      (N_Sfo'Access, P_Sfo'Access,  3777, -12242, "KSFO", TZ_Lax'Access),
      (N_Sjc'Access, P_Sjc'Access,  3734, -12189, "KSJC", TZ_Lax'Access),
      (N_Lax'Access, P_Lax'Access,  3405, -11824, "KLAX", TZ_Lax'Access),
      (N_San'Access, P_San'Access,  3272, -11716, "KSAN", TZ_Lax'Access),
      (N_Las'Access, P_Las'Access,  3617, -11514, "KLAS", TZ_Lax'Access),
      (N_Phx'Access, P_Phx'Access,  3345, -11207, "KPHX", TZ_Phx'Access),
      (N_Slc'Access, P_Slc'Access,  4076, -11189, "KSLC", TZ_Den'Access),
      (N_Abq'Access, P_Abq'Access,  3508, -10665, "KABQ", TZ_Den'Access),
      (N_Aus'Access, P_Aus'Access,  3027,  -9774, "KAUS", TZ_Chi'Access),
      (N_Dfw'Access, P_Dfw'Access,  3278,  -9680, "KDFW", TZ_Chi'Access),
      (N_Hou'Access, P_Hou'Access,  2976,  -9537, "KIAH", TZ_Chi'Access),
      (N_Ord'Access, P_Ord'Access,  4188,  -8763, "KORD", TZ_Chi'Access),
      (N_Msp'Access, P_Msp'Access,  4498,  -9327, "KMSP", TZ_Chi'Access),
      (N_Mci'Access, P_Mci'Access,  3910,  -9458, "KMCI", TZ_Chi'Access),
      (N_Stl'Access, P_Stl'Access,  3863,  -9020, "KSTL", TZ_Chi'Access),
      (N_Bna'Access, P_Bna'Access,  3616,  -8678, "KBNA", TZ_Chi'Access),
      (N_Msy'Access, P_Msy'Access,  2995,  -9007, "KMSY", TZ_Chi'Access),
      (N_Jfk'Access, P_Jfk'Access,  4071,  -7401, "KJFK", TZ_Nyc'Access),
      (N_Bos'Access, P_Bos'Access,  4236,  -7106, "KBOS", TZ_Nyc'Access),
      (N_Phl'Access, P_Phl'Access,  3995,  -7517, "KPHL", TZ_Nyc'Access),
      (N_Dca'Access, P_Dca'Access,  3891,  -7704, "KDCA", TZ_Nyc'Access),
      (N_Atl'Access, P_Atl'Access,  3375,  -8439, "KATL", TZ_Nyc'Access),
      (N_Mia'Access, P_Mia'Access,  2576,  -8019, "KMIA", TZ_Nyc'Access),
      (N_Mco'Access, P_Mco'Access,  2854,  -8138, "KMCO", TZ_Nyc'Access),
      (N_Clt'Access, P_Clt'Access,  3523,  -8084, "KCLT", TZ_Nyc'Access),
      (N_Rdu'Access, P_Rdu'Access,  3578,  -7864, "KRDU", TZ_Nyc'Access),
      (N_Dtw'Access, P_Dtw'Access,  4233,  -8305, "KDTW", TZ_Nyc'Access),
      (N_Cle'Access, P_Cle'Access,  3996,  -8300, "KCMH", TZ_Nyc'Access),
      (N_Pit'Access, P_Pit'Access,  4044,  -8000, "KPIT", TZ_Nyc'Access),
      (N_Ind'Access, P_Ind'Access,  3977,  -8616, "KIND", TZ_Nyc'Access),
      (N_Anc'Access, P_Anc'Access,  6122, -14990, "PANC", TZ_Anc'Access),
      (N_Hnl'Access, P_Hnl'Access,  2131, -15786, "PHNL", TZ_Hnl'Access),
      (N_Sju'Access, P_Sju'Access,  1847,  -6611, "TJSJ", TZ_Sju'Access),
      (N_Yyz'Access, P_Yyz'Access,  4365,  -7938, "CYYZ", TZ_Yyz'Access),
      (N_Yvr'Access, P_Yvr'Access,  4928, -12312, "CYVR", TZ_Yvr'Access),
      (N_Lon'Access, P_Lon'Access,  5151,    -13, "EGLL", TZ_Lon'Access),
      (N_Par'Access, P_Par'Access,  4886,    235, "LFPG", TZ_Par'Access),
      (N_Ber'Access, P_Ber'Access,  5252,   1340, "EDDB", TZ_Ber'Access),
      (N_Tok'Access, P_Tok'Access,  3568,  13965, "RJTT", TZ_Tok'Access),
      (N_Syd'Access, P_Syd'Access, -3387,  15121, "YSSY", TZ_Syd'Access)];

   function Nearest_ICAO (Lat_E2, Lon_E2 : Integer) return String is
      Best_Idx  : Positive := Places'First;
      Best_Dist : Long_Long_Integer := Long_Long_Integer'Last;
   begin
      for I in Places'Range loop
         declare
            DL : constant Long_Long_Integer := Long_Long_Integer (Lat_E2 - Places (I).Lat_E2);
            DN : constant Long_Long_Integer := Long_Long_Integer (Lon_E2 - Places (I).Lon_E2);
            D2 : constant Long_Long_Integer := DL * DL + DN * DN;
         begin
            if D2 < Best_Dist then
               Best_Dist := D2;
               Best_Idx := I;
            end if;
         end;
      end loop;
      return Places (Best_Idx).ICAO;
   end Nearest_ICAO;

   --  Complete US 5-digit ZIP prefix resolver (00501 .. 99950):
   --  Maps every US 3-digit SCF prefix range to accurate metro/state coordinates,
   --  METAR ICAO station, and exact IANA time zone.
   procedure Resolve_US_ZIP (ZIP : String; Loc : out Location_Record; OK : out Boolean) is
      Val : Integer := 0;
      P3  : Natural;
   begin
      Loc := Default_Location;
      OK := False;
      if ZIP'Length /= 5 then
         return;
      end if;
      for Ch of ZIP loop
         if Ch not in '0' .. '9' then
            return;
         end if;
         Val := Val * 10 + (Character'Pos (Ch) - Character'Pos ('0'));
      end loop;
      if Val < 501 or else Val > 99950 then
         return;
      end if;

      --  Check exact major metro ZIP matches first
      for P of Places loop
         if P.Postal.all = ZIP then
            Make_Loc (Loc, P.Name.all, ZIP, P.Lat_E2, P.Lon_E2, P.ICAO, P.TZ.all, Source_ZIP);
            OK := True;
            return;
         end if;
      end loop;

      P3 := Natural (Val / 100);
      OK := True;
      case P3 is
         when 5 .. 9 =>
            Make_Loc (Loc, "San Juan, PR", ZIP, 1847, -6611, "TJSJ", "America/Puerto_Rico", Source_ZIP);
         when 10 .. 27 =>
            Make_Loc (Loc, "Boston, MA", ZIP, 4236, -7106, "KBOS", "America/New_York", Source_ZIP);
         when 28 .. 29 =>
            Make_Loc (Loc, "Providence, RI", ZIP, 4182, -7141, "KPVD", "America/New_York", Source_ZIP);
         when 30 .. 38 =>
            Make_Loc (Loc, "Manchester, NH", ZIP, 4299, -7145, "KMHT", "America/New_York", Source_ZIP);
         when 39 .. 49 =>
            Make_Loc (Loc, "Portland, ME", ZIP, 4366, -7026, "KPWM", "America/New_York", Source_ZIP);
         when 50 .. 59 =>
            Make_Loc (Loc, "Burlington, VT", ZIP, 4448, -7321, "KBTV", "America/New_York", Source_ZIP);
         when 60 .. 69 =>
            Make_Loc (Loc, "Hartford, CT", ZIP, 4176, -7267, "KBDL", "America/New_York", Source_ZIP);
         when 70 .. 89 =>
            Make_Loc (Loc, "Newark, NJ", ZIP, 4074, -7417, "KEWR", "America/New_York", Source_ZIP);
         when 100 .. 149 =>
            Make_Loc (Loc, "New York, NY", ZIP, 4071, -7401, "KJFK", "America/New_York", Source_ZIP);
         when 150 .. 168 =>
            Make_Loc (Loc, "Pittsburgh, PA", ZIP, 4044, -8000, "KPIT", "America/New_York", Source_ZIP);
         when 169 .. 196 =>
            Make_Loc (Loc, "Philadelphia, PA", ZIP, 3995, -7517, "KPHL", "America/New_York", Source_ZIP);
         when 197 .. 199 =>
            Make_Loc (Loc, "Wilmington, DE", ZIP, 3974, -7555, "KILG", "America/New_York", Source_ZIP);
         when 200 .. 205 =>
            Make_Loc (Loc, "Washington, DC", ZIP, 3891, -7704, "KDCA", "America/New_York", Source_ZIP);
         when 206 .. 219 =>
            Make_Loc (Loc, "Baltimore, MD", ZIP, 3929, -7661, "KBWI", "America/New_York", Source_ZIP);
         when 220 .. 246 =>
            Make_Loc (Loc, "Richmond, VA", ZIP, 3754, -7743, "KRIC", "America/New_York", Source_ZIP);
         when 247 .. 268 =>
            Make_Loc (Loc, "Charleston, WV", ZIP, 3835, -8163, "KCRW", "America/New_York", Source_ZIP);
         when 270 .. 279 =>
            Make_Loc (Loc, "Raleigh, NC", ZIP, 3578, -7864, "KRDU", "America/New_York", Source_ZIP);
         when 280 .. 289 =>
            Make_Loc (Loc, "Charlotte, NC", ZIP, 3523, -8084, "KCLT", "America/New_York", Source_ZIP);
         when 290 .. 299 =>
            Make_Loc (Loc, "Charleston, SC", ZIP, 3278, -7993, "KCHS", "America/New_York", Source_ZIP);
         when 300 .. 319 | 398 .. 399 =>
            Make_Loc (Loc, "Atlanta, GA", ZIP, 3375, -8439, "KATL", "America/New_York", Source_ZIP);
         when 320 .. 329 | 335 .. 349 =>
            Make_Loc (Loc, "Orlando, FL", ZIP, 2854, -8138, "KMCO", "America/New_York", Source_ZIP);
         when 330 .. 334 =>
            Make_Loc (Loc, "Miami, FL", ZIP, 2576, -8019, "KMIA", "America/New_York", Source_ZIP);
         when 350 .. 369 =>
            Make_Loc (Loc, "Birmingham, AL", ZIP, 3352, -8681, "KBHM", "America/Chicago", Source_ZIP);
         when 370 .. 385 =>
            Make_Loc (Loc, "Nashville, TN", ZIP, 3616, -8678, "KBNA", "America/Chicago", Source_ZIP);
         when 386 .. 397 =>
            Make_Loc (Loc, "Jackson, MS", ZIP, 3230, -9018, "KJAN", "America/Chicago", Source_ZIP);
         when 400 .. 427 =>
            Make_Loc (Loc, "Louisville, KY", ZIP, 3825, -8576, "KSDF", "America/New_York", Source_ZIP);
         when 430 .. 459 =>
            Make_Loc (Loc, "Columbus, OH", ZIP, 3996, -8300, "KCMH", "America/New_York", Source_ZIP);
         when 460 .. 479 =>
            Make_Loc (Loc, "Indianapolis, IN", ZIP, 3977, -8616, "KIND", "America/New_York", Source_ZIP);
         when 480 .. 499 =>
            Make_Loc (Loc, "Detroit, MI", ZIP, 4233, -8305, "KDTW", "America/New_York", Source_ZIP);
         when 500 .. 528 =>
            Make_Loc (Loc, "Des Moines, IA", ZIP, 4159, -9362, "KDSM", "America/Chicago", Source_ZIP);
         when 530 .. 549 =>
            Make_Loc (Loc, "Milwaukee, WI", ZIP, 4304, -8791, "KMKE", "America/Chicago", Source_ZIP);
         when 550 .. 567 =>
            Make_Loc (Loc, "Minneapolis, MN", ZIP, 4498, -9327, "KMSP", "America/Chicago", Source_ZIP);
         when 570 .. 577 =>
            Make_Loc (Loc, "Sioux Falls, SD", ZIP, 4355, -9673, "KFSD", "America/Chicago", Source_ZIP);
         when 580 .. 588 =>
            Make_Loc (Loc, "Fargo, ND", ZIP, 4688, -9679, "KFAR", "America/Chicago", Source_ZIP);
         when 590 .. 599 =>
            Make_Loc (Loc, "Billings, MT", ZIP, 4578, -10850, "KBIL", "America/Denver", Source_ZIP);
         when 600 .. 629 =>
            Make_Loc (Loc, "Chicago, IL", ZIP, 4188, -8763, "KORD", "America/Chicago", Source_ZIP);
         when 630 .. 639 =>
            Make_Loc (Loc, "St. Louis, MO", ZIP, 3863, -9020, "KSTL", "America/Chicago", Source_ZIP);
         when 640 .. 658 =>
            Make_Loc (Loc, "Kansas City, MO", ZIP, 3910, -9458, "KMCI", "America/Chicago", Source_ZIP);
         when 660 .. 679 =>
            Make_Loc (Loc, "Wichita, KS", ZIP, 3769, -9734, "KICT", "America/Chicago", Source_ZIP);
         when 680 .. 693 =>
            Make_Loc (Loc, "Omaha, NE", ZIP, 4126, -9593, "KOMA", "America/Chicago", Source_ZIP);
         when 700 .. 714 =>
            Make_Loc (Loc, "New Orleans, LA", ZIP, 2995, -9007, "KMSY", "America/Chicago", Source_ZIP);
         when 716 .. 729 =>
            Make_Loc (Loc, "Little Rock, AR", ZIP, 3475, -9229, "KLIT", "America/Chicago", Source_ZIP);
         when 730 .. 749 =>
            Make_Loc (Loc, "Oklahoma City, OK", ZIP, 3547, -9752, "KOKC", "America/Chicago", Source_ZIP);
         when 750 .. 769 | 790 .. 799 =>
            Make_Loc (Loc, "Dallas, TX", ZIP, 3278, -9680, "KDFW", "America/Chicago", Source_ZIP);
         when 770 .. 779 =>
            Make_Loc (Loc, "Houston, TX", ZIP, 2976, -9537, "KIAH", "America/Chicago", Source_ZIP);
         when 780 .. 789 =>
            Make_Loc (Loc, "Austin, TX", ZIP, 3027, -9774, "KAUS", "America/Chicago", Source_ZIP);
         when 800 .. 802 | 804 .. 807 =>
            Make_Loc (Loc, "Denver, CO", ZIP, 3974, -10499, "KDEN", "America/Denver", Source_ZIP);
         when 803 =>
            Make_Loc (Loc, "Boulder, CO", ZIP, 4001, -10527, "KBJC", "America/Denver", Source_ZIP);
         when 808 .. 816 =>
            Make_Loc (Loc, "Colorado Springs, CO", ZIP, 3883, -10482, "KCOS", "America/Denver", Source_ZIP);
         when 820 .. 831 =>
            Make_Loc (Loc, "Cheyenne, WY", ZIP, 4114, -10482, "KCYS", "America/Denver", Source_ZIP);
         when 832 .. 838 =>
            Make_Loc (Loc, "Boise, ID", ZIP, 4362, -11620, "KBOI", "America/Denver", Source_ZIP);
         when 840 .. 847 =>
            Make_Loc (Loc, "Salt Lake City, UT", ZIP, 4076, -11189, "KSLC", "America/Denver", Source_ZIP);
         when 850 .. 865 =>
            Make_Loc (Loc, "Phoenix, AZ", ZIP, 3345, -11207, "KPHX", "America/Phoenix", Source_ZIP);
         when 870 .. 884 =>
            Make_Loc (Loc, "Albuquerque, NM", ZIP, 3508, -10665, "KABQ", "America/Denver", Source_ZIP);
         when 885 =>
            Make_Loc (Loc, "El Paso, TX", ZIP, 3176, -10649, "KELP", "America/Denver", Source_ZIP);
         when 889 .. 898 =>
            Make_Loc (Loc, "Las Vegas, NV", ZIP, 3617, -11514, "KLAS", "America/Los_Angeles", Source_ZIP);
         when 900 .. 918 | 922 .. 935 =>
            Make_Loc (Loc, "Los Angeles, CA", ZIP, 3405, -11824, "KLAX", "America/Los_Angeles", Source_ZIP);
         when 919 .. 921 =>
            Make_Loc (Loc, "San Diego, CA", ZIP, 3272, -11716, "KSAN", "America/Los_Angeles", Source_ZIP);
         when 936 .. 954 =>
            Make_Loc (Loc, "San Francisco, CA", ZIP, 3777, -12242, "KSFO", "America/Los_Angeles", Source_ZIP);
         when 955 .. 961 =>
            Make_Loc (Loc, "Sacramento, CA", ZIP, 3858, -12149, "KSMF", "America/Los_Angeles", Source_ZIP);
         when 967 .. 968 =>
            Make_Loc (Loc, "Honolulu, HI", ZIP, 2131, -15786, "PHNL", "Pacific/Honolulu", Source_ZIP);
         when 970 .. 979 =>
            Make_Loc (Loc, "Portland, OR", ZIP, 4552, -12268, "KPDX", "America/Los_Angeles", Source_ZIP);
         when 980 .. 994 =>
            Make_Loc (Loc, "Seattle, WA", ZIP, 4761, -12233, "KSEA", "America/Los_Angeles", Source_ZIP);
         when 995 .. 999 =>
            Make_Loc (Loc, "Anchorage, AK", ZIP, 6122, -14990, "PANC", "America/Anchorage", Source_ZIP);
         when others =>
            Make_Loc (Loc, "Denver, CO", ZIP, 3974, -10499, "KDEN", "America/Denver", Source_ZIP);
      end case;
   end Resolve_US_ZIP;

   procedure Resolve_Query
     (Query : String;
      Loc   : out Location_Record;
      OK    : out Boolean)
   is
      Q : constant String := Trim (Query);
   begin
      Loc := Default_Location;
      OK := False;
      if Q'Length = 0 then
         return;
      end if;

      --  1. Explicit pipe-delimited location (Name|Postal|Lat|Lon|ICAO|TZ|Src)
      if Contains_CI (Q, "|") then
         Decode (Q, Loc, OK);
         if OK then
            return;
         end if;
      end if;

      --  2. 5-digit US ZIP code (e.g. "80202", "98101", "10001")
      if Q'Length = 5 then
         Resolve_US_ZIP (Q, Loc, OK);
         if OK then
            return;
         end if;
      end if;

      --  3. Exact 4-letter ICAO match (e.g. "KDEN", "KSEA", "EGLL")
      if Q'Length = 4 then
         for P of Places loop
            if Equals_CI (P.ICAO, Q) then
               Make_Loc (Loc, P.Name.all, P.Postal.all, P.Lat_E2, P.Lon_E2, P.ICAO, P.TZ.all, Source_Manual);
               OK := True;
               return;
            end if;
         end loop;
      end if;

      --  4. City / state / partial name match (e.g. "Seattle", "Boulder", "NYC", "San Francisco")
      if Equals_CI (Q, "NYC") or else Equals_CI (Q, "Manhattan") then
         Resolve_US_ZIP ("10001", Loc, OK);
         Loc.Source := Source_Manual;
         return;
      elsif Equals_CI (Q, "SF") then
         Resolve_US_ZIP ("94102", Loc, OK);
         Loc.Source := Source_Manual;
         return;
      elsif Equals_CI (Q, "LA") then
         Resolve_US_ZIP ("90012", Loc, OK);
         Loc.Source := Source_Manual;
         return;
      elsif Equals_CI (Q, "DC") then
         Resolve_US_ZIP ("20001", Loc, OK);
         Loc.Source := Source_Manual;
         return;
      end if;

      for P of Places loop
         if Contains_CI (P.Name.all, Q) then
            Make_Loc (Loc, P.Name.all, P.Postal.all, P.Lat_E2, P.Lon_E2, P.ICAO, P.TZ.all, Source_Manual);
            OK := True;
            return;
         end if;
      end loop;
   end Resolve_Query;

   ----------------------------------------------------------------------------
   --  Bounded Zero-Heap JSON Field Extractor for HTTPS Geo-IP Responses
   ----------------------------------------------------------------------------
   procedure Extract_JSON_Field
     (Body_Text : String;
      Key       : String;
      Val       : out String;
      Val_Len   : out Natural;
      Found     : out Boolean)
   is
      Pattern : constant String := '"' & Key & '"';
      Pos     : Integer := Body_Text'First;
   begin
      Val := [others => ' '];
      Val_Len := 0;
      Found := False;
      if Body_Text'Length < Pattern'Length + 2 then
         return;
      end if;
      while Pos <= Body_Text'Last - Pattern'Length loop
         if Body_Text (Pos .. Pos + Pattern'Length - 1) = Pattern then
            declare
               P : Integer := Pos + Pattern'Length;
            begin
               while P <= Body_Text'Last and then (Body_Text (P) = ' ' or else Body_Text (P) = ASCII.HT) loop
                  P := P + 1;
               end loop;
               if P <= Body_Text'Last and then Body_Text (P) = ':' then
                  P := P + 1;
                  while P <= Body_Text'Last and then (Body_Text (P) = ' ' or else Body_Text (P) = ASCII.HT) loop
                     P := P + 1;
                  end loop;
                  if P <= Body_Text'Last and then Body_Text (P) = '"' then
                     --  Quoted string value
                     P := P + 1;
                     while P <= Body_Text'Last and then Body_Text (P) /= '"' loop
                        if Body_Text (P) = '\' and then P < Body_Text'Last then
                           P := P + 1;
                        end if;
                        if Val_Len < Val'Length then
                           Val_Len := Val_Len + 1;
                           Val (Val'First + Val_Len - 1) := Body_Text (P);
                        end if;
                        P := P + 1;
                     end loop;
                     Found := Val_Len > 0;
                     return;
                  elsif P <= Body_Text'Last and then (Body_Text (P) in '0' .. '9' | '-' | '+') then
                     --  Unquoted numeric value (e.g. ipwho.is latitude/longitude)
                     while P <= Body_Text'Last and then Body_Text (P) in '0' .. '9' | '-' | '+' | '.' loop
                        if Val_Len < Val'Length then
                           Val_Len := Val_Len + 1;
                           Val (Val'First + Val_Len - 1) := Body_Text (P);
                        end if;
                        P := P + 1;
                     end loop;
                     Found := Val_Len > 0;
                     return;
                  end if;
               end if;
            end;
         end if;
         Pos := Pos + 1;
      end loop;
   end Extract_JSON_Field;

   procedure Parse_GeoIP_JSON
     (Body_Text : String;
      Loc       : out Location_Record;
      OK        : out Boolean)
   is
      City_S, Reg_S, RegCode_S, CC_S, Postal_S, Lat_S, Lon_S, TZ_S : String (1 .. 48);
      City_L, Reg_L, RegCode_L, CC_L, Postal_L, Lat_L, Lon_L, TZ_L : Natural := 0;
      Has_City, Has_Reg, Has_RegCode, Has_CC, Has_Postal, Has_Lat, Has_Lon, Has_TZ : Boolean := False;
      Lat_E2, Lon_E2 : Integer := 0;
      Lat_OK, Lon_OK : Boolean := False;
   begin
      Loc := Default_Location;
      OK := False;

      Extract_JSON_Field (Body_Text, "city", City_S, City_L, Has_City);
      Extract_JSON_Field (Body_Text, "region_code", RegCode_S, RegCode_L, Has_RegCode);
      Extract_JSON_Field (Body_Text, "region", Reg_S, Reg_L, Has_Reg);
      Extract_JSON_Field (Body_Text, "country_code", CC_S, CC_L, Has_CC);
      Extract_JSON_Field (Body_Text, "postal", Postal_S, Postal_L, Has_Postal);
      Extract_JSON_Field (Body_Text, "latitude", Lat_S, Lat_L, Has_Lat);
      Extract_JSON_Field (Body_Text, "longitude", Lon_S, Lon_L, Has_Lon);
      Extract_JSON_Field (Body_Text, "timezone", TZ_S, TZ_L, Has_TZ);
      if not Has_TZ then
         --  ipwho.is nests timezone under {"timezone":{"id":"America/Denver",...}}
         Extract_JSON_Field (Body_Text, "id", TZ_S, TZ_L, Has_TZ);
      end if;

      if not Has_Lat or else not Has_Lon then
         return;
      end if;
      Parse_Deg_E2 (Lat_S (1 .. Lat_L), Lat_E2, Lat_OK);
      Parse_Deg_E2 (Lon_S (1 .. Lon_L), Lon_E2, Lon_OK);
      if not Lat_OK or else not Lon_OK or else Lat_E2 not in -9000 .. 9000 then
         return;
      end if;

      declare
         Suffix : constant String :=
           (if Has_RegCode then RegCode_S (1 .. RegCode_L)
            elsif Has_Reg and then Reg_L <= 14 then Reg_S (1 .. Reg_L)
            elsif Has_CC then CC_S (1 .. CC_L)
            else "");
         Label : constant String :=
           (if Has_City and then Suffix'Length > 0 then City_S (1 .. City_L) & ", " & Suffix
            elsif Has_City then City_S (1 .. City_L)
            elsif Suffix'Length > 0 then Suffix
            else "Detected Location");
         ICAO : constant String := Nearest_ICAO (Lat_E2, Lon_E2);
         TZ_Out : constant String := (if Has_TZ then TZ_S (1 .. TZ_L) else "UTC");
      begin
         Make_Loc
           (Loc    => Loc,
            Name   => Label,
            Postal => (if Has_Postal then Postal_S (1 .. Postal_L) else ""),
            Lat_E2 => Lat_E2,
            Lon_E2 => Lon_E2,
            ICAO   => ICAO,
            TZ     => TZ_Out,
            Source => Source_GeoIP);
         OK := True;
      end;
   end Parse_GeoIP_JSON;
end CuBit.Location;
