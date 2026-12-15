------------------------------------------------------------------------------
--  CuBit Bridge
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package body Bridge_HTTP with
   SPARK_Mode => On
is
   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Equal_CI (A, B : String) return Boolean is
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
   end Equal_CI;

   function Classify_Route (Path : String) return Route_Kind is
   begin
      if not Path_Safe (Path) then
         return Route_Not_Found;
      end if;
      if Path = "/" or else Path = "/index.html" then
         return Route_Static_Index;
      elsif Path = "/style.css" then
         return Route_Static_CSS;
      elsif Path = "/bridge.js" then
         return Route_Static_Bridge_JS;
      elsif Path = "/blueprint.js" then
         return Route_Static_Blueprint_JS;
      elsif Path = "/drc.js" then
         return Route_Static_DRC_JS;
      elsif Path = "/console.js" then
         return Route_Static_Console_JS;
      elsif Path = "/highlight.js" then
         return Route_Static_Highlight_JS;
      elsif Path = "/units.js" then
         return Route_Static_Units_JS;
      elsif Path = "/api/auth/status" then
         return Route_Auth_Status;
      elsif Path = "/api/enroll" then
         return Route_Auth_Enroll;
      elsif Path = "/api/topology" then
         return Route_API_Topology;
      elsif Path = "/api/eval" then
         return Route_API_Eval;
      elsif Path = "/api/logs" then
         return Route_API_Logs;
      elsif Path = "/api/metrics" then
         return Route_API_Metrics;
      elsif Path = "/api/generations" then
         return Route_API_Generations;
      elsif Path = "/api/generations/activate" then
         return Route_API_Gen_Activate;
      elsif Path = "/api/generations/rollback" then
         return Route_API_Gen_Rollback;
      elsif Path = "/api/jobs" then
         return Route_API_Jobs;
      elsif Path = "/api/jobs/cancel" then
         return Route_API_Job_Cancel;
      elsif Path = "/api/files" then
         return Route_API_Files;
      elsif Path = "/api/screen.png" then
         return Route_API_Screen;
      elsif Path = "/api/zones/freeze" then
         return Route_API_Zone_Freeze;
      elsif Path = "/api/zones/unfreeze" then
         return Route_API_Zone_Unfreeze;
      elsif Path = "/api/zones/revoke" then
         return Route_API_Zone_Revoke;
      elsif Path = "/api/zones/spawn" then
         return Route_API_Zone_Spawn;
      elsif Path = "/api/sessions/revoke" then
         return Route_API_Session_Revoke;
      elsif Path = "/api/workloads" then
         return Route_API_Workloads;
      elsif Path = "/api/blueprint" then
         return Route_API_Blueprint;
      elsif Path = "/api/stream" then
         return Route_API_Stream;
      else
         return Route_Not_Found;
      end if;
   end Classify_Route;

   function Static_Filename (R : Static_Route) return String is
     (case R is
         when Route_Static_Index        => "index.html",
         when Route_Static_CSS          => "style.css",
         when Route_Static_Bridge_JS    => "bridge.js",
         when Route_Static_Blueprint_JS => "blueprint.js",
         when Route_Static_DRC_JS       => "drc.js",
         when Route_Static_Console_JS   => "console.js",
         when Route_Static_Highlight_JS => "highlight.js",
         when Route_Static_Units_JS     => "units.js");

   function Static_Content_Type (R : Static_Route) return String is
     (case R is
         when Route_Static_Index => "text/html; charset=utf-8",
         when Route_Static_CSS   => "text/css; charset=utf-8",
         when others             => "text/javascript; charset=utf-8");

   procedure Parse_Decimal_Len
     (S     : String;
      Value : out Natural;
      OK    : out Boolean)
   with
      Post => (if OK then Value <= Max_Body_Bytes)
   is
      Acc : Unsigned_32 := 0;
   begin
      Value := 0;
      OK := False;
      if S'Length = 0 or else S'Length > 6 then
         return;
      end if;
      for I in S'Range loop
         if S (I) not in '0' .. '9' then
            return;
         end if;
         Acc := Acc * 10 + Unsigned_32 (Character'Pos (S (I)) - Character'Pos ('0'));
         if Acc > Unsigned_32 (Max_Body_Bytes) then
            return;
         end if;
      end loop;
      Value := Natural (Acc);
      OK := True;
   end Parse_Decimal_Len;

   procedure Parse_Header_Block
     (Block  : String;
      Result : out Parsed_Request)
   is
      Pos      : Integer;
      Line_End : Integer;
      Sp1, Sp2 : Integer := 0;
      Q_Pos    : Integer := 0;
      Trim_End : Integer;
   begin
      Result := (others => <>);
      if Block'Length < 14 or else Block'Last >= Integer'Last - 1 then
         return;
      end if;

      --  Locate end of request line (LF or CRLF).
      Line_End := Block'First - 1;
      for I in Block'Range loop
         if Block (I) = ASCII.LF then
            Line_End := I;
            exit;
         end if;
      end loop;
      if Line_End < Block'First then
         return;
      end if;
      Trim_End := Line_End - 1;
      if Trim_End >= Block'First and then Block (Trim_End) = ASCII.CR then
         Trim_End := Trim_End - 1;
      end if;
      if Trim_End < Block'First then
         return;
      end if;

      --  Split: METHOD SP TARGET SP HTTP/1.x
      for I in Block'First .. Trim_End loop
         if Block (I) = ' ' then
            if Sp1 = 0 then
               Sp1 := I;
            elsif Sp2 = 0 then
               Sp2 := I;
            else
               return;
            end if;
         end if;
         pragma Loop_Invariant
           ((Sp1 = 0 or else Sp1 in Block'First .. I)
            and then (Sp2 = 0 or else (Sp1 in Block'First .. I and then Sp2 in Sp1 + 1 .. I)));
      end loop;
      if Sp1 <= Block'First or else Sp1 >= Trim_End or else Sp2 <= Sp1 + 1 or else Sp2 >= Trim_End then
         return;
      end if;

      declare
         M_Str : constant String := Block (Block'First .. Sp1 - 1);
         V_Str : constant String := Block (Sp2 + 1 .. Trim_End);
      begin
         if M_Str = "GET" then
            Result.Method := Method_Get;
         elsif M_Str = "POST" then
            Result.Method := Method_Post;
         elsif M_Str = "PUT" then
            Result.Method := Method_Put;
         elsif M_Str = "DELETE" then
            Result.Method := Method_Delete;
         else
            return;
         end if;

         if V_Str = "HTTP/1.1" then
            Result.Keep_Alive := True;
         elsif V_Str = "HTTP/1.0" then
            Result.Keep_Alive := False;
         else
            return;
         end if;
      end;

      --  Split TARGET into Path and optional Query.
      for I in Sp1 + 1 .. Sp2 - 1 loop
         if Block (I) = '?' then
            Q_Pos := I;
            exit;
         end if;
      end loop;

      declare
         P_First : constant Integer := Sp1 + 1;
         P_Last  : constant Integer := (if Q_Pos > 0 then Q_Pos - 1 else Sp2 - 1);
         P_Len   : constant Integer := P_Last - P_First + 1;
      begin
         if P_Len < 1 or else P_Len > Max_Path_Bytes then
            return;
         end if;
         for J in 0 .. P_Len - 1 loop
            Result.Path (1 + J) := Block (P_First + J);
         end loop;
         Result.Path_Len := P_Len;
         if not Path_Safe (Result.Path (1 .. Result.Path_Len)) then
            return;
         end if;
         Result.Route := Classify_Route (Result.Path (1 .. Result.Path_Len));
      end;

      if Q_Pos > 0 and then Q_Pos < Sp2 - 1 then
         declare
            Q_First : constant Integer := Q_Pos + 1;
            Q_Last  : constant Integer := Sp2 - 1;
            Q_Len   : constant Integer := Q_Last - Q_First + 1;
         begin
            if Q_Len > Max_Query_Bytes then
               return;
            end if;
            for J in 0 .. Q_Len - 1 loop
               if Block (Q_First + J) not in '!' .. '~' then
                  return;
               end if;
               Result.Query (1 + J) := Block (Q_First + J);
            end loop;
            Result.Query_Len := Q_Len;
         end;
      end if;

      --  Parse headers line by line.
      Pos := Line_End + 1;
      while Pos <= Block'Last loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos in Block'First .. Block'Last);
         pragma Loop_Invariant
           (Result.Path_Len in 1 .. Max_Path_Bytes
            and then Path_Safe (Result.Path (1 .. Result.Path_Len)));
         Line_End := Block'Last + 1;
         for I in Pos .. Block'Last loop
            if Block (I) = ASCII.LF then
               Line_End := I;
               exit;
            end if;
         end loop;
         Trim_End := Line_End - 1;
         if Trim_End >= Pos and then Block (Trim_End) = ASCII.CR then
            Trim_End := Trim_End - 1;
         end if;
         exit when Trim_End < Pos;

         declare
            Colon : Integer := 0;
         begin
            for I in Pos .. Trim_End loop
               if Block (I) = ':' then
                  Colon := I;
                  exit;
               end if;
            end loop;
            if Colon > Pos and then Colon <= Trim_End then
               declare
                  V_Start : Integer := Colon + 1;
                  V_Stop  : Integer := Trim_End;
               begin
                  while V_Start <= V_Stop and then Block (V_Start) in ' ' | ASCII.HT loop
                     pragma Loop_Variant (Increases => V_Start);
                     pragma Loop_Invariant (V_Start in Colon + 1 .. Trim_End);
                     V_Start := V_Start + 1;
                  end loop;
                  while V_Stop >= V_Start and then Block (V_Stop) in ' ' | ASCII.HT loop
                     pragma Loop_Variant (Decreases => V_Stop);
                     pragma Loop_Invariant (V_Stop in V_Start .. Trim_End);
                     V_Stop := V_Stop - 1;
                  end loop;
                  if V_Start <= V_Stop then
                     declare
                        H_Name : constant String := Block (Pos .. Colon - 1);
                        H_Val  : constant String := Block (V_Start .. V_Stop);
                     begin
                        if Equal_CI (H_Name, "Content-Length") then
                           declare
                              Len_Val : Natural;
                              Len_OK  : Boolean;
                           begin
                              Parse_Decimal_Len (H_Val, Len_Val, Len_OK);
                              if not Len_OK then
                                 return;
                              end if;
                              Result.Content_Length := Len_Val;
                           end;
                        elsif Equal_CI (H_Name, "Connection") then
                           if Equal_CI (H_Val, "close") then
                              Result.Keep_Alive := False;
                           elsif Equal_CI (H_Val, "keep-alive") then
                              Result.Keep_Alive := True;
                           end if;
                        elsif Equal_CI (H_Name, "Authorization") then
                           if H_Val'Length > 7
                             and then Equal_CI (H_Val (H_Val'First .. H_Val'First + 6), "Bearer ")
                           then
                              declare
                                 T_First : constant Integer := H_Val'First + 7;
                                 T_Len   : constant Integer := H_Val'Last - T_First + 1;
                              begin
                                 if T_Len in 1 .. Max_Header_Value then
                                    Result.Auth_Token := [others => ' '];
                                    for J in 0 .. T_Len - 1 loop
                                       Result.Auth_Token (1 + J) := H_Val (T_First + J);
                                    end loop;
                                    Result.Auth_Token_Len := T_Len;
                                 end if;
                              end;
                           end if;
                        end if;
                     end;
                  end if;
               end;
            end if;
         end;

         exit when Line_End >= Block'Last;
         Pos := Line_End + 1;
      end loop;

      Result.Valid := True;
   end Parse_Header_Block;

   procedure Query_Param
     (Query   : String;
      Key     : String;
      Out_Buf : out String;
      Out_Len : out Natural;
      Found   : out Boolean)
   is
      Pos     : Integer := Query'First;
      Seg_End : Integer;
      Eq_Pos  : Integer;
   begin
      Out_Buf := [others => ' '];
      Out_Len := 0;
      Found := False;
      if Query'Length = 0 or else Query'Last >= Integer'Last - 1 then
         return;
      end if;

      while Pos <= Query'Last loop
         pragma Loop_Variant (Increases => Pos);
         pragma Loop_Invariant (Pos in Query'First .. Query'Last);
         Seg_End := Query'Last;
         for I in Pos .. Query'Last loop
            if Query (I) = '&' then
               Seg_End := I - 1;
               exit;
            end if;
         end loop;

         Eq_Pos := 0;
         if Seg_End >= Pos then
            for I in Pos .. Seg_End loop
               if Query (I) = '=' then
                  Eq_Pos := I;
                  exit;
               end if;
            end loop;
         end if;

         if Eq_Pos > Pos
           and then Eq_Pos < Seg_End
           and then Eq_Pos - Pos = Key'Length
           and then Query (Pos .. Eq_Pos - 1) = Key
         then
            declare
               V_First : constant Integer := Eq_Pos + 1;
               V_Len   : constant Natural := Natural'Min (Seg_End - V_First + 1, Out_Buf'Length);
            begin
               if V_Len > 0 then
                  for J in 0 .. V_Len - 1 loop
                     Out_Buf (Out_Buf'First + J) := Query (V_First + J);
                  end loop;
                  Out_Len := V_Len;
                  Found := True;
                  return;
               end if;
            end;
         end if;

         exit when Seg_End >= Query'Last - 1;
         Pos := Seg_End + 2;
      end loop;
   end Query_Param;

end Bridge_HTTP;
