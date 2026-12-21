------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK HTTP/1.1 authentication request-head decoder and formatter.
------------------------------------------------------------------------------
pragma Ada_2022;

package body HTTP_Auth_Protocol with
   SPARK_Mode => On
is
   subtype B64_Index is Unsigned_8 range 0 .. 63;

   function B64_Char (Idx : B64_Index) return Unsigned_8 is
     (if Idx <= 25 then Character'Pos ('A') + Idx
      elsif Idx <= 51 then Character'Pos ('a') + (Idx - 26)
      elsif Idx <= 61 then Character'Pos ('0') + (Idx - 52)
      elsif Idx = 62 then Character'Pos ('+')
      else Character'Pos ('/'))
   with Global => null,
        Post   => Is_Base64_Byte (B64_Char'Result);

   function Match_CI
     (Buf   : AC.Byte_Array;
      First : Natural;
      Len   : Natural;
      Lit   : String) return Boolean
   with Pre => Buf'Last < Natural'Last
               and then First in Buf'Range
               and then Len <= Buf'Last - First + 1
   is
   begin
      if Len /= Lit'Length then
         return False;
      end if;
      for I in 0 .. Len - 1 loop
         if AC.Upper (Buf (First + I)) /= AC.Upper (Unsigned_8 (Character'Pos (Lit (Lit'First + I)))) then
            return False;
         end if;
      end loop;
      return True;
   end Match_CI;

   function Match_CI_Buf
     (A       : AC.Byte_Array;
      A_First : Natural;
      A_Len   : Natural;
      B       : Header_Name_Buffer;
      B_Len   : Header_Name_Len) return Boolean
   with Pre => A'Last < Natural'Last
               and then A_First in A'Range
               and then A_Len <= A'Last - A_First + 1
   is
   begin
      if A_Len /= B_Len then
         return False;
      end if;
      for I in 0 .. A_Len - 1 loop
         if AC.Upper (A (A_First + I)) /= AC.Upper (B (I)) then
            return False;
         end if;
      end loop;
      return True;
   end Match_CI_Buf;

   function Is_Forbidden_Header_Name
     (Buf   : AC.Byte_Array;
      First : Natural;
      Len   : Natural) return Boolean
   is
   begin
      return Match_CI (Buf, First, Len, "host")
        or else Match_CI (Buf, First, Len, "connection")
        or else Match_CI (Buf, First, Len, "authorization")
        or else Match_CI (Buf, First, Len, "proxy-authorization")
        or else Match_CI (Buf, First, Len, "transfer-encoding")
        or else Match_CI (Buf, First, Len, "te")
        or else Match_CI (Buf, First, Len, "upgrade")
        or else Match_CI (Buf, First, Len, "cookie");
   end Is_Forbidden_Header_Name;

   function Valid_Extra_Headers
     (Buf           : Extra_Buffer;
      Len           : Extra_Len_Type;
      Forbid_Custom : Boolean;
      Custom_Name   : Header_Name_Buffer;
      Custom_Len    : Header_Name_Len) return Boolean
   is
      Pos : Natural := 0;
   begin
      if Len = 0 then
         return True;
      end if;
      while Pos < Len loop
         pragma Loop_Variant (Increases => Pos);
         declare
            Line_Start : constant Natural := Pos;
            Colon_Pos  : Natural := 0;
            Found_Col  : Boolean := False;
            Line_End   : Natural := 0;
            Found_CRLF : Boolean := False;
         begin
            --  Scan header name up to ':' (RFC 7230 token, non-empty).
            while Pos < Len loop
               pragma Loop_Variant (Increases => Pos);
               pragma Loop_Invariant (Pos >= Line_Start);
               if Buf (Pos) = Character'Pos (':') then
                  Colon_Pos := Pos;
                  Found_Col := True;
                  exit;
               elsif not Is_Token_Byte (Buf (Pos)) then
                  return False;
               end if;
               Pos := Pos + 1;
            end loop;

            if not Found_Col or else Colon_Pos = Line_Start then
               return False;
            end if;

            declare
               Name_Len : constant Natural := Colon_Pos - Line_Start;
            begin
               if Is_Forbidden_Header_Name (Buf, Line_Start, Name_Len) then
                  return False;
               end if;
               if Forbid_Custom
                 and then Match_CI_Buf (Buf, Line_Start, Name_Len, Custom_Name, Custom_Len)
               then
                  return False;
               end if;
            end;

            --  Advance past ':' and scan value strictly up to CR LF.
            Pos := Colon_Pos + 1;
            while Pos < Len loop
               pragma Loop_Variant (Increases => Pos);
               pragma Loop_Invariant (Pos > Colon_Pos);
               if Buf (Pos) = 13 then
                  if Pos + 1 < Len and then Buf (Pos + 1) = 10 then
                     Line_End   := Pos;
                     Found_CRLF := True;
                     Pos        := Pos + 2;
                     exit;
                  else
                     return False;
                  end if;
               elsif not Is_Header_Value_Byte (Buf (Pos)) then
                  return False;
               end if;
               Pos := Pos + 1;
            end loop;

            pragma Unreferenced (Line_End);
            if not Found_CRLF then
               return False;
            end if;
         end;
      end loop;
      return True;
   end Valid_Extra_Headers;

   procedure Decode_HTTP_Auth_Request
     (Raw   : in  AC.Byte_Array;
      Proto : in  LHP.Login_Protocol;
      Req   : out Decoded_HTTP_Request;
      OK    : out Boolean)
   is
      NLen    : constant Natural := Natural (Raw (LHP.HTTP_Off_Name_Len));
      Meth_B  : constant Unsigned_8 := Raw (LHP.HTTP_Off_Method);
      ULen    : constant Natural := Natural (Raw (LHP.HTTP_Off_User_Len));
      HLen    : constant Natural := Natural (Raw (LHP.HTTP_Off_Hdr_Name_Len));
      PLen    : constant Natural :=
        Natural (Raw (LHP.HTTP_Off_Path_Len))
        + Natural (Raw (LHP.HTTP_Off_Path_Len + 1)) * 256;
      ELen    : constant Natural :=
        Natural (Raw (LHP.HTTP_Off_Extra_Len))
        + Natural (Raw (LHP.HTTP_Off_Extra_Len + 1)) * 256;
   begin
      Req := Empty_HTTP_Request;
      OK  := False;

      if not Is_HTTP_Protocol (Proto) or else not LHP.Valid_HTTP_Method_Byte (Meth_B) then
         return;
      end if;

      for K in LHP.HTTP_Off_Reserved .. LHP.HTTP_Off_Name - 1 loop
         if Raw (K) /= 0 then
            return;
         end if;
      end loop;

      if NLen not in 1 .. LHP.Maximum_Secret_Name_Bytes
        or else ULen > LHP.Maximum_Username_Bytes
        or else HLen > LHP.Maximum_HTTP_Header_Name_Bytes
        or else PLen not in 1 .. LHP.Maximum_HTTP_Path_Bytes
        or else ELen > LHP.Maximum_HTTP_Extra_Bytes
      then
         return;
      end if;

      Req.Proto      := Proto;
      Req.Method     := LHP.To_HTTP_Method (Meth_B);
      Req.Name_Len   := NLen;
      Req.User_Len   := ULen;
      Req.Header_Len := HLen;
      Req.Path_Len   := PLen;
      Req.Extra_Len  := ELen;

      for I in 1 .. NLen loop
         Req.Name (I) := Character'Val (Raw (LHP.HTTP_Off_Name + (I - 1)));
      end loop;
      for I in 0 .. ULen - 1 loop
         Req.User (I) := Raw (LHP.HTTP_Off_Username + I);
      end loop;
      for I in 0 .. HLen - 1 loop
         Req.Header_Name (I) := Raw (LHP.HTTP_Off_Header_Name + I);
      end loop;
      for I in 0 .. PLen - 1 loop
         Req.Path (I) := Raw (LHP.HTTP_Off_Path + I);
      end loop;
      for I in 0 .. ELen - 1 loop
         Req.Extra (I) := Raw (LHP.HTTP_Off_Extra + I);
      end loop;

      if not Valid_HTTP_Request (Req) then
         Req := Empty_HTTP_Request;
         return;
      end if;

      OK := True;
   end Decode_HTTP_Auth_Request;

   function Method_String (M : LHP.HTTP_Method) return String is
     (case M is
         when LHP.HTTP_GET    => "GET",
         when LHP.HTTP_POST   => "POST",
         when LHP.HTTP_PUT    => "PUT",
         when LHP.HTTP_PATCH  => "PATCH",
         when LHP.HTTP_DELETE => "DELETE",
         when LHP.HTTP_HEAD   => "HEAD")
   with Global => null,
        Post   => Method_String'Result'Length in 3 .. 6;

   procedure Format_HTTP_Head
     (Req        : in  Decoded_HTTP_Request;
      Peer_Host  : in  String;
      Peer_Port  : in  Unsigned_16;
      Secret     : in  AC.Secret_Buffer;
      Secret_Len : in  AC.Secret_Len_Type;
      Output     : out Head_Buffer;
      Out_Len    : out Head_Len;
      OK         : out Boolean)
   is
      Pos : Head_Len := 0;

      procedure Put_Literal (Lit : String)
      with Pre  => Lit'Length > 0 and then Pos <= Maximum_Head_Bytes - Lit'Length,
           Post => Pos = Pos'Old + Lit'Length
      is
         Start : constant Head_Len := Pos;
      begin
         for I in 0 .. Lit'Length - 1 loop
            pragma Loop_Invariant (Pos = Start + I);
            Output (Pos) := Character'Pos (Lit (Lit'First + I));
            Pos := Pos + 1;
         end loop;
      end Put_Literal;

      procedure Put_Bytes (Src : AC.Byte_Array; Len : Natural)
      with Pre  => Src'First = 0
                   and then Src'Last < Natural'Last
                   and then Len <= Src'Length
                   and then Pos <= Maximum_Head_Bytes - Len,
           Post => Pos = Pos'Old + Len
      is
         Start : constant Head_Len := Pos;
      begin
         for I in 0 .. Len - 1 loop
            pragma Loop_Invariant (Pos = Start + I);
            Output (Pos) := Src (I);
            Pos := Pos + 1;
         end loop;
      end Put_Bytes;

      procedure Put_Port (P : Unsigned_16)
      with Pre  => P in 1 .. 65_535 and then Pos <= Maximum_Head_Bytes - 6,
           Post => Pos in Pos'Old + 2 .. Pos'Old + 6
      is
         Start      : constant Head_Len := Pos;
         Digits_Buf : array (1 .. 5) of Unsigned_8 := [others => 0];
         V          : Unsigned_16 := P;
         D_Count    : Natural range 0 .. 5 := 0;
      begin
         Output (Pos) := Character'Pos (':');
         Pos := Pos + 1;
         while V > 0 and then D_Count < 5 loop
            pragma Loop_Variant (Decreases => V);
            pragma Loop_Invariant (D_Count in 0 .. 4);
            D_Count := D_Count + 1;
            Digits_Buf (D_Count) := Character'Pos ('0') + Unsigned_8 (V mod 10);
            V := V / 10;
         end loop;
         if D_Count = 0 then
            Output (Pos) := Character'Pos ('0');
            Pos := Pos + 1;
         else
            for I in reverse 1 .. D_Count loop
               pragma Loop_Invariant (Pos = Start + 1 + (D_Count - I));
               Output (Pos) := Digits_Buf (I);
               Pos := Pos + 1;
            end loop;
         end if;
      end Put_Port;

      procedure Put_Base64 (Raw_In : AC.Byte_Array; Total_In : Positive)
      with Pre  => Raw_In'First = 0
                   and then Raw_In'Last < Natural'Last
                   and then Total_In <= Raw_In'Length
                   and then Total_In <= 400
                   and then Pos <= Maximum_Head_Bytes - ((Total_In + 2) / 3) * 4,
           Post => Pos = Pos'Old + ((Total_In + 2) / 3) * 4
      is
         Start  : constant Head_Len := Pos;
         Groups : constant Positive := (Total_In + 2) / 3;
      begin
         for G in 0 .. Groups - 1 loop
            pragma Loop_Invariant (Pos = Start + G * 4);
            declare
               Base : constant Natural := G * 3;
               B0   : constant Unsigned_8 := Raw_In (Base);
               Has1 : constant Boolean    := Base + 1 < Total_In;
               Has2 : constant Boolean    := Base + 2 < Total_In;
               B1   : constant Unsigned_8 := (if Has1 then Raw_In (Base + 1) else 0);
               B2   : constant Unsigned_8 := (if Has2 then Raw_In (Base + 2) else 0);
               I0   : constant B64_Index  := Shift_Right (B0, 2) and 16#3F#;
               I1   : constant B64_Index  :=
                 (Shift_Left (B0 and 16#03#, 4) or Shift_Right (B1, 4)) and 16#3F#;
               I2   : constant B64_Index  :=
                 (Shift_Left (B1 and 16#0F#, 2) or Shift_Right (B2, 6)) and 16#3F#;
               I3   : constant B64_Index  := B2 and 16#3F#;
            begin
               Output (Pos)     := B64_Char (I0);
               Output (Pos + 1) := B64_Char (I1);
               Output (Pos + 2) := (if Has1 then B64_Char (I2) else Character'Pos ('='));
               Output (Pos + 3) := (if Has2 then B64_Char (I3) else Character'Pos ('='));
               Pos := Pos + 4;
            end;
         end loop;
      end Put_Base64;
   begin
      Output  := [others => 0];
      Out_Len := 0;
      OK      := False;

      if not Valid_HTTP_Request (Req)
        or else not AC.Valid_Secret (Secret, Secret_Len)
        or else (for some C of Peer_Host => not LHP.Valid_Peer_Byte (Unsigned_8 (Character'Pos (C))))
      then
         return;
      end if;

      --  1. Request line: <METHOD> <PATH> HTTP/1.1\r\n
      Put_Literal (Method_String (Req.Method));
      Put_Literal (" ");
      Put_Bytes (Req.Path, Req.Path_Len);
      Put_Literal (" HTTP/1.1" & ASCII.CR & ASCII.LF);

      --  2. Host header strictly from tls.svc WebPKI-verified peer + Connection: close
      Put_Literal ("Host: ");
      Put_Literal (Peer_Host);
      if Peer_Port /= 443 then
         Put_Port (Peer_Port);
      end if;
      Put_Literal (ASCII.CR & ASCII.LF & "Connection: close" & ASCII.CR & ASCII.LF);

      --  3. Validated app extra headers (forbidden-header-free, CRLF-terminated)
      if Req.Extra_Len > 0 then
         Put_Bytes (Req.Extra, Req.Extra_Len);
      end if;

      --  4. Injected authentication header
      case Req.Proto is
         when LHP.HTTP_Bearer =>
            Put_Literal ("Authorization: Bearer ");
            Put_Bytes (Secret, Secret_Len);

         when LHP.HTTP_Basic =>
            Put_Literal ("Authorization: Basic ");
            declare
               Total_In : constant Positive := Req.User_Len + 1 + Secret_Len;
               Raw_In   : AC.Byte_Array (0 .. 399) := [others => 0];
            begin
               for I in 0 .. Req.User_Len - 1 loop
                  Raw_In (I) := Req.User (I);
               end loop;
               Raw_In (Req.User_Len) := Character'Pos (':');
               for I in 0 .. Secret_Len - 1 loop
                  Raw_In (Req.User_Len + 1 + I) := Secret (I);
               end loop;
               Put_Base64 (Raw_In, Total_In);
               Raw_In := [others => 0];
            end;

         when LHP.HTTP_API_Key =>
            Put_Bytes (Req.Header_Name, Req.Header_Len);
            Put_Literal (": ");
            Put_Bytes (Secret, Secret_Len);

         when others =>
            Output := [others => 0];
            return;
      end case;

      --  5. Terminate auth header + end-of-headers blank line (\r\n\r\n)
      Output (Pos)     := 13;
      Output (Pos + 1) := 10;
      Output (Pos + 2) := 13;
      Output (Pos + 3) := 10;
      Pos := Pos + 4;

      Out_Len := Pos;
      OK      := True;
   end Format_HTTP_Head;

end HTTP_Auth_Protocol;
