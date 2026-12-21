------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK SMTP AUTH PLAIN formatter and bounded single-line reply parser.
------------------------------------------------------------------------------
pragma Ada_2022;

package body SMTP_Login_Protocol with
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

   procedure Format_SMTP_Auth_Plain
     (Req        : in  AC.Decoded_Auth_Request;
      Secret     : in  AC.Secret_Buffer;
      Secret_Len : in  AC.Secret_Len_Type;
      Output     : out AC.Command_Buffer;
      Out_Len    : out AC.Command_Len;
      OK         : out Boolean)
   is
      Pos : AC.Command_Len := 0;

      procedure Put_Literal (Lit : String)
      with Pre  => Lit'Length > 0 and then Pos <= AC.Maximum_Command_Bytes - Lit'Length,
           Post => Pos = Pos'Old + Lit'Length
                   and then (for all K in 0 .. Pos'Old - 1 => Output (K) = Output'Old (K))
                   and then (for all K in 0 .. Lit'Length - 1 =>
                               Output (Pos'Old + K) = Character'Pos (Lit (Lit'First + K)))
      is
         Start : constant AC.Command_Len := Pos;
      begin
         for I in 0 .. Lit'Length - 1 loop
            pragma Loop_Invariant (Pos = Start + I);
            pragma Loop_Invariant
              (for all K in 0 .. Start - 1 => Output (K) = Output'Loop_Entry (K));
            pragma Loop_Invariant
              (for all K in 0 .. I - 1 =>
                 Output (Start + K) = Character'Pos (Lit (Lit'First + K)));
            Output (Pos) := Character'Pos (Lit (Lit'First + I));
            Pos := Pos + 1;
         end loop;
      end Put_Literal;

      procedure Put_Base64 (Raw_In : AC.Byte_Array; Total_In : Positive)
      with Pre  => Raw_In'First = 0
                   and then Raw_In'Last < Natural'Last
                   and then Total_In <= Raw_In'Length
                   and then Total_In <= 400
                   and then Pos <= AC.Maximum_Command_Bytes - ((Total_In + 2) / 3) * 4,
           Post => Pos = Pos'Old + ((Total_In + 2) / 3) * 4
                   and then (for all K in 0 .. Pos'Old - 1 => Output (K) = Output'Old (K))
                   and then (for all K in Pos'Old .. Pos - 1 => Is_Base64_Byte (Output (K)))
      is
         Start  : constant AC.Command_Len := Pos;
         Groups : constant Positive := (Total_In + 2) / 3;
      begin
         for G in 0 .. Groups - 1 loop
            pragma Loop_Invariant (Pos = Start + G * 4);
            pragma Loop_Invariant
              (for all K in 0 .. Start - 1 => Output (K) = Output'Loop_Entry (K));
            pragma Loop_Invariant
              (for all K in Start .. Pos - 1 => Is_Base64_Byte (Output (K)));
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

      if Req.Proto /= LHP.SMTP_Auth_Plain
        or else not AC.Valid_Auth_Request (Req)
        or else not AC.Valid_Secret (Secret, Secret_Len)
      then
         return;
      end if;

      Put_Literal ("AUTH PLAIN ");
      declare
         Total_In : constant Positive := 2 + Req.User_Len + Secret_Len;
         Raw_In   : AC.Byte_Array (0 .. 399) := [others => 0];
      begin
         Raw_In (0) := 0;
         for I in 0 .. Req.User_Len - 1 loop
            Raw_In (1 + I) := Req.User (I);
         end loop;
         Raw_In (1 + Req.User_Len) := 0;
         for I in 0 .. Secret_Len - 1 loop
            Raw_In (2 + Req.User_Len + I) := Secret (I);
         end loop;
         Put_Base64 (Raw_In, Total_In);
         Raw_In := [others => 0];
      end;

      Output (Pos)     := 13;
      Output (Pos + 1) := 10;
      Pos := Pos + 2;

      Out_Len := Pos;
      OK      := True;
   end Format_SMTP_Auth_Plain;

   function Parse_SMTP_Line (Line : AC.Byte_Array; Len : Natural) return SMTP_Reply_Line is
      D0, D1, D2 : Unsigned_8;
   begin
      if Len < 3 or else not AC.Has_No_Control_Bytes (Line, Len) then
         return (Valid => False, Code => 0, Continuation => False);
      end if;
      D0 := Line (0);
      D1 := Line (1);
      D2 := Line (2);
      if D0 not in Character'Pos ('0') .. Character'Pos ('9')
        or else D1 not in Character'Pos ('0') .. Character'Pos ('9')
        or else D2 not in Character'Pos ('0') .. Character'Pos ('9')
      then
         return (Valid => False, Code => 0, Continuation => False);
      end if;
      if Len >= 4 and then Line (3) /= Character'Pos (' ') and then Line (3) /= Character'Pos ('-') then
         return (Valid => False, Code => 0, Continuation => False);
      end if;
      return
        (Valid        => True,
         Code         => Natural (D0 - Character'Pos ('0')) * 100
                         + Natural (D1 - Character'Pos ('0')) * 10
                         + Natural (D2 - Character'Pos ('0')),
         Continuation => Len >= 4 and then Line (3) = Character'Pos ('-'));
   end Parse_SMTP_Line;

end SMTP_Login_Protocol;
