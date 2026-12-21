------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK IMAP LOGIN formatter and bounded single-line reply parser.
------------------------------------------------------------------------------
pragma Ada_2022;

package body IMAP_Login_Protocol with
   SPARK_Mode => On
is
   procedure Format_IMAP_Login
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
   begin
      Output  := [others => 0];
      Out_Len := 0;
      OK      := False;

      if Req.Proto /= LHP.IMAP_Login
        or else not AC.Valid_Auth_Request (Req)
        or else not AC.Valid_Secret (Secret, Secret_Len)
      then
         return;
      end if;

      for I in 0 .. Req.Tag_Len - 1 loop
         pragma Loop_Invariant (Pos = I);
         pragma Loop_Invariant (for all K in 0 .. I - 1 => Output (K) = Req.Tag (K));
         Output (Pos) := Req.Tag (I);
         Pos := Pos + 1;
      end loop;
      Put_Literal (" LOGIN """);
      for I in 0 .. Req.User_Len - 1 loop
         pragma Loop_Invariant (Pos >= Req.Tag_Len + 8 + I);
         pragma Loop_Invariant (Pos <= Req.Tag_Len + 8 + 2 * I);
         pragma Loop_Invariant (for all K in 0 .. Req.Tag_Len - 1 => Output (K) = Req.Tag (K));
         pragma Loop_Invariant (Output (Req.Tag_Len) = Character'Pos (' '));
         pragma Loop_Invariant (Output (Req.Tag_Len + 1) = Character'Pos ('L'));
         pragma Loop_Invariant (Output (Req.Tag_Len + 5) = Character'Pos ('N'));
         declare
            B : constant Unsigned_8 := Req.User (I);
         begin
            if B = Character'Pos ('\') or else B = Character'Pos ('"') then
               Output (Pos) := Character'Pos ('\');
               Pos := Pos + 1;
            end if;
            Output (Pos) := B;
            Pos := Pos + 1;
         end;
      end loop;
      Put_Literal (""" """);
      declare
         Sec_Start : constant AC.Command_Len := Pos;
      begin
         for I in 0 .. Secret_Len - 1 loop
            pragma Loop_Invariant (Pos >= Sec_Start + I);
            pragma Loop_Invariant (Pos <= Sec_Start + 2 * I);
            pragma Loop_Invariant (for all K in 0 .. Req.Tag_Len - 1 => Output (K) = Req.Tag (K));
            pragma Loop_Invariant (Output (Req.Tag_Len) = Character'Pos (' '));
            pragma Loop_Invariant (Output (Req.Tag_Len + 1) = Character'Pos ('L'));
            pragma Loop_Invariant (Output (Req.Tag_Len + 5) = Character'Pos ('N'));
            declare
               B : constant Unsigned_8 := Secret (I);
            begin
               if B = Character'Pos ('\') or else B = Character'Pos ('"') then
                  Output (Pos) := Character'Pos ('\');
                  Pos := Pos + 1;
               end if;
               Output (Pos) := B;
               Pos := Pos + 1;
            end;
         end loop;
      end;
      Output (Pos)     := Character'Pos ('"');
      Output (Pos + 1) := 13;
      Output (Pos + 2) := 10;
      Pos := Pos + 3;

      Out_Len := Pos;
      OK      := True;
   end Format_IMAP_Login;

   function IMAP_Greeting_Is_OK (Line : AC.Byte_Array; Len : Natural) return Boolean is
   begin
      if Len < 4 or else not AC.Has_No_Control_Bytes (Line, Len) then
         return False;
      end if;
      --  SEC-029.7 H5: Reject literal indicators '{N}' in greeting line.
      if Line (Len - 1) = Character'Pos ('}') then
         return False;
      end if;
      return Line (0) = Character'Pos ('*')
        and then Line (1) = Character'Pos (' ')
        and then AC.Upper (Line (2)) = Character'Pos ('O')
        and then AC.Upper (Line (3)) = Character'Pos ('K')
        and then (Len = 4 or else Line (4) = Character'Pos (' '));
   end IMAP_Greeting_Is_OK;

   function Classify_IMAP_Line
     (Line    : AC.Byte_Array;
      Len     : Natural;
      Tag     : AC.Tag_Buffer;
      Tag_Len : AC.Tag_Len_Type) return IMAP_Line_Kind
   is
   begin
      if Len = 0 or else not AC.Has_No_Control_Bytes (Line, Len) then
         return IMAP_Malformed;
      end if;
      --  SEC-029.7 H5: Reject IMAP literal indicators ('{N}') so a malicious
      --  server cannot smuggle a fake tagged "A001 OK" inside a literal payload.
      if Line (Len - 1) = Character'Pos ('}') then
         return IMAP_Malformed;
      end if;
      if Len >= 2 and then Line (0) = Character'Pos ('*') and then Line (1) = Character'Pos (' ') then
         --  SEC-029.7 H5: Treat untagged "* BYE" as immediate auth failure!
         if Len >= 5
           and then AC.Upper (Line (2)) = Character'Pos ('B')
           and then AC.Upper (Line (3)) = Character'Pos ('Y')
           and then AC.Upper (Line (4)) = Character'Pos ('E')
           and then (Len = 5 or else Line (5) = Character'Pos (' '))
         then
            return IMAP_Tag_Rejected;
         end if;
         return IMAP_Untagged;
      end if;
      if Len < Tag_Len + 3 then
         return IMAP_Malformed;
      end if;
      for I in 0 .. Tag_Len - 1 loop
         if Line (I) /= Tag (I) then
            return IMAP_Malformed;
         end if;
      end loop;
      if Line (Tag_Len) /= Character'Pos (' ') then
         return IMAP_Malformed;
      end if;
      if AC.Upper (Line (Tag_Len + 1)) = Character'Pos ('O')
        and then AC.Upper (Line (Tag_Len + 2)) = Character'Pos ('K')
        and then (Len = Tag_Len + 3 or else Line (Tag_Len + 3) = Character'Pos (' '))
      then
         return IMAP_Tag_OK;
      end if;
      if AC.Upper (Line (Tag_Len + 1)) = Character'Pos ('N')
        and then AC.Upper (Line (Tag_Len + 2)) = Character'Pos ('O')
        and then (Len = Tag_Len + 3 or else Line (Tag_Len + 3) = Character'Pos (' '))
      then
         return IMAP_Tag_Rejected;
      end if;
      if Len >= Tag_Len + 4
        and then AC.Upper (Line (Tag_Len + 1)) = Character'Pos ('B')
        and then AC.Upper (Line (Tag_Len + 2)) = Character'Pos ('A')
        and then AC.Upper (Line (Tag_Len + 3)) = Character'Pos ('D')
        and then (Len = Tag_Len + 4 or else Line (Tag_Len + 4) = Character'Pos (' '))
      then
         return IMAP_Tag_Rejected;
      end if;
      return IMAP_Malformed;
   end Classify_IMAP_Line;

end IMAP_Login_Protocol;
