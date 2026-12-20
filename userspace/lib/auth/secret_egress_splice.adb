------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Secret_Egress_Splice (SEC-029.2).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Secret_Egress_Splice with
   SPARK_Mode => On
is
   subtype B64_Index is Unsigned_8 range 0 .. 63;

   function B64_Char (Idx : B64_Index) return Unsigned_8 is
     (if Idx < 26 then
         Unsigned_8 (Character'Pos ('A')) + Idx
      elsif Idx < 52 then
         Unsigned_8 (Character'Pos ('a')) + (Idx - 26)
      elsif Idx < 62 then
         Unsigned_8 (Character'Pos ('0')) + (Idx - 52)
      elsif Idx = 62 then
         Unsigned_8 (Character'Pos ('+'))
      else
         Unsigned_8 (Character'Pos ('/')))
   with Global => null,
        Post   => Is_Base64_Output_Byte (B64_Char'Result);

   function Read_U16_LE (Buf : Wire_Buffer; Off : Natural) return Unsigned_16 is
     (Unsigned_16 (Buf (Off)) or Shift_Left (Unsigned_16 (Buf (Off + 1)), 8))
   with Global => null,
        Pre    => Off < Buf'Last;

   procedure Write_U16_LE
     (Buf : in out Wire_Buffer;
      Off : in     Natural;
      Val : in     Unsigned_16)
   with Global => null,
        Pre    => Off < Buf'Last,
        Post   => (for all K in Buf'Range =>
                     (if K /= Off and then K /= Off + 1 then Buf (K) = Buf'Old (K)))
   is
   begin
      Buf (Off)     := Unsigned_8 (Val and 16#FF#);
      Buf (Off + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
   end Write_U16_LE;

   procedure Encode_Wire
     (Pkt : in  Decoded_Packet;
      Buf : out Wire_Buffer)
   is
   begin
      Buf := [others => 0];
      Write_U16_LE (Buf, 0, Pkt.Port);
      Buf (2) := Unsigned_8 (SEP.Framing_Mode'Enum_Rep (Pkt.Mode));
      Buf (3) := Unsigned_8 (Pkt.Peer_Len);
      Write_U16_LE (Buf, 4, Unsigned_16 (Pkt.Prefix_Len));
      Write_U16_LE (Buf, 6, Unsigned_16 (Pkt.Inner_Prefix_Len));
      Write_U16_LE (Buf, 8, Unsigned_16 (Pkt.Secret_Len));
      Buf (10) := Unsigned_8 (Pkt.Suffix_Len);
      --  Bytes 11..15 remain 0 from initialization above.

      for I in 0 .. Pkt.Peer_Len - 1 loop
         pragma Loop_Invariant (for all K in 11 .. 15 => Buf (K) = 0);
         Buf (SEP.Off_Peer + I) := Pkt.Peer (I);
      end loop;
      for I in 0 .. Pkt.Prefix_Len - 1 loop
         pragma Loop_Invariant (for all K in 11 .. 15 => Buf (K) = 0);
         Buf (SEP.Off_Prefix + I) := Pkt.Prefix (I);
      end loop;
      for I in 0 .. Pkt.Inner_Prefix_Len - 1 loop
         pragma Loop_Invariant (for all K in 11 .. 15 => Buf (K) = 0);
         Buf (SEP.Off_Inner_Prefix + I) := Pkt.Inner_Prefix (I);
      end loop;
      for I in 0 .. Pkt.Secret_Len - 1 loop
         pragma Loop_Invariant (for all K in 11 .. 15 => Buf (K) = 0);
         Buf (SEP.Off_Secret + I) := Pkt.Secret (I);
      end loop;
      for I in 0 .. Pkt.Suffix_Len - 1 loop
         pragma Loop_Invariant (for all K in 11 .. 15 => Buf (K) = 0);
         Buf (SEP.Off_Suffix + I) := Pkt.Suffix (I);
      end loop;
   end Encode_Wire;

   procedure Decode_Wire
     (Buf : in  Wire_Buffer;
      Pkt : out Decoded_Packet;
      OK  : out Boolean)
   is
      Port_V   : constant Unsigned_16 := Read_U16_LE (Buf, 0);
      Mode_Raw : constant Unsigned_8  := Buf (2);
      Peer_L   : constant Natural     := Natural (Buf (3));
      Pref_L   : constant Natural     := Natural (Read_U16_LE (Buf, 4));
      IPref_L  : constant Natural     := Natural (Read_U16_LE (Buf, 6));
      Sec_L    : constant Natural     := Natural (Read_U16_LE (Buf, 8));
      Suff_L   : constant Natural     := Natural (Buf (10));
      Res_OK   : constant Boolean     :=
        Buf (11) = 0 and then Buf (12) = 0 and then Buf (13) = 0
        and then Buf (14) = 0 and then Buf (15) = 0;
   begin
      Pkt := Empty_Packet;
      OK  := False;

      if not Res_OK
        or else Port_V = 0
        or else not SEP.Valid_Mode_Byte (Mode_Raw)
        or else Peer_L not in 1 .. SEP.Maximum_Peer_Bytes
        or else Pref_L > SEP.Maximum_Prefix_Bytes
        or else IPref_L > SEP.Maximum_Inner_Prefix_Bytes
        or else Sec_L not in 1 .. SEP.Maximum_Secret_Bytes
        or else Suff_L > SEP.Maximum_Suffix_Bytes
      then
         return;
      end if;

      Pkt.Port             := Port_V;
      Pkt.Mode             := SEP.To_Framing_Mode (Mode_Raw);
      Pkt.Peer_Len         := Peer_L;
      Pkt.Prefix_Len       := Pref_L;
      Pkt.Inner_Prefix_Len := IPref_L;
      Pkt.Secret_Len       := Sec_L;
      Pkt.Suffix_Len       := Suff_L;

      for I in 0 .. Peer_L - 1 loop
         Pkt.Peer (I) := Buf (SEP.Off_Peer + I);
      end loop;
      for I in 0 .. Pref_L - 1 loop
         Pkt.Prefix (I) := Buf (SEP.Off_Prefix + I);
      end loop;
      for I in 0 .. IPref_L - 1 loop
         Pkt.Inner_Prefix (I) := Buf (SEP.Off_Inner_Prefix + I);
      end loop;
      for I in 0 .. Sec_L - 1 loop
         Pkt.Secret (I) := Buf (SEP.Off_Secret + I);
      end loop;
      for I in 0 .. Suff_L - 1 loop
         Pkt.Suffix (I) := Buf (SEP.Off_Suffix + I);
      end loop;

      if not Packet_Well_Formed (Pkt) then
         Pkt := Empty_Packet;
         return;
      end if;

      OK := True;
   end Decode_Wire;

   procedure Authorize_And_Splice
     (Chan_Owner       : in     Unsigned_64;
      Chan_Established : in     Boolean;
      Chan_Peer        : in     Peer_Buffer;
      Chan_Peer_Len    : in     Peer_Len_Type;
      Chan_Port        : in     Unsigned_16;
      Chan_Bytes_Tx    : in     Unsigned_64;
      Auth_Splice_Used : in out Boolean;
      Client_PID       : in     Unsigned_64;
      Pkt              : in     Decoded_Packet;
      Output           : out    Splice_Buffer;
      Out_Len          : out    Splice_Len_Type;
      Status           : out    SEP.Egress_Error;
      OK               : out    Boolean)
   is
      Pos : Splice_Len_Type := 0;
   begin
      Output  := [others => 0];
      Out_Len := 0;
      OK      := False;

      --  Gate 1: Ownership check BEFORE burning Auth_Splice_Used so a rogue
      --  caller cannot burn another process's channel by guessing Channel_ID.
      if Chan_Owner = 0 or else Chan_Owner /= Client_PID then
         Status := SEP.Err_Wrong_Owner;
         return;
      end if;

      --  Gate 2: Channel must have completed handshake and be Established.
      if not Chan_Established then
         Status := SEP.Err_Not_Established;
         return;
      end if;

      --  Gate 3: Strict one-shot check & UNCONDITIONAL burn BEFORE checking
      --  peer/port/pre-auth/framing (blocks oracle probing on a channel).
      if Auth_Splice_Used then
         Status := SEP.Err_Already_Used;
         return;
      end if;
      Auth_Splice_Used := True;

      --  Gate 4: Exact port match.
      if Chan_Port = 0 or else Chan_Port /= Pkt.Port then
         Status := SEP.Err_Port_Mismatch;
         return;
      end if;

      --  Gate 5: Exact normalized lowercase peer match.
      if not Peers_Match (Chan_Peer, Chan_Peer_Len, Pkt.Peer, Pkt.Peer_Len) then
         Status := SEP.Err_Peer_Mismatch;
         return;
      end if;

      --  Gate 6: Pre-auth byte cap (<= 512 bytes transmitted prior to auth).
      if Chan_Bytes_Tx > SEP.Maximum_Pre_Auth_Bytes then
         Status := SEP.Err_Pre_Auth_Exceeded;
         return;
      end if;

      --  Gate 7: Framing & secret well-formedness.
      if not Packet_Well_Formed (Pkt) then
         Status := SEP.Err_Bad_Framing;
         return;
      end if;

      --  Wave 4: Emit structured protocol-typed auth line (zero freeform prefix!)
      declare
         procedure Put_Literal (Lit : String)
         with Pre  => Lit'Length > 0 and then Pos <= SEP.Maximum_Spliced_Bytes - Lit'Length,
              Post => Pos = Pos'Old + Lit'Length
                      and then (for all K in 0 .. Pos'Old - 1 => Output (K) = Output'Old (K))
                      and then (for all K in 0 .. Lit'Length - 1 =>
                                  Output (Pos'Old + K) = Character'Pos (Lit (Lit'First + K)))
         is
            Start : constant Splice_Len_Type := Pos;
         begin
            for I in 0 .. Lit'Length - 1 loop
               pragma Loop_Invariant (Pos = Start + I);
               pragma Loop_Invariant
                 (for all K in 0 .. Start - 1 => Output (K) = Output'Loop_Entry (K));
               pragma Loop_Invariant
                 (for all K in 0 .. I - 1 => Output (Start + K) = Character'Pos (Lit (Lit'First + K)));
               Output (Pos) := Character'Pos (Lit (Lit'First + I));
               Pos := Pos + 1;
            end loop;
         end Put_Literal;

         procedure Put_Base64 (Raw_In : Byte_Array; Total_In : Positive)
         with Pre  => Raw_In'First = 0
                      and then Raw_In'Last < Natural'Last
                      and then Total_In <= Raw_In'Length
                      and then Total_In <= 400
                      and then Pos <= SEP.Maximum_Spliced_Bytes - ((Total_In + 2) / 3) * 4,
              Post => Pos = Pos'Old + ((Total_In + 2) / 3) * 4
                      and then (for all K in 0 .. Pos'Old - 1 => Output (K) = Output'Old (K))
                      and then (for all K in Pos'Old .. Pos - 1 => Is_Base64_Output_Byte (Output (K)))
         is
            Start  : constant Splice_Len_Type := Pos;
            Groups : constant Positive := (Total_In + 2) / 3;
         begin
            for G in 0 .. Groups - 1 loop
               pragma Loop_Invariant (Pos = Start + G * 4);
               pragma Loop_Invariant
                 (for all K in 0 .. Start - 1 => Output (K) = Output'Loop_Entry (K));
               pragma Loop_Invariant
                 (for all K in Start .. Pos - 1 => Is_Base64_Output_Byte (Output (K)));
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
         case Pkt.Mode is
            when SEP.Template_IMAP_Login =>
               --  <Tag> LOGIN "<Esc(User)>" "<Esc(Secret)>"\r\n
               for I in 0 .. Pkt.Prefix_Len - 1 loop
                  pragma Loop_Invariant (Pos = I);
                  pragma Loop_Invariant (for all K in 0 .. I - 1 => Output (K) = Pkt.Prefix (K));
                  Output (Pos) := Pkt.Prefix (I);
                  Pos := Pos + 1;
               end loop;
               Put_Literal (" LOGIN """);
               for I in 0 .. Pkt.Inner_Prefix_Len - 1 loop
                  pragma Loop_Invariant (Pos >= Pkt.Prefix_Len + 8 + I);
                  pragma Loop_Invariant (Pos <= Pkt.Prefix_Len + 8 + 2 * I);
                  pragma Loop_Invariant (for all K in 0 .. Pkt.Prefix_Len - 1 => Output (K) = Pkt.Prefix (K));
                  pragma Loop_Invariant (Output (Pkt.Prefix_Len) = Character'Pos (' '));
                  pragma Loop_Invariant (Output (Pkt.Prefix_Len + 1) = Character'Pos ('L'));
                  pragma Loop_Invariant (Output (Pkt.Prefix_Len + 5) = Character'Pos ('N'));
                  declare
                     B : constant Unsigned_8 := Pkt.Inner_Prefix (I);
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
                  Sec_Start : constant Splice_Len_Type := Pos;
               begin
                  for I in 0 .. Pkt.Secret_Len - 1 loop
                     pragma Loop_Invariant (Pos >= Sec_Start + I);
                     pragma Loop_Invariant (Pos <= Sec_Start + 2 * I);
                     pragma Loop_Invariant (for all K in 0 .. Pkt.Prefix_Len - 1 => Output (K) = Pkt.Prefix (K));
                     pragma Loop_Invariant (Output (Pkt.Prefix_Len) = Character'Pos (' '));
                     pragma Loop_Invariant (Output (Pkt.Prefix_Len + 1) = Character'Pos ('L'));
                     pragma Loop_Invariant (Output (Pkt.Prefix_Len + 5) = Character'Pos ('N'));
                     declare
                        B : constant Unsigned_8 := Pkt.Secret (I);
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
               Output (Pos) := Character'Pos ('"');
               Pos := Pos + 1;

            when SEP.Template_SMTP_Auth_Plain =>
               --  AUTH PLAIN <Base64(\0<User>\0<Secret>)>\r\n
               Put_Literal ("AUTH PLAIN ");
               declare
                  Total_In : constant Positive := 2 + Pkt.Inner_Prefix_Len + Pkt.Secret_Len;
                  Raw_In   : Byte_Array (0 .. 399) := [others => 0];
               begin
                  Raw_In (0) := 0;
                  for I in 0 .. Pkt.Inner_Prefix_Len - 1 loop
                     Raw_In (1 + I) := Pkt.Inner_Prefix (I);
                  end loop;
                  Raw_In (1 + Pkt.Inner_Prefix_Len) := 0;
                  for I in 0 .. Pkt.Secret_Len - 1 loop
                     Raw_In (2 + Pkt.Inner_Prefix_Len + I) := Pkt.Secret (I);
                  end loop;
                  Put_Base64 (Raw_In, Total_In);
                  Raw_In := [others => 0];
               end;

            when SEP.Template_HTTP_Bearer =>
               --  Authorization: Bearer <Secret>\r\n
               Put_Literal ("Authorization: Bearer ");
               for I in 0 .. Pkt.Secret_Len - 1 loop
                  pragma Loop_Invariant (Pos = 22 + I);
                  pragma Loop_Invariant (Output (0) = Character'Pos ('A'));
                  pragma Loop_Invariant
                    (for all K in 0 .. I - 1 => Output (22 + K) = Pkt.Secret (K));
                  Output (Pos) := Pkt.Secret (I);
                  Pos := Pos + 1;
               end loop;

            when SEP.Template_HTTP_Basic =>
               --  Authorization: Basic <Base64(<User>:<Secret>)>\r\n
               Put_Literal ("Authorization: Basic ");
               declare
                  Total_In : constant Positive := 1 + Pkt.Inner_Prefix_Len + Pkt.Secret_Len;
                  Raw_In   : Byte_Array (0 .. 399) := [others => 0];
               begin
                  for I in 0 .. Pkt.Inner_Prefix_Len - 1 loop
                     Raw_In (I) := Pkt.Inner_Prefix (I);
                  end loop;
                  Raw_In (Pkt.Inner_Prefix_Len) := Character'Pos (':');
                  for I in 0 .. Pkt.Secret_Len - 1 loop
                     Raw_In (1 + Pkt.Inner_Prefix_Len + I) := Pkt.Secret (I);
                  end loop;
                  Put_Base64 (Raw_In, Total_In);
                  Raw_In := [others => 0];
               end;
         end case;

         --  Always terminate with canonical CRLF (never caller-smuggled trailer).
         Output (Pos)     := 13;
         Output (Pos + 1) := 10;
         Pos := Pos + 2;
      end;

      Out_Len := Pos;
      Status  := SEP.Err_None;
      OK      := True;
   end Authorize_And_Splice;

   procedure Clear_Packet (Pkt : out Decoded_Packet) is
   begin
      Pkt := Empty_Packet;
   end Clear_Packet;

end Secret_Egress_Splice;
