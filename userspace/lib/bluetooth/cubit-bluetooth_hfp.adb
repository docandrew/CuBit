------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_HFP with
   SPARK_Mode => On
is
   --  Reversed CRC-8 table (ETSI TS 07.10 §B.3.5, polynomial 0xE0).
   type CRC_Table_Type is array (Octet) of Octet;
   CRC_Table : constant CRC_Table_Type :=
     [16#00#, 16#91#, 16#E3#, 16#72#, 16#07#, 16#96#, 16#E4#, 16#75#,
      16#0E#, 16#9F#, 16#ED#, 16#7C#, 16#09#, 16#98#, 16#EA#, 16#7B#,
      16#1C#, 16#8D#, 16#FF#, 16#6E#, 16#1B#, 16#8A#, 16#F8#, 16#69#,
      16#12#, 16#83#, 16#F1#, 16#60#, 16#15#, 16#84#, 16#F6#, 16#67#,
      16#38#, 16#A9#, 16#DB#, 16#4A#, 16#3F#, 16#AE#, 16#DC#, 16#4D#,
      16#36#, 16#A7#, 16#D5#, 16#44#, 16#31#, 16#A0#, 16#D2#, 16#43#,
      16#24#, 16#B5#, 16#C7#, 16#56#, 16#23#, 16#B2#, 16#C0#, 16#51#,
      16#2A#, 16#BB#, 16#C9#, 16#58#, 16#2D#, 16#BC#, 16#CE#, 16#5F#,
      16#70#, 16#E1#, 16#93#, 16#02#, 16#77#, 16#E6#, 16#94#, 16#05#,
      16#7E#, 16#EF#, 16#9D#, 16#0C#, 16#79#, 16#E8#, 16#9A#, 16#0B#,
      16#6C#, 16#FD#, 16#8F#, 16#1E#, 16#6B#, 16#FA#, 16#88#, 16#19#,
      16#62#, 16#F3#, 16#81#, 16#10#, 16#65#, 16#F4#, 16#86#, 16#17#,
      16#48#, 16#D9#, 16#AB#, 16#3A#, 16#4F#, 16#DE#, 16#AC#, 16#3D#,
      16#46#, 16#D7#, 16#A5#, 16#34#, 16#41#, 16#D0#, 16#A2#, 16#33#,
      16#54#, 16#C5#, 16#B7#, 16#26#, 16#53#, 16#C2#, 16#B0#, 16#21#,
      16#5A#, 16#CB#, 16#B9#, 16#28#, 16#5D#, 16#CC#, 16#BE#, 16#2F#,
      16#E0#, 16#71#, 16#03#, 16#92#, 16#E7#, 16#76#, 16#04#, 16#95#,
      16#EE#, 16#7F#, 16#0D#, 16#9C#, 16#E9#, 16#78#, 16#0A#, 16#9B#,
      16#FC#, 16#6D#, 16#1F#, 16#8E#, 16#FB#, 16#6A#, 16#18#, 16#89#,
      16#F2#, 16#63#, 16#11#, 16#80#, 16#F5#, 16#64#, 16#16#, 16#87#,
      16#D8#, 16#49#, 16#3B#, 16#AA#, 16#DF#, 16#4E#, 16#3C#, 16#AD#,
      16#D6#, 16#47#, 16#35#, 16#A4#, 16#D1#, 16#40#, 16#32#, 16#A3#,
      16#C4#, 16#55#, 16#27#, 16#B6#, 16#C3#, 16#52#, 16#20#, 16#B1#,
      16#CA#, 16#5B#, 16#29#, 16#B8#, 16#CD#, 16#5C#, 16#2E#, 16#BF#,
      16#90#, 16#01#, 16#73#, 16#E2#, 16#97#, 16#06#, 16#74#, 16#E5#,
      16#9E#, 16#0F#, 16#7D#, 16#EC#, 16#99#, 16#08#, 16#7A#, 16#EB#,
      16#8C#, 16#1D#, 16#6F#, 16#FE#, 16#8B#, 16#1A#, 16#68#, 16#F9#,
      16#82#, 16#13#, 16#61#, 16#F0#, 16#85#, 16#14#, 16#66#, 16#F7#,
      16#A8#, 16#39#, 16#4B#, 16#DA#, 16#AF#, 16#3E#, 16#4C#, 16#DD#,
      16#A6#, 16#37#, 16#45#, 16#D4#, 16#A1#, 16#30#, 16#42#, 16#D3#,
      16#B4#, 16#25#, 16#57#, 16#C6#, 16#B3#, 16#22#, 16#50#, 16#C1#,
      16#BA#, 16#2B#, 16#59#, 16#C8#, 16#BD#, 16#2C#, 16#5E#, 16#CF#];

   function Compute_FCS (Data : Octet_Array) return Octet is
      FCS : Octet := 16#FF#;
   begin
      for I in Data'Range loop
         FCS := CRC_Table (FCS xor Data (I));
      end loop;
      return 16#FF# - FCS;
   end Compute_FCS;

   function Make_Address (DLCI : RFCOMM_DLCI; CR : Boolean) return Octet is
     (Octet (Shift_Left (Unsigned_8 (DLCI), 2))
      or (if CR then Octet (16#02#) else Octet (0))
      or Octet (16#01#));

   procedure Build_SABM
     (DLCI      : RFCOMM_DLCI;
      Initiator : Boolean;
      Packet    : out RFCOMM_Packet)
   is
   begin
      Packet := (Length => 4, Data => [others => 0]);
      Packet.Data (1) := Make_Address (DLCI, CR => Initiator);
      Packet.Data (2) := Ctrl_SABM or 16#10#;  --  P=1
      Packet.Data (3) := 16#01#;               --  Length = 0, EA = 1
      Packet.Data (4) := Compute_FCS (Packet.Data (1 .. 3));
   end Build_SABM;

   procedure Build_UA
     (DLCI      : RFCOMM_DLCI;
      Initiator : Boolean;
      Packet    : out RFCOMM_Packet)
   is
   begin
      Packet := (Length => 4, Data => [others => 0]);
      Packet.Data (1) := Make_Address (DLCI, CR => not Initiator);
      Packet.Data (2) := Ctrl_UA or 16#10#;    --  F=1
      Packet.Data (3) := 16#01#;
      Packet.Data (4) := Compute_FCS (Packet.Data (1 .. 3));
   end Build_UA;

   procedure Build_PN
     (Target_DLCI : RFCOMM_DLCI;
      Is_Command  : Boolean;
      Initiator   : Boolean;
      MTU         : Unsigned_16;
      Credits     : Octet;
      Packet      : out RFCOMM_Packet)
   is
   begin
      Packet := (Length => 14, Data => [others => 0]);
      Packet.Data (1) := Make_Address (DLCI_Control, CR => Initiator);
      Packet.Data (2) := Ctrl_UIH;
      Packet.Data (3) := Octet (Shift_Left (Unsigned_8 (10), 1) or 1);
      --  PN MCC: Type=0x80 | C/R(bit1) | EA(bit0), Len=8<<1 | 1 = 0x11
      Packet.Data (4) := Mux_PN or (if Is_Command then Octet (16#03#) else Octet (16#01#));
      Packet.Data (5) := 16#11#;
      Packet.Data (6) := Octet (Target_DLCI);
      --  Credit-based flow control: 0xF0 on cmd, 0xE0 on rsp
      Packet.Data (7) := (if Is_Command then 16#F0# else 16#E0#);
      Packet.Data (8) := 0;                    --  Priority
      Packet.Data (9) := 0;                    --  T1
      Packet.Data (10) := LE16_Lo (MTU);
      Packet.Data (11) := LE16_Hi (MTU);
      Packet.Data (12) := 0;                   --  Max retransmissions
      Packet.Data (13) := Credits;
      Packet.Data (14) := Compute_FCS (Packet.Data (1 .. 2));
   end Build_PN;

   procedure Build_MSC
     (Target_DLCI : RFCOMM_DLCI;
      Is_Command  : Boolean;
      Initiator   : Boolean;
      Packet      : out RFCOMM_Packet)
   is
   begin
      Packet := (Length => 8, Data => [others => 0]);
      Packet.Data (1) := Make_Address (DLCI_Control, CR => Initiator);
      Packet.Data (2) := Ctrl_UIH;
      Packet.Data (3) := Octet (Shift_Left (Unsigned_8 (4), 1) or 1);
      Packet.Data (4) := Mux_MSC or (if Is_Command then Octet (16#03#) else Octet (16#01#));
      Packet.Data (5) := 16#05#;               --  2-byte value (2 << 1 | 1)
      Packet.Data (6) := Make_Address (Target_DLCI, CR => True);
      Packet.Data (7) := 16#8D#;               --  DV=1, RTR=1, RTC=1, EA=1
      Packet.Data (8) := Compute_FCS (Packet.Data (1 .. 2));
   end Build_MSC;

   procedure Build_UIH_Text
     (DLCI           : RFCOMM_DLCI;
      Initiator      : Boolean;
      Text           : String;
      Packet         : out RFCOMM_Packet;
      Return_Credits : Octet := 0)
   is
      With_Credit : constant Boolean :=
        Return_Credits > 0 and then DLCI /= DLCI_Control;
      Payload_Off : constant Positive := (if With_Credit then 5 else 4);
   begin
      Packet := (Length => Text'Length + (if With_Credit then 5 else 4),
                 Data   => [others => 0]);
      Packet.Data (1) := Make_Address (DLCI, CR => Initiator);
      Packet.Data (2) := (if With_Credit then Ctrl_UIH or 16#10# else Ctrl_UIH);
      Packet.Data (3) := Octet (Shift_Left (Unsigned_8 (Text'Length), 1) or 1);
      if With_Credit then
         Packet.Data (4) := Return_Credits;
      end if;
      for I in 0 .. Text'Length - 1 loop
         Packet.Data (Payload_Off + I) := Octet (Character'Pos (Text (Text'First + I)));
      end loop;
      Packet.Data (Packet.Length) := Compute_FCS (Packet.Data (1 .. 2));
   end Build_UIH_Text;

   procedure Decode_Frame
     (PDU    : Octet_Array;
      Frame  : out Decoded_RFCOMM_Frame;
      Status : out Decode_Status)
   is
   begin
      Frame := (others => <>);
      if PDU'Length < 4 then
         Status := Truncated;
         return;
      end if;
      declare
         First   : constant Positive := PDU'First;
         Addr_B  : constant Octet := PDU (First);
         Ctrl_B  : constant Octet := PDU (First + 1);
         Len_B0  : constant Octet := PDU (First + 2);
         Base_C  : constant Octet := Ctrl_B and 16#EF#;
         PF      : constant Boolean := (Ctrl_B and 16#10#) /= 0;
         DLCI_U  : constant Unsigned_8 := Shift_Right (Unsigned_8 (Addr_B), 2) and 16#3F#;
         Hdr_Len : Natural;
         Info_Sz : Natural;
         FCS_End : Positive;
         Info_At : Natural;
      begin
         if DLCI_U > Unsigned_8 (RFCOMM_DLCI'Last) then
            Status := Malformed;
            return;
         end if;
         if (Len_B0 and 16#01#) /= 0 then
            Hdr_Len := 3;
            Info_Sz := Natural (Shift_Right (Unsigned_8 (Len_B0), 1));
         else
            if PDU'Length < 5 then
               Status := Truncated;
               return;
            end if;
            Hdr_Len := 4;
            Info_Sz := Natural (Shift_Right (Unsigned_8 (Len_B0), 1))
              + Natural (PDU (First + 3)) * 128;
         end if;

         --  UIH checks FCS over 2 bytes (Addr, Ctrl); all others check 3 bytes.
         FCS_End := (if Base_C = Ctrl_UIH then First + 1 else First + 2);
         declare
            Credit_Bytes : constant Natural :=
              (if Base_C = Ctrl_UIH and then PF and then DLCI_U /= 0 then 1 else 0);
            Total_Needed : constant Natural := Hdr_Len + Credit_Bytes + Info_Sz + 1;
         begin
            if Total_Needed > PDU'Length then
               Status := Truncated;
               return;
            end if;
            declare
               Wire_FCS : constant Octet := PDU (First + (Total_Needed - 1));
               Calc_FCS : constant Octet := Compute_FCS (PDU (First .. FCS_End));
            begin
               if Wire_FCS /= Calc_FCS then
                  Status := Malformed;
                  return;
               end if;
            end;

            Frame.DLCI := RFCOMM_DLCI (DLCI_U);
            Frame.Control := Base_C;
            Frame.CR_Bit := (Addr_B and 16#02#) /= 0;
            Frame.PF_Bit := PF;
            Info_At := Hdr_Len;
            if Credit_Bytes = 1 then
               Frame.Has_Credits := True;
               Frame.Credits := PDU (First + Info_At);
               Info_At := Info_At + 1;
            end if;
            Frame.Info_Len := Natural'Min (Info_Sz, Max_RFCOMM_Info_Bytes);
            for I in 1 .. Frame.Info_Len loop
               Frame.Info (I) := PDU (First + Info_At + (I - 1));
            end loop;
            Status := OK;
         end;
      end;
   end Decode_Frame;

   ---------------------------------------------------------------------------
   --  HFP AT-Command Parser & Battery Telemetry Extractor
   ---------------------------------------------------------------------------
   function Upper_Char (B : Octet) return Character is
      V : constant Natural := Natural (B);
   begin
      if V in Character'Pos ('a') .. Character'Pos ('z') then
         return Character'Val (V - 32);
      elsif V in 32 .. 126 then
         return Character'Val (V);
      else
         return ' ';
      end if;
   end Upper_Char;

   function Contains_CI
     (Buf    : Octet_Array;
      Needle : String) return Natural
   with
      Pre  => Buf'Length <= Max_RFCOMM_Info_Bytes and then Needle'Length in 1 .. 32,
      Post => Contains_CI'Result <= Buf'Length
   is
   begin
      if Needle'Length > Buf'Length then
         return 0;
      end if;
      for Start in 0 .. Buf'Length - Needle'Length loop
         declare
            Matched : Boolean := True;
         begin
            for J in 0 .. Needle'Length - 1 loop
               if Upper_Char (Buf (Buf'First + Start + J)) /= Needle (Needle'First + J) then
                  Matched := False;
                  exit;
               end if;
            end loop;
            if Matched then
               return Start + 1;
            end if;
         end;
      end loop;
      return 0;
   end Contains_CI;

   procedure Read_UInt
     (Buf    : Octet_Array;
      Pos    : in out Natural;
      Value  : out Natural;
      Found  : out Boolean)
   with Pre => Buf'Length <= Max_RFCOMM_Info_Bytes and then Pos <= Buf'Length
   is
      Acc : Natural := 0;
      Any : Boolean := False;
   begin
      while Pos < Buf'Length loop
         pragma Loop_Variant (Increases => Pos);
         declare
            C : constant Octet := Buf (Buf'First + Pos);
         begin
            exit when C /= Character'Pos (' ') and then C /= Character'Pos (',')
              and then C /= Character'Pos ('=');
            Pos := Pos + 1;
         end;
      end loop;
      while Pos < Buf'Length loop
         pragma Loop_Variant (Increases => Pos);
         declare
            C : constant Octet := Buf (Buf'First + Pos);
         begin
            exit when C < Character'Pos ('0') or else C > Character'Pos ('9');
            Any := True;
            if Acc < 10_000 then
               Acc := Acc * 10 + Natural (C - Character'Pos ('0'));
            end if;
            Pos := Pos + 1;
         end;
      end loop;
      Value := Acc;
      Found := Any;
   end Read_UInt;

   procedure Set_Reply (Resp : in out AT_Response; Text : String)
   with Pre => Text'Length <= Max_AT_Reply_Bytes
   is
   begin
      Resp.Has_Reply := True;
      Resp.Reply_Len := Text'Length;
      Resp.Reply_Text := [others => ' '];
      for I in 1 .. Text'Length loop
         Resp.Reply_Text (I) := Text (Text'First + (I - 1));
      end loop;
   end Set_Reply;

   procedure Handle_AT_Payload
     (Payload  : Octet_Array;
      Response : out AT_Response)
   is
      CRLF : constant String := ASCII.CR & ASCII.LF;
      Hit  : Natural;
   begin
      Response := (others => <>);
      if Payload'Length = 0 then
         return;
      end if;

      --  1. Apple / Beats / Bose / Sony / Anker AT+IPHONEACCEV=<n>,<k>,<v>,...
      Hit := Contains_CI (Payload, "AT+IPHONEACCEV=");
      if Hit > 0 then
         declare
            Pos   : Natural := (Hit - 1) + 15;
            Pairs : Natural;
            K, V  : Natural;
            OK_P, OK_K, OK_V : Boolean;
         begin
            if Pos <= Payload'Length then
               Read_UInt (Payload, Pos, Pairs, OK_P);
               if OK_P then
                  for P in 1 .. Natural'Min (Pairs, 8) loop
                     exit when Pos >= Payload'Length;
                     Read_UInt (Payload, Pos, K, OK_K);
                     exit when not OK_K or else Pos >= Payload'Length;
                     Read_UInt (Payload, Pos, V, OK_V);
                     exit when not OK_V;
                     --  Key 1 = Battery level (0..9 => 10%..100%).
                     if K = 1 and then V <= 9 then
                        Response.Battery :=
                          (Known => True, Percent => Battery_Level ((V + 1) * 10));
                     end if;
                  end loop;
               end if;
            end if;
         end;
         Set_Reply (Response, CRLF & "OK" & CRLF);
         return;
      end if;

      --  2. Bluetooth HFP 1.7 HF Indicator: AT+BIEV=2,<0..100>
      Hit := Contains_CI (Payload, "AT+BIEV=");
      if Hit > 0 then
         declare
            Pos : Natural := (Hit - 1) + 8;
            Ind, Val : Natural;
            OK1, OK2 : Boolean;
         begin
            if Pos <= Payload'Length then
               Read_UInt (Payload, Pos, Ind, OK1);
               if OK1 and then Ind = 2 and then Pos <= Payload'Length then
                  Read_UInt (Payload, Pos, Val, OK2);
                  if OK2 and then Val <= 100 then
                     Response.Battery := (Known => True, Percent => Battery_Level (Val));
                  end if;
               end if;
            end if;
         end;
         Set_Reply (Response, CRLF & "OK" & CRLF);
         return;
      end if;

      --  3. Plantronics / Jabra / Android: AT+XEVENT=BATTERY,<level>,<num_levels>,...
      Hit := Contains_CI (Payload, "AT+XEVENT=BATTERY,");
      if Hit > 0 then
         declare
            Pos : Natural := (Hit - 1) + 18;
            Lvl, Max_L : Natural;
            OK1, OK2 : Boolean;
         begin
            if Pos <= Payload'Length then
               Read_UInt (Payload, Pos, Lvl, OK1);
               if OK1 and then Pos <= Payload'Length then
                  Read_UInt (Payload, Pos, Max_L, OK2);
                  if OK2 and then Max_L > 0 and then Max_L <= 100 and then Lvl <= Max_L then
                     Response.Battery :=
                       (Known   => True,
                        Percent => Battery_Level (Natural'Min (100, (Lvl * 100) / Max_L)));
                  end if;
               end if;
            end if;
         end;
         Set_Reply (Response, CRLF & "OK" & CRLF);
         return;
      end if;

      --  4. Apple Accessory Feature Negotiation: AT+XAPL=... -> +XAPL=iPhone,7
      if Contains_CI (Payload, "AT+XAPL=") > 0 then
         Response.Apple_Acc_Req := True;
         Set_Reply (Response, CRLF & "+XAPL=iPhone,7" & CRLF & CRLF & "OK" & CRLF);
         return;
      end if;

      --  5. Standard HFP Service Level Connection (SLC) handshake
      if Contains_CI (Payload, "AT+BRSF=") > 0 then
         --  Bit 10 (1024): HF Indicators supported (unlocks AT+BIEV=2,<pct>).
         Set_Reply (Response, CRLF & "+BRSF: 1024" & CRLF & CRLF & "OK" & CRLF);
      elsif Contains_CI (Payload, "AT+CIND=?") > 0 then
         Set_Reply
           (Response,
            CRLF & "+CIND: (""service"",(0,1)),(""call"",(0,1)),(""callsetup"",(0-3)),(""battchg"",(0-5))"
            & CRLF & CRLF & "OK" & CRLF);
      elsif Contains_CI (Payload, "AT+CIND?") > 0 then
         Set_Reply (Response, CRLF & "+CIND: 1,0,0,5" & CRLF & CRLF & "OK" & CRLF);
      elsif Contains_CI (Payload, "AT+BIND=?") > 0 then
         Set_Reply (Response, CRLF & "+BIND: (1,2)" & CRLF & CRLF & "OK" & CRLF);
      elsif Contains_CI (Payload, "AT+BIND?") > 0 then
         Set_Reply (Response, CRLF & "+BIND: 2,1" & CRLF & CRLF & "OK" & CRLF);
      elsif Contains_CI (Payload, "AT") > 0 then
         Set_Reply (Response, CRLF & "OK" & CRLF);
      end if;
   end Handle_AT_Payload;

end CuBit.Bluetooth_HFP;
