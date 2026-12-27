pragma Ada_2022;
with Ada.Command_Line;
with Ada.Text_IO; use Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.VDAgent_Codec;
with CuBit.QGA_Protocol;

procedure Guest_Protocol_Tests is
   package VD  renames CuBit.VDAgent_Codec;
   package QGA renames CuBit.QGA_Protocol;

   use type VD.Codec_Status, VD.Msg_Kind, VD.Cap_Bits, VD.Selection_ID, VD.Clipboard_Type,
            VD.Agent_Port, VD.Byte_Array;
   use type QGA.QGA_Command, QGA.Shutdown_Mode;

   Passed, Failed : Natural := 0;

   procedure Check (Cond : Boolean; Name : String) is
   begin
      if Cond then
         Passed := Passed + 1;
      else
         Failed := Failed + 1;
         Put_Line ("FAIL: " & Name);
      end if;
   end Check;

   Buf   : VD.Byte_Array (0 .. 1023) := [others => 0];
   BodyB : VD.Byte_Array (0 .. 511) := [others => 0];
   W     : Natural;
   St    : VD.Codec_Status;
   CH    : VD.Chunk_Header;
   MH    : VD.Msg_Header;
   ReqB  : Boolean;
   Caps  : VD.Cap_Bits;
   Sel   : VD.Selection_ID;
   CT    : VD.Clipboard_Type;
   HasU  : Boolean;
   DS, DL : Natural;

   QReq  : QGA.Parsed_Request;
   QRep  : String (1 .. QGA.Max_Reply_Bytes);
   QRLen : Natural;
begin
   --  VDAgent chunk header round-trip + oversized chunk rejection
   VD.Encode_Chunk_Header (Buf, 0, VD.VDP_Client_Port, 128, St);
   Check (St = VD.OK, "chunk header encode");
   VD.Decode_Chunk_Header (Buf, 0, 8, CH, St);
   Check (St = VD.OK and then CH.Port = VD.VDP_Client_Port and then CH.Size = 128,
          "chunk header decode");
   VD.Encode_Chunk_Header (Buf, 0, VD.VDP_Client_Port, 999_999, St);
   VD.Decode_Chunk_Header (Buf, 0, 8, CH, St);
   Check (St = VD.Bad_Size, "chunk header rejects oversized chunk");

   --  VDAgent ANNOUNCE_CAPABILITIES round-trip
   VD.Encode_Announce_Caps (Buf, True, VD.Cap_Clipboard_By_Demand or VD.Cap_Clipboard_Selection, W, St);
   Check (St = VD.OK and then W = 28, "announce caps encode");
   VD.Decode_Msg_Header (Buf, 0, W, MH, St);
   Check (St = VD.OK and then MH.Kind = VD.Msg_Announce_Capabilities and then MH.Size = 8,
          "announce caps header decode");
   BodyB (0 .. 7) := Buf (20 .. 27);
   VD.Decode_Announce_Caps (BodyB, 8, ReqB, Caps, St);
   Check (St = VD.OK and then ReqB
          and then (Caps and VD.Cap_Clipboard_By_Demand) /= 0
          and then (Caps and VD.Cap_Clipboard_Selection) /= 0,
          "announce caps body decode");

   --  VDAgent CLIPBOARD_GRAB + REQUEST + DATA (with selection prefix)
   VD.Encode_Clipboard_Grab (Buf, True, VD.Selection_Clipboard, VD.Clip_UTF8_Text, W, St);
   Check (St = VD.OK and then W = 28, "grab encode");
   BodyB (0 .. 7) := Buf (20 .. 27);
   VD.Decode_Clipboard_Grab (BodyB, 8, True, Sel, HasU, St);
   Check (St = VD.OK and then Sel = VD.Selection_Clipboard and then HasU, "grab decode");

   declare
      Hello : constant VD.Byte_Array (0 .. 4) := [72, 101, 108, 108, 111];
   begin
      VD.Encode_Clipboard_Data (Buf, True, VD.Selection_Clipboard, VD.Clip_UTF8_Text, Hello, W, St);
      Check (St = VD.OK and then W = 33, "clipboard data encode");
      BodyB (0 .. 12) := Buf (20 .. 32);
      VD.Decode_Clipboard_Data (BodyB, 13, True, Sel, CT, DS, DL, St);
      Check (St = VD.OK and then Sel = VD.Selection_Clipboard
             and then CT = VD.Clip_UTF8_Text and then DS = 8 and then DL = 5
             and then BodyB (DS .. DS + DL - 1) = Hello,
             "clipboard data decode");
   end;

   --  Adversarial fuzz on VDAgent decoders (200 rounds)
   declare
      Seed : Unsigned_32 := 16#CAFE_BABE#;
   begin
      for R in 1 .. 200 loop
         for I in 0 .. 127 loop
            Seed := Seed * 1664525 + 1013904223;
            BodyB (I) := Unsigned_8 (Shift_Right (Seed, 24));
         end loop;
         VD.Decode_Chunk_Header (BodyB, 0, 128, CH, St);
         VD.Decode_Msg_Header (BodyB, 0, 128, MH, St);
         VD.Decode_Clipboard_Grab (BodyB, 128, (R mod 2 = 0), Sel, HasU, St);
         VD.Decode_Clipboard_Data (BodyB, 128, (R mod 2 = 0), Sel, CT, DS, DL, St);
      end loop;
      Check (True, "200 adversarial VDAgent fuzz rounds without exception");
   end;

   --  QGA protocol allowlist & security tests
   QGA.Parse_Line ("{""execute"": ""guest-sync-delimited"", ""arguments"": {""id"": 12345}}", QReq);
   Check (QReq.Command = QGA.Cmd_Sync_Delimited and then QReq.Sync_ID = 12345,
          "qga parse guest-sync-delimited");
   QGA.Format_Reply (QReq, QRep, QRLen);
   Check (QRLen > 10 and then QRep (1) = QGA.Sync_Sentinel
          and then QRep (2 .. QRLen) = "{""return"": 12345}" & ASCII.LF,
          "qga format guest-sync-delimited with 0xFF");

   QGA.Parse_Line ("{""execute"": ""guest-ping""}", QReq);
   Check (QReq.Command = QGA.Cmd_Ping, "qga parse guest-ping");

   QGA.Parse_Line ("{""execute"": ""guest-shutdown"", ""arguments"": {""mode"": ""reboot""}}", QReq);
   Check (QReq.Command = QGA.Cmd_Shutdown and then QReq.Shut_Mode = QGA.Mode_Reboot,
          "qga parse guest-shutdown reboot");

   --  Forbidden commands MUST be rejected with Cmd_Unknown + CommandNotFound!
   QGA.Parse_Line ("{""execute"": ""guest-exec"", ""arguments"": {""path"": ""/bin/sh"", ""arg"": [""-c"", ""id""], ""env"": {""K"": true, ""N"": -3.5e+2, ""Z"": null}}}", QReq);
   Check (QReq.Command = QGA.Cmd_Unknown, "qga rejects guest-exec with nested args");
   QGA.Format_Reply (QReq, QRep, QRLen);
   Check (QRLen > 20 and then QRep (1 .. 9) = "{""error"":", "qga formats CommandNotFound error");

   QGA.Parse_Line ("{""execute"": ""guest-file-open"", ""arguments"": {""path"": ""/etc/shadow""}}", QReq);
   Check (QReq.Command = QGA.Cmd_Unknown, "qga rejects guest-file-open");

   --  Structural RFC 8259 JSON hardening checks
   --  1. Leading 0xFF sync sentinel bytes before JSON object
   QGA.Parse_Line (QGA.Sync_Sentinel & "{""execute"": ""guest-sync-delimited"", ""arguments"": {""id"": 0}}", QReq);
   Check (QReq.Command = QGA.Cmd_Sync_Delimited and then QReq.Sync_ID = 0,
          "qga accepts leading 0xFF and id=0");

   --  2. Unknown field containing smuggled \"execute\":\"guest-ping\" inside a string MUST NOT match
   QGA.Parse_Line ("{""note"": ""\""execute\"": \""guest-ping\""""}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid,
          "qga rejects smuggled execute inside string value");

   --  3. Extra nested metadata field with escaped quotes alongside real execute
   QGA.Parse_Line ("{""meta"": {""s"": ""a\""b\\c\u0041"", ""arr"": [1, 2, true, false, null]}, ""execute"": ""guest-ping""}", QReq);
   Check (QReq.Command = QGA.Cmd_Ping,
          "qga skips valid nested object/array/escaped string before execute");

   --  4. "id" placed at top-level instead of inside "arguments" MUST be rejected
   QGA.Parse_Line ("{""execute"": ""guest-sync"", ""id"": 777}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid,
          "qga rejects top-level id outside arguments object");

   --  5. Trailing garbage after closing '}' MUST be rejected
   QGA.Parse_Line ("{""execute"": ""guest-ping""} trailing", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects trailing garbage");

   --  6. Duplicate "execute" key MUST be rejected
   QGA.Parse_Line ("{""execute"": ""guest-ping"", ""execute"": ""guest-ping""}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects duplicate execute");

   --  7. Non-object root MUST be rejected
   QGA.Parse_Line ("[{""execute"": ""guest-ping""}]", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects JSON array root");

   --  8. Float / leading-zero / overflowing U64 id MUST be rejected
   QGA.Parse_Line ("{""execute"": ""guest-sync"", ""arguments"": {""id"": 12.5}}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects float id");
   QGA.Parse_Line ("{""execute"": ""guest-sync"", ""arguments"": {""id"": 01}}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects leading-zero id");
   QGA.Parse_Line ("{""execute"": ""guest-sync"", ""arguments"": {""id"": 99999999999999999999999}}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects U64 overflow id");

   --  9. Trailing comma and excessive nesting MUST be rejected
   QGA.Parse_Line ("{""execute"": ""guest-ping"",}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects trailing comma");
   QGA.Parse_Line ("{""a"": [[[[[[[[[[[[[[[[[[[1]]]]]]]]]]]]]]]]]]], ""execute"": ""guest-ping""}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects excessive nesting (> 16)");

   --  10. Unknown shutdown mode MUST be rejected; default absent mode -> powerdown
   QGA.Parse_Line ("{""execute"": ""guest-shutdown""}", QReq);
   Check (QReq.Command = QGA.Cmd_Shutdown and then QReq.Shut_Mode = QGA.Mode_Powerdown,
          "qga guest-shutdown defaults to powerdown");
   QGA.Parse_Line ("{""execute"": ""guest-shutdown"", ""arguments"": {""mode"": ""bogus""}}", QReq);
   Check (QReq.Command = QGA.Cmd_Invalid, "qga rejects unknown shutdown mode");

   --  11. Adversarial fuzz on QGA JSON parser (200 rounds)
   declare
      Seed : Unsigned_32 := 16#DEAD_BEEF#;
      Fuzz : String (1 .. 128);
   begin
      for R in 1 .. 200 loop
         for I in Fuzz'Range loop
            Seed := Seed * 1664525 + 1013904223;
            Fuzz (I) := Character'Val (Natural (Shift_Right (Seed, 24)));
         end loop;
         QGA.Parse_Line (Fuzz, QReq);
         QGA.Format_Reply (QReq, QRep, QRLen);
      end loop;
      Check (True, "200 adversarial QGA JSON fuzz rounds without exception");
   end;

   Put_Line ("Guest protocol tests:" & Natural'Image (Passed) & " passed," &
             Natural'Image (Failed) & " failed.");
   if Failed > 0 then
      Ada.Command_Line.Set_Exit_Status (Ada.Command_Line.Failure);
   end if;
end Guest_Protocol_Tests;
