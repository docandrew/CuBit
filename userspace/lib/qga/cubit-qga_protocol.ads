------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-verified strictly-allowlisted QEMU Guest Agent (QGA) JSON-line
--  protocol parser and reply formatter (org.qemu.guest_agent.0).
--
--  @description
--  Implements ONLY safe VM lifecycle & metadata commands:
--    - guest-sync-delimited (with 0xFF delimiter sentinel)
--    - guest-sync
--    - guest-ping
--    - guest-info
--    - guest-get-osinfo
--    - guest-set-time
--    - guest-shutdown (mode: powerdown | reboot)
--
--  By design, guest-exec and guest-file-* are NEVER parsed or supported:
--  any unknown command returns a clean QMP CommandNotFound error object.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.QGA_Protocol with Pure, SPARK_Mode is

   Max_Line_Bytes  : constant := 2_048;
   Max_Reply_Bytes : constant := 2_048;

   subtype Line_Index  is Positive range 1 .. Max_Line_Bytes;
   subtype Reply_Index is Positive range 1 .. Max_Reply_Bytes;

   Sync_Sentinel : constant Character := Character'Val (16#FF#);

   type QGA_Command is
     (Cmd_Invalid,
      Cmd_Unknown,
      Cmd_Sync_Delimited,
      Cmd_Sync,
      Cmd_Ping,
      Cmd_Info,
      Cmd_Get_OS_Info,
      Cmd_Set_Time,
      Cmd_Shutdown);

   type Shutdown_Mode is (Mode_Powerdown, Mode_Reboot);

   type Parsed_Request is record
      Command   : QGA_Command   := Cmd_Invalid;
      Sync_ID   : Unsigned_64   := 0;
      Time_Ns   : Unsigned_64   := 0;
      Has_Time  : Boolean       := False;
      Shut_Mode : Shutdown_Mode := Mode_Powerdown;
   end record;

   --  Parse one newline-delimited QGA JSON command (stripping any leading 0xFF
   --  sync bytes) using a bounded-depth RFC 8259 structural JSON object parser.
   --  Only recognizes "execute" at top-level object depth 1 and "id"/"time"/
   --  "mode" inside the top-level "arguments" object (depth 2). Rejects
   --  malformed JSON, trailing garbage, duplicate keys, and excessive nesting,
   --  and fails closed to Cmd_Unknown on any non-allowlisted command
   --  (including guest-exec / guest-file-*).
   procedure Parse_Line
     (Line : String;
      Req  : out Parsed_Request)
     with Pre => Line'First = 1 and then Line'Length <= Max_Line_Bytes;

   --  Format the JSON reply line (ending with LF; prepending 0xFF for
   --  Cmd_Sync_Delimited).
   procedure Format_Reply
     (Req     : Parsed_Request;
      Reply   : out String;
      Length  : out Natural)
     with Pre  => Reply'First = 1 and then Reply'Length >= Max_Reply_Bytes,
          Post => Length <= Reply'Length;

end CuBit.QGA_Protocol;
