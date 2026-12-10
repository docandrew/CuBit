------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Stock `tmux -CC` Control Mode parser and binary-safe command encoder.
--
--  @description
--  Optional persistence backend for CuSSH: runs unmodified stock `tmux -CC`
--  on a remote Linux host (zero custom server installation required) while
--  rendering every window, tab, and split pane natively in CuBit.UI!
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;

package CuSSH_Tmux_CC is

   Max_Line_Bytes    : constant := 32_768;
   Max_Output_Bytes  : constant := 16_384;
   Max_Name_Bytes    : constant := 128;

   type CC_Event_Kind is
     (CC_None,
      CC_Output,
      CC_Block_Begin,
      CC_Block_Line,
      CC_Block_End,
      CC_Session_Changed,
      CC_Window_Add,
      CC_Window_Close,
      CC_Window_Renamed,
      CC_Layout_Change,
      CC_Plain_Fallback,
      CC_Exit);

   type CC_Event is record
      Kind       : CC_Event_Kind := CC_None;
      Pane_ID    : Integer       := -1;   --  %<n>
      Window_ID  : Integer       := -1;   --  @<n>
      Name       : String (1 .. Max_Name_Bytes) := [others => ' '];
      Name_Len   : Natural range 0 .. Max_Name_Bytes := 0;
      Output_Len : N32           := 0;
   end record;

   subtype Line_Buf is String (1 .. Max_Line_Bytes);
   type Line_Buf_Access is access Line_Buf;
   subtype Out_Buf is Byte_Seq (0 .. Max_Output_Bytes - 1);
   type Out_Buf_Access  is access Out_Buf;

   type Parser is limited record
      Active     : Boolean := False;
      In_Block   : Boolean := False;   --  Inside %begin .. %end response
      Line       : Line_Buf_Access := null;
      Line_Len   : Natural range 0 .. Max_Line_Bytes := 0;
      Output     : Out_Buf_Access  := null;
   end record;

   procedure Initialize (P : in out Parser);
   procedure Reset (P : in out Parser);
   procedure Shutdown (P : in out Parser);

   --  Feed one raw byte from the tmux -CC channel; returns True when a
   --  complete control event has been parsed into Evt (for CC_Output,
   --  decoded bytes live in P.Output (0 .. Evt.Output_Len - 1)).
   procedure Feed_Byte
     (P     : in out Parser;
      B     : in     Byte;
      Evt   : out    CC_Event;
      Ready : out    Boolean);

   --  Command encoders (produce newline-terminated tmux -CC commands).
   --  Send_Keys_Hex encodes raw terminal key bytes using `send-keys -H`
   --  so control chars, ESC sequences, and UTF-8 pass losslessly.
   procedure Encode_Send_Keys_Hex
     (Pane_ID : in  Natural;
      Data    : in  Byte_Seq;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

   procedure Encode_New_Window
     (CWD     : in  String;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

   procedure Encode_Split_Pane
     (Pane_ID    : in  Natural;
      Horizontal : in  Boolean;
      CWD        : in  String;
      Cmd_Out    : out Byte_Seq;
      Cmd_Len    : out N32);

   procedure Encode_Resize_Client
     (Cols    : in  Positive;
      Rows    : in  Positive;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

   procedure Encode_Kill_Pane
     (Pane_ID : in  Natural;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

   procedure Encode_Detach
     (Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

   procedure Encode_List_Panes
     (Tag     : in  String;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

   procedure Encode_Capture_Pane
     (Tag     : in  String;
      Pane_ID : in  Natural;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

   procedure Encode_Enable_Passthrough
     (Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32);

end CuSSH_Tmux_CC;
