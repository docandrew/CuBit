------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;

package body CuSSH_Tmux_CC is

   procedure Free_Line is new Ada.Unchecked_Deallocation (Line_Buf, Line_Buf_Access);
   procedure Free_Out  is new Ada.Unchecked_Deallocation (Out_Buf, Out_Buf_Access);

   procedure Initialize (P : in out Parser) is
   begin
      if P.Line = null then
         P.Line := new String'(1 .. Max_Line_Bytes => ' ');
      end if;
      if P.Output = null then
         P.Output := new Byte_Seq'(0 .. Max_Output_Bytes - 1 => 0);
      end if;
      P.Active := True;
      P.In_Block := False;
      P.Line_Len := 0;
   end Initialize;

   procedure Reset (P : in out Parser) is
   begin
      P.In_Block := False;
      P.Line_Len := 0;
   end Reset;

   procedure Shutdown (P : in out Parser) is
   begin
      if P.Line /= null then
         Free_Line (P.Line);
      end if;
      if P.Output /= null then
         Free_Out (P.Output);
      end if;
      P.Active := False;
      P.Line_Len := 0;
   end Shutdown;

   function Starts_With (S : String; Prefix : String) return Boolean is
   begin
      return S'Length >= Prefix'Length
        and then S (S'First .. S'First + Prefix'Length - 1) = Prefix;
   end Starts_With;

   function Parse_ID (S : String; Prefix : Character; Next_Pos : out Positive) return Integer is
      Pos : Positive := S'First;
      Val : Integer := 0;
      Got : Boolean := False;
   begin
      Next_Pos := S'Last + 1;
      if Pos <= S'Last and then S (Pos) = Prefix then
         Pos := Pos + 1;
      else
         return -1;
      end if;
      while Pos <= S'Last and then S (Pos) in '0' .. '9' loop
         if Val < 1_000_000 then
            Val := Val * 10 + (Character'Pos (S (Pos)) - Character'Pos ('0'));
         end if;
         Got := True;
         Pos := Pos + 1;
      end loop;
      Next_Pos := Pos;
      return (if Got then Val else -1);
   end Parse_ID;

   --  tmux -CC escapes bytes < 0x20 and '\' as 3-digit octal \NNN.
   procedure Unescape_Octal
     (Src     : in  String;
      Dst     : out Byte_Seq;
      Out_Len : out N32)
   is
      I : Positive := Src'First;
      O : N32 := 0;
   begin
      Out_Len := 0;
      while I <= Src'Last and then O < Dst'Length loop
         if Src (I) = '\'
           and then I + 3 <= Src'Last
           and then Src (I + 1) in '0' .. '3'
           and then Src (I + 2) in '0' .. '7'
           and then Src (I + 3) in '0' .. '7'
         then
            declare
               D1 : constant Natural := Character'Pos (Src (I + 1)) - Character'Pos ('0');
               D2 : constant Natural := Character'Pos (Src (I + 2)) - Character'Pos ('0');
               D3 : constant Natural := Character'Pos (Src (I + 3)) - Character'Pos ('0');
            begin
               Dst (Dst'First + O) := Byte (D1 * 64 + D2 * 8 + D3);
               O := O + 1;
               I := I + 4;
            end;
         else
            Dst (Dst'First + O) := Byte (Character'Pos (Src (I)));
            O := O + 1;
            I := I + 1;
         end if;
      end loop;
      Out_Len := O;
   end Unescape_Octal;

   procedure Parse_Line (P : in out Parser; Evt : out CC_Event; Ready : out Boolean) is
      Len  : Natural := P.Line_Len;
      Next : Positive;
   begin
      Evt := (others => <>);
      Ready := False;
      --  Strip trailing CR if any
      if Len > 0 and then P.Line (Len) = ASCII.CR then
         Len := Len - 1;
      end if;
      if Len = 0 then
         return;
      end if;

      declare
         DCS_Prefix : constant String := ASCII.ESC & "P1000p";
         Raw_S      : constant String := P.Line (1 .. Len);
         Start_Idx  : constant Positive :=
           (if Starts_With (Raw_S, DCS_Prefix)
            then Raw_S'First + DCS_Prefix'Length
            else Raw_S'First);
         S          : constant String :=
           (if Start_Idx <= Raw_S'Last then Raw_S (Start_Idx .. Raw_S'Last) else "");
      begin
         if S'Length = 0 then
            return;
         end if;

         if S = "__CUSSH_PLAIN__" then
            Evt.Kind := CC_Plain_Fallback;
            Ready := True;
            return;
         end if;

         if Starts_With (S, "%begin ") then
            P.In_Block := True;
            Evt.Kind := CC_Block_Begin;
            Ready := True;
            return;
         elsif Starts_With (S, "%end ") or else Starts_With (S, "%error ") then
            P.In_Block := False;
            Evt.Kind := CC_Block_End;
            Evt.Pane_ID := (if Starts_With (S, "%end ") then 1 else 0);
            Ready := True;
            return;
         elsif P.In_Block then
            declare
               Copy_N : constant Natural := Natural'Min (S'Length, P.Output'Length);
            begin
               for K in 0 .. Copy_N - 1 loop
                  P.Output (N32 (K)) := Byte (Character'Pos (S (S'First + K)));
               end loop;
               Evt.Kind := CC_Block_Line;
               Evt.Output_Len := N32 (Copy_N);
               Ready := True;
            end;
            return;
         end if;

         if Starts_With (S, "%session-changed ") then
            Evt.Kind := CC_Session_Changed;
            Ready := True;

         elsif Starts_With (S, "%output ") then
            --  "%output %<pane_id> <octal-escaped payload>"
            declare
               Rest : constant String := S (S'First + 8 .. S'Last);
               PID  : constant Integer := Parse_ID (Rest, '%', Next);
            begin
               if PID >= 0 then
                  Evt.Kind := CC_Output;
                  Evt.Pane_ID := PID;
                  if Next <= Rest'Last and then Rest (Next) = ' ' then
                     Unescape_Octal
                       (Rest (Next + 1 .. Rest'Last), P.Output.all, Evt.Output_Len);
                  else
                     Evt.Output_Len := 0;
                  end if;
                  Ready := True;
               end if;
            end;

         elsif Starts_With (S, "%window-add ") then
            declare
               WID : constant Integer := Parse_ID (S (S'First + 12 .. S'Last), '@', Next);
            begin
               if WID >= 0 then
                  Evt.Kind := CC_Window_Add;
                  Evt.Window_ID := WID;
                  Ready := True;
               end if;
            end;

         elsif Starts_With (S, "%window-close ")
           or else Starts_With (S, "%unlinked-window-close ")
         then
            declare
               Off : constant Positive :=
                 (if Starts_With (S, "%window-close ") then S'First + 14 else S'First + 23);
               WID : constant Integer := Parse_ID (S (Off .. S'Last), '@', Next);
            begin
               if WID >= 0 then
                  Evt.Kind := CC_Window_Close;
                  Evt.Window_ID := WID;
                  Ready := True;
               end if;
            end;

         elsif Starts_With (S, "%window-renamed ") then
            declare
               Rest : constant String := S (S'First + 16 .. S'Last);
               WID  : constant Integer := Parse_ID (Rest, '@', Next);
            begin
               if WID >= 0 then
                  Evt.Kind := CC_Window_Renamed;
                  Evt.Window_ID := WID;
                  if Next <= Rest'Last and then Rest (Next) = ' ' then
                     declare
                        Nm : constant String := Rest (Next + 1 .. Rest'Last);
                        N  : constant Natural := Natural'Min (Nm'Length, Max_Name_Bytes);
                     begin
                        Evt.Name (1 .. N) := Nm (Nm'First .. Nm'First + N - 1);
                        Evt.Name_Len := N;
                     end;
                  end if;
                  Ready := True;
               end if;
            end;

         elsif Starts_With (S, "%layout-change ") then
            declare
               WID : constant Integer := Parse_ID (S (S'First + 15 .. S'Last), '@', Next);
            begin
               if WID >= 0 then
                  Evt.Kind := CC_Layout_Change;
                  Evt.Window_ID := WID;
                  Ready := True;
               end if;
            end;

         elsif Starts_With (S, "%exit") then
            Evt.Kind := CC_Exit;
            Ready := True;
         end if;
      end;
   end Parse_Line;

   procedure Feed_Byte
     (P     : in out Parser;
      B     : in     Byte;
      Evt   : out    CC_Event;
      Ready : out    Boolean)
   is
   begin
      Evt := (others => <>);
      Ready := False;
      if not P.Active or else P.Line = null or else P.Output = null then
         return;
      end if;

      if B = 10 then  --  LF terminates a control-mode line
         Parse_Line (P, Evt, Ready);
         P.Line_Len := 0;
      elsif P.Line_Len < Max_Line_Bytes then
         P.Line_Len := P.Line_Len + 1;
         P.Line (P.Line_Len) := Character'Val (Natural (B));
      end if;
   end Feed_Byte;

   procedure Append_Str (Buf : in out Byte_Seq; Pos : in out N32; S : String) is
   begin
      for C of S loop
         if Pos < Buf'Length then
            Buf (Buf'First + Pos) := Byte (Character'Pos (C));
            Pos := Pos + 1;
         end if;
      end loop;
   end Append_Str;

   function Trim_Img (N : Natural) return String is
      Img : constant String := Natural'Image (N);
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Trim_Img;

   Hex_Digits : constant array (0 .. 15) of Character := "0123456789abcdef";

   procedure Encode_Send_Keys_Hex
     (Pane_ID : in  Natural;
      Data    : in  Byte_Seq;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      Append_Str (Cmd_Out, Pos, "send-keys -H -t %" & Trim_Img (Pane_ID));
      for B of Data loop
         exit when Pos + 4 >= Cmd_Out'Length;
         Append_Str (Cmd_Out, Pos, " ");
         Cmd_Out (Cmd_Out'First + Pos) :=
           Byte (Character'Pos (Hex_Digits (Natural (Shift_Right (B, 4)))));
         Cmd_Out (Cmd_Out'First + Pos + 1) :=
           Byte (Character'Pos (Hex_Digits (Natural (B and 16#0F#))));
         Pos := Pos + 2;
      end loop;
      Append_Str (Cmd_Out, Pos, "" & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_Send_Keys_Hex;

   procedure Encode_New_Window
     (CWD     : in  String;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      if CWD'Length > 0 then
         Append_Str (Cmd_Out, Pos, "new-window -c '" & CWD & "'" & ASCII.LF);
      else
         Append_Str (Cmd_Out, Pos, "new-window" & ASCII.LF);
      end if;
      Cmd_Len := Pos;
   end Encode_New_Window;

   procedure Encode_Split_Pane
     (Pane_ID    : in  Natural;
      Horizontal : in  Boolean;
      CWD        : in  String;
      Cmd_Out    : out Byte_Seq;
      Cmd_Len    : out N32)
   is
      Pos  : N32 := 0;
      Flag : constant String := (if Horizontal then "-h" else "-v");
   begin
      Cmd_Out := [others => 0];
      Append_Str (Cmd_Out, Pos, "split-window " & Flag & " -t %" & Trim_Img (Pane_ID));
      if CWD'Length > 0 then
         Append_Str (Cmd_Out, Pos, " -c '" & CWD & "'");
      end if;
      Append_Str (Cmd_Out, Pos, "" & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_Split_Pane;

   procedure Encode_Resize_Client
     (Cols    : in  Positive;
      Rows    : in  Positive;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      Append_Str
        (Cmd_Out, Pos,
         "refresh-client -C " & Trim_Img (Cols) & "," & Trim_Img (Rows) & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_Resize_Client;

   procedure Encode_Kill_Pane
     (Pane_ID : in  Natural;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      Append_Str (Cmd_Out, Pos, "kill-pane -t %" & Trim_Img (Pane_ID) & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_Kill_Pane;

   procedure Encode_Detach
     (Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      Append_Str (Cmd_Out, Pos, "detach-client" & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_Detach;

   procedure Encode_List_Panes
     (Tag     : in  String;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      Append_Str
        (Cmd_Out, Pos,
         "list-panes -F '" & Tag & " #{pane_id} #{pane_active} #{pane_current_path}'" & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_List_Panes;

   procedure Encode_Capture_Pane
     (Tag     : in  String;
      Pane_ID : in  Natural;
      Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      Append_Str
        (Cmd_Out, Pos,
         "display-message -p '" & Tag & "' ; capture-pane -p -e -J -t %"
         & Trim_Img (Pane_ID) & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_Capture_Pane;

   procedure Encode_Enable_Passthrough
     (Cmd_Out : out Byte_Seq;
      Cmd_Len : out N32)
   is
      Pos : N32 := 0;
   begin
      Cmd_Out := [others => 0];
      Append_Str (Cmd_Out, Pos, "set-option -g allow-passthrough on" & ASCII.LF);
      Cmd_Len := Pos;
   end Encode_Enable_Passthrough;

end CuSSH_Tmux_CC;
