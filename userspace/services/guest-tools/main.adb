------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Userspace VM guest tools daemon (guest-tools.svc).
--
--  @description
--  Connects to virtio-serial.drv via devmgr discovery and drives two
--  independent channels:
--    1. com.redhat.spice.0 (SPICE / QEMU VDAgent):
--       - Defaults to Host_To_Guest clipboard (configurable via config key
--         "guest.clipboard-mode": "disabled" | "host-to-guest" | "bidirectional").
--       - Host->Guest pushes ordinary UTF-8 text into Desktop_Clipboard; guest
--         apps still require a live Ctrl+V gesture to paste it.
--       - Guest->Host (Bidirectional only) polls Desktop_Clipboard, which
--         strictly refuses Sensitive entries, Owner_Rank > 0 entries, and
--         host-originated entries.
--    2. org.qemu.guest_agent.0 (QEMU Guest Agent):
--       - Strictly allowlisted safe lifecycle commands via SPARK-verified
--         CuBit.QGA_Protocol (sync, ping, info, osinfo, set-time, shutdown).
--       - Never implements guest-exec or guest-file-*.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements; use System.Storage_Elements;

with CuBit.Config_Protocol;
with CuBit.Foundation;
with CuBit.Foundation.Lifecycle;
with CuBit.Foundation.Runtime;
with CuBit.Foundation.Service;
with CuBit.Guest_Clipboard_Protocol;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Services;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Power_Requests;
with CuBit.QGA_Protocol;
with CuBit.String;
with CuBit.VDAgent_Codec;
with CuBit.Virtio_Serial_Protocol;
with Startup;

procedure main is
   use ASCII;
   package F    renames CuBit.Foundation;
   package LC   renames CuBit.Foundation.Lifecycle;
   package RT   renames CuBit.Foundation.Runtime;
   package VSP  renames CuBit.Virtio_Serial_Protocol;
   package VD   renames CuBit.VDAgent_Codec;
   package QGA  renames CuBit.QGA_Protocol;
   package GCP  renames CuBit.Guest_Clipboard_Protocol;
   package CFG  renames CuBit.Config_Protocol;
   package PWR  renames CuBit.Power_Requests;
   package ML   renames CuBit.Memory_Loans;
   package HIPC renames CuBit.Handles.IPC;

   use type F.Milliseconds;
   use type VD.Codec_Status, VD.Msg_Kind, VD.Cap_Bits, VD.Selection_ID, VD.Clipboard_Type;
   use type QGA.QGA_Command, QGA.Shutdown_Mode;
   use type GCP.Clipboard_Mode;

   Config_Reply_OK : constant Unsigned_32 := 16#F000#;
   Poll_Interval   : constant F.Milliseconds := 25;

   Serial_EP    : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint;
   Serial_Loan  : ML.Buffer := ML.Empty_Buffer;
   Clip_Loan    : ML.Buffer := ML.Empty_Buffer;
   Config_Loan  : ML.Buffer := ML.Empty_Buffer;
   Loans_OK     : Boolean := False;

   --  Discovered VirtIO-Serial ports.
   Have_VD   : Boolean := False;
   VD_Port   : VSP.Port_ID := 0;
   VD_Open   : Boolean := False;

   Have_QGA  : Boolean := False;
   QGA_Port  : VSP.Port_ID := 0;
   QGA_Open  : Boolean := False;

   --  Clipboard policy mode (reloaded periodically from config.svc).
   Clip_Mode        : GCP.Clipboard_Mode := GCP.Host_To_Guest;
   Last_Mode_Check  : F.Milliseconds := 0;
   Last_Guest_Poll  : F.Milliseconds := 0;
   Next_Poll_Ms     : F.Milliseconds := 0;

   --  VDAgent protocol state.
   VD_Use_Selection : Boolean := False;
   VD_Caps_Sent     : Boolean := False;
   Last_Guest_Entry : Unsigned_64 := 0;
   Cached_Text      : VD.Byte_Array (0 .. GCP.Max_Text_Bytes - 1) := [others => 0];
   Cached_Len       : Natural range 0 .. GCP.Max_Text_Bytes := 0;

   --  VDAgent RX stream reassembly buffers.
   Raw_Stream : VD.Byte_Array (0 .. 32_767) := [others => 0];
   Raw_Len    : Natural range 0 .. 32_768 := 0;
   Msg_Buf    : VD.Byte_Array (0 .. VD.Max_Message_Bytes + VD.Msg_Header_Bytes - 1) := [others => 0];
   Msg_Fill   : Natural := 0;
   Msg_Need   : Natural := 0;
   In_Msg     : Boolean := False;

   --  QGA RX line buffer.
   QGA_Line     : String (1 .. QGA.Max_Line_Bytes) := [others => ' '];
   QGA_Line_Len : Natural range 0 .. QGA.Max_Line_Bytes := 0;
   Power_Req_ID : Unsigned_64 := 1;

   ---------------------------------------------------------------------------
   --  Helpers: devmgr discovery & virtio-serial I/O
   ---------------------------------------------------------------------------
   procedure Discover_Serial is
      Msg : Message := NULL_MESSAGE;
      Res : HIPC.Call_Result;
      Acc : HIPC.Accepted_Endpoint;
   begin
      if not Startup.Devmgr.Present then
         return;
      end if;
      Msg.tag := (label => VSP.Op_Devmgr_Get_Virtio_Serial, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Res := HIPC.Call_With
        (Target   => Startup.Devmgr.Value,
         Msg      => Msg,
         Deadline => Deadline_After (2_000),
         Handles  => [],
         Capacity => 1);
      if Res.Answered and then Msg.tag.label = VSP.Reply_OK
        and then Msg.tag.length >= 1 and then Msg.words (0) = 1
        and then Res.Received.Count > 0
      then
         Acc := HIPC.Accept_Endpoint (HIPC.Carried_At (Res.Received, 1));
         if Acc.OK then
            Serial_EP := Acc.Value;
         end if;
      end if;
   end Discover_Serial;

   procedure Open_Named_Port
     (Name      : String;
      Port      : out VSP.Port_ID;
      Host_Open : out Boolean;
      Found     : out Boolean)
   is
      Req : constant Message :=
        (tag => (label => VSP.Op_Open_Port, length => 1, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => Unsigned_64 (Name'Length), others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      Port := 0;
      Host_Open := False;
      Found := False;
      if not CuBit.Handles.Valid (Serial_EP) or else Name'Length > VSP.Max_Port_Name then
         return;
      end if;
      declare
         Dst : String (1 .. Name'Length) with Import, Address => Serial_Loan.Base;
      begin
         Dst := Name;
      end;
      ML.Call_Lending (Serial_EP, Serial_Loan, False, Req, Rep, OK, Deadline_After (2_000));
      if OK and then Rep.tag.label = VSP.Reply_OK and then Rep.tag.length >= 2
        and then Rep.words (0) < VSP.Max_Ports
      then
         Port := VSP.Port_ID (Rep.words (0));
         Host_Open := Rep.words (1) /= 0;
         Found := True;
      end if;
   end Open_Named_Port;

   procedure Write_Port_Bytes (Port : VSP.Port_ID; Data : System.Address; Len : Natural) is
      Pos    : Natural := 0;
      Chunk  : Natural;
      Copied : System.Address;
      pragma Unreferenced (Copied);
   begin
      while Pos < Len loop
         Chunk := Natural'Min (Len - Pos, VSP.Max_Transfer_Bytes);
         Copied := CuBit.String.memcpy
           (Serial_Loan.Base, Data + Storage_Offset (Pos), Storage_Count (Chunk));
         declare
            Req : constant Message :=
              (tag => (label => VSP.Op_Write_Port, length => 2,
                       protocol => 0, ipc => <>, reserved => 0),
               authorityTag => 0,
               words => [0 => Unsigned_64 (Port), 1 => Unsigned_64 (Chunk), others => 0],
               senderDomain => <>);
            Rep : Message;
            OK  : Boolean;
         begin
            ML.Call_Lending (Serial_EP, Serial_Loan, False, Req, Rep, OK, Deadline_After (2_000));
            exit when not OK or else Rep.tag.label /= VSP.Reply_OK;
         end;
         Pos := Pos + Chunk;
      end loop;
   end Write_Port_Bytes;

   procedure Read_Port_Bytes
     (Port      : VSP.Port_ID;
      Dst       : System.Address;
      Max_Bytes : Natural;
      Got       : out Natural;
      Host_Open : out Boolean)
   is
      Ask    : constant Natural := Natural'Min (Max_Bytes, VSP.Max_Transfer_Bytes);
      Req    : constant Message :=
        (tag => (label => VSP.Op_Read_Port, length => 2,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Port), 1 => Unsigned_64 (Ask), others => 0],
         senderDomain => <>);
      Rep    : Message;
      OK     : Boolean;
      Copied : System.Address;
      pragma Unreferenced (Copied);
   begin
      Got := 0;
      Host_Open := False;
      if Ask = 0 then
         return;
      end if;
      ML.Call_Lending (Serial_EP, Serial_Loan, True, Req, Rep, OK, Deadline_After (2_000));
      if OK and then Rep.tag.label = VSP.Reply_OK and then Rep.tag.length >= 2 then
         Got := Natural (Unsigned_64'Min (Rep.words (0), Unsigned_64 (Ask)));
         Host_Open := Rep.words (1) /= 0;
         if Got > 0 then
            Copied := CuBit.String.memcpy (Dst, Serial_Loan.Base, Storage_Count (Got));
         end if;
      end if;
   end Read_Port_Bytes;

   ---------------------------------------------------------------------------
   --  Config lookup for guest.clipboard-mode
   ---------------------------------------------------------------------------
   procedure Refresh_Clipboard_Mode is
      Key : constant String := GCP.Setting_Key;
      Req : constant Message :=
        (tag => (label => CFG.Operation'Enum_Rep (CFG.Get_Value), length => 4,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => 0, 1 => 0, 2 => Unsigned_64 (Key'Length), 3 => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      declare
         Dst : String (1 .. Key'Length) with Import, Address => Config_Loan.Base;
      begin
         Dst := Key;
      end;
      ML.Call_Lending
        (CuBit.Handles.Services.Config.Handle (Startup.Config),
         Config_Loan, True, Req, Rep, OK, Deadline_After (1_000));
      if OK and then Rep.tag.label = Config_Reply_OK and then Rep.tag.length >= 1
        and then Rep.words (0) in 1 .. 64
      then
         declare
            Vlen : constant Natural := Natural (Rep.words (0));
            Val  : String (1 .. Vlen) with Import, Address => Config_Loan.Base;
            New_Mode : constant GCP.Clipboard_Mode := GCP.Parse_Mode (Val);
         begin
            if New_Mode /= Clip_Mode then
               Clip_Mode := New_Mode;
               debugPrint ("guest-tools: clipboard mode -> " & GCP.Mode_Text (Clip_Mode) & LF);
            end if;
         end;
      end if;
   end Refresh_Clipboard_Mode;

   ---------------------------------------------------------------------------
   --  VDAgent chunked TX & RX protocol engine
   ---------------------------------------------------------------------------
   procedure Send_VDAgent_Message (Msg : VD.Byte_Array; Len : Natural) is
      Pos   : Natural := 0;
      Chunk : Natural;
      Frame : VD.Byte_Array (0 .. VD.Chunk_Header_Bytes + VD.Max_Chunk_Payload - 1);
      St    : VD.Codec_Status;
   begin
      if not Have_VD or else not VD_Open or else Len = 0 then
         return;
      end if;
      while Pos < Len loop
         Chunk := Natural'Min (Len - Pos, VD.Max_Chunk_Payload);
         VD.Encode_Chunk_Header (Frame, 0, VD.VDP_Client_Port, Unsigned_32 (Chunk), St);
         exit when St /= VD.OK;
         for I in 0 .. Chunk - 1 loop
            Frame (VD.Chunk_Header_Bytes + I) := Msg (Pos + I);
         end loop;
         Write_Port_Bytes (VD_Port, Frame (0)'Address, VD.Chunk_Header_Bytes + Chunk);
         Pos := Pos + Chunk;
      end loop;
   end Send_VDAgent_Message;

   procedure Send_Announce_Caps (Request : Boolean) is
      Out_Buf : VD.Byte_Array (0 .. 63);
      W       : Natural;
      St      : VD.Codec_Status;
      Caps    : constant VD.Cap_Bits :=
        VD.Cap_Clipboard_By_Demand or VD.Cap_Clipboard_Selection;
   begin
      VD.Encode_Announce_Caps (Out_Buf, Request, Caps, W, St);
      if St = VD.OK then
         Send_VDAgent_Message (Out_Buf, W);
      end if;
   end Send_Announce_Caps;

   procedure Push_Host_Text_To_Desktop (Text : VD.Byte_Array; Start, Len : Natural) is
      Eff_Len : Natural := Len;
   begin
      if not Startup.Desktop.Present or else Eff_Len = 0 then
         return;
      end if;
      --  Strip trailing NUL terminator if host included one.
      while Eff_Len > 0 and then Text (Start + Eff_Len - 1) = 0 loop
         Eff_Len := Eff_Len - 1;
      end loop;
      if Eff_Len = 0 then
         return;
      end if;
      Eff_Len := Natural'Min (Eff_Len, GCP.Max_Text_Bytes);
      declare
         Dst : array (0 .. Eff_Len - 1) of Unsigned_8 with Import, Address => Clip_Loan.Base;
         Req : constant Message :=
           (tag => (label => GCP.Op_Host_Push_Text, length => 1,
                    protocol => 0, ipc => <>, reserved => 0),
            authorityTag => 0, words => [0 => Unsigned_64 (Eff_Len), others => 0],
            senderDomain => <>);
         Rep : Message;
         OK  : Boolean;
      begin
         for I in 0 .. Eff_Len - 1 loop
            Dst (I) := Text (Start + I);
         end loop;
         ML.Call_Lending
           (Startup.Desktop.Value, Clip_Loan, False, Req, Rep, OK, Deadline_After (1_000));
      end;
   end Push_Host_Text_To_Desktop;

   procedure Handle_VDAgent_Message is
      Hdr     : VD.Msg_Header;
      St      : VD.Codec_Status;
      Body_Sz : Natural;
   begin
      VD.Decode_Msg_Header (Msg_Buf, 0, Msg_Fill, Hdr, St);
      if St /= VD.OK then
         return;
      end if;
      Body_Sz := Natural (Hdr.Size);
      if Body_Sz > Msg_Fill - VD.Msg_Header_Bytes then
         return;
      end if;

      declare
         Body_Slice : VD.Byte_Array (0 .. Natural'Max (Body_Sz, 1) - 1) := [others => 0];
      begin
         for I in 0 .. Body_Sz - 1 loop
            Body_Slice (I) := Msg_Buf (VD.Msg_Header_Bytes + I);
         end loop;

         case Hdr.Kind is
            when VD.Msg_Announce_Capabilities =>
               declare
                  Req_Flag : Boolean;
                  Caps     : VD.Cap_Bits;
               begin
                  VD.Decode_Announce_Caps (Body_Slice, Body_Sz, Req_Flag, Caps, St);
                  if St = VD.OK then
                     VD_Use_Selection := (Caps and VD.Cap_Clipboard_Selection) /= 0;
                     if Req_Flag then
                        Send_Announce_Caps (Request => False);
                     end if;
                  end if;
               end;

            when VD.Msg_Clipboard_Grab =>
               if Clip_Mode in GCP.Host_To_Guest | GCP.Bidirectional then
                  declare
                     Sel      : VD.Selection_ID;
                     Has_UTF8 : Boolean;
                     Req_Buf  : VD.Byte_Array (0 .. 63);
                     W        : Natural;
                  begin
                     VD.Decode_Clipboard_Grab (Body_Slice, Body_Sz, VD_Use_Selection, Sel, Has_UTF8, St);
                     if St = VD.OK and then Sel = VD.Selection_Clipboard and then Has_UTF8 then
                        VD.Encode_Clipboard_Request
                          (Req_Buf, VD_Use_Selection, VD.Selection_Clipboard, VD.Clip_UTF8_Text, W, St);
                        if St = VD.OK then
                           Send_VDAgent_Message (Req_Buf, W);
                        end if;
                     end if;
                  end;
               end if;

            when VD.Msg_Clipboard =>
               if Clip_Mode in GCP.Host_To_Guest | GCP.Bidirectional then
                  declare
                     Sel   : VD.Selection_ID;
                     CType : VD.Clipboard_Type;
                     D_Off : Natural;
                     D_Len : Natural;
                  begin
                     VD.Decode_Clipboard_Data
                       (Body_Slice, Body_Sz, VD_Use_Selection, Sel, CType, D_Off, D_Len, St);
                     if St = VD.OK and then Sel = VD.Selection_Clipboard
                       and then CType = VD.Clip_UTF8_Text and then D_Len > 0
                     then
                        Push_Host_Text_To_Desktop (Body_Slice, D_Off, D_Len);
                     end if;
                  end;
               end if;

            when VD.Msg_Clipboard_Request =>
               if Clip_Mode = GCP.Bidirectional then
                  declare
                     Sel   : VD.Selection_ID;
                     CType : VD.Clipboard_Type;
                     Out_B : VD.Byte_Array (0 .. VD.Max_Message_Bytes + VD.Msg_Header_Bytes - 1);
                     W     : Natural;
                  begin
                     VD.Decode_Clipboard_Request
                       (Body_Slice, Body_Sz, VD_Use_Selection, Sel, CType, St);
                     if St = VD.OK and then Sel = VD.Selection_Clipboard then
                        if CType = VD.Clip_UTF8_Text and then Cached_Len > 0 then
                           VD.Encode_Clipboard_Data
                             (Out_B, VD_Use_Selection, VD.Selection_Clipboard,
                              VD.Clip_UTF8_Text, Cached_Text (0 .. Cached_Len - 1), W, St);
                        else
                           declare
                              Empty : constant VD.Byte_Array (0 .. -1) := [];
                           begin
                              VD.Encode_Clipboard_Data
                                (Out_B, VD_Use_Selection, VD.Selection_Clipboard,
                                 VD.Clip_None, Empty, W, St);
                           end;
                        end if;
                        if St = VD.OK then
                           Send_VDAgent_Message (Out_B, W);
                        end if;
                     end if;
                  end;
               end if;

            when VD.Msg_Clipboard_Release | VD.Msg_Monitors_Config | VD.Msg_Reply | VD.Msg_Unknown =>
               null;
         end case;
      end;
   end Handle_VDAgent_Message;

   procedure Feed_VDAgent_Chunk (Chunk : VD.Byte_Array; Start, Len : Natural) is
      Pos  : Natural := 0;
      Take : Natural;
      Hdr  : VD.Msg_Header;
      St   : VD.Codec_Status;
   begin
      while Pos < Len loop
         if not In_Msg then
            Take := Natural'Min (Len - Pos, VD.Msg_Header_Bytes - Msg_Fill);
            for I in 0 .. Take - 1 loop
               Msg_Buf (Msg_Fill + I) := Chunk (Start + Pos + I);
            end loop;
            Msg_Fill := Msg_Fill + Take;
            Pos := Pos + Take;
            if Msg_Fill = VD.Msg_Header_Bytes then
               VD.Decode_Msg_Header (Msg_Buf, 0, Msg_Fill, Hdr, St);
               if St /= VD.OK then
                  Msg_Fill := 0;
                  In_Msg := False;
                  return;
               end if;
               Msg_Need := VD.Msg_Header_Bytes + Natural (Hdr.Size);
               In_Msg := True;
               if Msg_Fill = Msg_Need then
                  Handle_VDAgent_Message;
                  Msg_Fill := 0;
                  Msg_Need := 0;
                  In_Msg := False;
               end if;
            end if;
         else
            Take := Natural'Min (Len - Pos, Msg_Need - Msg_Fill);
            for I in 0 .. Take - 1 loop
               Msg_Buf (Msg_Fill + I) := Chunk (Start + Pos + I);
            end loop;
            Msg_Fill := Msg_Fill + Take;
            Pos := Pos + Take;
            if Msg_Fill = Msg_Need then
               Handle_VDAgent_Message;
               Msg_Fill := 0;
               Msg_Need := 0;
               In_Msg := False;
            end if;
         end if;
      end loop;
   end Feed_VDAgent_Chunk;

   procedure Pump_VDAgent is
      Old_Len   : constant Natural := Raw_Len;
      Got       : Natural := 0;
      Now_Open  : Boolean := VD_Open;
      Space     : constant Natural := Raw_Stream'Length - Old_Len;
      Pos       : Natural := 0;
      CH        : VD.Chunk_Header;
      St        : VD.Codec_Status;
   begin
      if not Have_VD then
         return;
      end if;
      if Space > 0 then
         Read_Port_Bytes (VD_Port, Raw_Stream (Old_Len)'Address, Space, Got, Now_Open);
      end if;

      if Now_Open and then not VD_Open then
         VD_Open := True;
         VD_Caps_Sent := False;
         Msg_Fill := 0;
         In_Msg := False;
         --  Preserve any bytes already delivered by the host on connect.
         if Old_Len > 0 and then Got > 0 then
            for I in 0 .. Got - 1 loop
               Raw_Stream (I) := Raw_Stream (Old_Len + I);
            end loop;
         end if;
         Raw_Len := Got;
         debugPrint ("guest-tools: VDAgent host connected" & LF);
      elsif not Now_Open and then VD_Open then
         VD_Open := False;
         VD_Caps_Sent := False;
         Raw_Len := 0;
         Msg_Fill := 0;
         In_Msg := False;
         debugPrint ("guest-tools: VDAgent host disconnected" & LF);
      elsif Now_Open then
         Raw_Len := Old_Len + Got;
      else
         Raw_Len := 0;
      end if;

      if VD_Open and then not VD_Caps_Sent then
         Send_Announce_Caps (Request => True);
         VD_Caps_Sent := True;
      end if;

      while Raw_Len - Pos >= VD.Chunk_Header_Bytes loop
         VD.Decode_Chunk_Header (Raw_Stream, Pos, Raw_Len, CH, St);
         if St /= VD.OK then
            Raw_Len := 0;
            return;
         end if;
         exit when Raw_Len - Pos < VD.Chunk_Header_Bytes + Natural (CH.Size);
         if CH.Size > 0 then
            Feed_VDAgent_Chunk (Raw_Stream, Pos + VD.Chunk_Header_Bytes, Natural (CH.Size));
         end if;
         Pos := Pos + VD.Chunk_Header_Bytes + Natural (CH.Size);
      end loop;

      if Pos > 0 then
         declare
            Rem_N : constant Natural := Raw_Len - Pos;
         begin
            for I in 0 .. Rem_N - 1 loop
               Raw_Stream (I) := Raw_Stream (Pos + I);
            end loop;
            Raw_Len := Rem_N;
         end;
      end if;
   end Pump_VDAgent;

   procedure Poll_Guest_Clipboard is
      Req : constant Message :=
        (tag => (label => GCP.Op_Host_Poll_Guest, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0, words => [0 => Last_Guest_Entry, others => 0],
         senderDomain => <>);
      Rep : Message;
      OK  : Boolean;
   begin
      if Clip_Mode /= GCP.Bidirectional or else not Have_VD or else not VD_Open
        or else not Startup.Desktop.Present
      then
         return;
      end if;
      ML.Call_Lending
        (Startup.Desktop.Value, Clip_Loan, True, Req, Rep, OK, Deadline_After (500));
      if OK and then Rep.tag.label = GCP.Reply_OK and then Rep.tag.length >= 2
        and then Rep.words (1) in 1 .. GCP.Max_Text_Bytes
      then
         declare
            Tlen : constant Natural := Natural (Rep.words (1));
            Src  : array (0 .. Tlen - 1) of Unsigned_8 with Import, Address => Clip_Loan.Base;
            Grab : VD.Byte_Array (0 .. 63);
            W    : Natural;
            St   : VD.Codec_Status;
         begin
            for I in 0 .. Tlen - 1 loop
               Cached_Text (I) := Src (I);
            end loop;
            Cached_Len := Tlen;
            Last_Guest_Entry := Rep.words (0);
            VD.Encode_Clipboard_Grab
              (Grab, VD_Use_Selection, VD.Selection_Clipboard, VD.Clip_UTF8_Text, W, St);
            if St = VD.OK then
               Send_VDAgent_Message (Grab, W);
            end if;
         end;
      end if;
   end Poll_Guest_Clipboard;

   ---------------------------------------------------------------------------
   --  QEMU Guest Agent (org.qemu.guest_agent.0) allowlisted handler
   ---------------------------------------------------------------------------
   procedure Dispatch_QGA_Shutdown (Mode : QGA.Shutdown_Mode) is
      Act : constant PWR.Action :=
        (if Mode = QGA.Mode_Reboot then PWR.Restart else PWR.Power_Off);
      Msg : Message :=
        (tag => (label => PWR.Request_Label, length => PWR.Request_Words,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [PWR.Request_Word => Power_Req_ID,
                   PWR.Action_Word  => PWR.Action'Enum_Rep (Act),
                   others           => 0],
         senderDomain => <>);
      Ignore : MessageTag;
   begin
      Power_Req_ID := Power_Req_ID + 1;
      if Startup.Power.Present then
         Ignore := capCall (Startup.Power.Value, Msg, Deadline_After (PWR.Answer_Budget_Milliseconds));
      end if;
   end Dispatch_QGA_Shutdown;

   procedure Pump_QGA is
      Tmp      : array (1 .. 1024) of Unsigned_8;
      Got      : Natural := 0;
      Now_Open : Boolean := False;
      Ch       : Character;
      Req      : QGA.Parsed_Request;
      Rep_Buf  : String (1 .. QGA.Max_Reply_Bytes);
      Rep_Len  : Natural;
   begin
      if not Have_QGA then
         return;
      end if;
      Read_Port_Bytes (QGA_Port, Tmp (1)'Address, Tmp'Length, Got, Now_Open);
      QGA_Open := Now_Open;
      for I in 1 .. Got loop
         Ch := Character'Val (Tmp (I));
         if Ch = QGA.Sync_Sentinel then
            QGA_Line_Len := 0;
         elsif Ch = LF then
            if QGA_Line_Len > 0 then
               QGA.Parse_Line (QGA_Line (1 .. QGA_Line_Len), Req);
               QGA.Format_Reply (Req, Rep_Buf, Rep_Len);
               if Rep_Len > 0 then
                  Write_Port_Bytes (QGA_Port, Rep_Buf (1)'Address, Rep_Len);
               end if;
               if Req.Command = QGA.Cmd_Shutdown then
                  debugPrint ("guest-tools: QGA guest-shutdown requested" & LF);
                  Dispatch_QGA_Shutdown (Req.Shut_Mode);
               end if;
               QGA_Line_Len := 0;
            end if;
         elsif Ch /= CR then
            if QGA_Line_Len < QGA.Max_Line_Bytes then
               QGA_Line_Len := QGA_Line_Len + 1;
               QGA_Line (QGA_Line_Len) := Ch;
            end if;
         end if;
      end loop;
   end Pump_QGA;

   procedure Close_Port (Port : VSP.Port_ID) is
      Msg    : Message :=
        (tag => (label => VSP.Op_Close_Port, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => [0 => Unsigned_64 (Port), others => 0],
         senderDomain => <>);
      Ignore : MessageTag;
      pragma Unreferenced (Ignore);
   begin
      if CuBit.Handles.Valid (Serial_EP) then
         Ignore := capCall (Serial_EP, Msg, Deadline_After (500));
      end if;
   end Close_Port;

   ---------------------------------------------------------------------------
   --  CuBit.Foundation.Service lifecycle callbacks
   ---------------------------------------------------------------------------
   procedure Init_Guest_Tools (OK : out Boolean) is
      OK1, OK2, OK3 : Boolean;
   begin
      OK := False;
      debugPrint ("guest-tools: starting" & LF);

      Discover_Serial;
      if not CuBit.Handles.Valid (Serial_EP) then
         debugPrint ("guest-tools: no virtio-serial device present; exiting cleanly" & LF);
         return;
      end if;

      ML.Create_Mapped (VSP.Loan_Pages, Serial_Loan, OK1);
      ML.Create_Mapped (GCP.Loan_Pages, Clip_Loan, OK2);
      ML.Create_Mapped (2, Config_Loan, OK3);
      Loans_OK := OK1 and then OK2 and then OK3;
      if not Loans_OK then
         debugPrint ("guest-tools: memory loan allocation failed" & LF);
         return;
      end if;

      Open_Named_Port (VSP.VDAgent_Port_Name, VD_Port, VD_Open, Have_VD);
      if Have_VD then
         debugPrint ("guest-tools: opened VDAgent port " & VSP.VDAgent_Port_Name & LF);
      end if;
      Open_Named_Port (VSP.QGA_Port_Name, QGA_Port, QGA_Open, Have_QGA);
      if Have_QGA then
         debugPrint ("guest-tools: opened QGA port " & VSP.QGA_Port_Name & LF);
      end if;

      if not Have_VD and then not Have_QGA then
         debugPrint ("guest-tools: no guest-tools virtserial ports found; exiting cleanly" & LF);
         return;
      end if;

      Refresh_Clipboard_Mode;
      Last_Mode_Check := RT.Now_Ms;
      Last_Guest_Poll := Last_Mode_Check;
      Next_Poll_Ms    := Last_Mode_Check;
      debugPrint ("guest-tools: ready (clipboard=" & GCP.Mode_Text (Clip_Mode) & ")" & LF);
      OK := True;
   end Init_Guest_Tools;

   procedure Guest_Tools_Tick
     (Now  : F.Milliseconds;
      Done : in out Boolean)
   is
      pragma Unreferenced (Done);
   begin
      if Now < Next_Poll_Ms then
         return;
      end if;

      if Now >= Last_Mode_Check + 2_000 then
         Refresh_Clipboard_Mode;
         Last_Mode_Check := Now;
      end if;

      Pump_VDAgent;
      Pump_QGA;

      if Now >= Last_Guest_Poll + 200 then
         Poll_Guest_Clipboard;
         Last_Guest_Poll := Now;
      end if;

      if Now <= F.Milliseconds'Last - Poll_Interval then
         Next_Poll_Ms := Now + Poll_Interval;
      else
         Next_Poll_Ms := F.Milliseconds'Last;
      end if;
   end Guest_Tools_Tick;

   function Guest_Tools_Deadline
     (Now : F.Milliseconds) return F.Milliseconds
   is
      pragma Unreferenced (Now);
   begin
      return Next_Poll_Ms;
   end Guest_Tools_Deadline;

   procedure Quiesce_Guest_Tools is
      Ignore_Close : HIPC.Close_Result;
      pragma Unreferenced (Ignore_Close);
   begin
      if Have_VD then
         Close_Port (VD_Port);
         Have_VD := False;
      end if;
      if Have_QGA then
         Close_Port (QGA_Port);
         Have_QGA := False;
      end if;
      if ML.Ready (Serial_Loan) then
         ML.Close (Serial_Loan);
      end if;
      if ML.Ready (Clip_Loan) then
         ML.Close (Clip_Loan);
      end if;
      if ML.Ready (Config_Loan) then
         ML.Close (Config_Loan);
      end if;
      Loans_OK := False;
      if CuBit.Handles.Valid (Serial_EP) then
         Ignore_Close := HIPC.Close (Serial_EP);
         Serial_EP := CuBit.Handles.No_Endpoint;
      end if;
   end Quiesce_Guest_Tools;

   package Guest_Tools_Service is new CuBit.Foundation.Service
     (Service_Role              => F.No_Role,
      Max_Carried_Handles       => 0,
      Route_Console_To_Logstore => True,
      Init                      => Init_Guest_Tools,
      Handle_Request            => LC.Refuse_Unexpected_Request,
      Tick                      => Guest_Tools_Tick,
      Next_Deadline             => Guest_Tools_Deadline,
      Quiesce                   => Quiesce_Guest_Tools);

begin
   Guest_Tools_Service.Run;
end main;
