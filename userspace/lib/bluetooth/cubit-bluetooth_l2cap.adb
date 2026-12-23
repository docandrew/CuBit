------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Bluetooth_L2CAP with
   SPARK_Mode => On
is
   ---------------------------------------------------------------------------
   --  L2CAP Basic Header
   ---------------------------------------------------------------------------
   procedure Encode_Basic_Header
     (Header  : Basic_Header;
      Out_Buf : out Octet_Array;
      Status  : out Decode_Status)
   is
      Len16 : constant Unsigned_16 := Unsigned_16 (Header.Payload_Length);
      CID16 : constant Unsigned_16 := Unsigned_16 (Header.Channel_ID);
   begin
      Out_Buf := [others => 0];
      Out_Buf (Out_Buf'First)     := LE16_Lo (Len16);
      Out_Buf (Out_Buf'First + 1) := LE16_Hi (Len16);
      Out_Buf (Out_Buf'First + 2) := LE16_Lo (CID16);
      Out_Buf (Out_Buf'First + 3) := LE16_Hi (CID16);
      Status := OK;
   end Encode_Basic_Header;

   procedure Decode_Basic_Header
     (PDU    : Octet_Array;
      Header : out Basic_Header;
      Status : out Decode_Status)
   is
   begin
      Header := (Payload_Length => 0, Channel_ID => CID_Null);
      if PDU'Length < Basic_Header_Bytes then
         Status := Truncated;
         return;
      end if;
      declare
         Len : constant Natural :=
           Natural (Read_LE16 (PDU (PDU'First), PDU (PDU'First + 1)));
         CID : constant L2CAP_CID :=
           L2CAP_CID (Read_LE16 (PDU (PDU'First + 2), PDU (PDU'First + 3)));
      begin
         if Len > Max_L2CAP_PDU_Bytes then
            Status := Unsupported;
            return;
         end if;
         if PDU'Length - Basic_Header_Bytes < Len then
            Status := Truncated;
            return;
         end if;
         Header := (Payload_Length => Len, Channel_ID => CID);
         Status := OK;
      end;
   end Decode_Basic_Header;

   ---------------------------------------------------------------------------
   --  L2CAP Signaling Channel (CID 0x0001)
   ---------------------------------------------------------------------------
   function Code_Of (B : Octet) return Signal_Code is
     (case B is
        when 16#01# => Sig_Command_Reject,
        when 16#02# => Sig_Conn_Request,
        when 16#03# => Sig_Conn_Response,
        when 16#04# => Sig_Config_Request,
        when 16#05# => Sig_Config_Response,
        when 16#06# => Sig_Disconn_Request,
        when 16#07# => Sig_Disconn_Response,
        when 16#0A# => Sig_Info_Request,
        when 16#0B# => Sig_Info_Response,
        when others => Sig_Unknown);

   procedure Decode_Signal_Header
     (Payload : Octet_Array;
      Header  : out Signal_Header;
      Status  : out Decode_Status)
   is
   begin
      Header := (Code => Sig_Unknown, Ident => 1, Length => 0);
      if Payload'Length < Signal_Header_Bytes then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_Ident : constant Octet := Payload (Payload'First + 1);
         Len       : constant Natural :=
           Natural (Read_LE16 (Payload (Payload'First + 2), Payload (Payload'First + 3)));
      begin
         if Raw_Ident = 0 then
            Status := Malformed;
            return;
         end if;
         if Len > Max_L2CAP_PDU_Bytes then
            Status := Unsupported;
            return;
         end if;
         if Payload'Length - Signal_Header_Bytes < Len then
            Status := Truncated;
            return;
         end if;
         Header :=
           (Code   => Code_Of (Payload (Payload'First)),
            Ident  => L2CAP_Signal_ID (Raw_Ident),
            Length => Len);
         Status := OK;
      end;
   end Decode_Signal_Header;

   procedure Decode_Conn_Request
     (Payload : Octet_Array;
      Info    : out Conn_Request_Info;
      Status  : out Decode_Status)
   is
      Hdr  : Signal_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Signal_Header (Payload, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Sig_Conn_Request or else Hdr.Length < 4 then
         Status := Malformed;
         return;
      end if;
      Info :=
        (Ident      => Hdr.Ident,
         PSM        => L2CAP_PSM (Read_LE16 (Payload (Payload'First + 4), Payload (Payload'First + 5))),
         Source_CID => L2CAP_CID (Read_LE16 (Payload (Payload'First + 6), Payload (Payload'First + 7))));
      Status := OK;
   end Decode_Conn_Request;

   procedure Encode_Conn_Request
     (Ident      : L2CAP_Signal_ID;
      PSM        : L2CAP_PSM;
      Source_CID : Dynamic_CID;
      Packet     : out Signal_Packet)
   is
   begin
      Packet := (Length => 8, Data => [others => 0]);
      Packet.Data (1) := 16#02#;
      Packet.Data (2) := Octet (Ident);
      Packet.Data (3) := 4;
      Packet.Data (4) := 0;
      Packet.Data (5) := LE16_Lo (Unsigned_16 (PSM));
      Packet.Data (6) := LE16_Hi (Unsigned_16 (PSM));
      Packet.Data (7) := LE16_Lo (Unsigned_16 (Source_CID));
      Packet.Data (8) := LE16_Hi (Unsigned_16 (Source_CID));
   end Encode_Conn_Request;

   procedure Decode_Conn_Response
     (Payload : Octet_Array;
      Info    : out Conn_Response_Info;
      Status  : out Decode_Status)
   is
      Hdr  : Signal_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Signal_Header (Payload, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Sig_Conn_Response then
         Status := Malformed;
         return;
      end if;
      if Hdr.Length < 8 then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_Res : constant Unsigned_16 :=
           Read_LE16 (Payload (Payload'First + 8), Payload (Payload'First + 9));
      begin
         Info :=
           (Ident      => Hdr.Ident,
            Dest_CID   => L2CAP_CID (Read_LE16 (Payload (Payload'First + 4),
                                                Payload (Payload'First + 5))),
            Source_CID => L2CAP_CID (Read_LE16 (Payload (Payload'First + 6),
                                                Payload (Payload'First + 7))),
            Result     => (case Raw_Res is
                             when 0      => Conn_Success,
                             when 1      => Conn_Pending,
                             when 2      => Conn_Refused_PSM,
                             when 3      => Conn_Refused_Security,
                             when 4      => Conn_Refused_Resources,
                             when others => Conn_Refused_Other),
            Status_Raw => Read_LE16 (Payload (Payload'First + 10),
                                     Payload (Payload'First + 11)));
         Status := OK;
      end;
   end Decode_Conn_Response;

   procedure Encode_Conn_Response
     (Ident      : L2CAP_Signal_ID;
      Dest_CID   : L2CAP_CID;
      Source_CID : L2CAP_CID;
      Result     : Conn_Result;
      Packet     : out Signal_Packet)
   is
      Res_U16 : constant Unsigned_16 :=
        (case Result is
           when Conn_Success           => 0,
           when Conn_Pending           => 1,
           when Conn_Refused_PSM       => 2,
           when Conn_Refused_Security  => 3,
           when Conn_Refused_Resources => 4,
           when Conn_Refused_Other     => 4);
   begin
      Packet := (Length => 12, Data => [others => 0]);
      Packet.Data (1) := 16#03#;
      Packet.Data (2) := Octet (Ident);
      Packet.Data (3) := 8;
      Packet.Data (4) := 0;
      Packet.Data (5) := LE16_Lo (Unsigned_16 (Dest_CID));
      Packet.Data (6) := LE16_Hi (Unsigned_16 (Dest_CID));
      Packet.Data (7) := LE16_Lo (Unsigned_16 (Source_CID));
      Packet.Data (8) := LE16_Hi (Unsigned_16 (Source_CID));
      Packet.Data (9) := LE16_Lo (Res_U16);
      Packet.Data (10) := LE16_Hi (Res_U16);
      Packet.Data (11) := 0;
      Packet.Data (12) := 0;
   end Encode_Conn_Response;

   procedure Parse_Config_MTU
     (Options : Octet_Array;
      Has_MTU : out Boolean;
      MTU_Out : out L2CAP_MTU;
      Status  : out Decode_Status)
   is
      Pos : Natural := 0;
   begin
      Has_MTU := False;
      MTU_Out := Default_L2CAP_MTU;
      Status := OK;

      while Pos < Options'Length loop
         pragma Loop_Invariant (Pos <= Options'Length);
         if Options'Length - Pos < 2 then
            Status := Truncated;
            return;
         end if;
         declare
            Opt_Type : constant Octet := Options (Options'First + Pos) and 16#7F#;
            Opt_Len  : constant Natural := Natural (Options (Options'First + Pos + 1));
         begin
            if Opt_Len > Options'Length - Pos - 2 then
               Status := Truncated;
               return;
            end if;
            if Opt_Type = 16#01# then
               if Opt_Len /= 2 then
                  Status := Malformed;
                  return;
               end if;
               declare
                  Raw_MTU : constant Natural :=
                    Natural (Read_LE16 (Options (Options'First + Pos + 2),
                                        Options (Options'First + Pos + 3)));
               begin
                  if Raw_MTU < Natural (L2CAP_MTU'First) then
                     Status := Malformed;
                     return;
                  end if;
                  Has_MTU := True;
                  MTU_Out := L2CAP_MTU (Raw_MTU);
               end;
            end if;
            Pos := Pos + 2 + Opt_Len;
         end;
      end loop;
   end Parse_Config_MTU;

   procedure Encode_Config_Request
     (Ident    : L2CAP_Signal_ID;
      Dest_CID : Dynamic_CID;
      MTU      : L2CAP_MTU;
      Packet   : out Signal_Packet)
   is
   begin
      Packet := (Length => 12, Data => [others => 0]);
      Packet.Data (1) := 16#04#;
      Packet.Data (2) := Octet (Ident);
      Packet.Data (3) := 8;
      Packet.Data (4) := 0;
      Packet.Data (5) := LE16_Lo (Unsigned_16 (Dest_CID));
      Packet.Data (6) := LE16_Hi (Unsigned_16 (Dest_CID));
      Packet.Data (7) := 0;   --  Flags lo
      Packet.Data (8) := 0;   --  Flags hi
      Packet.Data (9) := 16#01#;  --  Option Type = MTU
      Packet.Data (10) := 2;      --  Option Length = 2
      Packet.Data (11) := LE16_Lo (Unsigned_16 (MTU));
      Packet.Data (12) := LE16_Hi (Unsigned_16 (MTU));
   end Encode_Config_Request;

   procedure Decode_Config_Request
     (Payload : Octet_Array;
      Info    : out Config_Request_Info;
      Status  : out Decode_Status)
   is
      Hdr  : Signal_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Signal_Header (Payload, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Sig_Config_Request then
         Status := Malformed;
         return;
      end if;
      if Hdr.Length < 4 then
         Status := Truncated;
         return;
      end if;
      Info.Ident := Hdr.Ident;
      Info.Dest_CID := L2CAP_CID
        (Read_LE16 (Payload (Payload'First + 4), Payload (Payload'First + 5)));
      Info.Flags := Read_LE16 (Payload (Payload'First + 6), Payload (Payload'First + 7));
      if Hdr.Length > 4 then
         declare
            Opt_Len : constant Natural := Hdr.Length - 4;
            Opt_St  : Decode_Status;
         begin
            Parse_Config_MTU
              (Payload (Payload'First + 8 .. Payload'First + 7 + Opt_Len),
               Info.Has_MTU, Info.Peer_MTU, Opt_St);
            if Opt_St /= OK then
               Status := Opt_St;
               return;
            end if;
         end;
      end if;
      Status := OK;
   end Decode_Config_Request;

   procedure Encode_Config_Response
     (Ident      : L2CAP_Signal_ID;
      Source_CID : Dynamic_CID;
      Result     : Config_Result;
      MTU        : L2CAP_MTU;
      Packet     : out Signal_Packet)
   is
      Res_U16 : constant Unsigned_16 :=
        (case Result is
           when Config_Success             => 0,
           when Config_Unacceptable_Params => 1,
           when Config_Rejected            => 2,
           when Config_Unknown_Options     => 3);
   begin
      Packet := (Length => 14, Data => [others => 0]);
      Packet.Data (1) := 16#05#;
      Packet.Data (2) := Octet (Ident);
      Packet.Data (3) := 10;
      Packet.Data (4) := 0;
      Packet.Data (5) := LE16_Lo (Unsigned_16 (Source_CID));
      Packet.Data (6) := LE16_Hi (Unsigned_16 (Source_CID));
      Packet.Data (7) := 0;
      Packet.Data (8) := 0;
      Packet.Data (9) := LE16_Lo (Res_U16);
      Packet.Data (10) := LE16_Hi (Res_U16);
      Packet.Data (11) := 16#01#;
      Packet.Data (12) := 2;
      Packet.Data (13) := LE16_Lo (Unsigned_16 (MTU));
      Packet.Data (14) := LE16_Hi (Unsigned_16 (MTU));
   end Encode_Config_Response;

   procedure Decode_Config_Response
     (Payload : Octet_Array;
      Info    : out Config_Response_Info;
      Status  : out Decode_Status)
   is
      Hdr  : Signal_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Signal_Header (Payload, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Sig_Config_Response then
         Status := Malformed;
         return;
      end if;
      if Hdr.Length < 6 then
         Status := Truncated;
         return;
      end if;
      declare
         Raw_Res : constant Unsigned_16 :=
           Read_LE16 (Payload (Payload'First + 8), Payload (Payload'First + 9));
      begin
         Info.Ident := Hdr.Ident;
         Info.Source_CID := L2CAP_CID
           (Read_LE16 (Payload (Payload'First + 4), Payload (Payload'First + 5)));
         Info.Flags := Read_LE16 (Payload (Payload'First + 6), Payload (Payload'First + 7));
         Info.Result :=
           (case Raw_Res is
              when 0      => Config_Success,
              when 1      => Config_Unacceptable_Params,
              when 2      => Config_Rejected,
              when others => Config_Unknown_Options);
         if Hdr.Length > 6 then
            declare
               Opt_Len : constant Natural := Hdr.Length - 6;
               Opt_St  : Decode_Status;
            begin
               Parse_Config_MTU
                 (Payload (Payload'First + 10 .. Payload'First + 9 + Opt_Len),
                  Info.Has_MTU, Info.Peer_MTU, Opt_St);
               if Opt_St /= OK then
                  Status := Opt_St;
                  return;
               end if;
            end;
         end if;
         Status := OK;
      end;
   end Decode_Config_Response;

   procedure Encode_Disconn_Request
     (Ident      : L2CAP_Signal_ID;
      Dest_CID   : Dynamic_CID;
      Source_CID : Dynamic_CID;
      Packet     : out Signal_Packet)
   is
   begin
      Packet := (Length => 8, Data => [others => 0]);
      Packet.Data (1) := 16#06#;
      Packet.Data (2) := Octet (Ident);
      Packet.Data (3) := 4;
      Packet.Data (4) := 0;
      Packet.Data (5) := LE16_Lo (Unsigned_16 (Dest_CID));
      Packet.Data (6) := LE16_Hi (Unsigned_16 (Dest_CID));
      Packet.Data (7) := LE16_Lo (Unsigned_16 (Source_CID));
      Packet.Data (8) := LE16_Hi (Unsigned_16 (Source_CID));
   end Encode_Disconn_Request;

   procedure Decode_Disconn_Request
     (Payload : Octet_Array;
      Info    : out Disconn_Request_Info;
      Status  : out Decode_Status)
   is
      Hdr  : Signal_Header;
      H_St : Decode_Status;
   begin
      Info := (others => <>);
      Decode_Signal_Header (Payload, Hdr, H_St);
      if H_St /= OK then
         Status := H_St;
         return;
      end if;
      if Hdr.Code /= Sig_Disconn_Request or else Hdr.Length < 4 then
         Status := Malformed;
         return;
      end if;
      Info :=
        (Ident      => Hdr.Ident,
         Dest_CID   => L2CAP_CID (Read_LE16 (Payload (Payload'First + 4), Payload (Payload'First + 5))),
         Source_CID => L2CAP_CID (Read_LE16 (Payload (Payload'First + 6), Payload (Payload'First + 7))));
      Status := OK;
   end Decode_Disconn_Request;

   procedure Encode_Info_Response
     (Ident     : L2CAP_Signal_ID;
      Info_Type : Unsigned_16;
      Packet    : out Signal_Packet)
   is
   begin
      Packet := (Length => 8, Data => [others => 0]);
      Packet.Data (1) := 16#0B#;  --  Information Response
      Packet.Data (2) := Octet (Ident);
      Packet.Data (5) := LE16_Lo (Info_Type);
      Packet.Data (6) := LE16_Hi (Info_Type);
      if Info_Type = 16#0002# then
         --  Extended Features Mask: Fixed Channels (bit 7 = 0x80).
         Packet.Length := 12;
         Packet.Data (3) := 8;
         Packet.Data (7) := 0; Packet.Data (8) := 0;  --  Result = Success
         Packet.Data (9) := 16#80#;
      elsif Info_Type = 16#0003# then
         --  Fixed Channels Supported: L2CAP Signaling (bit 1) + ATT (bit 4) + SMP (bit 6).
         Packet.Length := 16;
         Packet.Data (3) := 12;
         Packet.Data (7) := 0; Packet.Data (8) := 0;  --  Result = Success
         Packet.Data (9) := 16#52#;
      else
         Packet.Length := 8;
         Packet.Data (3) := 4;
         Packet.Data (7) := 1; Packet.Data (8) := 0;  --  Result = Not Supported
      end if;
   end Encode_Info_Response;

   procedure Encode_Disconn_Response
     (Ident      : L2CAP_Signal_ID;
      Dest_CID   : Dynamic_CID;
      Source_CID : Dynamic_CID;
      Packet     : out Signal_Packet)
   is
   begin
      Packet := (Length => 8, Data => [others => 0]);
      Packet.Data (1) := 16#07#;
      Packet.Data (2) := Octet (Ident);
      Packet.Data (3) := 4;
      Packet.Data (4) := 0;
      Packet.Data (5) := LE16_Lo (Unsigned_16 (Dest_CID));
      Packet.Data (6) := LE16_Hi (Unsigned_16 (Dest_CID));
      Packet.Data (7) := LE16_Lo (Unsigned_16 (Source_CID));
      Packet.Data (8) := LE16_Hi (Unsigned_16 (Source_CID));
   end Encode_Disconn_Response;

   ---------------------------------------------------------------------------
   --  Bounded L2CAP Channel State Machine
   ---------------------------------------------------------------------------
   procedure Allocate_CID
     (Table  : in out Channel_Table;
      Picked : out Dynamic_CID)
   with Global => null
   is
      Cand : Dynamic_CID := Table.Next_CID;
      Used : Boolean;
   begin
      Picked := Cand;
      for Attempt in 1 .. Max_Channels + 1 loop
         pragma Loop_Invariant (Picked = Table.Next_CID);
         Used := False;
         for S in Channel_Slot loop
            pragma Loop_Invariant (Picked = Table.Next_CID);
            if Table.Channels (S).State /= Ch_Closed
              and then Table.Channels (S).Local_CID = Cand
            then
               Used := True;
            end if;
         end loop;
         if not Used then
            Picked := Cand;
            Table.Next_CID :=
              (if Cand = Dynamic_CID'Last then Dynamic_CID'First else Cand + 1);
            return;
         end if;
         Cand := (if Cand = Dynamic_CID'Last then Dynamic_CID'First else Cand + 1);
      end loop;
      Picked := Table.Next_CID;
      Table.Next_CID :=
        (if Table.Next_CID = Dynamic_CID'Last then Dynamic_CID'First else Table.Next_CID + 1);
   end Allocate_CID;

   procedure Open_Channel
     (Table     : in out Channel_Table;
      Handle    : Active_Conn_Handle;
      PSM       : L2CAP_PSM;
      Local_MTU : L2CAP_MTU;
      Local_CID : out L2CAP_CID;
      Allocated : out Boolean)
   is
      Picked : Dynamic_CID;
   begin
      Local_CID := CID_Null;
      Allocated := False;

      for S in Channel_Slot loop
         pragma Loop_Invariant (not Allocated and then Local_CID = CID_Null);
         if Table.Channels (S).State = Ch_Closed then
            Allocate_CID (Table, Picked);
            Table.Channels (S) :=
              (State      => Ch_Wait_Connect_Rsp,
               Handle     => Handle,
               PSM        => PSM,
               Local_CID  => Picked,
               Remote_CID => CID_Null,
               Local_MTU  => Local_MTU,
               Remote_MTU => Default_L2CAP_MTU,
               Local_Cfg  => False,
               Remote_Cfg => False);
            Local_CID := Picked;
            Allocated := True;
            return;
         end if;
      end loop;
   end Open_Channel;

   procedure Accept_Incoming_Channel
     (Table      : in out Channel_Table;
      Handle     : Active_Conn_Handle;
      PSM        : L2CAP_PSM;
      Remote_CID : Dynamic_CID;
      Local_MTU  : L2CAP_MTU;
      Local_CID  : out L2CAP_CID;
      Allocated  : out Boolean)
   is
      Picked : Dynamic_CID;
   begin
      Local_CID := CID_Null;
      Allocated := False;
      for S in Channel_Slot loop
         pragma Loop_Invariant (not Allocated and then Local_CID = CID_Null);
         if Table.Channels (S).State = Ch_Closed then
            Allocate_CID (Table, Picked);
            Local_CID := Picked;
            Table.Channels (S) :=
              (State      => Ch_Wait_Config,
               Handle     => Handle,
               PSM        => PSM,
               Local_CID  => Picked,
               Remote_CID => Remote_CID,
               Local_MTU  => Local_MTU,
               Remote_MTU => Default_L2CAP_MTU,
               Local_Cfg  => False,
               Remote_Cfg => False);
            Allocated := True;
            return;
         end if;
      end loop;
   end Accept_Incoming_Channel;

   procedure Handle_Conn_Response
     (Table   : in out Channel_Table;
      Handle  : Active_Conn_Handle;
      Info    : Conn_Response_Info;
      Matched : out Boolean)
   is
   begin
      Matched := False;
      for S in Channel_Slot loop
         if Table.Channels (S).State = Ch_Wait_Connect_Rsp
           and then Table.Channels (S).Handle = Handle
           and then Table.Channels (S).Local_CID = Info.Source_CID
         then
            Matched := True;
            case Info.Result is
               when Conn_Success =>
                  if Info.Dest_CID in Dynamic_CID then
                     Table.Channels (S).Remote_CID := Info.Dest_CID;
                     Table.Channels (S).State := Ch_Wait_Config;
                  else
                     Table.Channels (S) := (others => <>);
                  end if;
               when Conn_Pending =>
                  if Info.Dest_CID in Dynamic_CID then
                     Table.Channels (S).Remote_CID := Info.Dest_CID;
                  end if;
               when others =>
                  Table.Channels (S) := (others => <>);
            end case;
            return;
         end if;
      end loop;
   end Handle_Conn_Response;

   procedure Mark_Remote_Configured
     (Table      : in out Channel_Table;
      Handle     : Active_Conn_Handle;
      Local_CID  : Dynamic_CID;
      Peer_MTU   : L2CAP_MTU;
      Now_Open   : out Boolean)
   is
   begin
      Now_Open := False;
      for S in Channel_Slot loop
         if Table.Channels (S).State in Ch_Wait_Config | Ch_Open
           and then Table.Channels (S).Handle = Handle
           and then Table.Channels (S).Local_CID = Local_CID
         then
            Table.Channels (S).Remote_MTU := Peer_MTU;
            Table.Channels (S).Remote_Cfg := True;
            if Table.Channels (S).Local_Cfg then
               Table.Channels (S).State := Ch_Open;
               Now_Open := True;
            end if;
            return;
         end if;
      end loop;
   end Mark_Remote_Configured;

   procedure Mark_Local_Configured
     (Table      : in out Channel_Table;
      Handle     : Active_Conn_Handle;
      Local_CID  : Dynamic_CID;
      Now_Open   : out Boolean)
   is
   begin
      Now_Open := False;
      for S in Channel_Slot loop
         if Table.Channels (S).State in Ch_Wait_Config | Ch_Open
           and then Table.Channels (S).Handle = Handle
           and then Table.Channels (S).Local_CID = Local_CID
         then
            Table.Channels (S).Local_Cfg := True;
            if Table.Channels (S).Remote_Cfg then
               Table.Channels (S).State := Ch_Open;
               Now_Open := True;
            end if;
            return;
         end if;
      end loop;
   end Mark_Local_Configured;

   procedure Close_Channel
     (Table     : in out Channel_Table;
      Handle    : Active_Conn_Handle;
      Local_CID : Dynamic_CID)
   is
   begin
      for S in Channel_Slot loop
         if Table.Channels (S).State /= Ch_Closed
           and then Table.Channels (S).Handle = Handle
           and then Table.Channels (S).Local_CID = Local_CID
         then
            Table.Channels (S) := (others => <>);
            return;
         end if;
      end loop;
   end Close_Channel;

   procedure Close_All_For_Handle
     (Table  : in out Channel_Table;
      Handle : Active_Conn_Handle)
   is
   begin
      for S in Channel_Slot loop
         pragma Loop_Invariant
           (for all K in Channel_Slot'First .. S - 1 =>
              Table.Channels (K).State = Ch_Closed
              or else Table.Channels (K).Handle /= Handle);
         if Table.Channels (S).Handle = Handle then
            Table.Channels (S) := (others => <>);
         end if;
      end loop;
   end Close_All_For_Handle;

end CuBit.Bluetooth_L2CAP;
