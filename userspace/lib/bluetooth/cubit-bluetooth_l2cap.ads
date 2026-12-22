------------------------------------------------------------------------------
--  CuBit Bluetooth Stack
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure SPARK Bluetooth L2CAP framing, signaling channel (CID 0x0001) codec,
--  and bounded dynamic channel state machine.
--
--  @description
--  Implements Bluetooth Core Specification Vol 3, Part A (L2CAP) basic frame
--  headers, Connection / Configuration / Disconnection / Information
--  signaling packets, and a fixed-capacity channel table proved free of
--  out-of-bounds indexing and integer overflow at GNATprove Level 2.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Bluetooth_Types; use CuBit.Bluetooth_Types;

package CuBit.Bluetooth_L2CAP with
   SPARK_Mode => On
is
   Basic_Header_Bytes  : constant := 4;
   Signal_Header_Bytes : constant := 4;

   ---------------------------------------------------------------------------
   --  L2CAP Basic PDU Header
   ---------------------------------------------------------------------------
   type Basic_Header is record
      Payload_Length : Natural range 0 .. Max_L2CAP_PDU_Bytes := 0;
      Channel_ID     : L2CAP_CID := CID_Null;
   end record;

   procedure Encode_Basic_Header
     (Header  : Basic_Header;
      Out_Buf : out Octet_Array;
      Status  : out Decode_Status)
   with
      Global => null,
      Pre    => Out_Buf'Length >= Basic_Header_Bytes;

   procedure Decode_Basic_Header
     (PDU    : Octet_Array;
      Header : out Basic_Header;
      Status : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   PDU'Length >= Basic_Header_Bytes
                   and then PDU'Length - Basic_Header_Bytes >= Header.Payload_Length);

   ---------------------------------------------------------------------------
   --  L2CAP Signaling Channel (CID 0x0001) Commands
   ---------------------------------------------------------------------------
   type Signal_Code is
     (Sig_Command_Reject,
      Sig_Conn_Request,
      Sig_Conn_Response,
      Sig_Config_Request,
      Sig_Config_Response,
      Sig_Disconn_Request,
      Sig_Disconn_Response,
      Sig_Info_Request,
      Sig_Info_Response,
      Sig_Unknown);

   type Signal_Header is record
      Code   : Signal_Code     := Sig_Unknown;
      Ident  : L2CAP_Signal_ID := 1;
      Length : Natural range 0 .. Max_L2CAP_PDU_Bytes := 0;
   end record;

   procedure Decode_Signal_Header
     (Payload : Octet_Array;
      Header  : out Signal_Header;
      Status  : out Decode_Status)
   with
      Global => null,
      Post   => (if Status = OK then
                   Payload'Length >= Signal_Header_Bytes
                   and then Payload'Length - Signal_Header_Bytes >= Header.Length);

   type Conn_Result is
     (Conn_Success,
      Conn_Pending,
      Conn_Refused_PSM,
      Conn_Refused_Security,
      Conn_Refused_Resources,
      Conn_Refused_Other);

   type Config_Result is
     (Config_Success,
      Config_Unacceptable_Params,
      Config_Rejected,
      Config_Unknown_Options);

   type Signal_Packet is record
      Length : Natural range 0 .. 32 := 0;
      Data   : Octet_Array (1 .. 32) := [others => 0];
   end record;

   type Conn_Request_Info is record
      Ident      : L2CAP_Signal_ID := 1;
      PSM        : L2CAP_PSM       := PSM_None;
      Source_CID : L2CAP_CID       := CID_Null;
   end record;

   procedure Decode_Conn_Request
     (Payload : Octet_Array;
      Info    : out Conn_Request_Info;
      Status  : out Decode_Status)
   with Global => null;

   procedure Encode_Conn_Request
     (Ident      : L2CAP_Signal_ID;
      PSM        : L2CAP_PSM;
      Source_CID : Dynamic_CID;
      Packet     : out Signal_Packet)
   with Global => null, Post => Packet.Length = 8;

   type Conn_Response_Info is record
      Ident      : L2CAP_Signal_ID := 1;
      Dest_CID   : L2CAP_CID       := CID_Null;
      Source_CID : L2CAP_CID       := CID_Null;
      Result     : Conn_Result     := Conn_Refused_Other;
      Status_Raw : Unsigned_16     := 0;
   end record;

   procedure Decode_Conn_Response
     (Payload : Octet_Array;
      Info    : out Conn_Response_Info;
      Status  : out Decode_Status)
   with Global => null;

   procedure Encode_Conn_Response
     (Ident      : L2CAP_Signal_ID;
      Dest_CID   : L2CAP_CID;
      Source_CID : L2CAP_CID;
      Result     : Conn_Result;
      Packet     : out Signal_Packet)
   with Global => null, Post => Packet.Length = 12;

   procedure Encode_Config_Request
     (Ident    : L2CAP_Signal_ID;
      Dest_CID : Dynamic_CID;
      MTU      : L2CAP_MTU;
      Packet   : out Signal_Packet)
   with Global => null, Post => Packet.Length = 12;

   type Config_Request_Info is record
      Ident      : L2CAP_Signal_ID := 1;
      Dest_CID   : L2CAP_CID       := CID_Null;
      Flags      : Unsigned_16     := 0;
      Has_MTU    : Boolean         := False;
      Peer_MTU   : L2CAP_MTU       := Default_L2CAP_MTU;
   end record;

   procedure Decode_Config_Request
     (Payload : Octet_Array;
      Info    : out Config_Request_Info;
      Status  : out Decode_Status)
   with Global => null;

   procedure Encode_Config_Response
     (Ident      : L2CAP_Signal_ID;
      Source_CID : Dynamic_CID;
      Result     : Config_Result;
      MTU        : L2CAP_MTU;
      Packet     : out Signal_Packet)
   with Global => null, Post => Packet.Length = 14;

   type Config_Response_Info is record
      Ident      : L2CAP_Signal_ID := 1;
      Source_CID : L2CAP_CID       := CID_Null;
      Flags      : Unsigned_16     := 0;
      Result     : Config_Result   := Config_Rejected;
      Has_MTU    : Boolean         := False;
      Peer_MTU   : L2CAP_MTU       := Default_L2CAP_MTU;
   end record;

   procedure Decode_Config_Response
     (Payload : Octet_Array;
      Info    : out Config_Response_Info;
      Status  : out Decode_Status)
   with Global => null;

   procedure Encode_Disconn_Request
     (Ident      : L2CAP_Signal_ID;
      Dest_CID   : Dynamic_CID;
      Source_CID : Dynamic_CID;
      Packet     : out Signal_Packet)
   with Global => null, Post => Packet.Length = 8;

   type Disconn_Request_Info is record
      Ident      : L2CAP_Signal_ID := 1;
      Dest_CID   : L2CAP_CID       := CID_Null;
      Source_CID : L2CAP_CID       := CID_Null;
   end record;

   procedure Decode_Disconn_Request
     (Payload : Octet_Array;
      Info    : out Disconn_Request_Info;
      Status  : out Decode_Status)
   with Global => null;

   --  Build L2CAP Information Response (0x0B): Extended Features (0x0002) or
   --  Fixed Channels Supported (0x0003), or Not Supported for other info types.
   procedure Encode_Info_Response
     (Ident     : L2CAP_Signal_ID;
      Info_Type : Unsigned_16;
      Packet    : out Signal_Packet)
   with Global => null, Post => Packet.Length in 8 | 12 | 16;

   procedure Encode_Disconn_Response
     (Ident      : L2CAP_Signal_ID;
      Dest_CID   : Dynamic_CID;
      Source_CID : Dynamic_CID;
      Packet     : out Signal_Packet)
   with Global => null, Post => Packet.Length = 8;

   ---------------------------------------------------------------------------
   --  Bounded L2CAP Dynamic Channel State Machine
   ---------------------------------------------------------------------------
   Max_Channels : constant := 16;
   subtype Channel_Slot is Positive range 1 .. Max_Channels;

   type Channel_State is
     (Ch_Closed,
      Ch_Wait_Connect_Rsp,
      Ch_Wait_Config,
      Ch_Open);

   type Channel_Entry is record
      State       : Channel_State := Ch_Closed;
      Handle      : Conn_Handle   := No_Conn_Handle;
      PSM         : L2CAP_PSM     := PSM_None;
      Local_CID   : L2CAP_CID     := CID_Null;
      Remote_CID  : L2CAP_CID     := CID_Null;
      Local_MTU   : L2CAP_MTU     := Default_L2CAP_MTU;
      Remote_MTU  : L2CAP_MTU     := Default_L2CAP_MTU;
      Local_Cfg   : Boolean       := False;
      Remote_Cfg  : Boolean       := False;
   end record;

   type Channel_Array is array (Channel_Slot) of Channel_Entry;

   type Channel_Table is record
      Channels : Channel_Array := [others => (others => <>)];
      Next_CID : Dynamic_CID   := Dynamic_CID'First;
   end record;

   function Empty_Table return Channel_Table is
     ((Channels => [others => (others => <>)], Next_CID => Dynamic_CID'First));

   procedure Open_Channel
     (Table     : in out Channel_Table;
      Handle    : Active_Conn_Handle;
      PSM       : L2CAP_PSM;
      Local_MTU : L2CAP_MTU;
      Local_CID : out L2CAP_CID;
      Allocated : out Boolean)
   with
      Global => null,
      Post   => (if Allocated then Local_CID in Dynamic_CID else Local_CID = CID_Null);

   procedure Accept_Incoming_Channel
     (Table      : in out Channel_Table;
      Handle     : Active_Conn_Handle;
      PSM        : L2CAP_PSM;
      Remote_CID : Dynamic_CID;
      Local_MTU  : L2CAP_MTU;
      Local_CID  : out L2CAP_CID;
      Allocated  : out Boolean)
   with
      Global => null,
      Post   => (if Allocated then Local_CID in Dynamic_CID else Local_CID = CID_Null);

   procedure Handle_Conn_Response
     (Table   : in out Channel_Table;
      Handle  : Active_Conn_Handle;
      Info    : Conn_Response_Info;
      Matched : out Boolean)
   with Global => null;

   procedure Mark_Remote_Configured
     (Table      : in out Channel_Table;
      Handle     : Active_Conn_Handle;
      Local_CID  : Dynamic_CID;
      Peer_MTU   : L2CAP_MTU;
      Now_Open   : out Boolean)
   with Global => null;

   procedure Mark_Local_Configured
     (Table      : in out Channel_Table;
      Handle     : Active_Conn_Handle;
      Local_CID  : Dynamic_CID;
      Now_Open   : out Boolean)
   with Global => null;

   procedure Close_Channel
     (Table     : in out Channel_Table;
      Handle    : Active_Conn_Handle;
      Local_CID : Dynamic_CID)
   with Global => null;

   procedure Close_All_For_Handle
     (Table  : in out Channel_Table;
      Handle : Active_Conn_Handle)
   with
      Global => null,
      Post   => (for all S in Channel_Slot =>
                   Table.Channels (S).State = Ch_Closed
                   or else Table.Channels (S).Handle /= Handle);

end CuBit.Bluetooth_L2CAP;
