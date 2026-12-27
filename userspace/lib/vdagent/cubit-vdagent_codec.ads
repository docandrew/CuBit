------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-verified zero-heap SPICE / QEMU VDAgent wire codec for
--  guest-tools.svc (com.redhat.spice.0 over virtio-serial.drv).
--
--  @description
--  Encodes and decodes VDAgentChunkHeader + VDAgentMessage frames used by
--  QEMU's `-chardev qemu-vdagent` backend for host<->guest clipboard sharing
--  and optional monitor-resize notifications. Strictly bounded, pure integer
--  arithmetic, fail-closed decoding.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.VDAgent_Codec with Pure, SPARK_Mode is

   VD_AGENT_PROTOCOL : constant Unsigned_32 := 1;

   --  VDAgent chunk port IDs.
   type Agent_Port is new Unsigned_32;
   VDP_Client_Port : constant Agent_Port := 1;
   VDP_Server_Port : constant Agent_Port := 2;

   --  Wire header sizes.
   Chunk_Header_Bytes : constant := 8;
   Msg_Header_Bytes   : constant := 20;
   Max_Chunk_Payload  : constant := 2_048;   --  SPICE VDP chunk ceiling
   Max_Message_Bytes  : constant := 65_536;  --  64 KiB clipboard cap

   subtype Buf_Index is Natural range 0 .. Max_Message_Bytes + Msg_Header_Bytes + Chunk_Header_Bytes - 1;
   type Byte_Array is array (Buf_Index range <>) of Unsigned_8;

   --  VDAgent message type codes (spice/vd_agent.h).
   type Msg_Kind is
     (Msg_Monitors_Config,
      Msg_Reply,
      Msg_Clipboard,
      Msg_Announce_Capabilities,
      Msg_Clipboard_Grab,
      Msg_Clipboard_Request,
      Msg_Clipboard_Release,
      Msg_Unknown);

   for Msg_Kind use
     (Msg_Monitors_Config       => 1,
      Msg_Reply                 => 3,
      Msg_Clipboard             => 4,
      Msg_Announce_Capabilities => 6,
      Msg_Clipboard_Grab        => 7,
      Msg_Clipboard_Request     => 8,
      Msg_Clipboard_Release     => 9,
      Msg_Unknown               => 255);

   --  Capability bit positions in caps[0] (word 0).
   type Cap_Bits is new Unsigned_32;
   Cap_Clipboard_By_Demand : constant Cap_Bits := 16#0000_0020#; --  bit 5
   Cap_Clipboard_Selection : constant Cap_Bits := 16#0000_0040#; --  bit 6

   --  Clipboard selection IDs.
   type Selection_ID is new Unsigned_8;
   Selection_Clipboard : constant Selection_ID := 0;
   Selection_Primary   : constant Selection_ID := 1;

   --  Clipboard payload data types (VD_AGENT_CLIPBOARD_*).
   type Clipboard_Type is new Unsigned_32;
   Clip_None      : constant Clipboard_Type := 0;
   Clip_UTF8_Text : constant Clipboard_Type := 1;
   Clip_Image_PNG : constant Clipboard_Type := 2;

   type Codec_Status is
     (OK,
      Buffer_Too_Small,
      Too_Short,
      Bad_Protocol,
      Bad_Size,
      Malformed_Payload);

   type Chunk_Header is record
      Port : Agent_Port  := VDP_Client_Port;
      Size : Unsigned_32 := 0;
   end record;

   type Msg_Header is record
      Protocol : Unsigned_32 := VD_AGENT_PROTOCOL;
      Kind     : Msg_Kind    := Msg_Unknown;
      Raw_Kind : Unsigned_32 := 0;
      Opaque   : Unsigned_64 := 0;
      Size     : Unsigned_32 := 0;
   end record;

   type Monitor_Rect is record
      Width  : Unsigned_32 := 0;
      Height : Unsigned_32 := 0;
      Depth  : Unsigned_32 := 0;
      X      : Unsigned_32 := 0;
      Y      : Unsigned_32 := 0;
   end record;

   --  Chunk header encode / decode.
   procedure Encode_Chunk_Header
     (Buf    : in out Byte_Array;
      Offset : Natural;
      Port   : Agent_Port;
      Size   : Unsigned_32;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Offset <= Buf'Length;

   procedure Decode_Chunk_Header
     (Buf    : Byte_Array;
      Offset : Natural;
      Len    : Natural;
      Hdr    : out Chunk_Header;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length and then Offset <= Len;

   --  VDAgentMessage header encode / decode.
   procedure Encode_Msg_Header
     (Buf    : in out Byte_Array;
      Offset : Natural;
      Kind   : Msg_Kind;
      Size   : Unsigned_32;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Offset <= Buf'Length;

   procedure Decode_Msg_Header
     (Buf    : Byte_Array;
      Offset : Natural;
      Len    : Natural;
      Hdr    : out Msg_Header;
      Status : out Codec_Status)
     with Pre  => Buf'First = 0 and then Len <= Buf'Length and then Offset <= Len,
          Post => (if Status = OK then
                     Hdr.Protocol = VD_AGENT_PROTOCOL
                     and then Hdr.Size <= Max_Message_Bytes);

   --  Encode full VDAgentMessage (20-byte header + body) for each message kind.
   procedure Encode_Announce_Caps
     (Buf     : out Byte_Array;
      Request : Boolean;
      Caps    : Cap_Bits;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Announce_Caps
     (Body_Buf : Byte_Array;
      Body_Len : Natural;
      Request  : out Boolean;
      Caps     : out Cap_Bits;
      Status   : out Codec_Status)
     with Pre => Body_Buf'First = 0 and then Body_Len <= Body_Buf'Length;

   procedure Encode_Clipboard_Grab
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Clip_Type     : Clipboard_Type;
      Written       : out Natural;
      Status        : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Clipboard_Grab
     (Body_Buf      : Byte_Array;
      Body_Len      : Natural;
      Use_Selection : Boolean;
      Selection     : out Selection_ID;
      Has_UTF8      : out Boolean;
      Status        : out Codec_Status)
     with Pre => Body_Buf'First = 0 and then Body_Len <= Body_Buf'Length;

   procedure Encode_Clipboard_Request
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Clip_Type     : Clipboard_Type;
      Written       : out Natural;
      Status        : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Clipboard_Request
     (Body_Buf      : Byte_Array;
      Body_Len      : Natural;
      Use_Selection : Boolean;
      Selection     : out Selection_ID;
      Clip_Type     : out Clipboard_Type;
      Status        : out Codec_Status)
     with Pre => Body_Buf'First = 0 and then Body_Len <= Body_Buf'Length;

   procedure Encode_Clipboard_Data
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Clip_Type     : Clipboard_Type;
      Payload       : Byte_Array;
      Written       : out Natural;
      Status        : out Codec_Status)
     with Pre  => Buf'First = 0 and then Payload'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Clipboard_Data
     (Body_Buf      : Byte_Array;
      Body_Len      : Natural;
      Use_Selection : Boolean;
      Selection     : out Selection_ID;
      Clip_Type     : out Clipboard_Type;
      Data_Start    : out Natural;
      Data_Len      : out Natural;
      Status        : out Codec_Status)
     with Pre  => Body_Buf'First = 0 and then Body_Len <= Body_Buf'Length,
          Post => (if Status = OK then
                     Data_Start <= Body_Len and then Data_Len <= Body_Len - Data_Start);

   procedure Encode_Clipboard_Release
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Written       : out Natural;
      Status        : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Monitors_Config
     (Body_Buf : Byte_Array;
      Body_Len : Natural;
      Primary  : out Monitor_Rect;
      Status   : out Codec_Status)
     with Pre => Body_Buf'First = 0 and then Body_Len <= Body_Buf'Length;

end CuBit.VDAgent_Codec;
