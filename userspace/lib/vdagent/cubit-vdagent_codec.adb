------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.VDAgent_Codec with SPARK_Mode is

   procedure Put_U32 (Buf : in out Byte_Array; Pos : Natural; Val : Unsigned_32)
     with Pre => Buf'First = 0 and then Pos <= Buf'Length and then Buf'Length - Pos >= 4
   is
   begin
      Buf (Pos)     := Unsigned_8 (Val and 16#FF#);
      Buf (Pos + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
      Buf (Pos + 2) := Unsigned_8 (Shift_Right (Val, 16) and 16#FF#);
      Buf (Pos + 3) := Unsigned_8 (Shift_Right (Val, 24) and 16#FF#);
   end Put_U32;

   procedure Put_U64 (Buf : in out Byte_Array; Pos : Natural; Val : Unsigned_64)
     with Pre => Buf'First = 0 and then Pos <= Buf'Length and then Buf'Length - Pos >= 8
   is
   begin
      Put_U32 (Buf, Pos, Unsigned_32 (Val and 16#FFFF_FFFF#));
      Put_U32 (Buf, Pos + 4, Unsigned_32 (Shift_Right (Val, 32)));
   end Put_U64;

   function Get_U32 (Buf : Byte_Array; Pos : Natural) return Unsigned_32
     with Pre => Buf'First = 0 and then Pos <= Buf'Length and then Buf'Length - Pos >= 4
   is
   begin
      return Unsigned_32 (Buf (Pos))
        or Shift_Left (Unsigned_32 (Buf (Pos + 1)), 8)
        or Shift_Left (Unsigned_32 (Buf (Pos + 2)), 16)
        or Shift_Left (Unsigned_32 (Buf (Pos + 3)), 24);
   end Get_U32;

   function Get_U64 (Buf : Byte_Array; Pos : Natural) return Unsigned_64
     with Pre => Buf'First = 0 and then Pos <= Buf'Length and then Buf'Length - Pos >= 8
   is
   begin
      return Unsigned_64 (Get_U32 (Buf, Pos))
        or Shift_Left (Unsigned_64 (Get_U32 (Buf, Pos + 4)), 32);
   end Get_U64;

   function Raw_To_Kind (Code : Unsigned_32) return Msg_Kind is
   begin
      case Code is
         when 1 => return Msg_Monitors_Config;
         when 3 => return Msg_Reply;
         when 4 => return Msg_Clipboard;
         when 6 => return Msg_Announce_Capabilities;
         when 7 => return Msg_Clipboard_Grab;
         when 8 => return Msg_Clipboard_Request;
         when 9 => return Msg_Clipboard_Release;
         when others => return Msg_Unknown;
      end case;
   end Raw_To_Kind;

   procedure Encode_Chunk_Header
     (Buf    : in out Byte_Array;
      Offset : Natural;
      Port   : Agent_Port;
      Size   : Unsigned_32;
      Status : out Codec_Status)
   is
   begin
      if Buf'Length - Offset < Chunk_Header_Bytes then
         Status := Buffer_Too_Small;
         return;
      end if;
      Put_U32 (Buf, Offset, Unsigned_32 (Port));
      Put_U32 (Buf, Offset + 4, Size);
      Status := OK;
   end Encode_Chunk_Header;

   procedure Decode_Chunk_Header
     (Buf    : Byte_Array;
      Offset : Natural;
      Len    : Natural;
      Hdr    : out Chunk_Header;
      Status : out Codec_Status)
   is
      Raw_Size : Unsigned_32;
   begin
      Hdr := (others => <>);
      if Len - Offset < Chunk_Header_Bytes then
         Status := Too_Short;
         return;
      end if;
      Hdr.Port := Agent_Port (Get_U32 (Buf, Offset));
      Raw_Size := Get_U32 (Buf, Offset + 4);
      if Raw_Size > Max_Chunk_Payload then
         Status := Bad_Size;
         return;
      end if;
      Hdr.Size := Raw_Size;
      Status := OK;
   end Decode_Chunk_Header;

   procedure Encode_Msg_Header
     (Buf    : in out Byte_Array;
      Offset : Natural;
      Kind   : Msg_Kind;
      Size   : Unsigned_32;
      Status : out Codec_Status)
   is
   begin
      if Buf'Length - Offset < Msg_Header_Bytes then
         Status := Buffer_Too_Small;
         return;
      end if;
      Put_U32 (Buf, Offset, VD_AGENT_PROTOCOL);
      Put_U32 (Buf, Offset + 4, Msg_Kind'Enum_Rep (Kind));
      Put_U64 (Buf, Offset + 8, 0);
      Put_U32 (Buf, Offset + 16, Size);
      Status := OK;
   end Encode_Msg_Header;

   procedure Decode_Msg_Header
     (Buf    : Byte_Array;
      Offset : Natural;
      Len    : Natural;
      Hdr    : out Msg_Header;
      Status : out Codec_Status)
   is
      Proto : Unsigned_32;
      Raw   : Unsigned_32;
      Sz    : Unsigned_32;
   begin
      Hdr := (others => <>);
      if Len - Offset < Msg_Header_Bytes then
         Status := Too_Short;
         return;
      end if;
      Proto := Get_U32 (Buf, Offset);
      if Proto /= VD_AGENT_PROTOCOL then
         Status := Bad_Protocol;
         return;
      end if;
      Raw := Get_U32 (Buf, Offset + 4);
      Sz := Get_U32 (Buf, Offset + 16);
      if Sz > Max_Message_Bytes then
         Status := Bad_Size;
         return;
      end if;
      Hdr :=
        (Protocol => Proto,
         Kind     => Raw_To_Kind (Raw),
         Raw_Kind => Raw,
         Opaque   => Get_U64 (Buf, Offset + 8),
         Size     => Sz);
      Status := OK;
   end Decode_Msg_Header;

   procedure Encode_Announce_Caps
     (Buf     : out Byte_Array;
      Request : Boolean;
      Caps    : Cap_Bits;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Msg_Header_Bytes + 8;
   begin
      Buf := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Encode_Msg_Header (Buf, 0, Msg_Announce_Capabilities, 8, Status);
      if Status /= OK then
         return;
      end if;
      Put_U32 (Buf, Msg_Header_Bytes, (if Request then 1 else 0));
      Put_U32 (Buf, Msg_Header_Bytes + 4, Unsigned_32 (Caps));
      Written := Total;
      Status := OK;
   end Encode_Announce_Caps;

   procedure Decode_Announce_Caps
     (Body_Buf : Byte_Array;
      Body_Len : Natural;
      Request  : out Boolean;
      Caps     : out Cap_Bits;
      Status   : out Codec_Status)
   is
   begin
      Request := False;
      Caps := 0;
      if Body_Len < 8 then
         Status := Too_Short;
         return;
      end if;
      Request := Get_U32 (Body_Buf, 0) /= 0;
      Caps := Cap_Bits (Get_U32 (Body_Buf, 4));
      Status := OK;
   end Decode_Announce_Caps;

   procedure Encode_Clipboard_Grab
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Clip_Type     : Clipboard_Type;
      Written       : out Natural;
      Status        : out Codec_Status)
   is
      Prefix : constant Natural := (if Use_Selection then 4 else 0);
      Body_Sz : constant Natural := Prefix + 4;
      Total  : constant Natural := Msg_Header_Bytes + Body_Sz;
   begin
      Buf := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Encode_Msg_Header (Buf, 0, Msg_Clipboard_Grab, Unsigned_32 (Body_Sz), Status);
      if Status /= OK then
         return;
      end if;
      if Use_Selection then
         Buf (Msg_Header_Bytes) := Unsigned_8 (Selection);
      end if;
      Put_U32 (Buf, Msg_Header_Bytes + Prefix, Unsigned_32 (Clip_Type));
      Written := Total;
      Status := OK;
   end Encode_Clipboard_Grab;

   procedure Decode_Clipboard_Grab
     (Body_Buf      : Byte_Array;
      Body_Len      : Natural;
      Use_Selection : Boolean;
      Selection     : out Selection_ID;
      Has_UTF8      : out Boolean;
      Status        : out Codec_Status)
   is
      Prefix : constant Natural := (if Use_Selection then 4 else 0);
      Pos    : Natural;
   begin
      Selection := Selection_Clipboard;
      Has_UTF8 := False;
      if Body_Len < Prefix or else (Body_Len - Prefix) mod 4 /= 0 then
         Status := Malformed_Payload;
         return;
      end if;
      if Use_Selection then
         Selection := Selection_ID (Body_Buf (0));
      end if;
      Pos := Prefix;
      while Pos <= Body_Len - 4 loop
         pragma Loop_Invariant (Pos >= Prefix and then Pos <= Body_Len);
         if Clipboard_Type (Get_U32 (Body_Buf, Pos)) = Clip_UTF8_Text then
            Has_UTF8 := True;
         end if;
         Pos := Pos + 4;
      end loop;
      Status := OK;
   end Decode_Clipboard_Grab;

   procedure Encode_Clipboard_Request
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Clip_Type     : Clipboard_Type;
      Written       : out Natural;
      Status        : out Codec_Status)
   is
      Prefix  : constant Natural := (if Use_Selection then 4 else 0);
      Body_Sz : constant Natural := Prefix + 4;
      Total   : constant Natural := Msg_Header_Bytes + Body_Sz;
   begin
      Buf := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Encode_Msg_Header (Buf, 0, Msg_Clipboard_Request, Unsigned_32 (Body_Sz), Status);
      if Status /= OK then
         return;
      end if;
      if Use_Selection then
         Buf (Msg_Header_Bytes) := Unsigned_8 (Selection);
      end if;
      Put_U32 (Buf, Msg_Header_Bytes + Prefix, Unsigned_32 (Clip_Type));
      Written := Total;
      Status := OK;
   end Encode_Clipboard_Request;

   procedure Decode_Clipboard_Request
     (Body_Buf      : Byte_Array;
      Body_Len      : Natural;
      Use_Selection : Boolean;
      Selection     : out Selection_ID;
      Clip_Type     : out Clipboard_Type;
      Status        : out Codec_Status)
   is
      Prefix : constant Natural := (if Use_Selection then 4 else 0);
   begin
      Selection := Selection_Clipboard;
      Clip_Type := Clip_None;
      if Body_Len < Prefix + 4 then
         Status := Too_Short;
         return;
      end if;
      if Use_Selection then
         Selection := Selection_ID (Body_Buf (0));
      end if;
      Clip_Type := Clipboard_Type (Get_U32 (Body_Buf, Prefix));
      Status := OK;
   end Decode_Clipboard_Request;

   procedure Encode_Clipboard_Data
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Clip_Type     : Clipboard_Type;
      Payload       : Byte_Array;
      Written       : out Natural;
      Status        : out Codec_Status)
   is
      Prefix : constant Natural := (if Use_Selection then 4 else 0);
      Fixed  : constant Natural := Msg_Header_Bytes + Prefix + 4;
   begin
      Buf := [others => 0];
      Written := 0;
      if Buf'Length < Fixed
        or else Payload'Length > Buf'Length - Fixed
        or else Payload'Length > Max_Message_Bytes - (Prefix + 4)
      then
         Status := Buffer_Too_Small;
         return;
      end if;
      declare
         Body_Sz : constant Natural := Prefix + 4 + Payload'Length;
         Total   : constant Natural := Fixed + Payload'Length;
      begin
         Encode_Msg_Header (Buf, 0, Msg_Clipboard, Unsigned_32 (Body_Sz), Status);
         if Status /= OK then
            return;
         end if;
         if Use_Selection then
            Buf (Msg_Header_Bytes) := Unsigned_8 (Selection);
         end if;
         Put_U32 (Buf, Msg_Header_Bytes + Prefix, Unsigned_32 (Clip_Type));
         for I in 0 .. Payload'Length - 1 loop
            Buf (Fixed + I) := Payload (I);
         end loop;
         Written := Total;
         Status := OK;
      end;
   end Encode_Clipboard_Data;

   procedure Decode_Clipboard_Data
     (Body_Buf      : Byte_Array;
      Body_Len      : Natural;
      Use_Selection : Boolean;
      Selection     : out Selection_ID;
      Clip_Type     : out Clipboard_Type;
      Data_Start    : out Natural;
      Data_Len      : out Natural;
      Status        : out Codec_Status)
   is
      Prefix : constant Natural := (if Use_Selection then 4 else 0);
   begin
      Selection := Selection_Clipboard;
      Clip_Type := Clip_None;
      Data_Start := 0;
      Data_Len := 0;
      if Body_Len < Prefix + 4 then
         Status := Too_Short;
         return;
      end if;
      if Use_Selection then
         Selection := Selection_ID (Body_Buf (0));
      end if;
      Clip_Type := Clipboard_Type (Get_U32 (Body_Buf, Prefix));
      Data_Start := Prefix + 4;
      Data_Len := Body_Len - Data_Start;
      Status := OK;
   end Decode_Clipboard_Data;

   procedure Encode_Clipboard_Release
     (Buf           : out Byte_Array;
      Use_Selection : Boolean;
      Selection     : Selection_ID;
      Written       : out Natural;
      Status        : out Codec_Status)
   is
      Body_Sz : constant Natural := (if Use_Selection then 4 else 0);
      Total   : constant Natural := Msg_Header_Bytes + Body_Sz;
   begin
      Buf := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Encode_Msg_Header (Buf, 0, Msg_Clipboard_Release, Unsigned_32 (Body_Sz), Status);
      if Status /= OK then
         return;
      end if;
      if Use_Selection then
         Buf (Msg_Header_Bytes) := Unsigned_8 (Selection);
      end if;
      Written := Total;
      Status := OK;
   end Encode_Clipboard_Release;

   --  VDAgentMonitorsConfig: num_of_monitors[4] flags[4] then array of
   --  VDAgentMonConfig (height[4], width[4], depth[4], x[4], y[4] = 20 bytes).
   procedure Decode_Monitors_Config
     (Body_Buf : Byte_Array;
      Body_Len : Natural;
      Primary  : out Monitor_Rect;
      Status   : out Codec_Status)
   is
      Num : Unsigned_32;
   begin
      Primary := (others => <>);
      if Body_Len < 8 then
         Status := Too_Short;
         return;
      end if;
      Num := Get_U32 (Body_Buf, 0);
      if Num = 0 or else Body_Len < 28 then
         Status := Malformed_Payload;
         return;
      end if;
      Primary :=
        (Height => Get_U32 (Body_Buf, 8),
         Width  => Get_U32 (Body_Buf, 12),
         Depth  => Get_U32 (Body_Buf, 16),
         X      => Get_U32 (Body_Buf, 20),
         Y      => Get_U32 (Body_Buf, 24));
      Status := OK;
   end Decode_Monitors_Config;

end CuBit.VDAgent_Codec;
