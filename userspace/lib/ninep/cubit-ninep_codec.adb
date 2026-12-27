------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.NineP_Codec with SPARK_Mode is

   Protocol_Version : constant String := "9P2000.L";

   procedure Put_U16 (Buf : in out Byte_Array; At_Pos : Natural; Val : Unsigned_16)
     with Pre => Buf'First = 0 and then Buf'Length >= 2 and then At_Pos <= Buf'Length - 2
   is
   begin
      Buf (At_Pos)     := Unsigned_8 (Val and 16#FF#);
      Buf (At_Pos + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
   end Put_U16;

   procedure Put_U32 (Buf : in out Byte_Array; At_Pos : Natural; Val : Unsigned_32)
     with Pre => Buf'First = 0 and then Buf'Length >= 4 and then At_Pos <= Buf'Length - 4
   is
   begin
      Buf (At_Pos)     := Unsigned_8 (Val and 16#FF#);
      Buf (At_Pos + 1) := Unsigned_8 (Shift_Right (Val, 8) and 16#FF#);
      Buf (At_Pos + 2) := Unsigned_8 (Shift_Right (Val, 16) and 16#FF#);
      Buf (At_Pos + 3) := Unsigned_8 (Shift_Right (Val, 24) and 16#FF#);
   end Put_U32;

   procedure Put_U64 (Buf : in out Byte_Array; At_Pos : Natural; Val : Unsigned_64)
     with Pre => Buf'First = 0 and then Buf'Length >= 8 and then At_Pos <= Buf'Length - 8
   is
   begin
      Put_U32 (Buf, At_Pos, Unsigned_32 (Val and 16#FFFF_FFFF#));
      Put_U32 (Buf, At_Pos + 4, Unsigned_32 (Shift_Right (Val, 32) and 16#FFFF_FFFF#));
   end Put_U64;

   procedure Put_String (Buf : in out Byte_Array; At_Pos : Natural; Text : String)
     with Pre => Buf'First = 0
            and then Text'Length <= Max_Name_Bytes
            and then Buf'Length >= 2 + Text'Length
            and then At_Pos <= Buf'Length - (2 + Text'Length)
   is
   begin
      Put_U16 (Buf, At_Pos, Unsigned_16 (Text'Length));
      for I in 0 .. Text'Length - 1 loop
         Buf (At_Pos + 2 + I) := Unsigned_8 (Character'Pos (Text (Text'First + I)));
      end loop;
   end Put_String;

   function Get_U16 (Buf : Byte_Array; At_Pos : Natural) return Unsigned_16 is
     (Unsigned_16 (Buf (At_Pos))
      or Shift_Left (Unsigned_16 (Buf (At_Pos + 1)), 8))
     with Pre => Buf'First = 0 and then Buf'Length >= 2 and then At_Pos <= Buf'Length - 2;

   function Get_U32 (Buf : Byte_Array; At_Pos : Natural) return Unsigned_32 is
     (Unsigned_32 (Buf (At_Pos))
      or Shift_Left (Unsigned_32 (Buf (At_Pos + 1)), 8)
      or Shift_Left (Unsigned_32 (Buf (At_Pos + 2)), 16)
      or Shift_Left (Unsigned_32 (Buf (At_Pos + 3)), 24))
     with Pre => Buf'First = 0 and then Buf'Length >= 4 and then At_Pos <= Buf'Length - 4;

   function Get_U64 (Buf : Byte_Array; At_Pos : Natural) return Unsigned_64 is
     (Unsigned_64 (Get_U32 (Buf, At_Pos))
      or Shift_Left (Unsigned_64 (Get_U32 (Buf, At_Pos + 4)), 32))
     with Pre => Buf'First = 0 and then Buf'Length >= 8 and then At_Pos <= Buf'Length - 8;

   function Get_Qid (Buf : Byte_Array; At_Pos : Natural) return Qid is
     ((Kind    => Buf (At_Pos),
       Version => Get_U32 (Buf, At_Pos + 1),
       Path    => Get_U64 (Buf, At_Pos + 5)))
     with Pre => Buf'First = 0 and then Buf'Length >= Qid_Bytes and then At_Pos <= Buf'Length - Qid_Bytes;

   procedure Write_Header
     (Buf   : in out Byte_Array;
      Total : Natural;
      Kind  : Message_Kind;
      Tag   : Tag_ID)
     with Pre => Buf'First = 0
            and then Total >= Header_Bytes
            and then Total <= Buf'Length
   is
   begin
      Put_U32 (Buf, 0, Unsigned_32 (Total));
      Buf (4) := Unsigned_8 (Message_Kind'Enum_Rep (Kind));
      Put_U16 (Buf, 5, Unsigned_16 (Tag));
   end Write_Header;

   procedure Decode_Opcode (Raw : Unsigned_8; Kind : out Message_Kind; Valid : out Boolean) is
   begin
      Valid := True;
      case Raw is
         when 7   => Kind := Msg_Rlerror;
         when 8   => Kind := Msg_Tstatfs;
         when 9   => Kind := Msg_Rstatfs;
         when 12  => Kind := Msg_Tlopen;
         when 13  => Kind := Msg_Rlopen;
         when 14  => Kind := Msg_Tlcreate;
         when 15  => Kind := Msg_Rlcreate;
         when 24  => Kind := Msg_Tgetattr;
         when 25  => Kind := Msg_Rgetattr;
         when 26  => Kind := Msg_Tsetattr;
         when 27  => Kind := Msg_Rsetattr;
         when 40  => Kind := Msg_Treaddir;
         when 41  => Kind := Msg_Rreaddir;
         when 50  => Kind := Msg_Tfsync;
         when 51  => Kind := Msg_Rfsync;
         when 72  => Kind := Msg_Tmkdir;
         when 73  => Kind := Msg_Rmkdir;
         when 74  => Kind := Msg_Trenameat;
         when 75  => Kind := Msg_Rrenameat;
         when 76  => Kind := Msg_Tunlinkat;
         when 77  => Kind := Msg_Runlinkat;
         when 100 => Kind := Msg_Tversion;
         when 101 => Kind := Msg_Rversion;
         when 104 => Kind := Msg_Tattach;
         when 105 => Kind := Msg_Rattach;
         when 110 => Kind := Msg_Twalk;
         when 111 => Kind := Msg_Rwalk;
         when 116 => Kind := Msg_Tread;
         when 117 => Kind := Msg_Rread;
         when 118 => Kind := Msg_Twrite;
         when 119 => Kind := Msg_Rwrite;
         when 120 => Kind := Msg_Tclunk;
         when 121 => Kind := Msg_Rclunk;
         when others =>
            Kind  := Msg_Rlerror;
            Valid := False;
      end case;
   end Decode_Opcode;

   procedure Decode_Header
     (Buf    : Byte_Array;
      Len    : Natural;
      Hdr    : out Header;
      Status : out Codec_Status)
   is
      Raw_Size : Unsigned_32;
      Op_OK    : Boolean;
   begin
      Hdr := (others => <>);
      if Len < Header_Bytes then
         Status := Too_Short;
         return;
      end if;
      Raw_Size := Get_U32 (Buf, 0);
      if Raw_Size < Header_Bytes
        or else Raw_Size > Unsigned_32 (Max_Message_Bytes)
        or else Natural (Raw_Size) > Len
      then
         Status := Length_Mismatch;
         return;
      end if;
      Decode_Opcode (Buf (4), Hdr.Kind, Op_OK);
      if not Op_OK then
         Status := Bad_Opcode;
         return;
      end if;
      Hdr.Size := Natural (Raw_Size);
      Hdr.Tag  := Tag_ID (Get_U16 (Buf, 5));
      Status   := OK;
   end Decode_Header;

   procedure Expect_Reply
     (Buf      : Byte_Array;
      Len      : Natural;
      Expected : Message_Kind;
      Tag      : Tag_ID;
      Hdr      : out Header;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
     with Pre  => Buf'First = 0 and then Len <= Buf'Length,
          Post => (if Status = OK then
                     Hdr.Size >= Header_Bytes
                       and then Hdr.Size <= Len
                       and then Hdr.Kind = Expected
                       and then Hdr.Tag = Tag)
   is
   begin
      Errno := 0;
      Decode_Header (Buf, Len, Hdr, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Tag /= Tag then
         Status := Tag_Mismatch;
         return;
      end if;
      if Hdr.Kind = Msg_Rlerror then
         if Hdr.Size /= Header_Bytes + 4 then
            Status := Malformed_Payload;
         else
            Errno  := POSIX_Errno (Get_U32 (Buf, Header_Bytes));
            Status := Remote_Error;
         end if;
         return;
      end if;
      if Hdr.Kind /= Expected then
         Status := Bad_Opcode;
         return;
      end if;
      Status := OK;
   end Expect_Reply;

   procedure Decode_Rlerror
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
   begin
      Errno := 0;
      Decode_Header (Buf, Len, Hdr, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Tag /= Tag then
         Status := Tag_Mismatch;
         return;
      end if;
      if Hdr.Kind /= Msg_Rlerror then
         Status := Bad_Opcode;
         return;
      end if;
      if Hdr.Size /= Header_Bytes + 4 then
         Status := Malformed_Payload;
         return;
      end if;
      Errno  := POSIX_Errno (Get_U32 (Buf, Header_Bytes));
      Status := OK;
   end Decode_Rlerror;

   procedure Encode_Tversion
     (Buf     : out Byte_Array;
      Msize   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 4 + 2 + Protocol_Version'Length;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tversion, No_Tag);
      Put_U32 (Buf, Header_Bytes, Msize);
      Put_String (Buf, Header_Bytes + 4, Protocol_Version);
      Written := Total;
      Status  := OK;
   end Encode_Tversion;

   procedure Decode_Rversion
     (Buf    : Byte_Array;
      Len    : Natural;
      Msize  : out Unsigned_32;
      Status : out Codec_Status)
   is
      Hdr      : Header;
      Ver_Len  : Natural;
      Expected : constant Natural := Protocol_Version'Length;
   begin
      Msize := 0;
      Decode_Header (Buf, Len, Hdr, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Tag /= No_Tag then
         Status := Tag_Mismatch;
         return;
      end if;
      if Hdr.Kind /= Msg_Rversion then
         Status := Bad_Opcode;
         return;
      end if;
      if Hdr.Size < Header_Bytes + 6 then
         Status := Malformed_Payload;
         return;
      end if;
      Ver_Len := Natural (Get_U16 (Buf, Header_Bytes + 4));
      if Ver_Len /= Expected or else Hdr.Size /= Header_Bytes + 6 + Ver_Len then
         Status := Protocol_Mismatch;
         return;
      end if;
      for I in 0 .. Expected - 1 loop
         if Buf (Header_Bytes + 6 + I) /=
           Unsigned_8 (Character'Pos (Protocol_Version (Protocol_Version'First + I)))
         then
            Status := Protocol_Mismatch;
            return;
         end if;
      end loop;
      Msize := Get_U32 (Buf, Header_Bytes);
      if Msize < Min_Msize then
         Status := Protocol_Mismatch;
         return;
      end if;
      Status := OK;
   end Decode_Rversion;

   procedure Encode_Tattach
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Aname   : String;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : Natural;
      Pos   : Natural;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Aname'Length > Max_Name_Bytes then
         Status := Invalid_Name;
         return;
      end if;
      --  fid[4] afid[4] uname[2+0] aname[2+len] n_uname[4]
      Total := Header_Bytes + 4 + 4 + 2 + 2 + Aname'Length + 4;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tattach, Tag);
      Pos := Header_Bytes;
      Put_U32 (Buf, Pos, Unsigned_32 (Fid));
      Pos := Pos + 4;
      Put_U32 (Buf, Pos, Unsigned_32 (No_Fid));
      Pos := Pos + 4;
      Put_U16 (Buf, Pos, 0);   --  empty uname
      Pos := Pos + 2;
      Put_String (Buf, Pos, Aname);
      Pos := Pos + 2 + Aname'Length;
      Put_U32 (Buf, Pos, 0);   --  n_uname = 0
      Written := Total;
      Status  := OK;
   end Encode_Tattach;

   procedure Decode_Rattach
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Root_Qid : out Qid;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
   is
      Hdr : Header;
   begin
      Root_Qid := Empty_Qid;
      Expect_Reply (Buf, Len, Msg_Rattach, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes + Qid_Bytes then
         Status := Malformed_Payload;
         return;
      end if;
      Root_Qid := Get_Qid (Buf, Header_Bytes);
   end Decode_Rattach;

   procedure Encode_Twalk_Clone
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      New_Fid : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 4 + 4 + 2;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Twalk, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U32 (Buf, Header_Bytes + 4, Unsigned_32 (New_Fid));
      Put_U16 (Buf, Header_Bytes + 8, 0);
      Written := Total;
      Status  := OK;
   end Encode_Twalk_Clone;

   procedure Encode_Twalk_Step
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      New_Fid : Fid_ID;
      Name    : String;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : Natural;
   begin
      Buf     := [others => 0];
      Written := 0;
      if not Valid_Component (Name) then
         Status := Invalid_Name;
         return;
      end if;
      Total := Header_Bytes + 4 + 4 + 2 + 2 + Name'Length;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Twalk, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U32 (Buf, Header_Bytes + 4, Unsigned_32 (New_Fid));
      Put_U16 (Buf, Header_Bytes + 8, 1);
      Put_String (Buf, Header_Bytes + 10, Name);
      Written := Total;
      Status  := OK;
   end Encode_Twalk_Step;

   procedure Decode_Rwalk
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Count    : out Natural;
      Last_Qid : out Qid;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
   is
      Hdr   : Header;
      NWQid : Natural;
   begin
      Count    := 0;
      Last_Qid := Empty_Qid;
      Expect_Reply (Buf, Len, Msg_Rwalk, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size < Header_Bytes + 2 then
         Status := Malformed_Payload;
         return;
      end if;
      NWQid := Natural (Get_U16 (Buf, Header_Bytes));
      if NWQid > Max_Walk_Elems or else Hdr.Size /= Header_Bytes + 2 + NWQid * Qid_Bytes then
         Status := Malformed_Payload;
         return;
      end if;
      Count := NWQid;
      if NWQid > 0 then
         Last_Qid := Get_Qid (Buf, Header_Bytes + 2 + (NWQid - 1) * Qid_Bytes);
      end if;
   end Decode_Rwalk;

   procedure Encode_Tlopen
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Flags   : Open_Flags;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 8;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tlopen, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U32 (Buf, Header_Bytes + 4, Unsigned_32 (Flags));
      Written := Total;
      Status  := OK;
   end Encode_Tlopen;

   procedure Decode_Rlopen
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Item_Qid : out Qid;
      IO_Unit  : out Unsigned_32;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
   is
      Hdr : Header;
   begin
      Item_Qid := Empty_Qid;
      IO_Unit  := 0;
      Expect_Reply (Buf, Len, Msg_Rlopen, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes + Qid_Bytes + 4 then
         Status := Malformed_Payload;
         return;
      end if;
      Item_Qid := Get_Qid (Buf, Header_Bytes);
      IO_Unit  := Get_U32 (Buf, Header_Bytes + Qid_Bytes);
   end Decode_Rlopen;

   procedure Encode_Tgetattr
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Mask    : Getattr_Mask := Getattr_Basic;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 12;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tgetattr, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U64 (Buf, Header_Bytes + 4, Unsigned_64 (Mask));
      Written := Total;
      Status  := OK;
   end Encode_Tgetattr;

   procedure Decode_Rgetattr
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Info   : out Attr_Info;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
      P   : constant Natural := Header_Bytes;
   begin
      Info := (others => <>);
      Expect_Reply (Buf, Len, Msg_Rgetattr, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes + 153 then
         Status := Malformed_Payload;
         return;
      end if;
      Info.Valid      := Getattr_Mask (Get_U64 (Buf, P));
      Info.Item_Qid   := Get_Qid (Buf, P + 8);
      Info.Mode       := File_Mode (Get_U32 (Buf, P + 21));
      Info.UID        := Get_U32 (Buf, P + 25);
      Info.GID        := Get_U32 (Buf, P + 29);
      Info.Nlink      := Get_U64 (Buf, P + 33);
      --  rdev at P + 41
      Info.Size       := Get_U64 (Buf, P + 49);
      Info.Blksize    := Get_U64 (Buf, P + 57);
      Info.Blocks     := Get_U64 (Buf, P + 65);
      --  atime at P + 73, P + 81
      Info.Mtime_Sec  := Get_U64 (Buf, P + 89);
      Info.Mtime_Nsec := Get_U64 (Buf, P + 97);
   end Decode_Rgetattr;

   procedure Encode_Tstatfs
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 4;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tstatfs, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Written := Total;
      Status  := OK;
   end Encode_Tstatfs;

   procedure Decode_Rstatfs
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Info   : out Statfs_Info;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
      P   : constant Natural := Header_Bytes;
   begin
      Info := (others => <>);
      Expect_Reply (Buf, Len, Msg_Rstatfs, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes + 60 then
         Status := Malformed_Payload;
         return;
      end if;
      Info.FS_Type    := Get_U32 (Buf, P);
      Info.Block_Size := Get_U32 (Buf, P + 4);
      Info.Blocks     := Get_U64 (Buf, P + 8);
      Info.Bfree      := Get_U64 (Buf, P + 16);
      Info.Bavail     := Get_U64 (Buf, P + 24);
      Info.Files      := Get_U64 (Buf, P + 32);
      Info.Ffree      := Get_U64 (Buf, P + 40);
      Info.FS_ID      := Get_U64 (Buf, P + 48);
      Info.Name_Len   := Get_U32 (Buf, P + 56);
   end Decode_Rstatfs;

   procedure Encode_Tread
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Offset  : Unsigned_64;
      Count   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 16;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tread, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U64 (Buf, Header_Bytes + 4, Offset);
      Put_U32 (Buf, Header_Bytes + 12, Count);
      Written := Total;
      Status  := OK;
   end Encode_Tread;

   procedure Decode_Counted_Data
     (Buf        : Byte_Array;
      Len        : Natural;
      Expected   : Message_Kind;
      Tag        : Tag_ID;
      Data_Start : out Natural;
      Data_Len   : out Natural;
      Errno      : out POSIX_Errno;
      Status     : out Codec_Status)
     with Pre  => Buf'First = 0 and then Len <= Buf'Length,
          Post => (if Status = OK then
                     Data_Start <= Len and then Data_Len <= Len - Data_Start)
   is
      Hdr   : Header;
      Count : Unsigned_32;
   begin
      Data_Start := 0;
      Data_Len   := 0;
      Expect_Reply (Buf, Len, Expected, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size < Header_Bytes + 4 then
         Status := Malformed_Payload;
         return;
      end if;
      Count := Get_U32 (Buf, Header_Bytes);
      if Count > Unsigned_32 (Hdr.Size - (Header_Bytes + 4)) then
         Status := Malformed_Payload;
         return;
      end if;
      if Natural (Count) /= Hdr.Size - (Header_Bytes + 4) then
         Status := Malformed_Payload;
         return;
      end if;
      Data_Start := Header_Bytes + 4;
      Data_Len   := Natural (Count);
   end Decode_Counted_Data;

   procedure Decode_Rread
     (Buf        : Byte_Array;
      Len        : Natural;
      Tag        : Tag_ID;
      Data_Start : out Natural;
      Data_Len   : out Natural;
      Errno      : out POSIX_Errno;
      Status     : out Codec_Status)
   is
   begin
      Decode_Counted_Data (Buf, Len, Msg_Rread, Tag, Data_Start, Data_Len, Errno, Status);
   end Decode_Rread;

   procedure Encode_Treaddir
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Offset  : Unsigned_64;
      Count   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 16;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Treaddir, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U64 (Buf, Header_Bytes + 4, Offset);
      Put_U32 (Buf, Header_Bytes + 12, Count);
      Written := Total;
      Status  := OK;
   end Encode_Treaddir;

   procedure Decode_Rreaddir
     (Buf        : Byte_Array;
      Len        : Natural;
      Tag        : Tag_ID;
      Data_Start : out Natural;
      Data_Len   : out Natural;
      Errno      : out POSIX_Errno;
      Status     : out Codec_Status)
   is
   begin
      Decode_Counted_Data (Buf, Len, Msg_Rreaddir, Tag, Data_Start, Data_Len, Errno, Status);
   end Decode_Rreaddir;

   procedure Next_Dir_Entry
     (Buf      : Byte_Array;
      Pos      : in out Natural;
      Data_End : Natural;
      Entry_Ok : out Boolean;
      Item     : out Dir_Entry;
      Status   : out Codec_Status)
   is
      Fixed_Bytes : constant := Qid_Bytes + 8 + 1 + 2;  --  24 bytes before name
      N_Len       : Natural;
   begin
      Entry_Ok := False;
      Item     := (others => <>);
      if Pos = Data_End then
         Status := OK;
         return;
      end if;
      if Data_End - Pos < Fixed_Bytes then
         Status := Malformed_Payload;
         return;
      end if;
      N_Len := Natural (Get_U16 (Buf, Pos + Qid_Bytes + 9));
      if N_Len = 0 or else N_Len > Max_Name_Bytes
        or else N_Len > Data_End - Pos - Fixed_Bytes
      then
         Status := Malformed_Payload;
         return;
      end if;
      Item.Item_Qid    := Get_Qid (Buf, Pos);
      Item.Next_Offset := Get_U64 (Buf, Pos + Qid_Bytes);
      Item.D_Type      := Buf (Pos + Qid_Bytes + 8);
      Item.Name_Len    := N_Len;
      for I in 1 .. N_Len loop
         Item.Name (I) := Character'Val (Buf (Pos + Fixed_Bytes + I - 1));
      end loop;
      Pos      := Pos + Fixed_Bytes + N_Len;
      Entry_Ok := True;
      Status   := OK;
   end Next_Dir_Entry;

   procedure Encode_Twrite
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Offset  : Unsigned_64;
      Data    : Byte_Array;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Fixed : constant Natural := Header_Bytes + 16;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Fixed or else Data'Length > Buf'Length - Fixed then
         Status := Buffer_Too_Small;
         return;
      end if;
      declare
         Total : constant Natural := Fixed + Data'Length;
      begin
         Write_Header (Buf, Total, Msg_Twrite, Tag);
         Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
         Put_U64 (Buf, Header_Bytes + 4, Offset);
         Put_U32 (Buf, Header_Bytes + 12, Unsigned_32 (Data'Length));
         for I in 0 .. Data'Length - 1 loop
            Buf (Fixed + I) := Data (I);
         end loop;
         Written := Total;
         Status  := OK;
      end;
   end Encode_Twrite;

   procedure Decode_Rwrite
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Count  : out Unsigned_32;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
   begin
      Count := 0;
      Expect_Reply (Buf, Len, Msg_Rwrite, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes + 4 then
         Status := Malformed_Payload;
         return;
      end if;
      Count := Get_U32 (Buf, Header_Bytes);
   end Decode_Rwrite;

   procedure Encode_Tclunk
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 4;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tclunk, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Written := Total;
      Status  := OK;
   end Encode_Tclunk;

   procedure Decode_Rclunk
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
   begin
      Expect_Reply (Buf, Len, Msg_Rclunk, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes then
         Status := Malformed_Payload;
      end if;
   end Decode_Rclunk;

   procedure Encode_Tlcreate
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Name    : String;
      Flags   : Open_Flags;
      Mode    : File_Mode;
      GID     : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
   is
   begin
      Buf     := [others => 0];
      Written := 0;
      if not Valid_Component (Name) then
         Status := Invalid_Name;
         return;
      end if;
      declare
         Total : constant Natural := Header_Bytes + 4 + 2 + Name'Length + 12;
         Pos   : Natural := Header_Bytes;
      begin
         if Buf'Length < Total then
            Status := Buffer_Too_Small;
            return;
         end if;
         Write_Header (Buf, Total, Msg_Tlcreate, Tag);
         Put_U32 (Buf, Pos, Unsigned_32 (Fid));
         Pos := Pos + 4;
         Put_String (Buf, Pos, Name);
         Pos := Pos + 2 + Name'Length;
         Put_U32 (Buf, Pos, Unsigned_32 (Flags));
         Put_U32 (Buf, Pos + 4, Unsigned_32 (Mode));
         Put_U32 (Buf, Pos + 8, GID);
         Written := Total;
         Status  := OK;
      end;
   end Encode_Tlcreate;

   procedure Decode_Rlcreate
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Item_Qid : out Qid;
      IO_Unit  : out Unsigned_32;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
   is
      Hdr : Header;
   begin
      Item_Qid := Empty_Qid;
      IO_Unit  := 0;
      Expect_Reply (Buf, Len, Msg_Rlcreate, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes + Qid_Bytes + 4 then
         Status := Malformed_Payload;
         return;
      end if;
      Item_Qid := Get_Qid (Buf, Header_Bytes);
      IO_Unit  := Get_U32 (Buf, Header_Bytes + Qid_Bytes);
   end Decode_Rlcreate;

   --  Tsetattr body (9P2000.L): fid[4] valid[4] mode[4] uid[4] gid[4]
   --  size[8] atime_sec[8] atime_nsec[8] mtime_sec[8] mtime_nsec[8] = 60 bytes.
   procedure Encode_Tsetattr_Size
     (Buf      : out Byte_Array;
      Tag      : Tag_ID;
      Fid      : Fid_ID;
      New_Size : Unsigned_64;
      Written  : out Natural;
      Status   : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 60;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tsetattr, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U32 (Buf, Header_Bytes + 4, Unsigned_32 (Setattr_Size));
      Put_U64 (Buf, Header_Bytes + 20, New_Size);
      Written := Total;
      Status  := OK;
   end Encode_Tsetattr_Size;

   procedure Decode_Rsetattr
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
   begin
      Expect_Reply (Buf, Len, Msg_Rsetattr, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes then
         Status := Malformed_Payload;
      end if;
   end Decode_Rsetattr;

   --  Tfsync body: fid[4] datasync[4] = 8 bytes.
   procedure Encode_Tfsync
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
   is
      Total : constant Natural := Header_Bytes + 8;
   begin
      Buf     := [others => 0];
      Written := 0;
      if Buf'Length < Total then
         Status := Buffer_Too_Small;
         return;
      end if;
      Write_Header (Buf, Total, Msg_Tfsync, Tag);
      Put_U32 (Buf, Header_Bytes, Unsigned_32 (Fid));
      Put_U32 (Buf, Header_Bytes + 4, 0);
      Written := Total;
      Status  := OK;
   end Encode_Tfsync;

   procedure Decode_Rfsync
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
   begin
      Expect_Reply (Buf, Len, Msg_Rfsync, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes then
         Status := Malformed_Payload;
      end if;
   end Decode_Rfsync;

   --  Tmkdir body: dfid[4] name[s] mode[4] gid[4].
   procedure Encode_Tmkdir
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Dir_Fid : Fid_ID;
      Name    : String;
      Mode    : File_Mode;
      GID     : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
   is
   begin
      Buf     := [others => 0];
      Written := 0;
      if not Valid_Component (Name) then
         Status := Invalid_Name;
         return;
      end if;
      declare
         Total : constant Natural := Header_Bytes + 4 + 2 + Name'Length + 8;
         Pos   : Natural := Header_Bytes;
      begin
         if Buf'Length < Total then
            Status := Buffer_Too_Small;
            return;
         end if;
         Write_Header (Buf, Total, Msg_Tmkdir, Tag);
         Put_U32 (Buf, Pos, Unsigned_32 (Dir_Fid));
         Pos := Pos + 4;
         Put_String (Buf, Pos, Name);
         Pos := Pos + 2 + Name'Length;
         Put_U32 (Buf, Pos, Unsigned_32 (Mode));
         Put_U32 (Buf, Pos + 4, GID);
         Written := Total;
         Status  := OK;
      end;
   end Encode_Tmkdir;

   procedure Decode_Rmkdir
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Item_Qid : out Qid;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
   is
      Hdr : Header;
   begin
      Item_Qid := Empty_Qid;
      Expect_Reply (Buf, Len, Msg_Rmkdir, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes + Qid_Bytes then
         Status := Malformed_Payload;
         return;
      end if;
      Item_Qid := Get_Qid (Buf, Header_Bytes);
   end Decode_Rmkdir;

   --  Tunlinkat body: dirfd[4] name[s] flags[4].
   procedure Encode_Tunlinkat
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Dir_Fid : Fid_ID;
      Name    : String;
      Flags   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
   is
   begin
      Buf     := [others => 0];
      Written := 0;
      if not Valid_Component (Name) then
         Status := Invalid_Name;
         return;
      end if;
      declare
         Total : constant Natural := Header_Bytes + 4 + 2 + Name'Length + 4;
         Pos   : Natural := Header_Bytes;
      begin
         if Buf'Length < Total then
            Status := Buffer_Too_Small;
            return;
         end if;
         Write_Header (Buf, Total, Msg_Tunlinkat, Tag);
         Put_U32 (Buf, Pos, Unsigned_32 (Dir_Fid));
         Pos := Pos + 4;
         Put_String (Buf, Pos, Name);
         Pos := Pos + 2 + Name'Length;
         Put_U32 (Buf, Pos, Flags);
         Written := Total;
         Status  := OK;
      end;
   end Encode_Tunlinkat;

   procedure Decode_Runlinkat
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
   begin
      Expect_Reply (Buf, Len, Msg_Runlinkat, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes then
         Status := Malformed_Payload;
      end if;
   end Decode_Runlinkat;

   --  Trenameat body: olddirfid[4] oldname[s] newdirfid[4] newname[s].
   procedure Encode_Trenameat
     (Buf         : out Byte_Array;
      Tag         : Tag_ID;
      Old_Dir_Fid : Fid_ID;
      Old_Name    : String;
      New_Dir_Fid : Fid_ID;
      New_Name    : String;
      Written     : out Natural;
      Status      : out Codec_Status)
   is
   begin
      Buf     := [others => 0];
      Written := 0;
      if not Valid_Component (Old_Name) or else not Valid_Component (New_Name) then
         Status := Invalid_Name;
         return;
      end if;
      declare
         Total : constant Natural :=
           Header_Bytes + 4 + 2 + Old_Name'Length + 4 + 2 + New_Name'Length;
         Pos   : Natural := Header_Bytes;
      begin
         if Buf'Length < Total then
            Status := Buffer_Too_Small;
            return;
         end if;
         Write_Header (Buf, Total, Msg_Trenameat, Tag);
         Put_U32 (Buf, Pos, Unsigned_32 (Old_Dir_Fid));
         Pos := Pos + 4;
         Put_String (Buf, Pos, Old_Name);
         Pos := Pos + 2 + Old_Name'Length;
         Put_U32 (Buf, Pos, Unsigned_32 (New_Dir_Fid));
         Pos := Pos + 4;
         Put_String (Buf, Pos, New_Name);
         Written := Total;
         Status  := OK;
      end;
   end Encode_Trenameat;

   procedure Decode_Rrenameat
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
   is
      Hdr : Header;
   begin
      Expect_Reply (Buf, Len, Msg_Rrenameat, Tag, Hdr, Errno, Status);
      if Status /= OK then
         return;
      end if;
      if Hdr.Size /= Header_Bytes then
         Status := Malformed_Payload;
      end if;
   end Decode_Rrenameat;

end CuBit.NineP_Codec;
