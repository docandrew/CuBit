------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  SPARK-verified zero-heap 9P2000.L binary wire codec for virtio-9p.drv.
--
--  @description
--  Implements the 9P2000.L protocol messages exchanged over VirtIO-9P with
--  QEMU/KVM/UTM host folder shares (@vmhost). Pure integer arithmetic, fixed
--  static bounds, fail-closed decoding, and strict path-component validation
--  (rejects empty, ".", "..", '/', NUL, and control characters).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.NineP_Codec with Pure, SPARK_Mode is

   Header_Bytes : constant := 7;
   Qid_Bytes    : constant := 13;

   Max_Message_Bytes : constant := 131_072;   --  128 KiB negotiated msize cap
   Min_Msize         : constant := 4_096;
   Max_Name_Bytes    : constant := 255;
   Max_Walk_Elems    : constant := 16;

   subtype Buffer_Index is Natural range 0 .. Max_Message_Bytes - 1;
   type Byte_Array is array (Buffer_Index range <>) of Unsigned_8;

   --  Strong domain types (never mix fids, tags, errnos, or sizes).
   type Fid_ID is new Unsigned_32;
   No_Fid : constant Fid_ID := 16#FFFF_FFFF#;

   type Tag_ID is new Unsigned_16;
   No_Tag : constant Tag_ID := 16#FFFF#;

   type POSIX_Errno is new Unsigned_32;
   type Open_Flags is new Unsigned_32;
   type File_Mode is new Unsigned_32;
   type Getattr_Mask is new Unsigned_64;
   type Setattr_Mask is new Unsigned_32;

   --  9P2000.L open flags (Linux DOTL values).
   Dotl_Rdonly    : constant Open_Flags := 16#0000_0000#;
   Dotl_Wronly    : constant Open_Flags := 16#0000_0001#;
   Dotl_Rdwr      : constant Open_Flags := 16#0000_0002#;
   Dotl_Directory : constant Open_Flags := 16#0001_0000#;

   --  9P2000.L getattr / setattr masks.
   Getattr_Basic : constant Getattr_Mask := 16#0000_07FF#;
   Setattr_Size  : constant Setattr_Mask := 16#0000_0008#;

   --  9P2000.L unlinkat flag.
   At_Removedir : constant Unsigned_32 := 16#0000_0200#;

   --  9P2000.L wire message opcodes.
   type Message_Kind is
     (Msg_Rlerror,
      Msg_Tstatfs,
      Msg_Rstatfs,
      Msg_Tlopen,
      Msg_Rlopen,
      Msg_Tlcreate,
      Msg_Rlcreate,
      Msg_Tgetattr,
      Msg_Rgetattr,
      Msg_Tsetattr,
      Msg_Rsetattr,
      Msg_Treaddir,
      Msg_Rreaddir,
      Msg_Tfsync,
      Msg_Rfsync,
      Msg_Tmkdir,
      Msg_Rmkdir,
      Msg_Trenameat,
      Msg_Rrenameat,
      Msg_Tunlinkat,
      Msg_Runlinkat,
      Msg_Tversion,
      Msg_Rversion,
      Msg_Tattach,
      Msg_Rattach,
      Msg_Twalk,
      Msg_Rwalk,
      Msg_Tread,
      Msg_Rread,
      Msg_Twrite,
      Msg_Rwrite,
      Msg_Tclunk,
      Msg_Rclunk);

   for Message_Kind use
     (Msg_Rlerror   => 7,
      Msg_Tstatfs   => 8,
      Msg_Rstatfs   => 9,
      Msg_Tlopen    => 12,
      Msg_Rlopen    => 13,
      Msg_Tlcreate  => 14,
      Msg_Rlcreate  => 15,
      Msg_Tgetattr  => 24,
      Msg_Rgetattr  => 25,
      Msg_Tsetattr  => 26,
      Msg_Rsetattr  => 27,
      Msg_Treaddir  => 40,
      Msg_Rreaddir  => 41,
      Msg_Tfsync    => 50,
      Msg_Rfsync    => 51,
      Msg_Tmkdir    => 72,
      Msg_Rmkdir    => 73,
      Msg_Trenameat => 74,
      Msg_Rrenameat => 75,
      Msg_Tunlinkat => 76,
      Msg_Runlinkat => 77,
      Msg_Tversion  => 100,
      Msg_Rversion  => 101,
      Msg_Tattach   => 104,
      Msg_Rattach   => 105,
      Msg_Twalk     => 110,
      Msg_Rwalk     => 111,
      Msg_Tread     => 116,
      Msg_Rread     => 117,
      Msg_Twrite    => 118,
      Msg_Rwrite    => 119,
      Msg_Tclunk    => 120,
      Msg_Rclunk    => 121);

   --  Qid type bits.
   Qid_Dir     : constant Unsigned_8 := 16#80#;
   Qid_Append  : constant Unsigned_8 := 16#40#;
   Qid_Excl    : constant Unsigned_8 := 16#20#;
   Qid_Symlink : constant Unsigned_8 := 16#02#;
   Qid_File    : constant Unsigned_8 := 16#00#;

   type Qid is record
      Kind    : Unsigned_8  := Qid_File;
      Version : Unsigned_32 := 0;
      Path    : Unsigned_64 := 0;
   end record;

   Empty_Qid : constant Qid := (others => <>);

   type Codec_Status is
     (OK,
      Buffer_Too_Small,
      Invalid_Name,
      Too_Short,
      Length_Mismatch,
      Bad_Opcode,
      Tag_Mismatch,
      Protocol_Mismatch,
      Remote_Error,
      Malformed_Payload);

   type Header is record
      Size : Natural      := 0;
      Kind : Message_Kind := Msg_Rlerror;
      Tag  : Tag_ID       := 0;
   end record;

   subtype Name_Length is Natural range 0 .. Max_Name_Bytes;
   subtype Name_Buffer is String (1 .. Max_Name_Bytes);

   type Statfs_Info is record
      FS_Type    : Unsigned_32 := 0;
      Block_Size : Unsigned_32 := 0;
      Blocks     : Unsigned_64 := 0;
      Bfree      : Unsigned_64 := 0;
      Bavail     : Unsigned_64 := 0;
      Files      : Unsigned_64 := 0;
      Ffree      : Unsigned_64 := 0;
      FS_ID      : Unsigned_64 := 0;
      Name_Len   : Unsigned_32 := 0;
   end record;

   type Attr_Info is record
      Valid      : Getattr_Mask := 0;
      Item_Qid   : Qid          := Empty_Qid;
      Mode       : File_Mode    := 0;
      UID        : Unsigned_32  := 0;
      GID        : Unsigned_32  := 0;
      Nlink      : Unsigned_64  := 0;
      Size       : Unsigned_64  := 0;
      Blksize    : Unsigned_64  := 0;
      Blocks     : Unsigned_64  := 0;
      Mtime_Sec  : Unsigned_64  := 0;
      Mtime_Nsec : Unsigned_64  := 0;
   end record;

   type Dir_Entry is record
      Item_Qid    : Qid         := Empty_Qid;
      Next_Offset : Unsigned_64 := 0;
      D_Type      : Unsigned_8  := 0;
      Name        : Name_Buffer := [others => ' '];
      Name_Len    : Name_Length := 0;
   end record;

   --  Strict single path component check: nonempty, bounded, no '/', NUL,
   --  control bytes, ".", or "..".
   function Valid_Component (Name : String) return Boolean is
     (Name'Length in 1 .. Max_Name_Bytes
        and then Name /= "."
        and then Name /= ".."
        and then (for all C of Name =>
                    Character'Pos (C) >= 16#20#
                      and then Character'Pos (C) /= 16#7F#
                      and then C /= '/'));

   --  Parse and validate the 7-byte 9P message header.
   procedure Decode_Header
     (Buf     : Byte_Array;
      Len     : Natural;
      Hdr     : out Header;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0
            and then Len <= Buf'Length,
          Post => (if Status = OK then Hdr.Size >= Header_Bytes and then Hdr.Size <= Len);

   --  Decode an Rlerror response (expected when Hdr.Kind = Msg_Rlerror).
   procedure Decode_Rlerror
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tversion / Rversion ("9P2000.L").
   procedure Encode_Tversion
     (Buf     : out Byte_Array;
      Msize   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rversion
     (Buf     : Byte_Array;
      Len     : Natural;
      Msize   : out Unsigned_32;
      Status  : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tattach / Rattach (aname is optional, e.g. "" for virtio-9p default root).
   procedure Encode_Tattach
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Aname   : String;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rattach
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Root_Qid : out Qid;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Twalk (clone Fid -> New_Fid with 0 components, or step 1 validated component).
   procedure Encode_Twalk_Clone
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      New_Fid : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Encode_Twalk_Step
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      New_Fid : Fid_ID;
      Name    : String;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rwalk
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Count    : out Natural;
      Last_Qid : out Qid;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
     with Pre  => Buf'First = 0 and then Len <= Buf'Length,
          Post => (if Status = OK then Count <= Max_Walk_Elems);

   --  Tlopen / Rlopen.
   procedure Encode_Tlopen
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Flags   : Open_Flags;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rlopen
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Item_Qid : out Qid;
      IO_Unit  : out Unsigned_32;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tgetattr / Rgetattr.
   procedure Encode_Tgetattr
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Mask    : Getattr_Mask := Getattr_Basic;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rgetattr
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Info   : out Attr_Info;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tstatfs / Rstatfs.
   procedure Encode_Tstatfs
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rstatfs
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Info   : out Statfs_Info;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tread / Rread (zero-copy payload slice bounds into Buf).
   procedure Encode_Tread
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Offset  : Unsigned_64;
      Count   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rread
     (Buf        : Byte_Array;
      Len        : Natural;
      Tag        : Tag_ID;
      Data_Start : out Natural;
      Data_Len   : out Natural;
      Errno      : out POSIX_Errno;
      Status     : out Codec_Status)
     with Pre  => Buf'First = 0 and then Len <= Buf'Length,
          Post => (if Status = OK then
                     Data_Start <= Len and then Data_Len <= Len - Data_Start);

   --  Treaddir / Rreaddir + streaming directory entry decoder.
   procedure Encode_Treaddir
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Offset  : Unsigned_64;
      Count   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rreaddir
     (Buf        : Byte_Array;
      Len        : Natural;
      Tag        : Tag_ID;
      Data_Start : out Natural;
      Data_Len   : out Natural;
      Errno      : out POSIX_Errno;
      Status     : out Codec_Status)
     with Pre  => Buf'First = 0 and then Len <= Buf'Length,
          Post => (if Status = OK then
                     Data_Start <= Len and then Data_Len <= Len - Data_Start);

   procedure Next_Dir_Entry
     (Buf      : Byte_Array;
      Pos      : in out Natural;
      Data_End : Natural;
      Entry_Ok : out Boolean;
      Item     : out Dir_Entry;
      Status   : out Codec_Status)
     with Pre  => Buf'First = 0
            and then Data_End <= Buf'Length
            and then Pos <= Data_End,
          Post => Pos <= Data_End
            and then (if Entry_Ok then Status = OK and then Pos > Pos'Old);

   --  Twrite / Rwrite (for opt-in read-write host shares).
   procedure Encode_Twrite
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Offset  : Unsigned_64;
      Data    : Byte_Array;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0 and then Data'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rwrite
     (Buf     : Byte_Array;
      Len     : Natural;
      Tag     : Tag_ID;
      Count   : out Unsigned_32;
      Errno   : out POSIX_Errno;
      Status  : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tclunk / Rclunk.
   procedure Encode_Tclunk
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rclunk
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tlcreate / Rlcreate (opt-in read-write host shares).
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
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rlcreate
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Item_Qid : out Qid;
      IO_Unit  : out Unsigned_32;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tsetattr (size truncation) / Rsetattr.
   procedure Encode_Tsetattr_Size
     (Buf      : out Byte_Array;
      Tag      : Tag_ID;
      Fid      : Fid_ID;
      New_Size : Unsigned_64;
      Written  : out Natural;
      Status   : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rsetattr
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tfsync / Rfsync.
   procedure Encode_Tfsync
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Fid     : Fid_ID;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rfsync
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tmkdir / Rmkdir.
   procedure Encode_Tmkdir
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Dir_Fid : Fid_ID;
      Name    : String;
      Mode    : File_Mode;
      GID     : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rmkdir
     (Buf      : Byte_Array;
      Len      : Natural;
      Tag      : Tag_ID;
      Item_Qid : out Qid;
      Errno    : out POSIX_Errno;
      Status   : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Tunlinkat / Runlinkat.
   procedure Encode_Tunlinkat
     (Buf     : out Byte_Array;
      Tag     : Tag_ID;
      Dir_Fid : Fid_ID;
      Name    : String;
      Flags   : Unsigned_32;
      Written : out Natural;
      Status  : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Runlinkat
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

   --  Trenameat / Rrenameat.
   procedure Encode_Trenameat
     (Buf         : out Byte_Array;
      Tag         : Tag_ID;
      Old_Dir_Fid : Fid_ID;
      Old_Name    : String;
      New_Dir_Fid : Fid_ID;
      New_Name    : String;
      Written     : out Natural;
      Status      : out Codec_Status)
     with Pre  => Buf'First = 0,
          Post => Written <= Buf'Length;

   procedure Decode_Rrenameat
     (Buf    : Byte_Array;
      Len    : Natural;
      Tag    : Tag_ID;
      Errno  : out POSIX_Errno;
      Status : out Codec_Status)
     with Pre => Buf'First = 0 and then Len <= Buf'Length;

end CuBit.NineP_Codec;
