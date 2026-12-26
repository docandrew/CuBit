------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
package body CuBit.Filesystems with
   SPARK_Mode => On
is
   use type CuBit.Messages.Protocol_Flags;
   use type CuBit.Messages.IPC_Flags;

   OPEN_ACCESS_MASK : constant Open_Options := 3;
   SUPPORTED_OPEN_OPTIONS : constant Open_Options :=
     OPEN_ACCESS_MASK or OPEN_CREATE or OPEN_TRUNCATE or OPEN_EXCLUSIVE or
     OPEN_DENY_SHARING;

   function Transfer_Message
     (label     : Unsigned_32;
      word0     : Unsigned_64;
      byteCount : Unsigned_64) return CuBit.Messages.Message;

   function Transfer_Message
     (label     : Unsigned_32;
      word0     : Unsigned_64;
      byteCount : Unsigned_64) return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => label, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => word0,
                      1 => 0,
                      2 => byteCount,
                      3 => 0), senderDomain => <>);
   end Transfer_Message;

   function Valid_Open_Options (options : Open_Options) return Boolean is
      accessMode : constant Open_Options := options and OPEN_ACCESS_MASK;
   begin
      return (options and not SUPPORTED_OPEN_OPTIONS) = 0 and then
        accessMode /= OPEN_ACCESS_MASK and then
        ((options and OPEN_EXCLUSIVE) = 0 or else
         ((options and OPEN_CREATE) /= 0 and then
          (options and OPEN_TRUNCATE) = 0)) and then
        ((options and (OPEN_TRUNCATE or OPEN_DENY_SHARING)) = 0 or else
         accessMode in OPEN_WRITE_ONLY | OPEN_READ_WRITE);
   end Valid_Open_Options;

   function Requests_Write (options : Open_Options) return Boolean is
      accessMode : constant Open_Options := options and OPEN_ACCESS_MASK;
   begin
      return accessMode in OPEN_WRITE_ONLY | OPEN_READ_WRITE;
   end Requests_Write;

   function Requests_Read (options : Open_Options) return Boolean is
      accessMode : constant Open_Options := options and OPEN_ACCESS_MASK;
   begin
      return accessMode = OPEN_READ_ONLY or else
        accessMode = OPEN_READ_WRITE;
   end Requests_Read;

   function Open_Request
     (pathLength : Nonempty_Path_Byte_Count;
      options    : Open_Options := OPEN_READ_ONLY)
      return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => OP_OPEN, length => 4,
                      protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => 0,
                      1 => Unsigned_64 (pathLength),
                      2 => Unsigned_64 (options),
                      3 => 0), senderDomain => <>);
   end Open_Request;

   function Close_Request
     (handle : File_Handle) return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => OP_CLOSE, length => 1,
                      protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => Unsigned_64 (handle), others => 0), senderDomain => <>);
   end Close_Request;

   function Flush_Request
     (handle : File_Handle) return CuBit.Messages.Message
   is
   begin
      return
        (tag => (label => OP_FLUSH_FILE, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => (0 => Unsigned_64 (handle), others => 0), senderDomain => <>);
   end Flush_Request;

   function Resize_Request
     (handle : File_Handle; length : Unsigned_64) return CuBit.Messages.Message
   is
   begin
      return
        (tag => (label => OP_RESIZE_FILE, length => 2,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => (0 => Unsigned_64 (handle), 1 => length, others => 0), senderDomain => <>);
   end Resize_Request;

   function Read_Request
     (handle : File_Handle;
      count  : Unsigned_64) return CuBit.Messages.Message
   is
   begin
      return Transfer_Message (OP_READ, Unsigned_64 (handle), count);
   end Read_Request;

   function Write_Request
     (handle : File_Handle;
      count  : Unsigned_64) return CuBit.Messages.Message
   is
   begin
      return Transfer_Message (OP_WRITE, Unsigned_64 (handle), count);
   end Write_Request;

   function Read_At_Request
     (handle : File_Handle;
      count  : Unsigned_64;
      offset : Unsigned_64) return CuBit.Messages.Message
   is
   begin
      return
        (tag => (label => OP_READ_AT, length => 4, protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => (0 => Unsigned_64 (handle),
                   1 => 0,
                   2 => count, 3 => offset), senderDomain => <>);
   end Read_At_Request;

   function Write_At_Request
     (handle : File_Handle;
      count  : Unsigned_64;
      offset : Unsigned_64) return CuBit.Messages.Message
   is
      Result : CuBit.Messages.Message :=
        Read_At_Request (handle, count, offset);
   begin
      Result.tag.label := OP_WRITE_AT;
      return Result;
   end Write_At_Request;

   function Seek_Request
     (handle : File_Handle;
      offset : Unsigned_64;
      origin : Seek_Origin) return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => OP_SEEK, length => 3,
                      protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => Unsigned_64 (handle),
                      1 => offset,
                      2 => Unsigned_64 (Seek_Origin'Enum_Rep (origin)),
                      3 => 0), senderDomain => <>);
   end Seek_Request;

   function Open_Directory_Request
     (pathLength : Path_Byte_Count) return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => OP_OPEN_DIRECTORY, length => 3,
                       protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => 0,
                      1 => Unsigned_64 (pathLength),
                      2 => 0,
                      3 => 0), senderDomain => <>);
   end Open_Directory_Request;

   function Read_Directory_Page_Request
     (handle           : Directory_Handle;
      Include_Metadata : Boolean := True)
      return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => OP_READ_DIRECTORY_PAGE, length => 4,
                       protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => Unsigned_64 (handle),
                      1 => 0,
                      2 => Unsigned_64 (PROTOCOL_VERSION),
                      3 => (if Include_Metadata then 0 else DIR_READ_NAMES_ONLY)),
         senderDomain => <>);
   end Read_Directory_Page_Request;

   function Close_Directory_Request
     (handle : Directory_Handle) return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => OP_CLOSE_DIRECTORY, length => 1,
                       protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => Unsigned_64 (handle), others => 0), senderDomain => <>);
   end Close_Directory_Request;

   function Open_Child_Directory_Request
     (parent : Directory_Handle;
      nameLength : Nonempty_Path_Byte_Count) return CuBit.Messages.Message
   is
   begin
      return
        (tag => (label => OP_OPEN_CHILD_DIRECTORY, length => 4,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => (0 => Unsigned_64 (parent),
                   1 => Unsigned_64 (nameLength),
                   2 => 0, 3 => 0), senderDomain => <>);
   end Open_Child_Directory_Request;

   function Rewind_Directory_Request
     (handle : Directory_Handle) return CuBit.Messages.Message
   is
   begin
      return
        (tag => (label => OP_REWIND_DIRECTORY, length => 1,
                 protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words => (0 => Unsigned_64 (handle), others => 0), senderDomain => <>);
   end Rewind_Directory_Request;

   function Rename_Request
     (oldPathLength : Nonempty_Path_Byte_Count;
      newPathLength : Nonempty_Path_Byte_Count)
      return CuBit.Messages.Message
   is
   begin
      return
        (tag      => (label => OP_RENAME, length => 4,
                       protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words    => (0 => 0,
                      1 => Unsigned_64 (oldPathLength),
                      2 => Unsigned_64 (newPathLength),
                      3 => 0), senderDomain => <>);
   end Rename_Request;

   function Is_OK_Tag
     (Tag : CuBit.Messages.MessageTag; Length : Unsigned_8) return Boolean is
     (Tag.label = REPLY_OK
      and then Tag.length = Length
      and then Tag.protocol = 0
      and then Tag.ipc = CuBit.Messages.No_IPC_Flags
      and then Tag.reserved = 0);

   function Encode_Open_Reply
     (Reply : Open_Reply) return CuBit.Messages.Message
   is
   begin
      return
        (tag          => (label => REPLY_OK, length => Open_Reply_Words,
                          protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => (0 => Unsigned_64 (Reply.Handle),
                          1 => Reply.Size_Bytes,
                          2 => Reply.Object_Tag,
                          3 => Reply.Content_Stamp),
         senderDomain => <>);
   end Encode_Open_Reply;

   procedure Decode_Open_Reply
     (Tag   : CuBit.Messages.MessageTag;
      Msg   : CuBit.Messages.Message;
      Reply : out Open_Reply;
      Valid : out Boolean)
   is
   begin
      Valid := Is_OK_Tag (Tag, Open_Reply_Words)
        and then File_Handle (Msg.words (0)) /= INVALID_FILE_HANDLE;
      if Valid then
         Reply :=
           (Handle        => File_Handle (Msg.words (0)),
            Size_Bytes    => Msg.words (1),
            Object_Tag    => Msg.words (2),
            Content_Stamp => Msg.words (3));
      else
         Reply := (others => <>);
      end if;
   end Decode_Open_Reply;

   function Encode_Open_Directory_Reply
     (Reply : Open_Directory_Reply) return CuBit.Messages.Message
   is
   begin
      return
        (tag          => (label => REPLY_OK, length => Open_Directory_Reply_Words,
                          protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => (0 => Unsigned_64 (Reply.Handle),
                          1 => Reply.Generation,
                          2 => 0,
                          3 => 0),
         senderDomain => <>);
   end Encode_Open_Directory_Reply;

   procedure Decode_Open_Directory_Reply
     (Tag   : CuBit.Messages.MessageTag;
      Msg   : CuBit.Messages.Message;
      Reply : out Open_Directory_Reply;
      Valid : out Boolean)
   is
   begin
      Valid := Is_OK_Tag (Tag, Open_Directory_Reply_Words)
        and then Directory_Handle (Msg.words (0)) /= INVALID_DIRECTORY_HANDLE
        and then Msg.words (2) = 0
        and then Msg.words (3) = 0;
      if Valid then
         Reply :=
           (Handle     => Directory_Handle (Msg.words (0)),
            Generation => Msg.words (1));
      else
         Reply := (others => <>);
      end if;
   end Decode_Open_Directory_Reply;

   function Encode_Scalar_Reply
     (Label : Unsigned_32;
      Value : Unsigned_64 := 0) return CuBit.Messages.Message
   is
   begin
      return
        (tag          => (label => Label, length => Scalar_Reply_Words,
                          protocol => 0, ipc => <>, reserved => 0),
         authorityTag => 0,
         words        => (0 => Value, others => 0),
         senderDomain => <>);
   end Encode_Scalar_Reply;

   procedure Decode_Scalar_Reply
     (Tag   : CuBit.Messages.MessageTag;
      Msg   : CuBit.Messages.Message;
      Value : out Unsigned_64;
      Valid : out Boolean)
   is
   begin
      Valid := Is_OK_Tag (Tag, Scalar_Reply_Words)
        and then Msg.words (1) = 0
        and then Msg.words (2) = 0
        and then Msg.words (3) = 0;
      Value := (if Valid then Msg.words (0) else 0);
   end Decode_Scalar_Reply;

   procedure Decode_Transfer_Reply
     (Tag       : CuBit.Messages.MessageTag;
      Msg       : CuBit.Messages.Message;
      Requested : Unsigned_64;
      Bytes     : out Unsigned_64;
      Valid     : out Boolean)
   is
      Raw : Unsigned_64;
      OK  : Boolean;
   begin
      Decode_Scalar_Reply (Tag, Msg, Raw, OK);
      Valid := OK and then Raw <= Requested;
      Bytes := (if Valid then Raw else 0);
   end Decode_Transfer_Reply;

   procedure Decode_OK_Reply
     (Tag   : CuBit.Messages.MessageTag;
      Msg   : CuBit.Messages.Message;
      Valid : out Boolean)
   is
      Raw : Unsigned_64;
      OK  : Boolean;
   begin
      Decode_Scalar_Reply (Tag, Msg, Raw, OK);
      Valid := OK and then Raw = 0;
   end Decode_OK_Reply;
end CuBit.Filesystems;
