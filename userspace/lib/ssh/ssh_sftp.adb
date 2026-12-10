------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;

package body SSH_SFTP with SPARK_Mode => On is

   procedure Patch_Length (Buf : in out Byte_Seq; W : Writer; Len : out N32)
   with Pre => Buf'First = 0 and then Buf'Last < Max_Packet_Bytes is
   begin
      if W.Overflow or else W.Pos < 5 or else W.Pos > Buf'Length then
         Len := 0;
         return;
      end if;
      declare
         Body_Len : constant Unsigned_32 := Unsigned_32 (W.Pos - 4);
      begin
         Buf (0) := Byte (Shift_Right (Body_Len, 24) and 16#FF#);
         Buf (1) := Byte (Shift_Right (Body_Len, 16) and 16#FF#);
         Buf (2) := Byte (Shift_Right (Body_Len, 8) and 16#FF#);
         Buf (3) := Byte (Body_Len and 16#FF#);
         Len := W.Pos;
      end;
   end Patch_Length;

   procedure Build_Init (Buf : out Byte_Seq; Len : out N32) is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);  --  placeholder length
      Put_Byte (Buf, W, FXP_INIT);
      Put_U32 (Buf, W, SFTP_Version);
      Patch_Length (Buf, W, Len);
   end Build_Init;

   procedure Build_Path_Request
     (Pkt_Type : Byte;
      Req_ID   : Unsigned_32;
      Path     : String;
      Buf      : out Byte_Seq;
      Len      : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, Pkt_Type);
      Put_U32 (Buf, W, Req_ID);
      Put_String (Buf, W, Path);
      if Pkt_Type = FXP_MKDIR then
         Put_U32 (Buf, W, 0);  --  empty ATTRS
      end if;
      Patch_Length (Buf, W, Len);
   end Build_Path_Request;

   procedure Build_Open
     (Req_ID : Unsigned_32;
      Path   : String;
      PFlags : Unsigned_32;
      Buf    : out Byte_Seq;
      Len    : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, FXP_OPEN);
      Put_U32 (Buf, W, Req_ID);
      Put_String (Buf, W, Path);
      Put_U32 (Buf, W, PFlags);
      Put_U32 (Buf, W, 0);  --  default ATTRS
      Patch_Length (Buf, W, Len);
   end Build_Open;

   procedure Build_Close
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Buf    : out Byte_Seq;
      Len    : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, FXP_CLOSE);
      Put_U32 (Buf, W, Req_ID);
      if Handle.Len > 0 then
         Put_Bytes (Buf, W, Handle.Bytes (0 .. Handle.Len - 1));
      else
         Put_U32 (Buf, W, 0);
      end if;
      Patch_Length (Buf, W, Len);
   end Build_Close;

   procedure Build_Readdir
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Buf    : out Byte_Seq;
      Len    : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, FXP_READDIR);
      Put_U32 (Buf, W, Req_ID);
      if Handle.Len > 0 then
         Put_Bytes (Buf, W, Handle.Bytes (0 .. Handle.Len - 1));
      else
         Put_U32 (Buf, W, 0);
      end if;
      Patch_Length (Buf, W, Len);
   end Build_Readdir;

   procedure Build_Read
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Offset : Unsigned_64;
      Count  : Unsigned_32;
      Buf    : out Byte_Seq;
      Len    : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, FXP_READ);
      Put_U32 (Buf, W, Req_ID);
      if Handle.Len > 0 then
         Put_Bytes (Buf, W, Handle.Bytes (0 .. Handle.Len - 1));
      else
         Put_U32 (Buf, W, 0);
      end if;
      Put_U64 (Buf, W, Offset);
      Put_U32 (Buf, W, Count);
      Patch_Length (Buf, W, Len);
   end Build_Read;

   procedure Build_Write
     (Req_ID : Unsigned_32;
      Handle : SFTP_Handle;
      Offset : Unsigned_64;
      Data   : Byte_Seq;
      Buf    : out Byte_Seq;
      Len    : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, FXP_WRITE);
      Put_U32 (Buf, W, Req_ID);
      if Handle.Len > 0 then
         Put_Bytes (Buf, W, Handle.Bytes (0 .. Handle.Len - 1));
      else
         Put_U32 (Buf, W, 0);
      end if;
      Put_U64 (Buf, W, Offset);
      Put_Bytes (Buf, W, Data);
      Patch_Length (Buf, W, Len);
   end Build_Write;

   procedure Build_Rename
     (Req_ID   : Unsigned_32;
      Old_Path : String;
      New_Path : String;
      Buf      : out Byte_Seq;
      Len      : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, FXP_RENAME);
      Put_U32 (Buf, W, Req_ID);
      Put_String (Buf, W, Old_Path);
      Put_String (Buf, W, New_Path);
      Patch_Length (Buf, W, Len);
   end Build_Rename;

   procedure Build_Posix_Rename
     (Req_ID   : Unsigned_32;
      Old_Path : String;
      New_Path : String;
      Buf      : out Byte_Seq;
      Len      : out N32)
   is
      W : Writer;
   begin
      Buf := [others => 0];
      Put_U32 (Buf, W, 0);
      Put_Byte (Buf, W, FXP_EXTENDED);
      Put_U32 (Buf, W, Req_ID);
      Put_String (Buf, W, "posix-rename@openssh.com");
      Put_String (Buf, W, Old_Path);
      Put_String (Buf, W, New_Path);
      Patch_Length (Buf, W, Len);
   end Build_Posix_Rename;

   procedure Parse_Attrs
     (Buf   : Byte_Seq;
      R     : in out Reader;
      Attrs : out File_Attrs)
   is
      Flags  : Unsigned_32;
      Ignore : Unsigned_32;
      Ext_N  : Unsigned_32;
      Off, L : N32;
   begin
      Attrs := (others => <>);
      Get_U32 (Buf, R, Flags);
      if R.Error then return; end if;

      if (Flags and ATTR_SIZE) /= 0 then
         Attrs.Has_Size := True;
         Get_U64 (Buf, R, Attrs.Size);
      end if;
      if (Flags and ATTR_UIDGID) /= 0 then
         Get_U32 (Buf, R, Ignore);
         Get_U32 (Buf, R, Ignore);
      end if;
      if (Flags and ATTR_PERMISSIONS) /= 0 then
         Attrs.Has_Permissions := True;
         Get_U32 (Buf, R, Attrs.Permissions);
      end if;
      if (Flags and ATTR_ACMODTIME) /= 0 then
         Attrs.Has_Times := True;
         Get_U32 (Buf, R, Attrs.Atime);
         Get_U32 (Buf, R, Attrs.Mtime);
      end if;
      if (Flags and ATTR_EXTENDED) /= 0 then
         Get_U32 (Buf, R, Ext_N);
         if R.Error or else Ext_N > 64 then
            R.Error := True;
            return;
         end if;
         for K in 1 .. Natural (Ext_N) loop
            pragma Unreferenced (K);
            pragma Loop_Invariant (R.Limit <= Buf'Length);
            Get_Slice (Buf, R, Off, L);
            Get_Slice (Buf, R, Off, L);
            exit when R.Error;
         end loop;
      end if;
   end Parse_Attrs;

end SSH_SFTP;
