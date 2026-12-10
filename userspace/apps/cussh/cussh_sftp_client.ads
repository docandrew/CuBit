------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  High-level asynchronous SFTP v3 client for CuSSH's live CWD-synced Files
--  Drawer, right-click terminal token STAT, file download, and atomic push-back.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with SPARKNaCl; use SPARKNaCl;
with SSH_SFTP;
with SSH_Session;

package CuSSH_SFTP_Client is

   Max_Entries        : constant := 256;
   Max_Transfer_Bytes : constant := 2 * 1024 * 1024;  --  2 MiB max single edit/download
   Read_Chunk_Bytes   : constant Unsigned_32 := 16_384;
   Write_Chunk_Bytes  : constant N32 := 16_384;

   type Dir_Entry is record
      Name        : String (1 .. SSH_SFTP.Max_Name_Bytes) := [others => ' '];
      Name_Len    : Natural range 0 .. SSH_SFTP.Max_Name_Bytes := 0;
      Is_Dir      : Boolean     := False;
      Is_Symlink  : Boolean     := False;
      Size        : Unsigned_64 := 0;
      Permissions : Unsigned_32 := 0;
      Mtime       : Unsigned_32 := 0;
   end record;

   type Dir_Entry_Array is array (1 .. Max_Entries) of Dir_Entry;
   type Dir_Array_Access is access Dir_Entry_Array;
   subtype Transfer_Buf is Byte_Seq (0 .. Max_Transfer_Bytes - 1);
   type Transfer_Buf_Access is access Transfer_Buf;
   subtype RX_Buf is Byte_Seq (0 .. 131_071);
   type RX_Buf_Access is access RX_Buf;

   type SFTP_Event_Kind is
     (SE_None,
      SE_Ready,            --  FXP_VERSION + initial REALPATH "." resolved
      SE_Dir_Listed,       --  Entries (1 .. Entry_Count) updated for Current_Dir
      SE_Token_Stat,       --  Result of right-click terminal token FXP_STAT
      SE_Download_Done,    --  Downloaded bytes in Transfer_Buf (0 .. Transfer_Len - 1)
      SE_Upload_Done,      --  Atomic upload completed
      SE_Error);

   type SFTP_Event is record
      Kind        : SFTP_Event_Kind := SE_None;
      Exists      : Boolean         := False;
      Attrs       : SSH_SFTP.File_Attrs;
      Path        : String (1 .. SSH_SFTP.Max_Path_Bytes) := [others => ' '];
      Path_Len    : Natural range 0 .. SSH_SFTP.Max_Path_Bytes := 0;
      Screen_X    : Natural         := 0;
      Screen_Y    : Natural         := 0;
      Line_No     : Natural         := 0;
      For_Edit    : Boolean         := False;
      Data_Len    : N32             := 0;
      Detail      : String (1 .. 128) := [others => ' '];
      Detail_Len  : Natural range 0 .. 128 := 0;
   end record;

   type Op_State is
     (Op_Idle,
      Op_Wait_Version,
      Op_Wait_Realpath,
      Op_Wait_Opendir,
      Op_Wait_Readdir,
      Op_Wait_Stat,
      Op_Wait_DL_Open,
      Op_Wait_DL_Read,
      Op_Wait_UL_Open,
      Op_Wait_UL_Write,
      Op_Wait_UL_Close,
      Op_Wait_UL_Rename,
      Op_Wait_UL_Remove,
      Op_Wait_UL_Fallback_Rename);

   type Client is limited record
      Ready         : Boolean     := False;
      Channel       : SSH_Session.Channel_Ref := SSH_Session.No_Channel;
      State         : Op_State    := Op_Idle;
      Next_Req_ID   : Unsigned_32 := 1;
      Active_Req_ID : Unsigned_32 := 0;

      Current_Dir   : String (1 .. SSH_SFTP.Max_Path_Bytes) := [others => ' '];
      Cur_Dir_Len   : Natural range 0 .. SSH_SFTP.Max_Path_Bytes := 0;
      Pending_Dir   : String (1 .. SSH_SFTP.Max_Path_Bytes) := [others => ' '];
      Pend_Dir_Len  : Natural range 0 .. SSH_SFTP.Max_Path_Bytes := 0;

      Entries         : Dir_Array_Access := null;
      Entry_Count     : Natural range 0 .. Max_Entries := 0;
      Staging_Entries : Dir_Array_Access := null;
      Staging_Count   : Natural range 0 .. Max_Entries := 0;

      Dir_Handle    : SSH_SFTP.SFTP_Handle;
      File_Handle   : SSH_SFTP.SFTP_Handle;

      --  Pending token STAT metadata
      Stat_Path_Buf : String (1 .. SSH_SFTP.Max_Path_Bytes) := [others => ' '];
      Stat_Path_Len : Natural range 0 .. SSH_SFTP.Max_Path_Bytes := 0;
      Stat_X        : Natural := 0;
      Stat_Y        : Natural := 0;
      Stat_Line     : Natural := 0;

      --  Download / Upload state
      Xfer_Path     : String (1 .. SSH_SFTP.Max_Path_Bytes) := [others => ' '];
      Xfer_Path_Len : Natural range 0 .. SSH_SFTP.Max_Path_Bytes := 0;
      Xfer_For_Edit : Boolean := False;
      Xfer_Buf      : Transfer_Buf_Access := null;
      Xfer_Len      : N32 := 0;
      Xfer_Offset   : N32 := 0;
      Xfer_Mtime    : Unsigned_32 := 0;

      --  SFTP stream framing buffer
      RX            : RX_Buf_Access := null;
      RX_Len        : N32 := 0;
   end record;

   procedure Initialize (C : in out Client);
   procedure Shutdown (C : in out Client);

   --  Start SFTP v3 handshake on an already-open SSH SFTP channel.
   procedure Start
     (C       : in out Client;
      S       : in out SSH_Session.Session;
      Channel : in     SSH_Session.Channel_Slot);

   --  Feed raw bytes received on the SFTP channel.
   procedure Feed_Data
     (C    : in out Client;
      Data : in     Byte_Seq);

   --  Process the next complete SFTP response packet, emitting an event if
   --  a high-level operation completed.
   procedure Poll_Event
     (C   : in out Client;
      S   : in out SSH_Session.Session;
      Evt : out    SFTP_Event);

   --  Operations (non-blocking; return False if another op is currently in flight):
   function Is_Busy (C : Client) return Boolean is (C.State /= Op_Idle);

   procedure Request_List_Dir
     (C    : in out Client;
      S    : in out SSH_Session.Session;
      Path : in     String;
      OK   : out    Boolean);

   procedure Request_Stat_Token
     (C        : in out Client;
      S        : in out SSH_Session.Session;
      Path     : in     String;
      Screen_X : in     Natural;
      Screen_Y : in     Natural;
      Line_No  : in     Natural;
      OK       : out    Boolean);

   procedure Request_Download
     (C        : in out Client;
      S        : in out SSH_Session.Session;
      Path     : in     String;
      For_Edit : in     Boolean;
      OK       : out    Boolean);

   procedure Request_Upload_Atomic
     (C    : in out Client;
      S    : in out SSH_Session.Session;
      Path : in     String;
      Data : in     Byte_Seq;
      OK   : out    Boolean);

   function Dir_Path (C : Client) return String is
     (C.Current_Dir (1 .. C.Cur_Dir_Len));

   --  Join a base directory and a relative name cleanly (handles "." and "..").
   procedure Resolve_Path
     (Base    : in  String;
      Rel     : in  String;
      Out_Buf : out String;
      Out_Len : out Natural);

end CuSSH_SFTP_Client;
