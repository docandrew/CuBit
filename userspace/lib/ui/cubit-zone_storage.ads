------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Home-scoped @home/<App>/ filesystem persistence helper and typed COMP-001
--  inter-app RPC helpers (com.cubit-os.notes.todos@1).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Handles;

package CuBit.Zone_Storage is
   package H renames CuBit.Handles;

   --  COMP-001 Domain_Local interface for Notes -> Calendar To-Do sync.
   Notes_Todos_Contract : constant String := "com.cubit-os.notes.todos@1";
   OP_NOTES_GET_TODOS   : constant Unsigned_32 := 16#0241#;

   Max_File_Bytes : constant := 16_384;

   --  Zero-parameter Domain_Local RPC over a bound com.cubit-os.notes.todos@1
   --  endpoint (replaces notes-app.todos-cache in config.svc).
   procedure Fetch_Notes_Todos
     (Notes_EP   : H.Endpoint;
      Output     : out String;
      Length     : out Natural;
      OK         : out Boolean;
      Timeout_Ms : Unsigned_64 := 1_500);

   --  Ensure Dir_Path exists on filesystem.svc (OP_MKDIR; ignores ALREADY_EXISTS).
   procedure Ensure_Dir
     (FS_EP    : H.Endpoint;
      Dir_Path : String);

   --  Read a UTF-8 text file (up to Max_File_Bytes) from File_Path.
   procedure Read_Text_File
     (FS_EP     : H.Endpoint;
      File_Path : String;
      Output    : out String;
      Length    : out Natural;
      OK        : out Boolean);

   --  Write (create/truncate/flush) a UTF-8 text file (up to Max_File_Bytes).
   procedure Write_Text_File
     (FS_EP     : H.Endpoint;
      File_Path : String;
      Content   : String;
      OK        : out Boolean);

end CuBit.Zone_Storage;
