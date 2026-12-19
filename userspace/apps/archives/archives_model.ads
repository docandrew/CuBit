------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model for Archive Manager (archives.app, APP-010.8):
--  pre-order expandable tree over CuBit.Archive.Archive_Index, instant filter,
--  incremental chunked verify/extract progress, real archive creation, and
--  safety policy toggles.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Archive;

package Archives_Model is
   MAX_NODES   : constant := 256;
   MAX_NAME    : constant := 96;
   MAX_ARCHIVE : constant := 256 * 1024;

   subtype Node_Count is Natural range 0 .. MAX_NODES;
   subtype Node_Index is Positive range 1 .. MAX_NODES;

   type Work_Kind is (Work_Idle, Work_Verifying, Work_Extracting, Work_Creating);

   type Tree_Node is record
      Active       : Boolean := False;
      Depth        : Natural := 0;
      Expandable   : Boolean := False;
      Expanded     : Boolean := True;
      Is_Dir       : Boolean := False;
      Entry_Idx    : Natural := 0; -- 0 for synthetic parent folder, else 1..Index.Entry_Count
      Label        : String (1 .. MAX_NAME) := [others => ' '];
      Label_Len    : Natural := 0;
      Full_Path    : String (1 .. CuBit.Archive.MAX_PATH_LEN) := [others => ' '];
      Full_Len     : Natural := 0;
      Size_Bytes   : Interfaces.Unsigned_64 := 0;
      Packed_Bytes : Interfaces.Unsigned_64 := 0;
      Safety       : CuBit.Archive.Entry_Safety := CuBit.Archive.Safe_OK;
      Kind         : CuBit.Archive.Entry_Kind := CuBit.Archive.Kind_File;
      Method       : CuBit.Archive.Compression_Method := CuBit.Archive.Method_Store;
      CRC32        : Interfaces.Unsigned_32 := 0;
   end record;

   type Node_Array is array (Node_Index) of Tree_Node;
   type Raw_Bytes_Ptr is access CuBit.Archive.Byte_Array;

   type Studio_Archive is record
      Archive_Name : String (1 .. MAX_NAME) := [others => ' '];
      Name_Len     : Natural := 0;
      Format_Filter : Natural := 0; -- 0=All, 1=TAR.GZ, 2=ZIP, 3=TAR.ZST, 4=TAR
      Filter_Text  : String (1 .. 64) := [others => ' '];
      Filter_Len   : Natural := 0;

      Policy       : CuBit.Archive.Safety_Policy;
      Index        : CuBit.Archive.Archive_Index;
      Raw_Data     : Raw_Bytes_Ptr := null;
      Raw_Len      : Natural := 0;

      Nodes        : Node_Array;
      Node_Total   : Node_Count := 0;
      Selected_Node : Node_Index := 1;

      --  Incremental non-blocking chunked work state (for Busy_Bars & Progress_Bar)
      Work         : Work_Kind := Work_Idle;
      Work_Cursor  : Natural := 0;
      Work_Total   : Natural := 0;
      Work_OK      : Natural := 0;
      Work_Blocked : Natural := 0;
      Progress_Pct : Natural := 100;
      Banner_Text  : String (1 .. 128) := [others => ' '];
      Banner_Len   : Natural := 0;
      Last_Extract_Dir : String (1 .. 96) := [others => ' '];
      Extract_Dir_Len  : Natural := 0;
   end record;

   procedure Initialize (M : in out Studio_Archive; Seed_Demo : Boolean := True);

   --  Load real archive bytes and rebuild the pre-order tree
   procedure Load_Bytes
     (M    : in out Studio_Archive;
      Name : String;
      Data : CuBit.Archive.Byte_Array;
      Ok   : out Boolean);

   --  Rebuild tree after policy change or search filter change
   procedure Rebuild_Tree (M : in out Studio_Archive);

   procedure Set_Filter (M : in out Studio_Archive; Query : String);
   procedure Toggle_Node (M : in out Studio_Archive; I : Node_Index);
   procedure Expand_Node (M : in out Studio_Archive; I : Node_Index; Open : Boolean);

   --  Start / step incremental work (returns True while work continues)
   procedure Start_Verify (M : in out Studio_Archive);
   procedure Start_Extract_Safe (M : in out Studio_Archive; Dest_Dir : String);
   function Step_Work (M : in out Studio_Archive; Chunk : Positive := 4) return Boolean;

   --  Create a fresh real archive in the requested format (.tar.gz / .zip / .tar.zst / .tar)
   procedure Create_Sample_Archive
     (M      : in out Studio_Archive;
      Name   : String;
      Format : CuBit.Archive.Archive_Format;
      Ok     : out Boolean);

   --  Append a new file entry to the current archive (re-encodes real bytes!)
   procedure Add_Text_File
     (M       : in out Studio_Archive;
      Path    : String;
      Content : String;
      Ok      : out Boolean);

   --  Formatting helpers
   function Name_Str (M : Studio_Archive) return String;
   function Banner_Str (M : Studio_Archive) return String;
   function Node_Label (N : Tree_Node) return String;
   function Node_Full_Path (N : Tree_Node) return String;
   function Format_Bytes (Bytes : Interfaces.Unsigned_64) return String;
   function Format_Packed (Uncomp, Comp : Interfaces.Unsigned_64) return String;
   function Format_Ratio_Saved (Uncomp, Comp : Interfaces.Unsigned_64) return String;
   function Format_Hex32 (V : Interfaces.Unsigned_32) return String;
   function Selected_Preview (M : Studio_Archive) return String;
end Archives_Model;
