------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Per-session SFTP file browser pane built directly on CuBit.UI.Tables.
--
--  @description
--  Reuses the exact CuBit.UI.Tables column header, resizable/sortable columns,
--  icon-indented rows, sunken table viewport frame, and 3D vertical scrollbar
--  used by CuBit's Files app — displaying SFTP v3 metadata (Name, Size,
--  POSIX Permissions, and Modified timestamp) inside each CuSSH session tab.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI.Tables;
with CuSSH_SFTP_Client;

package CuSSH_SFTP_Pane is

   Row_Height    : constant Natural := 22;
   Header_Height : constant Natural := Table_Header_Height;
   Title_Height  : constant Natural := 24;
   Ctrl_Height   : constant Natural := 24;
   Path_Height   : constant Natural := 22;
   Scroll_Width  : constant Natural := 16;

   type Pane_State is record
      Open        : Boolean := True;
      Follow_CWD  : Boolean := True;
      Columns     : CuBit.UI.Tables.Column_Layout;
      Scroll_Row  : Natural := 0;
      Selected    : Natural := 0;   --  0 = none, 1 = "..", 2.. = Entries (Idx - 1)
      Hovered     : Natural := 0;
      Title_Rect  : Rect := (others => 0);
      Up_Rect     : Rect := (others => 0);
      Ref_Rect    : Rect := (others => 0);
      Follow_Rect : Rect := (others => 0);
      Close_Rect  : Rect := (others => 0);
      Hdr_Rect    : Rect := (others => 0);
      List_Rect   : Rect := (others => 0);
   end record;

   procedure Initialize (P : out Pane_State);

   --  If (X, Y) is inside the sortable table header, toggle sort on that
   --  column and return True.
   procedure Click_Header
     (P       : in out Pane_State;
      X, Y    : in     Natural;
      Changed : out    Boolean);

   --  Format helpers for SFTP v3 File_Attrs metadata
   function Format_Size (Size : Unsigned_64; Is_Dir : Boolean) return String;
   function Format_Mode (Perms : Unsigned_32; Is_Dir, Is_Link : Boolean) return String;
   function Format_Mtime (Epoch_Sec : Unsigned_32) return String;

   --  Sort SFTP client entries in place according to P.Columns (directories first).
   procedure Apply_Sort
     (P : Pane_State;
      C : in out CuSSH_SFTP_Client.Client);

   --  Map pixel (X, Y) inside the pane to row index (0 = none, 1 = "..",
   --  2 .. Entry_Count + 1 = SFTP entry index + 1).
   function Row_At
     (P           : Pane_State;
      Entry_Count : Natural;
      X, Y        : Natural) return Natural;

   --  Draw the complete per-session SFTP file browser pane (draggable control
   --  bar with Follow CWD toggle & hide button, sunken path strip,
   --  CuBit.UI.Tables Columns_Header, icon+metadata rows, 3D scrollbar).
   procedure Draw
     (P            : in out Pane_State;
      C            : in     Canvas;
      UI           : in out CuBit.UI.State.UI_State;
      Controls     : in out CuBit.UI.Controls.Control_Map;
      Box          : in     Rect;
      Damage       : in     Rect;
      Colors       : in     Theme;
      Header_Base  : in     CuBit.UI.Tables.Column_ID_Base;
      Current_Dir  : in     String;
      Entries      : in     CuSSH_SFTP_Client.Dir_Array_Access;
      Entry_Count  : in     Natural;
      Ready        : in     Boolean;
      Hover_X       : in     Natural;
      Hover_Y       : in     Natural;
      Hover_Valid   : in     Boolean;
      Session_Title : in     String := "";
      Follow_Label  : in     String := "Follow CWD";
      Show_Titlebar : in     Boolean := False);

end CuSSH_SFTP_Pane;
