------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Non-blocking Desktop Icons filesystem & settings adapter running on
--  Desktop_Async_Worker (Lane 1 for interactive New Folder/Rename/Delete/
--  Eject/Save_Layout commands, Lane 2 for background Trust Zone Desktop
--  folder & mounted volume refreshes). Never blocks the compositor main loop.
------------------------------------------------------------------------------
pragma Ada_2022;
with Desktop_Asset_Files;
with Desktop_Icon_Settings;

package Desktop_Icon_FS is
   package AF renames Desktop_Asset_Files;
   package IS_Pkg renames Desktop_Icon_Settings;

   Max_Volumes : constant := 8;

   type Volume_Item is record
      Locator   : String (1 .. 64) := [others => ' '];
      Loc_Len   : Natural range 0 .. 64 := 0;
      Label     : String (1 .. 64) := [others => ' '];
      Label_Len : Natural range 0 .. 64 := 0;
      Ejectable : Boolean := False;
   end record;

   type Volume_Array is array (1 .. Max_Volumes) of Volume_Item;

   type Snapshot is record
      Has_Show        : Boolean := False;
      Has_Layout      : Boolean := False;
      Show_Icons      : Boolean := True;
      Prefs           : IS_Pkg.Layout_Prefs := IS_Pkg.Defaults;
      Desktop_Dir     : String (1 .. 128) := [others => ' '];
      Desktop_Dir_Len : Natural range 0 .. 128 := 0;
      Dir_Exists      : Boolean := False;
      Entries         : AF.Dir_Entry_Array := [others => (others => <>)];
      Entry_Count     : Natural range 0 .. AF.Max_Dir_Entries := 0;
      Volumes         : Volume_Array := [others => (others => <>)];
      Volume_Count    : Natural range 0 .. Max_Volumes := 0;
   end record;

   type Command_Kind is
     (Cmd_None,
      Cmd_Save_Layout,
      Cmd_New_Folder,
      Cmd_Rename,
      Cmd_Delete,
      Cmd_Eject);

   type Command_Result is record
      Kind       : Command_Kind := Cmd_None;
      OK         : Boolean := False;
      Detail     : String (1 .. 96) := [others => ' '];
      Detail_Len : Natural range 0 .. 96 := 0;
   end record;

   procedure Start;
   procedure Stop;

   --  Configure active Trust Zone scope (empty Zone_Slug when Locked).
   procedure Set_Scope
     (Zone_Slug       : String;
      Include_Volumes : Boolean);

   procedure Request_Refresh;
   function Snapshot_Ready return Boolean;
   procedure Take_Snapshot (Data : out Snapshot; Ready : out Boolean);

   --  Interactive Lane 1 commands (all non-blocking on caller).
   procedure Request_Save_Layout
     (Prefs      : IS_Pkg.Layout_Prefs;
      Show_Icons : Boolean);

   procedure Request_New_Folder
     (Desktop_Dir : String;
      Folder_Name : String);

   procedure Request_Rename
     (Desktop_Dir : String;
      Old_Name    : String;
      New_Name    : String);

   procedure Request_Delete
     (Desktop_Dir : String;
      Entry_Name  : String;
      Is_Folder   : Boolean);

   procedure Request_Eject
     (Locator     : String;
      Force_Close : Boolean := False);

   function Command_Result_Ready return Boolean;
   procedure Take_Command_Result (Result : out Command_Result; Ready : out Boolean);
end Desktop_Icon_FS;
