------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Reusable asynchronous native Open File browser modal built on
--  CuBit.UI.File_Dialogs + CuBit.UI.Async_Worker + CuBit.Filesystems.
--  Directory listing and file reads run off the UI thread with 0% idle CPU
--  and automatically wake CuBit.UI.App via Wake_UI (`On_Activity`).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Handles;
with CuBit.UI.App;
with CuBit.UI.File_Dialogs;

package CuBit.UI.File_Browser is
   subtype Selection_Mode is CuBit.UI.File_Dialogs.Selection_Mode;
   function Single_Selection return Selection_Mode
     renames CuBit.UI.File_Dialogs.Single_Selection;
   function Multi_Selection return Selection_Mode
     renames CuBit.UI.File_Dialogs.Multi_Selection;

   subtype File_Filter is CuBit.UI.File_Dialogs.File_Filter;
   No_Filter : File_Filter renames CuBit.UI.File_Dialogs.No_Filter;
   function Make_Filter (Label, Extensions : String) return File_Filter
     renames CuBit.UI.File_Dialogs.Make_Filter;
   Max_File_Bytes : constant Positive := 4 * 1024 * 1024; -- 4 MiB bounded cap
   type Byte_Array is array (Positive range <>) of Interfaces.Unsigned_8;
   type Byte_Array_Ptr is access Byte_Array;

   procedure Free_Bytes (Ptr : in out Byte_Array_Ptr);

   type Loaded_File is record
      Ok       : Boolean := False;
      Name     : String (1 .. 128) := [others => ' '];
      Name_Len : Natural := 0;
      Path     : String (1 .. 256) := [others => ' '];
      Path_Len : Natural := 0;
      Data     : Byte_Array_Ptr := null;
      Length   : Natural := 0;
      Err      : String (1 .. 128) := [others => ' '];
      Err_Len  : Natural := 0;
   end record;

   type Selection_Kind is (Selection_None, Selection_File, Selection_Files, Selection_Folder);

   type Picked_Target is record
      Kind       : Selection_Kind := Selection_None;
      Name       : String (1 .. 128) := [others => ' '];
      Name_Len   : Natural := 0;
      Path       : String (1 .. 256) := [others => ' '];
      Path_Len   : Natural := 0;
      File_Count : Natural := 0;
   end record;

   --  Bind the process's scoped filesystem endpoint (and optional Powerbox
   --  file-picker endpoint; auto-discovered from Startup "file-picker" when
   --  omitted) and start the async worker.
   procedure Start
     (FS_Endpoint     : CuBit.Handles.Endpoint;
      Picker_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint);
   procedure Stop;

   --  Open the application-modal Open File dialog at Default_Folder (e.g. "@home/Videos/")
   --  and read the chosen file's bytes (up to Max_File_Bytes) into Poll_Activity.
   procedure Open
     (Title          : String := "Open File";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Filter         : File_Filter := No_Filter);

   --  Open the application-modal Open File dialog and return only the chosen
   --  file path(s) via Take_Selection (for large streaming media files).
   procedure Open_Path
     (Title          : String := "Open File";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Selection      : Selection_Mode := CuBit.UI.File_Dialogs.Single_Selection;
      Filter         : File_Filter := No_Filter);

   --  Open the application-modal Select Folder dialog and return the chosen
   --  folder path (ending with '/') via Take_Selection.
   procedure Open_Folder
     (Title          : String := "Select Folder";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Filter         : File_Filter := No_Filter);

   --  Open the application-modal Open File(s) or Folder dialog. Returns
   --  Selection_File (1 file), Selection_Files (multiple files; read via
   --  Selected_File_Name / Selected_File_Path), or Selection_Folder via
   --  Take_Selection.
   procedure Open_Files_Or_Folder
     (Title          : String := "Open File or Folder";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Selection      : Selection_Mode := CuBit.UI.File_Dialogs.Multi_Selection;
      Filter         : File_Filter := No_Filter);

   function Selected_File_Count return Natural;
   function Selected_File_Name (Index : Positive) return String;
   function Selected_File_Path (Index : Positive) return String;

   function Is_Open return Boolean;
   function Is_Busy return Boolean;
   function Uses_Powerbox return Boolean;
   function Is_Powerbox_Active return Boolean;
   procedure Close;

   --  Forward UI events while Is_Open is True. Returns Handled = True when
   --  the modal consumed the event (always True while open, preventing leaks).
   procedure Handle_Input
     (Event   : CuBit.UI.App.Input_Event;
      Win_W   : Natural;
      Win_H   : Natural;
      Handled : out Boolean);

   --  Call from On_Activity (and optionally Handle_Event) to apply completed
   --  directory listings and retrieve loaded file payloads.
   procedure Poll_Activity
     (Result         : out Loaded_File;
      Got_File       : out Boolean;
      Dialog_Updated : out Boolean);

   --  Retrieve a completed Open_Path or Open_Folder selection (call from
   --  Handle_Event or On_Activity).
   procedure Take_Selection
     (Target        : out Picked_Target;
      Got_Selection : out Boolean);

   --  Draw the centered 3D-beveled File_Dialogs modal on top of the app view.
   procedure Draw (C : CuBit.UI.Canvas; Colors : CuBit.UI.Theme);

end CuBit.UI.File_Browser;
