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

package CuBit.UI.File_Browser is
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

   --  Bind the process's scoped filesystem endpoint and start the async worker.
   procedure Start (FS_Endpoint : CuBit.Handles.Endpoint);
   procedure Stop;

   --  Open the application-modal Open File dialog at Default_Folder (e.g. "@home/Videos/").
   procedure Open
     (Title          : String := "Open File";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.");

   function Is_Open return Boolean;
   function Is_Busy return Boolean;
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

   --  Draw the centered 3D-beveled File_Dialogs modal on top of the app view.
   procedure Draw (C : CuBit.UI.Canvas; Colors : CuBit.UI.Theme);

end CuBit.UI.File_Browser;
