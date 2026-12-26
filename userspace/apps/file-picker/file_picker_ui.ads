------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Standalone OS-window UI for the System-domain Powerbox (file-picker.app).
--  Hosts CuBit.UI.File_Dialogs in full-window mode inside its own decorated
--  CuBit.UI.App window so small caller windows (e.g. CuBit Amp Mini Mode)
--  never need to resize or draw in-window overlays.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.File_Picker_Codec;
with CuBit.File_Picker_Protocol;
with CuBit.Handles;
with CuBit.Messages;

package File_Picker_UI is

   type UI_Result_Kind is
     (Result_Cancelled,
      Result_Single_File,
      Result_Multi_Files,
      Result_Folder,
      Result_Error);

   procedure Bind_Filesystem (FS : CuBit.Handles.Endpoint);

   --  Open a standalone 680x450 OS window, browse directories asynchronously
   --  via FS, and return once the user confirms or cancels (or Active_Caller
   --  sends Op_Pick_Cancel). Concurrent callers receive Reply_Pick_Busy.
   procedure Show_And_Wait
     (Active_Caller : CuBit.Messages.Process_ID;
      Flags         : CuBit.File_Picker_Protocol.Pick_Flags;
      Desc          : CuBit.File_Picker_Codec.Pick_Descriptor;
      Kind          : out UI_Result_Kind;
      Path          : out String;
      Path_Len      : out Natural;
      Multi_Count   : out Natural);

   function Multi_Dir return String;
   function Multi_File_Name (Index : Positive) return String;

   procedure Shutdown;

end File_Picker_UI;
