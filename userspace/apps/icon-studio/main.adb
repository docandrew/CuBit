------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Native CuBit Icon Studio application (icon-studio.app, CVIF-001.3)
--
--  @description
--  Thin native CuBit.UI.App shell sharing Icon_Studio_Model and
--  Icon_Studio_View with the Linux SDL2 host (tools/icon-studio).
--  Automatically loads @system/Assets/cubit-icons/9/applications.cvif if
--  present and supports Open, Save, Save Single Icon As, Save Pack, and
--  Save Pack As via @home/Icons/ and Zone_Storage.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Console_Route;
with CuBit.CVIF.Codec;
with CuBit.Handles;
with CuBit.Handles.Startup;
with CuBit.Keys;
with CuBit.Logging;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Process_Calls;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.State;
with CuBit.Zone_Storage;
with Icon_Studio_Model;
with Icon_Studio_View;
with Startup;

procedure Main is
   use ASCII;
   package CC renames CuBit.CVIF.Codec;
   package H  renames CuBit.Handles;
   package K  renames CuBit.Keys;
   package M  renames Icon_Studio_Model;
   package V  renames Icon_Studio_View;
   package ZS renames CuBit.Zone_Storage;
   use type CC.Decode_Status, V.Host_Action, CuBit.UI.App.Open_Result;

   INITIAL_WIDTH  : constant Positive := 1100;
   INITIAL_HEIGHT : constant Positive := 700;
   MIN_WIDTH      : constant Positive := 780;
   MIN_HEIGHT     : constant Positive := 500;

   MAX_NATIVE_PACK : constant := ZS.Max_File_Bytes;
   Pack_Storage    : CC.Byte_Array (0 .. MAX_NATIVE_PACK - 1) := [others => 0];
   Rebuilt_Storage : CC.Byte_Array (0 .. MAX_NATIVE_PACK - 1) := [others => 0];
   Pack_Len        : Natural := 0;

   Pack_Path       : String (1 .. 512) := [others => ' '];
   Pack_Path_Len   : Natural := 0;
   Single_Path     : String (1 .. 512) := [others => ' '];
   Single_Path_Len : Natural := 0;

   Win            : CuBit.UI.App.Window;
   UI_St          : CuBit.UI.State.UI_State;
   Controls       : CuBit.UI.Controls.Control_Map;
   View           : V.View_State;
   FS_EP          : H.Endpoint := H.No_Endpoint;
   Pending_Action : V.Host_Action := V.Action_None;

   procedure Assign_Buf (Dst : out String; Dst_Len : out Natural; Src : String) is
      Copy : constant String := Src;
      N    : constant Natural := Natural'Min (Copy'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Copy (Copy'First .. Copy'First + N - 1);
      end if;
      Dst_Len := N;
   end Assign_Buf;

   function Basename (Path : String) return String is
   begin
      for I in reverse Path'Range loop
         if Path (I) = '/' then
            return Path (I + 1 .. Path'Last);
         end if;
      end loop;
      return Path;
   end Basename;

   procedure Load_From_FS (Path : String) is
      Raw : String (1 .. ZS.Max_File_Bytes) := [others => ASCII.NUL];
      Got : Natural := 0;
      OK  : Boolean := False;
      St  : CC.Decode_Status;
   begin
      if not H.Valid (FS_EP) then
         M.Set_Status (View.Studio, "Filesystem unavailable");
         return;
      end if;
      if Path'Length = 0 then
         M.Set_Status (View.Studio, "Open cancelled: empty path");
         return;
      end if;
      ZS.Read_Text_File (FS_EP, Path, Raw, Got, OK);
      if not OK or else Got < CC.File_Header_Bytes or else Got > MAX_NATIVE_PACK then
         M.Set_Status (View.Studio, "Could not open " & Path);
         return;
      end if;
      for I in 1 .. Got loop
         Pack_Storage (I - 1) := Unsigned_8 (Character'Pos (Raw (I)));
      end loop;
      M.Load_CVIF_Bytes
        (View.Studio, Pack_Storage (0 .. Got - 1), Basename (Path), St);
      if St = CC.OK then
         if View.Studio.Pack_Loaded then
            Pack_Len := Got;
            --  If loaded from read-only @system/, default writable save target
            --  to @home/Icons/<name> so Save Pack succeeds cleanly.
            if Path'Length >= 8 and then Path (Path'First .. Path'First + 7) = "@system/" then
               Assign_Buf (Pack_Path, Pack_Path_Len, "@home/Icons/" & Basename (Path));
            else
               Assign_Buf (Pack_Path, Pack_Path_Len, Path);
            end if;
            Single_Path_Len := 0;
            V.Set_Current_Path (View, Pack_Path (1 .. Pack_Path_Len), Single_Dir => "@home/Icons/");
         else
            Pack_Len := 0;
            Pack_Path_Len := 0;
            Assign_Buf (Single_Path, Single_Path_Len, Path);
            V.Set_Current_Path (View, Path, Single_Dir => "@home/Icons/");
         end if;
      end if;
   end Load_From_FS;

   procedure Save_Single_To_FS (Path : String) is
      Out_B : CC.Byte_Array (0 .. CC.Max_Icon_Bytes - 1);
      W     : Natural;
      St    : CC.Decode_Status;
      OK    : Boolean;
   begin
      if not H.Valid (FS_EP) then
         M.Set_Status (View.Studio, "Filesystem unavailable");
         return;
      end if;
      if Path'Length = 0 then
         M.Set_Status (View.Studio, "Save cancelled: empty path");
         return;
      end if;
      M.Save_To_Bytes (View.Studio, Out_B, W, St);
      if St /= CC.OK or else W = 0 then
         M.Set_Status (View.Studio, "Encode failed: " & St'Image);
         return;
      end if;
      ZS.Ensure_Dir (FS_EP, "@home/Icons");
      declare
         Payload : String (1 .. W);
      begin
         for I in 1 .. W loop
            Payload (I) := Character'Val (Out_B (I - 1));
         end loop;
         ZS.Write_Text_File (FS_EP, Path, Payload, OK);
      end;
      if OK then
         if not (Pack_Len > 0 and then View.Studio.Pack_Loaded
                 and then View.Studio.Pack_Selected in 1 .. View.Studio.Pack.Icon_Count)
         then
            Assign_Buf (Single_Path, Single_Path_Len, Path);
            V.Set_Current_Path (View, Path, Single_Dir => "@home/Icons/");
            M.Set_Icon_Name (View.Studio, Basename (Path));
         end if;
         View.Studio.Modified := False;
         M.Set_Status (View.Studio, "Saved single icon: " & Path & " (" & W'Image & " B)");
      else
         M.Set_Status (View.Studio, "Could not write " & Path);
      end if;
   end Save_Single_To_FS;

   procedure Save_Pack_To_FS (Path : String) is
      St : CC.Decode_Status;
      OK : Boolean;
   begin
      if not H.Valid (FS_EP) then
         M.Set_Status (View.Studio, "Filesystem unavailable");
         return;
      end if;
      if Pack_Len = 0 or else not View.Studio.Pack_Loaded
        or else not CC.Valid_Pack_View (Pack_Storage (0 .. Pack_Len - 1), View.Studio.Pack)
      then
         M.Set_Status (View.Studio, "No .cvif pack loaded");
         return;
      end if;
      if Path'Length = 0 then
         M.Set_Status (View.Studio, "Save pack cancelled: empty path");
         return;
      end if;

      ZS.Ensure_Dir (FS_EP, "@home/Icons");

      if View.Studio.Pack_Selected not in 1 .. View.Studio.Pack.Icon_Count then
         declare
            Payload : String (1 .. Pack_Len);
         begin
            for I in 1 .. Pack_Len loop
               Payload (I) := Character'Val (Pack_Storage (I - 1));
            end loop;
            ZS.Write_Text_File (FS_EP, Path, Payload, OK);
         end;
         if OK then
            Assign_Buf (Pack_Path, Pack_Path_Len, Path);
            V.Set_Current_Path (View, Path, Single_Dir => "@home/Icons/");
            M.Set_Status (View.Studio, "Saved pack: " & Path);
         else
            M.Set_Status (View.Studio, "Could not write pack: " & Path);
         end if;
         return;
      end if;

      declare
         Count     : constant CC.Pack_Icon_Index := View.Studio.Pack.Icon_Count;
         Sel       : constant CC.Pack_Icon_Index := View.Studio.Pack_Selected;
         New_Rec   : CC.Byte_Array (0 .. CC.Max_Icon_Bytes - 1) := [others => 0];
         New_Rec_W : Natural;
         Old_Info  : CC.Pack_Entry_Info;
         New_Total : Natural;
         Data_Pos  : Natural := CC.File_Header_Bytes + Count * CC.Pack_Entry_Bytes;
         New_Pack  : CC.Pack_View;
         Info      : CC.Pack_Entry_Info;
      begin
         CC.Encode_Icon_Record (View.Studio.Program, New_Rec, 0, New_Rec_W, St);
         if St /= CC.OK or else New_Rec_W = 0 then
            M.Set_Status (View.Studio, "Pack encode failed: " & St'Image);
            return;
         end if;
         CC.Read_Pack_Entry (Pack_Storage (0 .. Pack_Len - 1), View.Studio.Pack, Sel, Old_Info);
         if Pack_Len - Old_Info.Length > MAX_NATIVE_PACK - New_Rec_W then
            M.Set_Status (View.Studio, "Pack exceeds native storage buffer");
            return;
         end if;
         New_Total := Pack_Len - Old_Info.Length + New_Rec_W;

         CC.Write_Pack_Header (Rebuilt_Storage (0 .. New_Total - 1), Count, St);
         if St /= CC.OK then
            M.Set_Status (View.Studio, "Pack header error: " & St'Image);
            return;
         end if;
         for I in 1 .. Count loop
            CC.Read_Pack_Entry (Pack_Storage (0 .. Pack_Len - 1), View.Studio.Pack, I, Info);
            if I = Sel then
               for K_Idx in 0 .. New_Rec_W - 1 loop
                  Rebuilt_Storage (Data_Pos + K_Idx) := New_Rec (K_Idx);
               end loop;
               CC.Write_Pack_Entry
                 (Rebuilt_Storage (0 .. New_Total - 1), I,
                  Info.Name (1 .. Info.Name_Len),
                  Info.Codepoint, Data_Pos, New_Rec_W,
                  View.Studio.Program.Tintable, St);
               Data_Pos := Data_Pos + New_Rec_W;
            else
               for K_Idx in 0 .. Info.Length - 1 loop
                  Rebuilt_Storage (Data_Pos + K_Idx) := Pack_Storage (Info.Offset + K_Idx);
               end loop;
               CC.Write_Pack_Entry
                 (Rebuilt_Storage (0 .. New_Total - 1), I,
                  Info.Name (1 .. Info.Name_Len),
                  Info.Codepoint, Data_Pos, Info.Length,
                  Info.Tintable, St);
               Data_Pos := Data_Pos + Info.Length;
            end if;
            if St /= CC.OK then
               M.Set_Status (View.Studio, "Pack entry error: " & St'Image);
               return;
            end if;
         end loop;

         CC.Inspect_Pack (Rebuilt_Storage (0 .. New_Total - 1), New_Pack, St);
         if St /= CC.OK then
            M.Set_Status (View.Studio, "Pack verify failed: " & St'Image);
            return;
         end if;

         declare
            Payload : String (1 .. New_Total);
         begin
            for I in 1 .. New_Total loop
               Payload (I) := Character'Val (Rebuilt_Storage (I - 1));
            end loop;
            ZS.Write_Text_File (FS_EP, Path, Payload, OK);
         end;
         if OK then
            for I in 0 .. New_Total - 1 loop
               Pack_Storage (I) := Rebuilt_Storage (I);
            end loop;
            Pack_Len := New_Total;
            View.Studio.Pack := New_Pack;
            Assign_Buf (Pack_Path, Pack_Path_Len, Path);
            V.Set_Current_Path (View, Path, Single_Dir => "@home/Icons/");
            View.Studio.Modified := False;
            M.Set_Status
              (View.Studio,
               "Saved " & Old_Info.Name (1 .. Old_Info.Name_Len) & " into "
               & Path & " (" & New_Total'Image & " B)");
         else
            M.Set_Status (View.Studio, "Could not write pack: " & Path);
         end if;
      end;
   end Save_Pack_To_FS;

   procedure Execute_Action
     (Act     : V.Host_Action;
      Running : in out Boolean)
   is
   begin
      case Act is
         when V.Action_None =>
            null;
         when V.Action_Open_Path =>
            Load_From_FS (V.Dialog_Path_Text (View));
         when V.Action_Save =>
            if Pack_Len > 0 and then View.Studio.Pack_Loaded
              and then View.Studio.Pack_Selected in 1 .. View.Studio.Pack.Icon_Count
            then
               if Pack_Path_Len > 0 then
                  Save_Pack_To_FS (Pack_Path (1 .. Pack_Path_Len));
               else
                  V.Open_Save_Pack_Prompt (View);
               end if;
            elsif Single_Path_Len > 0 then
               Save_Single_To_FS (Single_Path (1 .. Single_Path_Len));
            else
               V.Open_Save_Single_Prompt (View);
            end if;
         when V.Action_Save_Single_As =>
            Save_Single_To_FS (V.Dialog_Path_Text (View));
         when V.Action_Save_Pack =>
            if Pack_Path_Len > 0 then
               Save_Pack_To_FS (Pack_Path (1 .. Pack_Path_Len));
            else
               V.Open_Save_Pack_Prompt (View);
            end if;
         when V.Action_Save_Pack_As =>
            Save_Pack_To_FS (V.Dialog_Path_Text (View));
         when V.Action_Quit =>
            Running := False;
      end case;
   end Execute_Action;

   procedure Render
     (Win_Arg : in out CuBit.UI.App.Window;
      Damage  : CuBit.UI.Rect)
   is
      C      : constant CuBit.UI.Canvas :=
        CuBit.UI.With_Repair_Clip (CuBit.UI.App.Canvas (Win_Arg), Damage);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : V.Host_Action;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CuBit.UI.Controls.Clear (Controls);
      V.Render
        (View, C, UI_St, Controls, Damage, Colors,
         (if Pack_Len > 0 then Pack_Storage (0 .. Pack_Len - 1) else [0 .. -1 => 0]),
         Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= V.Action_None then
         Pending_Action := Act;
      end if;
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Changed : Boolean := False;
      Handled : Boolean := False;
      Act     : V.Host_Action := V.Action_None;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Running := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Ch : constant K.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            V.Set_Alt_Held (View, Ch.Modifiers (K.Alt));
            V.Handle_Key (View, Ch, Handled, Act);
            if Handled then
               Changed := True;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            V.Handle_Text (View, [1 => Character'Val (Natural (Event.payload0))], Handled);
            if Handled then
               Changed := True;
            end if;
         end if;
      elsif Event.kind in CuBit.UI.App.INPUT_POINTER_MOVE
                        | CuBit.UI.App.INPUT_POINTER_DOWN
                        | CuBit.UI.App.INPUT_POINTER_UP
      then
         declare
            X  : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y  : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            PA : constant CuBit.UI.Controls.Pointer_Action :=
              (case Event.kind is
                  when CuBit.UI.App.INPUT_POINTER_DOWN => CuBit.UI.Controls.Pointer_Press,
                  when CuBit.UI.App.INPUT_POINTER_UP   => CuBit.UI.Controls.Pointer_Release,
                  when others                          => CuBit.UI.Controls.Pointer_Move);
         begin
            V.Handle_Pointer (View, Controls, X, Y, PA, Handled, Act);
            if Handled
              or else Event.kind in CuBit.UI.App.INPUT_POINTER_DOWN | CuBit.UI.App.INPUT_POINTER_UP
            then
               Changed := True;
            end if;
         end;
      end if;

      if Act /= V.Action_None then
         Execute_Action (Act, Running);
         Changed := True;
      end if;
      if Pending_Action /= V.Action_None then
         declare
            P : constant V.Host_Action := Pending_Action;
         begin
            Pending_Action := V.Action_None;
            Execute_Action (P, Running);
            Changed := True;
         end;
      end if;
      if Changed then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
     (if Pending_Action /= V.Action_None then 1 else Unsigned_64'Last);

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
   begin
      if Pending_Action /= V.Action_None then
         declare
            P : constant V.Host_Action := Pending_Action;
         begin
            Pending_Action := V.Action_None;
            Execute_Action (P, Running);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;
   end On_Deadline;

   procedure Run_UI is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Activity_Wait => True);

   Announced    : Boolean;
   Open_Outcome : CuBit.UI.App.Open_Result;
   Flags        : constant Unsigned_64 :=
     CuBit.UI.App.WINDOW_FLAG_DECORATED or
     CuBit.UI.App.WINDOW_FLAG_RESIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE or
     CuBit.UI.App.WINDOW_FLAG_CLOSEABLE;
begin
   CuBit.Console_Route.Route_Named ("logstore");
   debugPrint ("icon-studio: starting Icon Studio" & LF);
   CuBit.Logging.Announce ("icon-studio: started", Announced, Startup.Logstore);

   declare
      Found : constant H.Startup.Optional_Endpoint :=
        H.Startup.Optional_Endpoint_Named ("filesystem");
   begin
      if Found.Present then
         FS_EP := Found.Value;
      end if;
   end;

   V.Initialize (View);
   V.Set_Current_Path (View, "", Single_Dir => "@home/Icons/");
   Load_From_FS ("@system/Assets/cubit-icons/9/applications.cvif");

   CuBit.UI.App.Open
     (Win, INITIAL_WIDTH, INITIAL_HEIGHT, Flags, Open_Outcome,
      title            => "Icon Studio",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);
   if Open_Outcome /= CuBit.UI.App.Opened then
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Run_UI (Win);
   CuBit.UI.App.Close (Win);
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Success);
end Main;
