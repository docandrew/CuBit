pragma Ada_2022;
with Ada.Calendar;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with Interfaces.C; use Interfaces.C;
with System;
with CuBit.CVIF;
with CuBit.CVIF.Codec;
with CuBit.Keys;
with CuBit.UI;
with CuBit.UI.Controls;
with CuBit.UI.State;
with CuBit.UI_Metrics;
with Icon_Studio_Model;
with Icon_Studio_View;

--  Linux-hosted CuBit Icon Studio (SDL2 + headless PPM snapshot mode).
--  Usage:
--    tools/icon-studio/run.sh [file.cvif | applications.cvif]
--    tools/icon-studio/run.sh --test [pack.cvif]
procedure Icon_Studio_Linux is
   package CC  renames CuBit.CVIF.Codec;
   package K   renames CuBit.Keys;
   package UI  renames CuBit.UI;
   package M   renames Icon_Studio_Model;
   package V   renames Icon_Studio_View;
   package SIO renames Ada.Streams.Stream_IO;
   use type CC.Decode_Status, V.Host_Action, Ada.Streams.Stream_Element_Offset;

   INITIAL_W : constant := 1120;
   INITIAL_H : constant := 720;

   type SDL_Kind is
     (None, Key_Kind, Down, Up, Motion, Resized, Quit_Kind, Text_Kind, Key_Up_Kind)
     with Convention => C;
   for SDL_Kind use
     (None        => 0,
      Key_Kind    => 1,
      Down        => 2,
      Up          => 3,
      Motion      => 4,
      Resized     => 5,
      Quit_Kind   => 6,
      Text_Kind   => 7,
      Key_Up_Kind => 8);

   subtype SDL_Text_Buf is String (1 .. 32);

   type SDL_Event is record
      Kind     : SDL_Kind;
      Scancode : int;
      Shift, Control, Alt : int;
      X, Y     : int;
      Button   : int;
      Time_Ms  : unsigned;
      Text_Len : int;
      Text     : SDL_Text_Buf;
   end record with Convention => C;

   function SDL_Open (W, H : int) return int
     with Import, Convention => C, External_Name => "icon_sdl_open";
   function SDL_Surface (Pixels : out System.Address; W, H, Pitch : out int) return int
     with Import, Convention => C, External_Name => "icon_sdl_surface";
   procedure SDL_Present
     with Import, Convention => C, External_Name => "icon_sdl_present";
   function SDL_Next (Ev : out SDL_Event; Timeout_Ms : int) return int
     with Import, Convention => C, External_Name => "icon_sdl_next";
   procedure SDL_Close
     with Import, Convention => C, External_Name => "icon_sdl_close";

   type Byte_Buf_Access is access CC.Byte_Array;
   Pack_Buf    : Byte_Buf_Access := new CC.Byte_Array'(0 .. 0 => 0);
   Has_Pack    : Boolean := False;
   Pack_Path   : String (1 .. 512) := [others => ' '];
   Pack_Len    : Natural := 0;
   Single_Path : String (1 .. 512) := [others => ' '];
   Single_Len  : Natural := 0;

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

   function SDL_To_Chord (E : SDL_Event) return K.Chord is
      Mods : K.Modifier_Set := K.No_Modifiers;
      Key  : K.Key := K.Unknown;
   begin
      if E.Shift /= 0 then Mods (K.Shift) := True; end if;
      if E.Control /= 0 then Mods (K.Ctrl) := True; end if;
      if E.Alt /= 0 then Mods (K.Alt) := True; end if;
      if E.Scancode > 0 and then E.Scancode <= 65_535 then
         Key := K.From_HID
           ((Usage_ID   => K.HID_Usage_ID (E.Scancode),
             Usage_Page => K.HID_Page_Keyboard));
      end if;
      return (Pressed => Key, Modifiers => Mods);
   end SDL_To_Chord;

   procedure Load_File (View : in out V.View_State; Path : String) is
      F    : SIO.File_Type;
      Size : Natural;
      St   : CC.Decode_Status;
   begin
      if Path'Length = 0 or else not Ada.Directories.Exists (Path) then
         M.Set_Status (View.Studio, "File not found: " & Path);
         return;
      end if;
      Size := Natural (Ada.Directories.Size (Path));
      if Size = 0 or else Size > CC.Max_Pack_Bytes then
         M.Set_Status (View.Studio, "File size out of bounds");
         return;
      end if;
      declare
         Raw  : constant Byte_Buf_Access := new CC.Byte_Array (0 .. Size - 1);
         Arr  : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Size));
         Last : Ada.Streams.Stream_Element_Offset;
      begin
         SIO.Open (F, SIO.In_File, Path);
         SIO.Read (F, Arr, Last);
         SIO.Close (F);
         for I in 0 .. Size - 1 loop
            Raw (I) := Unsigned_8 (Arr (Ada.Streams.Stream_Element_Offset (I + 1)));
         end loop;
         M.Load_CVIF_Bytes (View.Studio, Raw.all, Ada.Directories.Simple_Name (Path), St);
         if St = CC.OK then
            if View.Studio.Pack_Loaded then
               Pack_Buf := Raw;
               Has_Pack := True;
               Assign_Buf (Pack_Path, Pack_Len, Path);
               Single_Len := 0;
               V.Set_Current_Path (View, Path);
            else
               Has_Pack := False;
               Pack_Len := 0;
               Assign_Buf (Single_Path, Single_Len, Path);
               V.Set_Current_Path (View, Path);
            end if;
         end if;
      end;
   exception
      when others =>
         M.Set_Status (View.Studio, "Could not open: " & Path);
   end Load_File;

   procedure Write_Bytes_File
     (Out_Path : String;
      Data     : CC.Byte_Array;
      Len      : Natural;
      OK       : out Boolean)
   is
      F   : SIO.File_Type;
      Arr : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Len));
   begin
      for I in 0 .. Len - 1 loop
         Arr (Ada.Streams.Stream_Element_Offset (I + 1)) :=
           Ada.Streams.Stream_Element (Data (I));
      end loop;
      SIO.Create (F, SIO.Out_File, Out_Path);
      SIO.Write (F, Arr);
      SIO.Close (F);
      OK := True;
   exception
      when others =>
         OK := False;
   end Write_Bytes_File;

   procedure Save_Single_To (View : in out V.View_State; Out_Path : String) is
      Buf : CC.Byte_Array (0 .. CC.Max_Icon_Bytes - 1);
      W   : Natural;
      St  : CC.Decode_Status;
      OK  : Boolean;
   begin
      if Out_Path'Length = 0 then
         M.Set_Status (View.Studio, "Save cancelled: no path");
         return;
      end if;
      M.Save_To_Bytes (View.Studio, Buf, W, St);
      if St /= CC.OK or else W = 0 then
         M.Set_Status (View.Studio, "Save failed: " & St'Image);
         return;
      end if;
      Write_Bytes_File (Out_Path, Buf, W, OK);
      if not OK then
         M.Set_Status (View.Studio, "Could not write " & Out_Path);
         return;
      end if;
      if not (Has_Pack and then View.Studio.Pack_Loaded
              and then View.Studio.Pack_Selected in 1 .. View.Studio.Pack.Icon_Count)
      then
         Assign_Buf (Single_Path, Single_Len, Out_Path);
         V.Set_Current_Path (View, Out_Path);
         M.Set_Icon_Name (View.Studio, Ada.Directories.Simple_Name (Out_Path));
      end if;
      View.Studio.Modified := False;
      M.Set_Status (View.Studio, "Saved single icon: " & Out_Path & " (" & W'Image & " B)");
   end Save_Single_To;

   procedure Save_Pack_To (View : in out V.View_State; Out_Path : String) is
      St : CC.Decode_Status;
      OK : Boolean;
   begin
      if not Has_Pack or else not View.Studio.Pack_Loaded
        or else not CC.Valid_Pack_View (Pack_Buf.all, View.Studio.Pack)
      then
         M.Set_Status (View.Studio, "No .cvif pack loaded");
         return;
      end if;
      if Out_Path'Length = 0 then
         M.Set_Status (View.Studio, "Save pack cancelled: no path");
         return;
      end if;

      --  If no pack entry is selected (e.g. after File -> New Icon), write
      --  the unmodified loaded pack directly to Out_Path.
      if View.Studio.Pack_Selected not in 1 .. View.Studio.Pack.Icon_Count then
         Write_Bytes_File (Out_Path, Pack_Buf.all, Pack_Buf.all'Length, OK);
         if OK then
            Assign_Buf (Pack_Path, Pack_Len, Out_Path);
            V.Set_Current_Path (View, Out_Path);
            M.Set_Status (View.Studio, "Saved pack: " & Out_Path);
         else
            M.Set_Status (View.Studio, "Could not write pack: " & Out_Path);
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
      begin
         CC.Encode_Icon_Record (View.Studio.Program, New_Rec, 0, New_Rec_W, St);
         if St /= CC.OK or else New_Rec_W = 0 then
            M.Set_Status (View.Studio, "Pack encode failed: " & St'Image);
            return;
         end if;
         CC.Read_Pack_Entry (Pack_Buf.all, View.Studio.Pack, Sel, Old_Info);
         if Pack_Buf.all'Length - Old_Info.Length > CC.Max_Pack_Bytes - New_Rec_W then
            M.Set_Status (View.Studio, "Pack exceeds 32 MiB limit");
            return;
         end if;
         New_Total := Pack_Buf.all'Length - Old_Info.Length + New_Rec_W;

         declare
            Rebuilt  : constant Byte_Buf_Access := new CC.Byte_Array'(0 .. New_Total - 1 => 0);
            Data_Pos : Natural := CC.File_Header_Bytes + Count * CC.Pack_Entry_Bytes;
            New_Pack : CC.Pack_View;
            Info     : CC.Pack_Entry_Info;
         begin
            CC.Write_Pack_Header (Rebuilt.all, Count, St);
            if St /= CC.OK then
               M.Set_Status (View.Studio, "Pack header error: " & St'Image);
               return;
            end if;
            for I in 1 .. Count loop
               CC.Read_Pack_Entry (Pack_Buf.all, View.Studio.Pack, I, Info);
               if I = Sel then
                  for K_Idx in 0 .. New_Rec_W - 1 loop
                     Rebuilt (Data_Pos + K_Idx) := New_Rec (K_Idx);
                  end loop;
                  CC.Write_Pack_Entry
                    (Rebuilt.all, I,
                     Info.Name (1 .. Info.Name_Len),
                     Info.Codepoint, Data_Pos, New_Rec_W,
                     View.Studio.Program.Tintable, St);
                  Data_Pos := Data_Pos + New_Rec_W;
               else
                  for K_Idx in 0 .. Info.Length - 1 loop
                     Rebuilt (Data_Pos + K_Idx) := Pack_Buf (Info.Offset + K_Idx);
                  end loop;
                  CC.Write_Pack_Entry
                    (Rebuilt.all, I,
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

            CC.Inspect_Pack (Rebuilt.all, New_Pack, St);
            if St /= CC.OK then
               M.Set_Status (View.Studio, "Pack verify failed: " & St'Image);
               return;
            end if;

            Write_Bytes_File (Out_Path, Rebuilt.all, New_Total, OK);
            if not OK then
               M.Set_Status (View.Studio, "Could not write pack: " & Out_Path);
               return;
            end if;
            Pack_Buf := Rebuilt;
            View.Studio.Pack := New_Pack;
            Assign_Buf (Pack_Path, Pack_Len, Out_Path);
            V.Set_Current_Path (View, Out_Path);
            View.Studio.Modified := False;
            M.Set_Status
              (View.Studio,
               "Saved " & Old_Info.Name (1 .. Old_Info.Name_Len) & " into "
               & Ada.Directories.Simple_Name (Out_Path) & " (" & New_Total'Image & " B)");
         end;
      end;
   end Save_Pack_To;

   procedure Dispatch_Action
     (View    : in out V.View_State;
      Act     : V.Host_Action;
      Running : in out Boolean;
      Dirty   : in out Boolean)
   is
   begin
      case Act is
         when V.Action_None =>
            null;
         when V.Action_Open_Path =>
            Load_File (View, V.Dialog_Path_Text (View));
            Dirty := True;
         when V.Action_Save =>
            if Has_Pack and then View.Studio.Pack_Loaded
              and then View.Studio.Pack_Selected in 1 .. View.Studio.Pack.Icon_Count
            then
               if Pack_Len > 0 then
                  Save_Pack_To (View, Pack_Path (1 .. Pack_Len));
               else
                  V.Open_Save_Pack_Prompt (View);
               end if;
            elsif Single_Len > 0 then
               Save_Single_To (View, Single_Path (1 .. Single_Len));
            else
               V.Open_Save_Single_Prompt (View);
            end if;
            Dirty := True;
         when V.Action_Save_Single_As =>
            Save_Single_To (View, V.Dialog_Path_Text (View));
            Dirty := True;
         when V.Action_Save_Pack =>
            if Pack_Len > 0 then
               Save_Pack_To (View, Pack_Path (1 .. Pack_Len));
            else
               V.Open_Save_Pack_Prompt (View);
            end if;
            Dirty := True;
         when V.Action_Save_Pack_As =>
            Save_Pack_To (View, V.Dialog_Path_Text (View));
            Dirty := True;
         when V.Action_Quit =>
            Running := False;
      end case;
   end Dispatch_Action;

   procedure Run_Headless_Test (Arg_Path : String; Out_PPM : String) is
      View     : V.View_State;
      UI_St    : UI.State.UI_State;
      Controls : UI.Controls.Control_Map;
      Colors   : constant UI.Theme := UI.Classic;
      Action   : V.Host_Action;
      Dummy_R  : Boolean := True;
      Dummy_D  : Boolean := False;
      Handled  : Boolean;
      type Pixel_Buf is array (0 .. INITIAL_W * INITIAL_H - 1) of aliased Unsigned_32;
      type Pixel_Buf_Access is access Pixel_Buf;
      FB       : constant Pixel_Buf_Access := new Pixel_Buf'(others => 0);
      C        : constant UI.Canvas :=
        (addr => FB (0)'Address, width => INITIAL_W, height => INITIAL_H,
         pitch => INITIAL_W * 4, others => <>);
      Full     : constant UI.Rect := (0, 0, INITIAL_W, INITIAL_H);
      Non_Zero : Natural := 0;

      procedure Step_Frame is
      begin
         UI.State.Begin_Frame (UI_St);
         UI.Controls.Clear (Controls);
         V.Render
           (View, C, UI_St, Controls, Full, Colors,
            (if Has_Pack then Pack_Buf.all else [0 .. -1 => 0]),
            Action);
         UI.State.Finish_Frame (UI_St);
         Dispatch_Action (View, Action, Dummy_R, Dummy_D);
      end Step_Frame;
   begin
      V.Initialize (View);
      if Arg_Path'Length > 0 then
         Load_File (View, Arg_Path);
      end if;

      Step_Frame;

      for I in FB'Range loop
         if (FB (I) and 16#00FF_FFFF#) /= 0 then
            Non_Zero := Non_Zero + 1;
         end if;
      end loop;

      if Out_PPM'Length > 0 then
         declare
            F    : SIO.File_Type;
            Hdr  : constant String := "P6" & ASCII.LF & "1120 720" & ASCII.LF & "255" & ASCII.LF;
            H_A  : Ada.Streams.Stream_Element_Array (1 .. Hdr'Length);
            Row  : Ada.Streams.Stream_Element_Array (1 .. INITIAL_W * 3);
         begin
            for I in Hdr'Range loop
               H_A (Ada.Streams.Stream_Element_Offset (I - Hdr'First + 1)) :=
                 Ada.Streams.Stream_Element (Character'Pos (Hdr (I)));
            end loop;
            SIO.Create (F, SIO.Out_File, Out_PPM);
            SIO.Write (F, H_A);
            for Y in 0 .. INITIAL_H - 1 loop
               for X in 0 .. INITIAL_W - 1 loop
                  declare
                     P : constant Unsigned_32 := FB (Y * INITIAL_W + X);
                     B : constant Ada.Streams.Stream_Element_Offset :=
                       Ada.Streams.Stream_Element_Offset (X * 3 + 1);
                  begin
                     Row (B)     := Ada.Streams.Stream_Element (Shift_Right (P, 16) and 16#FF#);
                     Row (B + 1) := Ada.Streams.Stream_Element (Shift_Right (P, 8) and 16#FF#);
                     Row (B + 2) := Ada.Streams.Stream_Element (P and 16#FF#);
                  end;
               end loop;
               SIO.Write (F, Row);
            end loop;
            SIO.Close (F);
         end;
      end if;

      --  1. Verify clicking the "File" menubar title opens the File menu.
      V.Handle_Pointer (View, Controls, 20, 12, UI.Controls.Pointer_Press, Handled, Action);
      V.Handle_Pointer (View, Controls, 20, 12, UI.Controls.Pointer_Release, Handled, Action);
      Step_Frame;
      if not V.Is_Menu_Open (View) then
         Ada.Text_IO.Put_Line ("FAIL: clicking File menu did not open popup");
         raise Program_Error;
      end if;
      --  Press Escape to dismiss menu.
      V.Handle_Key (View, K."+" (K.Escape), Handled, Action);
      Step_Frame;
      if V.Is_Menu_Open (View) then
         Ada.Text_IO.Put_Line ("FAIL: Escape did not dismiss File menu");
         raise Program_Error;
      end if;

      --  2. Verify clicking the "New" toolbar button (below menubar) activates.
      declare
         TB_Y     : constant Natural := CuBit.UI_Metrics.Menu_Bar_Height + 18;
         Had_Cmds : constant Boolean := View.Studio.Program.Cmd_Count > 0;
         Prev_Sel : constant Natural := View.Studio.Pack_Selected;
      begin
         UI.State.Set_Pointer (UI_St, 20, TB_Y, down => True, pressed => True, enabled => True);
         Step_Frame;
         UI.State.Set_Pointer (UI_St, 20, TB_Y, down => False, released => True, enabled => True);
         Step_Frame;
         if Had_Cmds and then View.Studio.Program.Cmd_Count /= 0 then
            Ada.Text_IO.Put_Line ("FAIL: clicking New toolbar button did not activate");
            raise Program_Error;
         end if;
         M.Undo (View.Studio);
         View.Studio.Pack_Selected := Prev_Sel;
      end;

      --  2b. Verify keyboard Right arrow nudges selected layer by 1px (+8 fixed)
      if View.Studio.Selected_Layer in 1 .. View.Studio.Program.Cmd_Count then
         declare
            Cmd0 : constant CuBit.CVIF.Command := View.Studio.Program.Cmds (View.Studio.Selected_Layer);
         begin
            V.Handle_Key (View, K."+" (K.Right), Handled, Action);
            declare
               Cmd1 : constant CuBit.CVIF.Command := View.Studio.Program.Cmds (View.Studio.Selected_Layer);
               use type CuBit.CVIF.Shape_Kind;
            begin
               if Cmd0.Kind in CuBit.CVIF.Shape_Polygon | CuBit.CVIF.Shape_Polyline then
                  if Cmd1.Verts (1).X /= Cmd0.Verts (1).X + CuBit.CVIF.Unit_Scale then
                     Ada.Text_IO.Put_Line ("FAIL: Right arrow did not nudge polygon vertex by 1px");
                     raise Program_Error;
                  end if;
               elsif Cmd1.X /= Cmd0.X + CuBit.CVIF.Unit_Scale then
                  Ada.Text_IO.Put_Line ("FAIL: Right arrow did not nudge shape origin by 1px");
                  raise Program_Error;
               end if;
            end;
            M.Undo (View.Studio);
         end;
      end if;

      --  3. Verify Ctrl+Shift+S opens "Save Single Icon As..." prompt, typing
      --     a path + Enter exports a standalone single .cvif (even in pack mode).
      declare
         Before_B   : constant Natural := View.Studio.Encoded_Bytes;
         Tmp_Single : constant String := "/tmp/cubit-icon-studio-single-test.cvif";
         Tmp_Pack   : constant String := "/tmp/cubit-icon-studio-pack-test.cvif";
         Saved_Cmds : Natural;
         Reload_V   : V.View_State;
      begin
         M.Add_Shape_At (View.Studio, CuBit.CVIF.Shape_Bezier_Fill, 192, 192);
         Saved_Cmds := View.Studio.Program.Cmd_Count;

         V.Handle_Key (View, K."+" (K."+" (K.Ctrl, K.Shift), K.S), Handled, Action);
         if not V.Is_Dialog_Open (View) then
            Ada.Text_IO.Put_Line ("FAIL: Ctrl+Shift+S did not open Save Single Icon As dialog");
            raise Program_Error;
         end if;
         --  Default text is selected on prompt open, so typing replaces it.
         V.Handle_Text (View, Tmp_Single, Handled);
         V.Handle_Key (View, K."+" (K.Enter), Handled, Action);
         if Action /= V.Action_Save_Single_As then
            Ada.Text_IO.Put_Line ("FAIL: accepting Save Single Icon As dialog gave " & Action'Image);
            raise Program_Error;
         end if;
         Dispatch_Action (View, Action, Dummy_R, Dummy_D);
         if not Ada.Directories.Exists (Tmp_Single) then
            Ada.Text_IO.Put_Line ("FAIL: Save Single Icon As did not write " & Tmp_Single);
            raise Program_Error;
         end if;

         V.Initialize (Reload_V);
         Load_File (Reload_V, Tmp_Single);
         if Reload_V.Studio.Pack_Loaded or else Reload_V.Studio.Program.Cmd_Count /= Saved_Cmds then
            Ada.Text_IO.Put_Line ("FAIL: reloaded standalone icon mismatch");
            raise Program_Error;
         end if;
         Ada.Directories.Delete_File (Tmp_Single);

         --  Restore pack if Load_File(Reload_V) cleared Has_Pack
         if Arg_Path'Length > 0 then
            Load_File (View, Arg_Path);
            if Has_Pack then
               M.Add_Shape_At (View.Studio, CuBit.CVIF.Shape_Bezier_Fill, 192, 192);
               Save_Pack_To (View, Tmp_Pack);
               if not Ada.Directories.Exists (Tmp_Pack) then
                  Ada.Text_IO.Put_Line ("FAIL: Save_Pack_To did not write " & Tmp_Pack);
                  raise Program_Error;
               end if;
               V.Initialize (Reload_V);
               Load_File (Reload_V, Tmp_Pack);
               if not Reload_V.Studio.Pack_Loaded
                 or else Reload_V.Studio.Program.Cmd_Count /= Saved_Cmds
               then
                  Ada.Text_IO.Put_Line ("FAIL: reloaded pack icon mismatch");
                  raise Program_Error;
               end if;
               Ada.Directories.Delete_File (Tmp_Pack);
            end if;
         end if;

         M.Undo (View.Studio);
         if View.Studio.Encoded_Bytes /= Before_B or else Non_Zero < 10_000 then
            Ada.Text_IO.Put_Line ("FAIL: icon-studio undo or render check");
            raise Program_Error;
         end if;
      end;

      Ada.Text_IO.Put_Line
        ("PASS: icon-studio headless test (rendered_px=" & Non_Zero'Image
         & ", encoded_bytes=" & View.Studio.Encoded_Bytes'Image & ")");
   end Run_Headless_Test;

   procedure Run_Bench (Arg_Path : String) is
      View     : V.View_State;
      UI_St    : UI.State.UI_State;
      Controls : UI.Controls.Control_Map;
      Colors   : constant UI.Theme := UI.Classic;
      Action   : V.Host_Action;
      type Pixel_Buf is array (0 .. 1920 * 1080 - 1) of aliased Unsigned_32;
      type Pixel_Buf_Access is access Pixel_Buf;
      FB       : constant Pixel_Buf_Access := new Pixel_Buf'(others => 0);
      T0, T1   : Ada.Calendar.Time;
      use type Ada.Calendar.Time;
   begin
      V.Initialize (View);
      if Arg_Path'Length > 0 then
         Load_File (View, Arg_Path);
      end if;
      --  Warm up 1 frame
      declare
         C : constant UI.Canvas :=
           (addr => FB (0)'Address, width => 1120, height => 720, pitch => 1120 * 4, others => <>);
      begin
         UI.State.Begin_Frame (UI_St);
         UI.Controls.Clear (Controls);
         V.Render (View, C, UI_St, Controls, (0, 0, 1120, 720), Colors,
                   (if Has_Pack then Pack_Buf.all else [0 .. -1 => 0]), Action);
         UI.State.Finish_Frame (UI_St);
      end;

      T0 := Ada.Calendar.Clock;
      for I in 0 .. 59 loop
         declare
            W : constant Natural := 900 + I * 16;
            H : constant Natural := 600 + I * 8;
            C : constant UI.Canvas :=
              (addr => FB (0)'Address, width => W, height => H, pitch => W * 4, others => <>);
         begin
            UI.State.Begin_Frame (UI_St);
            UI.Controls.Clear (Controls);
            V.Render (View, C, UI_St, Controls, (0, 0, W, H), Colors,
                      (if Has_Pack then Pack_Buf.all else [0 .. -1 => 0]), Action);
            UI.State.Finish_Frame (UI_St);
         end;
      end loop;
      T1 := Ada.Calendar.Clock;
      Ada.Text_IO.Put_Line
        ("BENCH: 60 resize frames (900x600..1844x1072) = "
         & Duration'Image (T1 - T0) & " s");
   end Run_Bench;

   Headless : Boolean := False;
   Bench    : Boolean := False;
   Arg_File : String (1 .. 512) := [others => ' '];
   Arg_Len  : Natural := 0;
   PPM_Path : String (1 .. 512) := [others => ' '];
   PPM_Len  : Natural := 0;
begin
   declare
      I : Positive := 1;
   begin
      while I <= Ada.Command_Line.Argument_Count loop
         declare
            A : constant String := Ada.Command_Line.Argument (I);
         begin
            if A = "--test" then
               Headless := True;
            elsif A = "--bench" then
               Bench := True;
            elsif A = "--snapshot" and then I < Ada.Command_Line.Argument_Count then
               I := I + 1;
               declare
                  P : constant String := Ada.Command_Line.Argument (I);
               begin
                  PPM_Len := Natural'Min (P'Length, PPM_Path'Length);
                  PPM_Path (1 .. PPM_Len) := P (P'First .. P'First + PPM_Len - 1);
                  Headless := True;
               end;
            else
               Arg_Len := Natural'Min (A'Length, Arg_File'Length);
               Arg_File (1 .. Arg_Len) := A (A'First .. A'First + Arg_Len - 1);
            end if;
         end;
         I := I + 1;
      end loop;
   end;

   if Bench then
      Run_Bench (Arg_File (1 .. Arg_Len));
      return;
   end if;
   if Headless then
      Run_Headless_Test (Arg_File (1 .. Arg_Len), PPM_Path (1 .. PPM_Len));
      return;
   end if;

   if SDL_Open (INITIAL_W, INITIAL_H) = 0 then
      Ada.Text_IO.Put_Line ("icon-studio: SDL_Init failed (no display?)");
      return;
   end if;

   declare
      View     : V.View_State;
      UI_St    : UI.State.UI_State;
      Controls : UI.Controls.Control_Map;
      Colors   : constant UI.Theme := UI.Classic;
      Running  : Boolean := True;
      Dirty    : Boolean := True;
      Ev       : SDL_Event;
      Action   : V.Host_Action;
   begin
      V.Initialize (View);
      if Arg_Len > 0 then
         Load_File (View, Arg_File (1 .. Arg_Len));
      end if;

      while Running loop
         if Dirty then
            declare
               Pix : System.Address;
               W, H, Pitch : int;
            begin
               if SDL_Surface (Pix, W, H, Pitch) /= 0 and then W > 0 and then H > 0 then
                  declare
                     C : constant UI.Canvas :=
                       (addr => Pix, width => Natural (W), height => Natural (H),
                        pitch => Natural (Pitch), others => <>);
                     Full : constant UI.Rect := (0, 0, Natural (W), Natural (H));
                  begin
                     UI.State.Begin_Frame (UI_St);
                     UI.Controls.Clear (Controls);
                     V.Render
                       (View, C, UI_St, Controls, Full, Colors,
                        (if Has_Pack then Pack_Buf.all else [0 .. -1 => 0]),
                        Action);
                     UI.State.Finish_Frame (UI_St);
                     if Action /= V.Action_None then
                        Dispatch_Action (View, Action, Running, Dirty);
                     else
                        Dirty := UI.State.Followup_Render_Requested (UI_St);
                     end if;
                     SDL_Present;
                  end;
               end if;
            end;
         end if;

         --  Wait for the first event; coalesce consecutive Motion events, but
         --  stop draining on Down/Up/Key/Text so menus, dialogs, and buttons
         --  receive every edge cleanly.
         if SDL_Next (Ev, (if Dirty then 0 else 16)) /= 0 then
            declare
               Has_Move   : Boolean := False;
               Move_X     : Natural := 0;
               Move_Y     : Natural := 0;
               Stop_Drain : Boolean := False;

               procedure Process_Event (E : SDL_Event) is
                  Handled : Boolean := False;
                  Act     : V.Host_Action := V.Action_None;
               begin
                  case E.Kind is
                     when None =>
                        null;
                     when Quit_Kind =>
                        Running := False;
                        Stop_Drain := True;
                     when Resized =>
                        Dirty := True;
                     when Key_Kind =>
                        V.Set_Alt_Held (View, E.Alt /= 0);
                        V.Handle_Key (View, SDL_To_Chord (E), Handled, Act);
                        if Handled then
                           Dirty := True;
                        end if;
                        Dispatch_Action (View, Act, Running, Dirty);
                        Stop_Drain := True;
                     when Key_Up_Kind =>
                        V.Set_Alt_Held (View, E.Alt /= 0);
                        Dirty := True;
                     when Text_Kind =>
                        if E.Text_Len > 0 then
                           declare
                              N : constant Natural := Natural'Min (Natural (E.Text_Len), E.Text'Length);
                           begin
                              V.Handle_Text (View, E.Text (1 .. N), Handled);
                              if Handled then
                                 Dirty := True;
                              end if;
                           end;
                        end if;
                        Stop_Drain := True;
                     when Down =>
                        if E.X >= 0 and then E.Y >= 0 then
                           V.Handle_Pointer
                             (View, Controls, Natural (E.X), Natural (E.Y),
                              UI.Controls.Pointer_Press, Handled, Act);
                           if not Handled then
                              UI.State.Set_Pointer
                                (UI_St, Natural (E.X), Natural (E.Y),
                                 down => True, pressed => True, enabled => True);
                           end if;
                           Dispatch_Action (View, Act, Running, Dirty);
                           Has_Move := False;
                           Dirty := True;
                        end if;
                        Stop_Drain := True;
                     when Up =>
                        if E.X >= 0 and then E.Y >= 0 then
                           V.Handle_Pointer
                             (View, Controls, Natural (E.X), Natural (E.Y),
                              UI.Controls.Pointer_Release, Handled, Act);
                           if not Handled then
                              UI.State.Set_Pointer
                                (UI_St, Natural (E.X), Natural (E.Y),
                                 down => False, released => True, enabled => True);
                           else
                              UI.State.Set_Pointer
                                (UI_St, Natural (E.X), Natural (E.Y),
                                 down => False, released => False, enabled => True);
                           end if;
                           Dispatch_Action (View, Act, Running, Dirty);
                        end if;
                        Has_Move := False;
                        Dirty := True;
                        Stop_Drain := True;
                     when Motion =>
                        if E.X >= 0 and then E.Y >= 0 then
                           Has_Move := True;
                           Move_X := Natural (E.X);
                           Move_Y := Natural (E.Y);
                        end if;
                  end case;
               end Process_Event;
            begin
               Process_Event (Ev);
               while Running and then not Stop_Drain and then SDL_Next (Ev, 0) /= 0 loop
                  Process_Event (Ev);
               end loop;

               if Has_Move then
                  declare
                     Handled : Boolean := False;
                     Act     : V.Host_Action := V.Action_None;
                  begin
                     V.Handle_Pointer
                       (View, Controls, Move_X, Move_Y,
                        UI.Controls.Pointer_Move, Handled, Act);
                     if Handled then
                        Dirty := True;
                     elsif not UI.Point_In_Rect (Move_X, Move_Y, View.Canvas_Box) then
                        UI.State.Set_Pointer
                          (UI_St, Move_X, Move_Y,
                           down => UI_St.pointer.down, enabled => True);
                        Dirty := True;
                     end if;
                     Dispatch_Action (View, Act, Running, Dirty);
                  end;
               end if;
            end;
         end if;
      end loop;
   end;

   SDL_Close;
end Icon_Studio_Linux;
