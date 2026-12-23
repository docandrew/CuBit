------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  camera.app: Native CuBitOS USB UVC Webcam Live Preview & Snapshot App.
--
--  @description
--  Connects exclusively to capability-confined camera.svc (Role 64) via
--  CuBit.Camera_Protocol + shared double-buffered Camera_Frame_Buffer,
--  renders live video through standard CuBit.UI.* widgets, saves PNG
--  snapshots to @home/Pictures/, and guarantees immediate Op_Camera_Stop
--  teardown on pause, close, or system shutdown so the hardware LED turns OFF.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;
with System;
with System.Storage_Elements;
with Camera_Frame_Buffer;
with Camera_View;
with CuBit.Camera_Protocol;
with CuBit.Console_Route;
with CuBit.Filesystem_Queues;
with CuBit.Filesystem_Sessions;
with CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Handles.IPC;
with CuBit.Handles.Memory_Objects;
with CuBit.Image;
with CuBit.Keys;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Controls;
with CuBit.UI.Input;
with CuBit.UI.Message_Dialogs;
with CuBit.UI.State;
with CuBit.UI.Tooltips;
with Memory_Object_ABI;
with Startup;
with UVC_Types;

procedure Main is
   package CP   renames CuBit.Camera_Protocol;
   package CFB  renames Camera_Frame_Buffer;
   package CV   renames Camera_View;
   package FS   renames CuBit.Filesystem_Sessions;
   package FQ   renames CuBit.Filesystem_Queues;
   package FSP  renames CuBit.Filesystems;
   package H    renames CuBit.Handles;
   package HIPC renames CuBit.Handles.IPC;
   package MO   renames CuBit.Handles.Memory_Objects;
   package MD   renames CuBit.UI.Message_Dialogs;
   package TT   renames CuBit.UI.Tooltips;
   package Img  renames CuBit.Image;

   use type Memory_Object_ABI.Outcome;
   use type System.Address;
   use type CuBit.UI.App.Open_Result;
   use type CV.Host_Action;
   use type CV.Pixel_Buf_Ptr;
   use type FS.Token;
   use type FS.Wait_Result;
   use type FSP.Open_Options;
   use type UVC_Types.Stream_ID;
   use type Img.Decode_Status;

   INITIAL_WIDTH  : constant Positive := 760;
   INITIAL_HEIGHT : constant Positive := 580;
   MIN_WIDTH      : constant Positive := 520;
   MIN_HEIGHT     : constant Positive := 400;

   Win      : CuBit.UI.App.Window;
   UI_St    : CuBit.UI.State.UI_State;
   Controls : CuBit.UI.Controls.Control_Map;
   View     : aliased CV.View_State;

   Cam_Ep         : H.Endpoint := H.No_Endpoint;
   FB_Mem         : MO.Memory := MO.No_Memory;
   FB_Addr        : System.Address := System.Null_Address;
   Active_Stream  : UVC_Types.Stream_ID := UVC_Types.No_Stream;
   Last_Seq       : Unsigned_64 := 0;
   Last_Poll_Ms   : Unsigned_64 := 0;
   Last_Beat_Ms   : Unsigned_64 := 0;
   Pending_Action : CV.Host_Action := CV.Action_None;

   FS_Session     : FS.Session;
   FS_Open        : Boolean := False;

   type PNG_Buf_Ptr is access Img.Byte_Array;
   procedure Free_PNG_Buf is new Ada.Unchecked_Deallocation (Img.Byte_Array, PNG_Buf_Ptr);

   function Deadline_Ms (Delta_Ms : Unsigned_64) return Unsigned_64 is
      Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
   begin
      if Now <= Unsigned_64'Last - Delta_Ms then
         return Now + Delta_Ms;
      else
         return Unsigned_64'Last;
      end if;
   end Deadline_Ms;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      if S'Length > 0 and then S (S'First) = ' ' then
         return S (S'First + 1 .. S'Last);
      end if;
      return S;
   end Trim_Nat;

   ---------------------------------------------------------------------------
   --  camera.svc Client Helpers
   ---------------------------------------------------------------------------
   procedure Stop_Stream is
      Msg : Message := NULL_MESSAGE;
      Res : HIPC.Call_Result;
      pragma Unreferenced (Res);
   begin
      if Active_Stream /= UVC_Types.No_Stream and then H.Valid (Cam_Ep) then
         Msg.tag := (label => CP.Op_Camera_Stop, length => 1,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (0) := Unsigned_64 (Active_Stream);
         Res := HIPC.Call_With
           (Target   => Cam_Ep,
            Msg      => Msg,
            Deadline => Deadline_Ms (1_500),
            Handles  => [],
            Capacity => 0);
      end if;
      Active_Stream := UVC_Types.No_Stream;
      View.State.Streaming := False;
      View.State.Has_Frame := False;
      Last_Seq := 0;
   end Stop_Stream;

   procedure Start_Stream is
      Msg : Message := NULL_MESSAGE;
      Res : HIPC.Call_Result;
   begin
      if not H.Valid (Cam_Ep) or else not MO.Valid (FB_Mem) then
         return;
      end if;
      if Active_Stream /= UVC_Types.No_Stream then
         return;
      end if;
      Msg.tag := (label => CP.Op_Camera_Start, length => 3,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := 640;
      Msg.words (1) := 480;
      Msg.words (2) := 0;  --  auto format
      Res := HIPC.Call_With
        (Target   => Cam_Ep,
         Msg      => Msg,
         Deadline => Deadline_Ms (4_000),
         Handles  => [1 => HIPC.Copied (MO.Copy (FB_Mem, H.Read_Write))],
         Capacity => 0);
      if Res.Answered and then Msg.tag.label = CP.Reply_OK and then Msg.words (0) /= 0 then
         Active_Stream := UVC_Types.Stream_ID (Msg.words (0) and 16#FFFF_FFFF#);
         View.State.Streaming := True;
         View.State.Frame_W := Natural (CP.Mode_Width (Msg.words (1)));
         View.State.Frame_H := Natural (CP.Mode_Height (Msg.words (1)));
         View.State.Format := CP.Mode_Format (Msg.words (1));
         View.State.FPS := CP.Mode_FPS (Msg.words (1));
         Last_Seq := 0;
         Last_Beat_Ms := CuBit.Monotonic.Milliseconds;
         CV.Set_Notice (View.State, "");
      else
         View.State.Streaming := False;
         CV.Set_Notice (View.State, "Unable to start camera stream.", Is_Error => True);
      end if;
   end Start_Stream;

   procedure Query_Camera_List is
      Msg : Message := NULL_MESSAGE;
      Res : HIPC.Call_Result;
   begin
      if not H.Valid (Cam_Ep) then
         View.State.Service_Connected := False;
         View.State.Camera_Present := False;
         return;
      end if;
      Msg.tag := (label => CP.Op_Camera_List, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Res := HIPC.Call_With
        (Target   => Cam_Ep,
         Msg      => Msg,
         Deadline => Deadline_Ms (1_000),
         Handles  => [],
         Capacity => 0);
      if Res.Answered and then Msg.tag.label = CP.Reply_OK then
         View.State.Service_Connected := True;
         View.State.Camera_Present := (Msg.words (0) and CP.Flag_Camera_Present) /= 0;
         if View.State.Camera_Present then
            View.State.Frame_W := Natural (CP.Mode_Width (Msg.words (1)));
            View.State.Frame_H := Natural (CP.Mode_Height (Msg.words (1)));
            View.State.Format := CP.Mode_Format (Msg.words (1));
            View.State.FPS := CP.Mode_FPS (Msg.words (1));
            View.State.UVC_Ver := CP.Mode_Version (Msg.words (1));
            View.State.Vendor_ID := Unsigned_16 (Msg.words (2) and 16#FFFF#);
            View.State.Product_ID := Unsigned_16 (Shift_Right (Msg.words (2), 16) and 16#FFFF#);
         else
            if Active_Stream /= UVC_Types.No_Stream then
               Stop_Stream;
            end if;
         end if;
      end if;
   end Query_Camera_List;

   procedure Send_Heartbeat (Interrupted : out Boolean) is
      Msg : Message := NULL_MESSAGE;
      Res : HIPC.Call_Result;
   begin
      Interrupted := False;
      if Active_Stream = UVC_Types.No_Stream or else not H.Valid (Cam_Ep) then
         return;
      end if;
      Msg.tag := (label => CP.Op_Camera_Heartbeat, length => 1,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words (0) := Unsigned_64 (Active_Stream);
      Res := HIPC.Call_With
        (Target   => Cam_Ep,
         Msg      => Msg,
         Deadline => Deadline_Ms (500),
         Handles  => [],
         Capacity => 0);
      if not Res.Answered or else Msg.tag.label /= CP.Reply_OK then
         Active_Stream := UVC_Types.No_Stream;
         View.State.Streaming := False;
         View.State.Has_Frame := False;
         CV.Set_Notice (View.State, "Camera stream interrupted.", Is_Error => True);
         Interrupted := True;
      end if;
   end Send_Heartbeat;

   function Poll_New_Frame return Boolean is
      V : CFB.Published_View;
   begin
      if not View.State.Streaming or else FB_Addr = System.Null_Address
        or else View.State.Frame_Pixels = null
      then
         return False;
      end if;

      declare
         FB : CFB.Shared_Buffer with Import, Address => FB_Addr;
      begin
         CFB.Read_Published (FB, V);
         if V.Camera_Gone then
            Stop_Stream;
            View.State.Camera_Present := False;
            return True;
         end if;
         if not V.Valid or else V.Sequence = Last_Seq then
            return False;
         end if;

         declare
            Count : constant Natural := Natural (V.Width) * Natural (V.Height);
         begin
            if Count = 0 or else Count > CFB.Max_Pixels then
               return False;
            end if;
            if V.Slot = 0 then
               for K in 0 .. Count - 1 loop
                  View.State.Frame_Pixels (K) := Img.Pixel (FB.Slot_0 (K));
               end loop;
            else
               for K in 0 .. Count - 1 loop
                  View.State.Frame_Pixels (K) := Img.Pixel (FB.Slot_1 (K));
               end loop;
            end if;
            Last_Seq := V.Sequence;
            View.State.Frame_W := Natural (V.Width);
            View.State.Frame_H := Natural (V.Height);
            View.State.Format := V.Format;
            View.State.Has_Frame := True;
            View.State.Frame_Count := V.Sequence;
            return True;
         end;
      end;
   end Poll_New_Frame;

   ---------------------------------------------------------------------------
   --  Snapshot Save to @home/Pictures/camera-NNNN.png
   ---------------------------------------------------------------------------
   function FS_Status_Text (Status : Unsigned_32) return String is
   begin
      if Status = FSP.REPLY_NO_SPACE then
         return "disk full";
      elsif Status = FSP.REPLY_READ_ONLY then
         return "read-only storage";
      elsif Status = FSP.REPLY_ACCESS_DENIED then
         return "access denied";
      elsif Status = FSP.REPLY_NOT_FOUND then
         return "folder not found";
      elsif Status = FSP.REPLY_IO_ERROR then
         return "I/O error";
      elsif Status = 0 then
         return "filesystem unavailable";
      else
         return "error " & Trim_Nat (Natural (Status and 16#FFFF#));
      end if;
   end FS_Status_Text;

   function Write_File_Bytes
     (Dir_Path   : String;
      Path       : String;
      Data       : Img.Byte_Array;
      Fail_Code  : out Unsigned_32) return Boolean
   is
      use System.Storage_Elements;
      Arena_Base : System.Address;
      Arena_Len  : Unsigned_64;
      Tag        : FS.Token;
      Comp       : FQ.Queues.Completion;
      Got        : Boolean;
      Waited     : FS.Wait_Result;
      Handle     : Unsigned_64 := 0;
      Pos        : Natural := 0;
      Chunk_Max  : constant Natural := 28_672;
      Path_Off   : constant Unsigned_64 := 0;
      Data_Off   : constant Unsigned_64 := 4096;

      function Run_FS
        (Req    : FQ.Request;
         Val    : out Unsigned_64;
         Status : out Unsigned_32) return Boolean
      is
         DL : constant Unsigned_64 := Deadline_Ms (3_000);
      begin
         Val := 0;
         Status := 0;
         if not FS.Can_Submit (FS_Session) then
            return False;
         end if;
         FS.Submit (FS_Session, Req, Tag);
         loop
            FS.Reap (FS_Session, Comp, Got);
            if Got and then Comp.Tag = Tag then
               Val := Comp.Answer.Value;
               Status := Comp.Answer.Status;
               return Status = FSP.REPLY_OK;
            elsif not Got then
               if CuBit.Monotonic.Milliseconds >= DL then
                  return False;
               end if;
               FS.Wait_Answer (FS_Session, DL, Waited);
               if Waited = FS.Queue_Ended then
                  return False;
               end if;
            end if;
         end loop;
      end Run_FS;

      procedure Copy_Path (S : String) is
         P_Mem : array (0 .. 511) of Character with Import, Address => Arena_Base;
      begin
         for I in 0 .. S'Length - 1 loop
            P_Mem (I) := S (S'First + I);
         end loop;
      end Copy_Path;

      Written    : Unsigned_64;
      Op_Status  : Unsigned_32 := 0;
      OK         : Boolean;
   begin
      Fail_Code := 0;
      if not FS_Open or else Path'Length = 0 or else Path'Length > 512
        or else Dir_Path'Length > 512
      then
         return False;
      end if;
      Arena_Base := FS.Arena (FS_Session);
      Arena_Len := FS.Arena_Bytes (FS_Session);
      if Arena_Base = System.Null_Address or else Arena_Len < Data_Off + Unsigned_64 (Chunk_Max) then
         return False;
      end if;

      --  Ensure target folder exists (succeeds on OK or REPLY_ALREADY_EXISTS).
      if Dir_Path'Length > 0 then
         Copy_Path (Dir_Path);
         declare
            Mkdir_Val : Unsigned_64;
            Mkdir_St  : Unsigned_32;
            Mkdir_OK  : constant Boolean :=
              Run_FS
                ((Operation    => FQ.Queue_Mkdir,
                  Length       => Unsigned_64 (Dir_Path'Length),
                  Arena_Offset => Path_Off,
                  others       => <>),
                 Mkdir_Val, Mkdir_St);
            pragma Unreferenced (Mkdir_Val);
         begin
            if not Mkdir_OK and then Mkdir_St /= FSP.REPLY_ALREADY_EXISTS then
               Fail_Code := Mkdir_St;
               --  Continue to Open anyway in case parent already existed under
               --  a narrower scope or mkdir returned an unexpected status.
            end if;
         end;
      end if;

      Copy_Path (Path);
      if not Run_FS
        ((Operation    => FQ.Queue_Open,
          Options      => Unsigned_32 (FSP.OPEN_READ_WRITE or FSP.OPEN_CREATE or FSP.OPEN_TRUNCATE),
          Length       => Unsigned_64 (Path'Length),
          Arena_Offset => Path_Off,
          others       => <>),
         Handle, Op_Status)
      then
         Fail_Code := Op_Status;
         return False;
      end if;

      OK := True;
      while Pos < Data'Length loop
         declare
            Chunk : constant Natural := Natural'Min (Chunk_Max, Data'Length - Pos);
            D_Mem : array (0 .. Chunk_Max - 1) of Unsigned_8
              with Import, Address => Arena_Base + Storage_Offset (Data_Off);
         begin
            for I in 0 .. Chunk - 1 loop
               D_Mem (I) := Data (Data'First + Pos + I);
            end loop;
            if not Run_FS
              ((Operation    => FQ.Queue_Write_At,
                Handle       => Handle,
                Position     => Unsigned_64 (Pos),
                Length       => Unsigned_64 (Chunk),
                Arena_Offset => Data_Off,
                others       => <>),
               Written, Op_Status)
              or else Written = 0
              or else Written > Unsigned_64 (Chunk)
            then
               Fail_Code := (if Op_Status /= 0 then Op_Status else FSP.REPLY_IO_ERROR);
               OK := False;
               exit;
            end if;
            Pos := Pos + Natural (Written);
         end;
      end loop;

      declare
         Aux_Val  : Unsigned_64;
         Flush_St : Unsigned_32;
         Close_St : Unsigned_32;
         pragma Warnings (Off, Aux_Val);
         pragma Warnings (Off, Close_St);
         Flush_OK : constant Boolean :=
           Run_FS ((Operation => FQ.Queue_Flush, Handle => Handle, others => <>), Aux_Val, Flush_St);
         Ignore_Close : constant Boolean :=
           Run_FS ((Operation => FQ.Queue_Close, Handle => Handle, others => <>), Aux_Val, Close_St);
         pragma Unreferenced (Ignore_Close);
      begin
         if OK and then not Flush_OK then
            Fail_Code := Flush_St;
            OK := False;
         end if;
      end;
      return OK;
   end Write_File_Bytes;

   function File_Exists (Path : String) return Boolean is
      Arena_Base : System.Address;
      Tag        : FS.Token;
      Comp       : FQ.Queues.Completion;
      Got        : Boolean;
      Waited     : FS.Wait_Result;
      Handle     : Unsigned_64 := 0;
      DL         : constant Unsigned_64 := Deadline_Ms (1_000);
   begin
      if not FS_Open or else Path'Length = 0 or else Path'Length > 512 then
         return False;
      end if;
      Arena_Base := FS.Arena (FS_Session);
      if Arena_Base = System.Null_Address or else not FS.Can_Submit (FS_Session) then
         return False;
      end if;
      declare
         P_Mem : array (0 .. 511) of Character with Import, Address => Arena_Base;
      begin
         for I in 0 .. Path'Length - 1 loop
            P_Mem (I) := Path (Path'First + I);
         end loop;
      end;
      FS.Submit
        (FS_Session,
         (Operation    => FQ.Queue_Open,
          Options      => Unsigned_32 (FSP.OPEN_READ_ONLY),
          Length       => Unsigned_64 (Path'Length),
          Arena_Offset => 0,
          others       => <>),
         Tag);
      loop
         FS.Reap (FS_Session, Comp, Got);
         if Got and then Comp.Tag = Tag then
            if Comp.Answer.Status = FSP.REPLY_OK then
               Handle := Comp.Answer.Value;
               if FS.Can_Submit (FS_Session) then
                  FS.Submit (FS_Session, (Operation => FQ.Queue_Close, Handle => Handle, others => <>), Tag);
                  loop
                     FS.Reap (FS_Session, Comp, Got);
                     exit when Got and then Comp.Tag = Tag;
                     exit when CuBit.Monotonic.Milliseconds >= DL;
                     FS.Wait_Answer (FS_Session, DL, Waited);
                     exit when Waited = FS.Queue_Ended;
                  end loop;
               end if;
               return True;
            end if;
            return False;
         elsif not Got then
            exit when CuBit.Monotonic.Milliseconds >= DL;
            FS.Wait_Answer (FS_Session, DL, Waited);
            exit when Waited = FS.Queue_Ended;
         end if;
      end loop;
      return False;
   end File_Exists;

   procedure Take_Snapshot is
      Out_Len   : Natural := 0;
      Status    : Img.Decode_Status := Img.Unknown_Format;
      Buf       : PNG_Buf_Ptr := null;
      Required  : Positive;
      Fail_Code : Unsigned_32 := 0;
      Candidate : Natural := View.State.Snapshot_Count + 1;
   begin
      if not View.State.Has_Frame or else View.State.Frame_Pixels = null
        or else View.State.Frame_W = 0 or else View.State.Frame_H = 0
      then
         return;
      end if;
      Required := Img.PNG_Max_Encoded_Bytes (View.State.Frame_W, View.State.Frame_H);
      begin
         Buf := new Img.Byte_Array (1 .. Required);
      exception
         when Storage_Error =>
            CV.Set_Notice (View.State, "Out of memory encoding snapshot.", Is_Error => True);
            return;
      end;
      Img.Encode_PNG
        (View.State.Frame_Pixels.all, View.State.Frame_W, View.State.Frame_H,
         Buf.all, Out_Len, Status);
      if Status /= Img.OK or else Out_Len = 0 then
         Free_PNG_Buf (Buf);
         CV.Set_Notice (View.State, "Snapshot encode failed.", Is_Error => True);
         return;
      end if;

      --  Advance past existing files so relaunching Camera never overwrites
      --  earlier snapshots, and only commit Snapshot_Count after save succeeds.
      for Probe in 1 .. 256 loop
         pragma Unreferenced (Probe);
         exit when not File_Exists ("@home/Pictures/camera-" & Trim_Nat (Candidate) & ".png");
         Candidate := Candidate + 1;
      end loop;

      declare
         Name : constant String := "camera-" & Trim_Nat (Candidate) & ".png";
         Path : constant String := "@home/Pictures/" & Name;
         OK   : constant Boolean :=
           Write_File_Bytes ("@home/Pictures", Path, Buf (1 .. Out_Len), Fail_Code);
      begin
         Free_PNG_Buf (Buf);
         if OK then
            View.State.Snapshot_Count := Candidate;
            CV.Set_Notice (View.State, "Saved " & Path);
         else
            CV.Set_Notice
              (View.State,
               "Could not save " & Name & " (" & FS_Status_Text (Fail_Code) & ").",
               Is_Error => True);
         end if;
      end;
   end Take_Snapshot;

   procedure Execute_Action (Act : CV.Host_Action; Running : in out Boolean) is
   begin
      case Act is
         when CV.Action_None =>
            null;
         when CV.Action_Toggle_Preview =>
            if View.State.Streaming then
               Stop_Stream;
               CV.Set_Notice (View.State, "Camera stopped (hardware LED off).");
            else
               Start_Stream;
            end if;
         when CV.Action_Take_Snapshot =>
            Take_Snapshot;
         when CV.Action_Close =>
            Stop_Stream;
            Running := False;
      end case;
   end Execute_Action;

   ---------------------------------------------------------------------------
   --  CuBit.UI.App Callbacks
   ---------------------------------------------------------------------------
   procedure Render (Win_Arg : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      C      : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (Win_Arg, Damage);
      Full   : constant CuBit.UI.Rect := CuBit.UI.App.Full_Rect (Win_Arg);
      Colors : constant CuBit.UI.Theme := CuBit.UI.Current_Theme;
      Act    : CV.Host_Action := CV.Action_None;
   begin
      CuBit.UI.State.Begin_Frame (UI_St);
      CV.Render (View, C, Full, Damage, Colors, UI_St, Controls, Act);
      CuBit.UI.State.Finish_Frame (UI_St);
      if Act /= CV.Action_None then
         Pending_Action := Act;
      end if;
   end Render;

   procedure Handle_Event
     (Win_Arg : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now_Ms  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect := (0, 0, 0, 0);
   begin
      if Pending_Action /= CV.Action_None then
         declare
            Act : constant CV.Host_Action := Pending_Action;
         begin
            Pending_Action := CV.Action_None;
            Execute_Action (Act, Running);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;

      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Stop_Stream;
         Running := False;
         return;
      end if;

      if MD.Is_Open (View.Help_Dialog) then
         declare
            Ans : MD.Answer;
            pragma Warnings (Off, Ans);
         begin
            if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
               MD.Handle_Key (View.Help_Dialog, CuBit.UI.Input.Chord_Of (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Press,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Release,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
               MD.Handle_Pointer
                 (View.Help_Dialog, CuBit.UI.Controls.Pointer_Move,
                  CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event), Ans);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
         return;
      end if;

      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         TT.Dismiss (View.Tip, Tip_Dmg);
         declare
            Chord   : constant CuBit.Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
            Handled : Boolean := False;
            Act     : CV.Host_Action := CV.Action_None;
            Prev_F  : constant CuBit.UI.Controls.Control_ID := View.Focus.Focused;
         begin
            CV.Handle_Key (View, Chord, Handled, Act);
            if View.Focus.Focused /= Prev_F then
               TT.Focus_On (View.Tip, View.Tips, Controls, View.Focus.Focused, Now_Ms, Tip_Dmg);
            end if;
            if Handled then
               Execute_Action (Act, Running);
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               return;
            end if;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         TT.Dismiss (View.Tip, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         TT.Pointer_At
           (View.Tip, View.Tips, Controls,
            CuBit.UI.Input.Pointer_X (Event), CuBit.UI.Input.Pointer_Y (Event),
            Now_Ms, Tip_Dmg);
         if not CuBit.UI.Is_Empty (Tip_Dmg) then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
      end if;
   end Handle_Event;

   function Next_Deadline return Unsigned_64 is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Due : constant Unsigned_64 := TT.Next_Deadline (View.Tip);
      Base    : constant Unsigned_64 :=
        (if View.State.Streaming then Now + 33 else Now + 500);
   begin
      if Pending_Action /= CV.Action_None then
         return 1;
      end if;
      if Tip_Due /= 0 and then Tip_Due < Base then
         return Tip_Due;
      end if;
      return Base;
   end Next_Deadline;

   procedure On_Deadline
     (Win_Arg : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Now     : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
      Tip_Dmg : CuBit.UI.Rect := (0, 0, 0, 0);
   begin
      TT.Tick (View.Tip, View.Tips, Now, Tip_Dmg);
      if not CuBit.UI.Is_Empty (Tip_Dmg) then
         Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
      end if;

      if Pending_Action /= CV.Action_None then
         declare
            Act : constant CV.Host_Action := Pending_Action;
         begin
            Pending_Action := CV.Action_None;
            Execute_Action (Act, Running);
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end;
      end if;

      if View.State.Streaming then
         if Poll_New_Frame then
            Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
         end if;
         if Now >= Last_Beat_Ms + 1_000 then
            declare
               Interrupted : Boolean := False;
            begin
               Send_Heartbeat (Interrupted);
               Last_Beat_Ms := Now;
               if Interrupted then
                  Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
               end if;
            end;
         end if;
      elsif Now >= Last_Poll_Ms + 1_000 then
         declare
            Was_Present : constant Boolean := View.State.Camera_Present;
         begin
            Query_Camera_List;
            Last_Poll_Ms := Now;
            if View.State.Camera_Present /= Was_Present then
               if View.State.Camera_Present then
                  Start_Stream;
               end if;
               Dirty := CuBit.UI.App.Full_Rect (Win_Arg);
            end if;
         end;
      end if;
   end On_Deadline;

   procedure On_Shutdown
     (Win_Arg : in out CuBit.UI.App.Window;
      Reason  : CuBit.UI.Input.Close_Reason)
   is
      pragma Unreferenced (Win_Arg, Reason);
   begin
      Stop_Stream;
   end On_Shutdown;

   procedure Run_App is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render,
      Handle_Event  => Handle_Event,
      Next_Deadline => Next_Deadline,
      On_Deadline   => On_Deadline,
      Save_Recovery => On_Shutdown);

   Open_Res : CuBit.UI.App.Open_Result;
   Ignore_B : Boolean;
   Ignore_M : Memory_Object_ABI.Outcome;
   pragma Unreferenced (Ignore_B, Ignore_M);
begin
   CuBit.Console_Route.Route_Named ("logstore");

   CV.Initialize (View);
   View.State.Frame_Pixels := new Img.Pixel_Buffer (0 .. CFB.Max_Pixels - 1);

   if Startup.Camera.Present then
      Cam_Ep := Startup.Camera.Value;
   end if;
   if Startup.Filesystem.Present then
      FS.Open (FS_Session, Startup.Filesystem.Value, Arena_Pages => 8, Opened => FS_Open);
   end if;

   if MO.Create (MO.Own_Process, CFB.Buffer_Pages, Writable => True,
                 Item => FB_Mem, Grant => True) = Memory_Object_ABI.Done
   then
      if MO.Map (FB_Mem, Writable => True, Address => FB_Addr) /= Memory_Object_ABI.Done then
         FB_Addr := System.Null_Address;
         Ignore_B := MO.Close (FB_Mem);
         FB_Mem := MO.No_Memory;
      end if;
   end if;

   Query_Camera_List;
   if View.State.Camera_Present then
      Start_Stream;
   end if;

   CuBit.UI.App.Open
     (Win,
      width            => INITIAL_WIDTH,
      height           => INITIAL_HEIGHT,
      flags            => CuBit.UI.App.WINDOW_FLAG_DECORATED
                          or CuBit.UI.App.WINDOW_FLAG_RESIZABLE
                          or CuBit.UI.App.WINDOW_FLAG_MINIMIZABLE
                          or CuBit.UI.App.WINDOW_FLAG_MAXIMIZABLE
                          or CuBit.UI.App.WINDOW_FLAG_CLOSEABLE,
      Result           => Open_Res,
      title            => "Camera",
      protected_frames => True,
      minimum_width    => MIN_WIDTH,
      minimum_height   => MIN_HEIGHT);

   if Open_Res = CuBit.UI.App.Opened then
      Run_App (Win);
      CuBit.UI.App.Close (Win);
   end if;

   --  Always guarantee Alt-0 hardware LED teardown before process exit.
   Stop_Stream;
   if FS_Open then
      FS.Close (FS_Session);
   end if;
   if MO.Valid (FB_Mem) then
      Ignore_M := MO.Unmap (FB_Mem);
      Ignore_B := MO.Close (FB_Mem);
   end if;
end Main;
