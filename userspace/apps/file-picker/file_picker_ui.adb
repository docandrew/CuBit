------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;
with Endpoint_ABI;
with CuBit.Directory_Pages;
with CuBit.File_Selection;
with CuBit.Filesystem.Client;
with CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.Runtime;
with CuBit.Handles.IPC;
with CuBit.Keys;
with CuBit.Memory_Loans;
with CuBit.Monotonic;
with CuBit.Process_IDs;
with CuBit.UI;
with CuBit.UI.App;
with CuBit.UI.Async_Worker;
with CuBit.UI.Controls;
with CuBit.UI.File_Dialogs;
with CuBit.UI.Input;
with CuBit.UI.State;

package body File_Picker_UI is
   package Dialogs renames CuBit.UI.File_Dialogs;
   package DP      renames CuBit.Directory_Pages;
   package F       renames CuBit.Foundation;
   package FPP     renames CuBit.File_Picker_Protocol;
   package FS      renames CuBit.Filesystems;
   package FSC     renames CuBit.Filesystem.Client;
   package H       renames CuBit.Handles;
   package IPC     renames CuBit.Handles.IPC;
   package Keys    renames CuBit.Keys;
   package M       renames CuBit.Messages;
   use type Dialogs.Dialog_Action, Dialogs.Dialog_Mode, Dialogs.Event_Kind;
   use type FPP.Pick_Flags, FSC.Outcome_Kind, Keys.Key, CuBit.UI.App.Open_Result;

   DEFAULT_WIN_W : constant Positive := 680;
   DEFAULT_WIN_H : constant Positive := 450;
   MIN_WIN_W     : constant Positive := 540;
   MIN_WIN_H     : constant Positive := 360;
   IPC_POLL_MS   : constant Unsigned_64 := 80;
   IO_TIMEOUT_MS : constant Unsigned_64 := 4_000;

   type File_List_Ptr is access CuBit.File_Selection.File_List;
   procedure Free_List_Raw is new Ada.Unchecked_Deallocation
     (CuBit.File_Selection.File_List, File_List_Ptr);

   procedure Free_List (Ptr : in out File_List_Ptr) is
   begin
      if Ptr /= null then
         Free_List_Raw (Ptr);
      end if;
   end Free_List;

   function Lower_Ch (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Less_CI (A, B : CuBit.File_Selection.File_Name) return Boolean is
      N : constant Natural := Natural'Min (A.Length, B.Length);
   begin
      for I in 1 .. N loop
         declare
            CA : constant Character := Lower_Ch (A.Text (I));
            CB : constant Character := Lower_Ch (B.Text (I));
         begin
            if CA /= CB then
               return CA < CB;
            end if;
         end;
      end loop;
      return A.Length < B.Length;
   end Less_CI;

   procedure Sort_File_List (List : in out CuBit.File_Selection.File_List) is
   begin
      if List.Count <= 1 then
         return;
      end if;
      for I in 2 .. List.Count loop
         declare
            Key : constant CuBit.File_Selection.File_Name := List.Names (I);
            J   : Natural := I - 1;
         begin
            while J >= 1 and then Less_CI (Key, List.Names (J)) loop
               List.Names (J + 1) := List.Names (J);
               J := J - 1;
            end loop;
            List.Names (J + 1) := Key;
         end;
      end loop;
   end Sort_File_List;

   procedure Set_Bounded (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Set_Bounded;

   type Place_Def is record
      Label : String (1 .. 24) := [others => ' '];
      LLen  : Natural := 0;
      Path  : String (1 .. 64) := [others => ' '];
      PLen  : Natural := 0;
   end record;
   Places_Cap : constant := 8;
   Places_Tbl : array (1 .. Places_Cap) of Place_Def;
   Places_Cnt : Natural := 0;

   procedure Add_Place_Def (Label, Path : String) is
   begin
      if Places_Cnt >= Places_Cap then
         return;
      end if;
      Places_Cnt := Places_Cnt + 1;
      Set_Bounded (Places_Tbl (Places_Cnt).Label, Places_Tbl (Places_Cnt).LLen, Label);
      Set_Bounded (Places_Tbl (Places_Cnt).Path, Places_Tbl (Places_Cnt).PLen, Path);
   end Add_Place_Def;

   procedure Init_Places is
   begin
      if Places_Cnt > 0 then
         return;
      end if;
      Add_Place_Def ("Home", "@home/");
      Add_Place_Def ("Documents", "@home/Documents/");
      Add_Place_Def ("Downloads", "@home/Downloads/");
      Add_Place_Def ("Pictures", "@home/Pictures/");
      Add_Place_Def ("Music", "@home/Music/");
      Add_Place_Def ("Videos", "@home/Videos/");
      Add_Place_Def ("VM Host", "@vmhost/");
   end Init_Places;

   type Dir_Job is record
      Gen      : Unsigned_32 := 0;
      Path     : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
      Path_Len : Natural := 0;
   end record;

   type Dir_Result is record
      Gen         : Unsigned_32 := 0;
      Ok          : Boolean := False;
      Path        : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
      Path_Len    : Natural := 0;
      Folders_Ptr : File_List_Ptr := null;
      Files_Ptr   : File_List_Ptr := null;
      Err         : String (1 .. 128) := [others => ' '];
      Err_Len     : Natural := 0;
   end record;

   Empty_Job    : constant Dir_Job := (others => <>);
   Empty_Result : constant Dir_Result := (others => <>);
   Empty_List   : constant CuBit.File_Selection.File_List := (others => <>);

   FS_EP         : H.Endpoint := H.No_Endpoint;
   Worker_Up     : Boolean := False;

   --  Active dialog state during Show_And_Wait.
   Win           : CuBit.UI.App.Window;
   UI_St         : CuBit.UI.State.UI_State;
   Controls      : CuBit.UI.Controls.Control_Map;
   Dialog        : Dialogs.Dialog_State;
   Cur_Caller    : M.Process_ID := M.No_Process;
   List_Gen      : Unsigned_32 := 0;
   Cur_Loc       : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
   Cur_Loc_Len   : Natural := 0;
   Active_Place  : Dialogs.Place_Count := 0;
   Pointer_Down  : Boolean := False;
   Last_Click_Ms : Unsigned_64 := 0;
   Last_Click_X  : Natural := 0;
   Last_Click_Y  : Natural := 0;

   Out_Kind      : UI_Result_Kind := Result_Cancelled;
   Out_Path      : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
   Out_Path_Len  : Natural := 0;
   Picked_Files  : File_List_Ptr := null;
   Picked_Dir    : String (1 .. FPP.Max_Path_Bytes) := [others => ' '];
   Picked_Dir_Len : Natural := 0;

   procedure Execute_List_Dir (Job : Dir_Job; Res : out Dir_Result) is
      Loan   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      LoanOK : Boolean := False;
   begin
      Res := Empty_Result;
      Res.Gen := Job.Gen;
      Res.Path := Job.Path;
      Res.Path_Len := Job.Path_Len;

      if not H.Valid (FS_EP) then
         Set_Bounded (Res.Err, Res.Err_Len, "Filesystem service not connected");
         return;
      end if;

      CuBit.Memory_Loans.Create_Mapped (1, Loan, LoanOK);
      if not LoanOK then
         Set_Bounded (Res.Err, Res.Err_Len, "Could not allocate directory transfer buffer");
         return;
      end if;

      declare
         Raw  : constant String := Job.Path (1 .. Job.Path_Len);
         Last : Natural := Raw'Last;
      begin
         if Raw'Length > 1 and then Raw (Last) = '/' then
            declare
               Slash : Natural := Raw'First;
            begin
               while Slash <= Last and then Raw (Slash) /= '/' loop
                  Slash := Slash + 1;
               end loop;
               if Slash < Last then
                  Last := Last - 1;
               end if;
            end;
         end if;
         declare
            Q         : constant String := Raw (Raw'First .. Last);
            Dir_Reply : FS.Open_Directory_Reply;
            Outcome   : FSC.Outcome_Kind;
            Dir       : FS.Directory_Handle;
         begin
            FSC.Open_Directory
              (FS_EP, Q, Loan, Dir_Reply, Outcome,
               Deadline_Ms => F.Milliseconds (IO_TIMEOUT_MS));
            if Outcome = FSC.Not_Found then
               Res.Ok := True;
               CuBit.Memory_Loans.Close (Loan);
               return;
            elsif Outcome /= FSC.Done then
               if Outcome = FSC.Access_Denied then
                  Set_Bounded (Res.Err, Res.Err_Len, "Folder outside file picker scope");
               else
                  Set_Bounded (Res.Err, Res.Err_Len, "Could not open folder");
               end if;
               CuBit.Memory_Loans.Close (Loan);
               return;
            end if;
            Dir := Dir_Reply.Handle;
            Res.Folders_Ptr := new CuBit.File_Selection.File_List;
            Res.Files_Ptr   := new CuBit.File_Selection.File_List;
            Res.Ok := True;
            for Page_I in 1 .. 256 loop
               FSC.Read_Directory_Page
                 (FS_EP, Dir, Loan, Outcome,
                  Deadline_Ms      => F.Milliseconds (IO_TIMEOUT_MS),
                  Include_Metadata => False);
               exit when Outcome /= FSC.Done;
               declare
                  Shared : constant DP.Page with Import, Address => Loan.Base;
                  Copy   : constant DP.Page := Shared;
                  Valid, Ended, Accepted : Boolean := False;
                  Entries : DP.Entry_Count := 0;
                  Used    : DP.Used_Bytes := DP.Header_Bytes;
                  Resume, Stamp : Unsigned_64 := 0;
                  Offset  : Natural := DP.Header_Bytes;
                  Item    : DP.Facts;
                  NameB   : DP.Name_Bytes;
                  NameL   : DP.Name_Length := 0;
                  NextOff : Natural := 0;
                  GotE    : Boolean := False;
               begin
                  DP.Check (Copy, Valid, Entries, Used, Ended, Resume, Stamp);
                  pragma Unreferenced (Resume, Stamp);
                  exit when not Valid;
                  for E in 1 .. Entries loop
                     DP.Get (Copy, Offset, Used, Item, NameB, NameL, NextOff, GotE);
                     exit when not GotE;
                     if NameL > 0 then
                        declare
                           S : String (1 .. NameL);
                        begin
                           for K in 1 .. NameL loop
                              S (K) := Character'Val (NameB (K));
                           end loop;
                           if S /= "." and then S /= ".."
                             and then S (1) /= '.' and then S (1) /= '@'
                           then
                              if Item.Kind = DP.Kind_Directory then
                                 CuBit.File_Selection.Append (Res.Folders_Ptr.all, S, Accepted);
                              elsif Item.Kind = DP.Kind_File then
                                 CuBit.File_Selection.Append (Res.Files_Ptr.all, S, Accepted);
                              end if;
                           end if;
                        end;
                     end if;
                     Offset := NextOff;
                  end loop;
                  exit when Ended;
               end;
            end loop;
            Sort_File_List (Res.Folders_Ptr.all);
            Sort_File_List (Res.Files_Ptr.all);
            FSC.Close_Directory
              (FS_EP, Dir, Outcome,
               Deadline_Ms => F.Milliseconds (IO_TIMEOUT_MS));
         end;
      end;
      CuBit.Memory_Loans.Close (Loan);
   end Execute_List_Dir;

   package Dir_Worker is new CuBit.UI.Async_Worker
     (Job_Type       => Dir_Job,
      Result_Type    => Dir_Result,
      Empty_Job      => Empty_Job,
      Empty_Result   => Empty_Result,
      Execute        => Execute_List_Dir,
      Queue_Capacity => 16);

   function Can_Go_Up (Path : String) return Boolean is
      Slashes : Natural := 0;
   begin
      for C of Path loop
         if C = '/' then
            Slashes := Slashes + 1;
         end if;
      end loop;
      return Slashes >= 2;
   end Can_Go_Up;

   function Parent_Of (Path : String) return String is
      Last : Natural := Path'Last;
   begin
      if Last > Path'First and then Path (Last) = '/' then
         Last := Last - 1;
      end if;
      while Last > Path'First and then Path (Last) /= '/' loop
         Last := Last - 1;
      end loop;
      if Last >= Path'First and then Path (Last) = '/' then
         return Path (Path'First .. Last);
      end if;
      return Path;
   end Parent_Of;

   procedure Request_List (Path : String) is
      J   : Dir_Job := Empty_Job;
      Acc : Boolean := False;
   begin
      List_Gen := List_Gen + 1;
      Set_Bounded (Cur_Loc, Cur_Loc_Len, Path);
      Dialogs.Set_Loading (Dialog, True, Path);
      J.Gen := List_Gen;
      Set_Bounded (J.Path, J.Path_Len, Path);
      Dir_Worker.Submit (J, Acc);
      if not Acc then
         Dialogs.Set_Error (Dialog, "Filesystem busy — try again");
      end if;
   end Request_List;

   procedure Render_Picker (W : in out CuBit.UI.App.Window; Damage : CuBit.UI.Rect) is
      C : constant CuBit.UI.Canvas := CuBit.UI.App.Canvas (W, Damage);
   begin
      CuBit.UI.Controls.Clear (Controls);
      Dialogs.Draw (C, Dialog, CuBit.UI.Current_Theme);
   end Render_Picker;

   procedure Apply_Dialog_Action
     (Act     : Dialogs.Dialog_Action;
      Running : in out Boolean)
   is
   begin
      case Act is
         when Dialogs.No_Action =>
            null;
         when Dialogs.Cancelled =>
            Out_Kind := Result_Cancelled;
            Running  := False;
         when Dialogs.Enter_Folder =>
            declare
               Sub : constant String := Dialogs.Selected_Folder (Dialog);
            begin
               if Sub'Length > 0 then
                  Active_Place := 0;
                  Request_List (Cur_Loc (1 .. Cur_Loc_Len) & Sub & "/");
               end if;
            end;
         when Dialogs.Go_Up =>
            declare
               Cur : constant String := Cur_Loc (1 .. Cur_Loc_Len);
            begin
               if Can_Go_Up (Cur) then
                  Active_Place := 0;
                  Request_List (Parent_Of (Cur));
               end if;
            end;
         when Dialogs.Select_Place =>
            declare
               Idx : constant Natural := Dialogs.Selected_Place (Dialog);
            begin
               if Idx in 1 .. Places_Cnt then
                  Active_Place := Dialogs.Place_Count (Idx);
                  Request_List (Places_Tbl (Idx).Path (1 .. Places_Tbl (Idx).PLen));
               end if;
            end;
         when Dialogs.Submit_Folder =>
            declare
               Sub  : constant String := Dialogs.Selected_Folder (Dialog);
               Cur  : constant String := Cur_Loc (1 .. Cur_Loc_Len);
               Full : constant String := (if Sub'Length > 0 then Cur & Sub & "/" else Cur);
            begin
               Set_Bounded (Out_Path, Out_Path_Len, Full);
               Out_Kind := Result_Folder;
               Running  := False;
            end;
         when Dialogs.Submit =>
            if Dialogs.Mode (Dialog) = Dialogs.Open_Folder then
               declare
                  Sub  : constant String := Dialogs.Selected_Folder (Dialog);
                  Cur  : constant String := Cur_Loc (1 .. Cur_Loc_Len);
                  Full : constant String := (if Sub'Length > 0 then Cur & Sub & "/" else Cur);
               begin
                  Set_Bounded (Out_Path, Out_Path_Len, Full);
                  Out_Kind := Result_Folder;
                  Running  := False;
                  return;
               end;
            end if;
            if Dialogs.Mode (Dialog) in Dialogs.Open_File | Dialogs.Open_File_Or_Folder
              and then Dialogs.Selected_File_Count (Dialog) > 1
            then
               declare
                  Cnt : constant Natural := Dialogs.Selected_File_Count (Dialog);
                  Cur : constant String := Cur_Loc (1 .. Cur_Loc_Len);
                  Acc : Boolean := False;
               begin
                  Free_List (Picked_Files);
                  Picked_Files := new CuBit.File_Selection.File_List;
                  Set_Bounded (Picked_Dir, Picked_Dir_Len, Cur);
                  for I in 1 .. Cnt loop
                     CuBit.File_Selection.Append
                       (Picked_Files.all, Dialogs.Selected_File_Name (Dialog, I), Acc);
                  end loop;
                  Set_Bounded (Out_Path, Out_Path_Len, Cur);
                  Out_Kind := Result_Multi_Files;
                  Running  := False;
                  return;
               end;
            end if;
            declare
               Picked : constant String :=
                 (if Dialogs.Mode (Dialog) in Dialogs.Open_File | Dialogs.Open_File_Or_Folder
                     and then Dialogs.Selected_File_Count (Dialog) = 1
                  then Dialogs.Selected_File_Name (Dialog, 1)
                  else Dialogs.Filename (Dialog));
            begin
               if Picked'Length = 0 then
                  Dialogs.Set_Error (Dialog, "Select a file or enter a filename");
                  return;
               end if;
               declare
                  Has_Slash : Boolean := False;
               begin
                  for C of Picked loop
                     if C = '/' then
                        Has_Slash := True;
                        exit;
                     end if;
                  end loop;
                  declare
                     Full : constant String :=
                       (if Has_Slash then Picked else Cur_Loc (1 .. Cur_Loc_Len) & Picked);
                  begin
                     Set_Bounded (Out_Path, Out_Path_Len, Full);
                     Out_Kind := Result_Single_File;
                     Running  := False;
                  end;
               end;
            end;
         when others =>
            null;
      end case;
   end Apply_Dialog_Action;

   procedure Handle_Picker_Event
     (W       : in out CuBit.UI.App.Window;
      Event   : CuBit.UI.App.Input_Event;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      Ev  : Dialogs.Dialog_Event := (others => <>);
      Act : Dialogs.Dialog_Action := Dialogs.No_Action;
   begin
      if Event.kind = CuBit.UI.Input.INPUT_CLOSE_REQUEST then
         Out_Kind := Result_Cancelled;
         Running  := False;
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_CONFIGURE
        or else Event.kind = CuBit.UI.App.INPUT_RESYNC
      then
         Dirty := CuBit.UI.App.Full_Rect (W);
         return;
      elsif Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Ch : constant Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            Ev.Shift   := Ch.Modifiers (Keys.Shift);
            Ev.Control := Ch.Modifiers (Keys.Ctrl);
            case Ch.Pressed is
               when Keys.Escape    => Ev.Kind := Dialogs.Escape;
               when Keys.Enter     => Ev.Kind := Dialogs.Enter;
               when Keys.Backspace => Ev.Kind := Dialogs.Backspace;
               when Keys.Delete    => Ev.Kind := Dialogs.Delete;
               when Keys.Left      => Ev.Kind := Dialogs.Left;
               when Keys.Right     => Ev.Kind := Dialogs.Right;
               when Keys.Home      => Ev.Kind := Dialogs.Home;
               when Keys.End_Key   => Ev.Kind := Dialogs.End_Key;
               when Keys.Up        => Ev.Kind := Dialogs.Up;
               when Keys.Down      => Ev.Kind := Dialogs.Down;
               when Keys.Page_Up   => Ev.Kind := Dialogs.Page_Up;
               when Keys.Page_Down => Ev.Kind := Dialogs.Page_Down;
               when Keys.Tab       => Ev.Kind := Dialogs.Tab;
               when Keys.A =>
                  if Ev.Control then
                     Ev.Kind := Dialogs.Select_All;
                  end if;
               when others =>
                  null;
            end case;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_TEXT then
         if Event.payload0 in 32 .. 126 then
            Ev.Kind := Dialogs.Text_Input;
            Ev.Character_Value := Character'Val (Natural (Event.payload0));
         end if;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_DOWN then
         declare
            X    : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y    : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
            Now  : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            Dbl  : constant Boolean :=
              not Mods (Keys.Ctrl) and then not Mods (Keys.Shift)
              and then Last_Click_Ms /= 0 and then Now >= Last_Click_Ms
              and then Now - Last_Click_Ms <= 550
              and then abs (Integer (X) - Integer (Last_Click_X)) <= 10
              and then abs (Integer (Y) - Integer (Last_Click_Y)) <= 10;
         begin
            Pointer_Down := True;
            Ev.X := X;
            Ev.Y := Y;
            Ev.Shift   := Mods (Keys.Shift);
            Ev.Control := Mods (Keys.Ctrl);
            Ev.Kind    := (if Dbl then Dialogs.Double_Click else Dialogs.Pointer_Down);
            Last_Click_Ms := (if Dbl then 0 else Now);
            Last_Click_X  := X;
            Last_Click_Y  := Y;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         declare
            Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
         begin
            Pointer_Down := False;
            Ev.X := CuBit.UI.Input.Pointer_X (Event);
            Ev.Y := CuBit.UI.Input.Pointer_Y (Event);
            Ev.Shift   := Mods (Keys.Shift);
            Ev.Control := Mods (Keys.Ctrl);
            Ev.Kind    := Dialogs.Pointer_Up;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_MOVE then
         Ev.X := CuBit.UI.Input.Pointer_X (Event);
         Ev.Y := CuBit.UI.Input.Pointer_Y (Event);
         Ev.Kind := (if Pointer_Down then Dialogs.Pointer_Drag else Dialogs.Pointer_Move);
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_WHEEL then
         Ev.X := CuBit.UI.Input.Pointer_X (Event);
         Ev.Y := CuBit.UI.Input.Pointer_Y (Event);
         declare
            Delta_Y : constant Integer := CuBit.UI.Input.Pointer_Wheel_Delta (Event);
         begin
            if Delta_Y > 0 then
               Ev.Kind := Dialogs.Wheel_Up;
            elsif Delta_Y < 0 then
               Ev.Kind := Dialogs.Wheel_Down;
            end if;
         end;
      end if;

      if Ev.Kind /= Dialogs.No_Event then
         Dialogs.Handle (Dialog, Ev, CuBit.UI.App.Width (W), CuBit.UI.App.Height (W), Act);
         Apply_Dialog_Action (Act, Running);
         Dirty := CuBit.UI.App.Full_Rect (W);
      end if;
   end Handle_Picker_Event;

   function Next_IPC_Poll return Unsigned_64 is
     (CuBit.Monotonic.Milliseconds + IPC_POLL_MS);

   procedure On_IPC_Poll
     (W       : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (W, Dirty);
      Req    : M.Message;
      Rep    : M.Message := M.NULL_MESSAGE;
      Sender : Unsigned_64;
      Sent   : Boolean;
      pragma Unreferenced (Sent);
   begin
      loop
         Sender := IPC.Receive_Request (Req, Deadline => 0, Requests_Only => True);
         exit when Sender = Endpoint_ABI.Nothing or else Sender = 0;
         declare
            From : constant M.Process_ID := CuBit.Process_IDs.From_Word (Sender);
         begin
            if Req.tag.label = FPP.Op_Pick_Cancel
              and then M."=" (From, Cur_Caller)
            then
               Rep.tag := (label => FPP.Reply_Pick_Cancelled, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               Sent := IPC.Answer_Current (From, Rep);
               Out_Kind := Result_Cancelled;
               Running  := False;
            else
               Rep.tag := (label => FPP.Reply_Pick_Busy, length => 0,
                           protocol => 0, ipc => <>, reserved => 0);
               Sent := IPC.Answer_Current (From, Rep);
            end if;
            CuBit.Foundation.Runtime.Drain_Carried_Handles (From, 4);
         end;
         exit when not Running;
      end loop;
   end On_IPC_Poll;

   procedure On_Dir_Activity
     (W       : in out CuBit.UI.App.Window;
      Dirty   : in out CuBit.UI.Rect;
      Running : in out Boolean)
   is
      pragma Unreferenced (Running);
      R   : Dir_Result;
      Avl : Boolean := False;
   begin
      loop
         Dir_Worker.Take_Result (R, Avl);
         exit when not Avl;
         if Dialogs.Is_Open (Dialog) and then R.Gen = List_Gen then
            declare
               Loc : constant String := R.Path (1 .. R.Path_Len);
            begin
               if R.Folders_Ptr /= null and then R.Files_Ptr /= null then
                  Dialogs.Set_Directory
                    (Dialog, Loc, R.Folders_Ptr.all, R.Files_Ptr.all,
                     Can_Go_Up => Can_Go_Up (Loc),
                     Active_Place => Active_Place);
               elsif R.Folders_Ptr /= null then
                  Dialogs.Set_Directory
                    (Dialog, Loc, R.Folders_Ptr.all, Empty_List,
                     Can_Go_Up => Can_Go_Up (Loc),
                     Active_Place => Active_Place);
               elsif R.Files_Ptr /= null then
                  Dialogs.Set_Directory
                    (Dialog, Loc, Empty_List, R.Files_Ptr.all,
                     Can_Go_Up => Can_Go_Up (Loc),
                     Active_Place => Active_Place);
               else
                  Dialogs.Set_Directory
                    (Dialog, Loc, Empty_List, Empty_List,
                     Can_Go_Up => Can_Go_Up (Loc),
                     Active_Place => Active_Place);
               end if;
               if not R.Ok and then R.Err_Len > 0 then
                  Dialogs.Set_Error (Dialog, R.Err (1 .. R.Err_Len));
               end if;
               Dirty := CuBit.UI.App.Full_Rect (W);
            end;
         end if;
         Free_List (R.Folders_Ptr);
         Free_List (R.Files_Ptr);
      end loop;
   end On_Dir_Activity;

   procedure Run_Picker_Window is new CuBit.UI.App.Run
     (ui            => UI_St,
      controls      => Controls,
      Render        => Render_Picker,
      Handle_Event  => Handle_Picker_Event,
      Next_Deadline => Next_IPC_Poll,
      On_Deadline   => On_IPC_Poll,
      Activity_Wait => True,
      On_Activity   => On_Dir_Activity);

   procedure Bind_Filesystem (FS : CuBit.Handles.Endpoint) is
   begin
      FS_EP := FS;
   end Bind_Filesystem;

   procedure Show_And_Wait
     (Active_Caller : CuBit.Messages.Process_ID;
      Flags         : CuBit.File_Picker_Protocol.Pick_Flags;
      Desc          : CuBit.File_Picker_Codec.Pick_Descriptor;
      Kind          : out UI_Result_Kind;
      Path          : out String;
      Path_Len      : out Natural;
      Multi_Count   : out Natural)
   is
      DMode : constant Dialogs.Dialog_Mode :=
        (if (Flags and FPP.Pick_Mode_Save) /= 0 then Dialogs.Save_File
         elsif (Flags and FPP.Pick_Mode_File_Or_Folder) /= 0 then Dialogs.Open_File_Or_Folder
         elsif (Flags and FPP.Pick_Mode_Folder) /= 0 then Dialogs.Open_Folder
         else Dialogs.Open_File);
      SMode : constant Dialogs.Selection_Mode :=
        (if (Flags and FPP.Pick_Multi_Select) /= 0 then Dialogs.Multi_Selection
         else Dialogs.Single_Selection);
      Filt  : constant Dialogs.File_Filter :=
        (if Desc.Filter_Ext_Len > 0 then
            Dialogs.Make_Filter
              (Desc.Filter_Label (1 .. Desc.Filter_Label_Len),
               Desc.Filter_Ext (1 .. Desc.Filter_Ext_Len))
         else Dialogs.No_Filter);
      Raw_Loc : constant String :=
        (if Desc.Folder_Len > 0 then Desc.Default_Folder (1 .. Desc.Folder_Len) else "@home/");
      Start_Loc : constant String :=
        (if Raw_Loc'Length > 0 and then Raw_Loc (Raw_Loc'Last) = '/'
         then Raw_Loc else Raw_Loc & "/");
      Win_Title : constant String :=
        (if Desc.Title_Len > 0 then Desc.Title (1 .. Desc.Title_Len)
         else (case DMode is
                  when Dialogs.Open_File           => "Open File",
                  when Dialogs.Open_Folder         => "Select Folder",
                  when Dialogs.Open_File_Or_Folder => "Open File or Folder",
                  when Dialogs.Save_File           => "Save File",
                  when others                      => "File Picker"));
      Open_Res  : CuBit.UI.App.Open_Result := CuBit.UI.App.Desktop_Unavailable;
      PL        : Dialogs.Place_List;
   begin
      Kind        := Result_Cancelled;
      Path        := [others => ' '];
      Path_Len    := 0;
      Multi_Count := 0;

      Init_Places;
      if not Worker_Up then
         Dir_Worker.Start (Worker_Up);
      end if;

      Cur_Caller   := Active_Caller;
      Out_Kind     := Result_Cancelled;
      Out_Path     := [others => ' '];
      Out_Path_Len := 0;
      Free_List (Picked_Files);
      Picked_Dir_Len := 0;
      Pointer_Down := False;
      Last_Click_Ms := 0;

      Active_Place := 0;
      for I in 1 .. Places_Cnt loop
         Dialogs.Append_Place (PL, Places_Tbl (I).Label (1 .. Places_Tbl (I).LLen));
         if Places_Tbl (I).Path (1 .. Places_Tbl (I).PLen) = Start_Loc then
            Active_Place := Dialogs.Place_Count (I);
         end if;
      end loop;

      CuBit.UI.App.Open
        (win              => Win,
         width            => DEFAULT_WIN_W,
         height           => DEFAULT_WIN_H,
         flags            => CuBit.UI.App.WINDOW_FLAG_DECORATED
                             or CuBit.UI.App.WINDOW_FLAG_RESIZABLE
                             or CuBit.UI.App.WINDOW_FLAG_CLOSEABLE,
         Result           => Open_Res,
         title            => Win_Title,
         protected_frames => True,
         minimum_width    => MIN_WIN_W,
         minimum_height   => MIN_WIN_H,
         preferred_size   => True);
      if Open_Res /= CuBit.UI.App.Opened then
         Kind := Result_Error;
         return;
      end if;

      Dialogs.Show
        (State          => Dialog,
         Mode           => DMode,
         Files          => Empty_List,
         Location       => Start_Loc,
         Suggested_Name => Desc.Suggested_Name (1 .. Desc.Suggested_Len),
         Title          => Win_Title,
         Kind           => Desc.Kind_Label (1 .. Desc.Kind_Len),
         Empty          => Desc.Empty_Label (1 .. Desc.Empty_Len),
         Selection      => SMode,
         Filter         => Filt);
      Dialogs.Set_Full_Window (Dialog, True);
      Dialogs.Set_Places (Dialog, PL, Active_Place);
      Request_List (Start_Loc);

      Run_Picker_Window (Win);

      Dialogs.Close (Dialog);
      CuBit.UI.App.Close (Win);
      Cur_Caller := M.No_Process;

      Kind := Out_Kind;
      if Out_Kind in Result_Single_File | Result_Folder then
         Set_Bounded (Path, Path_Len, Out_Path (1 .. Out_Path_Len));
      elsif Out_Kind = Result_Multi_Files and then Picked_Files /= null then
         Set_Bounded (Path, Path_Len, Picked_Dir (1 .. Picked_Dir_Len));
         Multi_Count := Picked_Files.Count;
      end if;
   end Show_And_Wait;

   function Multi_Dir return String is
     (Picked_Dir (1 .. Picked_Dir_Len));

   function Multi_File_Name (Index : Positive) return String is
   begin
      if Picked_Files /= null and then Index <= Picked_Files.Count then
         return CuBit.File_Selection.Value (Picked_Files.Names (Index));
      end if;
      return "";
   end Multi_File_Name;

   procedure Shutdown is
   begin
      Dialogs.Close (Dialog);
      Free_List (Picked_Files);
      Picked_Dir_Len := 0;
      if Worker_Up then
         Dir_Worker.Stop;
         Worker_Up := False;
      end if;
   end Shutdown;

end File_Picker_UI;
