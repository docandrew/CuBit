------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;
with CuBit.Directory_Pages;
with CuBit.File_Selection;
with CuBit.Filesystems;
with CuBit.Keys;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.UI.Async_Worker;
with CuBit.UI.File_Dialogs;
with CuBit.UI.Input;

package body CuBit.UI.File_Browser is
   package Dialogs renames CuBit.UI.File_Dialogs;
   package FS      renames CuBit.Filesystems;
   package DP      renames CuBit.Directory_Pages;
   package H       renames CuBit.Handles;
   package Keys    renames CuBit.Keys;
   use type Dialogs.Dialog_Action, Dialogs.Event_Kind;
   use type Keys.Key;

   procedure Free_Raw is new Ada.Unchecked_Deallocation (Byte_Array, Byte_Array_Ptr);

   procedure Free_Bytes (Ptr : in out Byte_Array_Ptr) is
   begin
      if Ptr /= null then
         Free_Raw (Ptr);
      end if;
   end Free_Bytes;

   procedure Set_Bounded (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Set_Bounded;

   --  Places shown in the left sidebar of File_Dialogs.
   type Place_Def is record
      Label : String (1 .. 24) := [others => ' '];
      LLen  : Natural := 0;
      Path  : String (1 .. 64) := [others => ' '];
      PLen  : Natural := 0;
   end record;
   Places_Cap : constant := 6;
   Places_Tbl : array (1 .. Places_Cap) of Place_Def;
   Places_Cnt : Natural := 0;

   procedure Add_Place_Def (Label, Path : String) is
   begin
      if Places_Cnt >= Places_Cap then return; end if;
      Places_Cnt := Places_Cnt + 1;
      Set_Bounded (Places_Tbl (Places_Cnt).Label, Places_Tbl (Places_Cnt).LLen, Label);
      Set_Bounded (Places_Tbl (Places_Cnt).Path, Places_Tbl (Places_Cnt).PLen, Path);
   end Add_Place_Def;

   ----------------------------------------------------------------------------
   --  Async Job & Result types for off-UI-thread CuBit.Filesystems I/O
   ----------------------------------------------------------------------------
   type Job_Kind is (Job_None, Job_List_Dir, Job_Read_File);

   type IO_Job is record
      Kind     : Job_Kind := Job_None;
      Path     : String (1 .. 256) := [others => ' '];
      Path_Len : Natural := 0;
      Name     : String (1 .. 128) := [others => ' '];
      Name_Len : Natural := 0;
   end record;

   type IO_Result is record
      Kind     : Job_Kind := Job_None;
      Ok       : Boolean := False;
      Path     : String (1 .. 256) := [others => ' '];
      Path_Len : Natural := 0;
      Name     : String (1 .. 128) := [others => ' '];
      Name_Len : Natural := 0;
      Folders  : CuBit.File_Selection.File_List;
      Files    : CuBit.File_Selection.File_List;
      Data     : Byte_Array_Ptr := null;
      Length   : Natural := 0;
      Err      : String (1 .. 128) := [others => ' '];
      Err_Len  : Natural := 0;
   end record;

   Empty_Job    : constant IO_Job := (others => <>);
   Empty_Result : constant IO_Result := (others => <>);

   FS_EP         : H.Endpoint := H.No_Endpoint;
   Dialog        : Dialogs.Dialog_State;
   Cur_Loc       : String (1 .. 256) := [others => ' '];
   Cur_Loc_Len   : Natural := 0;
   Active_Place  : Dialogs.Place_Count := 0;
   Pointer_Down  : Boolean := False;
   Last_Click_Ms : Unsigned_64 := 0;
   Last_Click_X  : Natural := 0;
   Last_Click_Y  : Natural := 0;

   IO_Timeout_Ms : constant Unsigned_64 := 4_000;

   procedure Execute_IO (Job : IO_Job; Res : out IO_Result) is
      Loan   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      LoanOK : Boolean := False;
      Msg    : Message;
      Tag    : MessageTag;

      procedure Put_Path (S : String) is
         View : String (S'Range) with Import, Address => Loan.Base;
      begin
         View := S;
      end Put_Path;
   begin
      Res := Empty_Result;
      Res.Kind := Job.Kind;
      Res.Path := Job.Path;
      Res.Path_Len := Job.Path_Len;
      Res.Name := Job.Name;
      Res.Name_Len := Job.Name_Len;

      if not H.Valid (FS_EP) then
         Set_Bounded (Res.Err, Res.Err_Len, "Filesystem service not connected");
         return;
      end if;

      if Job.Kind = Job_List_Dir then
         CuBit.Memory_Loans.Create_Mapped (1, Loan, LoanOK);
         if not LoanOK then
            Set_Bounded (Res.Err, Res.Err_Len, "Could not allocate directory transfer buffer");
            return;
         end if;
         declare
            Raw  : constant String := Job.Path (1 .. Job.Path_Len);
            Last : Natural := Raw'Last;
         begin
            --  Keep "@alias/" root slash; trim trailing slash on subdirectories.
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
               Q : constant String := Raw (Raw'First .. Last);
               Dir : FS.Directory_Handle;
            begin
               Put_Path (Q);
               Msg := FS.Open_Directory_Request (Q'Length);
               Tag := CuBit.Memory_Loans.Call_Lending
                 (FS_EP, Msg, Loan, Writable => False,
                  Deadline => CuBit.Messages.Deadline_After (IO_Timeout_Ms));
               if Tag.label = FS.REPLY_NOT_FOUND then
                  Res.Ok := True;
                  CuBit.Memory_Loans.Close (Loan);
                  return;
               elsif Tag.label /= FS.REPLY_OK then
                  if Tag.label = FS.REPLY_ACCESS_DENIED then
                     Set_Bounded (Res.Err, Res.Err_Len, "Folder outside app filesystem scope");
                  else
                     Set_Bounded (Res.Err, Res.Err_Len, "Could not open folder");
                  end if;
                  CuBit.Memory_Loans.Close (Loan);
                  return;
               end if;
               Dir := FS.Directory_Handle (Msg.words (0));
               Res.Ok := True;
               for Page_I in 1 .. 32 loop
                  Msg := FS.Read_Directory_Page_Request (Dir);
                  Tag := CuBit.Memory_Loans.Call_Lending
                    (FS_EP, Msg, Loan, Writable => True,
                     Deadline => CuBit.Messages.Deadline_After (IO_Timeout_Ms));
                  exit when Tag.label /= FS.REPLY_OK;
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
                        declare
                           S : String (1 .. NameL);
                        begin
                           for K in 1 .. NameL loop
                              S (K) := Character'Val (NameB (K));
                           end loop;
                           if S /= "." and then S /= ".." then
                              if Item.Kind = DP.Kind_Directory then
                                 CuBit.File_Selection.Append (Res.Folders, S, Accepted);
                              elsif Item.Kind = DP.Kind_File then
                                 CuBit.File_Selection.Append (Res.Files, S, Accepted);
                              end if;
                           end if;
                        end;
                        Offset := NextOff;
                     end loop;
                     exit when Ended;
                  end;
               end loop;
               Msg := FS.Close_Directory_Request (Dir);
               declare
                  Close_Tag : constant MessageTag :=
                    capCall (FS_EP, Msg, CuBit.Messages.Deadline_After (IO_Timeout_Ms));
                  pragma Unreferenced (Close_Tag);
               begin
                  null;
               end;
            end;
         end;
         CuBit.Memory_Loans.Close (Loan);

      elsif Job.Kind = Job_Read_File then
         --  Use a 64 KiB chunk buffer (16 pages) to read up to Max_File_Bytes.
         declare
            Chunk_Pages : constant Unsigned_64 := 16;
            Chunk_Bytes : constant Natural := Natural (Chunk_Pages) * 4096;
            Full_Path   : constant String := Job.Path (1 .. Job.Path_Len);
            FH          : FS.File_Handle := FS.INVALID_FILE_HANDLE;
            Buf         : Byte_Array_Ptr := null;
            Cap         : Natural := 65536;
            Total       : Natural := 0;
         begin
            CuBit.Memory_Loans.Create_Mapped (Chunk_Pages, Loan, LoanOK);
            if not LoanOK then
               Set_Bounded (Res.Err, Res.Err_Len, "Could not allocate read transfer buffer");
               return;
            end if;
            Put_Path (Full_Path);
            Msg := FS.Open_Request (Full_Path'Length, FS.OPEN_READ_ONLY);
            Tag := CuBit.Memory_Loans.Call_Lending
              (FS_EP, Msg, Loan, Writable => False,
               Deadline => CuBit.Messages.Deadline_After (IO_Timeout_Ms));
            if Tag.label /= FS.REPLY_OK then
               if Tag.label = FS.REPLY_NOT_FOUND then
                  Set_Bounded (Res.Err, Res.Err_Len, "File not found");
               elsif Tag.label = FS.REPLY_ACCESS_DENIED then
                  Set_Bounded (Res.Err, Res.Err_Len, "Access denied by app scope");
               else
                  Set_Bounded (Res.Err, Res.Err_Len, "Could not open file");
               end if;
               CuBit.Memory_Loans.Close (Loan);
               return;
            end if;
            FH := FS.File_Handle (Msg.words (0));
            Buf := new Byte_Array (1 .. Cap);
            loop
               Msg := FS.Read_Request (FH, Unsigned_64 (Chunk_Bytes));
               Tag := CuBit.Memory_Loans.Call_Lending
                 (FS_EP, Msg, Loan, Writable => True,
                  Deadline => CuBit.Messages.Deadline_After (IO_Timeout_Ms));
               exit when Tag.label /= FS.REPLY_OK;
               declare
                  Got : constant Natural :=
                    Natural (Unsigned_64'Min (Unsigned_64 (Chunk_Bytes), Msg.words (0)));
               begin
                  exit when Got = 0;
                  if Total + Got > Max_File_Bytes then
                     Set_Bounded (Res.Err, Res.Err_Len, "File exceeds 4 MiB viewer limit");
                     Free_Bytes (Buf);
                     Msg := FS.Close_Request (FH);
                     declare
                        Close_Tag : constant MessageTag :=
                          capCall (FS_EP, Msg, CuBit.Messages.Deadline_After (IO_Timeout_Ms));
                        pragma Unreferenced (Close_Tag);
                     begin
                        null;
                     end;
                     CuBit.Memory_Loans.Close (Loan);
                     return;
                  end if;
                  if Total + Got > Cap then
                     declare
                        New_Cap : constant Natural := Natural'Min (Max_File_Bytes, Natural'Max (Cap * 2, Total + Got));
                        Next    : constant Byte_Array_Ptr := new Byte_Array (1 .. New_Cap);
                     begin
                        if Total > 0 then
                           Next.all (1 .. Total) := Buf.all (1 .. Total);
                        end if;
                        Free_Bytes (Buf);
                        Buf := Next;
                        Cap := New_Cap;
                     end;
                  end if;
                  declare
                     Chunk : constant Byte_Array (1 .. Got) with Import, Address => Loan.Base;
                  begin
                     Buf.all (Total + 1 .. Total + Got) := Chunk;
                  end;
                  Total := Total + Got;
                  exit when Got < Chunk_Bytes;
               end;
            end loop;
            Msg := FS.Close_Request (FH);
            declare
               Close_Tag : constant MessageTag :=
                 capCall (FS_EP, Msg, CuBit.Messages.Deadline_After (IO_Timeout_Ms));
               pragma Unreferenced (Close_Tag);
            begin
               null;
            end;
            CuBit.Memory_Loans.Close (Loan);

            Res.Data := Buf;
            Res.Length := Total;
            Res.Ok := True;
         end;
      end if;
   end Execute_IO;

   package Worker is new CuBit.UI.Async_Worker
     (Job_Type       => IO_Job,
      Result_Type    => IO_Result,
      Empty_Job      => Empty_Job,
      Empty_Result   => Empty_Result,
      Execute        => Execute_IO,
      Queue_Capacity => 8);

   procedure Request_List (Path : String) is
      J   : IO_Job := Empty_Job;
      Acc : Boolean := False;
   begin
      Set_Bounded (Cur_Loc, Cur_Loc_Len, Path);
      J.Kind := Job_List_Dir;
      Set_Bounded (J.Path, J.Path_Len, Path);
      Worker.Submit (J, Acc);
      if not Acc then
         Dialogs.Set_Error (Dialog, "Filesystem busy — try again");
      end if;
   end Request_List;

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

   function Basename_Of (Path : String) return String is
      Pos : Natural := Path'Last;
   begin
      while Pos >= Path'First and then Path (Pos) /= '/' loop
         if Pos = Path'First then
            return Path;
         end if;
         Pos := Pos - 1;
      end loop;
      if Pos < Path'Last then
         return Path (Pos + 1 .. Path'Last);
      end if;
      return Path;
   end Basename_Of;

   procedure Start (FS_Endpoint : CuBit.Handles.Endpoint) is
      Started : Boolean := False;
   begin
      FS_EP := FS_Endpoint;
      Places_Cnt := 0;
      Add_Place_Def ("Home", "@home/");
      Add_Place_Def ("Documents", "@home/Documents/");
      Add_Place_Def ("Downloads", "@home/Downloads/");
      Add_Place_Def ("Pictures", "@home/Pictures/");
      Add_Place_Def ("Music", "@home/Music/");
      Add_Place_Def ("Videos", "@home/Videos/");
      Worker.Start (Started);
      pragma Unreferenced (Started);
   end Start;

   procedure Stop is
   begin
      Dialogs.Close (Dialog);
      Worker.Stop;
   end Stop;

   procedure Open
     (Title          : String := "Open File";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.")
   is
      Empty_List : CuBit.File_Selection.File_List;
      PL         : Dialogs.Place_List;
   begin
      if Places_Cnt = 0 then
         Start (FS_EP);
      end if;
      Active_Place := 0;
      for I in 1 .. Places_Cnt loop
         Dialogs.Append_Place (PL, Places_Tbl (I).Label (1 .. Places_Tbl (I).LLen));
         if Places_Tbl (I).Path (1 .. Places_Tbl (I).PLen) = Default_Folder then
            Active_Place := Dialogs.Place_Count (I);
         end if;
      end loop;

      Dialogs.Show
        (State    => Dialog,
         Mode     => Dialogs.Open_File,
         Files    => Empty_List,
         Location => Default_Folder,
         Title    => Title,
         Kind     => Kind_Label,
         Empty    => Empty_Label);
      Dialogs.Set_Places (Dialog, PL, Active_Place);
      Pointer_Down := False;
      Request_List (Default_Folder);
   end Open;

   function Is_Open return Boolean is (Dialogs.Is_Open (Dialog));
   function Is_Busy return Boolean is (Worker.Is_Busy);

   procedure Close is
   begin
      Dialogs.Close (Dialog);
      Pointer_Down := False;
   end Close;

   procedure Apply_Action (Act : Dialogs.Dialog_Action) is
   begin
      case Act is
         when Dialogs.No_Action =>
            null;
         when Dialogs.Cancelled =>
            Pointer_Down := False;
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
         when Dialogs.Submit =>
            declare
               Picked : constant String := Dialogs.Filename (Dialog);
            begin
               if Picked'Length = 0 then
                  Dialogs.Set_Error (Dialog, "Select a file or enter a filename");
                  return;
               end if;
               declare
                  Has_Slash : Boolean := False;
               begin
                  for C of Picked loop
                     if C = '/' then Has_Slash := True; exit; end if;
                  end loop;
                  declare
                     Full : constant String :=
                       (if Has_Slash then Picked else Cur_Loc (1 .. Cur_Loc_Len) & Picked);
                     Base : constant String := Basename_Of (Full);
                     J    : IO_Job := Empty_Job;
                     Acc  : Boolean := False;
                  begin
                     J.Kind := Job_Read_File;
                     Set_Bounded (J.Path, J.Path_Len, Full);
                     Set_Bounded (J.Name, J.Name_Len, Base);
                     Worker.Submit (J, Acc);
                     if not Acc then
                        Dialogs.Set_Error (Dialog, "Filesystem busy — try again");
                     end if;
                  end;
               end;
            end;
         when others =>
            null;
      end case;
   end Apply_Action;

   procedure Handle_Input
     (Event   : CuBit.UI.App.Input_Event;
      Win_W   : Natural;
      Win_H   : Natural;
      Handled : out Boolean)
   is
      Ev  : Dialogs.Dialog_Event := (others => <>);
      Act : Dialogs.Dialog_Action := Dialogs.No_Action;
   begin
      if not Dialogs.Is_Open (Dialog) then
         Handled := False;
         return;
      end if;

      Handled := True;
      if Event.kind = CuBit.UI.App.INPUT_KEY_DOWN then
         declare
            Ch : constant Keys.Chord := CuBit.UI.Input.Chord_Of (Event);
         begin
            Ev.Shift := Ch.Modifiers (Keys.Shift);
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
            X   : constant Natural := CuBit.UI.Input.Pointer_X (Event);
            Y   : constant Natural := CuBit.UI.Input.Pointer_Y (Event);
            Now : constant Unsigned_64 := CuBit.Monotonic.Milliseconds;
            Dbl : constant Boolean :=
              Last_Click_Ms /= 0 and then Now >= Last_Click_Ms
              and then Now - Last_Click_Ms <= 400
              and then abs (Integer (X) - Integer (Last_Click_X)) <= 6
              and then abs (Integer (Y) - Integer (Last_Click_Y)) <= 6;
         begin
            Pointer_Down := True;
            Ev.X := X;
            Ev.Y := Y;
            Ev.Kind := (if Dbl then Dialogs.Double_Click else Dialogs.Pointer_Down);
            Last_Click_Ms := (if Dbl then 0 else Now);
            Last_Click_X := X;
            Last_Click_Y := Y;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         Pointer_Down := False;
         Ev.X := CuBit.UI.Input.Pointer_X (Event);
         Ev.Y := CuBit.UI.Input.Pointer_Y (Event);
         Ev.Kind := Dialogs.Pointer_Up;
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
         Dialogs.Handle (Dialog, Ev, Win_W, Win_H, Act);
         Apply_Action (Act);
      end if;
   end Handle_Input;

   procedure Poll_Activity
     (Result         : out Loaded_File;
      Got_File       : out Boolean;
      Dialog_Updated : out Boolean)
   is
      R   : IO_Result;
      Avl : Boolean := False;
   begin
      Result := (others => <>);
      Got_File := False;
      Dialog_Updated := False;

      loop
         Worker.Take_Result (R, Avl);
         exit when not Avl;

         if R.Kind = Job_List_Dir then
            if Dialogs.Is_Open (Dialog) then
               declare
                  Loc : constant String := R.Path (1 .. R.Path_Len);
               begin
                  Dialogs.Set_Directory
                    (Dialog, Loc, R.Folders, R.Files,
                     Can_Go_Up => Can_Go_Up (Loc),
                     Active_Place => Active_Place);
                  if not R.Ok and then R.Err_Len > 0 then
                     Dialogs.Set_Error (Dialog, R.Err (1 .. R.Err_Len));
                  end if;
                  Dialog_Updated := True;
               end;
            end if;
         elsif R.Kind = Job_Read_File then
            if R.Ok then
               Dialogs.Close (Dialog);
               Pointer_Down := False;
               Result.Ok := True;
               Result.Name := R.Name;
               Result.Name_Len := R.Name_Len;
               Result.Path := R.Path;
               Result.Path_Len := R.Path_Len;
               Result.Data := R.Data;
               Result.Length := R.Length;
               Got_File := True;
               Dialog_Updated := True;
               return;
            else
               if Dialogs.Is_Open (Dialog) and then R.Err_Len > 0 then
                  Dialogs.Set_Error (Dialog, R.Err (1 .. R.Err_Len));
                  Dialog_Updated := True;
               end if;
               Free_Bytes (R.Data);
            end if;
         end if;
      end loop;
   end Poll_Activity;

   procedure Draw (C : CuBit.UI.Canvas; Colors : CuBit.UI.Theme) is
   begin
      if Dialogs.Is_Open (Dialog) then
         Dialogs.Draw (C, Dialog, Colors);
      end if;
   end Draw;

end CuBit.UI.File_Browser;
