------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Unchecked_Deallocation;
with Interfaces; use Interfaces;
with System;
with Memory_Object_ABI;
with CuBit.Directory_Pages;
with CuBit.File_Picker.Client;
with CuBit.File_Picker_Codec;
with CuBit.File_Picker_Protocol;
with CuBit.File_Selection;
with CuBit.Filesystem.Client;
with CuBit.Filesystems;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Filesystem;
with CuBit.Handles.Memory_Objects;
with CuBit.Handles.Startup;
with CuBit.Keys;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Monotonic;
with CuBit.UI.Async_Worker;
with CuBit.UI.Input;

package body CuBit.UI.File_Browser is
   package Dialogs renames CuBit.UI.File_Dialogs;
   package FP      renames CuBit.File_Picker.Client;
   package FPC     renames CuBit.File_Picker_Codec;
   package FPP     renames CuBit.File_Picker_Protocol;
   package FS      renames CuBit.Filesystems;
   package FSC     renames CuBit.Filesystem.Client;
   package CF      renames CuBit.Foundation.Contracts.Filesystem;
   package F       renames CuBit.Foundation;
   package DP      renames CuBit.Directory_Pages;
   package H       renames CuBit.Handles;
   package Keys    renames CuBit.Keys;
   package MO      renames CuBit.Handles.Memory_Objects;
   use type Dialogs.Dialog_Action, Dialogs.Dialog_Mode, Dialogs.Event_Kind, Dialogs.Selection_Mode;
   use type FP.Outcome_Kind, FPP.Pick_Flags, FSC.Outcome_Kind, Keys.Key;
   use type Memory_Object_ABI.Outcome;

   type File_List_Ptr is access CuBit.File_Selection.File_List;
   procedure Free_Raw is new Ada.Unchecked_Deallocation (Byte_Array, Byte_Array_Ptr);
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
   Places_Cap : constant := 8;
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
   type Job_Kind is (Job_None, Job_List_Dir, Job_Read_File, Job_Powerbox_Pick);

   type IO_Job is record
      Kind       : Job_Kind := Job_None;
      Gen        : Unsigned_32 := 0;
      Path       : String (1 .. 256) := [others => ' '];
      Path_Len   : Natural := 0;
      Name       : String (1 .. 128) := [others => ' '];
      Name_Len   : Natural := 0;
      Pick_Flags : FPP.Pick_Flags := 0;
      Pick_Desc  : FPC.Pick_Descriptor := FPC.Empty_Descriptor;
   end record;

   type IO_Result is record
      Kind         : Job_Kind := Job_None;
      Gen          : Unsigned_32 := 0;
      Ok           : Boolean := False;
      Pick_Outcome : FP.Outcome_Kind := FP.Cancelled;
      Path         : String (1 .. 256) := [others => ' '];
      Path_Len     : Natural := 0;
      Name         : String (1 .. 128) := [others => ' '];
      Name_Len     : Natural := 0;
      Folders_Ptr  : File_List_Ptr := null;
      Files_Ptr    : File_List_Ptr := null;
      Data         : Byte_Array_Ptr := null;
      Length       : Natural := 0;
      Err          : String (1 .. 128) := [others => ' '];
      Err_Len      : Natural := 0;
   end record;

   Empty_Job    : constant IO_Job := (others => <>);
   Empty_Result : constant IO_Result := (others => <>);
   Empty_List   : constant CuBit.File_Selection.File_List := (others => <>);

   type Browser_Mode is
     (Mode_Read_Bytes, Mode_Pick_File_Path, Mode_Pick_Folder, Mode_Pick_Files_Or_Folder);

   FS_EP           : H.Endpoint := H.No_Endpoint;
   Picker_EP       : H.Endpoint := H.No_Endpoint;
   Powerbox_Active : Boolean := False;
   Dialog        : Dialogs.Dialog_State;
   Cur_Mode      : Browser_Mode := Mode_Read_Bytes;
   List_Gen      : Unsigned_32 := 0;
   Pending_Pick  : Picked_Target;
   Has_Pick      : Boolean := False;
   Picked_Files  : File_List_Ptr := null;
   Picked_Dir    : String (1 .. 256) := [others => ' '];
   Picked_Dir_Len : Natural := 0;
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
   begin
      Res := Empty_Result;
      Res.Kind := Job.Kind;
      Res.Gen := Job.Gen;
      Res.Path := Job.Path;
      Res.Path_Len := Job.Path_Len;
      Res.Name := Job.Name;
      Res.Name_Len := Job.Name_Len;

      if Job.Kind = Job_Powerbox_Pick then
         if not H.Valid (Picker_EP) then
            Res.Pick_Outcome := FP.Service_Unavailable;
            Set_Bounded (Res.Err, Res.Err_Len, "Powerbox file picker not connected");
            return;
         end if;
         CuBit.Memory_Loans.Create_Mapped
           (Unsigned_64 (FPP.Interactive_Loan_Pages), Loan, LoanOK);
         if not LoanOK then
            Res.Pick_Outcome := FP.Loan_Failed;
            Set_Bounded (Res.Err, Res.Err_Len, "Could not allocate file picker transfer buffer");
            return;
         end if;
         declare
            P_Res : FP.Pick_Result;
         begin
            FP.Pick (Picker_EP, Job.Pick_Flags, Job.Pick_Desc, Loan, P_Res);
            Res.Pick_Outcome := P_Res.Outcome;
            case P_Res.Outcome is
               when FP.Picked_Path | FP.Picked_Folder =>
                  Set_Bounded (Res.Path, Res.Path_Len, P_Res.Path (1 .. P_Res.Path_Len));
                  Res.Ok := True;

               when FP.Picked_Paths =>
                  declare
                     Cap     : constant Positive := FPP.Interactive_Loan_Bytes;
                     Buf     : constant FPC.Byte_Buffer (1 .. Cap)
                       with Import, Address => Loan.Base;
                     Dir_Buf : String (1 .. FPC.Max_Folder_Bytes) := [others => ' '];
                     Dir_Len : Natural := 0;
                     Cnt     : Natural := 0;
                     Off     : Positive := 1;
                     Valid_L : Boolean := False;
                     Nm_Buf  : String (1 .. FPP.Max_Name_Bytes) := [others => ' '];
                     Nm_Len  : Natural := 0;
                     Next_O  : Positive := 1;
                     Got_N   : Boolean := False;
                     Acc     : Boolean := False;
                  begin
                     FPC.Check_Multi_Paths
                       (Buf, P_Res.Multi_Bytes, Dir_Buf, Dir_Len, Cnt, Off, Valid_L);
                     if Valid_L and then Cnt > 0 then
                        Set_Bounded (Res.Path, Res.Path_Len, Dir_Buf (1 .. Dir_Len));
                        Res.Files_Ptr := new CuBit.File_Selection.File_List;
                        for I in 1 .. Cnt loop
                           FPC.Next_Multi_Path
                             (Buf, P_Res.Multi_Bytes, Off, Nm_Buf, Nm_Len, Next_O, Got_N);
                           exit when not Got_N;
                           CuBit.File_Selection.Append
                             (Res.Files_Ptr.all, Nm_Buf (1 .. Nm_Len), Acc);
                           Off := Next_O;
                        end loop;
                        Res.Ok := Res.Files_Ptr.Count > 0;
                     else
                        Set_Bounded (Res.Err, Res.Err_Len, "Malformed multi-file reply");
                     end if;
                  end;

               when FP.Picked_Snapshot =>
                  declare
                     Ignore_B : Boolean;
                     pragma Unreferenced (Ignore_B);
                     Map_Addr : System.Address := System.Null_Address;
                  begin
                     if P_Res.Path_Len > 0 then
                        Set_Bounded (Res.Path, Res.Path_Len, P_Res.Path (1 .. P_Res.Path_Len));
                     end if;
                     if P_Res.Snapshot_Size > Unsigned_64 (Max_File_Bytes) then
                        Set_Bounded (Res.Err, Res.Err_Len, "File exceeds 4 MiB viewer limit");
                     elsif P_Res.Snapshot_Size = 0 then
                        Res.Data   := new Byte_Array (1 .. 1);
                        Res.Length := 0;
                        Res.Ok     := True;
                     elsif MO.Map (P_Res.Snapshot_Mem, Writable => False, Address => Map_Addr) =
                           Memory_Object_ABI.Done
                     then
                        declare
                           N   : constant Natural := Natural (P_Res.Snapshot_Size);
                           Src : constant Byte_Array (1 .. N) with Import, Address => Map_Addr;
                           Dst : constant Byte_Array_Ptr := new Byte_Array (1 .. N);
                           Ignore_U : constant Memory_Object_ABI.Outcome :=
                             MO.Unmap (P_Res.Snapshot_Mem);
                           pragma Unreferenced (Ignore_U);
                        begin
                           Dst.all := Src;
                           Res.Data   := Dst;
                           Res.Length := N;
                           Res.Ok     := True;
                        end;
                     else
                        Set_Bounded (Res.Err, Res.Err_Len, "Could not map file snapshot");
                     end if;
                     Ignore_B := MO.Close (P_Res.Snapshot_Mem);
                  end;

               when others =>
                  Set_Bounded (Res.Err, Res.Err_Len, FP.Describe (P_Res.Outcome));
            end case;
         end;
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;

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
               Q         : constant String := Raw (Raw'First .. Last);
               Dir_Reply : FS.Open_Directory_Reply;
               Outcome   : FSC.Outcome_Kind;
               Dir       : FS.Directory_Handle;
            begin
               FSC.Open_Directory
                 (FS_EP, Q, Loan, Dir_Reply, Outcome,
                  Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
               if Outcome = FSC.Not_Found then
                  Res.Ok := True;
                  CuBit.Memory_Loans.Close (Loan);
                  return;
               elsif Outcome /= FSC.Done then
                  if Outcome = FSC.Access_Denied then
                     Set_Bounded (Res.Err, Res.Err_Len, "Folder outside app filesystem scope");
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
                     Deadline_Ms      => F.Milliseconds (IO_Timeout_Ms),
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
                  Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
            end;
         end;
         CuBit.Memory_Loans.Close (Loan);

      elsif Job.Kind = Job_Read_File then
         --  Use a 64 KiB chunk buffer (16 pages) to read up to Max_File_Bytes.
         declare
            Chunk_Pages : constant Unsigned_64 := 16;
            Chunk_Bytes : constant Natural := Natural (Chunk_Pages) * 4096;
            Full_Path   : constant String := Job.Path (1 .. Job.Path_Len);
            Open_Rep    : FS.Open_Reply;
            Outcome     : FSC.Outcome_Kind;
            Close_Out   : FSC.Outcome_Kind;
            FH          : FS.File_Handle := FS.INVALID_FILE_HANDLE;
            Req_Msg     : Message;
            Rep_Msg     : Message;
            Buf         : Byte_Array_Ptr := null;
            Cap         : Natural := 65536;
            Total       : Natural := 0;
         begin
            CuBit.Memory_Loans.Create_Mapped (Chunk_Pages, Loan, LoanOK);
            if not LoanOK then
               Set_Bounded (Res.Err, Res.Err_Len, "Could not allocate read transfer buffer");
               return;
            end if;
            FSC.Open_File
              (FS_EP, Full_Path, FS.OPEN_READ_ONLY, Loan, Open_Rep, Outcome,
               Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
            if Outcome /= FSC.Done then
               if Outcome = FSC.Not_Found then
                  Set_Bounded (Res.Err, Res.Err_Len, "File not found");
               elsif Outcome = FSC.Access_Denied then
                  Set_Bounded (Res.Err, Res.Err_Len, "Access denied by app scope");
               else
                  Set_Bounded (Res.Err, Res.Err_Len, "Could not open file");
               end if;
               CuBit.Memory_Loans.Close (Loan);
               return;
            end if;
            FH := Open_Rep.Handle;
            Buf := new Byte_Array (1 .. Cap);
            loop
               Req_Msg := FS.Read_Request (FH, Unsigned_64 (Chunk_Bytes));
               FSC.Call_Contract
                 (FS_EP, CF.Op_Read, Req_Msg.words, Req_Msg.tag.length,
                  Loan, Rep_Msg, Outcome,
                  Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
               exit when Outcome /= FSC.Done;
               declare
                  Got : constant Natural :=
                    Natural (Unsigned_64'Min (Unsigned_64 (Chunk_Bytes), Rep_Msg.words (0)));
               begin
                  exit when Got = 0;
                  if Total + Got > Max_File_Bytes then
                     Set_Bounded (Res.Err, Res.Err_Len, "File exceeds 4 MiB viewer limit");
                     Free_Bytes (Buf);
                     FSC.Close_File
                       (FS_EP, FH, Close_Out,
                        Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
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
            FSC.Close_File
              (FS_EP, FH, Close_Out,
               Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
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
      Queue_Capacity => 16);

   procedure Request_List (Path : String) is
      J   : IO_Job := Empty_Job;
      Acc : Boolean := False;
   begin
      List_Gen := List_Gen + 1;
      Set_Bounded (Cur_Loc, Cur_Loc_Len, Path);
      Dialogs.Set_Loading (Dialog, True, Path);
      J.Kind := Job_List_Dir;
      J.Gen  := List_Gen;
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

   procedure Start
     (FS_Endpoint     : CuBit.Handles.Endpoint;
      Picker_Endpoint : CuBit.Handles.Endpoint := CuBit.Handles.No_Endpoint)
   is
      Started : Boolean := False;
   begin
      FS_EP := FS_Endpoint;
      if H.Valid (Picker_Endpoint) then
         Picker_EP := Picker_Endpoint;
      else
         declare
            Found : constant H.Startup.Optional_Endpoint :=
              H.Startup.Optional_Endpoint_Named ("file-picker");
         begin
            if Found.Present and then H.Valid (Found.Value) then
               Picker_EP := Found.Value;
            else
               Picker_EP := H.No_Endpoint;
            end if;
         end;
      end if;
      Powerbox_Active := False;
      Places_Cnt := 0;
      Add_Place_Def ("Home", "@home/");
      Add_Place_Def ("Documents", "@home/Documents/");
      Add_Place_Def ("Downloads", "@home/Downloads/");
      Add_Place_Def ("Pictures", "@home/Pictures/");
      Add_Place_Def ("Music", "@home/Music/");
      Add_Place_Def ("Videos", "@home/Videos/");
      Add_Place_Def ("VM Host", "@vmhost/");
      Worker.Start (Started);
      pragma Unreferenced (Started);
   end Start;

   procedure Stop is
   begin
      if Powerbox_Active and then H.Valid (Picker_EP) then
         FP.Cancel (Picker_EP);
         Powerbox_Active := False;
      end if;
      Dialogs.Close (Dialog);
      Free_List (Picked_Files);
      Picked_Dir_Len := 0;
      Worker.Stop;
   end Stop;

   procedure Open_Internal
     (BMode          : Browser_Mode;
      DMode          : Dialogs.Dialog_Mode;
      Title          : String;
      Default_Folder : String;
      Kind_Label     : String;
      Empty_Label    : String;
      Selection      : Selection_Mode := Dialogs.Single_Selection;
      Filter         : File_Filter := No_Filter)
   is
      PL : Dialogs.Place_List;
   begin
      if Places_Cnt = 0 then
         Start (FS_EP, Picker_EP);
      end if;
      Cur_Mode := BMode;
      Has_Pick := False;
      Pending_Pick := (others => <>);
      Free_List (Picked_Files);
      Picked_Dir_Len := 0;

      if H.Valid (Picker_EP) then
         if Powerbox_Active then
            return;
         end if;
         declare
            J     : IO_Job := Empty_Job;
            Flags : FPP.Pick_Flags := FPP.Pick_Interactive;
            Acc   : Boolean := False;
         begin
            if DMode = Dialogs.Open_Folder then
               Flags := Flags or FPP.Pick_Mode_Folder;
            elsif DMode = Dialogs.Open_File_Or_Folder then
               Flags := Flags or FPP.Pick_Mode_File_Or_Folder;
            elsif DMode = Dialogs.Save_File then
               Flags := Flags or FPP.Pick_Mode_Save;
            end if;
            if Selection = Dialogs.Multi_Selection then
               Flags := Flags or FPP.Pick_Multi_Select;
            end if;
            if BMode = Mode_Read_Bytes then
               Flags := Flags or FPP.Pick_Want_Snapshot;
            end if;
            J.Kind       := Job_Powerbox_Pick;
            J.Pick_Flags := Flags;
            FPC.Set_Field (J.Pick_Desc.Title, J.Pick_Desc.Title_Len, Title);
            FPC.Set_Field (J.Pick_Desc.Default_Folder, J.Pick_Desc.Folder_Len, Default_Folder);
            FPC.Set_Field (J.Pick_Desc.Kind_Label, J.Pick_Desc.Kind_Len, Kind_Label);
            FPC.Set_Field (J.Pick_Desc.Empty_Label, J.Pick_Desc.Empty_Len, Empty_Label);
            if Filter.Ext_Len > 0 then
               FPC.Set_Field
                 (J.Pick_Desc.Filter_Label, J.Pick_Desc.Filter_Label_Len,
                  Filter.Label (1 .. Filter.Label_Len));
               FPC.Set_Field
                 (J.Pick_Desc.Filter_Ext, J.Pick_Desc.Filter_Ext_Len,
                  Filter.Extensions (1 .. Filter.Ext_Len));
            end if;
            Worker.Submit (J, Acc);
            if Acc then
               Powerbox_Active := True;
            end if;
         end;
         return;
      end if;

      Active_Place := 0;
      for I in 1 .. Places_Cnt loop
         Dialogs.Append_Place (PL, Places_Tbl (I).Label (1 .. Places_Tbl (I).LLen));
         if Places_Tbl (I).Path (1 .. Places_Tbl (I).PLen) = Default_Folder then
            Active_Place := Dialogs.Place_Count (I);
         end if;
      end loop;

      Dialogs.Show
        (State     => Dialog,
         Mode      => DMode,
         Files     => Empty_List,
         Location  => Default_Folder,
         Title     => Title,
         Kind      => Kind_Label,
         Empty     => Empty_Label,
         Selection => Selection,
         Filter    => Filter);
      Dialogs.Set_Places (Dialog, PL, Active_Place);
      Pointer_Down := False;
      Request_List (Default_Folder);
   end Open_Internal;

   procedure Open
     (Title          : String := "Open File";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Filter         : File_Filter := No_Filter)
   is
   begin
      Open_Internal
        (Mode_Read_Bytes, Dialogs.Open_File, Title, Default_Folder, Kind_Label, Empty_Label,
         Selection => Dialogs.Single_Selection, Filter => Filter);
   end Open;

   procedure Open_Path
     (Title          : String := "Open File";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Selection      : Selection_Mode := CuBit.UI.File_Dialogs.Single_Selection;
      Filter         : File_Filter := No_Filter)
   is
   begin
      Open_Internal
        (Mode_Pick_File_Path, Dialogs.Open_File, Title, Default_Folder, Kind_Label, Empty_Label,
         Selection => Selection, Filter => Filter);
   end Open_Path;

   procedure Open_Folder
     (Title          : String := "Select Folder";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Filter         : File_Filter := No_Filter)
   is
   begin
      Open_Internal
        (Mode_Pick_Folder, Dialogs.Open_Folder, Title, Default_Folder, Kind_Label, Empty_Label,
         Selection => Dialogs.Single_Selection, Filter => Filter);
   end Open_Folder;

   procedure Open_Files_Or_Folder
     (Title          : String := "Open File or Folder";
      Default_Folder : String := "@home/";
      Kind_Label     : String := "File";
      Empty_Label    : String := "No files in this folder.";
      Selection      : Selection_Mode := CuBit.UI.File_Dialogs.Multi_Selection;
      Filter         : File_Filter := No_Filter)
   is
   begin
      Open_Internal
        (Mode_Pick_Files_Or_Folder, Dialogs.Open_File_Or_Folder,
         Title, Default_Folder, Kind_Label, Empty_Label,
         Selection => Selection, Filter => Filter);
   end Open_Files_Or_Folder;

   function Selected_File_Count return Natural is
     (if Picked_Files /= null then Picked_Files.Count else 0);

   function Selected_File_Name (Index : Positive) return String is
   begin
      if Picked_Files /= null and then Index <= Picked_Files.Count then
         return CuBit.File_Selection.Value (Picked_Files.Names (Index));
      end if;
      return "";
   end Selected_File_Name;

   function Selected_File_Path (Index : Positive) return String is
      Name : constant String := Selected_File_Name (Index);
   begin
      if Name'Length = 0 then
         return "";
      elsif Picked_Dir_Len > 0 then
         return Picked_Dir (1 .. Picked_Dir_Len) & Name;
      else
         return Name;
      end if;
   end Selected_File_Path;

   function Is_Open return Boolean is (Dialogs.Is_Open (Dialog));
   function Is_Busy return Boolean is (Worker.Is_Busy or else Powerbox_Active);
   function Uses_Powerbox return Boolean is (H.Valid (Picker_EP));
   function Is_Powerbox_Active return Boolean is (Powerbox_Active);

   procedure Close is
   begin
      if Powerbox_Active and then H.Valid (Picker_EP) then
         FP.Cancel (Picker_EP);
         Powerbox_Active := False;
      end if;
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
         when Dialogs.Submit_Folder =>
            declare
               Sub  : constant String := Dialogs.Selected_Folder (Dialog);
               Cur  : constant String := Cur_Loc (1 .. Cur_Loc_Len);
               Full : constant String := (if Sub'Length > 0 then Cur & Sub & "/" else Cur);
               Base : constant String := (if Sub'Length > 0 then Sub else Basename_Of (Cur));
            begin
               Dialogs.Close (Dialog);
               Pointer_Down := False;
               Pending_Pick := (Kind => Selection_Folder, others => <>);
               Set_Bounded (Pending_Pick.Path, Pending_Pick.Path_Len, Full);
               Set_Bounded (Pending_Pick.Name, Pending_Pick.Name_Len, Base);
               Has_Pick := True;
            end;
         when Dialogs.Submit =>
            if Cur_Mode = Mode_Pick_Folder then
               declare
                  Sub  : constant String := Dialogs.Selected_Folder (Dialog);
                  Cur  : constant String := Cur_Loc (1 .. Cur_Loc_Len);
                  Full : constant String := (if Sub'Length > 0 then Cur & Sub & "/" else Cur);
                  Base : constant String := (if Sub'Length > 0 then Sub else Basename_Of (Cur));
               begin
                  Dialogs.Close (Dialog);
                  Pointer_Down := False;
                  Pending_Pick := (Kind => Selection_Folder, others => <>);
                  Set_Bounded (Pending_Pick.Path, Pending_Pick.Path_Len, Full);
                  Set_Bounded (Pending_Pick.Name, Pending_Pick.Name_Len, Base);
                  Has_Pick := True;
                  return;
               end;
            end if;
            if Cur_Mode in Mode_Pick_File_Path | Mode_Pick_Files_Or_Folder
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
                  Dialogs.Close (Dialog);
                  Pointer_Down := False;
                  Pending_Pick :=
                    (Kind       => Selection_Files,
                     File_Count => Picked_Files.Count,
                     others     => <>);
                  Set_Bounded (Pending_Pick.Path, Pending_Pick.Path_Len, Cur);
                  Set_Bounded (Pending_Pick.Name, Pending_Pick.Name_Len, Basename_Of (Cur));
                  Has_Pick := True;
                  return;
               end;
            end if;
            declare
               Picked : constant String :=
                 (if Cur_Mode in Mode_Pick_File_Path | Mode_Pick_Files_Or_Folder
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
                     if C = '/' then Has_Slash := True; exit; end if;
                  end loop;
                  declare
                     Full : constant String :=
                       (if Has_Slash then Picked else Cur_Loc (1 .. Cur_Loc_Len) & Picked);
                     Base : constant String := Basename_Of (Full);
                     J    : IO_Job := Empty_Job;
                     Acc  : Boolean := False;
                  begin
                     if Cur_Mode in Mode_Pick_File_Path | Mode_Pick_Files_Or_Folder then
                        Dialogs.Close (Dialog);
                        Pointer_Down := False;
                        Pending_Pick := (Kind => Selection_File, File_Count => 1, others => <>);
                        Set_Bounded (Pending_Pick.Path, Pending_Pick.Path_Len, Full);
                        Set_Bounded (Pending_Pick.Name, Pending_Pick.Name_Len, Base);
                        Has_Pick := True;
                        return;
                     end if;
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
            Ev.Shift := Mods (Keys.Shift);
            Ev.Control := Mods (Keys.Ctrl);
            Ev.Kind := (if Dbl then Dialogs.Double_Click else Dialogs.Pointer_Down);
            Last_Click_Ms := (if Dbl then 0 else Now);
            Last_Click_X := X;
            Last_Click_Y := Y;
         end;
      elsif Event.kind = CuBit.UI.App.INPUT_POINTER_UP then
         declare
            Mods : constant Keys.Modifier_Set := CuBit.UI.Input.Modifiers_Of (Event);
         begin
            Pointer_Down := False;
            Ev.X := CuBit.UI.Input.Pointer_X (Event);
            Ev.Y := CuBit.UI.Input.Pointer_Y (Event);
            Ev.Shift := Mods (Keys.Shift);
            Ev.Control := Mods (Keys.Ctrl);
            Ev.Kind := Dialogs.Pointer_Up;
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
                  Dialog_Updated := True;
               end;
            end if;
            Free_List (R.Folders_Ptr);
            Free_List (R.Files_Ptr);
         elsif R.Kind = Job_Powerbox_Pick then
            Powerbox_Active := False;
            if R.Ok then
               if R.Pick_Outcome = FP.Picked_Snapshot then
                  declare
                     Full : constant String := R.Path (1 .. R.Path_Len);
                     Base : constant String := Basename_Of (Full);
                  begin
                     Result.Ok := True;
                     Set_Bounded (Result.Path, Result.Path_Len, Full);
                     Set_Bounded (Result.Name, Result.Name_Len, Base);
                     Result.Data := R.Data;
                     Result.Length := R.Length;
                     Got_File := True;
                     Dialog_Updated := True;
                     return;
                  end;
               elsif R.Pick_Outcome = FP.Picked_Folder then
                  declare
                     Full : constant String := R.Path (1 .. R.Path_Len);
                     Base : constant String := Basename_Of (Full);
                  begin
                     Pending_Pick := (Kind => Selection_Folder, others => <>);
                     Set_Bounded (Pending_Pick.Path, Pending_Pick.Path_Len, Full);
                     Set_Bounded (Pending_Pick.Name, Pending_Pick.Name_Len, Base);
                     Has_Pick := True;
                     Dialog_Updated := True;
                  end;
               elsif R.Pick_Outcome = FP.Picked_Paths and then R.Files_Ptr /= null then
                  declare
                     Dir_S : constant String := R.Path (1 .. R.Path_Len);
                  begin
                     Free_List (Picked_Files);
                     Picked_Files := R.Files_Ptr;
                     Set_Bounded (Picked_Dir, Picked_Dir_Len, Dir_S);
                     Pending_Pick :=
                       (Kind       => Selection_Files,
                        File_Count => Picked_Files.Count,
                        others     => <>);
                     Set_Bounded (Pending_Pick.Path, Pending_Pick.Path_Len, Dir_S);
                     Set_Bounded (Pending_Pick.Name, Pending_Pick.Name_Len, Basename_Of (Dir_S));
                     Has_Pick := True;
                     Dialog_Updated := True;
                  end;
               elsif R.Pick_Outcome = FP.Picked_Path then
                  declare
                     Full : constant String := R.Path (1 .. R.Path_Len);
                     Base : constant String := Basename_Of (Full);
                  begin
                     if Cur_Mode = Mode_Read_Bytes then
                        declare
                           J   : IO_Job := Empty_Job;
                           Acc : Boolean := False;
                        begin
                           J.Kind := Job_Read_File;
                           Set_Bounded (J.Path, J.Path_Len, Full);
                           Set_Bounded (J.Name, J.Name_Len, Base);
                           Worker.Submit (J, Acc);
                           if not Acc then
                              Dialog_Updated := True;
                           end if;
                        end;
                     else
                        Pending_Pick := (Kind => Selection_File, File_Count => 1, others => <>);
                        Set_Bounded (Pending_Pick.Path, Pending_Pick.Path_Len, Full);
                        Set_Bounded (Pending_Pick.Name, Pending_Pick.Name_Len, Base);
                        Has_Pick := True;
                        Dialog_Updated := True;
                     end if;
                  end;
               end if;
            else
               Free_List (R.Files_Ptr);
               Free_Bytes (R.Data);
               Dialog_Updated := True;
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

   procedure Take_Selection
     (Target        : out Picked_Target;
      Got_Selection : out Boolean)
   is
   begin
      if Has_Pick then
         Target := Pending_Pick;
         Got_Selection := True;
         Has_Pick := False;
         Pending_Pick := (others => <>);
      else
         Target := (others => <>);
         Got_Selection := False;
      end if;
   end Take_Selection;

   procedure Draw (C : CuBit.UI.Canvas; Colors : CuBit.UI.Theme) is
   begin
      if Dialogs.Is_Open (Dialog) then
         Dialogs.Draw (C, Dialog, Colors);
      end if;
   end Draw;

end CuBit.UI.File_Browser;
