------------------------------------------------------------------------------
--  CuBit Desktop
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Filesystems;
with CuBit.Settings;
with CuBit.Volume_Ejection;
with Desktop_Async_Worker;
with Desktop_Icon_Types;
with Startup;

package body Desktop_Icon_FS is
   package AW renames Desktop_Async_Worker;
   package IT renames Desktop_Icon_Types;
   package VE renames CuBit.Volume_Ejection;

   Adapter_Ready   : Boolean := False;
   Settings_Read   : Boolean := False;
   Scope_Slug      : String (1 .. 64) := [others => ' '];
   Scope_Slug_Len  : Natural range 0 .. 64 := 0;
   Scope_Volumes   : Boolean := True;

   Snap_Ready      : Boolean := False;
   Snap_Data       : Snapshot;

   type Pending_Command is record
      Kind        : Command_Kind := Cmd_None;
      Prefs       : IS_Pkg.Layout_Prefs := IS_Pkg.Defaults;
      Show_Icons  : Boolean := True;
      Dir         : String (1 .. 128) := [others => ' '];
      Dir_Len     : Natural range 0 .. 128 := 0;
      Arg1        : String (1 .. 128) := [others => ' '];
      Arg1_Len    : Natural range 0 .. 128 := 0;
      Arg2        : String (1 .. 128) := [others => ' '];
      Arg2_Len    : Natural range 0 .. 128 := 0;
      Flag        : Boolean := False;
   end record;

   Cmd_Pending     : Pending_Command;
   Cmd_Res_Ready   : Boolean := False;
   Cmd_Res_Data    : Command_Result;

   procedure Set_Detail (R : in out Command_Result; Text : String) is
      N : constant Natural := Natural'Min (Text'Length, R.Detail'Length);
   begin
      R.Detail := [others => ' '];
      if N > 0 then
         R.Detail (1 .. N) := Text (Text'First .. Text'First + N - 1);
      end if;
      R.Detail_Len := N;
   end Set_Detail;

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length
      and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function Volume_Label_For (Loc : String) return String is
   begin
      if Starts_With (Loc, "@usb:") then
         return "USB Drive " & Loc (Loc'First + 5 .. Loc'Last);
      elsif Starts_With (Loc, "@cd:") then
         return "Optical Disc";
      elsif Starts_With (Loc, "@nvme:") then
         return "NVMe Volume " & Loc (Loc'First + 6 .. Loc'Last);
      elsif Starts_With (Loc, "@ata:") then
         return "ATA Disk " & Loc (Loc'First + 5 .. Loc'Last);
      elsif Starts_With (Loc, "@ufs:") then
         return "UFS Volume " & Loc (Loc'First + 5 .. Loc'Last);
      else
         return Loc;
      end if;
   end Volume_Label_For;

   function Is_Desktop_Volume_Place (Prefix : String) return Boolean is
   begin
      if Starts_With (Prefix, "@system") then
         return False;
      end if;
      if Starts_With (Prefix, "@cd:0/Assets") then
         return False;
      end if;
      return Starts_With (Prefix, "@usb:")
        or else Starts_With (Prefix, "@cd:")
        or else Starts_With (Prefix, "@nvme:1")
        or else Starts_With (Prefix, "@ata:")
        or else Starts_With (Prefix, "@ufs:");
   end Is_Desktop_Volume_Place;

   function Trim_Trailing_Slash (S : String) return String is
   begin
      if S'Length > 1 and then S (S'Last) = '/' then
         return S (S'First .. S'Last - 1);
      end if;
      return S;
   end Trim_Trailing_Slash;

   procedure Ensure_Dir_Path (Desktop_Dir : String);

   procedure Step_Refresh (More_Work : out Boolean; Notify_Main : out Boolean) is
      use all type CuBit.Settings.Outcome;
      Local_Slug    : String (1 .. 64);
      Local_SLen    : Natural;
      Local_Volumes : Boolean;
      Result        : Snapshot;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      Local_Slug := Scope_Slug;
      Local_SLen := Scope_Slug_Len;
      Local_Volumes := Scope_Volumes;
      AW.Unlock;

      --  1. Settings: load persisted desktop.icons.layout ONCE at startup
      --     (never hitting config.svc on routine filesystem watch wakeups).
      if not Settings_Read then
         Settings_Read := True;
         declare
            Show_R : constant Startup.Settings.Desktop_Appearance_Icons_Show.Reading :=
              Startup.Settings.Desktop_Appearance_Icons_Show.Read;
         begin
            if Show_R.Kind = Present then
               declare
                  Val : constant String := CuBit.Settings.Image (Show_R.Item);
               begin
                  Result.Show_Icons := (Val /= "false" and then Val /= "0");
                  Result.Has_Show := True;
               end;
            else
               Result.Show_Icons := True;
            end if;
         end;

         declare
            Layout_R : constant Startup.Settings.Desktop_Appearance_Icons_Layout.Reading :=
              Startup.Settings.Desktop_Appearance_Icons_Layout.Read;
         begin
            if Layout_R.Kind = Present then
               IS_Pkg.Decode (CuBit.Settings.Image (Layout_R.Item), Result.Prefs);
               Result.Has_Layout := True;
            else
               Result.Prefs := IS_Pkg.Defaults;
            end if;
         end;
      end if;

      --  2. Active Trust Zone Desktop folder listing + kernel-signaled
      --     Queue_Watch registration (zero polling; filesystem.svc wakes
      --     desktop.svc immediately on any create/copy/rename/delete).
      if Local_SLen > 0 then
         declare
            Dir     : constant String := IT.Zone_Desktop_Dir (Local_Slug (1 .. Local_SLen));
            OK      : Boolean := False;
            Watched : Boolean := False;
            pragma Unreferenced (Watched);
         begin
            if Dir'Length in 1 .. Result.Desktop_Dir'Length then
               Result.Desktop_Dir (1 .. Dir'Length) := Dir;
               Result.Desktop_Dir_Len := Dir'Length;
               AF.List_Directory
                 (Dir_Path  => Dir,
                  Budget_Ms => 600,
                  Entries   => Result.Entries,
                  Count     => Result.Entry_Count,
                  Exists    => Result.Dir_Exists,
                  OK        => OK);
               if not Result.Dir_Exists then
                  Ensure_Dir_Path (Dir);
                  Result.Dir_Exists := True;
                  Result.Entry_Count := 0;
               elsif not OK then
                  Result.Entry_Count := 0;
               end if;
               AF.Watch_Directory (Dir, 400, Watched);
            end if;
         end;
      end if;

      --  3. Live mounted volumes (Owner mode only)
      if Local_Volumes then
         declare
            Places : AF.Place_Array;
            PCount : Natural := 0;
            P_OK   : Boolean := False;
         begin
            AF.List_Places (Budget_Ms => 400, Places => Places, Count => PCount, OK => P_OK);
            if P_OK then
               for I in 1 .. PCount loop
                  exit when Result.Volume_Count = Max_Volumes;
                  declare
                     Pref : constant String := Places (I).Prefix (1 .. Places (I).Len);
                  begin
                     if Is_Desktop_Volume_Place (Pref) then
                        declare
                           Clean : constant String := Trim_Trailing_Slash (Pref);
                           Lbl   : constant String := Volume_Label_For (Clean);
                           Dup   : Boolean := False;
                        begin
                           for J in 1 .. Result.Volume_Count loop
                              if Result.Volumes (J).Locator (1 .. Result.Volumes (J).Loc_Len) = Clean then
                                 Dup := True;
                                 exit;
                              end if;
                           end loop;
                           if not Dup and then Clean'Length in 1 .. 64 then
                              Result.Volume_Count := Result.Volume_Count + 1;
                              Result.Volumes (Result.Volume_Count).Locator (1 .. Clean'Length) := Clean;
                              Result.Volumes (Result.Volume_Count).Loc_Len := Clean'Length;
                              declare
                                 NL : constant Natural := Natural'Min (Lbl'Length, 64);
                              begin
                                 Result.Volumes (Result.Volume_Count).Label (1 .. NL) :=
                                   Lbl (Lbl'First .. Lbl'First + NL - 1);
                                 Result.Volumes (Result.Volume_Count).Label_Len := NL;
                              end;
                              Result.Volumes (Result.Volume_Count).Ejectable :=
                                Starts_With (Clean, "@usb:") and then Places (I).Writable;
                           end if;
                        end;
                     end if;
                  end;
               end loop;
            end if;
         end;
      end if;

      AW.Lock;
      Snap_Data := Result;
      Snap_Ready := True;
      AW.Set_Ready_Locked (AW.Job_Desktop_Icons_Refresh, True);
      AW.Unlock;
      Notify_Main := True;
   end Step_Refresh;

   function FS_Error_Text (Status : Unsigned_32) return String is
   begin
      if Status = CuBit.Filesystems.REPLY_ALREADY_EXISTS then
         return "An item with that name already exists";
      elsif Status = CuBit.Filesystems.REPLY_NOT_FOUND then
         return "Item not found";
      elsif Status = CuBit.Filesystems.REPLY_ACCESS_DENIED then
         return "Permission denied by zone scope";
      elsif Status = CuBit.Filesystems.REPLY_NOT_EMPTY then
         return "Folder is not empty";
      elsif Status = CuBit.Filesystems.REPLY_READ_ONLY then
         return "Volume is read-only";
      else
         return "Filesystem error";
      end if;
   end FS_Error_Text;

   procedure Ensure_Dir_Path (Desktop_Dir : String) is
      Status : Unsigned_32 := 0;
   begin
      --  Ensure parent "@system/zones/<slug>" and "<slug>/Desktop" exist.
      for I in Desktop_Dir'First .. Desktop_Dir'Last loop
         if Desktop_Dir (I) = '/' and then I > Desktop_Dir'First + 1 then
            AF.Make_Directory (Desktop_Dir (Desktop_Dir'First .. I - 1), 400, Status);
         end if;
      end loop;
      AF.Make_Directory (Desktop_Dir, 400, Status);
   end Ensure_Dir_Path;

   procedure Step_Cmd (More_Work : out Boolean; Notify_Main : out Boolean) is
      Local   : Pending_Command;
      Res     : Command_Result;
      Need_Rf : Boolean := False;
   begin
      More_Work := False;
      Notify_Main := False;

      AW.Lock;
      Local := Cmd_Pending;
      Cmd_Pending.Kind := Cmd_None;
      AW.Unlock;

      if Local.Kind = Cmd_None then
         return;
      end if;

      Res.Kind := Local.Kind;
      case Local.Kind is
         when Cmd_None =>
            null;

         when Cmd_Save_Layout =>
            declare
               use type CuBit.Settings.Change_Outcome;
               Buf     : String (1 .. IS_Pkg.Max_Encoded_Len);
               Len     : Natural := 0;
               Out1    : CuBit.Settings.Change_Outcome;
               Out2    : CuBit.Settings.Change_Outcome;
               Show_Tx : constant String := (if Local.Show_Icons then "true" else "false");
            begin
               IS_Pkg.Encode (Local.Prefs, Buf, Len);
               Startup.Settings.Desktop_Appearance_Icons_Layout.Write
                 (CuBit.Settings.To_Text (Buf (1 .. Len)), Out1);
               Startup.Settings.Desktop_Appearance_Icons_Show.Write
                 (CuBit.Settings.To_Text (Show_Tx), Out2);
               Res.OK := (Out1 = CuBit.Settings.Done and then Out2 = CuBit.Settings.Done);
               Set_Detail (Res, (if Res.OK then "Layout saved" else "Could not save desktop layout"));
            end;

         when Cmd_New_Folder =>
            declare
               Dir  : constant String := Local.Dir (1 .. Local.Dir_Len);
               Name : constant String := Local.Arg1 (1 .. Local.Arg1_Len);
               Path : constant String := IT.Safe_Child_Path (Dir, Name);
               St   : Unsigned_32 := CuBit.Filesystems.REPLY_ERR;
            begin
               if Path'Length = 0 then
                  Res.OK := False;
                  Set_Detail (Res, "Invalid folder name");
               else
                  Ensure_Dir_Path (Dir);
                  AF.Make_Directory (Path, 800, St);
                  Res.OK := (St = CuBit.Filesystems.REPLY_OK);
                  Set_Detail (Res, (if Res.OK then "Created folder " & Name else FS_Error_Text (St)));
                  Need_Rf := Res.OK;
               end if;
            end;

         when Cmd_Rename =>
            declare
               Dir   : constant String := Local.Dir (1 .. Local.Dir_Len);
               Old_N : constant String := Local.Arg1 (1 .. Local.Arg1_Len);
               New_N : constant String := Local.Arg2 (1 .. Local.Arg2_Len);
               Old_P : constant String := IT.Safe_Child_Path (Dir, Old_N);
               New_P : constant String := IT.Safe_Child_Path (Dir, New_N);
               St    : Unsigned_32 := CuBit.Filesystems.REPLY_ERR;
            begin
               if Old_P'Length = 0 or else New_P'Length = 0 then
                  Res.OK := False;
                  Set_Detail (Res, "Invalid name");
               else
                  AF.Rename_Path (Old_P, New_P, 800, St);
                  Res.OK := (St = CuBit.Filesystems.REPLY_OK);
                  Set_Detail (Res, (if Res.OK then "Renamed to " & New_N else FS_Error_Text (St)));
                  Need_Rf := Res.OK;
               end if;
            end;

         when Cmd_Delete =>
            declare
               Dir  : constant String := Local.Dir (1 .. Local.Dir_Len);
               Name : constant String := Local.Arg1 (1 .. Local.Arg1_Len);
               Path : constant String := IT.Safe_Child_Path (Dir, Name);
               St   : Unsigned_32 := CuBit.Filesystems.REPLY_ERR;
            begin
               if Path'Length = 0 then
                  Res.OK := False;
                  Set_Detail (Res, "Invalid item path");
               else
                  if Local.Flag then
                     AF.Remove_Directory (Path, 800, St);
                  else
                     AF.Unlink_Path (Path, 800, St);
                  end if;
                  Res.OK := (St = CuBit.Filesystems.REPLY_OK);
                  Set_Detail (Res, (if Res.OK then "Deleted " & Name else FS_Error_Text (St)));
                  Need_Rf := Res.OK;
               end if;
            end;

         when Cmd_Eject =>
            declare
               Loc : constant String := Local.Arg1 (1 .. Local.Arg1_Len);
               Ans : VE.Answer;
               Val : Boolean := False;
               St  : Unsigned_32 := CuBit.Filesystems.REPLY_ERR;
            begin
               AF.Eject_Volume (Loc, Local.Flag, 1_500, Ans, Val, St);
               if St = CuBit.Filesystems.REPLY_OK and then Val then
                  case Ans.Result is
                     when VE.Safe_To_Remove =>
                        Res.OK := True;
                        Set_Detail (Res, "Safe to remove " & Loc);
                        Need_Rf := True;
                     when VE.Open_Handles =>
                        Res.OK := False;
                        Set_Detail (Res, "Volume in use (" & Unsigned_32'Image (Ans.Open) & " open)");
                     when VE.Not_Removable =>
                        Res.OK := False;
                        Set_Detail (Res, "Volume is not removable");
                     when VE.Not_Attached =>
                        Res.OK := True;
                        Set_Detail (Res, "Volume already detached");
                        Need_Rf := True;
                     when VE.Flush_Failed =>
                        Res.OK := False;
                        Set_Detail (Res, "Flush failed; do not unplug");
                     when VE.Access_Denied =>
                        Res.OK := False;
                        Set_Detail (Res, "Eject permission denied");
                  end case;
               else
                  Res.OK := False;
                  Set_Detail (Res, "Eject failed");
               end if;
            end;
      end case;

      AW.Lock;
      Cmd_Res_Data := Res;
      Cmd_Res_Ready := True;
      AW.Set_Ready_Locked (AW.Job_Desktop_Icons_Cmd, True);
      if Need_Rf then
         AW.Set_Pending_Locked (AW.Job_Desktop_Icons_Refresh, True);
      end if;
      AW.Unlock;
      Notify_Main := True;
   end Step_Cmd;

   procedure Start is
   begin
      AW.Start;
      AW.Lock;
      if not Adapter_Ready then
         AW.Register_Handler_Locked (AW.Job_Desktop_Icons_Refresh, Step_Refresh'Access);
         AW.Register_Handler_Locked (AW.Job_Desktop_Icons_Cmd, Step_Cmd'Access);
         Adapter_Ready := True;
      end if;
      AW.Unlock;
   end Start;

   procedure Stop is
   begin
      AW.Lock;
      Adapter_Ready := False;
      Snap_Ready := False;
      Cmd_Res_Ready := False;
      Cmd_Pending.Kind := Cmd_None;
      AW.Set_Ready_Locked (AW.Job_Desktop_Icons_Refresh, False);
      AW.Set_Ready_Locked (AW.Job_Desktop_Icons_Cmd, False);
      AW.Unlock;
   end Stop;

   procedure Set_Scope
     (Zone_Slug       : String;
      Include_Volumes : Boolean)
   is
      N : constant Natural := Natural'Min (Zone_Slug'Length, Scope_Slug'Length);
   begin
      AW.Lock;
      Scope_Slug := [others => ' '];
      if N > 0 then
         Scope_Slug (1 .. N) := Zone_Slug (Zone_Slug'First .. Zone_Slug'First + N - 1);
      end if;
      Scope_Slug_Len := N;
      Scope_Volumes := Include_Volumes;
      AW.Unlock;
   end Set_Scope;

   procedure Request_Refresh is
   begin
      AW.Lock;
      if Adapter_Ready then
         AW.Set_Pending_Locked (AW.Job_Desktop_Icons_Refresh, True);
      end if;
      AW.Unlock;
   end Request_Refresh;

   function Snapshot_Ready return Boolean is
      R : Boolean;
   begin
      AW.Lock;
      R := Snap_Ready;
      AW.Unlock;
      return R;
   end Snapshot_Ready;

   procedure Take_Snapshot (Data : out Snapshot; Ready : out Boolean) is
   begin
      AW.Lock;
      Ready := Snap_Ready;
      if Snap_Ready then
         Data := Snap_Data;
         Snap_Ready := False;
         AW.Set_Ready_Locked (AW.Job_Desktop_Icons_Refresh, False);
      else
         Data := (others => <>);
      end if;
      AW.Unlock;
   end Take_Snapshot;

   procedure Enqueue_Cmd (C : Pending_Command) is
   begin
      AW.Lock;
      if Adapter_Ready then
         Cmd_Pending := C;
         AW.Set_Pending_Locked (AW.Job_Desktop_Icons_Cmd, True);
      end if;
      AW.Unlock;
   end Enqueue_Cmd;

   procedure Copy_Str (Dst : out String; Dst_Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Str;

   procedure Request_Save_Layout
     (Prefs      : IS_Pkg.Layout_Prefs;
      Show_Icons : Boolean)
   is
      C : Pending_Command;
   begin
      C.Kind := Cmd_Save_Layout;
      C.Prefs := Prefs;
      C.Show_Icons := Show_Icons;
      Enqueue_Cmd (C);
   end Request_Save_Layout;

   procedure Request_New_Folder
     (Desktop_Dir : String;
      Folder_Name : String)
   is
      C : Pending_Command;
   begin
      C.Kind := Cmd_New_Folder;
      Copy_Str (C.Dir, C.Dir_Len, Desktop_Dir);
      Copy_Str (C.Arg1, C.Arg1_Len, Folder_Name);
      Enqueue_Cmd (C);
   end Request_New_Folder;

   procedure Request_Rename
     (Desktop_Dir : String;
      Old_Name    : String;
      New_Name    : String)
   is
      C : Pending_Command;
   begin
      C.Kind := Cmd_Rename;
      Copy_Str (C.Dir, C.Dir_Len, Desktop_Dir);
      Copy_Str (C.Arg1, C.Arg1_Len, Old_Name);
      Copy_Str (C.Arg2, C.Arg2_Len, New_Name);
      Enqueue_Cmd (C);
   end Request_Rename;

   procedure Request_Delete
     (Desktop_Dir : String;
      Entry_Name  : String;
      Is_Folder   : Boolean)
   is
      C : Pending_Command;
   begin
      C.Kind := Cmd_Delete;
      Copy_Str (C.Dir, C.Dir_Len, Desktop_Dir);
      Copy_Str (C.Arg1, C.Arg1_Len, Entry_Name);
      C.Flag := Is_Folder;
      Enqueue_Cmd (C);
   end Request_Delete;

   procedure Request_Eject
     (Locator     : String;
      Force_Close : Boolean := False)
   is
      C : Pending_Command;
   begin
      C.Kind := Cmd_Eject;
      Copy_Str (C.Arg1, C.Arg1_Len, Locator);
      C.Flag := Force_Close;
      Enqueue_Cmd (C);
   end Request_Eject;

   function Command_Result_Ready return Boolean is
      R : Boolean;
   begin
      AW.Lock;
      R := Cmd_Res_Ready;
      AW.Unlock;
      return R;
   end Command_Result_Ready;

   procedure Take_Command_Result (Result : out Command_Result; Ready : out Boolean) is
   begin
      AW.Lock;
      Ready := Cmd_Res_Ready;
      if Cmd_Res_Ready then
         Result := Cmd_Res_Data;
         Cmd_Res_Ready := False;
         AW.Set_Ready_Locked (AW.Job_Desktop_Icons_Cmd, False);
      else
         Result := (others => <>);
      end if;
      AW.Unlock;
   end Take_Command_Result;
end Desktop_Icon_FS;
