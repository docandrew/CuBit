with GNAT.OS_Lib;
with System;
with Build_Timing;

package body Build_Platform is
   use Interfaces.C;
   use Interfaces.C.Strings;

   Lock_File_Mode : constant unsigned := 8#644#;
   Created_File_Mode : constant unsigned := 8#644#;
   Standard_Output_Descriptor : constant int := 1;
   Exec_Failed_Status : constant int := 127;
   Link_Text_Limit : constant := 4096;

   function c_link (Existing, New_Name : chars_ptr; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_link";
   function c_link_new
     (Existing, New_Name : chars_ptr; Out_Placed, Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_link_new";
   function c_symlink (Target, New_Name : chars_ptr; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_symlink";
   function c_readlink
     (Name : chars_ptr; Buffer : System.Address; Size : size_t; Out_Errno : access int) return long
     with Import, Convention => C, External_Name => "cubit_darwin_readlink";
   function c_chmod (Name : chars_ptr; Mode : unsigned; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_chmod";
   function c_set_times (Name : chars_ptr; Seconds : long; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_set_times";
   function c_rename_new
     (From, To : chars_ptr; Out_Placed, Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_rename_new";
   function c_rename_replace (From, To : chars_ptr; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_rename_replace";
   function c_rename_if_present
     (From, To : chars_ptr; Out_Moved, Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_rename_if_present";
   function c_mkdir_new
     (Name : chars_ptr; Mode : unsigned; Out_Created, Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_mkdir_new";
   function c_unlink_if_present (Name : chars_ptr; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_unlink_if_present";
   function c_rmdir_if_present (Name : chars_ptr; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_rmdir_if_present";
   function c_sync_path (Name : chars_ptr; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_sync_path";
   function c_process_alive (Process : int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_process_alive";
   function c_open_lock (Name : chars_ptr; Mode : unsigned; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_open_lock";
   function c_flock (Descriptor, Exclusive, Wait : int; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_flock";
   function c_same_file (Descriptor : int; Name : chars_ptr) return int
     with Import, Convention => C, External_Name => "cubit_darwin_same_file";
   function c_close (Descriptor : int; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_close";
   function c_open_stdout (Name : chars_ptr; Mode : unsigned) return int
     with Import, Convention => C, External_Name => "cubit_darwin_open_stdout";
   function c_wait4
     (Process : int; Out_Exit_Status : access int;
      Out_CPU_Us : access Interfaces.Unsigned_64; Out_Errno : access int) return int
     with Import, Convention => C, External_Name => "cubit_darwin_wait4";

   function c_getpid return int
     with Import, Convention => C, External_Name => "getpid";
   function c_fork return int
     with Import, Convention => C, External_Name => "fork";
   function c_chdir (Name : chars_ptr) return int
     with Import, Convention => C, External_Name => "chdir";
   function c_dup2 (From, To : int) return int
     with Import, Convention => C, External_Name => "dup2";
   function c_execve (Program : chars_ptr; Arguments, Environment : System.Address) return int
     with Import, Convention => C, External_Name => "execve";
   procedure c_exit (Status : int)
     with Import, Convention => C, External_Name => "_exit", No_Return;

   procedure Check (Result : int; Err : int; What, Name : String) is
   begin
      if Result /= 0 then
         raise Platform_Error with What & " " & Name & ": errno" & int'Image (Err);
      end if;
   end Check;

   procedure Link (Existing, New_Name : String) is
      A : chars_ptr := New_String (Existing);
      B : chars_ptr := New_String (New_Name);
      Err : aliased int := 0;
      Result : constant int := c_link (A, B, Err'Access);
   begin
      Free (A); Free (B);
      Check (Result, Err, "link", New_Name);
      Build_Timing.Count (Build_Timing.Files_Linked);
   end Link;

   procedure Link_New (Existing, New_Name : String; Placed : out Boolean) is
      A : chars_ptr := New_String (Existing);
      B : chars_ptr := New_String (New_Name);
      Placed_Flag : aliased int := 0;
      Err : aliased int := 0;
      Result : constant int := c_link_new (A, B, Placed_Flag'Access, Err'Access);
   begin
      Free (A); Free (B);
      Check (Result, Err, "link", New_Name);
      Placed := Placed_Flag /= 0;
   end Link_New;

   procedure Symbolic_Link (Target, New_Name : String) is
      A : chars_ptr := New_String (Target);
      B : chars_ptr := New_String (New_Name);
      Err : aliased int := 0;
      Result : constant int := c_symlink (A, B, Err'Access);
   begin
      Free (A); Free (B);
      Check (Result, Err, "symlink", New_Name);
   end Symbolic_Link;

   function Link_Target (Name : String) return String is
      Buffer : aliased char_array (1 .. Link_Text_Limit);
      C_Name : chars_ptr := New_String (Name);
      Err : aliased int := 0;
      Length : constant long := c_readlink (C_Name, Buffer'Address, Buffer'Length, Err'Access);
   begin
      Free (C_Name);
      if Length < 0 or else Length >= Link_Text_Limit then
         raise Platform_Error with "readlink " & Name & ": errno" & int'Image (Err);
      end if;
      return To_Ada (Buffer (1 .. size_t (Length)), Trim_Nul => False);
   end Link_Target;

   function Is_Symbolic_Link (Name : String) return Boolean is
     (GNAT.OS_Lib.Is_Symbolic_Link (Name));

   function Is_Executable (Name : String) return Boolean is
     (GNAT.OS_Lib.Is_Executable_File (Name));

   procedure Change_Mode (Name : String; Mode : unsigned) is
      C_Name : chars_ptr := New_String (Name);
      Err : aliased int := 0;
      Result : constant int := c_chmod (C_Name, Mode, Err'Access);
   begin
      Free (C_Name);
      Check (Result, Err, "chmod", Name);
   end Change_Mode;

   procedure Set_Times (Name : String; Seconds : long) is
      C_Name : chars_ptr := New_String (Name);
      Err : aliased int := 0;
      Result : constant int := c_set_times (C_Name, Seconds, Err'Access);
   begin
      Free (C_Name);
      Check (Result, Err, "utimensat", Name);
   end Set_Times;

   procedure Rename_New (From, To : String; Placed : out Boolean) is
      A : chars_ptr := New_String (From);
      B : chars_ptr := New_String (To);
      Placed_Flag : aliased int := 0;
      Err : aliased int := 0;
      Result : constant int := c_rename_new (A, B, Placed_Flag'Access, Err'Access);
   begin
      Free (A); Free (B);
      Check (Result, Err, "rename", To);
      Placed := Placed_Flag /= 0;
   end Rename_New;

   procedure Rename_Replace (From, To : String) is
      A : chars_ptr := New_String (From);
      B : chars_ptr := New_String (To);
      Err : aliased int := 0;
      Result : constant int := c_rename_replace (A, B, Err'Access);
   begin
      Free (A); Free (B);
      Check (Result, Err, "rename", To);
   end Rename_Replace;

   procedure Rename_If_Present (From, To : String; Moved : out Boolean) is
      A : chars_ptr := New_String (From);
      B : chars_ptr := New_String (To);
      Moved_Flag : aliased int := 0;
      Err : aliased int := 0;
      Result : constant int := c_rename_if_present (A, B, Moved_Flag'Access, Err'Access);
   begin
      Free (A); Free (B);
      Check (Result, Err, "rename", To);
      Moved := Moved_Flag /= 0;
   end Rename_If_Present;

   procedure Make_Directory_New (Name : String; Created : out Boolean) is
      C_Name : chars_ptr := New_String (Name);
      Created_Flag : aliased int := 0;
      Err : aliased int := 0;
      Result : constant int := c_mkdir_new (C_Name, Writable_Directory, Created_Flag'Access, Err'Access);
   begin
      Free (C_Name);
      Check (Result, Err, "mkdir", Name);
      Created := Created_Flag /= 0;
   end Make_Directory_New;

   procedure Delete_File_If_Present (Name : String) is
      C_Name : chars_ptr := New_String (Name);
      Err : aliased int := 0;
      Result : constant int := c_unlink_if_present (C_Name, Err'Access);
   begin
      Free (C_Name);
      Check (Result, Err, "unlink", Name);
   end Delete_File_If_Present;

   procedure Delete_Directory_If_Present (Name : String) is
      C_Name : chars_ptr := New_String (Name);
      Err : aliased int := 0;
      Result : constant int := c_rmdir_if_present (C_Name, Err'Access);
   begin
      Free (C_Name);
      Check (Result, Err, "rmdir", Name);
   end Delete_Directory_If_Present;

   function Acquire (Name : String; Mode : Lock_Mode; Wait : Boolean) return Lock is
      Exclusive_Flag : constant int := (case Mode is when Shared => 0, when Exclusive => 1);
      Wait_Flag : constant int := (if Wait then 1 else 0);
   begin
      loop
         declare
            C_Name : chars_ptr := New_String (Name);
            Err : aliased int := 0;
            Descriptor : constant int := c_open_lock (C_Name, Lock_File_Mode, Err'Access);
            Result : int;
            Ignored : int;
            Ignored_Err : aliased int := 0;
         begin
            if Descriptor < 0 then
               Free (C_Name);
               raise Platform_Error with "open " & Name & ": errno" & int'Image (Err);
            end if;
            Result := c_flock (Descriptor, Exclusive_Flag, Wait_Flag, Err'Access);
            if Result /= 0 then
               Ignored := c_close (Descriptor, Ignored_Err'Access);
               Free (C_Name);
               if Result = 1 then
                  return No_Lock;
               end if;
               raise Platform_Error with "flock " & Name & ": errno" & int'Image (Err);
            end if;
            --  The holder before us may have deleted the file while we
            --  waited: only a lock on the file the name currently denotes counts.
            if c_same_file (Descriptor, C_Name) /= 0 then
               return (Descriptor => Descriptor, Name => C_Name);
            end if;
            Ignored := c_close (Descriptor, Ignored_Err'Access);
            Free (C_Name);
         end;
      end loop;
   end Acquire;

   procedure Release (L : in out Lock; Delete : Boolean) is
      Err : aliased int := 0;
   begin
      if Delete then
         Check (c_unlink_if_present (L.Name, Err'Access), Err, "unlink", Value (L.Name));
      end if;
      Check (c_close (L.Descriptor, Err'Access), Err, "close", Value (L.Name));
      Free (L.Name);
      L := No_Lock;
   end Release;

   function This_Host return Build_Host is (Darwin);

   Nix_Store : constant String := "/nix/store/";
   Nix_Store_Program : constant String := "nix-store";

   function Records_In_Place (Path : String; Toolchain : Boolean) return Boolean is
      pragma Unreferenced (Toolchain);
   begin
      return Path'Length > Nix_Store'Length
        and then Path (Path'First .. Path'First + Nix_Store'Length - 1) = Nix_Store;
   end Records_In_Place;

   procedure Keep_Recorded_Tree (Path, Root_Name, Work : String) is
      use GNAT.OS_Lib;
      Arguments : GNAT.OS_Lib.Argument_List_Access := new GNAT.OS_Lib.Argument_List'
        (new String'("--add-root"), new String'(Root_Name), new String'("--realise"), new String'(Path));
      Program : GNAT.OS_Lib.String_Access := Locate_Exec_On_Path (Nix_Store_Program);
      Succeeded : Boolean := False;
      Code : Integer;
   begin
      if Program /= null then
         Spawn (Program.all, Arguments.all, Work & "/" & Nix_Store_Program & ".out", Succeeded, Code);
         Succeeded := Succeeded and then Code = 0;
         GNAT.OS_Lib.Free (Program);
      end if;
      GNAT.OS_Lib.Free (Arguments);
      if not Succeeded then
         raise Platform_Error with "cannot add a Nix garbage-collector root for " & Path &
           " (" & Nix_Store_Program & " --add-root)";
      end if;
   end Keep_Recorded_Tree;

   procedure Mark_Alive (Lock_Directory : String) is null;

   function Process_Alive (Process : int) return Boolean is
     (c_process_alive (Process) /= 0);

   procedure Sync (Name : String) is
      C_Name : chars_ptr := New_String (Name);
      Err : aliased int := 0;
      Result : constant int := c_sync_path (C_Name, Err'Access);
   begin
      Free (C_Name);
      if Result = -1 then
         raise Platform_Error with "open " & Name & ": errno" & int'Image (Err);
      elsif Result = -2 then
         raise Platform_Error with "fsync " & Name & ": errno" & int'Image (Err);
      elsif Result /= 0 then
         raise Platform_Error with "close " & Name & ": errno" & int'Image (Err);
      end if;
      Build_Timing.Count (Build_Timing.Syncs);
   end Sync;

   function Process_Id return int is (c_getpid);

   procedure Start_Child
     (Program : String; Arguments : Argument_List; Directory : String;
      Standard_Output : String; Child : out Child_Process)
   is
      --  Everything the child touches is made before fork: after it, the
      --  child only makes async-signal-safe system calls.
      C_Program : chars_ptr := New_String (Program);
      C_Directory : chars_ptr := New_String (Directory);
      C_Output : chars_ptr :=
        (if Standard_Output'Length > 0 then New_String (Standard_Output) else Null_Ptr);
      Vector : aliased Argument_List (1 .. Arguments'Length + 1) := [others => Null_Ptr];
      Environment : aliased constant Argument_List (1 .. 1) := [others => Null_Ptr];
      PID : int;
      Ignored : int;
      Ignored_Err : aliased int := 0;
   begin
      Vector (1 .. Arguments'Length) := Arguments;
      Build_Timing.Count (Build_Timing.Spawns);
      Build_Timing.Enter (Build_Timing.Spawn);
      PID := c_fork;
      if PID = 0 then
         if c_chdir (C_Directory) /= 0 then
            c_exit (Exec_Failed_Status);
         end if;
         if C_Output /= Null_Ptr then
            declare
               Descriptor : constant int := c_open_stdout (C_Output, Created_File_Mode);
            begin
               if Descriptor < 0 or else c_dup2 (Descriptor, Standard_Output_Descriptor) < 0 then
                  c_exit (Exec_Failed_Status);
               end if;
               Ignored := c_close (Descriptor, Ignored_Err'Access);
            end;
         end if;
         Ignored := c_execve (C_Program, Vector'Address, Environment'Address);
         c_exit (Exec_Failed_Status);
      end if;
      Build_Timing.Leave;
      Free (C_Program); Free (C_Directory); Free (C_Output);
      if PID < 0 then
         raise Platform_Error with "fork " & Program;
      end if;
      Child := PID;
   end Start_Child;

   procedure Run
     (Program : String; Arguments : Argument_List; Directory : String;
      Standard_Output : String; Exit_Status : out Integer)
   is
      Child : Child_Process;
      C_Exit_Status : aliased int := 0;
      CPU_Us : aliased Interfaces.Unsigned_64 := 0;
      Err : aliased int := 0;
      PID : int;
   begin
      Start_Child (Program, Arguments, Directory, Standard_Output, Child);
      declare
         Timed : Build_Timing.Scope (Build_Timing.Tool_Wait);
         pragma Unreferenced (Timed);
      begin
         PID := c_wait4 (Child, C_Exit_Status'Access, CPU_Us'Access, Err'Access);
      end;
      if PID /= Child then
         raise Platform_Error with "waitpid " & Program & ": errno" & int'Image (Err);
      end if;
      Build_Timing.Count (Build_Timing.Tool_CPU_Us, CPU_Us);
      Exit_Status := Integer (C_Exit_Status);
   end Run;

   --  No per-process places on a Darwin host (Build_Platform's spec).
   procedure Run_Confined
     (Program : String; Arguments : Argument_List; Directory : String;
      Standard_Output : String; Places : Place_List; Exit_Status : out Integer)
   is
      pragma Unreferenced (Places);
   begin
      Run (Program, Arguments, Directory, Standard_Output, Exit_Status);
   end Run_Confined;

   procedure Start_Confined
     (Program : String; Arguments : Argument_List; Directory : String;
      Standard_Output : String; Places : Place_List; Child : out Child_Process)
   is
      pragma Unreferenced (Places);
   begin
      Start_Child (Program, Arguments, Directory, Standard_Output, Child);
   end Start_Confined;

   procedure Wait_Any (Child : out Child_Process; Exit_Status : out Integer) is
      C_Exit_Status : aliased int := 0;
      CPU_Us : aliased Interfaces.Unsigned_64 := 0;
      Err : aliased int := 0;
      PID : int;
   begin
      declare
         Timed : Build_Timing.Scope (Build_Timing.Tool_Wait);
         pragma Unreferenced (Timed);
      begin
         PID := c_wait4 (-1, C_Exit_Status'Access, CPU_Us'Access, Err'Access);
      end;
      if PID <= 0 then
         raise Platform_Error with "wait4(-1): errno" & int'Image (Err);
      end if;
      Build_Timing.Count (Build_Timing.Tool_CPU_Us, CPU_Us);
      Child := PID;
      Exit_Status := Integer (C_Exit_Status);
   end Wait_Any;

end Build_Platform;
