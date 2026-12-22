with CuBit.Console_Route;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Filesystems.Access_Control;
with Domain_Identities;
with CuBit.Memory_Loans;
with CuBit.Handles;
with CuBit.Process_Calls;
with Startup;

procedure Main is
   --  The filesystem endpoint, scoped by the manifest's filesystem-scope.
   Filesystem : constant CuBit.Handles.Endpoint := Startup.Filesystem;
   Loan : CuBit.Memory_Loans.Buffer;
   OK : Boolean;
   Failures : Natural := 0;
   Msg : Message;
   Tag : MessageTag;
   Directory, Child : Directory_Handle;
   File : File_Handle;

   procedure Check (Condition : Boolean; Name : String) is
   begin
      if not Condition then
         Failures := Failures + 1;
         debugPrint ("FILESYSTEM-SCOPE-CHECK: FAIL " & Name & ASCII.LF);
      end if;
   end Check;

   procedure Put (Value : String) is
      View : String (Value'Range)
        with Import, Address => Loan.Base;
   begin
      View := Value;
   end Put;

   function Open_File (Name : String; Options : Open_Options := OPEN_READ_ONLY)
     return File_Handle
   is
   begin
      Put (Name);
      Msg := Open_Request (Name'Length, Options);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
      return (if Tag.label = REPLY_OK then File_Handle (Msg.words (0))
              else INVALID_FILE_HANDLE);
   end Open_File;

   procedure Close_File (Handle : File_Handle) is
   begin
      Msg := Close_Request (Handle);
      Tag := capCall (Filesystem, Msg, CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_OK, "close file");
   end Close_File;

   procedure Reject_Rename (Before, After : String) is
   begin
      Put (Before & After);
      Msg := Rename_Request (Before'Length, After'Length);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_ACCESS_DENIED, "rename requires both scopes");
      File := Open_File (Before);
      Check (File /= INVALID_FILE_HANDLE, "denied rename preserves source");
      if File /= INVALID_FILE_HANDLE then
         Close_File (File);
      end if;
   end Reject_Rename;
begin
   --  ABI-002: debug text into its logstore ring, never the kernel console.
   CuBit.Console_Route.Route_Named ("logstore");
   CuBit.Memory_Loans.Create_Mapped (1, Loan, OK);
   if not OK then
      debugPrint ("FILESYSTEM-SCOPE-CHECK: FAIL grant" & ASCII.LF);
      CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Failure);
   end if;

   Put ("@nvme:0/");
   Msg := Open_Directory_Request (8);
   Tag := CuBit.Memory_Loans.Call_Lending
     (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
   Check (Tag.label = REPLY_ACCESS_DENIED, "root denied");

   File := Open_File ("@nvme:0/scope-allowed/readme");
   Check (File /= INVALID_FILE_HANDLE, "read authorized despite ext2 mode 000");
   if File /= INVALID_FILE_HANDLE then
      Msg := Read_Request (File, 16);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem, Msg, Loan, Writable => True, Deadline => CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_OK and then Msg.words (0) = 16, "read content");
      Msg := Write_Request (File, 1);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_ACCESS_DENIED, "read handle cannot write");
      Close_File (File);
   end if;
   File := Open_File ("@nvme:0/scope-allowed/readme", OPEN_READ_WRITE);
   Check (File = INVALID_FILE_HANDLE and then Tag.label = REPLY_ACCESS_DENIED,
          "cannot acquire stronger handle");
   File := Open_File ("@nvme:0/scope-allowed-other/readme");
   Check (File = INVALID_FILE_HANDLE and then Tag.label = REPLY_ACCESS_DENIED,
          "component boundary excludes sibling");
   File := Open_File ("@nvme:0/scope-work/new", OPEN_READ_WRITE or OPEN_CREATE);
   Check (File /= INVALID_FILE_HANDLE, "scoped create");
   if File /= INVALID_FILE_HANDLE then
      Put ("CuBit");
      Msg := Write_Request (File, 5);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_OK and then Msg.words (0) = 5, "scoped write");
      Close_File (File);
   end if;
   File := Open_File ("@nvme:0/scope-allowed/new", OPEN_READ_WRITE or OPEN_CREATE);
   Check (File = INVALID_FILE_HANDLE and then Tag.label = REPLY_ACCESS_DENIED,
          "read scope cannot create");

   Reject_Rename
     ("@nvme:0/scope-allowed/readme", "@nvme:0/scope-work/stolen");
   Reject_Rename
     ("@nvme:0/scope-work/new", "@nvme:0/scope-allowed/injected");
   Reject_Rename
     ("@nvme:0/scope-work/new", "@nvme:0/scope-allowed-other/injected");

   Put ("@nvme:0/scope-allowed");
   Msg := Open_Directory_Request (21);
   Tag := CuBit.Memory_Loans.Call_Lending
     (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
   Check (Tag.label = REPLY_OK, "scoped directory");
   if Tag.label = REPLY_OK then
      Directory := Directory_Handle (Msg.words (0));
      Put ("nested");
      Msg := Open_Child_Directory_Request (Directory, 6);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_OK, "derive child within scope");
      if Tag.label = REPLY_OK then
         Child := Directory_Handle (Msg.words (0));
         Msg := Close_Directory_Request (Child);
         Tag := capCall (Filesystem, Msg, CuBit.Messages.Wait_Forever);
         Check (Tag.label = REPLY_OK, "close child");
      end if;

      --  Knowing administrative labels is not policy-installation authority.
      Msg := CuBit.Filesystems.Access_Control.Set_Bootstrap_Wildcard_Request
        (Target => Own_Process,
         Domain => Domain_Identities.System_Domain);
      Tag := capCall (Filesystem, Msg, CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_ACCESS_DENIED, "self-grant denied");
      Msg.tag := (label => OP_REVOKE_ACL, length => 1, protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => Own_Process_Word, others => 0];
      Tag := capCall (Filesystem, Msg, CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_ACCESS_DENIED, "untrusted policy edit denied");
      Msg := Rewind_Directory_Request (Directory);
      Tag := capCall (Filesystem, Msg, CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_OK, "denied update preserved existing handle");
      Msg := Close_Directory_Request (Directory);
      Tag := capCall (Filesystem, Msg, CuBit.Messages.Wait_Forever);
      Check (Tag.label = REPLY_OK, "close directory");
   end if;
   CuBit.Memory_Loans.Close (Loan);
   if Failures = 0 then
      debugPrint ("FILESYSTEM-SCOPE-CHECK: PASS" & ASCII.LF);
   end if;
   CuBit.Process_Calls.Exit_Process (CuBit.Process_Calls.Code_Of (Unsigned_64 (Failures)));
end Main;
