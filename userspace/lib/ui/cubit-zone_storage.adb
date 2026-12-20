------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Filesystems;
with CuBit.Kernel_ABI;
with CuBit.Memory_Loans;
with CuBit.Messages;

package body CuBit.Zone_Storage is
   package FS  renames CuBit.Filesystems;
   package ABI renames CuBit.Kernel_ABI;
   use CuBit.Messages;
   use type FS.Open_Options;

   IO_Timeout_Ms : constant Unsigned_64 := 2_000;

   procedure Fetch_Notes_Todos
     (Notes_EP   : H.Endpoint;
      Output     : out String;
      Length     : out Natural;
      OK         : out Boolean;
      Timeout_Ms : Unsigned_64 := 1_500)
   is
      Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK : Boolean := False;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
   begin
      Output := [others => ' '];
      Length := 0;
      OK := False;
      if not H.Valid (Notes_EP) or else Output'Length = 0 then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, L_OK);
      if not L_OK then
         return;
      end if;
      Msg.tag := (label => OP_NOTES_GET_TODOS, length => 0,
                  protocol => 0, ipc => <>, reserved => 0);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Notes_EP, Msg, Loan, Writable => True, Deadline => Deadline_After (Timeout_Ms));
      if Tag.label = ABI.Reply_OK and then Tag.length >= 1 then
         declare
            N   : constant Natural := Natural (Unsigned_64'Min
              (Unsigned_64'Min (Msg.words (0), 4096), Unsigned_64 (Output'Length)));
            Src : constant array (1 .. 4096) of Unsigned_8 with Import, Address => Loan.Base;
         begin
            for I in 1 .. N loop
               Output (Output'First + I - 1) := Character'Val (Src (I));
            end loop;
            Length := N;
            OK := True;
         end;
      end if;
      CuBit.Memory_Loans.Close (Loan);
   end Fetch_Notes_Todos;

   procedure Ensure_Dir
     (FS_EP    : H.Endpoint;
      Dir_Path : String)
   is
      Loan : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK : Boolean := False;
      Msg  : Message := NULL_MESSAGE;
      Tag  : MessageTag;
      pragma Unreferenced (Tag);
   begin
      if not H.Valid (FS_EP) or else Dir_Path'Length = 0
        or else Dir_Path'Length > FS.MAXIMUM_PATH_BYTES
      then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, L_OK);
      if not L_OK then
         return;
      end if;
      declare
         Dst : String (Dir_Path'Range) with Import, Address => Loan.Base;
      begin
         Dst := Dir_Path;
      end;
      Msg.tag := (label => FS.OP_MKDIR, length => 4,
                  protocol => 0, ipc => <>, reserved => 0);
      Msg.words := [0 => 0, 1 => Unsigned_64 (Dir_Path'Length), 2 => 0, 3 => 0];
      Tag := CuBit.Memory_Loans.Call_Lending
        (FS_EP, Msg, Loan, Writable => False, Deadline => Deadline_After (IO_Timeout_Ms));
      CuBit.Memory_Loans.Close (Loan);
   end Ensure_Dir;

   procedure Read_Text_File
     (FS_EP     : H.Endpoint;
      File_Path : String;
      Output    : out String;
      Length    : out Natural;
      OK        : out Boolean)
   is
      Loan   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK   : Boolean := False;
      Msg    : Message := NULL_MESSAGE;
      Tag    : MessageTag;
      Handle : FS.File_Handle := FS.INVALID_FILE_HANDLE;
      FSize  : Unsigned_64 := 0;
   begin
      Output := [others => ' '];
      Length := 0;
      OK := False;
      if not H.Valid (FS_EP) or else File_Path'Length = 0
        or else File_Path'Length > FS.MAXIMUM_PATH_BYTES or else Output'Length = 0
      then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (8, Loan, L_OK);
      if not L_OK then
         return;
      end if;
      declare
         Dst : String (File_Path'Range) with Import, Address => Loan.Base;
      begin
         Dst := File_Path;
      end;
      Msg := FS.Open_Request (FS.Nonempty_Path_Byte_Count (File_Path'Length), FS.OPEN_READ_ONLY);
      Tag := CuBit.Memory_Loans.Call_Lending
        (FS_EP, Msg, Loan, Writable => False, Deadline => Deadline_After (IO_Timeout_Ms));
      if Tag.label /= FS.REPLY_OK then
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;
      Handle := FS.File_Handle (Msg.words (0));
      FSize := Msg.words (1);
      if FSize > 0 then
         declare
            Want : constant Natural := Natural (Unsigned_64'Min
              (Unsigned_64'Min (FSize, Unsigned_64 (Max_File_Bytes)), Unsigned_64 (Output'Length)));
         begin
            Msg := FS.Read_Request (Handle, Unsigned_64 (Want));
            Tag := CuBit.Memory_Loans.Call_Lending
              (FS_EP, Msg, Loan, Writable => True, Deadline => Deadline_After (IO_Timeout_Ms));
            if Tag.label = FS.REPLY_OK then
               declare
                  Got : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), Unsigned_64 (Want)));
                  Src : constant array (1 .. Max_File_Bytes) of Unsigned_8 with Import, Address => Loan.Base;
               begin
                  for I in 1 .. Got loop
                     Output (Output'First + I - 1) := Character'Val (Src (I));
                  end loop;
                  Length := Got;
                  OK := Got > 0;
               end;
            end if;
         end;
      end if;
      declare
         C_Msg : Message := FS.Close_Request (Handle);
         C_Tag : MessageTag;
         pragma Unreferenced (C_Tag);
      begin
         C_Tag := capCall (FS_EP, C_Msg, Deadline_After (IO_Timeout_Ms));
      end;
      CuBit.Memory_Loans.Close (Loan);
   end Read_Text_File;

   procedure Write_Text_File
     (FS_EP     : H.Endpoint;
      File_Path : String;
      Content   : String;
      OK        : out Boolean)
   is
      Loan   : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK   : Boolean := False;
      Msg    : Message := NULL_MESSAGE;
      Tag    : MessageTag;
      Handle : FS.File_Handle := FS.INVALID_FILE_HANDLE;
      N      : constant Natural := Natural'Min (Content'Length, Max_File_Bytes);
   begin
      OK := False;
      if not H.Valid (FS_EP) or else File_Path'Length = 0
        or else File_Path'Length > FS.MAXIMUM_PATH_BYTES
      then
         return;
      end if;
      CuBit.Memory_Loans.Create_Mapped (8, Loan, L_OK);
      if not L_OK then
         return;
      end if;
      declare
         Dst : String (File_Path'Range) with Import, Address => Loan.Base;
      begin
         Dst := File_Path;
      end;
      Msg := FS.Open_Request
        (FS.Nonempty_Path_Byte_Count (File_Path'Length),
         FS.OPEN_READ_WRITE or FS.OPEN_CREATE or FS.OPEN_TRUNCATE);
      Tag := CuBit.Memory_Loans.Call_Lending
        (FS_EP, Msg, Loan, Writable => False, Deadline => Deadline_After (IO_Timeout_Ms));
      if Tag.label /= FS.REPLY_OK then
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;
      Handle := FS.File_Handle (Msg.words (0));
      if N > 0 then
         declare
            Dst : array (1 .. Max_File_Bytes) of Unsigned_8 with Import, Address => Loan.Base;
         begin
            for I in 1 .. N loop
               Dst (I) := Unsigned_8 (Character'Pos (Content (Content'First + I - 1)));
            end loop;
         end;
         Msg := FS.Write_Request (Handle, Unsigned_64 (N));
         Tag := CuBit.Memory_Loans.Call_Lending
           (FS_EP, Msg, Loan, Writable => False, Deadline => Deadline_After (IO_Timeout_Ms));
         OK := (Tag.label = FS.REPLY_OK and then Msg.words (0) = Unsigned_64 (N));
         if OK then
            declare
               F_Msg : Message := FS.Flush_Request (Handle);
               F_Tag : MessageTag;
               pragma Unreferenced (F_Tag);
            begin
               F_Tag := capCall (FS_EP, F_Msg, Deadline_After (IO_Timeout_Ms));
            end;
         end if;
      else
         OK := True;
      end if;
      declare
         C_Msg : Message := FS.Close_Request (Handle);
         C_Tag : MessageTag;
         pragma Unreferenced (C_Tag);
      begin
         C_Tag := capCall (FS_EP, C_Msg, Deadline_After (IO_Timeout_Ms));
      end;
      CuBit.Memory_Loans.Close (Loan);
   end Write_Text_File;

end CuBit.Zone_Storage;
