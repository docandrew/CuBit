------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Filesystems;
with CuBit.Filesystem.Client;
with CuBit.Foundation;
with CuBit.Foundation.Contracts.Filesystem;
with CuBit.Kernel_ABI;
with CuBit.Memory_Loans;
with CuBit.Messages;

package body CuBit.Zone_Storage is
   package FS  renames CuBit.Filesystems;
   package FSC renames CuBit.Filesystem.Client;
   package CF  renames CuBit.Foundation.Contracts.Filesystem;
   package F   renames CuBit.Foundation;
   package ABI renames CuBit.Kernel_ABI;
   use CuBit.Messages;
   use type FS.Open_Options, FSC.Outcome_Kind;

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
      CuBit.Memory_Loans.Revoke_Peers (Loan);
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
      Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK      : Boolean := False;
      New_Inode : Unsigned_64 := 0;
      Outcome   : FSC.Outcome_Kind;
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
      FSC.Mkdir
        (FS_EP, Dir_Path, Loan, New_Inode, Outcome,
         Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
      CuBit.Memory_Loans.Close (Loan);
   end Ensure_Dir;

   procedure Read_Text_File
     (FS_EP     : H.Endpoint;
      File_Path : String;
      Output    : out String;
      Length    : out Natural;
      OK        : out Boolean)
   is
      Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK      : Boolean := False;
      Open_Rep  : FS.Open_Reply;
      Outcome   : FSC.Outcome_Kind;
      Close_Out : FSC.Outcome_Kind;
      Req_Msg   : Message;
      Rep_Msg   : Message;
      Handle    : FS.File_Handle := FS.INVALID_FILE_HANDLE;
      FSize     : Unsigned_64 := 0;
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
      FSC.Open_File
        (FS_EP, File_Path, FS.OPEN_READ_ONLY, Loan, Open_Rep, Outcome,
         Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
      if Outcome /= FSC.Done then
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;
      Handle := Open_Rep.Handle;
      FSize := Open_Rep.Size_Bytes;
      if FSize > 0 then
         declare
            Want : constant Natural := Natural (Unsigned_64'Min
              (Unsigned_64'Min (FSize, Unsigned_64 (Max_File_Bytes)), Unsigned_64 (Output'Length)));
         begin
            Req_Msg := FS.Read_Request (Handle, Unsigned_64 (Want));
            FSC.Call_Contract
              (FS_EP, CF.Op_Read, Req_Msg.words, Req_Msg.tag.length,
               Loan, Rep_Msg, Outcome,
               Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
            if Outcome = FSC.Done then
               declare
                  Got : constant Natural := Natural (Unsigned_64'Min (Rep_Msg.words (0), Unsigned_64 (Want)));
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
      FSC.Close_File
        (FS_EP, Handle, Close_Out,
         Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
      CuBit.Memory_Loans.Close (Loan);
   end Read_Text_File;

   procedure Write_Text_File
     (FS_EP     : H.Endpoint;
      File_Path : String;
      Content   : String;
      OK        : out Boolean)
   is
      Loan      : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
      L_OK      : Boolean := False;
      Open_Rep  : FS.Open_Reply;
      Outcome   : FSC.Outcome_Kind;
      Flush_Out : FSC.Outcome_Kind;
      Close_Out : FSC.Outcome_Kind;
      Req_Msg   : Message;
      Rep_Msg   : Message;
      Handle    : FS.File_Handle := FS.INVALID_FILE_HANDLE;
      N         : constant Natural := Natural'Min (Content'Length, Max_File_Bytes);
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
      FSC.Open_File
        (FS_EP, File_Path,
         FS.OPEN_READ_WRITE or FS.OPEN_CREATE or FS.OPEN_TRUNCATE,
         Loan, Open_Rep, Outcome,
         Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
      if Outcome /= FSC.Done then
         CuBit.Memory_Loans.Close (Loan);
         return;
      end if;
      Handle := Open_Rep.Handle;
      if N > 0 then
         declare
            Dst : array (1 .. Max_File_Bytes) of Unsigned_8 with Import, Address => Loan.Base;
         begin
            for I in 1 .. N loop
               Dst (I) := Unsigned_8 (Character'Pos (Content (Content'First + I - 1)));
            end loop;
         end;
         Req_Msg := FS.Write_Request (Handle, Unsigned_64 (N));
         FSC.Call_Contract
           (FS_EP, CF.Op_Write, Req_Msg.words, Req_Msg.tag.length,
            Loan, Rep_Msg, Outcome,
            Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
         OK := (Outcome = FSC.Done and then Rep_Msg.words (0) = Unsigned_64 (N));
         if OK then
            FSC.Flush_File
              (FS_EP, Handle, Flush_Out,
               Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
         end if;
      else
         OK := True;
      end if;
      FSC.Close_File
        (FS_EP, Handle, Close_Out,
         Deadline_Ms => F.Milliseconds (IO_Timeout_Ms));
      CuBit.Memory_Loans.Close (Loan);
   end Write_Text_File;

end CuBit.Zone_Storage;
