------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  wc.app: typed word, line, and byte counter demonstrating manifest-declared
--  typed input parameters (Parameters) and typed process results
--  (Process_Result).
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Canonical_Readers;
with CuBit.Filesystems; use CuBit.Filesystems;
with CuBit.Handles;
with CuBit.Memory_Loans;
with CuBit.Messages; use CuBit.Messages;
with Parameters;
with Process_Result;
with Startup;

procedure Main is
   Params : constant Parameters.Wc_Parameters_Value := Parameters.Value;
   Path   : constant String := CuBit.Canonical_Readers.Image (Params.path);
   Inline : constant String := CuBit.Canonical_Readers.Image (Params.content);

   Lines   : Integer_64 := 0;
   Words   : Integer_64 := 0;
   Bytes   : Integer_64 := 0;
   In_Word : Boolean := False;

   procedure Scan_Chunk (Chunk : String) is
   begin
      for C of Chunk loop
         Bytes := Bytes + 1;
         if C = ASCII.LF then
            Lines := Lines + 1;
         end if;
         if C in ' ' | ASCII.HT | ASCII.LF | ASCII.CR then
            In_Word := False;
         elsif not In_Word then
            In_Word := True;
            Words := Words + 1;
         end if;
      end loop;
   end Scan_Chunk;
begin
   if Path'Length = 0 then
      Scan_Chunk (Inline);
      if Bytes > 0 and then Lines = 0 then
         Lines := 1;
      end if;
      Process_Result.Return_Value
        ((lines  => Lines,
          words  => Words,
          bytes  => Bytes,
          source => Process_Result.To_Text ("<text>"),
          ok     => True));
   end if;

   if not Startup.Filesystem.Present then
      Process_Result.Return_Value
        ((lines  => 0,
          words  => 0,
          bytes  => 0,
          source => Process_Result.To_Text (Path),
          ok     => False));
   end if;

   declare
      Filesystem : constant CuBit.Handles.Endpoint := Startup.Filesystem.Value;
      Loan       : CuBit.Memory_Loans.Buffer;
      Loan_OK    : Boolean := False;
      Msg        : Message;
      Tag        : MessageTag;
      File       : File_Handle := INVALID_FILE_HANDLE;
   begin
      CuBit.Memory_Loans.Create_Mapped (1, Loan, Loan_OK);
      if not Loan_OK or else Path'Length > 4_096 then
         Process_Result.Return_Value
           ((lines  => 0,
             words  => 0,
             bytes  => 0,
             source => Process_Result.To_Text (Path),
             ok     => False));
      end if;

      declare
         Name_View : String (Path'Range) with Import, Address => Loan.Base;
      begin
         Name_View := Path;
      end;
      Msg := Open_Request (Path'Length, OPEN_READ_ONLY);
      Tag := CuBit.Memory_Loans.Call_Lending
        (Filesystem, Msg, Loan, Writable => False, Deadline => CuBit.Messages.Wait_Forever);
      if Tag.label /= REPLY_OK then
         Process_Result.Return_Value
           ((lines  => 0,
             words  => 0,
             bytes  => 0,
             source => Process_Result.To_Text (Path),
             ok     => False));
      end if;
      File := File_Handle (Msg.words (0));

      loop
         Msg := Read_Request (File, 4_096);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Filesystem, Msg, Loan, Writable => True, Deadline => CuBit.Messages.Wait_Forever);
         exit when Tag.label /= REPLY_OK or else Msg.words (0) = 0;
         declare
            Got  : constant Natural := Natural (Unsigned_64'Min (Msg.words (0), 4_096));
            View : String (1 .. Got) with Import, Address => Loan.Base;
         begin
            Scan_Chunk (View);
         end;
      end loop;

      Msg := Close_Request (File);
      Tag := capCall (Filesystem, Msg, CuBit.Messages.Wait_Forever);
      pragma Unreferenced (Tag);

      Process_Result.Return_Value
        ((lines  => Lines,
          words  => Words,
          bytes  => Bytes,
          source => Process_Result.To_Text (Path),
          ok     => True));
   end;
end Main;
