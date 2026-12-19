------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;
with CuBit.Messages; use CuBit.Messages;
with CuBit.Memory_Loans;
with Compositor_Requests;
with Desktop_Endpoints;

package body Desktop_App_Describe is
   package CR renames Compositor_Requests;

   Flight      : CR.State;
   Loan        : CuBit.Memory_Loans.Buffer := CuBit.Memory_Loans.Empty_Buffer;
   Attempted   : Boolean := False;
   Initialized : Boolean := False;

   procedure Quarantine is
   begin
      CR.Quarantine (Flight);
      debugPrint ("desktop: app describe uncertain; page retained" & ASCII.LF);
   end Quarantine;

   procedure Initialize is
      OK : Boolean;
   begin
      if Attempted then
         return;
      end if;
      Attempted := True;
      CuBit.Memory_Loans.Create_Mapped (1, Loan, OK);
      Initialized := OK;
      if not OK then
         debugPrint ("desktop: app describe page loan creation failed" & ASCII.LF);
      end if;
   end Initialize;

   function Ready return Boolean is (Initialized and then CR.Available (Flight));
   function Unavailable return Boolean is
     ((Attempted and then not Initialized) or else CR.Faulted (Flight));

   procedure Describe (Owner : CuBit.Process_IDs.Process_ID; Result : out Answer) is
      Msg      : Message := NULL_MESSAGE;
      Tag      : MessageTag;
      Envelope : Boolean;
      Answered : Boolean := False;
   begin
      Result := (Owner => Owner, others => <>);
      if not Ready or else Owner = CuBit.Process_IDs.No_Process then
         return;
      end if;

      begin
         Msg.tag := (label => AN.Describe_Operation, length => AN.Request_Words,
                     protocol => 0, ipc => <>, reserved => 0);
         Msg.words (AN.Grant_Word) := 1;
         Msg.words (AN.Process_Word) := CuBit.Process_IDs.To_Word (Owner);
         Tag := CuBit.Memory_Loans.Call_Lending
           (Desktop_Endpoints.Process_Manager, Msg, Loan, Writable => True,
            Deadline => Deadline_After (2_000));
         Envelope := Tag /= NULL_TAG and then
           Tag.length = 1 and then Tag.protocol = 0 and then Tag.reserved = 0;
         Answered := Envelope and then
           Tag.label in AN.Status'Enum_Rep (AN.OK) | AN.Status'Enum_Rep (AN.Denied)
                      | AN.Status'Enum_Rep (AN.Invalid_Request) | AN.Status'Enum_Rep (AN.Unknown)
           and then Msg.words (0) = Unsigned_64 (Tag.label);
      exception
         when others =>
            Answered := False;
      end;

      if not Answered then
         Quarantine;
         return;
      end if;
      if Tag.label /= AN.Status'Enum_Rep (AN.OK) then
         return;
      end if;
      declare
         Page : array (0 .. AN.Record_Bytes - 1) of Unsigned_8 with Import, Address => Loan.Base;
         Name_Length : constant Natural := Natural (Page (AN.Name_Length_Offset));
         Identity_Length : constant Natural := Natural (Page (AN.Identity_Length_Offset));
      begin
         if Name_Length > AN.Maximum_Name_Bytes or else Identity_Length > AN.Maximum_Identity_Bytes then
            return;
         end if;
         Result.Known := True;
         for J in 1 .. Identity_Length loop
            Result.Identity (J) := Character'Val (Page (AN.Identity_Offset + J - 1));
         end loop;
         Result.Identity_Length := Identity_Length;
         declare
            Name : String (1 .. Name_Length);
         begin
            for J in Name'Range loop
               Name (J) := Character'Val (Page (AN.Name_Offset + J - 1));
            end loop;
            if Name_Length > 0 and then AN.Valid_Name (Name) then
               Result.Name (1 .. Name_Length) := Name;
               Result.Name_Length := Name_Length;
            end if;
         end;
      end;
   end Describe;
end Desktop_App_Describe;
