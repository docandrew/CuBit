------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  Hosted CLI wrapper for ELF2PE.Converter (ELF64-PIE -> PE32+ EFI_APPLICATION).
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Directories;
with Ada.Streams;
with Ada.Streams.Stream_IO;
with Ada.Text_IO;
with ELF2PE;
with ELF2PE.Converter;

procedure Main is
   package CL renames Ada.Command_Line;
   package SIO renames Ada.Streams.Stream_IO;
   use type ELF2PE.Converter.Status;
   use type Ada.Directories.File_Size;

   procedure Usage is
   begin
      Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error, "usage: elf2pe <input.elf> <output.efi>");
      CL.Set_Exit_Status (2);
   end Usage;
begin
   if CL.Argument_Count /= 2 then
      Usage;
      return;
   end if;

   declare
      In_Path  : constant String := CL.Argument (1);
      Out_Path : constant String := CL.Argument (2);
      In_Size  : constant Ada.Directories.File_Size := Ada.Directories.Size (In_Path);
   begin
      if In_Size > Ada.Directories.File_Size (ELF2PE.Converter.Max_ELF_Bytes) then
         Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error, "elf2pe: input exceeds bound");
         CL.Set_Exit_Status (1);
         return;
      end if;

      declare
         type Byte_Array_Access is access ELF2PE.Byte_Array;
         In_Len   : constant Natural := Natural (In_Size);
         In_Buf   : constant Byte_Array_Access := new ELF2PE.Byte_Array (0 .. (if In_Len = 0 then 0 else In_Len - 1));
         Out_Cap  : constant Natural := In_Len + 131072;
         Out_Buf  : constant Byte_Array_Access := new ELF2PE.Byte_Array (0 .. Out_Cap - 1);
         Out_Len  : Natural := 0;
         Result   : ELF2PE.Converter.Status;
         In_File  : SIO.File_Type;
         Out_File : SIO.File_Type;
      begin
         if In_Len > 0 then
            SIO.Open (In_File, SIO.In_File, In_Path);
            declare
               Raw  : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (In_Len));
               Last : Ada.Streams.Stream_Element_Offset;
            begin
               SIO.Read (In_File, Raw, Last);
               SIO.Close (In_File);
               if Natural (Last) /= In_Len then
                  Ada.Text_IO.Put_Line (Ada.Text_IO.Standard_Error, "elf2pe: short read");
                  CL.Set_Exit_Status (1);
                  return;
               end if;
               for I in 0 .. In_Len - 1 loop
                  In_Buf (I) := ELF2PE.Byte (Raw (Ada.Streams.Stream_Element_Offset (I + 1)));
               end loop;
            end;
            ELF2PE.Converter.Convert (In_Buf.all, Out_Buf.all, Out_Len, Result);
         else
            declare
               Empty : constant ELF2PE.Byte_Array (0 .. -1) := [];
            begin
               ELF2PE.Converter.Convert (Empty, Out_Buf.all, Out_Len, Result);
            end;
         end if;

         if Result /= ELF2PE.Converter.Success then
            Ada.Text_IO.Put_Line
              (Ada.Text_IO.Standard_Error, "elf2pe: " & ELF2PE.Converter.Status_Image (Result));
            CL.Set_Exit_Status (1);
            return;
         end if;

         SIO.Create (Out_File, SIO.Out_File, Out_Path);
         declare
            Raw : Ada.Streams.Stream_Element_Array (1 .. Ada.Streams.Stream_Element_Offset (Out_Len));
         begin
            for I in 0 .. Out_Len - 1 loop
               Raw (Ada.Streams.Stream_Element_Offset (I + 1)) :=
                 Ada.Streams.Stream_Element (Out_Buf (I));
            end loop;
            SIO.Write (Out_File, Raw);
         end;
         SIO.Close (Out_File);
      end;
   end;
end Main;
