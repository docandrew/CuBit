------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Hosted driver for CuBit.ACPI_IO_Regions: scans the AML files named on
--  the command line (each whole, then again in overlapping chunks as the
--  launcher reads a table) and prints the regions found.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Command_Line;
with Ada.Direct_IO;
with Ada.Directories;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with CuBit.ACPI_IO_Regions;

procedure Scan_Main is
   package R renames CuBit.ACPI_IO_Regions;
   package Byte_IO is new Ada.Direct_IO (Unsigned_8);

   function Hex (V : Unsigned_32) return String is
      Digits_Of : constant String := "0123456789ABCDEF";
      Result : String (1 .. 4);
      X : Unsigned_32 := V;
   begin
      for I in reverse Result'Range loop
         Result (I) := Digits_Of (Natural (X mod 16) + 1);
         X := X / 16;
      end loop;
      return Result;
   end Hex;

   procedure Show (Label : String; L : R.Region_List) is
   begin
      Ada.Text_IO.Put_Line (Label & " regions" & L.Count'Image & " refused" & L.Refused'Image
                            & " dropped" & L.Dropped'Image);
      for K in 1 .. L.Count loop
         Ada.Text_IO.Put_Line ("  " & Hex (L.Items (K).First) & " +" & L.Items (K).Count'Image);
      end loop;
   end Show;

   Chunk : constant := 64;
begin
   for A in 1 .. Ada.Command_Line.Argument_Count loop
      declare
         Name : constant String := Ada.Command_Line.Argument (A);
         Size : constant Natural := Natural (Ada.Directories.Size (Name));
         Data : R.Byte_Array (1 .. Size);
         F : Byte_IO.File_Type;
         Whole, Chunked : R.Region_List;
         Start : Positive := 1;
      begin
         Byte_IO.Open (F, Byte_IO.In_File, Name);
         for I in Data'Range loop
            Byte_IO.Read (F, Data (I));
         end loop;
         Byte_IO.Close (F);
         R.Scan (Data, Data'Length, Whole);
         Show ("whole", Whole);
         --  Chunks of Chunk bytes taken, each read with Longest_Match more.
         while Start <= Data'Last loop
            declare
               Last : constant Natural := Natural'Min (Data'Last, Start + Chunk + R.Longest_Match - 1);
            begin
               R.Scan (Data (Start .. Last), Chunk, Chunked);
            end;
            Start := Start + Chunk;
         end loop;
         Show ("chunked", Chunked);
      end;
   end loop;
end Scan_Main;
