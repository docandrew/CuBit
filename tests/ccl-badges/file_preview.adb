--  Hosted drawing example. This paints sample data and never talks to hardware.
with Ada.Command_Line;
with Ada.Streams; use Ada.Streams;
with Ada.Streams.Stream_IO;
with Interfaces; use Interfaces;
with CuBit.UI; use CuBit.UI;
with CuBit.UI.Icon_Catalogs;
with CuBit.UI.Stock_Icons;
with CuBit.UI.Icon_Ribbons;

procedure File_Preview is
   package IO renames Ada.Streams.Stream_IO;
   package Art renames CuBit.UI.Icon_Catalogs;
   package Stock renames CuBit.UI.Stock_Icons;
   package Ribbons renames CuBit.UI.Icon_Ribbons;
   Ctx : Art.Context (4);
   Width : constant := 1050;
   Height : constant := 510;
   Pixels : aliased array (0 .. Width * Height - 1) of Color := [others => 0];
   C : constant Canvas := (addr => Pixels'Address, width => Width, height => Height,
                           pitch => Width * 4, others => <>);
   --  Pass the artwork and label explicitly so this preview needs no file parser.
   procedure Item (N : Natural; Name : String; Ref : Art.Icon_Ref; Label : String; Fill : Theme_Color) is
      Tag : constant Ribbons.Ribbon := Ribbons.Make (Label, Fill);
      X : constant Natural := N mod 5 * 210;
      Y : constant Natural := N / 5 * 102;
   begin
      Art.Draw (Ctx, C, (X + 9, Y + 17, 68, 68), Ref, Ribbon => Tag);
      Art.Draw (Ctx, C, (X + 86, Y + 23, 24, 24), Ref, Ribbon => Tag);
      Art.Draw (Ctx, C, (X + 124, Y + 27, 16, 16), Ref, Ribbon => Tag);
      Draw_UI_Text_Transparent (C, X + 86, Y + 53, Name, 16#E1EAF6#);
   end Item;
   F : IO.File_Type;
   RGB : Stream_Element_Array (1 .. Width * Height * 3);
   Pos : Stream_Element_Offset := 1;
begin
   Fill_Rect (C, (0, 0, Width, Height), 16#172332#);
   Item (0, "notes.txt", Stock.Sheet_Lines, "TXT", 16#479EEA#);
   Item (1, "intro.md", Stock.Sheet_Md, "MD", 16#465985#);
   Item (2, "spec.pdf", Stock.Sheet_Lines, "PDF", 16#FF5144#);
   Item (3, "plan.docx", Stock.Sheet_Lines, "DOCX", 16#397BFF#);
   Item (4, "error.log", Stock.Sheet_Lines, "LOG", 16#638193#);
   Item (5, "data.csv", Stock.Sheet_Grid, "CSV", 16#26BD7A#);
   Item (6, "api.json", Stock.Sheet_Code, "JSON", 16#CC8212#);
   Item (7, "tree.xml", Stock.Sheet_Code, "XML", 16#EA6644#);
   Item (8, "site.html", Stock.Sheet_Code, "HTML", 16#FF7638#);
   Item (9, "ui.css", Stock.Sheet_Code, "CSS", 16#339FF5#);
   Item (10, "app.ccl", Stock.Sheet_Code, "CCL", 16#9B69F5#);
   Item (11, "main.adb", Stock.Sheet_Code, "ADB", 16#287BE5#);
   Item (12, "lib.ads", Stock.Sheet_Code, "ADS", 16#287BE5#);
   Item (13, "run.py", Stock.Sheet_Code, "PY", 16#408BCD#);
   Item (14, "build.sh", Stock.Sheet_Term, "SH", 16#348580#);
   Item (15, "lake.jpeg", Stock.Sheet_Photo, "JPEG", 16#EF5A9D#);
   Item (16, "lake.png", Stock.Sheet_Photo, "PNG", 16#139DD4#);
   Item (17, "loop.gif", Stock.Sheet_Photo, "GIF", 16#9866DF#);
   Item (18, "mark.svg", Stock.Sheet_Path, "SVG", 16#E69B20#);
   Item (19, "logo.cvif", Stock.Sheet_Path, "CVIF", 16#20BAAC#);
   Item (20, "beat.mp3", Stock.Sheet_Audio, "MP3", 16#EE5D87#);
   Item (21, "reel.mp4", Stock.Sheet_Play, "MP4", 16#9962DD#);
   Item (22, "disk.zip", Stock.Sheet_Zip, "ZIP", 16#DD861C#);
   Item (23, "src.tar", Stock.Sheet_Zip, "TAR", 16#A5724B#);
   Item (24, "core.o", Stock.Sheet_Term, "O", 16#657785#);
   for P of Pixels loop
      RGB (Pos) := Stream_Element (Shift_Right (P, 16) and 255);
      RGB (Pos+1) := Stream_Element (Shift_Right (P, 8) and 255);
      RGB (Pos+2) := Stream_Element (P and 255);
      Pos := Pos+3;
   end loop;
   IO.Create (F, IO.Out_File, Ada.Command_Line.Argument (1));
   String'Write (IO.Stream (F), "P6" & ASCII.LF & Width'Image & Height'Image & ASCII.LF & "255" & ASCII.LF);
   IO.Write (F, RGB);
   IO.Close (F);
end File_Preview;
