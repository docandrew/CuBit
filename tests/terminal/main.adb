------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Correctness suite + vtebench-style throughput benchmark for the SPARK
--  aerospace jump-forward-table + AVX2 VT100/xterm terminal engine.
------------------------------------------------------------------------------
pragma Ada_2022;
with Ada.Real_Time; use Ada.Real_Time;
with Ada.Text_IO;
with Interfaces; use Interfaces;
with VT_Scanner; use VT_Scanner;
with VT_Screen; use VT_Screen;

procedure Main is
   ESC : constant Character := ASCII.ESC;
   BEL : constant Character := ASCII.BEL;

   function Scalar_Scan (Data : Byte_Array; From : Natural) return Natural is
      P : Natural := From;
   begin
      while P <= Data'Last and then Data (P) in 16#20# .. 16#7E# loop
         P := P + 1;
      end loop;
      return P - From;
   end Scalar_Scan;

   procedure Test_AVX2_Scanner is
      Buf : Byte_Array (0 .. 127);
   begin
      --  Test every byte value 0..255 placed at every offset 0..70,
      --  comparing AVX2 scanner against scalar reference.
      for Bad_Val in Unsigned_8 loop
         if Bad_Val not in 16#20# .. 16#7E# then
            for Pos in 0 .. 70 loop
               Buf := [others => Character'Pos ('A')];
               Buf (Pos) := Bad_Val;
               for Start_Off in 0 .. 33 loop
                  if Start_Off <= Pos then
                     pragma Assert
                       (Scan_Printable_ASCII (Buf, Start_Off) = Scalar_Scan (Buf, Start_Off));
                  end if;
               end loop;
            end loop;
         end if;
      end loop;
      --  All printable buffer
      Buf := [others => Character'Pos ('~')];
      pragma Assert (Scan_Printable_ASCII (Buf, 0) = 128);
      pragma Assert (Scan_Printable_ASCII (Buf, 17) = 111);
      Ada.Text_IO.Put_Line ("VT_Scanner AVX2 vs scalar reference (all bytes x alignments): PASS");
   end Test_AVX2_Scanner;

   procedure Test_Screen_Core is
      S   : Screen;
      Tok : Extracted_Token;
   begin
      Initialize (S, Cols => 80, Rows => 24);

      --  Basic text + truecolor SGR + 256-color SGR
      Write_String (S, ESC & "[1;38;2;255;128;64;48;5;21mHello CuBit!" & ESC & "[0m");
      pragma Assert (Cell_At (S, 0, 0).Codepoint = Character'Pos ('H'));
      pragma Assert (Cell_At (S, 0, 0).FG = True_Color (255, 128, 64));
      pragma Assert (Cell_At (S, 0, 0).BG = Indexed_Color (21));
      pragma Assert ((Cell_At (S, 0, 0).Flags and Flag_Bold) /= 0);
      pragma Assert (S.Cursor_Col = 12);

      --  OSC 0 title, OSC 7 CWD with %20 percent-decoding, OSC 133 exit code
      Write_String (S, ESC & "]2;devbox: cubit" & BEL);
      pragma Assert (Current_Title (S) = "devbox: cubit");

      Write_String (S, ESC & "]7;file://devbox/home/doc/my%20repo/cubit" & ESC & "\");
      pragma Assert (Current_CWD (S) = "/home/doc/my repo/cubit");

      Write_String (S, ESC & "]133;D;42" & BEL);
      pragma Assert (S.Last_Exit_Code = 42);

      --  OSC 8 hyperlink + Extract_Token_At
      Write_String (S, ASCII.CR & ASCII.LF & "See ");
      Write_String (S, ESC & "]8;;file://devbox/home/doc/cubit/README.md" & BEL & "README.md" & ESC & "]8;;" & BEL);
      Write_String (S, " or src/main.adb:42:10 error");
      Extract_Token_At (S, 1, 6, Tok);
      pragma Assert (Tok.Is_OSC8_URI);
      pragma Assert (Tok.Text (1 .. Tok.Len) = "file://devbox/home/doc/cubit/README.md");

      Extract_Token_At (S, 1, 22, Tok);
      pragma Assert (not Tok.Is_OSC8_URI);
      pragma Assert (Tok.Text (1 .. Tok.Len) = "src/main.adb");
      pragma Assert (Tok.Line_No = 42 and then Tok.Col_No = 10);

      --  UTF-8 split across Write calls + invalid sequence -> U+FFFD
      declare
         Part1 : constant Byte_Array := [16#E2#, 16#9C#];     --  first 2 bytes of U+2713 CHECK MARK
         Part2 : constant Byte_Array := [16#93#, 16#FF#];     --  final byte + invalid 0xFF
      begin
         Write_String (S, ESC & "[3;1H");
         Write (S, Part1);
         Write (S, Part2);
         pragma Assert (Cell_At (S, 2, 0).Codepoint = 16#2713#);
         pragma Assert (Cell_At (S, 2, 1).Codepoint = 16#FFFD#);
      end;

      --  Alt screen save/restore (?1049h / ?1049l)
      Write_String (S, ESC & "[?1049hALT_CONTENT");
      pragma Assert (S.In_Alt_Screen);
      pragma Assert (Cell_At (S, 0, 0).Codepoint = Character'Pos ('A'));
      Write_String (S, ESC & "[?1049l");
      pragma Assert (not S.In_Alt_Screen);
      pragma Assert (Cell_At (S, 0, 0).Codepoint = Character'Pos ('H'));

      --  O(1) Scrollback ring wrap
      Write_String (S, ESC & "[24;1H");
      for K in 1 .. 100 loop
         Write_String (S, ASCII.LF & "line");
      end loop;
      pragma Assert (S.Scrollback_Used >= 100);
      Scroll_View (S, 50);
      pragma Assert (S.View_Offset = 50);
      Snap_To_Bottom (S);
      pragma Assert (S.View_Offset = 0);

      Ada.Text_IO.Put_Line ("VT_Screen core (SGR, truecolor, OSC 7/8/133, UTF-8, alt-screen, scrollback, path:line:col): PASS");
   end Test_Screen_Core;

   procedure Run_Bench (Name : String; Payload : Byte_Array; Repeats : Positive) is
      S       : Screen;
      T0, T1  : Time;
      Elapsed : Duration;
      Total_B : constant Long_Float := Long_Float (Payload'Length) * Long_Float (Repeats);
      MiB_S   : Long_Float;
   begin
      Initialize (S, Cols => 120, Rows => 40);
      T0 := Clock;
      for R in 1 .. Repeats loop
         pragma Unreferenced (R);
         Write (S, Payload);
      end loop;
      T1 := Clock;
      Elapsed := To_Duration (T1 - T0);
      MiB_S := (Total_B / (1024.0 * 1024.0)) / Long_Float (Elapsed);
      Ada.Text_IO.Put_Line
        ("BENCH " & Name & ":" & Integer'Image (Integer (MiB_S)) & " MiB/s" &
         " (" & Integer'Image (Integer (Total_B / (1024.0 * 1024.0))) & " MiB in" &
         Integer'Image (Integer (Long_Float (Elapsed) * 1000.0)) & " ms)");
   end Run_Bench;

   procedure Run_Benchmarks is
      --  1. Dense printable ASCII (simulates cat / large logs / compiler output)
      Dense_Chunk : Byte_Array (0 .. 65_535);
      --  2. SGR-heavy syntax-highlighted lines (simulates git diff / rg --color)
      SGR_Line    : constant String :=
        ESC & "[32m+    procedure Fast_Dispatch " & ESC & "[1;34m(Row : Natural; " &
        ESC & "[38;2;220;180;90mCol : Natural)" & ESC & "[0m -- comment line here" & ASCII.CR & ASCII.LF;
      SGR_Chunk   : Byte_Array (0 .. 65_535);
      --  3. Heavy scrolling (short lines -> triggers O(1) ring scroll constantly)
      Scroll_Chunk : Byte_Array (0 .. 65_535);
      Pos         : Natural := 0;
   begin
      for I in Dense_Chunk'Range loop
         if (I mod 119) = 118 then
            Dense_Chunk (I) := 10;
         else
            Dense_Chunk (I) := Unsigned_8 (32 + (I mod 95));
         end if;
      end loop;

      while Pos + SGR_Line'Length <= SGR_Chunk'Length loop
         for K in SGR_Line'Range loop
            SGR_Chunk (Pos + K - SGR_Line'First) := Unsigned_8 (Character'Pos (SGR_Line (K)));
         end loop;
         Pos := Pos + SGR_Line'Length;
      end loop;
      for K in Pos .. SGR_Chunk'Last loop
         SGR_Chunk (K) := 32;
      end loop;

      for I in Scroll_Chunk'Range loop
         if (I mod 32) = 31 then
            Scroll_Chunk (I) := 10;
         elsif (I mod 32) = 30 then
            Scroll_Chunk (I) := 13;
         else
            Scroll_Chunk (I) := Unsigned_8 (Character'Pos ('a') + (I mod 26));
         end if;
      end loop;

      Run_Bench ("dense_ascii (AVX2 bulk-blast)  ", Dense_Chunk, 1024);   --  64 MiB
      Run_Bench ("sgr_heavy (jump-table + truecol)", SGR_Chunk, 512);      --  32 MiB
      Run_Bench ("scrolling (O(1) ring wrap)     ", Scroll_Chunk, 512);    --  32 MiB
   end Run_Benchmarks;

begin
   Test_AVX2_Scanner;
   Test_Screen_Core;
   Run_Benchmarks;
end Main;
