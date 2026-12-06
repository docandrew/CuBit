------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
------------------------------------------------------------------------------
pragma Ada_2022;

package body Desktop_Load_Bars with SPARK_Mode is

   function Used_Percent (Total, Free : Unsigned_64) return Percent is
      Used : Unsigned_64;
   begin
      if Total = 0 or else Free > Total then
         return 0;
      end if;
      Used := Total - Free;
      --  Used * 100 / Total without overflow: scale the divisor instead
      --  when Used is large.
      if Total <= Unsigned_64'Last / 100 then
         return Percent (Unsigned_64'Min (100, Used * 100 / Total));
      else
         --  Total is at least 100 here: whole hundredths of it.
         return Percent (Unsigned_64'Min (100, Used / (Total / 100)));
      end if;
   end Used_Percent;

   function Filled (Height : Natural; Used : Percent) return Natural is
      F : constant Natural := Height * Used / 100;
   begin
      if Used > 0 and then Height > 0 and then F = 0 then
         return 1;
      end if;
      return F;
   end Filled;

   function CPU_Grid (Processors : Grid_CPU_Count) return Grid_Spec is
      Rows      : Positive range 1 .. 4;
      Columns   : Positive range 1 .. 16;
      Cell_Size : Positive range 2 .. 10;
      Gap       : Natural range 0 .. 2;
   begin
      if Processors = 1 then
         Rows := 1;
         Columns := 1;
         Cell_Size := 10;
         Gap := 0;
      elsif Processors = 2 then
         Rows := 1;
         Columns := 2;
         Cell_Size := 7;
         Gap := 2;
      elsif Processors <= 8 then
         Rows := 2;
         Columns := (Processors + 1) / 2;
         Cell_Size := 6;
         Gap := 2;
      elsif Processors <= 16 then
         Rows := 4;
         Columns := (Processors + 3) / 4;
         Cell_Size := 3;
         Gap := 1;
      else
         Rows := 4;
         Columns := (Processors + 3) / 4;
         Cell_Size := 2;
         Gap := 1;
      end if;
      return
        (Rows      => Rows,
         Columns   => Columns,
         Cell_Size => Cell_Size,
         Gap       => Gap,
         Width     => Columns * Cell_Size + (Columns - 1) * Gap,
         Height    => Rows * Cell_Size + (Rows - 1) * Gap);
   end CPU_Grid;
end Desktop_Load_Bars;
