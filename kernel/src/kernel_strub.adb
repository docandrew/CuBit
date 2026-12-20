------------------------------------------------------------------------------
--  CuBit Kernel
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System;
with System.Machine_Code;
with System.Storage_Elements; use System.Storage_Elements;
with x86;

package body Kernel_Strub with SPARK_Mode => Off is

   function Current_SP return Unsigned_64 is
      SP : Unsigned_64 := 0;
   begin
      System.Machine_Code.Asm
        ("movq %%rsp, %0",
         Outputs  => Unsigned_64'Asm_Output ("=r", SP),
         Volatile => True);
      return SP;
   end Current_SP;

   procedure Strub_Enter (Watermark : access Unsigned_64) is
   begin
      Watermark.all := Current_SP;
   end Strub_Enter;

   procedure Strub_Update (Watermark : access Unsigned_64) is
      SP : constant Unsigned_64 := Current_SP;
   begin
      if SP < Watermark.all then
         Watermark.all := SP;
      end if;
   end Strub_Update;

   procedure Strub_Leave (Watermark : access Unsigned_64) is
      Saved : constant Unsigned_64 := x86.saveFlagsAndDisable;
      Low   : constant Unsigned_64 := Watermark.all;
      High  : constant Unsigned_64 := Current_SP;
      Ptr   : Unsigned_64 := Low;
   begin
      if Low /= 0 and then Low < High and then High - Low <= 65_536 then
         while Ptr < High loop
            declare
               B : Unsigned_8 with Import, Volatile,
                 Address => To_Address (Integer_Address (Ptr));
            begin
               B := 0;
            end;
            Ptr := Ptr + 1;
         end loop;
      end if;
      x86.restoreFlags (Saved);
   end Strub_Leave;

end Kernel_Strub;
