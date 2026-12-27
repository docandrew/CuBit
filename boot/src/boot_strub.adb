------------------------------------------------------------------------------
--  CuBit UEFI Bootloader
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with System.Storage_Elements; use System.Storage_Elements;

package body Boot_Strub with SPARK_Mode => Off is

   function Stack_Mark return Unsigned_64 is
      Anchor : aliased Unsigned_8 := 0;
   begin
      return Unsigned_64 (To_Integer (Anchor'Address));
   end Stack_Mark;

   procedure Strub_Enter (Watermark : access Unsigned_64) is
   begin
      Watermark.all := Stack_Mark;
   end Strub_Enter;

   procedure Strub_Update (Watermark : access Unsigned_64) is
      SP : constant Unsigned_64 := Stack_Mark;
   begin
      if SP < Watermark.all then
         Watermark.all := SP;
      end if;
   end Strub_Update;

   procedure Strub_Leave (Watermark : access Unsigned_64) is
      Low  : constant Unsigned_64 := Watermark.all;
      High : constant Unsigned_64 := Stack_Mark;
      Ptr  : Unsigned_64 := Low;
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
   end Strub_Leave;

end Boot_Strub;
