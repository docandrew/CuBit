------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Compiler-proof userspace zeroization implementation (SEC-028.2 / SEC-029.5).
------------------------------------------------------------------------------
package body CuBit.Secure_Zero with
   SPARK_Mode => Off
is
   type Volatile_Byte is mod 2 ** 8 with Volatile, Size => 8;

   procedure Wipe_Span
     (Base   : System.Address;
      Length : Natural)
   is
      use type System.Address;
   begin
      if Length = 0 or else Base = System.Null_Address then
         return;
      end if;

      declare
         type Volatile_Array is array (0 .. Length - 1) of Volatile_Byte;
         Target : Volatile_Array with Import, Address => Base;
      begin
         for I in Target'Range loop
            Target (I) := 0;
         end loop;
         pragma Inspection_Point (Target);
      end;
   end Wipe_Span;

   procedure Wipe_Bytes (Buffer : out Byte_Array) is
   begin
      if Buffer'Length = 0 then
         return;
      end if;

      declare
         type Volatile_Array is array (Buffer'Range) of Volatile_Byte;
         Target : Volatile_Array with Import, Address => Buffer'Address;
      begin
         for I in Target'Range loop
            Target (I) := 0;
         end loop;
         pragma Inspection_Point (Buffer);
      end;
   end Wipe_Bytes;

   procedure Wipe_String (Text : out String) is
   begin
      if Text'Length = 0 then
         return;
      end if;

      declare
         type Volatile_Array is array (Text'Range) of Volatile_Byte;
         Target : Volatile_Array with Import, Address => Text'Address;
      begin
         for I in Target'Range loop
            Target (I) := 0;
         end loop;
         pragma Inspection_Point (Text);
      end;
   end Wipe_String;

end CuBit.Secure_Zero;
