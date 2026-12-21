------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Compiler-proof userspace zeroization primitive (SEC-028.2 / SEC-029.5).
--
--  @description
--  Zeroes sensitive buffers (cryptographic keys, passphrases, plaintext
--  secrets, loaned IPC pages) using No_Inline subprograms with Volatile
--  byte-wise stores and Inspection_Point barriers so GCC -O2 dead-store
--  elimination cannot omit the wipe.
------------------------------------------------------------------------------
with Interfaces;
with System;

package CuBit.Secure_Zero with
   SPARK_Mode => On,
   Pure
is
   use type Interfaces.Unsigned_8;

   type Byte_Array is array (Natural range <>) of Interfaces.Unsigned_8;

   --  Compiler-proof wipe of an Unsigned_8 byte array.
   procedure Wipe_Bytes (Buffer : out Byte_Array)
   with
      Global => null,
      No_Inline,
      Post   => (for all I in Buffer'Range => Buffer (I) = 0);

   --  Compiler-proof wipe of a character string (fills with ASCII.NUL).
   procedure Wipe_String (Text : out String)
   with
      Global => null,
      No_Inline,
      Post   => (for all I in Text'Range => Text (I) = ASCII.NUL);

   --  Compiler-proof wipe of an arbitrary raw memory span (e.g., mapped
   --  IPC loan page or foreign byte-sequence overlay).
   procedure Wipe_Span
     (Base   : System.Address;
      Length : Natural)
   with
      Global => null,
      No_Inline;

end CuBit.Secure_Zero;
