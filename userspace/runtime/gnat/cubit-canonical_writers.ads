------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Writing a typed CCL value's canonical source without the CCL runtime.
--
--  @description
--  The exact inverse of CuBit.Canonical_Readers: generated Process_Result
--  bindings use these writers to encode Ada values into canonical CCL source
--  (records with every field named in declaration order, enums as
--  Type.Member, variants as Type.Member or (Type.Member payload), strings
--  quoted with \", \\, \n and \r escaped, decimal integers without leading
--  space, and true/false). No heap or secondary stack is used.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;
with CuBit.Canonical_Readers;

package CuBit.Canonical_Writers with SPARK_Mode, Pure is
   use type Interfaces.Integer_64;

   --  Fits comfortably inside one 4096-byte result page with its 48-byte header.
   Maximum_Canonical : constant := 3_968;
   subtype Canonical_Length is Natural range 0 .. Maximum_Canonical;

   --  Convenience constructor for CuBit.Canonical_Readers.Text from a String.
   --  Truncates only if Source exceeds Canonical_Readers.Maximum_Canonical.
   function To_Text (Source : String) return CuBit.Canonical_Readers.Text;

   procedure Put_Literal
     (Target : in out String; Length : in out Natural; OK : in out Boolean; Literal : String)
   with Always_Terminates,
        Pre  => Target'First = 1 and then Length <= Target'Length,
        Post => Length <= Target'Length and then Length >= Length'Old
                and then (if not OK'Old then not OK and then Length = Length'Old);

   procedure Put_Integer
     (Target : in out String; Length : in out Natural; OK : in out Boolean;
      Value  : Interfaces.Integer_64)
   with Always_Terminates,
        Pre  => Target'First = 1 and then Length <= Target'Length,
        Post => Length <= Target'Length and then Length >= Length'Old
                and then (if not OK'Old then not OK and then Length = Length'Old);

   procedure Put_Boolean
     (Target : in out String; Length : in out Natural; OK : in out Boolean;
      Value  : Boolean)
   with Always_Terminates,
        Pre  => Target'First = 1 and then Length <= Target'Length,
        Post => Length <= Target'Length and then Length >= Length'Old
                and then (if not OK'Old then not OK and then Length = Length'Old);

   procedure Put_Text
     (Target : in out String; Length : in out Natural; OK : in out Boolean;
      Item   : CuBit.Canonical_Readers.Text)
   with Always_Terminates,
        Pre  => Target'First = 1 and then Length <= Target'Length,
        Post => Length <= Target'Length and then Length >= Length'Old
                and then (if not OK'Old then not OK and then Length = Length'Old);

end CuBit.Canonical_Writers;
