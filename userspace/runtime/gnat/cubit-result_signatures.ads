------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  A program's typed result signature: its .cubit.result descriptor.
--
--  @description
--  A program that declares a typed process result in its manifest
--  (result => (Result_Signature.Declared "My_Result")) carries its canonical
--  signature: the CCL type declarations of its result type and every type it
--  reaches, in dependency order, the root last. Its identity is the SHA-256
--  of that canonical text.
--
--  The descriptor, little-endian (same layout as CuBit.Parameter_Signatures
--  with distinct magic "RSLT" so ELF section lookup distinguishes the two):
--
--     0  4   magic "RSLT"
--     4  u16 format version (Format_Version)
--     6  u16 signature bytes S, 1 .. Maximum_Signature_Bytes
--     8  32  identity: the SHA-256 of the signature text
--    40  u8  root name bytes R, 1 .. Maximum_Root_Bytes
--    41  R   the result type's name (Ada identifier)
--    41+R S  the signature text, printable ASCII
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Result_Signatures with Pure, SPARK_Mode is

   Format_Version          : constant := 1;
   Identity_Bytes          : constant := 32;
   Maximum_Root_Bytes      : constant := 32;
   Maximum_Signature_Bytes : constant := 2048;

   --  "RSLT".
   Magic_Bytes : constant := 4;
   Magic_0 : constant Unsigned_8 := Character'Pos ('R');
   Magic_1 : constant Unsigned_8 := Character'Pos ('S');
   Magic_2 : constant Unsigned_8 := Character'Pos ('L');
   Magic_3 : constant Unsigned_8 := Character'Pos ('T');

   --  Field offsets, in bytes from the start.
   Version_Offset          : constant := 4;
   Signature_Length_Offset : constant := 6;
   Identity_Offset         : constant := 8;
   Root_Length_Offset      : constant := Identity_Offset + Identity_Bytes;
   Header_Bytes            : constant := Root_Length_Offset + 1;
   Field_16_Bytes          : constant := 2;
   Byte_Bits               : constant := 8;

   Maximum_Descriptor_Bytes : constant :=
     Header_Bytes + Maximum_Root_Bytes + Maximum_Signature_Bytes;

   subtype Descriptor_Length is Natural range 0 .. Maximum_Descriptor_Bytes;
   subtype Descriptor_Index is Positive range 1 .. Maximum_Descriptor_Bytes;
   type Bytes is array (Descriptor_Index range <>) of Unsigned_8;

   subtype Identity_Index is Positive range 1 .. Identity_Bytes;
   type Identity is array (Identity_Index) of Unsigned_8;

   subtype Root_Length is Positive range 1 .. Maximum_Root_Bytes;
   subtype Signature_Length is Positive range 1 .. Maximum_Signature_Bytes;

   function Letter (Item : Unsigned_8) return Boolean is
     (Item in Character'Pos ('A') .. Character'Pos ('Z')
           | Character'Pos ('a') .. Character'Pos ('z'));
   function Identifier_Character (Item : Unsigned_8) return Boolean is
     (Letter (Item) or else Item in Character'Pos ('0') .. Character'Pos ('9')
      or else Item = Character'Pos ('_'));
   function Printable (Item : Unsigned_8) return Boolean is
     (Item in Character'Pos (' ') .. Character'Pos ('~'));

   function Field_16 (Item : Bytes; Offset : Natural) return Unsigned_16 is
     (Unsigned_16 (Item (Offset + 1)) or
      Shift_Left (Unsigned_16 (Item (Offset + 2)), Byte_Bits))
   with Pre => Item'First = 1 and then Item'Length >= Field_16_Bytes
               and then Offset <= Item'Length - Field_16_Bytes;

   function Header_Valid (Item : Bytes) return Boolean is
     (Item'Length >= Header_Bytes
      and then Item (1) = Magic_0 and then Item (2) = Magic_1
      and then Item (3) = Magic_2 and then Item (4) = Magic_3
      and then Field_16 (Item, Version_Offset) = Format_Version)
   with Pre => Item'First = 1;

   function Declared_Root (Item : Bytes) return Natural is
     (Natural (Item (Root_Length_Offset + 1)))
   with Pre => Item'First = 1 and then Item'Length >= Header_Bytes;

   function Declared_Signature (Item : Bytes) return Natural is
     (Natural (Field_16 (Item, Signature_Length_Offset)))
   with Pre => Item'First = 1 and then Item'Length >= Header_Bytes;

   function Lengths_Valid (Item : Bytes) return Boolean is
     (Declared_Root (Item) in Root_Length
      and then Declared_Signature (Item) in Signature_Length
      and then Item'Length = Header_Bytes + Declared_Root (Item) + Declared_Signature (Item))
   with Pre => Item'First = 1 and then Item'Length >= Header_Bytes;

   function Identifier_Valid (Item : Bytes; First, Last : Positive) return Boolean is
     (Letter (Item (First))
      and then (for all K in First .. Last => Identifier_Character (Item (K)))
      and then Item (Last) /= Character'Pos ('_')
      and then (for all K in First .. Last - 1 =>
                  not (Item (K) = Character'Pos ('_') and then Item (K + 1) = Character'Pos ('_'))))
   with Pre => First <= Last and then First in Item'Range and then Last in Item'Range;

   function Root_First (Item : Bytes) return Positive is (Header_Bytes + 1)
   with Pre => Item'First = 1;
   function Root_Last (Item : Bytes) return Positive is (Header_Bytes + Declared_Root (Item))
   with Pre => Item'First = 1 and then Item'Length >= Header_Bytes and then Lengths_Valid (Item);
   function Signature_First (Item : Bytes) return Positive is (Root_Last (Item) + 1)
   with Pre => Item'First = 1 and then Item'Length >= Header_Bytes and then Lengths_Valid (Item);

   function Well_Formed (Item : Bytes) return Boolean is
     (Item'First = 1
      and then Item'Length <= Maximum_Descriptor_Bytes
      and then Header_Valid (Item)
      and then Lengths_Valid (Item)
      and then Identifier_Valid (Item, Root_First (Item), Root_Last (Item))
      and then (for all K in Signature_First (Item) .. Item'Last => Printable (Item (K))));

   type Validation is
     (Valid, Wrong_Length, Wrong_Magic, Unknown_Format, Length_Mismatch,
      Invalid_Root, Invalid_Signature);

   function Validate (Item : Bytes) return Validation
   with Pre  => Item'First = 1,
        Post => (Validate'Result = Valid) = Well_Formed (Item);

   function Identity_Of (Item : Bytes) return Identity is
     ([for I in Identity_Index => Item (Identity_Offset + I)])
   with Pre => Well_Formed (Item);

   function Root_Of (Item : Bytes) return String
   with Pre  => Well_Formed (Item),
        Post => Root_Of'Result'First = 1 and then Root_Of'Result'Length = Declared_Root (Item);

   function Signature_Of (Item : Bytes) return String
   with Pre  => Well_Formed (Item),
        Post => Signature_Of'Result'First = 1
                and then Signature_Of'Result'Length = Declared_Signature (Item);

   procedure Encode
     (Root      : String;
      Signature : String;
      Digest    : Identity;
      Item      : out Bytes;
      Length    : out Descriptor_Length;
      Accepted  : out Boolean)
   with Pre  => Item'First = 1 and then Item'Length = Maximum_Descriptor_Bytes,
        Post => (if Accepted then Length >= Header_Bytes and then Well_Formed (Item (1 .. Length))
                 else Length = 0);

   ---------------------------------------------------------------------------
   --  OP_PROGRAM_SIGNATURES, procmgr's answer to "what typed parameters and
   --  typed result does this program declare?", for a program the requester
   --  may launch. The requester lends a writable grant holding:
   --    Name (Name_Bytes), then room for Parameter_Signatures.Maximum_Descriptor_Bytes
   --    + Result_Signatures.Maximum_Descriptor_Bytes.
   --    words (0) = 1 (memory handle slot), words (1) = Name_Bytes
   --  Reply OK: words (0) = parameter descriptor bytes (0 when none),
   --            words (1) = result descriptor bytes (0 when none);
   --            written sequentially right after Name.
   ---------------------------------------------------------------------------
   Signatures_Operation     : constant := 16#0122#;
   Signatures_Request_Words : constant := 2;

end CuBit.Result_Signatures;
