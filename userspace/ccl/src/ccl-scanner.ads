------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--
--  @summary
--  Pure, zero-heap, SPARK-proved S-expression / CCL scanner over plain String.
--
--  @description
--  Shared low-level tokenizing and balanced-form scanning primitives used by
--  CCL.Declarations, userspace provisioning codecs (Disk_Policy,
--  Provisioning_Codec), and the freestanding UEFI bootloader (Boot_Config,
--  Boot_State). Depends only on Interfaces and CCL; pulls in no CCL evaluator,
--  VM, or allocator.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package CCL.Scanner with
   SPARK_Mode => On,
   Pure
is
   function Readable (Source : String) return Boolean is
     (Source'Last < Positive'Last);

   function In_Source (Source : String; Pos : Positive) return Boolean is
     (Readable (Source) and then Pos in Source'First .. Source'Last + 1);

   function Is_Space (C : Character) return Boolean is
     (C in ' ' | ASCII.HT | ASCII.CR | ASCII.LF);

   --  Printable ASCII atom characters for unquoted CCL identifiers and numbers.
   function Is_Atom_Char (C : Character) return Boolean is
     (C in '!' .. '~'
      and then C not in '(' | ')' | '"' | '#');

   --  Pure lookahead: index of the next non-whitespace, non-comment character
   --  (or Source'Last + 1 when only whitespace/comments remain).
   function Next_Token_Pos (Source : String; Pos : Positive) return Positive
   with Pre  => In_Source (Source, Pos),
        Post => Next_Token_Pos'Result in Pos .. Source'Last + 1;

   --  Advance Pos past whitespace and '#' line comments.
   procedure Skip_Whitespace (Source : String; Pos : in out Positive)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1;

   --  Skip whitespace/comments and consume Ch if present.
   procedure Expect_Char
     (Source : String;
      Pos    : in out Positive;
      Ch     : Character;
      OK     : out Boolean)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1
                and then (if OK then Pos > Pos'Old);

   --  Skip whitespace/comments and scan a declaration symbol (stops before
   --  whitespace, '(', ')', or '#'). Matches CCL.Declarations.Read_Symbol.
   procedure Read_Symbol_Span
     (Source : String;
      Pos    : in out Positive;
      First  : out Positive;
      Last   : out Natural;
      OK     : out Boolean)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1
                and then (if OK then
                            First in Source'First .. Source'Last
                            and then Last in First .. Source'Last
                            and then Pos = Last + 1
                            and then Pos > Pos'Old);

   --  Skip whitespace/comments and scan an unquoted printable ASCII atom
   --  (stops before whitespace, '(', ')', '"', or '#').
   procedure Read_Atom
     (Source : String;
      Pos    : in out Positive;
      First  : out Positive;
      Last   : out Natural;
      OK     : out Boolean)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1
                and then (if OK then
                            First in Source'First .. Source'Last
                            and then Last in First .. Source'Last
                            and then Pos = Last + 1
                            and then Pos > Pos'Old);

   --  Compare Source (First .. Last) against Target without secondary stack.
   function Span_Equals
     (Source : String;
      First  : Positive;
      Last   : Natural;
      Target : String) return Boolean
   with Pre => First >= Source'First
               and then Last >= First
               and then Last <= Source'Last;

   --  Read an unsigned decimal integer (Unsigned_64) atom with overflow check.
   procedure Read_U64
     (Source : String;
      Pos    : in out Positive;
      Value  : out Interfaces.Unsigned_64;
      OK     : out Boolean)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1
                and then (if OK then Pos > Pos'Old);

   --  Read an unsigned decimal integer (Unsigned_32) atom with overflow check.
   procedure Read_U32
     (Source : String;
      Pos    : in out Positive;
      Value  : out Interfaces.Unsigned_32;
      OK     : out Boolean)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1
                and then (if OK then Pos > Pos'Old);

   --  Read a lowercase boolean atom ("true" or "false").
   procedure Read_Bool
     (Source : String;
      Pos    : in out Positive;
      Value  : out Boolean;
      OK     : out Boolean)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1
                and then (if OK then Pos > Pos'Old);

   --  Skip whitespace/comments and scan one balanced S-expression span,
   --  respecting '"' string literals, '\' escapes, '#' comments, and
   --  Max_Nesting parenthesized depth.
   procedure Scan_Expression
     (Source      : String;
      Pos         : in out Positive;
      Max_Nesting : Positive;
      First       : out Positive;
      Last        : out Natural;
      Too_Deep    : out Boolean;
      Found       : out Boolean)
   with Always_Terminates,
        Pre  => In_Source (Source, Pos),
        Post => Pos in Pos'Old .. Source'Last + 1
                and then (if Found then
                            not Too_Deep
                            and then First in Source'First .. Source'Last
                            and then Last in First .. Source'Last
                            and then Pos = Last + 1);

end CCL.Scanner;
