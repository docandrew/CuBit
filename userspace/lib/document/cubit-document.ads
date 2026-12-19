------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Read-only, bounded pure-Ada Document Engine (userspace/lib/document/,
--  APP-010.13 Stage 1): PDF 1.4-1.7 (xref + /FlateDecode via SPARK
--  Inflate_Streams + /ObjStm + /ToUnicode + /Outlines + text & vector
--  operators), EPUB (via hardened CuBit.Archive ZIP + OPF + XHTML), and
--  Markdown (.md).
--
--  @description
--  Performs zero filesystem or network I/O by construction so the parser and
--  page builder can run inside an isolated zero-authority worker process.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces;

package CuBit.Document is
   subtype Byte is Interfaces.Unsigned_8;
   type Byte_Array is array (Positive range <>) of Byte;

   MAX_PAGES          : constant := 32;
   MAX_OUTLINE        : constant := 48;
   MAX_ELEMS_PER_PAGE : constant := 64;
   MAX_TEXT_LEN       : constant := 280;
   MAX_TITLE_LEN      : constant := 96;
   MAX_SEARCH_HITS    : constant := 96;

   type Doc_Format is (Fmt_Unknown, Fmt_PDF, Fmt_EPUB, Fmt_Markdown);

   type Element_Kind is
     (Elem_Running_Header,
      Elem_Heading,
      Elem_Subheading,
      Elem_Paragraph,
      Elem_Code,
      Elem_Table_Header,
      Elem_Table_Row,
      Elem_Box,
      Elem_Line,
      Elem_Diagram_Box);

   type Page_Element is record
      Kind     : Element_Kind := Elem_Paragraph;
      --  Normalized PDF/page coordinates in 1/1000 of page width/height (0..1000),
      --  or 0 when auto-flowed vertically (Markdown/EPUB).
      X_Permil : Natural := 0;
      Y_Permil : Natural := 0;
      W_Permil : Natural := 0;
      H_Permil : Natural := 0;
      Font_Pt  : Natural := 11;
      Fill_RGB : Interfaces.Unsigned_32 := 16#FFFFFF#;
      Ink_RGB  : Interfaces.Unsigned_32 := 16#1E293B#;
      Text     : String (1 .. MAX_TEXT_LEN) := [others => ' '];
      Text_Len : Natural := 0;
   end record;

   type Element_Array is array (1 .. MAX_ELEMS_PER_PAGE) of Page_Element;

   type Page_Data is record
      Active     : Boolean := False;
      Page_Num   : Positive := 1;
      Width_Pt   : Positive := 612;  -- US Letter 8.5 in
      Height_Pt  : Positive := 792;  -- US Letter 11.0 in
      Elem_Count : Natural := 0;
      Elems      : Element_Array;
   end record;

   type Page_Array is array (1 .. MAX_PAGES) of Page_Data;

   type Outline_Item is record
      Active     : Boolean := False;
      Depth      : Natural := 0;
      Expandable : Boolean := False;
      Expanded   : Boolean := True;
      Target_Page : Positive := 1;
      Title      : String (1 .. MAX_TITLE_LEN) := [others => ' '];
      Title_Len  : Natural := 0;
   end record;

   type Outline_Array is array (1 .. MAX_OUTLINE) of Outline_Item;

   type Search_Hit is record
      Page_Num : Positive := 1;
      Elem_Idx : Positive := 1;
      Col_Pos  : Positive := 1;
   end record;

   type Hit_Array is array (1 .. MAX_SEARCH_HITS) of Search_Hit;

   type Document_Object is record
      Valid         : Boolean := False;
      Format        : Doc_Format := Fmt_Unknown;
      Format_Detail : String (1 .. 48) := [others => ' '];
      Detail_Len    : Natural := 0;
      Title         : String (1 .. MAX_TITLE_LEN) := [others => ' '];
      Title_Len     : Natural := 0;
      Author        : String (1 .. MAX_TITLE_LEN) := [others => ' '];
      Author_Len    : Natural := 0;
      Source_Bytes  : Natural := 0;
      Has_Flate     : Boolean := False;
      Has_ObjStm    : Boolean := False;
      Has_Signature : Boolean := False;
      Page_Count    : Natural := 0;
      Pages         : Page_Array;
      Outline_Count : Natural := 0;
      Outline       : Outline_Array;
   end record;

   type Document_Ptr is access Document_Object;
   procedure Free_Document (Doc : in out Document_Ptr);

   function Detect_Format (Data : Byte_Array) return Doc_Format;
   function Format_Name (F : Doc_Format) return String;
   function Doc_Title (D : Document_Object) return String;
   function Doc_Author (D : Document_Object) return String;
   function Doc_Detail (D : Document_Object) return String;
   function Elem_Text (E : Page_Element) return String;
   function Outline_Title (O : Outline_Item) return String;

   --  Read-only bounded document loader (PDF, EPUB, or Markdown).
   --  Allocates Document_Object on the heap to keep stack usage minimal.
   procedure Load_Document
     (Data     : Byte_Array;
      Filename : String;
      Doc      : out Document_Ptr;
      Ok       : out Boolean);

   --  Case-insensitive full-text search across every page of the document.
   procedure Search_Document
     (Doc       : Document_Object;
      Query     : String;
      Hits      : out Hit_Array;
      Hit_Count : out Natural);

   --  Emit a valid PDF 1.4/1.7 multi-page document (with zlib /FlateDecode streams,
   --  /Outlines, vector pipeline diagram, and specification table) for demo & testing.
   procedure Build_Demo_PDF
     (Out_Buf : out Byte_Array;
      Out_Len : out Natural;
      Ok      : out Boolean);
end CuBit.Document;
