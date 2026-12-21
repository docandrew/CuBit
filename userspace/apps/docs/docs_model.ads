------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  State model for Document & PDF Viewer (docs.app, APP-010.13) over
--  CuBit.Document: page navigation, 3-slot neighbor cache, zoom, bookmarks,
--  outline/TOC navigation, and live full-text search.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Document;

package Docs_Model is
   MAX_BOOKMARKS : constant := 32;

   type Sidebar_Mode is (Side_Outline, Side_Bookmarks, Side_Info);
   type Zoom_Mode is (Zoom_Fit_Width, Zoom_Fit_Page, Zoom_100, Zoom_125, Zoom_150);

   type Bookmark_Entry is record
      Active   : Boolean := False;
      Page_Num : Positive := 1;
      Label    : String (1 .. 64) := [others => ' '];
      Len      : Natural := 0;
   end record;

   type Bookmark_Array is array (1 .. MAX_BOOKMARKS) of Bookmark_Entry;

   --  3-slot neighbor page prefetch state (Prev / Current / Next)
   type Prefetch_Window is record
      Prev_Ready : Boolean := False;
      Cur_Ready  : Boolean := False;
      Next_Ready : Boolean := False;
      Prev_Page  : Natural := 0;
      Cur_Page   : Natural := 0;
      Next_Page  : Natural := 0;
   end record;

   type Reader_State is record
      Doc            : CuBit.Document.Document_Ptr := null;
      Filename       : String (1 .. 96) := [others => ' '];
      Filename_Len   : Natural := 0;

      Current_Page   : Positive := 1;
      Zoom           : Zoom_Mode := Zoom_Fit_Width;
      Sidebar_Open   : Boolean := True;
      Sidebar_Tab    : Sidebar_Mode := Side_Outline;
      Selected_Outl  : Positive := 1;

      Bookmarks      : Bookmark_Array;
      Bookmark_Count : Natural := 0;

      Search_Query   : String (1 .. 64) := [others => ' '];
      Search_Len     : Natural := 0;
      Hits           : CuBit.Document.Hit_Array;
      Hit_Count      : Natural := 0;
      Current_Hit    : Natural := 0;

      Prefetch       : Prefetch_Window;
      Demo_Index     : Natural := 0;
      Status_Text    : String (1 .. 140) := [others => ' '];
      Status_Len     : Natural := 0;
      Parse_Error    : Boolean := False;
      Error_Text     : String (1 .. 128) := [others => ' '];
      Error_Len      : Natural := 0;
   end record;

   procedure Initialize (M : in out Reader_State; Seed_Demo : Boolean := True);

   procedure Load_Bytes
     (M        : in out Reader_State;
      Filename : String;
      Data     : CuBit.Document.Byte_Array;
      Ok       : out Boolean);

   procedure Load_Demo_Doc (M : in out Reader_State; Slot : Natural);

   procedure Goto_Page (M : in out Reader_State; Page : Positive);
   procedure Next_Page (M : in out Reader_State);
   procedure Prev_Page (M : in out Reader_State);
   procedure Step_Zoom (M : in out Reader_State; Delta_Step : Integer);
   procedure Set_Zoom (M : in out Reader_State; Z : Zoom_Mode);

   procedure Set_Search (M : in out Reader_State; Query : String);
   procedure Next_Hit (M : in out Reader_State);
   procedure Prev_Hit (M : in out Reader_State);

   procedure Toggle_Bookmark (M : in out Reader_State);
   function Is_Page_Bookmarked (M : Reader_State; Page : Positive) return Boolean;
   function Current_Section_Title (M : Reader_State) return String;

   function Filename_Str (M : Reader_State) return String;
   function Search_Str (M : Reader_State) return String;
   function Status_Str (M : Reader_State) return String;
   procedure Set_Status (M : in out Reader_State; Msg : String);
   function Error_Str (M : Reader_State) return String;
   procedure Set_Error (M : in out Reader_State; Msg : String);
   procedure Clear_Error (M : in out Reader_State);
   function Current_Page_Text (M : Reader_State) return String;
   function Zoom_Pct (Z : Zoom_Mode) return Positive;
   function Zoom_Label (Z : Zoom_Mode) return String;
   function Format_Size (Bytes : Natural) return String;
   function Bookmark_Label (B : Bookmark_Entry) return String;
end Docs_Model;
