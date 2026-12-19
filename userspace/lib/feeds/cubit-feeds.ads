------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Pure-Ada RSS 2.0 / Atom 1.0 / Podcast XML & OPML 2.0 parser, OS outlet
--  aggregator (Mail / Signal / Notes / Weather), private on-device Interest
--  Engine, and printable US-Letter PDF 1.4 Morning Edition newspaper generator
--  (userspace/lib/feeds, APP-010.17).
--
--  Zero-exec safe: strips <script>/<style>/remote tracker images; never
--  executes active content.
------------------------------------------------------------------------------
pragma Ada_2022;
with Interfaces; use Interfaces;

package CuBit.Feeds is

   Max_Title_Len   : constant := 128;
   Max_Source_Len  : constant := 64;
   Max_URL_Len     : constant := 200;
   Max_Body_Len    : constant := 2048;
   Max_Date_Len    : constant := 32;
   Max_Tag_Len     : constant := 24;
   Max_Topic_Tags  : constant := 4;
   Max_Topics      : constant := 16;
   Max_Parsed_Items : constant := 24;
   Max_OPML_Feeds  : constant := 24;

   type Byte_Array is array (Positive range <>) of Unsigned_8;

   type Source_Kind is
     (Src_RSS,
      Src_Podcast,
      Src_Mail,
      Src_Signal,
      Src_Notes,
      Src_Weather);

   type Feedback_State is (Vote_None, Vote_Interesting, Vote_Less);

   type Tag_Text is record
      Data : String (1 .. Max_Tag_Len) := [others => ' '];
      Len  : Natural range 0 .. Max_Tag_Len := 0;
   end record;

   type Tag_Array is array (1 .. Max_Topic_Tags) of Tag_Text;

   type Feed_Item is record
      Kind             : Source_Kind := Src_RSS;
      Title            : String (1 .. Max_Title_Len) := [others => ' '];
      Title_Len        : Natural range 0 .. Max_Title_Len := 0;
      Source_Name      : String (1 .. Max_Source_Len) := [others => ' '];
      Source_Len       : Natural range 0 .. Max_Source_Len := 0;
      Link_URL         : String (1 .. Max_URL_Len) := [others => ' '];
      Link_Len         : Natural range 0 .. Max_URL_Len := 0;
      Audio_URL        : String (1 .. Max_URL_Len) := [others => ' '];
      Audio_Len        : Natural range 0 .. Max_URL_Len := 0;
      Duration_Secs    : Natural := 0;
      Date_Text        : String (1 .. Max_Date_Len) := [others => ' '];
      Date_Len         : Natural range 0 .. Max_Date_Len := 0;
      Body_Text        : String (1 .. Max_Body_Len) := [others => ' '];
      Body_Len         : Natural range 0 .. Max_Body_Len := 0;
      Blocked_Trackers : Natural := 0;
      Tags             : Tag_Array;
      Tag_Count        : Natural range 0 .. Max_Topic_Tags := 0;
      Unread           : Boolean := True;
      Saved            : Boolean := False;
      Is_VIP           : Boolean := False;
      Vote             : Feedback_State := Vote_None;
      Score_Pct        : Natural range 0 .. 100 := 50;
   end record;

   type Feed_Item_Array is array (1 .. Max_Parsed_Items) of Feed_Item;

   type Subscription is record
      Title      : String (1 .. Max_Source_Len) := [others => ' '];
      Title_Len  : Natural range 0 .. Max_Source_Len := 0;
      XML_URL    : String (1 .. Max_URL_Len) := [others => ' '];
      URL_Len    : Natural range 0 .. Max_URL_Len := 0;
      Is_Podcast : Boolean := False;
      Is_VIP     : Boolean := False;
   end record;

   type Subscription_Array is array (1 .. Max_OPML_Feeds) of Subscription;

   --  Private on-device interest affinity profile (tenths of a point, e.g. +42 => +4.2).
   type Topic_Weight is record
      Topic : String (1 .. Max_Tag_Len) := [others => ' '];
      Len   : Natural range 0 .. Max_Tag_Len := 0;
      Tenths : Integer := 0;
   end record;

   type Topic_Weight_Array is array (1 .. Max_Topics) of Topic_Weight;

   type Interest_Profile is record
      Weights : Topic_Weight_Array;
      Count   : Natural range 0 .. Max_Topics := 0;
   end record;

   --  Parse RSS 2.0 or Atom 1.0 XML (with podcast <enclosure> + <itunes:duration>
   --  and hostile HTML/tracker sanitization).
   procedure Parse_Feed_XML
     (XML          : String;
      Fallback_Src : String;
      Items        : out Feed_Item_Array;
      Item_Count   : out Natural);

   --  Parse and format OPML 2.0 subscription lists.
   procedure Parse_OPML
     (XML   : String;
      Feeds : out Subscription_Array;
      Count : out Natural);

   function Format_OPML
     (Feeds : Subscription_Array;
      Count : Natural) return String;

   --  Initialize default starter interest weights & update weights from user
   --  Interesting (+) / Less Like This (-) feedback.
   procedure Init_Interest_Profile (P : out Interest_Profile);

   procedure Record_Feedback
     (P    : in out Interest_Profile;
      Item : in out Feed_Item;
      Vote : Feedback_State);

   --  Score an item 0..100 against the local private Interest_Profile.
   function Score_Item
     (P    : Interest_Profile;
      Item : Feed_Item) return Natural;

   --  Format top learned affinities ("Security (+4.2)  •  SPARK/Ada (+3.8) ...").
   function Format_Top_Affinities (P : Interest_Profile) return String;

   --  Format podcast duration in MM:SS or H:MM:SS.
   function Format_Duration (Secs : Natural) return String;

   --  Generate a real, valid, printable US-Letter (612x792 pt) PDF 1.4 Morning
   --  Edition newspaper compatible with CuBit docs.app (CuBit.Document.Load_PDF)
   --  and standard PDF readers.
   procedure Generate_Newspaper_PDF
     (Edition_Title : String;
      Dateline      : String;
      Weather_Line  : String;
      Bullet_1      : String;
      Bullet_2      : String;
      Bullet_3      : String;
      Items         : Feed_Item_Array;
      Item_Count    : Natural;
      PDF_Out       : out Byte_Array;
      PDF_Len       : out Natural;
      OK            : out Boolean);

   function Source_Badge_Label (Kind : Source_Kind) return String;

end CuBit.Feeds;
