------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Application state model for CuBit Daily Brief & Feeds (feeds.app, APP-010.17).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Feeds;

package Feeds_Model is

   Max_Items            : constant := 24;
   Suggested_Feed_Count : constant := 8;

   type Suggested_Feed_Index is range 1 .. Suggested_Feed_Count;

   function Suggested_Title (Idx : Suggested_Feed_Index) return String;
   function Suggested_URL (Idx : Suggested_Feed_Index) return String;
   function Suggested_Category (Idx : Suggested_Feed_Index) return String;
   function Suggested_Is_Podcast (Idx : Suggested_Feed_Index) return Boolean;

   type Nav_Filter is
     (Nav_Briefing,
      Nav_All_Unread,
      Nav_Podcasts,
      Nav_Saved,
      Nav_Mail,
      Nav_Signal,
      Nav_Notes);

   type Display_Mode is (Mode_Stream, Mode_Newspaper, Mode_Subscribe);

   type Speed_Preset is (Speed_1_0, Speed_1_25, Speed_1_5, Speed_2_0);

   type Visible_Array is array (1 .. Max_Items) of Natural;

   type Pending_Alert is record
      Ready      : Boolean := False;
      Title      : String (1 .. 64) := [others => ' '];
      Title_Len  : Natural range 0 .. 64 := 0;
      Detail     : String (1 .. 96) := [others => ' '];
      Detail_Len : Natural range 0 .. 96 := 0;
   end record;

   type App_State is record
      Items          : CuBit.Feeds.Feed_Item_Array;
      Item_Count     : Natural range 0 .. Max_Items := 0;
      Subscriptions  : CuBit.Feeds.Subscription_Array;
      Sub_Count      : Natural range 0 .. CuBit.Feeds.Max_OPML_Feeds := 0;
      Profile        : CuBit.Feeds.Interest_Profile;

      Active_Nav     : Nav_Filter := Nav_Briefing;
      Active_Mode    : Display_Mode := Mode_Stream;
      Selected_Item  : Natural range 0 .. Max_Items := 0;
      Search_Text    : String (1 .. 96) := [others => ' '];
      Search_Len     : Natural range 0 .. 96 := 0;

      Visible_IDs    : Visible_Array := [others => 0];
      Visible_Count  : Natural range 0 .. Max_Items := 0;

      --  Weather strip & At-a-Glance Morning Briefing bullets (deterministic
      --  default, overridable by local LLM via feeds.set-briefing).
      Dateline       : String (1 .. 48) := [others => ' '];
      Dateline_Len   : Natural range 0 .. 48 := 0;
      Weather_Text   : String (1 .. 48) := [others => ' '];
      Weather_Len    : Natural range 0 .. 48 := 0;
      Bullet_1       : String (1 .. 140) := [others => ' '];
      Bullet_1_Len   : Natural range 0 .. 140 := 0;
      Bullet_2       : String (1 .. 140) := [others => ' '];
      Bullet_2_Len   : Natural range 0 .. 140 := 0;
      Bullet_3       : String (1 .. 140) := [others => ' '];
      Bullet_3_Len   : Natural range 0 .. 140 := 0;
      LLM_Brief_Used : Boolean := False;

      --  Podcast transport state
      Podcast_Idx    : Natural range 0 .. Max_Items := 0;
      Podcast_Playing : Boolean := False;
      Podcast_Pos_S  : Natural := 760; -- 12:40 demo resume position
      Podcast_Speed  : Speed_Preset := Speed_1_25;

      --  Alerts, Notes To-Do export, Clipboard URL, and Last Exported PDF stats
      VIP_Alerts     : Boolean := True;
      Alert_Queue    : Pending_Alert;
      Pending_Todo   : String (1 .. 192) := [others => ' '];
      Pending_Todo_Len : Natural range 0 .. 192 := 0;
      Copied_URL     : String (1 .. CuBit.Feeds.Max_URL_Len) := [others => ' '];
      Copied_URL_Len : Natural range 0 .. CuBit.Feeds.Max_URL_Len := 0;
      Last_PDF_Bytes : Natural := 0;

      Status_Note    : String (1 .. 140) := [others => ' '];
      Status_Len     : Natural range 0 .. 140 := 0;
   end record;

   procedure Initialize (M : out App_State; Seed_Demo : Boolean := False);
   function Is_Subscribed_URL (M : App_State; URL : String) return Boolean;
   procedure Subscribe_Suggested
     (M     : in out App_State;
      Idx   : Suggested_Feed_Index;
      Added : out Boolean);
   procedure Rebuild_Visible (M : in out App_State);
   procedure Recompute_Scores_And_Sort (M : in out App_State);

   function Nav_Label (Nav : Nav_Filter) return String;
   function Nav_Count (M : App_State; Nav : Nav_Filter) return Natural;
   function Total_Unread (M : App_State) return Natural;
   function Speed_Label (S : Speed_Preset) return String;

   procedure Select_Nav (M : in out App_State; Nav : Nav_Filter);
   procedure Select_Item (M : in out App_State; Idx : Positive);
   procedure Step_Item (M : in out App_State; Delta_Rows : Integer);
   procedure Set_Search (M : in out App_State; Query : String);
   procedure Toggle_Newspaper_Mode (M : in out App_State);

   procedure Vote_Selected (M : in out App_State; Vote : CuBit.Feeds.Feedback_State);
   procedure Save_Selected_To_Notes (M : in out App_State);
   procedure Copy_Selected_URL (M : in out App_State);
   procedure Toggle_VIP_Alerts (M : in out App_State);
   procedure Set_VIP_Alerts (M : in out App_State; Enabled : Boolean);

   procedure Toggle_Podcast_Play (M : in out App_State);
   procedure Skip_Podcast (M : in out App_State; Delta_Secs : Integer);
   procedure Cycle_Podcast_Speed (M : in out App_State);

   procedure Subscribe
     (M          : in out App_State;
      Title      : String;
      XML_URL    : String;
      Is_Podcast : Boolean := False;
      Added      : out Boolean);

   procedure Ingest_Feed_Item
     (M    : in out App_State;
      Item : CuBit.Feeds.Feed_Item);

   procedure Set_LLM_Briefing
     (M        : in out App_State;
      B1, B2, B3 : String);

   procedure Export_Newspaper_PDF
     (M       : in out App_State;
      PDF_Out : out CuBit.Feeds.Byte_Array;
      PDF_Len : out Natural;
      OK      : out Boolean);

   procedure Set_Weather_Banner (M : in out App_State; Text : String);

   procedure Consume_Pending_Alert (M : in out App_State; Alert : out Pending_Alert);
   procedure Consume_Pending_Todo (M : in out App_State; Text : out String; Len : out Natural);

end Feeds_Model;
