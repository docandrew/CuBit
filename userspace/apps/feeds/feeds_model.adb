------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Feeds_Model for CuBit Daily Brief & Feeds (feeds.app).
------------------------------------------------------------------------------
pragma Ada_2022;

package body Feeds_Model is
   package CF renames CuBit.Feeds;
   use type CF.Source_Kind, CF.Feedback_State;

   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then return True; end if;
      if Haystack'Length < Needle'Length then return False; end if;
      for Pos in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for K in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (Pos + K)) /= To_Lower (Needle (Needle'First + K)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then return True; end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   procedure Set_Bounded (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Set_Bounded;

   procedure Set_Status (M : in out App_State; Text : String) is
   begin
      Set_Bounded (M.Status_Note, M.Status_Len, Text);
   end Set_Status;

   procedure Add_Sub (M : in out App_State; Title, URL : String; Pod, VIP : Boolean) is
   begin
      if M.Sub_Count = CF.Max_OPML_Feeds then return; end if;
      M.Sub_Count := M.Sub_Count + 1;
      Set_Bounded (M.Subscriptions (M.Sub_Count).Title, M.Subscriptions (M.Sub_Count).Title_Len, Title);
      Set_Bounded (M.Subscriptions (M.Sub_Count).XML_URL, M.Subscriptions (M.Sub_Count).URL_Len, URL);
      M.Subscriptions (M.Sub_Count).Is_Podcast := Pod;
      M.Subscriptions (M.Sub_Count).Is_VIP := VIP;
   end Add_Sub;

   procedure Add_OS_Item
     (M      : in out App_State;
      Kind   : CF.Source_Kind;
      Src    : String;
      Title  : String;
      Date_S : String;
      Body_S : String;
      Link_S : String;
      VIP    : Boolean;
      Tag1   : String;
      Tag2   : String := "")
   is
      It : CF.Feed_Item;
   begin
      if M.Item_Count = Max_Items then return; end if;
      It.Kind := Kind;
      It.Is_VIP := VIP;
      It.Unread := True;
      Set_Bounded (It.Source_Name, It.Source_Len, Src);
      Set_Bounded (It.Title, It.Title_Len, Title);
      Set_Bounded (It.Date_Text, It.Date_Len, Date_S);
      Set_Bounded (It.Body_Text, It.Body_Len, Body_S);
      Set_Bounded (It.Link_URL, It.Link_Len, Link_S);
      if Tag1'Length > 0 then
         It.Tag_Count := 1;
         Set_Bounded (It.Tags (1).Data, It.Tags (1).Len, Tag1);
      end if;
      if Tag2'Length > 0 then
         It.Tag_Count := 2;
         Set_Bounded (It.Tags (2).Data, It.Tags (2).Len, Tag2);
      end if;
      It.Score_Pct := CF.Score_Item (M.Profile, It);
      M.Item_Count := M.Item_Count + 1;
      M.Items (M.Item_Count) := It;
   end Add_OS_Item;

   function Suggested_Title (Idx : Suggested_Feed_Index) return String is
   begin
      case Idx is
         when 1 => return "LWN.net";
         when 2 => return "Ars Technica";
         when 3 => return "CISA Security Advisories";
         when 4 => return "NASA Breaking News";
         when 5 => return "NPR News";
         when 6 => return "Rust Blog";
         when 7 => return "Oxide & Friends";
         when 8 => return "Hacker News";
      end case;
   end Suggested_Title;

   function Suggested_URL (Idx : Suggested_Feed_Index) return String is
   begin
      case Idx is
         when 1 => return "https://lwn.net/headlines/rss";
         when 2 => return "https://feeds.arstechnica.com/arstechnica/index";
         when 3 => return "https://www.cisa.gov/cybersecurity-advisories/all.xml";
         when 4 => return "https://www.nasa.gov/rss/dyn/breaking_news.rss";
         when 5 => return "https://feeds.npr.org/1001/rss.xml";
         when 6 => return "https://blog.rust-lang.org/feed.xml";
         when 7 => return "https://feeds.transistor.fm/oxide-and-friends";
         when 8 => return "https://hnrss.org/frontpage";
      end case;
   end Suggested_URL;

   function Suggested_Category (Idx : Suggested_Feed_Index) return String is
   begin
      case Idx is
         when 1 => return "Linux & Systems";
         when 2 => return "Technology";
         when 3 => return "Security";
         when 4 => return "Science";
         when 5 => return "World News";
         when 6 => return "Programming";
         when 7 => return "Podcast";
         when 8 => return "Tech Links";
      end case;
   end Suggested_Category;

   function Suggested_Is_Podcast (Idx : Suggested_Feed_Index) return Boolean is
     (Idx = 7);

   function Is_Subscribed_URL (M : App_State; URL : String) return Boolean is
   begin
      for I in 1 .. M.Sub_Count loop
         if M.Subscriptions (I).URL_Len > 0
           and then M.Subscriptions (I).XML_URL (1 .. M.Subscriptions (I).URL_Len) = URL
         then
            return True;
         end if;
      end loop;
      return False;
   end Is_Subscribed_URL;

   procedure Subscribe_Suggested
     (M     : in out App_State;
      Idx   : Suggested_Feed_Index;
      Added : out Boolean)
   is
      URL : constant String := Suggested_URL (Idx);
   begin
      if Is_Subscribed_URL (M, URL) then
         Added := False;
         return;
      end if;
      Subscribe (M, Suggested_Title (Idx), URL, Suggested_Is_Podcast (Idx), Added);
   end Subscribe_Suggested;

   procedure Initialize (M : out App_State; Seed_Demo : Boolean := False) is
      LF : constant Character := ASCII.LF;

      --  Real RSS 2.0 feed XML (CISA Security + Oxide & Friends Podcast enclosure)
      RSS_CISA : constant String :=
        "<?xml version=""1.0""?><rss version=""2.0""><channel>" &
        "<title>CISA Security Advisories</title>" &
        "<item><title>CISA KEV: Critical RCE Patched in OpenSSL</title>" &
        "<link>https://www.cisa.gov/known-exploited-vulnerabilities</link>" &
        "<pubDate>28m ago</pubDate>" &
        "<description><![CDATA[<p>CISA added CVE-2025-4918 to the Known Exploited Vulnerabilities " &
        "catalog following upstream OpenSSL patches for a buffer overflow in legacy PKCS#7 parsing. " &
        "CuBit OS uses SPARKTLS and ships without OpenSSL in the base image, so zero local system " &
        "components are affected.</p><img src=""https://track.example/p.gif""/>]]></description>" &
        "</item>" &
        "<item><title>NIST FIPS 203/204 Post-Quantum Migration Guidance</title>" &
        "<link>https://csrc.nist.gov/projects/post-quantum-cryptography</link>" &
        "<pubDate>5h ago</pubDate>" &
        "<description>Updated agency timelines for transitioning TLS and code-signing workflows to " &
        "ML-KEM-1024 and ML-DSA with hybrid classical fallback.</description>" &
        "</item></channel></rss>";

      RSS_Podcast : constant String :=
        "<?xml version=""1.0""?><rss version=""2.0""><channel>" &
        "<title>Oxide &amp; Friends</title>" &
        "<item><title>Hardware Root of Trust &amp; Measured Boot</title>" &
        "<link>https://oxide.computer/podcasts/oxide-and-friends</link>" &
        "<pubDate>Yesterday</pubDate>" &
        "<itunes:duration>48:15</itunes:duration>" &
        "<enclosure url=""https://cdn.oxide.example/ep-root-of-trust.mp3"" type=""audio/mpeg""/>" &
        "<description>Bryan, Adam, and guests unpack verified boot chains, TPM 2.0 PCR sealing, " &
        "and why microkernel capability boundaries stop firmware bugs from becoming root shells.</description>" &
        "</item></channel></rss>";

      --  Real Atom 1.0 feed XML (AdaCore SPARK + LWN Kernel)
      Atom_SPARK : constant String :=
        "<?xml version=""1.0""?><feed xmlns=""http://www.w3.org/2005/Atom"">" &
        "<title>AdaCore &amp; SPARK Blog</title>" &
        "<entry><title>SPARK 2026: Proving Lock-Free Ring Buffers</title>" &
        "<link href=""https://blog.adacore.com/spark-lock-free-rings""/>" &
        "<updated>3h ago</updated>" &
        "<summary>How ghost ownership proofs and modular wrap-around invariants eliminate " &
        "data races in real-time IPC and audio ring buffers with zero runtime overhead.</summary>" &
        "</entry></feed>";

      Atom_LWN : constant String :=
        "<?xml version=""1.0""?><feed xmlns=""http://www.w3.org/2005/Atom"">" &
        "<title>LWN.net Kernel Weekly</title>" &
        "<entry><title>Zero-Copy Display Scanout and Scheduler Latency</title>" &
        "<link href=""https://lwn.net/Articles/display-latency""/>" &
        "<updated>6h ago</updated>" &
        "<summary>Deep dive into sub-millisecond input-to-photon budgets, page-flip pacing, " &
        "and priority-inheritance urgency budgets for interactive desktop compositors.</summary>" &
        "</entry></feed>";

      Parsed : CF.Feed_Item_Array;
      P_Cnt  : Natural := 0;

      procedure Append_Parsed (VIP_Feed : Boolean) is
      begin
         for I in 1 .. P_Cnt loop
            exit when M.Item_Count = Max_Items;
            Parsed (I).Is_VIP := VIP_Feed;
            Parsed (I).Score_Pct := CF.Score_Item (M.Profile, Parsed (I));
            M.Item_Count := M.Item_Count + 1;
            M.Items (M.Item_Count) := Parsed (I);
         end loop;
      end Append_Parsed;
   begin
      M := (others => <>);
      CF.Init_Interest_Profile (M.Profile);

      if not Seed_Demo then
         Set_Bounded (M.Dateline, M.Dateline_Len, "Daily Brief");
         Set_Bounded (M.Weather_Text, M.Weather_Len, "");
         Set_Bounded (M.Bullet_1, M.Bullet_1_Len,
                      "Pick any feed below to follow, or click + Subscribe for a custom URL.");
         Set_Bounded (M.Bullet_2, M.Bullet_2_Len,
                      "VIP Mail, Signal messages, and Notes To-Dos appear here automatically.");
         Set_Bounded (M.Bullet_3, M.Bullet_3_Len,
                      "Private on-device ranking with zero trackers or remote scripts.");
         M.Podcast_Pos_S := 0;
         Set_Status (M, "Reader Shield active | 0 subscriptions | Choose feeds to follow");
         Rebuild_Visible (M);
         return;
      end if;

      Set_Bounded (M.Dateline, M.Dateline_Len, "Wed, Dec 16, 2026 — Morning Edition");
      Set_Bounded (M.Weather_Text, M.Weather_Len, "48 F Partly Cloudy (Denver)");
      Set_Bounded (M.Bullet_1, M.Bullet_1_Len,
                   "Action: Maya Chen sent a Q4 Architecture Review invite for Thu 10:00 AM (Mail)");
      Set_Bounded (M.Bullet_2, M.Bullet_2_Len,
                   "Security: CISA added CVE-2025-4918 (OpenSSL); zero CuBit components affected (RSS)");
      Set_Bounded (M.Bullet_3, M.Bullet_3_Len,
                   "Comms: 3 unread Signal messages from Alex Rivera on SPARKTLS ML-KEM-1024 benchmarks");

      --  Seed OPML subscriptions
      Add_Sub (M, "CISA Security Advisories", "https://www.cisa.gov/cybersecurity-advisories/all.xml", False, True);
      Add_Sub (M, "AdaCore & SPARK Blog",     "https://blog.adacore.com/atom.xml", False, True);
      Add_Sub (M, "LWN.net Kernel Weekly",    "https://lwn.net/headlines/rss", False, False);
      Add_Sub (M, "Oxide & Friends",          "https://feeds.transistor.fm/oxide-and-friends", True, False);

      --  1. Live OS Outlet items (Mail, Signal, Notes & Calendar)
      Add_OS_Item
        (M, CF.Src_Mail, "CuBit Mail (VIP)",
         "Maya Chen: Q4 Architecture Review & Invite", "2:14 PM",
         "Action required: Maya Chen sent the Q4 architecture review agenda covering IPC sandbox " &
         "boundaries, memory isolation overhead, and ML-KEM post-quantum benchmarks, with a .ics " &
         "meeting invite for Thursday at 10:00 AM." & LF &
         "Authenticated via SPF + DKIM (2 remote trackers blocked by mail.app).",
         "https://docs.cubit-os.com/q4-review", VIP => True, Tag1 => "Systems", Tag2 => "Post-Quantum");

      Add_OS_Item
        (M, CF.Src_Signal, "CuBit Signal (PQXDH)",
         "Alex Rivera: ML-KEM-1024 bare-metal numbers", "42m ago",
         "3 unread E2EE messages from Alex Rivera (verified 60-digit Safety Number): " &
         "SPARKTLS ML-KEM-1024 + P-384 hybrid handshake measured at 1.4 ms on bare metal with zero " &
         "heap allocations. Ready to review before the Thursday architecture sync.",
         "", VIP => True, Tag1 => "Post-Quantum", Tag2 => "SPARK/Ada");

      Add_OS_Item
        (M, CF.Src_Notes, "Notes & Calendar",
         "Today's To-Dos: 3 open checkboxes due", "Today",
         "Synced from com.cubit-os.notes.todos & calendar.app:" & LF &
         "  - [ ] Review Q4 Architecture spec before Thu 10:00 AM" & LF &
         "  - [ ] Verify native signed mail.app zero-exec manifest" & LF &
         "  - [ ] Pick up coffee beans & firewood for Friday cabin trip",
         "", VIP => False, Tag1 => "Systems");

      --  2. Parse real RSS 2.0 & Atom 1.0 feeds
      CF.Parse_Feed_XML (RSS_CISA, "CISA Security Advisories", Parsed, P_Cnt);
      Append_Parsed (VIP_Feed => True);

      CF.Parse_Feed_XML (RSS_Podcast, "Oxide & Friends", Parsed, P_Cnt);
      Append_Parsed (VIP_Feed => False);

      CF.Parse_Feed_XML (Atom_SPARK, "AdaCore & SPARK Blog", Parsed, P_Cnt);
      Append_Parsed (VIP_Feed => True);

      CF.Parse_Feed_XML (Atom_LWN, "LWN.net Kernel Weekly", Parsed, P_Cnt);
      Append_Parsed (VIP_Feed => False);

      if M.Item_Count >= 4 then
         M.Items (4).Saved := True;
      end if;

      Recompute_Scores_And_Sort (M);

      --  Locate first podcast episode for the slim bottom transport bar
      for I in 1 .. M.Item_Count loop
         if M.Items (I).Kind = CF.Src_Podcast then
            M.Podcast_Idx := I;
            exit;
         end if;
      end loop;

      Rebuild_Visible (M);
      if M.Visible_Count > 0 then
         M.Selected_Item := M.Visible_IDs (1);
      end if;
      Set_Status (M, "Reader Shield active | 4 sources | Private local ranking");
   end Initialize;

   procedure Recompute_Scores_And_Sort (M : in out App_State) is
      Sel_Title : String (1 .. CF.Max_Title_Len) := [others => ' '];
      Sel_TLen  : Natural := 0;
   begin
      if M.Selected_Item in 1 .. M.Item_Count then
         Sel_TLen := M.Items (M.Selected_Item).Title_Len;
         Sel_Title (1 .. Sel_TLen) := M.Items (M.Selected_Item).Title (1 .. Sel_TLen);
      end if;

      for I in 1 .. M.Item_Count loop
         M.Items (I).Score_Pct := CF.Score_Item (M.Profile, M.Items (I));
      end loop;

      --  Stable insertion sort descending by local relevance Score_Pct
      for I in 2 .. M.Item_Count loop
         declare
            Cur : constant CF.Feed_Item := M.Items (I);
            J   : Natural := I - 1;
         begin
            while J >= 1 and then M.Items (J).Score_Pct < Cur.Score_Pct loop
               M.Items (J + 1) := M.Items (J);
               J := J - 1;
            end loop;
            M.Items (J + 1) := Cur;
         end;
      end loop;

      --  Keep selection & podcast index pointing to their same items
      M.Podcast_Idx := 0;
      for I in 1 .. M.Item_Count loop
         if M.Items (I).Kind = CF.Src_Podcast and then M.Podcast_Idx = 0 then
            M.Podcast_Idx := I;
         end if;
         if Sel_TLen > 0 and then M.Items (I).Title_Len = Sel_TLen
           and then M.Items (I).Title (1 .. Sel_TLen) = Sel_Title (1 .. Sel_TLen)
         then
            M.Selected_Item := I;
         end if;
      end loop;
   end Recompute_Scores_And_Sort;

   function Matches_Nav (It : CF.Feed_Item; Nav : Nav_Filter) return Boolean is
   begin
      case Nav is
         when Nav_Briefing   => return It.Score_Pct >= 60;
         when Nav_All_Unread => return It.Unread;
         when Nav_Podcasts   => return It.Kind = CF.Src_Podcast;
         when Nav_Saved      => return It.Saved;
         when Nav_Mail       => return It.Kind = CF.Src_Mail;
         when Nav_Signal     => return It.Kind = CF.Src_Signal;
         when Nav_Notes      => return It.Kind = CF.Src_Notes;
      end case;
   end Matches_Nav;

   procedure Rebuild_Visible (M : in out App_State) is
      Q : constant String := M.Search_Text (1 .. M.Search_Len);
      Found_Sel : Boolean := False;
   begin
      M.Visible_Count := 0;
      for I in 1 .. M.Item_Count loop
         if Matches_Nav (M.Items (I), M.Active_Nav)
           and then (Q'Length = 0
                     or else Contains_CI (M.Items (I).Title (1 .. M.Items (I).Title_Len), Q)
                     or else Contains_CI (M.Items (I).Source_Name (1 .. M.Items (I).Source_Len), Q)
                     or else Contains_CI (M.Items (I).Body_Text (1 .. M.Items (I).Body_Len), Q))
         then
            M.Visible_Count := M.Visible_Count + 1;
            M.Visible_IDs (M.Visible_Count) := I;
            if I = M.Selected_Item then
               Found_Sel := True;
            end if;
         end if;
      end loop;
      if not Found_Sel then
         M.Selected_Item := (if M.Visible_Count > 0 then M.Visible_IDs (1) else 0);
      end if;
   end Rebuild_Visible;

   function Nav_Label (Nav : Nav_Filter) return String is
     (case Nav is
         when Nav_Briefing   => "Daily Briefing",
         when Nav_All_Unread => "All Unread",
         when Nav_Podcasts   => "Podcasts",
         when Nav_Saved      => "Saved",
         when Nav_Mail       => "Mail (VIP)",
         when Nav_Signal     => "Signal (Unread)",
         when Nav_Notes      => "Notes & Calendar");

   function Nav_Count (M : App_State; Nav : Nav_Filter) return Natural is
      N : Natural := 0;
   begin
      for I in 1 .. M.Item_Count loop
         if Matches_Nav (M.Items (I), Nav) then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Nav_Count;

   function Total_Unread (M : App_State) return Natural is
      N : Natural := 0;
   begin
      for I in 1 .. M.Item_Count loop
         if M.Items (I).Unread then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Total_Unread;

   function Speed_Label (S : Speed_Preset) return String is
     (case S is
         when Speed_1_0  => "1.0x",
         when Speed_1_25 => "1.25x",
         when Speed_1_5  => "1.5x",
         when Speed_2_0  => "2.0x");

   procedure Select_Nav (M : in out App_State; Nav : Nav_Filter) is
   begin
      M.Active_Nav := Nav;
      if M.Active_Mode = Mode_Subscribe then
         M.Active_Mode := Mode_Stream;
      end if;
      Rebuild_Visible (M);
   end Select_Nav;

   procedure Select_Item (M : in out App_State; Idx : Positive) is
   begin
      if Idx <= M.Item_Count then
         M.Selected_Item := Idx;
         M.Items (Idx).Unread := False;
      end if;
   end Select_Item;

   procedure Step_Item (M : in out App_State; Delta_Rows : Integer) is
      Pos : Natural := 0;
   begin
      if M.Visible_Count = 0 then return; end if;
      for I in 1 .. M.Visible_Count loop
         if M.Visible_IDs (I) = M.Selected_Item then
            Pos := I;
            exit;
         end if;
      end loop;
      if Pos = 0 then
         Select_Item (M, M.Visible_IDs (1));
         return;
      end if;
      declare
         Next : constant Positive :=
           Positive (Integer'Max (1, Integer'Min (M.Visible_Count, Integer (Pos) + Delta_Rows)));
      begin
         Select_Item (M, M.Visible_IDs (Next));
      end;
   end Step_Item;

   procedure Set_Search (M : in out App_State; Query : String) is
   begin
      Set_Bounded (M.Search_Text, M.Search_Len, Query);
      Rebuild_Visible (M);
   end Set_Search;

   procedure Toggle_Newspaper_Mode (M : in out App_State) is
   begin
      M.Active_Mode :=
        (if M.Active_Mode = Mode_Newspaper then Mode_Stream else Mode_Newspaper);
      Set_Status (M, (if M.Active_Mode = Mode_Newspaper
                      then "Morning Edition Broadsheet Reader — press G or Export PDF to save a printable edition"
                      else "3-pane Daily Brief stream mode"));
   end Toggle_Newspaper_Mode;

   procedure Vote_Selected (M : in out App_State; Vote : CF.Feedback_State) is
   begin
      if M.Selected_Item in 1 .. M.Item_Count then
         CF.Record_Feedback (M.Profile, M.Items (M.Selected_Item), Vote);
         Recompute_Scores_And_Sort (M);
         Rebuild_Visible (M);
         Set_Status (M, (if Vote = CF.Vote_Interesting
                         then "Learned: Boosted matching topics locally (zero cloud uploads)"
                         else "Learned: Lowered matching topics in future Daily Briefings"));
      end if;
   end Vote_Selected;

   procedure Save_Selected_To_Notes (M : in out App_State) is
   begin
      if M.Selected_Item in 1 .. M.Item_Count then
         declare
            It : CF.Feed_Item renames M.Items (M.Selected_Item);
         begin
            It.Saved := True;
            Set_Bounded (M.Pending_Todo, M.Pending_Todo_Len,
                         "- [ ] Read: " & It.Title (1 .. It.Title_Len) &
                         " (" & It.Source_Name (1 .. It.Source_Len) & ")");
            Set_Status (M, "Saved bookmark & pushed To-Do to notes.app");
         end;
      end if;
   end Save_Selected_To_Notes;

   procedure Copy_Selected_URL (M : in out App_State) is
   begin
      if M.Selected_Item in 1 .. M.Item_Count
        and then M.Items (M.Selected_Item).Link_Len > 0
      then
         declare
            It : CF.Feed_Item renames M.Items (M.Selected_Item);
         begin
            Set_Bounded (M.Copied_URL, M.Copied_URL_Len, It.Link_URL (1 .. It.Link_Len));
            Set_Status (M, "Article URL copied (zero-exec: feeds.app cannot launch browsers)");
         end;
      end if;
   end Copy_Selected_URL;

   procedure Toggle_VIP_Alerts (M : in out App_State) is
   begin
      Set_VIP_Alerts (M, not M.VIP_Alerts);
   end Toggle_VIP_Alerts;

   procedure Set_VIP_Alerts (M : in out App_State; Enabled : Boolean) is
   begin
      M.VIP_Alerts := Enabled;
      Set_Status (M, (if Enabled then "Desktop alerts enabled for VIP & high-relevance stories"
                      else "Desktop feed alerts muted"));
   end Set_VIP_Alerts;

   procedure Toggle_Podcast_Play (M : in out App_State) is
   begin
      if M.Podcast_Idx in 1 .. M.Item_Count then
         M.Podcast_Playing := not M.Podcast_Playing;
         Set_Status (M, (if M.Podcast_Playing
                         then "Playing podcast via mixer.svc at " & Speed_Label (M.Podcast_Speed)
                         else "Podcast paused (position saved)"));
      end if;
   end Toggle_Podcast_Play;

   procedure Skip_Podcast (M : in out App_State; Delta_Secs : Integer) is
   begin
      if M.Podcast_Idx in 1 .. M.Item_Count then
         declare
            Dur  : constant Natural := M.Items (M.Podcast_Idx).Duration_Secs;
            Next : constant Integer := Integer (M.Podcast_Pos_S) + Delta_Secs;
         begin
            if Next <= 0 then
               M.Podcast_Pos_S := 0;
            elsif Dur > 0 and then Next > Integer (Dur) then
               M.Podcast_Pos_S := Dur;
            else
               M.Podcast_Pos_S := Natural (Next);
            end if;
         end;
      end if;
   end Skip_Podcast;

   procedure Cycle_Podcast_Speed (M : in out App_State) is
   begin
      M.Podcast_Speed :=
        (case M.Podcast_Speed is
            when Speed_1_0  => Speed_1_25,
            when Speed_1_25 => Speed_1_5,
            when Speed_1_5  => Speed_2_0,
            when Speed_2_0  => Speed_1_0);
      Set_Status (M, "Podcast speed set to " & Speed_Label (M.Podcast_Speed));
   end Cycle_Podcast_Speed;

   procedure Subscribe
     (M          : in out App_State;
      Title      : String;
      XML_URL    : String;
      Is_Podcast : Boolean := False;
      Added      : out Boolean)
   is
   begin
      Added := False;
      if Title'Length = 0 or else XML_URL'Length = 0 or else M.Sub_Count = CF.Max_OPML_Feeds then
         return;
      end if;
      Add_Sub (M, Title, XML_URL, Is_Podcast, VIP => False);
      Set_Status (M, "Subscribed to " & Title);
      Added := True;
   end Subscribe;

   procedure Ingest_Feed_Item
     (M    : in out App_State;
      Item : CF.Feed_Item)
   is
      It : CF.Feed_Item := Item;
   begin
      if M.Item_Count = Max_Items then return; end if;
      It.Score_Pct := CF.Score_Item (M.Profile, It);
      M.Item_Count := M.Item_Count + 1;
      M.Items (M.Item_Count) := It;
      if M.VIP_Alerts and then (It.Is_VIP or else It.Score_Pct >= 85) then
         M.Alert_Queue.Ready := True;
         Set_Bounded (M.Alert_Queue.Title, M.Alert_Queue.Title_Len,
                      "Brief: " & It.Source_Name (1 .. It.Source_Len));
         Set_Bounded (M.Alert_Queue.Detail, M.Alert_Queue.Detail_Len,
                      It.Title (1 .. It.Title_Len));
      end if;
      Recompute_Scores_And_Sort (M);
      Rebuild_Visible (M);
   end Ingest_Feed_Item;

   procedure Set_LLM_Briefing
     (M          : in out App_State;
      B1, B2, B3 : String)
   is
   begin
      Set_Bounded (M.Bullet_1, M.Bullet_1_Len, B1);
      Set_Bounded (M.Bullet_2, M.Bullet_2_Len, B2);
      Set_Bounded (M.Bullet_3, M.Bullet_3_Len, B3);
      M.LLM_Brief_Used := True;
      Set_Status (M, "Morning Briefing synthesized privately by local LLM (ML-001)");
   end Set_LLM_Briefing;

   procedure Export_Newspaper_PDF
     (M       : in out App_State;
      PDF_Out : out CF.Byte_Array;
      PDF_Len : out Natural;
      OK      : out Boolean)
   is
   begin
      CF.Generate_Newspaper_PDF
        (Edition_Title => "THE CUBIT DAILY BRIEF",
         Dateline      => M.Dateline (1 .. M.Dateline_Len),
         Weather_Line  => M.Weather_Text (1 .. M.Weather_Len),
         Bullet_1      => M.Bullet_1 (1 .. M.Bullet_1_Len),
         Bullet_2      => M.Bullet_2 (1 .. M.Bullet_2_Len),
         Bullet_3      => M.Bullet_3 (1 .. M.Bullet_3_Len),
         Items         => M.Items,
         Item_Count    => M.Item_Count,
         PDF_Out       => PDF_Out,
         PDF_Len       => PDF_Len,
         OK            => OK);
      if OK then
         M.Last_PDF_Bytes := PDF_Len;
         Set_Status (M, "Exported Morning Edition PDF (" &
                     Natural'Image (PDF_Len) & " B) — ready to view in Documents.");
      end if;
   end Export_Newspaper_PDF;

   procedure Set_Weather_Banner (M : in out App_State; Text : String) is
   begin
      if Text'Length > 0 then
         Set_Bounded (M.Weather_Text, M.Weather_Len, Text);
      end if;
   end Set_Weather_Banner;

   procedure Consume_Pending_Alert (M : in out App_State; Alert : out Pending_Alert) is
   begin
      Alert := M.Alert_Queue;
      M.Alert_Queue.Ready := False;
   end Consume_Pending_Alert;

   procedure Consume_Pending_Todo (M : in out App_State; Text : out String; Len : out Natural) is
   begin
      Set_Bounded (Text, Len, M.Pending_Todo (1 .. M.Pending_Todo_Len));
      M.Pending_Todo_Len := 0;
   end Consume_Pending_Todo;

end Feeds_Model;
