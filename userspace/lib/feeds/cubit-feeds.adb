------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of CuBit.Feeds: RSS 2.0 / Atom 1.0 / Podcast XML & OPML 2.0
--  codecs, private on-device Interest Engine, and printable US-Letter PDF 1.4
--  Morning Edition Newspaper generator.
------------------------------------------------------------------------------
pragma Ada_2022;

package body CuBit.Feeds is

   ---------------------------------------------------------------------------
   --  Internal bounded ASCII helpers
   ---------------------------------------------------------------------------
   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Trim (S : String) return String is
      A : Natural := S'First;
      B : Natural := S'Last;
   begin
      while A <= B and then S (A) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop A := A + 1; end loop;
      while B >= A and then S (B) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop B := B - 1; end loop;
      return (if A <= B then S (A .. B) else "");
   end Trim;

   function Trim_Img (N : Integer) return String is
      S : constant String := Integer'Image (N);
   begin
      return (if S'Length > 1 and then S (S'First) = ' ' then S (S'First + 1 .. S'Last) else S);
   end Trim_Img;

   function Starts_With_CI (Text, Prefix : String) return Boolean is
   begin
      if Text'Length < Prefix'Length then
         return False;
      end if;
      for I in 0 .. Prefix'Length - 1 loop
         if To_Lower (Text (Text'First + I)) /= To_Lower (Prefix (Prefix'First + I)) then
            return False;
         end if;
      end loop;
      return True;
   end Starts_With_CI;

   function Find_CI (Haystack, Needle : String; From : Positive) return Natural is
   begin
      if Needle'Length = 0 or else From < Haystack'First or else Haystack'Last < From then
         return 0;
      end if;
      if Haystack'Last - From + 1 < Needle'Length then
         return 0;
      end if;
      for Pos in From .. Haystack'Last - Needle'Length + 1 loop
         declare
            Match : Boolean := True;
         begin
            for K in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (Pos + K)) /= To_Lower (Needle (Needle'First + K)) then
                  Match := False;
                  exit;
               end if;
            end loop;
            if Match then
               return Pos;
            end if;
         end;
      end loop;
      return 0;
   end Find_CI;

   function Contains_CI (Haystack, Needle : String) return Boolean is
     (Haystack'Length > 0 and then Find_CI (Haystack, Needle, Haystack'First) > 0);

   procedure Copy_Bounded (Src : String; Dst : out String; Len : out Natural) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Len := N;
   end Copy_Bounded;

   procedure Append_Char (Dst : in out String; Len : in out Natural; Ch : Character) is
   begin
      if Len < Dst'Length then
         Len := Len + 1;
         Dst (Dst'First + Len - 1) := Ch;
      end if;
   end Append_Char;

   procedure Append_Text (Dst : in out String; Len : in out Natural; Text : String) is
      Room : constant Natural := (if Len < Dst'Length then Dst'Length - Len else 0);
      Take : constant Natural := Natural'Min (Room, Text'Length);
   begin
      if Take > 0 then
         Dst (Dst'First + Len .. Dst'First + Len + Take - 1) :=
           Text (Text'First .. Text'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append_Text;

   function Extract_Attr (Tag_Body, Attr_Name : String) return String is
      P : constant Natural := Find_CI (Tag_Body, Attr_Name & "=", Tag_Body'First);
      S, E : Natural;
      Q : Character;
   begin
      if P = 0 then
         return "";
      end if;
      S := P + Attr_Name'Length + 1;
      while S <= Tag_Body'Last and then Tag_Body (S) in ' ' | ASCII.HT loop S := S + 1; end loop;
      if S > Tag_Body'Last then
         return "";
      end if;
      if Tag_Body (S) in '"' | ''' then
         Q := Tag_Body (S);
         S := S + 1;
         E := S;
         while E <= Tag_Body'Last and then Tag_Body (E) /= Q loop E := E + 1; end loop;
         return (if E > S then Tag_Body (S .. E - 1) else "");
      else
         E := S;
         while E <= Tag_Body'Last and then Tag_Body (E) not in ' ' | ASCII.HT | '>' | '/' loop E := E + 1; end loop;
         return (if E > S then Tag_Body (S .. E - 1) else "");
      end if;
   end Extract_Attr;

   --  Extract text between <Tag ...> and </Tag> (strips CDATA wrappers cleanly).
   function Extract_Element (Block, Tag : String) return String is
      Open_P : constant Natural := Find_CI (Block, "<" & Tag, Block'First);
      GT     : Natural;
      Close_P : Natural;
   begin
      if Open_P = 0 then
         return "";
      end if;
      GT := Open_P + Tag'Length + 1;
      while GT <= Block'Last and then Block (GT) /= '>' loop
         GT := GT + 1;
      end loop;
      if GT >= Block'Last then
         return "";
      end if;
      if Block (GT - 1) = '/' then
         return "";
      end if;
      Close_P := Find_CI (Block, "</" & Tag & ">", GT + 1);
      if Close_P = 0 or else Close_P <= GT + 1 then
         return "";
      end if;
      declare
         Inner : constant String := Trim (Block (GT + 1 .. Close_P - 1));
      begin
         if Inner'Length >= 12
           and then Starts_With_CI (Inner, "<![CDATA[")
           and then Inner (Inner'Last - 2 .. Inner'Last) = "]]>"
         then
            return Trim (Inner (Inner'First + 9 .. Inner'Last - 3));
         end if;
         return Inner;
      end;
   end Extract_Element;

   --  Hostile-safe HTML stripper: strips <script>/<style>, counts remote <img>
   --  trackers, decodes entities, emits clean readable text.
   procedure Sanitize_Text
     (Raw              : String;
      Out_Text         : out String;
      Out_Len          : out Natural;
      Blocked_Trackers : out Natural)
   is
      I : Natural := Raw'First;
      Last_Space : Boolean := True;

      procedure Emit (Ch : Character) is
      begin
         if Ch in ' ' | ASCII.HT | ASCII.CR then
            if not Last_Space then
               Append_Char (Out_Text, Out_Len, ' ');
               Last_Space := True;
            end if;
         elsif Ch = ASCII.LF then
            if Out_Len > 0 and then Out_Text (Out_Text'First + Out_Len - 1) /= ASCII.LF then
               Append_Char (Out_Text, Out_Len, ASCII.LF);
            end if;
            Last_Space := True;
         else
            Append_Char (Out_Text, Out_Len, Ch);
            Last_Space := False;
         end if;
      end Emit;
   begin
      Out_Text := [others => ' '];
      Out_Len := 0;
      Blocked_Trackers := 0;
      while I <= Raw'Last loop
         if Raw (I) = '<' then
            declare
               GT : Natural := I + 1;
            begin
               while GT <= Raw'Last and then Raw (GT) /= '>' loop GT := GT + 1; end loop;
               exit when GT > Raw'Last;
               declare
                  Tag : constant String := Trim (Raw (I + 1 .. GT - 1));
               begin
                  I := GT + 1;
                  if Starts_With_CI (Tag, "script") then
                     declare E : constant Natural := Find_CI (Raw, "</script>", I);
                     begin I := (if E > 0 then E + 9 else Raw'Last + 1); end;
                  elsif Starts_With_CI (Tag, "style") then
                     declare E : constant Natural := Find_CI (Raw, "</style>", I);
                     begin I := (if E > 0 then E + 8 else Raw'Last + 1); end;
                  elsif Starts_With_CI (Tag, "img") then
                     declare Src : constant String := Extract_Attr (Tag, "src");
                     begin
                        if Starts_With_CI (Src, "http://") or else Starts_With_CI (Src, "https://") then
                           Blocked_Trackers := Blocked_Trackers + 1;
                        end if;
                     end;
                  elsif Starts_With_CI (Tag, "/p") or else Starts_With_CI (Tag, "br") then
                     Emit (ASCII.LF);
                  end if;
               end;
            end;
         elsif Raw (I) = '&' then
            if Starts_With_CI (Raw (I .. Raw'Last), "&amp;") then Emit ('&'); I := I + 5;
            elsif Starts_With_CI (Raw (I .. Raw'Last), "&lt;") then Emit ('<'); I := I + 4;
            elsif Starts_With_CI (Raw (I .. Raw'Last), "&gt;") then Emit ('>'); I := I + 4;
            elsif Starts_With_CI (Raw (I .. Raw'Last), "&quot;") then Emit ('"'); I := I + 6;
            elsif Starts_With_CI (Raw (I .. Raw'Last), "&#39;") or else Starts_With_CI (Raw (I .. Raw'Last), "&apos;") then
               Emit (''');
               I := I + (if Starts_With_CI (Raw (I .. Raw'Last), "&apos;") then 6 else 5);
            elsif Starts_With_CI (Raw (I .. Raw'Last), "&nbsp;") then Emit (' '); I := I + 6;
            else Emit ('&'); I := I + 1;
            end if;
         else
            Emit (Raw (I));
            I := I + 1;
         end if;
      end loop;
      while Out_Len > 0
        and then Out_Text (Out_Text'First + Out_Len - 1) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF
      loop
         Out_Len := Out_Len - 1;
      end loop;
   end Sanitize_Text;

   function Parse_Duration_Text (Text : String) return Natural is
      S : constant String := Trim (Text);
      Parts : array (1 .. 3) of Natural := [others => 0];
      Cnt   : Natural := 0;
      Acc   : Natural := 0;
      In_Num : Boolean := False;
   begin
      if S'Length = 0 then
         return 0;
      end if;
      for C of S loop
         if C in '0' .. '9' then
            if Acc < 100_000 then
               Acc := Acc * 10 + (Character'Pos (C) - Character'Pos ('0'));
            end if;
            In_Num := True;
         elsif C = ':' then
            if Cnt < 3 then
               Cnt := Cnt + 1;
               Parts (Cnt) := Acc;
            end if;
            Acc := 0;
            In_Num := False;
         else
            exit;
         end if;
      end loop;
      if In_Num and then Cnt < 3 then
         Cnt := Cnt + 1;
         Parts (Cnt) := Acc;
      end if;
      case Cnt is
         when 1 => return Parts (1);
         when 2 => return Parts (1) * 60 + Parts (2);
         when 3 => return Parts (1) * 3600 + Parts (2) * 60 + Parts (3);
         when others => return 0;
      end case;
   end Parse_Duration_Text;

   procedure Add_Tag (Item : in out Feed_Item; Tag : String) is
   begin
      if Tag'Length = 0 or else Item.Tag_Count = Max_Topic_Tags then
         return;
      end if;
      for K in 1 .. Item.Tag_Count loop
         if Contains_CI (Item.Tags (K).Data (1 .. Item.Tags (K).Len), Tag)
           and then Item.Tags (K).Len = Tag'Length
         then
            return;
         end if;
      end loop;
      Item.Tag_Count := Item.Tag_Count + 1;
      Copy_Bounded (Tag, Item.Tags (Item.Tag_Count).Data, Item.Tags (Item.Tag_Count).Len);
   end Add_Tag;

   procedure Infer_Topic_Tags (Item : in out Feed_Item) is
      All_Text : constant String :=
        Item.Title (1 .. Item.Title_Len) & " " &
        Item.Source_Name (1 .. Item.Source_Len) & " " &
        Item.Body_Text (1 .. Natural'Min (Item.Body_Len, 400));
   begin
      if Contains_CI (All_Text, "cve") or else Contains_CI (All_Text, "cisa")
        or else Contains_CI (All_Text, "security") or else Contains_CI (All_Text, "vulnerability")
        or else Contains_CI (All_Text, "phish") or else Contains_CI (All_Text, "rce")
      then
         Add_Tag (Item, "Security");
      end if;
      if Contains_CI (All_Text, "spark") or else Contains_CI (All_Text, "ada")
        or else Contains_CI (All_Text, "proof") or else Contains_CI (All_Text, "formal")
      then
         Add_Tag (Item, "SPARK/Ada");
      end if;
      if Contains_CI (All_Text, "ml-kem") or else Contains_CI (All_Text, "post-quantum")
        or else Contains_CI (All_Text, "pqc") or else Contains_CI (All_Text, "tls")
        or else Contains_CI (All_Text, "crypto")
      then
         Add_Tag (Item, "Post-Quantum");
      end if;
      if Contains_CI (All_Text, "kernel") or else Contains_CI (All_Text, "microkernel")
        or else Contains_CI (All_Text, "hardware") or else Contains_CI (All_Text, "ipc")
        or else Contains_CI (All_Text, "ring buffer")
      then
         Add_Tag (Item, "Systems");
      end if;
      if Item.Kind = Src_Podcast then
         Add_Tag (Item, "Podcast");
      end if;
      if Item.Tag_Count = 0 then
         Add_Tag (Item, Source_Badge_Label (Item.Kind));
      end if;
   end Infer_Topic_Tags;

   ---------------------------------------------------------------------------
   --  RSS 2.0 & Atom 1.0 XML Parser
   ---------------------------------------------------------------------------
   procedure Parse_Feed_XML
     (XML          : String;
      Fallback_Src : String;
      Items        : out Feed_Item_Array;
      Item_Count   : out Natural)
   is
      Is_Atom : constant Boolean := Contains_CI (XML, "<feed") and then Contains_CI (XML, "<entry");
      Chan_Title : String (1 .. Max_Source_Len) := [others => ' '];
      Chan_TLen  : Natural := 0;
      Entry_Open : constant String := (if Is_Atom then "<entry" else "<item");
      Entry_Close : constant String := (if Is_Atom then "</entry>" else "</item>");
      Pos : Natural := XML'First;
   begin
      Items := [others => <>];
      Item_Count := 0;

      --  Extract channel/feed title before first item/entry.
      declare
         First_Entry : constant Natural := Find_CI (XML, Entry_Open, XML'First);
         Header_End  : constant Natural := (if First_Entry > XML'First then First_Entry - 1 else XML'Last);
         Raw_CT      : constant String := Extract_Element (XML (XML'First .. Header_End), "title");
         Clean_CT    : String (1 .. Max_Source_Len);
         Clean_Len   : Natural;
         Dummy_Trk   : Natural;
      begin
         if Raw_CT'Length > 0 then
            Sanitize_Text (Raw_CT, Clean_CT, Clean_Len, Dummy_Trk);
            Copy_Bounded (Clean_CT (1 .. Clean_Len), Chan_Title, Chan_TLen);
         else
            Copy_Bounded (Fallback_Src, Chan_Title, Chan_TLen);
         end if;
         pragma Unreferenced (Dummy_Trk);
      end;

      while Pos <= XML'Last and then Item_Count < Max_Parsed_Items loop
         declare
            P_Start : constant Natural := Find_CI (XML, Entry_Open, Pos);
            P_End   : Natural;
         begin
            exit when P_Start = 0;
            P_End := Find_CI (XML, Entry_Close, P_Start + Entry_Open'Length);
            exit when P_End = 0;
            declare
               Block : constant String := XML (P_Start .. P_End + Entry_Close'Length - 1);
               It    : Feed_Item;
               Raw_T : constant String := Extract_Element (Block, "title");
               Raw_B : constant String :=
                 (if Is_Atom then
                    (if Extract_Element (Block, "content")'Length > 0
                     then Extract_Element (Block, "content")
                     else Extract_Element (Block, "summary"))
                  else
                    (if Extract_Element (Block, "description")'Length > 0
                     then Extract_Element (Block, "description")
                     else Extract_Element (Block, "content:encoded")));
               Raw_D : constant String :=
                 (if Is_Atom then Extract_Element (Block, "updated")
                  else Extract_Element (Block, "pubDate"));
               Raw_Dur : constant String := Extract_Element (Block, "itunes:duration");
               Trk_T, Trk_B : Natural := 0;
            begin
               Copy_Bounded (Chan_Title (1 .. Chan_TLen), It.Source_Name, It.Source_Len);
               Sanitize_Text (Raw_T, It.Title, It.Title_Len, Trk_T);
               Sanitize_Text (Raw_B, It.Body_Text, It.Body_Len, Trk_B);
               It.Blocked_Trackers := Trk_T + Trk_B;
               Copy_Bounded (Raw_D, It.Date_Text, It.Date_Len);

               --  Link extraction (Atom <link href="..."/> or RSS <link>...</link>)
               if Is_Atom then
                  declare
                     LP : constant Natural := Find_CI (Block, "<link", Block'First);
                  begin
                     if LP > 0 then
                        declare
                           GT : Natural := LP;
                        begin
                           while GT <= Block'Last and then Block (GT) /= '>' loop GT := GT + 1; end loop;
                           if GT <= Block'Last then
                              Copy_Bounded (Extract_Attr (Block (LP .. GT), "href"), It.Link_URL, It.Link_Len);
                           end if;
                        end;
                     end if;
                  end;
               else
                  Copy_Bounded (Extract_Element (Block, "link"), It.Link_URL, It.Link_Len);
               end if;

               --  Podcast <enclosure url="..." type="audio/..."/>
               declare
                  EP : constant Natural := Find_CI (Block, "<enclosure", Block'First);
               begin
                  if EP > 0 then
                     declare
                        GT : Natural := EP;
                     begin
                        while GT <= Block'Last and then Block (GT) /= '>' loop GT := GT + 1; end loop;
                        if GT <= Block'Last then
                           declare
                              Tag_S : constant String := Block (EP .. GT);
                              A_URL : constant String := Extract_Attr (Tag_S, "url");
                              A_Typ : constant String := Extract_Attr (Tag_S, "type");
                           begin
                              if A_URL'Length > 0 and then (A_Typ'Length = 0 or else Contains_CI (A_Typ, "audio")) then
                                 It.Kind := Src_Podcast;
                                 Copy_Bounded (A_URL, It.Audio_URL, It.Audio_Len);
                                 It.Duration_Secs := Parse_Duration_Text (Raw_Dur);
                              end if;
                           end;
                        end if;
                     end;
                  end if;
               end;

               Infer_Topic_Tags (It);
               if It.Title_Len > 0 then
                  Item_Count := Item_Count + 1;
                  Items (Item_Count) := It;
               end if;
            end;
            Pos := P_End + Entry_Close'Length;
         end;
      end loop;
   end Parse_Feed_XML;

   ---------------------------------------------------------------------------
   --  OPML 2.0 Import / Export
   ---------------------------------------------------------------------------
   procedure Parse_OPML
     (XML   : String;
      Feeds : out Subscription_Array;
      Count : out Natural)
   is
      Pos : Natural := XML'First;
   begin
      Feeds := [others => <>];
      Count := 0;
      while Pos <= XML'Last and then Count < Max_OPML_Feeds loop
         declare
            P : constant Natural := Find_CI (XML, "<outline", Pos);
            GT : Natural;
         begin
            exit when P = 0;
            GT := P + 8;
            while GT <= XML'Last and then XML (GT) /= '>' loop GT := GT + 1; end loop;
            exit when GT > XML'Last;
            declare
               Tag   : constant String := XML (P .. GT);
               URL   : constant String := Extract_Attr (Tag, "xmlUrl");
               Title : constant String :=
                 (if Extract_Attr (Tag, "title")'Length > 0
                  then Extract_Attr (Tag, "title")
                  else Extract_Attr (Tag, "text"));
               Cat   : constant String := Extract_Attr (Tag, "category");
            begin
               if URL'Length > 0 then
                  Count := Count + 1;
                  Copy_Bounded ((if Title'Length > 0 then Title else URL),
                                Feeds (Count).Title, Feeds (Count).Title_Len);
                  Copy_Bounded (URL, Feeds (Count).XML_URL, Feeds (Count).URL_Len);
                  Feeds (Count).Is_Podcast := Contains_CI (Cat, "podcast") or else Contains_CI (Title, "podcast");
                  Feeds (Count).Is_VIP := Contains_CI (Cat, "vip") or else Contains_CI (Cat, "security");
               end if;
            end;
            Pos := GT + 1;
         end;
      end loop;
   end Parse_OPML;

   function Format_OPML
     (Feeds : Subscription_Array;
      Count : Natural) return String
   is
      LF  : constant Character := ASCII.LF;
      Buf : String (1 .. 4096) := [others => ' '];
      Len : Natural := 0;
   begin
      Append_Text (Buf, Len, "<?xml version=""1.0"" encoding=""UTF-8""?>" & LF);
      Append_Text (Buf, Len, "<opml version=""2.0"">" & LF);
      Append_Text (Buf, Len, "  <head><title>CuBit Daily Brief &amp; Feeds</title></head>" & LF);
      Append_Text (Buf, Len, "  <body>" & LF);
      for I in 1 .. Natural'Min (Count, Max_OPML_Feeds) loop
         declare
            F : Subscription renames Feeds (I);
            Cat : constant String :=
              (if F.Is_Podcast then "podcast" elsif F.Is_VIP then "vip" else "rss");
         begin
            Append_Text (Buf, Len,
                         "    <outline type=""rss"" text=""" & F.Title (1 .. F.Title_Len) &
                         """ title=""" & F.Title (1 .. F.Title_Len) &
                         """ xmlUrl=""" & F.XML_URL (1 .. F.URL_Len) &
                         """ category=""" & Cat & """/>" & LF);
         end;
      end loop;
      Append_Text (Buf, Len, "  </body>" & LF & "</opml>" & LF);
      return Buf (1 .. Len);
   end Format_OPML;

   ---------------------------------------------------------------------------
   --  Private On-Device Interest Engine
   ---------------------------------------------------------------------------
   procedure Adjust_Topic (P : in out Interest_Profile; Topic : String; Delta_Tenths : Integer) is
   begin
      if Topic'Length = 0 then
         return;
      end if;
      for I in 1 .. P.Count loop
         if P.Weights (I).Len = Topic'Length
           and then Starts_With_CI (P.Weights (I).Topic (1 .. P.Weights (I).Len), Topic)
         then
            P.Weights (I).Tenths := Integer'Max (-60, Integer'Min (80, P.Weights (I).Tenths + Delta_Tenths));
            return;
         end if;
      end loop;
      if P.Count < Max_Topics then
         P.Count := P.Count + 1;
         Copy_Bounded (Topic, P.Weights (P.Count).Topic, P.Weights (P.Count).Len);
         P.Weights (P.Count).Tenths := Integer'Max (-60, Integer'Min (80, Delta_Tenths));
      end if;
   end Adjust_Topic;

   procedure Init_Interest_Profile (P : out Interest_Profile) is
   begin
      P := (others => <>);
      Adjust_Topic (P, "Security", 42);
      Adjust_Topic (P, "SPARK/Ada", 38);
      Adjust_Topic (P, "Post-Quantum", 35);
      Adjust_Topic (P, "Systems", 28);
      Adjust_Topic (P, "Podcast", 24);
   end Init_Interest_Profile;

   function Score_Item
     (P    : Interest_Profile;
      Item : Feed_Item) return Natural
   is
      Score : Integer := 46;
   begin
      if Item.Is_VIP then
         Score := Score + 14;
      end if;
      if Item.Kind in Src_Mail | Src_Signal | Src_Notes then
         Score := Score + 12;
      end if;
      for K in 1 .. Item.Tag_Count loop
         declare
            T : constant String := Item.Tags (K).Data (1 .. Item.Tags (K).Len);
         begin
            for W in 1 .. P.Count loop
               if P.Weights (W).Len = T'Length
                 and then Starts_With_CI (P.Weights (W).Topic (1 .. P.Weights (W).Len), T)
               then
                  Score := Score + (P.Weights (W).Tenths * 4) / 10;
               end if;
            end loop;
         end;
      end loop;
      case Item.Vote is
         when Vote_Interesting => Score := Score + 14;
         when Vote_Less        => Score := Score - 32;
         when Vote_None        => null;
      end case;
      return Natural (Integer'Max (5, Integer'Min (98, Score)));
   end Score_Item;

   procedure Record_Feedback
     (P    : in out Interest_Profile;
      Item : in out Feed_Item;
      Vote : Feedback_State)
   is
      Step : constant Integer :=
        (case Vote is
            when Vote_Interesting => 12,
            when Vote_Less        => -14,
            when Vote_None        => 0);
   begin
      Item.Vote := Vote;
      for K in 1 .. Item.Tag_Count loop
         Adjust_Topic (P, Item.Tags (K).Data (1 .. Item.Tags (K).Len), Step);
      end loop;
      Item.Score_Pct := Score_Item (P, Item);
   end Record_Feedback;

   function Format_Top_Affinities (P : Interest_Profile) return String is
      Buf   : String (1 .. 160) := [others => ' '];
      Len   : Natural := 0;
      Used  : array (1 .. Max_Topics) of Boolean := [others => False];
      Shown : Natural := 0;
   begin
      for Pass in 1 .. 3 loop
         declare
            Best_Idx : Natural := 0;
            Best_Val : Integer := -999;
         begin
            for I in 1 .. P.Count loop
               if not Used (I) and then P.Weights (I).Tenths > Best_Val then
                  Best_Val := P.Weights (I).Tenths;
                  Best_Idx := I;
               end if;
            end loop;
            exit when Best_Idx = 0 or else Best_Val <= 0;
            Used (Best_Idx) := True;
            if Shown > 0 then
               Append_Text (Buf, Len, "   |   ");
            end if;
            declare
               Whole : constant Natural := Natural (Best_Val / 10);
               Frac  : constant Natural := Natural (Best_Val mod 10);
            begin
               Append_Text (Buf, Len,
                            P.Weights (Best_Idx).Topic (1 .. P.Weights (Best_Idx).Len) &
                            " (+" & Trim_Img (Whole) & "." & Trim_Img (Frac) & ")");
            end;
            Shown := Shown + 1;
         end;
      end loop;
      return Buf (1 .. Len);
   end Format_Top_Affinities;

   function Format_Duration (Secs : Natural) return String is
      H : constant Natural := Secs / 3600;
      M : constant Natural := (Secs mod 3600) / 60;
      S : constant Natural := Secs mod 60;
      function Two (N : Natural) return String is
        ((if N < 10 then "0" else "") & Trim_Img (N));
   begin
      if H > 0 then
         return Trim_Img (H) & ":" & Two (M) & ":" & Two (S);
      else
         return Two (M) & ":" & Two (S);
      end if;
   end Format_Duration;

   ---------------------------------------------------------------------------
   --  Printable US-Letter PDF 1.4 Morning Edition Newspaper Generator
   --  Compatible with CuBit docs.app (CuBit.Document.Load_PDF) & PDF readers
   ---------------------------------------------------------------------------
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
      OK            : out Boolean)
   is
      LF : constant Character := ASCII.LF;
      Stream : String (1 .. 14_336) := [others => ' '];
      S_Len  : Natural := 0;

      procedure Emit_S (Text : String) is
      begin
         Append_Text (Stream, S_Len, Text);
      end Emit_S;

      function PDF_Escape (Text : String) return String is
         Buf : String (1 .. 256) := [others => ' '];
         L   : Natural := 0;
      begin
         for C of Text loop
            exit when L + 2 >= Buf'Length;
            if C in '(' | ')' | '\' then
               Append_Char (Buf, L, '\');
               Append_Char (Buf, L, C);
            elsif C in ' ' .. '~' then
               Append_Char (Buf, L, C);
            else
               Append_Char (Buf, L, ' ');
            end if;
         end loop;
         return Buf (1 .. L);
      end PDF_Escape;

      procedure Draw_Text_Line
        (Font : String; Size : Positive; X, Y : Natural; Text : String)
      is
      begin
         Emit_S ("BT /" & Font & " " & Trim_Img (Size) & " Tf " &
                 Trim_Img (X) & " " & Trim_Img (Y) & " Td (" &
                 PDF_Escape (Text) & ") Tj ET" & LF);
      end Draw_Text_Line;

      procedure Draw_Wrapped_Column
        (Font    : String;
         Size    : Positive;
         X       : Natural;
         Start_Y : Natural;
         Max_Ch  : Positive;
         Max_Lns : Positive;
         Lead    : Positive;
         Text    : String;
         End_Y   : out Natural)
      is
         Y   : Integer := Integer (Start_Y);
         Pos : Natural := Text'First;
         Lns : Natural := 0;
      begin
         while Pos <= Text'Last and then Lns < Max_Lns and then Y > 54 loop
            while Pos <= Text'Last and then Text (Pos) in ' ' | ASCII.CR | ASCII.LF loop
               Pos := Pos + 1;
            end loop;
            exit when Pos > Text'Last;
            declare
               Limit : constant Natural := Natural'Min (Text'Last, Pos + Max_Ch - 1);
               Stop  : Natural := Limit;
            begin
               if Stop < Text'Last then
                  declare
                     Sp : Natural := Stop;
                  begin
                     while Sp > Pos and then Text (Sp) /= ' ' loop Sp := Sp - 1; end loop;
                     if Sp > Pos then Stop := Sp - 1; end if;
                  end;
               end if;
               Draw_Text_Line (Font, Size, X, Natural (Y), Text (Pos .. Stop));
               Y := Y - Integer (Lead);
               Lns := Lns + 1;
               Pos := Stop + 1;
            end;
         end loop;
         End_Y := (if Y > 0 then Natural (Y) else 0);
      end Draw_Wrapped_Column;

      procedure Put_PDF_Str (Text : String; Pos : in out Natural) is
      begin
         for C of Text loop
            if Pos < PDF_Out'Last then
               Pos := Pos + 1;
               PDF_Out (Pos) := Character'Pos (C);
            end if;
         end loop;
      end Put_PDF_Str;

      function Pad10 (N : Natural) return String is
         Img : constant String := Trim_Img (N);
         Res : String (1 .. 10) := [others => '0'];
      begin
         if Img'Length <= 10 then
            Res (11 - Img'Length .. 10) := Img;
         end if;
         return Res;
      end Pad10;

      Offsets : array (1 .. 7) of Natural := [others => 0];
      Pos     : Natural := 0;
      XRef_At : Natural := 0;
      Y_Left  : Natural := 548;
      Y_Right : Natural := 548;
      Y_Next  : Natural := 0;
   begin
      PDF_Out := [others => 0];
      PDF_Len := 0;
      OK := False;

      --  1. Build US Letter (612 x 792 pt) broadsheet content stream.
      --  Masthead rules & title
      Emit_S ("0.15 0.18 0.24 RG 2.0 w 42 756 m 570 756 l S" & LF);
      Emit_S ("0.15 0.18 0.24 RG 0.6 w 42 752 m 570 752 l S" & LF);
      Draw_Text_Line ("F1", 22, 130, 728, Edition_Title);
      Draw_Text_Line ("F2", 10, 42, 712, Dateline & "   |   " & Weather_Line & "   |   Zero Trackers / Local-Only");
      Emit_S ("0.15 0.18 0.24 RG 1.2 w 42 704 m 570 704 l S" & LF);

      --  Shaded "AT A GLANCE" Executive Summary box
      Emit_S ("0.93 0.95 0.98 rg 42 626 528 70 re f" & LF);
      Emit_S ("0.65 0.72 0.82 RG 0.7 w 42 626 528 70 re S" & LF);
      Emit_S ("0.12 0.14 0.18 rg" & LF);
      Draw_Text_Line ("F3", 10, 52, 682, "AT A GLANCE — MORNING EXECUTIVE BRIEFING");
      Draw_Text_Line ("F2", 9, 52, 666, "* " & Bullet_1);
      Draw_Text_Line ("F2", 9, 52, 652, "* " & Bullet_2);
      Draw_Text_Line ("F2", 9, 52, 638, "* " & Bullet_3);

      --  Lead Story Hero Block (Item 1)
      if Item_Count >= 1 then
         Draw_Text_Line ("F3", 8, 42, 608, "LEAD STORY  |  " &
                         Items (1).Source_Name (1 .. Items (1).Source_Len) &
                         "  (" & Trim_Img (Items (1).Score_Pct) & "% match)");
         Draw_Text_Line ("F1", 15, 42, 590, Items (1).Title (1 .. Items (1).Title_Len));
         Draw_Wrapped_Column ("F2", 10, 42, 574, 88, 2, 13,
                              Items (1).Body_Text (1 .. Items (1).Body_Len), Y_Next);
         Emit_S ("0.70 0.74 0.80 RG 0.6 w 42 544 m 570 544 l S" & LF);
         Y_Left := 526;
         Y_Right := 526;
      end if;

      --  Vertical column rule (center at X=306)
      Emit_S ("0.75 0.78 0.83 RG 0.6 w 306 60 m 306 538 l S" & LF);

      --  2-Column Broadsheet Articles (Items 2 .. 7)
      Draw_Text_Line ("F3", 9, 42, Y_Left, "TOP STORIES & ADVISORIES");
      Y_Left := Y_Left - 18;
      Draw_Text_Line ("F3", 9, 318, Y_Right, "COMMS, PODCASTS & ACTION");
      Y_Right := Y_Right - 18;

      for I in 2 .. Natural'Min (Item_Count, 7) loop
         declare
            It : Feed_Item renames Items (I);
            In_Right : constant Boolean :=
              It.Kind in Src_Mail | Src_Signal | Src_Notes | Src_Podcast;
            Col_X : constant Natural := (if In_Right then 318 else 42);
            Cur_Y : Natural := (if In_Right then Y_Right else Y_Left);
         begin
            if Cur_Y > 110 then
               Draw_Text_Line ("F3", 8, Col_X, Cur_Y,
                               Source_Badge_Label (It.Kind) & "  -  " &
                               It.Source_Name (1 .. It.Source_Len) & "  (" &
                               Trim_Img (It.Score_Pct) & "%)");
               Cur_Y := Cur_Y - 13;
               Draw_Wrapped_Column ("F1", 11, Col_X, Cur_Y, 42, 2, 13,
                                    It.Title (1 .. It.Title_Len), Y_Next);
               Cur_Y := Y_Next - 2;
               Draw_Wrapped_Column ("F2", 9, Col_X, Cur_Y, 48, 4, 12,
                                    It.Body_Text (1 .. It.Body_Len), Y_Next);
               Cur_Y := Y_Next - 12;
               if In_Right then
                  Y_Right := Cur_Y;
               else
                  Y_Left := Cur_Y;
               end if;
            end if;
         end;
      end loop;

      --  Footer
      Emit_S ("0.70 0.74 0.80 RG 0.6 w 42 50 m 570 50 l S" & LF);
      Draw_Text_Line ("F2", 8, 42, 36,
                      "Printed by CuBit Daily Brief & Feeds (feeds.app)  |  Zero-Exec Sandbox  |  Page 1 of 1");

      --  2. Emit valid PDF 1.4 objects + exact byte-offset xref table.
      Put_PDF_Str ("%PDF-1.4" & LF, Pos);

      Offsets (1) := Pos;
      Put_PDF_Str ("1 0 obj" & LF & "<< /Type /Catalog /Pages 2 0 R >>" & LF & "endobj" & LF, Pos);

      Offsets (2) := Pos;
      Put_PDF_Str ("2 0 obj" & LF & "<< /Type /Pages /Kids [3 0 R] /Count 1 >>" & LF & "endobj" & LF, Pos);

      Offsets (3) := Pos;
      Put_PDF_Str ("3 0 obj" & LF &
                   "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] " &
                   "/Resources << /Font << /F1 4 0 R /F2 5 0 R /F3 6 0 R >> >> " &
                   "/Contents 7 0 R >>" & LF & "endobj" & LF, Pos);

      Offsets (4) := Pos;
      Put_PDF_Str ("4 0 obj" & LF & "<< /Type /Font /Subtype /Type1 /BaseFont /Times-Bold >>" & LF & "endobj" & LF, Pos);

      Offsets (5) := Pos;
      Put_PDF_Str ("5 0 obj" & LF & "<< /Type /Font /Subtype /Type1 /BaseFont /Times-Roman >>" & LF & "endobj" & LF, Pos);

      Offsets (6) := Pos;
      Put_PDF_Str ("6 0 obj" & LF & "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica-Bold >>" & LF & "endobj" & LF, Pos);

      Offsets (7) := Pos;
      Put_PDF_Str ("7 0 obj" & LF & "<< /Length " & Trim_Img (S_Len) & " >>" & LF &
                   "stream" & LF & Stream (1 .. S_Len) & "endstream" & LF & "endobj" & LF, Pos);

      XRef_At := Pos;
      Put_PDF_Str ("xref" & LF & "0 8" & LF & "0000000000 65535 f " & LF, Pos);
      for I in 1 .. 7 loop
         Put_PDF_Str (Pad10 (Offsets (I)) & " 00000 n " & LF, Pos);
      end loop;
      Put_PDF_Str ("trailer" & LF & "<< /Size 8 /Root 1 0 R >>" & LF &
                   "startxref" & LF & Trim_Img (XRef_At) & LF & "%%EOF" & LF, Pos);

      PDF_Len := Pos;
      OK := PDF_Len > 200 and then PDF_Len < PDF_Out'Length;
   end Generate_Newspaper_PDF;

   function Source_Badge_Label (Kind : Source_Kind) return String is
     (case Kind is
         when Src_RSS     => "RSS",
         when Src_Podcast => "Podcast",
         when Src_Mail    => "Mail",
         when Src_Signal  => "Signal",
         when Src_Notes   => "Notes",
         when Src_Weather => "Weather");

end CuBit.Feeds;
