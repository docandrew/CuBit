------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Feeds_CCL RPC dispatcher for com.cubit-os.feeds.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Feeds;

package body Feeds_CCL is
   package FM renames Feeds_Model;
   package CF renames CuBit.Feeds;

   function Trim (S : String) return String is
      A : Natural := S'First;
      B : Natural := S'Last;
   begin
      while A <= B and then S (A) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop A := A + 1; end loop;
      while B >= A and then S (B) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop B := B - 1; end loop;
      return (if A <= B then S (A .. B) else "");
   end Trim;

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length
      and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   procedure Parse_Nat (S : String; Val : out Natural; OK : out Boolean) is
      Acc : Natural := 0;
   begin
      Val := 0;
      OK := False;
      if S'Length = 0 then return; end if;
      for C of S loop
         if C not in '0' .. '9' or else Acc > 100_000 then return; end if;
         Acc := Acc * 10 + (Character'Pos (C) - Character'Pos ('0'));
      end loop;
      Val := Acc;
      OK := True;
   end Parse_Nat;

   procedure Put_Resp (Dst : out String; Len : out Natural; Text : String) is
      N : constant Natural := Natural'Min (Dst'Length, Text'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Text (Text'First .. Text'First + N - 1);
      end if;
      Len := N;
   end Put_Resp;

   function Updates_Outlet_Payload (M : FM.App_State) return String is
   begin
      return
        "(feeds-updates" &
        " (unread " & Trim (Natural'Image (FM.Total_Unread (M))) & ")" &
        " (subscriptions " & Trim (Natural'Image (M.Sub_Count)) & ")" &
        " (vip-alerts " & (if M.VIP_Alerts then "true" else "false") & ")" &
        " (pdf-bytes " & Trim (Natural'Image (M.Last_PDF_Bytes)) & ")" &
        " (affinities """ & CF.Format_Top_Affinities (M.Profile) & """)" &
        " (may-launch none))";
   end Updates_Outlet_Payload;

   procedure Dispatch
     (M        : in out FM.App_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean)
   is
      Req : constant String := Trim (Request);
   begin
      Changed := False;

      if Req = "feeds.status" then
         Put_Resp (Response, Resp_Len, Updates_Outlet_Payload (M));
         return;

      elsif Req = "feeds.brief" then
         Put_Resp
           (Response, Resp_Len,
            "(briefing (weather """ & M.Weather_Text (1 .. M.Weather_Len) & """)" &
            " (b1 """ & M.Bullet_1 (1 .. M.Bullet_1_Len) & """)" &
            " (b2 """ & M.Bullet_2 (1 .. M.Bullet_2_Len) & """)" &
            " (b3 """ & M.Bullet_3 (1 .. M.Bullet_3_Len) & """))");
         return;

      elsif Req = "feeds.list" then
         declare
            Buf : String (1 .. 1024) := [others => ' '];
            Len : Natural := 0;
            procedure App (T : String) is
               N : constant Natural := Natural'Min (Buf'Length - Len, T'Length);
            begin
               if N > 0 then
                  Buf (Len + 1 .. Len + N) := T (T'First .. T'First + N - 1);
                  Len := Len + N;
               end if;
            end App;
         begin
            App ("(items");
            for I in 1 .. M.Visible_Count loop
               declare
                  It : CF.Feed_Item renames M.Items (M.Visible_IDs (I));
               begin
                  App (" (" & Trim (Natural'Image (M.Visible_IDs (I))) & " " &
                       CF.Source_Badge_Label (It.Kind) & " " &
                       Trim (Natural'Image (It.Score_Pct)) & "% """ &
                       It.Title (1 .. It.Title_Len) & """)");
               end;
            end loop;
            App (")");
            Put_Resp (Response, Resp_Len, Buf (1 .. Len));
         end;
         return;

      elsif Starts_With (Req, "feeds.search ") then
         FM.Set_Search (M, Trim (Req (Req'First + 13 .. Req'Last)));
         Changed := True;
         Put_Resp (Response, Resp_Len,
                   "(ok matches " & Trim (Natural'Image (M.Visible_Count)) & ")");
         return;

      elsif Starts_With (Req, "feeds.subscribe ") then
         declare
            Args : constant String := Trim (Req (Req'First + 16 .. Req'Last));
            Bar  : Natural := 0;
            Added : Boolean := False;
         begin
            for I in Args'Range loop
               if Args (I) = '|' then Bar := I; exit; end if;
            end loop;
            if Bar > Args'First and then Bar < Args'Last then
               FM.Subscribe (M, Trim (Args (Args'First .. Bar - 1)),
                             Trim (Args (Bar + 1 .. Args'Last)), False, Added);
            end if;
            Changed := Added;
            Put_Resp (Response, Resp_Len, (if Added then "(ok subscribed)" else "(err expected title|url)"));
         end;
         return;

      elsif Starts_With (Req, "feeds.rate ") then
         declare
            Args : constant String := Trim (Req (Req'First + 11 .. Req'Last));
            Bar  : Natural := 0;
            Idx  : Natural := 0;
            OK_I : Boolean := False;
         begin
            for I in Args'Range loop
               if Args (I) = '|' then Bar := I; exit; end if;
            end loop;
            if Bar > Args'First and then Bar < Args'Last then
               Parse_Nat (Trim (Args (Args'First .. Bar - 1)), Idx, OK_I);
               if OK_I and then Idx in 1 .. M.Item_Count then
                  declare
                     Mode : constant String := Trim (Args (Bar + 1 .. Args'Last));
                  begin
                     FM.Select_Item (M, Idx);
                     if Mode = "interesting" then
                        FM.Vote_Selected (M, CF.Vote_Interesting);
                        Changed := True;
                        Put_Resp (Response, Resp_Len,
                                  "(ok rated interesting affinities=""" &
                                  CF.Format_Top_Affinities (M.Profile) & """)");
                        return;
                     elsif Mode = "less" then
                        FM.Vote_Selected (M, CF.Vote_Less);
                        Changed := True;
                        Put_Resp (Response, Resp_Len,
                                  "(ok rated less affinities=""" &
                                  CF.Format_Top_Affinities (M.Profile) & """)");
                        return;
                     end if;
                  end;
               end if;
            end if;
            Put_Resp (Response, Resp_Len, "(err expected id|interesting|less)");
         end;
         return;

      elsif Req = "feeds.export-opml" then
         Put_Resp (Response, Resp_Len, CF.Format_OPML (M.Subscriptions, M.Sub_Count));
         return;

      elsif Req = "feeds.export-pdf" then
         declare
            Buf : CF.Byte_Array (1 .. 16_384);
            Len : Natural := 0;
            OK  : Boolean := False;
         begin
            FM.Export_Newspaper_PDF (M, Buf, Len, OK);
            Changed := OK;
            Put_Resp (Response, Resp_Len,
                      (if OK then "(ok pdf-bytes " & Trim (Natural'Image (Len)) & ")"
                       else "(err pdf-export-failed)"));
         end;
         return;

      elsif Starts_With (Req, "feeds.play ") then
         declare
            Arg : constant String := Trim (Req (Req'First + 11 .. Req'Last));
         begin
            if Arg = "toggle" then
               FM.Toggle_Podcast_Play (M);
            elsif Arg = "speed" then
               FM.Cycle_Podcast_Speed (M);
            end if;
            Changed := True;
            Put_Resp (Response, Resp_Len,
                      "(ok playing=" & (if M.Podcast_Playing then "true" else "false") &
                      " speed=" & FM.Speed_Label (M.Podcast_Speed) & ")");
         end;
         return;

      elsif Starts_With (Req, "feeds.alerts ") then
         declare
            Arg : constant String := Trim (Req (Req'First + 13 .. Req'Last));
         begin
            if Arg = "vip" or else Arg = "on" then
               FM.Set_VIP_Alerts (M, True);
               Changed := True;
               Put_Resp (Response, Resp_Len, "(ok alerts vip)");
            elsif Arg = "off" then
               FM.Set_VIP_Alerts (M, False);
               Changed := True;
               Put_Resp (Response, Resp_Len, "(ok alerts off)");
            else
               Put_Resp (Response, Resp_Len, "(err expected vip|off)");
            end if;
         end;
         return;

      elsif Starts_With (Req, "feeds.set-briefing ") then
         --  Local LLM (ML-001) hook: feeds.set-briefing b1|b2|b3
         declare
            Args : constant String := Trim (Req (Req'First + 19 .. Req'Last));
            P1, P2 : Natural := 0;
         begin
            for I in Args'Range loop
               if Args (I) = '|' then
                  if P1 = 0 then P1 := I;
                  elsif P2 = 0 then P2 := I; exit;
                  end if;
               end if;
            end loop;
            if P1 > Args'First and then P2 > P1 + 1 and then P2 < Args'Last then
               FM.Set_LLM_Briefing
                 (M,
                  Trim (Args (Args'First .. P1 - 1)),
                  Trim (Args (P1 + 1 .. P2 - 1)),
                  Trim (Args (P2 + 1 .. Args'Last)));
               Changed := True;
               Put_Resp (Response, Resp_Len, "(ok llm-briefing-updated)");
            else
               Put_Resp (Response, Resp_Len, "(err expected b1|b2|b3)");
            end if;
         end;
         return;
      end if;

      Put_Resp (Response, Resp_Len, "(err unknown-op)");
   end Dispatch;

end Feeds_CCL;
