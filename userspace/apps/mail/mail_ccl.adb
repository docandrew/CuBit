------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Mail_CCL RPC dispatcher for com.cubit-os.mail.
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Mail;

package body Mail_CCL is
   package MM renames Mail_Model;
   package CM renames CuBit.Mail;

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
      if S'Length = 0 then
         return;
      end if;
      for C of S loop
         if C not in '0' .. '9' or else Acc > 100_000 then
            return;
         end if;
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

   function Events_Outlet_Payload (M : MM.App_State) return String is
   begin
      return
        "(mail-events" &
        " (unread " & Trim (MM.Email_Count'Image (MM.Total_Unread (M))) & ")" &
        " (quarantine " & Trim (MM.Email_Count'Image (MM.Mailbox_Count (M, MM.Box_Quarantine))) & ")" &
        " (contacts " & Trim (MM.Contact_Count_Type'Image (M.Contact_Count)) & ")" &
        " (alerts " & (if M.Alerts_Enabled then "true" else "false") & ")" &
        " (vault-aes256gcm " & (if M.Vault_Sealed then "sealed" else "unsealed") & ")" &
        " (may-launch none))";
   end Events_Outlet_Payload;

   procedure Dispatch
     (M        : in out MM.App_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean)
   is
      Req : constant String := Trim (Request);
   begin
      Changed := False;

      if Req = "mail.status" then
         Put_Resp (Response, Resp_Len, Events_Outlet_Payload (M));
         return;

      elsif Req = "mail.inbox" then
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
            App ("(inbox");
            for I in 1 .. M.Visible_Count loop
               if M.Visible_IDs (I) in 1 .. M.Thread_Count then
                  declare
                     T : MM.Thread_Item renames M.Threads (M.Visible_IDs (I));
                  begin
                     App (" (" & Trim (MM.Email_Index'Image (T.ID)) & " """ &
                          T.Parsed.From_Name (1 .. T.Parsed.From_Name_Len) & """ """ &
                          T.Parsed.Subject (1 .. T.Parsed.Subject_Len) & """ " &
                          CM.Verdict_Label (T.Parsed.Verdict) & ")");
                  end;
               end if;
            end loop;
            App (")");
            Put_Resp (Response, Resp_Len, Buf (1 .. Len));
         end;
         return;

      elsif Starts_With (Req, "mail.search ") then
         MM.Set_Search (M, Trim (Req (Req'First + 12 .. Req'Last)));
         Changed := True;
         Put_Resp (Response, Resp_Len,
                   "(ok matches " & Trim (MM.Visible_Count_Type'Image (M.Visible_Count)) & ")");
         return;

      elsif Starts_With (Req, "mail.read ") then
         declare
            Idx : Natural := 0;
            OK  : Boolean := False;
         begin
            Parse_Nat (Trim (Req (Req'First + 10 .. Req'Last)), Idx, OK);
            if OK and then Idx in 1 .. Natural (M.Thread_Count) then
               declare
                  E_Idx : constant MM.Email_Index := MM.Email_Index (Idx);
               begin
                  MM.Select_Thread (M, E_Idx);
                  Changed := True;
                  declare
                     T : MM.Thread_Item renames M.Threads (E_Idx);
                  begin
                     Put_Resp (Response, Resp_Len,
                               "(thread """ & T.Parsed.Subject (1 .. T.Parsed.Subject_Len) &
                               """ verdict=""" & CM.Verdict_Label (T.Parsed.Verdict) &
                               """ trackers-blocked=" & Trim (Natural'Image (T.Parsed.Blocked_Trackers)) &
                               " links=" & Trim (Natural'Image (T.Parsed.Link_Count)) & ")");
                  end;
               end;
            else
               Put_Resp (Response, Resp_Len, "(err invalid-thread)");
            end if;
         end;
         return;

      elsif Starts_With (Req, "mail.send ") then
         declare
            Args : constant String := Trim (Req (Req'First + 10 .. Req'Last));
            P1, P2 : Natural := 0;
            Sent : Boolean := False;
         begin
            for I in Args'Range loop
               if Args (I) = '|' then
                  if P1 = 0 then P1 := I;
                  elsif P2 = 0 then P2 := I; exit;
                  end if;
               end if;
            end loop;
            if P1 > Args'First and then P2 > P1 + 1 and then P2 < Args'Last then
               MM.Send_Composed
                 (M,
                  Trim (Args (Args'First .. P1 - 1)),
                  Trim (Args (P1 + 1 .. P2 - 1)),
                  Trim (Args (P2 + 1 .. Args'Last)),
                  Sent);
            else
               MM.Send_Quick_Reply (M, Args, Sent);
            end if;
            Changed := Sent;
            Put_Resp (Response, Resp_Len, (if Sent then "(ok sent)" else "(err send-failed)"));
         end;
         return;

      elsif Req = "mail.archive" then
         MM.Archive_Selected (M);
         Changed := True;
         Put_Resp (Response, Resp_Len, "(ok archived)");
         return;

      elsif Req = "mail.quarantine" then
         MM.Quarantine_Selected (M);
         Changed := True;
         Put_Resp (Response, Resp_Len, "(ok quarantined)");
         return;

      elsif Starts_With (Req, "mail.inspect-link ") then
         declare
            URL : constant String := Trim (Req (Req'First + 18 .. Req'Last));
            L   : constant CM.Inspected_Link := CM.Inspect_Link (URL);
         begin
            Put_Resp (Response, Resp_Len,
                      "(link host=""" & L.Host (1 .. L.Host_Len) &
                      """ risk=""" & CM.Risk_Label (L.Risk) &
                      """ summary=""" & L.Summary (1 .. L.Summary_Len) & """)");
         end;
         return;

      elsif Req = "mail.contacts" then
         declare
            Buf : String (1 .. 512) := [others => ' '];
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
            App ("(contacts");
            for I in 1 .. M.Contact_Count loop
               App (" (""" & M.Contacts (I).Name (1 .. M.Contacts (I).Name_Len) &
                    """ """ & M.Contacts (I).Email (1 .. M.Contacts (I).Email_Len) & """)");
            end loop;
            App (")");
            Put_Resp (Response, Resp_Len, Buf (1 .. Len));
         end;
         return;

      elsif Starts_With (Req, "mail.alerts ") then
         declare
            Arg : constant String := Trim (Req (Req'First + 12 .. Req'Last));
         begin
            if Arg = "on" then
               MM.Set_Alerts (M, True);
               Changed := True;
               Put_Resp (Response, Resp_Len, "(ok alerts on)");
            elsif Arg = "off" then
               MM.Set_Alerts (M, False);
               Changed := True;
               Put_Resp (Response, Resp_Len, "(ok alerts off)");
            else
               Put_Resp (Response, Resp_Len, "(err expected on|off)");
            end if;
         end;
         return;

      elsif Starts_With (Req, "mail.classify ") then
         --  Local LLM/ML triage hook: mail.classify <id>|<category>|<note>
         declare
            Args : constant String := Trim (Req (Req'First + 14 .. Req'Last));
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
               declare
                  Idx      : Natural := 0;
                  OK_Idx   : Boolean := False;
                  Cat_Name : constant String := Trim (Args (P1 + 1 .. P2 - 1));
                  Note     : constant String := Trim (Args (P2 + 1 .. Args'Last));
                  Cat      : CM.Triage_Category := CM.Cat_Primary;
               begin
                  Parse_Nat (Trim (Args (Args'First .. P1 - 1)), Idx, OK_Idx);
                  if not OK_Idx or else Idx not in 1 .. Natural (M.Thread_Count) then
                     Put_Resp (Response, Resp_Len, "(err invalid-classify-args)");
                     return;
                  end if;
                  if Cat_Name = "vip" then Cat := CM.Cat_VIP;
                  elsif Cat_Name = "action" then Cat := CM.Cat_Action_Required;
                  elsif Cat_Name = "receipt" then Cat := CM.Cat_Receipt;
                  elsif Cat_Name = "newsletter" then Cat := CM.Cat_Newsletter;
                  elsif Cat_Name = "phish" then Cat := CM.Cat_Phishing_Risk;
                  end if;
                  MM.Apply_Local_Classification (M, MM.Email_Index (Idx), Cat, Note);
                  Changed := True;
                  Put_Resp (Response, Resp_Len, "(ok classified " & CM.Category_Label (Cat) & ")");
               end;
            else
               Put_Resp (Response, Resp_Len, "(err expected id|category|note)");
            end if;
         end;
         return;
      end if;

      Put_Resp (Response, Resp_Len, "(err unknown-op)");
   end Dispatch;

end Mail_CCL;
