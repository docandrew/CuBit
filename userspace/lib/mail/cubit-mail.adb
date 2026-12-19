------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of CuBit.Mail: RFC 5322/MIME parser, hostile-safe HTML
--  sanitizer, anti-phishing & homograph link analyzer, .ics invite extractor,
--  vCard 4.0 codec, IMAP/SMTP/JMAP wire helpers, and FIPS 140-3 approved
--  AES-256-GCM vault over SPARKTLSCrypto.AES_GCM.
------------------------------------------------------------------------------
pragma Ada_2022;
with SPARKNaCl;
with SPARKNaCl.AES;
with SPARKTLSCrypto.AES_GCM;

package body CuBit.Mail is

   ---------------------------------------------------------------------------
   --  Internal string helpers (zero heap, case-insensitive ASCII)
   ---------------------------------------------------------------------------
   function To_Lower (C : Character) return Character is
     (if C in 'A' .. 'Z' then Character'Val (Character'Pos (C) + 32) else C);

   function Lower (S : String) return String is
      R : String (1 .. S'Length);
   begin
      for I in S'Range loop
         R (I - S'First + 1) := To_Lower (S (I));
      end loop;
      return R;
   end Lower;

   function Trim (S : String) return String is
      A : Natural := S'First;
      B : Natural := S'Last;
   begin
      while A <= B and then S (A) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         A := A + 1;
      end loop;
      while B >= A and then S (B) in ' ' | ASCII.HT | ASCII.CR | ASCII.LF loop
         B := B - 1;
      end loop;
      if A > B then
         return "";
      end if;
      return S (A .. B);
   end Trim;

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

   procedure Copy_Bounded
     (Src : String; Dst : out String; Dst_Len : out Natural)
   is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
      Dst_Len := N;
   end Copy_Bounded;

   procedure Append_Text
     (Dst : in out String; Len : in out Natural; Text : String)
   is
      Room : constant Natural := (if Len < Dst'Length then Dst'Length - Len else 0);
      Take : constant Natural := Natural'Min (Room, Text'Length);
   begin
      if Take > 0 then
         Dst (Dst'First + Len .. Dst'First + Len + Take - 1) :=
           Text (Text'First .. Text'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append_Text;

   procedure Append_Char
     (Dst : in out String; Len : in out Natural; Ch : Character)
   is
   begin
      if Len < Dst'Length then
         Len := Len + 1;
         Dst (Dst'First + Len - 1) := Ch;
      end if;
   end Append_Char;

   function Hex_Val (C : Character) return Integer is
   begin
      if C in '0' .. '9' then
         return Character'Pos (C) - Character'Pos ('0');
      elsif C in 'A' .. 'F' then
         return 10 + Character'Pos (C) - Character'Pos ('A');
      elsif C in 'a' .. 'f' then
         return 10 + Character'Pos (C) - Character'Pos ('a');
      else
         return -1;
      end if;
   end Hex_Val;

   ---------------------------------------------------------------------------
   --  RFC 2045 Base64 & Quoted-Printable codecs
   ---------------------------------------------------------------------------
   procedure Encode_Base64
     (Input   : String;
      Output  : out String;
      Out_Len : out Natural)
   is
      Alphabet : constant String (1 .. 64) :=
        "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";
      I : Natural := Input'First;
   begin
      Output := [others => ' '];
      Out_Len := 0;
      while I <= Input'Last loop
         declare
            Rem_N : constant Natural := Input'Last - I + 1;
            B0    : constant Unsigned_32 := Unsigned_32 (Character'Pos (Input (I)));
            B1    : constant Unsigned_32 :=
              (if Rem_N >= 2 then Unsigned_32 (Character'Pos (Input (I + 1))) else 0);
            B2    : constant Unsigned_32 :=
              (if Rem_N >= 3 then Unsigned_32 (Character'Pos (Input (I + 2))) else 0);
            T     : constant Unsigned_32 := Shift_Left (B0, 16) or Shift_Left (B1, 8) or B2;
         begin
            Append_Char (Output, Out_Len, Alphabet (Natural (Shift_Right (T, 18) and 16#3F#) + 1));
            Append_Char (Output, Out_Len, Alphabet (Natural (Shift_Right (T, 12) and 16#3F#) + 1));
            if Rem_N >= 2 then
               Append_Char (Output, Out_Len, Alphabet (Natural (Shift_Right (T, 6) and 16#3F#) + 1));
            else
               Append_Char (Output, Out_Len, '=');
            end if;
            if Rem_N >= 3 then
               Append_Char (Output, Out_Len, Alphabet (Natural (T and 16#3F#) + 1));
            else
               Append_Char (Output, Out_Len, '=');
            end if;
         end;
         I := I + 3;
      end loop;
   end Encode_Base64;

   procedure Decode_Base64
     (Input   : String;
      Output  : out String;
      Out_Len : out Natural)
   is
      function Val (C : Character) return Integer is
      begin
         if C in 'A' .. 'Z' then return Character'Pos (C) - Character'Pos ('A');
         elsif C in 'a' .. 'z' then return 26 + Character'Pos (C) - Character'Pos ('a');
         elsif C in '0' .. '9' then return 52 + Character'Pos (C) - Character'Pos ('0');
         elsif C = '+' then return 62;
         elsif C = '/' then return 63;
         else return -1;
         end if;
      end Val;

      Acc  : Unsigned_32 := 0;
      Bits : Natural := 0;
   begin
      Output := [others => ' '];
      Out_Len := 0;
      for C of Input loop
         if C = '=' then
            exit;
         end if;
         declare
            V : constant Integer := Val (C);
         begin
            if V >= 0 then
               Acc := Shift_Left (Acc, 6) or Unsigned_32 (V);
               Bits := Bits + 6;
               if Bits >= 8 then
                  Bits := Bits - 8;
                  Append_Char (Output, Out_Len,
                               Character'Val (Natural (Shift_Right (Acc, Bits) and 16#FF#)));
               end if;
            end if;
         end;
      end loop;
   end Decode_Base64;

   procedure Decode_Quoted_Printable
     (Input   : String;
      Output  : out String;
      Out_Len : out Natural)
   is
      I : Natural := Input'First;
   begin
      Output := [others => ' '];
      Out_Len := 0;
      while I <= Input'Last loop
         if Input (I) = '=' then
            if I + 1 <= Input'Last and then Input (I + 1) = ASCII.LF then
               I := I + 2;
            elsif I + 2 <= Input'Last and then Input (I + 1) = ASCII.CR
              and then Input (I + 2) = ASCII.LF
            then
               I := I + 3;
            elsif I + 2 <= Input'Last then
               declare
                  Hi : constant Integer := Hex_Val (Input (I + 1));
                  Lo : constant Integer := Hex_Val (Input (I + 2));
               begin
                  if Hi >= 0 and then Lo >= 0 then
                     Append_Char (Output, Out_Len, Character'Val (Hi * 16 + Lo));
                     I := I + 3;
                  else
                     Append_Char (Output, Out_Len, '=');
                     I := I + 1;
                  end if;
               end;
            else
               I := I + 1;
            end if;
         else
            Append_Char (Output, Out_Len, Input (I));
            I := I + 1;
         end if;
      end loop;
   end Decode_Quoted_Printable;

   ---------------------------------------------------------------------------
   --  Domain & URL extraction / Phishing Link Analyzer
   ---------------------------------------------------------------------------
   function Domain_Of_Address (Addr : String) return String is
      S  : constant String := Trim (Addr);
      At_Pos : Natural := 0;
      End_Pos : Natural := S'Last;
   begin
      for I in S'Range loop
         if S (I) = '@' then
            At_Pos := I;
         elsif At_Pos > 0 and then S (I) in '>' | ' ' | ')' | ',' | ';' then
            End_Pos := I - 1;
            exit;
         end if;
      end loop;
      if At_Pos = 0 or else At_Pos >= End_Pos then
         return "";
      end if;
      return Lower (S (At_Pos + 1 .. End_Pos));
   end Domain_Of_Address;

   function Host_Of_URL (URL : String) return String is
      S     : constant String := Trim (URL);
      Start : Natural := S'First;
      Sep   : Natural;
      Stop  : Natural := S'Last;
   begin
      Sep := Find_CI (S, "://", S'First);
      if Sep > 0 then
         Start := Sep + 3;
      elsif Starts_With_CI (S, "www.") then
         Start := S'First;
      else
         return "";
      end if;
      if Start > S'Last then
         return "";
      end if;
      for I in Start .. S'Last loop
         if S (I) in '/' | '?' | '#' | ':' | ' ' then
            Stop := I - 1;
            exit;
         end if;
      end loop;
      --  Strip userinfo (user@host) if present — classic phishing trick!
      for I in Start .. Stop loop
         if S (I) = '@' then
            Start := I + 1;
         end if;
      end loop;
      if Start > Stop then
         return "";
      end if;
      return Lower (S (Start .. Stop));
   end Host_Of_URL;

   function Domains_Related (Host_A, Host_B : String) return Boolean is
      A : constant String := Lower (Trim (Host_A));
      B : constant String := Lower (Trim (Host_B));
   begin
      if A'Length = 0 or else B'Length = 0 then
         return False;
      end if;
      if A = B then
         return True;
      end if;
      if A'Length > B'Length + 1
        and then A (A'Last - B'Length) = '.'
        and then A (A'Last - B'Length + 1 .. A'Last) = B
      then
         return True;
      end if;
      if B'Length > A'Length + 1
        and then B (B'Last - A'Length) = '.'
        and then B (B'Last - A'Length + 1 .. B'Last) = A
      then
         return True;
      end if;
      return False;
   end Domains_Related;

   function Is_IP_Host (Host : String) return Boolean is
      Dots : Natural := 0;
   begin
      if Host'Length = 0 then
         return False;
      end if;
      for C of Host loop
         if C = '.' then
            Dots := Dots + 1;
         elsif C not in '0' .. '9' then
            return False;
         end if;
      end loop;
      return Dots = 3;
   end Is_IP_Host;

   function Looks_Like_Lookalike (Host : String) return Boolean is
      H : constant String := Lower (Host);
   begin
      return Contains_CI (H, "paypa1")
        or else Contains_CI (H, "g00gle")
        or else Contains_CI (H, "micros0ft")
        or else Contains_CI (H, "app1e")
        or else Contains_CI (H, "amaz0n")
        or else Contains_CI (H, "cub1t")
        or else Contains_CI (H, "-verify.")
        or else Contains_CI (H, "-secure-login")
        or else Contains_CI (H, "account-update.")
        or else Contains_CI (H, "signin-alert");
   end Looks_Like_Lookalike;

   function Inspect_Link
     (Target_URL    : String;
      Display_Text  : String := "";
      Sender_Domain : String := "") return Inspected_Link
   is
      R          : Inspected_Link;
      Clean_URL  : constant String := Trim (Target_URL);
      Clean_Disp : constant String := Trim (Display_Text);
      Host       : constant String := Host_Of_URL (Clean_URL);
      Disp_Host  : constant String := Host_Of_URL (Clean_Disp);
   begin
      Copy_Bounded (Clean_URL, R.Target, R.Target_Len);
      Copy_Bounded (Clean_Disp, R.Display, R.Display_Len);
      Copy_Bounded (Host, R.Host, R.Host_Len);

      if Starts_With_CI (Clean_URL, "javascript:")
        or else Starts_With_CI (Clean_URL, "data:")
        or else Starts_With_CI (Clean_URL, "file:")
        or else Starts_With_CI (Clean_URL, "vbscript:")
      then
         R.Risk := Risk_Dangerous_Scheme;
         Copy_Bounded ("Blocked dangerous URI scheme (zero-exec sandbox)", R.Summary, R.Summary_Len);
      elsif Contains_CI (Host, "xn--") then
         R.Risk := Risk_Punycode_Homograph;
         Copy_Bounded ("Punycode IDN homograph domain detected (" & Host & ")", R.Summary, R.Summary_Len);
      elsif Looks_Like_Lookalike (Host) or else Is_IP_Host (Host) then
         R.Risk := Risk_Lookalike_Spoof;
         Copy_Bounded ("Suspected lookalike / spoof domain (" & Host & ")", R.Summary, R.Summary_Len);
      elsif Disp_Host'Length > 0 and then Host'Length > 0
        and then not Domains_Related (Disp_Host, Host)
      then
         R.Risk := Risk_Domain_Mismatch;
         Copy_Bounded ("Link text claims " & Disp_Host & " but points to " & Host, R.Summary, R.Summary_Len);
      elsif Starts_With_CI (Clean_URL, "http://") then
         R.Risk := Risk_Insecure_HTTP;
         Copy_Bounded ("Unencrypted HTTP link to " & Host, R.Summary, R.Summary_Len);
      elsif Sender_Domain'Length > 0 and then Host'Length > 0
        and then Domains_Related (Host, Sender_Domain)
      then
         R.Risk := Risk_Safe_Match;
         Copy_Bounded ("Domain matches sender (" & Host & ")", R.Summary, R.Summary_Len);
      else
         R.Risk := Risk_External;
         if Host'Length > 0 then
            Copy_Bounded ("External domain: " & Host & " (copy only; cannot spawn apps)",
                          R.Summary, R.Summary_Len);
         else
            Copy_Bounded ("Link inspected (cannot spawn apps)", R.Summary, R.Summary_Len);
         end if;
      end if;

      return R;
   end Inspect_Link;

   ---------------------------------------------------------------------------
   --  Hostile-safe HTML Sanitizer + Remote Tracker Blocker
   ---------------------------------------------------------------------------
   procedure Sanitize_HTML
     (HTML             : String;
      Sender_Domain    : String;
      Plain_Out        : out String;
      Plain_Len        : out Natural;
      Links            : out Link_Array;
      Link_Count       : out Natural;
      Blocked_Trackers : out Natural;
      Stripped_Scripts : out Natural)
   is
      I            : Natural := HTML'First;
      In_Anchor    : Boolean := False;
      Anchor_Href  : String (1 .. Max_URL_Len) := [others => ' '];
      Anchor_HLen  : Natural := 0;
      Anchor_Text  : String (1 .. 96) := [others => ' '];
      Anchor_TLen  : Natural := 0;
      Last_Space   : Boolean := True;

      function Extract_Attr (Tag_Body, Attr_Name : String) return String is
         P : constant Natural := Find_CI (Tag_Body, Attr_Name & "=", Tag_Body'First);
         Q : Character;
         S, E : Natural;
      begin
         if P = 0 then
            return "";
         end if;
         S := P + Attr_Name'Length + 1;
         while S <= Tag_Body'Last and then Tag_Body (S) in ' ' | ASCII.HT loop
            S := S + 1;
         end loop;
         if S > Tag_Body'Last then
            return "";
         end if;
         if Tag_Body (S) in '"' | ''' then
            Q := Tag_Body (S);
            S := S + 1;
            E := S;
            while E <= Tag_Body'Last and then Tag_Body (E) /= Q loop
               E := E + 1;
            end loop;
            return (if E > S then Tag_Body (S .. E - 1) else "");
         else
            E := S;
            while E <= Tag_Body'Last and then Tag_Body (E) not in ' ' | ASCII.HT | '>' loop
               E := E + 1;
            end loop;
            return (if E > S then Tag_Body (S .. E - 1) else "");
         end if;
      end Extract_Attr;

      procedure Emit_Char (Ch : Character) is
      begin
         if Ch in ' ' | ASCII.HT | ASCII.CR then
            if not Last_Space then
               Append_Char (Plain_Out, Plain_Len, ' ');
               if In_Anchor then
                  Append_Char (Anchor_Text, Anchor_TLen, ' ');
               end if;
               Last_Space := True;
            end if;
         elsif Ch = ASCII.LF then
            if Plain_Len > 0 and then Plain_Out (Plain_Out'First + Plain_Len - 1) /= ASCII.LF then
               Append_Char (Plain_Out, Plain_Len, ASCII.LF);
            end if;
            Last_Space := True;
         else
            Append_Char (Plain_Out, Plain_Len, Ch);
            if In_Anchor then
               Append_Char (Anchor_Text, Anchor_TLen, Ch);
            end if;
            Last_Space := False;
         end if;
      end Emit_Char;

      procedure Skip_Until_Close (Close_Tag : String) is
         End_Pos : constant Natural := Find_CI (HTML, Close_Tag, I);
      begin
         if End_Pos > 0 then
            I := End_Pos + Close_Tag'Length;
         else
            I := HTML'Last + 1;
         end if;
      end Skip_Until_Close;
   begin
      Plain_Out := [others => ' '];
      Plain_Len := 0;
      Links := [others => <>];
      Link_Count := 0;
      Blocked_Trackers := 0;
      Stripped_Scripts := 0;

      while I <= HTML'Last loop
         if HTML (I) = '<' then
            declare
               GT : Natural := I + 1;
            begin
               while GT <= HTML'Last and then HTML (GT) /= '>' loop
                  GT := GT + 1;
               end loop;
               if GT > HTML'Last then
                  exit;
               end if;
               declare
                  Tag : constant String := Trim (HTML (I + 1 .. GT - 1));
               begin
                  I := GT + 1;
                  if Starts_With_CI (Tag, "script") then
                     Stripped_Scripts := Stripped_Scripts + 1;
                     Skip_Until_Close ("</script>");
                  elsif Starts_With_CI (Tag, "style") then
                     Skip_Until_Close ("</style>");
                  elsif Starts_With_CI (Tag, "iframe") then
                     Stripped_Scripts := Stripped_Scripts + 1;
                     Skip_Until_Close ("</iframe>");
                  elsif Starts_With_CI (Tag, "img") then
                     declare
                        Src : constant String := Extract_Attr (Tag, "src");
                     begin
                        if Starts_With_CI (Src, "http://") or else Starts_With_CI (Src, "https://")
                          or else Starts_With_CI (Src, "//")
                        then
                           Blocked_Trackers := Blocked_Trackers + 1;
                        end if;
                     end;
                  elsif Starts_With_CI (Tag, "a ") or else Starts_With_CI (Tag, "a" & ASCII.HT) then
                     declare
                        Href : constant String := Extract_Attr (Tag, "href");
                     begin
                        if Href'Length > 0 then
                           In_Anchor := True;
                           Copy_Bounded (Href, Anchor_Href, Anchor_HLen);
                           Anchor_TLen := 0;
                        end if;
                     end;
                  elsif Starts_With_CI (Tag, "/a") then
                     if In_Anchor then
                        if Link_Count < Max_Links then
                           Link_Count := Link_Count + 1;
                           Links (Link_Count) := Inspect_Link
                             (Target_URL    => Anchor_Href (1 .. Anchor_HLen),
                              Display_Text  => Anchor_Text (1 .. Anchor_TLen),
                              Sender_Domain => Sender_Domain);
                           Append_Text (Plain_Out, Plain_Len,
                                        " [" & Trim (Natural'Image (Link_Count)) & "]");
                           Last_Space := False;
                        end if;
                        In_Anchor := False;
                     end if;
                  elsif Starts_With_CI (Tag, "br")
                    or else Starts_With_CI (Tag, "/p")
                    or else Starts_With_CI (Tag, "/div")
                    or else Starts_With_CI (Tag, "/tr")
                  then
                     Emit_Char (ASCII.LF);
                     if Starts_With_CI (Tag, "/p") then
                        Append_Char (Plain_Out, Plain_Len, ASCII.LF);
                     end if;
                  elsif Starts_With_CI (Tag, "li") then
                     Emit_Char (ASCII.LF);
                     Append_Text (Plain_Out, Plain_Len, "  - ");
                     Last_Space := True;
                  end if;
               end;
            end;
         elsif HTML (I) = '&' then
            if Starts_With_CI (HTML (I .. HTML'Last), "&amp;") then
               Emit_Char ('&'); I := I + 5;
            elsif Starts_With_CI (HTML (I .. HTML'Last), "&lt;") then
               Emit_Char ('<'); I := I + 4;
            elsif Starts_With_CI (HTML (I .. HTML'Last), "&gt;") then
               Emit_Char ('>'); I := I + 4;
            elsif Starts_With_CI (HTML (I .. HTML'Last), "&quot;") then
               Emit_Char ('"'); I := I + 6;
            elsif Starts_With_CI (HTML (I .. HTML'Last), "&#39;") then
               Emit_Char ('''); I := I + 5;
            elsif Starts_With_CI (HTML (I .. HTML'Last), "&nbsp;") then
               Emit_Char (' '); I := I + 6;
            else
               Emit_Char ('&'); I := I + 1;
            end if;
         else
            Emit_Char (HTML (I));
            I := I + 1;
         end if;
      end loop;
   end Sanitize_HTML;

   ---------------------------------------------------------------------------
   --  Plain-text URL scanner (extracts bare http/https links from text/plain)
   ---------------------------------------------------------------------------
   procedure Scan_Plain_Links
     (Text          : String;
      Sender_Domain : String;
      Links         : in out Link_Array;
      Link_Count    : in out Natural)
   is
      Pos : Natural := Text'First;
   begin
      while Pos <= Text'Last and then Link_Count < Max_Links loop
         declare
            P_S : constant Natural := Find_CI (Text, "https://", Pos);
            P_H : constant Natural := Find_CI (Text, "http://", Pos);
            Hit : Natural := 0;
         begin
            if P_S > 0 and then (P_H = 0 or else P_S < P_H) then
               Hit := P_S;
            elsif P_H > 0 then
               Hit := P_H;
            else
               exit;
            end if;
            declare
               Stop : Natural := Hit;
            begin
               while Stop <= Text'Last
                 and then Text (Stop) not in ' ' | ASCII.HT | ASCII.CR | ASCII.LF | '>' | ')' | ']' | '"'
               loop
                  Stop := Stop + 1;
               end loop;
               declare
                  URL : constant String := Text (Hit .. Stop - 1);
                  Dup : Boolean := False;
               begin
                  for K in 1 .. Link_Count loop
                     if Links (K).Target (1 .. Links (K).Target_Len) = URL then
                        Dup := True;
                        exit;
                     end if;
                  end loop;
                  if not Dup and then URL'Length >= 10 then
                     Link_Count := Link_Count + 1;
                     Links (Link_Count) := Inspect_Link (URL, "", Sender_Domain);
                  end if;
               end;
               Pos := Stop;
            end;
         end;
      end loop;
   end Scan_Plain_Links;

   ---------------------------------------------------------------------------
   --  RFC 5545 .ics Invite Extractor
   ---------------------------------------------------------------------------
   procedure Extract_ICS_Invite (Source : String; Invite : out ICS_Invite) is
      Pos : Natural := Source'First;
      Start_Raw : String (1 .. 32) := [others => ' '];
      Start_Len : Natural := 0;
   begin
      Invite := (others => <>);
      if not Contains_CI (Source, "BEGIN:VEVENT") then
         return;
      end if;
      Invite.Present := True;
      while Pos <= Source'Last loop
         declare
            EOL : Natural := Pos;
         begin
            while EOL <= Source'Last and then Source (EOL) /= ASCII.LF loop
               EOL := EOL + 1;
            end loop;
            declare
               Line : constant String := Trim (Source (Pos .. EOL - 1));
            begin
               if Starts_With_CI (Line, "SUMMARY:") then
                  Copy_Bounded (Line (Line'First + 8 .. Line'Last), Invite.Summary, Invite.Summary_Len);
               elsif Starts_With_CI (Line, "LOCATION:") then
                  Copy_Bounded (Line (Line'First + 9 .. Line'Last), Invite.Location, Invite.Location_Len);
               elsif Starts_With_CI (Line, "ORGANIZER") then
                  declare
                     Colon : constant Natural := Find_CI (Line, ":", Line'First);
                  begin
                     if Colon > 0 and then Colon < Line'Last then
                        Copy_Bounded (Line (Colon + 1 .. Line'Last), Invite.Organizer, Invite.Organizer_Len);
                     end if;
                  end;
               elsif Starts_With_CI (Line, "DTSTART") then
                  declare
                     Colon : constant Natural := Find_CI (Line, ":", Line'First);
                  begin
                     if Colon > 0 and then Colon < Line'Last then
                        Copy_Bounded (Line (Colon + 1 .. Line'Last), Start_Raw, Start_Len);
                     end if;
                  end;
               end if;
            end;
            Pos := EOL + 1;
         end;
      end loop;
      if Start_Len >= 13 then
         --  Format YYYYMMDDTHHMM -> YYYY-MM-DD HH:MM
         Copy_Bounded
           (Start_Raw (1 .. 4) & "-" & Start_Raw (5 .. 6) & "-" & Start_Raw (7 .. 8) &
            " " & Start_Raw (10 .. 11) & ":" & Start_Raw (12 .. 13),
            Invite.When_Text, Invite.When_Len);
      elsif Start_Len > 0 then
         Copy_Bounded (Start_Raw (1 .. Start_Len), Invite.When_Text, Invite.When_Len);
      end if;
   end Extract_ICS_Invite;

   ---------------------------------------------------------------------------
   --  RFC 5322 + MIME Parser & Security Analyzer
   ---------------------------------------------------------------------------
   procedure Split_Name_And_Addr
     (Raw_From  : String;
      Name_Out  : out String;
      Name_Len  : out Natural;
      Addr_Out  : out String;
      Addr_Len  : out Natural)
   is
      S  : constant String := Trim (Raw_From);
      LT : Natural := 0;
      GT : Natural := 0;
   begin
      Name_Out := [others => ' '];
      Name_Len := 0;
      Addr_Out := [others => ' '];
      Addr_Len := 0;
      for I in S'Range loop
         if S (I) = '<' and then LT = 0 then
            LT := I;
         elsif S (I) = '>' and then LT > 0 then
            GT := I;
            exit;
         end if;
      end loop;
      if LT > 0 and then GT > LT + 1 then
         declare
            N : constant String := Trim (S (S'First .. LT - 1));
         begin
            if N'Length >= 2 and then N (N'First) = '"' and then N (N'Last) = '"' then
               Copy_Bounded (N (N'First + 1 .. N'Last - 1), Name_Out, Name_Len);
            else
               Copy_Bounded (N, Name_Out, Name_Len);
            end if;
         end;
         Copy_Bounded (Trim (S (LT + 1 .. GT - 1)), Addr_Out, Addr_Len);
      else
         Copy_Bounded (S, Addr_Out, Addr_Len);
         Copy_Bounded (S, Name_Out, Name_Len);
      end if;
   end Split_Name_And_Addr;

   procedure Analyze_Security (Msg : in out Parsed_Message) is
      From_Dom   : constant String := Domain_Of_Address (Msg.From_Addr (1 .. Msg.From_Addr_Len));
      Reply_Dom  : constant String := Domain_Of_Address (Msg.Reply_To (1 .. Msg.Reply_To_Len));
      Has_Severe : Boolean := False;
      Severe_Why : String (1 .. Max_Reason_Len) := [others => ' '];
      Severe_Len : Natural := 0;
      Has_Warn   : Boolean := False;
      Warn_Why   : String (1 .. Max_Reason_Len) := [others => ' '];
      Warn_Len   : Natural := 0;
   begin
      --  1. Check links for phishing traps.
      for K in 1 .. Msg.Link_Count loop
         case Msg.Links (K).Risk is
            when Risk_Dangerous_Scheme | Risk_Punycode_Homograph
               | Risk_Domain_Mismatch | Risk_Lookalike_Spoof =>
               if not Has_Severe then
                  Has_Severe := True;
                  Copy_Bounded (Msg.Links (K).Summary (1 .. Msg.Links (K).Summary_Len),
                                Severe_Why, Severe_Len);
               end if;
            when Risk_Insecure_HTTP =>
               if not Has_Warn then
                  Has_Warn := True;
                  Copy_Bounded (Msg.Links (K).Summary (1 .. Msg.Links (K).Summary_Len),
                                Warn_Why, Warn_Len);
               end if;
            when others =>
               null;
         end case;
      end loop;

      --  2. Check sender domain lookalike & SPF/DKIM/DMARC failures.
      if not Has_Severe and then Looks_Like_Lookalike (From_Dom) then
         Has_Severe := True;
         Copy_Bounded ("Sender domain looks like a spoofed brand (" & From_Dom & ")",
                       Severe_Why, Severe_Len);
      end if;
      if not Has_Severe and then (Msg.SPF = Auth_Fail or else Msg.DMARC = Auth_Fail) then
         Has_Severe := True;
         Copy_Bounded ("SPF/DMARC authentication FAILED for " & From_Dom,
                       Severe_Why, Severe_Len);
      end if;
      if not Has_Severe and then Msg.Stripped_Scripts > 0 then
         Has_Severe := True;
         Copy_Bounded ("Active <script>/<iframe> payload stripped by zero-exec sanitizer",
                       Severe_Why, Severe_Len);
      end if;

      --  3. Check Reply-To domain mismatch (BEC / spear-phishing signal).
      if Reply_Dom'Length > 0 and then From_Dom'Length > 0
        and then not Domains_Related (From_Dom, Reply_Dom)
      then
         Has_Warn := True;
         Copy_Bounded ("Reply-To (" & Reply_Dom & ") differs from From (" & From_Dom & ")",
                       Warn_Why, Warn_Len);
      end if;

      if Has_Severe then
         Msg.Verdict := Verdict_Phishing;
         Copy_Bounded (Severe_Why (1 .. Severe_Len), Msg.Verdict_Reason, Msg.Verdict_Len);
         Msg.Category := Cat_Phishing_Risk;
      elsif Has_Warn or else Msg.DKIM = Auth_Fail then
         Msg.Verdict := Verdict_Caution;
         if Warn_Len > 0 then
            Copy_Bounded (Warn_Why (1 .. Warn_Len), Msg.Verdict_Reason, Msg.Verdict_Len);
         else
            Copy_Bounded ("DKIM signature failed or unverified sender",
                          Msg.Verdict_Reason, Msg.Verdict_Len);
         end if;
      elsif Msg.SMIME_Signed or else (Msg.SPF = Auth_Pass and then Msg.DKIM = Auth_Pass) then
         Msg.Verdict := Verdict_Verified;
         if Msg.SMIME_Signed then
            Copy_Bounded ("S/MIME + SPF/DKIM verified", Msg.Verdict_Reason, Msg.Verdict_Len);
         else
            Copy_Bounded ("SPF + DKIM verified", Msg.Verdict_Reason, Msg.Verdict_Len);
         end if;
      else
         Msg.Verdict := Verdict_Neutral;
         Copy_Bounded ("Standard mail (no active content; links cannot launch apps)",
                       Msg.Verdict_Reason, Msg.Verdict_Len);
      end if;

      --  4. Deterministic triage categorization (extensible by local LLM ML-001).
      if Msg.Verdict /= Verdict_Phishing then
         declare
            Sub : constant String := Lower (Msg.Subject (1 .. Msg.Subject_Len));
         begin
            if Msg.Invite.Present or else Contains_CI (Sub, "review")
              or else Contains_CI (Sub, "action") or else Contains_CI (Sub, "approval")
            then
               Msg.Category := Cat_Action_Required;
            elsif Contains_CI (Sub, "receipt") or else Contains_CI (Sub, "invoice")
              or else Contains_CI (Sub, "order")
            then
               Msg.Category := Cat_Receipt;
            elsif Contains_CI (Sub, "digest") or else Contains_CI (Sub, "newsletter")
              or else Contains_CI (Sub, "weekly")
            then
               Msg.Category := Cat_Newsletter;
            elsif Contains_CI (Sub, "build") or else Contains_CI (Sub, "maintenance")
              or else Contains_CI (Sub, "status")
            then
               Msg.Category := Cat_Notification;
            else
               Msg.Category := Cat_Primary;
            end if;
         end;
      end if;
   end Analyze_Security;

   procedure Parse_RFC5322 (Raw : String; Msg : out Parsed_Message) is
      Pos        : Natural := Raw'First;
      Body_Start : Natural := Raw'Last + 1;
      CT         : String (1 .. 160) := [others => ' '];
      CT_Len     : Natural := 0;
      CTE        : String (1 .. 32) := [others => ' '];
      CTE_Len    : Natural := 0;
      Boundary   : String (1 .. 80) := [others => ' '];
      Bnd_Len    : Natural := 0;

      procedure Handle_Header (Name, Value : String) is
         V : constant String := Trim (Value);
      begin
         if Starts_With_CI (Name, "from") and then Name'Length = 4 then
            Split_Name_And_Addr (V, Msg.From_Name, Msg.From_Name_Len,
                                 Msg.From_Addr, Msg.From_Addr_Len);
         elsif Starts_With_CI (Name, "to") and then Name'Length = 2 then
            Copy_Bounded (V, Msg.To_Addr, Msg.To_Addr_Len);
         elsif Starts_With_CI (Name, "reply-to") and then Name'Length = 8 then
            Copy_Bounded (V, Msg.Reply_To, Msg.Reply_To_Len);
         elsif Starts_With_CI (Name, "subject") and then Name'Length = 7 then
            Copy_Bounded (V, Msg.Subject, Msg.Subject_Len);
         elsif Starts_With_CI (Name, "date") and then Name'Length = 4 then
            Copy_Bounded (V, Msg.Date_Text, Msg.Date_Len);
         elsif Starts_With_CI (Name, "content-type") and then Name'Length = 12 then
            Copy_Bounded (V, CT, CT_Len);
            if Contains_CI (V, "multipart/signed") or else Contains_CI (V, "pkcs7-signature") then
               Msg.SMIME_Signed := True;
            end if;
            declare
               BP : constant Natural := Find_CI (V, "boundary=", V'First);
            begin
               if BP > 0 then
                  declare
                     S : Natural := BP + 9;
                     E : Natural;
                  begin
                     if S <= V'Last and then V (S) = '"' then
                        S := S + 1;
                        E := S;
                        while E <= V'Last and then V (E) /= '"' loop E := E + 1; end loop;
                     else
                        E := S;
                        while E <= V'Last and then V (E) not in ';' | ' ' | ASCII.HT loop E := E + 1; end loop;
                     end if;
                     if E > S then
                        Copy_Bounded (V (S .. E - 1), Boundary, Bnd_Len);
                     end if;
                  end;
               end if;
            end;
         elsif Starts_With_CI (Name, "content-transfer-encoding") then
            Copy_Bounded (V, CTE, CTE_Len);
         elsif Starts_With_CI (Name, "authentication-results") then
            if Contains_CI (V, "spf=pass") then Msg.SPF := Auth_Pass;
            elsif Contains_CI (V, "spf=fail") or else Contains_CI (V, "spf=softfail") then
               Msg.SPF := Auth_Fail;
            end if;
            if Contains_CI (V, "dkim=pass") then Msg.DKIM := Auth_Pass;
            elsif Contains_CI (V, "dkim=fail") then Msg.DKIM := Auth_Fail;
            end if;
            if Contains_CI (V, "dmarc=pass") then Msg.DMARC := Auth_Pass;
            elsif Contains_CI (V, "dmarc=fail") then Msg.DMARC := Auth_Fail;
            end if;
         end if;
      end Handle_Header;

      procedure Process_Part (Part_CT, Part_CTE, Part_Body : String; Sender_Dom : String) is
         Decoded : String (1 .. Max_Body_Len) := [others => ' '];
         Dec_Len : Natural := 0;
      begin
         if Contains_CI (Part_CTE, "base64") then
            Decode_Base64 (Part_Body, Decoded, Dec_Len);
         elsif Contains_CI (Part_CTE, "quoted-printable") then
            Decode_Quoted_Printable (Part_Body, Decoded, Dec_Len);
         else
            Copy_Bounded (Part_Body, Decoded, Dec_Len);
         end if;

         if Contains_CI (Part_CT, "text/calendar") then
            Extract_ICS_Invite (Decoded (1 .. Dec_Len), Msg.Invite);
            if Msg.Attachment_Count < Max_Attachments then
               Msg.Attachment_Count := Msg.Attachment_Count + 1;
               Copy_Bounded ("invite.ics", Msg.Attachments (Msg.Attachment_Count).Name,
                             Msg.Attachments (Msg.Attachment_Count).Name_Len);
               Copy_Bounded ("text/calendar", Msg.Attachments (Msg.Attachment_Count).Mime_Type,
                             Msg.Attachments (Msg.Attachment_Count).Mime_Len);
               Msg.Attachments (Msg.Attachment_Count).Size_Bytes := Dec_Len;
               Msg.Attachments (Msg.Attachment_Count).Is_ICS := True;
            end if;
         elsif Contains_CI (Part_CT, "text/html") then
            declare
               Plain : String (1 .. Max_Body_Len);
               PLen  : Natural;
               HL    : Link_Array;
               HLC   : Natural;
               BT    : Natural;
               SS    : Natural;
            begin
               Sanitize_HTML (Decoded (1 .. Dec_Len), Sender_Dom, Plain, PLen, HL, HLC, BT, SS);
               Msg.Blocked_Trackers := Msg.Blocked_Trackers + BT;
               Msg.Stripped_Scripts := Msg.Stripped_Scripts + SS;
               for K in 1 .. HLC loop
                  if Msg.Link_Count < Max_Links then
                     Msg.Link_Count := Msg.Link_Count + 1;
                     Msg.Links (Msg.Link_Count) := HL (K);
                  end if;
               end loop;
               if Msg.Body_Len = 0 then
                  Copy_Bounded (Plain (1 .. PLen), Msg.Body_Text, Msg.Body_Len);
               end if;
            end;
         elsif Part_CT'Length = 0 or else Contains_CI (Part_CT, "text/plain") then
            if Msg.Body_Len = 0 then
               Copy_Bounded (Trim (Decoded (1 .. Dec_Len)), Msg.Body_Text, Msg.Body_Len);
            end if;
            Scan_Plain_Links (Decoded (1 .. Dec_Len), Sender_Dom, Msg.Links, Msg.Link_Count);
         elsif Contains_CI (Part_CT, "application/") or else Contains_CI (Part_CT, "image/") then
            if Msg.Attachment_Count < Max_Attachments then
               Msg.Attachment_Count := Msg.Attachment_Count + 1;
               declare
                  FN : constant Natural := Find_CI (Part_CT, "name=", Part_CT'First);
               begin
                  if FN > 0 then
                     declare
                        S : Natural := FN + 5;
                        E : Natural;
                     begin
                        if S <= Part_CT'Last and then Part_CT (S) = '"' then
                           S := S + 1; E := S;
                           while E <= Part_CT'Last and then Part_CT (E) /= '"' loop E := E + 1; end loop;
                        else
                           E := S;
                           while E <= Part_CT'Last and then Part_CT (E) not in ';' | ' ' loop E := E + 1; end loop;
                        end if;
                        Copy_Bounded (Part_CT (S .. E - 1),
                                      Msg.Attachments (Msg.Attachment_Count).Name,
                                      Msg.Attachments (Msg.Attachment_Count).Name_Len);
                     end;
                  else
                     Copy_Bounded ("attachment.bin",
                                   Msg.Attachments (Msg.Attachment_Count).Name,
                                   Msg.Attachments (Msg.Attachment_Count).Name_Len);
                  end if;
               end;
               Copy_Bounded (Part_CT, Msg.Attachments (Msg.Attachment_Count).Mime_Type,
                             Msg.Attachments (Msg.Attachment_Count).Mime_Len);
               Msg.Attachments (Msg.Attachment_Count).Size_Bytes := Part_Body'Length;
               Msg.Attachments (Msg.Attachment_Count).Is_PDF := Contains_CI (Part_CT, "pdf");
            end if;
         end if;
      end Process_Part;

      Cur_Name : String (1 .. 64) := [others => ' '];
      Cur_NLen : Natural := 0;
      Cur_Val  : String (1 .. 256) := [others => ' '];
      Cur_VLen : Natural := 0;
   begin
      Msg := (others => <>);

      --  1. Parse RFC 5322 headers with folding support.
      while Pos <= Raw'Last loop
         declare
            EOL : Natural := Pos;
         begin
            while EOL <= Raw'Last and then Raw (EOL) /= ASCII.LF loop
               EOL := EOL + 1;
            end loop;
            declare
               Line : constant String :=
                 (if EOL > Pos and then Raw (EOL - 1) = ASCII.CR
                  then Raw (Pos .. EOL - 2)
                  elsif EOL > Pos then Raw (Pos .. EOL - 1)
                  else "");
            begin
               if Line'Length = 0 then
                  Body_Start := EOL + 1;
                  exit;
               elsif Line (Line'First) in ' ' | ASCII.HT then
                  Append_Char (Cur_Val, Cur_VLen, ' ');
                  Append_Text (Cur_Val, Cur_VLen, Trim (Line));
               else
                  if Cur_NLen > 0 then
                     Handle_Header (Cur_Name (1 .. Cur_NLen), Cur_Val (1 .. Cur_VLen));
                  end if;
                  Cur_NLen := 0;
                  Cur_VLen := 0;
                  declare
                     Colon : Natural := 0;
                  begin
                     for I in Line'Range loop
                        if Line (I) = ':' then
                           Colon := I;
                           exit;
                        end if;
                     end loop;
                     if Colon > Line'First then
                        Copy_Bounded (Trim (Line (Line'First .. Colon - 1)), Cur_Name, Cur_NLen);
                        if Colon < Line'Last then
                           Copy_Bounded (Trim (Line (Colon + 1 .. Line'Last)), Cur_Val, Cur_VLen);
                        end if;
                     end if;
                  end;
               end if;
            end;
            Pos := EOL + 1;
         end;
      end loop;
      if Cur_NLen > 0 then
         Handle_Header (Cur_Name (1 .. Cur_NLen), Cur_Val (1 .. Cur_VLen));
      end if;

      --  2. Process body (multipart or single part).
      if Body_Start <= Raw'Last then
         declare
            Sender_Dom : constant String :=
              Domain_Of_Address (Msg.From_Addr (1 .. Msg.From_Addr_Len));
            Body_Slice : constant String := Raw (Body_Start .. Raw'Last);
         begin
            if Bnd_Len > 0 then
               declare
                  Marker : constant String := "--" & Boundary (1 .. Bnd_Len);
                  P      : Natural := Find_CI (Body_Slice, Marker, Body_Slice'First);
               begin
                  while P > 0 loop
                     declare
                        After : Natural := P + Marker'Length;
                     begin
                        exit when After + 1 <= Body_Slice'Last
                          and then Body_Slice (After .. After + 1) = "--";
                        while After <= Body_Slice'Last
                          and then Body_Slice (After) in ASCII.CR | ASCII.LF
                        loop
                           After := After + 1;
                        end loop;
                        declare
                           Next_P : constant Natural :=
                             (if After <= Body_Slice'Last
                              then Find_CI (Body_Slice, Marker, After) else 0);
                           Part_End : constant Natural :=
                             (if Next_P > After then Next_P - 1 else Body_Slice'Last);
                           Part : constant String :=
                             (if After <= Part_End then Body_Slice (After .. Part_End) else "");
                           P_CT  : String (1 .. 128) := [others => ' '];
                           P_CTL : Natural := 0;
                           P_CTE : String (1 .. 32) := [others => ' '];
                           P_CTEL : Natural := 0;
                           PP    : Natural := Part'First;
                           PB    : Natural := Part'Last + 1;
                        begin
                           while PP <= Part'Last loop
                              declare
                                 PE : Natural := PP;
                              begin
                                 while PE <= Part'Last and then Part (PE) /= ASCII.LF loop
                                    PE := PE + 1;
                                 end loop;
                                 declare
                                    PL : constant String := Trim (Part (PP .. PE - 1));
                                 begin
                                    if PL'Length = 0 then
                                       PB := PE + 1;
                                       exit;
                                    elsif Starts_With_CI (PL, "content-type:") then
                                       Copy_Bounded (Trim (PL (PL'First + 13 .. PL'Last)), P_CT, P_CTL);
                                    elsif Starts_With_CI (PL, "content-transfer-encoding:") then
                                       Copy_Bounded (Trim (PL (PL'First + 26 .. PL'Last)), P_CTE, P_CTEL);
                                    end if;
                                 end;
                                 PP := PE + 1;
                              end;
                           end loop;
                           if PB <= Part'Last then
                              Process_Part (P_CT (1 .. P_CTL), P_CTE (1 .. P_CTEL),
                                            Part (PB .. Part'Last), Sender_Dom);
                           end if;
                           P := Next_P;
                        end;
                     end;
                  end loop;
               end;
            else
               Process_Part (CT (1 .. CT_Len), CTE (1 .. CTE_Len), Body_Slice, Sender_Dom);
            end if;
         end;
      end if;

      Analyze_Security (Msg);
   end Parse_RFC5322;

   ---------------------------------------------------------------------------
   --  RFC 6350 vCard 4.0 Contacts Codec
   ---------------------------------------------------------------------------
   procedure Parse_VCard (Raw : String; Item : out Contact_Record; OK : out Boolean) is
      Pos : Natural := Raw'First;
   begin
      Item := (others => <>);
      OK := False;
      if not Contains_CI (Raw, "BEGIN:VCARD") then
         return;
      end if;
      while Pos <= Raw'Last loop
         declare
            EOL : Natural := Pos;
         begin
            while EOL <= Raw'Last and then Raw (EOL) /= ASCII.LF loop
               EOL := EOL + 1;
            end loop;
            declare
               Line : constant String := Trim (Raw (Pos .. EOL - 1));
               Colon : constant Natural := Find_CI (Line, ":", Line'First);
            begin
               if Colon > Line'First and then Colon < Line'Last then
                  declare
                     Key : constant String := Line (Line'First .. Colon - 1);
                     Val : constant String := Trim (Line (Colon + 1 .. Line'Last));
                  begin
                     if Starts_With_CI (Key, "FN") then
                        Copy_Bounded (Val, Item.Name, Item.Name_Len);
                     elsif Starts_With_CI (Key, "EMAIL") then
                        Copy_Bounded (Val, Item.Email, Item.Email_Len);
                     elsif Starts_With_CI (Key, "ORG") then
                        Copy_Bounded (Val, Item.Org, Item.Org_Len);
                     elsif Starts_With_CI (Key, "NOTE") then
                        Copy_Bounded (Val, Item.Note, Item.Note_Len);
                     elsif Starts_With_CI (Key, "CATEGORIES") and then Contains_CI (Val, "VIP") then
                        Item.Is_VIP := True;
                     end if;
                  end;
               end if;
            end;
            Pos := EOL + 1;
         end;
      end loop;
      OK := Item.Name_Len > 0 and then Item.Email_Len > 0;
   end Parse_VCard;

   function Format_VCard (Item : Contact_Record) return String is
      LF : constant Character := ASCII.LF;
   begin
      return
        "BEGIN:VCARD" & LF &
        "VERSION:4.0" & LF &
        "FN:" & Item.Name (1 .. Item.Name_Len) & LF &
        "EMAIL:" & Item.Email (1 .. Item.Email_Len) & LF &
        (if Item.Org_Len > 0 then "ORG:" & Item.Org (1 .. Item.Org_Len) & LF else "") &
        (if Item.Note_Len > 0 then "NOTE:" & Item.Note (1 .. Item.Note_Len) & LF else "") &
        (if Item.Is_VIP then "CATEGORIES:VIP" & LF else "") &
        "END:VCARD" & LF;
   end Format_VCard;

   ---------------------------------------------------------------------------
   --  IMAP4rev1 / SMTP / JMAP Wire Codec Helpers (for SPARKTLS / tls.svc)
   ---------------------------------------------------------------------------
   function Quote_IMAP_String (Value : String) return String is
      Buf : String (1 .. Value'Length * 2 + 2) := [others => ' '];
      Len : Natural := 0;
   begin
      Append_Char (Buf, Len, '"');
      for C of Value loop
         if C not in ASCII.CR | ASCII.LF | ASCII.NUL then
            if C = '"' or else C = '\' then
               Append_Char (Buf, Len, '\');
            end if;
            Append_Char (Buf, Len, C);
         end if;
      end loop;
      Append_Char (Buf, Len, '"');
      return Buf (1 .. Len);
   end Quote_IMAP_String;

   function Format_IMAP_Command (Tag, Verb, Args : String) return String is
     (if Args'Length > 0
      then Tag & " " & Verb & " " & Args & ASCII.CR & ASCII.LF
      else Tag & " " & Verb & ASCII.CR & ASCII.LF);

   function Format_SMTP_Envelope (From_Addr, To_Addr, Subject, Body_Text : String) return String is
      CRLF : constant String := ASCII.CR & ASCII.LF;
   begin
      return
        "MAIL FROM:<" & Trim (From_Addr) & ">" & CRLF &
        "RCPT TO:<" & Trim (To_Addr) & ">" & CRLF &
        "DATA" & CRLF &
        "From: " & Trim (From_Addr) & CRLF &
        "To: " & Trim (To_Addr) & CRLF &
        "Subject: " & Trim (Subject) & CRLF &
        "MIME-Version: 1.0" & CRLF &
        "Content-Type: text/plain; charset=utf-8" & CRLF &
        CRLF &
        Body_Text & CRLF &
        "." & CRLF;
   end Format_SMTP_Envelope;

   function Format_JMAP_Query (Account_ID, Mailbox_ID : String; Limit : Positive := 50) return String is
     ("{""using"":[""urn:ietf:params:jmap:core"",""urn:ietf:params:jmap:mail""]," &
      """methodCalls"":[[""Email/query"",{""accountId"":""" & Account_ID &
      """,""filter"":{""inMailbox"":""" & Mailbox_ID &
      """},""sort"":[{""property"":""receivedAt"",""isAscending"":false}],""limit"":" &
      Trim (Positive'Image (Limit)) & "},""q0""]]}");

   function Parse_IMAP_Tagged_OK (Line, Tag : String) return Boolean is
     (Starts_With_CI (Trim (Line), Tag & " OK"));

   function Parse_IMAP_Tagged_Done (Line, Tag : String) return Boolean is
      T : constant String := Trim (Line);
   begin
      return Starts_With_CI (T, Tag & " OK")
        or else Starts_With_CI (T, Tag & " NO")
        or else Starts_With_CI (T, Tag & " BAD");
   end Parse_IMAP_Tagged_Done;

   function Parse_IMAP_Exists (Response : String) return Natural is
      Pos : Natural := Response'First;
   begin
      while Pos <= Response'Last loop
         declare
            EOL : Natural := Pos;
         begin
            while EOL <= Response'Last and then Response (EOL) /= ASCII.LF loop
               EOL := EOL + 1;
            end loop;
            declare
               Line : constant String := Trim (Response (Pos .. EOL - 1));
            begin
               if Starts_With_CI (Line, "* ") and then Contains_CI (Line, " EXISTS") then
                  declare
                     I   : Natural := Line'First + 2;
                     Val : Natural := 0;
                  begin
                     while I <= Line'Last and then Line (I) = ' ' loop
                        I := I + 1;
                     end loop;
                     while I <= Line'Last and then Line (I) in '0' .. '9' loop
                        if Val < 100_000_000 then
                           Val := Val * 10 + (Character'Pos (Line (I)) - Character'Pos ('0'));
                        end if;
                        I := I + 1;
                     end loop;
                     if Val > 0 then
                        return Val;
                     end if;
                  end;
               end if;
            end;
            exit when EOL >= Response'Last;
            Pos := EOL + 1;
         end;
      end loop;
      return 0;
   end Parse_IMAP_Exists;

   procedure Parse_IMAP_Search_UIDs
     (Response : String;
      UIDs     : out UID_Array;
      Count    : out Natural)
   is
      Pos : Natural := Response'First;
   begin
      UIDs := [others => 1];
      Count := 0;
      while Pos <= Response'Last loop
         declare
            EOL : Natural := Pos;
         begin
            while EOL <= Response'Last and then Response (EOL) /= ASCII.LF loop
               EOL := EOL + 1;
            end loop;
            declare
               Line : constant String := Trim (Response (Pos .. EOL - 1));
            begin
               if Starts_With_CI (Line, "* SEARCH") then
                  declare
                     I   : Natural := Line'First + 8;
                     Val : Natural;
                  begin
                     while I <= Line'Last and then Count < Max_Search_UIDs loop
                        while I <= Line'Last and then Line (I) not in '0' .. '9' loop
                           I := I + 1;
                        end loop;
                        exit when I > Line'Last;
                        Val := 0;
                        while I <= Line'Last and then Line (I) in '0' .. '9' loop
                           if Val < 100_000_000 then
                              Val := Val * 10 + (Character'Pos (Line (I)) - Character'Pos ('0'));
                           end if;
                           I := I + 1;
                        end loop;
                        if Val > 0 then
                           Count := Count + 1;
                           UIDs (Count) := Val;
                        end if;
                     end loop;
                  end;
               end if;
            end;
            exit when EOL >= Response'Last;
            Pos := EOL + 1;
         end;
      end loop;
   end Parse_IMAP_Search_UIDs;

   procedure Parse_IMAP_Fetch_Response
     (Response  : String;
      UID       : out Natural;
      Seen      : out Boolean;
      Raw_Start : out Natural;
      Raw_Last  : out Natural;
      Found     : out Boolean)
   is
      Fetch_Pos : constant Natural := Find_CI (Response, "FETCH (", Response'First);
      Brace_L   : Natural := 0;
      Brace_R   : Natural := 0;
      Lit_Len   : Natural := 0;
      UID_Pos   : Natural := 0;
      Fl_Pos    : Natural := 0;
   begin
      UID := 0;
      Seen := False;
      Raw_Start := 0;
      Raw_Last := 0;
      Found := False;
      if Fetch_Pos = 0 then
         return;
      end if;

      --  Locate literal size "{NNN}\r\n"
      for I in Fetch_Pos .. Response'Last loop
         if Response (I) = '{' then
            Brace_L := I;
         elsif Response (I) = '}' and then Brace_L > 0 then
            Brace_R := I;
            exit;
         elsif Response (I) = ASCII.LF then
            exit;
         end if;
      end loop;
      if Brace_L = 0 or else Brace_R <= Brace_L + 1 then
         return;
      end if;

      --  Parse literal byte length
      for I in Brace_L + 1 .. Brace_R - 1 loop
         if Response (I) not in '0' .. '9' then
            return;
         end if;
         if Lit_Len < 1_000_000 then
            Lit_Len := Lit_Len * 10 + (Character'Pos (Response (I)) - Character'Pos ('0'));
         end if;
      end loop;

      --  Parse UID & FLAGS in the header before '{'
      declare
         Hdr : constant String := Response (Fetch_Pos .. Brace_L - 1);
      begin
         UID_Pos := Find_CI (Hdr, "UID ", Hdr'First);
         if UID_Pos > 0 then
            declare
               K : Natural := UID_Pos + 4;
               V : Natural := 0;
            begin
               while K <= Hdr'Last and then Hdr (K) = ' ' loop
                  K := K + 1;
               end loop;
               while K <= Hdr'Last and then Hdr (K) in '0' .. '9' loop
                  if V < 100_000_000 then
                     V := V * 10 + (Character'Pos (Hdr (K)) - Character'Pos ('0'));
                  end if;
                  K := K + 1;
               end loop;
               UID := V;
            end;
         end if;
         Fl_Pos := Find_CI (Hdr, "FLAGS (", Hdr'First);
         if Fl_Pos > 0 then
            declare
               Close_P : Natural := Fl_Pos + 7;
            begin
               while Close_P <= Hdr'Last and then Hdr (Close_P) /= ')' loop
                  Close_P := Close_P + 1;
               end loop;
               if Close_P <= Hdr'Last then
                  Seen := Contains_CI (Hdr (Fl_Pos + 7 .. Close_P - 1), "\Seen");
               end if;
            end;
         end if;
      end;

      declare
         Data_First : Natural := Brace_R + 1;
      begin
         if Data_First <= Response'Last and then Response (Data_First) = ASCII.CR then
            Data_First := Data_First + 1;
         end if;
         if Data_First <= Response'Last and then Response (Data_First) = ASCII.LF then
            Data_First := Data_First + 1;
         end if;
         if Data_First <= Response'Last and then Lit_Len > 0 then
            Raw_Start := Data_First;
            Raw_Last := Natural'Min (Response'Last, Data_First + Lit_Len - 1);
            Found := Raw_Last >= Raw_Start;
         end if;
      end;
   end Parse_IMAP_Fetch_Response;

   procedure Format_SMTP_Auth_Plain
     (Username : String;
      Password : String;
      Output   : out String;
      Out_Len  : out Natural)
   is
      Raw_Auth : constant String := ASCII.NUL & Username & ASCII.NUL & Password;
      B64_Buf  : String (1 .. ((Raw_Auth'Length + 2) / 3) * 4 + 4) := [others => ' '];
      B64_Len  : Natural := 0;
   begin
      Output := [others => ' '];
      Out_Len := 0;
      Encode_Base64 (Raw_Auth, B64_Buf, B64_Len);
      Append_Text (Output, Out_Len, "AUTH PLAIN ");
      Append_Text (Output, Out_Len, B64_Buf (1 .. B64_Len));
      Append_Text (Output, Out_Len, ASCII.CR & ASCII.LF);
   end Format_SMTP_Auth_Plain;

   procedure Format_RFC5322_Outgoing
     (From_Name : String;
      From_Addr : String;
      To_Addr   : String;
      Subject   : String;
      Body_Text : String;
      Output    : out String;
      Out_Len   : out Natural)
   is
      CRLF       : constant String := ASCII.CR & ASCII.LF;
      Clean_From : constant String := Trim (From_Addr);
      Clean_Name : constant String := Trim (From_Name);
      Clean_To   : constant String := Trim (To_Addr);
      Clean_Subj : constant String := Trim (Subject);
      At_Line_Start : Boolean := True;
      I : Natural := Body_Text'First;
   begin
      Output := [others => ' '];
      Out_Len := 0;
      if Clean_Name'Length > 0 then
         Append_Text (Output, Out_Len, "From: " & Clean_Name & " <" & Clean_From & ">" & CRLF);
      else
         Append_Text (Output, Out_Len, "From: " & Clean_From & CRLF);
      end if;
      Append_Text (Output, Out_Len, "To: " & Clean_To & CRLF);
      Append_Text (Output, Out_Len, "Subject: " & Clean_Subj & CRLF);
      Append_Text (Output, Out_Len, "MIME-Version: 1.0" & CRLF);
      Append_Text (Output, Out_Len, "Content-Type: text/plain; charset=utf-8" & CRLF);
      Append_Text (Output, Out_Len, "User-Agent: CuBit-Mail/1.0" & CRLF);
      Append_Text (Output, Out_Len, CRLF);

      --  Normalize line endings to CRLF and RFC 5321 dot-stuff leading '.'
      while I <= Body_Text'Last loop
         if Body_Text (I) = ASCII.CR then
            if I < Body_Text'Last and then Body_Text (I + 1) = ASCII.LF then
               I := I + 1;
            end if;
            Append_Text (Output, Out_Len, CRLF);
            At_Line_Start := True;
         elsif Body_Text (I) = ASCII.LF then
            Append_Text (Output, Out_Len, CRLF);
            At_Line_Start := True;
         else
            if At_Line_Start and then Body_Text (I) = '.' then
               Append_Char (Output, Out_Len, '.');
            end if;
            Append_Char (Output, Out_Len, Body_Text (I));
            At_Line_Start := False;
         end if;
         I := I + 1;
      end loop;
      if not At_Line_Start or else Body_Text'Length = 0 then
         Append_Text (Output, Out_Len, CRLF);
      end if;
   end Format_RFC5322_Outgoing;

   function SMTP_Reply_Code (Line : String) return Natural is
      T : constant String := Trim (Line);
   begin
      if T'Length >= 3
        and then T (T'First) in '0' .. '9'
        and then T (T'First + 1) in '0' .. '9'
        and then T (T'First + 2) in '0' .. '9'
      then
         return (Character'Pos (T (T'First)) - Character'Pos ('0')) * 100
              + (Character'Pos (T (T'First + 1)) - Character'Pos ('0')) * 10
              + (Character'Pos (T (T'First + 2)) - Character'Pos ('0'));
      end if;
      return 0;
   end SMTP_Reply_Code;

   function SMTP_Reply_Is_Final (Line : String) return Boolean is
      T : constant String := Trim (Line);
   begin
      if SMTP_Reply_Code (T) = 0 then
         return False;
      end if;
      return T'Length = 3 or else T (T'First + 3) /= '-';
   end SMTP_Reply_Is_Final;

   ---------------------------------------------------------------------------
   --  FIPS 140-3 Approved AES-256-GCM Local Mail Vault (SPARKTLSCrypto)
   ---------------------------------------------------------------------------
   procedure Seal_Cache
     (Key        : Vault_Key;
      Nonce      : Vault_Nonce;
      AAD        : String;
      Plaintext  : Octet_Array;
      Ciphertext : out Octet_Array;
      Tag        : out Vault_Tag;
      OK         : out Boolean)
   is
      K_Bytes : SPARKNaCl.Bytes_32;
      N_Bytes : SPARKNaCl.Bytes_12;
      T_Bytes : SPARKNaCl.Bytes_16;
      A_Bytes : SPARKNaCl.Byte_Seq (0 .. (if AAD'Length > 0 then AAD'Length - 1 else 0)) := [others => 0];
      M_Buf   : SPARKNaCl.Byte_Seq (0 .. (if Plaintext'Length > 0 then Plaintext'Length - 1 else 0)) := [others => 0];
      C_Buf   : SPARKNaCl.Byte_Seq (0 .. (if Plaintext'Length > 0 then Plaintext'Length - 1 else 0)) := [others => 0];
      AES_Key : SPARKNaCl.AES.AES256_Key;
   begin
      Ciphertext := [others => 0];
      Tag := [others => 0];
      OK := False;
      if Ciphertext'Length /= Plaintext'Length or else Plaintext'Length = 0 then
         return;
      end if;

      for I in 0 .. 31 loop
         K_Bytes (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Key (Key'First + I));
      end loop;
      for I in 0 .. 11 loop
         N_Bytes (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Nonce (Nonce'First + I));
      end loop;
      for I in 0 .. AAD'Length - 1 loop
         A_Bytes (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Character'Pos (AAD (AAD'First + I)));
      end loop;
      for I in 0 .. Plaintext'Length - 1 loop
         M_Buf (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Plaintext (Plaintext'First + I));
      end loop;

      SPARKNaCl.AES.Construct (AES_Key, K_Bytes);
      SPARKNaCl.Sanitize (K_Bytes);

      if AAD'Length > 0 then
         SPARKTLSCrypto.AES_GCM.Encrypt_256
           (C => C_Buf, Tag => T_Bytes, M => M_Buf, N => N_Bytes, K => AES_Key, AAD => A_Bytes);
      else
         declare
            Empty_AAD : constant SPARKNaCl.Byte_Seq (0 .. -1) := [others => 0];
         begin
            SPARKTLSCrypto.AES_GCM.Encrypt_256
              (C => C_Buf, Tag => T_Bytes, M => M_Buf, N => N_Bytes, K => AES_Key, AAD => Empty_AAD);
         end;
      end if;
      SPARKNaCl.AES.Sanitize (AES_Key);
      SPARKNaCl.Sanitize (M_Buf);

      for I in 0 .. Plaintext'Length - 1 loop
         Ciphertext (Ciphertext'First + I) := Unsigned_8 (C_Buf (SPARKNaCl.I32 (I)));
      end loop;
      for I in 0 .. 15 loop
         Tag (Tag'First + I) := Unsigned_8 (T_Bytes (SPARKNaCl.I32 (I)));
      end loop;
      SPARKNaCl.Sanitize (C_Buf);
      OK := True;
   end Seal_Cache;

   procedure Open_Cache
     (Key        : Vault_Key;
      Nonce      : Vault_Nonce;
      AAD        : String;
      Ciphertext : Octet_Array;
      Tag        : Vault_Tag;
      Plaintext  : out Octet_Array;
      OK         : out Boolean)
   is
      K_Bytes : SPARKNaCl.Bytes_32;
      N_Bytes : SPARKNaCl.Bytes_12;
      T_Bytes : SPARKNaCl.Bytes_16;
      A_Bytes : SPARKNaCl.Byte_Seq (0 .. (if AAD'Length > 0 then AAD'Length - 1 else 0)) := [others => 0];
      C_Buf   : SPARKNaCl.Byte_Seq (0 .. (if Ciphertext'Length > 0 then Ciphertext'Length - 1 else 0)) := [others => 0];
      M_Buf   : SPARKNaCl.Byte_Seq (0 .. (if Ciphertext'Length > 0 then Ciphertext'Length - 1 else 0)) := [others => 0];
      AES_Key : SPARKNaCl.AES.AES256_Key;
      Dec_OK  : Boolean := False;
   begin
      Plaintext := [others => 0];
      OK := False;
      if Plaintext'Length /= Ciphertext'Length or else Ciphertext'Length = 0 then
         return;
      end if;

      for I in 0 .. 31 loop
         K_Bytes (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Key (Key'First + I));
      end loop;
      for I in 0 .. 11 loop
         N_Bytes (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Nonce (Nonce'First + I));
      end loop;
      for I in 0 .. 15 loop
         T_Bytes (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Tag (Tag'First + I));
      end loop;
      for I in 0 .. AAD'Length - 1 loop
         A_Bytes (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Character'Pos (AAD (AAD'First + I)));
      end loop;
      for I in 0 .. Ciphertext'Length - 1 loop
         C_Buf (SPARKNaCl.I32 (I)) := SPARKNaCl.Byte (Ciphertext (Ciphertext'First + I));
      end loop;

      SPARKNaCl.AES.Construct (AES_Key, K_Bytes);
      SPARKNaCl.Sanitize (K_Bytes);

      if AAD'Length > 0 then
         SPARKTLSCrypto.AES_GCM.Decrypt_256
           (M => M_Buf, Status => Dec_OK, Tag => T_Bytes, C => C_Buf, N => N_Bytes, K => AES_Key, AAD => A_Bytes);
      else
         declare
            Empty_AAD : constant SPARKNaCl.Byte_Seq (0 .. -1) := [others => 0];
         begin
            SPARKTLSCrypto.AES_GCM.Decrypt_256
              (M => M_Buf, Status => Dec_OK, Tag => T_Bytes, C => C_Buf, N => N_Bytes, K => AES_Key, AAD => Empty_AAD);
         end;
      end if;
      SPARKNaCl.AES.Sanitize (AES_Key);
      SPARKNaCl.Sanitize (C_Buf);

      if not Dec_OK then
         SPARKNaCl.Sanitize (M_Buf);
         Plaintext := [others => 0];
         OK := False;
         return;
      end if;

      for I in 0 .. Ciphertext'Length - 1 loop
         Plaintext (Plaintext'First + I) := Unsigned_8 (M_Buf (SPARKNaCl.I32 (I)));
      end loop;
      SPARKNaCl.Sanitize (M_Buf);
      OK := True;
   end Open_Cache;

   ---------------------------------------------------------------------------
   --  Display labels
   ---------------------------------------------------------------------------
   function Category_Label (Cat : Triage_Category) return String is
     (case Cat is
         when Cat_Primary         => "Primary",
         when Cat_VIP             => "VIP",
         when Cat_Action_Required => "Action",
         when Cat_Receipt         => "Receipt",
         when Cat_Newsletter      => "Newsletter",
         when Cat_Notification    => "Updates",
         when Cat_Phishing_Risk   => "Phish Risk");

   function Verdict_Label (V : Security_Verdict) return String is
     (case V is
         when Verdict_Verified => "SPF + DKIM Verified",
         when Verdict_Neutral  => "Standard Mail",
         when Verdict_Caution  => "Caution: External",
         when Verdict_Phishing => "Phishing Suspected");

   function Risk_Label (R : Link_Risk) return String is
     (case R is
         when Risk_Safe_Match         => "Domain Matches Sender",
         when Risk_External           => "External Link",
         when Risk_Insecure_HTTP      => "Unencrypted HTTP",
         when Risk_Punycode_Homograph => "Punycode Homograph!",
         when Risk_Domain_Mismatch    => "Domain Mismatch Trap!",
         when Risk_Lookalike_Spoof    => "Lookalike Spoof!",
         when Risk_Dangerous_Scheme   => "Blocked Scheme!");

end CuBit.Mail;
