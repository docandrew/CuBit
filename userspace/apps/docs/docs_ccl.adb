------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  CCL RPC dispatcher implementation for docs.app (APP-010.13).
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.Document;

package body Docs_CCL is
   package DM renames Docs_Model;
   package CD renames CuBit.Document;
   use type CD.Document_Ptr;

   function Trim_Nat (N : Natural) return String is
      S : constant String := Natural'Image (N);
   begin
      return S (S'First + 1 .. S'Last);
   end Trim_Nat;

   procedure Write_Out (Text : String; Buf : out String; Len : out Natural) is
      L : constant Natural := Natural'Min (Text'Length, Buf'Length);
   begin
      Buf := [others => ' '];
      if L > 0 then
         Buf (Buf'First .. Buf'First + L - 1) := Text (Text'First .. Text'First + L - 1);
      end if;
      Len := L;
   end Write_Out;

   function Starts_With (S, Prefix : String) return Boolean is
     (S'Length >= Prefix'Length
      and then S (S'First .. S'First + Prefix'Length - 1) = Prefix);

   function After_Prefix (S, Prefix : String) return String is
      F : Natural := S'First + Prefix'Length;
   begin
      while F <= S'Last and then S (F) = ' ' loop
         F := F + 1;
      end loop;
      if F > S'Last then return ""; end if;
      return S (F .. S'Last);
   end After_Prefix;

   function Reading_Payload (M : DM.Reader_State) return String is
      Total : constant Natural := (if M.Doc /= null then M.Doc.Page_Count else 0);
      Fmt   : constant String := (if M.Doc /= null then CD.Doc_Detail (M.Doc.all) else "None");
   begin
      return "doc=" & DM.Filename_Str (M)
        & ";format=" & Fmt
        & ";page=" & Trim_Nat (M.Current_Page)
        & ";pages=" & Trim_Nat (Total)
        & ";section=" & DM.Current_Section_Title (M)
        & ";zoom=" & Trim_Nat (DM.Zoom_Pct (M.Zoom))
        & ";matches=" & Trim_Nat (M.Hit_Count);
   end Reading_Payload;

   procedure Dispatch
     (M        : in out DM.Reader_State;
      Request  : String;
      Response : out String;
      Resp_Len : out Natural;
      Changed  : out Boolean)
   is
   begin
      Changed := False;

      if Starts_With (Request, "open") or else Starts_With (Request, "docs.open") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "docs.open")
               then After_Prefix (Request, "docs.open")
               else After_Prefix (Request, "open"));
         begin
            if Arg = "epub" then
               DM.Load_Demo_Doc (M, 1);
            elsif Arg = "md" or else Arg = "markdown" then
               DM.Load_Demo_Doc (M, 2);
            else
               DM.Load_Demo_Doc (M, 0);
            end if;
            Changed := True;
            Write_Out ("ok opened " & DM.Filename_Str (M), Response, Resp_Len);
         end;

      elsif Starts_With (Request, "goto-page") or else Starts_With (Request, "docs.goto-page") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "docs.goto-page")
               then After_Prefix (Request, "docs.goto-page")
               else After_Prefix (Request, "goto-page"));
            N : Natural := 0;
         begin
            for C of Arg loop
               exit when C not in '0' .. '9';
               N := N * 10 + (Character'Pos (C) - Character'Pos ('0'));
            end loop;
            if N >= 1 then
               DM.Goto_Page (M, Positive (N));
               Changed := True;
               Write_Out ("ok page=" & Trim_Nat (M.Current_Page), Response, Resp_Len);
            else
               Write_Out ("err invalid page", Response, Resp_Len);
            end if;
         end;

      elsif Request = "next" or else Request = "docs.next" then
         DM.Next_Page (M);
         Changed := True;
         Write_Out ("ok page=" & Trim_Nat (M.Current_Page), Response, Resp_Len);

      elsif Request = "prev" or else Request = "docs.prev" then
         DM.Prev_Page (M);
         Changed := True;
         Write_Out ("ok page=" & Trim_Nat (M.Current_Page), Response, Resp_Len);

      elsif Starts_With (Request, "zoom") or else Starts_With (Request, "docs.zoom") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "docs.zoom")
               then After_Prefix (Request, "docs.zoom")
               else After_Prefix (Request, "zoom"));
         begin
            if Arg = "fit-width" then
               DM.Set_Zoom (M, DM.Zoom_Fit_Width);
            elsif Arg = "fit-page" then
               DM.Set_Zoom (M, DM.Zoom_Fit_Page);
            elsif Arg = "125" then
               DM.Set_Zoom (M, DM.Zoom_125);
            elsif Arg = "150" then
               DM.Set_Zoom (M, DM.Zoom_150);
            else
               DM.Set_Zoom (M, DM.Zoom_100);
            end if;
            Changed := True;
            Write_Out ("ok zoom=" & DM.Zoom_Label (M.Zoom), Response, Resp_Len);
         end;

      elsif Starts_With (Request, "search") or else Starts_With (Request, "docs.search") then
         declare
            Arg : constant String :=
              (if Starts_With (Request, "docs.search")
               then After_Prefix (Request, "docs.search")
               else After_Prefix (Request, "search"));
         begin
            DM.Set_Search (M, Arg);
            Changed := True;
            Write_Out ("ok hits=" & Trim_Nat (M.Hit_Count) & " page=" & Trim_Nat (M.Current_Page), Response, Resp_Len);
         end;

      elsif Request = "bookmark" or else Request = "docs.bookmark" then
         DM.Toggle_Bookmark (M);
         Changed := True;
         Write_Out ("ok bookmarks=" & Trim_Nat (M.Bookmark_Count), Response, Resp_Len);

      elsif Request = "outline" or else Request = "docs.outline" then
         declare
            Buf : String (1 .. 1536) := [others => ' '];
            Pos : Natural := 0;
            procedure Append (S : String) is
               L : constant Natural := Natural'Min (S'Length, Buf'Length - Pos);
            begin
               if L > 0 then
                  Buf (Pos + 1 .. Pos + L) := S (S'First .. S'First + L - 1);
                  Pos := Pos + L;
               end if;
            end Append;
         begin
            if M.Doc /= null then
               for I in 1 .. M.Doc.Outline_Count loop
                  Append
                    (CD.Outline_Title (M.Doc.Outline (I))
                     & " (p." & Trim_Nat (M.Doc.Outline (I).Target_Page) & ")" & ASCII.LF);
               end loop;
            end if;
            Write_Out (Buf (1 .. Pos), Response, Resp_Len);
         end;

      elsif Request = "info" or else Request = "docs.info" then
         Write_Out (Reading_Payload (M), Response, Resp_Len);

      else
         Write_Out ("err unknown op", Response, Resp_Len);
      end if;
   end Dispatch;
end Docs_CCL;
