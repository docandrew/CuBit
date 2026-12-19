------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
--
--  @summary
--  Implementation of Notes_Model: Markdown block parser/serializer, direct
--  block editing, instant full-text search, and automatic To-Do / @due(...)
--  aggregation across all notes.
------------------------------------------------------------------------------
pragma Ada_2022;
with Natural_Due_Dates;

package body Notes_Model is

   function To_Lower (Ch : Character) return Character is
     (if Ch in 'A' .. 'Z'
      then Character'Val (Character'Pos (Ch) - Character'Pos ('A') + Character'Pos ('a'))
      else Ch);

   function Contains_CI (Haystack, Needle : String) return Boolean is
   begin
      if Needle'Length = 0 then
         return True;
      end if;
      if Haystack'Length < Needle'Length then
         return False;
      end if;
      for S in Haystack'First .. Haystack'Last - Needle'Length + 1 loop
         declare
            Ok : Boolean := True;
         begin
            for O in 0 .. Needle'Length - 1 loop
               if To_Lower (Haystack (S + O)) /= To_Lower (Needle (Needle'First + O)) then
                  Ok := False;
                  exit;
               end if;
            end loop;
            if Ok then
               return True;
            end if;
         end;
      end loop;
      return False;
   end Contains_CI;

   function Trim_Right (Text : String) return String is
      L : Natural := Text'Last;
   begin
      while L >= Text'First and then (Text (L) = ' ' or else Text (L) = ASCII.HT or else Text (L) = ASCII.CR) loop
         L := L - 1;
      end loop;
      if L < Text'First then
         return "";
      end if;
      return Text (Text'First .. L);
   end Trim_Right;

   procedure Copy_Bounded (Dst : out String; Len : out Natural; Src : String) is
      N : constant Natural := Natural'Min (Src'Length, Dst'Length);
   begin
      Dst := [others => ' '];
      Len := N;
      if N > 0 then
         Dst (Dst'First .. Dst'First + N - 1) := Src (Src'First .. Src'First + N - 1);
      end if;
   end Copy_Bounded;

   procedure Append (Buf : in out String; Len : in out Natural; Text : String) is
      Avail : constant Natural := (if Len < Buf'Length then Buf'Length - Len else 0);
      Take  : constant Natural := Natural'Min (Avail, Text'Length);
   begin
      if Take > 0 then
         Buf (Buf'First + Len .. Buf'First + Len + Take - 1) :=
           Text (Text'First .. Text'First + Take - 1);
         Len := Len + Take;
      end if;
   end Append;

   function Format_Unsigned (V : Unsigned_64) return String is
      Img : constant String := Unsigned_64'Image (V);
   begin
      if Img'Length > 0 and then Img (Img'First) = ' ' then
         return Img (Img'First + 1 .. Img'Last);
      end if;
      return Img;
   end Format_Unsigned;

   --  Extract optional "@due(...)" tag from a line into Due_Text and strip it from Body_Text.
   procedure Split_Due_Tag
     (Raw      : String;
      Body_Out : out String;
      Body_Len : out Natural;
      Due_Out  : out String;
      Due_Len  : out Natural)
   is
      Tag    : constant String := "@due(";
      At_Pos : Natural := 0;
      Close  : Natural := 0;
   begin
      Body_Out := [others => ' '];
      Body_Len := 0;
      Due_Out := [others => ' '];
      Due_Len := 0;

      if Raw'Length >= Tag'Length + 1 then
         for I in Raw'First .. Raw'Last - Tag'Length loop
            if Raw (I .. I + Tag'Length - 1) = Tag then
               At_Pos := I;
               for J in I + Tag'Length .. Raw'Last loop
                  if Raw (J) = ')' then
                     Close := J;
                     exit;
                  end if;
               end loop;
               exit;
            end if;
         end loop;
      end if;

      if At_Pos > 0 and then Close > At_Pos + Tag'Length then
         Copy_Bounded (Due_Out, Due_Len, Raw (At_Pos + Tag'Length .. Close - 1));
         declare
            Before : constant String :=
              (if At_Pos > Raw'First then Trim_Right (Raw (Raw'First .. At_Pos - 1)) else "");
            After  : constant String :=
              (if Close < Raw'Last then Trim_Right (Raw (Close + 1 .. Raw'Last)) else "");
         begin
            if Before'Length > 0 and then After'Length > 0 then
               Copy_Bounded (Body_Out, Body_Len, Before & " " & After);
            elsif Before'Length > 0 then
               Copy_Bounded (Body_Out, Body_Len, Before);
            else
               Copy_Bounded (Body_Out, Body_Len, After);
            end if;
         end;
      else
         Copy_Bounded (Body_Out, Body_Len, Trim_Right (Raw));
      end if;
   end Split_Due_Tag;

   procedure Parse_Single_Line (Raw_Line : String; B : out Note_Block) is
      Line : constant String := Trim_Right (Raw_Line);
   begin
      B := (others => <>);
      if Line'Length >= 6 and then (Line (Line'First .. Line'First + 5) = "- [ ] "
                                    or else Line (Line'First .. Line'First + 5) = "* [ ] ")
      then
         B.Kind := Block_Todo;
         B.Checked := False;
         Split_Due_Tag (Line (Line'First + 6 .. Line'Last), B.Text, B.Text_Len, B.Due, B.Due_Len);
      elsif Line'Length >= 6 and then (Line (Line'First .. Line'First + 5) = "- [x] "
                                       or else Line (Line'First .. Line'First + 5) = "- [X] "
                                       or else Line (Line'First .. Line'First + 5) = "* [x] ")
      then
         B.Kind := Block_Todo;
         B.Checked := True;
         Split_Due_Tag (Line (Line'First + 6 .. Line'Last), B.Text, B.Text_Len, B.Due, B.Due_Len);
      elsif Line'Length >= 3 and then Line (Line'First .. Line'First + 2) = "## " then
         B.Kind := Block_Heading2;
         Copy_Bounded (B.Text, B.Text_Len, Line (Line'First + 3 .. Line'Last));
      elsif Line'Length >= 2 and then Line (Line'First .. Line'First + 1) = "# " then
         B.Kind := Block_Heading1;
         Copy_Bounded (B.Text, B.Text_Len, Line (Line'First + 2 .. Line'Last));
      elsif Line'Length >= 4 and then Line (Line'First .. Line'First + 3) = "    " then
         B.Kind := Block_Code;
         Copy_Bounded (B.Text, B.Text_Len, Line (Line'First + 4 .. Line'Last));
      else
         B.Kind := Block_Paragraph;
         Copy_Bounded (B.Text, B.Text_Len, Line);
      end if;
   end Parse_Single_Line;

   procedure Parse_Markdown (Note : in out Note_Record; Markdown : String) is
      Pos : Natural := Markdown'First;
   begin
      Note.Block_Total := 0;
      while Pos <= Markdown'Last and then Note.Block_Total < Max_Blocks loop
         declare
            Line_End : Natural := Pos;
         begin
            while Line_End <= Markdown'Last and then Markdown (Line_End) /= ASCII.LF loop
               Line_End := Line_End + 1;
            end loop;
            declare
               Raw : constant String :=
                 (if Line_End > Pos then Trim_Right (Markdown (Pos .. Line_End - 1)) else "");
               Blk : Note_Block;
            begin
               if Raw'Length > 0 then
                  Parse_Single_Line (Raw, Blk);
                  Note.Block_Total := Note.Block_Total + 1;
                  Note.Blocks (Note.Block_Total) := Blk;
               end if;
            end;
            Pos := Line_End + 1;
         end;
      end loop;
      if Note.Block_Total = 0 then
         Note.Block_Total := 1;
         Note.Blocks (1) := (Kind => Block_Paragraph, others => <>);
      end if;
   end Parse_Markdown;

   procedure Serialize_Markdown (Note : Note_Record; Buffer : out String; Length : out Natural) is
      NL : constant String := [1 => ASCII.LF];
   begin
      Buffer := [others => ' '];
      Length := 0;
      for I in 1 .. Note.Block_Total loop
         declare
            B : Note_Block renames Note.Blocks (I);
         begin
            case B.Kind is
               when Block_Heading1 =>
                  Append (Buffer, Length, "# " & Block_Text (B) & NL & NL);
               when Block_Heading2 =>
                  Append (Buffer, Length, "## " & Block_Text (B) & NL);
               when Block_Todo =>
                  Append (Buffer, Length, (if B.Checked then "- [x] " else "- [ ] ") & Block_Text (B));
                  if B.Due_Len > 0 then
                     Append (Buffer, Length, " @due(" & Block_Due (B) & ")");
                  end if;
                  Append (Buffer, Length, NL);
               when Block_Code =>
                  Append (Buffer, Length, "    " & Block_Text (B) & NL);
               when Block_Paragraph =>
                  Append (Buffer, Length, Block_Text (B) & NL);
            end case;
         end;
      end loop;
   end Serialize_Markdown;

   procedure Initialize (M : out Model_State; Seed_Examples : Boolean := True) is
      NL  : constant Character := ASCII.LF;
      Idx : Note_Count;
   begin
      M := (others => <>);
      if Seed_Examples then
         Create_Note (M, "Welcome to CuBit Notes", NB_Personal, "Today", Idx);
         Parse_Markdown
           (M.Notes (Idx),
            "# Welcome to CuBit Notes" & NL &
            "Fast, local-first notes saved as plain Markdown (.md). Checkboxes sync directly with Calendar:" & NL &
            "- [ ] Try creating a new note or Smart List template @due(Today)" & NL &
            "## Tips & Shortcuts" & NL &
            "Press Ctrl+N for a new note, or type '[] ' on any line to turn it into a checkbox. Add @due(Fri 14:00) to schedule it on your Calendar.");
         M.Notes (Idx).Modified := False;

         M.Selected_Note_Id := M.Notes (1).Id;
         M.Active_Block := 3;
      end if;
      Rebuild_Indices (M);
   end Initialize;

   function Note_Matches (M : Model_State; Note : Note_Record) return Boolean is
   begin
      if M.Notebook_Filter in 1 .. 4
        and then Notebook_Kind'Pos (Note.Notebook) + 1 /= M.Notebook_Filter
      then
         return False;
      end if;
      if M.Filter_Len = 0 then
         return True;
      end if;
      declare
         Q : constant String := M.Filter_Text (1 .. M.Filter_Len);
      begin
         if Contains_CI (Note_Title (Note), Q)
           or else Contains_CI (Notebook_Label (Note.Notebook), Q)
         then
            return True;
         end if;
         for B in 1 .. Note.Block_Total loop
            if Contains_CI (Block_Text (Note.Blocks (B)), Q)
              or else Contains_CI (Block_Due (Note.Blocks (B)), Q)
            then
               return True;
            end if;
         end loop;
      end;
      return False;
   end Note_Matches;

   procedure Rebuild_Indices (M : in out Model_State) is
      Vis_N  : Note_Count := 0;
      Open_N : Todo_Count := 0;
      All_T  : Todo_Count := 0;
      Q      : constant String := (if M.Filter_Len > 0 then M.Filter_Text (1 .. M.Filter_Len) else "");
   begin
      --  1. Build visible notes list (pinned first, then order).
      for Pass in 1 .. 2 loop
         for I in 1 .. M.Note_Total loop
            if ((Pass = 1 and then M.Notes (I).Pinned)
                or else (Pass = 2 and then not M.Notes (I).Pinned))
              and then Note_Matches (M, M.Notes (I))
            then
               Vis_N := Vis_N + 1;
               M.Visible_Notes (Vis_N) := I;
            end if;
         end loop;
      end loop;
      M.Visible_Count := Vis_N;

      --  Preserve selected note ID across filters.
      M.Selected_Row := 0;
      if Vis_N > 0 then
         for R in 1 .. Vis_N loop
            if M.Notes (M.Visible_Notes (R)).Id = M.Selected_Note_Id then
               M.Selected_Row := R;
               exit;
            end if;
         end loop;
         if M.Selected_Row = 0 then
            M.Selected_Row := 1;
            M.Selected_Note_Id := M.Notes (M.Visible_Notes (1)).Id;
            M.Active_Block := 1;
         end if;
      else
         M.Selected_Note_Id := 0;
         M.Active_Block := 0;
      end if;

      --  2. Automatically extract ALL checkboxes across ALL notes (open first, then completed).
      for Pass in 1 .. 2 loop
         for N_Slot in 1 .. M.Note_Total loop
            for B_Slot in 1 .. M.Notes (N_Slot).Block_Total loop
               declare
                  B : Note_Block renames M.Notes (N_Slot).Blocks (B_Slot);
               begin
                  if B.Kind = Block_Todo then
                     if Pass = 1 and then not B.Checked then
                        if Open_N < Max_Todos then
                           Open_N := Open_N + 1;
                        end if;
                     end if;
                     if ((Pass = 1 and then not B.Checked)
                         or else (Pass = 2 and then B.Checked))
                       and then (Q'Length = 0
                                 or else Contains_CI (Block_Text (B), Q)
                                 or else Contains_CI (Block_Due (B), Q)
                                 or else Contains_CI (Note_Title (M.Notes (N_Slot)), Q))
                     then
                        if All_T < Max_Todos then
                           All_T := All_T + 1;
                           M.Todos (All_T) :=
                             (Note_Slot  => N_Slot,
                              Note_Id    => M.Notes (N_Slot).Id,
                              Block_Slot => B_Slot,
                              Checked    => B.Checked,
                              Text       => B.Text,
                              Text_Len   => B.Text_Len,
                              Due        => B.Due,
                              Due_Len    => B.Due_Len);
                        end if;
                     end if;
                  end if;
               end;
            end loop;
         end loop;
      end loop;

      M.Todo_Total := All_T;
      M.Open_Todo_Total := Open_N;
      if M.Selected_Todo > All_T then
         M.Selected_Todo := All_T;
      elsif M.Selected_Todo = 0 and then All_T > 0 then
         M.Selected_Todo := 1;
      end if;

      --  Clamp Active_Block within selected note.
      if Has_Selected_Note (M) then
         declare
            Slot : constant Note_Index := Selected_Note_Slot (M);
         begin
            if M.Notes (Slot).Block_Total = 0 then
               M.Active_Block := 0;
            elsif M.Active_Block = 0 then
               M.Active_Block := 1;
            elsif M.Active_Block > M.Notes (Slot).Block_Total then
               M.Active_Block := M.Notes (Slot).Block_Total;
            end if;
         end;
      end if;
   end Rebuild_Indices;

   procedure Create_Note
     (M         : in out Model_State;
      Title     : String;
      Notebook  : Notebook_Kind;
      Updated   : String := "Just now";
      Created   : out Note_Count)
   is
      T_Name : constant String := (if Title'Length > 0 then Title else "Untitled Note");
   begin
      Created := 0;
      if M.Note_Total = Max_Notes then
         return;
      end if;
      M.Note_Total := M.Note_Total + 1;
      Created := M.Note_Total;
      M.Notes (Created) := (others => <>);
      M.Notes (Created).Id := M.Next_Note_Id;
      if M.Next_Note_Id < Positive'Last then
         M.Next_Note_Id := M.Next_Note_Id + 1;
      end if;
      Copy_Bounded (M.Notes (Created).Title, M.Notes (Created).Title_Len, T_Name);
      M.Notes (Created).Notebook := Notebook;
      Copy_Bounded (M.Notes (Created).Updated, M.Notes (Created).Updated_Len, Updated);
      M.Notes (Created).Modified := True;
      M.Notes (Created).Block_Total := 2;
      M.Notes (Created).Blocks (1).Kind := Block_Heading1;
      Copy_Bounded (M.Notes (Created).Blocks (1).Text, M.Notes (Created).Blocks (1).Text_Len, T_Name);
      M.Notes (Created).Blocks (2).Kind := Block_Paragraph;
      M.Selected_Note_Id := M.Notes (Created).Id;
      M.Active_Block := 2;
      Rebuild_Indices (M);
   end Create_Note;

   procedure Delete_Selected_Note (M : in out Model_State) is
      Slot : Note_Index;
   begin
      if not Has_Selected_Note (M) then
         return;
      end if;
      Slot := Selected_Note_Slot (M);
      for I in Slot .. M.Note_Total - 1 loop
         M.Notes (I) := M.Notes (I + 1);
      end loop;
      M.Note_Total := M.Note_Total - 1;
      M.Todos_Revision := M.Todos_Revision + 1;
      Rebuild_Indices (M);
   end Delete_Selected_Note;

   procedure Mark_All_Saved (M : in out Model_State) is
   begin
      for I in 1 .. M.Note_Total loop
         M.Notes (I).Modified := False;
      end loop;
   end Mark_All_Saved;

   procedure Update_Note_Title (M : in out Model_State; Note_Slot : Note_Index; Title : String) is
   begin
      if Note_Slot > M.Note_Total then
         return;
      end if;
      Copy_Bounded (M.Notes (Note_Slot).Title, M.Notes (Note_Slot).Title_Len, Title);
      M.Notes (Note_Slot).Modified := True;
   end Update_Note_Title;

   procedure Anchor_Due_In_Place
     (M       : Model_State;
      Due_Buf : in out String;
      Due_Len : in out Natural)
   is
      Out_S    : String (1 .. Max_Due_Len) := [others => ' '];
      Out_L    : Natural := 0;
      Anchored : Boolean := False;
   begin
      if Due_Len = 0 then
         return;
      end if;
      Natural_Due_Dates.Normalize_Due
        (Raw      => Due_Buf (Due_Buf'First .. Due_Buf'First + Due_Len - 1),
         Today_Y  => M.Today_Year,
         Today_M  => M.Today_Month,
         Today_D  => M.Today_Day,
         Out_Buf  => Out_S,
         Out_Len  => Out_L,
         Anchored => Anchored);
      if Anchored and then Out_L > 0 then
         Copy_Bounded (Due_Buf, Due_Len, Out_S (1 .. Out_L));
      end if;
   end Anchor_Due_In_Place;

   procedure Set_Today
     (M     : in out Model_State;
      Year  : Civil_Time.Year_Number;
      Month : Civil_Time.Month_Number;
      Day   : Civil_Time.Day_Number)
   is
   begin
      M.Today_Year := Year;
      M.Today_Month := Month;
      M.Today_Day := Day;
   end Set_Today;

   procedure Update_Block_Text
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index;
      Raw_Text   : String)
   is
      B : Note_Block renames M.Notes (Note_Slot).Blocks (Block_Slot);
   begin
      if Note_Slot > M.Note_Total or else Block_Slot > M.Notes (Note_Slot).Block_Total then
         return;
      end if;
      --  Smart Markdown prefix detection when editing directly in preview!
      if Raw_Text'Length >= 6 and then (Raw_Text (Raw_Text'First .. Raw_Text'First + 5) = "- [ ] "
                                        or else Raw_Text (Raw_Text'First .. Raw_Text'First + 5) = "- [x] ")
      then
         B.Kind := Block_Todo;
         B.Checked := (Raw_Text (Raw_Text'First + 3) = 'x');
         Split_Due_Tag (Raw_Text (Raw_Text'First + 6 .. Raw_Text'Last), B.Text, B.Text_Len, B.Due, B.Due_Len);
         Anchor_Due_In_Place (M, B.Due, B.Due_Len);
      elsif Raw_Text'Length >= 3 and then Raw_Text (Raw_Text'First .. Raw_Text'First + 2) = "[] " then
         B.Kind := Block_Todo;
         B.Checked := False;
         Split_Due_Tag (Raw_Text (Raw_Text'First + 3 .. Raw_Text'Last), B.Text, B.Text_Len, B.Due, B.Due_Len);
         Anchor_Due_In_Place (M, B.Due, B.Due_Len);
      elsif Raw_Text'Length >= 3 and then Raw_Text (Raw_Text'First .. Raw_Text'First + 2) = "## " then
         B.Kind := Block_Heading2;
         Copy_Bounded (B.Text, B.Text_Len, Raw_Text (Raw_Text'First + 3 .. Raw_Text'Last));
         B.Due_Len := 0;
      elsif Raw_Text'Length >= 2 and then Raw_Text (Raw_Text'First .. Raw_Text'First + 1) = "# " then
         B.Kind := Block_Heading1;
         Copy_Bounded (B.Text, B.Text_Len, Raw_Text (Raw_Text'First + 2 .. Raw_Text'Last));
         B.Due_Len := 0;
      elsif B.Kind = Block_Todo then
         Split_Due_Tag (Raw_Text, B.Text, B.Text_Len, B.Due, B.Due_Len);
         Anchor_Due_In_Place (M, B.Due, B.Due_Len);
      else
         Split_Due_Tag (Raw_Text, B.Text, B.Text_Len, B.Due, B.Due_Len);
         if B.Due_Len > 0 then
            B.Kind := Block_Todo;
            B.Checked := False;
            Anchor_Due_In_Place (M, B.Due, B.Due_Len);
         end if;
      end if;

      --  Keep note title synced with first H1 heading if editing block 1.
      if Block_Slot = 1 and then B.Kind = Block_Heading1 and then B.Text_Len > 0 then
         Copy_Bounded (M.Notes (Note_Slot).Title, M.Notes (Note_Slot).Title_Len, Block_Text (B));
      end if;

      M.Notes (Note_Slot).Modified := True;
      if B.Kind = Block_Todo then
         M.Todos_Revision := M.Todos_Revision + 1;
      end if;
      Rebuild_Indices (M);
   end Update_Block_Text;

   procedure Set_Block_Due
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index;
      Due_Expr   : String)
   is
   begin
      if Note_Slot > M.Note_Total or else Block_Slot > M.Notes (Note_Slot).Block_Total then
         return;
      end if;
      declare
         B : Note_Block renames M.Notes (Note_Slot).Blocks (Block_Slot);
      begin
         if Due_Expr'Length = 0 then
            B.Due := [others => ' '];
            B.Due_Len := 0;
         else
            if B.Kind = Block_Paragraph then
               B.Kind := Block_Todo;
               B.Checked := False;
            end if;
            Copy_Bounded (B.Due, B.Due_Len, Due_Expr);
            Anchor_Due_In_Place (M, B.Due, B.Due_Len);
         end if;
         M.Notes (Note_Slot).Modified := True;
         M.Todos_Revision := M.Todos_Revision + 1;
         Rebuild_Indices (M);
      end;
   end Set_Block_Due;

   procedure Toggle_Block_Checked
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index)
   is
   begin
      if Note_Slot > M.Note_Total or else Block_Slot > M.Notes (Note_Slot).Block_Total then
         return;
      end if;
      if M.Notes (Note_Slot).Blocks (Block_Slot).Kind = Block_Todo then
         M.Notes (Note_Slot).Blocks (Block_Slot).Checked :=
           not M.Notes (Note_Slot).Blocks (Block_Slot).Checked;
         M.Notes (Note_Slot).Modified := True;
         M.Todos_Revision := M.Todos_Revision + 1;
         Rebuild_Indices (M);
      end if;
   end Toggle_Block_Checked;

   procedure Convert_Or_Insert_Todo
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : in out Block_Count)
   is
      New_Slot : Block_Count := 0;
   begin
      if Note_Slot > M.Note_Total then
         return;
      end if;
      if Block_Slot in 1 .. M.Notes (Note_Slot).Block_Total
        and then M.Notes (Note_Slot).Blocks (Block_Slot).Kind = Block_Paragraph
      then
         M.Notes (Note_Slot).Blocks (Block_Slot).Kind := Block_Todo;
         M.Notes (Note_Slot).Blocks (Block_Slot).Checked := False;
         M.Notes (Note_Slot).Modified := True;
         M.Todos_Revision := M.Todos_Revision + 1;
         Rebuild_Indices (M);
      else
         Insert_Block_After (M, Note_Slot, Block_Slot, Block_Todo, New_Slot);
         if New_Slot > 0 then
            Block_Slot := New_Slot;
         end if;
      end if;
   end Convert_Or_Insert_Todo;

   procedure Insert_Block_After
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      After_Slot : Block_Count;
      Kind       : Block_Kind;
      New_Slot   : out Block_Count)
   is
      Total : Block_Count;
      Pos   : Block_Index;
   begin
      New_Slot := 0;
      if Note_Slot > M.Note_Total or else M.Notes (Note_Slot).Block_Total = Max_Blocks then
         return;
      end if;
      Total := M.Notes (Note_Slot).Block_Total;
      Pos := Block_Index (Natural'Min (After_Slot, Total) + 1);
      for I in reverse Pos .. Total loop
         M.Notes (Note_Slot).Blocks (I + 1) := M.Notes (Note_Slot).Blocks (I);
      end loop;
      M.Notes (Note_Slot).Blocks (Pos) := (Kind => Kind, others => <>);
      M.Notes (Note_Slot).Block_Total := Total + 1;
      M.Notes (Note_Slot).Modified := True;
      M.Active_Block := Pos;
      New_Slot := Pos;
      if Kind = Block_Todo then
         M.Todos_Revision := M.Todos_Revision + 1;
      end if;
      Rebuild_Indices (M);
   end Insert_Block_After;

   procedure Delete_Block
     (M          : in out Model_State;
      Note_Slot  : Note_Index;
      Block_Slot : Block_Index)
   is
      Total : Block_Count;
   begin
      if Note_Slot > M.Note_Total or else M.Notes (Note_Slot).Block_Total <= 1
        or else Block_Slot > M.Notes (Note_Slot).Block_Total
      then
         return;
      end if;
      Total := M.Notes (Note_Slot).Block_Total;
      for I in Block_Slot .. Total - 1 loop
         M.Notes (Note_Slot).Blocks (I) := M.Notes (Note_Slot).Blocks (I + 1);
      end loop;
      M.Notes (Note_Slot).Block_Total := Total - 1;
      M.Notes (Note_Slot).Modified := True;
      if M.Active_Block > 1 and then M.Active_Block >= Block_Slot then
         M.Active_Block := M.Active_Block - 1;
      end if;
      M.Todos_Revision := M.Todos_Revision + 1;
      Rebuild_Indices (M);
   end Delete_Block;

   procedure Append_Markdown_Line
     (M         : in out Model_State;
      Note_Slot : Note_Index;
      Line      : String;
      Added     : out Boolean)
   is
      B : Note_Block;
   begin
      Added := False;
      if Note_Slot > M.Note_Total or else M.Notes (Note_Slot).Block_Total = Max_Blocks then
         return;
      end if;
      Parse_Single_Line (Line, B);
      M.Notes (Note_Slot).Block_Total := M.Notes (Note_Slot).Block_Total + 1;
      M.Notes (Note_Slot).Blocks (M.Notes (Note_Slot).Block_Total) := B;
      M.Notes (Note_Slot).Modified := True;
      if B.Kind = Block_Todo then
         M.Todos_Revision := M.Todos_Revision + 1;
      end if;
      Rebuild_Indices (M);
      Added := True;
   end Append_Markdown_Line;

   procedure Toggle_Todo_By_Index (M : in out Model_State; Index : Todo_Count) is
   begin
      if Index in 1 .. M.Todo_Total then
         declare
            T : constant Todo_Entry := M.Todos (Index);
         begin
            Toggle_Block_Checked (M, T.Note_Slot, T.Block_Slot);
         end;
      end if;
   end Toggle_Todo_By_Index;

   procedure Set_Filter (M : in out Model_State; Text : String) is
   begin
      Copy_Bounded (M.Filter_Text, M.Filter_Len, Text);
      Rebuild_Indices (M);
   end Set_Filter;

   procedure Set_Notebook_Filter (M : in out Model_State; Filter_Slot : Natural) is
   begin
      M.Notebook_Filter := (if Filter_Slot <= 4 then Filter_Slot else 0);
      Rebuild_Indices (M);
   end Set_Notebook_Filter;

   procedure Select_Note_Row (M : in out Model_State; Row : Note_Count) is
   begin
      if Row in 1 .. M.Visible_Count then
         M.Selected_Row := Row;
         M.Selected_Note_Id := M.Notes (M.Visible_Notes (Row)).Id;
         M.Active_Block := 1;
      end if;
   end Select_Note_Row;

   procedure Select_Note_By_Id (M : in out Model_State; Id : Positive) is
   begin
      M.Selected_Note_Id := Id;
      Rebuild_Indices (M);
   end Select_Note_By_Id;

   procedure Jump_To_Todo (M : in out Model_State; Index : Todo_Count) is
   begin
      if Index in 1 .. M.Todo_Total then
         declare
            T : constant Todo_Entry := M.Todos (Index);
         begin
            M.Selected_Todo := Index;
            M.Selected_Note_Id := T.Note_Id;
            M.Active_Block := T.Block_Slot;
            Rebuild_Indices (M);
            M.Active_Block := T.Block_Slot;
         end;
      end if;
   end Jump_To_Todo;

   function Selected_Note_Slot (M : Model_State) return Note_Index is
     (M.Visible_Notes (M.Selected_Row));

   function Note_Slot_At_Row (M : Model_State; Row : Note_Index) return Note_Index is
     (M.Visible_Notes (Row));

   function Note_Open_Todos (Note : Note_Record) return Natural is
      N : Natural := 0;
   begin
      for I in 1 .. Note.Block_Total loop
         if Note.Blocks (I).Kind = Block_Todo and then not Note.Blocks (I).Checked then
            N := N + 1;
         end if;
      end loop;
      return N;
   end Note_Open_Todos;

   function Note_Word_Count (Note : Note_Record) return Natural is
      Count   : Natural := 0;
      In_Word : Boolean := False;
   begin
      for I in 1 .. Note.Block_Total loop
         In_Word := False;
         for Ch of Block_Text (Note.Blocks (I)) loop
            if Ch = ' ' or else Ch = ASCII.HT then
               In_Word := False;
            elsif not In_Word then
               In_Word := True;
               Count := Count + 1;
            end if;
         end loop;
      end loop;
      return Count;
   end Note_Word_Count;

   function Note_Title (Note : Note_Record) return String is
     (if Note.Title_Len > 0 then Note.Title (1 .. Note.Title_Len) else "Untitled");

   function Note_Updated (Note : Note_Record) return String is
     (if Note.Updated_Len > 0 then Note.Updated (1 .. Note.Updated_Len) else "-");

   function Block_Text (B : Note_Block) return String is
     (if B.Text_Len > 0 then B.Text (1 .. B.Text_Len) else "");

   function Block_Due (B : Note_Block) return String is
     (if B.Due_Len > 0 then B.Due (1 .. B.Due_Len) else "");

   function Block_Edit_String (B : Note_Block) return String is
   begin
      if B.Kind = Block_Todo and then B.Due_Len > 0 then
         return Block_Text (B) & " @due(" & Block_Due (B) & ")";
      else
         return Block_Text (B);
      end if;
   end Block_Edit_String;

   function Todo_Text (T : Todo_Entry) return String is
     (if T.Text_Len > 0 then T.Text (1 .. T.Text_Len) else "(empty to-do)");

   function Todo_Due (T : Todo_Entry) return String is
     (if T.Due_Len > 0 then T.Due (1 .. T.Due_Len) else "");

   function Notebook_Label (NB : Notebook_Kind) return String is
     (case NB is
        when NB_Personal => "Personal",
        when NB_Work     => "Work",
        when NB_Ideas    => "Ideas",
        when NB_Vault    => "Vault");

   function Template_Label (T : Template_Kind) return String is
     (case T is
        when Tmpl_Grocery   => "Grocery List",
        when Tmpl_Meal_Plan => "Weekly Meal Plan",
        when Tmpl_Packing   => "Travel Packing",
        when Tmpl_Errands   => "Errands Checklist",
        when Tmpl_Meeting   => "Meeting Notes");

   function Note_Checked_Todos (Note : Note_Record) return Natural is
      Count : Natural := 0;
   begin
      for I in 1 .. Note.Block_Total loop
         if Note.Blocks (I).Kind = Block_Todo and then Note.Blocks (I).Checked then
            Count := Count + 1;
         end if;
      end loop;
      return Count;
   end Note_Checked_Todos;

   procedure Create_From_Template
     (M        : in out Model_State;
      Template : Template_Kind;
      Created  : out Note_Count)
   is
      LF : constant Character := ASCII.LF;
      NB : constant Notebook_Kind := (if Template = Tmpl_Meeting then NB_Work else NB_Personal);
   begin
      Create_Note (M, Template_Label (Template), NB, "Just now", Created);
      if Created = 0 then
         return;
      end if;
      case Template is
         when Tmpl_Grocery =>
            Parse_Markdown
              (M.Notes (Created),
               "# Grocery List" & LF
               & "## Produce" & LF
               & "- [ ] Spinach & mixed greens" & LF
               & "- [ ] Apples, lemons & avocados" & LF
               & "## Pantry & Bakery" & LF
               & "- [ ] Sourdough bread" & LF
               & "- [ ] Olive oil & pasta" & LF
               & "## Dairy & Protein" & LF
               & "- [ ] Eggs (dozen)" & LF
               & "- [ ] Greek yogurt" & LF
               & "- [ ] Chicken thighs or salmon");
         when Tmpl_Meal_Plan =>
            Parse_Markdown
              (M.Notes (Created),
               "# Weekly Meal Plan" & LF
               & "## Dinners (synced to Calendar)" & LF
               & "- [ ] Wed Dinner: Garlic butter salmon & rice @due(2026-12-16)" & LF
               & "- [ ] Thu Dinner: Pasta marinara & green salad @due(2026-12-17)" & LF
               & "- [ ] Fri Dinner: Homemade pizza night @due(2026-12-18)" & LF
               & "- [ ] Sat Dinner: Chili & cornbread @due(2026-12-19)" & LF
               & "- [ ] Sun Prep: Weekly grocery run & meal prep @due(2026-12-20)" & LF
               & "## Notes & Ideas" & LF
               & "Keep lunches simple with leftovers and soup.");
         when Tmpl_Packing =>
            Parse_Markdown
              (M.Notes (Created),
               "# Travel Packing List" & LF
               & "## Essentials" & LF
               & "- [ ] ID / passport & wallet" & LF
               & "- [ ] Laptop, phone & USB-C chargers" & LF
               & "## Clothing & Gear" & LF
               & "- [ ] Warm layers & weather shell" & LF
               & "- [ ] Toiletries & medications" & LF
               & "- [ ] Headphones & water bottle");
         when Tmpl_Errands =>
            Parse_Markdown
              (M.Notes (Created),
               "# Errands Checklist" & LF
               & "## Around Town" & LF
               & "- [ ] Drop off return packages @due(today)" & LF
               & "- [ ] Pick up dry cleaning" & LF
               & "- [ ] Refill prescriptions @due(tomorrow)" & LF
               & "- [ ] Top off tire pressure & washer fluid");
         when Tmpl_Meeting =>
            Parse_Markdown
              (M.Notes (Created),
               "# Meeting Notes" & LF
               & "## Agenda & Discussion" & LF
               & "- Key topic and decisions" & LF
               & "## Action Items" & LF
               & "- [ ] Send recap notes to team @due(today)" & LF
               & "- [ ] Schedule follow-up milestone review @due(tomorrow)");
      end case;
      M.Notes (Created).Modified := True;
      M.Todos_Revision := M.Todos_Revision + 1;
      Rebuild_Indices (M);
      M.Active_Block := (if M.Notes (Created).Block_Total >= 3 then 3 else 1);
   end Create_From_Template;

   procedure Clear_Checked_Blocks
     (M         : in out Model_State;
      Note_Slot : Note_Index;
      Removed   : out Natural)
   is
      Write_Idx : Block_Count := 0;
   begin
      Removed := 0;
      if Note_Slot > M.Note_Total then
         return;
      end if;
      for I in 1 .. M.Notes (Note_Slot).Block_Total loop
         if M.Notes (Note_Slot).Blocks (I).Kind = Block_Todo
           and then M.Notes (Note_Slot).Blocks (I).Checked
         then
            Removed := Removed + 1;
         else
            Write_Idx := Write_Idx + 1;
            if Write_Idx /= I then
               M.Notes (Note_Slot).Blocks (Write_Idx) := M.Notes (Note_Slot).Blocks (I);
            end if;
         end if;
      end loop;
      if Removed > 0 then
         if Write_Idx = 0 then
            Write_Idx := 1;
            M.Notes (Note_Slot).Blocks (1) := (Kind => Block_Paragraph, others => <>);
         end if;
         M.Notes (Note_Slot).Block_Total := Write_Idx;
         M.Notes (Note_Slot).Modified := True;
         if M.Active_Block > Write_Idx then
            M.Active_Block := Write_Idx;
         end if;
         M.Todos_Revision := M.Todos_Revision + 1;
         Rebuild_Indices (M);
      end if;
   end Clear_Checked_Blocks;

end Notes_Model;
