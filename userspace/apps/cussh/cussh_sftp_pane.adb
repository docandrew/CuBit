------------------------------------------------------------------------------
--  CuBit
--  Copyright (C) 2026 Jon Andrew
--  SPDX-License-Identifier: GPL-3.0-or-later
------------------------------------------------------------------------------
pragma Ada_2022;
with CuBit.UI.Icons;
with CuBit.UI.Widgets;

package body CuSSH_SFTP_Pane is

   package Icons   renames CuBit.UI.Icons;
   package Tables  renames CuBit.UI.Tables;
   package Widgets renames CuBit.UI.Widgets;

   use type CuSSH_SFTP_Client.Dir_Array_Access;
   use type Tables.Sort_Order;

   function Trim_Nat (N : Unsigned_64) return String is
      Img : constant String := Unsigned_64'Image (N);
   begin
      return Img (Img'First + 1 .. Img'Last);
   end Trim_Nat;

   function Two_Digit (N : Natural) return String is
      V : constant Natural := N mod 100;
   begin
      return [1 => Character'Val (Character'Pos ('0') + V / 10),
              2 => Character'Val (Character'Pos ('0') + V mod 10)];
   end Two_Digit;

   function Four_Digit (N : Natural) return String is
      V : constant Natural := N mod 10_000;
   begin
      return Two_Digit (V / 100) & Two_Digit (V mod 100);
   end Four_Digit;

   function Format_Size (Size : Unsigned_64; Is_Dir : Boolean) return String is
   begin
      if Is_Dir then
         return "--";
      elsif Size < 1_024 then
         return Trim_Nat (Size) & " B";
      elsif Size < 1024 * 1024 then
         declare
            Whole : constant Unsigned_64 := Size / 1_024;
            Frac  : constant Unsigned_64 := ((Size mod 1_024) * 10) / 1_024;
         begin
            return Trim_Nat (Whole) & "." & Trim_Nat (Frac) & " K";
         end;
      elsif Size < 1024 * 1024 * 1024 then
         declare
            Whole : constant Unsigned_64 := Size / (1024 * 1024);
            Frac  : constant Unsigned_64 := ((Size mod (1024 * 1024)) * 10) / (1024 * 1024);
         begin
            return Trim_Nat (Whole) & "." & Trim_Nat (Frac) & " M";
         end;
      else
         declare
            Whole : constant Unsigned_64 := Size / (1024 * 1024 * 1024);
            Frac  : constant Unsigned_64 := ((Size mod (1024 * 1024 * 1024)) * 10) / (1024 * 1024 * 1024);
         begin
            return Trim_Nat (Whole) & "." & Trim_Nat (Frac) & " G";
         end;
      end if;
   end Format_Size;

   function Format_Mode (Perms : Unsigned_32; Is_Dir, Is_Link : Boolean) return String is
      S : String (1 .. 10) := "----------";
      function Bit (Mask : Unsigned_32; Ch : Character) return Character is
        (if (Perms and Mask) /= 0 then Ch else '-');
   begin
      if Is_Dir then
         S (1) := 'd';
      elsif Is_Link then
         S (1) := 'l';
      end if;
      S (2)  := Bit (8#400#, 'r');
      S (3)  := Bit (8#200#, 'w');
      S (4)  := Bit (8#100#, 'x');
      S (5)  := Bit (8#040#, 'r');
      S (6)  := Bit (8#020#, 'w');
      S (7)  := Bit (8#010#, 'x');
      S (8)  := Bit (8#004#, 'r');
      S (9)  := Bit (8#002#, 'w');
      S (10) := Bit (8#001#, 'x');
      return S;
   end Format_Mode;

   --  Howard Hinnant's civil-from-days algorithm (UTC YYYY-MM-DD HH:MM).
   function Format_Mtime (Epoch_Sec : Unsigned_32) return String is
      Days : Long_Long_Integer;
      Rem_S : Unsigned_32;
      Hour, Min : Natural;
      Z, Era, DOE, YOE, Year, DOY, MP, Day, Month : Long_Long_Integer;
   begin
      if Epoch_Sec = 0 then
         return "--";
      end if;
      Days := Long_Long_Integer (Epoch_Sec / 86_400);
      Rem_S := Epoch_Sec mod 86_400;
      Hour := Natural (Rem_S / 3_600);
      Min := Natural ((Rem_S mod 3_600) / 60);

      Z := Days + 719_468;
      Era := (if Z >= 0 then Z else Z - 146_096) / 146_097;
      DOE := Z - Era * 146_097;
      YOE := (DOE - DOE / 1_460 + DOE / 36_524 - DOE / 146_096) / 365;
      Year := YOE + Era * 400;
      DOY := DOE - (365 * YOE + YOE / 4 - YOE / 100);
      MP := (5 * DOY + 2) / 153;
      Day := DOY - (153 * MP + 2) / 5 + 1;
      Month := MP + (if MP < 10 then 3 else -9);
      if Month <= 2 then
         Year := Year + 1;
      end if;

      return Four_Digit (Natural (Year)) & "-" & Two_Digit (Natural (Month))
        & "-" & Two_Digit (Natural (Day)) & " " & Two_Digit (Hour) & ":" & Two_Digit (Min);
   end Format_Mtime;

   procedure Initialize (P : out Pane_State) is
   begin
      P := (others => <>);
      P.Open := True;
      P.Follow_CWD := True;
      P.Columns :=
        (Count        => 4,
         Width        => [1 => 140, 2 => 58, 3 => 86, 4 => 142, others => 64],
         Minimum      => [1 => 80,  2 => 48, 3 => 72, 4 => 96,  others => 32],
         Flexible     => 1,   --  Name column flexes to fill remaining width!
         Sortable     => True,
         Sort_Column  => 1,
         Order        => Tables.Ascending,
         Cell_Padding => 5);
   end Initialize;

   procedure Apply_Sort
     (P : Pane_State;
      C : in out CuSSH_SFTP_Client.Client)
   is
      Col  : constant Tables.Column_Count := P.Columns.Sort_Column;
      Desc : constant Boolean := P.Columns.Order = Tables.Descending;

      function Less (A, B : CuSSH_SFTP_Client.Dir_Entry) return Boolean is
         R : Boolean;
      begin
         --  Always keep directories grouped above regular files.
         if A.Is_Dir /= B.Is_Dir then
            return A.Is_Dir;
         end if;
         case Col is
            when 2 =>
               if A.Size /= B.Size then
                  R := A.Size < B.Size;
               else
                  R := A.Name (1 .. A.Name_Len) < B.Name (1 .. B.Name_Len);
               end if;
            when 3 =>
               if A.Permissions /= B.Permissions then
                  R := A.Permissions < B.Permissions;
               else
                  R := A.Name (1 .. A.Name_Len) < B.Name (1 .. B.Name_Len);
               end if;
            when 4 =>
               if A.Mtime /= B.Mtime then
                  R := A.Mtime < B.Mtime;
               else
                  R := A.Name (1 .. A.Name_Len) < B.Name (1 .. B.Name_Len);
               end if;
            when others =>
               R := A.Name (1 .. A.Name_Len) < B.Name (1 .. B.Name_Len);
         end case;
         return (if Desc then not R else R);
      end Less;
   begin
      if C.Entries = null or else C.Entry_Count <= 1 then
         return;
      end if;
      for I in 2 .. C.Entry_Count loop
         declare
            Key : constant CuSSH_SFTP_Client.Dir_Entry := C.Entries (I);
            J   : Natural := I - 1;
         begin
            while J >= 1 and then Less (Key, C.Entries (J)) loop
               C.Entries (J + 1) := C.Entries (J);
               J := J - 1;
            end loop;
            C.Entries (J + 1) := Key;
         end;
      end loop;
   end Apply_Sort;

   function Row_At
     (P           : Pane_State;
      Entry_Count : Natural;
      X, Y        : Natural) return Natural
   is
      Total : constant Natural := Entry_Count + 1;  --  1 = "..", 2.. = entries
   begin
      if P.List_Rect.w = 0 or else P.List_Rect.h = 0 then
         return 0;
      end if;
      if X < P.List_Rect.x or else X >= P.List_Rect.x + P.List_Rect.w
        or else Y < P.List_Rect.y or else Y >= P.List_Rect.y + P.List_Rect.h
      then
         return 0;
      end if;
      declare
         Idx : constant Natural := P.Scroll_Row + (Y - P.List_Rect.y) / Row_Height + 1;
      begin
         if Idx in 1 .. Total then
            return Idx;
         end if;
      end;
      return 0;
   end Row_At;

   function Col_Title (Column : Tables.Column_Index) return String is
     (case Column is
         when 1 => "Name",
         when 2 => "Size",
         when 3 => "Mode",
         when 4 => "Modified",
         when others => "");

   procedure Draw_Header is new Tables.Columns_Header (Title => Col_Title);

   procedure Click_Header
     (P       : in out Pane_State;
      X, Y    : in     Natural;
      Changed : out    Boolean)
   is
      W_Cols : Natural;
   begin
      Changed := False;
      if P.Hdr_Rect.w <= Scroll_Width or else P.Hdr_Rect.h = 0 then
         return;
      end if;
      if X < P.Hdr_Rect.x or else X >= P.Hdr_Rect.x + P.Hdr_Rect.w - Scroll_Width
        or else Y < P.Hdr_Rect.y or else Y >= P.Hdr_Rect.y + P.Hdr_Rect.h
      then
         return;
      end if;
      W_Cols := P.Hdr_Rect.w - Scroll_Width;
      declare
         Rel_X : constant Natural := X - P.Hdr_Rect.x;
      begin
         for Col in 1 .. P.Columns.Count loop
            declare
               L  : constant Natural := Tables.Column_Left (P.Columns, Col, W_Cols);
               CW : constant Natural := Tables.Column_Width (P.Columns, Col, W_Cols);
            begin
               if Rel_X >= L and then Rel_X < L + CW then
                  Tables.Toggle_Sort (P.Columns, Col);
                  Changed := True;
                  return;
               end if;
            end;
         end loop;
      end;
   end Click_Header;

   function Contains (R : Rect; X, Y : Natural) return Boolean is
   begin
      return R.w > 0 and then R.h > 0
        and then X >= R.x and then X < R.x + R.w
        and then Y >= R.y and then Y < R.y + R.h;
   end Contains;

   procedure Draw
     (P            : in out Pane_State;
      C            : in     Canvas;
      UI           : in out CuBit.UI.State.UI_State;
      Controls     : in out CuBit.UI.Controls.Control_Map;
      Box          : in     Rect;
      Damage       : in     Rect;
      Colors       : in     Theme;
      Header_Base  : in     CuBit.UI.Tables.Column_ID_Base;
      Current_Dir  : in     String;
      Entries      : in     CuSSH_SFTP_Client.Dir_Array_Access;
      Entry_Count  : in     Natural;
      Ready        : in     Boolean;
      Hover_X       : in     Natural;
      Hover_Y       : in     Natural;
      Hover_Valid   : in     Boolean;
      Session_Title : in     String := "";
      Follow_Label  : in     String := "Follow CWD";
      Show_Titlebar : in     Boolean := False)
   is
      Title_Bar  : constant Rect :=
        (if Show_Titlebar then (Box.x, Box.y, Box.w, Natural'Min (Title_Height, Box.h))
         else (Box.x, Box.y, Box.w, 0));
      Ctrl_Y     : constant Natural := Box.y + Title_Bar.h;
      Ctrl_Bar   : constant Rect :=
        (Box.x, Ctrl_Y, Box.w,
         (if Box.h > Title_Bar.h then Natural'Min (Ctrl_Height, Box.h - Title_Bar.h) else 0));
      Path_Y     : constant Natural := Ctrl_Y + Ctrl_Bar.h;
      Path_Bar   : constant Rect :=
        (Box.x, Path_Y, Box.w,
         (if Box.h > Title_Bar.h + Ctrl_Bar.h
          then Natural'Min (Path_Height, Box.h - Title_Bar.h - Ctrl_Bar.h) else 0));
      Top_H      : constant Natural := Title_Bar.h + Ctrl_Bar.h + Path_Bar.h;
      Hdr_Y      : constant Natural := Box.y + Top_H;
      Hdr_Box    : constant Rect :=
        (Box.x, Hdr_Y, Box.w,
         (if Box.h > Top_H then Natural'Min (Header_Height, Box.h - Top_H) else 0));
      Body_Y     : constant Natural := Hdr_Y + Hdr_Box.h;
      Body_H     : constant Natural := (if Box.h > Top_H + Hdr_Box.h then Box.h - Top_H - Hdr_Box.h else 0);
      Body_Box   : constant Rect := (Box.x, Body_Y, Box.w, Body_H);
      List_W     : constant Natural := (if Body_Box.w > Scroll_Width + 2 then Body_Box.w - Scroll_Width - 2 else 0);
      Bar_Box    : constant Rect :=
        (Body_Box.x + Body_Box.w - Scroll_Width - 1, Body_Box.y + 1,
         Scroll_Width, (if Body_Box.h > 2 then Body_Box.h - 2 else 0));
      Total_Rows : constant Natural := (if Ready then Entry_Count + 1 else 0);
      Vis_Rows   : constant Natural := (if Body_H > 2 then (Body_H - 2) / Row_Height else 0);
      Right_Cols : constant Tables.Column_Flags := [2 => True, others => False];
      Hdr_Text   : constant String :=
        (if Session_Title'Length > 0 then "Files · " & Session_Title else "Session Files");
   begin
      P.Title_Rect := (if Show_Titlebar then Title_Bar else Ctrl_Bar);
      P.Close_Rect :=
        (if Show_Titlebar and then Title_Bar.w >= 26 and then Title_Bar.h >= 20
         then (Title_Bar.x + Title_Bar.w - 22, Title_Bar.y + (Title_Bar.h - 20) / 2, 20, 20)
         else (others => 0));
      P.Up_Rect :=
        (if Ctrl_Bar.h >= 20 and then Ctrl_Bar.w >= 24
         then (Ctrl_Bar.x + 2, Ctrl_Bar.y + (Ctrl_Bar.h - 20) / 2, 20, 20)
         else (others => 0));
      P.Ref_Rect :=
        (if Ctrl_Bar.h >= 20 and then Ctrl_Bar.w >= 48
         then (Ctrl_Bar.x + 24, Ctrl_Bar.y + (Ctrl_Bar.h - 20) / 2, 20, 20)
         else (others => 0));
      P.Follow_Rect := (others => 0);
      P.Hdr_Rect  := Hdr_Box;
      P.List_Rect := (Body_Box.x + 1, Body_Box.y + 1, List_W, (if Body_H > 2 then Body_H - 2 else 0));

      --  1. Matching 24px 3D Gradient Session Files Titlebar (draggable dock handle!)
      if Title_Bar.w >= 8 and then Title_Bar.h >= 8 then
         declare
            Top_Col : constant Color := (if Ready then Colors.activeTitleTop else Colors.inactiveTitleTop);
            Bot_Col : constant Color := (if Ready then Colors.activeTitleBottom else Colors.inactiveTitleBottom);
            Ink_Col : constant Color := (if Ready then Colors.selectionText else Colors.text);
            TY      : constant Natural :=
              Title_Bar.y + (if Title_Bar.h > UI_Text_Height then (Title_Bar.h - UI_Text_Height) / 2 else 0);
            Right_X : constant Natural :=
              (if P.Close_Rect.w > 0 and then P.Close_Rect.x > 4
               then P.Close_Rect.x - 4
               else Title_Bar.x + Title_Bar.w - 4);
            Txt_X   : constant Natural := Title_Bar.x + Icons.ICON_SIZE + 10;
            Txt_W   : constant Natural := (if Right_X > Txt_X then Right_X - Txt_X else 0);
         begin
            Fill_Vertical_Gradient (C, Title_Bar, Top_Col, Bot_Col);
            Stroke_Rect (C, Title_Bar, Colors.highlight, Colors.shadow);
            if Title_Bar.w >= Icons.ICON_SIZE + 8 then
               Icons.Draw
                 (C, Title_Bar.x + 5,
                  Title_Bar.y + (if Title_Bar.h > Icons.ICON_SIZE then (Title_Bar.h - Icons.ICON_SIZE) / 2 else 0),
                  Icons.Folder, Enabled => True);
            end if;
            if Txt_W > 0 then
               Draw_Emphasis_Text_Transparent
                 (With_Clip (C, Title_Bar), Txt_X, TY, Fit_UI_Text (Hdr_Text, Txt_W), Ink_Col);
            end if;
            if P.Close_Rect.w > 0 then
               Icons.Draw_Tool_Button
                 (C, P.Close_Rect, Colors, Icons.Close, Enabled => True,
                  Hot => Hover_Valid and then Contains (P.Close_Rect, Hover_X, Hover_Y),
                  Pressed => False);
            end if;
         end;
      end if;

      --  1b. Compact 3D Beveled SFTP Control Strip (Up + Refresh + Follow CWD)
      if Ctrl_Bar.h >= 16 then
         Widgets.Toolbar (C, Ctrl_Bar, Colors);
         if P.Up_Rect.w > 0 then
            Icons.Draw_Tool_Button
              (C, P.Up_Rect, Colors, Icons.Go_Up, Enabled => Ready,
               Hot => Hover_Valid and then Contains (P.Up_Rect, Hover_X, Hover_Y),
               Pressed => False);
         end if;
         if P.Ref_Rect.w > 0 then
            Icons.Draw_Tool_Button
              (C, P.Ref_Rect, Colors, Icons.Refresh, Enabled => Ready,
               Hot => Hover_Valid and then Contains (P.Ref_Rect, Hover_X, Hover_Y),
               Pressed => False);
         end if;

         declare
            FX     : constant Natural := Ctrl_Bar.x + 50;
            Max_FW : constant Natural :=
              (if Ctrl_Bar.w > 56 then Ctrl_Bar.w - 56 else 0);
            CB_Sz  : constant Natural := 15;
            Lbl_W  : constant Natural := (if Max_FW > CB_Sz + 6 then Max_FW - CB_Sz - 6 else 0);
            Lbl    : constant String := Fit_UI_Text (Follow_Label, Lbl_W);
            Need_W : constant Natural :=
              Natural'Min (Max_FW, CB_Sz + 6 + UI_Text_Width (Lbl) + 4);
            CB     : constant Rect := (FX, Ctrl_Bar.y + (Ctrl_Bar.h - CB_Sz) / 2, CB_Sz, CB_Sz);
            F_Hot  : Boolean := False;
            TY     : constant Natural := Ctrl_Bar.y + (Ctrl_Bar.h - UI_Text_Height) / 2;
         begin
            if Max_FW >= CB_Sz + 4 then
               P.Follow_Rect := (FX, Ctrl_Bar.y + 2, Need_W, (if Ctrl_Bar.h > 4 then Ctrl_Bar.h - 4 else Ctrl_Bar.h));
               F_Hot := Hover_Valid and then Contains (P.Follow_Rect, Hover_X, Hover_Y);
               Draw_Checkbox (C, CB, Colors, checked => P.Follow_CWD, hot => F_Hot, active => False);
               if Lbl'Length > 0 then
                  Draw_UI_Text_Transparent
                    (With_Clip (C, Ctrl_Bar), FX + CB_Sz + 6, TY, Lbl,
                     (if P.Follow_CWD then Colors.good else Colors.muted));
               end if;
            end if;
         end;
      end if;

      --  1c. Full-width sunken 3D Remote Path Bar
      if Path_Bar.h >= 4 then
         Fill_Rect (C, Path_Bar, Colors.field);
         Stroke_Rect (C, Path_Bar, Colors.shadow, Colors.highlight);
         Icons.Draw
           (C, Path_Bar.x + 4, Path_Bar.y + (Path_Bar.h - Icons.ICON_SIZE) / 2,
            Icons.Folder, Enabled => Ready);
         declare
            Path_X   : constant Natural := Path_Bar.x + Icons.ICON_SIZE + 8;
            Path_W   : constant Natural :=
              (if Path_Bar.w > Icons.ICON_SIZE + 14 then Path_Bar.w - Icons.ICON_SIZE - 14 else 0);
            Path_Txt : constant String :=
              (if not Ready then "SFTP connecting..."
               elsif Current_Dir'Length > 0 then Fit_UI_Text_Tail (Current_Dir, Path_W)
               else "/");
            TY : constant Natural := Path_Bar.y + (Path_Bar.h - UI_Text_Height) / 2;
         begin
            if Path_W > 0 then
               Draw_Emphasis_Text_Transparent
                 (With_Clip (C, Path_Bar), Path_X, TY, Path_Txt,
                  (if Ready then Colors.text else Colors.muted));
            end if;
         end;
      end if;

      --  2. CuBit.UI.Tables Columns_Header (Name | Size | Mode | Modified)
      if Hdr_Box.h > 0 then
         Draw_Header
           (C, UI, Controls, Header_Base, Hdr_Box, Damage, Colors,
            P.Columns, Scrollbar_Room => Scroll_Width);
      end if;

      --  3. Sunken 3D Table Viewport + Rows + Vertical Scrollbar
      if Body_H < 4 then
         return;
      end if;
      Fill_Rect (C, Body_Box, Colors.field);

      if Ready and then Vis_Rows > 0 then
         if P.Scroll_Row > 0 and then Total_Rows <= Vis_Rows then
            P.Scroll_Row := 0;
         elsif Total_Rows > Vis_Rows and then P.Scroll_Row > Total_Rows - Vis_Rows then
            P.Scroll_Row := Total_Rows - Vis_Rows;
         end if;

         for Vis in 0 .. Vis_Rows - 1 loop
            declare
               Idx : constant Natural := P.Scroll_Row + Vis + 1;
               RY  : constant Natural := P.List_Rect.y + Vis * Row_Height;
               RB  : constant Rect := (P.List_Rect.x, RY, List_W, Row_Height);
               Sel : constant Boolean := (Idx = P.Selected);
               Hot : constant Boolean := (Idx = P.Hovered);
            begin
               exit when Idx > Total_Rows;
               exit when RY + Row_Height > P.List_Rect.y + P.List_Rect.h;

               if Idx = 1 then
                  --  Row 1: parent directory ".."
                  declare
                     function C_Text (Col : Tables.Column_Index) return String is
                       (case Col is
                           when 1 => "..  (Parent Folder)",
                           when 2 => "--",
                           when 3 => "drwxr-xr-x",
                           when 4 => "",
                           when others => "");
                     function C_Ink (Col : Tables.Column_Index; Default : Color) return Color is
                       (if Sel then Default
                        elsif Col = 1 then Colors.text
                        else Colors.muted);
                     procedure Draw_Parent is new Tables.Draw_Columns_Row (Cell => C_Text, Ink => C_Ink);
                  begin
                     Draw_Parent
                       (C, RB, Colors, P.Columns, Selected => Sel, Hot => Hot,
                        Right_Aligned => Right_Cols, First_Indent => Icons.ICON_SIZE + 6);
                     Icons.Draw (C, RB.x + P.Columns.Cell_Padding, RB.y + (Row_Height - Icons.ICON_SIZE) / 2,
                                 Icons.Go_Up);
                  end;
               elsif Entries /= null and then Idx - 1 <= Entry_Count then
                  declare
                     E    : CuSSH_SFTP_Client.Dir_Entry renames Entries (Idx - 1);
                     Name : constant String := E.Name (1 .. E.Name_Len);
                     Sz   : constant String := Format_Size (E.Size, E.Is_Dir);
                     Md   : constant String := Format_Mode (E.Permissions, E.Is_Dir, E.Is_Symlink);
                     Mt   : constant String := Format_Mtime (E.Mtime);
                     Pic  : constant Icons.Icon :=
                       (if E.Is_Dir then Icons.Folder else Icons.File);

                     function C_Text (Col : Tables.Column_Index) return String is
                       (case Col is
                           when 1 => Name,
                           when 2 => Sz,
                           when 3 => Md,
                           when 4 => Mt,
                           when others => "");
                     function C_Ink (Col : Tables.Column_Index; Default : Color) return Color is
                       (if Sel then Default
                        elsif Col = 1 then Colors.text
                        else Colors.muted);
                     procedure Draw_Entry is new Tables.Draw_Columns_Row (Cell => C_Text, Ink => C_Ink);
                  begin
                     Draw_Entry
                       (C, RB, Colors, P.Columns, Selected => Sel, Hot => Hot,
                        Right_Aligned => Right_Cols, First_Indent => Icons.ICON_SIZE + 6);
                     Icons.Draw (C, RB.x + P.Columns.Cell_Padding, RB.y + (Row_Height - Icons.ICON_SIZE) / 2,
                                 Pic);
                  end;
               end if;
            end;
         end loop;
      elsif not Ready then
         declare
            Msg_W : constant Natural := (if P.List_Rect.w > 16 then P.List_Rect.w - 16 else 0);
         begin
            if Msg_W > 0 then
               Draw_UI_Text_Transparent
                 (With_Clip (C, P.List_Rect), P.List_Rect.x + 8, P.List_Rect.y + 10,
                  Fit_UI_Text ("Connect to browse remote files over SFTP.", Msg_W),
                  Colors.muted);
            end if;
         end;
      end if;

      Draw_Table_Viewport_Frame (C, Body_Box, Colors);
      declare
         Max_Sc : constant Natural :=
           (if Total_Rows > Vis_Rows then Total_Rows - Vis_Rows else 0);
      begin
         Draw_Vertical_Scrollbar
           (C, Bar_Box, Colors,
            minValue => 0, maxValue => Max_Sc, value => P.Scroll_Row,
            hot => False, active => False,
            pageSize => Positive'Max (1, Vis_Rows));
      end;
   end Draw;

end CuSSH_SFTP_Pane;
